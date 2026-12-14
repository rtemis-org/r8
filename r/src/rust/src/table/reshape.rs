//! The unpivot of a table value, `r8unpivot()`, a function of R8 whose body is
//! in Rust ([`UNPIVOT`]): the routine `native` checks the arguments against the
//! declaration and calls the body, and the function's companions call the
//! bodies of its dry run and its plan; the three bodies read the call alike
//! (`read_call()`), `columns` and the threads included. The core checks the
//! call and decides the rows, the columns, the result's type and metadata, and
//! the rules (`rtemis_r8::table::reshape`); this module writes the cells with
//! the core's kernels (`rtemis_r8::table::reshape::kernel`) in the call's order
//! of rows, and makes the value. The columns of numbers are written on the
//! call's threads while R's thread writes the columns of texts, in the form of
//! the setting `string_writes` (`crate::strings`): through `SET_STRING_ELT()`,
//! or by the core's kernels into the arrays of the new vectors. While
//! `r8bench()` collects plans, an unpivot runs the core traced and records its
//! plan with the times of its stages (`crate::bench`).
//!
//! spec: R8/reshape#the-long-form

use std::borrow::Cow;

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{
    INTEGER, LOGICAL, R_LevelsSymbol, R_xlen_t, REAL, Rf_protect, Rf_setAttrib, Rf_unprotect,
    SET_STRING_ELT, SEXPTYPE, STRING_ELT,
};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::ir::TypeDef;
use rtemis_r8::plan::Status;
use rtemis_r8::plan::trace::{finish, stamp, stamp_core};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::progress::tick_block;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::settings::StringWrites;
use rtemis_r8::table::reshape::kernel::{self, Layout};
use rtemis_r8::table::reshape::unpivot::plan::failed_plan;
use rtemis_r8::table::reshape::unpivot::{PlanCall, UnpivotChanges};
use rtemis_r8::table::reshape::{
    Columns, Group, RowOrder, Source, Unpivot, UnpivotRefusal, Unpivoted, unpivot,
};

use super::{
    CELLS_FOR_THREADS, EachColumns, Held, NewColumns, SHALLOW_DUPLICATE_ATTRIB, call_threads,
    doubles, each_columns, ints, names_of, not_held_refusal_of, raven, refusal, threads,
    value_of_list, with_threads,
};
use crate::rview::{
    RView, inherits, is_null, sexptype, slice_mut, string_elt, strings, sym_class, xlen,
};
use crate::strings::Str;

/// The row of `r8unpivot()` among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`): its body, which the routine `native`
/// calls with the checked arguments, and the bodies of its dry run and its
/// plan, which its companions call through the routine `companion`.
pub(crate) const UNPIVOT: crate::exports::Own = crate::exports::Own {
    name: "R8::unpivot",
    params: &[
        "x",
        "columns",
        "names_to",
        "values_to",
        "labels",
        "drop_missing",
        "row_order",
        "n_threads",
        "verbosity",
    ],
    body: unpivot_body,
    dry_run: Some(unpivot_dry_run),
    explain: Some(unpivot_explain),
    generic: None,
};

/// The body of `r8unpivot()`: the unpivot of the table value `x`, the columns
/// `columns` stacked into one value column, or the columns of each entry of a
/// list into the value column of the entry's name, beside the names column
/// `names_to`, with every other column repeated. The result is a raven. The
/// rules that it leaves and the column types that its value columns widen are
/// noted for the call's messages (`rules_dropped`, `unpivot_types`), which the
/// routine `native` raises at the call's `verbosity`. A refusal is the slot's
/// (`crate::exports::refuse()`).
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in
/// the order of `UNPIVOT.params`.
unsafe extern "C" fn unpivot_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(result, err, || {
        let call = match read_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        call.run(|x, h, args| {
            if let Some(start) = crate::bench::run_start() {
                return traced_unpivot(x, h, args, start);
            }
            match args.with_call(|c| unpivot(RView::Whole(x), h.def(), c)) {
                Ok(u) => unpivot_value(h, u),
                Err(e) => Ok(Err(refusal(&unpivot_diagnostic(&e)))),
            }
        })
    })
}

/// The dry-run body of `r8unpivot()`, for `r8dry_run(r8unpivot(...))`: the
/// core checks the call and counts the rows that `drop_missing` keeps, and no
/// cell is written (`rtemis_r8::table::reshape::unpivot::dry_run()`). The
/// result is a list of `rows_after`, a double; `selections`, the columns that
/// each `each()` of `columns` considers, `NULL` for a call without one; and
/// `unpivot`, the description of the result (`description()`).
///
/// # Safety
///
/// As [`unpivot_body`].
unsafe extern "C" fn unpivot_dry_run(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(result, err, || {
        let call = match read_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        let selections = selections_list(&call.considering);
        call.run(|x, h, args| {
            match args.with_call(|c| {
                rtemis_r8::table::reshape::unpivot::dry_run(RView::Whole(x), h.def(), c)
            }) {
                Ok(d) => {
                    let rows_after = d.rows_after as f64;
                    let out = List::from_names_and_values(
                        ["rows_after", "selections", "unpivot"],
                        [Robj::from(rows_after), selections, description(d)?],
                    )?;
                    Ok(Ok(out.into()))
                }
                Err(e) => Ok(Err(refusal(&unpivot_diagnostic(&e)))),
            }
        })
    })
}

/// The body of the plan of `r8unpivot()`, for `r8explain(r8unpivot(...))`: the
/// core checks the call and counts the rows that `drop_missing` keeps, and no
/// cell is written (`rtemis_r8::table::reshape::unpivot::explain()`). The
/// result is a list of `nodes`, each `pending`.
///
/// # Safety
///
/// As [`unpivot_body`].
unsafe extern "C" fn unpivot_explain(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(result, err, || {
        let call = match read_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        call.run(|x, h, args| {
            let info = PlanCall {
                x: &h.q,
                host: "r",
                lookup: &*h.docs,
            };
            match args.with_call(|c| {
                rtemis_r8::table::reshape::unpivot::explain(RView::Whole(x), h.def(), c, &info)
            }) {
                Ok(p) => Ok(Ok(
                    crate::irser::to_r(&p).map_err(|e| Error::Other(e.to_string()))?
                )),
                Err(e) => Ok(Err(refusal(&unpivot_diagnostic(&e)))),
            }
        })
    })
}

/// The unpivot of the table `h`, whose value is `x`, of a call that
/// `r8bench()` watches, which started at `start`, seconds on the clock: the
/// core runs traced, and the record of the call takes the plan with the times
/// of `check`, the core's stages, and `gather`, or, for a refusal, the plan of
/// the refusal (`crate::bench`).
fn traced_unpivot(
    x: SEXP,
    h: &Held,
    args: &Args,
    start: f64,
) -> Result<std::result::Result<Robj, Robj>> {
    let info = PlanCall {
        x: &h.q,
        host: "r",
        lookup: &*h.docs,
    };
    let traced = args.with_call(|call| {
        rtemis_r8::table::reshape::unpivot::traced(RView::Whole(x), h.def(), call, &info)
    });
    let before = crate::bench::secs(traced.stamps.entered) - start;
    match traced.result {
        Ok((u, mut plan)) => {
            let core_end = stamp_core(&mut plan, &traced.stamps, before);
            let value = unpivot_value(h, u);
            let gathered = crate::bench::clock() - start;
            stamp(&mut plan, "gather", core_end, gathered);
            crate::bench::ran(plan, gathered);
            value
        }
        Err(e) => {
            let d = unpivot_diagnostic(&e);
            let mut plan =
                args.with_call(|call| failed_plan(call, "r", &traced.stamps, &d.code, &d.headline));
            let end = stamp_core(&mut plan, &traced.stamps, before);
            finish(&mut plan, Status::Failed, end);
            crate::bench::refused(plan, end);
            Ok(Err(refusal(&d)))
        }
    }
}

/// The description `d` of an unpivot's result, for the dry run: a list of
/// `rows` and `rows_after`; `columns`, as vectors `column`, `to`, `change`,
/// `type`, and `type_to`; `levels`; and `rules`, as vectors `position`, `id`,
/// and `kept`. The rows and the positions are R's integers
/// ([`super::join::r_count()`]).
fn description(d: UnpivotChanges) -> Result<Robj> {
    let text = |x: Vec<Option<String>>| -> Robj {
        x.into_iter()
            .map(|s| s.map_or_else(Rstr::na, Rstr::from))
            .collect::<extendr_api::Strings>()
            .into()
    };
    let cols = &d.columns;
    let mut columns = List::from_values([
        text(cols.iter().map(|c| c.column.clone()).collect()),
        text(cols.iter().map(|c| Some(c.to.clone())).collect()),
        text(
            cols.iter()
                .map(|c| Some(c.change.name().to_string()))
                .collect(),
        ),
        text(cols.iter().map(|c| c.ty.clone()).collect()),
        text(cols.iter().map(|c| c.ty_to.clone()).collect()),
    ]);
    columns.set_names(["column", "to", "change", "type", "type_to"])?;
    let mut rules = List::from_values([
        d.rules
            .iter()
            .map(|r| super::join::r_count(r.position as u64 + 1))
            .collect::<Integers>()
            .into(),
        text(d.rules.iter().map(|r| r.id.clone()).collect()),
        Robj::from(d.rules.iter().map(|r| r.kept).collect::<Vec<bool>>()),
    ]);
    rules.set_names(["position", "id", "kept"])?;
    let mut out = List::from_values([
        Robj::from(super::join::r_count(d.rows)),
        Robj::from(super::join::r_count(d.rows_after)),
        columns.into(),
        text(d.levels.into_iter().map(Some).collect()),
        rules.into(),
    ]);
    out.set_names(["rows", "rows_after", "columns", "levels", "rules"])?;
    Ok(out.into())
}

/// The arguments of an unpivot, as the core takes them, owned.
struct Args {
    /// The stacked columns of one group, by name.
    one: Vec<String>,
    /// The groups of a list, each its entry's name and its columns; `None`
    /// for one group.
    groups: Option<Vec<(String, Vec<String>)>>,
    names_to: String,
    values_to: Option<String>,
    labels: Option<Vec<String>>,
    drop_missing: bool,
    row_order: RowOrder,
    /// The setting `memory_limit`.
    memory_limit: rtemis_r8::memory::MemoryLimit,
}

impl Args {
    /// `f` of the call of the arguments.
    fn with_call<R>(&self, f: impl FnOnce(&Unpivot<'_>) -> R) -> R {
        fn refs(v: &[String]) -> Vec<&str> {
            v.iter().map(String::as_str).collect()
        }
        let one = refs(&self.one);
        let columns: Vec<(&str, Vec<&str>)> = self
            .groups
            .iter()
            .flatten()
            .map(|(name, columns)| (name.as_str(), refs(columns)))
            .collect();
        let groups: Vec<Group<'_>> = columns
            .iter()
            .map(|(name, columns)| Group { name, columns })
            .collect();
        let labels = self.labels.as_deref().map(refs);
        f(&Unpivot {
            columns: if self.groups.is_some() {
                Columns::Groups(&groups)
            } else {
                Columns::One(&one)
            },
            names_to: &self.names_to,
            values_to: self.values_to.as_deref(),
            labels: labels.as_deref(),
            drop_missing: self.drop_missing,
            row_order: self.row_order,
            memory_limit: self.memory_limit,
            threads: threads(),
        })
    }
}

/// The strings of the character vector `x`; the empty string stands for a
/// missing one, which names no column.
fn texts(x: SEXP) -> Vec<String> {
    strings(x)
        .into_iter()
        .map(|s| s.map(Cow::into_owned).unwrap_or_default())
        .collect()
}

/// The columns that one `each()` of `columns` considers, for the dry run: the
/// position of its entry in a list, from 1, `None` for one group; and what it
/// selects (`super::each_columns()`).
struct Considering {
    entry: Option<usize>,
    each: EachColumns,
}

/// A call of `r8unpivot()`, read from its checked arguments: the table value
/// `x` and its table `h`, the arguments as the core takes them, the threads of
/// the call, and what each `each()` of `columns` considers.
struct Call {
    x: SEXP,
    h: Held,
    args: Args,
    threads: i32,
    considering: Vec<Considering>,
}

impl Call {
    /// `f` of the call's table and arguments, on the call's threads, which the
    /// user's interrupt and R's time limits end where the table is long.
    fn run(
        &self,
        f: impl FnOnce(SEXP, &Held, &Args) -> Result<std::result::Result<Robj, Robj>>,
    ) -> Result<std::result::Result<Robj, Robj>> {
        let long = crate::interrupt::long(self.x);
        crate::interrupt::interruptible_if(long, || {
            with_threads(self.threads, || f(self.x, &self.h, &self.args))
        })
    }
}

/// The strings of the character vector `x`, where none is missing.
fn texts_present(x: SEXP) -> Option<Vec<String>> {
    strings(x)
        .into_iter()
        .map(|s| s.map(Cow::into_owned))
        .collect()
}

/// Whether `x` carries a class attribute, as R's `is.object()` tests.
fn is_object(x: SEXP) -> bool {
    (unsafe { extendr_ffi::Rf_isObject(x) }) != extendr_ffi::Rboolean::FALSE
}

/// The call of `r8unpivot()` of the checked arguments `argv`, `n` of them in
/// the order of `UNPIVOT.params`, or its refusal: of a value that is not a
/// table, of `columns` (`read_columns()`), of the options of the threads
/// (`super::call_threads()`), or of a source of the setting `memory_limit`
/// whose value is not a number of bytes, in this order. `row_order` of another name than
/// the declaration admits is R8's own error.
fn read_call(
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
) -> Result<std::result::Result<Call, Robj>> {
    if n != UNPIVOT.params.len() {
        return Err(Error::Other(format!(
            "the body of `r8unpivot()` takes {} arguments, and received {n}",
            UNPIVOT.params.len()
        )));
    }
    let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
    let x = arg(0);
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    let mut considering = Vec::new();
    let (one, groups) = match read_columns(&h, x, arg(1), &mut considering)? {
        Ok(c) => c,
        Err(refused) => return Ok(Err(refused)),
    };
    let threads = match call_threads(arg(7))? {
        Ok(t) => t,
        Err(refused) => return Ok(Err(refused)),
    };
    let memory_limit = match crate::settings::memory_limit()? {
        Ok(m) => m,
        Err(refused) => return Ok(Err(refused)),
    };
    let one_text = |v: SEXP| string_elt(v, 0).map(Cow::into_owned).unwrap_or_default();
    let order = one_text(arg(6));
    let row_order = RowOrder::from_name(&order).ok_or_else(|| {
        Error::Other(format!(
            "the order of the rows of the unpivot: `row_order` is \"{order}\""
        ))
    })?;
    let (values_to, labels) = (arg(3), arg(4));
    let args = Args {
        one,
        groups,
        names_to: one_text(arg(2)),
        values_to: (!is_null(values_to)).then(|| one_text(values_to)),
        labels: (!is_null(labels)).then(|| texts(labels)),
        drop_missing: unsafe { extendr_ffi::LOGICAL_ELT(arg(5), 0) } == 1,
        row_order,
        memory_limit,
    };
    Ok(Ok(Call {
        x,
        h,
        args,
        threads,
        considering,
    }))
}

/// The stacked columns of one group, and the groups of a list, each its
/// entry's name and its columns, `None` for one group.
type Stacked = (Vec<String>, Option<Vec<(String, Vec<String>)>>);

/// The stacked columns of the call, from `columns` as given: a character
/// vector without a missing string, as it is; an `each()`, the columns that it
/// selects among those of the table `h`, whose value is `x`
/// (`super::each_columns()`); a list without a class, each entry a character
/// vector or an `each()`, the groups of its entries, by their names, checked
/// against the type of the key `column_groups`; any other value refused by the
/// type of the key `column_names`, with the suggestion of the names at its
/// positions where it holds positions. Each `each()` records what it considers
/// in `considering`. `Err` holds the refusal.
fn read_columns(
    h: &Held,
    x: SEXP,
    columns: SEXP,
    considering: &mut Vec<Considering>,
) -> Result<std::result::Result<Stacked, Robj>> {
    let mut each =
        |s: SEXP, entry: Option<usize>| -> Result<std::result::Result<Vec<String>, Robj>> {
            let expr = crate::rview::list_member(s, "expr")
                .ok_or_else(|| Error::Other("an `each()` value without its call".to_string()))?;
            Ok(match each_columns(h, x, expr)? {
                Ok(e) => {
                    let selected = e.selected.clone();
                    considering.push(Considering { entry, each: e });
                    Ok(selected)
                }
                Err(refused) => Err(refused),
            })
        };
    if sexptype(columns) == SEXPTYPE::VECSXP && !is_object(columns) {
        let k = xlen(columns);
        let mut selected: Vec<Option<Vec<String>>> = Vec::with_capacity(k);
        for i in 0..k {
            let entry = unsafe { extendr_ffi::VECTOR_ELT(columns, i as R_xlen_t) };
            selected.push(if inherits(entry, "r8_each") {
                match each(entry, Some(i + 1))? {
                    Ok(s) => Some(s),
                    Err(refused) => return Ok(Err(refused)),
                }
            } else {
                None
            });
        }
        // The list with each `each()` replaced by the names that it selects,
        // which the type checks.
        let checked = if selected.iter().any(Option::is_some) {
            unsafe {
                let l = Rf_protect(extendr_ffi::Rf_allocVector(SEXPTYPE::VECSXP, k as R_xlen_t));
                for (i, s) in selected.iter().enumerate() {
                    let v = match s {
                        Some(names) => {
                            let refs: Vec<&str> = names.iter().map(String::as_str).collect();
                            crate::value::strings(&refs)
                        }
                        None => extendr_ffi::VECTOR_ELT(columns, i as R_xlen_t),
                    };
                    extendr_ffi::SET_VECTOR_ELT(l, i as R_xlen_t, v);
                }
                Rf_setAttrib(
                    l,
                    extendr_ffi::R_NamesSymbol,
                    extendr_ffi::Rf_getAttrib(columns, extendr_ffi::R_NamesSymbol),
                );
                let owned = Robj::from_sexp(l);
                Rf_unprotect(1);
                owned
            }
        } else {
            unsafe { Robj::from_sexp(columns) }
        };
        let list = unsafe { checked.get() };
        if let Some(refused) =
            crate::signature::argument_refusal(list, "columns", "column_groups", None)?
        {
            return Ok(Err(refused));
        }
        let groups = names_of(list)
            .into_iter()
            .enumerate()
            .map(|(i, name)| {
                (
                    name,
                    texts(unsafe { extendr_ffi::VECTOR_ELT(list, i as R_xlen_t) }),
                )
            })
            .collect();
        return Ok(Ok((Vec::new(), Some(groups))));
    }
    if inherits(columns, "r8_each") {
        return Ok(each(columns, None)?.map(|s| (s, None)));
    }
    if sexptype(columns) == SEXPTYPE::STRSXP
        && !is_object(columns)
        && let Some(names) = texts_present(columns)
    {
        return Ok(Ok((names, None)));
    }
    if let Some(refused) =
        crate::signature::argument_refusal(columns, "columns", "column_names", Some("x"))?
    {
        return Ok(Err(refused));
    }
    if sexptype(columns) != SEXPTYPE::STRSXP {
        return Err(Error::Other(format!(
            "the columns of the unpivot: `columns` is stored as {:?}",
            sexptype(columns)
        )));
    }
    Ok(Ok((texts(columns), None)))
}

/// The columns that the `each()` values of `columns` consider, for the dry
/// run, as `each_selections()` gives them, in the order of the values: vectors
/// `entry`, the position of the value's entry in a list, `NA` for one group;
/// `each`, the value as R code; `column`; `selected`; and `left_out`, why the
/// value leaves the column out, `NA` for a selected one. `NULL` for a call
/// without `each()`.
fn selections_list(considering: &[Considering]) -> Robj {
    if considering.is_empty() {
        return Robj::from(());
    }
    let all = || {
        considering
            .iter()
            .flat_map(|c| c.each.considered.iter().map(move |k| (c, k)))
    };
    let entry: Vec<Rint> = all()
        .map(|(c, _)| c.entry.map_or_else(Rint::na, |e| Rint::from(e as i32)))
        .collect();
    let each: Vec<&str> = all().map(|(c, _)| c.each.text.as_str()).collect();
    let column: Vec<&str> = all().map(|(_, k)| k.column.as_str()).collect();
    let selected: Vec<bool> = all().map(|(_, k)| k.left_out.is_none()).collect();
    let left_out: extendr_api::Strings = all()
        .map(|(_, k)| k.left_out.map_or_else(Rstr::na, |w| Rstr::from(w.as_str())))
        .collect();
    list!(
        entry = entry,
        each = each,
        column = column,
        selected = selected,
        left_out = left_out
    )
    .into()
}

/// The diagnostic of the refusal `e` of an unpivot, of the function
/// `R8::unpivot`.
fn unpivot_diagnostic(e: &UnpivotRefusal) -> Diagnostic {
    let mut d = Diagnostic::refusal(e, &RSyntax);
    d.function = Some("R8::unpivot".to_string());
    d
}

/// The cells of a column of numbers: the arrays of its sources, one for a
/// repeated column and one for each stacked column of a value column, and the
/// array of the new vector.
enum Cells {
    Doubles(Vec<Cow<'static, [f64]>>, *mut f64),
    Integers(Vec<Cow<'static, [i32]>>, *mut i32),
}

/// A column of numbers of the result, which the core's kernels write.
enum Job {
    /// A repeated column: each row of its source once for each stacked
    /// column.
    Repeat(Cells),
    /// The names column: the code of each row's stacked column.
    Codes(*mut i32),
    /// A value column: the cells of its stacked columns.
    Values(Cells),
    /// A value column of factors whose levels it combines: the codes of its
    /// stacked columns, each mapped by its column's map to the value column's
    /// levels.
    Recode(Vec<Cow<'static, [i32]>>, Vec<Vec<i32>>, *mut i32),
}

// SAFETY: a job reads arrays that no thread writes, and writes a vector that
// no other job writes; R's thread writes only the vectors of texts.
unsafe impl Send for Job {}
unsafe impl Sync for Job {}

impl Job {
    /// Writes the job's column, the rows of `layout`, on `threads` threads.
    ///
    /// # Safety
    ///
    /// The new vector has the rows of `layout`, and each source the rows of
    /// `x`.
    unsafe fn run(&self, layout: Layout<'_>, threads: usize) {
        fn refs<'a, T>(sources: &'a [Cow<'static, [T]>]) -> Vec<&'a [T]>
        where
            [T]: ToOwned,
        {
            sources.iter().map(|c| &**c).collect()
        }
        let rows = layout.len();
        unsafe {
            match self {
                Job::Repeat(Cells::Doubles(s, p)) => {
                    kernel::repeat(&s[0], layout, slice_mut(*p, rows), threads)
                }
                Job::Repeat(Cells::Integers(s, p)) => {
                    kernel::repeat(&s[0], layout, slice_mut(*p, rows), threads)
                }
                Job::Codes(p) => kernel::names(layout, slice_mut(*p, rows), threads),
                Job::Values(Cells::Doubles(s, p)) => {
                    kernel::values(&refs(s), layout, slice_mut(*p, rows), threads)
                }
                Job::Values(Cells::Integers(s, p)) => {
                    kernel::values(&refs(s), layout, slice_mut(*p, rows), threads)
                }
                Job::Recode(s, maps, p) => {
                    let maps: Vec<&[i32]> = maps.iter().map(Vec::as_slice).collect();
                    kernel::values_codes(&refs(s), &maps, layout, slice_mut(*p, rows), threads)
                }
            }
        }
    }
}

/// A column of texts of the result, which R's thread writes: a repeated
/// column, its source and its new vector, or a value column, its stacked
/// columns and its new vector.
enum Texts {
    Repeat(SEXP, SEXP),
    Values(Vec<SEXP>, SEXP),
}

/// The elements of the character vector `x`: its array of string pointers,
/// where R holds one, and element by element for an ALTREP vector, whose array
/// would materialize.
struct Strings {
    x: SEXP,
    at: Option<*const SEXP>,
}

impl Strings {
    fn of(x: SEXP) -> Strings {
        let at = (unsafe { extendr_ffi::ALTREP(x) } == 0)
            .then(|| unsafe { extendr_ffi::STRING_PTR_RO(x) });
        Strings { x, at }
    }

    /// The element `i`.
    ///
    /// # Safety
    ///
    /// On R's thread, with `i` within the vector.
    unsafe fn get(&self, i: usize) -> SEXP {
        unsafe {
            match self.at {
                Some(p) => *p.add(i),
                None => STRING_ELT(self.x, i as R_xlen_t),
            }
        }
    }
}

/// The rows of `x` between two ticks of progress, where R's thread writes
/// texts.
const TEXT_BLOCK: usize = 1024;

/// Writes the columns of texts `texts`, the rows of `layout`, on R's thread,
/// in the form `writes`: direct stores by the core's kernels where every
/// source of a column is held as an array (`crate::strings`), and
/// `SET_STRING_ELT()` otherwise.
fn write_texts(texts: &[Texts], layout: Layout<'_>, writes: StringWrites) {
    let direct = writes == StringWrites::Direct;
    for t in texts {
        match t {
            Texts::Repeat(from, v) => match unsafe { crate::strings::held(*from) } {
                Some(src) if direct => {
                    crate::strings::count(StringWrites::Direct);
                    // SAFETY: `v` is a new vector of this call, and every
                    // string stored an element of an input column.
                    let out = unsafe { crate::strings::stores(*v) };
                    kernel::repeat(src, layout, out, 1);
                }
                Some(src) => {
                    crate::strings::count(StringWrites::Api);
                    repeat_texts(|i| src[i].0, *v, layout);
                }
                None => {
                    crate::strings::count(StringWrites::Api);
                    repeat_texts(|i| unsafe { STRING_ELT(*from, i as R_xlen_t) }, *v, layout);
                }
            },
            Texts::Values(from, v) => {
                let held: Option<Vec<&[Str]>> = from
                    .iter()
                    .map(|&f| unsafe { crate::strings::held(f) })
                    .collect();
                match held {
                    Some(srcs) if direct => {
                        crate::strings::count(StringWrites::Direct);
                        // SAFETY: as for a repeated column.
                        let out = unsafe { crate::strings::stores(*v) };
                        kernel::values(&srcs, layout, out, 1);
                    }
                    Some(srcs) => {
                        crate::strings::count(StringWrites::Api);
                        value_texts(|j, i| srcs[j][i].0, *v, layout);
                    }
                    None => {
                        crate::strings::count(StringWrites::Api);
                        let s: Vec<Strings> = from.iter().map(|&f| Strings::of(f)).collect();
                        value_texts(|j, i| unsafe { s[j].get(i) }, *v, layout);
                    }
                }
            }
        }
    }
}

/// Writes the element `get(i)` of the row `i` of `x` into each row of the
/// result whose place is `(i, j)`. Every row of either order goes in blocks of
/// [`TEXT_BLOCK`] rows of `x`, each block one stacked position `j` at a time,
/// so that each block of `x` is read from the cache `k` times and consecutive
/// writes take different strings: `SET_STRING_ELT()` raises the reference
/// count of each string it stores, and the raises of one string one after
/// another wait on each other. The kept rows go in their order, in which
/// consecutive rows of one position hold different rows of `x`.
fn repeat_texts(get: impl Fn(usize) -> SEXP, v: SEXP, layout: Layout<'_>) {
    let by_blocks = |n: usize, k: usize, row: &dyn Fn(usize, usize) -> usize| {
        for lo in (0..n).step_by(TEXT_BLOCK) {
            tick_block();
            let hi = (lo + TEXT_BLOCK).min(n);
            for j in 0..k {
                for i in lo..hi {
                    unsafe { SET_STRING_ELT(v, row(i, j) as R_xlen_t, get(i)) };
                }
            }
        }
    };
    match layout {
        Layout::RowMajor { n, k } => by_blocks(n, k, &|i, j| i * k + j),
        Layout::ColumnMajor { n, k } => by_blocks(n, k, &|i, j| j * n + i),
        _ => layout.for_each_place(|r, i, _| unsafe {
            SET_STRING_ELT(v, r as R_xlen_t, get(i));
        }),
    }
}

/// Writes the element `get(j, i)` of the stacked column `j` and the row `i` of
/// `x` into the row of the result whose place is `(i, j)`.
fn value_texts(get: impl Fn(usize, usize) -> SEXP, v: SEXP, layout: Layout<'_>) {
    layout.for_each_place(|r, i, j| unsafe {
        SET_STRING_ELT(v, r as R_xlen_t, get(j, i));
    });
}

/// The value of the unpivot `u` of the table `h`: each column of the result
/// allocated once, with the attributes of its first source; the columns of
/// numbers written by the core's kernels on the call's threads while R's
/// thread writes the columns of texts; and the names column a factor of the
/// levels of `u`. A value column of factors whose levels it combines takes
/// the combined levels. spec: R8/reshape#the-long-form
fn unpivot_value(h: &Held, u: Unpivoted) -> Result<std::result::Result<Robj, Robj>> {
    let writes = match crate::strings::writes_for((0..h.names.len()).map(|i| h.column(i)))? {
        Ok(w) => w,
        Err(refused) => return Ok(Err(refused)),
    };
    if let Some(m) = u.memory.clone() {
        crate::conversion::note_memory_share(m);
    }
    crate::conversion::note_rules(u.rules);
    crate::conversion::note_unpivot_types(u.types);
    let q = raven();
    if !matches!(h.docs.find(&q), Some(TypeDef::Table(_))) {
        return Err(Error::Other("`R8::Raven` is not registered".to_string()));
    }
    let Unpivoted {
        x_rows,
        k,
        rows,
        row_order,
        kept,
        columns,
        levels,
        meta,
        ..
    } = u;
    let layout = row_order.layout(x_rows, k, kept.as_deref());
    let mut made = NewColumns::with_capacity(columns.len());
    let mut jobs: Vec<Job> = Vec::with_capacity(columns.len());
    let mut texts: Vec<Texts> = Vec::new();
    for col in &columns {
        let from: Vec<SEXP> = match &col.source {
            Source::Repeated(i) => vec![h.column(*i)],
            Source::Names => Vec::new(),
            Source::Values(v) => v.columns.iter().map(|&i| h.column(i)).collect(),
        };
        let t = from.first().map_or(SEXPTYPE::INTSXP, |&f| sexptype(f));
        if from.iter().any(|&f| sexptype(f) != t) {
            return Err(Error::Other(format!(
                "the stacked columns of `{}` are stored as more than one type of vector",
                col.name
            )));
        }
        let v = made.alloc(t, rows);
        let cells = || -> Option<Cells> {
            Some(match t {
                SEXPTYPE::REALSXP => {
                    Cells::Doubles(from.iter().map(|&f| doubles(f)).collect(), unsafe {
                        REAL(v)
                    })
                }
                SEXPTYPE::INTSXP => {
                    Cells::Integers(from.iter().map(|&f| ints(f)).collect(), unsafe {
                        INTEGER(v)
                    })
                }
                SEXPTYPE::LGLSXP => {
                    Cells::Integers(from.iter().map(|&f| ints(f)).collect(), unsafe {
                        LOGICAL(v)
                    })
                }
                _ => return None,
            })
        };
        match &col.source {
            Source::Names => {
                jobs.push(Job::Codes(unsafe { INTEGER(v) }));
                let names: Vec<&str> = levels.iter().map(String::as_str).collect();
                unsafe {
                    Rf_setAttrib(v, R_LevelsSymbol, crate::value::strings(&names));
                    Rf_setAttrib(v, sym_class(), crate::value::strings(&["factor"]));
                }
            }
            Source::Repeated(_) if t == SEXPTYPE::STRSXP => texts.push(Texts::Repeat(from[0], v)),
            Source::Repeated(_) => match cells() {
                Some(cells) => jobs.push(Job::Repeat(cells)),
                None => return Err(stored_as(&col.name, t)),
            },
            Source::Values(_) if t == SEXPTYPE::STRSXP => {
                texts.push(Texts::Values(from.clone(), v))
            }
            Source::Values(values) => match (&values.recode, t) {
                (Some(recode), SEXPTYPE::INTSXP) => {
                    let sources = from.iter().map(|&f| ints(f)).collect();
                    jobs.push(Job::Recode(sources, recode.maps.clone(), unsafe {
                        INTEGER(v)
                    }));
                }
                (Some(_), _) => return Err(stored_as(&col.name, t)),
                (None, _) => match cells() {
                    Some(cells) => jobs.push(Job::Values(cells)),
                    None => return Err(stored_as(&col.name, t)),
                },
            },
        }
        if let Some(&first) = from.first() {
            unsafe { SHALLOW_DUPLICATE_ATTRIB(v, first) };
        }
        if let Source::Values(values) = &col.source
            && let Some(recode) = &values.recode
        {
            let names: Vec<&str> = recode.levels.iter().map(String::as_str).collect();
            unsafe { Rf_setAttrib(v, R_LevelsSymbol, crate::value::strings(&names)) };
        }
    }
    write_columns(&jobs, &texts, layout, writes);
    let list = made.into_list();
    let names: Vec<&str> = columns.iter().map(|c| c.name.as_str()).collect();
    unsafe {
        let names = Rf_protect(crate::value::strings(&names));
        let value = value_of_list(&q, list.get(), names, meta, &*h.docs, rows as u64);
        Rf_unprotect(1);
        value.map(Ok)
    }
}

/// The internal error of a column of the result stored as `t`, which no
/// kernel writes.
fn stored_as(name: &str, t: SEXPTYPE) -> Error {
    Error::Other(format!("the column `{name}` is stored as {t:?}"))
}

/// Writes the columns `jobs` and `texts` of the result, the rows of
/// `layout`: the columns of numbers on a thread of their own, whose kernels
/// take the other threads of the call, while R's thread writes the columns of
/// texts in the form `writes`; all on R's thread where the call has one
/// thread, the result has no column of texts, or the cells are few.
/// `std::thread::scope` joins the thread before it returns, also when R's
/// thread unwinds on the user's interrupt.
fn write_columns(jobs: &[Job], texts: &[Texts], layout: Layout<'_>, writes: StringWrites) {
    let rows = layout.len();
    if rows == 0 {
        return;
    }
    let threads = threads();
    let numbers = |threads: usize| {
        for j in jobs {
            unsafe { j.run(layout, threads) };
        }
    };
    if texts.is_empty() || jobs.is_empty() || threads <= 1 || jobs.len() * rows < CELLS_FOR_THREADS
    {
        numbers(threads);
        write_texts(texts, layout, writes);
        return;
    }
    std::thread::scope(|s| {
        let beside = std::thread::Builder::new().spawn_scoped(s, || numbers(threads - 1));
        write_texts(texts, layout, writes);
        match beside {
            Ok(h) => {
                if let Err(p) = h.join() {
                    std::panic::resume_unwind(p);
                }
            }
            // A platform without threads, such as webR, writes them here.
            Err(_) => numbers(threads),
        }
    });
}

extendr_module! {
    mod reshape;
}
