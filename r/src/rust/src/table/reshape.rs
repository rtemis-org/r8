//! The unpivot of a table value, `r8unpivot()`: the core checks the call and
//! decides the rows, the columns, the result's type and metadata, and the
//! rules (`rtemis_r8::table::reshape`); this module reads the value and the
//! call, writes the cells with the core's kernels
//! (`rtemis_r8::table::reshape::kernel`), and makes the value. The columns of
//! numbers are written on the call's threads while R's thread writes the
//! columns of texts, whose writes go through R's write barrier. While
//! `r8bench()` collects plans, an unpivot runs the core traced and records
//! its plan with the times of its stages (`crate::bench`).
//!
//! spec: R8/reshape#the-long-form

use std::borrow::Cow;

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{
    INTEGER, LOGICAL, R_LevelsSymbol, R_xlen_t, REAL, Rf_allocVector, Rf_protect, Rf_setAttrib,
    Rf_unprotect, SET_STRING_ELT, SET_VECTOR_ELT, SEXPTYPE, STRING_ELT,
};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::ir::TypeDef;
use rtemis_r8::plan::Status;
use rtemis_r8::plan::trace::{finish, stamp, stamp_core};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::progress::tick_block;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::table::reshape::kernel;
use rtemis_r8::table::reshape::unpivot::plan::failed_plan;
use rtemis_r8::table::reshape::unpivot::{PlanCall, UnpivotChanges};
use rtemis_r8::table::reshape::{
    Columns, Group, Source, Unpivot, UnpivotRefusal, Unpivoted, unpivot,
};

use super::{
    CELLS_FOR_THREADS, Held, SHALLOW_DUPLICATE_ATTRIB, doubles, internal, ints, names_of,
    not_held_refusal_of, own, raven, refusal, threads, value_of_list, with_threads,
};
use crate::rview::{RView, is_null, sexptype, slice_mut, strings, sym_class};

/// The unpivot of the table value `x`: the columns `columns` stacked into one
/// value column, or the columns of each entry of a list into the value column
/// of the entry's name, beside the names column `names_to`, with every other
/// column repeated. The result is a raven. The rules that it leaves and the
/// column types that its value columns widen are noted for the call's
/// messages (`rules_dropped`, `unpivot_types`).
///
/// @param x A value of a table.
/// @param columns Character or List: The stacked columns, by name, or a named
///   list of them, one group for each entry.
/// @param names_to Character: The name of the names column.
/// @param values_to Optional Character: The name of the value column of one
///   group; `NULL` for `value`.
/// @param labels Optional Character: The levels of the names column, one for
///   each stacked column of a group; `NULL` for the names of the stacked
///   columns of one group.
/// @param drop_missing Logical: Drops the rows whose value cells are all
///   missing.
/// @param threads Integer: The threads that the work may use.
/// @return The value, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_unpivot(
    x: Robj,
    columns: Robj,
    names_to: &str,
    values_to: Robj,
    labels: Robj,
    drop_missing: bool,
    threads: i32,
) -> Result<Robj> {
    let x = unsafe { x.get() };
    let long = crate::interrupt::long(x);
    with_threads(threads, || {
        crate::interrupt::interruptible_if(long, || {
            let (h, args) = match read_call(
                x,
                unsafe { columns.get() },
                names_to,
                unsafe { values_to.get() },
                unsafe { labels.get() },
                drop_missing,
            ) {
                Ok(read) => read,
                Err(refused) => return Ok(refused),
            };
            if let Some(start) = crate::bench::run_start() {
                return traced_unpivot(x, &h, &args, start);
            }
            let u = match args.with_call(|call| unpivot(RView::Whole(x), h.def(), call)) {
                Ok(u) => u,
                Err(e) => return Ok(refusal(&unpivot_diagnostic(&e))),
            };
            unpivot_value(&h, u)
        })
    })
}

/// The description of the result of the unpivot of the table value `x`, for
/// `r8dry_run(r8unpivot(...))`: the core checks the call and counts the rows
/// that `drop_missing` keeps, and no cell is written
/// (`rtemis_r8::table::reshape::unpivot::dry_run()`).
///
/// @param x,columns,names_to,values_to,labels,drop_missing,threads The
///   arguments of `r8_table_unpivot()`.
/// @return A list of `rows` and `rows_after`, doubles; `columns`, as vectors
///   `column`, `to`, `change`, `type`, and `type_to`; `levels`; and `rules`,
///   as vectors `position`, `id`, and `kept`. Or an object of class
///   `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_unpivot_dry_run(
    x: Robj,
    columns: Robj,
    names_to: &str,
    values_to: Robj,
    labels: Robj,
    drop_missing: bool,
    threads: i32,
) -> Result<Robj> {
    let x = unsafe { x.get() };
    let long = crate::interrupt::long(x);
    with_threads(threads, || {
        crate::interrupt::interruptible_if(long, || {
            let (h, args) = match read_call(
                x,
                unsafe { columns.get() },
                names_to,
                unsafe { values_to.get() },
                unsafe { labels.get() },
                drop_missing,
            ) {
                Ok(read) => read,
                Err(refused) => return Ok(refused),
            };
            match args.with_call(|call| {
                rtemis_r8::table::reshape::unpivot::dry_run(RView::Whole(x), h.def(), call)
            }) {
                Ok(d) => description(d),
                Err(e) => Ok(refusal(&unpivot_diagnostic(&e))),
            }
        })
    })
}

/// The plan of the unpivot of the table value `x`, for
/// `r8explain(r8unpivot(...))`: the core checks the call and counts the rows
/// that `drop_missing` keeps, and no cell is written
/// (`rtemis_r8::table::reshape::unpivot::explain()`). Every node is
/// `pending`.
///
/// @param x,columns,names_to,values_to,labels,drop_missing,threads The
///   arguments of `r8_table_unpivot()`.
/// @return A list of `nodes`, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_unpivot_plan(
    x: Robj,
    columns: Robj,
    names_to: &str,
    values_to: Robj,
    labels: Robj,
    drop_missing: bool,
    threads: i32,
) -> Result<Robj> {
    let x = unsafe { x.get() };
    let long = crate::interrupt::long(x);
    with_threads(threads, || {
        crate::interrupt::interruptible_if(long, || {
            let (h, args) = match read_call(
                x,
                unsafe { columns.get() },
                names_to,
                unsafe { values_to.get() },
                unsafe { labels.get() },
                drop_missing,
            ) {
                Ok(read) => read,
                Err(refused) => return Ok(refused),
            };
            let info = PlanCall {
                x: &h.q,
                host: "r",
                lookup: &*h.docs,
            };
            match args.with_call(|call| {
                rtemis_r8::table::reshape::unpivot::explain(RView::Whole(x), h.def(), call, &info)
            }) {
                Ok(p) => crate::irser::to_r(&p).map_err(|e| Error::Other(e.to_string())),
                Err(e) => Ok(refusal(&unpivot_diagnostic(&e))),
            }
        })
    })
}

/// The unpivot of the table `h`, whose value is `x`, of a call that
/// `r8bench()` watches, which started at `start`, seconds on the clock: the
/// core runs traced, and the record of the call takes the plan with the times
/// of `check`, the core's stages, and `gather`, or, for a refusal, the plan of
/// the refusal (`crate::bench`).
fn traced_unpivot(x: SEXP, h: &Held, args: &Args, start: f64) -> Result<Robj> {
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
            // The first line of the error: its headline and its code.
            let text = d.render(&RSyntax);
            let headline = text.lines().next().unwrap_or_default();
            let mut plan = args.with_call(|call| failed_plan(call, "r", &traced.stamps, headline));
            let end = stamp_core(&mut plan, &traced.stamps, before);
            finish(&mut plan, Status::Failed, end);
            crate::bench::refused(plan, end);
            Ok(refusal(&d))
        }
    }
}

/// The description `d` of an unpivot's result as the list that
/// [`r8_table_unpivot_dry_run`] gives.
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
        Robj::from(
            d.rules
                .iter()
                .map(|r| r.position as f64)
                .collect::<Vec<f64>>(),
        ),
        text(d.rules.iter().map(|r| r.id.clone()).collect()),
        Robj::from(d.rules.iter().map(|r| r.kept).collect::<Vec<bool>>()),
    ]);
    rules.set_names(["position", "id", "kept"])?;
    let mut out = List::from_values([
        Robj::from(d.rows as f64),
        Robj::from(d.rows_after as f64),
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

/// The table value and the arguments of an unpivot, or the refusal of a value
/// that is not a table and an internal error for `columns` of another form
/// than `r8unpivot()` gives it.
fn read_call(
    x: SEXP,
    columns: SEXP,
    names_to: &str,
    values_to: SEXP,
    labels: SEXP,
    drop_missing: bool,
) -> std::result::Result<(Held, Args), Robj> {
    let h = Held::from_value(x).map_err(|e| not_held_refusal_of(e, "x", x))?;
    let (one, groups) = match sexptype(columns) {
        SEXPTYPE::STRSXP => (texts(columns), None),
        SEXPTYPE::VECSXP => {
            let names = names_of(columns);
            let mut groups = Vec::with_capacity(names.len());
            for (i, name) in names.into_iter().enumerate() {
                let entry = unsafe { extendr_ffi::VECTOR_ELT(columns, i as R_xlen_t) };
                if sexptype(entry) != SEXPTYPE::STRSXP {
                    return Err(internal(
                        "the columns of the unpivot",
                        &format!("the entry `{name}` of `columns` is no character vector"),
                    ));
                }
                groups.push((name, texts(entry)));
            }
            (Vec::new(), Some(groups))
        }
        t => {
            return Err(internal(
                "the columns of the unpivot",
                &format!("`columns` is stored as {t:?}"),
            ));
        }
    };
    let args = Args {
        one,
        groups,
        names_to: names_to.to_string(),
        values_to: (!is_null(values_to))
            .then(|| texts(values_to).into_iter().next().unwrap_or_default()),
        labels: (!is_null(labels)).then(|| texts(labels)),
        drop_missing,
    };
    Ok((h, args))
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
    /// A value column: the cells of its stacked columns, row by row.
    Interleave(Cells),
    /// A value column of factors whose levels it combines: the codes of its
    /// stacked columns, row by row, each mapped by its column's map to the
    /// value column's levels.
    Recode(Vec<Cow<'static, [i32]>>, Vec<Vec<i32>>, *mut i32),
}

// SAFETY: a job reads arrays that no thread writes, and writes a vector that
// no other job writes; R's thread writes only the vectors of texts.
unsafe impl Send for Job {}
unsafe impl Sync for Job {}

impl Job {
    /// Writes the job's column, of `rows` elements, the rows `at` of the long
    /// form where given, `k` rows for each row of `x`, on `threads` threads.
    ///
    /// # Safety
    ///
    /// The new vector has `rows` elements, and each source the rows of `x`.
    unsafe fn run(&self, k: usize, rows: usize, at: Option<&[u32]>, threads: usize) {
        fn repeat<T: Copy + Send + Sync>(
            src: &[T],
            k: usize,
            at: Option<&[u32]>,
            out: &mut [T],
            threads: usize,
        ) {
            match at {
                None => kernel::repeat_each(src, k, out, threads),
                Some(at) => kernel::repeat_at(src, k, at, out, threads),
            }
        }
        fn interleave<T: Copy + Send + Sync>(
            sources: &[Cow<'static, [T]>],
            at: Option<&[u32]>,
            out: &mut [T],
            threads: usize,
        ) where
            [T]: ToOwned,
        {
            let refs: Vec<&[T]> = sources.iter().map(|c| &**c).collect();
            match at {
                None => kernel::interleave(&refs, out, threads),
                Some(at) => kernel::interleave_at(&refs, at, out, threads),
            }
        }
        unsafe {
            match self {
                Job::Repeat(Cells::Doubles(s, p)) => {
                    repeat(&s[0], k, at, slice_mut(*p, rows), threads)
                }
                Job::Repeat(Cells::Integers(s, p)) => {
                    repeat(&s[0], k, at, slice_mut(*p, rows), threads)
                }
                Job::Codes(p) => match at {
                    None => kernel::codes(k, slice_mut(*p, rows), threads),
                    Some(at) => kernel::codes_at(k, at, slice_mut(*p, rows), threads),
                },
                Job::Interleave(Cells::Doubles(s, p)) => {
                    interleave(s, at, slice_mut(*p, rows), threads)
                }
                Job::Interleave(Cells::Integers(s, p)) => {
                    interleave(s, at, slice_mut(*p, rows), threads)
                }
                Job::Recode(s, maps, p) => {
                    let refs: Vec<&[i32]> = s.iter().map(|c| &**c).collect();
                    let maps: Vec<&[i32]> = maps.iter().map(Vec::as_slice).collect();
                    let out = slice_mut(*p, rows);
                    match at {
                        None => kernel::interleave_codes(&refs, &maps, out, threads),
                        Some(at) => kernel::interleave_codes_at(&refs, &maps, at, out, threads),
                    }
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
    Interleave(Vec<SEXP>, SEXP),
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

/// Writes the columns of texts `texts`, of the rows `at` of the long form
/// where given, `k` rows for each of the `n` rows of `x`, on R's thread.
fn write_texts(texts: &[Texts], k: usize, n: usize, at: Option<&[u32]>) {
    for t in texts {
        unsafe {
            match (t, at) {
                (Texts::Repeat(from, v), None) => {
                    let s = Strings::of(*from);
                    for i in 0..n {
                        if i % TEXT_BLOCK == 0 {
                            tick_block();
                        }
                        let e = s.get(i);
                        for j in 0..k {
                            SET_STRING_ELT(*v, (i * k + j) as R_xlen_t, e);
                        }
                    }
                }
                (Texts::Repeat(from, v), Some(at)) => {
                    let s = Strings::of(*from);
                    for (r, &p) in at.iter().enumerate() {
                        if r % TEXT_BLOCK == 0 {
                            tick_block();
                        }
                        SET_STRING_ELT(*v, r as R_xlen_t, s.get(p as usize / k));
                    }
                }
                (Texts::Interleave(from, v), None) => {
                    let s: Vec<Strings> = from.iter().map(|&f| Strings::of(f)).collect();
                    for i in 0..n {
                        if i % TEXT_BLOCK == 0 {
                            tick_block();
                        }
                        for (j, s) in s.iter().enumerate() {
                            SET_STRING_ELT(*v, (i * k + j) as R_xlen_t, s.get(i));
                        }
                    }
                }
                (Texts::Interleave(from, v), Some(at)) => {
                    let s: Vec<Strings> = from.iter().map(|&f| Strings::of(f)).collect();
                    for (r, &p) in at.iter().enumerate() {
                        if r % TEXT_BLOCK == 0 {
                            tick_block();
                        }
                        let p = p as usize;
                        SET_STRING_ELT(*v, r as R_xlen_t, s[p % k].get(p / k));
                    }
                }
            }
        }
    }
}

/// The value of the unpivot `u` of the table `h`: each column of the result
/// allocated once, with the attributes of its first source; the columns of
/// numbers written by the core's kernels on the call's threads while R's
/// thread writes the columns of texts; and the names column a factor of the
/// levels of `u`. A value column of factors whose levels it combines takes
/// the combined levels. spec: R8/reshape#the-long-form
fn unpivot_value(h: &Held, u: Unpivoted) -> Result<Robj> {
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
        kept,
        columns,
        levels,
        meta,
        ..
    } = u;
    let at = kept.as_deref();
    // The list protects each new vector.
    let list = own(unsafe { Rf_allocVector(SEXPTYPE::VECSXP, columns.len() as R_xlen_t) });
    let mut jobs: Vec<Job> = Vec::with_capacity(columns.len());
    let mut texts: Vec<Texts> = Vec::new();
    for (c, col) in columns.iter().enumerate() {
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
        let v = unsafe { Rf_allocVector(t, rows as R_xlen_t) };
        unsafe { SET_VECTOR_ELT(list.get(), c as R_xlen_t, v) };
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
                texts.push(Texts::Interleave(from.clone(), v))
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
                    Some(cells) => jobs.push(Job::Interleave(cells)),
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
    write_columns(&jobs, &texts, k, x_rows, rows, at);
    let names: Vec<&str> = columns.iter().map(|c| c.name.as_str()).collect();
    unsafe {
        let names = Rf_protect(crate::value::strings(&names));
        let value = value_of_list(&q, list.get(), names, meta, &*h.docs, rows as u64);
        Rf_unprotect(1);
        value
    }
}

/// The internal error of a column of the result stored as `t`, which no
/// kernel writes.
fn stored_as(name: &str, t: SEXPTYPE) -> Error {
    Error::Other(format!("the column `{name}` is stored as {t:?}"))
}

/// Writes the columns `jobs` and `texts` of the result, of `rows` rows, the
/// rows `at` of the long form where given, `k` for each of the `n` rows of
/// `x`: the columns of numbers on a thread of their own, whose kernels take
/// the other threads of the call, while R's thread writes the columns of
/// texts; all on R's thread where the call has one thread, the result has no
/// column of texts, or the cells are few. `std::thread::scope` joins the
/// thread before it returns, also when R's thread unwinds on the user's
/// interrupt.
fn write_columns(
    jobs: &[Job],
    texts: &[Texts],
    k: usize,
    n: usize,
    rows: usize,
    at: Option<&[u32]>,
) {
    if rows == 0 {
        return;
    }
    let threads = threads();
    let numbers = |threads: usize| {
        for j in jobs {
            unsafe { j.run(k, rows, at, threads) };
        }
    };
    if texts.is_empty() || jobs.is_empty() || threads <= 1 || jobs.len() * rows < CELLS_FOR_THREADS
    {
        numbers(threads);
        write_texts(texts, k, n, at);
        return;
    }
    std::thread::scope(|s| {
        let beside = std::thread::Builder::new().spawn_scoped(s, || numbers(threads - 1));
        write_texts(texts, k, n, at);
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
    fn r8_table_unpivot;
    fn r8_table_unpivot_dry_run;
    fn r8_table_unpivot_plan;
}
