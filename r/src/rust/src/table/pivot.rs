//! The pivot of a table value, `r8pivot()`, a function of R8 whose body is in
//! Rust ([`PIVOT`]): the routine `native` checks the arguments against the
//! declaration and calls the body, and the function's companions call the
//! bodies of its dry run and its plan; the three bodies read the call alike
//! (`read_call()`). The core checks the call, groups the rows by the id
//! columns and by the names column, places each row in its cell, decides the
//! result's columns, type, metadata, and rules, and computes the aggregates
//! over the rows of each cell (`rtemis_r8::table::reshape::pivot`); this
//! module gathers the cells of each new column at the positions of its name,
//! with `fill` or the aggregate of no rows at a cell that no row gives, and
//! makes the value. The dry run converts the core's description of the
//! result, and the plan is the core's. While `r8bench()` collects plans, a
//! pivot runs the core traced and records its plan with the times of its
//! stages (`crate::bench`).

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{
    INTEGER_ELT, R_LevelsSymbol, R_xlen_t, Rf_getAttrib, Rf_protect, Rf_unprotect, SEXPTYPE,
    VECTOR_ELT,
};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::calculation_nan::{CalculationNan, NanPlaces};
use rtemis_r8::diagnostic::conversions::{Named, Subject};
use rtemis_r8::ir::{FieldType, TypeDef};
use rtemis_r8::plan::Status;
use rtemis_r8::plan::trace::{finish, stamp, stamp_core};
use rtemis_r8::problem::{Segment, pointer};
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::rules::calc::Outcome;
use rtemis_r8::settings::StringWrites;
use rtemis_r8::table::NONE;
use rtemis_r8::table::extract::RavenUnregistered;
use rtemis_r8::table::join::optional;
use rtemis_r8::table::reshape::pivot::plan::failed_plan;
use rtemis_r8::table::reshape::pivot::{
    Aggregate, Pivot, PivotChanges, PivotError, PivotRefusal, Pivoted, PlanCall, Source, ValueFill,
    value_fill,
};
use rtemis_r8::validate::ValueError;
use std::collections::HashMap;

use super::gather::{RVectors, held_or_copy};
use super::{
    CalcEntries, CallColumns, Held, Mode, NewColumns, RColumns, calc_settled, call_threads,
    computed_table, computed_vector, is_refusal, memory_refused, named_list, not_computed_refusal,
    not_held_refusal_of, r_meanings, raven, refusal, threads, typed_functions, value_of,
    with_members, with_threads,
};
use crate::rview::{RView, element, inherits, is_null, sexptype, string_elt, strings, xlen};

/// The row of `r8pivot()` among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`): its body, which the routine `native`
/// calls with the checked arguments, and the bodies of its dry run and its
/// plan, which its companions call through the routine `companion`.
pub(crate) const PIVOT: crate::exports::Own = crate::exports::Own {
    name: "R8::pivot",
    params: &[
        "x",
        "names_from",
        "values_from",
        "aggregates",
        "by",
        "fill",
        "separator",
        "n_threads",
        "verbosity",
    ],
    body: pivot_body,
    dry_run: Some(pivot_dry_run),
    explain: Some(pivot_explain),
    generic: None,
};

/// The body of `r8pivot()`: one row for each group of the rows of the table
/// value `x` by the id columns, and one new column for each name, the value
/// of the names column, and each value column or entry of `aggregates`. The
/// result is a raven. The id columns that the call takes by default, the
/// rules that the result leaves, the new columns that store the optional form
/// of their sources' types, and the changes and the calls of the typed
/// functions that the aggregates call are noted for the call's messages
/// (`pivot_by_default`, `rules_dropped`, `pivot_types`), which the routine
/// `native` raises at the call's `verbosity`. A refusal is the slot's
/// (`crate::exports::refuse()`); that of a failed computation of the
/// aggregates holds `by`, the columns of a cell, for R8's `calc_refused()`.
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in
/// the order of `PIVOT.params`.
unsafe extern "C" fn pivot_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&PIVOT, result, err, || {
        let c = match read_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        let calls = !c.functions.is_null();
        c.run(calls, |long| {
            // The typed functions' changes, over every cell, are the call's
            // one message, kept when the call computes its columns.
            let hold = crate::conversion::Hold::new();
            let callers = crate::typed_calls::callers();
            let run = Run {
                c: &c,
                callers: &callers,
                long,
            };
            let out = if let Some(start) = crate::bench::run_start() {
                traced_pivot(&run, start)?
            } else {
                match c.with_call(|p| {
                    rtemis_r8::table::reshape::pivot::pivot(
                        RView::Whole(c.x),
                        c.h.def(),
                        p,
                        c.fill.map(RView::Whole),
                        &*c.h.docs,
                    )
                }) {
                    Ok(p) => pivot_value(&run, p, None)?,
                    Err(e) => return Ok(Err(c.refused(e))),
                }
            };
            if is_refusal(&out) {
                return Ok(Err(out));
            }
            hold.keep();
            Ok(Ok(out))
        })
    })
}

/// The dry-run body of `r8pivot()`, for `r8dry_run(r8pivot(...))`: the core
/// runs every check of the call, which reads the id columns and the names
/// column, and writes no cell (`rtemis_r8::table::reshape::pivot::dry_run()`).
/// The dry run notes no message. The result is a list of `rows_after`, a
/// double, and `pivot`, the description of the result (`description()`).
///
/// # Safety
///
/// As [`pivot_body`].
unsafe extern "C" fn pivot_dry_run(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&PIVOT, result, err, || {
        let c = match read_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        c.run(false, |_| {
            match c.with_call(|p| {
                rtemis_r8::table::reshape::pivot::dry_run(
                    RView::Whole(c.x),
                    c.h.def(),
                    p,
                    c.fill.map(RView::Whole),
                    &*c.h.docs,
                    &crate::rview::refusal_syntax(),
                )
            }) {
                Ok(d) => {
                    let rows_after = Robj::from(d.rows_after as f64);
                    let out = List::from_names_and_values(
                        ["rows_after", "pivot"],
                        [rows_after, description(d)?],
                    )?;
                    Ok(Ok(out.into()))
                }
                Err(e) => Ok(Err(c.refused(e))),
            }
        })
    })
}

/// The body of the plan of `r8pivot()`, for `r8explain(r8pivot(...))`: the
/// core runs every check of the call, which reads the id columns and the
/// names column, and writes no cell
/// (`rtemis_r8::table::reshape::pivot::explain()`). The result is the plan, a
/// list of `nodes`, each `pending`, with `functions`, the typed functions that
/// the aggregates call, by qualified name, or `NULL`.
///
/// # Safety
///
/// As [`pivot_body`].
unsafe extern "C" fn pivot_explain(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&PIVOT, result, err, || {
        let c = match read_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        c.run(false, |_| {
            let info = PlanCall {
                x: &c.h.q,
                host: "r",
                lookup: &*c.h.docs,
                in_rust: &|f| crate::message::in_rust(&f.to_string()),
            };
            match c.with_call(|p| {
                rtemis_r8::table::reshape::pivot::explain(
                    RView::Whole(c.x),
                    c.h.def(),
                    p,
                    c.fill.map(RView::Whole),
                    &info,
                )
            }) {
                Ok(p) => {
                    let plan = crate::irser::to_r(&p).map_err(|e| Error::Other(e.to_string()))?;
                    Ok(Ok(with_members(
                        plan,
                        &[("functions", c.functions.clone())],
                    )))
                }
                Err(e) => Ok(Err(c.refused(e))),
            }
        })
    })
}

/// A call of `r8pivot()`, read from its checked arguments: the table value
/// `x` and its table `h`, the arguments, the aggregates compiled, the threads
/// of the call, its `verbosity`, and the typed functions that the aggregates
/// call, a list by qualified name, `NULL` for none.
struct Call {
    x: SEXP,
    h: Held,
    names_from: String,
    values_from: Option<Vec<String>>,
    /// The columns of the aggregates: their names, expressions, and stated
    /// types, each `each()` expanded (`CallColumns::of_entries()`).
    aggregates: Option<CallColumns>,
    /// Whether the call gives both `values_from` and aggregates; the
    /// aggregates are then left uncompiled, and the core refuses the call.
    values_both: bool,
    by: Option<Vec<String>>,
    fill: Option<SEXP>,
    separator: String,
    max_columns: u64,
    /// The setting `memory_limit`.
    memory_limit: rtemis_r8::memory::MemoryLimit,
    threads: i32,
    verbosity: i32,
    functions: Robj,
}

impl Call {
    /// `f` on the call's threads, under its mode of messages, which the user's
    /// interrupt and R's time limits end where the table is long or `calls`,
    /// where the aggregates call typed functions, whose R code may jump. `f`
    /// takes whether the table is long.
    fn run(
        &self,
        calls: bool,
        f: impl FnOnce(bool) -> Result<std::result::Result<Robj, Robj>>,
    ) -> Result<std::result::Result<Robj, Robj>> {
        let long = crate::interrupt::long(self.x);
        crate::interrupt::interruptible_if(calls || long, || {
            let _mode = Mode::of_call(self.verbosity, false, false, false);
            with_threads(self.threads, || f(long))
        })
    }

    /// `f` of the call, as the core takes it, on the call's threads.
    fn with_call<R>(&self, f: impl FnOnce(&Pivot<'_>) -> R) -> R {
        fn refs(v: &Option<Vec<String>>) -> Option<Vec<&str>> {
            v.as_ref().map(|b| b.iter().map(String::as_str).collect())
        }
        let (values_from, by) = (refs(&self.values_from), refs(&self.by));
        let mut aggregates: Option<Vec<Aggregate<'_>>> = self.aggregates.as_ref().map(|a| {
            a.names
                .iter()
                .zip(&a.logic)
                .zip(&a.types)
                .map(|((name, expr), ty)| Aggregate {
                    name,
                    expr,
                    ty: ty.as_ref(),
                })
                .collect()
        });
        if self.values_both {
            aggregates = Some(Vec::new());
        }
        f(&Pivot {
            names_from: &self.names_from,
            values_from: values_from.as_deref(),
            aggregates: aggregates.as_deref(),
            by: by.as_deref(),
            separator: &self.separator,
            max_columns: self.max_columns,
            memory_limit: self.memory_limit,
            threads: threads(),
        })
    }

    /// The names of the aggregates' columns, empty for a call without them.
    fn aggregate_names(&self) -> &[String] {
        self.aggregates.as_ref().map_or(&[], |a| a.names.as_slice())
    }

    /// The refusal `e` of the pivot, of the function `R8::pivot`; an
    /// expression of the aggregates that does not compile is refused as
    /// `r8summarize()` refuses it (`not_computed_refusal()`).
    fn refused(&self, e: PivotError) -> Robj {
        match e {
            PivotError::Refused(r) => refusal(&pivot_diagnostic(&r)),
            PivotError::Aggregates(e) => {
                not_computed_refusal(e, self.aggregate_names(), true, false)
            }
        }
    }

    /// The columns of a cell, for the message of a failed computation: the id
    /// columns that the call states, then the names column.
    fn keys(&self) -> Vec<String> {
        let mut keys: Vec<String> = self.by.clone().unwrap_or_default();
        keys.push(self.names_from.clone());
        keys
    }
}

/// The diagnostic of the refusal `e` of a pivot, of the function `R8::pivot`.
fn pivot_diagnostic(e: &PivotRefusal) -> Diagnostic {
    let mut d = Diagnostic::refusal(e, &crate::rview::refusal_syntax());
    d.function = Some("R8::pivot".to_string());
    d
}

/// The strings of the character vector `x`, `None` for `NULL`; the empty
/// string stands for a missing one, which names no column.
fn names_arg(x: SEXP) -> Option<Vec<String>> {
    (!is_null(x)).then(|| {
        strings(x)
            .into_iter()
            .map(|s| s.map(|s| s.into_owned()).unwrap_or_default())
            .collect()
    })
}

/// The first string of the character vector `x`, the empty string for
/// another value.
fn one_text(x: SEXP) -> String {
    if sexptype(x) != SEXPTYPE::STRSXP || xlen(x) == 0 {
        return String::new();
    }
    string_elt(x, 0).map(|s| s.into_owned()).unwrap_or_default()
}

/// The call of `r8pivot()` of the checked arguments `argv`, `n` of them in the
/// order of `PIVOT.params`, or its refusal, in this order: of `aggregates`
/// that is no list of `calc()` values (`super::summarize::read_aggregates()`),
/// of the options of the threads (`super::call_threads()`), of a value that
/// is not a table, of an entry of the aggregates
/// (`CallColumns::of_entries()`), of a source of the setting
/// `pivot_max_columns` whose value is not a count, and of a source of the
/// setting `memory_limit` whose value is not a number of bytes. The aggregates are compiled
/// where the call gives no `values_from`; a call that gives both passes an
/// empty list of aggregates, which the core refuses before any expression
/// compiles. An `each()` of the aggregates leaves out the names column and
/// the id columns that the call states.
fn read_call(
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
) -> Result<std::result::Result<Call, Robj>> {
    if n != PIVOT.params.len() {
        return Err(Error::Other(format!(
            "the body of `r8pivot()` takes {} arguments, and received {n}",
            PIVOT.params.len()
        )));
    }
    let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
    let x = arg(0);
    let given = arg(3);
    let entries = if is_null(given) {
        None
    } else {
        match super::summarize::read_aggregates(given, "R8::pivot")? {
            Ok(e) => Some(e),
            Err(refused) => return Ok(Err(refused)),
        }
    };
    let threads = match call_threads(arg(7))? {
        Ok(t) => t,
        Err(refused) => return Ok(Err(refused)),
    };
    let verbosity = unsafe { INTEGER_ELT(arg(8), 0) };
    let functions = match &entries {
        Some((_, calcs)) => typed_functions(calcs.iter().copied())?,
        None => ().into(),
    };
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    let names_from = one_text(arg(1));
    let values_from = names_arg(arg(2));
    let by = names_arg(arg(4));
    let aggregates = match (&values_from, &entries) {
        (None, Some((tags, calcs))) => {
            let mut keys: Vec<&str> = vec![names_from.as_str()];
            keys.extend(by.iter().flatten().map(String::as_str));
            let e =
                CalcEntries::of_calcs(tags.iter().map(String::as_str).zip(calcs.iter().copied()));
            match CallColumns::of_entries(x, &h, &e, &keys, false) {
                Ok(mut c) => {
                    c.logic = r_meanings(x, &h, &c.logic);
                    Some(c)
                }
                Err(refused) => return Ok(Err(refused)),
            }
        }
        _ => None,
    };
    let max_columns = match crate::settings::session_value("pivot_max_columns")? {
        Ok((v, _)) => v.as_integer().map_or(0, |n| u64::try_from(n).unwrap_or(0)),
        Err(refused) => return Ok(Err(refused)),
    };
    let memory_limit = match crate::settings::memory_limit()? {
        Ok(m) => m,
        Err(refused) => return Ok(Err(refused)),
    };
    let fill = arg(5);
    Ok(Ok(Call {
        x,
        h,
        names_from,
        values_both: values_from.is_some() && entries.is_some(),
        values_from,
        aggregates,
        by,
        fill: (!is_null(fill)).then_some(fill),
        separator: one_text(arg(6)),
        max_columns,
        memory_limit,
        threads,
        verbosity,
        functions,
    }))
}

/// A run of a pivot: its call, the callers in R of the typed functions that
/// the aggregates call, and whether the table is long.
struct Run<'a> {
    c: &'a Call,
    callers: &'a Robj,
    long: bool,
}

/// The pivot of the run `run` of a call that `r8bench()` watches, which
/// started at `start`, seconds on the clock: the core runs traced, and the
/// record of the call takes the plan with the times of `check`, the core's
/// stages, `aggregate`, and `gather`, and the typed functions that the
/// aggregates call, or, for a refusal, the plan of the refusal
/// (`crate::bench`). The result is the value, or the refusal.
fn traced_pivot(run: &Run<'_>, start: f64) -> Result<Robj> {
    let c = run.c;
    let info = PlanCall {
        x: &c.h.q,
        host: "r",
        lookup: &*c.h.docs,
        in_rust: &|f| crate::message::in_rust(&f.to_string()),
    };
    let traced = c.with_call(|p| {
        rtemis_r8::table::reshape::pivot::traced(
            RView::Whole(c.x),
            c.h.def(),
            p,
            c.fill.map(RView::Whole),
            &info,
        )
    });
    let before = crate::bench::secs(traced.stamps.entered) - start;
    match traced.result {
        Ok((p, mut plan)) => {
            let core_end = stamp_core(&mut plan, &traced.stamps, before);
            let mut aggregated = core_end;
            let value = pivot_value(
                run,
                p,
                Some(&mut || aggregated = crate::bench::clock() - start),
            );
            let gathered = crate::bench::clock() - start;
            if c.aggregates.is_some() {
                stamp(&mut plan, "aggregate", core_end, aggregated);
            }
            stamp(&mut plan, "gather", aggregated, gathered);
            crate::bench::calls(c.functions.clone());
            crate::bench::ran(plan, gathered);
            value
        }
        Err(e) => {
            let refused = c.refused(e);
            let (code, headline) = refused_headline(&refused);
            let mut plan =
                c.with_call(|call| failed_plan(call, "r", &traced.stamps, &code, &headline));
            let end = stamp_core(&mut plan, &traced.stamps, before);
            finish(&mut plan, Status::Failed, end);
            crate::bench::calls(c.functions.clone());
            crate::bench::refused(plan, end);
            Ok(refused)
        }
    }
}

/// The code and the headline of the refusal `r`: those of its record, or, for
/// an aggregate without a value (`no_value`), `expression_no_value` and the
/// cause, from which R raises it.
fn refused_headline(r: &Robj) -> (String, String) {
    let text = |x: &Robj, name: &str| element(x, name).as_str().unwrap_or_default().to_string();
    let record = element(r, "record");
    if record.is_null() {
        ("expression_no_value".to_string(), text(r, "message"))
    } else {
        (text(&record, "code"), text(&record, "headline"))
    }
}

/// The value of the pivot `p` of the run `run`: the id columns at the row of
/// each group that shows its ids; each new column of a value column gathered
/// at the rows of its name, with `fill`, or R's missing element, at a cell
/// that no row gives; each new column of an entry of aggregates gathered from
/// the entry's values over the cells at the cells of its name, with `fill`, or
/// the entry's aggregate of no rows, at a cell that no row gives, as the core
/// decides them ([`Pivoted::columns_to_gather()`]); a new column of a factor
/// whose `fill` holds a level outside the column's levels takes the level
/// after them ([`RVectors`]). A `fill` that R holds in no array is read from a
/// held copy ([`held_or_copy()`]). `aggregated` marks the end of the aggregates
/// for a traced run. The refusal of a failed computation of the aggregates holds
/// `by`, the columns of a cell, for R8's `calc_refused()`; a jump of R, which
/// continues once the frames return, gives `NULL`.
fn pivot_value(run: &Run<'_>, p: Pivoted, aggregated: Option<&mut dyn FnMut()>) -> Result<Robj> {
    let c = run.c;
    let h = &c.h;
    // The values of the aggregates over the cells that rows give, one vector
    // for each entry, and the element of each at a cell that no row gives,
    // where such a cell takes the aggregate of no rows.
    let mut over: Vec<Robj> = Vec::new();
    let mut none: Vec<Robj> = Vec::new();
    if c.aggregates.is_some() {
        match aggregate(run, &p)? {
            Ok((o, a)) => (over, none) = (o, a),
            Err(refused) => return Ok(with_members(refused, &[("by", c.keys().into())])),
        }
    }
    if let Some(mark) = aggregated {
        mark();
    }
    let over: Vec<SEXP> = over.iter().map(|v| unsafe { v.get() }).collect();
    let none: Vec<SEXP> = none.iter().map(|v| unsafe { v.get() }).collect();
    let mut host = RVectors::new(p.columns.len(), StringWrites::Api);
    let mut copies = NewColumns::with_capacity(usize::from(c.fill.is_some()) + none.len());
    let fill = c.fill.map(|f| held_or_copy(f, &mut copies));
    let none: Vec<SEXP> = none.iter().map(|&v| held_or_copy(v, &mut copies)).collect();
    // The level of the cell that no row gives, for an entry of a factor type.
    let levels: Vec<Option<ValueFill>> = over
        .iter()
        .enumerate()
        .map(|(entry, &v)| {
            let cell = c.fill.or(none.get(entry).copied())?;
            let levels = inherits(v, "factor")
                .then(|| strings(unsafe { Rf_getAttrib(v, R_LevelsSymbol) }))?;
            let levels: Vec<_> = levels.into_iter().flatten().collect();
            Some(value_fill(RView::Whole(cell), Some(&levels)))
        })
        .collect();
    let columns = p.columns_to_gather(&|i| h.column(i), &over, &none, fill, &levels, &host);
    match crate::strings::writes_for(columns.iter().map(|c| c.from))? {
        Ok(w) => host.set_writes(w),
        Err(refused) => return Ok(refused),
    }
    let gathered = match host.gather(&columns) {
        Ok(gathered) => gathered,
        Err(m) => return Ok(refusal(&memory_refused("R8::pivot", &m, Some(h.rows)))),
    };
    let out: Vec<SEXP> = (0..columns.len())
        .map(|k| unsafe { VECTOR_ELT(gathered.get(), k as R_xlen_t) })
        .collect();
    if let Some(m) = p.memory.clone() {
        crate::conversion::note_memory_share(m);
    }
    // The changes of storage that `fill` takes, stated as those of a typed
    // argument.
    crate::conversion::note(
        Subject::given_values(Named::Function("R8::pivot".to_string())),
        p.fill_changes,
    );
    crate::conversion::note_rules(p.rules);
    crate::conversion::note_pivot_types(p.types);
    if let Some(d) = p.by_default {
        crate::conversion::note_pivot_by_default(d);
    }
    let q = raven();
    if !matches!(h.docs.find(&q), Some(TypeDef::Table(_))) {
        return Err(Error::Other(RavenUnregistered.to_string()));
    }
    let names: Vec<&str> = p.columns.iter().map(|c| c.name.as_str()).collect();
    unsafe {
        let names = Rf_protect(crate::value::strings(&names));
        let value = value_of(&q, &out, names, p.meta, &*h.docs, p.rows as u64);
        Rf_unprotect(1);
        value
    }
}

/// The values of the aggregates of the pivot `p` of the run `run`
/// (`rtemis_r8::table::reshape::pivot::aggregate()`): for each entry, its
/// vector over the cells that rows give, and, where a cell that no row gives
/// takes it, its vector of one element, the aggregate of no rows
/// (`aggregate_of_no_rows()`), of the entry's type and so of the storage of
/// the first. `Err` holds the refusal
/// of a failed computation, as `calc_settled()` gives it.
#[allow(clippy::type_complexity)]
fn aggregate(
    run: &Run<'_>,
    p: &Pivoted,
) -> Result<std::result::Result<(Vec<Robj>, Vec<Robj>), Robj>> {
    let c = run.c;
    let h = &c.h;
    let names = c.aggregate_names();
    // The id columns that the call names and the names column name the cell
    // of the wide form of a failed aggregate.
    let keys = c.keys();
    let host = crate::typed_calls::RFunctions::new(
        h.names.of,
        h.columns,
        &h.docs,
        &c.functions,
        run.callers,
        None,
        names,
        c.x,
        &keys,
    );
    // A long table's columns of doubles are written into R's vectors, under
    // the protection that `interruptible_if()` gives a long walk.
    let mut vectors = RColumns {
        vectors: vec![None; names.len()],
        enabled: run.long,
    };
    let out = c.with_call(|call| {
        rtemis_r8::table::reshape::pivot::aggregate(
            RView::Whole(c.x),
            h.def(),
            p,
            call,
            &*h.docs,
            &host,
            &mut vectors,
        )
    });
    // A held jump continues once the frames return, with no call of R before
    // it (`interruptible_if()`).
    if host.has_jumped() {
        return Ok(Err(().into()));
    }
    let over_cells: Outcome = match calc_settled(&host, out, names, true, false) {
        Ok(o) => o,
        Err(refused) => return Ok(Err(refused)),
    };
    // The groups of the cells, by the columns that the call names.
    let by: Vec<&str> = keys.iter().map(String::as_str).collect();
    let of = (RView::Whole(c.x), h.def(), &by[..]);
    let mut nan =
        CalculationNan::of_columns(&over_cells.columns, names, of, &NanPlaces::Groups(None));
    let over: Vec<Robj> = over_cells
        .columns
        .iter()
        .enumerate()
        .map(|(at, col)| match vectors.vectors[at].take() {
            Some(v) if col.data.is_none() => v,
            _ => computed_vector(col),
        })
        .collect();
    let stated = &c.aggregates.as_ref().map_or(&[][..], |a| &a.types);
    let over = match stored(p, over, names, stated.iter().cloned(), false, &nan)? {
        Ok(over) => over,
        Err(refused) => return Ok(Err(refused)),
    };
    host.over_no_rows();
    let of_none = c.with_call(|call| {
        rtemis_r8::table::reshape::pivot::aggregate_of_no_rows(
            RView::Whole(c.x),
            h.def(),
            p,
            call,
            &*h.docs,
            &host,
        )
    });
    if host.has_jumped() {
        return Ok(Err(().into()));
    }
    let none: Vec<Robj> = match calc_settled(&host, of_none, names, true, true) {
        Ok(Some(of_none)) => {
            let of = (RView::Whole(c.x), h.def(), &[][..]);
            let places = NanPlaces::CellsWithoutRows;
            let mut found = CalculationNan::of_columns(&of_none.columns, names, of, &places);
            found.iter_mut().for_each(|n| n.count = p.cells_absent);
            nan.append(&mut found);
            of_none.columns.iter().map(computed_vector).collect()
        }
        Ok(None) => Vec::new(),
        Err(refused) => return Ok(Err(refused)),
    };
    // A cell that no row gives stores the optional form of its entry's type.
    let none = match stored(
        p,
        none,
        names,
        stated.iter().cloned().map(optional),
        true,
        &[],
    )? {
        Ok(none) => none,
        Err(refused) => return Ok(Err(refused)),
    };
    crate::conversion::note_nan("R8::pivot", nan);
    // The calls of bodies in R state their cost once the call's work is done.
    crate::conversion::note_host_calls(rtemis_r8::diagnostic::host_calls::HostCalls {
        function: "R8::pivot".to_string(),
        host: crate::message::HOST.to_string(),
        bodies: host.host_calls(),
    });
    Ok(Ok((over, none)))
}

/// Moves each of `errors` at a cell of an entry of `names` to the new column
/// and the row of the result that take the cell, or, with `no_rows`, to the
/// first that take the entry's aggregate of no rows, so that the refusal names
/// a column and a row of the wide form. An error of a whole entry keeps its
/// name.
fn place(p: &Pivoted, names: &[&str], no_rows: bool, errors: &mut [ValueError]) {
    let mut buf = Vec::new();
    let mut placed = vec![false; errors.len()];
    for c in &p.columns {
        let Source::Aggregate { entry, name } = c.source else {
            continue;
        };
        // The first row of each cell, which the last insertion holds.
        // Without memory for the positions, the errors keep the entry's name.
        let Ok(at) = p.positions(name, &mut buf) else {
            continue;
        };
        let at = at.iter().copied();
        let rows: HashMap<u32, usize> = at.enumerate().rev().map(|(g, k)| (k, g)).collect();
        for (e, placed) in errors
            .iter_mut()
            .zip(&mut placed)
            .filter(|(_, placed)| !**placed)
        {
            let [Segment::Column(column), Segment::Element(cell, _)] = &mut e.segments[..] else {
                continue;
            };
            let at = if no_rows { NONE } else { *cell as u32 };
            if let Some(&row) = rows.get(&at).filter(|_| column == names[entry]) {
                (*column, *cell, *placed) = (c.name.clone(), row as u64, true);
                e.path = pointer(&e.segments);
            }
        }
    }
}

/// The vectors `vectors` of the entries `names`, each checked and in the stored
/// form of its type in `types`, the type that its `calc()` states, `None` for
/// the default of its kind, as `r8summarize()` converts its columns
/// ([`computed_table()`]), and `vectors` themselves where no entry states one;
/// or the problems, at the cells of the new columns ([`place()`]).
fn stored(
    p: &Pivoted,
    vectors: Vec<Robj>,
    names: &[String],
    types: impl Iterator<Item = Option<FieldType>>,
    no_rows: bool,
    nan: &[CalculationNan],
) -> Result<std::result::Result<Vec<Robj>, Robj>> {
    let given: HashMap<String, FieldType> = names
        .iter()
        .zip(types)
        .filter_map(|(name, ty)| Some((name.clone(), ty?)))
        .collect();
    if vectors.is_empty() || given.is_empty() {
        return Ok(Ok(vectors));
    }
    // The user states the type, so that its change of storage has no message.
    let _explicit = Mode::explicit();
    let columns: Vec<SEXP> = vectors.iter().map(|v| unsafe { v.get() }).collect();
    let names: Vec<&str> = names.iter().map(String::as_str).collect();
    let made = computed_table(
        named_list(&columns, &names),
        HashMap::new(),
        given,
        &|meta| meta,
        &|errors| place(p, &names, no_rows, errors),
        nan,
    )?;
    Ok(made.map(|v| {
        let fields = crate::value::fields(unsafe { v.get() });
        (0..columns.len())
            .map(|i| unsafe { Robj::from_sexp(VECTOR_ELT(fields, i as R_xlen_t)) })
            .collect()
    }))
}

/// The description `d` of a pivot's result, for the dry run
/// ([`pivot_dry_run`]): a list of `rows` and `rows_after`; `columns`, the
/// columns of `x` then the new columns, as vectors `column`, `to`, `change`,
/// `type`, and `type_to`; `names`; `cells` and `cells_absent`; `by_default`;
/// and `rules`, as vectors `position`, `id`, and `kept`, in the order of the
/// rules of `x`. The rows and the positions are R's integers
/// ([`super::join::r_count()`]), and the cells doubles, whose count can pass
/// 2^31 - 1.
fn description(d: PivotChanges) -> Result<Robj> {
    let text = |x: Vec<Option<String>>| -> Robj {
        x.into_iter()
            .map(|s| s.map_or_else(Rstr::na, Rstr::from))
            .collect::<Strings>()
            .into()
    };
    let cols = &d.columns;
    let mut columns = List::from_values([
        text(cols.iter().map(|c| c.column.clone()).collect()),
        text(cols.iter().map(|c| c.to.clone()).collect()),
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
        text(d.names.into_iter().map(Some).collect()),
        Robj::from(d.cells as f64),
        Robj::from(d.cells_absent as f64),
        Robj::from(d.by_default),
        rules.into(),
    ]);
    out.set_names([
        "rows",
        "rows_after",
        "columns",
        "names",
        "cells",
        "cells_absent",
        "by_default",
        "rules",
    ])?;
    Ok(out.into())
}

extendr_module! {
    mod pivot;
}
