//! The pivot of a table value, `r8pivot()`: the core checks the call, groups
//! the rows by the id columns and by the names column, places each row in its
//! cell, decides the result's columns, type, metadata, and rules, and computes
//! the aggregates over the rows of each cell
//! (`rtemis_r8::table::reshape::pivot`); this module reads the call, gathers
//! the cells of each new column at the positions of its name, with `fill` or
//! the aggregate of no rows at a cell that no row gives, and makes the value.
//! The dry run of a pivot, `r8dry_run(r8pivot(...))`, converts the core's
//! description of the result, and its plan, `r8explain(r8pivot(...))`, the
//! core's plan. While `r8bench()` collects plans, a pivot runs the core traced
//! and records its plan with the times of its stages (`crate::bench`).
//!
//! spec: R8/reshape#the-wide-form, R8/reshape#aggregates,
//! R8/reshape#the-dry-run, R8/reshape#the-plan

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{
    INTEGER_ELT, R_LevelsSymbol, R_xlen_t, Rf_allocVector, Rf_coerceVector, Rf_getAttrib,
    Rf_protect, Rf_setAttrib, Rf_unprotect, SET_INTEGER_ELT, SET_STRING_ELT, SEXPTYPE, STRING_ELT,
    VECTOR_ELT,
};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::ir::TypeDef;
use rtemis_r8::plan::Status;
use rtemis_r8::plan::trace::{finish, stamp, stamp_core};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::rules::calc::Outcome;
use rtemis_r8::table::reshape::pivot::plan::failed_plan;
use rtemis_r8::table::reshape::pivot::{
    Aggregate, Pivot, PivotChanges, PivotError, PivotRefusal, Pivoted, PlanCall, Source,
};

use super::{
    Absent, CallColumns, Held, RColumns, Take, calc_settled, computed_vector, gather_takes,
    not_computed_refusal, not_held_refusal_of, raven, refusal, threads, value_of, with_members,
    with_threads,
};
use crate::rview::{RView, element, inherits, is_null, sexptype, string_elt, strings, xlen};

/// The pivot of the table value `x` that `call` states: one row for each
/// group of the rows by the id columns, and one new column for each name, the
/// value of the names column, and each value column or entry of aggregates.
/// The result is a raven. The id columns that the call takes by default, the
/// rules that the result leaves, and the new columns that store the optional
/// form of their sources' types are noted for the call's messages
/// (`pivot_by_default`, `rules_dropped`, `pivot_types`).
///
/// @param x A value of a table.
/// @param call List: `names_from`, a string; `values_from`, the value columns
///   or `NULL`; `exprs`, the expressions of the aggregates, as
///   `r8_table_calc()` takes them, or `NULL`, with `names` and `types`, as its
///   `run` holds them; `by`, the id columns or `NULL`; `fill`, the value of
///   the cells that no row gives or `NULL`; `separator`, a string; and
///   `threads`, an integer.
/// @param functions,callers The typed functions that the aggregates call and
///   their callers in R, as `r8_table_calc()` takes them.
/// @return The value; an object of class `r8_refused`, with `keys`, the
///   columns of a cell, where a typed function or an expression of the
///   aggregates fails.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_pivot(x: Robj, call: List, functions: Robj, callers: Robj) -> Result<Robj> {
    let x = unsafe { x.get() };
    let call: Robj = call.into();
    // A call of R may jump, which the protection of a long walk carries past
    // the frames of Rust.
    let calls = !functions.is_null() && functions.len() > 0;
    let long = crate::interrupt::long(x);
    with_threads(threads_of(&call), || {
        crate::interrupt::interruptible_if(calls || long, || {
            // The typed functions' changes, over every cell, are the call's one
            // message, kept when the call computes its columns.
            let hold = crate::conversion::Hold::new();
            let c = match read_call(x, &call)? {
                Ok(c) => c,
                Err(refused) => return Ok(refused),
            };
            let run = Run {
                c: &c,
                functions: &functions,
                callers: &callers,
                long,
            };
            if let Some(start) = crate::bench::run_start() {
                return traced_pivot(&run, start, hold);
            }
            let pivoted = match c.with_call(|p| {
                rtemis_r8::table::reshape::pivot::pivot(
                    RView::Whole(x),
                    c.h.def(),
                    p,
                    c.fill.map(RView::Whole),
                    &*c.h.docs,
                )
            }) {
                Ok(p) => p,
                Err(e) => return Ok(c.refused(e)),
            };
            let out = pivot_value(&run, pivoted, None);
            if out
                .as_ref()
                .is_ok_and(|v| !inherits(unsafe { v.get() }, "r8_refused"))
            {
                hold.keep();
            }
            out
        })
    })
}

/// The description of the result of the pivot of the table value `x`, for
/// `r8dry_run(r8pivot(...))`: the core runs every check of the call, which
/// reads the id columns and the names column, and writes no cell
/// (`rtemis_r8::table::reshape::pivot::dry_run()`). The dry run notes no
/// message.
///
/// @param x A value of a table.
/// @param call List: As `r8_table_pivot()` takes it.
/// @return List: `rows` and `rows_after`; `columns`, the columns of `x` then
///   the new columns, as vectors `column`, `to`, `change`, `type`, and
///   `type_to`; `names`; `cells` and `cells_absent`; `by_default`; and
///   `rules`, as vectors `position`, `id`, and `kept`, in the order of the
///   rules of `x`. Counts are doubles. Or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_pivot_dry_run(x: Robj, call: List) -> Result<Robj> {
    let x = unsafe { x.get() };
    let call: Robj = call.into();
    with_threads(threads_of(&call), || {
        crate::interrupt::interruptible_if(crate::interrupt::long(x), || {
            let c = match read_call(x, &call)? {
                Ok(c) => c,
                Err(refused) => return Ok(refused),
            };
            match c.with_call(|p| {
                rtemis_r8::table::reshape::pivot::dry_run(
                    RView::Whole(x),
                    c.h.def(),
                    p,
                    c.fill.map(RView::Whole),
                    &*c.h.docs,
                )
            }) {
                Ok(d) => description(d),
                Err(e) => Ok(c.refused(e)),
            }
        })
    })
}

/// The plan of the pivot of the table value `x`, for
/// `r8explain(r8pivot(...))`: the core runs every check of the call, which
/// reads the id columns and the names column, and writes no cell
/// (`rtemis_r8::table::reshape::pivot::explain()`). Every node is `pending`.
///
/// @param x A value of a table.
/// @param call List: As `r8_table_pivot()` takes it.
/// @return A list of `nodes`, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_pivot_plan(x: Robj, call: List) -> Result<Robj> {
    let x = unsafe { x.get() };
    let call: Robj = call.into();
    with_threads(threads_of(&call), || {
        crate::interrupt::interruptible_if(crate::interrupt::long(x), || {
            let c = match read_call(x, &call)? {
                Ok(c) => c,
                Err(refused) => return Ok(refused),
            };
            let info = PlanCall {
                x: &c.h.q,
                host: "r",
                lookup: &*c.h.docs,
            };
            match c.with_call(|p| {
                rtemis_r8::table::reshape::pivot::explain(
                    RView::Whole(x),
                    c.h.def(),
                    p,
                    c.fill.map(RView::Whole),
                    &info,
                )
            }) {
                Ok(p) => crate::irser::to_r(&p).map_err(|e| Error::Other(e.to_string())),
                Err(e) => Ok(c.refused(e)),
            }
        })
    })
}

/// The threads of the call list `call`, its member `threads`, 1 where it
/// holds none.
fn threads_of(call: &Robj) -> i32 {
    element(call, "threads").as_integer().unwrap_or(1)
}

/// A call of `r8pivot()`, read from the call list that R gives: the table
/// value `x` and its table `h`, and the arguments, the aggregates compiled.
struct Call {
    x: SEXP,
    h: Held,
    names_from: String,
    values_from: Option<Vec<String>>,
    /// The columns of the aggregates: their names, expressions, and stated
    /// types, each `each()` expanded (`CallColumns::of()`).
    aggregates: Option<CallColumns>,
    /// Whether the call gives both `values_from` and aggregates; the
    /// aggregates are then left uncompiled, and the core refuses the call.
    values_both: bool,
    by: Option<Vec<String>>,
    fill: Option<SEXP>,
    separator: String,
    max_columns: u64,
}

impl Call {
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
            PivotError::Aggregates(e) => not_computed_refusal(e, self.aggregate_names(), true),
        }
    }

    /// The columns of a cell, for the message of a failed computation: the id
    /// columns that the call states, then the names column.
    fn keys(&self) -> Robj {
        let mut keys: Vec<String> = self.by.clone().unwrap_or_default();
        keys.push(self.names_from.clone());
        keys.into()
    }
}

/// The diagnostic of the refusal `e` of a pivot, of the function `R8::pivot`.
fn pivot_diagnostic(e: &PivotRefusal) -> Diagnostic {
    let mut d = Diagnostic::refusal(e, &RSyntax);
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

/// The call of `r8pivot()` of the table value `x` and the call list `call`
/// (`r8_table_pivot()`), or its refusal: of a value that is not a table, of
/// an entry of the aggregates (`CallColumns::of()`), or of a source of the
/// setting `pivot_max_columns` whose value is not a count. The aggregates are
/// compiled where the call gives no `values_from`; a call that gives both
/// passes an empty list of aggregates, which the core refuses before any
/// expression compiles.
fn read_call(x: SEXP, call: &Robj) -> Result<std::result::Result<Call, Robj>> {
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    let get = |name: &str| unsafe { element(call, name).get() };
    let names_from = one_text(get("names_from"));
    let values_from = names_arg(get("values_from"));
    let by = names_arg(get("by"));
    let exprs = get("exprs");
    let aggregates = if values_from.is_none() && !is_null(exprs) {
        // An `each()` of the aggregates leaves out the names column and the id
        // columns that the call states.
        let mut keys: Vec<&str> = vec![names_from.as_str()];
        keys.extend(by.iter().flatten().map(String::as_str));
        match CallColumns::of(x, &h, exprs, &keys, call) {
            Ok(c) => Some(c),
            Err(refused) => return Ok(Err(refused)),
        }
    } else {
        None
    };
    let max_columns = match crate::settings::session_value("pivot_max_columns")? {
        Ok((v, _)) => v.as_integer().map_or(0, |n| u64::try_from(n).unwrap_or(0)),
        Err(refused) => return Ok(Err(refused)),
    };
    let fill = get("fill");
    Ok(Ok(Call {
        x,
        h,
        names_from,
        values_both: values_from.is_some() && !is_null(exprs),
        values_from,
        aggregates,
        by,
        fill: (!is_null(fill)).then_some(fill),
        separator: one_text(get("separator")),
        max_columns,
    }))
}

/// A run of a pivot: its call, the typed functions that the aggregates call
/// with their callers in R, and whether the table is long.
struct Run<'a> {
    c: &'a Call,
    functions: &'a Robj,
    callers: &'a Robj,
    long: bool,
}

/// [`r8_table_pivot`] of a call that `r8bench()` watches, which started at
/// `start`, seconds on the clock: the core runs traced, and the record of the
/// call takes the plan with the times of `check`, the core's stages,
/// `aggregate`, and `gather`, or, for a refusal, the plan of the refusal
/// (`crate::bench`).
fn traced_pivot(run: &Run<'_>, start: f64, hold: crate::conversion::Hold) -> Result<Robj> {
    let c = run.c;
    let info = PlanCall {
        x: &c.h.q,
        host: "r",
        lookup: &*c.h.docs,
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
            crate::bench::ran(plan, gathered);
            if value
                .as_ref()
                .is_ok_and(|v| !inherits(unsafe { v.get() }, "r8_refused"))
            {
                hold.keep();
            }
            value
        }
        Err(e) => {
            let refused = c.refused(e);
            let headline = refused_headline(&refused);
            let mut plan = c.with_call(|call| failed_plan(call, "r", &traced.stamps, &headline));
            let end = stamp_core(&mut plan, &traced.stamps, before);
            finish(&mut plan, Status::Failed, end);
            crate::bench::refused(plan, end);
            Ok(refused)
        }
    }
}

/// The first line of the message of the refusal `r`: its headline and its
/// code.
fn refused_headline(r: &Robj) -> String {
    element(r, "message")
        .as_str()
        .and_then(|m| m.lines().next())
        .unwrap_or_default()
        .to_string()
}

/// The value of the pivot `p` of the run `run`: the id columns at the row of
/// each group that shows its ids; each new column of a value column gathered
/// at the rows of its name, with `fill`, or R's missing element, at a cell
/// that no row gives; each new column of an entry of aggregates gathered from
/// the entry's values over the cells at the cells of its name, with `fill`, or
/// the entry's aggregate of no rows, at a cell that no row gives. A new column
/// of a factor whose `fill` holds a level outside the column's levels takes
/// the level after them. `aggregated` marks the end of the aggregates for a
/// traced run. The refusal of a failed computation of the aggregates holds
/// `keys`, the columns of a cell. spec: R8/reshape#the-wide-form,
/// R8/reshape#aggregates
fn pivot_value(run: &Run<'_>, p: Pivoted, aggregated: Option<&mut dyn FnMut()>) -> Result<Robj> {
    let c = run.c;
    let h = &c.h;
    // The values of the aggregates over the cells that rows give, one vector
    // for each entry, and the element of each at a cell that no row gives,
    // where such a cell takes the aggregate of no rows.
    let mut over: Vec<Robj> = Vec::new();
    let mut absent_of: Vec<Robj> = Vec::new();
    if c.aggregates.is_some() {
        match aggregate(run, &p)? {
            Ok((o, a)) => (over, absent_of) = (o, a),
            Err(refused) => return Ok(with_members(refused, &[("keys", c.keys())])),
        }
    }
    if let Some(mark) = aggregated {
        mark();
    }
    // The element of `fill` in the storage of each value column, and the
    // level that a factor's column adds.
    let mut fill_of: Vec<Option<(Robj, Option<String>)>> = vec![None; h.names.len()];
    if let Some(fill) = c.fill {
        for col in &p.columns {
            if let Source::Value { column, .. } = col.source
                && fill_of[column].is_none()
            {
                fill_of[column] = Some(fill_element(h.column(column), fill)?);
            }
        }
    }
    let fill_aggregate: Vec<Robj> = match c.fill {
        Some(fill) => over
            .iter()
            .map(|v| Ok(fill_element(unsafe { v.get() }, fill)?.0))
            .collect::<Result<_>>()?,
        None => Vec::new(),
    };
    let takes: Vec<Take<'_>> = p
        .columns
        .iter()
        .map(|col| match col.source {
            Source::By(i) => Take {
                from: h.column(i),
                at: &p.first,
                filled: false,
                none: Absent::missing(),
            },
            Source::Value { column, name } => Take {
                from: h.column(column),
                at: p.at_name(name),
                filled: p.absent[name],
                none: fill_of[column]
                    .as_ref()
                    .map_or_else(Absent::missing, |(v, _)| Absent::of(unsafe { v.get() })),
            },
            Source::Aggregate { entry, name } => Take {
                from: unsafe { over[entry].get() },
                at: p.at_name(name),
                filled: p.absent[name],
                none: fill_aggregate
                    .get(entry)
                    .or(absent_of.get(entry))
                    .map_or_else(Absent::missing, |v| Absent::of(unsafe { v.get() })),
            },
        })
        .collect();
    let writes = match crate::strings::writes_for(takes.iter().map(|t| t.from))? {
        Ok(w) => w,
        Err(refused) => return Ok(refused),
    };
    let gathered = gather_takes(&takes, writes);
    let out: Vec<SEXP> = (0..takes.len())
        .map(|k| unsafe { VECTOR_ELT(gathered.get(), k as R_xlen_t) })
        .collect();
    // A factor's column whose `fill` adds a level.
    for (k, col) in p.columns.iter().enumerate() {
        if let Source::Value { column, .. } = col.source
            && let Some((_, Some(level))) = &fill_of[column]
        {
            add_level(out[k], level);
        }
    }
    crate::conversion::note_rules(p.rules);
    crate::conversion::note_pivot_types(p.types);
    if let Some(d) = p.by_default {
        crate::conversion::note_pivot_by_default(d);
    }
    let q = raven();
    if !matches!(h.docs.find(&q), Some(TypeDef::Table(_))) {
        return Err(Error::Other("`R8::Raven` is not registered".to_string()));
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
/// takes it, its vector of one element, the aggregate of no rows, in the
/// storage of the first (`aggregate_of_no_rows()`). `Err` holds the refusal
/// of a failed computation, as `r8_table_calc()` gives it.
#[allow(clippy::type_complexity)]
fn aggregate(
    run: &Run<'_>,
    p: &Pivoted,
) -> Result<std::result::Result<(Vec<Robj>, Vec<Robj>), Robj>> {
    let c = run.c;
    let h = &c.h;
    let names = c.aggregate_names();
    let owned_names: Vec<String> = h.names.iter().map(|s| s.to_string()).collect();
    // The id columns that the call names and the names column name the cell
    // of the wide form of a failed aggregate.
    let mut keys: Vec<String> = c.by.clone().unwrap_or_default();
    keys.push(c.names_from.clone());
    let host = crate::typed_calls::RFunctions::new(
        &owned_names,
        h.columns,
        &h.docs,
        run.functions,
        run.callers,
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
    let over: Vec<Robj> = over_cells
        .columns
        .iter()
        .enumerate()
        .map(|(at, col)| match vectors.vectors[at].take() {
            Some(v) if col.data.is_none() => v,
            _ => computed_vector(col),
        })
        .collect();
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
        Ok(Some(of_none)) => over
            .iter()
            .zip(&of_none.columns)
            .map(|(v, col)| in_storage(computed_vector(col), sexptype(unsafe { v.get() })))
            .collect(),
        Ok(None) => Vec::new(),
        Err(refused) => return Ok(Err(refused)),
    };
    // The calls of bodies in R state their cost once the call's work is done.
    crate::conversion::note_host_calls(rtemis_r8::diagnostic::host_calls::HostCalls {
        function: "R8::pivot".to_string(),
        host: crate::message::HOST.to_string(),
        bodies: host.host_calls(),
    });
    Ok(Ok((over, none)))
}

/// `x` in the storage `t`: `x` where it holds it, and a copy otherwise.
fn in_storage(x: Robj, t: SEXPTYPE) -> Robj {
    let v = unsafe { x.get() };
    if sexptype(v) == t {
        return x;
    }
    unsafe {
        let c = Rf_protect(Rf_coerceVector(v, t));
        let r = Robj::from_sexp(c);
        Rf_unprotect(1);
        r
    }
}

/// The element of `fill`, which the core checked against the type of the
/// column `v`, in the storage of `v`; for a factor, the code of the level of
/// `fill` among the levels of `v`, with the level where `v` lacks it, which
/// the column then takes after its levels (`add_level()`).
fn fill_element(v: SEXP, fill: SEXP) -> Result<(Robj, Option<String>)> {
    if !inherits(v, "factor") {
        return Ok((
            in_storage(unsafe { Robj::from_sexp(fill) }, sexptype(v)),
            None,
        ));
    }
    let code = |c: i32| -> Robj {
        unsafe {
            let x = Rf_protect(Rf_allocVector(SEXPTYPE::INTSXP, 1));
            SET_INTEGER_ELT(x, 0, c);
            let r = Robj::from_sexp(x);
            Rf_unprotect(1);
            r
        }
    };
    if sexptype(fill) != SEXPTYPE::INTSXP || xlen(fill) == 0 {
        return Err(Error::Other(
            "`fill` of a factor's column is stored as another type".to_string(),
        ));
    }
    let k = unsafe { INTEGER_ELT(fill, 0) };
    if k == i32::MIN {
        return Ok((code(i32::MIN), None));
    }
    let fill_levels = unsafe { Rf_getAttrib(fill, R_LevelsSymbol) };
    let Some(label) = usize::try_from(k - 1)
        .ok()
        .filter(|&i| i < xlen(fill_levels))
        .and_then(|i| string_elt(fill_levels, i))
    else {
        return Err(Error::Other(format!(
            "`fill` holds the code {k} outside its levels"
        )));
    };
    let levels = unsafe { Rf_getAttrib(v, R_LevelsSymbol) };
    let n = xlen(levels);
    match (0..n).find(|&i| string_elt(levels, i).as_deref() == Some(label.as_ref())) {
        Some(i) => Ok((code(i as i32 + 1), None)),
        None => Ok((code(n as i32 + 1), Some(label.into_owned()))),
    }
}

/// Adds the level `level` after the levels of the factor `v`, a new vector
/// of this call.
fn add_level(v: SEXP, level: &str) {
    unsafe {
        let levels = Rf_getAttrib(v, R_LevelsSymbol);
        let n = xlen(levels);
        let to = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, (n + 1) as R_xlen_t));
        for i in 0..n {
            SET_STRING_ELT(to, i as R_xlen_t, STRING_ELT(levels, i as R_xlen_t));
        }
        SET_STRING_ELT(to, n as R_xlen_t, crate::construct::mkchar(level));
        Rf_setAttrib(v, R_LevelsSymbol, to);
        Rf_unprotect(1);
    }
}

/// The description `d` of a pivot's result, for the dry run
/// ([`r8_table_pivot_dry_run`]).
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
    fn r8_table_pivot;
    fn r8_table_pivot_dry_run;
    fn r8_table_pivot_plan;
}
