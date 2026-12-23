//! The summaries of the groups of a table's rows, `r8summarize()`, a function
//! of R8 whose body is in Rust ([`SUMMARIZE`]): the routine `native` checks the
//! arguments against the declaration and calls the body, and the function's
//! companions call the bodies of its dry run and its plan; the three bodies
//! read the call alike (`read_call()`). The body computes the columns of the
//! entries for each group (`super::calc_run_recorded()`) and assembles the
//! raven of the keys and the computed columns (`super::summary_table()`),
//! under the mode of the call's messages (`crate::conversion`). While
//! `r8bench()` collects plans, the computation runs traced and the call
//! records its plan with the times of its stages (`crate::bench`).
//!
//! spec: R8/raven#summaries

use super::{
    CalcCall, CalcDone, CalcEntries, CallColumns, Held, Mode, calc_kinds, calc_plan,
    calc_run_recorded, call_threads, dry_run_list, not_held_refusal_of, summary_dry_columns,
    summary_of, summary_table, texts_of, typed_functions, with_members, with_threads,
};
use crate::rview::{inherits, is_null, list_member, sexptype, strings, xlen};
use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{R_NamesSymbol, R_xlen_t, Rf_getAttrib, VECTOR_ELT};

/// The row of `r8summarize()` among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`): its body, which the routine `native`
/// calls with the checked arguments, and the bodies of its dry run and its
/// plan, which its companions call through the routine `companion`.
pub(crate) const SUMMARIZE: crate::exports::Own = crate::exports::Own {
    name: "R8::summarize",
    params: &["x", "aggregates", "by", "n_threads", "verbosity"],
    body: summarize_body,
    dry_run: Some(summarize_dry_run),
    explain: Some(summarize_explain),
    generic: None,
};

/// The body of `r8summarize()`: one row for each group of the rows of the
/// table value `x` by the key columns `by`, or one row without keys, of the
/// keys and the columns of the entries of `aggregates`, a raven. The changes
/// that the stored forms of the values make, and the calls of typed functions
/// whose body is R code, are noted for the call's message, which the routine
/// `native` raises at the call's `verbosity`. A refusal is the slot's
/// (`crate::exports::refuse()`).
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in
/// the order of `SUMMARIZE.params`.
unsafe extern "C" fn summarize_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&SUMMARIZE, result, err, || {
        let call = match read_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        call.run(|| call.summarize())
    })
}

/// The dry-run body of `r8summarize()`, for `r8dry_run(r8summarize(...))`:
/// the call's checks and the types of the computed columns from the types of
/// the columns that they read; no expression is evaluated. The result is a
/// list of `result`, the keys and the computed columns (as
/// `result_columns()` gives them); `rows_after`, 1 without keys, and `NULL` with keys,
/// whose groups the run counts; and `selections`, the columns that each
/// `each()` considers, by the position of its entry, `NULL` for a call without
/// one.
///
/// # Safety
///
/// As [`summarize_body`].
unsafe extern "C" fn summarize_dry_run(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&SUMMARIZE, result, err, || {
        let call = match read_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        call.run(|| call.dry_run())
    })
}

/// The body of the plan of `r8summarize()`, for
/// `r8explain(r8summarize(...))`: the call's checks, then the plan of its
/// computation, which reads the table, checks the keys, numbers the groups,
/// and compiles the expressions (`super::calc_plan()`). The result is the
/// plan, a list of `nodes`, with `functions`, the typed functions that the
/// expressions call, by qualified name, or `NULL`.
///
/// # Safety
///
/// As [`summarize_body`].
unsafe extern "C" fn summarize_explain(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&SUMMARIZE, result, err, || {
        let call = match read_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        call.run(|| call.explain())
    })
}

/// A call of `r8summarize()`, read from its checked arguments: the table value
/// `x` and its table `h`; the entries of `aggregates`, `calc()` values, and
/// their names, `""` for an unnamed one; the key columns; the threads of the
/// call; the call's `verbosity`; and the typed functions that the entries
/// call, a list by qualified name, `NULL` for none.
struct Call {
    x: SEXP,
    h: Held,
    tags: Vec<String>,
    calcs: Vec<SEXP>,
    by: Vec<String>,
    threads: i32,
    verbosity: i32,
    functions: Robj,
}

impl Call {
    /// `f` on the call's threads, under its mode of messages, which the user's
    /// interrupt and R's time limits end where the table is long or the
    /// expressions call typed functions, whose R code may jump.
    fn run(
        &self,
        f: impl FnOnce() -> Result<std::result::Result<Robj, Robj>>,
    ) -> Result<std::result::Result<Robj, Robj>> {
        let calls = !self.functions.is_null();
        let long = crate::interrupt::long(self.x);
        crate::interrupt::interruptible_if(calls || long, || {
            let _mode = Mode::of_call(self.verbosity, false, false);
            with_threads(self.threads, f)
        })
    }

    /// The entries, as the computation takes them, each named by its name.
    fn entries(&self) -> CalcEntries {
        CalcEntries::of_calcs(
            self.tags
                .iter()
                .map(String::as_str)
                .zip(self.calcs.iter().copied()),
        )
    }

    /// The key columns, as the computation takes them.
    fn keys(&self) -> Vec<&str> {
        self.by.iter().map(String::as_str).collect()
    }

    /// The key columns as a character vector, which a refusal of the
    /// computation holds as `by` for R8's `calc_refused()`.
    fn with_by(&self, refused: Robj) -> Robj {
        with_members(refused, &[("by", Robj::from(self.by.clone()))])
    }

    /// The columns that the entries compute, or the refusal of an entry.
    fn computed(&self) -> std::result::Result<CallColumns, Robj> {
        CallColumns::of_entries(self.x, &self.h, &self.entries(), &self.keys(), false)
            .map_err(|refused| self.with_by(refused))
    }

    /// The call: the computed columns, then the raven of the keys and the
    /// computed columns, or the refusal.
    fn summarize(&self) -> Result<std::result::Result<Robj, Robj>> {
        let computed = match self.computed() {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        let keys = self.keys();
        let callers = crate::typed_calls::callers();
        let out = match calc_run_recorded(&CalcCall {
            x: self.x,
            h: &self.h,
            keys: &keys,
            computed: &computed,
            summary: true,
            threads: usize::try_from(self.threads).unwrap_or(1).max(1),
            functions: &self.functions,
            callers: &callers,
            report: None,
            qname: SUMMARIZE.name,
        }) {
            CalcDone::Jumped { .. } => return Ok(Ok(().into())),
            CalcDone::Refused(refused) => return Ok(Err(self.with_by(refused))),
            CalcDone::Done(out) => out,
        };
        let vectors = out.columns.iter().map(|c| unsafe { c.get() }).collect();
        let summary = summary_of(
            self.x,
            &self.h,
            &keys,
            &computed,
            out.types.into_iter().zip(out.units),
            false,
        );
        summary_table(&self.h, &summary, out.first.as_deref(), vectors)
    }

    /// What the call would give: the keys, each from its column, of the type
    /// that it keeps or of its kind, and the computed columns, new, of the
    /// types that their expressions infer ([`summary_of()`]); the rows, 1
    /// without keys; and what each `each()` considers.
    fn dry_run(&self) -> Result<std::result::Result<Robj, Robj>> {
        let computed = match self.computed() {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        let kinds = match calc_kinds(self.x, &self.h, &computed, true) {
            Ok(k) => k,
            Err(refused) => return Ok(Err(self.with_by(refused))),
        };
        let keys = self.keys();
        let summary = summary_of(self.x, &self.h, &keys, &computed, kinds, false);
        let rows: Robj = if keys.is_empty() {
            1.0.into()
        } else {
            ().into()
        };
        let [_, _, selections] = computed.members();
        Ok(Ok(dry_run_list(
            summary_dry_columns(&summary),
            rows,
            selections,
        )))
    }

    /// The plan of the call.
    fn explain(&self) -> Result<std::result::Result<Robj, Robj>> {
        let computed = match self.computed() {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        match calc_plan(
            self.x,
            &self.h,
            &self.keys(),
            &computed,
            true,
            usize::try_from(self.threads).unwrap_or(1).max(1),
            SUMMARIZE.name,
            None,
        ) {
            Ok(plan) => {
                let plan = crate::irser::to_r(&plan).map_err(|e| Error::Other(e.to_string()))?;
                Ok(Ok(with_members(
                    plan,
                    &[("functions", self.functions.clone())],
                )))
            }
            Err(refused) => Ok(Err(self.with_by(refused))),
        }
    }
}

/// The entries of `aggregates`, the argument of the table function whose
/// qualified name is `function`, by their names, `""` for an unnamed entry,
/// with the `calc()` values; or the refusal of the fault that the core finds
/// (`rtemis_r8::rules::calc::aggregates_fault()`): `aggregates_not_list`,
/// `not_calcs`, `by_in_aggregates`, or `not_calc`.
#[allow(clippy::type_complexity)]
pub(super) fn read_aggregates(
    aggregates: SEXP,
    function: &str,
) -> Result<std::result::Result<(Vec<String>, Vec<SEXP>), Robj>> {
    use rtemis_r8::rules::calc::{AggregateEntry, Aggregates, AggregatesFault, aggregates_fault};
    let one = inherits(aggregates, "r8_calc");
    let names = unsafe { Rf_getAttrib(aggregates, R_NamesSymbol) };
    let tags: Option<Vec<String>> = if one
        || sexptype(aggregates) != extendr_ffi::SEXPTYPE::VECSXP
        || (unsafe { extendr_ffi::Rf_isObject(aggregates) }) != extendr_ffi::Rboolean::FALSE
        || xlen(aggregates) == 0
    {
        None
    } else if is_null(names) {
        Some(vec![String::new(); xlen(aggregates)])
    } else {
        strings(names)
            .into_iter()
            .map(|s| s.map(|s| s.into_owned()))
            .collect()
    };
    let calcs: Vec<SEXP> = match &tags {
        Some(_) => (0..xlen(aggregates))
            .map(|i| unsafe { VECTOR_ELT(aggregates, i as R_xlen_t) })
            .collect(),
        None => Vec::new(),
    };
    // The expression of a `calc()` of text, as `calcs(n(), by = "id")` gives
    // the entry `by`.
    let text =
        |c: SEXP| list_member(c, "call").filter(|&e| sexptype(e) == extendr_ffi::SEXPTYPE::STRSXP);
    let entries: Vec<AggregateEntry<'_>> = tags
        .iter()
        .flatten()
        .zip(&calcs)
        .map(|(name, &c)| AggregateEntry {
            name,
            calc: inherits(c, "r8_calc"),
            text: text(c).is_some(),
        })
        .collect();
    let read = match (one, &tags) {
        (true, _) => Aggregates::OneCalc,
        (false, None) => Aggregates::Other,
        (false, Some(_)) => Aggregates::Entries(&entries),
    };
    let by_inside = |by: SEXP| {
        crate::errors::refusal_of(
            "by_in_aggregates",
            List::from_pairs([
                ("fn", Robj::from(function)),
                ("text", Robj::from(crate::fieldtype::deparse(by))),
            ]),
        )
    };
    let refused = match aggregates_fault(read) {
        None => return Ok(Ok((tags.unwrap_or_default(), calcs))),
        Some(AggregatesFault::OneCalc) => {
            let expr =
                list_member(aggregates, "expr").unwrap_or(unsafe { extendr_ffi::R_NilValue });
            crate::errors::refusal_of(
                "aggregates_not_list",
                List::from_pairs([("text", Robj::from(crate::format::expr_text(expr)?))]),
            )
        }
        Some(AggregatesFault::NotCalcs) => super::wrong_kind("aggregates", "calcs", aggregates)?,
        Some(AggregatesFault::By { at }) if entries[at].calc => {
            by_inside(text(calcs[at]).unwrap_or(calcs[at]))
        }
        Some(AggregatesFault::By { at }) => by_inside(calcs[at]),
        Some(AggregatesFault::NotCalc { at }) => {
            super::wrong_kind(&format!("aggregates[[{}]]", at + 1), "calc", calcs[at])?
        }
    };
    Ok(Err(refused))
}

/// The call of `r8summarize()` of the checked arguments `argv`, `n` of them in
/// the order of `SUMMARIZE.params`, or its refusal, in this order: of
/// `aggregates` (`read_aggregates()`), and of the options of the threads
/// (`super::call_threads()`). A typed function from another session that
/// carries its record, whose declaration the session lacks, is registered
/// first.
fn read_call(
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
) -> Result<std::result::Result<Call, Robj>> {
    if n != SUMMARIZE.params.len() {
        return Err(Error::Other(format!(
            "the body of `r8summarize()` takes {} arguments, and received {n}",
            SUMMARIZE.params.len()
        )));
    }
    let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
    let x = arg(0);
    let (tags, calcs) = match read_aggregates(arg(1), "R8::summarize")? {
        Ok(e) => e,
        Err(refused) => return Ok(Err(refused)),
    };
    let by_arg = arg(2);
    let by = if is_null(by_arg) {
        Vec::new()
    } else {
        texts_of(by_arg)
    };
    let threads = match call_threads(arg(3))? {
        Ok(t) => t,
        Err(refused) => return Ok(Err(refused)),
    };
    let verbosity = unsafe { extendr_ffi::INTEGER_ELT(arg(4), 0) };
    let functions = typed_functions(calcs.iter().copied())?;
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    Ok(Ok(Call {
        x,
        h,
        tags,
        calcs,
        by,
        threads,
        verbosity,
        functions,
    }))
}
