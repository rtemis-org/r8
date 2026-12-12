//! The map of a `calc()` value or of a typed function over the columns of a
//! table, the methods of `r8map()` for a table: `map_columns()`, a function of
//! R8 whose body is in Rust ([`MAP_COLUMNS`]). The routine `native` checks the
//! arguments against the declaration and calls the body, and the function's
//! companions call the bodies of its dry run and its plan; the three bodies
//! read the call alike (`read_call()`). A typed function `f` is mapped as the
//! expression `f(each())`, which the binding builds from the function's
//! declaration (`typed_entry()`). The body computes one value of each column
//! that is not a key for each group (`super::calc_run_traced()`), names each
//! after the column it reads, and assembles the raven of the keys and the
//! computed columns (`super::summary_table()`), as `r8summarize()` does.
//!
//! The map's progress goes to the hook of the option `r8.progress`, and its
//! start and end lines to R's messages (`crate::progress`). While `r8bench()`
//! collects plans, the call's record holds the call of `r8map()`
//! (`crate::bench::called()`), and the computation runs traced; a hook with
//! `stages` takes the plan of the run, which the body keeps and ends.
//!
//! spec: R8/raven#summaries

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use rtemis_r8::ir::notation::notation;
use rtemis_r8::ir::{FieldType, Logic, Operator, ReturnType};
use rtemis_r8::plan::Status;
use rtemis_r8::plan::trace::{finish, stamp};

use super::{
    CalcCall, CalcDone, CalcEntries, CallColumns, Held, KeptPlan, Mode, SummaryColumns, calc_kinds,
    calc_plan, calc_run_traced, call_threads, dry_run_list, key_types, not_held_refusal_of,
    register_carried, result_columns, summary_table, texts_of, typed_functions, with_members,
    with_threads,
};
use crate::progress::Progress;
use crate::rview::{inherits, is_null, list_member};
use crate::typed_calls::{Report, Reported};

/// The row of `map_columns()`, the method of `r8map()` for a table, among
/// R8's functions whose bodies are in Rust (`crate::exports::r8_register_own()`):
/// its body, which the routine `native` calls with the checked arguments, and
/// the bodies of its dry run and its plan, which its companions call through
/// the routine `companion`.
pub(crate) const MAP_COLUMNS: crate::exports::Own = crate::exports::Own {
    name: "R8::map_columns",
    params: &["x", "f", "by", "args", "n_threads", "verbosity"],
    body: map_body,
    dry_run: Some(map_dry_run),
    explain: Some(map_explain),
    generic: Some(MAP),
};

/// The function that the user calls, which a map's plan, messages, progress,
/// and refusals name.
const MAP: &str = "R8::map";

/// The body of `map_columns()`: one row for each group of the rows of the
/// table value `x` by the key columns `by`, or one row without keys, of the
/// keys and one value of each other column, computed by `f`. The frame of the
/// call is read first, before any call of R, for the progress hook and the
/// benchmark's record. A refusal is the slot's (`crate::exports::refuse()`).
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in
/// the order of `MAP_COLUMNS.params`.
unsafe extern "C" fn map_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    let frame = unsafe { extendr_ffi::R_GetCurrentEnv() };
    let start = crate::bench::clock();
    crate::exports::own_status(result, err, || {
        let call = match read_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        call.run(|| call.map(frame, start))
    })
}

/// The dry-run body of `map_columns()`, for `r8dry_run(r8map(...))`: the
/// call's checks and the types of the computed columns from the types of the
/// columns that they read; no expression is evaluated and no typed function
/// called. The result is a list of `result`, the keys and the computed
/// columns, each computed column from the column it reads (R8's
/// `dry_run_columns()`); `rows_after`, 1 without keys, and `NULL` with keys;
/// and `selections`, the columns that the `each()` considers.
///
/// # Safety
///
/// As [`map_body`].
unsafe extern "C" fn map_dry_run(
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
        call.run(|| call.dry_run())
    })
}

/// The body of the plan of `map_columns()`, for `r8explain(r8map(...))`: the
/// call's checks, then the plan of its computation, labeled by the function
/// mapped (`super::calc_plan()`). The result is the plan, a list of `nodes`,
/// with `functions`, the typed functions that the call calls, by qualified
/// name, or `NULL`.
///
/// # Safety
///
/// As [`map_body`].
unsafe extern "C" fn map_explain(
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
        call.run(|| call.explain())
    })
}

/// A call of `map_columns()`, read from its checked arguments: the table value
/// `x` and its table `h`; the entry that the map computes; its label, the
/// typed function's qualified name or the `calc()` value as written; whether
/// the progress hook takes the map's progress, for a typed function; the key
/// columns; the threads of the call; its `verbosity`; and the typed functions
/// that the entry calls, a list by qualified name, `NULL` for none.
struct Call {
    x: SEXP,
    h: Held,
    entries: CalcEntries,
    label: String,
    hooked: bool,
    by: Vec<String>,
    threads: i32,
    verbosity: i32,
    functions: Robj,
}

impl Call {
    /// `f` on the call's threads, under its mode of messages, which the user's
    /// interrupt and R's time limits end where the table is long or the
    /// expression calls typed functions, whose R code may jump.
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

    /// The key columns, as the computation takes them.
    fn keys(&self) -> Vec<&str> {
        self.by.iter().map(String::as_str).collect()
    }

    /// The threads that the computation may use.
    fn threads(&self) -> usize {
        usize::try_from(self.threads).unwrap_or(1).max(1)
    }

    /// The key columns as a character vector, which a refusal of the
    /// computation holds as `by` for R8's `calc_refused()`.
    fn with_by(&self, refused: Robj) -> Robj {
        with_members(refused, &[("by", Robj::from(self.by.clone()))])
    }

    /// The columns that the entry computes, each named after the column it
    /// reads, or the refusal of the entry.
    fn computed(&self) -> std::result::Result<CallColumns, Robj> {
        CallColumns::of_entries(self.x, &self.h, &self.entries, &self.keys(), true)
            .map_err(|refused| self.with_by(refused))
    }

    /// The map, from the frame `frame` of its call, which started at `start`,
    /// seconds on the clock: the progress hook and the lines of a long map
    /// (`Progress::of_map()`), the computed columns, and the raven of the keys
    /// and the computed columns; or the refusal. The end of the progress
    /// follows the result or the refusal; an error of the hook or of a line
    /// is the call's error.
    fn map(&self, frame: SEXP, start: f64) -> Result<std::result::Result<Robj, Robj>> {
        let hook = match crate::progress::hook()? {
            Ok(h) => h,
            Err(refused) => return Ok(Err(refused)),
        };
        let computed = match self.computed() {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        let open = crate::progress::Open::push(self.verbosity);
        let progress = Progress::of_map(
            hook,
            self.hooked,
            &open,
            self.label.clone(),
            &self.functions,
            self.threads() as u64,
            frame,
        )?;
        if crate::bench::run_start().is_some() {
            crate::bench::called(unsafe { crate::bench::caller_call(frame, 2) });
        }
        let keep = progress.as_ref().filter(|p| p.wants_plan()).map(|_| start);
        let keys = self.keys();
        let callers = crate::typed_calls::callers();
        let (done, kept) = calc_run_traced(
            &CalcCall {
                x: self.x,
                h: &self.h,
                keys: &keys,
                computed: &computed,
                summary: true,
                threads: self.threads(),
                functions: &self.functions,
                callers: &callers,
                report: progress.as_ref().map(|p| p as &dyn Report),
                qname: MAP,
            },
            Some(&self.label),
            keep,
        );
        let out = match done {
            // The error of a call whose body is R code, raised in place,
            // fails the map: its begun hook ends `failed` at the frame's exit.
            CalcDone::Jumped { raised } => {
                if raised && let Some(p) = progress.as_ref() {
                    p.failed_on_exit(kept.map(|k| k.plan));
                }
                return Ok(Ok(().into()));
            }
            CalcDone::Refused(refused) => {
                let refused = self.with_by(refused);
                return self.ended(progress.as_ref(), frame, kept, Err(refused));
            }
            CalcDone::Done(out) => out,
        };
        let table = summary_table(
            &self.h,
            &self.by,
            out.first.as_deref(),
            SummaryColumns {
                names: &computed.names,
                vectors: out.columns.iter().map(|c| unsafe { c.get() }).collect(),
                units: &out.units,
                types: &computed.types,
            },
        )?;
        self.ended(progress.as_ref(), frame, kept, table)
    }

    /// The outcome `outcome` of the map, after the end of its progress: the
    /// plan that the call kept, ended `completed` with `assemble` where the
    /// map gave its result, goes to the hook's `stages` with the call of
    /// `r8map()`; the hook's `end` takes `"completed"` or `"failed"`. An error
    /// of the hook is the call's error, and a jump out of it continues.
    fn ended(
        &self,
        progress: Option<&Progress>,
        frame: SEXP,
        kept: Option<KeptPlan>,
        outcome: std::result::Result<Robj, Robj>,
    ) -> Result<std::result::Result<Robj, Robj>> {
        let Some(progress) = progress else {
            return Ok(outcome);
        };
        let completed = outcome.is_ok();
        let plan = match kept {
            Some(k) => match self.plan_of(k, frame, completed)? {
                Ok(p) => Some(p),
                Err(reported) => return Ok(crate::progress::outcome_of(reported)),
            },
            None => None,
        };
        let status = if completed { "completed" } else { "failed" };
        match progress.end(status, plan) {
            Ok(()) => Ok(outcome),
            Err(reported) => Ok(crate::progress::outcome_of(reported)),
        }
    }

    /// The `r8_plan` of the run that the call kept, through R8's `plan_of()`:
    /// where the map gave its result, `assemble` from the end of `gather` to
    /// the time of the call and the call `completed`; the call of `r8map()` from the frame
    /// `frame`; and the typed functions that it calls.
    fn plan_of(
        &self,
        kept: KeptPlan,
        frame: SEXP,
        completed: bool,
    ) -> Result<std::result::Result<Robj, Reported>> {
        let KeptPlan {
            mut plan,
            gathered,
            start,
        } = kept;
        if completed && let Some(gathered) = gathered {
            let now = crate::bench::clock() - start;
            stamp(&mut plan, "assemble", gathered, now);
            finish(&mut plan, Status::Completed, now);
        }
        let nodes = crate::irser::to_r(&plan.nodes).map_err(|e| Error::Other(e.to_string()))?;
        let call = unsafe { crate::bench::caller_call(frame, 2) };
        Ok(crate::progress::plan_of(
            nodes,
            call,
            self.functions.clone(),
        ))
    }

    /// What the call would give: the keys, each from its column, of the type
    /// of its vector, and the computed columns, new, each from the column it
    /// reads, of the types that their expressions infer; the rows, 1 without
    /// keys; and what the `each()` considers.
    fn dry_run(&self) -> Result<std::result::Result<Robj, Robj>> {
        let computed = match self.computed() {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        let kinds = match calc_kinds(self.x, &self.h, &computed, true) {
            Ok(k) => k,
            Err(refused) => return Ok(Err(self.with_by(refused))),
        };
        let k = self.by.len();
        let mut names = self.by.clone();
        names.extend(computed.names.iter().cloned());
        let mut from: Vec<Option<String>> = self.by.iter().cloned().map(Some).collect();
        from.extend(computed.from.iter().cloned());
        let mut types = key_types(&self.h, &self.by);
        types.extend(kinds.iter().map(|(t, _)| notation(t)));
        let mut replaced = vec![false; k];
        replaced.resize(names.len(), true);
        let rows: Robj = if k == 0 { 1.0.into() } else { ().into() };
        let [_, _, selections] = computed.members();
        Ok(Ok(dry_run_list(
            result_columns(names, from, types, replaced),
            rows,
            selections,
        )))
    }

    /// The plan of the call, labeled by the function mapped.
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
            self.threads(),
            MAP,
            Some(&self.label),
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

/// The entry `f(each())` of the map of the typed function `f` over a table's
/// columns, with its qualified name and the list of `f` by that name; or the
/// refusal `not_mappable_function` of a function that the map cannot call: a
/// first parameter without a type (`item_type`), no return type
/// (`return_type`), or a return type that is not a scalar of a column, of
/// `option()` or not (`scalar_return`). A function from another session that
/// carries its record, whose declaration the session lacks, is registered
/// first.
#[allow(clippy::type_complexity)]
fn typed_entry(f: SEXP) -> Result<std::result::Result<(CalcEntries, String, Robj), Robj>> {
    let fobj = unsafe { Robj::from_sexp(f) };
    let name = fobj
        .get_attrib("r8_function")
        .and_then(|n| n.as_str().map(str::to_string))
        .unwrap_or_else(|| "f".to_string());
    register_carried(&[(name.clone(), fobj.clone())])?;
    // The refusal; `returns`, the declared return type in notation, for a
    // return type that is no scalar of a column.
    let refuse_with = |need: &str,
                       returns: Option<String>|
     -> Result<std::result::Result<(CalcEntries, String, Robj), Robj>> {
        Ok(Err(crate::errors::refusal_of(
            "not_mappable_function",
            List::from_pairs([
                ("typed", Robj::from(name.as_str())),
                ("need", Robj::from(need)),
                ("returns", returns.map_or_else(|| ().into(), Robj::from)),
                ("received", fobj.clone()),
            ]),
        )?))
    };
    let refuse = |need: &str| refuse_with(need, None);
    let docs = crate::declare::registry().snapshot();
    let def = rtemis_r8::name::QualifiedName::parse(&name)
        .ok()
        .and_then(|q| rtemis_r8::rules::TypeLookup::function_of(&*docs, &q).cloned());
    let Some(def) = def else {
        return refuse("item_type");
    };
    let Some(item) = def.params.first().filter(|p| p.ty().is_some()) else {
        return refuse("item_type");
    };
    let returns = match &def.return_type {
        Some(ReturnType::Type(t)) => t.as_ref(),
        Some(ReturnType::SelfType(_)) => {
            return refuse_with("scalar_return", Some("its own type".to_string()));
        }
        None => return refuse("return_type"),
    };
    let declared = rtemis_r8::ir::notation::notation(returns);
    let returns = match returns {
        FieldType::Option { inner } => inner.as_ref(),
        t => t,
    };
    let scalar = matches!(
        returns,
        FieldType::Logical
            | FieldType::Integer(_)
            | FieldType::Double(_)
            | FieldType::Character(_)
            | FieldType::Date
            | FieldType::Posixct { .. }
            | FieldType::CivilDatetime
    );
    if !scalar {
        return refuse_with("scalar_return", Some(declared));
    }
    let expr = Logic::Call {
        op: Operator::Call,
        single: false,
        args: vec![
            Logic::String(name.as_str().into()),
            Logic::String(item.name().into()),
            Logic::Call {
                op: Operator::Each,
                single: false,
                args: Vec::new().into(),
            },
        ]
        .into(),
    };
    let functions: Robj = List::from_pairs([(name.as_str(), fobj)]).into();
    Ok(Ok((CalcEntries::of_logic(expr), name, functions)))
}

/// The call of `map_columns()` of the checked arguments `argv`, `n` of them in
/// the order of `MAP_COLUMNS.params`, or its refusal, in this order: of `args`
/// that is not `NULL`, since the columns give every argument
/// (`args_of_table`); of a typed function `f` that the map cannot call
/// (`typed_entry()`); and of the options of the threads
/// (`super::call_threads()`). A `calc()` value's typed functions from another
/// session that carry their records are registered first.
fn read_call(
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
) -> Result<std::result::Result<Call, Robj>> {
    if n != MAP_COLUMNS.params.len() {
        return Err(Error::Other(format!(
            "the body of `map_columns()` takes {} arguments, and received {n}",
            MAP_COLUMNS.params.len()
        )));
    }
    let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
    let x = arg(0);
    let f = arg(1);
    let args = arg(3);
    if !is_null(args) {
        return Ok(Err(crate::errors::refusal_of(
            "args_of_table",
            List::from_pairs([("received", unsafe { Robj::from_sexp(args) })]),
        )?));
    }
    let (entries, label, hooked, functions) = if inherits(f, "r8_calc") {
        let expr = list_member(f, "expr").unwrap_or(unsafe { extendr_ffi::R_NilValue });
        let label = format!("calc({})", crate::format::expr_text(expr)?);
        let functions = typed_functions(std::iter::once(f))?;
        (
            CalcEntries::of_calcs(std::iter::once(("", f))),
            label,
            false,
            functions,
        )
    } else {
        match typed_entry(f)? {
            Ok((entries, name, functions)) => (entries, name, true, functions),
            Err(refused) => return Ok(Err(refused)),
        }
    };
    let by_arg = arg(2);
    let by = if is_null(by_arg) {
        Vec::new()
    } else {
        texts_of(by_arg)
    };
    let threads = match call_threads(arg(4))? {
        Ok(t) => t,
        Err(refused) => return Ok(Err(refused)),
    };
    let verbosity = unsafe { extendr_ffi::INTEGER_ELT(arg(5), 0) };
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    Ok(Ok(Call {
        x,
        h,
        entries,
        label,
        hooked,
        by,
        threads,
        verbosity,
        functions,
    }))
}
