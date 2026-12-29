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
//! An expression that gives a value for each row, such as `each() / max(each())`,
//! computes the columns of the rows of the table, as `r8set()` computes its own, where the
//! call names no keys. A typed function that returns a vector is called by R's
//! `map_items()` on each column, and `r8_map_table()` makes the table of what it returns.
//!
//! The map's progress goes to the hook of the option `r8.progress`, and its
//! start and end lines to R's messages (`crate::progress`). While `r8bench()`
//! collects plans, the call's record holds the call of `r8map()`
//! (`crate::bench::called()`), and the computation runs traced; a hook with
//! `stages` takes the plan of the run, which the body keeps and ends.

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use rtemis_r8::access::ColumnFacts;
use rtemis_r8::plan::Status;
use rtemis_r8::plan::trace::{finish, stamp};

use super::{
    CalcCall, CalcDone, CalcEntries, CallColumns, Held, KeptPlan, Mode, calc_kinds, calc_plan,
    calc_run_traced, call_threads, computed_table, dry_run_list, named_list, not_held_refusal_of,
    register_carried, result_columns, sensitive_at, summary_dry_columns, summary_of, summary_table,
    texts_of, typed_functions, with_members, with_threads,
};
use crate::progress::{Label, Progress};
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
    let frame = crate::caller::current_frame();
    let start = crate::bench::clock();
    crate::exports::own_status(&MAP_COLUMNS, result, err, || {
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
/// columns, each computed column from the column it reads (as
/// `result_columns()` gives them); `rows_after`, 1 without keys, and `NULL` with keys;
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
    crate::exports::own_status(&MAP_COLUMNS, result, err, || {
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
    crate::exports::own_status(&MAP_COLUMNS, result, err, || {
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
    label: Label,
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
            let _mode = Mode::of_call(self.verbosity, false, false, false);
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

    /// Whether each of the columns `computed` has a value for each row of the table: of a
    /// call without keys, where the expression of the first column does.
    fn gives_every_row(&self, computed: &CallColumns) -> bool {
        // A typed function is mapped here where it returns one value.
        let first = computed.logic.first().filter(|_| !self.hooked);
        first.is_some_and(|e| {
            self.by.is_empty()
                && rtemis_r8::rules::calc::gives_every_row(
                    crate::rview::RView::Whole(self.x),
                    self.h.def(),
                    e,
                    &*self.h.docs,
                )
        })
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
        // The plan takes the label where the run is traced, as
        // `calc_run_traced()` traces it.
        let label = match crate::bench::run_start().or(keep) {
            Some(_) => Some(self.label.text()?),
            None => None,
        };
        let keys = self.keys();
        let summary = !self.gives_every_row(&computed);
        let callers = crate::typed_calls::callers();
        let (done, kept) = calc_run_traced(
            &CalcCall {
                x: self.x,
                h: &self.h,
                keys: &keys,
                computed: &computed,
                summary,
                threads: self.threads(),
                functions: &self.functions,
                callers: &callers,
                report: progress.as_ref().map(|p| p as &dyn Report),
                qname: MAP,
            },
            label.as_deref(),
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
        let vectors = out.columns.iter().map(|c| unsafe { c.get() }).collect();
        let summary = summary_of(self.x, &self.h, &keys, &computed, out.types, true);
        let table = summary_table(&self.h, &summary, out.first.as_deref(), vectors, &out.nan)?;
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
    /// that it keeps or of its kind, and the computed columns, new, each from
    /// the column it reads, of the types that their expressions infer
    /// ([`summary_of()`]); the rows, 1 without keys; and what the `each()`
    /// considers.
    fn dry_run(&self) -> Result<std::result::Result<Robj, Robj>> {
        let computed = match self.computed() {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        let of_rows = self.gives_every_row(&computed);
        let kinds = match calc_kinds(self.x, &self.h, &computed, !of_rows) {
            Ok(k) => k,
            Err(refused) => return Ok(Err(self.with_by(refused))),
        };
        let keys = self.keys();
        let summary = summary_of(self.x, &self.h, &keys, &computed, kinds, true);
        let rows: Robj = match keys.is_empty() {
            true if of_rows => (self.h.rows as f64).into(),
            true => 1.0.into(),
            false => ().into(),
        };
        let [_, _, selections] = computed.members();
        Ok(Ok(dry_run_list(
            summary_dry_columns(&summary),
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
            !self.gives_every_row(&computed),
            self.threads(),
            MAP,
            Some(&self.label.text()?),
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

/// The qualified name of the typed function `f`, its attribute `r8_function`,
/// or `"f"` for a function without one, and `g` of its declaration, `None`
/// where the session declares no function of the name. A function from
/// another session that carries its record, whose declaration the session
/// lacks, is registered first.
fn with_declaration<T>(
    f: &Robj,
    g: impl FnOnce(String, Option<&rtemis_r8::ir::FunctionDef>) -> Result<T>,
) -> Result<T> {
    let name = f
        .get_attrib("r8_function")
        .and_then(|n| n.as_str().map(str::to_string))
        .unwrap_or_else(|| "f".to_string());
    register_carried(&[(name.clone(), f.clone())])?;
    let docs = crate::declare::registry().snapshot();
    let def = rtemis_r8::name::QualifiedName::parse(&name)
        .ok()
        .and_then(|q| rtemis_r8::rules::TypeLookup::function_of(&*docs, &q));
    g(name, def)
}

/// The refusal of the relation `r`, which R's `table_result()` raises.
fn relation_refusal(r: &rtemis_r8::diagnostic::relations::Relation) -> Robj {
    super::refusal(&rtemis_r8::diagnostic::Diagnostic::refusal(
        r,
        &rtemis_r8::problem::RSyntax,
    ))
}

/// The entry `f(each())` of the map of the typed function `f` over a table's
/// columns, with its qualified name and the list of `f` by that name; or the
/// refusal `not_mappable_function` of a function that the map cannot call
/// (`rtemis_r8::rules::each::map_entry()`), of the declaration that
/// [`with_declaration()`] finds.
#[allow(clippy::type_complexity)]
fn typed_entry(f: SEXP) -> Result<std::result::Result<(CalcEntries, String, Robj), Robj>> {
    let fobj = unsafe { Robj::from_sexp(f) };
    with_declaration(&fobj, |name, def| {
        Ok(
            match rtemis_r8::rules::each::map_entry(&name, def, &rtemis_r8::problem::RSyntax) {
                Ok(expr) => {
                    let functions: Robj = List::from_pairs([(name.as_str(), fobj.clone())]).into();
                    Ok((CalcEntries::of_logic(expr), name, functions))
                }
                Err(e) => Err(relation_refusal(
                    &e.relation(name, crate::diagnostic::received_of(f)),
                )),
            },
        )
    })
}

/// Whether a map of the typed function `f` over the columns of a table gives a column for
/// each (`rtemis_r8::rules::each::MapSignature::column()`).
///
/// @param f The typed function.
/// @return Logical.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_returns_column(f: Robj) -> Result<bool> {
    with_declaration(&f, |_, def| {
        let sig = rtemis_r8::rules::each::map_signature(def);
        Ok(sig.is_ok_and(|sig| sig.column().is_some()))
    })
}

/// The columns of the dry run of the map of the typed function `f`, which returns a
/// vector, over the columns of the table `x`: each new, from the column of its name, of the
/// type of the values that `f` declares. The rows are those of the values, which a run
/// alone knows.
///
/// @param x An R8 table.
/// @param f The typed function.
/// @return List: `result`, `rows_after`, and `selections`, for R's `changes_of()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_map_table_dry_run(x: Robj, f: Robj) -> Result<Robj> {
    let ty = with_declaration(&f, |_, def| {
        let sig = rtemis_r8::rules::each::map_signature(def).ok();
        let ty = sig.as_ref().and_then(|sig| sig.column());
        Ok(ty.map(|t| rtemis_r8::ir::notation::notation(t, &rtemis_r8::problem::RSyntax)))
    })?;
    let h = Held::of(unsafe { x.get() }).map_err(super::fail)?;
    let names: Vec<&str> = h.names.iter().map(|n| &**n).collect();
    let types = vec![ty.unwrap_or_default(); names.len()];
    let replaced = vec![true; names.len()];
    let result = result_columns(names.clone().into(), names.into(), types.into(), replaced);
    Ok(dry_run_list(result, ().into(), ().into()))
}

/// The raven of the vectors that a typed function returned for the columns of a table, each
/// under the name of its column. The raven has the rows of the vectors, and no type, rule,
/// unit, or description of the table. A column computed from a sensitive one is sensitive.
///
/// @param x The table mapped.
/// @param values List: The vector returned for each column, in order.
/// @param name Character: The typed function's qualified name.
/// @return The raven; or the refusal, of class `r8_refused`, of vectors that differ in
///   length (`map_lengths`), or the problems of the raven, of class `r8_problems`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_map_table(x: Robj, values: Robj, name: &str) -> Result<Robj> {
    let h = Held::of(unsafe { x.get() }).map_err(super::fail)?;
    let vectors: Vec<SEXP> = (0..h.names.len())
        .map(|i| unsafe { extendr_ffi::VECTOR_ELT(values.get(), i as extendr_ffi::R_xlen_t) })
        .collect();
    let lengths = vectors
        .iter()
        .map(|v| unsafe { extendr_ffi::Rf_xlength(*v) } as u64);
    let names: Vec<&str> = h.names.iter().map(|n| &**n).collect();
    let lengths = names.iter().copied().zip(lengths);
    if let Err(r) = rtemis_r8::rules::each::mapped_rows(name, lengths) {
        return Ok(relation_refusal(&r));
    }
    let facts = sensitive_at(&h).map(|i| {
        let mut of = ColumnFacts::default();
        of.sensitive = true;
        (names[i].to_string(), of)
    });
    let columns = named_list(&vectors, &names);
    let made = computed_table(
        columns,
        facts.collect(),
        Default::default(),
        &|m| m,
        &|_| {},
        &[],
    )?;
    Ok(made.unwrap_or_else(|refused| refused))
}

/// The checked signature of the typed function `f` of a map over the items
/// of `x`, a list or an atomic vector, or over the columns of a table, each of which `f`
/// gives as a vector, or its refusal, in this order: a `by`
/// that is not `NULL` (`by_of_items`, `by_of_columns`); a table that is out of date or damaged; the option `r8.math` and `n_threads`
/// (`super::call_threads()`); a function that the map cannot call
/// (`not_mappable_function`, `rtemis_r8::rules::each::map_signature()`), of
/// the declaration that `with_declaration()` finds; `args` that is not a
/// list whose names are all given and nonempty (`args`); a name of `args`
/// given twice (`name_repeated`), the parameter of the items
/// (`not_mappable_function`), or a name of no other parameter
/// (`unknown_parameter`), as `rtemis_r8::rules::each::items_arguments()`
/// orders them; and a constant that the type of its parameter does not take,
/// checked also where `x` holds no item.
///
/// @param x The list, the atomic vector, or the table.
/// @param f The typed function.
/// @param by The argument `by`.
/// @param n_threads The argument `n_threads`.
/// @param args Optional named list: The constant arguments of every call.
/// @return List: `name`, the function's qualified name; `item`, the name of
///   the parameter that takes each item; and `kind`, the kind of the vector
///   that collects the results, one of `"logical"`, `"integer"`, `"double"`,
///   `"character"`, `"date"`, `"posixct"`, `"civil_datetime"`, and `"list"`;
///   and `zone`, the zone of the date-times returned, `""` where it is unset
///   and for another kind. Otherwise the refusal, of class `r8_refused` or `r8_problems`, which R's
///   `table_result()` raises; or the problems of the constants, of class
///   `r8_problems` with the element `function`, the function's name.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_map_signature(x: Robj, f: Robj, by: Robj, n_threads: Robj, args: Robj) -> Result<Robj> {
    use rtemis_r8::diagnostic::relations::Relation;
    use rtemis_r8::rules::each::{items_arguments, map_signature};
    let received = |x: &Robj| crate::diagnostic::received_of(unsafe { x.get() });
    if !by.is_null() {
        let r = match inherits(unsafe { x.get() }, "r8_table") {
            true => Relation::ByOfColumns {
                function: with_declaration(&f, |name, _| Ok(name))?,
                keys: crate::traits::strings_given(unsafe { by.get() }).unwrap_or_default(),
                received: received(&by),
            },
            false => Relation::ByOfItems {
                received: received(&x),
            },
        };
        return Ok(relation_refusal(&r));
    }
    // A table that its functions refuse is refused before the calls of `f`.
    if inherits(unsafe { x.get() }, "r8_table")
        && let Err(e) = Held::from_value(unsafe { x.get() })
    {
        return Ok(not_held_refusal_of(e, "x", unsafe { x.get() }));
    }
    if let Err(refused) = call_threads(unsafe { n_threads.get() })? {
        return Ok(refused);
    }
    let a = unsafe { args.get() };
    let names = crate::rview::strings(crate::rview::attr(a, crate::rview::sym_names()));
    let values = if is_null(a) {
        Some(List::new(0))
    } else {
        args.as_list().filter(|l| {
            !args.is_object()
                && names.len() == l.len()
                && names
                    .iter()
                    .all(|n| n.as_ref().is_some_and(|n| !n.is_empty()))
        })
    };
    with_declaration(&f, |name, def| {
        let sig = match map_signature(def) {
            Ok(sig) => sig,
            Err(e) => return Ok(relation_refusal(&e.relation(name, received(&f)))),
        };
        let Some(values) = values else {
            let wrong = rtemis_r8::diagnostic::facts::WrongKind {
                argument: "args".to_string(),
                takes: rtemis_r8::diagnostic::facts::Takes::Args,
                received: received(&args),
            };
            return Ok(super::refusal(&wrong.record(&rtemis_r8::problem::RSyntax)));
        };
        let keys: Vec<&str> = names.iter().flatten().map(|n| &**n).collect();
        if let Err(e) = items_arguments(&sig, &keys) {
            let r = e.relation(name, &sig, |k| received(&Robj::from(k)), || received(&f));
            return Ok(relation_refusal(&r));
        }
        let kind = sig.kind().map_or("list", |k| k.column_kind().base_type());
        let item = sig.item.to_string();
        let zone = sig.zone().unwrap_or_default().to_string();
        if let Some(problems) = crate::signature::constants_problems(&name, &values)? {
            let function = Robj::from(name.as_str());
            return Ok(with_members(problems, &[("function", function)]));
        }
        Ok(list!(name = name, item = item, kind = kind, zone = zone).into())
    })
}

extendr_module! {
    mod map;
    fn r8_map_signature;
    fn r8_map_table;
    fn r8_map_table_dry_run;
    fn r8_returns_column;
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
        )));
    }
    let (entries, label, hooked, functions) = if inherits(f, "r8_calc") {
        let expr = list_member(f, "expr").unwrap_or(unsafe { extendr_ffi::R_NilValue });
        let functions = typed_functions(std::iter::once(f))?;
        (
            CalcEntries::of_calcs(std::iter::once(("", f))),
            Label::Calc(expr),
            false,
            functions,
        )
    } else {
        match typed_entry(f)? {
            Ok((entries, name, functions)) => (entries, Label::Name(name), true, functions),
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
