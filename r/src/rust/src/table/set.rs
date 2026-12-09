//! The columns that `r8set()` adds or replaces, a function of R8 whose body is
//! in Rust ([`SET`]): the routine `native` checks the arguments against the
//! declaration and calls the body, and the function's companions call the
//! bodies of its dry run and its plan; the three bodies read the call alike
//! (`read_call()`). The body computes the columns of the `calc()` entries
//! (`super::calc_run()`) and sets them with the vectors of the call, in the
//! order of the entries (`super::set_columns()`), under the permissions of the
//! call (`reorder_levels`, `round_to_microsecond`) and the mode of its
//! messages (`crate::conversion`). While `r8bench()` collects plans, a call
//! that computes columns runs its computation traced and records its plan
//! with the times of its stages (`crate::bench`).
//!
//! spec: R8/raven#operations

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{R_NamesSymbol, R_xlen_t, Rf_getAttrib, VECTOR_ELT};
use rtemis_r8::diagnostic::facts::{Takes, WrongKind};
use rtemis_r8::plan::Status;
use rtemis_r8::plan::trace::{finish, stamp};
use rtemis_r8::problem::RSyntax;

use super::{
    CalcCall, CalcDone, CalcEntries, CalcTrace, CallColumns, Held, about_columns, calc_kinds,
    calc_plan, calc_run, call_threads, check_set_columns, extra_type, not_held_refusal_of, refusal,
    set_columns, texts_of, with_members, with_threads,
};
use crate::rview::{inherits, is_null, list_member, sexptype, strings, xlen};

/// The row of `r8set()` among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`): its body, which the routine `native`
/// calls with the checked arguments, and the bodies of its dry run and its
/// plan, which its companions call through the routine `companion`.
pub(crate) const SET: crate::exports::Own = crate::exports::Own {
    name: "R8::set",
    params: &[
        "x",
        "values",
        "by",
        "n_threads",
        "reorder_levels",
        "round_to_microsecond",
        "verbosity",
    ],
    body: set_body,
    dry_run: Some(set_dry_run),
    explain: Some(set_explain),
    companions: true,
    generic: None,
};

/// The body of `r8set()`: the table value `x` with the columns of `values`
/// added or replaced, each vector as it is given and each `calc()` entry
/// computed over the rows of `x`, by the groups of `by` for its aggregates.
/// The changes that the stored forms of the columns make, and the calls of
/// typed functions whose body is R code, are noted for the call's message,
/// which the routine `native` raises at the call's `verbosity`. A refusal is
/// the slot's (`crate::exports::refuse()`).
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in
/// the order of `SET.params`.
unsafe extern "C" fn set_body(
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
        call.run(|| call.set())
    })
}

/// The dry-run body of `r8set()`, for `r8dry_run(r8set(...))`: the call's
/// checks, the vectors checked as the call checks them, and the types of the
/// computed columns from the types of the columns that they read; no
/// expression is evaluated and no column is set. The result is a list of
/// `result`, the columns of the result (R8's `dry_run_columns()`); `rows_after`,
/// the rows of `x`; and `selections`, the columns that each `each()`
/// considers, by the position of its entry among `values`, `NULL` for a call
/// without one.
///
/// # Safety
///
/// As [`set_body`].
unsafe extern "C" fn set_dry_run(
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

/// The body of the plan of `r8set()`, for `r8explain(r8set(...))`: the
/// call's checks, then the plan of its computation, which reads the table,
/// checks the keys, numbers the groups, and compiles the expressions
/// (`super::calc_plan()`); a call without `calc()` entries gives the plan of
/// `check`, `compile`, and `assemble`. The result is the plan, a list of
/// `nodes`, with `functions`, the typed functions that the expressions call,
/// by qualified name, or `NULL`.
///
/// # Safety
///
/// As [`set_body`].
unsafe extern "C" fn set_explain(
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

/// An entry of `values`.
enum Value {
    /// A vector, the cells of one column.
    Vector(SEXP),
    /// A `calc()` value: an expression over the columns of the table.
    Calc(SEXP),
}

/// A column of the result of a call, in the order of the entries.
#[derive(Clone, Copy)]
enum Column {
    /// The vector of an entry.
    Vector(SEXP),
    /// The computed column at this place among the columns of the `calc()`
    /// entries.
    Computed(usize),
}

/// A call of `r8set()`, read from its checked arguments: the table value `x`
/// and its table `h`; the entries of `values` and their names, `""` for an
/// unnamed `calc()`; the key columns; the threads of the call; the permissions
/// `reorder_levels` and `round_to_microsecond`; the call's `verbosity`; and the
/// typed functions that the `calc()` entries call, a list by qualified name,
/// `NULL` for none.
struct Call {
    x: SEXP,
    h: Held,
    tags: Vec<String>,
    values: Vec<Value>,
    by: Vec<String>,
    threads: i32,
    reorder_levels: bool,
    round_to_microsecond: bool,
    verbosity: i32,
    functions: Robj,
}

/// The mode of the messages of a running call and its permissions, entered
/// for the call's length (`crate::conversion::r8_conversion_enter()`); the
/// state before returns as the call's frames return, also where they unwind.
struct Mode(std::os::raw::c_int);

impl Drop for Mode {
    fn drop(&mut self) {
        crate::conversion::r8_conversion_leave(self.0);
    }
}

impl Call {
    /// `f` on the call's threads, under its mode of messages and its
    /// permissions, which the user's interrupt and R's time limits end where
    /// the table is long or the expressions call typed functions, whose R code
    /// may jump.
    fn run(
        &self,
        f: impl FnOnce() -> Result<std::result::Result<Robj, Robj>>,
    ) -> Result<std::result::Result<Robj, Robj>> {
        // Verbosity 0 adds no change to the call's message; any other, every
        // change. spec: R8/class-system#validation
        let mode = if self.verbosity == 0 { 2 } else { 0 };
        let _mode = Mode(crate::conversion::r8_conversion_enter(
            mode,
            self.reorder_levels.into(),
            self.round_to_microsecond.into(),
            0,
            0,
            0,
        ));
        let calls = !self.functions.is_null();
        let long = crate::interrupt::long(self.x);
        with_threads(self.threads, || {
            crate::interrupt::interruptible_if(calls || long, f)
        })
    }

    /// The `calc()` entries, as the computation takes them, each named by its
    /// entry's name.
    fn entries(&self) -> CalcEntries {
        let mut entries = CalcEntries {
            exprs: Vec::new(),
            names: Vec::new(),
            given: Vec::new(),
            stated: Vec::new(),
        };
        for (tag, v) in self.tags.iter().zip(&self.values) {
            let Value::Calc(c) = *v else { continue };
            let member = |name: &str| list_member(c, name).filter(|m| !is_null(*m));
            entries
                .exprs
                .push(member("expr").unwrap_or(unsafe { extendr_ffi::R_NilValue }));
            entries.names.push(tag.clone());
            entries.given.push(member("names").map(texts_of));
            entries
                .stated
                .push(member("type").and_then(|t| crate::fieldtype::field_type(t).ok()));
        }
        entries
    }

    /// Whether an entry is a `calc()` value.
    fn computes(&self) -> bool {
        self.values.iter().any(|v| matches!(v, Value::Calc(_)))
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

    /// The call's columns, in the order of its entries: each vector under its
    /// name, and each `calc()` entry's columns under their names, as
    /// `computed` names them, or none without `computed`; or the refusal of a
    /// name that two columns take (`name_repeated`), where an entry computes
    /// columns.
    fn columns<'a>(
        &'a self,
        computed: Option<&'a CallColumns>,
    ) -> Result<std::result::Result<Vec<(&'a str, Column)>, Robj>> {
        let mut out = Vec::with_capacity(self.values.len());
        let mut at = 0;
        let mut entry = 0;
        for (tag, v) in self.tags.iter().zip(&self.values) {
            match *v {
                Value::Vector(v) => out.push((tag.as_str(), Column::Vector(v))),
                Value::Calc(_) => {
                    let Some(c) = computed else { continue };
                    while at < c.names.len() && c.entry[at] == entry {
                        out.push((c.names[at].as_str(), Column::Computed(at)));
                        at += 1;
                    }
                    entry += 1;
                }
            }
        }
        if computed.is_some()
            && let Some(name) = repeated(out.iter().map(|(k, _)| *k))
        {
            return Ok(Err(name_repeated(name)?));
        }
        Ok(Ok(out))
    }

    /// The call: the computed columns, then the table value with every column
    /// set, or the refusal.
    fn set(&self) -> Result<std::result::Result<Robj, Robj>> {
        if self.values.is_empty() {
            return Ok(Ok(unsafe { Robj::from_sexp(self.x) }));
        }
        let keys = self.keys();
        let mut computed_columns = None;
        let mut out = None;
        if self.computes() {
            let computed =
                match CallColumns::of_entries(self.x, &self.h, &self.entries(), &keys, false) {
                    Ok(c) => c,
                    Err(refused) => return Ok(Err(self.with_by(refused))),
                };
            // A run whose plan a collector takes traces its stages, the checks
            // before it in `check`.
            let start = crate::bench::run_start();
            let before = start.map(|s| crate::bench::clock() - s);
            let trace = before.map(|before| CalcTrace {
                name: SET.name.to_string(),
                label: None,
                before,
            });
            let callers = crate::typed_calls::callers();
            let (done, plan) = calc_run(
                &CalcCall {
                    x: self.x,
                    h: &self.h,
                    keys: &keys,
                    computed: &computed,
                    summary: false,
                    threads: usize::try_from(self.threads).unwrap_or(1).max(1),
                    functions: &self.functions,
                    callers: &callers,
                    qname: SET.name,
                },
                trace,
            );
            let traced = start.zip(before).zip(plan);
            match done {
                CalcDone::Jumped => return Ok(Ok(().into())),
                CalcDone::Refused(refused) => {
                    if let Some(((s, before), mut plan)) = traced {
                        let end = crate::bench::clock() - s;
                        stamp(&mut plan, "check", 0.0, before);
                        finish(&mut plan, Status::Failed, end);
                        crate::bench::calls(self.functions.clone());
                        crate::bench::refused(plan, end);
                    }
                    return Ok(Err(self.with_by(refused)));
                }
                CalcDone::Done(c) => {
                    if let Some(((s, before), mut plan)) = traced {
                        stamp(&mut plan, "check", 0.0, before);
                        crate::bench::calls(self.functions.clone());
                        crate::bench::ran(plan, crate::bench::clock() - s);
                    }
                    out = Some(c);
                }
            }
            computed_columns = Some(computed);
        }
        let columns = match self.columns(computed_columns.as_ref())? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        let n = columns.len();
        let (mut names, mut vectors) = (Vec::with_capacity(n), Vec::with_capacity(n));
        let (mut finite, mut types, mut units) = (
            Vec::with_capacity(n),
            Vec::with_capacity(n),
            Vec::with_capacity(n),
        );
        for &(name, column) in &columns {
            names.push(name);
            match (column, &out, &computed_columns) {
                (Column::Computed(k), Some(o), Some(c)) => {
                    vectors.push(unsafe { o.columns[k].get() });
                    finite.push(o.finite[k]);
                    types.push(c.types[k].clone());
                    units.push(o.units[k].clone());
                }
                (Column::Vector(v), _, _) => {
                    vectors.push(v);
                    finite.push(false);
                    types.push(None);
                    units.push(None);
                }
                (Column::Computed(_), _, _) => {
                    return Err(Error::Other(
                        "a computed column of `r8set()` without its computation".to_string(),
                    ));
                }
            }
        }
        match set_columns(self.x, &names, &vectors, &finite, &types, &units)? {
            Ok(v) => Ok(Ok(v)),
            Err(errors) => Ok(Err(self.problems(&errors, &names, &vectors)?)),
        }
    }

    /// The problems `errors` of the columns `vectors`, named `names`, with the
    /// facts of their message for R8's `table_result()` (`construct_error()`):
    /// `context`, a list of `inputs`, the columns by name; `assign_op`,
    /// `"r8set"`; `flags`, `"calc"` where an entry computes columns; and
    /// `column`, the name of the one column of a call of one column.
    fn problems(
        &self,
        errors: &[rtemis_r8::validate::ValueError],
        names: &[&str],
        vectors: &[SEXP],
    ) -> Result<Robj> {
        let p = crate::construct::problems(errors)?;
        let inputs = List::from_pairs(
            names
                .iter()
                .zip(vectors)
                .map(|(k, &v)| (*k, unsafe { Robj::from_sexp(v) })),
        );
        let flags: Robj = if self.computes() {
            "calc".into()
        } else {
            ().into()
        };
        let column: Robj = if names.len() == 1 {
            names[0].into()
        } else {
            ().into()
        };
        let context = list!(
            inputs = inputs,
            assign_op = "r8set",
            flags = flags,
            column = column
        );
        Ok(with_members(p, &[("context", context.into())]))
    }

    /// What the call would change: the columns of the result, by name, with
    /// the column of `x` that each comes from, its type, and whether its
    /// values are new; the rows; and what each `each()` considers. The vectors
    /// are checked as the call checks them.
    fn dry_run(&self) -> Result<std::result::Result<Robj, Robj>> {
        let (about, _) = about_columns(self.x)?;
        let (held_names, held_types, declared) = (
            strings_of(&about[0]),
            strings_of(&about[2]),
            about[7]
                .as_logical_slice()
                .map(|l| l.iter().map(|b| b.is_true()).collect::<Vec<_>>()),
        );
        let declared = declared.unwrap_or_default();
        let rows = self.h.rows as f64;
        let result = |names: Vec<String>,
                      from: Vec<Option<String>>,
                      ty: Vec<String>,
                      replaced: Vec<bool>|
         -> Robj {
            let from: Strings = from
                .into_iter()
                .map(|f| f.map_or_else(Rstr::na, Rstr::from))
                .collect();
            List::from_pairs([
                ("name", Robj::from(names)),
                ("from", from.into()),
                ("type", Robj::from(ty)),
                ("replaced", Robj::from(replaced)),
            ])
            .into()
        };
        if self.values.is_empty() {
            let n = held_names.len();
            let from = held_names.iter().cloned().map(Some).collect();
            return Ok(Ok(dry_run_list(
                result(held_names, from, held_types, vec![false; n]),
                rows,
                ().into(),
            )));
        }
        let keys = self.keys();
        let mut computed_columns = None;
        let mut kinds = Vec::new();
        let mut selections: Robj = ().into();
        if self.computes() {
            let computed =
                match CallColumns::of_entries(self.x, &self.h, &self.entries(), &keys, false) {
                    Ok(c) => c,
                    Err(refused) => return Ok(Err(self.with_by(refused))),
                };
            kinds = match calc_kinds(self.x, &self.h, &computed, false) {
                Ok(k) => k,
                Err(refused) => return Ok(Err(self.with_by(refused))),
            };
            selections = self.selections(&computed);
            computed_columns = Some(computed);
        }
        let columns = match self.columns(computed_columns.as_ref())? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        // The vectors, checked as the call checks them; the rules that read a
        // computed column are left out.
        let (mut given_names, mut given_vectors, mut pending) =
            (Vec::new(), Vec::new(), Vec::new());
        for &(k, column) in &columns {
            match column {
                Column::Vector(v) => {
                    given_names.push(k);
                    given_vectors.push(v);
                }
                Column::Computed(_) => pending.push(k),
            }
        }
        if let Err(errors) = check_set_columns(self.x, &given_names, &given_vectors, &pending)? {
            return Ok(Err(self.problems(&errors, &given_names, &given_vectors)?));
        }
        let types: Vec<String> = columns
            .iter()
            .map(|&(name, column)| {
                // A declared column keeps its type, against which its values
                // are checked.
                if let Some(i) = held_names.iter().position(|h| h == name)
                    && declared.get(i).copied().unwrap_or(false)
                {
                    return held_types[i].clone();
                }
                match column {
                    Column::Computed(k) => kinds[k].0.clone(),
                    Column::Vector(v) => extra_type(v, name)
                        .map_or_else(|_| String::new(), |t| rtemis_r8::ir::notation::notation(&t)),
                }
            })
            .collect();
        let mut names = held_names.clone();
        let mut from: Vec<Option<String>> = held_names.iter().cloned().map(Some).collect();
        let mut ty = held_types.clone();
        let mut replaced = vec![false; held_names.len()];
        for ((name, _), t) in columns.iter().zip(types) {
            match held_names.iter().position(|h| h == name) {
                Some(i) => {
                    ty[i] = t;
                    replaced[i] = true;
                }
                None => {
                    names.push(name.to_string());
                    from.push(None);
                    ty.push(t);
                    replaced.push(true);
                }
            }
        }
        Ok(Ok(dry_run_list(
            result(names, from, ty, replaced),
            rows,
            selections,
        )))
    }

    /// The columns that the `each()` values of the entries consider, as
    /// `CallColumns::members()` gives them, each by the position of its entry
    /// among `values`, from 1; `NULL` for a call without `each()`.
    fn selections(&self, computed: &CallColumns) -> Robj {
        let [_, _, selections] = computed.members();
        if selections.is_null() {
            return selections;
        }
        // The position of each `calc()` entry among every entry of the call.
        let at: Vec<i32> = self
            .values
            .iter()
            .enumerate()
            .filter(|(_, v)| matches!(v, Value::Calc(_)))
            .map(|(i, _)| i as i32 + 1)
            .collect();
        let entry: Vec<i32> = crate::rview::element(&selections, "entry")
            .as_integer_slice()
            .unwrap_or_default()
            .iter()
            .map(|&e| at.get((e - 1) as usize).copied().unwrap_or(e))
            .collect();
        let mut out = selections;
        if let Some(mut l) = out.as_list() {
            let _ = l.set_elt(0, entry.into());
            out = l.into();
        }
        out
    }

    /// The plan of the call.
    fn explain(&self) -> Result<std::result::Result<Robj, Robj>> {
        let keys = if self.values.is_empty() {
            Vec::new()
        } else {
            self.keys()
        };
        let entries = if self.values.is_empty() {
            CalcEntries {
                exprs: Vec::new(),
                names: Vec::new(),
                given: Vec::new(),
                stated: Vec::new(),
            }
        } else {
            self.entries()
        };
        let computed = match CallColumns::of_entries(self.x, &self.h, &entries, &keys, false) {
            Ok(c) => c,
            Err(refused) => return Ok(Err(self.with_by(refused))),
        };
        match calc_plan(
            self.x,
            &self.h,
            &keys,
            &computed,
            false,
            usize::try_from(self.threads).unwrap_or(1).max(1),
            SET.name,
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

/// The description of a dry run: `result`, `rows_after`, and `selections`.
fn dry_run_list(result: Robj, rows: f64, selections: Robj) -> Robj {
    list!(result = result, rows_after = rows, selections = selections).into()
}

/// The strings of the character vector `x`, `""` for a missing one.
fn strings_of(x: &Robj) -> Vec<String> {
    texts_of(unsafe { x.get() })
}

/// The first name that `names` holds twice, at its second place.
fn repeated<'a>(names: impl Iterator<Item = &'a str>) -> Option<&'a str> {
    let mut seen = std::collections::HashSet::new();
    names.into_iter().find(|k| !seen.insert(*k))
}

/// The refusal of the name `name` that two columns of `values` take.
fn name_repeated(name: &str) -> Result<Robj> {
    crate::errors::refusal_of(
        "name_repeated",
        List::from_pairs([
            ("argument", Robj::from("values")),
            ("name", Robj::from(name)),
            ("received", Robj::from(name)),
        ]),
    )
}

/// The call of `r8set()` of the checked arguments `argv`, `n` of them in the
/// order of `SET.params`, or its refusal, in this order: of `values` that is
/// not a list without a class whose names are present (`not_values`), of an
/// entry that is `NULL` (`column_null`), of a vector without a name
/// (`values_unnamed`), of a name that two vectors take (`name_repeated`), of
/// `by` without a `calc()` entry (`by_without_aggregate`), and of the options
/// of the threads (`super::call_threads()`). A call without entries reads no
/// other argument. A typed function from another session that carries its
/// record, whose declaration the session lacks, is registered first.
fn read_call(
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
) -> Result<std::result::Result<Call, Robj>> {
    if n != SET.params.len() {
        return Err(Error::Other(format!(
            "the body of `r8set()` takes {} arguments, and received {n}",
            SET.params.len()
        )));
    }
    let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
    let x = arg(0);
    let values = arg(1);
    let names = unsafe { Rf_getAttrib(values, R_NamesSymbol) };
    let tags: Option<Vec<String>> = if sexptype(values) != extendr_ffi::SEXPTYPE::VECSXP
        || (unsafe { extendr_ffi::Rf_isObject(values) }) != extendr_ffi::Rboolean::FALSE
    {
        None
    } else if is_null(names) {
        Some(vec![String::new(); xlen(values)])
    } else {
        strings(names)
            .into_iter()
            .map(|s| s.map(|s| s.into_owned()))
            .collect()
    };
    let Some(tags) = tags else {
        let d = WrongKind {
            argument: "values".to_string(),
            takes: Takes::from_key("values")
                .ok_or_else(|| Error::Other("no kind of argument `values`".to_string()))?,
            received: crate::diagnostic::received_of(values),
        }
        .record(&RSyntax);
        return Ok(Err(refusal(&d)));
    };
    let elements: Vec<SEXP> = (0..xlen(values))
        .map(|i| unsafe { VECTOR_ELT(values, i as R_xlen_t) })
        .collect();
    if let Some(i) = elements.iter().position(|&v| is_null(v)) {
        let name = if tags[i].is_empty() {
            (i + 1).to_string()
        } else {
            tags[i].clone()
        };
        return Ok(Err(crate::errors::refusal_of(
            "column_null",
            List::from_pairs([("name", Robj::from(name)), ("received", Robj::from(()))]),
        )?));
    }
    let values: Vec<Value> = elements
        .iter()
        .map(|&v| {
            if inherits(v, "r8_calc") {
                Value::Calc(v)
            } else {
                Value::Vector(v)
            }
        })
        .collect();
    if let Some(i) = values
        .iter()
        .zip(&tags)
        .position(|(v, t)| matches!(v, Value::Vector(_)) && t.is_empty())
    {
        return Ok(Err(crate::errors::refusal_of(
            "values_unnamed",
            List::from_pairs([("i", Robj::from(i as i32 + 1))]),
        )?));
    }
    // The names of the vectors, before a run; with the computed columns',
    // after.
    let vector_names = values
        .iter()
        .zip(&tags)
        .filter(|(v, _)| matches!(v, Value::Vector(_)))
        .map(|(_, t)| t.as_str());
    if let Some(name) = repeated(vector_names) {
        return Ok(Err(name_repeated(name)?));
    }
    let computes = values.iter().any(|v| matches!(v, Value::Calc(_)));
    let by_arg = arg(2);
    let by = if is_null(by_arg) {
        Vec::new()
    } else {
        texts_of(by_arg)
    };
    if !values.is_empty() && !by.is_empty() && !computes {
        return Ok(Err(crate::errors::refusal_of(
            "by_without_aggregate",
            List::from_pairs([("received", Robj::from(by.clone()))]),
        )?));
    }
    let threads = match call_threads(arg(3))? {
        Ok(t) => t,
        Err(refused) => return Ok(Err(refused)),
    };
    let flag = |k: usize| unsafe { extendr_ffi::LOGICAL_ELT(arg(k), 0) } == 1;
    let verbosity = unsafe { extendr_ffi::INTEGER_ELT(arg(6), 0) };
    let functions = typed_functions(&values)?;
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    Ok(Ok(Call {
        x,
        h,
        tags,
        values,
        by,
        threads,
        reorder_levels: flag(4),
        round_to_microsecond: flag(5),
        verbosity,
        functions,
    }))
}

/// The typed functions that the `calc()` entries of `values` call, each once,
/// a list by qualified name, or `NULL` for none. A function from another
/// session carries its record, which R8's `register_records()` registers where
/// the session lacks its declaration.
fn typed_functions(values: &[Value]) -> Result<Robj> {
    let mut pairs: Vec<(String, Robj)> = Vec::new();
    for v in values {
        let Value::Calc(c) = *v else { continue };
        let Some(fs) = list_member(c, "functions").filter(|f| !is_null(*f)) else {
            continue;
        };
        let fs = unsafe { Robj::from_sexp(fs) };
        let Some(l) = fs.as_list() else { continue };
        for (name, f) in l.iter() {
            if !pairs.iter().any(|(n, _)| n == name) {
                pairs.push((name.to_string(), f));
            }
        }
    }
    if pairs.is_empty() {
        return Ok(().into());
    }
    let docs = crate::declare::registry().snapshot();
    for (name, f) in &pairs {
        let known = rtemis_r8::name::QualifiedName::parse(name)
            .ok()
            .is_some_and(|q| rtemis_r8::rules::TypeLookup::function_of(&*docs, &q).is_some());
        if known {
            continue;
        }
        let record = f.get_attrib("r8_record");
        if let Some(record) = record.filter(|r| !r.is_null()) {
            let register = crate::rview::element(&crate::typed_calls::callers(), "register");
            if let Some(register) = register.as_function() {
                register.call(pairlist!(List::from_values([record])))?;
            }
        }
    }
    Ok(List::from_pairs(pairs).into())
}
