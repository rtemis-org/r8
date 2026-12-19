//! The columns that `r8set()` adds or replaces and the facts that it states of
//! columns, a function of R8 whose body is in Rust ([`SET`]): the routine
//! `native` checks the arguments against the declaration and calls the body, and
//! the function's companions call the bodies of its dry run and its plan; the
//! three bodies read the call alike (`read_call()`). The body computes the
//! columns of the `calc()` entries (`super::calc_run()`) and sets them with the
//! vectors of the call, in the order of the entries (`super::set_columns()`),
//! under the permissions of the call (`reorder_levels`, `round_to_microsecond`)
//! and the mode of its messages (`crate::conversion`). The facts that the call
//! states, `unit`, `description`, and `of`, apply to the columns of the result
//! (`rtemis_r8::table::facts`). While `r8bench()` collects plans, a call that
//! computes columns runs its computation traced and records its plan with the
//! times of its stages (`crate::bench`).
//!
//! spec: R8/raven#operations

use std::collections::HashMap;

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{R_NamesSymbol, R_xlen_t, Rf_getAttrib, SEXPTYPE, VECTOR_ELT};
use rtemis_r8::access::ColumnFacts;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::facts::{Takes, WrongKind};
use rtemis_r8::ir::FieldType;
use rtemis_r8::ir::notation::notation;
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::table::facts::{ChangedFact, Fact, Facts, Statement, stated_unit_refusal};

use super::{
    CalcCall, CalcDone, CalcEntries, CallColumns, Held, Mode, about_columns, calc_kinds, calc_plan,
    calc_run_recorded, call_threads, check_set_columns, computed_unit_refusal, declaration_changed,
    dry_run_list, extra_type, held_column_type, held_facts, not_held_refusal_of, refusal,
    result_columns, set_columns, texts_of, typed_functions, with_facts, with_members, with_threads,
};
use crate::rview::{inherits, is_null, sexptype, strings, xlen};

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
        "unit",
        "description",
        "of",
        "types",
        "n_threads",
        "reorder_levels",
        "round_to_microsecond",
        "verbosity",
    ],
    body: set_body,
    dry_run: Some(set_dry_run),
    explain: Some(set_explain),
    generic: None,
};

/// The body of `r8set()`: the table value `x` with the columns of `values`
/// added or replaced, each vector as it is given and each `calc()` entry
/// computed over the rows of `x`, by the groups of `by` for its aggregates, and
/// with the facts that the call states of the columns of the result.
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
/// the rows of `x`; `selections`, the columns that each `each()` considers, by
/// the position of its entry among `values`, `NULL` for a call without one; and
/// `facts`, the facts that the call changes (`facts_list()`).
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
/// unnamed `calc()`; the key columns; the facts that it states, those of `unit`,
/// of `description`, and of `of`; the threads of the call; the permissions
/// `reorder_levels` and `round_to_microsecond`; the call's `verbosity`; and the
/// typed functions that the `calc()` entries call, a list by qualified name,
/// `NULL` for none.
struct Call {
    x: SEXP,
    h: Held,
    tags: Vec<String>,
    values: Vec<Value>,
    by: Vec<String>,
    stated: Vec<Statement>,
    /// The types that `types` states, by the names of the vectors of
    /// `values`.
    types: HashMap<String, FieldType>,
    threads: i32,
    reorder_levels: bool,
    round_to_microsecond: bool,
    verbosity: i32,
    functions: Robj,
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
        let calls = !self.functions.is_null();
        let long = crate::interrupt::long(self.x);
        crate::interrupt::interruptible_if(calls || long, || {
            let _mode = Mode::of_call(
                self.verbosity,
                self.reorder_levels,
                self.round_to_microsecond,
            );
            with_threads(self.threads, f)
        })
    }

    /// The `calc()` entries, as the computation takes them, each named by its
    /// entry's name.
    fn entries(&self) -> CalcEntries {
        CalcEntries::of_calcs(
            self.tags
                .iter()
                .zip(&self.values)
                .filter_map(|(t, v)| match *v {
                    Value::Calc(c) => Some((t.as_str(), c)),
                    Value::Vector(_) => None,
                }),
        )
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
            return Ok(Err(name_repeated(name)));
        }
        Ok(Ok(out))
    }

    /// The facts of the columns of the result, in order, after the call gives
    /// `columns`, each its name, the unit of its expression, and whether its
    /// cells are texts, and states its facts; or the refusal of a unit stated
    /// against an expression, or of a fact that does not hold.
    fn facts_after<'a>(
        &'a self,
        columns: &[(&'a str, Option<&str>, bool)],
    ) -> std::result::Result<Facts<'a>, Robj> {
        let s = RSyntax;
        let units = || columns.iter().map(|&(name, unit, _)| (name, unit));
        if let Some(r) = stated_unit_refusal(&self.stated, units()) {
            return Err(refusal(&Diagnostic::refusal(&r, &s)));
        }
        let mut facts = held_facts(&self.h);
        facts.set_cells(units(), &self.h.def().columns);
        facts.state(&self.stated);
        let text = |i: usize| {
            let name = facts.names()[i];
            match columns.iter().find(|c| c.0 == name) {
                Some(&(_, _, text)) => text,
                None => sexptype(self.h.column(i)) == SEXPTYPE::STRSXP,
            }
        };
        match facts.refusal(text, &s) {
            Some(d) => Err(refusal(&d)),
            None => Ok(facts),
        }
    }

    /// The refusal of the first statement of the call that names no column of
    /// the result, whose columns are those of `x` and `columns`, or a column
    /// that the type of `x` declares.
    fn stated_refusal(&self, columns: &[(&str, Column)]) -> Option<Robj> {
        if self.stated.is_empty() {
            return None;
        }
        let declared = &self.h.def().columns;
        let mut facts = held_facts(&self.h);
        facts.set_cells(columns.iter().map(|&(name, _)| (name, None)), declared);
        let named = self.stated.iter().map(|s| s.column.as_str());
        facts
            .columns_refusal(named, declared, &self.h.q, &RSyntax)
            .map(|d| refusal(&d))
    }

    /// The call: the computed columns, then the table value with every column
    /// set and every fact stated, or the refusal.
    fn set(&self) -> Result<std::result::Result<Robj, Robj>> {
        if self.values.is_empty() {
            if self.stated.is_empty() {
                return Ok(Ok(unsafe { Robj::from_sexp(self.x) }));
            }
            if let Some(refused) = self.stated_refusal(&[]) {
                return Ok(Err(refused));
            }
            return match self.facts_after(&[]) {
                Ok(f) => Ok(Ok(with_facts(&self.h, &f.into_facts())?)),
                Err(refused) => Ok(Err(refused)),
            };
        }
        let keys = self.keys();
        let computed = if self.computes() {
            match CallColumns::of_entries(self.x, &self.h, &self.entries(), &keys, false) {
                Ok(c) => Some(c),
                Err(refused) => return Ok(Err(self.with_by(refused))),
            }
        } else {
            None
        };
        // The names of the result, before a computation.
        let columns = match self.columns(computed.as_ref())? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        if let Some(refused) = self.stated_refusal(&columns) {
            return Ok(Err(refused));
        }
        let mut out = None;
        if let Some(computed) = &computed {
            let callers = crate::typed_calls::callers();
            match calc_run_recorded(&CalcCall {
                x: self.x,
                h: &self.h,
                keys: &keys,
                computed,
                summary: false,
                threads: usize::try_from(self.threads).unwrap_or(1).max(1),
                functions: &self.functions,
                callers: &callers,
                report: None,
                qname: SET.name,
            }) {
                CalcDone::Jumped { .. } => return Ok(Ok(().into())),
                CalcDone::Refused(refused) => return Ok(Err(self.with_by(refused))),
                CalcDone::Done(c) => out = Some(c),
            }
        }
        let (mut names, mut vectors, mut finite) = (vec![], vec![], vec![]);
        let (mut types, mut units, mut is_computed) = (vec![], vec![], vec![]);
        for &(name, column) in &columns {
            names.push(name);
            match (column, &out, &computed) {
                (Column::Computed(k), Some(o), Some(c)) => {
                    vectors.push(unsafe { o.columns[k].get() });
                    finite.push(o.finite[k]);
                    types.push(c.types[k].clone());
                    units.push(o.units[k].clone());
                    is_computed.push(true);
                }
                (Column::Vector(v), _, _) => {
                    vectors.push(v);
                    finite.push(false);
                    types.push(self.types.get(name).cloned());
                    units.push(None);
                    is_computed.push(false);
                }
                (Column::Computed(_), _, _) => {
                    return Err(Error::Other(
                        "a computed column of `r8set()` without its computation".to_string(),
                    ));
                }
            }
        }
        let computed_units = names
            .iter()
            .copied()
            .zip(units.iter().map(Option::as_deref));
        if let Some(refused) = computed_unit_refusal(&self.h, computed_units) {
            return Ok(Err(refused));
        }
        let facts: Option<Vec<ColumnFacts>> = if self.stated.is_empty() {
            None
        } else {
            let set: Vec<(&str, Option<&str>, bool)> = names
                .iter()
                .zip(&vectors)
                .zip(&units)
                .map(|((&name, &v), unit)| (name, unit.as_deref(), sexptype(v) == SEXPTYPE::STRSXP))
                .collect();
            match self.facts_after(&set) {
                Ok(f) => Some(f.into_facts()),
                Err(refused) => return Ok(Err(refused)),
            }
        };
        // A typed function whose body is R code may declare the type of `x` again
        // during the computation, so the value is read again after one.
        let again = if self.functions.is_null() {
            None
        } else {
            match Held::of(self.x) {
                Ok(h) => Some(h),
                Err(m) => {
                    let errors = [declaration_changed(&m)];
                    return Ok(Err(self.problems(&errors, &names, &vectors)?));
                }
            }
        };
        match set_columns(
            again.as_ref().unwrap_or(&self.h),
            &names,
            &vectors,
            &finite,
            &types,
            &is_computed,
            &units,
            facts.as_deref(),
        )? {
            Ok(v) => Ok(Ok(v)),
            Err(errors) => Ok(Err(self.problems(&errors, &names, &vectors)?)),
        }
    }

    /// The problems `errors` of the columns `vectors`, named `names`, with the
    /// facts of their message for R8's `table_result()` (`construct_error()`):
    /// `context`, a list of `inputs`, the columns by name; `assign_op`,
    /// `"r8set"`; `flags`, `"calc"` where an entry computes columns; `column`,
    /// the name of the one column of a call of one column, whose type `types`
    /// does not state; and `table`, `TRUE`, since the inputs are columns. A
    /// missing value of a column whose type `types` states takes the
    /// suggestion of its type in `type_option()`
    /// (`rtemis_r8::table::part::with_stated_types()`).
    fn problems(
        &self,
        errors: &[rtemis_r8::validate::ValueError],
        names: &[&str],
        vectors: &[SEXP],
    ) -> Result<Robj> {
        let errors = rtemis_r8::table::part::with_stated_types(errors, &self.types);
        let p = crate::construct::problems(&errors)?;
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
        let column: Robj = match names {
            [k] if !self.types.contains_key(*k) => (*k).into(),
            _ => ().into(),
        };
        let context = list!(
            inputs = inputs,
            assign_op = "r8set",
            flags = flags,
            column = column,
            table = true
        );
        Ok(with_members(p, &[("context", context.into())]))
    }

    /// What the call would change: the columns of the result, by name, with
    /// the column of `x` that each comes from, its type, and whether its
    /// values are new; the rows; what each `each()` considers; and the facts of
    /// columns. The vectors and the facts stated are checked as the call checks
    /// them.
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
        let rows = Robj::from(self.h.rows as f64);
        if self.values.is_empty() {
            let n = held_names.len();
            let from = held_names.iter().cloned().map(Some).collect();
            if let Some(refused) = self.stated_refusal(&[]) {
                return Ok(Err(refused));
            }
            let facts = match self.facts_after(&[]) {
                Ok(f) => facts_list(&f.changes(&self.facts_before())),
                Err(refused) => return Ok(Err(refused)),
            };
            return Ok(Ok(with_members(
                dry_run_list(
                    result_columns(held_names, from, held_types, vec![false; n]),
                    rows,
                    ().into(),
                ),
                &[("facts", facts)],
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
        let computed_units = columns.iter().filter_map(|&(name, column)| match column {
            Column::Computed(k) => Some((name, kinds[k].1.as_deref())),
            Column::Vector(_) => None,
        });
        if let Some(refused) = self.stated_refusal(&columns) {
            return Ok(Err(refused));
        }
        if let Some(refused) = computed_unit_refusal(&self.h, computed_units) {
            return Ok(Err(refused));
        }
        let set: Vec<(&str, Option<&str>, bool)> = columns
            .iter()
            .map(|&(name, column)| match column {
                Column::Computed(k) => {
                    let text = ColumnKind::of(&kinds[k].0) == Some(ColumnKind::Character);
                    (name, kinds[k].1.as_deref(), text)
                }
                Column::Vector(v) => (name, None, sexptype(v) == SEXPTYPE::STRSXP),
            })
            .collect();
        let facts = match self.facts_after(&set) {
            Ok(f) => facts_list(&f.changes(&self.facts_before())),
            Err(refused) => return Ok(Err(refused)),
        };
        // The vectors, checked as the call checks them; the rules that read a
        // computed column are left out.
        let (mut given_names, mut given_vectors, mut given_types, mut pending) =
            (Vec::new(), Vec::new(), Vec::new(), Vec::new());
        for &(k, column) in &columns {
            match column {
                Column::Vector(v) => {
                    given_names.push(k);
                    given_vectors.push(v);
                    given_types.push(self.types.get(k).cloned());
                }
                Column::Computed(_) => pending.push(k),
            }
        }
        // A computed column of another kind than the column it replaces is
        // refused, as the call refuses it.
        if let Some(c) = &computed_columns {
            let errors: Vec<_> = columns
                .iter()
                .filter_map(|&(name, column)| match column {
                    Column::Computed(k) if c.types[k].is_none() => held_column_type(&self.h, name)
                        .and_then(|held| {
                            rtemis_r8::table::part::computed_type_problem(name, &held, &kinds[k].0)
                        }),
                    _ => None,
                })
                .collect();
            if !errors.is_empty() {
                return Ok(Err(self.problems(&errors, &[], &[])?));
            }
        }
        if let Err(errors) = check_set_columns(
            &self.h,
            &given_names,
            &given_vectors,
            &given_types,
            &pending,
        )? {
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
                    Column::Computed(k) => notation(&kinds[k].0),
                    // A replaced column keeps its type, unless `types` states
                    // one.
                    Column::Vector(v) => match self.types.get(name) {
                        Some(t) => notation(t),
                        None => held_column_type(&self.h, name)
                            .or_else(|| extra_type(v, name).ok())
                            .map_or_else(String::new, |t| notation(&t)),
                    },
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
        Ok(Ok(with_members(
            dry_run_list(result_columns(names, from, ty, replaced), rows, selections),
            &[("facts", facts)],
        )))
    }

    /// The facts that `x` holds of its columns, in order.
    fn facts_before(&self) -> Vec<ColumnFacts> {
        held_facts(&self.h).into_facts()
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

/// The strings of the character vector `x`, `""` for a missing one.
fn strings_of(x: &Robj) -> Vec<String> {
    texts_of(unsafe { x.get() })
}

/// The first name that `names` holds twice, at its second place.
fn repeated<'a>(names: impl Iterator<Item = &'a str>) -> Option<&'a str> {
    let mut seen = std::collections::HashSet::new();
    names.into_iter().find(|k| !seen.insert(*k))
}

/// The facts `changes` that a call changes, as R8's `changes_of()` takes them:
/// a list of `column`, `fact`, `from`, the fact before, and `to`, the fact after,
/// each `NA` for none; `NULL` where the call changes no fact.
fn facts_list(changes: &[ChangedFact<'_>]) -> Robj {
    if changes.is_empty() {
        return ().into();
    }
    let texts = |f: &dyn Fn(&ChangedFact<'_>) -> Option<String>| -> Robj {
        changes
            .iter()
            .map(|c| f(c).map_or_else(Rstr::na, Rstr::from))
            .collect::<Strings>()
            .into()
    };
    list!(
        column = texts(&|c| Some(c.column.to_string())),
        fact = texts(&|c| Some(c.fact.name().to_string())),
        from = texts(&|c| c.before.map(str::to_string)),
        to = texts(&|c| c.after.map(str::to_string))
    )
    .into()
}

/// The facts `fact` that the argument `v` states: a character vector named by
/// columns, each once, with `NA` to remove a fact, or a logical vector of `NA`,
/// which `c(age = NA)` gives; `NULL` states none. `None` for another object.
fn statements(fact: Fact, v: SEXP) -> Option<Vec<Statement>> {
    if is_null(v) {
        return Some(Vec::new());
    }
    let n = xlen(v);
    let object = unsafe { extendr_ffi::Rf_isObject(v) } != extendr_ffi::Rboolean::FALSE;
    let texts: Vec<Option<String>> = match sexptype(v) {
        _ if object => return None,
        SEXPTYPE::STRSXP => strings(v)
            .into_iter()
            .map(|t| t.map(std::borrow::Cow::into_owned))
            .collect(),
        SEXPTYPE::LGLSXP
            if n > 0
                && (0..n).all(|i| {
                    let cell = unsafe { extendr_ffi::LOGICAL_ELT(v, i as R_xlen_t) };
                    cell == unsafe { extendr_ffi::R_NaInt }
                }) =>
        {
            vec![None; n]
        }
        _ => return None,
    };
    if n == 0 {
        return Some(Vec::new());
    }
    let names = unsafe { Rf_getAttrib(v, R_NamesSymbol) };
    if is_null(names) {
        return None;
    }
    let names: Vec<String> = strings(names)
        .into_iter()
        .map(|k| {
            k.map(std::borrow::Cow::into_owned)
                .filter(|k| !k.is_empty())
        })
        .collect::<Option<_>>()?;
    if repeated(names.iter().map(String::as_str)).is_some() {
        return None;
    }
    Some(
        names
            .into_iter()
            .zip(texts)
            .map(|(column, text)| Statement { column, fact, text })
            .collect(),
    )
}

/// The refusal of the name `name` that two columns of `values` take.
fn name_repeated(name: &str) -> Robj {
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
/// `by` without a `calc()` entry (`by_without_aggregate`), of `unit`,
/// `description`, or `of` that is not a character vector named by columns
/// (`not_column_facts`), and of the options of the threads
/// (`super::call_threads()`). `values` is `NULL` for a call that sets no values;
/// a call without entries does not read `by`. A typed function from another session that carries its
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
    let tags: Option<Vec<String>> = if is_null(values) {
        Some(Vec::new())
    } else if sexptype(values) != SEXPTYPE::VECSXP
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
    let wrong_kind = |argument: &str, takes: Takes, received: SEXP| {
        let d = WrongKind {
            argument: argument.to_string(),
            takes,
            received: crate::diagnostic::received_of(received),
        }
        .record(&RSyntax);
        refusal(&d)
    };
    let Some(mut tags) = tags else {
        return Ok(Err(wrong_kind("values", Takes::Values, values)));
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
        )));
    }
    let mut values: Vec<Value> = elements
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
        )));
    }
    // The names of the vectors, before a run; with the computed columns',
    // after.
    let vector_names = values
        .iter()
        .zip(&tags)
        .filter(|(v, _)| matches!(v, Value::Vector(_)))
        .map(|(_, t)| t.as_str());
    if let Some(name) = repeated(vector_names) {
        return Ok(Err(name_repeated(name)));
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
        )));
    }
    let mut stated = Vec::new();
    for (k, fact) in [(3, Fact::Unit), (4, Fact::Description), (5, Fact::Of)] {
        match statements(fact, arg(k)) {
            Some(s) => stated.extend(s),
            None => return Ok(Err(wrong_kind(fact.name(), Takes::ColumnFacts, arg(k)))),
        }
    }
    let types_arg = arg(6);
    let types = if is_null(types_arg) {
        HashMap::new()
    } else {
        match crate::table::column_types_arg(types_arg) {
            Some(t) => t,
            None => return Ok(Err(wrong_kind("types", Takes::ColumnTypes, types_arg))),
        }
    };
    let threads = match call_threads(arg(7))? {
        Ok(t) => t,
        Err(refused) => return Ok(Err(refused)),
    };
    let flag = |k: usize| unsafe { extendr_ffi::LOGICAL_ELT(arg(k), 0) } == 1;
    let verbosity = unsafe { extendr_ffi::INTEGER_ELT(arg(10), 0) };
    let functions = typed_functions(values.iter().filter_map(|v| match *v {
        Value::Calc(c) => Some(c),
        Value::Vector(_) => None,
    }))?;
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    // A name of `types` that no entry sets converts the column of `x`, as its
    // vector given in `values` does.
    let entries = tags.iter().zip(&values);
    let entries = entries.map(|(t, v)| (t.as_str(), matches!(v, Value::Vector(_))));
    let keys = types.keys().map(String::as_str);
    match rtemis_r8::table::part::converted_columns(keys, entries, &h.names) {
        Ok(at) => {
            for i in at {
                tags.push(h.names[i].to_string());
                values.push(Value::Vector(h.column(i)));
            }
        }
        Err(k) => {
            let name = List::from_pairs([("name", Robj::from(k))]);
            return Ok(Err(crate::errors::refusal_of("types_without_vector", name)));
        }
    }
    Ok(Ok(Call {
        x,
        h,
        tags,
        values,
        by,
        stated,
        threads,
        types,
        reorder_levels: flag(8),
        round_to_microsecond: flag(9),
        verbosity,
        functions,
    }))
}
