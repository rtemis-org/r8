//! The columns that `r8set()` adds or replaces and the facts that it states of
//! columns, a function of R8 whose body is in Rust ([`SET`]): the routine
//! `native` checks the arguments against the declaration and calls the body, and
//! the function's companions call the bodies of its dry run and its plan; the
//! three bodies read the call alike (`read_call()`). The body computes the
//! columns of the `calc()` entries (`super::calc_run()`) and sets them with the
//! vectors of the call, in the order of the entries (`super::set_columns()`),
//! under the permissions of the call (`reorder_levels`, `round_to_microsecond`,
//! and `convert_zones`) and the mode of its messages (`crate::conversion`). The
//! facts that the call states, `unit`, `description`, `of`, `sensitive`, and `unique`,
//! apply to the columns of the result (`rtemis_r8::table::facts`). While `r8bench()`
//! collects plans, a call that computes columns runs its computation traced and
//! records its plan with the times of its stages (`crate::bench`).

use std::borrow::Cow;
use std::collections::HashMap;

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{R_NamesSymbol, R_NilValue, R_xlen_t, Rf_getAttrib, SEXPTYPE, VECTOR_ELT};
use rtemis_r8::access::ColumnFacts;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::calculation_nan::CalculationNan;
use rtemis_r8::diagnostic::facts::{Takes, WrongKind, entry_of};
use rtemis_r8::ir::FieldType;
use rtemis_r8::ir::notation::notation;
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::name_index::NameIndex;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::table::assign::{
    GivenColumn, NotAssigned, SetArgs, SetCall, SetColumn, SetFault, StatementArg, TypeArg,
    ValueEntry,
};
use rtemis_r8::table::facts::{ChangedFact, Fact, Facts, Statement, stated_unit_refusal};
use rtemis_r8::table::part::Numbers;

use super::{
    CalcCall, CalcDone, CalcEntries, CallColumns, Conversion, DryRunColumn, Held, Mode, calc_kinds,
    calc_plan, calc_run_recorded, call_threads, check_set_columns, computed_refusal,
    declaration_changed, dry_run_list, held_column_type, held_column_types, held_facts,
    held_result_columns, memory_refused, names_of, not_held_refusal_of, notations, refusal,
    set_columns, texts_of, typed_functions, with_facts, with_members, with_threads,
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
        "sensitive",
        "unique",
        "types",
        "n_threads",
        "reorder_levels",
        "round_to_microsecond",
        "convert_zones",
        "verbosity",
    ],
    body: set_body,
    dry_run: Some(set_dry_run),
    explain: Some(set_explain),
    generic: None,
};

/// The positions of the arguments of `r8set()` among `SET.params`, which the build looks up.
mod at {
    /// The position of `name`; the build fails for a name that `SET.params` lacks.
    const fn position(name: &str) -> usize {
        let mut i = 0;
        while i < super::SET.params.len() {
            if is(super::SET.params[i].as_bytes(), name.as_bytes()) {
                return i;
            }
            i += 1;
        }
        panic!()
    }

    const fn is(a: &[u8], b: &[u8]) -> bool {
        let mut i = 0;
        while i < a.len() && i < b.len() && a[i] == b[i] {
            i += 1;
        }
        i == a.len() && i == b.len()
    }

    pub const X: usize = position("x");
    pub const VALUES: usize = position("values");
    pub const BY: usize = position("by");
    pub const UNIT: usize = position("unit");
    pub const DESCRIPTION: usize = position("description");
    pub const OF: usize = position("of");
    pub const SENSITIVE: usize = position("sensitive");
    pub const UNIQUE: usize = position("unique");
    pub const TYPES: usize = position("types");
    pub const N_THREADS: usize = position("n_threads");
    pub const REORDER_LEVELS: usize = position("reorder_levels");
    pub const ROUND_TO_MICROSECOND: usize = position("round_to_microsecond");
    pub const CONVERT_ZONES: usize = position("convert_zones");
    pub const VERBOSITY: usize = position("verbosity");
}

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
    crate::exports::own_status(&SET, result, err, || {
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
/// `result`, the columns of the result (as `result_columns()` gives them); `rows_after`,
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
    crate::exports::own_status(&SET, result, err, || {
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
    crate::exports::own_status(&SET, result, err, || {
        let call = match read_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        call.run(|| call.explain())
    })
}

/// A call of `r8set()`, read from its checked arguments: the table value `x`
/// and its table `h`; the entries of `values`, each its object and its kind,
/// and their names, `""` for an unnamed `calc()`, followed by the columns of
/// `x` that `types` converts; the call as the core reads it (`set`); the key
/// columns; the facts that it states, those of `unit`, of `description`, of
/// `of`, and of `sensitive`; the threads of the call; the permissions `reorder_levels`,
/// `round_to_microsecond`, and `convert_zones`; the call's `verbosity`; and the
/// typed functions that the `calc()` entries call, a list by qualified name,
/// `NULL` for none.
struct Call {
    x: SEXP,
    h: Held,
    tags: Vec<String>,
    values: Vec<SEXP>,
    kinds: Vec<ValueEntry>,
    set: SetCall,
    by: Vec<String>,
    stated: Vec<Statement>,
    /// The types that `types` states, by the names of the vectors of
    /// `values`.
    types: HashMap<String, FieldType>,
    threads: i32,
    reorder_levels: bool,
    round_to_microsecond: bool,
    convert_zones: bool,
    verbosity: i32,
    functions: Robj,
}

/// A column that a call gives, as the facts of the result read it.
struct SetCells<'a, 'u> {
    name: &'a str,
    /// The unit of its expression.
    unit: Option<&'u str>,
    /// Whether its expression reads a sensitive column.
    sensitive: bool,
    /// Whether its cells are texts.
    text: bool,
    /// Whether it is a column of `x` that `types` converts
    /// ([`SetCall::converts()`]).
    converts: bool,
}

/// Whether the cells of the vector `v`, stored as the type `ty` where the call
/// states one, are texts.
fn is_text(v: SEXP, ty: Option<&FieldType>) -> bool {
    match ty.and_then(ColumnKind::of) {
        Some(kind) => kind == ColumnKind::Character,
        None => sexptype(v) == SEXPTYPE::STRSXP,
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
        let calls = !self.functions.is_null();
        let long = crate::interrupt::long(self.x);
        crate::interrupt::interruptible_if(calls || long, || {
            let _mode = Mode::of_call(
                self.verbosity,
                self.reorder_levels,
                self.round_to_microsecond,
                self.convert_zones,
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
                .zip(&self.kinds)
                .filter(|(_, k)| **k == ValueEntry::Calc)
                .map(|((t, &c), _)| (t.as_str(), c)),
        )
    }

    /// The columns that the entries `entries` compute by the keys `keys`,
    /// under the call's `convert_zones`.
    fn call_columns(
        &self,
        entries: &CalcEntries,
        keys: &[&str],
    ) -> std::result::Result<CallColumns, Robj> {
        let mut out = CallColumns::of_entries(self.x, &self.h, entries, keys, false)?;
        out.convert_zones = Some(self.convert_zones);
        Ok(out)
    }

    /// Whether an entry is a `calc()` value.
    fn computes(&self) -> bool {
        self.kinds.contains(&ValueEntry::Calc)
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

    /// The call's columns, in the order of its entries, each vector and each
    /// column of `x` that `types` converts under its name, and each `calc()`
    /// entry's columns under their names, as `computed` names them, or none
    /// without `computed` (`SetCall::add_computed()`); or the refusal of a
    /// name that two columns take (`name_repeated`).
    fn columns(
        &self,
        computed: Option<&CallColumns>,
    ) -> std::result::Result<Cow<'_, SetCall>, Robj> {
        let Some(c) = computed else {
            return Ok(Cow::Borrowed(&self.set));
        };
        let mut set = self.set.clone();
        match set.add_computed(&c.names, &c.entry) {
            Ok(()) => Ok(Cow::Owned(set)),
            Err(fault) => Err(self.fault(&fault)),
        }
    }

    /// The column at `i` of the call's columns `set`: its object, the
    /// vector of its entry or of `x`, or the position of a computed column.
    fn vector(&self, set: &SetCall, i: usize) -> std::result::Result<SEXP, usize> {
        match set.columns[i] {
            SetColumn::Vector(at) => Ok(self.values[at]),
            SetColumn::Computed { column, .. } => Err(column),
        }
    }

    /// The refusal of the fault `fault` of the reader of the call, with the
    /// object that it names.
    fn fault(&self, fault: &SetFault) -> Robj {
        let received = match fault {
            SetFault::NameRepeated { name } => Robj::from(name.as_str()),
            _ => unsafe { Robj::from_sexp(R_NilValue) },
        };
        refusal(&fault.record(
            crate::diagnostic::received_of(unsafe { received.get() }),
            &RSyntax,
        ))
    }

    /// The facts of the columns of the result, in order, after the call gives
    /// `columns`, and states its facts; or the refusal of a unit stated
    /// against an expression, or of a fact that does not hold.
    fn facts_after<'a>(
        &'a self,
        columns: &[SetCells<'a, '_>],
    ) -> std::result::Result<Facts<'a>, Robj> {
        let s = RSyntax;
        let written = || columns.iter().filter(|c| !c.converts);
        let units = || written().map(|c| (c.name, c.unit));
        if let Some(r) = stated_unit_refusal(&self.stated, units()) {
            return Err(refusal(&Diagnostic::refusal(&r, &s)));
        }
        let mut facts = held_facts(&self.h);
        let cells = written().map(|c| (c.name, c.unit, c.sensitive));
        facts.set_cells(cells, &self.h.def().columns);
        let converted = columns.iter().filter(|c| c.converts);
        facts.convert(converted.map(|c| (c.name, c.text)));
        facts.state(&self.stated, &self.h.def().columns);
        let given = NameIndex::new(columns.len());
        let text = |i: usize| {
            let at = given.find(facts.names()[i], |j| columns[j].name);
            match at.first() {
                Some(j) => columns[j].text,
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
    fn stated_refusal(&self, columns: Option<&SetCall>) -> Option<Robj> {
        if self.stated.is_empty() {
            return None;
        }
        let declared = &self.h.def().columns;
        let mut facts = held_facts(&self.h);
        let names = columns.map_or(0, |c| c.columns.len());
        let names = (0..names).map(|i| (columns.map_or("", |c| c.name(i)), None, false));
        facts.set_cells(names, declared);
        let named = self.stated.iter().map(|s| s.column.as_str());
        facts
            .columns_refusal(named, declared, &self.h.q, &RSyntax)
            .map(|d| refusal(&d))
    }

    /// Whether the call states the mark `unique` of a column, whose cells are checked.
    fn states_unique(&self) -> bool {
        self.stated.iter().any(|s| s.fact == Fact::Unique)
    }

    /// The call: the computed columns, then the table value with every column
    /// set and every fact stated, or the refusal.
    fn set(&self) -> Result<std::result::Result<Robj, Robj>> {
        if self.values.is_empty() {
            if self.stated.is_empty() {
                return Ok(Ok(unsafe { Robj::from_sexp(self.x) }));
            }
            if let Some(refused) = self.stated_refusal(None) {
                return Ok(Err(refused));
            }
            let facts = match self.facts_after(&[]) {
                Ok(f) => {
                    crate::conversion::note_text_marks(f.text_marks());
                    f.into_facts()
                }
                Err(refused) => return Ok(Err(refused)),
            };
            if !self.states_unique() {
                return Ok(Ok(with_facts(&self.h, &facts)?));
            }
            let (h, facts) = (&self.h, Some(&facts[..]));
            let made = set_columns(
                h,
                &[],
                &[],
                &[],
                &[],
                &[],
                &[],
                &[],
                facts,
                &self.stated,
                &[],
            )?;
            return self.outcome(made, &[], &[]);
        }
        let keys = self.keys();
        let computed = if self.computes() {
            match self.call_columns(&self.entries(), &keys) {
                Ok(c) => Some(c),
                Err(refused) => return Ok(Err(self.with_by(refused))),
            }
        } else {
            None
        };
        // The names of the result, before a computation.
        let columns = match self.columns(computed.as_ref()) {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        if let Some(refused) = self.stated_refusal(Some(&columns)) {
            return Ok(Err(refused));
        }
        let mut out: Option<crate::table::Computed> = None;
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
        let (mut types, mut origins) = (vec![], vec![]);
        let (mut units, mut sensitive) = (vec![], vec![]);
        let converts: Vec<Conversion> = columns
            .columns
            .iter()
            .map(|&c| match columns.converts(c) {
                true => Conversion::Cells,
                false => Conversion::None,
            })
            .collect();
        for i in 0..columns.columns.len() {
            let name = columns.name(i);
            names.push(name);
            match (self.vector(&columns, i), &out, &computed) {
                (Err(k), Some(o), Some(c)) => {
                    vectors.push(unsafe { o.columns[k].get() });
                    finite.push(o.finite[k]);
                    types.push(c.types[k].clone());
                    units.push(o.types[k].unit.clone());
                    sensitive.push(o.types[k].sensitive);
                    origins.push(Some(Numbers::of(&c.logic[k], true)));
                }
                (Ok(v), _, _) => {
                    vectors.push(v);
                    finite.push(false);
                    types.push(self.types.get(name).cloned());
                    units.push(None);
                    sensitive.push(false);
                    origins.push(None);
                }
                (Err(_), _, _) => {
                    return Err(Error::Other(
                        "a computed column of `r8set()` without its computation".to_string(),
                    ));
                }
            }
        }
        let described = (0..names.len()).map(|i| (names[i], units[i].as_deref(), sensitive[i]));
        if let Some(refused) = computed_refusal(&self.h, described) {
            return Ok(Err(refused));
        }
        let facts: Option<Vec<ColumnFacts>> = if self.stated.is_empty() {
            None
        } else {
            let set: Vec<SetCells<'_, '_>> = names
                .iter()
                .enumerate()
                .map(|(i, &name)| SetCells {
                    name,
                    unit: units[i].as_deref(),
                    sensitive: sensitive[i],
                    text: is_text(vectors[i], types[i].as_ref()),
                    converts: converts[i] != Conversion::None,
                })
                .collect();
            match self.facts_after(&set) {
                Ok(f) => {
                    crate::conversion::note_text_marks(f.text_marks());
                    Some(f.into_facts())
                }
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
        let made = set_columns(
            again.as_ref().unwrap_or(&self.h),
            &names,
            &vectors,
            &finite,
            &types,
            &origins,
            &units,
            &sensitive,
            facts.as_deref(),
            &self.stated,
            &converts,
        )?;
        if let (Err(NotAssigned::Problems(errors)), Some(o)) = (&made, &out)
            && let Some(n) = CalculationNan::of_problem(errors.first(), &o.nan)
        {
            return Ok(Err(refusal(&n.refusal(&RSyntax))));
        }
        self.outcome(made, &names, &vectors)
    }

    /// The table `made` of the columns `vectors`, named `names`, or its refusal.
    fn outcome(
        &self,
        made: std::result::Result<Robj, NotAssigned>,
        names: &[&str],
        vectors: &[SEXP],
    ) -> Result<std::result::Result<Robj, Robj>> {
        match made {
            Ok(v) => Ok(Ok(v)),
            Err(NotAssigned::Refused(r)) => Ok(Err(refusal(&r.diagnostic(&RSyntax)))),
            Err(NotAssigned::Memory(m)) => Ok(Err(refusal(&memory_refused(
                "R8::set",
                &m,
                Some(self.h.rows),
            )))),
            Err(NotAssigned::Problems(errors)) => Ok(Err(self.problems(&errors, names, vectors)?)),
        }
    }

    /// The problems `errors` of the columns `vectors`, named `names`, with the
    /// facts of their message for R8's `table_result()` (`construct_error()`):
    /// `context`, a list of `inputs`, the columns by name; `assign_op`,
    /// `"r8set"`; `flags`, `"calc"` where an entry computes columns; `column`,
    /// the name of the one column of a call of one column, whose type `types`
    /// does not state; and `table`, `TRUE`, since the inputs are columns. A
    /// missing value of a column whose type `types` states takes the
    /// suggestion of its type with `allow_missing = TRUE` in the user's call, of
    /// `r8set()` or of the function of R8 that called it
    /// (`crate::caller::with_stated_types()`).
    fn problems(
        &self,
        errors: &[rtemis_r8::validate::ValueError],
        names: &[&str],
        vectors: &[SEXP],
    ) -> Result<Robj> {
        let errors = crate::caller::with_stated_types(Some("R8::set"), errors, &self.types);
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
            converts_zones = SET.name,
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
        let mut declared = Vec::with_capacity(self.h.names.len());
        let rows = held_column_types(&self.h).map(|t| {
            t.map(|(_, c, ty)| {
                declared.push(c.is_some());
                ty
            })
        });
        let held_types = notations(self.h.names.len(), rows)?;
        let rows = Robj::from(self.h.rows as f64);
        if self.values.is_empty() {
            if let Some(refused) = self.stated_refusal(None) {
                return Ok(Err(refused));
            }
            let facts = match self.facts_after(&[]) {
                Ok(f) => facts_list(&f.changes(&self.h.meta)),
                Err(refused) => return Ok(Err(refused)),
            };
            if self.states_unique()
                && let Err(errors) = check_set_columns(&self.h, &[], &[], &[], &[], &self.stated)?
            {
                return Ok(Err(self.problems(&errors, &[], &[])?));
            }
            return Ok(Ok(with_members(
                dry_run_list(
                    held_result_columns(&self.h, unsafe { held_types.get() }, &[]),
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
            let computed = match self.call_columns(&self.entries(), &keys) {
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
        let set = match self.columns(computed_columns.as_ref()) {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        let columns: Vec<(&str, std::result::Result<SEXP, usize>)> = (0..set.columns.len())
            .map(|i| (set.name(i), self.vector(&set, i)))
            .collect();
        let described = columns.iter().filter_map(|&(name, column)| match column {
            Err(k) => Some((name, kinds[k].unit.as_deref(), kinds[k].sensitive)),
            Ok(_) => None,
        });
        if let Some(refused) = self.stated_refusal(Some(&set)) {
            return Ok(Err(refused));
        }
        if let Some(refused) = computed_refusal(&self.h, described) {
            return Ok(Err(refused));
        }
        let set: Vec<SetCells<'_, '_>> = columns
            .iter()
            .zip(&set.columns)
            .map(|(&(name, column), &c)| SetCells {
                name,
                unit: column.err().and_then(|k| kinds[k].unit.as_deref()),
                sensitive: column.is_err_and(|k| kinds[k].sensitive),
                text: match column {
                    Err(k) => ColumnKind::of(&kinds[k].ty) == Some(ColumnKind::Character),
                    Ok(v) => is_text(v, self.types.get(name)),
                },
                converts: set.converts(c),
            })
            .collect();
        let facts = match self.facts_after(&set) {
            Ok(f) => facts_list(&f.changes(&self.h.meta)),
            Err(refused) => return Ok(Err(refused)),
        };
        // The vectors, checked as the call checks them; the rules that read a
        // computed column are left out.
        let (mut given_names, mut given_vectors, mut given_types, mut pending) =
            (Vec::new(), Vec::new(), Vec::new(), Vec::new());
        for &(k, column) in &columns {
            match column {
                Ok(v) => {
                    given_names.push(k);
                    given_vectors.push(v);
                    given_types.push(self.types.get(k).cloned());
                }
                Err(i) => {
                    let computed = computed_columns.as_ref();
                    let stated_type = computed.and_then(|c| c.types[i].clone());
                    let numbers = computed.map(|c| Numbers::of(&c.logic[i], true));
                    pending.push(GivenColumn {
                        name: k,
                        stated_type,
                        computed_type: Some(kinds[i].ty.clone()),
                        numbers: numbers.unwrap_or_default(),
                        ..Default::default()
                    });
                }
            }
        }
        if let Err(errors) = check_set_columns(
            &self.h,
            &given_names,
            &given_vectors,
            &given_types,
            &pending,
            &self.stated,
        )? {
            return Ok(Err(self.problems(&errors, &given_names, &given_vectors)?));
        }
        let at = self
            .h
            .positions(&columns.iter().map(|&(name, _)| name).collect::<Vec<_>>());
        let changed: Vec<DryRunColumn> = columns
            .iter()
            .zip(at)
            .map(|(&(name, column), at)| {
                // A declared column keeps its type, against which its values
                // are checked.
                if at.is_some_and(|i| declared.get(i).copied().unwrap_or(false)) {
                    return (at, name, None);
                }
                let t = match column {
                    Err(k) => notation(&kinds[k].ty, &RSyntax),
                    // A replaced column keeps its type, unless `types` states
                    // one.
                    Ok(v) => match self.types.get(name) {
                        Some(t) => notation(t, &RSyntax),
                        None => held_column_type(&self.h, at, name)
                            .or_else(|| crate::rview::infer_column(v))
                            .map_or_else(String::new, |t| notation(&t, &RSyntax)),
                    },
                };
                (at, name, Some(t))
            })
            .collect();
        Ok(Ok(with_members(
            dry_run_list(
                held_result_columns(&self.h, unsafe { held_types.get() }, &changed),
                rows,
                selections,
            ),
            &[("facts", facts)],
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
            .kinds
            .iter()
            .enumerate()
            .filter(|(_, k)| **k == ValueEntry::Calc)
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
        let computed = match self.call_columns(&entries, &keys) {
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

/// The argument `v` that states facts of columns, as the core reads it
/// (`rtemis_r8::table::assign::StatementArg`), over `texts` and `names`, which
/// hold its strings: `NULL` states nothing; a character vector, or a logical
/// vector of `NA` alone, which `c(age = NA)` gives, states its texts by the
/// names of its elements, R's `NA` the missing text; another object is none
/// of them.
fn statement_arg<'a>(
    v: SEXP,
    texts: &'a mut Vec<Option<Cow<'static, str>>>,
    names: &'a mut Vec<Option<Cow<'static, str>>>,
) -> StatementArg<'a> {
    if is_null(v) {
        return StatementArg::Null;
    }
    let n = xlen(v);
    if unsafe { extendr_ffi::Rf_isObject(v) } != extendr_ffi::Rboolean::FALSE {
        return StatementArg::Other;
    }
    match sexptype(v) {
        SEXPTYPE::STRSXP => *texts = strings(v),
        SEXPTYPE::LGLSXP
            if n > 0
                && (0..n).all(|i| {
                    let cell = unsafe { extendr_ffi::LOGICAL_ELT(v, i as R_xlen_t) };
                    cell == unsafe { extendr_ffi::R_NaInt }
                }) =>
        {
            *texts = vec![None; n];
        }
        _ => return StatementArg::Other,
    }
    let held = unsafe { Rf_getAttrib(v, R_NamesSymbol) };
    *names = if is_null(held) {
        vec![None; n]
    } else {
        strings(held)
    };
    StatementArg::Texts(
        names
            .iter()
            .zip(texts.iter())
            .map(|(k, t)| (k.as_deref(), t.as_deref()))
            .collect(),
    )
}

/// The argument `v` that marks columns, as the core reads it
/// (`rtemis_r8::table::assign::StatementArg::Marks`), over `names`, which holds the
/// names of its elements: `NULL` states nothing; a logical vector states each element,
/// `NA` a missing mark; another object is none of them.
fn marks_arg<'a>(v: SEXP, names: &'a mut Vec<Option<Cow<'static, str>>>) -> StatementArg<'a> {
    if is_null(v) {
        return StatementArg::Null;
    }
    if unsafe { extendr_ffi::Rf_isObject(v) } != extendr_ffi::Rboolean::FALSE
        || sexptype(v) != SEXPTYPE::LGLSXP
    {
        return StatementArg::Other;
    }
    let held = unsafe { Rf_getAttrib(v, R_NamesSymbol) };
    *names = if is_null(held) {
        vec![None; xlen(v)]
    } else {
        strings(held)
    };
    let mark = |i: usize| {
        let cell = unsafe { extendr_ffi::LOGICAL_ELT(v, i as R_xlen_t) };
        (cell != unsafe { extendr_ffi::R_NaInt }).then_some(cell != 0)
    };
    let marks = names.iter().enumerate();
    StatementArg::Marks(marks.map(|(i, k)| (k.as_deref(), mark(i))).collect())
}

/// The call of `r8set()` of the checked arguments `argv`, `n` of them in the
/// order of `SET.params`, or its refusal, in this order: of `values` that is
/// not a list without a class whose names are present (`not_values`); of the
/// arguments as the core reads them (`SetCall::of()`): an entry that is
/// `NULL` (`column_null`), a vector without a name (`values_unnamed`), a name
/// that two vectors take (`name_repeated`), `by` without a `calc()` entry
/// (`by_without_aggregate`), `unit`, `description`, or `of` that is not a
/// character vector named by columns (`not_column_facts`), or `sensitive` or `unique` that is not a logical
/// vector of `TRUE` and `FALSE` named so (`not_column_marks`), and `types` whose
/// elements are no column types by distinct names (`not_column_types`); of
/// `types` that is no list (`not_column_types`); of the options of the
/// threads (`super::call_threads()`); of `x` (`not_r8_table`); and of a name
/// of `types` without a vector (`types_without_vector`,
/// `SetCall::add_converted()`). `values` is `NULL` for a call that sets no
/// values; a call without entries does not read `by`. A typed function from
/// another session that carries its record, whose declaration the session
/// lacks, is registered first.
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
    let x = arg(at::X);
    let values_arg = arg(at::VALUES);
    let values = values_arg;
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
    let mut values: Vec<SEXP> = (0..xlen(values))
        .map(|i| unsafe { VECTOR_ELT(values, i as R_xlen_t) })
        .collect();
    let mut kinds: Vec<ValueEntry> = values
        .iter()
        .map(|&v| {
            if is_null(v) {
                ValueEntry::Null
            } else if inherits(v, "r8_calc") {
                ValueEntry::Calc
            } else {
                ValueEntry::Vector
            }
        })
        .collect();
    let by_arg = arg(at::BY);
    let by = if is_null(by_arg) {
        Vec::new()
    } else {
        texts_of(by_arg)
    };
    let mut held = [(); 3].map(|_| (Vec::new(), Vec::new()));
    let [units, descriptions, of] = &mut held;
    let units = statement_arg(arg(at::UNIT), &mut units.0, &mut units.1);
    let descriptions = statement_arg(
        arg(at::DESCRIPTION),
        &mut descriptions.0,
        &mut descriptions.1,
    );
    let of = statement_arg(arg(at::OF), &mut of.0, &mut of.1);
    let mut marked = [(); 2].map(|_| Vec::new());
    let [sensitive, unique] = &mut marked;
    let sensitive = marks_arg(arg(at::SENSITIVE), sensitive);
    let unique = marks_arg(arg(at::UNIQUE), unique);
    // `types` as the core reads it: each element a column type or another
    // object, by its name; a `types` that is no list is refused after the
    // reader's refusals, in the call's order.
    let types_arg = arg(at::TYPES);
    let types_listed = is_null(types_arg)
        || (sexptype(types_arg) == SEXPTYPE::VECSXP
            && unsafe { extendr_ffi::Rf_isObject(types_arg) } == extendr_ffi::Rboolean::FALSE);
    let type_names: Vec<String> = if types_listed && !is_null(types_arg) {
        let k = names_of(types_arg);
        if k.len() == xlen(types_arg) {
            k
        } else {
            vec![String::new(); xlen(types_arg)]
        }
    } else {
        Vec::new()
    };
    let read_types: Vec<(&str, TypeArg)> = type_names
        .iter()
        .enumerate()
        .map(|(i, k)| {
            let elt = unsafe { VECTOR_ELT(types_arg, i as R_xlen_t) };
            let ty = crate::fieldtype::column_type(elt).map_or(TypeArg::Other, TypeArg::Type);
            (k.as_str(), ty)
        })
        .collect();
    let args = SetArgs {
        values: tags
            .iter()
            .zip(&kinds)
            .map(|(t, &k)| (Some(t.as_str()), k))
            .collect(),
        by: !by.is_empty(),
        types: read_types,
        units,
        descriptions,
        of,
        sensitive,
        unique,
    };
    let mut set = match SetCall::of(&args) {
        Ok(s) => s,
        Err(fault) => {
            let wrong_type = match fault {
                SetFault::NotColumnTypes => args.wrong_type(),
                _ => None,
            };
            // The object that the fault names.
            let received: Robj = match &fault {
                SetFault::ColumnNull { .. } => ().into(),
                SetFault::NameRepeated { name } => name.as_str().into(),
                SetFault::ByWithoutAggregate => by.clone().into(),
                SetFault::NotColumnFacts { fact } => {
                    let k = match fact {
                        Fact::Unit | Fact::SourceName => at::UNIT,
                        Fact::Description => at::DESCRIPTION,
                        Fact::Of => at::OF,
                        Fact::Sensitive => at::SENSITIVE,
                        Fact::Unique => at::UNIQUE,
                    };
                    unsafe { Robj::from_sexp(arg(k)) }
                }
                SetFault::NotColumnTypes => unsafe { Robj::from_sexp(types_arg) },
                _ => unsafe { Robj::from_sexp(values_arg) },
            };
            let mut d = match wrong_type {
                // One element of `types`, by its name.
                Some(i) => WrongKind {
                    argument: entry_of("types", &type_names[i], &RSyntax),
                    takes: Takes::ColumnTypes,
                    received: crate::diagnostic::received_of(unsafe {
                        VECTOR_ELT(types_arg, i as R_xlen_t)
                    }),
                }
                .record(&RSyntax),
                None => fault.record(
                    crate::diagnostic::received_of(unsafe { received.get() }),
                    &RSyntax,
                ),
            };
            // The column type of the first element that is a field type and no
            // column type, where one spelling states it.
            if fault == SetFault::NotColumnTypes {
                d.suggestions.extend((0..type_names.len()).find_map(|i| {
                    let elt = unsafe { VECTOR_ELT(types_arg, i as R_xlen_t) };
                    let ty = crate::fieldtype::field_type(elt).ok()?;
                    rtemis_r8::diagnostic::facts::column_type_suggestion(&ty, &RSyntax)
                }));
            }
            return Ok(Err(refusal(&d)));
        }
    };
    if !types_listed {
        return Ok(Err(wrong_kind("types", Takes::ColumnTypes, types_arg)));
    }
    let types: HashMap<String, FieldType> = args
        .types
        .into_iter()
        .filter_map(|(k, t)| match t {
            TypeArg::Type(t) => Some((k.to_string(), t)),
            TypeArg::Other => None,
        })
        .collect();
    let stated = set.statements.clone();
    let threads = match call_threads(arg(at::N_THREADS))? {
        Ok(t) => t,
        Err(refused) => return Ok(Err(refused)),
    };
    let flag = |k: usize| unsafe { extendr_ffi::LOGICAL_ELT(arg(k), 0) } == 1;
    let verbosity = unsafe { extendr_ffi::INTEGER_ELT(arg(at::VERBOSITY), 0) };
    let functions = typed_functions(
        values
            .iter()
            .zip(&kinds)
            .filter(|(_, k)| **k == ValueEntry::Calc)
            .map(|(&v, _)| v),
    )?;
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    // A name of `types` that no entry sets converts the column of `x`, as its
    // vector given in `values` does.
    match set.add_converted(&|k| h.position(k)) {
        Ok(at) => {
            for i in at {
                tags.push(h.name(i).into_owned());
                values.push(h.column(i));
                kinds.push(ValueEntry::Vector);
            }
        }
        Err(fault) => {
            let received = crate::diagnostic::received_of(unsafe { R_NilValue });
            return Ok(Err(refusal(&fault.record(received, &RSyntax))));
        }
    }
    Ok(Ok(Call {
        x,
        h,
        tags,
        values,
        kinds,
        set,
        by,
        stated,
        threads,
        types,
        reorder_levels: flag(at::REORDER_LEVELS),
        round_to_microsecond: flag(at::ROUND_TO_MICROSECOND),
        convert_zones: flag(at::CONVERT_ZONES),
        verbosity,
        functions,
    }))
}
