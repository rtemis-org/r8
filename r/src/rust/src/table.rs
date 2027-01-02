//! Values of named tables: the columns of a value, its identity, and the
//! operations on its columns and its rows that keep a valid value valid.

use std::borrow::Cow;
use std::cell::Cell;
use std::collections::HashMap;

use crate::checks::{check_access, check_table_access};
use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{
    DATAPTR_OR_NULL, INTEGER, INTEGER_ELT, INTEGER_GET_REGION, LOGICAL, LOGICAL_ELT,
    LOGICAL_GET_REGION, R_NaString, R_NilValue, R_xlen_t, REAL, REAL_ELT, REAL_GET_REGION,
    Rf_allocVector, Rf_duplicate, Rf_protect, Rf_unprotect, SET_STRING_ELT, SET_VECTOR_ELT,
    SEXPTYPE, STRING_ELT, VECTOR_ELT,
};
use rtemis_r8::access::ColumnFacts;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::calculation_nan::{CalculationNan, NanPlaces};
use rtemis_r8::diagnostic::facts::{Takes, WrongKind};
use rtemis_r8::diagnostic::relations::Relation;
use rtemis_r8::diagnostic::rules_dropped::{Lacking, RulesDropped};
use rtemis_r8::diagnostic::tables::{
    Altered, Check, ExpressionNoValue, IndexRefusal, Internal, ObjectAltered, Part as IndexPart,
    Taking, expression_problems,
};
use rtemis_r8::diagnostic::types::TypeChanged;
use rtemis_r8::index::IndexFault;
use rtemis_r8::ir::notation::notation;
use rtemis_r8::ir::{ColumnDef, FieldType, Logic, RuleDef, TableDef, TypeDef};
use rtemis_r8::memory::{CallMemory, MemoryRefusal};
use rtemis_r8::metadata::{
    ColumnKind, Distinct, Part as ColumnPart, TableMetadata, column_order, declared_facts,
    retarget, unit_at, unit_problem,
};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::name_index::{NameIndex, NamesRead, declared_at};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::progress::tick_block;
use rtemis_r8::rules::calc::ComputedType;
use rtemis_r8::rules::key_cells::{KeyColumns, key_columns};
use rtemis_r8::rules::{
    Chosen, ChosenFor, ExprPlace, NanMeaning, NotChosen, TableNotRead, TypeLookup, choose_rows,
};
use rtemis_r8::settings::StringWrites;
use rtemis_r8::table::assign::{AssignCall, GivenColumn, NotAssigned, Source, assign, dry_run};
use rtemis_r8::table::bind::CombinedLevels;
use rtemis_r8::table::columns::{COLUMN_NAMES, ColumnRow, columns};
use rtemis_r8::table::extract::{
    ExtractCall, KeptColumn, Rows, as_raven, extract, kept_columns, unique_columns,
};
use rtemis_r8::table::facts::{Fact, Facts};
use rtemis_r8::table::part::{
    Numbers, Part as CheckedPart, number_rules, sensitive_refusal, units_refusal,
};
use rtemis_r8::table::rename::RenameRefusal;
use rtemis_r8::table::summary::{Summary, TypeOrigin};
use rtemis_r8::validate::{Change, Options, ValueError};

use crate::diagnostic::received_of;
use crate::strings::Str;
use gather::gather_rows;

use crate::construct::{atomic, character, factor, mkchar, problems, with_cache};
use crate::declare::registry;
use crate::rview::{
    MAX_ROWS, RView, attr, compact_rows, inherits, is_null, list_member, list_rows, set_rows,
    sexptype, string_elt, strings, sym_names, xlen,
};

mod cells;
mod changes;
mod column;
mod deduplicate;
mod each;
mod filter;
mod gather;
mod join;
mod levels;
mod list;
mod map;
mod nan_to_missing;
mod omit_missing;
mod pairwise_cor;
mod pivot;
mod rename;
mod reshape;
mod set;
mod sort;
mod summarize;

pub(crate) use deduplicate::DEDUPLICATE;
pub(crate) use each::{DROP_EACH, DROP_LIST, SELECT_EACH, SELECT_LIST};
pub(crate) use filter::FILTER;
pub(crate) use join::{JOIN, JOIN_ASOF, JOIN_OVERLAP};
pub(crate) use levels::{RENAME_LEVELS, SET_LEVELS};
pub(crate) use map::MAP_COLUMNS;
pub(crate) use nan_to_missing::NAN_TO_MISSING;
pub(crate) use omit_missing::{OMIT_MISSING, REQUIRE_NONMISSING};
pub(crate) use pairwise_cor::PAIRWISE_COR;
pub(crate) use pivot::PIVOT;
pub(crate) use rename::{CLEAN_NAMES, RENAME};
pub(crate) use reshape::UNPIVOT;
pub(crate) use set::SET;
pub(crate) use sort::SORT;
pub(crate) use summarize::SUMMARIZE;

#[allow(improper_ctypes)]
unsafe extern "C" {
    fn SHALLOW_DUPLICATE_ATTRIB(to: SEXP, from: SEXP);
    fn DUPLICATE_ATTRIB(to: SEXP, from: SEXP);
}

thread_local! {
    /// The threads that the current call of a table function may use.
    static THREADS: std::cell::Cell<usize> = const { std::cell::Cell::new(1) };
}

/// The threads that the current call may use.
fn threads() -> usize {
    THREADS.get()
}

/// Sets the threads that the current call may use, as a jump out of the call
/// restores them (`crate::interrupt::interruptible_if()`).
pub(crate) fn set_call_threads(n: usize) {
    THREADS.set(n);
}

/// The threads that the current call may use, for `crate::interrupt`.
pub(crate) fn call_threads_now() -> usize {
    THREADS.get()
}

/// `f` with `n` threads for the current call.
fn with_threads<T>(n: i32, f: impl FnOnce() -> T) -> T {
    /// Restores the threads of the call before, also where `f` unwinds.
    struct Restore(usize);
    impl Drop for Restore {
        fn drop(&mut self) {
            THREADS.set(self.0);
        }
    }
    let _restore = Restore(THREADS.replace(usize::try_from(n).unwrap_or(1).max(1)));
    f()
}

/// Sets the library of the powers, exponentials, and logarithms of R8's
/// expressions for the session (`rtemis_r8::math`).
///
/// @param library Character: `"platform"` or `"portable"`.
/// @return `NULL`; for another library, R8's internal error of the check
///   `Check::MathLibrary`, since `sync_math()` refuses another value of the
///   option `r8.math` before it calls this function.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_set_math(library: &str) -> Result<()> {
    use rtemis_r8::diagnostic::tables::{Check, Internal};
    let l = rtemis_r8::math::MathLibrary::parse(library).ok_or_else(|| {
        let check = Check::MathLibrary {
            given: library.to_string(),
        };
        Error::Other(Internal::text_of(&check, &rtemis_r8::problem::RSyntax))
    })?;
    set_math(l);
    Ok(())
}

/// Receives `r8_power()` from `R_init_R8()` on Windows, the power of the
/// platform's library (`rtemis_r8::math::set_host_power()`).
#[cfg(windows)]
#[unsafe(no_mangle)]
pub extern "C" fn r8_set_power_function(power: rtemis_r8::math::HostPower) {
    rtemis_r8::math::set_host_power(power);
}

/// Sets the library of R8's expressions to `l`, where the session holds
/// another.
fn set_math(l: rtemis_r8::math::MathLibrary) {
    if rtemis_r8::math::library() != l {
        rtemis_r8::math::set_library(l);
    }
}

/// The count of threads that `v` holds, a value of `n_threads` or of the
/// option `r8.n_threads`: one integer or double, without a class for which R's
/// `is.numeric()` is false, that is a whole number from 1 to 2147483647;
/// `None` for another value.
fn thread_count(v: SEXP) -> Option<i32> {
    let classed = ["factor", "Date", "POSIXt", "difftime"]
        .iter()
        .any(|c| inherits(v, c));
    if classed || xlen(v) != 1 {
        return None;
    }
    let x = match sexptype(v) {
        SEXPTYPE::INTSXP => match unsafe { INTEGER_ELT(v, 0) } {
            i32::MIN => return None,
            i => f64::from(i),
        },
        SEXPTYPE::REALSXP => unsafe { REAL_ELT(v, 0) },
        _ => return None,
    };
    ((1.0..=f64::from(i32::MAX)).contains(&x) && x == x.round()).then_some(x as i32)
}

/// The threads of a call: `n`, the argument; for `NULL`, the setting
/// `n_threads`, from the option `r8.n_threads` and then the built-in count
/// (`rtemis_r8::settings`), as `r8_setting()` reads it. It first sets the
/// library of R8's expressions from the option `r8.math`, `"platform"` where
/// it is unset, as `r8_set_math()` does. Every body in Rust that takes
/// `n_threads` reads its threads here. `Err` holds the refusal: of a value of
/// the option `r8.math` or `r8.n_threads` outside its type, an object of class
/// `r8_refused` whose `refused` names the option, its value, and the key of
/// its type, which R's `table_result()` raises as `value_problems_option`
/// (`refuse_source()`); of an argument outside its type, the problems of the
/// argument (`crate::signature::argument_refusal()`).
pub(crate) fn call_threads(n: SEXP) -> Result<std::result::Result<i32, Robj>> {
    let refused = |name: &str, value: SEXP, key: &str| {
        crate::settings::refused_source(name, unsafe { Robj::from_sexp(value) }, Some(key))
    };
    let m = crate::rview::option(crate::rview::sym_r8_math());
    if is_null(m) {
        set_math(rtemis_r8::math::MathLibrary::Platform);
    } else {
        let library = (sexptype(m) == SEXPTYPE::STRSXP && xlen(m) == 1)
            .then(|| string_elt(m, 0))
            .flatten()
            .and_then(|l| rtemis_r8::math::MathLibrary::parse(&l));
        match library {
            Some(l) => set_math(l),
            None => return Ok(Err(refused("r8.math", m, "math")?)),
        }
    }
    if !is_null(n) {
        return match thread_count(n) {
            Some(k) => Ok(Ok(k)),
            None => match crate::signature::argument_refusal(n, "n_threads", "threads", None)? {
                Some(r) => Ok(Err(r)),
                None => Err(fail("the threads of the call are not a count")),
            },
        };
    }
    let o = crate::rview::option(crate::rview::sym_r8_n_threads());
    if is_null(o) {
        return Ok(Ok(
            i32::try_from(rtemis_r8::settings::builtin_threads()).unwrap_or(i32::MAX)
        ));
    }
    match thread_count(o) {
        Some(k) => Ok(Ok(k)),
        None => Ok(Err(refused("r8.n_threads", o, "threads")?)),
    }
}

/// The threads of a call (`call_threads()`), for a function of R8 whose body
/// is R code.
/// @param n Optional Numeric: The argument `n_threads`.
/// @return Integer: The threads; or the refusal of an option or of the
///   argument, which R's `table_result()` raises.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_threads(n: Robj) -> Result<Robj> {
    Ok(match call_threads(unsafe { n.get() })? {
        Ok(k) => Robj::from(k),
        Err(refused) => refused,
    })
}

fn fail(m: impl Into<String>) -> Error {
    Error::Other(m.into())
}

/// The type of the values without declared columns, `R8::Raven`.
pub(crate) fn raven() -> QualifiedName {
    QualifiedName::parse("R8::Raven").expect("a name")
}

fn own(x: SEXP) -> Robj {
    unsafe { Robj::from_sexp(x) }
}

/// The new columns of a result, protected by a holding list until the list of
/// the result holds them: [`NewColumns::into_list`] makes it, after them, or
/// the caller makes it while the holder lives, and the holder's drop empties
/// the holding list. One protected list holds the new columns of a call, so
/// that the protection of each column is one write into the list. A list of
/// the result allocated before its columns, which a collection during the call
/// promotes to an older generation, keeps the columns alive after the call
/// until R collects that generation: R's collections of the youngest
/// generation then free none of the result, and R raises the level of the next
/// collections. The holding list, empty when the call returns, keeps nothing
/// alive.
pub(crate) struct NewColumns {
    holder: Robj,
    len: usize,
}

impl NewColumns {
    /// A holder of at most `n` columns, which allocates no list for none.
    pub(crate) fn with_capacity(n: usize) -> Self {
        let holder = match n {
            0 => unsafe { R_NilValue },
            n => unsafe { Rf_allocVector(SEXPTYPE::VECSXP, n as R_xlen_t) },
        };
        Self {
            holder: own(holder),
            len: 0,
        }
    }

    /// A new vector of type `t` and length `n`, protected until the list is
    /// made.
    pub(crate) fn alloc(&mut self, t: SEXPTYPE, n: usize) -> SEXP {
        self.hold(unsafe { Rf_allocVector(t, n as R_xlen_t) })
    }

    /// `x`, an unprotected new vector, protected until the list is made.
    pub(crate) fn hold(&mut self, x: SEXP) -> SEXP {
        let h = unsafe { self.holder.get() };
        assert!(self.len < xlen(h), "a holder of {} columns", xlen(h));
        unsafe { SET_VECTOR_ELT(h, self.len as R_xlen_t, x) };
        self.len += 1;
        x
    }

    /// The list of the columns, in the order of their allocation.
    pub(crate) fn into_list(self) -> Robj {
        let h = unsafe { self.holder.get() };
        unsafe {
            let list = Rf_allocVector(SEXPTYPE::VECSXP, self.len as R_xlen_t);
            for i in 0..self.len as R_xlen_t {
                SET_VECTOR_ELT(list, i, VECTOR_ELT(h, i));
            }
            own(list)
        }
    }
}

impl Drop for NewColumns {
    fn drop(&mut self) {
        let h = unsafe { self.holder.get() };
        for i in 0..self.len as R_xlen_t {
            unsafe { SET_VECTOR_ELT(h, i, R_NilValue) };
        }
    }
}

/// The names of a list, each once by the checks of the caller.
fn names_of(x: SEXP) -> Vec<String> {
    strings(attr(x, sym_names()))
        .into_iter()
        .map(|s| s.map(|s| s.into_owned()).unwrap_or_default())
        .collect()
}

/// A named list without other attributes.
pub(crate) fn named_list(columns: &[SEXP], names: &[&str]) -> Robj {
    unsafe {
        let out = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, columns.len() as R_xlen_t));
        for (i, c) in columns.iter().enumerate() {
            SET_VECTOR_ELT(out, i as R_xlen_t, *c);
        }
        let r = own(out);
        Rf_unprotect(1);
        let n = Rf_protect(crate::value::strings(names));
        extendr_ffi::Rf_setAttrib(out, sym_names(), n);
        Rf_unprotect(1);
        r
    }
}

/// The value of the table `q` over `columns`, a list of columns in their stored
/// forms, the declared ones first, whose names are `names` and whose metadata is
/// `meta`, by position; a value of no columns holds its `rows` in compact row
/// names.
///
/// # Safety
///
/// On R's main thread, with a protected list that nothing else writes.
pub(crate) unsafe fn value(
    q: &QualifiedName,
    columns: SEXP,
    names: &[&str],
    meta: TableMetadata,
    lookup: &dyn TypeLookup,
    rows: u64,
) -> Result<Robj> {
    unsafe {
        let columns: Vec<SEXP> = (0..xlen(columns) as R_xlen_t)
            .map(|i| VECTOR_ELT(columns, i))
            .collect();
        let names = Rf_protect(crate::value::strings(names));
        let out = value_of(q, &columns, names, meta, lookup, rows);
        Rf_unprotect(1);
        out
    }
}

/// [`value`] of the columns `columns`, whose names are the character vector
/// `names`. The identity holds `meta`, the metadata that the caller made once
/// for these columns, from their vectors at construction and from the
/// metadata of the value they come from in an operation.
///
/// # Safety
///
/// On R's main thread, with protected columns and names.
unsafe fn value_of(
    q: &QualifiedName,
    columns: &[SEXP],
    names: SEXP,
    meta: TableMetadata,
    lookup: &dyn TypeLookup,
    rows: u64,
) -> Result<Robj> {
    debug_assert_eq!(meta.len(), columns.len());
    unsafe {
        let list = Rf_protect(list_of(columns));
        let out = value_of_list(q, list, names, meta, lookup, rows);
        Rf_unprotect(1);
        out
    }
}

/// [`value_of`] of `list`, a list of the columns that no other object holds,
/// which the value takes as its own.
///
/// # Safety
///
/// On R's main thread, with a protected list and names.
pub(crate) unsafe fn value_of_list(
    q: &QualifiedName,
    list: SEXP,
    names: SEXP,
    meta: TableMetadata,
    lookup: &dyn TypeLookup,
    rows: u64,
) -> Result<Robj> {
    debug_assert_eq!(meta.len(), xlen(list));
    // A raven has no type of a column that it lacks, so each of its rules reads
    // columns that it has.
    debug_assert!(
        *q != raven()
            || meta.rules().iter().all(|r| {
                let held = texts_of(names);
                rtemis_r8::rules::rule_reads(r)
                    .iter()
                    .all(|n| held.contains(n))
            }),
        "a rule of a raven reads a column that the raven lacks"
    );
    debug_assert!(
        match lookup.find(q) {
            Some(TypeDef::Table(def)) =>
                rtemis_r8::metadata::distinct_rules(&def.rules, meta.rules()),
            _ => true,
        },
        "two rules of a table have one ID"
    );
    unsafe {
        let id = crate::value::table_identity(q, names, std::sync::Arc::new(meta), lookup);
        with_identity(id, list, rows)
    }
}

/// [`value_of_list`] under declarations other than the registered ones: `lookup`, in which
/// `q` has the declaration hash `hash`.
///
/// # Safety
///
/// As [`value_of_list`].
pub(crate) unsafe fn value_under(
    q: &QualifiedName,
    hash: rtemis_r8::identity::Digest,
    list: SEXP,
    names: SEXP,
    meta: TableMetadata,
    lookup: &dyn TypeLookup,
    rows: u64,
) -> Result<Robj> {
    let meta = std::sync::Arc::new(meta);
    unsafe {
        let id = crate::value::table_identity_under(q, hash, lookup, names, meta);
        with_identity(id, list, rows)
    }
}

/// The value of the identity `id`, unprotected, over `list`, which states its `rows` rows
/// where it has no column.
///
/// # Safety
///
/// As [`value_of_list`].
unsafe fn with_identity(
    id: std::result::Result<SEXP, (&'static str, String)>,
    list: SEXP,
    rows: u64,
) -> Result<Robj> {
    unsafe {
        let id = Rf_protect(id.map_err(|(_, m)| fail(m))?);
        let x = own(crate::value::new(list, id));
        if xlen(list) == 0 && rows > 0 {
            set_rows(x.get(), rows);
        }
        Rf_unprotect(1);
        Ok(x)
    }
}

/// A list of `columns`, without attributes, unprotected.
///
/// # Safety
///
/// On R's main thread, with protected columns.
unsafe fn list_of(columns: &[SEXP]) -> SEXP {
    unsafe {
        let list = Rf_allocVector(SEXPTYPE::VECSXP, columns.len() as R_xlen_t);
        for (i, &c) in columns.iter().enumerate() {
            SET_VECTOR_ELT(list, i as R_xlen_t, c);
        }
        list
    }
}

/// The metadata of the columns of `fields`, a named list that R gives to make a
/// value of the table `def`: each column that `def` does not declare stores the
/// type that `types` gives it by name, or that of its vector, and the facts
/// that `facts` gives it by name; a fact `of` that names no column of `fields`
/// is dropped. In the order of `fields`.
pub(crate) fn draft_metadata(
    fields: SEXP,
    def: &TableDef,
    mut facts: HashMap<String, ColumnFacts>,
    types: &mut HashMap<String, FieldType>,
) -> TableMetadata {
    let names = names_of(fields);
    // The names are read only for a fact `of`.
    let held = NameIndex::new(names.len());
    crate::rview::build_metadata(
        &def.columns,
        names.iter().enumerate().map(|(i, n)| {
            let f = (!facts.is_empty())
                .then(|| facts.remove(n.as_str()))
                .flatten();
            (
                n.as_str(),
                Some(unsafe { VECTOR_ELT(fields, i as R_xlen_t) }),
                retarget(f.as_ref(), &|t| {
                    held.find(t, |j| names[j].as_str())
                        .first()
                        .map(|_| t.to_string())
                }),
                (!types.is_empty())
                    .then(|| types.remove(n.as_str()))
                    .flatten(),
            )
        }),
    )
}

/// The value of the table `q` over the validated columns of `fields`, a named
/// list whose metadata is `meta`, by position ([`draft_metadata`]): each column in its
/// stored form, and a vector of its own with `own_vectors`, the declared columns
/// first.
pub(crate) fn assemble(
    fields: SEXP,
    q: &QualifiedName,
    def: &TableDef,
    meta: TableMetadata,
    own_vectors: bool,
    lookup: &dyn TypeLookup,
) -> Result<Robj> {
    let given = names_of(fields);
    let given: Vec<&str> = given.iter().map(String::as_str).collect();
    let cols: Vec<SEXP> = (0..given.len())
        .map(|i| unsafe { VECTOR_ELT(fields, i as R_xlen_t) })
        .collect();
    assemble_columns(
        &cols,
        &given,
        &|_| true,
        &|_| None,
        q,
        def,
        meta,
        own_vectors,
        lookup,
        list_rows(fields),
        None,
    )
}

/// What a value made from a held table value takes from it: the identity of
/// the held value, where the new value keeps its names and its metadata, and
/// the character vector of its names, which are the first names of the new
/// value.
struct FromHeld {
    id: Option<SEXP>,
    names: SEXP,
}

/// [`assemble`] of the columns `cols`, whose names are `names` and whose
/// metadata is `meta`, in that order, of which those whose positions `new`
/// answers for are put in their stored forms, of the type that `typed` gives a
/// column that the table's type does not declare, or else of the type that
/// `meta` stores; the others are in their stored forms already. `typed` gives a
/// written column the type it keeps, which `meta` does not store where it is
/// the default of its kind. `rows` is the row count of a value of no columns.
/// Where the columns keep their order, the value takes the identity or the
/// strings of the names that `from` gives.
#[allow(clippy::too_many_arguments)]
fn assemble_columns(
    cols: &[SEXP],
    names: &[&str],
    new: &dyn Fn(usize) -> bool,
    typed: &dyn Fn(&str) -> Option<FieldType>,
    q: &QualifiedName,
    def: &TableDef,
    meta: TableMetadata,
    own_vectors: bool,
    lookup: &dyn TypeLookup,
    rows: u64,
    from: Option<FromHeld>,
) -> Result<Robj> {
    let order = column_order(&def.columns, names);
    // The new columns, each held as it is made until the list of the value
    // holds it, after the loop.
    let mut made = NewColumns::with_capacity(order.iter().filter(|&&i| new(i)).count());
    let mut out: Vec<SEXP> = Vec::with_capacity(order.len());
    let index = NameIndex::new(def.columns.len());
    for (k, &i) in order.iter().enumerate() {
        if new(i) {
            let given = typed(names[i]);
            let stored = given.as_ref().or(meta.stored_type(i));
            // The declared columns lead `order`.
            let declared = match def.columns.get(k) {
                Some(c) if c.name.as_str() == names[i] => Some(c),
                _ => index
                    .find(names[i], |j| def.columns[j].name.as_str())
                    .first()
                    .map(|j| &def.columns[j]),
            };
            out.push(stored_column(
                cols[i],
                names[i],
                declared,
                stored,
                own_vectors,
                &mut made,
            )?);
        } else {
            out.push(cols[i]);
        }
    }
    // The columns are in their stored forms, so that a default given for
    // numbers in the other storage is the type of its column's vector.
    let meta = meta.without_defaults();
    let in_order = order.iter().enumerate().all(|(k, &i)| k == i);
    let from = from.filter(|_| in_order);
    if let Some(id) = from.as_ref().and_then(|f| f.id) {
        unsafe {
            let list = Rf_protect(list_of(&out));
            let x = own(crate::value::new(list, id));
            Rf_unprotect(1);
            return Ok(x);
        }
    }
    let meta = match in_order {
        true => meta,
        false => meta
            .gather(&order)
            .keep_unique(&meta, |k| Some(order[k]), Distinct::RowsOnce),
    };
    let names: Vec<&str> = order.iter().map(|&i| names[i]).collect();
    unsafe {
        let strings = Rf_protect(match &from {
            // The strings of the held names, and new ones for the names after
            // them.
            Some(f) if xlen(f.names) == names.len() => f.names,
            Some(f) => {
                let kept = xlen(f.names);
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, names.len() as R_xlen_t));
                for (i, n) in names.iter().enumerate() {
                    let c = if i < kept {
                        STRING_ELT(f.names, i as R_xlen_t)
                    } else {
                        crate::construct::mkchar(n)
                    };
                    SET_STRING_ELT(v, i as R_xlen_t, c);
                }
                Rf_unprotect(1);
                v
            }
            None => crate::value::strings(&names),
        });
        let value = value_of(q, &out, strings, meta, lookup, rows);
        Rf_unprotect(1);
        value
    }
}

/// The column `col`, named `name`, of an R8 table whose type declares
/// it as `declared`, or not at all, and whose metadata stores the type
/// `stored`, in its stored form: a factor of the declared or stored levels, an
/// atomic vector of its type, or a view of `col`; a copy with `own_vectors`.
/// `made` holds the column, which is protected while `made` lives.
fn stored_column(
    col: SEXP,
    name: &str,
    declared: Option<&ColumnDef>,
    stored: Option<&FieldType>,
    own_vectors: bool,
    made: &mut NewColumns,
) -> Result<SEXP> {
    // An extra column that is a logical, integer, double, or character vector
    // without attributes is in its stored form, unless the type stored for it
    // holds its numbers in the other storage (`r8to_raven(types = )`).
    let bare = declared.is_none()
        && crate::rview::attrib_count(col) == 0
        && matches!(
            sexptype(col),
            SEXPTYPE::LGLSXP | SEXPTYPE::INTSXP | SEXPTYPE::REALSXP | SEXPTYPE::STRSXP
        )
        && stored
            .and_then(rtemis_r8::metadata::ColumnKind::of)
            .is_none_or(|k| Some(k) == crate::rview::column_kind(col));
    let ty = match declared {
        _ if bare => None,
        Some(c) => Some(c.ty.clone()),
        // A column that stores no type has the default of its vector's kind,
        // whose date-times have an unset zone also where the vector has one.
        None => stored.cloned().or_else(|| {
            (crate::rview::column_kind(col))
                .and_then(rtemis_r8::metadata::ColumnKind::default_type)
                .or_else(|| crate::rview::infer_column(col))
        }),
    };
    let inner = ty.as_ref().map(FieldType::present);
    // Each vector made here is unprotected until `made` holds it, with no
    // allocation between.
    let stored = match inner {
        _ if bare => None,
        Some(t @ (FieldType::Factor { .. } | FieldType::FactorOpen { .. })) => {
            let (levels, ordered) = t.factor_parts().unwrap_or((None, false));
            factor(col, levels, ordered, own_vectors)
        }
        Some(t) => atomic(col, t, own_vectors),
        None => return Err(fail(format!("column `{name}` has no type"))),
    };
    Ok(made.hold(match stored {
        Some(x) => x,
        None if own_vectors => unsafe { Rf_duplicate(col) },
        None => crate::value::viewed_vector(col),
    }))
}

/// The value of the table `q` of the columns of `fields`, whose names are
/// `names`, or the problems of one, where the columns come from a value whose
/// metadata is `held`, by position: each column that `def` does not declare
/// keeps the type, the facts, and the mark `unique` that `held` gives it. Every
/// column is checked: values that enter a table from R are not known to satisfy its type. A
/// factor column is the stored form of a value made under an earlier
/// declaration, whose levels are re-coded by label (`r8update()`). The unit of
/// a column that `held` states is held against the declared one. The value
/// comes with the changes that its columns' stored forms make.
pub(crate) fn check_and_assemble(
    fields: SEXP,
    names: &[String],
    q: &QualifiedName,
    def: &TableDef,
    held: Option<&TableMetadata>,
    lookup: &dyn TypeLookup,
) -> Result<Outcome> {
    let cols: Vec<SEXP> = (0..xlen(fields) as R_xlen_t)
        .map(|i| unsafe { VECTOR_ELT(fields, i) })
        .collect();
    let names: Vec<&str> = names.iter().map(String::as_str).collect();
    let draft = named_list(&cols, &names);
    if let Some(n) = compact_rows(fields) {
        set_rows(unsafe { draft.get() }, n);
    }
    let held = held.filter(|m| m.len() == names.len());
    // The names are read only for a fact `of`.
    let present = NameIndex::new(names.len());
    let meta = crate::rview::build_metadata(
        &def.columns,
        names.iter().enumerate().map(|(i, &n)| {
            let (ty, f) = held.map_or((None, None), |m| (m.stored_type(i).cloned(), m.facts(i)));
            (
                n,
                Some(cols[i]),
                retarget(f, &|t| {
                    present.find(t, |j| names[j]).first().map(|_| t.to_string())
                }),
                ty,
            )
        }),
    );
    // The check below reads every cell of a marked column.
    let declared = NameIndex::new(def.columns.len());
    let of_type = |i: usize| declared.find(names[i], |j| def.columns[j].name.as_str());
    let meta = match held {
        Some(held) => meta.keep_unique(
            held,
            |i| Some(i).filter(|&i| of_type(i).first().is_none()),
            Distinct::Checked,
        ),
        None => meta,
    };
    let options = Options {
        earlier_levels: true,
        ..Default::default()
    };
    let checked = with_cache(|cache| {
        check_access(
            RView::Draft(unsafe { draft.get() }, "", Some(&meta)),
            q,
            lookup,
            cache,
            options,
        )
    });
    // The unit of a column that `held` states, which no declaration of the value
    // does, against the unit that `def` declares for the column.
    let mut errors: Vec<ValueError> = (0..held.map_or(0, TableMetadata::len))
        .filter_map(|i| {
            let unit = held?.facts(i)?.unit.as_deref()?;
            unit_problem(Some(unit), &def.columns[of_type(i).first()?])
        })
        .collect();
    errors.extend(checked.errors);
    if !errors.is_empty() {
        return Ok(Err(errors));
    }
    let v = assemble(unsafe { draft.get() }, q, def, meta, false, lookup)?;
    Ok(Ok((v, checked.changes)))
}

/// A table value with the changes that its columns' stored forms make, or the
/// problems that refuse it.
pub(crate) type Outcome = std::result::Result<(Robj, Vec<Change>), Vec<ValueError>>;

/// A table value of a write with the changes that its columns' stored forms
/// make, or what refuses the write.
pub(crate) type Written = std::result::Result<(Robj, Vec<Change>), NotAssigned>;

/// A table value, its type, and the registry.
struct Held {
    /// The value.
    x: SEXP,
    q: QualifiedName,
    docs: std::sync::Arc<rtemis_r8::compiled::Snapshot>,
    /// The names of the columns, read from the strings of `x`, which the caller
    /// keeps protected for the call: a `Held` lives within one call.
    names: Names,
    /// The character vector of the names.
    names_of: SEXP,
    /// The identity of the value.
    id: SEXP,
    columns: SEXP,
    /// The metadata of the value, which its identity holds, by position, and
    /// which lives as long as the value that the caller keeps protected; that
    /// of its vectors for a value whose identity holds none for its columns.
    meta: Cow<'static, TableMetadata>,
    rows: u64,
}

/// The names of a table value's columns, read as text on their first read in
/// the call ([`Held::name()`] reads one), so that a call that finds a few columns
/// by their names ([`Held::position()`]) reads no other name. The text lives with
/// the `Held`, within one call.
struct Names {
    of: SEXP,
    read: NamesRead<'static>,
}

impl Names {
    /// The name at `i`, read from its string.
    fn at(&self, i: usize) -> Cow<'static, str> {
        string_elt(self.of, i).unwrap_or_default()
    }
}

impl std::ops::Deref for Names {
    type Target = [Cow<'static, str>];

    fn deref(&self) -> &Self::Target {
        self.read.texts(|i| self.at(i))
    }
}

/// Why [`Held::of`] does not read an object as a table value.
enum NotHeld {
    /// An object that is no value of a table type.
    Kind,
    /// A value whose type or declaration does not read, in words.
    Other(String),
}

impl std::fmt::Display for NotHeld {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            NotHeld::Kind => write!(f, "the object is not an R8 table"),
            NotHeld::Other(m) => write!(f, "{m}"),
        }
    }
}

impl Held {
    /// The table value `x`; the text of what refuses another object.
    fn of(x: SEXP) -> std::result::Result<Held, String> {
        Held::from_value(x).map_err(|e| e.to_string())
    }

    /// The table value `x`, or why it is none.
    fn from_value(x: SEXP) -> std::result::Result<Held, NotHeld> {
        let id = crate::value::id(x).ok_or(NotHeld::Kind)?;
        let name = crate::value::type_name_of(id).ok_or(NotHeld::Kind)?;
        let q = QualifiedName::parse(&name).map_err(|e| NotHeld::Other(e.to_string()))?;
        let docs = registry().snapshot();
        let Some(TypeDef::Table(_)) = docs.find(&q) else {
            return Err(NotHeld::Kind);
        };
        if !crate::value::current(id)
            && let Some(o) = crate::value::other(x)
        {
            let why = o.message(&RSyntax);
            return Err(NotHeld::Other(format!("the value was {why}")));
        }
        let names_of = crate::value::names_of(id);
        let width = xlen(names_of);
        let names = Names {
            of: names_of,
            read: NamesRead::new(width),
        };
        let columns = crate::value::fields(x);
        // A value's identity holds the metadata made with it, or none where no
        // column stores a type or a fact.
        let meta = match crate::value::table_metadata_of(id) {
            Some(m) if m.len() == width => Cow::Borrowed(m),
            None => Cow::Owned(TableMetadata::empty(width)),
            Some(_) => {
                let Some(TypeDef::Table(def)) = docs.find(&q) else {
                    return Err(NotHeld::Kind);
                };
                Cow::Owned(crate::rview::build_metadata(
                    &def.columns,
                    names.iter().enumerate().map(|(i, n)| {
                        let col = unsafe { VECTOR_ELT(columns, i as R_xlen_t) };
                        (n.as_ref(), Some(col), ColumnFacts::default(), None)
                    }),
                ))
            }
        };
        Ok(Held {
            x,
            q,
            docs,
            names,
            names_of,
            id,
            columns,
            meta,
            rows: list_rows(x),
        })
    }

    fn def(&self) -> &TableDef {
        match self.docs.find(&self.q) {
            Some(TypeDef::Table(t)) => t,
            _ => unreachable!("checked by `of`"),
        }
    }

    /// The index of the names of the type's declared columns, which every call
    /// over its values shares. `of` finds the type in `docs`, so its compiled
    /// form exists.
    fn declared_names(&self) -> &NameIndex {
        match self.docs.compiled(&self.q) {
            Some(compiled) => compiled.declared_names(),
            None => unreachable!(),
        }
    }

    fn column(&self, i: usize) -> SEXP {
        unsafe { VECTOR_ELT(self.columns, i as R_xlen_t) }
    }

    /// The name of the column at `i`, read alone where the names are not read.
    fn name(&self, i: usize) -> Cow<'static, str> {
        self.names.read.name(i, |i| self.names.at(i))
    }

    /// The position of the column `name`: by the address of its string for the
    /// first lookups of the call ([`crate::rview::name_position()`]), and past
    /// them among the names, read once ([`NamesRead::find()`]).
    fn position(&self, name: &str) -> Option<usize> {
        let scan = |n: &str| crate::rview::name_position(self.names_of, n);
        self.names.read.find(name, scan, |i| self.names.at(i))
    }

    /// The declaration of the column `name`, which is at `at` of the table
    /// where the table holds it.
    fn declared(&self, at: Option<usize>, name: &str) -> Option<&ColumnDef> {
        let columns = &self.def().columns;
        declared_at(
            self.declared_names(),
            columns,
            at.unwrap_or(usize::MAX),
            name,
        )
    }

    /// Whether the column `name` at `i` of the table is sensitive.
    fn is_sensitive(&self, i: usize, name: &str) -> bool {
        let declared = self.declared(Some(i), name).map(|c| &c.field);
        rtemis_r8::access::is_sensitive(declared, &self.meta, i)
    }

    /// The first position of each of `names`, found in one pass of the names
    /// ([`crate::rview::names_found()`]), or each by [`Held::position`] where
    /// R holds the names as ALTREP.
    fn positions(&self, names: &[&str]) -> Vec<Option<usize>> {
        match crate::rview::names_found(self.names_of, names) {
            Some(found) => found.iter().map(|f| f.first()).collect(),
            None => names.iter().map(|n| self.position(n)).collect(),
        }
    }
}

/// A value of the table `type_name` of the columns of `columns`, a named list of
/// vectors, or the problems of one. Each column that the type does not declare
/// takes the type that `types` gives it, or that of its vector, and stores it
/// where it differs from the default of its kind; its cells are checked against
/// it. The table's own rules are `rules`, which its rows satisfy, each read
/// against the columns of their types. The metadata is made once, here, from
/// the vectors, and the value holds it.
///
/// @param columns List: The columns by name.
/// @param type_name Character: The qualified type name.
/// @param own Logical: Copy each vector, for columns that a data.table holds.
/// @param types List or `NULL`: The column types of extra columns, by name, each
///   a column type (`r8_is_column_type()`).
/// @param rules List or `NULL`: The table's own rules, `rule()` values.
/// @return The value, the problems, or the refusal of a name of `types` that is
///   no column, an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_new(
    columns: Robj,
    type_name: crate::utf8::Utf8,
    own: bool,
    types: Robj,
    rules: Robj,
) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { columns.get() }, || {
        let q = QualifiedName::parse(&type_name).map_err(|e| fail(e.to_string()))?;
        let given = given_types(unsafe { types.get() })?;
        if !given.is_empty()
            && let Some(refused) =
                types_refusal(unsafe { types.get() }, &names_of(unsafe { columns.get() }))
        {
            return Ok(refused);
        }
        table_new(
            unsafe { columns.get() },
            &q,
            own,
            HashMap::new(),
            given,
            unsafe { types.get() },
            unsafe { rules.get() },
            &|meta| meta,
            &|_| {},
        )
    })
}

/// The problems `errors` of columns of which `types`, a named list or `NULL`,
/// types some, with the suggestions of `crate::caller::with_stated_types()`,
/// which reads the user's call in a refusal alone.
fn typed_problems(errors: &[ValueError], types: SEXP) -> Result<Robj> {
    let types = given_types(types)?;
    problems(&crate::caller::with_stated_types(None, errors, &types))
}

/// The refusal of the first name of `types`, a named list or `NULL`, that is
/// none of `columns`, the names of the columns whose types it states.
fn types_refusal<S: AsRef<str>>(types: SEXP, columns: &[S]) -> Option<Robj> {
    let asked = names_of(types);
    let asked = asked.iter().map(String::as_str);
    rtemis_r8::table::facts::unknown_column_refusal(asked, columns, &RSyntax).map(|d| refusal(&d))
}

/// The refusal of a type stated for a column that the table lacks, for a call
/// that reads the columns after it checks their types, such as `r8set_types()`.
///
/// @param types List: The column types, by the name of their column.
/// @param columns Character: The names of the table's columns.
/// @return `NULL`, or the refusal of the first name of `types` that is no
///   column, an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_types_refusal(types: Robj, columns: Robj) -> Robj {
    let columns: Vec<Cow<'_, str>> = (0..xlen(unsafe { columns.get() }))
        .map(|i| string_elt(unsafe { columns.get() }, i).unwrap_or_default())
        .collect();
    types_refusal(unsafe { types.get() }, &columns).unwrap_or_else(|| ().into())
}

/// The column types of `types`, a named list or `NULL`, by the name of their
/// column.
fn given_types(types: SEXP) -> Result<HashMap<String, FieldType>> {
    names_of(types)
        .into_iter()
        .enumerate()
        .map(|(i, k)| {
            let ty = crate::fieldtype::column_type(unsafe { VECTOR_ELT(types, i as R_xlen_t) })
                .ok_or_else(|| fail(format!("`types${k}` is not a column type")))?;
            Ok((k, ty))
        })
        .collect()
}

/// A value of the table `q` of the columns of `columns`, a named list of
/// vectors, or the problems of one, as [`r8_table_new()`] makes it, with the
/// facts `facts` and the column types of extra columns `given`, each by the
/// name of its column; `stated` is the user's list of them, or `NULL`; `marked` gives
/// the metadata of the checked columns the marks `unique` of the result; and
/// `place` moves the errors of the check to where the refusal names them.
#[allow(clippy::too_many_arguments)]
fn table_new(
    columns: SEXP,
    q: &QualifiedName,
    own: bool,
    facts: HashMap<String, ColumnFacts>,
    mut given: HashMap<String, FieldType>,
    stated: SEXP,
    rules: SEXP,
    marked: &dyn Fn(TableMetadata) -> TableMetadata,
    place: &dyn Fn(&mut [ValueError]),
) -> Result<Robj> {
    let docs = registry().snapshot();
    let Some(TypeDef::Table(def)) = docs.find(q) else {
        return problems(&[ValueError::unknown_type(String::new(), q)]);
    };
    let typed = missing_columns(columns, &given);
    let xs = typed.as_ref().map_or(columns, |t| unsafe { t.get() });
    let own_rules =
        crate::reader::rules(rules, "/rules").map_err(|p| fail(p.message_in(&RSyntax)))?;
    let meta = draft_metadata(xs, def, facts, &mut given).with_rules(own_rules);
    let options = rtemis_r8::validate::Options {
        types_given: true,
        ..crate::conversion::options()
    };
    let mut checked = with_cache(|cache| {
        check_access(RView::Draft(xs, "", Some(&meta)), q, &*docs, cache, options)
    });
    if !checked.errors.is_empty() {
        place(&mut checked.errors);
        return typed_problems(&checked.errors, stated);
    }
    let out = assemble(xs, q, def, marked(meta), own, &*docs)?;
    crate::conversion::note(
        crate::conversion::given_values_of_type(&q.to_string(), ""),
        checked.changes,
    );
    Ok(out)
}

/// The value of the table type `type_name` made from the table value `x`, or the
/// problems of one, for `r8convert()` (`rtemis_r8::table::convert`): the type
/// decides the columns that it declares, and the value keeps the types and the
/// facts of the other columns and the rules of `x`. The columns whose types
/// follow from those of `x` are shared and not read. What the declaration
/// replaces, and the rules that read a column that `x` lacks, are noted for the
/// call's messages (`convert_replaced`, `rules_dropped`).
///
/// @param x An R8 table.
/// @param type_name Character: The qualified type name.
/// @return The value, the problems, or a refusal, an object of class
///   `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_convert(x: Robj, type_name: crate::utf8::Utf8) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { x.get() }, || {
        let q = QualifiedName::parse(&type_name).map_err(|e| fail(e.to_string()))?;
        match Held::from_value(unsafe { x.get() }) {
            Ok(h) => table_convert(&h, &q),
            Err(e) => Ok(not_held_refusal(e, unsafe { x.get() })),
        }
    })
}

/// [`r8_table_convert()`] of the table value `h` to the type `q`.
fn table_convert(h: &Held, q: &QualifiedName) -> Result<Robj> {
    let Some(TypeDef::Table(def)) = h.docs.find(q) else {
        return problems(&[ValueError::unknown_type(String::new(), q)]);
    };
    let from = h.def();
    let names: Vec<&str> = h.names.iter().map(|s| &**s).collect();
    let index = NameIndex::new(from.columns.len());
    let declared = |i: usize| {
        index
            .find(names[i], |j| from.columns[j].name.as_str())
            .first()
            .map(|j| &from.columns[j])
    };
    let units = (0..names.len()).map(|i| (names[i], unit_at(from, &index, &h.meta, names[i], i)));
    let marks = (0..names.len()).map(|i| {
        let of = declared(i).map(|c| &c.field);
        (names[i], rtemis_r8::access::is_sensitive(of, &h.meta, i))
    });
    let taking = |i: usize| Taking::Converted {
        declared: declared(i).is_some(),
    };
    if let Some(r) = units_refusal(units, &def.columns, q, taking)
        .or_else(|| sensitive_refusal(marks, &def.columns, q, taking))
    {
        return Ok(refusal(&Diagnostic::refusal(&r, &RSyntax)));
    }
    let ty = |i: usize| {
        let of = declared(i).map(|c| &c.ty);
        let cells = RView::Whole(h.column(i));
        rtemis_r8::access::column_type(&h.meta, i, names[i], of, RView::Whole(h.x), cells).ok()
    };
    let c = rtemis_r8::table::convert::convert(from, &h.meta, &names, &ty, def, &q.to_string());
    let cols: Vec<SEXP> = (0..names.len()).map(|i| h.column(i)).collect();
    let options = crate::conversion::options();
    let checked = match &c.part {
        Some(p) if p.is_empty() => Default::default(),
        Some(p) => {
            let draft = named_list(
                &p.columns.iter().map(|&i| cols[i]).collect::<Vec<_>>(),
                &p.columns.iter().map(|&i| names[i]).collect::<Vec<_>>(),
            );
            set_rows(unsafe { draft.get() }, h.rows);
            let mut found = with_cache(|cache| {
                check_table_access(
                    RView::Draft(unsafe { draft.get() }, "", p.meta.as_ref()),
                    &p.declared,
                    true, // open
                    &p.rules,
                    &*h.docs,
                    cache,
                    options,
                )
            });
            p.place(&mut found.errors);
            found
        }
        None => {
            let draft = named_list(&cols, &names);
            set_rows(unsafe { draft.get() }, h.rows);
            with_cache(|cache| {
                check_access(
                    RView::Draft(unsafe { draft.get() }, "", Some(&c.meta)),
                    q,
                    &*h.docs,
                    cache,
                    options,
                )
            })
        }
    };
    if !checked.errors.is_empty() {
        return problems(&checked.errors);
    }
    let stored = |i: usize| c.cells[i];
    let out = assemble_columns(
        &cols,
        &names,
        &stored,
        &|_| None,
        q,
        def,
        c.meta,
        false, // own_vectors
        &*h.docs,
        h.rows,
        Some(FromHeld {
            id: None,
            names: h.names_of,
        }),
    )?;
    crate::conversion::note(
        crate::conversion::given_values_of_type(&q.to_string(), ""),
        checked.changes,
    );
    crate::conversion::note_rules(c.dropped);
    crate::conversion::note_replaced(c.replaced);
    Ok(out)
}

/// The units of the columns of the table value `x`, by name, where `x` is one;
/// any other object states none.
pub(crate) fn units_of(x: SEXP) -> HashMap<String, String> {
    let Ok(h) = Held::of(x) else {
        return HashMap::new();
    };
    let declared = NameIndex::new(h.def().columns.len());
    (0..h.names.len())
        .filter_map(|k| {
            Some((
                h.names[k].to_string(),
                unit_at(h.def(), &declared, &h.meta, &h.names[k], k)?.to_string(),
            ))
        })
        .collect()
}

/// The problems of the columns of the table value `x` whose units differ from
/// those that the table type `ty` declares, each at its column; none for
/// another object or another type.
pub(crate) fn unit_problems(x: SEXP, ty: &FieldType, lookup: &dyn TypeLookup) -> Vec<ValueError> {
    fn of<C: rtemis_r8::ir::Column>(x: SEXP, columns: &[C]) -> Vec<ValueError> {
        if columns.iter().all(|c| c.field().unit.is_none()) {
            return Vec::new();
        }
        let units = units_of(x);
        let unit = |c: &C| units.get(c.field().name.as_str()).map(String::as_str);
        columns
            .iter()
            .filter_map(|c| unit_problem(unit(c), c))
            .collect()
    }
    match ty {
        FieldType::Table { columns, .. } => of(x, columns),
        FieldType::TableOf { of: s, .. } => match lookup.find(s) {
            Some(TypeDef::Struct(s)) => of(x, &s.fields),
            _ => Vec::new(),
        },
        FieldType::Named { name } => match lookup.find(name) {
            Some(TypeDef::Table(t)) => of(x, &t.columns),
            _ => Vec::new(),
        },
        _ => Vec::new(),
    }
}

/// The columns `columns`, a named list, with each column of `NA` alone whose
/// type in `given` is an option of a scalar type, or a factor type of declared
/// levels with `allow_missing = TRUE`, in the stored form of that type, or `None` where no
/// column is: R's logical `NA` is the missing value of each of them, which a
/// column of no other value holds as a logical vector, as `read.csv()` reads an
/// empty column.
fn missing_columns(columns: SEXP, given: &HashMap<String, FieldType>) -> Option<Robj> {
    let mut out: Option<Robj> = None;
    for (i, k) in names_of(columns).iter().enumerate() {
        let col = unsafe { VECTOR_ELT(columns, i as R_xlen_t) };
        let Some(ty) = given.get(k).filter(|t| t.admits_missing()) else {
            continue;
        };
        if !crate::rview::all_missing_logical(col) {
            continue;
        }
        let (inner, _) = ty.split_missing();
        if !inner.takes_untyped_missing() {
            continue;
        }
        let typed = match inner.factor_parts() {
            Some((levels, ordered)) => crate::construct::factor(col, levels, ordered, true),
            None => crate::construct::atomic(col, inner, true),
        };
        let Some(typed) = typed else {
            continue;
        };
        // The new column, protected while the list is made, which then holds
        // it.
        unsafe { Rf_protect(typed) };
        let list = out.get_or_insert_with(|| unsafe {
            let r = own(Rf_protect(crate::value::Rf_shallow_duplicate(columns)));
            Rf_unprotect(1);
            r
        });
        unsafe {
            SET_VECTOR_ELT(list.get(), i as R_xlen_t, typed);
            Rf_unprotect(1);
        }
    }
    out
}

/// Whether `type` declares a column type (`rtemis_r8::ir::is_column_type()`): an
/// atomic type or a factor, with `allow_missing = TRUE` or without it, that passes the
/// checks of a field's type (`rtemis_r8::ir::check_column_type()`).
///
/// @param type Any object.
/// @return Logical.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_is_column_type(r#type: Robj) -> bool {
    crate::fieldtype::column_type(unsafe { r#type.get() })
        .is_some_and(|t| rtemis_r8::ir::check_column_type(&t).is_empty())
}

/// The parts of the metadata of a value of the table `def` made from `h`, whose
/// declaration is `from`: of the column of `h` at position `i`, named `name`
/// in that value, a column that `def` declares stores nothing; a column that
/// `from` does not declare keeps its type and its facts; a column that `from`
/// declares and `def` does not, the column of a raven made from a value of a
/// named type, stores its declared type, its constraints included, with the
/// unit and the description of its declaration. Each column is found in each
/// declaration by one lookup of its name ([`NameIndex`]).
fn parts_of<'a>(
    h: &'a Held,
    from: &'a TableDef,
    def: &'a TableDef,
) -> impl Fn(usize, &str) -> ColumnPart + 'a {
    let (in_from, in_def) = (
        NameIndex::new(from.columns.len()),
        NameIndex::new(def.columns.len()),
    );
    move |i, name| {
        if in_def
            .find(name, |j| def.columns[j].name.as_str())
            .first()
            .is_some()
        {
            return ColumnPart::new(None, ColumnFacts::default());
        }
        match in_from
            .find(&h.names[i], |j| from.columns[j].name.as_str())
            .first()
        {
            Some(j) => {
                let c = &from.columns[j];
                ColumnPart::new(Some(c.ty.clone()), declared_facts(c))
            }
            None => ColumnPart::At(i),
        }
    }
}

/// The value of the columns of `h` at `columns` and of its rows `rows`, each
/// by its position from 0, made by the call `call`
/// (`rtemis_r8::table::extract::extract()`): the vectors of `h` for every row,
/// and otherwise the rows gathered on the call's threads. The value is of the
/// type of `h`, with the identity of `h` where it holds every column of `h` in
/// its place and `h` is of the registered declaration, and a raven where it
/// lacks a required column of the type. Rows that repeat a row are checked
/// against the unique columns kept (`unique_problems()`). The rules that the
/// result leaves and a raven's change of type are noted for the call's
/// messages (`rules_dropped`, `type_changed`).
fn extracted_value(h: &Held, columns: &[usize], rows: Rows<'_>, call: ExtractCall) -> Result<Robj> {
    let e = extract(
        h.def(),
        &h.q,
        &*h.docs,
        &h.meta,
        &|t| h.position(t),
        &|k| h.name(k),
        columns,
        rows,
        call,
    )
    .map_err(|e| fail(e.to_string()))?;
    let from: Vec<SEXP> = e.columns.iter().map(|&k| h.column(k)).collect();
    let (gathered, n) = match rows {
        Rows::Every => (None, h.rows),
        Rows::At(at) | Rows::Once(at) => {
            let writes = match crate::strings::writes_for(from.iter().copied())? {
                Ok(w) => w,
                Err(refused) => return Ok(refused),
            };
            (Some(gather_rows(&from, at, writes)), at.len() as u64)
        }
    };
    let list: Vec<SEXP> = match &gathered {
        None => from,
        Some(g) => (0..from.len())
            .map(|i| unsafe { VECTOR_ELT(g.get(), i as R_xlen_t) })
            .collect(),
    };
    if !e.unique.is_empty() {
        let at = e.columns.iter().zip(&list);
        let kept: HashMap<usize, SEXP> = at.map(|(&k, &v)| (k, v)).collect();
        if let Some(refused) = unique_problems(h, &e.unique, |i| kept[&i], n) {
            return refused;
        }
    }
    // A list of no columns holds no count of rows, which `value_of()` stores.
    if e.keeps_columns
        && !columns.is_empty()
        && crate::value::is_of_registered_declaration(h.id, &h.q, &*h.docs)
    {
        return Ok(unsafe {
            let list = Rf_protect(list_of(&list));
            let x = own(crate::value::new(list, h.id));
            Rf_unprotect(1);
            x
        });
    }
    if let Some(r) = e.rules_dropped {
        crate::conversion::note_rules(r);
    }
    if let Some(t) = e.type_changed {
        crate::conversion::note_type_changed(t);
    }
    let q = if e.keeps_type { h.q.clone() } else { raven() };
    unsafe {
        // The names are the strings of `x`.
        let strings = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, list.len() as R_xlen_t));
        for (i, &k) in e.columns.iter().enumerate() {
            SET_STRING_ELT(
                strings,
                i as R_xlen_t,
                STRING_ELT(h.names_of, k as R_xlen_t),
            );
        }
        let out = value_of(&q, &list, strings, e.meta.into_owned(), &*h.docs, n);
        Rf_unprotect(1);
        out
    }
}

/// The columns of `h` as a raven, for the result of `function` whose columns
/// `takes_missing` admit missing values, which the type of `h` does not allow, and its
/// change of type (`rtemis_r8::table::extract::as_raven()`).
fn value_as_raven(
    h: &Held,
    function: &str,
    takes_missing: Vec<String>,
) -> Result<(Robj, Option<TypeChanged>)> {
    let e = as_raven(
        h.def(),
        &h.q,
        &*h.docs,
        &h.meta,
        &|t| h.position(t),
        &|k| h.name(k),
        function,
        takes_missing,
    )
    .map_err(|e| fail(e.to_string()))?;
    let columns: Vec<SEXP> = e.columns.iter().map(|&k| h.column(k)).collect();
    // SAFETY: a raven has the columns of `h` in their order, so the names are those of `h`,
    // which holds the columns and the names.
    let made = unsafe {
        value_of(
            &raven(),
            &columns,
            h.names_of,
            e.meta.into_owned(),
            &*h.docs,
            h.rows,
        )
    }?;
    Ok((made, e.type_changed))
}

/// The elements that `indx` asks for of the numbers of `v`, for `x[indx]` of a view
/// of `v` (`field.c`): R gives positions from 1, and a missing one and one past the
/// end are missing elements. NULL for another vector, which R extracts.
///
/// # Safety
///
/// On R's main thread, with protected vectors.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_extract(v: SEXP, indx: SEXP) -> SEXP {
    const NA_DOUBLE: u64 = rtemis_r8::abi::NA_DOUBLE_BITS;
    unsafe {
        let t = sexptype(v);
        let (p, q) = (DATAPTR_OR_NULL(v), DATAPTR_OR_NULL(indx));
        let numbers = matches!(t, SEXPTYPE::REALSXP | SEXPTYPE::INTSXP | SEXPTYPE::LGLSXP);
        if !numbers || p.is_null() || q.is_null() {
            return std::ptr::null_mut();
        }
        let (n, m) = (xlen(v), xlen(indx));
        let out = Rf_allocVector(t, m as R_xlen_t);
        // The 0-based position of element `k` of the index, or `n` for none.
        macro_rules! take {
            ($from:expr, $to:expr, $na:expr) => {{
                let (from, to) = ($from, $to);
                if sexptype(indx) == SEXPTYPE::INTSXP {
                    let at = crate::rview::slice(q.cast::<i32>(), m);
                    for (k, &i) in at.iter().enumerate() {
                        let i = i as u32 as usize;
                        *to.add(k) = if i.wrapping_sub(1) < n && i <= i32::MAX as usize {
                            *from.add(i - 1)
                        } else {
                            $na
                        };
                    }
                } else {
                    let at = crate::rview::slice(q.cast::<f64>(), m);
                    for (k, &i) in at.iter().enumerate() {
                        *to.add(k) = if i >= 1.0 && i < n as f64 + 1.0 {
                            *from.add(i as usize - 1)
                        } else {
                            $na
                        };
                    }
                }
            }};
        }
        match t {
            SEXPTYPE::REALSXP => take!(p.cast::<f64>(), REAL(out), f64::from_bits(NA_DOUBLE)),
            SEXPTYPE::INTSXP => take!(p.cast::<i32>(), INTEGER(out), i32::MIN),
            _ => take!(p.cast::<i32>(), LOGICAL(out), i32::MIN),
        }
        out
    }
}

/// The least or the greatest of the numbers of `v`, for `min()` and `max()` of a view
/// of `v`: as doubles into `out`, and 1. 0 for a vector without elements, with a
/// missing one, or without an array, which R reads. The result is exact, so that it
/// is R's.
///
/// # Safety
///
/// On R's main thread; `out` is writable.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_extreme(v: SEXP, greatest: i32, out: *mut f64) -> i32 {
    let p = unsafe { DATAPTR_OR_NULL(v) };
    let n = xlen(v);
    if p.is_null() || n == 0 {
        return 0;
    }
    const LANES: usize = 16;
    let found = match sexptype(v) {
        SEXPTYPE::REALSXP => {
            let x = unsafe { crate::rview::slice(p.cast::<f64>(), n) };
            let sign = if greatest != 0 { -1.0 } else { 1.0 };
            let mut least = [f64::INFINITY; LANES];
            let mut nan = false;
            let (chunks, rest) = x.as_chunks::<LANES>();
            for &v in rest {
                nan |= v.is_nan();
                least[0] = if sign * v < least[0] {
                    sign * v
                } else {
                    least[0]
                };
            }
            for c in chunks {
                for (l, &v) in least.iter_mut().zip(c) {
                    nan |= v.is_nan();
                    *l = if sign * v < *l { sign * v } else { *l };
                }
            }
            // Which of the two zeros is the least is R's to say.
            (!nan)
                .then(|| sign * least.iter().copied().fold(f64::INFINITY, f64::min))
                .filter(|x| *x != 0.0)
        }
        SEXPTYPE::INTSXP => {
            let x = unsafe { crate::rview::slice(p.cast::<i32>(), n) };
            let (mut low, mut high) = (i32::MAX, i32::MIN);
            for &v in x {
                low = low.min(v);
                high = high.max(v);
            }
            // `NA` is the least integer.
            (low != i32::MIN).then_some(f64::from(if greatest != 0 { high } else { low }))
        }
        _ => None,
    };
    match found {
        Some(x) => {
            unsafe { *out = x };
            1
        }
        None => 0,
    }
}

/// Why an index asks for nothing.
enum NotAsked {
    /// A fault that the core finds in the index.
    Fault(IndexFault),
    /// An index of another kind of object than the index takes.
    Kind,
    /// The record of another refusal, such as a rule's.
    Record(Box<Diagnostic>),
}

impl From<IndexFault> for NotAsked {
    fn from(f: IndexFault) -> Self {
        NotAsked::Fault(f)
    }
}

/// What an index asks for, or why it asks for nothing.
type Asked = std::result::Result<Vec<u32>, NotAsked>;

/// The elements of the R vector `x` of integers or logical values.
fn ints(x: SEXP) -> Cow<'static, [i32]> {
    let len = xlen(x);
    let p = unsafe { DATAPTR_OR_NULL(x) };
    if !p.is_null() {
        return Cow::Borrowed(unsafe { crate::rview::slice(p.cast::<i32>(), len) });
    }
    let logical = sexptype(x) == SEXPTYPE::LGLSXP;
    Cow::Owned(
        (0..len)
            .map(|k| unsafe {
                if logical {
                    LOGICAL_ELT(x, k as R_xlen_t)
                } else {
                    INTEGER_ELT(x, k as R_xlen_t)
                }
            })
            .collect(),
    )
}

/// The elements of the R vector `x` of doubles.
fn doubles(x: SEXP) -> Cow<'static, [f64]> {
    let len = xlen(x);
    let p = unsafe { DATAPTR_OR_NULL(x) };
    if !p.is_null() {
        return Cow::Borrowed(unsafe { crate::rview::slice(p.cast::<f64>(), len) });
    }
    Cow::Owned(
        (0..len)
            .map(|k| unsafe { REAL_ELT(x, k as R_xlen_t) })
            .collect(),
    )
}

/// The 0-based positions that the index `i` asks for among `n` parts
/// (`rtemis_r8::index::positions()`): positive or negative whole numbers, or a
/// logical vector of length `n`.
fn positions(i: SEXP, n: usize) -> Asked {
    use rtemis_r8::index::Positions;
    match sexptype(i) {
        SEXPTYPE::LGLSXP => {
            let v = ints(i);
            Ok(rtemis_r8::index::positions(
                Positions::Logical {
                    values: &v,
                    missing: i32::MIN,
                },
                n,
            )?)
        }
        SEXPTYPE::INTSXP if !inherits(i, "factor") => {
            let v = ints(i);
            Ok(rtemis_r8::index::positions(
                Positions::Integers {
                    values: &v,
                    missing: i32::MIN,
                },
                n,
            )?)
        }
        SEXPTYPE::REALSXP => {
            let v = doubles(i);
            Ok(rtemis_r8::index::positions(Positions::Doubles(&v), n)?)
        }
        _ => Err(NotAsked::Kind),
    }
}

/// The 0-based positions of the columns of `h` that `j` asks for, each once:
/// names, each found by the address of its string where every name is ASCII
/// ([`crate::rview::found_ascii()`]) and otherwise by its text
/// (`rtemis_r8::index::by_name()`), or positions as [`positions`] reads them.
/// Positions and ASCII names read the text of a column's name only for a
/// fault, and both paths of names decide the faults in the core
/// (`rtemis_r8::index::positions_found()`), so a refusal reads the same on
/// each.
fn column_positions(j: SEXP, h: &Held) -> Asked {
    use rtemis_r8::index::Positions;
    let width = h.meta.len();
    let name_of = |p: usize| h.name(p).into_owned();
    if sexptype(j) != SEXPTYPE::STRSXP {
        let at = match sexptype(j) {
            SEXPTYPE::LGLSXP => {
                let v = ints(j);
                rtemis_r8::index::positions_once(
                    Positions::Logical {
                        values: &v,
                        missing: i32::MIN,
                    },
                    width,
                    name_of,
                )
            }
            SEXPTYPE::INTSXP if !inherits(j, "factor") => {
                let v = ints(j);
                rtemis_r8::index::positions_once(
                    Positions::Integers {
                        values: &v,
                        missing: i32::MIN,
                    },
                    width,
                    name_of,
                )
            }
            SEXPTYPE::REALSXP => {
                let v = doubles(j);
                rtemis_r8::index::positions_once(Positions::Doubles(&v), width, name_of)
            }
            _ => return Err(NotAsked::Kind),
        };
        return Ok(at?);
    }
    if let Some(found) = crate::rview::found_ascii(h.names_of, j) {
        return Ok(rtemis_r8::index::positions_found(&found, width, |k| {
            string_elt(j, k).unwrap_or_default().into_owned()
        })?);
    }
    let asked: Vec<Option<Cow<'_, str>>> = (0..xlen(j)).map(|i| string_elt(j, i)).collect();
    let refs: Vec<Option<&str>> = asked.iter().map(|a| a.as_deref()).collect();
    Ok(rtemis_r8::index::by_name(&refs, &h.names)?)
}

/// The refusal of the index `j` of the columns of `h`, the argument `arg`,
/// which [`column_positions()`] refuses.
fn columns_refusal(e: NotAsked, arg: &str, h: &Held, j: SEXP) -> Robj {
    not_asked_refusal(e, arg, IndexPart::Column, &h.names, h.meta.len(), j)
}

/// The 0-based positions of the columns that `columns`, a character vector,
/// names among `names`, each once (`rtemis_r8::index::by_name()`); the
/// refusal of the argument `columns` otherwise.
pub(crate) fn named_columns<S: AsRef<str>>(
    columns: SEXP,
    names: &[S],
) -> std::result::Result<Vec<usize>, Robj> {
    let asked: Vec<Option<Cow<'_, str>>> =
        (0..xlen(columns)).map(|i| string_elt(columns, i)).collect();
    let refs: Vec<Option<&str>> = asked.iter().map(|a| a.as_deref()).collect();
    match rtemis_r8::index::by_name(&refs, names) {
        Ok(at) => Ok(at.into_iter().map(|k| k as usize).collect()),
        Err(f) => Err(not_asked_refusal(
            NotAsked::Fault(f),
            "columns",
            IndexPart::Column,
            names,
            names.len(),
            columns,
        )),
    }
}

/// What a table function refuses: an object of class `r8_refused` of the
/// record, from which R raises its condition, and its text.
pub(crate) fn refusal(d: &Diagnostic) -> Robj {
    let mut r: Robj = list!(
        message = d.render(&RSyntax),
        record = crate::diagnostic::record_r(d)
    )
    .into();
    let _ = r.set_class(["r8_refused"]);
    r
}

/// The refusal of the index `index` of the argument `argument` that asks for
/// nothing among `count` parts, named `names` where they are columns.
fn not_asked_refusal<S: AsRef<str>>(
    e: NotAsked,
    argument: &str,
    part: IndexPart,
    names: &[S],
    count: usize,
    index: SEXP,
) -> Robj {
    let s = RSyntax;
    let d = match e {
        NotAsked::Record(d) => *d,
        NotAsked::Kind => WrongKind {
            argument: argument.to_string(),
            takes: match part {
                IndexPart::Row | IndexPart::Item => Takes::RowIndex,
                IndexPart::Column => Takes::ColumnIndex,
            },
            received: received_of(index),
        }
        .record(&s),
        NotAsked::Fault(fault) => IndexRefusal {
            argument: argument.to_string(),
            part,
            count: count as u64,
            fault,
            index: received_of(index),
            names: names.iter().map(|n| n.as_ref().to_string()).collect(),
            one: false,
        }
        .record(&s),
    };
    refusal(&d)
}

/// The refusal of the index of rows `i`, of the argument `argument`, that asks
/// for nothing among `n` rows ([`not_asked_refusal`]). A logical index with
/// missing elements is the relation `condition_missing`, which names the index
/// as the user's call writes it, `written`, deparsed for the refusal alone.
fn rows_refusal(e: NotAsked, argument: &str, n: usize, i: SEXP, written: SEXP) -> Robj {
    if let NotAsked::Fault(IndexFault::ConditionMissing { rows }) = e {
        let relation = Relation::ConditionMissing {
            rows,
            condition: crate::fieldtype::deparse(written),
            received: received_of(i),
        };
        return refusal(&Diagnostic::refusal(&relation, &RSyntax));
    }
    let none: [&str; 0] = [];
    not_asked_refusal(e, argument, IndexPart::Row, &none, n, i)
}

/// The refusal of the object `x` that [`Held::of`] does not read as a table
/// value: of another kind of object, or of R8's own failure.
fn not_held_refusal(e: NotHeld, x: SEXP) -> Robj {
    not_held_refusal_of(e, "x", x)
}

/// [`not_held_refusal`] of the argument `argument`.
fn not_held_refusal_of(e: NotHeld, argument: &str, x: SEXP) -> Robj {
    let s = RSyntax;
    let d = match e {
        NotHeld::Kind => WrongKind {
            argument: argument.to_string(),
            takes: Takes::Table,
            received: received_of(x),
        }
        .record(&s),
        NotHeld::Other(m) => Internal {
            check: "the declaration of the table".to_string(),
        }
        .record(&m, &s),
    };
    refusal(&d)
}

/// The refusal of the argument `argument` that is not of the kind `key`
/// (`rtemis_r8::diagnostic::facts::Takes::from_key()`), which received `x`.
pub(crate) fn wrong_kind(argument: &str, key: &str, x: SEXP) -> Result<Robj> {
    let d = WrongKind {
        argument: argument.to_string(),
        takes: Takes::from_key(key)
            .ok_or_else(|| Error::Other(format!("no kind of argument `{key}`")))?,
        received: crate::diagnostic::received_of(x),
    }
    .record(&RSyntax);
    Ok(refusal(&d))
}

/// The record of R8's own failure while it checks `check`, with the text of
/// the cause.
fn internal(check: &str, cause: &str) -> Robj {
    refusal(
        &Internal {
            check: check.to_string(),
        }
        .record(cause, &RSyntax),
    )
}

/// The record of the stored form of the expression of `column` that does not
/// read.
fn altered_refusal(column: Option<&str>, why: &str, x: SEXP) -> Robj {
    refusal(
        &ObjectAltered {
            object: Altered::Calc(column.map(str::to_string)),
            why: why.to_string(),
            received: received_of(x),
        }
        .record(&RSyntax),
    )
}

/// The 0-based positions of the rows of the table value `x` where the rule
/// `rule`, a list of one `rule()`, is true. The missing values of the rule go to
/// the message of the call of `function`, by its qualified name, which chose the
/// rows for `chosen_for` (`crate::conversion::note_rows_missing()`).
fn choose(h: &Held, x: SEXP, rule: SEXP, function: &str, chosen_for: ChosenFor) -> Asked {
    let (condition, chosen) = chosen_by(h, x, rule, function, !crate::conversion::is_silent())?;
    let (rows, note) = chosen.into_parts(function, &condition, chosen_for, h.rows);
    if let Some(note) = note {
        crate::conversion::note_rows_missing(note);
    }
    Ok(rows)
}

/// The calculations `exprs` that R captured, over the columns of the table value `x`, held
/// as `h`, in the core's form with the meaning that R gives a `NaN` written out, as a plan
/// and a pivot hold them. A call that computes alone compiles the expressions as captured,
/// with [`NanMeaning::R`].
fn r_meanings(x: SEXP, h: &Held, exprs: &[Logic]) -> Vec<Logic> {
    let refs: Vec<&Logic> = exprs.iter().collect();
    let place = ExprPlace::Calculation;
    rtemis_r8::rules::calc::r_meanings(RView::Whole(x), h.def(), &refs, place, &*h.docs)
}

/// The condition of `rule`, a list of one `rule()`, and what it chooses of the
/// rows of the table value `x`, with the rows where a comparison meets a `NaN` if
/// `counts` is true, or why it chooses none, in the words of a call of
/// `function`. A condition that is missing in a row is refused as the user's call
/// writes it, `d1 > val(lo)`, which evaluates R code.
fn chosen_by(
    h: &Held,
    x: SEXP,
    rule: SEXP,
    function: &str,
    counts: bool,
) -> std::result::Result<(Logic, Chosen), NotAsked> {
    let s = RSyntax;
    let condition = condition_of(rule)?;
    let (view, nan) = (RView::Whole(x), NanMeaning::R);
    let found = choose_rows(view, h.def(), &condition, nan, &*h.docs, counts);
    let found = found.map(|chosen| (condition, chosen));
    found.map_err(|e| {
        NotAsked::Record(Box::new(match e {
            NotChosen::Rule(errors) => expression_problems(&[(None, errors)], &s),
            NotChosen::Row(e) => Diagnostic::refusal(
                &ExpressionNoValue {
                    name: None,
                    groups: false,
                    first: (e.row + 1).to_string(),
                    count: e.count as u64,
                    cause: e.cause,
                    no_rows: false,
                    guarded: None,
                },
                &s,
            ),
            NotChosen::Undecided(mut e) => {
                e.written = crate::caller::condition(function);
                Diagnostic::refusal(&*e, &s)
            }
            NotChosen::Table(t) => Internal::record_of(&Check::from(t), &s),
            NotChosen::Memory(m) => memory_refused(function, &m, Some(h.rows)),
        }))
    })
}

/// The condition of `rule`, a list of one `rule()`, or why it is none, such as a rule with
/// `when`.
fn condition_of(rule: SEXP) -> std::result::Result<Logic, NotAsked> {
    let s = RSyntax;
    let one = xlen(rule) == 1 && inherits(unsafe { VECTOR_ELT(rule, 0) }, "r8_rule");
    if !one {
        return Err(NotAsked::Kind);
    }
    let rules = crate::reader::rules(rule, "/rules").map_err(|e| {
        NotAsked::Record(Box::new(
            ObjectAltered {
                object: Altered::Rule,
                why: e.message_in(&s),
                received: received_of(unsafe { VECTOR_ELT(rule, 0) }),
            }
            .record(&s),
        ))
    })?;
    let [rule] = rules.as_slice() else {
        return Err(NotAsked::Kind);
    };
    if rule.when.is_some() {
        return Err(NotAsked::Record(Box::new(expression_problems(
            &[(None, vec![rtemis_r8::rules::when_refusal()])],
            &s,
        ))));
    }
    Ok(rule.invariant.clone())
}

/// The condition of the argument `argument` of a function of R8, a `rule()`, or the record of
/// its refusal.
pub(crate) fn condition(
    rule: &Robj,
    argument: &str,
) -> std::result::Result<Logic, Box<Diagnostic>> {
    let one = List::from_values([rule]);
    condition_of(unsafe { one.get() }).map_err(|why| match why {
        NotAsked::Record(d) => d,
        NotAsked::Kind | NotAsked::Fault(_) => Box::new(
            WrongKind {
                argument: argument.to_string(),
                takes: Takes::Rule,
                received: received_of(unsafe { rule.get() }),
            }
            .record(&RSyntax),
        ),
    })
}

/// The refusal `memory` of a call of `function` over a table of `rows` rows.
pub(crate) fn memory_refused(
    function: &str,
    memory: &MemoryRefusal,
    rows: Option<u64>,
) -> Diagnostic {
    let refused = CallMemory {
        function: Some(function),
        memory,
        rows,
    };
    Diagnostic::refusal(&refused, &RSyntax)
}

/// The elements between two ticks of a walk.
const WALK: usize = 1 << 14;

/// The cells that a second thread takes part in gathering from.
const CELLS_FOR_THREADS: usize = 1 << 20;

/// Copies `len` elements of `x`, an ALTREP vector of numbers (`t`), from
/// `start`, into `v` from `to`, through `*_GET_REGION()`, which may copy fewer
/// than it is asked for and is then called again from where it stopped; a call
/// that copies none leaves the rest to `*_ELT()`.
///
/// # Safety
///
/// On R's main thread; the ranges lie within `x` and within `v`, of type `t`.
unsafe fn copy_region(x: SEXP, v: SEXP, t: SEXPTYPE, start: R_xlen_t, len: usize, to: usize) {
    let mut done = 0usize;
    unsafe {
        while done < len {
            let (from, want, at) = (
                start + done as R_xlen_t,
                (len - done) as R_xlen_t,
                to + done,
            );
            let got = match t {
                SEXPTYPE::REALSXP => REAL_GET_REGION(x, from, want, REAL(v).add(at)),
                SEXPTYPE::INTSXP => INTEGER_GET_REGION(x, from, want, INTEGER(v).add(at)),
                _ => LOGICAL_GET_REGION(x, from, want, LOGICAL(v).add(at)),
            };
            if got <= 0 {
                for k in done..len {
                    let p = start + k as R_xlen_t;
                    match t {
                        SEXPTYPE::REALSXP => *REAL(v).add(to + k) = REAL_ELT(x, p),
                        SEXPTYPE::INTSXP => *INTEGER(v).add(to + k) = INTEGER_ELT(x, p),
                        _ => *LOGICAL(v).add(to + k) = LOGICAL_ELT(x, p),
                    }
                }
                return;
            }
            done += got as usize;
        }
    }
}

/// Runs `work` over `jobs`, numbers that no R API reads or writes, on the
/// call's threads, while R's thread runs `on_r`, the work that only R's thread
/// may do (writes of strings, through R's write barrier); R's thread takes a
/// share of `jobs` only where `r_busy` is false. One thread does all where the
/// call has one thread or `cells` are few. A share whose thread does not start,
/// as on webR, runs on R's thread after `on_r`. `std::thread::scope` joins every
/// thread before it returns, also when `on_r` unwinds on the user's interrupt.
fn beside_r<J: Sync>(
    jobs: &[J],
    cells: usize,
    r_busy: bool,
    work: impl Fn(&[J]) + Sync + Copy + Send,
    on_r: impl FnOnce(),
) {
    let threads = threads();
    if threads <= 1 || jobs.is_empty() || cells < CELLS_FOR_THREADS {
        work(jobs);
        on_r();
        return;
    }
    let workers = if r_busy {
        threads.min(jobs.len() + 1) - 1
    } else {
        threads.min(jobs.len()) - 1
    };
    let shares = workers + usize::from(!r_busy);
    let size = jobs.len().div_ceil(shares.max(1));
    let mut parts = jobs.chunks(size);
    std::thread::scope(|s| {
        let mut not_started = Vec::new();
        for part in parts.by_ref().take(workers) {
            if std::thread::Builder::new()
                .spawn_scoped(s, move || work(part))
                .is_err()
            {
                not_started.push(part);
            }
        }
        on_r();
        for part in parts.chain(not_started) {
            work(part);
        }
    });
}

/// The rows `i` and the columns `j` of the table value `x`, each an index or
/// `NULL` for all of them.
///
/// @param x An R8 table.
/// @param i,j The indices; `i` is a list of one `rule()` for the rows where it is
///   true.
/// @param threads Integer: The threads that the gathering of rows may use.
/// @param args Character: The names of the arguments of the user's call that
///   hold `i` and `j`, which a refusal names.
/// @param written Language object: `i` as the user's call writes it, which
///   the refusal of a logical index with missing elements names; `NULL`
///   without `i`.
/// @return The value, or an object of class `r8_refused` or `r8_problems`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_get(
    x: Robj,
    i: Robj,
    j: Robj,
    threads: i32,
    args: Robj,
    written: Robj,
) -> Result<Robj> {
    let names = strings(unsafe { args.get() });
    let arg = |k: usize| {
        names.get(k).cloned().flatten().map_or_else(
            || if k == 0 { "i" } else { "j" }.to_string(),
            Cow::into_owned,
        )
    };
    let (rows_arg, columns_arg) = (arg(0), arg(1));
    let (x, i, j, written) = unsafe { (x.get(), i.get(), j.get(), written.get()) };
    // R calls it for the user's index alone, `x[j]` and `x[i, j]`.
    let call = ExtractCall::Index;
    let args = (rows_arg.as_str(), columns_arg.as_str());
    table_get(x, i, j, args, written, call, threads)
}

/// [`r8_table_get`]: a filter by a rule, a row index, and a selection of
/// columns. It checks its arguments: the names in `j` are columns, the positions
/// in `i` are whole numbers within the rows, a rule compiles against the columns
/// and their types; and, where a column is unique, that the index asks for no row
/// twice. It checks no values: they are valid for the type and are gathered as they
/// are, and a table type's rules are rules over each row, which hold for any of its
/// rows. The result keeps the type where it holds every required column
/// (`satisfies()`), and is a raven otherwise. The caller keeps `x`, `i`, and `j` protected for the call.
fn table_get(
    x: SEXP,
    is: SEXP,
    js: SEXP,
    (rows_arg, columns_arg): (&str, &str),
    written: SEXP,
    call: ExtractCall,
    threads: i32,
) -> Result<Robj> {
    // Without rows asked, the walk reads no row, as in `by_names_status()`.
    crate::interrupt::interruptible_if(!is_null(is) && crate::interrupt::long(x), || {
        with_threads(threads, || {
            let h = match Held::from_value(x) {
                Ok(h) => h,
                Err(e) => return Ok(not_held_refusal(e, x)),
            };
            let cols: Vec<usize> = if is_null(js) {
                (0..h.meta.len()).collect()
            } else {
                match column_positions(js, &h) {
                    Ok(at) => at.into_iter().map(|p| p as usize).collect(),
                    Err(e) => return Ok(columns_refusal(e, columns_arg, &h, js)),
                }
            };
            let n = h.rows as usize;
            if is_null(is) {
                return extracted_value(&h, &cols, Rows::Every, call);
            }
            let by_rule = sexptype(is) == SEXPTYPE::VECSXP;
            let asked = if by_rule {
                choose(&h, x, is, call.function(), ChosenFor::Result)
            } else {
                positions(is, n)
            };
            let at = match asked {
                Ok(at) => at,
                Err(e) => return Ok(rows_refusal(e, rows_arg, n, is, written)),
            };
            // A rule's rows are each once; positions may repeat a row.
            let rows = if by_rule {
                Rows::Once(&at)
            } else {
                Rows::At(&at)
            };
            extracted_value(&h, &cols, rows, call)
        })
    })
}

/// The row of `select_names()`, the method of `r8select()` for names, among
/// R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`).
pub(crate) const SELECT: crate::exports::Own = crate::exports::Own {
    name: "R8::select_names",
    params: &["x", "columns", "verbosity"],
    body: select_body,
    dry_run: Some(select_dry_run),
    explain: None,
    generic: Some("R8::select"),
};

/// The row of `drop_names()`, the method of `r8drop()` for names, among R8's
/// functions whose bodies are in Rust (`crate::exports::r8_register_own()`).
pub(crate) const DROP: crate::exports::Own = crate::exports::Own {
    name: "R8::drop_names",
    params: &["x", "columns", "verbosity"],
    body: drop_body,
    dry_run: Some(drop_dry_run),
    explain: None,
    generic: Some("R8::drop"),
};

/// What a body of a call that keeps some columns of a table gives: the value,
/// or, for `r8dry_run()`, its description.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Give {
    /// The value.
    Value,
    /// The description of the value ([`kept_description()`]).
    DryRun,
}

/// Whether `v` is a refusal of a body.
fn is_refusal(v: &Robj) -> bool {
    let x = unsafe { v.get() };
    inherits(x, "r8_refused") || inherits(x, "r8_problems")
}

/// The refusal of a body of the function `own` that received `n` arguments
/// where its row's `params` name the count it takes: R8's own check
/// (`Check::BodyArguments`), named after the generic that the user calls.
fn body_arguments_refusal(own: &crate::exports::Own, n: usize) -> Robj {
    let check = Check::BodyArguments {
        function: own.generic.unwrap_or(own.name).to_string(),
        expected: own.params.len(),
        received: n,
    };
    refusal(&Internal::record_of(&check, &RSyntax))
}

/// The status of the body of `select_names()` or `drop_names()`, the method
/// `own` for names, which gives `give` of the checked arguments `argv`: `x`, a
/// value of a table, and `columns`, distinct strings. A refusal, such as a
/// name that is no column, is the slot's (`crate::exports::refuse()`); the
/// routine `native` raises the message of the rules that the result leaves
/// at the call's `verbosity`. The walk reads the names, the vectors, and the
/// metadata of `x`, and no row (`Rows::Every`), so it runs without the hook
/// of the user's interrupt and without the look at each column of
/// `crate::interrupt::long()`.
fn by_names_status(
    own: &crate::exports::Own,
    call: ExtractCall,
    give: Give,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(own, result, err, || {
        if n != own.params.len() {
            return Ok(Err(body_arguments_refusal(own, n)));
        }
        let (x, j) = unsafe { (*argv as SEXP, *argv.add(1) as SEXP) };
        let v = crate::interrupt::interruptible_if(false, || {
            let h = match Held::from_value(x) {
                Ok(h) => h,
                Err(e) => return Ok(not_held_refusal(e, x)),
            };
            match column_positions(j, &h) {
                Ok(at) => kept(&h, at.into_iter().map(|k| k as usize).collect(), call, give),
                Err(e) => Ok(columns_refusal(e, "columns", &h, j)),
            }
        })?;
        Ok(if is_refusal(&v) { Err(v) } else { Ok(v) })
    })
}

/// The value of the columns of the table `h` that the call `call` keeps of
/// the columns `asked`, each by its position from 0: those asked, for
/// `r8select()`, and the others in table order, for `r8drop()`
/// (`rtemis_r8::table::extract::kept_columns()`); or, as `give` states, its
/// description. The result keeps the type where it holds every required
/// column, and is a raven otherwise.
fn kept(h: &Held, asked: Vec<usize>, call: ExtractCall, give: Give) -> Result<Robj> {
    let columns = match call {
        ExtractCall::Drop => kept_columns(&asked, h.meta.len()),
        _ => asked,
    };
    match give {
        Give::Value => extracted_value(h, &columns, Rows::Every, call),
        Give::DryRun => kept_description(h, &columns, call),
    }
}

/// The body of `select_names()`.
///
/// # Safety
///
/// R8's routine `native` calls it with the three checked arguments.
unsafe extern "C" fn select_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    by_names_status(
        &SELECT,
        ExtractCall::Select,
        Give::Value,
        argv,
        n,
        result,
        err,
    )
}

/// The dry-run body of `select_names()`: what the call would change, for
/// `r8dry_run()`, as [`kept_description()`] gives it.
///
/// # Safety
///
/// R8's routine `companion` calls it with the three checked arguments.
unsafe extern "C" fn select_dry_run(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    by_names_status(
        &SELECT,
        ExtractCall::Select,
        Give::DryRun,
        argv,
        n,
        result,
        err,
    )
}

/// The body of `drop_names()`.
///
/// # Safety
///
/// R8's routine `native` calls it with the three checked arguments.
unsafe extern "C" fn drop_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    by_names_status(&DROP, ExtractCall::Drop, Give::Value, argv, n, result, err)
}

/// The dry-run body of `drop_names()`, as [`kept_description()`] gives it.
///
/// # Safety
///
/// R8's routine `companion` calls it with the three checked arguments.
unsafe extern "C" fn drop_dry_run(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    by_names_status(&DROP, ExtractCall::Drop, Give::DryRun, argv, n, result, err)
}

/// The description of the value of the columns `columns` of the table `h`,
/// each by its position from 0, that the call `call` keeps, for
/// `r8dry_run()`, which the core gives without the value
/// (`rtemis_r8::table::extract::dry_run()`): a list of `result`, the columns
/// of the value, with `name`, `from`, the column of `x` each comes from,
/// `type`, and `replaced`, `FALSE` for each, and `rows_after`, the rows of
/// `x`.
fn kept_description(h: &Held, columns: &[usize], call: ExtractCall) -> Result<Robj> {
    let e = extract(
        h.def(),
        &h.q,
        &*h.docs,
        &h.meta,
        &|t| h.position(t),
        &|k| h.name(k),
        columns,
        Rows::Every,
        call,
    )
    .map_err(|e| fail(e.to_string()))?;
    let d = rtemis_r8::table::extract::dry_run(
        &e,
        h.def(),
        &h.names,
        h.rows,
        RView::Whole(h.x),
        |k| RView::Whole(h.column(k)),
        &RSyntax,
    )
    .map_err(|f| fail(f.into_message()))?;
    // Each column keeps the name of the column of `x` that it comes from.
    let text = |f: fn(&KeptColumn) -> &str| -> Robj {
        d.columns.iter().map(f).collect::<Strings>().into()
    };
    let name = text(|c| &c.name);
    let changes = List::from_names_and_values(
        ["name", "from", "type", "replaced"],
        [
            name.clone(),
            name,
            text(|c| &c.ty),
            Robj::from(vec![false; d.columns.len()]),
        ],
    )?;
    Ok(list!(result = changes, rows_after = d.rows_after as f64).into())
}

/// The table value `x` with the columns of `changes` written, each a column that
/// it has ([`assigned()`], [`AssignCall::Write`]), `NULL` for one that the call
/// would remove, or what refuses it.
pub(crate) fn write_columns(x: SEXP, changes: &[(&str, SEXP)]) -> Result<Written> {
    match Held::of(x) {
        Ok(h) => written(&h, changes, AssignCall::Write),
        Err(m) => Ok(Err(vec![declaration_changed(&m)].into())),
    }
}

/// The table value `h` with the columns of `changes` written, each a column
/// that it has, as `call` states: a write of whole columns or of cells
/// ([`AssignCall::WriteCells`]), or what refuses it.
fn written(h: &Held, changes: &[(&str, SEXP)], call: AssignCall<'_>) -> Result<Written> {
    let given: Vec<GivenColumn<'_>> = changes
        .iter()
        .map(|&(name, v)| GivenColumn {
            name,
            inferred_type: crate::rview::vector_type(v),
            removes: is_null(v),
            ..Default::default()
        })
        .collect();
    let values: Vec<SEXP> = changes.iter().map(|&(_, v)| v).collect();
    assigned(h, &given, &values, &[], call)
}

/// The problem of a table value whose declaration does not read, as `m` states.
fn declaration_changed(m: &str) -> ValueError {
    let mut c = m.chars();
    let first: String = c.next().into_iter().flat_map(char::to_uppercase).collect();
    ValueError {
        code: "declaration_changed",
        message: format!("{first}{}", c.as_str()),
        ..Default::default()
    }
}

/// The type of the column of `h` at `i` as the value holds it: the type that
/// its metadata stores, or the default of its vector's kind.
fn held_type_at(h: &Held, i: usize) -> Option<FieldType> {
    let col = RView::Whole(h.column(i));
    rtemis_r8::access::column_type(&h.meta, i, &h.name(i), None, RView::Whole(h.x), col)
        .ok()
        .map(Cow::into_owned)
}

/// The table value `h` with the columns `values`, which `given` describes,
/// written as `call` states ([`rtemis_r8::table::assign::assign()`]), or what
/// refuses it. The other columns are shared. The part of the result that
/// the call changes is checked ([`checked_part()`]), and each given column is
/// put in its stored form. A result that keeps the identity of `h` shares its
/// metadata: a write of a wide table makes no metadata, names, or identity of
/// its own.
fn assigned(
    h: &Held,
    given: &[GivenColumn<'_>],
    values: &[SEXP],
    known_finite: &[SEXP],
    call: AssignCall<'_>,
) -> Result<Written> {
    let (q, def) = (&h.q, h.def());
    let current = crate::value::current(h.id)
        && (matches!(h.meta, Cow::Borrowed(_)) || crate::value::table_metadata(h.x).is_none());
    let index = h.declared_names();
    let a = match assign(
        def,
        index,
        q,
        &h.meta,
        &|k| h.position(k),
        &|i| h.name(i),
        &|i| held_type_at(h, i),
        given,
        current,
        !crate::conversion::is_silent(),
        call,
    ) {
        Ok(a) => a,
        Err(refused) => return Ok(Err(refused)),
    };
    let changes = match checked_part(h, &a.columns, &a.part, given, values, known_finite) {
        Ok(changes) => changes,
        Err(problems) => return Ok(Err(problems.into())),
    };
    crate::conversion::note_facts_dropped(a.dropped);
    let (width, m) = (h.meta.len(), a.columns.len());
    // Each given column is put in its stored form, held as it is made until
    // the list holds it.
    let mut made = NewColumns::with_capacity(given.len());
    let list = own(unsafe { Rf_allocVector(SEXPTYPE::VECSXP, m as R_xlen_t) });
    for (k, s) in a.columns.iter().enumerate() {
        let col = match *s {
            Source::X(i) => h.column(i),
            Source::Given(j) => {
                let name = given[j].name;
                let declared = index
                    .find(name, |c| def.columns[c].name.as_str())
                    .first()
                    .map(|c| &def.columns[c]);
                let stored = a.stored_types[j].as_ref().or(a.meta.stored_type(k));
                stored_column(values[j], name, declared, stored, false, &mut made)?
            }
        };
        unsafe { SET_VECTOR_ELT(list.get(), k as R_xlen_t, col) };
    }
    if a.keeps_identity {
        let v = own(crate::value::new(unsafe { list.get() }, h.id));
        return Ok(Ok((v, changes)));
    }
    // The strings of the held names, and new ones for the names after them.
    let rows = if width == 0 || m == 0 { h.rows } else { 0 };
    unsafe {
        let strings = Rf_protect(if m == width {
            h.names_of
        } else {
            let v = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, m as R_xlen_t));
            for (k, s) in a.columns.iter().enumerate() {
                let c = match *s {
                    Source::X(i) => STRING_ELT(h.names_of, i as R_xlen_t),
                    Source::Given(j) => crate::construct::mkchar(given[j].name),
                };
                SET_STRING_ELT(v, k as R_xlen_t, c);
            }
            Rf_unprotect(1);
            v
        });
        let value = value_of_list(q, list.get(), strings, a.meta.into_owned(), &*h.docs, rows);
        Rf_unprotect(1);
        value.map(|v| Ok((v, changes)))
    }
}

/// The check of the part `part` of a call's result, whose columns come from
/// `columns`, of the table value `h` and of the given columns `values`, which
/// `given` describes: the cells of each column of the part, as values that
/// enter the table, against its type, with the rules that read the given
/// columns and the table's length; the changes of storage that the check
/// makes, or the problems that refuse it, each rule's at its place among the
/// table's rules. A column of `known_finite`, which `calc()` computed and found
/// finite, is not scanned against a double type without bounds. Where the part
/// names its rows ([`CheckedPart::rows`]), the draft holds the part's columns at
/// those rows alone, and each problem is placed at its row of the table.
fn checked_part(
    h: &Held,
    columns: &[Source],
    part: &CheckedPart,
    given: &[GivenColumn<'_>],
    values: &[SEXP],
    known_finite: &[SEXP],
) -> std::result::Result<Vec<Change>, Vec<ValueError>> {
    let def = h.def();
    let (cols, names): (Vec<SEXP>, Vec<Cow<'_, str>>) = part
        .columns
        .iter()
        .map(|&k| match columns[k] {
            Source::X(i) => (h.column(i), h.name(i)),
            Source::Given(j) => (values[j], Cow::Borrowed(given[j].name)),
        })
        .unzip();
    let names: Vec<&str> = names.iter().map(|n| &**n).collect();
    // The draft's compact row names hold the table's row count, against which
    // each of its columns is checked. A table whose columns all change takes
    // the length of its new columns; a table of no columns gives its rows to
    // each column it takes. A draft of the written rows holds their count.
    let gathered = part
        .rows
        .as_ref()
        .map(|r| gather_rows(&cols, r, StringWrites::Api));
    let cols: Vec<SEXP> = match &gathered {
        Some(g) => (0..cols.len())
            .map(|i| unsafe { VECTOR_ELT(g.get(), i as R_xlen_t) })
            .collect(),
        None => cols,
    };
    let draft = named_list(&cols, &names);
    if part.rows.is_some()
        || columns.iter().any(|s| matches!(s, Source::X(_)))
        || (h.meta.is_empty() && h.rows > 0)
    {
        let rows = part.rows.as_ref().map_or(h.rows, |r| r.len() as u64);
        set_rows(unsafe { draft.get() }, rows);
    }
    let mut checked = crate::rview::with_known_finite(known_finite, || {
        with_cache(|cache| {
            check_table_access(
                RView::Draft(unsafe { draft.get() }, "", part.meta.as_ref()),
                &part.declared,
                def.open,
                &part.rules,
                &*h.docs,
                cache,
                crate::conversion::options(),
            )
        })
    });
    if checked.errors.is_empty() {
        return Ok(checked.changes);
    }
    part.place(&mut checked.errors);
    withhold_own_levels(&mut checked.errors, h, &|k| {
        given.iter().any(|g| g.name == k && g.stated_type.is_some())
    });
    Err(checked.errors)
}

/// Whether `ty` is `type_factor_open()`, with or without missing values.
fn is_open_factor(ty: &FieldType) -> bool {
    matches!(ty.present().factor_parts(), Some((None, _)))
}

/// Under `options(r8.show_values = FALSE)`, withholds in `errors` the levels
/// of each factor column that neither the type of `h` declares nor the call
/// states (`stated`). The levels of a column declared with `type_factor_open()`
/// are the value's own.
fn withhold_own_levels(errors: &mut [ValueError], h: &Held, stated: &dyn Fn(&str) -> bool) {
    if crate::rview::hides_values() {
        let declares = |k: &str| h.declared(None, k).is_some_and(|c| !is_open_factor(&c.ty));
        rtemis_r8::table::part::withhold_own_levels(errors, &|k| declares(k) || stated(k));
    }
}

/// What a call does to a column of the table that it gives.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Conversion {
    /// It replaces the cells, or adds the column.
    None,
    /// It converts the cells, and the column keeps its facts.
    Cells,
    /// It converts the cells, and distinct ones stay distinct, missing cells aside, so that
    /// a unique column stays unique as well.
    Distinct,
}

/// The given columns of `r8set()`: the vectors `columns`, named `keys`, each
/// of the type that `types` states, computed where `computed` gives the origin
/// of its numbers, of the unit that `units` gives, and a column of the table that the call converts
/// as `converts` states.
fn set_given<'a>(
    keys: &[&'a str],
    columns: &[SEXP],
    types: &[Option<FieldType>],
    computed: &[Option<Numbers>],
    units: &'a [Option<String>],
    sensitive: &[bool],
    converts: &[Conversion],
) -> Vec<GivenColumn<'a>> {
    keys.iter()
        .zip(columns)
        .enumerate()
        .map(|(j, (&name, &v))| GivenColumn {
            name,
            stated_type: types.get(j).cloned().flatten(),
            computed_type: computed
                .get(j)
                .copied()
                .flatten()
                .and_then(|_| crate::rview::column_kind(v))
                .and_then(rtemis_r8::metadata::ColumnKind::default_type),
            numbers: computed.get(j).copied().flatten().unwrap_or_default(),
            unit: units.get(j).and_then(|u| u.as_deref()),
            sensitive: sensitive.get(j).copied().unwrap_or(false),
            converts: converts.get(j).is_some_and(|&c| c != Conversion::None),
            keeps_distinct: converts.get(j) == Some(&Conversion::Distinct),
            inferred_type: crate::rview::vector_type(v),
            removes: false,
        })
        .collect()
}

/// The table value `h` with the columns `keys` set to `columns`, each new or
/// replaced, or the problems of it, for `r8set()`. A new or replaced column
/// takes the type that `types` gives it, or else the type of its vector, and a
/// column that the table's type does not declare is sensitive where `sensitive` marks
/// it and has the unit that `units` gives it as its one text, or the facts that `facts` gives it, where the call
/// states facts by its `statements`; a column that the call converts (`converts`) keeps its
/// facts. A column whose entry of `finite` is true is known
/// to hold only finite numbers and missing cells, as a computation reports for
/// a column that it computed, and is not scanned against a double type without
/// bounds. A column whose `calc(type = )` names its type is converted to it as
/// `r8to_raven(types = )` converts: the changes of storage that the type
/// determines have no message; the call's message states the other changes.
#[allow(clippy::too_many_arguments)]
fn set_columns(
    h: &Held,
    keys: &[&str],
    columns: &[SEXP],
    finite: &[bool],
    types: &[Option<FieldType>],
    computed: &[Option<Numbers>],
    units: &[Option<String>],
    sensitive: &[bool],
    facts: Option<&[ColumnFacts]>,
    statements: &[rtemis_r8::table::facts::Statement],
    converts: &[Conversion],
) -> Result<std::result::Result<Robj, NotAssigned>> {
    let given = set_given(keys, columns, types, computed, units, sensitive, converts);
    let known: Vec<SEXP> = columns
        .iter()
        .zip(finite)
        .filter(|&(_, &f)| f)
        .map(|(&v, _)| v)
        .collect();
    let call = AssignCall::Set { facts, statements };
    match assigned(h, &given, columns, &known, call)? {
        Ok((v, mut made)) => {
            made.retain(|c| {
                c.is_permitted()
                    || !matches!(
                        c.segments.first(),
                        Some(rtemis_r8::problem::Segment::Column(k))
                            if keys.iter().zip(types).any(|(n, t)| n == k && t.is_some())
                    )
            });
            crate::conversion::note(
                crate::conversion::given_values_of_type(&h.q.to_string(), ""),
                made,
            );
            Ok(Ok(v))
        }
        Err(refused) => Ok(Err(refused)),
    }
}

/// The checks of `r8set()` of the vectors `columns`, named `keys`, against the
/// table value `h`, for `r8dry_run()`: as [`set_columns()`] checks them, where
/// the columns `pending` are those that the call computes, whose names and types
/// are checked as the call checks them, and the rules that read one of them are left out
/// ([`rtemis_r8::table::assign::dry_run()`]). The changes of storage that the
/// call would make give no message.
fn check_set_columns(
    h: &Held,
    keys: &[&str],
    columns: &[SEXP],
    types: &[Option<FieldType>],
    pending: &[GivenColumn<'_>],
    statements: &[rtemis_r8::table::facts::Statement],
) -> Result<std::result::Result<(), Vec<ValueError>>> {
    let given = set_given(keys, columns, types, &[], &[], &[], &[]);
    let (sources, part) = match dry_run(
        h.def(),
        h.declared_names(),
        &h.q,
        &h.meta,
        &|k| h.position(k),
        &|i| held_type_at(h, i),
        &given,
        pending,
        statements,
    ) {
        Ok(d) => d,
        Err(problems) => return Ok(Err(problems)),
    };
    Ok(checked_part(h, &sources, &part, &given, columns, &[]).map(|_| ()))
}

/// The type of the column `k` of `h`, at `at`, that a call replaces: its declared
/// type, or its effective type, which the metadata stores or the default of its
/// vector's kind gives; `None` for a column that `h` lacks and does not declare.
fn held_column_type(h: &Held, at: Option<usize>, k: &str) -> Option<FieldType> {
    if let Some(c) = h.declared(at, k) {
        return Some(c.ty.clone());
    }
    held_type_at(h, at?)
}

/// The refusal of the first computed column of `columns`, each its name, the unit of
/// its expression, and whether it is sensitive, whose unit differs from the unit that
/// the type of the table `h` declares for it, or that is sensitive where the type
/// declares it without `sensitive`.
fn computed_refusal<'a>(
    h: &Held,
    columns: impl Iterator<Item = (&'a str, Option<&'a str>, bool)> + Clone,
) -> Option<Robj> {
    let (declared, taking) = (&h.def().columns, |_| Taking::Computed);
    let units = columns.clone().map(|(name, unit, _)| (name, unit));
    let marks = columns.map(|(name, _, sensitive)| (name, sensitive));
    units_refusal(units, declared, &h.q, taking)
        .or_else(|| sensitive_refusal(marks, declared, &h.q, taking))
        .map(|r| refusal(&Diagnostic::refusal(&r, &RSyntax)))
}

/// The table value `x` with the columns `from` named `to`, or the refusal of
/// it, an object of class `r8_refused` or `r8_problems`. The core decides the
/// rename and its refusals (`rtemis_r8::table::rename::rename()`), reading the
/// names of `x` by the pointers of their strings; the value holds the columns
/// of `x` in the order that the core gives, under the strings of the names
/// that it keeps and, for each new name, the string of `to` where it holds
/// UTF-8 text, or a new string; where every column is renamed in order, the
/// names are the vector `to` where it can be shared. A column that takes a
/// declared column's name is checked against that column, with the type's
/// rules that read it, and is put in its stored form; every other column keeps
/// its values and its type and is not read.
fn renamed(x: SEXP, from: SEXP, to: SEXP) -> Result<Robj> {
    crate::interrupt::interruptible(x, || rename(x, from, to))
}

/// The refusal `r` of a rename: the problems of the values, an object of class
/// `r8_problems`, or the record of any other refusal.
fn rename_refusal(r: RenameRefusal) -> Result<Robj> {
    match (r.record(&RSyntax), r) {
        (Some(d), _) => Ok(refusal(&d)),
        (None, RenameRefusal::Values(errors)) => problems(&errors),
        (None, _) => unreachable!(),
    }
}

/// [`renamed`].
fn rename(x: SEXP, from: SEXP, to: SEXP) -> Result<Robj> {
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(not_held_refusal(e, x)),
    };
    let at = match column_positions(from, &h) {
        Ok(at) => at,
        Err(NotAsked::Fault(fault)) => {
            let r = RenameRefusal::From(Box::new(IndexRefusal {
                argument: "from".to_string(),
                part: IndexPart::Column,
                count: h.names.len() as u64,
                fault,
                index: received_of(from),
                names: h.names.iter().map(|n| n.to_string()).collect(),
                one: false,
            }));
            return rename_refusal(r);
        }
        Err(e) => return Ok(columns_refusal(e, "from", &h, from)),
    };
    let given = strings(to);
    let given: Vec<Option<&str>> = given.iter().map(|g| g.as_deref()).collect();
    let mut taken = Taken::default();
    let r = match rtemis_r8::table::rename::rename(
        h.def(),
        &h.q,
        &h.meta,
        &|t| h.position(t),
        &|k| h.name(k),
        &at,
        &given,
        values_check(&h, &mut taken),
    ) {
        Ok(r) => r,
        Err(r) => return rename_refusal(r),
    };
    let n = h.meta.len();
    // The string of the new name of the column at `at[i]`, `to[i]`: the
    // caller's own where it holds the UTF-8 text that R8 would write, and a
    // new one otherwise. `to` is a character vector wherever a column is
    // renamed, as the declaration of `r8rename()` and the core's count of the
    // names hold.
    let new_name = |i: usize| match unsafe { STRING_ELT(to, i as R_xlen_t) } {
        c if crate::utf8::is_utf8_text(c) => c,
        _ => crate::construct::mkchar(given[i].unwrap_or_default()),
    };
    // Where every column is renamed in order and `to` is a character vector
    // without attributes, stored by R, whose every string holds UTF-8 text, the
    // result's names are `to` itself: `r8_table_identity()` in `value.c` marks
    // it not mutable, so a write into `to` or into the result's names copies it.
    let whole = r.columns.is_none()
        && at.len() == n
        && at.iter().enumerate().all(|(i, &k)| k as usize == i)
        && unsafe { extendr_ffi::ALTREP(to) } == 0
        && crate::rview::attrib_count(to) == 0
        && (0..n).all(|i| crate::utf8::is_utf8_text(unsafe { STRING_ELT(to, i as R_xlen_t) }));
    renamed_value(&h, &at, r, taken, whole.then_some(to), new_name)
}

/// What the check of a rename finds of the columns that take a declared name.
#[derive(Default)]
struct Taken {
    /// Each column of `x` that the check reads, by its position, with the
    /// declaration of the name that it has in the result.
    columns: Vec<(usize, ColumnDef)>,
    /// The changes of storage that the declarations make.
    changes: Vec<Change>,
}

/// The check of the values of the columns of `h` that a rename gives a
/// declared name, as `rtemis_r8::table::rename::rename()` takes it: the
/// problems of a table of those columns alone against the type. `taken` holds
/// the columns and the changes of their storage, which [`renamed_value()`]
/// makes.
fn values_check<'c>(
    h: &'c Held,
    taken: &'c mut Taken,
) -> impl FnOnce(&CheckedPart, &[&str]) -> Vec<ValueError> + 'c {
    |part: &CheckedPart, names: &[&str]| {
        let columns: Vec<SEXP> = part.columns.iter().map(|&k| h.column(k)).collect();
        let draft = named_list(&columns, names);
        set_rows(unsafe { draft.get() }, h.rows);
        let checked = with_cache(|cache| {
            check_table_access(
                RView::Draft(unsafe { draft.get() }, "", None),
                &part.declared,
                h.def().open,
                &part.rules,
                &*h.docs,
                cache,
                crate::conversion::options(),
            )
        });
        let declared = |n: &str| part.declared.iter().find(|c| c.name.as_str() == n).cloned();
        let of = part.columns.iter().zip(names);
        taken.columns = of.filter_map(|(&k, n)| Some((k, declared(n)?))).collect();
        taken.changes = checked.changes;
        checked.errors
    }
}

/// The value of the rename `r` of the columns of `h` at the positions `at`:
/// the columns in the order of `r`, under the strings of the names of `h` and,
/// at each renamed column `at[i]`, the string `new_name(i)`; or under the
/// names `whole`, which hold every new name in order. Each column of `taken`
/// is put in the stored form of its declaration, and the changes of storage
/// are noted for the call's message, as a write notes them, and so is what those
/// declarations replace.
fn renamed_value(
    h: &Held,
    at: &[u32],
    r: rtemis_r8::table::rename::Renamed,
    taken: Taken,
    whole: Option<SEXP>,
    new_name: impl Fn(usize) -> SEXP,
) -> Result<Robj> {
    let n = h.meta.len();
    // The columns of `x` in the order of the result, under the strings of
    // their names, and the new names at the places of the renamed columns.
    // Where no column moves, the result shares the list of the columns of
    // `x`, which `r8_value_new()` marks not mutable, by the mechanism of a
    // copy of a value (`value_Duplicate()` in `value.c`): a write into either
    // table copies the list first (`value_Set_elt()`), so the other keeps it.
    let moved = r.columns.as_ref();
    let mut made = NewColumns::with_capacity(taken.columns.len());
    let mut stored = HashMap::with_capacity(taken.columns.len());
    for (k, c) in &taken.columns {
        let (from, name) = (h.column(*k), c.name.as_str());
        let to = stored_column(from, name, Some(c), None, false, &mut made)?;
        if to != from {
            stored.insert(*k, to);
        }
    }
    let shared = moved.is_none() && h.columns != h.x && stored.is_empty();
    let mut place = vec![0; moved.map_or(0, |_| n)];
    unsafe {
        let names = Rf_protect(match (moved, whole) {
            (None, Some(to)) => to,
            (None, None) => crate::value::Rf_shallow_duplicate(h.names_of),
            (Some(_), _) => Rf_allocVector(SEXPTYPE::STRSXP, n as R_xlen_t),
        });
        let columns = Rf_protect(match shared {
            true => h.columns,
            false => Rf_allocVector(SEXPTYPE::VECSXP, n as R_xlen_t),
        });
        for j in (0..n).filter(|_| !shared) {
            let k = moved.map_or(j, |order| order[j]);
            if moved.is_some() {
                SET_STRING_ELT(names, j as R_xlen_t, STRING_ELT(h.names_of, k as R_xlen_t));
                place[k] = j;
            }
            let column = stored.get(&k).copied().unwrap_or_else(|| h.column(k));
            SET_VECTOR_ELT(columns, j as R_xlen_t, column);
        }
        let place_of = |k: usize| moved.map_or(k, |_| place[k]) as R_xlen_t;
        for (i, &k) in at.iter().enumerate().filter(|_| whole.is_none()) {
            SET_STRING_ELT(names, place_of(k as usize), new_name(i));
        }
        let out = value_of_list(&h.q, columns, names, r.meta, &*h.docs, h.rows);
        Rf_unprotect(2);
        let of = crate::conversion::given_values_of_type(&h.q.to_string(), "");
        crate::conversion::note(of, taken.changes);
        crate::conversion::note_replaced(r.replaced);
        out
    }
}

/// The metadata `meta` of a raven made from the columns of `h`, with the rules
/// of the type of `h` and of `h` whose columns `h` has
/// (`rtemis_r8::metadata::raven_rules()`), and, where `note` names the function
/// of the user's call, the rules that the raven leaves, for the call's message.
fn raven_meta(
    meta: TableMetadata,
    h: &Held,
    note: Option<&str>,
) -> (TableMetadata, Option<RulesDropped>) {
    let r = rtemis_r8::metadata::raven_rules(meta, &h.meta, h.def(), |n| {
        h.names.iter().any(|m| **m == *n)
    });
    let left = note
        .filter(|_| !r.dropped.is_empty())
        .map(|f| RulesDropped::of(f, &r.rules, r.dropped, Lacking::Table));
    (r.meta, left)
}

/// The columns of the table `h` as the rows of `R8::Columns`, each made as it
/// is read (`rtemis_r8::table::columns::columns()`).
fn column_rows(h: &Held) -> impl Iterator<Item = Result<ColumnRow<'_>>> {
    let names = h.names.iter().map(|s| &**s);
    let cells = |i| RView::Whole(h.column(i));
    columns(h.def(), names, &h.meta, RView::Whole(h.x), cells).map(|r| r.map_err(columns_failure))
}

/// The type of each column of the table `h`, after its name and its
/// declaration where its type declares it, each read as it is needed
/// (`rtemis_r8::table::columns::column_types()`).
fn held_column_types(h: &Held) -> impl Iterator<Item = ColumnTypeRead<'_>> {
    let names = h.names.iter().map(|s| &**s);
    let cells = |i| RView::Whole(h.column(i));
    rtemis_r8::table::columns::column_types(h.def(), names, &h.meta, RView::Whole(h.x), cells)
}

/// A column's type as `held_column_types()` reads it.
type ColumnTypeRead<'h> = std::result::Result<
    (&'h str, Option<&'h ColumnDef>, Cow<'h, FieldType>),
    rtemis_r8::access::Form,
>;

/// R8's failure `internal` of the reading of the columns of a table, which
/// does not read for the reason `why`.
fn columns_failure(why: impl Into<TableNotRead>) -> Error {
    fail(Internal::text_of(&Check::from(why.into()), &RSyntax))
}

/// The columns of the table `h` as the vectors of the columns of
/// `R8::Columns`, in the order of `COLUMN_NAMES`.
fn about_columns(h: &Held) -> Result<Vec<Robj>> {
    let rows: Vec<ColumnRow> = column_rows(h).collect::<Result<_>>()?;
    let base = Strings::from_values(ColumnKind::BASE_TYPES);
    let base_at = |t: &str| ColumnKind::BASE_TYPES.iter().position(|b| *b == t);
    let text = |at: &dyn Fn(usize) -> SEXP| -> Robj {
        let v = Strings::new(rows.len());
        for i in 0..rows.len() {
            unsafe { SET_STRING_ELT(v.get(), i as R_xlen_t, at(i)) };
        }
        v.into()
    };
    let na = unsafe { R_NaString };
    let types = rows
        .iter()
        .map(|r| Ok::<_, TableNotRead>(Cow::Borrowed(&*r.ty)));
    let mut out = vec![
        unsafe { Robj::from_sexp(Rf_duplicate(h.names_of)) },
        text(&|i| {
            base_at(rows[i].base_type).map_or(na, |k| unsafe { STRING_ELT(base.get(), k as _) })
        }),
        notations(rows.len(), types)?,
    ];
    out.extend((0..4).map(|k| text(&|i| rows[i].facts()[k].map_or(na, mkchar))));
    let flags = |f: &dyn Fn(&ColumnRow) -> bool| rows.iter().map(f).collect::<Vec<bool>>();
    out.push(flags(&|r| r.is_sensitive()).into());
    out.push(flags(&|r| r.unique).into());
    out.push(flags(&|r| r.declared.is_some()).into());
    Ok(out)
}

/// The `n` types `types` in the core's notation
/// (`rtemis_r8::ir::notation::notation()`), as a character vector. A type equal
/// to the type before it takes that type's string, so a run of columns of one
/// type writes its notation once.
fn notations<'t, E: Into<TableNotRead>>(
    n: usize,
    types: impl Iterator<Item = std::result::Result<Cow<'t, FieldType>, E>>,
) -> Result<Robj> {
    let out = Strings::new(n);
    let mut last: Option<Cow<FieldType>> = None;
    for (i, t) in types.enumerate() {
        let t = t.map_err(columns_failure)?;
        let s = match last.as_ref().filter(|p| **p == t) {
            Some(_) => unsafe { STRING_ELT(out.get(), i as R_xlen_t - 1) },
            None => crate::construct::mkchar(&notation(&t, &RSyntax)),
        };
        unsafe { SET_STRING_ELT(out.get(), i as R_xlen_t, s) };
        last = Some(t);
    }
    Ok(out.into())
}

/// The type of each column of the table `h`, as `r8columns()` gives it, in the
/// core's notation ([`notations`]).
fn type_notations(h: &Held) -> Result<Robj> {
    notations(
        h.names.len(),
        held_column_types(h).map(|t| t.map(|(_, _, ty)| ty)),
    )
}

/// The facts of the columns of the table value `x`, for `.tabular_facts()`:
/// for each column that has facts, by name, the list of its facts by name, in
/// the order unit, description, `of`, and `source_name`, each one string, and
/// `sensitive`, `TRUE` (`rtemis_r8::table::columns::column_facts()`).
///
/// @param x An R8 table.
/// @return Named list.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_facts(x: Robj) -> Result<List> {
    let h = Held::of(unsafe { x.get() }).map_err(fail)?;
    let names = h.names.iter().map(|s| &**s);
    let all = rtemis_r8::table::columns::column_facts(h.def(), names, &h.meta);
    let facts = all.map(|(i, f)| {
        let object = |k, text: &str| match k {
            Fact::Sensitive => Robj::from(true),
            _ => Robj::from(text),
        };
        let f: Vec<_> = f.iter().map(|&(k, v)| (k.name(), object(k, v))).collect();
        (&*h.names[i], List::from_pairs(f).into())
    });
    Ok(List::from_pairs(facts.collect::<Vec<_>>()))
}

/// The failure of R8's check of its own type `q`, which the registry lacks.
fn own_type_failure(q: &QualifiedName) -> Error {
    let check = Check::OwnType {
        type_name: q.to_string(),
    };
    fail(Internal::text_of(&check, &RSyntax))
}

/// `r8columns()`: the columns of the table value `x` as a value of
/// `R8::Columns`, one row for each column. The vectors are made here, of the
/// declared types of `R8::Columns`, and are not checked again.
///
/// @param x An R8 table.
/// @return A value of `R8::Columns`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_columns_value(x: Robj) -> Result<Robj> {
    let h = Held::of(unsafe { x.get() }).map_err(fail)?;
    let columns = about_columns(&h)?;
    let q = QualifiedName::parse("R8::Columns").expect("a name");
    if !matches!(h.docs.find(&q), Some(TypeDef::Table(_))) {
        return Err(own_type_failure(&q));
    }
    let cols: Vec<SEXP> = columns.iter().map(|c| unsafe { c.get() }).collect();
    unsafe {
        let names = Rf_protect(crate::value::strings(&COLUMN_NAMES));
        let meta = TableMetadata::empty(COLUMN_NAMES.len());
        let out = value_of(&q, &cols, names, meta, &*h.docs, h.names.len() as u64);
        Rf_unprotect(1);
        out
    }
}

/// `r8rules()`: the rules that the rows of the table value `x` satisfy, in
/// the order of the core's `TableMetadata::rules_with_type()`, each a `rule()`
/// value named by its ID, `""` for a rule without one; the list is unnamed
/// where no rule has an ID, and empty where `x` has no rules.
///
/// @param x An R8 table.
/// @return List.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_rules(x: Robj) -> Result<Robj> {
    let xs = unsafe { x.get() };
    let h = match Held::from_value(xs) {
        Ok(h) => h,
        Err(e) => return Ok(not_held_refusal(e, xs)),
    };
    crate::declare::rules_r(&h.meta.rules_with_type(h.def()))
}

/// The table value `x` as a raven of its columns, in their order: each
/// declared column with its declared type as a stored type, its constraints
/// included, the unit and the description of its declaration, and its marks
/// `sensitive` and `unique`; each extra column with its type, its facts, and its
/// marks; and the rules of the type of `x`,
/// without their marks of inheritance, then its own rules, as the raven's own
/// rules, less each that reads an optional column that `x` lacks, which the
/// call's message names (`rules_dropped`). What a named type alone holds goes:
/// its name, its version, its closed set of columns, and the methods and impls declared for it. `NULL` where `x` is no value of a
/// current declaration, which `r8to_raven()` then refuses. No column is read:
/// the columns of a valid value satisfy the types and the rules that the raven
/// keeps. The raven of a raven is `x` itself.
///
/// `types` gives columns other types, and `rules` gives rules to the raven of a
/// table without rules; the columns and the rules that they change are then
/// checked (`retyped_raven()`).
///
/// @param x An R8 table.
/// @param types List or `NULL`: Column types of columns of `x`, by name, each a
///   column type (`r8_is_column_type()`).
/// @param rules List or `NULL`: The raven's rules, `rule()` values, for a table
///   without rules.
/// @return A value of `R8::Raven`, the problems of one, the refusal of a name of
///   `types` that is no column, an object of class `r8_refused`, or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_to_raven(x: Robj, types: Robj, rules: Robj) -> Result<Robj> {
    let Ok(h) = Held::of(unsafe { x.get() }) else {
        return Ok(().into());
    };
    let q = raven();
    if h.q == q && types.is_null() && rules.is_null() {
        return Ok(x);
    }
    let Some(TypeDef::Table(def)) = h.docs.find(&q) else {
        return Err(own_type_failure(&q));
    };
    let names: Vec<&str> = h.names.iter().map(|s| &**s).collect();
    if !types.is_null()
        && let Some(refused) = types_refusal(unsafe { types.get() }, &names)
    {
        return Ok(refused);
    }
    let part = parts_of(&h, h.def(), def);
    let meta = h
        .meta
        .compose(names.iter().enumerate().map(|(i, n)| part(i, n)).collect());
    let (meta, left) = if h.q == q {
        (meta, None)
    } else {
        raven_meta(meta, &h, Some("R8::to_raven"))
    };
    // The raven has the rows of `x`, and `retyped_raven()` checks the cells that change.
    let unique = unique_columns(h.def(), &h.meta, |_, name| h.position(name));
    let meta = meta.keep_unique_of(&unique, Some, Distinct::RowsOnce);
    let out = if types.is_null() && rules.is_null() {
        let cols: Vec<SEXP> = (0..names.len()).map(|i| h.column(i)).collect();
        unsafe { value_of(&q, &cols, h.names_of, meta, &*h.docs, h.rows)? }
    } else {
        let stated = unsafe { types.get() };
        let rules = if rules.is_null() {
            None
        } else {
            Some(
                crate::reader::rules(unsafe { rules.get() }, "/rules")
                    .map_err(|p| fail(p.message_in(&RSyntax)))?,
            )
        };
        let made = crate::interrupt::interruptible(unsafe { x.get() }, || {
            retyped_raven(&h, def, &names, meta, stated, rules)
        })?;
        match made {
            Ok(v) => v,
            Err(refused) => return Ok(refused),
        }
    };
    if let Some(left) = left {
        crate::conversion::note_rules(left);
    }
    Ok(out)
}

/// The raven `x`, whose rows satisfy the table type that states `rules`, with
/// those rules as its own, except each that reads an optional column that `x`
/// lacks, which the message of the call `caller` names (`rules_dropped`). No
/// row is read.
///
/// @param x A raven without rules.
/// @param rules List: `rule()` values, as `r8rules()` gives those of a table
///   type.
/// @param caller Character: The qualified name of the call.
/// @return A value of `R8::Raven`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_raven_with_rules(x: Robj, rules: Robj, caller: &str) -> Result<Robj> {
    let h = Held::of(unsafe { x.get() }).map_err(fail)?;
    let rules = crate::reader::rules(unsafe { rules.get() }, "/rules")
        .map_err(|p| fail(p.message_in(&RSyntax)))?;
    let (meta, dropped) = TableMetadata::clone(&h.meta)
        .with_rules(rules.clone())
        .split_rules(|n| h.names.iter().any(|m| **m == *n));
    let cols: Vec<SEXP> = (0..h.names.len()).map(|i| h.column(i)).collect();
    let out = unsafe { value_of(&h.q, &cols, h.names_of, meta, &*h.docs, h.rows)? };
    if !dropped.is_empty() {
        crate::conversion::note_rules(RulesDropped::of(caller, &rules, dropped, Lacking::Table));
    }
    Ok(out)
}

/// The raven `def` of the columns of `h`, named `names`, whose metadata as a
/// raven is `meta`, with the types `stated` of the columns that it names and,
/// where given, the rules `rules`; or the problems of one. Only what the call
/// changes is checked: the cells of the columns of `stated`, the rules that read
/// one, and the rules of `rules`. Every other column is in its stored form and
/// satisfies its type. A column marked `unique` keeps its mark, and one of
/// `stated` is checked for a value that its cells repeat in their new type.
fn retyped_raven(
    h: &Held,
    def: &TableDef,
    names: &[&str],
    meta: TableMetadata,
    stated: SEXP,
    rules: Option<Vec<RuleDef>>,
) -> Result<std::result::Result<Robj, Robj>> {
    let q = raven();
    let mut types = given_types(stated)?;
    let all: Vec<SEXP> = (0..names.len()).map(|i| h.column(i)).collect();
    let columns = named_list(&all, names);
    let typed = missing_columns(unsafe { columns.get() }, &types);
    let columns = typed.unwrap_or(columns);
    set_rows(unsafe { columns.get() }, h.rows);
    let cols: Vec<SEXP> = (0..names.len())
        .map(|i| unsafe { VECTOR_ELT(columns.get(), i as R_xlen_t) })
        .collect();
    let taken: Vec<bool> = names.iter().map(|n| types.contains_key(*n)).collect();
    let every_rule = rules.is_some();
    let rules = rules.unwrap_or_else(|| meta.rules().to_vec());
    let made = crate::rview::build_metadata(
        &def.columns,
        names.iter().enumerate().map(|(i, n)| {
            let ty = types.remove(*n).or_else(|| meta.stored_type(i).cloned());
            let facts = meta.facts(i).cloned().unwrap_or_default();
            (*n, Some(cols[i]), facts, ty)
        }),
    )
    .with_rules(rules);
    let meta = made.keep_unique(&meta, Some, Distinct::Checked);
    // The draft of the columns and the rules to check.
    let scope = rtemis_r8::table::part::scope(names, &taken, meta.rules(), every_rule);
    let kept: Vec<RuleDef> = (scope.rules.iter())
        .map(|&k| meta.rules()[k].clone())
        .collect();
    let pick = scope.columns;
    let draft = named_list(
        &pick.iter().map(|&i| cols[i]).collect::<Vec<_>>(),
        &pick.iter().map(|&i| names[i]).collect::<Vec<_>>(),
    );
    set_rows(unsafe { draft.get() }, h.rows);
    let draft_meta = meta.gather(&pick).with_rules(kept.clone()).keep_unique(
        &meta,
        |k| Some(pick[k]),
        Distinct::Checked,
    );
    // The columns of `h` are stored forms, so only the constraints of the
    // types given are checked.
    let options = rtemis_r8::validate::Options {
        types_given: true,
        rules_given: every_rule,
        held: true,
        ..crate::conversion::options()
    };
    let mut found = with_cache(|cache| {
        check_access(
            RView::Draft(unsafe { draft.get() }, "", Some(&draft_meta)),
            &q,
            &*h.docs,
            cache,
            options,
        )
    });
    if !found.errors.is_empty() {
        number_rules(&mut found.errors, &def.rules, meta.rules(), &|r| {
            kept.contains(r)
        });
        let marked = |name: &str| h.position(name).is_some_and(|i| h.meta.is_unique(i));
        rtemis_r8::table::facts::suggest_unmarking(&mut found.errors, marked);
        return typed_problems(&found.errors, stated).map(Err);
    }
    let out = assemble_columns(
        &cols,
        names,
        &|i| taken[i],
        &|_| None,
        &q,
        def,
        meta,
        false,
        &*h.docs,
        h.rows,
        Some(FromHeld {
            id: None,
            names: h.names_of,
        }),
    )?;
    crate::conversion::note(
        crate::conversion::given_values_of_type(&q.to_string(), ""),
        found.changes,
    );
    Ok(Ok(out))
}

/// Each column of the table value `x` as a vector of its own: a copy of the
/// table's vector, with its attributes, which no other object shares and which
/// R holds in memory, so that base R's loops over elements read it directly.
/// A character vector's strings are written in the form of the setting
/// `string_writes` (`crate::strings`).
///
/// @param x An R8 table.
/// @return List: The copies, in the order of the columns, or an object of class
///   `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_copy(x: Robj) -> Result<Robj> {
    let h = match Held::from_value(unsafe { x.get() }) {
        Ok(h) => h,
        Err(e) => return Ok(not_held_refusal(e, unsafe { x.get() })),
    };
    let n = h.names.len();
    let writes = match crate::strings::writes_for((0..n).map(|i| h.column(i)))? {
        Ok(w) => w,
        Err(refused) => return Ok(refused),
    };
    let mut out = NewColumns::with_capacity(n);
    for i in 0..n {
        let x = h.column(i);
        let held = sexptype(x) == SEXPTYPE::STRSXP
            && unsafe { extendr_ffi::ALTREP(x) } == 0
            && xlen(x) > 0;
        if writes == StringWrites::Direct && held {
            out.hold(copy_strings(x));
        } else {
            out.hold(duplicate(x));
        }
    }
    Ok(out.into_list())
}

/// A copy of `x`, a character vector that R holds in memory, unprotected: a new
/// vector whose array takes the strings of `x` by direct stores
/// (`crate::strings::stores()`), with a copy of its attributes.
fn copy_strings(x: SEXP) -> SEXP {
    crate::strings::count(StringWrites::Direct);
    unsafe {
        let from = crate::strings::held(x).unwrap_or_default();
        let v = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, from.len() as R_xlen_t));
        // SAFETY: `v` is a new vector of this call, and every string stored an
        // element of `x`, an input column.
        let to = crate::strings::stores(v);
        for (part, from) in to.chunks_mut(WALK).zip(from.chunks(WALK)) {
            tick_block();
            part.copy_from_slice(from);
        }
        DUPLICATE_ATTRIB(v, x);
        Rf_unprotect(1);
        v
    }
}

/// A copy of the vector `x` in memory, unprotected: `Rf_duplicate()` of a vector
/// that R holds in memory, and, of an ALTREP vector, a new vector of its
/// elements, read by regions, with a copy of its attributes.
pub(crate) fn duplicate(x: SEXP) -> SEXP {
    unsafe {
        // A call counts the columns of texts where it writes a string.
        if sexptype(x) == SEXPTYPE::STRSXP && xlen(x) > 0 {
            crate::strings::count(StringWrites::Api);
        }
        if extendr_ffi::ALTREP(x) == 0 {
            return Rf_duplicate(x);
        }
        let t = sexptype(x);
        let n = xlen(x) as R_xlen_t;
        let v = Rf_protect(Rf_allocVector(t, n));
        match t {
            SEXPTYPE::REALSXP => {
                REAL_GET_REGION(x, 0, n, REAL(v));
            }
            SEXPTYPE::INTSXP => {
                INTEGER_GET_REGION(x, 0, n, INTEGER(v));
            }
            SEXPTYPE::LGLSXP => {
                LOGICAL_GET_REGION(x, 0, n, LOGICAL(v));
            }
            SEXPTYPE::STRSXP => {
                for i in 0..n {
                    SET_STRING_ELT(v, i, STRING_ELT(x, i));
                }
            }
            _ => {
                Rf_unprotect(1);
                return Rf_duplicate(x);
            }
        }
        DUPLICATE_ATTRIB(v, x);
        Rf_unprotect(1);
        v
    }
}

/// The type object of the columns of the table value `x`, as `r8schema()` gives
/// it (`rtemis_r8::table::columns::schema()`): `type_table()` of each column with
/// its exact type, unit, description, and mark `sensitive`, closed, with the rules
/// of the value's type. An extra column has the type that its vector holds as a column of a
/// raven.
///
/// @param x An R8 table.
/// @return An `r8_field_type`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_schema(x: Robj) -> Result<Robj> {
    let h = Held::of(unsafe { x.get() }).map_err(fail)?;
    let names = h.names.iter().map(|s| &**s);
    let cells = |i| RView::Whole(h.column(i));
    let t = rtemis_r8::table::columns::schema(h.def(), names, &h.meta, RView::Whole(h.x), cells)
        .map_err(columns_failure)?;
    let mut out = crate::irser::to_r(&t).map_err(|e| fail(e.to_string()))?;
    out.set_class(["r8_field_type"])?;
    Ok(out)
}

/// The positions, from 1, of the sensitive columns of the table value `x`, as its type
/// or, for a column that the type does not declare, its metadata marks them.
///
/// @param x An R8 table.
/// @return Integer.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_sensitive(x: Robj) -> Result<Vec<i32>> {
    let h = Held::of(unsafe { x.get() }).map_err(fail)?;
    Ok(sensitive_at(&h).map(|i| i as i32 + 1).collect())
}

/// The positions, from 0, of the sensitive columns of the table value `h`.
fn sensitive_at(h: &Held) -> impl Iterator<Item = usize> + '_ {
    (0..h.names.len()).filter(|&i| h.is_sensitive(i, &h.names[i]))
}

/// The table value `x` in which each column that `facts` names has those facts
/// in place of its own.
///
/// @param x An R8 table.
/// @param facts Named list, or `NULL`: By column, a list of `unit`,
///   `description`, `of`, and `source_name`, each a string, and `sensitive`,
///   `TRUE` or `FALSE`.
/// @return The value, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_set_facts(x: Robj, facts: Robj) -> Result<Robj> {
    let h = Held::of(unsafe { x.get() }).map_err(fail)?;
    let s = RSyntax;
    let columns = names_of(unsafe { facts.get() });
    let mut all = held_facts(&h);
    let named = columns.iter().map(String::as_str);
    if let Some(d) = all.columns_refusal(named, &h.def().columns, &h.q, &s) {
        return Ok(refusal(&d));
    }
    let given = crate::rview::facts_by_name(unsafe { facts.get() });
    all.replace(given, &h.def().columns);
    if let Some(d) = all.refusal(|i| sexptype(h.column(i)) == SEXPTYPE::STRSXP, &s) {
        return Ok(refusal(&d));
    }
    with_facts(&h, &all.into_facts())
}

/// The columns of the table `h` with the facts that it holds of them, none for
/// a column that its type declares.
fn held_facts(h: &Held) -> Facts<'_> {
    Facts::held(h.names.iter().map(|n| &**n).collect(), &h.meta)
}

/// The table `h` whose columns have the facts `facts`, one entry for each.
fn with_facts(h: &Held, facts: &[ColumnFacts]) -> Result<Robj> {
    let names: Vec<&str> = h.names.iter().map(|s| &**s).collect();
    let meta = h
        .meta
        .map_facts(|i, _| facts.get(i).cloned().unwrap_or_default());
    unsafe { value(&h.q, h.columns, &names, meta, &*h.docs, h.rows) }
}

/// The rows of the table values `xs`, of one type and with the same columns.
///
/// @param xs List of values.
/// @return The value, or an object of class `r8_refused` or `r8_problems`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_bind(xs: List) -> Result<Robj> {
    crate::interrupt::interruptible_if(true, || bind_rows(&xs))
}

/// The refusal of the cells of the unique columns of the table `h`, at the positions
/// `unique` of its columns, that repeat another cell in a result of `rows` rows, whose
/// column made from the column `i` of `h` is `column(i)`; `None` where each holds
/// distinct values. The check reads a draft of the unique columns alone, so a bind and a
/// row index word one problem `not_unique` alike, with the value and its row in the
/// result, and, for a column that `h` marks, the call that removes the mark.
fn unique_problems(
    h: &Held,
    unique: &[usize],
    column: impl Fn(usize) -> SEXP,
    rows: u64,
) -> Option<Result<Robj>> {
    if unique.is_empty() {
        return None;
    }
    let names: Vec<Cow<'_, str>> = unique.iter().map(|&i| h.name(i)).collect();
    let names: Vec<&str> = names.iter().map(|n| &**n).collect();
    let columns: Vec<SEXP> = unique.iter().map(|&i| column(i)).collect();
    let of = |(&i, name): (&usize, &&str)| h.declared(Some(i), name).cloned();
    let declared: Vec<ColumnDef> = unique.iter().zip(&names).filter_map(of).collect();
    let meta = h.meta.gather(unique);
    let meta = meta.keep_unique(&h.meta, |k| Some(unique[k]), Distinct::Checked);
    let meta = meta.with_rules(Vec::new());
    let draft = named_list(&columns, &names);
    set_rows(unsafe { draft.get() }, rows);
    let mut errors = with_cache(|cache| {
        check_table_access(
            RView::Draft(unsafe { draft.get() }, "", Some(&meta)),
            &declared,
            true,
            &[],
            &*h.docs,
            cache,
            Default::default(),
        )
    })
    .errors;
    let marked = |name: &str| !declared.iter().any(|c| c.name.as_str() == name);
    rtemis_r8::table::facts::suggest_unmarking(&mut errors, marked);
    (!errors.is_empty()).then(|| problems(&errors))
}

/// The rows of the table values `xs`. The core checks
/// ([`rtemis_r8::table::bind::bind_refusal`]), per table and per column, that
/// the tables have one type, the same columns in one order, the same own rules
/// and facts, and the same storage, stored types, levels, and zones, since each
/// column of the result is one column of one type; these cost per column, not
/// per cell. It gives the columns of an unordered `type_factor_open()` whose
/// levels differ, which take the combined levels
/// ([`rtemis_r8::table::bind::combined_levels`]), and `append()` maps each
/// table's codes to them as it copies them. It checks no values but those of a
/// unique column, the one constraint that values valid in each table can break
/// together.
fn bind_rows(xs: &List) -> Result<Robj> {
    let s = crate::rview::refusal_syntax();
    let mut held = Vec::with_capacity(xs.len());
    let objects: Vec<Robj> = xs.values().collect();
    for x in &objects {
        match Held::from_value(unsafe { x.get() }) {
            Ok(h) => held.push(h),
            Err(e) => return Ok(not_held_refusal(e, unsafe { x.get() })),
        }
    }
    let Some(first) = held.first() else {
        return Ok(internal("the tables to bind", "there is no table to bind"));
    };
    let def = first.def();
    let (class, levels) = (crate::rview::sym_class(), crate::rview::sym_levels());
    // The names of each value, and the storage, the class, and the levels of
    // each column, compare in place.
    let same = |k: usize, i: Option<usize>| match i {
        None => same_strings(held[k].names_of, first.names_of),
        Some(i) => {
            let (a, b) = (first.column(i), held[k].column(i));
            sexptype(a) == sexptype(b) && same_strings(attr(a, class), attr(b, class))
        }
    };
    let same_levels = |k: usize, i: usize| {
        same_strings(
            attr(first.column(i), levels),
            attr(held[k].column(i), levels),
        )
    };
    // A date-time's zone: `""` and no `tzone` are one unset zone.
    let zone = |k: usize, i: usize| {
        let x = held[k].column(i);
        inherits(x, "POSIXct").then(|| crate::rview::host_zone(x))
    };
    let values: Vec<(&QualifiedName, &TableMetadata)> =
        held.iter().map(|h| (&h.q, &*h.meta)).collect();
    // The positions of the columns whose levels a bind combines, in order of
    // their first difference.
    let combine = match rtemis_r8::table::bind::bind_refusal(
        def,
        &values,
        &first.names[..],
        same,
        same_levels,
        |k, i| attr_text(held[k].column(i), levels),
        zone,
        |k, i| crate::rview::infer_column(held[k].column(i)),
        |k| received_of(unsafe { objects[k].get() }),
        |k| held[k].rows,
        MAX_ROWS,
    ) {
        Ok(combine) => combine,
        Err(r) => return Ok(refusal(&Diagnostic::refusal(&*r, &s))),
    };
    let rows: usize = held.iter().map(|h| h.rows as usize).sum();
    let parts: Vec<Vec<SEXP>> = (0..first.names.len())
        .map(|i| held.iter().map(|h| h.column(i)).collect())
        .collect();
    let all = parts.iter().flatten().copied();
    let writes = match crate::strings::writes_for(all)? {
        Ok(w) => w,
        Err(refused) => return Ok(refused),
    };
    // The combined levels of each column whose levels differ, and the map of
    // each value's codes, which `append()` applies as it copies them.
    let mut combined: Vec<Option<CombinedLevels>> = vec![None; parts.len()];
    for &i in &combine {
        let levels: Vec<Vec<Option<String>>> = held
            .iter()
            .map(|h| attr_text(h.column(i), crate::rview::sym_levels()))
            .collect();
        combined[i] = Some(rtemis_r8::table::bind::combined_levels(
            &levels,
            crate::rview::NA_INT,
        ));
    }
    let out = append(&parts, rows, writes, &combined);
    let columns: Vec<SEXP> = (0..parts.len())
        .map(|i| unsafe { VECTOR_ELT(out.get(), i as R_xlen_t) })
        .collect();
    // The values of each table are valid for the type, and binding keeps each
    // value and each row as it is, so the type's rules over rows hold: a row
    // rule reads a factor's cell as its label, which combined levels keep, and
    // no row rule reads levels. Only a unique column can fail, by a value that
    // two tables both hold; its column alone is checked, in a draft of the
    // unique columns with the rows of the result.
    let unique = unique_columns(def, &first.meta, |_, name| first.position(name));
    if let Some(refused) = unique_problems(first, &unique, |i| columns[i], rows as u64) {
        return refused;
    }
    // The value takes the list of the new columns, and the names of the first
    // table, which every table holds.
    unsafe {
        value_of_list(
            &first.q,
            out.get(),
            first.names_of,
            first.meta.clone().into_owned(),
            &*first.docs,
            rows as u64,
        )
    }
}

/// Whether the character vectors `a` and `b`, each an attribute's value or
/// `NULL`, hold the same strings, `NA` the same as `NA`: two elements are the
/// same where R's cache of strings gives them one CHARSXP, or else where their
/// texts in UTF-8 are equal. A bind compares the names, and the class and the
/// levels of each column, of each table by it, reading the strings in place.
fn same_strings(a: SEXP, b: SEXP) -> bool {
    if a == b {
        return true;
    }
    let n = xlen(a);
    n == xlen(b)
        && (0..n).all(|i| {
            let (x, y) = unsafe { (STRING_ELT(a, i as R_xlen_t), STRING_ELT(b, i as R_xlen_t)) };
            x == y || string_elt(a, i) == string_elt(b, i)
        })
}

/// The strings of the attribute `name`, a symbol, of `x`, `None` for `NA`.
fn attr_text(x: SEXP, name: SEXP) -> Vec<Option<String>> {
    let a = attr(x, name);
    (0..xlen(a))
        .map(|i| string_elt(a, i).map(|s| s.into_owned()))
        .collect()
}

/// A part of a column of numbers to copy into a new vector: the part's array,
/// the place in the new vector where it begins, and its length.
#[derive(Clone, Copy)]
enum Part {
    Doubles(*const f64, *mut f64, usize),
    Integers(*const i32, *mut i32, usize),
    /// A part of a factor's codes, copied through the map of its codes to the
    /// combined levels, and the map's length.
    Codes(*const i32, *mut i32, usize, *const i32, usize),
}

// SAFETY: a thread reads a part that no thread writes, and writes a range of a new
// vector that no other thread writes.
unsafe impl Send for Part {}
unsafe impl Sync for Part {}

impl Part {
    /// The elements of the part.
    fn len(&self) -> usize {
        match *self {
            Part::Doubles(_, _, m) | Part::Integers(_, _, m) | Part::Codes(_, _, m, _, _) => m,
        }
    }
}

/// The elements of a block, which a copy counts as one tick of
/// [`progress::tick_block`].
const BLOCK: usize = 1024;

/// A list of the columns of the result: for each, the vectors of `columns[i]`,
/// of one type, one after another, `n` elements in all, with the attributes of
/// the first. Every new vector is allocated first, each protected
/// ([`NewColumns`]), and the list last; the parts of numbers that R holds as
/// arrays are copied as blocks on the call's threads while R's thread copies
/// the character vectors, read through their arrays of string pointers and
/// written in the form `writes` (`crate::strings`); an ALTREP part, whose
/// array reading would materialize, is read element by element and written
/// through `SET_STRING_ELT()`. A column of `combined` levels takes them, and
/// each part of its codes that maps elsewhere is copied through its map
/// (`rtemis_r8::table::bind::map_codes()`).
fn append(
    columns: &[Vec<SEXP>],
    n: usize,
    writes: StringWrites,
    combined: &[Option<CombinedLevels>],
) -> Robj {
    let mut out = NewColumns::with_capacity(columns.len());
    let mut parts: Vec<Part> = Vec::new();
    // Parts of character vectors held in memory: the strings, the new vector,
    // and the place in it.
    let mut texts: Vec<(&[Str], SEXP, usize)> = Vec::new();
    for (column, combined) in columns.iter().zip(combined) {
        let t = sexptype(column[0]);
        // A call counts the columns of texts where it writes a string.
        if t == SEXPTYPE::STRSXP && n > 0 {
            let held = column
                .iter()
                .all(|&x| unsafe { extendr_ffi::ALTREP(x) } == 0);
            crate::strings::count(if held { writes } else { StringWrites::Api });
        }
        unsafe {
            let v = out.alloc(t, n);
            let mut at = 0usize;
            for (k, &x) in column.iter().enumerate() {
                let m = xlen(x);
                let map = combined.as_ref().and_then(|c| c.maps[k].as_deref());
                // A part of no rows copies nothing; the data pointer of an
                // empty vector is not aligned, which a copy's checks refuse.
                if m == 0 {
                    continue;
                }
                let p = if t == SEXPTYPE::STRSXP {
                    std::ptr::null()
                } else {
                    DATAPTR_OR_NULL(x)
                };
                match t {
                    SEXPTYPE::REALSXP if !p.is_null() => {
                        parts.push(Part::Doubles(p.cast(), REAL(v).add(at), m));
                    }
                    SEXPTYPE::INTSXP if !p.is_null() => match map {
                        Some(map) => parts.push(Part::Codes(
                            p.cast(),
                            INTEGER(v).add(at),
                            m,
                            map.as_ptr(),
                            map.len(),
                        )),
                        None => parts.push(Part::Integers(p.cast(), INTEGER(v).add(at), m)),
                    },
                    SEXPTYPE::LGLSXP if !p.is_null() => {
                        parts.push(Part::Integers(p.cast(), LOGICAL(v).add(at), m));
                    }
                    SEXPTYPE::STRSXP if extendr_ffi::ALTREP(x) == 0 => {
                        texts.push((crate::strings::held(x).unwrap_or_default(), v, at));
                    }
                    // An ALTREP part of numbers is one region, which its class
                    // answers without materializing it.
                    SEXPTYPE::REALSXP | SEXPTYPE::INTSXP | SEXPTYPE::LGLSXP => {
                        copy_region(x, v, t, 0, m, at);
                        if let Some(map) = map {
                            let to = crate::rview::slice_mut(INTEGER(v).add(at), m);
                            let from = to.to_vec();
                            rtemis_r8::table::bind::map_codes(&from, to, map, crate::rview::NA_INT);
                        }
                    }
                    _ => {
                        for k in 0..m {
                            if k % 1024 == 0 {
                                tick_block();
                            }
                            SET_STRING_ELT(v, (at + k) as R_xlen_t, STRING_ELT(x, k as R_xlen_t));
                        }
                    }
                }
                at += m;
            }
            SHALLOW_DUPLICATE_ATTRIB(v, column[0]);
            if let Some(c) = combined {
                let names: Vec<&str> = c.levels.iter().map(String::as_str).collect();
                let levels = character(&names);
                extendr_ffi::Rf_setAttrib(v, crate::rview::sym_levels(), levels.get());
            }
        }
    }
    let copy = |ps: &[Part]| {
        // A tick for each part of a block of elements or more, and for each
        // block of the elements of shorter parts together.
        let mut short = 0usize;
        for &p in ps {
            short += p.len();
            if short >= BLOCK {
                tick_block();
                short = 0;
            }
            // SAFETY: each part lies within its column, and its range of the new
            // vector within that vector.
            unsafe {
                match p {
                    Part::Doubles(from, to, m) => std::ptr::copy_nonoverlapping(from, to, m),
                    Part::Integers(from, to, m) => std::ptr::copy_nonoverlapping(from, to, m),
                    Part::Codes(from, to, m, map, k) => rtemis_r8::table::bind::map_codes(
                        std::slice::from_raw_parts(from, m),
                        std::slice::from_raw_parts_mut(to, m),
                        std::slice::from_raw_parts(map, k),
                        crate::rview::NA_INT,
                    ),
                }
            }
        }
    };
    let copy_texts = || {
        for &(from, v, at) in &texts {
            if writes == StringWrites::Direct {
                // SAFETY: `v` is a new vector of this call, and every string
                // stored an element of an input column.
                let to = unsafe { crate::strings::stores(v) };
                for (lo, part) in from.chunks(WALK).enumerate() {
                    tick_block();
                    let start = at + lo * WALK;
                    to[start..start + part.len()].copy_from_slice(part);
                }
                continue;
            }
            for (b, block) in from.chunks(BLOCK).enumerate() {
                tick_block();
                for (k, e) in block.iter().enumerate() {
                    unsafe { SET_STRING_ELT(v, (at + b * BLOCK + k) as R_xlen_t, e.0) };
                }
            }
        }
    };
    let cells: usize = parts.iter().map(Part::len).sum();
    beside_r(&parts, cells, !texts.is_empty(), copy, copy_texts);
    out.into_list()
}

/// R's vectors of doubles for the columns that expressions compute, which the
/// core fills (`rtemis_r8::rules::calc::Output`); without `enabled`, the core
/// holds every column.
struct RColumns {
    vectors: Vec<Option<Robj>>,
    enabled: bool,
}

impl rtemis_r8::rules::calc::Output for RColumns {
    fn doubles(&mut self, at: usize, n: usize) -> Option<&mut [f64]> {
        if !self.enabled {
            return None;
        }
        let v = unsafe { Robj::from_sexp(Rf_allocVector(SEXPTYPE::REALSXP, n as R_xlen_t)) };
        let p = unsafe { REAL(v.get()) };
        self.vectors[at] = Some(v);
        // The vector lives in `vectors`, protected, until the column is taken.
        Some(unsafe { crate::rview::slice_mut(p, n) })
    }
}

/// The R vector of a computed column; a date-time is a `POSIXct` whose
/// `tzone` is the zone that the core fixed for the column, `""` where it is
/// unset, and the names of a part of a date are an ordered factor of all of them.
fn computed_vector(c: &rtemis_r8::rules::calc::Computed) -> Robj {
    use rtemis_r8::rules::calc::Data;
    let Some(data) = &c.data else {
        return ().into();
    };
    match data {
        Data::Logical(v) => Logicals::from_values(v.iter().map(|b| match b {
            Some(true) => Rbool::true_value(),
            Some(false) => Rbool::false_value(),
            None => Rbool::na_value(),
        }))
        .into(),
        Data::Integer(v) => {
            Integers::from_values(v.iter().map(|i| i.map_or(Rint::na(), Rint::from))).into()
        }
        Data::Double(v) => Robj::from(v.as_slice()),
        Data::Character(v) if c.levels.is_some() => {
            let levels = c.levels.unwrap_or_default();
            let code = |t: &str| levels.iter().position(|l| *l == t);
            let codes = v.iter().map(|t| match t.as_deref().and_then(code) {
                Some(at) => Rint::from(at as i32 + 1),
                None => Rint::na(),
            });
            let mut f: Robj = Integers::from_values(codes).into();
            let _ = f.set_attrib("levels", levels.to_vec());
            let _ = f.set_class(["ordered", "factor"]);
            f
        }
        Data::Character(v) => Strings::from_values(v.iter().map(|t| match t {
            Some(t) => Rstr::from(t.as_str()),
            None => Rstr::na(),
        }))
        .into(),
        Data::Date(v) => {
            let mut d: Robj = Doubles::from_values(
                v.iter()
                    .map(|t| t.map_or(Rfloat::na(), |t| Rfloat::from(t as f64))),
            )
            .into();
            let _ = d.set_class(["Date"]);
            d
        }
        Data::DateTime(v) => {
            let mut d: Robj = Doubles::from_values(
                v.iter()
                    .map(|t| t.map_or(Rfloat::na(), |t| Rfloat::from(t as f64 / 1e6))),
            )
            .into();
            let _ = d.set_class(["POSIXct", "POSIXt"]);
            let _ = d.set_attrib("tzone", c.zone.as_deref().unwrap_or(""));
            d
        }
        Data::Civil(v) => {
            let mut d: Robj = Doubles::from_values(
                v.iter()
                    .map(|t| t.map_or(Rfloat::na(), |t| Rfloat::from(t as f64))),
            )
            .into();
            let _ = d.set_class(["r8_civil_datetime"]);
            d
        }
    }
}

/// The keys `by` of the group of the row `row`, from 0, of the R8 table `x`,
/// as a message names the group (`rtemis_r8::rules::key_cells::group_shown()`);
/// `None` where `x` is no table that R8 holds.
pub(crate) fn group_shown(x: SEXP, by: &[&str], row: usize) -> Option<String> {
    let h = Held::from_value(x).ok()?;
    let s = crate::rview::refusal_syntax();
    rtemis_r8::rules::key_cells::group_shown(RView::Whole(x), h.def(), by, row, &s)
}

/// The refusal of expressions of `names` that compute no column
/// (`rtemis_r8::diagnostic::tables::calc_refusal()`): a record, or, for an
/// expression without a value in some rows, `no_value`, the facts from which R
/// raises it with the keys of a group (`calc_refused()`): `column`,
/// `first_row` from 1, `count`, `cause`, `groups`, `no_rows`, whether the
/// computation is over no rows (the aggregate of no rows of a pivot's cells), and
/// `guarded`, the expression that gives a missing value there, or `NULL`.
fn not_computed_refusal(
    e: rtemis_r8::rules::calc::NotComputed,
    names: &[String],
    summary: bool,
    no_rows: bool,
) -> Robj {
    use rtemis_r8::diagnostic::tables::{CalcRefusal, calc_refusal};
    match calc_refusal(e, names, &RSyntax) {
        CalcRefusal::Record(d) => refusal(&d),
        CalcRefusal::NoValue {
            column,
            row,
            count,
            cause,
            guarded,
        } => {
            let mut r: Robj = list!(
                message = cause.text(),
                no_value = list!(
                    column = column,
                    first_row = row as i32 + 1,
                    count = count as i32,
                    cause = cause.name(),
                    groups = summary,
                    no_rows = no_rows,
                    guarded = guarded
                )
            )
            .into();
            let _ = r.set_class(["r8_refused"]);
            r
        }
    }
}

/// A computation over the columns of a table: the table value `x`, held as
/// `h`; the key columns `keys`; the columns that the entries compute; whether
/// it gives one value for each group (`summary`); the threads that the
/// aggregates of a column may use; the typed functions that the expressions
/// call, a list by qualified name, and R8's callers of them
/// ([`crate::typed_calls::RFunctions::new()`]); the progress that takes the
/// calls done, or `None`; and `qname`, the table function, which the plan and
/// the message of the calls of bodies in R name.
struct CalcCall<'a> {
    x: SEXP,
    h: &'a Held,
    keys: &'a [&'a str],
    computed: &'a CallColumns,
    summary: bool,
    threads: usize,
    functions: &'a Robj,
    callers: &'a Robj,
    report: Option<&'a dyn crate::typed_calls::Report>,
    qname: &'a str,
}

/// The trace of a computation whose plan a collector takes: the table
/// function, as the plan names it; the plan's label, `None` for the computed
/// columns' names; and the seconds from the call's start to the core's.
struct CalcTrace {
    name: String,
    label: Option<String>,
    before: f64,
}

/// The columns that a computation gives: by column, its vector, its type, its
/// unit, and whether it is sensitive (`rules::calc::ComputedType`), and whether its
/// vector of doubles holds only finite numbers and missing cells; the
/// first row of each group, from 1, `None` without keys; and where the computation gives
/// `NaN`, which its message states.
struct Computed {
    columns: Vec<Robj>,
    types: Vec<ComputedType>,
    finite: Vec<bool>,
    first: Option<Vec<i32>>,
    nan: Vec<CalculationNan>,
}

/// How a computation ended: a jump of R that a compiled body or R code
/// caught, which continues once the frames of Rust return, with no call of R
/// before it (`crate::interrupt::interruptible_if()`), `raised` where it is
/// the error `calc_call_failed` that R raised where a call whose body is R
/// code failed (`RFunctions::has_raised()`); a refusal (`calc_settled()`); or
/// its columns.
enum CalcDone {
    Jumped { raised: bool },
    Refused(Robj),
    Done(Computed),
}

/// [`calc_run()`] of the computation `c` of a table function whose body is in
/// Rust, `c.qname`, as [`calc_run_traced()`] runs it without a plan for the
/// caller.
fn calc_run_recorded(c: &CalcCall<'_>) -> CalcDone {
    calc_run_traced(c, None, None).0
}

/// The plan of a run that its caller keeps: the plan, with `check` stamped
/// and, where the run failed, its end; the end of `gather`, seconds from the
/// call's start, where it completed; and the call's start, seconds on the
/// clock.
pub(crate) struct KeptPlan {
    pub(crate) plan: rtemis_r8::plan::Plan,
    pub(crate) gathered: Option<f64>,
    pub(crate) start: f64,
}

/// [`calc_run()`] of the computation `c` of a table function whose body is in
/// Rust, `c.qname`, whose plan's label is `label`, `None` for the computed
/// columns' names. While `r8bench()` collects plans and the call's record is
/// open (`crate::bench`), the run is traced, with the checks before it in
/// `check`, and the record takes the plan and the typed functions that the
/// expressions call: the plan of a refusal ends the record `failed`, and the
/// plan of a run that completes waits for the check of the call's result,
/// which stamps `assemble`. Where `keep` gives the call's start, seconds on
/// the clock, the run is traced too, and the caller keeps the plan, which it
/// ends, as the plan of a map that a progress hook takes. A jump of R leaves
/// the record open, which ends `failed` at the next record's opening or at the
/// benchmark's end; where the jump is the error of a call whose body is R
/// code, raised in place, the record holds the plan of the run, whose failed
/// call is that call, and the caller keeps the plan ended `failed`, with no
/// call of R before the jump continues.
fn calc_run_traced(
    c: &CalcCall<'_>,
    label: Option<&str>,
    keep: Option<f64>,
) -> (CalcDone, Option<KeptPlan>) {
    use rtemis_r8::plan::Status;
    use rtemis_r8::plan::trace::{finish, stamp};
    let bench = crate::bench::run_start();
    let start = bench.or(keep);
    let before = start.map(|s| crate::bench::clock() - s);
    let trace = before.map(|before| CalcTrace {
        name: c.qname.to_string(),
        label: label.map(str::to_string),
        before,
    });
    // The record takes the typed functions before the run, since a jump out
    // of it leaves no call of R before the jump continues.
    if bench.is_some() {
        crate::bench::calls(c.functions.clone());
    }
    let (done, plan) = calc_run(c, trace);
    let Some(((s, before), mut plan)) = start.zip(before).zip(plan) else {
        return (done, None);
    };
    stamp(&mut plan, "check", 0.0, before);
    let end = crate::bench::clock() - s;
    let kept = match &done {
        CalcDone::Refused(_) => {
            finish(&mut plan, Status::Failed, end);
            if bench.is_some() {
                crate::bench::refused(plan.clone(), end);
            }
            keep.map(|_| KeptPlan {
                plan,
                gathered: None,
                start: s,
            })
        }
        CalcDone::Done(_) => {
            if bench.is_some() {
                crate::bench::ran(plan.clone(), end);
            }
            keep.map(|_| KeptPlan {
                plan,
                gathered: Some(end),
                start: s,
            })
        }
        // The open record ends `failed` at `end` (`crate::bench`).
        CalcDone::Jumped { raised: true } => {
            if bench.is_some() {
                crate::bench::ran(plan.clone(), end);
            }
            finish(&mut plan, Status::Failed, end);
            keep.map(|_| KeptPlan {
                plan,
                gathered: None,
                start: s,
            })
        }
        CalcDone::Jumped { raised: false } => None,
    };
    (done, kept)
}

/// The description of the result of a summary of the table value `x`, held
/// as `h`, by the key columns `keys`, of the columns `computed`, each of the
/// column type and the unit that `typed` gives in order
/// (`rtemis_r8::table::summary`): a run gives the types and units of its
/// columns, and a dry run those that their expressions infer. With `map`, a
/// computed column comes from the column that its `each()` stands for.
fn summary_of<'a>(
    x: SEXP,
    h: &Held,
    keys: &[&'a str],
    computed: &'a CallColumns,
    typed: impl IntoIterator<Item = ComputedType>,
    map: bool,
) -> Summary<'a> {
    Summary::of(
        RView::Whole(x),
        h.def(),
        &h.meta,
        &|ks| h.positions(ks),
        keys,
        computed
            .names
            .iter()
            .zip(typed)
            .enumerate()
            .map(|(at, (name, c))| rtemis_r8::table::summary::Computed {
                name: name.as_str(),
                from: computed.from[at].as_deref().filter(|_| map),
                ty: c.ty,
                stated: computed.types[at].is_some(),
                unit: c.unit,
                sensitive: c.sensitive,
            }),
    )
}

/// The raven of a summary of the table `h`, whose result `summary` describes
/// ([`summary_of()`]): the key columns, each the cells of the first row of each
/// group, `first`, from 1, `None` without keys; then the computed columns, of
/// the vectors `computed`, in order. The result is a new table, checked as one:
/// its computed columns are new values, and its keys, one row for each group,
/// are checked with them. A key column keeps the type that `summary` gives as
/// [`TypeOrigin::Kept`], as a pivot's id columns keep theirs, and a column
/// whose `calc()` names its type takes it and is converted to it as
/// `r8to_raven(types = )` converts; each column has the facts that `summary`
/// gives it. The problems of its values are an `r8_problems` with `context`,
/// the facts of their message for R8's `table_result()`: `inputs`, the columns
/// by name; `type_name`, `R8::Raven`; and `table`, `TRUE`.
fn summary_table(
    h: &Held,
    summary: &Summary<'_>,
    first: Option<&[i32]>,
    computed: Vec<SEXP>,
    nan: &[CalculationNan],
) -> Result<std::result::Result<Robj, Robj>> {
    let keys = summary.key_columns();
    let from = keys
        .iter()
        .map(|k| {
            k.at.map(|i| h.column(i))
                .ok_or_else(|| fail(format!("the key `{}` is not a column of the table", k.name)))
        })
        .collect::<Result<Vec<SEXP>>>()?;
    let gathered = match first {
        Some(first) if !keys.is_empty() => {
            let writes = match crate::strings::writes_for(from.iter().copied())? {
                Ok(w) => w,
                Err(refused) => return Ok(Err(refused)),
            };
            let at: Vec<u32> = first.iter().map(|&r| (r - 1) as u32).collect();
            Some(gather_rows(&from, &at, writes))
        }
        _ => None,
    };
    let names: Vec<&str> = summary.columns.iter().map(|c| c.name).collect();
    let mut vectors: Vec<SEXP> = match &gathered {
        Some(g) => (0..keys.len())
            .map(|i| unsafe { VECTOR_ELT(g.get(), i as R_xlen_t) })
            .collect(),
        None => Vec::new(),
    };
    vectors.extend(computed);
    let columns = named_list(&vectors, &names);
    let facts: HashMap<String, ColumnFacts> = summary
        .columns
        .iter()
        .filter(|c| !c.facts.is_empty())
        .map(|c| (c.name.to_string(), c.facts.clone()))
        .collect();
    let _explicit = summary
        .columns
        .iter()
        .any(|c| c.origin == TypeOrigin::Stated)
        .then(Mode::explicit);
    let given: HashMap<String, FieldType> = summary
        .columns
        .iter()
        .filter(|c| matches!(c.origin, TypeOrigin::Kept | TypeOrigin::Stated))
        .filter_map(|c| Some((c.name.to_string(), c.ty.clone()?)))
        .collect();
    computed_table(
        columns,
        facts,
        given,
        &|meta| summary.marked(meta),
        &|_| {},
        nan,
    )
}

/// The raven of `columns`, the columns by name of a call that computes some of
/// them, with the facts `facts` and the types `given`, each checked and in the
/// stored form of its type: the one conversion of a computed column to the
/// type that its `calc()` states, for `r8summarize()`, `r8map()`, and
/// `r8pivot()`; `r8set()` sets its columns by the same check. The validator
/// decides what converts and what is refused. The problems are an
/// `r8_problems` with the `context` that [`summary_table()`] states, each
/// error where `place` puts it: a pivot's cell in its new column. `marked` gives the
/// metadata the marks `unique` of the result, whose cells the caller knows to be
/// distinct. A first problem that is a missing value where one of `nan` states a `NaN` is
/// refused by its calculation.
fn computed_table(
    columns: Robj,
    facts: HashMap<String, ColumnFacts>,
    given: HashMap<String, FieldType>,
    marked: &dyn Fn(TableMetadata) -> TableMetadata,
    place: &dyn Fn(&mut [ValueError]),
    nan: &[CalculationNan],
) -> Result<std::result::Result<Robj, Robj>> {
    let without_value = Cell::new(None);
    let placed = |errors: &mut [ValueError]| {
        without_value.set(CalculationNan::of_problem(errors.first(), nan));
        place(errors);
    };
    let v = table_new(
        unsafe { columns.get() },
        &raven(),
        false,
        facts,
        given,
        unsafe { R_NilValue },
        unsafe { R_NilValue },
        marked,
        &placed,
    )?;
    if !v.inherits("r8_problems") {
        return Ok(Ok(v));
    }
    if let Some(n) = without_value.take() {
        return Ok(Err(refusal(&n.refusal(&RSyntax))));
    }
    let context = list!(
        inputs = columns,
        type_name = raven().to_string(),
        table = true
    );
    Ok(Err(with_members(v, &[("context", context.into())])))
}

/// The columns of the dry run of a summary whose result `summary` describes,
/// for [`result_columns()`]: the keys, each from its column, kept, and
/// the computed columns, new, each from the column that a map's `each()`
/// stands for; with the type of each, `""` for a key whose type does not read.
fn summary_dry_columns(summary: &Summary<'_>) -> Robj {
    let n = summary.columns.len();
    let (name, from, ty) = (Strings::new(n), Strings::new(n), Strings::new(n));
    for (i, c) in summary.columns.iter().enumerate() {
        // Each string is stored as it is made, before the next allocation.
        let put = |v: &Strings, s: Option<&str>| unsafe {
            SET_STRING_ELT(v.get(), i as R_xlen_t, s.map_or(R_NaString, mkchar))
        };
        put(&name, Some(c.name));
        put(&from, c.from);
        put(
            &ty,
            Some(
                &c.ty
                    .as_ref()
                    .map(|t| notation(t, &RSyntax))
                    .unwrap_or_default(),
            ),
        );
    }
    let mut replaced = vec![false; summary.keys];
    replaced.resize(n, true);
    result_columns(name.into(), from.into(), ty.into(), replaced)
}

/// The run of the computation `c`, with the plan of its stages where `trace`
/// is given, whether the run completes or fails. The grouping of its rows by
/// `c.keys` admits its memory within the setting `memory_limit`
/// ([`grouping_budget()`]), whose refusal is that of `c.qname`
/// (`summarize_memory`, `map_memory`, `set_memory`) and whose need above
/// half the limit is noted for the message `memory_share`. The typed
/// functions' changes, over every group, are the call's one message, kept
/// when the call computes its columns, with the message of the calls of
/// bodies in R. The caller runs it under
/// `crate::interrupt::interruptible_if()` where the expressions call typed
/// functions or the table is long.
fn calc_run(
    c: &CalcCall<'_>,
    trace: Option<CalcTrace>,
) -> (CalcDone, Option<rtemis_r8::plan::Plan>) {
    let hold = crate::conversion::Hold::new();
    let h = c.h;
    let names = &c.computed.names;
    let meant = trace
        .as_ref()
        .map(|_| r_meanings(c.x, h, &c.computed.logic));
    let refs: Vec<&Logic> = meant.as_ref().unwrap_or(&c.computed.logic).iter().collect();
    let key_names: Vec<String> = c.keys.iter().map(|k| k.to_string()).collect();
    let host = crate::typed_calls::RFunctions::new(
        h.names.of,
        h.columns,
        &h.docs,
        c.functions,
        c.callers,
        c.report,
        names,
        c.x,
        &key_names,
    );
    // A long table's columns of doubles are written into R's vectors, under
    // the protection that `interruptible_if()` gives a long walk.
    let mut vectors = RColumns {
        vectors: vec![None; refs.len()],
        enabled: crate::interrupt::long(c.x),
    };
    let columns_named: Vec<&str> = names.iter().map(String::as_str).collect();
    let label = trace
        .as_ref()
        .map(|t| t.label.clone().unwrap_or_else(|| c.computed.label()))
        .unwrap_or_default();
    let in_rust = |f: &QualifiedName| crate::message::in_rust(&f.to_string());
    let mut traced = trace.as_ref().map(|t| rtemis_r8::rules::calc::Trace {
        call: rtemis_r8::plan::TableCall {
            function: &t.name,
            label: &label,
            table: &h.q,
            by: c.keys,
            columns: &columns_named,
            exprs: &refs,
            summary: c.summary,
            threads: c.threads,
            host: "r",
        },
        in_rust: &in_rust,
        before: t.before,
        plan: None,
    });
    let budget = match grouping_budget(c.qname, c.keys) {
        Ok(b) => b,
        Err(refused) => return (CalcDone::Refused(refused), None),
    };
    let out = rtemis_r8::rules::calc::compute_grouped_into(
        RView::Whole(c.x),
        h.def(),
        rtemis_r8::rules::calc::Grouping::By(c.keys, budget.as_ref()),
        &refs,
        c.computed.stated(),
        &*h.docs,
        &host,
        c.summary,
        c.threads,
        &mut vectors,
        traced.as_mut(),
    );
    if let Some(m) = budget.as_ref().and_then(|b| b.share()) {
        crate::conversion::note_memory_share(m);
    }
    let plan = traced.and_then(|t| t.plan);
    if host.has_jumped() {
        return (
            CalcDone::Jumped {
                raised: host.has_raised(),
            },
            plan,
        );
    }
    let out = match calc_settled(&host, out, names, c.summary, false) {
        Ok(o) => o,
        Err(refused) => return (CalcDone::Refused(refused), plan),
    };
    let columns: Vec<Robj> = out
        .columns
        .iter()
        .enumerate()
        .map(|(at, col)| match vectors.vectors[at].take() {
            Some(v) if col.data.is_none() => v,
            _ => computed_vector(col),
        })
        .collect();
    let types: Vec<ComputedType> = out
        .columns
        .iter()
        .zip(&c.computed.types)
        .map(|(col, stated)| ComputedType {
            ty: col.column_type(stated.as_ref()),
            unit: col.unit.clone(),
            sensitive: col.sensitive,
        })
        .collect();
    let first = out
        .groups
        .as_ref()
        .map(|g| g.shown.iter().map(|&r| r as i32 + 1).collect::<Vec<i32>>());
    let finite: Vec<bool> = out
        .columns
        .iter()
        .map(|col| col.non_finite == Some(rtemis_r8::rules::calc::NonFinite::default()))
        .collect();
    let places = match (c.summary, c.keys) {
        (false, _) => NanPlaces::Rows,
        (true, []) => NanPlaces::One,
        (true, _) => NanPlaces::Groups(None),
    };
    let of = (RView::Whole(c.x), h.def(), c.keys);
    let nan = CalculationNan::of_columns(&out.columns, names, of, &places);
    crate::conversion::note_nan(c.qname, nan.clone());
    // The calls of bodies in R state their cost once the call's work is
    // done.
    crate::conversion::note_host_calls(rtemis_r8::diagnostic::host_calls::HostCalls {
        function: c.qname.to_string(),
        host: crate::message::HOST.to_string(),
        bodies: host.host_calls(),
    });
    hold.keep();
    (
        CalcDone::Done(Computed {
            columns,
            types,
            finite,
            first,
            nan,
        }),
        plan,
    )
}

/// The outcome `out` of a computation over the columns `names` of a table,
/// whose typed functions `host` called, or the refusal that R raises
/// (`calc_refused()`): of the progress hook, where it failed; of the call of a
/// typed function that failed, with the call's function, column, and first
/// row, from 1, whether `no_rows`, the computation over no rows, made the
/// call, and `failed`, the condition that `host` holds; or of the
/// expressions that compute no column (`not_computed_refusal()`), where
/// `summary` computes one value for each group. The caller first checks for
/// a held jump (`RFunctions::has_jumped()`).
fn calc_settled<T>(
    host: &crate::typed_calls::RFunctions<'_>,
    out: std::result::Result<T, rtemis_r8::rules::calc::NotComputed>,
    names: &[String],
    summary: bool,
    no_rows: bool,
) -> std::result::Result<T, Robj> {
    if let Some(hook) = host.hook_failed.borrow_mut().take() {
        let mut r: Robj = list!(message = "the progress hook failed", hook = hook).into();
        let _ = r.set_class(["r8_refused"]);
        return Err(r);
    }
    match out {
        Ok(o) => Ok(o),
        Err(rtemis_r8::rules::calc::NotComputed::Call {
            at,
            function,
            first_row,
            message,
            ..
        }) => {
            let failed = host.failed.borrow_mut().take().unwrap_or_else(|| ().into());
            let mut r: Robj = list!(
                message = message,
                call = list!(
                    function = function,
                    column = names[at].clone(),
                    first_row = first_row.map(|r| r as i32 + 1),
                    no_rows = no_rows
                ),
                failed = failed
            )
            .into();
            let _ = r.set_class(["r8_refused"]);
            Err(r)
        }
        Err(e) => Err(not_computed_refusal(e, names, summary, no_rows)),
    }
}

/// The budget of the grouping of a call of `function` by the key columns
/// `keys` (`rtemis_r8::memory::Budget`), under the setting `memory_limit`,
/// which is read only for a call with keys; `Err` holds the refusal of a
/// source of the setting.
fn grouping_budget<'f>(
    function: &'f str,
    keys: &[&str],
) -> std::result::Result<Option<rtemis_r8::memory::Budget<'f>>, Robj> {
    if keys.is_empty() {
        return Ok(None);
    }
    call_budget(function).map(Some)
}

/// The cells of the columns at `at` of the table value `h`, by which its rows compare and
/// its columns correlate; `Err` holds the refusal of a column that does not read.
fn keys_at<'a>(h: &Held, at: &[u32]) -> std::result::Result<KeyColumns<'a, RView<'a>>, Robj> {
    let names: Vec<_> = at.iter().map(|&k| h.name(k as usize)).collect();
    let names: Vec<&str> = names.iter().map(|n| n.as_ref()).collect();
    key_columns(RView::Whole(h.x), h.def(), &names)
        .map_err(|e| not_computed_refusal(e.into(), &[], false, false))
}

/// The budget of a call of `function` under the setting `memory_limit`; `Err` holds the
/// refusal of a source of the setting.
fn call_budget(function: &str) -> std::result::Result<rtemis_r8::memory::Budget<'_>, Robj> {
    match crate::settings::memory_limit() {
        Ok(Ok(limit)) => Ok(rtemis_r8::memory::Budget::new(function, limit)),
        Ok(Err(refused)) => Err(refused),
        Err(e) => Err(internal("the setting `memory_limit`", &e.to_string())),
    }
}

/// The plan of a call over the columns of the table value `x`, held as `h`,
/// with the keys `keys` and the computed columns `computed`, as [`calc_run()`]
/// would run it, without evaluating a row or calling a typed function: the
/// keys checked, the groups numbered within the setting `memory_limit`
/// ([`grouping_budget()`]), and the expressions compiled. `function` names
/// the table function, and `label` the plan, `None` for the columns' names.
/// `Err` holds the refusal of an expression or of the grouping's memory.
#[allow(clippy::too_many_arguments)]
fn calc_plan(
    x: SEXP,
    h: &Held,
    keys: &[&str],
    computed: &CallColumns,
    summary: bool,
    threads: usize,
    function: &str,
    label: Option<&str>,
) -> std::result::Result<rtemis_r8::plan::Plan, Robj> {
    let meant = r_meanings(x, h, &computed.logic);
    let refs: Vec<&Logic> = meant.iter().collect();
    let label = label.map_or_else(|| computed.label(), str::to_string);
    let budget = grouping_budget(function, keys)?;
    let planned = match rtemis_r8::rules::calc::plan(
        RView::Whole(x),
        h.def(),
        keys,
        &refs,
        computed.stated(),
        &*h.docs,
        summary,
        threads,
        budget.as_ref(),
    ) {
        Ok(p) => p,
        Err(e) => return Err(not_computed_refusal(e, &computed.names, summary, false)),
    };
    let columns: Vec<&str> = computed.names.iter().map(String::as_str).collect();
    Ok(rtemis_r8::plan::table_plan(
        &rtemis_r8::plan::TableCall {
            function,
            label: &label,
            table: &h.q,
            by: keys,
            columns: &columns,
            exprs: &refs,
            summary,
            threads,
            host: "r",
        },
        &planned,
        &*h.docs,
        &|f| crate::message::in_rust(&f.to_string()),
    ))
}

/// The plan of a map of the typed function `typed` over the items of a list
/// or a vector, whose calls a loop of R makes.
///
/// @param name Character: The table function, by its qualified name,
///   `"R8::map"`.
/// @param typed Character: The typed function's qualified name.
/// @param items Integer: The items.
/// @return A list of `nodes`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_list_plan(name: &str, typed: &str, items: i32) -> Result<Robj> {
    let q = QualifiedName::parse(typed).map_err(|e| Error::Other(e.to_string()))?;
    let docs = registry().snapshot();
    let plan = rtemis_r8::plan::list_plan(
        &rtemis_r8::plan::ListCall {
            function: name,
            typed: &q,
            items: u64::try_from(items).unwrap_or(0),
            in_rust: crate::message::in_rust(typed),
            host: "r",
        },
        &*docs,
    );
    crate::irser::to_r(&plan).map_err(|e| Error::Other(e.to_string()))
}

/// The text of a plan: its Mermaid flowchart, its headline, or the text of
/// each stage.
///
/// @param nodes List: The plan's nodes.
/// @param form Character \{"mermaid", "headline", "stages"\}: The text.
/// @return Character: One string, or one for each stage.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_plan_text(nodes: Robj, form: &str) -> Result<Robj> {
    let plan = rtemis_r8::plan::Plan {
        nodes: crate::irde::from_r(unsafe { nodes.get() }).map_err(|e| Error::Other(e.0))?,
    };
    match form {
        "mermaid" => Ok(rtemis_r8::plan::mermaid(&plan, "R").into()),
        "headline" => Ok(rtemis_r8::plan::headline(&plan, "R").into()),
        "stages" => Ok(Strings::from_values(rtemis_r8::plan::stage_texts(&plan)).into()),
        other => Err(Error::Other(format!("no text `{other}` of a plan"))),
    }
}

/// The lines of the text of a plan, as `format()` gives them
/// (`rtemis_r8::plan::lines()`).
///
/// @param nodes List: The nodes of the plan.
/// @param headline Character: The plan's headline.
/// @return Character: The lines.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_plan_lines(nodes: Robj, headline: &str) -> Result<Vec<String>> {
    let plan = rtemis_r8::plan::Plan {
        nodes: crate::irde::from_r(unsafe { nodes.get() }).map_err(|e| Error::Other(e.0))?,
    };
    Ok(rtemis_r8::plan::lines(&plan, headline, &RSyntax))
}

/// The SHA-256 of a text's UTF-8 bytes, for the identity of a body of R code.
///
/// @param text Character: The text.
/// @return Character: `sha256:<hex>`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_text_hash(text: &str) -> String {
    let d = rtemis_r8::canonical::sha256(text.as_bytes());
    let hex: String = d.iter().map(|b| format!("{b:02x}")).collect();
    format!("sha256:{hex}")
}

/// The entries of a call over the columns of a table, as `calc()` values hold
/// them: the expression of each; the name of each, `""` for an unnamed entry;
/// the names of its `calc(names = )`, `None` without them; and the column type
/// of its `calc(type = )`, `None` without one.
struct CalcEntries {
    exprs: Vec<EntryExpr>,
    names: Vec<String>,
    given: Vec<Option<Vec<String>>>,
    stated: Vec<Option<FieldType>>,
}

/// The expression of an entry: the IR as R holds it, a member of the call's
/// arguments, which R protects for the call's length; or the IR that the
/// binding builds, as the map of a typed function builds `f(each())`.
enum EntryExpr {
    R(SEXP),
    Built(rtemis_r8::ir::Logic),
}

impl CalcEntries {
    /// The one unnamed entry of the expression `expr`, which the binding
    /// builds, without `names` or `type`.
    fn of_logic(expr: rtemis_r8::ir::Logic) -> CalcEntries {
        CalcEntries {
            exprs: vec![EntryExpr::Built(expr)],
            names: vec![String::new()],
            given: vec![None],
            stated: vec![None],
        }
    }

    /// The entries of the `calc()` values `calcs`, each named by its name in
    /// `tags`, `""` for an unnamed entry: the member `expr` of each, the
    /// strings of its member `names`, and the column type of its member `type`.
    fn of_calcs<'a>(entries: impl Iterator<Item = (&'a str, SEXP)>) -> CalcEntries {
        let mut out = CalcEntries {
            exprs: Vec::new(),
            names: Vec::new(),
            given: Vec::new(),
            stated: Vec::new(),
        };
        for (tag, c) in entries {
            let member = |name: &str| list_member(c, name).filter(|m| !is_null(*m));
            out.exprs.push(EntryExpr::R(
                member("expr").unwrap_or(unsafe { extendr_ffi::R_NilValue }),
            ));
            out.names.push(tag.to_string());
            out.given.push(member("names").map(texts_of));
            out.stated
                .push(member("type").and_then(crate::fieldtype::column_type));
        }
        out
    }
}

/// The typed functions that the `calc()` values `calcs` call, each once, a
/// list by qualified name, or `NULL` for none. A function from another session
/// carries its record, which is registered where the session lacks its
/// declaration (`register_carried()`).
fn typed_functions(calcs: impl Iterator<Item = SEXP>) -> Result<Robj> {
    let mut pairs: Vec<(String, Robj)> = Vec::new();
    for c in calcs {
        // A `calc()` that calls no typed function holds an empty list, which
        // the loop skips by its length before an `Robj` protects it.
        let Some(fs) = list_member(c, "functions").filter(|&f| xlen(f) > 0) else {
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
    register_carried(&pairs)?;
    Ok(List::from_pairs(pairs).into())
}

/// Registers the record that each typed function of `pairs`, by qualified
/// name, carries, through R8's `register_records()`, where the session lacks
/// its declaration, as for a function from another session.
fn register_carried(pairs: &[(String, Robj)]) -> Result<()> {
    let docs = registry().snapshot();
    for (name, f) in pairs {
        let known = QualifiedName::parse(name)
            .ok()
            .is_some_and(|q| TypeLookup::function_of(&*docs, &q).is_some());
        if known {
            continue;
        }
        let record = f.get_attrib("r8_record");
        if let Some(record) = record.filter(|r| !r.is_null()) {
            let register = crate::rview::element(&crate::typed_calls::callers(), "register");
            if let Some(register) = register.as_function() {
                crate::rust_stored::unscoped(|| {
                    register.call(pairlist!(List::from_values([record])))
                })?;
            }
        }
    }
    Ok(())
}

/// The mode of the messages of a running call and its permissions, entered
/// for the call's length (`crate::conversion::r8_conversion_enter()`); the
/// state before returns as the call's frames return, also where they unwind.
struct Mode(std::os::raw::c_int);

impl Mode {
    /// The mode of a call at the verbosity `verbosity`, 0 adding no change to
    /// the call's message and any other every change, with the permissions
    /// `reorder_levels`, `round_to_microsecond`, and `convert_zones`.
    fn of_call(
        verbosity: i32,
        reorder_levels: bool,
        round_to_microsecond: bool,
        convert_zones: bool,
    ) -> Mode {
        let mode = if verbosity == 0 { 2 } else { 0 };
        Mode(crate::conversion::r8_conversion_enter(
            mode,
            reorder_levels.into(),
            round_to_microsecond.into(),
            convert_zones.into(),
            0,
            0,
        ))
    }

    /// The mode of a conversion to the types that a call names, within the
    /// call's: the changes that a permission argument asks for, as
    /// `r8to_raven(types = )` converts.
    fn explicit() -> Mode {
        Mode(crate::conversion::r8_conversion_enter(1, 0, 0, 0, 0, 0))
    }
}

impl Drop for Mode {
    fn drop(&mut self) {
        crate::conversion::r8_conversion_leave(self.0);
    }
}

/// The description of a dry run, `result`, the columns of the result
/// (`result_columns()`); `rows_after`, a double, or `NULL` where the rows are
/// unknown until the call runs; and `selections`.
fn dry_run_list(result: Robj, rows_after: Robj, selections: Robj) -> Robj {
    list!(
        result = result,
        rows_after = rows_after,
        selections = selections
    )
    .into()
}

/// The dry run of a call that gives the table `out` of `rows` rows from `x`
/// and computes no column: the columns of [`dry_run_columns()`].
fn dry_run_of(
    out: SEXP,
    source: impl Fn(usize, &str) -> Option<SEXP>,
    rows: u64,
) -> Result<std::result::Result<Robj, Robj>> {
    let result = dry_run_columns(out, source)?;
    Ok(Ok(dry_run_list(result, (rows as f64).into(), ().into())))
}

/// Each column of the table `out` that a dry run gives, with its type and the
/// name of the column of `x` it comes from, which `source` gives from its position
/// and its name in `out`, `None` for a column that keeps its name. The columns
/// `name` and `from` hold the strings of R's names, and `type` the core's notation
/// ([`type_notations`]).
fn dry_run_columns(out: SEXP, source: impl Fn(usize, &str) -> Option<SEXP>) -> Result<Robj> {
    let h = Held::of(out).map_err(fail)?;
    let (from, at) = (Strings::new(h.names.len()), |j| unsafe {
        STRING_ELT(h.names_of, j)
    });
    for (j, name) in h.names.iter().enumerate() {
        let s = source(j, name).unwrap_or_else(|| at(j as R_xlen_t));
        unsafe { SET_STRING_ELT(from.get(), j as R_xlen_t, s) };
    }
    let name = unsafe { Robj::from_sexp(Rf_duplicate(h.names_of)) };
    Ok(result_columns(
        name,
        from.into(),
        type_notations(&h)?,
        vec![false; h.names.len()],
    ))
}

/// The columns of the result of a dry run, for R's `changes_of()`: `name`;
/// `from`, the column of `x` that each comes from, `NA` for a new one; `type`;
/// and `replaced`, whether the values of each are new.
fn result_columns(name: Robj, from: Robj, ty: Robj, replaced: Vec<bool>) -> Robj {
    let pairs = [
        ("name", name),
        ("from", from),
        ("type", ty),
        ("replaced", replaced.into()),
    ];
    List::from_pairs(pairs).into()
}

/// A column that a call sets, as its dry run describes it: its position in the
/// table, `None` for a new column; its name; and its type in the core's
/// notation, `None` where it keeps its type.
type DryRunColumn<'a> = (Option<usize>, &'a str, Option<String>);

/// The columns of the result of a dry run ([`result_columns()`]) of a call that
/// keeps each column of `h` in its place, with `types` the notation of each
/// ([`notations`]), and sets the columns `set`, a new column after them in the
/// order of `set`. Each kept string is a CHARSXP of `h`'s names or of `types`.
fn held_result_columns(h: &Held, types: SEXP, set: &[DryRunColumn]) -> Robj {
    let n = h.names.len();
    let m = n + set.iter().filter(|c| c.0.is_none()).count();
    let (names, from, ty) = (Strings::new(m), Strings::new(m), Strings::new(m));
    let mut replaced = vec![false; m];
    let put = |v: &Strings, j: usize, s: SEXP| unsafe { SET_STRING_ELT(v.get(), j as R_xlen_t, s) };
    for j in 0..n {
        let s = unsafe { STRING_ELT(h.names_of, j as R_xlen_t) };
        put(&names, j, s);
        put(&from, j, s);
        put(&ty, j, unsafe { STRING_ELT(types, j as R_xlen_t) });
    }
    let mut k = n;
    for (at, name, t) in set {
        let j = at.unwrap_or(k);
        // Each CHARSXP is stored as it is made, before the next allocation.
        if let Some(t) = t {
            put(&ty, j, mkchar(t));
        }
        if at.is_none() {
            put(&names, j, mkchar(name));
            put(&from, j, unsafe { R_NaString });
            k += 1;
        }
        replaced[j] = true;
    }
    result_columns(names.into(), from.into(), ty.into(), replaced)
}

/// The strings of the character vector `x`; the empty string stands for a
/// missing one.
fn texts_of(x: SEXP) -> Vec<String> {
    strings(x)
        .into_iter()
        .map(|s| s.map(|s| s.into_owned()).unwrap_or_default())
        .collect()
}

/// The columns that the entries of a call over the columns of a table compute,
/// as the core expands them (`rules::calc::expand()`).
struct CallColumns {
    /// The columns' names.
    names: Vec<String>,
    /// The entry of each, from 0.
    entry: Vec<usize>,
    /// The expression of each, with each `each()` replaced by its column.
    logic: Vec<rtemis_r8::ir::Logic>,
    /// The column type of each column's `calc(type = )`, by its entry.
    types: Vec<Option<FieldType>>,
    /// The columns that each `each()` considers.
    selections: Vec<rtemis_r8::rules::calc::Selection>,
    /// The column that each column's `each()` stands for, `None` for an entry
    /// without `each()`.
    from: Vec<Option<String>>,
    /// The `convert_zones` of the call, `None` for a call without the
    /// argument: whether a column of date-times in another zone than its
    /// type's is computed in its own zone, which its storage converts.
    convert_zones: Option<bool>,
}

impl CallColumns {
    /// The types of the columns, as the computation takes them.
    fn stated(&self) -> rtemis_r8::rules::calc::StatedTypes<'_> {
        rtemis_r8::rules::calc::StatedTypes {
            types: &self.types,
            convert_zones: self.convert_zones,
            nan: NanMeaning::R,
        }
    }

    /// The columns of the entries `entries` of a call over the columns of the
    /// table value `x`, held as `h`, with the keys `keys`: each `each()`
    /// resolved against the table's columns and their base types, each
    /// expression expanded into one for each column of its selection, and each
    /// column named, after the entry, or, with `map`, after the column it
    /// reads, as `r8map()` names them. The refusal of an entry is an
    /// `r8_refused`.
    fn of_entries(
        x: SEXP,
        h: &Held,
        entries: &CalcEntries,
        keys: &[&str],
        map: bool,
    ) -> std::result::Result<CallColumns, Robj> {
        use rtemis_r8::rules::calc::{Entry, Naming, NotComputed};
        let entry_names = &entries.names;
        let mut logic = Vec::with_capacity(entries.exprs.len());
        for (i, e) in entries.exprs.iter().enumerate() {
            let e = match e {
                EntryExpr::Built(l) => {
                    logic.push(l.clone());
                    continue;
                }
                EntryExpr::R(e) => *e,
            };
            match crate::irde::from_r::<rtemis_r8::ir::Logic>(e) {
                Ok(l) => logic.push(l),
                Err(m) => {
                    let name = entry_names.get(i).filter(|n| !n.is_empty());
                    return Err(altered_refusal(name.map(String::as_str), &m.0, e));
                }
            }
        }
        let entries_of: Vec<Entry<'_>> = logic
            .iter()
            .enumerate()
            .map(|(i, expr)| Entry {
                name: entry_names
                    .get(i)
                    .map(String::as_str)
                    .filter(|n| !n.is_empty()),
                expr,
                names: entries.given.get(i).and_then(Option::as_deref),
            })
            .collect();
        let naming = if map {
            Naming::Columns
        } else {
            Naming::Entries
        };
        let expansion = match rtemis_r8::rules::calc::expand(
            RView::Whole(x),
            h.def(),
            keys,
            &entries_of,
            naming,
        ) {
            Ok(e) => e,
            Err(NotComputed::Entry { at, errors }) => {
                return Err(refusal(&rtemis_r8::diagnostic::tables::entry_problems(
                    entries_of[at].name,
                    entries_of[at].expr,
                    &errors,
                    &RSyntax,
                )));
            }
            Err(e) => return Err(not_computed_refusal(e, entry_names, false, false)),
        };
        let stated = &entries.stated;
        let mut out = CallColumns {
            names: Vec::with_capacity(expansion.columns.len()),
            entry: Vec::with_capacity(expansion.columns.len()),
            logic: Vec::with_capacity(expansion.columns.len()),
            types: Vec::with_capacity(expansion.columns.len()),
            selections: expansion.selections,
            from: Vec::with_capacity(expansion.columns.len()),
            convert_zones: None,
        };
        for c in expansion.columns {
            out.types.push(stated.get(c.entry).cloned().flatten());
            out.from.push(c.from);
            out.names.push(c.name);
            out.entry.push(c.entry);
            out.logic.push(c.expr);
        }
        Ok(out)
    }

    /// The columns' names, joined, for the label of a plan.
    fn label(&self) -> String {
        self.names.join(", ")
    }

    /// The members `names`, the columns' names; `entry`, the entry of each,
    /// from 1; and `selections`, `NULL` where no entry holds `each()`, or a
    /// list of the columns that each `each()` considers: `entry`, from 1,
    /// `each`, its text, `column`, `selected`, and `left_out`, the argument
    /// that leaves a column out or `"key"`, `NA` for a selected column.
    fn members(&self) -> [Robj; 3] {
        let names: Robj = self.names.clone().into();
        let entry: Robj = self
            .entry
            .iter()
            .map(|&e| e as i32 + 1)
            .collect::<Vec<i32>>()
            .into();
        let selections: Robj = if self.selections.is_empty() {
            ().into()
        } else {
            let (mut s_entry, mut s_each, mut s_column, mut s_selected, mut s_left) =
                (Vec::new(), Vec::new(), Vec::new(), Vec::new(), Vec::new());
            for s in &self.selections {
                let text =
                    rtemis_r8::rules::text::text_in(&s.each, &rtemis_r8::problem::r::RSyntax);
                for c in &s.columns {
                    s_entry.push(s.entry as i32 + 1);
                    s_each.push(text.clone());
                    s_column.push(c.column.clone());
                    s_selected.push(c.left_out.is_none());
                    s_left.push(c.left_out.map_or_else(Rstr::na, |w| Rstr::from(w.as_str())));
                }
            }
            list!(
                entry = s_entry,
                each = s_each,
                column = s_column,
                selected = s_selected,
                left_out = s_left.into_iter().collect::<Strings>()
            )
            .into()
        };
        [names, entry, selections]
    }
}

/// The list `r` with the members `members` added, keeping its class.
fn with_members(r: Robj, members: &[(&str, Robj)]) -> Robj {
    let Some(l) = r.as_list() else {
        return r;
    };
    let mut items: Vec<(String, Robj)> = l.iter().map(|(n, v)| (n.to_string(), v)).collect();
    for (n, v) in members {
        items.push((n.to_string(), v.clone()));
    }
    let class = r.class().map(|c| c.map(str::to_string).collect::<Vec<_>>());
    let mut out: Robj = List::from_pairs(items).into();
    if let Some(class) = class {
        let _ = out.set_class(class);
    }
    out
}

/// The type of each column `computed` over the table value `x`, held as `h`,
/// every row or, where `summary`, each group of rows, its unit, and whether it is sensitive: the
/// expressions are compiled against the types of the columns, and no cell is read
/// (`rules::calc::kinds()`). A computed column holds the type of its
/// `calc(type = )`, or else the default type of its kind, of a date-time in its
/// zone. `Err` holds the refusal of an expression.
fn calc_kinds(
    x: SEXP,
    h: &Held,
    computed: &CallColumns,
    summary: bool,
) -> std::result::Result<Vec<ComputedType>, Robj> {
    let refs: Vec<&rtemis_r8::ir::Logic> = computed.logic.iter().collect();
    rtemis_r8::rules::calc::kinds(
        RView::Whole(x),
        h.def(),
        &refs,
        computed.stated(),
        &*h.docs,
        summary,
    )
    .map_err(|e| not_computed_refusal(e, &computed.names, summary, false))
}

/// The columns of the table value `x`, each with its type, for the declaration
/// that the refusal of an R function in `calc()` suggests
/// (`rules::calc::column_types()`); `None` where `x` is no valid value of a
/// table. A column that an expression does not read is left out.
pub(crate) fn column_types(x: SEXP) -> Option<Vec<(String, FieldType)>> {
    let h = Held::from_value(x).ok()?;
    let columns = rtemis_r8::rules::calc::column_types(RView::Whole(x), h.def()).ok()?;
    Some(
        columns
            .into_iter()
            .filter_map(|(name, ty)| Some((name, ty?)))
            .collect(),
    )
}

/// What an `each()` selects among the columns of a table: the columns, each
/// by its position from 0, in selection order; the `each()` as R code; and
/// each column that it considers, with whether it selects the column and why.
struct EachColumns {
    selected: Vec<usize>,
    text: String,
    considered: Vec<rtemis_r8::rules::each::Considered>,
}

/// What the `each()` whose IR is `each`, the member `expr` of an `r8_each`,
/// selects among the columns of the table `h`, whose value is `x`, resolved by
/// the core against the table's columns and base types without reading a cell
/// (`rules::calc::selection()`); `Err` holds the refusal of a selection that
/// does not fit the table, of the code `selection_problems`.
fn each_columns(h: &Held, x: SEXP, each: SEXP) -> Result<std::result::Result<EachColumns, Robj>> {
    let call = match crate::irde::from_r::<rtemis_r8::ir::Logic>(each) {
        Ok(l) => l,
        Err(m) => return Err(Error::Other(m.0)),
    };
    use rtemis_r8::rules::calc::NotComputed;
    let (selected, considered) =
        match rtemis_r8::rules::calc::selection(RView::Whole(x), h.def(), &call) {
            Ok(s) => s,
            Err(NotComputed::Entry { errors, .. }) => {
                return Ok(Err(refusal(
                    &rtemis_r8::diagnostic::tables::selection_problems(&call, &errors, &RSyntax),
                )));
            }
            Err(e) => return Ok(Err(not_computed_refusal(e, &[], false, false))),
        };
    Ok(Ok(EachColumns {
        selected,
        text: rtemis_r8::rules::text::text_in(&call, &rtemis_r8::problem::r::RSyntax),
        considered,
    }))
}

/// The columns that the `each()` calls `each` consider, for the dry run, in the
/// order of the calls, each call the position from 1 of its entry in a list,
/// `None` outside one, its R code, and its columns: vectors `entry`, `NA`
/// outside a list; `each`, the call as R code; `column`; `selected`; and
/// `left_out`, why the call leaves the column out, `NA` for a selected one.
fn each_selections<'e>(
    each: impl IntoIterator<
        Item = (
            Option<usize>,
            &'e str,
            &'e [rtemis_r8::rules::each::Considered],
        ),
    >,
) -> Robj {
    let (mut entry, mut text, mut column) = (Vec::new(), Vec::new(), Vec::new());
    let (mut selected, mut left_out) = (Vec::new(), Vec::new());
    for (at, call, considered) in each {
        for c in considered {
            entry.push(at.map_or_else(Rint::na, |e| Rint::from(e as i32)));
            text.push(call);
            column.push(c.column.as_str());
            selected.push(c.left_out.is_none());
            left_out.push(c.left_out.map_or_else(Rstr::na, |w| Rstr::from(w.as_str())));
        }
    }
    list!(
        entry = entry,
        each = text,
        column = column,
        selected = selected,
        left_out = left_out.into_iter().collect::<Strings>()
    )
    .into()
}

/// The type of each vector of the list `columns` as a raven's extra column, as
/// `r8columns()` writes it; `NA` for a vector that is no column.
///
/// @param columns List: The vectors.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_column_types(columns: Robj) -> Robj {
    let l = unsafe { columns.get() };
    let n = if sexptype(l) == SEXPTYPE::VECSXP {
        xlen(l)
    } else {
        0
    };
    (0..n)
        .map(|i| {
            crate::rview::infer_column(unsafe { VECTOR_ELT(l, i as R_xlen_t) })
                .map_or_else(Rstr::na, |t| Rstr::from(notation(&t, &RSyntax)))
        })
        .collect::<Strings>()
        .into()
}

extendr_module! {
    mod table;
    use cells;
    use map;
    use column;
    use changes;
    use list;
    use join;
    use pivot;
    use reshape;
    fn r8_column_types;
    fn r8_table_new;
    fn r8_types_refusal;
    fn r8_table_convert;
    fn r8_is_column_type;
    fn r8_table_get;
    fn r8_table_facts;
    fn r8_columns_value;
    fn r8_table_schema;
    fn r8_table_sensitive;
    fn r8_table_rules;
    fn r8_table_to_raven;
    fn r8_raven_with_rules;
    fn r8_table_copy;
    fn r8_table_set_facts;
    fn r8_table_bind;
    fn r8_threads;
    fn r8_set_math;
    fn r8_list_plan;
    fn r8_plan_text;
    fn r8_plan_lines;
    fn r8_text_hash;
}
