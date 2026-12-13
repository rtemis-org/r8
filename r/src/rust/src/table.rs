//! Values of named tables: the columns of a value, its identity, and the
//! operations on its columns and its rows that keep a valid value valid.
//!
//! spec: R8/raven#values

use std::borrow::Cow;
use std::collections::{HashMap, HashSet};
use std::hint::select_unpredictable;

use crate::checks::{check_access, check_table_access, validate_field_access};
use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{
    DATAPTR_OR_NULL, INTEGER, INTEGER_ELT, INTEGER_GET_REGION, LOGICAL, LOGICAL_ELT,
    LOGICAL_GET_REGION, R_LevelsSymbol, R_NilValue, R_xlen_t, REAL, REAL_ELT, REAL_GET_REGION,
    Rf_allocVector, Rf_duplicate, Rf_protect, Rf_unprotect, SET_STRING_ELT, SET_VECTOR_ELT,
    SEXPTYPE, STRING_ELT, VECTOR_ELT,
};
use rtemis_r8::access::{Access, ColumnFacts};
use rtemis_r8::diagnostic::facts::{Takes, UnknownColumn, WrongKind};
use rtemis_r8::diagnostic::relations::{ColumnOf, Relation};
use rtemis_r8::diagnostic::rules_dropped::{Lacking, RulesDropped};
use rtemis_r8::diagnostic::tables::{
    Altered, ExpressionNoValue, IndexRefusal, Internal, ObjectAltered, Part as IndexPart,
    TableRefusal, Taking, expression_problems,
};
use rtemis_r8::diagnostic::{Diagnostic, Object, Received};
use rtemis_r8::index::IndexFault;
use rtemis_r8::ir::{ColumnDef, FieldDef, FieldType, RuleDef, TableDef, TypeDef};
use rtemis_r8::metadata::{
    Part as ColumnPart, TableMetadata, column_order, declared_facts, retarget, retarget_facts,
    unit_problem,
};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::name_index::NameIndex;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::progress::tick_block;
use rtemis_r8::rules::{Fault, NotChosen, RuleError, Shape, TypeLookup, choose_rows};
use rtemis_r8::settings::StringWrites;
use rtemis_r8::table::facts::{Fact, Facts};
use rtemis_r8::table::part::{number_rules, units_refusal};
use rtemis_r8::table::sort;
use rtemis_r8::validate::{Change, Options, ValueError};

use crate::diagnostic::received_of;
use crate::strings::Str;

use crate::construct::{atomic, character, factor, problems, with_cache};
use crate::declare::registry;
use crate::rview::{
    MAX_ROWS, RView, attr, compact_rows, inherits, is_null, list_member, list_rows, set_rows,
    sexptype, string_elt, strings, sym_names, xlen,
};

mod cells;
mod changes;
mod column;
mod each;
mod filter;
mod join;
mod list;
mod map;
mod pivot;
mod rename;
mod reshape;
mod set;
mod summarize;

pub(crate) use each::{DROP_EACH, SELECT_EACH};
pub(crate) use filter::FILTER;
pub(crate) use join::JOIN;
pub(crate) use map::MAP_COLUMNS;
pub(crate) use pivot::PIVOT;
pub(crate) use rename::{CLEAN_NAMES, RENAME};
pub(crate) use reshape::UNPIVOT;
pub(crate) use set::SET;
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
/// @return `NULL`; an error for another library.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_set_math(library: &str) -> Result<()> {
    let l = rtemis_r8::math::MathLibrary::parse(library).ok_or_else(|| {
        Error::Other(format!(
            "The option `r8.math` is \"platform\" or \"portable\"; \"{library}\" is not one."
        ))
    })?;
    set_math(l);
    Ok(())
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
/// spec: R8/raven#operations, R8/raven#tables-of-many-columns
pub(crate) struct NewColumns {
    holder: Robj,
    len: usize,
}

impl NewColumns {
    /// A holder of at most `n` columns.
    pub(crate) fn with_capacity(n: usize) -> Self {
        Self {
            holder: own(unsafe { Rf_allocVector(SEXPTYPE::VECSXP, n as R_xlen_t) }),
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
/// spec: R8/class-system#table-metadata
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
    // columns that it has. spec: R8/class-system#a-tables-own-rules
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
        let out = id.map(|id| {
            let id = Rf_protect(id);
            let x = own(crate::value::new(list, id));
            if xlen(list) == 0 && rows > 0 {
                set_rows(x.get(), rows);
            }
            Rf_unprotect(1);
            x
        });
        out.map_err(|(_, m)| fail(m))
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
/// type that `types` gives it by name, or that of its vector, and the facts of
/// `facts`, a named list by column or `NULL`; a fact `of` that names no column
/// of `fields` is dropped. In the order of `fields`.
/// spec: R8/class-system#table-metadata
pub(crate) fn draft_metadata(
    fields: SEXP,
    def: &TableDef,
    facts: SEXP,
    types: &mut HashMap<String, FieldType>,
) -> TableMetadata {
    let names = names_of(fields);
    // The names are read only for a fact `of`.
    let held = NameIndex::new(names.len());
    let mut facts = crate::rview::facts_by_name(facts);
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
    let order = column_order(def, names);
    // The new columns, each held as it is made until the list of the value
    // holds it, after the loop. spec: R8/raven#tables-of-many-columns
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
    let meta = if in_order { meta } else { meta.gather(&order) };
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
        None => stored.cloned().or_else(|| crate::rview::infer_column(col)),
    };
    let inner = match &ty {
        Some(FieldType::Option { inner, .. }) => Some(inner.as_ref()),
        other => other.as_ref(),
    };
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
/// keeps the type and the facts that `held` gives it. Every column is checked:
/// values that enter a table from R are not known to satisfy its type. A
/// factor column is the stored form of a value made under an earlier
/// declaration, whose levels are re-coded by label (`r8update()`). The value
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
    if !checked.errors.is_empty() {
        return Ok(Err(checked.errors));
    }
    let v = assemble(unsafe { draft.get() }, q, def, meta, false, lookup)?;
    Ok(Ok((v, checked.changes)))
}

/// A table value with the changes that its columns' stored forms make, or the
/// problems that refuse it.
pub(crate) type Outcome = std::result::Result<(Robj, Vec<Change>), Vec<ValueError>>;

/// A table value, its type, and the registry.
struct Held {
    /// The value.
    x: SEXP,
    q: QualifiedName,
    docs: std::sync::Arc<rtemis_r8::compiled::Snapshot>,
    /// The names of the columns, read from the strings of `x`, which the caller
    /// keeps protected for the call: a `Held` lives within one call.
    names: Vec<Cow<'static, str>>,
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
        if !matches!(docs.find(&q), Some(TypeDef::Table(_))) {
            return Err(NotHeld::Kind);
        }
        if !crate::value::current(id)
            && let Some(o) = crate::value::other(x)
        {
            return Err(NotHeld::Other(format!("the value was {}", o.message())));
        }
        let names_of = crate::value::names_of(id);
        let names: Vec<Cow<'static, str>> = (0..xlen(names_of))
            .map(|i| string_elt(names_of, i).unwrap_or_default())
            .collect();
        let columns = crate::value::fields(x);
        // A value's identity holds the metadata made with it, or none where no
        // column stores a type or a fact. spec: R8/class-system#table-metadata
        let meta = match crate::value::table_metadata_of(id) {
            Some(m) if m.len() == names.len() => Cow::Borrowed(m),
            None => Cow::Owned(TableMetadata::empty(names.len())),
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

    fn column(&self, i: usize) -> SEXP {
        unsafe { VECTOR_ELT(self.columns, i as R_xlen_t) }
    }
}

/// A value of the table `type_name` of the columns of `columns`, a named list of
/// vectors, or the problems of one. Each column that the type does not declare
/// takes the type that `types` gives it, or that of its vector, and stores it
/// where it differs from the default of its kind; its cells are checked against
/// it. The table's own rules are `rules`, which its rows satisfy, each read
/// against the columns of their types. The metadata is made once, here, from
/// the vectors, and the value holds it.
/// spec: R8/class-system#table-metadata
///
/// @param columns List: The columns by name.
/// @param type_name Character: The qualified type name.
/// @param own Logical: Copy each vector, for columns that a data.table holds.
/// @param facts List or `NULL`: The facts of the columns that the type does not
///   declare, by name: `unit`, `description`, `of`, and `source_name`.
/// @param types List or `NULL`: The column types of extra columns, by name, each
///   a column type (`r8_is_column_type()`).
/// @param rules List or `NULL`: The table's own rules, `rule()` values.
/// @return The value, or the problems.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_new(
    columns: Robj,
    type_name: crate::utf8::Utf8,
    own: bool,
    facts: Robj,
    types: Robj,
    rules: Robj,
) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { columns.get() }, || {
        let q = QualifiedName::parse(&type_name).map_err(|e| fail(e.to_string()))?;
        let given = given_types(unsafe { types.get() })?;
        table_new(
            unsafe { columns.get() },
            &q,
            own,
            unsafe { facts.get() },
            given,
            unsafe { rules.get() },
        )
    })
}

/// The column types of `types`, a named list or `NULL`, by the name of their
/// column.
/// The types of `types`, an argument of column types: a list without a class,
/// of field types each named once by a column; `None` for another object.
pub(crate) fn column_types_arg(types: SEXP) -> Option<HashMap<String, FieldType>> {
    if sexptype(types) != SEXPTYPE::VECSXP
        || unsafe { extendr_ffi::Rf_isObject(types) } != extendr_ffi::Rboolean::FALSE
    {
        return None;
    }
    let names = names_of(types);
    if names.len() != xlen(types) || names.iter().any(String::is_empty) {
        return None;
    }
    let mut out = HashMap::with_capacity(names.len());
    for (i, k) in names.into_iter().enumerate() {
        let ty = crate::fieldtype::field_type(unsafe { VECTOR_ELT(types, i as R_xlen_t) }).ok()?;
        if out.insert(k, ty).is_some() {
            return None;
        }
    }
    Some(out)
}

fn given_types(types: SEXP) -> Result<HashMap<String, FieldType>> {
    names_of(types)
        .into_iter()
        .enumerate()
        .map(|(i, k)| {
            let ty = crate::fieldtype::field_type(unsafe { VECTOR_ELT(types, i as R_xlen_t) })
                .map_err(|_| fail(format!("`types${k}` is no field type")))?;
            Ok((k, ty))
        })
        .collect()
}

/// A value of the table `q` of the columns of `columns`, a named list of
/// vectors, or the problems of one, as [`r8_table_new()`] makes it, with the
/// column types of extra columns `given` by name.
fn table_new(
    columns: SEXP,
    q: &QualifiedName,
    own: bool,
    facts: SEXP,
    mut given: HashMap<String, FieldType>,
    rules: SEXP,
) -> Result<Robj> {
    let docs = registry().snapshot();
    let Some(TypeDef::Table(def)) = docs.find(q) else {
        return problems(&[ValueError {
            code: "type_unregistered",
            message: format!("`{q}` is not registered"),
            ..Default::default()
        }]);
    };
    let typed = missing_columns(columns, &given);
    let xs = typed.as_ref().map_or(columns, |t| unsafe { t.get() });
    let own_rules = crate::reader::rules(rules, "/rules").map_err(|p| fail(p.message))?;
    let meta = draft_metadata(xs, def, facts, &mut given).with_rules(own_rules);
    let options = rtemis_r8::validate::Options {
        types_given: true,
        ..crate::conversion::options()
    };
    let checked = with_cache(|cache| {
        check_access(RView::Draft(xs, "", Some(&meta)), q, &*docs, cache, options)
    });
    if !checked.errors.is_empty() {
        return problems(&checked.errors);
    }
    let out = assemble(xs, q, def, meta, own, &*docs)?;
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
/// spec: R8/class-system#conversion-to-a-table-type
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
        return problems(&[ValueError {
            code: "type_unregistered",
            message: format!("`{q}` is not registered"),
            ..Default::default()
        }]);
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
    let units = (0..names.len()).map(|i| (names[i], unit_at(h, &index, i)));
    if let Some(r) = units_refusal(units, &def.columns, q, |i| Taking::Converted {
        declared: declared(i).is_some(),
    }) {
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
                    RView::Draft(unsafe { draft.get() }, "", Some(&p.meta)),
                    &p.declared,
                    true, // open
                    &p.rules,
                    &*h.docs,
                    cache,
                    options,
                )
            });
            for e in &mut found.errors {
                e.rule_index = e.rule_index.map(|k| p.places.get(k).copied().unwrap_or(k));
            }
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
    let stored = |i: usize| c.part.as_ref().is_none_or(|p| p.cells[i]);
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

/// The unit of the column of the table value `h` at position `k`: that of its
/// declaration in the type of `h`, or the fact that the table holds.
fn unit_at<'h>(h: &'h Held, declared: &NameIndex, k: usize) -> Option<&'h str> {
    let columns = &h.def().columns;
    match declared
        .find(&h.names[k], |j| columns[j].name.as_str())
        .first()
    {
        Some(j) => columns[j].unit.as_deref(),
        None => h.meta.facts(k).and_then(|f| f.unit.as_deref()),
    }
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
                unit_at(&h, &declared, k)?.to_string(),
            ))
        })
        .collect()
}

/// The problems of the columns of the table value `x` whose units differ from
/// those that the table type `ty` declares, each at its column; none for
/// another object or another type. spec: R8/raven#operations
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
/// type in `given` is an option of a scalar type in the stored form of that
/// type, or `None` where no column is: R's logical `NA` is the missing value of
/// every atomic type, which a column of no other value holds as a logical
/// vector, as `read.csv()` reads an empty column. spec: R8/class-system#values-in-r
fn missing_columns(columns: SEXP, given: &HashMap<String, FieldType>) -> Option<Robj> {
    let mut out: Option<Robj> = None;
    for (i, k) in names_of(columns).iter().enumerate() {
        let col = unsafe { VECTOR_ELT(columns, i as R_xlen_t) };
        let Some(FieldType::Option { inner, .. }) = given.get(k) else {
            continue;
        };
        if !inner.is_scalar() || !crate::rview::all_missing_logical(col) {
            continue;
        }
        let Some(typed) = crate::construct::atomic(col, inner, true) else {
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

/// Whether `type` is a column type: a scalar, a factor, or `type_option()` of
/// one, that passes the checks of a field's type
/// (`rtemis_r8::ir::check_column_type()`).
///
/// @param type Any object.
/// @return Logical.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_is_column_type(r#type: Robj) -> bool {
    crate::fieldtype::field_type(unsafe { r#type.get() })
        .is_ok_and(|t| rtemis_r8::ir::check_column_type(&t).is_empty())
}

/// The part of the metadata of a value of the table `def` made from `h`, whose
/// declaration is `from`, that the column of `h` at position `i` takes, named
/// `name` in that value: a column that `def` declares stores nothing; a column
/// that `from` does not declare keeps its type and its facts; a column that
/// `from` declares and `def` does not, the column of a raven made from a
/// value of a named type, stores its declared type, its constraints included,
/// with the unit and the description of its declaration.
/// spec: R8/class-system#table-metadata
fn part_of(h: &Held, from: &TableDef, i: usize, name: &str, def: &TableDef) -> ColumnPart {
    if def.columns.iter().any(|c| c.name.as_str() == name) {
        return ColumnPart::new(None, ColumnFacts::default());
    }
    match from
        .columns
        .iter()
        .find(|c| *c.name.as_str() == *h.names[i])
    {
        Some(c) => ColumnPart::new(Some(c.ty.clone()), declared_facts(c)),
        None => ColumnPart::At(i),
    }
}

/// The value of the columns of `h` at `at`, 0-based, of `rows` rows, whose
/// vectors `columns` gives by their place in `at`: of the type of `h` when they
/// hold its required columns (`satisfies()`), and otherwise a raven, which keeps the declared types of the
/// columns of a named type and the rules of the type whose columns remain.
/// Where `note` names the function of the user's call, such as `R8::select`,
/// the rules that the result leaves and a raven's type change are noted for
/// the call's messages (`rules_dropped`, `type_changed`).
/// spec: R8/class-system#a-tables-own-rules
fn with_columns(
    h: &Held,
    at: &[usize],
    rows: u64,
    columns: &dyn Fn(usize) -> SEXP,
    note: Option<&str>,
) -> Result<Robj> {
    // Every column, in its place: the type, the order, and the facts of `x`
    // hold, and the value shares the identity of `x` where it is of the
    // registered declaration.
    let every =
        !at.is_empty() && at.len() == h.names.len() && at.iter().enumerate().all(|(i, &k)| i == k);
    if every && crate::value::is_of_registered_declaration(h.id, &h.q, &*h.docs) {
        let cols: Vec<SEXP> = (0..at.len()).map(columns).collect();
        return Ok(unsafe {
            let list = Rf_protect(list_of(&cols));
            let x = own(crate::value::new(list, h.id));
            Rf_unprotect(1);
            x
        });
    }
    // The type, the order, the metadata, and the rules of the columns kept
    // (`rtemis_r8::metadata::select`).
    let names: Vec<&str> = h.names.iter().map(|n| n.as_ref()).collect();
    let from = h.def();
    let q = raven();
    let raven_def = match h.docs.find(&q) {
        Some(TypeDef::Table(t)) => Some(t),
        _ => None,
    };
    let s = rtemis_r8::metadata::select(from, raven_def.unwrap_or(from), &names, &h.meta, at);
    let q = match (s.keeps_type, raven_def) {
        (true, _) => h.q.clone(),
        (false, Some(_)) => q,
        (false, None) => return Err(fail("`R8::Raven` is not registered")),
    };
    if let Some(f) = note
        && !s.dropped.is_empty()
    {
        // A rule over a column that the selection removed reads a column that
        // the result lacks; one over an optional column that `x` lacked, a
        // column that the table lacks.
        let input = |c: &str| names.contains(&c);
        crate::conversion::note_rules(RulesDropped::of_selection(f, &s.rules, s.dropped, &input));
    }
    // A result without a required column of the type of `x` is a raven, which
    // a message states (`type_changed`). spec: R8/raven#operations
    if let Some(f) = note
        && !s.keeps_type
    {
        let kept = |c: &str| at.iter().any(|&k| names[k] == c);
        if let Some(t) = rtemis_r8::diagnostic::types::TypeChanged::of_selection(
            f,
            from,
            &h.q.to_string(),
            &kept,
        ) {
            crate::conversion::note_type_changed(t);
        }
    }
    let list: Vec<SEXP> = s.order.iter().map(|&k| columns(k)).collect();
    unsafe {
        // The names are the strings of `x`.
        let strings = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, s.order.len() as R_xlen_t));
        for (i, &k) in s.order.iter().enumerate() {
            SET_STRING_ELT(
                strings,
                i as R_xlen_t,
                STRING_ELT(h.names_of, at[k] as R_xlen_t),
            );
        }
        let out = value_of(&q, &list, strings, s.meta, &*h.docs, rows);
        Rf_unprotect(1);
        out
    }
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

/// The 0-based positions of the columns that `j` asks for, each once: names
/// (`rtemis_r8::index::by_name()`), or positions as [`positions`] reads them.
fn column_positions<S: AsRef<str>>(j: SEXP, names: &[S]) -> Asked {
    use rtemis_r8::index::Positions;
    if sexptype(j) != SEXPTYPE::STRSXP {
        let at = match sexptype(j) {
            SEXPTYPE::LGLSXP => {
                let v = ints(j);
                rtemis_r8::index::positions_once(
                    Positions::Logical {
                        values: &v,
                        missing: i32::MIN,
                    },
                    names,
                )
            }
            SEXPTYPE::INTSXP if !inherits(j, "factor") => {
                let v = ints(j);
                rtemis_r8::index::positions_once(
                    Positions::Integers {
                        values: &v,
                        missing: i32::MIN,
                    },
                    names,
                )
            }
            SEXPTYPE::REALSXP => {
                let v = doubles(j);
                rtemis_r8::index::positions_once(Positions::Doubles(&v), names)
            }
            _ => return Err(NotAsked::Kind),
        };
        return Ok(at?);
    }
    let asked: Vec<Option<Cow<'_, str>>> = (0..xlen(j)).map(|i| string_elt(j, i)).collect();
    let refs: Vec<Option<&str>> = asked.iter().map(|a| a.as_deref()).collect();
    Ok(rtemis_r8::index::by_name(&refs, names)?)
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
                IndexPart::Row => Takes::RowIndex,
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
    refusal(&Diagnostic::refusal(
        &ObjectAltered {
            object: Altered::Calc(column.map(str::to_string)),
            why: why.to_string(),
            received: received_of(x),
        },
        &RSyntax,
    ))
}

/// The 0-based positions of the rows of the table value `x` where the rule
/// `rule`, a list of one `rule()`, is true.
fn choose(h: &Held, x: SEXP, rule: SEXP) -> Asked {
    let s = RSyntax;
    let one = xlen(rule) == 1 && inherits(unsafe { VECTOR_ELT(rule, 0) }, "r8_rule");
    if !one {
        return Err(NotAsked::Kind);
    }
    let rules = crate::reader::rules(rule, "/rules").map_err(|e| {
        NotAsked::Record(Box::new(Diagnostic::refusal(
            &ObjectAltered {
                object: Altered::Rule,
                why: e.message,
                received: received_of(unsafe { VECTOR_ELT(rule, 0) }),
            },
            &s,
        )))
    })?;
    let [rule] = rules.as_slice() else {
        return Err(NotAsked::Kind);
    };
    if rule.when.is_some() {
        let e = RuleError::new(
            "rule_when",
            "/when",
            Fault::wrong(
                Shape::Form,
                "a rule that chooses rows",
                "is",
                "one condition, without `when`",
            )
            .hint("join the parts with `&&`"),
        );
        return Err(NotAsked::Record(Box::new(expression_problems(
            &[(None, vec![e])],
            &s,
        ))));
    }
    let found = choose_rows(RView::Whole(x), h.def(), &rule.invariant, &*h.docs);
    found.map_err(|e| {
        NotAsked::Record(Box::new(match e {
            NotChosen::Rule(errors) => expression_problems(&[(None, in_r(errors))], &s),
            NotChosen::Row(e) => Diagnostic::refusal(
                &ExpressionNoValue {
                    name: None,
                    groups: false,
                    first: (e.row + 1).to_string(),
                    count: e.count as u64,
                    cause: e.cause,
                    no_rows: false,
                },
                &s,
            ),
            NotChosen::Table(m) => Internal {
                check: "the rows of the table".to_string(),
            }
            .record(&m, &s),
        }))
    })
}

/// The elements between two ticks of a walk.
const WALK: usize = 1 << 14;

/// The cells that a second thread takes part in gathering from.
const CELLS_FOR_THREADS: usize = 1 << 20;

/// A column of numbers to gather: its elements, and the new vector's.
#[derive(Clone, Copy)]
enum Numbers {
    Doubles(*const f64, *mut f64),
    Integers(*const i32, *mut i32),
}

// SAFETY: a thread reads elements that no thread writes, and writes a vector that
// no other thread has.
unsafe impl Send for Numbers {}
unsafe impl Sync for Numbers {}

impl Numbers {
    /// # Safety
    ///
    /// The positions lie within the column, and the new vector has one element
    /// for each.
    unsafe fn gather(self, at: &[u32]) {
        unsafe {
            for (b, part) in at.chunks(WALK).enumerate() {
                tick_block();
                let lo = b * WALK;
                match self {
                    Numbers::Doubles(from, to) => take(from, out(to, lo, part.len()), part),
                    Numbers::Integers(from, to) => take(from, out(to, lo, part.len()), part),
                }
            }
        }
    }

    /// [`Numbers::gather`], with the element of `none` at the position
    /// [`NONE`](rtemis_r8::table::join::NONE) ([`take_filled`]).
    ///
    /// # Safety
    ///
    /// As [`Numbers::gather`], for every position other than `NONE`; the
    /// column holds one element at least.
    unsafe fn gather_filled(self, at: &[u32], none: Absent) {
        let (na, na_int) = (none.double, none.integer);
        unsafe {
            for (b, part) in at.chunks(WALK).enumerate() {
                tick_block();
                let lo = b * WALK;
                match self {
                    Numbers::Doubles(from, to) => {
                        take_filled(from, out(to, lo, part.len()), part, na)
                    }
                    Numbers::Integers(from, to) => {
                        take_filled(from, out(to, lo, part.len()), part, na_int)
                    }
                }
            }
        }
    }
}

/// The `n` elements of the new vector `to` from its element `lo`.
///
/// # Safety
///
/// The vector holds `lo + n` elements, and no other reference to them is live.
unsafe fn out<'a, T>(to: *mut T, lo: usize, n: usize) -> &'a mut [T] {
    unsafe { std::slice::from_raw_parts_mut(to.add(lo), n) }
}

/// Writes the element of `from` at `at[i]` into `to[i]`, eight elements a
/// step: LLVM compiles the step to paired loads of the positions and eight
/// loads and stores without a branch, where it compiles a loop of one element
/// a step to one element an iteration.
///
/// # Safety
///
/// The positions lie within `from`, and `to` is as long as `at`.
#[inline(always)]
unsafe fn take<T: Copy>(from: *const T, to: &mut [T], at: &[u32]) {
    let (steps, rest) = at.as_chunks::<8>();
    let (outs, out_rest) = to.as_chunks_mut::<8>();
    for (o, a) in outs.iter_mut().zip(steps) {
        for j in 0..8 {
            o[j] = unsafe { *from.add(a[j] as usize) };
        }
    }
    for (o, &k) in out_rest.iter_mut().zip(rest) {
        *o = unsafe { *from.add(k as usize) };
    }
}

/// [`take`], with `na` at the position [`NONE`](rtemis_r8::table::join::NONE).
/// Each element is a select of the element read at the position, or at 0 for
/// `NONE`, and `na`, through [`select_unpredictable`]: where the rows that
/// match none fall at random, as in a join of which half of the rows match, a
/// branch mispredicts on half of them, and LLVM compiles a plain `if` of this
/// loop to a branch.
///
/// # Safety
///
/// As [`take`], for every position other than `NONE`; `from` holds one
/// element at least.
#[inline(always)]
unsafe fn take_filled<T: Copy>(from: *const T, to: &mut [T], at: &[u32], na: T) {
    use rtemis_r8::table::join::NONE;
    let one = |k: u32| {
        let none = k == NONE;
        let v = unsafe { *from.add(select_unpredictable(none, 0, k as usize)) };
        select_unpredictable(none, na, v)
    };
    let (steps, rest) = at.as_chunks::<8>();
    let (outs, out_rest) = to.as_chunks_mut::<8>();
    for (o, a) in outs.iter_mut().zip(steps) {
        for j in 0..8 {
            o[j] = one(a[j]);
        }
    }
    for (o, &k) in out_rest.iter_mut().zip(rest) {
        *o = one(k);
    }
}

/// The element that a position [`NONE`](rtemis_r8::table::join::NONE) of a
/// gathered column takes, in each storage of numbers and of texts: R's
/// missing element ([`Absent::missing`]), or the one element of a vector
/// ([`Absent::of`]).
#[derive(Clone, Copy)]
pub(crate) struct Absent {
    double: f64,
    integer: i32,
    string: Str,
}

impl Absent {
    /// R's missing element.
    pub(crate) fn missing() -> Absent {
        Absent {
            double: f64::from_bits(rtemis_r8::abi::NA_DOUBLE_BITS),
            integer: i32::MIN,
            string: crate::strings::na(),
        }
    }

    /// The first element of `x`, a vector of numbers or of texts of one
    /// element at least, in its storage, and R's missing element in the
    /// others.
    pub(crate) fn of(x: SEXP) -> Absent {
        let mut a = Absent::missing();
        if xlen(x) == 0 {
            return a;
        }
        unsafe {
            match sexptype(x) {
                SEXPTYPE::REALSXP => a.double = REAL_ELT(x, 0),
                SEXPTYPE::INTSXP => a.integer = INTEGER_ELT(x, 0),
                SEXPTYPE::LGLSXP => a.integer = LOGICAL_ELT(x, 0),
                SEXPTYPE::STRSXP => a.string = Str(STRING_ELT(x, 0)),
                _ => {}
            }
        }
        a
    }
}

/// Writes the element of `none` at each of the `m` elements of `v`, a new
/// vector of type `t`; `false`, writing nothing, for a type of no such element
/// here.
///
/// # Safety
///
/// `v` is a new vector of type `t` and length `m`.
unsafe fn fill_missing(v: SEXP, t: SEXPTYPE, m: usize, none: Absent) -> bool {
    unsafe {
        match t {
            SEXPTYPE::REALSXP => std::slice::from_raw_parts_mut(REAL(v), m).fill(none.double),
            SEXPTYPE::INTSXP => std::slice::from_raw_parts_mut(INTEGER(v), m).fill(none.integer),
            SEXPTYPE::LGLSXP => std::slice::from_raw_parts_mut(LOGICAL(v), m).fill(none.integer),
            SEXPTYPE::STRSXP => {
                for i in 0..m {
                    SET_STRING_ELT(v, i as R_xlen_t, none.string.0);
                }
            }
            _ => return false,
        }
    }
    true
}

/// The runs of consecutive positions at least this long are read from an ALTREP
/// vector of numbers as one region.
const REGION_RUN: usize = 8;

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

/// The elements `at` of `x`, an ALTREP vector of numbers (`t`), which R does not
/// hold as an array, written into `v`: each run of at least [`REGION_RUN`]
/// consecutive positions through one call of `*_GET_REGION()`, which the
/// vector's class answers without materializing it (a compact sequence computes
/// its elements), and the other positions element by element; a position
/// [`NONE`](rtemis_r8::table::join::NONE) takes the element of `none`.
///
/// # Safety
///
/// On R's main thread; `v` has one element of type `t` for each position, and
/// every position lies within `x`.
unsafe fn gather_regions(x: SEXP, v: SEXP, t: SEXPTYPE, at: &[u32], none: Absent) {
    use rtemis_r8::table::join::NONE;
    let mut i = 0usize;
    let mut since_tick = 0usize;
    while i < at.len() {
        let mut j = i + 1;
        while j < at.len() && at[j - 1] != NONE && at[j] == at[j - 1] + 1 {
            j += 1;
        }
        let (start, len) = (at[i] as R_xlen_t, j - i);
        unsafe {
            if len >= REGION_RUN {
                copy_region(x, v, t, start, len, i);
            } else {
                for (k, &p) in at.iter().enumerate().take(j).skip(i) {
                    if p == NONE {
                        match t {
                            SEXPTYPE::REALSXP => *REAL(v).add(k) = none.double,
                            SEXPTYPE::INTSXP => *INTEGER(v).add(k) = none.integer,
                            _ => *LOGICAL(v).add(k) = none.integer,
                        }
                        continue;
                    }
                    let p = p as R_xlen_t;
                    match t {
                        SEXPTYPE::REALSXP => *REAL(v).add(k) = REAL_ELT(x, p),
                        SEXPTYPE::INTSXP => *INTEGER(v).add(k) = INTEGER_ELT(x, p),
                        _ => *LOGICAL(v).add(k) = LOGICAL_ELT(x, p),
                    }
                }
            }
        }
        since_tick += len;
        if since_tick >= 1024 {
            tick_block();
            since_tick = 0;
        }
        i = j;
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

/// A list of the elements `at` of each vector of `columns`, with its attributes.
/// The positions lie within the vectors. Every new vector is allocated first; the
/// columns of numbers that R holds as arrays are then gathered by the call's
/// threads, when they are many, while R's thread copies the character vectors
/// in the form `writes` (`crate::strings`).
fn gather(columns: &[SEXP], at: &[u32], writes: StringWrites) -> Robj {
    gather_at(columns, at, false, writes)
}

/// [`gather`], where `at` may hold [`NONE`](rtemis_r8::table::join::NONE)
/// where `filled`, whose element is R's missing element of each vector: the
/// rows of a join that a table fills. spec: R8/joins#the-result
fn gather_at(columns: &[SEXP], at: &[u32], filled: bool, writes: StringWrites) -> Robj {
    let takes: Vec<Take<'_>> = columns
        .iter()
        .map(|&from| Take {
            from,
            at: At::Rows(at),
            filled,
            none: Absent::missing(),
        })
        .collect();
    gather_takes(&takes, writes)
}

/// A column to gather: the vector `from`, the positions `at` within it, which
/// hold [`NONE`](rtemis_r8::table::join::NONE) only where `filled`, and the
/// element `none` that a position `NONE` takes.
pub(crate) struct Take<'a> {
    pub(crate) from: SEXP,
    pub(crate) at: At<'a>,
    pub(crate) filled: bool,
    pub(crate) none: Absent,
}

/// The positions of a column to gather.
#[derive(Clone, Copy)]
pub(crate) enum At<'a> {
    /// The positions, which the call holds.
    Rows(&'a [u32]),
    /// The positions of the name `.1` of the pivot `.0`
    /// (`Pivoted::positions()`): a slice of the pivot's index of every cell,
    /// or the positions that the core writes into a buffer of the thread that
    /// gathers the column, so that a pivot that places the rows by name holds
    /// the positions of one name on each thread at a time.
    Name(&'a rtemis_r8::table::reshape::pivot::Pivoted, usize),
}

impl At<'_> {
    /// The number of positions.
    fn len(&self) -> usize {
        match self {
            At::Rows(at) => at.len(),
            At::Name(p, _) => p.rows,
        }
    }

    /// `f` of the positions: those that the call holds, or the name's, which
    /// the core may write into `buf`.
    fn with<R>(&self, buf: &mut Vec<u32>, f: impl FnOnce(&[u32]) -> R) -> R {
        match *self {
            At::Rows(at) => f(at),
            At::Name(p, j) => f(p.positions(j, buf)),
        }
    }
}

/// A list of the elements of each column of `takes`, at its positions, with
/// the attributes of its vector. Every new vector is allocated first; the
/// columns of numbers that R holds as arrays are then gathered by the call's
/// threads, when they are many, while R's thread copies the character vectors
/// in the form `writes` (`crate::strings`). The columns of a join share one
/// set of positions; the new columns of a pivot each take the positions of
/// their name. spec: R8/joins#the-result, R8/reshape#the-wide-form
pub(crate) fn gather_takes(takes: &[Take<'_>], writes: StringWrites) -> Robj {
    use rtemis_r8::table::join::NONE;
    let mut out = NewColumns::with_capacity(takes.len());
    // The columns of numbers held as arrays: their cells, positions, and
    // elements of `NONE`, which the call's threads read.
    let mut numbers: Vec<(Numbers, At<'_>, bool, Absent)> = Vec::new();
    // The buffer of the positions of a pivot's name on R's thread.
    let mut buf: Vec<u32> = Vec::new();
    // Character vectors held in memory: their strings, the new vectors, and
    // their columns.
    let mut texts: Vec<(&[Str], SEXP, &Take<'_>)> = Vec::new();
    let mut cells = 0usize;
    for take in takes {
        let (x, at) = (take.from, take.at);
        let m = at.len();
        let t = sexptype(x);
        unsafe {
            let v = out.alloc(t, m);
            // A column of no rows, of a table that a join fills, gives the
            // element of `none` at every position, each of which is `NONE`.
            if take.filled && crate::rview::xlen(x) == 0 && fill_missing(v, t, m, take.none) {
                SHALLOW_DUPLICATE_ATTRIB(v, x);
                continue;
            }
            let p = if t == SEXPTYPE::STRSXP {
                std::ptr::null()
            } else {
                DATAPTR_OR_NULL(x)
            };
            match t {
                SEXPTYPE::REALSXP if !p.is_null() => {
                    numbers.push((
                        Numbers::Doubles(p.cast(), REAL(v)),
                        at,
                        take.filled,
                        take.none,
                    ));
                    cells += m;
                }
                SEXPTYPE::INTSXP if !p.is_null() => {
                    numbers.push((
                        Numbers::Integers(p.cast(), INTEGER(v)),
                        at,
                        take.filled,
                        take.none,
                    ));
                    cells += m;
                }
                SEXPTYPE::LGLSXP if !p.is_null() => {
                    numbers.push((
                        Numbers::Integers(p.cast(), LOGICAL(v)),
                        at,
                        take.filled,
                        take.none,
                    ));
                    cells += m;
                }
                // An ALTREP character vector, whose array would materialize, is
                // read element by element below.
                SEXPTYPE::STRSXP if extendr_ffi::ALTREP(x) == 0 => {
                    texts.push((crate::strings::held(x).unwrap_or_default(), v, take));
                }
                SEXPTYPE::REALSXP | SEXPTYPE::INTSXP | SEXPTYPE::LGLSXP => {
                    at.with(&mut buf, |at| gather_regions(x, v, t, at, take.none));
                }
                _ => {
                    if m > 0 {
                        crate::strings::count(StringWrites::Api);
                    }
                    at.with(&mut buf, |at| {
                        for (c, chunk) in at.chunks(1024).enumerate() {
                            tick_block();
                            for (j, &k) in chunk.iter().enumerate() {
                                let i = (c * 1024 + j) as R_xlen_t;
                                let e = if k == NONE {
                                    take.none.string.0
                                } else {
                                    STRING_ELT(x, k as R_xlen_t)
                                };
                                SET_STRING_ELT(v, i, e);
                            }
                        }
                    });
                }
            }
            SHALLOW_DUPLICATE_ATTRIB(v, x);
        }
    }
    let gather_numbers = |ns: &[(Numbers, At<'_>, bool, Absent)]| {
        // The buffer of the positions of a pivot's name on this thread.
        let mut buf: Vec<u32> = Vec::new();
        ns.iter().for_each(|&(n, at, filled, none)| {
            at.with(&mut buf, |at| unsafe {
                if filled {
                    n.gather_filled(at, none)
                } else {
                    n.gather(at)
                }
            })
        })
    };
    // A call counts and notes the columns of texts where it writes a string.
    let copy_texts = || {
        for &(from, v, take) in &texts {
            if take.at.len() == 0 {
                continue;
            }
            take.at.with(&mut buf, |at| {
                copy_text(from, v, at, take.none.string, writes)
            });
        }
    };
    beside_r(
        &numbers,
        cells,
        !texts.is_empty(),
        gather_numbers,
        copy_texts,
    );
    out.into_list()
}

/// Copies the strings of `from` at the positions `at` into the new character
/// vector `v`, `na` at a position [`NONE`](rtemis_r8::table::join::NONE), in
/// the form `writes`; the call counts and notes the column.
fn copy_text(from: &[Str], v: SEXP, at: &[u32], na: Str, writes: StringWrites) {
    use rtemis_r8::table::join::NONE;
    crate::strings::count(writes);
    if writes == StringWrites::Direct {
        // SAFETY: `v` is a new vector of this call, and every string stored
        // an element of an input column, `NA_STRING`, or the element of an
        // argument.
        let to = unsafe { crate::strings::stores(v) };
        for (chunk, part) in at.chunks(WALK).zip(to.chunks_mut(WALK)) {
            tick_block();
            // A select, as in `Numbers::gather_filled()`; `from` holds one
            // string at least.
            for (o, &k) in part.iter_mut().zip(chunk) {
                let none = k == NONE;
                let e = from[select_unpredictable(none, 0, k as usize)];
                *o = select_unpredictable(none, na, e);
            }
        }
        return;
    }
    for (c, chunk) in at.chunks(1024).enumerate() {
        tick_block();
        for (j, &k) in chunk.iter().enumerate() {
            let e = if k == NONE { na } else { from[k as usize] };
            unsafe { SET_STRING_ELT(v, (c * 1024 + j) as R_xlen_t, e.0) };
        }
    }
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
/// @return The value, or an object of class `r8_refused` or `r8_problems`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_get(x: Robj, i: Robj, j: Robj, threads: i32, args: Robj) -> Result<Robj> {
    let names = strings(unsafe { args.get() });
    let arg = |k: usize| {
        names.get(k).cloned().flatten().map_or_else(
            || if k == 0 { "i" } else { "j" }.to_string(),
            Cow::into_owned,
        )
    };
    let (rows_arg, columns_arg) = (arg(0), arg(1));
    let (x, i, j) = unsafe { (x.get(), i.get(), j.get()) };
    // The user's index of columns, `x[j]` and `x[i, j]`, notes the rules that
    // its result leaves; the selections of R8's own functions note none.
    let note = matches!(columns_arg.as_str(), "i" | "j").then_some("base::[");
    table_get(x, i, j, &rows_arg, &columns_arg, note, threads)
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
    rows_arg: &str,
    columns_arg: &str,
    note: Option<&str>,
    threads: i32,
) -> Result<Robj> {
    crate::interrupt::interruptible(x, || {
        with_threads(threads, || {
            let h = match Held::from_value(x) {
                Ok(h) => h,
                Err(e) => return Ok(not_held_refusal(e, x)),
            };
            let cols: Vec<usize> = if is_null(js) {
                (0..h.names.len()).collect()
            } else {
                match column_positions(js, &h.names) {
                    Ok(at) => at.into_iter().map(|p| p as usize).collect(),
                    Err(e) => {
                        return Ok(not_asked_refusal(
                            e,
                            columns_arg,
                            IndexPart::Column,
                            &h.names,
                            h.names.len(),
                            js,
                        ));
                    }
                }
            };
            let n = h.rows as usize;
            if is_null(is) {
                return with_columns(&h, &cols, h.rows, &|i| h.column(cols[i]), note);
            }
            let by_rule = sexptype(is) == SEXPTYPE::VECSXP;
            let asked = if by_rule {
                choose(&h, x, is)
            } else {
                positions(is, n)
            };
            let at = match asked {
                Ok(at) => at,
                Err(e) => {
                    let none: [&str; 0] = [];
                    return Ok(not_asked_refusal(e, rows_arg, IndexPart::Row, &none, n, is));
                }
            };
            // A row asked for twice repeats the values of a unique column,
            // which the check of the result's unique columns words.
            let unique = h
                .def()
                .columns
                .iter()
                .any(|c| c.unique && cols.iter().any(|&k| h.names[k] == c.name.as_str()));
            let repeats = unique && !by_rule && {
                let mut seen = vec![false; n];
                at.iter()
                    .any(|&r| std::mem::replace(&mut seen[r as usize], true))
            };
            let from: Vec<SEXP> = cols.iter().map(|&k| h.column(k)).collect();
            let writes = match crate::strings::writes_for(from.iter().copied())? {
                Ok(w) => w,
                Err(refused) => return Ok(refused),
            };
            let rows = gather(&from, &at, writes);
            if repeats {
                let names: Vec<&str> = cols.iter().map(|&k| &*h.names[k]).collect();
                let columns: Vec<SEXP> = (0..cols.len())
                    .map(|i| unsafe { VECTOR_ELT(rows.get(), i as R_xlen_t) })
                    .collect();
                if let Some(refused) =
                    unique_problems(h.def(), &columns, &names, at.len() as u64, &h.docs)
                {
                    return refused;
                }
            }
            with_columns(
                &h,
                &cols,
                at.len() as u64,
                &|i| unsafe { VECTOR_ELT(rows.get(), i as R_xlen_t) },
                note,
            )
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

/// The columns `columns` of the table `x`, the arguments of
/// `select_names()`, which the routine `native` checked: `x` a value of a
/// table and `columns` distinct strings; the routine raises the message of
/// the rules that the result leaves at the call's `verbosity`. A refusal, such
/// as a name that is no column, is the slot's (`crate::exports::refuse()`).
fn select_names(argv: *const rtemis_r8::abi::Sexp, n: usize) -> Option<Result<Robj>> {
    if n != 3 {
        return None;
    }
    let (x, j) = unsafe { (*argv as SEXP, *argv.add(1) as SEXP) };
    Some(table_get(
        x,
        unsafe { R_NilValue },
        j,
        "i",
        "columns",
        Some("R8::select"),
        1,
    ))
}

/// Whether `v` is a refusal of `table_get()`.
fn is_refusal(v: &Robj) -> bool {
    let x = unsafe { v.get() };
    inherits(x, "r8_refused") || inherits(x, "r8_problems")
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
    match select_names(argv, n) {
        Some(Ok(v)) if is_refusal(&v) => crate::exports::refuse(v, err),
        Some(Ok(v)) => {
            unsafe { *result = v.get() as rtemis_r8::abi::Sexp };
            rtemis_r8::abi::OK
        }
        _ => rtemis_r8::abi::ERROR,
    }
}

/// The dry-run body of `select_names()`: what the call would change, for
/// `r8dry_run()`, as [`kept_columns_dry_run`] gives it.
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
    kept_columns_dry_run(argv, select_names(argv, n), result, err)
}

/// The description of a call that keeps some columns of `x`, the first
/// argument, for `r8dry_run()`, as [`kept_description()`] gives it; a refusal
/// in `v` is the slot's.
fn kept_columns_dry_run(
    argv: *const rtemis_r8::abi::Sexp,
    v: Option<Result<Robj>>,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(result, err, || {
        let v = v.ok_or_else(|| Error::Other("the body takes three arguments".to_string()))??;
        if is_refusal(&v) {
            return Ok(Err(v));
        }
        kept_description(unsafe { *argv as SEXP }, &v).map(Ok)
    })
}

/// The description of a call of the table value `x` whose result `v` keeps
/// some of its columns, for `r8dry_run()`: a list of `result`, the columns of
/// the table that `v` holds, with `name`, `from`, the column of `x` each comes
/// from, `type`, and `replaced`, and `rows_after`, the rows of `x`. The
/// columns are those of `x`, shared.
fn kept_description(x: SEXP, v: &Robj) -> Result<Robj> {
    let rows = Held::of(x).map(|h| h.rows as f64).ok();
    let columns = r8_table_columns(v.clone())?;
    let name = columns.dollar("name").unwrap_or_default();
    let ty = columns.dollar("type").unwrap_or_default();
    let k = name.len();
    let changes = List::from_names_and_values(
        ["name", "from", "type", "replaced"],
        [name.clone(), name, ty, Robj::from(vec![false; k])],
    )?;
    Ok(list!(
        result = changes,
        rows_after = rows.map_or(Robj::from(()), Robj::from)
    )
    .into())
}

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

/// The table `x` without the columns `columns`, the arguments of `drop_names()`,
/// which the routine `native` checked; the routine raises the message of the
/// rules that the result leaves at the call's `verbosity`. A refusal, such as
/// a name that is no column, is the slot's.
fn drop_names(argv: *const rtemis_r8::abi::Sexp, n: usize) -> Option<Result<Robj>> {
    if n != 3 {
        return None;
    }
    let (x, j) = unsafe { (*argv as SEXP, *argv.add(1) as SEXP) };
    let (x, j) = unsafe { (Robj::from_sexp(x), Robj::from_sexp(j)) };
    Some(table_drop(&x, &j, Some("R8::drop")))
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
    match drop_names(argv, n) {
        Some(Ok(v)) if is_refusal(&v) => crate::exports::refuse(v, err),
        Some(Ok(v)) => {
            unsafe { *result = v.get() as rtemis_r8::abi::Sexp };
            rtemis_r8::abi::OK
        }
        _ => rtemis_r8::abi::ERROR,
    }
}

/// The dry-run body of `drop_names()`, as [`kept_columns_dry_run`] gives it.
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
    kept_columns_dry_run(argv, drop_names(argv, n), result, err)
}

/// The table value `x` without the columns `j`.
///
/// @param x An R8 table.
/// @param j The columns.
/// @return The value, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_drop(x: Robj, j: Robj) -> Result<Robj> {
    table_drop(&x, &j, None)
}

/// [`r8_table_drop`]. It checks that the names in `j` are columns, each once, and
/// no values: the columns left are valid. The result keeps the type where it holds
/// every required column (`satisfies()`), and is a raven otherwise.
fn table_drop(x: &Robj, j: &Robj, note: Option<&str>) -> Result<Robj> {
    let h = match Held::from_value(unsafe { x.get() }) {
        Ok(h) => h,
        Err(e) => return Ok(not_held_refusal(e, unsafe { x.get() })),
    };
    let mut dropped = vec![false; h.names.len()];
    match column_positions(unsafe { j.get() }, &h.names) {
        Ok(at) => at.into_iter().for_each(|k| dropped[k as usize] = true),
        Err(e) => {
            return Ok(not_asked_refusal(
                e,
                "columns",
                IndexPart::Column,
                &h.names,
                h.names.len(),
                unsafe { j.get() },
            ));
        }
    }
    let kept: Vec<usize> = (0..h.names.len()).filter(|&k| !dropped[k]).collect();
    with_columns(&h, &kept, h.rows, &|i| h.column(kept[i]), note)
}

/// How [`replace_held`] treats the columns that its changes name.
/// spec: R8/class-system#writes
#[derive(Clone, Copy)]
pub(crate) enum Replace<'a> {
    /// A write (`$<-`, `[[<-`, `[<-`, and the C interface's `with_fields()`):
    /// each change names a column that the table has and replaces its cells,
    /// checked against the column's type, the type that its metadata stores or
    /// the default of its vector's kind, which the column keeps; the column
    /// has no facts.
    Write,
    /// `r8set()`: each change adds a column or replaces one. A column takes
    /// the type that the change's entry of `types` gives it; a column that it
    /// replaces keeps its type otherwise, against which a vector is checked as
    /// a write checks it, and a computed column, whose entry of `computed` is
    /// true, of another kind is a problem
    /// (`rtemis_r8::table::part::computed_type_problem()`); a column that it
    /// adds takes the type of its vector. A column that the table's type does
    /// not declare has the unit that the change's entry of `units` gives it as
    /// its one fact. Where the call states facts, `facts` holds those of every
    /// column of the result, in order (`rtemis_r8::table::facts`).
    /// spec: R8/raven#operations
    Set {
        types: &'a [Option<FieldType>],
        computed: &'a [bool],
        units: &'a [Option<String>],
        facts: Option<&'a [ColumnFacts]>,
    },
    /// The checks of `Set`, for `r8dry_run()`, of the vectors of a call, with
    /// the types that `types` states: the columns `pending`, whose cells the
    /// call computes, are checked against a closed table's columns, the rules
    /// that read one of them are left out, and the outcome holds `x` itself in
    /// place of the new value.
    Check {
        pending: &'a [&'a str],
        types: &'a [Option<FieldType>],
    },
}

/// The table value `x` with the columns of `changes` written, each a column that
/// it has ([`replace_held()`], [`Replace::Write`]), or the problems of it.
pub(crate) fn write_columns(x: SEXP, changes: &[(&str, SEXP)]) -> Result<Outcome> {
    match Held::of(x) {
        Ok(h) => replace_held(&h, changes, &[], Replace::Write),
        Err(m) => Ok(Err(vec![declaration_changed(&m)])),
    }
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

/// The table value `h` with the columns of `changes` replaced or added, as
/// `mode` states, or the problems of it. The other columns are shared. The values
/// of the new and replaced columns are checked, as values that enter the table,
/// against their types, with the type's rules that read them and the table's
/// length; the columns that did not change are valid and are not read, and a
/// column that `calc()` computed and found finite (`known_finite`) is not scanned
/// against a double type without bounds. A declared column is checked against
/// its declaration and stores nothing.
fn replace_held(
    h: &Held,
    changes: &[(&str, SEXP)],
    known_finite: &[SEXP],
    mode: Replace<'_>,
) -> Result<Outcome> {
    let (x, q, def, lookup) = (h.x, &h.q, h.def(), &*h.docs);
    let mut names: Vec<&str> = h.names.iter().map(|s| &**s).collect();
    let mut cols: Vec<SEXP> = (0..names.len()).map(|i| h.column(i)).collect();
    // The position in `h` of each column, `None` for a column that `r8set()`
    // adds.
    let mut from: Vec<Option<usize>> = (0..names.len()).map(Some).collect();
    // Whether each column changes, by position: a test of each column by its
    // position, where a set of names would hash every name of a wide table.
    let mut changed_at = vec![false; names.len()];
    let declared = |k: &str| def.columns.iter().find(|c| c.name.as_str() == k);
    for (k, v) in changes {
        match names.iter().position(|n| n == k) {
            Some(i) => {
                cols[i] = *v;
                changed_at[i] = true;
            }
            None => {
                names.push(k);
                cols.push(*v);
                from.push(None);
                changed_at.push(true);
            }
        }
    }
    let pending: &[&str] = match mode {
        Replace::Check { pending, .. } => pending,
        _ => &[],
    };
    if !def.open
        && let Some(k) = changes
            .iter()
            .map(|(k, _)| *k)
            .chain(pending.iter().copied())
            .find(|k| declared(k).is_none())
    {
        let of: Vec<String> = def.columns.iter().map(|c| c.name.to_string()).collect();
        return Ok(Err(vec![ValueError {
            code: "unknown_column",
            path: format!("/{k}"),
            message: format!(
                "`{k}` is not a column of the table, whose columns are `{}`",
                of.join("`, `")
            ),
            ..Default::default()
        }]));
    }
    // The type of each column that a change names and the table's type does
    // not declare: in a write, the column's type in `x`; in `r8set()`, the type
    // of its entry of `types`, where one is given. A declared column takes its
    // declaration, and a type given for it is refused unless it is the
    // declaration's.
    let mut given: Vec<(usize, FieldType)> = Vec::new();
    // The column's effective type, by the core's one accessor.
    let held_type = |k: &str| {
        h.names.iter().position(|n| &**n == k).and_then(|i| {
            let col = RView::Whole(h.column(i));
            rtemis_r8::access::column_type(&h.meta, i, k, None, RView::Whole(x), col)
                .ok()
                .map(Cow::into_owned)
        })
    };
    let mut kind_problems = Vec::new();
    for (j, (k, v)) in changes.iter().enumerate() {
        let ty = match mode {
            Replace::Write => held_type(k),
            Replace::Set { types, .. } | Replace::Check { types, .. } => {
                match types.get(j).cloned().flatten() {
                    Some(t) => Some(t),
                    None => {
                        let held = declared(k).map(|c| c.ty.clone()).or_else(|| held_type(k));
                        let computed = match mode {
                            Replace::Set { computed, .. } => computed.get(j).copied(),
                            _ => None,
                        };
                        if let Some(held) = &held
                            && computed == Some(true)
                            && let Some(made) = crate::rview::column_kind(*v)
                                .and_then(rtemis_r8::metadata::ColumnKind::default_type)
                            && let Some(p) =
                                rtemis_r8::table::part::computed_type_problem(k, held, &made)
                        {
                            kind_problems.push(p);
                        }
                        held.filter(|_| declared(k).is_none())
                    }
                }
            }
        };
        let Some(ty) = ty else { continue };
        match declared(k) {
            None => given.push((j, ty)),
            Some(c) if matches!(mode, Replace::Set { .. }) && c.ty != ty => {
                return Ok(Err(vec![ValueError {
                    code: "calc_type_declared",
                    path: format!("/{k}"),
                    message: format!(
                        "the column's declared type, {}, which `{q}` gives it",
                        rtemis_r8::ir::notation::notation(&c.ty)
                    ),
                    ..Default::default()
                }]));
            }
            Some(_) => {}
        }
    }
    if !kind_problems.is_empty() {
        return Ok(Err(kind_problems));
    }
    // What changed is checked with what its rules read, the type's and the
    // table's own, and the length of the table; the other columns are valid.
    // spec: R8/class-system#a-tables-own-rules
    let changed: HashSet<&str> = changes.iter().map(|(k, _)| *k).collect();
    let reads_changed = |of: &[String]| {
        of.iter().any(|n| changed.contains(n.as_str()))
            && !of.iter().any(|n| pending.contains(&n.as_str()))
    };
    let mut rules = Vec::new();
    let mut own = Vec::new();
    let mut read: HashSet<String> = HashSet::new();
    for (set, to) in [(&def.rules[..], &mut rules), (h.meta.rules(), &mut own)] {
        for r in set {
            let of = rtemis_r8::rules::rule_reads(r);
            if reads_changed(&of) {
                read.extend(of);
                to.push(r.clone());
            }
        }
    }
    let part = |n: &str| changed.contains(n) || read.contains(n);
    let part_at = |i: usize| changed_at[i] || (!read.is_empty() && read.contains(names[i]));
    let mut columns: Vec<_> = def
        .columns
        .iter()
        .filter(|c| part(c.name.as_str()))
        .cloned()
        .collect();
    // A column of `given` is checked as a declared column of its type is.
    for (j, ty) in &given {
        let k = changes[*j].0;
        columns.push(rtemis_r8::ir::ColumnDef {
            field: FieldDef {
                name: rtemis_r8::name::Name::column(k).map_err(|e| fail(e.to_string()))?,
                ty: ty.clone(),
                default: None,
                description: "".into(),
                sensitive: false,
                unit: None,
                resolve: None,
                inherited_from: None,
                extensions: None,
            },
            unique: false,
            required: true,
        });
    }
    // The draft holds what changed and what its rules read. Its compact row
    // names hold the table's row count, against which each of its columns is
    // checked, so the columns that did not change, which are valid, are not
    // read. A table whose columns all change takes the length of its new
    // columns; a table of no columns gives its rows to each column it takes.
    let pick: Vec<usize> = (0..names.len()).filter(|&i| part_at(i)).collect();
    let draft = named_list(
        &pick.iter().map(|&i| cols[i]).collect::<Vec<_>>(),
        &pick.iter().map(|&i| names[i]).collect::<Vec<_>>(),
    );
    let keeps_one = changed_at.iter().any(|&c| !c);
    if keeps_one || (h.names.is_empty() && h.rows > 0) {
        set_rows(unsafe { draft.get() }, h.rows);
    }
    // The draft of a table whose own rules read what changed holds those
    // rules, and its columns their types: a column that the draft's type
    // declares stores none, a column that did not change keeps its type, and
    // a column that `r8set()` gives without a type takes that of its vector.
    let draft_meta = (!own.is_empty()).then(|| {
        h.meta
            .compose(
                pick.iter()
                    .map(|&i| {
                        let n = names[i];
                        match from[i] {
                            _ if columns.iter().any(|c| c.field.name.as_str() == n) => {
                                ColumnPart::new(None, ColumnFacts::default())
                            }
                            Some(p) if !changed.contains(n) => ColumnPart::At(p),
                            _ => ColumnPart::new(
                                crate::rview::vector_type(cols[i]),
                                ColumnFacts::default(),
                            ),
                        }
                    })
                    .collect(),
            )
            .with_rules(own)
    });
    let mut checked = crate::rview::with_known_finite(known_finite, || {
        with_cache(|cache| {
            check_table_access(
                RView::Draft(unsafe { draft.get() }, "", draft_meta.as_ref()),
                &columns,
                def.open,
                &rules,
                lookup,
                cache,
                crate::conversion::options(),
            )
        })
    });
    if !checked.errors.is_empty() {
        number_rules(&mut checked.errors, &def.rules, h.meta.rules(), &|r| {
            reads_changed(&rtemis_r8::rules::rule_reads(r))
        });
        return Ok(Err(checked.errors));
    }
    if matches!(mode, Replace::Check { .. }) {
        return Ok(Ok((unsafe { Robj::from_sexp(x) }, checked.changes)));
    }
    // A column that keeps its vector keeps its type and its facts. A written
    // column keeps its type and has no facts: its cells are another quantity
    // under the same type. A column that `r8set()` adds or replaces takes its
    // given type, or else the type of its vector, and its given unit as its one
    // fact. A declared column stores nothing. A companion column whose column
    // changed loses `of`.
    let held_def = h.def();
    let given_type = |n: &str| {
        given
            .iter()
            .find(|(j, _)| changes[*j].0 == n)
            .map(|(_, t)| t.clone())
    };
    // The facts of a changed column at `k`: the unit that `r8set()` gives a
    // column that the table's type does not declare.
    let changed_facts = |k: usize| -> ColumnFacts {
        let Replace::Set { units, .. } = mode else {
            return ColumnFacts::default();
        };
        let n = names[k];
        if declared(n).is_some() {
            return ColumnFacts::default();
        }
        let mut facts = ColumnFacts::default();
        facts.unit = changes
            .iter()
            .rposition(|(c, _)| *c == n)
            .and_then(|j| units.get(j).cloned().flatten());
        facts
    };
    // The type that a changed column at `k` stores.
    let changed_type = |k: usize| -> Option<FieldType> {
        let n = names[k];
        match from[k] {
            _ if declared(n).is_some() => None,
            Some(i) if matches!(mode, Replace::Write) => h.meta.stored_type(i).cloned(),
            _ => given_type(n).or_else(|| crate::rview::vector_type(cols[k])),
        }
    };
    // A change that keeps the names, the stored types, and the facts of every
    // column gives a value of the identity of `x`, whose metadata it shares:
    // a write of a wide table makes no metadata, names, or identity of its own.
    let stated = match mode {
        Replace::Set { facts, .. } => facts,
        _ => None,
    };
    let keeps_identity = !names.is_empty()
        && stated.is_none()
        && from.iter().all(Option::is_some)
        && !h.meta.has_facts()
        && (0..names.len()).all(|k| !changed_at[k] || changed_facts(k).is_empty())
        && (matches!(h.meta, Cow::Borrowed(_)) || crate::value::table_metadata(x).is_none())
        && crate::value::current(h.id)
        && (0..names.len()).filter(|&k| changed_at[k]).all(|k| {
            let ty = changed_type(k).filter(|t| !rtemis_r8::metadata::is_default(t));
            ty.as_ref() == from[k].and_then(|i| h.meta.stored_type(i))
        });
    let meta = if keeps_identity {
        h.meta.as_ref().clone()
    } else {
        let meta = h.meta.compose(
            (0..names.len())
                .map(|k| match from[k] {
                    Some(i) if !changed_at[k] => part_of(h, held_def, i, names[k], def),
                    _ => ColumnPart::new(changed_type(k), changed_facts(k)),
                })
                .collect(),
        );
        match stated {
            Some(facts) => meta.map_facts(|k, _| facts.get(k).cloned().unwrap_or_default()),
            None => retarget_facts(meta, &|t| (!changed.contains(t)).then(|| t.to_string())),
        }
    };
    // The columns kept are in their stored forms; a table that has or keeps no
    // columns keeps its rows.
    assemble_columns(
        &cols,
        &names,
        &|k| changed_at[k],
        &given_type,
        q,
        def,
        meta,
        false,
        lookup,
        if h.names.is_empty() || names.is_empty() {
            h.rows
        } else {
            0
        },
        Some(FromHeld {
            id: keeps_identity.then_some(h.id),
            names: h.names_of,
        }),
    )
    .map(|v| Ok((v, checked.changes)))
}

/// The table value `h` with the columns `keys` set to `columns`, each new or
/// replaced, or the problems of it, for `r8set()`. A new or replaced column
/// takes the type that `types` gives it, or else the type of its vector, and a
/// column that the table's type does not declare has the unit that `units`
/// gives it as its one fact, or the facts that `facts` gives it, where the call
/// states facts. A column whose entry of `finite` is true is known
/// to hold only finite numbers and missing cells, as a computation reports for
/// a column that it computed, and is not scanned against a double type without
/// bounds. A column whose `calc(type = )` names its type is converted to it as
/// `r8to_raven(types = )` converts: the changes of storage that the type
/// determines have no message; the call's message states the other changes.
/// spec: R8/class-system#writes
#[allow(clippy::too_many_arguments)]
fn set_columns(
    h: &Held,
    keys: &[&str],
    columns: &[SEXP],
    finite: &[bool],
    types: &[Option<FieldType>],
    computed: &[bool],
    units: &[Option<String>],
    facts: Option<&[ColumnFacts]>,
) -> Result<std::result::Result<Robj, Vec<ValueError>>> {
    let changes: Vec<(&str, SEXP)> = keys.iter().copied().zip(columns.iter().copied()).collect();
    let known: Vec<SEXP> = columns
        .iter()
        .zip(finite)
        .filter(|&(_, &f)| f)
        .map(|(&v, _)| v)
        .collect();
    match replace_held(
        h,
        &changes,
        &known,
        Replace::Set {
            types,
            computed,
            units,
            facts,
        },
    )? {
        Ok((v, mut made)) => {
            made.retain(|c| {
                c.is_permitted()
                    || !matches!(
                        c.segments.first(),
                        Some(rtemis_r8::problem::Segment::Column(k))
                            if changes.iter().zip(types).any(|((n, _), t)| n == k && t.is_some())
                    )
            });
            crate::conversion::note(
                crate::conversion::given_values_of_type(&h.q.to_string(), ""),
                made,
            );
            Ok(Ok(v))
        }
        Err(errors) => Ok(Err(errors)),
    }
}

/// The checks of `r8set()` of the vectors `columns`, named `keys`, against the
/// table value `h`, for `r8dry_run()`: as [`set_columns()`] checks them, where
/// the columns `pending` are those that the call computes, checked against a
/// closed table's columns, and the rules that read one of them are left out.
/// The changes of storage that the call would make give no message.
fn check_set_columns(
    h: &Held,
    keys: &[&str],
    columns: &[SEXP],
    types: &[Option<FieldType>],
    pending: &[&str],
) -> Result<std::result::Result<(), Vec<ValueError>>> {
    let changes: Vec<(&str, SEXP)> = keys.iter().copied().zip(columns.iter().copied()).collect();
    Ok(replace_held(h, &changes, &[], Replace::Check { pending, types })?.map(|_| ()))
}

/// The type of the column `k` of `h` that a call replaces: its declared type,
/// or its effective type, which the metadata stores or the default of its
/// vector's kind gives; `None` for a column that `h` lacks.
/// spec: R8/raven#operations
fn held_column_type(h: &Held, k: &str) -> Option<FieldType> {
    if let Some(c) = h.def().columns.iter().find(|c| c.name.as_str() == k) {
        return Some(c.ty.clone());
    }
    let i = h.names.iter().position(|n| &**n == k)?;
    let col = RView::Whole(h.column(i));
    rtemis_r8::access::column_type(&h.meta, i, k, None, RView::Whole(h.x), col)
        .ok()
        .map(Cow::into_owned)
}

/// The refusal of the first computed column of `columns`, each its name and the
/// unit of its expression, whose unit differs from the unit that the type of the
/// table `h` declares for it. spec: R8/raven#operations
fn computed_unit_refusal<'a>(
    h: &Held,
    columns: impl IntoIterator<Item = (&'a str, Option<&'a str>)>,
) -> Option<Robj> {
    units_refusal(columns, &h.def().columns, &h.q, |_| Taking::Computed)
        .map(|r| refusal(&Diagnostic::refusal(&r, &RSyntax)))
}

/// The table value `x` with the columns `from` named `to`, or the refusal of
/// it, an object of class `r8_refused` or `r8_problems`. The value keeps its
/// type and the order of its declared columns; a rename of a column that the
/// type declares is refused (`rename_declared`), and a raven renames any
/// column, its rules with it. The facts of a column go with it.
/// spec: R8/raven#operations
fn renamed(x: SEXP, from: SEXP, to: SEXP) -> Result<Robj> {
    if let Some(out) = rename_extra_columns(x, from, to) {
        return out;
    }
    let (x, from, to) = unsafe {
        (
            Robj::from_sexp(x),
            Robj::from_sexp(from),
            Robj::from_sexp(to),
        )
    };
    crate::interrupt::interruptible(unsafe { x.get() }, || rename(&x, &from, &to))
}

/// [`rename`] where no name of `from` or of `to` is a column that the type of `x`
/// declares. The type, the order of the columns, and the values of every column
/// hold, so the result holds the columns of `x` under the new names, with the facts
/// of `x` by those names, and reads no column. `None` for any other call, which
/// [`rename`] answers, its refusals included: a name that is missing, not a
/// column, repeated, or not a column name, and a value of another declaration.
fn rename_extra_columns(x: SEXP, from: SEXP, to: SEXP) -> Option<Result<Robj>> {
    if sexptype(from) != SEXPTYPE::STRSXP
        || sexptype(to) != SEXPTYPE::STRSXP
        || xlen(from) != xlen(to)
    {
        return None;
    }
    let id = crate::value::id(x)?;
    if !crate::value::current(id) {
        return None;
    }
    let q = QualifiedName::parse(&crate::value::type_name_of(id)?).ok()?;
    let docs = registry().snapshot();
    let Some(TypeDef::Table(def)) = docs.find(&q) else {
        return None;
    };
    let declared = |n: &str| def.columns.iter().any(|c| c.name.as_str() == n);
    let old = crate::value::names_of(id);
    let n = xlen(old);
    let mut names: Vec<std::borrow::Cow<'_, str>> = (0..n)
        .map(|j| string_elt(old, j).unwrap_or_default())
        .collect();
    let mut at: Vec<usize> = Vec::with_capacity(xlen(from));
    for i in 0..xlen(from) {
        let (f, t) = (string_elt(from, i)?, string_elt(to, i)?);
        if declared(&f) || declared(&t) || !rtemis_r8::access::is_column_name(&t) {
            return None;
        }
        // The positions are read from the names of `x`, so that a column named
        // in `from` twice reaches `rename`, which refuses it.
        let p = (0..n).find(|&j| string_elt(old, j).as_deref() == Some(&*f))?;
        if at.contains(&p) {
            return None;
        }
        at.push(p);
        names[p] = std::borrow::Cow::Owned(t.into_owned());
    }
    if at
        .iter()
        .any(|&p| (0..n).any(|j| j != p && names[j] == names[p]))
    {
        return None;
    }
    let refs: Vec<&str> = names.iter().map(|s| s.as_ref()).collect();
    let meta = match crate::value::table_metadata_of(id) {
        Some(m) if m.len() == refs.len() => m.clone(),
        None => TableMetadata::empty(refs.len()),
        Some(_) => return None,
    };
    // The new name of the column of `x` named `t`.
    let moved = |t: &str| {
        Some(
            at.iter()
                .find(|&&p| string_elt(old, p).as_deref() == Some(t))
                .map_or(t.to_string(), |&p| refs[p].to_string()),
        )
    };
    let meta = retarget_facts(meta, &moved);
    // The table's own rules read each renamed column by its new name.
    // spec: R8/class-system#a-tables-own-rules
    let meta = meta.rename_rules(&|t| {
        at.iter()
            .find(|&&p| string_elt(old, p).as_deref() == Some(t))
            .map(|&p| refs[p].to_string())
    });
    let held = crate::value::fields(x);
    let columns: Vec<SEXP> = (0..n)
        .map(|j| unsafe { VECTOR_ELT(held, j as R_xlen_t) })
        .collect();
    unsafe {
        // The strings of the names of `x`, and new ones for the new names.
        let strings = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, n as R_xlen_t));
        for (j, name) in refs.iter().enumerate() {
            let s = if at.contains(&j) {
                crate::construct::mkchar(name)
            } else {
                STRING_ELT(old, j as R_xlen_t)
            };
            SET_STRING_ELT(strings, j as R_xlen_t, s);
        }
        let out = value_of(&q, &columns, strings, meta, &*docs, list_rows(x));
        Rf_unprotect(1);
        Some(out)
    }
}

/// [`renamed`]. It checks the new names, each a column name and all
/// distinct, and the values of a column that takes a declared column's name,
/// which are new to that column's type; the other columns keep their values and
/// types and are not read.
fn rename(x: &Robj, from: &Robj, to: &Robj) -> Result<Robj> {
    let s = RSyntax;
    let h = match Held::from_value(unsafe { x.get() }) {
        Ok(h) => h,
        Err(e) => return Ok(not_held_refusal(e, unsafe { x.get() })),
    };
    let at = match column_positions(unsafe { from.get() }, &h.names) {
        Ok(at) => at,
        Err(e) => {
            return Ok(not_asked_refusal(
                e,
                "from",
                IndexPart::Column,
                &h.names,
                h.names.len(),
                unsafe { from.get() },
            ));
        }
    };
    let given = strings(unsafe { to.get() });
    if given.len() != at.len() {
        return Ok(refusal(&Diagnostic::refusal(
            &TableRefusal::RenameCount {
                from: at.len() as u64,
                to: given.len() as u64,
            },
            &s,
        )));
    }
    let mut names: Vec<String> = h.names.iter().map(|s| s.to_string()).collect();
    for (i, (&k, name)) in at.iter().zip(&given).enumerate() {
        let name = name.as_deref().unwrap_or_default();
        if !rtemis_r8::access::is_column_name(name) {
            return Ok(refusal(&Diagnostic::refusal(
                &TableRefusal::ColumnNameInvalid {
                    argument: "to".to_string(),
                    name: name.to_string(),
                    at: i as u64,
                },
                &s,
            )));
        }
        names[k as usize] = name.to_string();
    }
    let mut seen = HashSet::new();
    if let Some(k) = names.iter().find(|n| !seen.insert(n.as_str())) {
        let twice = given
            .iter()
            .filter(|g| g.as_deref() == Some(k.as_str()))
            .count()
            > 1;
        let received = Received {
            text: Some(k.clone()),
            ..Received::of(Object::Text)
        };
        let relation = if twice {
            Relation::NameRepeated {
                argument: "to".to_string(),
                name: k.clone(),
                received,
            }
        } else {
            Relation::ColumnExists {
                argument: "to".to_string(),
                name: k.clone(),
                of: ColumnOf::Table,
                received,
            }
        };
        return Ok(refusal(&Diagnostic::refusal(&relation, &s)));
    }
    let old: Vec<&str> = h.names.iter().map(|s| &**s).collect();
    let refs: Vec<&str> = names.iter().map(String::as_str).collect();
    // A declared column keeps its name: a rename of it is refused, so the
    // result keeps the type of `x`.
    let renames = at
        .iter()
        .map(|&k| (old[k as usize], names[k as usize].as_str()));
    if let Some((column, to)) = rtemis_r8::metadata::renamed_declared(h.def(), renames) {
        return Ok(refusal(&Diagnostic::refusal(
            &TableRefusal::RenameDeclared {
                column: column.to_string(),
                to: to.to_string(),
                type_name: h.q.to_string(),
            },
            &s,
        )));
    }
    let (q, def) = (h.q.clone(), h.def());
    // A column renamed to a declared column's name is new to that column's type,
    // so its values are checked as that column, with the type's rules that read
    // it. Every other column keeps its values and its type under its new name and
    // is not read.
    let declared = NameIndex::new(def.columns.len());
    let taken: HashSet<&str> = at
        .iter()
        .map(|&k| names[k as usize].as_str())
        .filter(|n| {
            let found = declared.find(n, |j| def.columns[j].name.as_str());
            found.first().is_some()
        })
        .collect();
    // Its unit, the fact that the table holds or the unit of its declaration in
    // the type of `x`, is that of the column it takes, where both state one.
    // spec: R8/raven#operations
    let own = NameIndex::new(h.def().columns.len());
    let renamed = at.iter().map(|&k| {
        let k = k as usize;
        (names[k].as_str(), unit_at(&h, &own, k))
    });
    let refused = units_refusal(renamed, &def.columns, &q, |i| {
        let from = h.names[at[i] as usize].to_string();
        Taking::Renamed {
            declared: h.def().columns.iter().any(|c| *c.name.as_str() == *from),
            from,
        }
    });
    if let Some(r) = refused {
        return Ok(refusal(&Diagnostic::refusal(&r, &s)));
    }
    if !taken.is_empty() {
        let mut rules = Vec::new();
        let mut read: HashSet<String> = HashSet::new();
        let checked = |of: &[String]| of.iter().any(|n| taken.contains(n.as_str()));
        for r in &def.rules {
            let of = rtemis_r8::rules::rule_reads(r);
            if checked(&of) {
                read.extend(of);
                rules.push(r.clone());
            }
        }
        let part = |n: &str| taken.contains(n) || read.contains(n);
        let pick: Vec<usize> = (0..names.len()).filter(|&i| part(&names[i])).collect();
        let draft = named_list(
            &pick.iter().map(|&i| h.column(i)).collect::<Vec<_>>(),
            &pick.iter().map(|&i| names[i].as_str()).collect::<Vec<_>>(),
        );
        set_rows(unsafe { draft.get() }, h.rows);
        let ty = FieldType::Table {
            columns: def
                .columns
                .iter()
                .filter(|c| part(c.name.as_str()))
                .cloned()
                .collect(),
            open: def.open,
            rules: rules.into_boxed_slice(),
        };
        let mut errors = with_cache(|cache| {
            validate_field_access(
                RView::Draft(unsafe { draft.get() }, "", None),
                &ty,
                &*h.docs,
                cache,
            )
        });
        if !errors.is_empty() {
            number_rules(&mut errors, &def.rules, &[], &|r| {
                checked(&rtemis_r8::rules::rule_reads(r))
            });
            return problems(&errors);
        }
    }
    let order = column_order(def, &refs);
    let list: Vec<SEXP> = order.iter().map(|&k| h.column(k)).collect();
    // The metadata of each column under its new name; the fact `of` names the
    // renamed column.
    let from = h.def();
    let meta = h.meta.compose(
        order
            .iter()
            .map(|&k| part_of(&h, from, k, refs[k], def))
            .collect(),
    );
    let meta = retarget_facts(meta, &|t| {
        Some(
            old.iter()
                .position(|o| *o == t)
                .map_or(t.to_string(), |i| names[i].clone()),
        )
    });
    // The table's own rules, a raven's, read each renamed column by its new
    // name. spec: R8/class-system#a-tables-own-rules
    let meta = meta.rename_rules(&|t| {
        at.iter()
            .find(|&&k| old[k as usize] == t)
            .map(|&k| names[k as usize].clone())
    });
    let refs: Vec<&str> = order.iter().map(|&k| refs[k]).collect();
    let list = named_list(&list, &refs);
    unsafe { value(&q, list.get(), &refs, meta, &*h.docs, h.rows) }
}

/// The metadata `meta` of a raven made from the columns of `h`, with the rules
/// of the type of `h` and of `h` whose columns `h` has
/// (`rtemis_r8::metadata::raven_rules()`), and, where `note` names the function
/// of the user's call, the rules that the raven leaves, for the call's message.
/// spec: R8/class-system#a-tables-own-rules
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

/// The keys of the column `x` in the order of `r8sort()` (`table::sort`), read from
/// its array where R holds one and by element otherwise: doubles, which hold dates
/// and date-times; integers; logicals; the codes of a factor; and texts, by the
/// objects that R holds for them (`Access::text_keys()`).
fn sort_keys(x: SEXP, descending: bool) -> Vec<u64> {
    let n = xlen(x);
    let p = unsafe { DATAPTR_OR_NULL(x) };
    match sexptype(x) {
        SEXPTYPE::REALSXP => {
            if p.is_null() {
                sort::double_keys(
                    (0..n).map(|i| unsafe { REAL_ELT(x, i as R_xlen_t) }),
                    descending,
                )
            } else {
                let s = unsafe { crate::rview::slice(p.cast::<f64>(), n) };
                sort::double_keys(s.iter().copied(), descending)
            }
        }
        SEXPTYPE::STRSXP => sort::text_keys(
            n,
            |start, out| RView::Whole(x).text_keys(start, out),
            |i| string_elt(x, i),
            descending,
        ),
        SEXPTYPE::LGLSXP => {
            let logical = |v: i32| (v != i32::MIN).then_some(v != 0);
            if p.is_null() {
                sort::logical_keys(
                    (0..n).map(|i| logical(unsafe { LOGICAL_ELT(x, i as R_xlen_t) })),
                    descending,
                )
            } else {
                let s = unsafe { crate::rview::slice(p.cast::<i32>(), n) };
                sort::logical_keys(s.iter().map(|&v| logical(v)), descending)
            }
        }
        _ => {
            let levels = inherits(x, "factor").then(|| xlen(attr(x, unsafe { R_LevelsSymbol })));
            if p.is_null() {
                integer_sort_keys(
                    (0..n).map(|i| unsafe { INTEGER_ELT(x, i as R_xlen_t) }),
                    levels,
                    descending,
                )
            } else {
                let s = unsafe { crate::rview::slice(p.cast::<i32>(), n) };
                integer_sort_keys(s.iter().copied(), levels, descending)
            }
        }
    }
}

/// The keys of integers, or of the codes of a factor of `levels` levels.
fn integer_sort_keys(
    x: impl Iterator<Item = i32>,
    levels: Option<usize>,
    descending: bool,
) -> Vec<u64> {
    match levels {
        Some(levels) => sort::level_keys(x, levels, descending),
        None => sort::integer_keys(x, descending),
    }
}

/// The rows of the table value `x` in the order of the columns `by`, the first
/// foremost; rows of one key stay in the order they are in.
///
/// @param x An R8 table.
/// @param by The columns.
/// @param descending The columns of `by` that descend.
/// @param threads Integer: The threads that the order and the gathering may use.
/// @return The value, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_sort(x: Robj, by: Robj, descending: Robj, threads: i32) -> Result<Robj> {
    table_sort(x, by, descending, threads)
}

/// [`r8_table_sort`]. It checks its arguments, the columns of `by` and of
/// `descending`, and no values: a sort permutes rows that are valid, and a table
/// type's rules over each row hold in any order.
fn table_sort(x: Robj, by: Robj, descending: Robj, n_threads: i32) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { x.get() }, || {
        with_threads(n_threads, || {
            let h = match Held::from_value(unsafe { x.get() }) {
                Ok(h) => h,
                Err(e) => return Ok(not_held_refusal(e, unsafe { x.get() })),
            };
            let of = |j: &Robj, arg: &str| {
                column_positions(unsafe { j.get() }, &h.names).map_err(|e| {
                    not_asked_refusal(e, arg, IndexPart::Column, &h.names, h.names.len(), unsafe {
                        j.get()
                    })
                })
            };
            let by_at = match of(&by, "by") {
                Ok(b) => b,
                Err(r) => return Ok(r),
            };
            let down = match of(&descending, "descending") {
                Ok(d) => d,
                Err(r) => return Ok(r),
            };
            let by = by_at;
            if let Some(i) = down.iter().position(|k| !by.contains(k)) {
                return Ok(refusal(&Diagnostic::refusal(
                    &TableRefusal::DescendingNotInBy {
                        name: h.names[down[i] as usize].to_string(),
                        by: by
                            .iter()
                            .map(|&k| h.names[k as usize].to_string())
                            .collect(),
                        at: i as u64,
                    },
                    &RSyntax,
                )));
            }
            let at = sort::order(h.rows as usize, by.len(), threads(), |j| {
                sort_keys(h.column(by[j] as usize), down.contains(&by[j]))
            });
            let cols: Vec<usize> = (0..h.names.len()).collect();
            let from: Vec<SEXP> = cols.iter().map(|&k| h.column(k)).collect();
            let writes = match crate::strings::writes_for(from.iter().copied())? {
                Ok(w) => w,
                Err(refused) => return Ok(refused),
            };
            let rows = gather(&from, &at, writes);
            with_columns(
                &h,
                &cols,
                h.rows,
                &|i| unsafe { VECTOR_ELT(rows.get(), i as R_xlen_t) },
                None,
            )
        })
    })
}

/// The names of the columns of `R8::Columns`, in order.
const ABOUT_COLUMNS: [&str; 8] = [
    "name",
    "base_type",
    "type",
    "unit",
    "description",
    "of",
    "source_name",
    "declared",
];

/// The columns of the table value `x`, as the vectors of the columns of
/// `R8::Columns`, in the order of [`ABOUT_COLUMNS`]: a column that the type
/// declares has its declared type and the facts of its declaration, and any
/// other column its effective type and its facts; each its base type
/// ([`rtemis_r8::metadata::ColumnKind::base_type`]).
/// spec: R8/raven#selections
fn about_columns(x: SEXP) -> Result<(Vec<Robj>, usize)> {
    let h = Held::of(x).map_err(fail)?;
    let def = h.def();
    let v = RView::Whole(x);
    let n = h.names.len();
    let mut base_type = Vec::with_capacity(n);
    let mut ty = Vec::with_capacity(n);
    let mut unit: Vec<Option<String>> = Vec::with_capacity(n);
    let mut description: Vec<Option<String>> = Vec::with_capacity(n);
    let mut companion_of: Vec<Option<String>> = Vec::with_capacity(n);
    let mut source_name: Vec<Option<String>> = Vec::with_capacity(n);
    let mut declared = Vec::with_capacity(n);
    for (i, k) in h.names.iter().enumerate() {
        let found = def.columns.iter().find(|c| c.name.as_str() == k);
        declared.push(found.is_some());
        match found {
            Some(c) => {
                base_type.push(base_type_of(&c.ty, k)?);
                ty.push(rtemis_r8::ir::notation::notation(&c.ty));
                unit.push(c.unit.as_deref().map(str::to_string));
                description.push(Some(c.description.to_string()).filter(|d| !d.is_empty()));
                companion_of.push(None);
                source_name.push(None);
            }
            None => {
                // An extra column's effective type and facts, by its position
                // in the value's metadata. spec: R8/class-system#table-metadata
                let cells = RView::Whole(h.column(i));
                let t =
                    rtemis_r8::access::column_type(&h.meta, i, k, None, v, cells).map_err(|e| {
                        fail(format!(
                            "the type of column `{k}` does not read: {}",
                            e.message
                        ))
                    })?;
                base_type.push(base_type_of(&t, k)?);
                ty.push(rtemis_r8::ir::notation::notation(&t));
                let f = h.meta.facts(i).cloned().unwrap_or_default();
                unit.push(f.unit);
                description.push(f.description);
                companion_of.push(f.of);
                source_name.push(f.source_name);
            }
        }
    }
    let text = |x: Vec<Option<String>>| -> Robj {
        x.into_iter()
            .map(|s| s.map_or_else(Rstr::na, Rstr::from))
            .collect::<Strings>()
            .into()
    };
    let columns = vec![
        h.names.iter().map(|s| &**s).collect::<Vec<&str>>().into(),
        base_type.into(),
        ty.into(),
        text(unit),
        text(description),
        text(companion_of),
        text(source_name),
        Robj::from(declared),
    ];
    Ok((columns, n))
}

/// The base type of the column `name` of the column type `ty`.
fn base_type_of(ty: &FieldType, name: &str) -> Result<&'static str> {
    rtemis_r8::metadata::ColumnKind::of(ty)
        .map(rtemis_r8::metadata::ColumnKind::base_type)
        .ok_or_else(|| fail(format!("column `{name}` is of no column type")))
}

/// The base types of R8's columns, in the order that R8's documentation lists
/// them (`rtemis_r8::metadata::ColumnKind::BASE_TYPES`), for the declaration
/// of `R8::Columns`.
///
/// @return Character: The base types.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_base_types() -> Vec<&'static str> {
    rtemis_r8::metadata::ColumnKind::BASE_TYPES.to_vec()
}

/// The columns of the table value `x`, for R8's own functions.
///
/// @param x An R8 table.
/// @return List: `name`, `base_type`, `type`, `unit`, `description`, `of`,
///   `source_name`, and `declared`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_columns(x: Robj) -> Result<List> {
    let (columns, _) = about_columns(unsafe { x.get() })?;
    let mut out = List::from_values(columns);
    out.set_names(ABOUT_COLUMNS)?;
    Ok(out)
}

/// `r8columns()`: the columns of the table value `x` as a value of
/// `R8::Columns`, one row for each column. The vectors are made here, of the
/// declared types of `R8::Columns`, and are not checked again.
/// spec: R8/raven#values
///
/// @param x An R8 table.
/// @return A value of `R8::Columns`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_columns_value(x: Robj) -> Result<Robj> {
    let (columns, n) = about_columns(unsafe { x.get() })?;
    let q = QualifiedName::parse("R8::Columns").expect("a name");
    let docs = registry().snapshot();
    if !matches!(docs.find(&q), Some(TypeDef::Table(_))) {
        return Err(fail("`R8::Columns` is not registered"));
    }
    let cols: Vec<SEXP> = columns.iter().map(|c| unsafe { c.get() }).collect();
    unsafe {
        let names = Rf_protect(crate::value::strings(&ABOUT_COLUMNS));
        let out = value_of(
            &q,
            &cols,
            names,
            TableMetadata::empty(ABOUT_COLUMNS.len()),
            &*docs,
            n as u64,
        );
        Rf_unprotect(1);
        out
    }
}

/// `r8rules()`: the rules that the rows of the table value `x` satisfy, in
/// the order of the core's `TableMetadata::rules_with_type()`, each a `rule()`
/// value named by its ID, `""` for a rule without one; the list is unnamed
/// where no rule has an ID, and empty where `x` has no rules.
/// spec: R8/class-system#a-tables-own-rules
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
/// included, and the unit and the description of its declaration; each extra
/// column with its type and its facts; and the rules of the type of `x`,
/// without their marks of inheritance, then its own rules, as the raven's own
/// rules, less each that reads an optional column that `x` lacks, which the
/// call's message names (`rules_dropped`). What a named type alone holds goes:
/// its name, its version, its closed set of columns, a column's `unique`, and
/// the methods and impls declared for it. `NULL` where `x` is no value of a
/// current declaration, which `r8to_raven()` then refuses. No column is read:
/// the columns of a valid value satisfy the types and the rules that the raven
/// keeps. The raven of a raven is `x` itself.
///
/// `types` gives columns other types, and `rules` gives rules to the raven of a
/// table without rules; the columns and the rules that they change are then
/// checked (`retyped_raven()`).
/// spec: R8/class-system#a-tables-own-rules
///
/// @param x An R8 table.
/// @param types List or `NULL`: Column types of columns of `x`, by name, each a
///   column type (`r8_is_column_type()`).
/// @param rules List or `NULL`: The raven's rules, `rule()` values, for a table
///   without rules.
/// @return A value of `R8::Raven`, the problems of one, or `NULL`.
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
        return Err(fail("`R8::Raven` is not registered"));
    };
    let names: Vec<&str> = h.names.iter().map(|s| &**s).collect();
    let from = h.def();
    let meta = h.meta.compose(
        names
            .iter()
            .enumerate()
            .map(|(i, n)| part_of(&h, from, i, n, def))
            .collect(),
    );
    let (meta, left) = if h.q == q {
        (meta, None)
    } else {
        raven_meta(meta, &h, Some("R8::to_raven"))
    };
    let out = if types.is_null() && rules.is_null() {
        let cols: Vec<SEXP> = (0..names.len()).map(|i| h.column(i)).collect();
        unsafe { value_of(&q, &cols, h.names_of, meta, &*h.docs, h.rows)? }
    } else {
        let types = given_types(unsafe { types.get() })?;
        let rules = if rules.is_null() {
            None
        } else {
            Some(
                crate::reader::rules(unsafe { rules.get() }, "/rules")
                    .map_err(|p| fail(p.message))?,
            )
        };
        let made = crate::interrupt::interruptible(unsafe { x.get() }, || {
            retyped_raven(&h, def, &names, meta, types, rules)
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

/// The raven `def` of the columns of `h`, named `names`, whose metadata as a
/// raven is `meta`, with the types `types` of the columns that it names and,
/// where given, the rules `rules`; or the problems of one. Only what the call
/// changes is checked: the cells of the columns of `types`, the rules that read
/// one, and the rules of `rules`. Every other column is in its stored form and
/// satisfies its type.
/// spec: R8/class-system#a-tables-own-rules
fn retyped_raven(
    h: &Held,
    def: &TableDef,
    names: &[&str],
    meta: TableMetadata,
    mut types: HashMap<String, FieldType>,
    rules: Option<Vec<RuleDef>>,
) -> Result<std::result::Result<Robj, Robj>> {
    let q = raven();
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
    let meta = crate::rview::build_metadata(
        &def.columns,
        names.iter().enumerate().map(|(i, n)| {
            let ty = types.remove(*n).or_else(|| meta.stored_type(i).cloned());
            let facts = meta.facts(i).cloned().unwrap_or_default();
            (*n, Some(cols[i]), facts, ty)
        }),
    )
    .with_rules(rules);
    // The draft of the columns and the rules to check: every column where a
    // rule reads a name that is none of them, whose problem names the columns
    // of the table.
    let place = |n: &str| names.iter().position(|m| *m == n);
    let checked = |r: &RuleDef| {
        every_rule
            || rtemis_r8::rules::rule_reads(r)
                .iter()
                .any(|n| place(n).is_some_and(|i| taken[i]))
    };
    let mut part = taken.clone();
    for r in meta.rules().iter().filter(|r| checked(r)) {
        for n in rtemis_r8::rules::rule_reads(r) {
            match place(&n) {
                Some(i) => part[i] = true,
                None => part.fill(true),
            }
        }
    }
    let pick: Vec<usize> = (0..names.len()).filter(|&i| part[i]).collect();
    let draft = named_list(
        &pick.iter().map(|&i| cols[i]).collect::<Vec<_>>(),
        &pick.iter().map(|&i| names[i]).collect::<Vec<_>>(),
    );
    set_rows(unsafe { draft.get() }, h.rows);
    let draft_meta = meta.gather(&pick).with_rules(
        meta.rules()
            .iter()
            .filter(|r| checked(r))
            .cloned()
            .collect(),
    );
    // The columns of `h` are stored forms, so only the constraints of the
    // types given are checked.
    let options = rtemis_r8::validate::Options {
        types_given: true,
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
        number_rules(&mut found.errors, &def.rules, meta.rules(), &checked);
        return problems(&found.errors).map(Err);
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
fn duplicate(x: SEXP) -> SEXP {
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

/// The facts of the columns of a new table, by column, each its facts by name.
type NewFacts = Vec<(String, Vec<(&'static str, String)>)>;

/// The facts that the key columns `keys` of the table `h` keep in a summary,
/// by key: the unit, the description, and the source name of each, as
/// `r8columns()` gives them, and its fact `of` where that column is a key
/// too. A key without facts is absent.
fn key_facts(h: &Held, keys: &[String]) -> NewFacts {
    let def = h.def();
    let mut out = Vec::new();
    for k in keys {
        let (unit, description, of, source_name) =
            match def.columns.iter().find(|c| c.name.as_str() == k) {
                Some(c) => (
                    c.unit.as_deref().map(str::to_string),
                    Some(c.description.to_string()),
                    None,
                    None,
                ),
                None => {
                    // The facts of an extra column, by its position in the
                    // value's metadata. spec: R8/class-system#table-metadata
                    let f = h
                        .names
                        .iter()
                        .position(|n| n == k)
                        .and_then(|i| h.meta.facts(i))
                        .cloned()
                        .unwrap_or_default();
                    (f.unit, f.description, f.of, f.source_name)
                }
            };
        let of = of.filter(|o| keys.contains(o));
        let parts: Vec<(&'static str, String)> = [
            ("unit", unit),
            ("description", description),
            ("of", of),
            ("source_name", source_name),
        ]
        .into_iter()
        .filter_map(|(name, text)| Some((name, text.filter(|t| !t.is_empty())?)))
        .collect();
        if !parts.is_empty() {
            out.push((k.clone(), parts));
        }
    }
    out
}

/// The facts `facts` as the list that `r8_table_new()` takes, of a list of
/// strings for each column, by name.
fn facts_list(facts: &NewFacts) -> Robj {
    List::from_pairs(facts.iter().map(|(k, parts)| {
        (
            k.as_str(),
            Robj::from(List::from_pairs(
                parts.iter().map(|(n, t)| (*n, Robj::from(t.as_str()))),
            )),
        )
    }))
    .into()
}

/// The type object of the columns of the table value `x`, as `r8schema()` gives
/// it: `type_table()` of each column with its exact type, unit, and description,
/// closed, with the rules of the value's type. An extra column has the type
/// that its vector holds as a column of a raven.
///
/// @param x An R8 table.
/// @return An `r8_field_type`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_schema(x: Robj) -> Result<Robj> {
    let h = Held::of(unsafe { x.get() }).map_err(fail)?;
    let def = h.def();
    let v = RView::Whole(unsafe { x.get() });
    let mut columns = Vec::with_capacity(h.names.len());
    for (i, k) in h.names.iter().enumerate() {
        if let Some(c) = def.columns.iter().find(|c| c.name.as_str() == k) {
            columns.push(c.clone());
            continue;
        }
        // An extra column's effective type and facts, by its position in the
        // value's metadata. spec: R8/class-system#table-metadata
        let cells = RView::Whole(h.column(i));
        let ty = rtemis_r8::access::column_type(&h.meta, i, k, None, v, cells)
            .map_err(|_| fail(format!("column `{k}` has no type of a column")))?
            .into_owned();
        let f = h.meta.facts(i).cloned().unwrap_or_default();
        columns.push(rtemis_r8::ir::ColumnDef {
            field: rtemis_r8::ir::FieldDef {
                name: rtemis_r8::name::Name::column(&**k).map_err(|e| fail(e.to_string()))?,
                ty,
                default: None,
                description: f.description.unwrap_or_default().into(),
                sensitive: false,
                unit: f.unit.map(String::into_boxed_str),
                resolve: None,
                inherited_from: None,
                extensions: None,
            },
            unique: false,
            required: true,
        });
    }
    let t = FieldType::Table {
        columns: columns.into_boxed_slice(),
        open: false,
        rules: def.rules.clone().into(),
    };
    let mut out = crate::irser::to_r(&t).map_err(|e| fail(e.to_string()))?;
    out.set_class(["r8_field_type"])?;
    Ok(out)
}

/// The type that the vector `col`, named `k`, gives a raven's column given no
/// type (`crate::rview::infer_column()`): a factor with every level of the
/// column, also one that no row holds.
fn extra_type(col: SEXP, k: &str) -> Result<FieldType> {
    crate::rview::infer_column(col)
        .ok_or_else(|| fail(format!("column `{k}` has no type of a column")))
}

/// The table value `x` in which each column that `facts` names has those facts
/// in place of its own.
///
/// @param x An R8 table.
/// @param facts Named list, or `NULL`: By column, a list of `unit`,
///   `description`, `of`, and `source_name`, each a string.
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
    for (name, f) in crate::rview::facts_by_name(unsafe { facts.get() }) {
        all.replace(&name, f);
    }
    if let Some(d) = all.refusal(|i| sexptype(h.column(i)) == SEXPTYPE::STRSXP, &s) {
        return Ok(refusal(&d));
    }
    with_facts(&h, &all.into_facts())
}

/// The columns of the table `h` with the facts that it holds of them, none for
/// a column that its type declares.
fn held_facts(h: &Held) -> Facts<'_> {
    Facts::new(
        h.names.iter().map(|n| &**n).collect(),
        (0..h.names.len())
            .map(|i| h.meta.facts(i).cloned().unwrap_or_default())
            .collect(),
    )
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

/// The refusal of the cells of the unique columns of `def` that repeat another
/// cell, in a result whose columns are `columns`, named `names`, of `rows`
/// rows; `None` where each unique column holds distinct values. The check reads
/// a draft of the unique columns alone, so a bind and a row index word one
/// problem `not_unique` alike, with the value and its row in the result. It
/// returns at once where `def` declares no unique column, and finds each
/// unique column through an index of `names`, so that its time grows with the
/// columns. spec: R8/raven#tables-of-many-columns
fn unique_problems(
    def: &TableDef,
    columns: &[SEXP],
    names: &[&str],
    rows: u64,
    docs: &rtemis_r8::compiled::Snapshot,
) -> Option<Result<Robj>> {
    if !def.columns.iter().any(|c| c.unique) {
        return None;
    }
    // The unique columns that the result holds, with their positions, in the
    // order of the declaration, which is their order in the result: the
    // declared columns of a table value lead it in that order.
    let at = NameIndex::new(names.len());
    let unique: Vec<(usize, &ColumnDef)> = def
        .columns
        .iter()
        .filter(|c| c.unique)
        .filter_map(|c| {
            at.find(c.name.as_str(), |i| names[i])
                .first()
                .map(|i| (i, c))
        })
        .collect();
    if unique.is_empty() {
        return None;
    }
    let draft = named_list(
        &unique.iter().map(|&(i, _)| columns[i]).collect::<Vec<_>>(),
        &unique.iter().map(|&(i, _)| names[i]).collect::<Vec<_>>(),
    );
    set_rows(unsafe { draft.get() }, rows);
    let ty = FieldType::Table {
        columns: unique.iter().map(|&(_, c)| c.clone()).collect(),
        open: false,
        rules: Box::default(),
    };
    let errors = with_cache(|cache| {
        validate_field_access(
            RView::Draft(unsafe { draft.get() }, "", None),
            &ty,
            docs,
            cache,
        )
    });
    (!errors.is_empty()).then(|| problems(&errors))
}

/// Each rule of `rules` as a refusal of a bind lists it: its ID, and its
/// condition as the text of the rule dialect, after the condition under which
/// it applies.
fn rule_texts(rules: &[rtemis_r8::ir::RuleDef]) -> Vec<(Option<String>, String)> {
    rules
        .iter()
        .map(|r| {
            let text =
                rtemis_r8::rules::text::text_in(&r.invariant, &rtemis_r8::problem::r::RSyntax);
            let text = match &r.when {
                Some(w) => format!(
                    "{text}, where {}",
                    rtemis_r8::rules::text::text_in(w, &rtemis_r8::problem::r::RSyntax)
                ),
                None => text,
            };
            (r.id.as_ref().map(|n| n.as_str().to_string()), text)
        })
        .collect()
}

/// The rows of the table values `xs`. It checks, per table and per column, that
/// the tables have one type, the same columns in one order, the same facts, and
/// the same column types, stored types, levels, and zones, since each column of
/// the result is one column of one type; these cost per column, not per cell. A
/// column of `type_factor_open()`, declared or stored, of levels that differ
/// takes the combined levels ([`combined_levels()`]), and each table's codes
/// are mapped to them; an ordered one is refused. It checks no values but those of a
/// unique column, the one constraint that values valid in each table can break
/// together. spec: R8/raven#operations
fn bind_rows(xs: &List) -> Result<Robj> {
    let s = RSyntax;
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
    let differing_in = |k: usize, column: &str, differs: &str, texts: Option<(String, String)>| {
        let (first, found) = texts.unzip();
        refusal(&Diagnostic::refusal(
            &TableRefusal::BindColumn {
                k: k as u64 + 1,
                column: column.to_string(),
                differs: differs.to_string(),
                first,
                found,
                received: received_of(unsafe { objects[k].get() }),
            },
            &s,
        ))
    };
    // A column whose type differs, with each value's type as the host writes
    // it: the declared type, the stored type, or that of its vector.
    let def = first.def();
    // The declared column of a name, found through the index of the declared
    // names. spec: R8/raven#tables-of-many-columns
    let declared_at = NameIndex::new(def.columns.len());
    let declared = |name: &str| -> Option<&ColumnDef> {
        declared_at
            .find(name, |j| def.columns[j].name.as_str())
            .first()
            .map(|j| &def.columns[j])
    };
    let type_text = |h: &Held, i: usize| -> String {
        let ty = declared(&h.names[i])
            .map(|c| c.ty.clone())
            .or_else(|| h.meta.stored_type(i).cloned())
            .or_else(|| crate::rview::infer_column(h.column(i)));
        ty.as_ref()
            .and_then(rtemis_r8::diagnostic::call::field_type)
            .map_or_else(
                || "another type".to_string(),
                |d| rtemis_r8::problem::Syntax::call(&s, &d),
            )
    };
    let differing_type = |k: usize, column: &str, i: usize| {
        differing_in(
            k,
            column,
            "type",
            Some((type_text(first, i), type_text(&held[k], i))),
        )
    };
    // The unordered columns of `type_factor_open()` that the type declares or
    // that the first value stores, whose levels a bind combines.
    let open_factor = |i: usize, name: &str| -> Option<bool> {
        let ty = declared(name)
            .map(|c| &c.ty)
            .or_else(|| first.meta.stored_type(i))?;
        match ty {
            FieldType::FactorOpen { ordered, .. } => Some(*ordered),
            FieldType::Option { inner } => match inner.as_ref() {
                FieldType::FactorOpen { ordered, .. } => Some(*ordered),
                _ => None,
            },
            _ => None,
        }
    };
    // The positions of the columns whose levels a bind combines, in order of
    // their first difference, each once by its mark in `combined`.
    let mut combine: Vec<usize> = Vec::new();
    let mut combined: Vec<bool> = Vec::new();
    for (k, h) in held.iter().enumerate().skip(1) {
        if h.q != first.q {
            return Ok(refusal(&Diagnostic::refusal(
                &TableRefusal::BindType {
                    k: k as u64 + 1,
                    type_name: h.q.to_string(),
                    first: first.q.to_string(),
                    received: received_of(unsafe { objects[k].get() }),
                },
                &s,
            )));
        }
        if !same_strings(h.names_of, first.names_of) {
            return Ok(refusal(&Diagnostic::refusal(
                &TableRefusal::BindColumns {
                    k: k as u64 + 1,
                    first: first.names.iter().map(|n| n.to_string()).collect(),
                    received: received_of(unsafe { objects[k].get() }),
                },
                &s,
            )));
        }
        // One list of the tables' own rules, which each table's rows satisfy,
        // each rule compared by its canonical text.
        // spec: R8/class-system#a-tables-own-rules
        if !rtemis_r8::hash::same_rules(h.meta.rules(), first.meta.rules()) {
            return Ok(refusal(&Diagnostic::refusal(
                &TableRefusal::BindRules {
                    k: k as u64 + 1,
                    first: rule_texts(first.meta.rules()),
                    found: rule_texts(h.meta.rules()),
                },
                &s,
            )));
        }
        // The facts of each column, and the type it stores.
        for (i, n) in first.names.iter().enumerate() {
            let (a, b) = (first.meta.facts(i), h.meta.facts(i));
            let differing = (a != b)
                .then(|| {
                    Fact::ALL.into_iter().find_map(|fact| {
                        let (a, b) = (a.and_then(|f| fact.of(f)), b.and_then(|f| fact.of(f)));
                        (a != b).then_some((fact, a, b))
                    })
                })
                .flatten();
            if let Some((fact, a, b)) = differing {
                return Ok(refusal(&Diagnostic::refusal(
                    &TableRefusal::BindFact {
                        k: k as u64 + 1,
                        column: n.to_string(),
                        fact: fact.name().to_string(),
                        first: a.map(str::to_string),
                        found: b.map(str::to_string),
                    },
                    &s,
                )));
            }
        }
        let (class, levels) = (crate::rview::sym_class(), crate::rview::sym_levels());
        for (i, n) in first.names.iter().enumerate() {
            let (a, b) = (first.column(i), h.column(i));
            if sexptype(a) != sexptype(b) || !same_strings(attr(a, class), attr(b, class)) {
                return Ok(differing_type(k, n, i));
            }
            if !same_strings(attr(a, levels), attr(b, levels)) {
                if open_factor(i, n) == Some(false) {
                    if combined.is_empty() {
                        combined = vec![false; first.names.len()];
                    }
                    if !std::mem::replace(&mut combined[i], true) {
                        combine.push(i);
                    }
                } else {
                    let (la, lb) = (attr_text(a, levels), attr_text(b, levels));
                    let texts = Some((levels_text(&la), levels_text(&lb)));
                    return Ok(differing_in(k, n, "levels", texts));
                }
            }
            // A date-time's zone is part of its type: `""` and no `tzone` are
            // one unset zone. spec: R8/raven#operations
            if inherits(a, "POSIXct") {
                let (za, zb) = (crate::rview::host_zone(a), crate::rview::host_zone(b));
                if za.name() != zb.name() {
                    let text =
                        |z: Option<&str>| z.map_or("unset".to_string(), |z| format!("\"{z}\""));
                    let texts = Some((text(za.name()), text(zb.name())));
                    return Ok(differing_in(k, n, "zone", texts));
                }
            }
            // A column of one type: the type that the metadata of each stores,
            // such as one that `r8to_raven(types = )` gives.
            if first.meta.stored_type(i) != h.meta.stored_type(i) {
                return Ok(differing_type(k, n, i));
            }
        }
    }
    let rows: usize = held.iter().map(|h| h.rows as usize).sum();
    if rows as u64 > MAX_ROWS {
        return Ok(refusal(&Diagnostic::refusal(
            &TableRefusal::BindRows {
                rows: rows as u64,
                limit: MAX_ROWS,
            },
            &s,
        )));
    }
    let parts: Vec<Vec<SEXP>> = (0..first.names.len())
        .map(|i| held.iter().map(|h| h.column(i)).collect())
        .collect();
    let all = parts.iter().flatten().copied();
    let writes = match crate::strings::writes_for(all)? {
        Ok(w) => w,
        Err(refused) => return Ok(refused),
    };
    let out = append(&parts, rows, writes);
    let columns: Vec<SEXP> = (0..parts.len())
        .map(|i| unsafe { VECTOR_ELT(out.get(), i as R_xlen_t) })
        .collect();
    for &i in &combine {
        let levels: Vec<Vec<Option<String>>> = held
            .iter()
            .map(|h| attr_text(h.column(i), crate::rview::sym_levels()))
            .collect();
        remap_codes(
            columns[i],
            &levels,
            &held.iter().map(|h| h.rows as usize).collect::<Vec<_>>(),
        );
    }
    let names: Vec<&str> = first.names.iter().map(|s| &**s).collect();
    // The values of each table are valid for the type, and binding keeps each
    // value and each row as it is, so the type's rules over rows hold: a row
    // rule reads a factor's cell as its label, which combined levels keep, and
    // no row rule reads levels. Only a unique column can fail, by a value that
    // two tables both hold; its column alone is checked, in a draft of the
    // unique columns with the rows of the result.
    if let Some(refused) = unique_problems(def, &columns, &names, rows as u64, &first.docs) {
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

/// The levels of a factor as a message writes them: each in double quotes, the
/// first eight, and the count where there are more.
fn levels_text(levels: &[Option<String>]) -> String {
    let shown: Vec<String> = levels
        .iter()
        .take(8)
        .map(|l| {
            l.as_deref()
                .map_or("NA".to_string(), |l| format!("\"{l}\""))
        })
        .collect();
    match levels.len() {
        n if n > 8 => format!("{}, ... ({n} levels)", shown.join(", ")),
        _ => shown.join(", "),
    }
}

/// The levels that a bind gives a factor column of tables whose levels are
/// `levels`, in the order of R's `c()` of factors: the first table's levels in
/// their order, then each level of a later table that is not yet among them, in
/// that table's order. spec: R8/raven#operations
fn combined_levels(levels: &[Vec<Option<String>>]) -> Vec<String> {
    let mut out: Vec<String> = Vec::new();
    let mut seen: std::collections::HashSet<String> = std::collections::HashSet::new();
    for l in levels.iter().flatten().flatten() {
        if seen.insert(l.clone()) {
            out.push(l.clone());
        }
    }
    out
}

/// Sets the combined levels on the bound factor column `col`, whose parts are
/// the tables' columns of the levels `levels` and of `rows` rows, one after
/// another, and maps each part's codes to the combined levels. The first
/// table's levels begin the combined levels, so its codes stay as they are;
/// a part whose levels are the combined levels' first ones also stays.
fn remap_codes(col: SEXP, levels: &[Vec<Option<String>>], rows: &[usize]) {
    let all = combined_levels(levels);
    let index: std::collections::HashMap<&str, i32> = all
        .iter()
        .enumerate()
        .map(|(k, l)| (l.as_str(), k as i32 + 1))
        .collect();
    let x = col;
    let codes = unsafe { crate::rview::slice_mut(INTEGER(x), xlen(x)) };
    let mut at = 0usize;
    for (part, &m) in levels.iter().zip(rows) {
        let map: Vec<i32> = part
            .iter()
            .map(|l| {
                l.as_deref()
                    .and_then(|l| index.get(l))
                    .copied()
                    .unwrap_or(i32::MIN)
            })
            .collect();
        let same = map.iter().enumerate().all(|(k, &c)| c == k as i32 + 1);
        if !same {
            for c in &mut codes[at..at + m] {
                if *c != i32::MIN {
                    *c = usize::try_from(*c - 1)
                        .ok()
                        .and_then(|k| map.get(k))
                        .copied()
                        .unwrap_or(i32::MIN);
                }
            }
        }
        at += m;
    }
    let names: Vec<&str> = all.iter().map(String::as_str).collect();
    let levels = character(&names);
    unsafe { extendr_ffi::Rf_setAttrib(x, crate::rview::sym_levels(), levels.get()) };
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
}

// SAFETY: a thread reads a part that no thread writes, and writes a range of a new
// vector that no other thread writes.
unsafe impl Send for Part {}
unsafe impl Sync for Part {}

impl Part {
    /// The elements of the part.
    fn len(&self) -> usize {
        match *self {
            Part::Doubles(_, _, m) | Part::Integers(_, _, m) => m,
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
/// through `SET_STRING_ELT()`.
fn append(columns: &[Vec<SEXP>], n: usize, writes: StringWrites) -> Robj {
    let mut out = NewColumns::with_capacity(columns.len());
    let mut parts: Vec<Part> = Vec::new();
    // Parts of character vectors held in memory: the strings, the new vector,
    // and the place in it.
    let mut texts: Vec<(&[Str], SEXP, usize)> = Vec::new();
    for column in columns {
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
            for &x in column {
                let m = xlen(x);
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
                    SEXPTYPE::INTSXP if !p.is_null() => {
                        parts.push(Part::Integers(p.cast(), INTEGER(v).add(at), m));
                    }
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
/// unset. spec: R8/raven#summaries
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

/// The errors `errors` with the texts of their faults in R's syntax.
fn in_r(errors: Vec<RuleError>) -> Vec<RuleError> {
    errors
        .into_iter()
        .map(|e| {
            let fault = (*e.fault).map_text(crate::fieldtype::in_r);
            RuleError::new(e.code, e.path, fault)
        })
        .collect()
}

/// The refusal of expressions of `names` that compute no column: a record, or,
/// for an expression without a value in some rows, `no_value`, the facts from
/// which R raises it with the keys of a group (`calc_refused()`): `column`,
/// `first_row` from 1, `count`, `cause`, `groups`, and `no_rows`, whether the
/// computation is over no rows (the aggregate of no rows of a pivot's cells).
fn not_computed_refusal(
    e: rtemis_r8::rules::calc::NotComputed,
    names: &[String],
    summary: bool,
    no_rows: bool,
) -> Robj {
    use rtemis_r8::rules::calc::{KeyError, NotComputed as N};
    let s = RSyntax;
    match e {
        N::Rule { at, errors } => refusal(&expression_problems(
            &[(Some(names[at].clone()), in_r(errors))],
            &s,
        )),
        N::Row {
            at,
            error,
            first_row,
        } => {
            let row = first_row.unwrap_or(error.row);
            let mut r: Robj = list!(
                message = error.cause.text(),
                no_value = list!(
                    column = names[at].clone(),
                    first_row = row as i32 + 1,
                    count = error.count as i32,
                    cause = error.cause.name(),
                    groups = summary,
                    no_rows = no_rows
                )
            )
            .into();
            let _ = r.set_class(["r8_refused"]);
            r
        }
        N::Key(KeyError::Repeated { name, at }) => refusal(
            &IndexRefusal {
                argument: "by".to_string(),
                part: IndexPart::Column,
                count: 0,
                fault: rtemis_r8::index::IndexFault::Repeated {
                    name: name.clone(),
                    at: at as u64,
                },
                index: Received::of(Object::Text),
                names: Vec::new(),
                one: false,
            }
            .record(&s),
        ),
        N::Key(KeyError::Unknown { name, columns }) => refusal(&Diagnostic::refusal(
            &UnknownColumn {
                received: Received {
                    text: Some(name.clone()),
                    ..Received::of(Object::Text)
                },
                name,
                columns,
            },
            &s,
        )),
        N::Key(KeyError::Unread { name, why }) => refusal(&Diagnostic::refusal(
            &TableRefusal::KeyUnread { name, why },
            &s,
        )),
        N::Memory(m) => refusal(&Diagnostic::refusal(&*m, &s)),
        N::Call {
            at,
            function,
            message,
            ..
        } => internal(
            &format!("the call of `{function}()` that computes `{}`", names[at]),
            &message,
        ),
        N::Table(m) => internal("the columns of the table", &m),
        N::Entry { at, errors } => refusal(&expression_problems(
            &[(names.get(at).cloned(), in_r(errors))],
            &s,
        )),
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

/// The columns that a computation gives: by column, its vector, its unit, and
/// whether its vector of doubles holds only finite numbers and missing cells;
/// and the first row of each group, from 1, `None` without keys.
struct Computed {
    columns: Vec<Robj>,
    units: Vec<Option<String>>,
    finite: Vec<bool>,
    first: Option<Vec<i32>>,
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

/// The columns of a summary, by column, in the order of the result: the
/// columns' names, vectors, units, and the column types of their
/// `calc(type = )`, `None` for a column without one.
struct SummaryColumns<'a> {
    names: &'a [String],
    vectors: Vec<SEXP>,
    units: &'a [Option<String>],
    types: &'a [Option<FieldType>],
}

/// The raven of a summary of the table `h`: the key columns `keys`, each the
/// cells of the first row of each group, `first`, from 1, `None` without
/// keys, with the type and the facts that a key keeps (`kept_key_type()`,
/// `key_facts()`); then the computed
/// columns `computed`, each with its unit. The result is a new table, checked
/// as one: its computed columns are new values, and its keys, one row for each
/// group, are checked with them. A column whose `calc()` names its type takes
/// it and is converted to it as `r8to_raven(types = )` converts. The problems
/// of its values are an `r8_problems` with `context`, the facts of their
/// message for R8's `table_result()`: `inputs`, the columns by name;
/// `type_name`, `R8::Raven`; `table`, `TRUE`; and `flags`, `"calc"`.
/// spec: R8/raven#summaries, R8/class-system#writes
fn summary_table(
    h: &Held,
    keys: &[String],
    first: Option<&[i32]>,
    computed: SummaryColumns<'_>,
) -> Result<std::result::Result<Robj, Robj>> {
    let from = keys
        .iter()
        .map(|k| {
            h.names
                .iter()
                .position(|n| n.as_ref() == k)
                .map(|i| h.column(i))
                .ok_or_else(|| fail(format!("the key `{k}` is no column of the table")))
        })
        .collect::<Result<Vec<SEXP>>>()?;
    let gathered = match first {
        Some(first) if !keys.is_empty() => {
            let writes = match crate::strings::writes_for(from.iter().copied())? {
                Ok(w) => w,
                Err(refused) => return Ok(Err(refused)),
            };
            let at: Vec<u32> = first.iter().map(|&r| (r - 1) as u32).collect();
            Some(gather(&from, &at, writes))
        }
        _ => None,
    };
    let mut names: Vec<&str> = keys.iter().map(String::as_str).collect();
    names.extend(computed.names.iter().map(String::as_str));
    let mut vectors: Vec<SEXP> = match &gathered {
        Some(g) => (0..keys.len())
            .map(|i| unsafe { VECTOR_ELT(g.get(), i as R_xlen_t) })
            .collect(),
        None => Vec::new(),
    };
    vectors.extend(computed.vectors.iter().copied());
    let columns = named_list(&vectors, &names);
    let mut facts = key_facts(h, keys);
    for (name, unit) in computed.names.iter().zip(computed.units) {
        if let Some(u) = unit {
            facts.push((name.clone(), vec![("unit", u.clone())]));
        }
    }
    let facts: Robj = if facts.is_empty() {
        ().into()
    } else {
        facts_list(&facts)
    };
    let mut given: HashMap<String, FieldType> = computed
        .names
        .iter()
        .zip(computed.types)
        .filter_map(|(n, t)| Some((n.clone(), t.clone()?)))
        .collect();
    let _explicit = (!given.is_empty()).then(Mode::explicit);
    // A key column keeps its type, as a pivot's id columns keep theirs.
    for k in keys {
        if let Some(t) = h
            .names
            .iter()
            .position(|n| n == k)
            .and_then(|i| kept_key_type(h, k, i))
        {
            given.insert(k.clone(), t.clone());
        }
    }
    let v = table_new(
        unsafe { columns.get() },
        &raven(),
        false,
        unsafe { facts.get() },
        given,
        unsafe { R_NilValue },
    )?;
    if !v.inherits("r8_problems") {
        return Ok(Ok(v));
    }
    let context = list!(
        inputs = columns,
        type_name = raven().to_string(),
        table = true,
        flags = "calc"
    );
    Ok(Err(with_members(v, &[("context", context.into())])))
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
    let refs: Vec<&rtemis_r8::ir::Logic> = c.computed.logic.iter().collect();
    let owned_names: Vec<String> = h.names.iter().map(|s| s.to_string()).collect();
    let key_names: Vec<String> = c.keys.iter().map(|k| k.to_string()).collect();
    let host = crate::typed_calls::RFunctions::new(
        &owned_names,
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
        &c.computed.types,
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
    let units: Vec<Option<String>> = out.columns.iter().map(|col| col.unit.clone()).collect();
    let first = out
        .groups
        .as_ref()
        .map(|g| g.shown.iter().map(|&r| r as i32 + 1).collect::<Vec<i32>>());
    let finite: Vec<bool> = out
        .columns
        .iter()
        .map(|col| col.non_finite == Some(rtemis_r8::rules::calc::NonFinite::default()))
        .collect();
    // The calls of bodies in R state their cost once the call's work is
    // done. spec: R8/raven#summaries
    crate::conversion::note_host_calls(rtemis_r8::diagnostic::host_calls::HostCalls {
        function: c.qname.to_string(),
        host: crate::message::HOST.to_string(),
        bodies: host.host_calls(),
    });
    hold.keep();
    (
        CalcDone::Done(Computed {
            columns,
            units,
            finite,
            first,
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
/// source of the setting. spec: R8/class-system#the-memory-of-a-call
fn grouping_budget<'f>(
    function: &'f str,
    keys: &[&str],
) -> std::result::Result<Option<rtemis_r8::memory::Budget<'f>>, Robj> {
    if keys.is_empty() {
        return Ok(None);
    }
    match crate::settings::memory_limit() {
        Ok(Ok(limit)) => Ok(Some(rtemis_r8::memory::Budget::new(function, limit))),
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
    let refs: Vec<&rtemis_r8::ir::Logic> = computed.logic.iter().collect();
    let label = label.map_or_else(|| computed.label(), str::to_string);
    let budget = grouping_budget(function, keys)?;
    let planned = match rtemis_r8::rules::calc::plan(
        RView::Whole(x),
        h.def(),
        keys,
        &refs,
        &computed.types,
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

/// The lines of the text of a plan, as `format()` gives them: the header with
/// the plan's headline `headline`, which is the first node's; a line for each
/// stage with its engine and its text, the engines aligned, in the plan's order;
/// the line that names the functions whose bodies in R run on R's thread, with
/// the call that writes the signature of a body in Rust; and, for a plan that
/// calls a function, the line of what a plan does not state. The stages' IDs
/// are the plan's nodes' (`as.data.frame()`).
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
    let texts = rtemis_r8::plan::stage_texts(&plan);
    let stages = &plan.nodes[plan.nodes.len().min(1)..];
    let engine = |n: &rtemis_r8::plan::Node| match n.meta.engine.as_deref() {
        Some("rust") => "Rust",
        Some(_) => "R",
        None => "NA",
    };
    let engine_width = stages.iter().map(|n| engine(n).len()).max().unwrap_or(0);
    let mut lines = vec![format!("<r8 plan> {headline}")];
    for (n, text) in stages.iter().zip(&texts) {
        lines.push(format!("  {:<engine_width$}  {text}", engine(n)));
    }
    let calls = |n: &rtemis_r8::plan::Node| n.kind.strip_prefix("r8.").unwrap_or(&n.kind) == "call";
    let mut in_r: Vec<&str> = Vec::new();
    for n in stages.iter().filter(|n| calls(n)) {
        if n.meta.language.as_deref() == Some("r")
            && let Some(f) = n.meta.function.as_deref()
            && !in_r.contains(&f)
        {
            in_r.push(f);
        }
    }
    if !in_r.is_empty() {
        let calls: Vec<String> = in_r
            .iter()
            .map(|f| format!("r8rust_signature({})", f.rsplit("::").next().unwrap_or(f)))
            .collect();
        lines.push(format!(
            "  A body in R runs on R's thread; {} writes the signature of its body in Rust.",
            calls.join(", ")
        ));
    }
    if stages.iter().any(calls) {
        lines.push(
            "  The plan does not state what a body in R does inside, or whether a body in Rust calls R."
                .to_string(),
        );
    }
    Ok(lines)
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
                .push(member("type").and_then(|t| crate::fieldtype::field_type(t).ok()));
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
    /// `reorder_levels` and `round_to_microsecond`.
    /// spec: R8/class-system#validation
    fn of_call(verbosity: i32, reorder_levels: bool, round_to_microsecond: bool) -> Mode {
        let mode = if verbosity == 0 { 2 } else { 0 };
        Mode(crate::conversion::r8_conversion_enter(
            mode,
            reorder_levels.into(),
            round_to_microsecond.into(),
            0,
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

/// The columns of the result of a dry run, as R8's `dry_run_columns()` gives
/// them: `name`; `from`, the column of `x` that each comes from, `NA` for a new
/// one; `type`; and `replaced`, whether the values of each are new.
fn result_columns(
    names: Vec<String>,
    from: Vec<Option<String>>,
    types: Vec<String>,
    replaced: Vec<bool>,
) -> Robj {
    let from: Strings = from
        .into_iter()
        .map(|f| f.map_or_else(Rstr::na, Rstr::from))
        .collect();
    List::from_pairs([
        ("name", Robj::from(names)),
        ("from", from.into()),
        ("type", Robj::from(types)),
        ("replaced", Robj::from(replaced)),
    ])
    .into()
}

/// The type of each key column `by` of the table `h` in a summary, which
/// keeps it (`kept_key_type()`), or else the type of its vector as
/// `r8columns()` writes the type of an extra column; `""` for a name that is
/// no column.
fn key_types(h: &Held, by: &[String]) -> Vec<String> {
    by.iter()
        .map(|key| {
            let i = h.names.iter().position(|n| n.as_ref() == key.as_str());
            i.and_then(|i| kept_key_type(h, key, i).cloned())
                .or_else(|| i.and_then(|i| extra_type(h.column(i), key).ok()))
                .map_or_else(String::new, |t| rtemis_r8::ir::notation::notation(&t))
        })
        .collect()
}

/// The type that the key column `k`, at `i`, of the table `h` keeps in a
/// summary, as a pivot's id columns keep theirs: its declared type, or the
/// type that the metadata stores for a column outside the type; `None` for
/// the default of its vector's kind, which the summary's raven gives it.
/// spec: R8/raven#summaries
fn kept_key_type<'h>(h: &'h Held, k: &str, i: usize) -> Option<&'h FieldType> {
    match h.def().columns.iter().find(|c| c.name.as_str() == k) {
        Some(c) => Some(&c.ty),
        None => h.meta.stored_type(i),
    }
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
}

impl CallColumns {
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
                    &in_r(errors),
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
/// every row or, where `summary`, each group of rows, and its unit: the
/// expressions are compiled against the types of the columns, and no cell is read
/// (`rules::calc::kinds()`). A computed column holds the type of its
/// `calc(type = )`, or else the default type of its kind, of a date-time in its
/// zone. `Err` holds the refusal of an expression.
fn calc_kinds(
    x: SEXP,
    h: &Held,
    computed: &CallColumns,
    summary: bool,
) -> std::result::Result<Vec<(FieldType, Option<String>)>, Robj> {
    let refs: Vec<&rtemis_r8::ir::Logic> = computed.logic.iter().collect();
    rtemis_r8::rules::calc::kinds(
        RView::Whole(x),
        h.def(),
        &refs,
        &computed.types,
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

/// What an `each()` selects among the columns of a table: the columns, in
/// selection order; the `each()` as R code; and each column that it
/// considers, with whether it selects the column and why.
struct EachColumns {
    selected: Vec<String>,
    text: String,
    considered: Vec<rtemis_r8::rules::each::Considered>,
}

/// What the `each()` whose IR is `each`, the member `expr` of an `r8_each`,
/// selects among the columns of the table `h`, whose value is `x`, resolved by
/// the core against the table's columns and base types without reading a cell
/// (`rules::calc::selection()`); `Err` holds the refusal of a selection that
/// does not fit the table, of the code `selection_problems`. spec:
/// R8/raven#selections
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
                    &rtemis_r8::diagnostic::tables::selection_problems(
                        &call,
                        &in_r(errors),
                        &RSyntax,
                    ),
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

/// The columns that the `each()` of the text `text` considers, `considered`,
/// as `CallColumns::members()` gives them, with the entry `NA`: a list of
/// `entry`, `each`, `column`, `selected`, and `left_out`.
fn each_selections(text: &str, considered: &[rtemis_r8::rules::each::Considered]) -> Robj {
    let k = considered.len();
    let left_out: Strings = considered
        .iter()
        .map(|c| c.left_out.map_or_else(Rstr::na, |w| Rstr::from(w.as_str())))
        .collect();
    list!(
        entry = vec![Rint::na(); k],
        each = vec![text; k],
        column = considered
            .iter()
            .map(|c| c.column.clone())
            .collect::<Vec<_>>(),
        selected = considered
            .iter()
            .map(|c| c.left_out.is_none())
            .collect::<Vec<_>>(),
        left_out = left_out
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
            extra_type(unsafe { VECTOR_ELT(l, i as R_xlen_t) }, "").map_or_else(
                |_| Rstr::na(),
                |t| Rstr::from(rtemis_r8::ir::notation::notation(&t)),
            )
        })
        .collect::<Strings>()
        .into()
}

extendr_module! {
    mod table;
    use cells;
    use column;
    use changes;
    use list;
    use join;
    use pivot;
    use reshape;
    fn r8_column_types;
    fn r8_table_new;
    fn r8_table_convert;
    fn r8_is_column_type;
    fn r8_table_get;
    fn r8_table_drop;
    fn r8_table_columns;
    fn r8_columns_value;
    fn r8_base_types;
    fn r8_table_schema;
    fn r8_table_rules;
    fn r8_table_to_raven;
    fn r8_table_copy;
    fn r8_table_set_facts;
    fn r8_table_sort;
    fn r8_table_bind;
    fn r8_threads;
    fn r8_set_math;
    fn r8_list_plan;
    fn r8_plan_text;
    fn r8_plan_lines;
    fn r8_text_hash;
}
