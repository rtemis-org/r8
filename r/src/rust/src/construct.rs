//! Construction of R8 values from R objects, in place.
//!
//! `r8_new_value()` validates the fields of a value through [`RView`], which
//! reads the R objects without copying, and assembles the value from them. A
//! field already in its stored form is kept by reference; a field in another
//! form that the validator admits is converted to the stored form, where the
//! validator's changes name it (`rtemis_r8::validate::Change`): an integer
//! vector for a double field, a whole double for an integer field, a `Date`
//! stored as integers, a named list for a map of scalars, a factor of the
//! declared levels in another order where the options reorder them, and a
//! date-time below the microsecond where the options round it; the call's
//! message states each (`crate::conversion`). A tibble or a data.table for a
//! table field is stored as a data.frame. The stored forms are listed in
//! `values.rs`.
//!
//! Each declared type's rules and patterns are compiled once, with the type,
//! in the registry's snapshot (`rtemis_r8::compiled::Snapshot`); the rules
//! that a raven holds of its own are kept between calls in a [`RuleCache`],
//! cleared when a declaration changes the registry.

use std::collections::HashMap;
use std::ffi::{CStr, c_char, c_int};
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, OnceLock};

use crate::checks::check_access;
use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{
    INTEGER, LOGICAL, R_xlen_t, REAL, Rf_allocVector, Rf_duplicate, Rf_mkCharLenCE, Rf_protect,
    Rf_setAttrib, Rf_unprotect, SET_STRING_ELT, SET_VECTOR_ELT, SEXPTYPE, STRING_ELT, VECTOR_ELT,
    cetype_t,
};
use rtemis_r8::access::Access;
use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::{Diagnostic, Object, Received};
use rtemis_r8::identity::Digest;
use rtemis_r8::ir::{FieldDef, FieldType, TypeDef, VariantKind};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::validate::{Change, Options, RuleCache, ValueError};

use crate::declare::registry;
use crate::rview::*;

/// Incremented by every change to the registry.
pub(crate) static GENERATION: AtomicU64 = AtomicU64::new(0);

/// Records a change to the registry, which clears the cache of [`with_cache`].
pub(crate) fn record_registry_change() {
    GENERATION.fetch_add(1, Ordering::Relaxed);
}

/// Incremented by every change that the resolution of a call reads: of a type,
/// a trait, or an impl, and of the functions that R holds for one. A typed
/// function and a codec leave it.
/// spec: R8/class-system#traits-equality-and-conformance-in-r
static DISPATCH: AtomicU64 = AtomicU64::new(0);

/// Records a change to the registry that the resolution of a call reads.
pub(crate) fn record_dispatch_change() {
    record_registry_change();
    DISPATCH.fetch_add(1, Ordering::Relaxed);
}

/// The generation at which R's dispatch cache and its memo of ancestors were
/// last emptied (`open_caches()` in `r/R/traits.R`): both hold what the registry
/// gives where it is [`DISPATCH`].
/// spec: R8/class-system#traits-equality-and-conformance-in-r
static CACHES_AT: AtomicU64 = AtomicU64::new(0);

/// Whether R's dispatch cache and its memo of ancestors hold what the registry
/// gives, for R8's C code; 1 or 0.
#[unsafe(no_mangle)]
pub extern "C" fn r8_c_caches_current() -> i32 {
    i32::from(CACHES_AT.load(Ordering::Relaxed) == DISPATCH.load(Ordering::Relaxed))
}

/// Records that R emptied its dispatch cache and its memo of ancestors.
///
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_caches_emptied() {
    CACHES_AT.store(DISPATCH.load(Ordering::Relaxed), Ordering::Relaxed);
}

/// The generation of dispatch, which each change of a type, a trait, an impl,
/// and the functions of an impl raises, for R8's C code.
#[unsafe(no_mangle)]
pub extern "C" fn r8_c_dispatch_generation() -> f64 {
    DISPATCH.load(Ordering::Relaxed) as f64
}

/// Raises the generation of dispatch, where R's functions of the impls changed.
///
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_raise_dispatch() {
    DISPATCH.fetch_add(1, Ordering::Relaxed);
}

/// Runs `f` with the cache of the rules that ravens hold of their own, for
/// the current registry.
///
/// `f` reads R objects, from which R may jump: an element method of an ALTREP
/// vector raises an error, or the user interrupts it. The cache is taken for
/// the call and the lock released, so a jump leaves an empty cache and no
/// lock held, where a held lock would block every later call.
pub(crate) fn with_cache<T>(f: impl FnOnce(&mut RuleCache) -> T) -> T {
    static CACHE: OnceLock<Mutex<(u64, RuleCache)>> = OnceLock::new();
    let m = CACHE.get_or_init(|| Mutex::new((0, RuleCache::new())));
    let g = GENERATION.load(Ordering::Relaxed);
    let mut cache = {
        let mut held = m.lock().unwrap_or_else(|e| e.into_inner());
        if held.0 != g {
            held.1.clear();
            held.0 = g;
        }
        std::mem::take(&mut held.1)
    };
    let out = f(&mut cache);
    let mut held = m.lock().unwrap_or_else(|e| e.into_inner());
    if held.0 == g {
        held.1 = cache;
    }
    out
}

/// An R object kept between calls; R runs these calls on one thread.
struct Kept(Robj);
// SAFETY: R8's native functions run on R's main thread only.
unsafe impl Send for Kept {}

/// The declared defaults decoded to R, by type, variant (`""` for a
/// struct), and field index.
type Defaults = HashMap<QualifiedName, HashMap<Box<str>, Vec<Option<Kept>>>>;

/// The R form of the declared default `d` of the field `k` of the type `q`,
/// of its variant `variant` for an enum (`""` for a struct), whose type is
/// `ft`: decoded from the registry once per registry generation and shared
/// by every value that takes it. A value that modifies the field copies it
/// first, since the cache holds a reference. The key names the field, not
/// the address of its declaration, which a replaced declaration can reuse.
pub(crate) fn default_r(
    d: &rtemis_r8::ir::Literal,
    ft: &FieldType,
    lookup: &dyn TypeLookup,
    field: (&QualifiedName, &str, usize),
) -> std::result::Result<SEXP, crate::literal::DecodeError> {
    static CACHE: OnceLock<Mutex<(u64, Defaults)>> = OnceLock::new();
    let (q, variant, k) = field;
    let m = CACHE.get_or_init(|| Mutex::new((0, HashMap::new())));
    let g = GENERATION.load(Ordering::Relaxed);
    {
        let mut guard = m.lock().unwrap_or_else(|e| e.into_inner());
        if guard.0 != g {
            guard.1.clear();
            guard.0 = g;
        }
        if let Some(Some(r)) = guard
            .1
            .get(q)
            .and_then(|v| v.get(variant))
            .and_then(|fields| fields.get(k))
        {
            return Ok(unsafe { r.0.get() });
        }
    }
    // Decoding allocates R objects, from which R may jump: no lock is held.
    let r = crate::literal::decode(d, ft, lookup)?;
    let s = unsafe { r.get() };
    let mut guard = m.lock().unwrap_or_else(|e| e.into_inner());
    let slots = guard
        .1
        .entry(q.clone())
        .or_default()
        .entry(variant.into())
        .or_default();
    if slots.len() <= k {
        slots.resize_with(k + 1, || None);
    }
    slots[k] = Some(Kept(r));
    Ok(s)
}

/// The declaration hash of the registered type `q`
/// (`identity::declaration_hash()`), computed once per registry change. The
/// cache is valid only for `lookup` the registry: a caller with another
/// lookup computes the hash directly.
pub(crate) fn registry_declaration_hash(q: &QualifiedName, lookup: &dyn TypeLookup) -> Digest {
    static CACHE: PerType<Digest> = OnceLock::new();
    per_type(&CACHE, q, || {
        rtemis_r8::identity::declaration_hash(q, lookup)
    })
}

/// The value declaration hash of a registered type, which documents hold, kept
/// as [`registry_declaration_hash`] keeps its own.
pub(crate) fn registry_value_hash(q: &QualifiedName, lookup: &dyn TypeLookup) -> Digest {
    static CACHE: PerType<Digest> = OnceLock::new();
    per_type(&CACHE, q, || {
        rtemis_r8::identity::value_declaration_hash(q, lookup)
    })
}

/// What each registered type has, such as a hash, at a generation of the
/// registry.
pub(crate) type PerType<T> = OnceLock<Mutex<(u64, HashMap<QualifiedName, T>)>>;

/// `(cache, type, f) -> T`: what `cache` holds for the type `q`, which `f` gives
/// once for a type and a generation. `f` reads no other entry of `cache`.
pub(crate) fn per_type<T: Copy>(cache: &PerType<T>, q: &QualifiedName, f: impl FnOnce() -> T) -> T {
    let m = cache.get_or_init(|| Mutex::new((0, HashMap::new())));
    let mut guard = m.lock().unwrap_or_else(|e| e.into_inner());
    let g = GENERATION.load(Ordering::Relaxed);
    if guard.0 != g {
        guard.1.clear();
        guard.0 = g;
    }
    if let Some(held) = guard.1.get(q) {
        return *held;
    }
    let found = f();
    guard.1.insert(q.clone(), found);
    found
}

fn fail(message: impl Into<String>) -> Error {
    Error::Other(message.into())
}

const NA_INT: i32 = i32::MIN;
const NA_REAL: f64 = f64::from_bits(0x7FF0_0000_0000_07A2);

/// Wraps a newly allocated object, which extendr then protects.
fn own(x: SEXP) -> Robj {
    unsafe { Robj::from_sexp(x) }
}

pub(crate) fn mkchar(s: &str) -> SEXP {
    unsafe { Rf_mkCharLenCE(s.as_ptr() as *const _, s.len() as i32, cetype_t::CE_UTF8) }
}

/// A character vector of `items`.
pub(crate) fn character(items: &[&str]) -> Robj {
    unsafe {
        let v = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, items.len() as R_xlen_t));
        for (i, s) in items.iter().enumerate() {
            SET_STRING_ELT(v, i as R_xlen_t, mkchar(s));
        }
        let r = own(v);
        Rf_unprotect(1);
        r
    }
}

pub(crate) fn set_attr(x: &Robj, name: SEXP, value: SEXP) {
    unsafe {
        Rf_setAttrib(x.get(), name, value);
    }
}

fn unwrap_option(ft: &FieldType) -> &FieldType {
    match ft {
        FieldType::Option { inner, .. } => inner,
        other => other,
    }
}

/// Whether every value of a date-time vector is a whole number of
/// microseconds, as the stored form holds it, and no value is `NaN`.
fn micros_exact(x: SEXP) -> bool {
    if unsafe { extendr_ffi::ALTREP(x) } == 0 {
        let cells = unsafe { crate::rview::slice(extendr_ffi::REAL(x) as *const f64, xlen(x)) };
        if rtemis_r8::access::whole_seconds_or_na(cells, rtemis_r8::access::EXACT_SECONDS) {
            return true;
        }
    }
    let mut exact = true;
    for_reals(x, 0, xlen(x), |_, v| {
        exact &= if v.is_nan() {
            is_na_real(v)
        } else {
            rtemis_r8::access::micros_of_seconds(v).is_some()
        };
    });
    exact
}

/// Whether `x` is an atomic vector in the stored form of the scalar type
/// `inner`, with `extra` other attributes.
fn atomic_ok(x: SEXP, inner: &FieldType, extra: usize) -> bool {
    let n = attrib_count(x);
    let t = sexptype(x);
    match inner {
        FieldType::Logical => t == SEXPTYPE::LGLSXP && n == extra,
        FieldType::Integer(_) | FieldType::Position => t == SEXPTYPE::INTSXP && n == extra,
        FieldType::Double(_) => t == SEXPTYPE::REALSXP && n == extra,
        FieldType::Character(_) => t == SEXPTYPE::STRSXP && n == extra,
        FieldType::Date => t == SEXPTYPE::REALSXP && class_is(x, &["Date"]) && n == extra + 1,
        FieldType::CivilDatetime => {
            t == SEXPTYPE::REALSXP && class_is(x, &["r8_civil_datetime"]) && n == extra + 1
        }
        // A stated zone is the vector's `tzone`; an unset zone is `""` or no
        // `tzone`, kept as given; an open declaration keeps the vector's zone,
        // whichever it is. spec: R8/class-system#values-in-r
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
            let tz = attr(x, sym_tzone());
            let zone_ok = match inner {
                FieldType::Posixct { zone: Some(z), .. } => {
                    attr_string(x, sym_tzone()).as_deref() == Some(&**z)
                }
                FieldType::PosixctOpen { .. } => {
                    is_null(tz) || attr_string(x, sym_tzone()).is_some()
                }
                _ => is_null(tz) || attr_string(x, sym_tzone()).as_deref() == Some(""),
            };
            t == SEXPTYPE::REALSXP
                && class_is(x, &["POSIXct", "POSIXt"])
                && zone_ok
                && n == extra + 1 + usize::from(!is_null(tz))
                && micros_exact(x)
        }
        _ => false,
    }
}

/// Whether the elements of `x` are those of its stored form as the scalar type
/// `inner`, whatever its attributes.
fn elements_ok(x: SEXP, inner: &FieldType) -> bool {
    let t = sexptype(x);
    match inner {
        FieldType::Logical => t == SEXPTYPE::LGLSXP,
        FieldType::Integer(_) | FieldType::Position => t == SEXPTYPE::INTSXP,
        FieldType::Double(_) | FieldType::Date | FieldType::CivilDatetime => t == SEXPTYPE::REALSXP,
        FieldType::Character(_) => t == SEXPTYPE::STRSXP,
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
            t == SEXPTYPE::REALSXP && micros_exact(x)
        }
        _ => false,
    }
}

/// Sets the attributes of the stored form of the scalar type `inner` on `x`,
/// built from the vector `source` where one vector gives every element, or
/// whose zone every element shares (a list of open date-times). A date-time
/// of a stated zone has that zone as its `tzone`; an open declaration keeps the
/// zone of `source` (decision "Nothing that construction changes is silent",
/// item 3); an unset zone, and an open one of no `source`, is `""`, or no
/// `tzone` where `source` has none, so that R reads back the vector it gave.
/// `x` is protected by the caller; each attribute is a character vector
/// protected until it is set, so that a column of dates or date-times makes
/// no `Robj`.
/// spec: R8/class-system#values-in-r, R8/raven#tables-of-many-columns
fn set_stored_attributes(x: SEXP, inner: &FieldType, source: Option<SEXP>) {
    let set = |name: SEXP, items: &[&str]| unsafe {
        let v = Rf_protect(crate::value::strings(items));
        Rf_setAttrib(x, name, v);
        Rf_unprotect(1);
    };
    match inner {
        FieldType::Date => set(sym_class(), &["Date"]),
        FieldType::CivilDatetime => set(sym_class(), &["r8_civil_datetime"]),
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
            set(sym_class(), &["POSIXct", "POSIXt"]);
            let kept = match inner {
                FieldType::PosixctOpen { .. } => source.and_then(|s| attr_string(s, sym_tzone())),
                _ => None,
            };
            match (inner, kept) {
                (FieldType::Posixct { zone: Some(z), .. }, _) => set(sym_tzone(), &[&**z]),
                (_, Some(z)) => set(sym_tzone(), &[&*z]),
                _ if source.is_some_and(|s| is_null(attr(s, sym_tzone()))) => {}
                _ => set(sym_tzone(), &[""]),
            }
        }
        _ => {}
    }
}

/// The stored form of the atomic vector `x` as the scalar type `inner`, whose
/// attributes or elements differ from those of `x`: a view of `x` where the
/// attributes alone differ, and a new vector otherwise, and always with
/// `own_vector`. The vector is unprotected: the caller protects it or stores
/// it in a protected object before the next allocation.
/// spec: R8/raven#tables-of-many-columns
fn stored_form(x: SEXP, inner: &FieldType, own_vector: bool) -> SEXP {
    if !own_vector
        && elements_ok(x, inner)
        && let Some(v) = crate::value::bare(x)
    {
        unsafe {
            // The view, protected while its attributes are set, which
            // allocates; unprotected when returned.
            Rf_protect(v);
            set_stored_attributes(v, inner, Some(x));
            Rf_unprotect(1);
        }
        return v;
    }
    build_atomic(inner, (0..xlen(x)).map(|i| (x, i)), Some(x))
}

/// An atomic vector in the stored form of the scalar type `inner`, from
/// elements of atomic vectors, with the attributes of `source`
/// (`set_stored_attributes()`). The vector is unprotected: the caller protects
/// it or stores it in a protected object before the next allocation.
/// spec: R8/raven#tables-of-many-columns
fn build_atomic(
    inner: &FieldType,
    items: impl ExactSizeIterator<Item = (SEXP, usize)>,
    source: Option<SEXP>,
) -> SEXP {
    let n = items.len() as R_xlen_t;
    let number = number_elt;
    unsafe {
        let v = match inner {
            FieldType::Logical => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::LGLSXP, n));
                for (k, (x, i)) in items.enumerate() {
                    *LOGICAL(v).add(k) = if sexptype(x) == SEXPTYPE::LGLSXP {
                        int_elt(x, i)
                    } else {
                        NA_INT
                    };
                }
                v
            }
            // R's positions, from 1, as R gave them.
            FieldType::Integer(_) | FieldType::Position => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::INTSXP, n));
                for (k, (x, i)) in items.enumerate() {
                    *INTEGER(v).add(k) = number(x, i).map_or(NA_INT, |d| d as i32);
                }
                v
            }
            FieldType::Character(_) => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, n));
                for (k, (x, i)) in items.enumerate() {
                    // A logical item is R's `NA`, the missing text.
                    let c = if sexptype(x) == SEXPTYPE::STRSXP {
                        STRING_ELT(x, i as R_xlen_t)
                    } else {
                        extendr_ffi::R_NaString
                    };
                    SET_STRING_ELT(v, k as R_xlen_t, c);
                }
                v
            }
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::REALSXP, n));
                for (k, (x, i)) in items.enumerate() {
                    *REAL(v).add(k) = match number(x, i) {
                        Some(s) if !s.is_nan() => rtemis_r8::access::micros_nearest(s) as f64 / 1e6,
                        _ => NA_REAL,
                    };
                }
                v
            }
            _ => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::REALSXP, n));
                for (k, (x, i)) in items.enumerate() {
                    *REAL(v).add(k) = match sexptype(x) {
                        SEXPTYPE::REALSXP => real_elt(x, i),
                        _ => number(x, i).unwrap_or(NA_REAL),
                    };
                }
                v
            }
        };
        // `v`, protected by `Rf_protect()` above while its attributes are set;
        // unprotected when returned.
        set_stored_attributes(v, inner, source);
        Rf_unprotect(1);
        v
    }
}

/// The stored R form of a computed value of the field type `ft`: a scalar
/// as a length-one vector, an array as a vector of the element type.
pub(crate) fn scalar_to_r(v: &rtemis_r8::rules::Scalar, ft: &FieldType) -> Result<Robj> {
    use rtemis_r8::rules::Scalar;
    let inner = unwrap_option(ft);
    let (element, items): (&FieldType, Vec<&Scalar>) = match (inner, v) {
        (_, Scalar::Null) => return Ok(null_of(ft)),
        (FieldType::Vec { element, .. }, Scalar::Array(a)) => {
            (unwrap_option(element), a.iter().collect())
        }
        (_, Scalar::Array(_)) => {
            return Err(fail("a computed array for a field that is not a vector"));
        }
        (t, s) => (t, vec![s]),
    };
    let n = items.len() as R_xlen_t;
    unsafe {
        let x = match element {
            FieldType::Logical => {
                let x = Rf_protect(Rf_allocVector(SEXPTYPE::LGLSXP, n));
                for (i, s) in items.iter().enumerate() {
                    *LOGICAL(x).add(i) = match s {
                        Scalar::Bool(b) => i32::from(*b),
                        _ => NA_INT,
                    };
                }
                x
            }
            FieldType::Integer(_) => {
                let x = Rf_protect(Rf_allocVector(SEXPTYPE::INTSXP, n));
                for (i, s) in items.iter().enumerate() {
                    *INTEGER(x).add(i) = match s {
                        Scalar::Num(d) if d.is_finite() => *d as i32,
                        _ => NA_INT,
                    };
                }
                x
            }
            // A computed position, from 0, handed to R from 1.
            FieldType::Position => {
                let x = Rf_protect(Rf_allocVector(SEXPTYPE::INTSXP, n));
                for (i, s) in items.iter().enumerate() {
                    *INTEGER(x).add(i) = match s {
                        Scalar::Num(d) if d.is_finite() => {
                            (*d as i64 + crate::rview::R_POSITION_BASE) as i32
                        }
                        _ => NA_INT,
                    };
                }
                x
            }
            FieldType::Character(_) => {
                let x = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, n));
                for (i, s) in items.iter().enumerate() {
                    if let Scalar::Str(t) = s {
                        SET_STRING_ELT(x, i as R_xlen_t, mkchar(t));
                    } else {
                        SET_STRING_ELT(x, i as R_xlen_t, extendr_ffi::R_NaString);
                    }
                }
                x
            }
            _ => {
                let x = Rf_protect(Rf_allocVector(SEXPTYPE::REALSXP, n));
                for (i, s) in items.iter().enumerate() {
                    *REAL(x).add(i) = match (element, s) {
                        (FieldType::Date, Scalar::Date(d)) => *d as f64,
                        (FieldType::CivilDatetime, Scalar::Civil(m)) => *m as f64,
                        (
                            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. },
                            Scalar::DateTime(m),
                        ) => *m as f64 / 1e6,
                        (_, Scalar::Num(d)) => *d,
                        _ => NA_REAL,
                    };
                }
                x
            }
        };
        set_stored_attributes(x, element, None);
        let r = own(x);
        Rf_unprotect(1);
        Ok(r)
    }
}

/// The stored form of an atomic vector of the scalar type `inner`, or
/// `None` when `x` is in it. With `own_vector`, the stored form shares no vector.
/// The vector is unprotected: the caller protects it or stores it in a
/// protected object before the next allocation, as a table's columns are held
/// in one protected list (`crate::table::NewColumns`).
/// spec: R8/raven#tables-of-many-columns
pub(crate) fn atomic(x: SEXP, inner: &FieldType, own_vector: bool) -> Option<SEXP> {
    (!atomic_ok(x, inner, 0)).then(|| stored_form(x, inner, own_vector))
}

/// The missing value of one value of the scalar type `inner`, R's form of the
/// `null` of `optional(inner)`: the typed `NA` with the attributes of
/// `inner`'s stored form, such as a `Date`'s class and a date-time's zone.
/// spec: R8/class-system#values-in-r
pub(crate) fn missing_value(inner: &FieldType) -> Robj {
    unsafe {
        let na = Rf_protect(Rf_allocVector(SEXPTYPE::LGLSXP, 1));
        *LOGICAL(na) = NA_INT;
        let r = own(build_atomic(inner, std::iter::once((na, 0)), None));
        Rf_unprotect(1);
        r
    }
}

/// The formal of a constructor's or a function's parameter whose default is
/// the missing value of one value of the scalar type `inner`, as R prints it
/// in a signature: `NA`, `NA_integer_`, `NA_real_`, `NA_character_`,
/// `as.Date(NA)`, `as.POSIXct(NA, tz = "UTC")` for a stated zone and
/// `as.POSIXct(NA)` for another, and the stored missing value of a civil
/// date-time. spec: R8/class-system#values-in-r
pub(crate) fn missing_formal(inner: &FieldType) -> Robj {
    use extendr_ffi::{R_NaReal, R_NaString, R_NilValue, Rf_cons, Rf_install, Rf_lcons, SET_TAG};
    unsafe {
        // A vector of one element, set by `set`, protected.
        let one = |t: SEXPTYPE, set: &dyn Fn(SEXP)| {
            let v = Rf_protect(Rf_allocVector(t, 1));
            set(v);
            v
        };
        let na = || one(SEXPTYPE::LGLSXP, &|v| *LOGICAL(v) = NA_INT);
        let call = |f: &std::ffi::CStr, args: SEXP| Rf_lcons(Rf_install(f.as_ptr()), args);
        let (x, n) = match inner {
            FieldType::Logical => (na(), 1),
            FieldType::Integer(_) | FieldType::Position => {
                (one(SEXPTYPE::INTSXP, &|v| *INTEGER(v) = NA_INT), 1)
            }
            FieldType::Double(_) => (one(SEXPTYPE::REALSXP, &|v| *REAL(v) = R_NaReal), 1),
            FieldType::Character(_) => (
                one(SEXPTYPE::STRSXP, &|v| SET_STRING_ELT(v, 0, R_NaString)),
                1,
            ),
            FieldType::Date => {
                let args = Rf_protect(Rf_cons(na(), R_NilValue));
                (Rf_protect(call(c"as.Date", args)), 3)
            }
            FieldType::Posixct { zone: Some(z), .. } => {
                let tz = one(SEXPTYPE::STRSXP, &|v| SET_STRING_ELT(v, 0, mkchar(z)));
                let rest = Rf_protect(Rf_cons(tz, R_NilValue));
                SET_TAG(rest, Rf_install(c"tz".as_ptr()));
                let args = Rf_protect(Rf_cons(na(), rest));
                (Rf_protect(call(c"as.POSIXct", args)), 5)
            }
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                let args = Rf_protect(Rf_cons(na(), R_NilValue));
                (Rf_protect(call(c"as.POSIXct", args)), 3)
            }
            _ => return missing_value(inner),
        };
        let r = own(x);
        Rf_unprotect(n);
        r
    }
}

/// R's form of the `null` of the field type `ft`: [`missing_value`] where
/// `ft` is an option of a scalar type, and `NULL` otherwise.
pub(crate) fn null_of(ft: &FieldType) -> Robj {
    match ft {
        FieldType::Option { inner, .. } if inner.is_scalar() => missing_value(inner),
        _ => ().into(),
    }
}

/// The stored form of a valid value `x` of the field type `ft`, or `None`
/// when `x` is in it; `NULL` at an option of a scalar type is stored as its
/// missing value.
pub(crate) fn normalize(x: SEXP, ft: &FieldType, lookup: &dyn TypeLookup) -> Result<Option<Robj>> {
    if is_null(x) {
        return Ok(match ft {
            FieldType::Option { inner, .. } if inner.is_scalar() => Some(missing_value(inner)),
            _ => None,
        });
    }
    Ok(match ft {
        FieldType::Option { inner, .. } => return normalize(x, inner, lookup),
        FieldType::Logical
        | FieldType::Integer(_)
        | FieldType::Position
        | FieldType::Double(_)
        | FieldType::Character(_)
        | FieldType::Date
        | FieldType::Posixct { .. }
        | FieldType::PosixctOpen { .. }
        | FieldType::CivilDatetime => atomic(x, ft, false).map(own),
        FieldType::Raw
        | FieldType::HostClass { .. }
        | FieldType::Named { .. }
        | FieldType::Dyn { .. }
        | FieldType::Subtype { .. } => None,
        FieldType::Vec { element, .. } => {
            let inner = unwrap_option(element);
            if inner.is_scalar() {
                atomic(x, inner, false).map(own)
            } else {
                list_items(x, element, lookup)?
            }
        }
        FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
            let (levels, ordered) = ft.factor_parts().unwrap_or((None, false));
            factor(x, levels, ordered, false).map(own)
        }
        FieldType::BtreeMap { value, .. } => map(x, value, false, lookup)?,
        FieldType::IndexMap { value, .. } => map(x, value, true, lookup)?,
        FieldType::SemiStructured => semi_structured(x),
        FieldType::Matrix { element, .. } | FieldType::Array { element, .. } => {
            dense(x, unwrap_option(element))
        }
        FieldType::MatrixOf { of } => match lookup.find(of) {
            Some(TypeDef::Struct(s)) => match s.fields.first() {
                Some(f) => dense(x, unwrap_option(&f.ty)),
                None => None,
            },
            _ => None,
        },
        FieldType::SparseMatrix { .. } => sparse(x)?,
        FieldType::Table { columns, .. } => table(x, columns)?,
        FieldType::TableOf { of } => match lookup.find(of) {
            Some(TypeDef::Struct(s)) => table(x, &s.fields)?,
            _ => None,
        },
    })
}

/// A list whose items are normalized one by one.
fn list_items(x: SEXP, element: &FieldType, lookup: &dyn TypeLookup) -> Result<Option<Robj>> {
    let n = xlen(x);
    let mut changed: Vec<(usize, Robj)> = Vec::new();
    for i in 0..n {
        let item = unsafe { VECTOR_ELT(x, i as R_xlen_t) };
        if let Some(r) = normalize(item, element, lookup)? {
            changed.push((i, r));
        }
    }
    if changed.is_empty() && attrib_count(x) == 0 {
        return Ok(None);
    }
    unsafe {
        let v = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, n as R_xlen_t));
        for i in 0..n {
            SET_VECTOR_ELT(v, i as R_xlen_t, VECTOR_ELT(x, i as R_xlen_t));
        }
        for (i, r) in &changed {
            SET_VECTOR_ELT(v, *i as R_xlen_t, r.get());
        }
        let r = own(v);
        Rf_unprotect(1);
        Ok(Some(r))
    }
}

/// The stored form of the factor `x` of the levels `declared`, or of its own
/// levels without them, its codes mapped by label, or `None` when `x` is in
/// it; a character vector of labels of `declared`, and R's logical `NA`, are
/// stored as the factor of those levels. With `own_vector`, the stored form shares no vector. The vector is
/// unprotected: the caller protects it or stores it in a protected object
/// before the next allocation, as a table's columns are held in one protected
/// list (`crate::table::NewColumns`).
/// spec: R8/raven#tables-of-many-columns
pub(crate) fn factor(
    x: SEXP,
    declared: Option<&[Box<str>]>,
    ordered: bool,
    own_vector: bool,
) -> Option<SEXP> {
    let class: &[&str] = if ordered {
        &["ordered", "factor"]
    } else {
        &["factor"]
    };
    // A character vector of labels, which the validator admits for declared
    // levels: each text stored as the code of the level it names.
    // spec: R8/class-system#validation
    if sexptype(x) == SEXPTYPE::STRSXP {
        return declared.map(|d| texts_to_factor(x, d, class));
    }
    // R's logical `NA`, which the validator admits for declared levels: each
    // a missing cell, and `logical(0)` the empty factor.
    // spec: R8/class-system#values-in-r
    if crate::rview::factor_na_alone(x, declared) {
        return declared.map(|d| coded_factor(xlen(x), d, class, |codes| codes.fill(NA_INT)));
    }
    let levels = attr(x, sym_levels());
    let current: Vec<String> = strings(levels)
        .into_iter()
        .map(|l| l.map(|s| s.into_owned()).unwrap_or_default())
        .collect();
    let same_levels = declared.is_none_or(|d| {
        d.len() == current.len() && d.iter().zip(&current).all(|(a, b)| **a == **b)
    });
    if same_levels && class_is(x, class) && attrib_count(x) == 2 {
        return None;
    }
    let map: Vec<i32> = match declared {
        Some(d) => {
            let index: std::collections::HashMap<&str, i32> = d
                .iter()
                .enumerate()
                .map(|(k, l)| (&**l, k as i32 + 1))
                .collect();
            current
                .iter()
                .map(|l| index.get(l.as_str()).copied().unwrap_or(NA_INT))
                .collect()
        }
        None => (1..=current.len() as i32).collect(),
    };
    let n = xlen(x);
    let same_codes =
        sexptype(x) == SEXPTYPE::INTSXP && map.iter().enumerate().all(|(i, &c)| c == i as i32 + 1);
    let shared = (same_codes && !own_vector)
        .then(|| crate::value::bare(x))
        .flatten();
    unsafe {
        let v = match shared {
            Some(v) => Rf_protect(v),
            None => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::INTSXP, n as R_xlen_t));
                let out = crate::rview::slice_mut(INTEGER(v), n);
                for_ints(x, 0, n, |k, c| {
                    out[k] = c
                        .checked_sub(1)
                        .and_then(|i| usize::try_from(i).ok())
                        .and_then(|i| map.get(i).copied())
                        .unwrap_or(NA_INT);
                });
                v
            }
        };
        // `v`, protected by `Rf_protect()` above, until `with_levels()` ends it.
        let lv: Vec<&str> = match declared {
            Some(d) => d.iter().map(|l| &**l).collect(),
            None => current.iter().map(String::as_str).collect(),
        };
        Some(with_levels(v, &lv, class))
    }
}

/// The factor of the levels `declared` and the class `class` of the character
/// vector `x`, whose texts name declared levels: each text stored as the code
/// of its level, `NA` as a missing cell, each distinct string of R's cache
/// looked up once. The vector is unprotected, as [`factor()`] returns it.
/// spec: R8/class-system#validation
fn texts_to_factor(x: SEXP, declared: &[Box<str>], class: &[&str]) -> SEXP {
    let index: HashMap<&str, i32> = declared
        .iter()
        .enumerate()
        .map(|(k, l)| (&**l, k as i32 + 1))
        .collect();
    let mut by_string: HashMap<SEXP, i32> = HashMap::new();
    coded_factor(xlen(x), declared, class, |out| {
        for (i, o) in out.iter_mut().enumerate() {
            let c = unsafe { STRING_ELT(x, i as R_xlen_t) };
            *o = if c == unsafe { extendr_ffi::R_NaString } {
                NA_INT
            } else {
                *by_string.entry(c).or_insert_with(|| {
                    string_elt(x, i)
                        .and_then(|t| index.get(t.as_ref()).copied())
                        .unwrap_or(NA_INT)
                })
            };
        }
    })
}

/// The factor of `n` cells, of the levels `declared` and the class `class`,
/// whose codes `fill` writes. The vector is unprotected, as [`factor()`]
/// returns it.
fn coded_factor(
    n: usize,
    declared: &[Box<str>],
    class: &[&str],
    fill: impl FnOnce(&mut [i32]),
) -> SEXP {
    let levels: Vec<&str> = declared.iter().map(|l| &**l).collect();
    unsafe {
        let v = Rf_protect(Rf_allocVector(SEXPTYPE::INTSXP, n as R_xlen_t));
        fill(crate::rview::slice_mut(INTEGER(v), n));
        with_levels(v, &levels, class)
    }
}

/// The integer vector `v` with the levels `levels` and the class `class`. The
/// caller protects `v` by `Rf_protect()`, which this ends: the vector returned
/// is unprotected.
unsafe fn with_levels(v: SEXP, levels: &[&str], class: &[&str]) -> SEXP {
    unsafe {
        let levels = Rf_protect(crate::value::strings(levels));
        Rf_setAttrib(v, sym_levels(), levels);
        let class_names = Rf_protect(crate::value::strings(class));
        Rf_setAttrib(v, sym_class(), class_names);
        Rf_unprotect(3);
        v
    }
}

/// A `type_btree_map()` (`ordered = false`), stored with its keys sorted, as a named
/// atomic vector for scalar values and a named list otherwise; or an
/// `type_index_map()`, stored as a named list in its order.
fn map(x: SEXP, value: &FieldType, ordered: bool, lookup: &dyn TypeLookup) -> Result<Option<Robj>> {
    let names = attr(x, sym_names());
    let keys: Vec<String> = strings(names)
        .into_iter()
        .map(|k| {
            k.map(|s| s.into_owned())
                .unwrap_or_else(|| "NA".to_string())
        })
        .collect();
    let mut order: Vec<usize> = (0..keys.len()).collect();
    if !ordered {
        order.sort_by(|&a, &b| keys[a].as_bytes().cmp(keys[b].as_bytes()));
    }
    let sorted = order.iter().enumerate().all(|(i, &k)| i == k);
    let inner = unwrap_option(value);
    let atomic_store = !ordered && inner.is_scalar();
    let input_list = sexptype(x) == SEXPTYPE::VECSXP;
    let sorted_keys: Vec<&str> = order.iter().map(|&k| keys[k].as_str()).collect();
    if atomic_store {
        if !input_list && sorted && atomic_ok(x, inner, 1) {
            return Ok(None);
        }
        let items: Vec<(SEXP, usize)> = order
            .iter()
            .map(|&k| {
                if input_list {
                    (unsafe { VECTOR_ELT(x, k as R_xlen_t) }, 0)
                } else {
                    (x, k)
                }
            })
            .collect();
        // A list of open date-times gives the vector the zone of its items,
        // which the validator holds to one (`zones_differ`): the zone of the
        // first item that states one, or no `tzone` where none does.
        // spec: R8/class-system#values-in-r
        let source = if !input_list {
            Some(x)
        } else if matches!(inner, FieldType::PosixctOpen { .. }) {
            let item = |&(e, _): &(SEXP, usize)| e;
            items
                .iter()
                .map(item)
                .find(|&e| attr_string(e, sym_tzone()).is_some())
                .or_else(|| items.first().map(item))
        } else {
            None
        };
        let r = own(build_atomic(inner, items.into_iter(), source));
        set_attr(&r, sym_names(), unsafe { character(&sorted_keys).get() });
        return Ok(Some(r));
    }
    // A named list, its items normalized; an atomic input becomes a list of
    // length-one vectors.
    let n = order.len();
    let mut items: Vec<Robj> = Vec::with_capacity(n);
    let mut changed = !input_list || !sorted || attrib_count(x) != 1;
    for &k in &order {
        let item = if input_list {
            let e = unsafe { VECTOR_ELT(x, k as R_xlen_t) };
            match normalize(e, value, lookup)? {
                Some(r) => {
                    changed = true;
                    r
                }
                None => unsafe { Robj::from_sexp(e) },
            }
        } else if RView::Elem(x, k).is_absent() {
            null_of(value)
        } else {
            own(build_atomic(inner, [(x, k)].into_iter(), Some(x)))
        };
        items.push(item);
    }
    if !changed {
        return Ok(None);
    }
    unsafe {
        let v = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, n as R_xlen_t));
        for (i, r) in items.iter().enumerate() {
            SET_VECTOR_ELT(v, i as R_xlen_t, r.get());
        }
        let r = own(v);
        Rf_unprotect(1);
        set_attr(&r, sym_names(), character(&sorted_keys).get());
        Ok(Some(r))
    }
}

/// A `type_semi_structured()` value: atomic values without attributes, an integer
/// stored as an integer, and lists with their names only, the names of each
/// map in code-point order. spec: R8/class-system#free-form-values
fn semi_structured(x: SEXP) -> Option<Robj> {
    match sexptype(x) {
        SEXPTYPE::LGLSXP | SEXPTYPE::INTSXP | SEXPTYPE::STRSXP | SEXPTYPE::REALSXP
            if attrib_count(x) == 0 =>
        {
            None
        }
        SEXPTYPE::LGLSXP => Some(own(build_atomic(
            &FieldType::Logical,
            [(x, 0)].into_iter(),
            None,
        ))),
        SEXPTYPE::STRSXP => Some(own(build_atomic(
            &FieldType::Character(Default::default()),
            [(x, 0)].into_iter(),
            None,
        ))),
        SEXPTYPE::REALSXP => Some(own(build_atomic(
            &FieldType::Double(Default::default()),
            [(x, 0)].into_iter(),
            None,
        ))),
        SEXPTYPE::INTSXP => Some(own(build_atomic(
            &FieldType::Integer(Default::default()),
            [(x, 0)].into_iter(),
            None,
        ))),
        SEXPTYPE::VECSXP => {
            let n = xlen(x);
            let names = attr(x, sym_names());
            let extra = attrib_count(x) - usize::from(!is_null(names));
            let keys = strings(names);
            let key = |i: usize| keys[i].as_deref().unwrap_or_default();
            let mut order: Vec<usize> = (0..n).collect();
            if keys.len() == n {
                order.sort_by(|&a, &b| key(a).cmp(key(b)));
            }
            let sorted = order.iter().enumerate().all(|(i, &k)| i == k);
            let changed: Vec<Option<Robj>> = (0..n)
                .map(|i| semi_structured(unsafe { VECTOR_ELT(x, i as R_xlen_t) }))
                .collect();
            if sorted && extra == 0 && changed.iter().all(Option::is_none) {
                return None;
            }
            unsafe {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, n as R_xlen_t));
                for (to, &from) in order.iter().enumerate() {
                    let item = match &changed[from] {
                        Some(r) => r.get(),
                        None => VECTOR_ELT(x, from as R_xlen_t),
                    };
                    SET_VECTOR_ELT(v, to as R_xlen_t, item);
                }
                let r = own(v);
                Rf_unprotect(1);
                if sorted {
                    if !is_null(names) {
                        set_attr(&r, sym_names(), names);
                    }
                } else {
                    let k = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, n as R_xlen_t));
                    for (to, &from) in order.iter().enumerate() {
                        SET_STRING_ELT(k, to as R_xlen_t, STRING_ELT(names, from as R_xlen_t));
                    }
                    set_attr(&r, sym_names(), k);
                    Rf_unprotect(1);
                }
                Some(r)
            }
        }
        _ => None,
    }
}

/// A matrix or array: its data in the stored form of `inner`, `dim`, and
/// `dimnames` without names.
fn dense(x: SEXP, inner: &FieldType) -> Option<Robj> {
    let dn = attr(x, sym_dimnames());
    let has_dn = !is_null(dn);
    let dn_named = has_dn && !is_null(attr(dn, sym_names()));
    if !dn_named && atomic_ok(x, inner, 1 + usize::from(has_dn)) {
        return None;
    }
    let r = own(stored_form(x, inner, false));
    set_attr(&r, sym_dim(), attr(x, sym_dim()));
    if has_dn {
        set_attr(&r, sym_dimnames(), unsafe { without_names(dn).get() });
    }
    Some(r)
}

/// A list of the elements of the list `x`, without its attributes.
fn without_names(x: SEXP) -> Robj {
    let n = xlen(x);
    let v = own(unsafe { Rf_allocVector(SEXPTYPE::VECSXP, n as R_xlen_t) });
    for i in 0..n {
        unsafe { SET_VECTOR_ELT(v.get(), i as R_xlen_t, VECTOR_ELT(x, i as R_xlen_t)) };
    }
    v
}

/// A `dgCMatrix`, stored with the names of its dimensions, without names of
/// their list, and without its cached factorizations.
fn sparse(x: SEXP) -> Result<Option<Robj>> {
    let slot = |n: &std::ffi::CStr| attr(x, unsafe { extendr_ffi::Rf_install(n.as_ptr()) });
    let dimnames = slot(c"Dimnames");
    if is_null(attr(dimnames, sym_names())) && xlen(slot(c"factors")) == 0 {
        return Ok(None);
    }
    let robj = |n: &std::ffi::CStr| unsafe { Robj::from_sexp(slot(n)) };
    let f = R!("R8:::new_dgc")?;
    let f = f.as_function().ok_or_else(|| fail("R8:::new_dgc"))?;
    let r = crate::rust_stored::unscoped(|| {
        f.call(pairlist!(
            robj(c"i"),
            robj(c"p"),
            robj(c"x"),
            robj(c"Dim"),
            without_names(dimnames)
        ))
    })?;
    Ok(Some(r))
}

/// A table, stored as a `data.frame` of its own with the compact row names
/// `c(NA, -n)` and its columns in their stored forms: the columns of a data frame
/// as they are, and copies of those of a data.table, whose functions change a
/// column in place. A list of its own keeps `setDT()` of the data frame given from
/// the value's.
fn table<C: rtemis_r8::ir::Column>(x: SEXP, columns: &[C]) -> Result<Option<Robj>> {
    // A table value holds its rows in its columns; a data frame in its row names.
    let n = if crate::rview::is_table_value(x) {
        crate::rview::list_rows(x)
    } else {
        crate::rview::data_frame_rows(x)
    } as i32;
    let names = attr(x, sym_names());
    let k = xlen(x);
    let by_reference = inherits(x, "data.table");
    // The columns first, each held as it is made, and the list last
    // (`NewColumns`). spec: R8/raven#tables-of-many-columns
    let mut held = crate::table::NewColumns::with_capacity(k);
    // Each column's declaration, found through the index of the declared
    // names. spec: R8/raven#tables-of-many-columns
    let declared = rtemis_r8::name_index::NameIndex::new(columns.len());
    for i in 0..k {
        let col = unsafe { VECTOR_ELT(x, i as R_xlen_t) };
        let name = string_elt(names, i);
        let found = name.as_deref().and_then(|n| {
            declared
                .find(n, |j| columns[j].field().name.as_str())
                .first()
        });
        let ft = match found {
            Some(j) => Some(columns[j].field().ty.clone()),
            None => infer_column(col),
        };
        // A stored form made here is unprotected until `held` holds it, with
        // no allocation between.
        let stored = ft.as_ref().and_then(|ft| match unwrap_option(ft) {
            inner @ (FieldType::Factor { .. } | FieldType::FactorOpen { .. }) => {
                let (levels, ordered) = inner.factor_parts().unwrap_or((None, false));
                factor(col, levels, ordered, by_reference)
            }
            inner => atomic(col, inner, by_reference),
        });
        held.hold(match stored {
            Some(v) => v,
            None if by_reference => unsafe { Rf_duplicate(col) },
            None => crate::value::viewed_vector(col),
        });
    }
    unsafe {
        let r = held.into_list();
        // data.table's setnames() and set() change the vector of names in place.
        let own_names = Rf_protect(Rf_duplicate(names));
        set_attr(&r, sym_names(), own_names);
        Rf_unprotect(1);
        let rn = Rf_protect(Rf_allocVector(SEXPTYPE::INTSXP, 2));
        *INTEGER(rn) = NA_INT;
        *INTEGER(rn).add(1) = -n;
        set_attr(&r, sym_row_names(), rn);
        Rf_unprotect(1);
        set_attr(&r, sym_class(), character(&["data.frame"]).get());
        Ok(Some(r))
    }
}

/// Assembles a value of the type `q` from validated fields: each field in
/// declaration order, in its stored form, an absent field with a default
/// given its default.
pub(crate) fn assemble(
    fields: SEXP,
    q: &QualifiedName,
    variant: &str,
    lookup: &dyn TypeLookup,
) -> Result<Robj> {
    let def = lookup
        .find(q)
        .ok_or_else(|| fail(format!("`{q}` is not registered")))?;
    let (defs, variant): (&[FieldDef], Option<&str>) = match def {
        TypeDef::Struct(s) => (&s.fields, None),
        TypeDef::Table(t) => {
            let meta = crate::table::draft_metadata(
                fields,
                t,
                Default::default(),
                &mut Default::default(),
            );
            return crate::table::assemble(fields, q, t, meta, false, lookup);
        }
        TypeDef::Enum(e) => {
            let kind = e
                .variants
                .iter()
                .find(|v| v.name.as_str() == variant)
                .map(|v| &v.kind);
            let defs: &[FieldDef] = match kind {
                Some(VariantKind::Struct { fields, .. }) => fields,
                Some(VariantKind::Newtype { of }) => match lookup.find(of) {
                    Some(TypeDef::Struct(s)) => &s.fields,
                    _ => &[],
                },
                _ => &[],
            };
            (defs, Some(variant))
        }
    };
    let id = crate::value::identity(q, variant, lookup).map_err(|(_, m)| m);
    build(
        def,
        defs,
        q,
        variant,
        lookup,
        |k, f| list_member_at(fields, k, f.name.as_str()).unwrap_or(nil()),
        None,
        id,
        &q.to_string(),
    )
}

/// The value of the type `def`, named `q`, of the fields `defs` of the struct
/// or of its variant `variant`: each field read by `read` at its position,
/// stored where it is in another form, and taking its default where it is
/// `NULL`; a field outside `given` holds its default's stored form and is
/// kept as it is. `id` is the identity of the values, or the problem of
/// finding it, and `name` the type's name, by which its codec is found.
#[allow(clippy::too_many_arguments)]
fn build(
    def: &TypeDef,
    defs: &[FieldDef],
    q: &QualifiedName,
    variant: Option<&str>,
    lookup: &dyn TypeLookup,
    read: impl Fn(usize, &FieldDef) -> SEXP,
    given: Option<&[bool]>,
    id: std::result::Result<SEXP, String>,
    name: &str,
) -> Result<Robj> {
    let n = defs.len();
    // Objects created here, kept protected until they are in the value.
    let mut created: Vec<Robj> = Vec::new();
    unsafe {
        let out = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, n as R_xlen_t));
        for (k, f) in defs.iter().enumerate() {
            let x = read(k, f);
            let value = if given.is_some_and(|g| !g[k]) {
                x
            } else if is_null(x) {
                match &f.default {
                    Some(d) => match default_r(d, &f.ty, lookup, (q, variant.unwrap_or(""), k)) {
                        Ok(s) => s,
                        // A default that a Rust-stored type's codec refuses:
                        // the codec's refusal, which R raises (`unwrap()`).
                        Err(crate::literal::DecodeError::Codec(d)) => {
                            Rf_unprotect(1);
                            drop(created);
                            return Ok(crate::table::refusal(&d));
                        }
                        Err(e) => return Err(e.into()),
                    },
                    None => {
                        let r = null_of(&f.ty);
                        let s = r.get();
                        created.push(r);
                        s
                    }
                }
            } else {
                match normalize(x, &f.ty, lookup)? {
                    Some(r) => {
                        let s = r.get();
                        created.push(r);
                        s
                    }
                    None => crate::value::viewed_vector(x),
                }
            };
            SET_VECTOR_ELT(out, k as R_xlen_t, value);
        }
        let id = id.map_err(fail)?;
        // A Rust-stored type's value is the codec's state behind an ALTLIST
        // (`rust_stored.rs`).
        let r = match (
            def,
            crate::exports::codec(name).map_err(|e| fail(e.render(&RSyntax)))?,
        ) {
            (TypeDef::Struct(_) | TypeDef::Enum(_), Some(vt)) => {
                let built = match def {
                    TypeDef::Enum(_) => {
                        crate::rust_stored::from_variant(vt, variant.unwrap_or_default(), out)
                    }
                    _ => crate::rust_stored::from_fields(vt, out),
                };
                match built {
                    Ok(state) => own(crate::rust_stored::wrap(vt, state, id)),
                    // The codec's refusal, which R raises (`unwrap()`).
                    Err(d) => crate::table::refusal(&d),
                }
            }
            _ => own(crate::value::new(out, id)),
        };
        Rf_unprotect(1);
        drop(created);
        Ok(r)
    }
}

/// Constructs a value: the fields of `fields`, a named list, form a value of
/// the struct `type_name`, or of the variant `variant` of the enum
/// `type_name`. The fields are validated in place and kept by reference
/// where they are in their stored forms; the changes that their stored forms
/// make are the call's message, which the caller raises (`crate::conversion`).
///
/// Returns the value, `list(errors = <problems>)` with the class
/// `r8_problems`, or the refusal of a Rust-stored type's codec, of the class
/// `r8_refused`, which the caller raises (`unwrap()`).
///
/// @param fields List: The fields, by name.
/// @param type_name Character: The qualified type name.
/// @param variant Character: The enum variant, or `""` for a struct.
/// @return The value or the problems.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_new_value(
    fields: Robj,
    type_name: crate::utf8::Utf8,
    variant: crate::utf8::Utf8,
) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { fields.get() }, || {
        let type_name: &str = &type_name;
        let variant: &str = &variant;
        let q = QualifiedName::parse(type_name).map_err(|e| fail(e.to_string()))?;
        // The documents with their compiled types, so that the rules of a
        // struct compile once for the documents.
        let docs = registry().snapshot();
        if docs.find(&q).is_none() {
            return problems(&[ValueError {
                code: "type_unregistered",
                path: String::new(),
                rule: None,
                rule_index: None,
                message: format!("`{q}` is not registered"),
                diagnosis: None,
                ..Default::default()
            }]);
        }
        let x = unsafe { fields.get() };
        let checked = with_cache(|cache| {
            check_access(
                RView::Draft(x, variant, None),
                &q,
                &*docs,
                cache,
                crate::conversion::options(),
            )
        });
        if !checked.errors.is_empty() {
            return problems(&checked.errors);
        }
        let out = assemble(x, &q, variant, &*docs)?;
        if !checked.changes.is_empty() {
            crate::conversion::note(
                crate::conversion::given_values_of_type(type_name, variant),
                checked.changes,
            );
        }
        Ok(out)
    })
}

/// What a construction of one struct type, or of one variant of an enum,
/// reads at each call, found once for each state of the registry
/// (`GENERATION`): the declarations with their compiled types, the type's
/// fields, the identity of its values, its name as its codec is found, the
/// names of the fields as a constructor passes them, and the objects of the
/// constructor's formals that hold the fields' declared defaults.
/// spec: R8/class-system#construction
struct Handle {
    generation: u64,
    snapshot: Arc<rtemis_r8::compiled::Snapshot>,
    q: QualifiedName,
    variant: Box<str>,
    /// The type's declaration and the fields of the struct or of the
    /// variant, within `snapshot`, which the handle keeps.
    def: *const TypeDef,
    fields: *const [FieldDef],
    identity: std::result::Result<SEXP, String>,
    name: Box<str>,
    /// The names of the fields as the constructor that made the handle
    /// passes them, and for each field the object of that constructor's
    /// formal that is identical to the field's declared default, or to the
    /// missing value of an option without one; `NULL` for another field. A
    /// field that holds this object takes its default. Lists that R keeps
    /// while the handle lives.
    names: SEXP,
    defaults: SEXP,
}

impl Handle {
    /// The handle of the type `type_name`, or of its variant `variant`, for
    /// the constructor whose call has the frame `frame` and passes its fields
    /// named `names`; `None` for a name that is no struct type or struct
    /// variant of the registry, and for fields that are not the declaration's
    /// in its order, which the path of `r8_new_value()` reads.
    fn new(
        type_name: &str,
        variant: &str,
        frame: SEXP,
        names: SEXP,
        generation: u64,
    ) -> Option<Self> {
        let q = QualifiedName::parse(type_name).ok()?;
        let snapshot = registry().snapshot();
        let def: &TypeDef = snapshot.find(&q)?;
        let fields: &[FieldDef] = match def {
            TypeDef::Struct(s) if variant.is_empty() => &s.fields,
            TypeDef::Enum(e) => match &e.variants.iter().find(|v| v.name.as_str() == variant)?.kind
            {
                VariantKind::Struct { fields, .. } => fields,
                VariantKind::Newtype { of } => match snapshot.find(of) {
                    Some(TypeDef::Struct(s)) => &s.fields,
                    _ => return None,
                },
                VariantKind::Unit => &[],
            },
            _ => return None,
        };
        let n = fields.len();
        if sexptype(names) != SEXPTYPE::STRSXP
            || xlen(names) != n
            || !fields
                .iter()
                .enumerate()
                .all(|(i, f)| name_is(names, i, f.name.as_str()))
        {
            return None;
        }
        let v = (!variant.is_empty()).then_some(variant);
        let identity = crate::value::identity(&q, v, &*snapshot).map_err(|(_, m)| m);
        let defaults = formal_defaults(frame, fields, &q, variant, &*snapshot);
        unsafe {
            extendr_ffi::R_PreserveObject(names);
            extendr_ffi::R_PreserveObject(defaults);
        }
        Some(Handle {
            generation,
            def: def as *const TypeDef,
            fields: fields as *const [FieldDef],
            name: q.to_string().into_boxed_str(),
            q,
            variant: variant.into(),
            identity,
            names,
            defaults,
            snapshot,
        })
    }

    fn def(&self) -> &TypeDef {
        // SAFETY: the declaration lies within `snapshot`, which the handle
        // keeps, and which no one changes while it is shared.
        unsafe { &*self.def }
    }

    fn fields(&self) -> &[FieldDef] {
        // SAFETY: as `def()`.
        unsafe { &*self.fields }
    }
}

impl Drop for Handle {
    fn drop(&mut self) {
        unsafe {
            extendr_ffi::R_ReleaseObject(self.names);
            extendr_ffi::R_ReleaseObject(self.defaults);
        }
    }
}

/// The objects of the formals of the constructor whose call has the frame
/// `frame`, one for each of `fields` in order, that are identical, bit for
/// bit, to the field's declared default, or to the missing value of an
/// option without a default; `NULL` for another field, and for every field
/// where the formals are not the fields in their order. A list, protected by
/// no one.
fn formal_defaults(
    frame: SEXP,
    fields: &[FieldDef],
    q: &QualifiedName,
    variant: &str,
    lookup: &dyn TypeLookup,
) -> SEXP {
    use extendr_ffi::{CAR, CDR, PRINTNAME, R_tryEvalSilent, Rboolean, Rf_install, Rf_lang1, TAG};
    unsafe {
        let out = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, fields.len() as R_xlen_t));
        // The constructor, as `sys.function()` in its frame gives it.
        let call = Rf_protect(Rf_lang1(Rf_install(c"sys.function".as_ptr())));
        let mut failed: c_int = 0;
        let f = R_tryEvalSilent(call, frame, &mut failed);
        if failed == 0 && sexptype(f) == SEXPTYPE::CLOSXP {
            Rf_protect(f);
            let mut a = extendr_ffi::backports::get_closure_formals(f);
            for (k, field) in fields.iter().enumerate() {
                if is_null(a)
                    || CStr::from_ptr(extendr_ffi::R_CHAR(PRINTNAME(TAG(a)))).to_bytes()
                        != field.name.as_str().as_bytes()
                {
                    break;
                }
                // Bitwise doubles and missing values, and the environments
                // of closures compared.
                const STRICT: c_int = 1 | 2 | 16;
                // A default that does not decode, a codec's refusal included,
                // compares as no default: the comparison reports nothing, and
                // the construction that reads the default raises its refusal.
                let declared = match &field.default {
                    Some(d) => default_r(d, &field.ty, lookup, (q, variant, k))
                        .ok()
                        .map(|x| Robj::from_sexp(x)),
                    None if field.is_required() => None,
                    None => Some(null_of(&field.ty)),
                };
                if let Some(d) = declared
                    && extendr_ffi::R_compute_identical(CAR(a), d.get(), STRICT) != Rboolean::FALSE
                {
                    // A default that a package saved, a value or a list of
                    // values, which the declaration's default states.
                    crate::value::admit(CAR(a));
                    SET_VECTOR_ELT(out, k as R_xlen_t, CAR(a));
                }
                a = CDR(a);
            }
            Rf_unprotect(1);
        }
        Rf_unprotect(2);
        out
    }
}

/// The handles of constructions, by type name and variant.
struct Handles(std::cell::RefCell<HashMap<Box<str>, Vec<std::rc::Rc<Handle>>>>);

// SAFETY: R8's native functions run on R's main thread only; the handles are
// never read from another thread.
unsafe impl Sync for Handles {}
unsafe impl Send for Handles {}

/// The handle of the type `type_name`, or of its variant `variant`, current in
/// the registry, made where it is missing or of an earlier state; see
/// [`Handle::new()`].
fn handle(type_name: &str, variant: &str, frame: SEXP, names: SEXP) -> Option<std::rc::Rc<Handle>> {
    static HANDLES: OnceLock<Handles> = OnceLock::new();
    let all = &HANDLES.get_or_init(|| Handles(Default::default())).0;
    let g = GENERATION.load(Ordering::Relaxed);
    let held = all
        .borrow()
        .get(type_name)
        .and_then(|v| v.iter().find(|h| &*h.variant == variant).cloned());
    if let Some(h) = held
        && h.generation == g
        && h.names == names
    {
        return Some(h);
    }
    let h = std::rc::Rc::new(Handle::new(type_name, variant, frame, names, g)?);
    let mut all = all.borrow_mut();
    let by_variant = all.entry(Box::from(type_name)).or_default();
    match by_variant.iter_mut().find(|o| &*o.variant == variant) {
        Some(o) => *o = std::rc::Rc::clone(&h),
        None => by_variant.push(std::rc::Rc::clone(&h)),
    }
    Some(h)
}

/// Constructs a value from a constructor's call, as `r8_new_value()`
/// constructs one: `fields` holds one element for each field of the
/// declaration of `type_name`, or of its variant `variant`, in its order,
/// named by the fields, `NULL` for a field without a value, and `frame` is
/// the call's frame. A field whose element is the object of its formal that
/// the declared default is takes its default unread
/// (`rtemis_r8::validate::check_construction()`); the formals are read once
/// for each state of the registry.
///
/// @param fields List: The fields, in the declaration's order.
/// @param frame Environment: The constructor's frame.
/// @param type_name Character: The qualified type name.
/// @param variant Character: The enum variant, or `""` for a struct.
/// @return The value, the problems, or the refusal of a Rust-stored type's
///   codec (`r8_refused`), which the constructor raises.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_construct_fields(
    fields: Robj,
    frame: Robj,
    type_name: crate::utf8::Utf8,
    variant: crate::utf8::Utf8,
) -> Result<Robj> {
    let x = unsafe { fields.get() };
    let names = attr(x, sym_names());
    let held = handle(&type_name, &variant, unsafe { frame.get() }, names);
    let Some(h) = held.filter(|h| sexptype(x) == SEXPTYPE::VECSXP && xlen(x) == h.fields().len())
    else {
        return r8_new_value(fields, type_name, variant);
    };
    crate::interrupt::interruptible(x, || {
        let defs = h.fields();
        let n = defs.len();
        let mut few = [true; 64];
        let mut many = Vec::new();
        let given: &mut [bool] = if n <= few.len() {
            &mut few[..n]
        } else {
            many.resize(n, true);
            &mut many
        };
        for (k, g) in given.iter_mut().enumerate() {
            let d = unsafe { VECTOR_ELT(h.defaults, k as R_xlen_t) };
            *g = is_null(d) || unsafe { VECTOR_ELT(x, k as R_xlen_t) } != d;
        }
        let variant: &str = &h.variant;
        let checked = with_cache(|cache| {
            crate::checks::check_construction(
                RView::Fields(x, variant),
                &h.q,
                given,
                &*h.snapshot,
                cache,
                crate::conversion::options(),
            )
        });
        if !checked.errors.is_empty() {
            return problems(&checked.errors);
        }
        let out = build(
            h.def(),
            defs,
            &h.q,
            (!variant.is_empty()).then_some(variant),
            &*h.snapshot,
            |k, _| unsafe { VECTOR_ELT(x, k as R_xlen_t) },
            Some(given),
            h.identity.clone(),
            &h.name,
        )?;
        if !checked.changes.is_empty() {
            crate::conversion::note(
                crate::conversion::given_values_of_type(&h.name, variant),
                checked.changes,
            );
        }
        Ok(out)
    })
}

/// `list(errors = <problems>)` with the class `r8_problems`, which no R8
/// value carries; the problems are of class `r8_value_errors`
/// (`value_errors()`).
pub(crate) fn problems(errors: &[ValueError]) -> Result<Robj> {
    problems_with(errors, Vec::new())
}

/// `(errors, closing) -> Robj`: the problems `errors` as [`problems()`]
/// gives them, holding the suggestions of their site `closing`
/// (`crate::value_errors::value_errors_with()`). spec: R8/cleanup#typed-messages
pub(crate) fn problems_with(
    errors: &[ValueError],
    closing: Vec<rtemis_r8::diagnostic::problems::SiteSuggestion>,
) -> Result<Robj> {
    let errors = crate::caller::problems(errors);
    let held = crate::value_errors::value_errors_with(&errors, closing);
    let mut r: Robj = list!(errors = held).into();
    r.set_class(["r8_problems"])?;
    Ok(r)
}

/// Replaces the field `name` of the R8 value `x` with `value`, as
/// `replace_fields()` states.
///
/// @param x An R8 value.
/// @param name Character: The field name.
/// @param value The new field value.
/// @return The new value, the problems, or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_set_field(x: Robj, name: crate::utf8::Utf8, value: Robj) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { value.get() }, || {
        let name: &str = &name;
        replace_fields(&x, &[(name, unsafe { value.get() })])
    })
}

/// Replaces the fields `names` of the R8 value `x` with the elements of
/// `values`, as `replace_fields()` states.
///
/// @param x An R8 value.
/// @param names The field names.
/// @param values The new field values.
/// @return The new value or the problems; `NULL` when `names` are not distinct
///   fields, or `values` is not a plain list of one value per name, with the
///   names of the fields or none.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_set_fields(x: Robj, names: Robj, values: Robj) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { values.get() }, || {
        let (ns, vs) = unsafe { (names.get(), values.get()) };
        let fields: Option<Vec<_>> = strings(ns).into_iter().collect();
        let Some(fields) = fields.filter(|_| sexptype(ns) == SEXPTYPE::STRSXP) else {
            return Ok(().into());
        };
        let distinct = fields
            .iter()
            .enumerate()
            .all(|(i, f)| !fields[..i].contains(f));
        let given = attr(vs, sym_names());
        let named = is_null(given)
            || strings(given).len() == fields.len()
                && strings(given)
                    .iter()
                    .zip(&fields)
                    .all(|(g, f)| g.as_ref() == Some(f));
        if !distinct
            || !named
            || sexptype(vs) != SEXPTYPE::VECSXP
            || !is_null(attr(vs, sym_class()))
            || xlen(vs) != fields.len()
        {
            return Ok(().into());
        }
        let changes: Vec<(&str, SEXP)> = fields
            .iter()
            .enumerate()
            .map(|(i, f)| (&**f, unsafe { VECTOR_ELT(vs, i as R_xlen_t) }))
            .collect();
        replace_fields(&x, &changes)
    })
}

/// The attributes and the S4 bit that the R object `x`, given whole for a
/// value of the type `type_name` to a function that builds a new value from
/// it, carries beyond those of R8's values (`rview::value_attributes()`).
/// Under the running call's `remove_attributes` (`conversion::options()`)
/// their removal is noted (`attributes_removed`) and `TRUE` returned, and the
/// caller builds the value without them; otherwise the problem is returned
/// (`unknown_attributes`). spec: R8/class-system#values-in-r
///
/// @param x An R8 value or a list of fields.
/// @param type_name Character: The qualified name of the type.
/// @return `NULL` for an object that carries none, `TRUE`, or the problems,
///   of class `r8_problems`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_attributes(x: Robj, type_name: crate::utf8::Utf8) -> Result<Robj> {
    let found = crate::rview::value_attributes(unsafe { x.get() });
    if found.attributes.is_empty() {
        return Ok(().into());
    }
    let type_name: &str = &type_name;
    let q = QualifiedName::parse(type_name).map_err(|e| fail(e.to_string()))?;
    if crate::conversion::options().remove_attributes {
        crate::conversion::note(
            crate::conversion::given_values_of_type(type_name, ""),
            vec![rtemis_r8::validate::value_attributes_removed(found)],
        );
        return Ok(true.into());
    }
    problems(&[rtemis_r8::validate::value_attributes_error(found, q)])
}

/// A new value of the R8 value `x` with each field of `changes` replaced: the
/// fields are validated against their types, and the type's rules that read
/// any of them run once, on the new value. The other fields are shared with
/// `x`.
///
/// Returns the new value; `list(errors = <problems>)`, of every field, with
/// the class `r8_problems`; or `NULL` when a name is not a field, or names a
/// column to remove that a table lacks. The changes
/// that the fields' stored forms make are the call's message, which the
/// caller raises (`crate::conversion`).
fn replace_fields(x: &Robj, changes: &[(&str, SEXP)]) -> Result<Robj> {
    match replace(x, changes)? {
        Replaced::Value(v, made) => {
            note_of(x, made);
            Ok(v)
        }
        Replaced::Problems(errors) => problems(&errors),
        Replaced::NotField(_) => Ok(().into()),
        Replaced::Refused(d) => Ok(crate::table::refusal(&d)),
    }
}

/// Notes the changes `made` to the values given to the type of the R8 value `x`.
fn note_of(x: &Robj, made: Vec<Change>) {
    if made.is_empty() {
        return;
    }
    let xs = unsafe { x.get() };
    let type_name = crate::value::type_name(xs).unwrap_or_default();
    let variant = crate::value::variant(xs);
    crate::conversion::note(
        crate::conversion::given_values_of_type(&type_name, variant.as_deref().unwrap_or("")),
        made,
    );
}

/// The outcome of [`replace`].
enum Replaced {
    /// The new value, and the changes that its new fields' stored forms make.
    Value(Robj, Vec<Change>),
    Problems(Vec<ValueError>),
    /// A name that is no field of the type, or no column of a table, as its
    /// refusal (`unknown_field`, `unknown_column`).
    NotField(Box<Diagnostic>),
    /// A write that a table refuses: of a column that it lacks, or of `NULL`
    /// for one that it has; the refusal of a Rust-stored type's codec; or an
    /// object that is no value of a registered type (`type_mismatch`,
    /// `unknown_type`). spec: R8/class-system#c-interface
    Refused(Box<Diagnostic>),
}

/// The value of `value`, an R8 value, with the fields of `fields`, a named
/// list, replaced, unprotected; a refusal is its record, `fields_not_named_list`
/// for another object, the replacement's own refusal, and `value_problems`
/// for a value whose new fields fail its type. The changes that the fields'
/// stored forms make join the call's message (`crate::conversion`).
/// spec: R8/class-system#c-interface
pub(crate) fn with_fields(
    value: SEXP,
    fields: SEXP,
) -> std::result::Result<SEXP, crate::rust_stored::Failed> {
    use crate::rust_stored::Failed;
    let names: Option<Vec<_>> = strings(attr(fields, sym_names())).into_iter().collect();
    let names = names
        .filter(|n| sexptype(fields) == SEXPTYPE::VECSXP && n.len() == xlen(fields))
        .ok_or_else(|| {
            Failed::of(&rtemis_r8::diagnostic::messages::services::FieldsNotNamedList {})
        })?;
    let changes: Vec<(&str, SEXP)> = names
        .iter()
        .enumerate()
        .map(|(i, f)| (&**f, unsafe { VECTOR_ELT(fields, i as R_xlen_t) }))
        .collect();
    let x = own(value);
    // `replace()` refuses an object that is no value of a registered type
    // (`Replaced::Refused`); no input reaches its errors after that check,
    // each a fault of R8 (`internal`).
    let internal = |e: Error| {
        use rtemis_r8::diagnostic::tables::{Check, Internal};
        Failed::from(Internal::record_of(
            &Check::Service {
                what: e.to_string(),
            },
            &RSyntax,
        ))
    };
    match replace(&x, &changes).map_err(internal)? {
        Replaced::Value(v, made) => {
            note_of(&x, made);
            Ok(unsafe { v.get() })
        }
        Replaced::Problems(errors) => {
            let label = crate::value::type_name(unsafe { x.get() }).unwrap_or_default();
            let docs = crate::declare::registry().snapshot();
            Err(crate::rust_stored::value_refused(&errors, &label, &*docs))
        }
        Replaced::NotField(d) | Replaced::Refused(d) => Err(Failed::Record(d)),
    }
}

/// `name -> Received`: the name of a field as the received object of its
/// refusal, a text of length 1. spec: R8/class-system#c-interface
fn name_received(name: &str) -> Received {
    Received {
        text: Some(name.to_string()),
        length: Some(1),
        ..Received::of(Object::Text)
    }
}

/// [`replace_fields`], its outcome as Rust values.
fn replace(x: &Robj, changes: &[(&str, SEXP)]) -> Result<Replaced> {
    let xs = unsafe { x.get() };
    let not_value = || {
        use rtemis_r8::diagnostic::messages::services::{TypeMismatch, TypeRead};
        let m = TypeMismatch {
            reads: TypeRead::Value,
            service: None,
            type_name: None,
            held: None,
            length: None,
        };
        Replaced::Refused(Box::new(Diagnostic::message(&m, &RSyntax)))
    };
    let Some(type_name) = crate::value::type_name(xs) else {
        return Ok(not_value());
    };
    let Ok(q) = QualifiedName::parse(&type_name) else {
        return Ok(not_value());
    };
    // A value that carries attributes or the S4 bit beyond those of R8's
    // values is refused before a field is read. spec: R8/class-system#values-in-r
    let found = crate::rview::value_attributes(xs);
    if !found.attributes.is_empty() {
        return Ok(Replaced::Problems(vec![
            rtemis_r8::validate::value_attributes_error(found, q),
        ]));
    }
    let variant = crate::value::variant(xs);
    // The documents with their compiled types, which the check of a change
    // reads.
    let docs = registry().snapshot();
    let lookup: &dyn TypeLookup = &*docs;
    let Some(def) = lookup.find(&q) else {
        let relation = rtemis_r8::diagnostic::relations::Relation::unknown_type(&q.to_string());
        return Ok(Replaced::Refused(Box::new(Diagnostic::refusal(
            &relation, &RSyntax,
        ))));
    };
    let fields: &[FieldDef] = match def {
        TypeDef::Table(_) => {
            // A write replaces the cells of columns that the table has: `NULL`
            // for a name that it lacks is no field of it, a new name is
            // refused for `r8set()`, and `NULL` for a column is refused for
            // `r8drop()`. spec: R8/class-system#writes
            let held = attr(xs, sym_names());
            let has = |k: &str| crate::rview::name_position(held, k).is_some();
            if let Some((k, _)) = changes.iter().find(|(k, v)| is_null(*v) && !has(k)) {
                let columns = strings(held).into_iter().flatten().map(|c| c.into_owned());
                let refusal = rtemis_r8::diagnostic::facts::UnknownColumn {
                    name: k.to_string(),
                    columns: columns.collect(),
                    received: name_received(k),
                };
                return Ok(Replaced::NotField(Box::new(Diagnostic::refusal(
                    &refusal, &RSyntax,
                ))));
            }
            use rtemis_r8::diagnostic::relations::{Operation, OperationRefused};
            let refused = |operation: Operation, k: &str| {
                Replaced::Refused(Box::new(rtemis_r8::diagnostic::Diagnostic::condition(
                    &OperationRefused {
                        operation,
                        what: None,
                        name: Some(k.to_string()),
                    },
                    &rtemis_r8::problem::RSyntax,
                )))
            };
            if let Some((k, _)) = changes.iter().find(|(k, _)| !has(k)) {
                return Ok(refused(Operation::ColumnAddedByWrite, k));
            }
            if let Some((k, _)) = changes.iter().find(|(_, v)| is_null(*v)) {
                return Ok(refused(Operation::ColumnRemovedByWrite, k));
            }
            return Ok(match crate::table::write_columns(xs, changes)? {
                Ok((v, made)) => Replaced::Value(v, made),
                Err(errors) => Replaced::Problems(errors),
            });
        }
        TypeDef::Struct(s) => &s.fields,
        TypeDef::Enum(e) => {
            let v = variant.as_deref().unwrap_or_default();
            match e
                .variants
                .iter()
                .find(|x| x.name.as_str() == v)
                .map(|x| &x.kind)
            {
                Some(VariantKind::Struct { fields, .. }) => fields,
                Some(VariantKind::Newtype { of }) => match lookup.find(of) {
                    Some(TypeDef::Struct(s)) => &s.fields,
                    _ => &[],
                },
                _ => &[],
            }
        }
    };
    // A value made under another declaration, whose fields have other positions
    // or meanings.
    if let Some(o) = crate::value::other(xs) {
        return Ok(Replaced::Problems(vec![ValueError {
            code: "declaration_changed",
            message: o.sentence(&RSyntax),
            ..Default::default()
        }]));
    }
    if lookup.is_stale(&q) {
        let parent = lookup.ancestors(&q).first().map(|p| p.to_string());
        return Ok(Replaced::Problems(vec![ValueError {
            code: "type_stale",
            message: format!(
                "`{q}` was declared against an earlier declaration of `{}`; declare `{q}` again, or reload or reinstall the package that declares it.",
                parent.unwrap_or_default()
            ),
            ..Default::default()
        }]));
    }
    // Each field's new value: the value given, or for `NULL` the field's
    // default, stored as it is; `NULL` for an option, stored as its missing
    // value; and `NULL` for a required field, which the check reports
    // missing.
    let mut new: Vec<Option<SEXP>> = vec![None; fields.len()];
    // Each change's field and new value, in the order of `changes`, and
    // whether the value is stored as it is.
    let mut given: Vec<(usize, SEXP, bool)> = Vec::with_capacity(changes.len());
    for &(name, vs) in changes {
        let Some(k) = fields.iter().position(|f| f.name.as_str() == name) else {
            let relation = rtemis_r8::diagnostic::relations::Relation::UnknownField {
                type_name: match variant.as_deref() {
                    Some(v) => format!("{q}@{v}"),
                    None => q.to_string(),
                },
                name: name.to_string(),
                fields: fields.iter().map(|f| f.name.to_string()).collect(),
                received: name_received(name),
            };
            return Ok(Replaced::NotField(Box::new(Diagnostic::refusal(
                &relation, &RSyntax,
            ))));
        };
        let f = &fields[k];
        let (vs, as_is) = if !is_null(vs) {
            (vs, false)
        } else if let Some(d) = &f.default {
            let at = (&q, variant.as_deref().unwrap_or(""), k);
            match default_r(d, &f.ty, lookup, at) {
                Ok(s) => (s, true),
                Err(crate::literal::DecodeError::Codec(d)) => return Ok(Replaced::Refused(d)),
                Err(e) => return Err(e.into()),
            }
        } else {
            (nil(), false)
        };
        new[k] = Some(vs);
        given.push((k, vs, as_is));
    }
    // The fields changed, with paths from the value's root, a sensitive
    // field's value withheld, and the rules that read a field changed. A value
    // that no codec has checked is checked whole, with its new fields, so that
    // a write may repair one that a codec refuses.
    // spec: R8/class-system#validation
    let unchecked = crate::value::is_unchecked(xs);
    let changed: Vec<bool> = new.iter().map(|v| unchecked || v.is_some()).collect();
    let view = crate::rview::ChangedFields {
        old: xs,
        new: &new,
        fields,
        variant: variant.as_deref().unwrap_or(""),
    };
    let checked = with_cache(|cache| {
        crate::checks::check_change(
            RView::Changed(&view),
            &q,
            &changed,
            lookup,
            cache,
            Options::default(),
        )
    });
    if !checked.errors.is_empty() {
        return Ok(Replaced::Problems(checked.errors));
    }
    let made = checked.changes;
    // Each new value in its stored form.
    let mut created: Vec<Robj> = Vec::new();
    let mut stored: Vec<(usize, SEXP)> = Vec::with_capacity(given.len());
    for &(k, vs, as_is) in &given {
        let s = if as_is {
            vs
        } else {
            match normalize(vs, &fields[k].ty, lookup)? {
                Some(r) => {
                    let s = unsafe { r.get() };
                    created.push(r);
                    s
                }
                None => crate::value::viewed_vector(vs),
            }
        };
        stored.push((k, s));
    }
    let id = crate::value::identity(&q, variant.as_deref(), lookup).map_err(|(_, m)| fail(m))?;
    // A Rust-stored value: the codec builds the new state, one field at a
    // time, and the new value reads its fields from it on demand, keeping the
    // fields the old value has read, except the replaced ones. The check has
    // read the old value's fields that the rules of the change name, and no
    // other.
    if !unchecked && crate::rust_stored::state_of(xs).is_some() {
        let mut value = x.clone();
        for ((name, _), (k, s)) in changes.iter().zip(&stored) {
            let from = unsafe { value.get() };
            let (state, vt) = crate::rust_stored::state_of(from)
                .ok_or_else(|| fail("a Rust-stored value has a state"))?;
            let new_state = match crate::rust_stored::with_field(vt, state, name, *s) {
                Ok(n) => n,
                // The codec's refusal, which R raises (`refuse_field()`, `[<-`).
                Err(d) => return Ok(Replaced::Refused(d)),
            };
            value = own(crate::rust_stored::wrap_from(
                vt,
                new_state,
                id,
                from,
                *k as R_xlen_t,
            ));
        }
        drop(created);
        return Ok(Replaced::Value(value, made));
    }
    use crate::rust_stored::{Failed, ValueRefused};
    let codec = crate::exports::codec(&type_name).map_err(|e| fail(e.render(&RSyntax)))?;
    let n = xlen(xs);
    let out = unsafe {
        let out = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, n as R_xlen_t));
        let held = crate::value::fields(xs);
        for i in 0..n {
            SET_VECTOR_ELT(out, i as R_xlen_t, VECTOR_ELT(held, i as R_xlen_t));
        }
        for &(k, s) in &stored {
            SET_VECTOR_ELT(out, k as R_xlen_t, s);
        }
        // The codec of a Rust-stored type builds the value, as at its
        // construction: a value without a state is of a stream or of a session
        // without the codec.
        // spec: R8/class-system#rust-impls-and-rust-stored-types-rtemis-r8-api
        let r = if codec.is_none() {
            Ok(own(crate::value::new(out, id)))
        } else {
            crate::rust_stored::value_of_fields(&q, variant.as_deref(), out, lookup, false).map(own)
        };
        Rf_unprotect(1);
        r
    };
    drop(created);
    Ok(match out {
        Ok(v) => Replaced::Value(v, made),
        Err(ValueRefused::Codec(d) | ValueRefused::R8(Failed::Record(d))) => Replaced::Refused(d),
        Err(ValueRefused::R8(f)) => return Err(fail(f.text())),
    })
}

/// The ancestors of the registered type `type_name` through `extends`, the
/// nearest first, and whether the type is stale.
///
/// @param type_name Character: The qualified type name.
/// @return List: `ancestors`, character; `stale`, logical; `parent`, the
///   type's parent or `""`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_type_ancestors(type_name: crate::utf8::Utf8) -> Result<List> {
    let type_name: &str = &type_name;
    let q = QualifiedName::parse(type_name).map_err(|e| fail(e.to_string()))?;
    let docs = registry().snapshot();
    let parent = match docs.find(&q) {
        Some(TypeDef::Struct(s)) => s.extends.as_ref().map(|p| p.to_string()),
        _ => None,
    };
    let ancestors: Vec<String> = docs.ancestors(&q).iter().map(|a| a.to_string()).collect();
    Ok(list!(
        ancestors = ancestors,
        stale = docs.is_stale(&q),
        parent = parent.unwrap_or_default()
    ))
}

/// The number of fields of the struct `ancestor` when the registered type
/// `type_name` is a subtype of it and not stale; -1 otherwise. The fields
/// are the first of a value of `type_name`, which R8's C routine `upcast`
/// (`src/view.c`) reads.
///
/// # Safety
///
/// Both names are NUL-terminated.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_inherited_field_count(
    type_name: *const c_char,
    ancestor: *const c_char,
) -> c_int {
    catch_unwind(AssertUnwindSafe(|| {
        let name = |p| QualifiedName::parse(unsafe { CStr::from_ptr(p) }.to_str().ok()?).ok();
        let (ty, base) = (name(type_name)?, name(ancestor)?);
        let docs = registry().snapshot();
        let lookup: &dyn TypeLookup = &*docs;
        match lookup.find(&base) {
            Some(TypeDef::Struct(s)) if lookup.is_subtype(&ty, &base) && !lookup.is_stale(&ty) => {
                c_int::try_from(s.fields.len()).ok()
            }
            _ => None,
        }
    }))
    .ok()
    .flatten()
    .unwrap_or(-1)
}

/// The value of the struct `type_name` over `fields`, a list of its fields
/// (`rust_stored::value_of_fields()`), for `r8_upcast()` in `view.c`. NULL,
/// with `refusal` set to the core's record, when there is none: the codec's
/// refusal as `compiled_error` of its code, a codec of an earlier declaration as
/// `codec_stale`, and a list of another length or depth, which `r8_upcast()`
/// builds, as `internal` (`internal_c_arguments`). Unprotected.
///
/// # Safety
///
/// `type_name` is NUL-terminated, `fields` is a protected list that nothing
/// else refers to, and `refusal` is writable; called on R's main thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_value_of_fields(
    type_name: *const c_char,
    fields: SEXP,
    refusal: *mut SEXP,
) -> SEXP {
    use crate::rust_stored::ValueRefused;
    use rtemis_r8::diagnostic::{Diagnostic, tables::upcast_refusal};
    let built = catch_unwind(AssertUnwindSafe(|| {
        let name = unsafe { CStr::from_ptr(type_name) }.to_str().ok()?;
        let q = QualifiedName::parse(name).ok()?;
        Some(match crate::exports::codec(name) {
            Err(e) => Err(Diagnostic::message(&e, &RSyntax)),
            Ok(_) => {
                let docs = registry().snapshot();
                crate::rust_stored::value_of_fields(&q, None, fields, &*docs, false).map_err(|r| {
                    match r {
                        ValueRefused::Codec(d) => *d,
                        ValueRefused::R8(..) => upcast_refusal(&RSyntax),
                    }
                })
            }
        })
    }));
    let d = match built {
        Ok(Some(Ok(v))) => return v,
        Ok(Some(Err(d))) => d,
        _ => upcast_refusal(&RSyntax),
    };
    unsafe { *refusal = crate::diagnostic::record_r(&d).get() };
    std::ptr::null_mut()
}

extendr_module! {
    mod construct;
    fn r8_new_value;
    fn r8_construct_fields;
    fn r8_set_field;
    fn r8_set_fields;
    fn r8_value_attributes;
    fn r8_type_ancestors;
    fn r8_caches_emptied;
    fn r8_raise_dispatch;
}
