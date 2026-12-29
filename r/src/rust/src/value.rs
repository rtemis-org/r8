//! R8 values as R objects (`src/value.c`): the identity of a value, and a value
//! over the list of its fields.

use std::borrow::Cow;
use std::collections::HashMap;
use std::sync::atomic::{AtomicPtr, Ordering};
use std::sync::{Mutex, OnceLock};

use extendr_api::prelude::*;
use extendr_api::{Error, Result, SEXP};
use extendr_ffi::{
    R_NilValue, Rf_allocVector, Rf_protect, Rf_unprotect, SET_STRING_ELT, SEXPTYPE, VECTOR_ELT,
};
use std::sync::Arc;

use rtemis_r8::access::is_sensitive;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::exits::{Exit, SensitiveExit};
use rtemis_r8::diagnostic::messages::declaration::refused_at_dispatch;
use rtemis_r8::diagnostic::messages::sensitive::{
    compared_mark, differs_line, exposed_field, read_refusal,
};
use rtemis_r8::diagnostic::problems::FactsLeft;
use rtemis_r8::diagnostic::tables::SerializedFault::{Declarations, Metadata, Part};
use rtemis_r8::diagnostic::tables::{self, SerializedFault, SerializedPart};
use rtemis_r8::identity::Digest;
use rtemis_r8::ir::{FieldDef, FieldType, TypeDef};
use rtemis_r8::metadata::{ColumnDifference, TableMetadata, column_difference};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::name_index::{NameIndex, find_at};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::update::{Effect, OtherDeclaration};
use rtemis_r8::validate::ValueError;

use crate::construct::{GENERATION, mkchar};
use crate::rview::string_elt;

#[allow(improper_ctypes)]
unsafe extern "C" {
    pub(crate) fn Rf_shallow_duplicate(x: SEXP) -> SEXP;
}

static IDENTITY: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static HELD: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static ID: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static FIELDS: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static VALUE: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static FIT: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static VIEWED: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static BARE: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static TABLE: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static CHECKED: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static SET_IDENTITY: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());

/// The number that stands for a check under any registration of codecs, for
/// `r8_held_identity()`.
const ANY_CHECK: f64 = -1.0;

/// The elements of an identity (`value.c`).
const ID_TYPE: isize = 0;
const ID_VARIANT: isize = 1;
const ID_NAMES: isize = 2;
const ID_RECORD: isize = 4;
const ID_STAMP: isize = 5;
const ID_BASE: isize = 6;
const ID_METADATA: isize = 7;
// Element 8, the sensitive fields or columns, is of value.c alone.

/// Receives the functions of `value.c` from `R_init_R8()`.
///
/// # Safety
///
/// `identity`, `held`, `id`, `fields`, `value`, `fit`, `viewed`, `bare`, `table`,
/// `checked`, and `set_identity` are `r8_identity()`, `r8_held_identity()`,
/// `r8_value_id()`, `r8_value_fields()`, `r8_value_new()`, `r8_fields_fit()`,
/// `r8_field_viewed()`, `r8_field_bare()`, `r8_table_identity()`,
/// `r8_checked_identity()`, and `r8_value_set_identity()`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_set_value_functions(
    identity: *mut (),
    held: *mut (),
    id: *mut (),
    fields: *mut (),
    value: *mut (),
    fit: *mut (),
    viewed: *mut (),
    bare: *mut (),
    table: *mut (),
    checked: *mut (),
    set_identity: *mut (),
) {
    IDENTITY.store(identity, Ordering::Release);
    HELD.store(held, Ordering::Release);
    ID.store(id, Ordering::Release);
    FIELDS.store(fields, Ordering::Release);
    VALUE.store(value, Ordering::Release);
    FIT.store(fit, Ordering::Release);
    VIEWED.store(viewed, Ordering::Release);
    BARE.store(bare, Ordering::Release);
    TABLE.store(table, Ordering::Release);
    CHECKED.store(checked, Ordering::Release);
    SET_IDENTITY.store(set_identity, Ordering::Release);
}

fn load_fn(f: &AtomicPtr<()>) -> *mut () {
    let f = f.load(Ordering::Acquire);
    assert!(!f.is_null(), "R8 is loaded through R_init_R8()");
    f
}

/// The identity of `x`; `None` for an object that is not a value.
pub(crate) fn id(x: SEXP) -> Option<SEXP> {
    let f: unsafe extern "C" fn(SEXP) -> SEXP = unsafe { std::mem::transmute(load_fn(&ID)) };
    let id = unsafe { f(x) };
    (id != unsafe { R_NilValue }).then_some(id)
}

/// Whether `x` is a value.
pub(crate) fn is_value(x: SEXP) -> bool {
    id(x).is_some()
}

/// The qualified type name of the value `x`.
pub(crate) fn type_name<'a>(x: SEXP) -> Option<Cow<'a, str>> {
    type_name_of(id(x)?)
}

/// The qualified type name of the values of the identity `id`.
pub(crate) fn type_name_of<'a>(id: SEXP) -> Option<Cow<'a, str>> {
    string_elt(unsafe { VECTOR_ELT(id, ID_TYPE) }, 0)
}

/// The type name of the value `x`, of the registered declaration, as a
/// `CHARSXP`.
pub(crate) fn usable_type(x: SEXP) -> Option<SEXP> {
    let id = id(x).filter(|&id| current(id))?;
    Some(unsafe { extendr_ffi::STRING_ELT(VECTOR_ELT(id, ID_TYPE), 0) })
}

/// The variant of the enum value `x`.
pub(crate) fn variant<'a>(x: SEXP) -> Option<Cow<'a, str>> {
    let v = unsafe { VECTOR_ELT(id(x)?, ID_VARIANT) };
    if v == unsafe { R_NilValue } {
        None
    } else {
        string_elt(v, 0)
    }
}

/// The names of the fields of the values of the identity `id`.
pub(crate) fn names_of(id: SEXP) -> SEXP {
    unsafe { VECTOR_ELT(id, ID_NAMES) }
}

/// The list from which the fields of `x` are read: the fields of an R-stored
/// value, and `x` itself for any other object.
pub(crate) fn fields(x: SEXP) -> SEXP {
    let f: unsafe extern "C" fn(SEXP) -> SEXP = unsafe { std::mem::transmute(load_fn(&FIELDS)) };
    unsafe { f(x) }
}

/// The vector that `x` views, for a view that a read of a field gave (`field.c`),
/// and `x` for any other object.
pub(crate) fn viewed_vector(x: SEXP) -> SEXP {
    let f: unsafe extern "C" fn(SEXP) -> SEXP = unsafe { std::mem::transmute(load_fn(&VIEWED)) };
    unsafe { f(x) }
}

/// A view of the vector `x` without attributes, unprotected; `None` for a small
/// vector and for an object that is not atomic.
pub(crate) fn bare(x: SEXP) -> Option<SEXP> {
    let f: unsafe extern "C" fn(SEXP) -> SEXP = unsafe { std::mem::transmute(load_fn(&BARE)) };
    let v = unsafe { f(x) };
    (!v.is_null()).then_some(v)
}

/// The deepest nesting of a value, `rtemis_r8::validate::MAX_NESTING`, which
/// `value.c` reads for its check of a value read from a stream.
#[unsafe(no_mangle)]
pub static R8_MAX_NESTING: std::ffi::c_int = rtemis_r8::validate::MAX_NESTING as std::ffi::c_int;

/// Whether the values and lists in `fields`, the list of a value's fields, nest
/// no deeper than a value may.
pub(crate) fn fit(fields: SEXP) -> bool {
    let f: unsafe extern "C" fn(SEXP) -> i32 = unsafe { std::mem::transmute(load_fn(&FIT)) };
    unsafe { f(fields) != 0 }
}

/// The value of the identity `id` over `fields`, a protected list without
/// attributes that nothing else writes; unprotected.
pub(crate) fn new(fields: SEXP, id: SEXP) -> SEXP {
    let f: unsafe extern "C" fn(SEXP, SEXP) -> SEXP =
        unsafe { std::mem::transmute(load_fn(&VALUE)) };
    unsafe { f(fields, id) }
}

/// The class vector of a value of the type `q` and, for an enum, the variant
/// `variant`: the variant as `Type@Variant`, the type, its ancestors through
/// `extends`, the nearest first, and `r8_value`.
fn class(q: &QualifiedName, variant: Option<&str>, lookup: &dyn TypeLookup) -> Vec<String> {
    let mut out: Vec<String> = variant.iter().map(|v| format!("{q}@{v}")).collect();
    out.push(q.to_string());
    out.extend(lookup.ancestors(q).iter().map(|a| a.to_string()));
    if matches!(lookup.find(q), Some(TypeDef::Table(_))) {
        out.push("r8_table".to_string());
    }
    out.push("r8_value".to_string());
    out
}

/// The type of the field `name` of the struct, or of the struct variant
/// `variant` of the enum, `def`.
fn field_type<'a>(
    def: &'a TypeDef,
    variant: Option<&str>,
    lookup: &'a dyn TypeLookup,
    name: &str,
) -> Option<&'a FieldType> {
    let fields = def.fields(variant, lookup)?;
    fields
        .iter()
        .find(|f| f.name.as_str() == name)
        .map(|f| &f.ty)
}

/// The field names of a value of the type `def`, of the variant `variant` for
/// an enum; `None` when the enum declares no such variant.
pub(crate) fn field_names<'a>(
    def: &'a TypeDef,
    variant: Option<&str>,
    lookup: &'a dyn TypeLookup,
) -> Option<Vec<&'a str>> {
    if let TypeDef::Table(t) = def {
        return Some(t.columns.iter().map(|c| c.name.as_str()).collect());
    }
    let fields = def.fields(variant, lookup)?;
    Some(fields.iter().map(|f| f.name.as_str()).collect())
}

/// The identity of the values of the registered type `q`, of the variant
/// `variant` for an enum, that the registered codecs admit, as a value has it
/// that R8 makes, whose fields are checked and whose state its codec builds; an
/// error is a code and a message. The session holds
/// it (`identities` in `value.c`), so it needs no protection. R allocates a new
/// one in the caller's frame.
pub(crate) fn identity(
    q: &QualifiedName,
    variant: Option<&str>,
    lookup: &dyn TypeLookup,
) -> std::result::Result<SEXP, (&'static str, String)> {
    /// The address of an identity, which R keeps for the session.
    #[derive(Clone, Copy)]
    struct Held(SEXP);
    // SAFETY: R8's native functions run on R's main thread only; the cache is
    // never read from another thread.
    unsafe impl Send for Held {}
    type ByVariant = Vec<(Box<str>, Held)>;
    static CACHE: OnceLock<Mutex<(u64, HashMap<QualifiedName, ByVariant>)>> = OnceLock::new();
    let m = CACHE.get_or_init(|| Mutex::new((0, HashMap::new())));
    let g = GENERATION.load(Ordering::Relaxed);
    let v = variant.unwrap_or("");
    {
        let mut guard = m.lock().unwrap_or_else(|e| e.into_inner());
        if guard.0 != g {
            guard.1.clear();
            guard.0 = g;
        }
        let held = guard
            .1
            .get(q)
            .and_then(|of| of.iter().find(|(n, _)| **n == *v));
        if let Some((_, id)) = held {
            return Ok(id.0);
        }
    }
    let def = lookup.find(q).ok_or_else(|| {
        rtemis_r8::diagnostic::relations::Relation::unknown_type_fault(&q.to_string(), &RSyntax)
    })?;
    let names = field_names(def, variant, lookup)
        .ok_or_else(|| ("unknown_variant", format!("`{q}` has no variant `{v}`")))?;
    let cls = class(q, variant, lookup);
    let cls: Vec<&str> = cls.iter().map(String::as_str).collect();
    // The vectors are R allocations, from which R may jump: no lock is held.
    let record = || rtemis_r8::canonical::declaration_record(q, lookup);
    let hash = crate::construct::registry_declaration_hash(q, lookup);
    let checked = crate::exports::codec_number(q, lookup);
    let id = new_identity(
        q,
        variant,
        &names,
        &cls,
        hash,
        &lookup.ancestors(q),
        &record,
        true,
        checked,
    );
    set_stamp(id, g, Standing::Current);
    let mut guard = m.lock().unwrap_or_else(|e| e.into_inner());
    if guard.0 == g {
        let of = guard.1.entry(q.clone()).or_default();
        of.push((v.into(), Held(id)));
    }
    Ok(id)
}

/// An identity of the parts given (`r8_identity()` in `value.c`), whose
/// declaration is `hash` with the ancestors `ancestors`, the nearest first, and
/// whose values are checked under the registration `checked` of codecs.
#[allow(clippy::too_many_arguments)]
fn new_identity(
    q: &QualifiedName,
    variant: Option<&str>,
    names: &[&str],
    class: &[&str],
    hash: Digest,
    ancestors: &[QualifiedName],
    record: &dyn Fn() -> Vec<u8>,
    registered: bool,
    checked: u64,
) -> SEXP {
    let qname = q.to_string();
    let ancestors: Vec<String> = ancestors.iter().map(ToString::to_string).collect();
    let ancestors: Vec<&str> = ancestors.iter().map(String::as_str).collect();
    unsafe {
        let held: unsafe extern "C" fn(SEXP, SEXP, SEXP, f64) -> SEXP =
            std::mem::transmute(load_fn(&HELD));
        let f: unsafe extern "C" fn(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, i32, f64) -> SEXP =
            std::mem::transmute(load_fn(&IDENTITY));
        let ty = Rf_protect(strings(&[&qname]));
        let sym = type_symbol(ty);
        let var = Rf_protect(match variant {
            Some(v) => strings(&[v]),
            None => R_NilValue,
        });
        let names = Rf_protect(strings(names));
        let cls = Rf_protect(strings(class));
        let p = Rf_protect(record_pointer(hash, &ancestors));
        // The record is written for a declaration that the session does not
        // hold.
        if held(sym, var, p, ANY_CHECK) == R_NilValue {
            extendr_ffi::R_SetExternalPtrProtected(p, raw(&record()));
        }
        let registered = i32::from(registered);
        let id = f(sym, ty, var, names, cls, p, registered, checked as f64);
        Rf_unprotect(5);
        id
    }
}

/// The symbol of the type whose qualified name is the string `ty`, by which
/// `identities` in `value.c` holds its identities, interned as `value.c`
/// interns the type of a stream's state.
fn type_symbol(ty: SEXP) -> SEXP {
    #[allow(improper_ctypes)]
    unsafe extern "C" {
        fn Rf_installTrChar(x: SEXP) -> SEXP;
    }
    unsafe { Rf_installTrChar(extendr_ffi::STRING_ELT(ty, 0)) }
}

/// A raw vector of `bytes`, unprotected.
fn raw(bytes: &[u8]) -> SEXP {
    unsafe {
        let out = Rf_allocVector(SEXPTYPE::RAWSXP, bytes.len() as extendr_ffi::R_xlen_t);
        std::ptr::copy_nonoverlapping(bytes.as_ptr(), extendr_ffi::RAW(out), bytes.len());
        out
    }
}

/// The external pointer of a value's declaration record, which every identity
/// of one type and one declaration shares: its tag is the declaration,
/// `list(hash, ancestors)`, the 32 bytes of `hash` and the qualified names of
/// `ancestors`; its protected value is the raw vector of the record
/// (`rtemis_r8::canonical::declaration_record`), set once the session needs
/// it; R writes both once per stream, as it writes every external pointer
/// once; and its address holds the declarations once [`value_declarations`]
/// reads them. Unprotected.
fn record_pointer(hash: Digest, ancestors: &[&str]) -> SEXP {
    unsafe {
        let d = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, 2));
        extendr_ffi::SET_VECTOR_ELT(d, 0, raw(hash.bytes()));
        extendr_ffi::SET_VECTOR_ELT(d, 1, strings(ancestors));
        let p = extendr_ffi::R_MakeExternalPtr(std::ptr::null_mut(), d, R_NilValue);
        Rf_unprotect(1);
        p
    }
}

/// The declaration that the record pointer `p` names, read in place: the
/// declaration hash and the ancestors, a character vector without `NA`, the
/// nearest first; `None` for an object of another form, such as a damaged
/// stream gives. A load reads it for every value of a stream.
fn declaration_of(p: SEXP) -> Option<(Digest, SEXP)> {
    use extendr_ffi::{R_ExternalPtrTag, R_NaString, RAW, Rf_xlength, STRING_ELT, TYPEOF};
    unsafe {
        let d = (TYPEOF(p) == SEXPTYPE::EXTPTRSXP).then(|| R_ExternalPtrTag(p))?;
        let ok = TYPEOF(d) == SEXPTYPE::VECSXP && Rf_xlength(d) == 2;
        let (hash, ancestors) = ok.then(|| (VECTOR_ELT(d, 0), VECTOR_ELT(d, 1)))?;
        let ok = TYPEOF(hash) == SEXPTYPE::RAWSXP && TYPEOF(ancestors) == SEXPTYPE::STRSXP;
        let hash = (ok && Rf_xlength(hash) == 32).then(|| *RAW(hash).cast::<[u8; 32]>())?;
        let named = (0..Rf_xlength(ancestors)).all(|i| STRING_ELT(ancestors, i) != R_NaString);
        named.then_some((Digest(hash), ancestors))
    }
}

/// The declaration that the record pointer `p` names, as [`declaration_of`]
/// reads it, with the qualified names of the ancestors.
fn declared(p: SEXP) -> Option<(Digest, Vec<String>)> {
    let (hash, ancestors) = declaration_of(p)?;
    let names = (0..crate::rview::xlen(ancestors)).map(|i| string_elt(ancestors, i));
    Some((
        hash,
        names
            .map(|s| s.map(Cow::into_owned))
            .collect::<Option<_>>()?,
    ))
}

/// The bytes of the declaration record that the external pointer `p` of
/// [`record_pointer`] holds; `None` for any other object.
fn record_bytes<'a>(p: SEXP) -> Option<&'a [u8]> {
    unsafe {
        if extendr_ffi::TYPEOF(p) != SEXPTYPE::EXTPTRSXP {
            return None;
        }
        let raw = extendr_ffi::R_ExternalPtrProtected(p);
        if extendr_ffi::TYPEOF(raw) != SEXPTYPE::RAWSXP {
            return None;
        }
        Some(std::slice::from_raw_parts(
            extendr_ffi::RAW(raw),
            extendr_ffi::Rf_xlength(raw) as usize,
        ))
    }
}

/// Holds `docs`, the declarations that the record of the pointer `p` encodes,
/// with their compiled types, at its address, which its finalizer frees.
fn hold_declarations(p: SEXP, docs: Arc<Snapshot>) {
    unsafe {
        extendr_ffi::R_SetExternalPtrAddr(p, Arc::into_raw(docs) as *mut std::ffi::c_void);
        extendr_ffi::R_RegisterCFinalizerEx(
            p,
            Some(drop_declarations),
            extendr_ffi::Rboolean::TRUE,
        );
    }
}

/// The finalizer of a record's pointer that holds its declarations: drops its
/// reference.
unsafe extern "C" fn drop_declarations(p: SEXP) {
    unsafe {
        let a = extendr_ffi::R_ExternalPtrAddr(p) as *const Snapshot;
        if !a.is_null() {
            extendr_ffi::R_ClearExternalPtr(p);
            drop(Arc::from_raw(a));
        }
    }
}

/// The qualified name and the declaration hash of the identity `id`.
fn declaration_name_and_hash(id: SEXP) -> Option<(QualifiedName, Digest)> {
    let q = QualifiedName::parse(&string_elt(unsafe { VECTOR_ELT(id, ID_TYPE) }, 0)?).ok()?;
    Some((q, declared(unsafe { VECTOR_ELT(id, ID_RECORD) })?.0))
}

/// Checks the record pointer of a value read from a stream, of the type
/// `type_name`, a string: its tag is a declaration (`record_pointer()`), and
/// its protected value a raw vector, written by this format of the record
/// (`rtemis_r8::record::FORMAT`) and by a writer of this release
/// (`rtemis_r8::record::reads_writer()`). Where the session holds no identity
/// of the type and the declaration, found by `sym`, the symbol of the type that
/// the stream's state holds, the record decodes and its declarations hash to
/// the hash that the declaration holds
/// (`rtemis_r8::update::read_declaration_record`), and the pointer holds them.
/// The refusal is the core's record (`tables::serialized_refusal()`:
/// `record_version_differs`, or `object_altered`), which `value.c` raises;
/// `R_NilValue` for a record that reads. Unprotected.
///
/// # Safety
///
/// Called by `value.c` on R's main thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_declaration_record_check(
    record: SEXP,
    type_name: SEXP,
    sym: SEXP,
) -> SEXP {
    use rtemis_r8::update::DeclarationRecordError;
    let ty = string_elt(type_name, 0).map(Cow::into_owned);
    let q = ty.as_deref().and_then(|t| QualifiedName::parse(t).ok());
    let (Some(bytes), Some((hash, _)), Some(q)) = (record_bytes(record), declaration_of(record), q)
    else {
        return serialized_refused(ty.as_deref(), Part(SerializedPart::State));
    };
    let held: unsafe extern "C" fn(SEXP, SEXP, SEXP, f64) -> SEXP =
        unsafe { std::mem::transmute(load_fn(&HELD)) };
    let held = unsafe { held(sym, std::ptr::null_mut(), record, ANY_CHECK) != R_NilValue };
    let reason = std::panic::catch_unwind(|| -> Option<DeclarationRecordError> {
        if held {
            return rtemis_r8::record::check_header(bytes)
                .err()
                .map(DeclarationRecordError::Record);
        }
        match rtemis_r8::update::read_declaration_record(bytes, &q, hash) {
            Ok(docs) => {
                hold_declarations(record, Arc::new(Snapshot::new(Arc::new(docs))));
                None
            }
            Err(e) => Some(e),
        }
    });
    match reason {
        Ok(None) => unsafe { R_NilValue },
        Ok(Some(e)) => serialized_refused(ty.as_deref(), Declarations(e)),
        Err(_) => serialized_refused(ty.as_deref(), Part(SerializedPart::Declarations)),
    }
}

/// The core's record of the refusal of a serialized value of the type
/// `type_name` for `fault` (`tables::serialized_refusal()`), as R's list;
/// unprotected.
fn serialized_refused(type_name: Option<&str>, fault: SerializedFault) -> SEXP {
    let d = tables::serialized_refusal(type_name, fault, &rtemis_r8::problem::RSyntax);
    unsafe { crate::diagnostic::record_r(&d).get() }
}

/// The identity of a value of the registered table `q` whose columns are
/// `names`, a character vector, and whose metadata is `meta`; unprotected. A
/// table whose columns store no type and no fact and that has no rules of its
/// own holds no metadata, and one of the columns that its type declares, all
/// of them and no other, has the identity of its type.
pub(crate) fn table_identity(
    q: &QualifiedName,
    names: SEXP,
    meta: Arc<TableMetadata>,
    lookup: &dyn TypeLookup,
) -> std::result::Result<SEXP, (&'static str, String)> {
    let base = identity(q, None, lookup)?;
    let f: unsafe extern "C" fn(SEXP, SEXP, SEXP) -> SEXP =
        unsafe { std::mem::transmute(load_fn(&TABLE)) };
    let held = !meta.stores_nothing();
    unsafe {
        let p = Rf_protect(if held {
            metadata_pointer(meta)
        } else {
            R_NilValue
        });
        let id = f(base, names, p);
        Rf_unprotect(1);
        Ok(id)
    }
}

/// The identity of a value of the struct or the enum `q`, of the variant
/// `variant` for an enum, made under the declarations `lookup`, in which `q`
/// has the declaration hash `hash`; unprotected, as a value read from a
/// stream has it (`r8_identity_of_state()` in `value.c`). The session's
/// identity of that declaration serves where it holds one; otherwise the
/// identity holds the declaration record of `q` in `lookup`: the
/// declarations of `q` and of every type that it reaches, which
/// [`value_declarations`] reads.
pub(crate) fn identity_under(
    q: &QualifiedName,
    variant: Option<&str>,
    hash: Digest,
    lookup: &dyn TypeLookup,
) -> std::result::Result<SEXP, (&'static str, String)> {
    let def = lookup
        .find(q)
        .ok_or_else(|| rtemis_r8::r8d::undeclared_fault(q))?;
    let fields = field_names(def, variant, lookup).ok_or_else(|| {
        (
            "unknown_variant",
            format!("`{q}` has no variant `{}`", variant.unwrap_or_default()),
        )
    })?;
    let cls = class(q, variant, lookup);
    let cls: Vec<&str> = cls.iter().map(String::as_str).collect();
    let record = || rtemis_r8::canonical::declaration_record(q, lookup);
    let ancestors = lookup.ancestors(q);
    Ok(new_identity(
        q, variant, &fields, &cls, hash, &ancestors, &record, false, 0,
    ))
}

/// The identity of a value of the table `q` made under the declarations
/// `lookup`, in which `q` has the declaration hash `hash`, whose columns are
/// `names`, a character vector, and whose metadata is `meta`; unprotected, as
/// [`identity_under`] makes it.
pub(crate) fn table_identity_under(
    q: &QualifiedName,
    hash: Digest,
    lookup: &dyn TypeLookup,
    names: SEXP,
    meta: Arc<TableMetadata>,
) -> std::result::Result<SEXP, (&'static str, String)> {
    let base = identity_under(q, None, hash, lookup)?;
    unsafe {
        let base = Rf_protect(base);
        let f: unsafe extern "C" fn(SEXP, SEXP, SEXP) -> SEXP =
            std::mem::transmute(load_fn(&TABLE));
        let m = Rf_protect(if meta.stores_nothing() {
            R_NilValue
        } else {
            metadata_pointer(meta)
        });
        let id = f(base, names, m);
        Rf_unprotect(2);
        Ok(id)
    }
}

/// The tag of an external pointer to a table's metadata.
fn metadata_tag() -> SEXP {
    unsafe { extendr_ffi::Rf_install(c"r8_table_metadata".as_ptr()) }
}

/// An external pointer that holds a reference to `meta`, which its finalizer
/// drops; unprotected.
fn metadata_pointer(meta: Arc<TableMetadata>) -> SEXP {
    unsafe {
        let p = Rf_protect(extendr_ffi::R_MakeExternalPtr(
            Arc::into_raw(meta) as *mut std::ffi::c_void,
            metadata_tag(),
            R_NilValue,
        ));
        extendr_ffi::R_RegisterCFinalizerEx(p, Some(drop_metadata), extendr_ffi::Rboolean::TRUE);
        Rf_unprotect(1);
        p
    }
}

/// The finalizer of a pointer of [`metadata_pointer`]: drops its reference.
unsafe extern "C" fn drop_metadata(p: SEXP) {
    unsafe {
        let a = extendr_ffi::R_ExternalPtrAddr(p) as *const TableMetadata;
        if !a.is_null() {
            extendr_ffi::R_ClearExternalPtr(p);
            drop(Arc::from_raw(a));
        }
    }
}

/// The metadata that the external pointer `p` of [`metadata_pointer`] holds;
/// `None` for any other object.
fn metadata_at<'a>(p: SEXP) -> Option<&'a TableMetadata> {
    unsafe {
        if extendr_ffi::TYPEOF(p) != SEXPTYPE::EXTPTRSXP
            || extendr_ffi::R_ExternalPtrTag(p) != metadata_tag()
        {
            return None;
        }
        let a = extendr_ffi::R_ExternalPtrAddr(p) as *const TableMetadata;
        a.as_ref()
    }
}

/// The metadata of the table value `x`, which its identity holds for as long
/// as `x` lives: the type that each column stores and the facts of each
/// column, by position; `None` for a value whose columns store none, and for
/// an object that is not a value.
pub(crate) fn table_metadata<'a>(x: SEXP) -> Option<&'a TableMetadata> {
    table_metadata_of(id(x)?)
}

/// [`table_metadata`] of the table values of the identity `id`.
pub(crate) fn table_metadata_of<'a>(id: SEXP) -> Option<&'a TableMetadata> {
    metadata_at(unsafe { VECTOR_ELT(id, ID_METADATA) })
}

/// The sensitive columns of the table values of the identity `id`, each its position
/// and whether the table's type declares it, by the registered declaration of their
/// type, or by their own where it is another, with the marks of the registered one; none
/// for a value of another kind.
fn sensitive_columns_of(id: SEXP) -> Vec<(usize, bool)> {
    let name = string_elt(unsafe { VECTOR_ELT(id, ID_TYPE) }, 0).unwrap_or_default();
    let Ok(q) = QualifiedName::parse(&name) else {
        return Vec::new();
    };
    let docs = match standing(id) {
        Standing::Other => shown_declarations(id),
        _ => Some(crate::declare::registry().snapshot()),
    };
    let empty = TableMetadata::empty(0);
    let meta = table_metadata_of(id).unwrap_or(&empty);
    let columns = match docs.as_deref().and_then(|d| d.find(&q)) {
        Some(TypeDef::Table(def)) => def.columns.as_slice(),
        _ => &[],
    };
    if !meta.has_sensitive() && !columns.iter().any(|c| c.sensitive) {
        return Vec::new();
    }
    let index = NameIndex::new(columns.len());
    let names = names_of(id);
    (0..crate::rview::xlen(names))
        .filter_map(|i| {
            let name = string_elt(names, i)?;
            let own = find_at(&index, i, &name, |j| columns[j].name.as_str());
            is_sensitive(own.map(|j| &columns[j].field), meta, i).then_some((i, own.is_some()))
        })
        .collect()
}

/// The sensitive fields of the values of the identity `id`, or the sensitive columns of a
/// table's, for `value.c`: the generation of the registry, then their positions from 0;
/// unprotected.
///
/// # Safety
///
/// `id` is an identity; called on R's main thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_sensitive_positions(id: SEXP) -> SEXP {
    let mut out = vec![r8_registry_generation()];
    let fields = with_fields(id, |_, fields| {
        let marked = fields.iter().enumerate().filter(|(_, f)| f.sensitive);
        marked.map(|(i, _)| i as f64).collect::<Vec<_>>()
    });
    // A type of tables has no fields.
    out.extend(fields.unwrap_or_else(|| {
        let columns = sensitive_columns_of(id).into_iter();
        columns.map(|(i, _)| i as f64).collect()
    }));
    unsafe {
        let x = Rf_allocVector(SEXPTYPE::REALSXP, out.len() as isize);
        std::ptr::copy_nonoverlapping(out.as_ptr(), extendr_ffi::REAL(x), out.len());
        x
    }
}

/// The sensitive columns of the table value `x`, in order, each its name and whether
/// the type of `x` declares it.
pub(crate) fn sensitive_columns(x: SEXP) -> Vec<(String, bool)> {
    let Some(id) = id(x) else {
        return Vec::new();
    };
    let names = names_of(id);
    let name = |i: usize| string_elt(names, i).unwrap_or_default().into_owned();
    let at = sensitive_columns_of(id).into_iter();
    at.map(|(i, declared)| (name(i), declared)).collect()
}

/// The record of the refusal of a call that gives cells of the table value `x` out of
/// R8, which `value.c` raises: of its column `at`, from 0, or, where `at` is negative,
/// of the table in the form `exit`, a string ([`Exit::name()`]); unprotected.
///
/// # Safety
///
/// `x` is a table value with a sensitive column, which column `at` is; called on R's
/// main thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_exit_refused(x: SEXP, at: isize, exit: SEXP) -> SEXP {
    let mut sensitive = sensitive_columns(x);
    let mut form = exit_of(exit).unwrap_or(Exit::Column);
    if at >= 0 {
        form = Exit::Column;
        let read = id(x).and_then(|id| string_elt(names_of(id), at as usize));
        sensitive.retain(|(name, _)| Some(name.as_str()) == read.as_deref());
    }
    let received = || crate::diagnostic::received_of(x);
    let columns = crate::rview::xlen(x);
    let refusal = SensitiveExit::of(form, sensitive, columns, received).expect("sensitive");
    unsafe { crate::diagnostic::record_r(&Diagnostic::refusal(&refusal, &RSyntax)).get() }
}

/// The form that the string `exit` names.
fn exit_of(exit: SEXP) -> Option<Exit> {
    if unsafe { extendr_ffi::TYPEOF(exit) } != SEXPTYPE::STRSXP {
        return None;
    }
    Exit::of(&string_elt(exit, 0)?)
}

/// Whether `columns` are the columns that the type of the table value `x`
/// declares, by name and in order: the type whose metadata the identity of
/// `x` holds.
pub(crate) fn declares<C: rtemis_r8::ir::Column>(x: SEXP, columns: &[C]) -> bool {
    let Some(id) = id(x) else {
        return false;
    };
    let base = unsafe { VECTOR_ELT(id, ID_BASE) };
    let of = if base == unsafe { R_NilValue } {
        id
    } else {
        base
    };
    let names = unsafe { VECTOR_ELT(of, ID_NAMES) };
    crate::rview::xlen(names) == columns.len()
        && columns
            .iter()
            .enumerate()
            .all(|(i, c)| string_elt(names, i).as_deref() == Some(c.field().name.as_str()))
}

/// The position of the column `name` among the columns of the table value
/// `x`.
pub(crate) fn column_position(x: SEXP, name: &str) -> Option<usize> {
    let names = unsafe { VECTOR_ELT(id(x)?, ID_NAMES) };
    (0..crate::rview::xlen(names)).find(|&i| string_elt(names, i).as_deref() == Some(name))
}

/// The record of a table's metadata (`rtemis_r8::record::encode_table_metadata`),
/// a raw vector, of the external pointer `metadata`; `NULL` for `NULL`, which
/// `value.c` writes in a saved value's state.
///
/// # Safety
///
/// Called by `value.c` on R's main thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_metadata_record(metadata: SEXP) -> SEXP {
    let Some(m) = metadata_at(metadata) else {
        return unsafe { R_NilValue };
    };
    let bytes = std::panic::catch_unwind(|| rtemis_r8::record::encode_table_metadata(m));
    let Ok(bytes) = bytes else {
        return unsafe { R_NilValue };
    };
    raw(&bytes)
}

/// The external pointer to the metadata that the raw vector `record` encodes
/// for a table of `columns` columns, read from a saved value of the type
/// `type_name`, a string; for a record that does not decode, the null pointer,
/// with `refusal` set to the core's record (`tables::serialized_refusal()`),
/// which `value.c` raises. Unprotected.
///
/// # Safety
///
/// Called by `value.c` on R's main thread, with a raw vector and a writable
/// `refusal`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_metadata_of_record(
    record: SEXP,
    columns: extendr_ffi::R_xlen_t,
    type_name: SEXP,
    refusal: *mut SEXP,
) -> SEXP {
    let bytes = unsafe {
        std::slice::from_raw_parts(
            extendr_ffi::RAW(record),
            extendr_ffi::Rf_xlength(record) as usize,
        )
    };
    let decoded = std::panic::catch_unwind(|| {
        rtemis_r8::record::decode_table_metadata(bytes, columns as usize)
    });
    let fault = match decoded {
        Ok(Ok(m)) => return metadata_pointer(Arc::new(m)),
        Ok(Err(e)) => Metadata(e),
        Err(_) => Part(SerializedPart::Metadata),
    };
    let ty = string_elt(type_name, 0);
    unsafe { *refusal = serialized_refused(ty.as_deref(), fault) };
    std::ptr::null_mut()
}

/// The first column of the table value `x`, read from a stream, whose vector
/// states another kind, other levels, or another zone than the type that the
/// table's metadata or its type's declaration gives it, as the core's record
/// of `object_altered` whose cause is that column's difference
/// (`rtemis_r8::metadata::column_difference()`), which `value.c`
/// raises; `R_NilValue` where every column agrees. Unprotected. A column that its type declares
/// takes the declaration that the value was made under. The cells are not
/// read: `r8validate()` checks them. A value whose names are not all UTF-8
/// text, none missing, is refused (`SerializedPart::NameText`), so that its
/// identity covers its names, as it does those of a value that R8 makes
/// ([`names_held()`]).
///
/// # Safety
///
/// Called by `value.c` on R's main thread, with the value that it read.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_saved_table_check(x: SEXP) -> SEXP {
    let fault = match std::panic::catch_unwind(|| saved_difference(x)) {
        _ if !names_held(x) => Part(SerializedPart::NameText),
        Ok(None) => return unsafe { R_NilValue },
        Ok(Some(difference)) => {
            let ty = type_name(x);
            let d = tables::columns_changed(ty.as_deref(), difference, &RSyntax);
            return unsafe { crate::diagnostic::record_r(&d).get() };
        }
        Err(_) => Part(SerializedPart::Table),
    };
    serialized_refused(type_name(x).as_deref(), fault)
}

/// Whether the names of the value `x`, as its identity holds them, are all
/// UTF-8 text, none missing: the names that `Access::table()` reads, and
/// that a value's identity covers for `Access::columns_by_name()`.
fn names_held(x: SEXP) -> bool {
    let n = id(x).map_or(unsafe { R_NilValue }, names_of);
    crate::rview::names_text(n).is_ok() && crate::rview::strings(n).iter().all(Option::is_some)
}

/// [`r8_saved_table_check`] in Rust.
fn saved_difference(x: SEXP) -> Option<ColumnDifference> {
    use crate::rview::{attr, column_kind, host_zone, sym_levels, xlen};
    let id = id(x)?;
    let meta = table_metadata(x);
    let names = names_of(id);
    let columns = fields(x);
    // The declaration that the value was made under, which is read only where
    // its type declares a column: the names of the value's base identity, or
    // all of them where the value has its type's identity.
    let base = unsafe { VECTOR_ELT(id, ID_BASE) };
    let declares = xlen(if base == unsafe { R_NilValue } {
        names
    } else {
        names_of(base)
    }) > 0;
    let made = declares.then(|| shown_declarations(id)).flatten();
    let q = QualifiedName::parse(&type_name(x)?).ok()?;
    let declared: &[rtemis_r8::ir::ColumnDef] = match made.as_deref().and_then(|m| m.find(&q)) {
        Some(TypeDef::Table(t)) => &t.columns,
        _ => &[],
    };
    // A column is at its declared position in most tables, and found by its
    // name in the others.
    let by_name = std::cell::OnceCell::new();
    let declaration = |i: usize, name: &str| {
        let at = |k: usize| declared[k].name.as_str();
        match declared.get(i) {
            Some(c) if c.name.as_str() == name => Some(c),
            _ => by_name
                .get_or_init(|| NameIndex::new(declared.len()))
                .find(name, at)
                .first()
                .map(|k| &declared[k]),
        }
    };
    let hidden = crate::rview::hides_values();
    for i in 0..xlen(columns) {
        let col = unsafe { VECTOR_ELT(columns, i as isize) };
        let kind = column_kind(col);
        let name = string_elt(names, i).unwrap_or_default();
        let own = declaration(i, &name);
        let ty = (meta.and_then(|m| m.stored_type(i))).or(own.map(|c| &c.ty));
        let levels: Vec<Cow<str>> = match kind {
            Some(rtemis_r8::metadata::ColumnKind::Factor { .. }) => {
                let l = attr(col, sym_levels());
                (0..xlen(l))
                    .map(|k| string_elt(l, k).unwrap_or(Cow::Borrowed("NA")))
                    .collect()
            }
            _ => Vec::new(),
        };
        let levels: Vec<&str> = levels.iter().map(|l| l.as_ref()).collect();
        let zone = match kind {
            Some(rtemis_r8::metadata::ColumnKind::DateTime) => host_zone(col),
            _ => rtemis_r8::access::HostZone::Unset,
        };
        // A column whose declaration is not found counts as sensitive.
        let withheld = hidden
            || (own.is_none() && declares && declared.is_empty())
            || meta.map_or(own.is_some_and(|c| c.sensitive), |m| {
                rtemis_r8::access::is_sensitive(own.map(|c| &c.field), m, i)
            });
        let (zone, base) = (zone.name(), rtemis_r8::problem::Syntax::base(&RSyntax));
        let why = column_difference(&name, ty, kind, &levels, zone, withheld, base);
        if why.is_some() {
            return why;
        }
    }
    None
}

/// Whether the identity `id` of a table's value was made from the identity of
/// the registered declaration of `q`, either as that identity or with it as its
/// base.
pub(crate) fn is_of_registered_declaration(
    id: SEXP,
    q: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> bool {
    let base = unsafe { VECTOR_ELT(id, ID_BASE) };
    let base = if base == unsafe { R_NilValue } {
        id
    } else {
        base
    };
    identity(q, None, lookup).is_ok_and(|registered| registered == base)
}

/// What an identity's values are against the registry, which the stamp of the
/// identity holds as its number at a generation (`value.c`).
#[derive(Clone, Copy, PartialEq, Eq)]
enum Standing {
    /// Of another declaration than the registered one of their type.
    Other = 0,
    /// Of the registered declaration, and checked under the codecs on which
    /// they depend.
    Current = 1,
    /// Of the registered declaration, and not checked under the latest codec
    /// on which they depend: values read from a stream, and values made before
    /// that codec was registered. Storage is no part of a declaration, so a
    /// value of the type stored in R has the declaration of one stored in Rust.
    Unchecked = 2,
}

/// The number of the registration of codecs that the values of the identity
/// `id` are checked under.
fn checked_under(id: SEXP) -> u64 {
    unsafe { *extendr_ffi::REAL(VECTOR_ELT(id, ID_STAMP)).add(2) as u64 }
}

fn set_stamp(id: SEXP, generation: u64, standing: Standing) {
    unsafe {
        let stamp = extendr_ffi::REAL(VECTOR_ELT(id, ID_STAMP));
        *stamp = generation as f64;
        *stamp.add(1) = f64::from(standing as u8);
    }
}

/// What differs between the declaration of the identity `id`, of the
/// registered type `q`, and the registered one, by the core's decision
/// ([`OtherDeclaration::of()`]); `None` where its values are of the registered
/// one. An identity whose declaration does not read, as a damaged stream gives
/// it, is of another.
fn difference(id: SEXP, q: &QualifiedName, lookup: &dyn TypeLookup) -> Option<OtherDeclaration> {
    let Some((hash, ancestors)) = declared(unsafe { VECTOR_ELT(id, ID_RECORD) }) else {
        return Some(OtherDeclaration {
            name: q.clone(),
            changes: Vec::new(),
            read: false,
        });
    };
    let made = || value_declarations(id);
    let registered = crate::construct::registry_declaration_hash(q, lookup);
    OtherDeclaration::of(q, &ancestors, hash, made, lookup, registered, &RSyntax)
}

/// `identity -> Standing`: a comparison of the declaration of `id` with the
/// registered one, or with one whose differences have no part in a value, and of
/// the number of its check with that of the latest codec on which its values
/// depend ([`crate::exports::codec_number()`]). It allocates no R memory and
/// runs no codec; the identity holds the answer until the registry changes.
fn standing(id: SEXP) -> Standing {
    let g = GENERATION.load(Ordering::Relaxed);
    unsafe {
        let stamp = extendr_ffi::REAL(VECTOR_ELT(id, ID_STAMP));
        if *stamp == g as f64 {
            return match *stamp.add(1) {
                1.0 => Standing::Current,
                2.0 => Standing::Unchecked,
                _ => Standing::Other,
            };
        }
    }
    let name = string_elt(unsafe { VECTOR_ELT(id, ID_TYPE) }, 0).unwrap_or_default();
    let found = QualifiedName::parse(&name).map_or(Standing::Other, |q| {
        let docs = crate::declare::registry().snapshot();
        let lookup: &dyn TypeLookup = &*docs;
        if lookup.find(&q).is_none() || difference(id, &q, lookup).is_some() {
            Standing::Other
        } else if checked_under(id) < crate::exports::codec_number(&q, lookup) {
            Standing::Unchecked
        } else {
            Standing::Current
        }
    });
    set_stamp(id, g, found);
    found
}

/// Whether the values of the identity `id` are of the registered declaration of
/// their type, and checked under the codecs on which they depend
/// ([`standing()`]).
pub(crate) fn current(id: SEXP) -> bool {
    standing(id) == Standing::Current
}

/// Whether `x` is a value of the registered declaration of its type, checked
/// under the codecs on which it depends: one for which [`other()`] and
/// [`refusal()`] both give `None`. It reads the identity of `x` once.
pub(crate) fn is_current(x: SEXP) -> bool {
    id(x).is_some_and(current)
}

/// Whether the value `x` is of the registered declaration of its type, and a
/// codec on which it depends has not checked it.
pub(crate) fn is_unchecked(x: SEXP) -> bool {
    id(x).is_some_and(|id| standing(id) == Standing::Unchecked)
}

/// What the codecs on which a value depends find in it ([`admit()`]).
pub(crate) enum Admission {
    /// Each admits the value of its type, or none is registered.
    Admitted,
    /// The value or one that it holds fails its type or is refused, which the
    /// validator states at its path. It runs the codec of a refused value again
    /// to state the refusal, once for each value that holds it: `k + 1` runs in
    /// a validation of a value that `k` values hold, and one more in
    /// [`refusal()`], which checks before it validates.
    Invalid,
    /// The codec of the value's type refuses its fields.
    Refused(Box<Diagnostic>),
}

/// `x -> Admission`: checks a value, or each value of a list, under the codecs
/// on which it depends, once: the values that it holds first, then its own
/// fields, from which the codec of its type builds a state
/// (`crate::rust_stored::check()`); and gives the value the identity of a
/// checked one, in place, so that a later use compares two numbers. A value of
/// another declaration, or with no codec to ask, is admitted without a read of
/// its fields.
///
/// An object of R that another variable, list, or environment also holds is one
/// value, and each holder sees the same value before and after: the same
/// fields, names, class, declaration, serialized form, and hash, since the
/// two identities differ in the number alone. A copy of a value in R's form that
/// was made before the check is checked at its own first use. A jump of R out
/// of a codec, or a value that is refused, leaves the values checked before it
/// with the identity of a checked one, and every value that holds the one it
/// ended at without, so that no value has that identity before all that it
/// holds.
///
/// The check runs a package's code: a caller holds no lock and no borrow. A
/// jump of R out of it is held for the frame that opened the scope
/// (`crate::interrupt::interruptible()`), which continues it, and outside a
/// scope it is the refusal `host_call_failed`.
pub(crate) fn admit(x: SEXP) -> Admission {
    if is_value(x) && !is_unchecked(x) {
        return Admission::Admitted;
    }
    crate::rust_stored::catch_jump(|| admit_all(x))
        .unwrap_or_else(|| Admission::Refused(crate::rust_stored::field_unread()))
}

/// [`admit()`] of the object `x`, a value or a list that holds some, without its
/// protection. The nesting of a value bounds the recursion ([`fit()`]). Of a
/// struct or an enum, a field is read only where its type may hold a value,
/// since a value with a state keeps each field that is read.
fn admit_all(x: SEXP) -> Admission {
    let admitted = |i: usize| {
        let e = unsafe { VECTOR_ELT(x, i as isize) };
        matches!(admit_all(e), Admission::Admitted)
    };
    let Some(id) = id(x) else {
        return if (0..elements(x)).all(admitted) {
            Admission::Admitted
        } else {
            Admission::Invalid
        };
    };
    let q = match type_name(x).map(|t| QualifiedName::parse(&t)) {
        Some(Ok(q)) if standing(id) == Standing::Unchecked => q,
        _ => return Admission::Admitted,
    };
    let docs = crate::declare::registry().snapshot();
    // Read before a codec runs, which may register another.
    let number = crate::exports::codec_number(&q, &*docs);
    let variant = variant(x);
    let fields = (docs.find(&q)).and_then(|def| def.fields(variant.as_deref(), &*docs));
    let may_hold =
        |i: usize| fields.is_none_or(|fs| fs.get(i).is_some_and(|f| f.ty.may_hold_value()));
    if !(0..crate::rview::xlen(x)).all(|i| !may_hold(i) || admitted(i)) {
        return Admission::Invalid;
    }
    let found = crate::rust_stored::check(x, &q, checked_under(id), &*docs);
    if matches!(found, Admission::Admitted) {
        let checked: unsafe extern "C" fn(SEXP, f64) -> SEXP =
            unsafe { std::mem::transmute(load_fn(&CHECKED)) };
        let set: unsafe extern "C" fn(SEXP, SEXP) =
            unsafe { std::mem::transmute(load_fn(&SET_IDENTITY)) };
        unsafe { set(x, checked(id, number as f64)) };
    }
    found
}

/// The number of the elements of the list `x` among which a walk looks for
/// values: 0 for an object that is no list, and for one of a class of R, whose
/// elements the validator does not read, except a data frame, the form of a
/// table field.
fn elements(x: SEXP) -> usize {
    let is_list = crate::rview::sexptype(x) == SEXPTYPE::VECSXP;
    let is_object = unsafe { extendr_ffi::Rf_isObject(x) } != extendr_ffi::Rboolean::FALSE;
    if is_list && (!is_object || crate::rview::inherits(x, "data.frame")) {
        crate::rview::xlen(x)
    } else {
        0
    }
}

/// `x -> Option<refusal>`: the refusal of the value `x`, or of the first among a
/// list of values, by a codec on which it depends, the codec's own
/// (`codec_state_build_failed`), or, for a value that it holds, the record of
/// the problems at their paths (`value_problems`); `None` for a value that
/// [`admit()`] admits.
pub(crate) fn refusal(x: SEXP) -> Option<Box<Diagnostic>> {
    if !is_value(x) {
        let of = |i| refusal(unsafe { VECTOR_ELT(x, i as isize) });
        return (0..elements(x)).find_map(of);
    }
    match admit(x) {
        Admission::Admitted => None,
        Admission::Refused(d) => Some(d),
        Admission::Invalid => {
            let name = type_name(x)?;
            let q = QualifiedName::parse(&name).ok()?;
            let docs = crate::declare::registry().snapshot();
            let errors = crate::rust_stored::catch_jump(|| {
                crate::construct::with_cache(|cache| {
                    let v = crate::rview::RView::Whole(x);
                    crate::checks::validate_access(v, &q, &*docs, cache)
                })
            });
            let Some(errors) = errors else {
                return Some(crate::rust_stored::field_unread());
            };
            let refused = || crate::rust_stored::value_refusal(&errors, &name, &*docs);
            (!errors.is_empty()).then(|| Box::new(refused()))
        }
    }
}

/// [`current`] for R8's C code; 1 or 0.
///
/// # Safety
///
/// `id` is an identity; called on R's main thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_identity_current(id: SEXP) -> i32 {
    std::panic::catch_unwind(|| i32::from(current(id))).unwrap_or(0)
}

thread_local! {
    /// Whether a value of another declaration than the registered one reads as
    /// one of its type, for what looks at values.
    static LOOKING: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// The outcome of `f`, which looks at values: those of other declarations read
/// as of their types. `None` when R jumped out of `f`.
pub(crate) fn looking<T>(f: impl FnMut() -> T) -> Option<T> {
    let before = LOOKING.replace(true);
    let out = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        crate::rust_stored::catch_jump(f)
    }));
    LOOKING.set(before);
    out.unwrap_or_else(|p| std::panic::resume_unwind(p))
}

thread_local! {
    /// Whether a comparison met a value of another declaration than the
    /// registered one, in a field that names no type.
    static MET: std::cell::Cell<Option<SEXP>> = const { std::cell::Cell::new(None) };
}

/// Records that `x` was read as a value of the type that it names.
pub(crate) fn meet(x: SEXP) {
    if id(x).is_some_and(|id| standing(id) == Standing::Other) {
        MET.set(Some(x));
    }
}

/// The outcome of `f`, a comparison, and a value of another declaration that it
/// met.
pub(crate) fn meeting<T>(f: impl FnOnce() -> T) -> (T, Option<SEXP>) {
    MET.set(None);
    let out = f();
    (out, MET.take())
}

/// `x -> nothing, or why not`: whether the validator reads the value `x` as one
/// of its type: one of the registered declaration that the codec of its type
/// does not refuse, which is checked here at its first use ([`admit()`]). The
/// error is the codec's refusal, or `None` for a value of another declaration
/// and for an object that is no value. The validator, which reads the fields
/// after this answer, states the problems of an [`Admission::Invalid`] one at
/// their paths.
///
/// `Access::record()` and `Access::variant()` ask it, through
/// `crate::rview::check_type()`. Every other walk that asks it reads a checked
/// value, or none for which this function runs a codec: a hash, a document, and
/// the literal of a default follow a validation of the same value; an equality
/// and a write of a `.r8d` file follow [`refusal()`]; `r8resolve()` follows
/// `require_current()`; and a layout reads an unchecked value under
/// [`looking()`], as a file's reader does.
pub(crate) fn usable(x: SEXP) -> std::result::Result<(), Option<Box<Diagnostic>>> {
    let id = id(x).ok_or(None)?;
    if LOOKING.get() {
        return Ok(());
    }
    match standing(id) {
        Standing::Current => Ok(()),
        Standing::Other => Err(None),
        Standing::Unchecked => match admit(x) {
            Admission::Admitted | Admission::Invalid => Ok(()),
            Admission::Refused(d) => Err(Some(d)),
        },
    }
}

/// The declarations that a value was made under: of its type and of every type
/// that it reaches; `None` when this R8 does not read them. The record's
/// pointer holds them once read, for every identity of the declaration.
pub(crate) fn value_declarations(id: SEXP) -> Option<std::sync::Arc<Snapshot>> {
    let p = unsafe { VECTOR_ELT(id, ID_RECORD) };
    let bytes = record_bytes(p)?;
    let held = unsafe { extendr_ffi::R_ExternalPtrAddr(p) } as *const Snapshot;
    if !held.is_null() {
        // SAFETY: the address holds a reference of `hold_declarations()`, which
        // the finalizer alone drops.
        unsafe {
            Arc::increment_strong_count(held);
            return Some(Arc::from_raw(held));
        }
    }
    let (q, hash) = declaration_name_and_hash(id)?;
    let docs = rtemis_r8::update::read_declaration_record(bytes, &q, hash).ok()?;
    let docs = Arc::new(Snapshot::new(Arc::new(docs)));
    hold_declarations(p, docs.clone());
    Some(docs)
}

/// [`value_declarations()`] as a print, a read of a field, and a message take them: with
/// the marks of the sensitive fields that the registered declarations add, whatever else
/// they declare otherwise ([`Snapshot::marked()`]).
pub(crate) fn shown_declarations(id: SEXP) -> Option<Arc<Snapshot>> {
    let made = value_declarations(id)?;
    let marked = made.marked(&*crate::declare::registry().snapshot());
    Some(marked.map_or(made, Arc::new))
}

/// A value within another, the first that a walk meets of its declaration: its
/// type and its declaration hash.
pub(crate) struct Within {
    pub(crate) value: SEXP,
    pub(crate) q: QualifiedName,
    pub(crate) hash: Digest,
}

impl Within {
    /// Whether the value is of another declaration than the registered one of
    /// its type, or of a type that is not registered.
    pub(crate) fn is_other(&self) -> bool {
        id(self.value).is_none_or(|id| standing(id) == Standing::Other)
    }

    /// The declarations of the value's type and of every type that it reaches,
    /// as the value holds them; `None` where this R8 does not read them.
    pub(crate) fn declarations(&self) -> Option<Arc<Snapshot>> {
        value_declarations(id(self.value)?)
    }
}

/// The number of the declaration that the value `x` holds, the address of its
/// record pointer, which the identities of one declaration share.
pub(crate) fn declaration_number(x: SEXP) -> Option<usize> {
    Some(unsafe { VECTOR_ELT(id(x)?, ID_RECORD) } as usize)
}

/// The qualified names of the ancestors that the type of the value `x` had
/// when `x` was made, the nearest first.
pub(crate) fn ancestors(x: SEXP) -> Option<Vec<String>> {
    declared(unsafe { VECTOR_ELT(id(x)?, ID_RECORD) }).map(|(_, a)| a)
}

/// The values within the value `x`, one for each declaration record that they
/// hold other than `x`'s own, in the order of a walk from `x`. The walk enters
/// every list, and the fields of a Rust-stored value are not entered: a codec
/// builds them by the registered declarations. `None` where a value names no
/// declaration.
pub(crate) fn declarations_within(x: SEXP) -> Option<Vec<Within>> {
    let mut seen: std::collections::HashSet<usize> = std::collections::HashSet::new();
    if let Some(i) = id(x) {
        seen.insert(unsafe { VECTOR_ELT(i, ID_RECORD) } as usize);
    }
    let mut out = Vec::new();
    let mut stack = vec![x];
    while let Some(v) = stack.pop() {
        if unsafe { extendr_ffi::TYPEOF(v) } != SEXPTYPE::VECSXP
            || crate::rust_stored::state_of(v).is_some()
        {
            continue;
        }
        let n = unsafe { extendr_ffi::Rf_xlength(v) };
        for i in (0..n).rev() {
            let e = unsafe { VECTOR_ELT(v, i) };
            if let Some(eid) = id(e) {
                let p = unsafe { VECTOR_ELT(eid, ID_RECORD) };
                if seen.insert(p as usize) {
                    let (q, hash) = declaration_name_and_hash(eid)?;
                    out.push(Within { value: e, q, hash });
                }
            }
            stack.push(e);
        }
    }
    Some(out)
}

/// What differs for the value `x` of a registered type; `None` for one of the
/// registered declaration, checked under its codecs or not, and for one whose
/// type is not registered.
pub(crate) fn other(x: SEXP) -> Option<OtherDeclaration> {
    let id = id(x).filter(|&id| standing(id) == Standing::Other)?;
    let q = QualifiedName::parse(&type_name(x)?).ok()?;
    let docs = crate::declare::registry().snapshot();
    let lookup: &dyn TypeLookup = &*docs;
    lookup.find(&q)?;
    let mut other = difference(id, &q, lookup)?;
    // A removed variant matters to its values.
    if let Some(def) = lookup.find(&q)
        && field_names(def, variant(x).as_deref(), lookup).is_none()
    {
        for c in &mut other.changes {
            if c.code == "variant_removed" && c.type_name == q.to_string() {
                c.effect = Effect::Meaning;
            }
        }
    }
    Some(other)
}

/// Why a value is not used: what differs between the declaration that it was
/// made under and the registered one, or the refusal of a codec on which it
/// depends, which checks it here at its first use (`admit()`).
///
/// @param x An R8 value.
/// @param trait_name,method Optional Character: The trait and the method of a
///   dispatched call whose argument `x` is, which the refusal of a codec then
///   names (`refused_at_dispatch()`).
/// @return List: `message`, character; `changes`, character, what differs;
///   `keeps_meaning`, logical, whether `r8update()` converts the value; or
///   `record`, the record of a codec's refusal; or `NULL` for a value of the
///   registered declaration that its codecs admit, and for one whose type is not
///   registered.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_other(
    x: Robj,
    #[extendr(default = "NULL")] trait_name: Nullable<String>,
    #[extendr(default = "NULL")] method: Nullable<String>,
) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { x.get() }, || {
        let xs = unsafe { x.get() };
        if let Some(o) = other(xs) {
            let changes: Vec<&str> = o.changes.iter().map(|c| c.message.as_str()).collect();
            return Ok(list!(
                message = o.message(&RSyntax),
                changes = changes,
                keeps_meaning = o.keeps_meaning()
            )
            .into());
        }
        Ok(refusal(xs).map_or_else(
            || ().into(),
            |d| {
                let d = match (&trait_name, &method) {
                    (Nullable::NotNull(t), Nullable::NotNull(m)) => refused_at_dispatch(*d, t, m),
                    _ => *d,
                };
                list!(record = crate::diagnostic::record_r(&d)).into()
            },
        ))
    })
}

/// Why a value is not updated.
enum Refused {
    /// A list that nests deeper than R8 reads.
    Deep,
    /// A value made under another declaration whose meaning changed, in words.
    Other(String),
    /// A value of a type that no loaded namespace registers.
    Unregistered(String),
    /// A value of the type that the user altered, and why it does not read.
    Altered(String, String),
    /// R8's own failure, in words.
    Internal(String),
    /// A value that fails its type, and the facts that a data frame of a
    /// table's columns does not hold.
    Invalid(String, Vec<ValueError>, FactsLeft),
    /// The object `r8_refused` of the refusal of the codec that builds the
    /// updated value.
    Codec(Robj),
}

impl From<Error> for Refused {
    fn from(e: Error) -> Self {
        Refused::Internal(e.to_string())
    }
}

/// The value of `x` under the registered declarations, when it or a value that
/// it holds was made under others; `None` for an object that holds none. Each
/// value made under another declaration, and what differs, is added to
/// `found`.
fn update_value(
    x: SEXP,
    lookup: &Snapshot,
    levels: u32,
    found: &mut rtemis_r8::update::Updated,
) -> std::result::Result<Option<Robj>, Refused> {
    if levels == 0 {
        return Err(Refused::Deep);
    }
    let Some(id) = id(x) else {
        if crate::rview::sexptype(x) != SEXPTYPE::VECSXP || unsafe { extendr_ffi::ALTREP(x) } != 0 {
            return Ok(None);
        }
        let mut out: Option<Robj> = None;
        for i in 0..crate::rview::xlen(x) as isize {
            if let Some(v) = update_value(unsafe { VECTOR_ELT(x, i) }, lookup, levels - 1, found)? {
                let list =
                    out.get_or_insert_with(|| unsafe { Robj::from_sexp(Rf_shallow_duplicate(x)) });
                unsafe { extendr_ffi::SET_VECTOR_ELT(list.get(), i, v.get()) };
            }
        }
        return Ok(out);
    };
    let name = type_name(x).unwrap_or_default();
    let q = QualifiedName::parse(&name)
        .map_err(|e| Refused::Altered(name.to_string(), e.to_string()))?;
    let variant = variant(x);
    let Some(def) = lookup.find(&q) else {
        return Err(Refused::Unregistered(q.to_string()));
    };
    let is_current = standing(id) != Standing::Other;
    if let Some(o) = other(x) {
        if !o.keeps_meaning() {
            return Err(Refused::Other(format!(
                "it was {}; {}",
                o.what(),
                o.reason()
            )));
        }
        found.add(&o.name.to_string(), &o.changes);
    }
    let Some(names) = field_names(def, variant.as_deref(), lookup) else {
        return Err(Refused::Altered(
            q.to_string(),
            format!("`{q}` has no variant `{}`", variant.unwrap_or_default()),
        ));
    };
    let held = names_of(id);
    let from = fields(x);
    if let TypeDef::Table(t) = def {
        if is_current {
            return Ok(None);
        }
        // The columns hold no value of another type; they are checked and put in
        // the order of the declaration.
        let given: Vec<String> = (0..crate::rview::xlen(held))
            .filter_map(|i| string_elt(held, i).map(Cow::into_owned))
            .collect();
        return match crate::table::check_and_assemble(
            from,
            &given,
            &q,
            t,
            table_metadata(x),
            lookup,
        ) {
            Ok(Ok((v, made))) => {
                crate::conversion::note(
                    crate::conversion::given_values_of_type(&q.to_string(), ""),
                    made,
                );
                Ok(Some(v))
            }
            Ok(Err(errors)) => {
                let names: Vec<&str> = given.iter().map(String::as_str).collect();
                let left = table_metadata(x)
                    .map_or_else(FactsLeft::default, |m| FactsLeft::of(&names, m, t));
                Err(Refused::Invalid(q.to_string(), errors, left))
            }
            Err(e) => Err(Refused::Internal(e.to_string())),
        };
    }
    let mut changed = !is_current;
    let mut values: Vec<Robj> = Vec::with_capacity(names.len());
    for (k, n) in names.iter().enumerate() {
        let at = |i: usize| string_elt(held, i).is_some_and(|h| h == *n);
        let len = crate::rview::xlen(held);
        let i = if k < len && at(k) {
            Some(k)
        } else {
            (0..len).find(|&i| at(i))
        };
        // A field that the value does not hold is absent, R's form of the
        // `null` of its type.
        let absent = i.is_none().then(|| {
            field_type(def, variant.as_deref(), lookup, n)
                .map_or_else(|| ().into(), crate::construct::null_of)
        });
        let v = match (i, &absent) {
            (Some(i), _) => unsafe { VECTOR_ELT(from, i as isize) },
            (None, Some(r)) => unsafe { r.get() },
            (None, None) => unsafe { R_NilValue },
        };
        values.push(match update_value(v, lookup, levels - 1, found)? {
            Some(u) => {
                changed = true;
                u
            }
            None => unsafe { Robj::from_sexp(v) },
        });
    }
    if !changed {
        return Ok(None);
    }
    let list: Robj = List::from_names_and_values(&names, values)?.into();
    let xs = unsafe { list.get() };
    let v = variant.as_deref().unwrap_or("");
    let checked = crate::construct::with_cache(|cache| {
        let draft = crate::rview::RView::Draft(xs, v, None);
        let options = rtemis_r8::validate::Options {
            earlier_levels: true,
            ..Default::default()
        };
        crate::checks::check_access(draft, &q, lookup, cache, options)
    });
    if !checked.errors.is_empty() {
        return Err(Refused::Invalid(
            q.to_string(),
            checked.errors,
            FactsLeft::default(),
        ));
    }
    let out = crate::construct::assemble(
        xs,
        &q,
        v,
        crate::construct::no_nan_in(&checked.changes),
        lookup,
    )?;
    if !is_value(unsafe { out.get() }) {
        return Err(Refused::Codec(out));
    }
    crate::conversion::note(
        crate::conversion::given_values_of_type(&q.to_string(), v),
        checked.changes,
    );
    Ok(Some(out))
}

/// The value of `x` under the registered declarations of its type and of the
/// types that it holds.
///
/// @param x An R8 value, or a list that holds some.
/// @param differences Logical: Whether the result holds the message that lists
///   what differs between the declarations that the values were made under and
///   the registered ones (`update::Updated`).
/// @return List: `value`, and, where `differences` holds and a value was made
///   under another declaration, `differences`, the record of the message; or
///   `record`, the record of the refusal; or `refused`, the refusal of a codec;
///   or `message`, why a value of another declaration is not updated; or
///   `errors` and `of`, the type, of a value that fails its type. The changes
///   that the values' stored forms make are the call's message, which the
///   caller raises.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_update_value(x: Robj, differences: bool) -> Result<List> {
    crate::interrupt::interruptible(unsafe { x.get() }, || {
        let xs = unsafe { x.get() };
        let docs = crate::declare::registry().snapshot();
        // The changes of the values updated are the call's message when every
        // value is updated.
        let hold = crate::conversion::Hold::new();
        // A field read of a Rust-stored value may raise an R error.
        let mut found = rtemis_r8::update::Updated::default();
        let read = crate::rust_stored::catch_jump(|| {
            found = rtemis_r8::update::Updated::default();
            let out = update_value(xs, &docs, 2 * rtemis_r8::validate::MAX_NESTING, &mut found)?;
            // The values that the update kept, whose codecs check them here.
            match refusal(out.as_ref().map_or(xs, |v| unsafe { v.get() })) {
                Some(d) => Err(Refused::Codec(crate::table::refusal(&d))),
                None => Ok(out),
            }
        });
        if matches!(read, Some(Ok(_))) {
            hold.keep();
        } else {
            drop(hold);
        }
        let s = rtemis_r8::problem::RSyntax;
        let received = || crate::diagnostic::received_of(xs);
        let record =
            |d: rtemis_r8::diagnostic::Diagnostic| list!(record = crate::diagnostic::record_r(&d));
        let altered = |ty: String, why: String| {
            rtemis_r8::diagnostic::tables::ObjectAltered {
                object: rtemis_r8::diagnostic::tables::Altered::Value(ty),
                why,
                received: received(),
            }
            .record(&s)
        };
        Ok(match read {
            None => record(altered(
                type_name(xs).map(|t| t.into_owned()).unwrap_or_default(),
                "its fields do not read".to_string(),
            )),
            Some(Ok(None)) => list!(value = x),
            Some(Ok(Some(v))) => match found.record(&RSyntax).filter(|_| differences) {
                Some(d) => list!(value = v, differences = crate::diagnostic::record_r(&d)),
                None => list!(value = v),
            },
            Some(Err(Refused::Deep)) => record(rtemis_r8::diagnostic::Diagnostic::refusal(
                &rtemis_r8::diagnostic::tables::TooDeep {
                    levels: rtemis_r8::validate::MAX_NESTING,
                    received: received(),
                },
                &s,
            )),
            Some(Err(Refused::Unregistered(q))) => {
                record(rtemis_r8::diagnostic::Diagnostic::refusal(
                    &rtemis_r8::diagnostic::relations::Relation::TypeObjectNotLoaded {
                        package: crate::declare::unregistered_package(&q),
                        type_name: q,
                        received: received(),
                    },
                    &s,
                ))
            }
            Some(Err(Refused::Altered(ty, why))) => record(altered(ty, why)),
            Some(Err(Refused::Internal(why))) => record(
                rtemis_r8::diagnostic::tables::Internal {
                    check: "the update of the value".to_string(),
                }
                .record(&why, &s),
            ),
            Some(Err(Refused::Other(message))) => list!(message = message),
            Some(Err(Refused::Codec(refused))) => list!(refused = refused),
            Some(Err(Refused::Invalid(ty, errors, left))) => list!(
                errors = crate::value_errors::value_errors(&errors),
                of = ty,
                units = left.units,
                descriptions = left.descriptions
            ),
        })
    })
}

/// The SHA-256 of the first `n` bytes of a raw vector, read in place.
///
/// @param x Raw.
/// @param n Numeric: The bytes hashed, from 0 to `length(x)`.
/// @return Raw: 32 bytes.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_sha256(x: Raw, n: f64) -> Result<Raw> {
    let bytes = x.as_slice();
    if !(0.0..=bytes.len() as f64).contains(&n) || n.fract() != 0.0 {
        return Err(Error::Other(format!(
            "`n` is {n}; it is a whole number from 0 to {}",
            bytes.len()
        )));
    }
    Ok(Raw::from_bytes(&rtemis_r8::canonical::sha256(
        &bytes[..n as usize],
    )))
}

/// The lines of `all.equal()` for the sensitive fields or columns `names`, in quotes,
/// whose content differs (`rtemis_r8::diagnostic::messages::sensitive::differs_line()`).
///
/// @param names Character.
/// @return Character: One line for each name.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_sensitive_differs(names: Vec<String>) -> Vec<String> {
    names.iter().map(|n| differs_line(n)).collect()
}

/// The text that stands for sensitive content in a comparison
/// (`rtemis_r8::diagnostic::messages::sensitive::compared_mark()`).
///
/// @param x Raw: The content.
/// @return Character: One string.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_sensitive_mark(x: Raw) -> String {
    compared_mark(x.as_slice())
}

/// The variants of the enum of the value `x` under the declaration that `x`
/// carries, for a type that is not registered.
///
/// @param x An R8 value.
/// @return Character: The variants' names, or `NULL` when the value carries no
///   declaration that this R8 reads.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_variants(x: Robj) -> Robj {
    let xs = unsafe { x.get() };
    let (Some(id), Some(name)) = (id(xs), type_name(xs)) else {
        return ().into();
    };
    let Ok(q) = QualifiedName::parse(&name) else {
        return ().into();
    };
    let Some(docs) = value_declarations(id) else {
        return ().into();
    };
    match rtemis_r8::rules::TypeLookup::find(&*docs, &q) {
        Some(rtemis_r8::ir::TypeDef::Enum(e)) => Robj::from(
            e.variants
                .iter()
                .map(|v| v.name.as_str())
                .collect::<Vec<_>>(),
        ),
        _ => ().into(),
    }
}

/// A shallow duplicate of the value `x`, with its identity: R's `unclass()`
/// and `attr<-` wrap a list of 64 elements or more in an object of another
/// class, which is no value.
///
/// @param x An R8 value.
/// @return The duplicate.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_copy(x: Robj) -> Robj {
    unsafe { Robj::from_sexp(Rf_shallow_duplicate(x.get())) }
}

/// The generation of the registry, under which `value.c` holds the sensitive fields of an
/// identity.
#[unsafe(no_mangle)]
pub extern "C" fn r8_registry_generation() -> f64 {
    GENERATION.load(Ordering::Relaxed) as f64
}

/// What `f` makes of the type of the values of the identity `id`, by its qualified name and
/// its variant after `@`, and of their fields, by the registered declaration, or by their
/// own where it is another; `None` for a table, and where this R8 does not read the
/// declaration.
fn with_fields<T>(id: SEXP, f: impl FnOnce(&str, &[FieldDef]) -> T) -> Option<T> {
    let q = QualifiedName::parse(&type_name_of(id)?).ok()?;
    let docs = match standing(id) {
        Standing::Other => shown_declarations(id)?,
        _ => crate::declare::registry().snapshot(),
    };
    let variant = unsafe { VECTOR_ELT(id, ID_VARIANT) };
    let variant = match variant == unsafe { R_NilValue } {
        true => None,
        false => string_elt(variant, 0),
    };
    let lookup: &dyn TypeLookup = &*docs;
    let fields = lookup.find(&q)?.fields(variant.as_deref(), lookup)?;
    // The first class of a value is its type, with its variant.
    Some(f(class(&q, variant.as_deref(), lookup).first()?, fields))
}

/// The record of the refusal of a read of the field `at` of the value `x`, from 0, which
/// `value.c` raises; unprotected.
///
/// # Safety
///
/// `x` is a value whose field `at` is sensitive; called on R's main thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_read_refused(x: SEXP, at: isize) -> SEXP {
    let refusal = id(x).and_then(|id| {
        with_fields(id, |label, fields| {
            read_refusal(label, fields.get(at as usize)?, &RSyntax)
        })?
    });
    unsafe { crate::diagnostic::record_r(&refusal.expect("sensitive")).get() }
}

/// The position of a sensitive field of a value, which `r8expose()` reads.
///
/// @param x An R8 value, other than a table.
/// @param name Character: The field name.
/// @return Integer: The position, from 1; or an object of class `r8_refused` for a name
///   that no field has, and for a field that is not sensitive
///   (`rtemis_r8::diagnostic::messages::sensitive::exposed_field()`); `NULL` where this
///   R8 does not read the declaration of the value.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_exposed_field(x: Robj, name: crate::utf8::Utf8) -> Robj {
    let at = id(unsafe { x.get() }).and_then(|id| {
        with_fields(id, |label, fields| {
            exposed_field(label, fields, &name, &RSyntax)
        })
    });
    match at {
        Some(Ok(at)) => (at as i32 + 1).into(),
        Some(Err(d)) => crate::table::refusal(&d),
        None => ().into(),
    }
}

extendr_module! {
    mod value;
    fn r8_exposed_field;
    fn r8_value_copy;
    fn r8_value_variants;
    fn r8_sha256;
    fn r8_sensitive_differs;
    fn r8_sensitive_mark;
    fn r8_value_other;
    fn r8_update_value;
}

/// The identity of a declaration that is not the registered one, for the
/// tests: of the hash `hash` and the ancestors `ancestors`, and of an empty
/// record, whose values are checked under the registration `checked` of codecs.
#[cfg(feature = "oracle")]
pub(crate) fn other_identity(
    q: &QualifiedName,
    variant: Option<&str>,
    names: &[&str],
    class: &[&str],
    hash: Digest,
    ancestors: &[QualifiedName],
    checked: u64,
) -> SEXP {
    new_identity(
        q,
        variant,
        names,
        class,
        hash,
        ancestors,
        &Vec::new,
        false,
        checked,
    )
}

/// A character vector, unprotected.
///
/// # Safety
///
/// Called on R's main thread.
pub(crate) unsafe fn strings(items: &[&str]) -> SEXP {
    unsafe {
        let out = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, items.len() as isize));
        for (i, s) in items.iter().enumerate() {
            SET_STRING_ELT(out, i as isize, mkchar(s));
        }
        Rf_unprotect(1);
        out
    }
}
