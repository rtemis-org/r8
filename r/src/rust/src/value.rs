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

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::tables::SerializedFault::{Column, Declarations, Metadata, Part};
use rtemis_r8::diagnostic::tables::{self, SerializedFault, SerializedPart};
use rtemis_r8::identity::Digest;
use rtemis_r8::ir::{FieldType, TypeDef, VariantKind};
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::update::Effect;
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

/// The elements of an identity (`value.c`).
const ID_TYPE: isize = 0;
const ID_VARIANT: isize = 1;
const ID_NAMES: isize = 2;
const ID_RECORD: isize = 4;
const ID_STAMP: isize = 5;
const ID_BASE: isize = 6;
const ID_METADATA: isize = 7;

/// Receives the functions of `value.c` from `R_init_R8()`.
///
/// # Safety
///
/// `identity`, `held`, `id`, `fields`, `value`, `fit`, `viewed`, `bare`, and `table` are
/// `r8_identity()`, `r8_held_identity()`, `r8_value_id()`, `r8_value_fields()`,
/// `r8_value_new()`, `r8_fields_fit()`, `r8_field_viewed()`,
/// `r8_field_bare()`, and `r8_table_identity()`.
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
    let fields: &[rtemis_r8::ir::FieldDef] = match def {
        TypeDef::Struct(s) => &s.fields,
        TypeDef::Table(_) => return None,
        TypeDef::Enum(e) => {
            let v = e
                .variants
                .iter()
                .find(|v| Some(v.name.as_str()) == variant)?;
            match &v.kind {
                VariantKind::Unit => return None,
                VariantKind::Struct { fields, .. } => fields,
                VariantKind::Newtype { of } => match lookup.find(of) {
                    Some(TypeDef::Struct(s)) => &s.fields,
                    _ => return None,
                },
            }
        }
    };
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
    fn names(fs: &[rtemis_r8::ir::FieldDef]) -> Vec<&str> {
        fs.iter().map(|f| f.name.as_str()).collect()
    }
    match def {
        TypeDef::Struct(s) => Some(names(&s.fields)),
        TypeDef::Table(t) => Some(t.columns.iter().map(|c| c.name.as_str()).collect()),
        TypeDef::Enum(e) => {
            let v = e
                .variants
                .iter()
                .find(|v| Some(v.name.as_str()) == variant)?;
            match &v.kind {
                VariantKind::Unit => Some(Vec::new()),
                VariantKind::Struct { fields, .. } => Some(names(fields)),
                VariantKind::Newtype { of } => match lookup.find(of) {
                    Some(TypeDef::Struct(s)) => Some(names(&s.fields)),
                    _ => None,
                },
            }
        }
    }
}

/// The identity of the values of the registered type `q`, of the variant
/// `variant` for an enum; an error is a code and a message. The session holds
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
    let def = lookup
        .find(q)
        .ok_or_else(|| ("unknown_type", format!("`{q}` is not a registered type")))?;
    let names = field_names(def, variant, lookup)
        .ok_or_else(|| ("unknown_variant", format!("`{q}` has no variant `{v}`")))?;
    let cls = class(q, variant, lookup);
    let cls: Vec<&str> = cls.iter().map(String::as_str).collect();
    // The vectors are R allocations, from which R may jump: no lock is held.
    let record = || rtemis_r8::canonical::declaration_record(q, lookup);
    let hash = crate::construct::registry_declaration_hash(q, lookup);
    let id = new_identity(
        q,
        variant,
        &names,
        &cls,
        hash,
        &lookup.ancestors(q),
        &record,
        true,
    );
    set_stamp(id, g, true);
    let mut guard = m.lock().unwrap_or_else(|e| e.into_inner());
    if guard.0 == g {
        let of = guard.1.entry(q.clone()).or_default();
        of.push((v.into(), Held(id)));
    }
    Ok(id)
}

/// An identity of the parts given (`r8_identity()` in `value.c`), whose
/// declaration is `hash` with the ancestors `ancestors`, the nearest first.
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
) -> SEXP {
    let qname = q.to_string();
    let ancestors: Vec<String> = ancestors.iter().map(ToString::to_string).collect();
    let ancestors: Vec<&str> = ancestors.iter().map(String::as_str).collect();
    unsafe {
        let held: unsafe extern "C" fn(SEXP, SEXP, SEXP) -> SEXP =
            std::mem::transmute(load_fn(&HELD));
        let f: unsafe extern "C" fn(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, i32) -> SEXP =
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
        if held(sym, var, p) == R_NilValue {
            extendr_ffi::R_SetExternalPtrProtected(p, raw(&record()));
        }
        let id = f(sym, ty, var, names, cls, p, i32::from(registered));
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
/// spec: R8/class-system#values-in-r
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
    let held: unsafe extern "C" fn(SEXP, SEXP, SEXP) -> SEXP =
        unsafe { std::mem::transmute(load_fn(&HELD)) };
    let held = unsafe { held(sym, std::ptr::null_mut(), record) != R_NilValue };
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
/// spec: R8/class-system#table-metadata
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
/// [`value_declarations`] reads. spec: R8/r8d#files
pub(crate) fn identity_under(
    q: &QualifiedName,
    variant: Option<&str>,
    hash: Digest,
    lookup: &dyn TypeLookup,
) -> std::result::Result<SEXP, (&'static str, String)> {
    let def = lookup.find(q).ok_or_else(|| {
        (
            "unknown_type",
            format!("`{q}` is not among the declarations"),
        )
    })?;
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
        q, variant, &fields, &cls, hash, &ancestors, &record, false,
    ))
}

/// The identity of a value of the table `q` made under the declarations
/// `lookup`, in which `q` has the declaration hash `hash`, whose columns are
/// `names`, a character vector, and whose metadata is `meta`; unprotected, as
/// [`identity_under`] makes it. spec: R8/r8d#files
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
/// (`rtemis_r8::metadata::saved_column_difference()`), which `value.c`
/// raises; `R_NilValue` where every column agrees. Unprotected. A column that its type declares
/// takes the declaration that the value was made under. The cells are not
/// read: `r8validate()` checks them. spec: R8/class-system#table-metadata
///
/// # Safety
///
/// Called by `value.c` on R's main thread, with the value that it read.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_saved_table_check(x: SEXP) -> SEXP {
    let fault = match std::panic::catch_unwind(|| saved_difference(x)) {
        Ok(None) => return unsafe { R_NilValue },
        Ok(Some(difference)) => Column {
            difference,
            received: crate::diagnostic::received_of(x),
        },
        Err(_) => Part(SerializedPart::Table),
    };
    serialized_refused(type_name(x).as_deref(), fault)
}

/// [`r8_saved_table_check`] in Rust.
fn saved_difference(x: SEXP) -> Option<String> {
    use crate::rview::{attr, column_kind, host_zone, sym_levels, xlen};
    let id = id(x)?;
    let meta = table_metadata(x);
    let names = names_of(id);
    let columns = fields(x);
    // The columns that the value's type declares: those of its base identity,
    // or all of them where the value has its type's identity. The declaration
    // that the value was made under is read only where one of them is.
    let base = unsafe { VECTOR_ELT(id, ID_BASE) };
    let declared = if base == unsafe { R_NilValue } {
        names
    } else {
        names_of(base)
    };
    let declares =
        |name: &str| (0..xlen(declared)).any(|k| string_elt(declared, k).as_deref() == Some(name));
    let made = std::cell::OnceCell::new();
    let declaration = |name: &str| -> Option<rtemis_r8::ir::FieldType> {
        let m = made.get_or_init(|| value_declarations(id));
        let q = QualifiedName::parse(&type_name(x)?).ok()?;
        match m.as_deref()?.find(&q) {
            Some(TypeDef::Table(t)) => t
                .columns
                .iter()
                .find(|c| c.name.as_str() == name)
                .map(|c| c.ty.clone()),
            _ => None,
        }
    };
    for i in 0..xlen(columns) {
        let col = unsafe { VECTOR_ELT(columns, i as isize) };
        let kind = column_kind(col);
        let name = string_elt(names, i).unwrap_or_default();
        let ty: Option<Cow<rtemis_r8::ir::FieldType>> = match meta.and_then(|m| m.stored_type(i)) {
            Some(t) => Some(Cow::Borrowed(t)),
            None if declares(&name) => declaration(&name).map(Cow::Owned),
            None => None,
        };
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
        if let Some(why) = rtemis_r8::metadata::saved_column_difference(
            &name,
            ty.as_deref(),
            kind,
            &levels,
            zone.name(),
        ) {
            return Some(why);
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

fn set_stamp(id: SEXP, generation: u64, current: bool) {
    unsafe {
        let stamp = extendr_ffi::REAL(VECTOR_ELT(id, ID_STAMP));
        *stamp = generation as f64;
        *stamp.add(1) = f64::from(u8::from(current));
    }
}

/// Whether the identity `id` is of the registered declaration of its type, or
/// of one whose differences have no part in a value. It allocates no R memory; the identity holds the answer until the registry
/// changes.
pub(crate) fn current(id: SEXP) -> bool {
    let g = GENERATION.load(Ordering::Relaxed);
    unsafe {
        let stamp = extendr_ffi::REAL(VECTOR_ELT(id, ID_STAMP));
        if *stamp == g as f64 {
            return *stamp.add(1) == 1.0;
        }
    }
    let name = string_elt(unsafe { VECTOR_ELT(id, ID_TYPE) }, 0).unwrap_or_default();
    let is = QualifiedName::parse(&name).is_ok_and(|q| {
        let docs = crate::declare::registry().snapshot();
        let lookup: &dyn TypeLookup = &*docs;
        let made = declared(unsafe { VECTOR_ELT(id, ID_RECORD) });
        let Some((hash, ancestors)) = made.filter(|_| lookup.find(&q).is_some()) else {
            return false;
        };
        let after: Vec<String> = lookup
            .ancestors(&q)
            .iter()
            .map(ToString::to_string)
            .collect();
        ancestors == after
            && (hash == crate::construct::registry_declaration_hash(&q, lookup)
                || value_declarations(id).is_some_and(|made| {
                    rtemis_r8::update::changes(&q, &*made, lookup)
                        .iter()
                        .all(|c| c.effect == Effect::None)
                }))
    });
    set_stamp(id, g, is);
    is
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
    if id(x).is_some_and(|id| !current(id)) {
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

/// Whether the value `x` is one to use: of the registered declaration of its
/// type.
pub(crate) fn usable(x: SEXP) -> bool {
    id(x).is_some_and(|id| LOOKING.get() || current(id))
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

/// A declaration that a value within another was made under: its type, its
/// declaration hash, and the declarations of its type and of every type that
/// it reaches.
pub(crate) struct Within {
    pub(crate) q: QualifiedName,
    pub(crate) hash: Digest,
    pub(crate) docs: Arc<Snapshot>,
}

/// The declarations that the values within the value `x` were made under,
/// one for each declaration record that they hold other than `x`'s own, in
/// the order of a walk from `x`; the registered declarations for a value of
/// the registered declaration of its type. The walk enters every list, and
/// the fields of a Rust-stored value are not entered: a codec builds them by
/// the registered declarations. `None` where this R8 does not read a record.
/// spec: R8/r8d#files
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
                    let docs = if current(eid) {
                        crate::declare::registry().snapshot()
                    } else {
                        value_declarations(eid)?
                    };
                    out.push(Within { q, hash, docs });
                }
            }
            stack.push(e);
        }
    }
    Some(out)
}

/// What differs between the declaration that a value was made under and the
/// registered one.
pub(crate) struct Other {
    q: QualifiedName,
    changes: Vec<rtemis_r8::update::Change>,
    /// Whether R8 reads the declaration that the value was made under.
    read: bool,
}

impl Other {
    /// Whether the value's fields mean the same under both.
    pub(crate) fn keeps_meaning(&self) -> bool {
        self.read && self.changes.iter().all(|c| c.effect < Effect::Meaning)
    }

    /// What differs, as a message goes on after "the value was" or "one".
    fn what(&self) -> String {
        const SHOWN: usize = 4;
        let q = &self.q;
        if !self.read {
            return format!(
                "made under another declaration of `{q}` than the registered one, which this version of R8 does not read"
            );
        }
        // The changes that keep `r8update()` from converting the value first.
        let mut found: Vec<&rtemis_r8::update::Change> = self.changes.iter().collect();
        found.retain(|c| c.effect > Effect::None);
        found.sort_by_key(|c| std::cmp::Reverse(c.effect));
        let mut lines: Vec<String> = found
            .iter()
            .take(SHOWN)
            .map(|c| {
                if c.type_name == q.to_string() {
                    c.message.clone()
                } else {
                    format!("{} (in `{}`)", c.message, c.type_name)
                }
            })
            .collect();
        if found.len() > SHOWN {
            lines.push(format!("and {} more", found.len() - SHOWN));
        }
        format!(
            "made under another declaration of `{q}` than the registered one: {}",
            lines.join("; ")
        )
    }

    /// Why `r8update()` does not convert the value.
    fn reason(&self) -> &'static str {
        match self.changes.iter().find(|c| c.effect == Effect::Meaning) {
            None => "its declaration does not read",
            Some(c) => match c.code {
                "field_added" => "it lacks a field without a default",
                "column_added" => "it lacks a column that the registered declaration requires",
                "field_removed" => "it holds a field that was removed",
                "variant_removed" => "its variant was removed",
                "version_changed" => "another version states that the fields mean something else",
                _ => "its fields may mean something else",
            },
        }
    }

    /// What differs, and whether `r8update()` converts the value.
    pub(crate) fn message(&self) -> String {
        if self.keeps_meaning() {
            format!(
                "{}; r8update() gives its value under the registered one",
                self.what()
            )
        } else {
            format!(
                "{}; r8update() does not convert it: {}",
                self.what(),
                self.reason()
            )
        }
    }
}

/// What differs for the value `x` of a registered type; `None` for one of the
/// registered declaration and for one whose type is not registered.
pub(crate) fn other(x: SEXP) -> Option<Other> {
    let id = id(x).filter(|&id| !current(id))?;
    let q = QualifiedName::parse(&type_name(x)?).ok()?;
    let docs = crate::declare::registry().snapshot();
    let lookup: &dyn TypeLookup = &*docs;
    lookup.find(&q)?;
    let made = value_declarations(id);
    let mut changes = match &made {
        Some(m) => rtemis_r8::update::changes(&q, &**m, lookup),
        None => Vec::new(),
    };
    // A removed variant matters to its values.
    if let Some(def) = lookup.find(&q)
        && field_names(def, variant(x).as_deref(), lookup).is_none()
    {
        for c in &mut changes {
            if c.code == "variant_removed" && c.type_name == q.to_string() {
                c.effect = Effect::Meaning;
            }
        }
    }
    let before = declared(unsafe { VECTOR_ELT(id, ID_RECORD) }).map_or_else(Vec::new, |d| d.1);
    let after: Vec<String> = lookup.ancestors(&q).iter().map(|a| a.to_string()).collect();
    if made.is_some() && before != after {
        let text = |of: &[String]| match of {
            [] => "none".to_string(),
            _ => of.join(", "),
        };
        changes.push(rtemis_r8::update::Change {
            code: "ancestors_changed",
            type_name: q.to_string(),
            message: format!(
                "the ancestors of `{q}` were {}, and are {}",
                text(&before),
                text(&after)
            ),
            effect: Effect::Form,
        });
    }
    Some(Other {
        q,
        changes,
        read: made.is_some(),
    })
}

/// What differs between the declaration that a value was made under and the
/// registered one.
///
/// @param x An R8 value.
/// @return List: `message`, character; `changes`, character, what differs;
///   `keeps_meaning`, logical, whether `r8update()` converts the value; or
///   `NULL` for a value of the registered declaration and for one whose type is
///   not registered.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_other(x: Robj) -> Robj {
    match other(unsafe { x.get() }) {
        None => ().into(),
        Some(o) => {
            let changes: Vec<&str> = o.changes.iter().map(|c| c.message.as_str()).collect();
            list!(
                message = o.message(),
                changes = changes,
                keeps_meaning = o.keeps_meaning()
            )
            .into()
        }
    }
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
    /// A value that fails its type.
    Invalid(String, Vec<ValueError>),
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
    let is_current = current(id);
    if let Some(o) = other(x) {
        if !o.keeps_meaning() {
            return Err(Refused::Other(format!(
                "it was {}; {}",
                o.what(),
                o.reason()
            )));
        }
        found.add(&o.q.to_string(), &o.changes);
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
            Ok(Err(errors)) => Err(Refused::Invalid(q.to_string(), errors)),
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
        return Err(Refused::Invalid(q.to_string(), checked.errors));
    }
    let out = crate::construct::assemble(xs, &q, v, lookup)?;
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
///   `record`, the record of the refusal; or `message`, why a value of another
///   declaration is not updated; or `errors` and `of`, the type, of a value that
///   fails its type. The changes that the values' stored forms make are the
///   call's message, which the caller raises.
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
            update_value(xs, &docs, 2 * rtemis_r8::validate::MAX_NESTING, &mut found)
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
            Some(Ok(Some(v))) => match found.record().filter(|_| differences) {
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
            Some(Err(Refused::Invalid(ty, errors))) => {
                list!(errors = crate::values::errors_list(&errors), of = ty)
            }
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

extendr_module! {
    mod value;
    fn r8_value_copy;
    fn r8_value_variants;
    fn r8_sha256;
    fn r8_value_other;
    fn r8_update_value;
}

/// The identity of a declaration that is not the registered one, for the
/// tests: of the hash `hash` and the ancestors `ancestors`, and of an empty
/// record.
#[cfg(feature = "oracle")]
pub(crate) fn other_identity(
    q: &QualifiedName,
    variant: Option<&str>,
    names: &[&str],
    class: &[&str],
    hash: Digest,
    ancestors: &[QualifiedName],
) -> SEXP {
    new_identity(q, variant, names, class, hash, ancestors, &Vec::new, false)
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
