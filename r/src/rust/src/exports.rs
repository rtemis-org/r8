//! The exports of compiled code: an `R8Exports` table from a package, its
//! registration, and calls of its impl functions and function bodies.
//!
//! A package whose declarations are compiled registers a function returning
//! its static `R8Exports` with `R_RegisterCCallable(pkg, "r8_exports", fn)`
//! (`R8.h`). `r8register()` fetches the table through R8's C routine
//! `exports` (`src/view.c`), as an external pointer tagged with the symbol
//! `r8_exports`, compares the table's types with the package's R
//! declarations ([`r8_exports_refused`]), and passes it to
//! [`r8_register_exports`], which declares the impls of its impl entries and
//! keeps its function pointers. An impl's R method passes the pointer that
//! [`r8_impl_fn`] returns to R8's C routine `invoke`, which calls it. The
//! bodies of functions declared with `rust()` are compared with their
//! declarations ([`r8_exports_functions`]) and kept by the symbol of the
//! function's qualified name ([`r8_register_functions`]), which R8's C routine
//! `native` finds ([`r8_native_function`]).
//!
//! Everything a table points to is static while the package's shared object
//! is loaded, so the registry keeps the pointers themselves.

use std::collections::HashMap;
use std::ffi::{CStr, c_char};
use std::sync::{Mutex, OnceLock};

use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{R_ExternalPtrAddr, R_ExternalPtrTag, Rf_install};
use rtemis_r8::abi::{
    ABI_VERSION, Codec, Exports, FunctionEntry, ImplEntry, MethodFn, POSITION_ANY, POSITION_CLASS,
    POSITION_TYPE, Position,
};
use rtemis_r8::diagnostic::abi::{AbiRefused, AbiTable};
pub(crate) use rtemis_r8::diagnostic::messages::dispatch::CodecStale;
use rtemis_r8::diagnostic::messages::r_package::{
    FunctionSignaturesDiffer, ImplDiffering, ImplSignaturesDiffer,
};
use rtemis_r8::diagnostic::records::RecordHolder;
use rtemis_r8::exports::{ComparedDeclaration, ImplRow};
use rtemis_r8::impl_signature::SignatureMismatch;
use rtemis_r8::ir::{IrDocument, MethodDef, TraitDef, TypeDef, TypeRef};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::problem::r::r_name;

fn fail(message: impl Into<String>) -> Error {
    Error::Other(message.into())
}

/// The error of a table of the package's compiled code whose value differs
/// from the installed R8's, worded by the core with its code.
fn abi_refused(table: AbiTable, found: usize) -> Error {
    fail(AbiRefused { table, found }.text(&RSyntax))
}

/// The size of `R8Exports` in R8's header, the one size of a table that R8
/// reads.
const EXPORTS_SIZE: u32 = rtemis_r8::abi::EXPORTS_SIZE as u32;

/// A registered impl function.
#[derive(Clone, Copy)]
struct ImplFn {
    call: MethodFn,
}

/// A registered codec of a Rust-stored type.
struct CodecPtr {
    table: *const Codec,
    /// The generation of the registry at which the type's declaration was the
    /// one that the codec was compiled against.
    current: Option<u64>,
    /// The package that registered the codec.
    package: String,
    /// The number of the registration that gave the codec, from 1, or that put
    /// it back (`Compiled::put()`).
    number: u64,
}

// The tables are static data of loaded shared objects, read on R's main
// thread only.
unsafe impl Send for CodecPtr {}

/// An impl function's impl, as the text of its key (`rtemis_r8::ir::ImplKey`),
/// and its method.
type ImplFnKey = (String, String);

/// The entries one package registered.
#[derive(Default)]
struct Owned {
    impls: Vec<ImplFnKey>,
    types: Vec<String>,
}

#[derive(Default)]
struct Compiled {
    /// Impl functions by impl and method.
    impls: HashMap<ImplFnKey, ImplFn>,
    /// Codecs of Rust-stored types by qualified name.
    types: HashMap<String, CodecPtr>,
    /// The entries each package registered, for their replacement.
    owned: HashMap<String, Owned>,
    /// The registrations of codecs so far in the session, which number each.
    registrations: u64,
}

/// The impl functions and the codecs that one package registered.
pub(crate) struct Entries {
    impls: Vec<(ImplFnKey, ImplFn)>,
    types: Vec<(String, CodecPtr)>,
}

impl Compiled {
    /// Removes the entries of `package`.
    fn take(&mut self, package: &str) -> Entries {
        let Owned { impls, types } = self.owned.remove(package).unwrap_or_default();
        Entries {
            impls: (impls.into_iter())
                .filter_map(|k| self.impls.remove_entry(&k))
                .collect(),
            types: (types.into_iter())
                .filter_map(|t| self.types.remove_entry(&t))
                .collect(),
        }
    }

    /// Adds the entries of `package`, which holds none. Its codecs take the
    /// number of a registration, also where a failed load puts them back, so
    /// that a value that the codec of the failed load checked is checked again;
    /// and the change of the registry ends what the identities state of the
    /// values (`crate::value::current()`).
    fn put(&mut self, package: &str, entries: Entries) {
        self.owned.insert(
            package.to_string(),
            Owned {
                impls: entries.impls.iter().map(|(k, _)| k.clone()).collect(),
                types: entries.types.iter().map(|(n, _)| n.clone()).collect(),
            },
        );
        self.impls.extend(entries.impls);
        if entries.types.is_empty() {
            return;
        }
        self.registrations += 1;
        crate::construct::record_registry_change();
        let number = self.registrations;
        let numbered = |(n, v): (String, CodecPtr)| (n, CodecPtr { number, ..v });
        self.types.extend(entries.types.into_iter().map(numbered));
    }
}

/// Puts back the entries of `package` that its load took, in place of those
/// that the load registered.
pub(crate) fn put_back_entries(package: &str, entries: Entries) {
    let mut c = compiled_entries().lock().unwrap_or_else(|e| e.into_inner());
    c.take(package);
    c.put(package, entries);
}

fn compiled_entries() -> &'static Mutex<Compiled> {
    static COMPILED: OnceLock<Mutex<Compiled>> = OnceLock::new();
    COMPILED.get_or_init(|| Mutex::new(Compiled::default()))
}

/// The codec of the Rust-stored type `name`, when a package registered one. A
/// type that was declared otherwise after that has no codec to build a value
/// with: the core's message `codec_stale`, which names the package that
/// registered the codec.
pub(crate) fn codec(name: &str) -> std::result::Result<Option<*const Codec>, CodecStale> {
    let mut c = compiled_entries().lock().unwrap_or_else(|e| e.into_inner());
    let Some(v) = c.types.get_mut(name) else {
        return Ok(None);
    };
    let now = crate::construct::GENERATION.load(std::sync::atomic::Ordering::Relaxed);
    if v.current != Some(now) {
        if !crate::pins::is_current(unsafe { (*v.table).module }, name) {
            return Err(CodecStale {
                type_name: name.to_string(),
                pkg: Some(v.package.clone()),
            });
        }
        v.current = Some(now);
    }
    Ok(Some(v.table))
}

/// `(type, declarations) -> number`: the number of the latest registration of
/// a codec on which a value of the type `q` depends, which the identity of a
/// value states once the value is checked (`crate::value::admit()`): of the
/// types that the declaration names, or of every codec where a field may hold a
/// value of a type that it does not name; 0 where no codec is registered. The
/// number of a registration rises and is never given twice, so that a value
/// checked under an earlier codec, less strict than the latest one of its type,
/// is checked again. The types are walked once for a type and a generation of the
/// registry, which `lookup` is (`crate::construct::per_type()`).
pub(crate) fn codec_number(q: &QualifiedName, lookup: &dyn rtemis_r8::rules::TypeLookup) -> u64 {
    static CACHE: crate::construct::PerType<u64> = OnceLock::new();
    let entries = || compiled_entries().lock().unwrap_or_else(|e| e.into_inner());
    if entries().types.is_empty() {
        return 0;
    }
    crate::construct::per_type(&CACHE, q, || {
        let c = entries();
        let reach = rtemis_r8::identity::reach(q, lookup);
        let number = |v: &CodecPtr| v.number;
        let latest = if reach.unnamed {
            c.types.values().map(number).max()
        } else {
            let named = reach.types.iter().map(ToString::to_string);
            named.filter_map(|t| c.types.get(&t)).map(number).max()
        };
        latest.unwrap_or(0)
    })
}

/// `(type, number) -> codec`: the codec of the type `name` ([`codec()`]) that a
/// registration after `number` gave; `None` where the type has none, or one of
/// that registration or before.
pub(crate) fn codec_after(
    name: &str,
    number: u64,
) -> std::result::Result<Option<*const Codec>, CodecStale> {
    let later = {
        let c = compiled_entries().lock().unwrap_or_else(|e| e.into_inner());
        c.types.get(name).is_some_and(|v| v.number > number)
    };
    if later { codec(name) } else { Ok(None) }
}

/// The registered Rust-stored types and whether each codec table holds
/// every function.
///
/// @return List: `type_name` and `complete`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_compiled_types() -> Result<List> {
    let c = compiled_entries()
        .lock()
        .map_err(|_| fail("the registry of compiled exports is unavailable"))?;
    let mut names: Vec<&String> = c.types.keys().collect();
    names.sort();
    let complete: Vec<bool> = names
        .iter()
        .map(|n| {
            let v = unsafe { &*c.types[*n].table };
            v.from_fields.is_some()
                && v.get_field.is_some()
                && v.with_field.is_some()
                && v.drop.is_some()
                && v.owned_bytes.is_some()
        })
        .collect();
    let type_name: Vec<String> = names.into_iter().cloned().collect();
    Ok(list!(type_name = type_name, complete = complete))
}

/// The size of `R8Codec` in R8's header, the one size of a codec that R8
/// reads.
const CODEC_SIZE: u32 = rtemis_r8::abi::CODEC_SIZE as u32;

/// The codec tables of an exports table, each of the size of `R8Codec` in
/// R8's header, which is the array's stride.
fn type_tables(e: &Exports) -> Result<Vec<*const Codec>> {
    if e.types.is_null() || e.n_types == 0 {
        return Ok(Vec::new());
    }
    let base = e.types.cast::<u8>();
    let stride = unsafe { (*e.types).size };
    if stride != CODEC_SIZE {
        return Err(abi_refused(AbiTable::Codecs, stride as usize));
    }
    let mut out = Vec::with_capacity(e.n_types);
    for i in 0..e.n_types {
        let v = unsafe { base.add(i * stride as usize) }.cast::<Codec>();
        let size = unsafe { (*v).size };
        if size != stride {
            return Err(abi_refused(
                AbiTable::Codec(i + 1, stride as usize),
                size as usize,
            ));
        }
        out.push(v);
    }
    Ok(out)
}

/// The impl entries of an exports table, whose array has the stride
/// `impl_size`.
fn impl_entries(e: &Exports) -> Result<Vec<&ImplEntry>> {
    if e.impls.is_null() || e.n_impls == 0 {
        return Ok(Vec::new());
    }
    let size = rtemis_r8::abi::IMPL_ENTRY_SIZE;
    if e.impl_size != size {
        return Err(abi_refused(AbiTable::ImplEntries, e.impl_size));
    }
    let base = e.impls.cast::<u8>();
    Ok((0..e.n_impls)
        .map(|i| unsafe { &*base.add(i * e.impl_size).cast::<ImplEntry>() })
        .collect())
}

/// A NUL-terminated UTF-8 string of a table.
fn text(p: *const c_char, what: &str) -> Result<String> {
    if p.is_null() {
        return Err(fail(format!("the exports table has no {what}")));
    }
    unsafe { CStr::from_ptr(p) }
        .to_str()
        .map(str::to_string)
        .map_err(|_| fail(format!("the exports table's {what} is not UTF-8")))
}

/// The positions of an impl entry of the package `package`.
fn positions(entry: &ImplEntry, package: &str) -> Result<Vec<TypeRef>> {
    if entry.positions.is_null() || entry.n_positions == 0 {
        return Ok(Vec::new());
    }
    let rows: &[Position] =
        unsafe { std::slice::from_raw_parts(entry.positions, entry.n_positions) };
    rows.iter()
        .map(|p| match p.kind {
            POSITION_TYPE => {
                let name = text(p.name, "type name")?;
                let name = QualifiedName::parse(&name).map_err(|e| {
                    fail(format!(
                        "the type name `{name}` of an impl entry of `{package}`: {e}"
                    ))
                })?;
                Ok(TypeRef::Named { name })
            }
            POSITION_CLASS => Err(fail(format!(
                "an impl entry of `{package}` is for the class `{}` of R; the methods of a class of R are written in R",
                text(p.name, "class name")?
            ))),
            POSITION_ANY => Ok(TypeRef::Any),
            other => Err(fail(format!(
                "a position of an impl entry of `{package}` is of the kind {other}, neither R8_POSITION_TYPE nor R8_POSITION_ANY"
            ))),
        })
        .collect()
}

/// The `R8Exports` an external pointer holds, checked: the tag, the ABI
/// version, and the size, which is the size of `R8Exports` in R8's header.
fn exports_of(ptr: &Robj) -> Result<Exports> {
    let x = unsafe { ptr.get() };
    if ptr.rtype() != Rtype::ExternalPtr {
        return Err(fail(
            "`r8_exports` returned another object than an external pointer",
        ));
    }
    let tag = unsafe { R_ExternalPtrTag(x) };
    let expected = unsafe { Rf_install(c"r8_exports".as_ptr()) };
    if tag != expected {
        return Err(fail(
            "the external pointer of `r8_exports` is not tagged `r8_exports`",
        ));
    }
    let p = unsafe { R_ExternalPtrAddr(x) } as *const Exports;
    if p.is_null() {
        return Err(fail(
            "the package's compiled code built no table of R8 exports; the console holds the message of its declarations",
        ));
    }
    // The two first members, which every table of this ABI holds.
    let (version, size) = unsafe { ((*p).abi_version, (*p).size) };
    if version != ABI_VERSION {
        return Err(abi_refused(AbiTable::Version, version as usize));
    }
    if size != EXPORTS_SIZE {
        return Err(abi_refused(AbiTable::Exports, size as usize));
    }
    // The table is of this header's layout, whose every member is a number or
    // a pointer.
    Ok(unsafe { std::ptr::read(p) })
}

/// The declarations of an exports table's declaration record.
#[derive(Default)]
struct Declarations {
    /// The types of the package's namespace.
    types: Vec<TypeDef>,
    /// The traits of the package's namespace.
    traits: Vec<TraitDef>,
    /// The types of other namespaces that the code was compiled against.
    foreign: Vec<(Name, TypeDef)>,
}

/// The declarations of the record of an exports table, whose package declares
/// into the namespace `ns`.
fn record_declarations(e: &Exports, ns: &str) -> Result<Declarations> {
    use rtemis_r8::record::{self, Declaration};
    if e.ir_record.is_null() {
        return Err(fail("the exports table has no declaration record"));
    }
    let bytes = unsafe { std::slice::from_raw_parts(e.ir_record, e.ir_record_len) };
    let entries =
        record::decode(bytes).map_err(|e| fail(RecordHolder::Exports.text(&e, &RSyntax)))?;
    let mut out = Declarations::default();
    for entry in entries {
        let own = entry.namespace.as_str() == ns;
        match entry.declaration {
            Declaration::Type(t) if own => out.types.push(t),
            Declaration::Type(t) => out.foreign.push((entry.namespace, t)),
            Declaration::Trait(t) if own => out.traits.push(t),
            Declaration::Trait(t) => {
                return Err(fail(format!(
                    "the exports table's record declares the trait `{}::{}`; the package declares into `{ns}`",
                    entry.namespace, t.name
                )));
            }
            Declaration::Impl(i) => {
                return Err(fail(format!(
                    "the exports table's record declares an impl of `{}`; R8 builds impl declarations from the impl entries",
                    i.r#trait
                )));
            }
            d @ (Declaration::Function(_) | Declaration::Workflow(_)) => {
                let (kind, name) = (d.kind(), d.name().map_or("", Name::as_str));
                return Err(fail(format!(
                    "the exports table's record declares the {kind} `{}::{name}`; {kind}s in Rust are not declared yet",
                    entry.namespace
                )));
            }
        }
    }
    Ok(out)
}

/// The signature of an impl entry's method, and the record of its impl, read
/// from the entry's `signature`. The entries of one impl have one record, which
/// `read` keeps by its address.
fn signature(
    entry: &ImplEntry,
    method: &str,
    read: &mut HashMap<usize, std::rc::Rc<TraitDef>>,
) -> Result<(rtemis_r8::ir::MethodDef, std::rc::Rc<TraitDef>)> {
    use rtemis_r8::record::{self, Declaration};
    if entry.signature.is_null() {
        return Err(fail(format!(
            "the impl entry of `{method}` states no signature"
        )));
    }
    let held = match read.get(&(entry.signature as usize)) {
        Some(t) => t.clone(),
        None => {
            let bytes = unsafe { std::slice::from_raw_parts(entry.signature, entry.signature_len) };
            let t = record::decode(bytes)
                .map_err(|e| fail(RecordHolder::ImplSignature.text(&e, &RSyntax)))?
                .into_iter()
                .find_map(|e| match e.declaration {
                    Declaration::Trait(t) => Some(std::rc::Rc::new(t)),
                    _ => None,
                })
                .ok_or_else(|| fail("the signature of an impl entry holds no trait"))?;
            read.insert(entry.signature as usize, t.clone());
            t
        }
    };
    let found = held
        .methods
        .iter()
        .find(|m| m.name.as_str() == method)
        .cloned()
        .ok_or_else(|| {
            fail(format!(
                "the signature of an impl entry holds no method `{method}`"
            ))
        })?;
    Ok((found, held))
}

/// The rows of an exports table's impl entries, with their functions.
struct Rows {
    rows: Vec<ImplRow>,
    calls: Vec<ImplFn>,
    /// Each trait with the record of an impl's signatures, once per record.
    records: Vec<(String, std::rc::Rc<TraitDef>)>,
}

/// The rows of `e`, each method read as the one its trait declares in `reg`,
/// and the impl declarations that they make.
fn read_rows(
    e: &Exports,
    package: &str,
    reg: &rtemis_r8::rules::DocumentSet,
) -> Result<(Rows, Vec<rtemis_r8::exports::SignatureProblem>)> {
    let entries = impl_entries(e)?;
    let mut out = Rows {
        rows: Vec::with_capacity(entries.len()),
        calls: Vec::with_capacity(entries.len()),
        records: Vec::new(),
    };
    let mut read = HashMap::new();
    for entry in entries {
        let method = text(entry.method, "method name")?;
        let (signed, held) = signature(entry, &method, &mut read)?;
        let trait_name = text(entry.trait_name, "trait name")?;
        if !out
            .records
            .iter()
            .any(|(_, r)| std::rc::Rc::ptr_eq(r, &held))
        {
            out.records.push((trait_name.clone(), held));
        }
        let row = ImplRow {
            trait_name,
            positions: positions(entry, package)?,
            method,
            signature: signed,
            return_type: None,
        };
        let call = entry.call.ok_or_else(|| {
            fail(format!(
                "the impl function `{}` of `{}` for `{}` is NULL",
                row.method,
                row.trait_name,
                crate::signature::tuple_key(row.positions.iter())
            ))
        })?;
        out.rows.push(row);
        out.calls.push(ImplFn { call });
    }
    rtemis_r8::exports::resolve_methods(&mut out.rows, reg, package).map_err(fail)?;
    // A result may fit a trait that another impl of the table implements.
    let mut with = reg.clone();
    for i in rtemis_r8::exports::impls_from_rows(&out.rows, package).map_err(fail)? {
        let d = with.document_position(&i.r#trait.namespace);
        with.impls_mut(d).push(i);
    }
    let problems = rtemis_r8::exports::check_signatures(&mut out.rows, &with);
    Ok((out, problems))
}

/// `ptr`, `package`, `reg` -> each impl of an exports table whose signature
/// differs from the declaration of its trait in `reg`, in one order, with
/// the method's signature as compiled code states it, none for an accessor
/// and a tag.
fn impls_differing(
    ptr: &Robj,
    package: &str,
    reg: &rtemis_r8::rules::DocumentSet,
) -> Result<Vec<(ImplDiffering, Option<MethodDef>)>> {
    let (rows, problems) = read_rows(&exports_of(ptr)?, package, reg)?;
    let mut out: Vec<_> = (problems.into_iter())
        .map(|p| (ImplDiffering::from(&p), Some(p.signature)))
        .collect();
    let records = rows.records.iter().map(|(n, t)| (n.as_str(), &**t));
    for (of, m) in rtemis_r8::exports::member_problems(records, reg) {
        out.push((ImplDiffering::of_member(&of, &m), None));
    }
    Ok(out)
}

/// The refusal `impl_signatures_differ` of the impls of an exports table
/// whose signatures differ from the declarations of their traits, each
/// method's parameters as an R declaration states them, written by the core
/// with R8's functions and the names of types bare
/// (`ir::source::r::params_source()`, `References::Bare`), and none where the
/// core writes no R source of them; `NULL` where every impl agrees.
///
/// @param ptr The external pointer that `r8_exports` returned.
/// @param package Character: The registering package.
/// @return An object of class `r8_refused`, which the caller raises through
///   `unwrap()`, or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_impl_signatures_refused(ptr: Robj, package: crate::utf8::Utf8) -> Result<Robj> {
    use rtemis_r8::ir::source::r::{References, SourceContext, params_source};
    let reg = crate::declare::snapshot()?;
    let impls = impls_differing(&ptr, &package, &reg)?;
    if impls.is_empty() {
        return Ok(Robj::from(()));
    }
    let check = |l: &rtemis_r8::ir::Literal, ty: &rtemis_r8::ir::FieldType, context, text: &str| {
        crate::reader::read_back(l, ty, context, text, &reg)
    };
    let cx = SourceContext {
        refs: References::Bare,
        check: &check,
        q: None,
    };
    let impls = (impls.into_iter())
        .map(|(i, m)| ImplDiffering {
            declared: m.and_then(|m| params_source(&m, &cx).ok()),
            ..i
        })
        .collect();
    let d = ImplSignaturesDiffer::record(&package, impls, &RSyntax);
    Ok(crate::table::refusal(&d))
}

/// The refusal of the first expression of the rules and computed expressions
/// of an exports table's types that R's source refuses
/// (`rtemis_r8::ir::check_r_source()`): `rule_constant_unspellable` for a
/// constant that R's source cannot spell, and `rule_not_writable` for a part
/// that R's rule text reads back to no rule, which `r8document_rust()` raises
/// through `unwrap()` before it reads the document.
///
/// @param ptr The external pointer that `r8_exports` returned.
/// @param ns Character: The package's namespace.
/// @return An object of class `r8_refused`, or `NULL` where R's source
///   writes every expression.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_exports_unspellable(ptr: Robj, ns: crate::utf8::Utf8) -> Result<Robj> {
    let doc = record_document(&ptr, &ns, false)?;
    let first = rtemis_r8::ir::check_r_source(&doc).into_iter().next();
    Ok(crate::declare::refused_or_null(first.map(|m| {
        rtemis_r8::diagnostic::Diagnostic::message(m.message(), &RSyntax)
    })))
}

/// The IR document of the types of the record of the exports table `ptr`,
/// whose package declares into the namespace `ns`, and of its traits where
/// `traits`.
pub(crate) fn record_document(ptr: &Robj, ns: &str, traits: bool) -> Result<IrDocument> {
    let Declarations {
        types, traits: t, ..
    } = record_declarations(&exports_of(ptr)?, ns)?;
    Ok(IrDocument {
        ir_version: rtemis_r8::ir::IR_VERSION,
        namespace: Name::new(ns).map_err(|e| fail(e.to_string()))?,
        types,
        traits: if traits { t } else { Vec::new() },
        impls: Vec::new(),
        functions: Vec::new(),
        workflows: Vec::new(),
    })
}

/// The lookup of the defaults of a declaration that `r8document_rust()`
/// renders: the registry, with the types of the record of the exports table
/// `ptr` in the namespace `ns` where `ptr` is not `NULL`.
pub(crate) fn render_lookup(ptr: &Robj, ns: &str) -> Result<rtemis_r8::rules::DocumentSet> {
    let reg = crate::declare::snapshot()?;
    let mut lookup = rtemis_r8::rules::DocumentSet::clone(&reg);
    if !ptr.is_null() {
        let doc = record_document(ptr, ns, false)?;
        for t in doc.types {
            lookup.put_type(&doc.namespace, t);
        }
    }
    Ok(lookup)
}

/// What the generated R source of the declarations of an exports table's
/// record reads from its host: the names that the declarations refer to
/// (`rtemis_r8::ir::IrDocument::references()`), and the names of its methods.
///
/// @param ptr The external pointer that `r8_exports` returned.
/// @param ns Character: The package's namespace.
/// @return List: `foreign`, the qualified names of the types and the traits of
///   other namespaces; `traits`, those of the namespace's traits that
///   `type_dyn()` names and the record does not declare; `replacements`, the
///   R source of each replacement generic, by the qualified name of its trait;
///   and `methods`, the names of the methods of the traits that `new_trait()`
///   declares.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_exports_references(ptr: Robj, ns: crate::utf8::Utf8) -> Result<List> {
    let doc = record_document(&ptr, &ns, true)?;
    let mut foreign = Vec::new();
    let mut traits = Vec::new();
    for r in doc.references() {
        let q = r.name();
        if q.namespace != doc.namespace {
            foreign.push(q.to_string());
        } else if matches!(r, rtemis_r8::ir::Reference::Trait(_))
            && !doc.traits.iter().any(|t| t.name == q.name)
        {
            traits.push(q.to_string());
        }
    }
    // The trait of a replacement generic `f<-` is `with_f`, and its object the
    // generic.
    let (of, sources): (Vec<String>, Vec<String>) = (doc.traits.iter())
        .filter(|t| t.generic)
        .filter_map(|t| Some((t, t.methods.first()?.name.as_str())))
        .filter(|(_, m)| m.ends_with("<-"))
        .map(|(t, m)| {
            (
                QualifiedName::new(doc.namespace.clone(), t.name.clone()).to_string(),
                r_name(m),
            )
        })
        .unzip();
    let mut replacements = Robj::from(sources);
    replacements.set_names(of)?;
    let methods: Vec<&str> = (doc.traits.iter().filter(|t| !t.generic))
        .flat_map(|t| t.methods.iter().map(|m| m.name.as_str()))
        .collect();
    Ok(list!(
        foreign = foreign,
        traits = traits,
        replacements = replacements,
        methods = methods
    ))
}

/// The types and traits of an exports table, each compared with its
/// registered declaration (`rtemis_r8::exports::compare_declarations()`). A
/// codec whose type has no declaration in the record is an error.
fn compared(ptr: &Robj, ns: &str) -> Result<Vec<ComparedDeclaration>> {
    let e = &exports_of(ptr)?;
    let Declarations { types, traits, .. } = record_declarations(e, ns)?;
    let namespace = Name::new(ns).map_err(|e| fail(e.to_string()))?;
    let mut codecs = Vec::new();
    for v in type_tables(e)? {
        let name = text(unsafe { (*v).type_name }, "type name")?;
        if !types.iter().any(|t| format!("{ns}::{}", t.name()) == name) {
            return Err(fail(format!(
                "the codec of `{name}` has no declaration in the exports' record"
            )));
        }
        codecs.push(name);
    }
    let reg = crate::declare::snapshot()?;
    Ok(rtemis_r8::exports::compare_declarations(
        &namespace, &types, &traits, &codecs, &reg,
    ))
}

/// Compares the types and traits of an exports table with the registered
/// declarations.
///
/// @param ptr The external pointer that `r8_exports` returned.
/// @param ns Character: The package's namespace.
/// @return List: `type_name`, the qualified names of the types and traits of
///   the record; `status`, `"same"`, `"differs"`, or `"missing"` (no registered
///   declaration); and `codec`, whether the table carries the type's codec.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_exports_compare(ptr: Robj, ns: crate::utf8::Utf8) -> Result<List> {
    let found = compared(&ptr, &ns)?;
    let names: Vec<&str> = found.iter().map(|c| c.name.as_str()).collect();
    let status: Vec<&str> = found.iter().map(|c| c.status.name()).collect();
    let codec: Vec<bool> = found.iter().map(|c| c.codec).collect();
    Ok(list!(type_name = names, status = status, codec = codec))
}

/// The refusal `declarations_differ_exports` of a package whose R
/// declarations differ from its exports table, or `NULL` where they agree
/// (`rtemis_r8::exports::declarations_refused()`).
///
/// @param ptr The external pointer that `r8_exports` returned, or `NULL` for
///   a package without exports.
/// @param ns Character: The package's namespace.
/// @param package Character: The registering package.
/// @param rust_stored Character: The qualified names of the types that the
///   package declares with `storage = "rust"`.
/// @return `NULL`, or an object of class `r8_refused`, which the caller
///   raises through `unwrap()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_exports_refused(
    ptr: Robj,
    ns: crate::utf8::Utf8,
    package: crate::utf8::Utf8,
    rust_stored: Vec<String>,
) -> Result<Robj> {
    let found = if ptr.is_null() {
        Vec::new()
    } else {
        compared(&ptr, &ns)?
    };
    let d = rtemis_r8::exports::declarations_refused(&package, &found, &rust_stored, &RSyntax);
    Ok(d.map_or_else(|| Robj::from(()), |d| crate::table::refusal(&d)))
}

/// Registers an exports table: declares the impls its impl entries make and
/// keeps the codecs of its Rust-stored types and its impl functions,
/// replacing the package's earlier entries. The types are the package's R
/// declarations, registered before, which `r8_exports_refused()` checks
/// against the table.
///
/// @param ptr The external pointer that `r8_exports` returned.
/// @param package Character: The registering package.
/// @param ns Character: The package's namespace.
/// @return List: of each impl function, `trait_name`; `key`, the text of its
///   impl's key; and `method`. `codecs` holds the qualified names of the types
///   whose codecs the table carries. `changed` holds the types of other
///   packages whose registered declarations do not refine those that the code
///   was compiled against: `type_name`, and `message`, of each difference. Or
///   the `r8_refused` list of the registry's refusal of an impl.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_register_exports(
    ptr: Robj,
    package: crate::utf8::Utf8,
    ns: crate::utf8::Utf8,
) -> Result<List> {
    let package: &str = &package;
    let ns: &str = &ns;
    let e = &exports_of(&ptr)?;
    let declared = text(e.package, "package name")?;
    if declared != package {
        return Err(fail(format!(
            "the exports table names the package `{declared}` and is registered by `{package}`"
        )));
    }
    let namespace = Name::new(ns).map_err(|e| fail(e.to_string()))?;
    let held = record_declarations(e, ns)?;
    if e.module.is_null() {
        return Err(fail(format!(
            "the exports table of `{package}` names no module"
        )));
    }
    // Codecs, checked against the registered declarations of their types.
    let reg = crate::declare::snapshot()?;
    let lookup: &dyn rtemis_r8::rules::TypeLookup = &*reg;
    let mut types = Vec::new();
    for v in type_tables(e)? {
        let name = text(unsafe { (*v).type_name }, "type name")?;
        let q = QualifiedName::parse(&name).map_err(|e| fail(e.to_string()))?;
        if q.namespace.as_str() != ns {
            return Err(fail(format!(
                "the codec of `{name}` of `{package}` names a type of another namespace than `{ns}`"
            )));
        }
        if unsafe { (*v).module } != e.module {
            return Err(fail(format!(
                "the codec of `{name}` of `{package}` names another module than the exports table"
            )));
        }
        rtemis_r8::exports::check_codec(&q, unsafe { &*v }, lookup, package).map_err(fail)?;
        types.push((
            name,
            CodecPtr {
                table: v,
                current: None,
                package: package.to_string(),
                number: 0,
            },
        ));
    }
    // Impl functions, whose rows make the impl declarations.
    let (Rows { rows, calls, .. }, problems) = read_rows(e, package, &reg)?;
    if !problems.is_empty() {
        let impls = problems.iter().map(ImplDiffering::from).collect();
        let d = ImplSignaturesDiffer::record(package, impls, &RSyntax);
        return Err(fail(d.render(&RSyntax)));
    }
    let mut impls = rtemis_r8::exports::impls_from_rows(&rows, package).map_err(fail)?;
    rtemis_r8::exports::check_complete(&impls, &reg, package).map_err(fail)?;
    // A narrower result type is checked against the impls declared before it.
    impls.sort_by_key(|i| i.methods.iter().any(|m| m.return_type().is_some()));
    for i in impls {
        crate::declare::ok_or_return!(crate::declare::declare_impl(i, ns)?, |r| r);
    }
    let keys: Vec<ImplFnKey> = rows
        .iter()
        .map(|r| Ok((r.impl_key(package)?.text(), r.method.clone())))
        .collect::<std::result::Result<_, String>>()
        .map_err(fail)?;
    let own = held.types.into_iter().map(|t| (namespace.clone(), t));
    crate::pins::put(package, e.module, own.chain(held.foreign).collect());
    let mut changed_type = Vec::new();
    let mut changed_message = Vec::new();
    for (name, found) in crate::pins::changed_types(e.module, &namespace) {
        for d in found {
            changed_type.push(name.clone());
            changed_message.push(d.message(&RSyntax));
        }
    }
    let mut c = compiled_entries()
        .lock()
        .map_err(|_| fail("the registry of compiled exports is unavailable"))?;
    let names: Vec<String> = types.iter().map(|(n, _)| n.clone()).collect();
    let earlier = c.take(package);
    crate::load::keep(package, |l| &mut l.entries, earlier);
    c.put(
        package,
        Entries {
            impls: keys.iter().cloned().zip(calls).collect(),
            types,
        },
    );
    let trait_names: Vec<String> = rows.iter().map(|r| r.trait_name.clone()).collect();
    let (impl_keys, methods): (Vec<String>, Vec<String>) = keys.into_iter().unzip();
    Ok(list!(
        trait_name = trait_names,
        key = impl_keys,
        method = methods,
        codecs = names,
        changed = list!(type_name = changed_type, message = changed_message)
    ))
}

/// The traits that the impl entries of an exports table name.
///
/// @param ptr The external pointer that `r8_exports` returned.
/// @return Character: The qualified trait names, each once.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_exports_traits(ptr: Robj) -> Result<Vec<String>> {
    let e = &exports_of(&ptr)?;
    let mut out: Vec<String> = Vec::new();
    for entry in impl_entries(e)? {
        let name = text(entry.trait_name, "trait name")?;
        if !out.contains(&name) {
            out.push(name);
        }
    }
    Ok(out)
}

/// The compiled function of the impl `key` for `method`, as an external
/// pointer to the function, which R passes to R8's C routine `invoke`
/// (`r8_native_symbols()`). Its tag holds the trait, the positions as text,
/// the method, and the package `pkg`, which `invoke` names in
/// `rust_body_unregistered` once the package's library unloads.
///
/// @param key Character: The text of the impl's key.
/// @param method Character: The method.
/// @param pkg Character: The package whose exports hold the function.
/// @return An external pointer.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_impl_fn(
    key: crate::utf8::Utf8,
    method: crate::utf8::Utf8,
    pkg: crate::utf8::Utf8,
) -> Result<Robj> {
    let method: &str = &method;
    let parts = crate::declare::impl_key(&key)?;
    let trait_name = parts.r#trait.to_string();
    let tuple = crate::signature::tuple_key(parts.types());
    let f = {
        let c = compiled_entries()
            .lock()
            .map_err(|_| fail("the registry of compiled exports is unavailable"))?;
        c.impls.get(&(key.to_string(), method.to_string())).copied()
    };
    let Some(f) = f else {
        return Err(fail(format!(
            "`{tuple}` has no compiled impl of `{trait_name}` (method `{method}`)"
        )));
    };
    let tag: Robj = vec![&*trait_name, &*tuple, method, &*pkg].into();
    Ok(unsafe {
        Robj::from_sexp(extendr_ffi::R_MakeExternalPtr(
            f.call as *mut std::ffi::c_void,
            tag.get(),
            extendr_ffi::R_NilValue,
        ))
    })
}

/// Clears external pointers to compiled functions, whose package's library
/// unloads or registers again, so a closure that still holds one raises an
/// error in `invoke` rather than calling freed code.
///
/// @param ptrs List: External pointers.
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_clear_external_ptrs(ptrs: List) {
    for p in ptrs.values() {
        let x = unsafe { p.get() };
        if unsafe { extendr_ffi::TYPEOF(x) } == extendr_ffi::SEXPTYPE::EXTPTRSXP {
            unsafe { extendr_ffi::R_ClearExternalPtr(x) };
        }
    }
}

/// The function entries of an exports table, whose array has the stride
/// `function_size`, the size of `R8FunctionEntry` in R8's header.
fn function_entries(e: &Exports) -> Result<Vec<&FunctionEntry>> {
    if e.functions.is_null() || e.n_functions == 0 {
        return Ok(Vec::new());
    }
    let size = rtemis_r8::abi::FUNCTION_ENTRY_SIZE;
    if e.function_size != size {
        return Err(abi_refused(AbiTable::FunctionEntries, e.function_size));
    }
    let base = e.functions.cast::<u8>();
    Ok((0..e.n_functions)
        .map(|i| unsafe { &*base.add(i * e.function_size).cast::<FunctionEntry>() })
        .collect())
}

/// The name and the declaration that a function entry states, in the
/// namespace `ns`.
fn entry_function(entry: &FunctionEntry, ns: &str) -> Result<(String, rtemis_r8::ir::FunctionDef)> {
    use rtemis_r8::record::{self, Declaration};
    let name = text(entry.name, "function name")?;
    if entry.declared_in != rtemis_r8::abi::DECLARED_IN_R {
        return Err(fail(format!(
            "the function entry `{name}` is declared in the language {}; this R8 reads functions declared in R ({})",
            entry.declared_in,
            rtemis_r8::abi::DECLARED_IN_R
        )));
    }
    if entry.declaration.is_null() {
        return Err(fail(format!(
            "the function entry `{name}` states no declaration"
        )));
    }
    let bytes = unsafe { std::slice::from_raw_parts(entry.declaration, entry.declaration_len) };
    let f = record::decode(bytes)
        .map_err(|e| fail(RecordHolder::FunctionEntry(&name).text(&e, &RSyntax)))?
        .into_iter()
        .find_map(|e| match e.declaration {
            Declaration::Function(f) if e.namespace.as_str() == ns => Some(f),
            _ => None,
        })
        .ok_or_else(|| {
            fail(format!(
                "the declaration of the function entry `{name}` holds no function of `{ns}`"
            ))
        })?;
    if f.name.as_str() != name {
        return Err(fail(format!(
            "the function entry `{name}` declares the function `{}`",
            f.name
        )));
    }
    Ok((name, f))
}

/// The refusal `function_signatures_differ` of a package's functions whose
/// bodies are in Rust and differ from its exports table, or `NULL` where
/// none differs (`rtemis_r8::exports::function_differences()`).
///
/// @param ptr The external pointer that `r8_exports` returned, or `NULL` for
///   a package without exports.
/// @param ns Character: The package's namespace.
/// @param package Character: The registering package.
/// @param in_rust Character: The qualified names of the package's functions
///   whose body is `rust()`.
/// @param in_r Character: Those of its functions with a body in R.
/// @return `NULL`, or an object of class `r8_refused`, which the caller
///   raises through `unwrap()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_functions_refused(
    ptr: Robj,
    ns: crate::utf8::Utf8,
    package: crate::utf8::Utf8,
    in_rust: Vec<String>,
    in_r: Vec<String>,
) -> Result<Robj> {
    let ns: &str = &ns;
    let reg = crate::declare::snapshot()?;
    let mut exported: Vec<(String, Vec<SignatureMismatch>)> = Vec::new();
    if !ptr.is_null() {
        for entry in function_entries(&exports_of(&ptr)?)? {
            let (name, have) = entry_function(entry, ns)?;
            let q = format!("{ns}::{name}");
            if exported.iter().any(|(n, _)| *n == q) {
                return Err(fail(format!(
                    "the exports table holds two bodies of `{q}()`; `functions` of `r8::exports!` lists one function of each name"
                )));
            }
            let found = rtemis_r8::exports::body_differences(&q, &have, &*reg);
            exported.push((q, found));
        }
    }
    let differing = rtemis_r8::exports::function_differences(&in_rust, &in_r, exported);
    let d = FunctionSignaturesDiffer::record_of(&package, differing, &*reg, &RSyntax);
    Ok(d.map_or_else(|| Robj::from(()), |d| crate::table::refusal(&d)))
}

/// A registered function body: the compiled function, the symbols of the
/// declaration's parameters in order, `...` included, and, for a body of R8
/// itself, the bodies of its companions (`Own`).
pub(crate) struct Native {
    call: MethodFn,
    params: Vec<extendr_ffi::SEXP>,
    package: String,
    dry_run: Option<MethodFn>,
    explain: Option<MethodFn>,
}

thread_local! {
    // R calls the functions on one thread; the key is the address of the
    // symbol of the function's qualified name, which lives for the session.
    static NATIVE: std::cell::RefCell<HashMap<usize, Native>> =
        std::cell::RefCell::new(HashMap::new());
}

/// The function bodies of one package, by the address of each symbol.
pub(crate) type Bodies = Vec<(usize, Native)>;

/// Removes the function bodies of `package`.
fn take_native(package: &str) -> Bodies {
    NATIVE.with(|n| {
        n.borrow_mut()
            .extract_if(|_, v| v.package == package)
            .collect()
    })
}

/// Removes the function bodies of `package`, which its load holds until it
/// ends (`crate::load`).
fn clear_native(package: &str) {
    crate::load::keep(package, |l| &mut l.bodies, take_native(package));
}

/// Puts back the function bodies of `package` that its load took, in place of
/// those that the load registered.
pub(crate) fn put_back_bodies(package: &str, bodies: Bodies) {
    take_native(package);
    NATIVE.with(|n| n.borrow_mut().extend(bodies));
}

/// Registers the function bodies of an exports table, in place of those the
/// package registered before. Each function is declared, which
/// `r8_exports_functions()` reports otherwise.
///
/// @param ptr The external pointer that `r8_exports` returned.
/// @param package Character: The registering package.
/// @param ns Character: The package's namespace.
/// @return Character: The qualified names of the functions.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_register_functions(
    ptr: Robj,
    package: crate::utf8::Utf8,
    ns: crate::utf8::Utf8,
) -> Result<Vec<String>> {
    let package: &str = &package;
    let ns: &str = &ns;
    let e = &exports_of(&ptr)?;
    let reg = crate::declare::snapshot()?;
    let lookup: &dyn rtemis_r8::rules::TypeLookup = &*reg;
    let mut rows = Vec::new();
    for entry in function_entries(e)? {
        let (name, _) = entry_function(entry, ns)?;
        let q = format!("{ns}::{name}");
        let Some(want) = QualifiedName::parse(&q)
            .ok()
            .and_then(|qn| lookup.function_of(&qn))
        else {
            return Err(fail(format!("`{q}()` is not declared")));
        };
        let call = entry
            .call
            .ok_or_else(|| fail(format!("the compiled body of `{q}()` is NULL")))?;
        let key = std::ffi::CString::new(q.clone()).map_err(|e| fail(e.to_string()))?;
        let symbol = unsafe { Rf_install(key.as_ptr()) };
        let params: Vec<extendr_ffi::SEXP> = want
            .params
            .iter()
            .map(|p| {
                let n = std::ffi::CString::new(p.name())
                    .map_err(|_| fail(format!("a parameter of `{q}()` holds a NUL")))?;
                Ok(unsafe { Rf_install(n.as_ptr()) })
            })
            .collect::<Result<_>>()?;
        rows.push((symbol as usize, q, call, params));
    }
    clear_native(package);
    NATIVE.with(|n| {
        let mut n = n.borrow_mut();
        for (symbol, _, call, params) in &rows {
            n.insert(
                *symbol,
                Native {
                    call: *call,
                    params: params.clone(),
                    package: package.to_string(),
                    dry_run: None,
                    explain: None,
                },
            );
        }
    });
    Ok(rows.into_iter().map(|(_, q, _, _)| q).collect())
}

/// A function of R8 whose body is in Rust: its qualified name, its declared
/// parameters' names in order, `...` included where it is a parameter and not
/// the end of the positional parameters, its body, the bodies of its
/// dry run and its plan, and the generic of R8 whose method it is, which a
/// record of its arguments names as the function that the user calls. Each
/// body takes the checked arguments of the call in the order of `params`.
pub(crate) struct Own {
    pub(crate) name: &'static str,
    pub(crate) params: &'static [&'static str],
    pub(crate) body: MethodFn,
    /// The body that describes what a call would change, for `r8dry_run()`.
    pub(crate) dry_run: Option<MethodFn>,
    /// The body that gives the plan of a call, for `r8explain()`.
    pub(crate) explain: Option<MethodFn>,
    pub(crate) generic: Option<&'static str>,
}

/// The functions of R8 whose bodies are in Rust.
fn own_rows() -> [Own; 25] {
    [
        crate::table::SELECT,
        crate::table::DROP,
        crate::table::SELECT_EACH,
        crate::table::DROP_EACH,
        crate::table::SELECT_LIST,
        crate::table::DROP_LIST,
        crate::table::JOIN,
        crate::table::JOIN_ASOF,
        crate::table::JOIN_OVERLAP,
        crate::table::RENAME,
        crate::table::CLEAN_NAMES,
        crate::table::SET_LEVELS,
        crate::table::RENAME_LEVELS,
        crate::table::NAN_TO_MISSING,
        crate::table::OMIT_MISSING,
        crate::table::REQUIRE_NONMISSING,
        crate::table::UNPIVOT,
        crate::table::SET,
        crate::table::FILTER,
        crate::table::SORT,
        crate::table::DEDUPLICATE,
        crate::table::PAIRWISE_COR,
        crate::table::SUMMARIZE,
        crate::table::PIVOT,
        crate::table::MAP_COLUMNS,
    ]
}

/// The generic of R8 whose method is the function `q`, one of R8's functions
/// whose bodies are in Rust: `R8::select` for `R8::select_names`.
pub(crate) fn own_generic(q: &str) -> Option<&'static str> {
    own_rows()
        .into_iter()
        .find(|r| r.name == q)
        .and_then(|r| r.generic)
}

/// `() -> what R binds`: the functions that the core declares in R8's own
/// namespace, as R makes them.
///
/// @return List by the functions' names: `qname`, the qualified name;
///   `params`, the parameters (`own_params()`); `digest`, the declaration's
///   own digest; `rust`, whether the body is in Rust; `returns`, whether the
///   function has a return type; and `dry_run` and `explain`, whether the body
///   has the companion.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_own_functions() -> Result<Robj> {
    let snapshot = crate::declare::snapshot()?;
    let rows = own_rows();
    let mut names = Vec::new();
    let mut out = Vec::new();
    for (name, f) in own_functions(&snapshot) {
        let q = name.to_string();
        let row = rows.iter().find(|r| r.name == q);
        let has = |companion: fn(&Own) -> Option<MethodFn>| row.and_then(companion).is_some();
        let params = crate::params::own_params(&f.params, f.positional, &*snapshot)?;
        names.push(f.name.to_string());
        out.push(list!(
            qname = q,
            params = params,
            digest = rtemis_r8::identity::function_own_digest(f).hex(),
            rust = !rtemis_r8::registry::is_host_body(&name),
            returns = f.return_type.is_some() && !rtemis_r8::registry::reads_a_value(&name),
            dry_run = has(|r| r.dry_run),
            explain = has(|r| r.explain)
        ));
    }
    let mut out = List::from_values(out);
    out.set_names(names)?;
    Ok(out.into())
}

/// The functions that the core declares in R8's own namespace, with their
/// qualified names.
fn own_functions(
    snapshot: &rtemis_r8::compiled::Snapshot,
) -> impl Iterator<Item = (QualifiedName, &rtemis_r8::ir::FunctionDef)> {
    let own = snapshot.documents().iter();
    let own = own.filter(|d| d.namespace.as_str() == "R8");
    own.flat_map(|d| {
        d.functions.iter().map(|f| {
            let (namespace, name) = (d.namespace.clone(), f.name.clone());
            (QualifiedName { namespace, name }, f)
        })
    })
}

/// Registers the bodies in Rust of R8's own functions under the package `R8`.
/// One error reports each such function that the core declares without a row,
/// each row without a declared function, and each row whose parameters differ from the
/// declaration's in name or order.
///
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_register_own() -> Result<()> {
    let snapshot = crate::declare::snapshot()?;
    let declared: Vec<_> = own_functions(&snapshot)
        .filter(|(q, _)| !rtemis_r8::registry::is_host_body(q))
        .map(|(q, f)| (q.to_string(), f))
        .collect();
    let rows = own_rows();
    let mut problems = Vec::new();
    for (q, _) in &declared {
        if !rows.iter().any(|r| r.name == q) {
            problems.push(format!("`{q}()` has no row of R8's bodies"));
        }
    }
    let mut native = Vec::new();
    for row in &rows {
        let Some((_, f)) = declared.iter().find(|(q, _)| q == row.name) else {
            problems.push(format!("`{}()` is not declared", row.name));
            continue;
        };
        let params: Vec<&str> = f.params.iter().map(|p| p.name()).collect();
        if params != row.params {
            problems.push(format!(
                "the row of `{}()` takes ({}), and its declaration ({})",
                row.name,
                row.params.join(", "),
                params.join(", ")
            ));
            continue;
        }
        let install = |s: &str| {
            let c = std::ffi::CString::new(s).unwrap_or_default();
            unsafe { Rf_install(c.as_ptr()) }
        };
        native.push((
            install(row.name) as usize,
            Native {
                call: row.body,
                params: row.params.iter().map(|p| install(p)).collect(),
                package: "R8".to_string(),
                dry_run: row.dry_run,
                explain: row.explain,
            },
        ));
    }
    if !problems.is_empty() {
        return Err(fail(format!(
            "R8's functions with bodies in Rust do not match their declarations: {}",
            problems.join("; ")
        )));
    }
    clear_native("R8");
    NATIVE.with(|n| n.borrow_mut().extend(native));
    Ok(())
}

thread_local! {
    /// The refusal of the last call of a body of R8 that returned `R8_ERROR`:
    /// an object of class `r8_refused` or `r8_problems`, which the routine
    /// `native` raises from the function's frame.
    static REFUSED: std::cell::RefCell<Option<Robj>> = const { std::cell::RefCell::new(None) };
}

/// Writes the text `s` into the field `to` of an error report, truncated to
/// whole UTF-8 characters, and NUL-terminated.
fn fill_text(to: &mut [std::os::raw::c_char], s: &str) {
    let mut n = s.len().min(to.len() - 1);
    while !s.is_char_boundary(n) {
        n -= 1;
    }
    for (d, b) in to.iter_mut().zip(&s.as_bytes()[..n]) {
        *d = *b as std::os::raw::c_char;
    }
    to[n] = 0;
}

/// Returns `R8_ERROR` from a body of R8 whose work refused, with `refusal`
/// in the slot that the routine `native` takes (`r8_take_own_refusal()`), and the
/// error report's code. The refusal is an object of class `r8_refused`, or the
/// problems of an argument (`crate::signature::argument_refusal()`).
pub(crate) fn refuse(refusal: Robj, err: *mut rtemis_r8::abi::Error) -> rtemis_r8::abi::Status {
    REFUSED.with(|r| *r.borrow_mut() = Some(refusal));
    fill_text(unsafe { &mut (*err).code }, "refused");
    rtemis_r8::abi::ERROR
}

/// `(own, f) -> Status`: the status of the body of R8's own typed function
/// `own`, whose work `f` gives the result, a refusal, or R8's own error: the
/// result in `*result`, which the routine protects as the body returns; the
/// refusal in the slot (`refuse()`); the text of an error in the error report,
/// which R raises as the compiled body's error; and for a panic, a defect of
/// R8, the record of `internal` (`Check::Body`) for the generic of `own` or
/// its name, which the report keeps for its carrier (`r8_compiled_record()`).
pub(crate) fn own_status(
    own: &Own,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
    f: impl FnOnce() -> Result<std::result::Result<Robj, Robj>>,
) -> rtemis_r8::abi::Status {
    match std::panic::catch_unwind(std::panic::AssertUnwindSafe(f)) {
        Ok(Ok(Ok(v))) => {
            unsafe { *result = v.get() as rtemis_r8::abi::Sexp };
            rtemis_r8::abi::OK
        }
        Ok(Ok(Err(refusal))) => refuse(refusal, err),
        Ok(Err(e)) => {
            unsafe {
                fill_text(&mut (*err).code, "r8_error");
                fill_text(&mut (*err).message, &e.to_string());
            }
            rtemis_r8::abi::ERROR
        }
        Err(p) => {
            let check = rtemis_r8::diagnostic::tables::Check::Body {
                function: own.generic.unwrap_or(own.name).to_string(),
                message: p
                    .downcast_ref::<String>()
                    .cloned()
                    .or_else(|| p.downcast_ref::<&str>().map(|s| s.to_string()))
                    .unwrap_or_else(|| "a panic without a message".to_string()),
            };
            let s = rtemis_r8::problem::RSyntax;
            let d = rtemis_r8::diagnostic::tables::Internal::record_of(&check, &s);
            unsafe { (*err).fill_record(d, &s) };
            rtemis_r8::abi::ERROR
        }
    }
}

/// `report -> record`: the record of the error that a package's compiled
/// code, or R8's own body, returned in `err` with `R8_ERROR`
/// (`rtemis_r8::abi::Error::refusal()`): the record of R8's service or body
/// that the report repeats, otherwise `compiled_error` of the report's code
/// and message (`compiled_panic` of the code `panic`). The C carriers raise
/// it (`r8_compiled_abort()`). The caller protects the object at once.
#[unsafe(no_mangle)]
pub extern "C" fn r8_compiled_record(err: *const rtemis_r8::abi::Error) -> extendr_ffi::SEXP {
    let d = unsafe { (*err).refusal(&rtemis_r8::problem::RSyntax) };
    let record: Robj = crate::diagnostic::record_r(&d).into();
    unsafe { record.get() }
}

/// The refusal that a body of R8 left (`refuse()`), taken from the slot, or
/// `R_NilValue`. Allocates no R memory; the caller protects the object at
/// once.
#[unsafe(no_mangle)]
pub extern "C" fn r8_take_own_refusal() -> extendr_ffi::SEXP {
    REFUSED.with(|r| match r.borrow_mut().take() {
        Some(x) => unsafe { x.get() },
        None => unsafe { extendr_ffi::R_NilValue },
    })
}

/// The body of a companion of the function whose key is the symbol `key`,
/// which the routine `companion` calls: for `which` 0, the dry-run body; for
/// 1, the body of the plan. `None` for a function without such a body, which
/// R8's companions call only for its own functions (`Own`).
///
/// # Safety
///
/// `key` is a symbol.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_native_companion(
    key: extendr_ffi::SEXP,
    which: std::os::raw::c_int,
) -> Option<MethodFn> {
    NATIVE.with(|n| {
        let n = n.try_borrow().ok()?;
        let v = n.get(&(key as usize))?;
        match which {
            0 => v.dry_run,
            1 => v.explain,
            _ => None,
        }
    })
}

/// Removes the function bodies that `package` registered, whose library
/// unloads, or which registers again: its load then holds them until it ends
/// (`crate::load`).
///
/// @param package Character: The package.
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_clear_functions(package: crate::utf8::Utf8) {
    clear_native(&package);
}

/// The compiled body of the function whose key is the symbol `key`, its
/// qualified name, and the symbols of its parameters: the number of
/// parameters, with `*params` pointing at them, or -1 when no package
/// registered a body of the function. Allocates no R memory and raises no R
/// error.
///
/// # Safety
///
/// `key` is a symbol; `call` and `params` are writable.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_native_function(
    key: extendr_ffi::SEXP,
    call: *mut Option<MethodFn>,
    params: *mut *const extendr_ffi::SEXP,
) -> std::os::raw::c_int {
    NATIVE.with(|n| match n.try_borrow() {
        Ok(n) => match n.get(&(key as usize)) {
            Some(v) => {
                unsafe {
                    *call = Some(v.call);
                    *params = v.params.as_ptr();
                }
                v.params.len() as std::os::raw::c_int
            }
            None => -1,
        },
        Err(_) => -1,
    })
}

/// The compiled body of the function whose key is the symbol `key`, its
/// qualified name, and the number of the declaration's parameters, which the
/// body takes in order; `None` when no package registered a body of the
/// function.
pub(crate) fn native_body(key: extendr_ffi::SEXP) -> Option<(MethodFn, usize)> {
    NATIVE.with(|n| {
        n.try_borrow()
            .ok()?
            .get(&(key as usize))
            .map(|v| (v.call, v.params.len()))
    })
}

/// The text of the `#[r8::function]` signature of the registered function
/// `qname` (`rtemis_r8::rust_signature`).
///
/// @param qname Character: The qualified name.
/// @return Character: The Rust text.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rust_signature_text(qname: crate::utf8::Utf8) -> Result<String> {
    let qname: &str = &qname;
    let reg = crate::declare::snapshot()?;
    let lookup: &dyn rtemis_r8::rules::TypeLookup = &*reg;
    let f = QualifiedName::parse(qname)
        .ok()
        .and_then(|q| lookup.function_of(&q))
        .ok_or_else(|| fail(format!("`{qname}()` is not registered")))?;
    Ok(rtemis_r8::rust_signature::function_signature(f))
}

extendr_module! {
    mod exports;
    fn r8_clear_functions;
    fn r8_own_functions;
    fn r8_register_own;
    fn r8_functions_refused;
    fn r8_register_functions;
    fn r8_rust_signature_text;
    fn r8_clear_external_ptrs;
    fn r8_exports_unspellable;
    fn r8_exports_references;
    fn r8_exports_compare;
    fn r8_exports_refused;
    fn r8_exports_traits;
    fn r8_impl_signatures_refused;
    fn r8_register_exports;
    fn r8_impl_fn;
    fn r8_compiled_types;
}
