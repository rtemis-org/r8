//! What each package's compiled code was compiled against: the declarations of
//! the types whose values it reads by their fields, by the module that names
//! the code (`R8Codec.module`).
//!
//! The record of a package's exports holds its own types and those of other
//! namespaces that its declarations and its signatures reach; `R8Api.pin` adds
//! a type that a method's body alone names. [`check`] admits a read by fields
//! when the registered declaration refines the compiled one
//! (`rtemis_r8::refine`), which is computed once per type and change of the
//! registry.
//! spec: R8/class-system#reads-across-packages

use std::collections::HashMap;
use std::ffi::c_void;
use std::sync::atomic::Ordering;
use std::sync::{Arc, Mutex, MutexGuard, OnceLock};

use rtemis_r8::diagnostic::messages::services::{ModuleUnregistered, RecordEntryNotType};
use rtemis_r8::diagnostic::records::RecordHolder;
use rtemis_r8::ir::TypeDef;
use rtemis_r8::name::{Name, NameError, QualifiedName};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::record;
use rtemis_r8::refine::{Difference, differences};
use rtemis_r8::rules::{DocumentSet, TypeLookup};

use crate::construct::GENERATION;
use crate::declare::registry;
use crate::rust_stored::Failed;

/// The compiled code of a package.
pub(crate) struct Module {
    package: String,
    compiled: DocumentSet,
    /// Of each type that was compared, the generation of the registry, and the
    /// report of its differences, if it has any.
    verdicts: HashMap<String, (u64, Option<Arc<str>>)>,
}

/// The modules by address.
fn modules() -> MutexGuard<'static, HashMap<usize, Module>> {
    static MODULES: OnceLock<Mutex<HashMap<usize, Module>>> = OnceLock::new();
    MODULES
        .get_or_init(|| Mutex::new(HashMap::new()))
        .lock()
        .unwrap_or_else(|e| e.into_inner())
}

/// Removes the module of `package` with its address, `None` for a package
/// without one.
pub(crate) fn take(package: &str) -> Option<(usize, Module)> {
    let mut held = modules();
    let at = held
        .iter()
        .find(|(_, m)| m.package == package)
        .map(|(&at, _)| at)?;
    held.remove_entry(&at)
}

/// Puts back the module that [`take`] gave.
pub(crate) fn put_back((at, module): (usize, Module)) {
    modules().insert(at, module);
}

/// Keeps the types of the exports of `package`, whose compiled code is
/// `module`, in place of those of its earlier code, which the package's load
/// holds until it ends (`crate::load`).
pub(crate) fn put(package: &str, module: *const c_void, types: Vec<(Name, TypeDef)>) {
    let mut compiled = DocumentSet::default();
    for (ns, t) in types {
        compiled.put_type(&ns, t);
    }
    let earlier = take(package);
    crate::load::keep(package, |l| &mut l.module, earlier);
    modules().insert(
        module as usize,
        Module {
            package: package.to_string(),
            compiled,
            verdicts: HashMap::new(),
        },
    );
}

/// `R8Api.pin`: adds the types of a declaration record that `module` does not
/// hold. A record that does not read is the core's fault of
/// [`RecordHolder::fault`], of the code `record_format`, `record_writer_version`, or
/// `record_damaged`; a record that holds an entry of another kind than a type
/// is `record_entry_not_type`, and a module that R8 does not hold
/// `module_unregistered`.
/// spec: R8/class-system#declaration-record
pub(crate) fn add(module: *const c_void, bytes: &[u8]) -> Result<(), Failed> {
    let entries = record::decode(bytes).map_err(|e| RecordHolder::Pin.fault(&e, &RSyntax))?;
    // The whole record is read before any type is pinned, so that a refused
    // record pins none.
    let Some(types) = record::types(entries) else {
        return Err(Failed::of(&RecordEntryNotType {}));
    };
    let mut held = modules();
    let Some(m) = held.get_mut(&(module as usize)) else {
        return Err(Failed::of(&ModuleUnregistered {}));
    };
    let mut added = false;
    for (namespace, t) in types {
        let q = QualifiedName {
            namespace: namespace.clone(),
            name: t.name().clone(),
        };
        if m.compiled.find(&q).is_none() {
            m.compiled.put_type(&namespace, t);
            added = true;
        }
    }
    // A verdict compared the declarations that the module held then; a type
    // that reaches a newly pinned one is compared again.
    if added {
        m.verdicts.clear();
    }
    Ok(())
}

/// The package that declares into the namespace of `q`, as a message names it.
fn declaring_package(q: &QualifiedName) -> Option<String> {
    registry().owner(q.namespace.as_str())
}

/// The report of `found`, the differences of the type `q` for the package
/// `package`.
fn report(package: &str, q: &QualifiedName, found: &[Difference]) -> String {
    const SHOWN: usize = 4;
    let mut lines: Vec<String> = found
        .iter()
        .take(SHOWN)
        .map(|d| d.message(&rtemis_r8::problem::RSyntax))
        .collect();
    let more = found.len().saturating_sub(SHOWN);
    if more > 0 {
        lines.push(format!("and {more} more"));
    }
    let owner = match declaring_package(q) {
        Some(p) if p != package => format!("package '{p}'"),
        _ => format!("the package that declares `{q}`"),
    };
    format!(
        "package '{package}' was compiled against another declaration of `{q}` than the registered one: {}. Install versions of '{package}' and of {owner} that were built for each other",
        lines.join("; ")
    )
}

/// Whether `module` may read the fields of a value of the type `type_name`:
/// `declaration_not_pinned` when R8 does not hold the declaration that it was
/// compiled against, and `declaration_changed` when the registered one does
/// not refine it.
pub(crate) fn check(module: *const c_void, type_name: &str) -> Result<(), (&'static str, String)> {
    let mut held = modules();
    let not_pinned = || {
        (
            rtemis_r8::abi::CODE_DECLARATION_NOT_PINNED,
            format!("R8 does not hold the compiled declaration of `{type_name}`"),
        )
    };
    let Some(m) = held.get_mut(&(module as usize)) else {
        return Err(not_pinned());
    };
    let now = GENERATION.load(Ordering::Relaxed);
    let verdict = match m.verdicts.get(type_name) {
        Some((g, v)) if *g == now => v.clone(),
        _ => {
            let q = QualifiedName::parse(type_name).map_err(NameError::type_fault)?;
            if m.compiled.find(&q).is_none() {
                return Err(not_pinned());
            }
            let found = differences(&q, &m.compiled, &*registry().snapshot());
            let v: Option<Arc<str>> =
                (!found.is_empty()).then(|| report(&m.package, &q, &found).into());
            m.verdicts.insert(type_name.to_string(), (now, v.clone()));
            v
        }
    };
    match verdict {
        None => Ok(()),
        Some(v) => Err(("declaration_changed", v.to_string())),
    }
}

/// Whether the registered declaration of the type `name` is the one that
/// `module` was compiled against; `false` for a type that `module` does not
/// hold, since a codec's module holds the declaration of its type.
pub(crate) fn is_current(module: *const c_void, name: &str) -> bool {
    let Ok(q) = QualifiedName::parse(name) else {
        return false;
    };
    let held = modules();
    let Some(compiled) = held
        .get(&(module as usize))
        .and_then(|m| m.compiled.find(&q))
    else {
        return false;
    };
    registry()
        .snapshot()
        .find(&q)
        .is_some_and(|r| rtemis_r8::identity::same_declaration(compiled, r))
}

/// The types of other namespaces than `ns` that `module` was compiled against,
/// that are registered, and whose registered declarations do not refine the
/// compiled ones, with the differences of each.
pub(crate) fn changed_types(module: *const c_void, ns: &Name) -> Vec<(String, Vec<Difference>)> {
    let held = modules();
    let Some(m) = held.get(&(module as usize)) else {
        return Vec::new();
    };
    let docs = registry().snapshot();
    let mut out = Vec::new();
    for d in m.compiled.documents().iter().filter(|d| d.namespace != *ns) {
        for t in &d.types {
            let q = QualifiedName {
                namespace: d.namespace.clone(),
                name: t.name().clone(),
            };
            if docs.find(&q).is_none() {
                continue;
            }
            // A type that the type holds is reported for itself.
            let mut found = differences(&q, &m.compiled, &*docs);
            let name = q.to_string();
            found.retain(|f| f.type_name == name);
            if !found.is_empty() {
                out.push((name, found));
            }
        }
    }
    out
}
