//! The registry of declarations, and the conversion of declarations built in
//! R to the IR of `rtemis-r8`.
//!
//! The registry lives in this shared object only: one `DocumentSet`, one IR
//! document per namespace. Declaring a type checks it against the registry
//! and, when it passes, adds it or replaces the type of the same name, so
//! re-evaluating a declaration, as `devtools::load_all()` does, replaces it.

use std::sync::{Arc, OnceLock};

use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::conform::ConformStep;
use rtemis_r8::diagnostic::messages::r_package::PackageDeclarationsDisagree;
use rtemis_r8::diagnostic::records::RecordHolder;
use rtemis_r8::ir::{IR_VERSION, IrDocument, TypeDef};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::registry::{Registry, SaveToken};
use rtemis_r8::rules::DocumentSet;

/// The session's registry (`rtemis_r8::registry`). Readers take a
/// [`snapshot`]; no lock is held outside the registry's own calls.
pub(crate) fn registry() -> &'static Registry {
    static REGISTRY: OnceLock<Registry> = OnceLock::new();
    REGISTRY.get_or_init(Registry::new)
}

/// The registry's documents as they stand.
pub(crate) fn snapshot() -> Result<Arc<Snapshot>> {
    Ok(registry().snapshot())
}

fn fail(message: impl Into<String>) -> Error {
    Error::Other(message.into())
}

/// Checks a type declaration in its namespace and registers it.
///
/// @param ir List: The type's declaration, as the declaration functions build
///   it, read by the IR types' derives (`irde`).
/// @param namespace Character: The namespace.
/// @param qname Character: The type's qualified name.
/// @return `NULL` for a declaration that passed and is registered; the
///   `r8_refused` list of `declaration_failed` for its problems, or of the
///   registry's refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_declare_type(ir: Robj, namespace: crate::utf8::Utf8, qname: &str) -> Result<Robj> {
    with_declaration(&ir, qname, |def: TypeDef| {
        Ok(declare_type(def, &namespace, None)?.map_or_else(Robj::from, |(r, _)| r))
    })
}

/// Declares by `declare` the declaration `qname` that the R object `ir`
/// holds, read against the registry's snapshot. A declaration that does not
/// read, its structure (`declaration_not_read`) or its defaults, gives the
/// refusal `declaration_failed` of its problems; a rule that does not read
/// reads as `null`, so no problem shows an expression.
/// spec: R8/class-system#rules
fn with_declaration<T: rtemis_r8::ir::Mirrored>(
    ir: &Robj,
    qname: &str,
    declare: impl FnOnce(T) -> Result<Robj>,
) -> Result<Robj> {
    crate::irde::declaration_or_problems(unsafe { ir.get() }, &*registry().snapshot())
        .map_or_else(|p| Ok(declaration_refused(qname, &p)), declare)
}

/// The refusal `declaration_failed` of the declaration `qname` for
/// `problems`, none of which shows an expression, as `refused_or_null()`
/// gives it.
pub(crate) fn declaration_refused(qname: &str, problems: &[rtemis_r8::ir::DeclError]) -> Robj {
    refused_or_null(rtemis_r8::ir::declaration_refusal(
        qname, problems, None, &RSyntax,
    ))
}

/// The `r8_refused` list of the refusal `d`, such as `declaration_failed`
/// worded in R's syntax, which R's `unwrap()` raises; `NULL` for none.
/// spec: R8/class-system#rules
pub(crate) fn refused_or_null(d: Option<rtemis_r8::diagnostic::Diagnostic>) -> Robj {
    d.map_or_else(|| Robj::from(()), |d| crate::table::refusal(&d))
}

/// A declaration's outcome, or the `r8_refused` list of the registry's
/// refusal, which the R caller raises through `unwrap()`; the binding's error
/// outside.
pub(crate) type Registered<T> = Result<std::result::Result<T, List>>;

/// The `r8_refused` list of the registry's error `e` (`RegistryError::record()`);
/// `table::refusal()` builds a list, so the conversion holds.
pub(crate) fn refused<T: From<List>>(e: rtemis_r8::registry::RegistryError) -> T {
    T::from(List::try_from(crate::table::refusal(&e.record(&RSyntax))).unwrap())
}

/// The value of `$r`, a `Result`; for its error `e`, the function returns
/// `Ok($wrap(e))`, such as the registry's refusal to its R caller.
#[rustfmt::skip]
macro_rules! ok_or_return {
    ($r:expr, $wrap:expr) => { match $r { Ok(out) => out, Err(e) => return Ok($wrap(e)) } };
}
pub(crate) use ok_or_return;

/// Checks the type declaration `def` in its namespace and registers it, as
/// `r8_declare_type()` does; the refusal of its problems
/// ([`refused_or_null`]), and the qualified names of the structs the
/// declaration leaves stale. The declaration claims the namespace for
/// `package`, `""` for code outside a package; `None` claims none.
/// spec: R8/class-system#registry
pub(crate) fn declare_type(
    def: TypeDef,
    namespace: &str,
    package: Option<&str>,
) -> Registered<(Robj, Vec<String>)> {
    let ns = Name::new(namespace).map_err(|e| fail(e.to_string()))?;
    let declared = match package {
        Some(p) => registry().declare_type_for(&ns, p, def),
        None => registry().declare_type(&ns, def),
    };
    let out = ok_or_return!(declared, |e| Err(refused(e)));
    if out.changed {
        crate::construct::record_registry_change();
    }
    let stale = out.stale.iter().map(|q| q.to_string()).collect();
    Ok(Ok((refused_or_null(out.refusal(&RSyntax)), stale)))
}

/// The JSON Schema (draft 2020-12) of the values of the registered type
/// `name` (`value_schema::json_schema_with()`).
///
/// @param name Character: The qualified type name.
/// @param closed Logical: Write each `type_dyn()` field as the closed list of the
///   registered implementors, and each `type_subtype()` field as the struct and
///   its registered descendants.
/// @return Character: The schema as indented JSON text.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_type_schema(name: crate::utf8::Utf8, closed: bool) -> Result<String> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let docs = registry().snapshot();
    if rtemis_r8::rules::TypeLookup::find(&*docs, &q).is_none() {
        return Err(fail(format!("`{name}` is not registered")));
    }
    let schema = rtemis_r8::value_schema::json_schema_with(&q, &*docs, closed);
    serde_json::to_string_pretty(&schema).map_err(|e| fail(e.to_string()))
}

/// The qualified names of the stale structs: those whose inherited fields or
/// rules disagree with their parent's, or whose parent is stale.
///
/// @param namespaces Character: When not empty, only the stale structs
///   outside these namespaces that descend from a type in them.
/// @return Character: The names, sorted.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_stale_types(namespaces: crate::utf8::Utf8s) -> Vec<String> {
    let namespaces: Vec<String> = namespaces.to_vec();
    use rtemis_r8::rules::TypeLookup;
    let docs = registry().snapshot();
    let within = |q: &QualifiedName| namespaces.iter().any(|n| n == q.namespace.as_str());
    docs.stale_types()
        .into_iter()
        .filter(|q| namespaces.is_empty() || (!within(q) && docs.ancestors(q).iter().any(within)))
        .map(|q| q.to_string())
        .collect()
}

/// The IR document of one registered type: its namespace and its
/// declaration.
///
/// @param name Character: The qualified name, `namespace::Type`.
/// @return Character: The IR document as JSON text; or for a type that the
///   registry does not hold, the refusal `unknown_type` of class `r8_refused`
///   (`unknown_type()`), which `r8to_json()` raises.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_type_document(name: crate::utf8::Utf8) -> Result<Robj> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let reg = registry().snapshot();
    let Some(def) = rtemis_r8::rules::TypeLookup::find(&*reg, &q).cloned() else {
        return Ok(unknown_type(name));
    };
    let doc = IrDocument {
        ir_version: IR_VERSION,
        namespace: q.namespace,
        types: vec![def],
        traits: Vec::new(),
        impls: Vec::new(),
        functions: Vec::new(),
    };
    Ok(doc.to_json(&*reg).map_err(|e| fail(e.to_string()))?.into())
}

/// Checks a trait declaration in its namespace and registers it.
///
/// @param ir List: The trait's declaration, as `new_trait()` builds it.
/// @param namespace Character: The namespace.
/// @param qname Character: The trait's qualified name.
/// @return `NULL` for a trait that passed and is registered; the
///   `r8_refused` list of `declaration_failed` for its problems, or of the
///   registry's refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_declare_trait(ir: Robj, namespace: crate::utf8::Utf8, qname: &str) -> Result<Robj> {
    with_declaration(&ir, qname, |def: rtemis_r8::ir::TraitDef| {
        declare_trait(def, &namespace)
    })
}

/// Checks the trait declaration `def` in its namespace and registers it, as
/// `r8_declare_trait()` does.
pub(crate) fn declare_trait(def: rtemis_r8::ir::TraitDef, namespace: &str) -> Result<Robj> {
    let ns = namespace_name(namespace)?;
    let out = ok_or_return!(registry().declare_trait(&ns, def), refused);
    Ok(registered(&out))
}

/// `(namespace, package, declaration) -> NULL or r8_refused list`: as
/// [`declare_trait`], with the claim of the namespace for `package`
/// (`Registry::declare_trait_for()`).
/// spec: R8/class-system#registry
pub(crate) fn declare_trait_for(
    namespace: &Name,
    package: &str,
    def: rtemis_r8::ir::TraitDef,
) -> Result<Robj> {
    let declared = registry().declare_trait_for(namespace, package, def);
    let out = ok_or_return!(declared, refused);
    Ok(registered(&out))
}

/// Checks a function declaration in its namespace and registers it.
///
/// @param ir List: The function's declaration, as `new_function()` builds it.
/// @param namespace Character: The namespace of the declaring code.
/// @param qname Character: The function's qualified name.
/// @return `NULL` for a function that passed and is registered; the
///   `r8_refused` list of `declaration_failed` for its problems, each in a
///   rule showing its expression, or of the registry's refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_declare_function(ir: Robj, namespace: crate::utf8::Utf8, qname: &str) -> Result<Robj> {
    with_declaration(&ir, qname, |def: rtemis_r8::ir::FunctionDef| {
        let ns = namespace_name(&namespace)?;
        let out = ok_or_return!(registry().declare_function(&ns, def), refused);
        Ok(registered(&out))
    })
}

/// `(namespace, package, declaration) -> refusal or NULL`: registers the
/// function declared for `package`, `""` outside a package, with the claim of
/// its namespace ([`rtemis_r8::registry::Registry::declare_function_for`]).
/// spec: R8/class-system#registry
pub(crate) fn declare_function_for(
    namespace: &Name,
    package: &str,
    def: rtemis_r8::ir::FunctionDef,
) -> Result<Robj> {
    let declared = registry().declare_function_for(namespace, package, def);
    let out = ok_or_return!(declared, refused);
    Ok(registered(&out))
}

/// The name of a namespace, which R has checked.
fn namespace_name(namespace: &str) -> Result<Name> {
    Name::new(namespace).map_err(|e| fail(e.to_string()))
}

/// The refusal of a declaration given to the registry, or `NULL` for one that
/// passed, whose change of the registry is recorded.
fn registered(out: &rtemis_r8::registry::Outcome) -> Robj {
    if out.changed {
        crate::construct::record_registry_change();
    }
    refused_or_null(out.refusal(&RSyntax))
}

/// The IR document of a registered function, as JSON text: its namespace and
/// its declaration.
///
/// @param name Character: The qualified name, `namespace::f`.
/// @return Character: The IR document.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_function_document(name: crate::utf8::Utf8) -> Result<String> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let reg = registry().snapshot();
    let def = rtemis_r8::rules::TypeLookup::function_of(&*reg, &q)
        .cloned()
        .ok_or_else(|| fail(format!("`{name}` is not a registered function")))?;
    let doc = IrDocument {
        ir_version: IR_VERSION,
        namespace: q.namespace,
        types: Vec::new(),
        traits: Vec::new(),
        impls: Vec::new(),
        functions: vec![def],
    };
    doc.to_json(&*reg).map_err(|e| fail(e.to_string()))
}

/// The IR of a field type, as JSON text.
///
/// @param type An `r8_field_type`.
/// @return Character: The IR of the field type.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_field_type_json(r#type: Robj) -> Result<String> {
    let ty: rtemis_r8::ir::FieldType = crate::irde::from_r(unsafe { r#type.get() })
        .map_err(|e| fail(format!("the field type does not read: {e}")))?;
    serde_json::to_string_pretty(&ty).map_err(|e| fail(e.to_string()))
}

/// The formals of the constructor of a struct or a newtype variant
/// (`variant_formals()` in `reader.rs`), from the declaration of the enum in
/// the registry.
///
/// @param name Character: The qualified name of a registered enum.
/// @param variant Character: The name of a struct or a newtype variant of it.
/// @return Named list: The formals, one for each field of the variant, or of
///   the struct of a newtype variant.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_variant_formals(name: crate::utf8::Utf8, variant: crate::utf8::Utf8) -> Result<Robj> {
    use rtemis_r8::ir::VariantKind;
    let (name, variant): (&str, &str) = (&name, &variant);
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let reg = registry().snapshot();
    let find = |q: &QualifiedName| rtemis_r8::rules::TypeLookup::find(&*reg, q);
    let fields = match find(&q) {
        Some(TypeDef::Enum(e)) => (e.variants.iter())
            .find(|v| v.name.as_str() == variant)
            .and_then(|v| match &v.kind {
                VariantKind::Struct { fields, .. } => Some(fields),
                VariantKind::Newtype { of } => match find(of) {
                    Some(TypeDef::Struct(s)) => Some(&s.fields),
                    _ => None,
                },
                VariantKind::Unit => None,
            }),
        _ => None,
    };
    let fields = fields.ok_or_else(|| fail(format!("`{q}` is not registered")))?;
    Ok(crate::reader::variant_formals(fields))
}

/// The declaration record of a registered function, with the types that it
/// names.
///
/// @param name Character: The qualified name, `namespace::f`.
/// @return Raw: The record.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_function_record(name: crate::utf8::Utf8) -> Result<Robj> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let bytes = registry()
        .function_record(&q)
        .ok_or_else(|| fail(format!("`{name}` is not a registered function")))?;
    Ok(Robj::from(bytes.as_slice()))
}

/// The declaration of a registered function as R lists (`irser`), or `NULL`.
///
/// @param name Character: The qualified name, `namespace::f`.
/// @return List: The declaration.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_function_ir(name: crate::utf8::Utf8) -> Result<Robj> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let reg = registry().snapshot();
    match rtemis_r8::rules::TypeLookup::function_of(&*reg, &q) {
        Some(f) => crate::irser::declaration_to_r(f, &*reg).map_err(|e| fail(e.to_string())),
        None => Ok(().into()),
    }
}

/// The rules `rules` as `r8rules()` gives them: a list of `rule()` values
/// named by their IDs, `""` for a rule without one; unnamed where no rule has an
/// ID.
pub(crate) fn rules_r(rules: &[rtemis_r8::ir::RuleDef]) -> Result<Robj> {
    let values = rules
        .iter()
        .map(|r| {
            let mut out = crate::irser::to_r(r).map_err(|e| fail(e.to_string()))?;
            out.set_class(["r8_rule"])?;
            Ok(out)
        })
        .collect::<Result<Vec<Robj>>>()?;
    let mut out: Robj = List::from_values(values).into();
    if rules.iter().any(|r| r.id.is_some()) {
        let names: Vec<&str> = rules
            .iter()
            .map(|r| r.id.as_ref().map_or("", |n| n.as_str()))
            .collect();
        out.set_names(names)?;
    }
    Ok(out)
}

/// `r8rules()` of a declaration: its rules, in the order of the core's
/// `rules::rules_of()`, as `rules_r()` converts them.
/// spec: R8/class-system#the-rules-of-a-declaration
///
/// @param kind Character \{"type", "function", "method"\}: The kind of the
///   declaration.
/// @param name Character: The qualified name of the type, of the function, or
///   of the trait of the method.
/// @param member Character or `NULL`: The variant of an enum, or the method.
/// @return List; `NULL` where the registry does not hold the declaration.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rules_of(
    kind: crate::utf8::Utf8,
    name: crate::utf8::Utf8,
    member: Nullable<crate::utf8::Utf8>,
) -> Result<Robj> {
    use rtemis_r8::rules::{Declared, rules_of};
    let q = QualifiedName::parse(&name).map_err(|e| fail(e.to_string()))?;
    let member = match &member {
        Nullable::NotNull(m) => Some(&**m),
        Nullable::Null => None,
    };
    let of = match &*kind {
        "type" => Declared::Type {
            name: &q,
            variant: member,
        },
        "function" => Declared::Function(&q),
        "method" => Declared::Method {
            of: &q,
            method: member.unwrap_or_default(),
        },
        other => return Err(fail(format!("`{other}` is not a kind of declaration"))),
    };
    match rules_of(of, &*registry().snapshot()) {
        Some(rules) => rules_r(&rules),
        None => Ok(().into()),
    }
}

/// `r8rules()` of a table type without a name, `type_table()`.
///
/// @param type An `r8_field_type`.
/// @return List; `NULL` for a field type other than `type_table()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_field_type_rules(r#type: Robj) -> Result<Robj> {
    // `type_matrix()` without arguments is no field type of the core's.
    match crate::irde::from_r(unsafe { r#type.get() }) {
        Ok(rtemis_r8::ir::FieldType::Table { rules, .. }) => rules_r(&rules),
        _ => Ok(().into()),
    }
}

/// Registers an impl in its namespace; an impl of the same trait for the same
/// type replaces it.
///
/// @param ir List: The impl's declaration, as `impl()` builds it.
/// @param namespace Character: The namespace of the declaring code.
/// @return NULL; or the `r8_refused` list of the registry's refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_declare_impl(ir: Robj, namespace: crate::utf8::Utf8) -> Result<Robj> {
    let namespace: &str = &namespace;
    let def: rtemis_r8::ir::ImplDef =
        crate::irde::declaration_from_r(unsafe { ir.get() }, &*registry().snapshot())
            .map_err(|e| fail(format!("the impl does not read: {e}")))?;
    Ok(declare_impl(def, namespace)?.map_or_else(Robj::from, |()| ().into()))
}

/// Registers the impl `def` in its namespace, as `r8_declare_impl()` does;
/// an impl whose trait's tag values it makes ambiguous is an error.
pub(crate) fn declare_impl(def: rtemis_r8::ir::ImplDef, namespace: &str) -> Registered<()> {
    let ns = Name::new(namespace).map_err(|e| fail(e.to_string()))?;
    let out = ok_or_return!(registry().declare_impl(&ns, def), |e| Err(refused(e)));
    if out.changed {
        crate::construct::record_registry_change();
    }
    if !out.problems.is_empty() {
        let lines: Vec<String> = out.problems.iter().map(|p| p.to_string()).collect();
        return Err(fail(lines.join("\n")));
    }
    Ok(Ok(()))
}

/// Claims a namespace for the package that declares into it.
///
/// The first package to declare into a namespace owns it; a declaration by
/// another package is refused. Code outside a package (`package = ""`) owns
/// no namespace, and a package may claim a namespace such code declared
/// into.
///
/// @param namespace Character: The namespace.
/// @param package Character: The declaring package, or `""` outside a package.
/// @return Character: `""` when the claim holds, otherwise the owning package.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_claim_namespace(namespace: crate::utf8::Utf8, package: crate::utf8::Utf8) -> Result<String> {
    let namespace: &str = &namespace;
    let package: &str = &package;
    Ok(registry().claim(namespace, package).unwrap_or_default())
}

/// The namespaces a package owns.
///
/// @param package Character: The package.
/// @return Character: The namespaces, sorted.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_package_namespaces(package: crate::utf8::Utf8) -> Result<Vec<String>> {
    let package: &str = &package;
    Ok(registry().namespaces_of(package))
}

/// The refusal `package_declarations_disagree` of the problems of whole
/// namespaces, each document checked once: what a declaration's own check
/// cannot see, such as a rule that reads a field of a type declared again
/// without that field.
///
/// The impls of these namespaces are also checked against the registry,
/// and two impls of one trait that make a call ambiguous are reported when
/// one belongs to these namespaces and the other to them or to `imports`.
///
/// @param package Character: The package that owns `namespaces`.
/// @param namespaces Character: The namespaces.
/// @param imports Character: The namespaces of the packages the package
///   imports.
/// @return `NULL` where the namespaces agree, otherwise a refusal of class
///   `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_check_namespaces(
    package: crate::utf8::Utf8,
    namespaces: Robj,
    #[extendr(default = "character()")] imports: Robj,
) -> Result<Robj> {
    let namespaces =
        crate::text::str_vec(&namespaces).ok_or_else(|| fail("`namespaces` is character"))?;
    let imports = crate::text::str_vec(&imports).unwrap_or_default();
    let problems = registry().check_namespaces_with(&namespaces, &imports);
    let d = PackageDeclarationsDisagree::record_of(&package, problems, &RSyntax);
    Ok(d.map_or_else(|| Robj::from(()), |d| crate::table::refusal(&d)))
}

/// The impls of a trait and the dispatched-position count of the trait, from
/// the registry's snapshot.
fn trait_impls(
    docs: &DocumentSet,
    tr: &QualifiedName,
) -> Result<(usize, Vec<(Name, rtemis_r8::ir::ImplDef)>)> {
    use rtemis_r8::rules::TypeLookup;
    let arity = docs
        .trait_of(tr)
        .map(|t| t.dispatch_arity())
        .ok_or_else(|| fail(format!("`{tr}` is not a registered trait")))?;
    let impls = rtemis_r8::ir::dispatch::impls_by_namespace(docs, tr)
        .into_iter()
        .map(|(n, i)| (n.clone(), i.clone()))
        .collect();
    Ok((arity, impls))
}

/// A position as R8's R code keys it: a qualified type name, `any`, or a
/// host class's name in double quotes, `"data.frame"`, which no type name
/// and no `any` can equal.
fn position_string(p: &rtemis_r8::ir::TypeRef) -> String {
    match p {
        rtemis_r8::ir::TypeRef::HostClass { class, .. } => format!("\"{class}\""),
        other => other.to_string(),
    }
}

/// The positions of an impl as text (`position_string()`).
fn tuple_strings(imp: &rtemis_r8::ir::ImplDef, arity: usize) -> Vec<String> {
    rtemis_r8::ir::dispatch::positions(imp, arity)
        .into_iter()
        .map(position_string)
        .collect()
}

/// The key of an impl that `text` states, as `rtemis_r8::ir::ImplKey::text()`
/// writes it.
pub(crate) fn impl_key(text: &str) -> Result<rtemis_r8::ir::ImplKey> {
    rtemis_r8::ir::ImplKey::parse(text).map_err(fail)
}

/// The text of the key of the impl of a trait for types.
///
/// @param trait_name Character: The trait's qualified name.
/// @param types List: The type of each position in the IR; for `R8::From`,
///   the target, then the source.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_impl_key(trait_name: crate::utf8::Utf8, types: Robj) -> Result<String> {
    let types: Vec<rtemis_r8::ir::TypeRef> =
        crate::irde::from_r(unsafe { types.get() }).map_err(|e| fail(e.to_string()))?;
    let mut types = types.into_iter();
    let key = rtemis_r8::ir::ImplKey {
        r#trait: QualifiedName::parse(&trait_name).map_err(|e| fail(e.to_string()))?,
        target: types.next().unwrap_or(rtemis_r8::ir::TypeRef::Any),
        type_args: types.collect(),
    };
    Ok(key.text())
}

/// The declared classes of the name of a class of a key, for the refusal of
/// a key that no impl has.
///
/// @param key Character: The text of the impl's key.
/// @param method Optional Character: The method that the impls of the classes
///   define.
/// @return Character: The calls of `host_class()` that name them.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_classes_named(key: crate::utf8::Utf8, method: Robj) -> Result<Vec<String>> {
    use rtemis_r8::problem::Syntax;
    let method = crate::utf8::one(&method);
    let found = snapshot()?.classes_named(&impl_key(&key)?, method.as_deref());
    Ok(found.iter().map(|c| RSyntax.call(c)).collect())
}

/// The impl of `R8::From` that converts an object to a type
/// (`Snapshot::convert_source()`).
///
/// @param target Character: The qualified name of the type to convert to.
/// @param types,chains What `dispatch_args()` gives for the object.
/// @return Character: the impl's key; `NULL` for none; the refusal, of class
///   `r8_refused`, of an object that the sources of two impls fit equally.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_from_key(target: crate::utf8::Utf8, types: Robj, chains: List) -> Result<Robj> {
    use rtemis_r8::ir::dispatch::Arg;
    let target = QualifiedName::parse(&target).map_err(|e| fail(e.to_string()))?;
    let args = dispatch_args(&types, &chains)?;
    let docs = snapshot()?;
    match docs.convert_source(&target, args.first().unwrap_or(&Arg::Other)) {
        Ok(k) => Ok(k.map_or_else(|| ().into(), |k| k.text().into())),
        Err(e) => {
            let from = rtemis_r8::diagnostic::dispatch::FROM;
            let from = QualifiedName::parse(from).map_err(|e| fail(e.to_string()))?;
            refused_call(&docs, &e, &from, "from", &args)
        }
    }
}

/// The positions of the impl that a key names.
///
/// @param key Character: The text of the impl's key.
/// @return Character: Each position's text: a qualified type name, a host
///   class's name in double quotes, a base kind, or `any`; for an impl of
///   `R8::From`, its type, then its source.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_key_positions(key: crate::utf8::Utf8) -> Result<Vec<String>> {
    Ok(impl_key(&key)?.types().map(position_string).collect())
}

/// The storage of an object of the host's type `type_of`, as `typeof()`
/// names it, as an implicit class names it: `function` for a closure or a
/// primitive, `name` for a symbol, and the type otherwise.
fn storage_of(type_of: &str) -> &str {
    match type_of {
        "closure" | "builtin" | "special" => "function",
        "symbol" => "name",
        "language" => "call",
        t => t,
    }
}

/// The argument of dispatch of an object without a class, from its facts
/// `list(typeof, dims)`.
fn base_arg(facts: &Robj) -> rtemis_r8::ir::dispatch::Arg {
    use rtemis_r8::ir::dispatch::Arg;
    let l = unsafe { facts.get() };
    let type_of = crate::rview::list_member(l, "typeof")
        .and_then(|t| crate::rview::string_elt(t, 0).map(|s| s.into_owned()));
    let dims = crate::rview::list_member(l, "dims")
        .map(|d| crate::rview::int_elt(d, 0).max(0) as usize)
        .unwrap_or(0);
    match type_of {
        Some(t) => Arg::Base {
            host: "r".to_string(),
            storage: storage_of(&t).to_string(),
            dims,
        },
        None => Arg::Other,
    }
}

/// The dispatched position that a field type names, for a base kind or a
/// class of R's that a field type states (`base_position()`): `type_vec()` of
/// a base element without constraints, a matrix or an array of one, a matrix
/// or an array of any element (`type_matrix()` and `type_array()` without an
/// element type), and `type_vec()` of `type_factor_open()`, `type_date()`,
/// `type_civil_datetime()`, or `type_posixct_open()`, the S3 classes
/// `factor`, `Date`, `r8_civil_datetime`, and `POSIXct`, which match by
/// class. A scalar type of these kinds names no position, since R holds one
/// value as a vector of one: the result names its `type_vec()` form, which R
/// states in the refusal `dispatched_position_scalar`. A factor of stated
/// levels and a date-time of a stated or unset zone constrain their class, as
/// `type_double(min = 0)` constrains a double, and name no position;
/// `type_factor_open()` is the one spelling of the class `factor`, whose
/// objects hold missing codes or none, so `type_factor_open(na = TRUE)`
/// names none.
/// spec: R8/class-system#host-classes
///
/// @param x An `r8_field_type`.
/// @return List: `key`, the position's key, and `ir`, its IR; for a scalar
///   type, `scalar`, the R call of its `type_vec()` form; `NULL` for another
///   field type; an `r8_refused` for an object that states none.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_position_of_field_type(x: Robj) -> Result<Robj> {
    use rtemis_r8::ir::dispatch::NoPosition;
    use rtemis_r8::ir::{BaseShape, TypeRef};
    let xs = unsafe { x.get() };
    let kind = crate::rview::list_member(xs, "kind")
        .and_then(|k| crate::rview::first_string(k).map(|s| s.into_owned()))
        .unwrap_or_default();
    let has = |m: &str| crate::rview::list_member(xs, m).is_some_and(|v| !crate::rview::is_null(v));
    let any_element = match kind.as_str() {
        "matrix" if !has("element") && !has("nrow") && !has("ncol") => Some(BaseShape::Matrix),
        "array" if !has("element") && !has("dim") => Some(BaseShape::Array),
        _ => None,
    };
    let position = match any_element {
        Some(shape) => Ok(TypeRef::Base {
            shape,
            element: None,
        }),
        None => {
            let ft = match crate::fieldtype::field_type(xs) {
                Ok(ft) => ft,
                Err(e) => return Ok(crate::fieldtype::build_refusal(&e)),
            };
            rtemis_r8::ir::dispatch::base_position(&ft)
        }
    };
    let p = match position {
        Ok(p) => p,
        Err(NoPosition::Scalar(vec)) => {
            use rtemis_r8::problem::Syntax;
            let call = rtemis_r8::diagnostic::call::field_type(&vec)
                .map(|c| RSyntax.call(&c))
                .unwrap_or_default();
            return Ok(list!(scalar = call).into());
        }
        Err(NoPosition::Other) => return Ok(Robj::from(())),
    };
    let key = match &p {
        TypeRef::HostClass { class, .. } => format!("\"{class}\""),
        other => other.to_string(),
    };
    let ir = crate::irser::to_r(&p).map_err(|e| fail(e.to_string()))?;
    Ok(list!(key = key, ir = ir).into())
}

/// The classes of R, without a package, whose objects a field type states
/// (`rtemis_r8::ir::dispatch::FIELD_TYPE_CLASSES`), which a dispatched
/// position names by the field type.
/// spec: R8/class-system#host-classes
///
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_field_type_classes() -> Vec<&'static str> {
    rtemis_r8::ir::dispatch::FIELD_TYPE_CLASSES
        .iter()
        .filter(|c| c.host == "r")
        .map(|c| c.class)
        .collect()
}

/// The keys of the positions that an object without a class matches, most
/// specific first (`rtemis_r8::ir::dispatch::base_keys()`).
///
/// @param type_of Character: The object's `typeof()`.
/// @param dims Integer: The number of elements of its `dim`.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_base_keys(type_of: &str, dims: i32) -> Vec<String> {
    rtemis_r8::ir::dispatch::base_keys(storage_of(type_of), dims.max(0) as usize)
}

/// The classes of the names `names` of an object, with the packages that the
/// attribute `package` of `chain` gives, as R8's `dispatch_facts()` sets it for
/// an S4 object.
fn object_classes(
    names: Vec<Option<String>>,
    chain: &Robj,
) -> Vec<rtemis_r8::ir::dispatch::ObjectClass> {
    let packages = chain
        .get_attrib("package")
        .and_then(|p| crate::utf8::all(&p))
        .unwrap_or_default();
    let mut packages = packages.into_iter();
    names
        .into_iter()
        .map(|name| (name, packages.next().flatten()))
        .filter_map(|(name, package)| {
            Some(rtemis_r8::ir::dispatch::ObjectClass {
                name: name?,
                package: package.unwrap_or_default(),
            })
        })
        .collect()
}

/// The arguments of dispatch from the R8 type of each argument, `NA` for an
/// object of no R8 type, and the chain or the facts of each such object.
fn dispatch_args(types: &Robj, chains: &List) -> Result<Vec<rtemis_r8::ir::dispatch::Arg>> {
    use rtemis_r8::ir::dispatch::Arg;
    let strings = crate::utf8::all(types).ok_or_else(|| fail("`types` is character"))?;
    Ok(strings
        .into_iter()
        .zip(chains.values())
        .map(|(s, chain)| match s {
            None if chain.is_list() => base_arg(&chain),
            None => crate::utf8::all(&chain).map_or(Arg::Other, |c| Arg::Classes {
                host: "r".to_string(),
                classes: object_classes(c, &chain),
            }),
            Some(s) => QualifiedName::parse(&s).map_or(Arg::Other, Arg::Type),
        })
        .collect())
}

/// The refusal `e` of a call of `method` of the trait `tr` with `args`, of
/// class `r8_refused`, which R raises (`unwrap()`).
fn refused_call(
    docs: &rtemis_r8::compiled::Snapshot,
    e: &rtemis_r8::resolution::DispatchRefusal,
    tr: &QualifiedName,
    method: &str,
    args: &[rtemis_r8::ir::dispatch::Arg],
) -> Result<Robj> {
    e.record(docs, tr, method, args, &RSyntax)
        .map(|d| crate::table::refusal(&d))
        .ok_or_else(|| fail(e.code()))
}

/// What a call of a trait's method runs
/// (`rtemis_r8::compiled::Snapshot::resolve()`).
///
/// @param trait_name Character: The trait's qualified name.
/// @param method Character: The method.
/// @param types Character: The R8 type of each dispatched argument, `NA`
///   for a value of no R8 type.
/// @param chains List: For each argument of no R8 type, what
///   `dispatch_facts()` gives; `NULL` for a value of an R8 type.
/// @return List: `provider`, the key of the impl that defines the method, `""`
///   for the trait's default implementation, or `NA` where the impl that
///   applies omits a method without one; and `from`, the key of the impl of
///   `R8::From` that converts the argument first, or `NULL`. `NULL` where no
///   impl applies. Another refusal is an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_resolve(
    trait_name: crate::utf8::Utf8,
    method: crate::utf8::Utf8,
    types: Robj,
    chains: List,
) -> Result<Robj> {
    use rtemis_r8::ir::dispatch::Arg;
    use rtemis_r8::resolution::{DispatchRefusal, MethodProvider};
    let tr = QualifiedName::parse(&trait_name).map_err(|e| fail(e.to_string()))?;
    let docs = snapshot()?;
    let mut args = dispatch_args(&types, &chains)?;
    // An object with the class of an R8 value whose type R does not read.
    for a in &mut args {
        if matches!(&*a, Arg::Classes { classes, .. } if classes.iter().any(|c| c.name == "r8_value"))
        {
            *a = Arg::Altered;
        }
    }
    match docs.resolve(&tr, &method, &args) {
        Ok(m) => {
            let provider = match &m.provider {
                MethodProvider::Impl(k) => k.text(),
                MethodProvider::Default => String::new(),
            };
            let from: Robj = m.from.map_or_else(|| ().into(), |k| k.text().into());
            Ok(list!(provider = provider, from = from).into())
        }
        Err(DispatchRefusal::MethodMissing { omitted: false }) => Ok(().into()),
        Err(DispatchRefusal::MethodMissing { omitted: true }) => {
            Ok(list!(provider = Rstr::na(), from = ()).into())
        }
        Err(e) => refused_call(&docs, &e, &tr, &method, &args),
    }
}

/// The record of a call of a trait's method that no impl serves
/// (`rtemis_r8::resolution::DispatchRefusal::record()`).
///
/// A dispatched parameter whose strings name the columns of another
/// dispatched parameter (`columns_of`), and which received positions, takes
/// the suggestion of the names at those positions, as a typed parameter's
/// check gives it.
///
/// @param trait_name Character: The trait's qualified name.
/// @param method Character: The method.
/// @param types,chains As `r8_resolve()` takes them.
/// @param values List: The values of the dispatched arguments, in order.
/// @return List: The record, as `r8_message()` returns it.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_method_missing_refusal(
    trait_name: crate::utf8::Utf8,
    method: crate::utf8::Utf8,
    types: Robj,
    chains: List,
    values: List,
) -> Result<List> {
    use rtemis_r8::resolution::DispatchRefusal;
    use rtemis_r8::rules::TypeLookup;
    let tr = QualifiedName::parse(&trait_name).map_err(|e| fail(e.to_string()))?;
    let docs = snapshot()?;
    let args = dispatch_args(&types, &chains)?;
    let (Some(t), Some(mut d)) = (
        docs.trait_of(&tr),
        DispatchRefusal::MethodMissing { omitted: false }
            .record(&docs, &tr, &method, &args, &RSyntax),
    ) else {
        return Err(fail(format!("`{tr}` is not a registered trait")));
    };
    if let Some(m) = t.methods.iter().find(|m| m.name.as_str() == &*method) {
        let dispatched: Vec<&rtemis_r8::ir::ParamDef> =
            m.params.iter().filter(|p| p.is_dispatch()).collect();
        let mut positions = Vec::new();
        for (i, p) in dispatched.iter().enumerate() {
            let rtemis_r8::ir::ParamDef::Full(q) = p else {
                continue;
            };
            let Some(target) = q.columns_of.as_deref() else {
                continue;
            };
            let Some(j) = dispatched.iter().position(|o| o.name() == target) else {
                continue;
            };
            if i >= values.len() || j >= values.len() {
                continue;
            }
            let (x, table) = unsafe {
                (
                    extendr_ffi::VECTOR_ELT(values.get(), i as isize),
                    extendr_ffi::VECTOR_ELT(values.get(), j as isize),
                )
            };
            if let Some(site) = crate::signature::positions_suggestion(p.name(), x, table) {
                positions.push(site.suggestion(&rtemis_r8::problem::RSyntax));
            }
        }
        d.suggestions.splice(0..0, positions);
    }
    Ok(crate::diagnostic::record_r(&d))
}

/// Selects the impl that follows a running one, for `r8next_impl()`, with the
/// core's rule of multiple dispatch.
///
/// @param trait_name Character: The trait's qualified name.
/// @param types Character: The R8 type of each dispatched argument, `NA`
///   for a value of no R8 type.
/// @param chains List: For each argument of no R8 type, its class vector
///   as `.class2()` gives it; `NULL` for a value of an R8 type.
/// @param above Character: The key of the running impl.
/// @return Character: the providing impl's key; `NULL` when no impl applies,
///   and the trait's default implementation is next; otherwise
///   a list: `kind` (`"ambiguous"` or `"stale"`), `tuple` and `other` (the two
///   impls of an ambiguous pair), `meet` (their positionwise more specific
///   tuple; empty for two classes that the call cannot tell apart), and
///   `stale` (a stale type).
/// @keywords internal
/// @noRd
#[extendr]
fn r8_dispatch_select(
    trait_name: crate::utf8::Utf8,
    types: Robj,
    chains: List,
    above: crate::utf8::Utf8,
) -> Result<Robj> {
    let trait_name: &str = &trait_name;
    use rtemis_r8::ir::dispatch::{Selection, ambiguous_meet, select};
    use rtemis_r8::rules::TypeLookup;
    let tr = QualifiedName::parse(trait_name).map_err(|e| fail(e.to_string()))?;
    let docs = snapshot()?;
    let arity = docs
        .trait_of(&tr)
        .map(|t| t.dispatch_arity())
        .ok_or_else(|| fail(format!("`{tr}` is not a registered trait")))?;
    let impls: Vec<&rtemis_r8::ir::ImplDef> =
        rtemis_r8::ir::dispatch::impls_by_namespace(&docs, &tr)
            .into_iter()
            .map(|(_, i)| i)
            .collect();
    let args = dispatch_args(&types, &chains)?;
    let key = impl_key(&above)?;
    let above = impls
        .iter()
        .position(|i| key.names(i))
        .ok_or_else(|| fail("the running impl is not registered"))?;
    let none: Vec<String> = Vec::new();
    let (kind, tuple, other, meet, stale) = match select(&*docs, &impls, arity, &args, Some(above))
    {
        Selection::Impl(k) => return Ok(Robj::from(rtemis_r8::ir::ImplKey::from(impls[k]).text())),
        Selection::None => return Ok(Robj::from(())),
        Selection::Ambiguous(a, b) => {
            let (ta, tb) = (
                tuple_strings(impls[a], arity),
                tuple_strings(impls[b], arity),
            );
            let meet = ambiguous_meet(&*docs, impls[a], impls[b], arity, &args)
                .unwrap_or_default()
                .iter()
                .map(position_string)
                .collect();
            ("ambiguous", ta, tb, meet, None)
        }
        Selection::Stale(q) => (
            "stale",
            none.clone(),
            none.clone(),
            none,
            Some(q.to_string()),
        ),
    };
    Ok(list!(
        kind = kind,
        tuple = tuple,
        other = other,
        meet = meet,
        stale = stale
    )
    .into())
}

/// The sources of the impls of `R8::From` that convert to the type `target`,
/// in the order of the declarations.
pub(crate) fn from_sources(target: &str) -> Result<Vec<rtemis_r8::ir::TypeRef>> {
    let from = QualifiedName::parse(rtemis_r8::diagnostic::dispatch::FROM)
        .map_err(|e| fail(e.to_string()))?;
    Ok(snapshot()?
        .trait_impls(&from)
        .filter(|(_, i)| i.target.to_string() == target)
        .filter_map(|(_, i)| i.type_args.first().cloned())
        .collect())
}

/// The types whose impl of a trait defines a method, or omits it.
///
/// @param trait_name Character: The trait's qualified name.
/// @param method Character: The method name.
/// @param defines Logical: The impls that define the method; `FALSE` for
///   those that omit it.
/// @return Character: The position of each such impl, in the order of the
///   declarations: a qualified type name, or a host class's name in double
///   quotes.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_impl_types(
    trait_name: crate::utf8::Utf8,
    method: crate::utf8::Utf8,
    defines: bool,
) -> Result<Vec<String>> {
    let method: &str = &method;
    let tr = QualifiedName::parse(&trait_name).map_err(|e| fail(e.to_string()))?;
    let docs = snapshot()?;
    Ok(docs
        .trait_impls(&tr)
        .filter(|(_, i)| i.methods.iter().any(|m| m.name().as_str() == method) == defines)
        .map(|(_, i)| position_string(&i.target))
        .collect())
}

/// The impls of a trait that define a method for a position, one for each
/// package that has a class of its name.
///
/// @param trait_name,method Character: The trait's qualified name and the
///   method.
/// @param position Character: The class's name in double quotes, or a
///   qualified type name.
/// @return Character: The impls' keys, in the order of the declarations.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_impls_defining(
    trait_name: crate::utf8::Utf8,
    method: crate::utf8::Utf8,
    position: crate::utf8::Utf8,
) -> Result<Vec<String>> {
    let (method, position): (&str, &str) = (&method, &position);
    let tr = QualifiedName::parse(&trait_name).map_err(|e| fail(e.to_string()))?;
    Ok(snapshot()?
        .trait_impls(&tr)
        .filter(|(_, i)| i.methods.iter().any(|m| m.name().as_str() == method))
        .filter(|(_, i)| position_string(&i.target) == position)
        .map(|(_, i)| rtemis_r8::ir::ImplKey::from(i).text())
        .collect())
}

/// Whether a trait has an impl on an S4 class at a position of R8's S3 methods,
/// which hold a class by its name.
///
/// @param trait_name Character: The trait's qualified name.
/// @param position Character: The class's name in double quotes.
/// @return Logical.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_has_s4_impl(trait_name: crate::utf8::Utf8, position: crate::utf8::Utf8) -> Result<bool> {
    use rtemis_r8::ir::{ClassSystem, TypeRef};
    let position: &str = &position;
    let tr = QualifiedName::parse(&trait_name).map_err(|e| fail(e.to_string()))?;
    Ok(snapshot()?.trait_impls(&tr).any(|(_, i)| {
        let s4 =
            matches!(&i.target, TypeRef::HostClass { system, .. } if *system == ClassSystem::S4);
        s4 && position_string(&i.target) == position
    }))
}

/// Whether an impl applies to a call, by the core's order
/// (`rtemis_r8::ir::dispatch::applying()`).
///
/// @param trait_name Character: The trait's qualified name.
/// @param key Character: The impl's key.
/// @param types,chains What `dispatch_args()` gives for the dispatched
///   arguments.
/// @return Logical: for each dispatched argument, whether the impl's position
///   takes it.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_impl_applies(
    trait_name: crate::utf8::Utf8,
    key: crate::utf8::Utf8,
    types: Robj,
    chains: List,
) -> Result<Vec<bool>> {
    let tr = QualifiedName::parse(&trait_name).map_err(|e| fail(e.to_string()))?;
    let docs = snapshot()?;
    let key = impl_key(&key)?;
    let args = dispatch_args(&types, &chains)?;
    let held = docs.trait_impls(&tr).find(|(_, i)| key.names(i));
    // An impl that is not registered takes no argument.
    Ok(held.map_or_else(
        || vec![false; args.len()],
        |(_, i)| rtemis_r8::ir::dispatch::applying(&*docs, &[i], args.len(), &args).concat(),
    ))
}

/// The ambiguous pairs among a trait's registered impls.
///
/// @param trait_name Character: The trait's qualified name.
/// @return data.frame: `first`, `second`, and `meet`, each a tuple as
///   `"(ns::A, ns::B)"`, `NA` for the meet of two impls that no call can tell
///   apart, and `namespaces`, the namespaces that declare the pair.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_dispatch_ambiguities(trait_name: crate::utf8::Utf8) -> Result<Robj> {
    let trait_name: &str = &trait_name;
    let tr = QualifiedName::parse(trait_name).map_err(|e| fail(e.to_string()))?;
    let docs = snapshot()?;
    let (arity, found) = trait_impls(&docs, &tr)?;
    let impls: Vec<&rtemis_r8::ir::ImplDef> = found.iter().map(|(_, i)| i).collect();
    let text = |ps: Vec<String>| format!("({})", ps.join(", "));
    let (mut first, mut second, mut meet, mut namespaces) = (vec![], vec![], vec![], vec![]);
    for a in rtemis_r8::ir::dispatch::ambiguities(&*docs, &impls, arity, &|_, _| true) {
        first.push(text(tuple_strings(impls[a.first], arity)));
        second.push(text(tuple_strings(impls[a.second], arity)));
        meet.push(
            a.meet
                .as_ref()
                .map(|m| text(m.iter().map(position_string).collect())),
        );
        let (na, nb) = (&found[a.first].0, &found[a.second].0);
        namespaces.push(if na == nb {
            na.to_string()
        } else {
            format!("{na}, {nb}")
        });
    }
    let n = first.len() as i32;
    let df = list!(
        first = first,
        second = second,
        meet = meet,
        namespaces = namespaces
    );
    let mut df: Robj = df.into();
    df.set_attrib("class", "data.frame")?;
    df.set_attrib("row.names", (1..=n).collect::<Vec<i32>>())?;
    Ok(df)
}

/// The package that owns a namespace, without claiming it.
///
/// @param namespace Character: The namespace.
/// @return Character: The owning package, or `""` when no package owns it.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_namespace_owner(namespace: crate::utf8::Utf8) -> Result<String> {
    let namespace: &str = &namespace;
    Ok(registry().owner(namespace).unwrap_or_default())
}

/// The declaration of a registered type as R lists, in the form the
/// declaration functions build (`irser`).
///
/// @param name Character: The qualified name, `namespace::Type`.
/// @return List: The declaration.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_type_ir(name: crate::utf8::Utf8) -> Result<Robj> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let reg = registry().snapshot();
    let def = rtemis_r8::rules::TypeLookup::find(&*reg, &q)
        .ok_or_else(|| fail(format!("`{q}` is not registered")))?;
    crate::irser::declaration_to_r(def, &*reg).map_err(|e| fail(e.to_string()))
}

/// A step of `r8conform()` as R applies it (`rtemis_r8::conform::ConformStep`):
/// `NULL` for a value taken as given, and otherwise a list of `kind` and its
/// members: `"elements"` with `step`, the step of each element, and `"struct"`
/// with `name`.
fn conform_step_to_r(step: &ConformStep) -> Robj {
    match step {
        ConformStep::AsGiven => Robj::from(()),
        ConformStep::Elements(of) => list!(kind = "elements", step = conform_step_to_r(of)).into(),
        ConformStep::Struct(name) => list!(kind = "struct", name = name.to_string()).into(),
    }
}

/// The step of each field of a struct in `r8conform()`
/// (`rtemis_r8::conform::conform_fields()`).
/// spec: R8/class-system#traits-equality-and-conformance-in-r
///
/// @param name Character: The struct's qualified name.
/// @return Named list: By field, in order, `NULL` for a value taken as given,
///   or a list of `kind` (`"elements"` or `"struct"`) and the members of the
///   step; or for a type that the registry does not hold, the
///   refusal `unknown_type` of class `r8_refused` (`unknown_type()`).
/// @keywords internal
/// @noRd
#[extendr]
fn r8_conform_fields(name: crate::utf8::Utf8) -> Result<Robj> {
    let q = QualifiedName::parse(&name).map_err(|e| fail(e.to_string()))?;
    let reg = registry().snapshot();
    let Some(fields) = rtemis_r8::conform::conform_fields(&q, &*reg) else {
        return Ok(unknown_type(&name));
    };
    let steps = fields
        .iter()
        .map(|(name, step)| (name.as_str(), conform_step_to_r(step)));
    Ok(List::from_pairs(steps).into())
}

/// The absent fields of a struct value that resolution fills, each named by
/// its field and holding its policy, `"context"` or `"computed"`.
///
/// @param x An R8 value.
/// @return Character: The policies, named by field.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_pending_fields(x: Robj) -> Result<Robj> {
    use rtemis_r8::ir::Resolve;
    let xs = unsafe { x.get() };
    let type_name = crate::value::type_name(xs).ok_or_else(|| fail("not an R8 value"))?;
    let q = QualifiedName::parse(&type_name).map_err(|e| fail(e.to_string()))?;
    let reg = registry().snapshot();
    let (mut names, mut policies) = (Vec::new(), Vec::new());
    if let Some(TypeDef::Struct(s)) = rtemis_r8::rules::TypeLookup::find(&*reg, &q) {
        for (i, f) in s.fields.iter().enumerate() {
            let policy = match &f.resolve {
                Some(Resolve::Computed { .. }) => "computed",
                Some(Resolve::Context) => "context",
                None => continue,
            };
            // An absent field of an option of a scalar type is its missing
            // value. spec: R8/class-system#values-in-r
            let absent = i >= crate::rview::xlen(xs)
                || rtemis_r8::access::absent_at(
                    crate::rview::RView::Whole(unsafe { extendr_ffi::VECTOR_ELT(xs, i as isize) }),
                    &f.ty,
                );
            if absent {
                names.push(f.name.as_str().to_string());
                policies.push(policy);
            }
        }
    }
    let mut out = Robj::from(policies);
    if !names.is_empty() {
        out.set_names(names)?;
    }
    Ok(out)
}

/// The declaration record of the registered type `q` and of every named
/// type it reaches, the reached types first (`rtemis_r8::record`).
pub(crate) fn type_record(q: &QualifiedName) -> Result<Vec<u8>> {
    registry()
        .type_record(q)
        .ok_or_else(|| fail(format!("`{q}` is not registered")))
}

/// Whether a type is registered.
///
/// @param name Character: The qualified name.
/// @return Logical.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_is_registered(name: crate::utf8::Utf8) -> bool {
    let name: &str = &name;
    QualifiedName::parse(name)
        .is_ok_and(|q| rtemis_r8::rules::TypeLookup::find(&*registry().snapshot(), &q).is_some())
}

/// Declares the entries of declaration records, in order, through the
/// declaration checks: one call for a package's records at load, or for the
/// record a type object carries. The records of a package declare into the
/// namespaces it owns and into namespaces no package owns; an entry of a
/// namespace another package owns is skipped.
///
/// @param records List: Raw vectors, each a record.
/// @param source Character: The package the records come from, or `""`.
/// @param check Logical: Check each declaration; `FALSE` at package load,
///   where `check_namespaces()` checks the package's namespaces whole after
///   every declaration is registered.
/// @return `NULL` for records that passed and are registered; the
///   `r8_refused` list of `declaration_failed` for their problems, under the
///   name of the first declaration with a problem; for a record that does not
///   read, the refusal of the core's record (`r8_refused`), whose code is
///   `record_format`, `record_writer_version`, or `record_damaged`
///   (`RecordHolder::record()`); for the registry's refusal, its `r8_refused`
///   list. spec: R8/class-system#declaration-record
/// @keywords internal
/// @noRd
#[extendr]
fn r8_declare_records(records: List, source: crate::utf8::Utf8, check: bool) -> Result<Robj> {
    let source: &str = &source;
    use rtemis_r8::record;
    let from = if source.is_empty() {
        "a type object".to_string()
    } else {
        format!("package '{source}'")
    };
    let holder = if source.is_empty() {
        RecordHolder::TypeObject
    } else {
        RecordHolder::Package(source)
    };
    let mut all = Vec::new();
    for r in records.values() {
        let bytes = r.as_raw_slice().ok_or_else(|| {
            fail(format!(
                "a declaration record of {from} is not a raw vector"
            ))
        })?;
        let entries = match record::decode(bytes) {
            Ok(entries) => entries,
            Err(e) => return Ok(crate::table::refusal(&holder.record(&e, &RSyntax))),
        };
        all.extend(entries);
    }
    // A package's records carry the declarations their types reach, among
    // them types of other packages' namespaces: the owner's own records
    // declare those, so an earlier copy never replaces the owner's.
    if !source.is_empty() {
        let reg = registry();
        all.retain(|e| match reg.owner(e.namespace.as_str()) {
            Some(owner) => owner == source,
            None => true,
        });
    }
    let (c, problems) = ok_or_return!(registry().declare_records(all, check), refused);
    if c {
        crate::construct::record_registry_change();
    }
    let qname = problems.first().map(|p| p.name.clone()).unwrap_or_default();
    let problems: Vec<_> = problems.into_iter().map(|p| p.problem).collect();
    Ok(declaration_refused(&qname, &problems))
}

/// The registered declaration of the trait `name`, `namespace::Trait`.
fn find_trait<'a>(reg: &'a DocumentSet, name: &str) -> Result<&'a rtemis_r8::ir::TraitDef> {
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    reg.namespace(&q.namespace)
        .and_then(|d| d.traits.iter().find(|t| t.name == q.name))
        .ok_or_else(|| fail(format!("`{name}` is not registered")))
}

/// Whether the trait `name`, `namespace::Trait`, is registered.
///
/// @param name Character: The qualified name.
/// @return Logical.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_trait_registered(name: crate::utf8::Utf8) -> bool {
    find_trait(registry().snapshot().document_set(), &name).is_ok()
}

/// The declaration record of a registered trait (`rtemis_r8::record`).
///
/// @param name Character: The qualified name, `namespace::Trait`.
/// @return Raw: The record.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_trait_record(name: crate::utf8::Utf8) -> Result<Robj> {
    let name: &str = &name;
    use rtemis_r8::record::{self, DeclarationRef};
    let reg = registry().snapshot();
    let t = find_trait(&reg, name)?;
    let ns = QualifiedName::parse(name)
        .map_err(|e| fail(e.to_string()))?
        .namespace;
    Ok(Robj::from(
        record::encode([(&ns, DeclarationRef::Trait(t))]).as_slice(),
    ))
}

/// The declaration record of an impl, read from the R lists `impl()` builds.
///
/// @param ir List: The impl's declaration.
/// @param namespace Character: The namespace of the declaring code.
/// @return Raw: The record.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_impl_record(ir: Robj, namespace: crate::utf8::Utf8) -> Result<Robj> {
    let namespace: &str = &namespace;
    use rtemis_r8::record::{self, DeclarationRef};
    let def: rtemis_r8::ir::ImplDef =
        crate::irde::declaration_from_r(unsafe { ir.get() }, &*registry().snapshot())
            .map_err(|e| fail(format!("the impl does not read: {e}")))?;
    let ns = Name::new(namespace).map_err(|e| fail(e.to_string()))?;
    Ok(Robj::from(
        record::encode([(&ns, DeclarationRef::Impl(&def))]).as_slice(),
    ))
}

/// The declaration of a registered trait as R lists (`irser`).
///
/// @param name Character: The qualified name, `namespace::Trait`.
/// @return List: The declaration.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_trait_ir(name: crate::utf8::Utf8) -> Result<Robj> {
    let name: &str = &name;
    let reg = registry().snapshot();
    let t = find_trait(&reg, name)?;
    crate::irser::declaration_to_r(t, &*reg).map_err(|e| fail(e.to_string()))
}

/// Saves the registry's documents and namespace owners, which
/// `r8_registry_restore()` brings back and `r8_registry_release()`
/// discards; saves nest.
///
/// @return Double: The saved state's token.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_registry_save() -> f64 {
    registry().save().0 as f64
}

/// Restores the registry to the saved state `token`, the most recent.
///
/// @param token Double: The token of `r8_registry_save()`.
/// @return `NULL`, or for a token other than the most recent save's, the
///   record of R8's failure `internal` (`Check::RegistryOrder`), of class
///   `r8_refused`, which `r8register()` raises.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_registry_restore(token: f64) -> Robj {
    let before = registry().generation();
    if let Err(e) = registry().restore(SaveToken(token as u64)) {
        return crate::table::refusal(&e.record(&RSyntax));
    }
    if registry().generation() != before {
        crate::construct::record_registry_change();
    }
    ().into()
}

/// Discards the saved state `token`, the most recent.
///
/// @param token Double: The token of `r8_registry_save()`.
/// @return `NULL`, or the refusal of `r8_registry_restore()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_registry_release(token: f64) -> Robj {
    match registry().release(SaveToken(token as u64)) {
        Ok(()) => ().into(),
        Err(e) => crate::table::refusal(&e.record(&RSyntax)),
    }
}

/// The refusal `unknown_type` of the type object of `name`, a qualified name
/// or `ns::Enum@Variant`, whose type the registry does not hold, as R raises
/// it. spec: R8/class-system#registry
pub(crate) fn unknown_type(name: &str) -> Robj {
    let r = rtemis_r8::diagnostic::relations::Relation::unknown_type(name);
    crate::table::refusal(&rtemis_r8::diagnostic::Diagnostic::refusal(&r, &RSyntax))
}

/// The refusal of a variant's parts, or `NULL`: a newtype variant takes
/// neither fields nor rules, and rules need fields to read
/// (`rtemis_r8::ir::build::variant_parts()`).
///
/// @param has_of,has_fields,has_rules Logical: What the variant holds.
/// @return The record of the refusal, worded by the core, of class
///   `r8_refused` (`build_refusal()`), or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_variant_problem(has_of: bool, has_fields: bool, has_rules: bool) -> Robj {
    match rtemis_r8::ir::build::variant_parts(has_of, has_fields, has_rules) {
        Ok(()) => Robj::from(()),
        Err(e) => crate::fieldtype::build_refusal(&e),
    }
}

/// The refusal of a type object given to a declaration, or `NULL`. `like`
/// of `new_table_type()` is a table type, whose columns the new type takes
/// first, and no rule and no openness of it, so a rule that it holds, or its
/// openness to other columns, is stated in the call, and a name of the call's
/// `columns` that it declares is refused. `columns` of `new_table_type()` and
/// `fields` of `new_struct()` are named lists, and a type object given as
/// either is refused with the argument that takes it: `like` for a table type,
/// and `extends` for a struct. The core decides and words each refusal, in
/// its order (`rtemis_r8::ir::copy_refusal()`).
/// spec: R8/class-system#declaring-types
///
/// @param x A registered type object or a field type.
/// @param arg Character \{"like", "columns", "fields"\}: The argument that holds
///   `x`.
/// @param no_rules Logical: The call does not state `rules`.
/// @param no_open Logical: The call does not state `open`.
/// @param name Character: The declared type's name.
/// @param columns Character: The names of the call's `columns`, for `like`.
/// @return The refusal, of class `r8_refused`: `copy_source_kind` for a type
///   object given as `columns` or `fields`, or given as `like` and of another
///   kind than a table; `copy_omits_rules` for rules that the call does not
///   state; `copy_omits_open` for an openness that the call does not state;
///   and `column_declared_twice` for the names of `columns` that `like`
///   declares; or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_copied_parts_problem(
    x: Robj,
    arg: &str,
    no_rules: bool,
    no_open: bool,
    name: crate::utf8::Utf8,
    columns: Robj,
) -> Result<Robj> {
    use rtemis_r8::ir::{CopySource, FieldType, copy_refusal};
    let xs = unsafe { x.get() };
    let given = crate::rview::strings(unsafe { columns.get() });
    let given: Vec<&str> = given.iter().flatten().map(|n| &**n).collect();
    let refusal = |source: &CopySource<'_>| {
        copy_refusal(source, arg, no_rules, no_open, &name, &given, &RSyntax)
    };
    let refused = if crate::rview::inherits(xs, "r8_type") {
        let qname = crate::rview::attr_string(xs, crate::rview::sym_r8_name())
            .map(|s| s.into_owned())
            .unwrap_or_default();
        let q = QualifiedName::parse(&qname).map_err(|e| fail(e.to_string()))?;
        let reg = registry().snapshot();
        let Some(source) = CopySource::registered(&q, &*reg) else {
            return Ok(unknown_type(&qname));
        };
        refusal(&source)
    } else {
        let ty: FieldType =
            crate::irde::from_r(xs).map_err(|e| fail(format!("the type does not read: {e}")))?;
        refusal(&CopySource::field_type(&ty))
    };
    Ok(refused.map_or_else(|| Robj::from(()), |d| crate::table::refusal(&d)))
}

/// The refusal of a type object given as `columns` of `type_table()`, which
/// takes a named list of column types. A declared table type and a table type
/// of `type_table()` are `table_of_table_type`, whose suggestions are the
/// table type itself and `new_table_type(like = )`
/// (`rtemis_r8::diagnostic::facts::TableOfTableType`). Another type object is
/// `not_column_types`. The core words both.
/// spec: R8/class-system#declaring-types
///
/// @param x An R8 type object other than a struct type, or a field type.
/// @param given Optional character: The argument's expression as the call
///   gave it, where it is a name.
/// @return List: The record, which `r8_raise()` raises.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_columns_refusal(x: Robj, given: Nullable<String>) -> Result<List> {
    use rtemis_r8::diagnostic::facts::{TableOfTableType, Takes, WrongKind};
    use rtemis_r8::ir::FieldType;
    let xs = unsafe { x.get() };
    let received = crate::diagnostic::received_of(xs);
    let s = RSyntax;
    // The qualified name of a declared table type, `Some(None)` for a table
    // type of `type_table()`, and `None` for another type object.
    let table: Option<Option<String>> = if crate::rview::inherits(xs, "r8_type") {
        let q = crate::rview::attr_string(xs, crate::rview::sym_r8_name())
            .and_then(|n| QualifiedName::parse(&n).ok());
        let reg = registry().snapshot();
        q.filter(|q| {
            matches!(
                rtemis_r8::rules::TypeLookup::find(&*reg, q),
                Some(TypeDef::Table(_))
            )
        })
        .map(|q| Some(q.to_string()))
    } else {
        match crate::irde::from_r::<FieldType>(xs) {
            Ok(FieldType::Table { .. }) => Some(None),
            _ => None,
        }
    };
    let d = match table {
        Some(type_name) => TableOfTableType {
            type_name,
            given: given.into_option(),
            received,
        }
        .record(&s),
        None => WrongKind {
            argument: "columns".to_string(),
            takes: Takes::ColumnTypes,
            received,
        }
        .record(&s),
    };
    Ok(crate::diagnostic::record_r(&d))
}

/// Why `x` is not an R8 name, or `""` for a name: one string that
/// `rtemis_r8::name::Name::new()` accepts, the grammar every host shares.
///
/// @param x Object.
/// @return Character: The reason, or `""`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_name_problem(x: Robj) -> String {
    match crate::utf8::one(&x) {
        Some(s) => match Name::new(s) {
            Ok(_) => String::new(),
            Err(e) => e.to_string(),
        },
        _ => "a name is one string".to_string(),
    }
}

extendr_module! {
    mod declare;
    fn r8_variant_formals;
    fn r8_registry_save;
    fn r8_registry_restore;
    fn r8_registry_release;
    fn r8_trait_record;
    fn r8_impl_record;
    fn r8_trait_ir;
    fn r8_trait_registered;
    fn r8_is_registered;
    fn r8_declare_records;
    fn r8_type_ir;
    fn r8_conform_fields;
    fn r8_pending_fields;
    fn r8_claim_namespace;
    fn r8_name_problem;
    fn r8_variant_problem;
    fn r8_copied_parts_problem;
    fn r8_columns_refusal;
    fn r8_namespace_owner;
    fn r8_package_namespaces;
    fn r8_check_namespaces;
    fn r8_resolve;
    fn r8_dispatch_select;
    fn r8_method_missing_refusal;
    fn r8_position_of_field_type;
    fn r8_impl_key;
    fn r8_classes_named;
    fn r8_from_key;
    fn r8_key_positions;
    fn r8_base_keys;
    fn r8_field_type_classes;
    fn r8_dispatch_ambiguities;
    fn r8_impls_defining;
    fn r8_has_s4_impl;
    fn r8_impl_applies;
    fn r8_impl_types;
    fn r8_declare_trait;
    fn r8_declare_function;
    fn r8_function_record;
    fn r8_function_ir;
    fn r8_rules_of;
    fn r8_field_type_rules;
    fn r8_declare_impl;
    fn r8_declare_type;
    fn r8_stale_types;
    fn r8_type_schema;
    fn r8_type_document;
    fn r8_function_document;
    fn r8_field_type_json;
}
