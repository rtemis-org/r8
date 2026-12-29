//! The registry: declarations put, checked, and undone; namespace claims;
//! saved states that restore the documents and the owners, in order.

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::identity::{Digest, Reached, workflow_digest, workflow_hash};
use rtemis_r8::ir::{FunctionDef, IrDocument, TypeDef, WorkflowDef};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::record::{self, Declaration, Entry};
use rtemis_r8::registry::{Outcome, Recheck, Registry, RegistryError};
use rtemis_r8::rules::TypeLookup;

fn ty(json: &str) -> TypeDef {
    let doc = IrDocument::from_json(
        &format!(r#"{{"$ir": 1, "namespace": "ns", "types": [{json}]}}"#),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    doc.types.into_iter().next().unwrap()
}

fn ns() -> Name {
    Name::new("ns").unwrap()
}

fn q(s: &str) -> QualifiedName {
    QualifiedName::parse(s).unwrap()
}

const GOOD: &str = r#"{"kind": "struct", "name": "S", "version": 1, "fields": [{"name": "x", "type": {"kind": "double"}}]}"#;
const BAD: &str = r#"{"kind": "struct", "name": "T", "version": 1, "fields": [{"name": "x", "type": {"kind": "double"}}, {"name": "x", "type": {"kind": "double"}}]}"#;

#[test]
fn a_declaration_registers_or_leaves_the_registry_unchanged() {
    let r = Registry::new();
    let g0 = r.generation();
    let out = r.declare_type(&ns(), ty(GOOD)).unwrap();
    assert!(out.changed && out.problems.is_empty());
    assert!(r.generation() > g0);
    // The same declaration again changes nothing.
    let g1 = r.generation();
    assert!(!r.declare_type(&ns(), ty(GOOD)).unwrap().changed);
    assert_eq!(r.generation(), g1);
    // A declaration with problems is undone; its paths are relative to it.
    let refused = r.declare_type(&ns(), ty(BAD)).unwrap_err();
    assert_eq!(refused.code(), "declaration_failed");
    let out = r.declare_type_for(&ns(), "", ty(BAD)).unwrap();
    assert!(!out.changed);
    assert!(!out.problems.is_empty());
    assert!(
        out.problems.iter().all(|p| !p.path.starts_with("/types/")),
        "{:?}",
        out.problems
    );
    let docs = r.snapshot();
    assert!(docs.find(&q("ns::S")).is_some());
    assert!(docs.find(&q("ns::T")).is_none());
}

#[test]
fn a_snapshot_does_not_see_later_changes() {
    let r = Registry::new();
    let before = r.snapshot();
    r.declare_type(&ns(), ty(GOOD)).unwrap();
    assert!(before.find(&q("ns::S")).is_none());
    assert!(r.snapshot().find(&q("ns::S")).is_some());
}

#[test]
fn a_namespace_belongs_to_the_first_package_that_claims_it() {
    let r = Registry::new();
    assert_eq!(r.claim("ns", ""), None);
    assert_eq!(r.owner("ns"), None);
    assert_eq!(r.claim("ns", "pkgA"), None);
    assert_eq!(r.claim("ns", "pkgB"), Some("pkgA".to_string()));
    assert_eq!(r.claim("ns", ""), Some("pkgA".to_string()));
    assert_eq!(r.owner("ns").as_deref(), Some("pkgA"));
    assert_eq!(r.namespaces_of("pkgA"), vec!["ns".to_string()]);
}

#[test]
fn a_refused_declaration_claims_no_namespace() {
    let r = Registry::new();
    let out = r.declare_type_for(&ns(), "pkgA", ty(BAD)).unwrap();
    assert!(!out.problems.is_empty());
    assert_eq!(r.owner("ns"), None);
    // Another package declares into the namespace, and owns it.
    assert_eq!(r.check_owner("ns", "pkgB"), Ok(()));
    let out = r.declare_type_for(&ns(), "pkgB", ty(GOOD)).unwrap();
    assert!(out.changed && out.problems.is_empty());
    assert_eq!(r.owner("ns").as_deref(), Some("pkgB"));
    // The first package, and code outside a package, are refused, and the
    // registry is unchanged.
    let g = r.generation();
    for (package, named) in [("pkgA", Some("pkgA")), ("", None)] {
        let owned = RegistryError::NamespaceOwned {
            namespace: "ns".to_string(),
            owner: "pkgB".to_string(),
            package: named.map(str::to_string),
        };
        assert_eq!(r.check_owner("ns", package), Err(owned.clone()));
        let refused = r.declare_type_for(&ns(), package, ty(GOOD)).unwrap_err();
        assert_eq!(refused, owned);
        assert_eq!(
            refused.record(&rtemis_r8::problem::RSyntax).code,
            "namespace_owned"
        );
    }
    assert_eq!(r.generation(), g);
}

#[test]
fn an_impl_claims_its_namespace_where_it_is_declared() {
    let r = Registry::new();
    let traits = package(&algo("Algo"), &impl_json("pa::Algo", "pa::A"));
    let mut doc = IrDocument::from_json(&traits, &rtemis_r8::rules::NoLookup).unwrap();
    for t in doc.types {
        r.declare_type(&doc.namespace, t).unwrap();
    }
    r.declare_trait(&doc.namespace, doc.traits.remove(0))
        .unwrap();
    let def = || doc.impls[0].clone();
    assert_eq!(def().title(), "impl pa::Algo for pa::A");
    // The trait and the type are of `pa`.
    let other = Name::new("other").unwrap();
    let orphan = r.declare_impl_for(&other, "pkgA", def()).unwrap();
    assert_eq!(orphan.problems[0].code, "impl_orphan");
    assert_eq!(r.owner("other"), None);
    let own = r.declare_impl_for(&doc.namespace, "pkgA", def()).unwrap();
    assert!(own.changed && own.problems.is_empty());
    assert_eq!(r.owner("pa").as_deref(), Some("pkgA"));
    assert!(r.declare_impl_for(&doc.namespace, "pkgB", def()).is_err());
}

#[test]
fn a_refused_impl_leaves_the_earlier_one_in_its_place() {
    let r = Registry::new();
    let impls = [
        impl_json("pa::Algo", "pa::A"),
        impl_json("pa::Algo", "pa::B"),
    ];
    let impls = impls.join(",").replacen(r#""a""#, r#""b""#, 1);
    assert_eq!(declare(&r, &package(&algo("Algo"), &impls)), [""; 0]);
    let pa = Name::new("pa").unwrap();
    let held = || r.snapshot().namespace(&pa).unwrap().impls.clone();
    let before = held();
    assert_eq!(before.len(), 2);
    // The tag value of the other impl.
    let mut taken = before[0].clone();
    taken.tag_value = before[1].tag_value.clone();
    let out = r.declare_impl(&pa, taken).unwrap();
    assert!(!out.changed && !out.problems.is_empty());
    assert_eq!(held(), before);
}

#[test]
fn code_outside_a_package_leaves_a_namespace_to_a_package() {
    let r = Registry::new();
    r.declare_type_for(&ns(), "", ty(GOOD)).unwrap();
    assert_eq!(r.owner("ns"), None);
    // The same declaration changes nothing, and claims the namespace.
    assert!(!r.declare_type_for(&ns(), "pkgA", ty(GOOD)).unwrap().changed);
    assert_eq!(r.owner("ns").as_deref(), Some("pkgA"));
}

#[test]
fn a_restore_brings_back_the_documents_and_the_owners() {
    let r = Registry::new();
    let token = r.save();
    assert_eq!(r.claim("ns", "pkgA"), None);
    r.declare_type(&ns(), ty(GOOD)).unwrap();
    r.restore(token).unwrap();
    assert_eq!(r.owner("ns"), None);
    assert!(r.snapshot().find(&q("ns::S")).is_none());
    // Another package may claim the namespace the failed load had claimed.
    assert_eq!(r.claim("ns", "pkgB"), None);
}

#[test]
fn saved_states_restore_and_release_in_reverse_order() {
    let r = Registry::new();
    let outer = r.save();
    let inner = r.save();
    assert_eq!(r.release(outer), Err(RegistryError::Unbalanced));
    let outer = rtemis_r8::registry::SaveToken(1);
    r.release(inner).unwrap();
    r.release(outer).unwrap();
    assert_eq!(
        r.release(rtemis_r8::registry::SaveToken(1)),
        Err(RegistryError::Unbalanced)
    );
}

#[test]
fn a_record_holds_the_type_and_the_types_it_reaches() {
    let r = Registry::new();
    r.declare_type(&ns(), ty(GOOD)).unwrap();
    r.declare_type(
        &ns(),
        ty(r#"{"kind": "struct", "name": "U", "version": 1, "fields": [{"name": "s", "type": {"kind": "named", "name": "ns::S"}}]}"#),
    )
    .unwrap();
    let names = r.snapshot().reachable_from(&q("ns::U"));
    assert_eq!(names, vec![q("ns::S"), q("ns::U")]);
    let bytes = r.type_record(&q("ns::U")).unwrap();
    assert_eq!(rtemis_r8::record::decode(&bytes).unwrap().len(), 2);
    assert!(r.type_record(&q("ns::Missing")).is_none());
}

/// A document of declarations, put in the order of its kinds.
fn declare(r: &Registry, json: &str) -> Vec<String> {
    let doc = IrDocument::from_json(json, &rtemis_r8::rules::NoLookup).unwrap();
    let ns = &doc.namespace;
    let package = format!("pkg_{ns}");
    r.claim(ns.as_str(), &package);
    let mut out = Vec::new();
    out.extend((doc.types.into_iter()).map(|t| r.declare_type_for(ns, &package, t)));
    out.extend((doc.traits.into_iter()).map(|t| r.declare_trait(ns, t)));
    out.extend((doc.impls.into_iter()).map(|i| r.declare_impl(ns, i)));
    (out.into_iter())
        .flat_map(|o| o.unwrap().problems)
        .map(|p| p.code.to_string())
        .collect()
}

/// A package's namespace of the types A and B, `extra` fields of B, the
/// traits `traits`, and the impls `impls`.
fn package(traits: &str, impls: &str) -> String {
    let s = |n: &str| GOOD.replace(r#""S""#, &format!("{n:?}"));
    format!(
        r#"{{"$ir": 1, "namespace": "pa", "types": [{}, {}], "traits": [{traits}], "impls": [{impls}]}}"#,
        s("A"),
        s("B")
    )
}

/// The documents of the namespaces other than R8's own.
fn declared(docs: &Snapshot) -> impl Iterator<Item = &IrDocument> {
    let all = docs.document_set().documents().iter();
    all.filter(|d| d.namespace.as_str() != "R8")
}

fn algo(name: &str) -> String {
    format!(
        r#"{{"name": "{name}", "tag": "algorithm", "methods": [{{"name": "run", "params": ["x"]}}]}}"#
    )
}

fn impl_json(tr: &str, target: &str) -> String {
    format!(
        r#"{{"trait": "{tr}", "target": {{"kind": "named", "name": "{target}"}}, "methods": ["run"], "tag_value": "a"}}"#
    )
}

#[test]
fn a_new_version_of_a_package_is_checked_without_the_earlier_one() {
    let r = Registry::new();
    let first = package(&algo("Algo"), &impl_json("pa::Algo", "pa::A"));
    assert_eq!(declare(&r, &first), Vec::<String>::new());
    // pb implements pa's trait, and extends pa's type.
    let kid = r#"{"kind": "struct", "name": "Kid", "version": 1, "extends": "pa::A", "fields": [{"name": "x", "type": {"kind": "double"}, "inherited_from": "pa::A"}]}"#;
    r.claim("pb", "pkg_pb");
    let pb = Name::new("pb").unwrap();
    let kid = r.declare_type(&pb, ty(kid)).unwrap();
    assert_eq!(kid.problems, []);
    let theirs = impl_json("pa::Algo", "pb::Kid").replace(r#""a""#, r#""kid""#);
    let doc = format!(r#"{{"$ir": 1, "namespace": "pb", "impls": [{theirs}]}}"#);
    assert_eq!(declare(&r, &doc), Vec::<String>::new());

    let impls = |r: &Registry| -> Vec<String> {
        let docs = r.snapshot();
        let all = declared(&docs).flat_map(|d| &d.impls);
        all.map(|i| format!("{} {}", i.r#trait, i.target)).collect()
    };
    // The tag value moves to another type.
    let token = r.save();
    let before = r.generation();
    let gone = r.withdraw("pkg_pa");
    assert_eq!(gone.len(), 1);
    assert!(r.generation() > before);
    assert_eq!(impls(&r), ["pa::Algo pb::Kid"]);
    let moved = package(&algo("Algo"), &impl_json("pa::Algo", "pa::B"));
    assert_eq!(declare(&r, &moved), Vec::<String>::new());
    r.reinstate("pkg_pa");
    assert_eq!(impls(&r), ["pa::Algo pb::Kid", "pa::Algo pa::B"]);
    // A failed load brings the declarations of version 1 back whole.
    r.restore(token).unwrap();
    assert_eq!(impls(&r), ["pa::Algo pa::A", "pa::Algo pb::Kid"]);

    // A trait of another name keeps the method, and the version lacks B: the
    // earlier trait and type return, and no impl of the package does.
    let token = r.save();
    r.withdraw("pkg_pa");
    let renamed = package(&algo("New"), "").replace(r#""B""#, r#""C""#);
    assert_eq!(declare(&r, &renamed), Vec::<String>::new());
    r.reinstate("pkg_pa");
    r.release(token).unwrap();
    assert_eq!(impls(&r), ["pa::Algo pb::Kid"]);
    let docs = r.snapshot();
    for t in ["pa::A", "pa::B", "pa::C", "pb::Kid"] {
        assert!(docs.find(&q(t)).is_some(), "{t}");
    }
    let traits = declared(&docs).flat_map(|d| &d.traits);
    assert_eq!(
        traits.map(|t| t.name.as_str()).collect::<Vec<_>>(),
        ["New", "Algo"]
    );
    assert!(docs.stale_types().is_empty());
}

#[test]
fn the_code_of_a_new_namespace_is_checked_without_the_earlier_methods() {
    let r = Registry::new();
    let first = package(&algo("Algo"), &impl_json("pa::Algo", "pa::A"));
    assert_eq!(declare(&r, &first), Vec::<String>::new());
    let traits = |r: &Registry| -> Vec<String> {
        let docs = r.snapshot();
        let all = declared(&docs).flat_map(|d| &d.traits);
        all.map(|t| t.name.to_string()).collect()
    };
    // The earlier trait would refuse the new one, which has its method.
    assert_eq!(r.set_aside("pkg_pa").len(), 1);
    assert!(r.snapshot().find(&q("pa::A")).is_some());
    assert_eq!(traits(&r), Vec::<String>::new());
    // Code that fails here leaves the types; the next code begins again.
    let new = package(&algo("Mid"), "");
    assert_eq!(declare(&r, &new), Vec::<String>::new());
    assert_eq!(r.set_aside("pkg_pa").len(), 0);
    let new = package(&algo("New"), &impl_json("pa::New", "pa::B"));
    assert_eq!(declare(&r, &new), Vec::<String>::new());
    // A registration that fails keeps what is aside; one that succeeds puts
    // back the traits that the new code lacks.
    let token = r.save();
    r.withdraw("pkg_pa");
    r.reinstate("pkg_pa");
    r.restore(token).unwrap();
    assert_eq!(traits(&r), ["New"]);
    let token = r.save();
    r.withdraw("pkg_pa");
    assert_eq!(declare(&r, &new), Vec::<String>::new());
    r.reinstate("pkg_pa");
    r.release(token).unwrap();
    assert_eq!(traits(&r), ["New", "Algo", "Mid"]);
}

/// R8's own declaration of the table type `Raven`, or one of another
/// description.
fn raven(description: Option<&str>) -> TypeDef {
    let docs = Registry::new().snapshot();
    let Some(TypeDef::Table(mut raven)) = docs.find(&q("R8::Raven")).cloned() else {
        panic!("a table type");
    };
    if let Some(d) = description {
        std::sync::Arc::make_mut(&mut raven).description = d.into();
    }
    TypeDef::Table(raven)
}

#[test]
fn every_registry_starts_with_the_namespace_of_r8() {
    let r = Registry::new();
    let docs = r.snapshot();
    let traits = [
        "Display",
        "Debug",
        "Shape",
        "PartialOrd",
        "Print",
        "Tabular",
        "Table",
        "From",
    ];
    for t in traits {
        assert!(docs.trait_of(&q(&format!("R8::{t}"))).is_some(), "{t}");
    }
    assert_eq!(r.owner("R8").as_deref(), Some("R8"));
    assert_eq!(r.check_namespaces(&["R8".into()]), Vec::new());
    // A saved state brings back the declarations and their owner.
    let token = r.save();
    r.declare_type(&ns(), ty(GOOD)).unwrap();
    r.restore(token).unwrap();
    assert!(r.snapshot().find(&q("R8::Raven")).is_some());
    assert_eq!(r.owner("R8").as_deref(), Some("R8"));
}

#[test]
fn the_declarations_of_r8_are_its_package_s_alone() {
    let r = Registry::new();
    let r8 = Name::new("R8").unwrap();
    let owned = |package: Option<&str>| RegistryError::NamespaceOwned {
        namespace: "R8".into(),
        owner: "R8".into(),
        package: package.map(str::to_string),
    };
    for (package, named) in [("demo", Some("demo")), ("", None)] {
        let e = r.declare_type_for(&r8, package, raven(None)).unwrap_err();
        assert_eq!(e, owned(named));
    }
    // The core alone declares the types, the traits, and the functions, for
    // every host: another declaration is refused to the package R8 too, and the
    // same one changes nothing.
    let g = r.generation();
    let same = r.declare_type_for(&r8, "R8", raven(None)).unwrap();
    assert!(!same.changed && same.problems.is_empty());
    let refused = |name: &str| RegistryError::OwnDeclaration {
        name: format!("R8::{name}"),
    };
    let other = raven(Some("Other."));
    let out = r.declare_type_for(&r8, "R8", other.clone());
    assert_eq!(out.unwrap_err(), refused("Raven"));
    let out = r.declare_type(&r8, other);
    assert_eq!(out.unwrap_err().code(), "internal");
    let docs = r.snapshot();
    let mut display = docs.trait_of(&q("R8::Display")).unwrap().clone();
    display.methods.pop();
    let out = r.declare_trait_for(&r8, "R8", display);
    assert_eq!(out.unwrap_err(), refused("Display"));
    let mut join = docs.function_of(&q("R8::join")).unwrap().clone();
    join.name = Name::new("join_again").unwrap();
    let out = r.declare_function_for(&r8, "R8", join);
    assert_eq!(out.unwrap_err(), refused("join_again"));
    // A record of R8's own declaration changes nothing, and one of another
    // is refused with the whole batch, whether the call checks it or not.
    let entry = |namespace: &Name, t: TypeDef| Entry {
        namespace: namespace.clone(),
        declaration: Declaration::Type(t),
    };
    for check in [true, false] {
        let same = r.declare_records(vec![entry(&r8, raven(None))], "", check);
        assert_eq!(same, Ok((false, Vec::new())));
        let batch = vec![entry(&ns(), ty(GOOD)), entry(&r8, raven(Some("Other.")))];
        assert_eq!(r.declare_records(batch, "", check), Err(owned(None)));
    }
    assert_eq!(r.generation(), g);
    assert!(r.snapshot().find(&q("ns::S")).is_none());
}

/// The records of a package declare into its own namespaces and into those that
/// no package owns; a copy of another package's declaration is skipped.
#[test]
fn the_records_of_a_package_skip_the_namespaces_of_another() {
    let entry = |namespace: &str| Entry {
        namespace: Name::new(namespace).unwrap(),
        declaration: Declaration::Type(ty(GOOD)),
    };
    for check in [true, false] {
        let r = Registry::new();
        assert_eq!(r.claim("theirs", "pkgA"), None);
        let batch = || vec![entry("theirs"), entry("mine"), entry("free")];
        let out = r.declare_records(batch(), "pkgB", check);
        assert_eq!(out, Ok((true, Vec::new())));
        let docs = r.snapshot();
        assert!(docs.find(&q("theirs::S")).is_none());
        assert!(docs.find(&q("mine::S")).is_some() && docs.find(&q("free::S")).is_some());
        // A type object's record declares what it reaches, whoever owns it.
        assert!(r.declare_records(batch(), "", check).is_ok());
    }
}

/// A step that calls nothing.
const ASK: &str = r#"{"kind": "question", "type": {"kind": "logical"}}"#;

/// A step that calls `pa::count` of the workflow's parameter.
const COUNT: &str = r#"{"kind": "call", "callee": {"kind": "function", "name": "pa::count"},
    "args": [{"name": "x", "value": {"kind": "source", "path": ["x"]}}]}"#;

/// The document of the namespace `pa` that holds `members`.
fn pa(members: &str) -> IrDocument {
    let text = format!(r#"{{"$ir": 1, "namespace": "pa", {members}}}"#);
    IrDocument::from_json(&text, &rtemis_r8::rules::NoLookup).unwrap()
}

/// The workflow `name` of the parameter `x`, whose one step has the value
/// `step`.
fn workflow(name: &str, step: &str) -> WorkflowDef {
    let doc = pa(&format!(
        r#""workflows": [{{"name": "{name}",
            "params": [{{"name": "x", "type": {{"kind": "double"}}}}],
            "steps": [{{"name": "a", "value": {step}}}]}}]"#
    ));
    doc.workflows.into_iter().next().unwrap()
}

/// The function `name` of the parameter `x`.
fn function(name: &str) -> FunctionDef {
    let doc = pa(&format!(
        r#""functions": [{{"name": "{name}", "version": 1, "params": ["x"],
            "return_type": {{"kind": "double"}}}}]"#
    ));
    doc.functions.into_iter().next().unwrap()
}

/// The step of a program holds what each step does: the refusal of a part that
/// no step holds, of a path that nothing gives, and of a field that a file does
/// not have, each at its place.
#[test]
fn the_programs_of_a_step_are_checked() {
    let r = Registry::new();
    let ns = Name::new("pa").unwrap();
    let step = |program: &str, path: &str, output: &str| {
        format!(
            r#"{{"kind": "program", "commands": [{{"program": "{program}",
                "args": [{{"kind": "source", "path": {path}}}]}}],
                "result": {{"kind": "written", "name": "{output}", "type": {{"kind": "file"}}}}}}"#
        )
    };
    let x = r#"["x"]"#;
    let argument = "/steps/0/value/commands/0/args/0/path";
    for (step, code, path) in [
        (
            step("./run.sh", x, "a.bam"),
            "workflow_program",
            "/steps/0/value/commands/0/program",
        ),
        (
            step("p", x, "out/a.bam"),
            "workflow_program",
            "/steps/0/value/result/name",
        ),
        (step("p", r#"["b"]"#, "a.bam"), "workflow_source", argument),
        (
            step("p", r#"["x", "y"]"#, "a.bam"),
            "workflow_source",
            argument,
        ),
    ] {
        let out = r.declare_workflow(&ns, workflow("w", &step)).unwrap();
        assert_eq!(codes(&out), [(code, path)]);
    }
    let out = r.declare_workflow(&ns, workflow("w", &step("p", x, "a.bam")));
    assert!(out.unwrap().problems.is_empty());
}

fn codes(out: &Outcome) -> Vec<(&str, &str)> {
    (out.problems.iter())
        .map(|p| (p.code, p.path.as_str()))
        .collect()
}

/// A workflow is declared where its steps call what the registry holds; one
/// with a problem leaves the registry as it was, with the workflow that it
/// would replace.
#[test]
fn a_workflow_is_checked_against_the_registry() {
    let r = Registry::new();
    let ns = Name::new("pa").unwrap();
    let out = r.declare_workflow(&ns, workflow("w", COUNT)).unwrap();
    assert_eq!(codes(&out), [("workflow_callee", "/steps/0/value/callee")]);
    let refusal = out.refusal(&rtemis_r8::problem::Neutral).unwrap();
    assert!(refusal.headline.contains("pa::w"), "{}", refusal.headline);
    assert!(r.snapshot().namespace(&ns).is_none());
    r.declare_function(&ns, function("count")).unwrap();
    let before = r.generation();
    let out = r.declare_workflow(&ns, workflow("w", COUNT)).unwrap();
    assert!(out.changed && out.problems.is_empty());
    assert!(r.generation() > before);
    assert!(
        !r.declare_workflow(&ns, workflow("w", COUNT))
            .unwrap()
            .changed
    );
    let later = COUNT.replace(r#"["x"]"#, r#"["b"]"#);
    let out = r.declare_workflow(&ns, workflow("w", &later)).unwrap();
    let path = "/steps/0/value/args/0/value";
    assert_eq!(codes(&out), [("workflow_source", path)]);
    let held = r.snapshot();
    let held = &held.namespace(&ns).unwrap().workflows;
    assert_eq!(held.len(), 1);
    assert_eq!(held[0].steps, workflow("w", COUNT).steps);
    // The parameters have the checks of a function's.
    let mut twice = workflow("v", ASK);
    twice.params.push(twice.params[0].clone());
    let out = r.declare_workflow(&ns, twice).unwrap();
    assert_eq!(out.problems[0].path, "/params/1");
    // Another package's namespace.
    r.claim("pb", "pkg_pb");
    let pb = Name::new("pb").unwrap();
    let out = r.declare_workflow_for(&pb, "pkg_pa", workflow("w", ASK));
    assert!(matches!(out, Err(RegistryError::NamespaceOwned { .. })));
}

/// The records of a batch declare a workflow after the functions that its
/// steps call, in whatever order they come.
#[test]
fn a_batch_declares_its_workflows_last() {
    let r = Registry::new();
    let of = |declaration| Entry {
        namespace: Name::new("pa").unwrap(),
        declaration,
    };
    let entries = || {
        vec![
            of(Declaration::Workflow(workflow("w", COUNT))),
            of(Declaration::Function(function("count"))),
        ]
    };
    assert_eq!(r.declare_records(entries(), "", true), Ok((true, vec![])));
    let alone = vec![of(Declaration::Workflow(workflow(
        "v",
        &COUNT.replace("count", "gone"),
    )))];
    let (changed, problems) = r.declare_records(alone, "", true).unwrap();
    assert!(!changed);
    assert_eq!(problems[0].name, "pa::v");
    assert_eq!(problems[0].problem.code, "workflow_callee");
}

/// The provider of each declaration that `pa::w` reaches, `host` and package.
fn providers(r: &Registry) -> Vec<(String, String, Option<String>)> {
    let docs = r.snapshot();
    let w = &docs.namespace(&Name::new("pa").unwrap()).unwrap().workflows[0];
    (w.reached.iter())
        .map(|x| {
            let p = &x.provider;
            let package = p.package.as_deref().map(str::to_string);
            (x.name.to_string(), p.host.to_string(), package)
        })
        .collect()
}

/// The registry states who provides what a workflow reaches: its host, and the
/// package that owns the namespace, none for a session's own.
#[test]
fn a_workflow_states_who_provides_what_it_reaches() {
    let ns = Name::new("pa").unwrap();
    let entry = |host: &str, package: Option<&str>| {
        let package = package.map(str::to_string);
        vec![("pa::count".to_string(), host.to_string(), package)]
    };
    let r = Registry::new();
    r.declare_function(&ns, function("count")).unwrap();
    r.declare_workflow(&ns, workflow("w", COUNT)).unwrap();
    assert_eq!(providers(&r), entry("rust", None));
    let r = Registry::with_host(Name::new("r").unwrap());
    r.declare_function_for(&ns, "pkg_pa", function("count"))
        .unwrap();
    r.declare_workflow_for(&ns, "pkg_pa", workflow("w", COUNT))
        .unwrap();
    assert_eq!(providers(&r), entry("r", Some("pkg_pa")));
}

/// The second check of `w` for an object of the workflow that `r` holds.
fn rechecked(r: &Registry, w: &QualifiedName) -> Recheck {
    let docs = r.snapshot();
    let held = &docs.namespace(&w.namespace).unwrap().workflows;
    let held = held.iter().find(|d| d.name == w.name).unwrap();
    let copy = workflow_digest(held);
    r.recheck_workflow(w, &copy).unwrap().unwrap()
}

fn named(changed: &[Reached]) -> Vec<QualifiedName> {
    changed.iter().map(|r| r.name.clone()).collect()
}

/// The object of a workflow is used while the registry holds another of the
/// name. An equal declaration is the same workflow, also after what it reaches
/// changed or under another description.
#[test]
fn a_copy_of_another_workflow_of_the_name_is_told_apart() {
    let r = Registry::new();
    let ns = Name::new("pa").unwrap();
    let w = q("pa::w");
    r.declare_function(&ns, function("count")).unwrap();
    r.declare_workflow(&ns, workflow("w", COUNT)).unwrap();
    let copy = workflow_digest(&workflow("w", COUNT));
    let used = |copy: &Digest| r.recheck_workflow(&w, copy).unwrap().unwrap();
    assert!(matches!(used(&copy), Recheck::Same));

    let mut raised = function("count");
    raised.version = 2;
    r.declare_function(&ns, raised).unwrap();
    assert!(matches!(used(&copy), Recheck::Changed(_)));
    r.declare_workflow(&ns, workflow("w", COUNT)).unwrap();
    assert!(matches!(used(&copy), Recheck::Same));

    let mut other = workflow("w", COUNT);
    other.description = "another".into();
    r.declare_workflow(&ns, other.clone()).unwrap();
    assert!(!matches!(used(&copy), Recheck::Another));
    other.steps[0].name = Name::new("other").unwrap();
    r.declare_workflow(&ns, other).unwrap();
    assert!(matches!(used(&copy), Recheck::Another));
}

/// The second check compares the types again: a parameter that takes a text in
/// place of a number is refused where a step gives it a number.
#[test]
fn a_parameter_of_another_type_is_refused_by_the_second_check() {
    let r = Registry::new();
    let ns = Name::new("pa").unwrap();
    let count = |ty: &str| {
        let mut f = pa(&format!(
            r#""functions": [{{"name": "count", "version": 1,
                "params": [{{"name": "x", "type": {{"kind": "{ty}"}}}}],
                "return_type": {{"kind": "double"}}}}]"#
        ));
        f.functions.remove(0)
    };
    let mut w = workflow("w", COUNT);
    w.params = count("double").params;
    r.declare_function(&ns, count("double")).unwrap();
    r.declare_workflow(&ns, w).unwrap();
    assert!(matches!(rechecked(&r, &q("pa::w")), Recheck::Same));
    r.declare_function(&ns, count("character")).unwrap();
    let Recheck::Refused(refused) = rechecked(&r, &q("pa::w")) else {
        panic!("the step gives a number to a parameter that takes a text");
    };
    assert_eq!(refused.changed, [q("pa::count")]);
    assert_eq!(refused.problems[0].code, "workflow_type_mismatch");
}

/// The second check of a workflow: nothing where what it reaches is the same,
/// its new hash and the names of what changed where its steps fit, and its
/// refusal where they do not, with the workflow left to print.
#[test]
fn a_workflow_is_checked_again_after_what_it_reaches_changed() {
    let r = Registry::new();
    let ns = Name::new("pa").unwrap();
    let w = q("pa::w");
    assert!(r.recheck_workflow(&w, &Digest::of(b"")).unwrap().is_none());
    let count = |param: &str| {
        let mut f = pa(&format!(
            r#""functions": [{{"name": "count", "version": 1,
                "params": [{{"name": "{param}", "type": {{"kind": "double"}}}}],
                "return_type": {{"kind": "double"}}}}]"#
        ));
        f.functions.remove(0)
    };
    let hash = || {
        let docs = r.snapshot();
        workflow_hash(&docs.namespace(&ns).unwrap().workflows[0])
    };
    r.declare_function(&ns, function("count")).unwrap();
    r.declare_workflow(&ns, workflow("w", COUNT)).unwrap();
    let (first, generation) = (hash(), r.generation());
    let again = || rechecked(&r, &w);
    assert!(matches!(again(), Recheck::Same));
    assert_eq!(r.generation(), generation);

    r.declare_function(&ns, count("x")).unwrap();
    assert_eq!(hash(), first);
    let Recheck::Changed(names) = again() else {
        panic!("the workflow fits the function");
    };
    assert_eq!(named(&names), [q("pa::count")]);
    let second = hash();
    assert_ne!(second, first);
    assert!(matches!(again(), Recheck::Same));

    r.declare_function(&ns, count("y")).unwrap();
    for _ in 0..2 {
        let found = again();
        let Recheck::Refused(refused) = found else {
            panic!("the function has no parameter `x`: {found:?}");
        };
        assert_eq!(refused.changed, [q("pa::count")]);
        assert_eq!(refused.problems[0].code, "workflow_argument");
        let d = refused.refusal(&rtemis_r8::problem::Neutral).unwrap();
        assert_eq!(d.code, "workflow_changed");
        assert_eq!(
            d.headline,
            "The workflow `pa::w` does not fit the current declaration of `pa::count`, which changed after the workflow was declared:"
        );
        let detail = d.detail.unwrap();
        let lines: Vec<&str> = detail.lines().collect();
        assert_eq!(lines.len(), 2);
        assert!(lines[0].starts_with("- in step `a`, `x` is not a parameter"));
        assert_eq!(lines[1], "Declare the workflow again with steps that fit.");
        assert_eq!(hash(), second);
    }
}

/// A package's records are put without a check, with the digests that they
/// hold, and the second check names each declaration that changed since, in the
/// order of the hash, one that is gone among them.
#[test]
fn a_loaded_workflow_is_checked_at_its_first_use() {
    let ns = Name::new("pa").unwrap();
    let built = Registry::new();
    let two = |f: &str| COUNT.replace("count", f);
    let mut def = workflow("w", &two("b"));
    let first = workflow("w", &two("a")).steps.remove(0);
    def.steps.insert(0, first);
    def.steps[1].name = Name::new("c").unwrap();
    for f in ["b", "a"] {
        built.declare_function(&ns, function(f)).unwrap();
    }
    assert!(built.declare_workflow(&ns, def).unwrap().changed);
    let bytes = built.workflow_record(&q("pa::w")).unwrap();
    let load = |keep: fn(&Declaration) -> bool, others: &[&str]| {
        let r = Registry::new();
        let mut entries = record::decode(&bytes).unwrap();
        entries.retain(|e| keep(&e.declaration));
        r.declare_records(entries, "", false).unwrap();
        for f in others {
            let mut f = function(f);
            f.version = 2;
            r.declare_function(&ns, f).unwrap();
        }
        rechecked(&r, &q("pa::w"))
    };
    assert!(matches!(load(|_| true, &[]), Recheck::Same));
    assert_eq!(
        built.workflow_packages(&q("pa::none"), &Digest::of(b"")),
        None
    );
    let Recheck::Changed(names) = load(|_| true, &["b", "a"]) else {
        panic!("the steps fit");
    };
    assert_eq!(named(&names), [q("pa::a"), q("pa::b")]);
    let gone = |d: &Declaration| matches!(d, Declaration::Workflow(_));
    let Recheck::Refused(refused) = load(gone, &["b"]) else {
        panic!("`pa::a` is gone");
    };
    assert_eq!(refused.changed, [q("pa::a"), q("pa::b")]);
    assert_eq!(refused.problems[0].code, "workflow_callee");
}

/// A workflow names the packages of the declarations that the registry lacks,
/// each once, so that a host loads them before the second check, and none for a
/// session's own.
#[test]
fn a_workflow_names_the_packages_that_a_host_has_to_load() {
    let ns = Name::new("pa").unwrap();
    let built = Registry::new();
    let count = function("count");
    built
        .declare_function_for(&ns, "pkga", count.clone())
        .unwrap();
    let other = Name::new("pb").unwrap();
    let steps = workflow("w", COUNT);
    let outcome = built.declare_workflow_for(&other, "pkgb", steps).unwrap();
    assert!(outcome.changed, "{:?}", outcome.problems);
    let w = q("pb::w");
    let copy = workflow_digest(&workflow("w", COUNT));
    assert_eq!(built.workflow_packages(&w, &copy), Some(Vec::new()));

    let loaded = Registry::new();
    let entries = record::decode(&built.workflow_record(&w).unwrap()).unwrap();
    loaded.declare_records(entries, "pkgb", false).unwrap();
    let lacking = Some(vec![("pkga".to_string(), q("pa::count"))]);
    assert_eq!(loaded.workflow_packages(&w, &copy), lacking);
    // Another copy is refused, so that nothing loads for it.
    let another = loaded.workflow_packages(&w, &Digest::of(b""));
    assert_eq!(another, Some(Vec::new()));
    loaded.declare_function_for(&ns, "pkga", count).unwrap();
    assert_eq!(loaded.workflow_packages(&w, &copy), Some(Vec::new()));
}

/// The record of another session's workflow declares what this session lacks,
/// leaves what it holds, and keeps the digests of the workflow, so that the
/// second check names what differs.
#[test]
fn the_record_of_another_session_replaces_no_declaration() {
    let ns = Name::new("pa").unwrap();
    let built = Registry::new();
    built.declare_function(&ns, function("count")).unwrap();
    built.declare_workflow(&ns, workflow("w", COUNT)).unwrap();
    let bytes = built.workflow_record(&q("pa::w")).unwrap();
    let entries = || record::decode(&bytes).unwrap();
    let again = |r: &Registry| rechecked(r, &q("pa::w"));

    let empty = Registry::new();
    let (changed, problems) = empty.declare_workflow_record(entries()).unwrap();
    assert!(changed && problems.is_empty());
    assert!(matches!(again(&empty), Recheck::Same));
    assert!(!empty.declare_workflow_record(entries()).unwrap().0);

    let other = Registry::new();
    let mut raised = function("count");
    raised.version = 2;
    other.declare_function(&ns, raised.clone()).unwrap();
    assert!(other.declare_workflow_record(entries()).unwrap().0);
    let docs = other.snapshot();
    assert_eq!(docs.namespace(&ns).unwrap().functions, [raised]);
    let Recheck::Changed(names) = again(&other) else {
        panic!("the steps fit");
    };
    assert_eq!(named(&names), [q("pa::count")]);
}

/// The record of a session's workflow holds the session's own declarations
/// that it reaches, each before what names it, and leaves out a package's, so
/// that another session declares it whole.
#[test]
fn the_record_of_a_workflow_holds_the_sessions_own_declarations() {
    let ns = Name::new("pa").unwrap();
    let r = Registry::new();
    let doc = pa(r#""types": [
            {"kind": "struct", "name": "Inner", "version": 1, "fields": []},
            {"kind": "struct", "name": "T", "version": 1,
             "fields": [{"name": "i", "type": {"kind": "named", "name": "pa::Inner"}}]},
            {"kind": "struct", "name": "Unread", "version": 1, "fields": []}],
        "traits": [
            {"name": "Super", "methods": [{"name": "s", "params": ["x"]}]},
            {"name": "Tr", "supertraits": ["pa::Super"],
             "methods": [{"name": "m", "params": ["x"], "return_type": {"kind": "double"}}]}],
        "functions": [
            {"name": "count", "version": 1, "params": ["x"],
             "return_type": {"kind": "named", "name": "pa::T"}}]"#);
    for t in doc.types {
        assert!(r.declare_type(&ns, t).unwrap().changed);
    }
    for t in doc.traits {
        assert!(r.declare_trait(&ns, t).unwrap().changed);
    }
    for f in doc.functions {
        assert!(r.declare_function(&ns, f).unwrap().changed);
    }
    let other = Name::new("pb").unwrap();
    r.declare_function_for(&other, "pkg_pb", function("theirs"))
        .unwrap();
    let mut w = workflow("w", COUNT);
    for (name, callee) in [
        ("b", COUNT.replace("pa::count", "pb::theirs")),
        (
            "c",
            COUNT.replace(
                r#""function", "name": "pa::count""#,
                r#""generic", "name": "pa::m""#,
            ),
        ),
    ] {
        let mut step = workflow("w", &callee).steps.remove(0);
        step.name = Name::new(name).unwrap();
        w.steps.push(step);
    }
    let out = r.declare_workflow(&ns, w).unwrap();
    assert!(out.changed, "{:?}", out.problems);
    let bytes = r.workflow_record(&q("pa::w")).unwrap();
    let entries = record::decode(&bytes).unwrap();
    let names: Vec<_> = (entries.iter())
        .map(|e| e.declaration.name().unwrap().to_string())
        .collect();
    assert_eq!(names, ["Inner", "T", "Super", "Tr", "count", "w"]);
    let another = Registry::new();
    another
        .declare_function_for(&other, "pkg_pb", function("theirs"))
        .unwrap();
    assert_eq!(
        another.declare_records(entries, "", true),
        Ok((true, vec![]))
    );
    let again = rechecked(&another, &q("pa::w"));
    assert!(matches!(again, Recheck::Same));
    assert_eq!(another.workflow_record(&q("pa::w")).unwrap(), bytes);
    assert!(r.workflow_record(&q("pa::count")).is_none());
}

/// The record holds the session's traits that a type names by `type_dyn()`,
/// with their supertraits and what they name, and a registry that holds
/// nothing else declares it. R8's own declarations have one provider, whichever
/// host the registry is of.
#[test]
fn the_record_of_a_workflow_holds_the_traits_of_its_types() {
    let ns = Name::new("pa").unwrap();
    let r = Registry::with_host(Name::new("python").unwrap());
    let doc = pa(r#""types": [
            {"kind": "struct", "name": "Of", "version": 1, "fields": []}],
        "traits": [
            {"name": "Super", "methods": [{"name": "s", "params": ["x"]}]},
            {"name": "Shape", "supertraits": ["pa::Super"],
             "methods": [{"name": "m", "params": ["x", {"name": "y",
                "type": {"kind": "named", "name": "pa::Of"}}]}]}],
        "functions": [
            {"name": "count", "version": 1, "params": ["x",
                {"name": "all", "type": {"kind": "option", "inner": {"kind": "vec",
                    "element": {"kind": "dyn", "trait": "pa::Shape"}}},
                 "default": null, "description": "All of them."},
                {"name": "one", "type": {"kind": "option",
                    "inner": {"kind": "dyn", "trait": "R8::Table"}}, "default": null}],
             "return_type": {"kind": "double"}}]"#);
    for t in doc.types {
        assert!(r.declare_type(&ns, t).unwrap().changed);
    }
    for t in doc.traits {
        assert!(r.declare_trait(&ns, t).unwrap().changed);
    }
    for f in doc.functions {
        let out = r.declare_function(&ns, f).unwrap();
        assert!(out.changed, "{:?}", out.problems);
    }
    let out = r.declare_workflow(&ns, workflow("w", COUNT)).unwrap();
    assert!(out.changed, "{:?}", out.problems);
    let session = |name: &str| (name.to_string(), "python".to_string(), None);
    let held = providers(&r);
    for name in ["pa::Of", "pa::count", "pa::Shape", "pa::Super"] {
        assert!(held.contains(&session(name)), "{name} of {held:?}");
    }
    let own = ("r8".to_string(), Some("R8".to_string()));
    let table = held.iter().find(|p| p.0 == "R8::Table").unwrap();
    assert_eq!((table.1.clone(), table.2.clone()), own);

    let bytes = r.workflow_record(&q("pa::w")).unwrap();
    let entries = record::decode(&bytes).unwrap();
    let names: Vec<_> = (entries.iter())
        .map(|e| e.declaration.name().unwrap().to_string())
        .collect();
    assert_eq!(names, ["Of", "Super", "Shape", "count", "w"]);
    let another = Registry::new();
    assert_eq!(
        another.declare_records(entries, "", true),
        Ok((true, vec![]))
    );
}

/// A workflow shares its name with no function, type, trait, or generic of its
/// namespace, whichever is declared first.
#[test]
fn a_name_is_of_a_workflow_or_of_another_declaration() {
    let ns = Name::new("pa").unwrap();
    let struct_of = || {
        pa(r#""types": [{"kind": "struct", "name": "w", "version": 1, "fields": []}]"#)
            .types
            .remove(0)
    };
    let trait_of = |name: &str, method: &str| {
        pa(&format!(
            r#""traits": [{{"name": "{name}", "methods": [{{"name": "{method}", "params": ["x"]}}]}}]"#
        ))
        .traits
        .remove(0)
    };
    type Declare<'a> = Box<dyn Fn(&Registry) -> Outcome + 'a>;
    let others: [(&str, Declare<'_>); 4] = [
        (
            "duplicate_function",
            Box::new(|r| r.declare_function(&ns, function("w")).unwrap()),
        ),
        (
            "duplicate_type",
            Box::new(|r| r.declare_type_for(&ns, "", struct_of()).unwrap()),
        ),
        (
            "duplicate_type",
            Box::new(|r| r.declare_trait(&ns, trait_of("w", "m")).unwrap()),
        ),
        (
            "duplicate_function",
            Box::new(|r| r.declare_trait(&ns, trait_of("T", "w")).unwrap()),
        ),
    ];
    for (i, (code, declare)) in others.iter().enumerate() {
        let r = Registry::new();
        assert!(r.declare_workflow(&ns, workflow("w", ASK)).unwrap().changed);
        let out = declare(&r);
        assert_eq!(out.problems.first().map(|p| p.code), Some(*code), "{i}");
        let r = Registry::new();
        assert!(declare(&r).changed, "{i}");
        let out = r.declare_workflow(&ns, workflow("w", ASK)).unwrap();
        assert_eq!(codes(&out), [("duplicate_function", "/name")], "{i}");
    }
    let r = Registry::new();
    r.declare_function(&ns, function("w")).unwrap();
    let out = r.declare_trait(&ns, trait_of("T", "w")).unwrap();
    assert_eq!(codes(&out), [("duplicate_function", "/methods/0/name")]);
}

/// A workflow is held, replaced by one of its name, set aside, and put back
/// beside the functions of its package, and R8's own namespace takes none.
#[test]
fn a_workflow_is_registered_by_its_name() {
    let r = Registry::new();
    let of = |ns: &str, name: &str, description: &str| Entry {
        namespace: Name::new(ns).unwrap(),
        declaration: Declaration::Workflow(WorkflowDef {
            description: description.into(),
            ..workflow(name, ASK)
        }),
    };
    assert_eq!(r.claim("pa", "pkg_pa"), None);
    let put = |ns: &str, name: &str, description: &str| {
        let package = if ns == "pa" { "pkg_pa" } else { "" };
        let (changed, problems) =
            r.declare_records(vec![of(ns, name, description)], package, true)?;
        assert!(problems.is_empty());
        Ok::<bool, RegistryError>(changed)
    };
    let held = || -> Vec<(String, String)> {
        let docs = r.snapshot();
        let all = declared(&docs).flat_map(|d| &d.workflows);
        all.map(|w| (w.name.to_string(), w.description.clone()))
            .collect()
    };
    let pair = |a: &str, b: &str| (a.to_string(), b.to_string());
    assert!(put("pa", "clean", "One.").unwrap());
    assert!(!put("pa", "clean", "One.").unwrap());
    assert!(put("pa", "clean", "Two.").unwrap());
    assert_eq!(held(), [pair("clean", "Two.")]);
    r.set_aside("pkg_pa");
    assert_eq!(held(), []);
    assert!(put("pa", "report", "").unwrap());
    r.reinstate("pkg_pa");
    assert_eq!(held(), [pair("report", ""), pair("clean", "Two.")]);
    assert!(put("R8", "clean", "").is_err());
}
