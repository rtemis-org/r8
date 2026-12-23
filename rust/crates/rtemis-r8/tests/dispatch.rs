//! Multiple dispatch in the registry: coherence across namespaces, the
//! orphan rule at declaration, ambiguity at the namespace check, and the
//! resolution of the next impl.
//! spec: R8/class-system#multiple-dispatch

mod common;

use rtemis_r8::ir::dispatch::{Arg, ObjectClass, ambiguities, impls_by_namespace};
use rtemis_r8::ir::{ImplDef, ImplKey, TraitDef, TypeDef};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::registry::Registry;
use rtemis_r8::resolution::{Conversion, DispatchRefusal, MethodProvider, StaleType};
use rtemis_r8::rules::{DocumentSet, TypeLookup};
use serde_json::json;

fn name(s: &str) -> Name {
    Name::new(s).unwrap()
}

fn q(s: &str) -> QualifiedName {
    QualifiedName::parse(s).unwrap()
}

fn struct_of(name: &str, own: &str, parent: Option<(&str, &[&str])>) -> TypeDef {
    let mut fields = Vec::new();
    if let Some((p, inherited)) = parent {
        for f in inherited {
            fields.push(json!({"name": f, "type": {"kind": "double"}, "inherited_from": p}));
        }
    }
    fields.push(json!({"name": own, "type": {"kind": "double"}}));
    let mut s = json!({"kind": "struct", "name": name, "version": 1, "fields": fields});
    if let Some((p, _)) = parent {
        s["extends"] = json!(p);
    }
    common::from_value(s, &rtemis_r8::rules::NoLookup).unwrap()
}

fn combine() -> TraitDef {
    common::from_value(
        json!({"name": "Combine", "methods": [{"name": "combine",
        "params": [{"name": "x", "dispatch": true}, {"name": "y", "dispatch": true}]}]}),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap()
}

fn imp(target: &str, other: &str) -> ImplDef {
    let pos = |s: &str| {
        if s == "any" {
            json!({"kind": "any"})
        } else if let Some(class) = s.strip_prefix("class:") {
            // `class:<package>/<class>`, or `class:<class>` with no package.
            let (package, class) = class.split_once('/').unwrap_or(("", class));
            json!({"kind": "host_class", "host": "r", "package": package,
                "class": class, "system": "s3"})
        } else {
            json!({"kind": "named", "name": s})
        }
    };
    common::from_value(
        json!({"trait": "core::Combine", "target": pos(target),
        "type_args": [pos(other)], "methods": ["combine"]}),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap()
}

/// `core` declares A <- A1, B <- B1, and the trait `Combine`; `pa` and `pb`
/// each declare a child of `core::A` and `core::B`.
fn registry() -> Registry {
    let r = Registry::new();
    let core = name("core");
    for t in [
        struct_of("A", "a", None),
        struct_of("A1", "a1", Some(("core::A", &["a"]))),
        struct_of("B", "b", None),
        struct_of("B1", "b1", Some(("core::B", &["b"]))),
    ] {
        assert!(r.declare_type(&core, t).unwrap().problems.is_empty());
    }
    assert!(
        r.declare_trait(&core, combine())
            .unwrap()
            .problems
            .is_empty()
    );
    r.declare_type(
        &name("pa"),
        struct_of("A3", "a3", Some(("core::A", &["a"]))),
    )
    .unwrap();
    r.declare_type(
        &name("pb"),
        struct_of("B3", "b3", Some(("core::B", &["b"]))),
    )
    .unwrap();
    r
}

/// The impls that a call of `combine()` of the trait `tr` with `args` selects
/// or, with `running`, that follow it: one, none, or the two between which the
/// call does not decide.
fn selected(r: &Registry, tr: &str, args: &[Arg], running: Option<&ImplDef>) -> Vec<ImplKey> {
    let (docs, tr) = (r.snapshot(), q(tr));
    let provider = match running {
        None => docs.resolve(&tr, "combine", args).map(|m| Some(m.provider)),
        Some(i) => docs.next_impl(&tr, "combine", &MethodProvider::Impl(i.into()), args),
    };
    match provider {
        Ok(Some(MethodProvider::Impl(k))) => vec![k],
        Ok(None) | Err(DispatchRefusal::MethodMissing { omitted: false }) => vec![],
        Err(DispatchRefusal::Ambiguous(a)) => vec![a.first, a.second],
        other => panic!("{other:?}"),
    }
}

fn keys(impls: &[&ImplDef]) -> Vec<ImplKey> {
    impls.iter().map(|i| ImplKey::from(*i)).collect()
}

fn codes(out: &rtemis_r8::registry::Outcome) -> Vec<&'static str> {
    out.problems.iter().map(|e| e.code).collect()
}

#[test]
fn an_impl_of_one_tuple_in_two_namespaces_is_refused() {
    let r = registry();
    let first = r
        .declare_impl(&name("pa"), imp("pa::A3", "core::B"))
        .unwrap();
    assert!(codes(&first).is_empty(), "{:?}", first.problems);
    // The trait's namespace declares the same tuple.
    let err = r.declare_impl(&name("core"), imp("pa::A3", "core::B"));
    let out = err.unwrap();
    assert_eq!(codes(&out), ["duplicate_impl"]);
    assert!(
        out.problems[0]
            .message_in(&rtemis_r8::problem::Neutral)
            .contains("`pa`")
    );
    // The same namespace replaces its own impl.
    let again = r
        .declare_impl(&name("pa"), imp("pa::A3", "core::B"))
        .unwrap();
    assert!(codes(&again).is_empty());
}

#[test]
fn the_orphan_rule_applies_to_every_position() {
    let r = registry();
    // `pb`'s own type after a type: allowed.
    let ok = r
        .declare_impl(&name("pb"), imp("core::A", "pb::B3"))
        .unwrap();
    assert!(codes(&ok).is_empty(), "{:?}", ok.problems);
    // `pb`'s own type after any: refused.
    let out = r.declare_impl(&name("pb"), imp("any", "pb::B3")).unwrap();
    assert_eq!(codes(&out), ["impl_orphan"]);
    // No type of `pa`: refused.
    let out = r
        .declare_impl(&name("pa"), imp("core::A1", "core::B1"))
        .unwrap();
    assert_eq!(codes(&out), ["impl_orphan"]);
    // A refused impl leaves the registry as it was.
    let docs = r.snapshot();
    assert_eq!(impls_by_namespace(&docs, &q("core::Combine")).len(), 1);
}

#[test]
fn a_host_class_of_the_declaring_package_is_its_own() {
    let r = registry();
    // A class whose package is the declaring namespace counts as its own.
    let ok = r
        .declare_impl(&name("pa"), imp("class:pa/frame", "core::B"))
        .unwrap();
    assert!(codes(&ok).is_empty(), "{:?}", ok.problems);
    // A class of another package, or of none, is the trait's namespace's to
    // implement.
    for target in ["class:pb/table", "class:data.frame"] {
        let out = r.declare_impl(&name("pa"), imp(target, "core::B")).unwrap();
        assert_eq!(codes(&out), ["impl_orphan"], "{target}");
    }
    let ok = r
        .declare_impl(&name("core"), imp("class:data.frame", "core::B"))
        .unwrap();
    assert!(codes(&ok).is_empty(), "{:?}", ok.problems);
    // A host class before the declaring namespace's own type.
    let ok = r
        .declare_impl(&name("pb"), imp("class:data.frame", "pb::B3"))
        .unwrap();
    assert!(codes(&ok).is_empty(), "{:?}", ok.problems);
}

#[test]
fn the_namespace_check_reports_ambiguity_with_imports_only() {
    let r = registry();
    r.declare_impl(&name("core"), imp("core::A", "core::B1"))
        .unwrap();
    r.declare_impl(&name("pa"), imp("pa::A3", "core::B"))
        .unwrap();
    r.declare_impl(&name("pb"), imp("core::A", "pb::B3"))
        .unwrap();
    let ambiguous = |ns: &str, imports: &[&str]| -> Vec<String> {
        let imports: Vec<String> = imports.iter().map(ToString::to_string).collect();
        let mut out: Vec<String> = r
            .check_namespaces_with(&[ns.to_string()], &imports)
            .into_iter()
            .filter(|(_, e)| e.code == "dispatch_ambiguous")
            .map(|(n, _)| n)
            .collect();
        out.sort();
        out
    };
    // `pa` imports `core`: (pa::A3, core::B) against (core::A, core::B1).
    assert_eq!(ambiguous("pa", &["core"]), ["pa"]);
    // Without its imports, `pa` alone holds no pair.
    assert!(ambiguous("pa", &[]).is_empty());
    // `pa` and `pb` are unrelated: their pair waits for the call.
    assert!(ambiguous("pb", &[]).is_empty());
    // The meet, declared by `pa`, disambiguates the pair with `core`.
    r.declare_impl(&name("pa"), imp("pa::A3", "core::B1"))
        .unwrap();
    assert!(ambiguous("pa", &["core"]).is_empty());
}

#[test]
fn the_namespace_check_reports_each_ambiguity_once() {
    let r = registry();
    // A pair of one namespace that also declares the trait, which the
    // document's own check reports too.
    for (t, o) in [("core::A", "core::B1"), ("core::A1", "core::B")] {
        r.declare_impl(&name("core"), imp(t, o)).unwrap();
    }
    let found: Vec<String> = r
        .check_namespaces(&["core".to_string()])
        .into_iter()
        .map(|(_, e)| format!("{} {}", e.code, e.path))
        .collect();
    assert_eq!(found, ["dispatch_ambiguous /impls/0"]);
}

#[test]
fn the_next_impl_is_the_unique_less_specific_one() {
    let r = registry();
    let [ab, a1b, ab1, a1b1] = [
        imp("core::A", "core::B"),
        imp("core::A1", "core::B"),
        imp("core::A", "core::B1"),
        imp("core::A1", "core::B1"),
    ];
    for i in [&ab, &a1b, &ab1, &a1b1] {
        let out = r.declare_impl(&name("core"), i.clone()).unwrap();
        assert!(codes(&out).is_empty(), "{:?}", out.problems);
    }
    let args = [Arg::Type(q("core::A1")), Arg::Type(q("core::B1"))];
    let after = |running: Option<&ImplDef>| selected(&r, "core::Combine", &args, running);
    assert_eq!(after(None), keys(&[&a1b1]));
    // From the meet, both (A1, B) and (A, B1) are next.
    assert_eq!(after(Some(&a1b1)), keys(&[&a1b, &ab1]));
    // From (A1, B), the next is (A, B), then none: the trait's default
    // implementation.
    assert_eq!(after(Some(&a1b)), keys(&[&ab]));
    assert_eq!(after(Some(&ab)), []);
}

#[test]
fn an_impl_for_a_raven_applies_to_every_table_after_its_own() {
    let table = |name: &str| -> TypeDef {
        common::from_value(
            json!({"kind": "table", "name": name, "version": 1,
            "open": true, "columns": []}),
            &rtemis_r8::rules::NoLookup,
        )
        .unwrap()
    };
    let r = Registry::new();
    let r8 = name("R8");
    assert!(
        r.declare_type(&r8, table("Raven"))
            .unwrap()
            .problems
            .is_empty()
    );
    assert!(r.declare_trait(&r8, combine()).unwrap().problems.is_empty());
    assert!(
        r.declare_type(&name("pa"), table("Visits"))
            .unwrap()
            .problems
            .is_empty()
    );
    let impl_of = |target: &str| -> ImplDef {
        common::from_value(
            json!({"trait": "R8::Combine",
            "target": {"kind": "named", "name": target}, "type_args": [{"kind": "any"}],
            "methods": ["combine"]}),
            &rtemis_r8::rules::NoLookup,
        )
        .unwrap()
    };
    let (raven, visits) = (impl_of("R8::Raven"), impl_of("pa::Visits"));
    assert!(codes(&r.declare_impl(&r8, raven.clone()).unwrap()).is_empty());
    let call = |t: &str| selected(&r, "R8::Combine", &[Arg::Type(q(t)), Arg::Other], None);
    // A table of another type is a raven.
    assert_eq!(call("pa::Visits"), keys(&[&raven]));
    assert_eq!(call("R8::Raven"), keys(&[&raven]));
    // The table's own impl comes first.
    assert!(codes(&r.declare_impl(&name("pa"), visits.clone()).unwrap()).is_empty());
    assert_eq!(call("pa::Visits"), keys(&[&visits]));
}

#[test]
fn a_table_implements_a_trait_of_one_position_through_its_raven() {
    let table = |name: &str| -> TypeDef {
        common::from_value(
            json!({"kind": "table", "name": name, "version": 1,
            "open": true, "columns": []}),
            &rtemis_r8::rules::NoLookup,
        )
        .unwrap()
    };
    let r = Registry::new();
    let r8 = name("R8");
    assert!(
        r.declare_type(&r8, table("Raven"))
            .unwrap()
            .problems
            .is_empty()
    );
    let tabular: TraitDef = common::from_value(
        json!({"name": "Tabular", "methods": [
        {"name": "columns", "params": ["x"]}]}),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    let declared = r.declare_trait(&r8, tabular).unwrap();
    assert!(declared.problems.is_empty(), "{:?}", declared.problems);
    for t in [table("Visits"), struct_of("Point", "x", None)] {
        assert!(r.declare_type(&name("pa"), t).unwrap().problems.is_empty());
    }
    let impl_of = |target: &str| -> ImplDef {
        common::from_value(
            json!({"trait": "R8::Tabular",
            "target": {"kind": "named", "name": target}, "methods": []}),
            &rtemis_r8::rules::NoLookup,
        )
        .unwrap()
    };
    assert!(codes(&r.declare_impl(&r8, impl_of("R8::Raven")).unwrap()).is_empty());
    let docs = r.snapshot();
    let tr = q("R8::Tabular");
    // A field of `dyn(R8::Tabular)` admits a table of any type, as dispatch
    // does, and a struct alone through an impl of its own.
    assert_eq!(docs.implements(&tr, &q("R8::Raven")), Some(q("R8::Raven")));
    assert_eq!(docs.implements(&tr, &q("pa::Visits")), Some(q("R8::Raven")));
    assert_eq!(docs.implements(&tr, &q("pa::Point")), None);
    // The table's own impl comes first.
    assert!(codes(&r.declare_impl(&name("pa"), impl_of("pa::Visits")).unwrap()).is_empty());
    let docs = r.snapshot();
    assert_eq!(
        docs.implements(&tr, &q("pa::Visits")),
        Some(q("pa::Visits"))
    );
}

#[test]
fn a_dispatched_position_on_an_r_object_is_written_as_type_vec_of_its_element() {
    use rtemis_r8::ir::dispatch::{NoPosition, base_position};
    use rtemis_r8::ir::{BaseElement, BaseShape, FieldType, TypeRef};
    let vec_of = |e: FieldType| FieldType::Vec {
        element: Box::new(e),
        min_length: None,
        max_length: None,
        unique: false,
    };
    let double = FieldType::Double(Default::default());
    assert_eq!(
        base_position(&vec_of(double.clone())),
        Ok(TypeRef::Base {
            shape: BaseShape::Vector,
            element: Some(BaseElement::Double),
        })
    );
    let class = |t: &TypeRef| match t {
        TypeRef::HostClass { class, .. } => class.clone(),
        other => other.to_string(),
    };
    for (scalar, c) in [
        (FieldType::Date, "Date"),
        (
            FieldType::FactorOpen {
                ordered: false,
                missing: false,
            },
            "factor",
        ),
        (
            FieldType::PosixctOpen {
                round_to_microsecond: false,
            },
            "POSIXct",
        ),
        (FieldType::CivilDatetime, "r8_civil_datetime"),
    ] {
        let p = base_position(&vec_of(scalar.clone())).unwrap();
        assert_eq!(class(&p), c);
        assert_eq!(
            base_position(&scalar),
            Err(NoPosition::Scalar(vec_of(scalar.clone())))
        );
    }
    assert_eq!(
        base_position(&double),
        Err(NoPosition::Scalar(vec_of(double.clone())))
    );
    let positive = FieldType::Double(rtemis_r8::ir::DoubleType {
        lower: Some(rtemis_r8::ir::Bound {
            value: 0.0,
            exclusive: false,
        }),
        ..Default::default()
    });
    assert_eq!(base_position(&positive), Err(NoPosition::Other));
    assert_eq!(base_position(&vec_of(positive)), Err(NoPosition::Other));
    for (ordered, missing) in [(false, true), (true, false), (true, true)] {
        let factor = FieldType::FactorOpen { ordered, missing };
        assert_eq!(base_position(&factor), Err(NoPosition::Other));
        assert_eq!(base_position(&vec_of(factor)), Err(NoPosition::Other));
    }
    // Dispatch rounds no date-time.
    let rounded = FieldType::PosixctOpen {
        round_to_microsecond: true,
    };
    assert_eq!(base_position(&rounded), Err(NoPosition::Other));
    assert_eq!(base_position(&vec_of(rounded)), Err(NoPosition::Other));
}

#[test]
fn a_host_class_that_a_field_type_states_is_refused_in_every_position_of_a_document() {
    use rtemis_r8::ir::{IrDocument, check_document};
    let host = |class: &str| json!({"kind": "host_class", "host": "r", "class": class, "system": "implicit"});
    let s3 =
        |class: &str| json!({"kind": "host_class", "host": "r", "class": class, "system": "s3"});
    let doc = json!({
        "$ir": 1,
        "namespace": "ns",
        "types": [{"kind": "struct", "name": "T", "version": 1, "fields": [
            {"name": "num", "type": {"kind": "option", "inner": host("numeric")}},
            {"name": "day", "type": s3("Date")},
            {"name": "fit", "type": {"kind": "option", "inner": s3("lm")}},
            {"name": "own", "type": {"kind": "option",
                "inner": {"kind": "host_class", "host": "r", "package": "pkg",
                    "class": "factor", "system": "s3"}}}
        ]}],
        "functions": [{"name": "f",
            "params": [{"name": "x", "type": host("matrix")},
                {"name": "y", "type": {"kind": "option", "inner": s3("factor")}}],
            "return_type": host("numeric")}]
    });
    let doc = IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup).unwrap();
    let mut got: Vec<(String, &str)> = check_document(&doc)
        .into_iter()
        .map(|e| (e.path, e.code))
        .collect();
    got.sort();
    let want = [
        "/functions/0/params/0/type",
        "/functions/0/params/1/type/inner",
        "/functions/0/return_type",
        "/types/0/fields/0/type/inner",
        "/types/0/fields/1/type",
    ];
    assert_eq!(
        got,
        want.iter()
            .map(|p| (p.to_string(), "host_class_field_type"))
            .collect::<Vec<_>>()
    );
    let message = check_document(&doc)
        .into_iter()
        .find(|e| e.path == "/types/0/fields/0/type/inner")
        .unwrap()
        .message_in(&rtemis_r8::problem::Neutral);
    assert!(message.contains("type_vec(type_double())"), "{message}");
}

#[test]
fn an_impl_of_a_class_of_one_host_applies_to_no_object_of_another() {
    let host_class = |host: &str, system: &str, class: &str| -> ImplDef {
        common::from_value(
            json!({"trait": "core::Combine", "target": {"kind": "host_class", "host": host,
            "class": class, "system": system}, "type_args": [{"kind": "any"}],
            "methods": ["combine"]}),
            &rtemis_r8::rules::NoLookup,
        )
        .unwrap()
    };
    let impls = [
        host_class("r", "s3", "Table"),
        host_class("python", "s3", "Table"),
        host_class("r", "implicit", "list"),
        host_class("python", "implicit", "list"),
    ];
    let impls: Vec<&ImplDef> = impls.iter().collect();
    let r = declared(&impls);
    let call = |a: Arg| selected(&r, "core::Combine", &[a, Arg::Other], None);
    let classes = |host: &str| Arg::Classes {
        host: host.into(),
        classes: vec!["Table".to_string().into()],
    };
    let list = |host: &str| Arg::Base {
        host: host.into(),
        storage: "list".into(),
        dims: 0,
    };
    assert_eq!(call(classes("r")), keys(&impls[0..=0]));
    assert_eq!(call(classes("python")), keys(&impls[1..=1]));
    assert_eq!(call(list("r")), keys(&impls[2..=2]));
    assert_eq!(call(list("python")), keys(&impls[3..=3]));
    assert_eq!(call(classes("other")), []);
    // No pair of them is ambiguous.
    assert!(ambiguities(&*r.snapshot(), &impls, 2, &|_, _| true).is_empty());
}

/// An impl of `core::Combine` for the class `Track` of `package`.
fn track(package: &str, system: &str) -> ImplDef {
    common::from_value(
        json!({"trait": "core::Combine", "target": {"kind": "host_class", "host": "r",
            "package": package, "class": "Track", "system": system},
            "type_args": [{"kind": "any"}], "methods": ["combine"]}),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap()
}

/// The registry of `registry()` with `impls` in `core`.
fn declared(impls: &[&ImplDef]) -> Registry {
    let r = registry();
    for i in impls {
        let out = r.declare_impl(&name("core"), (*i).clone()).unwrap();
        assert!(codes(&out).is_empty(), "{:?}", out.problems);
    }
    r
}

/// An object of the classes `classes`, each a name and its package.
fn object(classes: &[(&str, &str)]) -> Arg {
    Arg::Classes {
        host: "r".into(),
        classes: classes
            .iter()
            .map(|(name, package)| ObjectClass {
                name: name.to_string(),
                package: package.to_string(),
            })
            .collect(),
    }
}

#[test]
fn an_impl_of_an_s4_class_applies_to_the_class_of_its_package() {
    let impls = [track("gps", "s4"), track("audio", "s4"), track("", "s3")];
    let impls: Vec<&ImplDef> = impls.iter().collect();
    let r = declared(&impls);
    let call = |r: &Registry, a: Arg| selected(r, "core::Combine", &[a, Arg::Other], None);
    for (package, k) in [("gps", 0), ("audio", 1)] {
        // The class itself, and an object of a subclass of another package.
        let own = object(&[("Track", package)]);
        let sub = object(&[("Run", "app"), ("Track", package)]);
        assert_eq!(call(&r, own), keys(&impls[k..=k]));
        assert_eq!(call(&r, sub), keys(&impls[k..=k]));
    }
    // An S3 object, or a class of a third package, has the S3 class alone.
    assert_eq!(call(&r, object(&[("Track", "")])), keys(&impls[2..]));
    assert_eq!(call(&r, object(&[("Track", "x")])), keys(&impls[2..]));
    let s4 = declared(&impls[..2]);
    assert_eq!(call(&s4, object(&[("Track", "")])), []);
    // After the S4 class, the S3 class of its name is next.
    let args = [object(&[("Track", "gps")]), Arg::Other];
    assert_eq!(
        selected(&r, "core::Combine", &args, Some(impls[0])),
        keys(&impls[2..])
    );
    assert!(ambiguities(&*r.snapshot(), &impls, 2, &|_, _| true).is_empty());
}

#[test]
fn a_second_impl_of_a_class_that_a_call_cannot_tell_apart_is_refused() {
    let r = registry();
    let declare = |ns: &str, i: ImplDef| codes(&r.declare_impl(&name(ns), i).unwrap());
    let none: [&str; 0] = [];
    assert_eq!(declare("core", track("gps", "s3")), none);
    assert_eq!(declare("core", track("audio", "s3")), ["impls_conflict"]);
    // The refused impl is absent, and two S4 classes are two positions.
    assert_eq!(r.snapshot().trait_impls(&q("core::Combine")).count(), 1);
    assert_eq!(declare("core", track("gps", "s4")), none);
    assert_eq!(declare("core", track("audio", "s4")), none);
}

#[test]
fn an_impl_at_the_meet_disambiguates_by_the_name_of_an_s3_class() {
    use rtemis_r8::ir::TypeRef;
    let at = |package: &str, second: TypeRef| {
        let mut i = track(package, "s3");
        i.type_args = vec![second];
        i
    };
    let first = at("gps", TypeRef::Any);
    let mut second = at("", TypeRef::Named { name: q("core::B") });
    second.target = TypeRef::Any;
    let meet = at("audio", TypeRef::Named { name: q("core::B") });
    let docs = registry().snapshot();
    let count = |impls: &[&ImplDef]| ambiguities(&*docs, impls, 2, &|_, _| true).len();
    assert_eq!(count(&[&first, &second]), 1);
    assert_eq!(count(&[&first, &second, &meet]), 0);
}

#[test]
fn two_packages_impls_of_one_class_name_are_refused_against_an_import_and_ambiguous_at_a_call() {
    let r = registry();
    let x = track("pa", "s3");
    let y = track("pb", "s3");
    assert!(codes(&r.declare_impl(&name("pa"), x).unwrap()).is_empty());
    assert!(codes(&r.declare_impl(&name("pb"), y).unwrap()).is_empty());
    let found = |imports: &[String]| -> Vec<String> {
        r.check_namespaces_with(&["pb".to_string()], imports)
            .into_iter()
            .map(|(_, e)| e.code.to_string())
            .collect()
    };
    assert!(found(&[]).is_empty());
    assert_eq!(found(&["pa".to_string()]), ["impls_conflict"]);
    let docs = r.snapshot();
    let refused = docs
        .resolve(
            &q("core::Combine"),
            "combine",
            &[object(&[("Track", "")]), Arg::Other],
        )
        .unwrap_err();
    assert!(
        matches!(&refused, DispatchRefusal::Ambiguous(a) if a.meet.is_none()),
        "{refused:?}"
    );
}

#[test]
fn a_snapshot_lists_the_impls_of_a_trait_of_its_own_declarations() {
    let r = registry();
    let tr = q("core::Combine");
    assert_eq!(r.snapshot().trait_impls(&tr).count(), 0);
    let before = r.save();
    for (ns, t, o) in [
        ("core", "core::A", "core::B"),
        ("core", "core::A1", "core::B"),
        ("pa", "pa::A3", "core::B"),
    ] {
        let out = r.declare_impl(&name(ns), imp(t, o)).unwrap();
        assert!(codes(&out).is_empty(), "{:?}", out.problems);
    }
    let docs = r.snapshot();
    let listed: Vec<_> = docs.trait_impls(&tr).collect();
    assert_eq!(listed, impls_by_namespace(&docs, &tr));
    assert_eq!(listed.len(), 3);
    assert_eq!(docs.trait_impls(&q("core::Absent")).count(), 0);
    // A copy that takes another declaration lists it, and a restore brings
    // back the list of the saved declarations.
    r.declare_impl(&name("core"), imp("core::A", "core::B1"))
        .unwrap();
    assert_eq!(docs.trait_impls(&tr).count(), 3);
    assert_eq!(r.snapshot().trait_impls(&tr).count(), 4);
    r.restore(before).unwrap();
    assert_eq!(r.snapshot().trait_impls(&tr).count(), 0);
}

#[test]
fn a_stale_type_is_refused_by_a_call_and_by_an_upcast() {
    let r = registry();
    let a = struct_of("A", "z", None);
    assert!(r.declare_type(&name("core"), a).is_ok());
    let docs = r.snapshot();
    let stale = StaleType {
        type_name: q("core::A1"),
        parent: Some(q("core::A")),
    };
    let args = [Arg::Type(q("core::A1")), Arg::Type(q("core::B"))];
    let call = docs
        .resolve(&q("core::Combine"), "combine", &args)
        .unwrap_err();
    assert_eq!(call, DispatchRefusal::TypeStale(stale.clone()));
    assert_eq!(call.code(), "type_stale_dispatch");
    let upcast = docs
        .check_upcast(&q("core::A1"), &q("core::A"))
        .unwrap_err();
    assert_eq!(upcast, DispatchRefusal::UpcastOfStale(stale));
    assert_eq!(upcast.code(), "type_stale");
    // A conversion to any other type is refused as the upcast is; the value is
    // one of its own type.
    let a1 = Arg::Type(q("core::A1"));
    let to = |target: &str| docs.conversion(&q(target), &a1);
    assert_eq!(to("core::A1"), Ok(Conversion::Identity));
    for target in ["core::A", "core::B"] {
        assert_eq!(to(target).as_ref(), Err(&upcast));
    }
    assert_eq!(
        upcast_text(&docs, "core::A1", "core::A"),
        "`core::A1` is declared against another declaration of `core::A` than the registered one."
    );
    assert_eq!(
        upcast_text(&docs, "core::A", "core::B"),
        "`core::B` is not an ancestor of `core::A`."
    );
    use rtemis_r8::diagnostic::{Object, Received};
    let received = Received::of(Object::Type);
    let of = |e: &DispatchRefusal| {
        let s = &rtemis_r8::problem::RSyntax;
        e.upcast_record(&q("core::A1"), &q("core::A"), received.clone(), s)
    };
    // The refusal of a call is no refusal of an upcast.
    assert!(of(&call).is_none());
}

/// The headline of the refused upcast of a value of `source` to `target`,
/// whose record has the refusal's code.
fn upcast_text(docs: &rtemis_r8::compiled::Snapshot, source: &str, target: &str) -> String {
    use rtemis_r8::diagnostic::{Object, Received};
    let (source, target) = (q(source), q(target));
    let e = docs.check_upcast(&source, &target).unwrap_err();
    let s = &rtemis_r8::problem::RSyntax;
    let d = e
        .upcast_record(&source, &target, Received::of(Object::Type), s)
        .unwrap();
    assert_eq!(d.code, e.code());
    d.headline
}

#[test]
fn an_ambiguous_conversion_names_the_trait_of_the_two_impls() {
    use rtemis_r8::problem::RSyntax;
    let docs: Vec<_> = ["R8::From", "R8::Tabular"]
        .iter()
        .map(|tr| {
            let class = |package: &str| {
                json!({"kind": "host_class", "host": "r", "package": package, "class": "Track",
                    "system": "s3"})
            };
            let target = json!({"kind": "named", "name": "core::Visits"});
            let imp = |package: &str| match *tr {
                "R8::From" => json!({"trait": tr, "target": target,
                    "type_args": [class(package)], "methods": ["from"]}),
                _ => json!({"trait": tr, "target": class(package), "methods": ["columns"]}),
            };
            let set = json!([
                {"$ir": 1, "namespace": "R8", "traits": [
                    {"name": "From", "description": "", "extra_type_params": 1, "methods": [
                        {"name": "from", "description": "", "params": ["x"]}]},
                    {"name": "Tabular", "description": "", "methods": [
                        {"name": "columns", "description": "", "params": ["x"]}]}]},
                {"$ir": 1, "namespace": "core", "impls": [imp("p"), imp("q")], "types": [
                    {"kind": "table", "name": "Visits", "description": "", "version": 1,
                        "open": true, "columns": []}]},
            ]);
            let texts: Vec<_> = set
                .as_array()
                .unwrap()
                .iter()
                .map(|d| d.to_string())
                .collect();
            let set = DocumentSet::from_json(&texts, &rtemis_r8::rules::NoLookup).unwrap();
            (*tr, rtemis_r8::compiled::Snapshot::new(set.into()))
        })
        .collect();
    let track = object(&[("Track", "")]);
    for (tr, docs) in &docs {
        let target = q("core::Visits");
        let e = docs.conversion(&target, &track).unwrap_err();
        let d = e
            .conversion_record(docs, &target, &track, &RSyntax)
            .unwrap();
        assert_eq!(d.code, "dispatch_ambiguous");
        assert!(d.headline.contains(&format!("`{tr}`")), "{}", d.headline);
    }
}

/// The refusal of a call of `method` of the trait `tr` with `args`, in R's
/// syntax, with the function that its record names.
fn refused(r: &Registry, tr: &str, method: &str, args: &[Arg]) -> (String, Option<String>) {
    use rtemis_r8::problem::RSyntax;
    let docs = r.snapshot();
    let refusal = docs.resolve(&q(tr), method, args).unwrap_err();
    let d = refusal
        .record(&docs, &q(tr), method, args, &RSyntax)
        .unwrap();
    (d.headline, d.function)
}

#[test]
fn a_refused_call_is_worded_from_its_facts() {
    let r = registry();
    let declared = [
        ("core", imp("class:Track", "any")),
        ("core", imp("any", "core::B")),
        ("pa", track("pa", "s3")),
    ];
    for (ns, i) in declared {
        assert!(codes(&r.declare_impl(&name(ns), i).unwrap()).is_empty());
    }
    let b = || Arg::Type(q("core::B"));
    let refused = |tr: &str, method: &str, args: &[Arg]| refused(&r, tr, method, args);
    let combine = |args: &[Arg]| refused("core::Combine", "combine", args);
    let called = Some("core::combine".to_string());
    assert_eq!(
        refused("core::Absent", "m", &[]).0,
        "`core::Absent` is not a registered trait (method `m`)."
    );
    assert_eq!(
        refused("core::Combine", "m", &[]).0,
        "`m` is not a method of `core::Combine`."
    );
    let altered = combine(&[b(), Arg::Altered]);
    assert!(
        altered.0.contains("`core::Combine` (method `combine`)"),
        "{altered:?}"
    );
    assert_eq!(altered.1, called);
    // A host class is written in double quotes, a type by its name, and an
    // argument of no R8 type in words.
    assert_eq!(
        combine(&[object(&[("Track", "")]), b()]),
        (
            "The call of `core::Combine` (method `combine`) on (a value of no R8 type, core::B) \
             is ambiguous: the impls for (\"Track\", any) and for (any, core::B) are each more \
             specific in one position; implement it for (\"Track\", core::B)."
                .to_string(),
            called
        )
    );
}

#[test]
fn a_refused_continuation_is_worded_from_its_facts() {
    let r = registry();
    let core = name("core");
    for (x, y) in [("core::A1", "core::B"), ("core::B", "core::B")] {
        assert!(codes(&r.declare_impl(&core, imp(x, y)).unwrap()).is_empty());
    }
    let (tr, docs) = (q("core::Combine"), r.snapshot());
    let key = |x: &str, y: &str| ImplKey::from(&imp(x, y));
    let types = |x: &str, y: &str| [Arg::Type(q(x)), Arg::Type(q(y))];
    let s = &rtemis_r8::problem::RSyntax;
    let next = |k: ImplKey, args: &[Arg]| {
        let e = docs
            .next_impl(&tr, "combine", &MethodProvider::Impl(k), args)
            .unwrap_err();
        e.record(&docs, &tr, "combine", args, s).unwrap().render(s)
    };
    let named = |k: ImplKey, args: &[Arg]| {
        let e = docs.named_impl(&k, "combine", args).unwrap_err();
        e.record(&docs, &tr, "combine", args, s).unwrap().render(s)
    };
    // The first argument that the running impl does not serve, at either
    // position; an impl for the changed arguments does not run.
    let running = || key("core::A1", "core::B");
    assert_eq!(
        next(running(), &types("core::B", "core::B")),
        "r8next_impl() continues the impl for `core::A1` on a value of `core::B`, which is \
         neither `core::A1` nor one of its descendants. [next_impl_not_descendant]"
    );
    assert_eq!(
        next(running(), &types("core::A1", "core::A")),
        "r8next_impl() continues the impl for `core::B` on a value of `core::A`, which is \
         neither `core::B` nor one of its descendants. [next_impl_not_descendant]"
    );
    assert_eq!(
        next(key("core::A", "core::B"), &types("core::A1", "core::B")),
        "The impl of `core::Combine` (method `combine`) for (core::A, core::B) calls \
         r8next_impl(), and left the registry during its call: its package registered again \
         without it. [next_impl_unregistered]\n  Suggestion: call `combine()` again, which runs \
         an impl that is registered"
    );
    assert_eq!(
        named(key("core::A", "core::B"), &types("core::A1", "core::B")),
        "`core::Combine` has no impl for (core::A, core::B). [impl_missing]"
    );
    assert_eq!(
        named(running(), &types("core::A1", "core::A")),
        "The impl of `core::Combine` for (core::A1, core::B) does not apply to `y`, a value of \
         `core::A`. [impl_does_not_apply]"
    );
}

#[test]
fn a_call_without_a_method_names_the_function_and_the_conversions() {
    let r = registry();
    let tabular = json!({"name": "Tabular", "methods": [
        {"name": "to_raven", "params": ["table"]}, {"name": "columns", "params": ["table"]}]});
    let from = json!({"name": "From", "extra_type_params": 1,
        "methods": [{"name": "from", "params": ["x"]}]});
    let own = name("R8");
    for t in [tabular, from] {
        let t = common::from_value(t, &rtemis_r8::rules::NoLookup).unwrap();
        r.declare_trait(&own, t).unwrap();
    }
    let raven =
        json!({"kind": "table", "name": "Raven", "version": 1, "open": true, "columns": []});
    let raven = common::from_value(raven, &rtemis_r8::rules::NoLookup).unwrap();
    r.declare_type(&own, raven).unwrap();
    let source = json!({"trait": "R8::From", "target": {"kind": "named", "name": "R8::Raven"},
        "type_args": [{"kind": "host_class", "host": "r", "class": "frame", "system": "s3"}],
        "methods": ["from"]});
    let source = common::from_value(source, &rtemis_r8::rules::NoLookup).unwrap();
    assert!(codes(&r.declare_impl(&own, source).unwrap()).is_empty());
    let docs = r.snapshot();
    let list = [Arg::Base {
        host: "r".into(),
        storage: "list".into(),
        dims: 0,
    }];
    let text = |method: &str| {
        let s = &rtemis_r8::problem::RSyntax;
        let refusal = docs.resolve(&q("R8::Tabular"), method, &list).unwrap_err();
        let d = refusal.record(&docs, &q("R8::Tabular"), method, &list, s);
        d.unwrap().render(s)
    };
    // R exports `to_raven()` as `r8to_raven()`, which `From` serves too.
    let served = text("to_raven");
    assert!(served.contains("`r8to_raven()`"), "{served}");
    assert!(served.contains("through `From`: frame"), "{served}");
    assert!(served.contains("Suggestion: r8to_raven(table)"), "{served}");
    let other = text("columns");
    assert!(other.contains("`columns()`"), "{other}");
    assert!(!other.contains("`From`"), "{other}");
}

#[test]
fn a_declared_method_is_that_of_the_impl_itself() {
    let mut i = imp("core::A", "core::B");
    let key = ImplKey::from(&i);
    let find = |i: &ImplDef, key: &ImplKey| {
        let r = registry();
        r.declare_impl(&name("core"), i.clone()).unwrap();
        r.snapshot().declared_method(key, "combine").is_some()
    };
    assert!(find(&i, &key));
    // A descendant's key names no impl.
    assert!(!find(&i, &ImplKey::from(&imp("core::A1", "core::B"))));
    // An impl that omits the method declares none.
    i.methods.clear();
    assert!(!find(&i, &key));
}

#[test]
fn a_key_without_an_impl_gives_the_declared_classes_of_its_name() {
    use rtemis_r8::diagnostic::call::{CallExpr, call};
    let r = registry();
    for (target, other) in [
        ("class:p/frame", "core::B"),
        ("class:q/frame", "core::B"),
        // Another name, and another type in the second position.
        ("class:p/track", "core::B"),
        ("class:s/frame", "core::B1"),
    ] {
        let mut i = imp(target, other);
        if target == "class:q/frame" {
            i.methods.clear();
        }
        // The class of the package `q` is that package's to declare.
        let ns = if target == "class:q/frame" {
            "q"
        } else {
            "core"
        };
        let out = r.declare_impl(&name(ns), i).unwrap();
        assert!(codes(&out).is_empty(), "{:?}", out.problems);
    }
    let docs = r.snapshot();
    let key = |target: &str| ImplKey::from(&imp(target, "core::B"));
    let named = |target: &str| docs.classes_named(&key(target), None);
    let text = |s: &str| CallExpr::Text(s.to_string());
    let class = |package: &str| {
        let arguments = [("", text("frame")), ("package", text(package))];
        call("R8::host_class", &arguments)
    };
    assert_eq!(named("class:frame"), [class("p"), class("q")]);
    // The class of `q` omits the method.
    let defining = docs.classes_named(&key("class:frame"), Some("combine"));
    assert_eq!(defining, [class("p")]);
    // A package that no impl has, and names that no class has.
    assert_eq!(named("class:z/frame"), [class("p"), class("q")]);
    assert!(named("class:other").is_empty());
    assert!(named("core::A").is_empty());
}
