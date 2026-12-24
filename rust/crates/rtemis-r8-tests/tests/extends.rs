//! `extends`: the lowering of a child onto its parent, the checks of a
//! lowered child, the declaration hash of a flattened declaration, and
//! `subtype(Parent)` values.
//! spec: R8/class-system#inheritance

use rtemis_r8::identity::declaration_hash;
use rtemis_r8::ir::{
    InheritedChange, IrDocument, StructDef, TypeDef, check_document, extend, find_parent,
};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::registry::Registry;
use rtemis_r8::resolution::StaleType;
use rtemis_r8::rules::{NoLookup, TypeLookup};
use rtemis_r8::validate::{ValueError, validate};
use serde_json::json;

fn q(s: &str) -> QualifiedName {
    QualifiedName::parse(s).unwrap()
}

fn name(s: &str) -> Name {
    Name::new(s).unwrap()
}

fn st(v: serde_json::Value) -> StructDef {
    let doc = IrDocument::from_json(
        &json!({"$ir": 1, "namespace": "ns", "types": [v]}).to_string(),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    match doc.types.into_iter().next().unwrap() {
        TypeDef::Struct(s) => s,
        _ => panic!("a struct"),
    }
}

fn double(n: &str) -> serde_json::Value {
    json!({"name": n, "type": {"kind": "double"}})
}

fn positive(n: &str, id: &str) -> serde_json::Value {
    json!({"id": id, "invariant": {">": [{"val": [n]}, 0]}})
}

/// `A { a }`, `B: A { b }`, `C: B { c }`, each with one rule on its own
/// field; `B` gives `a` a default and marks it sensitive.
fn chain() -> (StructDef, StructDef, StructDef) {
    let a = st(json!({"kind": "struct", "name": "A", "version": 1,
        "fields": [double("a")], "rules": [positive("a", "A_POS")]}));
    let mut b = st(json!({"kind": "struct", "name": "B", "version": 1,
        "fields": [double("b")], "rules": [positive("b", "B_POS")]}));
    let change = InheritedChange {
        name: name("a"),
        default: Some(Some(Box::new(rtemis_r8::ir::Literal::double(1.5)))),
        sensitive: true,
        description: Some("The a of B.".into()),
    };
    extend(&mut b, &q("ns::A"), &a, &[change]).unwrap();
    let mut c = st(json!({"kind": "struct", "name": "C", "version": 1,
        "fields": [double("c")], "rules": [positive("c", "C_POS")]}));
    extend(&mut c, &q("ns::B"), &b, &[]).unwrap();
    (a, b, c)
}

fn registry_of(types: Vec<StructDef>) -> Registry {
    let r = Registry::new();
    for t in types {
        let out = r.declare_type(&name("ns"), TypeDef::Struct(t)).unwrap();
        assert!(out.problems.is_empty(), "{:?}", out.problems);
    }
    r
}

#[test]
fn a_child_holds_the_parents_fields_and_rules_first() {
    let (_, b, c) = chain();
    let names: Vec<_> = c.fields.iter().map(|f| f.name.as_str()).collect();
    assert_eq!(names, ["a", "b", "c"]);
    let from: Vec<_> = c
        .fields
        .iter()
        .map(|f| f.inherited_from.as_ref().map(|q| q.to_string()))
        .collect();
    assert_eq!(
        from,
        [Some("ns::A".to_string()), Some("ns::B".to_string()), None]
    );
    let ids: Vec<_> = c
        .rules
        .iter()
        .map(|r| r.id.as_ref().unwrap().as_str())
        .collect();
    assert_eq!(ids, ["A_POS", "B_POS", "C_POS"]);
    assert_eq!(c.rules[0].inherited_from.as_deref(), Some(&q("ns::A")));
    assert_eq!(c.extends, Some(q("ns::B")));
    // B's change to `a` reaches C.
    assert!(b.fields[0].sensitive && c.fields[0].sensitive);
    assert!(c.fields[0].default.is_some());
    assert_eq!(&*c.fields[0].description, "The a of B.");
}

#[test]
fn a_registered_chain_is_a_subtype_chain_and_lists_its_ancestors() {
    let (a, b, c) = chain();
    let r = registry_of(vec![a, b, c]);
    let docs = r.snapshot();
    assert!(docs.is_subtype(&q("ns::C"), &q("ns::A")));
    assert!(docs.is_subtype(&q("ns::C"), &q("ns::C")));
    assert!(!docs.is_subtype(&q("ns::A"), &q("ns::C")));
    assert_eq!(docs.ancestors(&q("ns::C")), [q("ns::B"), q("ns::A")]);
    // A child's record carries its ancestors, which a worker registers.
    let entries = rtemis_r8::record::decode(&r.type_record(&q("ns::C")).unwrap()).unwrap();
    assert_eq!(entries.len(), 3);
    // The parent's rules apply to the child.
    let errors = validate(&json!({"a": -1, "b": 1, "c": 1}), &q("ns::C"), &*docs);
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(errors[0].rule.as_ref().map(Name::as_str), Some("A_POS"));
}

#[test]
fn the_declaration_hash_covers_the_flattened_declaration() {
    // C extends A directly, or through B0, which adds nothing.
    let a = st(json!({"kind": "struct", "name": "A", "version": 1,
        "fields": [double("a")], "rules": [positive("a", "A_POS")]}));
    let own = || {
        st(json!({"kind": "struct", "name": "C", "version": 1,
            "fields": [double("c")]}))
    };
    let mut direct = own();
    extend(&mut direct, &q("ns::A"), &a, &[]).unwrap();
    let mut b0 = st(json!({"kind": "struct", "name": "B0", "version": 1, "fields": []}));
    extend(&mut b0, &q("ns::A"), &a, &[]).unwrap();
    let mut through = own();
    extend(&mut through, &q("ns::B0"), &b0, &[]).unwrap();
    let r1 = registry_of(vec![a.clone(), direct]);
    let r2 = registry_of(vec![a.clone(), b0, through]);
    // A struct that declares the same fields and rules itself.
    let flat = st(json!({"kind": "struct", "name": "C", "version": 1,
        "fields": [double("a"), double("c")], "rules": [positive("a", "A_POS")]}));
    let r3 = registry_of(vec![a, flat]);
    let h = |r: &Registry| declaration_hash(&q("ns::C"), &*r.snapshot());
    assert_eq!(h(&r1), h(&r2));
    assert_eq!(h(&r1), h(&r3));
}

#[test]
fn the_lowering_refuses_what_a_child_cannot_change() {
    let a = st(json!({"kind": "struct", "name": "A", "version": 1,
        "fields": [double("a")], "rules": [positive("a", "A_POS")]}));
    let mut c = st(json!({"kind": "struct", "name": "C", "version": 1,
        "fields": [double("a")], "rules": [positive("a", "A_POS")]}));
    let unknown = InheritedChange {
        name: name("z"),
        default: None,
        sensitive: false,
        description: None,
    };
    let before = c.clone();
    let errors = extend(&mut c, &q("ns::A"), &a, &[unknown]).unwrap_err();
    let codes: Vec<_> = errors.iter().map(|e| e.code).collect();
    assert_eq!(
        codes,
        ["duplicate_field", "duplicate_rule", "inherited_unknown"]
    );
    assert_eq!(c, before);
}

fn codes_of(r: &Registry, t: StructDef) -> Vec<&'static str> {
    let out = r.declare_type(&name("ns"), TypeDef::Struct(t)).unwrap();
    assert!(!out.changed);
    out.problems.iter().map(|p| p.code).collect()
}

#[test]
fn the_registry_checks_a_child_against_its_parent() {
    let (a, b, c) = chain();
    let r = registry_of(vec![a.clone()]);
    // B's parent is registered; C's is not.
    assert_eq!(codes_of(&r, c.clone()), ["extends_unknown"]);
    // An inherited field with another unit.
    let mut changed = b.clone();
    changed.fields[0].unit = Some("mg".into());
    assert_eq!(codes_of(&r, changed), ["extends_field_changed"]);
    // A dropped inherited rule.
    let mut dropped = b.clone();
    dropped.rules.remove(0);
    assert_eq!(codes_of(&r, dropped), ["extends_rule_changed"]);
    // `sensitive` only tightens.
    let mut widened = b.clone();
    let r2 = registry_of(vec![{
        let mut s = a.clone();
        s.fields[0].sensitive = true;
        s
    }]);
    widened.fields[0].sensitive = false;
    assert_eq!(codes_of(&r2, widened), ["extends_field_changed"]);
    // An enum parent.
    let r3 = Registry::new();
    let e = IrDocument::from_json(
        &json!({"$ir": 1, "namespace": "ns", "types": [
            {"kind": "enum", "name": "A", "version": 1, "variants": [{"name": "X", "kind": "unit"}]}
        ]})
        .to_string(),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    r3.declare_type(&name("ns"), e.types[0].clone()).unwrap();
    assert_eq!(codes_of(&r3, b.clone()), ["extends_not_struct"]);
    // A cycle: A declared again as a child of B.
    let r4 = registry_of(vec![a.clone(), b.clone()]);
    let mut looped = a.clone();
    looped.extends = Some(q("ns::B"));
    assert_eq!(codes_of(&r4, looped), ["extends_cycle"]);
}

#[test]
fn inherited_members_precede_the_childs_own() {
    let (_, b, _) = chain();
    let mut swapped = b.clone();
    swapped.fields.reverse();
    let doc = IrDocument {
        types: vec![TypeDef::Struct(swapped)],
        ..IrDocument::from_json(
            r#"{"$ir": 1, "namespace": "ns"}"#,
            &rtemis_r8::rules::NoLookup,
        )
        .unwrap()
    };
    let codes: Vec<_> = check_document(&doc).iter().map(|e| e.code).collect();
    assert_eq!(codes, ["extends_order"]);
    let mut orphan = b;
    orphan.extends = None;
    let doc = IrDocument {
        types: vec![TypeDef::Struct(orphan)],
        ..IrDocument::from_json(
            r#"{"$ir": 1, "namespace": "ns"}"#,
            &rtemis_r8::rules::NoLookup,
        )
        .unwrap()
    };
    let codes: Vec<_> = check_document(&doc).iter().map(|e| e.code).collect();
    assert_eq!(codes, ["extends_order", "extends_order"]);
}

#[test]
fn the_defaults_of_a_child_satisfy_its_rules() {
    let a = st(json!({"kind": "struct", "name": "A", "version": 1,
        "fields": [{"name": "a", "type": {"kind": "double"}, "default": 1}]}));
    let mut c = st(
        json!({"kind": "struct", "name": "C", "version": 1, "fields": [],
        "rules": [{"id": "BIG", "invariant": {">": [{"val": ["a"]}, 5]}}]}),
    );
    extend(&mut c, &q("ns::A"), &a, &[]).unwrap();
    let r = registry_of(vec![a]);
    assert_eq!(codes_of(&r, c), ["default_violates_rule"]);
}

#[test]
fn a_parent_declared_again_reports_its_stale_children() {
    let (a, b, _) = chain();
    let r = Registry::new();
    r.declare_type(
        &name("base"),
        TypeDef::Struct({
            let mut s = a.clone();
            s.fields.truncate(1);
            s
        }),
    )
    .unwrap();
    let mut child = st(json!({"kind": "struct", "name": "B", "version": 1,
        "fields": [double("b")]}));
    extend(&mut child, &q("base::A"), &a, &[]).unwrap();
    let out = r.declare_type(&name("ns"), TypeDef::Struct(child)).unwrap();
    assert!(out.problems.is_empty(), "{:?}", out.problems);
    assert!(r.check_namespaces(&["base".to_string()]).is_empty());
    // `base::A` gains a field.
    let mut grown = a;
    grown.fields.push(rtemis_r8::ir::FieldDef {
        name: name("z"),
        ..b.fields[1].clone()
    });
    grown.fields[1].inherited_from = None;
    let out = r
        .declare_type(&name("base"), TypeDef::Struct(grown))
        .unwrap();
    assert_eq!(out.stale, [q("ns::B")]);
    assert_eq!(r.stale_types(), [q("ns::B")]);
    // The parent's package loads; the stale child is not its problem.
    assert!(r.check_namespaces(&["base".to_string()]).is_empty());
    // The child's package, loaded against the new parent, is refused.
    let codes: Vec<_> = r
        .check_namespaces(&["ns".to_string()])
        .into_iter()
        .map(|(ns, e)| (ns, e.code))
        .collect();
    assert_eq!(codes, [("ns".to_string(), "extends_stale")]);
    // A stale type validates no value.
    let docs = r.snapshot();
    let errors = validate(&json!({"a": 1, "b": 2}), &q("ns::B"), &*docs);
    let codes: Vec<_> = errors.iter().map(|e| e.code).collect();
    assert_eq!(codes, ["type_stale"]);
    assert_eq!(
        errors[0].message,
        "The value: `ns::B` is out of date: its parent `base::A` has changed since `ns::B` was declared; declare `ns::B` again, or reinstall the package that declares it."
    );
    // A write to a value of the type is refused by the same problem.
    assert_eq!(ValueError::type_stale(&q("ns::B"), &*docs), errors[0]);
}

/// The type of the value itself, which the registry does not hold, is told
/// from the type of a part of the value.
#[test]
fn the_unknown_type_of_a_value_is_its_own_at_the_root_alone() {
    let unknown = |path: &str| ValueError::unknown_type(path.to_string(), &q("ns::Gone"));
    let own = unknown("");
    assert!(own.is_own_type_unknown());
    assert_eq!(
        own.message,
        "The value has the type `ns::Gone`, which is not registered."
    );
    assert!(!unknown("/x").is_own_type_unknown());
    assert!(!ValueError::type_stale(&q("ns::Gone"), &NoLookup).is_own_type_unknown());
}

/// `A`, `B: A`, `C: B` with `A` declared again with a new field `z`.
fn grown_a(a: &StructDef) -> StructDef {
    let mut grown = a.clone();
    grown.fields.push(rtemis_r8::ir::FieldDef {
        name: name("z"),
        ..a.fields[0].clone()
    });
    grown
}

#[test]
fn a_stale_parent_makes_its_descendants_stale_until_they_are_declared_again() {
    let (a, b, c) = chain();
    let r = registry_of(vec![a.clone(), b, c]);
    let grown = grown_a(&a);
    let out = r
        .declare_type(&name("ns"), TypeDef::Struct(grown.clone()))
        .unwrap();
    assert_eq!(out.stale, [q("ns::B"), q("ns::C")]);
    // C names the ancestor that changed and the type between them.
    let docs = r.snapshot();
    assert_eq!(
        StaleType::of(&q("ns::C"), &*docs),
        StaleType {
            type_name: q("ns::C"),
            through: vec![q("ns::B")],
            changed: Some(q("ns::A")),
        }
    );
    assert_eq!(
        ValueError::type_stale(&q("ns::C"), &*docs).message,
        "The value: `ns::C` is out of date: `ns::A`, which it extends through `ns::B`, has changed; declare `ns::B` and then `ns::C` again, or reinstall the packages that declare them."
    );
    // B declared again against the new A clears B; C's copy of B is stale.
    let mut b2 = st(json!({"kind": "struct", "name": "B", "version": 1,
        "fields": [double("b")], "rules": [positive("b", "B_POS")]}));
    extend(&mut b2, &q("ns::A"), &grown, &[]).unwrap();
    let out = r
        .declare_type(&name("ns"), TypeDef::Struct(b2.clone()))
        .unwrap();
    assert!(out.problems.is_empty(), "{:?}", out.problems);
    assert_eq!(out.stale, [q("ns::C")]);
    assert_eq!(r.stale_types(), [q("ns::C")]);
    let mut c2 = st(json!({"kind": "struct", "name": "C", "version": 1,
        "fields": [double("c")], "rules": [positive("c", "C_POS")]}));
    extend(&mut c2, &q("ns::B"), &b2, &[]).unwrap();
    let out = r.declare_type(&name("ns"), TypeDef::Struct(c2)).unwrap();
    assert!(out.stale.is_empty());
    assert!(r.stale_types().is_empty());
}

#[test]
fn a_stale_struct_is_no_parent_until_it_is_declared_again() {
    let (a, b, _) = chain();
    let r = registry_of(vec![a.clone(), b]);
    let grown = grown_a(&a);
    r.declare_type(&name("ns"), TypeDef::Struct(grown.clone()))
        .unwrap();
    let docs = r.snapshot();
    let e = find_parent("ns::B", &*docs).expect_err("a stale parent");
    assert_eq!(
        (e.code, e.path.as_str()),
        ("type_stale_declaration", "/extends")
    );
    assert!(e.to_string().contains("`ns::B`"), "{e}");
    assert!(find_parent("ns::A", &*docs).is_ok());
    let mut b2 = st(json!({"kind": "struct", "name": "B", "version": 1,
        "fields": [double("b")], "rules": [positive("b", "B_POS")]}));
    extend(&mut b2, &q("ns::A"), &grown, &[]).unwrap();
    r.declare_type(&name("ns"), TypeDef::Struct(b2)).unwrap();
    assert!(find_parent("ns::B", &*r.snapshot()).is_ok());
}

#[test]
fn a_parent_declared_back_clears_its_children_and_a_restore_restores_the_marks() {
    let (a, b, _) = chain();
    let r = registry_of(vec![a.clone(), b]);
    let token = r.save();
    r.declare_type(&name("ns"), TypeDef::Struct(grown_a(&a)))
        .unwrap();
    assert_eq!(r.stale_types(), [q("ns::B")]);
    r.restore(token).unwrap();
    assert!(r.stale_types().is_empty());
    r.declare_type(&name("ns"), TypeDef::Struct(grown_a(&a)))
        .unwrap();
    let out = r.declare_type(&name("ns"), TypeDef::Struct(a)).unwrap();
    assert!(out.stale.is_empty());
    assert!(r.stale_types().is_empty());
}

#[test]
fn every_struct_with_rules_and_defaults_checks_its_defaults() {
    let range = st(json!({"kind": "struct", "name": "Range", "version": 1,
        "fields": [
            {"name": "lo", "type": {"kind": "double"}, "default": 5},
            {"name": "hi", "type": {"kind": "double"}, "default": 1}
        ],
        "rules": [{"id": "ORDER", "invariant": {"<": [{"val": ["lo"]}, {"val": ["hi"]}]}}]}));
    let r = Registry::new();
    assert_eq!(codes_of(&r, range), ["default_violates_rule"]);
    // A rule over a computed field, absent before resolution, holds.
    let computed = st(json!({"kind": "struct", "name": "Dose", "version": 1,
        "fields": [
            {"name": "mg", "type": {"kind": "double"}, "default": 250},
            {"name": "g", "type": {"kind": "option", "inner": {"kind": "double"}},
                "resolve": {"policy": "computed", "expr": {"/": [{"val": ["mg"]}, 1000]}}}
        ],
        "rules": [{"id": "SMALL", "invariant": {"<": [{"val": ["g"]}, 0.1]}}]}));
    let out = r
        .declare_type(&name("ns"), TypeDef::Struct(computed))
        .unwrap();
    assert!(out.problems.is_empty(), "{:?}", out.problems);
}

#[test]
fn a_subtype_field_admits_the_struct_and_its_descendants() {
    let (a, b, c) = chain();
    let holder = st(json!({"kind": "struct", "name": "H", "version": 1,
        "fields": [{"name": "x", "type": {"kind": "subtype", "of": "ns::A"}}]}));
    let other = st(json!({"kind": "struct", "name": "O", "version": 1,
        "fields": [double("a")]}));
    let r = registry_of(vec![a, b, c, holder, other]);
    let docs = r.snapshot();
    let ok = json!({"x": {"$type": "ns::C", "a": 1, "b": 2, "c": 3}});
    assert!(validate(&ok, &q("ns::H"), &*docs).is_empty());
    let base = json!({"x": {"$type": "ns::A", "a": 1}});
    assert!(validate(&base, &q("ns::H"), &*docs).is_empty());
    let codes = |v: serde_json::Value| -> Vec<&'static str> {
        validate(&v, &q("ns::H"), &*docs)
            .iter()
            .map(|e| e.code)
            .collect()
    };
    assert_eq!(
        codes(json!({"x": {"$type": "ns::O", "a": 1}})),
        ["not_subtype"]
    );
    assert_eq!(
        codes(json!({"x": {"$type": "ns::Z", "a": 1}})),
        ["unknown_type"]
    );
    assert_eq!(codes(json!({"x": {"a": 1}})), ["unknown_type"]);
    // The problem is typed, and the message states its text after the subject.
    let e = &validate(&json!({"x": {"a": 1}}), &q("ns::H"), &*docs)[0];
    assert_eq!(
        e.problem,
        Some(rtemis_r8::problem::Problem::UnnamedType(
            rtemis_r8::rules::ImplementorError::TypeMissing
        ))
    );
    assert_eq!(
        e.message,
        "`/x`: a value of an implementor of a trait must name its type in `$type`."
    );
    // The child's rules apply through the field.
    assert_eq!(
        codes(json!({"x": {"$type": "ns::C", "a": 1, "b": 2, "c": -3}})),
        ["rule_violation"]
    );
}

/// A declaration read from a record, and a child that gives an inherited
/// field a default, pass the check of every declaration: an option of a
/// vector takes no default but `null`.
#[test]
fn an_option_of_a_vector_takes_no_default_from_a_record_or_a_child() {
    use rtemis_r8::record::{self, Declaration, DeclarationRef};
    let def = |default: serde_json::Value| {
        st(
            json!({"kind": "struct", "name": "A", "version": 1, "fields": [
                {"name": "o", "type": {"kind": "option", "inner": {"kind": "vec", "element": {"kind": "double"}}},
                 "default": default}
            ]}),
        )
    };
    let given = TypeDef::Struct(def(json!([1])));
    let bytes = record::encode([(&name("ns"), DeclarationRef::Type(&given))]);
    let read = record::decode(&bytes).unwrap().remove(0);
    let Declaration::Type(TypeDef::Struct(read)) = read.declaration else {
        panic!("a struct");
    };
    assert_eq!(codes_of(&Registry::new(), read.clone()), ["option_default"]);
    let a = def(json!(null));
    let mut c = st(json!({"kind": "struct", "name": "C", "version": 1, "fields": []}));
    let change = InheritedChange {
        name: name("o"),
        default: Some(read.fields[0].default.clone()),
        sensitive: false,
        description: None,
    };
    extend(&mut c, &q("ns::A"), &a, &[change]).unwrap();
    assert_eq!(codes_of(&registry_of(vec![a]), c), ["option_default"]);
}

#[test]
fn a_child_removes_the_default_only_of_a_field_that_a_value_may_omit() {
    let a = st(
        json!({"kind": "struct", "name": "A", "version": 1, "fields": [
            {"name": "o", "type": {"kind": "option", "inner": {"kind": "vec", "element": {"kind": "double"}}},
             "default": null},
            {"name": "d", "type": {"kind": "double"}, "default": 1},
            {"name": "s", "type": {"kind": "option", "inner": {"kind": "double"}}, "default": 1}
        ]}),
    );
    let change = |n: &str| InheritedChange {
        name: name(n),
        default: Some(None),
        sensitive: false,
        description: None,
    };
    let own = || st(json!({"kind": "struct", "name": "C", "version": 1, "fields": []}));
    let mut c = own();
    extend(&mut c, &q("ns::A"), &a, &[change("o")]).unwrap();
    assert!(c.fields[0].default.is_none());
    let r = registry_of(vec![a.clone(), c]);
    assert!(r.stale_types().is_empty());
    let mut d = own();
    let errors = extend(
        &mut d,
        &q("ns::A"),
        &a,
        &[change("d"), change("s"), change("d")],
    )
    .unwrap_err();
    let codes: Vec<_> = errors.iter().map(|e| e.code).collect();
    assert_eq!(
        codes,
        [
            "default_removed",
            "default_removed",
            "default_removed",
            "duplicate_field"
        ]
    );
    // A lowered child that lacks the default of such a field disagrees.
    for i in [1, 2] {
        let mut e = own();
        extend(&mut e, &q("ns::A"), &a, &[]).unwrap();
        e.fields[i].default = None;
        let r = registry_of(vec![a.clone()]);
        assert_eq!(codes_of(&r, e), ["extends_field_changed"]);
    }
}
