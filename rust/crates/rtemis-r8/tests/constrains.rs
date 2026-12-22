//! `validate::constrains()`: the types whose values a host validates when
//! code it does not check, such as Rust code, makes them.
//!
//! spec: R8/class-system#rust-impls-and-rust-stored-types-rtemis-r8-api

use rtemis_r8::ir::IrDocument;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::DocumentSet;
use rtemis_r8::validate::constrains;
use serde_json::json;

#[test]
fn a_type_constrains_its_values_by_rules_bounds_and_open_fields() {
    let doc = json!({
        "$ir": 1, "namespace": "ns",
        "types": [
            {"kind": "struct", "name": "Plain", "description": "", "version": 1,
             "fields": [{"name": "b", "type": {"kind": "raw"}, "description": ""},
                        {"name": "s", "type": {"kind": "character"}, "description": ""}]},
            {"kind": "struct", "name": "Ruled", "description": "", "version": 1,
             "fields": [{"name": "lo", "type": {"kind": "double"}, "description": ""},
                        {"name": "hi", "type": {"kind": "double"}, "description": ""}],
             "rules": [{"invariant": {"<=": [{"val": ["lo"]}, {"val": ["hi"]}]}}]},
            {"kind": "struct", "name": "Bounded", "description": "", "version": 1,
             "fields": [{"name": "n", "type": {"kind": "vec", "element": {"kind": "integer", "min": 0}}, "description": ""}]},
            {"kind": "struct", "name": "Holds", "description": "", "version": 1,
             "fields": [{"name": "r", "type": {"kind": "option", "inner": {"kind": "named", "name": "ns::Ruled"}}, "description": ""}]},
            {"kind": "struct", "name": "Open", "description": "", "version": 1,
             "fields": [{"name": "p", "type": {"kind": "subtype", "of": "ns::Plain"}, "description": ""}]}
        ],
        "traits": [], "impls": []
    });
    let docs = DocumentSet::from(vec![
        IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup).unwrap(),
    ]);
    let q = |s: &str| QualifiedName::parse(s).unwrap();
    assert!(!constrains(&q("ns::Plain"), &docs));
    assert!(constrains(&q("ns::Ruled"), &docs));
    assert!(constrains(&q("ns::Bounded"), &docs));
    assert!(constrains(&q("ns::Holds"), &docs));
    assert!(constrains(&q("ns::Open"), &docs));
}

/// Whether a struct of one field of the type `ty` constrains its values.
fn field_constrains(ty: serde_json::Value) -> bool {
    let doc = json!({
        "$ir": 1, "namespace": "ns",
        "types": [{"kind": "struct", "name": "One", "description": "", "version": 1,
                   "fields": [{"name": "x", "type": ty, "description": ""}]}],
        "traits": [], "impls": []
    });
    let docs = DocumentSet::from(vec![
        IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup).unwrap(),
    ]);
    constrains(&QualifiedName::parse("ns::One").unwrap(), &docs)
}

#[test]
fn a_number_constrains_where_its_storage_holds_a_value_that_the_type_refuses() {
    let every = json!({"kind": "double", "nan": true, "infinite": true});
    let optional = |inner: serde_json::Value| json!({"kind": "option", "inner": inner});
    let vec = |element: serde_json::Value| json!({"kind": "vec", "element": element});
    // NaN and the infinities, which each needs its own flag.
    assert!(field_constrains(json!({"kind": "double"})));
    assert!(field_constrains(optional(json!({"kind": "double"}))));
    assert!(field_constrains(optional(
        json!({"kind": "double", "nan": true})
    )));
    assert!(field_constrains(optional(
        json!({"kind": "double", "infinite": true})
    )));
    // R's missing value, which an optional field admits.
    for ty in [every, json!({"kind": "integer"})] {
        assert!(field_constrains(ty.clone()), "{ty}");
        assert!(field_constrains(vec(ty.clone())), "{ty}");
        assert!(!field_constrains(optional(ty.clone())), "{ty}");
        assert!(!field_constrains(vec(optional(ty.clone()))), "{ty}");
    }
    // Rust's `bool` holds no missing value, and a vector of logicals does.
    let logical = || json!({"kind": "logical"});
    assert!(field_constrains(vec(logical())));
    assert!(field_constrains(
        json!({"kind": "matrix", "element": logical()})
    ));
    assert!(field_constrains(
        json!({"kind": "array", "element": logical()})
    ));
    assert!(!field_constrains(vec(optional(logical()))));
    for kind in ["logical", "character"] {
        assert!(!field_constrains(json!({"kind": kind})), "{kind}");
    }
}
