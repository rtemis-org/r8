//! The permissions of `validate::Options` that discard part of a host form:
//! `drop_members` drops the members of a struct that are not its fields, which
//! are refused otherwise. `remove_attributes` reads a form past attributes that
//! JSON does not carry; the R tests check it (`test-163-conversion-messages.R`).
//!
//! spec: R8/class-system#validation

use rtemis_r8::access::Json;
use rtemis_r8::ir::IrDocument;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::DocumentSet;
use rtemis_r8::validate::{Converted, Options, RuleCache, check_access};
use serde_json::json;

fn docs() -> DocumentSet {
    let doc = json!({
        "$ir": 1, "namespace": "ns",
        "types": [
            {"kind": "struct", "name": "Visit", "description": "", "version": 1,
             "fields": [{"name": "x", "type": {"kind": "double"}, "description": ""},
                        {"name": "site", "type": {"kind": "option", "inner": {"kind": "character"}},
                         "default": null, "description": ""}]}
        ],
        "traits": [], "impls": []
    });
    DocumentSet::from(vec![
        IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup).unwrap(),
    ])
}

#[test]
fn a_member_that_is_not_a_field_is_refused_or_dropped_under_drop_members() {
    let docs = docs();
    let q = QualifiedName::parse("ns::Visit").unwrap();
    let value = json!({"x": 1.0, "sitee": "a"});
    let check = |options: Options| {
        check_access(Json::new(&value), &q, &docs, &mut RuleCache::new(), options)
    };
    let refused = check(Options::default());
    assert_eq!(refused.errors.len(), 1);
    assert_eq!(refused.errors[0].code, "unknown_field");
    assert_eq!(refused.errors[0].path, "/sitee");
    assert_eq!(refused.errors[0].nearest.as_deref(), Some("site"));
    assert!(refused.changes.is_empty());
    let dropped = check(Options {
        drop_members: true,
        ..Default::default()
    });
    assert!(dropped.errors.is_empty());
    assert_eq!(dropped.changes.len(), 1);
    let c = &dropped.changes[0];
    assert_eq!((c.code, c.path.as_str()), ("members_dropped", "/sitee"));
    assert_eq!(c.converted, Converted::Member);
    assert!(c.is_permitted());
    // The other fields are checked as before.
    let bad = json!({"x": "a", "zzz": 1});
    let checked = check_access(
        Json::new(&bad),
        &q,
        &docs,
        &mut RuleCache::new(),
        Options {
            drop_members: true,
            ..Default::default()
        },
    );
    assert_eq!(checked.errors.len(), 1);
    assert_eq!(checked.errors[0].path, "/x");
}
