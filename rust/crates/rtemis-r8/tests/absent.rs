//! `null` at a field of a type other than `type_option()`: the problem
//! `missing_value`, whose suggestion at a field with a default is to omit the
//! member, as in a document of a call. The codes and paths of every case are
//! in `conformance/decode/defaults.json`.
//! spec: R8/class-system#validation

mod common;

use rtemis_r8::ir::{IrDocument, check_document};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::Neutral;
use rtemis_r8::validate::validate;
use serde_json::json;

fn document() -> IrDocument {
    let doc: IrDocument = common::from_value(
        json!({
            "$ir": 1,
            "namespace": "ns",
            "types": [
                {
                    "kind": "struct", "name": "S", "description": "", "version": 1,
                    "fields": [
                        {"name": "b", "type": {"kind": "double"}, "default": 1.5},
                        {"name": "n", "type": {"kind": "double"}}
                    ]
                }
            ]
        }),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    assert_eq!(check_document(&doc), vec![]);
    doc
}

#[test]
fn null_at_a_field_with_a_default_suggests_the_member_omitted() {
    let v = json!({"b": null, "n": null});
    let errors = validate(&v, &QualifiedName::parse("ns::S").unwrap(), &document());
    let mut got: Vec<_> = errors
        .iter()
        .map(|e| {
            let words = e.suggestion.as_ref().map(|a| a.text(&Neutral));
            (e.code, e.path.as_str(), words)
        })
        .collect();
    got.sort();
    assert_eq!(
        got,
        vec![
            (
                "missing_value",
                "/b",
                Some("omit `b` to take its default".to_string())
            ),
            ("missing_value", "/n", None),
        ]
    );
    // The sentence states the omission as an action, not as a nearest value.
    let b = errors.iter().find(|e| e.path == "/b").unwrap();
    assert_eq!(
        b.message,
        "`/b` must be a value of type double; omit `b` to take its default."
    );
}

#[test]
fn an_omitted_member_takes_the_default_or_is_missing() {
    let v = json!({});
    let errors = validate(&v, &QualifiedName::parse("ns::S").unwrap(), &document());
    let got: Vec<_> = errors.iter().map(|e| (e.code, e.path.as_str())).collect();
    assert_eq!(got, vec![("missing_field", "/n")]);
}
