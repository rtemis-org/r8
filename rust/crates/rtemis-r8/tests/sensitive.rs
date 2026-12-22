//! The values of `sensitive` fields and columns, withheld from every problem
//! that finds one: in a struct's field, in a table's column, and in a value
//! that a host checks alone under `Options::sensitive`.
//! spec: R8/class-system#validation

mod common;

use rtemis_r8::access::Json;
use rtemis_r8::ir::{FieldType, IrDocument, Literal, LiteralRef, check_document};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::Shown;
use rtemis_r8::validate::{Options, RuleCache, ValueError, check_field_access, validate};
use serde_json::json;

fn document() -> IrDocument {
    let doc: IrDocument = common::from_value(json!({
        "$ir": 1,
        "namespace": "ns",
        "types": [
            {
                "kind": "struct", "name": "Key", "description": "", "version": 1,
                "fields": [
                    {"name": "token", "type": {"kind": "character", "pattern": "^k-"}, "sensitive": true},
                    {"name": "n", "type": {"kind": "double", "max": 10.0}}
                ]
            },
            {
                "kind": "table", "name": "Keys", "description": "", "version": 1,
                "columns": [
                    {"name": "token", "type": {"kind": "character", "pattern": "^k-"}, "sensitive": true},
                    {"name": "n", "type": {"kind": "double", "max": 10.0}}
                ]
            }
        ]
    }), &rtemis_r8::rules::NoLookup)
    .unwrap();
    assert_eq!(check_document(&doc), vec![]);
    doc
}

/// Each problem's code, path, value found, and whether its message holds
/// `secret`.
fn found(errors: &[ValueError], secret: &str) -> Vec<(&'static str, String, Option<Shown>, bool)> {
    let mut out: Vec<_> = errors
        .iter()
        .map(|e| {
            (
                e.code,
                e.path.clone(),
                e.found.clone(),
                e.message.contains(secret),
            )
        })
        .collect();
    out.sort_by(|a, b| a.1.cmp(&b.1));
    out
}

#[test]
fn a_sensitive_fields_value_is_withheld_and_another_fields_is_shown() {
    let v = json!({"$type": "ns::Key", "token": "SECRET-1", "n": 11.0});
    let errors = validate(&v, &QualifiedName::parse("ns::Key").unwrap(), &document());
    let got = found(&errors, "SECRET");
    assert_eq!(got.len(), 2);
    assert_eq!(got[0].0, "above_max");
    assert_ne!(got[0].2, Some(Shown::Sensitive));
    assert_eq!(
        (got[1].0, got[1].1.as_str(), &got[1].2, got[1].3),
        ("pattern_mismatch", "/token", &Some(Shown::Sensitive), false)
    );
}

#[test]
fn a_sensitive_columns_cells_are_withheld_and_another_columns_are_shown() {
    let v = json!({
        "$type": "ns::Keys",
        "$length": 2,
        "token": ["k-1", "SECRET-2"],
        "n": [1.0, 11.0]
    });
    let errors = validate(&v, &QualifiedName::parse("ns::Keys").unwrap(), &document());
    let got = found(&errors, "SECRET");
    assert_eq!(got.len(), 2);
    let token = got.iter().find(|e| e.0 == "pattern_mismatch").unwrap();
    assert_eq!((&token.2, token.3), (&Some(Shown::Sensitive), false));
    let n = got.iter().find(|e| e.0 == "above_max").unwrap();
    assert_ne!(n.2, Some(Shown::Sensitive));
}

#[test]
fn a_value_checked_alone_as_a_sensitive_fields_is_withheld() {
    let ty: FieldType =
        serde_json::from_value(json!({"kind": "character", "pattern": "^k-"})).unwrap();
    let value = json!("SECRET-3");
    let check = |sensitive: bool| {
        check_field_access(
            Json::new(&value),
            &ty,
            &document(),
            &mut RuleCache::new(),
            Options {
                sensitive,
                ..Options::default()
            },
        )
        .errors
    };
    let withheld = found(&check(true), "SECRET");
    assert_eq!(withheld.len(), 1);
    assert_eq!(
        (&withheld[0].2, withheld[0].3),
        (&Some(Shown::Sensitive), false)
    );
    let shown = found(&check(false), "SECRET");
    assert_eq!(shown.len(), 1);
    assert!(shown[0].3);
}

/// The allowed value nearest to a mistyped one is the value itself, so that a
/// `sensitive` field withholds it with the value: of a set of values, of a
/// factor's levels, and of the database's zones. The allowed values, which the
/// declaration states, stay.
#[test]
fn the_nearest_allowed_value_of_a_sensitive_field_is_withheld() {
    let mistyped = Literal::Character("postive".into());
    let cells = Literal::List(Box::new([mistyped.clone()]));
    let time = Literal::Datetime {
        micros: 0,
        zone: Some("Europe/Pariss".into()),
    };
    for (ty, value, code) in [
        (
            json!({"kind": "character", "values": ["positive", "negative"]}),
            &mistyped,
            "not_in_values",
        ),
        (
            json!({"kind": "factor", "levels": ["positive", "negative"]}),
            &cells,
            "not_a_level",
        ),
        (json!({"kind": "posixct"}), &time, "zone_unknown"),
    ] {
        let ty: FieldType = serde_json::from_value(ty).unwrap();
        for sensitive in [true, false] {
            let options = Options {
                sensitive,
                ..Options::default()
            };
            let mut cache = RuleCache::new();
            let value = LiteralRef::new(value);
            let errors = check_field_access(value, &ty, &document(), &mut cache, options).errors;
            assert_eq!((errors.len(), errors[0].code), (1, code));
            let e = &errors[0];
            assert_eq!(e.message.contains("nearest"), !sensitive, "{}", e.message);
            assert_eq!(e.found == Some(Shown::Sensitive), sensitive, "{code}");
            assert!(e.nearest.is_none() || !sensitive, "{code}");
        }
    }
}

/// A document's text that is no date or date-time is the value found, not a
/// part of the requirement, so that a `sensitive` field withholds it.
#[test]
fn a_text_that_is_no_date_is_withheld_from_a_sensitive_field() {
    let value = json!("SECRET-4");
    for (kind, form) in [
        ("date", "a date of the form YYYY-MM-DD"),
        ("posixct", "a date-time of the form YYYY-MM-DDTHH"),
        (
            "civil_datetime",
            "a civil date-time of the form YYYY-MM-DDTHH",
        ),
    ] {
        let ty: FieldType = serde_json::from_value(json!({"kind": kind})).unwrap();
        for sensitive in [true, false] {
            let options = Options {
                sensitive,
                ..Options::default()
            };
            let mut cache = RuleCache::new();
            let errors =
                check_field_access(Json::new(&value), &ty, &document(), &mut cache, options).errors;
            assert_eq!(errors.len(), 1, "{kind}");
            assert!(errors[0].message.contains(form), "{}", errors[0].message);
            assert_eq!(errors[0].message.contains("SECRET-4"), !sensitive, "{kind}");
        }
    }
}

/// A rule that reads a `sensitive` field and fails to evaluate states the
/// operator and what it takes, and withholds every value it found.
#[test]
fn a_rule_error_over_a_sensitive_field_withholds_its_values() {
    let doc: IrDocument = common::from_value(json!({
        "$ir": 1,
        "namespace": "ns",
        "types": [{
            "kind": "struct", "name": "Note", "description": "", "version": 1,
            "fields": [
                {"name": "meta", "type": {"kind": "semi_structured"}, "sensitive": true},
                {"name": "open", "type": {"kind": "semi_structured"}}
            ],
            "rules": [
                {"id": "hidden", "invariant": {">": [{"val": ["meta"]}, 0]}, "description": "m"},
                {"id": "shown", "invariant": {">": [{"val": ["open"]}, 0]}, "description": "m"}
            ]
        }]
    }), &rtemis_r8::rules::NoLookup)
    .unwrap();
    assert_eq!(check_document(&doc), vec![]);
    let v = json!({"$type": "ns::Note", "meta": "SECRET-3", "open": "OPEN-3"});
    let errors = validate(&v, &QualifiedName::parse("ns::Note").unwrap(), &doc);
    let by_rule = |id: &str| {
        errors
            .iter()
            .find(|e| e.rule.as_ref().is_some_and(|r| r.as_str() == id))
            .unwrap()
    };
    let hidden = by_rule("hidden");
    assert_eq!(hidden.code, "rule_error");
    assert_eq!(hidden.message, "cannot compare <sensitive> and <sensitive>");
    assert_eq!(
        hidden.problem,
        Some(rtemis_r8::problem::Problem::Evaluation(Box::new(
            rtemis_r8::rules::EvalError::Incomparable {
                left: Shown::Sensitive,
                right: Shown::Sensitive,
            }
        )))
    );
    assert!(by_rule("shown").message.contains("OPEN-3"));
}
