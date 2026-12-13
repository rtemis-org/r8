//! `#[derive(R8)]`: the plan's Kernel and Svm declared in Rust produce the
//! same IR as the fixture, which the R declarations produce, and encode and
//! decode through the same validation.
#![cfg(feature = "macros")]

use std::collections::BTreeMap;

use rtemis_r8::R8;
use rtemis_r8::canonical::{normalize, to_document as write_doc};
use rtemis_r8::derive::{Bytes, Encode, R8 as _};
use rtemis_r8::ir::{IrDocument, TypeDef};
use rtemis_r8::rules::TypeLookup;
use serde_json::json;

/// Kernel function.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "rtemis", version = 1)]
enum Kernel {
    Linear,
    Rbf {
        /// Kernel width.
        #[r8(exclusive_min = 0)]
        gamma: f64,
    },
}

/// Support vector machine settings.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "rtemis", version = 1)]
#[r8(rule(
    id = "RBF_GAMMA",
    invariant = r#"{"<=": [{"val": ["kernel", "gamma"]}, 10.0]}"#,
    description = "gamma is at most 10."
))]
#[r8(rule(
    id = "RBF_COST",
    invariant = r#"{"<=": [{"val": ["cost"]}, 100.0]}"#,
    when = r#"{"is_variant": [{"val": ["kernel"]}, "Rbf"]}"#,
    description = "cost is at most 100 with the Rbf kernel."
))]
struct Svm {
    /// Cost of a margin violation.
    #[r8(exclusive_min = 0, default = "1.0")]
    cost: f64,
    /// Kernel function.
    #[r8(default = r#"{"type": "Linear"}"#)]
    kernel: Kernel,
    /// Case weights.
    #[r8(min = 0)]
    weights: Option<Vec<f64>>,
    /// Variables per split.
    #[r8(min = 1, context)]
    mtry: Option<i32>,
}

fn fixture() -> IrDocument {
    IrDocument::from_json(
        include_str!("fixtures/svm.ir.json"),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap()
}

#[test]
fn the_derived_declarations_equal_the_fixture() {
    let doc = fixture();
    assert_eq!(
        &Kernel::type_def(),
        doc.find(&Kernel::qualified_name()).unwrap()
    );
    assert_eq!(&Svm::type_def(), doc.find(&Svm::qualified_name()).unwrap());
    // Svm reaches Kernel, so its declarations hold both.
    let set = Svm::declarations();
    assert_eq!(set.documents().len(), 1);
    assert_eq!(set.documents()[0].types.len(), 2);
}

#[test]
fn values_encode_to_the_json_form_and_round_trip() {
    let svm = Svm {
        cost: 2.0,
        kernel: Kernel::Rbf { gamma: 0.5 },
        weights: Some(vec![1.0, 2.5]),
        mtry: None,
    };
    let v = svm.encode().unwrap();
    assert_eq!(
        v,
        json!({"cost": 2.0, "kernel": {"gamma": 0.5, "type": "Rbf"}, "weights": [1.0, 2.5], "mtry": null})
    );
    let text = svm.to_document().unwrap();
    // The document a derived value writes equals the one `canonical::to_document` writes
    // from the same JSON against the fixture's declarations.
    assert_eq!(
        text,
        write_doc(&v, &Svm::qualified_name(), &fixture()).unwrap()
    );
    assert_eq!(Svm::from_document(&text).unwrap(), svm);
    assert_eq!(
        Svm::decode(&normalize(&v, &Svm::qualified_name(), &fixture()).unwrap()).unwrap(),
        svm
    );
}

#[test]
fn rules_and_constraints_apply_to_derived_values() {
    let gamma = Svm {
        cost: 1.0,
        kernel: Kernel::Rbf { gamma: 20.0 },
        weights: None,
        mtry: None,
    };
    let errors = gamma.to_document().unwrap_err();
    assert_eq!(errors.len(), 1);
    assert_eq!(
        (
            errors[0].code,
            errors[0].rule.as_ref().map(|r| r.to_string())
        ),
        ("rule_violation", Some("RBF_GAMMA".to_string()))
    );
    let cost = Svm {
        cost: -1.0,
        kernel: Kernel::Linear,
        weights: None,
        mtry: Some(0),
    };
    let codes: Vec<_> = cost
        .to_document()
        .unwrap_err()
        .into_iter()
        .map(|e| (e.code, e.path))
        .collect();
    assert_eq!(
        codes,
        vec![
            ("below_min", "/cost".to_string()),
            ("below_min", "/mtry".to_string())
        ]
    );
}

#[test]
fn values_outside_the_r8_domain_do_not_encode() {
    let na = Svm {
        cost: 1.0,
        kernel: Kernel::Linear,
        weights: None,
        mtry: Some(i32::MIN),
    };
    assert_eq!(na.to_document().unwrap_err()[0].code, "encode_failed");
}

/// A unit-only enum and the remaining encodings.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
enum Figure {
    Circle,
    Square,
}

/// A struct holding every encoding.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 2)]
struct Every {
    flag: bool,
    small: u8,
    big: u64,
    #[r8(pattern = "^[a-z]+$")]
    word: String,
    #[r8(min_length = 1, unique)]
    tags: Vec<String>,
    counts: BTreeMap<String, i32>,
    shape: Figure,
    blob: Bytes,
    meta: serde_json::Value,
    inner: Option<Box<Every>>,
}

impl Encode for Box<Every> {
    fn field_type() -> rtemis_r8::ir::FieldType {
        Every::field_type()
    }
    fn encode(&self) -> Result<serde_json::Value, String> {
        self.as_ref().encode()
    }
    fn decode(v: &serde_json::Value) -> Result<Self, String> {
        Every::decode(v).map(Box::new)
    }
    fn register(set: &mut rtemis_r8::rules::DocumentSet) {
        Every::register(set);
    }
}

#[test]
fn every_encoding_round_trips_including_a_recursive_type() {
    let leaf = Every {
        flag: false,
        small: 7,
        big: 9_007_199_254_740_991,
        word: "leaf".into(),
        tags: vec!["a".into()],
        counts: BTreeMap::from([("x".to_string(), 1)]),
        shape: Figure::Square,
        blob: Bytes(vec![0, 1, 2, 250]),
        meta: json!({"any": [1, "two"]}),
        inner: None,
    };
    let root = Every {
        inner: Some(Box::new(leaf.clone())),
        shape: Figure::Circle,
        ..leaf.clone()
    };
    let text = root.to_document().unwrap();
    assert!(
        text.starts_with(r#"{"$type":"demo::Every","$types":{"demo::Every":2,"demo::Figure":1}"#),
        "{text}"
    );
    assert_eq!(Every::from_document(&text).unwrap(), root);
    let TypeDef::Enum(shape) = Figure::type_def() else {
        panic!()
    };
    assert_eq!(shape.variants.len(), 2);
    let bad = Every {
        word: "Leaf".into(),
        tags: vec![],
        ..leaf
    };
    let codes: Vec<_> = bad
        .to_document()
        .unwrap_err()
        .into_iter()
        .map(|e| (e.code, e.path))
        .collect();
    assert_eq!(
        codes,
        vec![
            ("pattern_mismatch", "/word".to_string()),
            ("length_below_min", "/tags".to_string())
        ]
    );
}

/// Ranges of a feature.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
struct Ranges {
    #[r8(min = 0)]
    start: i32,
}

/// Features: plain names, or ranges.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1, tag = "kind")]
enum Rows {
    Named { names: Vec<String> },
    Ranged(Ranges),
}

#[test]
fn a_newtype_variant_is_flattened_with_the_tag() {
    let r = Rows::Ranged(Ranges { start: 5 });
    assert_eq!(r.encode().unwrap(), json!({"start": 5, "kind": "Ranged"}));
    let text = r.to_document().unwrap();
    assert_eq!(
        text,
        r#"{"$type":"demo::Rows","$types":{"demo::Ranges":1,"demo::Rows":1},"$declarations":{"demo::Ranges":"sha256:0505c6a93c2e0acab524ef566e4c8e9d0d719473babaad92a4b3bb175b4ab416","demo::Rows":"sha256:62b5904511e294680cf2a5edb1e0ae2ff512804a34d97a009f1bef44f8a33390"},"start":5,"kind":"Ranged"}"#
    );
    assert_eq!(Rows::from_document(&text).unwrap(), r);
    let bad = Rows::Ranged(Ranges { start: -1 });
    assert_eq!(bad.to_document().unwrap_err()[0].code, "below_min");
    assert!(rtemis_r8::ir::check_document(&Rows::declarations().documents()[0]).is_empty());
}

/// A rule of each operator of one kind of operand, as the derive writes it.
#[derive(R8)]
#[r8(namespace = "operators", version = 1)]
#[r8(rule(invariant = r#"{"<": [{"abs": [{"val": ["x"]}]}, 10]}"#))]
#[r8(rule(
    invariant = r#"{"<": [{"sqrt": [{"exp": [{"log": [{"pmax": [{"val": ["x"]}, 1]}]}]}]}, 10]}"#
))]
#[r8(rule(invariant = r#"{"<": [{"pmin": [{"val": ["x"]}, 1]}, 2]}"#))]
#[r8(rule(invariant = r#"{"!": [{"is_na": [{"val": ["x"]}]}]}"#))]
#[r8(rule(invariant = r#"{"<": [{"nchar": [{"val": ["s"]}]}, 10]}"#))]
#[r8(rule(invariant = r#"{"<": [{"mean": [{"val": ["v"]}]}, {"sum": [{"val": ["v"]}]}]}"#))]
#[allow(dead_code)]
struct Operators {
    x: f64,
    s: String,
    v: Vec<f64>,
}

#[test]
fn a_derived_rule_takes_every_operator() {
    let set = Operators::declarations();
    assert_eq!(rtemis_r8::ir::check_document(&set.documents()[0]), vec![]);
}

/// Rules whose constants are `{"$integer": 10}` and `10`.
#[derive(R8)]
#[r8(namespace = "kinds", version = 1)]
#[r8(rule(invariant = r#"{"<": [{"val": ["n"]}, {"$integer": 10}]}"#))]
#[r8(rule(invariant = r#"{"<": [{"val": ["x"]}, 10]}"#))]
#[allow(dead_code)]
struct Kinds {
    n: i32,
    x: f64,
}

#[test]
fn a_derived_rule_reads_its_numbers_as_a_document_does() {
    use rtemis_r8::ir::Logic;
    let set = Kinds::declarations();
    let Some(TypeDef::Struct(s)) = set.documents()[0]
        .types
        .iter()
        .find(|t| t.name().as_str() == "Kinds")
        .cloned()
    else {
        panic!("Kinds is a struct")
    };
    let texts = [
        json!({"<": [{"val": ["n"]}, {"$integer": 10}]}),
        json!({"<": [{"val": ["x"]}, 10]}),
    ];
    for (rule, text) in s.rules.iter().zip(&texts) {
        assert_eq!(rule.invariant, Logic::from_value(text).unwrap());
    }
    let constant = |r: &Logic| match r {
        Logic::Call { args, .. } => args[1].clone(),
        other => panic!("{other:?} is no operation"),
    };
    assert_eq!(constant(&s.rules[0].invariant), Logic::Integer(10));
    assert!(matches!(constant(&s.rules[1].invariant), Logic::Double(_)));
}

/// Counts and amounts that admit another storage of a host.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
struct Admits {
    #[r8(min = 0, whole_doubles)]
    count: i32,
    #[r8(integers)]
    amount: Vec<f64>,
}

#[test]
fn whole_doubles_and_integers_are_members_of_the_derived_types() {
    let set = Admits::declarations();
    let doc = &set.documents()[0];
    let Some(TypeDef::Struct(s)) = doc.types.iter().find(|t| t.name().as_str() == "Admits") else {
        panic!("Admits is a struct")
    };
    let types: Vec<serde_json::Value> = s
        .fields
        .iter()
        .map(|f| serde_json::to_value(&f.ty).unwrap())
        .collect();
    assert_eq!(
        types,
        [
            json!({"kind": "integer", "min": 0, "whole_doubles": true}),
            json!({"kind": "vec", "element": {"kind": "double", "integers": true}}),
        ]
    );
}

#[test]
fn a_flag_of_another_storage_applies_to_its_own_kind() {
    use rtemis_r8::derive::{Constraints, constrain};
    use rtemis_r8::ir::{DoubleType, FieldType, IntegerType};
    let int = FieldType::Integer(IntegerType::default());
    let dbl = FieldType::Double(DoubleType::default());
    let whole = Constraints {
        whole_doubles: true,
        ..Default::default()
    };
    let integers = Constraints {
        integers: true,
        ..Default::default()
    };
    assert_eq!(
        constrain(dbl.clone(), whole, false).unwrap_err(),
        "`whole_doubles` applies to an integer field"
    );
    assert_eq!(
        constrain(int.clone(), integers, false).unwrap_err(),
        "`integers` applies to a double field"
    );
    assert!(matches!(
        constrain(int, whole, false).unwrap(),
        FieldType::Integer(IntegerType {
            whole_doubles: true,
            ..
        })
    ));
}
