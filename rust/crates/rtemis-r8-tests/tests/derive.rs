//! `#[derive(R8)]`: the plan's Kernel and Svm declared in Rust produce the
//! same IR as the fixture, which the R declarations produce, and encode and
//! decode through the same validation.

use std::collections::BTreeMap;

use rtemis_r8::R8;
use rtemis_r8::canonical::to_document as write_doc;
use rtemis_r8::derive::{Bytes, FieldValue, R8 as _};
use rtemis_r8::ir::{FieldType, IrDocument, TypeDef};
use rtemis_r8::name::Name;
use rtemis_r8::rules::{DocumentSet, TypeLookup};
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
    invariant = "kernel.gamma <= 10.0",
    description = "gamma is at most 10."
))]
#[r8(rule(
    id = "RBF_COST",
    invariant = "cost <= 100.0",
    when = r#"is_variant(kernel, "Rbf")"#,
    description = "cost is at most 100 with the Rbf kernel."
))]
struct Svm {
    /// Cost of a margin violation.
    #[r8(exclusive_min = 0, default = 1.0)]
    cost: f64,
    /// Kernel function.
    #[r8(default = Kernel::Linear)]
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
fn values_write_the_document_of_the_fixture_and_round_trip() {
    let svm = Svm {
        cost: 2.0,
        kernel: Kernel::Rbf { gamma: 0.5 },
        weights: Some(vec![1.0, 2.5]),
        mtry: None,
    };
    let v = json!({"cost": 2.0, "kernel": {"gamma": 0.5, "type": "Rbf"}, "weights": [1.0, 2.5], "mtry": null});
    let text = svm.to_document().unwrap();
    // The document a derived value writes equals the one `canonical::to_document` writes
    // from the value's JSON form against the fixture's declarations.
    assert_eq!(
        text,
        write_doc(&v, &Svm::qualified_name(), &fixture()).unwrap()
    );
    assert_eq!(Svm::from_document(&text).unwrap(), svm);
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
    meta: rtemis_r8::semi_structured::SemiStructured,
    inner: Option<Box<Every>>,
}

impl FieldValue for Box<Every> {
    fn field_type() -> rtemis_r8::ir::FieldType {
        Every::field_type()
    }
    fn to_literal(&self) -> Result<rtemis_r8::ir::Literal, String> {
        self.as_ref().to_literal()
    }
    fn from_literal(l: rtemis_r8::ir::Literal) -> Result<Self, String> {
        Every::from_literal(l).map(Box::new)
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
        meta: semi(&json!({"any": [1, "two"]})).unwrap(),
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
#[r8(rule(invariant = "abs(x) < 10.0"))]
#[r8(rule(invariant = "sqrt(exp(log(pmax(x, 1.0)))) < 10.0"))]
#[r8(rule(invariant = "pmin(x, 1.0) < 2.0"))]
#[r8(rule(invariant = "!is_missing(x)"))]
#[r8(rule(invariant = "n_chars(s) < 10.0"))]
#[r8(rule(invariant = "mean(v) < sum(v)"))]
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
#[r8(rule(invariant = "n < 10"))]
#[r8(rule(invariant = "x < 10.0"))]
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

#[path = "baseline/mod.rs"]
mod baseline;

/// Doubles that are not finite, and an option with a default.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
struct Odd {
    a: f64,
    #[r8(exclusive_min = -f64::INFINITY, exclusive_max = f64::INFINITY)]
    b: f64,
    #[r8(default = Some(1.0))]
    w: Option<f64>,
}

/// A chain of `n` values of `Every`, each holding the next.
fn chain(n: usize, leaf: &Every) -> Every {
    let mut x = leaf.clone();
    for _ in 1..n {
        x = Every {
            inner: Some(Box::new(x)),
            ..leaf.clone()
        };
    }
    x
}

/// A document at the depth limit writes and reads back, and one level beyond
/// it is refused as `too_deep` on the write and on the read. The thread of a test has 2 MiB
/// of stack, half of that of the module of a browser, so a level whose frames outgrow it
/// in a debug build aborts the test.
#[test]
fn the_paths_keep_the_depth_limit() {
    let leaf = Every {
        flag: false,
        small: 7,
        big: 9_007_199_254_740_991,
        word: "leaf".into(),
        tags: vec!["a".into()],
        counts: BTreeMap::from([("x".to_string(), 1)]),
        shape: Figure::Square,
        blob: Bytes(vec![0, 250]),
        meta: semi(&json!({"any": [1, "two"]})).unwrap(),
        inner: None,
    };
    let deepest = (1..200)
        .take_while(|&n| chain(n, &leaf).to_document().is_ok())
        .last()
        .unwrap();
    let x = chain(deepest, &leaf);
    let text = x.to_document().unwrap();
    assert_eq!(Every::from_document(&text), Ok(x));
    let written = chain(deepest + 1, &leaf).to_document().unwrap_err();
    assert_eq!(written[0].code, "too_deep");
    // The document one level deeper: the innermost `null` replaced by a leaf.
    let one = chain(1, &leaf).to_document().unwrap();
    let body = format!("{{{}", &one[one.find(r#""flag""#).unwrap()..]);
    let at = text.rfind(r#""inner":null"#).unwrap();
    let deeper = format!(
        "{}\"inner\":{body}{}",
        &text[..at],
        &text[at + r#""inner":null"#.len()..]
    );
    let refused = Every::from_document(&deeper).unwrap_err();
    assert_eq!(refused[0].code, "too_deep");
}

#[test]
fn the_baseline_holds() {
    let mut b = baseline::Baseline::new("derive");
    let svm = |cost: f64, kernel: Kernel, mtry: Option<i32>| Svm {
        cost,
        kernel,
        weights: Some(vec![1.0, 2.5]),
        mtry,
    };
    let text = b
        .write("svm", &svm(2.0, Kernel::Rbf { gamma: 0.5 }, None), None)
        .unwrap();
    b.read::<Svm>("svm read", &text, None);
    b.write(
        "svm gamma",
        &svm(1.0, Kernel::Rbf { gamma: 20.0 }, None),
        None,
    );
    b.write("svm cost", &svm(-1.0, Kernel::Linear, Some(0)), None);
    b.write("svm na", &svm(1.0, Kernel::Linear, Some(i32::MIN)), None);
    let svm_doc = |members: &str| {
        format!(
            r#"{{"$type": "rtemis::Svm", "$types": {{"rtemis::Kernel": 1, "rtemis::Svm": 1}}, {members}}}"#
        )
    };
    for (name, members) in [
        ("svm mtry 2.0", r#""cost": 2, "mtry": 2.0"#),
        (
            "svm members reordered",
            r#""mtry": 3, "kernel": {"type": "Rbf", "gamma": 1}, "cost": 2"#,
        ),
        ("svm member repeated", r#""cost": 2, "cost": 3"#),
        (
            "svm type inside a member",
            r#""kernel": {"$type": "rtemis::Kernel", "type": "Linear"}"#,
        ),
        ("svm nan cost", r#""cost": "NaN""#),
        ("svm unknown variant", r#""kernel": {"type": "Poly"}"#),
    ] {
        b.read::<Svm>(name, &svm_doc(members), None);
    }
    // The paths under given declarations: the type's own, none, and a
    // changed one.
    let x = svm(2.0, Kernel::Rbf { gamma: 0.5 }, None);
    let own = Svm::declarations();
    let text = b.write("svm in its declarations", &x, Some(&own)).unwrap();
    b.read::<Svm>("svm read in its declarations", &text, Some(&own));
    let none = DocumentSet::default();
    b.write("svm in no declarations", &x, Some(&none));
    b.read::<Svm>("svm read in no declarations", &text, Some(&none));
    let mut changed = Svm::declarations();
    let TypeDef::Struct(mut def) = Svm::type_def() else {
        panic!("a struct")
    };
    def.rules.clear();
    changed.put_type(&Name::new("rtemis").unwrap(), TypeDef::Struct(def));
    b.write("svm under a changed declaration", &x, Some(&changed));
    b.read::<Svm>(
        "svm read under a changed declaration",
        &text,
        Some(&changed),
    );
    let leaf = Every {
        flag: false,
        small: 7,
        big: 9_007_199_254_740_991,
        word: "leaf".into(),
        tags: vec!["a".into()],
        counts: BTreeMap::from([("x".to_string(), 1), ("y".to_string(), 2)]),
        shape: Figure::Square,
        blob: Bytes(vec![0, 1, 2, 250]),
        meta: semi(&json!({"any": [1, "two", 2.5, null, {"b": true}]})).unwrap(),
        inner: None,
    };
    let text = b.write("every", &chain(2, &leaf), None).unwrap();
    b.read::<Every>("every read", &text, None);
    b.read::<Every>(
        "every counts reordered",
        &text.replace(r#""x":1,"y":2"#, r#""y":2,"x":1"#),
        None,
    );
    b.write(
        "every invalid",
        &Every {
            word: "Leaf".into(),
            tags: vec![],
            ..leaf.clone()
        },
        None,
    );
    let deepest = (1..200)
        .take_while(|&n| chain(n, &leaf).to_document().is_ok())
        .last()
        .unwrap();
    b.case("every deepest chain", format!("  {deepest}"));
    b.write("every chain one deeper", &chain(deepest + 1, &leaf), None);
    let rows = Rows::Ranged(Ranges { start: 5 });
    let text = b.write("rows", &rows, None).unwrap();
    b.read::<Rows>("rows read", &text, None);
    b.write("rows invalid", &Rows::Ranged(Ranges { start: -1 }), None);
    b.write(
        "rows named",
        &Rows::Named {
            names: vec!["a".into()],
        },
        None,
    );
    b.write(
        "admits",
        &Admits {
            count: 3,
            amount: vec![1.0, 2.5],
        },
        None,
    );
    for (name, a, bb, w) in [
        ("odd nan", f64::NAN, 1.0, None),
        ("odd b nan", 1.0, f64::NAN, None),
        ("odd w nan", 1.0, 1.0, Some(f64::NAN)),
        ("odd inf", f64::INFINITY, -0.0, None),
        ("odd b inf", 1.0, f64::NEG_INFINITY, None),
    ] {
        b.write(name, &Odd { a, b: bb, w }, None);
    }
    let odd_doc = |members: &str| {
        format!(r#"{{"$type": "demo::Odd", "$types": {{"demo::Odd": 1}}, {members}}}"#)
    };
    for (name, members) in [
        ("odd read nan at a", r#""a": "NaN", "b": 1"#),
        ("odd read nan at b", r#""a": 1, "b": "NaN""#),
        ("odd read negative zero", r#""a": -0.0, "b": -0.0"#),
        ("odd read w null", r#""a": 1, "b": 1, "w": null"#),
        ("odd read w nan", r#""a": 1, "b": 1, "w": "NaN""#),
        ("odd read w absent", r#""a": 1, "b": 1"#),
    ] {
        b.read::<Odd>(name, &odd_doc(members), None);
    }
    // The core's impls at their edges.
    b.encode(i8::MIN);
    b.encode(i16::MAX);
    b.encode(i32::MIN);
    b.encode(i32::MAX);
    b.encode(u8::MAX);
    b.encode(u16::MAX);
    b.encode(u32::MAX);
    b.encode(9_007_199_254_740_991_i64);
    b.encode(9_007_199_254_740_992_i64);
    b.encode(i64::MIN);
    b.encode(9_007_199_254_740_992_u64);
    b.encode(f32::MAX);
    b.encode(-0.0_f64);
    b.encode(f64::NAN);
    b.encode(f64::INFINITY);
    b.encode(true);
    b.encode(String::from("a\u{0}b"));
    b.encode(Bytes(vec![0, 255]));
    b.encode(Vec::<f64>::new());
    b.encode(vec![Some(1), None]);
    b.encode(std::collections::HashMap::from([("b".to_string(), 1.5)]));
    b.encode(BTreeMap::from([("b".to_string(), 1), ("a".to_string(), 2)]));
    b.encode(semi(&json!({"z": 1, "a": [1.5, "x"]})).unwrap());
    for json in ["1.5", "-1", "9007199254740993", "1e300"] {
        b.decode::<i64>(json);
        b.decode::<u64>(json);
        b.decode::<u32>(json);
        b.decode::<i32>(json);
    }
    for json in ["16777217", "1e-50", "1e300", "\"NaN\""] {
        b.decode::<f32>(json);
        b.decode::<f64>(json);
    }
    b.decode::<u8>("256");
    b.decode::<i8>("-129");
    b.decode::<bool>("1");
    b.decode::<Bytes>("\"AAH/\"");
    b.decode::<Option<f64>>("null");
    b.decode::<Option<rtemis_r8::semi_structured::SemiStructured>>("null");
    b.check();
}

/// The typed form of `x` reads back as `x`, or refuses `x`.
fn same_forms<T: FieldValue + std::fmt::Debug + PartialEq>(x: T) {
    if let Ok(l) = x.to_literal() {
        assert_eq!(T::from_literal(l).unwrap(), x);
    }
}

/// The value of `type_semi_structured()` that `v`, its form in a document,
/// holds.
fn semi(v: &serde_json::Value) -> Result<rtemis_r8::semi_structured::SemiStructured, String> {
    let tree: rtemis_r8::tree::Tree =
        serde_json::from_value(v.clone()).map_err(|e| e.to_string())?;
    rtemis_r8::ir::Literal::from_tree(
        &tree,
        &FieldType::SemiStructured,
        &rtemis_r8::rules::NoLookup,
    )
    .map_err(|e| e.to_string())
    .and_then(|l| {
        rtemis_r8::semi_structured::SemiStructured::try_from(l).map_err(|e| e.to_string())
    })
}

#[test]
fn the_typed_form_of_each_core_type_reads_back() {
    same_forms(i8::MIN);
    same_forms(i16::MAX);
    same_forms(i32::MIN);
    same_forms(i32::MAX);
    same_forms(u8::MAX);
    same_forms(u16::MAX);
    same_forms(u32::MAX);
    same_forms(9_007_199_254_740_991_i64);
    same_forms(-9_007_199_254_740_991_i64);
    same_forms(9_007_199_254_740_992_i64);
    same_forms(9_007_199_254_740_992_u64);
    same_forms(f32::MAX);
    same_forms(0.1_f32);
    same_forms(-0.0_f64);
    same_forms(2.5_f64);
    same_forms(true);
    same_forms(String::from("é"));
    same_forms(String::from("a\u{0}b"));
    same_forms(Bytes(vec![0, 255]));
    same_forms(Vec::<f64>::new());
    same_forms(vec![Some(1), None]);
    same_forms(std::collections::HashMap::from([
        ("b".to_string(), 1.5),
        ("é".to_string(), 2.0),
        ("a".to_string(), 3.0),
    ]));
    same_forms(BTreeMap::from([("b".to_string(), 1), ("a".to_string(), 2)]));
    same_forms(Some(vec![Bytes(vec![1])]));
}

#[test]
fn the_typed_form_refuses_what_its_type_does_not_hold() {
    use rtemis_r8::ir::{Double, Literal};
    let d = |x: f64| Literal::Double(Double::value(x));
    let err = |r: Result<String, String>| r.unwrap_err();
    // A number that is not whole, beyond 2^53 - 1, or outside the type.
    assert_eq!(
        err(i64::from_literal(d(1.5)).map(|x| x.to_string())),
        "1.5 is not a whole number, which `i64` holds"
    );
    assert_eq!(
        err(i32::from_literal(d(1.5)).map(|x| x.to_string())),
        "1.5 is not a whole number, which `i32` holds"
    );
    assert_eq!(
        err(u64::from_literal(d(-1.0)).map(|x| x.to_string())),
        "-1 is outside the range of `u64`"
    );
    assert_eq!(
        err(u32::from_literal(d(4294967296.0)).map(|x| x.to_string())),
        "4294967296 is outside the range of `u32`"
    );
    assert_eq!(
        err(u8::from_literal(Literal::Integer(256)).map(|x| x.to_string())),
        "256 is outside the range of `u8`"
    );
    assert_eq!(
        err(i8::from_literal(Literal::Integer(-129)).map(|x| x.to_string())),
        "-129 is outside the range of `i8`"
    );
    assert_eq!(
        err(i64::from_literal(d(1e300)).map(|x| x.to_string())),
        "1e+300 is beyond 2^53 - 1, the range a double holds exactly"
    );
    assert_eq!(
        err(i64::from_literal(d(f64::NAN)).map(|x| x.to_string())),
        "NaN is not a whole number, which `i64` holds"
    );
    assert_eq!(
        err(i32::from_literal(d(-2147483648.0)).map(|x| x.to_string())),
        "-2147483648 is R's NA_integer_ and has no R8 form"
    );
    assert_eq!(
        i64::from_literal(d(-9_007_199_254_740_991.0)),
        Ok(-9_007_199_254_740_991)
    );
    assert_eq!(i32::from_literal(d(3.0)), Ok(3));
    // `i64::MIN` is refused, with its own text.
    assert_eq!(
        i64::MIN.to_literal().unwrap_err(),
        "-9223372036854775808 is beyond 2^53 - 1, the range a double holds exactly"
    );
    // A double that `f32` does not hold exactly.
    for (x, text) in [
        (16_777_217.0, "16777217"),
        (1e-50, "1e-50"),
        (1e300, "1e+300"),
    ] {
        assert_eq!(
            f32::from_literal(d(x)).unwrap_err(),
            format!("{text} is a double that `f32` does not hold exactly")
        );
    }
    assert_eq!(f32::from_literal(d(0.5)), Ok(0.5));
    assert_eq!(
        f32::from_literal(d(f64::NEG_INFINITY)),
        Ok(f32::NEG_INFINITY)
    );
    assert!(f32::from_literal(d(f64::NAN)).unwrap().is_nan());
    // A double that is not finite is a number of its type's literal, which
    // validation admits where the field's type does.
    assert_eq!(f64::INFINITY.to_literal(), Ok(d(f64::INFINITY)));
    assert_eq!(f64::NAN.to_literal(), Ok(d(f64::NAN)));
    // R's `NA_real_` is no `f64`; `-0.0` is written as `0.0`.
    let na = f64::from_bits(0x7FF0_0000_0000_07A2);
    assert!(
        na.to_literal()
            .unwrap_err()
            .starts_with("the value is R's NA_real_")
    );
    assert_eq!(
        (-0.0_f64).to_literal().map(|l| format!("{l:?}")),
        Ok(format!("{:?}", d(0.0)))
    );
    // A missing value is `Option`'s `None` alone.
    assert_eq!(
        f64::from_literal(Literal::Null),
        Err("a number".to_string())
    );
    assert_eq!(Option::<f64>::from_literal(Literal::Null), Ok(None));
}

#[test]
fn a_semi_structured_value_reads_and_writes_its_stored_form() {
    use rtemis_r8::ir::{Double, Literal};
    use rtemis_r8::semi_structured::SemiStructured;
    let d = |x: f64| Literal::Double(Double::value(x));
    let map = |m: Vec<(&str, Literal)>| {
        Literal::Map(
            m.into_iter()
                .map(|(k, v)| (Box::<str>::from(k), v))
                .collect(),
        )
    };
    let value = map(vec![
        ("a", Literal::Integer(-2_147_483_647)),
        (
            "b",
            Literal::List(Box::new([d(1.5), Literal::Null, Literal::Logical(true)])),
        ),
        ("é", map(vec![("k", Literal::Character("x".into()))])),
    ]);
    same_forms(SemiStructured::try_from(value).unwrap());
    same_forms(SemiStructured::try_from(Literal::Null).unwrap());
    // An integer writes as `{"$integer": n}`, and a plain number reads as a
    // double.
    let one = SemiStructured::try_from(Literal::Integer(1)).unwrap();
    assert_eq!(
        json!(
            one.as_literal()
                .to_tree(&FieldType::SemiStructured, &rtemis_r8::rules::NoLookup)
                .unwrap()
        ),
        json!({"$integer": 1})
    );
    assert_eq!(semi(&json!(1)).unwrap().as_literal(), &d(1.0));
    // A document's names are put into code-point order; a literal's are
    // checked as given.
    let read = semi(&json!({"b": 1, "a": 2})).unwrap();
    assert_eq!(read.as_literal(), &map(vec![("a", d(2.0)), ("b", d(1.0))]));
    assert_eq!(
        SemiStructured::from_literal(map(vec![("b", d(1.0)), ("a", d(2.0))])).unwrap_err(),
        "the key `a` follows `b`, which it precedes in code-point order"
    );
    assert_eq!(
        SemiStructured::from_literal(Literal::List(Box::new([Literal::Integer(i32::MIN)])))
            .unwrap_err(),
        "at `/0`: -2147483648 lies outside R8's integers, -2147483647 to 2147483647"
    );
    // A document's `null` at an `Option` is `None`, as for every type.
    assert_eq!(
        Option::<SemiStructured>::from_literal(Literal::Null),
        Ok(None)
    );
    assert_eq!(
        Some(SemiStructured::try_from(Literal::Null).unwrap()).to_literal(),
        Ok(Literal::Null)
    );
}

/// The errors of the typed literal `l` of `T`, by code, path, and sentence.
fn literal_errors<T: rtemis_r8::derive::R8>(
    l: &rtemis_r8::ir::Literal,
) -> Vec<(&'static str, String, String)> {
    rtemis_r8::validate::validate_field_access(
        rtemis_r8::ir::LiteralRef::new(l),
        &T::field_type(),
        &T::declarations(),
        &mut rtemis_r8::validate::RuleCache::new(),
    )
    .into_iter()
    .map(|e| {
        let sentence = e.sentence(&rtemis_r8::problem::Neutral).unwrap_or_default();
        (e.code, e.path, sentence)
    })
    .collect()
}

#[test]
fn a_typed_literal_holds_each_member_once_in_declared_order() {
    use rtemis_r8::ir::Literal;
    let svm = Svm {
        cost: 2.0,
        kernel: Kernel::Linear,
        weights: None,
        mtry: Some(3),
    };
    let Ok(Literal::Record(m)) = svm.to_literal() else {
        panic!("a struct's literal is a record")
    };
    let names: Vec<&str> = m.iter().map(|(k, _)| &**k).collect();
    assert_eq!(names, ["cost", "kernel", "weights", "mtry"]);
    assert_eq!(m[2].1, Literal::Null, "a `None` field is a member");
    assert!(literal_errors::<Svm>(&Literal::Record(m.clone())).is_empty());
    // A member omitted keeps the others in order.
    let omitted: Vec<_> = m
        .iter()
        .filter(|(k, _)| &**k != "kernel")
        .cloned()
        .collect();
    assert!(literal_errors::<Svm>(&Literal::Record(omitted.into())).is_empty());
    // Out of order: the member that follows one declared after it.
    let mut swapped = m.to_vec();
    swapped.swap(0, 1);
    assert_eq!(
        literal_errors::<Svm>(&Literal::Record(swapped.into())),
        [(
            "member_out_of_order",
            "/cost".to_string(),
            "`/cost` follows the member `kernel`, which `rtemis::Svm` declares after it."
                .to_string()
        )]
    );
    // Repeated, apart: the second.
    let mut twice = m.to_vec();
    twice.push(m[0].clone());
    assert_eq!(
        literal_errors::<Svm>(&Literal::Record(twice.into())),
        [(
            "member_repeated",
            "/cost".to_string(),
            "`/cost` appears twice in the value of `rtemis::Svm`.".to_string()
        )]
    );
    // A document's members read in any order: the baseline's case
    // "svm members reordered".
}

#[test]
fn a_variant_holds_the_payload_of_its_kind() {
    use rtemis_r8::ir::{Literal, VariantValue};
    let r = Rows::Ranged(Ranges { start: 5 });
    let l = r.to_literal().unwrap();
    let Literal::Variant {
        name,
        value: VariantValue::Newtype(m),
    } = &l
    else {
        panic!("a newtype variant's literal: {l:?}")
    };
    assert!(literal_errors::<Rows>(&l).is_empty());
    assert_eq!(Rows::from_literal(l.clone()), Ok(r));
    let as_struct = Literal::Variant {
        name: name.clone(),
        value: VariantValue::Struct(m.clone()),
    };
    assert_eq!(
        literal_errors::<Rows>(&as_struct)
            .into_iter()
            .map(|(c, p, _)| (c, p))
            .collect::<Vec<_>>(),
        [("type_mismatch", String::new())]
    );
    assert_eq!(
        Rows::from_literal(as_struct),
        Err("the variant `Ranged` is not a value of `demo::Rows`".to_string())
    );
    assert_eq!(
        Rows::from_literal(Literal::Null),
        Err("null is not a value of `demo::Rows`".to_string())
    );
}

/// A chain whose default tail holds a value of its own type.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
struct Link {
    value: f64,
    #[r8(default = vec![Link { value: 0.0, tail: vec![] }])]
    tail: Vec<Link>,
}

/// A default of the type that the field reaches back to is the literal of
/// the expression, built without a lookup of the declarations, and the
/// declaration builds once each time it is asked.
#[test]
fn a_default_of_a_recursive_type_is_its_expressions_literal() {
    let TypeDef::Struct(def) = Link::type_def() else {
        panic!("a struct");
    };
    let leaf = vec![Link {
        value: 0.0,
        tail: vec![],
    }];
    assert_eq!(
        def.fields[1].default.as_deref(),
        Some(&leaf.to_literal().unwrap())
    );
    assert_eq!(Link::type_def(), TypeDef::Struct(def));
    let set = Link::declarations();
    assert!(set.find(&Link::qualified_name()).is_some());
}

/// An option of a vector with a default beside `null`.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
struct Weighted {
    #[r8(default = Some(vec![1.0]))]
    w: Option<Vec<f64>>,
}

/// The declaration that a derive builds passes the check of every
/// declaration: a field that is an option of a vector takes no default but
/// `null`.
#[test]
fn a_derived_option_of_a_vector_takes_no_default() {
    let codes = |set: &DocumentSet| -> Vec<(&str, String)> {
        let errors = rtemis_r8::ir::check_document(&set.documents()[0]);
        errors.iter().map(|e| (e.code, e.path.clone())).collect()
    };
    assert_eq!(
        codes(&Weighted::declarations()),
        [("option_default", "/types/0/fields/0/default".to_string())]
    );
    assert_eq!(codes(&Odd::declarations()), []);
}

#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
struct Pin {
    #[r8(sensitive, default = i32::MIN)]
    pin: i32,
}

#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
struct Count {
    #[r8(default = i32::MIN)]
    n: i32,
}

/// A default without a literal panics when the declaration builds, naming
/// the field, and withholds the value of a sensitive field.
#[test]
fn a_default_without_a_literal_panics_and_withholds_a_sensitive_value() {
    let message = |f: fn() -> TypeDef| {
        let p = std::panic::catch_unwind(f).unwrap_err();
        p.downcast_ref::<String>().unwrap().clone()
    };
    assert_eq!(
        message(Pin::type_def),
        "the default of field `pin`: the value is refused, and withheld since the field is sensitive"
    );
    assert_eq!(
        message(Count::type_def),
        "the default of field `n`: -2147483648 is R's NA_integer_ and has no R8 form"
    );
    let _ = (Pin { pin: 1 }, Count { n: 1 });
}

/// A parameter's default is the literal of its value, the null of an option
/// included, since a parameter without a default is required; a value
/// without a literal panics, naming the parameter.
#[test]
fn a_parameters_default_is_its_values_literal() {
    use rtemis_r8::derive::param_default;
    use rtemis_r8::ir::Literal;
    assert_eq!(*param_default("by", 1.0_f64), 1.0_f64.to_literal().unwrap());
    assert_eq!(
        *param_default::<Option<f64>>("frame", None),
        Literal::Missing
    );
    let p = std::panic::catch_unwind(|| param_default("n", i32::MIN)).unwrap_err();
    assert_eq!(
        p.downcast_ref::<String>().unwrap(),
        "the default of parameter `n`: -2147483648 is R's NA_integer_ and has no R8 form"
    );
}
