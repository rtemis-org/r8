//! Rule expressions as a typed syntax tree: every expression of the
//! conformance suites and the fixtures writes back as it was read, operations
//! read as calls of the dialect's operators, and each form outside the
//! dialect is refused at its path.

use std::path::{Path, PathBuf};

use rtemis_r8::ir::{Double, FieldPath, IrDocument, Logic, Number, Operator};
use rtemis_r8::semi_structured::JsonNumbers;
use rtemis_r8::tree::Tree;
use serde_json::{Value, json};

fn json_files(dir: &Path) -> Vec<PathBuf> {
    let mut out = Vec::new();
    for entry in std::fs::read_dir(dir).unwrap() {
        let path = entry.unwrap().path();
        if path.is_dir() {
            out.extend(json_files(&path));
        } else if path.extension().is_some_and(|e| e == "json") {
            out.push(path);
        }
    }
    out
}

/// Every expression: the value of a member named `invariant`, `expr`, or
/// `compute`, and of a member `when` beside `invariant`. A table column named
/// `when` is data.
fn expressions(v: &Value, out: &mut Vec<Value>) {
    match v {
        Value::Object(m) => {
            let rule = m.contains_key("invariant");
            for (k, x) in m {
                if matches!(k.as_str(), "invariant" | "expr" | "compute") || (rule && k == "when") {
                    out.push(x.clone());
                } else {
                    expressions(x, out);
                }
            }
        }
        Value::Array(a) => a.iter().for_each(|x| expressions(x, out)),
        _ => {}
    }
}

/// The expressions of the suites and the fixtures: each case's, with whether
/// the case expects errors, and each fixture's.
fn suite_expressions() -> Vec<(String, Value, bool)> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files = json_files(&root.join("../../../conformance"));
    files.extend(json_files(&root.join("tests/fixtures")));
    let mut out = Vec::new();
    for path in files
        .into_iter()
        .filter(|p| !p.to_string_lossy().ends_with(".schema.json"))
    {
        let v: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
        let cases = v["cases"]
            .as_array()
            .cloned()
            .unwrap_or_else(|| vec![v.clone()]);
        let shared = if v["cases"].is_array() {
            v["ir"].clone()
        } else {
            Value::Null
        };
        for c in cases.iter().chain([&shared]) {
            let refused =
                c["expect"].get("errors").is_some() || c["expect"].get("parse_error").is_some();
            let mut found = Vec::new();
            expressions(c, &mut found);
            out.extend(
                found
                    .into_iter()
                    .map(|e| (path.display().to_string(), e, refused)),
            );
        }
    }
    out
}

#[test]
fn every_expression_of_the_suites_writes_back_as_read() {
    let mut n = 0;
    for (path, e, refused) in suite_expressions() {
        let text = serde_json::to_string(&e).unwrap();
        match serde_json::from_str::<Logic>(&text) {
            Ok(logic) => {
                // The writer writes R8's JSON form, which reads back to the
                // same expression: a double in its shortest text and an
                // integer as `{"$integer": n}`.
                let written = serde_json::to_string(&logic).unwrap();
                let again: Logic = serde_json::from_str(&written).unwrap();
                assert_eq!(again, logic, "{path}: {text}");
                assert_eq!(Logic::from_value(&e).unwrap(), logic, "{path}");
                assert_eq!(logic.to_value().to_string(), written, "{path}");
                let tree = logic.to_tree();
                assert_eq!(
                    serde_json::to_string(&JsonNumbers(&tree)).unwrap(),
                    written,
                    "{path}"
                );
                n += 1;
            }
            Err(err) => assert!(refused, "{path}: {text} does not read: {err}"),
        }
    }
    assert!(n >= 60, "found {n} expressions");
}

#[test]
fn a_document_writes_back_as_read() {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/svm.ir.json");
    let v: Value = serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();
    let text = serde_json::to_string(&v).unwrap();
    let doc = IrDocument::from_json(&text, &rtemis_r8::rules::NoLookup).unwrap();
    assert_eq!(doc.to_json(&rtemis_r8::rules::NoLookup).unwrap(), text);
}

/// An operation reads as a call of an operator of the dialect, a path as
/// `val` of its names, `{"$integer": n}` as an integer, and a plain number as
/// a double.
/// spec: R8/class-system#rules
#[test]
fn operations_read_as_calls_of_the_dialect() {
    let read = |v: Value| -> Logic { serde_json::from_value(v).unwrap() };
    let path = |names: &[&str]| Logic::Path(FieldPath::new(names).unwrap());
    assert_eq!(read(json!({"val": ["a", "b"]})), path(&["a", "b"]));
    assert_eq!(read(json!({"val": ["a.b"]})), path(&["a.b"]));
    assert_eq!(read(json!({"val": [".x", "a b"]})), path(&[".x", "a b"]));
    let Logic::Call { op, args } = read(json!({"<": [{"val": ["a"]}, {"$integer": 1}]})) else {
        panic!("an operation")
    };
    assert_eq!((op, args.len()), (Operator::Lt, 2));
    assert_eq!(args[1], Logic::Integer(1));
    let one = Logic::Double(Double::constant(1.0).unwrap());
    for x in [json!(1), json!(1.0), json!(1e0)] {
        assert_eq!(read(x), one);
    }
    assert_eq!(read(json!({"$integer": 1.0})), Logic::Integer(1));
    let int = |n: i64| json!({"$integer": n});
    assert_eq!(read(int(2147483647)), Logic::Integer(i32::MAX));
    assert_eq!(read(int(-2147483647)), Logic::Integer(-i32::MAX));
    // A plain whole number beyond R8's integers is a double.
    assert_eq!(
        read(json!(3000000000_u64)),
        Logic::Double(Double::constant(3e9).unwrap())
    );
    for text in [
        r#"{"!":[{"val":["a"]}]}"#,
        r#"{"val":["a","b.c"]}"#,
        r#"{"+":[{"$integer":1},1,{"$integer":-2},0.5]}"#,
        r#"{"in":["a",["a","b"]]}"#,
        r#"[{"$integer":1},"x",null,true]"#,
    ] {
        let l: Logic = serde_json::from_str(text).unwrap();
        assert_eq!(serde_json::to_string(&l).unwrap(), text);
    }
    // Every operator reads back to its name.
    for name in [
        "===",
        "!==",
        "==",
        "non_decreasing",
        "is_variant",
        "levels",
        "dim",
    ] {
        assert_eq!(Operator::parse(name).map(Operator::as_str), Some(name));
    }
    assert_eq!(Operator::parse("nope"), None);
}

/// The reader refuses each form outside the dialect with its code at its JSON
/// Pointer, and reads on to find every one.
/// spec: R8/class-system#rules
#[test]
fn forms_outside_the_dialect_are_refused_at_their_paths() {
    let refused = |v: Value| -> Vec<(&'static str, String)> {
        let errors = Logic::from_value(&v).unwrap_err();
        errors.into_iter().map(|e| (e.code, e.path)).collect()
    };
    let one = |code: &'static str, path: &str| vec![(code, path.to_string())];
    assert_eq!(refused(json!({"nope": [1]})), one("rule_operator", "/nope"));
    assert_eq!(refused(json!({"a": 1, "b": 2})), one("rule_operation", ""));
    assert_eq!(refused(json!({})), one("rule_operation", ""));
    assert_eq!(
        refused(json!({"%": [5, 3]})),
        one("rule_truncated_remainder", "/%")
    );
    assert_eq!(refused(json!({"var": "a"})), one("rule_operator", "/var")); // rewrite-val: keep
    let path = json!({"path": ["a"]}); // rewrite-val: keep
    assert_eq!(refused(path), one("rule_operator", "/path"));
    assert_eq!(refused(json!({"val": []})), one("rule_path", "/val"));
    assert_eq!(refused(json!({"val": ["a", 1]})), one("rule_path", "/val"));
    assert_eq!(refused(json!({"val": [""]})), one("rule_path", "/val"));
    // `{"$integer": n}` whose `n` is no integer of R8, refused at its member
    // with the plain number's hint where `n` is a number.
    for n in [
        json!(3_000_000_000_u64),
        json!(1.5),
        json!("1"),
        json!(null),
    ] {
        let tag = json!({"<": [{"val": ["a"]}, {"$integer": n}]});
        assert_eq!(refused(tag), one("rule_number", "/</1/$integer"));
    }
    let e = &Logic::from_value(&json!({"$integer": 1.5})).unwrap_err()[0];
    assert_eq!(
        e.fault.hint_text(&rtemis_r8::problem::Neutral).as_deref(),
        Some("write `1.5`, a double")
    );
    let e = &Logic::from_value(&json!({"$integer": "1"})).unwrap_err()[0];
    assert_eq!(e.fault.received(&rtemis_r8::problem::Neutral), "a string");
    assert_eq!(e.fault.hint_text(&rtemis_r8::problem::Neutral), None);
    // JSONLogic's shorthand of one operand, of an operator and of `val`.
    let not = json!({"!": {"val": ["a"]}}); // rewrite-operands: keep
    let not_true = json!({"!": true}); // rewrite-operands: keep
    assert_eq!(refused(not.clone()), one("rule_operands_form", "/!"));
    assert_eq!(
        refused(json!({"val": "a"})),
        one("rule_operands_form", "/val")
    );
    assert_eq!(
        refused(json!({"and": [{"nope": [1]}, not_true, {"<": [{"val": ["a"]}, 1]}]})),
        vec![
            ("rule_operator", "/and/0/nope".to_string()),
            ("rule_operands_form", "/and/1/!".to_string()),
        ]
    );
    let e = &Logic::from_value(&not).unwrap_err()[0];
    assert_eq!(e.fault.received(&rtemis_r8::problem::Neutral), "an object");
    assert_eq!(
        e.fault.hint_text(&rtemis_r8::problem::Neutral).as_deref(),
        Some("write `{\"!\": [x]}`, the operand in an array")
    );
    let e = &Logic::from_value(&json!({"val": "age"})).unwrap_err()[0];
    assert_eq!(
        e.fault.hint_text(&rtemis_r8::problem::Neutral).as_deref(),
        Some("write `{\"val\": [\"age\"]}`, the operand in an array")
    );
    // A host's whole number beyond R8's integers, such as Python's `int`.
    let big = Tree::Num(Number::U64(3_000_000_000));
    let e = &rtemis_r8::rules::read(&big, "").unwrap_err()[0];
    assert_eq!(e.code, "rule_number");
    assert_eq!(
        e.fault.hint_text(&rtemis_r8::problem::Neutral).as_deref(),
        Some("write `3000000000.0`, a double")
    );
    // serde names the first refusal.
    let err = serde_json::from_value::<Logic>(not).unwrap_err();
    assert!(
        err.to_string().contains("[rule_operands_form at /!]"),
        "{err}"
    );
}

#[test]
fn an_expression_is_three_words() {
    assert_eq!(size_of::<Logic>(), 24);
    assert_eq!(size_of::<Option<Logic>>(), 24);
}
