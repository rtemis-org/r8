//! A struct type compiled once: a validation that takes the rules of a
//! struct, and of each variant of an enum, from the lookup's compiled types
//! ([`Snapshot`]) gives the same errors as one that compiles them for the
//! call, over every case of the conformance corpus whose operation is
//! `decode`; the members of a value are found in place, or by the positions
//! of the compiled fields when they are out of order; a rule reads its fields
//! by position, confirmed by name, and compares strings in place; the
//! registry compiles a type again after a declaration; and a construction by
//! the fields given gives the errors of the whole value with its defaults,
//! with the faults of the defaults found in the state of the registry; a
//! change of a valid value by the fields changed gives the errors of the whole
//! new value; a pattern, and the rules of a table type, compile once, with
//! their type, and the rules of a table field with its object; and the types
//! of a `.r8d` file compile once, over the file's lookup.
//! spec: R8/class-system#validation

mod common;

use std::path::{Path, PathBuf};
use std::sync::Arc;

use rtemis_r8::access::Json;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::ir::{IrDocument, TypeDef};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::{DocumentSet, TypeLookup};
use rtemis_r8::validate::{
    Options, RuleCache, ValueError, check_access, check_change, check_construction,
    validate_with_cache,
};
use serde_json::{Value, json};

/// Every suite of the corpus, by path.
fn suites(dir: &Path, out: &mut Vec<PathBuf>) {
    for entry in std::fs::read_dir(dir).unwrap() {
        let p = entry.unwrap().path();
        if p.is_dir() {
            suites(&p, out);
        } else if p.extension().is_some_and(|e| e == "json")
            && p.file_name().is_some_and(|n| n != "corpus.schema.json")
        {
            out.push(p);
        }
    }
}

/// The suite's `ir`: one IR document or an array of them.
fn documents(ir: &Value) -> DocumentSet {
    let docs = match ir {
        Value::Array(a) => a.iter().collect(),
        one => vec![one],
    };
    DocumentSet::from(
        docs.into_iter()
            .map(|d| IrDocument::from_json(&d.to_string(), &rtemis_r8::rules::NoLookup).unwrap())
            .collect::<Vec<_>>(),
    )
}

#[test]
fn compiled_types_give_the_errors_of_a_compile_for_the_call() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../conformance");
    let mut paths = Vec::new();
    suites(&root, &mut paths);
    paths.sort();
    let mut compared = 0;
    for path in paths {
        let suite: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
        let Some(ir) = suite.get("ir") else { continue };
        let plain = documents(ir);
        let snapshot = Snapshot::new(Arc::new(documents(ir)));
        for case in suite["cases"].as_array().unwrap() {
            if case["op"] != "decode" {
                continue;
            }
            let ty = QualifiedName::parse(case["type"].as_str().unwrap()).unwrap();
            let input = &case["input"];
            let mut cache = rtemis_r8::validate::RuleCache::new();
            let want = validate_with_cache(input, &ty, &plain, &mut cache);
            // Twice, so the second validation reads the slots the first one
            // filled.
            for _ in 0..2 {
                let mut cache = rtemis_r8::validate::RuleCache::new();
                let got = validate_with_cache(input, &ty, &snapshot, &mut cache);
                assert_eq!(got, want, "{}: {}", path.display(), case["id"]);
            }
            compared += 1;
        }
    }
    assert!(compared > 200, "{compared} decode cases compared");
}

/// The struct `name` of one field `n`, whose rule is `n > least`.
fn struct_type(name: &str, least: f64) -> TypeDef {
    common::from_value(
        json!({
            "kind": "struct", "name": name, "description": "", "version": 1,
            "fields": [{"name": "n", "type": {"kind": "double"}}],
            "rules": [{"invariant": {">": [{"val": ["n"]}, least]}}]
        }),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap()
}

#[test]
fn a_declaration_compiles_the_type_again() {
    let registry = Registry::new();
    let ns = Name::new("ns").unwrap();
    let q = QualifiedName::parse("ns::S").unwrap();
    registry.declare_type(&ns, struct_type("S", 0.0)).unwrap();
    let before = registry.snapshot();
    let codes = |s: &Snapshot, n: f64| -> Vec<&'static str> {
        let mut cache = rtemis_r8::validate::RuleCache::new();
        validate_with_cache(&json!({"n": n}), &q, s, &mut cache)
            .into_iter()
            .map(|e| e.code)
            .collect()
    };
    assert_eq!(codes(&before, -1.0), vec!["rule_violation"]);
    assert_eq!(codes(&before, 1.0), Vec::<&str>::new());
    assert!(before.compiled(&q).is_some());
    registry.declare_type(&ns, struct_type("S", 2.0)).unwrap();
    let after = registry.snapshot();
    assert_eq!(codes(&after, 1.0), vec!["rule_violation"]);
    // The earlier snapshot keeps its declarations and its compiled type.
    assert_eq!(codes(&before, 1.0), Vec::<&str>::new());
}

/// The code and the path of each error of `v` as a value of `ns::S`, whose
/// fields are `a`, `b`, and `c`, through `lookup`.
fn members_errors(v: &Value, lookup: &dyn TypeLookup) -> Vec<(&'static str, String)> {
    let q = QualifiedName::parse("ns::S").unwrap();
    let mut cache = rtemis_r8::validate::RuleCache::new();
    validate_with_cache(v, &q, lookup, &mut cache)
        .into_iter()
        .map(|e| (e.code, e.path))
        .collect()
}

#[test]
fn members_in_place_out_of_order_and_unknown_give_the_same_errors() {
    let doc = json!({
        "$ir": 1, "namespace": "ns",
        "types": [{
            "kind": "struct", "name": "S", "description": "", "version": 1,
            "fields": [
                {"name": "a", "type": {"kind": "double"}},
                {"name": "b", "type": {"kind": "double"}},
                {"name": "c", "type": {"kind": "double"}}
            ],
            "rules": [{"invariant": {"<": [{"val": ["a"]}, {"val": ["c"]}]}}]
        }]
    });
    let plain = documents(&doc);
    let snapshot = Snapshot::new(Arc::new(documents(&doc)));
    let at = |code: &'static str, p: &str| (code, p.to_string());
    let cases = [
        (json!({"a": 1, "b": 2, "c": 3}), vec![]),
        (json!({"c": 3, "a": 1, "b": 2}), vec![]),
        (json!({"a": 1, "c": 3}), vec![at("missing_field", "/b")]),
        (
            json!({"a": 1, "b": 2, "c": 3, "d": 4}),
            vec![at("unknown_field", "/d")],
        ),
        (
            json!({"d": 4, "a": 3, "b": 2, "c": 1}),
            vec![at("unknown_field", "/d"), at("rule_violation", "")],
        ),
        (
            json!({"a": 1, "x": 0, "c": 3}),
            vec![at("unknown_field", "/x"), at("missing_field", "/b")],
        ),
    ];
    for (v, want) in cases {
        let got = members_errors(&v, &plain);
        assert_eq!(got, want, "{v}");
        assert_eq!(members_errors(&v, &snapshot), got, "{v}");
    }
    let q = QualifiedName::parse("ns::S").unwrap();
    let o = snapshot.compiled(&q).unwrap().object(0).unwrap();
    assert_eq!(
        ["a", "b", "c", "d"].map(|k| o.position(k)),
        [Some(0), Some(1), Some(2), None]
    );
}

/// The codes of the errors of `v` as a value of `ns::P`, with its rule at
/// `rule_index`, through `lookup`.
fn rule_codes(v: &Value, lookup: &dyn TypeLookup) -> Vec<(&'static str, Option<usize>)> {
    let q = QualifiedName::parse("ns::P").unwrap();
    let mut cache = rtemis_r8::validate::RuleCache::new();
    validate_with_cache(v, &q, lookup, &mut cache)
        .into_iter()
        .map(|e| (e.code, e.rule_index))
        .collect()
}

#[test]
fn a_rule_reads_fields_by_position_and_compares_strings_in_place() {
    let doc = json!({
        "$ir": 1, "namespace": "ns",
        "types": [
            {
                "kind": "struct", "name": "Inner", "description": "", "version": 1,
                "fields": [
                    {"name": "a", "type": {"kind": "double"}},
                    {"name": "b", "type": {"kind": "character"}}
                ]
            },
            {
                "kind": "struct", "name": "P", "description": "", "version": 1,
                "fields": [
                    {"name": "s", "type": {"kind": "character"}},
                    {"name": "t", "type": {"kind": "character"}},
                    {"name": "inner", "type": {"kind": "named", "name": "ns::Inner"}},
                    {"name": "o", "type": {"kind": "option", "inner": {"kind": "character"}}, "default": null}
                ],
                "rules": [
                    {"invariant": {"!==": [{"val": ["inner", "b"]}, {"val": ["s"]}]}},
                    {"invariant": {"or": [
                        {"===": [{"val": ["s"]}, "apple"]},
                        {"===": ["pear", {"val": ["t"]}]}
                    ]}},
                    {"invariant": {"!==": [{"val": ["o"]}, "none"]}},
                    {"invariant": {"!==": [{"val": ["s"]}, {"val": ["t"]}]}}
                ]
            }
        ]
    });
    let plain = documents(&doc);
    let snapshot = Snapshot::new(Arc::new(documents(&doc)));
    let inner = |b: &str| json!({"a": 1.0, "b": b});
    let cases = [
        // Every rule holds; `o` absent makes the third hold.
        (
            json!({"s": "apple", "t": "pear", "inner": inner("fig")}),
            vec![],
        ),
        // The members out of order: each is found by name.
        (
            json!({"inner": inner("fig"), "t": "pear", "o": "x", "s": "apple"}),
            vec![],
        ),
        // `inner.b` equals `s`, and `s` equals `t`.
        (
            json!({"s": "pear", "t": "pear", "inner": inner("pear")}),
            vec![("rule_violation", Some(0)), ("rule_violation", Some(3))],
        ),
        // Neither `s` nor `t` is the literal.
        (
            json!({"s": "kiwi", "t": "plum", "inner": inner("fig")}),
            vec![("rule_violation", Some(1))],
        ),
        // Strings beyond ASCII, and an option equal to the literal.
        (
            json!({"s": "é", "t": "é", "inner": inner("fig"), "o": "none"}),
            vec![
                ("rule_violation", Some(1)),
                ("rule_violation", Some(2)),
                ("rule_violation", Some(3)),
            ],
        ),
    ];
    for (v, want) in cases {
        let got = rule_codes(&v, &plain);
        assert_eq!(got, want, "{v}");
        assert_eq!(rule_codes(&v, &snapshot), got, "{v}");
    }
}

/// The fields of `ns::C`, a struct of a required field, fields with defaults
/// of each kind, one of them `sensitive`, and an option, with rules over each
/// set of them.
fn construction_doc() -> Value {
    json!({
        "$ir": 1, "namespace": "ns",
        "types": [
            {
                "kind": "struct", "name": "Inner", "description": "", "version": 1,
                "fields": [{"name": "x", "type": {"kind": "double", "min": 0.0}}]
            },
            {
                "kind": "struct", "name": "C", "description": "", "version": 1,
                "fields": [
                    {"name": "r", "type": {"kind": "double"}},
                    {"name": "d", "type": {"kind": "double", "min": 0.0, "max": 1.0}, "default": 0.5},
                    {"name": "s", "type": {"kind": "character", "pattern": "^[a-z]+$"}, "default": "abc", "sensitive": true},
                    {"name": "o", "type": {"kind": "option", "inner": {"kind": "integer"}}},
                    {"name": "inner", "type": {"kind": "named", "name": "ns::Inner"}, "default": {"x": 2.0}},
                    {"name": "k", "type": {"kind": "integer"}, "default": 3}
                ],
                "rules": [
                    {"invariant": {"<": [{"val": ["r"]}, {"val": ["k"]}]}},
                    {"invariant": {">": [{"val": ["k"]}, 0]}},
                    {"invariant": {"<=": [{"val": ["d"]}, 0.9]}},
                    {"invariant": {"!==": [{"val": ["s"]}, "zzz"]}},
                    {"invariant": {">": [{"val": ["o"]}, 1]}},
                    {"invariant": {"<": [{"val": ["inner", "x"]}, {"val": ["k"]}]}}
                ]
            }
        ]
    })
}

/// Values of the fields of `ns::C`, in its order, that a call or a change
/// gives: each valid; each failing its field's type or constraint; and each
/// valid for its field and violating a rule.
fn field_sets() -> [[Value; 6]; 3] {
    [
        [
            json!(0.5),
            json!(0.8),
            json!("xyz"),
            json!(5),
            json!({"x": 1.0}),
            json!(7),
        ],
        [
            json!("a"),
            json!(2.0),
            json!("ABC"),
            json!(1.5),
            json!({"x": -1.0}),
            json!("k"),
        ],
        [
            json!(9.0),
            json!(0.95),
            json!("zzz"),
            json!(0),
            json!({"x": 8.0}),
            json!(0),
        ],
    ]
}

/// The errors of a check of `v` as a value of `q`: of a construction whose
/// call gives `given`, or of the whole value.
fn checked(
    v: &Value,
    q: &QualifiedName,
    given: Option<&[bool]>,
    lookup: &dyn TypeLookup,
) -> Vec<ValueError> {
    let mut cache = RuleCache::new();
    let c = match given {
        Some(g) => check_construction(Json::new(v), q, g, lookup, &mut cache, Options::default()),
        None => check_access(Json::new(v), q, lookup, &mut cache, Options::default()),
    };
    c.errors
}

#[test]
fn a_construction_by_the_fields_given_gives_the_errors_of_the_whole_value() {
    let doc = construction_doc();
    let plain = documents(&doc);
    let snapshot = Snapshot::new(Arc::new(documents(&doc)));
    let q = QualifiedName::parse("ns::C").unwrap();
    let names = ["r", "d", "s", "o", "inner", "k"];
    let defaults = [
        json!(null),
        json!(0.5),
        json!("abc"),
        json!(null),
        json!({"x": 2.0}),
        json!(3),
    ];
    let sets = field_sets();
    let mut compared = 0;
    for set in &sets {
        for mask in 0u32..(1 << names.len()) {
            let given: Vec<bool> = (0..names.len()).map(|i| mask & (1 << i) != 0).collect();
            let mut v = serde_json::Map::new();
            for (i, n) in names.iter().enumerate() {
                let x = if given[i] { &set[i] } else { &defaults[i] };
                if !x.is_null() {
                    v.insert(n.to_string(), x.clone());
                }
            }
            let v = Value::Object(v);
            let whole = checked(&v, &q, None, &plain);
            assert_eq!(checked(&v, &q, None, &snapshot), whole, "{v}");
            // Twice, so the second reads the slot that the first filled.
            for _ in 0..2 {
                assert_eq!(
                    checked(&v, &q, Some(&given), &snapshot),
                    whole,
                    "{v} {given:?}"
                );
            }
            compared += 1;
        }
    }
    assert_eq!(compared, 3 * 64);
    // The compile reads the positions of the fields of each rule.
    let o = snapshot.compiled(&q).unwrap().object(0).unwrap();
    assert_eq!(o.reads(0), &[0, 5]);
    assert_eq!(o.reads(5), &[4, 5]);
    assert!(o.over_defaults(0).is_none());
    assert_eq!(o.over_defaults(1), Some(&[][..]));
}

#[test]
fn a_change_by_the_fields_changed_gives_the_errors_of_the_whole_new_value() {
    let doc = construction_doc();
    let plain = documents(&doc);
    let snapshot = Snapshot::new(Arc::new(documents(&doc)));
    let q = QualifiedName::parse("ns::C").unwrap();
    let names = ["r", "d", "s", "o", "inner", "k"];
    // A valid value, which each change starts from.
    let old = [
        json!(1.0),
        json!(0.5),
        json!("abc"),
        json!(5),
        json!({"x": 2.0}),
        json!(3),
    ];
    let whole_old = checked(&object(&names, &old), &q, None, &plain);
    assert!(whole_old.is_empty(), "{whole_old:?}");
    let mut compared = 0;
    let mut withheld = 0;
    for set in &field_sets() {
        for mask in 0u32..(1 << names.len()) {
            let changed: Vec<bool> = (0..names.len()).map(|i| mask & (1 << i) != 0).collect();
            let new: Vec<Value> = (0..names.len())
                .map(|i| {
                    if changed[i] {
                        set[i].clone()
                    } else {
                        old[i].clone()
                    }
                })
                .collect();
            let v = object(&names, &new);
            let whole = checked(&v, &q, None, &plain);
            for _ in 0..2 {
                let mut cache = RuleCache::new();
                let got = check_change(
                    Json::new(&v),
                    &q,
                    &changed,
                    &snapshot,
                    &mut cache,
                    Options::default(),
                )
                .errors;
                assert_eq!(got, whole, "{v} {changed:?}");
            }
            withheld += whole
                .iter()
                .filter(|e| e.path == "/s" && e.found.is_some())
                .count();
            compared += 1;
        }
    }
    assert_eq!(compared, 3 * 64);
    // The changes of `s` to "ABC" are refused with its value withheld.
    assert!(withheld > 0);
    // Without compiled types, every field is read: a change of `d` alone
    // reports the invalid `r` that the value holds.
    let v = object(
        &names,
        &[
            json!("a"),
            json!(0.5),
            json!("abc"),
            json!(5),
            json!({"x": 2.0}),
            json!(3),
        ],
    );
    let changed = [false, true, false, false, false, false];
    let mut cache = RuleCache::new();
    let got = check_change(
        Json::new(&v),
        &q,
        &changed,
        &plain,
        &mut cache,
        Options::default(),
    )
    .errors;
    assert_eq!(got, checked(&v, &q, None, &plain));
    let mut cache = RuleCache::new();
    let got = check_change(
        Json::new(&v),
        &q,
        &changed,
        &snapshot,
        &mut cache,
        Options::default(),
    )
    .errors;
    assert!(got.is_empty(), "{got:?}");
}

/// An object of the members `names`, with the values `values` in their order.
fn object(names: &[&str], values: &[Value]) -> Value {
    Value::Object(
        names
            .iter()
            .zip(values)
            .map(|(n, v)| (n.to_string(), v.clone()))
            .collect(),
    )
}

/// `ns::Inner` of one double `x` at least `least`, with `x` taking `default`
/// where it is given one.
fn inner_type(least: f64, default: Option<f64>) -> TypeDef {
    let mut x = json!({"name": "x", "type": {"kind": "double", "min": least}});
    if let Some(d) = default {
        x["default"] = json!(d);
    }
    common::from_value(
        json!({
            "kind": "struct", "name": "Inner", "description": "", "version": 1,
            "fields": [x]
        }),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap()
}

#[test]
fn the_faults_of_defaults_follow_the_state_of_the_registry() {
    let registry = Registry::new();
    let ns = Name::new("ns").unwrap();
    // The defaults of `Outer` read by the members of `Inner`.
    let inner = rtemis_r8::rules::DocumentSet::from(vec![rtemis_r8::ir::IrDocument {
        ir_version: rtemis_r8::ir::IR_VERSION,
        namespace: ns.clone(),
        types: vec![inner_type(0.0, None)],
        traits: Vec::new(),
        impls: Vec::new(),
        functions: Vec::new(),
    }]);
    let outer: TypeDef = common::from_value(json!({
        "kind": "struct", "name": "Outer", "description": "", "version": 1,
        "fields": [
            {"name": "n", "type": {"kind": "double"}},
            {"name": "inner", "type": {"kind": "named", "name": "ns::Inner"}, "default": {"x": 2.0}},
            {"name": "filled", "type": {"kind": "named", "name": "ns::Inner"}, "default": {}}
        ],
        "rules": [{"invariant": {"<": [{"val": ["filled", "x"]}, 10]}}]
    }), &inner)
    .unwrap();
    let q = QualifiedName::parse("ns::Outer").unwrap();
    let given = [true, false, false];
    let v = json!({"n": 1.0, "inner": {"x": 2.0}});
    let errors = |s: &Snapshot| -> (Vec<(&'static str, String)>, Vec<ValueError>) {
        let got = checked(&v, &q, Some(&given), s);
        let codes = got.iter().map(|e| (e.code, e.path.clone())).collect();
        // The whole value, with the defaults of the registry's state filled.
        let mut whole = v.clone();
        let filled = s
            .find(&QualifiedName::parse("ns::Inner").unwrap())
            .and_then(|t| match t {
                TypeDef::Struct(s) => (s.fields[0].default.as_ref()).map(|d| {
                    let tree = d.to_tree(&s.fields[0].ty, &rtemis_r8::rules::NoLookup);
                    tree.unwrap().to_value()
                }),
                _ => None,
            });
        whole["filled"] = json!({"x": filled.unwrap_or(Value::Null)});
        assert_eq!(got, checked(&whole, &q, None, s.document_set().as_ref()));
        (codes, got)
    };
    registry
        .declare_type(&ns, inner_type(0.0, Some(1.0)))
        .unwrap();
    registry.declare_type(&ns, outer).unwrap();
    let before = registry.snapshot();
    assert_eq!(errors(&before).0, vec![]);
    // A larger default of `x` makes the default of `filled` violate the
    // rule, which reads no field given.
    registry
        .declare_type(&ns, inner_type(1.5, Some(20.0)))
        .unwrap();
    let (codes, got) = errors(&registry.snapshot());
    assert_eq!(codes, vec![("rule_violation", String::new())]);
    assert_eq!(got[0].rule_index, Some(0));
    // A stricter bound makes the default of `inner` fail, and a field's
    // error stops the rules.
    registry
        .declare_type(&ns, inner_type(5.0, Some(20.0)))
        .unwrap();
    assert_eq!(
        errors(&registry.snapshot()).0,
        vec![("below_min", "/inner/x".to_string())]
    );
    // The earlier snapshot keeps its declarations and its compiled type.
    assert_eq!(errors(&before).0, vec![]);
}

#[test]
fn a_pattern_compiles_once_with_its_type() {
    use rtemis_r8::ir::{CharacterType, FieldType, Pattern};
    let p = Pattern::new("^[a-z]+$");
    let first = p.regex().expect("the pattern compiles") as *const regex::Regex;
    assert_eq!(p.regex().unwrap() as *const regex::Regex, first);
    assert!(p.regex().unwrap().is_match("abc"));
    // A clone keeps the compiled form; equality and the JSON form are the
    // text's.
    let q = p.clone();
    assert!(q.regex().is_some());
    assert_eq!(q, Pattern::new("^[a-z]+$"));
    assert_ne!(q, Pattern::new("^[a-z]*$"));
    assert!(Pattern::new("(a").regex().is_none());
    let t: FieldType =
        serde_json::from_value(json!({"kind": "character", "pattern": "^k"})).unwrap();
    assert_eq!(
        serde_json::to_value(&t).unwrap(),
        json!({"kind": "character", "pattern": "^k"})
    );
    let FieldType::Character(c) = &t else {
        panic!("a character type")
    };
    assert_eq!(c.pattern_text(), Some("^k"));
    assert_eq!(
        *c,
        CharacterType {
            pattern: Some("^k".into()),
            values: None
        }
    );
    // A check of each string reads the type's compiled form.
    let lookup = documents(&json!({"$ir": 1, "namespace": "ns", "types": []}));
    let mut cache = RuleCache::new();
    let v = json!(["k1", "x", "k2"]);
    let vec: FieldType = serde_json::from_value(
        json!({"kind": "vec", "element": {"kind": "character", "pattern": "^k"}}),
    )
    .unwrap();
    let errors = rtemis_r8::validate::check_field_access(
        Json::new(&v),
        &vec,
        &lookup,
        &mut cache,
        Options::default(),
    )
    .errors;
    assert_eq!(
        errors
            .iter()
            .map(|e| (e.code, e.path.as_str()))
            .collect::<Vec<_>>(),
        [("pattern_mismatch", "/1")]
    );
}

#[test]
fn a_table_types_rules_compile_once_with_its_type() {
    let doc = json!({
        "$ir": 1, "namespace": "ns",
        "types": [{
            "kind": "table", "name": "T", "description": "", "version": 1,
            "columns": [{"name": "age", "type": {"kind": "double"}, "description": ""}],
            "open": true,
            "rules": [
                {"id": "adult", "invariant": {"<": [{"val": ["age"]}, 130]}},
                {"id": "absent", "invariant": {">": [{"val": ["weight"]}, 0]}}
            ]
        }]
    });
    let q = QualifiedName::parse("ns::T").unwrap();
    let plain = documents(&doc);
    let snapshot = Snapshot::new(Arc::new(documents(&doc)));
    let compiled = snapshot.compiled(&q).expect("a table type compiles");
    let rows = compiled.row_rules();
    // One slot for each rule; a rule that reads a column the table lacks does
    // not compile.
    assert_eq!(rows.len(), 2);
    assert!(rows[0].is_some());
    assert!(rows[1].is_none());
    let again = snapshot.compiled(&q).unwrap().row_rules()[0]
        .clone()
        .unwrap();
    assert!(Arc::ptr_eq(rows[0].as_ref().unwrap(), &again));
    // The errors are those of the rules compiled for the call.
    for v in [
        json!({"$length": 2, "age": [1.0, 140.0]}),
        json!({"$length": 1, "age": [1.0]}),
    ] {
        let mut cache = RuleCache::new();
        let want = validate_with_cache(&v, &q, &plain, &mut cache);
        let mut cache = RuleCache::new();
        let got = validate_with_cache(&v, &q, &snapshot, &mut cache);
        assert_eq!(got, want);
        assert!(got.iter().any(|e| e.code == "rule_invalid"));
    }
}

#[test]
fn a_table_fields_rules_compile_with_its_object() {
    let table = json!({
        "kind": "table",
        "columns": [{"name": "age", "type": {"kind": "double"}, "description": ""}],
        "rules": [
            {"id": "adult", "invariant": {"<": [{"val": ["age"]}, 130]}},
            {"id": "absent", "invariant": {">": [{"val": ["weight"]}, 0]}}
        ]
    });
    let doc = json!({
        "$ir": 1, "namespace": "ns",
        "types": [{
            "kind": "struct", "name": "S", "description": "", "version": 1,
            "fields": [
                {"name": "t", "type": table, "description": ""},
                {"name": "o", "type": {"kind": "option", "inner": table}, "description": ""},
                {"name": "v", "type": {"kind": "vec", "element": table}, "description": ""},
                {"name": "n", "type": {"kind": "double"}, "description": ""}
            ]
        }]
    });
    let q = QualifiedName::parse("ns::S").unwrap();
    let plain = documents(&doc);
    let snapshot = Snapshot::new(Arc::new(documents(&doc)));
    let object = snapshot.compiled(&q).unwrap().object(0).unwrap();
    // A table field, and `optional()` of one, holds its rules compiled
    // against its columns; a table within a vector and a field of another
    // type hold none.
    let t = object.table_rows(0).expect("a table field holds its rules");
    assert_eq!(t.len(), 2);
    assert!(t[0].is_some() && t[1].is_none());
    assert!(object.table_rows(1).is_some());
    assert!(object.table_rows(2).is_none());
    assert!(object.table_rows(3).is_none());
    let again = snapshot.compiled(&q).unwrap().object(0).unwrap();
    assert!(Arc::ptr_eq(
        t[0].as_ref().unwrap(),
        again.table_rows(0).unwrap()[0].as_ref().unwrap()
    ));
    // The errors are those of the rules compiled for the call.
    let old = json!({"$length": 2, "age": [1.0, 140.0]});
    let young = json!({"$length": 1, "age": [1.0]});
    for v in [
        json!({"t": old, "o": null, "v": [young], "n": 1.0}),
        json!({"t": young, "o": old, "v": [young, old], "n": 1.0}),
    ] {
        let want = validate_with_cache(&v, &q, &plain, &mut RuleCache::new());
        let got = validate_with_cache(&v, &q, &snapshot, &mut RuleCache::new());
        assert_eq!(got, want);
        assert!(got.iter().any(|e| e.code == "rule_violation"));
        assert!(got.iter().any(|e| e.code == "rule_invalid"));
    }
}

#[test]
fn the_types_of_a_file_compile_once_with_its_lookup() {
    let doc = json!({
        "$ir": 1, "namespace": "ns",
        "types": [{
            "kind": "struct", "name": "R", "description": "", "version": 1,
            "fields": [
                {"name": "lo", "type": {"kind": "double"}, "description": ""},
                {"name": "hi", "type": {"kind": "double"}, "description": ""}
            ],
            "rules": [{"id": "order", "invariant": {"<=": [{"val": ["lo"]}, {"val": ["hi"]}]}}]
        }]
    });
    let q = QualifiedName::parse("ns::R").unwrap();
    let plain = documents(&doc);
    let v = json!({"lo": 2.0, "hi": 1.0});
    let file = rtemis_r8::r8d::write(std::io::Cursor::new(Vec::new()), Json::new(&v), &q, &plain)
        .unwrap()
        .into_inner();
    let reader = rtemis_r8::r8d::Reader::open(std::io::Cursor::new(file)).unwrap();
    let lookup = rtemis_r8::r8d::FileLookup(reader.contents());
    let rules = &lookup
        .compiled(&q)
        .expect("a file's type compiles")
        .object(0)
        .unwrap()
        .rules;
    let again = &lookup.compiled(&q).unwrap().object(0).unwrap().rules;
    assert!(Arc::ptr_eq(
        rules[0].as_ref().unwrap(),
        again[0].as_ref().unwrap()
    ));
    let want = validate_with_cache(&v, &q, &plain, &mut RuleCache::new());
    let got = validate_with_cache(&v, &q, &lookup, &mut RuleCache::new());
    assert_eq!(got, want);
    assert_eq!(
        got.iter().map(|e| e.code).collect::<Vec<_>>(),
        ["rule_violation"]
    );
}
