//! A struct type compiled once: a validation that takes the rules of a
//! struct, and of each variant of an enum, from the lookup's compiled types
//! ([`Snapshot`]) gives the same errors as one that compiles them in its rule
//! cache, over every case of the conformance corpus whose operation is
//! `decode`; and the registry compiles a type again after a declaration.
//! spec: R8/class-system#validation

use std::path::{Path, PathBuf};
use std::sync::Arc;

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::ir::{IrDocument, TypeDef};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::{DocumentSet, TypeLookup};
use rtemis_r8::validate::validate_with_cache;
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
            .map(|d| IrDocument::from_json(&d.to_string()).unwrap())
            .collect::<Vec<_>>(),
    )
}

#[test]
fn compiled_types_give_the_errors_of_the_rule_cache() {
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
    serde_json::from_value(json!({
        "kind": "struct", "name": name, "description": "", "version": 1,
        "fields": [{"name": "n", "type": {"kind": "double"}}],
        "rules": [{"invariant": {">": [{"var": "n"}, least]}}]
    }))
    .unwrap()
}

#[test]
fn a_declaration_compiles_the_type_again() {
    let registry = Registry::new();
    let ns = Name::new("ns").unwrap();
    let q = QualifiedName::parse("ns::S").unwrap();
    registry.declare_type(&ns, struct_type("S", 0.0)).unwrap();
    let before = registry.lookup();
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
    let after = registry.lookup();
    assert_eq!(codes(&after, 1.0), vec!["rule_violation"]);
    // The earlier snapshot keeps its declarations and its compiled type.
    assert_eq!(codes(&before, 1.0), Vec::<&str>::new());
}
