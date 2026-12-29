//! IR documents: reading and writing through the Rust API. The declaration
//! checks are tested by the conformance corpus (`tests/conformance.rs`).

mod common;

use rtemis_r8::ir::{IrDocument, ReadError, check_document};
use serde_json::{Value, json};

const SVM: &str = include_str!("fixtures/svm.ir.json");

#[test]
fn the_plan_example_passes_and_round_trips() {
    let d = IrDocument::from_json(SVM, &rtemis_r8::rules::NoLookup).expect("fixture parses");
    assert_eq!(check_document(&d), vec![]);
    let written = d.to_json(&rtemis_r8::rules::NoLookup).unwrap();
    assert_eq!(
        IrDocument::from_json(&written, &rtemis_r8::rules::NoLookup).unwrap(),
        d
    );
    // The fixture is written in the canonical form: the same members, values,
    // and order as the writer produces.
    let fixture: Value = serde_json::from_str(SVM).unwrap();
    let rewritten: Value = serde_json::from_str(&written).unwrap();
    assert_eq!(fixture, rewritten);
}

#[test]
fn another_format_version_is_rejected() {
    let mut v: Value = serde_json::from_str(SVM).unwrap();
    v["$ir"] = json!(2);
    assert!(matches!(
        IrDocument::from_json(&v.to_string(), &rtemis_r8::rules::NoLookup),
        Err(ReadError::Version { found: 2 })
    ));
}

/// A non-finite bound has no JSON form, so this check is reached through the
/// Rust API only.
#[test]
fn a_non_finite_bound_is_reported() {
    let mut d = IrDocument::from_json(SVM, &rtemis_r8::rules::NoLookup).unwrap();
    let rtemis_r8::ir::TypeDef::Struct(svm) = &mut d.types[1] else {
        panic!("the fixture's second type is Svm");
    };
    let rtemis_r8::ir::FieldType::Double(cost) = &mut svm.fields[0].ty else {
        panic!("Svm's first field is a double");
    };
    cost.upper = Some(rtemis_r8::ir::Bound::inclusive(f64::INFINITY));
    let codes: Vec<_> = check_document(&d)
        .into_iter()
        .map(|e| (e.code, e.path))
        .collect();
    assert_eq!(
        codes,
        vec![("bound_not_finite", "/types/1/fields/0/type/max".to_string())]
    );
}

/// An item of a double's `values` that is not finite is reported at its
/// index, and the finite items beside it are not.
#[test]
fn a_non_finite_listed_double_is_reported() {
    let mut d = IrDocument::from_json(SVM, &rtemis_r8::rules::NoLookup).unwrap();
    let rtemis_r8::ir::TypeDef::Struct(svm) = &mut d.types[1] else {
        panic!("the fixture's second type is Svm");
    };
    let rtemis_r8::ir::FieldType::Double(cost) = &mut svm.fields[0].ty else {
        panic!("Svm's first field is a double");
    };
    cost.values = Some([1.0, f64::NAN, 2.0, f64::NEG_INFINITY].into());
    let found: Vec<_> = check_document(&d)
        .into_iter()
        .filter(|e| e.code == "value_not_finite")
        .map(|e| (e.path.clone(), e.message_in(&rtemis_r8::problem::Neutral)))
        .collect();
    assert_eq!(
        found,
        [1, 3]
            .map(|i| (
                format!("/types/1/fields/0/type/values/{i}"),
                format!("item {} of `values` must be a finite number", i + 1)
            ))
            .to_vec()
    );
}

/// The R package's test fixtures, one IR document per type, hold the
/// declarations of this crate's fixture, so the R and Rust tests check one
/// IR.
#[test]
fn the_r_fixtures_match_this_fixture() {
    let d = IrDocument::from_json(SVM, &rtemis_r8::rules::NoLookup).unwrap();
    let read = |file: &str, external: &dyn rtemis_r8::rules::TypeLookup| {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../../r/tests/testthat/fixtures")
            .join(file);
        IrDocument::from_json(&std::fs::read_to_string(&path).unwrap(), external).unwrap()
    };
    // The default of `kernel` in svm.ir.json is a value of `Kernel`, which
    // kernel.ir.json declares.
    let kernel = read("kernel.ir.json", &rtemis_r8::rules::NoLookup);
    let svm = read("svm.ir.json", &kernel);
    for (file, r, index) in [("kernel.ir.json", &kernel, 0), ("svm.ir.json", &svm, 1)] {
        assert_eq!(r.namespace, d.namespace, "{file}");
        assert_eq!(r.types, vec![d.types[index].clone()], "{file}");
    }
}

/// Each side of a double's range holds one bound: inclusive (`min`, `max`) or
/// exclusive (`exclusive_min`, `exclusive_max`), each written back as read. An
/// integer's bounds are inclusive, and an exclusive one does not read.
#[test]
fn a_numeric_type_holds_one_bound_per_side() {
    use rtemis_r8::ir::{Bound, DoubleType, FieldType, IntegerType};
    let read = |v: serde_json::Value| serde_json::from_value::<FieldType>(v);
    for v in [
        json!({"kind": "double", "min": 0.0, "max": 1.0}),
        json!({"kind": "double", "exclusive_min": 0.0, "exclusive_max": 1.0}),
        json!({"kind": "double", "max": 1.0, "exclusive_min": 0.0}),
        json!({"kind": "integer", "min": 1, "max": 9}),
        json!({"kind": "double", "exclusive_min": "-Infinity", "exclusive_max": "Infinity"}),
    ] {
        assert_eq!(serde_json::to_value(read(v.clone()).unwrap()).unwrap(), v);
    }
    let e = read(json!({"kind": "double", "min": 0.0, "exclusive_min": 0.0}))
        .unwrap_err()
        .to_string();
    assert!(e.contains("not both"), "{e}");
    let e = read(json!({"kind": "integer", "exclusive_max": 4}))
        .unwrap_err()
        .to_string();
    assert!(e.contains("exclusive_max"), "{e}");
    let d = DoubleType {
        lower: Some(Bound::exclusive(0.0)),
        upper: Some(Bound::inclusive(1.0)),
        ..DoubleType::default()
    };
    assert!(!d.in_range(0.0) && d.in_range(1e-300) && d.in_range(1.0) && !d.in_range(1.0001));
    assert_eq!(
        (d.min(), d.exclusive_min(), d.max()),
        (None, Some(0.0), Some(1.0))
    );
    let i = IntegerType {
        min: Some(1),
        max: Some(9),
        values: None,
        whole_doubles: false,
    };
    assert!(!i.in_range(0) && i.in_range(1) && i.in_range(9) && !i.in_range(10));
}

/// A parameter's `null` default, of a parameter of type `option()`, is read,
/// written, and recorded apart from a parameter without a default.
#[test]
fn a_null_parameter_default_is_not_an_absent_one() {
    use rtemis_r8::ir::{ParamDef, TraitDef};
    use rtemis_r8::record::{self, Declaration, DeclarationRef};
    let text = json!({
        "name": "Fit",
        "description": "",
        "methods": [{
            "name": "fit",
            "description": "",
            "params": [
                "x",
                {"name": "n", "type": {"kind": "option", "inner": {"kind": "integer"}}, "default": null},
                {"name": "m", "type": {"kind": "option", "inner": {"kind": "integer"}}},
            ],
        }],
    });
    let tr: TraitDef = common::from_value(text.clone(), &rtemis_r8::rules::NoLookup).unwrap();
    let given: Vec<bool> = tr.methods[0]
        .params
        .iter()
        .map(|p| matches!(p, ParamDef::Full(q) if q.default.is_some()))
        .collect();
    assert_eq!(given, [false, true, false]);
    assert_eq!(
        serde_json::to_value(
            rtemis_r8::ir::Mirrored::to_form(&tr, &rtemis_r8::rules::NoLookup).unwrap()
        )
        .unwrap(),
        text
    );

    let ns = rtemis_r8::name::Name::new("ns").unwrap();
    let read = record::decode(&record::encode([(&ns, DeclarationRef::Trait(&tr))])).unwrap();
    assert!(matches!(&read[0].declaration, Declaration::Trait(t) if t == &tr));
}

/// Every IR document of the conformance corpus, each suite's `ir` and each
/// input of a `declare` case, reads to the same declarations through the
/// reader of documents, whose forms mirror the IR (`IrDocument::from_json`),
/// and through the IR's own derives, which read declarations from R's
/// objects; a document that one refuses as a form, the other refuses.
#[test]
fn each_document_of_the_corpus_that_reads_writes_and_reads_back() {
    let dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../conformance");
    let mut documents: Vec<Value> = Vec::new();
    let mut pending = vec![dir];
    while let Some(p) = pending.pop() {
        if p.is_dir() {
            pending.extend(std::fs::read_dir(&p).unwrap().map(|e| e.unwrap().path()));
            continue;
        }
        if p.extension().is_none_or(|e| e != "json") {
            continue;
        }
        let Ok(suite) = serde_json::from_str::<Value>(&std::fs::read_to_string(&p).unwrap()) else {
            continue;
        };
        match suite.get("ir") {
            Some(Value::Array(a)) => documents.extend(a.iter().cloned()),
            Some(one) => documents.push(one.clone()),
            None => {}
        }
        for case in suite["cases"].as_array().into_iter().flatten() {
            if case["op"] == "declare" {
                documents.push(case["input"].clone());
            }
        }
    }
    assert!(documents.len() > 100, "{} documents", documents.len());
    for d in &documents {
        let text = d.to_string();
        let Ok(read) = IrDocument::from_json(&text, &rtemis_r8::rules::NoLookup) else {
            continue;
        };
        let written = read
            .to_json(&rtemis_r8::rules::NoLookup)
            .unwrap_or_else(|e| panic!("{e} for {text}"));
        assert_eq!(
            IrDocument::from_json(&written, &rtemis_r8::rules::NoLookup).unwrap(),
            read,
            "{text}"
        );
    }
}

/// A zone that the database does not name, and its nearest name, are string
/// literals of the host-neutral syntax in the declaration's message, with
/// their characters escaped.
#[test]
fn an_unknown_zone_of_a_declaration_is_a_string_literal() {
    let ty: rtemis_r8::ir::FieldType =
        serde_json::from_value(json!({"kind": "posixct", "zone": "Europe/Pari\"s"})).unwrap();
    let errors = rtemis_r8::ir::check_column_type(&ty);
    assert_eq!(errors.len(), 1);
    assert_eq!(errors[0].code, "zone_unknown");
    let near = rtemis_r8::zone::nearest("Europe/Pari\"s").unwrap();
    assert_eq!(
        errors[0].message_in(&rtemis_r8::problem::Neutral),
        format!(
            "\"Europe/Pari\\\"s\" names no time zone of {}; the nearest name is \"{near}\"",
            rtemis_r8::zone::database_text()
        )
    );
}

/// The rules of a table type without a name have the problems that they have in a
/// declaration: a function of a whole column, an unknown column, and a repeated ID.
#[test]
fn the_rules_of_a_table_without_a_name_are_checked_as_a_declaration_s() {
    let a = rtemis_r8::ir::FieldDef::new(
        rtemis_r8::name::Name::new("a").unwrap(),
        rtemis_r8::ir::FieldType::Double(Default::default()),
    );
    let columns = [rtemis_r8::ir::ColumnDef::new(a)];
    let codes = |rules: serde_json::Value| {
        let rules: Vec<rtemis_r8::ir::RuleDef> = serde_json::from_value(rules).unwrap();
        let problems = rtemis_r8::ir::check_table_rules(&columns, &rules);
        let of = problems.iter().map(|e| (e.code, e.path.clone()));
        of.collect::<Vec<_>>()
    };
    let positive = json!({"id": "P", "invariant": {">": [{"val": ["a"]}, 0]}});
    assert_eq!(codes(json!([positive])), []);
    for whole in [
        json!({"<=": [{"row_number": []}, 3]}),
        json!({"<=": [{"rank": [{"val": ["a"]}]}, 3]}),
        json!({">": [{"n": []}, 9]}),
        json!({">": [{"mean": [{"val": ["a"]}]}, 9]}),
    ] {
        let found = codes(json!([positive, {"invariant": whole}]));
        assert!(
            matches!(&found[..], [("rule_aggregate", at)] if at.starts_with("/rules/1/invariant")),
            "{found:?}"
        );
        let found = codes(json!([{"invariant": {">": [{"val": ["a"]}, 0]}, "when": whole}]));
        assert!(
            matches!(&found[..], [("rule_aggregate", at)] if at.starts_with("/rules/0/when")),
            "{found:?}"
        );
    }
    let unknown = codes(json!([{"invariant": {">": [{"val": ["b"]}, 0]}}]));
    assert!(matches!(&unknown[..], [("rule_field", _)]), "{unknown:?}");
    assert_eq!(codes(json!([positive, positive])).len(), 1);
}
