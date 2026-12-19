//! The JSON Schema of the IR document: the published copy matches the IR
//! types, and the schema accepts exactly the documents whose structure the
//! reader accepts. The reader also reads each default by its type, which the
//! schema leaves to R8.
#![cfg(feature = "schema")]

use rtemis_r8::ir::{IrDocument, schema};
use serde_json::{Value, json};

const PUBLISHED: &str = "schemas/ir-v1.schema.json";
const SVM: &str = include_str!("fixtures/svm.ir.json");

/// Fails when the published schema differs from the generated one. With
/// `R8_UPDATE_SCHEMA=1`, writes the generated schema to the published file.
#[test]
fn published_schema_matches_the_ir_types() {
    let generated = serde_json::to_string_pretty(&schema()).unwrap() + "\n";
    let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join(PUBLISHED);
    if std::env::var_os("R8_UPDATE_SCHEMA").is_some() {
        std::fs::write(&path, &generated).unwrap();
    }
    let published = std::fs::read_to_string(&path).unwrap_or_default();
    assert!(
        published == generated,
        "{PUBLISHED} differs from the IR types; run `R8_UPDATE_SCHEMA=1 cargo test --features schema` and review the diff"
    );
}

fn field(name: &str, ty: Value) -> Value {
    json!({"name": name, "type": ty})
}

fn with_fields(fields: Value) -> Value {
    json!({
        "$ir": 1, "namespace": "ns",
        "types": [{"kind": "struct", "name": "T", "version": 1, "fields": fields}]
    })
}

/// Each case is a document and whether the reader accepts it.
fn cases() -> Vec<(&'static str, Value)> {
    vec![
        ("svm fixture", serde_json::from_str(SVM).unwrap()),
        ("empty namespace", json!({"$ir": 1, "namespace": "ns"})),
        ("format version 2", json!({"$ir": 2, "namespace": "ns"})),
        ("missing namespace", json!({"$ir": 1})),
        (
            "unknown top-level member",
            json!({"$ir": 1, "namespace": "ns", "extra": 1}),
        ),
        ("reserved namespace", json!({"$ir": 1, "namespace": "NULL"})),
        (
            "field named if",
            with_fields(json!([field("if", json!({"kind": "logical"}))])),
        ),
        (
            "field named x.y",
            with_fields(json!([field("x.y", json!({"kind": "logical"}))])),
        ),
        (
            "field named lambda",
            with_fields(json!([field("lambda", json!({"kind": "double"}))])),
        ),
        (
            "unknown field member",
            with_fields(json!([{"name": "a", "type": {"kind": "logical"}, "colour": 1}])),
        ),
        (
            "unknown kind",
            with_fields(json!([field("a", json!({"kind": "quaternion"}))])),
        ),
        (
            "unknown member in a type",
            with_fields(json!([field("a", json!({"kind": "integer", "colour": 1}))])),
        ),
        (
            "integer min as a string",
            with_fields(json!([field("a", json!({"kind": "integer", "min": "1"}))])),
        ),
        (
            "factor without levels",
            with_fields(json!([field("g", json!({"kind": "factor"}))])),
        ),
        (
            "factor of stated levels",
            with_fields(json!([field(
                "g",
                json!({"kind": "factor", "levels": ["a", "b"]})
            )])),
        ),
        (
            "factor of open levels",
            with_fields(json!([field(
                "g",
                json!({"kind": "factor_open", "ordered": true})
            )])),
        ),
        (
            "open factor with levels",
            with_fields(json!([field(
                "g",
                json!({"kind": "factor_open", "levels": ["a"]})
            )])),
        ),
        (
            "date-time of a stated zone",
            with_fields(json!([field(
                "t",
                json!({"kind": "posixct", "zone": "Asia/Tokyo"})
            )])),
        ),
        (
            "date-time of any zone",
            with_fields(json!([field("t", json!({"kind": "posixct_open"}))])),
        ),
        (
            "date-time zone as a number",
            with_fields(json!([field("t", json!({"kind": "posixct", "zone": 9}))])),
        ),
        (
            "unknown resolve policy",
            with_fields(
                json!([{"name": "a", "type": {"kind": "option", "inner": {"kind": "logical"}},
                "resolve": {"policy": "later"}}]),
            ),
        ),
        (
            "computed resolve",
            with_fields(
                json!([{"name": "a", "type": {"kind": "option", "inner": {"kind": "double"}},
                "resolve": {"policy": "computed", "expr": {"*": [{"val": ["b"]}, 2]}}}]),
            ),
        ),
        (
            "named type, qualified",
            with_fields(json!([field(
                "k",
                json!({"kind": "named", "name": "ns::Kernel"})
            )])),
        ),
        (
            "named type, unqualified",
            with_fields(json!([field(
                "k",
                json!({"kind": "named", "name": "Kernel"})
            )])),
        ),
        (
            "named type, reserved part",
            with_fields(json!([field(
                "k",
                json!({"kind": "named", "name": "ns::NULL"})
            )])),
        ),
        (
            "dyn of a trait",
            with_fields(json!([field(
                "a",
                json!({"kind": "dyn", "trait": "ns::Algorithm"})
            )])),
        ),
        (
            "unit variant",
            json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "enum", "name": "E", "version": 1, "variants": [{"name": "A", "kind": "unit"}]}]}),
        ),
        (
            "variant shape missing",
            json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "enum", "name": "E", "version": 1, "variants": [{"name": "A"}]}]}),
        ),
        (
            "replacement method name",
            json!({"$ir": 1, "namespace": "ns", "traits": [{"name": "L", "methods": [{"name": "labels<-", "params": ["x", "value"]}]}]}),
        ),
        (
            "method name with a dot",
            json!({"$ir": 1, "namespace": "ns", "traits": [{"name": "L", "methods": [{"name": "as.data.frame", "params": ["x", "..."]}]}]}),
        ),
        (
            "method name starting with a digit",
            json!({"$ir": 1, "namespace": "ns", "traits": [{"name": "L", "methods": [{"name": "1fit", "params": []}]}]}),
        ),
        (
            "method name reserved",
            json!({"$ir": 1, "namespace": "ns", "traits": [{"name": "L", "methods": [{"name": "if", "params": []}]}]}),
        ),
        (
            "host-class impl",
            json!({"$ir": 1, "namespace": "ns", "impls": [{"trait": "ns::MatrixLike", "target": {"kind": "host_class", "host": "r", "package": "Matrix", "class": "dgCMatrix", "system": "s4"}, "methods": []}]}),
        ),
        (
            "migrations, a member of no type",
            json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "struct", "name": "T", "version": 2, "fields": [], "migrations": [{"from_version": 1, "steps": [{"op": "rename", "from": "a", "to": "b"}]}]}]}),
        ),
        (
            "aliases, a member of no struct",
            json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "struct", "name": "T", "version": 1, "fields": [], "aliases": ["old::T"]}]}),
        ),
        (
            "aliases, empty, a member of no table",
            json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "table", "name": "T", "version": 1, "columns": [], "aliases": []}]}),
        ),
        (
            "aliases, a member of no enum",
            json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "enum", "name": "T", "version": 1, "variants": [{"name": "A", "kind": "unit"}], "aliases": ["old::T"]}]}),
        ),
        (
            "open table with row rules",
            with_fields(json!([field(
                "t",
                json!({"kind": "table", "columns": [{"name": "a", "type": {"kind": "integer"}, "unique": true}], "open": true, "rules": [{"id": "R", "invariant": {">=": [{"val": ["a"]}, 0]}, "description": "m"}]})
            )])),
        ),
        (
            "optional column",
            with_fields(json!([field(
                "t",
                json!({"kind": "table", "columns": [{"name": "auc", "type": {"kind": "double"}, "optional": true}]})
            )])),
        ),
        (
            "field extensions",
            with_fields(
                json!([{"name": "a", "type": {"kind": "double"}, "extensions": {"rtemis:tunable": true}}]),
            ),
        ),
        (
            "ordered map",
            with_fields(json!([field(
                "m",
                json!({"kind": "index_map", "value": {"kind": "double"}})
            )])),
        ),
        (
            "sparse matrix",
            with_fields(json!([field(
                "m",
                json!({"kind": "sparse_matrix", "element": {"kind": "double"}})
            )])),
        ),
        (
            "newtype variant",
            json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "enum", "name": "E", "version": 1, "variants": [{"name": "A", "kind": "newtype", "of": "ns::A"}]}]}),
        ),
        (
            "newtype variant without of",
            json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "enum", "name": "E", "version": 1, "variants": [{"name": "A", "kind": "newtype"}]}]}),
        ),
        (
            "table open as a string",
            with_fields(json!([field(
                "t",
                json!({"kind": "table", "columns": [], "open": "yes"})
            )])),
        ),
        (
            "extensions of every kind without a declared type",
            json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "enum", "name": "E", "version": 1, "variants": [{"name": "A", "kind": "unit"}], "extensions": {"x:a": null, "x:b": [true, 1, 2.5, "s"], "x:c": {"k": {"j": []}}}}]}),
        ),
        (
            "an extension's integer",
            json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "enum", "name": "E", "version": 1, "variants": [{"name": "A", "kind": "unit"}], "extensions": {"x:a": {"$integer": 1}, "x:b": [{"$integer": -2147483647}], "x:c": {"$integer": 1, "k": 2}}}]}),
        ),
        (
            "an extension's integer with a fraction",
            json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "enum", "name": "E", "version": 1, "variants": [{"name": "A", "kind": "unit"}], "extensions": {"x:a": {"$integer": 1.5}}}]}),
        ),
        (
            "an extension's integer beyond R8's integers",
            json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "enum", "name": "E", "version": 1, "variants": [{"name": "A", "kind": "unit"}], "extensions": {"x:a": [{"$integer": 2147483648_i64}]}}]}),
        ),
        (
            "an extension's integer as a string",
            json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "enum", "name": "E", "version": 1, "variants": [{"name": "A", "kind": "unit"}], "extensions": {"x:a": {"k": {"$integer": "1"}}}}]}),
        ),
        (
            "a rule's integer and double",
            json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "struct", "name": "T", "version": 1, "fields": [field("a", json!({"kind": "integer"}))], "rules": [{"invariant": {"<": [{"val": ["a"]}, {"$integer": 10}]}}, {"invariant": {"<": [{"val": ["a"]}, 3000000000_i64]}}]}]}),
        ),
    ]
}

/// The schema and the reader agree on every case: a schema validator outside
/// R8 accepts a document exactly when `rtemis-r8` reads it. Each case's
/// defaults fit their types.
#[test]
fn schema_and_reader_agree() {
    let validator = jsonschema::validator_for(&schema()).expect("the schema compiles");
    let mut disagreements = Vec::new();
    let (mut accepted, mut rejected) = (0, 0);
    for (label, doc) in cases() {
        let read = IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup).is_ok();
        let valid = validator.is_valid(&doc);
        if read {
            accepted += 1;
        } else {
            rejected += 1;
        }
        if read != valid {
            disagreements.push(format!("{label}: reader {read}, schema {valid}"));
        }
    }
    assert!(disagreements.is_empty(), "{disagreements:#?}");
    // The cases exercise both outcomes.
    assert!(
        accepted >= 10 && rejected >= 10,
        "{accepted} accepted, {rejected} rejected"
    );
}

/// A default that its type refuses passes the schema, which describes the
/// structure of a document, and the reader refuses it as `default_invalid`
/// (spec: R8/class-system#ir-document).
#[test]
fn a_default_its_type_refuses_passes_the_schema() {
    let validator = jsonschema::validator_for(&schema()).expect("the schema compiles");
    let doc = with_fields(json!([
        {"name": "n", "type": {"kind": "integer"}, "default": "x"}
    ]));
    assert!(validator.is_valid(&doc));
    match IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup) {
        Err(rtemis_r8::ir::ReadError::Declaration(problems)) => {
            assert_eq!(problems.len(), 1);
            assert_eq!(problems[0].code, "default_invalid");
            assert_eq!(problems[0].path, "/types/0/fields/0/default");
        }
        other => panic!("expected a refused default, got {other:?}"),
    }
}
