//! The JSON Schema of the IR document: the published copy matches the IR
//! types, and the schema accepts exactly the documents whose structure the
//! reader accepts. The reader also reads each default by its type, which the
//! schema leaves to R8.

use rtemis_r8::ir::{IrDocument, schema};
use serde_json::{Value, json};

const PUBLISHED: &str = "../rtemis-r8/schemas/ir-v1.schema.json";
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
        "{PUBLISHED} differs from the IR types; run `R8_UPDATE_SCHEMA=1 cargo test -p rtemis-r8-tests --test schema` and review the diff"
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

/// The document of a workflow whose one step, `a`, has the value `value`.
fn with_step(value: Value) -> Value {
    json!({
        "$ir": 1, "namespace": "ns",
        "workflows": [{"name": "w", "params": [], "steps": [{"name": "a", "value": value}]}]
    })
}

/// [`with_step`] of a call that gives `argument` for its parameter `x`.
fn with_argument(argument: Value) -> Value {
    with_step(json!({
        "kind": "call", "callee": {"kind": "function", "name": "ns::f"},
        "args": [{"name": "x", "value": argument}]
    }))
}

/// [`with_argument`] of the constant `constant`.
fn with_constant(constant: Value) -> Value {
    with_argument(json!({"kind": "constant", "constant": constant}))
}

/// Each case is a document of a workflow.
fn workflow_cases() -> Vec<(&'static str, Value)> {
    let logical = json!({"kind": "logical"});
    let question = json!({"kind": "question", "type": logical});
    let a = json!({"val": ["a"]});
    vec![
        ("a question", with_step(question.clone())),
        (
            "a question with a member it lacks",
            with_step(json!({"kind": "question", "type": logical, "voting": "majority"})),
        ),
        (
            "a condition",
            with_step(json!({"kind": "if", "condition": a, "then": question})),
        ),
        (
            "a condition without a side",
            with_step(json!({"kind": "if", "condition": a})),
        ),
        (
            "a condition as a side",
            with_step(json!({"kind": "if", "condition": a,
                "then": {"kind": "if", "condition": a, "then": question}})),
        ),
        (
            "an earlier step as a side",
            with_step(json!({"kind": "if", "condition": a, "then": question,
                "otherwise": {"kind": "earlier", "path": ["b", "x y"]}})),
        ),
        (
            "an earlier step outside a condition",
            with_step(json!({"kind": "earlier", "path": ["b"]})),
        ),
        (
            "a variant without its name",
            with_step(json!({"kind": "call", "callee": {"kind": "variant", "name": "ns::E"}})),
        ),
        (
            "a source",
            with_argument(json!({"kind": "source", "path": ["b"]})),
        ),
        (
            "a path of no name",
            with_argument(json!({"kind": "source", "path": []})),
        ),
        (
            "a path of a name that no column takes",
            with_argument(json!({"kind": "source", "path": ["$b"]})),
        ),
        (
            "an argument of an unknown kind",
            with_argument(json!({"kind": "workflow", "name": "ns::w"})),
        ),
        (
            "a constant value",
            with_constant(json!({"kind": "value", "type": logical, "value": true})),
        ),
        (
            "a constant null",
            with_constant(json!({"kind": "value",
                "type": {"kind": "option", "inner": logical}, "value": null})),
        ),
        (
            "a constant value without its type",
            with_constant(json!({"kind": "value", "value": true})),
        ),
        (
            "a constant type without its value",
            with_constant(json!({"kind": "value", "type": logical})),
        ),
        (
            "a constant list",
            with_constant(json!({"kind": "list", "items": [
                {"name": "n", "constant": {"kind": "type", "type": logical}},
                {"constant": {"kind": "calc", "expr": a, "names": ["y"]}}
            ]})),
        ),
        (
            "a constant list of bare items",
            with_constant(json!({"kind": "list", "items": [{"kind": "each", "expr": a}]})),
        ),
        (
            "a workflow without steps",
            json!({"$ir": 1, "namespace": "ns", "workflows": [{"name": "w", "params": []}]}),
        ),
    ]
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
    for (label, doc) in cases().into_iter().chain(workflow_cases()) {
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
/// structure of a document, and the reader refuses it as `default_invalid`.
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

/// A constant that its type refuses passes the schema, and the reader refuses
/// it as `workflow_constant` at its place, by the name of its parameter; a
/// refused constant within a list is at its own place.
#[test]
fn a_constant_its_type_refuses_passes_the_schema() {
    let validator = jsonschema::validator_for(&schema()).expect("the schema compiles");
    let text = json!({"kind": "value", "type": {"kind": "integer"}, "value": "x"});
    let list = json!({"kind": "list", "items": [{"constant": text}]});
    let argument = "/workflows/0/steps/0/value/args/0/value/constant";
    for (constant, below) in [(text, "/value"), (list, "/items/0/constant/value")] {
        let doc = with_constant(constant);
        assert!(validator.is_valid(&doc));
        match IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup) {
            Err(rtemis_r8::ir::ReadError::Declaration(problems)) => {
                assert_eq!(problems.len(), 1);
                assert_eq!(problems[0].code, "workflow_constant");
                assert_eq!(problems[0].path, format!("{argument}{below}"));
                let message = problems[0].message_in(&rtemis_r8::problem::Neutral);
                assert!(
                    message.starts_with("the constant for `x` must be an integer, not"),
                    "{message}"
                );
            }
            other => panic!("expected a refused constant, got {other:?}"),
        }
    }
}

/// A whole number written `1` or `1.0` is one constant of `type_double()`, and
/// a document reads a struct's constant by the type that it declares.
#[test]
fn a_constant_reads_in_the_stored_form_of_its_type() {
    let read =
        |doc: Value| IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup).unwrap();
    let of =
        |x: Value| with_constant(json!({"kind": "value", "type": {"kind": "double"}, "value": x}));
    let (one, whole) = (read(of(json!(1))), read(of(json!(1.0))));
    assert_eq!(one, whole);
    let digest = |d: &IrDocument| rtemis_r8::identity::workflow_digest(&d.workflows[0]);
    assert_eq!(digest(&one), digest(&whole));

    let mut doc = with_constant(
        json!({"kind": "value", "type": {"kind": "named", "name": "ns::T"}, "value": {"n": 1}}),
    );
    doc["types"] = with_fields(json!([field("n", json!({"kind": "integer"}))]))["types"].clone();
    let doc = read(doc);
    let text = doc.to_json(&rtemis_r8::rules::NoLookup).unwrap();
    let again = IrDocument::from_json(&text, &rtemis_r8::rules::NoLookup).unwrap();
    assert_eq!(doc, again);
}
