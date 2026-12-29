//! The declaration record: every declaration of the conformance suites and
//! the fixtures round-trips; a committed golden record decodes to its
//! declarations and the current encoder reproduces its bytes; samples cover
//! every field type, trait member, impl member, extension, and semi-structured
//! value; damaged and hostile input returns an error without a panic.

mod common;

use std::path::{Path, PathBuf};

use rtemis_r8::identity::{Digest, Provider, Reached, ReachedKind, declaration_hash};
use rtemis_r8::ir::{
    Action, Argument, BaseElement, BaseShape, Bound, Callee, CharacterType, ClassSystem, ColumnDef,
    Constant, DoubleType, FieldDef, FieldType, HostDefault, ImplDef, ImplMethod, IntegerType,
    IrDocument, Literal, MethodDef, Param, ParamDef, RequiredField, Resolve, ReturnType, RuleDef,
    SelfMarker, Step, StepCall, StepValue, StructDef, TraitDef, TypeDef, TypeRef, TypedImplMethod,
    WorkflowDef,
};
use rtemis_r8::name::{MethodName, Name, QualifiedName};
use rtemis_r8::record::{self, Declaration, DeclarationRef, Entry, RecordError};
use rtemis_r8::rules::DocumentSet;
use serde_json::{Value, json};

/// The tree of the JSON value `v`, its numbers kept as written.
fn tree_of(v: &Value) -> rtemis_r8::tree::Tree {
    let read: rtemis_r8::tree::Exact = serde_json::from_value(v.clone()).expect("a tree");
    read.0
}

fn name(s: &str) -> Name {
    Name::new(s).unwrap()
}

fn q(s: &str) -> QualifiedName {
    QualifiedName::parse(s).unwrap()
}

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
    out.sort();
    out
}

/// Every IR document of the conformance suites and the fixtures that reads.
fn documents() -> Vec<IrDocument> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files = json_files(&root.join("../../../conformance"));
    files.extend(json_files(&root.join("tests/fixtures")));
    let mut out = Vec::new();
    for path in files {
        let v: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
        let mut found = Vec::new();
        collect_documents(&v, &mut found);
        out.extend(found.into_iter().filter_map(|d| {
            IrDocument::from_json(&d.to_string(), &rtemis_r8::rules::NoLookup).ok()
        }));
    }
    out
}

fn collect_documents(v: &Value, out: &mut Vec<Value>) {
    match v {
        Value::Object(m) => {
            if m.contains_key("$ir") {
                out.push(v.clone());
                return;
            }
            m.values().for_each(|x| collect_documents(x, out));
        }
        Value::Array(a) => a.iter().for_each(|x| collect_documents(x, out)),
        _ => {}
    }
}

fn entries_of(doc: &IrDocument) -> Vec<(&Name, DeclarationRef<'_>)> {
    let ns = &doc.namespace;
    doc.types
        .iter()
        .map(|t| (ns, DeclarationRef::Type(t)))
        .chain(doc.traits.iter().map(|t| (ns, DeclarationRef::Trait(t))))
        .chain(doc.impls.iter().map(|i| (ns, DeclarationRef::Impl(i))))
        .chain(
            doc.functions
                .iter()
                .map(|f| (ns, DeclarationRef::Function(f))),
        )
        .chain(
            doc.workflows
                .iter()
                .map(|w| (ns, DeclarationRef::Workflow(w))),
        )
        .collect()
}

/// The document of the namespace `ns` holding `entries`.
fn document_of(ns: &Name, entries: &[Entry]) -> IrDocument {
    let mut doc = IrDocument {
        ir_version: rtemis_r8::ir::IR_VERSION,
        namespace: ns.clone(),
        types: Vec::new(),
        traits: Vec::new(),
        impls: Vec::new(),
        functions: Vec::new(),
        workflows: Vec::new(),
    };
    for e in entries {
        match &e.declaration {
            Declaration::Type(t) => doc.types.push(t.clone()),
            Declaration::Trait(t) => doc.traits.push(t.clone()),
            Declaration::Impl(i) => doc.impls.push(i.clone()),
            Declaration::Function(f) => doc.functions.push(f.clone()),
            Declaration::Workflow(w) => doc.workflows.push(w.clone()),
        }
    }
    doc
}

/// A record's types are read whole: each entry of types, or none where one
/// entry declares another kind.
#[test]
fn a_record_s_types_are_all_of_it_or_none() {
    let docs = documents();
    let doc = docs
        .iter()
        .find(|d| !d.types.is_empty() && !d.traits.is_empty())
        .expect("a document of types and traits");
    let entries = record::decode(&record::encode(entries_of(doc))).unwrap();
    let types: Vec<Entry> = entries
        .iter()
        .filter(|e| matches!(e.declaration, Declaration::Type(_)))
        .cloned()
        .collect();
    let n = types.len();
    assert_eq!(record::types(types).map(|t| t.len()), Some(n));
    assert_eq!(record::types(entries), None);
}

#[test]
fn every_declaration_of_the_suites_round_trips() {
    let docs = documents();
    assert!(docs.len() >= 5, "found {} documents", docs.len());
    let mut n = 0;
    for doc in &docs {
        let bytes = record::encode(entries_of(doc));
        let entries = record::decode(&bytes).unwrap();
        assert!(entries.iter().all(|e| e.namespace == doc.namespace));
        let back = document_of(&doc.namespace, &entries);
        assert_eq!(&back, doc);
        assert_eq!(
            back.to_json(&rtemis_r8::rules::NoLookup).unwrap(),
            doc.to_json(&rtemis_r8::rules::NoLookup).unwrap()
        );
        let (a, b) = (
            DocumentSet::from(vec![doc.clone()]),
            DocumentSet::from(vec![back]),
        );
        for t in &doc.types {
            let tq = QualifiedName::new(doc.namespace.clone(), t.name().clone());
            assert_eq!(declaration_hash(&tq, &a), declaration_hash(&tq, &b));
        }
        // One declaration has one encoding.
        assert_eq!(record::encode(entries_of(doc)), bytes);
        n += entries.len();
    }
    assert!(n >= 20, "{n} declarations");
}

/// A default of `ty`, the literal of its document form, for a type whose
/// value reads without the declarations of other types; `None` for another
/// type.
fn sample_default(ty: &FieldType) -> Option<rtemis_r8::ir::Literal> {
    let v = match ty {
        FieldType::Logical => json!(true),
        FieldType::Integer(_) => json!(1),
        FieldType::Position => json!(0),
        FieldType::Double(_) => json!(0.5),
        FieldType::Character(_) => json!("a"),
        FieldType::Raw => json!("AA=="),
        FieldType::Date => json!("2026-01-01"),
        FieldType::Posixct { .. } => json!("2026-01-01T00:00:00.000000Z"),
        FieldType::PosixctOpen { .. } => {
            json!({"instant": "2026-01-01T00:00:00.000000Z", "zone": null})
        }
        FieldType::CivilDatetime => json!("2026-01-01T00:00:00.000000"),
        FieldType::Factor { levels, .. } => json!([&*levels[0]]),
        FieldType::FactorOpen { .. } => json!({"levels": ["a"], "codes": [1]}),
        FieldType::SemiStructured => json!({"k": [1, 2.5, null]}),
        FieldType::Vec { .. } | FieldType::IndexMap { .. } => json!([]),
        // The null of an option is no default.
        FieldType::Option { inner } => return sample_default(inner),
        FieldType::BtreeMap { .. } => json!({}),
        _ => return None,
    };
    let tree = tree_of(&v);
    Some(rtemis_r8::ir::Literal::from_tree(&tree, ty, &rtemis_r8::rules::NoLookup).unwrap())
}

/// The value of an extension in the JSON form of a value of
/// `type_semi_structured()` `v`: an integer as `{"$integer": n}`, every other
/// number a double.
fn extension(v: Value) -> Literal {
    rtemis_r8::ir::json::forms::SelfDescribing::of_json(&tree_of(&v)).unwrap()
}

/// A field of type `ty` with every optional member set.
fn full_field(n: &str, ty: FieldType) -> FieldDef {
    let mut ext = std::collections::BTreeMap::new();
    ext.insert(
        "a:x".to_string(),
        extension(json!({"b": [{"$integer": 1}, 2.5, null]})),
    );
    ext.insert("b:y".to_string(), extension(json!(true)));
    FieldDef {
        name: name(n),
        default: sample_default(&ty).map(Box::new),
        ty,
        description: "A field.".into(),
        sensitive: true,
        unit: Some("mg/L".into()),
        resolve: Some(Resolve::Computed {
            expr: serde_json::from_value(json!({"+": [{"val": ["a"]}, {"$integer": 1}]})).unwrap(),
        }),
        inherited_from: Some(Box::new(q("ns::Parent"))),
        extensions: Some(Box::new(ext)),
    }
}

fn bare_field(n: &str, ty: FieldType) -> FieldDef {
    FieldDef::new(name(n), ty)
}

/// One sample of every field type. The `match` below lists every variant, so
/// a new variant fails to compile until it has a sample here.
fn sample_types() -> Vec<FieldType> {
    let rule = RuleDef {
        id: Some(name("R")),
        invariant: serde_json::from_value(json!({"<": [{"val": ["start"]}, {"$integer": 10}]}))
            .unwrap(),
        when: Some(
            serde_json::from_value(json!({"!": [{"is_null": [{"val": ["start"]}]}]})).unwrap(),
        ),
        description: Some("start is small.".into()),
        inherited_from: Some(Box::new(q("ns::Grand"))),
    };
    let out = vec![
        FieldType::Logical,
        FieldType::Integer(IntegerType {
            min: Some(-3),
            max: Some(i32::MAX - 1),
            values: Some(Box::new([1, -2, 3])),
            whole_doubles: false,
        }),
        FieldType::Integer(IntegerType::default()),
        FieldType::Integer(IntegerType {
            whole_doubles: true,
            ..Default::default()
        }),
        FieldType::Double(DoubleType {
            lower: Some(Bound::exclusive(0.0)),
            upper: Some(Bound::inclusive(1e300)),
            values: Some(Box::new([0.5, -0.0])),
            integers: true,
        }),
        FieldType::Double(DoubleType::default()),
        FieldType::Character(CharacterType {
            pattern: Some("^[a-z]+$".into()),
            values: Some(Box::new(["a".into(), "é".into()])),
        }),
        FieldType::Raw,
        FieldType::Date,
        FieldType::Posixct {
            zone: None,
            round_to_microsecond: false,
        },
        FieldType::Posixct {
            zone: Some("Asia/Tokyo".into()),
            round_to_microsecond: true,
        },
        FieldType::Posixct {
            zone: None,
            round_to_microsecond: true,
        },
        FieldType::PosixctOpen {
            round_to_microsecond: false,
        },
        FieldType::PosixctOpen {
            round_to_microsecond: true,
        },
        FieldType::Factor {
            levels: Box::new(["lo".into(), "hi".into()]),
            ordered: true,
            missing: false,
        },
        FieldType::Factor {
            levels: Box::new(["lo".into(), "hi".into()]),
            ordered: false,
            missing: true,
        },
        FieldType::FactorOpen {
            ordered: false,
            missing: false,
        },
        FieldType::FactorOpen {
            ordered: true,
            missing: false,
        },
        FieldType::FactorOpen {
            ordered: true,
            missing: true,
        },
        FieldType::Matrix {
            element: Box::new(FieldType::Double(DoubleType::default())),
            nrow: Some(2),
            ncol: None,
        },
        FieldType::Array {
            element: Box::new(FieldType::Integer(IntegerType::default())),
            dim: Some(Box::new([2, 3, 4])),
        },
        FieldType::SparseMatrix {
            element: Box::new(FieldType::Logical),
            nrow: None,
            ncol: Some(7),
        },
        FieldType::MatrixOf { of: q("ns::P") },
        FieldType::Table {
            columns: Box::new([
                ColumnDef {
                    field: bare_field("start", FieldType::Integer(IntegerType::default())),
                    unique: false,
                    required: true,
                },
                ColumnDef {
                    field: FieldDef {
                        resolve: None,
                        inherited_from: None,
                        ..full_field("label", FieldType::Character(CharacterType::default()))
                    },
                    unique: true,
                    required: false,
                },
            ]),
            open: true,
            rules: Box::new([rule]),
        },
        FieldType::TableOf { of: q("ns::P") },
        FieldType::SemiStructured,
        FieldType::HostClass {
            host: "r".into(),
            package: "stats".into(),
            class: "lm".into(),
            system: ClassSystem::S3,
        },
        FieldType::Vec {
            element: Box::new(FieldType::Double(DoubleType::default())),
            min_length: Some(1),
            max_length: Some(u32::MAX),
            unique: true,
        },
        FieldType::Option {
            inner: Box::new(FieldType::Integer(IntegerType::default())),
        },
        FieldType::BtreeMap {
            value: Box::new(FieldType::SemiStructured),
            keys: CharacterType {
                pattern: Some("^k".into()),
                values: None,
            },
        },
        FieldType::IndexMap {
            value: Box::new(FieldType::Date),
            keys: CharacterType::default(),
        },
        FieldType::Named { name: q("ns::P") },
        FieldType::Dyn {
            r#trait: q("ns::Kernel"),
        },
        FieldType::Subtype { of: q("ns::Base") },
        FieldType::Position,
        FieldType::Vec {
            element: Box::new(FieldType::Position),
            unique: true,
            min_length: None,
            max_length: None,
        },
        FieldType::File {
            format: Some("bam".into()),
            secondary_files: Box::new([".bai".into(), "^.idx".into()]),
        },
        FieldType::File {
            format: None,
            secondary_files: Box::default(),
        },
        FieldType::Directory {
            must_contain: Box::new(["logs/run.txt".into(), "quant.sf".into()]),
        },
    ];
    for t in &out {
        match t {
            FieldType::Logical
            | FieldType::Integer(_)
            | FieldType::Position
            | FieldType::Double(_)
            | FieldType::Character(_)
            | FieldType::Raw
            | FieldType::Date
            | FieldType::Posixct { .. }
            | FieldType::PosixctOpen { .. }
            | FieldType::CivilDatetime
            | FieldType::Factor { .. }
            | FieldType::FactorOpen { .. }
            | FieldType::Matrix { .. }
            | FieldType::Array { .. }
            | FieldType::SparseMatrix { .. }
            | FieldType::MatrixOf { .. }
            | FieldType::Table { .. }
            | FieldType::TableOf { .. }
            | FieldType::SemiStructured
            | FieldType::File { .. }
            | FieldType::Directory { .. }
            | FieldType::HostClass { .. }
            | FieldType::Vec { .. }
            | FieldType::Option { .. }
            | FieldType::BtreeMap { .. }
            | FieldType::IndexMap { .. }
            | FieldType::Named { .. }
            | FieldType::Dyn { .. }
            | FieldType::Subtype { .. } => {}
        }
    }
    out
}

/// A struct holding every sample field type, extensions of every kind without a declared type, and
/// the edge cases of a literal of `type_semi_structured()` as defaults: each number a double,
/// and a text holding a NUL.
fn sample_struct() -> TypeDef {
    let edge = [
        json!(1.0),
        json!(0.0),
        json!(1e300),
        json!(u64::MAX),
        json!(i64::MIN),
        json!("a\u{0}b"),
        json!([]),
        json!({}),
        serde_json::from_str::<Value>(r#"{"z": 1, "a": [true, false, null]}"#).unwrap(),
    ];
    let mut fields: Vec<FieldDef> = sample_types()
        .into_iter()
        .enumerate()
        .map(|(i, t)| {
            if i % 2 == 0 {
                full_field(&format!("f{i}"), t)
            } else {
                bare_field(&format!("f{i}"), t)
            }
        })
        .collect();
    for (i, v) in edge.into_iter().enumerate() {
        let mut f = bare_field(&format!("j{i}"), FieldType::SemiStructured);
        let tree = tree_of(&v);
        f.default = Some(Box::new(
            rtemis_r8::ir::Literal::from_tree(
                &tree,
                &FieldType::SemiStructured,
                &rtemis_r8::rules::NoLookup,
            )
            .unwrap(),
        ));
        fields.push(f);
    }
    let mut context = bare_field(
        "c0",
        FieldType::Option {
            inner: Box::new(FieldType::Logical),
        },
    );
    context.resolve = Some(Resolve::Context);
    fields.push(context);
    let mut ext = std::collections::BTreeMap::new();
    ext.insert("x:y".to_string(), extension(json!({"k": {"$integer": 1}})));
    ext.insert(
        "x:z".to_string(),
        extension(
            serde_json::from_str::<Value>(
                r#"{"z": 1.0, "a": ["s", -0.0, 1e300, {"$integer": -2147483647}]}"#,
            )
            .unwrap(),
        ),
    );
    TypeDef::Struct(StructDef {
        name: name("Sample"),
        description: "Every member.".into(),
        version: 3,
        fields,
        extends: Some(q("ns::Base")),
        rules: vec![RuleDef {
            id: Some(name("ODD")),
            invariant: serde_json::from_value(json!({"and": [
                {">": [{"*": [{"$integer": -3}, 2.5]}, {"$integer": 0}]},
                {"in": ["a", ["a", "b"]]},
                {"!==": [null, true]}
            ]}))
            .unwrap(),
            when: None,
            description: Some("every kind of constant".into()),
            inherited_from: None,
        }],
        extensions: ext,
    })
}

fn sample_trait() -> TraitDef {
    TraitDef {
        name: name("Kernel"),
        description: "A kernel.".into(),
        methods: vec![
            MethodDef {
                name: MethodName::new("apply").unwrap(),
                description: "Applies it.".into(),
                params: vec![
                    ParamDef::Full(Param {
                        name: "x".into(),
                        dispatch: true,
                        ty: None,
                        default: None,
                        host_default: None,
                        decided_default: false,
                        compute: None,
                        description: "".into(),
                        columns_of: None,
                    }),
                    ParamDef::Full(Param {
                        name: "y".into(),
                        dispatch: true,
                        ty: None,
                        default: None,
                        host_default: Some(HostDefault {
                            host: "r".into(),
                            text: "length(x)".into(),
                        }),
                        decided_default: false,
                        compute: None,
                        description: "The other.".into(),
                        columns_of: Some("x".into()),
                    }),
                    ParamDef::Full(Param {
                        name: "scale".into(),
                        dispatch: false,
                        ty: Some(FieldType::Double(DoubleType::default())),
                        default: Some(Box::new(rtemis_r8::ir::Literal::double(1.5))),
                        host_default: None,
                        decided_default: false,
                        compute: Some(
                            serde_json::from_value(json!({"length": [{"val": ["x"]}]})).unwrap(),
                        ),
                        description: "".into(),
                        columns_of: None,
                    }),
                    "...".into(),
                ],
                positional: Some(2),
                return_type: Some(ReturnType::Type(Box::new(FieldType::Double(
                    DoubleType::default(),
                )))),
                stochastic: true,
                has_default_impl: true,
                rules: vec![
                    serde_json::from_value(serde_json::json!({
                        "invariant": {">": [{"val": ["scale"]}, {"$integer": 0}]},
                        "id": "SCALE"
                    }))
                    .unwrap(),
                ],
                ensures: vec![
                    serde_json::from_value(serde_json::json!({
                        "invariant": {">=": [{"val": [".result"]}, {"val": ["scale"]}]},
                        "id": "SCALE"
                    }))
                    .unwrap(),
                ],
            },
            MethodDef {
                name: MethodName::new("[").unwrap(),
                description: String::new(),
                params: vec![],
                positional: None,
                return_type: Some(ReturnType::SelfType(SelfMarker::SelfType)),
                stochastic: false,
                has_default_impl: false,
                rules: Vec::new(),
                ensures: Vec::new(),
            },
        ],
        required_fields: vec![RequiredField {
            name: name("gamma"),
            ty: FieldType::Double(DoubleType::default()),
            description: "A required field.".into(),
        }],
        supertraits: vec![q("R8::Display")],
        tag: Some(name("kind")),
        generic: true,
        extra_type_params: 2,
    }
}

fn sample_impls() -> Vec<ImplDef> {
    vec![
        ImplDef {
            r#trait: q("ns::Kernel"),
            type_args: vec![],
            target: TypeRef::Named {
                name: q("ns::Sample"),
            },
            tag_value: Some("sample".into()),
            methods: vec![
                ImplMethod::Name(MethodName::new("apply").unwrap()),
                ImplMethod::Typed(TypedImplMethod {
                    name: MethodName::new("[").unwrap(),
                    return_type: FieldType::Named {
                        name: q("ns::Sample"),
                    },
                }),
            ],
        },
        ImplDef {
            r#trait: q("R8::From"),
            type_args: vec![
                TypeRef::Named {
                    name: q("ns::Sample"),
                },
                TypeRef::HostClass {
                    host: "r".into(),
                    package: String::new(),
                    class: "data.frame".into(),
                    system: ClassSystem::S3,
                },
                TypeRef::Any,
                TypeRef::Base {
                    shape: BaseShape::Matrix,
                    element: Some(BaseElement::Double),
                },
                TypeRef::Base {
                    shape: BaseShape::Array,
                    element: None,
                },
            ],
            target: TypeRef::HostClass {
                host: "r".into(),
                package: "Matrix".into(),
                class: "dgCMatrix".into(),
                system: ClassSystem::S4,
            },
            tag_value: None,
            methods: vec![],
        },
    ]
}

fn sample_table() -> TypeDef {
    common::from_value(json!({
        "kind": "table", "name": "Rows", "description": "A table.", "version": 2, "open": true,
        "columns": [
            {"name": "id", "type": {"kind": "integer"}, "unique": true, "required": false},
            {"name": "age", "type": {"kind": "option", "inner": {"kind": "double"}}, "unit": "a"}
        ],
        "rules": [{"id": "SIGN", "invariant": {">": [{"val": ["age"]}, {"$integer": 0}]}}],
        "extensions": {"x:y": {"$integer": 1}}
    }), &rtemis_r8::rules::NoLookup)
    .unwrap()
}

/// A step of two programs with each optional member present, whose result is
/// `result`.
fn sample_programs(result: Value) -> Value {
    json!({
        "kind": "program",
        "stdin": ["x", "reads"],
        "commands": [
            {"program": "samtools",
                "args": [{"kind": "text", "text": "sort"}, {"kind": "source", "path": ["x"]}],
                "env": [{"name": "OMP_NUM_THREADS", "value": {"kind": "text", "text": "4"}}],
                "pass_env": ["HF_TOKEN"]},
            {"program": "gzip"}
        ],
        "result": result
    })
}

/// A workflow of every kind of step, callee, argument, and constant, with each
/// optional member present and absent.
fn sample_workflow() -> WorkflowDef {
    let x = json!({"kind": "source", "path": ["x"]});
    let below = json!({"<": [{"val": ["age"]}, {"$integer": 9}]});
    let double = json!({"kind": "double"});
    let one = json!({"kind": "value", "type": double, "value": 1});
    let constant = |name: &str, constant: Value| json!({"name": name, "value": {"kind": "constant", "constant": constant}});
    let call = |kind: &str, name: &str, args: Value| json!({"kind": "call", "callee": {"kind": kind, "name": name}, "args": args});
    common::from_value(
        json!({
            "name": "clean",
            "description": "Cleans a table.",
            "params": [
                {"name": "x", "type": {"kind": "table", "columns": [], "open": true}},
                {"name": "strict", "type": {"kind": "logical"}, "default": true}
            ],
            "positional": 1,
            "return_type": {"kind": "option", "inner": double},
            "rules": [{"invariant": {"val": ["strict"]}, "id": "STRICT"}],
            "steps": [
                {"name": "kept", "value": call("function", "ns::clip", json!([
                    {"name": "x", "value": {"kind": "source", "path": ["x", "age"]}},
                    constant("na.rm", json!({"kind": "value", "type": {"kind": "logical"}, "value": false})),
                    constant("none", json!({"kind": "value",
                        "type": {"kind": "option", "inner": double}, "value": null})),
                    constant("where", json!({"kind": "rule",
                        "rule": {"invariant": below, "when": below, "description": "Young."}})),
                    constant("new", json!({"kind": "calc", "expr": below,
                        "type": {"kind": "logical"}, "names": ["young"]})),
                    constant("bare", json!({"kind": "calc", "expr": below})),
                    constant("columns", json!({"kind": "each", "expr": below})),
                    constant("type", json!({"kind": "type", "type": double})),
                    constant("list", json!({"kind": "list", "items": [
                        {"name": "a", "constant": one},
                        {"constant": {"kind": "list", "items": []}}
                    ]}))
                ]))},
                {"name": "mapped", "value": call("generic", "R8::map", json!([
                    {"name": "x", "value": x},
                    {"name": "f", "value": {"kind": "function", "name": "ns::clip"}},
                    {"name": "...", "value": {"kind": "named", "args": [
                        {"name": "lo", "value": x}, constant("hi", one)
                    ]}}
                ]))},
                {"name": "asked", "value": {"kind": "if", "condition": {"val": ["strict"]},
                    "then": {"kind": "question", "type": {"kind": "logical"}, "show": ["kept"]}}},
                {"name": "bare", "value": {"kind": "question", "type": {"kind": "logical"}}},
                {"name": "built", "value": {"kind": "if", "condition": {"val": ["bare"]},
                    "then": call("struct", "ns::Sample", json!([])),
                    "otherwise": {"kind": "earlier", "path": ["kept", "age"]}}},
                {"name": "sorted", "value": sample_programs(json!({"kind": "written",
                    "name": "a.bam", "type": {"kind": "file", "format": "bam",
                        "secondary_files": [".bai"]}}))},
                {"name": "index", "value": {"kind": "if", "condition": {"val": ["strict"]},
                    "then": {"kind": "program", "commands": [{"program": "STAR"}],
                        "result": {"kind": "written", "name": "index",
                            "type": {"kind": "directory", "must_contain": ["SA"]}}}}},
                {"name": "printed", "value": sample_programs(json!({"kind": "printed",
                    "name": "a.txt", "type": {"kind": "file"}}))},
                {"name": "trimmed", "value": sample_programs(json!({"kind": "several",
                    "outputs": [
                        {"label": "r1", "name": "1.fq", "type": {"kind": "file"}},
                        {"label": "r2", "name": "2.fq", "type": {"kind": "file"}}
                    ]}))},
                {"name": "last", "value": {"kind": "call",
                    "callee": {"kind": "variant", "name": "ns::E", "variant": "V"}}}
            ]
        }),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap()
}

/// What a workflow reaches: an entry of each kind. One has no digest, one has a
/// package, and one comes from a host that this version does not name.
fn sample_reached() -> Vec<Reached> {
    let of = |kind, at: &str, digest: Option<u8>, host: &str, package: Option<&str>| Reached {
        kind,
        name: q(at),
        digest: digest.map(|b| Digest([b; 32])),
        provider: Provider {
            host: name(host),
            package: package.map(Into::into),
        },
    };
    vec![
        of(ReachedKind::Type, "ns::Sample", Some(1), "r", None),
        of(ReachedKind::Function, "ns::clip", None, "julia", None),
        of(ReachedKind::Generic, "R8::map", Some(2), "r8", Some("R8")),
        of(ReachedKind::Trait, "ns::Shape", Some(3), "r", None),
    ]
}

fn sample_record() -> (Name, Vec<Entry>) {
    let ns = name("ns");
    let mut entries = vec![
        Entry {
            namespace: ns.clone(),
            declaration: Declaration::Type(sample_struct()),
        },
        Entry {
            namespace: ns.clone(),
            declaration: Declaration::Type(sample_table()),
        },
        Entry {
            namespace: ns.clone(),
            declaration: Declaration::Trait(sample_trait()),
        },
    ];
    entries.extend(sample_impls().into_iter().map(|i| Entry {
        namespace: ns.clone(),
        declaration: Declaration::Impl(i),
    }));
    for f in [
        serde_json::json!({
            "name": "clip",
            "description": "Limits values.",
            "params": [
                {"name": "x", "type": {"kind": "vec", "element": {"kind": "double"}}},
                {"name": "lo", "type": {"kind": "double"}, "default": 0},
                {"name": "hi", "type": {"kind": "double"}, "decided_default": true, "description": "The largest of `x`."},
                "..."
            ],
            "return_type": {"kind": "vec", "element": {"kind": "double"}},
            "rules": [{"invariant": {"<=": [{"val": ["lo"]}, {"val": ["hi"]}]}, "id": "LO_HI"}],
            "stochastic": true
        }),
        serde_json::json!({
            "name": "plain",
            "params": [{"name": "n", "type": {"kind": "integer"}}],
            "typed": "strict",
            "on": "ns::Lines"
        }),
    ] {
        entries.push(Entry {
            namespace: ns.clone(),
            declaration: Declaration::Function(
                common::from_value(f, &rtemis_r8::rules::NoLookup).unwrap(),
            ),
        });
    }
    entries.push(Entry {
        namespace: ns.clone(),
        declaration: Declaration::Workflow(WorkflowDef {
            reached: sample_reached(),
            ..sample_workflow()
        }),
    });
    (ns, entries)
}

fn encode_entries(entries: &[Entry]) -> Vec<u8> {
    record::encode(entries.iter().map(|e| {
        (
            &e.namespace,
            match &e.declaration {
                Declaration::Type(t) => DeclarationRef::Type(t),
                Declaration::Trait(t) => DeclarationRef::Trait(t),
                Declaration::Impl(i) => DeclarationRef::Impl(i),
                Declaration::Function(f) => DeclarationRef::Function(f),
                Declaration::Workflow(w) => DeclarationRef::Workflow(w),
            },
        )
    }))
}

#[test]
fn samples_of_every_member_round_trip() {
    let (_, entries) = sample_record();
    let bytes = encode_entries(&entries);
    let back = record::decode(&bytes).unwrap();
    assert_eq!(back, entries);
    // Literals come back to identical JSON text.
    let (Declaration::Type(a), Declaration::Type(b)) =
        (&entries[0].declaration, &back[0].declaration)
    else {
        panic!("a type first")
    };
    let text = |t: &TypeDef| {
        let form = rtemis_r8::ir::Mirrored::to_form(t, &rtemis_r8::rules::NoLookup).unwrap();
        serde_json::to_value(form).unwrap().to_string()
    };
    assert_eq!(text(a), text(b));
}

/// The golden record of the current format: `tests/fixtures/declarations.bin`
/// holds the samples as that format writes them, and `declarations.json` their
/// IR. With `R8_UPDATE_RECORD=1`, the test writes both files.
#[test]
fn the_golden_record_of_the_current_format_reads_and_writes_back() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures");
    let (_, entries) = sample_record();
    let bytes = encode_entries(&entries);
    let doc = document_of(&name("ns"), &entries);
    if std::env::var_os("R8_UPDATE_RECORD").is_some() {
        std::fs::write(dir.join("declarations.bin"), &bytes).unwrap();
        std::fs::write(
            dir.join("declarations.json"),
            doc.to_json(&rtemis_r8::rules::NoLookup).unwrap(),
        )
        .unwrap();
    }
    let golden = std::fs::read(dir.join("declarations.bin")).unwrap();
    let expected = IrDocument::from_json(
        &std::fs::read_to_string(dir.join("declarations.json")).unwrap(),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    let mut decoded = record::decode(&golden).unwrap();
    // A document leaves out what a workflow reaches.
    for e in &mut decoded {
        if let Declaration::Workflow(w) = &mut e.declaration {
            assert_eq!(std::mem::take(&mut w.reached), sample_reached());
        }
    }
    assert_eq!(document_of(&name("ns"), &decoded), expected);
    // The header names the writer; the payload from the checksum on is the
    // format's bytes, which the current encoder reproduces.
    let (format, _) = record::header(&golden).unwrap();
    assert_eq!(format, record::FORMAT);
    let payload = |b: &[u8]| {
        let (_, writer) = record::header(b).unwrap();
        b[4 + 1 + 1 + writer.len()..].to_vec()
    };
    assert_eq!(
        payload(&bytes),
        payload(&golden),
        "set R8_UPDATE_RECORD=1 only for a new layout of the record"
    );
}

/// A default of `type_semi_structured()` keeps the sign of `-0.0` in the record, as
/// a default of `type_double()` does, and the declaration's hash takes it as
/// `0.0`.
#[test]
fn a_semi_structured_default_keeps_the_sign_of_zero() {
    let ty = q("ns::Zero");
    let entries = |zero: f64| {
        let mut f = bare_field("j", FieldType::SemiStructured);
        f.default = Some(Box::new(Literal::List(Box::new([Literal::double(zero)]))));
        let TypeDef::Struct(mut def) = sample_struct() else {
            unreachable!()
        };
        def.name = name("Zero");
        def.extends = None;
        def.rules.clear();
        def.fields = vec![f];
        vec![Entry {
            namespace: name("ns"),
            declaration: Declaration::Type(TypeDef::Struct(def)),
        }]
    };
    let (negative, zero) = (entries(-0.0), entries(0.0));
    let bytes = encode_entries(&negative);
    assert_eq!(record::decode(&bytes).unwrap(), negative);
    assert_ne!(bytes, encode_entries(&zero));
    let hash =
        |e: &[Entry]| declaration_hash(&ty, &DocumentSet::from(vec![document_of(&name("ns"), e)]));
    assert_eq!(hash(&negative), hash(&zero));
}

/// The offset of the checksum: the magic bytes, the format, and the writer.
fn crc_offset(bytes: &[u8]) -> usize {
    let (_, writer) = record::header(bytes).unwrap();
    4 + 1 + 1 + writer.len()
}

/// `bytes` with the checksum recomputed over its payload.
fn reseal(mut bytes: Vec<u8>) -> Vec<u8> {
    let at = crc_offset(&bytes);
    let crc = record::crc32c(&bytes[at + 4..]).to_le_bytes();
    bytes[at..at + 4].copy_from_slice(&crc);
    bytes
}

/// The major and minor version of this crate.
fn release_parts() -> (u32, u32) {
    let release = record::release(env!("CARGO_PKG_VERSION"));
    let (major, minor) = release.split_once('.').unwrap();
    (major.parse().unwrap(), minor.parse().unwrap())
}

/// `bytes`, a record whose header holds a one-byte format after `magic` bytes
/// of magic and then the writer, with the writer `writer`.
fn with_writer(bytes: &[u8], magic: usize, writer: &str) -> Vec<u8> {
    let held = bytes[magic + 1] as usize;
    let mut out = bytes[..magic + 1].to_vec();
    out.push(writer.len() as u8);
    out.extend_from_slice(writer.as_bytes());
    out.extend_from_slice(&bytes[magic + 2 + held..]);
    out
}

#[test]
fn a_release_is_the_major_and_minor_version() {
    assert_eq!(record::release("0.7.2"), "0.7");
    assert_eq!(record::release("1.10.0"), "1.10");
    assert!(record::reads_writer(&format!(
        "{}.0",
        record::release(env!("CARGO_PKG_VERSION"))
    )));
}

#[test]
fn column_types_of_a_writer_of_another_release_are_refused() {
    let x = FieldType::Integer(IntegerType::default());
    let bytes = record::encode_column_types([("x", &x)]);
    assert_eq!(
        record::decode_column_types(&bytes).unwrap(),
        vec![("x".to_string(), x.clone())]
    );
    let (major, minor) = release_parts();
    let other = format!("{major}.{}.0", minor + 1);
    assert_eq!(
        record::decode_column_types(&with_writer(&bytes, 4, &other)),
        Err(RecordError::ColumnTypesWriter(other))
    );
    let patch = format!("{major}.{minor}.99");
    assert!(record::decode_column_types(&with_writer(&bytes, 4, &patch)).is_ok());
    let e = RecordError::ColumnTypesWriter("9.9.0".to_string());
    assert!(
        e.to_string()
            .starts_with("the column types were written by rtemis-r8 9.9.0")
    );
    assert_eq!(e.code(), "record_writer_version");
}

#[test]
fn damaged_and_hostile_records_return_errors() {
    let (_, entries) = sample_record();
    let bytes = encode_entries(&entries);
    // Every strict prefix is an error.
    for n in 0..bytes.len() {
        assert!(record::decode(&bytes[..n]).is_err(), "prefix of {n} bytes");
    }
    // A changed payload byte fails the checksum.
    let at = crc_offset(&bytes);
    let mut flipped = bytes.clone();
    flipped[at + 10] ^= 0x40;
    assert_eq!(record::decode(&flipped), Err(RecordError::Checksum));
    // With the checksum recomputed, every single-byte change of the payload
    // reaches the decoder, which returns without a panic.
    for i in at + 4..bytes.len() {
        for x in [0x01u8, 0x80, 0xff] {
            let mut b = bytes.clone();
            b[i] ^= x;
            let _ = record::decode(&reseal(b));
        }
    }
    // The header.
    let mut magic = bytes.clone();
    magic[0] = b'X';
    assert_eq!(record::decode(&magic), Err(RecordError::Magic));
    // A format other than the current one is refused.
    for other in [record::FORMAT as u8 - 1, record::FORMAT as u8 + 1] {
        let mut b = bytes.clone();
        b[4] = other;
        assert!(matches!(
            record::decode(&b),
            Err(RecordError::Newer { format, .. }) if format == u32::from(other)
        ));
        assert_eq!(record::check_header(&b), record::decode(&b).map(|_| ()));
    }
    // A writer of another major or minor version is refused, and a writer of
    // another patch version reads.
    let (major, minor) = release_parts();
    for other in [
        format!("{major}.{}.0", minor + 1),
        format!("{}.{minor}.0", major + 1),
    ] {
        assert_eq!(
            record::decode(&with_writer(&bytes, 4, &other)),
            Err(RecordError::Writer(other.clone()))
        );
        assert_eq!(
            record::check_header(&with_writer(&bytes, 4, &other)),
            Err(RecordError::Writer(other.clone()))
        );
    }
    assert!(record::decode(&with_writer(&bytes, 4, &format!("{major}.{minor}.99"))).is_ok());
    // The check of the header reads no payload: a record of a writer of
    // another patch version passes it.
    assert_eq!(
        record::check_header(&with_writer(&bytes, 4, &format!("{major}.{minor}.99"))),
        Ok(())
    );
    assert_eq!(record::check_header(&magic), Err(RecordError::Magic));
    let mut trailing = bytes.clone();
    trailing.push(0);
    assert_eq!(
        record::decode(&reseal(trailing)),
        Err(RecordError::Trailing)
    );
    // A count beyond the bytes that remain is refused before allocation.
    let mut huge = bytes[..at + 4].to_vec();
    huge.extend_from_slice(&[0xff, 0xff, 0xff, 0xff, 0x0f]);
    assert_eq!(record::decode(&reseal(huge)), Err(RecordError::Truncated));
    // An overlong varint is refused.
    let mut overlong = bytes[..at + 4].to_vec();
    overlong.extend_from_slice(&[0x81, 0x00]);
    assert_eq!(record::decode(&reseal(overlong)), Err(RecordError::Varint));
}

/// A length limit of a record is a varint of at most 32 bits.
#[test]
fn a_length_limit_beyond_32_bits_is_refused() {
    let t = TypeDef::Struct(StructDef {
        name: name("Limited"),
        description: String::new(),
        version: 1,
        fields: vec![bare_field(
            "x",
            FieldType::Vec {
                element: Box::new(FieldType::Logical),
                min_length: None,
                max_length: Some(u32::MAX),
                unique: false,
            },
        )],
        extends: None,
        rules: vec![],
        extensions: Default::default(),
    });
    let ns = name("ns");
    let bytes = record::encode([(&ns, DeclarationRef::Type(&t))]);
    assert!(record::decode(&bytes).is_ok());
    // 2^32 - 1 as a varint, and 2^32 in the same five bytes.
    let limit = [0xff, 0xff, 0xff, 0xff, 0x0f];
    let at = (0..bytes.len()).find(|&i| bytes[i..].starts_with(&limit));
    let mut beyond = bytes;
    beyond[at.unwrap()..][..5].copy_from_slice(&[0x80, 0x80, 0x80, 0x80, 0x10]);
    assert_eq!(record::decode(&reseal(beyond)), Err(RecordError::Varint));
}

#[test]
fn deep_nesting_is_refused() {
    let mut ty = FieldType::Logical;
    for _ in 0..200 {
        ty = FieldType::Vec {
            element: Box::new(ty),
            min_length: None,
            max_length: None,
            unique: false,
        };
    }
    let t = TypeDef::Struct(StructDef {
        name: name("Deep"),
        description: String::new(),
        version: 1,
        fields: vec![bare_field("x", ty)],
        extends: None,
        rules: vec![],
        extensions: Default::default(),
    });
    let ns = name("ns");
    let bytes = record::encode([(&ns, DeclarationRef::Type(&t))]);
    assert_eq!(record::decode(&bytes), Err(RecordError::Depth));
}

#[test]
fn an_expression_deeper_than_the_bound_of_a_rule_is_refused() {
    let record_of = |levels: u32| {
        let mut e = json!({"val": ["x"]});
        for _ in 1..levels {
            e = json!({"abs": [e]});
        }
        let t = TypeDef::Struct(StructDef {
            name: name("Deep"),
            description: String::new(),
            version: 1,
            fields: vec![bare_field("x", FieldType::Logical)],
            extends: None,
            rules: vec![RuleDef {
                id: None,
                invariant: serde_json::from_value(e).unwrap(),
                when: None,
                description: None,
                inherited_from: None,
            }],
            extensions: Default::default(),
        });
        let ns = name("ns");
        record::encode([(&ns, DeclarationRef::Type(&t))])
    };
    let max = rtemis_r8::rules::MAX_EXPRESSION_DEPTH;
    assert!(record::decode(&record_of(max)).is_ok());
    assert_eq!(
        record::decode(&record_of(max + 1)),
        Err(RecordError::ExpressionDepth)
    );
}

#[test]
fn the_declarations_of_a_value_read_back_from_their_record() {
    use rtemis_r8::canonical::declaration_record;
    use rtemis_r8::update::read_declaration_record;
    let mut checked = 0;
    for doc in documents() {
        let lookup = DocumentSet::from(vec![doc.clone()]);
        for def in &doc.types {
            let ty = QualifiedName {
                namespace: doc.namespace.clone(),
                name: def.name().clone(),
            };
            let bytes = declaration_record(&ty, &lookup);
            let hash = declaration_hash(&ty, &lookup);
            let read = read_declaration_record(&bytes, &ty, hash)
                .unwrap_or_else(|e| panic!("`{ty}`: {e}"));
            assert_eq!(declaration_hash(&ty, &read), hash, "`{ty}`");
            assert!(read_declaration_record(&bytes, &ty, Digest([0; 32])).is_err());
            checked += 1;
        }
    }
    assert!(checked > 100, "{checked} types");
}

#[test]
fn a_record_of_declarations_is_refused_with_its_reason() {
    use rtemis_r8::canonical::declaration_record;
    use rtemis_r8::update::{DeclarationRecordError, read_declaration_record};
    let doc = IrDocument::from_json(
        &json!({
            "$ir": 1,
            "namespace": "rr",
            "types": [
                {"kind": "struct", "name": "Inner", "description": "", "version": 1, "fields": [{"name": "a", "type": {"kind": "double"}, "description": ""}]},
                {"kind": "struct", "name": "Outer", "description": "", "version": 1, "fields": [{"name": "i", "type": {"kind": "named", "name": "rr::Inner"}, "description": ""}]},
                {"kind": "struct", "name": "Apart", "description": "", "version": 1, "fields": [{"name": "b", "type": {"kind": "logical"}, "description": ""}]}
            ]
        })
        .to_string(), &rtemis_r8::rules::NoLookup
    )
    .unwrap();
    let lookup = DocumentSet::from(vec![doc.clone()]);
    let outer = q("rr::Outer");
    let bytes = declaration_record(&outer, &lookup);
    let hash = declaration_hash(&outer, &lookup);
    // Two entries: the type and the type it reaches.
    assert_eq!(record::decode(&bytes).unwrap().len(), 2);
    assert!(read_declaration_record(&bytes, &outer, hash).is_ok());
    // Another format.
    let mut other = bytes.clone();
    other[4] = record::FORMAT as u8 - 1;
    let e = read_declaration_record(&other, &outer, hash)
        .unwrap_err()
        .to_string();
    assert!(
        e.contains(&format!("has format {}", record::FORMAT - 1)),
        "{e}"
    );
    // A record that does not decode is a fault of decoding, which a record of
    // another build of this version gives.
    let mut trailing = bytes.clone();
    trailing.push(0);
    let e = read_declaration_record(&reseal(trailing), &outer, hash).unwrap_err();
    assert_eq!(e, DeclarationRecordError::Record(RecordError::Trailing));
    assert!(RecordError::Trailing.is_decoding_failure());
    assert!(!RecordError::Checksum.is_decoding_failure());
    // Another hash.
    let e = read_declaration_record(&bytes, &outer, Digest([0; 32]))
        .unwrap_err()
        .to_string();
    assert!(e.contains("do not hash"), "{e}");
    // A type that the type does not reach, and a type twice.
    let entries = |names: &[&str]| -> Vec<u8> {
        record::encode(names.iter().map(|n| {
            let def = doc.types.iter().find(|t| t.name().as_str() == *n).unwrap();
            (&doc.namespace, DeclarationRef::Type(def))
        }))
    };
    let e = read_declaration_record(&entries(&["Apart", "Inner", "Outer"]), &outer, hash)
        .unwrap_err()
        .to_string();
    assert!(e.contains("does not reach"), "{e}");
    let e = read_declaration_record(&entries(&["Inner", "Inner", "Outer"]), &outer, hash)
        .unwrap_err()
        .to_string();
    assert!(e.contains("`rr::Inner` twice"), "{e}");
    // The record of a type that reaches one outside the lookup has no entry for
    // it, and reads back to the same hash.
    let alone = DocumentSet::from(vec![IrDocument {
        ir_version: rtemis_r8::ir::IR_VERSION,
        namespace: name("rr"),
        types: vec![doc.types[1].clone()],
        traits: Vec::new(),
        impls: Vec::new(),
        functions: Vec::new(),
        workflows: Vec::new(),
    }]);
    let bytes = declaration_record(&outer, &alone);
    assert_eq!(record::decode(&bytes).unwrap().len(), 1);
    let hash = declaration_hash(&outer, &alone);
    assert!(read_declaration_record(&bytes, &outer, hash).is_ok());
}

/// A question's flags that this version of the record does not define are
/// refused, the bits reserved for who answers and for a vote among them.
#[test]
fn the_reserved_flags_of_a_question_are_refused() {
    let def: WorkflowDef = common::from_value(
        json!({"name": "w", "params": [], "steps": [
            {"name": "a", "value": {"kind": "question", "type": {"kind": "logical"}}}
        ]}),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    let ns = name("ns");
    // The flags of the question are the last byte before the count of what the
    // workflow reaches.
    let bytes = record::encode([(&ns, DeclarationRef::Workflow(&def))]);
    assert!(record::decode(&bytes).is_ok());
    for flags in [1, 2] {
        let mut b = bytes.clone();
        let at = b.len() - 2;
        b[at] = flags;
        assert_eq!(
            record::decode(&reseal(b)),
            Err(RecordError::Tag("question", flags))
        );
    }
}

/// The flags of a step of programs and of a command that this version of the
/// record does not define are refused, and so is the tag reserved for an
/// argument joined of several.
#[test]
fn the_reserved_bytes_of_programs_are_refused() {
    let def: WorkflowDef = common::from_value(
        json!({"name": "w", "params": [], "steps": [
            {"name": "a", "value": {"kind": "program",
                "commands": [{"program": "p", "args": [{"kind": "text", "text": "z"}]}],
                "result": {"kind": "printed", "name": "a", "type": {"kind": "file"}}}}
        ]}),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    let ns = name("ns");
    let bytes = record::encode([(&ns, DeclarationRef::Workflow(&def))]);
    // The step's flags, no standard input, one command, its flags, its name,
    // one argument, and that argument's tag.
    let form = [0, 0, 1, 0, 1, b'p', 1, 0, 1, b'z'];
    let at = (bytes.windows(form.len())).position(|w| w == form).unwrap();
    for (offset, what, tag) in [
        (0, "program", 1),
        (3, "command", 1),
        (3, "command", 2),
        (7, "program argument", 2),
    ] {
        let mut b = bytes.clone();
        b[at + offset] = tag;
        let refused = Err(RecordError::Tag(what, tag));
        assert_eq!(record::decode(&reseal(b)), refused, "{what}");
    }
}

/// A constant list and the arguments of a map nest at most as deep as every
/// other tree of a record.
#[test]
fn a_workflow_that_nests_too_deep_is_refused() {
    let of = |argument: Argument| WorkflowDef {
        name: name("w"),
        description: String::new(),
        params: Vec::new(),
        positional: None,
        return_type: None,
        rules: Vec::new(),
        steps: vec![Step {
            name: name("a"),
            value: StepValue::Always(Action::Call(StepCall {
                callee: Callee::Function(q("ns::f")),
                args: vec![("x".into(), argument)],
            })),
        }],
        reached: Vec::new(),
    };
    let mut list = Constant::List(Vec::new());
    let mut named = Argument::Named(Vec::new());
    for _ in 0..200 {
        list = Constant::List(vec![(None, list)]);
        named = Argument::Named(vec![("x".into(), named)]);
    }
    let ns = name("ns");
    for def in [of(Argument::Constant(list)), of(named)] {
        let bytes = record::encode([(&ns, DeclarationRef::Workflow(&def))]);
        assert_eq!(record::decode(&bytes), Err(RecordError::Depth));
    }
}
