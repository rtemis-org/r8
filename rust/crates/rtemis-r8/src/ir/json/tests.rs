//! The two-phase read of IR documents: defaults read by their types, against
//! the documents read and the caller's lookup, and refused at their places.

use serde_json::{Value, json};

use crate::ir::{IrDocument, Literal, ReadError};
use crate::rules::{DocumentSet, NoLookup};

/// A document of the namespace `ns` with the types `types` and the traits
/// `traits`.
fn doc(ns: &str, types: Value, traits: Value) -> String {
    json!({"$ir": 1, "namespace": ns, "types": types, "traits": traits}).to_string()
}

/// The struct `name` with the fields `fields`.
fn st(name: &str, fields: Value) -> Value {
    json!({"kind": "struct", "name": name, "version": 1, "fields": fields})
}

/// The code and the path of each problem of a refused read.
fn problems(r: Result<impl std::fmt::Debug, ReadError>) -> Vec<(String, String)> {
    match r {
        Err(ReadError::Declaration(es)) => es
            .into_iter()
            .map(|e| (e.code.to_string(), e.path))
            .collect(),
        other => panic!("expected problems of a declaration, got {other:?}"),
    }
}

fn pair(code: &str, path: &str) -> (String, String) {
    (code.to_string(), path.to_string())
}

/// `Point`, of a double `x`, and `Shape`, whose field `at` is a `Point` with
/// the default `at`.
fn shapes(at: Value) -> String {
    doc(
        "g",
        json!([
            st("Point", json!([{"name": "x", "type": {"kind": "double"}}])),
            st(
                "Shape",
                json!([{"name": "at", "type": {"kind": "named", "name": "g::Point"}, "default": at}])
            ),
        ]),
        json!([]),
    )
}

#[test]
fn a_default_of_a_struct_reads_by_the_members_of_the_struct() {
    let d = IrDocument::from_json(&shapes(json!({"x": 1})), &NoLookup).unwrap();
    assert_eq!(d.types.len(), 2);
    assert_eq!(
        problems(IrDocument::from_json(
            &shapes(json!({"x": 1, "y": 2})),
            &NoLookup
        )),
        [pair("default_invalid", "/types/1/fields/0/default")]
    );
    assert_eq!(
        problems(IrDocument::from_json(
            &shapes(json!({"x": "one"})),
            &NoLookup
        )),
        [pair("default_invalid", "/types/1/fields/0/default/x")]
    );
}

#[test]
fn a_refusal_names_the_default_and_its_reason() {
    let e = IrDocument::from_json(&shapes(json!({"x": 1, "y": 2})), &NoLookup).unwrap_err();
    let ReadError::Declaration(es) = &e else {
        panic!("{e:?}")
    };
    assert_eq!(
        es[0].message_in(&crate::problem::Neutral),
        "the default of `at` is invalid: the type declares no member `y`"
    );
    assert!(e.to_string().starts_with("invalid IR document:\n- "), "{e}");
    let big = doc(
        "g",
        json!([st(
            "N",
            json!([{"name": "n", "type": {"kind": "integer"}, "default": 3000000000_u64}])
        )]),
        json!([]),
    );
    let ReadError::Declaration(es) = IrDocument::from_json(&big, &NoLookup).unwrap_err() else {
        panic!()
    };
    assert_eq!(
        es[0].message_in(&crate::problem::Neutral),
        "the default of `n` must be an integer from -2147483647 to 2147483647, not 3000000000"
    );
}

/// `a::Point` in one document, and `b::Shape`, whose default is a
/// `a::Point`, in another.
fn two_documents() -> [String; 2] {
    [
        doc(
            "a",
            json!([st(
                "Point",
                json!([{"name": "x", "type": {"kind": "double"}}])
            )]),
            json!([]),
        ),
        doc(
            "b",
            json!([st(
                "Shape",
                json!([{"name": "at", "type": {"kind": "named", "name": "a::Point"}, "default": {"x": 1}}])
            )]),
            json!([]),
        ),
    ]
}

#[test]
fn a_default_reads_by_a_type_of_another_document_of_the_set_or_of_the_lookup() {
    let [a, b] = two_documents();
    let set = DocumentSet::from_json(&[&a, &b], &NoLookup).unwrap();
    assert_eq!(set.documents().len(), 2);
    let points = IrDocument::from_json(&a, &NoLookup).unwrap();
    assert!(IrDocument::from_json(&b, &points).is_ok());
    let alone = IrDocument::from_json(&b, &NoLookup).unwrap_err();
    let ReadError::Declaration(es) = &alone else {
        panic!("{alone:?}")
    };
    assert_eq!(es[0].path, "/types/0/fields/0/default");
    assert_eq!(
        es[0].message_in(&crate::problem::Neutral),
        "the default of `at` is invalid: the type `a::Point` is not declared"
    );
}

#[test]
fn a_set_names_the_document_of_each_problem() {
    let [a, b] = two_documents();
    assert_eq!(
        problems(DocumentSet::from_json(&[&b], &NoLookup)),
        [pair("default_invalid", "/0/types/0/fields/0/default")]
    );
    let e = DocumentSet::from_json(
        &[a.as_str(), "{\"$ir\": 2, \"namespace\": \"c\"}"],
        &NoLookup,
    )
    .unwrap_err();
    assert!(
        matches!(&e, ReadError::Document { index: 1, error } if matches!(**error, ReadError::Version { found: 2 })),
        "{e:?}"
    );
    assert_eq!(
        e.to_string(),
        "document 1: IR document version 2 is not supported; this rtemis-r8 reads version 1"
    );
}

#[test]
fn a_default_of_dyn_reads_by_the_trait_and_its_impls() {
    let text = json!({
        "$ir": 1, "namespace": "k",
        "types": [
            {"kind": "struct", "name": "Linear", "version": 1, "fields": []},
            st("Fit", json!([{"name": "kernel", "type": {"kind": "dyn", "trait": "k::Kernel"}, "default": {"kind": "Linear"}}]))
        ],
        "traits": [{"name": "Kernel", "tag": "kind", "methods": []}],
        "impls": [{"trait": "k::Kernel", "target": {"kind": "named", "name": "k::Linear"}, "methods": []}]
    })
    .to_string();
    IrDocument::from_json(&text, &NoLookup).unwrap();
    let other = text.replace("{\"kind\":\"Linear\"}", "{\"kind\":\"Radial\"}");
    assert_eq!(
        problems(IrDocument::from_json(&other, &NoLookup))[0].0,
        "default_invalid"
    );
}

#[test]
fn a_column_default_of_an_inline_table_reads_in_the_second_phase() {
    let table = |d: Value| {
        doc(
            "t",
            json!([st(
                "Visit",
                json!([{"name": "labs", "type": {"kind": "table", "columns": [
                    {"name": "value", "type": {"kind": "double"}, "default": d}
                ]}}])
            )]),
            json!([]),
        )
    };
    IrDocument::from_json(&table(json!(0)), &NoLookup).unwrap();
    assert_eq!(
        problems(IrDocument::from_json(&table(json!("abc")), &NoLookup)),
        [pair(
            "default_invalid",
            "/types/0/fields/0/type/columns/0/default"
        )]
    );
}

#[test]
fn a_parameter_default_takes_a_type_and_a_typed_one_reads_by_it() {
    let f = |param: Value| {
        json!({"$ir": 1, "namespace": "f", "functions": [{"name": "g", "params": [param]}]})
            .to_string()
    };
    assert_eq!(
        problems(IrDocument::from_json(
            &f(json!({"name": "n", "default": 1})),
            &NoLookup
        )),
        [pair("param_default", "/functions/0/params/0/default")]
    );
    let typed = json!({"name": "n", "type": {"kind": "option", "inner": {"kind": "integer"}}, "default": null});
    IrDocument::from_json(&f(typed), &NoLookup).unwrap();
    let wrong = json!({"name": "n", "type": {"kind": "date"}, "default": "today"});
    assert_eq!(
        problems(IrDocument::from_json(&f(wrong), &NoLookup)),
        [pair("default_invalid", "/functions/0/params/0/default")]
    );
}

#[test]
fn a_default_of_a_type_too_deep_is_refused_at_the_type() {
    let mut ty = json!({"kind": "double"});
    for _ in 0..crate::validate::MAX_NESTING {
        ty = json!({"kind": "vec", "element": ty});
    }
    let deep = doc(
        "d",
        json!([st("D", json!([{"name": "v", "type": ty, "default": []}]))]),
        json!([]),
    );
    assert_eq!(
        problems(IrDocument::from_json(&deep, &NoLookup)),
        [pair("too_deep", "/types/0/fields/0/type")]
    );
}

#[test]
fn a_field_holds_its_default_as_the_literal_of_its_type() {
    let d = IrDocument::from_json(&shapes(json!({"x": 1})), &NoLookup).unwrap();
    let crate::ir::TypeDef::Struct(s) = &d.types[1] else {
        panic!()
    };
    let one = Literal::Record(Box::new([("x".into(), Literal::double(1.0))]));
    assert_eq!(s.fields[0].default.as_deref(), Some(&one));
}

#[test]
fn the_null_default_is_held_at_an_option_of_a_scalar_type_and_dropped_at_another_option() {
    let field = |ty: Value| {
        doc(
            "n",
            json!([st("S", json!([{"name": "x", "type": ty, "default": null}]))]),
            json!([]),
        )
    };
    let default = |text: &str| {
        let d = IrDocument::from_json(text, &NoLookup).unwrap();
        let crate::ir::TypeDef::Struct(s) = &d.types[0] else {
            panic!()
        };
        s.fields[0].default.clone()
    };
    let written = |text: &str| {
        let d = IrDocument::from_json(text, &NoLookup).unwrap();
        d.to_json(&NoLookup).unwrap()
    };
    // At an option of a scalar type, the declaration with the default and the
    // one without it are two forms, and the text keeps the default.
    let scalar = field(json!({"kind": "option", "inner": {"kind": "double"}}));
    assert_eq!(default(&scalar).as_deref(), Some(&Literal::Null));
    assert!(written(&scalar).contains(r#""default":null"#));
    assert_eq!(default(&written(&scalar)), default(&scalar));
    let hash = |text: &str| {
        let d = IrDocument::from_json(text, &NoLookup).unwrap();
        let q = crate::name::QualifiedName::parse("n::S").unwrap();
        crate::identity::declaration_hash(&q, &d)
    };
    let stated = scalar.replace(r#","default":null"#, "");
    assert_ne!(stated, scalar);
    assert_ne!(hash(&stated), hash(&scalar));
    // At an option of another type, an omitted member is its null.
    let vec = json!({"kind": "vec", "element": {"kind": "double"}});
    let option = field(json!({"kind": "option", "inner": vec}));
    assert_eq!(default(&option), None);
    assert!(!written(&option).contains("default"));
    // At a type other than an option, `null` is held, and the declaration
    // check refuses it.
    let double = field(json!({"kind": "double"}));
    assert_eq!(default(&double).as_deref(), Some(&Literal::Null));
    let d = IrDocument::from_json(&double, &NoLookup).unwrap();
    let problems = crate::ir::check_document(&d);
    assert_eq!(problems.len(), 1, "{problems:?}");
    assert_eq!(problems[0].code, "default_invalid");
    assert_eq!(problems[0].path, "/types/0/fields/0/default");
}

#[test]
fn the_writer_writes_each_default_in_the_form_of_its_type() {
    let text = shapes(json!({"x": 1}));
    let d = IrDocument::from_json(&text, &NoLookup).unwrap();
    let written: Value = serde_json::from_str(&d.to_json(&NoLookup).unwrap()).unwrap();
    assert_eq!(
        written["types"][1]["fields"][0]["default"],
        json!({"x": 1.0})
    );
    assert_eq!(
        IrDocument::from_json(&written.to_string(), &NoLookup).unwrap(),
        d
    );
}

#[test]
fn the_writer_of_a_type_refuses_a_default_whose_type_it_does_not_hold() {
    let d = IrDocument::from_json(&shapes(json!({"x": 1})), &NoLookup).unwrap();
    let shape = d.types[1].clone();
    assert!(crate::ir::Mirrored::to_form(&shape, &NoLookup).is_err());
    assert!(crate::ir::Mirrored::to_form(&shape, &d).is_ok());
}

/// The extensions of the struct `name`'s only field, as `ext` gives them.
fn extended(ext: Value) -> String {
    doc(
        "x",
        json!([st(
            "T",
            json!([{"name": "a", "type": {"kind": "double"}, "extensions": ext}])
        )]),
        json!([]),
    )
}

#[test]
fn an_extension_reads_in_the_json_form_of_a_free_form_value_and_writes_back_as_read() {
    use crate::ir::{Double, TypeDef};
    let text = extended(json!({
        "x:a": [null, true, {"$integer": 1}, {"$integer": 1.0}, 1, 1.0, 1e1,
                2147483648u64, {"$integer": -2147483647}, 1e300, "s"],
        "x:b": {"z": 1, "a": {"k": []}}
    }));
    let d = IrDocument::from_json(&text, &NoLookup).unwrap();
    let TypeDef::Struct(s) = &d.types[0] else {
        panic!("a struct")
    };
    let ext = s.fields[0].extensions.as_deref().unwrap();
    // `{"$integer": n}` is an integer and a plain number a double, so `1`,
    // `1.0`, and `1e0` are one value and `{"$integer": 1}` another.
    let double = |x: f64| Literal::Double(Double::constant(x).unwrap());
    assert_eq!(
        ext["x:a"],
        Literal::List(Box::new([
            Literal::Null,
            Literal::Logical(true),
            Literal::Integer(1),
            Literal::Integer(1),
            double(1.0),
            double(1.0),
            double(10.0),
            double(2_147_483_648.0),
            Literal::Integer(-2_147_483_647),
            double(1e300),
            Literal::Character("s".into()),
        ]))
    );
    // An object is a map in the code-point order of its names.
    let Literal::Map(m) = &ext["x:b"] else {
        panic!("a map")
    };
    assert_eq!(m.iter().map(|(k, _)| &**k).collect::<Vec<_>>(), ["a", "z"]);
    let written: Value = serde_json::from_str(&d.to_json(&NoLookup).unwrap()).unwrap();
    assert_eq!(
        written["types"][0]["fields"][0]["extensions"]["x:a"].to_string(),
        "[null,true,{\"$integer\":1},{\"$integer\":1},1,1,10,2147483648,\
         {\"$integer\":-2147483647},1e+300,\"s\"]"
    );
    assert_eq!(
        IrDocument::from_json(&written.to_string(), &NoLookup).unwrap(),
        d
    );
}

/// A value of an extension without a literal is `extension_value_invalid`
/// at its place in the document, and a refused tag's number is suggested as
/// a double.
#[test]
fn an_extension_without_a_literal_is_refused_at_its_place() {
    let at = "/types/0/fields/0/extensions";
    for (ext, path, found) in [
        (
            json!({"x:a": {"$integer": 2147483648u64}}),
            "/x:a/$integer",
            "write `2147483648`, a double",
        ),
        (
            json!({"x:a": [{"$integer": -2147483648i64}]}),
            "/x:a/0/$integer",
            "write `-2147483648`, a double",
        ),
        (
            json!({"x:a": {"k": {"$integer": 1.5}}}),
            "/x:a/k/$integer",
            "write `1.5`, a double",
        ),
        (json!({"x:a": {"$integer": "1"}}), "/x:a/$integer", "string"),
        (json!({"x/a": {"": 1}}), "/x~1a", "a name for every element"),
    ] {
        let Err(ReadError::Declaration(problems)) =
            IrDocument::from_json(&extended(ext.clone()), &NoLookup)
        else {
            panic!("{ext} reads")
        };
        let [e] = problems.as_slice() else {
            panic!("{ext}: {problems:?}")
        };
        assert_eq!(e.code, "extension_value_invalid", "{ext}");
        assert_eq!(e.path, format!("{at}{path}"), "{ext}");
        assert!(
            e.message_in(&crate::problem::Neutral).contains(found),
            "{ext}: {}",
            e.message_in(&crate::problem::Neutral)
        );
    }
    let mut deep = json!(1);
    for _ in 0..=crate::validate::MAX_NESTING {
        deep = json!([deep]);
    }
    let Err(ReadError::Declaration(problems)) =
        IrDocument::from_json(&extended(json!({"x:a": deep})), &NoLookup)
    else {
        panic!("a deep extension reads")
    };
    assert!(
        problems[0]
            .message_in(&crate::problem::Neutral)
            .contains("nests deeper"),
        "{problems:?}"
    );
}

/// A host's form reads an extension's numbers in their kinds, and a value
/// without a literal is `extension_value_invalid` at its place.
#[test]
fn an_extension_of_a_hosts_form_is_refused_at_its_place() {
    use crate::ir::{FieldDef, Mirrored};
    let field = json!({"name": "a", "type": {"kind": "double"},
        "extensions": {"x:a": {"k": [1, 2.5]}, "x:b": {"k": [3000000000u64]}}});
    let form: super::forms::FieldForm =
        crate::semi_structured::in_host_form(|| serde_json::from_value(field)).unwrap();
    let Err(ReadError::Declaration(problems)) = FieldDef::from_form(form, &NoLookup) else {
        panic!("the field reads")
    };
    let [e] = problems.as_slice() else {
        panic!("{problems:?}")
    };
    assert_eq!(
        (e.code, e.path.as_str()),
        ("extension_value_invalid", "/extensions/x:b/k/0")
    );
}

/// A structure that is no IR document is one problem, `declaration_not_read`, at the
/// document, whose message holds serde_json's line and column; a default
/// that is no value of its type keeps its own code.
#[test]
fn a_structure_of_no_ir_form_is_declaration_not_read_with_its_line_and_column() {
    let field = json!({"name": "a", "type": {"kind": "quaternion"}});
    let text = doc("ns", json!([st("T", json!([field]))]), json!([]));
    let ps = IrDocument::from_json(&text, &NoLookup)
        .unwrap_err()
        .problems();
    assert_eq!(ps.len(), 1);
    assert_eq!(
        (ps[0].code, ps[0].path.as_str()),
        ("declaration_not_read", "")
    );
    assert!(
        ps[0]
            .message_in(&crate::problem::Neutral)
            .contains("quaternion"),
        "{}",
        ps[0].message_in(&crate::problem::Neutral)
    );
    assert!(
        ps[0]
            .message_in(&crate::problem::Neutral)
            .contains("line 1 column"),
        "{}",
        ps[0].message_in(&crate::problem::Neutral)
    );
}

#[test]
fn a_document_with_migrations_does_not_read() {
    let text = json!({"$ir": 1, "namespace": "x", "types": [{
        "kind": "struct", "name": "T", "version": 2, "fields": [],
        "migrations": [{"from_version": 1, "steps": []}]
    }]})
    .to_string();
    let e = IrDocument::from_json(&text, &NoLookup).unwrap_err();
    assert!(e.to_string().contains("migrations"), "{e}");
}

#[test]
fn a_document_with_aliases_does_not_read() {
    let kinds = [
        json!({"kind": "struct", "name": "T", "version": 1, "fields": []}),
        json!({"kind": "table", "name": "T", "version": 1, "columns": []}),
        json!({"kind": "enum", "name": "T", "version": 1, "variants": [{"name": "A", "kind": "unit"}]}),
    ];
    for kind in kinds {
        IrDocument::from_json(
            &json!({"$ir": 1, "namespace": "x", "types": [kind.clone()]}).to_string(),
            &NoLookup,
        )
        .unwrap();
        for aliases in [json!([]), json!(["old::T"])] {
            let mut ty = kind.clone();
            ty["aliases"] = aliases;
            let text = json!({"$ir": 1, "namespace": "x", "types": [ty]}).to_string();
            let e = IrDocument::from_json(&text, &NoLookup).unwrap_err();
            assert!(e.to_string().contains("aliases"), "{e}");
        }
    }
}

#[test]
fn the_kind_of_a_field_type_is_the_tag_of_its_document() {
    let d = json!({"kind": "double"});
    let types = [
        json!({"kind": "logical"}),
        json!({"kind": "integer"}),
        json!({"kind": "position"}),
        d.clone(),
        json!({"kind": "character"}),
        json!({"kind": "raw"}),
        json!({"kind": "date"}),
        json!({"kind": "posixct"}),
        json!({"kind": "posixct_open"}),
        json!({"kind": "civil_datetime"}),
        json!({"kind": "factor", "levels": ["a"]}),
        json!({"kind": "factor_open"}),
        json!({"kind": "matrix", "element": d}),
        json!({"kind": "array", "element": d}),
        json!({"kind": "sparse_matrix", "element": d}),
        json!({"kind": "matrix_of", "of": "ns::P"}),
        json!({"kind": "table", "columns": []}),
        json!({"kind": "table_of", "of": "ns::P"}),
        json!({"kind": "semi_structured"}),
        json!({"kind": "host_class", "host": "r", "class": "lm", "system": "s3"}),
        json!({"kind": "vec", "element": d}),
        json!({"kind": "option", "inner": d}),
        json!({"kind": "btree_map", "value": d}),
        json!({"kind": "index_map", "value": d}),
        json!({"kind": "named", "name": "ns::P"}),
        json!({"kind": "dyn", "trait": "ns::Fit"}),
        json!({"kind": "subtype", "of": "ns::P"}),
    ];
    for t in types {
        let ty: crate::ir::FieldType = serde_json::from_value(t.clone()).unwrap();
        assert_eq!(ty.kind(), t["kind"], "{t}");
    }
}

#[test]
fn a_rule_over_an_enum_of_another_document_is_left_to_the_check_that_holds_it() {
    let kernels = doc(
        "a",
        json!([{"kind": "enum", "name": "Kernel", "tag": "type", "version": 1,
            "variants": [{"name": "Linear", "kind": "unit"}, {"name": "Rbf", "kind": "unit"}]}]),
        json!([]),
    );
    let mut fit = st(
        "Fit",
        json!([{"name": "kernel", "type": {"kind": "named", "name": "a::Kernel"},
            "default": {"type": "Rbf"}}]),
    );
    fit["rules"] = json!([{"invariant": {"is_variant": [{"val": ["kernel"]}, "Rbf"]}}]);
    let kernels = IrDocument::from_json(&kernels, &NoLookup).unwrap();
    let fits = IrDocument::from_json(&doc("b", json!([fit]), json!([])), &kernels).unwrap();
    assert_eq!(crate::ir::check_document(&fits), []);
}
