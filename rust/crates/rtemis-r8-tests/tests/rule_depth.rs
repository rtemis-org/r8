//! A rule's expression at the bound of its depth, `rules::MAX_EXPRESSION_DEPTH`, in
//! each document that holds one: a declaration, a value document with
//! `"$ir"` around the deepest envelope, a variant's computed field, and a
//! table's `"$rules"`, and in a filter's condition. Each is read at the bound
//! and refused one level beyond it.

use rtemis_r8::canonical::{document_with, read_document};
use rtemis_r8::ir::{
    CharacterType, FieldDef, FieldType, IrDocument, RuleDef, TypeDef, check_document,
};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::rules::{
    CompiledRule, ExprPlace, MAX_EXPRESSION_DEPTH, NoLookup, NoSession, RowRule, parse,
};
use serde_json::{Value, json};

/// An expression of `levels` levels over the field `name`: `abs()` around
/// `abs()` around its path, each call one level and the path one.
fn nested(name: &str, levels: u32) -> Value {
    let mut e = json!({"val": [name]});
    for _ in 1..levels {
        e = json!({"abs": [e]});
    }
    e
}

/// The declaration of the enum `ns::E`, whose variant `V` computes `b` by an
/// expression of `levels` levels.
fn declaration(levels: u32) -> String {
    json!({"$ir": 1, "namespace": "ns", "types": [{
        "kind": "enum", "name": "E", "version": 1,
        "variants": [{"name": "V", "kind": "struct", "fields": [
            {"name": "a", "type": {"kind": "double"}},
            {"name": "b", "type": {"kind": "option", "inner": {"kind": "double"}},
                "resolve": {"policy": "computed", "expr": nested("a", levels)}}
        ]}]
    }]})
    .to_string()
}

fn codes<T>(r: Result<T, Vec<rtemis_r8::validate::ValueError>>) -> Vec<&'static str> {
    r.err()
        .unwrap_or_default()
        .into_iter()
        .map(|e| e.code)
        .collect()
}

#[test]
fn a_declaration_reads_and_writes_at_the_bound_and_refuses_beyond_it() {
    let doc =
        IrDocument::from_json(&declaration(MAX_EXPRESSION_DEPTH), &NoLookup).expect("at the bound");
    assert_eq!(check_document(&doc), []);
    let written = doc.to_json(&NoLookup).expect("written");
    assert!(IrDocument::from_json(&written, &NoLookup).is_ok());
    let beyond =
        IrDocument::from_json(&declaration(MAX_EXPRESSION_DEPTH + 1), &NoLookup).expect("JSON");
    let e = check_document(&beyond);
    assert_eq!(
        e.iter()
            .map(|e| (e.code, e.path.as_str()))
            .collect::<Vec<_>>(),
        [("too_deep", "/types/0/variants/0/fields/1/resolve/expr")]
    );
    assert!(
        e[0].message_in(&rtemis_r8::problem::Neutral)
            .starts_with("an expression must nest at most 58 levels"),
        "{e:?}"
    );
}

#[test]
fn a_value_document_with_its_declarations_reads_at_the_bound() {
    let doc =
        IrDocument::from_json(&declaration(MAX_EXPRESSION_DEPTH), &NoLookup).expect("at the bound");
    let ty = QualifiedName::parse("ns::E").unwrap();
    let value = json!({"type": "V", "a": 1.0});
    let hash = |q: &QualifiedName| rtemis_r8::identity::value_declaration_hash(q, &doc);
    let text = document_with(rtemis_r8::access::Json::new(&value), &ty, &doc, true, &hash);
    assert!(text.contains("\"$ir\""));
    assert_eq!(codes(read_document(&text, &ty, &doc)), Vec::<&str>::new());
    // The envelope and the expression take 126 of serde_json's 127
    // containers: one level more is two containers more than it reads.
    let deeper = text.replace(
        &nested("a", MAX_EXPRESSION_DEPTH).to_string(),
        &nested("a", MAX_EXPRESSION_DEPTH + 1).to_string(),
    );
    assert_ne!(deeper, text);
    assert!(serde_json::from_str::<Value>(&deeper).is_err());
}

#[test]
fn a_table_s_rules_read_at_the_bound_and_refuse_beyond_it() {
    let doc = IrDocument::from_json(
        &json!({"$ir": 1, "namespace": "ns", "types": [{
            "kind": "table", "name": "T", "version": 1, "open": true,
            "columns": [{"name": "x", "type": {"kind": "double"}}]
        }]})
        .to_string(),
        &NoLookup,
    )
    .unwrap();
    let ty = QualifiedName::parse("ns::T").unwrap();
    let text = |levels: u32| {
        json!({"$type": "ns::T", "$types": {"ns::T": 1}, "$length": 2, "x": [1.0, 2.0],
            "$rules": [{"id": "DEEP", "invariant": {">": [nested("x", levels - 1), 0]}}]})
        .to_string()
    };
    assert_eq!(
        codes(read_document(&text(MAX_EXPRESSION_DEPTH), &ty, &doc)),
        Vec::<&str>::new()
    );
    assert_eq!(
        codes(read_document(&text(MAX_EXPRESSION_DEPTH + 1), &ty, &doc)),
        ["too_deep"]
    );
}

/// A filter's condition beyond the bound is refused as `too_deep` before the
/// compiler's recursion, and one at the bound compiles.
#[test]
fn a_filter_compiles_at_the_bound_and_is_refused_beyond_it() {
    let doc = IrDocument::from_json(
        &json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "struct", "name": "S",
            "version": 1, "fields": [{"name": "x", "type": {"kind": "double"}}]}]})
        .to_string(),
        &NoLookup,
    )
    .unwrap();
    let TypeDef::Struct(s) = &doc.types[0] else {
        panic!("a struct")
    };
    let fields = s.fields.as_slice();
    let condition =
        |levels: u32| serde_json::from_value(json!({">": [nested("x", levels - 1), 0]})).unwrap();
    assert!(RowRule::filter(&condition(MAX_EXPRESSION_DEPTH), &fields, &doc).is_ok());
    let e =
        RowRule::filter(&condition(MAX_EXPRESSION_DEPTH + 1), &fields, &doc).expect_err("refused");
    assert_eq!(
        e.iter()
            .map(|e| (e.code, e.path.as_str()))
            .collect::<Vec<_>>(),
        [("too_deep", "/invariant")]
    );
}

/// The text of a rule is read to the bound that its tree keeps, whichever way its
/// condition is written: `any()`, the closure, the call, and the element are four levels.
#[test]
fn a_condition_is_read_at_the_bound_in_each_spelling() {
    let array = FieldType::Vec {
        element: Box::new(FieldType::Character(CharacterType::default())),
        min_length: None,
        max_length: None,
        unique: false,
    };
    let fields = [FieldDef::new(Name::new("x").unwrap(), array)];
    for condition in ["is_missing", "is_missing(.x)", "|v| is_missing(v)"] {
        let read = |levels: u32| {
            let around = (levels - 4) as usize;
            let text = format!(
                "{}any(x, {condition}){}",
                "!(".repeat(around),
                ")".repeat(around)
            );
            parse(&text, ExprPlace::Rule, &NoSession)
        };
        let rule = RuleDef {
            id: None,
            invariant: read(MAX_EXPRESSION_DEPTH).expect(condition),
            when: None,
            description: None,
            inherited_from: None,
        };
        let compiled = CompiledRule::compile(&rule, &fields, &NoLookup);
        assert!(compiled.is_ok(), "{condition}: {:?}", compiled.err());
        let e = read(MAX_EXPRESSION_DEPTH + 1).expect_err(condition);
        assert_eq!(e.code, "too_deep", "{condition}");
    }
}
