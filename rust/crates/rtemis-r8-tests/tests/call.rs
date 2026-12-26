//! The JSON Schema of a function's arguments, over the declarations of the
//! suite `conformance/call/read.json`, and the messages of the check of the
//! rules over a declaration's constant defaults.

use std::path::Path;

use rtemis_r8::access::Json;
use rtemis_r8::call::{arguments_schema, write_call};
use rtemis_r8::ir::IrDocument;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::Neutral;
use rtemis_r8::rules::DocumentSet;
use serde_json::{Value, json};

fn suite() -> DocumentSet {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../conformance/call/read.json");
    let suite: Value = serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();
    DocumentSet::from(vec![
        IrDocument::from_json(&suite["ir"].to_string(), &rtemis_r8::rules::NoLookup).unwrap(),
    ])
}

fn q(s: &str) -> QualifiedName {
    QualifiedName::parse(s).unwrap()
}

#[test]
fn the_schema_of_arguments_states_each_parameter() {
    let docs = suite();
    let s = arguments_schema(&q("ns::clip"), &docs, false).unwrap();
    assert_eq!(s["title"], "ns::clip");
    assert_eq!(s["description"], "Clips values to a range.");
    assert_eq!(s["additionalProperties"], false);
    // Required: no default; `w`, of type option() without one, admits null.
    assert_eq!(s["required"], json!(["x", "hi", "w"]));
    let p = &s["properties"];
    assert_eq!(p["x"]["description"], "The values.");
    assert_eq!(p["lo"]["default"], 0.0);
    // A default that the function decides: no `default`, its rule in the
    // description, the annotation, and a type that admits no null.
    assert!(p["n"].get("default").is_none());
    assert_eq!(p["n"]["description"], "The length of `x`.");
    assert_eq!(p["n"]["x-r8"]["decided_default"], true);
    assert_eq!(p["n"]["type"], "integer");
    assert_eq!(
        p["w"],
        json!({"anyOf": [{"$ref": "#/$defs/ns::Range"}, {"type": "null"}]})
    );
    assert_eq!(p["z"]["default"], Value::Null);
    assert!(p["z"].as_object().unwrap().contains_key("default"));
    assert_eq!(s["x-r8"]["function"], "ns::clip");
    assert_eq!(s["x-r8"]["rules"].as_array().unwrap().len(), 2);
    assert!(s["$defs"].get("ns::Range").is_some());
}

/// The guarantees are annotations beside the rules, each with its ID, its
/// description, and its text; a function without one has no such member.
#[test]
fn the_schema_of_arguments_states_the_guarantees() {
    let (x, of) = (json!({"val": ["x"]}), json!({"val": [".result"]}));
    let numbers = json!({"kind": "vec", "element": {"kind": "double"}});
    let ir = json!({"$ir": 1, "namespace": "ns", "functions": [
        {"name": "sorted", "params": [{"name": "x", "type": numbers}], "return_type": numbers,
         "ensures": [
            {"id": "size", "invariant": {"===": [{"length": [of]}, {"length": [x]}]},
             "description": "each value is kept"},
            {"invariant": {"<=": [{"max": [of]}, {"max": [x]}]},
             "when": {">": [{"length": [x]}, {"$integer": 0}]}}]}]});
    let docs = DocumentSet::from(vec![
        IrDocument::from_json(&ir.to_string(), &rtemis_r8::rules::NoLookup).unwrap(),
    ]);
    let s = arguments_schema(&q("ns::sorted"), &docs, false).unwrap();
    let ensures = &s["x-r8"]["ensures"];
    assert_eq!(ensures[0]["id"], "size");
    assert_eq!(ensures[0]["description"], "each value is kept");
    assert_eq!(ensures[0]["text"], "length(.result) == length(x)");
    assert_eq!(ensures[1]["text"], "max(.result) <= max(x)");
    assert_eq!(ensures[1]["when_text"], "length(x) > 0");
    assert!(s["x-r8"].get("rules").is_none());
    let clip = arguments_schema(&q("ns::clip"), &suite(), false).unwrap();
    assert!(clip["x-r8"].get("ensures").is_none());
}

#[test]
fn a_function_without_a_document_form_has_no_schema() {
    let docs = suite();
    assert_eq!(
        arguments_schema(&q("ns::loose"), &docs, false).unwrap_err(),
        vec!["x".to_string()]
    );
    assert!(
        arguments_schema(&q("ns::none"), &docs, false)
            .unwrap_err()
            .is_empty()
    );
}

#[test]
fn null_at_a_parameter_of_no_option_suggests_omitting_it() {
    let docs = suite();
    let mut cache = rtemis_r8::validate::RuleCache::new();
    let text = json!({
        "$function": "ns::clip",
        "arguments": {"x": [1], "lo": null, "hi": null, "n": null, "w": null}
    })
    .to_string();
    let errors =
        rtemis_r8::call::read_call(&text, &[q("ns::clip")], &docs, &mut cache).unwrap_err();
    let suggestion = |path: &str| {
        errors
            .iter()
            .find(|e| e.path == path)
            .map(|e| {
                let words = e.suggestion.as_ref().map(|a| a.text(&Neutral));
                (e.code, words)
            })
            .unwrap()
    };
    assert_eq!(
        suggestion("/arguments/lo"),
        (
            "missing_value",
            Some("omit `lo` to take its default".to_string())
        )
    );
    assert_eq!(
        suggestion("/arguments/n"),
        (
            "missing_value",
            Some("omit `n`, whose value the function decides".to_string())
        )
    );
    // A required parameter keeps the suggestion of its type.
    assert_ne!(
        suggestion("/arguments/hi").1,
        Some("omit `hi` to take its default".to_string())
    );
    // The sentence states the omission as an action, not as a nearest value.
    let message = |path: &str| {
        errors
            .iter()
            .find(|e| e.path == path)
            .map(|e| e.message.as_str())
            .unwrap()
    };
    assert_eq!(
        message("/arguments/lo"),
        "`/lo` must be a number; omit `lo` to take its default."
    );
    assert_eq!(
        message("/arguments/n"),
        "`/n` must be an integer; omit `n`, whose value the function decides."
    );
}

#[test]
fn a_call_is_written_from_the_values_in_place() {
    let option = |ty: Value| json!({"kind": "option", "inner": ty});
    let doc = json!({"$ir": 1, "namespace": "ns",
        "types": [
          {"kind": "struct", "name": "Unit", "description": "", "version": 3, "fields": [
            {"name": "of", "type": {"kind": "character"}}]},
          {"kind": "struct", "name": "Limits", "description": "", "version": 2, "fields": [
            {"name": "lo", "type": {"kind": "double"}},
            {"name": "hi", "type": option(json!({"kind": "double"})), "default": 9},
            {"name": "unit", "type": option(json!({"kind": "named", "name": "ns::Unit"}))}]}],
        "functions": [{"name": "f", "description": "", "params": [
            {"name": "x", "type": {"kind": "vec", "element": option(json!({"kind": "double"}))}},
            {"name": "limits", "type": {"kind": "named", "name": "ns::Limits"}},
            {"name": "\u{ff5e}", "type": option(json!({"kind": "integer"}))}]}]});
    let docs = DocumentSet::from(vec![
        IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup).unwrap(),
    ]);
    let written = |limits: Value| {
        let (x, none) = (json!([1.0, null, -0.0]), Value::Null);
        let arguments = [
            ("x", Json::new(&x)),
            ("\u{ff5e}", Json::new(&none)),
            ("limits", Json::new(&limits)),
        ];
        write_call(&q("ns::f"), &arguments, &docs, false).unwrap()
    };
    let text = |types: &str, limits: &str| {
        format!(
            "{{\"$function\":\"ns::f\",\"$types\":{types},\
             \"arguments\":{{\"limits\":{limits},\"x\":[1,null,0],\"\u{ff5e}\":null}}}}"
        )
    };
    // A field that the value omits is left out, and its type is not among
    // `"$types"`; a member `null` is a value.
    assert_eq!(
        written(json!({"lo": 1})),
        text("{\"ns::Limits\":2}", "{\"lo\":1}")
    );
    assert_eq!(
        written(json!({"unit": {"of": "mg"}, "lo": 1, "hi": null})),
        text(
            "{\"ns::Limits\":2,\"ns::Unit\":3}",
            "{\"hi\":null,\"lo\":1,\"unit\":{\"of\":\"mg\"}}"
        )
    );
    // The reader gives the omitted field its default.
    let mut cache = rtemis_r8::validate::RuleCache::new();
    let text = written(json!({"lo": 1}));
    let call = rtemis_r8::call::read_call(&text, &[q("ns::f")], &docs, &mut cache).unwrap();
    let limits = call.arguments.iter().find(|(k, _)| k == "limits").unwrap();
    assert_eq!(json!(limits.1)["hi"], json!(9.0));
}

/// A document of a call withholds a sensitive field, unless the caller takes it, and the
/// cells of a sensitive column always; the refusal names the argument that holds them.
#[test]
fn a_document_of_a_call_withholds_sensitive_content() {
    let named = |name: &str| json!({"kind": "named", "name": name});
    let doc = json!({"$ir": 1, "namespace": "ns", "types": [
          {"kind": "struct", "name": "Login", "description": "", "version": 1, "fields": [
            {"name": "token", "type": {"kind": "character"}, "sensitive": true}]},
          {"kind": "struct", "name": "Visit", "description": "", "version": 1, "fields": [
            {"name": "login", "type": named("ns::Login")}]},
          {"kind": "table", "name": "Labs", "description": "", "version": 1, "columns": [
            {"name": "mrn", "type": {"kind": "integer"}, "sensitive": true}]}],
        "functions": [{"name": "f", "description": "", "params": [
            {"name": "n", "type": {"kind": "double"}},
            {"name": "visit", "type": named("ns::Visit")}]},
          {"name": "g", "description": "", "params": [
            {"name": "labs", "type": named("ns::Labs")}]}]});
    let docs = DocumentSet::from(vec![
        IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup).unwrap(),
    ]);
    let (n, visit) = (json!(1.0), json!({"login": {"token": "abc"}}));
    let arguments = [("n", Json::new(&n)), ("visit", Json::new(&visit))];
    let written = |sensitive| write_call(&q("ns::f"), &arguments, &docs, sensitive);
    let (parameter, found) = written(false).unwrap_err();
    assert_eq!(parameter, "visit");
    assert_eq!(found.field, Some(("ns::Login".into(), "token".into())));
    assert!(written(true).unwrap().contains("\"token\":\"abc\""));
    let labs = json!({"$length": 1, "mrn": [1]});
    let labs = [("labs", Json::new(&labs))];
    for sensitive in [false, true] {
        let (parameter, found) = write_call(&q("ns::g"), &labs, &docs, sensitive).unwrap_err();
        assert_eq!(
            (parameter.as_str(), found.columns),
            ("labs", vec!["mrn".to_string()])
        );
    }
}

/// Problems as `(path, message)`.
type Problems = Vec<(String, String)>;

/// The problems of the declarations of `doc` from the check of the document
/// and, declaration by declaration, from a registry.
fn defaults_problems(doc: Value) -> (Problems, Problems) {
    let doc = IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup).unwrap();
    let whole = rtemis_r8::ir::check_document(&doc)
        .into_iter()
        .map(|e| (e.path.clone(), e.message_in(&rtemis_r8::problem::Neutral)))
        .collect();
    let r = rtemis_r8::registry::Registry::new();
    let ns = &doc.namespace;
    let mut one = Vec::new();
    for t in &doc.types {
        let o = r.declare_type_for(ns, "", t.clone()).unwrap();
        one.extend(
            o.problems
                .into_iter()
                .map(|e| (e.path.clone(), e.message_in(&rtemis_r8::problem::Neutral))),
        );
    }
    for t in &doc.traits {
        let o = r.declare_trait(ns, t.clone()).unwrap();
        one.extend(
            o.problems
                .into_iter()
                .map(|e| (e.path.clone(), e.message_in(&rtemis_r8::problem::Neutral))),
        );
    }
    for f in &doc.functions {
        let o = r.declare_function(ns, f.clone()).unwrap();
        one.extend(
            o.problems
                .into_iter()
                .map(|e| (e.path.clone(), e.message_in(&rtemis_r8::problem::Neutral))),
        );
    }
    (whole, one)
}

#[test]
fn defaults_that_violate_a_rule_are_refused_at_the_declaration() {
    let (whole, one) = defaults_problems(json!({"$ir": 1, "namespace": "ns",
        "functions": [{"name": "f", "description": "", "params": [
            {"name": "x", "type": {"kind": "vec", "element": {"kind": "double"}}},
            {"name": "n", "type": {"kind": "integer"}, "default": 0}],
          "rules": [{"invariant": {">": [{"val": ["n"]}, 0]}}]}]}));
    let message = "the defaults violate rule 0 at n = 0, so a call that omits `n` fails; give `n` a default that satisfies the rule";
    assert_eq!(
        whole,
        [("/functions/0/rules/0".to_string(), message.to_string())]
    );
    assert_eq!(one, [("/rules/0".to_string(), message.to_string())]);
}

#[test]
fn a_method_rule_over_defaults_names_its_id_and_message() {
    let (whole, one) = defaults_problems(json!({"$ir": 1, "namespace": "ns",
        "traits": [{"name": "Fit", "description": "", "methods": [{"name": "fit", "description": "",
          "params": ["x",
            {"name": "lo", "type": {"kind": "double"}, "default": 1},
            {"name": "hi", "type": {"kind": "double"}, "default": 0}],
          "rules": [{"id": "ORDERED", "invariant": {"<=": [{"val": ["lo"]}, {"val": ["hi"]}]},
            "description": "lo is at most hi"}]}]}]}));
    let message = "the defaults violate rule `ORDERED` (lo is at most hi) at lo = 1, hi = 0, so a call that omits `lo` and `hi` fails; give `lo` and `hi` defaults that satisfy the rule";
    assert_eq!(
        whole,
        [(
            "/traits/0/methods/0/rules/0".to_string(),
            message.to_string()
        )]
    );
    assert_eq!(
        one,
        [("/methods/0/rules/0".to_string(), message.to_string())]
    );
}

#[test]
fn a_struct_with_a_required_field_checks_its_other_rules_over_the_defaults() {
    let (whole, one) = defaults_problems(json!({"$ir": 1, "namespace": "ns",
        "types": [{"kind": "struct", "name": "Range", "description": "", "version": 1, "fields": [
            {"name": "x", "type": {"kind": "double"}},
            {"name": "lo", "type": {"kind": "double"}, "default": 1},
            {"name": "hi", "type": {"kind": "double"}, "default": 0}],
          "rules": [{"invariant": {">=": [{"val": ["x"]}, {"val": ["lo"]}]}},
            {"invariant": {"<=": [{"val": ["lo"]}, {"val": ["hi"]}]}}]}]}));
    let message = "the defaults violate rule 1 at lo = 1, hi = 0, so a value that leaves `lo` and `hi` to the defaults fails; give `lo` and `hi` defaults that satisfy the rule";
    assert_eq!(
        whole,
        [("/types/0/rules/1".to_string(), message.to_string())]
    );
    assert_eq!(one, [("/rules/1".to_string(), message.to_string())]);
}

#[test]
fn rules_over_parameters_without_a_constant_default_are_left_to_each_call() {
    let (whole, one) = defaults_problems(json!({"$ir": 1, "namespace": "ns",
        "functions": [{"name": "f", "description": "", "params": [
            {"name": "x", "type": {"kind": "integer"}},
            {"name": "n", "type": {"kind": "integer"}, "default": 0},
            {"name": "mtry", "type": {"kind": "integer"}, "decided_default": true,
             "description": "The rule."}],
          "rules": [{"invariant": {">": [{"val": ["x"]}, {"val": ["n"]}]}},
            {"invariant": {">": [{"val": ["mtry"]}, 0]}}]}]}));
    assert!(whole.is_empty(), "{whole:?}");
    assert!(one.is_empty(), "{one:?}");
}
