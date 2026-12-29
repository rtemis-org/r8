//! Evaluation of compiled rules over JSON values.

mod common;

use rtemis_r8::ir::{FieldType, IrDocument, RuleDef, TypeDef};
use rtemis_r8::rules::{CompiledRule, Condition, EvalError, Outcome, RowRule, Shown, Undefined};
use serde_json::{Value, json};

const SVM: &str = include_str!("fixtures/svm.ir.json");
const BIOC: &str = include_str!("../../../../conformance/declare/exercise/bioconductor.json");

fn svm_doc() -> IrDocument {
    IrDocument::from_json(SVM, &rtemis_r8::rules::NoLookup).unwrap()
}

/// Compiles a rule given as JSON against struct `index` of `doc`.
fn compile(doc: &IrDocument, index: usize, rule: Value) -> CompiledRule {
    let TypeDef::Struct(s) = &doc.types[index] else {
        panic!("not a struct")
    };
    let rule: RuleDef = serde_json::from_value(rule).unwrap();
    CompiledRule::compile(&rule, &s.fields, doc).expect("rule compiles")
}

fn fixture_rule(doc: &IrDocument, id: &str) -> CompiledRule {
    let TypeDef::Struct(s) = &doc.types[1] else {
        panic!()
    };
    let r = s
        .rules
        .iter()
        .find(|r| r.id.as_ref().is_some_and(|i| i.as_str() == id))
        .unwrap();
    CompiledRule::compile(r, &s.fields, doc).unwrap()
}

/// The rule's outcome over a JSON document without declared types, in which
/// every member reads as a semi-structured value.
fn check(rule: &CompiledRule, value: &Value) -> Result<Outcome, Box<EvalError>> {
    rule.check_access(
        rtemis_r8::access::Json::new(value),
        &[],
        &rtemis_r8::rules::NoLookup,
    )
}

/// A violation at JSON Pointers whose parts are fields and positions.
fn violated(paths: &[&str]) -> Outcome {
    use rtemis_r8::problem::Segment;
    Outcome::Violated {
        total: paths.len() as u64,
        paths: paths
            .iter()
            .map(|p| {
                p.split('/')
                    .skip(1)
                    .map(|k| match k.parse::<u64>() {
                        Ok(i) => Segment::Element(i, rtemis_r8::problem::Held::Unboxed),
                        Err(_) => Segment::Field(k.to_string()),
                    })
                    .collect()
            })
            .collect(),
    }
}

#[test]
fn a_variant_field_is_absent_for_other_variants() {
    let doc = svm_doc();
    let gamma = fixture_rule(&doc, "RBF_GAMMA");
    let linear = json!({"cost": 1, "kernel": "Linear"});
    assert_eq!(check(&gamma, &linear).unwrap(), Outcome::Holds);
    let small = json!({"cost": 1, "kernel": {"type": "Rbf", "gamma": 0.5}});
    assert_eq!(check(&gamma, &small).unwrap(), Outcome::Holds);
    let large = json!({"cost": 1, "kernel": {"type": "Rbf", "gamma": 20}});
    assert_eq!(check(&gamma, &large).unwrap(), violated(&[""]));
}

#[test]
fn when_selects_the_values_a_rule_applies_to() {
    let doc = svm_doc();
    let cost = fixture_rule(&doc, "RBF_COST");
    let rbf = json!({"cost": 500, "kernel": {"type": "Rbf", "gamma": 0.5}});
    assert_eq!(check(&cost, &rbf).unwrap(), violated(&[""]));
    // Kernel has a struct variant, so a Linear value is an object too.
    let linear = json!({"cost": 500, "kernel": {"type": "Linear"}});
    assert_eq!(check(&cost, &linear).unwrap(), Outcome::Holds);
}

#[test]
fn an_absent_operand_makes_the_rule_hold() {
    let doc = svm_doc();
    let r = compile(
        &doc,
        1,
        json!({"id": "MTRY_MAX", "invariant": {"<=": [{"val": ["mtry"]}, 10]}, "description": "m"}),
    );
    assert_eq!(
        check(&r, &json!({"cost": 1, "mtry": null})).unwrap(),
        Outcome::Holds
    );
    assert_eq!(check(&r, &json!({"cost": 1})).unwrap(), Outcome::Holds);
    assert_eq!(
        check(&r, &json!({"cost": 1, "mtry": 50})).unwrap(),
        violated(&[""])
    );
}

#[test]
fn is_null_is_a_presence_test() {
    let doc = svm_doc();
    // b is required when a is set: here, weights requires mtry.
    let r = compile(
        &doc,
        1,
        json!({"id": "W", "invariant": {"or": [{"is_null": [{"val": ["weights"]}]}, {"!": [{"is_na": [{"val": ["mtry"]}]}]}]}, "description": "m"}),
    );
    assert_eq!(
        check(&r, &json!({"weights": null, "mtry": null})).unwrap(),
        Outcome::Holds
    );
    assert_eq!(
        check(&r, &json!({"weights": [1, 2], "mtry": 3})).unwrap(),
        Outcome::Holds
    );
    assert_eq!(
        check(&r, &json!({"weights": [1, 2], "mtry": null})).unwrap(),
        violated(&[""])
    );
}

#[test]
fn conditions_take_logicals_only() {
    // A `type_semi_structured()` field compiles as any value; the evaluator still
    // refuses a number where a logical belongs.
    let doc = IrDocument::from_json(&json!({"$ir": 1, "namespace": "ns", "types": [
        {"kind": "struct", "name": "T", "version": 1, "fields": [{"name": "meta", "type": {"kind": "semi_structured"}}]}
    ]}).to_string(), &rtemis_r8::rules::NoLookup).unwrap();
    let r = compile(
        &doc,
        0,
        json!({"id": "T", "invariant": {"and": [{"val": ["meta"]}, true]}, "description": "m"}),
    );
    assert_eq!(check(&r, &json!({"meta": true})).unwrap(), Outcome::Holds);
    let err = check(&r, &json!({"meta": 1})).unwrap_err();
    assert_eq!(
        *err,
        EvalError::NotLogical {
            at: Condition::And,
            found: Shown::Number("1".to_string()),
        }
    );
    assert_eq!(
        err.sentence(&rtemis_r8::problem::Neutral),
        "an operand of `&&` must be a logical, not 1"
    );
}

fn bioc_doc(case: &str) -> IrDocument {
    let suite: Value = serde_json::from_str(BIOC).unwrap();
    let input = suite["cases"]
        .as_array()
        .unwrap()
        .iter()
        .find(|c| c["id"] == case)
        .unwrap()["input"]
        .clone();
    common::from_value(input, &rtemis_r8::rules::NoLookup).unwrap()
}

fn struct_of<'d>(doc: &'d IrDocument, ty: &str) -> &'d rtemis_r8::ir::StructDef {
    doc.types
        .iter()
        .find_map(|t| match t {
            TypeDef::Struct(s) if s.name.as_str() == ty => Some(s),
            _ => None,
        })
        .unwrap()
}

/// Checks `rule` against `value`, a value of the struct `ty` of `doc` in its
/// JSON form, read by its fields' types.
fn check_typed(doc: &IrDocument, ty: &str, rule: &CompiledRule, value: &Value) -> Outcome {
    let fields = &struct_of(doc, ty).fields;
    rule.check_access(rtemis_r8::access::Json::new(value), fields, doc)
        .unwrap()
}

fn rule_of(doc: &IrDocument, ty: &str, id: &str) -> CompiledRule {
    let s = struct_of(doc, ty);
    let r = s
        .rules
        .iter()
        .find(|r| r.id.as_ref().is_some_and(|i| i.as_str() == id))
        .unwrap();
    CompiledRule::compile(r, &s.fields, doc).unwrap()
}

#[test]
fn all_reports_each_failing_element_of_an_index_map() {
    let doc = bioc_doc("summarized-experiment");
    let rows = rule_of(&doc, "SummarizedExperiment", "ASSAY_ROWS");
    let matrix = |r: u64| json!({"type": "Double", "values": {"shape": [r, 2], "data": vec![0.0; (r * 2) as usize]}});
    let se = json!({
        "assays": [{"name": "counts", "value": matrix(3)}, {"name": "logcounts", "value": matrix(4)}, {"name": "tpm", "value": matrix(5)}],
        "row_data": {"$length": 3},
        "col_data": {"$length": 2},
        "metadata": {}
    });
    // An ordered map's item: its position, then the value's part of the
    // item's JSON form.
    use rtemis_r8::problem::Segment;
    let item = |i| {
        vec![
            Segment::Field("assays".into()),
            Segment::Element(i, rtemis_r8::problem::Held::Boxed),
            Segment::Form("/value".into()),
        ]
    };
    let checked = check_typed(&doc, "SummarizedExperiment", &rows, &se);
    assert_eq!(
        checked,
        Outcome::Violated {
            paths: vec![item(1), item(2)],
            total: 2
        }
    );
    if let Outcome::Violated { paths: p, .. } = checked {
        assert_eq!(rtemis_r8::problem::pointer(&p[0]), "/assays/1/value");
    }
}

#[test]
fn row_rules_report_the_cell_and_decode_factors() {
    let doc = bioc_doc("granges");
    let TypeDef::Struct(gr) = &doc.types[0] else {
        panic!()
    };
    let FieldType::Table { columns, rules, .. } = &gr.fields[0].ty else {
        panic!()
    };
    let fields: Vec<_> = columns.iter().map(|c| c.field.clone()).collect();
    let end_fits = RowRule::compile(&rules[0], &fields.as_slice(), &doc).unwrap();
    let ranges = json!({
        "$length": 3,
        "seqnames": {"levels": ["chr1", "chr2"], "codes": [1, 1, 2]},
        "start": [1, 2147483640, 5],
        "width": [10, 100, 0],
        "strand": ["+", "-", "*"]
    });
    let failing = end_fits
        .failing(rtemis_r8::access::Json::new(&ranges), 3)
        .unwrap();
    let paths: Vec<String> = failing
        .rows
        .iter()
        .map(|&(row, error)| {
            assert_eq!(error, None);
            rtemis_r8::problem::pointer(&end_fits.path(row))
        })
        .collect();
    assert_eq!(paths, vec!["/start/1".to_string()]);
}

#[test]
fn levels_reads_data_levels_and_compares_arrays_in_order() {
    let doc = bioc_doc("granges");
    let r = rule_of(&doc, "GRanges", "SEQNAMES_LEVELS");
    let gr = |seqnames: Value| {
        json!({
            "ranges": {"$length": 1, "seqnames": {"levels": ["chr1", "chr2"], "codes": [1]}, "start": [1], "width": [1], "strand": ["*"]},
            "mcols": {"$length": 1},
            "seqinfo": {"seqnames": seqnames, "seqlengths": [null, null], "is_circular": [null, null], "genome": [null, null]},
            "metadata": {}
        })
    };
    assert_eq!(
        check_typed(&doc, "GRanges", &r, &gr(json!(["chr1", "chr2"]))),
        Outcome::Holds
    );
    assert_eq!(
        check_typed(&doc, "GRanges", &r, &gr(json!(["chr2", "chr1"]))),
        violated(&[""])
    );
}

/// A factor whose host form does not read as a factor is an error of the
/// rule, worded by the form's problem: the rule neither holds nor fails.
#[test]
fn a_factor_that_does_not_read_is_an_error_of_the_rule() {
    let doc = bioc_doc("granges");
    let rule: RuleDef = serde_json::from_value(json!({
        "id": "FIRST",
        "invariant": {"===": [{"val": ["ranges", "seqnames"]}, ["chr1"]]},
        "description": "m"
    }))
    .unwrap();
    let r = CompiledRule::compile(&rule, &struct_of(&doc, "GRanges").fields, &doc).unwrap();
    let gr = |seqnames: Value| {
        json!({
            "ranges": {"$length": 1, "seqnames": seqnames, "start": [1], "width": [1], "strand": ["*"]},
            "mcols": {"$length": 1},
            "seqinfo": {"seqnames": ["chr1"], "seqlengths": [null], "is_circular": [null], "genome": [null]},
            "metadata": {}
        })
    };
    assert_eq!(
        check_typed(
            &doc,
            "GRanges",
            &r,
            &gr(json!({"levels": ["chr1"], "codes": [1]}))
        ),
        Outcome::Holds
    );
    let fields = &struct_of(&doc, "GRanges").fields;
    let bad = gr(json!({"levels": "chr1", "codes": [1]}));
    let err = r
        .check_access(rtemis_r8::access::Json::new(&bad), fields, &doc)
        .unwrap_err();
    let EvalError::Read(form) = *err else {
        panic!("{err:?}");
    };
    assert!(form.message().contains("factor"), "{}", form.message());
}

#[test]
fn a_calculation_without_a_value_is_an_error_not_a_pass() {
    let doc = svm_doc();
    let r = compile(
        &doc,
        1,
        json!({"id": "D", "invariant": {"<": [{"/": [{"val": ["cost"]}, 0]}, 1]}, "description": "m"}),
    );
    // 1 / 0 is infinite, which the rule compares.
    assert_eq!(check(&r, &json!({"cost": 1})).unwrap(), violated(&[""]));
    assert_eq!(
        *check(&r, &json!({"cost": 0})).unwrap_err(),
        EvalError::Undefined(Undefined::DivisionByZero)
    );
}

#[test]
fn round_halves_to_even_as_r_does() {
    let doc = svm_doc();
    for (x, want) in [(0.5, 0), (1.5, 2), (2.5, 2), (-0.5, 0)] {
        let r = compile(
            &doc,
            1,
            json!({"id": "R", "invariant": {"===": [{"round": [{"val": ["cost"]}]}, want]}, "description": "m"}),
        );
        assert_eq!(
            check(&r, &json!({"cost": x})).unwrap(),
            Outcome::Holds,
            "round({x})"
        );
    }
}

#[test]
fn the_order_of_the_operands_does_not_decide_a_rule() {
    let doc = svm_doc();
    let of =
        |invariant: Value, v: Value| check(&compile(&doc, 1, json!({"invariant": invariant})), &v);
    let (a, b) = (
        json!({">": [{"val": ["kernel", "gamma"]}, 0]}),
        json!({">": [{"val": ["cost"]}, 10]}),
    );
    // `kernel.gamma` is absent and `cost` fails.
    let v = json!({"cost": 1.0, "kernel": {"type": "Linear"}});
    for both in [json!({"and": [a, b]}), json!({"and": [b, a]})] {
        assert_eq!(of(both, v.clone()).unwrap(), violated(&[""]));
    }
    for either in [json!({"or": [a, b]}), json!({"or": [b, a]})] {
        assert_eq!(of(either, v.clone()).unwrap(), Outcome::Holds);
    }
    // An operand that decides absorbs an error.
    let error = json!({">": [{"sqrt": [{"-": [{"val": ["cost"]}, 2]}]}, 0]});
    for both in [json!({"and": [error, b]}), json!({"and": [b, error]})] {
        assert_eq!(of(both, v.clone()).unwrap(), violated(&[""]));
    }
    assert!(of(json!({"or": [b, error]}), v).is_err());
}

/// The errors of a rule given as JSON against struct `index` of `doc`: the
/// reader's refusals of its invariant, at their paths under `/invariant`, or
/// the compiler's.
fn refused(doc: &IrDocument, index: usize, rule: Value) -> Vec<rtemis_r8::rules::RuleError> {
    let TypeDef::Struct(s) = &doc.types[index] else {
        panic!("not a struct")
    };
    let tree: rtemis_r8::tree::Exact = serde_json::from_value(rule["invariant"].clone()).unwrap();
    if let Err(errors) = rtemis_r8::rules::read(&tree.0, "/invariant") {
        return errors;
    }
    let rule: RuleDef = serde_json::from_value(rule).unwrap();
    CompiledRule::compile(&rule, &s.fields, doc).unwrap_err()
}

/// `is.null()` must take a field, and the names of a matrix, which it may leave out;
/// `is_subsequence()` takes two vectors of one element type.
#[test]
fn the_operands_of_is_null_and_is_subsequence_are_checked() {
    let doc = svm_doc();
    let r = rtemis_r8::problem::r::RSyntax;
    for (invariant, text) in [
        (
            json!({"is_null": [{"length": [{"val": ["weights"]}]}]}),
            "`is.null()` must take a field, `colnames()`, or `rownames()`",
        ),
        (
            json!({"===": [{"column_types": [{"val": ["cost"]}]}, {"val": ["cost"]}]}),
            "`column_types()` must take a table, not a number",
        ),
        (
            json!({"is_subsequence": [{"val": ["cost"]}, {"val": ["weights"]}]}),
            "`is_subsequence()` must take two vectors, not a number",
        ),
    ] {
        let e = refused(&doc, 1, json!({"invariant": invariant}));
        assert_eq!(
            (e[0].code, e[0].fault.sentence(&r).as_str()),
            ("rule_type", text)
        );
    }
    let e = refused(
        &doc,
        1,
        json!({"invariant": {"is_subsequence": [{"val": ["weights"]}, ["a"]]}}),
    );
    assert_eq!(e.len(), 1, "{e:?}");
}

/// A rule of a type tests a value as it is: a function that replaces or
/// extracts is refused there, with the function that tests a string.
#[test]
fn a_rule_of_a_type_refuses_a_function_that_changes_a_string() {
    let doc = svm_doc();
    let r = rtemis_r8::problem::r::RSyntax;
    let e = refused(
        &doc,
        1,
        json!({"invariant": {"===": [{"replace": ["a-b", "-", ""]}, "ab"]}}),
    );
    assert_eq!(e[0].code, "rule_operator");
    assert_eq!(
        e[0].fault.sentence(&r),
        "`replace()` must stand in a filter or in a calculation, not in the rule of a type; \
         `matches()` tests what a string holds"
    );
}

/// A path is `val` of an array of names: JSONLogic's `var` is refused with
/// `val`'s form of its operand, both readings of a string with a period
/// among them, and an operator that R8 lacks names the nearest one.
#[test]
fn var_is_refused_with_both_readings_of_its_path() {
    let doc = svm_doc();
    let e = refused(
        &doc,
        1,
        json!({"invariant": {">": [{"var": "kernel.gamma"}, 0]}}), // rewrite-val: keep
    );
    assert_eq!(
        (e[0].code, e[0].path.as_str()),
        ("rule_operator", "/invariant/>/0/var")
    );
    assert_eq!(
        e[0].fault
            .hint_text(&rtemis_r8::problem::Neutral)
            .as_deref(),
        Some(
            "write `{\"val\": [\"kernel\", \"gamma\"]}` for the field `gamma` of `kernel`, \
             or `{\"val\": [\"kernel.gamma\"]}` for the name `kernel.gamma`"
        )
    );
    let e = refused(&doc, 1, json!({"invariant": {">": [{"var": "cost"}, 0]}})); // rewrite-val: keep
    assert_eq!(
        e[0].fault
            .hint_text(&rtemis_r8::problem::Neutral)
            .as_deref(),
        Some("write `{\"val\": [\"cost\"]}`")
    );
    let e = refused(
        &doc,
        1,
        json!({"invariant": {">": [{"path": ["cost"]}, 0]}}), // rewrite-val: keep
    );
    assert_eq!(
        (e[0].code, e[0].path.as_str()),
        ("rule_operator", "/invariant/>/0/path")
    );
    assert_eq!(e[0].fault.nearest(), None);
    let e = refused(
        &doc,
        1,
        json!({"invariant": {"lenght": [{"val": ["weights"]}]}}),
    );
    assert_eq!(e[0].code, "rule_operator");
    assert_eq!(e[0].fault.nearest(), Some(("lenght", "length")));
    assert_eq!(
        e[0].message(&rtemis_r8::problem::Neutral),
        "`lenght` is not a function of r8; the nearest function is `length`"
    );
}

/// `val` takes an array of one or more names, each a column name; another
/// array is `rule_path`, a string `rule_operands_form`, `.x` outside
/// `all()` and `any()` is `rule_element`, and `.result` outside `ensures` is
/// `rule_result`.
#[test]
fn val_takes_an_array_of_names() {
    let doc = svm_doc();
    for (operand, found) in [
        (json!([]), "no name"),
        (json!(["kernel", 1]), "a number at position 1"),
        (json!(["kernel", ""]), "an empty name"),
    ] {
        let e = refused(&doc, 1, json!({"invariant": {">": [{"val": operand}, 0]}}));
        assert_eq!(
            (e[0].code, e[0].path.as_str()),
            ("rule_path", "/invariant/>/0/val")
        );
        assert_eq!(e[0].fault.received(&rtemis_r8::problem::Neutral), found);
    }
    let e = refused(&doc, 1, json!({"invariant": {">": [{"val": "cost"}, 0]}}));
    assert_eq!(
        (e[0].code, e[0].path.as_str()),
        ("rule_operands_form", "/invariant/>/0/val")
    );
    assert_eq!(
        e[0].fault.received(&rtemis_r8::problem::Neutral),
        "a string"
    );
    let e = refused(&doc, 1, json!({"invariant": {">": [{"val": [".x"]}, 0]}}));
    assert_eq!(
        (e[0].code, e[0].path.as_str()),
        ("rule_element", "/invariant/>/0/val")
    );
    let e = refused(
        &doc,
        1,
        json!({"invariant": {">": [{"val": [".result", "cost"]}, 0]}}),
    );
    assert_eq!(
        (e[0].code, e[0].path.as_str()),
        ("rule_result", "/invariant/>/0/val")
    );
    assert_eq!(
        e[0].message(&rtemis_r8::problem::Neutral),
        "`.result` must be the function's value, which `ensures` reads and `rules` does not"
    );
    // A name with a period is one name.
    let e = refused(
        &doc,
        1,
        json!({"invariant": {">": [{"val": ["kernel.gamma"]}, 0]}}),
    );
    assert_eq!(e[0].code, "rule_field");
}

/// A computed field whose expression does not compile has one problem for
/// each fault, each holding its fault.
#[test]
fn a_computed_field_has_one_problem_for_each_fault() {
    use rtemis_r8::validate::ValueError;
    let doc = IrDocument::from_json(
        &json!({"$ir": 1, "namespace": "ns", "types": [
            {"kind": "struct", "name": "T", "version": 1, "fields": [{"name": "z", "type": {"kind": "double"}}]}
        ]})
        .to_string(),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    let target = &struct_of(&doc, "T").fields[0];
    let rule: RuleDef =
        serde_json::from_value(json!({"invariant": {"+": [{"val": ["a"]}, {"val": ["b"]}]}}))
            .unwrap();
    let logic = &rule.invariant;
    let value = json!({});
    let Err(e) = rtemis_r8::rules::evaluate_computed_access(
        logic,
        &[],
        &rtemis_r8::rules::NoLookup,
        target,
        rtemis_r8::access::Json::new(&value),
    ) else {
        panic!("the expression compiles");
    };
    let errors = ValueError::computed_error("/z", e);
    assert_eq!(errors.len(), 2, "{errors:?}");
    for e in &errors {
        assert_eq!(e.code, "computed_error");
        assert_eq!(e.path, "/z");
        assert!(matches!(
            e.problem,
            Some(rtemis_r8::problem::Problem::Rule(_))
        ));
    }
}

/// The absent computed fields of a value are filled each after those that it
/// reads, whatever the order of the declaration, and a field given stays. A
/// field that reads an absent one is `computed_absent`, and an object without
/// the member `computed_error`, each at the field's path; an error of the
/// host's store ends the call.
#[test]
fn computed_fields_are_filled_after_those_they_read() {
    use rtemis_r8::access::Json;
    use rtemis_r8::rules::{Computed, NoLookup, Scalar, resolve_computed};
    let computed = |name: &str, expr: serde_json::Value| {
        json!({"name": name, "type": {"kind": "double", "allow_missing": true},
               "resolve": {"policy": "computed", "expr": expr}})
    };
    let doc = IrDocument::from_json(
        &json!({"$ir": 1, "namespace": "ns", "types": [
            {"kind": "struct", "name": "Dose", "version": 1, "fields": [
                computed("kg", json!({"/": [{"val": ["g"]}, 1000]})),
                computed("g", json!({"/": [{"val": ["mg"]}, 1000]})),
                {"name": "mg", "type": {"kind": "double", "allow_missing": true}}
            ]}
        ]})
        .to_string(),
        &NoLookup,
    )
    .unwrap();
    let def = struct_of(&doc, "Dose");
    // Each write gives a new object, which lives as long as the process.
    let resolve = |given: serde_json::Value, held: bool| {
        let mut object = given;
        let view = |x: &serde_json::Value| Json::new(Box::leak(Box::new(x.clone())));
        let mut order = Vec::new();
        let errors = resolve_computed(def, &NoLookup, view(&object), |f, x| {
            let Computed::Scalar(Scalar::Num(x)) = x else {
                return Err("a computed value of another kind");
            };
            order.push(f.name.to_string());
            object[f.name.as_str()] = json!(x);
            Ok(held.then(|| view(&object)))
        })
        .unwrap();
        let errors: Vec<_> = (errors.into_iter()).map(|e| (e.code, e.path)).collect();
        (object, order.join(" "), errors)
    };
    let (x, order, errors) = resolve(json!({"mg": 2000.0}), true);
    assert_eq!((order.as_str(), errors), ("g kg", vec![]));
    assert_eq!(x, json!({"mg": 2000.0, "g": 2.0, "kg": 0.002}));
    let (x, order, errors) = resolve(json!({"mg": 2000.0, "g": 5.0}), true);
    assert_eq!((order.as_str(), errors), ("kg", vec![]));
    assert_eq!(x["kg"], json!(0.005));
    let at = |code: &'static str| vec![(code, "/g".to_string()), ("computed_absent", "/kg".into())];
    let (_, order, errors) = resolve(json!({}), true);
    assert_eq!((order.as_str(), errors), ("", at("computed_absent")));
    let (_, order, errors) = resolve(json!({"mg": 2000.0}), false);
    assert_eq!((order.as_str(), errors), ("g", at("computed_error")));
    let failed = resolve_computed(def, &NoLookup, Json::new(&json!({"mg": 1.0})), |_, _| {
        Err::<Option<Json>, _>("the host's error")
    });
    assert_eq!(failed.err(), Some("the host's error"));
}

/// An `if` of an even count of operands has no final value and raises one
/// condition, `rule_if_without_else`, whose hint gives a rule's forms; an `if`
/// of one operand raises one `rule_arity`.
#[test]
fn an_if_without_else_raises_one_condition_with_its_forms() {
    let doc = svm_doc();
    let condition = json!({">": [{"val": ["cost"]}, 0]});
    let value = json!({"<": [{"val": ["cost"]}, 10]});
    let e = refused(&doc, 1, json!({"invariant": {"if": [condition, value]}}));
    assert_eq!(e.len(), 1, "{e:?}");
    assert_eq!(
        (e[0].code, e[0].path.as_str()),
        ("rule_if_without_else", "/invariant/if")
    );
    let r = rtemis_r8::problem::r::RSyntax;
    assert_eq!(
        e[0].fault.sentence(&r),
        "`if` must take a final value after its conditions and values, not 2 operands; \
         write `rule(cost < 10, when = cost > 0)` or `if (cost > 0) cost < 10 else TRUE`"
    );
    let e = refused(
        &doc,
        1,
        json!({"invariant": {"if": [condition, value, condition, value]}}),
    );
    assert_eq!(e.len(), 1, "{e:?}");
    assert_eq!(e[0].code, "rule_if_without_else");
    assert_eq!(
        e[0].fault.hint_text(&r).as_deref(),
        Some("write `if (cost > 0) cost < 10 else if (cost > 0) cost < 10 else TRUE`")
    );
    let e = refused(&doc, 1, json!({"invariant": {"if": [condition]}}));
    assert_eq!(e.len(), 1, "{e:?}");
    assert_eq!(e[0].code, "rule_arity");
}

/// An `if` of an even count of operands in a filter suggests `&&` for one
/// condition and the `if` with `FALSE`, and in a computed field, a
/// calculation, the `if` with `NA`.
#[test]
fn an_if_without_else_suggests_the_forms_of_its_place() {
    use rtemis_r8::ir::build::{call, path};
    use rtemis_r8::ir::{Double, Logic, Operator};
    let doc = svm_doc();
    let TypeDef::Struct(s) = &doc.types[1] else {
        panic!("not a struct")
    };
    let cost = || path(&["cost"]).unwrap();
    let number = |x: f64| Logic::Double(Double::constant(x).unwrap());
    let condition = call(Operator::Gt, vec![cost(), number(0.0)]);
    let value = call(Operator::Lt, vec![cost(), number(10.0)]);
    let one = call(Operator::If, vec![condition.clone(), value.clone()]);
    let two = call(
        Operator::If,
        vec![condition.clone(), value.clone(), condition, value],
    );
    let r = rtemis_r8::problem::r::RSyntax;
    let hint = |e: Vec<rtemis_r8::rules::RuleError>| {
        assert_eq!(e.len(), 1, "{e:?}");
        assert_eq!(e[0].code, "rule_if_without_else");
        e[0].fault.hint_text(&r).expect("a hint")
    };
    let columns = s.fields.as_slice();
    let filter = |l: &Logic| RowRule::filter(l, &columns, &doc).expect_err("refused");
    assert_eq!(
        hint(filter(&one)),
        "write `cost > 0 && cost < 10` or `if (cost > 0) cost < 10 else FALSE`"
    );
    assert_eq!(
        hint(filter(&two)),
        "write `if (cost > 0) cost < 10 else if (cost > 0) cost < 10 else FALSE`"
    );
    let target = (s.fields.iter())
        .find(|f| f.name.as_str() == "cost")
        .expect("the field cost");
    let computed = |l: &Logic| {
        rtemis_r8::rules::check_computed(l, &s.fields, &doc, target).expect_err("refused")
    };
    assert_eq!(
        hint(computed(&one)),
        "write `if (cost > 0) cost < 10 else NA`"
    );
    assert_eq!(
        hint(computed(&two)),
        "write `if (cost > 0) cost < 10 else if (cost > 0) cost < 10 else NA`"
    );
}

/// An `in` over an array of numbers, strings, or dates with a null item
/// gives each row of a table the outcome that the rule gives the row's
/// values one at a time: the compiled path over the table's columns agrees
/// with the eager path over a struct, row by row, for the rule and for its
/// negation, so that a true, a false, and a missing result each agree.
#[test]
fn an_in_with_a_null_item_agrees_between_the_compiled_and_eager_paths() {
    let option = |kind: &str| json!({"kind": "option", "inner": {"kind": kind}});
    let doc = IrDocument::from_json(
        &json!({"$ir": 1, "namespace": "ns", "types": [
            {"kind": "struct", "name": "R", "version": 1, "fields": [
                {"name": "x", "type": option("double")},
                {"name": "s", "type": option("character")},
                {"name": "d", "type": option("date")}
            ]}
        ]})
        .to_string(),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    let fields = &struct_of(&doc, "R").fields;
    let (x, s, d) = (
        json!([1.0, 2.0, null]),
        json!(["a", "2020-01-01", null]),
        json!(["2020-01-01", "2020-01-02", null]),
    );
    let table = json!({"$length": 3, "x": x, "s": s, "d": d});
    for (column, items) in [
        ("x", json!([null, 1])),
        ("x", json!([2.5, null, 2.0])),
        ("s", json!([null, "a"])),
        ("d", json!([null, "2020-01-02"])),
    ] {
        let condition = json!({"in": [{"val": [column]}, items]});
        for invariant in [condition.clone(), json!({"!": [condition]})] {
            let rule: RuleDef = serde_json::from_value(json!({"invariant": invariant})).unwrap();
            let eager = CompiledRule::compile(&rule, fields, &doc).unwrap();
            let by_value: Vec<usize> = (0..3)
                .filter(|&i| {
                    let value = json!({"x": x[i], "s": s[i], "d": d[i]});
                    eager
                        .check_access(rtemis_r8::access::Json::new(&value), fields, &doc)
                        .unwrap()
                        != Outcome::Holds
                })
                .collect();
            let compiled = RowRule::compile(&rule, &fields.as_slice(), &doc).unwrap();
            let by_rows: Vec<usize> = compiled
                .failing(rtemis_r8::access::Json::new(&table), 3)
                .unwrap()
                .rows
                .iter()
                .map(|&(row, error)| {
                    assert_eq!(error, None, "{invariant}");
                    row
                })
                .collect();
            assert_eq!(by_rows, by_value, "{invariant}");
        }
    }
}

/// A diagnosis shows a table that a `dyn()` value holds, and one of a table
/// type, by its rows and columns, as it shows a table field.
#[test]
fn a_diagnosis_shows_a_table_that_states_its_type_by_its_size() {
    use rtemis_r8::access::Json;
    use rtemis_r8::rules::Shown;
    let text = std::fs::read_to_string(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../../conformance/decode/dyn.json"
    ))
    .unwrap();
    let suite: Value = serde_json::from_str(&text).unwrap();
    let doc =
        IrDocument::from_json(&suite["ir"][0].to_string(), &rtemis_r8::rules::NoLookup).unwrap();
    let docs = rtemis_r8::rules::DocumentSet::from(vec![doc.clone()]);
    for (ty, value) in [
        (
            "Sized",
            json!({"data": {"$type": "ns::Cohort", "$length": 3, "age": [1, 2, 3]}, "n": 4}),
        ),
        (
            "Named",
            json!({"data": {"$length": 3, "age": [1, 2, 3]}, "n": 4}),
        ),
    ] {
        let fields = &struct_of(&doc, ty).fields;
        let rule = rule_of(&doc, ty, "ROWS");
        let shown = rule.diagnose_access(Json::new(&value), fields, &docs, &[]);
        assert_eq!(shown.fields[0].1, Shown::Dim(vec![3, 1]), "{ty}");
    }
}

/// A rule compiles where its evaluation reads the value: `nrow()` of a
/// `dyn()` value, which a table can be, and no operator of a vector or a
/// matrix over a value that is neither; `rownames()` takes a matrix alone.
#[test]
fn an_operator_is_refused_over_a_type_that_it_cannot_read() {
    let table = json!({"kind": "dyn", "trait": "R8::Table"});
    let of = |x: &Value| json!({"kind": "vec", "element": x});
    let raw = json!({"kind": "raw"});
    let subtype = json!({"kind": "subtype", "of": "ns::T"});
    let matrix = json!({"kind": "matrix", "element": {"kind": "double"}});
    for (ty, op, compiles) in [
        (&table, "colnames", true),
        (&table, "rownames", false),
        (&matrix, "colnames", true),
        (&matrix, "rownames", true),
        (&of(&table), "colnames", false),
        (&subtype, "colnames", false),
        (&raw, "rownames", false),
        (&table, "nrow", true),
        (&table, "ncol", true),
        (&table, "n_distinct", false),
        (&table, "dim", false),
        (&table, "length", false),
        (&of(&table), "length", true),
        (&of(&table), "n_distinct", false),
        (&subtype, "nrow", false),
        (&raw, "length", true),
        (&raw, "n_distinct", false),
        (&raw, "nrow", false),
    ] {
        let doc = json!({"$ir": 1, "namespace": "ns", "types": [
            {"kind": "struct", "name": "T", "version": 1, "fields": [{"name": "x", "type": ty}]}
        ]});
        let doc = IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup).unwrap();
        let fields = &struct_of(&doc, "T").fields;
        let rule = serde_json::from_value(json!({"invariant": {"===": [
            {op: [{"val": ["x"]}]},
            match op {
                "dim" => json!([1]),
                "colnames" | "rownames" => json!(["a"]),
                _ => json!(1),
            }
        ]}}))
        .unwrap();
        let compiled = CompiledRule::compile(&rule, fields, &doc);
        assert_eq!(compiled.is_ok(), compiles, "{op} of {ty}");
        // `length()` of a raw vector counts its bytes: "AQ==" is one byte.
        if let (true, Ok(rule)) = (*ty == raw, compiled) {
            for (bytes, outcome) in [("AQ==", Outcome::Holds), ("AQI=", violated(&[""]))] {
                let value = json!({"x": bytes});
                let found = rule.check_access(rtemis_r8::access::Json::new(&value), fields, &doc);
                assert_eq!(found.unwrap(), outcome);
            }
        }
    }
}

/// A quantifier whose condition searches one set gives each element the
/// outcome of the element alone, whether the search scans or reads an index:
/// `disjoint()`, and an `all()` of an `in` whose set the element does not
/// decide, or does.
#[test]
fn a_search_for_each_element_agrees_with_the_search_for_one() {
    use rtemis_r8::problem::Segment;
    let number = json!({"kind": "double", "allow_missing": true});
    let doc = json!({"$ir": 1, "namespace": "ns", "types": [
        {"kind": "struct", "name": "T", "version": 1, "fields": [
            {"name": "a", "type": {"kind": "vec", "element": number}},
            {"name": "b", "type": {"kind": "vec", "element": number}}
        ]}
    ]});
    let doc = IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup).unwrap();
    let fields = &struct_of(&doc, "T").fields;
    let a: Vec<Value> = (0..12)
        .map(|i| json!(i))
        .chain([json!(-0.0), json!("NaN"), json!(null), json!(3), json!(40)])
        .collect();
    let b: Vec<Value> = (3..15)
        .map(|i| json!(i))
        .chain([json!(0), json!("NaN"), json!(null)])
        .collect();
    let (var, x) = (|n: &str| json!({"val": [n]}), json!({"element": [".x"]}));
    for invariant in [
        json!({"disjoint": [var("a"), var("b")]}),
        json!({"all": [var("a"), {"closure": [".x", {"in": [x, var("b")]}]}]}),
        json!({"all": [var("a"), {"closure": [".x", {"in": [x, {"if": [{">": [x, 5]}, var("a"), var("b")]}]}]}]}),
    ] {
        let rule: RuleDef = serde_json::from_value(json!({"invariant": invariant})).unwrap();
        let rule = CompiledRule::compile(&rule, fields, &doc).unwrap();
        let failing = |a: &[Value]| -> Vec<u64> {
            let value = json!({"a": a, "b": b});
            match rule
                .check_access(rtemis_r8::access::Json::new(&value), fields, &doc)
                .unwrap()
            {
                Outcome::Holds => Vec::new(),
                Outcome::Violated { paths, .. } => paths
                    .iter()
                    .map(|p| match p.last() {
                        Some(Segment::Element(i, _)) => *i,
                        other => panic!("{other:?}"),
                    })
                    .collect(),
            }
        };
        let alone: Vec<u64> = (0..a.len() as u64)
            .filter(|&i| !failing(&a[i as usize..=i as usize]).is_empty())
            .collect();
        assert_eq!(failing(&a), alone, "{invariant}");
    }
}

/// `is_subsequence()` of two vectors of strings, read by blocks, agrees with
/// the search for each element after the one before it: elements left out at
/// each place, an element of another vector, two in another order, and a
/// vector longer than the other.
#[test]
fn is_subsequence_reads_vectors_of_strings_longer_than_a_block() {
    let text = json!({"kind": "vec", "element": {"kind": "character"}});
    let doc = json!({"$ir": 1, "namespace": "ns", "types": [
        {"kind": "struct", "name": "T", "version": 1, "fields": [
            {"name": "x", "type": text}, {"name": "y", "type": text}
        ]}
    ]});
    let doc = IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup).unwrap();
    let fields = &struct_of(&doc, "T").fields;
    let rule: RuleDef = serde_json::from_value(
        json!({"invariant": {"is_subsequence": [{"val": ["x"]}, {"val": ["y"]}]}}),
    )
    .unwrap();
    let rule = CompiledRule::compile(&rule, fields, &doc).unwrap();
    let holds = |x: &[String], y: &[String]| {
        let value = json!({"x": x, "y": y});
        let found = rule.check_access(rtemis_r8::access::Json::new(&value), fields, &doc);
        matches!(found.unwrap(), Outcome::Holds)
    };
    let y: Vec<String> = (0..10_000).map(|i| format!("g{i}")).collect();
    assert!(holds(&y, &y));
    for step in [2, 3, 4_096, 9_999] {
        let x: Vec<String> = y.iter().step_by(step).cloned().collect();
        assert!(holds(&x, &y), "each {step}");
        assert!(!holds(&y, &x), "the longer in the shorter, each {step}");
    }
    for at in [0, 4_095, 4_096, 9_998] {
        let mut swapped = y.clone();
        swapped.swap(at, at + 1);
        assert!(!holds(&swapped, &y), "{at} and the next exchanged");
        assert!(!holds(&swapped[at..at + 2], &y), "{at} and the next alone");
        let mut other = y.clone();
        other[at] = "h".to_string();
        assert!(!holds(&other, &y), "another at {at}");
        assert!(holds(&y[at..], &y), "from {at}");
    }
}

/// `column_types()` takes a table, and `==` and `!=` of two of them are the one
/// use of its value: every other operator refuses it.
#[test]
fn the_types_of_columns_are_compared_by_equality_alone() {
    use rtemis_r8::ir::Operator;
    let table = json!({"kind": "dyn", "trait": "R8::Table"});
    let matrix = json!({"kind": "matrix", "element": {"kind": "double"}});
    let doc = json!({"$ir": 1, "namespace": "ns", "types": [
        {"kind": "struct", "name": "T", "version": 1, "fields": [
            {"name": "x", "type": table}, {"name": "m", "type": matrix},
            {"name": "j", "type": {"kind": "semi_structured"}}
        ]}
    ]});
    let doc = IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup).unwrap();
    let fields = &struct_of(&doc, "T").fields;
    let compiles = |invariant: Value| {
        serde_json::from_value::<RuleDef>(json!({"invariant": invariant}))
            .is_ok_and(|r| CompiledRule::compile(&r, fields, &doc).is_ok())
    };
    let types = json!({"column_types": [{"val": ["x"]}]});
    for op in Operator::ALL {
        let op = op.as_str();
        let equality = matches!(op, "===" | "!==");
        for n in 1..=3 {
            let args = vec![types.clone(); n];
            let holds = compiles(json!({op: args})) || compiles(json!({"===": [{op: args}, 1]}));
            assert_eq!(holds, equality && n == 2, "{op} of {n}");
        }
    }
    assert!(!compiles(types.clone()));
    assert!(!compiles(json!({"===": [types, {"val": ["j"]}]})));
    assert!(!compiles(
        json!({"===": [types, {"colnames": [{"val": ["x"]}]}]})
    ));
    let of = json!({"column_types": [{"val": ["m"]}]});
    assert!(!compiles(json!({"===": [of, of]})));
}

/// A rule over a column that no type declares and the table does not have is
/// refused by the names of the table and of the column, in each host's words;
/// the diagnosis shows the column as absent.
#[test]
fn a_column_that_a_table_does_not_have_is_refused_by_its_name() {
    use rtemis_r8::problem::{Neutral, RSyntax, Syntax};
    use rtemis_r8::rules::Shown;
    let text = std::fs::read_to_string(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../../conformance/decode/columns.json"
    ))
    .unwrap();
    let suite: Value = serde_json::from_str(&text).unwrap();
    let doc =
        IrDocument::from_json(&suite["ir"][0].to_string(), &rtemis_r8::rules::NoLookup).unwrap();
    let docs = rtemis_r8::rules::DocumentSet::from(vec![doc.clone()]);
    let fields = &struct_of(&doc, "Undeclared").fields;
    let rule = rule_of(&doc, "Undeclared", "SUM");
    let value = json!({"ids": [], "x": {"$length": 1, "id": ["a"],
        "$columns": {"id": {"kind": "character"}}}});
    let value = rtemis_r8::access::Json::new(&value);
    let e = rule.check_access(value, fields, &docs).unwrap_err();
    let text = |s: &dyn Syntax| e.sentence(s);
    let rest = "holds for a table without it";
    assert_eq!(
        text(&RSyntax),
        format!("`x` has no column `n`; a rule that begins with `is.null(x$n) ||` {rest}")
    );
    assert!(text(&Neutral).starts_with("`/x` has no column `n`; "));
    let shown = rule.diagnose_access(value, fields, &docs, &[]);
    assert_eq!(shown.fields[0].1, Shown::Absent);
}

/// Each refusal of the operands of `in` and `subset()`, as R's and as r8's text
/// writes it, with its correction.
#[test]
fn a_membership_without_an_answer_states_its_correction() {
    let doc = IrDocument::from_json(
        &json!({"$ir": 1, "namespace": "ns", "types": [
            {"kind": "struct", "name": "S", "version": 1, "fields": [
                {"name": "site", "type": {"kind": "character"}},
                {"name": "city", "type": {"kind": "character"}},
                {"name": "n", "type": {"kind": "integer"}},
                {"name": "x", "type": {"kind": "vec", "element": {"kind": "double"}}},
                {"name": "arm", "type": {"kind": "factor", "levels": ["a", "b"]}}
            ]}
        ]})
        .to_string(),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    let fields = &struct_of(&doc, "S").fields;
    let var = |n: &str| json!({"val": [n]});
    let search = "must search a list or a vector, not a string";
    let one =
        "must compare two values of one type, not a number and a string, which are never equal";
    // The operands, the sentence after the operator, and the hint in R and in
    // r8's text.
    let cases = [
        (
            json!({"in": ["a", var("site")]}),
            search,
            "to compare two strings, write `site == \"a\"` or `site %in% c(\"a\")`",
            "to compare two strings, write `site == \"a\"` or `site in [\"a\"]`",
        ),
        (
            json!({"in": [var("site"), "north"]}),
            search,
            "to compare two strings, write `site == \"north\"` or `site %in% c(\"north\")`",
            "to compare two strings, write `site == \"north\"` or `site in [\"north\"]`",
        ),
        (
            json!({"in": [var("site"), var("city")]}),
            search,
            "to compare two strings, write `site == city`",
            "to compare two strings, write `site == city`",
        ),
        (json!({"in": [var("n"), var("site")]}), search, "", ""),
        (
            json!({"in": [var("x"), [99, 100]]}),
            "must take one value on its left, not `x`, a vector of numbers",
            "to test each element of `x`, write `all(x, .x %in% c(99, 100))` or \
             `any(x, .x %in% c(99, 100))`, where `.x` is one element",
            "to test each element of `x`, write `all(x, .x in [99.0, 100.0])` or \
             `any(x, .x in [99.0, 100.0])`, where `.x` is one element",
        ),
        (
            json!({"in": [var("arm"), ["a"]]}),
            "must take one value on its left, not `arm`, a factor",
            "to test that the list holds every label of `arm`, write `subset(arm, c(\"a\"))`",
            "to test that the list holds every label of `arm`, write `subset(arm, [\"a\"])`",
        ),
        (json!({"in": [var("n"), ["1"]]}), one, "", ""),
    ];
    for (invariant, sentence, in_r, in_r8) in cases {
        let rule: RuleDef = serde_json::from_value(json!({"invariant": invariant})).unwrap();
        let e = CompiledRule::compile(&rule, fields, &doc).unwrap_err();
        assert_eq!(e.len(), 1, "{invariant}: {e:?}");
        let r = &rtemis_r8::problem::r::RSyntax;
        let r8 = &rtemis_r8::problem::Neutral;
        let fault = &e[0].fault;
        assert_eq!(fault.first_sentence(r), format!("`%in%` {sentence}"));
        assert_eq!(fault.first_sentence(r8), format!("`in` {sentence}"));
        assert_eq!(fault.hint_text(r).unwrap_or_default(), in_r);
        assert_eq!(fault.hint_text(r8).unwrap_or_default(), in_r8);
    }
}

/// `map()` and `filter()` over an array are not available in a rule. The refusal shows the
/// calculation in the condition of `any()` or `all()`, where that is one.
#[test]
fn map_and_filter_are_refused_with_the_test_of_the_items() {
    use rtemis_r8::problem::Neutral;
    use rtemis_r8::rules::{ExprPlace, NoSession, parse};
    let doc = json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "struct", "name": "T",
        "version": 1, "fields": [{"name": "x", "type": {"kind": "vec",
        "element": {"kind": "double"}}}, {"name": "y", "type": {"kind": "double"}}]}]});
    let doc = IrDocument::from_json(&doc.to_string(), &rtemis_r8::rules::NoLookup).unwrap();
    let fields = &struct_of(&doc, "T").fields;
    for (written, meant) in [
        ("all(map(x, .x ^ 2), .x < y)", Some("all(x, .x^2 < y)")),
        (
            "any(filter(x, .x > 0), .x < y)",
            Some("any(x, .x > 0 && .x < y)"),
        ),
        (
            "all(filter(x, .x > 0), .x < y)",
            Some("all(x, !(.x > 0) || .x < y)"),
        ),
        (
            "any(map(filter(x, |a| a > 0), sqrt), .x > 2)",
            Some("any(x, .x > 0 && sqrt(.x) > 2)"),
        ),
        ("mean(map(x, .x ^ 2)) < 1", None),
        ("length(filter(x, .x > 0)) > 2", None),
    ] {
        let compiled = |text: &str| {
            let mut rule: RuleDef = serde_json::from_value(json!({"invariant": true})).unwrap();
            rule.invariant = parse(text, ExprPlace::Rule, &NoSession).unwrap();
            CompiledRule::compile(&rule, fields, &doc)
        };
        let refused = compiled(written).err().unwrap();
        assert_eq!(refused[0].code, "rule_operator", "{written}");
        let message = refused[0].message(&Neutral);
        let hint = meant.map_or(
            "; test the items of `x` with `any()` or `all()`, such as `all(x, .x < 1)`".to_string(),
            |m| format!("; to test the items, write `{m}`"),
        );
        let place = " is not available in a rule";
        let end = [place, &hint].concat();
        assert!(message.ends_with(&end), "{message}");
        assert!(meant.is_none_or(|m| compiled(m).is_ok()), "{written}");
    }
}
