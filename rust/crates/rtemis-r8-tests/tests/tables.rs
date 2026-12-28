//! Named tables: the declaration, validation, documents, equality, and hashes of
//! a type whose values hold columns.

mod common;

use rtemis_r8::access::Json;
use rtemis_r8::canonical;
use rtemis_r8::ir::{IrDocument, check_document};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::validate::validate;
use serde_json::{Value, json};

fn document() -> IrDocument {
    let doc: IrDocument = common::from_value(json!({
        "$ir": 1,
        "namespace": "ns",
        "types": [
            {
                "kind": "table", "name": "Vitals", "description": "", "version": 1, "open": true,
                "columns": [
                    {"name": "age", "type": {"kind": "double", "min": 0.0}, "unit": "a"},
                    {"name": "sbp", "type": {"kind": "option", "inner": {"kind": "double"}}},
                    {"name": "id", "type": {"kind": "integer"}, "unique": true, "required": false}
                ],
                "rules": [{"id": "ADULT", "invariant": {"<": [{"val": ["age"]}, 130]}}]
            },
            {
                "kind": "table", "name": "Closed", "description": "", "version": 1,
                "columns": [{"name": "x", "type": {"kind": "integer"}}]
            },
            {
                "kind": "table", "name": "Raven", "description": "", "version": 1, "open": true,
                "columns": []
            },
            {
                "kind": "struct", "name": "Fit", "description": "", "version": 1,
                "fields": [{"name": "cases", "type": {"kind": "named", "name": "ns::Raven"}}]
            }
        ]
    }), &rtemis_r8::rules::NoLookup)
    .unwrap();
    assert_eq!(check_document(&doc), vec![]);
    doc
}

fn q(s: &str) -> QualifiedName {
    QualifiedName::parse(s).unwrap()
}

fn codes(v: &Value, ty: &str) -> Vec<(&'static str, String)> {
    let mut out: Vec<_> = validate(v, &q(ty), &document())
        .into_iter()
        .map(|e| (e.code, e.path))
        .collect();
    out.sort();
    out
}

fn raven() -> Value {
    json!({
        "$length": 2,
        "Sepal.Length": [5.1, "NaN"],
        "Age (years)": [40.0, null],
        "if": ["a", null],
        "$columns": {
            "Sepal.Length": {"kind": "option", "inner": {"kind": "double", "infinite": true}},
            "Age (years)": {"kind": "option", "inner": {"kind": "double"}},
            "if": {"kind": "option", "inner": {"kind": "character"}}
        },
        "$order": ["if", "Sepal.Length", "Age (years)"],
        "$facts": {"Age (years)": {"unit": "a", "description": "Age"}}
    })
}

#[test]
fn a_table_reads_its_columns_and_others_of_any_name() {
    assert_eq!(codes(&raven(), "ns::Raven"), vec![]);
    let v = json!({"$length": 2, "age": [1.0, 2.0], "sbp": [null, 3.0]});
    assert_eq!(codes(&v, "ns::Vitals"), vec![]);
    assert_eq!(codes(&json!({"$length": 0}), "ns::Raven"), vec![]);
}

#[test]
fn a_table_is_checked_by_its_declaration() {
    let v = json!({"$length": 2, "age": [1.0, -2.0], "id": [1, 1]});
    assert_eq!(
        codes(&v, "ns::Vitals"),
        vec![
            ("below_min", "/age/1".to_string()),
            ("missing_column", "/sbp".to_string()),
            ("not_unique", "/id/1".to_string()),
        ]
    );
    let v = json!({"$length": 2, "age": [1.0], "sbp": [1.0, 2.0]});
    assert_eq!(
        codes(&v, "ns::Vitals"),
        vec![("column_length", "/age".to_string())]
    );
    let v = json!({"$length": 2, "age": [1.0, 130.0], "sbp": [1.0, 2.0]});
    assert_eq!(
        codes(&v, "ns::Vitals"),
        vec![("rule_violation", "/age/1".to_string())]
    );
    let v = json!({"$length": 1, "x": [1], "y": [2]});
    assert_eq!(
        codes(&v, "ns::Closed"),
        vec![("unknown_column", "/y".to_string())]
    );
}

#[test]
fn extra_columns_state_their_order_and_facts() {
    let mut v = raven();
    v["$order"] = json!(["if", "Sepal.Length"]);
    assert_eq!(
        codes(&v, "ns::Raven"),
        vec![("column_order", "/$order".to_string())]
    );
    v.as_object_mut().unwrap().remove("$order");
    assert_eq!(
        codes(&v, "ns::Raven"),
        vec![("column_order", "/$order".to_string())]
    );
    let mut v = raven();
    v["$facts"] = json!({"if": {"unit": " a"}});
    assert_eq!(
        codes(&v, "ns::Raven"),
        vec![("unit_blank", "/if".to_string())]
    );
    v["$facts"] = json!({"if": {"units": "a"}});
    assert_eq!(
        codes(&v, "ns::Raven"),
        vec![("column_facts", "/$facts/if".to_string())]
    );
    v["$facts"] = json!({"absent": {"unit": "a"}});
    assert_eq!(
        codes(&v, "ns::Raven"),
        vec![("column_facts", "/$facts/absent".to_string())]
    );
    let mut v = raven();
    v["$columns"].as_object_mut().unwrap().remove("if");
    assert_eq!(
        codes(&v, "ns::Raven"),
        vec![("column_type", "/$columns/if".to_string())]
    );
}

/// A document of more extra columns than a lookup scans, which `$order` lists
/// in reverse after the declared columns out of the order of their
/// declarations, finds each column's type and facts through the name index:
/// the column whose type in `$columns` is an integer holds a number that is not
/// whole, and, with a whole number there, `$facts` names a column that the
/// document does not hold. The facts are checked only of a table whose
/// columns read.
#[test]
fn a_wide_document_finds_each_column_type_and_fact() {
    let xs: Vec<String> = (0..17).map(|i| format!("x{i}")).collect();
    let mut v = json!({"$length": 1, "sbp": [null], "age": [1.0]});
    let m = v.as_object_mut().unwrap();
    for x in &xs {
        m.insert(x.clone(), json!([if x == "x7" { 1.5 } else { 1.0 }]));
    }
    let kind = |x: &str| if x == "x7" { "integer" } else { "double" };
    let types: serde_json::Map<String, Value> = xs
        .iter()
        .map(|x| (x.clone(), json!({"kind": kind(x)})))
        .collect();
    m.insert("$columns".into(), Value::Object(types));
    m.insert("$order".into(), json!(xs.iter().rev().collect::<Vec<_>>()));
    m.insert(
        "$facts".into(),
        json!({"x5": {"unit": "mg"}, "x17": {"unit": "mg"}}),
    );
    assert_eq!(
        codes(&v, "ns::Vitals"),
        vec![("not_integer", "/x7/0".to_string())]
    );
    v["x7"] = json!([2.0]);
    assert_eq!(
        codes(&v, "ns::Vitals"),
        vec![("column_facts", "/$facts/x17".to_string())]
    );
}

#[test]
fn a_document_reads_back_with_its_order_and_facts() {
    let doc = document();
    let ty = q("ns::Raven");
    let v = raven();
    let text = canonical::to_document(&v, &ty, &doc).unwrap();
    assert!(
        text.contains(r#""$order":["if","Sepal.Length","Age (years)"]"#),
        "{text}"
    );
    let back = canonical::read_document(&text, &ty, &doc).unwrap();
    assert_eq!(canonical::to_document(&back, &ty, &doc).unwrap(), text);
    // Within a struct.
    let fit = json!({"cases": v});
    let ty = q("ns::Fit");
    let text = canonical::to_document(&fit, &ty, &doc).unwrap();
    let back = canonical::read_document(&text, &ty, &doc).unwrap();
    assert_eq!(canonical::to_document(&back, &ty, &doc).unwrap(), text);
}

#[test]
fn equality_and_the_hash_agree_on_order_and_units() {
    let doc = document();
    let ty = q("ns::Raven");
    let hash = |v: &Value| canonical::content_hash(v, &ty, &doc).unwrap();
    let equal = |a: &Value, b: &Value| {
        rtemis_r8::equal::equal_access(&ty, Json::new(a), Json::new(b), &doc)
    };
    let v = raven();
    let mut order = raven();
    order["$order"] = json!(["Sepal.Length", "if", "Age (years)"]);
    let mut unit = raven();
    unit["$facts"]["Age (years)"]["unit"] = json!("mo");
    let mut cell = raven();
    cell["if"][0] = json!("b");
    let mut described = raven();
    described["$facts"]["Age (years)"]["description"] = json!("Age at admission");
    for other in [&order, &unit, &cell] {
        assert_ne!(hash(&v), hash(other));
        assert!(!equal(&v, other));
    }
    assert_eq!(hash(&v), hash(&described));
    assert!(equal(&v, &described));
    // The members of a document have no order of their own.
    let mut moved = serde_json::Map::new();
    for (k, x) in raven().as_object().unwrap().iter().rev() {
        moved.insert(k.clone(), x.clone());
    }
    let moved = Value::Object(moved);
    assert_eq!(hash(&v), hash(&moved));
    assert!(equal(&v, &moved));
}

#[test]
fn a_declaration_of_a_table_is_checked() {
    let check = |t: Value| -> Vec<&'static str> {
        let doc: IrDocument = common::from_value(
            json!({"$ir": 1, "namespace": "ns", "types": [t]}),
            &rtemis_r8::rules::NoLookup,
        )
        .unwrap();
        check_document(&doc).into_iter().map(|e| e.code).collect()
    };
    let table =
        |columns: Value| json!({"kind": "table", "name": "T", "version": 1, "columns": columns});
    assert_eq!(
        check(table(
            json!([{"name": "x", "type": {"kind": "vec", "element": {"kind": "double"}}}])
        )),
        vec!["table_column"]
    );
    assert_eq!(
        check(table(
            json!([{"name": "x", "type": {"kind": "double"}, "default": 1.0}])
        )),
        vec!["column_default"]
    );
    assert_eq!(
        check(table(json!([
            {"name": "x", "type": {"kind": "double"}},
            {"name": "x", "type": {"kind": "double"}}
        ]))),
        vec!["duplicate_field"]
    );
}

/// A document holds the mark `unique` of a column among its other facts, in the order of
/// their names, and its writing gives what it read.
#[test]
fn a_document_keeps_the_mark_of_a_unique_column() {
    let doc = document();
    let mut v = raven();
    v["$facts"]["Age (years)"]["unique"] = json!(true);
    v["$facts"]["if"] = json!({"unique": true});
    assert_eq!(codes(&v, "ns::Raven"), vec![]);
    let text = canonical::to_document(&v, &q("ns::Raven"), &doc).unwrap();
    let facts = r#""$facts":{"if":{"unique":true},"Age (years)":{"description":"Age","unique":true,"unit":"a"}}"#;
    assert!(text.contains(facts), "{text}");
}

/// A value of `ns::Vitals` with extra columns: `site` of the default type of a
/// text, with a description and a source name; `arm`, a factor whose type the
/// metadata stores; and `arm_text`, the original texts of `arm`.
fn vitals_with_extras() -> Value {
    json!({
        "$length": 2,
        "age": [1.0, 2.0],
        "sbp": [null, 3.0],
        "site": ["a", "b"],
        "arm": ["x", "y"],
        "arm_text": ["x0", "y0"],
        "$columns": {
            "site": {"kind": "option", "inner": {"kind": "character"}},
            "arm": {"kind": "factor", "levels": ["x", "y"]},
            "arm_text": {"kind": "option", "inner": {"kind": "character"}}
        },
        "$order": ["site", "arm", "arm_text"],
        "$facts": {
            "site": {"description": "Site", "source_name": "SITE"},
            "arm_text": {"of": "arm"}
        }
    })
}

#[test]
fn a_summary_describes_its_keys_and_its_computed_columns() {
    use rtemis_r8::access::Access;
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::metadata::ColumnKind;
    use rtemis_r8::table::summary::{Computed, Summary, TypeOrigin};
    let doc = document();
    let Some(TypeDef::Table(def)) = doc.types.first() else {
        panic!("the document's first type is a table");
    };
    let v = vitals_with_extras();
    assert_eq!(codes(&v, "ns::Vitals"), vec![]);
    let table = Json::new(&v);
    let t = table.table(&def.columns, def.open).unwrap();
    let meta = table.table_metadata(&def.columns, &t).unwrap();
    let names: Vec<&str> = t.columns.iter().map(|(n, _)| n.as_ref()).collect();
    let text = ColumnKind::Character.default_type().unwrap();
    let computed = [
        Computed {
            name: "n",
            from: None,
            ty: ColumnKind::Integer.default_type().unwrap(),
            stated: false,
            unit: None,
            sensitive: false,
        },
        Computed {
            name: "sbp_mean",
            from: Some("sbp"),
            ty: ColumnKind::Double.default_type().unwrap(),
            stated: true,
            unit: Some("mmHg".into()),
            sensitive: false,
        },
    ];
    let keys = ["age", "site", "arm_text", "absent"];
    let positions = |ks: &[&str]| -> Vec<Option<usize>> {
        ks.iter()
            .map(|k| names.iter().position(|m| m == k))
            .collect()
    };
    let of = |k, c| Summary::of(table, def, &meta, &positions, k, c);
    let s = of(&keys, computed.clone());
    assert_eq!(s.keys, 4);
    let k = s.key_columns();
    // A declared key keeps its declaration's type, unit, and description.
    assert_eq!(k[0].ty.as_ref(), Some(&def.columns[0].ty));
    assert_eq!(k[0].origin, TypeOrigin::Kept);
    assert_eq!(k[0].facts.unit.as_deref(), Some("a"));
    assert_eq!(k[0].facts.description, None);
    // An extra key of the default type of its kind takes it from its cells,
    // with its facts.
    assert_eq!(k[1].ty.as_ref(), Some(&text));
    assert_eq!(k[1].origin, TypeOrigin::Cells);
    assert_eq!(k[1].facts.description.as_deref(), Some("Site"));
    assert_eq!(k[1].facts.source_name.as_deref(), Some("SITE"));
    assert_eq!(k[1].from, Some("site"));
    // `of` names a column that is no key, and is left out.
    assert_eq!(k[2].facts.of, None);
    // A key that names no column has no type.
    assert_eq!((k[3].ty.as_ref(), k[3].origin), (None, TypeOrigin::Cells));
    // A stored type is kept, and `of` names another key.
    let s = of(&["arm", "arm_text"], computed);
    let k = s.key_columns();
    let arm = names.iter().position(|n| *n == "arm").unwrap();
    assert_eq!(k[0].ty.as_ref(), meta.stored_type(arm));
    assert!(k[0].ty.is_some());
    assert_eq!(k[0].origin, TypeOrigin::Kept);
    assert_eq!(k[1].facts.of.as_deref(), Some("arm"));
    // The computed columns follow the keys with their types and units.
    let c = s.computed_columns();
    assert_eq!(
        c.iter()
            .map(|c| (c.name, c.from, c.origin))
            .collect::<Vec<_>>(),
        vec![
            ("n", None, TypeOrigin::Computed),
            ("sbp_mean", Some("sbp"), TypeOrigin::Stated)
        ]
    );
    assert_eq!(c[1].facts.unit.as_deref(), Some("mmHg"));
    assert_eq!(c[0].facts, Default::default());
}

/// A group is named by each key and its cell: a text and a factor's label
/// quoted, a logical, a double in its shortest exact form, a date, a date-time
/// in UTC, a civil date-time, and a missing cell.
#[test]
fn a_group_is_named_by_the_cells_of_its_keys() {
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::problem::RSyntax;
    use rtemis_r8::rules::key_cells::group_shown;
    let doc = document();
    let Some(TypeDef::Table(def)) = doc.types.get(2) else {
        panic!("the document's third type is the raven");
    };
    let v = json!({
        "$length": 2,
        "t": ["a\"b", null],
        "f": ["y", null],
        "l": [true, null],
        "i": [2, null],
        "d": [0.30000000000000004, null],
        "day": ["2026-12-01", null],
        "at": ["2026-12-01T10:20:30.000001Z", null],
        "civil": ["2026-12-01T10:20:30.500000", null],
        "$columns": {
            "t": {"kind": "option", "inner": {"kind": "character"}},
            "f": {"kind": "factor", "levels": ["x", "y"], "missing": true},
            "l": {"kind": "option", "inner": {"kind": "logical"}},
            "i": {"kind": "option", "inner": {"kind": "integer"}},
            "d": {"kind": "option", "inner": {"kind": "double"}},
            "day": {"kind": "option", "inner": {"kind": "date"}},
            "at": {"kind": "option", "inner": {"kind": "posixct", "zone": "UTC"}},
            "civil": {"kind": "option", "inner": {"kind": "civil_datetime"}}
        },
        "$order": ["t", "f", "l", "i", "d", "day", "at", "civil"]
    });
    assert_eq!(codes(&v, "ns::Raven"), vec![]);
    let by = ["t", "f", "l", "i", "d", "day", "at", "civil"];
    let table = Json::new(&v);
    assert_eq!(
        group_shown(table, def, &by, 0, &RSyntax).as_deref(),
        Some(
            "`t` = \"a\\\"b\", `f` = \"y\", `l` = TRUE, `i` = 2, `d` = 0.30000000000000004, \
             `day` = 2026-12-01, `at` = 2026-12-01T10:20:30.000001Z, \
             `civil` = 2026-12-01T10:20:30.500000"
        )
    );
    assert_eq!(
        group_shown(table, def, &by[..2], 1, &RSyntax).as_deref(),
        Some("`t` = NA, `f` = NA")
    );
    // No keys, a row beyond the table, and a key that is no column.
    assert_eq!(group_shown(table, def, &[], 0, &RSyntax), None);
    assert_eq!(group_shown(table, def, &by, 2, &RSyntax), None);
    assert_eq!(group_shown(table, def, &["absent"], 0, &RSyntax), None);
}

#[test]
fn a_unique_column_of_each_kind_refuses_each_repeat_at_its_row() {
    let doc: IrDocument = common::from_value(
        json!({
            "$ir": 1,
            "namespace": "ns",
            "types": [{
                "kind": "table", "name": "Keys", "description": "", "version": 1,
                "columns": [
                    {"name": "n", "type": {"kind": "integer"}, "unique": true},
                    {"name": "x", "type": {"kind": "option", "inner": {"kind": "double"}}, "unique": true},
                    {"name": "s", "type": {"kind": "character"}, "unique": true},
                    {"name": "b", "type": {"kind": "logical"}, "unique": true}
                ]
            }]
        }),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    let found = |v: &Value| -> Vec<(&'static str, String, String)> {
        validate(v, &q("ns::Keys"), &doc)
            .into_iter()
            .map(|e| (e.code, e.path, e.message))
            .collect()
    };
    let distinct = json!({
        "$length": 2, "n": [1, 2], "x": [0.0, "NaN"], "s": ["a", "é"], "b": [true, false]
    });
    assert_eq!(found(&distinct), vec![]);
    // `0` and `-0` are one number, and `NaN` is a missing cell, which repeats
    // no other; each repeat is refused at its own row, after the first row
    // that holds it.
    let repeated = json!({
        "$length": 4,
        "n": [1, 2, 1, 1],
        "x": [0.0, "NaN", -0.0, "NaN"],
        "s": ["é", "a", "b", "é"],
        "b": [true, false, null, true]
    });
    let paths: Vec<String> = found(&repeated)
        .into_iter()
        .filter(|(code, _, _)| *code == "not_unique")
        .map(|(_, path, _)| path)
        .collect();
    assert_eq!(
        paths,
        ["/n/2", "/n/3", "/x/2", "/s/3", "/b/3"].map(String::from)
    );
    let text = found(&repeated)
        .into_iter()
        .find(|(_, path, _)| path == "/s/3")
        .unwrap()
        .2;
    assert!(text.contains("\"é\" appears more than once"), "{text}");
}

#[test]
fn whole_numbers_repeat_alike_in_a_narrow_range_a_wide_one_and_at_the_extremes() {
    let doc: IrDocument = common::from_value(
        json!({
            "$ir": 1,
            "namespace": "ns",
            "types": [{
                "kind": "table", "name": "Ids", "description": "", "version": 1,
                "columns": [
                    {"name": "n", "type": {"kind": "option", "inner": {"kind": "integer"}}, "unique": true}
                ]
            }]
        }),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    let repeats = |n: Value| -> Vec<String> {
        let rows = n.as_array().unwrap().len();
        validate(&json!({"$length": rows, "n": n}), &q("ns::Ids"), &doc)
            .into_iter()
            .filter(|e| e.code == "not_unique")
            .map(|e| e.path)
            .collect()
    };
    let at = |rows: &[usize]| -> Vec<String> { rows.iter().map(|i| format!("/n/{i}")).collect() };
    // A range of at most eight values a row, read as a bitset, with missing
    // items among the values.
    assert_eq!(repeats(json!([null, 3, null, 3, 4, 2, 4])), at(&[3, 6]));
    // A range wider than eight values a row, read through the set.
    assert_eq!(repeats(json!([1, 1_000_000, 1, 1_000_000])), at(&[2, 3]));
    // The bounds of `type_integer()`, in one range and in two narrow ones.
    let (lo, hi) = (-(i32::MAX as i64), i32::MAX as i64);
    assert_eq!(repeats(json!([lo, hi, lo, hi])), at(&[2, 3]));
    assert_eq!(repeats(json!([hi - 1, hi, hi])), at(&[2]));
    assert_eq!(repeats(json!([lo, lo + 1, lo])), at(&[2]));
    // The extremes of `i64`, outside the type's bounds: a range that spans
    // every `i64` overflows nothing, and two integers beyond 2^53 that one
    // double holds are two values.
    assert_eq!(
        repeats(json!([i64::MIN, i64::MAX, i64::MIN, i64::MAX - 1])),
        at(&[2])
    );
    assert_eq!(repeats(json!([i64::MAX - 1, i64::MAX])), at(&[]));
    assert_eq!(repeats(json!([])), at(&[]));
    assert_eq!(repeats(json!([null, null])), at(&[]));
}
