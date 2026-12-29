//! The pivot's tests over tables of the JSON host.

use serde_json::{Value, json};

use super::*;
use crate::access::Json;
use crate::diagnostic::Refusal;
use crate::problem::r::RSyntax;
use crate::table::gather::tests::{Col, FILL, Plain, expected, panic_of};
use crate::table::gather::{Fill, GatherColumn, GatherPositions, gather_with};

/// A lookup that holds no type.
pub(super) struct NoTypes;

impl TypeLookup for NoTypes {
    fn find(&self, _: &crate::name::QualifiedName) -> Option<&crate::ir::TypeDef> {
        None
    }
}

/// A table of lab results in the long form: a patient, a test, a value of a
/// unit, a required score, a test of a closed factor, a day, and two rules.
pub(super) fn labs() -> (TableDef, Value) {
    let def: TableDef = crate::ir::json::test_support::from_value(
        json!({
            "name": "Labs", "version": 1, "open": false,
            "columns": [
                {"name": "id", "type": {"kind": "integer"}},
                {"name": "test", "type": {"kind": "character"}},
                {"name": "value", "type": {"kind": "option", "inner": {"kind": "double"}},
                 "unit": "mmol/L", "description": "The result."},
                {"name": "score", "type": {"kind": "double", "min": 0.0}},
                {"name": "code", "type": {"kind": "factor", "levels": ["a", "b", "c"]}},
                {"name": "day", "type": {"kind": "date"}},
            ],
            "rules": [
                {"id": "ID", "invariant": {">=": [{"val": ["id"]}, 1]}},
                {"id": "VALUE", "invariant": {">=": [{"val": ["value"]}, 0]}},
            ],
        }),
        &crate::rules::NoLookup,
    )
    .unwrap();
    let v = json!({
        "$length": 5,
        "id": [2, 1, 2, 1, 3],
        "test": ["ldl", "hba1c", "hba1c", "ldl", "ldl"],
        "value": [null, 6.1, 7.0, 2.4, 3.1],
        "score": [1.0, 2.0, 3.0, 4.0, 5.0],
        "code": ["a", "a", "b", "b", "a"],
        "day": ["2020-01-02", "2020-01-01", "2020-01-01", "2020-01-02", "2020-01-03"],
    });
    (def, v)
}

/// A call of a pivot by `names_from` of the value columns `values`, by `id`.
pub(super) fn call<'c>(names_from: &'c str, values: &'c [&'c str]) -> Pivot<'c> {
    Pivot {
        names_from,
        values_from: Some(values),
        aggregates: None,
        by: Some(&["id"]),
        separator: "_",
        max_columns: MAX_COLUMNS,
        memory_limit: MemoryLimit::Available,
        threads: 1,
    }
}

/// The pivot of the labs by `c`, without `fill`.
fn run(c: &Pivot<'_>) -> Result<Pivoted, PivotError> {
    let (def, v) = labs();
    pivot(Json::new(&v), &def, c, None, &NoTypes)
}

/// The code of the refusal of `c`.
fn refused(c: &Pivot<'_>) -> String {
    match run(c) {
        Err(PivotError::Refused(r)) => r.code(),
        Err(PivotError::Aggregates(e)) => format!("aggregates: {e:?}"),
        Ok(_) => "none".to_string(),
    }
}

/// The names of the columns of `p`.
fn names(p: &Pivoted) -> Vec<&str> {
    p.columns.iter().map(|c| c.name.as_str()).collect()
}

#[test]
fn the_arguments_refuse_before_a_cell_is_read() {
    let mut c = call("test", &[]);
    assert_eq!(refused(&c), "pivot_values_none");
    c.values_from = None;
    assert_eq!(refused(&c), "pivot_values_none");
    let n = [Aggregate {
        name: "n",
        expr: &serde_json::from_value(json!({"n": []})).unwrap(),
        ty: None,
    }];
    c.values_from = Some(&["value"]);
    c.aggregates = Some(&n);
    assert_eq!(refused(&c), "pivot_values_both");
    let c = call("test", &["value", "value"]);
    assert_eq!(refused(&c), "pivot_column_repeated");
    let c = call("test", &["test"]);
    assert_eq!(
        arguments(&c).err(),
        Some(PivotRefusal::ColumnRepeated {
            name: "test".into(),
            arguments: ("names_from".into(), "values_from".into()),
        })
    );
    let mut c = call("test", &["value"]);
    c.by = Some(&["id", "value"]);
    assert_eq!(refused(&c), "pivot_column_repeated");
}

#[test]
fn columns_that_x_lacks_are_refused_with_their_argument() {
    let unknown = |c: &Pivot<'_>| match run(c) {
        Err(PivotError::Refused(PivotRefusal::ColumnUnknown {
            argument, nearest, ..
        })) => (argument, nearest),
        other => panic!("{other:?}"),
    };
    assert_eq!(
        unknown(&call("tst", &["value"])),
        ("names_from".into(), Some("test".into()))
    );
    assert_eq!(
        unknown(&call("test", &["valu"])),
        ("values_from".into(), Some("value".into()))
    );
    let mut c = call("test", &["value"]);
    c.by = Some(&["idd"]);
    assert_eq!(unknown(&c), ("by".into(), Some("id".into())));
}

#[test]
fn a_text_names_the_values_present_in_sorted_order_and_a_row_for_each_group() {
    let p = run(&call("test", &["value"])).unwrap();
    assert_eq!(p.rows, 3);
    assert_eq!(p.names, ["hba1c", "ldl"]);
    assert_eq!(names(&p), ["id", "hba1c", "ldl"]);
    // The groups of `id` in sorted order, each shown by its first row.
    assert_eq!(p.first, [1, 0, 4]);
    // `hba1c` of patients 1, 2, and 3, then `ldl`.
    assert_eq!(p.at_name(0), [1, 2, NONE]);
    assert_eq!(p.at_name(1), [3, 0, 4]);
    assert_eq!(p.absent, [true, false]);
    assert_eq!(p.columns[1].source, Source::Value { column: 2, name: 0 });
    assert!(p.cells.is_none());
    // The value column's unit, and its description with the clause.
    let facts = p.meta.facts(1).unwrap();
    assert_eq!(facts.unit.as_deref(), Some("mmol/L"));
    assert_eq!(
        facts.description.as_deref(),
        Some("The result, where `test` is `hba1c`.")
    );
    // An optional value column stays optional: no type changes.
    assert!(p.types.is_empty());
    assert!(p.by_default.is_none());
}

#[test]
fn a_column_with_a_cell_that_no_row_gives_stores_the_optional_form() {
    let p = run(&call("test", &["score"])).unwrap();
    assert_eq!(p.types.changes.len(), 1);
    let change = &p.types.changes[0];
    assert_eq!(
        (change.column.as_str(), change.value.as_str()),
        ("hba1c", "score")
    );
    assert!(matches!(change.to, FieldType::Option { .. }));
    assert!(matches!(change.from, FieldType::Double(_)));
    // `ldl` has a row for each patient and keeps the required type.
    assert!(matches!(p.meta.stored_type(2), Some(FieldType::Double(_))));
    let d = p.types.record(&RSyntax).unwrap();
    assert_eq!(d.code, "pivot_types");
    assert_eq!(
        d.headline,
        "1 new column stores the optional form of its source's type: a cell that no row gives is missing."
    );
    assert!(
        d.detail
            .as_deref()
            .unwrap()
            .starts_with("  `hba1c` of `score`: double [0, Inf] to "),
        "{:?}",
        d.detail
    );
    // The name of a new column is a cell.
    let (syntax, hidden) = (&RSyntax, true);
    let d = p
        .types
        .record(&crate::problem::ValuesHidden { syntax, hidden });
    let detail = d.unwrap().detail.unwrap();
    assert!(detail.starts_with("  1 new column of `score`: double [0, Inf] to "));
}

#[test]
fn a_closed_factor_names_every_level_in_order() {
    let p = run(&call("code", &["score"])).unwrap();
    assert_eq!(p.names, ["a", "b", "c"]);
    assert_eq!(names(&p), ["id", "a", "b", "c"]);
    // The level without a row is a column of cells that no row gives.
    assert_eq!(p.at_name(2), [NONE, NONE, NONE]);
    assert_eq!(p.absent, [false, true, true]);
}

#[test]
fn dates_and_integers_name_columns_by_their_text() {
    let p = run(&call("day", &["score"])).unwrap();
    assert_eq!(p.names, ["2020-01-01", "2020-01-02", "2020-01-03"]);
    let mut c = call("id", &["score"]);
    c.by = Some(&["test"]);
    let p = run(&c).unwrap();
    assert_eq!(p.names, ["1", "2", "3"]);
    assert_eq!(names(&p), ["test", "1", "2", "3"]);
}

#[test]
fn several_value_columns_name_their_columns_with_the_separator() {
    let mut c = call("test", &["value", "score"]);
    c.separator = ".";
    let p = run(&c).unwrap();
    assert_eq!(
        names(&p),
        ["id", "value.hba1c", "value.ldl", "score.hba1c", "score.ldl"]
    );
    assert_eq!(p.columns[4].source, Source::Value { column: 3, name: 1 });
}

#[test]
fn a_cell_that_two_rows_give_is_refused_with_the_first() {
    let mut c = call("test", &["value"]);
    c.by = Some(&[]);
    let Err(PivotError::Refused(r)) = run(&c) else {
        panic!("not refused")
    };
    assert_eq!(
        r,
        PivotRefusal::CellsRepeated {
            cells: 2,
            names_from: "test".into(),
            name: crate::rules::Shown::String {
                text: "hba1c".into(),
                cut: false
            },
            group: Vec::new(),
            rows: (1, 2),
            value: "value".into(),
        }
    );
    let d = crate::diagnostic::Diagnostic::refusal(&r, &RSyntax);
    assert_eq!(
        d.headline,
        "2 cells of the result are given by more than one row."
    );
    assert!(
        d.suggestions[0].text(&RSyntax).contains("`last(value)`"),
        "{:?}",
        d.suggestions
    );
    // The first cell is named by its group of the id columns and its name,
    // and its rows in the host's convention.
    c.by = Some(&["code"]);
    let Err(PivotError::Refused(r)) = run(&c) else {
        panic!("not refused")
    };
    let received = |s: &dyn crate::problem::Syntax| {
        crate::diagnostic::Diagnostic::refusal(&r, s)
            .received
            .and_then(|r| r.text)
            .unwrap_or_default()
    };
    assert_eq!(
        received(&RSyntax),
        "1 cell; the first, `test` = \"ldl\" in the group `code` = \"a\", given by rows 1 and 5"
    );
    assert_eq!(
        received(&crate::problem::Neutral),
        "1 cell; the first, `test` = \"ldl\" in the group `code` = \"a\", given by rows 0 and 4"
    );
}

#[test]
fn a_names_column_of_doubles_or_with_a_missing_value_is_refused() {
    let mut c = call("score", &["value"]);
    c.by = Some(&["id"]);
    assert_eq!(refused(&c), "pivot_names_type");
    let (def, mut v) = labs();
    v["test"][2] = Value::Null;
    let def_text: TableDef = {
        let mut d = crate::ir::json::test_support::to_value(&def, &crate::rules::NoLookup).unwrap();
        d["columns"][1]["type"] = json!({"kind": "option", "inner": {"kind": "character"}});
        crate::ir::json::test_support::from_value(d, &crate::rules::NoLookup).unwrap()
    };
    let r = pivot(
        Json::new(&v),
        &def_text,
        &call("test", &["value"]),
        None,
        &NoTypes,
    );
    match r {
        Err(PivotError::Refused(PivotRefusal::NamesMissing { count, rows, .. })) => {
            assert_eq!((count, rows), (1, 5));
        }
        other => panic!("{other:?}"),
    }
}

#[test]
fn without_by_the_id_columns_are_every_other_column() {
    let (def, v) = labs();
    let mut c = call("test", &["value"]);
    c.by = None;
    // Every column outside `test` and `value`: no cell repeats.
    let p = pivot(Json::new(&v), &def, &c, None, &NoTypes).unwrap();
    assert_eq!(names(&p)[..4], ["id", "score", "code", "day"]);
    let d = p.by_default.as_ref().unwrap().record(&RSyntax);
    assert_eq!(d.code, "pivot_by_default");
    assert_eq!(
        d.headline,
        "The pivot is by `id`, `score`, `code`, and `day`, the columns outside `names_from` and `values_from`."
    );
    assert_eq!(d.detail.as_deref(), Some("  rows: 5, from 5 rows of `x`"));
    let said = d.suggestions[0].text(&RSyntax);
    assert!(
        said.contains("by = c(\"id\", \"score\", \"code\", \"day\")"),
        "{said}"
    );
    // `by = character(0)` gives one row.
    let mut c = call("id", &["score"]);
    c.by = Some(&[]);
    let (def, mut v) = labs();
    v["id"] = json!([1, 2, 3, 4, 5]);
    let p = pivot(Json::new(&v), &def, &c, None, &NoTypes).unwrap();
    assert_eq!((p.rows, p.first.len()), (1, 0));
    assert_eq!(names(&p), ["1", "2", "3", "4", "5"]);
    assert_eq!(p.at(), [0, 1, 2, 3, 4]);
}

#[test]
fn new_names_that_an_id_column_holds_or_that_repeat_are_refused() {
    let name_refused = |v: &Value, def: &TableDef, c: &Pivot<'_>| match pivot(
        Json::new(v),
        def,
        c,
        None,
        &NoTypes,
    ) {
        Err(PivotError::Refused(PivotRefusal::Name { name, why, .. })) => (name, why),
        other => panic!("{other:?}"),
    };
    // A separator that makes two names one: `value` and `a_b`, and `value_a`
    // and `b`.
    let (def, mut v) = labs();
    let mut d = crate::ir::json::test_support::to_value(&def, &crate::rules::NoLookup).unwrap();
    d["columns"][3]["name"] = json!("value_a");
    let def_a: TableDef =
        crate::ir::json::test_support::from_value(d, &crate::rules::NoLookup).unwrap();
    v["value_a"] = v["score"].take();
    v.as_object_mut().unwrap().remove("score");
    v["test"] = json!(["a_b", "b", "b", "a_b", "b"]);
    assert_eq!(
        name_refused(&v, &def_a, &call("test", &["value", "value_a"])),
        ("value_a_b".to_string(), NameProblem::Repeated)
    );
    // A name that an id column holds.
    let (def, mut v) = labs();
    v["test"] = json!(["id", "x", "x", "id", "x"]);
    assert_eq!(
        name_refused(&v, &def, &call("test", &["value"])),
        ("id".to_string(), NameProblem::InBy)
    );
    // An empty name.
    v["test"] = json!(["", "x", "x", "", "x"]);
    assert_eq!(
        name_refused(&v, &def, &call("test", &["value"])).1,
        NameProblem::Invalid
    );
}

#[test]
fn more_new_columns_than_the_setting_are_refused() {
    let mut c = call("test", &["value", "score"]);
    c.max_columns = 3;
    match run(&c) {
        Err(PivotError::Refused(PivotRefusal::Columns {
            columns,
            names,
            max,
            ..
        })) => assert_eq!((columns, names, max), (4, 2, 3)),
        other => panic!("{other:?}"),
    }
    c.max_columns = 4;
    assert!(run(&c).is_ok());
}

#[test]
fn fill_keeps_the_types_and_a_fill_of_another_kind_is_refused() {
    let (def, v) = labs();
    let zero = json!(0.0);
    let p = pivot(
        Json::new(&v),
        &def,
        &call("test", &["score"]),
        Some(Json::new(&zero)),
        &NoTypes,
    )
    .unwrap();
    assert!(p.fill);
    // A JSON number states no storage, so the fill changes none.
    assert!(p.fill_changes.is_empty());
    assert!(p.types.is_empty());
    assert!(matches!(p.meta.stored_type(1), Some(FieldType::Double(_))));
    // Below the type's minimum, and a text.
    for bad in [json!(-1.0), json!("none")] {
        match pivot(
            Json::new(&v),
            &def,
            &call("test", &["score"]),
            Some(Json::new(&bad)),
            &NoTypes,
        ) {
            Err(PivotError::Refused(PivotRefusal::Fill { column, .. })) => {
                assert_eq!(column, "hba1c")
            }
            other => panic!("{other:?}"),
        }
    }
}

#[test]
fn the_rules_that_read_the_id_columns_alone_are_kept() {
    let p = run(&call("test", &["value"])).unwrap();
    let kept: Vec<String> = p
        .meta
        .rules()
        .iter()
        .filter_map(|r| r.id.as_ref().map(|n| n.as_str().to_string()))
        .collect();
    assert_eq!(kept, ["ID"]);
    assert_eq!(p.rules.rules.len(), 1);
    assert_eq!(p.rules.rules[0].id.as_deref(), Some("VALUE"));
}

#[test]
fn aggregates_reduce_the_rows_of_each_cell_and_a_cell_without_rows_takes_the_aggregate_of_none() {
    let (def, v) = labs();
    let n = serde_json::from_value(json!({"n": []})).unwrap();
    let mean = serde_json::from_value(json!({"mean": [{"val": ["score"]}]})).unwrap();
    let entries = [
        Aggregate {
            name: "n",
            expr: &n,
            ty: None,
        },
        Aggregate {
            name: "score_mean",
            expr: &mean,
            ty: None,
        },
    ];
    let c = Pivot {
        values_from: None,
        aggregates: Some(&entries),
        by: Some(&[]),
        ..call("test", &[])
    };
    let p = pivot(Json::new(&v), &def, &c, None, &NoTypes).unwrap();
    assert_eq!(p.rows, 1);
    assert_eq!(
        names(&p),
        ["n_hba1c", "n_ldl", "score_mean_hba1c", "score_mean_ldl"]
    );
    assert_eq!(p.columns[2].source, Source::Aggregate { entry: 1, name: 0 });
    // Two cells, numbered in the order of the rows and names.
    assert_eq!(p.at(), [0, 1]);
    let over = aggregate(
        Json::new(&v),
        &def,
        &p,
        &c,
        &NoTypes,
        &crate::rules::calc::NoFunctions,
        &mut crate::rules::calc::OwnColumns,
    )
    .unwrap();
    let none = |p: &Pivoted| {
        aggregate_of_no_rows(
            Json::new(&v),
            &def,
            p,
            &c,
            &NoTypes,
            &crate::rules::calc::NoFunctions,
        )
        .unwrap()
    };
    use crate::rules::calc::Data;
    assert_eq!(
        over.columns[0].data,
        Some(Data::Integer(vec![Some(2), Some(3)]))
    );
    assert_eq!(
        over.columns[1].data,
        Some(Data::Double(vec![2.5, 10.0 / 3.0]))
    );
    // Every cell has rows: no cell takes the aggregates of no rows.
    assert!(none(&p).is_none());
    // The aggregates of no rows: 0 for `n()`, missing for `mean()`.
    let mut q = p.clone();
    q.absent[0] = true;
    let of_none = none(&q).expect("a cell takes it");
    assert_eq!(of_none.columns[0].data, Some(Data::Integer(vec![Some(0)])));
    match &of_none.columns[1].data {
        Some(Data::Double(x)) => assert!(x.len() == 1 && crate::access::is_na_real(x[0])),
        other => panic!("{other:?}"),
    }
    // By `id`: the cell of patient 3 and `hba1c` has no row.
    let c = Pivot {
        by: Some(&["id"]),
        ..c
    };
    let p = pivot(Json::new(&v), &def, &c, None, &NoTypes).unwrap();
    assert_eq!(p.at_name(0), [0, 2, NONE]);
    assert_eq!(p.at_name(1), [1, 3, 4]);
    assert_eq!(p.cells.as_ref().unwrap().count, 5);
    // The aggregates' columns read `score`, outside the id columns by default.
    let c = Pivot { by: None, ..c };
    let p = pivot(Json::new(&v), &def, &c, None, &NoTypes).unwrap();
    assert_eq!(
        p.by_default.as_ref().unwrap().by,
        ["id", "value", "code", "day"]
    );
}

#[test]
fn the_dry_run_describes_each_column_and_the_cells() {
    let (def, v) = labs();
    let d = dry_run(
        Json::new(&v),
        &def,
        &call("test", &["score"]),
        None,
        &NoTypes,
        &crate::problem::Neutral,
    )
    .unwrap();
    assert_eq!((d.rows, d.rows_after), (5, 3));
    assert_eq!(d.names, ["hba1c", "ldl"]);
    assert_eq!((d.cells, d.cells_absent), (6, 1));
    let changes: Vec<(&str, &str)> = d
        .columns
        .iter()
        .map(|c| {
            (
                c.column.as_deref().or(c.to.as_deref()).unwrap(),
                c.change.name(),
            )
        })
        .collect();
    assert_eq!(
        changes,
        [
            ("id", "kept"),
            ("test", "names"),
            ("value", "dropped"),
            ("score", "spread"),
            ("code", "dropped"),
            ("day", "dropped"),
            ("hba1c", "added"),
            ("ldl", "added"),
        ]
    );
    assert_eq!(
        d.columns[6].ty_to.as_deref(),
        Some("double [0, Inf] or missing")
    );
    assert_eq!(d.columns[7].ty_to.as_deref(), Some("double [0, Inf]"));
    assert_eq!(
        d.rules.iter().map(|r| r.kept).collect::<Vec<_>>(),
        [true, false]
    );
}

#[test]
fn the_typed_functions_of_an_expression_are_named_once_in_the_order_of_their_calls() {
    let e: crate::ir::Logic = serde_json::from_value(json!({"+": [
        {"call": ["t::spread", "v", {"val": ["value"]}]},
        {"call": ["t::other", "v", {"call": ["t::spread", "v", {"val": ["score"]}]}]},
        {"val": ["id"]},
    ]}))
    .unwrap();
    let names: Vec<String> = crate::rules::calls(&e)
        .iter()
        .map(ToString::to_string)
        .collect();
    assert_eq!(names, ["t::spread", "t::other"]);
}

#[test]
fn the_plan_states_the_stages_and_a_traced_run_completes_each() {
    let (def, v) = labs();
    let q = crate::name::QualifiedName::parse("t::Labs").unwrap();
    let info = PlanCall {
        x: &q,
        host: "r",
        lookup: &NoTypes,
        in_rust: &|_| false,
    };
    let c = call("test", &["value"]);
    let plan = explain(Json::new(&v), &def, &c, None, &info).unwrap();
    let stages: Vec<&str> = plan.nodes[1..]
        .iter()
        .map(|n| n.kind.trim_start_matches("r8."))
        .collect();
    assert_eq!(stages, ["check", "group", "place", "gather", "assemble"]);
    // A pivot that calls no typed function runs in Rust alone.
    assert_eq!(plan.nodes[0].meta.engine.as_deref(), Some("rust"));
    assert!(plan.nodes[0].meta.functions.is_empty());
    let t = traced(Json::new(&v), &def, &c, None, &info);
    let (p, traced_plan) = t.result.unwrap();
    assert_eq!(p.rows, 3);
    assert_eq!(traced_plan.nodes.len(), plan.nodes.len());
    let failed = traced(
        Json::new(&v),
        &def,
        &Pivot { by: Some(&[]), ..c },
        None,
        &info,
    );
    assert!(failed.result.is_err());
}

#[test]
fn a_stated_type_of_a_count_or_a_sum_holds_where_a_cell_has_no_row() {
    let (def, v) = labs();
    let n = serde_json::from_value(json!({"n": []})).unwrap();
    let total = serde_json::from_value(json!({"sum": [{"val": ["score"]}]})).unwrap();
    let most = serde_json::from_value(json!({"max": [{"val": ["score"]}]})).unwrap();
    let integer: FieldType = serde_json::from_value(json!({"kind": "integer", "min": 0})).unwrap();
    let double: FieldType = serde_json::from_value(json!({"kind": "double", "min": 0.0})).unwrap();
    let entries = [
        Aggregate {
            name: "n",
            expr: &n,
            ty: Some(&integer),
        },
        Aggregate {
            name: "total",
            expr: &total,
            ty: Some(&double),
        },
        Aggregate {
            name: "most",
            expr: &most,
            ty: Some(&double),
        },
    ];
    // By `id`: the cell of patient 3 and `hba1c` has no row.
    let c = Pivot {
        values_from: None,
        aggregates: Some(&entries),
        by: Some(&["id"]),
        ..call("test", &[])
    };
    let p = pivot(Json::new(&v), &def, &c, None, &NoTypes).unwrap();
    let types: Vec<String> = p.columns[1..]
        .iter()
        .enumerate()
        .map(|(k, _)| {
            crate::ir::notation::notation(
                p.meta.stored_type(k + 1).expect("a stored type"),
                &crate::problem::Neutral,
            )
        })
        .collect();
    assert_eq!(
        types,
        [
            "integer [0, Inf)",
            "integer [0, Inf)",
            "double [0, Inf]",
            "double [0, Inf]",
            "double [0, Inf] or missing",
            "double [0, Inf]",
        ]
    );
    // The message lists the column of `max()` alone.
    assert_eq!(p.types.changes.len(), 1);
    assert_eq!(p.types.changes[0].column, "most_hba1c");
    let said = p.types.record(&RSyntax).unwrap();
    assert_eq!(
        said.headline,
        "1 new column stores the optional form of its source's type: a cell that no row gives takes its entry's aggregate of no rows, missing for an entry other than a count or a sum."
    );
}

#[test]
fn each_refusal_has_a_code_of_the_catalog_and_suggestions_in_their_form() {
    let all = [
        PivotRefusal::ValuesNone {
            names_from: "test".into(),
        },
        PivotRefusal::ValuesBoth,
        PivotRefusal::ColumnUnknown {
            argument: "by".into(),
            name: "ids".into(),
            nearest: Some("id".into()),
        },
        PivotRefusal::ColumnRepeated {
            name: "id".into(),
            arguments: ("by".into(), "values_from".into()),
        },
        PivotRefusal::ColumnUnread {
            name: "id".into(),
            why: crate::rules::TableNotRead::RepeatedName("id".into()),
        },
        PivotRefusal::TableUnread {
            why: crate::rules::TableNotRead::RepeatedName("id".into()),
        },
        PivotRefusal::NamesType {
            name: "value".into(),
            ty: Box::new(FieldType::Double(Default::default())),
            kind: Some(ColumnKind::Double),
        },
        PivotRefusal::NamesMissing {
            name: "test".into(),
            count: 1,
            rows: 5,
        },
        PivotRefusal::ValueType {
            name: "j".into(),
            ty: Box::new(FieldType::SemiStructured),
        },
        PivotRefusal::Columns {
            columns: 200_000,
            names: 200_000,
            names_from: "id".into(),
            max: MAX_COLUMNS,
        },
        PivotRefusal::Name {
            name: String::new(),
            value: None,
            label: String::new(),
            why: NameProblem::Invalid,
            names_from: "test".into(),
        },
        PivotRefusal::Name {
            name: "id".into(),
            value: None,
            label: "id".into(),
            why: NameProblem::InBy,
            names_from: "test".into(),
        },
        PivotRefusal::CellsRepeated {
            cells: 1,
            names_from: "test".into(),
            name: crate::rules::Shown::Missing,
            group: vec![("id".into(), crate::rules::Shown::Number("1".into()))],
            rows: (0, 1),
            value: "value".into(),
        },
        PivotRefusal::Fill {
            column: "ldl".into(),
            ty: Box::new(FieldType::Double(Default::default())),
            why: "a text".into(),
            found: None,
            sensitive: false,
        },
        PivotRefusal::Rows { rows: 1 << 31 },
        PivotRefusal::Memory {
            memory: Box::new(crate::memory::MemoryRefusal::Failed {
                part: PLACEMENT,
                bytes: 1 << 33,
            }),
            cells: 10,
            rows: 5,
            columns: 2,
            x_rows: 8,
            names: 2,
            names_from: "test".into(),
        },
        PivotRefusal::GroupingMemory {
            memory: Box::new(crate::memory::MemoryRefusal::AddressSpace {
                need: Need::default().part(GROUPING, u64::MAX),
            }),
            x_rows: 8,
        },
    ];
    for r in &all {
        let d = crate::diagnostic::Diagnostic::refusal(r, &RSyntax);
        assert!(
            crate::diagnostic::catalog::record_entry(&d.code).is_some(),
            "`{}` is not a record of the catalog",
            d.code
        );
        assert!(d.headline.ends_with('.'), "{}", d.headline);
    }
}

/// The positions of every name and the absent names of a placement of `rows`
/// rows of the result and `n` names, as the index of one position for each
/// cell places them: each row of `x` written into its cell in the order of
/// `x`, and with aggregates the cells that rows give numbered in the order of
/// the result's rows and names.
fn by_index(
    rows: usize,
    n: usize,
    names_of: &[u32],
    groups_of: &[u32],
    aggregates: bool,
) -> (Vec<u32>, Vec<bool>) {
    let mut at = vec![NONE; rows * n];
    for (r, (&j, &g)) in names_of.iter().zip(groups_of).enumerate() {
        let c = j as usize * rows + g as usize;
        if at[c] == NONE {
            at[c] = r as u32;
        }
    }
    let absent = (0..n)
        .map(|j| at[j * rows..(j + 1) * rows].contains(&NONE))
        .collect();
    if aggregates {
        let mut next = 0;
        for g in 0..rows {
            for j in 0..n {
                let c = j * rows + g;
                if at[c] != NONE {
                    at[c] = next;
                    next += 1;
                }
            }
        }
    }
    (at, absent)
}

/// The cells that two rows or more give, and the first two rows of the first
/// in the order of the result's rows and names, for `n` names.
fn repeated_by_index(names_of: &[u32], groups_of: &[u32], n: usize) -> Option<(u64, u32, u32)> {
    let mut seen = std::collections::HashMap::new();
    let mut twice = std::collections::HashSet::new();
    let mut firsts = Vec::new();
    for (r, cell) in groups_of.iter().zip(names_of).enumerate() {
        match seen.get(&cell) {
            None => {
                seen.insert(cell, r);
            }
            Some(&f) => {
                if twice.insert(cell) {
                    firsts.push((*cell.0 as usize * n + *cell.1 as usize, f, r));
                }
            }
        }
    }
    firsts.sort_unstable();
    firsts
        .first()
        .map(|&(_, a, b)| (twice.len() as u64, a as u32, b as u32))
}

/// Both placements of the rows `names_of` and `groups_of` over `rows` rows of
/// the result and `n` names give the cells of an index of every cell.
fn check_placements(names_of: &[u32], groups_of: &[u32], rows: usize, n: usize) {
    let groups = |g: &[u32]| if rows == 1 { Vec::new() } else { g.to_vec() };
    for place in [place_by_index, place_by_name] {
        for aggregates in [false, true] {
            let p = place(names_of, groups(groups_of), rows, n, aggregates).unwrap();
            let (at, absent) = by_index(rows, n, names_of, groups_of, aggregates);
            let cells = p.cells.as_ref().map(|c| c.ids.as_slice());
            let mut buf = Vec::new();
            let placed: Vec<u32> = (0..n)
                .flat_map(|j| {
                    p.placement
                        .positions(j, rows, cells, &mut buf)
                        .unwrap()
                        .to_vec()
                })
                .collect();
            assert_eq!(p.absent, absent);
            assert_eq!(
                p.cells_absent,
                at.iter().filter(|&&a| a == NONE).count() as u64
            );
            if aggregates {
                assert_eq!(placed, at);
                let c = p.cells.as_ref().unwrap();
                assert_eq!(c.count, at.iter().filter(|&&a| a != NONE).count());
                for (r, (&j, &g)) in names_of.iter().zip(groups_of).enumerate() {
                    assert_eq!(c.ids[r], at[j as usize * rows + g as usize]);
                }
                assert!(p.repeated.is_none());
            } else {
                assert!(p.cells.is_none());
                let repeated = repeated_by_index(names_of, groups_of, n);
                assert_eq!(p.repeated, repeated);
                if repeated.is_none() {
                    assert_eq!(placed, at);
                }
            }
        }
    }
}

#[test]
fn both_placements_give_the_cells_of_an_index_of_cells() {
    // 600 rows over 40 groups and 7 names, from a generator of the multiplier
    // of Park and Miller, with cells that no row gives and cells that rows
    // repeat.
    let mut seed: u64 = 7;
    let mut next = |m: u64| {
        seed = seed * 48_271 % 2_147_483_647;
        seed % m
    };
    let (groups_of, names_of): (Vec<u32>, Vec<u32>) =
        (0..600).map(|_| (next(40) as u32, next(7) as u32)).unzip();
    check_placements(&names_of, &groups_of, 40, 7);
    // The first row of each cell alone, which repeats no cell.
    let mut first = std::collections::HashSet::new();
    let (groups_once, names_once): (Vec<u32>, Vec<u32>) = groups_of
        .iter()
        .zip(&names_of)
        .filter(|&(g, j)| first.insert((*g, *j)))
        .map(|(g, j)| (*g, *j))
        .unzip();
    check_placements(&names_once, &groups_once, 40, 7);
    // One row of the result, without groups.
    check_placements(&names_of, &vec![0; names_of.len()], 1, 7);
    // A name for each row and a row of the result for each: one cell of each
    // row of the result.
    let diagonal: Vec<u32> = (0..50).collect();
    check_placements(&diagonal, &diagonal, 50, 50);
}

#[test]
fn the_pivot_places_its_rows_in_the_form_of_the_smaller_memory() {
    let def: TableDef = crate::ir::json::test_support::from_value(
        json!({
            "name": "T", "version": 1, "open": false,
            "columns": [
                {"name": "id", "type": {"kind": "integer"}},
                {"name": "test", "type": {"kind": "character"}},
                {"name": "value", "type": {"kind": "double"}},
            ],
        }),
        &crate::rules::NoLookup,
    )
    .unwrap();
    let table = |ids: Vec<u32>, tests: Vec<String>| {
        json!({
            "$length": ids.len(),
            "id": ids,
            "test": tests,
            "value": (0..ids.len()).map(|r| r as f64).collect::<Vec<_>>(),
        })
    };
    // 12 ids with each of 3 tests: an index of 36 cells beside 36 rows of
    // `x`.
    let dense = table(
        (0..36).map(|r| r / 3 + 1).collect(),
        (0..36).map(|r| format!("t{}", r % 3)).collect(),
    );
    // 50 ids with a test of their own: an index of 2500 cells beside 50 rows
    // of `x`.
    let sparse = table(
        (0..50).map(|r| r + 1).collect(),
        (0..50).map(|r| format!("t{r:02}")).collect(),
    );
    for (v, indexed) in [(dense, true), (sparse, false)] {
        let p = pivot(
            Json::new(&v),
            &def,
            &call("test", &["value"]),
            None,
            &NoTypes,
        )
        .unwrap();
        assert_eq!(p.indexed(), indexed);
        // The ids and the tests sort as they are written, so that the row of
        // `x` is its position in the order of the result.
        let rows = p.rows;
        let names_of: Vec<u32> = (0..p.x_rows)
            .map(|r| p.names.iter().position(|n| *n == v["test"][r]).unwrap() as u32)
            .collect();
        let groups_of: Vec<u32> = (0..p.x_rows)
            .map(|r| (v["id"][r].as_u64().unwrap() - 1) as u32)
            .collect();
        let (at, absent) = by_index(rows, p.names.len(), &names_of, &groups_of, false);
        assert_eq!(p.at(), at);
        assert_eq!(p.absent, absent);
        // The gather of the value column, a new column for each name, which
        // takes the positions of its name on the thread that gathers it.
        let value = Col::Doubles((0..p.x_rows).map(|r| r as f64).collect());
        let columns: Vec<GatherColumn<'_, Plain<'_>>> = (0..p.names.len())
            .map(|j| GatherColumn {
                from: &value,
                positions: GatherPositions::PivotName(&p, j),
                fill: Some(Fill::Value(FILL)),
            })
            .collect();
        for threads in [1, 4] {
            let mut host = Plain::default();
            let news = gather_with(&columns, &mut host, threads, 0).unwrap();
            for (j, new) in news.iter().enumerate() {
                assert_eq!(*new, expected(&value, &p.at_name(j), Some(FILL)));
            }
        }
        // A column of fewer cells than the rows of `x`: a name's positions
        // are checked on the thread that computes them.
        let short = Col::Doubles(vec![0.0; 2]);
        let columns: Vec<GatherColumn<'_, Plain<'_>>> = (0..p.names.len())
            .map(|j| GatherColumn {
                from: &short,
                positions: GatherPositions::PivotName(&p, j),
                fill: Some(Fill::Value(FILL)),
            })
            .collect();
        for threads in [1, 4] {
            let said = panic_of(|| {
                gather_with(&columns, &mut Plain::default(), threads, 0).unwrap();
            });
            assert!(said.contains("outside its 2 cells"), "{said}");
        }
    }
}

/// The need of a refused pivot, by part, and its refusal.
fn need_of_refusal(r: &PivotError) -> Need {
    match r {
        PivotError::Refused(
            PivotRefusal::Memory { memory, .. } | PivotRefusal::GroupingMemory { memory, .. },
        ) => match &**memory {
            crate::memory::MemoryRefusal::Over { need, .. } => need.clone(),
            other => panic!("{other:?}"),
        },
        other => panic!("{other:?}"),
    }
}

/// The need of the grouping of the pivot of the labs by `test` of `value`,
/// by `id`, from the refusal under a limit of one byte, which the grouping
/// refuses before the rows are grouped.
fn labs_need() -> u64 {
    let c = Pivot {
        memory_limit: MemoryLimit::Bytes(1),
        ..call("test", &["value"])
    };
    let r = run(&c).unwrap_err();
    assert!(matches!(
        r,
        PivotError::Refused(PivotRefusal::GroupingMemory { x_rows: 5, .. })
    ));
    let need = need_of_refusal(&r);
    let parts = need.fixed_parts();
    assert_eq!(parts.len(), 1);
    assert_eq!(parts[0].0, GROUPING);
    need.total()
}

/// The refusals of the pivot `at(limit)` of `v` as its limit rises from one
/// byte to the need of each refusal, until it runs, and the limit at which
/// it runs.
fn refusals_until_it_runs(
    def: &TableDef,
    v: &Value,
    at: impl Fn(u64) -> Pivot<'static>,
) -> (Vec<PivotRefusal>, u64) {
    let mut limit = 1;
    let mut refusals = Vec::new();
    loop {
        match pivot(Json::new(v), def, &at(limit), None, &NoTypes) {
            Ok(_) => return (refusals, limit),
            Err(e) => {
                let need = need_of_refusal(&e).total();
                assert!(need > limit, "{e:?} under {limit} B");
                limit = need;
                let PivotError::Refused(r) = e else {
                    unreachable!()
                };
                refusals.push(r);
            }
        }
    }
}

/// A table of 40 rows, each of its own id and its own test: a wide form of
/// 1600 cells, whose need after the grouping is above the grouping's with the
/// index of its groups.
fn diagonal() -> (TableDef, Value) {
    let def: TableDef = crate::ir::json::test_support::from_value(
        json!({
            "name": "T", "version": 1, "open": false,
            "columns": [
                {"name": "id", "type": {"kind": "integer"}},
                {"name": "test", "type": {"kind": "character"}},
                {"name": "value", "type": {"kind": "double"}},
            ],
        }),
        &crate::rules::NoLookup,
    )
    .unwrap();
    let v = json!({
        "$length": 40,
        "id": (1..=40).collect::<Vec<_>>(),
        "test": (0..40).map(|r| format!("t{r:02}")).collect::<Vec<_>>(),
        "value": (0..40).map(|r| r as f64).collect::<Vec<_>>(),
    });
    (def, v)
}

/// The refusal codes of the call, the dry run, the plan, and the traced call
/// of the pivot `c` of `v`.
fn codes_of(def: &TableDef, v: &Value, c: &Pivot<'_>) -> [String; 4] {
    let q = crate::name::QualifiedName::parse("t::Labs").unwrap();
    let info = PlanCall {
        x: &q,
        host: "r",
        lookup: &NoTypes,
        in_rust: &|_| false,
    };
    [
        pivot(Json::new(v), def, c, None, &NoTypes).err(),
        dry_run(
            Json::new(v),
            def,
            c,
            None,
            &NoTypes,
            &crate::problem::Neutral,
        )
        .err(),
        explain(Json::new(v), def, c, None, &info).err(),
        traced(Json::new(v), def, c, None, &info).result.err(),
    ]
    .map(|e| match e {
        Some(PivotError::Refused(r)) => r.code(),
        other => format!("{other:?}"),
    })
}

#[test]
fn the_index_of_the_groups_of_the_ids_is_admitted_beside_the_grouping() {
    let (def, v) = labs();
    let need = labs_need();
    // At the grouping's need, the direct index of the ids 1 to 3, one group
    // so far times 4 places of 4 bytes, is above the limit.
    let c = Pivot {
        memory_limit: MemoryLimit::Bytes(need),
        ..call("test", &["value"])
    };
    assert_eq!(
        codes_of(&def, &v, &c),
        ["pivot_memory"; 4].map(String::from)
    );
    let Err(PivotError::Refused(r)) = run(&c) else {
        panic!()
    };
    assert!(matches!(r, PivotRefusal::GroupingMemory { x_rows: 5, .. }));
    let d = crate::diagnostic::Diagnostic::refusal(&r, &RSyntax);
    assert_eq!(
        d.headline,
        "The pivot needs about 196 B of memory, more than the 180 B that the setting \"memory_limit\" admits."
    );
    let received = d.received.as_ref().and_then(|r| r.text.clone()).unwrap();
    assert_eq!(
        received,
        "about 196 B: 180 B for the grouping of the rows and 16 B for the index of the groups; the 5 rows of `x`"
    );
}

#[test]
fn a_need_of_the_grouping_above_the_limit_is_refused_before_the_rows_are_grouped() {
    let (def, v) = labs();
    let need = labs_need();
    // 5 rows: the groups of `id` held, 4 bytes a row, beside the grouping of
    // the texts of `test`, 8 + 12 + 12 bytes a row.
    assert_eq!(need, 5 * (4 + 32));
    let c = Pivot {
        memory_limit: MemoryLimit::Bytes(need - 1),
        ..call("test", &["value"])
    };
    assert_eq!(
        codes_of(&def, &v, &c),
        ["pivot_memory"; 4].map(String::from)
    );
    let Err(PivotError::Refused(r)) = run(&c) else {
        panic!()
    };
    let d = crate::diagnostic::Diagnostic::refusal(&r, &RSyntax);
    assert_eq!(
        d.headline,
        "The pivot needs about 180 B of memory, more than the 179 B that the setting \"memory_limit\" admits."
    );
    let received = d.received.as_ref().and_then(|r| r.text.clone()).unwrap();
    assert_eq!(
        received,
        "about 180 B: 180 B for the grouping of the rows; the 5 rows of `x`"
    );
    let words: Vec<&str> = d.suggestions.iter().map(|s| s.gloss.as_str()).collect();
    assert_eq!(
        words[..2],
        [
            "keep the long form, which holds the same values in 5 rows",
            "group by fewer id columns with `by`"
        ]
    );
    assert!(words[2].starts_with("raise the setting \"memory_limit\""));
}

#[test]
fn a_need_above_the_limit_after_the_grouping_is_refused_by_the_call_its_dry_run_and_its_plan() {
    let (def, v) = diagonal();
    let at = |limit: u64| Pivot {
        memory_limit: MemoryLimit::Bytes(limit),
        ..call("test", &["value"])
    };
    let run = |c: &Pivot<'_>| pivot(Json::new(&v), &def, c, None, &NoTypes);
    // The grouping's need, then the index of the groups of the ids and of
    // the names, then the rest of the call.
    let (refusals, need) = refusals_until_it_runs(&def, &v, at);
    let grouping = refusals
        .iter()
        .take_while(|r| matches!(r, PivotRefusal::GroupingMemory { .. }))
        .count();
    assert!(grouping > 1, "{refusals:?}");
    assert!(
        matches!(
            refusals[grouping..],
            [PivotRefusal::Memory { cells: 1600, .. }]
        ),
        "{refusals:#?}"
    );
    assert_eq!(
        codes_of(&def, &v, &at(need - 1)),
        ["pivot_memory"; 4].map(String::from)
    );
    let Err(PivotError::Refused(r)) = run(&at(need - 1)) else {
        panic!()
    };
    let d = crate::diagnostic::Diagnostic::refusal(&r, &RSyntax);
    assert!(
        d.headline.starts_with("The pivot needs about ")
            && d.headline
                .ends_with("that the setting \"memory_limit\" admits."),
        "{}",
        d.headline
    );
    let received = d.received.as_ref().and_then(|r| r.text.clone()).unwrap();
    assert!(
        received.contains("for the new columns")
            && received.ends_with("; 1,600 cells, 40 rows by 40 new columns"),
        "{received}"
    );
    let words: Vec<&str> = d.suggestions.iter().map(|s| s.gloss.as_str()).collect();
    assert_eq!(
        words[0],
        "keep the long form, which holds the same values in 40 rows"
    );
    assert_eq!(words[1], "pivot fewer names: `test` holds 40 values");
    assert_eq!(words[2], "group by fewer id columns with `by`");
    assert!(words[3].starts_with("raise the setting \"memory_limit\""));
    // At the need, the call runs with the facts of the message of the larger
    // need of the two steps.
    let share = run(&at(need)).unwrap().memory.unwrap();
    assert_eq!(share.need.total(), need);
}

#[test]
fn a_need_above_half_the_limit_runs_with_the_facts_of_its_message() {
    let (def, v) = labs();
    let pivot_at = |limit: u64| Pivot {
        memory_limit: MemoryLimit::Bytes(limit),
        ..call("test", &["value"])
    };
    let (refusals, need) = refusals_until_it_runs(&def, &v, pivot_at);
    // The grouping's need with the index of its groups is the larger of the
    // labs' two steps.
    assert!(
        refusals
            .iter()
            .all(|r| matches!(r, PivotRefusal::GroupingMemory { .. })),
        "{refusals:?}"
    );
    let at = |limit: u64| run(&pivot_at(limit)).unwrap().memory;
    let share = at(need).expect("a need of the whole limit");
    assert_eq!(share.function, "R8::pivot");
    assert_eq!(share.need.total(), need);
    assert!(at(2 * need - 1).is_some());
    assert!(at(2 * need).is_none());
    let unlimited = run(&Pivot {
        memory_limit: MemoryLimit::Unlimited,
        ..call("test", &["value"])
    });
    assert!(unlimited.unwrap().memory.is_none());
    // Below the floor, the built-in limit reads nothing and runs.
    assert!(run(&call("test", &["value"])).unwrap().memory.is_none());
}

#[test]
fn the_states_of_the_aggregates_follow_their_calls_and_the_threads_of_the_kernel() {
    let mean: Logic = serde_json::from_value(json!({"mean": [{"val": ["value"]}]})).unwrap();
    let n: Logic = serde_json::from_value(json!({"n": []})).unwrap();
    let ratio: Logic = serde_json::from_value(
        json!({"/": [{"max": [{"val": ["value"]}]}, {"median": [{"val": ["value"]}]}]}),
    )
    .unwrap();
    // One cell a row of `x`: one thread of the kernel.
    assert_eq!(state_bytes(&[&mean], 1_000_000, 1_000_000, 4), (80, 0));
    assert_eq!(state_bytes(&[&mean, &n], 1_000_000, 1_000_000, 4), (88, 0));
    assert_eq!(
        state_bytes(&[&ratio], 1_000_000, 1_000_000, 4),
        (8 + 16 + 12, 4)
    );
    // Few cells: each thread of the kernel keeps the states of every cell.
    let threads = crate::rules::parallel::kernel_threads(1_000_000, 10, 4) as u64;
    assert!(threads > 1);
    assert_eq!(state_bytes(&[&mean], 1_000_000, 10, 4), (80 * threads, 0));
}

#[test]
fn the_need_counts_the_result_and_a_placement_proportional_to_the_rows_of_x() {
    let facts = |names: u64| NeedFacts {
        x_rows: 2_000_000,
        rows: 1_000_000,
        names,
        value_width: 8,
        id_width: 4,
        aggregates: false,
        threads: 4,
        cell_states: 0,
        row_states: 0,
    };
    let wide = need_of(&facts(5_000));
    let part = |n: &Need, name: &str| {
        let parts = n.fixed_parts();
        parts.iter().find(|(p, _)| *p == name).unwrap().1
    };
    assert_eq!(part(&wide, "the new columns"), 1_000_000 * 5_000 * 8);
    assert_eq!(part(&wide, "the id columns"), 1_000_000 * 8);
    // The placement is the smaller of its two forms: the index of every cell
    // of a few names, and the rows by name, which grow with the names only by
    // their starts.
    let narrow = need_of(&facts(5));
    let (index, by_name) = placement_bytes(&facts(5));
    assert!(index < by_name);
    assert_eq!(part(&narrow, PLACEMENT), index);
    let (index, by_name) = placement_bytes(&facts(5_000));
    assert!(by_name < index);
    assert_eq!(part(&wide, PLACEMENT), by_name);
    assert_eq!(by_name - placement_bytes(&facts(5)).1, (5_000 - 5) * 4);
    assert!(part(&wide, PLACEMENT) < 2_000_000 * 40);
    let refusal = PivotRefusal::Memory {
        memory: Box::new(crate::memory::MemoryRefusal::Over {
            need: wide,
            limit: crate::memory::Limit::Setting(1 << 30),
        }),
        cells: 5_000_000_000,
        rows: 1_000_000,
        columns: 5_000,
        x_rows: 2_000_000,
        names: 5_000,
        names_from: "test".into(),
    };
    let received = refusal.received(&RSyntax).text.unwrap();
    assert!(
        received.ends_with("; 5,000,000,000 cells, 1,000,000 rows by 5,000 new columns, of which the 2,000,000 rows of `x` fill at most 0.040%"),
        "{received}"
    );
}

#[test]
fn more_rows_of_x_than_a_column_holds_are_refused() {
    let r = PivotRefusal::Rows { rows: 1 << 31 };
    assert_eq!(r.code(), "pivot_rows");
    assert_eq!(
        r.headline(&RSyntax),
        "`x` must have at most 2,147,483,647 rows, not 2,147,483,648."
    );
    assert_eq!(r.expected(&RSyntax), "at most 2,147,483,647 rows");
}
