//! The pivot's tests over tables of the JSON host.

use serde_json::{Value, json};

use super::*;
use crate::access::Json;
use crate::diagnostic::Refusal;
use crate::problem::r::RSyntax;

/// A lookup that holds no type.
struct NoTypes;

impl TypeLookup for NoTypes {
    fn find(&self, _: &crate::name::QualifiedName) -> Option<&crate::ir::TypeDef> {
        None
    }
}

/// A table of lab results in the long form: a patient, a test, a value of a
/// unit, a required score, a test of a closed factor, a day, and two rules.
fn labs() -> (TableDef, Value) {
    let def: TableDef = serde_json::from_value(json!({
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
            {"id": "ID", "invariant": {">=": [{"var": "id"}, 1]}},
            {"id": "VALUE", "invariant": {">=": [{"var": "value"}, 0]}},
        ],
    }))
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
fn call<'c>(names_from: &'c str, values: &'c [&'c str]) -> Pivot<'c> {
    Pivot {
        names_from,
        values_from: Some(values),
        aggregates: None,
        by: Some(&["id"]),
        separator: "_",
        max_columns: MAX_COLUMNS,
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
            .starts_with("  `hba1c` of `score`: double [0, Inf) to "),
        "{:?}",
        d.detail
    );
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
        let mut d = serde_json::to_value(&def).unwrap();
        d["columns"][1]["type"] = json!({"kind": "option", "inner": {"kind": "character"}});
        serde_json::from_value(d).unwrap()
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
    assert_eq!(p.at, [0, 1, 2, 3, 4]);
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
    let mut d = serde_json::to_value(&def).unwrap();
    d["columns"][3]["name"] = json!("value_a");
    let def_a: TableDef = serde_json::from_value(d).unwrap();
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
    let mean = serde_json::from_value(json!({"mean": {"var": "score"}})).unwrap();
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
    assert_eq!(p.at, [0, 1]);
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
        Some("optional double [0, Inf)")
    );
    assert_eq!(d.columns[7].ty_to.as_deref(), Some("double [0, Inf)"));
    assert_eq!(
        d.rules.iter().map(|r| r.kept).collect::<Vec<_>>(),
        [true, false]
    );
}

#[test]
fn the_typed_functions_of_an_expression_are_named_once_in_the_order_of_their_calls() {
    let e: crate::ir::Logic = serde_json::from_value(json!({"+": [
        {"call": ["t::spread", "v", {"var": "value"}]},
        {"call": ["t::other", "v", {"call": ["t::spread", "v", {"var": "score"}]}]},
        {"var": "id"},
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
    let total = serde_json::from_value(json!({"sum": {"var": "score"}})).unwrap();
    let most = serde_json::from_value(json!({"max": {"var": "score"}})).unwrap();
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
        .map(|(k, _)| notation(p.meta.stored_type(k + 1).expect("a stored type")))
        .collect();
    assert_eq!(
        types,
        [
            "integer [0, Inf)",
            "integer [0, Inf)",
            "double [0, Inf)",
            "double [0, Inf)",
            "optional double [0, Inf)",
            "double [0, Inf)",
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
            why: "a list".into(),
        },
        PivotRefusal::TableUnread {
            why: "a list".into(),
        },
        PivotRefusal::NamesType {
            name: "value".into(),
            ty: "double".into(),
            kind: Some(ColumnKind::Double),
        },
        PivotRefusal::NamesMissing {
            name: "test".into(),
            count: 1,
            rows: 5,
        },
        PivotRefusal::ValueType {
            name: "j".into(),
            ty: "R8::json()".into(),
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
        },
        PivotRefusal::Name {
            name: "id".into(),
            value: None,
            label: "id".into(),
            why: NameProblem::InBy,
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
            ty: "double".into(),
            why: "a text".into(),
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
