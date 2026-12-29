use std::sync::Arc;

use serde_json::{Value, json};

use super::super::test_support::{made, snapshot};
use super::super::{ColumnNames, FactorColumn, LogicalColumn};
use super::*;
use crate::access::{Access, ColumnFacts};
use crate::compiled::Snapshot;
use crate::ir::json::test_support::from_value;
use crate::ir::{FieldType, TableDef};
use crate::memory::MemoryLimit;
use crate::metadata::TableMetadata;
use crate::problem::R8Syntax;
use crate::rules::NoLookup;
use crate::table::facts::Fact;

fn doubles(x: &[f64]) -> OwnedColumn {
    OwnedColumn::Double(x.to_vec().into())
}

fn integers(x: &[i32]) -> OwnedColumn {
    OwnedColumn::Integer(x.to_vec().into())
}

/// The type `t::Doses`, open where `open`: `low` below `high`, doubles, `low` in
/// "mg", and the integers `n`.
fn doses(open: bool) -> Snapshot {
    let double = json!({"kind": "double"});
    let def: TableDef = from_value(
        json!({
            "name": "Doses", "version": 1, "open": open,
            "columns": [
                {"name": "low", "type": double, "unit": "mg"},
                {"name": "high", "type": double},
                {"name": "n", "type": {"kind": "integer"}},
            ],
            "rules": [
                {"id": "positive", "invariant": {">": [{"val": ["n"]}, 0]}},
                {"id": "ordered", "invariant": {"<": [{"val": ["low"]}, {"val": ["high"]}]}},
            ],
        }),
        &NoLookup,
    )
    .unwrap();
    snapshot([def])
}

/// A table of the type `ty` of three rows of [`doses()`], with the metadata
/// `meta`.
fn table(ty: &str, docs: &Snapshot, meta: TableMetadata) -> Table {
    let names = Arc::new(ColumnNames::from_iter(["low", "high", "n"]));
    let columns = vec![
        doubles(&[1.0, 2.0, 3.0]),
        doubles(&[4.0, 5.0, 6.0]),
        integers(&[1, 1, 2]),
    ];
    made(ty, docs, 3, names, columns, Arc::new(meta)).unwrap()
}

fn expr(v: Value) -> Logic {
    Logic::from_value(&v).unwrap()
}

fn values<'a>(column: &'a str, values: Values<'a>) -> Assignment<'a> {
    let ty = None;
    Assignment { column, values, ty }
}

/// The settings of a call on one thread that admit `limit` bytes.
fn admitting(limit: u64) -> Settings {
    Settings {
        memory_limit: MemoryLimit::Bytes(limit),
        threads: 1,
        ..Settings::default()
    }
}

/// The code and the path of each problem of `e`.
fn problems(e: Error) -> Vec<(&'static str, String)> {
    match e.into() {
        TableError::Invalid(e) => e.into_iter().map(|e| (e.code, e.path)).collect(),
        other => panic!("{other:?}"),
    }
}

/// An expression adds a column in its unit and replaces another, and cells given
/// add a factor; the columns that the call leaves are shared. The limit of the
/// memory covers no computed column.
#[test]
fn the_columns_are_computed_and_given_in_one_call() {
    let docs = doses(true);
    let x = table("t::Doses", &docs, TableMetadata::empty(3));
    let sum = expr(json!({"+": [{"val": ["low"]}, {"val": ["low"]}]}));
    let scaled = expr(json!({"+": [{"*": [{"val": ["high"]}, 2.0]}, 1.0]}));
    let levels = ["a", "b"].map(Box::from).into();
    let arm = FactorColumn::new(vec![1, 2, 1].into(), levels, false).unwrap();
    let arm = OwnedColumn::Factor(arm);
    let call = [
        values("sum", Values::Expr(&sum)),
        values("arm", Values::Cells(&arm)),
        values("high", Values::Expr(&scaled)),
    ];
    let (y, notes) = x.assign(&call, &[], &admitting(1)).unwrap();
    assert_eq!(notes, Notes::default());
    let names: Vec<&str> = y.names().iter().collect();
    assert_eq!(names, ["low", "high", "n", "sum", "arm"]);
    assert_eq!(y.columns()[1], doubles(&[9.0, 11.0, 13.0]));
    assert_eq!(y.columns()[3..], [doubles(&[2.0, 4.0, 6.0]), arm]);
    let unit = |i: usize| y.metadata().facts(i).and_then(|f| f.unit.as_deref());
    assert_eq!((unit(1), unit(3)), (None, Some("mg")));
    assert_eq!(y.type_name(), x.type_name());
    let start = |x: &Table| x.columns()[2].i32_slice().unwrap().as_ptr();
    assert_eq!(start(&x), start(&y));
}

/// The rules that read a changed column are checked, those of the type and those
/// of the table, each problem with the rule's place among them all.
#[test]
fn the_rules_that_read_a_changed_column_are_checked() {
    let docs = doses(false);
    let own = serde_json::from_value(json!({"invariant": {"<": [{"val": ["high"]}, 7]}}));
    let meta = TableMetadata::empty(3).with_rules(vec![own.unwrap()]);
    let x = table("t::Doses", &docs, meta);
    let assigned = |cells: &[f64]| {
        let cells = doubles(cells);
        let call = [values("high", Values::Cells(&cells))];
        x.assign(&call, &[], &Settings::default())
    };
    assert!(assigned(&[2.0, 3.0, 4.0]).is_ok());
    let places = |cells: &[f64]| -> Vec<_> {
        match assigned(cells).map_err(TableError::from) {
            Err(TableError::Invalid(e)) => e.iter().map(|e| (e.code, e.rule_index)).collect(),
            other => panic!("{other:?}"),
        }
    };
    let violated = |i: usize| ("rule_violation", Some(i));
    assert_eq!(places(&[2.0, 1.0, 4.0]), [violated(1)]);
    // The own rules are read where the rules of the type hold.
    assert_eq!(places(&[2.0, 3.0, 8.0]), [violated(2)]);
}

/// Whole doubles for a column of integers are stored as integers, which the notes
/// state, unless the call states the type.
#[test]
fn a_change_of_storage_is_noted_where_no_type_is_stated() {
    let docs = doses(true);
    let x = table("t::Doses", &docs, TableMetadata::empty(3));
    let (cells, integer) = (
        doubles(&[7.0, 8.0, 9.0]),
        FieldType::Integer(Default::default()),
    );
    let stated = |column, ty| Assignment {
        ty,
        ..values(column, Values::Cells(&cells))
    };
    let call = [stated("n", None), stated("m", Some(&integer))];
    let settings = Settings::default();
    let (y, notes) = x.assign(&call, &[], &settings).unwrap();
    assert_eq!(y.columns()[2], integers(&[7, 8, 9]));
    assert_eq!(y.columns()[3], integers(&[7, 8, 9]));
    let changes = notes.changes.iter().map(|c| (c.code, &*c.path));
    assert_eq!(changes.collect::<Vec<_>>(), [("stored_as_integer", "/n")]);
    // A type stated for a declared column is its declaration.
    let double = FieldType::Double(Default::default());
    let refused = x.assign(&[stated("n", Some(&double))], &[], &settings);
    let found = problems(refused.unwrap_err());
    assert_eq!(found, [("calc_type_declared", "/n".to_string())]);
}

/// Each refusal before the cells are stored, by its code.
#[test]
fn what_an_assignment_refuses() {
    let docs = doses(false);
    let x = table("t::Doses", &docs, TableMetadata::empty(3));
    let assigned = |column: &str, v: Value| {
        let e = expr(v);
        let call = [values(column, Values::Expr(&e))];
        let made = x.assign(&call, &[], &Settings::default());
        made.map(|_| ()).unwrap_err()
    };
    let low = || json!({"val": ["low"]});
    let codes = [
        assigned("low", json!({"+": [{"val": ["absent"]}, 1]})),
        assigned("n", low()),
        assigned("other", low()),
    ]
    .map(|e| e.code().to_string());
    assert_eq!(codes[0], "expression_problems");
    assert_eq!(codes[1..], ["value_problems", "value_problems"]);
    assert_eq!(
        problems(assigned("n", low())),
        [("column_type_changed", "/n".to_string())]
    );
    assert_eq!(
        problems(assigned("other", low())),
        [("unknown_column", "/other".to_string())]
    );
}

/// A computed column whose unit is known and differs from the declared one is
/// refused.
#[test]
fn a_computed_column_keeps_the_declared_unit() {
    let docs = doses(true);
    let mut columns = table("t::Doses", &docs, TableMetadata::empty(3))
        .columns()
        .to_vec();
    columns.push(doubles(&[1.0, 1.0, 1.0]));
    let mut meta = TableMetadata::builder(4);
    (0..3).for_each(|_| meta.push(None, ColumnFacts::default()));
    let facts = ColumnFacts {
        unit: Some("kg".into()),
        ..Default::default()
    };
    meta.push(None, facts);
    let (names, meta) = (["low", "high", "n", "kg"], Arc::new(meta.finish()));
    let names = Arc::new(ColumnNames::from_iter(names));
    let x = made("t::Doses", &docs, 3, names, columns, meta).unwrap();
    let e = expr(json!({"val": ["kg"]}));
    let call = [values("low", Values::Expr(&e))];
    let refused = x.assign(&call, &[], &Settings::default());
    assert_eq!(refused.unwrap_err().code(), "unit_differs");
    // A replaced column loses its facts, which the notes state.
    let cells = doubles(&[2.0, 2.0, 2.0]);
    let call = [values("kg", Values::Cells(&cells))];
    let (_, notes) = x.assign(&call, &[], &Settings::default()).unwrap();
    let lost: Vec<&str> = (notes.facts_dropped.columns.iter())
        .map(|c| &*c.column)
        .collect();
    assert_eq!(lost, ["kg"]);
}

/// An aggregate is over the row's group, whose grouping alone the limit of the
/// memory covers.
#[test]
fn an_aggregate_is_over_the_group_of_the_row() {
    let docs = doses(true);
    let x = table("t::Doses", &docs, TableMetadata::empty(3));
    let e = expr(json!({"sum": [{"val": ["high"]}]}));
    let call = [values("total", Values::Expr(&e))];
    let assigned = |by: &[&str], bytes| {
        let made = x.assign(&call, by, &admitting(bytes));
        made.map(|(y, notes)| (y.columns()[3].clone(), notes.memory_share.is_some()))
    };
    let whole = assigned(&[], 1).unwrap();
    assert_eq!(whole, (doubles(&[15.0; 3]), false));
    let grouped = assigned(&["n"], 1 << 20).unwrap();
    assert_eq!(grouped, (doubles(&[9.0, 9.0, 6.0]), false));
    let refused = assigned(&["n"], 1).unwrap_err();
    assert_eq!(refused.code(), "set_memory");
}

/// A given column has a cell for each row of a table that keeps a column; the
/// cells of every column of a table give it their number of rows.
#[test]
fn the_rows_are_those_of_the_columns_that_stay() {
    let docs = doses(false);
    let x = table("t::Doses", &docs, TableMetadata::empty(3));
    let (low, high, n) = (doubles(&[1.0]), doubles(&[2.0]), integers(&[3]));
    let settings = Settings::default();
    let all = [("low", &low), ("high", &high), ("n", &n)].map(|(k, c)| values(k, Values::Cells(c)));
    let (y, _) = x.assign(&all, &[], &settings).unwrap();
    assert_eq!(
        (y.rows(), y.columns()),
        (1, &[low.clone(), high.clone(), n.clone()][..])
    );
}

/// A given column of another length than the table is refused before a rule reads
/// a row, one cell included; where every column is replaced, the first column of
/// the result gives the length, in any order of the assignments.
#[test]
fn a_column_of_another_length_is_refused() {
    let docs = doses(true);
    let x = table("t::Doses", &docs, TableMetadata::empty(3));
    let refused = |columns: &[(&str, &OwnedColumn)]| {
        let call: Vec<_> = (columns.iter())
            .map(|&(k, c)| values(k, Values::Cells(c)))
            .collect();
        let made = x.assign(&call, &[], &Settings::default());
        problems(made.unwrap_err())
    };
    let length = |path: &str| ("column_length", path.to_string());
    let (one, two, four) = (
        doubles(&[1.0]),
        doubles(&[1.0, 2.0]),
        doubles(&[1.0, 2.0, 3.0, 4.0]),
    );
    // `low` is read by the rule `ordered`, and `new` by none.
    for cells in [&one, &two, &four] {
        assert_eq!(refused(&[("low", cells)]), [length("/low")]);
        assert_eq!(refused(&[("new", cells)]), [length("/new")]);
    }
    let n = integers(&[1, 1]);
    let all = [("low", &two), ("high", &one), ("n", &n)];
    assert_eq!(refused(&all), [length("/high")]);
    let reversed = [all[1], all[2], all[0]];
    assert_eq!(refused(&reversed), [length("/high")]);
}

/// The cells of a computed or a given column of no stated type are within the
/// limits of their kind.
#[test]
fn a_cell_beyond_its_kind_is_refused() {
    let docs = doses(true);
    let x = table("t::Doses", &docs, TableMetadata::empty(3));
    let texts = OwnedColumn::Character([Some("a"), Some("b\0"), None].into_iter().collect());
    let dates = OwnedColumn::Date(vec![0, i32::MAX, 0].into());
    let assigned = |cells: &OwnedColumn| {
        let call = [values("new", Values::Cells(cells))];
        let made = x.assign(&call, &[], &Settings::default());
        problems(made.unwrap_err())
    };
    assert_eq!(assigned(&texts), [("nul_character", "/new/1".to_string())]);
    assert_eq!(assigned(&dates), [("invalid_date", "/new/1".to_string())]);
}

/// Missing logicals are the missing cells of a declared column of any kind, and are
/// refused where its type takes none.
#[test]
fn missing_logicals_take_the_kind_of_their_column() {
    let option = |of: Value| json!({"kind": "option", "inner": of});
    let kinds = [
        ("integer", option(json!({"kind": "integer"}))),
        ("double", option(json!({"kind": "double"}))),
        ("character", option(json!({"kind": "character"}))),
        ("date", option(json!({"kind": "date"}))),
        (
            "posixct",
            option(json!({"kind": "posixct", "zone": "Europe/Athens"})),
        ),
        ("civil", option(json!({"kind": "civil_datetime"}))),
        (
            "factor",
            json!({"kind": "factor", "levels": ["a", "b"], "missing": true}),
        ),
    ];
    let columns = kinds
        .each_ref()
        .map(|(name, ty)| json!({"name": name, "type": ty, "required": false}));
    let def = json!({"name": "Every", "version": 1, "open": true, "columns": columns});
    let docs = snapshot([from_value(def, &NoLookup).unwrap()]);
    let names = Arc::new(ColumnNames::from_iter(["n"]));
    let meta = Arc::new(TableMetadata::empty(1));
    let x = made("t::Every", &docs, 2, names, vec![integers(&[1, 2])], meta).unwrap();
    let missing = crate::table::owned::LogicalColumn::new(vec![i32::MIN; 2].into()).unwrap();
    let missing = OwnedColumn::Logical(missing);
    let call = kinds
        .each_ref()
        .map(|(name, _)| values(name, Values::Cells(&missing)));
    let (y, notes) = x.assign(&call, &[], &Settings::default()).unwrap();
    assert_eq!(notes, Notes::default());
    for (i, (name, _)) in kinds.iter().enumerate() {
        assert_eq!(y.names().get(i), *name);
        let cells = OwnedView::new(&y).member(name);
        assert!((0..2).all(|i| cells.item(i).is_absent()), "{name}");
        assert_ne!(y.columns()[i].kind(), ColumnKind::Logical);
    }
    let docs = doses(true);
    let x = table("t::Doses", &docs, TableMetadata::empty(3));
    let three = crate::table::owned::LogicalColumn::new(vec![i32::MIN; 3].into()).unwrap();
    let three = OwnedColumn::Logical(three);
    let refused = x.assign(
        &[values("low", Values::Cells(&three))],
        &[],
        &Settings::default(),
    );
    let refused = problems(refused.unwrap_err());
    assert_eq!(refused[0], ("missing_value", "/low/0".to_string()));
}

/// An expression with an `each()` gives a column for each column of its selection,
/// in its place among the columns of the call, over the groups of the call.
#[test]
fn an_each_gives_a_column_for_each_column_that_it_selects() {
    let docs = doses(true);
    let x = table("t::Doses", &docs, TableMetadata::empty(3));
    let each = json!({"each": ["names", ["low", "high"]]});
    let top = expr(json!({"max": [each]}));
    let cells = doubles(&[1.0, 2.0, 3.0]);
    let call = [
        values("top", Values::Expr(&top)),
        values("w", Values::Cells(&cells)),
    ];
    let (y, _) = x.assign(&call, &[], &Settings::default()).unwrap();
    let names: Vec<&str> = y.names().iter().collect();
    assert_eq!(names, ["low", "high", "n", "low_top", "high_top", "w"]);
    let OwnedColumn::Double(low) = &x.columns()[0] else {
        panic!("a column of doubles")
    };
    let most = low.iter().copied().fold(f64::MIN, f64::max);
    assert_eq!(y.columns()[3], doubles(&[most; 3]));
    assert_eq!(y.columns()[5], cells);
    // A column that the table lacks is refused.
    let gone = expr(json!({"max": [{"each": ["names", ["gone"]]}]}));
    let refused = x.assign(
        &[values("top", Values::Expr(&gone))],
        &[],
        &Settings::default(),
    );
    assert_eq!(refused.unwrap_err().code(), "expression_problems");
}

/// Each column takes the place, the values, and the stated type of its own
/// assignment, among expressions with an `each()`, plain ones, and cells.
#[test]
fn an_each_leaves_the_other_columns_of_the_call_their_own() {
    let docs = doses(true);
    let x = table("t::Doses", &docs, TableMetadata::empty(3));
    let top = expr(json!({"max": [{"each": ["names", ["low", "high"]]}]}));
    let twice = expr(json!({"*": [{"val": ["low"]}, 2.0]}));
    let cells = doubles(&[1.0, 2.0, 3.0]);
    let integer = FieldType::Integer(Default::default());
    let call = [
        Assignment {
            ty: Some(&integer),
            ..values("top", Values::Expr(&top))
        },
        values("twice", Values::Expr(&twice)),
        values("w", Values::Cells(&cells)),
    ];
    let (y, _) = x.assign(&call, &[], &Settings::default()).unwrap();
    let names: Vec<&str> = y.names().iter().skip(3).collect();
    assert_eq!(names, ["low_top", "high_top", "twice", "w"]);
    assert_eq!(y.columns()[3], integers(&[3; 3]));
    assert_eq!(y.columns()[4], integers(&[6; 3]));
    assert_eq!(y.columns()[5], doubles(&[2.0, 4.0, 6.0]));
    assert_eq!(y.columns()[6], cells);
}

/// An `each()` that selects no column is refused, and the table is not returned
/// unchanged.
#[test]
fn an_each_of_no_column_is_refused() {
    let docs = doses(true);
    let x = table("t::Doses", &docs, TableMetadata::empty(3));
    let none = expr(json!({"max": [{"each": ["starts_with", ["z"]]}]}));
    let refused = x.assign(
        &[values("top", Values::Expr(&none))],
        &[],
        &Settings::default(),
    );
    let refused = refused.unwrap_err();
    assert_eq!(refused.code(), "expression_problems");
    let text = format!("{refused:#}");
    assert!(
        text.contains("must select one or more columns whose names start with \"z\""),
        "{text}"
    );
}

/// The statement of the fact `fact` of `column`.
fn states(column: &str, fact: Fact, text: Option<&str>) -> Statement {
    Statement {
        column: column.to_string(),
        fact,
        text: text.map(str::to_string),
    }
}

/// The facts of the column `name` of `x`.
fn facts_of(x: &Table, name: &str) -> ColumnFacts {
    let i = x.names().find(name).first().expect("a column");
    x.metadata().facts(i).cloned().unwrap_or_default()
}

/// A raven of the doubles `crp`, in "mg/L", and the texts `raw`, those of `crp`.
fn labs() -> Table {
    let names = Arc::new(ColumnNames::from_iter(["crp", "raw"]));
    let raw = ["4", "12"].into_iter().map(Some).collect();
    let columns = vec![doubles(&[4.0, 12.0]), OwnedColumn::Character(raw)];
    let labs = Table::new(2, names, columns, Arc::new(TableMetadata::empty(2))).unwrap();
    let stated = [
        states("crp", Fact::Unit, Some("mg/L")),
        states("raw", Fact::Of, Some("crp")),
    ];
    let made = labs.assign_with_facts(&[], &stated, &[], &Settings::default());
    made.unwrap().0
}

/// Facts are stated of columns that the table has, without a cell copied, and of
/// columns that the call adds, an `each()` among them; a statement without a text
/// removes a fact, which no note lists.
#[test]
fn a_call_states_the_facts_of_columns() {
    let labs = labs();
    assert_eq!(facts_of(&labs, "crp").unit.as_deref(), Some("mg/L"));
    assert_eq!(facts_of(&labs, "raw").of.as_deref(), Some("crp"));

    let settings = Settings::default();
    let stated = [
        states("crp", Fact::Unit, None),
        states("crp", Fact::Description, Some("C-reactive protein")),
    ];
    let (made, notes) = labs
        .assign_with_facts(&[], &stated, &[], &settings)
        .unwrap();
    assert_eq!(facts_of(&made, "crp").unit, None);
    let description = facts_of(&made, "crp").description;
    assert_eq!(description.as_deref(), Some("C-reactive protein"));
    assert_eq!(facts_of(&made, "raw"), facts_of(&labs, "raw"));
    assert!(notes.facts_dropped.is_empty());
    let (OwnedColumn::Double(a), OwnedColumn::Double(b)) = (&labs.columns()[0], &made.columns()[0])
    else {
        panic!("doubles")
    };
    assert!(std::ptr::eq(a.as_ptr(), b.as_ptr()));

    // A column that the call computes takes the unit stated in its own unit alone.
    let double = expr(json!({"+": [{"val": ["crp"]}, {"val": ["crp"]}]}));
    let added = [values("twice", Values::Expr(&double))];
    let stated = [states("twice", Fact::Description, Some("twice the CRP"))];
    let (made, _) = labs
        .assign_with_facts(&added, &stated, &[], &settings)
        .unwrap();
    let twice = facts_of(&made, "twice");
    assert_eq!(twice.unit.as_deref(), Some("mg/L"));
    assert_eq!(twice.description.as_deref(), Some("twice the CRP"));

    // A call without a statement is `assign()`.
    let (a, _) = labs.assign(&added, &[], &settings).unwrap();
    let (b, _) = labs.assign_with_facts(&added, &[], &[], &settings).unwrap();
    assert_eq!(a.metadata(), b.metadata());
}

/// A held column that a call converts to a type keeps its facts, beside those that the
/// call states.
#[test]
fn a_conversion_of_a_held_column_keeps_its_facts() {
    let (labs, settings) = (labs(), Settings::default());
    let stated = [
        states("crp", Fact::Unit, Some("mg/L")),
        states("crp", Fact::Description, Some("C-reactive protein")),
    ];
    let (labs, _) = labs
        .assign_with_facts(&[], &stated, &[], &settings)
        .expect("the facts");
    let ty = FieldType::Double(Default::default());
    let convert = |column| Assignment {
        column,
        values: Values::Held,
        ty: Some(&ty),
    };
    let unit = [states("crp", Fact::Unit, Some("g/L"))];
    for (stated, unit) in [(&[][..], "mg/L"), (&unit, "g/L")] {
        let (made, notes) = labs
            .assign_with_facts(&[convert("crp")], stated, &[], &settings)
            .expect("a conversion");
        let at = made.names().find("crp").first().expect("the column");
        let facts = made.metadata().facts(at).expect("facts");
        assert_eq!(facts.unit.as_deref(), Some(unit));
        assert_eq!(facts.description.as_deref(), Some("C-reactive protein"));
        assert_eq!(made.columns()[at], labs.columns()[at]);
        assert!(notes.facts_dropped.is_empty());
    }
    let refused = labs.assign(&[convert("cpr")], &[], &settings);
    assert_eq!(refused.expect_err("a refusal").code(), "unknown_column");
}

/// Each refusal of a statement comes before a cell is computed.
#[test]
fn a_statement_that_does_not_hold_is_refused() {
    let labs = labs();
    let settings = Settings::default();
    let double = expr(json!({"+": [{"val": ["crp"]}, {"val": ["crp"]}]}));
    let added = [values("twice", Values::Expr(&double))];
    for (columns, stated, code) in [
        (
            &[][..],
            states("cpr", Fact::Unit, Some("mg/L")),
            "unknown_column",
        ),
        (
            &added,
            states("twice", Fact::Unit, Some("g/L")),
            "unit_differs",
        ),
        (&added, states("twice", Fact::Of, Some("crp")), "column_of"),
        (&[], states("raw", Fact::Of, Some("cpr")), "column_of"),
    ] {
        let made = labs.assign_with_facts(columns, std::slice::from_ref(&stated), &[], &settings);
        assert_eq!(made.expect_err("a refusal").code(), code, "{stated:?}");
    }
    let docs = doses(true);
    let x = table("t::Doses", &docs, TableMetadata::empty(3));
    let stated = [states("low", Fact::Unit, Some("g"))];
    let refused = x.assign_with_facts(&[], &stated, &[], &settings);
    assert_eq!(refused.expect_err("a refusal").code(), "facts_of_declared");
    let removed = [states("low", Fact::Unit, None)];
    assert!(x.assign_with_facts(&[], &removed, &[], &settings).is_err());
}

/// `rank()` gives each row its place among the rows of its group: equal cells share the
/// mean of their places, and a missing cell has none. The groups of many rows are ranked
/// on several threads, with the ranks of one.
#[test]
fn a_rank_is_the_place_of_the_row_in_its_group() {
    let docs = doses(true);
    let x = table("t::Doses", &docs, TableMetadata::empty(3));
    let down = expr(json!({"rank": [{"-": [{"val": ["high"]}]}]}));
    let made = |by: &[&str]| {
        let call = [values("place", Values::Expr(&down))];
        let made = x.assign(&call, by, &Settings::default());
        made.unwrap().0.columns()[3].clone()
    };
    assert_eq!(made(&[]), doubles(&[3.0, 2.0, 1.0]));
    assert_eq!(made(&["n"]), doubles(&[2.0, 1.0, 1.0]));

    let rows = 300_000;
    let names = Arc::new(ColumnNames::from_iter(["g", "v"]));
    let cell = |i: i32| match i % 11 {
        0 => i32::MIN,
        _ => i % 1009,
    };
    let columns = vec![
        OwnedColumn::Integer((0..rows).map(|i| i % 501).collect::<Vec<_>>().into()),
        OwnedColumn::Integer((0..rows).map(cell).collect::<Vec<_>>().into()),
    ];
    let meta = Arc::new(TableMetadata::empty(2));
    let many = Table::new(rows as usize, names, columns, meta).unwrap();
    let rank = expr(json!({"rank": [{"val": ["v"]}]}));
    let ranks = |threads: usize| -> Vec<f64> {
        let settings = Settings {
            threads,
            ..Settings::default()
        };
        let call = [values("place", Values::Expr(&rank))];
        let made = many.assign(&call, &["g"], &settings).unwrap().0;
        made.columns()[2].f64_slice().unwrap().to_vec()
    };
    let one = ranks(1);
    let bits = |x: &[f64]| x.iter().map(|v| v.to_bits()).collect::<Vec<_>>();
    assert_eq!(bits(&one), bits(&ranks(4)));
    // The definition: the cells of the group below, and the middle of the equal ones.
    for row in [0, 1, 502, 299_999] {
        let v = cell(row);
        let group = || (0..rows).filter(|i| i % 501 == row % 501).map(cell);
        let below = group().filter(|&c| c != i32::MIN && c < v).count() as f64;
        let equal = group().filter(|&c| c == v).count() as f64;
        match v {
            i32::MIN => assert!(crate::access::is_na_real(one[row as usize])),
            _ => assert_eq!(one[row as usize], below + (equal + 1.0) / 2.0),
        }
    }
}

/// A raven of the ordered factors `stage`, whose levels are mild, severe, and critical,
/// `first`, of the same levels, and `grade`, of others, and of the factor `arm`, whose
/// levels have no order. The cells of `stage` are not shown where `sensitive`.
fn staged(sensitive: bool) -> Table {
    let factor = |codes: &[i32], levels: &[&str], ordered| {
        let levels: Vec<Box<str>> = levels.iter().map(|l| (*l).into()).collect();
        let made = FactorColumn::new(codes.to_vec().into(), levels.into(), ordered);
        OwnedColumn::Factor(made.unwrap())
    };
    let stages = ["mild", "severe", "critical"];
    let columns = vec![
        factor(&[1, 2, 3, i32::MIN], &stages, true),
        factor(&[1, 3, 2, 1], &stages, true),
        factor(&[1, 1, 2, 2], &["mild", "severe"], true),
        factor(&[1, 2, 1, 2], &["a", "b"], false),
    ];
    let names = Arc::new(ColumnNames::from_iter(["stage", "first", "grade", "arm"]));
    let mut meta = TableMetadata::builder(4);
    for k in 0..4 {
        let facts = ColumnFacts {
            sensitive: sensitive && k == 0,
            ..Default::default()
        };
        let ty = FieldType::FactorOpen {
            ordered: k < 3,
            missing: true,
        };
        meta.push(Some(ty), facts);
    }
    Table::new(4, names, columns, Arc::new(meta.finish())).unwrap()
}

/// The cells of an ordered factor compare by the order of its levels, which the table
/// holds where no type states them, with a level or with a factor of the same levels.
/// Another comparison is refused.
#[test]
fn an_ordered_factor_compares_by_its_levels() {
    let x = staged(false);
    let settings = Settings::default();
    let of = |x: &Table, e: Value| {
        let e = expr(e);
        let made = x.assign(&[values("v", Values::Expr(&e))], &[], &settings);
        made.map(|(x, _)| x.columns()[4].clone())
    };
    let (stage, first) = (json!({"val": ["stage"]}), json!({"val": ["first"]}));
    let na = i32::MIN;
    for (e, want) in [
        (json!({">": [stage, "mild"]}), [0, 1, 1, na]),
        (json!({">=": [stage, "severe"]}), [0, 1, 1, na]),
        (json!({"<": [stage, "critical"]}), [1, 1, 0, na]),
        (json!({"<": ["mild", stage]}), [0, 1, 1, na]),
        (json!({"<": [stage, first]}), [0, 1, 0, na]),
        (json!({">=": [stage, first]}), [1, 0, 1, na]),
    ] {
        let got = of(&x, e.clone()).unwrap();
        let want = LogicalColumn::new(want.to_vec().into()).unwrap();
        assert_eq!(got, OwnedColumn::Logical(want), "{e}");
    }
    let refusal = |x: &Table, e: Value| {
        let e = of(x, e).expect_err("a refusal").diagnostic(&R8Syntax);
        e.render(&R8Syntax)
    };
    for (e, holds) in [
        (
            json!({">": [stage, "sever"]}),
            "\"sever\" is not a level of `stage`",
        ),
        (
            json!({">": [{"val": ["arm"]}, "a"]}),
            "a categorical column whose levels have no order",
        ),
        (
            json!({">": [stage, {"val": ["grade"]}]}),
            "whose levels differ",
        ),
        (json!({">": [stage, 2]}), "one of its levels"),
    ] {
        let text = refusal(&x, e);
        assert!(text.contains(holds), "{text}");
    }
    let withheld = refusal(&staged(true), json!({">": [stage, "sever"]}));
    assert!(!withheld.contains("critical"), "{withheld}");
}

/// The texts of an expression for a categorical column are the levels that they name,
/// and a text that names none is a problem of its cell. A column of any levels takes none.
#[test]
fn a_computed_text_is_the_level_that_it_names() {
    let settings = Settings::default();
    let levels = ["a", "b"].map(Box::from).into();
    let arm = FactorColumn::new(vec![1, 2, i32::MIN].into(), levels, false).unwrap();
    let mut meta = TableMetadata::builder(1);
    let arm = OwnedColumn::Factor(arm);
    meta.push(arm.stored_type(), ColumnFacts::default());
    let names = Arc::new(ColumnNames::from_iter(["arm"]));
    let x = Table::new(3, names, vec![arm], Arc::new(meta.finish())).unwrap();
    let assigned = |x: &Table, text: &str| {
        let is_a = json!({"===": [{"val": ["arm"]}, "a"]});
        let e = expr(json!({"if": [is_a, text, "a"]}));
        x.assign(&[values("arm", Values::Expr(&e))], &[], &settings)
            .map(|(x, _)| x)
    };
    let y = assigned(&x, "b").unwrap();
    let OwnedColumn::Factor(arm) = &y.columns()[0] else {
        panic!("a categorical column");
    };
    assert_eq!(arm.codes()[..], [2, 1, i32::MIN]);
    let e = assigned(&x, "c").map(|_| ()).unwrap_err();
    assert_eq!(problems(e), [("not_a_level", "/arm/0".to_string())]);
    let e = assigned(&staged(false), "b").map(|_| ()).unwrap_err();
    assert_eq!(problems(e), [("column_type_changed", "/arm".to_string())]);
}
