use std::sync::Arc;

use serde_json::json;

use super::super::test_support::{ROWS, assert_rows, every_kind, made, snapshot};
use super::super::{Assignment, ColumnNames, Settings, Values};
use super::*;
use crate::compiled::Snapshot;
use crate::ir::json::test_support::from_value;
use crate::ir::{FieldType, Logic, TableDef};
use crate::memory::MemoryLimit;
use crate::metadata::TableMetadata;
use crate::problem::RSyntax;
use crate::rules::NoLookup;
use crate::table::reshape::pivot::MAX_COLUMNS;
use crate::table::reshape::{Aggregate, Columns, RowOrder};

fn texts(x: &[&str]) -> OwnedColumn {
    OwnedColumn::Character(x.iter().map(|t| Some(*t)).collect())
}

fn integers(x: &[i32]) -> OwnedColumn {
    OwnedColumn::Integer(x.to_vec().into())
}

/// The type `t::Long`, of the integers `id`, the texts `name`, and the integers
/// `value`, `value` as `sensitive` states, open.
fn long(sensitive: bool) -> Snapshot {
    let def: TableDef = from_value(
        json!({
            "name": "Long", "version": 1, "open": true,
            "columns": [
                {"name": "id", "type": {"kind": "integer"}},
                {"name": "name", "type": {"kind": "character"}},
                {"name": "value", "type": {"kind": "option", "inner": {"kind": "integer"}},
                 "sensitive": sensitive},
            ],
        }),
        &NoLookup,
    )
    .unwrap();
    snapshot([def])
}

/// A table of [`long()`] whose row 2 has no value for the name "b".
fn table(docs: &Snapshot) -> Table {
    let names = Arc::new(ColumnNames::from_iter(["id", "name", "value"]));
    let columns = vec![
        integers(&[1, 1, 2]),
        texts(&["a", "b", "a"]),
        integers(&[7, i32::MIN, 9]),
    ];
    let meta = Arc::new(TableMetadata::empty(3));
    made("t::Long", docs, 3, names, columns, meta).unwrap()
}

/// The pivot by the names of `name`, of the values of `value` or of `aggregates`.
fn call<'a>(aggregates: Option<&'a [Aggregate<'a>]>) -> Pivot<'a> {
    Pivot {
        names_from: "name",
        values_from: aggregates.is_none().then_some(&["value"]),
        aggregates,
        by: Some(&["id"]),
        separator: "_",
        max_columns: MAX_COLUMNS,
        memory_limit: MemoryLimit::Available,
        threads: 1,
    }
}

fn expr(function: &str, column: &str) -> Logic {
    serde_json::from_value(json!({function: [{"val": [column]}]})).unwrap()
}

#[test]
fn a_pivot_of_values_takes_the_fill_and_states_what_it_took_and_changed() {
    let docs = long(false);
    let x = table(&docs);
    let (wide, notes) = x
        .pivot(
            &Pivot {
                by: None,
                ..call(None)
            },
            None,
            &Settings::default(),
        )
        .unwrap();
    assert_eq!(wide.names().iter().collect::<Vec<_>>(), ["id", "a", "b"]);
    assert_eq!(
        wide.columns()[1..],
        [integers(&[7, 9]), integers(&[i32::MIN; 2])]
    );
    assert!(notes.pivot_by_default.is_some() && notes.changes.is_empty());
    // A whole double is stored as an integer of the column.
    let zero = OwnedColumn::Double(vec![0.0].into());
    let (wide, notes) = x
        .pivot(&call(None), Some(&zero), &Settings::default())
        .unwrap();
    assert_eq!(wide.columns()[2], integers(&[i32::MIN, 0]));
    assert_eq!(notes.changes.len(), 1);
    assert!(notes.pivot_by_default.is_none());
    let two = OwnedColumn::Double(vec![0.0, 1.0].into());
    let why = x
        .pivot(&call(None), Some(&two), &Settings::default())
        .unwrap_err();
    assert_eq!(why.parts(), "`fill` must be one value, not 2");
    let half = OwnedColumn::Double(vec![0.5].into());
    let why = x
        .pivot(&call(None), Some(&half), &Settings::default())
        .unwrap_err();
    assert_eq!(why.code(), "pivot_fill");
}

/// An aggregate that is missing over the rows of a cell is refused under a type
/// that takes no missing cell, as the validator words it.
#[test]
fn an_aggregate_of_a_pivot_keeps_its_stated_type() {
    let docs = long(false);
    let x = table(&docs);
    let most = expr("max", "value");
    let made = |ty: &FieldType| {
        let entry = Aggregate {
            name: "most",
            expr: &most,
            ty: Some(ty),
        };
        x.pivot(&call(Some(&[entry])), None, &Settings::default())
    };
    let integer = FieldType::Integer(Default::default());
    let Err(TableError::Invalid(found)) = made(&integer).map_err(TableError::from) else {
        panic!("a missing cell is refused")
    };
    let want = "`/most/1` must be a value; found a missing value.";
    assert_eq!((found.len(), &*found[0].message), (1, want));
    let (wide, _) = made(&with_missing(integer, true)).unwrap();
    assert_eq!(wide.columns()[2], integers(&[i32::MIN; 2]));
}

/// A cell that no row gives takes the aggregate of no rows, and an expression
/// without a value there is refused as one over no rows.
#[test]
fn a_cell_that_no_row_gives_takes_the_aggregate_of_no_rows() {
    let docs = long(false);
    let x = table(&docs);
    let made = |e: &Logic| {
        let entry = Aggregate {
            name: "it",
            expr: e,
            ty: None,
        };
        x.pivot(&call(Some(&[entry])), None, &Settings::default())
    };
    let count = serde_json::from_value(json!({"n": []})).unwrap();
    assert_eq!(made(&count).unwrap().0.columns()[2], integers(&[1, 0]));
    // The quotient over no rows is infinite, which is no integer.
    let inverse = json!({"as_integer": [{"/": [1, {"n": []}]}]});
    let why = made(&serde_json::from_value(inverse).unwrap()).unwrap_err();
    assert!(
        matches!(why.why(), TableError::NotComputed { columns, no_rows: true, .. } if *columns == ["it"]),
        "{why:?}"
    );
    let why = made(&expr("max", "gone")).unwrap_err();
    assert!(matches!(
        why.why(),
        TableError::NotComputed { no_rows: false, .. }
    ));
}

/// A refused aggregate of a table whose type marks a column `sensitive` shows no
/// cell.
#[test]
fn a_refused_aggregate_of_a_sensitive_column_is_withheld() {
    let below = |sensitive| {
        let docs = long(sensitive);
        let x = table(&docs);
        let (most, ty) = (expr("max", "value"), json!({"kind": "integer", "max": 5}));
        let ty: FieldType = serde_json::from_value(ty).unwrap();
        let entry = Aggregate {
            name: "most",
            expr: &most,
            ty: Some(&with_missing(ty, true)),
        };
        match x
            .pivot(&call(Some(&[entry])), None, &Settings::default())
            .map_err(TableError::from)
        {
            Err(TableError::Invalid(e)) => e[0].message.clone(),
            other => panic!("{other:?}"),
        }
    };
    assert!(below(false).contains("found 7"), "{}", below(false));
    assert!(!below(true).contains('7'), "{}", below(true));
}

/// `fill`, a text, takes the code of its level in the columns of an aggregate
/// of a factor type.
#[test]
fn the_fill_of_an_aggregate_of_a_factor_type_is_a_level() {
    let docs = snapshot([]);
    let names = Arc::new(ColumnNames::from_iter(["id", "name"]));
    let columns = vec![integers(&[1, 2]), texts(&["a", "b"])];
    let meta = Arc::new(TableMetadata::empty(2));
    let x = made("R8::Raven", &docs, 2, names, columns, meta).unwrap();
    let ty = FieldType::Factor {
        levels: ["b", "a"].map(Box::from).into(),
        ordered: false,
        missing: false,
    };
    let entry = Aggregate {
        name: "most",
        expr: &expr("first", "name"),
        ty: Some(&ty),
    };
    let fill = texts(&["b"]);
    let (made, _) = x
        .pivot(&call(Some(&[entry])), Some(&fill), &Settings::default())
        .unwrap();
    let codes = |i: usize| match &made.columns()[i] {
        OwnedColumn::Factor(f) => f.codes().to_vec(),
        c => panic!("{:?}", c.kind()),
    };
    assert_eq!((codes(1), codes(2)), (vec![2, 1], vec![1, 1]));
}

/// The unpivot of `columns` on `threads` threads.
fn stacked<'a>(columns: &'a [&'a str], threads: usize) -> Unpivot<'a> {
    Unpivot {
        columns: Columns::One(columns),
        names_to: "which",
        values_to: None,
        labels: None,
        drop_missing: false,
        row_order: RowOrder::default(),
        memory_limit: MemoryLimit::default(),
        threads,
    }
}

#[test]
fn an_unpivot_of_no_rows_and_of_several_threads() {
    let long = |x: &Table, threads| {
        let made = x.unpivot(&stacked(&["t1", "t2"], threads), &Settings::default());
        made.unwrap().0
    };
    let x = every_kind(ROWS);
    let every: Vec<u32> = (0..2 * ROWS as u32).collect();
    assert_rows(&long(&x, 4), &long(&x, 1), &every);
    assert_eq!((long(&x.slice(0..0), 4)).rows(), 0);
}

/// The value column admits a missing cell where one of the stacked columns does.
#[test]
fn an_unpivot_states_the_types_that_it_widens() {
    let docs = long(false);
    let x = table(&docs);
    let (made, notes) = x
        .unpivot(&stacked(&["id", "value"], 1), &Settings::default())
        .unwrap();
    assert_eq!(made.rows(), 6);
    assert!(notes.unpivot_types.is_some());
    let (_, notes) = x
        .unpivot(&stacked(&["value"], 1), &Settings::default())
        .unwrap();
    assert_eq!(notes, Notes::default());
    let why = x
        .unpivot(&stacked(&["id", "id"], 1), &Settings::default())
        .unwrap_err();
    assert_eq!(why.code(), "unpivot_column_repeated");
}

/// A typed function's body is the host's, so that a call of one is refused in every
/// operation that computes, whatever the function is.
#[test]
fn a_call_of_a_typed_function_is_refused() {
    let x = table(&long(false));
    let f = json!({"call": ["t::f", "x", {"val": ["value"]}]});
    let expr = Logic::from_value(&json!({"+": [f, 1]})).unwrap();
    let settings = Settings::default();
    let aggregates = [Aggregate {
        name: "f",
        expr: &expr,
        ty: None,
    }];
    let assigned = [Assignment {
        column: "f",
        values: Values::Expr(&expr),
        ty: None,
    }];
    for refused in [
        x.summarize(&aggregates, &["id"], &settings),
        x.assign(&assigned, &[], &settings),
        x.pivot(&call(Some(&aggregates)), None, &Settings::default()),
    ] {
        let refused = refused.unwrap_err();
        let message = refused.diagnostic(&RSyntax).render(&RSyntax);
        assert_eq!(refused.code(), "expression_problems");
        let why = "must call the functions of `calc()` alone, not `t::f()`";
        assert!(message.contains(why), "{message}");
    }
}

/// The diagnostic of a refusal names the parameter of the refused argument.
#[test]
fn a_diagnostic_names_the_argument_that_is_refused() {
    let x = table(&long(false));
    let st = Settings::default();
    let n = Logic::from_value(&json!({"n": []})).unwrap();
    let count = [Aggregate {
        name: "n",
        expr: &n,
        ty: None,
    }];
    let pivot = |names_from| Pivot {
        names_from,
        ..call(None)
    };
    let refused = [
        (x.select(&["gone"], &st), "columns"),
        (x.sort(&["gone"], &[], &st), "by"),
        (x.sort(&["id"], &["name"], &st), "descending"),
        (x.rename(&["gone"], &["a"], &st), "from"),
        (x.rename(&["id"], &["a", "b"], &st), "to"),
        (x.take(&[9], &st), "rows"),
        (x.summarize(&count, &["gone"], &st), "by"),
        (x.summarize(&count, &["id", "id"], &st), "by"),
        (x.pivot(&pivot("gone"), None, &st), "names_from"),
    ];
    for (made, argument) in refused {
        let d = made.unwrap_err().diagnostic(&RSyntax);
        assert_eq!(d.argument.as_deref(), Some(argument), "{d:?}");
    }
    // A problem of the rows is of no argument.
    let twice = Table::bind(&[&x, &x], &st).unwrap().0;
    let repeated = twice.pivot(&call(None), None, &st).unwrap_err();
    assert_eq!(repeated.diagnostic(&RSyntax).argument, None);
}
