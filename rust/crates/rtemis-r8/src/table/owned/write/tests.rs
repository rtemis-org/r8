use std::sync::Arc;

use serde_json::json;

use super::super::test_support::{made, snapshot};
use super::super::{ColumnNames, LogicalColumn};
use super::*;
use crate::access::Access;
use crate::compiled::Snapshot;
use crate::ir::json::test_support::from_value;
use crate::metadata::TableMetadata;
use crate::problem::RSyntax;
use crate::rules::NoLookup;

fn doubles(x: &[f64]) -> OwnedColumn {
    OwnedColumn::Double(x.to_vec().into())
}

fn integers(x: &[i32]) -> OwnedColumn {
    OwnedColumn::Integer(x.to_vec().into())
}

/// The type `t::Doses`: `low`, at least 0, below `high`, an option of a double, and
/// the distinct integers `id`.
fn doses() -> Snapshot {
    let high = json!({"kind": "option", "inner": {"kind": "double"}});
    let def = json!({
        "name": "Doses", "version": 1, "open": true,
        "columns": [
            {"name": "low", "type": {"kind": "double", "min": 0}},
            {"name": "high", "type": high},
            {"name": "id", "type": {"kind": "integer"}, "unique": true},
        ],
        "rules": [
            {"id": "one", "invariant": {">": [{"val": ["id"]}, 0]}},
            {"id": "ordered", "invariant": {"<": [{"val": ["low"]}, {"val": ["high"]}]}},
        ],
    });
    snapshot([from_value(def, &NoLookup).unwrap()])
}

/// A table of `t::Doses` whose last row breaks the rule `ordered`, which a write of
/// other rows does not read.
fn table(docs: &Snapshot) -> Table {
    let names = Arc::new(ColumnNames::from_iter(["low", "high", "id"]));
    let columns = vec![
        doubles(&[1.0, 2.0, 9.0]),
        doubles(&[4.0, 5.0, 6.0]),
        integers(&[1, 2, 3]),
    ];
    let meta = Arc::new(TableMetadata::empty(3));
    made("t::Doses", docs, 3, names, columns, meta).unwrap()
}

/// The code, the path, and the rule of each problem of `e`.
fn problems(e: Error) -> Vec<(&'static str, String, Option<usize>)> {
    match e.into() {
        TableError::Invalid(e) => e
            .into_iter()
            .map(|e| (e.code, e.path, e.rule_index))
            .collect(),
        other => panic!("{other:?}"),
    }
}

/// Cells are written in the storage of their column, the others are shared, and
/// the check reads the rows written alone.
#[test]
fn cells_are_written_into_several_columns() {
    let docs = doses();
    let x = table(&docs);
    let (low, high) = (integers(&[3, 0]), doubles(&[7.0]));
    let cells = [("low", &low), ("high", &high)];
    let (y, notes) = x
        .write_cells(&[1, 0], &cells, &Settings::default())
        .unwrap();
    assert_eq!(y.columns()[0], doubles(&[0.0, 3.0, 9.0]));
    assert_eq!(y.columns()[1], doubles(&[7.0, 7.0, 6.0]));
    let changes = notes.changes.iter().map(|c| (c.code, &*c.path));
    assert_eq!(changes.collect::<Vec<_>>(), [("stored_as_double", "/low")]);
    let start = |x: &Table| x.columns()[2].i32_slice().unwrap().as_ptr();
    assert_eq!(start(&x), start(&y));
    assert!(Arc::ptr_eq(x.metadata(), y.metadata()));
    // A missing logical is the missing cell of the column, without a change.
    let missing = OwnedColumn::Logical(LogicalColumn::new(vec![i32::MIN].into()).unwrap());
    let written = |name| x.write_cells(&[0], &[(name, &missing)], &Settings::default());
    let (y, notes) = written("high").unwrap();
    assert!(OwnedView::of_column(&y.columns()[1]).none_absent(3) == Some(false));
    assert_eq!(notes, Notes::default());
    let refused = problems(written("low").unwrap_err());
    assert_eq!(refused, [("missing_value", "/low/0".to_string(), None)]);
}

/// Each problem stands at its row of the table, and a rule at its place.
#[test]
fn the_cells_and_the_rules_are_checked_at_their_rows() {
    let docs = doses();
    let x = table(&docs);
    let refused = |rows: &[u32], name: &str, cells: OwnedColumn| {
        let made = x.write_cells(rows, &[(name, &cells)], &Settings::default());
        problems(made.unwrap_err())
    };
    let low = refused(&[1, 0], "low", doubles(&[-1.0, 1.0]));
    assert_eq!(low, [("below_min", "/low/1".to_string(), None)]);
    let rule = refused(&[1], "low", doubles(&[5.5]));
    assert_eq!(rule.len(), 1, "{rule:?}");
    assert_eq!((rule[0].0, rule[0].2), ("rule_violation", Some(1)));
    // A unique column is read whole.
    let id = refused(&[2], "id", integers(&[1]));
    assert_eq!(id, [("not_unique", "/id/2".to_string(), None)]);
}

#[test]
fn what_a_write_of_cells_refuses() {
    let docs = doses();
    let x = table(&docs);
    let code = |rows: &[u32], name: &str, cells: &[f64]| {
        let cells = doubles(cells);
        let refused = x.write_cells(rows, &[(name, &cells)], &Settings::default());
        refused.unwrap_err().code().to_string()
    };
    assert_eq!(code(&[3], "low", &[1.0]), "index_out_of_range");
    assert_eq!(code(&[0], "new", &[1.0]), "column_added_by_write");
    assert_eq!(code(&[0], "low", &[1.0, 2.0]), "cells_value_length");
    let cells = doubles(&[1.0, 2.0, 3.0]);
    let headline = |rows: &[u32]| {
        let refused = x.write_cells(rows, &[("low", &cells)], &Settings::default());
        refused.unwrap_err().diagnostic(&RSyntax).headline
    };
    assert_eq!(
        headline(&[3]),
        "`rows` must hold positions from 0 to 2, not 3, since the table has 3 rows."
    );
    assert_eq!(
        headline(&[0, 1]),
        "The column `low` must be given one cell, or one for each of the 2 positions in `rows`, not 3 cells."
    );
    assert_eq!(
        headline(&[0]),
        "The column `low` must be given one cell, not 3 cells."
    );
}
