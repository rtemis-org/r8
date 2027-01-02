use std::sync::Arc;

use super::super::{OwnedColumn, Settings, Table};
use crate::abi::NA_INTEGER;
use crate::access::ColumnFacts;
use crate::ir::FieldType;
use crate::metadata::TableMetadata;
use crate::problem::R8Syntax;

/// A table of integers, one missing in the second row, a mark `unique`, and of strings, one
/// missing in the third.
fn visits() -> Table {
    let columns = vec![
        OwnedColumn::Integer(vec![41, NA_INTEGER, 58, 63].into()),
        OwnedColumn::Character([Some("a"), Some(""), None, Some("d")].into_iter().collect()),
    ];
    let mut meta = TableMetadata::builder(2);
    let facts = ColumnFacts {
        unit: Some("years".into()),
        ..ColumnFacts::default()
    };
    meta.push(None, facts);
    meta.push(None, ColumnFacts::default());
    let meta = meta.finish().with_unique(|i| i == 0);
    let names = Arc::new(["age", "site"].into_iter().collect());
    Table::new(4, names, columns, Arc::new(meta)).expect("a table")
}

fn admits(x: &Table, i: usize) -> bool {
    let ty = x.metadata().stored_type(i);
    ty.is_none_or(FieldType::admits_missing)
}

/// The messages of a call, or its refusal.
fn said(x: &Table, columns: Option<&[&str]>, requires: bool) -> String {
    let settings = Settings::default();
    let made = match requires {
        true => x.require_nonmissing(columns, &settings),
        false => x.omit_missing(columns, &settings),
    };
    match made {
        Ok((_, notes)) => {
            let all = notes.diagnostics(&R8Syntax);
            all.iter().map(|d| d.headline.clone()).collect()
        }
        Err(e) => e.diagnostic(&R8Syntax).headline,
    }
}

#[test]
fn the_rows_without_a_value_are_left_out() {
    let x = visits();
    let (made, _) = (x.omit_missing(Some(&["age"]), &Settings::default())).expect("a table");
    let OwnedColumn::Integer(ages) = &made.columns()[0] else {
        panic!("a column of integers");
    };
    assert_eq!(ages[..], [41, 58, 63]);
    assert_eq!([admits(&made, 0), admits(&made, 1)], [false, true]);
    assert!(made.metadata().is_unique(0));
    let facts = made.metadata().facts(0).expect("the facts");
    assert_eq!(facts.unit.as_deref(), Some("years"));
    assert_eq!(
        said(&x, Some(&["age"]), false),
        "`omit_missing()` left out 1 of 4 rows: `age` is missing in it."
    );
    assert_eq!(
        said(&x, None, false),
        "`omit_missing()` left out 2 of 4 rows: `age` is missing in 1 of them and `site` in 1."
    );
    let (made, _) = (x.omit_missing(None, &Settings::default())).expect("a table");
    assert_eq!(made.rows(), 2);
    assert_eq!(said(&made, None, false), "");
    assert_eq!(said(&made, None, true), "");
    assert!(said(&x, Some(&["agee"]), false).contains("`agee`"));
}

/// A call that leaves no row out, and one that requires values, copy no cell.
#[test]
fn a_table_that_keeps_its_rows_shares_its_columns() {
    let x = visits().slice(2..4);
    for made in [
        x.omit_missing(Some(&["age"]), &Settings::default()),
        x.require_nonmissing(Some(&["age"]), &Settings::default()),
    ] {
        let (made, notes) = made.expect("a table");
        assert!(notes.is_empty());
        assert!(!admits(&made, 0));
        let (OwnedColumn::Integer(a), OwnedColumn::Integer(b)) =
            (&x.columns()[0], &made.columns()[0])
        else {
            panic!("columns of integers");
        };
        assert!(std::ptr::eq(&a[..], &b[..]));
    }
}

#[test]
fn a_missing_value_is_refused_with_its_row() {
    let x = visits();
    assert_eq!(
        said(&x, Some(&["site"]), true),
        "`site` must have a value in every row, not a missing one in row 3."
    );
    assert_eq!(
        said(&x, None, true),
        "`age` and `site` must have a value in every row, not missing ones."
    );
    // The row is that of the table of the call.
    assert_eq!(
        said(&x.slice(1..4), Some(&["site"]), true),
        "`site` must have a value in every row, not a missing one in row 2."
    );
}
