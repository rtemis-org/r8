use std::sync::Arc;

use super::super::assign::{Assignment, Values};
use super::super::{OwnedColumn, Settings, Table};
use super::NA_NUMBER;
use crate::access::{ColumnFacts, is_na_real};
use crate::ir::build::{DoubleSpec, call, double};
use crate::ir::{FieldPath, FieldType, Logic, Operator};
use crate::metadata::TableMetadata;
use crate::problem::R8Syntax;

const COLUMNS: [&str; 4] = ["crp", "ratio", "age", "site"];

/// A table of two columns of doubles, the second of the type `ty`, one of integers, and one
/// of strings.
fn labs(ty: Option<FieldType>) -> Table {
    let columns = vec![
        OwnedColumn::Double(vec![4.2, f64::NAN, NA_NUMBER, f64::NAN].into()),
        OwnedColumn::Double(vec![0.5, 1.0, 2.0, f64::NAN].into()),
        OwnedColumn::Integer(vec![41, 63, i32::MIN, 58].into()),
        OwnedColumn::Character(["a", "b", "c", "d"].into_iter().map(Some).collect()),
    ];
    let mut metadata = TableMetadata::builder(4);
    let facts = ColumnFacts {
        unit: Some("mg/L".into()),
        ..ColumnFacts::default()
    };
    metadata.push(None, ColumnFacts::default());
    metadata.push(ty, facts);
    metadata.push(None, ColumnFacts::default());
    metadata.push(None, ColumnFacts::default());
    let names = Arc::new(COLUMNS.into_iter().collect());
    Table::new(4, names, columns, Arc::new(metadata.finish())).expect("a table")
}

/// Whether each cell of the column `at` is missing, and whether it is a `NaN`.
fn marks(x: &Table, at: usize) -> Vec<(bool, bool)> {
    let OwnedColumn::Double(x) = &x.columns()[at] else {
        panic!("a column of doubles");
    };
    let mark = |&x: &f64| (is_na_real(x), x.is_nan() && !is_na_real(x));
    x.iter().map(mark).collect()
}

fn said(x: &Table, columns: Option<&[&str]>) -> String {
    match x.nan_to_missing(columns, &Settings::default()) {
        Ok((_, notes)) => {
            let all = notes.diagnostics(&R8Syntax);
            all.iter()
                .map(|d| d.render(&R8Syntax))
                .collect::<Vec<_>>()
                .join("\n")
        }
        Err(e) => e.diagnostic(&R8Syntax).render(&R8Syntax),
    }
}

#[test]
fn each_nan_of_a_named_column_is_missing() {
    let x = labs(double(DoubleSpec::default()).ok());
    let (made, _) = (x.nan_to_missing(Some(&["ratio"]), &Settings::default())).expect("a table");
    assert_eq!(marks(&made, 1)[2..], [(false, false), (true, false)]);
    assert_eq!(marks(&made, 0), marks(&x, 0));
    let ty = made.metadata().stored_type(1);
    assert!(ty.is_none_or(FieldType::admits_missing));
    let facts = made.metadata().facts(1).expect("the facts");
    assert_eq!(facts.unit.as_deref(), Some("mg/L"));
    assert_eq!(
        said(&x, Some(&["ratio"])),
        "NaN became missing in 1 of 4 rows of `ratio`. [nan_made_missing]"
    );
}

#[test]
fn without_columns_it_takes_every_column_of_doubles() {
    let x = labs(None);
    assert_eq!(
        said(&x, None),
        "NaN became missing in 2 of 4 rows of `crp` and 1 of 4 rows of `ratio`. \
         [nan_made_missing]"
    );
    let (made, _) = (x.nan_to_missing(None, &Settings::default())).expect("a table");
    assert_eq!(said(&made, None), "");
    assert_eq!(said(&made, Some(&["age"])), "");
}

#[test]
fn a_column_without_numbers_and_an_unknown_one_are_refused() {
    let x = labs(None);
    assert_eq!(
        said(&x, Some(&["site"])),
        "`columns` must name columns of numbers, not `site`, a character column. [nan_column_type]\n    \
         Expected: columns of numbers\n    Received: `site`, a character column\n  \
         Suggestion: leave `site` out of `columns`, since only a column of doubles can \
         hold NaN"
    );
    assert!(said(&x, Some(&["cpr"])).contains("`crp`"));
}

#[test]
fn a_message_of_many_columns_names_the_first() {
    let columns = (1..=8).map(|i| (format!("x{i}"), i)).collect();
    let note = crate::table::nan_to_missing::NanMadeMissing {
        columns,
        rows: 12_000,
    };
    assert_eq!(
        note.record(&R8Syntax).headline,
        "NaN became missing in 1 of 12,000 rows of `x1`, 2 of 12,000 rows of `x2`, 3 of 12,000 \
         rows of `x3`, 4 of 12,000 rows of `x4`, 5 of 12,000 rows of `x5`, and in 3 other columns."
    );
}

/// A comparison over `nan_to_missing()` is missing for a `NaN` of that operand alone, and
/// false, with a note, for a `NaN` of another.
#[test]
fn a_comparison_is_missing_where_the_nan_is() {
    let x = labs(None);
    let column = |name: &str| Logic::Path(FieldPath::new(&[name]).expect("a name"));
    let clean = |name: &str| call(Operator::NanToMissing, vec![column(name)]);
    let compared = |a, b| {
        let e = call(Operator::Gt, vec![a, b]);
        let one = Assignment {
            column: "is_above",
            values: Values::Expr(&e),
            ty: None,
        };
        let (x, notes) = x
            .assign(&[one], &[], &Settings::default())
            .expect("a table");
        let OwnedColumn::Logical(x) = &x.columns()[4] else {
            panic!("a column of logicals");
        };
        let answer = |&x: &i32| (x != i32::MIN).then_some(x == 1);
        (x.cells().iter().map(answer).collect::<Vec<_>>(), notes)
    };
    let (both, notes) = compared(clean("crp"), clean("ratio"));
    assert_eq!(both, [Some(true), None, None, None]);
    assert!(notes.comparisons_nan.is_empty());
    let (one, notes) = compared(clean("ratio"), column("crp"));
    assert_eq!(one, [Some(false), Some(false), None, None]);
    assert_eq!(notes.comparisons_nan[0].count, 1);
}

/// Distinct numbers of which one becomes missing are distinct, so a unique column stays
/// unique, and no message states a loss.
#[test]
fn a_unique_column_stays_unique() {
    let x = labs(None);
    let marked = TableMetadata::clone(x.metadata()).with_unique(|k| k == 1);
    let names = Arc::new(COLUMNS.into_iter().collect());
    let x = Table::new(4, names, x.columns().to_vec(), Arc::new(marked)).expect("a table");
    let (made, notes) = (x.nan_to_missing(None, &Settings::default())).expect("a table");
    let unique = |x: &Table| {
        (0..4)
            .map(|k| x.metadata().is_unique(k))
            .collect::<Vec<_>>()
    };
    assert_eq!(unique(&made), [false, true, false, false]);
    assert!(notes.facts_dropped.is_empty(), "{:?}", notes.facts_dropped);
    // The mark holds in the next write of a cell that repeats another.
    let repeats = OwnedColumn::Double(vec![0.5].into());
    let write = made.write_cells(&[1], &[("ratio", &repeats)], &Settings::default());
    assert!(write.is_err());
}
