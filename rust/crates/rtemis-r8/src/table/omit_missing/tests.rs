use super::*;
use crate::access::ColumnFacts;
use crate::ir::build::{DoubleSpec, double};
use crate::problem::{R8Syntax, RSyntax};

/// The missing values of columns, each of `rows` rows with the rows of its missing values.
fn gaps(rows: usize, columns: &[&[usize]]) -> Gaps {
    let mut gaps = Gaps::new(rows).expect("the memory");
    for (i, missing) in columns.iter().enumerate() {
        gaps.add(i, |mark| missing.iter().for_each(|&row| mark(row)));
    }
    gaps
}

fn name(i: usize) -> String {
    format!("x{}", i + 1)
}

fn said(gaps: &Gaps) -> String {
    gaps.rows_omitted(name)
        .expect("rows")
        .record(&RSyntax)
        .headline
}

fn refused(gaps: &Gaps, s: &dyn Syntax) -> String {
    Diagnostic::refusal(&gaps.refusal(name).expect("a refusal"), s).render(s)
}

#[test]
fn the_rows_without_a_missing_value_are_kept_in_order() {
    let none = gaps(3, &[&[], &[]]);
    assert_eq!(none.kept(), Ok(None));
    assert_eq!(none.rows_omitted(name), None);
    assert_eq!(none.refusal(name), None);
    let some = gaps(5, &[&[0, 3], &[3], &[]]);
    assert_eq!(some.kept(), Ok(Some(vec![1, 2, 4])));
    assert_eq!(gaps(2, &[&[0, 1]]).kept(), Ok(Some(vec![])));
}

#[test]
fn the_message_counts_the_rows_and_names_the_columns() {
    for (columns, expected) in [
        (&[&[2][..]][..], "1 of 1,200 rows: `x1` is missing in it."),
        (&[&[2, 5]], "2 of 1,200 rows: `x1` is missing in them."),
        (
            &[&[2], &[2]],
            "1 of 1,200 rows: `x1` and `x2` are missing in it.",
        ),
        (
            &[&[2], &[2, 5], &[]],
            "2 of 1,200 rows: `x1` is missing in 1 of them and `x2` in 2.",
        ),
        (
            &[&[1], &[2], &[3], &[4], &[5], &[6], &[7]],
            "7 of 1,200 rows: `x1` is missing in 1 of them, `x2` in 1, `x3` in 1, `x4` in 1, \
             `x5` in 1, and 2 other columns have missing values too.",
        ),
        (
            &[&[1], &[1], &[1], &[1], &[1], &[1], &[1]],
            "1 of 1,200 rows: `x1`, `x2`, `x3`, `x4`, `x5`, and 2 other columns are missing in it.",
        ),
    ] {
        let expected = format!("`r8omit_missing()` left out {expected}");
        assert_eq!(said(&gaps(1_200, columns)), expected);
    }
    let calls = [(OMIT.to_string(), 3)];
    let all = repeated(&calls, &RSyntax).expect("a summary");
    assert_eq!(
        all.render(&RSyntax),
        "`r8omit_missing()` left out rows with a missing value in 3 further calls. \
         [rows_omitted_repeated]"
    );
}

#[test]
fn the_refusal_names_each_column_with_its_first_row() {
    let one = refused(&gaps(344, &[&[2]]), &R8Syntax);
    assert!(
        one.starts_with(
            "`x1` must have a value in every row, not a missing one in row 3. [cells_missing]\n    \
             Expected: a value in every row of `x1`\n    \
             Received: 1 missing value in a table of 344 rows, in row 3\n  \
             Suggestion: leave this row out with `omit_missing(x, "
        ),
        "{one}"
    );
    assert!(one.ends_with(")`"), "{one}");
    let two = refused(&gaps(344, &[&[2, 4], &[], &[0]]), &RSyntax);
    assert!(
        two.starts_with(
            "`x1` and `x3` must have a value in every row, not missing ones. [cells_missing]"
        ),
        "{two}"
    );
    let received = "Received: in a table of 344 rows: 2 missing values of `x1`, the first in row 3; \
                    1 missing value of `x3`, in row 1";
    assert!(two.contains(received), "{two}");
    assert!(
        two.contains("leave these rows out with `r8omit_missing(x, columns = c(\"x1\", \"x3\"))`"),
        "{two}"
    );
    // A call that names every column by leaving `columns` out.
    let many = refused(&gaps(3, &[&[0][..]; 9]), &RSyntax);
    assert!(
        many.contains("`x5`, and 4 other columns must have"),
        "{many}"
    );
    assert!(many.contains("with `r8omit_missing(x)`"), "{many}");
}

#[test]
fn a_type_without_its_missing_value_keeps_the_facts_and_the_marks() {
    let optional = double(DoubleSpec::default()).expect("a type");
    let optional = crate::table::join::optional(Some(optional));
    let mut b = TableMetadata::builder(3);
    let facts = ColumnFacts {
        unit: Some("mg/L".into()),
        sensitive: true,
        ..ColumnFacts::default()
    };
    b.push(optional, facts.clone());
    b.push(None, ColumnFacts::default());
    b.push(None, ColumnFacts::default());
    let meta = b.finish().with_unique(|i| i < 2);
    let kind = |_| Some(ColumnKind::Double);
    let made = never_missing(&meta, &[0, 2], |_| false, kind).expect("new types");
    let admits = |m: &TableMetadata, i| m.stored_type(i).is_none_or(FieldType::admits_missing);
    assert_eq!([0, 1, 2].map(|i| admits(&made, i)), [false, true, false]);
    assert_eq!([0, 1, 2].map(|i| made.is_unique(i)), [true, true, false]);
    assert_eq!(made.facts(0), Some(&facts));
    assert!(made.is_sensitive(0));
    // A second call changes nothing, and neither does one of declared columns alone.
    assert_eq!(never_missing(&made, &[0, 2], |_| false, kind), None);
    assert_eq!(never_missing(&meta, &[0, 2], |_| true, kind), None);
}
