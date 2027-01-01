use std::sync::Arc;

use super::super::{
    Aggregate, ArrayValue, Assignment, ColumnNames, Error, Notes, OwnedColumn, Settings, Table,
    Values,
};
use crate::ir::{Bound, DoubleType, FieldType, Logic};
use crate::memory::MemoryLimit;
use crate::metadata::TableMetadata;
use crate::problem::Neutral;
use crate::rules::{ExprPlace, NoSession, parse};
use crate::table::reshape::Pivot;

const NAN: f64 = f64::NAN;
const INF: f64 = f64::INFINITY;

/// Eight rows of two groups, `g`, in which `a / b` divides 0 by 0 in the rows 4 and 6, and
/// `c` holds a `NaN` of its own.
fn labs() -> Table {
    let doubles = |x: [f64; 8]| OwnedColumn::Double(x.to_vec().into());
    let g = ["m", "m", "m", "f", "f", "f", "f", "f"].map(Some);
    let columns = vec![
        OwnedColumn::Character(g.into_iter().collect()),
        doubles([1.0, 2.0, 3.0, 0.0, 4.0, 0.0, 1.0, 2.0]),
        doubles([2.0, 2.0, 0.0, 0.0, 2.0, 0.0, 1.0, 1.0]),
        doubles([1.0, NAN, 4.0, -1.0, 9.0, -4.0, INF, 1.0]),
    ];
    let names = Arc::new(ColumnNames::from_iter(["g", "a", "b", "c"]));
    let mut metadata = TableMetadata::builder(columns.len());
    for x in &columns {
        metadata.push(x.stored_type(), Default::default());
    }
    Table::new(8, names, columns, Arc::new(metadata.finish())).unwrap()
}

fn logic(text: &str, place: ExprPlace) -> Logic {
    parse(text, place, &NoSession).unwrap_or_else(|e| panic!("{text}: {e:?}"))
}

fn messages(notes: &Notes) -> Vec<String> {
    let of = |d: crate::diagnostic::Diagnostic| d.render(&Neutral);
    notes.diagnostics(&Neutral).into_iter().map(of).collect()
}

fn assigned(text: &str, ty: Option<&FieldType>) -> Result<(Table, Notes), Error> {
    let e = logic(text, ExprPlace::Calculation);
    let r = Assignment {
        column: "r",
        values: Values::Expr(&e),
        ty,
    };
    labs().assign(&[r], &[], &Settings::default())
}

/// The first line of the message of `set({r: text})`, and `""` without one.
fn set(text: &str) -> String {
    let (_, notes) = assigned(text, None).unwrap_or_else(|e| panic!("{text}: {e:?}"));
    let all = messages(&notes);
    assert!(all.len() < 2, "{text}: {all:?}");
    let first = all.first().and_then(|m| m.lines().next());
    first
        .unwrap_or_default()
        .replace(" [calculation_nan]", "")
        .replace(" [comparison_nan]", "")
}

fn summarized(text: &str, by: &[&str]) -> Vec<String> {
    let e = logic(text, ExprPlace::Calculation);
    let r = Aggregate {
        name: "r",
        expr: &e,
        ty: None,
    };
    let made = labs().summarize(&[r], by, &Settings::default());
    messages(&made.unwrap_or_else(|e| panic!("{text}: {e:?}")).1)
}

#[test]
fn a_column_states_where_an_operation_gives_nan_and_why() {
    for (text, expected) in [
        (
            "a / b",
            "`r` is NaN in 2 of 8 rows, first in row 4: division of 0 by 0.",
        ),
        (
            "round(a / b) + 1",
            "`r` is NaN in 2 of 8 rows, first in row 4: division of 0 by 0.",
        ),
        (
            "sqrt(c)",
            "`r` is NaN in 2 of 8 rows, first in row 4: the square root of a negative number.",
        ),
        (
            "log(c)",
            "`r` is NaN in 2 of 8 rows, first in row 4: the logarithm of a negative number.",
        ),
        (
            "c^0.5",
            "`r` is NaN in 2 of 8 rows, first in row 4: a negative number to a fractional power.",
        ),
        (
            "a % b",
            "`r` is NaN in 3 of 8 rows, first in row 3: the remainder of a division by 0.",
        ),
        (
            "c - c",
            "`r` is NaN in 1 of 8 rows, in row 7: a calculation with an infinite value that has no result (`c` is Inf).",
        ),
        (
            "a / b > 1",
            "The calculation of `r` compared NaN in 2 of 8 rows, first in row 4: division of 0 by 0.",
        ),
        (
            "rank(sqrt(c))",
            "`r` is NaN in 2 of 8 rows, first in row 4: the square root of a negative number.",
        ),
    ] {
        assert_eq!(set(text), expected, "{text}");
    }
}

/// `NaN` of the table's own cells, an infinite result, and a fault that the calculation
/// tests give no message.
#[test]
fn a_calculation_that_guards_its_fault_gives_no_message() {
    for text in [
        "c + 1",
        "a / (b * 0 + 1)",
        "if a == 0 && b == 0 { missing } else { a / b }",
        "if is_nan(a / b) { 0.0 } else { a / b }",
        "is_nan(a / b)",
        "is_missing(sqrt(c))",
        "a == 0 || a / b > 1",
        "a > 0 && a / b > 1",
    ] {
        assert_eq!(set(text), "", "{text}");
    }
    // An operand that decides in some rows alone leaves the others; row 2 holds a `NaN`.
    let expected = "The calculation of `r` compared NaN in 2 of 8 rows, first in row 2.";
    assert_eq!(set("c == -1 || a / b > 1"), expected);
    // `a / b > 1` is false in row 2, and decides it.
    let expected =
        "The calculation of `r` compared NaN in 1 of 8 rows, in row 6: division of 0 by 0.";
    assert_eq!(set("c != -1 && a / b > 1"), expected);
    // A comparison with a `NaN` of the table is as false as any other.
    let expected = "The calculation of `r` compared NaN in 1 of 8 rows, in row 2.";
    assert_eq!(set("c > 1"), expected);
}

#[test]
fn a_summary_states_its_groups_and_the_rows_that_it_leaves_out() {
    let of_groups = "`r` is NaN in 1 of 2 groups, in the group `g` = \"f\": division of 0 by 0. [calculation_nan]\n  \
                     Suggestion: to give a missing value instead, write";
    assert!(summarized("mean(a / b)", &["g"])[0].starts_with(of_groups));
    let first = |text: &str| {
        let all = summarized(text, &[]);
        let line = all.first().and_then(|m| m.lines().next());
        let line = line.unwrap_or_default().replace(" [calculation_nan]", "");
        line.replace(" [comparison_nan]", "")
    };
    for (text, expected) in [
        (
            "mean(sqrt(c))",
            "`r` is NaN: the square root of a negative number.",
        ),
        (
            "(sum(a) - 13) / (sum(b) - 8)",
            "`r` is NaN: division of 0 by 0.",
        ),
        ("last(sqrt(c))", ""),
        (
            "mean(if a > 9 { a } else { missing }, skip_missing = true)",
            "`r` is NaN: there are no numbers to summarize.",
        ),
        (
            "sd(if a > 9 { a } else { missing }, skip_missing = true)",
            "`r` is NaN: the spread of fewer than two numbers.",
        ),
        ("mean(if a > 9 { a } else { missing })", ""),
        (
            "max(if a > 9 { a } else { missing }, skip_missing = true)",
            "",
        ),
        ("mean(c) > 1", "The calculation of `r` compared NaN."),
        (
            "cor(a, a * 0)",
            "`r` is NaN: a correlation of fewer than two rows, or of a column whose numbers are all equal.",
        ),
        (
            "cor(a, 1 / b)",
            "`r` is NaN: a calculation with an infinite value that has no result.",
        ),
        (
            "sd(1 / b)",
            "`r` is NaN: a calculation with an infinite value that has no result.",
        ),
        ("max(a / b)", "`r` is NaN: division of 0 by 0."),
        (
            "max(a / b, skip_missing = true)",
            "`r` is NaN: division of 0 by 0.",
        ),
        (
            "count(a / b > 1, skip_missing = true)",
            "The calculation of `r` compared NaN in 2 of 8 rows, first in row 4: division of 0 by 0.",
        ),
        (
            "max(if b == 0 { missing } else { a / b }, skip_missing = true)",
            "",
        ),
        ("mean(c, skip_missing = true)", ""),
        ("n_distinct(a / b)", ""),
        // The cause is that of the cell chosen, and of the rows that a correlation keeps.
        (
            "first(if a > 0 { missing } else { sqrt(c) }, skip_missing = true)",
            "`r` is NaN: the square root of a negative number.",
        ),
        (
            "last(if a == 0 { sqrt(c) } else { missing }, skip_missing = true)",
            "`r` is NaN: the square root of a negative number.",
        ),
        ("first(if a > 0 { missing } else { sqrt(c) })", ""),
        // Row 4 divides the root of -1 by a missing value, and row 6 divides 0 by 0.
        (
            "last(sqrt(if a == 0 { c } else { missing }) / (if c == -4 { missing } else { 1 }), skip_missing = true)",
            "`r` is NaN: the square root of a negative number.",
        ),
        (
            "first(sqrt(if c == -1 { -1 } else { 0 }) / (if a == 1 || a == 2 || a == 3 || c == -1 { missing } else { 0 }), skip_missing = true)",
            "`r` is NaN: division of 0 by 0.",
        ),
        (
            "cor(if a > 1 { c } else { missing }, if a == 3 { b } else { missing }, skip_missing = true)",
            "`r` is NaN: a correlation of fewer than two rows, or of a column whose numbers are all equal.",
        ),
    ] {
        assert_eq!(first(text), expected, "{text}");
    }
}

/// Each condition has a message of its own, with its rows, and one whose value no result
/// reads has none.
#[test]
fn each_condition_that_a_result_reads_states_its_comparisons() {
    let of = |text: &str| {
        let line = |m: String| m.lines().next().unwrap_or_default().to_string();
        let all = summarized(text, &[]).into_iter().map(line);
        let all: Vec<_> = all.map(|x| x.replace(" [comparison_nan]", "")).collect();
        all.join("\n")
    };
    let ratio =
        "The calculation of `r` compared NaN in 2 of 8 rows, first in row 4: division of 0 by 0.";
    let cell = "The calculation of `r` compared NaN in 1 of 8 rows, in row 2.";
    for (text, expected) in [
        (
            "count(c > 1) + count(a / b > 1)",
            format!("{cell}\n{ratio}"),
        ),
        (
            "count(a / b > 1) + count(c > 1)",
            format!("{ratio}\n{cell}"),
        ),
        (
            "if n() > 1 { count(c > 1) } else { count(a / b > 1) }",
            cell.into(),
        ),
        ("if n() > 100 { count(c > 1) } else { 0 }", String::new()),
        (
            "if n() > 100 { 0 } else if n() > 1 { 1 } else { count(c > 1) }",
            String::new(),
        ),
        ("n() > 100 && count(c > 1) > 0", String::new()),
        ("count(c > 1) > 0 || n() > 1", String::new()),
        ("n() > 1 && count(c > 1) > 0", cell.into()),
        (
            "mean(a - (if n() > 1 { count(c > 1) } else { 0 }))",
            cell.into(),
        ),
        (
            "mean(if n() > 1 { a } else { a - count(c > 1) })",
            String::new(),
        ),
        (
            "mean(c) > 1 || count(a / b > 1) > 100",
            format!("The calculation of `r` compared NaN.\n{ratio}"),
        ),
    ] {
        assert_eq!(of(text), expected, "{text}");
    }
}

/// A group reads an aggregate where its own condition takes it, and the message counts the
/// rows of such groups alone.
#[test]
fn a_comparison_counts_the_rows_of_the_groups_that_read_it() {
    let of = |text: &str| {
        let line = |m: String| m.lines().next().unwrap_or_default().to_string();
        let all: Vec<_> = summarized(text, &["g"]).into_iter().map(line).collect();
        all.join("\n").replace(" [comparison_nan]", "")
    };
    // `c` is NaN in row 2, of the group "m" of 3 rows; `a / b` in the rows 4 and 6, of the
    // group "f" of 5.
    let cell = "The calculation of `r` compared NaN in 1 of 8 rows, in row 2.";
    let ratio =
        "The calculation of `r` compared NaN in 2 of 8 rows, first in row 4: division of 0 by 0.";
    for (text, expected) in [
        ("if n() > 3 { count(c > 1) } else { 0 }", String::new()),
        ("if n() > 3 { 0 } else { count(c > 1) }", cell.into()),
        ("if n() > 3 { count(a / b > 1) } else { 0 }", ratio.into()),
        ("if n() > 3 { 0 } else { count(a / b > 1) }", String::new()),
        ("n() > 3 && count(c > 1) > 0", String::new()),
        (
            "if n() > 3 { count(a / b > 1) } else { count(c > 1) }",
            format!("{ratio}\n{cell}"),
        ),
        // An aggregate within another is read by the rows of its group.
        (
            "mean(if n() > 3 { a - count(c > 1) } else { a })",
            String::new(),
        ),
        (
            "mean(if n() > 3 { a } else { a - count(c > 1) })",
            cell.into(),
        ),
        (
            "if n() > 3 { mean(a - count(c > 1)) } else { 0 }",
            String::new(),
        ),
        // A rank reads the rows of its group.
        (
            "if n() > 3 { max(rank(if c > 1 { a } else { b })) } else { 0 }",
            String::new(),
        ),
    ] {
        assert_eq!(of(text), expected, "{text}");
    }
}

/// `as_integer()` refuses `NaN` within a longer calculation too, and counts the same rows
/// on each number of threads.
#[test]
fn as_integer_refuses_nan_in_every_calculation() {
    for text in [
        "as_integer(c)",
        "as_integer(c) + 1.0",
        "as_integer(a / b) * 2.0",
    ] {
        let why = assigned(text, None).unwrap_err();
        let said = why.diagnostic(&Neutral).render(&Neutral);
        // The ratio of the first row is a number that is not whole.
        let cause = match text.contains('/') {
            true => "an integer made of a number that is not whole in row 1, and in 3 other rows",
            false => "`as_integer()` was given NaN in row 2, the first of them.",
        };
        assert!(said.contains(cause), "{text}: {said}");
    }
    let mut cells = vec![1.0; 200_000];
    (cells[99_999], cells[100_000]) = (NAN, 1.5);
    let names = Arc::new(ColumnNames::from_iter(["x"]));
    let mut metadata = TableMetadata::builder(1);
    metadata.push(None, Default::default());
    let x = vec![OwnedColumn::Double(cells.into())];
    let x = Table::new(200_000, names, x, Arc::new(metadata.finish())).unwrap();
    let e = logic("as_integer(x) + 1.0", ExprPlace::Calculation);
    let refused = |threads: usize| {
        let r = Assignment {
            column: "r",
            values: Values::Expr(&e),
            ty: None,
        };
        let settings = Settings {
            threads,
            ..Settings::default()
        };
        let why = x.assign(&[r], &[], &settings).unwrap_err();
        why.diagnostic(&Neutral).render(&Neutral)
    };
    assert!(refused(1).contains("in 2 rows"), "{}", refused(1));
    assert_eq!(refused(1), refused(2));
}

/// Where a missing cell, a `NaN`, and a number that is not whole stand among the others
/// changes neither the refusal nor its count, on any number of threads.
#[test]
fn as_integer_refuses_the_same_rows_wherever_they_stand() {
    let odd = [f64::from_bits(crate::abi::NA_DOUBLE_BITS), NAN, 1.5];
    let orders = [
        [0, 1, 2],
        [0, 2, 1],
        [1, 0, 2],
        [1, 2, 0],
        [2, 0, 1],
        [2, 1, 0],
    ];
    let refused = |text: &str, cells: Vec<f64>, threads: usize| {
        let rows = cells.len();
        let names = Arc::new(ColumnNames::from_iter(["x"]));
        let mut metadata = TableMetadata::builder(1);
        metadata.push(None, Default::default());
        let x = vec![OwnedColumn::Double(cells.into())];
        let x = Table::new(rows, names, x, Arc::new(metadata.finish())).unwrap();
        let e = logic(text, ExprPlace::Calculation);
        let r = Assignment {
            column: "r",
            values: Values::Expr(&e),
            ty: None,
        };
        let settings = Settings {
            threads,
            ..Settings::default()
        };
        let why = x.assign(&[r], &[], &settings).err()?;
        Some(why.diagnostic(&Neutral).render(&Neutral))
    };
    for rows in [4_096, 4_097, 200_000] {
        for order in orders {
            for text in [
                "as_integer(x)",
                "as_double(as_integer(x))",
                "-as_integer(x)",
            ] {
                for left_out in [None, Some(2)] {
                    let mut cells = vec![1.0; rows];
                    let places = [0, rows / 2 + 1, rows - 1];
                    let put = |k: &usize| (Some(*k) != left_out).then(|| odd[*k]);
                    for (at, x) in places.into_iter().zip(order.iter().map(put)) {
                        cells[at] = x.unwrap_or(1.0);
                    }
                    let one = refused(text, cells.clone(), 1);
                    let what = format!("{text}, {rows} rows, {order:?}, without {left_out:?}");
                    let said = one.as_deref().unwrap_or("no refusal");
                    let count = if left_out.is_none() {
                        "in 2 rows"
                    } else {
                        ", where `as_integer()` was given NaN."
                    };
                    assert!(said.contains(count), "{what}: {said}");
                    for threads in [2, 4] {
                        assert_eq!(refused(text, cells.clone(), threads), one, "{what}");
                    }
                }
            }
        }
    }
}

#[test]
fn a_distinct_nan_is_one_value_whatever_its_bits() {
    let nan = [
        0x7ff8_0000_0000_0000,
        0xfff8_0000_0000_0000,
        0x7ff8_0000_0000_0012,
    ];
    let x = OwnedColumn::Double(nan.map(f64::from_bits).to_vec().into());
    let names = Arc::new(ColumnNames::from_iter(["x"]));
    let mut metadata = TableMetadata::builder(1);
    metadata.push(None, Default::default());
    let x = Table::new(3, names, vec![x], Arc::new(metadata.finish())).unwrap();
    let e = logic("n_distinct(x)", ExprPlace::Calculation);
    let r = Aggregate {
        name: "r",
        expr: &e,
        ty: None,
    };
    let (made, _) = x.summarize(&[r], &[], &Settings::default()).unwrap();
    assert_eq!(made.columns()[0], OwnedColumn::Integer(vec![1].into()));
}

#[test]
fn a_column_with_a_bound_refuses_the_calculation() {
    let double = FieldType::Double(Default::default());
    let least = Bound::inclusive(0.0);
    let bounded = FieldType::Double(DoubleType {
        lower: Some(least),
        ..Default::default()
    });
    let e = assigned("a / b", Some(&bounded)).unwrap_err();
    let d = e.diagnostic(&Neutral);
    assert_eq!(d.code, "expression_no_value");
    assert_eq!(
        d.headline,
        "`r` must be at least 0 in every row, and it is NaN in 2 of 8 rows, first in row 4: division of 0 by 0."
    );
    // A column without a bound takes the NaN, and the message states it.
    let (made, notes) = assigned("a / b", Some(&double)).unwrap();
    let OwnedColumn::Double(r) = made.columns().last().unwrap() else {
        panic!("a column of doubles")
    };
    assert!(r[3].is_nan() && r[5].is_nan());
    assert!(messages(&notes)[0].starts_with("`r` is NaN in 2 of 8 rows, first in row 4: "));
    // The first problem is the cell that is NaN in the table.
    let e = assigned("c * 1", Some(&bounded)).unwrap_err();
    assert_eq!(e.diagnostic(&Neutral).code, "value_problems");
}

#[test]
fn a_filter_states_where_its_condition_compares_nan() {
    let of = |text: &str| {
        let e = logic(text, ExprPlace::Filter);
        messages(&labs().filter(&e, &Settings::default()).unwrap().1).join("\n")
    };
    let detail = "A comparison with NaN is false, and `!=` is true";
    assert_eq!(
        of("a / b > 1"),
        format!(
            "`a / b > 1` compared NaN in 2 of 8 rows, first in row 4: division of 0 by 0. [comparison_nan]\n  {detail}\n  \
             Suggestion: to find these rows, use the condition `is_nan(a / b)`"
        )
    );
    let expected = "`sqrt(c) > 1` compared NaN in 3 of 8 rows, first in row 2. [comparison_nan]";
    assert!(of("sqrt(c) > 1").starts_with(expected));
    assert!(!of("is_nan(c) || c > 1").contains("comparison_nan"));
}

#[test]
fn a_pivot_states_the_cells_without_rows() {
    let e = logic("sum(a) / n()", ExprPlace::Calculation);
    let r = Aggregate {
        name: "r",
        expr: &e,
        ty: None,
    };
    let call = Pivot {
        aggregates: Some(&[r]),
        by: Some(&["b"]),
        names_from: "g",
        values_from: None,
        separator: "_",
        max_columns: 100,
        memory_limit: MemoryLimit::Unlimited,
        threads: 1,
    };
    let (_, notes) = labs().pivot(&call, None, &Settings::default()).unwrap();
    let all = messages(&notes).join("\n");
    let expected = "`r` is NaN in the cell without rows, where 0 was divided by 0.";
    assert!(all.contains(expected), "{all}");
}

/// A cell of a pivot without rows is missing for an aggregate that no rows leave without an
/// answer, which is `NaN` in a summary, and no message states it.
#[test]
fn a_mean_a_spread_and_a_correlation_are_missing_in_a_cell_without_rows() {
    for (text, expected) in [
        ("mean(a)", None),
        ("median(a)", None),
        ("quantile(a, 0.5)", None),
        ("sd(a)", None),
        ("variance(a)", None),
        ("cor(a, c)", None),
        ("max(a)", None),
        ("mean(a) + 1", None),
        ("coalesce(mean(a), 7) + sum(a)", Some(7.0)),
        // An aggregate of others reads the missing answer.
        ("max(coalesce(mean(a), 7), 1)", Some(7.0)),
        ("min(coalesce(sd(a), 7), 9)", Some(7.0)),
        ("sum(a)", Some(0.0)),
        ("n()", Some(0.0)),
    ] {
        let e = logic(text, ExprPlace::Calculation);
        let r = Aggregate {
            name: "r",
            expr: &e,
            ty: None,
        };
        let call = Pivot {
            aggregates: Some(&[r]),
            by: Some(&["b"]),
            names_from: "g",
            values_from: None,
            separator: "_",
            max_columns: 100,
            memory_limit: MemoryLimit::Unlimited,
            threads: 1,
        };
        let (made, notes) = labs().pivot(&call, None, &Settings::default()).unwrap();
        let is_expected = |c: &OwnedColumn| {
            (0..made.rows()).any(|i| match (c, expected) {
                (OwnedColumn::Double(x), None) => crate::access::is_na_real(x[i]),
                (OwnedColumn::Double(x), Some(y)) => x[i] == y,
                (OwnedColumn::Integer(x), Some(y)) => f64::from(x[i]) == y,
                _ => false,
            })
        };
        assert!(made.columns()[1..].iter().any(is_expected), "{text}");
        let all = messages(&notes).join("\n");
        assert!(!all.contains("in the cell without rows"), "{text}: {all}");
    }
}

#[test]
fn a_calculation_outside_a_table_names_its_operation() {
    let x = ArrayValue::array(OwnedColumn::Double(vec![0.0, 1.0, 0.0].into()));
    let of = |text: &str| {
        let e = logic(text, ExprPlace::Arrays);
        let made = ArrayValue::calculate(&e, &[("x", &x)], &Settings::default());
        let (_, notes) = made.unwrap_or_else(|e| panic!("{text}: {e:?}"));
        let first = |m: String| m.lines().next().unwrap_or_default().to_string();
        let all: Vec<_> = messages(&notes).into_iter().map(first).collect();
        all.join("\n").replace(" [calculation_nan]", "")
    };
    for (text, expected) in [
        ("0 / 0", "`0 / 0` is NaN: division of 0 by 0."),
        (
            "x / x",
            "`x / x` is NaN in 2 of 3 items, first in item 1: division of 0 by 0.",
        ),
        ("mean(x / x)", "`mean(x / x)` is NaN: division of 0 by 0."),
        ("if is_nan(mean(x / x)) { 0.0 } else { mean(x / x) }", ""),
        (
            "x / 0",
            "`x / 0` is NaN in 2 of 3 items, first in item 1: division of 0 by 0.",
        ),
        (
            "map(x, .x / .x)",
            "`.x / .x` is NaN in 2 of 3 items, first in item 1: division of 0 by 0.",
        ),
        (
            "mean(x / x, skip_missing = true)",
            "`mean(x / x, skip_missing = true)` is NaN: division of 0 by 0.",
        ),
    ] {
        assert_eq!(of(text), expected, "{text}");
    }
    // An infinite value is named, whether it is one value or an item.
    let values = ArrayValue::array(OwnedColumn::Double(vec![1.0, -INF].into()));
    let e = logic("y - y", ExprPlace::Arrays);
    let made = ArrayValue::calculate(&e, &[("y", &values)], &Settings::default());
    let all = messages(&made.unwrap().1).join("\n");
    let expected = "`y - y` is NaN in 1 of 2 items, in item 2: a calculation with an infinite value that has no result (`y` is -Inf).";
    assert!(all.starts_with(expected), "{all}");
}

/// A condition that is one comparison counts its rows in the evaluation that chooses them,
/// and any other in a second one: both state the same rows and cause, in every block.
#[test]
fn a_condition_counts_the_same_rows_alone_and_beside_another() {
    let n = 10_000;
    let mut x: Vec<f64> = (0..n).map(|i| f64::from((i % 7) as u8) - 1.0).collect();
    let nan = [5, 15, 16, 17, 4095, 4096, 4112, 8191, 9_983, 9_984, 9_999];
    let missing = [4, 14, 31, 4097, 9_998];
    nan.iter().for_each(|&i| x[i] = NAN);
    (missing.iter()).for_each(|&i| x[i] = f64::from_bits(crate::abi::NA_DOUBLE_BITS));
    let column = OwnedColumn::Double(x.into());
    let mut metadata = TableMetadata::builder(1);
    metadata.push(column.stored_type(), Default::default());
    let names = Arc::new(ColumnNames::from_iter(["x"]));
    let table = Table::new(n, names, vec![column], Arc::new(metadata.finish()));
    let table = table.unwrap();
    let filtered = |text: &str| {
        let e = logic(text, ExprPlace::Filter);
        let (made, notes) = table.filter(&e, &Settings::default()).unwrap();
        let kept: Vec<u64> = match &made.columns()[0] {
            OwnedColumn::Double(x) => x.iter().map(|x| x.to_bits()).collect(),
            _ => unreachable!(),
        };
        (kept, messages(&notes))
    };
    for text in [
        "x > 0.5",
        "x != 0.5",
        "0.5 >= x",
        "x == x",
        "x in [1.0, 2.0]",
        "sqrt(x) > 0.5",
        "x / x >= 1",
        "x > mean(x, skip_missing = true)",
        "(if x > 0 { 1.0 } else { 2.0 }) > 1.5",
        "(if is_nan(x) { 1.0 } else { sqrt(x) }) > (if x > 0 { 1.0 } else { 0.0 })",
        "(if x > 0 { x } else { sqrt(x) }) < 1.5",
    ] {
        let (kept, said) = filtered(text);
        // The second operand is the first one again.
        let (kept_beside, said_beside) = filtered(&format!("({text}) && ({text})"));
        assert_eq!(kept, kept_beside, "{text}");
        let places = |said: &[String]| -> Vec<String> {
            let first = said.iter().filter_map(|m| m.lines().next());
            let of = first.filter_map(|m| m.split_once("` compared NaN in "));
            of.map(|(_, at)| at.to_string()).collect()
        };
        assert_eq!(places(&said), places(&said_beside), "{text}");
        assert_eq!(places(&said).len(), 1, "{text}: {said:?}");
    }
}

/// An aggregate of a column finds a `NaN` of the table as it reads the cells, and one of a
/// calculation by the cause of each row: both state the same groups and causes.
#[test]
fn an_aggregate_of_a_column_states_what_that_of_a_calculation_does() {
    for f in ["sum", "mean", "sd", "variance", "median"] {
        for skip in ["", ", skip_missing = true"] {
            for by in [&[][..], &["g"], &["a"], &["g", "a"]] {
                for x in ["a", "b", "c"] {
                    let column = summarized(&format!("{f}({x}{skip})"), by);
                    let calculated = summarized(&format!("{f}({x} + 0{skip})"), by);
                    let calculated: Vec<String> = calculated
                        .iter()
                        .map(|m| m.replace(&format!("{x} + 0"), x))
                        .collect();
                    assert_eq!(column, calculated, "{f} of {x} by {by:?}");
                }
            }
        }
    }
}

/// A comparison within the operand of another one, evaluated for the cause of a `NaN`, adds
/// no place to the blocks after it.
#[test]
fn a_filter_counts_the_comparisons_of_each_block_alone() {
    let n = 1_025;
    let x = (0..n).map(|i| if i < 1_024 { NAN } else { 1.0 });
    let y = (0..n).map(|i| match i < 1_024 {
        true => -1.0,
        false => f64::from_bits(crate::abi::NA_DOUBLE_BITS),
    });
    let table = doubles(&[("x", x.collect()), ("y", y.collect())]);
    let condition = "mean(if x > 0 { 1.0 } else { sqrt(y) }) > y";
    let e = logic(condition, ExprPlace::Filter);
    let (_, notes) = table.filter(&e, &Settings::default()).unwrap();
    let said = messages(&notes).join("\n");
    assert!(!said.contains("2,048"), "{said}");
    assert!(said.contains("1,024"), "{said}");
}

/// A table of the columns of doubles `columns`.
fn doubles(columns: &[(&str, Vec<f64>)]) -> Table {
    let mut metadata = TableMetadata::builder(columns.len());
    let held = columns.iter().map(|(_, x)| {
        let column = OwnedColumn::Double(x.clone().into());
        metadata.push(column.stored_type(), Default::default());
        column
    });
    let held: Vec<OwnedColumn> = held.collect();
    let names = Arc::new(ColumnNames::from_iter(columns.iter().map(|(k, _)| *k)));
    let rows = columns[0].1.len();
    Table::new(rows, names, held, Arc::new(metadata.finish())).unwrap()
}

/// The first messages' lines of the summary `text` of the column `x` of the cells `x`.
fn said_of(x: &[f64], text: &str) -> Vec<String> {
    let table = doubles(&[("x", x.to_vec())]);
    let e = logic(text, ExprPlace::Calculation);
    let aggregates = [Aggregate {
        name: "a",
        expr: &e,
        ty: None,
    }];
    let (_, notes) = table
        .summarize(&aggregates, &[], &Settings::default())
        .unwrap();
    messages(&notes)
}

#[test]
fn first_and_last_state_the_comparison_of_the_row_that_gives_their_value() {
    let missing = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
    for (x, text, is_stated) in [
        (&[1.0, NAN][..], "first(x > 0)", false),
        (&[NAN, 1.0], "first(x > 0)", true),
        (&[NAN, 1.0], "last(x > 0)", false),
        (&[1.0, NAN], "last(x > 0)", true),
        (&[missing, NAN], "first(x > 0, skip_missing = true)", true),
        (&[NAN, missing], "last(x > 0, skip_missing = true)", true),
        (
            &[1.0, missing, NAN],
            "first(x > 0, skip_missing = true)",
            false,
        ),
    ] {
        let said = said_of(x, text);
        assert_eq!(!said.is_empty(), is_stated, "{text} of {x:?}: {said:?}");
    }
}

/// The root of -1 is `NaN`, whose power by 0 is the number 1, so that the deviation has one
/// number.
#[test]
fn a_number_made_of_a_nan_is_no_cause() {
    let said = said_of(&[-1.0], "sd(sqrt(x) ^ 0)").join("\n");
    assert!(said.contains("fewer than two numbers"), "{said}");
    assert!(!said.contains("square root"), "{said}");
}
