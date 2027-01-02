//! The conditions of an assertion over tables of every kind of column, and what a failure says.

use std::sync::Arc;

use super::{ColumnNames, FactorColumn, OwnedColumn, OwnedView, Table};
use crate::access::ColumnFacts;
use crate::assertion::{AssertedCondition, NotTested, Tested, Written, check_conditions};
use crate::diagnostic::assertion::{AssertionFailed, untested};
use crate::ir::{ColumnDef, Logic, RuleDef};
use crate::metadata::TableMetadata;
use crate::problem::R8Syntax;
use crate::report::{Kind, Texts, check_rules, check_table};
use crate::rules::fault::ExprPlace;
use crate::rules::parse::parse;
use crate::rules::session::NoSession;
use crate::rules::{NoLookup, Shown, Tally};

fn expr(text: &str) -> Logic {
    parse(text, ExprPlace::Filter, &NoSession).unwrap()
}

fn rule(text: &str) -> RuleDef {
    RuleDef {
        id: None,
        invariant: expr(text),
        when: None,
        description: None,
        inherited_from: None,
    }
}

fn condition(text: &str) -> AssertedCondition {
    AssertedCondition {
        rule: rule(text),
        written: None,
    }
}

/// The first `rows` of 8 patients: `age` is below 18 in two rows, `crp` is missing in two and
/// above 200 in one, and `arm` and `visit` are missing in the last row.
fn cohort(rows: usize, sensitive: &[&str]) -> Table {
    let na = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
    let ages = [40.0, 16.0, 61.0, 17.0, 52.0, 33.0, 28.0, 70.0];
    let crps = [1.5, na, 210.0, 3.0, na, 8.0, 2.0, 4.0];
    let arms = [1, 2, 1, 2, 1, 2, 1, i32::MIN];
    let levels = ["control", "treated"].map(Box::from).into();
    let visits = [0, 1, 2, 3, 4, 5, 6, i32::MIN].map(|d| if d < 0 { d } else { 18_000 + d });
    let ids = ["a", "b", "c", "d", "e", "f", "g", "h"].map(Some);
    let columns = vec![
        OwnedColumn::Character(ids[..rows].iter().copied().collect()),
        OwnedColumn::Double(ages[..rows].to_vec().into()),
        OwnedColumn::Double(crps[..rows].to_vec().into()),
        OwnedColumn::Factor(
            FactorColumn::new(arms[..rows].to_vec().into(), levels, false).unwrap(),
        ),
        OwnedColumn::Date(visits[..rows].to_vec().into()),
    ];
    let names = ["id", "age", "crp", "arm", "visit"];
    let mut metadata = TableMetadata::builder(columns.len());
    for (c, name) in columns.iter().zip(names) {
        let facts = ColumnFacts {
            sensitive: sensitive.contains(&name),
            ..Default::default()
        };
        metadata.push(c.stored_type(), facts);
    }
    let names = Arc::new(ColumnNames::from_iter(names));
    Table::new(rows, names, columns, Arc::new(metadata.finish())).unwrap()
}

fn tested(x: &Table, conditions: &[AssertedCondition]) -> Tested {
    check_conditions(OwnedView::new(x), Some(&[]), conditions, &NoLookup).unwrap()
}

/// The message of `conditions` over `x`, or `None` where they hold.
fn message(x: &Table, conditions: &[AssertedCondition]) -> Option<String> {
    let found = tested(x, conditions);
    let failed = AssertionFailed {
        table: Some("cohort"),
        rows: found.rows,
        conditions,
        tallies: &found.tallies,
        places: &[],
    };
    (failed.failed().next().is_some()).then(|| failed.record(&R8Syntax).render(&R8Syntax))
}

/// Checks the lines after the headline of the message of one condition.
#[track_caller]
fn assert_lines(x: &Table, text: &str, lines: &[&str]) {
    let found = message(x, &[condition(text)]).expect("a condition that fails");
    let mut found = found.lines().map(str::trim);
    assert_eq!(
        found.next(),
        Some("`cohort` failed the condition of this block. [assertion_failed]")
    );
    assert_eq!(found.collect::<Vec<_>>(), lines);
}

#[test]
fn a_condition_that_is_true_in_every_row_holds() {
    let x = cohort(8, &[]);
    for text in [
        "age >= 16",
        "n() == 8",
        "mean(age) > 18",
        "is_missing(crp) || crp < 300",
        "row_number() <= 8",
        "n_distinct(id) == n()",
    ] {
        assert_eq!(message(&x, &[condition(text)]), None, "{text}");
    }
}

#[test]
fn rows_where_a_condition_is_false_are_named_with_their_values() {
    let x = cohort(8, &[]);
    assert_lines(
        &x,
        "age >= 18",
        &[
            "Received: `age >= 18` is false in 2 of 8 rows: rows 2 (`age` 16) and 4 (`age` 17)",
            "Suggestion: show these rows with `cohort |> filter(!(age >= 18))`",
        ],
    );
    // At most five rows are named, and the others are counted.
    let found = message(&x, &[condition("age > 100")]).unwrap();
    assert!(
        found.contains("in 8 of 8 rows: rows 1 (`age` 40), 2 (`age` 16), 3 (`age` 61), 4 (`age` 17), 5 (`age` 52), and 3 others"),
        "{found}"
    );
    // The number of a row is of the row, although no cell is read.
    let found = message(&x, &[condition("row_number() <= 7")]).unwrap();
    assert!(found.contains("is false in 1 of 8 rows: row 8"), "{found}");
    assert!(found.contains("show this row with"), "{found}");
}

#[test]
fn rows_where_a_condition_is_missing_fail_it() {
    let x = cohort(8, &[]);
    assert_lines(
        &x,
        "crp < 300",
        &[
            "Received: `crp < 300` is missing in 2 of 8 rows because `crp` is missing in them: rows 2 and 5",
            "Suggestion: show these rows with `cohort |> filter(is_missing(crp))`;",
            "accept missing values with the condition `is_missing(crp) || crp < 300`",
        ],
    );
    assert_lines(
        &x,
        "crp < 200",
        &[
            "Received: `crp < 200` is false in 1 of 8 rows: row 3 (`crp` 210); it is missing in 2 rows because `crp` is missing in them: rows 2 and 5",
            "Suggestion: show these rows with `cohort |> filter(!(crp < 200) || is_missing(crp))`;",
            "accept missing values with the condition `is_missing(crp) || crp < 200`",
        ],
    );
}

/// The condition that a message suggests accepts the rows where the condition was missing.
#[test]
fn the_condition_that_accepts_missing_values_holds() {
    let x = cohort(8, &[]);
    assert!(message(&x, &[condition("crp < 300")]).is_some());
    assert_eq!(
        message(&x, &[condition("is_missing(crp) || crp < 300")]),
        None
    );
}

#[test]
fn categorical_and_date_cells_are_shown_as_r8_writes_them() {
    let x = cohort(8, &[]);
    let found = message(&x, &[condition("arm == \"control\"")]).unwrap();
    assert!(found.contains("2 (`arm` \"treated\")"), "{found}");
    assert!(
        found.contains("because `arm` is missing in it: row 8"),
        "{found}"
    );
    let found = message(&x, &[condition("visit < parse_date(\"2019-04-19\")")]).unwrap();
    assert!(found.contains("(`visit` 2019-04-19)"), "{found}");
    assert!(
        found.contains("because `visit` is missing in it: row 8"),
        "{found}"
    );
}

#[test]
fn rows_where_a_condition_has_no_value_state_the_cause() {
    let x = cohort(4, &[]);
    assert_lines(
        &x,
        "log(age - 20) > 0",
        &[
            "Received: `log(age - 20) > 0` has no value in 2 of 4 rows because of the logarithm of a negative number: rows 2 (`age` 16) and 4 (`age` 17)",
            "Suggestion: keep the rows where it has a value with `filter()`, save them under a name, and write that name after `assert`",
        ],
    );
}

/// A row without a value is named although more rows than are named are false before it.
#[test]
fn each_way_to_fail_names_its_own_rows() {
    let x = cohort(8, &[]);
    let found = message(&x, &[condition("(age - 70) / (age - 70) > 1")]).unwrap();
    assert!(found.contains("is false in 7 of 8 rows"), "{found}");
    assert!(
        found.contains("it has no value in 1 row because of division of 0 by 0: row 8 (`age` 70)"),
        "{found}"
    );
}

#[test]
fn a_condition_of_whole_columns_is_tested_once() {
    let x = cohort(8, &[]);
    assert_lines(
        &x,
        "n() >= 100",
        &["Received: `n() >= 100` is false: `n()` is 8"],
    );
    assert_lines(
        &x,
        "mean(crp) < 200",
        &[
            "Received: `mean(crp) < 200` is missing because `crp` has missing values",
            "Suggestion: leave out the missing values with `mean(crp, skip_missing = true)`",
        ],
    );
}

#[test]
fn a_table_without_rows_is_tested_by_whole_columns_alone() {
    let x = cohort(0, &[]);
    let conditions = [condition("n() > 0"), condition("age >= 18")];
    let found = tested(&x, &conditions);
    assert_eq!((found.tallies[0].checked, found.tallies[0].failed), (1, 1));
    assert!(found.tallies[1].is_true() && found.tallies[1].checked == 0);
    let note = |rows, k: std::ops::Range<usize>| {
        let (c, t) = (&conditions[k.clone()], &found.tallies[k]);
        untested("cohort", rows, c, t, &R8Syntax).map(|d| d.render(&R8Syntax))
    };
    assert_eq!(
        note(0, 0..2).as_deref(),
        Some(
            "`cohort` has no rows, so `age >= 18` was not tested and counts as met. [assertion_untested]"
        )
    );
    assert_eq!(note(0, 0..1), None);
    assert_eq!(note(3, 0..2), None);
}

#[test]
fn the_values_of_a_sensitive_column_stay_out_of_the_message() {
    let x = cohort(8, &["age"]);
    assert_lines(
        &x,
        "age >= 18",
        &[
            "Received: `age >= 18` is false in 2 of 8 rows: rows 2 and 4; `age` is marked sensitive, so its values are not shown",
            "Suggestion: show these rows with `cohort |> filter(!(age >= 18))`",
        ],
    );
    // What a condition computes of the column stays out too.
    for text in ["mean(age) < 18", "age + 1000 < 18", "max(age) == 3"] {
        let found = message(&x, &[condition(text)]).unwrap();
        for value in ["1016", "1040", "is 70", "39.625"] {
            assert!(!found.contains(value), "{found}");
        }
        let shown = message(&cohort(8, &[]), &[condition(text)]).unwrap();
        assert!(
            ["1016", "is 70", "39.625"]
                .iter()
                .any(|v| shown.contains(v)),
            "{shown}"
        );
    }
}

#[test]
fn several_failures_stand_in_one_message() {
    let x = cohort(8, &[]);
    let mut adult = condition("age >= 18");
    adult.rule.description = Some("Patients are adults.".into());
    let conditions = [adult, condition("n() > 0"), condition("n() >= 100")];
    let found = tested(&x, &conditions);
    let places = ["   31 |   @adult", "", "   33 |   n() >= 100"].map(String::from);
    let failed = AssertionFailed {
        table: Some("cohort"),
        rows: found.rows,
        conditions: &conditions,
        tallies: &found.tallies,
        places: &places,
    };
    assert_eq!(
        failed.record(&R8Syntax).render(&R8Syntax),
        "`cohort` failed 2 of the 3 conditions of this block. [assertion_failed]
   31 |   @adult
    Patients are adults.
    Received: `age >= 18` is false in 2 of 8 rows: rows 2 (`age` 16) and 4 (`age` 17)
  Suggestion: show these rows with `cohort |> filter(!(age >= 18))`
   33 |   n() >= 100
    Received: `n() >= 100` is false: `n()` is 8"
    );
}

#[test]
fn a_rule_keeps_its_when() {
    let x = cohort(8, &[]);
    let mut c = condition("crp < 5");
    c.rule.when = Some(expr("age > 60"));
    let found = message(&x, &[c]).unwrap();
    assert!(
        found.contains("`crp < 5`, when `age > 60`, is false in 1 of 8 rows: row 3 ("),
        "{found}"
    );
    assert!(found.contains("filter(age > 60 && !(crp < 5))"), "{found}");
}

/// `!w || c` fails in the rows where `c` with `when = w` does, in each of the nine cases of
/// true, false, and missing. Where `w` is missing and `c` is true, it is true, and the rule
/// with `when` is missing.
#[test]
fn a_when_in_the_condition_fails_in_the_same_rows() {
    let na = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
    let w = [1.0, 1.0, 1.0, 0.0, 0.0, 0.0, na, na, na];
    let c = [1.0, 0.0, na, 1.0, 0.0, na, 1.0, 0.0, na];
    let columns = [w, c].map(|x| OwnedColumn::Double(x.to_vec().into()));
    let mut metadata = TableMetadata::builder(columns.len());
    for x in &columns {
        metadata.push(x.stored_type(), ColumnFacts::default());
    }
    let names = Arc::new(ColumnNames::from_iter(["w", "c"]));
    let x = Table::new(9, names, columns.into(), Arc::new(metadata.finish())).unwrap();
    let mut with_when = condition("c > 0");
    with_when.rule.when = Some(expr("w > 0"));
    let found = tested(&x, &[with_when, condition("!(w > 0) || c > 0")]);
    let rows = |t: &Tally| t.found.iter().map(|(at, ..)| *at).collect::<Vec<_>>();
    let [a, b] = &found.tallies[..] else {
        panic!("two tallies")
    };
    assert_eq!((rows(a), a.errors), (vec![Some(1)], 0));
    assert_eq!((rows(b), b.errors), (vec![Some(1)], 0));
    assert_eq!(a.missing_rows, [2, 6, 7, 8]);
    assert_eq!(b.missing_rows, [2, 7, 8]);
}

/// A condition that names a value is shown as its user wrote it, and not with the value.
#[test]
fn a_condition_is_shown_as_it_was_written() {
    let x = cohort(8, &[]);
    let written = |text: &str, of: &str, operands: &[&str]| AssertedCondition {
        written: Some(Written {
            condition: of.into(),
            operands: operands.iter().map(|x| x.to_string()).collect(),
        }),
        ..condition(text)
    };
    let c = written("age >= 18", "age >= @adult_age", &["age", "@adult_age"]);
    let found = message(&x, &[c]).unwrap();
    assert!(
        found.contains("`age >= @adult_age` is false in 2 of 8 rows"),
        "{found}"
    );
    assert!(found.contains("filter(!(age >= @adult_age))"), "{found}");
    let c = written(
        "n() >= 0.5 * 100",
        "n() >= 0.5 * @all",
        &["n()", "0.5 * @all"],
    );
    let found = message(&x, &[c]).unwrap();
    assert!(
        found.contains("`n() >= 0.5 * @all` is false: `n()` is 8 and `0.5 * @all` is 50"),
        "{found}"
    );
}

/// The conditions over values, whose tallies a host makes.
#[test]
fn a_condition_over_values_names_them() {
    let conditions = [condition("mean_crp < 200")];
    let message = |tally: Tally| {
        let failed = AssertionFailed {
            table: None,
            rows: 0,
            conditions: &conditions,
            tallies: &[tally],
            places: &[],
        };
        failed.record(&R8Syntax).render(&R8Syntax)
    };
    let read = |x| crate::rules::Diagnosis {
        fields: vec![(vec![crate::problem::Segment::Field("mean_crp".into())], x)],
        ..Default::default()
    };
    let of = |failed, missing, x| Tally {
        checked: 1,
        failed,
        missing,
        found: vec![(None, None, read(x))],
        ..Default::default()
    };
    assert_eq!(
        message(of(1, 0, Shown::Number("212.5".into()))),
        "The values failed the condition of this block. [assertion_failed]
    Received: `mean_crp < 200` is false: `mean_crp` is 212.5"
    );
    let found = message(of(0, 1, Shown::Missing));
    assert!(
        found.contains("is missing because `mean_crp` is missing"),
        "{found}"
    );
}

#[test]
fn a_condition_that_does_not_fit_the_table_is_refused_by_its_place() {
    let x = cohort(8, &[]);
    let conditions = [condition("age > 0"), condition("agee > 0")];
    let refused = check_conditions(OwnedView::new(&x), Some(&[]), &conditions, &NoLookup);
    match refused {
        Err(NotTested::Condition(1, errors)) => assert_eq!(errors[0].code, "rule_field"),
        other => panic!("{other:?}"),
    }
}

/// A report reads a rule of whole columns in a table without rows, reads a rule of the
/// numbers of the rows in each row, and lists the first problems whatever their kind.
#[test]
fn a_report_reads_rules_as_an_assertion_does() {
    let check = |rows, text: &str, limit| {
        let x = cohort(rows, &[]);
        let rules = [rule(text)];
        let (_, mut lines) =
            check_rules(OwnedView::new(&x), Some(&[]), &rules, &NoLookup, limit).unwrap();
        let line = lines.remove(0);
        let texts = Texts::of::<ColumnDef>(std::slice::from_ref(&line), &rules, &[], &R8Syntax);
        (line, texts)
    };
    let (line, texts) = check(0, "n() > 0", 5);
    assert_eq!((line.checked, line.failed), (1, 1));
    assert_eq!((texts.problems.len(), line.problems[0].row), (1, None));
    let (line, _) = check(0, "age > 100", 5);
    assert_eq!((line.checked, line.failed), (0, 0));
    let (line, _) = check(8, "row_number() <= 6", 5);
    assert_eq!((line.checked, line.failed), (8, 2));
    let (line, _) = check(8, "rank(age) <= 7", 5);
    assert_eq!((line.checked, line.failed), (8, 1));
    // Rows 1 to 7 are false, and row 8 is an error.
    let (line, _) = check(8, "(age - 70) / (age - 70) > 1", 3);
    let kinds: Vec<_> = (line.problems.iter())
        .map(|p| (p.row, matches!(p.kind, Kind::Violation(_))))
        .collect();
    assert_eq!(kinds, [(Some(0), true), (Some(1), true), (Some(2), true)]);
    // The rows where a rule is missing are counted and are no problem.
    let (line, _) = check(8, "crp < 300", 5);
    assert_eq!((line.missing, line.failed, line.problems.len()), (2, 0, 0));
}

/// A rule of a type holds over no rows, in a value of the type and in its report.
#[test]
fn a_rule_of_a_type_holds_over_no_rows() {
    let x = cohort(0, &[]);
    let rules = [rule("age > 100")];
    let columns: [ColumnDef; 0] = [];
    let unit = |_: &str| None;
    let view = OwnedView::new(&x);
    let (rows, lines) =
        check_table(view, Some(&[]), &unit, &columns, true, &rules, &NoLookup, 5).unwrap();
    let line = lines.last().unwrap();
    assert_eq!((rows, line.checked, line.failed), (0, 0, 0));
}
