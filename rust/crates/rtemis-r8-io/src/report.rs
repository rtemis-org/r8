//! The report of a file against a type: the cells that do not read, merged into
//! the rules and the problems of the check of the columns that were read.

use std::collections::{HashMap, HashSet};

use rtemis_r8::report::LineKind;

use crate::read::Kind;

/// What a problem of the kind `unread` states of a cell of a column of `kind`:
/// `must be a number`.
pub fn unread_message(kind: &Kind) -> &'static str {
    match kind {
        Kind::Logical => "must be a logical",
        Kind::Integer => "must be an integer",
        Kind::Double => "must be a number",
        Kind::Date => "must be a date, such as 2024-01-31",
        Kind::DateTime => "must be a date-time, such as 2024-01-31T10:00:00Z",
        Kind::Civil => "must be a civil date-time, such as 2024-01-31 10:00:00",
        Kind::Factor { .. } | Kind::FactorOpen { .. } => "must be one of the levels",
        Kind::Text | Kind::Infer | Kind::Smart => "must be a string",
    }
}

/// A problem of the check: its rule, which of a rule and a column it is of, and
/// its row.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CheckedProblem<'a> {
    /// The rule, a column's name for the check of its type.
    pub rule: &'a str,
    /// Whether the problem is a rule's or a column's.
    pub kind: LineKind,
    /// The row; `None` for a problem of no row.
    pub row: Option<u64>,
}

/// A column with cells that do not read.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnreadCells<'a> {
    /// The column, whose name is that of the rule of its type.
    pub column: &'a str,
    /// The number of its cells that do not read, of which a
    /// read may list fewer.
    pub cells: u64,
    /// Whether its type admits missing cells.
    pub optional: bool,
}

/// How the cells that do not read enter the report.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct Merged {
    /// The failures that each rule gains, by the rules' order.
    pub failed: Vec<u64>,
    /// The places of the report's problems, in its order: below the number of
    /// the check's problems one of those, and from it on a listed cell.
    pub problems: Vec<usize>,
}

/// Merges the listed `cells` that do not read, each a column and a row, into
/// the check's `problems` of `rules`.
///
/// The check reads such a cell as missing. A column whose type admits missing
/// cells passes there, so its rule gains the column's cells that do not read;
/// another column counts them as failed already. A problem of a column in the
/// row of such a cell is that of the missing cell, which the cell's problem
/// replaces; one of a rule stays, since the rule has its own answer there. The
/// problems are in the order of the rules, then of the rows, at most `limit`
/// for each. A rule may have the name of a column, which its kind tells from it.
pub fn merge_unread(
    rules: &[(&str, LineKind)],
    problems: &[CheckedProblem<'_>],
    unread: &[UnreadCells<'_>],
    cells: &[(&str, u64)],
    limit: usize,
) -> Merged {
    // The first place of each name and kind.
    let mut place: HashMap<(&str, LineKind), usize> = HashMap::new();
    for (i, r) in rules.iter().enumerate() {
        place.entry(*r).or_insert(i);
    }
    let mut failed = vec![0; rules.len()];
    for u in unread.iter().filter(|u| u.optional) {
        if let Some(&at) = place.get(&(u.column, LineKind::Column)) {
            failed[at] += u.cells;
        }
    }
    let listed: HashSet<(&str, u64)> = cells.iter().copied().collect();
    let of_missing = |p: &CheckedProblem<'_>| {
        p.kind == LineKind::Column && p.row.is_some_and(|row| listed.contains(&(p.rule, row)))
    };
    let last = rules.len();
    let place_of = |name: &str, kind| place.get(&(name, kind)).copied().unwrap_or(last);
    // The rule's place, the row, and the problem's place; a problem of no row
    // comes after those of its rule.
    let mut at: Vec<(usize, u64, usize)> = problems
        .iter()
        .enumerate()
        .filter(|(_, p)| !of_missing(p))
        .map(|(i, p)| (place_of(p.rule, p.kind), p.row.unwrap_or(u64::MAX), i))
        .chain(cells.iter().enumerate().map(|(i, (column, row))| {
            (place_of(column, LineKind::Column), *row, problems.len() + i)
        }))
        .collect();
    at.sort_unstable();
    let mut taken = vec![0; last + 1];
    let problems = at
        .into_iter()
        .filter(|(rule, _, _)| {
            taken[*rule] += 1;
            taken[*rule] <= limit
        })
        .map(|(_, _, i)| i)
        .collect();
    Merged { failed, problems }
}

#[cfg(test)]
mod tests {
    use super::LineKind::{Column, Rule};
    use super::*;

    fn problem(rule: &str, kind: LineKind, row: u64) -> CheckedProblem<'_> {
        CheckedProblem {
            rule,
            kind,
            row: Some(row),
        }
    }

    fn unread(column: &str, cells: u64, optional: bool) -> UnreadCells<'_> {
        UnreadCells {
            column,
            cells,
            optional,
        }
    }

    #[test]
    fn a_cell_that_does_not_read_replaces_its_missing_cell() {
        let problems = [
            problem("a", Column, 2),
            problem("a", Column, 3),
            problem("order", Rule, 2),
        ];
        let merged = merge_unread(
            &[("a", Column), ("b", Column), ("order", Rule)],
            &problems,
            &[unread("a", 1, false), unread("b", 5, true)],
            &[("a", 2), ("b", 1)],
            10,
        );
        // The rule of `a` counted its missing cell; that of `b` gains every
        // cell, of which one is listed.
        assert_eq!(merged.failed, [0, 5, 0]);
        assert_eq!(merged.problems, [3, 1, 4, 2]);
    }

    #[test]
    fn each_rule_lists_its_first_rows() {
        let problems = [
            problem("a", Column, 9),
            CheckedProblem {
                rule: "a",
                kind: Column,
                row: None,
            },
        ];
        let cells = [("a", 4), ("a", 1)];
        let merged = |limit| {
            let of = [unread("a", 2, true)];
            merge_unread(&[("a", Column)], &problems, &of, &cells, limit).problems
        };
        assert_eq!(merged(10), [3, 2, 0, 1]);
        assert_eq!(merged(2), [3, 2]);
        assert!(merged(0).is_empty());
    }

    /// The cells of a column enter the count of the column's rule, and not
    /// that of a rule of its name.
    #[test]
    fn a_rule_named_as_a_column_gains_no_cell() {
        let problems = [problem("a", Rule, 2), problem("a", Rule, 4)];
        let of = [unread("a", 1, true)];
        let merged = merge_unread(
            &[("a", Column), ("b", Column), ("a", Rule)],
            &problems,
            &of,
            &[("a", 3)],
            10,
        );
        assert_eq!(merged.failed, [1, 0, 0]);
        assert_eq!(merged.problems, [2, 0, 1]);
    }

    /// A rule that has the name of a column has a limit of its own, and keeps
    /// its problem in the row of a cell that does not read.
    #[test]
    fn a_rule_named_as_a_column_keeps_its_problems() {
        let problems = [
            problem("a", Column, 1),
            problem("a", Column, 2),
            problem("a", Rule, 3),
            problem("a", Rule, 4),
        ];
        let of = [unread("a", 1, true)];
        let merged = |limit| {
            merge_unread(
                &[("a", Column), ("a", Rule)],
                &problems,
                &of,
                &[("a", 3)],
                limit,
            )
        };
        assert_eq!(merged(10).problems, [0, 1, 4, 2, 3]);
        assert_eq!(merged(1).problems, [0, 2]);
    }
}
