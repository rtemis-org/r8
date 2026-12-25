//! The report of a file against a type: the cells that do not read, merged into
//! the rules and the problems of the check of the columns that were read.

use std::collections::{HashMap, HashSet};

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
        Kind::Text | Kind::Infer | Kind::Smart => "must be a text",
    }
}

/// A problem of the check: its rule, the columns that it names, and its row.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CheckedProblem<'a> {
    /// The rule, a column's name for the check of its type.
    pub rule: &'a str,
    /// The columns.
    pub columns: &'a str,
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
/// another column counts them as failed already. A problem of a column's own
/// rule in the row of such a cell is that of the missing cell, which the cell's
/// problem replaces. The problems are in the order of the rules, then of the
/// rows, at most `limit` for a rule. A column's rule is the first of its name,
/// since the columns come before the rules, one of which may have the name of a
/// column; the problems of the two are listed together.
pub fn merge_unread(
    rules: &[&str],
    problems: &[CheckedProblem<'_>],
    unread: &[UnreadCells<'_>],
    cells: &[(&str, u64)],
    limit: usize,
) -> Merged {
    let mut place: HashMap<&str, usize> = HashMap::new();
    for (i, r) in rules.iter().enumerate() {
        place.entry(r).or_insert(i);
    }
    let mut failed = vec![0; rules.len()];
    for u in unread.iter().filter(|u| u.optional) {
        if let Some(&at) = place.get(u.column) {
            failed[at] += u.cells;
        }
    }
    let listed: HashSet<(&str, u64)> = cells.iter().copied().collect();
    let of_missing = |p: &CheckedProblem<'_>| {
        p.rule == p.columns && p.row.is_some_and(|row| listed.contains(&(p.rule, row)))
    };
    let last = rules.len();
    // The rule's place, the row, and the problem's place; a problem of no row
    // comes after those of its rule.
    let mut at: Vec<(usize, u64, usize)> = problems
        .iter()
        .enumerate()
        .filter(|(_, p)| !of_missing(p))
        .map(|(i, p)| (p.rule, p.row.unwrap_or(u64::MAX), i))
        .chain(
            cells
                .iter()
                .enumerate()
                .map(|(i, (column, row))| (*column, *row, problems.len() + i)),
        )
        .map(|(rule, row, i)| (place.get(rule).copied().unwrap_or(last), row, i))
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
    use super::*;

    fn problem<'a>(rule: &'a str, columns: &'a str, row: u64) -> CheckedProblem<'a> {
        CheckedProblem {
            rule,
            columns,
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
            problem("a", "a", 2),
            problem("a", "a", 3),
            problem("order", "a, b", 2),
        ];
        let merged = merge_unread(
            &["a", "b", "order"],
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
            problem("a", "a", 9),
            CheckedProblem {
                rule: "a",
                columns: "a",
                row: None,
            },
        ];
        let cells = [("a", 4), ("a", 1)];
        let merged = |limit| {
            let of = [unread("a", 2, true)];
            merge_unread(&["a"], &problems, &of, &cells, limit).problems
        };
        assert_eq!(merged(10), [3, 2, 0, 1]);
        assert_eq!(merged(2), [3, 2]);
        assert!(merged(0).is_empty());
    }

    /// The cells of a column enter the count of the column's rule, and not
    /// that of a rule of its name.
    #[test]
    fn a_rule_named_as_a_column_gains_no_cell() {
        let problems = [problem("a", "b", 2), problem("a", "b", 4)];
        let of = [unread("a", 1, true)];
        let merged = merge_unread(&["a", "b", "a"], &problems, &of, &[("a", 3)], 10);
        assert_eq!(merged.failed, [1, 0, 0]);
        assert_eq!(merged.problems, [0, 2, 1]);
    }
}
