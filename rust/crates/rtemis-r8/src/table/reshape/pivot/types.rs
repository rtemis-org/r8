//! The messages of a pivot beside its result: the new columns that store the
//! optional form of their sources' types (`pivot_types`), and the id columns
//! that a call without `by` takes (`pivot_by_default`).
//!
//! A cell that no row gives is missing where the call gives no `fill`, or,
//! with aggregates, takes the entry's aggregate of no rows, which is missing
//! for every entry but `n()`, `count()`, `sum()`, `n_distinct()`, and
//! `na_count()`. A new column that holds such a cell stores the optional form
//! of the type of its value column, or of its entry where the entry states a
//! type that admits no missing cell. The message lists those columns, by
//! value column or entry, with the two types. It is of the severity `info`
//! and the kind `types`, whose condition class is `r8_types`:
//!
//! ```text
//! `v2` and `v3` can hold missing values: a cell that no row gives is missing. [pivot_types]
//!   `v2` and `v3` of `sbp`: double [0, 300] to option(double [0, 300])
//!   `fill` gives those cells a value, and the columns keep their types.
//! ```
//!
//! Where a column of a count or a sum has such a cell too, the message names it:
//!
//! ```text
//! `top_b` can hold missing values: a cell that no row gives is missing in it, and 0 in `n_b`. [pivot_types]
//! ```
//!
//! A call without `by` takes as id columns every column outside
//! `names_from`, `values_from`, and the columns that `aggregates` reads, in
//! the order of `x`. The message names them, counts the rows of the result,
//! and repeats the call with `by` stated. It is of the severity `info` and the
//! kind `default`, whose condition class is `r8_default`:
//!
//! ```text
//! The pivot is by `patient_id` and `sex`, the columns outside `names_from` and `values_from`. [pivot_by_default]
//!   rows: 3, from 12 rows of `x`
//!   Suggestion: r8pivot(x, names_from = "test", values_from = "value", by = c("patient_id", "sex")) states the id columns
//! ```
//!
//! A host raises each after each pivot that gives it, under the throttle of
//! its kind, and one message for the calls that its command counted.

use crate::diagnostic::call::{CallExpr, call, reference};
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::ir::FieldType;
use crate::ir::notation::column_notation;
use crate::message::{group_digits, pluralize};
use crate::problem::{Syntax, and_list, hides_content};

/// A new column whose type is the optional form of its source's type.
#[derive(Debug, Clone, PartialEq)]
pub struct TypeChange {
    /// The new column.
    pub column: String,
    /// Its value column or entry of aggregates.
    pub value: String,
    /// The source's type.
    pub from: FieldType,
    /// The new column's type.
    pub to: FieldType,
}

/// The new columns of one pivot whose types are the optional form of their
/// sources' types.
#[derive(Debug, Clone, PartialEq)]
pub struct PivotTypes {
    /// The qualified name of the function, `R8::pivot`.
    pub function: String,
    /// The new columns, in the order of the result.
    pub changes: Vec<TypeChange>,
    /// The new columns of a count or a sum with a cell that no row gives, which is 0, in
    /// the order of the result.
    pub zero: Vec<String>,
    /// Whether the table's type marks a column `sensitive`, which an entry of
    /// aggregates may read.
    pub sensitive: bool,
}

impl PivotTypes {
    /// Whether no new column's type changes.
    pub fn is_empty(&self) -> bool {
        self.changes.is_empty()
    }

    /// The message, `None` where no new column's type changes.
    pub fn record(&self, s: &dyn Syntax) -> Option<Diagnostic> {
        if self.is_empty() {
            return None;
        }
        // The name of a new column is a cell.
        let new_columns = |names: &[String]| match hides_content(s) {
            true => pluralize(names.len() as u64, "new column", "new columns"),
            false => listed(names),
        };
        let names: Vec<String> = self.changes.iter().map(|c| s.name(&c.column)).collect();
        let zero: Vec<String> = self.zero.iter().map(|c| s.name(c)).collect();
        let (columns, those) = (new_columns(&names), counted_word(names.len()));
        let headline = match zero.len() {
            0 => format!("{columns} can hold missing values: a cell that no row gives is missing."),
            _ => format!(
                "{columns} can hold missing values: a cell that no row gives is missing in {those}, and 0 in {}.",
                new_columns(&zero)
            ),
        };
        // One line for each source and pair of types, in order of first
        // appearance.
        let mut lines: Vec<(&str, &FieldType, &FieldType, Vec<String>)> = Vec::new();
        for c in &self.changes {
            match lines
                .iter_mut()
                .find(|(v, f, t, _)| *v == c.value && **f == c.from && **t == c.to)
            {
                Some((_, _, _, columns)) => columns.push(s.name(&c.column)),
                None => lines.push((&c.value, &c.from, &c.to, vec![s.name(&c.column)])),
            }
        }
        let mut detail: Vec<String> = lines
            .iter()
            .map(|(v, from, to, columns)| {
                format!(
                    "  {} of {}: {} to {}",
                    new_columns(columns),
                    s.name(v),
                    column_notation(from, self.sensitive, s),
                    column_notation(to, self.sensitive, s)
                )
            })
            .collect();
        detail.push(format!(
            "  {} gives those cells a value, and the columns keep their types.",
            s.name("fill")
        ));
        Some(Diagnostic::checked(Diagnostic {
            function: Some(self.function.clone()),
            detail: Some(detail.join("\n")),
            ..Diagnostic::new("pivot_types", Kind::Types, Severity::Info, headline)
        }))
    }
}

/// The word for `n` columns that the sentence has named.
fn counted_word(n: usize) -> &'static str {
    match n {
        1 => "it",
        _ => "them",
    }
}

/// The names `names`, already written, as a message lists them: the first
/// [`crate::problem::LISTED_NAMES`], and the number of the others.
fn listed(names: &[String]) -> String {
    const LISTED: usize = crate::problem::LISTED_NAMES;
    let mut items: Vec<String> = names.iter().take(LISTED).cloned().collect();
    if names.len() > LISTED {
        items.push(crate::problem::others(names.len() - LISTED));
    }
    and_list(&items)
}

/// Names as an argument of a call: one name as a string, others as an
/// array, so that R writes `"id"` and `c("id", "sex")`.
fn names_value(names: &[String]) -> CallExpr {
    match names {
        [one] => CallExpr::from(one),
        _ => CallExpr::from(names),
    }
}

/// The id columns that one pivot took where the call gives no `by`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PivotByDefault {
    /// The qualified name of the function, `R8::pivot`.
    pub function: String,
    /// The id columns, in the order of `x`.
    pub by: Vec<String>,
    /// The names column.
    pub names_from: String,
    /// The value columns, empty for a call with aggregates.
    pub values_from: Vec<String>,
    /// Whether the call gives aggregates.
    pub aggregates: bool,
    /// The rows of the result.
    pub rows: u64,
    /// The rows of `x`.
    pub x_rows: u64,
}

impl PivotByDefault {
    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let names: Vec<String> = self.by.iter().map(|k| s.name(k)).collect();
        let one = self.by.len() == 1;
        let outside = if self.aggregates {
            format!(
                "{} and the columns that {} reads",
                s.name("names_from"),
                s.name("aggregates")
            )
        } else {
            format!("{} and {}", s.name("names_from"), s.name("values_from"))
        };
        let headline = if self.by.is_empty() {
            format!("The pivot gives one row: every column is {outside}.")
        } else {
            format!(
                "The pivot is by {}, the {} outside {outside}.",
                and_list(&names),
                if one { "column" } else { "columns" },
            )
        };
        let detail = format!(
            "  rows: {}, from {} of {}",
            group_digits(self.rows),
            pluralize(self.x_rows, "row", "rows"),
            s.name("x")
        );
        let mut args = vec![
            ("x", reference("x")),
            ("names_from", CallExpr::from(&self.names_from)),
        ];
        if self.aggregates {
            args.push(("aggregates", reference("aggregates")));
        } else {
            args.push(("values_from", names_value(&self.values_from)));
        }
        args.push(("by", names_value(&self.by)));
        Diagnostic {
            function: Some(self.function.clone()),
            detail: Some(detail),
            suggestions: vec![Suggestion::call(
                call("R8::pivot", &args),
                if one {
                    "states the id column"
                } else {
                    "states the id columns"
                },
            )],
            ..Diagnostic::new("pivot_by_default", Kind::Default, Severity::Info, headline)
        }
        .checked()
    }
}
