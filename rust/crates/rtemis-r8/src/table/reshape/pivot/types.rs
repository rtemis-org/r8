//! The messages of a pivot beside its result: the new columns that store the
//! optional form of their sources' types (`pivot_types`), and the id columns
//! that a call without `by` takes (`pivot_by_default`).
//!
//! A cell that no row gives is missing where the call gives no `fill`, or,
//! with aggregates, takes the entry's aggregate of no rows, which is missing
//! for every entry but `n()`, `count()`, `sum()`, `n_unique()`, and
//! `na_count()`. A new column that holds such a cell stores the optional form
//! of the type of its value column, or of its entry where the entry states a
//! type that admits no missing cell. The message lists those columns, by
//! value column or entry, with the two types. It is of the severity `info`
//! and the kind `types`, whose condition class is `r8_types`:
//!
//! ```text
//! 2 new columns store the optional form of their source's type: a cell that no row gives is missing. [pivot_types]
//!   `v2` and `v3` of `sbp`: double [0, 300] to option(double [0, 300])
//!   `fill` gives those cells a value, and the columns keep their types.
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
//!
//! spec: R8/reshape#the-wide-form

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
    /// Whether the new columns hold aggregates, whose cells that no row gives
    /// take the aggregate of no rows.
    pub aggregates: bool,
    /// Whether the table's type marks the names column `sensitive`, whose cells
    /// name the new columns.
    pub names_sensitive: bool,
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
        let n = self.changes.len() as u64;
        let headline = format!(
            "{} {} the optional form of {} type: a cell that no row gives {}.",
            pluralize(n, "new column", "new columns"),
            if n == 1 { "stores" } else { "store" },
            if n == 1 {
                "its source's"
            } else {
                "their source's"
            },
            if self.aggregates {
                "takes its entry's aggregate of no rows, missing for an entry other than a count or a sum"
            } else {
                "is missing"
            },
        );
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
                let columns = if self.names_sensitive || hides_content(s) {
                    pluralize(columns.len() as u64, "new column", "new columns")
                } else {
                    listed(columns)
                };
                format!(
                    "  {columns} of {}: {} to {}",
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
            code: "pivot_types".to_string(),
            kind: Kind::Types,
            severity: Severity::Info,
            function: Some(self.function.clone()),
            headline,
            detail: Some(detail.join("\n")),
            expected: None,
            received: None,
            suggestions: Vec::new(),
            problems: Vec::new(),
            cause: None,
        }))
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
            code: "pivot_by_default".to_string(),
            kind: Kind::Default,
            severity: Severity::Info,
            function: Some(self.function.clone()),
            headline,
            detail: Some(detail),
            expected: None,
            received: None,
            suggestions: vec![Suggestion::call(
                call("R8::pivot", &args),
                if one {
                    "states the id column"
                } else {
                    "states the id columns"
                },
            )],
            problems: Vec::new(),
            cause: None,
        }
        .checked()
    }
}
