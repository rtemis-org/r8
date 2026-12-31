//! The aggregates of a rule that chooses rows whose value is missing because
//! a column that they read holds missing cells and the rule keeps them, and
//! the information message that states them, `rule_aggregate_na`.

use crate::diagnostic::{Diagnostic, MISSING_VALUES, Severity, Suggestion};
use crate::ir::{Logic, Operator};
use crate::message::{group_digits, in_backticks, pluralize};
use crate::problem::{Syntax, series};
use crate::rules::nan_causes::ComparedNan;
use crate::rules::no_column::{NoColumnRead, is_of_no_row};
use crate::rules::reads;
use crate::rules::rows_missing::{ChosenFor, MissingRows, RowsMissing};
use crate::rules::text::call_text_in;

/// An aggregate of a rule that chooses rows, outside `is.na()` and without
/// `na.rm`, whose value over the table is missing: its expression as the rule
/// writes it, and the columns that it reads, in the order it reads them.
#[derive(Debug, Clone, PartialEq)]
pub struct AggregateNa {
    /// The expression, such as `mean(bill_len)`.
    pub expr: Logic,
    /// The columns that it reads.
    pub columns: Vec<String>,
}

impl AggregateNa {
    /// The expression with `na.rm = TRUE`, which leaves out the missing
    /// cells: `mean(bill_len, na.rm = TRUE)` in R.
    pub(crate) fn without_missing(&self) -> Logic {
        match &self.expr {
            Logic::Call { op, args } => Logic::Call {
                op: *op,
                args: Box::new([Logic::Call {
                    op: Operator::NaRm,
                    args: args.clone(),
                }]),
            },
            other => other.clone(),
        }
    }
}

/// The rows that a rule chooses, from 0 and in order, its aggregates whose value
/// is missing ([`AggregateNa`]), and the rows where it is missing.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct Chosen {
    /// The rows where the rule is true.
    pub rows: Vec<u32>,
    /// The aggregates whose value is missing, in the order of their places.
    pub na_aggregates: Vec<AggregateNa>,
    /// The rows where the rule is missing, `None` where it is in none.
    pub missing: Option<MissingRows>,
    /// The rows where a comparison of the rule met a `NaN`, for the rule's own comparisons
    /// and for those of each aggregate that it reads.
    pub compared: Vec<ComparedNan>,
}

impl Chosen {
    /// The rows, and the message of the call of `function`, by its qualified
    /// name, which chose them by `condition` over a table of `rows` rows, for
    /// `chosen_for`: `rule_aggregate_na` where an aggregate is missing, which
    /// states the cause of the rows left out; `rule_reads_no_column` where the
    /// condition has one value for every row; and `rule_rows_missing` where it is
    /// missing in a row.
    pub fn into_parts(
        self,
        function: &str,
        condition: &Logic,
        chosen_for: ChosenFor,
        rows: u64,
    ) -> (Vec<u32>, Option<RowsNote>) {
        let function = || function.to_string();
        let note = if self.na_aggregates.is_empty() {
            let is_true = !self.rows.is_empty();
            let without_column = || {
                (rows > 0 && is_of_no_row(condition)).then(|| {
                    RowsNote::NoColumn(NoColumnRead {
                        function: function(),
                        chosen_for,
                        is_true,
                        rows,
                    })
                })
            };
            let missing = self.missing.map(|missing| {
                RowsNote::Missing(RowsMissing {
                    function: function(),
                    chosen_for,
                    condition: condition.clone(),
                    written: None,
                    missing,
                    rows,
                    skipped: 0,
                })
            });
            without_column().or(missing)
        } else {
            Some(RowsNote::Aggregates(AggregatesNa {
                function: function(),
                aggregates: self.na_aggregates,
                kept: self.rows.len() as u64,
                rows,
            }))
        };
        (self.rows, note)
    }
}

/// The message of a call that chose rows by a condition with a missing value, or by one
/// that reads no column.
#[derive(Debug, Clone, PartialEq)]
pub enum RowsNote {
    /// An aggregate of the condition is missing.
    Aggregates(AggregatesNa),
    /// The condition is missing in some rows.
    Missing(RowsMissing),
    /// The condition has one value for every row.
    NoColumn(NoColumnRead),
}

impl RowsNote {
    /// The note with `written`, the text of the condition as its user wrote it
    /// ([`RowsMissing::written`]).
    pub fn with_written(mut self, written: Option<String>) -> RowsNote {
        if let RowsNote::Missing(m) = &mut self {
            m.written = written;
        }
        self
    }

    /// The note of `function`, which read a file of which it skipped `skipped` rows
    /// ([`RowsMissing::skipped`]).
    pub fn of_read(mut self, function: &str, skipped: u64) -> RowsNote {
        match &mut self {
            RowsNote::Aggregates(a) => a.function = function.to_string(),
            RowsNote::NoColumn(c) => c.function = function.to_string(),
            RowsNote::Missing(m) => {
                m.function = function.to_string();
                m.skipped = skipped;
            }
        }
        self
    }

    /// The note of one condition over the rows of both notes, each of another part of them:
    /// the rows of `more` in which the condition is missing are added, by each cause.
    pub fn joined(mut self, more: RowsNote) -> RowsNote {
        if let (RowsNote::Missing(m), RowsNote::Missing(more)) = (&mut self, more) {
            m.missing.count += more.missing.count;
            m.rows += more.rows;
            m.missing.calculated_nan += more.missing.calculated_nan;
            let order = reads(&m.condition);
            let add = |columns: &mut Vec<(String, u64)>, more: Vec<(String, u64)>| {
                for (name, n) in more {
                    match columns.iter_mut().find(|(c, _)| *c == name) {
                        Some((_, count)) => *count += n,
                        None => columns.push((name, n)),
                    }
                }
                columns.sort_by_key(|(name, _)| order.iter().position(|c| c == name));
            };
            add(&mut m.missing.columns, more.missing.columns);
            add(&mut m.missing.nan, more.missing.nan);
        }
        self
    }

    /// The note of a condition over `rows` rows.
    pub fn over(mut self, rows: u64) -> RowsNote {
        match &mut self {
            RowsNote::Aggregates(a) => a.rows = rows,
            RowsNote::Missing(m) => m.rows = rows,
            RowsNote::NoColumn(c) => c.rows = rows,
        }
        self
    }

    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        match self {
            RowsNote::Aggregates(a) => a.record(s),
            RowsNote::Missing(m) => m.record(s),
            RowsNote::NoColumn(c) => c.record(s),
        }
    }
}

/// The message `rule_aggregate_na` of a call that chose rows by a rule whose
/// aggregates are missing: the call's function, the aggregates, and the rows
/// that the rule keeps of the table's.
///
/// ```text
/// `mean(bill_len)` is missing, since `bill_len` holds missing cells; the rule keeps 0 of 344 rows. [rule_aggregate_na]
///   Suggestion: leave out the missing cells with `mean(bill_len, na.rm = TRUE)`
/// ```
#[derive(Debug, Clone, PartialEq)]
pub struct AggregatesNa {
    /// The qualified name of the function, `R8::filter`, or the host's name
    /// of an operation of its own, `base::[`.
    pub function: String,
    /// The aggregates, at least one.
    pub aggregates: Vec<AggregateNa>,
    /// The rows that the rule keeps.
    pub kept: u64,
    /// The rows of the table.
    pub rows: u64,
}

impl AggregatesNa {
    /// The code of the message, by which a host counts its calls.
    pub const CODE: &'static str = "rule_aggregate_na";

    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let expr = |a: &AggregateNa| in_backticks(&call_text_in(&a.expr, s));
        let columns = |a: &AggregateNa| {
            let names: Vec<String> = a.columns.iter().map(|c| s.name(c)).collect();
            series(&names, "or")
        };
        let keeps = format!(
            "the rule keeps {} of {}",
            group_digits(self.kept),
            pluralize(self.rows, "row", "rows")
        );
        let (headline, detail) = match self.aggregates.as_slice() {
            [a] => (
                format!(
                    "{} is missing, since {} {} missing cells; {keeps}.",
                    expr(a),
                    columns(a),
                    if a.columns.len() == 1 {
                        "holds"
                    } else {
                        "hold"
                    },
                ),
                None,
            ),
            all => (
                format!(
                    "{} of the rule are missing, since the columns that they read hold missing cells; {keeps}.",
                    pluralize(all.len() as u64, "aggregate", "aggregates"),
                ),
                Some(
                    all.iter()
                        .map(|a| format!("  {} reads {}", expr(a), columns(a)))
                        .collect::<Vec<_>>()
                        .join("\n"),
                ),
            ),
        };
        let fixed = |a: &AggregateNa| in_backticks(&call_text_in(&a.without_missing(), s));
        let suggestion = match self.aggregates.as_slice() {
            [a] => format!("leave out the missing cells with {}", fixed(a)),
            all => format!(
                "leave out the missing cells of each aggregate, as in {}",
                fixed(&all[0])
            ),
        };
        Diagnostic {
            function: Some(self.function.clone()),
            detail,
            suggestions: vec![Suggestion::words(suggestion)],
            ..Diagnostic::new(Self::CODE, MISSING_VALUES, Severity::Info, headline)
        }
    }
}

/// The summary of the messages `rule_aggregate_na` that a command counted, by
/// function, each with its number of calls, whose message the command printed
/// once: `None` where it counted none.
///
/// ```text
/// `r8filter()` met a rule whose aggregate is missing in 3 further calls. [rule_aggregate_na_repeated]
/// ```
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let code = "rule_aggregate_na_repeated";
    Diagnostic::summary(code, MISSING_VALUES, calls, true, s, |f, further| match f {
        Some(f) => format!("{f} met a rule whose aggregate is missing in {further}."),
        None => format!("Calls met a rule whose aggregate is missing in {further}."),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::RSyntax;

    fn mean(column: &str) -> AggregateNa {
        AggregateNa {
            expr: Logic::Call {
                op: Operator::Mean,
                args: Box::new([Logic::Path(crate::ir::FieldPath::new(&[column]).unwrap())]),
            },
            columns: vec![column.to_string()],
        }
    }

    #[test]
    fn one_missing_aggregate_names_its_column_and_the_rows_kept() {
        let m = AggregatesNa {
            function: "R8::filter".into(),
            aggregates: vec![mean("bill_len")],
            kept: 0,
            rows: 344,
        };
        assert_eq!(
            m.record(&RSyntax).render(&RSyntax),
            "`mean(bill_len)` is missing, since `bill_len` holds missing cells; the rule keeps 0 of 344 rows. [rule_aggregate_na]\n  \
             Suggestion: leave out the missing cells with `mean(bill_len, na.rm = TRUE)`"
        );
    }

    #[test]
    fn the_rows_chosen_give_a_message_only_where_an_aggregate_is_missing() {
        let none = Chosen {
            rows: vec![1, 2],
            ..Chosen::default()
        };
        let condition = mean("a").expr;
        let parts = |c: Chosen| c.into_parts("base::[", &condition, ChosenFor::Result, 4);
        assert_eq!(parts(none), (vec![1, 2], None));
        let missing = Some(MissingRows {
            count: 3,
            columns: vec![("a".into(), 3)],
            nan: Vec::new(),
            calculated_nan: 0,
        });
        // The missing aggregate is the cause of the rows where the rule is missing.
        let (rows, note) = parts(Chosen {
            rows: vec![3],
            na_aggregates: vec![mean("a")],
            missing: missing.clone(),
            compared: Vec::new(),
        });
        assert_eq!(rows, [3]);
        let Some(RowsNote::Aggregates(m)) = note else {
            panic!("{note:?}")
        };
        assert_eq!((m.function.as_str(), m.kept, m.rows), ("base::[", 1, 4));
        let (_, note) = parts(Chosen {
            rows: vec![3],
            na_aggregates: Vec::new(),
            missing,
            compared: Vec::new(),
        });
        let Some(RowsNote::Missing(m)) = note else {
            panic!("{note:?}")
        };
        assert_eq!((m.missing.count, m.rows), (3, 4));
    }

    /// The rows of two parts of a table that a condition leaves without an answer.
    #[test]
    fn the_notes_of_two_parts_add_each_cause() {
        let note = |count, a, b, nan, calculated_nan| {
            let named = |name: &str, n: u64| (n > 0).then(|| (name.to_string(), n));
            let missing = MissingRows {
                count,
                columns: named("a", a).into_iter().chain(named("b", b)).collect(),
                nan: named("b", nan).into_iter().collect(),
                calculated_nan,
            };
            let (place, session) = (crate::rules::ExprPlace::Filter, &crate::rules::NoSession);
            RowsNote::Missing(RowsMissing {
                function: "R8::filter".into(),
                chosen_for: ChosenFor::Result,
                condition: crate::rules::parse("a > 1 && b > 1", place, session).unwrap(),
                written: None,
                missing,
                rows: 10,
                skipped: 0,
            })
        };
        let made = note(3, 0, 2, 0, 1).joined(note(7, 4, 0, 1, 2));
        assert_eq!(made, {
            let RowsNote::Missing(mut m) = note(10, 4, 2, 1, 3) else {
                unreachable!()
            };
            m.rows = 20;
            RowsNote::Missing(m)
        });
    }

    #[test]
    fn several_missing_aggregates_are_listed_each_with_its_columns() {
        let m = AggregatesNa {
            function: "base::[".into(),
            aggregates: vec![mean("a"), mean("b")],
            kept: 1_500,
            rows: 2_000,
        };
        assert_eq!(
            m.record(&RSyntax).render(&RSyntax),
            "2 aggregates of the rule are missing, since the columns that they read hold missing cells; the rule keeps 1,500 of 2,000 rows. [rule_aggregate_na]\n  \
             `mean(a)` reads `a`\n  \
             `mean(b)` reads `b`\n  \
             Suggestion: leave out the missing cells of each aggregate, as in `mean(a, na.rm = TRUE)`"
        );
    }

    #[test]
    fn the_calls_that_met_a_missing_aggregate_are_summarized_by_function() {
        let summary = |calls: &[(&str, u64)]| {
            let calls: Vec<(String, u64)> =
                calls.iter().map(|(f, n)| (f.to_string(), *n)).collect();
            repeated(&calls, &RSyntax).map(|d| d.render(&RSyntax))
        };
        assert_eq!(summary(&[]), None);
        assert_eq!(
            summary(&[("R8::filter", 3)]).unwrap(),
            "`r8filter()` met a rule whose aggregate is missing in 3 further calls. [rule_aggregate_na_repeated]"
        );
    }
}
