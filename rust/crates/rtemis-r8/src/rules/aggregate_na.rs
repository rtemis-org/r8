//! The aggregates of a rule that chooses rows whose value is missing because
//! a column that they read holds missing cells and the rule keeps them, and
//! the information message that states them, `rule_aggregate_na`.

use crate::diagnostic::{Diagnostic, MISSING_VALUES, Severity, Suggestion};
use crate::ir::build::call;
use crate::ir::{Logic, Operator};
use crate::message::{group_digits, in_backticks, pluralize};
use crate::problem::{Notation, Syntax, series};
use crate::rules::nan_causes::ComparedNan;
use crate::rules::no_column::{NoColumnRead, is_of_no_row};
use crate::rules::rows_missing::{ChosenFor, MissingRows};
use crate::rules::text::{as_code, call_text_in};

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

impl AggregateNa {
    /// The expression with its missing cells left out, as the refusal of a condition writes
    /// it: `mean(omit_missing(crp))`. In R it is [`AggregateNa::without_missing()`], whose
    /// `na.rm = TRUE` leaves out `NaN` too, and so is a correlation everywhere, which leaves
    /// out the rows of a pair.
    pub(crate) fn omitting_missing(&self, s: &dyn Syntax) -> Logic {
        match &self.expr {
            Logic::Call { op, args } if s.notation() != Notation::R && *op != Operator::Cor => {
                let omits = |x: &Logic| match x.is_constant() {
                    true => x.clone(),
                    false => call(Operator::OmitMissing, vec![x.clone()]),
                };
                call(*op, args.iter().map(omits).collect())
            }
            _ => self.without_missing(),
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
    /// `chosen_for`: `rule_aggregate_na` where an aggregate is missing, and
    /// `rule_reads_no_column` where the condition has one value for every row.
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
            without_column()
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

/// The message of a call that chose rows by a condition with a missing aggregate, or by one
/// that reads no column.
#[derive(Debug, Clone, PartialEq)]
pub enum RowsNote {
    /// An aggregate of the condition is missing.
    Aggregates(AggregatesNa),
    /// The condition has one value for every row.
    NoColumn(NoColumnRead),
}

impl RowsNote {
    /// The note of `function`.
    pub fn of_call(mut self, function: &str) -> RowsNote {
        match &mut self {
            RowsNote::Aggregates(a) => a.function = function.to_string(),
            RowsNote::NoColumn(c) => c.function = function.to_string(),
        }
        self
    }

    /// The note of a condition over `rows` rows.
    pub fn over(mut self, rows: u64) -> RowsNote {
        match &mut self {
            RowsNote::Aggregates(a) => a.rows = rows,
            RowsNote::NoColumn(c) => c.rows = rows,
        }
        self
    }

    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        match self {
            RowsNote::Aggregates(a) => a.record(s),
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
        let fixed =
            |a: &AggregateNa| in_backticks(&as_code(&call_text_in(&a.without_missing(), s), s));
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
        let (rows, note) = parts(Chosen {
            rows: vec![3],
            na_aggregates: vec![mean("a")],
            ..Chosen::default()
        });
        assert_eq!(rows, [3]);
        let Some(RowsNote::Aggregates(m)) = note else {
            panic!("{note:?}")
        };
        assert_eq!((m.function.as_str(), m.kept, m.rows), ("base::[", 1, 4));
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
