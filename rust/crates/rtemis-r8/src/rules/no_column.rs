//! The information message of a condition that reads no column and so keeps every row or
//! none, `rule_reads_no_column`.

use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::ir::{Logic, Operator};
use crate::message::{group_digits, pluralize};
use crate::problem::Syntax;
use crate::rules::reads;
use crate::rules::rows_missing::ChosenFor;

/// The message `rule_reads_no_column` of a call that chose rows by a condition that is the
/// same in every row, such as `true`, the value of a comparison that ran before the call.
///
/// ```text
/// The condition reads no column, so all 344 rows were kept. [rule_reads_no_column]
///   Suggestion: to choose rows, name a column of the table in the condition
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NoColumnRead {
    /// The qualified name of the function, `R8::filter`, or the host's name of an operation
    /// of its own, `base::[`.
    pub function: String,
    /// What the call does with the rows chosen.
    pub chosen_for: ChosenFor,
    /// Whether the condition is true, and the call chose every row.
    pub is_true: bool,
    /// The rows of the table.
    pub rows: u64,
}

impl NoColumnRead {
    /// The code of the message, by which a host counts its calls.
    pub const CODE: &'static str = "rule_reads_no_column";

    /// What to do instead, in the words of the message.
    pub const SUGGESTION: &'static str =
        "to choose rows, name a column of the table in the condition";

    /// The message.
    pub fn record(&self, _: &dyn Syntax) -> Diagnostic {
        let done = match self.chosen_for {
            ChosenFor::Result => "kept",
            ChosenFor::Write => "changed",
        };
        let rows = match (self.is_true, self.rows) {
            (true, 1) => "the one row was".to_string(),
            (true, n) => format!("all {} rows were", group_digits(n)),
            (false, n) => format!("none of {} was", pluralize(n, "row", "rows")),
        };
        let headline = format!("The condition reads no column, so {rows} {done}.");
        Diagnostic {
            function: Some(self.function.clone()),
            suggestions: vec![Suggestion::words(Self::SUGGESTION)],
            ..Diagnostic::new(Self::CODE, Kind::Cost, Severity::Info, headline)
        }
    }
}

/// Whether `condition` has one value for every row: it reads no column, no number of the
/// row, and no count of the rows, which a user compares on purpose (`n() > 10`).
pub(super) fn is_of_no_row(condition: &Logic) -> bool {
    fn counts(l: &Logic) -> bool {
        matches!(
            l,
            Logic::Call {
                op: Operator::RowNumber | Operator::N,
                ..
            }
        ) || l.operands().iter().any(counts)
    }
    reads(condition).is_empty() && !counts(condition)
}

/// The summary of the messages `rule_reads_no_column` that a command counted, by function,
/// each with its number of calls, whose message the command printed once: `None` where it
/// counted none.
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let code = "rule_reads_no_column_repeated";
    Diagnostic::summary(code, Kind::Cost, calls, true, s, |f, further| match f {
        Some(f) => format!("{f} met a condition that reads no column in {further}."),
        None => format!("Calls met a condition that reads no column in {further}."),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::Neutral;
    use crate::rules::{ExprPlace, NoSession, parse};

    #[test]
    fn a_condition_without_a_column_says_what_became_of_the_rows() {
        let message = |is_true, rows, chosen_for| {
            let of = NoColumnRead {
                function: "R8::filter".into(),
                chosen_for,
                is_true,
                rows,
            };
            of.record(&Neutral).headline
        };
        for (made, expected) in [
            (
                message(true, 1_344, ChosenFor::Result),
                "all 1,344 rows were kept",
            ),
            (message(true, 1, ChosenFor::Result), "the one row was kept"),
            (
                message(false, 8, ChosenFor::Write),
                "none of 8 rows was changed",
            ),
        ] {
            assert_eq!(
                made,
                format!("The condition reads no column, so {expected}.")
            );
        }
        let of =
            |text: &str| is_of_no_row(&parse(text, ExprPlace::Filter, &NoSession).expect(text));
        assert!(of("true") && of("1 > 2"));
        assert!(!of("a > 2") && !of("row_number() < 3") && !of("n() > 3") && !of("mean(a) > 1"));
    }
}
