//! The rows that a condition leaves out because it is missing in them, and the
//! information message that counts them, `rule_rows_missing`, with the
//! condition that keeps them and the one that leaves them out without it.

use crate::diagnostic::{Diagnostic, Kind, MISSING_VALUES, Severity, Suggestion};
use crate::ir::{Logic, Operator};
use crate::message::{group_digits, in_backticks, pluralize};
use crate::problem::{Syntax, listed_names, or_list};
use crate::rules::text::{shown_in, text_with};

/// The rows where a condition is missing: their number, and each column that is
/// missing in one of them, with the number of those rows. The columns are those
/// that the condition reads outside `is.na()` and its aggregates, in the order it
/// reads them; none where the condition is missing over cells that all have a
/// value, as the difference of two infinite numbers is.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct MissingRows {
    /// The rows, at least one.
    pub count: u64,
    /// The columns, each with its number of these rows that miss it.
    pub columns: Vec<(String, u64)>,
}

impl MissingRows {
    /// The cause, as a clause after what became of the rows: "because `age` is
    /// missing in them".
    pub fn because(&self, s: &dyn Syntax) -> String {
        let names: Vec<String> = self.columns.iter().map(|(c, _)| c.clone()).collect();
        format!(
            "because {} is missing in {}",
            if names.is_empty() {
                "the condition".to_string()
            } else {
                or_list(&listed_names(&names, s))
            },
            if self.count == 1 { "it" } else { "them" }
        )
    }
}

/// What a call does with the rows that its condition chooses.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ChosenFor {
    /// The result holds them, and leaves the others out.
    Result,
    /// The call writes their cells, and leaves those of the others as they are.
    Write,
}

/// The message `rule_rows_missing` of a call that chose rows by a condition that
/// is missing in some: the call's function, what it does with the rows chosen,
/// the condition, the rows where it is missing, and the rows of the table.
///
/// ```text
/// 2 of 344 rows were left out because `bill_len` is missing in them. [rule_rows_missing]
///   Suggestion: keep them with the condition `bill_len > 40 || is.na(bill_len)`;
///               leave them out without this message with the condition `bill_len > 40 && !is.na(bill_len)`
/// ```
#[derive(Debug, Clone, PartialEq)]
pub struct RowsMissing {
    /// The qualified name of the function, `R8::filter`, or the host's name of an
    /// operation of its own, `base::[`.
    pub function: String,
    /// What the call does with the rows chosen.
    pub chosen_for: ChosenFor,
    /// The condition.
    pub condition: Logic,
    /// The text of the condition as its user wrote it in the host's syntax,
    /// where that names a value, `crp > val(cutoff)`: the message repeats it,
    /// since [`RowsMissing::condition`] holds the value alone.
    pub written: Option<String>,
    /// The rows where it is missing.
    pub missing: MissingRows,
    /// The rows of the table, or those that a read of a file took the condition over.
    pub rows: u64,
    /// The rows of the file that a read skipped, whose missing values it does not know; 0
    /// for a call over a table.
    pub skipped: u64,
}

impl RowsMissing {
    /// The code of the message, by which a host counts its calls.
    pub const CODE: &'static str = "rule_rows_missing";

    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let MissingRows { count, columns } = &self.missing;
        let one = *count == 1;
        let them = if one { "it" } else { "them" };
        let (happened, take, leave) = match self.chosen_for {
            ChosenFor::Result => (
                "left out",
                format!("keep {them}"),
                format!("leave {them} out without this message"),
            ),
            ChosenFor::Write => (
                "not changed",
                format!("change {them}"),
                format!(
                    "leave {them} as {} without this message",
                    if one { "it is" } else { "they are" }
                ),
            ),
        };
        let text = |e: &Logic| match &self.written {
            Some(written) => text_with(e, &self.condition, written, s),
            None => shown_in(e, s),
        };
        // No cell explains the missing condition, so the message shows it.
        let because = if columns.is_empty() {
            format!(
                "because the condition {} is missing in {them}, though every cell that it reads has a value",
                in_backticks(&text(&self.condition))
            )
        } else {
            self.missing.because(s)
        };
        let of = pluralize(self.rows, "row", "rows");
        let headline = format!(
            "{} of {} {} {happened} {because}.",
            group_digits(*count),
            match self.skipped {
                0 => of,
                _ => format!("the {of} read"),
            },
            if one { "was" } else { "were" },
        );
        let mut lines = Vec::new();
        if columns.len() > 1 {
            let line = |(c, n): &(String, u64)| {
                format!("  {} is missing in {} of them", s.name(c), group_digits(*n))
            };
            lines.extend(columns.iter().map(line));
        }
        if self.skipped > 0 {
            lines.push(format!(
                "  Another {} of the file {} left out without being read, and how many of those have a missing value is not known",
                pluralize(self.skipped, "row", "rows"),
                if self.skipped == 1 { "was" } else { "were" },
            ));
        }
        let detail = (!lines.is_empty()).then(|| lines.join("\n"));
        let call = |op, args: &[Logic]| Logic::Call {
            op,
            args: args.into(),
        };
        let is_missing = call(Operator::IsNa, &[self.tested().clone()]);
        let present = call(Operator::Not, std::slice::from_ref(&is_missing));
        let suggest = |what: &str, op, other: Logic| {
            let with = call(op, &[self.condition.clone(), other]);
            let with = in_backticks(&text(&with));
            Suggestion::words(format!("{what} with the condition {with}"))
        };
        Diagnostic {
            function: Some(self.function.clone()),
            detail,
            suggestions: vec![
                suggest(&take, Operator::Or, is_missing),
                suggest(&leave, Operator::And, present),
            ],
            ..Diagnostic::new(Self::CODE, MISSING_VALUES, Severity::Info, headline)
        }
    }

    /// The expression that is missing in the rows left out and in no other: the
    /// column of a comparison of a column with a constant, or with an expression
    /// that is missing in none of these rows by itself, such as `mean(bill_len)`,
    /// and otherwise the whole condition. `is.na()` of each column of a longer
    /// condition would also hold in a row that another column decides.
    fn tested(&self) -> &Logic {
        use Operator::{Ge, Gt, Le, Lt, StrictEq, StrictNe};
        // A comparison is missing in each row where its column is, so the column
        // that is missing in every row left out is missing in no other row.
        let explains = |column: &Logic| match (column, &self.missing.columns[..]) {
            (Logic::Path(path), [(name, n)]) => {
                *n == self.missing.count && matches!(path.names(), [of] if **of == **name)
            }
            _ => false,
        };
        match &self.condition {
            Logic::Call {
                op: StrictEq | StrictNe | Lt | Le | Gt | Ge,
                args,
            } => match &**args {
                [column @ Logic::Path(_), x] | [x, column @ Logic::Path(_)] if x.is_constant() => {
                    column
                }
                [column, _] | [_, column] if explains(column) => column,
                _ => &self.condition,
            },
            _ => &self.condition,
        }
    }
}

/// The summary of the messages `rule_rows_missing` that a command counted, by
/// function, each with its number of calls, whose message the command printed
/// once: `None` where it counted none.
///
/// ```text
/// `r8filter()` met a condition that is missing in some rows in 3 further calls. [rule_rows_missing_repeated]
/// ```
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let code = "rule_rows_missing_repeated";
    let kind: Kind = MISSING_VALUES;
    Diagnostic::summary(code, kind, calls, true, s, |f, further| match f {
        Some(f) => format!("{f} met a condition that is missing in some rows in {further}."),
        None => format!("Calls met a condition that is missing in some rows in {further}."),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::{Neutral, RSyntax};
    use serde_json::{Value, json};

    fn message(
        condition: Value,
        count: u64,
        columns: &[(&str, u64)],
        to: ChosenFor,
    ) -> RowsMissing {
        RowsMissing {
            function: "R8::filter".into(),
            chosen_for: to,
            condition: Logic::from_value(&condition).unwrap(),
            written: None,
            missing: MissingRows {
                count,
                columns: columns.iter().map(|(c, n)| (c.to_string(), *n)).collect(),
            },
            rows: 1344,
            skipped: 0,
        }
    }

    #[test]
    fn a_read_that_skipped_rows_states_that_it_does_not_count_them() {
        let mut m = message(long(), 2, &[("bill_len", 2)], ChosenFor::Result);
        m.skipped = 1;
        let d = m.record(&Neutral);
        assert_eq!(
            d.headline,
            "2 of the 1,344 rows read were left out because `bill_len` is missing in them."
        );
        let detail = d.detail.unwrap();
        assert!(
            detail.contains("Another 1 row of the file was left out without being read"),
            "{detail}"
        );
    }

    fn long() -> Value {
        json!({">": [{"val": ["bill_len"]}, 40]})
    }

    #[test]
    fn a_comparison_of_one_column_is_tested_by_its_column() {
        let m = message(long(), 2, &[("bill_len", 2)], ChosenFor::Result);
        assert_eq!(
            m.record(&RSyntax).render(&RSyntax),
            "2 of 1,344 rows were left out because `bill_len` is missing in them. [rule_rows_missing]\n  \
             Suggestion: keep them with the condition `bill_len > 40 || is.na(bill_len)`;\n              \
             leave them out without this message with the condition `bill_len > 40 && !is.na(bill_len)`"
        );
        let text = m.record(&Neutral).render(&Neutral);
        assert!(text.contains("is_missing(bill_len)"), "{text}");
        // A name in backticks stands in a condition without backticks around it.
        let dotted = json!({"===": [{"val": ["site.text"]}, "north"]});
        let m = message(dotted, 2, &[("site.text", 2)], ChosenFor::Result);
        let text = m.record(&Neutral).render(&Neutral);
        let kept = "with the condition `site.text` == \"north\" || is_missing(`site.text`);";
        assert!(text.contains(kept), "{text}");
    }

    #[test]
    fn a_comparison_is_tested_by_the_one_column_that_is_missing_in_its_rows() {
        let col = |name: &str| json!({"val": [name]});
        let suggested = |condition, count, columns: &[(&str, u64)]| {
            let m = message(condition, count, columns, ChosenFor::Result);
            m.record(&Neutral).render(&Neutral)
        };
        // A mean that is present leaves the column alone to be missing.
        let above = json!({">": [col("bill_len"), {"mean": [col("bill_len")]}]});
        let text = suggested(above, 2, &[("bill_len", 2)]);
        let kept = "`bill_len > mean(bill_len) || is_missing(bill_len)`";
        let left = "`bill_len > mean(bill_len) && !is_missing(bill_len)`";
        assert!(text.contains(kept) && text.contains(left), "{text}");
        // Either side of a comparison of two columns.
        let two = json!({"<": [col("a"), col("b")]});
        for name in ["a", "b"] {
            let text = suggested(two.clone(), 2, &[(name, 2)]);
            let kept = format!("`a < b || is_missing({name})`");
            assert!(text.contains(&kept), "{text}");
        }
        // Two columns share the rows, so neither tests all of them.
        let text = suggested(two, 2, &[("a", 1), ("b", 1)]);
        assert!(text.contains("`a < b || is_missing(a < b)`"), "{text}");
    }

    #[test]
    fn several_columns_are_counted_and_the_whole_condition_is_tested() {
        let female = json!({"===": [{"val": ["sex"]}, "female"]});
        let both = json!({"and": [long(), female]});
        let m = message(
            both,
            1_007,
            &[("bill_len", 2), ("sex", 1_007)],
            ChosenFor::Result,
        );
        assert_eq!(
            m.record(&RSyntax).render(&RSyntax),
            "1,007 of 1,344 rows were left out because `bill_len` or `sex` is missing in them. [rule_rows_missing]\n  \
             `bill_len` is missing in 2 of them\n  \
             `sex` is missing in 1,007 of them\n  \
             Suggestion: keep them with the condition `bill_len > 40 && sex == \"female\" || is.na(bill_len > 40 && sex == \"female\")`;\n              \
             leave them out without this message with the condition `bill_len > 40 && sex == \"female\" && !is.na(bill_len > 40 && sex == \"female\")`"
        );
    }

    #[test]
    fn the_condition_is_repeated_as_its_user_wrote_it() {
        let above = json!({">": [{"val": ["d1"]}, 0.1 + 0.2]});
        let given = |condition, written: Option<&str>| RowsMissing {
            written: written.map(str::to_string),
            ..message(condition, 2, &[("d1", 2)], ChosenFor::Result)
        };
        let text = given(above.clone(), Some("d1 > val(lo)"))
            .record(&RSyntax)
            .render(&RSyntax);
        assert!(text.contains("`d1 > val(lo) || is.na(d1)`"), "{text}");
        assert!(text.contains("`d1 > val(lo) && !is.na(d1)`"), "{text}");
        // The operator around the text decides its parentheses.
        let either = json!({"or": [above.clone(), long()]});
        let text = given(either, Some("d1 > val(lo) | bill_len > 40"))
            .record(&RSyntax)
            .render(&RSyntax);
        let kept = "`d1 > val(lo) | bill_len > 40 || is.na(d1 > val(lo) | bill_len > 40)`";
        let left = "`(d1 > val(lo) | bill_len > 40) && !is.na(d1 > val(lo) | bill_len > 40)`";
        assert!(text.contains(kept) && text.contains(left), "{text}");
        // Without the text, the number has 15 digits.
        let text = given(above, None).record(&RSyntax).render(&RSyntax);
        assert!(text.contains("`d1 > 0.3 || is.na(d1)`"), "{text}");
    }

    #[test]
    fn one_row_is_a_singular_and_a_write_changes_no_row() {
        let m = message(long(), 1, &[("bill_len", 1)], ChosenFor::Write);
        assert_eq!(
            m.record(&RSyntax).render(&RSyntax),
            "1 of 1,344 rows was not changed because `bill_len` is missing in it. [rule_rows_missing]\n  \
             Suggestion: change it with the condition `bill_len > 40 || is.na(bill_len)`;\n              \
             leave it as it is without this message with the condition `bill_len > 40 && !is.na(bill_len)`"
        );
    }

    #[test]
    fn a_condition_missing_over_present_cells_names_no_column() {
        let m = message(long(), 3, &[], ChosenFor::Result);
        let text = m.record(&RSyntax).render(&RSyntax);
        assert!(
            text.starts_with(
                "3 of 1,344 rows were left out because the condition `bill_len > 40` is missing in them, though every cell that it reads has a value."
            ),
            "{text}"
        );
    }

    #[test]
    fn the_calls_of_a_command_are_counted_by_function() {
        let calls = [("R8::filter".to_string(), 3)];
        assert_eq!(
            repeated(&calls, &RSyntax).unwrap().render(&RSyntax),
            "`r8filter()` met a condition that is missing in some rows in 3 further calls. [rule_rows_missing_repeated]"
        );
        assert_eq!(repeated(&[], &RSyntax), None);
    }
}
