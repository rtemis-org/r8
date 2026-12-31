//! The rows that a condition leaves out because it is missing in them, and the
//! information message that counts them, `rule_rows_missing`, with the
//! condition that keeps them and the one that leaves them out without it.

use crate::diagnostic::{Diagnostic, Kind, MISSING_VALUES, Severity, Suggestion};
use crate::ir::build::is_constant;
use crate::ir::{Logic, Operator};
use crate::message::{group_digits, in_backticks, pluralize};
use crate::problem::{Notation, Syntax, listed_names, or_list};
use crate::rules::text::{shown_in, text_with};
use crate::rules::{ExprPlace, NoSession, parse};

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
    /// The columns whose `NaN` the condition takes as missing, by `nan_to_missing()` or in
    /// R's meaning of a comparison, each with its number of these rows that hold one.
    pub nan: Vec<(String, u64)>,
    /// The number of these rows where the condition takes as missing, in the same way, the
    /// `NaN` that a calculation gives of cells that are not `NaN`, `0 / 0`.
    pub calculated_nan: u64,
}

impl MissingRows {
    /// The cause, as a clause after what became of the rows: "because `age` is
    /// missing in them", "because `crp` is missing or NaN in them".
    pub fn because(&self, s: &dyn Syntax) -> String {
        let names = |of: &[(String, u64)]| {
            let names: Vec<String> = of.iter().map(|(c, _)| c.clone()).collect();
            or_list(&listed_names(&names, s))
        };
        let same = |a: &(String, u64), b: &(String, u64)| a.0 == b.0;
        let calculated = "a calculation of the condition is NaN";
        let cause = match (&self.columns[..], &self.nan[..]) {
            ([], []) if self.calculated_nan > 0 => calculated.to_string(),
            ([], []) => "the condition is missing".to_string(),
            (missing, []) => format!("{} is missing", names(missing)),
            ([], nan) => format!("{} is NaN", names(nan)),
            (missing, nan)
                if missing.len() == nan.len()
                    && missing.iter().zip(nan).all(|(a, b)| same(a, b)) =>
            {
                format!("{} is missing or NaN", names(missing))
            }
            (missing, nan) => format!("{} is missing or {} is NaN", names(missing), names(nan)),
        };
        let cause = match self.has_columns() && self.calculated_nan > 0 {
            true => format!("{cause} or {calculated}"),
            false => cause,
        };
        format!(
            "because {cause} in {}",
            if self.count == 1 { "it" } else { "them" }
        )
    }

    /// Whether a column explains a row: a cell that is missing, or `NaN`.
    fn has_columns(&self) -> bool {
        !(self.columns.is_empty() && self.nan.is_empty())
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
        let MissingRows {
            count,
            columns,
            nan,
            calculated_nan,
        } = &self.missing;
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
        let because = if !self.missing.has_columns() && *calculated_nan == 0 {
            format!(
                "because the condition {} is missing in {them}, though every cell that it reads has a value",
                in_backticks(&text(&self.condition))
            )
        } else {
            self.missing.because(s)
        };
        let of = pluralize(self.rows, "row", "rows");
        let of = match self.skipped {
            0 => of,
            _ => format!("the {of} read"),
        };
        let counted = format!("{} of {of}", group_digits(*count));
        let was = if one { "was" } else { "were" };
        let mut lines = Vec::new();
        let headline = format!("{counted} {was} {happened} {because}.");
        if columns.len() + nan.len() + usize::from(*calculated_nan > 0) > 1 {
            let line = |(c, n): &(String, u64), what| {
                format!("  {} is {what} in {} of them", s.name(c), group_digits(*n))
            };
            lines.extend(columns.iter().map(|c| line(c, "missing")));
            lines.extend(nan.iter().map(|c| line(c, "NaN")));
            if *calculated_nan > 0 {
                let n = group_digits(*calculated_nan);
                lines.push(format!("  A calculation is NaN in {n} of them"));
            }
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
        let is_missing = |x: &Logic| call(Operator::IsNa, std::slice::from_ref(x));
        let present = |x: &Logic| call(Operator::Not, &[is_missing(x)]);
        let or_missing = |x: &Logic, tested| call(Operator::Or, &[x.clone(), is_missing(tested)]);
        let (keep, drop) = match self.parts(s) {
            Some(parts) => {
                let kept = parts.iter().map(|(x, tested)| match tested {
                    Some(tested) => or_missing(x, tested),
                    None => (*x).clone(),
                });
                let tests = parts.iter().filter_map(|(_, tested)| *tested).map(present);
                let left = parts.iter().map(|(x, _)| (*x).clone()).chain(tests);
                (every(kept), every(left))
            }
            None => {
                let (whole, tested) = (&self.condition, self.tested());
                let left = call(Operator::And, &[whole.clone(), present(tested)]);
                (or_missing(whole, tested), left)
            }
        };
        let suggest = |what: &str, with: &Logic| {
            let with = in_backticks(&text(with));
            Suggestion::words(format!("{what} with the condition {with}"))
        };
        Diagnostic {
            function: Some(self.function.clone()),
            detail,
            suggestions: vec![suggest(&take, &keep), suggest(&leave, &drop)],
            ..Diagnostic::new(Self::CODE, MISSING_VALUES, Severity::Info, headline)
        }
    }

    /// The parts of a condition `a && b`, each with the expression whose missing value
    /// makes the part missing, or without one where the part has a value in every row left
    /// out. `None` for another condition, and for one that names a value of its user, which
    /// the condition holds as a constant.
    ///
    /// `a && b` is missing exactly where a part is missing and none is false, so
    /// `(a || is_missing(a)) && (b || is_missing(b))` is true where `a && b` is true or
    /// missing, and in no other row.
    fn parts(&self, s: &dyn Syntax) -> Option<Vec<(&Logic, Option<&Logic>)>> {
        fn flat<'a>(x: &'a Logic, out: &mut Vec<&'a Logic>) {
            match x {
                Logic::Call {
                    op: Operator::And,
                    args,
                } => args.iter().for_each(|x| flat(x, out)),
                _ => out.push(x),
            }
        }
        let mut parts = Vec::new();
        flat(&self.condition, &mut parts);
        if parts.len() < 2 || self.names_a_value(s) || !self.missing.has_columns() {
            return None;
        }
        let tested = |x| (!self.has_value(x)).then(|| column_of_constant(x).unwrap_or(x));
        let parts: Vec<_> = parts.into_iter().map(|x| (x, tested(x))).collect();
        parts.iter().any(|(_, t)| t.is_some()).then_some(parts)
    }

    /// Whether the condition's text names a value of its user, such as `@cutoff`: r8's text
    /// reads back to the condition where it names none, and R gives the text of a
    /// condition with a named value alone.
    fn names_a_value(&self, s: &dyn Syntax) -> bool {
        let reads_back = |text: &String| {
            s.notation() == Notation::R8
                && parse(text, ExprPlace::Filter, &NoSession).is_ok_and(|e| e == self.condition)
        };
        self.written.as_ref().is_some_and(|text| !reads_back(text))
    }

    /// Whether `x` has a value in every row left out: it compares constants and columns
    /// of which none is missing there.
    fn has_value(&self, x: &Logic) -> bool {
        use Operator as O;
        match x {
            Logic::Path(path) => match path.names() {
                [name] => {
                    let MissingRows { columns, nan, .. } = &self.missing;
                    !columns.iter().chain(nan).any(|(c, _)| **c == **name)
                }
                _ => false,
            },
            Logic::Array(items) => items.iter().all(is_constant),
            Logic::Call { op, args } => {
                let compares = matches!(
                    op,
                    O::StrictEq | O::StrictNe | O::Lt | O::Le | O::Gt | O::Ge | O::In
                );
                (compares || matches!(op, O::And | O::Or | O::Not))
                    && args.iter().all(|x| self.has_value(x))
            }
            x => is_constant(x),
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
        if let Some(column) = column_of_constant(&self.condition) {
            return column;
        }
        match &self.condition {
            Logic::Call {
                op: StrictEq | StrictNe | Lt | Le | Gt | Ge,
                args,
            } => match &**args {
                [column, _] | [_, column] if explains(column) => column,
                _ => &self.condition,
            },
            _ => &self.condition,
        }
    }
}

/// `conditions -> condition`: `a && b && c`, each `&&` of two operands, as its text reads.
fn every(conditions: impl Iterator<Item = Logic>) -> Logic {
    let both = |a, b| Logic::Call {
        op: Operator::And,
        args: vec![a, b].into(),
    };
    conditions.reduce(both).unwrap_or(Logic::Bool(true))
}

/// The column of a comparison of a column with a constant, which is missing in the rows
/// where the comparison is.
fn column_of_constant(x: &Logic) -> Option<&Logic> {
    use Operator::{Ge, Gt, Le, Lt, StrictEq, StrictNe};
    let Logic::Call {
        op: StrictEq | StrictNe | Lt | Le | Gt | Ge,
        args,
    } = x
    else {
        return None;
    };
    match &**args {
        [column @ Logic::Path(_), x] | [x, column @ Logic::Path(_)] if x.is_constant() => {
            Some(column)
        }
        _ => None,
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
                nan: Vec::new(),
                calculated_nan: 0,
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

    #[test]
    fn a_nan_that_r_takes_as_missing_is_named_as_nan() {
        let nan = |missing: &[(&str, u64)], count| {
            let mut m = message(long(), count, missing, ChosenFor::Result);
            m.missing.nan = vec![("bill_len".into(), 1)];
            m.record(&RSyntax)
        };
        let d = nan(&[], 1);
        assert_eq!(
            d.headline,
            "1 of 1,344 rows was left out because `bill_len` is NaN in it."
        );
        let d = nan(&[("bill_len", 2)], 3);
        assert_eq!(
            d.headline,
            "3 of 1,344 rows were left out because `bill_len` is missing or NaN in them."
        );
        assert_eq!(
            d.detail.unwrap(),
            "  `bill_len` is missing in 2 of them\n  `bill_len` is NaN in 1 of them"
        );
        let mut m = message(long(), 3, &[("bill_len", 2)], ChosenFor::Result);
        m.missing.calculated_nan = 1;
        let d = m.record(&RSyntax);
        assert_eq!(
            d.headline,
            "3 of 1,344 rows were left out because `bill_len` is missing or a calculation of the condition is NaN in them."
        );
        assert_eq!(
            d.detail.unwrap(),
            "  `bill_len` is missing in 2 of them\n  A calculation is NaN in 1 of them"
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
    fn several_columns_are_counted_and_each_part_is_tested_by_its_own() {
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
             Suggestion: keep them with the condition `(bill_len > 40 || is.na(bill_len)) && (sex == \"female\" || is.na(sex))`;\n              \
             leave them out without this message with the condition `bill_len > 40 && sex == \"female\" && !is.na(bill_len) && !is.na(sex)`"
        );
    }

    /// A part that has a value in every row left out stands as it is.
    #[test]
    fn a_part_without_a_missing_column_is_not_tested() {
        let female = json!({"===": [{"val": ["sex"]}, "female"]});
        let both = json!({"and": [female, long()]});
        let m = message(both, 2, &[("bill_len", 2)], ChosenFor::Result);
        let text = m.record(&Neutral).render(&Neutral);
        let kept = "`sex == \"female\" && (bill_len > 40.0 || is_missing(bill_len))`";
        let left = "`sex == \"female\" && bill_len > 40.0 && !is_missing(bill_len)`";
        assert!(text.contains(kept) && text.contains(left), "{text}");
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
