//! The rows in which a condition is missing, and the refusal of a call that chooses rows by
//! it, `condition_missing`, with the two conditions that decide them.

use super::aggregate_na::AggregateNa;
use super::no_column::{NoColumnRead, is_of_no_row};
use crate::diagnostic::{Object, PairKind, Received, Refusal, Suggestion};
use crate::ir::build::call;
use crate::ir::{Logic, Operator};
use crate::message::{group_digits, in_backticks, pluralize};
use crate::problem::{Notation, Syntax, listed_names, or_list, series};
use crate::rules::text::{as_code, call_text_in, operator_in, shown_in, text_in, text_with};

/// The rows where a condition is missing: their number, and each column that is
/// missing in one of them, with the number of those rows. The columns are those
/// that the condition reads outside `is.na()` and its aggregates, in the order it
/// reads them; none where the condition is missing over cells that all have a
/// value, as the difference of two infinite numbers is.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct MissingRows {
    /// The rows, at least one.
    pub count: u64,
    /// The first of them, from 0.
    pub first: u64,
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

/// The refusal of a call that chooses rows by a condition that is missing in some: a row is
/// kept where the condition is true and left out where it is false, and `??` decides the
/// others.
///
/// ```text
/// The condition `crp > 8` is missing in 2 of 344 rows because `crp` is missing in them, first in row 3. [condition_missing]
///   Suggestion: leave these rows out with `crp > 8 ?? false`;
///               keep them with `crp > 8 ?? true`
/// ```
#[derive(Debug, Clone, PartialEq)]
pub struct RowsUndecided {
    /// The condition.
    pub condition: Logic,
    /// The text of the condition as its user wrote it in the host's syntax, where that
    /// names a value, `crp > val(cutoff)`, which [`RowsUndecided::condition`] holds as a
    /// constant.
    pub written: Option<String>,
    /// The rows where it is missing.
    pub missing: MissingRows,
    /// The aggregates of the condition whose value is missing.
    pub aggregates: Vec<AggregateNa>,
    /// The rows of the table.
    pub rows: u64,
}

impl RowsUndecided {
    /// The code of the refusal.
    pub const CODE: &'static str = "condition_missing";

    /// `headline -> text`: the part of the headline of the refusal that names the condition,
    /// before the rows that it counts.
    pub fn condition_of(headline: &str) -> &str {
        headline.split(" is missing in ").next().unwrap_or(headline)
    }

    /// The text of `e`, with the condition in it as its user wrote it.
    fn text(&self, e: &Logic, s: &dyn Syntax) -> String {
        match &self.written {
            Some(written) => text_with(e, &self.condition, written, s),
            None => shown_in(e, s),
        }
    }

    /// The cause, as a clause after the rows.
    fn because(&self, s: &dyn Syntax) -> String {
        let MissingRows { calculated_nan, .. } = self.missing;
        let shown = |a: &AggregateNa| in_backticks(&call_text_in(&a.expr, s));
        match &self.aggregates[..] {
            [] if self.missing.has_columns() || calculated_nan > 0 => self.missing.because(s),
            [] => "though every cell that it reads has a value".to_string(),
            [a] => {
                let names: Vec<String> = a.columns.iter().map(|c| s.name(c)).collect();
                let has = if names.len() == 1 { "has" } else { "have" };
                let of = series(&names, "or");
                format!("because {} is missing: {of} {has} missing values", shown(a))
            }
            all => {
                let all: Vec<String> = all.iter().map(shown).collect();
                format!("because {} are missing", series(&all, "and"))
            }
        }
    }
}

impl Refusal for RowsUndecided {
    fn code(&self) -> String {
        Self::CODE.to_string()
    }

    fn kind(&self) -> PairKind {
        PairKind::Value
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        let MissingRows { count, first, .. } = self.missing;
        let rows = pluralize(self.rows, "row", "rows");
        let (at, first) = match count {
            _ if count == self.rows && count > 1 => (format!("all {rows}"), String::new()),
            1 => (
                format!("1 of {rows}"),
                format!(", row {}", group_digits(first + 1)),
            ),
            _ => (
                format!("{} of {rows}", group_digits(count)),
                format!(", first in row {}", group_digits(first + 1)),
            ),
        };
        let condition = in_backticks(&self.text(&self.condition, s));
        if is_of_no_row(&self.condition) {
            return format!("The condition {condition} is missing, and it reads no column.");
        }
        let because = self.because(s);
        match count {
            1 => format!("The condition {condition} is missing in {at}{first}, {because}."),
            _ => format!("The condition {condition} is missing in {at} {because}{first}."),
        }
    }

    fn expected(&self, _s: &dyn Syntax) -> String {
        "a condition that is true or false in every row".to_string()
    }

    fn received(&self, _s: &dyn Syntax) -> Received {
        Received::of(Object::Other)
    }

    /// The rows of each cause, where there are several.
    fn detail(&self, s: &dyn Syntax) -> Option<String> {
        let MissingRows {
            columns,
            nan,
            calculated_nan,
            ..
        } = &self.missing;
        let mut lines = Vec::new();
        let causes = columns.len() + nan.len() + usize::from(*calculated_nan > 0);
        if self.aggregates.is_empty() && causes > 1 {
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
        Some(lines.join("\n"))
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        // `??` would keep every row or none.
        if is_of_no_row(&self.condition) {
            return vec![Suggestion::words(NoColumnRead::SUGGESTION)];
        }
        let (these, them) = match self.missing.count {
            1 => ("this row", "it"),
            _ => ("these rows", "them"),
        };
        // A text that a message cuts short is no code.
        let is_cut =
            self.written.is_none() && shown_in(&self.condition, s) != text_in(&self.condition, s);
        let decided = |by| {
            let other = Logic::Bool(by);
            if is_cut {
                let operator = operator_in(Operator::Coalesce, s);
                let end = in_backticks(&format!("{operator} {}", shown_in(&other, s)));
                return match s.notation() {
                    Notation::R => format!("{end} after the condition in parentheses"),
                    Notation::R8 => format!("{end} at the end of the condition"),
                };
            }
            let whole = call(Operator::Coalesce, vec![self.condition.clone(), other]);
            in_backticks(&as_code(&self.text(&whole, s), s))
        };
        let out = format!("leave {these} out with {}", decided(false));
        // A missing aggregate leaves every row that it decides without an answer.
        let other = match self.aggregates.first() {
            Some(a) => {
                let fixed = in_backticks(&as_code(&call_text_in(&a.without_missing(), s), s));
                format!("leave out the missing values of the calculation with {fixed}")
            }
            None => format!("keep {them} with {}", decided(true)),
        };
        let mut all = vec![Suggestion::words(out), Suggestion::words(other)];
        if !self.aggregates.is_empty() {
            all.reverse();
        }
        all
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::{Neutral, RSyntax};
    use crate::rules::{ExprPlace, NoSession, parse};

    fn refusal(text: &str, count: u64, columns: &[(&str, u64)]) -> RowsUndecided {
        RowsUndecided {
            condition: parse(text, ExprPlace::Filter, &NoSession).expect(text),
            written: None,
            missing: MissingRows {
                count,
                first: 2,
                columns: columns.iter().map(|(c, n)| (c.to_string(), *n)).collect(),
                ..MissingRows::default()
            },
            aggregates: Vec::new(),
            rows: 1344,
        }
    }

    fn rendered(r: &RowsUndecided, s: &dyn Syntax) -> String {
        crate::diagnostic::Diagnostic::refusal(r, s).render(s)
    }

    /// The message states the rows, their cause, and the two conditions that decide them.
    #[test]
    fn the_rows_are_stated_with_their_cause_and_what_decides_them() {
        let one = refusal("crp > 8", 1, &[("crp", 1)]);
        assert_eq!(
            rendered(&one, &Neutral),
            "The condition `crp > 8` is missing in 1 of 1,344 rows, row 3, because `crp` is \
             missing in it. [condition_missing]\n  \
             Suggestion: leave this row out with `crp > 8 ?? false`;\n              \
             keep it with `crp > 8 ?? true`"
        );
        let several = refusal("crp > 8.5 && age > 65.5", 12, &[("crp", 9), ("age", 5)]);
        assert_eq!(
            rendered(&several, &RSyntax),
            "The condition `crp > 8.5 && age > 65.5` is missing in 12 of 1,344 rows because `crp` \
             or `age` is missing in them, first in row 3. [condition_missing]\n  \
             `crp` is missing in 9 of them\n  `age` is missing in 5 of them\n  \
             Suggestion: leave these rows out with `(crp > 8.5 && age > 65.5) %??% FALSE`;\n              \
             keep them with `(crp > 8.5 && age > 65.5) %??% TRUE`"
        );
        let every = RowsUndecided {
            rows: 12,
            ..several
        };
        assert!(rendered(&every, &Neutral).contains(" is missing in all 12 rows because "));
    }

    /// The condition stands as its user wrote it, also in the suggestions.
    #[test]
    fn a_condition_with_a_value_of_the_session_is_shown_as_written() {
        let mut r = refusal("crp > 8", 2, &[("crp", 2)]);
        r.written = Some("crp > val(cutoff)".to_string());
        let text = rendered(&r, &RSyntax);
        assert!(text.starts_with("The condition `crp > val(cutoff)` is missing"));
        assert!(text.contains("`(crp > val(cutoff)) %??% FALSE`"), "{text}");
    }

    /// A missing calculation is the cause, and what its own missing values take comes first.
    #[test]
    fn a_missing_calculation_is_the_cause_of_every_row() {
        let mut r = refusal("crp > mean(crp)", 1344, &[("crp", 2)]);
        r.aggregates = vec![AggregateNa {
            expr: parse("mean(crp)", ExprPlace::Calculation, &NoSession).expect("a mean"),
            columns: vec!["crp".to_string()],
        }];
        assert_eq!(
            rendered(&r, &Neutral),
            "The condition `crp > mean(crp)` is missing in all 1,344 rows because `mean(crp)` is \
             missing: `crp` has missing values. [condition_missing]\n  \
             Suggestion: leave out the missing values of the calculation with \
             `mean(crp, skip_missing = true)`;\n              \
             leave these rows out with `crp > mean(crp) ?? false`"
        );
    }

    /// A condition that the message cuts short stands in no suggestion.
    #[test]
    fn a_long_condition_is_decided_at_its_end() {
        let sites: Vec<String> = (0..200).map(|i| format!("\"site {i}\"")).collect();
        let long = refusal(
            &format!("site in [{}]", sites.join(", ")),
            1,
            &[("site", 1)],
        );
        let text = rendered(&long, &Neutral);
        assert!(
            text.contains(
                "Suggestion: leave this row out with `?? false` at the end of the condition;"
            ),
            "{text}"
        );
    }

    /// A condition of values alone is missing for the table, and no row explains it.
    #[test]
    fn a_missing_condition_that_reads_no_column_asks_for_one() {
        assert_eq!(
            rendered(&refusal("missing > 8", 1344, &[]), &Neutral),
            "The condition `missing > 8` is missing, and it reads no column. \
             [condition_missing]\n  \
             Suggestion: to choose rows, name a column of the table in the condition"
        );
    }

    /// `NaN` that the condition takes as missing is named beside the missing cells.
    #[test]
    fn nan_is_named_where_the_condition_takes_it_as_missing() {
        let mut r = refusal("crp > 8", 2, &[("crp", 1)]);
        r.missing.nan = vec![("crp".to_string(), 1)];
        assert!(rendered(&r, &RSyntax).contains("because `crp` is missing or NaN in them"));
        r.missing = MissingRows {
            count: 2,
            calculated_nan: 2,
            ..MissingRows::default()
        };
        let text = rendered(&r, &RSyntax);
        assert!(
            text.contains("because a calculation of the condition is NaN"),
            "{text}"
        );
    }
}
