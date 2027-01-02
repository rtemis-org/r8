//! The messages of an assertion ([`crate::assertion`]): the conditions that failed, with the
//! rows where they did, and the conditions that no row tested.

use super::call::{call, expression, source};
use super::{Condition, Diagnostic, Kind, Object, Received, Severity, StateKind, Suggestion};
use crate::assertion::{AssertedCondition, LISTED_ROWS};
use crate::ir::{FieldPath, Logic, Operator, RuleDef};
use crate::message::{group_digits, in_backticks, pluralize};
use crate::problem::{Position, Segment, Syntax, and_list};
use crate::report::{code_path, description_of, field_text};
use crate::rules::text::{as_code, shown_in, text_in, text_with};
use crate::rules::{AggregateNa, Diagnosis, Shown, Tally, Undefined};

/// A failed assertion, `assertion_failed`.
///
/// ```text
/// `cohort` failed 1 of the 2 conditions of this block. [assertion_failed]
///     Patients are at least 18 years old at the first visit.
///     Received: `age >= 18` is false in 2 of 1,214 rows: rows 17 (`age` 16) and 90 (`age` 17)
///   Suggestion: show these rows with `cohort |> filter(!(age >= 18))`
/// ```
#[derive(Debug, Clone, Copy)]
pub struct AssertionFailed<'a> {
    /// The name of the table, or `None` for conditions over values.
    pub table: Option<&'a str>,
    /// The rows of the table.
    pub rows: u64,
    /// The conditions.
    pub conditions: &'a [AssertedCondition],
    /// What each condition is, in their order.
    pub tallies: &'a [Tally],
    /// The lines that show the place of each condition, for a message of several: empty for a
    /// host without a text, whose message shows the conditions alone.
    pub places: &'a [String],
}

/// Where a failure stands: the row, unless the condition is tested once, and what it read.
type Found = (Option<usize>, Option<Undefined>, Diagnosis);

impl AssertionFailed<'_> {
    /// The conditions that failed, by their positions.
    pub fn failed(&self) -> impl Iterator<Item = usize> + '_ {
        (0..self.tallies.len()).filter(|&i| !self.tallies[i].is_true())
    }

    /// The position of the condition that alone failed.
    fn one(&self) -> Option<usize> {
        let mut failed = self.failed();
        failed.next().filter(|_| failed.next().is_none())
    }

    /// The record of the failure.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let received = self.one().map(|i| Received {
            text: Some(self.found(i, s)),
            ..Received::of(Object::Other)
        });
        Diagnostic {
            received,
            ..Diagnostic::condition(self, s)
        }
    }

    /// What the condition at `i` is where it is not true.
    fn found(&self, i: usize, s: &dyn Syntax) -> String {
        let (c, t) = (&self.conditions[i], &self.tallies[i]);
        let parts = match t.is_of_rows {
            true => self.found_in_rows(c, t, s),
            false => vec![found_once(c, t, s)],
        };
        let mut out = format!("{} {}", subject(c, s), parts.join("; it "));
        let withheld = withheld(t);
        if !withheld.is_empty() {
            let names: Vec<String> = withheld.iter().map(|n| s.name(n)).collect();
            let words = match (self.table.is_some(), names.len()) {
                (true, 1) => "is marked sensitive, so its values are not shown",
                (true, _) => "are marked sensitive, so their values are not shown",
                (false, 1) => {
                    "was calculated from a column marked sensitive, so its value is not shown"
                }
                (false, _) => {
                    "were calculated from columns marked sensitive, so their values are not shown"
                }
            };
            out.push_str(&format!("; {} {words}", and_list(&names)));
        }
        out
    }

    /// The rows where a condition is false, missing, and without a value, each a clause. The
    /// first clause states the rows of the table.
    fn found_in_rows(&self, c: &AssertedCondition, t: &Tally, s: &dyn Syntax) -> Vec<String> {
        let mut out: Vec<String> = Vec::new();
        let mut clause = |is: &str, n: u64, why: Option<String>, rows: Vec<String>| {
            if n == 0 {
                return;
            }
            let of = match out.is_empty() {
                true => format!(
                    "{} of {}",
                    group_digits(n),
                    pluralize(self.rows, "row", "rows")
                ),
                false => pluralize(n, "row", "rows"),
            };
            let why = why.map_or_else(String::new, |w| format!(" {w}"));
            out.push(format!("{is} in {of}{why}: {}", listed(rows, n)));
        };
        let of_kind = |is_error: bool| -> Vec<&Found> {
            let kind = t.found.iter().filter(|(_, e, _)| e.is_some() == is_error);
            kind.collect()
        };
        let place = |(row, _, d): &&Found| row_text(row.unwrap_or(0), c, d, s);
        let (wrong, errors) = (of_kind(false), of_kind(true));
        clause(
            "is false",
            t.failed,
            None,
            wrong.iter().map(place).collect(),
        );
        clause(
            "is missing",
            t.missing,
            (t.missing_cells.as_ref())
                .filter(|m| !m.columns.is_empty())
                .map(|m| m.because(s)),
            t.missing_rows
                .iter()
                .map(|&r| Position(r as u64).text(s))
                .collect(),
        );
        clause(
            "has no value",
            t.errors,
            Some(because_of(&errors)),
            errors.iter().map(place).collect(),
        );
        out
    }

    /// What shows the rows of a failed condition, and what accepts those where it is missing.
    fn actions(&self, i: usize, s: &dyn Syntax) -> Vec<Suggestion> {
        let (c, t) = (&self.conditions[i], &self.tallies[i]);
        let whole = &c.rule.invariant;
        if !t.is_of_rows {
            return (t.na_aggregates.first())
                .and_then(|a| {
                    // A summary that reads a sensitive value is `null`, and an example of its
                    // first column stands in its place.
                    let (lead, of) = match &a.expr {
                        Logic::Null => {
                            let path = FieldPath::new(&[a.columns.first()?.as_str()]).ok()?;
                            let expr = operation(Operator::Mean, vec![Logic::Path(path)]);
                            let columns = a.columns.clone();
                            ("in the summary, as in", AggregateNa { expr, columns })
                        }
                        _ => ("with", a.clone()),
                    };
                    let fixed = in_backticks(&as_code(&text_in(&of.without_missing(), s), s));
                    let words = format!("leave out the missing values {lead} {fixed}");
                    Some(Suggestion::words(words))
                })
                .into_iter()
                .collect();
        }
        let missing: Vec<Logic> = match &t.missing_cells {
            Some(m) if m.columns.is_empty() => vec![is_missing(whole.clone())],
            Some(m) => (m.columns.iter())
                .filter_map(|(name, _)| FieldPath::new(&[name.as_str()]).ok())
                .map(|path| is_missing(Logic::Path(path)))
                .collect(),
            None => Vec::new(),
        };
        let mut out = Vec::new();
        // A filter leaves out or refuses the rows where the condition has no value, so none of
        // the condition shows them.
        if let (Some(table), 0) = (self.table, t.errors) {
            let is_false = (t.failed > 0).then(|| operation(Operator::Not, vec![whole.clone()]));
            let rows = any(is_false.into_iter().chain(missing.iter().cloned()));
            let rows = match &c.rule.when {
                Some(when) => operation(Operator::And, vec![when.clone(), rows]),
                None => rows,
            };
            let rows = match &c.written {
                Some(w) => source(&text_with(&rows, whole, &w.condition, s)),
                None => expression(&rows),
            };
            let filter = s.call(&call("R8::filter", &[("", rows)]));
            let shown = in_backticks(&format!("{} |> {filter}", s.name(table).trim_matches('`')));
            let these = if t.failed + t.missing == 1 {
                "this row"
            } else {
                "these rows"
            };
            out.push(Suggestion::words(format!("show {these} with {shown}")));
        }
        if t.errors > 0 && self.table.is_some() {
            let filter = in_backticks(&s.call(&call("R8::filter", &[])));
            out.push(Suggestion::words(format!(
                "keep the rows where it has a value with {filter}, save them under a name, and \
                 write that name after `assert`"
            )));
        }
        if !missing.is_empty() {
            let accepts = any(missing.into_iter().chain([whole.clone()]));
            let accepts = match &c.written {
                Some(w) => text_with(&accepts, whole, &w.condition, s),
                None => shown_in(&accepts, s),
            };
            out.push(Suggestion::words(format!(
                "accept missing values with the condition {}",
                in_backticks(&accepts)
            )));
        }
        out
    }
}

impl Condition for AssertionFailed<'_> {
    fn code(&self) -> String {
        "assertion_failed".to_string()
    }
    fn kind(&self) -> StateKind {
        StateKind::Operation
    }
    fn severity(&self) -> Severity {
        Severity::Error
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        let of = self
            .table
            .map_or_else(|| "The values".to_string(), |t| s.name(t));
        match (self.failed().count(), self.conditions.len()) {
            (_, 1) => format!("{of} failed the condition of this block."),
            (n, all) if n == all => format!("{of} failed all {all} conditions of this block."),
            (n, all) => format!("{of} failed {n} of the {all} conditions of this block."),
        }
    }
    /// The rationale of the condition that failed. Where several did, each with its place, its
    /// rationale, what it is, and what to do.
    fn detail(&self, s: &dyn Syntax) -> Option<String> {
        let rationale = |i: usize| -> Vec<String> {
            let text = description_of(&self.conditions[i].rule).unwrap_or_default();
            text.lines()
                .map(|l| format!("    {l}").trim_end().to_string())
                .collect()
        };
        let lines = match self.one() {
            Some(i) => rationale(i),
            None => self
                .failed()
                .flat_map(|i| {
                    let place = self.places.get(i).into_iter().flat_map(|p| p.lines());
                    let mut out: Vec<String> = place.map(str::to_string).collect();
                    out.extend(rationale(i));
                    out.push(format!("  {:>11} {}", "Received:", self.found(i, s)));
                    let actions = self.actions(i, s);
                    let n = actions.len();
                    out.extend(actions.iter().enumerate().map(|(k, a)| {
                        let label = if k == 0 { "Suggestion:" } else { "" };
                        let end = if k + 1 < n { ";" } else { "" };
                        format!("  {label:>11} {}{end}", a.text(s))
                    }));
                    out
                })
                .collect(),
        };
        (!lines.is_empty()).then(|| lines.join("\n"))
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        self.one().map_or_else(Vec::new, |i| self.actions(i, s))
    }
}

/// `(table, rows, tallies) -> record`: the message `assertion_met` of an assertion whose
/// conditions are all true, over the rows of `table`, or over values where it is `None`.
///
/// ```text
/// `cohort` meets the 2 conditions in all 1,214 rows. [assertion_met]
/// ```
pub fn met(table: Option<&str>, rows: u64, tallies: &[Tally], s: &dyn Syntax) -> Diagnostic {
    let of = table.map_or_else(
        || "The values meet".into(),
        |t| format!("{} meets", s.name(t)),
    );
    let conditions = match tallies.len() {
        1 => "condition".to_string(),
        n => format!("{} conditions", group_digits(n as u64)),
    };
    let rows = match rows {
        _ if !tallies.iter().any(|t| t.is_of_rows) => String::new(),
        1 => " in its 1 row".to_string(),
        n => format!(" in all {} rows", group_digits(n)),
    };
    let headline = format!("{of} the {conditions}{rows}.");
    Diagnostic::new("assertion_met", Kind::Progress, Severity::Info, headline).checked()
}

/// `(table, conditions, tallies) -> record`: the message `assertion_untested` of an assertion
/// over a table without rows, which names the conditions of rows; `None` where the table has
/// rows or each condition is of whole columns.
///
/// ```text
/// `cohort` has no rows, so `age >= 18` was not tested and counts as met. [assertion_untested]
/// ```
pub fn untested(
    table: &str,
    rows: u64,
    conditions: &[AssertedCondition],
    tallies: &[Tally],
    s: &dyn Syntax,
) -> Option<Diagnostic> {
    let of_rows = conditions.iter().zip(tallies).filter(|(_, t)| t.is_of_rows);
    let texts: Vec<String> = of_rows.map(|(c, _)| subject(c, s)).collect();
    if rows > 0 || texts.is_empty() {
        return None;
    }
    let (was, counts) = match texts.len() {
        1 => ("was", "counts"),
        _ => ("were", "count"),
    };
    let headline = format!(
        "{} has no rows, so {} {was} not tested and {counts} as met.",
        s.name(table),
        and_list(&texts)
    );
    let code = "assertion_untested";
    Some(Diagnostic::new(code, Kind::Progress, Severity::Info, headline).checked())
}

/// The condition as code: its text, and `when` with its condition.
fn subject(c: &AssertedCondition, s: &dyn Syntax) -> String {
    let RuleDef {
        invariant, when, ..
    } = &c.rule;
    let text = match &c.written {
        Some(w) => w.condition.clone(),
        None => shown_in(invariant, s),
    };
    match when {
        Some(when) => format!(
            "{}, when {},",
            in_backticks(&text),
            in_backticks(&shown_in(when, s))
        ),
        None => in_backticks(&text),
    }
}

/// What a condition that is tested once is, with the values that decide it.
fn found_once(c: &AssertedCondition, t: &Tally, s: &dyn Syntax) -> String {
    if t.missing > 0 {
        let mut columns: Vec<String> = Vec::new();
        for name in t.na_aggregates.iter().flat_map(|a| &a.columns) {
            let name = s.name(name);
            if !columns.contains(&name) {
                columns.push(name);
            }
        }
        let has = if columns.len() == 1 { "has" } else { "have" };
        let read = t.found.first().map(|(_, _, d)| missing_values(d, s));
        return match (columns.is_empty(), read.unwrap_or_default()) {
            (false, _) => format!(
                "is missing because {} {has} missing values",
                and_list(&columns)
            ),
            (true, names) if !names.is_empty() => {
                let are = if names.len() == 1 { "is" } else { "are" };
                format!("is missing because {} {are} missing", and_list(&names))
            }
            _ => "is missing".to_string(),
        };
    }
    let Some((_, error, d)) = t.found.first() else {
        return "is not true".to_string();
    };
    let values: Vec<String> = values(c, d, s)
        .into_iter()
        .map(|(name, value)| format!("{name} is {value}"))
        .collect();
    let is = match error {
        Some(cause) => format!("has no value because of {}", cause.text()),
        None => "is false".to_string(),
    };
    match values.is_empty() {
        true => is,
        false => format!("{is}: {}", and_list(&values)),
    }
}

/// The names of the values that `d` read and that are missing.
fn missing_values(d: &Diagnosis, s: &dyn Syntax) -> Vec<String> {
    let missing = d.fields.iter().filter(|(_, x)| *x == Shown::Missing);
    missing.map(|(path, _)| s.path(path)).collect()
}

/// The values that a condition read, each a name or an operand as code, with the value as `s`
/// writes it: those that the message may show.
fn values(c: &AssertedCondition, d: &Diagnosis, s: &dyn Syntax) -> Vec<(String, String)> {
    let shown = |text: String, x: &Shown| {
        if *x == Shown::Sensitive {
            return None;
        }
        // A length and the dimensions carry a name of their own, `length(xs) = 3`.
        let code = field_text(&text, x, s)?;
        let (name, value) = match code.strip_prefix(&format!("{text} = ")) {
            Some(value) => (text.as_str(), value),
            None => code.split_once(" = ")?,
        };
        Some((in_backticks(name), value.to_string()))
    };
    let fields = d
        .fields
        .iter()
        .filter_map(|(path, x)| shown(code_path(path, s), x));
    let operands = d.operands.iter().filter_map(|(at, x)| {
        let operand = c.rule.invariant.at(at)?;
        let text = match (&c.written, at.as_slice()) {
            (Some(w), [k]) => w.operands.get(*k)?.clone(),
            _ => shown_in(operand, s),
        };
        // `parse_date("2019-04-19")` shows its value itself.
        let (name, value) = shown(text, x)?;
        (!operand.is_constant() || !name.contains(&value)).then_some((name, value))
    });
    fields.chain(operands).collect()
}

/// The row `row`, with the values that the condition read there: 17 (`age` 16).
fn row_text(row: usize, c: &AssertedCondition, d: &Diagnosis, s: &dyn Syntax) -> String {
    let at = Position(row as u64).text(s);
    let values: Vec<String> = values(c, d, s)
        .into_iter()
        .map(|(name, value)| format!("{name} {value}"))
        .collect();
    match values.is_empty() {
        true => at,
        false => format!("{at} ({})", values.join(", ")),
    }
}

/// The rows named, then the number of the others: `rows 2, 5, 9, 11, 20, and 2 others`.
fn listed(mut rows: Vec<String>, all: u64) -> String {
    rows.truncate(LISTED_ROWS);
    let more = all.saturating_sub(rows.len() as u64);
    if more > 0 {
        rows.push(pluralize(more, "other", "others"));
    }
    let word = if all == 1 { "row" } else { "rows" };
    format!("{word} {}", and_list(&rows))
}

/// The causes of the errors `found`, each once: "because of division of 0 by 0".
fn because_of(found: &[&Found]) -> String {
    let mut causes: Vec<String> = Vec::new();
    for cause in found.iter().filter_map(|(_, cause, _)| *cause) {
        if !causes.iter().any(|c| c == cause.text()) {
            causes.push(cause.text().to_string());
        }
    }
    format!("because of {}", and_list(&causes))
}

/// The columns whose values a tally withholds, each once.
fn withheld(t: &Tally) -> Vec<String> {
    let mut out: Vec<String> = Vec::new();
    for (path, x) in t.found.iter().flat_map(|(_, _, d)| &d.fields) {
        if let (Shown::Sensitive, [Segment::Field(name)]) = (x, path.as_slice())
            && !out.contains(name)
        {
            out.push(name.clone());
        }
    }
    out
}

fn operation(op: Operator, args: Vec<Logic>) -> Logic {
    crate::ir::build::call(op, args)
}

fn is_missing(x: Logic) -> Logic {
    operation(Operator::IsNa, vec![x])
}

/// The conditions `all`, at least one, joined by `||`.
fn any(all: impl IntoIterator<Item = Logic>) -> Logic {
    let either = |a, b| operation(Operator::Or, vec![a, b]);
    all.into_iter().reduce(either).unwrap_or(Logic::Bool(false))
}
