//! The message of a comparison with `NaN` ([`ComparisonNan`]).

use super::calculation_nan::{NanPlaces, NanSubject};
use super::{Diagnostic, MISSING_VALUES, Severity, Suggestion};
use crate::access::Access;
use crate::ir::{Logic, Operator, TableDef};
use crate::message::in_backticks;
use crate::problem::Syntax;
use crate::rules::calc::Computed;
use crate::rules::key_cells::group_cells;
use crate::rules::text::{as_code, operator_in, text_in};
use crate::rules::{ComparedNan, Undefined};

/// The message `comparison_nan` of a condition or a calculation in which a comparison with
/// `NaN` decides a value: such a comparison is false, and one by `!=` is true.
///
/// ```text
/// `a / b > 1` compared NaN in 2 of 8 rows, first in row 4: division of 0 by 0. [comparison_nan]
///   A comparison with NaN is false, and `!=` is true
///   Suggestion: to find these rows, use the condition `is_nan(a / b)`
/// ```
#[derive(Debug, Clone, PartialEq)]
pub struct ComparisonNan {
    /// The condition or the calculation.
    pub subject: NanSubject,
    /// The places.
    pub places: NanPlaces,
    /// The number of places in which a comparison meets a `NaN`, at least one.
    pub count: u64,
    /// The number of places.
    pub of: u64,
    /// The first of these places, from 0.
    pub first: u64,
    /// Why the first is `NaN`; `None` for a `NaN` that a value holds.
    pub cause: Option<Undefined>,
    /// The place of the calculation within the one that its user wrote, `/mean/0`; empty
    /// for the whole.
    pub path: String,
}

impl ComparisonNan {
    /// The code of the message.
    pub const CODE: &'static str = "comparison_nan";

    /// `(subject, found, places) -> message`: the comparisons `found` of `subject`.
    pub(crate) fn new(subject: NanSubject, found: &ComparedNan, places: NanPlaces) -> Self {
        ComparisonNan {
            subject,
            places,
            count: found.count as u64,
            of: found.of as u64,
            first: found.first as u64,
            cause: found.cause,
            path: String::new(),
        }
    }

    /// `(columns, names, (table, declaration, keys)) -> messages`: those of the calculations
    /// that give `columns`, named `names`, over the rows of `table` or their groups by `by`.
    pub fn of_columns<'a, A: Access<'a>, N: AsRef<str>>(
        columns: &[Computed],
        names: &[N],
        (table, def, by): (A, &TableDef, &[&str]),
    ) -> Vec<ComparisonNan> {
        let of_column = |(c, name): (&Computed, &N)| {
            let of = |(found, first_row): &(ComparedNan, Option<usize>)| {
                let places = match found.by_group {
                    true if by.is_empty() && found.of == 1 => NanPlaces::One,
                    true => {
                        NanPlaces::Groups(first_row.and_then(|r| group_cells(table, def, by, r)))
                    }
                    false => NanPlaces::Rows,
                };
                let subject = NanSubject::Column(name.as_ref().to_string());
                ComparisonNan::new(subject, found, places)
            };
            c.compared.iter().map(of).collect::<Vec<_>>()
        };
        columns.iter().zip(names).flat_map(of_column).collect()
    }

    /// Adds the places to those of the same calculation in `all`.
    pub(crate) fn added_to(self, all: &mut Vec<ComparisonNan>) {
        let is_same = |x: &&mut ComparisonNan| (&x.path, &x.subject) == (&self.path, &self.subject);
        match all.iter_mut().find(is_same) {
            Some(x) => x.count += self.count,
            None => all.push(self),
        }
    }

    /// The message of a condition over the rows of both, each of another part of them.
    pub fn joined(self, more: ComparisonNan) -> ComparisonNan {
        ComparisonNan {
            count: self.count + more.count,
            of: self.of + more.of,
            ..self
        }
    }

    /// The message of a condition over some rows of a file, of which `row(k)` is the row
    /// `k`, both from 0.
    pub fn map_rows(self, row: impl Fn(u64) -> u64) -> ComparisonNan {
        ComparisonNan {
            first: row(self.first),
            ..self
        }
    }

    /// The message of a condition over `rows` rows.
    pub fn over(self, rows: u64) -> ComparisonNan {
        ComparisonNan { of: rows, ..self }
    }

    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let subject = match &self.subject {
            NanSubject::Column(name) => format!("The calculation of {}", s.name(name)),
            NanSubject::Calculation(e) => in_backticks(&text_in(e, s)),
        };
        let place = match self.places {
            NanPlaces::One => String::new(),
            _ => {
                let counted = self.places.counted(self.count, self.of);
                let first = self.places.first(self.first, self.count, s);
                format!(" in {counted}{first}")
            }
        };
        let cause = self.cause.map(|c| format!(": {}", c.text()));
        let headline = format!(
            "{subject} compared NaN{place}{}.",
            cause.unwrap_or_default()
        );
        let test = match &self.subject {
            NanSubject::Calculation(e) if self.places == NanPlaces::Rows => compared_in(e),
            _ => None,
        };
        let suggestion = test.map(|e| {
            let test = crate::ir::build::call(Operator::IsNan, vec![e.clone()]);
            let these = if self.count == 1 {
                "this row"
            } else {
                "these rows"
            };
            let test = in_backticks(&as_code(&text_in(&test, s), s));
            format!("to find {these}, use the condition {test}")
        });
        let suggestion = suggestion.unwrap_or_else(|| {
            let test = in_backticks(&operator_in(Operator::IsNan, s));
            format!("test for NaN with {test}")
        });
        Diagnostic {
            detail: Some("  A comparison with NaN is false, and `!=` is true".into()),
            suggestions: vec![Suggestion::words(suggestion)],
            ..Diagnostic::new(Self::CODE, MISSING_VALUES, Severity::Info, headline)
        }
    }
}

/// The operand of the one comparison of `e` that can be `NaN`: `None` where several can.
fn compared_in(e: &Logic) -> Option<&Logic> {
    use Operator as O;
    fn collect<'e>(e: &'e Logic, out: &mut Vec<&'e Logic>) {
        if let Logic::Call { op, args } = e
            && matches!(
                op,
                O::StrictEq | O::StrictNe | O::Lt | O::Le | O::Gt | O::Ge | O::In
            )
        {
            out.extend(args.iter().filter(|x| !crate::rules::reads(x).is_empty()));
        } else {
            e.operands().iter().for_each(|x| collect(x, out));
        }
    }
    let mut found = Vec::new();
    collect(e, &mut found);
    match found[..] {
        [x] => Some(x),
        _ => None,
    }
}

/// The summary of the messages `comparison_nan` that a command counted, by function, each
/// with its number of calls: `None` where it counted none.
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let code = "comparison_nan_repeated";
    Diagnostic::summary(code, MISSING_VALUES, calls, true, s, |f, further| {
        let f = f.unwrap_or("Calls");
        format!("{f} compared NaN in {further}; a comparison with NaN is false.")
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::Neutral;

    #[test]
    fn the_message_names_the_places_the_cause_and_what_follows() {
        let of = |text: &str, places, count, cause| {
            let session = &crate::rules::NoSession;
            let place = crate::rules::ExprPlace::Filter;
            let e = crate::rules::parse(text, place, session).unwrap();
            let message = ComparisonNan {
                subject: NanSubject::Calculation(e),
                places,
                count,
                of: 4_934,
                first: 1_203,
                cause,
                path: String::new(),
            };
            message.record(&Neutral).render(&Neutral)
        };
        let zero = Some(Undefined::DivisionByZero);
        let detail = "  A comparison with NaN is false, and `!=` is true";
        assert_eq!(
            of("a / b > 1", NanPlaces::Rows, 2, zero),
            format!(
                "`a / b > 1` compared NaN in 2 of 4,934 rows, first in row 1,204: division of 0 by 0. [comparison_nan]\n{detail}\n  \
                 Suggestion: to find these rows, use the condition `is_nan(a / b)`"
            )
        );
        assert_eq!(
            of("!(a > 1)", NanPlaces::Rows, 1, None),
            format!(
                "`!(a > 1)` compared NaN in 1 of 4,934 rows, in row 1,204. [comparison_nan]\n{detail}\n  \
                 Suggestion: to find this row, use the condition `is_nan(a)`"
            )
        );
        // Either operand can be the `NaN`, so that no one test finds the rows.
        assert_eq!(
            of("a > b", NanPlaces::One, 1, zero),
            format!(
                "`a > b` compared NaN: division of 0 by 0. [comparison_nan]\n{detail}\n  Suggestion: test for NaN with `is_nan()`"
            )
        );
    }
}
