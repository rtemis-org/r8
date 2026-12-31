//! The message of a calculation that gives `NaN` ([`CalculationNan`]), and the refusal of
//! one whose column has bounds.

use super::{Diagnostic, Kind, MISSING_VALUES, Severity, Suggestion};
use crate::access::Access;
use crate::ir::{Logic, TableDef};
use crate::message::{group_digits, in_backticks, pluralize};
use crate::problem::{Segment, Syntax, and_list};
use crate::rules::calc::{Computed, NanEffect, NanFound};
use crate::rules::key_cells::{group_cells, group_text};
use crate::rules::text::text_in;
use crate::rules::{Shown, Undefined};
use crate::validate::ValueError;

/// What a message about `NaN` names.
#[derive(Debug, Clone, PartialEq)]
pub enum NanSubject {
    /// The column that a calculation gives.
    Column(String),
    /// A calculation outside a table.
    Calculation(Logic),
}

/// The places that a calculation gives a value for.
#[derive(Debug, Clone, PartialEq)]
pub enum NanPlaces {
    /// The rows of a table.
    Rows,
    /// The groups of the rows; the cells of the keys of the first group with a `NaN`,
    /// where they read.
    Groups(Option<Vec<(String, Shown)>>),
    /// The items of an array.
    Items,
    /// One value.
    One,
    /// The cells of a pivot that no row gives.
    CellsWithoutRows,
}

/// The message `calculation_nan`: where an operation of a calculation gives `NaN` of values
/// that are not, and why.
///
/// ```text
/// `ratio` is NaN in 2 of 8 rows, first in row 4: division of 0 by 0. [calculation_nan]
///   Suggestion: to give a missing value instead, write `if a == 0 && b == 0 { missing } else { a / b }`
/// ```
#[derive(Debug, Clone, PartialEq)]
pub struct CalculationNan {
    /// What the calculation gives.
    pub subject: NanSubject,
    /// What follows from the `NaN`.
    pub effect: NanEffect,
    /// The places.
    pub places: NanPlaces,
    /// The number of places with a `NaN`, at least one.
    pub count: u64,
    /// The number of places.
    pub of: u64,
    /// The first place with a `NaN`, from 0.
    pub first: u64,
    /// Why the first is `NaN`.
    pub cause: Undefined,
    /// The calculation that gives a missing value in these places, where one comparison
    /// states the fault.
    pub guarded: Option<Logic>,
    /// The infinite values that the calculation reads in the first, for the cause
    /// [`Undefined::InfiniteValues`], by their names.
    pub infinite: Vec<(String, f64)>,
    /// The place of the calculation within the one that its user wrote, `/mean/0`; empty
    /// for the whole.
    pub path: String,
}

impl CalculationNan {
    /// The code of the message.
    pub const CODE: &'static str = "calculation_nan";

    /// `(columns, names, (table, declaration, keys), places) -> results`: where the
    /// calculations that give `columns`, named `names`, give `NaN`: in `places`, of which
    /// groups are those of the rows of `table` by `by`, or in the rows that an aggregate
    /// leaves out.
    pub fn of_columns<'a, A: Access<'a>, N: AsRef<str>>(
        columns: &[Computed],
        names: &[N],
        (table, def, by): (A, &TableDef, &[&str]),
        places: &NanPlaces,
    ) -> Vec<CalculationNan> {
        let of_column = |(c, name): (&Computed, &N)| {
            let name = name.as_ref().to_string();
            let result = move |n: &NanFound| CalculationNan {
                subject: NanSubject::Column(name.clone()),
                effect: n.effect,
                places: match (n.effect, places) {
                    (NanEffect::LeftOut, _) => NanPlaces::Rows,
                    (_, NanPlaces::Groups(_)) => {
                        let row = n.first_row.unwrap_or(n.found.row);
                        NanPlaces::Groups(group_cells(table, def, by, row))
                    }
                    (_, places) => places.clone(),
                },
                count: n.found.count as u64,
                of: n.of as u64,
                first: n.found.row as u64,
                cause: n.found.cause,
                guarded: n.guarded.as_deref().cloned(),
                infinite: n.infinite.clone(),
                path: String::new(),
            };
            c.nan.iter().map(result).collect::<Vec<_>>()
        };
        columns.iter().zip(names).flat_map(of_column).collect()
    }

    /// Of `all`, the one that states why the column of `error`, the first problem of the
    /// columns of a call, holds a `NaN` that its type refuses.
    pub fn of_problem<'n>(
        error: Option<&ValueError>,
        all: &'n [CalculationNan],
    ) -> Option<&'n CalculationNan> {
        let error = error.filter(|e| e.code == "nan_value")?;
        let Some(Segment::Column(name)) = error.segments.first() else {
            return None;
        };
        let is_of = |n: &&CalculationNan| {
            n.effect == NanEffect::Nan && matches!(&n.subject, NanSubject::Column(c) if c == name)
        };
        all.iter().find(is_of)
    }

    /// Adds the places to those of the same calculation in `all`.
    pub(crate) fn added_to(self, all: &mut Vec<CalculationNan>) {
        let is_same = |x: &&mut CalculationNan| {
            (&x.path, x.effect, &x.subject) == (&self.path, self.effect, &self.subject)
        };
        match all.iter_mut().find(is_same) {
            Some(x) => {
                x.count += self.count;
                x.of = match x.effect {
                    NanEffect::LeftOut => x.of + self.of,
                    _ => x.of,
                };
            }
            None => all.push(self),
        }
    }

    /// The cause in the first place, with the infinite values read there.
    fn cause(&self, s: &dyn Syntax) -> String {
        let shown = |(name, x): &(String, f64)| {
            format!("{} is {}", s.name(name), s.shown(&Shown::number(*x)))
        };
        let infinite: Vec<String> = self.infinite.iter().map(shown).collect();
        match infinite.is_empty() {
            true => self.cause.text().to_string(),
            false => format!("{} ({})", self.cause.text(), and_list(&infinite)),
        }
    }

    fn subject(&self, s: &dyn Syntax) -> String {
        match &self.subject {
            NanSubject::Column(name) => s.name(name),
            NanSubject::Calculation(e) => in_backticks(&text_in(e, s)),
        }
    }

    /// `2 of 8 rows`.
    fn counted(&self) -> String {
        let (one, many) = match self.places {
            NanPlaces::Groups(_) => ("group", "groups"),
            NanPlaces::Items => ("item", "items"),
            NanPlaces::CellsWithoutRows => ("cell without rows", "cells without rows"),
            NanPlaces::Rows | NanPlaces::One => ("row", "rows"),
        };
        match self.places {
            NanPlaces::CellsWithoutRows if self.count == 1 => format!("the {one}"),
            NanPlaces::CellsWithoutRows => format!("the {}", pluralize(self.count, one, many)),
            _ => {
                let count = group_digits(self.count);
                format!("{count} of {}", pluralize(self.of, one, many))
            }
        }
    }

    /// `, first in row 4`, and `, in row 4` for one place.
    fn first(&self, s: &dyn Syntax) -> String {
        let row = || group_digits(self.first + 1);
        let place = match &self.places {
            NanPlaces::Rows => format!("row {}", row()),
            NanPlaces::Items => format!("item {}", row()),
            NanPlaces::Groups(Some(keys)) => format!("the group {}", group_text(keys, s)),
            NanPlaces::Groups(None) | NanPlaces::One | NanPlaces::CellsWithoutRows => {
                return String::new();
            }
        };
        let first = if self.count == 1 { "" } else { "first " };
        format!(", {first}in {place}")
    }

    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let (subject, cause) = (self.subject(s), self.cause(s));
        let (counted, first) = (self.counted(), self.first(s));
        let headline = match (self.effect, &self.places) {
            (NanEffect::LeftOut, _) => {
                format!(
                    "{subject} leaves out {counted}, where the calculation is NaN: {cause}{first}."
                )
            }
            (NanEffect::Missing, NanPlaces::One) => {
                format!("{subject} is missing, because its calculation is NaN: {cause}.")
            }
            (NanEffect::Missing, _) => {
                format!(
                    "{subject} is missing in {counted}, where its calculation is NaN: {cause}{first}."
                )
            }
            (NanEffect::Nan, NanPlaces::One) => format!("{subject} is NaN: {cause}."),
            (NanEffect::Nan, NanPlaces::CellsWithoutRows)
                if self.cause == Undefined::DivisionByZero =>
            {
                format!("{subject} is NaN in {counted}, where 0 was divided by 0.")
            }
            (NanEffect::Nan, _) => format!("{subject} is NaN in {counted}{first}: {cause}."),
        };
        let guarded = self.guarded.as_ref().map(|e| in_backticks(&text_in(e, s)));
        let suggestion = match (self.effect, &self.places) {
            (_, NanPlaces::CellsWithoutRows) => Some(format!(
                "give {}, the value of the cells without rows",
                s.name("fill")
            )),
            (NanEffect::Nan, _) => {
                guarded.map(|e| format!("to give a missing value instead, write {e}"))
            }
            (NanEffect::LeftOut, _) => {
                guarded.map(|e| format!("to leave them out without this message, write {e}"))
            }
            (NanEffect::Missing, _) => None,
        };
        Diagnostic {
            suggestions: suggestion.map(Suggestion::words).into_iter().collect(),
            ..Diagnostic::new(Self::CODE, MISSING_VALUES, Severity::Info, headline)
        }
    }

    /// The refusal of the calculation as a column whose type has a bound, which no `NaN`
    /// is within, `expression_no_value`.
    pub fn refusal(&self, s: &dyn Syntax) -> Diagnostic {
        let (subject, cause) = (self.subject(s), self.cause(s));
        let every = match self.places {
            NanPlaces::Groups(_) => " in every group",
            NanPlaces::Rows => " in every row",
            _ => "",
        };
        let place = match self.places {
            NanPlaces::One => String::new(),
            _ => format!(" in {}{}", self.counted(), self.first(s)),
        };
        let headline = format!(
            "{subject} must be within the bounds of its type{every}, and it is NaN{place}: {cause}."
        );
        Diagnostic::new(
            "expression_no_value",
            Kind::Value,
            Severity::Error,
            headline,
        )
    }
}

/// The summary of the messages `calculation_nan` that a command counted, by function, each
/// with its number of calls: `None` where it counted none.
///
/// ```text
/// `r8set()` met a calculation that is NaN in 3 further calls. [calculation_nan_repeated]
/// ```
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let code = "calculation_nan_repeated";
    Diagnostic::summary(code, MISSING_VALUES, calls, true, s, |f, further| {
        format!(
            "{} met a calculation that is NaN in {further}.",
            f.unwrap_or("Calls")
        )
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::Neutral;

    fn found(effect: NanEffect, places: NanPlaces, count: u64) -> CalculationNan {
        CalculationNan {
            subject: NanSubject::Column("ratio".into()),
            effect,
            places,
            count,
            of: 4_934,
            first: 1_203,
            cause: Undefined::DivisionByZero,
            guarded: None,
            infinite: Vec::new(),
            path: String::new(),
        }
    }

    #[test]
    fn the_message_names_the_places_and_the_cause() {
        use NanEffect::{LeftOut, Missing, Nan};
        let keys = vec![(
            "sex".to_string(),
            Shown::String {
                text: "m".into(),
                cut: false,
            },
        )];
        for (effect, places, count, expected) in [
            (
                Nan,
                NanPlaces::Rows,
                1_200,
                "`ratio` is NaN in 1,200 of 4,934 rows, first in row 1,204: division of 0 by 0.",
            ),
            (
                Nan,
                NanPlaces::Rows,
                1,
                "`ratio` is NaN in 1 of 4,934 rows, in row 1,204: division of 0 by 0.",
            ),
            (
                Nan,
                NanPlaces::Groups(Some(keys)),
                2,
                "`ratio` is NaN in 2 of 4,934 groups, first in the group `sex` = \"m\": division of 0 by 0.",
            ),
            (
                Nan,
                NanPlaces::One,
                1,
                "`ratio` is NaN: division of 0 by 0.",
            ),
            (
                Nan,
                NanPlaces::CellsWithoutRows,
                3,
                "`ratio` is NaN in the 3 cells without rows, where 0 was divided by 0.",
            ),
            (
                Missing,
                NanPlaces::Items,
                2,
                "`ratio` is missing in 2 of 4,934 items, where its calculation is NaN: division of 0 by 0, first in item 1,204.",
            ),
            (
                LeftOut,
                NanPlaces::Rows,
                2,
                "`ratio` leaves out 2 of 4,934 rows, where the calculation is NaN: division of 0 by 0, first in row 1,204.",
            ),
        ] {
            assert_eq!(
                found(effect, places, count).record(&Neutral).headline,
                expected
            );
        }
        assert_eq!(
            found(Nan, NanPlaces::Rows, 2).refusal(&Neutral).headline,
            "`ratio` must be within the bounds of its type in every row, and it is NaN in 2 of 4,934 rows, first in row 1,204: division of 0 by 0."
        );
    }
}
