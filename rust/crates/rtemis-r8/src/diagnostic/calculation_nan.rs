//! The message of a calculation that gives `NaN` ([`CalculationNan`]), and the refusal of
//! one whose column has bounds.

use super::{Diagnostic, Kind, MISSING_VALUES, Severity, Suggestion};
use crate::access::Access;
use crate::ir::{Logic, Operator, TableDef};
use crate::message::{group_digits, in_backticks, pluralize};
use crate::problem::{Problem, Segment, Syntax, and_list};
use crate::rules::calc::Computed;
use crate::rules::key_cells::{group_cells, group_text};
use crate::rules::text::{call_text_in, operator_in, text_in};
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
    /// The pairs of columns; the names of the first pair with a `NaN`.
    Pairs(String, String),
}

impl NanPlaces {
    /// `2 of 8 rows`.
    pub(super) fn counted(&self, count: u64, of: u64) -> String {
        let (one, many) = match self {
            NanPlaces::Groups(_) => ("group", "groups"),
            NanPlaces::Items => ("item", "items"),
            NanPlaces::CellsWithoutRows => ("cell without rows", "cells without rows"),
            NanPlaces::Pairs(..) => ("pair", "pairs"),
            NanPlaces::Rows | NanPlaces::One => ("row", "rows"),
        };
        match self {
            NanPlaces::CellsWithoutRows if count == 1 => format!("the {one}"),
            NanPlaces::CellsWithoutRows => format!("the {}", pluralize(count, one, many)),
            _ => format!("{} of {}", group_digits(count), pluralize(of, one, many)),
        }
    }

    /// `, first in row 4`, and `, in row 4` for one place.
    pub(super) fn first(&self, first: u64, count: u64, s: &dyn Syntax) -> String {
        let row = || group_digits(first + 1);
        let place = match self {
            NanPlaces::Pairs(x, y) => {
                format!("the pair of {} and {}", s.name(x), s.name(y))
            }
            NanPlaces::Rows => format!("row {}", row()),
            NanPlaces::Items => format!("item {}", row()),
            NanPlaces::Groups(Some(keys)) => format!("the group {}", group_text(keys, s)),
            NanPlaces::Groups(None) | NanPlaces::One | NanPlaces::CellsWithoutRows => {
                return String::new();
            }
        };
        let first = if count == 1 { "" } else { "first " };
        format!(", {first}in {place}")
    }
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
    /// The bound of the column's type, which refuses the `NaN` ([`CalculationNan::refusal()`]).
    pub bound: Option<Problem>,
}

impl CalculationNan {
    /// The code of the message.
    pub const CODE: &'static str = "calculation_nan";

    /// `(columns, names, (table, declaration, keys), places) -> results`: where the
    /// calculations that give `columns`, named `names`, give `NaN`: in `places`, of which
    /// groups are those of the rows of `table` by `by`.
    pub fn of_columns<'a, A: Access<'a>, N: AsRef<str>>(
        columns: &[Computed],
        names: &[N],
        (table, def, by): (A, &TableDef, &[&str]),
        places: &NanPlaces,
    ) -> Vec<CalculationNan> {
        let of_column = |(c, name): (&Computed, &N)| {
            let name = name.as_ref().to_string();
            c.nan.as_ref().map(|n| CalculationNan {
                subject: NanSubject::Column(name),
                places: match places {
                    NanPlaces::Groups(_) => {
                        let row = n.first_row.unwrap_or(n.found.row);
                        NanPlaces::Groups(group_cells(table, def, by, row))
                    }
                    places => places.clone(),
                },
                count: n.found.count as u64,
                of: n.of as u64,
                first: n.found.row as u64,
                cause: n.found.cause,
                guarded: n.guarded.as_deref().cloned(),
                infinite: n.infinite.clone(),
                path: String::new(),
                bound: None,
            })
        };
        columns.iter().zip(names).filter_map(of_column).collect()
    }

    /// Of `all`, the one that states why the column of `error`, the first problem of the
    /// columns of a call, holds a `NaN` that its type refuses.
    pub fn of_problem(
        error: Option<&ValueError>,
        all: &[CalculationNan],
    ) -> Option<CalculationNan> {
        let error = error.filter(|e| e.code == "nan_value")?;
        let Some(Segment::Column(name)) = error.segments.first() else {
            return None;
        };
        let is_of = |n: &&CalculationNan| matches!(&n.subject, NanSubject::Column(c) if c == name);
        all.iter().find(is_of).map(|n| CalculationNan {
            bound: error.problem.clone(),
            ..n.clone()
        })
    }

    /// Adds the places to those of the same calculation in `all`.
    pub(crate) fn added_to(self, all: &mut Vec<CalculationNan>) {
        let is_same =
            |x: &&mut CalculationNan| (&x.path, &x.subject) == (&self.path, &self.subject);
        match all.iter_mut().find(is_same) {
            Some(x) => x.count += self.count,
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

    fn first(&self, s: &dyn Syntax) -> String {
        self.places.first(self.first, self.count, s)
    }

    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let (subject, cause) = (self.subject(s), self.cause(s));
        let (counted, first) = (self.places.counted(self.count, self.of), self.first(s));
        let headline = match &self.places {
            NanPlaces::One => format!("{subject} is NaN: {cause}."),
            NanPlaces::CellsWithoutRows if self.cause == Undefined::DivisionByZero => {
                format!("{subject} is NaN in {counted}, where 0 was divided by 0.")
            }
            _ => format!("{subject} is NaN in {counted}{first}: {cause}."),
        };
        let guarded = self
            .guarded
            .as_ref()
            .map(|e| in_backticks(&call_text_in(e, s)));
        let suggestion = match &self.places {
            NanPlaces::CellsWithoutRows => Some(format!(
                "give {}, the value of the cells without rows",
                s.name("fill")
            )),
            _ => guarded.map(|e| format!("to give a missing value instead, write {e}")),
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
            _ => {
                let counted = self.places.counted(self.count, self.of);
                format!(" in {counted}{}", self.first(s))
            }
        };
        let bound = self.bound.as_ref().and_then(|p| p.requirement(s));
        let bound = bound.unwrap_or_else(|| "be within the bounds of its type".into());
        let headline = format!("{subject} must {bound}{every}, and it is NaN{place}: {cause}.");
        let missing = in_backticks(&operator_in(Operator::NanToMissing, s));
        let other = format!(
            "change the calculation to give a number there, or a missing value with {missing}"
        );
        Diagnostic {
            suggestions: vec![Suggestion::words(other)],
            ..Diagnostic::new(
                "expression_no_value",
                Kind::Value,
                Severity::Error,
                headline,
            )
        }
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

    fn found(places: NanPlaces, count: u64) -> CalculationNan {
        CalculationNan {
            subject: NanSubject::Column("ratio".into()),
            places,
            count,
            of: 4_934,
            first: 1_203,
            cause: Undefined::DivisionByZero,
            guarded: None,
            infinite: Vec::new(),
            path: String::new(),
            bound: Some(Problem::AtLeast(crate::problem::Lit::Num(0.0))),
        }
    }

    #[test]
    fn the_message_names_the_places_and_the_cause() {
        let keys = vec![(
            "sex".to_string(),
            Shown::String {
                text: "m".into(),
                cut: false,
            },
        )];
        for (places, count, expected) in [
            (
                NanPlaces::Rows,
                1_200,
                "`ratio` is NaN in 1,200 of 4,934 rows, first in row 1,204: division of 0 by 0.",
            ),
            (
                NanPlaces::Rows,
                1,
                "`ratio` is NaN in 1 of 4,934 rows, in row 1,204: division of 0 by 0.",
            ),
            (
                NanPlaces::Groups(Some(keys)),
                2,
                "`ratio` is NaN in 2 of 4,934 groups, first in the group `sex` = \"m\": division of 0 by 0.",
            ),
            (NanPlaces::One, 1, "`ratio` is NaN: division of 0 by 0."),
            (
                NanPlaces::CellsWithoutRows,
                3,
                "`ratio` is NaN in the 3 cells without rows, where 0 was divided by 0.",
            ),
        ] {
            assert_eq!(found(places, count).record(&Neutral).headline, expected);
        }
        assert_eq!(
            found(NanPlaces::Rows, 2).refusal(&Neutral).headline,
            "`ratio` must be at least 0 in every row, and it is NaN in 2 of 4,934 rows, first in row 1,204: division of 0 by 0."
        );
    }
}
