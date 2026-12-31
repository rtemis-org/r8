//! What the ranks, the extremes, the correlations, and `r8nan_to_missing()` refuse of a
//! table's columns.

use super::MOST_COLUMNS;
use crate::diagnostic::{Object, PairKind, Received, Refusal, Suggestion};
use crate::message::group_digits;
use crate::metadata::{ColumnKind, factor_words};
use crate::problem::Syntax;

/// The refusal of the columns that a call names, each with the column or the argument
/// that it refuses.
#[allow(missing_docs)]
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum ColumnsRefusal {
    /// Fewer than two columns to correlate: `column`, or none. `each` is the text of the
    /// `each()` that alone selects them, where the call names no column itself.
    Few {
        column: Option<String>,
        each: Option<String>,
    },
    /// No column by which to compare the rows, given to the argument `argument` of
    /// `function`, which compares every column without it.
    NoneCompared {
        argument: &'static str,
        function: &'static str,
    },
    /// A column to correlate holds no numbers.
    NotNumbers { column: String, held: ColumnKind },
    /// A column to rank has cells without an order.
    NoOrder { column: String, held: ColumnKind },
    /// A column whose extremes are asked for has cells without an order.
    NoExtreme { column: String, held: ColumnKind },
    /// A column whose `NaN` a call makes missing holds no numbers.
    NoNan { column: String, held: ColumnKind },
    /// More columns than one call correlates.
    Count { columns: u64 },
}

/// The pairs of `columns` columns, each pair once.
pub(crate) fn pairs(columns: u64) -> u64 {
    columns * columns.saturating_sub(1) / 2
}

impl Refusal for ColumnsRefusal {
    fn code(&self) -> String {
        match self {
            ColumnsRefusal::NotNumbers { .. } => "correlation_column_type",
            ColumnsRefusal::NoNan { .. } => "nan_column_type",
            ColumnsRefusal::Few { .. } => "correlation_columns",
            ColumnsRefusal::NoneCompared { .. } => "compared_columns",
            ColumnsRefusal::NoOrder { .. } => "rank_column_type",
            ColumnsRefusal::NoExtreme { .. } => "extreme_column_type",
            ColumnsRefusal::Count { .. } => "correlation_columns",
        }
        .to_string()
    }

    fn kind(&self) -> PairKind {
        PairKind::Argument
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        let given = self.received(s).text.expect("what was given");
        if let ColumnsRefusal::Few {
            each: Some(each), ..
        } = self
        {
            return format!("`{each}` must match {}, not {given}.", self.expected(s));
        }
        let name = s.name(self.argument().expect("an argument"));
        format!("{name} must name {}, not {given}.", self.expected(s))
    }

    fn expected(&self, s: &dyn Syntax) -> String {
        match self {
            ColumnsRefusal::NotNumbers { .. } | ColumnsRefusal::NoNan { .. } => {
                "columns of numbers".to_string()
            }
            ColumnsRefusal::Few { .. } => "at least two columns".to_string(),
            ColumnsRefusal::NoneCompared { .. } => "at least one column".to_string(),
            ColumnsRefusal::NoOrder { .. } => {
                format!(
                    "a column of numbers, dates, or date-times, or {}",
                    factor_words(true, true, s)
                )
            }
            ColumnsRefusal::NoExtreme { .. } => {
                format!(
                    "columns of numbers, dates, or date-times, or {}",
                    factor_words(true, false, s)
                )
            }
            ColumnsRefusal::Count { .. } => {
                format!("at most {} columns", group_digits(MOST_COLUMNS as u64))
            }
        }
    }

    fn received(&self, s: &dyn Syntax) -> Received {
        let text = match self {
            ColumnsRefusal::Few {
                column: Some(column),
                ..
            } => format!("one, {}", s.name(column)),
            ColumnsRefusal::Few { column: None, .. } | ColumnsRefusal::NoneCompared { .. } => {
                "none".to_string()
            }
            ColumnsRefusal::NotNumbers { column, held }
            | ColumnsRefusal::NoNan { column, held }
            | ColumnsRefusal::NoOrder { column, held }
            | ColumnsRefusal::NoExtreme { column, held } => {
                format!("{}, {} column", s.name(column), held.noun_in(s))
            }
            ColumnsRefusal::Count { columns } => format!(
                "{}, which make {} pairs",
                group_digits(*columns),
                group_digits(pairs(*columns))
            ),
        };
        Received {
            text: Some(text),
            ..Received::of(Object::Other)
        }
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        let words = match self {
            ColumnsRefusal::NoOrder {
                held: ColumnKind::Factor { .. },
                ..
            }
            | ColumnsRefusal::NoExtreme {
                held: ColumnKind::Factor { .. },
                ..
            } => match s.has_type_text() {
                true => "declare the column as ordinal, if its levels have an order".to_string(),
                false => "declare the factor as ordered, if its levels have an order".to_string(),
            },
            ColumnsRefusal::NoNan { column, .. } => format!(
                "leave {} out of `columns`, since only a column of doubles can hold NaN",
                s.name(column)
            ),
            ColumnsRefusal::NotNumbers { column, .. }
            | ColumnsRefusal::NoExtreme { column, .. } => {
                format!("leave {} out of `columns`", s.name(column))
            }
            ColumnsRefusal::NoOrder { held, .. } => {
                format!(
                    "name another column, since {} column has no ranks",
                    held.noun_in(s)
                )
            }
            ColumnsRefusal::Few {
                column: Some(_),
                each: None,
            } => "add another column of numbers to `columns`".to_string(),
            ColumnsRefusal::Few { .. } => "name the columns of numbers to correlate".to_string(),
            ColumnsRefusal::NoneCompared { argument, .. } => {
                format!("leave {} out to compare every column", s.name(argument))
            }
            ColumnsRefusal::Count { .. } => "name fewer columns in `columns`".to_string(),
        };
        vec![Suggestion::words(words)]
    }

    fn function(&self) -> Option<String> {
        let name = match self {
            ColumnsRefusal::NoneCompared { function, .. } => function,
            ColumnsRefusal::NoOrder { .. } => "R8::rank",
            ColumnsRefusal::NoNan { .. } => "R8::nan_to_missing",
            ColumnsRefusal::NoExtreme { .. } => "R8::rows_at_extremes",
            _ => "R8::pairwise_cor",
        };
        Some(name.to_string())
    }

    fn argument(&self) -> Option<&str> {
        Some(match self {
            ColumnsRefusal::NoneCompared { argument, .. } => argument,
            ColumnsRefusal::NoOrder { .. } => "column",
            _ => "columns",
        })
    }
}
