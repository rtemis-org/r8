//! Where the calculations of a call give `NaN`, as the notes of the call state it.

use super::error::TableError;
use super::{OwnedView, Table};
use crate::diagnostic::calculation_nan::{CalculationNan, NanPlaces};
use crate::rules::calc::Computed;

/// [`CalculationNan::of_columns()`] of the table `x`.
pub(super) fn nan_results(
    columns: &[Computed],
    names: &[&str],
    (x, by): (&Table, &[&str]),
    places: &NanPlaces,
) -> Vec<CalculationNan> {
    CalculationNan::of_columns(columns, names, (OwnedView::new(x), x.def(), by), places)
}

/// The refusal `why` of the columns of a call, or, where its first problem is a missing
/// value of a column in which one of `nan` states a `NaN`, that of the calculation.
pub(super) fn explained(why: TableError, nan: &[CalculationNan]) -> TableError {
    let found = match &why {
        TableError::Invalid(errors) => CalculationNan::of_problem(errors.first(), nan),
        _ => None,
    };
    match found {
        Some(n) => TableError::Nan(Box::new(n.clone())),
        None => why,
    }
}

#[cfg(test)]
mod tests;
