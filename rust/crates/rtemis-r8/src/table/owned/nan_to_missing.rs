//! The method of a table of the core that makes `NaN` a missing value.

use std::borrow::Cow;

use super::assign::{Assignment, Values};
use super::correlation::refused;
use super::extract::columns_at;
use super::{ConvertOptions, Error, Notes, OwnedColumn, Settings, Table, TableError};
use crate::access::is_na_real;
use crate::ir::FieldType;
use crate::memory::{Budget, try_with_capacity};
use crate::table::correlation::ColumnsRefusal;
use crate::table::join::optional;
use crate::table::nan_to_missing::NanMadeMissing;

/// The double of a missing cell.
const NA_NUMBER: f64 = f64::from_bits(crate::abi::NA_DOUBLE_BITS);

const FUNCTION: &str = "R8::nan_to_missing";

/// The part of a call's memory that holds the new cells.
const CELLS: &str = "the columns without NaN";

impl Table {
    /// `(table, columns) -> (table, notes)`: the table with a missing value for each `NaN`
    /// of the columns `columns`, or of every column of doubles for `None`.
    ///
    /// The type of each of these columns admits missing values in the result, also of one
    /// that holds no `NaN`. A table whose type declares one of them without missing values
    /// gives a table without that type, and the notes state it (`type_changed`). A column
    /// keeps its facts and its marks: a unique one stays unique, since at most one of its
    /// cells becomes missing. The notes hold the number of the cells changed in each column
    /// (`nan_made_missing`). A column of integers holds no `NaN` and stays as it is.
    ///
    /// The refusals: a name that no column has or that `columns` repeats; a column that
    /// holds no numbers (`nan_column_type`); a rule that the result does not satisfy
    /// (`value_problems`); and the memory.
    ///
    /// ```
    /// use std::sync::Arc;
    /// use rtemis_r8::metadata::TableMetadata;
    /// use rtemis_r8::problem::R8Syntax;
    /// use rtemis_r8::table::owned::{OwnedColumn, Settings, Table};
    ///
    /// let names = Arc::new(["crp"].into_iter().collect());
    /// let crp = OwnedColumn::Double(vec![4.2, f64::NAN].into());
    /// let x = Table::new(2, names, vec![crp], Arc::new(TableMetadata::empty(1)))?;
    /// let (_, notes) = x.nan_to_missing(None, &Settings::default())?;
    /// assert_eq!(
    ///     notes.diagnostics(&R8Syntax)[0].headline,
    ///     "NaN became missing in 1 of 2 rows of `crp`."
    /// );
    /// # Ok::<(), rtemis_r8::Error>(())
    /// ```
    pub fn nan_to_missing(
        &self,
        columns: Option<&[&str]>,
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.done(FUNCTION, self.without_nan(columns, settings))
    }

    /// The result of [`Table::nan_to_missing()`].
    fn without_nan(
        &self,
        columns: Option<&[&str]>,
        settings: &Settings,
    ) -> Result<(Table, Notes), TableError> {
        let at = match columns {
            Some(columns) => columns_at(self.names(), columns, "columns")?,
            None => (0..self.columns().len()).collect(),
        };
        let budget = Budget::new(FUNCTION, settings.memory_limit);
        let mut made = Vec::new();
        let mut counts = Vec::new();
        let mut bytes = 0;
        for at in at {
            let name = self.names().get(at);
            let cells = match &self.columns()[at] {
                OwnedColumn::Double(cells) => cells,
                OwnedColumn::Integer(_) => continue,
                _ if columns.is_none() => continue,
                x => {
                    return Err(refused(ColumnsRefusal::NoNan {
                        column: name.to_string(),
                        held: x.kind(),
                    }));
                }
            };
            let is_nan = |x: &f64| x.is_nan() && !is_na_real(*x);
            let n = cells.iter().filter(|x| is_nan(x)).count();
            let new = match n {
                0 => cells.clone(),
                n => {
                    bytes += std::mem::size_of_val(&cells[..]) as u64;
                    budget.admit(CELLS, bytes)?;
                    let mut new = try_with_capacity(cells.len(), CELLS)?;
                    new.extend((cells.iter()).map(|x| if is_nan(x) { NA_NUMBER } else { *x }));
                    counts.push((name.to_string(), n as u64));
                    new.into()
                }
            };
            made.push((at, name, OwnedColumn::Double(new)));
        }
        // The columns that the table's type declares without missing values.
        let refusing = |name: &str| {
            let declared = self.def().columns.iter().find(|c| c.name.as_str() == name);
            declared.is_some_and(|c| !c.ty.admits_missing())
        };
        let refusing: Vec<String> = (made.iter().map(|(_, name, _)| *name))
            .filter(|name| refusing(name))
            .map(str::to_string)
            .collect();
        let (x, type_changed) = match refusing.is_empty() {
            true => (Cow::Borrowed(self), None),
            false => {
                let (x, changed) = self.as_raven(FUNCTION, refusing);
                (Cow::Owned(x), changed)
            }
        };
        let declared = |name: &str| x.def().columns.iter().any(|c| c.name.as_str() == name);
        let types: Vec<Option<FieldType>> = (made.iter())
            .map(|(at, name, _)| match declared(name) {
                true => None,
                false => optional(x.metadata().stored_type(*at).cloned()),
            })
            .collect();
        let assignments: Vec<Assignment<'_>> = (made.iter().zip(&types))
            .map(|((_, name, new), ty)| Assignment {
                column: name,
                // A unique column holds one `NaN` at most, and missing cells may repeat.
                values: Values::Converted {
                    cells: new,
                    keeps_distinct: true,
                },
                ty: ty.as_ref(),
            })
            .collect();
        let options = ConvertOptions::default();
        let (made, mut notes) = match assignments.is_empty() {
            true => (self.clone(), Notes::default()),
            false => x.assigned(&assignments, &[], &[], &options, settings)?,
        };
        if notes.facts_dropped.function.is_some() {
            notes.facts_dropped.function = Some(FUNCTION.to_string());
        }
        notes.memory_share = budget.share().or(notes.memory_share);
        notes.nan_made_missing = (!counts.is_empty()).then(|| NanMadeMissing {
            columns: counts,
            rows: self.rows() as u64,
        });
        notes.type_changed = type_changed;
        Ok((made, notes))
    }
}

#[cfg(test)]
mod tests;
