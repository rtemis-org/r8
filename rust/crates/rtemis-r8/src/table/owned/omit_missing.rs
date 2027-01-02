//! The methods of a table of the core that leave out the rows with a missing value, and that
//! refuse one.

use super::extract::columns_at;
use super::{Error, Notes, OwnedColumn, Settings, Table, TableError, Worded};
use crate::abi::NA_INTEGER;
use crate::access::{count_where, is_na_real};
use crate::name_index::{NameIndex, find_at};
use crate::table::extract::{ExtractCall, Rows};
use crate::table::omit_missing::{Gaps, REQUIRE, never_missing};

impl Table {
    /// `(table, columns) -> (table, notes)`: the rows, in order, that have a value in each of
    /// the columns `columns`, or in every column for `None`.
    ///
    /// The type of each of these columns is without its missing value in the result,
    /// `double` for `double?`, also of a column that holds none. A column that the table's
    /// type declares keeps its declared type, and the result is of the type of the table. Each
    /// column keeps its facts and its marks. A `NaN` is a value. The notes hold the number of
    /// the rows left out, with the missing values of each column (`rows_omitted`). A result
    /// of every row shares the columns.
    ///
    /// The refusals: a name that no column has or that `columns` repeats; and the memory.
    ///
    /// ```
    /// use std::sync::Arc;
    /// use rtemis_r8::metadata::TableMetadata;
    /// use rtemis_r8::problem::R8Syntax;
    /// use rtemis_r8::table::owned::{OwnedColumn, Settings, Table};
    ///
    /// let names = Arc::new(["age"].into_iter().collect());
    /// let age = OwnedColumn::Integer(vec![41, i32::MIN].into());
    /// let x = Table::new(2, names, vec![age], Arc::new(TableMetadata::empty(1)))?;
    /// let (made, notes) = x.omit_missing(None, &Settings::default())?;
    /// assert_eq!(made.rows(), 1);
    /// assert_eq!(
    ///     notes.diagnostics(&R8Syntax)[0].headline,
    ///     "`omit_missing()` left out 1 of 2 rows: `age` is missing in it."
    /// );
    /// # Ok::<(), rtemis_r8::Error>(())
    /// ```
    pub fn omit_missing(
        &self,
        columns: Option<&[&str]>,
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        let function = ExtractCall::OmitMissing.function();
        self.done(function, self.rows_without_gaps(columns, settings))
    }

    /// `(table, columns) -> (table, notes)`: the table, whose columns `columns`, or every one
    /// for `None`, have a value in every row, with the types that [`Table::omit_missing()`]
    /// gives them. The result shares the columns.
    ///
    /// The refusals: a missing value, with the number of them in each column and the first
    /// row of one (`cells_missing`); a name that no column has or that `columns` repeats; and
    /// the memory.
    pub fn require_nonmissing(
        &self,
        columns: Option<&[&str]>,
        _settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.done(REQUIRE, self.without_gaps(columns))
    }

    /// The result of [`Table::omit_missing()`].
    fn rows_without_gaps(
        &self,
        columns: Option<&[&str]>,
        settings: &Settings,
    ) -> Result<(Table, Notes), TableError> {
        let at = self.taken_at(columns)?;
        let gaps = self.gaps(&at)?;
        let kept = gaps.kept()?;
        let rows = kept.as_deref().map_or(Rows::Every, Rows::Once);
        let (made, notes) = self.rows_of(rows, ExtractCall::OmitMissing, settings)?;
        let notes = Notes {
            rows_omitted: gaps.rows_omitted(|i| self.names().get(i).to_string()),
            ..notes
        };
        Ok((made.never_missing(&at), notes))
    }

    /// The result of [`Table::require_nonmissing()`].
    fn without_gaps(&self, columns: Option<&[&str]>) -> Result<(Table, Notes), TableError> {
        let at = self.taken_at(columns)?;
        let gaps = self.gaps(&at)?;
        match gaps.refusal(|i| self.names().get(i).to_string()) {
            Some(why) => Err(TableError::Worded(Worded::refusal(why))),
            None => Ok((self.clone().never_missing(&at), Notes::default())),
        }
    }

    /// The positions of the columns that a call takes: those named, or every one.
    fn taken_at(&self, columns: Option<&[&str]>) -> Result<Vec<usize>, TableError> {
        match columns {
            Some(columns) => columns_at(self.names(), columns, "columns"),
            None => Ok((0..self.columns().len()).collect()),
        }
    }

    /// The missing values of the columns at `at`.
    fn gaps(&self, at: &[usize]) -> Result<Gaps, TableError> {
        let mut gaps = Gaps::new(self.rows())?;
        for &i in at {
            gaps.add(i, |mark| self.columns()[i].each_missing(mark));
        }
        Ok(gaps)
    }

    /// The table, whose columns at `at` hold no missing value, with the types that state it.
    fn never_missing(self, at: &[usize]) -> Table {
        let declared = &self.def().columns;
        let index = NameIndex::new(declared.len());
        let is_declared = |i: usize| {
            let name = self.names().get(i);
            find_at(&index, i, name, |j| declared[j].name.as_str()).is_some()
        };
        let kind = |i: usize| Some(self.columns()[i].kind());
        match never_missing(self.metadata(), at, is_declared, kind) {
            Some(metadata) => self.with_metadata(metadata),
            None => self,
        }
    }
}

impl OwnedColumn {
    /// Calls `mark` with the row of each missing cell, from 0, in order.
    fn each_missing(&self, mark: &mut dyn FnMut(usize)) {
        /// The rows of `cells` for which `is` holds. Most columns have no missing cell, which
        /// one count over vectors of cells finds.
        fn each<T: Copy>(cells: &[T], is: impl Fn(T) -> bool, mark: &mut dyn FnMut(usize)) {
            if count_where(cells, &is) == 0 {
                return;
            }
            for (row, &x) in cells.iter().enumerate() {
                if is(x) {
                    mark(row);
                }
            }
        }
        let code = |x: i32| x == NA_INTEGER;
        let long = |x: i64| x == i64::MIN;
        match self {
            OwnedColumn::Logical(x) => each(x.cells(), code, mark),
            OwnedColumn::Integer(x) | OwnedColumn::Date(x) => each(x, code, mark),
            OwnedColumn::Factor(x) => each(x.codes(), code, mark),
            OwnedColumn::Double(x) => each(x, is_na_real, mark),
            OwnedColumn::DateTime(x) => each(x.cells(), long, mark),
            OwnedColumn::CivilDatetime(x) => each(x, long, mark),
            OwnedColumn::Character(x) => {
                if x.count_missing() > 0 {
                    (0..x.len()).filter(|&i| x.get(i).is_none()).for_each(mark);
                }
            }
        }
    }
}

#[cfg(test)]
mod tests;
