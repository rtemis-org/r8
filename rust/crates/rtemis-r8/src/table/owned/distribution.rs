//! The distributions of the columns of a table that the core owns.

use super::extract::columns_at;
use super::{Error, OwnedView, Settings, Table, TableError};
use crate::access::{column_type, is_sensitive};
use crate::memory::try_vec;
use crate::metadata::unit_at;
use crate::name_index::{NameIndex, find_at};
use crate::table::distribution::{ColumnDistribution, Distributions, MOST_LINES};
use crate::table::gather::{CELLS_FOR_THREADS, beside_host};

/// What the marks of the rows `among` take, for the refusal of a call that has no memory.
const MARKS: &str = "the marks of the rows";

impl Table {
    /// `(table, columns, among, settings) -> distributions`: the counts of the
    /// cells of `columns`, or of every column where it is `None`, in bins of numbers and
    /// dates or by level, over every row, and the statistics of numbers. Up to four
    /// columns named print as a chart each, and more, or every column, as a line each. The
    /// columns past the first 128 lines are not counted.
    ///
    /// `among` holds the positions of rows from 0, as [`Table::rows_where()`] gives them. They
    /// are counted a second time, in the bins and by the levels of every row, so that no
    /// choice of rows moves a bar; a position given twice counts once. The print shows the
    /// counts of every row alone.
    ///
    /// Of a sensitive column the result holds the number of missing cells of every row alone,
    /// and states that the one of the rows `among` is withheld. The print shows `<sensitive>`
    /// in place of the other counts. The refusals are those of a name that no column has or
    /// that `columns` repeats, of a position that the table lacks, and of the memory of the
    /// marks of `among`.
    pub fn distributions(
        &self,
        columns: Option<&[&str]>,
        among: Option<&[u32]>,
        settings: &Settings,
    ) -> Result<Distributions, Error> {
        self.counted(columns, among, settings)
            .map_err(|why| why.of_call("R8::distribution", self))
    }

    /// The result of [`Table::distributions()`].
    fn counted(
        &self,
        columns: Option<&[&str]>,
        among: Option<&[u32]>,
        settings: &Settings,
    ) -> Result<Distributions, TableError> {
        let (names, declared) = (self.names(), &self.def().columns);
        let index = NameIndex::new(declared.len());
        let field = |i: usize| {
            let at = find_at(&index, i, names.get(i), |j| declared[j].name.as_str());
            at.map(|j| &declared[j].field)
        };
        let is_sensitive = |i: usize| is_sensitive(field(i), self.metadata(), i);
        let mut at = match columns {
            Some(columns) => columns_at(names, columns, "columns")?,
            None => (0..names.len()).collect(),
        };
        let asked = at.len();
        at.truncate(MOST_LINES);
        self.has_rows(among.unwrap_or_default(), "among")?;
        let marks = match among {
            Some(among) => {
                let mut marks = try_vec(self.rows(), false, MARKS)?;
                among.iter().for_each(|&row| marks[row as usize] = true);
                Some(marks)
            }
            None => None,
        };
        let mut jobs: Vec<(usize, Option<ColumnDistribution>)> =
            at.into_iter().map(|i| (i, None)).collect();
        let table = OwnedView::new(self);
        let count = |i: usize| {
            let (name, cells) = (names.get(i), OwnedView::of_column(&self.columns()[i]));
            let ty = column_type(
                self.metadata(),
                i,
                name,
                field(i).map(|f| &f.ty),
                table,
                cells,
            );
            let ty = ty.expect("a column of a checked table has a type");
            let unit = unit_at(self.def(), &index, self.metadata(), name, i);
            let marks = marks.as_deref();
            ColumnDistribution::of(name, &ty, unit, cells, self.rows(), marks, is_sensitive(i))
        };
        let work = |jobs: &mut [(usize, Option<ColumnDistribution>)]| {
            for (i, made) in jobs {
                *made = Some(count(*i));
            }
        };
        let cells = self.rows().saturating_mul(jobs.len());
        beside_host(
            &mut jobs,
            cells,
            false,
            settings.threads,
            CELLS_FOR_THREADS,
            work,
            None,
            || {},
        );
        let columns_made = jobs
            .into_iter()
            .map(|(_, made)| made.expect("a column counted"));
        Ok(Distributions {
            rows: self.rows() as u64,
            asked,
            is_whole: columns.is_none(),
            columns: columns_made.collect(),
        })
    }
}

#[cfg(test)]
mod tests;
