//! The distributions of the columns of a table that the core owns.

use super::extract::columns_at;
use super::{Error, OwnedView, Settings, Table, TableError};
use crate::access::{column_type, is_sensitive};
use crate::metadata::unit_at;
use crate::name_index::{NameIndex, find_at};
use crate::table::distribution::{ColumnDistribution, Distributions, MOST_CHARTS, MOST_LINES};
use crate::table::gather::{CELLS_FOR_THREADS, beside_host};

impl Table {
    /// `(table, columns, settings) -> distributions`: the counts of the
    /// cells of `columns`, or of every column where it is `None`, in bins of numbers and
    /// dates or by level, over every row. Up to four columns named print as a chart each,
    /// and more, or every column, as a line each. The columns past the first 128 lines
    /// are not counted.
    ///
    /// Of a sensitive column the result holds the number of missing cells alone, and the
    /// print shows `<sensitive>` in place of the other counts. The refusal is that of a name that no column has or
    /// that `columns` repeats.
    pub fn distributions(
        &self,
        columns: Option<&[&str]>,
        settings: &Settings,
    ) -> Result<Distributions, Error> {
        self.counted(columns, settings)
            .map_err(|why| why.of_call("R8::distribution", self))
    }

    /// The result of [`Table::distributions()`].
    fn counted(
        &self,
        columns: Option<&[&str]>,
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
            ColumnDistribution::of(name, &ty, unit, cells, self.rows(), is_sensitive(i))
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
            is_list: columns.is_none() || asked > MOST_CHARTS,
            columns: columns_made.collect(),
        })
    }
}
