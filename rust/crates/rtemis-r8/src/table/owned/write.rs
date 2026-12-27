//! The write of cells into columns of a table of the core.

use super::extract::taken;
use super::results::part_table;
use super::{Error, Notes, OwnedColumn, OwnedView, Settings, Table, TableError};
use crate::access::{column_type, is_sensitive};
use crate::diagnostic::relations::{Operation, OperationRefused};
use crate::metadata::Distinct;
use crate::name_index::NameIndex;
use crate::table::assign::{AssignCall, GivenColumn, WriteRefusal};
use crate::table::part::check_part;
use crate::validate::Options;

impl Table {
    /// `(table, rows, columns) -> (table, notes)`: the table with the cells of the
    /// rows `rows`, positions from 0, of each column of `cells` set to the cells
    /// given for it: one for every row, or one for each row in order, of which the
    /// last holds where a row repeats. The table keeps its type and its metadata,
    /// and shares the columns that the call leaves.
    ///
    /// Each column keeps its type, its levels, and its zone, and cells in another
    /// storage are stored as the column's: integers as doubles, whole doubles as
    /// integers, texts as levels of a factor, and missing logicals as missing cells.
    /// The notes hold the first three. The rows written are checked against the
    /// types and the rules that read the columns, and a `unique` column is checked
    /// whole.
    ///
    /// The call copies each column that it writes, so that its time grows with the
    /// rows of the table whether it writes one cell or many. One call that writes
    /// every row copies each column once; one call of each row copies it each time.
    ///
    /// The refusals: a row that the table lacks; a column that it lacks, and
    /// another number of cells than one or that of `rows`; the problems of the
    /// cells and of the rules, each at its row (`value_problems`); and the memory
    /// of the columns.
    pub fn write_cells(
        &self,
        rows: &[u32],
        cells: &[(&str, &OwnedColumn)],
        _settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.done("R8::write_cells", self.written(rows, cells))
    }

    /// The result of [`Table::write_cells()`].
    fn written(
        &self,
        rows: &[u32],
        cells: &[(&str, &OwnedColumn)],
    ) -> Result<(Table, Notes), TableError> {
        let (x, def) = (self, self.def());
        self.has_rows(rows, "rows")?;
        let given: Vec<GivenColumn<'_>> = (cells.iter())
            .map(|&(name, _)| GivenColumn {
                name,
                ..GivenColumn::default()
            })
            .collect();
        let assigned = self.described(&given, AssignCall::WriteCells { rows })?;
        let other = |c: &&(&str, &OwnedColumn)| c.1.len() != 1 && c.1.len() != rows.len();
        if let Some((name, c)) = cells.iter().find(other) {
            let operation = Operation::CellsOfColumn {
                cells: c.len() as u64,
                rows: rows.len() as u64,
            };
            return Err(TableError::Write(Box::new(WriteRefusal::Operation(
                OperationRefused {
                    operation,
                    what: None,
                    name: Some(name.to_string()),
                },
            ))));
        }
        let mut columns = x.columns().to_vec();
        let mut notes = Notes::default();
        let declared = NameIndex::new(def.columns.len());
        for &(name, new) in cells {
            let i = x.names().find(name).first().expect("a column of the table");
            let own = declared.find(name, |j| def.columns[j].name.as_str());
            let own = own.first().map(|j| &def.columns[j]);
            let view = OwnedView::of_column(&columns[i]);
            let ty = column_type(x.metadata(), i, name, own.map(|c| &c.ty), view, view)
                .expect("a type of each column of a table");
            let sensitive = is_sensitive(own.map(|c| &c.field), x.metadata(), i);
            let (column, changes) = columns[i].with_cells(rows, new, name, &ty, sensitive)?;
            columns[i] = column;
            notes.changes.extend(changes);
        }
        let part = &assigned.part;
        let mut read = part_table(part, x.rows(), |j| {
            let i = part.columns[j];
            (x.names().get(i), &columns[i], x.metadata().stored_type(i))
        });
        if let Some(rows) = &part.rows {
            let cells = taken(read.columns().iter(), rows, 1)?;
            read = read.with_rows(rows.len(), cells, Distinct::RowsOnce);
        }
        check_part(
            OwnedView::new(&read),
            part,
            def.open,
            self.table_type(),
            Options::default(),
        )
        .map_err(TableError::Invalid)?;
        Ok((self.with_rows(x.rows(), columns, Distinct::Checked), notes))
    }
}

#[cfg(test)]
mod tests;
