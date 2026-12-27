//! The rows of a file that the condition of a read keeps.

use std::ops::Range;

use rtemis_r8::rules::{self, CellBounds, RowsNote};

use super::*;
use crate::kept::RowsKept;
use crate::memory::MemoryRefused;
use crate::message::{RowsOfFile, rows_read};
use crate::text_column_name;

/// What the condition of a read left out.
#[derive(Debug, Clone)]
pub(super) struct Filtered {
    /// The rows of the file.
    pub(super) of_file: u64,
    /// The rows of the row groups that the statistics exclude.
    skipped: u64,
    /// The missing values of the condition, over the rows whose cells were read.
    pub(super) rows_missing: Option<RowsNote>,
}

impl Filtered {
    /// Adds the messages of a read of the file `label` that kept `kept` rows to `notes`: the
    /// rows whose condition is missing, and, where a row was left out, what was not read.
    pub(super) fn add_to(self, notes: &mut Notes, label: &str, kept: u64, is_described: bool) {
        let skipped = self.skipped;
        notes.rows_missing = (self.rows_missing).map(|note| note.of_read(FUNCTION, skipped));
        if kept == self.of_file {
            return;
        }
        let rows = RowsOfFile {
            kept,
            skipped,
            of_file: self.of_file,
            is_described,
        };
        let said = rows_read(label, rows);
        notes.worded.push(Worded::new(move |_| said.clone()));
    }
}

/// Why a file gives no columns.
pub(super) enum NotRead {
    /// The read of its cells.
    Cells(ReadError),
    /// The memory that the read needs, refused before its first cell.
    Memory(Box<MemoryRefused>),
}

/// The cells of a file, by the columns of a header.
pub(super) trait FileCells {
    /// The rows of the file, or a bound of them where it does not state them.
    fn rows_bound(&self) -> u64;

    /// The rows of the row groups, in order; none where the file states none.
    fn groups(&self) -> Vec<Range<u64>>;

    /// Whether a read of some rows of the column `column` reads every cell of it.
    fn reads_every_cell(&self, column: usize, spec: &ColumnSpec, options: &ReadOptions) -> bool;

    /// The bounds of the cells of the column `column` in the row group `group`.
    fn bounds(&self, group: usize, column: usize, spec: &ColumnSpec) -> CellBounds;

    /// The columns at `columns`, each read as its spec states, of the rows `kept`, or of
    /// every one.
    fn read(
        &self,
        columns: &[usize],
        specs: &[ColumnSpec],
        options: &ReadOptions,
        memory: &mut ReadMemory,
        kept: Option<&RowsKept>,
    ) -> Result<ColumnsRead, NotRead>;
}

/// The text of a CSV or TSV file, with the bytes that the call holds of it.
pub(super) struct Text<'t, 'a> {
    pub(super) csv: &'t Csv<'a>,
    pub(super) held: u64,
}

impl FileCells for Text<'_, '_> {
    fn rows_bound(&self) -> u64 {
        self.csv.rows_bound()
    }

    fn groups(&self) -> Vec<Range<u64>> {
        Vec::new()
    }

    fn reads_every_cell(&self, _: usize, _: &ColumnSpec, _: &ReadOptions) -> bool {
        true
    }

    fn bounds(&self, _: usize, _: usize, _: &ColumnSpec) -> CellBounds {
        CellBounds::default()
    }

    fn read(
        &self,
        columns: &[usize],
        specs: &[ColumnSpec],
        options: &ReadOptions,
        memory: &mut ReadMemory,
        kept: Option<&RowsKept>,
    ) -> Result<ColumnsRead, NotRead> {
        let csv = self.csv.with_header(self.csv.columns().only(columns));
        let (rows, count) = (csv.rows_bound(), specs.len() as u64);
        memory
            .admit(&csv.need(specs, self.held), rows, count)
            .map_err(NotRead::Memory)?;
        csv.read_rows(specs, options, kept).map_err(NotRead::Cells)
    }
}

#[cfg(feature = "parquet")]
impl FileCells for Parquet {
    fn rows_bound(&self) -> u64 {
        self.rows()
    }

    fn groups(&self) -> Vec<Range<u64>> {
        Parquet::groups(self)
    }

    fn reads_every_cell(&self, column: usize, spec: &ColumnSpec, options: &ReadOptions) -> bool {
        Parquet::reads_every_cell(self, column, spec, options)
    }

    fn bounds(&self, group: usize, column: usize, spec: &ColumnSpec) -> CellBounds {
        Parquet::bounds(self, group, column, spec)
    }

    fn read(
        &self,
        columns: &[usize],
        specs: &[ColumnSpec],
        options: &ReadOptions,
        memory: &mut ReadMemory,
        kept: Option<&RowsKept>,
    ) -> Result<ColumnsRead, NotRead> {
        self.only(columns)
            .read_rows_within(specs, options, memory, kept)
            .map_err(NotRead::Cells)
    }
}

/// A read of the columns of a file under the options of its call.
struct Reads<'c, 'a, F> {
    call: &'c Call<'a>,
    file: &'c F,
    header: &'c Header,
    specs: &'c [ColumnSpec],
    options: &'c ReadOptions,
    by: Option<&'c By>,
}

impl<F: FileCells> Reads<'_, '_, F> {
    /// The columns at `columns` of the rows `kept`, or of every one.
    fn read(
        &self,
        columns: &[usize],
        memory: &mut ReadMemory,
        kept: Option<&RowsKept>,
    ) -> Result<ColumnsRead, Error> {
        let specs = self.specs_of(columns);
        let read = self.file.read(columns, &specs, self.options, memory, kept);
        read.map_err(|e| {
            let e = match e {
                NotRead::Cells(e) => e,
                NotRead::Memory(refused) => return Worded::refusal(*refused).error(FUNCTION),
            };
            let (header, rows) = (self.header.only(columns), self.file.rows_bound());
            let refused = self.call.failed(&header, specs, e, memory, rows, self.by);
            refused.error(FUNCTION)
        })
    }

    fn specs_of(&self, columns: &[usize]) -> Vec<ColumnSpec> {
        columns.iter().map(|&k| self.specs[k].clone()).collect()
    }

    /// The table of the columns at `columns`, with the cells `read`, over which the
    /// condition is taken.
    fn table(&self, columns: &[usize], read: ColumnsRead) -> Result<Table, Error> {
        let header = self.header.only(columns);
        let cells = self
            .call
            .whole(header, self.specs_of(columns), read, None)
            .map_err(|w| w.error(FUNCTION))?;
        Ok(self.call.raven(cells, None)?.0)
    }

    /// The columns that the condition `rule` reads, by their places: one of the original
    /// texts of a column (`keep_text_in`) is read with it, and a condition that reads none
    /// takes the first. The refusal is that of a name that the file lacks, as
    /// [`Table::filter()`] words it over the columns of the file.
    fn columns_of(&self, rule: &Logic, settings: &Settings) -> Result<Vec<usize>, Error> {
        let names = self.header.names();
        let mut columns = Vec::new();
        let mut is_known = true;
        for name in rules::reads(rule) {
            let of = |(k, n): (usize, &String)| {
                *n == name || (self.specs[k].keep_text && text_column_name(n) == name)
            };
            match names.iter().enumerate().position(of) {
                Some(k) if !columns.contains(&k) => columns.push(k),
                Some(_) => {}
                None => is_known = false,
            }
        }
        if !is_known {
            let of_file: ColumnNames = self.header.of_file().iter().map(|n| &**n).collect();
            let count = of_file.iter().len();
            let columns = vec![OwnedColumn::Integer(Vec::new().into()); count];
            let metadata = Arc::new(TableMetadata::empty(count));
            Table::new(0, Arc::new(of_file), columns, metadata)?.rows_where(rule, settings)?;
        }
        if columns.is_empty() && !names.is_empty() {
            columns.push(0);
        }
        Ok(columns)
    }

    /// The row groups in which `rule`, which reads `columns`, can keep a row, by the
    /// statistics of the file; `None` where each one has to be read: the file states none,
    /// the type of a column follows from its cells, or the rule reads every row.
    fn groups_of(
        &self,
        rule: &Logic,
        columns: &[usize],
        memory: &mut ReadMemory,
    ) -> Result<Option<RowsKept>, Error> {
        let groups = self.file.groups();
        let reads_every =
            |&k: &usize| (self.file).reads_every_cell(k, &self.specs[k], self.options);
        if groups.is_empty() || columns.iter().any(reads_every) {
            return Ok(None);
        }
        let mut kept = RowsKept::none(self.file.rows_bound());
        // The columns without a row, with the types that the condition is taken over.
        let empty = self.table(columns, self.read(columns, memory, Some(&kept))?)?;
        let bounds = |group: usize, name: &str| {
            let of = |k: &&usize| self.header.names()[**k] == name;
            let column = columns.iter().find(of);
            column.map_or_else(CellBounds::default, |&k| {
                self.file.bounds(group, k, &self.specs[k])
            })
        };
        let Some(can_hold) = empty.blocks_where(rule, groups.len(), bounds)? else {
            return Ok(None);
        };
        if can_hold.iter().all(|can| *can) {
            return Ok(None);
        }
        let read = groups.into_iter().zip(can_hold).filter(|(_, can)| *can);
        read.for_each(|(rows, _)| kept.keep_range(rows));
        Ok(Some(kept))
    }
}

impl Call<'_> {
    /// The cells of the columns `header` of `file` that the options name, read by the
    /// descriptor `by`, in the rows that the condition of the options keeps.
    ///
    /// The columns that the condition reads come first, in the row groups that the
    /// statistics leave, and are freed once they give the rows; then the columns of the
    /// result are read in those rows.
    pub(super) fn read(
        &self,
        file: &impl FileCells,
        header: &Header,
        by: Option<By>,
        options: &ReadOptions,
        (memory, settings): (&mut ReadMemory, &Settings),
    ) -> Result<Cells, Error> {
        let of = |w: Worded| w.error(FUNCTION);
        let specs = self.specs(header, by.as_ref()).map_err(of)?;
        let reads = Reads {
            call: self,
            file,
            header,
            specs: &specs,
            options,
            by: by.as_ref(),
        };
        let every: Vec<usize> = (0..specs.len()).collect();
        let Some(rule) = &self.options.filter else {
            let read = reads.read(&every, memory, None)?;
            return self.whole(header.clone(), specs, read, by).map_err(of);
        };
        let columns = reads.columns_of(rule, settings)?;
        let groups = reads.groups_of(rule, &columns, memory)?;
        let read = reads.read(&columns, memory, groups.as_ref())?;
        let table = reads.table(&columns, read)?;
        let (rows, notes) = table.rows_where(rule, settings)?;
        let of_file = match &groups {
            Some(kept) => kept.of_file(),
            None => table.rows() as u64,
        };
        let skipped = of_file - table.rows() as u64;
        drop(table);
        let kept = RowsKept::at(groups.as_ref(), of_file, &rows);
        drop(rows);
        // The columns of the condition alone stand after those that the options name.
        let taken = match &self.options.columns {
            Some(columns) => &every[..columns.len()],
            None => &every[..],
        };
        let read = reads.read(taken, memory, Some(&kept))?;
        let header = match header.is_chosen() {
            true => header.only(taken),
            false => header.clone(),
        };
        let specs = specs[..taken.len()].to_vec();
        let mut cells = self.whole(header, specs, read, by).map_err(of)?;
        cells.filtered = Some(Filtered {
            of_file,
            skipped,
            rows_missing: notes.rows_missing,
        });
        Ok(cells)
    }
}
