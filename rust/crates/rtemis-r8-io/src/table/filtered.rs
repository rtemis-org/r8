//! The rows of a file that the condition of a read keeps.

use std::ops::Range;

use rtemis_r8::diagnostic::comparison_nan::ComparisonNan;
use rtemis_r8::rules::{self, CellBounds, RowsNote};

use super::*;
use crate::kept::RowsKept;
use crate::memory::MemoryRefused;
use crate::message::{RowsOfFile, rows_read};
use crate::text_column_name;

/// The rows of a file that a condition keeps, which [`Csv::read_filtered()`] and
/// `Parquet::rows_where()` find, with what a read of them alone does not know.
#[derive(Debug, Clone)]
pub struct KeptRows {
    kept: RowsKept,
    /// The rows of the row groups that the statistics exclude.
    skipped: u64,
    /// The missing values of the condition, over the rows whose cells were read.
    rows_missing: Option<RowsNote>,
    /// Where the condition compares `NaN`, over the same rows.
    comparison_nan: Option<ComparisonNan>,
}

impl KeptRows {
    /// The rows of the file.
    pub fn of_file(&self) -> u64 {
        self.kept.of_file()
    }

    /// Whether the condition keeps every row of the file.
    pub fn is_every(&self) -> bool {
        self.kept.count() == self.of_file()
    }

    /// The place in the file, from 0, of the row `k` of those kept.
    pub fn row(&self, k: u64) -> u64 {
        self.kept.row(k)
    }

    /// The message of the rows read whose condition is missing.
    pub fn rows_missing(&self) -> Option<RowsNote> {
        let note = self.rows_missing.clone();
        note.map(|note| note.of_read(FUNCTION, self.skipped))
    }

    /// The message of a read of the file `label` that left rows out: how many it kept, and
    /// what it did not check. A descriptor states the cells of the file where
    /// `is_described`.
    pub fn rows_read(&self, label: &str, is_described: bool) -> Option<Diagnostic> {
        let rows = RowsOfFile {
            kept: self.kept.count(),
            skipped: self.skipped,
            of_file: self.of_file(),
            is_described,
        };
        (!self.is_every()).then(|| rows_read(label, rows))
    }

    /// Adds the messages of a read of the file `label` to `notes`.
    pub(super) fn add_to(&self, notes: &mut Notes, label: &str, is_described: bool) {
        notes.rows_missing = self.rows_missing();
        notes.comparisons_nan.extend(self.comparison_nan.clone());
        if let Some(said) = self.rows_read(label, is_described) {
            notes.worded.push(Worded::new(move |_| said.clone()));
        }
    }
}

/// Why a condition gives no rows of a file.
#[derive(Debug)]
pub enum NotKept {
    /// The read of the columns at the places `columns` of those that a read takes, which the
    /// condition reads.
    Cells {
        /// The places.
        columns: Vec<usize>,
        /// Why their cells were not read.
        error: ReadError,
    },
    /// The memory that the read needs, refused before its first cell.
    Memory(Box<MemoryRefused>),
    /// The condition, or the table of its columns.
    Refused(Error),
}

impl From<Error> for NotKept {
    fn from(e: Error) -> NotKept {
        NotKept::Refused(e)
    }
}

/// A condition of the rows of a file, as a call of a read gives it.
#[derive(Debug, Clone, Copy)]
pub struct Condition<'a> {
    /// The condition, over any column of the file.
    pub rule: &'a Logic,
    /// The settings of the call.
    pub settings: &'a Settings,
    /// The file, as a message names it.
    pub label: &'a str,
}

impl Csv<'_> {
    /// `(file, specs, taken, options, condition, held, memory) -> (rows, columns)`: the rows
    /// that `condition` keeps, and the cells of the first `taken` columns in them, each
    /// column of the kind that every cell of the file gives it. The columns that a read takes
    /// ([`Csv::choose_for()`]) hold those of the condition, and are read as `specs` states;
    /// `held` is the number of bytes that the call holds of the text. The rows of an error
    /// are those of the file.
    ///
    /// The text is read in one pass, the condition a block of rows at a time. A condition
    /// that reads every row, such as `x > mean(x)`, and one over a column whose type follows
    /// from later cells, are taken over the whole text first, with the same result.
    pub fn read_filtered(
        &self,
        specs: &[ColumnSpec],
        taken: usize,
        options: &ReadOptions,
        condition: Condition<'_>,
        held: u64,
        memory: &mut ReadMemory,
    ) -> Result<(KeptRows, Result<ColumnsRead, NotRead>), NotKept> {
        let reads = Reads {
            file: &Text { csv: self, held },
            header: self.columns(),
            specs,
            options,
            label: condition.label,
        };
        reads.read_filtered(taken, condition, memory)
    }
}

#[cfg(feature = "parquet")]
impl Parquet {
    /// `(file, specs, options, condition, memory) -> rows`: the rows that `condition` keeps,
    /// of which [`Parquet::read_kept_within()`] reads the cells. The columns that a read
    /// takes hold those of the condition, and are read as `specs` states. A row group whose
    /// statistics exclude the condition is not read.
    pub fn rows_where(
        &self,
        specs: &[ColumnSpec],
        options: &ReadOptions,
        condition: Condition<'_>,
        memory: &mut ReadMemory,
    ) -> Result<KeptRows, NotKept> {
        let reads = Reads {
            file: self,
            header: self.columns(),
            specs,
            options,
            label: condition.label,
        };
        reads.rows_of(condition, memory)
    }

    /// [`Parquet::read_within()`] of the rows `kept` alone, each column of the kind that
    /// every cell of the file gives it.
    pub fn read_kept_within(
        &self,
        specs: &[ColumnSpec],
        options: &ReadOptions,
        memory: &mut ReadMemory,
        kept: &KeptRows,
    ) -> Result<ColumnsRead, ReadError> {
        self.read_rows_within(specs, options, memory, Some(&kept.kept))
    }
}

/// Why a file gives no columns.
#[derive(Debug)]
pub enum NotRead {
    /// The read of its cells.
    Cells(ReadError),
    /// The memory that the read needs, refused before its first cell.
    Memory(Box<MemoryRefused>),
}

impl NotRead {
    /// Why the columns at `columns` were not read.
    fn of_columns(self, columns: &[usize]) -> NotKept {
        match self {
            NotRead::Cells(error) => NotKept::Cells {
                columns: columns.to_vec(),
                error,
            },
            NotRead::Memory(refused) => NotKept::Memory(refused),
        }
    }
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

    /// The rows in which a condition over the columns at `of_condition` holds, and the first
    /// `taken` columns in them, where one pass over the file gives both; `holds` gives the
    /// rows of a block of the condition's columns. `None` where the rows are found first.
    fn read_at_once(
        &self,
        _specs: &[ColumnSpec],
        _taken: usize,
        _options: &ReadOptions,
        _memory: &mut ReadMemory,
        _of_condition: &[usize],
        _holds: impl FnMut(ColumnsRead) -> Option<Vec<u32>>,
    ) -> Option<(RowsKept, Result<ColumnsRead, ReadError>)> {
        None
    }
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
        let csv = self.csv.only(columns);
        csv.admit(specs, self.held, memory)
            .map_err(NotRead::Memory)?;
        csv.read_rows(specs, options, kept).map_err(NotRead::Cells)
    }

    fn read_at_once(
        &self,
        specs: &[ColumnSpec],
        taken: usize,
        options: &ReadOptions,
        memory: &mut ReadMemory,
        of_condition: &[usize],
        holds: impl FnMut(ColumnsRead) -> Option<Vec<u32>>,
    ) -> Option<(RowsKept, Result<ColumnsRead, ReadError>)> {
        let need = self.csv.need(&specs[..taken], self.held);
        // The read of the columns of the condition alone states a refusal.
        memory
            .admit(&need, self.csv.rows_bound(), taken as u64)
            .ok()?;
        let read = self
            .csv
            .read_where(specs, taken, options, of_condition, holds);
        read.map(|(kept, read)| (kept, read.whole()))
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

/// A read of the columns of a file, each as its spec states.
struct Reads<'c, F> {
    file: &'c F,
    header: &'c Header,
    specs: &'c [ColumnSpec],
    options: &'c ReadOptions,
    label: &'c str,
}

impl<F: FileCells> Reads<'_, F> {
    /// The rows that `condition` keeps.
    ///
    /// The columns that the condition reads are read in the row groups that the statistics
    /// leave, and are freed once they give the rows.
    fn rows_of(
        &self,
        condition: Condition<'_>,
        memory: &mut ReadMemory,
    ) -> Result<KeptRows, NotKept> {
        let Condition { rule, settings, .. } = condition;
        let columns = self.columns_of(rule, settings)?;
        let groups = self.groups_of(rule, &columns, settings, memory)?;
        let table = self.table(&columns, self.read(&columns, memory, groups.as_ref())?)?;
        let at = |k| groups.as_ref().map_or(k, |read| read.row(k));
        let (rows, notes) = table
            .rows_where(rule, settings)
            .map_err(|e| e.map_rows(at))?;
        let of_file = groups
            .as_ref()
            .map_or(table.rows() as u64, RowsKept::of_file);
        Ok(KeptRows {
            kept: RowsKept::at(groups.as_ref(), of_file, &rows),
            skipped: of_file - table.rows() as u64,
            rows_missing: notes.rows_missing,
            comparison_nan: (notes.comparisons_nan.into_iter().next()).map(|n| n.map_rows(at)),
        })
    }

    /// The rows that `condition` keeps, and the first `taken` columns in them: in one pass
    /// where the file and the condition allow it ([`FileCells::read_at_once()`]), and
    /// otherwise the rows first.
    fn read_filtered(
        &self,
        taken: usize,
        condition: Condition<'_>,
        memory: &mut ReadMemory,
    ) -> Result<(KeptRows, Result<ColumnsRead, NotRead>), NotKept> {
        let columns = self.columns_of(condition.rule, condition.settings)?;
        if let Some((rows, read)) = self.read_at_once(&columns, taken, condition, memory) {
            return Ok((rows, read.map_err(NotRead::Cells)));
        }
        let rows = self.rows_of(condition, memory)?;
        let every: Vec<usize> = (0..taken).collect();
        let (specs, kept) = (&self.specs[..taken], Some(&rows.kept));
        let read = self.file.read(&every, specs, self.options, memory, kept);
        Ok((rows, read))
    }

    /// [`Reads::read_filtered()`] in one pass, of a condition that reads the columns at
    /// `columns`; `None` where the rows are found first, which also states the refusal of the
    /// condition.
    fn read_at_once(
        &self,
        columns: &[usize],
        taken: usize,
        condition: Condition<'_>,
        memory: &mut ReadMemory,
    ) -> Option<(KeptRows, Result<ColumnsRead, ReadError>)> {
        let Condition { rule, settings, .. } = condition;
        let mut rows_missing: Option<RowsNote> = None;
        let mut comparison_nan: Option<ComparisonNan> = None;
        // The kinds of the columns over which the condition is known to read its row alone.
        let mut by_row: Vec<ColumnKind> = Vec::new();
        let mut before = 0;
        let holds = |read: ColumnsRead| {
            let table = self.table(columns, read).ok()?;
            let kinds: Vec<_> = table.columns().iter().map(|c| c.kind()).collect();
            if by_row != kinds {
                let unknown = |_, _: &str| CellBounds::default();
                table.blocks_where(rule, 1, unknown, settings).ok()??;
                by_row = kinds;
            }
            let (rows, notes) = table.rows_where(rule, settings).ok()?;
            let from = before;
            before += table.rows() as u64;
            if let Some(more) = notes.rows_missing {
                rows_missing = Some(match rows_missing.take() {
                    Some(before) => before.joined(more),
                    None => more,
                });
            }
            if let Some(more) = notes.comparisons_nan.into_iter().next() {
                let more = more.map_rows(|k| from + k);
                comparison_nan = Some(match comparison_nan.take() {
                    Some(before) => before.joined(more),
                    None => more,
                });
            }
            Some(rows)
        };
        let read =
            (self.file).read_at_once(self.specs, taken, self.options, memory, columns, holds);
        read.map(|(kept, read)| {
            let rows = KeptRows {
                rows_missing: rows_missing.map(|note| note.over(kept.of_file())),
                comparison_nan: comparison_nan.map(|n| n.over(kept.of_file())),
                kept,
                skipped: 0,
            };
            (rows, read)
        })
    }

    /// The columns at `columns` of the rows `kept`, or of every one.
    fn read(
        &self,
        columns: &[usize],
        memory: &mut ReadMemory,
        kept: Option<&RowsKept>,
    ) -> Result<ColumnsRead, NotKept> {
        let specs = self.specs_of(columns);
        let read = self.file.read(columns, &specs, self.options, memory, kept);
        read.map_err(|e| e.of_columns(columns))
    }

    fn specs_of(&self, columns: &[usize]) -> Vec<ColumnSpec> {
        columns.iter().map(|&k| self.specs[k].clone()).collect()
    }

    /// The table of the columns at `columns`, with the cells `read`, over which the
    /// condition is taken.
    fn table(&self, columns: &[usize], mut read: ColumnsRead) -> Result<Table, Error> {
        let (header, specs) = (self.header.only(columns), self.specs_of(columns));
        whole(self.label, header.names(), &specs, &read).map_err(|w| w.error(FUNCTION))?;
        table_of(header.names(), &specs, &mut read)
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
        settings: &Settings,
        memory: &mut ReadMemory,
    ) -> Result<Option<RowsKept>, NotKept> {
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
        let Some(can_hold) = empty.blocks_where(rule, groups.len(), bounds, settings)? else {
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

impl ReadCall<'_> {
    /// The cells of the columns `header` of `file` that the options name, read by the
    /// descriptor `by`, in the rows that the condition of the options keeps
    /// ([`Reads::read_filtered()`]). Where cells of the condition do not read, the result
    /// holds the columns of the condition alone.
    pub(super) fn read(
        &self,
        file: &impl FileCells,
        header: &Header,
        by: Option<By>,
        options: &ReadOptions,
        (memory, settings): (&mut ReadMemory, &Settings),
    ) -> Result<Cells, Error> {
        let mut specs = self
            .specs(header, by.as_ref())
            .map_err(|w| w.error(self.function))?;
        let of = |w: Worded| w.error(self.function);
        let not_read = |e: NotKept, memory: &ReadMemory| match e {
            NotKept::Cells { columns, error } => {
                let of_columns = columns.iter().map(|&k| specs[k].clone()).collect();
                let (header, rows) = (header.only(&columns), file.rows_bound());
                self.incomplete(header, of_columns, error, memory, rows, by.as_ref())
                    .map_err(of)
            }
            NotKept::Memory(refused) => Err(of(Worded::refusal(*refused))),
            NotKept::Refused(e) => Err(e),
        };
        // The columns of the condition alone stand after those that the options name.
        let taken = self.options.columns.as_ref().map_or(specs.len(), Vec::len);
        let every: Vec<usize> = (0..taken).collect();
        let reads = Reads {
            file,
            header,
            specs: &specs,
            options,
            label: self.label,
        };
        let read = match &self.options.filter {
            None => reads.read(&every, memory, None).map(|read| (None, read)),
            Some(rule) => {
                let label = self.label;
                let condition = Condition {
                    rule,
                    settings,
                    label,
                };
                let filtered = reads.read_filtered(taken, condition, memory);
                filtered.and_then(|(rows, read)| {
                    let read = read.map_err(|e| e.of_columns(&every))?;
                    Ok((Some(rows), read))
                })
            }
        };
        let (filtered, read) = match read {
            Ok(read) => read,
            Err(e) => return not_read(e, memory),
        };
        let header = match header.is_chosen() {
            true => header.only(&every),
            false => header.clone(),
        };
        specs.truncate(taken);
        whole(self.label, header.names(), &specs, &read).map_err(of)?;
        Ok(Cells {
            header,
            specs,
            read,
            described: by,
            filtered,
            form: None,
        })
    }
}
