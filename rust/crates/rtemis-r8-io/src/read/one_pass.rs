//! A read of the rows of a delimited text that a condition keeps, in one pass.
//!
//! The text is split once, a block of rows at a time. The columns of the condition are read
//! in every row of the block, the condition is taken over them, and the cells of the result
//! are stored in the rows that it keeps. In a row left out, a column whose type is settled
//! skips its cell, and one whose type is inferred reads the form of its cell and stores none.
//! The result is that of the condition over the whole text and a read of its rows
//! ([`Csv::read_rows()`]), which reads a text that this pass gives up.

use std::ops::Range;

use rtemis_r8::memory::{Budget, MemoryLimit};

use super::*;
use crate::Header;
use crate::csv::Rows;

/// The cells of a block, about as many as a cache holds, and its rows at most, a few in the
/// tests of the crate, whose texts then have several blocks.
const BLOCK_CELLS: usize = 1 << 16;
const BLOCK_ROWS: usize = if cfg!(test) { 3 } else { 4096 };

/// The rows of a block that the columns of the result take one after the other, whose text
/// the first cache of a processor holds.
const RUN_ROWS: usize = if cfg!(test) { 2 } else { 128 };

/// The cells of some rows of a text, row by row.
struct Block<'a> {
    cells: Vec<Cell<'a>>,
    /// The cells of a row.
    width: usize,
    /// The rows.
    rows: usize,
}

impl<'a> Block<'a> {
    /// The next rows of `rows`, none at its end; `None` where a line does not split into the
    /// cells of a row.
    fn next(rows: &mut Rows<'a>, mut cells: Vec<Cell<'a>>, width: usize) -> Option<Block<'a>> {
        let most = (BLOCK_CELLS / width).clamp(1, BLOCK_ROWS);
        cells.clear();
        let mut count = 0;
        while count < most && rows.append(&mut cells).ok()? {
            progress::tick();
            match cells.len() - count * width {
                n if n == width => count += 1,
                // A line without a character is no row.
                1 if cells.last().is_some_and(Cell::is_empty) => cells.truncate(count * width),
                _ => return None,
            }
        }
        Some(Block {
            cells,
            width,
            rows: count,
        })
    }

    /// The cell of the row `row` in the column at `place` of the text.
    fn cell(&self, row: usize, place: usize) -> &Cell<'a> {
        &self.cells[row * self.width + place]
    }
}

/// Whether the kind, the levels, or the counts of a column depend on cells that the read
/// leaves out, so that it stores every cell: an open factor, an inferred column that may
/// read as categorical, and one of `"smart"` that counts the texts of `recode`.
fn depends_on_every_cell(spec: &ColumnSpec, is_decided: bool, options: &ReadOptions) -> bool {
    let may_be_categorical = options.categoricals != Categoricals::default();
    matches!(spec.kind, Kind::FactorOpen { .. })
        || (may_be_categorical && (is_decided || spec.kind == Kind::Infer))
        || (is_decided && !spec.recode.is_empty())
}

impl Reading<'_> {
    /// Whether no further cell changes the kind of the column.
    fn is_settled(&self) -> bool {
        let is_text = matches!(self.cells, ColumnBuilder::Character(_));
        !self.smart && (self.spec.kind != Kind::Infer || is_text)
    }

    /// Reads the form of a cell of a row left out, and stores none.
    fn left_out_cell(&mut self, cell: &Cell<'_>, row: u64) {
        let t = cell.text();
        let is_plain = !self.smart
            && self.spec.recode.is_empty()
            && t.len() > self.longest_missing
            && matches!(self.cells, ColumnBuilder::Double(_));
        if is_plain && text::is_double(text::trim(&t), false) {
            self.seen = true;
            return;
        }
        self.leaves_out = true;
        let stored = self.cells.len();
        self.read_text(&t, cell.quoted, row, 0);
        if self.cells.len() > stored {
            self.cells.drop_last();
        }
        self.leaves_out = false;
    }

    /// Adds the cells of the rows `rows` of `block`, whose first row is `first`, in the
    /// column at `place`: those of the rows `kept` of them, or of every one where the column
    /// depends on each.
    fn add(
        &mut self,
        (block, place): (&Block<'_>, usize),
        rows: Range<usize>,
        first: u64,
        kept: &[u32],
        limit: usize,
    ) {
        if !self.active {
            return;
        }
        if !self.takes_every && self.is_settled() {
            for &r in kept {
                self.cell(block.cell(r as usize, place), first + u64::from(r), limit);
            }
            return;
        }
        let mut kept = kept.iter().peekable();
        for r in rows {
            let (cell, row) = (block.cell(r, place), first + r as u64);
            let is_kept = kept.next_if(|k| **k as usize == r).is_some();
            if self.takes_every {
                self.leaves_out = !is_kept;
                self.cell(cell, row, limit);
            } else if is_kept {
                self.cell(cell, row, limit);
            } else if !self.is_settled() {
                self.left_out_cell(cell, row);
            }
            if !self.active {
                break;
            }
        }
        self.leaves_out = false;
    }
}

/// The columns that a condition reads, a block at a time.
struct OfCondition<'s> {
    /// The columns, by their places in the text.
    columns: Vec<(usize, Reading<'s>)>,
    /// The kind of each in the block before, and whether it read a text without an offset,
    /// which its zone follows.
    kinds: Vec<(ColumnKind, bool)>,
}

impl OfCondition<'_> {
    /// The cells of `block`; `None` where a cell does not read, or where a column has another
    /// kind than in the block before, so that the condition over the rows read may differ. A
    /// column of integers that becomes one of doubles goes on, since each number stays the
    /// same.
    fn cells(&mut self, block: &Block<'_>, first: u64) -> Option<ColumnsRead> {
        for (place, c) in &mut self.columns {
            for r in 0..block.rows {
                c.cell(block.cell(r, *place), first + r as u64, 0);
                if !c.active {
                    return None;
                }
            }
            if !c.unread.is_empty() {
                return None;
            }
        }
        let mut out = ColumnsRead {
            rows: block.rows as u64,
            ..ColumnsRead::default()
        };
        for (_, c) in &mut self.columns {
            let zone = c.stated_zone();
            let none = ColumnBuilder::Logical(Vec::new());
            let cells = finished(std::mem::replace(&mut c.cells, none), zone).ok()?;
            c.cells = ColumnBuilder::with_rows(&Kind::of_column(&cells), block.rows).ok()?;
            out.columns.push(cells);
        }
        let kinds = self.columns.iter().zip(&out.columns);
        let kinds: Vec<_> = kinds.map(|((_, c), x)| (x.kind(), c.clocked)).collect();
        let goes_on = |(before, now): (&(ColumnKind, bool), &(ColumnKind, bool))| {
            before == now || (before.0, now.0) == (ColumnKind::Integer, ColumnKind::Double)
        };
        let is_same = self.kinds.iter().zip(&kinds).all(goes_on);
        self.kinds = kinds;
        is_same.then_some(out)
    }

    /// Ends the columns; `None` where one needs another read for its kind.
    fn end(self) -> Option<()> {
        let mut columns: Vec<_> = self.columns.into_iter().map(|(_, c)| c).collect();
        mark_again(&mut columns);
        columns.iter().all(|c| !c.again).then_some(())
    }
}

/// The state of the pass. [`OnePass::add()`] takes the rows of a text, or of the next part of
/// one that ends at the end of a line, and holds nothing of it after the call.
struct OnePass<'s, F> {
    header: &'s Header,
    /// The columns of the result, the first ones of `header`.
    columns: Vec<Reading<'s>>,
    of_condition: OfCondition<'s>,
    /// `cells -> rows`: the rows of a block in which the condition holds; `None` where the
    /// condition does not apply to a block alone.
    holds: F,
    kept: RowsKept,
    /// The rows read.
    rows: u64,
    limit: usize,
}

impl<F: FnMut(ColumnsRead) -> Option<Vec<u32>>> OnePass<'_, F> {
    /// Reads `rows`; `None` where the pass gives the text up.
    fn add(&mut self, mut rows: Rows<'_>) -> Option<()> {
        let mut cells = Vec::new();
        loop {
            let block = Block::next(&mut rows, cells, self.header.of_file().len())?;
            if block.rows == 0 {
                return Some(());
            }
            let kept = (self.holds)(self.of_condition.cells(&block, self.rows)?)?;
            for &r in &kept {
                self.kept.keep(self.rows + u64::from(r));
            }
            let mut kept = &kept[..];
            for start in (0..block.rows).step_by(RUN_ROWS) {
                let run = start..block.rows.min(start + RUN_ROWS);
                let of_run = kept.partition_point(|&r| (r as usize) < run.end);
                let (now, later) = kept.split_at(of_run);
                for (k, c) in self.columns.iter_mut().enumerate() {
                    let cells = (&block, self.header.place(k));
                    c.add(cells, run.clone(), self.rows, now, self.limit);
                }
                kept = later;
            }
            self.rows += block.rows as u64;
            cells = block.cells;
        }
    }
}

impl Csv<'_> {
    /// `(text, specs, taken, options, of_condition, holds) -> (rows, columns)`: the rows that
    /// a condition keeps, and the first `taken` columns in them, as [`Csv::read_rows()`]
    /// reads them. `of_condition` holds the places of the columns that the condition reads,
    /// and `holds` gives the rows of a block of their cells, from 0, in which it is true.
    ///
    /// `None` where the condition has to be taken over the whole text first: `holds` gives
    /// none, a line or a cell of the condition does not read, the text has no row, a column of
    /// the condition has its type from cells of later rows, or memory is refused.
    pub(crate) fn read_where(
        &self,
        specs: &[ColumnSpec],
        taken: usize,
        options: &ReadOptions,
        of_condition: &[usize],
        holds: impl FnMut(ColumnsRead) -> Option<Vec<u32>>,
    ) -> Option<(RowsKept, ColumnsRead)> {
        if first_refusal(specs).is_some() {
            return None;
        }
        let (decisions, places) = self.decisions(specs, options);
        let samples = specs[..taken].iter().any(|s| s.kind == Kind::Smart);
        let specs = decided_specs(specs, &decisions);
        let depends = |k: usize| depends_on_every_cell(&specs[k], decisions[k].is_some(), options);
        if decision_refusal(&specs, &decisions, |_| false).is_some()
            || (of_condition.iter()).any(|&k| depends(k) || specs[k].keep_text)
        {
            return None;
        }
        let bound = self.rows_bound();
        let column = |k: usize, rows| {
            let mut c = Reading::decided(&specs[k], &decisions[k], options, rows).ok()?;
            c.takes_every = depends(k);
            Some(c)
        };
        let rows = usize::try_from(bound).unwrap_or(usize::MAX);
        let of_condition: Option<_> = (of_condition.iter())
            .map(|&k| Some((self.columns().place(k), column(k, rows.min(BLOCK_ROWS))?)))
            .collect();
        let mut pass = OnePass {
            header: self.columns(),
            columns: (0..taken).map(|k| column(k, rows)).collect::<Option<_>>()?,
            of_condition: OfCondition {
                columns: of_condition?,
                kinds: Vec::new(),
            },
            holds,
            kept: RowsKept::none(bound),
            rows: 0,
            limit: options.limit,
        };
        pass.add(self.rows())?;
        pass.of_condition.end()?;
        if pass.rows == 0 {
            return None;
        }
        let (kept, mut columns) = (pass.kept.of_rows(pass.rows), pass.columns);
        any_failed(&mut columns).ok()?;
        mark_again(&mut columns);
        // A column read again is text, and takes the rows kept alone where none of them
        // depends on every cell.
        let every = columns.iter().any(|c| c.again && c.takes_every);
        for c in &mut columns {
            c.of_rows = (c.takes_every || (c.again && every)).then_some(&kept);
        }
        self.read_again(&mut columns, options.limit, (!every).then_some(&kept))
            .ok()?;
        let mut out = ColumnsRead {
            rows: kept.count(),
            places: places.filter(|_| samples),
            ..ColumnsRead::default()
        };
        finish(columns, options, &mut out).ok()?;
        // The columns are reserved for the bound of the rows, and keep the memory of theirs.
        if kept.count() < bound - bound / 8 {
            let budget = Budget::new("", MemoryLimit::Unlimited);
            for x in &mut out.columns {
                *x = x.to_compact(&budget).ok()?;
            }
        }
        Some((kept, out))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The rows of a column `id` that a mask keeps, as a condition over it gives them.
    fn of_mask(read: &ColumnsRead, mask: u32) -> Vec<u32> {
        let OwnedColumn::Integer(id) = &read.columns[0] else {
            panic!("a column of integers");
        };
        let ids = id.iter().zip(0..);
        ids.filter(|(v, _)| mask >> **v & 1 == 1)
            .map(|(_, r)| r)
            .collect()
    }

    /// `(cells, spec, options)`: a text of the columns `id`, from 0, `x`, of `cells`, and a
    /// column of texts, read by choices of its rows in one pass and in two; `false`
    /// where `spec` does not apply.
    fn both_ways(cells: &[&str], spec: &ColumnSpec, options: &ReadOptions) -> bool {
        let mut text = String::from("id,x,y\n");
        for (k, cell) in cells.iter().enumerate() {
            text += &format!("{k},{cell},\"t\n{k}\"\n");
        }
        let csv = Csv::new(&text, crate::Options::default()).unwrap();
        let integer = ColumnSpec::new(Kind::Integer).declared(true);
        let specs = [integer, spec.clone(), ColumnSpec::new(Kind::Infer)];
        let step = if cells.len() > 7 { 331 } else { 5 };
        for mask in (0..1u32 << cells.len()).step_by(step) {
            let ids: Vec<u32> = (0..cells.len() as u32).collect();
            let places: Vec<u32> = ids.into_iter().filter(|r| mask >> r & 1 == 1).collect();
            let rows = RowsKept::at(None, cells.len() as u64, &places);
            let holds = |read: ColumnsRead| Some(of_mask(&read, mask));
            let Some((kept, read)) = csv.read_where(&specs, 3, options, &[0], holds) else {
                // An argument that does not apply, which the read of the rows states.
                let refused = csv.read_cells(&specs, options, Some(&rows));
                assert!(
                    matches!(refused, Err(ReadError::Argument(_))),
                    "{refused:?}"
                );
                return false;
            };
            assert!(kept.rows().eq(rows.rows()));
            let two = csv.read_cells(&specs, options, Some(&rows)).unwrap();
            let at = format!("{cells:?}, {spec:?}, rows {mask:b}");
            assert_eq!(format!("{read:?}"), format!("{two:?}"), "{at}");
        }
        true
    }

    /// One pass gives the columns, their kinds, and what the read states of its cells as the
    /// read of the rows of the whole text gives them, whichever rows are kept.
    #[test]
    fn one_pass_reads_as_two() {
        let columns: [&[&str]; 14] = [
            &["1", "2", "3", "4", "5", "6", "7"],
            &["1", "2", "", "2.5", "5", "NaN", "7"],
            &["", "NA", "", "", "a", "b", "NA"],
            &["1", "2", "3", "4", "5", "x", "7"],
            &[
                "1.5",
                "007",
                "3",
                "4.0",
                "1e3",
                "Inf",
                "12345678901234567890",
            ],
            &["\"\"", "", "NA", "\"NA\"", "", "", ""],
            &["", "", "", "", "", "", ""],
            &["TRUE", "false", "", "TRUE", "1", "", "true"],
            &[
                "2024-01-01",
                "",
                "2024-01-02",
                "",
                "2024-01-03T10:00:00Z",
                "",
                "",
            ],
            &[
                "2024-01-01 10:00",
                "",
                "2024-01-02 11:00",
                "",
                "",
                "",
                "2024-01-02 11:00",
            ],
            &["<5", "7", ">9", "", "-1", "low", "8"],
            &["a", "b", "a", "b", "a", "b", "c"],
            &["1", "2", "1", "2", "1", "2", "3"],
            &["9", "low", "9.5", "none", "<3", "2", "low"],
        ];
        let kinds = [
            Kind::Infer,
            Kind::Smart,
            Kind::Integer,
            Kind::Double,
            Kind::Text,
            Kind::DateTime,
            Kind::FactorOpen { ordered: false },
        ];
        let missing = ["", "NA", "9"].map(String::from).to_vec();
        for kind in kinds {
            let is_declared = !matches!(kind, Kind::Infer | Kind::Smart);
            let plain = ColumnSpec::new(kind.clone()).declared(is_declared);
            let plain = plain.missing(missing.clone());
            let limits = Limits::new(Some(0.5), Some(1.0)).unwrap();
            let recode = match kind {
                Kind::Text => Scalar::Text("few".into()),
                Kind::DateTime => Scalar::DateTime(0),
                Kind::Integer => Scalar::Integer(-1),
                _ => Scalar::Double(0.25),
            };
            let full = plain.clone().keep_text(true).limits(limits);
            let full = match kind {
                Kind::Infer | Kind::FactorOpen { .. } => full,
                _ => full.recode(vec![("low".to_string(), recode)]),
            };
            let zone = Zone::from_name("UTC").ok();
            let mut read = 0;
            for cells in columns {
                // The samples of `"smart"` decide the kind of at least 10 cells.
                let cells = match kind {
                    Kind::Smart => [cells, cells].concat(),
                    _ => cells.to_vec(),
                };
                for options in [
                    ReadOptions::default(),
                    ReadOptions::default().zone(zone.clone()).profile(true),
                    ReadOptions::default().categoricals(Categoricals::new(3, 3)),
                    ReadOptions::default().missing_if_quoted(true),
                ] {
                    assert!(both_ways(&cells, &plain, &options), "{kind:?}");
                    read += usize::from(both_ways(&cells, &full, &options));
                }
            }
            assert!(read >= columns.len(), "{kind:?}: {read} read");
        }
    }

    /// The pass gives a text up where the columns of the condition depend on later rows, or
    /// where a line or a cell of them does not read.
    #[test]
    fn a_text_that_needs_the_whole_condition_is_given_up() {
        let read = |text: &str, specs: &[ColumnSpec], options: &ReadOptions| {
            let csv = Csv::new(text, crate::Options::default()).unwrap();
            let every = |read: ColumnsRead| Some((0..read.rows as u32).collect());
            let read = csv.read_where(specs, 1, options, &[0], every);
            read.map(|(kept, _)| kept.count())
        };
        let (infer, options) = ([ColumnSpec::new(Kind::Infer)], ReadOptions::default());
        assert_eq!(read("x\n1\n2\n3\n4\n", &infer, &options), Some(4));
        assert_eq!(read("x\n1\n2\n3.5\n4", &infer, &options), Some(4));
        assert_eq!(read("x\n1\n2\n3\n4.5\n", &infer, &options), Some(4));
        assert_eq!(read("x\n1\n2\n3\n2024-01-01\n", &infer, &options), None);
        assert_eq!(read("x\n\"\"\n\"\"\n\"\"\n4\n", &infer, &options), None);
        assert_eq!(read("x\n1\n2\n3\nb\n", &infer, &options), None);
        assert_eq!(read("x\n", &infer, &options), None);
        assert_eq!(read("x\n1\n\"2\n", &infer, &options), None);
        assert_eq!(read("x\n1\n2,3\n", &infer, &options), None);
        let double = [ColumnSpec::new(Kind::Double).declared(true)];
        assert_eq!(read("x\n1\n2\n3\nb\n", &double, &options), None);
        let open = [ColumnSpec::new(Kind::FactorOpen { ordered: false })];
        assert_eq!(read("x\n1\n", &open, &options), None);
        let categoricals = options.categoricals(Categoricals::new(3, 3));
        assert_eq!(read("x\n1\n", &infer, &categoricals), None);
        assert_eq!(read("x\n1\n", &double, &categoricals), Some(1));
    }
}
