//! The core's own columns as a host of its gather and of its unpivot
//! ([`crate::table::gather`]): the kernels write the numbers, and this host
//! writes the texts, each column on one thread and the columns of a call shared
//! among its threads.

use std::sync::Arc;

use super::text_cells::{TextCells, TextFill};
use super::{ArcSlice, FactorColumn, OwnedColumn, TextColumn};
use crate::memory::{Budget, MemoryRefusal, try_zeros};
use crate::table::gather::{
    CELLS_FOR_THREADS, CellStorage, Fill, GatherColumn, HostColumns, Unheld, UnheldTexts,
    beside_host, gather,
};
use crate::table::reshape::kernel::Layout;
use crate::table::reshape::{Source, Unpivoted};

/// The part of a call's memory that its new columns take, their texts left out.
const NEW: &str = "the new columns";

/// The part that the texts of the new columns take.
const TEXTS: &str = "the texts of the new columns";

/// The cells of a new column, then the column.
pub(super) enum NewColumn {
    Doubles(Vec<f64>),
    Integers(Vec<i32>),
    Integers64(Vec<i64>),
    /// Texts, none until the host writes them.
    Texts(TextColumn),
    /// The column of the cells, with the levels or the zone of its source.
    Finished(OwnedColumn),
}

/// The host of one call, whose budget admits the texts of its new columns
/// before it allocates one.
pub(super) struct OwnedColumns<'a> {
    budget: &'a Budget<'a>,
    /// The bytes of the new columns allocated, their texts left out.
    held: u64,
}

/// A column of texts to write.
struct TextJob<'j> {
    cells: TextCells<'j>,
    new: &'j mut NewColumn,
    /// The bytes of its texts, once a walk has summed them.
    bytes: u64,
    refused: Option<MemoryRefusal>,
}

/// The columns of `columns` gathered on `threads` threads, or the refusal of
/// their memory by `budget` or by the allocator.
pub(super) fn gathered<'a>(
    columns: &[GatherColumn<'_, OwnedColumns<'a>>],
    budget: &'a Budget<'a>,
    threads: usize,
) -> Result<Vec<OwnedColumn>, MemoryRefusal> {
    let mut host = OwnedColumns::new(budget);
    Ok(finished(gather(columns, &mut host, threads)?))
}

/// The columns of the unpivot `u` of the table of the columns `x`, as
/// [`gathered()`] gives those of a gather.
pub(super) fn unpivoted(
    u: &Unpivoted,
    x: &[OwnedColumn],
    budget: &Budget<'_>,
    threads: usize,
) -> Result<Vec<OwnedColumn>, MemoryRefusal> {
    let x: Vec<&OwnedColumn> = x.iter().collect();
    let mut host = OwnedColumns::new(budget);
    Ok(finished(u.materialize(&x, &mut host, threads)?))
}

fn finished(news: Vec<NewColumn>) -> Vec<OwnedColumn> {
    let column = |new| match new {
        NewColumn::Finished(x) => x,
        _ => unreachable!("the core finishes each new column"),
    };
    news.into_iter().map(column).collect()
}

/// The texts of `column`, a column of texts.
fn texts(column: &OwnedColumn) -> &TextColumn {
    match column {
        OwnedColumn::Character(x) => x,
        _ => unreachable!("a column of texts"),
    }
}

impl<'a> OwnedColumns<'a> {
    pub(super) fn new(budget: &'a Budget<'a>) -> Self {
        OwnedColumns { budget, held: 0 }
    }

    /// Writes the columns of `jobs`, shared among `threads` threads: first the
    /// sum of the bytes of each, then, once the budget admits them all, the
    /// texts.
    fn write_texts_of(
        &self,
        jobs: &mut [TextJob<'_>],
        threads: usize,
    ) -> Result<(), MemoryRefusal> {
        let cells = jobs.iter().map(|j| j.cells.len()).sum();
        let share = |jobs: &mut [TextJob<'_>], work: &(dyn Fn(&mut TextJob<'_>, &mut _) + Sync)| {
            let each = |part: &mut [TextJob<'_>]| {
                let mut buf: Vec<u32> = Vec::new();
                part.iter_mut().for_each(|j| work(j, &mut buf));
            };
            beside_host(
                jobs,
                cells,
                false,
                threads,
                CELLS_FOR_THREADS,
                each,
                None,
                || {},
            );
        };
        share(jobs, &|j, buf| j.bytes = j.cells.bytes(buf));
        let bytes = jobs.iter().map(|j| j.bytes).sum();
        self.budget.holding(NEW, self.held).admit(TEXTS, bytes)?;
        share(jobs, &|j, buf| match j.cells.write(buf, j.bytes, TEXTS) {
            Ok(x) => *j.new = NewColumn::Texts(x),
            Err(refused) => j.refused = Some(refused),
        });
        match jobs.iter_mut().find_map(|j| j.refused.take()) {
            Some(refused) => Err(refused),
            None => Ok(()),
        }
    }
}

/// Completes `new` as a column of the kind of `from`, with its levels, or
/// `levels` in their place, and its zone.
fn complete(new: &mut NewColumn, from: &OwnedColumn, levels: Option<Arc<[Box<str>]>>) {
    let cells = std::mem::replace(new, NewColumn::Integers(Vec::new()));
    *new = NewColumn::Finished(from.with_cells(cells, levels));
}

/// The levels `levels` as a column holds them.
fn level_list(levels: &[String]) -> Arc<[Box<str>]> {
    levels.iter().map(|l| Box::from(l.as_str())).collect()
}

impl<'a> HostColumns for OwnedColumns<'a> {
    type Column = &'a OwnedColumn;
    type NewColumn = NewColumn;
    /// The text of a cell, `None` for a missing one.
    type Text = Option<&'a str>;

    fn storage(&self, column: &'a OwnedColumn) -> CellStorage {
        match column {
            OwnedColumn::Double(_) => CellStorage::Doubles,
            OwnedColumn::Logical(_)
            | OwnedColumn::Integer(_)
            | OwnedColumn::Date(_)
            | OwnedColumn::Factor(_) => CellStorage::Integers,
            OwnedColumn::DateTime(_) | OwnedColumn::CivilDatetime(_) => CellStorage::Integers64,
            OwnedColumn::Character(_) => CellStorage::Texts,
        }
    }

    fn f64_slice(&self, column: &'a OwnedColumn) -> Option<&[f64]> {
        match column {
            OwnedColumn::Double(x) => Some(x),
            _ => None,
        }
    }

    fn i32_slice(&self, column: &'a OwnedColumn) -> Option<&[i32]> {
        match column {
            OwnedColumn::Logical(x) => Some(x.cells()),
            OwnedColumn::Integer(x) | OwnedColumn::Date(x) => Some(x),
            OwnedColumn::Factor(x) => Some(x.codes()),
            _ => None,
        }
    }

    fn i64_slice(&self, column: &'a OwnedColumn) -> Option<&[i64]> {
        match column {
            OwnedColumn::DateTime(x) => Some(x.cells()),
            OwnedColumn::CivilDatetime(x) => Some(x),
            _ => None,
        }
    }

    /// `None`: a column of texts holds bytes and offsets, and the host writes
    /// every new column of texts itself.
    fn text_slice(&self, _: &'a OwnedColumn) -> Option<&[Option<&'a str>]> {
        None
    }

    fn text_cell(&self, column: &'a OwnedColumn, row: usize) -> Option<Option<&'a str>> {
        let x = texts(column);
        (row < x.len()).then(|| x.get(row))
    }

    fn allocate(&mut self, like: &'a OwnedColumn, len: usize) -> Result<NewColumn, MemoryRefusal> {
        let (new, width) = match self.storage(like) {
            CellStorage::Doubles => (NewColumn::Doubles(try_zeros(len, NEW)?), 8),
            CellStorage::Integers => (NewColumn::Integers(try_zeros(len, NEW)?), 4),
            CellStorage::Integers64 => (NewColumn::Integers64(try_zeros(len, NEW)?), 8),
            CellStorage::Texts => (NewColumn::Texts(TextColumn::default()), 8),
        };
        self.held += len as u64 * width;
        Ok(new)
    }

    fn f64_slice_mut<'n>(&self, new: &'n mut NewColumn) -> Option<&'n mut [f64]> {
        match new {
            NewColumn::Doubles(x) => Some(x),
            _ => None,
        }
    }

    fn i32_slice_mut<'n>(&self, new: &'n mut NewColumn) -> Option<&'n mut [i32]> {
        match new {
            NewColumn::Integers(x) => Some(x),
            _ => None,
        }
    }

    fn i64_slice_mut<'n>(&self, new: &'n mut NewColumn) -> Option<&'n mut [i64]> {
        match new {
            NewColumn::Integers64(x) => Some(x),
            _ => None,
        }
    }

    fn text_slice_mut<'n>(&self, _: &'n mut NewColumn) -> Option<&'n mut [Option<&'a str>]> {
        None
    }

    fn allocate_codes(&mut self, len: usize) -> Result<NewColumn, MemoryRefusal> {
        self.held += len as u64 * 4;
        Ok(NewColumn::Integers(try_zeros(len, NEW)?))
    }

    fn write_texts(&self, _: &mut NewColumn, _: usize, _: &[Option<&'a str>]) {
        unreachable!("the host writes every column of texts itself")
    }

    fn scatter_texts(&self, _: &mut NewColumn, _: &[u32], _: &[Option<&'a str>]) {
        unreachable!("the host writes every column of texts itself")
    }

    fn gather_unheld(
        &self,
        columns: &mut [Unheld<'_, '_, Self>],
        threads: usize,
    ) -> Result<(), MemoryRefusal> {
        // The cell of each fill of one text, or of a missing one.
        let value = |u: &Unheld<'_, '_, Self>| match u.column.fill {
            Some(Fill::Value(f)) => std::iter::once(f.text).collect(),
            _ => TextColumn::default(),
        };
        let values: Vec<TextColumn> = columns.iter().map(value).collect();
        let mut jobs = Vec::with_capacity(columns.len());
        for (u, value) in columns.iter_mut().zip(&values) {
            let Unheld { new, column } = u;
            let fill = match column.fill {
                None => TextFill::None,
                Some(Fill::Value(_)) => TextFill::Value(value),
                Some(Fill::Column { column, positions }) => {
                    TextFill::Column(texts(column), positions)
                }
                Some(Fill::NewLevel { .. }) => unreachable!("a column of texts has no level"),
            };
            jobs.push(TextJob {
                cells: TextCells::Gather {
                    from: texts(column.from),
                    positions: column.positions,
                    fill,
                },
                new,
                bytes: 0,
                refused: None,
            });
        }
        self.write_texts_of(&mut jobs, threads)
    }

    fn unpivot_unheld(
        &self,
        columns: &mut [UnheldTexts<'_, Self>],
        layout: Layout<'_>,
        threads: usize,
    ) -> Result<(), MemoryRefusal> {
        let mut jobs = Vec::with_capacity(columns.len());
        for u in columns {
            let UnheldTexts {
                new,
                sources,
                repeated,
            } = u;
            jobs.push(TextJob {
                cells: TextCells::Unpivot {
                    sources: sources.iter().map(|&x| texts(x)).collect(),
                    repeated: *repeated,
                    layout,
                },
                new,
                bytes: 0,
                refused: None,
            });
        }
        self.write_texts_of(&mut jobs, threads)
    }

    fn missing_text(&self) -> Option<&'a str> {
        None
    }

    fn finish(&mut self, new: &mut NewColumn, column: &GatherColumn<'_, Self>) {
        let levels = match (column.fill, column.from) {
            (Some(Fill::NewLevel { level, .. }), OwnedColumn::Factor(x)) => {
                Some(x.levels().iter().cloned().chain([level.into()]).collect())
            }
            _ => None,
        };
        complete(new, column.from, levels);
    }

    fn finish_unpivoted(
        &mut self,
        new: &mut NewColumn,
        from: Option<&'a OwnedColumn>,
        u: &Unpivoted,
        column: usize,
    ) {
        let levels = match &u.columns[column].source {
            Source::Values(v) => v.recode.as_ref().map(|r| level_list(&r.levels)),
            _ => None,
        };
        match (from, &mut *new) {
            (Some(from), _) => complete(new, from, levels),
            (None, NewColumn::Integers(codes)) => {
                let codes = ArcSlice::from(std::mem::take(codes));
                let names = FactorColumn::of_kernel(codes, level_list(&u.levels), false);
                *new = NewColumn::Finished(OwnedColumn::Factor(names));
            }
            (None, _) => unreachable!("the names column holds codes"),
        }
    }
}
