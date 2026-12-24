//! The core's own columns as a host of its gather and of its unpivot
//! ([`crate::table::gather`]): the kernels write the numbers, and this host
//! writes the texts, each column on one thread and the columns of a call shared
//! among its threads.

use std::sync::Arc;

use super::text_cells::{TextCells, TextFill};
use super::{ArcSlice, FactorColumn, OwnedColumn, TextColumn};
use crate::ir::FieldType;
use crate::memory::{Budget, MemoryRefusal, try_zeros};
use crate::table::gather::{
    CELLS_FOR_THREADS, CellStorage, Fill, GatherColumn, HostColumns, Unheld, UnheldTexts,
    beside_host, gather,
};
use crate::table::reshape::kernel::Layout;
use crate::table::reshape::{Source, Unpivoted};

/// The levels of a factor, which columns share.
type Levels = Arc<[Box<str>]>;

/// The part of a call's memory that its new columns take, their texts left out.
pub(super) const NEW: &str = "the new columns";

/// The part that the texts of the new columns take.
pub(super) const TEXTS: &str = "the texts of the new columns";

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
    /// The budget, which holds the new columns, their texts left out.
    budget: Budget<'a>,
    /// The last levels to which [`Fill::NewLevel`] added one, and the list with
    /// it, which every new column of the same source shares.
    added: Option<(&'a Levels, Levels)>,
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
    budget: &Budget<'a>,
    threads: usize,
) -> Result<Vec<OwnedColumn>, MemoryRefusal> {
    let bytes = |c: &GatherColumn<'_, OwnedColumns<'a>>| new_bytes(c.from, c.positions.len());
    let mut host = OwnedColumns::admitted(budget, columns.iter().map(bytes).sum())?;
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
    let bytes = |source: &Source| match source {
        Source::Repeated(i) => new_bytes(x[*i], u.rows),
        Source::Names => u.rows as u64 * 4,
        Source::Values(v) => new_bytes(x[v.columns[0]], u.rows),
    };
    let bytes = u.columns.iter().map(|c| bytes(&c.source)).sum();
    let mut host = OwnedColumns::admitted(budget, bytes)?;
    Ok(finished(u.materialize(&x, &mut host, threads)?))
}

/// The bytes of a new column of `len` cells of the storage of `like`, the bits
/// of a column of texts included and its texts left out.
pub(super) fn new_bytes(like: &OwnedColumn, len: usize) -> u64 {
    let len = len as u64;
    match like {
        OwnedColumn::Character(_) => len * 8 + len.div_ceil(8),
        OwnedColumn::Double(_) | OwnedColumn::DateTime(_) | OwnedColumn::CivilDatetime(_) => {
            len * 8
        }
        _ => len * 4,
    }
}

/// The bytes of a new column of `len` cells in the storage of `ty`, a type of
/// numbers or a factor's.
pub(super) fn stored_bytes(ty: &FieldType, len: usize) -> u64 {
    let double = matches!(&*ty.split_missing().0, FieldType::Double(_));
    len as u64 * if double { 8 } else { 4 }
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
    /// The host of a call that allocates no new column yet.
    pub(super) fn new(budget: &Budget<'a>) -> Self {
        OwnedColumns {
            budget: budget.clone(),
            added: None,
        }
    }

    /// The host of new columns of `bytes` bytes, which `budget` admits.
    fn admitted(budget: &Budget<'a>, bytes: u64) -> Result<Self, MemoryRefusal> {
        budget.admit(NEW, bytes)?;
        Ok(OwnedColumns::new(&budget.holding(NEW, bytes)))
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
        self.budget.admit(TEXTS, bytes)?;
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

impl OwnedColumn {
    /// The doubles of the column, `None` for another storage.
    pub(super) fn f64_slice(&self) -> Option<&[f64]> {
        match self {
            OwnedColumn::Double(x) => Some(x),
            _ => None,
        }
    }

    /// The logicals, the integers, the days, or the codes of the column, `None`
    /// for another storage.
    pub(super) fn i32_slice(&self) -> Option<&[i32]> {
        match self {
            OwnedColumn::Logical(x) => Some(x.cells()),
            OwnedColumn::Integer(x) | OwnedColumn::Date(x) => Some(x),
            OwnedColumn::Factor(x) => Some(x.codes()),
            _ => None,
        }
    }

    /// The microseconds of the column, `None` for another storage.
    pub(super) fn i64_slice(&self) -> Option<&[i64]> {
        match self {
            OwnedColumn::DateTime(x) => Some(x.cells()),
            OwnedColumn::CivilDatetime(x) => Some(x),
            _ => None,
        }
    }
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
        column.f64_slice()
    }

    fn i32_slice(&self, column: &'a OwnedColumn) -> Option<&[i32]> {
        column.i32_slice()
    }

    fn i64_slice(&self, column: &'a OwnedColumn) -> Option<&[i64]> {
        column.i64_slice()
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
        Ok(match self.storage(like) {
            CellStorage::Doubles => NewColumn::Doubles(try_zeros(len, NEW)?),
            CellStorage::Integers => NewColumn::Integers(try_zeros(len, NEW)?),
            CellStorage::Integers64 => NewColumn::Integers64(try_zeros(len, NEW)?),
            CellStorage::Texts => NewColumn::Texts(TextColumn::default()),
        })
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
                let kept = self.added.take().filter(|(from, to)| {
                    Arc::ptr_eq(from, x.levels()) && to.last().is_some_and(|l| **l == *level)
                });
                let added = kept.unwrap_or_else(|| {
                    let levels = x.levels().iter().cloned().chain([level.into()]);
                    (x.levels(), levels.collect())
                });
                Some(Arc::clone(&self.added.insert(added).1))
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
