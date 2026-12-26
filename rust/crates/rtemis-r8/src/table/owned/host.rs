//! The core's own columns as a host of its gather and of its unpivot
//! ([`crate::table::gather`]): the kernels write the numbers, and this host
//! writes the texts, each column on one thread and the columns of a call shared
//! among its threads. The kernels gather the codes of a column of texts as a
//! factor's.

use std::sync::Arc;

use super::pools::{Pools, pools, with_text};
use super::text_cells::{TextCells, TextFill};
use super::{ArcSlice, FactorColumn, OwnedColumn, TextColumn};
use crate::abi::NA_INTEGER;
use crate::memory::{Budget, MemoryRefusal, try_zeros};
use crate::table::gather::{
    CELLS_FOR_THREADS, CellStorage, Fill, FillValue, GatherColumn, HostColumns, Unheld,
    UnheldTexts, beside_host, gather,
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
    if columns.iter().all(|c| in_one_pool(c.from, c.fill)) {
        return gather_all(columns, budget, threads);
    }
    let prepared = columns
        .iter()
        .map(|c| prepared(c.from, c.fill, c.positions.len()));
    let prepared: Vec<Option<Prepared>> = prepared.collect::<Result<_, _>>()?;
    let columns = columns.iter().zip(&prepared).map(|(c, p)| {
        let Some(p) = p else {
            return GatherColumn { ..*c };
        };
        let fill = match (c.fill, &p.fill) {
            (Some(Fill::Column { positions, .. }), PreparedFill::Column(column)) => {
                Fill::Column { column, positions }
            }
            (Some(Fill::Value(f)), PreparedFill::Code(integer)) => Fill::Value(FillValue {
                integer: *integer,
                ..f
            }),
            _ => unreachable!("a fill of the form of the column's"),
        };
        GatherColumn {
            from: &p.from,
            positions: c.positions,
            fill: Some(fill),
        }
    });
    gather_all(&columns.collect::<Vec<_>>(), budget, threads)
}

/// [`gathered()`] of columns whose texts are each in offsets, their fill's too, or
/// in codes that the kernels gather as numbers.
fn gather_all<'a>(
    columns: &[GatherColumn<'_, OwnedColumns<'a>>],
    budget: &Budget<'a>,
    threads: usize,
) -> Result<Vec<OwnedColumn>, MemoryRefusal> {
    let bytes = |c: &GatherColumn<'_, OwnedColumns<'a>>| new_bytes(c.from, c.positions.len());
    let mut host = OwnedColumns::admitted(budget, columns.iter().map(bytes).sum())?;
    Ok(finished(gather(columns, &mut host, threads)?))
}

/// The fill of a gathered column of this host.
type OwnedFill<'c, 'a> = Option<Fill<'c, &'a OwnedColumn, Option<&'a str>>>;

/// Whether the kernels gather `from` with `fill` as they stand: no column of codes,
/// or one whose fill is no text.
fn in_one_pool(from: &OwnedColumn, fill: OwnedFill<'_, '_>) -> bool {
    let coded = |x: &OwnedColumn| matches!(x, OwnedColumn::Character(x) if x.codes().is_some());
    match fill {
        None => true,
        Some(Fill::Value(_)) => !coded(from),
        Some(Fill::Column { column, .. }) => !coded(from) && !coded(column),
        Some(Fill::NewLevel { .. }) => true,
    }
}

/// A column of texts to gather in place of one whose fill has other texts, and its
/// fill.
struct Prepared {
    from: OwnedColumn,
    fill: PreparedFill,
}

enum PreparedFill {
    /// The code of the fill's value.
    Code(i32),
    Column(OwnedColumn),
}

/// The column `from` and its fill over one pool, or both in offsets, for `rows`
/// cells; `None` where they stand so ([`in_one_pool()`]).
fn prepared(
    from: &OwnedColumn,
    fill: OwnedFill<'_, '_>,
    rows: usize,
) -> Result<Option<Prepared>, MemoryRefusal> {
    if in_one_pool(from, fill) {
        return Ok(None);
    }
    let x = texts(from);
    let (x, fill) = match fill {
        Some(Fill::Value(f)) => match f.text {
            None => (x.clone(), PreparedFill::Code(NA_INTEGER)),
            Some(t) => {
                let (x, code) = with_text(x, t)?;
                (x, PreparedFill::Code(code))
            }
        },
        Some(Fill::Column { column, .. }) => {
            let y = texts(column);
            let [x, y] = match pools(&[x, y], rows)? {
                Pools::One => [x.clone(), y.clone()],
                Pools::United(made) => made.try_into().expect("two columns"),
                Pools::Apart => [x.expanded(TEXTS)?, y.expanded(TEXTS)?],
            };
            (x, PreparedFill::Column(OwnedColumn::Character(y)))
        }
        _ => unreachable!("a fill of texts"),
    };
    let from = OwnedColumn::Character(x);
    Ok(Some(Prepared { from, fill }))
}

/// The columns of the unpivot `u` of the table of the columns `x`, as
/// [`gathered()`] gives those of a gather.
pub(super) fn unpivoted(
    u: &Unpivoted,
    x: &[OwnedColumn],
    budget: &Budget<'_>,
    threads: usize,
) -> Result<Vec<OwnedColumn>, MemoryRefusal> {
    let stacked = u.columns.iter().filter_map(|c| match &c.source {
        Source::Values(v) => Some(v.columns.as_slice()),
        _ => None,
    });
    // The columns stacked together, over one pool or in offsets.
    let mut prepared: Vec<(usize, OwnedColumn)> = Vec::new();
    for at in stacked.filter(|at| matches!(x[at[0]], OwnedColumn::Character(_))) {
        let columns: Vec<&TextColumn> = at.iter().map(|&i| texts(&x[i])).collect();
        let made = match pools(&columns, u.rows)? {
            Pools::One => continue,
            Pools::United(made) => made,
            Pools::Apart => {
                let expanded = columns.iter().map(|x| x.expanded(TEXTS));
                expanded.collect::<Result<_, _>>()?
            }
        };
        let made = made.into_iter().map(OwnedColumn::Character);
        prepared.extend(at.iter().copied().zip(made));
    }
    let mut x: Vec<&OwnedColumn> = x.iter().collect();
    prepared.iter().for_each(|(i, made)| x[*i] = made);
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
/// of a column of texts included and its texts left out; the codes of a column that
/// shares its pool.
pub(super) fn new_bytes(like: &OwnedColumn, len: usize) -> u64 {
    let len = len as u64;
    match like {
        OwnedColumn::Character(x) if x.codes().is_some() => len * 4,
        OwnedColumn::Character(_) => len * 8 + len.div_ceil(8),
        OwnedColumn::Double(_) | OwnedColumn::DateTime(_) | OwnedColumn::CivilDatetime(_) => {
            len * 8
        }
        _ => len * 4,
    }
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
        let refused =
            |jobs: &mut [TextJob<'_>]| match jobs.iter_mut().find_map(|j| j.refused.take()) {
                Some(refused) => Err(refused),
                None => Ok(()),
            };
        share(jobs, &|j, buf| match j.cells.bytes(buf) {
            Ok(bytes) => j.bytes = bytes,
            Err(refused) => j.refused = Some(refused),
        });
        refused(jobs)?;
        let bytes = jobs.iter().map(|j| j.bytes).sum();
        self.budget.admit(TEXTS, bytes)?;
        share(jobs, &|j, buf| match j.cells.write(buf, j.bytes, TEXTS) {
            Ok(x) => *j.new = NewColumn::Texts(x),
            Err(refused) => j.refused = Some(refused),
        });
        refused(jobs)
    }
}

/// Completes `new` as a column of the kind of `from`, with its levels, or
/// `levels` in their place, and its zone.
fn complete(new: &mut NewColumn, from: &OwnedColumn, levels: Option<Arc<[Box<str>]>>) {
    let cells = std::mem::replace(new, NewColumn::Integers(Vec::new()));
    *new = NewColumn::Finished(from.completed(cells, levels));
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

    /// The logicals, the integers, the days, or the codes of the column, those of
    /// a column of texts too, `None` for another storage.
    pub(super) fn i32_slice(&self) -> Option<&[i32]> {
        match self {
            OwnedColumn::Logical(x) => Some(x.cells()),
            OwnedColumn::Integer(x) | OwnedColumn::Date(x) => Some(x),
            OwnedColumn::Factor(x) => Some(x.codes()),
            OwnedColumn::Character(x) => x.codes(),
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
            OwnedColumn::Character(x) if x.codes().is_some() => CellStorage::TextCodes,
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
            CellStorage::Integers | CellStorage::TextCodes => {
                NewColumn::Integers(try_zeros(len, NEW)?)
            }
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
