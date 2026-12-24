//! The tables that the core's operations give over the tables that it owns.

use std::sync::Arc;

use super::host::{OwnedColumns, gathered, unpivoted};
use super::{ArcSlice, ColumnNames, DateTimeColumn, LogicalColumn, OwnedColumn, OwnedTable};
use super::{TextBuilder, TextColumn};
use crate::ir::dispatch::RAVEN;
use crate::ir::{ColumnDef, TableDef};
use crate::memory::{Budget, MemoryRefusal, try_collect};
use crate::metadata::TableMetadata;
use crate::name::QualifiedName;
use crate::rules::calc::{Computed, Data};
use crate::table::gather::{FillValue, GatherColumn, GatherPositions};
use crate::table::join::{Joined, MAX_ROWS, PAIRS, Source};
use crate::table::reshape::pivot::{AGGREGATES, PLACEMENT};
use crate::table::reshape::unpivot::KEPT;
use crate::table::reshape::{Pivoted, Unpivoted};

/// The part of a call's memory that the columns of an expression take.
const COMPUTED: &str = "the computed columns";

/// Why a computed column has no form in a table of the core
/// ([`OwnedColumn::from_computed()`]).
#[derive(Debug)]
#[non_exhaustive]
pub enum NotOwned {
    /// The refusal of its memory.
    Memory(MemoryRefusal),
    /// The cell beyond the storage of its kind, as text.
    Cell(String),
}

impl From<MemoryRefusal> for NotOwned {
    fn from(refused: MemoryRefusal) -> Self {
        NotOwned::Memory(refused)
    }
}

impl OwnedColumn {
    /// The column that an expression computes, `c`, of its kind and in its
    /// zone, or the refusal of its memory or of a date beyond the days of an
    /// `i32`, which a host's function may give. The doubles are taken without
    /// a copy.
    ///
    /// # Panics
    ///
    /// Panics where the host's buffer holds the cells of `c`.
    pub fn from_computed(c: Computed) -> Result<OwnedColumn, NotOwned> {
        fn cells<T, R>(
            x: Vec<Option<T>>,
            missing: R,
            to: impl Fn(T) -> R,
        ) -> Result<ArcSlice<R>, MemoryRefusal>
        where
            R: Copy,
        {
            let read = |v: Option<T>| v.map_or(missing, &to);
            Ok(try_collect(x.into_iter().map(read), COMPUTED)?.into())
        }
        // `i32::MIN` marks a missing cell.
        let day = |d: i64| i32::try_from(d).ok().filter(|&d| d != i32::MIN);
        Ok(match c.data.expect("the cells of a computed column") {
            Data::Logical(x) => {
                OwnedColumn::Logical(LogicalColumn::of_kernel(cells(x, i32::MIN, i32::from)?))
            }
            Data::Integer(x) => OwnedColumn::Integer(cells(x, i32::MIN, |v| v)?),
            Data::Double(x) => OwnedColumn::Double(x.into()),
            Data::Character(x) => OwnedColumn::Character(texts(&x)?),
            Data::Date(x) => {
                let beyond = |d: &Option<i64>| d.is_some_and(|d| day(d).is_none());
                if let Some(i) = x.iter().position(beyond) {
                    return Err(NotOwned::Cell(format!(
                        "the date at index {i}, from 0, is {} days from 1970-01-01, beyond the days of an `i32`",
                        x[i].unwrap_or_default()
                    )));
                }
                OwnedColumn::Date(cells(x, i32::MIN, |d| day(d).unwrap_or(i32::MIN))?)
            }
            Data::DateTime(x) => OwnedColumn::DateTime(DateTimeColumn::of_kernel(
                cells(x, i64::MIN, |v| v)?,
                c.zone.map(Arc::from),
            )),
            Data::Civil(x) => OwnedColumn::CivilDatetime(cells(x, i64::MIN, |v| v)?),
        })
    }
}

/// The column of the texts `x`, whose bytes are reserved first.
fn texts(x: &[Option<String>]) -> Result<TextColumn, MemoryRefusal> {
    let mut out = TextBuilder::with_capacity(x.len(), COMPUTED)?;
    let bytes = x.iter().flatten().map(|t| t.len() as u64).sum();
    out.reserve_bytes(bytes, COMPUTED)?;
    x.iter().for_each(|t| out.push_cell(t.as_deref()));
    Ok(out.finish())
}

/// The table of `columns` named `names`, a raven, which names each column's
/// type in `metadata` alone, or a table of the type of `like`, a table and its
/// declaration.
///
/// # Panics
///
/// Panics where the parts disagree ([`OwnedTable::new()`]): the operation that
/// gives them states each column's type from the column that it takes.
fn table<'n>(
    like: Option<(&OwnedTable, &TableDef)>,
    rows: usize,
    names: impl Iterator<Item = &'n str>,
    columns: Vec<OwnedColumn>,
    metadata: TableMetadata,
) -> OwnedTable {
    let (type_name, declared): (_, &[ColumnDef]) = match like {
        Some((x, def)) => (x.type_name().cloned(), &def.columns),
        None => (QualifiedName::parse(RAVEN).ok(), &[]),
    };
    let names = Arc::new(names.collect::<ColumnNames>());
    let made = OwnedTable::of_type(
        type_name,
        declared,
        rows,
        names,
        columns,
        Arc::new(metadata),
    );
    made.unwrap_or_else(|why| panic!("{why}"))
}

impl OwnedTable {
    /// The rows of the table at `rows`, from 0, in that order, with its type
    /// and its metadata: the rows that a filter or a sort gives, on `threads`
    /// threads; or the refusal of their memory, which `budget` admits.
    ///
    /// # Panics
    ///
    /// Panics where a position is that of no row, and where `rows` are more than
    /// the 2,147,483,647 of a table.
    pub fn take(
        &self,
        rows: &[u32],
        budget: &Budget<'_>,
        threads: usize,
    ) -> Result<OwnedTable, MemoryRefusal> {
        let within = |&row: &u32| (row as usize) < self.rows();
        assert!(
            rows.len() as u64 <= MAX_ROWS
                && (!self.columns().is_empty() || rows.iter().all(within)),
            "a position for each of at most {MAX_ROWS} rows, each of a row"
        );
        let column = |from| GatherColumn {
            from,
            positions: GatherPositions::Rows(rows),
            fill: None,
        };
        let columns: Vec<_> = self.columns().iter().map(column).collect();
        let columns = gathered(&columns, budget, threads)?;
        Ok(self.with_rows(rows.len(), columns))
    }

    /// The result `joined` of a join of `x`, of the type `x_def`, and `y`: a
    /// value of the type of `x` where the join keeps it, and a raven otherwise;
    /// or the refusal of the memory of its columns, which `budget` admits
    /// beside the rows that `joined` holds. A result whose rows are those of
    /// `x` shares the columns of `x`. The call raises `memory_share` once: that
    /// of `budget` where it has one ([`Budget::share()`]), and else that of
    /// `joined`.
    pub fn from_join(
        x: &OwnedTable,
        x_def: &TableDef,
        y: &OwnedTable,
        joined: Joined,
        budget: &Budget<'_>,
        threads: usize,
    ) -> Result<OwnedTable, MemoryRefusal> {
        let rows = [&joined.x_rows, &joined.y_rows].into_iter().flatten();
        let budget = budget.holding(PAIRS, rows.map(|r| r.len() as u64 * 4).sum());
        let (xs, ys): (Vec<_>, Vec<_>) =
            (x.columns().iter().collect(), y.columns().iter().collect());
        let missing = FillValue::missing(&OwnedColumns::new(&budget));
        let to_gather = joined.columns_to_gather(&xs, &ys, missing);
        let mut news = gathered(&to_gather, &budget, threads)?.into_iter();
        let shared = |source: &Source| match source {
            Source::X(i) | Source::Key { x: i, .. } if joined.x_rows.is_none() => Some(xs[*i]),
            _ => None,
        };
        let sources = joined.columns.iter().map(|c| shared(&c.source));
        let columns = sources
            .map(|x| {
                x.cloned()
                    .or_else(|| news.next())
                    .expect("a column of the join")
            })
            .collect();
        let names = joined.columns.iter().map(|c| c.name.as_str());
        let like = joined.table.keeps_type.then_some((x, x_def));
        Ok(table(like, joined.rows, names, columns, joined.table.meta))
    }

    /// The result `pivoted` of a pivot of `x`, a raven, or the refusal of the
    /// memory of its columns, which `budget` admits beside the rows and the
    /// aggregates that the call holds, with the one `memory_share` of
    /// [`OwnedTable::from_join()`]. `aggregates` holds the columns of the
    /// call's aggregates over the cells that rows give
    /// ([`crate::table::reshape::pivot::aggregate()`]) and `no_rows` those over
    /// no rows, each one cell, where a cell takes them
    /// ([`crate::table::reshape::pivot::aggregate_of_no_rows()`]), each column
    /// as [`OwnedColumn::from_computed()`] gives it for the entry's type, whose
    /// optional form `no_rows` takes ([`crate::table::join::optional()`]); both
    /// are empty for a pivot of values. `fill` is the call's `fill`, a column of one cell.
    pub fn from_pivot(
        x: &OwnedTable,
        pivoted: Pivoted,
        aggregates: &[OwnedColumn],
        no_rows: &[OwnedColumn],
        fill: Option<&OwnedColumn>,
        budget: &Budget<'_>,
        threads: usize,
    ) -> Result<OwnedTable, MemoryRefusal> {
        let budget = budget
            .holding(PLACEMENT, pivoted.held_bytes())
            .holding(AGGREGATES, aggregates.iter().map(|c| c.held_bytes()).sum());
        let over: Vec<&OwnedColumn> = aggregates.iter().collect();
        let none: Vec<&OwnedColumn> = no_rows.iter().collect();
        let host = OwnedColumns::new(&budget);
        let from = |i: usize| &x.columns()[i];
        let to_gather = pivoted.columns_to_gather(&from, &over, &none, fill, &host);
        let columns = gathered(&to_gather, &budget, threads)?;
        let names = pivoted.columns.iter().map(|c| c.name.as_str());
        Ok(table(None, pivoted.rows, names, columns, pivoted.meta))
    }

    /// The result `long` of an unpivot of `x`, a raven, or the refusal of the
    /// memory of its columns, which `budget` admits beside the rows kept, with
    /// the one `memory_share` of [`OwnedTable::from_join()`].
    pub fn from_unpivot(
        x: &OwnedTable,
        long: Unpivoted,
        budget: &Budget<'_>,
        threads: usize,
    ) -> Result<OwnedTable, MemoryRefusal> {
        let kept = long.kept.as_ref().map_or(0, |k| k.len() as u64 * 4);
        let columns = unpivoted(&long, x.columns(), &budget.holding(KEPT, kept), threads)?;
        let names = long.columns.iter().map(|c| c.name.as_str());
        Ok(table(None, long.rows, names, columns, long.meta))
    }
}

#[cfg(test)]
mod tests;
