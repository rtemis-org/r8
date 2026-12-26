//! A column and a table whose storage holds their own cells alone.

use std::ops::Range;

use super::{ArcSlice, DateTimeColumn, FactorColumn, LogicalColumn, OwnedColumn, Table};
use crate::memory::{Budget, MemoryRefusal};
use crate::metadata::Distinct;

/// The part of a call's memory that the copied cells take.
const COPY: &str = "the copy of the rows";

/// A slice that a user keeps shares a storage of at most this many times the
/// bytes of its cells, and copies its cells from a larger one: it then keeps at
/// most twice what it needs in memory, whatever run of slices it comes from.
/// The time of the copy sets no limit: it grows with the cells, without a step,
/// to 0.05 ms for half of 10^6 doubles and 0.3 ms for half of 10^6 texts of 32
/// bytes (Apple M5, one thread; case 14 of `bench/text-layouts.sh`). Those
/// copies are written to memory that the run before freed; one into new pages
/// takes longer.
const SHARED: u64 = 2;

/// A slice in a vector of its own.
fn copy<T: Copy>(x: &ArcSlice<T>) -> Result<ArcSlice<T>, MemoryRefusal> {
    x.compacted(COPY)
}

impl OwnedColumn {
    /// The bytes allocated for the storage that the column shares, which a
    /// column of fewer cells keeps in memory; the levels of a factor and a zone
    /// are left out.
    pub(super) fn allocated_bytes(&self) -> u64 {
        match self {
            OwnedColumn::Logical(x) => x.cells().allocated_bytes(),
            OwnedColumn::Integer(x) | OwnedColumn::Date(x) => x.allocated_bytes(),
            OwnedColumn::Double(x) => x.allocated_bytes(),
            OwnedColumn::Character(x) => x.allocated_bytes(),
            OwnedColumn::DateTime(x) => x.cells().allocated_bytes(),
            OwnedColumn::CivilDatetime(x) => x.allocated_bytes(),
            OwnedColumn::Factor(x) => x.codes().allocated_bytes(),
        }
    }

    /// The bytes that the column takes in a storage of its own.
    pub(super) fn compact_bytes(&self) -> u64 {
        match self {
            OwnedColumn::Character(x) => x.compact_bytes(),
            _ => self.held_bytes(),
        }
    }

    /// The cells in a storage of their own, with the levels, their order, or
    /// the zone of the column, or the refusal of their memory, which `budget`
    /// admits. The storage that the column shares is freed once no other
    /// column shares it. A column whose storage holds its cells alone, without
    /// spare capacity, is shared.
    pub fn to_compact(&self, budget: &Budget<'_>) -> Result<OwnedColumn, MemoryRefusal> {
        let bytes = self.compact_bytes();
        if self.allocated_bytes() == bytes {
            return Ok(self.clone());
        }
        budget.admit(COPY, bytes)?;
        self.compacted()
    }

    /// The cells in a storage of their own, whose memory a budget has admitted.
    fn compacted(&self) -> Result<OwnedColumn, MemoryRefusal> {
        Ok(match self {
            OwnedColumn::Logical(x) => {
                OwnedColumn::Logical(LogicalColumn::of_kernel(copy(x.cells())?))
            }
            OwnedColumn::Integer(x) => OwnedColumn::Integer(copy(x)?),
            OwnedColumn::Double(x) => OwnedColumn::Double(copy(x)?),
            OwnedColumn::Character(x) => OwnedColumn::Character(x.compacted(COPY)?),
            OwnedColumn::Date(x) => OwnedColumn::Date(copy(x)?),
            OwnedColumn::DateTime(x) => {
                let zone = x.zone_shared().cloned();
                OwnedColumn::DateTime(DateTimeColumn::of_kernel(copy(x.cells())?, zone))
            }
            OwnedColumn::CivilDatetime(x) => OwnedColumn::CivilDatetime(copy(x)?),
            OwnedColumn::Factor(x) => {
                let (codes, levels) = (copy(x.codes())?, x.levels().clone());
                OwnedColumn::Factor(FactorColumn::of_kernel(codes, levels, x.is_ordered()))
            }
        })
    }
}

impl Table {
    /// The table with each column in a storage of its own
    /// ([`OwnedColumn::to_compact()`]), or the refusal of their memory, which
    /// `budget` admits for all of them before the first is copied.
    pub fn to_compact(&self, budget: &Budget<'_>) -> Result<Table, MemoryRefusal> {
        self.with_copies(|c| c.allocated_bytes() != c.compact_bytes(), budget)
    }

    /// The rows at the positions `range`, with the type and the metadata of the
    /// table, as a user keeps them: the function that a host calls for a slice
    /// of rows. Each column shares its cells where they are half of its storage
    /// or more, and copies them where they are less, so that a few rows of a
    /// large table do not keep it in memory; or the refusal of the memory of the
    /// copies, which `budget` admits together. [`Table::slice()`] shares at
    /// any size, for rows that a caller reads and drops.
    ///
    /// # Panics
    ///
    /// Panics where `range` ends before its start or beyond the rows.
    pub fn take_range(
        &self,
        range: Range<usize>,
        budget: &Budget<'_>,
    ) -> Result<Table, MemoryRefusal> {
        // A column of no cells shares no storage.
        let small = |c: &OwnedColumn| {
            !c.is_empty() && c.allocated_bytes() > c.held_bytes().saturating_mul(SHARED)
        };
        self.slice(range).with_copies(small, budget)
    }

    /// The table with a copy of each column for which `copied` holds, admitted
    /// by `budget` together before the first is made.
    fn with_copies(
        &self,
        copied: impl Fn(&OwnedColumn) -> bool,
        budget: &Budget<'_>,
    ) -> Result<Table, MemoryRefusal> {
        let copied: Vec<bool> = self.columns().iter().map(copied).collect();
        let columns = || self.columns().iter().zip(&copied);
        let copies = columns().filter(|(_, copied)| **copied);
        budget.admit(COPY, copies.map(|(c, _)| c.compact_bytes()).sum())?;
        let columns = columns().map(|(c, &copied)| match copied {
            true => c.compacted(),
            false => Ok(c.clone()),
        });
        let columns = columns.collect::<Result<_, _>>()?;
        Ok(self.with_rows(self.rows(), columns, Distinct::RowsOnce))
    }
}
