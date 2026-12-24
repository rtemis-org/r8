//! A column and a table whose storage holds their own cells alone.

use super::{ArcSlice, DateTimeColumn, FactorColumn, LogicalColumn, OwnedColumn, OwnedTable};
use crate::memory::{Budget, MemoryRefusal};

/// The part of a call's memory that the copied cells take.
const COPY: &str = "the copy of the rows";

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

impl OwnedTable {
    /// The table with each column in a storage of its own
    /// ([`OwnedColumn::to_compact()`]), or the refusal of their memory, which
    /// `budget` admits for all of them before the first is copied.
    pub fn to_compact(&self, budget: &Budget<'_>) -> Result<OwnedTable, MemoryRefusal> {
        // The bytes of the copy of each column, `None` for a column to share.
        let bytes = |c: &OwnedColumn| {
            let bytes = c.compact_bytes();
            (c.allocated_bytes() != bytes).then_some(bytes)
        };
        let copies: Vec<Option<u64>> = self.columns().iter().map(bytes).collect();
        budget.admit(COPY, copies.iter().flatten().sum())?;
        let columns = self.columns().iter().zip(copies);
        let columns = columns.map(|(c, copied)| match copied {
            Some(_) => c.compacted(),
            None => Ok(c.clone()),
        });
        Ok(self.with_rows(self.rows(), columns.collect::<Result<_, _>>()?))
    }
}
