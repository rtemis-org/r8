//! A column under construction.

use std::sync::Arc;

use super::{
    ArcSlice, DateTimeColumn, Error, FactorColumn, LogicalColumn, OwnedColumn, TableError,
    TextBuilder,
};
use crate::abi::NA_DOUBLE_BITS;
use crate::memory::{MemoryRefusal, try_with_capacity};
use crate::metadata::ColumnKind;

/// The cells of a column under construction, one variant for each kind, in the
/// storage of [`OwnedColumn`]. A reader adds the cells to the vector of the
/// variant, and [`ColumnBuilder::finish()`] checks them and shares the vector.
#[derive(Debug)]
pub enum ColumnBuilder {
    /// 0, 1, or `i32::MIN`.
    Logical(Vec<i32>),
    /// Integers, or `i32::MIN`.
    Integer(Vec<i32>),
    /// Doubles.
    Double(Vec<f64>),
    /// Texts.
    Character(TextBuilder),
    /// Days, or `i32::MIN`.
    Date(Vec<i32>),
    /// Microseconds, or `i64::MIN`, and their zone, unset at first.
    DateTime {
        /// The cells.
        cells: Vec<i64>,
        /// The zone, `None` for an unset zone.
        zone: Option<Arc<str>>,
    },
    /// Microseconds of a civil reading, or `i64::MIN`.
    CivilDatetime(Vec<i64>),
    /// The codes of a factor, or `i32::MIN`; its levels, none at first; and
    /// whether it is ordered, as the kind of the column states.
    Factor {
        /// The codes.
        codes: Vec<i32>,
        /// The levels.
        levels: Arc<[Box<str>]>,
        /// Whether the factor is ordered.
        ordered: bool,
    },
}

impl ColumnBuilder {
    /// No cell of the kind `kind`, with room for `rows` cells, reserved by
    /// `try_reserve_exact()`: the refusal [`MemoryRefusal::Failed`] of `part`
    /// where the allocator refuses.
    pub fn with_capacity(
        kind: ColumnKind,
        rows: usize,
        part: &'static str,
    ) -> Result<ColumnBuilder, MemoryRefusal> {
        Ok(match kind {
            ColumnKind::Logical => ColumnBuilder::Logical(try_with_capacity(rows, part)?),
            ColumnKind::Integer => ColumnBuilder::Integer(try_with_capacity(rows, part)?),
            ColumnKind::Double => ColumnBuilder::Double(try_with_capacity(rows, part)?),
            ColumnKind::Character => {
                ColumnBuilder::Character(TextBuilder::with_capacity(rows, part)?)
            }
            ColumnKind::Date => ColumnBuilder::Date(try_with_capacity(rows, part)?),
            ColumnKind::DateTime => ColumnBuilder::DateTime {
                cells: try_with_capacity(rows, part)?,
                zone: None,
            },
            ColumnKind::CivilDatetime => {
                ColumnBuilder::CivilDatetime(try_with_capacity(rows, part)?)
            }
            ColumnKind::Factor { ordered } => ColumnBuilder::Factor {
                codes: try_with_capacity(rows, part)?,
                levels: Arc::default(),
                ordered,
            },
        })
    }

    /// Adds a missing cell.
    #[inline]
    pub fn push_missing(&mut self) {
        match self {
            ColumnBuilder::Logical(x)
            | ColumnBuilder::Integer(x)
            | ColumnBuilder::Date(x)
            | ColumnBuilder::Factor { codes: x, .. } => x.push(i32::MIN),
            ColumnBuilder::Double(x) => x.push(f64::from_bits(NA_DOUBLE_BITS)),
            ColumnBuilder::Character(x) => x.push_missing(),
            ColumnBuilder::DateTime { cells: x, .. } | ColumnBuilder::CivilDatetime(x) => {
                x.push(i64::MIN);
            }
        }
    }

    /// The number of cells.
    pub fn len(&self) -> usize {
        match self {
            ColumnBuilder::Logical(x)
            | ColumnBuilder::Integer(x)
            | ColumnBuilder::Date(x)
            | ColumnBuilder::Factor { codes: x, .. } => x.len(),
            ColumnBuilder::Double(x) => x.len(),
            ColumnBuilder::Character(x) => x.len(),
            ColumnBuilder::DateTime { cells: x, .. } | ColumnBuilder::CivilDatetime(x) => x.len(),
        }
    }

    /// Whether there is no cell.
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// The column of the cells, without a copy, or what is wrong with them, as
    /// [`LogicalColumn::new()`], [`DateTimeColumn::new()`], and
    /// [`FactorColumn::new()`] state it (`value_problems_argument`), or the refusal
    /// of the memory of its texts ([`TextBuilder::finish()`]).
    pub fn finish(self) -> Result<OwnedColumn, Error> {
        let parts = TableError::Parts;
        Ok(match self {
            ColumnBuilder::Logical(x) => {
                OwnedColumn::Logical(LogicalColumn::new(x.into()).map_err(parts)?)
            }
            ColumnBuilder::Integer(x) => OwnedColumn::Integer(x.into()),
            ColumnBuilder::Double(x) => OwnedColumn::Double(x.into()),
            ColumnBuilder::Character(x) => OwnedColumn::Character(x.finish()?),
            ColumnBuilder::Date(x) => OwnedColumn::Date(x.into()),
            ColumnBuilder::DateTime { cells, zone } => OwnedColumn::DateTime(
                DateTimeColumn::new(ArcSlice::from(cells), zone).map_err(parts)?,
            ),
            ColumnBuilder::CivilDatetime(x) => OwnedColumn::CivilDatetime(x.into()),
            ColumnBuilder::Factor {
                codes,
                levels,
                ordered,
            } => OwnedColumn::Factor(
                FactorColumn::new(codes.into(), levels, ordered).map_err(parts)?,
            ),
        })
    }
}
