//! The columns that the core holds in its own memory.
//!
//! - [`OwnedColumn`]: a column of any kind, which [`ColumnBuilder`] makes cell
//!   by cell;
//! - [`ArcSlice`]: a range of the cells of a vector that several columns share,
//!   which no code writes;
//! - [`TextColumn`]: the texts of a column, which [`TextBuilder`] makes.

mod arc_slice;
mod builder;
mod column;
mod text;

pub use arc_slice::ArcSlice;
pub use builder::ColumnBuilder;
pub use column::{DateTimeColumn, FactorColumn, LogicalColumn, OwnedColumn};
pub use text::{TextBuilder, TextColumn};
