//! The tables and the columns that the core holds in its own memory.
//!
//! - [`OwnedTable`]: a table, its columns with their names ([`ColumnNames`]) and
//!   its metadata;
//! - [`OwnedColumn`]: a column of any kind, which [`ColumnBuilder`] makes cell
//!   by cell;
//! - [`ArcSlice`]: a range of the cells of a vector that several columns share,
//!   which no code writes;
//! - [`TextColumn`]: the texts of a column, which [`TextBuilder`] makes;
//! - [`OwnedView`]: the table as every reader of the core reads a host's value
//!   ([`crate::access::Access`]).

mod arc_slice;
mod builder;
mod column;
mod names;
mod table;
mod text;
#[cfg_attr(
    not(test),
    expect(dead_code, reason = "the owned table's host of a gather reads it")
)]
mod text_cells;
mod view;

pub use arc_slice::ArcSlice;
pub use builder::ColumnBuilder;
pub use column::{DateTimeColumn, FactorColumn, LogicalColumn, OwnedColumn};
pub use names::ColumnNames;
pub use table::OwnedTable;
pub use text::{TextBuilder, TextColumn};
pub use view::OwnedView;
