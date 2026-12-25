//! The tables and the columns that the core holds in its own memory.
//!
//! - [`OwnedTable`]: a table, its columns with their names ([`ColumnNames`]) and
//!   its metadata;
//! - [`TypedTable`]: a table with the registered declaration of its type, which
//!   an operation reads: [`TypedTable::take()`], [`TypedTable::filter()`],
//!   [`TypedTable::select()`], [`TypedTable::drop()`], [`TypedTable::sort()`],
//!   [`TypedTable::bind()`], [`TypedTable::assign()`], [`TypedTable::write_cells()`],
//!   [`TypedTable::rename()`], [`TypedTable::convert()`], [`TypedTable::join()`],
//!   [`TypedTable::pivot()`], [`TypedTable::unpivot()`], and
//!   [`TypedTable::summarize()`] each give a table and
//!   the [`Notes`] of its messages, under the [`Settings`] of a call that reads
//!   any;
//! - [`OwnedTable::from_file()`]: the table of a `.r8d` file;
//! - [`OwnedColumn`]: a column of any kind, which [`ColumnBuilder`] makes cell
//!   by cell;
//! - [`ArcSlice`]: a range of the cells of a vector that several columns share,
//!   which no code writes;
//! - [`TextColumn`]: the texts of a column, which [`TextBuilder`] makes;
//! - [`OwnedView`]: the table as every reader of the core reads a host's value
//!   ([`crate::access::Access`]).

mod access;
mod arc_slice;
mod assign;
mod bind;
mod builder;
mod call;
mod cells;
mod column;
mod compact;
mod convert;
mod error;
mod extract;
mod file;
mod host;
mod join;
mod names;
mod pools;
mod records;
mod rename;
mod reshape;
mod results;
mod summarize;
mod table;
#[cfg(test)]
mod test_support;
mod text;
mod text_cells;
mod typed;
mod view;
mod write;

pub use arc_slice::ArcSlice;
pub use assign::{Assignment, Values};
pub use builder::ColumnBuilder;
pub use call::{Notes, Settings};
pub use column::{ArrayCells, DateTimeColumn, FactorColumn, LogicalColumn, OwnedColumn};
pub use error::TableError;
pub use names::ColumnNames;
pub use table::OwnedTable;
pub use text::{TextBuilder, TextColumn};
pub use typed::TypedTable;
pub use view::OwnedView;
