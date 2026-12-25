//! The tables and the columns that the core holds in its own memory.
//!
//! - [`OwnedTable`]: a table, its columns with their names ([`ColumnNames`]) and
//!   its metadata;
//! - its operations: [`OwnedTable::take()`], [`OwnedTable::filter()`],
//!   [`OwnedTable::select()`], [`OwnedTable::drop()`], [`OwnedTable::sort()`],
//!   [`OwnedTable::bind()`], [`OwnedTable::assign()`], [`OwnedTable::write_cells()`],
//!   [`OwnedTable::rename()`], [`OwnedTable::convert()`], [`OwnedTable::join()`],
//!   [`OwnedTable::pivot()`], [`OwnedTable::unpivot()`], and
//!   [`OwnedTable::summarize()`] each give a table and the [`Notes`] of its
//!   messages, under the [`Settings`] of a call that reads any. Each reads the [`TableType`] that the table holds, and
//!   [`OwnedTable::with_registered_type()`] gives a table the registered one;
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
#[cfg(test)]
mod type_tests;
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
pub use view::OwnedView;

pub use crate::table_type::{Redeclared, TableType};
