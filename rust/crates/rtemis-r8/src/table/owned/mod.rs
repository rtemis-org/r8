//! The tables and the columns that the core holds in its own memory.
//!
//! - [`Table`]: a table, its columns with their names ([`ColumnNames`]) and
//!   its metadata;
//! - its operations: [`Table::take()`], [`Table::filter()`],
//!   [`Table::select()`], [`Table::drop()`], [`Table::sort()`],
//!   [`Table::bind()`], [`Table::assign()`], [`Table::write_cells()`],
//!   [`Table::rename()`], [`Table::convert()`], [`Table::join()`],
//!   [`Table::pivot()`], [`Table::unpivot()`], and
//!   [`Table::summarize()`] each give a table and the [`Notes`] of its
//!   messages, under the [`Settings`] of a call that reads any. Each reads the [`TableType`] that the table holds, and
//!   [`Table::with_registered_type()`] gives a table the registered one;
//! - [`Table::from_file()`]: the table of a `.r8d` file, which
//!   [`Table::write_file()`] writes, and [`Table::from_descriptor()`]: that of a
//!   table file with a descriptor;
//! - `==` and [`Table::content_hash()`]: tables compared as values;
//! - [`OwnedColumn`]: a column of any kind, which [`ColumnBuilder`] makes cell
//!   by cell;
//! - [`ArcSlice`]: a range of the cells of a vector that several columns share,
//!   which no code writes;
//! - [`ArrowBuffers`]: the cells of a column in the layout of Apache Arrow;
//! - [`TextColumn`]: the texts of a column, which [`TextBuilder`] makes;
//! - [`OwnedView`]: the table as every reader of the core reads a host's value
//!   ([`crate::access::Access`]).

mod access;
mod arc_slice;
mod arrays;
mod arrow;
#[cfg(test)]
mod assertion_tests;
mod assign;
mod bind;
mod builder;
mod call;
mod cells;
mod chart;
#[cfg(test)]
mod chart_tests;
mod column;
mod compact;
mod convert;
mod correlation;
mod declared;
mod distribution;
mod error;
mod extract;
mod extremes;
mod file;
mod host;
mod join;
mod levels;
mod map;
#[cfg(test)]
mod memory_tests;
mod names;
mod nan_results;
mod nan_to_missing;
mod omit_missing;
#[cfg(test)]
mod omit_missing_tests;
mod page;
#[cfg(test)]
mod plot_tests;
mod pools;
mod records;
mod rename;
mod reshape;
mod results;
mod sample;
#[cfg(test)]
mod sensitive_tests;
mod summarize;
mod table;
#[cfg(test)]
mod test_support;
mod text;
mod text_cells;
#[cfg(test)]
mod type_tests;
#[cfg(test)]
mod unique_tests;
mod update;
mod value;
mod view;
mod worded;
mod write;

pub use arc_slice::ArcSlice;
pub use arrays::ArrayValue;
pub use arrow::{ArrowBuffers, ArrowValues, GivenBuffers, GivenValues};
pub use assign::{Assignment, ConvertedCells, Values};
pub use builder::ColumnBuilder;
pub use call::{Notes, Settings};
pub use column::{ArrayCells, DateTimeColumn, FactorColumn, LogicalColumn, OwnedColumn};
pub use convert::ConvertOptions;
pub use error::Error;
#[doc(hidden)]
pub use error::TableError;
pub use file::DescribedPart;
pub(crate) use file::file_column;
pub use names::ColumnNames;
pub use page::{Cells, PageColumn, PageOptions, TablePage};
pub use sample::SampleGroups;
pub use table::Table;
pub use text::{TextBuilder, TextColumn};
pub use view::{NamedViews, OwnedView};
#[doc(hidden)]
pub use worded::Worded;

pub use crate::table::distribution::{
    Bin, Classes, ColumnDistribution, Distribution, Distributions, Edge, Group, MissingAmong,
    NoDistribution,
};
pub use crate::table::reshape::Aggregate;
pub use crate::table_type::{Redeclared, TableType};
