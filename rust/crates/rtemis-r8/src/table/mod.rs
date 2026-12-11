//! Operations on tables that take no expression of the rule dialect.
//!
//! - [`keys`]: the key of each cell of a column, a number of 64 bits whose
//!   order is the order of a sort and whose equality is the equality of
//!   grouping, of the set functions, and of joins;
//! - [`sets`]: the distinct values of a vector, by the equality of [`keys`];
//! - [`sort`]: the order of a table's rows by key columns, the sort of
//!   `r8sort()`;
//! - [`join`]: the rows of two tables whose keys are equal, paired, the join
//!   of `r8join()`;
//! - [`reshape`]: a table between its wide and its long form, the unpivot of
//!   `r8unpivot()`;
//! - [`changes`]: what a call does to the columns of its table, for the dry
//!   run of a call whose result's columns each come from a column of the
//!   table or are new;
//! - [`convert`]: the conversion of a table value to a declared table type, the
//!   conversion of `r8convert()`;
//! - [`part`]: what a call checks of the columns that it changes, beside their
//!   cells: their units against their declarations, and the places of the rules
//!   that read them;
//! - [`facts`]: the units, the descriptions, and the `of` that a call states of
//!   the columns of a table, and the facts of the columns of its result;
//! - [`list`]: the shape of a list given as the columns of a table, the input
//!   of `r8convert(x, Raven)` of a named list, R8's impl of `From` of a list
//!   for `R8::Raven`.
//!
//! The rest of the crate and `rtemis-r8-io` import [`keys`] and [`sets`]. Every
//! other module of `table` imports the rest of the crate, and no module of the
//! crate outside `src/table/` imports it, so that the module tree moves to a
//! crate of its own by a move of files; the test `tests/table_layer.rs` checks
//! the imports.
//!
//! spec: R8/raven#operations

pub mod changes;
pub mod convert;
pub mod facts;
mod input;
pub mod join;
pub mod keys;
pub mod list;
pub mod part;
pub mod reshape;
pub mod sets;
pub mod sort;
