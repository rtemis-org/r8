//! Subset assignment of a table: the decisions of a call that writes columns
//! or cells of a table value and returns a new value.
//!
//! - [`cells`]: the storage in which the cells that `x[i, j] <- value` writes
//!   enter each column.
//!
//! spec: R8/class-system#writes

pub mod cells;
