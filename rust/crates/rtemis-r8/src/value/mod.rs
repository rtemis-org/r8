//! The values of structs and enums that the core holds in its own memory.
//!
//! - [`OwnedValue`]: a value of a struct or an enum, which never changes. It is made by
//!   [`OwnedValue::construct()`] from the cells of its fields, or from another value by
//!   [`OwnedValue::with_fields()`], and checked whole each time;
//! - [`Cell`]: the value of a field, in the one form in which the core stores each type.
//!   [`Cell::of()`] makes it of any host's value, and [`Cell::from_file()`] reads it from
//!   a `.r8d` file, and [`Cell::from_document()`] from a JSON document;
//! - [`OwnedList`], [`OwnedMap`], [`OwnedDense`], [`OwnedSparse`], and [`OwnedTree`]: the
//!   cells that hold others, each made by a constructor that checks its parts and the
//!   levels that they nest;
//! - [`OwnedFile`] and [`OwnedDirectory`]: the values of a file and of a directory, with
//!   the digests of their contents;
//! - [`equal_cells()`] and [`hash_cells()`]: the equality and the hash of the items of a
//!   vector that a host holds apart from its value;
//! - [`ValueType`]: the type of a value with its whole definition;
//! - [`workflow_run`]: the record of a workflow run, as structs of Rust and as values.
//!
//! A vector is a column of the core's tables ([`OwnedColumn`]), so a field becomes a
//! column, and back, without a copy. Every reader of the core reads a value through
//! [`OwnedView`], as it reads a table.
//!
//! [`OwnedColumn`]: crate::table::owned::OwnedColumn
//! [`OwnedView`]: crate::table::owned::OwnedView

mod alike;
mod cell;
mod document;
mod file;
mod of;
mod parts;
mod stored;
mod value_type;
mod whole;
pub mod workflow_run;

pub use crate::canonical::JsonContent;
pub use crate::file_value::{
    DirectoryEntry, DirectoryFault, FileContents, FileProblem, OwnedDirectory, OwnedFile,
    not_a_file,
};
pub use crate::ir::files::secondary_name;
pub use alike::{equal_cells, hash_cells, hash_column};
pub use cell::{Cell, Instant};
pub use parts::{OwnedDense, OwnedList, OwnedMap, OwnedSparse, OwnedTree, check_length};
pub use value_type::{ValueType, Within};
pub use whole::{OwnedValue, Reached, Refused};

#[cfg(test)]
mod tests;
