//! A table of the core as one value: its equality, its content hash, and its file.

use std::path::Path;

use super::error::TableError;
use super::{Error, OwnedView, Settings, Table, Worded};
use crate::compiled::Snapshot;
use crate::emit::Sensitive;
use crate::equal::{equal_access, equal_access_but_reasons};
use crate::hash::{HashOptions, SensitiveMode, content_hash};
use crate::problem::Syntax;
use crate::r8d::{self, FileRefused, R8dError};
use crate::update::OtherDeclaration;

/// Two tables are equal where they are of one type, declared alike, and hold equal
/// cells, facts, and rules, as every host compares two values: a missing cell equals a
/// missing cell, a `NaN` a `NaN`, and `-0.0` `0.0`. Two equal tables have one
/// [`Table::content_hash()`].
impl PartialEq for Table {
    fn eq(&self, other: &Table) -> bool {
        let (ty, [a, b]) = (self.table_type(), [self, other].map(OwnedView::new));
        self.has_type_of(other) && equal_access(ty.name(), a, b, ty)
    }
}

impl Table {
    fn has_type_of(&self, other: &Table) -> bool {
        let (ty, of) = (self.table_type(), other.table_type());
        ty.name() == of.name() && ty.hash() == of.hash()
    }

    /// Whether the tables are equal where two missing cells are equal whatever their
    /// reasons ([`equal_access_but_reasons()`]), so that a `NaN` equals a missing cell.
    /// Two such tables can have two content hashes.
    pub fn equal_but_reasons(&self, other: &Table) -> bool {
        let (ty, [a, b]) = (self.table_type(), [self, other].map(OwnedView::new));
        self.has_type_of(other) && equal_access_but_reasons(ty.name(), a, b, ty)
    }

    /// `(table, sensitive, settings) -> hash`: the content hash of the table, `sha256:<hex>`, by
    /// its type, its cells, its facts, and its rules, which every host gives an equal
    /// value ([`content_hash()`]). It reads the threads of `settings`.
    /// The hash of a table with a sensitive column is refused, with the columns' names,
    /// unless `sensitive` includes them.
    pub fn content_hash(
        &self,
        sensitive: SensitiveMode,
        settings: &Settings,
    ) -> Result<String, Sensitive> {
        let ty = self.table_type();
        let options = HashOptions {
            threads: settings.threads,
            declaration_hash: Some(&|_| ty.hash()),
            sensitive,
            ..HashOptions::default()
        };
        content_hash(OwnedView::new(self), ty.name(), ty, &options)
    }

    /// `(table, path, overwrite) -> size`: writes the table with its type as the
    /// `.r8d` file `path`, which [`Table::from_file()`] and every host read, and gives
    /// the size of the file in bytes. The new file takes the place of `path` once it is
    /// whole, so a write that fails leaves `path` as it was.
    ///
    /// The refusals: a `path` that names a table file, such as `labs.csv`
    /// (`r8d_table_file`), or a page, such as `labs.html` (`r8d_page`), a file at `path` without `overwrite` (`file_exists`), a write that
    /// the file system refuses (`file_not_written`), a cell that the file cannot
    /// hold, such as a text with a NUL character, and the memory that the allocator refuses
    /// (`table_memory`).
    pub fn write_file(&self, path: &Path, overwrite: bool) -> Result<u64, Error> {
        let ty = self.table_type();
        r8d::write_file(path, OwnedView::new(self), ty.name(), ty, overwrite).map_err(|e| match e {
            R8dError::Memory(refused) => TableError::Memory(refused).of_call("R8::write", self),
            e => Error::not_written(e, path),
        })
    }
}

impl Table {
    /// `(table, declarations, syntax) -> lines`: the line on the table's type where `docs`
    /// declares it otherwise, or not at all, as the message of a read states it. A raven
    /// has none.
    pub fn declaration_lines(&self, docs: &Snapshot, s: &dyn Syntax) -> Vec<String> {
        let (ty, name) = (self.table_type(), self.type_name());
        if ty.is_raven() {
            return Vec::new();
        }
        let Some(registered) = docs.find_table_type(name) else {
            return vec![r8d::unregistered_line(name)];
        };
        let (hash, made) = (registered.hash(), || Some(ty));
        let other = OtherDeclaration::of(name, &[], ty.hash(), made, docs, hash, s);
        let line = |other: OtherDeclaration| format!("The table was {}.", other.what());
        other.map(line).into_iter().collect()
    }
}

impl Error {
    /// The refusal `error` of the write of the `.r8d` file `path`.
    pub fn not_written(error: R8dError, path: &Path) -> Error {
        let file = format!("`{}`", path.display());
        let word = Worded::new(move |s| {
            let (error, file) = (&error, file.clone());
            FileRefused {
                error,
                file,
                descriptor: false,
            }
            .record(s)
        });
        word.error("R8::write")
    }
}

#[cfg(test)]
mod tests;
