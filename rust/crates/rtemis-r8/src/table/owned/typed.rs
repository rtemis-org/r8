//! A table with the registered declaration of its type.

use super::table::{Of, raven};
use super::{OwnedColumn, OwnedTable, TableError};
use crate::compiled::Snapshot;
use crate::ir::{TableDef, TypeDef};
use crate::problem::Syntax;
use crate::rules::TypeLookup;
use crate::validate::ValueError;

/// A table and the declaration of its type in `docs`, under which the table was
/// made or whose differences keep every value: what an operation reads, made for
/// each call.
#[derive(Debug, Clone, Copy)]
pub struct TypedTable<'a> {
    pub(super) table: &'a OwnedTable,
    pub(super) def: &'a TableDef,
    pub(super) docs: &'a Snapshot,
}

impl<'a> TypedTable<'a> {
    /// `(table, declarations) -> typed table`: `table` with the declaration of
    /// its type in `docs`.
    ///
    /// The refusals: a table that names no type ([`TableError::Parts`]); a type
    /// that `docs` does not hold as a table type (`unknown_type`); and a table
    /// made under another declaration than that of `docs`
    /// ([`TableError::Other`]), whose types are written in the notation of `s`.
    /// A raven, `R8::Raven`, is found by its name alone, since its declaration
    /// is R8's own and states no column.
    pub fn new(
        table: &'a OwnedTable,
        docs: &'a Snapshot,
        s: &dyn Syntax,
    ) -> Result<TypedTable<'a>, TableError> {
        let name = match table.of() {
            None => return Err(TableError::Parts("the table names no type".into())),
            Some(Of::Raven) => raven(),
            // `MadeUnder::other()` finds no difference where `docs` holds no
            // such type, so the search below refuses that type.
            Some(Of::Declared(made)) => match made.other(docs, s) {
                Some(other) => return Err(TableError::Other(Box::new(other))),
                None => made.name(),
            },
        };
        match docs.find(name) {
            Some(TypeDef::Table(def)) => Ok(TypedTable { table, def, docs }),
            _ => Err(ValueError::unknown_type(String::new(), name).into()),
        }
    }

    /// The table.
    pub fn table(&self) -> &'a OwnedTable {
        self.table
    }

    /// The declaration of its type.
    pub fn def(&self) -> &'a TableDef {
        self.def
    }

    /// The declarations that hold it.
    pub fn declarations(&self) -> &'a Snapshot {
        self.docs
    }

    /// The type of the table as `docs` holds it, which the results of its type
    /// name.
    pub(super) fn of(&self) -> Of {
        let name = self.table.type_name().expect("the type of a typed table");
        Of::registered(name, self.docs).expect("the type of a typed table")
    }

    /// Whether the type marks a column `sensitive`, so that no message shows a cell
    /// computed from the table.
    pub(super) fn has_sensitive(&self) -> bool {
        self.def.columns.iter().any(|c| c.sensitive)
    }

    /// [`OwnedTable::with_rows()`] of the type as `docs` holds it.
    pub(super) fn with_rows(&self, rows: usize, columns: Vec<OwnedColumn>) -> OwnedTable {
        self.table.with_rows(rows, columns).with_type(self.of())
    }
}

#[cfg(test)]
mod tests;
