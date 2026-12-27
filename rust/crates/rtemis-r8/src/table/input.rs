//! A table as an operation reads it to compose its result's types and facts:
//! its type, its metadata, and the names of its columns. A join reads two
//! ([`super::join`]), and a reshape one ([`super::reshape`]).

use std::borrow::Cow;

use crate::access::ColumnFacts;
use crate::ir::{ColumnDef, FieldType, TableDef};
use crate::metadata::{TableMetadata, declared_facts};
use crate::name_index::{NameIndex, find_at};
use crate::table::extract::unique_columns;

/// A table of an operation, as its result reads it.
pub(crate) struct Input<'t> {
    /// The table's type.
    pub def: &'t TableDef,
    /// The table's metadata.
    pub meta: &'t TableMetadata,
    /// The names of its columns, in order.
    pub names: &'t [Cow<'t, str>],
    /// The positions of the names of the declared columns.
    declared: NameIndex,
}

impl<'t> Input<'t> {
    /// The table of the type `def`, the metadata `meta`, and the columns
    /// `names`.
    pub fn new(def: &'t TableDef, meta: &'t TableMetadata, names: &'t [Cow<'t, str>]) -> Self {
        Input {
            def,
            meta,
            names,
            declared: NameIndex::new(def.columns.len()),
        }
    }

    /// The declaration of the column `name` in the table's type.
    pub fn declared(&self, name: &str) -> Option<&ColumnDef> {
        let at = self
            .declared
            .find(name, |j| self.def.columns[j].name.as_str())
            .first()?;
        Some(&self.def.columns[at])
    }

    /// The positions, in order, of the unique columns of the table
    /// ([`unique_columns()`]).
    pub fn unique(&self) -> Vec<usize> {
        let index = NameIndex::new(self.names.len());
        unique_columns(self.def, self.meta, |j, name| {
            find_at(&index, j, name, |i| self.names.get(i).map_or("", |n| &**n))
        })
    }

    /// Whether column `i`, of the name `name`, is unique, where `names` may be empty.
    pub fn is_unique(&self, i: usize, name: &str) -> bool {
        (self.declared(name)).map_or_else(|| self.meta.is_unique(i), |c| c.unique)
    }

    /// The type that column `i` stores in a raven, `None` for the default of
    /// its kind, and its facts: the declared type and the unit and the
    /// description of a declared column, and the stored type and the facts of
    /// another.
    pub fn column(&self, i: usize) -> (Option<FieldType>, ColumnFacts) {
        self.column_named(i, &self.names[i])
    }

    /// The type and the facts of column `i`, as [`Input::column()`] gives
    /// them, where the caller gives its name `name`, so that `names` may be
    /// empty.
    pub fn column_named(&self, i: usize, name: &str) -> (Option<FieldType>, ColumnFacts) {
        // The declared columns lead the columns of a value of their type.
        let declared = match self.def.columns.get(i) {
            Some(c) if c.name.as_str() == name => Some(c),
            _ => self.declared(name),
        };
        match declared {
            Some(c) => (Some(c.ty.clone()), declared_facts(c)),
            None => (
                self.meta.stored_type(i).cloned(),
                self.meta.facts(i).cloned().unwrap_or_default(),
            ),
        }
    }
}
