//! A table as an operation reads it to compose its result's types and facts:
//! its type, its metadata, and the names of its columns. A join reads two
//! ([`super::join`]), and a reshape one ([`super::reshape`]).

use crate::access::ColumnFacts;
use crate::ir::{ColumnDef, FieldType, TableDef};
use crate::metadata::{TableMetadata, declared_facts};

/// A table of an operation, as its result reads it.
pub(crate) struct Input<'t> {
    /// The table's type.
    pub def: &'t TableDef,
    /// The table's metadata.
    pub meta: &'t TableMetadata,
    /// The names of its columns, in order.
    pub names: &'t [String],
}

impl Input<'_> {
    /// The declaration of the column `name` in the table's type.
    pub fn declared(&self, name: &str) -> Option<&ColumnDef> {
        self.def.columns.iter().find(|c| c.name.as_str() == name)
    }

    /// The type that column `i` stores in a raven, `None` for the default of
    /// its kind, and its facts: the declared type and the unit and the
    /// description of a declared column, and the stored type and the facts of
    /// another.
    pub fn column(&self, i: usize) -> (Option<FieldType>, ColumnFacts) {
        match self.declared(&self.names[i]) {
            Some(c) => (Some(c.ty.clone()), declared_facts(c)),
            None => (
                self.meta.stored_type(i).cloned(),
                self.meta.facts(i).cloned().unwrap_or_default(),
            ),
        }
    }
}
