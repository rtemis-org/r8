//! The table types of the declarations: the lookup of one by its name, and the
//! registration of a type, each with the one [`Error`] of a table's operations.

use super::{Error, TableError};
use crate::compiled::Snapshot;
use crate::ir::TypeDef;
use crate::name::{Name, QualifiedName};
use crate::registry::{Outcome, Registry};
use crate::table_type::TableType;

impl Snapshot {
    /// `name -> table type`: the table type `name` as the declarations hold it, or
    /// the refusal of a name that no type has (`unknown_type`), which names the
    /// nearest table type, or that a type of another kind has
    /// (`value_problems_argument`).
    pub fn table_type(&self, name: &QualifiedName) -> Result<TableType, Error> {
        self.find_table_type(name)
            .ok_or_else(|| TableError::not_table_type(name, self))
    }
}

impl Registry {
    /// `name -> table type`: the registered table type `name`
    /// ([`Snapshot::table_type()`]), or the refusal of a name that no table type has.
    pub fn table_type(&self, name: &QualifiedName) -> Result<TableType, Error> {
        self.snapshot().table_type(name)
    }

    /// `(namespace, declaration) -> outcome`: checks the type declaration `def` in
    /// the namespace `ns` and registers it. The outcome holds no problem: a
    /// declaration with problems is the error `declaration_failed`, or the code of
    /// the argument that it refuses, and leaves the registry unchanged.
    pub fn declare_type(&self, ns: &Name, def: TypeDef) -> Result<Outcome, Error> {
        let outcome = self.type_outcome(ns, def);
        match outcome.map_err(TableError::Registry)? {
            made if made.refused.is_none() => Ok(made),
            refused => Err(TableError::Declaration(Box::new(refused)).into()),
        }
    }
}
