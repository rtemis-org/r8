//! The update of a table of the core to another declaration of its type.

use super::{Error, Notes, Settings, Table, TableError};
use crate::problem::Neutral;
use crate::table_type::{Redeclared, TableType};
use crate::update::{Effect, Updated};
use crate::validate::Options;

/// The qualified name of the function of an update.
pub(super) const FUNCTION: &str = "R8::update";

impl Table {
    /// `(table, type) -> (table, notes)`: the table under the declaration `to` of its
    /// type, for a table made before the type was declared again. The table is
    /// returned with that declaration where the two differ in nothing that a value
    /// holds.
    ///
    /// Every declared column is stored as `to` declares it, a factor's cells by their
    /// labels, and the bounds, the rules, and the other constraints that differ are
    /// checked. The notes hold what differs ([`Notes::updated`]), which a host states
    /// where its user asks for it, the changes of storage, and what the declaration
    /// replaces of a column that the table's declaration does not have.
    ///
    /// The refusals: a type of another name (`value_problems_argument`), whose
    /// conversion is [`Table::convert()`]; a declaration under which a column may
    /// mean something else, as in another unit, or that requires a column that the
    /// table lacks (`update_refused`); the problems of the columns and the rules
    /// (`value_problems`); and the memory of a column in a new storage.
    pub fn update(&self, to: &TableType, _settings: &Settings) -> Result<(Table, Notes), Error> {
        self.done(FUNCTION, self.updated(to))
    }

    /// The result of [`Table::update()`].
    fn updated(&self, to: &TableType) -> Result<(Table, Notes), TableError> {
        let (from, name) = (self.table_type(), self.type_name());
        if to.name() != name {
            return Err(TableError::NotItsType {
                own: name.clone(),
                given: to.name().clone(),
            });
        }
        let types = Redeclared::of_update(from, to);
        let found = types.difference(&Neutral);
        if !found.keeps_meaning() {
            return Err(TableError::NotUpdated(Box::new(types)));
        }
        if found.changes.iter().all(|c| c.effect == Effect::None) {
            return Ok((self.clone().with_type(to.clone()), Notes::default()));
        }
        let options = Options {
            earlier_levels: true,
            ..Options::default()
        };
        let (made, mut notes) = self.under(to, options)?;
        // What differs between the two declarations of a column is among `changes`.
        if let Some(replaced) = &mut notes.replaced {
            let own = |name: &str| from.def().columns.iter().any(|c| c.name.as_str() == name);
            replaced.columns.retain(|c| !own(&c.column));
            replaced.function = FUNCTION;
        }
        if let Some(dropped) = &mut notes.rules_dropped {
            dropped.function = FUNCTION.to_string();
        }
        notes.replaced.take_if(|r| r.is_empty());
        let mut updated = Updated::default();
        updated.add(&name.to_string(), &found.changes);
        notes.updated = Some(updated);
        Ok((made, notes))
    }
}

#[cfg(test)]
mod tests;
