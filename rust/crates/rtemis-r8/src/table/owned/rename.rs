//! The rename of the columns of a table of the core.

use std::borrow::Cow;

use super::results::{part_table, store_checked, table};
use super::{Error, Notes, OwnedView, Settings, Table, TableError};
use crate::diagnostic::tables::{IndexRefusal, Part as IndexPart};
use crate::diagnostic::{Object, Received};
use crate::index::positions_found;
use crate::name_index::NameIndex;
use crate::table::part::check_part;
use crate::table::rename::{RenameRefusal, rename};
use crate::validate::Options;

impl Table {
    /// `(table, names, names) -> (table, notes)`: the table with the columns `from`
    /// named `to`, a table of the same type that shares its columns, with their
    /// types and facts, and whose own rules read each column by its new name.
    ///
    /// A column that takes the name of a column that the type declares moves to its
    /// declared place, is checked once against its declaration and the type's rules
    /// that read it, and is stored as declared: integers as doubles, whole doubles as
    /// integers, texts as the levels of a factor, and missing logicals as missing
    /// cells. The notes hold those changes, and what its declaration replaces: its type, its
    /// facts, and its marks.
    ///
    /// The refusals: a name of `from` that is no column or repeats; the names of
    /// `to`, the rename of a declared column, and a column in another unit than the
    /// one whose name it takes; the problems of the columns that take a declared
    /// name (`value_problems`); and the memory of a column in a new storage.
    pub fn rename(
        &self,
        from: &[&str],
        to: &[&str],
        _settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.done("R8::rename", self.renamed(from, to))
    }

    /// The result of [`Table::rename()`].
    fn renamed(&self, from: &[&str], to: &[&str]) -> Result<(Table, Notes), TableError> {
        let (x, def) = (self, self.def());
        let names = x.names();
        let found: Vec<_> = from.iter().map(|n| Some(names.find(n))).collect();
        let at = positions_found(&found, names.len(), |k| from[k].to_string());
        let at = at.map_err(|fault| {
            TableError::Index(Box::new(IndexRefusal {
                argument: "from".to_string(),
                part: IndexPart::Column,
                count: names.len() as u64,
                fault,
                index: Received::elements(Object::Text, from.len() as u64),
                names: names.iter().map(str::to_string).collect(),
                one: false,
            }))
        })?;
        let new: Vec<Option<&str>> = to.iter().copied().map(Some).collect();
        let mut checked = None;
        let renamed = rename(
            def,
            x.type_name(),
            x.metadata(),
            &|n| names.find(n).first(),
            &|i| Cow::Borrowed(names.get(i)),
            &at,
            &new,
            |part, named| {
                let columns = part_table(part, x.rows(), |j| {
                    let i = part.columns[j];
                    (named[j], &x.columns()[i], x.metadata().stored_type(i))
                });
                match check_part(
                    OwnedView::new(&columns),
                    part,
                    def.open,
                    self.table_type(),
                    Options::default(),
                ) {
                    Ok(valid) => {
                        checked = Some(valid);
                        Vec::new()
                    }
                    Err(problems) => problems,
                }
            },
        )
        .map_err(|why| match why {
            RenameRefusal::Values(problems) => TableError::Invalid(problems),
            why => TableError::Rename(Box::new(why)),
        })?;
        let mut names: Vec<&str> = names.iter().collect();
        let mut columns = x.columns().to_vec();
        let mut notes = Notes {
            replaced: Some(renamed.replaced).filter(|r| !r.is_empty()),
            ..Notes::default()
        };
        for (&i, &name) in at.iter().zip(to) {
            names[i as usize] = name;
        }
        // The core checks a part wherever a column takes a declared name.
        if let Some(checked) = checked {
            let declared = NameIndex::new(def.columns.len());
            let own = |i: &u32| {
                let found = declared.find(names[*i as usize], |j| def.columns[j].name.as_str());
                Some((*i as usize, &def.columns[found.first()?]))
            };
            let taken: Vec<_> = at.iter().filter_map(own).collect();
            notes.changes = store_checked(&mut columns, &taken, checked)?;
        }
        if let Some(order) = &renamed.columns {
            columns = order.iter().map(|&i| columns[i].clone()).collect();
            names = order.iter().map(|&i| names[i]).collect();
        }
        let names = names.into_iter();
        let made = table(Some(self), x.rows(), names, columns, renamed.meta);
        Ok((made, notes))
    }
}

#[cfg(test)]
mod tests;
