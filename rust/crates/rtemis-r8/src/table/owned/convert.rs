//! The conversion of a table of the core to a table type.

use super::results::{converted_as, part_table, store_checked};
use super::{Notes, OwnedTable, OwnedView, TableError, TypedTable};
use crate::access::column_type;
use crate::diagnostic::tables::Taking;
use crate::ir::TypeDef;
use crate::metadata::unit_at;
use crate::name::QualifiedName;
use crate::name_index::NameIndex;
use crate::rules::TypeLookup;
use crate::table::convert::convert;
use crate::table::part::{check_part, units_refusal};
use crate::validate::{Options, RuleCache, ValueError, check_table_access};

impl TypedTable<'_> {
    /// `(table, type) -> (table, notes)`: the table as a value of the table type
    /// `to`, whose declared columns lead, each stored as declared, and whose other
    /// columns and rules are those of the table. A column whose type follows from
    /// that of the table is shared; every other declared column is checked once,
    /// with the rules that read a column whose type changes.
    ///
    /// The notes hold the changes of storage, the rules of the table that read a
    /// column that it lacks, which the result leaves out, and what the declaration
    /// replaces in the table.
    ///
    /// The refusals: a type that the declarations do not hold as a table type
    /// (`unknown_type`), the problems of the columns and the rules, a required column
    /// that the table lacks, and one that a closed type does not admit among them
    /// ([`TableError::Invalid`]); a column in another unit than its declaration's
    /// ([`TableError::Refused`]); and the memory of a column in a new storage.
    pub fn convert(&self, to: &QualifiedName) -> Result<(OwnedTable, Notes), TableError> {
        let (x, from, docs) = (self.table, self.def, self.docs);
        let Some(TypeDef::Table(def)) = docs.find(to) else {
            return Err(ValueError::unknown_type(String::new(), to).into());
        };
        let (meta, names) = (x.metadata(), x.names().iter().collect::<Vec<&str>>());
        let index = NameIndex::new(from.columns.len());
        let declared = |i: usize| {
            let found = index.find(names[i], |j| from.columns[j].name.as_str());
            found.first().map(|j| &from.columns[j])
        };
        let unit = |i: usize| (names[i], unit_at(from, &index, meta, names[i], i));
        let taking = |i: usize| Taking::Converted {
            declared: declared(i).is_some(),
        };
        if let Some(r) = units_refusal((0..names.len()).map(unit), &def.columns, to, taking) {
            return Err(TableError::Refused(Box::new(r)));
        }
        let held = |i: usize| {
            let cells = OwnedView::of_column(&x.columns()[i]);
            column_type(meta, i, names[i], declared(i).map(|c| &c.ty), cells, cells).ok()
        };
        let c = convert(from, meta, &names, &held, def, &to.to_string());
        let Some(part) = &c.part else {
            // The check of the whole table lists the columns that it lacks and those
            // that the type does not admit, beside every other problem.
            let (names, columns) = (names.into_iter().collect(), x.columns().to_vec());
            let whole = OwnedTable::of_part(x.rows(), names, columns, c.meta);
            let found = check_table_access(
                OwnedView::new(&whole),
                &def.columns,
                def.open,
                &def.rules,
                docs,
                &mut RuleCache::new(),
                Options::default(),
            );
            return Err(TableError::Invalid(found.errors));
        };
        let columns = part_table(part, x.rows(), |j| {
            let i = part.columns[j];
            (names[i], &x.columns()[i], None)
        });
        // The part holds a column of another type of the table that a rule reads.
        let checked =
            check_part(OwnedView::new(&columns), part, true, docs).map_err(TableError::Invalid)?;
        let (made, changes) = converted_as(x, &c.meta, &c.cells, to, docs, |columns, taken| {
            store_checked(columns, taken, checked)
        })?;
        let notes = Notes {
            changes,
            rules_dropped: Some(c.dropped).filter(|r| !r.is_empty()),
            replaced: Some(c.replaced).filter(|r| !r.is_empty()),
            ..Notes::default()
        };
        Ok((made, notes))
    }
}

#[cfg(test)]
mod tests;
