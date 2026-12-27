//! The conversion of a table of the core to a table type.

use super::results::{converted_as, part_table, store_checked};
use super::{Error, Notes, OwnedView, Settings, Table, TableError};
use crate::access::column_type;
use crate::access::is_sensitive;
use crate::diagnostic::tables::Taking;
use crate::metadata::unit_at;
use crate::name_index::NameIndex;
use crate::table::convert::convert;
use crate::table::part::{check_part, sensitive_refusal, units_refusal};
use crate::table_type::{Beside, TableType};
use crate::validate::{Options, RuleCache, check_table_access};

/// What a conversion to a table type may change in the cells beside their storage,
/// each refused by default.
///
/// ```
/// use rtemis_r8::table::owned::ConvertOptions;
///
/// let options = ConvertOptions::default().with_reorder_levels(true);
/// assert!(options.reorder_levels && !options.convert_zones);
/// ```
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct ConvertOptions {
    /// Reorders the levels of a factor that holds the declared levels in another
    /// order (`levels_reordered`), each cell keeping its label; refused otherwise
    /// (`levels_order`).
    pub reorder_levels: bool,
    /// Gives date-times in another zone, or in none, the declared zone at the same
    /// instants (`zone_converted`); refused otherwise (`zone_mismatch`).
    pub convert_zones: bool,
}

impl ConvertOptions {
    /// The options with `reorder_levels`.
    pub fn with_reorder_levels(self, reorder_levels: bool) -> ConvertOptions {
        ConvertOptions {
            reorder_levels,
            ..self
        }
    }

    /// The options with `convert_zones`.
    pub fn with_convert_zones(self, convert_zones: bool) -> ConvertOptions {
        ConvertOptions {
            convert_zones,
            ..self
        }
    }

    /// The options of the check.
    pub fn of_check(self) -> Options {
        Options {
            reorder_levels: self.reorder_levels,
            convert_zones: self.convert_zones,
            ..Options::default()
        }
    }
}

impl Table {
    /// `(table, type, options) -> (table, notes)`: the table as a value of the table type
    /// `to`, whose declared columns lead, each stored as declared, and whose other
    /// columns and rules are those of the table. A column whose type follows from
    /// that of the table is shared; every other declared column is checked once,
    /// with the rules that read a column whose type changes.
    ///
    /// The notes hold the changes of storage, those that `options` admits, the rules of the table that read a
    /// column that it lacks, which the result leaves out, and what the declaration
    /// replaces in the table.
    ///
    /// The refusals: another declaration of the table's own type
    /// (`declaration_changed`), the problems of the columns and the rules, a
    /// required column that the table lacks, and one that a closed type does not
    /// admit among them (`value_problems`); a column in another unit than its
    /// declaration's; a sensitive column that the type declares without `sensitive`,
    /// whose cells the result would show; and the memory of a column in a new storage.
    pub fn convert(
        &self,
        to: &TableType,
        options: &ConvertOptions,
        _settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        let made = to.same(self.table_type(), Beside::To);
        let made = made.map_err(TableError::from);
        self.done(
            "R8::convert",
            made.and_then(|()| self.under(to, options.of_check())),
        )
    }

    /// The table as a value of the type `to`, whose cells the check converts as
    /// `options` admits: the result of [`Table::convert()`], and that of
    /// [`Table::update()`] where a declaration changes.
    pub(super) fn under(
        &self,
        to: &TableType,
        options: Options,
    ) -> Result<(Table, Notes), TableError> {
        let (x, from, def) = (self, self.def(), to.def());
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
        let mark = |i: usize| {
            (
                names[i],
                is_sensitive(declared(i).map(|c| &c.field), meta, i),
            )
        };
        let units = (0..names.len()).map(unit);
        let marks = (0..names.len()).map(mark);
        if let Some(r) = units_refusal(units, &def.columns, to.name(), taking)
            .or_else(|| sensitive_refusal(marks, &def.columns, to.name(), taking))
        {
            return Err(TableError::Refused(Box::new(r)));
        }
        let held = |i: usize| {
            let cells = OwnedView::of_column(&x.columns()[i]);
            column_type(meta, i, names[i], declared(i).map(|c| &c.ty), cells, cells).ok()
        };
        let c = convert(from, meta, &names, &held, def, &to.name().to_string());
        let Some(part) = &c.part else {
            // The check of the whole table lists the columns that it lacks and those
            // that the type does not admit, beside every other problem.
            let (names, columns) = (names.into_iter().collect(), x.columns().to_vec());
            let whole = Table::of_part(x.rows(), names, columns, c.meta);
            let found = check_table_access(
                OwnedView::new(&whole),
                &def.columns,
                def.open,
                &def.rules,
                to,
                &mut RuleCache::new(),
                options,
            );
            return Err(TableError::Invalid(found.errors));
        };
        let columns = part_table(part, x.rows(), |j| {
            let i = part.columns[j];
            (names[i], &x.columns()[i], None)
        });
        // The part holds a column of another type of the table that a rule reads.
        let checked = check_part(OwnedView::new(&columns), part, true, to, options)
            .map_err(TableError::Invalid)?;
        let (made, changes) = converted_as(x, &c.meta, &c.cells, to, |columns, taken| {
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
