//! The join of two tables of the core.

use super::host::{OwnedColumns, gathered};
use super::results::table;
use super::{Error, Notes, OwnedColumn, OwnedView, Settings, Table, TableError};
use crate::diagnostic::types::TypeChanged;
use crate::memory::Budget;
use crate::table::gather::FillValue;
use crate::table::join::{Join, PAIRS, Source, join};
use crate::table_type::Beside;

impl Table {
    /// `(table, table, call) -> (table, notes)`: the join of the table, `x`, and
    /// `y` that `call` states: a table of the type of `x` where the join keeps it,
    /// and a raven otherwise. A result whose rows are those of `x` shares its
    /// columns.
    ///
    /// The notes hold the keys taken by default, the intervals without an endpoint,
    /// the sorts that memory refused, the rules kept and left, the types that change, and
    /// the type that a sensitive key of `y` makes the result leave
    /// ([`crate::table::join::JoinMessages`]).
    ///
    /// The refusals: the call and the matches; and the memory of the columns of the
    /// result ([`Error::is_out_of_memory()`]), which `memory_limit` covers beside
    /// the rows that the call holds. The join reads both settings from `settings`,
    /// and those of `call` not.
    pub fn join(
        &self,
        y: &Table,
        call: &Join<'_>,
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.done("R8::join", self.joined(y, call, settings))
    }

    /// The result of [`Table::join()`].
    fn joined(
        &self,
        y: &Table,
        call: &Join<'_>,
        settings: &Settings,
    ) -> Result<(Table, Notes), TableError> {
        let call = &Join {
            memory_limit: settings.memory_limit,
            threads: settings.threads,
            ..*call
        };
        let views = (OwnedView::new(self), OwnedView::new(y));
        self.table_type().same(y.table_type(), Beside::XAndY)?;
        let joined = join(views.0, self.def(), views.1, y.def(), call)
            .map_err(|why| TableError::Join(Box::new(why)))?;
        let said = joined.messages(call.how);
        let mut notes = Notes {
            default_keys: said.default_keys.cloned(),
            endpoints_missing: said.endpoints.cloned(),
            sort_memory: said.sort_memory.cloned(),
            join_rules: said.rules.cloned(),
            join_types: said.types.cloned(),
            type_changed: TypeChanged::of_join(
                call.function(),
                &self.type_name().to_string(),
                said.remarked,
            ),
            memory_share: said.memory.cloned(),
            ..Notes::default()
        };
        let whole = Budget::new(call.function(), call.memory_limit);
        let rows = [&joined.x_rows, &joined.y_rows].into_iter().flatten();
        let budget = whole.holding(PAIRS, rows.map(|r| r.len() as u64 * 4).sum());
        let xs: Vec<&OwnedColumn> = self.columns().iter().collect();
        let ys: Vec<&OwnedColumn> = y.columns().iter().collect();
        let missing = FillValue::missing(&OwnedColumns::new(&budget));
        let to_gather = joined.columns_to_gather(&xs, &ys, missing);
        let mut news = gathered(&to_gather, &budget, call.threads)?.into_iter();
        let column = |source: &Source| match source {
            Source::X(i) | Source::Key { x: i, .. } if joined.x_rows.is_none() => xs[*i].clone(),
            _ => news.next().expect("a column of the join"),
        };
        let columns = joined.columns.iter().map(|c| &c.source).map(column);
        let columns = columns.collect();
        notes.memory_share = whole.share().or(notes.memory_share);
        let names = joined.columns.iter().map(|c| c.name.as_str());
        let like = joined.table.keeps_type.then_some(self);
        let made = table(like, joined.rows, names, columns, joined.table.meta);
        Ok((made, notes))
    }
}

#[cfg(test)]
mod tests;
