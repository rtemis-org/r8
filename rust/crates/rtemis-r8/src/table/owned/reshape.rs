//! The pivot and the unpivot of a table of the core.

use std::borrow::Cow;

use super::assign::{not_computed, without_calls};
use super::host::{OwnedColumns, gathered, unpivoted};
use super::nan_results::{comparisons_nan, explained, nan_results};
use super::results::table;
use super::{Error, Notes, OwnedColumn, OwnedView, Settings, Table, TableError};
use crate::diagnostic::calculation_nan::{CalculationNan, NanPlaces};
use crate::ir::build::with_missing;
use crate::memory::Budget;
use crate::rules::calc::{Computed, NoFunctions, NotComputed, OwnColumns};
use crate::table::reshape::pivot::{
    AGGREGATES, PLACEMENT, PivotError, Source, aggregate, aggregate_of_no_rows, value_fill,
};
use crate::table::reshape::unpivot::KEPT;
use crate::table::reshape::{Pivot, Unpivot, pivot, unpivot};

impl Table {
    /// `(table, call, fill) -> (table, notes)`: the wide form of the table that
    /// `call` states, a raven. `fill` is a column of one cell, which the cells that
    /// no row gives take; without it they are missing, and those of an aggregate are
    /// its value over no rows.
    ///
    /// An aggregate with a stated type is checked against it and stored as it
    /// states, and a cell that no row gives takes the optional form of that type. A
    /// refused cell is withheld where the table's type marks a column `sensitive`.
    ///
    /// An aggregate that calls a typed function is refused, as
    /// [`Table::summarize()`] refuses it.
    ///
    /// The notes hold the id columns taken by default, the rules left, the types
    /// that change, and the changes of storage of `fill`.
    ///
    /// The refusals: the call and the table; the expressions that compute no
    /// column; an aggregate that its stated type does not take (`value_problems`);
    /// a `fill` of another number of cells (`value_problems_argument`); and the
    /// memory of the columns ([`Error::is_out_of_memory()`]), which the limit of
    /// the call covers beside the rows and the aggregates that it holds.
    pub fn pivot(
        &self,
        call: &Pivot<'_>,
        fill: Option<&OwnedColumn>,
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.done("R8::pivot", self.pivoted(call, fill, settings))
    }

    /// The result of [`Table::pivot()`].
    fn pivoted(
        &self,
        call: &Pivot<'_>,
        fill: Option<&OwnedColumn>,
        settings: &Settings,
    ) -> Result<(Table, Notes), TableError> {
        let call = &Pivot {
            memory_limit: settings.memory_limit,
            threads: settings.threads,
            ..*call
        };
        if let Some(n) = fill.map(OwnedColumn::len).filter(|&n| n != 1) {
            return Err(TableError::Parts(format!(
                "`fill` must be one value, not {n}"
            )));
        }
        let (x, def, docs) = (self, self.def(), self.table_type());
        let entries = call.aggregates.unwrap_or_default();
        let computed: Vec<&str> = entries.iter().map(|e| e.name).collect();
        let refused = |why, groups: &[&str], no_rows| match why {
            // The refusal of a pivot's memory names no summary.
            NotComputed::Memory(m) => TableError::Memory(m.memory),
            why => not_computed(&computed, groups, why, no_rows),
        };
        without_calls(entries.iter().map(|e| e.expr)).map_err(|why| refused(why, &[], false))?;
        let (view, cell) = (OwnedView::new(x), fill.map(|f| OwnedView::of_cell(f, 0)));
        let pivoted = pivot(view, def, call, cell, docs).map_err(|why| match why {
            PivotError::Refused(why) => TableError::Pivot(Box::new(why)),
            PivotError::Aggregates(why) => refused(why, &[], false),
        })?;
        // A cell is a group by the id columns and the names column.
        let ids = pivoted.columns.iter().filter_map(|c| match c.source {
            Source::By(_) => Some(c.name.as_str()),
            _ => None,
        });
        let cell_of: Vec<&str> = ids.chain([call.names_from]).collect();
        let sensitive = self.has_sensitive();
        let stored = |computed: Vec<Computed>, absent: bool| {
            let columns = computed.into_iter().zip(entries).map(|(c, e)| {
                let ty = e.ty.map(|t| with_missing(t.clone(), absent));
                OwnedColumn::from_computed(c, e.name, ty.as_ref(), sensitive)
            });
            columns.collect::<Result<Vec<_>, _>>()
        };
        let (mut over, mut none, mut nan) = (Vec::new(), Vec::new(), Vec::new());
        let mut compared = Vec::new();
        if call.aggregates.is_some() {
            let (own, functions) = (&mut OwnColumns, &NoFunctions);
            let made = aggregate(view, def, &pivoted, call, docs, functions, own);
            let made = made.map_err(|why| refused(why, &cell_of, false))?.columns;
            let groups = NanPlaces::Groups(None);
            nan = nan_results(&made, &computed, (x, &cell_of), &groups);
            compared = comparisons_nan(&made, &computed, (x, &cell_of));
            over = stored(made, false).map_err(|why| explained(why, &nan))?;
            let made = aggregate_of_no_rows(view, def, &pivoted, call, docs, functions);
            if let Some(made) = made.map_err(|why| refused(why, &cell_of, true))? {
                let without_rows = NanPlaces::CellsWithoutRows;
                let of_none = nan_results(&made.columns, &computed, (x, &[]), &without_rows);
                nan.extend(of_none.into_iter().map(|n| CalculationNan {
                    count: pivoted.cells_absent,
                    ..n
                }));
                none = stored(made.columns, true)?;
            }
        }
        let whole = Budget::new("R8::pivot", call.memory_limit);
        let budget = whole
            .holding(PLACEMENT, pivoted.held_bytes())
            .holding(AGGREGATES, over.iter().map(OwnedColumn::held_bytes).sum());
        // The level of the cell that no row gives, for an entry of a factor type.
        let level = |(entry, over): (usize, &OwnedColumn)| {
            let cell = fill.or(none.get(entry))?;
            let OwnedColumn::Factor(f) = over else {
                return None;
            };
            let levels: Vec<_> = f.levels().iter().map(|l| Cow::Borrowed(&**l)).collect();
            Some(value_fill(OwnedView::of_cell(cell, 0), Some(&levels)))
        };
        let levels: Vec<_> = over.iter().enumerate().map(level).collect();
        let to_gather = pivoted.columns_to_gather(
            &|i| &x.columns()[i],
            &over.iter().collect::<Vec<_>>(),
            &none.iter().collect::<Vec<_>>(),
            fill,
            &levels,
            &OwnedColumns::new(&budget),
        );
        let columns = gathered(&to_gather, &budget, call.threads)?;
        let names = pivoted.columns.iter().map(|c| c.name.as_str());
        let made = table(None, pivoted.rows, names, columns, pivoted.meta);
        let notes = Notes {
            changes: pivoted.fill_changes,
            rules_dropped: Some(pivoted.rules).filter(|r| !r.is_empty()),
            pivot_by_default: pivoted.by_default,
            pivot_types: Some(pivoted.types).filter(|t| !t.is_empty()),
            memory_share: whole.share().or(pivoted.memory),
            nan_results: nan,
            comparisons_nan: compared,
            ..Notes::default()
        };
        Ok((made, notes))
    }

    /// `(table, call) -> (table, notes)`: the long form of the table that `call`
    /// states, a raven.
    ///
    /// The notes hold the rules left, the types that the value columns widen, and the
    /// unique columns of the table, whose mark the result leaves.
    ///
    /// The refusals: the call and the table; and the memory of the columns
    /// ([`Error::is_out_of_memory()`]), which the limit of the call covers beside
    /// the rows kept.
    pub fn unpivot(
        &self,
        call: &Unpivot<'_>,
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.done("R8::unpivot", self.unpivoted(call, settings))
    }

    /// The result of [`Table::unpivot()`].
    fn unpivoted(
        &self,
        call: &Unpivot<'_>,
        settings: &Settings,
    ) -> Result<(Table, Notes), TableError> {
        let call = &Unpivot {
            memory_limit: settings.memory_limit,
            threads: settings.threads,
            ..*call
        };
        let x = self;
        let long = unpivot(OwnedView::new(x), self.def(), call)
            .map_err(|why| TableError::Unpivot(Box::new(why)))?;
        let whole = Budget::new("R8::unpivot", call.memory_limit);
        let kept = long.kept.as_ref().map_or(0, |k| k.len() as u64 * 4);
        let columns = unpivoted(&long, x.columns(), &whole.holding(KEPT, kept), call.threads)?;
        let names = long.columns.iter().map(|c| c.name.as_str());
        let made = table(None, long.rows, names, columns, long.meta);
        let notes = Notes {
            rules_dropped: Some(long.rules).filter(|r| !r.is_empty()),
            unpivot_types: Some(long.types).filter(|t| !t.is_empty()),
            unique_not_kept: Some(long.unique).filter(|u| !u.is_empty()),
            memory_share: whole.share().or(long.memory),
            ..Notes::default()
        };
        Ok((made, notes))
    }
}

#[cfg(test)]
mod tests;
