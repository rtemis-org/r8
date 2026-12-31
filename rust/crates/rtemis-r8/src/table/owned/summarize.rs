//! The summary of the groups of a table of the core.

use super::assign::{Expressions, not_computed, without_calls};
use super::call::{Notes, Settings};
use super::host::gathered;
use super::nan_results::{comparisons_nan, explained, nan_results};
use super::results::table;
use super::{Error, OwnedColumn, OwnedView, Table, TableError};
use crate::diagnostic::calculation_nan::NanPlaces;
use crate::ir::Logic;
use crate::memory::Budget;
use crate::metadata::TableMetadata;
use crate::rules::calc::{
    COMPUTED, Entry, Grouping, Naming, NoFunctions, OwnColumns, compute_grouped_into, expand,
    holds_each,
};
use crate::rules::each::outer_function;
use crate::table::gather::{GatherColumn, GatherPositions};
use crate::table::reshape::pivot::Aggregate;
use crate::table::summary::{Computed, Summary, SummaryColumn};

/// The part of a call's memory that the row of each group takes.
const GROUPS: &str = "the rows of the groups";

impl Table {
    /// `(table, aggregates, names) -> (table, notes)`: a row for each group of the
    /// rows by the columns `by`, in their order, a raven: the columns `by`, then a
    /// column for each of `aggregates`, or for each column that an `each()` in it
    /// selects. Without `by`, the result is one row.
    ///
    /// A column with a stated type is checked against it and stored as it states; a
    /// refused cell is withheld where the table's type marks a column `sensitive`.
    ///
    /// An expression that calls a typed function is refused: the function's body is
    /// the host's. A host that computes such expressions passes its functions with
    /// the call, which this function takes none of.
    ///
    /// The refusals: an expression that computes no column, a name that two columns
    /// or a key take, and a key that does not group; a cell that its stated type
    /// does not take (`value_problems`); and the memory of the grouping and of the
    /// columns, which the limit covers.
    pub fn summarize(
        &self,
        aggregates: &[Aggregate<'_>],
        by: &[&str],
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.done("R8::summarize", self.summarized(aggregates, by, settings))
    }

    /// `(table, expression) -> name`: the name that an aggregate or an assignment of
    /// `expr` takes where the call writes none, as `calcs()` names an entry in R:
    /// `crp_mean` for `mean(crp)`, `n` for `n()`, and, for an expression over an
    /// `each()`, the function's name, `mean`, which [`Table::summarize()`] and
    /// [`Table::assign()`] join to each selected column. `by` holds the keys of the
    /// call, and `function` names it in a refusal.
    ///
    /// The refusal: an expression without one outermost function, or one that reads
    /// several columns (`calc_name`).
    pub fn calculation_name(
        &self,
        expr: &Logic,
        by: &[&str],
        function: &'static str,
    ) -> Result<String, Error> {
        let entry = Entry {
            name: None,
            expr,
            names: None,
        };
        let expansion = expand(
            OwnedView::new(self),
            self.def(),
            by,
            &[entry],
            Naming::Entries,
        )
        .map_err(|why| not_computed(&[], by, why, false).of_call(function, self))?;
        match (holds_each(expr), &expansion.columns[..]) {
            (false, [column]) => Ok(column.name.clone()),
            _ => Ok(outer_function(expr).expect("a named expression has an outermost function")),
        }
    }

    /// The result of [`Table::summarize()`].
    fn summarized(
        &self,
        aggregates: &[Aggregate<'_>],
        by: &[&str],
        settings: &Settings,
    ) -> Result<(Table, Notes), TableError> {
        let (x, def, view) = (self, self.def(), OwnedView::new(self));
        let entries: Vec<_> = (aggregates.iter())
            .map(|a| Entry {
                name: Some(a.name),
                expr: a.expr,
                names: None,
            })
            .collect();
        let names: Vec<&str> = aggregates.iter().map(|a| a.name).collect();
        let expansion = expand(view, def, by, &entries, Naming::Entries)
            .map_err(|why| not_computed(&names, by, why, false))?;
        let columns = &expansion.columns;
        let exprs = Expressions {
            names: columns.iter().map(|c| &*c.name).collect(),
            exprs: columns.iter().map(|c| &c.expr).collect(),
            types: (columns.iter().map(|c| aggregates[c.entry].ty.cloned())).collect(),
        };
        without_calls(exprs.exprs.iter().copied()).map_err(|why| exprs.refused(by, why))?;
        let whole = Budget::new("R8::summarize", settings.memory_limit);
        let out = compute_grouped_into(
            view,
            def,
            Grouping::By(by, (!by.is_empty()).then_some(&whole)),
            &exprs.exprs,
            &exprs.types,
            self.table_type(),
            &NoFunctions,
            true,
            settings.threads,
            &mut OwnColumns,
            None,
        )
        .map_err(|why| exprs.refused(by, why))?;
        let places = match by {
            [] => NanPlaces::One,
            _ => NanPlaces::Groups(None),
        };
        let nan_results = nan_results(&out.columns, &exprs.names, (x, by), &places);
        let comparisons_nan = comparisons_nan(&out.columns, &exprs.names, (x, by));
        let described = columns.iter().zip(&out.columns).zip(&exprs.types);
        let described = described.map(|((column, c), ty)| Computed {
            name: &column.name,
            from: column.from.as_deref(),
            ty: c.column_type(ty.as_ref()),
            stated: ty.is_some(),
            unit: c.unit.clone(),
            sensitive: c.sensitive,
        });
        let at = |keys: &[&str]| keys.iter().map(|k| x.names().find(k).first()).collect();
        let summary = Summary::of(view, def, x.metadata(), &at, by, described);
        let sensitive = self.has_sensitive();
        let computed = out.columns.into_iter().zip(&exprs.names).zip(&exprs.types);
        let computed = computed
            .map(|((c, name), ty)| OwnedColumn::from_computed(c, name, ty.as_ref(), sensitive))
            .collect::<Result<Vec<_>, _>>()
            .map_err(|why| explained(why, &nan_results))?;
        let shown = out.groups.as_ref().map_or(&[][..], |g| &g.shown);
        let budget = whole
            .holding(GROUPS, shown.len() as u64 * 4)
            .holding(COMPUTED, computed.iter().map(OwnedColumn::held_bytes).sum());
        let key = |k: &SummaryColumn<'_>| GatherColumn {
            from: &x.columns()[k.at.expect("a key names a column of the table")],
            positions: GatherPositions::Rows(shown),
            fill: None,
        };
        let keys: Vec<_> = summary.key_columns().iter().map(key).collect();
        let rows = match by.is_empty() {
            true => computed.first().map_or(0, OwnedColumn::len),
            false => shown.len(),
        };
        let mut columns = gathered(&keys, &budget, settings.threads)?;
        columns.extend(computed);
        let mut metadata = TableMetadata::builder(columns.len());
        let names: Vec<&str> = summary.columns.iter().map(|c| c.name).collect();
        for c in &summary.columns {
            metadata.push(c.ty.clone(), c.facts.clone());
        }
        let metadata = summary.marked(metadata.finish());
        let made = table(None, rows, names.into_iter(), columns, metadata);
        let notes = Notes {
            memory_share: whole.share(),
            nan_results,
            comparisons_nan,
            ..Notes::default()
        };
        Ok((made, notes))
    }
}

#[cfg(test)]
mod tests;
