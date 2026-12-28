//! The ranks of the cells of a column, and the correlations of the columns of a table
//! that the core owns.

use super::assign::not_computed;
use super::extract::columns_at;
use super::results::table;
use super::{
    Error, Notes, OwnedColumn, OwnedView, Settings, Table, TableError, TextColumn, Worded,
};
use crate::memory::{Budget, try_collect, try_with_capacity};
use crate::metadata::TableMetadata;
use crate::rules::key_cells::key_columns;
#[cfg(doc)]
use crate::table::correlation::MOST_COLUMNS;
use crate::table::correlation::pairwise::{NoPairs, PAIRS, Pair, RESULT, pairwise, result_facts};
use crate::table::correlation::{Coefficient, ColumnsRefusal, average_ranks, rank_bytes};
use crate::table::keys::{MISSING_KEY, double_key, integer_key, level_key};

impl Table {
    /// `(table, column) -> ranks`: the place of each cell of the column in ascending
    /// order, from 1, as doubles. Equal cells have the mean of their places. A missing
    /// cell stays missing, `NaN` stays `NaN`, and neither is counted. Numbers, dates, and
    /// date-times have an order, and an ordered factor has that of its levels. The ranks
    /// carry no mark: those of a sensitive column are as sensitive as its cells.
    ///
    /// The refusals: a name that no column has; a column of logicals or texts, or a
    /// factor without an order; and the memory of the ranks.
    pub fn rank(&self, column: &str, settings: &Settings) -> Result<OwnedColumn, Error> {
        self.ranked(column, settings)
            .map_err(|why| why.of_call("R8::rank", self))
    }

    /// The result of [`Table::rank()`].
    fn ranked(&self, column: &str, settings: &Settings) -> Result<OwnedColumn, TableError> {
        let at = columns_at(self.names(), &[column], "column")?[0];
        let budget = Budget::new("R8::rank", settings.memory_limit);
        budget.admit("the ranks of the cells", rank_bytes(self.rows() as u64))?;
        let part = "the ranks of the cells";
        let mut keys: Vec<u64> = try_with_capacity(self.rows(), part)?;
        let cells = &self.columns()[at];
        if !each_order_key(cells, |key| keys.push(key)) {
            return Err(refused(ColumnsRefusal::NoOrder {
                column: column.to_string(),
                held: cells.kind(),
            }));
        }
        let mut ranks = average_ranks(&keys, settings.threads)?;
        if let OwnedColumn::Double(x) = cells {
            let nans = ranks.iter_mut().zip(x.iter()).filter(|(_, x)| x.is_nan());
            nans.for_each(|(rank, &x)| *rank = x);
        }
        Ok(OwnedColumn::Double(ranks.into()))
    }

    /// `(table, columns, coefficient, skip_missing) -> (table, notes)`: the correlation of
    /// each pair of `columns`, a raven with one row for each pair, in the order of
    /// `columns`: the names `column_x` and `column_y`, the `correlation`, from -1 to 1, and
    /// `n_used`, the number of rows that it reads. One column has no pair.
    ///
    /// A missing cell makes a correlation missing, and otherwise a `NaN` makes it `NaN`;
    /// with `skip_missing`, each pair leaves out the rows where one of its columns has
    /// either. The correlation of fewer than two rows, or of a column whose numbers are
    /// all equal, does not exist and is missing. An infinite number makes it `NaN` by
    /// Pearson, and has a rank by Spearman.
    ///
    /// Where a column of `columns` is sensitive, so are `correlation` and `n_used`.
    ///
    /// The refusals: a name that no column has or that `columns` repeats; fewer than
    /// two columns, or more than [`MOST_COLUMNS`]; a column that holds no numbers; and the memory of the
    /// numbers and of the result.
    pub fn pairwise_cor(
        &self,
        columns: &[&str],
        coefficient: Coefficient,
        skip_missing: bool,
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.done(
            "R8::pairwise_cor",
            self.correlated(columns, coefficient, skip_missing, settings),
        )
    }

    /// The result of [`Table::pairwise_cor()`].
    fn correlated(
        &self,
        columns: &[&str],
        coefficient: Coefficient,
        skip_missing: bool,
        settings: &Settings,
    ) -> Result<(Table, Notes), TableError> {
        columns_at(self.names(), columns, "columns")?;
        let keys = key_columns(OwnedView::new(self), self.def(), columns);
        let keys = keys.map_err(|why| not_computed(&[], &[], why.into(), false))?;
        let budget = Budget::new("R8::pairwise_cor", settings.memory_limit);
        let found = pairwise(&keys, coefficient, skip_missing, &budget, settings.threads);
        let found = found.map_err(|why| match why {
            NoPairs::Columns(why) => refused(why),
            NoPairs::Memory(memory) => TableError::Memory(memory),
        })?;
        let values = try_collect(found.iter().map(|p| p.value()), PAIRS)?;
        let read = try_collect(found.iter().map(|p| p.of.rows as i32), PAIRS)?;
        // The place of each name in `columns`, from 1.
        let named = |of: &dyn Fn(&Pair) -> usize| -> Result<OwnedColumn, TableError> {
            let codes = try_collect(found.iter().map(|p| of(p) as i32 + 1), PAIRS)?;
            let texts = TextColumn::from_dictionary(codes, columns);
            Ok(OwnedColumn::Character(texts.expect("a name for each code")))
        };
        let made = vec![
            named(&|p| p.x)?,
            named(&|p| p.y)?,
            OwnedColumn::Double(values.into()),
            OwnedColumn::Integer(read.into()),
        ];
        let mut metadata = TableMetadata::builder(RESULT.len());
        for facts in result_facts(&keys) {
            metadata.push(None, facts);
        }
        let made = table(
            None,
            found.len(),
            RESULT.into_iter(),
            made,
            metadata.finish(),
        );
        let notes = Notes {
            memory_share: budget.share(),
            ..Notes::default()
        };
        Ok((made, notes))
    }
}

/// Gives `f` the key of each cell of `column` in ascending order ([`crate::table::keys`]),
/// and answers whether its kind has an order: numbers, dates, date-times, and a factor
/// whose levels are ordered. Of another kind, `f` gets nothing.
pub(super) fn each_order_key(column: &OwnedColumn, f: impl FnMut(u64)) -> bool {
    let instant = |&t: &i64| match t {
        i64::MIN => MISSING_KEY,
        t => integer_key(t),
    };
    let integer = |&v: &i32| match v {
        i32::MIN => MISSING_KEY,
        v => integer_key(v.into()),
    };
    match column {
        OwnedColumn::Integer(x) | OwnedColumn::Date(x) => x.iter().map(integer).for_each(f),
        OwnedColumn::Double(x) => x.iter().map(|&v| double_key(v)).for_each(f),
        OwnedColumn::DateTime(x) => x.cells().iter().map(instant).for_each(f),
        OwnedColumn::CivilDatetime(x) => x.iter().map(instant).for_each(f),
        OwnedColumn::Factor(x) if x.is_ordered() => {
            let levels = x.levels().len();
            x.codes().iter().map(|&c| level_key(c, levels)).for_each(f);
        }
        _ => return false,
    }
    true
}

/// The error of `why`.
pub(super) fn refused(why: ColumnsRefusal) -> TableError {
    TableError::Worded(Worded::refusal(why))
}

#[cfg(test)]
mod tests;
