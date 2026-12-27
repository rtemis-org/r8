//! The ranks of the cells of a column, and the correlations of the columns of a table
//! that the core owns.

use std::borrow::Cow;

use super::extract::columns_at;
use super::results::table;
use super::{Error, Notes, OwnedColumn, Settings, Table, TableError, TextColumn, Worded};
use crate::access::ColumnFacts;
use crate::memory::{Budget, MemoryRefusal, bytes, try_collect, try_with_capacity};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::progress;
use crate::table::correlation::refusal::{ColumnsRefusal, pairs};
use crate::table::correlation::{
    Coefficient, Correlated, Correlation, MOST_COLUMNS, average_ranks, correlation, pair_bytes,
    rank_bytes,
};
use crate::table::gather::{CELLS_FOR_THREADS, beside_host};
use crate::table::keys::{MISSING_KEY, double_key, integer_key, level_key};

/// The part of a call's memory that holds a column's cells as numbers.
const NUMBERS: &str = "the numbers of the columns";

/// The part of a call's memory that holds the result.
const PAIRS: &str = "the pairs of columns";

/// The cells that the threads read between two calls of the host's hook
/// ([`progress::call()`]).
const CELLS_BETWEEN: usize = 1 << 26;

/// The columns of the result of [`Table::pairwise_cor()`].
const RESULT: [&str; 4] = ["column_x", "column_y", "correlation", "n_used"];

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
        let ranks = average_ranks(&keys, settings.threads)?;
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
    /// The refusals: a name that no column has or that `columns` repeats; more than
    /// [`MOST_COLUMNS`] columns; a column that holds no numbers; and the memory of the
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
        let at = columns_at(self.names(), columns, "columns")?;
        if at.len() > MOST_COLUMNS {
            let columns = at.len() as u64;
            return Err(refused(ColumnsRefusal::Count { columns }));
        }
        let is_number =
            |c: &OwnedColumn| matches!(c, OwnedColumn::Integer(_) | OwnedColumn::Double(_));
        if let Some(&i) = at.iter().find(|&&i| !is_number(&self.columns()[i])) {
            return Err(refused(ColumnsRefusal::NotNumbers {
                column: self.names().get(i).to_string(),
                held: self.columns()[i].kind(),
            }));
        }

        let (rows, count) = (self.rows(), at.len());
        let threads = settings.threads.max(1);
        let budget = Budget::new("R8::pairwise_cor", settings.memory_limit);
        let integers = at
            .iter()
            .filter(|&&i| self.columns()[i].kind() == ColumnKind::Integer);
        let numbers = bytes(rows as u64, 8).saturating_mul((count + integers.count()) as u64);
        let of_pairs = pairs(count as u64);
        // The names' codes, the correlation, the rows, and the pair with its answer.
        let width = 3 * 4 + 8 + size_of::<Pair>() as u64;
        let held = budget.holding(PAIRS, bytes(of_pairs, width));
        let ranked = match coefficient {
            Coefficient::Pearson => 0,
            Coefficient::Spearman => rank_bytes(rows as u64),
        };
        let at_once = threads.min(count) as u64;
        held.admit(
            NUMBERS,
            numbers.saturating_add(ranked.saturating_mul(at_once)),
        )?;

        let mut made: Vec<(usize, Option<Made<'_>>)> = at.iter().map(|&i| (i, None)).collect();
        in_parts(&mut made, rows, threads, |(i, made)| {
            let of = |cells| Correlated::new(cells, coefficient, 1);
            *made = Some(numbers_of(&self.columns()[*i]).and_then(of));
        });
        let made = made.into_iter().map(|(_, c)| c.expect("a column read"));
        let made: Vec<Correlated<'_>> = made.collect::<Result<_, _>>()?;
        if skip_missing && !made.iter().all(Correlated::is_whole) {
            let at_once = threads.min(of_pairs as usize) as u64;
            let more = pair_bytes(rows as u64, coefficient).saturating_mul(at_once);
            held.holding(NUMBERS, numbers)
                .admit("the rows that each pair reads", more)?;
        }

        let mut found: Vec<Pair> = try_with_capacity(of_pairs as usize, PAIRS)?;
        found.extend((0..count).flat_map(|x| (x + 1..count).map(move |y| (x, y, None))));
        in_parts(&mut found, rows, threads, |(x, y, found)| {
            *found = Some(correlation(
                &made[*x],
                &made[*y],
                coefficient,
                skip_missing,
                1,
            ));
        });
        let mut values: Vec<f64> = try_with_capacity(found.len(), PAIRS)?;
        let mut read: Vec<i32> = try_with_capacity(found.len(), PAIRS)?;
        for (_, _, of) in &mut found {
            let of = of.take().expect("a pair read")?;
            values.push(of.value.unwrap_or(MISSING));
            read.push(of.rows as i32);
        }
        // The place of each name in `names`, from 1.
        let names: Vec<&str> = at.iter().map(|&i| self.names().get(i)).collect();
        let named = |of: &dyn Fn(&Pair) -> usize| -> Result<OwnedColumn, TableError> {
            let codes = try_collect(found.iter().map(|p| of(p) as i32 + 1), PAIRS)?;
            let texts = TextColumn::from_dictionary(codes, &names);
            Ok(OwnedColumn::Character(texts.expect("a name for each code")))
        };
        let columns = vec![
            named(&|p| p.0)?,
            named(&|p| p.1)?,
            OwnedColumn::Double(values.into()),
            OwnedColumn::Integer(read.into()),
        ];
        let sensitive = self.sensitive_columns();
        let is_sensitive = names.iter().any(|n| sensitive.iter().any(|(s, _)| s == n));
        let mut metadata = TableMetadata::builder(RESULT.len());
        for name in RESULT {
            let facts = match is_sensitive && matches!(name, "correlation" | "n_used") {
                true => ColumnFacts::SENSITIVE,
                false => ColumnFacts::default(),
            };
            metadata.push(None, facts);
        }
        let made = table(
            None,
            found.len(),
            RESULT.into_iter(),
            columns,
            metadata.finish(),
        );
        let notes = Notes {
            memory_share: budget.share(),
            ..Notes::default()
        };
        Ok((made, notes))
    }
}

/// The missing double.
const MISSING: f64 = f64::from_bits(crate::abi::NA_DOUBLE_BITS);

/// A column prepared for its correlations, or the refusal of its memory.
type Made<'a> = Result<Correlated<'a>, MemoryRefusal>;

/// The two columns of a pair, by their places among those named, and their correlation.
type Pair = (usize, usize, Option<Result<Correlation, MemoryRefusal>>);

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

/// The cells of `column`, integers or doubles, as doubles; doubles without a copy.
fn numbers_of(column: &OwnedColumn) -> Result<Cow<'_, [f64]>, MemoryRefusal> {
    let number = |&v: &i32| match v {
        i32::MIN => MISSING,
        v => v.into(),
    };
    Ok(match column {
        OwnedColumn::Double(x) => Cow::Borrowed(&x[..]),
        OwnedColumn::Integer(x) => Cow::Owned(try_collect(x.iter().map(number), NUMBERS)?),
        _ => unreachable!("a column of numbers"),
    })
}

/// Runs `work` on each of `jobs`, which reads columns of `rows` cells, on `threads`
/// threads. The host's hook runs on the calling thread between parts of the jobs, where
/// no other thread works, so that an interrupt waits for one part alone.
fn in_parts<J: Send>(jobs: &mut [J], rows: usize, threads: usize, work: impl Fn(&mut J) + Sync) {
    let size = (CELLS_BETWEEN / rows.max(1)).max(threads);
    for part in jobs.chunks_mut(size) {
        progress::call();
        let cells = rows.saturating_mul(part.len());
        let work = |jobs: &mut [J]| jobs.iter_mut().for_each(&work);
        beside_host(
            part,
            cells,
            false,
            threads,
            CELLS_FOR_THREADS,
            work,
            None,
            || {},
        );
    }
}

#[cfg(test)]
mod tests;
