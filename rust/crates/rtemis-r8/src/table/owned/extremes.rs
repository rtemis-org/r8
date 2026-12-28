//! The rows of a table that the core owns in which a column is at its lowest or highest.

use super::assign::not_computed;
use super::correlation::{each_order_key, refused};
use super::extract::columns_at;
use super::{Error, OwnedColumn, OwnedView, Settings, Table, TableError};
use crate::memory::{Budget, GROUPING, MemoryRefusal, bytes, try_vec, try_with_capacity};
use crate::progress;
use crate::rules::Groups;
use crate::rules::calc::{grouping_bytes, groups_of};
use crate::table::correlation::refusal::ColumnsRefusal;
use crate::table::keys::MISSING_KEY;

const FUNCTION: &str = "R8::rows_at_extremes";

/// The part of a call's memory that holds the lowest and the highest cell of each group.
const EXTREMES: &str = "the extremes of the groups";

/// The part of a call's memory that holds the positions of the result.
const PICKED: &str = "the rows at an extreme";

/// The lowest and the highest cell of a group: the key of each, and the first row that
/// holds it.
#[derive(Clone, Copy)]
struct Extremes {
    low: (u64, u32),
    high: (u64, u32),
}

impl Extremes {
    /// Those of a group whose cells are not read: no key of a value lies above `low`.
    const NONE: Extremes = Extremes {
        low: (MISSING_KEY, 0),
        high: (0, 0),
    };

    #[inline]
    fn add(&mut self, key: u64, row: u32) {
        if key == MISSING_KEY {
            return;
        }
        // The first cell of a group is its highest too, whatever its key.
        if self.low.0 == MISSING_KEY || key > self.high.0 {
            self.high = (key, row);
        }
        if key < self.low.0 {
            self.low = (key, row);
        }
    }
}

impl Table {
    /// `(table, columns, by, among) -> positions`: the rows in which one of `columns` has its
    /// lowest or its highest cell among the rows of a group, by their positions from 0, in
    /// order and each once. The rows with equal cells in the columns `by` are a group,
    /// and without `by` the table is one. `among` holds the positions of the rows that are
    /// read, such as those that a filter keeps, and is `None` for every row.
    /// [`Table::take()`] gives the rows.
    ///
    /// Of several rows with the same extreme cell, the first is given. A missing cell and
    /// `NaN` are neither lowest nor highest, so a group whose cells are all one of these
    /// gives no row for that column; an infinite number can be either. Numbers, dates, and
    /// date-times have an order, and an ordered factor has that of its levels.
    ///
    /// The refusals: a name that no column has or that an argument repeats; a column of
    /// logicals or texts, or a factor without an order, in `columns`; a position of
    /// `among` that the table lacks; and the memory of the groups.
    pub fn rows_at_extremes(
        &self,
        columns: &[&str],
        by: &[&str],
        among: Option<&[u32]>,
        settings: &Settings,
    ) -> Result<Vec<u32>, Error> {
        self.at_extremes(columns, by, among, settings)
            .map_err(|why| why.of_call(FUNCTION, self))
    }

    /// The result of [`Table::rows_at_extremes()`].
    fn at_extremes(
        &self,
        columns: &[&str],
        by: &[&str],
        among: Option<&[u32]>,
        settings: &Settings,
    ) -> Result<Vec<u32>, TableError> {
        let at = columns_at(self.names(), columns, "columns")?;
        let keys = columns_at(self.names(), by, "by")?;
        for &i in &at {
            let cells = &self.columns()[i];
            if !has_order(cells) {
                return Err(refused(ColumnsRefusal::NoExtreme {
                    column: self.names().get(i).to_string(),
                    held: cells.kind(),
                }));
            }
        }
        self.has_rows(among.unwrap_or_default(), "among")?;
        let rows = self.rows();
        let budget = Budget::new(FUNCTION, settings.memory_limit);
        // Two marks for each row, and at most as many positions.
        let budget = budget.holding(PICKED, bytes(rows as u64, 2 + 4));
        let groups = grouped(self, &keys, by, settings, &budget)?;
        let count = groups.as_ref().map_or(1, |g| g.count);
        budget
            .holding(GROUPING, bytes(rows as u64, 4))
            .admit(EXTREMES, bytes(count as u64, size_of::<Extremes>() as u64))?;

        let mut is_among: Vec<bool> = Vec::new();
        if let Some(among) = among {
            is_among = try_vec(rows, false, PICKED)?;
            among.iter().for_each(|&row| is_among[row as usize] = true);
        }
        let is_read = |row: u32| among.is_none() || is_among[row as usize];
        let mut is_picked = try_vec(rows, false, PICKED)?;
        let mut of_groups: Vec<Extremes> = try_vec(count, Extremes::NONE, EXTREMES)?;
        for &i in &at {
            progress::call();
            of_groups.fill(Extremes::NONE);
            let cells = &self.columns()[i];
            match &groups {
                Some(groups) => {
                    let mut rows = groups.ids.iter().zip(0u32..);
                    each_order_key(cells, |key| {
                        let (&g, row) = rows.next().expect("a group for each row");
                        if is_read(row) {
                            of_groups[g as usize].add(key, row);
                        }
                    });
                }
                None => {
                    let (mut of, mut row) = (Extremes::NONE, 0);
                    each_order_key(cells, |key| {
                        if is_read(row) {
                            of.add(key, row);
                        }
                        row += 1;
                    });
                    of_groups[0] = of;
                }
            }
            for of in of_groups.iter().filter(|of| of.low.0 != MISSING_KEY) {
                is_picked[of.low.1 as usize] = true;
                is_picked[of.high.1 as usize] = true;
            }
        }
        picked(&is_picked).map_err(TableError::from)
    }
}

/// `(table, keys, by) -> groups`: the group of each row by its cells in the columns `by`,
/// which stand at `keys`; `None` where `by` names no column. The memory of the grouping is
/// admitted beside the need of `budget`.
pub(super) fn grouped(
    x: &Table,
    keys: &[usize],
    by: &[&str],
    settings: &Settings,
    budget: &Budget<'_>,
) -> Result<Option<Groups>, TableError> {
    if by.is_empty() {
        return Ok(None);
    }
    let kinds: Vec<_> = keys.iter().map(|&i| Some(x.columns()[i].kind())).collect();
    let need = grouping_bytes(x.rows() as u64, &kinds);
    budget.admit(GROUPING, need)?;
    let budget = budget.holding(GROUPING, need);
    let groups = groups_of(
        OwnedView::new(x),
        x.def(),
        by,
        settings.threads,
        Some(&budget),
    );
    groups.map_err(|why| not_computed(&[], by, why.into(), false))
}

/// The positions of the rows that `is_picked` marks.
fn picked(is_picked: &[bool]) -> Result<Vec<u32>, MemoryRefusal> {
    let count = is_picked.iter().filter(|is| **is).count();
    let mut rows = try_with_capacity(count, PICKED)?;
    rows.extend(
        (0..)
            .zip(is_picked)
            .filter(|(_, is)| **is)
            .map(|(row, _)| row),
    );
    Ok(rows)
}

/// Whether the cells of `column` have an order ([`each_order_key()`]).
fn has_order(column: &OwnedColumn) -> bool {
    each_order_key(&column.slice(0..0), |_| {})
}

#[cfg(test)]
mod tests;
