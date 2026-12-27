//! A repeatable sample of the rows of a table that the core owns.

use super::extract::columns_at;
use super::extremes::grouped;
use super::{Error, Settings, Table, TableError};
use crate::memory::{Budget, bytes, try_collect, try_vec, try_with_capacity};
use crate::table::row_scores::RowScores;
use crate::table::sort::try_sort_by_keys;

const FUNCTION: &str = "R8::rows_sampled";

/// The part of a call's memory that orders the rows to choose from.
const ORDER: &str = "the order of the rows";

/// The bytes a row of [`ORDER`]: the position, the score, the buffer of their sort, and
/// the position in the result.
const WIDTH: u64 = 4 + 8 + 12 + 4;

/// The groups of a sample, and the least number of rows of each.
#[derive(Debug, Clone, Copy)]
pub struct SampleGroups<'a> {
    /// The columns whose equal cells make a group.
    pub by: &'a [&'a str],
    /// The rows of each group that come before the others, all of a smaller group.
    pub at_least: usize,
}

impl Table {
    /// `(table, n, seed, among, groups) -> positions`: at most `n` of the rows `among`,
    /// of every row where it is `None`, by their positions from 0, in order and each once.
    /// The seed and a row's position in this table give the row its score, and the rows of
    /// the smallest scores are the sample. So one seed gives the same sample again; the
    /// rows of a sample that a filter keeps are in the sample `among` the rows that it
    /// keeps; and a larger `n` adds rows to the sample. [`Table::take()`] gives the rows.
    ///
    /// With `groups`, the rows of each group are chosen by score too: first one row of
    /// each group, then a second, up to `at_least`, and then any row by its score. So each
    /// group has its least number where `n` has room for all of them. Where it has not,
    /// the groups share `n` evenly, a group with fewer rows than its share leaves the rest
    /// to the others, and the rows that do not divide go to the groups whose next row has
    /// the smallest score.
    ///
    /// The refusals: a name of `groups` that no column has or that it repeats; a position
    /// of `among` that the table lacks; and the memory of the order and of the groups.
    pub fn rows_sampled(
        &self,
        n: usize,
        seed: u64,
        among: Option<&[u32]>,
        groups: Option<SampleGroups<'_>>,
        settings: &Settings,
    ) -> Result<Vec<u32>, Error> {
        self.sampled(n, seed, among, groups, settings)
            .map_err(|why| why.of_call(FUNCTION, self))
    }

    /// The result of [`Table::rows_sampled()`].
    fn sampled(
        &self,
        n: usize,
        seed: u64,
        among: Option<&[u32]>,
        groups: Option<SampleGroups<'_>>,
        settings: &Settings,
    ) -> Result<Vec<u32>, TableError> {
        let by = groups.map_or(&[][..], |g| g.by);
        let keys = columns_at(self.names(), by, "by")?;
        self.has_rows(among.unwrap_or_default(), "among")?;
        let budget = Budget::new(FUNCTION, settings.memory_limit);
        let count = among.map_or(self.rows(), <[u32]>::len);
        let need = bytes(count as u64, WIDTH);
        budget.admit(ORDER, need)?;
        let mut rows: Vec<u32> = match among {
            Some(among) => try_collect(among.iter().copied(), ORDER)?,
            None => try_collect(0..self.rows() as u32, ORDER)?,
        };
        if !rows.is_sorted_by(|a, b| a < b) {
            rows.sort_unstable();
            rows.dedup();
        }
        if n >= rows.len() {
            return Ok(rows);
        }

        let mut scores = RowScores::new(seed);
        let scores: Vec<u64> = try_collect(rows.iter().map(|&r| scores.of(r.into())), ORDER)?;
        // The places in `rows`, by score.
        let mut at: Vec<u32> = try_collect(0..rows.len() as u32, ORDER)?;
        try_sort_by_keys(&mut at, &scores, settings.threads, ORDER)?;
        drop(scores);
        let budget = budget.holding(ORDER, need);
        let at_least = groups.map_or(0, |g| g.at_least.min(n));
        let of_rows = match at_least {
            0 => None,
            _ => grouped(self, &keys, by, settings, &budget)?,
        };
        let Some(of_rows) = of_rows else {
            at.truncate(n);
            return Ok(in_order(at, &rows));
        };

        // The turn of a row: its place by score among the rows of its group, from 0, and
        // `at_least` for every row after those of the least number.
        let part = "the rows of each group";
        let need = bytes(of_rows.count as u64, 4).saturating_add(bytes(at_least as u64 + 1, 8));
        budget.admit(part, need)?;
        let mut taken: Vec<u32> = try_vec(of_rows.count, 0, part)?;
        let turn = |taken: &mut [u32], place: u32| {
            let of_group = &mut taken[of_rows.ids[rows[place as usize] as usize] as usize];
            let turn = (*of_group as usize).min(at_least);
            *of_group += 1;
            turn
        };
        let mut of_turns: Vec<usize> = try_vec(at_least + 1, 0, part)?;
        at.iter()
            .for_each(|&place| of_turns[turn(&mut taken, place)] += 1);
        // The turns before `last` are in the sample whole, and `left` rows of `last`.
        let (mut last, mut left) = (0, n);
        while of_turns[last] <= left {
            left -= of_turns[last];
            last += 1;
        }
        taken.fill(0);
        let mut chosen: Vec<u32> = try_with_capacity(n, ORDER)?;
        for &place in &at {
            let turn = turn(&mut taken, place);
            if turn < last {
                chosen.push(place);
            } else if turn == last && left > 0 {
                left -= 1;
                chosen.push(place);
            }
        }
        Ok(in_order(chosen, &rows))
    }
}

/// The rows at the places `chosen` of `rows`, in order.
fn in_order(mut chosen: Vec<u32>, rows: &[u32]) -> Vec<u32> {
    chosen
        .iter_mut()
        .for_each(|place| *place = rows[*place as usize]);
    chosen.sort_unstable();
    chosen
}

#[cfg(test)]
mod tests;
