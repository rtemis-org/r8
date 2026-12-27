//! The ranks of the cells of a column, and the correlation of pairs of columns.
//!
//! A missing cell is R's missing double ([`is_na_real()`]). Another `NaN` is a value
//! that no order and no arithmetic takes: its rank is `NaN`, and so is a correlation
//! that reads it.

use std::borrow::Cow;

use crate::access::is_na_real;
use crate::memory::{MemoryRefusal, bytes, try_collect, try_vec};
use crate::problem::{Neutral, Syntax};
use crate::rules::exact::{ExactSum, PairSums};

use super::keys::{MISSING_KEY, NAN_KEY, double_key};
use super::sort::try_sort_by_keys;

pub mod pairwise;
pub(crate) mod refusal;

#[doc(hidden)]
pub use refusal::ColumnsRefusal;

/// The most columns whose pairs one call correlates.
pub const MOST_COLUMNS: usize = 1_000;

/// The part of a call's memory that orders the cells of a column.
const RANKS: &str = "the ranks of the cells";

/// The part of a call's memory that holds the deviations of the columns.
const DEVIATIONS: &str = "the deviations from the means";

/// The numbers that a loop adds side by side.
const LANES: usize = 8;

/// How the correlation of two columns is computed.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Coefficient {
    /// The linear correlation of the numbers, by Pearson.
    #[default]
    Pearson,
    /// The correlation of the ranks of the numbers, by Spearman, equal numbers having
    /// the mean of their ranks.
    Spearman,
}

impl Coefficient {
    /// The coefficient of the name `name`, `"pearson"` or `"spearman"`, or the text of the
    /// refusal of another.
    pub fn parse(name: &str) -> Result<Coefficient, String> {
        match name {
            "pearson" => Ok(Coefficient::Pearson),
            "spearman" => Ok(Coefficient::Spearman),
            _ => Err(format!(
                "`coefficient` must be \"pearson\" or \"spearman\", not {}.",
                Neutral.string(name)
            )),
        }
    }
}

/// `(keys, threads) -> ranks`: the place of each cell in ascending order from 1, by its
/// key of [`super::keys`]. Equal cells have the mean of their places. A missing cell
/// stays missing and `NaN` stays `NaN`, and neither is counted.
pub fn average_ranks(keys: &[u64], threads: usize) -> Result<Vec<f64>, MemoryRefusal> {
    let mut at: Vec<u32> = try_collect(0..keys.len() as u32, RANKS)?;
    try_sort_by_keys(&mut at, keys, threads, RANKS)?;
    let missing = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
    let mut ranks = try_vec(keys.len(), missing, RANKS)?;
    let mut before = 0;
    // `NaN` and the missing cells are the last in the order.
    for equal in at.chunk_by(|&a, &b| keys[a as usize] == keys[b as usize]) {
        let rank = match keys[equal[0] as usize] {
            MISSING_KEY => break,
            NAN_KEY => f64::NAN,
            // The mean of the places `before + 1` to `before + equal.len()`.
            _ => before as f64 + (equal.len() + 1) as f64 / 2.0,
        };
        equal.iter().for_each(|&i| ranks[i as usize] = rank);
        before += equal.len();
    }
    Ok(ranks)
}

/// A correlation, and the rows that it reads.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Correlation {
    /// The correlation, from -1 to 1; `None` where it does not exist: of fewer than two
    /// rows, of a column whose numbers are all equal, or of a missing cell.
    pub value: Option<f64>,
    /// The rows read: every row, or those where both cells are present and no `NaN`.
    pub rows: usize,
}

/// A column of numbers, prepared for its correlations with others.
pub struct Correlated<'a> {
    cells: Cow<'a, [f64]>,
    has_missing: bool,
    has_nan: bool,
    /// The deviations of the whole column, where every cell is a number.
    whole: Option<Deviations>,
}

/// What a column of numbers gives to each of its correlations.
enum Deviations {
    /// The deviations from the mean, times a power of 2 that keeps their squares finite,
    /// and the sum of their squares.
    Of(Vec<f64>, f64),
    /// The numbers are all equal, or fewer than two.
    None,
    /// A number is infinite, so the mean is no number.
    Infinite,
}

impl<'a> Correlated<'a> {
    /// `(cells, coefficient, threads) -> column`: the numbers `cells`, prepared once for each
    /// correlation of the column.
    pub fn new(
        cells: Cow<'a, [f64]>,
        coefficient: Coefficient,
        threads: usize,
    ) -> Result<Correlated<'a>, MemoryRefusal> {
        let has_missing = cells.iter().any(|&x| is_na_real(x));
        let has_nan = cells.iter().any(|&x| x.is_nan() && !is_na_real(x));
        let whole = match has_missing || has_nan {
            true => None,
            false => Some(Deviations::of(&cells, coefficient, threads)?),
        };
        Ok(Correlated {
            cells,
            has_missing,
            has_nan,
            whole,
        })
    }

    /// Whether every cell is a number, so that a correlation with another such column
    /// copies no cell.
    pub(crate) fn is_whole(&self) -> bool {
        self.whole.is_some()
    }
}

/// The bytes a row that [`average_ranks()`] takes: the order, the keys, the buffer of
/// their sort, and the ranks.
const RANK_WIDTH: u64 = 4 + 8 + 12 + 8;

/// The bytes that the ranks of a column of `rows` cells take.
pub(crate) fn rank_bytes(rows: u64) -> u64 {
    bytes(rows, RANK_WIDTH)
}

/// The bytes that one correlation takes beside its columns where a row is left out: the
/// numbers kept of both columns, their deviations, and the ranks of one.
pub(crate) fn pair_bytes(rows: u64, coefficient: Coefficient) -> u64 {
    let ranks = match coefficient {
        Coefficient::Pearson => 0,
        Coefficient::Spearman => RANK_WIDTH,
    };
    bytes(rows, 4 * 8 + ranks)
}

/// `(x, y, coefficient, skip_missing) -> correlation`: the correlation of two columns of the
/// same rows. A missing cell makes it missing, and otherwise a `NaN` makes it `NaN`;
/// with `skip_missing`, the rows where either column has one are left out before the
/// ranks and the means are taken.
pub fn correlation(
    x: &Correlated<'_>,
    y: &Correlated<'_>,
    coefficient: Coefficient,
    skip_missing: bool,
    threads: usize,
) -> Result<Correlation, MemoryRefusal> {
    let rows = x.cells.len();
    if let (Some(a), Some(b)) = (&x.whole, &y.whole) {
        let value = a.with(b);
        return Ok(Correlation { value, rows });
    }
    if !skip_missing {
        let value = match x.has_missing || y.has_missing {
            true => None,
            false => Some(f64::NAN),
        };
        debug_assert!(value.is_none() || x.has_nan || y.has_nan);
        return Ok(Correlation { value, rows });
    }
    let both = || {
        x.cells
            .iter()
            .zip(&*y.cells)
            .filter(|(a, b)| !a.is_nan() && !b.is_nan())
    };
    let rows = both().count();
    let mut kept = [
        try_vec(rows, 0.0, DEVIATIONS)?,
        try_vec(rows, 0.0, DEVIATIONS)?,
    ];
    for (i, (&a, &b)) in both().enumerate() {
        (kept[0][i], kept[1][i]) = (a, b);
    }
    let a = Deviations::of(&kept[0], coefficient, threads)?;
    let b = Deviations::of(&kept[1], coefficient, threads)?;
    let value = a.with(&b);
    Ok(Correlation { value, rows })
}

impl Deviations {
    /// The deviations of `x`, which holds no `NaN`, or of its ranks.
    fn of(
        x: &[f64],
        coefficient: Coefficient,
        threads: usize,
    ) -> Result<Deviations, MemoryRefusal> {
        match coefficient {
            Coefficient::Pearson => Deviations::of_numbers(x),
            Coefficient::Spearman => {
                let keys: Vec<u64> = try_collect(x.iter().map(|&v| double_key(v)), RANKS)?;
                Deviations::of_numbers(&average_ranks(&keys, threads)?)
            }
        }
    }

    fn of_numbers(x: &[f64]) -> Result<Deviations, MemoryRefusal> {
        // Equal numbers are found by comparison: their rounded mean can differ from them.
        if x.len() < 2 || x.iter().all(|&v| v == x[0]) {
            return Ok(
                match x.first().is_some_and(|v| v.is_infinite()) && x.len() > 1 {
                    true => Deviations::Infinite,
                    false => Deviations::None,
                },
            );
        }
        let largest = |x: &[f64]| x.iter().fold(0.0f64, |m, v| m.max(v.abs()));
        let most = largest(x);
        if most.is_infinite() {
            return Ok(Deviations::Infinite);
        }
        let by = to_one(most);
        let mean = sum(x.len(), |i| x[i] * by) / x.len() as f64;
        let mut of: Vec<f64> = try_collect(x.iter().map(|&v| v * by - mean), DEVIATIONS)?;
        let by = to_one(largest(&of));
        of.iter_mut().for_each(|d| *d *= by);
        let squares = sum(of.len(), |i| of[i] * of[i]);
        Ok(Deviations::Of(of, squares))
    }

    /// The correlation of two columns by their deviations over the same rows.
    fn with(&self, other: &Deviations) -> Option<f64> {
        match (self, other) {
            (Deviations::None, _) | (_, Deviations::None) => None,
            (Deviations::Infinite, _) | (_, Deviations::Infinite) => Some(f64::NAN),
            (Deviations::Of(a, aa), Deviations::Of(b, bb)) => {
                let products = sum(a.len(), |i| a[i] * b[i]);
                Some((products / (aa * bb).sqrt()).clamp(-1.0, 1.0))
            }
        }
    }
}

/// The power of 2 that brings `x`, finite and not negative, to between 1 and 2; to below
/// 1 where `x` is less than the least normal double.
fn to_one(x: f64) -> f64 {
    // The biased exponents of `x` and of its power of 2 have the sum 2 * 1023.
    let exponent = 2_046 - (x.to_bits() >> 52);
    f64::from_bits(exponent.clamp(1, 2_046) << 52)
}

/// The sum of the `n` finite numbers that `f` gives, each rounded once, as exact as
/// [`ExactSum`] gives it, so that it does not depend on their order.
#[inline]
fn sum(n: usize, f: impl Fn(usize) -> f64) -> f64 {
    let mut lanes = PairSums::<LANES>::default();
    let whole = n - n % LANES;
    for lo in (0..whole).step_by(LANES) {
        lanes.add(std::array::from_fn(|c| f(lo + c)));
    }
    let mut total = lanes.column(0);
    (1..LANES).for_each(|c| total.merge(&lanes.column(c)));
    (whole..n).for_each(|i| total.add(f(i)));
    total.value().unwrap_or_else(|| {
        let mut exact = ExactSum::default();
        (0..n).for_each(|i| exact.add(f(i)));
        exact.value()
    })
}

#[cfg(test)]
mod tests;
