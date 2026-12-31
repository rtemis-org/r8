//! The correlation of two columns, which `cor()` gives for a group of rows and
//! `pairwise_cor()` for each pair of columns of a table.
//!
//! A missing cell is R's missing double ([`is_na_real()`]). Another `NaN` is a value
//! that no arithmetic takes, and a correlation that reads it is `NaN`.

use std::borrow::Cow;

use crate::access::is_na_real;
use crate::memory::{MemoryRefusal, bytes, try_collect, try_vec};
use crate::problem::{Neutral, Syntax};
use crate::table::keys::{RANKS, average_ranks, double_key};

use super::Undefined;
use super::exact::{ExactSum, PairSums};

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

/// A correlation, and the rows that it reads.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Correlation {
    /// The correlation, from -1 to 1; `NaN` where it does not exist: of fewer than two
    /// rows, or of a column whose numbers are all equal; `None` where a cell is missing.
    pub value: Option<f64>,
    /// The rows read: every row, or those where neither cell is missing.
    pub rows: usize,
    /// Why the correlation of cells that are no `NaN` is one.
    pub cause: Option<Undefined>,
}

impl Correlation {
    /// The correlation of `rows` rows of which one holds a missing cell or, where none does,
    /// a `NaN`.
    fn without(is_missing: bool, rows: usize) -> Correlation {
        Correlation {
            value: (!is_missing).then_some(f64::NAN),
            rows,
            cause: None,
        }
    }

    /// The correlation `value` of the rows `both`, whose cells are numbers.
    fn of(value: f64, both: impl FnOnce() -> passes::Both, rows: usize) -> Correlation {
        let cause = || match both().is_finite() {
            true => Undefined::NoCorrelation,
            false => Undefined::InfiniteValues,
        };
        Correlation {
            value: Some(value),
            rows,
            cause: value.is_nan().then(cause),
        }
    }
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
    /// The numbers are all equal or fewer than two, or one is infinite, so that the mean is
    /// no number.
    None,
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
/// with `skip_missing`, the rows where either column has a missing cell are left out before
/// the ranks and the means are taken.
pub fn correlation(
    x: &Correlated<'_>,
    y: &Correlated<'_>,
    coefficient: Coefficient,
    skip_missing: bool,
    threads: usize,
) -> Result<Correlation, MemoryRefusal> {
    if let (Some(a), Some(b)) = (&x.whole, &y.whole) {
        let both = || passes::both(&x.cells, &y.cells);
        return Ok(Correlation::of(a.with(b), both, x.cells.len()));
    }
    if !skip_missing {
        let is_missing = x.has_missing || y.has_missing;
        debug_assert!(is_missing || x.has_nan || y.has_nan);
        return Ok(Correlation::without(is_missing, x.cells.len()));
    }
    let (a, b) = (&x.cells, &y.cells);
    match x.has_nan || y.has_nan {
        true => correlation_of(a, b, coefficient, skip_missing, threads),
        false => of_numbers(a, b, coefficient, &passes::both(a, b), threads),
    }
}

/// `(x, y, coefficient, skip_missing) -> correlation`: [`correlation()`] of two columns that no
/// other correlation reads, which prepares neither.
pub fn correlation_of(
    x: &[f64],
    y: &[f64],
    coefficient: Coefficient,
    skip_missing: bool,
    threads: usize,
) -> Result<Correlation, MemoryRefusal> {
    let both = passes::both(x, y);
    if both.rows < x.len() {
        let is_present = |&(&a, &b): &(&f64, &f64)| !is_na_real(a) & !is_na_real(b);
        let present = x.iter().zip(y).filter(is_present).count();
        if !skip_missing {
            return Ok(Correlation::without(present < x.len(), x.len()));
        }
        if present > both.rows {
            return Ok(Correlation::without(false, present));
        }
    }
    of_numbers(x, y, coefficient, &both, threads)
}

/// The correlation over the rows of `both`, where the cells of both columns are numbers.
fn of_numbers(
    x: &[f64],
    y: &[f64],
    coefficient: Coefficient,
    both: &passes::Both,
    threads: usize,
) -> Result<Correlation, MemoryRefusal> {
    let rows = both.rows;
    let value = match coefficient {
        Coefficient::Pearson => pearson(x, y, both)?,
        Coefficient::Spearman => {
            let ranks = |x: &[f64]| {
                let keys: Vec<u64> = try_collect(x.iter().map(|&v| double_key(v)), RANKS)?;
                average_ranks(&keys, threads)
            };
            let (x, y) = match rows == x.len() {
                true => (ranks(x)?, ranks(y)?),
                false => {
                    let [x, y] = kept(x, y, rows)?;
                    (ranks(&x)?, ranks(&y)?)
                }
            };
            pearson(&x, &y, &passes::both(&x, &y))?
        }
    };
    Ok(Correlation::of(value, || *both, rows))
}

/// The cells of the `rows` rows where both columns hold a number.
fn kept(x: &[f64], y: &[f64], rows: usize) -> Result<[Vec<f64>; 2], MemoryRefusal> {
    let mut kept = [
        try_vec(rows, 0.0, DEVIATIONS)?,
        try_vec(rows, 0.0, DEVIATIONS)?,
    ];
    let both = (x.iter().zip(y)).filter(|(a, b)| !a.is_nan() && !b.is_nan());
    for (i, (&a, &b)) in both.enumerate() {
        (kept[0][i], kept[1][i]) = (a, b);
    }
    Ok(kept)
}

/// The Pearson correlation of the rows of `both`: by the passes over the cells, or, where
/// they leave it, by the deviations of the rows' cells.
fn pearson(x: &[f64], y: &[f64], both: &passes::Both) -> Result<f64, MemoryRefusal> {
    match passes::pearson(x, y, both) {
        Some(value) => Ok(value),
        None if both.rows == x.len() => by_deviations(x, y),
        None => {
            let [x, y] = kept(x, y, both.rows)?;
            by_deviations(&x, &y)
        }
    }
}

/// The Pearson correlation of two columns of numbers by their deviations.
fn by_deviations(x: &[f64], y: &[f64]) -> Result<f64, MemoryRefusal> {
    Ok(Deviations::of_numbers(x)?.with(&Deviations::of_numbers(y)?))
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
            return Ok(Deviations::None);
        }
        let largest = |x: &[f64]| x.iter().fold(0.0f64, |m, v| m.max(v.abs()));
        let most = largest(x);
        if most.is_infinite() {
            return Ok(Deviations::None);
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
    fn with(&self, other: &Deviations) -> f64 {
        match (self, other) {
            (Deviations::Of(a, aa), Deviations::Of(b, bb)) => {
                let products = sum(a.len(), |i| a[i] * b[i]);
                (products / (aa * bb).sqrt()).clamp(-1.0, 1.0)
            }
            _ => f64::NAN,
        }
    }
}

/// The power of 2 that brings `x`, finite and not negative, to between 1 and 2; to below
/// 1 where `x` is less than the least normal double.
pub(super) fn to_one(x: f64) -> f64 {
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

mod passes;
#[cfg(test)]
mod tests;
