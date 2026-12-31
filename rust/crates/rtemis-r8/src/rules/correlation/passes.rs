//! The Pearson correlation of two columns in three passes over their cells, without a
//! copy of them: the rows read and the extremes, the means, and the products of the
//! deviations.
//!
//! The passes over one pair of columns are one step, which no hook of the host interrupts:
//! an interrupt of a call waits for the end of the pair at hand.

use crate::rules::exact::LaneSums;

use super::{LANES, to_one};

/// The rows below which the passes leave a correlation to the columns' copies, whose sums
/// decide a tie that a bound on their error leaves open.
const FEWEST: usize = 64;

/// The magnitudes between which the passes read a column, 2^-333 and 2^333, so that no
/// square or product of theirs leaves the range of the normal doubles.
const MAGNITUDES: (f64, f64) = (
    f64::from_bits((1_023 - 333) << 52),
    f64::from_bits((1_023 + 333) << 52),
);

/// The least magnitude of a mean, or of the least number that is not 0, whose
/// deviations are 0 or have squares that are normal doubles, 2^-400.
const LEAST: f64 = f64::from_bits((1_023 - 400) << 52);

/// The rows where the cells of both columns are numbers, and the extremes of each
/// column over them.
#[derive(Clone, Copy)]
pub(super) struct Both {
    pub rows: usize,
    most: [f64; 2],
    least: [f64; 2],
}

impl Both {
    /// Whether no cell is infinite.
    pub fn is_finite(&self) -> bool {
        self.rows == 0 || self.most.iter().chain(&self.least).all(|x| x.is_finite())
    }
}

/// Gives `f` the cells of the two columns in parts of [`LaneSums::PART`] rows of lanes. The
/// lanes beyond the last row hold `NaN`, which no pass reads.
#[inline(always)]
fn parts(x: &[f64], y: &[f64], mut f: impl FnMut(&[[f64; LANES]], &[[f64; LANES]])) {
    let size = LaneSums::<LANES>::PART * LANES;
    for (x, y) in x.chunks(size).zip(y.chunks(size)) {
        let ((x, last_x), (y, last_y)) = (x.as_chunks(), y.as_chunks());
        if !x.is_empty() {
            f(x, y);
        }
        if !last_x.is_empty() {
            let lanes = |x: &[f64]| std::array::from_fn(|c| x.get(c).copied().unwrap_or(f64::NAN));
            f(&[lanes(last_x)], &[lanes(last_y)]);
        }
    }
}

#[inline(always)]
fn is_read(x: f64, y: f64) -> bool {
    !x.is_nan() & !y.is_nan()
}

/// `(x, y) -> both`: the first pass, over two columns of the same rows.
pub(super) fn both(x: &[f64], y: &[f64]) -> Both {
    let mut most = [[f64::NEG_INFINITY; LANES]; 2];
    let mut least = [[f64::INFINITY; LANES]; 2];
    let mut rows = 0;
    parts(x, y, |x, y| {
        // Copies of the extremes, which the loop holds in registers.
        let (mut hi, mut lo, mut n) = (most, least, [0u64; LANES]);
        for (x, y) in x.iter().zip(y) {
            for c in 0..LANES {
                let read = is_read(x[c], y[c]);
                n[c] += u64::from(read);
                for (k, v) in [x[c], y[c]].into_iter().enumerate() {
                    hi[k][c] = if read & (v > hi[k][c]) { v } else { hi[k][c] };
                    lo[k][c] = if read & (v < lo[k][c]) { v } else { lo[k][c] };
                }
            }
        }
        (most, least) = (hi, lo);
        rows += n.iter().sum::<u64>() as usize;
    });
    Both {
        rows,
        most: most.map(|x| x.into_iter().fold(f64::NEG_INFINITY, f64::max)),
        least: least.map(|x| x.into_iter().fold(f64::INFINITY, f64::min)),
    }
}

/// The sums of the `K` numbers that `f` gives for each row read, each of a magnitude of at
/// most that of `most`; `None` where the bound on the error of a sum leaves its last bit
/// open.
#[inline(always)]
fn sums<const K: usize>(
    x: &[f64],
    y: &[f64],
    most: [f64; K],
    f: impl Fn(f64, f64) -> [f64; K],
) -> [Option<f64>; K] {
    let mut sums = most.map(|most| LaneSums::<LANES>::new(most, x.len()));
    parts(x, y, |x, y| {
        // Copies of the sums, which the loop holds in registers.
        let mut part = sums.each_ref().map(LaneSums::part);
        for (x, y) in x.iter().zip(y) {
            let mut row = [[0.0; LANES]; K];
            for c in 0..LANES {
                let of = f(x[c], y[c]);
                for k in 0..K {
                    row[k][c] = if is_read(x[c], y[c]) { of[k] } else { 0.0 };
                }
            }
            part.iter_mut().zip(row).for_each(|(sum, row)| sum.add(row));
        }
        sums.iter_mut()
            .zip(&part)
            .for_each(|(sum, part)| sum.take(part, x.len()));
    });
    sums.map(|sum| sum.value())
}

/// `(x, y, both) -> correlation`: the correlation of the rows of `both`, bit for bit that of
/// their deviations, which [`super::Deviations`] holds; `NaN` where it does not
/// exist. `None` leaves it to them: of few rows, of magnitudes whose products
/// could leave the normal doubles, an infinity among them, or of a sum whose last bit the
/// bound on its error leaves open.
///
/// The deviations are multiplied by no second power of 2: one changes no bit of a
/// normal product, and leaves the quotient as it is.
pub(super) fn pearson(x: &[f64], y: &[f64], both: &Both) -> Option<f64> {
    let largest = [0, 1].map(|k| both.most[k].abs().max(both.least[k].abs()));
    if both.rows < FEWEST || !largest.iter().all(|m| m.is_finite()) {
        return None;
    }
    if (0..2).any(|k| both.most[k] == both.least[k]) {
        return Some(f64::NAN);
    }
    let within = |m: &f64| (MAGNITUDES.0..MAGNITUDES.1).contains(m);
    if !largest.iter().all(within) {
        return None;
    }
    let by = largest.map(to_one);
    let of_means = sums(x, y, [2.0; 2], |x, y| [x * by[0], y * by[1]]);
    let mean = [
        of_means[0]? / both.rows as f64,
        of_means[1]? / both.rows as f64,
    ];
    for (k, column) in [x, y].into_iter().enumerate() {
        if mean[k].abs() < LEAST {
            let small = |v: &f64| *v != 0.0 && (v * by[k]).abs() < LEAST;
            if column.iter().any(small) {
                return None;
            }
        }
    }
    // The mean lies between the extremes but for its rounding.
    let far = [0, 1].map(|k| ((both.most[k] - both.least[k]) * by[k] + f64::EPSILON * 4.0) * 1.01);
    let most = [far[0] * far[0], far[1] * far[1], far[0] * far[1]];
    let [xx, yy, xy] = sums(x, y, most, |x, y| {
        let (a, b) = (x * by[0] - mean[0], y * by[1] - mean[1]);
        [a * a, b * b, a * b]
    });
    Some((xy? / (xx? * yy?).sqrt()).clamp(-1.0, 1.0))
}
