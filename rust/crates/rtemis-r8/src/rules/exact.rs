//! The exact sum of doubles, rounded once.
//!
//! [`ExactSum`] holds a sum as a fixed-point number that covers every double,
//! so the result is the double nearest the sum of the numbers, ties to even,
//! whatever their order and however they are divided into parts.

/// The limbs of 32 bits from 2^-1074, the least double, past 2^1024, with
/// room for the carry of 2^63 additions.
const LIMBS: usize = 70;

/// The additions after which the carries of the limbs are propagated.
const CARRY_AFTER: u32 = 1 << 30;

/// A sum of doubles.
#[derive(Clone)]
pub(crate) struct ExactSum {
    limbs: [i64; LIMBS],
    since: u32,
    /// The infinite and `NaN` numbers, added as doubles.
    special: f64,
}

impl Default for ExactSum {
    fn default() -> Self {
        ExactSum {
            limbs: [0; LIMBS],
            since: 0,
            special: 0.0,
        }
    }
}

impl ExactSum {
    /// Adds `x`.
    #[inline]
    pub fn add(&mut self, x: f64) {
        let bits = x.to_bits();
        let exponent = ((bits >> 52) & 0x7ff) as usize;
        let fraction = bits & ((1 << 52) - 1);
        if exponent == 0x7ff {
            self.special += x;
            return;
        }
        // The number is `mantissa * 2^(place - 1074)`.
        let (mantissa, place) = if exponent == 0 {
            (fraction, 0)
        } else {
            (fraction | 1 << 52, exponent - 1)
        };
        let (limb, shift) = (place / 32, place % 32);
        let wide = u128::from(mantissa) << shift;
        let sign = 1 - 2 * (bits >> 63) as i64;
        let part = |k: u32| (wide >> (32 * k)) as u32 as i64;
        self.limbs[limb] += sign * part(0);
        self.limbs[limb + 1] += sign * part(1);
        self.limbs[limb + 2] += sign * part(2);
        self.since += 1;
        if self.since == CARRY_AFTER {
            self.carry();
        }
    }

    /// Adds the numbers of `other`.
    pub fn merge(&mut self, other: &ExactSum) {
        let mut other = other.clone();
        other.carry();
        self.carry();
        // Each limb of the two in `0..2^32` but the last: their sum holds as
        // one addition would.
        for (a, b) in self.limbs.iter_mut().zip(&other.limbs) {
            *a += b;
        }
        self.since = 1;
        self.special += other.special;
    }

    /// Moves what a limb holds beyond 32 bits to the next one, so that every
    /// limb but the last lies in `0..2^32`.
    fn carry(&mut self) {
        let mut c = 0i64;
        for l in &mut self.limbs[..LIMBS - 1] {
            let v = *l + c;
            *l = v & 0xffff_ffff;
            c = v >> 32;
        }
        self.limbs[LIMBS - 1] += c;
        self.since = 0;
    }

    /// The double nearest the sum.
    pub fn value(&self) -> f64 {
        self.value_times(0)
    }

    /// The mean of the `n` numbers added: the sum, rounded once, over `n`, also where the
    /// sum is beyond the doubles.
    pub fn mean(&self, n: u64) -> f64 {
        const BY: i32 = 64;
        let sum = self.value();
        if sum.is_finite() || self.special != 0.0 {
            return sum / n as f64;
        }
        let mean = self.value_times(-BY) / n as f64 * 2f64.powi(BY);
        // The rounding of the sum can take the mean of the greatest numbers past them.
        mean.clamp(-f64::MAX, f64::MAX)
    }

    /// The double nearest the sum times 2 to the power `power`; an infinite or `NaN` sum as
    /// it is.
    fn value_times(&self, power: i32) -> f64 {
        if self.special != 0.0 {
            return self.special;
        }
        let mut s = self.clone();
        s.carry();
        let negative = s.limbs[LIMBS - 1] < 0;
        if negative {
            s.limbs.iter_mut().for_each(|l| *l = -*l);
            s.carry();
        }
        let Some(top) = s.limbs.iter().rposition(|&l| l != 0) else {
            return 0.0;
        };
        // The three highest limbs, and whether a lower one is not zero.
        let low = top.saturating_sub(2);
        let mut head = 0u128;
        for &l in s.limbs[low..=top].iter().rev() {
            head = head << 32 | l as u128;
        }
        let rest = s.limbs[..low].iter().any(|&l| l != 0);
        let mut exponent = 32 * low as i32 - 1074 + power;
        let bits = 128 - head.leading_zeros() as i32;
        if bits > 53 {
            let shift = bits - 53;
            let half = 1u128 << (shift - 1);
            let tail = head & ((1u128 << shift) - 1);
            head >>= shift;
            exponent += shift;
            if tail > half || (tail == half && (rest || head & 1 == 1)) {
                head += 1;
            }
        }
        // `head` has at most 53 bits, so each factor and product is exact
        // unless it overflows.
        let mut x = head as f64;
        while exponent > 0 {
            let step = exponent.min(1000);
            x *= 2f64.powi(step);
            exponent -= step;
        }
        while exponent < 0 {
            let step = exponent.max(-1000);
            x *= 2f64.powi(step);
            exponent -= step;
        }
        if negative { -x } else { x }
    }
}

#[cfg(test)]
mod tests {
    use super::ExactSum;

    fn sum(xs: &[f64]) -> f64 {
        let mut s = ExactSum::default();
        xs.iter().for_each(|&x| s.add(x));
        s.value()
    }

    #[test]
    fn the_sum_is_rounded_once() {
        assert_eq!(sum(&[]), 0.0);
        assert_eq!(sum(&[0.1, 0.2, 0.3]), 0.6);
        assert_eq!(sum(&[1e100, 1.0, -1e100]), 1.0);
        assert_eq!(sum(&[1e308, 1e308, -1e308]), 1e308);
        assert_eq!(sum(&[1e308, 1e308]), f64::INFINITY);
        assert_eq!(sum(&[-1e308, -1e308]), f64::NEG_INFINITY);
        assert_eq!(sum(&[f64::MAX]), f64::MAX);
        assert_eq!(sum(&[-5e-324, -5e-324]), -1e-323);
        assert_eq!(sum(&[f64::MIN_POSITIVE, -5e-324]), 2.225073858507201e-308);
        // A tie rounds to even, and a lower limb decides against it.
        let half = 2f64.powi(-53);
        assert_eq!(sum(&[1.0, half]), 1.0);
        assert_eq!(sum(&[1.0, half, 2f64.powi(-200)]), 1.0 + 2.0 * half);
        assert_eq!(sum(&[1.0 + 2.0 * half, half]), 1.0 + 4.0 * half);
        assert!(sum(&[f64::INFINITY, f64::NEG_INFINITY]).is_nan());
        assert!(sum(&[f64::NAN, 1.0]).is_nan());
        assert_eq!(sum(&[f64::INFINITY, 1.0]), f64::INFINITY);
    }

    #[test]
    fn the_mean_is_finite_where_the_sum_is_beyond_the_doubles() {
        let mean = |xs: &[f64]| {
            let mut s = ExactSum::default();
            xs.iter().for_each(|&x| s.add(x));
            s.mean(xs.len() as u64)
        };
        assert_eq!(mean(&[1.0, 2.0, 4.0]), 7.0 / 3.0);
        assert_eq!(mean(&[1e308, 1.5e308]), 1.25e308);
        assert_eq!(mean(&[-1e308, -1.5e308]), -1.25e308);
        for n in 1..=200 {
            let mean = mean(&vec![f64::MAX; n]);
            assert!(mean >= f64::MAX.next_down() && mean.is_finite(), "{n}");
        }
        assert_eq!(mean(&[f64::INFINITY, 1.0]), f64::INFINITY);
        assert!(mean(&[f64::INFINITY, f64::NEG_INFINITY]).is_nan());
    }

    #[test]
    fn a_merge_of_parts_is_the_sum_of_their_numbers() {
        let xs = [
            1e16,
            1.0,
            -1e16,
            1.0,
            0.1,
            2f64.powi(-60),
            -3.5e300,
            3.5e300,
        ];
        for at in 0..=xs.len() {
            let (mut a, mut b) = (ExactSum::default(), ExactSum::default());
            xs[..at].iter().for_each(|&x| a.add(x));
            xs[at..].iter().for_each(|&x| b.add(x));
            a.merge(&b);
            assert_eq!(a.value().to_bits(), sum(&xs).to_bits(), "at {at}");
            // A merged sum adds more numbers as one does.
            a.add(1.0);
            assert_eq!(a.value(), sum(&xs) + 1.0);
        }
        let mut inf = ExactSum::default();
        inf.add(f64::INFINITY);
        let mut one = ExactSum::default();
        one.add(1.0);
        one.merge(&inf);
        assert_eq!(one.value(), f64::INFINITY);
    }

    #[test]
    fn the_order_of_the_numbers_does_not_matter() {
        let mut x = 0x9e37_79b9_7f4a_7c15u64;
        let mut xs = Vec::new();
        for _ in 0..5000 {
            x ^= x << 13;
            x ^= x >> 7;
            x ^= x << 17;
            let e = (x % 120) as i32 - 60;
            xs.push((x >> 12) as f64 * 2f64.powi(e) * if x & 1 == 0 { 1.0 } else { -1.0 });
        }
        let one = sum(&xs);
        xs.reverse();
        assert_eq!(one, sum(&xs));
        xs.sort_by(f64::total_cmp);
        assert_eq!(one, sum(&xs));
        let negated: Vec<f64> = xs.iter().map(|x| -x).collect();
        assert_eq!(-one, sum(&negated));
    }
}

/// A sum of doubles as a pair of doubles, with a bound on its error, which
/// gives the exact sum, rounded once, where the bound decides it.
///
/// Each addition splits by TwoSum into the rounded sum `hi` and its exact
/// error, which TwoSum adds to `lo` in turn; so `hi`, `lo`, and the errors of
/// the additions to `lo` sum exactly to the numbers, and `err`, the sum of
/// those errors' magnitudes, bounds what `hi + lo` leaves out. Where `err` is
/// 0, `hi + lo` is the exact sum, ties included.
#[derive(Clone, Copy, Default)]
pub(crate) struct PairSum {
    hi: f64,
    lo: f64,
    err: f64,
}

/// `a + b` and its exact error (Knuth's TwoSum).
#[inline]
fn two_sum(a: f64, b: f64) -> (f64, f64) {
    let s = a + b;
    let bb = s - a;
    (s, (a - (s - bb)) + (b - bb))
}

impl PairSum {
    /// Adds `x`.
    #[inline]
    pub fn add(&mut self, x: f64) {
        let (s, e) = two_sum(self.hi, x);
        let (l, e2) = two_sum(self.lo, e);
        self.hi = s;
        self.lo = l;
        self.err += e2.abs();
    }

    /// The sum of whole numbers `s`, exactly: `s` rounded and what the
    /// rounding leaves out, which is exact in a double where `|s| < 2^63`.
    pub fn of_integer(s: i64) -> PairSum {
        let hi = s as f64;
        PairSum {
            hi,
            lo: (i128::from(s) - hi as i128) as f64,
            err: 0.0,
        }
    }

    /// Adds the numbers of `other`, of which the exact sum is the same in either
    /// order.
    pub fn merge(&mut self, other: &PairSum) {
        let (h, e) = two_sum(self.hi, other.hi);
        let (l, e2) = two_sum(self.lo, other.lo);
        let (l, e3) = two_sum(l, e);
        self.hi = h;
        self.lo = l;
        self.err += other.err + e2.abs() + e3.abs();
    }

    /// The exact sum, rounded once, ties to even; `None` where the bound does
    /// not decide the rounding, or a number is not finite.
    pub fn value(&self) -> Option<f64> {
        // The exact sum is `hi + lo + d`, with `|d|` at most `err` (and `err`
        // rounded at most by a relative `n u`, for `n` numbers added, which
        // the factor of 2 covers). Without an error of an addition to `lo`,
        // `hi + lo` is the exact sum.
        rounding(self.hi, self.lo, 2.0 * self.err)
    }
}

/// The double nearest `hi + lo + d`, for any `|d|` at most `bound`: `hi +
/// lo` rounded where `bound` is 0, and where `hi + lo` lies strictly
/// between the midpoints of its rounding and of that rounding's neighbors by
/// more than `2 bound`, whose gaps differ at a power of 2; `None` where it
/// does not, or where a number is not finite.
fn rounding(hi: f64, lo: f64, bound: f64) -> Option<f64> {
    if !(hi.is_finite() && lo.is_finite() && bound.is_finite()) {
        return None;
    }
    let (r, t) = two_sum(hi, lo);
    if !r.is_finite() {
        return None;
    }
    if bound == 0.0 {
        return Some(r);
    }
    // At the largest finite magnitude a neighbor is infinite, and the
    // midpoint test has no gap to measure: the exact sum decides.
    let (above, below) = (r.next_up(), r.next_down());
    if !above.is_finite() || !below.is_finite() {
        return None;
    }
    let up = (above - r) / 2.0 - t;
    let down = (r - below) / 2.0 + t;
    (up > 2.0 * bound && down > 2.0 * bound).then_some(r)
}

/// The [`PairSum`]s of `W` columns, each part an array of the columns, so
/// that the additions of one row to the columns run side by side.
#[derive(Clone, Copy)]
pub(crate) struct PairSums<const W: usize> {
    hi: [f64; W],
    lo: [f64; W],
    err: [f64; W],
}

impl<const W: usize> Default for PairSums<W> {
    fn default() -> Self {
        PairSums {
            hi: [0.0; W],
            lo: [0.0; W],
            err: [0.0; W],
        }
    }
}

impl<const W: usize> PairSums<W> {
    /// Adds `x[c]` to column `c`, as [`PairSum::add`] does.
    #[inline(always)]
    pub fn add(&mut self, x: [f64; W]) {
        for c in 0..W {
            let (s, e) = two_sum(self.hi[c], x[c]);
            let (l, e2) = two_sum(self.lo[c], e);
            self.hi[c] = s;
            self.lo[c] = l;
            self.err[c] += e2.abs();
        }
    }

    /// Adds the numbers of `other`, column by column, as [`PairSum::merge`]
    /// does.
    pub fn merge(&mut self, other: &PairSums<W>) {
        for c in 0..W {
            let mut s = self.column(c);
            s.merge(&other.column(c));
            self.hi[c] = s.hi;
            self.lo[c] = s.lo;
            self.err[c] = s.err;
        }
    }

    /// The sum of column `c`.
    pub fn column(&self, c: usize) -> PairSum {
        PairSum {
            hi: self.hi[c],
            lo: self.lo[c],
            err: self.err[c],
        }
    }
}

/// The sums of `W` columns of a group as pairs of doubles, `hi` biased by a
/// power of 2 of its column, `σ` of [`Bias`] (Dekker's FastTwoSum against a
/// fixed exponent).
///
/// `hi` starts at `1.5σ`, and each cell of the column has `|x| ≤ σ / (4 n)`,
/// `n` the rows of the largest group, so that every `hi` lies in `[σ, 2σ)`,
/// whose doubles are the multiples of `2ρ`, `ρ = σ 2^-53`. With `hi ≥ |x|`,
/// the error `x - (t - hi)` of `t = hi + x` is exact, at most `ρ` in
/// magnitude, and adds to `lo`; the sum of the group is `(hi - 1.5σ) + Σ e`,
/// whose first term is exact. Four operations add a cell. `lo` holds `Σ e`
/// exactly where every nonzero cell has a magnitude of at least `λ` of
/// [`Bias`]; otherwise its error is at most `γ(m) m ρ` for `m` errors
/// (Higham, any order of the additions).
#[derive(Clone, Copy)]
#[repr(C, align(64))]
pub(crate) struct BiasedSums<const W: usize> {
    hi: [f64; W],
    lo: [f64; W],
}

impl<const W: usize> BiasedSums<W> {
    /// The sums of no cells in the columns of `bias`.
    pub fn new(bias: &[Bias; W]) -> BiasedSums<W> {
        BiasedSums {
            hi: bias.map(|b| 1.5 * b.sigma),
            lo: [0.0; W],
        }
    }

    /// Adds `x[c]` to column `c`, each within the bound of its column.
    #[inline(always)]
    pub fn add(&mut self, x: [f64; W]) {
        let (hi, lo) = (self.hi, self.lo);
        let mut t = [0.0; W];
        let mut l = [0.0; W];
        for c in 0..W {
            t[c] = hi[c] + x[c];
            l[c] = lo[c] + (x[c] - (t[c] - hi[c]));
        }
        self.hi = t;
        self.lo = l;
    }

    /// Adds `x` to column `c`, within the bound of its column; an infinity
    /// makes the sum not finite.
    pub fn add_one(&mut self, c: usize, x: f64) {
        let t = self.hi[c] + x;
        self.lo[c] += x - (t - self.hi[c]);
        self.hi[c] = t;
    }

    /// The sum of column `c` held against `to` in place of `from`, a larger
    /// power of 2: `hi - 1.5 from`, exact, added to `1.5 to`, one more error.
    pub fn rebase(&mut self, c: usize, from: f64, to: f64) {
        let d = self.hi[c] - 1.5 * from;
        self.hi[c] = 1.5 * to;
        self.add_one(c, d);
    }

    /// Adds the sums of `other`, of other rows, against the same `sigma` of
    /// each column: one more error in each column.
    pub fn merge(&mut self, other: &BiasedSums<W>, sigma: &[f64; W]) {
        for c in 0..W {
            let d = other.hi[c] - 1.5 * sigma[c];
            self.lo[c] += other.lo[c];
            self.add_one(c, d);
        }
    }

    /// The biased `hi` of column `c`.
    #[inline(always)]
    pub fn hi(&self, c: usize) -> f64 {
        self.hi[c]
    }

    /// The sum of the errors of column `c`.
    #[inline(always)]
    pub fn lo(&self, c: usize) -> f64 {
        self.lo[c]
    }

    /// The exact sum of column `c`, of a group of `n` cells, rounded once,
    /// ties to even; `None` where the bound does not decide the rounding, a
    /// sum is not finite, or the column is summed by the exact pass.
    pub fn value(&self, c: usize, bias: &Bias, n: usize) -> Option<f64> {
        let (sigma, hi) = (bias.sigma, self.hi[c]);
        if bias.exact_only || !(hi >= sigma && hi < 2.0 * sigma) {
            return None;
        }
        let errors = n + bias.extra as usize;
        if bias.certified && errors <= bias.cap {
            // `lo` is exact and finite, and `hi - 1.5σ` is exact: their sum,
            // rounded once, is the exact sum rounded.
            return Some((hi - 1.5 * sigma) + self.lo[c]);
        }
        // The bound `γ(m) m ρ` of `m` errors, `ρ = σ 2^-53`, with a factor of
        // 2 for `γ(m) ≤ 2 m u` and the rounding of the bound.
        let m = errors as f64;
        rounding(
            hi - 1.5 * sigma,
            self.lo[c],
            m * m * sigma * 2f64.powi(-105),
        )
    }
}

/// The sum of numbers of a known largest magnitude, added `W` side by side in a
/// [`BiasedSums`] of one power of 2, in parts of at most [`LaneSums::PART`] additions, so
/// that the bound on the error stays far below the last bit of the sum.
pub(crate) struct LaneSums<const W: usize> {
    bias: Bias,
    total: PairSum,
}

impl<const W: usize> LaneSums<W> {
    /// The most additions to each column of a part.
    pub const PART: usize = 1 << 13;

    /// The sum of no numbers, for `n` of a magnitude of at most `most`.
    pub fn new(most: f64, n: usize) -> LaneSums<W> {
        LaneSums {
            bias: Bias::new(most, n.div_ceil(W).min(Self::PART)),
            total: PairSum::default(),
        }
    }

    /// The sums of a part, of no numbers.
    #[inline]
    pub fn part(&self) -> BiasedSums<W> {
        BiasedSums::new(&[self.bias; W])
    }

    /// Adds the numbers of `part`, of `adds` additions to each column. `hi - 1.5σ` of a
    /// column is exact, and `lo` errs by at most the bound of [`BiasedSums::value()`].
    pub fn take(&mut self, part: &BiasedSums<W>, adds: usize) {
        debug_assert!(adds <= self.bias.rows, "{adds} additions");
        let sigma = self.bias.sigma;
        for c in 0..W {
            self.total.add(part.hi[c] - 1.5 * sigma);
            self.total.add(part.lo[c]);
        }
        let m = adds as f64;
        self.total.err += W as f64 * m * m * sigma * 2f64.powi(-105);
    }

    /// The exact sum, rounded once, ties to even; `None` where the bound does not decide
    /// the rounding.
    pub fn value(&self) -> Option<f64> {
        match self.bias.exact_only {
            true => None,
            false => self.total.value(),
        }
    }
}

/// The power of 2 of a column of [`BiasedSums`], and the bounds of its cells.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Bias {
    /// `σ`, a power of 2 at least `4 n` times the largest magnitude of the
    /// cells added, `n` the rows of the largest group.
    pub sigma: f64,
    /// The least `σ` of the errors of the column.
    pub least: f64,
    /// `n`.
    pub rows: usize,
    /// The errors of a group that the certificate covers: a power of 2 at
    /// least `n` and [`EXTRA_ERRORS`].
    pub cap: usize,
    /// The errors of each group beyond one for each cell: one for each
    /// rebase and each merge.
    pub extra: u32,
    /// Whether every nonzero cell added has a magnitude of at least
    /// [`Bias::least_magnitude`], so that `lo` is exact.
    pub certified: bool,
    /// Whether a cell's magnitude exceeds what a `σ` of at most 2^1022 holds:
    /// every sum of the column takes the exact pass.
    pub exact_only: bool,
}

/// The errors of a group beyond its cells that the certificate of a column
/// covers: its rebases and merges.
pub(crate) const EXTRA_ERRORS: usize = 64;

/// The least `σ`, 2^-960, so that `ρ` and `λ` are normal doubles.
const LEAST_SIGMA: f64 = f64::from_bits(63 << 52);

impl Bias {
    /// The bias of a column whose cells have magnitudes to about `largest`,
    /// in groups of at most `rows` rows: `σ` at least twice what they need.
    pub fn new(largest: f64, rows: usize) -> Bias {
        let rows = rows.max(1);
        match sigma_for(largest, rows, 2.0) {
            Some(sigma) => Bias {
                sigma,
                least: sigma,
                rows,
                cap: (rows + EXTRA_ERRORS).next_power_of_two(),
                extra: 0,
                certified: true,
                exact_only: false,
            },
            None => Bias {
                sigma: 1.0,
                least: 1.0,
                rows,
                cap: 1,
                extra: 0,
                certified: false,
                exact_only: true,
            },
        }
    }

    /// The largest magnitude of a cell that the loop adds: `σ / (4 n)`.
    pub fn largest_magnitude(&self) -> f64 {
        self.sigma / (4.0 * self.rows as f64)
    }

    /// `λ`, the least magnitude of a nonzero cell that keeps `lo` exact: a
    /// cell of at least `λ` is a multiple of `τ = λ 2^-52`, so is each error,
    /// and each sum of at most `cap` errors of at most `ρ` holds in a
    /// double, `cap ρ ≤ 2^53 τ`.
    pub fn least_magnitude(&self) -> f64 {
        self.sigma * self.cap as f64 * 2f64.powi(-54)
    }

    /// The bounds of the bits of a cell's magnitude that the loop adds
    /// without a second reading: at most the first, and, less 1 (so that 0
    /// wraps above it), at least the second; a `NaN` and an infinity lie
    /// above the first.
    pub fn bounds(&self) -> (u64, u64) {
        if self.exact_only {
            return (f64::MAX.to_bits(), 0);
        }
        let least = if self.certified {
            self.least_magnitude().to_bits() - 1
        } else {
            0
        };
        (self.largest_magnitude().to_bits(), least)
    }

    /// The `σ` that holds a cell of magnitude `x`, 16 times what it needs;
    /// `None` past 2^1022.
    pub fn grown(&self, x: f64) -> Option<f64> {
        sigma_for(x, self.rows, 16.0)
    }

    /// Leaves every sum of the column to the exact pass.
    pub fn give_up(&mut self) {
        self.exact_only = true;
        self.certified = false;
    }

    /// Takes `to` as `σ`, after each group's sums are held against it: one
    /// more error, and the certificate where the errors held against the
    /// least `σ` are multiples of the new `τ`, which `λ ≤ least` gives, and
    /// the errors beyond the cells are at most [`EXTRA_ERRORS`].
    pub fn take(&mut self, to: f64) {
        self.sigma = to;
        self.extra += 1;
        if self.least_magnitude() > self.least || self.extra as usize > EXTRA_ERRORS {
            self.certified = false;
        }
    }
}

/// The least power of 2 at least `4 rows x margin`, and at least
/// [`LEAST_SIGMA`]; `None` past 2^1022, or where `x` is not finite.
fn sigma_for(x: f64, rows: usize, margin: f64) -> Option<f64> {
    let need = 4.0 * rows as f64 * x * margin;
    if need.is_nan() || need > 2f64.powi(1022) {
        return None;
    }
    if need <= LEAST_SIGMA {
        return Some(LEAST_SIGMA);
    }
    let bits = need.to_bits();
    let power = f64::from_bits(bits & !((1u64 << 52) - 1));
    Some(if power == need { power } else { 2.0 * power })
}

#[cfg(test)]
mod pair_tests {
    use super::{ExactSum, PairSum};

    #[test]
    fn a_sum_at_the_largest_double_leaves_the_bound() {
        let big = f64::MAX;
        let xs = [big, 2f64.powi(970) - 2f64.powi(918)]
            .into_iter()
            .chain(std::iter::repeat_n(2f64.powi(915), 8));
        let mut s = PairSum::default();
        for x in xs {
            s.add(x);
        }
        assert_eq!(s.value(), None);
    }

    struct Random(u64);

    impl Random {
        fn next(&mut self) -> u64 {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;
            self.0
        }
        fn number(&mut self) -> f64 {
            let unit = (self.next() >> 11) as f64 / (1u64 << 53) as f64 - 0.5;
            let scale = 2f64.powi((self.next() % 80) as i32 - 40);
            unit * scale
        }
    }

    #[test]
    fn a_pair_sum_is_the_exact_sum_where_it_decides() {
        let mut r = Random(0x9e37_79b9_7f4a_7c15);
        let mut decided = 0;
        for case in 0..4000usize {
            let n = 1 + (r.next() % 200) as usize;
            let mut xs: Vec<f64> = (0..n).map(|_| r.number()).collect();
            // Cancellation: a large number and its negative.
            if case % 3 == 0 {
                xs.push(1e16);
                xs.push(-1e16);
            }
            // Ties: halves of the last place.
            if case % 5 == 0 {
                xs = vec![
                    1.0,
                    f64::EPSILON / 2.0,
                    f64::EPSILON / 4.0,
                    -f64::EPSILON / 4.0,
                ];
            }
            let mut exact = ExactSum::default();
            let mut bounded = PairSum::default();
            for &x in &xs {
                exact.add(x);
                bounded.add(x);
            }
            // A sum that lies on a midpoint, or that cancels, is not decided.
            if let Some(v) = bounded.value() {
                assert_eq!(v.to_bits(), exact.value().to_bits(), "{xs:?}");
                decided += 1;
            }
        }
        assert!(decided > 3000, "{decided}");
    }

    #[test]
    fn the_pair_of_a_whole_number_is_exact() {
        let big = i64::MAX - ((1 << 31) - 1);
        for s in [
            0,
            1,
            -1,
            (1 << 53) + 1,
            -(1 << 53) - 3,
            big,
            -big,
            123_456_789_012_345,
        ] {
            let p = PairSum::of_integer(s);
            assert_eq!(p.hi as i128 + p.lo as i128, i128::from(s), "{s}");
            assert_eq!(p.err, 0.0);
            assert_eq!(p.value(), Some(s as f64), "{s}");
        }
    }

    #[test]
    fn the_pairs_of_columns_are_the_pairs_of_each_column() {
        let mut r = Random(0x0123_4567_89ab_cdef);
        let mut together = super::PairSums::<3>::default();
        let mut alone = [PairSum::default(); 3];
        for _ in 0..500 {
            let x = [r.number(), r.number() * 1e10, -r.number()];
            together.add(x);
            for (a, v) in alone.iter_mut().zip(x) {
                a.add(v);
            }
        }
        for (c, b) in alone.iter().enumerate() {
            let a = together.column(c);
            assert_eq!(
                (a.hi.to_bits(), a.lo.to_bits(), a.err.to_bits()),
                (b.hi.to_bits(), b.lo.to_bits(), b.err.to_bits())
            );
        }
    }

    #[test]
    fn a_pair_sum_does_not_decide_what_overflows() {
        let mut b = PairSum::default();
        b.add(f64::MAX);
        b.add(f64::MAX);
        assert_eq!(b.value(), None);
        let mut b = PairSum::default();
        b.add(f64::INFINITY);
        assert_eq!(b.value(), None);
    }

    #[test]
    fn a_pair_sum_decides_ties_and_merges_at_every_split() {
        let mut r = Random(0x2545_f491_4f6c_dd1d);
        for _ in 0..3000 {
            let n = 2 + (r.next() % 30) as usize;
            let xs: Vec<f64> = (0..n).map(|_| r.number()).collect();
            let mut exact = ExactSum::default();
            xs.iter().for_each(|&x| exact.add(x));
            let want = exact.value().to_bits();
            let mut whole = PairSum::default();
            xs.iter().for_each(|&x| whole.add(x));
            // Few full doubles often sum to a midpoint: decided all the same.
            assert_eq!(whole.value().map(f64::to_bits), Some(want), "{xs:?}");
            for at in 0..=n {
                let (mut a, mut b) = (PairSum::default(), PairSum::default());
                xs[..at].iter().for_each(|&x| a.add(x));
                xs[at..].iter().for_each(|&x| b.add(x));
                a.merge(&b);
                if let Some(v) = a.value() {
                    assert_eq!(v.to_bits(), want, "{xs:?} at {at}");
                }
            }
        }
        // A tie of halves of the last place rounds to even.
        let mut t = PairSum::default();
        for x in [1.0, f64::EPSILON / 2.0] {
            t.add(x);
        }
        assert_eq!(t.value(), Some(1.0));
    }
}
