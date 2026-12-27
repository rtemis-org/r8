//! The curves fitted to points: a generalized linear model of a straight line, and an additive
//! model of a smooth curve, each with its pointwise 95% confidence band: at each place alone,
//! an interval that covers the mean there in about 95% of samples. The band of Gaussian values takes
//! its width from Student's t distribution at the residual degrees of freedom, and that of the
//! other families from the normal distribution, on the scale of the link.
//!
//! The smooth curve is a cubic regression spline with a penalty on its curvature, whose
//! smoothness restricted maximum likelihood (REML) selects, by Wood (2017), Generalized
//! Additive Models, 2nd edition, sections 5.3.1 and 6.2, and Wood (2011), Journal of the
//! Royal Statistical Society B 73:3-36.

/// The knots of a smooth curve, whose values there are its coefficients.
const KNOTS: usize = 10;
/// The fewest distinct places of a smooth curve.
pub(crate) const FEWEST_PLACES: usize = KNOTS;
/// The fewest points of a curve. A straight line passes through two, which leave no residual
/// degrees of freedom and so no band.
pub(crate) const FEWEST_POINTS: usize = 2;
/// The 0.975 quantile of the normal distribution, which with its opposite bounds 95% of it.
const NORMAL: f64 = 1.959_963_984_540_054;
/// The most steps of a reweighted fit.
const MOST_STEPS: usize = 100;

/// The distribution of the values around a curve, with the link of its mean: the identity,
/// the logit, or the logarithm.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Family {
    Gaussian,
    Binomial,
    Poisson,
}

/// A fitted curve at points along the axis.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Fit {
    pub x: Vec<f64>,
    pub fitted: Vec<f64>,
    /// The lower and the upper bounds of the band; `None` without residual degrees of freedom.
    pub band: Option<(Vec<f64>, Vec<f64>)>,
    /// The part of the variance that the curve explains: of a Gaussian fit alone, and `None`
    /// where the values are all equal.
    pub rsq: Option<f64>,
}

/// Why points have no fit.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum NoFit {
    /// Fewer than [`FEWEST_POINTS`].
    Rows(u64),
    /// Every point has one `x`.
    OnePlace,
    /// Fewer distinct values of `x` than a smooth curve has knots.
    Places(u64),
    /// Every value of the outcome is the same, so that its curve has no finite slope.
    OneOutcome,
    /// A value of `x` separates the outcomes, so that the slope has no limit.
    Separated,
    /// The values of a density are all equal, or those of each group are, so that nothing
    /// gives its bandwidth.
    Alike { in_groups: bool },
    /// The steps of the fit reach no end.
    Unsteady,
}

impl Family {
    /// The mean at the value `eta` of the predictor.
    fn mean(self, eta: f64) -> f64 {
        match self {
            Family::Gaussian => eta,
            Family::Binomial => 1.0 / (1.0 + (-eta).exp()),
            Family::Poisson => eta.exp(),
        }
    }

    /// The predictor from which the steps start at a value `y`.
    fn start(self, y: f64) -> f64 {
        match self {
            Family::Gaussian => y,
            Family::Binomial => {
                let mean = (y + 0.5) / 2.0;
                (mean / (1.0 - mean)).ln()
            }
            Family::Poisson => (y + 0.1).ln(),
        }
    }

    /// The weight of a value whose mean is `mean`, and the derivative of the mean.
    fn weight(self, mean: f64) -> f64 {
        match self {
            Family::Gaussian => 1.0,
            Family::Binomial => (mean * (1.0 - mean)).max(f64::EPSILON),
            Family::Poisson => mean.max(f64::EPSILON),
        }
    }

    /// The part of a value `y` in the deviance at the value `eta` of the predictor.
    fn deviance(self, y: f64, eta: f64) -> f64 {
        let softplus = |x: f64| x.max(0.0) + (-x.abs()).exp().ln_1p();
        match self {
            Family::Gaussian => (y - eta).powi(2),
            Family::Binomial => 2.0 * (y * softplus(-eta) + (1.0 - y) * softplus(eta)),
            Family::Poisson => {
                let of = if y > 0.0 { y * (y.ln() - eta) } else { 0.0 };
                2.0 * (of - (y - eta.exp()))
            }
        }
    }
}

/// `count` places from `low` to `high`, both included, at equal distances.
fn grid(low: f64, high: f64, count: usize) -> Vec<f64> {
    let last = (count - 1) as f64;
    let mut of: Vec<f64> = (0..count)
        .map(|i| low + (high - low) * (i as f64 / last))
        .collect();
    of[count - 1] = high;
    of
}

/// The least and the greatest of `x`.
fn range(x: &[f64]) -> (f64, f64) {
    (x.iter()).fold((f64::INFINITY, f64::NEG_INFINITY), |(low, high), &x| {
        (low.min(x), high.max(x))
    })
}

fn mean(of: &[f64]) -> f64 {
    let first = of.iter().sum::<f64>() / of.len() as f64;
    first + of.iter().map(|x| x - first).sum::<f64>() / of.len() as f64
}

/// The curve at places from their predictor and its standard error.
fn curve(
    family: Family,
    x: Vec<f64>,
    predictor: &[(f64, f64)],
    quantile: Option<f64>,
    rsq: Option<f64>,
) -> Fit {
    let bound = |times: f64| {
        let at = |&(eta, error): &(f64, f64)| family.mean(eta + times * error);
        predictor.iter().map(at).collect::<Vec<_>>()
    };
    Fit {
        x,
        fitted: predictor.iter().map(|at| family.mean(at.0)).collect(),
        // Without residual degrees of freedom the standard error is undefined, and no quantile
        // is given.
        band: quantile.map(|q| (bound(-q), bound(q))),
        rsq,
    }
}

/// The part of the variance of `y` that a fit of the residual sum of squares `residual`
/// explains.
fn explained(y: &[f64], residual: f64) -> Option<f64> {
    let center = mean(y);
    let total: f64 = y.iter().map(|y| (y - center).powi(2)).sum();
    (total > 0.0).then(|| 1.0 - residual / total)
}

/// `(x, y) -> curve`: the straight line of the predictor of `family` through the points, at
/// `count` places over the range of `x`. The numbers are finite, the outcomes of a binomial
/// fit 0 or 1, and those of a Poisson fit whole and not negative.
pub(crate) fn linear(x: &[f64], y: &[f64], family: Family, count: usize) -> Result<Fit, NoFit> {
    let n = x.len();
    if n < FEWEST_POINTS {
        return Err(NoFit::Rows(n as u64));
    }
    let (low, high) = range(x);
    if low == high {
        return Err(NoFit::OnePlace);
    }
    has_slope(x, y, family, (low, high))?;
    // Places from 0 to 1, so that no square of a large one loses its digits.
    let width = high - low;
    let place = |x: f64| (x - low) / width;
    let start: Vec<(f64, f64)> = match family {
        Family::Gaussian => Vec::new(),
        _ => (y.iter())
            .map(|&y| {
                let eta = family.start(y);
                let mean = family.mean(eta);
                let weight = family.weight(mean);
                (weight, eta + (y - mean) / weight)
            })
            .collect(),
    };
    let mut line = match family {
        Family::Gaussian => Line::of(x.iter().map(|&x| place(x)), y.iter().map(|&y| (1.0, y))),
        _ => Line::of(x.iter().map(|&x| place(x)), start.iter().copied()),
    };
    let deviance = |line: &Line| -> f64 {
        let of = x.iter().zip(y);
        of.map(|(&x, &y)| family.deviance(y, line.at(place(x))))
            .sum()
    };
    let mut reached = deviance(&line);
    if family != Family::Gaussian {
        let mut is_steady = false;
        for _ in 0..MOST_STEPS {
            let working = x.iter().zip(y).map(|(&x, &y)| {
                let eta = line.at(place(x));
                let mean = family.mean(eta);
                let weight = family.weight(mean);
                (weight, eta + (y - mean) / weight)
            });
            let mut next = Line::of(x.iter().map(|&x| place(x)), working);
            let mut at = deviance(&next);
            // A step past the least deviance is halved.
            let slack = 1e-10 * (reached.abs() + 0.1);
            for _ in 0..MOST_STEPS {
                if at.is_finite() && at <= reached + slack {
                    break;
                }
                next.toward(&line);
                at = deviance(&next);
            }
            is_steady = (at - reached).abs() <= 1e-13 * (at.abs() + 0.1);
            (line, reached) = (next, at);
            if is_steady || !at.is_finite() {
                break;
            }
        }
        if !is_steady {
            return Err(NoFit::Unsteady);
        }
    }
    let degrees = (n - 2) as f64;
    let (dispersion, quantile, rsq) = match family {
        Family::Gaussian => (reached / degrees, student(degrees), explained(y, reached)),
        _ => (1.0, Some(NORMAL), None),
    };
    let x = grid(low, high, count);
    let predictor: Vec<(f64, f64)> = (x.iter())
        .map(|&x| {
            let u = place(x);
            let variance = 1.0 / line.weight + (u - line.center).powi(2) / line.spread;
            (line.at(u), (dispersion * variance).sqrt())
        })
        .collect();
    Ok(curve(family, x, &predictor, quantile, rsq))
}

/// Refuses the outcomes of which no finite line is the likeliest: those that are all equal,
/// and those that a value of `x` separates.
fn has_slope(x: &[f64], y: &[f64], family: Family, of: (f64, f64)) -> Result<(), NoFit> {
    let range_where = |is: &dyn Fn(f64) -> bool| {
        let kept = x.iter().zip(y).filter(|(_, y)| is(**y)).map(|(x, _)| *x);
        range(&kept.collect::<Vec<_>>())
    };
    match family {
        Family::Gaussian => Ok(()),
        Family::Binomial => {
            let (no, yes) = (range_where(&|y| y == 0.0), range_where(&|y| y != 0.0));
            if no.0 > no.1 || yes.0 > yes.1 {
                return Err(NoFit::OneOutcome);
            }
            match no.1 <= yes.0 || yes.1 <= no.0 {
                true => Err(NoFit::Separated),
                false => Ok(()),
            }
        }
        Family::Poisson => {
            let some = range_where(&|y| y > 0.0);
            if some.0 > some.1 {
                return Err(NoFit::OneOutcome);
            }
            // Counts at one end alone, with zeros elsewhere.
            match some.0 == some.1 && (some.0 == of.0 || some.0 == of.1) {
                true => Err(NoFit::Separated),
                false => Ok(()),
            }
        }
    }
}

/// A straight line by weighted least squares, about the weighted mean of its places.
#[derive(Debug, Clone, Copy)]
struct Line {
    weight: f64,
    center: f64,
    /// The weighted sum of the squares of the places about their center.
    spread: f64,
    level: f64,
    slope: f64,
}

impl Line {
    /// The line through the values at `places`, each with its weight.
    fn of(
        places: impl Iterator<Item = f64> + Clone,
        values: impl Iterator<Item = (f64, f64)> + Clone,
    ) -> Line {
        let points = || places.clone().zip(values.clone());
        let (mut weight, mut center, mut level) = (0.0, 0.0, 0.0);
        for (u, (w, y)) in points() {
            weight += w;
            center += w * (u - center) / weight;
            level += w * (y - level) / weight;
        }
        let (mut spread, mut along, mut left) = (0.0, 0.0, (0.0, 0.0));
        for (u, (w, y)) in points() {
            let (u, y) = (u - center, y - level);
            spread += w * u * u;
            along += w * u * y;
            left = (left.0 + w * u, left.1 + w * y);
        }
        // What the means lost to rounding.
        spread -= left.0 * left.0 / weight;
        along -= left.0 * left.1 / weight;
        Line {
            weight,
            center,
            spread,
            level,
            slope: along / spread,
        }
    }

    fn at(&self, place: f64) -> f64 {
        self.level + self.slope * (place - self.center)
    }

    /// Moves the line half of the way to `other`.
    fn toward(&mut self, other: &Line) {
        let level = self.level.midpoint(other.at(self.center));
        self.slope = self.slope.midpoint(other.slope);
        self.level = level;
    }
}

/// `(x, y) -> curve`: the smooth curve through the points, of Gaussian values, at `count`
/// places over the range of `x`.
pub(crate) fn smooth(x: &[f64], y: &[f64], count: usize) -> Result<Fit, NoFit> {
    let n = x.len();
    if n < FEWEST_POINTS {
        return Err(NoFit::Rows(n as u64));
    }
    let (low, high) = range(x);
    let width = high - low;
    let place = |x: f64| (x - low) / width;
    let mut distinct = x.to_vec();
    distinct.sort_unstable_by(f64::total_cmp);
    distinct.dedup();
    match distinct.len() {
        1 => return Err(NoFit::OnePlace),
        n if n < FEWEST_PLACES => return Err(NoFit::Places(n as u64)),
        _ => {}
    }
    distinct.iter_mut().for_each(|x| *x = place(*x));
    let spline = Spline::of(&distinct);
    let level = mean(y);

    // The rows of an interval between two knots read four numbers of the curve: its values
    // and its curvature at both ends.
    let mut intervals = [Triangle::<4>::NONE; KNOTS - 1];
    for (&x, &y) in x.iter().zip(y) {
        let (j, row) = spline.row(place(x));
        intervals[j].add(row, y - level);
    }
    let mut of = Triangle::<KNOTS>::NONE;
    for (j, interval) in intervals.iter().enumerate() {
        of.residual += interval.residual;
        for (row, y) in interval.rows.iter().zip(interval.values) {
            of.add(spline.widened(j, row), y);
        }
    }
    let most = (0..KNOTS).map(|i| of.rows[i][i].abs()).fold(0.0, f64::max);
    if (0..KNOTS).any(|i| of.rows[i][i].abs() <= 1e-12 * most) {
        return Err(NoFit::Places(distinct.len() as u64));
    }

    // In the basis of `axes` both the points and the penalty are diagonal.
    let half: Vec<_> = spline
        .penalty
        .iter()
        .map(|column| of.solved(*column))
        .collect();
    let scaled: [[f64; KNOTS]; KNOTS] =
        std::array::from_fn(|i| of.solved(std::array::from_fn(|j| half[j][i])));
    let (mut roughness, axes) = axes(scaled);
    // A straight line has no curvature.
    roughness[KNOTS - 2..].fill(0.0);
    let along = |v: &[f64; KNOTS]| -> [f64; KNOTS] {
        std::array::from_fn(|i| axes[i].iter().zip(v).map(|(a, v)| a * v).sum())
    };
    let values = along(&of.values);
    let penalized = Penalized {
        n: n as f64,
        residual: of.residual,
        // A sum of squares below the digits of the values is that of a perfect fit.
        least: f64::EPSILON.powi(2) * y.iter().map(|y| y * y).sum::<f64>(),
        values,
        roughness,
    };
    let penalty = penalized.penalty();
    let kept = roughness.map(|r| 1.0 / (1.0 + penalty * r));
    let lost = (0..KNOTS).map(|i| (values[i] * (1.0 - kept[i])).powi(2));
    let residual = of.residual + lost.sum::<f64>();
    let degrees = n as f64 - kept.iter().sum::<f64>();
    let is_some = degrees > 1e-6 * n as f64;
    let dispersion = residual / degrees;
    let x = grid(low, high, count);
    let predictor: Vec<(f64, f64)> = (x.iter())
        .map(|&x| {
            let (j, row) = spline.row(place(x));
            let v = along(&of.solved(spline.widened(j, &row)));
            let sum = |of: &dyn Fn(usize) -> f64| (0..KNOTS).map(of).sum::<f64>();
            let fitted = level + sum(&|i| v[i] * values[i] * kept[i]);
            let variance = sum(&|i| v[i] * v[i] * kept[i]);
            (fitted, (dispersion * variance).sqrt())
        })
        .collect();
    let quantile = is_some.then(|| student(degrees)).flatten();
    let rsq = explained(y, residual);
    Ok(curve(Family::Gaussian, x, &predictor, quantile, rsq))
}

/// The restricted likelihood of a smooth curve by its penalty, in the basis in which the
/// points and the penalty are diagonal.
struct Penalized {
    n: f64,
    residual: f64,
    least: f64,
    values: [f64; KNOTS],
    roughness: [f64; KNOTS],
}

impl Penalized {
    /// The criterion, twice the negative logarithm of the restricted likelihood at its greatest
    /// over the dispersion, up to a constant, and its derivative, at the logarithm `rho` of the
    /// penalty.
    fn at(&self, rho: f64) -> (f64, f64) {
        let (mut sum, mut by_sum) = (self.residual, 0.0);
        let (mut volume, mut by_volume) = (0.0, 0.0);
        let bent = KNOTS - 2;
        for i in 0..bent {
            let r = rho.exp() * self.roughness[i];
            let part = r / (1.0 + r);
            sum += self.values[i].powi(2) * part;
            by_sum += self.values[i].powi(2) * part / (1.0 + r);
            // Of the determinants, whose penalties cancel.
            volume += (1.0 + r).ln() - rho;
            by_volume += part - 1.0;
        }
        let free = self.n - 2.0;
        let kept = sum.max(self.least).max(f64::MIN_POSITIVE);
        let by_kept = if kept > sum { 0.0 } else { by_sum };
        (free * kept.ln() + volume, free * by_kept / kept + by_volume)
    }

    /// The penalty of the greatest restricted likelihood. The search starts from a grid,
    /// since the likelihood can have several maxima.
    fn penalty(&self) -> f64 {
        const STEPS: usize = 120;
        let of = &self.roughness[..KNOTS - 2];
        let low = -of[0].ln() - 14.0;
        let high = -of[KNOTS - 3].ln() + 16.0;
        let rho = |i: usize| low + (high - low) * i as f64 / STEPS as f64;
        let best = (0..=STEPS)
            .min_by(|&a, &b| self.at(rho(a)).0.total_cmp(&self.at(rho(b)).0))
            .expect("a grid");
        let (mut low, mut high) = (rho(best.saturating_sub(1)), rho((best + 1).min(STEPS)));
        if self.at(low).1 >= 0.0 {
            return low.exp();
        }
        if self.at(high).1 <= 0.0 {
            return high.exp();
        }
        for _ in 0..80 {
            let middle = low.midpoint(high);
            match self.at(middle).1 < 0.0 {
                true => low = middle,
                false => high = middle,
            }
        }
        low.midpoint(high).exp()
    }
}

/// A cubic regression spline, by its values at its knots.
struct Spline {
    knots: [f64; KNOTS],
    /// The curvature at each knot by the values at the knots, none at the first and the last.
    curvature: [[f64; KNOTS]; KNOTS],
    /// The integral of the square of the curvature, as a quadratic form of the values.
    penalty: [[f64; KNOTS]; KNOTS],
}

impl Spline {
    /// The spline whose knots are the quantiles of `places`, distinct and ascending.
    fn of(places: &[f64]) -> Spline {
        let last = places.len() - 1;
        let knots: [f64; KNOTS] = std::array::from_fn(|k| {
            let at = last as f64 * k as f64 / (KNOTS - 1) as f64;
            let below = (at as usize).min(last - 1);
            let part = at - below as f64;
            places[below] + part * (places[below + 1] - places[below])
        });
        let gap = |k: usize| knots[k + 1] - knots[k];
        const INNER: usize = KNOTS - 2;
        // The curvatures solve a system of three diagonals.
        let mut right = [[0.0; KNOTS]; INNER];
        let mut diagonal = [0.0; INNER];
        for (i, row) in right.iter_mut().enumerate() {
            row[i] = 1.0 / gap(i);
            row[i + 1] = -1.0 / gap(i) - 1.0 / gap(i + 1);
            row[i + 2] = 1.0 / gap(i + 1);
            diagonal[i] = (gap(i) + gap(i + 1)) / 3.0;
        }
        let second = right;
        for i in 1..INNER {
            let beside = gap(i) / 6.0;
            let times = beside / diagonal[i - 1];
            diagonal[i] -= times * beside;
            let above = right[i - 1];
            for (at, above) in right[i].iter_mut().zip(above) {
                *at -= times * above;
            }
        }
        let mut curvature = [[0.0; KNOTS]; KNOTS];
        for i in (0..INNER).rev() {
            for k in 0..KNOTS {
                let after = if i + 1 < INNER {
                    gap(i + 1) / 6.0 * curvature[i + 2][k]
                } else {
                    0.0
                };
                curvature[i + 1][k] = (right[i][k] - after) / diagonal[i];
            }
        }
        let penalty = std::array::from_fn(|a| {
            std::array::from_fn(|b| (0..INNER).map(|i| second[i][a] * curvature[i + 1][b]).sum())
        });
        Spline {
            knots,
            curvature,
            penalty,
        }
    }

    /// The interval of the knots that holds `place`, and the weights there of the values at
    /// its two ends and of the curvatures at them.
    fn row(&self, place: f64) -> (usize, [f64; 4]) {
        let inner = &self.knots[1..KNOTS - 1];
        let j = inner.partition_point(|&k| k <= place);
        let gap = self.knots[j + 1] - self.knots[j];
        let (after, before) = (place - self.knots[j], self.knots[j + 1] - place);
        let bend = |part: f64| (part * part * part / gap - gap * part) / 6.0;
        (j, [before / gap, after / gap, bend(before), bend(after)])
    }

    /// The weights `row` of the interval `j` as weights of the values at every knot.
    fn widened(&self, j: usize, row: &[f64; 4]) -> [f64; KNOTS] {
        let mut of: [f64; KNOTS] = std::array::from_fn(|k| {
            row[2] * self.curvature[j][k] + row[3] * self.curvature[j + 1][k]
        });
        of[j] += row[0];
        of[j + 1] += row[1];
        of
    }
}

/// The triangular factor of rows of `W` weights, each with a value, and what the rows leave
/// of the values: the sum of the squares of the residuals.
#[derive(Clone, Copy)]
struct Triangle<const W: usize> {
    rows: [[f64; W]; W],
    values: [f64; W],
    residual: f64,
}

impl<const W: usize> Triangle<W> {
    const NONE: Triangle<W> = Triangle {
        rows: [[0.0; W]; W],
        values: [0.0; W],
        residual: 0.0,
    };

    /// Turns the row `row`, whose value is `value`, into the factor.
    fn add(&mut self, mut row: [f64; W], mut value: f64) {
        for i in 0..W {
            if row[i] == 0.0 {
                continue;
            }
            let (a, b) = (self.rows[i][i], row[i]);
            let length = (a * a + b * b).sqrt();
            let (c, s) = (a / length, b / length);
            self.rows[i][i] = length;
            for (kept, at) in self.rows[i][i + 1..].iter_mut().zip(&mut row[i + 1..]) {
                (*kept, *at) = (c * *kept + s * *at, c * *at - s * *kept);
            }
            let kept = self.values[i];
            self.values[i] = c * kept + s * value;
            value = c * value - s * kept;
        }
        self.residual += value * value;
    }

    /// The solution `v` of `R'v = of`, where `R` is the factor.
    fn solved(&self, mut of: [f64; W]) -> [f64; W] {
        for i in 0..W {
            of[i] /= self.rows[i][i];
            for j in i + 1..W {
                of[j] -= self.rows[i][j] * of[i];
            }
        }
        of
    }
}

/// The eigenvalues of the symmetric matrix `of`, descending, and their eigenvectors, by
/// Jacobi's rotations.
fn axes<const W: usize>(mut of: [[f64; W]; W]) -> ([f64; W], [[f64; W]; W]) {
    let mut axes: [[f64; W]; W] =
        std::array::from_fn(|i| std::array::from_fn(|j| if i == j { 1.0 } else { 0.0 }));
    for _ in 0..60 {
        let beside: f64 = (0..W)
            .flat_map(|i| (0..i).map(move |j| (i, j)))
            .map(|(i, j)| of[i][j].powi(2))
            .sum();
        let on: f64 = (0..W).map(|i| of[i][i].powi(2)).sum();
        if beside <= 1e-32 * on {
            break;
        }
        for p in 0..W {
            for q in p + 1..W {
                if of[p][q] == 0.0 {
                    continue;
                }
                let turn = (of[q][q] - of[p][p]) / (2.0 * of[p][q]);
                let t = turn.signum() / (turn.abs() + (turn * turn + 1.0).sqrt());
                let c = 1.0 / (t * t + 1.0).sqrt();
                let s = t * c;
                for row in &mut of {
                    (row[p], row[q]) = (c * row[p] - s * row[q], s * row[p] + c * row[q]);
                }
                for matrix in [&mut of, &mut axes] {
                    let (above, below) = matrix.split_at_mut(q);
                    for (a, b) in above[p].iter_mut().zip(&mut below[0]) {
                        (*a, *b) = (c * *a - s * *b, s * *a + c * *b);
                    }
                }
            }
        }
    }
    let mut order: [usize; W] = std::array::from_fn(|i| i);
    order.sort_by(|&a, &b| of[b][b].total_cmp(&of[a][a]));
    (order.map(|i| of[i][i]), order.map(|i| axes[i]))
}

/// `degrees -> quantile`: the 0.975 quantile of Student's t distribution; `None` where
/// `degrees` is so low that it is above 10^9.
fn student(degrees: f64) -> Option<f64> {
    if degrees.is_nan() || degrees <= 0.0 {
        return None;
    }
    if degrees >= 500.0 {
        // Abramowitz and Stegun (1964), 26.7.5.
        let z = NORMAL;
        let square = z * z;
        let first = z * (square + 1.0) / 4.0;
        let second = z * ((5.0 * square + 16.0) * square + 3.0) / 96.0;
        let third = z * (((3.0 * square + 19.0) * square + 17.0) * square - 15.0) / 384.0;
        return Some(z + (first + (second + third / degrees) / degrees) / degrees);
    }
    let (mut low, mut high) = (NORMAL.ln(), 1e9_f64.ln());
    if beyond(high.exp(), degrees) > 0.05 {
        return None;
    }
    for _ in 0..100 {
        let middle = low.midpoint(high);
        match beyond(middle.exp(), degrees) > 0.05 {
            true => low = middle,
            false => high = middle,
        }
    }
    Some(low.midpoint(high).exp())
}

/// The probability that a value of Student's t distribution is farther from 0 than `t`: the
/// regularized incomplete beta function, by its continued fraction.
fn beyond(t: f64, degrees: f64) -> f64 {
    let (a, b) = (degrees / 2.0, 0.5);
    let x = degrees / (degrees + t * t);
    let rest = t * t / (degrees + t * t);
    let scale = (ln_gamma(a + b) - ln_gamma(a) - ln_gamma(b) + a * x.ln() + b * rest.ln()).exp();
    match x < (a + 1.0) / (a + b + 2.0) {
        true => scale * fraction(x, a, b) / a,
        false => 1.0 - scale * fraction(rest, b, a) / b,
    }
}

/// The continued fraction of the incomplete beta function, by Lentz's method.
fn fraction(x: f64, a: f64, b: f64) -> f64 {
    let far = |x: f64| if x.abs() < 1e-300 { 1e-300 } else { x };
    let (mut c, mut d) = (1.0, 1.0 / far(1.0 - (a + b) * x / (a + 1.0)));
    let mut of = d;
    for m in 1..1000 {
        let m = f64::from(m);
        let even = m * (b - m) * x / ((a + 2.0 * m - 1.0) * (a + 2.0 * m));
        let odd = -(a + m) * (a + b + m) * x / ((a + 2.0 * m) * (a + 2.0 * m + 1.0));
        let mut turn = 1.0;
        for step in [even, odd] {
            d = 1.0 / far(1.0 + step * d);
            c = far(1.0 + step / c);
            turn = c * d;
            of *= turn;
        }
        if (turn - 1.0).abs() < 1e-15 {
            break;
        }
    }
    of
}

/// The logarithm of the gamma function above 0, by Stirling's series.
fn ln_gamma(x: f64) -> f64 {
    let (mut x, mut below) = (x, 0.0);
    while x < 12.0 {
        below += x.ln();
        x += 1.0;
    }
    let square = 1.0 / (x * x);
    let series = (1.0 / 12.0
        - square * (1.0 / 360.0 - square * (1.0 / 1260.0 - square * (1.0 / 1680.0))))
        / x;
    (x - 0.5) * x.ln() - x + 0.5 * std::f64::consts::TAU.ln() + series - below
}

#[cfg(test)]
mod tests;
