//! Gaussian kernel densities: the bandwidth, and the curve at places along the axis.

use std::f64::consts::PI;

use crate::rules::Statistics;

/// The places of a curve.
pub(crate) const PLACES: usize = 512;
/// The bandwidths between the outermost values and the ends of a curve, past which the density
/// is near 0.
const PAST_THE_ENDS: f64 = 3.0;
/// The bins of a bandwidth. A value stands in two bins by its distance to each, so that the
/// error of the density is of the order of the square of a bin.
const BINS: f64 = 256.0;
/// The bandwidths from a value at which its kernel falls below the last digit of a sum.
const REACH: f64 = 8.5;

/// `statistics -> bandwidth`: the rule of thumb of Silverman (1986), Density Estimation,
/// equation 3.31, with the interquartile range divided by 1.34, as `nrd0` in R states it: 0.9
/// times the lesser of the standard deviation and that quotient, divided by the fifth root of the
/// number of values. The standard deviation stands alone where the quartiles are equal. `None`
/// for values that are all equal.
pub(crate) fn bandwidth(of: &Statistics) -> Option<f64> {
    let sd = of.sd.filter(|sd| *sd > 0.0)?;
    let spread = (of.upper_quartile - of.lower_quartile) / 1.34;
    let spread = if spread > 0.0 { spread.min(sd) } else { sd };
    Some(0.9 * spread * (of.n as f64).powf(-0.2))
}

/// The ends of a curve that falls to 0 on both sides of `ascending`.
pub(crate) fn past_the_ends(ascending: &[f64], bandwidth: f64) -> (f64, f64) {
    let past = PAST_THE_ENDS * bandwidth;
    (ascending[0] - past, ascending[ascending.len() - 1] + past)
}

/// `(values, bandwidth, ends) -> (places, densities)`: the density of `ascending`, one finite
/// value or more, at [`PLACES`] equal steps from one end to the other.
///
/// Each value is shared by the two bins around it, [`BINS`] of them in a bandwidth, and each bin
/// with a value adds its kernel to the places within its reach. The cost is that of the values
/// once and of the bins that hold one, of which a curve has some thousands.
pub(crate) fn density(
    ascending: &[f64],
    bandwidth: f64,
    (from, to): (f64, f64),
) -> (Vec<f64>, Vec<f64>) {
    let step = (to - from) / (PLACES - 1) as f64;
    let places: Vec<f64> = (0..PLACES).map(|i| from + i as f64 * step).collect();
    let mut sums = vec![0.0; PLACES];
    let bin = bandwidth / BINS;
    let low = ascending[0];
    let mut add = |at: f64, weight: f64| {
        if weight == 0.0 {
            return;
        }
        let center = low + at * bin;
        // The casts end at the first and the last place.
        let first = ((center - REACH * bandwidth - from) / step).ceil() as usize;
        let last = ((center + REACH * bandwidth - from) / step).floor() as usize;
        for i in first..=last.min(PLACES - 1) {
            let z = (places[i] - center) / bandwidth;
            sums[i] += weight * (-0.5 * z * z).exp();
        }
    };
    // The weights of the bin `at` and of the next one, which later values share.
    let (mut at, mut here, mut next) = (0.0, 0.0, 0.0);
    for &x in ascending {
        let position = (x - low) / bin;
        let of = position.floor();
        if of > at {
            add(at, here);
            if of == at + 1.0 {
                (here, next) = (next, 0.0);
            } else {
                add(at + 1.0, next);
                (here, next) = (0.0, 0.0);
            }
            at = of;
        }
        let part = position - of;
        here += 1.0 - part;
        next += part;
    }
    add(at, here);
    add(at + 1.0, next);
    let scale = ascending.len() as f64 * bandwidth * (2.0 * PI).sqrt();
    sums.iter_mut().for_each(|s| *s /= scale);
    (places, sums)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The density by its definition, a sum over every value at each place.
    fn direct(of: &[f64], bandwidth: f64, places: &[f64]) -> Vec<f64> {
        let kernel = |z: f64| (-0.5 * z * z).exp() / (2.0 * PI).sqrt();
        let at = |x: &f64| of.iter().map(|v| kernel((x - v) / bandwidth)).sum::<f64>();
        let scale = of.len() as f64 * bandwidth;
        places.iter().map(|x| at(x) / scale).collect()
    }

    /// The bandwidth of `values`, and the largest difference of their density from the direct
    /// sum, in parts of its highest point.
    fn compared(mut values: Vec<f64>) -> (f64, f64) {
        let of = Statistics::of(&mut values).expect("a value");
        let h = bandwidth(&of).expect("two values");
        values.sort_unstable_by(f64::total_cmp);
        let (places, made) = density(&values, h, past_the_ends(&values, h));
        assert_eq!((places.len(), made.len()), (PLACES, PLACES));
        let exact = direct(&values, h, &places);
        let highest = exact.iter().copied().fold(0.0, f64::max);
        let differ = made.iter().zip(&exact).map(|(a, b)| (a - b).abs());
        (h, differ.fold(0.0, f64::max) / highest)
    }

    #[test]
    fn a_density_is_the_direct_sum() {
        // Skewed values without a pattern of the bins.
        let skewed = |n: u32| (1..=n).map(move |i| (f64::from(i) * 0.754_877_666).fract().ln());
        let mut outlier: Vec<f64> = skewed(500).collect();
        outlier.push(1e9);
        let samples = [
            skewed(2000).collect(),
            outlier,
            vec![1.0, 2.0],
            vec![-1e-150, 3e-150, 4e-150],
            (0..1000).map(|i| f64::from(i % 7)).collect(),
        ];
        for values in samples {
            let n = values.len();
            let (_, differ) = compared(values);
            assert!(differ < 1e-5, "{n} values: {differ}");
        }
    }

    #[test]
    fn a_density_sums_to_one() {
        let values: Vec<f64> = (0..400).map(|i| f64::from(i * i)).collect();
        let (places, made) = density(&values, 5000.0, past_the_ends(&values, 5000.0));
        let sum: f64 = made.iter().sum::<f64>() * (places[1] - places[0]);
        // The rest lies past three bandwidths of the outermost values.
        assert!((sum - 1.0).abs() < 1e-3, "{sum}");
    }

    #[test]
    fn the_bandwidth_is_that_of_r() {
        let of = |mut x: Vec<f64>| bandwidth(&Statistics::of(&mut x).expect("a value"));
        // bw.nrd0(c(1, 2, 4, 8, 16)), and bw.nrd0(c(1, 1, 1, 1, 9)), whose quartiles are equal.
        let near = |x: Option<f64>, y: f64| (x.expect("a bandwidth") / y - 1.0).abs() < 1e-14;
        assert!(near(
            of(vec![1.0, 2.0, 4.0, 8.0, 16.0]),
            2.920_753_868_551_907
        ));
        assert!(near(
            of(vec![1.0, 1.0, 1.0, 1.0, 9.0]),
            2.333_745_499_237_578_3
        ));
        assert_eq!(of(vec![3.0, 3.0]), None);
        assert_eq!(of(vec![3.0]), None);
    }
}
