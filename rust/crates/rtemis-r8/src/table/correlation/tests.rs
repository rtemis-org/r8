use super::*;

const NA: f64 = f64::from_bits(crate::abi::NA_DOUBLE_BITS);

/// `n` whole numbers from 0 to `most`, in an order that repeats after 2^64 numbers.
fn numbers(n: usize, most: u64, seed: u64) -> Vec<f64> {
    let mut state = seed;
    let next = |_| {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        ((state >> 11) % (most + 1)) as f64
    };
    (0..n).map(next).collect()
}

fn ranks(x: &[f64]) -> Vec<f64> {
    let keys: Vec<u64> = x.iter().map(|&v| double_key(v)).collect();
    average_ranks(&keys, 1).unwrap()
}

/// The cells of `x`, a missing one as `None`, and `NaN` as the text of it.
fn shown(x: &[f64]) -> Vec<Option<String>> {
    x.iter()
        .map(|&v| (!is_na_real(v)).then(|| v.to_string()))
        .collect()
}

fn of(x: &[f64], y: &[f64], method: CorrelationMethod, skip: bool) -> Correlation {
    let [x, y] = [x, y].map(|x| Correlated::new(x.into(), method, 1).unwrap());
    correlation(&x, &y, method, skip, 1).unwrap()
}

/// The Pearson correlation by its definition.
fn by_definition(x: &[f64], y: &[f64]) -> f64 {
    let n = x.len() as f64;
    let mean = |x: &[f64]| x.iter().sum::<f64>() / n;
    let (mx, my) = (mean(x), mean(y));
    let of = |f: &dyn Fn(f64, f64) -> f64| -> f64 {
        x.iter().zip(y).map(|(a, b)| f(a - mx, b - my)).sum()
    };
    of(&|a, b| a * b) / (of(&|a, _| a * a) * of(&|_, b| b * b)).sqrt()
}

#[test]
fn equal_cells_have_the_mean_of_their_places() {
    assert_eq!(ranks(&[30.0, 10.0, 20.0]), [3.0, 1.0, 2.0]);
    // Two cells share the places 2 and 3, and three the places 4 to 6.
    assert_eq!(
        ranks(&[5.0, 2.0, 5.0, 1.0, 2.0, 5.0]),
        [5.0, 2.5, 5.0, 1.0, 2.5, 5.0]
    );
    assert_eq!(ranks(&[0.0, -0.0, -1.0]), [2.5, 2.5, 1.0]);
    assert_eq!(
        ranks(&[f64::INFINITY, 1.0, f64::NEG_INFINITY]),
        [3.0, 2.0, 1.0]
    );
    assert!(ranks(&[]).is_empty());
    let mixed = ranks(&[NA, 7.0, f64::NAN, 3.0, NA]);
    assert_eq!(shown(&mixed), shown(&[NA, 2.0, f64::NAN, 1.0, NA]));
}

#[test]
fn the_rank_of_a_cell_counts_the_cells_below_it_and_half_of_its_equals() {
    let x = numbers(3_000, 200, 7);
    let want: Vec<f64> = (x.iter())
        .map(|a| {
            let below = x.iter().filter(|b| *b < a).count();
            let equal = x.iter().filter(|b| *b == a).count();
            below as f64 + (equal as f64 + 1.0) / 2.0
        })
        .collect();
    assert_eq!(ranks(&x), want);
}

#[test]
fn a_correlation_is_that_of_its_definition() {
    use CorrelationMethod::{Pearson, Spearman};
    for n in [2, 7, 8, 9, 1_000, 4_099] {
        let x = numbers(n, 1 << 20, 3);
        let noise = numbers(n, 1 << 20, 11);
        let y: Vec<f64> = x.iter().zip(&noise).map(|(a, b)| a - 0.7 * b).collect();
        let pearson = of(&x, &y, Pearson, false);
        assert_eq!(pearson.rows, n);
        assert!(
            (pearson.value.unwrap() - by_definition(&x, &y)).abs() < 1e-12,
            "{n}"
        );
        let spearman = of(&x, &y, Spearman, false).value.unwrap();
        let want = by_definition(&ranks(&x), &ranks(&y));
        assert!((spearman - want).abs() < 1e-12, "{n}");
        // The order of the columns and of the rows changes no bit.
        assert_eq!(of(&y, &x, Pearson, false), pearson);
        let turned = |x: &[f64]| x.iter().rev().copied().collect::<Vec<_>>();
        assert_eq!(of(&turned(&x), &turned(&y), Pearson, false), pearson);
        // A column with itself and with its negative.
        let negative: Vec<f64> = x.iter().map(|v| -v).collect();
        assert_eq!(of(&x, &x, Pearson, false).value, Some(1.0));
        assert_eq!(of(&x, &negative, Pearson, false).value, Some(-1.0));
    }
}

#[test]
fn numbers_near_the_limits_of_a_double_have_the_correlation_of_their_multiples() {
    let (x, y) = (numbers(500, 1_000, 5), numbers(500, 1_000, 9));
    let want = of(&x, &y, CorrelationMethod::Pearson, false).value.unwrap();
    for by in [2f64.powi(1_013), 2f64.powi(-1_000) * 2f64.powi(-60), 1e-200] {
        let far: Vec<f64> = x.iter().map(|v| v * by).collect();
        let found = of(&far, &y, CorrelationMethod::Pearson, false)
            .value
            .unwrap();
        assert!((found - want).abs() < 1e-12, "{by}: {found} and {want}");
    }
}

#[test]
fn a_correlation_that_does_not_exist_is_missing() {
    use CorrelationMethod::{Pearson, Spearman};
    for method in [Pearson, Spearman] {
        let missing = |x: &[f64], y: &[f64]| of(x, y, method, false).value.is_none();
        assert!(missing(&[], &[]));
        assert!(missing(&[1.0], &[2.0]));
        // 0.1 added 3 times and divided by 3 is another double than 0.1.
        assert!(missing(&[0.1; 3], &[1.0, 2.0, 3.0]));
        assert!(missing(&[1.0, 2.0, 3.0], &[0.0, -0.0, 0.0]));
    }
    let infinite = of(&[1.0, f64::INFINITY, 2.0], &[1.0, 2.0, 3.0], Pearson, false);
    assert!(infinite.value.unwrap().is_nan());
    // Ranks take an infinite number as the greatest.
    let ranked = of(
        &[1.0, f64::INFINITY, 2.0],
        &[1.0, 3.0, 2.0],
        Spearman,
        false,
    );
    assert_eq!(ranked.value, Some(1.0));
}

#[test]
fn a_missing_cell_leaves_its_row_out_where_the_call_skips_it() {
    use CorrelationMethod::{Pearson, Spearman};
    let x = [1.0, NA, 3.0, 4.0, 9.0, 5.0];
    let y = [2.0, 1.0, 5.0, f64::NAN, 4.0, 4.0];
    let rows = [0, 2, 4, 5];
    let kept = |x: &[f64]| rows.map(|i| x[i]);
    for method in [Pearson, Spearman] {
        // Missing comes before `NaN`.
        assert_eq!(
            of(&x, &y, method, false),
            Correlation {
                value: None,
                rows: 6
            }
        );
        let nan = of(&y, &y, method, false);
        assert!(nan.value.unwrap().is_nan());
        let whole = of(&kept(&x), &kept(&y), method, false);
        assert_eq!(of(&x, &y, method, true), whole);
        assert_eq!(whole.rows, 4);
        let none = of(&[NA, 1.0], &[1.0, NA], method, true);
        assert_eq!(
            none,
            Correlation {
                value: None,
                rows: 0
            }
        );
    }
}
