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

fn of(x: &[f64], y: &[f64], coefficient: Coefficient, skip: bool) -> Correlation {
    let [x, y] = [x, y].map(|x| Correlated::new(x.into(), coefficient, 1).unwrap());
    correlation(&x, &y, coefficient, skip, 1).unwrap()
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
    use Coefficient::{Pearson, Spearman};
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
    let want = of(&x, &y, Coefficient::Pearson, false).value.unwrap();
    for by in [2f64.powi(1_013), 2f64.powi(-1_000) * 2f64.powi(-60), 1e-200] {
        let far: Vec<f64> = x.iter().map(|v| v * by).collect();
        let found = of(&far, &y, Coefficient::Pearson, false).value.unwrap();
        assert!((found - want).abs() < 1e-12, "{by}: {found} and {want}");
    }
}

#[test]
fn a_correlation_that_does_not_exist_is_nan() {
    use Coefficient::{Pearson, Spearman};
    for coefficient in [Pearson, Spearman] {
        let none = |x: &[f64], y: &[f64]| {
            let found = of(x, y, coefficient, false);
            found.value.unwrap().is_nan() && found.cause == Some(Undefined::NoCorrelation)
        };
        assert!(none(&[], &[]));
        assert!(none(&[1.0], &[2.0]));
        // 0.1 added 3 times and divided by 3 is another double than 0.1.
        assert!(none(&[0.1; 3], &[1.0, 2.0, 3.0]));
        assert!(none(&[1.0, 2.0, 3.0], &[0.0, -0.0, 0.0]));
    }
    let infinite = of(&[1.0, f64::INFINITY, 2.0], &[1.0, 2.0, 3.0], Pearson, false);
    assert!(infinite.value.unwrap().is_nan());
    assert_eq!(infinite.cause, Some(Undefined::InfiniteValues));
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
    use Coefficient::{Pearson, Spearman};
    let x = [1.0, NA, 3.0, 4.0, 9.0, 5.0];
    let y = [2.0, 1.0, 5.0, f64::NAN, 4.0, 4.0];
    let rows = [0, 2, 4, 5];
    let kept = |x: &[f64]| rows.map(|i| x[i]);
    for coefficient in [Pearson, Spearman] {
        // Missing comes before `NaN`.
        assert_eq!(
            of(&x, &y, coefficient, false),
            Correlation {
                value: None,
                rows: 6,
                cause: None
            }
        );
        let nan = of(&y, &y, coefficient, false);
        assert!(nan.value.unwrap().is_nan() && nan.cause.is_none());
        // The `NaN` stays among the rows without a missing cell.
        let nan = of(&x, &y, coefficient, true);
        assert!(nan.value.unwrap().is_nan());
        assert_eq!(nan.rows, 5);
        let whole = of(&kept(&x), &kept(&y), coefficient, false);
        let y = y.map(|v| if v.is_nan() { NA } else { v });
        assert_eq!(of(&x, &y, coefficient, true), whole);
        assert_eq!(whole.rows, 4);
        let none = of(&[NA, 1.0], &[1.0, NA], coefficient, true);
        assert!(none.value.unwrap().is_nan() && none.rows == 0);
        assert_eq!(none.cause, Some(Undefined::NoCorrelation));
    }
}

/// The correlation by the deviations of copies of the rows where both cells are numbers.
fn by_copies(x: &[f64], y: &[f64], coefficient: Coefficient) -> Option<f64> {
    let kept: Vec<(f64, f64)> = (x.iter().copied().zip(y.iter().copied()))
        .filter(|(a, b)| !a.is_nan() && !b.is_nan())
        .collect();
    let (x, y): (Vec<f64>, Vec<f64>) = kept.into_iter().unzip();
    let whole = |x: &[f64]| Deviations::of(x, coefficient, 1).unwrap();
    Some(whole(&x).with(&whole(&y)))
}

/// `x` with a missing cell in some rows.
fn with_gaps(x: &[f64], every: usize) -> Vec<f64> {
    let cell = |(i, &v): (usize, &f64)| match i % every {
        3 | 6 => NA,
        _ => v,
    };
    x.iter().enumerate().map(cell).collect()
}

/// Asserts that both coefficients of `x` and `y` are those of copies, bit for bit.
fn assert_as_by_copies(x: &[f64], y: &[f64], case: &str) {
    for coefficient in [Coefficient::Pearson, Coefficient::Spearman] {
        let found = correlation_of(x, y, coefficient, true, 1).unwrap();
        let want = by_copies(x, y, coefficient);
        assert_eq!(
            found.value.map(f64::to_bits),
            want.map(f64::to_bits),
            "{case}, {coefficient:?}: {found:?} and {want:?}"
        );
        let rows = (x.iter().zip(y)).filter(|(a, b)| !a.is_nan() && !b.is_nan());
        assert_eq!(found.rows, rows.count(), "{case}");
        let prepared = of(x, y, coefficient, true);
        assert_eq!(
            prepared.value.map(f64::to_bits),
            found.value.map(f64::to_bits)
        );
    }
}

#[test]
fn the_passes_give_each_bit_of_the_deviations() {
    let part = 8 << 13;
    let lengths = [
        0,
        1,
        2,
        7,
        63,
        64,
        65,
        66,
        511,
        512,
        513,
        part - 1,
        part,
        part + 1,
    ];
    let mut decided = 0;
    for n in lengths {
        let (a, b) = (numbers(n, 1 << 40, 3), numbers(n, 1 << 40, 11));
        let mixed: Vec<f64> = a.iter().zip(&b).map(|(a, b)| (a - 0.7 * b) / 3e9).collect();
        // Numbers whose deviations are in their last bits, and those with a mean of 0.
        let near: Vec<f64> = a.iter().map(|v| 1.0 + v * 2f64.powi(-90)).collect();
        let signs: Vec<f64> = (0..n).map(|i| [1.0, -1.0, -1.0, 1.0][i % 4]).collect();
        let turns: Vec<f64> = (0..n).map(|i| [1.0, 1.0, -1.0, -1.0][i % 4]).collect();
        let equal = vec![0.1; n];
        for (case, x, y) in [
            ("spread", &a, &mixed),
            ("independent", &a, &b),
            ("near", &near, &mixed),
            ("signs", &signs, &turns),
            ("a mean of 0", &signs, &mixed),
            ("equal", &equal, &mixed),
            ("itself", &mixed, &mixed),
        ] {
            // The ranks of many rows take long without optimization.
            if n > 1_000 && !["spread", "signs"].contains(&case) {
                continue;
            }
            assert_as_by_copies(x, y, &format!("{case}, {n}"));
            for every in [7, 100] {
                let (x_gaps, y_gaps) = (with_gaps(x, every), with_gaps(y, every + 1));
                assert_as_by_copies(x, &y_gaps, &format!("{case}, {n}, gaps in y"));
                assert_as_by_copies(&x_gaps, &y_gaps, &format!("{case}, {n}, gaps in both"));
                let both = passes::both(&x_gaps, &y_gaps);
                decided += usize::from(passes::pearson(&x_gaps, &y_gaps, &both).is_some());
            }
        }
    }
    // The passes decide most of the cases, so that the test reads their result.
    assert!(decided > 40, "{decided}");
}

#[test]
fn the_passes_give_each_bit_at_every_magnitude() {
    let (a, b) = (numbers(700, 1 << 40, 5), numbers(700, 1 << 40, 9));
    for power in [
        -1_070, -1_022, -700, -440, -380, -340, -300, 0, 250, 300, 340, 900, 983,
    ] {
        // The exact power, by two factors that are normal doubles.
        let by = |v: &f64| v * 2f64.powi(power / 2) * 2f64.powi(power - power / 2);
        let far: Vec<f64> = a.iter().map(by).collect();
        assert_as_by_copies(&far, &b, &format!("2^{power}"));
        assert_as_by_copies(&with_gaps(&b, 9), &far, &format!("2^{power}, gaps"));
        // A few numbers of that magnitude among others, around a mean of 0 and another.
        for other in [0.0, 1.0] {
            let cell = |i: usize| match i {
                0..2 => [far[0], -far[0]][i],
                _ => [other, -1.0, 1.0, other][i % 4],
            };
            let few: Vec<f64> = (0..700).map(cell).collect();
            assert_as_by_copies(&few, &b, &format!("a few of 2^{power}, {other}"));
            assert_as_by_copies(&few, &few, &format!("a few of 2^{power}, itself"));
        }
    }
}

#[test]
fn an_infinity_and_a_gap_among_many_rows_have_the_answers_of_a_few() {
    let (a, b) = (numbers(700, 1 << 40, 5), numbers(700, 1 << 40, 9));
    let equal = vec![2.0; 700];
    for infinity in [f64::INFINITY, f64::NEG_INFINITY] {
        let mut x = a.clone();
        x[99] = infinity;
        assert_as_by_copies(&x, &b, "an infinity");
        assert_as_by_copies(&x, &with_gaps(&b, 9), "an infinity and gaps");
        assert_as_by_copies(&x, &equal, "an infinity and equal numbers");
        assert_as_by_copies(&vec![infinity; 700], &b, "infinities alone");
        // An infinity in a row that is left out.
        let mut y = b.clone();
        y[99] = NA;
        assert_as_by_copies(&x, &y, "an infinity left out");
        let found = correlation_of(&x, &y, Coefficient::Pearson, true, 1).unwrap();
        assert!(found.value.unwrap().is_finite());
    }
    // Without `skip_missing`, a missing cell comes before a `NaN`.
    for coefficient in [Coefficient::Pearson, Coefficient::Spearman] {
        let of = |x: &[f64]| correlation_of(x, &b, coefficient, false, 1).unwrap();
        let mut x = a.clone();
        x[600] = f64::NAN;
        assert!(of(&x).value.unwrap().is_nan());
        x[601] = NA;
        assert_eq!(
            of(&x),
            Correlation {
                value: None,
                rows: 700,
                cause: None
            }
        );
    }
}
