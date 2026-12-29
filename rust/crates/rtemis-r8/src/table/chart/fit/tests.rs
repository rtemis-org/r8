//! The curves against those of `stats::glm()` and `mgcv::gam(method = "REML")` of R, which
//! `bench/fits.R` writes with the versions of both, and the points without a fit.

use super::{
    Family, Fit, MOST_ALONE, NORMAL, NoFit, Point, Reweighted, Spline, curve, linear, mean, smooth,
    student,
};

/// The lines of the file: the model, the family, the name, the quantity, and its values.
fn of_r() -> impl Iterator<Item = ([&'static str; 4], Vec<f64>)> {
    let lines = include_str!("../fits_of_r.tsv").lines().skip(1);
    lines.map(|line| {
        let mut parts = line.split('\t');
        let of = std::array::from_fn(|_| parts.next().expect("a name"));
        (of, parts.map(|v| v.parse().expect("a number")).collect())
    })
}

/// The values of `quantity` for the points `of`.
fn value(of: [&str; 3], quantity: &str) -> Vec<f64> {
    let found = of_r().find(|(names, _)| names[..3] == of && names[3] == quantity);
    found.expect("a line of the file").1
}

/// The greatest difference of `made` from `expected`, in parts of `scale`.
fn distance(made: &[f64], expected: &[f64], scale: f64) -> f64 {
    assert_eq!(made.len(), expected.len());
    let differences = made
        .iter()
        .zip(expected)
        .map(|(a, b)| (a - b).abs() / scale);
    differences.fold(0.0, f64::max)
}

#[test]
fn each_curve_is_that_of_r() {
    let mut count = 0;
    for (of, x) in of_r().filter(|(of, _)| of[3] == "x") {
        let [model, family, name, _] = of;
        let of = [model, family, name];
        let y = value(of, "y");
        let family = match family {
            "gaussian" => Family::Gaussian,
            "binomial" => Family::Binomial,
            _ => Family::Poisson,
        };
        let made = match model {
            "glm" => linear(&x, &y, family, 9),
            _ => smooth(&x, &y, family, 9),
        };
        let made = made.unwrap_or_else(|why| panic!("{of:?}: {why:?}"));
        // The criterion of a penalty is flat near its minimum, and mgcv's search ends within its
        // tolerance: in `straight` at a finite penalty where the minimum is at none, and in
        // `ties` with a warning that its last step failed. The curve and the band hardly
        // change there, so they alone are compared.
        let most = if model == "glm" { 1e-9 } else { 1e-6 };
        let (lower, upper) = made.band.clone().expect("a band");
        let bounds = [value(of, "lower"), value(of, "upper")];
        let scale = distance(&bounds[0], &bounds[1], 1.0);
        for (made, expected) in [
            (&made.fitted, value(of, "fitted")),
            (&lower, bounds[0].clone()),
            (&upper, bounds[1].clone()),
        ] {
            let distance = distance(made, &expected, scale);
            assert!(
                distance < most,
                "{of:?}: {distance}, {made:?}, {expected:?}"
            );
        }
        if family == Family::Gaussian {
            let distance = distance(&[made.rsq.expect("a part")], &value(of, "rsq"), 1.0);
            assert!(distance < most, "{of:?}: {distance}");
        }
        count += 1;
    }
    assert_eq!(count, 25);
}

#[test]
fn a_quantile_is_that_of_r() {
    for (of, expected) in of_r().filter(|(of, _)| of[0] == "t") {
        let made = student(of[2].parse().expect("a number")).expect("a quantile");
        assert!((made / expected[0] - 1.0).abs() < 1e-9, "{of:?}: {made}");
    }
    assert_eq!(student(0.0), None);
    assert_eq!(student(0.01), None);
}

#[test]
fn points_on_a_line_give_the_line_without_a_width() {
    let x: Vec<f64> = (0..20).map(f64::from).collect();
    let y: Vec<f64> = x.iter().map(|x| 3.0 - 0.5 * x).collect();
    let is_line = |made: Fit, y: &dyn Fn(f64) -> f64| {
        let (lower, upper) = made.band.expect("a band");
        for (i, &x) in made.x.iter().enumerate() {
            for at in [made.fitted[i], lower[i], upper[i]] {
                assert!((at - y(x)).abs() < 1e-9, "{x}: {at}");
            }
        }
    };
    is_line(linear(&x, &y, Family::Gaussian, 5).unwrap(), &|x| {
        3.0 - 0.5 * x
    });
    is_line(smooth(&x, &y, Family::Gaussian, 5).unwrap(), &|x| {
        3.0 - 0.5 * x
    });
    let flat = smooth(&x, &[4.0; 20], Family::Gaussian, 5).unwrap();
    assert_eq!(flat.rsq, None);
    is_line(flat, &|_| 4.0);
}

/// As many points as coefficients leave no residual degrees of freedom, so the curve has no
/// band, rather than one of an unbounded or an undefined width.
#[test]
fn a_curve_through_every_point_has_no_band() {
    let line = linear(&[1.0, 3.0], &[2.0, 8.0], Family::Gaussian, 3).unwrap();
    assert_eq!((line.band, line.rsq), (None, Some(1.0)));
    for (made, at) in line.fitted.iter().zip([2.0, 5.0, 8.0]) {
        assert!((made - at).abs() < 1e-12, "{made}");
    }
    // Ten places whose values alternate need all ten coefficients.
    let x: Vec<f64> = (0..10).map(f64::from).collect();
    let y: Vec<f64> = (0..10).map(|i| f64::from(i % 2) * 2.0 - 1.0).collect();
    let made = smooth(&x, &y, Family::Gaussian, 10).unwrap();
    for (made, y) in made.fitted.iter().zip(&y) {
        assert!(made.is_finite(), "{y}");
    }
    let bounds = made
        .band
        .iter()
        .flat_map(|(low, high)| low.iter().chain(high));
    assert!(bounds.copied().all(f64::is_finite), "{:?}", made.band);
}

#[test]
fn values_that_are_all_equal_have_a_level_line() {
    let x: Vec<f64> = (0..5).map(f64::from).collect();
    let made = linear(&x, &[4.0; 5], Family::Gaussian, 3).unwrap();
    assert_eq!((made.fitted, made.rsq), (vec![4.0; 3], None));
    assert_eq!(made.band, Some((vec![4.0; 3], vec![4.0; 3])));
}

#[test]
fn points_without_a_fit_say_why() {
    let ascending = |n: i32| (0..n).map(f64::from).collect::<Vec<_>>();
    let of = |x: &[f64], y: &[f64], family| linear(x, y, family, 5).expect_err("no fit");
    let x = ascending(6);
    assert_eq!(of(&x[..1], &x[..1], Family::Gaussian), NoFit::Rows(1));
    assert_eq!(of(&[1.0; 4], &x[..4], Family::Gaussian), NoFit::OnePlace);
    assert_eq!(smooth(&x, &x, Family::Gaussian, 5), Err(NoFit::Places(6)));
    assert_eq!(
        smooth(&[1.0; 12], &ascending(12), Family::Gaussian, 5),
        Err(NoFit::OnePlace)
    );
    let separated = [0.0, 0.0, 0.0, 1.0, 1.0, 1.0];
    assert_eq!(of(&x, &separated, Family::Binomial), NoFit::Separated);
    // The outcomes of one place alone overlap.
    let tied = [0.0, 1.0, 2.0, 2.0, 3.0, 4.0];
    assert_eq!(of(&tied, &separated, Family::Binomial), NoFit::Separated);
    assert_eq!(of(&x, &[1.0; 6], Family::Binomial), NoFit::OneOutcome);
    assert_eq!(of(&x, &[0.0; 6], Family::Poisson), NoFit::OneOutcome);
    let last = [0.0, 0.0, 0.0, 0.0, 0.0, 7.0];
    assert_eq!(of(&x, &last, Family::Poisson), NoFit::Separated);
}

/// The penalty of many points is selected from groups of neighbors, and is that of the points
/// one by one.
#[test]
fn the_penalty_of_groups_is_that_of_each_point() {
    let x: Vec<f64> = (0..MOST_ALONE)
        .map(|i| (i as f64 * 0.618_034).fract().powi(2))
        .collect();
    let draws = (0..MOST_ALONE).map(|i| (i as f64 * 0.754_877).fract());
    let chance = |x: f64| 1.0 / (1.0 + (-3.0 * (9.0 * x).sin()).exp());
    let y: Vec<f64> = (x.iter().zip(draws))
        .map(|(&x, draw)| f64::from(u8::from(draw < chance(x))))
        .collect();
    let mut distinct = x.clone();
    distinct.sort_unstable_by(f64::total_cmp);
    let spline = Spline::of(&distinct);
    let points = Reweighted {
        family: Family::Binomial,
        spline: &spline,
        points: (x.iter().zip(&y))
            .map(|(&x, &y)| {
                let (interval, row) = spline.row(x);
                Point {
                    interval,
                    row,
                    count: 1.0,
                    y,
                }
            })
            .collect(),
    };
    let groups = points.in_groups(x.iter().copied());
    assert!(groups.points.len() < MOST_ALONE / 2);
    let of_groups = groups.likeliest().expect("a curve");
    let alone = points.likeliest().expect("a curve");
    let distance = (of_groups.rho - alone.rho).abs();
    assert!(distance < 1e-3, "{distance}");
    let refined = points.at(of_groups.rho, Some(of_groups.curve), 1e-13);
    for (a, b) in refined.expect("a curve").curve.iter().zip(&alone.curve) {
        assert!((a - b).abs() < 1e-4, "{a}, {b}");
    }
}

/// The slope of the criterion is the limit of its differences.
#[test]
fn a_slope_is_that_of_the_criterion() {
    let of = ["gam", "poisson", "bent"];
    let (x, y) = (value(of, "x"), value(of, "y"));
    let mut distinct = x.clone();
    distinct.sort_unstable_by(f64::total_cmp);
    distinct.dedup();
    let spline = Spline::of(&distinct);
    for family in [Family::Binomial, Family::Poisson] {
        let point = |(&x, &y): (&f64, &f64)| {
            let (interval, row) = spline.row(x);
            let y = if family == Family::Binomial {
                f64::from(u8::from(y > 2.0))
            } else {
                y
            };
            Point {
                interval,
                row,
                count: 1.0,
                y,
            }
        };
        let points = Reweighted {
            family,
            spline: &spline,
            points: x.iter().zip(&y).map(point).collect(),
        };
        for rho in [-3.0, 1.0, 5.0] {
            let at = |rho| points.at(rho, None, 1e-13).expect("a curve");
            let difference = (at(rho + 1e-3).criterion - at(rho - 1e-3).criterion) / 2e-3;
            let slope = points.slope(&at(rho));
            assert!((slope - difference).abs() < 1e-5, "{slope}, {difference}");
        }
    }
}

/// Large counts beside none need a penalty far below that of other points.
#[test]
fn a_step_of_large_counts_has_its_curve() {
    let x: Vec<f64> = (0..200).map(f64::from).collect();
    let y: Vec<f64> = (0..200)
        .map(|i| {
            if i < 140 {
                0.0
            } else {
                f64::from(380 + i * 7 % 41)
            }
        })
        .collect();
    let made = smooth(&x, &y, Family::Poisson, 200).expect("a curve");
    assert!(made.fitted[..130].iter().all(|&x| x < 1.0));
    let (last, y) = (&made.fitted[165..], mean(&y[140..]));
    assert!(last.iter().all(|x| (x / y - 1.0).abs() < 0.15), "{last:?}");
}

/// Outcomes that a smooth curve separates have no likeliest one, and a band of a count without a
/// finite bound is left out.
#[test]
fn a_likelihood_or_a_bound_without_a_limit_gives_no_curve_or_no_band() {
    let x: Vec<f64> = (0..12).map(f64::from).collect();
    let y = [0.0, 0.0, 0.0, 0.0, 1.0, 1.0, 1.0, 1.0, 0.0, 0.0, 0.0, 0.0];
    assert_eq!(smooth(&x, &y, Family::Binomial, 5), Err(NoFit::Steps));
    let predictor = [(0.0, 1.0), (-100.0, 500.0)];
    let made = curve(
        Family::Poisson,
        vec![0.0, 1.0],
        &predictor,
        Some(NORMAL),
        None,
    );
    assert!(made.band.is_none() && made.fitted[0] == 1.0);
}

/// The curve of values of any magnitude is that of the same values times a power of 2, bit
/// for bit.
#[test]
fn a_curve_of_values_of_any_magnitude() {
    let x: Vec<f64> = (0..24).map(f64::from).collect();
    let y: Vec<f64> = x.iter().map(|x| (x / 4.0).sin() + x / 7.0).collect();
    for fit in [linear, smooth] {
        let of = fit(&x, &y, Family::Gaussian, 5).unwrap();
        for power in [560, 1_020, -560] {
            let by = 2f64.powi(power);
            let times = |of: &[f64]| of.iter().map(|y| y * by).collect::<Vec<_>>();
            let made = fit(&x, &times(&y), Family::Gaussian, 5).unwrap();
            let band = of
                .band
                .as_ref()
                .map(|(low, high)| (times(low), times(high)));
            assert_eq!(made.fitted, times(&of.fitted), "{power}");
            assert_eq!((made.band, made.rsq), (band, of.rsq), "{power}");
        }
    }
}
