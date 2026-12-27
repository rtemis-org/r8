//! The curves of a chart: their document, their caption, and what a fit refuses.

use crate::ir::Literal;
use crate::table::chart::{Chart, ChartKind};
use crate::table::owned::chart_tests::{
    doubles, drawn_in_r, factor, first_line, integers, list, remissions, said, table, text, texts,
};
use crate::table::owned::{Error, LogicalColumn, Notes, OwnedColumn, Table};

fn draw(
    of: &Table,
    x: &str,
    y: &[&str],
    options: &[(&str, Literal)],
) -> Result<(Chart, Notes), Error> {
    let mut arguments = vec![("x", text(x)), ("y", list(y))];
    arguments.extend(options.iter().cloned());
    of.draw(ChartKind::Scatter, &arguments)
}

fn document(of: &Table, x: &str, y: &[&str], options: &[(&str, Literal)]) -> (String, Vec<String>) {
    let (chart, notes) = draw(of, x, y, options).unwrap_or_else(|e| panic!("{e:#}"));
    (chart.document(), said(&notes))
}

fn refused(of: &Table, x: &str, y: &[&str], options: &[(&str, Literal)]) -> String {
    first_line(&draw(of, x, y, options).expect_err("a refusal"))
}

const NO: Literal = Literal::Logical(false);
const YES: Literal = Literal::Logical(true);

/// The numbers of the member `name` of the first curve of a document.
fn numbers_of(document: &str, name: &str) -> Vec<f64> {
    let (_, curves) = document.split_once(r#""fits":["#).expect("curves");
    let (_, of) = curves.split_once(&format!(r#""{name}":["#)).expect(name);
    let (of, _) = of.split_once(']').expect("the end of the numbers");
    of.split(',')
        .map(|x| x.parse().expect("a number"))
        .collect()
}

/// Two sites of 12 rows and one of a single place.
fn sites() -> Table {
    let x: Vec<f64> = (0..26).map(|i| f64::from(i % 12)).collect();
    let y: Vec<f64> = x.iter().map(|x| (x / 2.0).sin() + x / 10.0).collect();
    let site: Vec<i32> = (0..26).map(|i| i / 12 + 1).collect();
    let event: Vec<i32> = (0..26)
        .map(|i| i32::from(i % 12 > 5) ^ i32::from(i % 5 == 0))
        .collect();
    let mut x = x;
    x[25] = 0.0;
    table(
        vec![
            ("x", doubles(&x)),
            ("y", doubles(&y)),
            ("site", factor(&site, &["a", "b", "c"])),
            (
                "event",
                OwnedColumn::Logical(LogicalColumn::new(event.into()).expect("logical values")),
            ),
            (
                "day",
                OwnedColumn::Date((0..26).collect::<Vec<i32>>().into()),
            ),
        ],
        vec![],
    )
}

#[test]
fn a_group_without_a_fit_keeps_its_points() {
    let options = [("fit", text("gam")), ("group", text("site"))];
    let (made, said) = document(&sites(), "x", &["y"], &options);
    assert_eq!(made.matches(r#""fitted":["#).count(), 2);
    assert!(made.contains(r#""group":"a","x":["#) && made.contains(r#""group":"b","x":["#));
    assert!(
        made.contains(r#""levels":{"site":["a","b","c"]}"#),
        "{made}"
    );
    assert_eq!(
        said,
        [r#"The chart has no curve for "c", since all its points have one value of `x`."#]
    );
    let pooled = [&options[..], &[("fit_per_group", NO)]].concat();
    let (made, said) = document(&sites(), "x", &["y"], &pooled);
    assert_eq!(made.matches(r#""fitted":["#).count(), 1);
    assert!(
        made.contains(r#""fits":[{"y":"y","x":["#) && said.is_empty(),
        "{made}"
    );
}

#[test]
fn a_caption_says_what_the_curves_and_their_bands_are() {
    let caption = |y: &[&str], options: &[(&str, Literal)]| {
        let (made, _) = document(&sites(), "x", y, options);
        let caption = made.split_once(r#""caption":""#);
        caption.map(|(_, of)| of.split('"').next().unwrap_or_default().to_string())
    };
    let glm = ("fit", text("glm"));
    let gam = ("fit", text("gam"));
    let of = |options: &[(&str, Literal)]| caption(&["y"], options);
    assert_eq!(
        of(std::slice::from_ref(&gam)).as_deref(),
        Some("GAM fit (REML), pointwise 95% confidence band of the mean")
    );
    assert_eq!(
        of(&[gam.clone(), ("show_ci", NO)]).as_deref(),
        Some("GAM fit (REML)")
    );
    assert_eq!(
        of(std::slice::from_ref(&glm)).as_deref(),
        Some("Linear fit, pointwise 95% confidence band of the mean")
    );
    assert_eq!(of(&[gam.clone(), ("show_caption", NO)]), None);
    assert_eq!(
        caption(&["y", "event"], &[gam]).as_deref(),
        Some("GAM fit (REML), pointwise 95% confidence band of the mean")
    );
    assert_eq!(
        caption(&["event"], std::slice::from_ref(&glm)).as_deref(),
        Some("Logistic fit, pointwise 95% confidence band of the mean")
    );
    assert_eq!(
        caption(&["y", "event"], &[glm]).as_deref(),
        Some("Linear and logistic fits, pointwise 95% confidence band of the mean")
    );
}

#[test]
fn two_points_have_a_line_without_a_band() {
    let of = table(
        vec![("x", integers(&[1, 3])), ("y", integers(&[2, 8]))],
        vec![],
    );
    let (made, _) = document(&of, "x", &["y"], &[("fit", text("glm"))]);
    assert!(
        !made.contains(r#""lower""#) && !made.contains("null"),
        "{made}"
    );
    assert!(made.contains(r#""caption":"Linear fit""#), "{made}");
    let one = table(vec![("x", integers(&[1])), ("y", integers(&[2]))], vec![]);
    assert_eq!(
        refused(&one, "x", &["y"], &[("fit", text("glm"))]),
        "`data` must be a table of at least 2 points for a fit, not of 1."
    );
}

#[test]
fn what_no_curve_fits_is_refused() {
    let glm = ("fit", text("glm"));
    let gam = ("fit", text("gam"));
    let family = |of: &str| ("fit_family", text(of));
    let few = table(
        vec![
            ("x", integers(&[1, 2, 3, 4])),
            ("same", integers(&[2, 2, 2, 2])),
            ("late", integers(&[0, 0, 1, 1])),
            ("loss", integers(&[0, 2, -1, 1])),
            ("dose", doubles(&[0.0, 2.5, 1.0, 1.0])),
            ("arm", texts(&[Some("a"), Some("a"), Some("b"), Some("b")])),
        ],
        vec![],
    );
    let of = |y: &str, options: &[(&str, Literal)]| refused(&few, "x", &[y], options);
    let steps = table(
        vec![
            ("x", integers(&(0..12).collect::<Vec<_>>())),
            ("y", integers(&[0, 0, 0, 0, 1, 1, 1, 1, 0, 0, 0, 0])),
        ],
        vec![],
    );
    for (made, expected) in [
        (
            of("loss", std::slice::from_ref(&gam)),
            "`x` must be a column of at least 10 distinct values for a smooth curve, not `x`, which has 4 distinct values.",
        ),
        (
            refused(&few, "same", &["x"], std::slice::from_ref(&glm)),
            "`x` must be a column of at least 2 distinct values for a fit, not `same`, which has 1 distinct value.",
        ),
        (
            of("late", &[glm.clone(), family("binomial")]),
            "`y` must be a column that changes more than once along `x`, not `late`, which changes at one value of `x` alone.",
        ),
        (
            of("loss", &[glm.clone(), family("poisson")]),
            "`y` must be a column of whole numbers from 0 up for the family \"poisson\", not `loss`, which holds a negative number or a fraction.",
        ),
        (
            refused(&steps, "x", &["y"], &[gam.clone(), family("binomial")]),
            "`fit` must be \"glm\" for points that are too few or change too abruptly for a smooth curve, not \"gam\".",
        ),
        (
            of("dose", &[glm.clone(), family("poisson")]),
            "`y` must be a column of whole numbers from 0 up for the family \"poisson\", not `dose`, which holds a negative number or a fraction.",
        ),
        (
            of("dose", &[glm.clone(), family("binomial")]),
            "`y` must be a column of logical values, or of 0 and 1, for the family \"binomial\", not `dose`, which holds other numbers.",
        ),
        (
            refused(&sites(), "x", &["event"], &[glm.clone(), family("poisson")]),
            "`fit_family` must be \"binomial\" for the logical values of `event`, not \"poisson\".",
        ),
        (
            refused(&sites(), "x", &["event"], &[glm.clone(), ("rsq", YES)]),
            "`rsq` must be left out for a curve of logical values or of counts.",
        ),
        (
            refused(&sites(), "day", &["y"], &[glm]),
            "`fit` must be left out where `x` holds dates or date-times.",
        ),
        (
            of("loss", &[("show_ci", NO)]),
            "`show_ci` must be left out where `fit` is left out.",
        ),
    ] {
        assert_eq!(made, expected);
    }
}

/// The curves through the times and the events of `aml` are those of `draw_scatter()` of
/// rtemis.draw, at every 20th of their 200 places.
#[test]
fn the_curves_are_those_of_rtemis_draw() {
    let of = remissions();
    for (name, fit, family, y) in [
        ("glm", "glm", "gaussian", "id"),
        ("gam", "gam", "gaussian", "id"),
        ("logistic", "glm", "binomial", "status"),
        ("logistic_gam", "gam", "binomial", "status"),
        ("poisson_gam", "gam", "poisson", "id"),
    ] {
        let mut columns = vec![("time", of.columns()[0].clone())];
        columns.push(match y {
            "status" => ("status", of.columns()[1].clone()),
            _ => ("id", integers(&(1..=23).collect::<Vec<_>>())),
        });
        let (made, _) = document(
            &table(columns, vec![]),
            "time",
            &[y],
            &[("fit", text(fit)), ("fit_family", text(family))],
        );
        let expected = |quantity| -> Vec<f64> {
            let of = drawn_in_r("scatter", name, quantity).into_iter();
            of.map(|x| x.expect("a number")).collect()
        };
        let (lower, upper) = (expected("lower"), expected("upper"));
        let widths = lower.iter().zip(&upper).map(|(l, u)| u - l);
        let width = widths.fold(0.0, f64::max);
        for quantity in ["x", "fitted", "lower", "upper"] {
            let (made, expected) = (numbers_of(&made, quantity), expected(quantity));
            assert_eq!((made.len(), expected.len()), (200, 10));
            for (a, b) in made.iter().step_by(20).zip(&expected) {
                let distance = (a - b).abs() / if quantity == "x" { 161.0 } else { width };
                // rtemis.draw calls mgcv with the tolerance that mgcv has by default, which ends
                // the search for the penalty early: a strict one gives the curve here.
                let most = if fit == "gam" { 1e-4 } else { 1e-9 };
                assert!(distance < most, "{name}, {quantity}: {a}, {b}");
            }
        }
    }
}
