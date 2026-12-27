//! The estimates of survival curves, their document, and what the function refuses.

use crate::ir::{Double, Literal};
use crate::table::chart::{Chart, ChartKind, Curve, Data};
use crate::table::owned::chart_tests::{
    doubles, drawn_in_r, first_line, integers, remissions, said, table, text,
};
use crate::table::owned::{Error, LogicalColumn, Notes, OwnedColumn, Table};

fn logicals(of: &[i32]) -> OwnedColumn {
    OwnedColumn::Logical(LogicalColumn::new(of.to_vec().into()).expect("logical values"))
}

fn draw(of: &Table, options: &[(&str, Literal)]) -> Result<(Chart, Notes), Error> {
    let columns = [("time", text("weeks")), ("event", text("relapsed"))];
    of.draw(ChartKind::Survival, &[&columns, options].concat())
}

fn curves(chart: &Chart) -> &[Curve] {
    match &chart.0.data {
        Data::Curves { curves, .. } => curves,
        _ => panic!("no curves"),
    }
}

/// The figures that `summary(survfit(Surv(time, status) ~ x, data = aml))` prints, to the
/// digits that it prints.
#[test]
fn the_estimate_and_its_band_are_those_of_survfit() {
    let (made, notes) = draw(&remissions(), &[("group", text("arm"))]).expect("a chart");
    assert!(said(&notes).is_empty());
    assert_eq!(made.to_string(), "survival of weeks by arm, 23 rows");
    let [kept, other] = curves(&made) else {
        panic!("two curves")
    };
    assert_eq!(kept.name.as_deref(), Some("Maintained"));
    let expected = [
        (9.0, 11, 0.909, 0.7541, 1.0),
        (13.0, 10, 0.818, 0.6192, 1.0),
        (18.0, 8, 0.716, 0.4884, 1.0),
        (23.0, 7, 0.614, 0.3769, 0.999),
        (31.0, 5, 0.491, 0.2549, 0.946),
        (34.0, 4, 0.368, 0.1549, 0.875),
        (48.0, 2, 0.184, 0.0359, 0.944),
    ];
    for (time, at_risk, survival, lower, upper) in expected {
        let i = kept.time.iter().position(|t| *t == time).expect("a time");
        assert_eq!(kept.n_risk[i], at_risk);
        let (l, u) = kept.band[i].expect("an interval");
        for (found, printed, digits) in [
            (kept.survival[i], survival, 1e3),
            (l, lower, 1e4),
            (u, upper, 1e3),
        ] {
            assert_eq!((found * digits).round() / digits, printed, "{time}");
        }
    }
    // The last row of this arm has the event, and the curve ends at 0 without an interval.
    assert_eq!(other.survival.last(), Some(&0.0));
    assert_eq!(other.band.last(), Some(&None));
    for c in [kept, other] {
        assert!(c.time.windows(2).all(|t| t[0] < t[1]) && c.time[0] == 0.0);
        assert!(c.survival.windows(2).all(|s| s[0] >= s[1]));
    }
}

/// The curves have the numbers of `draw_survfit()` of rtemis.draw.
#[test]
fn the_curves_are_those_of_rtemis_draw() {
    let (made, _) = draw(&remissions(), &[("group", text("arm"))]).expect("a chart");
    for c in curves(&made) {
        let counts = |n: &[u64]| n.iter().map(|&n| Some(n as f64)).collect::<Vec<_>>();
        let numbers = |x: &[f64]| x.iter().copied().map(Some).collect::<Vec<_>>();
        for (quantity, found) in [
            ("time", numbers(&c.time)),
            ("survival", numbers(&c.survival)),
            ("lower", c.band.iter().map(|b| b.map(|b| b.0)).collect()),
            ("upper", c.band.iter().map(|b| b.map(|b| b.1)).collect()),
            ("n_censor", counts(&c.n_censor)),
            ("n_risk", counts(&c.n_risk)),
        ] {
            let expected = drawn_in_r("survival", c.name.as_deref().unwrap(), quantity);
            assert_eq!(found.len(), expected.len(), "{quantity}");
            for (a, b) in found.iter().zip(&expected) {
                let is_near = match (a, b) {
                    (Some(a), Some(b)) => (a - b).abs() < 1e-12,
                    (a, b) => a == b,
                };
                assert!(is_near, "{quantity}: {a:?}, {b:?}");
            }
        }
    }
}

/// A row that ends at the time of an event is at risk there, and a time without an event
/// keeps the curve and marks the rows that end.
#[test]
fn the_document_holds_the_curve_and_the_rows_at_risk() {
    let of = table(
        vec![
            ("weeks", doubles(&[2.0, 1.0, 2.0, 4.0])),
            ("relapsed", logicals(&[1, 0, 0, 1])),
        ],
        Vec::new(),
    );
    let (made, _) = draw(&of, &[("risk_table", Literal::Logical(true))]).expect("a chart");
    let document = made.document();
    let (curve, rest) = document.split_once(r#","lower":["#).expect("a band");
    assert_eq!(
        curve,
        r#"{"type":"survival","data":{"curves":[{"time":[0,1,2,4],"survival":[1,1,0.6666666666666666,0]"#
    );
    assert_eq!(
        rest.split_once(r#""n_censor""#).expect("counts").1,
        r#":[0,1,1,0],"n_risk":[4,4,3,1]}],"risk":{"time":[0,1,2,3,4],"counts":[[4,4,3,1,1]]}},"config":{"xlab":"weeks","risk_table":true,"caption":"Pointwise 95% confidence band"}}"#
    );
    assert!(rest.starts_with("1,1,") && rest.contains(r#",null],"upper":[1,1,1,null]"#));
}

#[test]
fn the_label_of_the_times_states_their_unit() {
    let shown = |options: &[(&str, Literal)]| {
        let (made, _) = draw(&remissions(), options).expect("a chart");
        made.document()
    };
    let caption = r#""config":{"xlab":"weeks (wk)","caption":"Pointwise 95% confidence band"}}"#;
    assert!(shown(&[]).ends_with(caption));
    // Without a band, or by its switch, the chart has no caption.
    for option in ["show_ci", "show_caption"] {
        let made = shown(&[(option, Literal::Logical(false))]);
        assert!(!made.contains("caption"), "{made}");
    }
    let (made, _) = draw(&remissions(), &[]).expect("a chart");
    assert_eq!(made.to_string(), "survival of weeks, 23 rows");
    let options = [
        ("xlab", text("Weeks")),
        ("show_ci", Literal::Logical(false)),
    ];
    let (made, _) = draw(&remissions(), &options).expect("a chart");
    assert!(
        made.document()
            .ends_with(r#""config":{"show_ci":false,"xlab":"Weeks"}}"#)
    );
}

/// An event at time 0 lowers the start of the curve, which holds each time once.
#[test]
fn an_event_at_time_zero_is_the_start_of_the_curve() {
    let of = table(
        vec![
            ("weeks", doubles(&[0.0, -0.0, 3.0, 5.0])),
            ("relapsed", logicals(&[1, 0, 1, 0])),
        ],
        Vec::new(),
    );
    let (made, _) = draw(&of, &[]).expect("a chart");
    let [c] = curves(&made) else {
        panic!("a curve")
    };
    assert_eq!(c.time, [0.0, 3.0, 5.0]);
    assert_eq!(c.survival, [0.75, 0.375, 0.375]);
    assert_eq!(
        (&c.n_risk[..], &c.n_censor[..]),
        (&[4, 2, 1][..], &[1, 0, 1][..])
    );
}

#[test]
fn a_row_without_a_time_or_an_event_is_left_out() {
    let of = table(
        vec![
            ("weeks", doubles(&[2.0, f64::NAN, f64::INFINITY, 4.0])),
            ("relapsed", logicals(&[1, 1, 1, i32::MIN])),
        ],
        Vec::new(),
    );
    let (made, notes) = draw(&of, &[]).expect("a chart");
    assert_eq!(made.points(), 1);
    assert_eq!(
        said(&notes),
        [
            "The chart leaves out 3 of 4 rows, whose value of `weeks` or `relapsed` is missing or infinite."
        ]
    );
}

#[test]
fn a_column_of_another_kind_and_a_time_below_zero_are_refused() {
    let of = table(
        vec![
            ("weeks", doubles(&[-1.0, 2.0])),
            ("relapsed", integers(&[0, 1])),
            ("is_event", logicals(&[0, 1])),
        ],
        Vec::new(),
    );
    let refused = |time: &str, event: &str| {
        let arguments = [("time", text(time)), ("event", text(event))];
        first_line(
            &of.draw(ChartKind::Survival, &arguments)
                .expect_err("a refusal"),
        )
    };
    for (time, event, line) in [
        (
            "weeks",
            "is_event",
            "`time` must be a column of numbers from 0 up, not `weeks`, which holds a negative number.",
        ),
        (
            "relapsed",
            "weeks",
            "`event` must be a column of logical values, not `weeks`, a double column.",
        ),
        (
            "is_event",
            "is_event",
            "`time` must be a column of numbers, not `is_event`, a logical column.",
        ),
    ] {
        assert!(
            refused(time, event).contains(line),
            "{}",
            refused(time, event)
        );
    }
    let landmarks = |l: Literal| draw(&remissions(), &[("landmarks", l)]);
    let (made, _) = landmarks(Literal::Integer(12)).expect("a chart");
    assert!(made.document().contains(r#""landmarks":[12],"#));
    let below = Literal::Double(Double::value(-1.0));
    let refused = first_line(&landmarks(below).expect_err("a refusal"));
    let line = "`landmarks` must be a number or a list of numbers, from 0 up, not -1.";
    assert!(refused.contains(line), "{refused}");
}
