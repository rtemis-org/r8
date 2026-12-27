//! The document of a box plot, the points beside its boxes, their order, and what it refuses.

use crate::ir::Literal;
use crate::table::chart::{Chart, ChartKind, Data, MOST_BOX_POINTS};
use crate::table::distribution::ColumnDistribution;
use crate::table::owned::chart_tests::{
    NONE, doubles, drawn_in_r, factor, first_line, integers, list, remissions, said, table, text,
    texts,
};
use crate::table::owned::{Error, Notes, OwnedView, Table};

fn draw(of: &Table, arguments: &[(&str, Literal)]) -> Result<(Chart, Notes), Error> {
    of.draw(ChartKind::Boxes, arguments)
}

/// The document of the boxes that `arguments` states, and what it says.
fn document(of: &Table, arguments: &[(&str, Literal)]) -> (String, Vec<String>) {
    let (chart, notes) = draw(of, arguments).unwrap_or_else(|e| panic!("{e:#}"));
    (chart.document(), said(&notes))
}

/// The refusal of `arguments`, its first line.
fn refused(of: &Table, arguments: &[(&str, Literal)]) -> String {
    first_line(&draw(of, arguments).expect_err("a refusal"))
}

/// Ten numbers, of which 30 lies past the fence at 7.75 + 1.5 × 4.5.
fn ten() -> Table {
    let x = [3.0, 1.0, 2.0, 30.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0];
    table(vec![("crp", doubles(&x))], vec![])
}

#[test]
fn a_box_has_quartiles_whiskers_and_outliers() {
    let (made, said) = document(&ten(), &[("value", list(&["crp"]))]);
    assert_eq!(
        made,
        r#"{"type":"boxplot","data":{"variables":["crp"],"cells":[{"variable":"crp","stats":[1,3.25,5.5,7.75,9],"n":10,"range":[1,30],"mean":7.5,"points":[{"value":30,"id":"4","index":4}]}]},"config":{"ylab":"crp","boxpoints":"outliers"}}"#
    );
    assert!(said.is_empty());
    let none = [("value", list(&["crp"])), ("points", text("none"))];
    let (made, _) = document(&ten(), &none);
    assert!(
        made.contains(r#""points":[]"#) && made.contains(r#""boxpoints":"none""#),
        "{made}"
    );
    let all = [("value", list(&["crp"])), ("points", text("all"))];
    let (made, _) = document(&ten(), &all);
    assert_eq!(made.matches(r#""index""#).count(), 10);
}

/// The quartiles and the mean are the numbers that `distribution()` prints.
#[test]
fn a_box_has_the_numbers_of_the_distribution() {
    let x: Vec<f64> = (0..101)
        .map(|k| f64::from(k * 37 % 101).sqrt() / 3.0)
        .collect();
    let of = table(vec![("x", doubles(&x))], vec![]);
    let (made, _) = document(&of, &[("value", list(&["x"]))]);
    let cells = OwnedView::of_column(&of.columns()[0]);
    let ty = of.columns()[0].kind().default_type().unwrap();
    let d = ColumnDistribution::of("x", &ty, None, cells, 101, None, false);
    let s = d.counts.unwrap().every_row.statistics.unwrap();
    let quartiles = format!(",{},{},{},", s.lower_quartile, s.median, s.upper_quartile);
    assert!(made.contains(&quartiles), "{made}");
    assert!(made.contains(&format!(r#""mean":{},"#, s.mean)), "{made}");
}

/// The boxes have the numbers of `draw_boxplot()` of rtemis.draw.
#[test]
fn the_boxes_are_those_of_rtemis_draw() {
    let by_arm = [("value", list(&["weeks"])), ("category", text("arm"))];
    let (made, _) = draw(&remissions(), &by_arm).unwrap();
    let Data::Boxes { names, cells, .. } = &made.0.data else {
        panic!("no boxes")
    };
    assert_eq!(cells.len(), 2);
    for c in cells {
        let expected = |quantity| drawn_in_r("boxplot", &names[c.name], quantity);
        assert_eq!(c.stats.map(Some)[..], expected("stats"));
        let mean = expected("mean")[0].expect("a mean");
        assert!((c.mean - mean).abs() < 1e-12, "{}, {mean}", c.mean);
        let points: Vec<_> = c.points.iter().map(|p| Some(p.1)).collect();
        assert_eq!(points, expected("points"));
    }
}

fn visits() -> Table {
    table(
        vec![
            ("crp", doubles(&[1.0, 2.0, f64::NAN, 10.0, 20.0, 5.0])),
            ("ldh", integers(&[7, NONE, 9, 7, 9, 8])),
            (
                "site",
                texts(&[
                    Some("south"),
                    Some("south"),
                    Some("south"),
                    Some("north"),
                    Some("north"),
                    None,
                ]),
            ),
            ("sex", factor(&[2, 1, 2, 2, 2, 1], &["m", "f"])),
        ],
        vec![],
    )
}

#[test]
fn a_category_and_a_group_have_a_box_each() {
    let by_site = [("value", list(&["crp"])), ("category", text("site"))];
    let (chart, notes) = draw(&visits(), &by_site).unwrap();
    assert_eq!(chart.to_string(), "box plot of crp by site, 4 values");
    assert_eq!(
        said(&notes),
        ["The chart leaves out 2 of 6 rows, whose value of `site` or `crp` is missing."]
    );
    let made = chart.document();
    assert!(
        made.contains(r#""variables":["north","south"],"cells""#),
        "{made}"
    );
    assert!(made.contains(r#""xlab":"site","ylab":"crp""#), "{made}");

    let by_both = [&by_site[..], &[("group", text("sex"))]].concat();
    let (made, _) = document(&visits(), &by_both);
    assert!(
        made.contains(r#""variables":["north","south"],"levels":["m","f"]"#),
        "{made}"
    );
    // No row is of the north and "m", which has no box.
    let of = |variable: &str, level: &str| {
        made.contains(&format!(r#"{{"variable":"{variable}","level":"{level}","#))
    };
    assert_eq!(
        [
            of("north", "m"),
            of("north", "f"),
            of("south", "m"),
            of("south", "f")
        ],
        [false, true, true, true]
    );

    // A group alone names the boxes along the axis, as a category does.
    let (by_group, _) = document(
        &visits(),
        &[("value", list(&["crp"])), ("group", text("sex"))],
    );
    let category = [("value", list(&["crp"])), ("category", text("sex"))];
    assert_eq!(by_group, document(&visits(), &category).0);
}

#[test]
fn several_columns_have_a_box_each() {
    let several = Literal::List([text("crp"), text("ldh")].into());
    let (made, said) = document(&visits(), &[("value", several.clone())]);
    assert!(
        made.contains(r#""variables":["crp","ldh"],"cells""#),
        "{made}"
    );
    assert!(!made.contains("ylab"), "{made}");
    assert_eq!(
        said,
        ["The chart leaves out 2 of 12 values, since `crp` or `ldh` is missing."]
    );
    let both = [("value", several), ("category", text("site"))];
    assert_eq!(
        refused(&visits(), &both),
        "`category` must be left out where `value` names several columns."
    );
}

#[test]
fn the_categories_stand_by_their_mean_or_median() {
    let x = [1.0, 1.0, 9.0, 2.0, 2.0, 2.0];
    let of = table(
        vec![
            ("x", doubles(&x)),
            ("g", factor(&[1, 1, 1, 2, 2, 2], &["a", "b"])),
        ],
        vec![],
    );
    let names = |order: &str| {
        let by = [
            ("value", list(&["x"])),
            ("category", text("g")),
            ("order", text(order)),
        ];
        let (made, _) = document(&of, &by);
        made.contains(r#""variables":["a","b"]"#)
    };
    // The means are 3.67 and 2, and the medians 1 and 2.
    assert_eq!(
        [names("input"), names("mean"), names("median")],
        [true, true, false]
    );
}

#[test]
fn horizontal_boxes_swap_the_labels() {
    let options = [
        ("value", list(&["crp"])),
        ("category", text("site")),
        ("category_label", text("Site")),
        ("horizontal", Literal::Logical(true)),
        ("show_mean", Literal::Logical(true)),
        (
            "value_limits",
            Literal::List([0, 30].map(Literal::Integer).into()),
        ),
    ];
    let (made, _) = document(&visits(), &options);
    let config = r#""config":{"xlab":"crp","ylab":"Site","ylim":[0,30],"boxpoints":"outliers","mean_marker":true,"horizontal":true}}"#;
    assert!(made.ends_with(config), "{made}");
}

/// Above the most points, the boxes stand alone, with a message, and every value is refused.
#[test]
fn a_box_plot_has_at_most_10_000_points() {
    // One value of five is past the whiskers.
    let n = 5 * (MOST_BOX_POINTS as i32 + 1);
    let of = |n: i32| {
        let x: Vec<i32> = (0..n)
            .map(|k| if k % 5 == 0 { 1_000 } else { k % 5 })
            .collect();
        table(vec![("x", integers(&x))], vec![])
    };
    let (made, said) = document(&of(n - 5), &[("value", list(&["x"]))]);
    assert_eq!(made.matches(r#""index""#).count() as u64, MOST_BOX_POINTS);
    assert!(said.is_empty());
    let written = [("value", list(&["x"])), ("points", text("outliers"))];
    for arguments in [&written[..1], &written] {
        let (made, said) = document(&of(n), arguments);
        assert!(!made.contains(r#""index""#) && made.contains(r#""boxpoints":"none""#));
        assert_eq!(
            said,
            [
                "The chart draws its boxes without their 10,001 outliers, since it draws at most 10,000 points."
            ]
        );
    }
    let all = [("value", list(&["x"])), ("points", text("all"))];
    assert_eq!(
        refused(&of(n), &all),
        r#"`points` must be "outliers" or "none" for more than 10,000 values, not "all" for 50,005."#
    );
}

#[test]
fn a_box_plot_refuses_a_column_without_numbers() {
    assert_eq!(
        refused(&visits(), &[("value", list(&["site"]))]),
        "`value` must be a column of numbers, not `site`, a character column."
    );
    let none = table(vec![("x", doubles(&[f64::NAN]))], vec![]);
    assert!(
        refused(&none, &[("value", list(&["x"]))]).starts_with("`data` must be a table with a row")
    );
}
