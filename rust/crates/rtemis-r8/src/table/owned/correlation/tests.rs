//! The ranks of a column, and the table of the correlations of several.

use crate::access::{ColumnFacts, is_na_real};
use crate::memory::MemoryLimit;
use crate::problem::Neutral;
use crate::table::correlation::{Coefficient, MOST_COLUMNS};
use crate::table::owned::chart_tests::{NONE, doubles, factor, first_line, integers, table, texts};
use crate::table::owned::{
    DateTimeColumn, Error, FactorColumn, LogicalColumn, OwnedColumn, Settings, Table,
};

use Coefficient::{Pearson, Spearman};

const NA: f64 = crate::table::correlation::pairwise::MISSING;

/// The rows of `x`: the two names, the correlation, and the rows read. A missing
/// correlation is `None`.
fn rows(x: &Table) -> Vec<(String, String, Option<f64>, i32)> {
    let [
        OwnedColumn::Character(a),
        OwnedColumn::Character(b),
        OwnedColumn::Double(of),
        OwnedColumn::Integer(n),
    ] = x.columns()
    else {
        panic!("the columns of a result");
    };
    let text = |x: &crate::table::owned::TextColumn, i| x.get(i).expect("a name").to_string();
    (0..x.rows())
        .map(|i| {
            (
                text(a, i),
                text(b, i),
                Some(of[i]).filter(|&v| !is_na_real(v)),
                n[i],
            )
        })
        .collect()
}

fn pairs(
    x: &Table,
    columns: &[&str],
    coefficient: Coefficient,
    skip_missing: bool,
) -> Vec<(String, String, Option<f64>, i32)> {
    let made = x.pairwise_cor(columns, coefficient, skip_missing, &Settings::default());
    rows(&made.unwrap_or_else(|e| panic!("{e:#}")).0)
}

/// The code and the first line of a refusal.
fn said<T>(of: Result<T, Error>) -> (String, String) {
    let e = of.err().expect("a refusal");
    (e.code().to_string(), first_line(&e))
}

fn labs() -> Table {
    table(
        vec![
            ("age", integers(&[1, 2, 3, 4])),
            ("crp", doubles(&[2.0, 4.0, 6.0, 8.0])),
            ("wbc", doubles(&[1.0, 8.0, NA, 1.0])),
            ("one", integers(&[7, 7, 7, 7])),
            ("site", factor(&[1, 2, 1, NONE], &["b", "a"])),
        ],
        Vec::new(),
    )
}

#[test]
fn each_pair_of_columns_has_a_row() {
    let named = |a: &str, b: &str, of, n| (a.to_string(), b.to_string(), of, n);
    let expected = [
        named("crp", "age", Some(1.0), 4),
        named("crp", "one", Some(f64::NAN), 4),
        named("age", "one", Some(f64::NAN), 4),
    ];
    let found = pairs(&labs(), &["crp", "age", "one"], Pearson, false);
    assert_eq!(format!("{found:?}"), format!("{expected:?}"));
    let settings = Settings::default();
    let (_, notes) =
        (labs().pairwise_cor(&["crp", "age", "one"], Pearson, false, &settings)).unwrap();
    assert_eq!(
        notes.nan_results[0].record(&Neutral).headline,
        "`correlation` is NaN in 2 of 3 pairs, first in the pair of `crp` and `one`: \
         a correlation of fewer than two rows, or of a column whose numbers are all equal."
    );
    let two = labs().pairwise_cor(&["age", "one"], Pearson, false, &Settings::default());
    let (two, _) = two.unwrap();
    assert_eq!((two.rows(), two.columns().len()), (1, 4));
    let names: Vec<&str> = two.names().iter().collect();
    assert_eq!(names, ["column_x", "column_y", "correlation", "n_used"]);
}

#[test]
fn a_missing_cell_makes_a_correlation_missing_or_leaves_its_row_out() {
    let of = |coefficient, skip| {
        let of = pairs(&labs(), &["age", "wbc"], coefficient, skip);
        (of[0].2, of[0].3)
    };
    assert_eq!(of(Pearson, false), (None, 4));
    assert_eq!(of(Spearman, false), (None, 4));
    let (pearson, n) = of(Pearson, true);
    // Of (1, 1), (2, 8), and (4, 1).
    let by_hand = {
        let (x, y) = ([1.0, 2.0, 4.0], [1.0, 8.0, 1.0]);
        let mean = |v: &[f64]| v.iter().sum::<f64>() / 3.0;
        let (mx, my) = (mean(&x), mean(&y));
        let sum = |f: &dyn Fn(usize) -> f64| (0..3).map(f).sum::<f64>();
        let xy = sum(&|i| (x[i] - mx) * (y[i] - my));
        xy / (sum(&|i| (x[i] - mx).powi(2)) * sum(&|i| (y[i] - my).powi(2))).sqrt()
    };
    assert_eq!(n, 3);
    assert!((pearson.unwrap() - by_hand).abs() < 1e-15);
    // The ranks are those of the rows kept: 1, 2, and 3 beside 1.5, 3, and 1.5.
    assert_eq!(of(Spearman, true), (Some(0.0), 3));
}

#[test]
fn the_threads_do_not_change_a_correlation() {
    let n = 40_000;
    let cell = |c: usize, i: usize| ((i * (7 + 2 * c) + c) % 1_009) as f64;
    let columns: Vec<(String, OwnedColumn)> = (0..12)
        .map(|c| {
            let mut cells: Vec<f64> = (0..n).map(|i| cell(c, i)).collect();
            if c % 3 == 0 {
                cells[c] = NA;
            }
            (format!("c{c}"), doubles(&cells))
        })
        .collect();
    let of = table(
        columns.iter().map(|(n, c)| (&n[..], c.clone())).collect(),
        Vec::new(),
    );
    let names: Vec<&str> = columns.iter().map(|(n, _)| &n[..]).collect();
    for coefficient in [Pearson, Spearman] {
        let by = |threads| {
            let settings = Settings::default().with_threads(threads);
            rows(
                &of.pairwise_cor(&names, coefficient, true, &settings)
                    .unwrap()
                    .0,
            )
        };
        let one = by(1);
        assert_eq!(one.len(), 66);
        assert_eq!(one, by(4));
    }
}

#[test]
fn a_sensitive_column_marks_the_correlations() {
    let of = table(
        vec![
            ("crp", doubles(&[1.0, 2.0, 4.0])),
            ("age", integers(&[3, 1, 2])),
            ("wbc", integers(&[1, 2, 2])),
        ],
        vec![ColumnFacts::SENSITIVE],
    );
    let marks = |columns: &[&str]| {
        let made = of.pairwise_cor(columns, Pearson, false, &Settings::default());
        let made = made.unwrap().0;
        [0, 1, 2, 3].map(|i| made.metadata().is_sensitive(i))
    };
    assert_eq!(marks(&["age", "crp", "wbc"]), [false, false, true, true]);
    assert_eq!(marks(&["age", "wbc"]), [false; 4]);
}

#[test]
fn a_correlation_refuses_what_it_does_not_read() {
    let of =
        |columns: &[&str]| said(labs().pairwise_cor(columns, Pearson, false, &Settings::default()));
    assert_eq!(
        of(&["age", "site"]),
        (
            "correlation_column_type".to_string(),
            "`columns` must name columns of numbers, not `site`, a factor column.".to_string()
        )
    );
    assert_eq!(of(&["age", "agee"]).0, "unknown_column");
    let none = "`columns` must name at least two columns, not none.";
    assert_eq!(of(&[]).1, none);
    // The number of the columns is refused before the type of the one given.
    let one = "`columns` must name at least two columns, not one, `site`.";
    assert_eq!(of(&["site"]).1, one);
    let count = MOST_COLUMNS + 1;
    let names: Vec<String> = (0..count).map(|i| format!("c{i}")).collect();
    let cells = integers(&[1, 2]);
    let wide = table(
        names.iter().map(|n| (&n[..], cells.clone())).collect(),
        Vec::new(),
    );
    let names: Vec<&str> = names.iter().map(|n| &n[..]).collect();
    let settings = Settings::default();
    assert_eq!(
        said(wide.pairwise_cor(&names, Pearson, false, &settings)),
        (
            "correlation_columns".to_string(),
            "`columns` must name at most 1,000 columns, not 1,001, which make 500,500 pairs."
                .to_string()
        )
    );
    let made = wide.pairwise_cor(&names[1..], Pearson, false, &settings);
    assert_eq!(made.unwrap().0.rows(), 499_500);
    let small = settings.with_memory_limit(MemoryLimit::Bytes(16));
    let refused = labs().pairwise_cor(&["age", "crp"], Pearson, false, &small);
    assert!(refused.is_err());
    assert!(labs().rank("age", &small).is_err());
}

#[test]
fn the_ranks_of_each_kind_that_has_an_order() {
    let ordered = FactorColumn::new(
        vec![3, 2, NONE, 3].into(),
        ["low", "mid", "high"].map(Box::from).into(),
        true,
    );
    let instants = vec![5i64, -1, i64::MIN, 5];
    let of = table(
        vec![
            ("n", integers(&[9, -9, NONE, 9])),
            ("x", doubles(&[0.0, -2.0, NA, -0.0])),
            ("day", OwnedColumn::Date(vec![5, -1, NONE, 5].into())),
            ("civil", OwnedColumn::CivilDatetime(instants.clone().into())),
            (
                "at",
                OwnedColumn::DateTime(
                    DateTimeColumn::new(instants.into(), Some("UTC".into())).unwrap(),
                ),
            ),
            ("grade", OwnedColumn::Factor(ordered.unwrap())),
            ("text", texts(&[Some("a"), None, None, None])),
            ("site", factor(&[1, 2, 1, NONE], &["b", "a"])),
            (
                "seen",
                OwnedColumn::Logical(LogicalColumn::new(vec![1, 0, 1, 0].into()).unwrap()),
            ),
        ],
        Vec::new(),
    );
    let settings = Settings::default();
    for name in ["n", "x", "day", "civil", "at", "grade"] {
        let OwnedColumn::Double(ranks) = of.rank(name, &settings).unwrap() else {
            panic!("doubles");
        };
        assert_eq!((ranks[0], ranks[1], ranks[3]), (2.5, 1.0, 2.5), "{name}");
        assert!(is_na_real(ranks[2]), "{name}");
    }
    let must = "`column` must name a column of numbers, dates, or date-times, or an ordered factor";
    for (name, held) in [
        ("text", "a character"),
        ("site", "a factor"),
        ("seen", "a logical"),
    ] {
        assert_eq!(
            said(of.rank(name, &settings)),
            (
                "rank_column_type".to_string(),
                format!("{must}, not `{name}`, {held} column.")
            )
        );
    }
}
