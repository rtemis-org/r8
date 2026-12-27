//! The counts of the rows that a call names, beside those of every row.

use crate::access::ColumnFacts;
use crate::canonical::date_days;
use crate::civil;
use crate::ir::Literal;
use crate::table::chart::ChartKind;
use crate::table::owned::chart_tests::{NONE, doubles, factor, first_line, integers, table, texts};
use crate::table::owned::{
    Classes, ColumnDistribution, DateTimeColumn, Distribution, LogicalColumn, MissingAmong,
    NoDistribution, OwnedColumn, Settings, Table,
};

const NA: f64 = f64::from_bits(crate::abi::NA_DOUBLE_BITS);

/// The one column of `x`, with the counts of the rows `among`.
fn column(cells: OwnedColumn, among: Option<&[u32]>) -> ColumnDistribution {
    let x = table(vec![("x", cells)], Vec::new());
    let made = x.distributions(None, among, &Settings::default()).unwrap();
    made.columns()[0].clone()
}

fn counts(cells: OwnedColumn, among: Option<&[u32]>) -> Distribution {
    column(cells, among).counts.unwrap()
}

fn numbers() -> OwnedColumn {
    doubles(&[
        0.5,
        NA,
        3.0,
        f64::NAN,
        f64::NEG_INFINITY,
        f64::INFINITY,
        9.0,
    ])
}

fn in_tokyo(instants: Vec<i64>) -> OwnedColumn {
    let cells = DateTimeColumn::new(instants.into(), Some("Asia/Tokyo".into()));
    OwnedColumn::DateTime(cells.unwrap())
}

#[test]
fn a_choice_of_rows_moves_no_bin_and_no_level() {
    let alone = counts(numbers(), None);
    assert!(alone.among.is_none() && column(numbers(), None).missing_among.is_none());
    for among in [&[][..], &[2], &[6, 1, 1, 3, 4, 5]] {
        let made = counts(numbers(), Some(among));
        assert_eq!(
            (&made.classes, &made.every_row),
            (&alone.classes, &alone.every_row)
        );
    }
    let among = counts(numbers(), Some(&[6, 1, 1, 3, 4, 5])).among.unwrap();
    let others = [
        among.missing,
        among.nan,
        among.negative_infinite,
        among.positive_infinite,
    ];
    assert_eq!((among.rows, others), (5, [1; 4]));
    assert_eq!(among.counts.iter().sum::<u64>(), 1);
    assert_eq!(among.counts.last(), Some(&1));

    // No row is chosen, and the bins hold none.
    let none = counts(numbers(), Some(&[])).among.unwrap();
    assert_eq!((none.rows, none.counts.iter().sum::<u64>()), (0, 0));
    assert_eq!(none.counts.len(), alone.every_row.counts.len());
}

/// Every row named is the count of every row, for each kind of column.
#[test]
fn every_row_named_is_counted_as_every_row() {
    let instants = vec![0, 86_400_000_000, i64::MIN, 5];
    let columns = [
        numbers(),
        doubles(&[NA, NA]),
        doubles(&[2.5, 2.5]),
        integers(&[4, NONE, 7, 7]),
        OwnedColumn::Date(vec![3, NONE, 90].into()),
        OwnedColumn::CivilDatetime(instants.clone().into()),
        in_tokyo(instants),
        OwnedColumn::Logical(LogicalColumn::new(vec![1, NONE, 0].into()).unwrap()),
        factor(&[2, NONE, 2, 1], &["f", "unknown", "m"]),
        texts(&[Some("b"), None, Some("a"), Some("b")]),
    ];
    for cells in columns {
        let every: Vec<u32> = (0..cells.len() as u32).collect();
        let made = counts(cells.clone(), Some(&every));
        let mut among = made.among.unwrap();
        among.statistics = made.every_row.statistics.clone();
        assert_eq!(among, made.every_row, "{cells:?}");
        let half = counts(cells, Some(&every[..every.len() / 2]))
            .among
            .unwrap();
        let counted = half.missing + half.nan + half.negative_infinite + half.positive_infinite;
        assert_eq!(counted + half.counts.iter().sum::<u64>(), half.rows);
    }
}

/// With one row chosen, its count of missing cells is the state of that cell.
#[test]
fn a_sensitive_column_withholds_the_second_count() {
    let sensitive = ColumnFacts {
        sensitive: true,
        ..Default::default()
    };
    let x = table(vec![("x", doubles(&[1.0, NA, 3.0]))], vec![sensitive]);
    for among in [&[][..], &[1], &[0, 1, 2]] {
        let made = x
            .distributions(None, Some(among), &Settings::default())
            .unwrap();
        let c = &made.columns()[0];
        assert_eq!(
            (c.missing, c.missing_among),
            (1, Some(MissingAmong::Withheld))
        );
        assert_eq!(c.counts, Err(NoDistribution::Sensitive));
    }
}

#[test]
fn the_most_frequent_levels_of_every_row_stay() {
    let cells = || factor(&[1, 2, 3, 3, 4, 4, 5], &["a", "b", "c", "d", "e"]);
    let made = counts(cells(), Some(&[0, 1, 6]));
    let levels = |d: &Distribution| match &d.classes {
        Classes::Levels(levels) => levels.join(" "),
        bins => panic!("{bins:?}"),
    };
    let of = |most: usize| {
        let d = made.with_most_levels(most);
        let among = d.among.clone().unwrap().counts;
        (levels(&d), d.merged, d.every_row.counts, among)
    };
    // The first of the three levels of one row stays.
    assert_eq!(
        of(4),
        ("a c d".into(), 2, vec![1, 2, 2, 2], vec![1, 0, 0, 2])
    );
    assert_eq!(of(3), ("c d".into(), 3, vec![2, 2, 3], vec![0, 0, 3]));
    assert_eq!(of(1), (String::new(), 5, vec![7], vec![3]));
    assert_eq!(of(0), of(1));
    assert_eq!(made.with_most_levels(5), made);
    let merged = made.with_most_levels(3);
    assert_eq!(merged.with_most_levels(2), merged);
    let bins = counts(numbers(), None);
    assert_eq!(bins.with_most_levels(1), bins);
}

/// The edges of a histogram of `cells`, in its document.
fn drawn(cells: OwnedColumn) -> Vec<f64> {
    let x = table(vec![("x", cells)], Vec::new());
    let arguments = [("x", Literal::Character("x".into()))];
    let (made, _) = x.draw(ChartKind::Histogram, &arguments).unwrap();
    let document = made.document();
    let (_, edges) = document.split_once(r#""edges":["#).unwrap();
    let (edges, _) = edges.split_once(']').unwrap();
    edges.split(',').map(|e| e.parse().unwrap()).collect()
}

/// The header of a column and its histogram show the same bins. A document writes a time in
/// milliseconds.
#[test]
fn the_bins_are_those_of_a_histogram() {
    let day = |text: &str| date_days(text) as i32;
    let at = |text: &str| civil::parse(text).unwrap();
    let instants = vec![
        at("2026-01-05 10:30:00"),
        at("2026-01-05 13:00:00"),
        i64::MIN,
    ];
    let many: Vec<i32> = (0..5_000).map(|i| i * 7919 % 1_013).collect();
    let days = vec![
        day("2025-11-20"),
        day("2026-04-02"),
        NONE,
        day("2026-01-31"),
    ];
    for (cells, unit) in [
        (numbers(), 1.0),
        (
            doubles(&many.iter().map(|&i| f64::from(i) / 7.0).collect::<Vec<_>>()),
            1.0,
        ),
        (integers(&many), 1.0),
        (integers(&[3, 3]), 1.0),
        (doubles(&[5.3, NA, 5.3]), 1.0),
        (doubles(&[f64::MAX, 0.0]), 1.0),
        (
            OwnedColumn::CivilDatetime(vec![at("2026-01-05 10:30:00"); 2].into()),
            0.001,
        ),
        (OwnedColumn::Date(days.into()), 86_400_000.0),
        (OwnedColumn::CivilDatetime(instants.clone().into()), 0.001),
        (in_tokyo(instants), 0.001),
    ] {
        let Classes::Bins(bins) = counts(cells.clone(), None).classes else {
            panic!("{cells:?}")
        };
        let mut edges = vec![bins[0].lower.value * unit];
        edges.extend(bins.iter().map(|b| b.upper.value * unit));
        assert_eq!(edges, drawn(cells));
    }
}

#[test]
fn a_position_outside_the_table_is_refused() {
    let x = table(vec![("x", integers(&[1, 2]))], Vec::new());
    let of = |rows: &[u32]| x.distributions(Some(&["x"]), Some(rows), &Settings::default());
    let e = of(&[0, 2]).unwrap_err();
    assert_eq!(e.code(), "index_out_of_range");
    assert!(
        first_line(&e).starts_with("`among` must hold positions from 0 to 1, not 2"),
        "{e}"
    );
    let empty = Table::clone(&table(vec![("x", integers(&[]))], Vec::new()));
    let made = empty
        .distributions(None, Some(&[]), &Settings::default())
        .unwrap();
    assert_eq!(
        made.columns()[0]
            .counts
            .as_ref()
            .unwrap()
            .among
            .as_ref()
            .unwrap()
            .rows,
        0
    );
}
