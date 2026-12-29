use super::*;
use crate::table::owned::{
    ArcSlice, DateTimeColumn, FactorColumn, OwnedColumn, OwnedView, TextColumn,
};

fn na() -> f64 {
    f64::from_bits(crate::abi::NA_DOUBLE_BITS)
}

/// The type `ty` of a column with missing cells.
fn optional(ty: FieldType) -> FieldType {
    crate::ir::build::with_missing(ty, true)
}

fn of(ty: FieldType, column: &OwnedColumn) -> Distribution {
    let cells = OwnedView::of_column(column);
    Distribution::of(&optional(ty), cells, column.len(), None, false).unwrap()
}

fn of_kind(column: &OwnedColumn) -> Distribution {
    let ty = (column.stored_type())
        .or_else(|| column.kind().default_type())
        .unwrap();
    of(ty, column)
}

/// A hundred of each of `x`, which take the most bins that a column has.
fn hundreds<T: Copy>(x: Vec<T>) -> Vec<T> {
    x.repeat(100)
}

fn doubles(x: Vec<f64>) -> Distribution {
    of_kind(&OwnedColumn::Double(ArcSlice::from(x)))
}

fn integers(x: Vec<i32>) -> Distribution {
    of_kind(&OwnedColumn::Integer(ArcSlice::from(x)))
}

/// Microseconds of the civil date-time `text`.
fn at(text: &str) -> i64 {
    crate::civil::parse(text).unwrap()
}

fn date_of(text: &str) -> i32 {
    crate::canonical::date_days(text) as i32
}

fn edges(d: &Distribution) -> &[Bin] {
    match &d.classes {
        Classes::Bins(bins) => bins,
        other => panic!("{other:?}"),
    }
}

fn bins(d: &Distribution) -> Vec<(&str, u64)> {
    let labels = edges(d).iter().map(|b| &*b.label);
    labels.zip(d.every_row.counts.iter().copied()).collect()
}

fn labels(d: &Distribution) -> Vec<&str> {
    bins(d).into_iter().map(|b| b.0).collect()
}

fn levels(d: &Distribution) -> Vec<(&str, u64)> {
    match &d.classes {
        Classes::Levels(levels) => {
            let levels = levels.iter().map(|l| &**l);
            levels.zip(d.every_row.counts.iter().copied()).collect()
        }
        other => panic!("{other:?}"),
    }
}

fn texts<'a>(x: impl IntoIterator<Item = Option<&'a str>>) -> Distribution {
    of_kind(&OwnedColumn::Character(TextColumn::from_iter(x)))
}

#[test]
fn every_cell_is_counted_once() {
    let x = vec![1.0, na(), 2.5, f64::NAN, f64::INFINITY, -f64::INFINITY, 9.0];
    let d = doubles(x);
    let g = &d.every_row;
    assert_eq!((g.rows, g.missing, g.nan), (7, 1, 1));
    assert_eq!((g.negative_infinite, g.positive_infinite), (1, 1));
    assert_eq!(g.counts.iter().sum::<u64>(), 3);
    assert_eq!(g.denominator(), 5);
}

/// An edge is the double nearest its text, so a cell that equals an edge is in the
/// bin that begins there, where a division of the cell by the width is not.
#[test]
fn a_cell_that_equals_an_edge_is_in_the_bin_that_begins_there() {
    assert_eq!((0.3f64 / 0.1).floor(), 2.0);
    let x: Vec<f64> = (0..=19)
        .map(|k| format!("{k}e-1").parse().unwrap())
        .collect();
    let d = doubles(hundreds(x));
    assert_eq!(bins(&d).len(), 20);
    assert!(bins(&d).iter().all(|b| b.1 == 100), "{d:?}");
    assert_eq!(bins(&d)[3].0, "0.3 to <0.4");
    for b in edges(&d) {
        assert_eq!(b.lower.text.parse::<f64>().unwrap(), b.lower.value);
        assert_eq!(b.upper.text.parse::<f64>().unwrap(), b.upper.value);
    }
}

#[test]
fn the_width_is_the_smallest_that_gives_at_most_20_bins() {
    // 0 to 100 takes 21 bins of 5, and 11 of 10.
    let of = |x| labels(&doubles(hundreds(x))).len();
    assert_eq!(of(vec![0.0, 100.0]), 11);
    assert_eq!(of(vec![0.0, 99.0]), 20);
    let d = doubles(hundreds(vec![-3.0, 4.0]));
    assert_eq!(labels(&d)[0], "-3 to <-2.5");
    assert_eq!(labels(&d).len(), 15);
}

#[test]
fn few_values_have_few_bins() {
    let most = [0, 1, 6, 9, 16, 99, 100, usize::MAX].map(most_bins);
    assert_eq!(most, [5, 5, 5, 6, 8, 19, 20, 20]);
    // Missing, NaN, and infinite cells are no values of a bin.
    let mut x = vec![1.0, 2.0, 3.0, 9.0];
    x.extend([na(), f64::NAN, f64::INFINITY].repeat(100));
    let five = ["0 to <2", "2 to <4", "4 to <6", "6 to <8", "8 to <10"];
    assert_eq!(labels(&doubles(x)), five);
    // Whole numbers keep whole widths.
    let d = integers(vec![1, 2, 3, 9]);
    assert_eq!(
        labels(&d),
        ["0 to 1", "2 to 3", "4 to 5", "6 to 7", "8 to 9"]
    );
    let days = ["2026-01-01", "2026-01-31"].map(date_of);
    let d = of_kind(&OwnedColumn::Date(ArcSlice::from(days.to_vec())));
    assert_eq!(labels(&d).len(), 5);
}

#[test]
fn a_range_of_any_size_has_bins() {
    let max = f64::MAX;
    let tiny = f64::from_bits(1);
    let next = f64::from_bits(1e15f64.to_bits() + 1);
    let ranges = [
        (-max, max),
        (0.0, max),
        (0.0, tiny),
        (-tiny, tiny),
        (1e15, next),
        (1e-10, 3e-10),
        (1.0, 1.0 + f64::EPSILON),
        (-1e300, 1.0),
        (1e9, 1e9 + 1e-6),
    ];
    for (lo, hi) in ranges {
        let d = doubles(vec![lo, hi]);
        let (all, counts) = (edges(&d), &d.every_row.counts);
        assert!((1..=20).contains(&all.len()), "{lo} to {hi}: {d:?}");
        assert_eq!(counts.iter().sum::<u64>(), 2);
        assert!(
            (counts[0], counts[counts.len() - 1]) == (1, 1),
            "{lo} to {hi}: {d:?}"
        );
        let upper = all[all.len() - 1].upper.value;
        assert!(all[0].lower.value <= lo && (hi < upper || upper == max));
        assert!(all.iter().all(|b| b.lower.value < b.upper.value));
    }
}

#[test]
fn one_value_has_one_bin() {
    assert_eq!(bins(&doubles(vec![1.5, 1.5])), [("1.5", 2)]);
    assert_eq!(bins(&doubles(vec![-0.0, 0.0])), [("0", 2)]);
    assert_eq!(bins(&integers(vec![7, 7, 7])), [("7", 3)]);
    assert_eq!(bins(&doubles(vec![])), []);
    let missing = integers(vec![i32::MIN, i32::MIN]);
    assert_eq!((bins(&missing).len(), missing.every_row.missing), (0, 2));
}

#[test]
fn a_bin_of_integers_names_the_values_that_it_holds() {
    let d = integers(vec![1, 3, 3, 4]);
    assert_eq!(bins(&d), [("1", 1), ("2", 0), ("3", 2), ("4", 1)]);
    let d = integers(hundreds(vec![20, 24, 25, 79]));
    assert_eq!(labels(&d).len(), 12);
    assert_eq!(bins(&d)[..2], [("20 to 24", 200), ("25 to 29", 100)]);
    let d = integers(vec![-i32::MAX, i32::MAX]);
    assert_eq!(bins(&d).iter().map(|b| b.1).sum::<u64>(), 2);
    assert_eq!(labels(&integers(hundreds(vec![-7, 40])))[0], "-10 to -6");
}

#[test]
fn an_edge_s_text_is_its_exact_decimal() {
    let text = |digits, exponent| decimal_text(digits, exponent);
    assert_eq!(text(15, -1), "1.5");
    assert_eq!(text(-5, -3), "-0.005");
    assert_eq!(text(20, -1), "2");
    assert_eq!(text(12, 3), "12000");
    assert_eq!(text(5, -5), "0.00005");
    assert_eq!(text(-5, -7), "-5e-7");
    assert_eq!(text(-125, 14), "-1.25e+16");
    assert_eq!(text(0, 7), "0");
    for x in [0.1, -2.5e-7, 1e22, 123456.789, f64::MAX, f64::from_bits(1)] {
        let (digits, exponent) = decimal(x);
        assert_eq!(decimal_text(digits, exponent).parse::<f64>().unwrap(), x);
    }
}

#[test]
fn dates_have_bins_of_the_calendar() {
    let dates = |x: &[&str]| {
        let x: Vec<i32> = x.iter().map(|x| date_of(x)).collect();
        of_kind(&OwnedColumn::Date(ArcSlice::from(hundreds(x))))
    };
    let d = dates(&["2024-02-28", "2024-03-01"]);
    assert_eq!(labels(&d), ["2024-02-28", "2024-02-29", "2024-03-01"]);
    // 2026-01-12 is a Monday.
    let d = dates(&["2026-01-12", "2026-01-18", "2026-01-19", "2026-03-20"]);
    assert_eq!(bins(&d)[0], ("2026-01-12 to 2026-01-18", 200));
    let d = dates(&["2025-12-31", "2026-01-01", "2026-08-15"]);
    assert_eq!(bins(&d)[..2], [("2025-12", 100), ("2026-01", 100)]);
    let d = dates(&["2023-05-01", "2026-01-01"]);
    assert_eq!(labels(&d)[..2], ["2023-Q2", "2023-Q3"]);
    let d = dates(&["1931-05-01", "2026-01-01"]);
    assert_eq!(labels(&d)[0], "1930 to 1934");
    let d = dates(&["0000-01-01", "9999-12-31"]);
    assert_eq!(labels(&d).len(), 20);
    let d = dates(&["1969-12-31", "1970-01-01"]);
    let all = edges(&d);
    let edge = |e: &Edge| (e.text.clone(), e.value);
    assert_eq!(edge(&all[0].lower), ("1969-12-31".into(), -1.0));
    assert_eq!(edge(&all[1].upper), ("1970-01-02".into(), 1.0));
}

#[test]
fn date_times_are_read_on_the_clock_of_their_zone() {
    let x = vec![at("2026-01-12T00:30"), at("2026-01-12T22:30"), i64::MIN];
    let column = |zone: Option<&str>| {
        let x = ArcSlice::from(hundreds(x.clone()));
        OwnedColumn::DateTime(DateTimeColumn::new(x, zone.map(Into::into)).unwrap())
    };
    let d = of_kind(&column(Some("Asia/Tokyo")));
    assert_eq!(labels(&d)[0], "2026-01-12 08:00 to <10:00");
    assert_eq!(d.every_row.missing, 100);
    let ty = FieldType::Posixct {
        zone: None,
        round_to_microsecond: false,
    };
    let unset = of(ty, &column(None));
    assert_eq!(labels(&unset)[0], "2026-01-12 00:00 to <02:00");
    assert_eq!(labels(&unset)[11], "2026-01-12 22:00 to <24:00");
    let open = FieldType::PosixctOpen {
        round_to_microsecond: false,
    };
    assert_eq!(of(open, &column(Some("Asia/Tokyo"))), d);
}

#[test]
fn civil_date_times_have_bins_down_to_a_microsecond() {
    let civil = |x: Vec<i64>| of_kind(&OwnedColumn::CivilDatetime(ArcSlice::from(hundreds(x))));
    let start = at("2026-01-12T06:00");
    let d = civil(vec![start, start + 2]);
    assert_eq!(
        labels(&d)[1],
        "2026-01-12 06:00:00.000001 to <06:00:00.000002"
    );
    assert_eq!(labels(&civil(vec![start])), ["2026-01-12 06:00"]);
    let d = civil(vec![start, start + 90 * SECOND]);
    assert_eq!(labels(&d)[0], "2026-01-12 06:00 to <06:00:05");
    let far = crate::access::POSIXCT_MICROS;
    let d = civil(vec![-far, far]);
    assert_eq!(bins(&d).iter().map(|b| b.1).sum::<u64>(), 200);
    let d = of_kind(&OwnedColumn::CivilDatetime(ArcSlice::from(vec![-far, far])));
    assert_eq!(bins(&d).iter().map(|b| b.1).sum::<u64>(), 2);
}

/// Each width of the calendar is at least the one before it, and its edges ascend.
#[test]
fn the_widths_of_the_calendar_ascend() {
    let widths: Vec<i64> = steps().map(|s| s.edge(1) - s.edge(0)).collect();
    assert!(widths.is_sorted_by(|a, b| a < b), "{widths:?}");
    for step in steps() {
        for x in [at("1969-12-31T23:59:59"), 0, at("2026-07-14T10:20:30")] {
            let k = step.below(x);
            assert!(step.edge(k) <= x && x < step.edge(k + 1));
        }
    }
}

#[test]
fn levels_keep_their_order_and_texts_fall_by_count() {
    let codes = ArcSlice::from(vec![3, 1, 3, i32::MIN]);
    let names: Vec<Box<str>> = ["low", "mid", "high"].map(Into::into).into();
    let factor = OwnedColumn::Factor(FactorColumn::new(codes, names.into(), true).unwrap());
    let d = of_kind(&factor);
    assert_eq!(levels(&d), [("low", 1), ("mid", 0), ("high", 2)]);
    assert_eq!(d.every_row.missing, 1);
    let d = texts([Some("b"), Some("a"), None, Some("c"), Some("c")]);
    assert_eq!(levels(&d), [("c", 2), ("a", 1), ("b", 1)]);
    let logical = crate::table::owned::LogicalColumn::new(ArcSlice::from(vec![1, 1, i32::MIN]));
    let d = of_kind(&OwnedColumn::Logical(logical.unwrap()));
    assert_eq!(levels(&d), [("false", 0), ("true", 2)]);
}

/// A column of codes gives what the same cells give without them: the texts that no cell
/// has are no levels, and a slice counts its own cells.
#[test]
fn a_column_of_codes_counts_its_texts() {
    let cells = |i: usize| (!i.is_multiple_of(7)).then(|| ["b", "a", "é", ""][i % 4]);
    let plain = |from: usize| {
        let mut x = crate::table::owned::TextBuilder::default();
        (from..90).for_each(|i| match cells(i) {
            Some(t) => x.push(t),
            None => x.push_missing(),
        });
        x.finish().unwrap()
    };
    let coded = plain(0).to_codes().unwrap();
    assert!(
        OwnedView::of_column(&OwnedColumn::Character(coded.clone()))
            .text_codes()
            .is_some()
    );
    for (from, coded) in [(0, coded.clone()), (87, coded.slice(87..90))] {
        let marks: Vec<bool> = (from..90).map(|i| i % 3 == 0).collect();
        let [a, b] = [coded, plain(from)].map(|x| {
            let x = OwnedColumn::Character(x);
            let ty = OwnedView::of_column(&x);
            let of = FieldType::Character(Default::default());
            Distribution::of(&of, ty, 90 - from, Some(&marks), false).unwrap()
        });
        assert_eq!(a, b);
    }
}

#[test]
fn every_distinct_text_is_kept() {
    let names: Vec<String> = (0..2500).map(|k| k.to_string()).collect();
    let d = texts(names.iter().map(|x| Some(&**x)));
    assert_eq!(levels(&d).len(), 2500);
}

#[test]
fn a_column_without_a_distribution_says_why() {
    let x = OwnedColumn::Integer(ArcSlice::from(vec![1]));
    let cells = OwnedView::of_column(&x);
    let why = |ty: &FieldType, is_sensitive| {
        Distribution::of(ty, cells, 1, None, is_sensitive).unwrap_err()
    };
    let ty = x.kind().default_type().unwrap();
    assert_eq!(why(&ty, true), NoDistribution::Sensitive);
    assert_eq!(why(&FieldType::Raw, false), NoDistribution::Type);
    assert_eq!(why(&FieldType::SemiStructured, false), NoDistribution::Type);
    assert_eq!(why(&FieldType::Date, false), NoDistribution::Unread);
}

/// The missing cells are counted in the rows marked also where the type has no bars.
#[test]
fn a_type_without_bars_has_its_missing_cells_counted_twice() {
    let x = OwnedColumn::Character(TextColumn::from_iter([Some("a"), None, None, Some("b")]));
    let cells = OwnedView::of_column(&x);
    let marks = [true, true, false, false];
    let ty = crate::ir::build::option(FieldType::Raw).unwrap();
    let c = ColumnDistribution::of("x", &ty, None, cells, 4, Some(&marks), false);
    assert_eq!(c.counts, Err(NoDistribution::Type));
    assert_eq!(
        (c.missing, c.missing_among),
        (2, Some(MissingAmong::Count(1)))
    );
}

/// Each case holds what exact fractions give, and every host that draws a histogram gives
/// the same.
#[test]
fn a_drawn_histogram_has_the_bins_of_exact_fractions() {
    let cases = include_str!("bins.tsv").lines().skip(3);
    let mut count = 0;
    for case in cases {
        let parts: Vec<&str> = case.split('\t').collect();
        let [name, is_whole, most, times, values, edges, of_bins] = parts[..] else {
            panic!("{case}")
        };
        let numbers = |of: &str| -> Vec<f64> {
            let of = of.split(' ').map(|x| x.parse().expect("a number"));
            of.collect()
        };
        let values = numbers(values).repeat(times.parse().expect("a count"));
        let drawn = drawn_edges(&values, is_whole == "true", most.parse().ok());
        assert_eq!(drawn, numbers(edges), "{name}");
        let of_bins: Vec<u64> = numbers(of_bins).iter().map(|c| *c as u64).collect();
        assert_eq!(counts(&drawn, &values), of_bins, "{name}");
        count += 1;
    }
    assert_eq!(count, 48);
}
