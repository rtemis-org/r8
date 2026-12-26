//! The plots of the columns of a table in the header of its print.

use std::sync::Arc;

use super::{ColumnNames, FactorColumn, LogicalColumn, OwnedColumn, OwnedView, Table, TextColumn};
use crate::access::ColumnFacts;
use crate::ir::FieldType;
use crate::layout::plots::{BLOCKS, SAMPLED, mixed, plot, sampled};
use crate::layout::{LayoutOptions, TableStyle};
use crate::metadata::TableMetadata;

fn of(column: &OwnedColumn, width: usize, unicode: bool) -> Vec<String> {
    let ty = (column.stored_type())
        .or_else(|| column.kind().default_type())
        .unwrap();
    let ty = match &ty {
        FieldType::Option { inner, .. } => inner,
        ty => ty,
    };
    let rows = sampled(column.len());
    let right = matches!(ty, FieldType::Double(_) | FieldType::Integer(_));
    plot(
        ty,
        OwnedView::of_column(column),
        &rows,
        width,
        right,
        unicode,
    )
}

fn doubles(x: Vec<f64>) -> OwnedColumn {
    OwnedColumn::Double(x.into())
}

fn integers(x: Vec<i32>) -> OwnedColumn {
    OwnedColumn::Integer(x.into())
}

fn texts(x: &[&str]) -> OwnedColumn {
    OwnedColumn::Character(TextColumn::from_iter(x.iter().map(|x| Some(*x))))
}

fn missing() -> f64 {
    f64::from_bits(crate::abi::NA_DOUBLE_BITS)
}

fn factor(levels: &[&str], codes: Vec<i32>) -> OwnedColumn {
    let levels: Vec<Box<str>> = levels.iter().map(|l| (*l).into()).collect();
    OwnedColumn::Factor(FactorColumn::new(codes.into(), levels.into(), false).unwrap())
}

/// The lowest mark stands for any count above 0, and a blank for a count of 0.
#[test]
fn a_plot_of_numbers_has_a_bin_for_each_character() {
    let mut x = vec![0.0; 100];
    x.extend([3.5; 50]);
    x.extend([10.0, missing(), f64::NAN, f64::INFINITY]);
    let x = doubles(x);
    assert_eq!(of(&x, 5, true), ["█    ", "██  ▁"]);
    assert_eq!(of(&x, 5, false), ["#=  ."]);
}

#[test]
fn a_bar_of_whole_numbers_stands_for_as_many_values_as_the_others() {
    // Three years in seven characters, and 20 values in 11, at the right as the cells.
    assert_eq!(
        of(&integers(vec![2007, 2008, 2009]), 7, true),
        [" ██████"; 2]
    );
    assert_eq!(
        of(&integers((1..=20).collect()), 11, true),
        [" ██████████"; 2]
    );
    let limits = integers(vec![i32::MIN + 1, i32::MAX]);
    assert_eq!(of(&limits, 4, true), ["█  █"; 2]);
}

#[test]
fn a_column_of_one_value_has_one_bar_and_one_without_a_value_none() {
    for x in [doubles(vec![0.3; 9]), integers(vec![-4; 9])] {
        assert_eq!(of(&x, 4, true), ["████"; 2]);
    }
    assert_eq!(of(&doubles(vec![missing(); 3]), 4, true), ["", ""]);
    let far = doubles(vec![f64::MIN, f64::MAX]);
    assert_eq!(of(&far, 3, true), ["█ █"; 2]);
}

#[test]
fn a_level_has_a_bar_in_the_order_of_the_levels() {
    // The third level has no cell.
    let x = factor(&["a", "b", "c", "d"], vec![1, 1, 2, 4, 4, 4, 4]);
    assert_eq!(of(&x, 11, true), ["         ██", "██ ▄▄    ██"]);
    // The two most frequent levels, and the mark of the others.
    assert_eq!(of(&x, 5, true), ["  █  ", "█ █ …"]);
    let logicals = OwnedColumn::Logical(LogicalColumn::new(vec![0, 1, 1, 1].into()).unwrap());
    assert_eq!(of(&logicals, 7, true), ["    ███", "▆▆▆ ███"]);
}

#[test]
fn texts_have_bars_where_they_are_few_and_repeat() {
    assert_eq!(
        of(&texts(&["b", "a", "b", "b", "b"]), 3, true),
        ["█  ", "█ ▄"]
    );
    assert_eq!(of(&texts(&["p01", "p02", "p03"]), 8, true), ["", ""]);
    let many: Vec<String> = (0..60).map(|i| (i % 30).to_string()).collect();
    let many: Vec<&str> = many.iter().map(String::as_str).collect();
    assert_eq!(of(&texts(&many), 8, true), ["", ""]);
}

/// The rows of a long column lie one in each part, and a plot of them differs by at most
/// one step of a bar from that of every row in the range of the rows read.
#[test]
fn a_long_column_is_drawn_from_rows_spread_over_it() {
    let n = 1_000_000;
    let rows = sampled(n);
    assert_eq!((rows.len(), sampled(9_999).len()), (SAMPLED, 9_999));
    assert!(rows.iter().enumerate().all(|(k, &i)| i / 100 == k));
    assert_eq!(sampled(10_001).len(), SAMPLED);
    let of_step = |c: char| BLOCKS.iter().position(|b| *b == c).map_or(0, |k| k + 1);
    let steps = |lines: Vec<String>| -> Vec<usize> {
        let line = |l: &String| l.chars().map(of_step).collect::<Vec<_>>();
        line(&lines[0])
            .iter()
            .zip(line(&lines[1]))
            .map(|(a, b)| a + b)
            .collect()
    };
    let uniform = |i: usize| (mixed(i as u64 + 77) >> 11) as f64 / (1u64 << 53) as f64;
    let made: [(&str, Vec<f64>); 4] = [
        ("sorted", (0..n).map(|i| i as f64).collect()),
        ("periodic", (0..n).map(|i| (i % 100) as f64).collect()),
        ("uniform", (0..n).map(uniform).collect()),
        (
            "bell",
            (0..n)
                .map(|i| (0..6).map(|k| uniform(6 * i + k)).sum())
                .collect(),
        ),
    ];
    for (name, x) in made {
        let of = |x: Vec<f64>| {
            let rows: Vec<usize> = (0..x.len()).collect();
            let ty = FieldType::Double(Default::default());
            steps(plot(
                &ty,
                OwnedView::of_column(&doubles(x)),
                &rows,
                10,
                true,
                true,
            ))
        };
        let read: Vec<f64> = rows.iter().map(|&i| x[i]).collect();
        let lo = read.iter().copied().fold(f64::INFINITY, f64::min);
        let hi = read.iter().copied().fold(f64::NEG_INFINITY, f64::max);
        let every = x.into_iter().filter(|x| (lo..=hi).contains(x)).collect();
        let (few, all) = (of(read), of(every));
        let far = few.iter().zip(&all).map(|(a, b)| a.abs_diff(*b)).max();
        assert!(far <= Some(1), "{name}: {few:?} for {all:?}");
    }
}

/// The plots end the header, below the missing cells, and a sensitive column has none.
#[test]
fn the_header_of_a_table_ends_with_its_plots() {
    let table = |crp: Vec<f64>, dose: Vec<f64>| {
        let mut meta = TableMetadata::builder(2);
        meta.push(None, ColumnFacts::default());
        meta.push(
            None,
            ColumnFacts {
                sensitive: true,
                ..Default::default()
            },
        );
        let names = Arc::new(ColumnNames::from_iter(["crp", "dose"]));
        let columns = vec![doubles(crp), doubles(dose)];
        let rows = columns[0].len();
        Table::new(rows, names, columns, Arc::new(meta.finish())).unwrap()
    };
    let options = LayoutOptions::default().distributions(true);
    let x = table(vec![1.0, 1.0, 9.5, missing()], vec![7007.0; 4]);
    let text = x.layout(&options);
    let lines = text.plain_lines();
    let at = lines
        .iter()
        .position(|l| l.contains("1 missing") || l.contains("1 NA"))
        .unwrap();
    assert!(
        lines[at + 1].contains('█') && !lines[at + 1].contains("<sensitive>"),
        "{lines:#?}"
    );
    assert!(
        lines[at + 2].contains('█') && lines[at + 2].contains("<sensitive>"),
        "{lines:#?}"
    );
    assert!(lines[at + 3].starts_with('├'));
    let faint = |line: usize| text.lines[line].spans.iter().any(|s| s.is_faint);
    assert!(faint(at + 1) && faint(at + 2) && !faint(at) && !faint(at + 3));
    let plain = x
        .layout(&options.clone().table_style(TableStyle::Grid))
        .plain_lines();
    assert!(
        plain.iter().any(|l| l.contains('█')) && plain.iter().all(|l| l.trim_end() == l),
        "{plain:#?}"
    );
    let ascii = x.layout(&options.clone().unicode(false)).plain_lines();
    assert!(
        ascii.iter().all(|l| l.is_ascii()) && ascii.iter().any(|l| l.contains('#')),
        "{ascii:#?}"
    );
    // Without the option, and without rows, the header has no line more.
    let none = table(vec![], vec![]);
    let lines = |x: &Table, o: &LayoutOptions| x.layout(o).lines.len();
    assert_eq!(
        lines(&none, &options),
        lines(&none, &LayoutOptions::default())
    );
    assert_eq!(
        lines(&x, &options),
        lines(&x, &LayoutOptions::default()) + 2
    );
}
