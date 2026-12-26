use super::*;
use crate::problem::R8Syntax;
use crate::problem::Syntax;
use crate::problem::r::RSyntax;
use crate::table::owned::{ArcSlice, FactorColumn, OwnedColumn, OwnedView, TextColumn};

fn printed(
    name: &str,
    column: &OwnedColumn,
    unit: Option<&str>,
    options: &LayoutOptions,
) -> Vec<String> {
    let ty = (column.stored_type()).or_else(|| column.kind().default_type());
    let ty = ty.unwrap();
    let cells = OwnedView::of_column(column);
    let d = Distribution::of(&ty, cells, column.len(), false).unwrap();
    let lines = distribution_lines(name, &ty, unit, cells, &d, options);
    let lines: Vec<String> = crate::text::Text { lines }.plain_lines();
    for l in &lines[1..] {
        assert!(display_width(l) <= options.width, "{l}");
    }
    lines
}

fn options(width: usize, syntax: &'static dyn Syntax) -> LayoutOptions {
    LayoutOptions::default().width(width).syntax(syntax)
}

/// 100 cells: 50 of `a`, 25 of `b`, none of `c`, 24 of `missing`, and one missing.
fn site() -> OwnedColumn {
    let of = |code: i32, n: usize| std::iter::repeat_n(code, n);
    let codes: Vec<i32> = (of(1, 50).chain(of(2, 25)).chain(of(4, 24)))
        .chain([i32::MIN])
        .collect();
    let levels: Vec<Box<str>> = ["a", "b", "c", "missing"].map(Into::into).into();
    OwnedColumn::Factor(FactorColumn::new(ArcSlice::from(codes), levels.into(), false).unwrap())
}

#[test]
fn a_factor_prints_its_levels_and_its_missing_cells() {
    let lines = printed("site", &site(), None, &options(40, &R8Syntax));
    assert_eq!(
        lines,
        [
            "site  factor (4 levels), 100 rows, 1 missing",
            "        a  █████████████████  50   50.0%",
            "        b  ████████▌          25   25.0%",
            "        c                      0    0.0%",
            "\"missing\"  ████████▏          24   24.0%",
            "  missing                      1    1.0%",
        ]
    );
    let lines = printed("site", &site(), None, &options(40, &RSyntax).unicode(false));
    assert_eq!(lines[0], "site  factor (4 levels), 100 rows, 1 NA");
    assert_eq!(lines[2], "      b  ##########           25   25.0%");
    assert_eq!(lines[5], "     NA                        1    1.0%");
}

#[test]
fn numbers_print_their_bins_and_the_cells_that_are_no_number() {
    let x = vec![1.0, 2.0, 2.0, 7.5, f64::NAN, -f64::INFINITY];
    let x = OwnedColumn::Double(ArcSlice::from(x));
    let lines = printed("crp", &x, Some("mg/L"), &options(50, &RSyntax));
    assert_eq!(lines[0], "crp [mg/L]  double, 6 rows");
    assert_eq!(lines[1].trim_start().split("  ").next(), Some("1 to <1.5"));
    let last: Vec<String> = lines[lines.len() - 2..]
        .iter()
        .map(|l| l.split_whitespace().next().unwrap().to_string())
        .collect();
    assert_eq!(last, ["NaN", "-Inf"]);
}

/// A narrow print leaves out the percentages first, and then cuts the labels.
#[test]
fn a_narrow_print_keeps_a_bar_of_ten_characters() {
    let x = texts(["a long name of a site", "a long name of a site", "b"]);
    let at = |width| printed("site", &x, None, &options(width, &R8Syntax)).swap_remove(1);
    let line = |label: &str, bar: usize, rest: &str| format!("{label}  {}{rest}", "█".repeat(bar));
    assert_eq!(at(44), line("a long name of a site", 10, "  2   66.7%"));
    assert_eq!(at(43), line("a long name of a site", 17, "  2"));
    assert_eq!(at(30), line("a long name of…", 10, "  2"));
    assert_eq!(display_width(&at(200)), WIDEST);
}

fn texts<'a>(x: impl IntoIterator<Item = &'a str>) -> OwnedColumn {
    OwnedColumn::Character(TextColumn::from_iter(x.into_iter().map(Some)))
}

/// Texts print their number where all are distinct, where they are more than 1,000,
/// and where the 19 most frequent of more than 20 hold less than a tenth of the cells.
#[test]
fn texts_that_bars_would_not_describe_print_their_number() {
    let names: Vec<String> = (0..=1000).map(|k| format!("p{k}")).collect();
    let ids = |n: usize| names[..n].iter().map(|x| &**x);
    let lines = |x| printed("id", &x, None, &options(80, &R8Syntax));
    let number = |x| (lines(x).len() == 2).then_some(());
    assert_eq!(
        lines(texts(ids(800))),
        ["id  character, 800 rows", "800 distinct texts"]
    );
    assert!(number(texts(ids(3))).is_some());
    // Each of 1,001 texts three times.
    assert!(number(texts(ids(1001).chain(ids(1001)).chain(ids(1001)))).is_some());
    // One identifier of 799 repeats: 20 of 800 cells have a line.
    assert!(number(texts(ids(799).chain(ids(1)))).is_some());
    // One text of 400 cells, and 400 that stand once.
    let one = std::iter::repeat_n("none", 400);
    let mixed = lines(texts(ids(400).chain(one)));
    assert_eq!(mixed.len(), 21);
    assert!(mixed[1].trim_start().starts_with("none"), "{}", mixed[1]);
    // 20 texts have a line each.
    assert_eq!(lines(texts(ids(20).chain(ids(20)))).len(), 21);
}

#[test]
fn levels_past_the_19_most_frequent_merge() {
    // Level k, from 1, has k cells, and the levels stand in that order.
    let codes: Vec<i32> = (1..=22).flat_map(|k| vec![k; k as usize]).collect();
    let names: Vec<Box<str>> = (1..=22).map(|k| format!("l{k}").into()).collect();
    let column = FactorColumn::new(ArcSlice::from(codes), names.into(), false).unwrap();
    let x = OwnedColumn::Factor(column);
    let lines = printed("x", &x, None, &options(60, &R8Syntax));
    assert_eq!(lines.len(), 21);
    assert!(lines[1].trim_start().starts_with("l4 "), "{}", lines[1]);
    let last: Vec<&str> = lines[20].split_whitespace().collect();
    assert_eq!(
        (last[..3].join(" "), last[4]),
        ("others (3 levels)".into(), "6")
    );
}

/// The bars keep their scale in a column that is mostly missing.
#[test]
fn the_missing_cells_take_no_part_in_the_scale() {
    let x = [vec![1], vec![2; 2], vec![i32::MIN; 97]].concat();
    let x = OwnedColumn::Integer(ArcSlice::from(x));
    let lines = printed("x", &x, None, &options(40, &R8Syntax));
    assert_eq!(
        lines,
        [
            "x  integer, 100 rows, 97 missing",
            "      1  █████████▌            1    1.0%",
            "      2  ███████████████████   2    2.0%",
            "missing                       97   97.0%",
        ]
    );
}

#[test]
fn a_column_without_cells_prints_its_levels_without_percentages() {
    let levels: Vec<Box<str>> = ["a", "b"].map(Into::into).into();
    let x = FactorColumn::new(ArcSlice::from(vec![]), levels.into(), false).unwrap();
    let lines = printed("x", &OwnedColumn::Factor(x), None, &options(20, &R8Syntax));
    assert_eq!(lines[0], "x  factor (2 levels), 0 rows");
    assert_eq!(lines[1].split_whitespace().collect::<Vec<_>>(), ["a", "0"]);
    let x = OwnedColumn::Double(ArcSlice::from(vec![]));
    let lines = printed("x", &x, None, &options(20, &R8Syntax));
    assert_eq!(lines, ["x  double, 0 rows"]);
}

#[test]
fn a_bar_shows_every_count_above_zero() {
    assert_eq!(bar(0, 10, 10, true), "");
    assert_eq!(bar(1, 1_000_000, 10, true), "▏");
    assert_eq!(bar(1, 1_000_000, 10, false), "#");
    assert_eq!(bar(7, 7, 3, true), "███");
    assert_eq!(bar(u64::MAX, u64::MAX, 3, false), "###");
}
