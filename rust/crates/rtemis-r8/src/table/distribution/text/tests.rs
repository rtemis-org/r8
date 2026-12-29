use super::*;
use crate::problem::R8Syntax;
use crate::problem::Syntax;
use crate::problem::r::RSyntax;
use std::sync::Arc;

use crate::access::ColumnFacts;
use crate::metadata::TableMetadata;
use crate::table::owned::{
    ArcSlice, ColumnNames, FactorColumn, OwnedColumn, OwnedView, Settings, Table, TextColumn,
};

fn printed(
    name: &str,
    column: &OwnedColumn,
    unit: Option<&str>,
    options: &LayoutOptions,
) -> Vec<String> {
    let ty = (column.stored_type()).or_else(|| column.kind().default_type());
    let ty = ty.unwrap();
    let cells = OwnedView::of_column(column);
    let c = ColumnDistribution::of(name, &ty, unit, cells, column.len(), None, false);
    let d = Distributions {
        rows: c.rows,
        asked: 1,
        is_whole: false,
        columns: vec![c],
    };
    let lines = d.layout("labs", options).plain_lines();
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
    let lines = printed("site", &site(), None, &options(60, &R8Syntax));
    assert_eq!(
        lines,
        [
            "site  categorical (4 levels), 100 rows, 1 missing (1% of all rows)",
            "                                   rows  % of 99 not missing",
            "        a  ██████████████████████    50     51",
            "        b  ███████████               25     25",
            "        c                             0      0",
            "\"missing\"  ██████████▌               24     24",
            "  missing                             1",
        ]
    );
    let lines = printed("site", &site(), None, &options(60, &RSyntax).unicode(false));
    assert_eq!(
        lines[0],
        "site  factor (4 levels), 100 rows, 1 NA (1% of all rows)"
    );
    assert!(lines[2].starts_with("      a  ####") && lines[2].ends_with("    50     51"));
    assert_eq!(lines[6].split_whitespace().collect::<Vec<_>>(), ["NA", "1"]);
}

#[test]
fn numbers_print_their_bins_and_the_cells_that_are_no_number() {
    let x = vec![1.0, 2.0, 2.0, 7.5, f64::NAN, -f64::INFINITY];
    let x = OwnedColumn::Double(ArcSlice::from(x));
    let lines = printed("crp", &x, Some("mg/L"), &options(50, &RSyntax));
    assert_eq!(
        lines[0],
        "crp (mg/L)  double, 6 rows, 1 NA (17% of all rows)"
    );
    assert_eq!(lines[1], "mean 3.125, sd 2.955, median 2.00,");
    assert_eq!(lines[2], "quartiles 1.75 and 3.375, of 4 finite values");
    assert_eq!(lines[4].trim_start().split("  ").next(), Some("0 to <2"));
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
    let at = |width, k| printed("site", &x, None, &options(width, &R8Syntax)).swap_remove(k);
    let line = |label: &str, bar: usize, rest: &str| format!("{label}  {}{rest}", "█".repeat(bar));
    assert!(at(54, 1).ends_with("rows  % of all rows"));
    assert_eq!(
        at(54, 2),
        line("a long name of a site", 10, "     2     67")
    );
    assert!(at(53, 1).ends_with("rows"));
    assert_eq!(at(53, 2), line("a long name of a site", 24, "     2"));
    assert_eq!(at(30, 2), line("a long name…", 10, "     2"));
    assert_eq!(display_width(&at(200, 1)), WIDEST);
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
        ["id  string, 800 rows", "800 distinct values"]
    );
    assert!(number(texts(ids(3))).is_some());
    // Each of 1,001 texts three times.
    assert!(number(texts(ids(1001).chain(ids(1001)).chain(ids(1001)))).is_some());
    // One identifier of 799 repeats: 20 of 800 cells have a line.
    assert!(number(texts(ids(799).chain(ids(1)))).is_some());
    // One text of 400 cells, and 400 that stand once.
    let one = std::iter::repeat_n("none", 400);
    let mixed = lines(texts(ids(400).chain(one)));
    assert_eq!(mixed.len(), 22);
    assert!(mixed[2].trim_start().starts_with("none"), "{}", mixed[2]);
    // 20 texts have a line each.
    assert_eq!(lines(texts(ids(20).chain(ids(20)))).len(), 22);
}

#[test]
fn levels_past_the_19_most_frequent_merge() {
    // Level k, from 1, has k cells, and the levels stand in that order.
    let codes: Vec<i32> = (1..=22).flat_map(|k| vec![k; k as usize]).collect();
    let names: Vec<Box<str>> = (1..=22).map(|k| format!("l{k}").into()).collect();
    let column = FactorColumn::new(ArcSlice::from(codes), names.into(), false).unwrap();
    let x = OwnedColumn::Factor(column);
    let lines = printed("x", &x, None, &options(60, &R8Syntax));
    assert_eq!(lines.len(), 22);
    assert!(lines[2].trim_start().starts_with("l4 "), "{}", lines[2]);
    let last: Vec<&str> = lines[21].split_whitespace().collect();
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
    let lines = printed("x", &x, None, &options(60, &R8Syntax));
    assert_eq!(
        lines,
        [
            "x  integer, 100 rows, 97 missing (97% of all rows)",
            "mean 1.667, sd 0.5774, median 2.000,",
            "quartiles 1.500 and 2.000",
            "                                    rows  % of 3 not missing",
            "      1  ████████████▌                 1     33",
            "      2  █████████████████████████     2     67",
            "missing                               97",
        ]
    );
}

#[test]
fn a_column_without_cells_prints_its_levels_without_percentages() {
    let levels: Vec<Box<str>> = ["a", "b"].map(Into::into).into();
    let x = FactorColumn::new(ArcSlice::from(vec![]), levels.into(), false).unwrap();
    let lines = printed("x", &OwnedColumn::Factor(x), None, &options(20, &R8Syntax));
    assert_eq!(lines[0], "x  categorical (2 levels), 0 rows");
    assert_eq!(lines[2].split_whitespace().collect::<Vec<_>>(), ["a", "0"]);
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

/// A table of the rows of `rows` patients, whose `dose` is sensitive.
fn labs(rows: usize) -> Table {
    let ids: Vec<String> = (0..rows).map(|k| format!("p{k}")).collect();
    let crp = |k: usize| match k % 10 {
        0 => f64::from_bits(crate::abi::NA_DOUBLE_BITS),
        k => (k * k) as f64 / 2.0,
    };
    let sites = ["north", "north", "south", "east", "west"];
    let columns = vec![
        texts(ids.iter().map(|x| &**x)),
        texts((0..rows).map(|k| sites[k % 5])),
        OwnedColumn::Integer(
            (0..rows)
                .map(|k| 20 + (k * 7 % 60) as i32)
                .collect::<Vec<_>>()
                .into(),
        ),
        OwnedColumn::Double((0..rows).map(crp).collect::<Vec<_>>().into()),
        OwnedColumn::Double(
            (0..rows)
                .map(|k| if k < 3 { crp(0) } else { 7007.0 })
                .collect::<Vec<_>>()
                .into(),
        ),
    ];
    let mut meta = TableMetadata::builder(5);
    for i in 0..5 {
        let facts = ColumnFacts {
            unit: (i == 3).then(|| "mg/L".into()),
            sensitive: i == 4,
            ..Default::default()
        };
        meta.push(None, facts);
    }
    let names = Arc::new(ColumnNames::from_iter(["id", "site", "age", "crp", "dose"]));
    Table::new(rows, names, columns, Arc::new(meta.finish())).unwrap()
}

fn list_of(x: &Table, columns: Option<&[&str]>, options: &LayoutOptions) -> Vec<String> {
    let d = x
        .distributions(columns, None, &Settings::default())
        .unwrap();
    let lines = d.layout("labs", options).plain_lines();
    assert!(
        lines
            .iter()
            .all(|l| display_width(l) <= options.width.max(60)),
        "{lines:#?}"
    );
    lines
}

#[test]
fn every_column_prints_as_a_line() {
    let x = labs(300);
    assert_eq!(
        list_of(&x, None, &options(80, &R8Syntax)),
        [
            "5 columns, 300 rows",
            "column      type     missing  distribution",
            "id          string         0  300 distinct values",
            "site        string         0  north 40.0%, east 20.0%, south 20.0%, 1 more",
            "age         integer        0  20 ████████████ 79  49.50 (17.35)",
            "crp (mg/L)  double        30   0 █▃▃▃▃ ▃ ▃    45  15.83 (13.26)",
            "dose        double         3  <sensitive>",
            "first bin's start, plot, last bin's end, mean (sd); % of the rows not missing",
            "distribution(labs, \"site\") draws one column.",
        ]
    );
    let ascii = list_of(&x, None, &options(80, &RSyntax).unicode(false));
    assert!(ascii.iter().all(|l| l.is_ascii()), "{ascii:#?}");
    assert!(
        ascii.last().unwrap().starts_with("r8distribution(labs, "),
        "{ascii:#?}"
    );
}

/// The mean leaves every line of a narrower list, and the ends of the bins where they have
/// no room next. The legend names what stands.
#[test]
fn a_narrow_list_leaves_out_the_means_first() {
    let x = labs(300);
    let columns = ["age", "crp", "site", "dose", "id"];
    let at = |width| list_of(&x, Some(&columns), &options(width, &R8Syntax));
    let wide = at(68);
    assert!(
        wide[2].ends_with("20 ████████████ 79  49.50 (17.35)"),
        "{wide:#?}"
    );
    let narrow = at(55);
    assert!(narrow[2].ends_with("  20 ████████████ 79"), "{narrow:#?}");
    assert!(narrow[3].ends_with("   0 █▃▃▃▃ ▃ ▃    45"), "{narrow:#?}");
    assert_eq!(
        narrow[7..9],
        [
            "first bin's start, plot, last bin's end;",
            "% of the rows not missing"
        ]
    );
    let least = at(30);
    assert!(least[2].ends_with("  █████████…"), "{least:#?}");
    assert_eq!(least[7], "% of the rows not missing");
    // Beside the means, a plot of dates starts where its own first day ends.
    let days = OwnedColumn::Date(vec![20_000, 20_001, 20_002].into());
    let weights = OwnedColumn::Double(vec![2600.0, 4000.0, 6300.0].into());
    let names = Arc::new(ColumnNames::from_iter(["day", "weight"]));
    let meta = Arc::new(TableMetadata::empty(2));
    let y = Table::new(3, names, vec![days, weights], meta).unwrap();
    let at = |width| list_of(&y, None, &options(width, &R8Syntax));
    assert!(at(80)[3].contains("        2000 "), "{:#?}", at(80));
    assert!(at(64)[3].contains("  2000 "), "{:#?}", at(64));
    assert!(!at(64)[3].contains("   2000 ") && at(64)[3].ends_with(')'));
    // The legend names no plot where the list has none.
    let levels = x.distributions(None, None, &Settings::default()).unwrap();
    let levels = Distributions {
        columns: levels.columns.into_iter().take(2).collect(),
        asked: 2,
        ..levels
    };
    let lines = levels.layout("labs", &options(80, &R8Syntax)).plain_lines();
    assert_eq!(lines[4], "% of the rows not missing");
}

/// The statistics are those of the functions of their names, over the finite cells.
#[test]
fn a_column_of_numbers_has_its_statistics() {
    let of = |x: Vec<f64>| {
        let x = OwnedColumn::Double(x.into());
        let ty = x.kind().default_type().unwrap();
        let n = x.len();
        let c = ColumnDistribution::of("x", &ty, None, OwnedView::of_column(&x), n, None, false);
        c.counts.unwrap().every_row.statistics
    };
    let texts = |x: Vec<f64>| mean_and_sd(&of(x).unwrap(), Words::of(&R8Syntax));
    let x = of(vec![4.0, 1.0, f64::INFINITY, 2.0, f64::NAN, 3.0]).unwrap();
    assert_eq!((x.n, x.mean, x.median), (4, 2.5, 2.5));
    assert_eq!((x.lower_quartile, x.upper_quartile), (1.75, 3.25));
    assert_eq!(x.sd, Some((5.0f64 / 3.0).sqrt()));
    assert_eq!(of(vec![f64::NAN]), None);
    assert_eq!(texts(vec![5.3]), "5.30 (missing)");
    assert_eq!(texts(vec![5.0, 5.0]), "5.00 (0.00)");
    assert_eq!(texts(vec![0.012, 0.013]), "0.012500 (0.0007071)");
    assert_eq!(texts(vec![-1.0, 1.0, -0.001]), "-0.0003333 (1.0000002)");
    assert_eq!(texts(vec![1e12, 3e12]), "2000000000000 (1414213562373)");
}

/// The value holds the number of missing cells of a sensitive column and no other count,
/// however a call reaches it.
#[test]
fn a_sensitive_column_has_its_missing_cells_counted_alone() {
    let x = labs(300);
    for columns in [Some(&["dose"][..]), Some(&["crp", "dose"]), None] {
        let d = x
            .distributions(columns, None, &Settings::default())
            .unwrap();
        let dose = d.columns.last().unwrap();
        assert_eq!((&*dose.name, dose.missing), ("dose", 3));
        assert_eq!(dose.counts, Err(NoDistribution::Sensitive));
        assert!(!format!("{d:?}").contains("7007"));
        let text = d
            .layout("labs", &options(80, &R8Syntax))
            .plain_lines()
            .join("\n");
        assert_eq!(text.matches("<sensitive>").count(), 1, "{text}");
    }
    assert_eq!(
        list_of(&x, Some(&["dose"]), &options(80, &R8Syntax)),
        [
            "dose  double, 300 rows, 3 missing (1.0% of all rows)",
            "<sensitive>"
        ]
    );
    // The levels of a factor are values of its cells.
    let site = site();
    let ty = site
        .stored_type()
        .or_else(|| site.kind().default_type())
        .unwrap();
    let c = ColumnDistribution::of(
        "site",
        &ty,
        None,
        OwnedView::of_column(&site),
        100,
        None,
        true,
    );
    assert_eq!(c.missing, 1);
    assert!(
        c.qualifier.is_none() && !format!("{:?}", c.ty).contains("\"missing\""),
        "{c:?}"
    );
}

/// The columns past the 128 that have a line are not counted.
#[test]
fn a_wide_table_prints_128_lines() {
    let names: Vec<String> = (1..=5_000).map(|i| format!("g{i}")).collect();
    let column = OwnedColumn::Double(vec![1.0, 2.5, 2.5].into());
    let names = Arc::new(ColumnNames::from_iter(names.iter().map(|n| &**n)));
    let meta = Arc::new(TableMetadata::empty(5_000));
    let x = Table::new(3, names, vec![column; 5_000], meta).unwrap();
    let lines = list_of(&x, None, &options(80, &R8Syntax));
    assert_eq!(lines.len(), 133);
    assert!(lines[0].starts_with("5,000 columns, 3 rows"));
    assert_eq!(
        lines[131],
        "4,872 more columns not shown. Name up to 128 in `columns` to choose which."
    );
    assert_eq!(lines[132], "distribution(labs, \"g1\") draws one column.");
}

#[test]
fn a_percentage_has_a_decimal_above_200_rows() {
    let of = |count, of| percentage(count, of);
    assert_eq!([of(1, 3), of(1, 200), of(67, 201)], ["33", "1", "33.3"]);
    assert_eq!([of(1, 8), of(1, 400), of(1, 2_001)], ["13", "0.3", "<0.1"]);
    assert_eq!([of(1, 1_000_000), of(0, 9), of(9, 9)], ["<0.1", "0", "100"]);
}
