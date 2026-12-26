use std::sync::Arc;

use super::super::test_support::{every_kind, made, snapshot};
use super::super::{ColumnNames, FactorColumn, Settings};
use super::*;
use crate::access::ColumnFacts;
use crate::ir::{ColumnDef, FieldDef, TableDef};
use crate::layout::TableStyle;
use crate::metadata::TableMetadata;
use crate::name::Name;
use crate::problem::{R8Syntax, RSyntax};
use crate::rules::fault::ExprPlace;
use crate::rules::parse::parse;
use crate::rules::session::NoSession;

fn options() -> PageOptions {
    PageOptions::default().syntax(&R8Syntax).base(1)
}

/// The printed texts of the column `i` of `page`, `-` for a missing cell.
fn shown(page: &TablePage, i: usize) -> Vec<&str> {
    match &page.page[i].cells {
        Cells::Withheld => panic!("a withheld column"),
        Cells::Texts { shown, .. } => shown.iter().map(|t| t.as_deref().unwrap_or("-")).collect(),
    }
}

fn exact(page: &TablePage, i: usize) -> Vec<Option<&str>> {
    match &page.page[i].cells {
        Cells::Withheld => panic!("a withheld column"),
        Cells::Texts { exact, .. } => exact.iter().map(Option::as_deref).collect(),
    }
}

/// The raven of the columns `columns`, the ones of `sensitive` marked.
fn raven(columns: Vec<(&str, OwnedColumn)>, sensitive: &[&str]) -> Table {
    let mut meta = TableMetadata::builder(columns.len());
    for (name, c) in &columns {
        let facts = ColumnFacts {
            sensitive: sensitive.contains(name),
            ..Default::default()
        };
        meta.push(c.stored_type(), facts);
    }
    let names = Arc::new(ColumnNames::from_iter(columns.iter().map(|(n, _)| *n)));
    let rows = columns.first().map_or(0, |(_, c)| c.len());
    let cells = columns.into_iter().map(|(_, c)| c).collect();
    Table::new(rows, names, cells, Arc::new(meta.finish())).unwrap()
}

fn texts(x: &[Option<&str>]) -> OwnedColumn {
    OwnedColumn::Character(x.iter().copied().collect())
}

/// A page of a range holds the texts that the grid of the same rows prints, for every
/// kind of column, and states where it lies in the table.
#[test]
fn a_page_holds_the_texts_of_the_print() {
    let t = every_kind(40);
    let whole = t.page(0..40, 0..99, &options());
    assert_eq!((whole.rows, whole.columns, whole.page.len()), (40, 9, 9));
    let print = LayoutOptions::default()
        .syntax(&R8Syntax)
        .rows(40)
        .width(1_000);
    let print = t.layout(&print).to_string();
    assert_eq!(
        whole.header.spans,
        t.layout(&LayoutOptions::default()).lines[0].spans
    );
    for (i, c) in whole.page.iter().enumerate() {
        // The doubles of the table have no missing cell.
        let missing = if c.name == "d" { 0 } else { 5 };
        let found = (c.missing, c.missing_text);
        assert_eq!(found, (Some(missing), "missing"), "{}", c.name);
        for text in shown(&whole, i).into_iter().filter(|t| *t != "-") {
            assert!(print.contains(text), "{} in\n{print}", text);
        }
    }
    let part = t.page(6..9, 1..4, &options());
    assert_eq!((part.row_range.clone(), part.first_column), (6..9, 1));
    assert_eq!(part.first_number, 7);
    let names: Vec<&str> = part.page.iter().map(|c| c.name.as_str()).collect();
    assert_eq!(names, ["i", "d", "t1"]);
    assert_eq!(shown(&part, 0), ["-", "7", "8"]);
    assert_eq!(shown(&part, 1), ["3.0", "3.5", "4.0"]);
}

/// A range beyond the table is cut to it, and a table without rows or columns has a page.
#[test]
fn a_range_beyond_the_table_is_cut() {
    let t = every_kind(5);
    let page = t.page(3..usize::MAX, 8..usize::MAX, &options());
    assert_eq!((page.row_range.clone(), page.page.len()), (3..5, 1));
    let beyond = t.page(9..12, 20..30, &options());
    assert_eq!((beyond.row_range.clone(), beyond.page.len()), (5..5, 0));
    #[allow(clippy::reversed_empty_ranges)]
    let reversed = t.page(4..2, 0..1, &options());
    assert_eq!(
        (reversed.row_range.clone(), shown(&reversed, 0).len()),
        (4..4, 0)
    );
    let empty = raven(Vec::new(), &[]).page(0..10, 0..10, &options());
    assert_eq!((empty.rows, empty.page.len()), (0, 0));
    let html = empty.html(&Theme::rtemis(), HtmlStyle::Classes);
    assert!(!html.contains("<table"), "{html}");
}

/// A missing cell differs from the texts that read like one, and the words are the host's.
#[test]
fn a_missing_cell_is_no_text() {
    let x = texts(&[None, Some("missing"), Some("NA")]);
    let flag = OwnedColumn::Logical(
        super::super::LogicalColumn::new(vec![1, i32::MIN, 0].into()).unwrap(),
    );
    let t = raven(vec![("x", x), ("flag", flag)], &[]);
    let page = t.page(0..3, 0..2, &options());
    assert_eq!(shown(&page, 0), ["-", "\"missing\"", "NA"]);
    assert_eq!(shown(&page, 1), ["true", "-", "false"]);
    let r = t.page(0..3, 0..2, &options().syntax(&RSyntax));
    assert_eq!(shown(&r, 1), ["TRUE", "-", "FALSE"]);
    assert_eq!(
        (r.page[0].missing_text, r.page[1].missing_text),
        ("<NA>", "NA")
    );
}

/// The exact text stands beside a printed one that differs from the value alone.
#[test]
fn exact_texts_keep_what_the_print_rounds_or_escapes() {
    let x = [0.123456789, 1e300, f64::NAN, f64::INFINITY, 2.0];
    let doubles = OwnedColumn::Double(x.to_vec().into());
    let labels = texts(&[Some("a\nb"), Some("missing"), Some("c"), None, Some("d")]);
    let whole = OwnedColumn::Double(vec![1.5, 2.5, 3.5, 4.5, 5.5].into());
    let levels: Vec<Box<str>> = vec!["p\tq".into(), "r".into()];
    let codes = vec![1, 2, i32::MIN, 1, 2].into();
    let factor = FactorColumn::new(codes, levels.into(), false).unwrap();
    let columns = vec![
        ("x", doubles),
        ("label", labels),
        ("half", whole),
        ("f", OwnedColumn::Factor(factor)),
    ];
    let t = raven(columns, &[]);
    let page = t.page(0..5, 0..4, &options().exact(true));
    let of = exact(&page, 0);
    assert_eq!(of[0], Some("0.123456789"));
    // The printed `1e+300` reads back as the double, as does `2`.
    assert_eq!(of[1..], [None; 4], "{:?}", shown(&page, 0));
    let label = [Some("a\nb"), Some("missing"), None, None, None];
    assert_eq!(exact(&page, 1), label);
    assert_eq!(shown(&page, 1)[0], "a\\nb");
    assert!(exact(&page, 2).is_empty());
    let level = [Some("p\tq"), None, None, Some("p\tq"), None];
    assert_eq!(exact(&page, 3), level);
    let without = t.page(0..5, 0..4, &options());
    assert!((0..4).all(|i| exact(&without, i).is_empty()));
}

/// No printed and no exact text of a page holds a cell of a sensitive column, whether the
/// table's type or the table's own mark states it.
#[test]
fn a_sensitive_column_has_no_cells() {
    let marked = raven(
        vec![
            ("id", OwnedColumn::Integer(vec![1, 2].into())),
            ("crp", OwnedColumn::Double(vec![7007.25, 7008.25].into())),
            ("name", texts(&[Some("zq1"), None])),
        ],
        &["crp", "name"],
    );
    let field = |name: &str, ty: FieldType, sensitive| {
        let mut f = FieldDef::new(Name::new(name).unwrap(), ty);
        f.sensitive = sensitive;
        ColumnDef::new(f)
    };
    let columns = vec![
        field("id", FieldType::Integer(Default::default()), false),
        field("crp", FieldType::Double(Default::default()), true),
    ];
    let docs = snapshot([TableDef::new(Name::new("Labs").unwrap(), columns)]);
    let names = Arc::new(ColumnNames::from_iter(["id", "crp"]));
    let cells = marked.columns()[..2].to_vec();
    let meta = Arc::new(TableMetadata::empty(2));
    let declared = made("t::Labs", &docs, 2, names, cells, meta).unwrap();
    for t in [marked, declared] {
        let page = t.page(0..2, 0..3, &options().exact(true));
        assert!(page.page[1..].iter().all(|c| c.cells == Cells::Withheld));
        assert_eq!(shown(&page, 0), ["1", "2"]);
        let html = page.html(&Theme::rtemis(), HtmlStyle::Inline);
        assert!(html.contains("&lt;sensitive&gt;"), "{html}");
        for text in [html, format!("{page:?}")] {
            assert!(!text.contains("700") && !text.contains("zq"), "{text}");
        }
    }
}

/// A table of more cells than the print counts states no count of missing cells.
#[test]
fn a_large_table_states_no_count_of_missing_cells() {
    let n = COUNTED_CELLS as usize + 1;
    let t = raven(vec![("x", OwnedColumn::Double(vec![1.0; n].into()))], &[]);
    let page = t.page(n - 1..n, 0..1, &options());
    assert_eq!((page.page[0].missing, shown(&page, 0)), (None, vec!["1"]));
    assert_eq!(page.first_number, n as u64);
}

/// The option counts the missing cells of the page's columns in a table of any size.
#[test]
fn an_option_counts_the_missing_cells_of_a_large_table() {
    let n = COUNTED_CELLS as usize + 1;
    let mut x = vec![Some("a"); n];
    (x[0], x[n - 1]) = (None, None);
    let mut y = vec![1; n];
    y[7] = i32::MIN;
    let y = OwnedColumn::Integer(y.into());
    let t = raven(vec![("x", texts(&x)), ("y", y)], &["y"]);
    let page = t.page(5..6, 0..2, &options().count_missing(true));
    let missing: Vec<_> = page.page.iter().map(|c| c.missing).collect();
    assert_eq!(missing, [Some(2), Some(1)]);
}

/// A sensitive column states the count of its missing cells that the print states, and
/// neither says which cells are missing.
#[test]
fn a_sensitive_column_counts_its_missing_cells_as_the_print_does() {
    let y = OwnedColumn::Integer(vec![1, i32::MIN, 3].into());
    let t = raven(vec![("y", y)], &["y"]);
    let print = t.layout(&LayoutOptions::default().syntax(&R8Syntax));
    let print = print.to_string();
    assert!(print.contains("1 missing"), "{print}");
    assert_eq!(print.matches("<sensitive>").count(), 3, "{print}");
    for count in [false, true] {
        let page = t.page(0..3, 0..1, &options().count_missing(count));
        assert_eq!(page.page[0].missing, Some(1));
        assert_eq!(page.page[0].cells, Cells::Withheld);
    }
}

/// The first page of a table and its print write the same rows with the same texts.
#[test]
fn a_first_page_writes_doubles_as_the_print() {
    let double = |x: [f64; 4]| OwnedColumn::Double(x.to_vec().into());
    let columns = vec![
        ("same", double([12.5, 3.25, 0.1234, 7.0])),
        ("large", double([12.5, 2e9, 0.1234, 7.0])),
        ("small", double([12.5, 0.00001, 0.0, -7.0])),
        ("whole", double([0.0, 1.0, -2.0, 1e8])),
        ("other", double([f64::NAN, f64::INFINITY, 0.5, -0.25])),
    ];
    let t = raven(columns, &[]);
    let print = LayoutOptions::default().syntax(&R8Syntax).base(1);
    let print = print.width(1_000).table_style(TableStyle::Grid);
    let print = t.layout(&print).to_string();
    let page = t.page(0..4, 0..5, &options());
    let lines: Vec<&str> = print.trim_end().lines().collect();
    for (r, line) in lines[lines.len() - 4..].iter().enumerate() {
        let printed: Vec<&str> = line.split_whitespace().skip(1).collect();
        let on_page: Vec<&str> = (0..5).map(|i| shown(&page, i)[r]).collect();
        assert_eq!(on_page, printed, "{print}");
    }
}

/// Pages that each take the decimals of the page before keep them past a value of 1e9 or
/// more, which takes its own digits.
#[test]
fn pages_keep_their_decimals_past_a_large_value() {
    let x = vec![12.5, 3.25, 7.0, 2e9, 7.0, 1.5];
    let t = raven(vec![("x", OwnedColumn::Double(x.into()))], &[]);
    let mut held = None;
    let mut pages = Vec::new();
    for start in [0, 2, 4] {
        let page = t.page(start..start + 2, 0..1, &options().decimals(vec![held]));
        held = page.page[0].decimals;
        assert_eq!(held, Some(Decimals::Same(2)));
        pages.extend(shown(&page, 0).into_iter().map(str::to_string));
    }
    assert_eq!(pages[..3], ["12.50", "3.25", "7.00"]);
    assert_eq!(pages[4..], ["7.00", "1.50"]);
    let alone = t.page(3..4, 0..1, &options());
    assert_eq!(pages[3], shown(&alone, 0)[0]);
}

/// A page writes the doubles by the decimals that it is given, and a cell that they would
/// round below four significant digits by its own.
#[test]
fn a_page_keeps_the_decimals_of_another() {
    let x = [
        12.5,
        3.25,
        7.0,
        0.1234,
        0.00012,
        2e9,
        0.00001,
        f64::INFINITY,
    ];
    let t = raven(vec![("x", OwnedColumn::Double(x.to_vec().into()))], &[]);
    let first = t.page(0..2, 0..1, &options());
    assert_eq!(shown(&first, 0), ["12.50", "3.25"]);
    let held = first.page[0].decimals;
    assert_eq!(held, Some(Decimals::Same(2)));
    let next = t.page(1..8, 0..1, &options().decimals(vec![held]).exact(true));
    let expected = [
        "3.25",
        "7.00",
        "0.1234",
        "0.00012",
        "2000000000",
        "1e-05",
        "Inf",
    ];
    assert_eq!(shown(&next, 0), expected);
    assert_eq!(next.page[0].decimals, held);

    let each = t.page(5..7, 0..1, &options()).page[0].decimals;
    assert_eq!(each, Some(Decimals::Each));
    let back = t.page(0..3, 0..1, &options().decimals(vec![each]));
    assert_eq!(shown(&back, 0), ["12.5", "3.25", "7"]);
    // A column without decimals takes those of its cells.
    let free = t.page(0..2, 0..1, &options().decimals(vec![None]));
    assert_eq!(free, first);
}

#[test]
fn a_column_that_is_no_double_or_is_sensitive_states_no_decimals() {
    let x = || OwnedColumn::Double(vec![1.5].into());
    let t = raven(
        vec![("a", texts(&[Some("a")])), ("x", x()), ("s", x())],
        &["s"],
    );
    let page = t.page(0..1, 0..3, &options());
    let decimals: Vec<_> = page.page.iter().map(|c| c.decimals).collect();
    assert_eq!(decimals, [None, Some(Decimals::Same(1)), None]);
}

/// The HTML escapes the texts of the data, aligns numbers at the right, and counts what
/// it leaves out.
#[test]
fn a_page_as_html() {
    let columns = vec![
        ("<b>", texts(&[Some("<script>"), None, Some("a&b")])),
        ("n", OwnedColumn::Integer(vec![1, 2, 3].into())),
        ("m", OwnedColumn::Integer(vec![1, 2, 3].into())),
    ];
    let t = raven(columns, &[]);
    let rule = parse("n > 0", ExprPlace::Rule, &NoSession).unwrap();
    let rule = crate::ir::build::rule(rule, None, None, None).unwrap();
    let meta = (**t.metadata()).clone().with_rules(vec![rule]);
    let names = t.names().clone();
    let t = Table::new(3, names, t.columns().to_vec(), Arc::new(meta)).unwrap();
    let html = t
        .page(0..2, 0..2, &options())
        .html(&Theme::rtemis(), HtmlStyle::Classes);
    let expected = concat!(
        "<div class=\"r8\"><div><span class=\"r8-bracket\">&lt;</span>",
        "<span class=\"r8-type_name\">raven</span><span class=\"r8-muted\"> table</span>",
        "<span class=\"r8-bracket\">&gt;</span>",
        "<span class=\"r8-summary\"> 3 rows × 3 columns</span></div>",
        "<table class=\"dataframe\"><thead><tr><th></th>",
        "<th style=\"text-align:left\"><span class=\"r8-column_name\">&lt;b&gt;</span></th>",
        "<th style=\"text-align:right\"><span class=\"r8-column_name\">n</span></th></tr>",
        "<tr><th></th>",
        "<th style=\"text-align:left\"><span class=\"r8-type_string\">character</span></th>",
        "<th style=\"text-align:right\"><span class=\"r8-type_integer\">integer</span></th></tr>",
        "<tr><th></th>",
        "<th style=\"text-align:left\"><span class=\"r8-missing\">1 missing</span></th>",
        "<th style=\"text-align:right\"></th></tr></thead><tbody>",
        "<tr><th><span class=\"r8-muted\">1</span></th>",
        "<td style=\"text-align:left\">&lt;script&gt;</td>",
        "<td style=\"text-align:right\">1</td></tr>",
        "<tr><th><span class=\"r8-muted\">2</span></th>",
        "<td style=\"text-align:left\"><span class=\"r8-missing\">missing</span></td>",
        "<td style=\"text-align:right\">2</td></tr></tbody></table>",
        "<div><span class=\"r8-muted\">1 row not shown</span></div>",
        "<div><span class=\"r8-muted\">1 column not shown</span></div>",
        "<div><span class=\"r8-muted\">rule: n &gt; 0</span></div></div>",
    );
    assert_eq!(html, expected);
}

/// A plot is that of the whole column whatever the rows of the page, a sensitive column is
/// not drawn, and a table without rows has none.
#[test]
fn an_option_gives_the_plot_of_each_column() {
    let n = 40;
    let half = |x: usize| if x < 30 { 1 } else { 8 };
    let numbers = || OwnedColumn::Integer((0..n).map(half).collect::<Vec<_>>().into());
    let distinct: Vec<String> = (0..n).map(|i| format!("p{i}")).collect();
    let distinct: Vec<_> = distinct.iter().map(|x| Some(x.as_str())).collect();
    let columns = vec![("n", numbers()), ("s", numbers()), ("id", texts(&distinct))];
    let t = raven(columns, &["s"]);
    let on = options().distributions(true);
    let page = t.page(0..5, 0..3, &on);
    let plot = |i: usize| page.page[i].plot.clone().expect("a plot");
    assert_eq!(plot(0), ["██              ", "██            ▆▆"]);
    assert_eq!(plot(1), ["", "<sensitive>"]);
    assert_eq!(plot(2), ["", ""]);
    assert_eq!(t.page(35..40, 0..1, &on).page[0].plot, page.page[0].plot);
    assert!(
        t.page(0..5, 0..3, &options())
            .page
            .iter()
            .all(|c| c.plot.is_none())
    );
    let html = t.notebook_html(&R8Syntax, true);
    assert!(html.contains("line-height:1"), "{html}");
    // Each line is an element, whose spaces a program that writes the page anew keeps.
    let space = "\u{a0}".repeat(12);
    let (first, last) = (
        format!(
            "<div><span class=\"r8-type_integer\" style=\"color:var(--r8-type_integer,#008C92)\">██{space}\u{a0}\u{a0}</span></div>"
        ),
        format!(">██{space}▆▆</span></div></div></th>"),
    );
    assert!(html.contains(&first) && html.contains(&last), "{html}");
    assert!(html.contains(">\u{a0}</span></div><div>"), "{html}");
    let html = t.notebook_html(&R8Syntax, false);
    assert!(!html.contains("line-height:1"), "{html}");
    let empty = raven(vec![("n", OwnedColumn::Integer(Vec::new().into()))], &[]);
    assert_eq!(empty.page(0..5, 0..1, &on).page[0].plot, None);
}

/// A page of rows at positions holds the cells that a page of their copy holds, and states
/// the rows of the copy, without the counts and the plots that read whole columns.
#[test]
fn a_page_at_positions_is_that_of_the_rows_taken() {
    let t = every_kind(40);
    let positions = [39, 6, 0, 6, 13, 2];
    let taken = t.take(&positions, &Settings::default()).unwrap().0;
    let options = options().exact(true).distributions(true);
    for (rows, columns) in [(0..6, 0..9), (2..4, 3..5), (4..99, 8..99), (9..12, 0..2)] {
        let mut whole = taken.page(rows.clone(), columns.clone(), &options);
        for c in &mut whole.page {
            (c.missing, c.plot) = (None, None);
        }
        assert_eq!(t.page_at(&positions, rows, columns, &options), whole);
    }
    assert!(shown(&t.page_at(&[], 0..5, 0..1, &options), 0).is_empty());
}
