use std::sync::Arc;

use super::super::test_support::{every_kind, made, snapshot};
use super::super::{ColumnNames, FactorColumn};
use super::*;
use crate::access::ColumnFacts;
use crate::ir::{ColumnDef, FieldDef, TableDef};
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
