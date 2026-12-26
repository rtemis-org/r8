//! A sensitive column stays sensitive in every table made from its table.

use std::io::Cursor;
use std::sync::Arc;

use super::test_support::{made, snapshot};
use super::{Aggregate, Assignment, ColumnNames, ConvertOptions, Notes, OwnedColumn, OwnedView};
use super::{Error, Settings, Table, Values};
use crate::access::ColumnFacts;
use crate::compiled::Snapshot;
use crate::ir::{ColumnDef, FieldDef, FieldType, Logic, TableDef};
use crate::layout::LayoutOptions;
use crate::memory::MemoryLimit;
use crate::metadata::TableMetadata;
use crate::name::{Name, QualifiedName};
use crate::problem::R8Syntax;
use crate::r8d::{Reader, write};
use crate::rules::fault::ExprPlace;
use crate::rules::parse::parse;
use crate::rules::session::NoSession;
use crate::table::join::{Join, Relationship};
use crate::table::reshape::pivot::{MAX_COLUMNS, Pivot};
use crate::table::reshape::unpivot::Unpivot;
use crate::table::reshape::{Columns, RowOrder};

/// A column `name` of doubles, `sensitive` where `sensitive`.
fn doubles(name: &str, sensitive: bool) -> ColumnDef {
    let ty = FieldType::Double(Default::default());
    let mut field = FieldDef::new(Name::new(name).unwrap(), ty);
    field.sensitive = sensitive;
    ColumnDef::new(field)
}

/// The type `t::Labs`: the integers `id`, the doubles `crp`, `sensitive` where
/// `sensitive`, and the doubles `dose`.
fn labs(sensitive: bool) -> Snapshot {
    let id = FieldDef::new(
        Name::new("id").unwrap(),
        FieldType::Integer(Default::default()),
    );
    let columns = vec![
        ColumnDef::new(id),
        doubles("crp", sensitive),
        doubles("dose", false),
    ];
    snapshot([TableDef::new(Name::new("Labs").unwrap(), columns)])
}

/// A table of [`labs()`], whose `crp` holds the cells 7007.25 and 7008.25.
fn table(docs: &Snapshot) -> Table {
    let cells = |x: [f64; 2]| OwnedColumn::Double(x.to_vec().into());
    let columns = vec![
        OwnedColumn::Integer(vec![1, 2].into()),
        cells([7007.25, 7008.25]),
        cells([1.5, 2.5]),
    ];
    let names = Arc::new(ColumnNames::from_iter(["id", "crp", "dose"]));
    let meta = Arc::new(TableMetadata::empty(3));
    made("t::Labs", docs, 2, names, columns, meta).unwrap()
}

/// The raven of the columns of [`table()`].
fn raven(docs: &Snapshot) -> Table {
    let to = docs.table_type(&QualifiedName::parse("R8::Raven").unwrap());
    of(table(docs).convert(
        &to.unwrap(),
        &ConvertOptions::default(),
        &Settings::default(),
    ))
}

fn of(made: Result<(Table, Notes), Error>) -> Table {
    made.unwrap().0
}

fn expr(text: &str) -> Logic {
    parse(text, ExprPlace::Calculation, &NoSession).unwrap()
}

fn shown(x: &Table) -> String {
    x.layout(&LayoutOptions::default()).to_string()
}

/// Checks that the sensitive columns of `x` are `columns`, and that its print shows no
/// cell of `crp`.
#[track_caller]
fn assert_sensitive(x: &Table, columns: &[&str]) {
    assert_eq!(x.sensitive_columns(), columns);
    assert_eq!(x.has_sensitive(), !columns.is_empty());
    let text = shown(x);
    assert!(!text.contains("700"), "{text}");
    if x.rows() > 0 && !columns.is_empty() {
        assert!(text.contains("<sensitive>"), "{text}");
    }
}

/// A raven of the columns of a named type keeps the marks of the type, and every
/// operation over the raven keeps them, also where no row is left.
#[test]
fn a_raven_keeps_the_marks_of_its_columns() {
    let s = Settings::default();
    let docs = labs(true);
    let x = table(&docs);
    assert_sensitive(&x, &["crp"]);
    assert_sensitive(&of(x.select(&["dose", "crp"], &s)), &["crp"]);
    assert_sensitive(&of(x.drop(&["id"], &s)), &["crp"]);
    let r = raven(&docs);
    assert!(r.table_type().is_raven());
    let none = expr("id > 9");
    let first = expr("id < 2");
    for y in [
        r.clone(),
        of(r.filter(&first, &s)),
        of(r.filter(&none, &s)),
        of(r.sort(&["dose"], &["dose"], &s)),
        of(r.take(&[1], &s)),
        of(r.index(&[1], &["crp"], &s)),
        of(Table::bind(&[&r, &r], &s)),
        r.slice(0..1),
    ] {
        assert_sensitive(&y, &["crp"]);
    }
    assert_sensitive(&of(r.drop(&["crp"], &s)), &[]);
    assert_sensitive(&of(r.rename(&["crp"], &["c"], &s)), &["c"]);
    let y = of(r.select(&["id", "crp"], &s));
    let call = Join::default()
        .by(&["id"])
        .relationship(Relationship::ManyToMany)
        .suffix_y("_y");
    assert_sensitive(&of(r.join(&y, &call, &s)), &["crp", "crp_y"]);
}

/// Cells given to a sensitive column leave it sensitive, and a key of a summary, the
/// values of a pivot, and a stack of columns of which one is sensitive are sensitive.
#[test]
fn a_mark_is_kept_by_a_write_a_summary_and_a_reshape() {
    let s = Settings::default();
    let r = raven(&labs(true));
    let cells = OwnedColumn::Double(vec![7001.0, 7002.0].into());
    let given = Assignment {
        column: "crp",
        values: Values::Cells(&cells),
        ty: None,
    };
    assert_sensitive(&of(r.assign(&[given], &[], &s)), &["crp"]);
    let n = expr("n()");
    let count = Aggregate {
        name: "n",
        expr: &n,
        ty: None,
    };
    assert_sensitive(&of(r.summarize(&[count], &["crp"], &s)), &["crp"]);
    let long = |columns: &[&str]| {
        let call = Unpivot {
            columns: Columns::One(columns),
            names_to: "name",
            values_to: Some("value"),
            labels: None,
            drop_missing: false,
            row_order: RowOrder::default(),
            memory_limit: MemoryLimit::Available,
            threads: 1,
        };
        of(r.unpivot(&call, &s))
    };
    let stacked = long(&["dose", "crp"]);
    assert_sensitive(&stacked, &["value"]);
    assert_sensitive(&long(&["dose"]), &["crp"]);
    let call = Pivot {
        names_from: "name",
        values_from: Some(&["value"]),
        aggregates: None,
        by: Some(&["id"]),
        separator: "_",
        max_columns: MAX_COLUMNS,
        memory_limit: MemoryLimit::Available,
        threads: 1,
    };
    let wide = of(stacked.pivot(&call, None, &s));
    assert_sensitive(&wide, &["dose", "crp"]);
}

/// The file of a raven keeps its marks, and the mark changes neither the equality of two
/// tables nor their hash.
#[test]
fn a_file_keeps_the_marks_and_a_hash_leaves_them_out() {
    let docs = labs(true);
    let x = raven(&docs);
    let bytes = write(Vec::new(), OwnedView::new(&x), x.type_name(), &docs).unwrap();
    let mut reader = Reader::open(Cursor::new(bytes)).unwrap();
    let (y, _) = Table::from_file(&mut reader, None, &docs).unwrap();
    assert_sensitive(&y, &["crp"]);
    let plain = raven(&labs(false));
    assert!(!plain.has_sensitive());
    assert!(x == plain);
    let settings = Settings::default();
    assert_eq!(x.content_hash(&settings), plain.content_hash(&settings));
}

/// The sensitive columns of the summary of `x` by `by` that one expression computes.
fn summary(x: &Table, by: &[&str], e: &str) -> Vec<String> {
    let e = expr(e);
    let entry = Aggregate {
        name: "made",
        expr: &e,
        ty: None,
    };
    let made = of(x.summarize(&[entry], by, &Settings::default()));
    if made
        .sensitive_columns()
        .iter()
        .any(|c| c.starts_with("made"))
    {
        let text = shown(&made);
        assert!(
            text.contains("<sensitive>") && !text.contains("700"),
            "{text}"
        );
    }
    made.sensitive_columns()
}

fn computed<'a>(column: &'a str, e: &'a Logic) -> Assignment<'a> {
    Assignment {
        column,
        values: Values::Expr(e),
        ty: None,
    }
}

/// A column is sensitive where its expression reads a sensitive column, whatever it
/// computes: a mean, a count of the column's cells, a flag, or a column of an `each()`.
/// `n()` reads no column, also in the groups of a sensitive key.
#[test]
fn a_column_computed_from_a_sensitive_one_is_sensitive() {
    let s = Settings::default();
    let docs = labs(true);
    let each = r#"mean(each("dose", "crp"))"#;
    for x in [table(&docs), raven(&docs)] {
        for (e, sensitive) in [
            ("mean(crp)", true),
            ("n_unique(crp)", true),
            ("sum(if is_missing(crp) { 1 } else { 0 })", true),
            ("mean(dose + crp)", true),
            ("mean(dose)", false),
            ("n()", false),
        ] {
            let want: &[&str] = if sensitive { &["made"] } else { &[] };
            assert_eq!(summary(&x, &[], e), want, "{e}");
            assert_eq!(summary(&x, &["id"], e), want, "{e}");
        }
        assert_eq!(summary(&x, &["crp"], "n()"), ["crp"]);
        assert_eq!(summary(&x, &["id"], each).len(), 1);
    }
    let r = raven(&docs);
    let set = |columns: &[Assignment<'_>], by: &[&str]| of(r.assign(columns, by, &s));
    let missing = expr("is_missing(crp)");
    let mean = expr("mean(crp)");
    let double = expr("dose * 2");
    let made = set(
        &[
            computed("a", &missing),
            computed("b", &mean),
            computed("c", &double),
        ],
        &["id"],
    );
    assert_eq!(made.sensitive_columns(), ["crp", "a", "b"]);
    // A later call reads the computed column as it reads `crp`.
    let again = expr("b + 1");
    let made = of(made.assign(&[computed("d", &again)], &[], &s));
    assert_eq!(made.sensitive_columns(), ["crp", "a", "b", "d"]);
    // A column that is replaced stays sensitive, whatever replaces its cells, as a
    // declared column does.
    assert_eq!(
        set(&[computed("crp", &double)], &[]).sensitive_columns(),
        ["crp"]
    );
    assert_eq!(
        set(&[computed("dose", &mean)], &[]).sensitive_columns(),
        ["crp", "dose"]
    );
    // The columns that a pivot computes.
    let entry = |name, expr| Aggregate {
        name,
        expr,
        ty: None,
    };
    let n = expr("n()");
    let text = expr(r#"if id > 1 { "late" } else { "early" }"#);
    let named = set(&[computed("arm", &text)], &[]);
    for (e, want) in [(&mean, 2), (&n, 0)] {
        let call = Pivot {
            names_from: "arm",
            values_from: None,
            aggregates: Some(&[entry("made", e)]),
            by: Some(&["id"]),
            separator: "_",
            max_columns: MAX_COLUMNS,
            memory_limit: MemoryLimit::Available,
            threads: 1,
        };
        let wide = of(named.pivot(&call, None, &s));
        assert_eq!(wide.sensitive_columns().len(), want);
    }
}

/// A column that the table's type declares without `sensitive` takes no sensitive cells:
/// the declaration decides the print, which would show them.
#[test]
fn a_column_declared_without_the_mark_takes_no_sensitive_cells() {
    let s = Settings::default();
    let x = table(&labs(true));
    let log = expr("log(crp)");
    let e = x.assign(&[computed("dose", &log)], &[], &s).unwrap_err();
    assert_eq!(e.code(), "sensitive_undeclared");
    assert_eq!(
        e.diagnostic(&R8Syntax).render(&R8Syntax),
        "The expression of `dose` reads a sensitive column, and `t::Labs` does not declare `dose` as sensitive. [sensitive_undeclared]\n    \
         Expected: an expression that reads no sensitive column\n    \
         Received: an expression that reads a sensitive column\n  \
         Suggestion: declare `dose` in `t::Labs` as `field(double(), sensitive = true)`"
    );
    let half = expr("dose * 0.5");
    assert!(x.assign(&[computed("dose", &half)], &[], &s).is_ok());
    assert!(x.assign(&[computed("crp", &half)], &[], &s).is_ok());
    // A sensitive column does not take such a column's name either.
    let columns = [("crp", false), ("dose", true)].map(|(name, sensitive)| ColumnDef {
        required: false,
        ..doubles(name, sensitive)
    });
    let def = TableDef {
        open: true,
        ..TableDef::new(Name::new("Open").unwrap(), columns.into())
    };
    let docs = snapshot([def]);
    let mut meta = TableMetadata::builder(1);
    meta.push(None, ColumnFacts::SENSITIVE);
    let x = made(
        "t::Open",
        &docs,
        2,
        Arc::new(ColumnNames::from_iter(["marker"])),
        vec![OwnedColumn::Double(vec![7007.25, 7008.25].into())],
        Arc::new(meta.finish()),
    )
    .unwrap();
    assert_sensitive(&x, &["marker"]);
    let e = x.rename(&["marker"], &["crp"], &s).unwrap_err();
    assert_eq!(e.code(), "sensitive_undeclared");
    let text = e.to_string();
    let first = "`marker` is sensitive and cannot be renamed to `crp`, which `t::Open` does not declare as sensitive.";
    assert!(text.starts_with(first), "{text}");
    assert_sensitive(&of(x.rename(&["marker"], &["dose"], &s)), &["dose"]);
}
