//! A sensitive column stays sensitive in every table made from its table.

use std::io::Cursor;
use std::sync::Arc;

use serde_json::{Value, json};

use super::test_support::{made, snapshot};
use super::{Aggregate, Assignment, ColumnNames, ConvertOptions, Notes, OwnedColumn, OwnedView};
use super::{Error, Settings, Table, Values};
use crate::compiled::Snapshot;
use crate::ir::json::test_support::from_value;
use crate::ir::{Logic, TableDef};
use crate::layout::LayoutOptions;
use crate::memory::MemoryLimit;
use crate::metadata::TableMetadata;
use crate::r8d::{Reader, write};
use crate::rules::NoLookup;
use crate::table::join::{Join, Relationship};
use crate::table::reshape::pivot::{MAX_COLUMNS, Pivot};
use crate::table::reshape::unpivot::Unpivot;
use crate::table::reshape::{Columns, RowOrder};

/// The type `t::Labs`: the integers `id`, the doubles `crp`, `sensitive` where
/// `sensitive`, and the doubles `dose`.
fn labs(sensitive: bool) -> Snapshot {
    let double = json!({"kind": "double"});
    let def: TableDef = from_value(
        json!({
            "name": "Labs", "version": 1,
            "columns": [
                {"name": "id", "type": {"kind": "integer"}},
                {"name": "crp", "type": double, "sensitive": sensitive},
                {"name": "dose", "type": double},
            ],
        }),
        &NoLookup,
    )
    .unwrap();
    snapshot([def])
}

/// A table of [`labs()`], whose `crp` holds the cells 7007.25 and 7008.25.
fn table(docs: &Snapshot) -> Table {
    let doubles = |x: [f64; 2]| OwnedColumn::Double(x.to_vec().into());
    let columns = vec![
        OwnedColumn::Integer(vec![1, 2].into()),
        doubles([7007.25, 7008.25]),
        doubles([1.5, 2.5]),
    ];
    let names = Arc::new(ColumnNames::from_iter(["id", "crp", "dose"]));
    let meta = Arc::new(TableMetadata::empty(3));
    made("t::Labs", docs, 2, names, columns, meta).unwrap()
}

/// The raven of the columns of [`table()`].
fn raven(docs: &Snapshot) -> Table {
    let to = docs.table_type(&crate::name::QualifiedName::parse("R8::Raven").unwrap());
    of(table(docs).convert(
        &to.unwrap(),
        &ConvertOptions::default(),
        &Settings::default(),
    ))
}

fn of(made: Result<(Table, Notes), Error>) -> Table {
    made.unwrap().0
}

fn expr(v: Value) -> Logic {
    serde_json::from_value(v).unwrap()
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
    let none = expr(json!({">": [{"val": ["id"]}, 9]}));
    let first = expr(json!({"<": [{"val": ["id"]}, 2]}));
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
    let n = expr(json!({"n": []}));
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
