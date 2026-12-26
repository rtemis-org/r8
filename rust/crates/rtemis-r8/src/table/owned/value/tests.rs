use std::fs::File;

use serde_json::json;

use super::super::test_support::{every_kind, made, snapshot};
use super::super::{ColumnNames, OwnedColumn};
use super::*;
use crate::access::ColumnFacts;
use crate::ir::build::{DoubleSpec, double};
use crate::ir::{ColumnDef, FieldDef, TableDef};
use crate::metadata::TableMetadata;
use crate::name::Name;
use crate::r8d::Reader;

/// Two rows of the type `t::<name>`, of one column of doubles up to `max`.
fn defined(name: &str, max: f64) -> Table {
    let max = Some(max);
    let ty = double(DoubleSpec {
        max,
        ..Default::default()
    });
    let w = FieldDef::new(Name::new("w").unwrap(), ty.unwrap());
    let def = TableDef::new(Name::new(name).unwrap(), vec![ColumnDef::new(w)]);
    let names = ColumnNames::from_iter(["w"]).into();
    let (cells, meta) = (vec![1.0, 2.0].into(), TableMetadata::empty(1).into());
    let columns = vec![OwnedColumn::Double(cells)];
    made(
        &format!("t::{name}"),
        &snapshot([def]),
        2,
        names,
        columns,
        meta,
    )
    .unwrap()
}

/// The hash of `x` by one thread.
fn hash(x: &Table) -> String {
    x.content_hash(SensitiveMode::Include, &Settings::default().with_threads(1))
        .unwrap()
}

/// Tables of the same cells are equal and have one hash, by any number of threads, in
/// either storage of their texts; a table of other rows is another value.
#[test]
fn equal_tables_have_one_hash() {
    for rows in [0, 1, 50] {
        let (x, y) = (every_kind(rows), every_kind(rows));
        assert_eq!(x, y);
        assert_eq!(x, y.to_codes().unwrap());
        for threads in [1, 4] {
            let settings = Settings::default().with_threads(threads);
            assert_eq!(
                hash(&x),
                y.content_hash(SensitiveMode::Include, &settings).unwrap()
            );
        }
        let other = every_kind(rows + 1);
        assert_ne!(x, other);
        assert_ne!(hash(&x), hash(&other));
    }
}

/// Two tables of the same cells and another type, or another declaration of one type,
/// are two values.
#[test]
fn another_type_is_another_value() {
    let [x, y, z] = [("T", 100.0), ("T", 10.0), ("U", 100.0)].map(|(name, max)| defined(name, max));
    assert_eq!(x, defined("T", 100.0));
    for other in [&y, &z] {
        assert_ne!(x, *other);
        assert_ne!(hash(&x), hash(other));
    }
}

/// A change of a unit, of a rule, of a column's name, or of the order of the columns gives
/// another value with another hash; the change made again gives an equal one.
#[test]
fn facts_rules_and_the_order_of_columns_are_of_the_value() {
    let made = |unit: Option<&str>, least: Option<f64>, names: [&str; 2]| {
        let mut meta = TableMetadata::builder(2);
        for unit in [unit, None] {
            let unit = unit.map(str::to_string);
            let facts = ColumnFacts {
                unit,
                ..Default::default()
            };
            meta.push(None, facts);
        }
        let rule = |least| json!({"id": "least", "invariant": {">=": [{"val": ["a"]}, least]}});
        let rules = least.map(|x| serde_json::from_value(rule(x)).unwrap());
        let meta = meta.finish().with_rules(rules.into_iter().collect());
        let columns = names.map(|n| {
            let cells = if n == "a" { [1.0, 2.0] } else { [3.0, 4.0] };
            OwnedColumn::Double(cells.to_vec().into())
        });
        let names = ColumnNames::from_iter(names).into();
        Table::new(2, names, columns.into(), meta.into()).unwrap()
    };
    let every = || {
        [
            made(None, None, ["a", "b"]),
            made(Some("mg"), None, ["a", "b"]),
            made(Some("g"), None, ["a", "b"]),
            made(None, Some(0.0), ["a", "b"]),
            made(None, Some(1.0), ["a", "b"]),
            made(None, None, ["b", "a"]),
            made(None, None, ["a", "c"]),
        ]
    };
    for (i, x) in every().iter().enumerate() {
        for (j, y) in every().iter().enumerate() {
            assert_eq!(x == y, i == j, "{i} and {j}");
            assert_eq!(hash(x) == hash(y), i == j, "{i} and {j}");
        }
    }
}

/// A table is written as a file that gives it back, with its type; a file in its place
/// is refused unless the call replaces it, by a message that names it.
#[test]
fn a_file_gives_back_the_table_written() {
    let dir = std::env::temp_dir().join(format!("r8-value-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let path = dir.join("x.r8d");
    for x in [every_kind(50), every_kind(0), defined("T", 100.0)] {
        let size = x.write_file(&path, true).unwrap();
        assert_eq!(size, std::fs::metadata(&path).unwrap().len());
        let mut file = Reader::open(File::open(&path).unwrap()).unwrap();
        let (y, _) = Table::from_file(&mut file, None, &snapshot([])).unwrap();
        assert_eq!(x, y);
        assert_eq!(hash(&x), hash(&y));
    }
    let before = std::fs::read(&path).unwrap();
    let e = every_kind(1).write_file(&path, false).unwrap_err();
    assert_eq!(e.code(), "file_exists");
    assert!(e.to_string().contains(&path.display().to_string()), "{e}");
    assert_eq!(std::fs::read(&path).unwrap(), before);
    let e = every_kind(1).write_file(&dir.join("none").join("x.r8d"), true);
    assert_eq!(e.unwrap_err().code(), "file_not_written");
    // The name of a table file or of a page is refused, and nothing is written.
    for (name, code) in [("x.csv", "r8d_table_file"), ("x.Html", "r8d_page")] {
        let place = dir.join(name);
        let e = every_kind(1).write_file(&place, true).unwrap_err();
        assert_eq!(e.code(), code);
        assert!(!place.exists());
    }
    std::fs::remove_dir_all(&dir).unwrap();
}
