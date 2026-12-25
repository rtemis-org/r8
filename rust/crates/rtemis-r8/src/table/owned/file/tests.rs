use std::io::Cursor;

use serde_json::json;

use super::super::test_support::{assert_cells, every_kind, made, snapshot};
use super::super::{TextColumn, TypedTable};
use super::*;
use crate::access::ColumnFacts;
use crate::ir::json::test_support::from_value;
use crate::metadata::TableMetadata;
use crate::problem::RSyntax;
use crate::r8d::{R8dError, write};
use crate::rules::NoLookup;

type Read = Result<(OwnedTable, Notes), TableError>;

/// The file of `x`, of its type in `docs`.
fn file(x: &OwnedTable, docs: &Snapshot) -> Vec<u8> {
    let q = x.type_name().unwrap();
    write(Vec::new(), OwnedView::new(x), q, docs).unwrap()
}

fn read(bytes: Vec<u8>, columns: Option<&[&str]>, docs: &Snapshot) -> Read {
    OwnedTable::from_file(&mut Reader::open(Cursor::new(bytes))?, columns, docs)
}

/// The types `t::Dose`, of the unique integers `id` and the doubles `w` in "mg",
/// at most `max` and above `id`, both required, and an open column `at`.
fn types(max: i32) -> Snapshot {
    let dose = json!({
        "name": "Dose", "version": 1, "open": true,
        "columns": [
            {"name": "id", "type": {"kind": "integer"}, "unique": true},
            {"name": "w", "type": {"kind": "double", "max": max}, "unit": "mg"},
        ],
        "rules": [{"id": "above", "invariant": {">": [{"val": ["w"]}, {"val": ["id"]}]}}],
    });
    snapshot([from_value(dose, &NoLookup).unwrap()])
}

/// A `t::Dose` of the doubles `w`, with the texts `note`, which a fact
/// describes and an own rule reads.
fn dose(docs: &Snapshot, w: &[f64]) -> OwnedTable {
    let mut meta = TableMetadata::builder(3);
    for text in [None, None, Some("A note")] {
        let facts = ColumnFacts {
            description: text.map(str::to_string),
            ..Default::default()
        };
        meta.push(None, facts);
    }
    let own = json!({"id": "noted", "invariant": {"!==": [{"val": ["note"]}, ""]}});
    let rules = vec![serde_json::from_value(own).unwrap()];
    let names = Arc::new(ColumnNames::from_iter(["id", "w", "note"]));
    let id: Vec<i32> = (1..=w.len() as i32).collect();
    let note = TextColumn::from_iter(w.iter().map(|_| Some("same")));
    let columns = vec![
        OwnedColumn::Integer(id.into()),
        OwnedColumn::Double(w.to_vec().into()),
        OwnedColumn::Character(note),
    ];
    let meta = Arc::new(meta.finish().with_rules(rules));
    made("t::Dose", docs, w.len(), names, columns, meta).unwrap()
}

/// Every kind of column reads back with its cells, its levels, its zone, and its
/// stored type, and writes the same bytes again; so does a table without rows.
#[test]
fn a_file_gives_the_table_that_it_holds() {
    let docs = snapshot([]);
    for rows in [0, 1, 50] {
        let x = every_kind(rows);
        let bytes = file(&x, &docs);
        let (y, notes) = read(bytes.clone(), None, &docs).unwrap();
        assert_eq!(notes, Notes::default());
        assert_eq!(y.rows(), rows);
        assert!(y.names().iter().eq(x.names().iter()));
        assert_eq!(y.metadata(), x.metadata());
        let every: Vec<u32> = (0..rows as u32).collect();
        for (a, b) in y.columns().iter().zip(x.columns()) {
            assert_cells(a, b, &every);
        }
        assert_eq!(file(&y, &docs), bytes);
    }
}

/// A column of texts that repeat keeps the codes of the file.
#[test]
fn repeated_texts_stay_codes() {
    let docs = types(100);
    let (x, _) = read(file(&dose(&docs, &[9.0; 8]), &docs), None, &docs).unwrap();
    let OwnedColumn::Character(note) = &x.columns()[2] else {
        panic!("a column of texts")
    };
    assert_eq!(note.codes(), Some(&[1; 8][..]));
}

/// A selection keeps the type where it holds the required columns, in declared
/// order, and is a raven otherwise; its notes state the rules left out and the
/// change of type, as a selection of the whole table does.
#[test]
fn some_columns_read_as_a_selection() {
    let docs = types(100);
    let x = dose(&docs, &[5.0, 6.0]);
    let typed = TypedTable::new(&x, &docs, &RSyntax).unwrap();
    for (asked, ty, names) in [
        (&["w", "id"][..], "t::Dose", &["id", "w"][..]),
        (&["note", "w"], "R8::Raven", &["note", "w"]),
        (&[], "R8::Raven", &[]),
    ] {
        let (y, notes) = read(file(&x, &docs), Some(asked), &docs).unwrap();
        let (z, selected) = typed.select(asked).unwrap();
        assert_eq!(y.type_name().unwrap().to_string(), ty);
        assert_eq!(y.names().iter().collect::<Vec<_>>(), names);
        assert_eq!((y.rows(), y.metadata()), (2, z.metadata()));
        assert_eq!(notes.type_changed.is_some(), ty == "R8::Raven");
        assert_eq!(
            notes.rules_dropped.is_some(),
            selected.rules_dropped.is_some()
        );
    }
    for asked in [&["gone"][..], &["w", "w"]] {
        let refused = read(file(&x, &docs), Some(asked), &docs).unwrap_err();
        assert!(matches!(refused, TableError::Index(_)), "{refused:?}");
    }
}

/// A table is of the registered type where it is declared as in the file, and of the
/// file's declaration otherwise, under which it is valid.
#[test]
fn another_declaration_is_the_files_own() {
    let docs = types(100);
    let bytes = file(&dose(&docs, &[50.0]), &docs);
    let (x, _) = read(bytes.clone(), None, &types(100)).unwrap();
    assert!(TypedTable::new(&x, &docs, &RSyntax).is_ok());
    // A maximum of 10 refuses the cell, and no type of the name is registered.
    let other = types(10);
    let (x, _) = read(bytes.clone(), None, &other).unwrap();
    let refused = TypedTable::new(&x, &other, &RSyntax).unwrap_err();
    assert!(matches!(refused, TableError::Other(_)), "{refused:?}");
    let none = snapshot([]);
    let (x, _) = read(bytes.clone(), None, &none).unwrap();
    assert_eq!(x.type_name().unwrap().to_string(), "t::Dose");
    assert!(TypedTable::new(&x, &none, &RSyntax).is_err());
    // A raven is of the registered declarations alone.
    let refused = read(bytes, Some(&["w"]), &Snapshot::default()).unwrap_err();
    assert!(matches!(&refused, TableError::Invalid(e) if e[0].code == "unknown_type"));
}

/// The cells, the unique columns, and the rules of the type and of the table are
/// checked, since a program that does not check may write a file.
#[test]
fn an_invalid_table_is_refused() {
    let docs = types(100);
    for (w, code) in [([5.0, 500.0], "above_max"), ([5.0, 1.0], "rule_violation")] {
        let refused = read(file(&dose(&docs, &w), &docs), None, &docs).unwrap_err();
        let TableError::Invalid(errors) = refused else {
            panic!("{refused:?}")
        };
        assert_eq!((errors[0].code, &*errors[0].path), (code, "/w/1"));
    }
}

/// A damaged file and a value of no table are refused.
#[test]
fn no_table_is_read_from_another_file() {
    let docs = types(100);
    let mut bytes = file(&dose(&docs, &[5.0, 6.0]), &docs);
    let end = bytes.len();
    let refused = read(bytes[..end - 1].to_vec(), None, &docs).unwrap_err();
    assert_eq!(refused.code().unwrap(), "r8d_truncated");
    // A byte of the first column, after the 16 of the head.
    bytes[16] ^= 1;
    let refused = read(bytes.clone(), None, &docs).unwrap_err();
    let TableError::File(e) = &refused else {
        panic!("{refused:?}")
    };
    assert_eq!(**e, R8dError::Checksum(Some("column `id`".into())));
    // The damaged column is not read.
    assert!(read(bytes, Some(&["w"]), &docs).is_ok());
}
