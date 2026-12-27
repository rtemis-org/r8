use std::io::Cursor;

use serde_json::json;

use super::super::test_support::{assert_cells, every_kind, made, snapshot};
use super::super::{Settings, Table, TextColumn};
use super::*;
use crate::access::ColumnFacts;
use crate::ir::json::test_support::from_value;
use crate::metadata::TableMetadata;
use crate::r8d::{Described, R8dError, describe, write};
use crate::rules::NoLookup;

type Read = Result<(Table, Notes), Error>;

/// The file of `x`, of its type in `docs`.
fn file(x: &Table, docs: &Snapshot) -> Vec<u8> {
    let q = x.type_name();
    write(Vec::new(), OwnedView::new(x), q, docs).unwrap()
}

fn read(bytes: Vec<u8>, columns: Option<&[&str]>, docs: &Snapshot) -> Read {
    Table::from_file(&mut Reader::open(Cursor::new(bytes))?, columns, docs)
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
fn dose(docs: &Snapshot, w: &[f64]) -> Table {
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
    for (asked, ty, names) in [
        (&["w", "id"][..], "t::Dose", &["id", "w"][..]),
        (&["note", "w"], "R8::Raven", &["note", "w"]),
        (&[], "R8::Raven", &[]),
    ] {
        let (y, notes) = read(file(&x, &docs), Some(asked), &docs).unwrap();
        let (z, selected) = x.select(asked, &Settings::default()).unwrap();
        assert_eq!(y.type_name().to_string(), ty);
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
        assert!(matches!(refused.why(), TableError::Index(_)), "{refused:?}");
    }
}

/// A table is of the registered type where it is declared as in the file, and of the
/// file's declaration otherwise, under which it is valid.
#[test]
fn another_declaration_is_the_files_own() {
    let docs = types(100);
    let bytes = file(&dose(&docs, &[50.0]), &docs);
    let (x, _) = read(bytes.clone(), None, &types(100)).unwrap();
    let registered = docs.table_type(x.type_name()).unwrap();
    assert_eq!(x.table_type().hash(), registered.hash());
    // A maximum of 10 refuses the cell.
    let other = types(10);
    let (x, _) = read(bytes.clone(), None, &other).unwrap();
    let refused = x.with_registered_type(&other).unwrap_err();
    assert!(matches!(refused.why(), TableError::Other(_)), "{refused:?}");
    // The table of a type that is not registered is used under the file's own.
    let none = snapshot([]);
    let (x, _) = read(bytes.clone(), None, &none).unwrap();
    assert_eq!(x.type_name().to_string(), "t::Dose");
    let y = x.with_registered_type(&none).unwrap();
    assert_eq!(
        y.select(&["id", "w"], &Settings::default())
            .unwrap()
            .0
            .type_name(),
        x.type_name()
    );
    let (y, _) = read(bytes, Some(&["w"]), &Snapshot::default()).unwrap();
    assert!(y.table_type().is_raven());
}

/// The cells, the unique columns, and the rules of the type and of the table are
/// checked, since a program that does not check may write a file.
#[test]
fn an_invalid_table_is_refused() {
    let docs = types(100);
    for (w, code) in [([5.0, 500.0], "above_max"), ([5.0, 1.0], "rule_violation")] {
        let refused = read(file(&dose(&docs, &w), &docs), None, &docs).unwrap_err();
        let TableError::Invalid(errors) = refused.why() else {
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
    assert_eq!(refused.code(), "r8d_truncated");
    // A byte of the first column, after the 16 of the head.
    bytes[16] ^= 1;
    let refused = read(bytes.clone(), None, &docs).unwrap_err();
    let TableError::File(e) = refused.why() else {
        panic!("{refused:?}")
    };
    assert_eq!(**e, R8dError::Checksum(Some("column `id`".into())));
    // The damaged column is not read.
    assert!(read(bytes, Some(&["w"]), &docs).is_ok());
}

/// The descriptor of `x`, of its type in `docs`.
fn descriptor(x: &Table, docs: &Snapshot) -> Descriptor {
    let made = describe(OwnedView::new(x), x.type_name(), docs, 1);
    let Described { descriptor, .. } = made.unwrap();
    descriptor
}

/// The table that `d` describes, of the cells and the names of `x`.
fn of_cells(d: &Descriptor, x: &Table, docs: &Snapshot) -> Read {
    let names: Vec<&str> = x.names().iter().collect();
    let columns = x.columns().to_vec();
    Table::from_descriptor(
        d,
        &names,
        DescribedPart::default(),
        x.rows(),
        columns,
        docs,
        &Settings::default(),
    )
}

/// The cells with the descriptor of a table give the table, with its type, its
/// facts, and its rules.
#[test]
fn a_descriptor_gives_the_table_that_it_describes() {
    let docs = types(100);
    for x in [every_kind(0), every_kind(50), dose(&docs, &[5.0, 6.0])] {
        let (y, notes) = of_cells(&descriptor(&x, &docs), &x, &docs).unwrap();
        assert_eq!(notes, Notes::default());
        assert_eq!((y.type_name(), y.metadata()), (x.type_name(), x.metadata()));
        assert_eq!(file(&y, &docs), file(&x, &docs));
    }
    // Without a registered type, the descriptor's own.
    let x = dose(&docs, &[5.0]);
    let (y, _) = of_cells(&descriptor(&x, &docs), &x, &Snapshot::default()).unwrap();
    assert_eq!(y.table_type().hash(), x.table_type().hash());
}

/// Other cells, another number of rows, and other names than those described are
/// refused, and so is a described table that is not valid.
#[test]
fn a_descriptor_refuses_other_cells() {
    let docs = types(100);
    let d = descriptor(&dose(&docs, &[5.0, 6.0]), &docs);
    for (x, code) in [
        (dose(&docs, &[5.0, 7.0]), "descriptor_cells"),
        (dose(&docs, &[5.0]), "descriptor_rows"),
        (every_kind(2), "descriptor_columns"),
    ] {
        assert_eq!(of_cells(&d, &x, &docs).unwrap_err().code(), code);
    }
    let x = dose(&docs, &[5.0, 500.0]);
    let refused = of_cells(&descriptor(&x, &docs), &x, &docs).unwrap_err();
    assert!(
        matches!(refused.why(), TableError::Invalid(_)),
        "{refused:?}"
    );
}

/// The table without its rows has the type, the names, the kinds, and the facts that a
/// read gives, for every column and for those that a call asks for.
#[test]
fn a_table_without_rows_has_the_columns_of_the_read() {
    let docs = types(5);
    let kinds = every_kind(8);
    for (x, docs, asked) in [
        (
            &dose(&docs, &[1.5, 2.5]),
            &docs,
            vec![None, Some(vec!["note", "w"])],
        ),
        (&kinds, &snapshot([]), vec![None]),
    ] {
        let bytes = file(x, docs);
        for asked in asked {
            let (made, _) = read(bytes.clone(), asked.as_deref(), docs).unwrap();
            let reader = Reader::open(Cursor::new(bytes.clone())).unwrap();
            let bare = Table::without_rows(reader.contents(), asked.as_deref(), docs).unwrap();
            assert_eq!((bare.rows(), bare.type_name()), (0, made.type_name()));
            assert!(bare.names().iter().eq(made.names().iter()));
            let kinds =
                |t: &Table| -> Vec<_> { t.columns().iter().map(OwnedColumn::kind).collect() };
            assert_eq!(kinds(&bare), kinds(&made));
            assert_eq!(bare.metadata(), made.metadata());
        }
        let reader = Reader::open(Cursor::new(bytes)).unwrap();
        let refused = Table::without_rows(reader.contents(), Some(&["no"]), docs).unwrap_err();
        assert_eq!(refused.code(), "unknown_column");
    }
}
