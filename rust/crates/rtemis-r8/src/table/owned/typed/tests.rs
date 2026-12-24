use std::sync::Arc;

use serde_json::json;

use super::super::test_support::{made, snapshot};
use super::super::{ColumnNames, OwnedColumn, TableError};
use super::*;
use crate::ir::json::test_support::from_value;
use crate::metadata::TableMetadata;
use crate::problem::RSyntax;
use crate::rules::NoLookup;

/// The type `t::Visits` with the column `id`, at most `max`, open where `open`.
fn visits(max: i32, open: bool) -> TableDef {
    let ty = json!({"kind": "integer", "max": max});
    let columns = [json!({"name": "id", "type": ty})];
    let def = json!({"name": "Visits", "version": 1, "open": open, "columns": columns});
    from_value(def, &NoLookup).unwrap()
}

/// A table of the type `ty` of `docs` with one cell of `id`.
fn table(ty: &str, docs: &Snapshot) -> OwnedTable {
    let names = Arc::new(ColumnNames::from_iter(["id"]));
    let columns = vec![OwnedColumn::Integer(vec![7].into())];
    made(
        ty,
        docs,
        1,
        names,
        columns,
        Arc::new(TableMetadata::empty(1)),
    )
    .unwrap()
}

#[test]
fn a_table_of_another_declaration_is_refused() {
    let docs = snapshot([visits(9, false)]);
    let x = table("t::Visits", &docs);
    let found = |docs: &Snapshot| TypedTable::new(&x, docs, &RSyntax).map(|_| ());
    assert!(found(&docs).is_ok());
    assert!(found(&snapshot([visits(9, false)])).is_ok());
    match found(&snapshot([visits(5, false)])) {
        Err(e @ TableError::Other(_)) => {
            assert_eq!(e.code().as_deref(), Some("declaration_changed"));
        }
        other => panic!("{other:?}"),
    }
}

/// `MadeUnder::other()` finds no difference for a type that the declarations do
/// not hold: the table is refused, and is not taken as one of the registered
/// declaration.
#[test]
fn a_table_of_a_type_that_is_not_registered_is_refused() {
    let x = table("t::Visits", &snapshot([visits(9, false)]));
    let none = snapshot([]);
    match TypedTable::new(&x, &none, &RSyntax) {
        Err(TableError::Invalid(e)) => {
            assert_eq!((e.len(), e[0].code, &*e[0].path), (1, "unknown_type", ""));
        }
        other => panic!("{other:?}"),
    }
}

/// A raven is found by its name alone, and nothing else is: a table without a
/// type is refused, whatever its columns.
#[test]
fn a_raven_alone_is_found_by_its_name() {
    let (docs, other) = (snapshot([visits(9, false)]), snapshot([]));
    let x = table("R8::Raven", &docs);
    let found = TypedTable::new(&x, &other, &RSyntax).unwrap();
    assert!(found.def().open && found.def().columns.is_empty());
    let none = Snapshot::default();
    let refused = TypedTable::new(&x, &none, &RSyntax).unwrap_err();
    assert!(matches!(refused, TableError::Invalid(e) if e[0].code == "unknown_type"));
    let (names, columns) = (x.names().clone(), x.columns().to_vec());
    let untyped = OwnedTable::new(1, names, columns, x.metadata().clone()).unwrap();
    let refused = TypedTable::new(&untyped, &docs, &RSyntax).unwrap_err();
    assert_eq!(refused.parts(), "the table names no type");
}

/// The results of a table made under a closed declaration name the registered
/// one, which is open.
#[test]
fn a_result_is_of_the_registered_declaration() {
    let x = table("t::Visits", &snapshot([visits(9, false)]));
    let open = snapshot([visits(9, true)]);
    let typed = TypedTable::new(&x, &open, &RSyntax).unwrap();
    let y = typed.with_rows(1, x.columns().to_vec());
    let made = open.made_under(x.type_name().unwrap()).unwrap();
    assert!(matches!(y.of(), Some(Of::Declared(m)) if Arc::ptr_eq(m, made)));
    assert!(matches!(x.of(), Some(Of::Declared(m)) if !Arc::ptr_eq(m, made)));
}
