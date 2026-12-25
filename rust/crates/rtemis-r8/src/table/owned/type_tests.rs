//! The tables of a type that is declared again.

use std::sync::Arc;

use super::{ColumnNames, OwnedColumn, OwnedTable, Settings, TableError};
use crate::ir::json::test_support::from_value;
use crate::ir::{TableDef, TypeDef};
use crate::metadata::TableMetadata;
use crate::name::{Name, QualifiedName};
use crate::problem::RSyntax;
use crate::registry::Registry;
use crate::rules::NoLookup;
use crate::table_type::TableType;
use crate::update::OtherDeclaration;
use serde_json::{Value, json};

const LOW: &str = r#"{"invariant": {">=": [{"val": ["dose"]}, 0]}}"#;
const HIGH: &str = r#"{"invariant": {"<=": [{"val": ["dose"]}, 9]}}"#;

/// The type `Visits` with the column `dose` of the facts `facts`, over one of a
/// double in `mg`, and the `rules`.
fn visits(facts: Value, open: bool, rules: &[&str]) -> TypeDef {
    let mut dose = json!({"name": "dose", "type": {"kind": "double"}, "unit": "mg"});
    for (k, v) in facts.as_object().unwrap() {
        dose[k] = v.clone();
    }
    let rules: Vec<Value> = rules
        .iter()
        .map(|r| serde_json::from_str(r).unwrap())
        .collect();
    let def =
        json!({"name": "Visits", "version": 1, "open": open, "columns": [dose], "rules": rules});
    from_value::<TableDef>(def, &NoLookup).unwrap().into()
}

fn declare(registry: &Registry, def: TypeDef) {
    let made = registry.declare_type(&Name::new("t").unwrap(), def);
    assert_eq!(made.unwrap().problems, []);
}

/// A registry that holds the type `def`.
fn registered(def: TypeDef) -> Registry {
    let registry = Registry::new();
    declare(&registry, def);
    registry
}

fn name() -> QualifiedName {
    QualifiedName::parse("t::Visits").unwrap()
}

/// A table of one row of the type `t::Visits` of `registry`.
fn table(registry: &Registry) -> OwnedTable {
    let names = Arc::new(ColumnNames::from_iter(["dose"]));
    let columns = vec![OwnedColumn::Double(vec![7.0].into())];
    let raven = OwnedTable::new(1, names, columns, Arc::new(TableMetadata::empty(1))).unwrap();
    let to = registry.table_type(&name()).unwrap();
    // The conversion states no unit of the column, which has none.
    raven.convert(&to, &Settings::default()).unwrap().0
}

fn def_of(x: &TableType) -> *const TableDef {
    x.def()
}

/// The declaration of another type copies the declarations and no definition, so a
/// table's own is still the registered one by its address.
#[test]
fn a_definition_is_shared_across_other_declarations() {
    let registry = registered(visits(json!({}), false, &[LOW]));
    let x = table(&registry);
    let held = registry.snapshot();
    let mut other = visits(json!({}), true, &[]);
    if let TypeDef::Table(t) = &mut other {
        Arc::make_mut(t).name = Name::new("Other").unwrap();
    }
    declare(&registry, other);
    let now = registry.snapshot();
    assert!(!Arc::ptr_eq(&held, &now));
    let own = def_of(x.table_type());
    assert_eq!(own, def_of(&now.table_type(&name()).unwrap()));
    assert_eq!(
        own,
        def_of(x.with_registered_type(&now).unwrap().table_type())
    );
}

/// A table keeps its definition where the registered one is equal, and where the
/// type is not registered; a raven is of its one type.
#[test]
fn a_table_of_an_equal_or_no_other_definition_is_unchanged() {
    let own = || visits(json!({}), false, &[LOW]);
    let x = table(&registered(own()));
    for docs in [registered(own()), Registry::new()] {
        let y = x.with_registered_type(&docs.snapshot()).unwrap();
        assert_eq!(def_of(y.table_type()), def_of(x.table_type()));
    }
    let names = Arc::new(ColumnNames::from_iter([""; 0]));
    let raven = OwnedTable::new(2, names, Vec::new(), Arc::new(TableMetadata::empty(0))).unwrap();
    let y = raven.with_registered_type(&Registry::new().snapshot());
    assert!(y.unwrap().table_type().is_raven() && !x.table_type().is_raven());
}

/// A difference that a value does not hold gives the registered definition: a
/// column marked `sensitive`, rules in another order, and a type opened.
#[test]
fn a_table_takes_a_definition_that_changes_no_value() {
    let x = table(&registered(visits(json!({}), false, &[LOW, HIGH])));
    for now in [
        visits(json!({"sensitive": true}), false, &[LOW, HIGH]),
        visits(json!({}), false, &[HIGH, LOW]),
        visits(json!({}), true, &[LOW, HIGH]),
    ] {
        let docs = registered(now.clone());
        let y = x.with_registered_type(&docs.snapshot()).unwrap();
        assert_eq!(TypeDef::from(y.table_type().def().clone()), now);
        assert_ne!(y.table_type().hash(), x.table_type().hash());
    }
}

/// The codes of what differs where the table `x` meets `now`.
fn differs(x: &OwnedTable, now: &Registry) -> OtherDeclaration {
    match x.with_registered_type(&now.snapshot()) {
        Err(e @ TableError::Other(_)) => {
            assert_eq!(e.code().as_deref(), Some("declaration_changed"));
            let TableError::Other(e) = e else {
                unreachable!()
            };
            e.difference(&RSyntax)
        }
        other => panic!("{other:?}"),
    }
}

#[test]
fn a_table_of_another_definition_is_refused_with_what_differs() {
    let codes = |d: &OtherDeclaration| d.changes.iter().map(|c| c.code).collect::<Vec<_>>();
    let x = table(&registered(visits(json!({}), false, &[LOW, HIGH])));
    let grams = registered(visits(json!({"unit": "g"}), false, &[LOW]));
    let found = differs(&x, &grams);
    assert_eq!(codes(&found), ["unit_changed", "rules_changed"]);
    assert!(!found.keeps_meaning());
    // Open for the table, and closed where it is registered.
    let open = table(&registered(visits(json!({}), true, &[])));
    let found = differs(&open, &registered(visits(json!({}), false, &[])));
    assert_eq!(codes(&found), ["constraint_changed"]);
    assert!(found.keeps_meaning());
    let other = json!({"name": "Visits", "version": 1, "fields": []});
    let of_struct: crate::ir::StructDef = from_value(other, &NoLookup).unwrap();
    let found = differs(&x, &registered(TypeDef::Struct(of_struct)));
    assert_eq!(codes(&found), ["type_changed"]);
}

/// A table computes, prints its type, and refuses a value under its own definition,
/// whatever is registered.
#[test]
fn an_operation_reads_the_definition_of_the_table() {
    let registry = registered(visits(json!({}), false, &[LOW]));
    let x = table(&registry);
    declare(&registry, visits(json!({"unit": "g"}), false, &[]));
    let minus = OwnedColumn::Double(vec![-1.0].into());
    match x.write_cells(&[0], &[("dose", &minus)], &Settings::default()) {
        Err(TableError::Invalid(e)) => assert_eq!(e[0].code, "rule_violation"),
        other => panic!("{other:?}"),
    }
    let made = x.sort(&["dose"], &[], &Default::default()).unwrap().0;
    assert_eq!(def_of(made.table_type()), def_of(x.table_type()));
}

/// Two tables of one type name are held to one definition, also where only what
/// is shown differs: the result would show the cells of a `sensitive` column.
#[test]
fn two_tables_of_two_definitions_of_a_type_are_refused() {
    let x = table(&registered(visits(json!({}), false, &[])));
    let hidden = registered(visits(json!({"sensitive": true}), false, &[]));
    let y = table(&hidden);
    let settings = Default::default();
    let refused = [
        OwnedTable::bind(&[&x, &y], &settings, &RSyntax).map(|_| ()),
        x.convert(y.table_type(), &Settings::default()).map(|_| ()),
    ];
    for r in refused {
        match r {
            Err(TableError::Other(e)) => {
                assert_eq!(e.difference(&RSyntax).changes[0].code, "field_changed");
            }
            other => panic!("{other:?}"),
        }
    }
    let x = x.with_registered_type(&hidden.snapshot()).unwrap();
    assert!(OwnedTable::bind(&[&x, &y], &settings, &RSyntax).is_ok());
}
