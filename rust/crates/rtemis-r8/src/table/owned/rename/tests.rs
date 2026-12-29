use std::sync::Arc;

use serde_json::json;

use super::super::test_support::{made, snapshot};
use super::super::{ColumnNames, OwnedColumn};
use super::*;
use crate::access::ColumnFacts;
use crate::compiled::Snapshot;
use crate::ir::json::test_support::from_value;
use crate::metadata::TableMetadata;
use crate::problem::R8Syntax;
use crate::rules::NoLookup;

fn integers(x: &[i32]) -> OwnedColumn {
    OwnedColumn::Integer(x.to_vec().into())
}

/// The type `t::Doses`, open: an optional double `w`, at least 0, below the
/// integers `n`.
fn doses() -> Snapshot {
    let def = json!({
        "name": "Doses", "version": 1, "open": true,
        "columns": [
            {"name": "w", "type": {"kind": "double", "min": 0}, "required": false},
            {"name": "n", "type": {"kind": "integer"}},
        ],
        "rules": [
            {"id": "one", "invariant": {">": [{"val": ["n"]}, 0]}},
            {"id": "below", "invariant": {"<": [{"val": ["w"]}, {"val": ["n"]}]}},
        ],
    });
    snapshot([from_value(def, &NoLookup).unwrap()])
}

/// A table of `t::Doses` of the columns `n` and `m`, whose cells are `m`, with the
/// own rule `m < 100`.
fn table(docs: &Snapshot, m: OwnedColumn) -> Table {
    let rule = serde_json::from_value(json!({"invariant": {"<": [{"val": ["m"]}, 100]}}));
    let meta = TableMetadata::empty(2).with_rules(vec![rule.unwrap()]);
    let names = Arc::new(ColumnNames::from_iter(["n", "m"]));
    let columns = vec![integers(&[5, 6]), m];
    made("t::Doses", docs, 2, names, columns, Arc::new(meta)).unwrap()
}

/// A column that takes no declared name is shared, and the table's own rule reads
/// it by its new name.
#[test]
fn a_rename_shares_the_columns() {
    let docs = doses();
    let x = table(&docs, integers(&[1, 2]));
    let (y, notes) = x.rename(&["m"], &["k"], &Settings::default()).unwrap();
    assert_eq!(notes, Notes::default());
    assert_eq!(y.names().iter().collect::<Vec<_>>(), ["n", "k"]);
    let start = |x: &Table| x.columns()[1].i32_slice().unwrap().as_ptr();
    assert_eq!(start(&x), start(&y));
    assert_eq!(y.type_name(), x.type_name());
    let rule = &y.metadata().rules()[0];
    assert_eq!(crate::rules::rule_reads(rule), ["k"]);
}

/// A column that takes a declared name leads, stored as declared, with the
/// validator's change; missing logicals are missing cells, without a change.
#[test]
fn a_column_that_takes_a_declared_name_is_stored_as_declared() {
    let docs = doses();
    let x = table(&docs, integers(&[1, 2]));
    let (y, notes) = x.rename(&["m"], &["w"], &Settings::default()).unwrap();
    assert_eq!(y.names().iter().collect::<Vec<_>>(), ["w", "n"]);
    let w = OwnedColumn::Double(vec![1.0, 2.0].into());
    assert_eq!(y.columns(), [w, integers(&[5, 6])]);
    let changes = notes.changes.iter().map(|c| (c.code, &*c.path));
    assert_eq!(changes.collect::<Vec<_>>(), [("stored_as_double", "/w")]);
}

/// Each problem of a column that takes a declared name, a rule's at its place among
/// the rules of the type.
#[test]
fn a_column_that_takes_a_declared_name_is_checked() {
    let docs = doses();
    let problems = |m: &[i32]| {
        let x = table(&docs, integers(m));
        match x
            .rename(&["m"], &["w"], &Settings::default())
            .map_err(TableError::from)
        {
            Err(TableError::Invalid(e)) => e
                .into_iter()
                .map(|e| (e.code, e.path, e.rule_index))
                .collect::<Vec<_>>(),
            other => panic!("{other:?}"),
        }
    };
    let below = |i: usize| ("below_min", format!("/w/{i}"), None);
    assert_eq!(problems(&[1, -2]), [below(1)]);
    let violated = problems(&[1, 7]);
    assert_eq!(violated.len(), 1);
    assert_eq!((violated[0].0, violated[0].2), ("rule_violation", Some(1)));
}

#[test]
fn what_a_rename_refuses() {
    let docs = doses();
    let x = table(&docs, integers(&[1, 2]));
    let code = |from: &[&str], to: &[&str]| {
        let refused = x.rename(from, to, &Settings::default()).unwrap_err();
        refused.code().to_string()
    };
    assert_eq!(code(&["z"], &["k"]), "unknown_column");
    assert_eq!(code(&["m", "m"], &["k", "l"]), "index_repeated");
    assert_eq!(code(&["m"], &["k", "l"]), "rename_count");
    assert_eq!(code(&["m"], &["n"]), "column_exists");
    assert_eq!(code(&["n"], &["k"]), "rename_declared");
}

/// The notes state the bound and the description of a column that the declaration of
/// its new name replaces, and none of a column that takes no declared name.
#[test]
fn what_the_declaration_of_a_new_name_replaces() {
    let docs = doses();
    let x = table(&docs, OwnedColumn::Double(vec![1.0, 2.0].into()));
    let mut meta = TableMetadata::builder(2);
    meta.push(None, ColumnFacts::default());
    let ty = json!({"kind": "double", "min": 0, "max": 9});
    let facts = ColumnFacts {
        description: Some("The dose".into()),
        ..ColumnFacts::default()
    };
    meta.push(serde_json::from_value(ty).ok(), facts);
    let names = Arc::new(x.names().iter().collect::<ColumnNames>());
    let meta = Arc::new(meta.finish());
    let x = made("t::Doses", &docs, 2, names, x.columns().to_vec(), meta).unwrap();
    let renamed = |to: &str| x.rename(&["m"], &[to], &Settings::default()).unwrap().1;
    assert_eq!(renamed("k"), Notes::default());
    let text = renamed("w").replaced.unwrap().record(&R8Syntax).unwrap();
    let text = text.render(&R8Syntax);
    assert!(
        text.contains("`w`: the type double(min = 0.0, max = 9.0) becomes double(min = 0.0)"),
        "{text}"
    );
    assert!(
        text.contains("the description \"The dose\" is removed"),
        "{text}"
    );
}
