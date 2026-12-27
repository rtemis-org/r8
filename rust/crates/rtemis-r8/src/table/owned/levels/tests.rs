use std::sync::Arc;

use serde_json::json;

use super::super::ColumnNames;
use super::super::test_support::{made, snapshot};
use super::*;
use crate::access::ColumnFacts;
use crate::compiled::Snapshot;
use crate::ir::json::test_support::from_value;
use crate::metadata::TableMetadata;
use crate::problem::R8Syntax;
use crate::rules::NoLookup;

fn texts(x: &[Option<&str>]) -> OwnedColumn {
    OwnedColumn::Character(x.iter().copied().collect())
}

/// A raven of the column `arm`, with the facts `facts`, and a rule of its own that compares
/// it with `level`.
fn raven(facts: ColumnFacts, level: Option<&str>) -> Table {
    let mut meta = TableMetadata::builder(1);
    meta.push(None, facts);
    let rule = level.map(|l| {
        let of = json!({"id": "ARMS", "invariant": {"!==": [{"val": ["arm"]}, l]}});
        serde_json::from_value(of).unwrap()
    });
    let meta = meta.finish().with_rules(rule.into_iter().collect());
    let names = Arc::new(ColumnNames::from_iter(["arm"]));
    let arm = texts(&[Some("P"), None, Some("H"), Some("P")]);
    Table::new(4, names, vec![arm], Arc::new(meta)).unwrap()
}

fn levels(x: &Table) -> (Vec<&str>, &[i32]) {
    let OwnedColumn::Factor(f) = &x.columns()[0] else {
        panic!("a categorical column");
    };
    (f.levels().iter().map(|l| &**l).collect(), f.codes())
}

#[test]
fn a_column_keeps_its_facts_and_the_table_its_other_parts() {
    let facts = ColumnFacts {
        description: Some("The arm.".into()),
        sensitive: true,
        ..Default::default()
    };
    let settings = Settings::default();
    let x = raven(facts.clone(), None);
    let (y, notes) = x
        .set_levels("arm", Some(&["P", "H", "Q"]), &settings)
        .unwrap();
    assert!(notes.is_empty(), "{notes:?}");
    assert_eq!(levels(&y), (vec!["P", "H", "Q"], &[1, i32::MIN, 2, 1][..]));
    assert_eq!(y.metadata().facts(0), Some(&facts));
    let (z, notes) = y.set_levels("arm", Some(&["H", "P"]), &settings).unwrap();
    assert_eq!(levels(&z).1, [2, i32::MIN, 1, 2]);
    assert_eq!(notes.diagnostics(&R8Syntax)[0].code, "levels_removed");
    let (z, _) = z
        .rename_levels("arm", &["H"], &["high"], &settings)
        .unwrap();
    assert_eq!(levels(&z).0, ["high", "P"]);
    assert_eq!(z.metadata().facts(0), Some(&facts));
}

#[test]
fn an_ordered_column_stays_ordered() {
    let f = FactorColumn::new(vec![1, 2].into(), vec!["a".into(), "b".into()].into(), true);
    let names = Arc::new(ColumnNames::from_iter(["arm"]));
    let column = OwnedColumn::Factor(f.unwrap());
    let mut meta = TableMetadata::builder(1);
    meta.push(column.stored_type(), ColumnFacts::default());
    let x = Table::new(2, names, vec![column], Arc::new(meta.finish())).unwrap();
    let (y, _) = x
        .rename_levels("arm", &["a"], &["A"], &Settings::default())
        .unwrap();
    let OwnedColumn::Factor(f) = &y.columns()[0] else {
        panic!("a categorical column");
    };
    assert!(f.is_ordered());
}

/// A rule of the table that names a level reads the column as the call leaves it, so that a
/// rename of that level is refused.
#[test]
fn a_rule_that_names_a_renamed_level_refuses_the_call() {
    let settings = Settings::default();
    let (x, _) = raven(ColumnFacts::default(), Some("Q"))
        .set_levels("arm", Some(&["P", "H", "Q"]), &settings)
        .unwrap();
    let (y, _) = x
        .rename_levels("arm", &["H"], &["high"], &settings)
        .unwrap();
    assert_eq!(y.metadata().rules().len(), 1);
    let e = x
        .rename_levels("arm", &["Q"], &["other"], &settings)
        .map(|_| ())
        .unwrap_err();
    println!("{e:#}");
    assert_eq!(e.code(), "value_problems", "{e:#}");
}

/// The type `t::Trial`: `arm` of declared levels, and `site` of any.
fn trial() -> Snapshot {
    let def = json!({
        "name": "Trial", "version": 1,
        "columns": [
            {"name": "arm", "type": {"kind": "factor", "levels": ["P", "H"]}},
            {"name": "site", "type": {"kind": "factor_open"}},
        ],
    });
    snapshot([from_value(def, &NoLookup).unwrap()])
}

#[test]
fn a_declared_column_keeps_its_levels() {
    let docs = trial();
    let column = |levels: &[&str]| {
        let levels: Vec<Box<str>> = levels.iter().map(|l| (*l).into()).collect();
        OwnedColumn::Factor(FactorColumn::new(vec![1, 2].into(), levels.into(), false).unwrap())
    };
    let names = Arc::new(ColumnNames::from_iter(["arm", "site"]));
    let columns = vec![column(&["P", "H"]), column(&["n", "s"])];
    let meta = Arc::new(TableMetadata::empty(2));
    let x = made("t::Trial", &docs, 2, names, columns, meta).unwrap();
    let settings = Settings::default();
    let e = x
        .rename_levels("arm", &["P"], &["p"], &settings)
        .unwrap_err();
    assert_eq!(e.code(), "levels_declared");
    let (y, _) = x
        .rename_levels("site", &["n"], &["north"], &settings)
        .unwrap();
    assert_eq!(y.type_name(), x.type_name());
    let e = x.set_levels("sit", None, &settings).unwrap_err();
    assert_eq!(e.code(), "unknown_column");
}
