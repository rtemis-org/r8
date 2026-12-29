use std::sync::Arc;

use serde_json::json;

use super::super::test_support::{made, snapshot};
use super::super::{ColumnNames, DateTimeColumn, FactorColumn, OwnedColumn};
use super::*;
use crate::access::ColumnFacts;
use crate::compiled::Snapshot;
use crate::ir::json::test_support::from_value;
use crate::metadata::TableMetadata;
use crate::rules::NoLookup;

fn integers(x: &[i32]) -> OwnedColumn {
    OwnedColumn::Integer(x.to_vec().into())
}

/// The types `t::Open`, of the integers `id` and the doubles `w` in "mg", `w`
/// below 10 and above `id`, and `t::Closed`, of `id` alone.
fn types() -> Snapshot {
    let id = json!({"name": "id", "type": {"kind": "integer"}});
    let w = json!({"name": "w", "type": {"kind": "double", "max": 10}, "unit": "mg"});
    let open = json!({
        "name": "Open", "version": 1, "open": true, "columns": [id, w],
        "rules": [
            {"id": "one", "invariant": {">": [{"val": ["id"]}, 0]}},
            {"id": "above", "invariant": {">": [{"val": ["w"]}, {"val": ["id"]}]}},
        ],
    });
    let closed = json!({"name": "Closed", "version": 1, "columns": [id]});
    snapshot([open, closed].map(|d| from_value(d, &NoLookup).unwrap()))
}

/// A raven of the integers `note`, `w` in the unit `unit`, and `id`, with an own
/// rule that reads `note` and one that reads a column that it lacks.
fn raven(docs: &Snapshot, w: &[i32], unit: Option<&str>) -> Table {
    let mut meta = TableMetadata::builder(3);
    for unit in [None, unit, None] {
        let unit = unit.map(str::to_string);
        let facts = ColumnFacts {
            unit,
            ..Default::default()
        };
        meta.push(None, facts);
    }
    let rule = |c: &str| serde_json::from_value(json!({"invariant": {">": [{"val": [c]}, 0]}}));
    let rules = ["note", "gone"].map(|c| rule(c).unwrap()).to_vec();
    let names = Arc::new(ColumnNames::from_iter(["note", "w", "id"]));
    let columns = vec![integers(&[7, 8]), integers(w), integers(&[1, 2])];
    let meta = Arc::new(meta.finish().with_rules(rules));
    made("R8::Raven", docs, 2, names, columns, meta).unwrap()
}

/// The type `name` of [`types()`].
fn to(name: &str) -> TableType {
    let name = crate::name::QualifiedName::parse(name).unwrap();
    types().table_type(&name).unwrap()
}

/// The declared columns lead, `w` is stored as doubles, the others are shared, and
/// the notes state the change and the rule that the table leaves out.
#[test]
fn a_conversion_checks_and_stores_the_declared_columns() {
    let docs = types();
    let x = raven(&docs, &[3, 4], None);
    let (y, notes) = x
        .convert(
            &to("t::Open"),
            &ConvertOptions::default(),
            &Settings::default(),
        )
        .unwrap();
    assert_eq!(y.names().iter().collect::<Vec<_>>(), ["id", "w", "note"]);
    let w = OwnedColumn::Double(vec![3.0, 4.0].into());
    assert_eq!(y.columns(), [integers(&[1, 2]), w, integers(&[7, 8])]);
    let start = |x: &Table, i: usize| x.columns()[i].i32_slice().unwrap().as_ptr();
    assert_eq!((start(&x, 0), start(&x, 2)), (start(&y, 2), start(&y, 0)));
    let changes = notes.changes.iter().map(|c| (c.code, &*c.path));
    assert_eq!(changes.collect::<Vec<_>>(), [("stored_as_double", "/w")]);
    assert_eq!(notes.rules_dropped.unwrap().rules.len(), 1);
    assert_eq!(y.metadata().rules().len(), 1);
    // A value of the type converts to it without a check.
    let (z, notes) = y
        .convert(
            &to("t::Open"),
            &ConvertOptions::default(),
            &Settings::default(),
        )
        .unwrap();
    assert_eq!((z.columns(), notes), (y.columns(), Notes::default()));
}

#[test]
fn what_a_conversion_refuses() {
    let docs = types();
    let refused = |w: &[i32], unit: Option<&str>, name: &str| {
        let x = raven(&docs, w, unit);
        x.convert(&to(name), &ConvertOptions::default(), &Settings::default())
            .unwrap_err()
    };
    let problems = |e: Error| match e.into() {
        TableError::Invalid(e) => e
            .into_iter()
            .map(|e| (e.code, e.path, e.rule_index))
            .collect::<Vec<_>>(),
        other => panic!("{other:?}"),
    };
    let above = refused(&[3, 40], None, "t::Open");
    assert_eq!(problems(above), [("above_max", "/w/1".to_string(), None)]);
    let violated = problems(refused(&[3, 2], None, "t::Open"));
    assert_eq!(violated.len(), 1);
    assert_eq!((violated[0].0, violated[0].2), ("rule_violation", Some(1)));
    let unit = refused(&[3, 4], Some("g"), "t::Open");
    assert_eq!(unit.code(), "unit_differs");
    // A closed type lists each column that it does not admit.
    let columns = problems(refused(&[3, 4], None, "t::Closed"));
    assert!(columns.len() == 2, "{columns:?}");
}

/// The type `t::Graded` of the ordered factor `g` with the levels lo, mid, and hi,
/// none of them lo, and the date-times `at` in Tokyo.
fn graded() -> TableType {
    let g = json!({"name": "g", "type": {
        "kind": "factor", "levels": ["lo", "mid", "hi"], "ordered": true, "allow_missing": true
    }});
    let at = json!({"name": "at", "type": {"kind": "posixct", "zone": "Asia/Tokyo"}});
    let rule = json!({"id": "above", "invariant": {"!==": [{"val": ["g"]}, "lo"]}});
    let def = json!({"name": "Graded", "version": 1, "columns": [g, at], "rules": [rule]});
    let docs = snapshot([from_value(def, &NoLookup).unwrap()]);
    let name = crate::name::QualifiedName::parse("t::Graded").unwrap();
    docs.table_type(&name).unwrap()
}

/// A raven of an ordered factor of the levels `levels` with the cells `codes`, and
/// of date-times in the zone `zone`.
fn grades(levels: &[&str], codes: &[i32], zone: Option<&str>) -> Table {
    let types = [
        json!({"kind": "factor", "levels": levels, "ordered": true, "allow_missing": true}),
        json!({"kind": "posixct", "zone": zone}),
    ];
    let mut meta = TableMetadata::builder(2);
    for ty in types {
        let ty = serde_json::from_value(ty).unwrap();
        meta.push(Some(ty), ColumnFacts::default());
    }
    let levels = levels.iter().map(|&l| l.into()).collect();
    let g = FactorColumn::new(codes.to_vec().into(), levels, true).unwrap();
    let micros: Vec<i64> = (0..codes.len() as i64).collect();
    let at = DateTimeColumn::new(micros.into(), zone.map(Arc::from)).unwrap();
    let columns = vec![OwnedColumn::Factor(g), OwnedColumn::DateTime(at)];
    let names = Arc::new(ColumnNames::from_iter(["g", "at"]));
    Table::new(codes.len(), names, columns, Arc::new(meta.finish())).unwrap()
}

/// Levels in another order and another zone are each refused without their option;
/// with it, every cell keeps its label and its instant, a rule reads the labels, and
/// a note states each change.
#[test]
fn the_options_admit_another_order_of_levels_and_another_zone() {
    let (to, settings) = (graded(), Settings::default());
    let both = ConvertOptions::default()
        .with_reorder_levels(true)
        .with_convert_zones(true);
    for zone in [None, Some("UTC")] {
        let x = grades(&["hi", "lo", "mid"], &[1, 3, i32::MIN], zone);
        let why = x.convert(&to, &ConvertOptions::default(), &settings);
        let TableError::Invalid(why) = why.unwrap_err().into() else {
            panic!("another refusal");
        };
        let codes: Vec<_> = why.iter().map(|e| e.code).collect();
        assert_eq!(codes, ["levels_order", "zone_mismatch"]);
        let (y, notes) = x.convert(&to, &both, &settings).unwrap();
        let codes: Vec<_> = notes.changes.iter().map(|c| c.code).collect();
        assert_eq!(codes, ["levels_reordered", "zone_converted"]);
        let [OwnedColumn::Factor(g), OwnedColumn::DateTime(at)] = y.columns() else {
            panic!("other columns");
        };
        assert_eq!(g.codes()[..], [3, 2, i32::MIN]);
        assert_eq!(
            g.levels().iter().map(|l| &**l).collect::<Vec<_>>(),
            ["lo", "mid", "hi"]
        );
        assert_eq!(
            (at.zone(), &at.cells()[..]),
            (Some("Asia/Tokyo"), &[0, 1, 2][..])
        );
    }
    // "lo" is the last level given and the first declared.
    let low = grades(&["mid", "hi", "lo"], &[3], Some("Asia/Tokyo"));
    let why = low.convert(&to, &both, &settings).unwrap_err();
    let TableError::Invalid(why) = why.into() else {
        panic!("another refusal");
    };
    assert_eq!(why[0].code, "rule_violation");
}
