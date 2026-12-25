use std::sync::Arc;

use serde_json::{Value, json};

use super::super::test_support::snapshot;
use super::super::{ColumnNames, ConvertOptions, DateTimeColumn, FactorColumn, OwnedColumn};
use super::*;
use crate::access::ColumnFacts;
use crate::ir::json::test_support::from_value;
use crate::metadata::TableMetadata;
use crate::name::QualifiedName;
use crate::problem::RSyntax;
use crate::rules::NoLookup;

/// The table type `t::<name>` of `columns`, open, with the rules `rules`.
fn declared(name: &str, columns: Value, rules: Value) -> TableType {
    let def = json!({
        "name": name, "version": 1, "open": true, "columns": columns, "rules": rules
    });
    let docs = snapshot([from_value(def, &NoLookup).unwrap()]);
    let name = QualifiedName::parse(&format!("t::{name}")).unwrap();
    docs.table_type(&name).unwrap()
}

/// The declaration of the factor `arm` with the levels `levels`.
fn arm(levels: &[&str]) -> Value {
    json!({"name": "arm", "type": {"kind": "factor", "levels": levels}})
}

/// The declaration of the double `dose` in the unit `unit`, at most `max`.
fn dose(unit: &str, max: f64) -> Value {
    json!({"name": "dose", "type": {"kind": "double", "max": max}, "unit": unit})
}

/// The declaration of the integer `week`, which a value may lack, in the unit `unit`.
fn week(unit: &str) -> Value {
    json!({
        "name": "week", "type": {"kind": "integer"}, "unit": unit, "required": false
    })
}

/// A table of `t::Visits` of the levels lo and hi, of doses of at most 10 mg, and of
/// the undeclared doubles `week` in weeks.
fn visits() -> Table {
    let of = declared(
        "Visits",
        json!([arm(&["lo", "hi"]), dose("mg", 10.0)]),
        json!([]),
    );
    let mut meta = TableMetadata::builder(3);
    let levels: Arc<[Box<str>]> = ["lo", "hi"].map(Box::from).into();
    let factor = json!({"kind": "factor", "levels": ["lo", "hi"]});
    meta.push(
        Some(serde_json::from_value(factor).unwrap()),
        ColumnFacts::default(),
    );
    meta.push(None, ColumnFacts::default());
    let unit = Some("wk".to_string());
    meta.push(
        None,
        ColumnFacts {
            unit,
            ..Default::default()
        },
    );
    let columns = vec![
        OwnedColumn::Factor(FactorColumn::new(vec![2, 1, 2].into(), levels, false).unwrap()),
        OwnedColumn::Double(vec![1.0, 2.0, 9.0].into()),
        OwnedColumn::Double(vec![4.0, 5.0, 6.0].into()),
    ];
    let names = Arc::new(ColumnNames::from_iter(["arm", "dose", "week"]));
    let x = Table::new(3, names, columns, Arc::new(meta.finish())).unwrap();
    x.convert(&of, &ConvertOptions::default(), &Settings::default())
        .unwrap()
        .0
}

fn refused(to: &TableType) -> Error {
    visits().update(to, &Settings::default()).unwrap_err()
}

/// The declaration in another order, with a level between the two and a column that
/// the table held undeclared: the cells keep their labels, the column takes the
/// declared storage, and the notes hold each difference and the change of storage.
#[test]
fn an_update_stores_the_columns_as_the_new_declaration_states() {
    let columns = json!([dose("mg", 20.0), arm(&["lo", "mid", "hi"]), week("wk")]);
    let to = declared("Visits", columns, json!([]));
    let (y, notes) = visits().update(&to, &Settings::default()).unwrap();
    assert_eq!(
        y.names().iter().collect::<Vec<_>>(),
        ["dose", "arm", "week"]
    );
    let [_, OwnedColumn::Factor(arm), OwnedColumn::Integer(week)] = y.columns() else {
        panic!("other columns: {:?}", y.columns());
    };
    assert_eq!((&arm.codes()[..], arm.levels().len()), (&[3, 1, 3][..], 3));
    assert_eq!(week[..], [4, 5, 6]);
    assert_eq!(y.table_type().hash(), to.hash());
    let changes = notes.changes.iter().map(|c| (c.code, &*c.path));
    assert_eq!(
        changes.collect::<Vec<_>>(),
        [("stored_as_integer", "/week")]
    );
    let updated = notes.updated.unwrap().record(&Neutral).unwrap();
    let lines = updated.detail.unwrap();
    let codes: Vec<_> = lines
        .lines()
        .map(|l| l.rsplit(" [").next().unwrap())
        .collect();
    let expected = [
        "constraint_changed]",
        "constraint_changed]",
        "column_added]",
        "order_changed]",
    ];
    assert_eq!(codes, expected, "{lines}");
}

/// A declaration that differs in nothing that a value holds, such as in whether a
/// column is `sensitive`, is taken without a copy of a column and without a note.
#[test]
fn a_declaration_alike_for_every_value_is_taken_as_it_is() {
    let mut hidden = dose("mg", 10.0);
    hidden["sensitive"] = true.into();
    let to = declared("Visits", json!([arm(&["lo", "hi"]), hidden]), json!([]));
    let x = visits();
    let (y, notes) = x.update(&to, &Settings::default()).unwrap();
    assert_eq!(notes, Notes::default());
    assert!(y.has_sensitive() && !x.has_sensitive());
    let start = |x: &Table| x.columns()[1].f64_slice().unwrap().as_ptr();
    assert_eq!(start(&x), start(&y));
}

#[test]
fn what_an_update_refuses() {
    let levels = || arm(&["lo", "hi"]);
    let to = |columns: Value| declared("Visits", columns, json!([]));
    // Another unit, another order of the levels, a column removed, and a required
    // column added may change what the cells mean.
    let mut required = week("wk");
    required["required"] = true.into();
    for columns in [
        json!([levels(), dose("g", 10.0)]),
        json!([arm(&["hi", "lo"]), dose("mg", 10.0)]),
        json!([levels()]),
        json!([levels(), dose("mg", 10.0), required]),
    ] {
        assert_eq!(refused(&to(columns)).code(), "update_refused");
    }
    // A cell above the new bound, a level that a cell holds and the type lacks, and
    // a new rule that a row does not satisfy.
    let low = json!([{"id": "low", "invariant": {"<": [{"val": ["dose"]}, 5]}}]);
    for (to, code) in [
        (to(json!([levels(), dose("mg", 5.0)])), "above_max"),
        (to(json!([arm(&["lo"]), dose("mg", 10.0)])), "not_a_level"),
        (
            declared("Visits", json!([levels(), dose("mg", 10.0)]), low),
            "rule_violation",
        ),
    ] {
        let TableError::Invalid(why) = refused(&to).into() else {
            panic!("another refusal");
        };
        assert_eq!(why[0].code, code);
    }
    // The undeclared column was in weeks.
    let days = to(json!([levels(), dose("mg", 10.0), week("d")]));
    assert_eq!(refused(&days).code(), "unit_differs");
    let other = refused(&declared("Doses", json!([dose("mg", 10.0)]), json!([])));
    assert_eq!(
        other.to_string(),
        "The type to update the table to must be `t::Visits`, the type of the table, not `t::Doses`. [value_problems_argument]"
    );
}

/// Date-times of another zone than the declaration's are refused by an update, whose
/// suggestion names the calls that convert the table, here made in the core.
#[test]
fn an_update_to_another_zone_names_the_calls_that_convert_the_table() {
    let of = |zone: &str| {
        let at = json!({"name": "at", "type": {"kind": "posixct", "zone": zone}});
        declared("Visits", json!([at]), json!([]))
    };
    let cells = vec![0, 3_600_000_000].into();
    let at = OwnedColumn::DateTime(DateTimeColumn::new(cells, Some("UTC".into())).unwrap());
    let mut meta = TableMetadata::builder(1);
    let instant = serde_json::from_value(json!({"kind": "posixct", "zone": "UTC"}));
    meta.push(Some(instant.unwrap()), ColumnFacts::default());
    let names = Arc::new(ColumnNames::from_iter(["at"]));
    let x = Table::new(2, names, vec![at], Arc::new(meta.finish())).unwrap();
    let settings = Settings::default();
    let zones = ConvertOptions::default().with_convert_zones(true);
    let (x, _) = x.convert(&of("UTC"), &zones, &settings).unwrap();
    let to = of("Europe/Athens");
    let e = x.update(&to, &settings).unwrap_err();
    assert_eq!(e.code(), "value_problems");
    let text = e.diagnostic(&RSyntax).render(&RSyntax);
    let call = "`r8convert(as.data.frame(x), type = Visits, convert_zones = TRUE)`";
    assert!(text.contains("Cannot update to `t::Visits`"), "{text}");
    assert!(text.contains(call), "{text}");
    assert!(!text.contains("r8with_zone"), "{text}");
    let (raven, _) = x.convert(TableType::raven(), &zones, &settings).unwrap();
    let (y, _) = raven.convert(&to, &zones, &settings).unwrap();
    assert_eq!(y.table_type().hash(), to.hash());
    let [OwnedColumn::DateTime(at)] = y.columns() else {
        panic!("other columns: {:?}", y.columns());
    };
    assert_eq!(
        (&at.cells()[..], at.zone()),
        (&[0, 3_600_000_000][..], Some("Europe/Athens"))
    );
}
