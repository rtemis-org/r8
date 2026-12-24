use serde_json::{Value, json};

use super::super::test_support::{snapshot, typed};
use super::super::{OwnedView, TextColumn};
use super::*;
use crate::access::Json;
use crate::ir::json::test_support::from_value;
use crate::rules::NoLookup;
use crate::validate::validate_access;

/// `t::Doses`, an open table with a unique column, an optional factor, an open
/// factor, and a rule.
fn docs() -> Snapshot {
    let def = json!({"name": "Doses", "version": 1, "open": true, "columns": [
        {"name": "id", "type": {"kind": "integer"}, "unique": true},
        {"name": "dose", "type": {"kind": "double"}},
        {"name": "arm", "type": {"kind": "factor", "levels": ["b", "a"], "missing": true}},
        {"name": "site", "type": {"kind": "factor_open"}},
        {"name": "seen", "type": {"kind": "option", "inner": {"kind": "date"}}},
    ], "rules": [{"invariant": {">=": [{"val": ["dose"]}, 0]}}]});
    snapshot([from_value(def, &NoLookup).unwrap()])
}

/// The columns in another order than the declared one, and one more.
fn document() -> Value {
    json!({
        "$length": 2,
        "$columns": {"note": {"kind": "option", "inner": {"kind": "character"}}},
        "note": ["x", null],
        "seen": [null, "2024-10-04"],
        "site": {"levels": ["n", "s"], "codes": [2, 1]},
        "arm": ["a", null],
        "dose": [1, 2.5],
        "id": [4, 3],
    })
}

fn read(x: &Value, docs: &Snapshot) -> Result<OwnedTable, TableError> {
    let ty = QualifiedName::parse("t::Doses").unwrap();
    OwnedTable::from_access(Json::new(x), &ty, docs, Options::default()).map(|m| m.0)
}

#[test]
fn a_table_holds_the_value_in_the_declared_order() {
    let docs = docs();
    let x = read(&document(), &docs).unwrap();
    let names: Vec<_> = x.names().iter().collect();
    assert_eq!(names, ["id", "dose", "arm", "site", "seen", "note"]);
    let texts: TextColumn = [Some("x"), None].into_iter().collect();
    assert_eq!(x.columns()[0], OwnedColumn::Integer(vec![4, 3].into()));
    assert_eq!(x.columns()[1], OwnedColumn::Double(vec![1.0, 2.5].into()));
    assert_eq!(
        x.columns()[4],
        OwnedColumn::Date(vec![i32::MIN, 20_000].into())
    );
    assert_eq!(x.columns()[5], OwnedColumn::Character(texts));
    for (i, levels, codes) in [(2, ["b", "a"], [2, i32::MIN]), (3, ["n", "s"], [2, 1])] {
        let OwnedColumn::Factor(f) = &x.columns()[i] else {
            panic!("a factor")
        };
        assert!(f.levels().iter().map(|l| &**l).eq(levels));
        assert_eq!(f.codes()[..], codes);
    }
    let (ty, cache) = (x.type_name().unwrap(), &mut RuleCache::new());
    assert_eq!(validate_access(OwnedView::new(&x), ty, &docs, cache), []);
    assert_eq!(typed(&x, &docs).def().columns.len(), 5);
}

/// A value that breaks a type, a rule, or the uniqueness of a column gives the
/// problems that the validator finds, and no table.
#[test]
fn an_invalid_value_gives_no_table() {
    let docs = docs();
    for (at, cells, code) in [
        ("id", json!([4, 4]), "not_unique"),
        ("dose", json!([1, null]), "missing_value"),
        ("dose", json!([1, -1]), "rule_violation"),
        ("arm", json!(["a", "c"]), "not_a_level"),
        ("note", json!(["a\0b", null]), "nul_character"),
        ("seen", json!([null, 5]), "type_mismatch"),
    ] {
        let mut x = document();
        x[at] = cells;
        match read(&x, &docs) {
            Err(TableError::Invalid(e)) => assert_eq!(e[0].code, code, "{at}"),
            other => panic!("{at}: {other:?}"),
        }
    }
    let refused = read(&document(), &snapshot([])).unwrap_err();
    assert!(matches!(refused, TableError::Invalid(e) if e[0].code == "unknown_type"));
}

/// A table of no type, made of columns, takes the type that the caller states,
/// checked whole; one of another type keeps it.
#[test]
fn a_table_of_no_type_takes_the_type_stated() {
    let def = json!({"name": "Dose", "version": 1, "columns": [
        {"name": "dose", "type": {"kind": "double", "min": 0}},
    ]});
    let docs = snapshot([from_value(def, &NoLookup).unwrap()]);
    let of = |x: &OwnedTable, ty: &str| {
        let ty = QualifiedName::parse(ty).unwrap();
        OwnedTable::from_access(OwnedView::new(x), &ty, &docs, Options::default())
    };
    let columns = |cells: Vec<f64>| {
        let names = Arc::new(ColumnNames::from_iter(["dose"]));
        let meta = Arc::new(crate::metadata::TableMetadata::empty(1));
        let cells = OwnedColumn::Double(cells.into());
        OwnedTable::new(2, names, vec![cells], meta).unwrap()
    };
    let (made, _) = of(&columns(vec![1.0, 2.0]), "t::Dose").unwrap();
    assert_eq!(made.type_name().unwrap().to_string(), "t::Dose");
    let below = of(&columns(vec![1.0, -2.0]), "t::Dose").unwrap_err();
    assert_eq!(below.code().unwrap(), "value_problems");
    let other = of(&made, "R8::Raven").unwrap_err();
    assert!(matches!(other, TableError::Invalid(e) if e[0].code == "type_mismatch"));
}

/// A cell without a form in the storage of the type is refused where no
/// validation comes before.
#[test]
fn a_column_refuses_a_cell_without_a_form() {
    let of = |cells: Value, ty: Value| {
        let ty: FieldType = serde_json::from_value(ty).unwrap();
        OwnedColumn::from_access(Json::new(&cells), &ty, 2)
    };
    let integer = json!({"kind": "integer"});
    let refused = of(json!([1, 1i64 << 31]), integer.clone()).unwrap_err();
    assert!(
        refused
            .parts()
            .starts_with("the cell at index 1, from 0, is")
    );
    let refused = of(json!(["a", 1]), integer).unwrap_err();
    assert!(
        refused
            .parts()
            .starts_with("the cell at index 0, from 0, is of another kind")
    );
    let factor = json!({"kind": "factor", "levels": ["a"]});
    assert!(of(json!(["a", "a"]), factor.clone()).is_ok());
    assert!(of(json!(["a", "b"]), factor).is_err());
}
