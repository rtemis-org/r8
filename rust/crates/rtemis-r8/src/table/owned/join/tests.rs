use std::sync::Arc;

use serde_json::json;

use super::super::ColumnNames;
use super::super::test_support::{every_kind, made, snapshot, typed};
use super::*;
use crate::compiled::Snapshot;
use crate::ir::TableDef;
use crate::ir::json::test_support::from_value;
use crate::memory::MemoryLimit;
use crate::metadata::TableMetadata;
use crate::rules::NoLookup;
use crate::table::join::{How, MustMatch, Relationship};

/// A left join by the integers `i`, of any relationship.
fn left() -> Join<'static> {
    Join {
        by: Some(&["i"]),
        by_y: None,
        how: How::Left,
        relationship: Relationship::ManyToMany,
        must_match: MustMatch::None,
        suffix_y: Some("_y"),
        memory_limit: MemoryLimit::default(),
        threads: 1,
        ordered: None,
    }
}

#[test]
fn a_join_that_keeps_the_rows_shares_the_columns_of_x() {
    let (docs, x, y) = (snapshot([]), every_kind(9), every_kind(5));
    let joined = |x: &OwnedTable| {
        let made = typed(x, &docs).join(&typed(&y, &docs), &left());
        made.unwrap().0
    };
    let made = joined(&x);
    let (OwnedColumn::Double(a), OwnedColumn::Double(b)) = (&x.columns()[2], &made.columns()[2])
    else {
        panic!("a column of doubles")
    };
    assert!(std::ptr::eq(a.as_ptr(), b.as_ptr()));
    assert_eq!((made.rows(), made.columns().len()), (9, 17));
    let none = joined(&x.slice(0..0));
    assert_eq!((none.rows(), none.columns().len()), (0, 17));
}

/// The rows of `y` that the join holds count toward the limit, and a call near it
/// states the need of its columns.
#[test]
fn the_limit_covers_the_rows_and_the_columns_of_a_join() {
    let (docs, x, y) = (snapshot([]), every_kind(9), every_kind(5));
    let (x, y) = (typed(&x, &docs), typed(&y, &docs));
    let made = |bytes: u64| {
        let memory_limit = MemoryLimit::of_number(bytes as f64).unwrap();
        x.join(
            &y,
            &Join {
                memory_limit,
                ..left()
            },
        )
    };
    let need = (100..20_000).find(|&bytes| made(bytes).is_ok()).unwrap();
    assert!(made(need).unwrap().1.memory_share.is_some());
    assert_eq!(made(1 << 30).unwrap().1.memory_share, None);
    match made(need - 1).unwrap_err() {
        TableError::Memory(_) => {}
        TableError::Join(why) => assert_eq!(TableError::Join(why).code().unwrap(), "join_memory"),
        why => panic!("{why:?}"),
    }
}

/// The type `t::<name>`, of the integers `id` and the column `value`, open.
fn keyed(name: &str, value: &str) -> TableDef {
    let integer = json!({"kind": "integer"});
    let columns = [json!({"name": "id", "type": integer}), {
        json!({"name": value, "type": integer})
    }];
    let rule = json!({"id": "low", "invariant": {">": [{"val": [value]}, 0]}});
    let def = json!({
        "name": name, "version": 1, "open": true, "columns": columns, "rules": [rule],
    });
    from_value(def, &NoLookup).unwrap()
}

fn pair(ty: &str, value: &str, docs: &Snapshot, id: &[i32]) -> OwnedTable {
    let integers = |x: Vec<i32>| OwnedColumn::Integer(x.into());
    let names = Arc::new(ColumnNames::from_iter(["id", value]));
    let columns = vec![integers(id.to_vec()), integers(vec![1; id.len()])];
    let meta = Arc::new(TableMetadata::empty(2));
    made(ty, docs, id.len(), names, columns, meta).unwrap()
}

/// The result keeps the type of `x` where the call states that a row of `x` matches
/// one row of `y`; the notes name the keys taken by default, the rules of both
/// tables, and the types that change.
#[test]
fn a_join_of_two_types_states_its_keys_its_rules_and_its_types() {
    let docs = snapshot([keyed("X", "a"), keyed("Y", "b")]);
    let x = pair("t::X", "a", &docs, &[1, 2, 3]);
    let y = pair("t::Y", "b", &docs, &[3, 1]);
    let (x, y) = (typed(&x, &docs), typed(&y, &docs));
    let named = Join {
        relationship: Relationship::ManyToOne,
        suffix_y: None,
        ..left()
    };
    let by_default = Join { by: None, ..named };
    let (made, notes) = x.join(&y, &by_default).unwrap();
    assert_eq!(made.type_name(), x.table().type_name());
    assert_eq!(made.names().iter().collect::<Vec<_>>(), ["id", "a", "b"]);
    let b = OwnedColumn::Integer(vec![1, i32::MIN, 1].into());
    assert_eq!(made.columns()[2], b);
    assert_eq!(notes.default_keys.unwrap().keys, ["id"]);
    assert!(notes.join_rules.is_some());
    assert!(notes.join_types.is_some(), "`b` may lack a value");
    // A filter by the rows of `y` states nothing of rules.
    let semi = Join {
        how: How::Semi,
        by: Some(&["id"]),
        ..named
    };
    let (made, notes) = x.join(&y, &semi).unwrap();
    assert_eq!((made.rows(), notes), (2, Notes::default()));
    let unknown = Join {
        by: Some(&["ident"]),
        ..named
    };
    let code = x.join(&y, &unknown).unwrap_err().code().unwrap();
    assert_eq!(code, "join_key_unknown");
}
