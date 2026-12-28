use std::collections::HashSet;

use serde_json::{Value, json};

use super::*;
use crate::access::Json;
use crate::ir::TableDef;
use crate::memory::MemoryLimit;
use crate::rules::key_cells::key_columns;

const NAMES: [&str; 8] = ["i", "d", "l", "f", "s", "day", "at", "civil"];

/// The type of a table with a column of each kind, whose cells may be missing.
fn def() -> TableDef {
    let column = |(name, ty): (&str, Value)| {
        let ty = match ty["kind"] == "factor" {
            true => ty,
            false => json!({"kind": "option", "inner": ty}),
        };
        json!({"name": name, "type": ty})
    };
    let types = [
        json!({"kind": "integer"}),
        json!({"kind": "double", "nan": true}),
        json!({"kind": "logical"}),
        json!({"kind": "factor", "levels": ["z", "a"], "missing": true}),
        json!({"kind": "character"}),
        json!({"kind": "date"}),
        json!({"kind": "posixct", "zone": "UTC"}),
        json!({"kind": "civil_datetime"}),
    ];
    let columns: Vec<Value> = NAMES.into_iter().zip(types).map(column).collect();
    let def = json!({"name": "Kinds", "version": 1, "columns": columns});
    crate::ir::json::test_support::from_value(def, &crate::rules::NoLookup).unwrap()
}

/// `n` rows of the cells of each kind, of which `-0.0` and `0.0` are one value.
fn cells(n: usize) -> Value {
    let kinds = [
        json!([null, 0, 1, -1]),
        json!([null, "NaN", 0.0, -0.0, 1.5]),
        json!([null, true, false]),
        json!([null, "z", "a"]),
        json!([null, "", "a", "é", "治験"]),
        json!([null, "2026-01-01", "1969-12-31"]),
        json!([
            null,
            "2026-01-01T00:00:00.000001Z",
            "2026-01-01T00:00:00.000000Z"
        ]),
        json!([
            null,
            "2026-01-01T00:00:00.000000",
            "2026-03-08T02:30:00.000000"
        ]),
    ];
    let mut state = 0x9e37_79b9_7f4a_7c15u64;
    let mut table = json!({"$length": n});
    for (name, of) in NAMES.iter().zip(&kinds) {
        let of = of.as_array().unwrap();
        let column = (0..n).map(|_| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            of[(state >> 11) as usize % of.len()].clone()
        });
        table[*name] = column.collect();
    }
    table
}

/// The first row of each combination, found by the cells as JSON writes them, `NaN` as
/// a missing cell.
fn one_by_one(table: &Value, n: usize, by: &[&str]) -> Vec<u32> {
    let mut seen = HashSet::new();
    let row = |i: usize| -> Vec<String> {
        let cell = |k: &&str| match table[*k][i].to_string().as_str() {
            "\"NaN\"" => "null".to_string(),
            text => text.replace("-0.0", "0.0"),
        };
        by.iter().map(cell).collect()
    };
    (0..n as u32)
        .filter(|&i| seen.insert(row(i as usize)))
        .collect()
}

#[test]
fn the_first_rows_are_those_of_a_comparison_of_every_cell_whatever_the_hash() {
    let (def, n) = (def(), BLOCK + 1200);
    let table = cells(n);
    let budget = Budget::new("R8::deduplicate", MemoryLimit::Available);
    let mut by: Vec<Vec<&str>> = NAMES.map(|k| vec![k]).to_vec();
    by.extend([
        vec!["s", "d"],
        vec!["f", "l", "i"],
        NAMES[..5].to_vec(),
        NAMES.to_vec(),
    ]);
    for by in by {
        let keys = key_columns(Json::new(&table), &def, &by).unwrap();
        let want = one_by_one(&table, n, &by);
        assert_eq!(first_rows(&keys, &budget).unwrap(), want, "{by:?}");
        // Hashes that rows of other cells share.
        let few: [fn(u64) -> u64; 2] = [|_| 7, |h| h & 3];
        for few in few {
            assert_eq!(first_rows_by(&keys, &budget, few).unwrap(), want, "{by:?}");
        }
    }
}

#[test]
fn no_row_has_no_first_row_and_no_column_makes_every_row_alike() {
    let def = def();
    let budget = Budget::new("R8::deduplicate", MemoryLimit::Available);
    for (n, by, want) in [(0, &NAMES[..], &[][..]), (0, &[], &[]), (3, &[], &[0])] {
        let table = cells(n);
        let keys = key_columns(Json::new(&table), &def, by).unwrap();
        assert_eq!(first_rows(&keys, &budget).unwrap(), want, "{n} {by:?}");
    }
}
