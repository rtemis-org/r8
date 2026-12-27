use std::sync::Arc;

use serde_json::{Value, json};

use super::super::ColumnNames;
use super::super::test_support::{every_kind, made, snapshot};
use super::*;
use crate::ir::build::with_na;
use crate::ir::{FieldType, Logic};
use crate::memory::MemoryLimit;

fn expr(v: Value) -> Logic {
    serde_json::from_value(v).unwrap()
}

/// A missing aggregate is refused under a type that takes none, and a summary
/// without keys gives one row.
#[test]
fn a_summary_keeps_its_stated_type() {
    let x = every_kind(9);
    let most = expr(json!({"max": [{"val": ["i"]}]}));
    let made = |by: &[&str], ty: FieldType| {
        let entry = Aggregate {
            name: "most",
            expr: &most,
            ty: Some(&ty),
        };
        x.summarize(&[entry], by, &Settings::default())
    };
    let integer = FieldType::Integer(Default::default());
    for by in [&["t1", "f"][..], &[]] {
        let Err(TableError::Invalid(found)) = made(by, integer.clone()).map_err(TableError::from)
        else {
            panic!("a missing cell is refused")
        };
        assert_eq!(found[0].code, "missing_value");
        let (made, _) = made(by, with_na(integer.clone(), true)).unwrap();
        assert_eq!(made.columns().len(), by.len() + 1);
        assert_eq!(made.rows() == 1, by.is_empty());
    }
}

/// The key of a group of `0` and `-0` is `0`, whatever the order of its rows, and
/// an `each()` gives a column for each column that it selects.
#[test]
fn a_summary_shows_the_keys_of_its_groups_and_expands_each() {
    let docs = snapshot([]);
    let doubles = |x: [f64; 3]| OwnedColumn::Double(x.to_vec().into());
    let names = Arc::new(ColumnNames::from_iter(["k", "a", "b"]));
    let columns = vec![
        doubles([-0.0, 0.0, 1.0]),
        doubles([1.0, 2.0, 3.0]),
        doubles([4.0, 5.0, 6.0]),
    ];
    let meta = Arc::new(TableMetadata::empty(3));
    let x = made("R8::Raven", &docs, 3, names, columns, meta).unwrap();
    let sum = expr(json!({"sum": [{"each": ["names", ["a", "b"]]}]}));
    let entry = |name| Aggregate {
        name,
        expr: &sum,
        ty: None,
    };
    let settings = Settings::default();
    let (made, notes) = x.summarize(&[entry("sum")], &["k"], &settings).unwrap();
    assert_eq!((made.columns().len(), notes), (3, Notes::default()));
    let OwnedColumn::Double(k) = &made.columns()[0] else {
        panic!("a column of doubles")
    };
    let bits = |x: &[f64]| x.iter().map(|v| v.to_bits()).collect::<Vec<_>>();
    assert_eq!(bits(k), bits(&[0.0, 1.0]));
    assert_eq!(
        made.columns()[1..],
        [
            OwnedColumn::Double(vec![3.0, 3.0].into()),
            OwnedColumn::Double(vec![9.0, 6.0].into()),
        ]
    );
    // Two entries of one name, a key that is no column, and an entry of a key's name.
    let n = expr(json!({"n": []}));
    let count = |name| Aggregate {
        name,
        expr: &n,
        ty: None,
    };
    for (entries, by) in [
        (&[count("n"), count("n")][..], &["k"][..]),
        (&[count("n")], &["gone"]),
        (&[count("k")], &["k"]),
    ] {
        let why = x.summarize(entries, by, &settings).unwrap_err();
        assert!(
            matches!(why.why(), TableError::NotComputed { .. }),
            "{why:?}"
        );
    }
}

/// The limit covers the grouping, then the columns of the keys.
#[test]
fn the_limit_covers_a_summary() {
    let x = every_kind(2_000);
    let n = expr(json!({"n": []}));
    let made = |bytes: u64| {
        let settings = Settings {
            memory_limit: MemoryLimit::Bytes(bytes),
            threads: 1,
            ..Settings::default()
        };
        let count = Aggregate {
            name: "n",
            expr: &n,
            ty: None,
        };
        x.summarize(&[count], &["i"], &settings)
    };
    let why = made(1_000).unwrap_err();
    assert_eq!(why.code(), "summarize_memory");
    assert!(made(1 << 30).unwrap().1.memory_share.is_none());
}

/// A calculation takes its name from its outermost function and the column that it
/// reads; over an `each()` the function's name joins each selected column.
#[test]
fn a_calculation_names_its_column() {
    let x = every_kind(3);
    let name = |v: Value| x.calculation_name(&expr(v), &[], "R8::summarize");
    let mean = |of: Value| json!({"mean": [of]});
    assert_eq!(name(json!({"n": []})).unwrap(), "n");
    assert_eq!(name(mean(json!({"val": ["i"]}))).unwrap(), "i_mean");
    let each = expr(mean(json!({"each": ["names", ["i"]]})));
    let stem = x.calculation_name(&each, &[], "R8::summarize").unwrap();
    assert_eq!(stem, "mean");
    let entry = Aggregate {
        name: &stem,
        expr: &each,
        ty: None,
    };
    let (made, _) = (x.summarize(&[entry], &[], &Settings::default())).unwrap();
    assert_eq!(made.names().get(0), "i_mean");
    let why = name(json!({"val": ["i"]})).unwrap_err();
    assert_eq!(why.code(), "expression_problems");
}

/// The correlation of each group is that of its rows alone, whatever the number of
/// threads, and an operand without a value makes the call fail, whatever `na_rm` leaves out.
#[test]
fn a_correlation_of_each_group_is_that_of_its_rows() {
    use crate::table::correlation::{Coefficient, Correlated, correlation};

    let (rows, groups) = (70_000, 700);
    let of = |i: usize, by: usize| match i % 101 {
        0 => f64::from_bits(crate::abi::NA_DOUBLE_BITS),
        k => (k * by + i / 7) as f64 % 89.0,
    };
    let columns = [3, 5].map(|by| (0..rows).map(|i| of(i + by, by)).collect::<Vec<f64>>());
    let keys: Vec<i32> = (0..rows).map(|i| (i * 11 % groups) as i32).collect();
    let mut owned: Vec<OwnedColumn> = (columns.iter())
        .map(|x| OwnedColumn::Double(x.clone().into()))
        .collect();
    owned.push(OwnedColumn::Integer(keys.clone().into()));
    let x = made(
        "R8::Raven",
        &snapshot([]),
        rows,
        Arc::new(ColumnNames::from_iter(["a", "b", "k"])),
        owned,
        Arc::new(TableMetadata::empty(3)),
    )
    .unwrap();
    let summary = |e: Value, threads: usize| {
        let expr = expr(e);
        let entry = Aggregate {
            name: "r",
            expr: &expr,
            ty: None,
        };
        let settings = Settings {
            threads,
            ..Settings::default()
        };
        x.summarize(&[entry], &["k"], &settings)
    };
    for (coefficient, third) in [
        (Coefficient::Pearson, None),
        (Coefficient::Spearman, Some("spearman")),
    ] {
        let mut operands = vec![json!({"val": ["a"]}), json!({"val": ["b"]})];
        operands.extend(third.map(Value::from));
        let cor = json!({"cor": [{"na_rm": operands}]});
        let want: Vec<u64> = (0..groups as i32)
            .map(|k| {
                let own = [0, 1].map(|c: usize| -> Vec<f64> {
                    let of_group = |i: &usize| keys[*i] == k;
                    (0..rows).filter(of_group).map(|i| columns[c][i]).collect()
                });
                let of = |x: &Vec<f64>| Correlated::new(x.clone().into(), coefficient, 1).unwrap();
                let made = correlation(&of(&own[0]), &of(&own[1]), coefficient, true, 1);
                made.unwrap().value.expect("a correlation").to_bits()
            })
            .collect();
        for threads in [1, 4] {
            let (made, _) = summary(cor.clone(), threads).unwrap();
            let [OwnedColumn::Integer(k), OwnedColumn::Double(r)] = made.columns() else {
                panic!("a key and a double")
            };
            assert_eq!(k.len(), groups);
            for (k, r) in k.iter().zip(r.iter()) {
                assert_eq!(r.to_bits(), want[*k as usize], "group {k}");
            }
        }
    }
    let ratio = json!({"/": [{"val": ["a"]}, {"-": [{"val": ["b"]}, {"val": ["b"]}]}]});
    let failed = summary(json!({"cor": [{"na_rm": [ratio, {"val": ["b"]}]}]}), 1);
    assert_eq!(failed.unwrap_err().code(), "expression_no_value");
}
