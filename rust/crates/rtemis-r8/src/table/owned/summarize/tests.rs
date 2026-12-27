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

/// A comparison with a constant, and the count of the rows where it is true, give what each
/// text gives alone: of a column of texts, of one of codes, and of a factor, over blocks of
/// rows, for the table and for a group of every row.
#[test]
fn a_condition_on_texts_counts_as_each_text_does() {
    use crate::ir::build::factor_of;
    use crate::table::owned::{FactorColumn, TextColumn};

    let levels = ["", "a", "b", "é", "ab"];
    let rows = 9_000;
    // Every level, with a missing cell among the rows of the last block alone.
    let codes: Vec<i32> = (0..rows).map(|i| i % 5 + 1).collect();
    let some_missing = |i: usize| i == 8_999;
    let codes: Vec<i32> = (codes.iter().enumerate())
        .map(|(i, &c)| if some_missing(i) { i32::MIN } else { c })
        .collect();
    let cell = |c: &i32| usize::try_from(c - 1).ok().map(|c| levels[c]);
    let cells: Vec<Option<&str>> = codes
        .iter()
        .map(|c| if *c < 0 { None } else { cell(c) })
        .collect();
    let texts: TextColumn = cells.iter().copied().collect();
    let coded = TextColumn::from_dictionary(codes.clone(), &levels).unwrap();
    assert!(texts.codes().is_none() && coded.codes().is_some());
    let own: Vec<Box<str>> = levels.iter().map(|l| Box::from(*l)).collect();
    let factor = FactorColumn::new(codes.into(), own.clone().into(), false).unwrap();
    let mut meta = TableMetadata::builder(4);
    meta.push(None, Default::default());
    meta.push(None, Default::default());
    meta.push(
        Some(factor_of(own.into(), false, true).unwrap()),
        Default::default(),
    );
    meta.push(None, Default::default());
    let x = made(
        "R8::Raven",
        &snapshot([]),
        rows as usize,
        Arc::new(ColumnNames::from_iter(["s", "c", "f", "k"])),
        vec![
            OwnedColumn::Character(texts),
            OwnedColumn::Character(coded),
            OwnedColumn::Factor(factor),
            OwnedColumn::Integer(vec![1; rows as usize].into()),
        ],
        Arc::new(meta.finish()),
    )
    .unwrap();
    let count = |column: &str, op: &str, t: &str, skip: bool, by: &[&str]| {
        let holds = json!({op: [{"val": [column]}, t]});
        let count = match skip {
            true => json!({"count": [{"na_rm": [holds]}]}),
            false => json!({"count": [holds]}),
        };
        let expr = expr(count);
        let entry = Aggregate {
            name: "n",
            expr: &expr,
            ty: None,
        };
        let made = x.summarize(&[entry], by, &Settings::default()).unwrap().0;
        match &made.columns()[by.len()] {
            OwnedColumn::Integer(n) => n[0],
            other => panic!("a count of the kind {:?}", other.kind()),
        }
    };
    // The last has a length that no cell has. A factor refuses a text that is no level.
    for t in levels.into_iter().chain(["z", "ba", "longer than each"]) {
        let equal = cells.iter().filter(|x| **x == Some(t)).count() as i32;
        let other = cells.iter().flatten().count() as i32 - equal;
        let columns = if levels.contains(&t) { 3 } else { 2 };
        for column in &["s", "c", "f"][..columns] {
            for by in [&[][..], &["k"]] {
                let what = format!("{t:?} in {column} by {by:?}");
                assert_eq!(count(column, "===", t, true, by), equal, "{what}");
                assert_eq!(count(column, "!==", t, true, by), other, "{what}");
                assert_eq!(count(column, "===", t, false, by), i32::MIN, "{what}");
            }
        }
    }
}
