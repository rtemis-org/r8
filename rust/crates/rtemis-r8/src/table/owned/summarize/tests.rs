use std::sync::Arc;

use serde_json::{Value, json};

use super::super::ColumnNames;
use super::super::test_support::{every_kind, made, snapshot};
use super::*;
use crate::ir::build::with_missing;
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
        let (made, _) = made(by, with_missing(integer.clone(), true)).unwrap();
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
    let zero = json!({"-": [{"val": ["b"]}, {"val": ["b"]}]});
    let ratio = json!({"as_integer": [{"/": [{"val": ["a"]}, zero]}]});
    let failed = summary(json!({"cor": [{"na_rm": [ratio, {"val": ["b"]}]}]}), 1);
    assert_eq!(failed.unwrap_err().code(), "expression_no_value");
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

/// `n_distinct()` counts the distinct texts of the cells: of a column of texts and of one of
/// codes, in which a text stands twice and another in no cell, over blocks of rows, for the
/// table, by group, and of no rows. The missing cells are one value, which `na_rm()` leaves
/// out. Of doubles, `-0` is `0`, and `NaN` is a missing cell.
#[test]
fn n_distinct_counts_the_texts_of_the_cells() {
    use std::collections::HashSet;

    use crate::table::owned::TextColumn;

    let pool = ["b", "a", "b", "in no cell", "", "é", "B"];
    // Group 1 holds the first two codes, one text, and no missing cell; group 2 the others,
    // whose missing cells are in the last block; and group 3 missing cells alone.
    let rows = 9_000;
    let group = |i: usize| (i % 3 + 1) as i32;
    let codes: Vec<i32> = (0..rows)
        .map(|i| match group(i) {
            1 => [1, 3][i / 3 % 2],
            2 if i < 8_500 => [1, 2, 3, 5, 6, 7][i / 3 % 6],
            _ => i32::MIN,
        })
        .collect();
    let cells: Vec<Option<&str>> = (codes.iter())
        .map(|&c| (c > 0).then(|| pool[c as usize - 1]))
        .collect();
    let texts: TextColumn = cells.iter().copied().collect();
    let coded = TextColumn::from_dictionary(codes, &pool).unwrap();
    assert!(texts.codes().is_none() && coded.codes().is_some());
    let missing = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
    let doubles = [0.0, -0.0, f64::NAN, missing, 1.0, 1.0];
    let columns = vec![
        OwnedColumn::Character(texts),
        OwnedColumn::Character(coded),
        OwnedColumn::Double(
            (0..rows)
                .map(|i| doubles[i / 3 % 6])
                .collect::<Vec<_>>()
                .into(),
        ),
        OwnedColumn::Integer((0..rows).map(group).collect::<Vec<_>>().into()),
    ];
    let x = made(
        "R8::Raven",
        &snapshot([]),
        rows,
        Arc::new(ColumnNames::from_iter(["s", "c", "d", "k"])),
        columns,
        Arc::new(TableMetadata::empty(4)),
    )
    .unwrap();
    let count = |x: &Table, column: &str, skip: bool, by: &[&str]| -> Vec<i32> {
        let cell = json!({"val": [column]});
        let cell = if skip { json!({"na_rm": [cell]}) } else { cell };
        let expr = expr(json!({"n_distinct": [cell]}));
        let entry = Aggregate {
            name: "n",
            expr: &expr,
            ty: None,
        };
        let made = x.summarize(&[entry], by, &Settings::default()).unwrap().0;
        match &made.columns()[by.len()] {
            OwnedColumn::Integer(n) => n.to_vec(),
            other => panic!("a count of the kind {:?}", other.kind()),
        }
    };
    let expected = |skip: bool, of: Option<i32>| {
        let held = (0..rows).filter(|&i| of.is_none_or(|k| group(i) == k));
        let distinct: HashSet<_> = held.map(|i| cells[i]).collect();
        (distinct.len() - usize::from(skip && distinct.contains(&None))) as i32
    };
    let part = x.slice(8_500..rows);
    let none = x.slice(0..0);
    for skip in [false, true] {
        let missing = i32::from(!skip);
        for column in ["s", "c"] {
            assert_eq!(count(&x, column, skip, &[]), [expected(skip, None)]);
            let by: Vec<i32> = (1..=3).map(|k| expected(skip, Some(k))).collect();
            assert_eq!(by, [1, 5 + missing, missing]);
            assert_eq!(count(&x, column, skip, &["k"]), by, "{column}");
            assert_eq!(count(&part, column, skip, &[]), [1 + missing]);
            assert_eq!(count(&none, column, skip, &[]), [0]);
        }
        // `na_rm()` leaves `NaN` out, as `is.na()` finds it.
        let doubles = if skip { 2 } else { 3 };
        assert_eq!(count(&x, "d", skip, &[]), [doubles]);
        assert_eq!(count(&x, "d", skip, &["k"]), [doubles; 3]);
    }
}
