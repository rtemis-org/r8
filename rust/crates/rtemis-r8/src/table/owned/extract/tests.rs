use std::sync::Arc;

use serde_json::{Value, json};

use super::super::test_support::{made, snapshot};
use super::super::{ColumnNames, LogicalColumn};
use super::*;
use crate::access::ColumnFacts;
use crate::compiled::Snapshot;
use crate::ir::json::test_support::from_value;
use crate::metadata::TableMetadata;
use crate::problem::Neutral;
use crate::rules::{ExprPlace, NoLookup, NoSession, RowsNote, RowsUndecided, parse};

/// The type `t::Visits`, open: the distinct `id`, `w` above 0, an optional `note`,
/// and the rule `light` that reads `w`.
fn visits() -> Snapshot {
    let def = json!({
        "name": "Visits", "version": 1, "open": true,
        "columns": [
            {"name": "id", "type": {"kind": "integer", "allow_missing": true}, "unique": true},
            {"name": "w", "type": {"kind": "double"}},
            {"name": "note", "type": {"kind": "character"}, "required": false},
        ],
        "rules": [{"id": "light", "invariant": {"<": [{"val": ["w"]}, 100]}}],
    });
    snapshot([from_value(def, &NoLookup).unwrap()])
}

/// Four visits, of which two have no `id`.
fn table_of(docs: &Snapshot) -> Table {
    let names = Arc::new(ColumnNames::from_iter(["id", "w", "note"]));
    let columns = vec![
        OwnedColumn::Integer(vec![1, i32::MIN, 3, i32::MIN].into()),
        OwnedColumn::Double(vec![2.0, 1.0, 2.0, 0.5].into()),
        OwnedColumn::Character(["a", "b", "c", "d"].map(Some).into_iter().collect()),
    ];
    let meta = Arc::new(TableMetadata::empty(3));
    made("t::Visits", docs, 4, names, columns, meta).unwrap()
}

/// The texts of the last column of `x`, which name the rows.
fn notes_of(x: &Table) -> Vec<&str> {
    match x.columns().last() {
        Some(OwnedColumn::Character(t)) => t.iter().map(|t| t.unwrap()).collect(),
        other => panic!("{other:?}"),
    }
}

fn rule(v: Value) -> Logic {
    Logic::from_value(&v).unwrap()
}

/// The refusal of a condition that is missing in some rows.
fn undecided(made: Result<(Table, Notes), Error>) -> RowsUndecided {
    match made.map_err(TableError::from) {
        Err(TableError::NotChosen(why)) => match *why {
            NotChosen::Undecided(e) => *e,
            why => panic!("{why:?}"),
        },
        other => panic!("{other:?}"),
    }
}

fn code(made: Result<(Table, Notes), Error>) -> String {
    made.unwrap_err().code().to_string()
}

#[test]
fn a_take_gives_the_rows_in_the_order_asked() {
    let docs = visits();
    let x = table_of(&docs);
    let take = |rows: &[u32]| x.take(rows, &Settings::default());
    let (y, notes) = take(&[2, 0]).unwrap();
    assert_eq!(
        (notes_of(&y), notes),
        (["c", "a"].to_vec(), Notes::default())
    );
    assert_eq!(y.type_name(), x.type_name());
    // A row may repeat where its cell of the unique column is missing.
    assert_eq!(notes_of(&take(&[1, 1]).unwrap().0), ["b", "b"]);
    match take(&[1, 0, 2, 0]).map_err(TableError::from) {
        Err(TableError::Invalid(e)) => {
            assert_eq!((e[0].code, &*e[0].path), ("not_unique", "/id/3"));
        }
        other => panic!("{other:?}"),
    }
    // The first row past the end, at its place among many.
    let rows: Vec<u32> = (0..40).map(|i| if i < 33 { 1 } else { i }).collect();
    match take(&rows).map_err(TableError::from) {
        Err(TableError::Index(r)) => {
            assert_eq!(
                (&r.fault, r.count),
                (&IndexFault::Absent { position: 33 }, 4)
            );
        }
        other => panic!("{other:?}"),
    }
    assert_eq!(code(take(&[0, 4])), "index_out_of_range");
    let bare = x.select(&[], &Settings::default()).unwrap().0;
    assert_eq!(
        code(bare.take(&[4], &Settings::default())),
        "index_out_of_range"
    );
    assert_eq!(
        bare.take(&[3, 3], &Settings::default()).unwrap().0.rows(),
        2
    );
}

#[test]
fn an_index_gives_the_rows_of_the_columns_asked() {
    let docs = visits();
    let x = table_of(&docs);
    let index = |rows: &[u32], columns: &[&str]| x.index(rows, columns, &Settings::default());
    let (y, notes) = index(&[2, 0], &["note", "w", "id"]).unwrap();
    assert_eq!((notes_of(&y), notes), (vec!["c", "a"], Notes::default()));
    assert_eq!(y.type_name(), x.type_name());
    // Without `w` the result is a raven, whose `id` stays distinct.
    let (y, notes) = index(&[2, 1, 1], &["note", "id"]).unwrap();
    assert!(y.table_type().is_raven());
    assert!(notes.rules_dropped.is_some() && notes.type_changed.is_some());
    assert_eq!(y.rows(), 3);
    assert_eq!(code(index(&[0, 0], &["id"])), "value_problems");
    // The rows repeat where the result has no unique column.
    let (y, _) = index(&[0, 0], &["note"]).unwrap();
    assert_eq!(notes_of(&y), ["a", "a"]);
    // The columns are read before the rows.
    assert_eq!(code(index(&[9], &["zz"])), "unknown_column");
    assert_eq!(code(index(&[9], &["w"])), "index_out_of_range");
}

#[test]
fn a_filter_keeps_the_rows_where_the_rule_is_true() {
    let docs = visits();
    let x = table_of(&docs);
    let filter = |r: Value| x.filter(&rule(r), &Settings::default());
    let (y, notes) = filter(json!({">": [{"val": ["w"]}, 0.75]})).unwrap();
    assert_eq!(notes_of(&y), ["a", "b", "c"]);
    assert_eq!(notes, Notes::default());
    // The rows of a missing `id` are refused, also by a call that gives no message, and
    // stated to a viewer beside the others.
    let silent = Settings::default().with_verbosity(0);
    let above = rule(json!({">": [{"val": ["id"]}, 1]}));
    for settings in [Settings::default(), silent] {
        let refused = undecided(x.filter(&above, &settings));
        assert_eq!((refused.missing.count, refused.rows), (2, 4));
        assert_eq!(refused.missing.first, 1);
        assert_eq!(refused.missing.columns, [("id".to_string(), 2)]);
        let (shown, count, notes) = x.rows_shown(&above, &settings).unwrap();
        assert_eq!((shown, count, notes), (vec![2], 2, Notes::default()));
    }
    // A rule that is true in every row shares the columns.
    let (y, _) = filter(json!({">": [{"val": ["w"]}, 0]})).unwrap();
    let start = |x: &Table| x.columns()[1].f64_slice().unwrap().as_ptr();
    assert_eq!((y.rows(), start(&y)), (4, start(&x)));
    // The mean over the missing `id` is missing in every row, which the notes state where
    // the condition decides them.
    let above = json!({">": [{"val": ["w"]}, {"mean": [{"val": ["id"]}]}]});
    let refused = undecided(filter(above.clone()));
    assert_eq!((refused.missing.count, refused.aggregates.len()), (4, 1));
    let (y, notes) = filter(json!({"??": [above, false]})).unwrap();
    assert_eq!(y.rows(), 0);
    assert!(matches!(
        notes.rows_missing,
        Some(RowsNote::Aggregates(a)) if a.aggregates.len() == 1
    ));
    let unknown = filter(json!({">": [{"val": ["zz"]}, 0]}));
    assert!(matches!(
        unknown.as_ref().map_err(Error::why),
        Err(TableError::NotChosen(_))
    ));
    assert_eq!(code(unknown), "expression_problems");
}

/// Over every combination of true, false, and missing, the first condition that the
/// refusal suggests keeps the rows where the condition is true, and the second those where
/// it is true or missing.
#[test]
fn the_suggested_conditions_keep_the_same_rows() {
    let cells = [1, 0, i32::MIN];
    let column = |each: usize| {
        let of = (0..27).map(|i| cells[i / each % 3]).collect::<Vec<i32>>();
        OwnedColumn::Integer(of.into())
    };
    let row = OwnedColumn::Integer((0..27).collect::<Vec<i32>>().into());
    let names = Arc::new(ColumnNames::from_iter(["a", "b", "c", "row"]));
    let columns = vec![column(1), column(3), column(9), row];
    let mut meta = TableMetadata::builder(columns.len());
    for c in &columns {
        meta.push(c.stored_type(), ColumnFacts::default());
    }
    let x = Table::new(27, names, columns, Arc::new(meta.finish())).unwrap();
    let kept = |text: &str| {
        let condition = parse(text, ExprPlace::Filter, &NoSession).expect(text);
        x.filter(&condition, &Settings::default())
            .map(|(y, notes)| {
                let Some(OwnedColumn::Integer(rows)) = y.columns().last() else {
                    panic!("{text}")
                };
                (rows.to_vec(), notes)
            })
    };
    for condition in [
        "a == 1 && b == 1",
        "a == 1 && b == 1 && c == 1",
        "a == 1 && (b == 1 || c == 1)",
        "a == b && !(c == 1)",
        "a == 1 && b in [1, 5]",
    ] {
        let (when_true, when_false) = {
            let rule = |text: &str| parse(text, ExprPlace::Filter, &NoSession).expect(text);
            let shown = |text: &str| x.rows_shown(&rule(text), &Settings::default()).expect(text);
            let of = |text: &str| shown(text).0.into_iter().map(|i| i as i32).collect();
            let (yes, no): (Vec<i32>, Vec<i32>) = (of(condition), of(&format!("!({condition})")));
            (yes, no)
        };
        let or_missing: Vec<i32> = (0..27).filter(|i| !when_false.contains(i)).collect();
        let refused = kept(condition).expect_err(condition);
        let suggestions = refused.diagnostic(&Neutral).suggestions;
        let suggested = |i: usize| {
            let text = suggestions[i].text(&Neutral);
            kept(text.split('`').nth(1).expect("a condition")).expect("the rows")
        };
        assert_eq!(suggested(0), (when_true, Notes::default()), "{condition}");
        assert_eq!(suggested(1), (or_missing, Notes::default()), "{condition}");
    }
}

/// A rule over one column counts its missing rows without a second read of the
/// cells, as many as arithmetic, whose cells are read again, counts: `NaN` is
/// missing as `NA` is, and a row that a constant decides is not.
#[test]
fn the_missing_rows_of_one_column_are_those_of_a_second_read() {
    let docs = visits();
    let na = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
    let names = Arc::new(ColumnNames::from_iter(["id", "w", "d"]));
    let columns = vec![
        OwnedColumn::Integer(vec![1, 2, 3, 4].into()),
        OwnedColumn::Double(vec![2.0, 1.0, 2.0, 0.5].into()),
        OwnedColumn::Double(vec![5.0, na, na, 0.0].into()),
    ];
    let meta = Arc::new(TableMetadata::empty(3));
    let x = made("t::Visits", &docs, 4, names, columns, meta).unwrap();
    let d = json!({"val": ["d"]});
    let missing = |r: Value| {
        let made = x.filter(&rule(r), &Settings::default());
        made.is_err().then(|| {
            let refused = undecided(made);
            (refused.missing.count, refused.missing.columns)
        })
    };
    let two = Some((2, vec![("d".to_string(), 2)]));
    let above = json!({">": [d, 1.0]});
    assert_eq!(missing(above.clone()), two);
    assert_eq!(missing(json!({">": [{"+": [d, 0.0]}, 1.0]})), two);
    assert_eq!(
        missing(json!({"!": [{"or": [above, {"<": [d, -1.0]}]}]})),
        two
    );
    // A constant that decides every row, and one that decides none.
    assert_eq!(missing(json!({"??": [above, false]})), None);
    assert_eq!(missing(json!({"or": [above, true]})), None);
    assert_eq!(missing(json!({"and": [above, false]})), None);
    assert_eq!(missing(json!({"and": [above, true]})), two);
}

#[test]
fn a_selection_shares_its_columns_and_states_what_it_leaves() {
    let docs = visits();
    let x = table_of(&docs);
    let names = |x: &Table| x.names().iter().map(str::to_string).collect::<Vec<_>>();
    // Declared columns keep their order and the type.
    let (y, notes) = x.select(&["w", "id"], &Settings::default()).unwrap();
    assert_eq!(
        (names(&y), notes),
        (vec!["id".into(), "w".into()], Notes::default())
    );
    assert_eq!(y.type_name(), x.type_name());
    let start = |x: &Table| x.columns()[1].f64_slice().unwrap().as_ptr();
    assert_eq!(start(&y), start(&x));
    // Without a required column that a rule reads, the result is a raven.
    let (y, notes) = x.drop(&["w"], &Settings::default()).unwrap();
    assert_eq!(names(&y), ["id", "note"]);
    assert!(y.table_type().is_raven());
    assert!(notes.rules_dropped.is_some() && notes.type_changed.is_some());
    let (y, _) = x.drop(&[], &Settings::default()).unwrap();
    assert_eq!(names(&y), names(&x));
    assert_eq!(
        code(x.select(&["w", "zz"], &Settings::default())),
        "unknown_column"
    );
    assert_eq!(
        code(x.drop(&["w", "w"], &Settings::default())),
        "index_repeated"
    );
}

#[test]
fn a_sort_orders_by_each_column_in_its_direction() {
    let docs = visits();
    let x = table_of(&docs);
    let sort = |by: &[&str], down: &[&str]| x.sort(by, down, &Settings::default());
    let order = |by: &[&str], down: &[&str]| notes_of(&sort(by, down).unwrap().0).concat();
    assert_eq!(order(&["w"], &[]), "dbac");
    assert_eq!(order(&["w"], &["w"]), "acbd");
    assert_eq!(order(&["w", "id"], &["id"]), "dbca");
    // Missing cells are last in both directions, in the order they are in.
    assert_eq!(order(&["id"], &["id"]), "cabd");
    assert_eq!(order(&[], &[]), "abcd");
    assert_eq!(code(sort(&["zz"], &[])), "unknown_column");
    assert_eq!(code(sort(&["w", "w"], &[])), "index_repeated");
    assert_eq!(code(sort(&["w"], &["id"])), "descending_not_in_by");
}

/// A long column of texts orders as a stable sort by code points does, in both directions,
/// as texts and as codes in which two codes name one text: texts that end within eight
/// bytes, and longer ones. The first and the last cell are missing.
#[test]
fn a_long_column_of_texts_and_of_codes_orders_by_code_points() {
    use crate::table::owned::TextColumn;

    let rows = 70_000;
    for end in ["", " of the visit"] {
        let mut pool: Vec<String> = (0..40_000).map(|k| format!("é{k}{end}")).collect();
        pool.push(pool[7].clone());
        pool.push(String::new());
        let codes: Vec<i32> = (0..rows)
            .map(|i| match i {
                0 | 69_999 => i32::MIN,
                _ => (i * 7_919 % pool.len()) as i32 + 1,
            })
            .collect();
        let cells: Vec<Option<&str>> = (codes.iter())
            .map(|&c| (c > 0).then(|| &*pool[c as usize - 1]))
            .collect();
        let columns = vec![
            OwnedColumn::Character(cells.iter().copied().collect()),
            OwnedColumn::Character(TextColumn::from_dictionary(codes, &pool).unwrap()),
        ];
        let names = Arc::new(ColumnNames::from_iter(["texts", "codes"]));
        let meta = Arc::new(TableMetadata::empty(2));
        let x = made("R8::Raven", &snapshot([]), rows, names, columns, meta).unwrap();
        for is_down in [false, true] {
            let mut expected: Vec<u32> = (0..rows as u32).collect();
            expected.sort_by(|&a, &b| {
                let (a, b) = (cells[a as usize], cells[b as usize]);
                let order = if is_down { b.cmp(&a) } else { a.cmp(&b) };
                a.is_none().cmp(&b.is_none()).then(order)
            });
            for name in ["texts", "codes"] {
                let down = if is_down { &[name][..] } else { &[] };
                let made = x.row_order(&[name], down, &Settings::default()).unwrap();
                assert!(made == expected, "{name}{end}, descending: {is_down}");
            }
        }
    }
}

/// The positions of a filter and of a sort are those of the rows that both give, with the
/// same notes and refusals.
#[test]
fn the_positions_are_those_of_the_filter_and_the_sort() {
    let docs = visits();
    let x = table_of(&docs);
    let s = Settings::default();
    let above = |name: &str, least: f64| rule(json!({">": [{"val": [name]}, least]}));
    for (rule, expected) in [
        (
            rule(json!({"??": [{">": [{"val": ["id"]}, 1.0]}, false]})),
            &[2][..],
        ),
        (above("w", 0.75), &[0, 1, 2]),
        (above("w", 0.0), &[0, 1, 2, 3]),
        (above("w", 9.0), &[]),
    ] {
        let (rows, notes) = x.rows_where(&rule, &s).unwrap();
        let (y, of_filter) = x.filter(&rule, &s).unwrap();
        assert_eq!((&*rows, notes), (expected, of_filter));
        assert_eq!(notes_of(&x.take(&rows, &s).unwrap().0), notes_of(&y));
    }
    let refused = x.rows_where(&above("zz", 0.0), &s).unwrap_err();
    let of_filter = x.filter(&above("zz", 0.0), &s).unwrap_err();
    assert_eq!(refused.to_string(), of_filter.to_string());
    assert_eq!(x.row_order(&["id"], &["id"], &s).unwrap(), [2, 0, 1, 3]);
    assert_eq!(x.row_order(&[], &[], &s).unwrap(), [0, 1, 2, 3]);
    let refused = x.row_order(&["zz"], &[], &s).unwrap_err();
    let of_sort = x.sort(&["zz"], &[], &s).unwrap_err();
    assert_eq!(refused.to_string(), of_sort.to_string());
}

#[test]
fn distinct_rows_are_the_first_of_each_combination_with_every_column() {
    let docs = visits();
    let x = table_of(&docs);
    let settings = Settings::default();
    let distinct = |columns: Option<&[&str]>| x.deduplicate(columns, &settings).unwrap().0;
    for (columns, notes) in [
        (Some(&["w"][..]), &["a", "b", "d"][..]),
        // Two missing cells are one value.
        (Some(&["id"]), &["a", "b", "c"]),
        (Some(&["id", "w"]), &["a", "b", "c", "d"]),
        (None, &["a", "b", "c", "d"]),
    ] {
        let made = distinct(columns);
        assert_eq!(notes_of(&made), notes);
        assert_eq!(made.type_name(), x.type_name());
        assert_eq!(
            x.n_distinct(columns, &settings).unwrap(),
            notes.len() as u64
        );
    }
    // Every row is distinct, and the result shares the columns.
    let every = distinct(None);
    let (OwnedColumn::Double(a), OwnedColumn::Double(b)) = (&every.columns()[1], &x.columns()[1])
    else {
        panic!("two columns of doubles")
    };
    assert_eq!(a.as_ptr(), b.as_ptr());
}

#[test]
fn distinct_rows_refuse_a_name_of_no_column_and_memory_above_the_limit() {
    let docs = visits();
    let x = table_of(&docs);
    let refused = |columns: &[&str], settings: &Settings| {
        let made = code(x.deduplicate(Some(columns), settings));
        let counted = x.n_distinct(Some(columns), settings).unwrap_err();
        assert_eq!(counted.code(), made);
        made
    };
    let settings = Settings::default();
    assert_eq!(
        refused(&["wt"], &settings),
        code(x.select(&["wt"], &settings))
    );
    assert_eq!(
        refused(&["w", "w"], &settings),
        code(x.select(&["w", "w"], &settings))
    );
    assert_eq!(refused(&[], &settings), "compared_columns");
    let small = settings.with_memory_limit(MemoryLimit::Bytes(8));
    assert_eq!(refused(&["w"], &small), "table_memory");
}

/// The bounds of the cells of a block, read from the cells themselves: the ends of the
/// range moved outward where `is_wide`, as a file may state them.
fn bounds_of(cells: &OwnedColumn, is_wide: bool) -> CellBounds {
    use crate::rules::Scalar;
    let wide = i64::from(is_wide);
    let of_whole = |x: Vec<i64>, of: fn(i64) -> Scalar| -> Option<(Scalar, Scalar)> {
        let (least, most) = (x.iter().min()?, x.iter().max()?);
        Some((of(least - wide), of(most + wide)))
    };
    let n = cells.len();
    let (range, held) = match cells {
        OwnedColumn::Double(x) => {
            let held = x.iter().filter(|v| !crate::access::is_na_real(**v)).count();
            let x: Vec<f64> = x.iter().copied().filter(|v| !v.is_nan()).collect();
            let least = x.iter().copied().reduce(f64::min);
            let most = x.iter().copied().reduce(f64::max);
            let wide = wide as f64;
            let range = least.zip(most);
            let range = range.map(|(a, b)| (Scalar::Num(a - wide), Scalar::Num(b + wide)));
            (range, held)
        }
        OwnedColumn::Integer(x) => {
            let x: Vec<i64> = x
                .iter()
                .filter(|v| **v != i32::MIN)
                .map(|v| i64::from(*v))
                .collect();
            let held = x.len();
            (of_whole(x, |v| Scalar::Num(v as f64)), held)
        }
        OwnedColumn::Date(x) => {
            let x: Vec<i64> = x
                .iter()
                .filter(|v| **v != i32::MIN)
                .map(|v| i64::from(*v))
                .collect();
            let held = x.len();
            (of_whole(x, Scalar::Date), held)
        }
        OwnedColumn::Character(x) => {
            let x: Vec<&str> = x.iter().flatten().collect();
            let more = if is_wide { "~" } else { "" };
            let range = x.iter().min().zip(x.iter().max()).map(|(a, b)| {
                let least = if is_wide { "" } else { a };
                (
                    Scalar::Str(least.to_string()),
                    Scalar::Str(format!("{b}{more}")),
                )
            });
            (range, x.len())
        }
        OwnedColumn::Logical(x) => {
            let x: Vec<bool> = x
                .cells()
                .iter()
                .filter(|v| **v != i32::MIN)
                .map(|v| *v == 1)
                .collect();
            let range = x.iter().min().zip(x.iter().max());
            (
                range.map(|(a, b)| (Scalar::Bool(*a), Scalar::Bool(*b))),
                x.len(),
            )
        }
        other => panic!("a column of the tests: {other:?}"),
    };
    match held {
        0 if n > 0 => CellBounds::all_missing(),
        _ => match range {
            Some((least, most)) => CellBounds::between(least, most).missing(Some(held < n)),
            None => CellBounds::default(),
        },
    }
}

/// A block that its bounds leave out holds no row that a filter keeps, for each condition
/// and each type; and the bounds leave out the blocks that they decide.
#[test]
fn a_block_that_its_bounds_leave_out_holds_no_row_of_a_filter() {
    use crate::rules::{ExprPlace, NoSession, parse};
    const NA: i32 = i32::MIN;
    let nan = f64::NAN;
    let missing = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
    let texts = [
        Some("ab"),
        Some("b"),
        None,
        Some("a"),
        Some("c"),
        Some("c"),
        Some("c"),
        Some("c"),
        None,
        None,
        None,
        None,
        Some("z"),
        Some("zz"),
        Some("é"),
        None,
    ];
    let columns = vec![
        OwnedColumn::Integer(vec![1, 2, 3, NA, 5, 5, 5, 5, NA, NA, NA, NA, 9, 10, 11, 12].into()),
        OwnedColumn::Double(
            vec![
                -0.0,
                0.5,
                nan,
                missing,
                5.0,
                5.0,
                5.0,
                5.0,
                nan,
                nan,
                missing,
                missing,
                1e9,
                2e9,
                f64::INFINITY,
                3.0,
            ]
            .into(),
        ),
        OwnedColumn::Character(texts.into_iter().collect()),
        OwnedColumn::Date(vec![0, 1, 2, NA, 30, 30, 30, 30, NA, NA, NA, NA, 90, 91, 92, 93].into()),
        OwnedColumn::Logical(
            LogicalColumn::new(vec![1, 1, NA, 1, 0, 0, 0, 0, NA, NA, NA, NA, 1, 0, 1, NA].into())
                .unwrap(),
        ),
    ];
    let names = Arc::new(ColumnNames::from_iter(["n", "x", "t", "d", "f"]));
    let x = Table::new(16, names, columns, Arc::new(TableMetadata::empty(5))).unwrap();
    let settings = Settings::default();
    let rule = |text: &str| parse(text, ExprPlace::Filter, &NoSession).unwrap();
    // Each condition, with the blocks of 4 rows that exact bounds keep.
    let cases = [
        ("n > 4", [false, true, false, true]),
        ("n >= 5", [false, true, false, true]),
        ("4 < n", [false, true, false, true]),
        ("n < 5", [true, false, false, false]),
        ("n <= 5", [true, true, false, false]),
        ("n == 5", [false, true, false, false]),
        ("n != 5", [true, false, false, true]),
        ("!(n == 5)", [true, false, false, true]),
        ("n in [4, 20]", [false, false, false, false]),
        ("n in [5, 20]", [false, true, false, false]),
        ("!(n in [5, 20])", [true, false, false, true]),
        ("x == 0", [true, false, true, false]),
        ("x > 5", [false, false, true, true]),
        ("!(x > 5)", [true, true, true, true]),
        ("is_missing(x)", [true, false, true, false]),
        ("!is_missing(x)", [true, true, true, true]),
        ("is_missing(n) || x > 5", [true, false, true, true]),
        ("n > 4 && x < 4", [false, false, false, true]),
        ("n < 4 && x > 4", [false, false, false, false]),
        ("t == \"b\"", [true, false, false, false]),
        ("t != \"c\"", [true, false, false, true]),
        ("t in [\"c\", \"d\"]", [false, true, false, false]),
        ("d >= \"1970-01-31\"", [false, true, false, true]),
        ("d == \"1970-01-15\"", [false, false, false, false]),
        ("f", [true, false, false, true]),
        ("!f", [false, true, false, true]),
        ("starts_with(t, \"z\") && n > 4", [false, true, false, true]),
        ("x + 1 > 5", [true, true, true, true]),
    ];
    let block = |k: usize| x.slice(k * 4..k * 4 + 4);
    // A block in which the condition can be missing is kept too, whose rows a filter refuses,
    // and left out where `??` decides them.
    let undecided = |text: &str, k| block(k).rows_shown(&rule(text), &settings).unwrap().1 > 0;
    let cases = cases.into_iter().flat_map(|(text, kept)| {
        let all = std::array::from_fn(|k| kept[k] || undecided(text, k));
        [(text.to_string(), all), (format!("{text} ?? false"), kept)]
    });
    for (text, expected) in cases {
        let rule = rule(&text);
        for is_wide in [false, true] {
            let blocks = x.blocks_where(
                &rule,
                4,
                |k, column| {
                    let at = x.names().iter().position(|n| n == column).unwrap();
                    bounds_of(&block(k).columns()[at], is_wide)
                },
                &Settings::default(),
            );
            let blocks = blocks.unwrap().unwrap_or_else(|| panic!("{text}"));
            for (k, kept) in blocks.iter().enumerate() {
                let found = block(k).rows_where(&rule, &settings);
                let is_empty = found.is_ok_and(|(rows, _)| rows.is_empty());
                assert!(*kept || is_empty, "{text}: block {k}, {is_wide}");
            }
            // `starts_with()` can be missing in a block of which the bounds say nothing.
            let is_exact = !text.starts_with("starts_with") || text.ends_with("?? false");
            if !is_wide && is_exact {
                assert_eq!(blocks, expected, "{text}");
            }
        }
        // Nothing known of a block leaves none out.
        let unknown = x.blocks_where(&rule, 4, |_, _| CellBounds::default(), &Settings::default());
        assert_eq!(unknown.unwrap(), Some(vec![true; 4]), "{text}");
    }
    // A condition that reads every row, or that can refuse one, leaves no block out.
    for text in [
        "n > mean(n)",
        "n + 1 > 5",
        "n > 4 && 1 / x > 2",
        "n > 4 && sqrt(x) > 2",
    ] {
        let blocks = x.blocks_where(
            &rule(text),
            4,
            |_, _| CellBounds::all_missing(),
            &Settings::default(),
        );
        assert_eq!(blocks.unwrap(), None, "{text}");
    }
    let refused = x.blocks_where(
        &rule("m > 4"),
        4,
        |_, _| CellBounds::default(),
        &Settings::default(),
    );
    let whole = x.filter(&rule("m > 4"), &settings);
    assert_eq!(refused.unwrap_err().code(), whole.unwrap_err().code());
}

/// `x ?? 0`, which fills the missing values of `x` in one pass, gives what the choice by
/// `is_missing(x)` gives, over a column and over calculations, `NaN` as itself.
#[test]
fn a_replaced_value_is_that_of_the_choice() {
    let cells = [
        1.0,
        f64::from_bits(crate::abi::NA_DOUBLE_BITS),
        f64::NAN,
        0.25,
        f64::INFINITY,
    ];
    let columns = vec![
        OwnedColumn::Double(cells.to_vec().into()),
        OwnedColumn::Integer(vec![1, 2, 3, i32::MIN, 5].into()),
    ];
    let names = Arc::new(ColumnNames::from_iter(["v", "k"]));
    let mut meta = TableMetadata::builder(columns.len());
    for c in &columns {
        meta.push(c.stored_type(), ColumnFacts::default());
    }
    let x = Table::new(5, names, columns, Arc::new(meta.finish())).unwrap();
    let kept = |text: &str| {
        let condition = parse(text, ExprPlace::Filter, &NoSession).expect(text);
        let made = x.rows_where(&condition, &Settings::default());
        made.expect(text).0
    };
    for of in ["v", "k", "v + k", "if k > 2 { v } else { missing }"] {
        for other in ["0.5", "max(k, skip_missing = true)"] {
            let replaced = format!("(({of}) ?? {other}) >= 0.5");
            let chosen = format!("(if is_missing({of}) {{ {other} }} else {{ {of} }}) >= 0.5");
            assert_eq!(kept(&replaced), kept(&chosen), "{replaced}");
        }
    }
    assert_eq!(kept("(v ?? 0.5) >= 0.5"), [0, 1, 4]);
}
