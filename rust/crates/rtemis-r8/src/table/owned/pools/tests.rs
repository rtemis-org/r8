use std::sync::Arc;

use serde_json::{Value, json};

use super::super::test_support::{made, snapshot};
use super::super::{ColumnNames, OwnedColumn, OwnedTable, OwnedView, Settings};
use super::*;
use crate::compiled::Snapshot;
use crate::hash::{HashOptions, content_hash};
use crate::ir::json::test_support::from_value;
use crate::ir::{Logic, TableDef};
use crate::memory::{Budget, MemoryLimit};
use crate::metadata::TableMetadata;
use crate::problem::RSyntax;
use crate::rules::NoLookup;
use crate::table::join::{How, Join, MustMatch, Relationship};
use crate::table::reshape::pivot::{MAX_COLUMNS, Pivot};
use crate::table::reshape::unpivot::Unpivot;
use crate::table::reshape::{Columns, RowOrder};

/// A column of the codes `codes` into `texts`, over at least twice as many cells.
fn over(codes: &[i32], texts: &[&str]) -> TextColumn {
    let x = TextColumn::from_dictionary(codes.to_vec(), texts).unwrap();
    assert!(x.codes().is_some());
    x
}

fn cells(x: &TextColumn) -> Vec<Option<String>> {
    x.iter().map(|t| t.map(String::from)).collect()
}

#[test]
fn columns_of_few_texts_share_one_pool_and_keep_their_cells() {
    let x = over(&[1, 2, NA_INTEGER, 3, 1, 2], &["a", "b", "c"]);
    let y = over(&[2, 1, 2, 1], &["c", "d"]);
    let z: TextColumn = [Some("d"), None, Some("")].into_iter().collect();
    let columns = [&x, &y, &z, &y.slice(1..3), &TextColumn::default()];
    let Pools::United(made) = pools(&columns, 100).unwrap() else {
        panic!("few texts");
    };
    for (y, x) in made.iter().zip(columns) {
        assert_eq!(cells(y), cells(x));
        assert!(y.shares_pool(&made[0]));
    }
    assert_eq!(made[0].pool_len(), 5, "a, b, c, d, and the empty text");
    assert!(matches!(pools(&columns, 9).unwrap(), Pools::Apart));
    let one = [&x, &x.slice(2..5)];
    assert!(matches!(pools(&one, 1).unwrap(), Pools::One));
    assert!(matches!(pools(&[&z], 100).unwrap(), Pools::Apart));
}

#[test]
fn many_new_texts_are_found_by_the_index() {
    let x = over(&[1, 2, 1, 2], &["t3", "t40"]);
    let given: Vec<String> = (0..50).map(|i| format!("t{}", i % 25)).collect();
    let y: TextColumn = given.iter().map(|t| Some(t.as_str())).collect();
    let Pools::United(made) = pools(&[&x, &y], 1000).unwrap() else {
        panic!("few texts");
    };
    assert_eq!((cells(&made[0]), cells(&made[1])), (cells(&x), cells(&y)));
    assert_eq!(made[0].pool_len(), 26, "`t3` once");
}

#[test]
fn a_text_takes_its_code_or_a_new_one() {
    let x = over(&[1, 2, 2, 1], &["a", "b"]);
    let (same, code) = with_text(&x, "b").unwrap();
    assert_eq!((code, same.shares_pool(&x)), (2, true));
    let (more, code) = with_text(&x, "c").unwrap();
    assert_eq!((code, more.pool_len(), cells(&more)), (3, 3, cells(&x)));
}

/// The type `t::Notes`, open: the integers `id`, the texts `name`, and the texts
/// `note`, of which a cell may be missing.
fn notes() -> Snapshot {
    let text = json!({"kind": "character"});
    let def: TableDef = from_value(
        json!({
            "name": "Notes", "version": 1, "open": true,
            "columns": [
                {"name": "id", "type": {"kind": "integer"}},
                {"name": "name", "type": text},
                {"name": "note", "type": {"kind": "option", "inner": text}},
            ],
        }),
        &NoLookup,
    )
    .unwrap();
    snapshot([def])
}

/// Rows of [`notes()`]: two for each `id` from `from`, named "a" and "b", whose
/// notes are the texts `texts` in turn, every seventh missing.
fn table(docs: &Snapshot, from: i32, rows: usize, texts: &[&str]) -> OwnedTable {
    let id: Vec<i32> = (0..rows as i32).map(|i| from + i / 2).collect();
    let name = (0..rows).map(|i| Some(["a", "b"][i % 2]));
    let note = (0..rows).map(|i| (i % 7 != 6).then(|| texts[i % texts.len()]));
    let columns = vec![
        OwnedColumn::Integer(id.into()),
        OwnedColumn::Character(name.collect()),
        OwnedColumn::Character(note.collect()),
    ];
    let names = Arc::new(ColumnNames::from_iter(["id", "name", "note"]));
    let meta = Arc::new(TableMetadata::empty(3));
    made("t::Notes", docs, rows, names, columns, meta).unwrap()
}

fn expr(v: Value) -> Logic {
    Logic::from_value(&v).unwrap()
}

/// The names of the operations, and the table that each makes of `x` and `y`.
fn made_of(x: &OwnedTable, y: &OwnedTable) -> Vec<(String, OwnedTable)> {
    let settings = Settings::default();
    let (x, y) = (x, y);
    let mut out: Vec<(String, OwnedTable)> = Vec::new();
    let mut keep = |name: &str, made: OwnedTable| out.push((name.into(), made));
    let rows: Vec<u32> = (0..x.rows() as u32).rev().step_by(3).collect();
    keep("take", x.take(&rows, &settings).unwrap().0);
    let is_a = expr(json!({"===": [{"val": ["name"]}, "a"]}));
    keep("filter", x.filter(&is_a, &settings).unwrap().0);
    keep(
        "sort",
        x.sort(&["note", "id"], &["note"], &settings).unwrap().0,
    );
    keep(
        "bind",
        OwnedTable::bind(&[x, y, x], &settings, &RSyntax).unwrap().0,
    );
    let new: TextColumn = [Some("new"), None].into_iter().collect();
    let held: TextColumn = [Some("t0")].into_iter().collect();
    for (name, cells) in [("write", new), ("write_held", held)] {
        let cells = OwnedColumn::Character(cells);
        for (form, cells) in [("", cells.clone()), ("_coded", in_codes(&cells))] {
            let made = x
                .write_cells(&[5, 1], &[("note", &cells)], &Settings::default())
                .unwrap()
                .0;
            keep(&format!("{name}{form}"), made);
        }
    }
    for how in [How::Left, How::Right, How::Inner, How::Full] {
        for by in ["id", "note"] {
            let call = Join {
                by: Some(&[by]),
                by_y: None,
                how,
                relationship: Relationship::ManyToMany,
                must_match: MustMatch::None,
                suffix_y: Some("_y"),
                memory_limit: MemoryLimit::default(),
                threads: 2,
                ordered: None,
            };
            keep(
                &format!("join {how:?} {by}"),
                x.join(y, &call, &Settings::default()).unwrap().0,
            );
        }
    }
    let wide = Pivot {
        names_from: "name",
        values_from: Some(&["note"]),
        aggregates: None,
        by: Some(&["id"]),
        separator: "_",
        max_columns: MAX_COLUMNS,
        memory_limit: MemoryLimit::default(),
        threads: 1,
    };
    keep(
        "pivot",
        x.pivot(&wide, None, &Settings::default()).unwrap().0,
    );
    // The second name of an `id` past the end has no cell, which the fill takes.
    let odd = x.slice(0..x.rows() - 1);
    let filled: TextColumn = [Some("filled")].into_iter().collect();
    let filled = OwnedColumn::Character(filled);
    for (form, fill) in [("", filled.clone()), ("_coded", in_codes(&filled))] {
        let made = odd
            .pivot(&wide, Some(&fill), &Settings::default())
            .unwrap()
            .0;
        keep(&format!("pivot_filled{form}"), made);
    }
    let long = Unpivot {
        columns: Columns::One(&["name", "note"]),
        names_to: "which",
        values_to: None,
        labels: None,
        drop_missing: true,
        row_order: RowOrder::default(),
        memory_limit: MemoryLimit::default(),
        threads: 1,
    };
    keep("unpivot", x.unpivot(&long, &Settings::default()).unwrap().0);
    let budget = Budget::new("R8::r8slice", MemoryLimit::default());
    keep("slice", x.take_range(3..9, &budget).unwrap());
    keep("compact", x.slice(3..9).to_compact(&budget).unwrap());
    out
}

fn in_codes(x: &OwnedColumn) -> OwnedColumn {
    match x {
        OwnedColumn::Character(x) => OwnedColumn::Character(x.to_codes().unwrap()),
        x => x.clone(),
    }
}

/// Every operation gives the same cells, the same hash, and the same bytes of a
/// file, whichever storage each table has.
#[test]
fn an_operation_gives_one_table_over_offsets_and_over_codes() {
    let docs = notes();
    let few = table(&docs, 0, 200, &["t0", "t1", "é", ""]);
    let more = table(&docs, 90, 40, &["t1", "other", "t0"]);
    let distinct: Vec<String> = (0..60).map(|i| format!("d{i}")).collect();
    let distinct: Vec<&str> = distinct.iter().map(String::as_str).collect();
    let distinct = table(&docs, 3, 60, &distinct);
    let tables = [&few, &more, &distinct];
    for (x, y) in tables.iter().flat_map(|x| tables.map(|y| (*x, y))) {
        let want = made_of(x, y);
        for (cx, cy) in [(true, false), (false, true), (true, true)] {
            let form = |x: &OwnedTable, codes| {
                if codes {
                    x.to_codes().unwrap()
                } else {
                    x.clone()
                }
            };
            let found = made_of(&form(x, cx), &form(y, cy));
            for ((name, want), (_, made)) in want.iter().zip(&found) {
                assert!(
                    made.columns() == want.columns(),
                    "{name}: {made:?}, {want:?}"
                );
                assert_eq!(made.type_name(), want.type_name());
                let ty = want.type_name();
                let hash = |x| content_hash(x, ty, &docs, &HashOptions::default());
                let file = |x| crate::r8d::write(Vec::new(), x, ty, &docs).unwrap();
                let (a, b) = (OwnedView::new(made), OwnedView::new(want));
                assert!(hash(a) == hash(b) && file(a) == file(b), "{name}");
            }
        }
    }
}

/// The rows of a table of codes are codes over its pool.
#[test]
fn an_extraction_shares_the_pool() {
    let docs = notes();
    let x = table(&docs, 0, 200, &["t0", "t1"]).to_codes().unwrap();
    let note = |x: &OwnedTable| match &x.columns()[2] {
        OwnedColumn::Character(x) => x.clone(),
        other => panic!("{other:?}"),
    };
    let rows: Vec<u32> = (0..100).collect();
    let made = x.take(&rows, &Settings::default()).unwrap().0;
    assert!(note(&made).shares_pool(&note(&x)));
}

/// A table of codes read as a value keeps them.
#[test]
fn a_table_of_the_table_keeps_the_codes() {
    let docs = notes();
    let x = table(&docs, 0, 200, &["t0", "t1"]).to_codes().unwrap();
    let ty = x.type_name();
    let options = crate::validate::Options::default();
    let made = OwnedTable::from_access(OwnedView::new(&x), ty, &docs, options);
    let made = made.unwrap().0;
    for (made, x) in made.columns().iter().zip(x.columns()).skip(1) {
        assert!(made == x && made.i32_slice() == x.i32_slice());
    }
}

/// A text that a filter leaves out stays in the pool that the result shares, and
/// neither a file nor the print of the result shows it.
#[test]
fn a_text_without_a_cell_leaves_neither_a_file_nor_a_print() {
    let docs = notes();
    let x = table(&docs, 0, 200, &["shown", "SECRET"])
        .to_codes()
        .unwrap();
    let other = expr(json!({"===": [{"val": ["note"]}, "shown"]}));
    let made = x.filter(&other, &Settings::default()).unwrap().0;
    let OwnedColumn::Character(note) = &made.columns()[2] else {
        panic!("a column of texts")
    };
    assert_eq!(note.pool_len(), 2, "the pool of both texts");
    let ty = made.type_name();
    let file = crate::r8d::write(Vec::new(), OwnedView::new(&made), ty, &docs).unwrap();
    let holds = |text: &str| file.windows(text.len()).any(|w| w == text.as_bytes());
    assert!(holds("shown") && !holds("SECRET"));
    assert!(!format!("{made:?}").contains("SECRET"));
}
