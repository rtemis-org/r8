//! The mark `unique` of a column that no type declares, in every table made from its
//! table: it holds, or the call drops it or refuses.

use std::io::Cursor;
use std::sync::Arc;

use super::test_support::{made, snapshot};
use super::{Aggregate, Assignment, ColumnNames, Error, FactorColumn, Notes};
use super::{OwnedColumn, OwnedView, Settings, Table, Values};
use crate::access::ColumnFacts;
use crate::hash::SensitiveMode;
use crate::ir::{FieldType, Logic};
use crate::memory::MemoryLimit;
use crate::metadata::TableMetadata;
use crate::problem::R8Syntax;
use crate::r8d::{Reader, write};
use crate::rules::fault::ExprPlace;
use crate::rules::parse::parse;
use crate::rules::session::NoSession;
use crate::table::facts::{Fact, Statement};
use crate::table::join::{How, Join, Relationship};
use crate::table::reshape::pivot::{MAX_COLUMNS, Pivot};
use crate::table::reshape::unpivot::Unpivot;
use crate::table::reshape::{Columns, RowOrder};
use crate::validate::{Options, RuleCache, check_access};

const NAMES: [&str; 4] = ["id", "code", "arm", "dose"];

/// The raven of the integers `id`, the texts `code`, of which `None` is a missing cell,
/// the open factor `arm` of the levels `A` and `B`, and the doubles `dose`, whose columns
/// `unique` are marked. The cells are not checked.
fn raven(id: &[i32], code: &[Option<&str>], unique: &[&str]) -> Table {
    let n = id.len();
    let levels = ["A", "B"].map(Box::from).into();
    let arm: Vec<i32> = (0..n).map(|i| 1 + (i % 2) as i32).collect();
    let columns = vec![
        OwnedColumn::Integer(id.to_vec().into()),
        texts(code),
        OwnedColumn::Factor(FactorColumn::new(arm.into(), levels, false).unwrap()),
        OwnedColumn::Double(vec![1.5; n].into()),
    ];
    let mut meta = TableMetadata::builder(columns.len());
    for c in &columns {
        meta.push(c.stored_type(), ColumnFacts::default());
    }
    let meta = meta.finish().with_unique(|i| unique.contains(&NAMES[i]));
    let names = Arc::new(ColumnNames::from_iter(NAMES));
    made(
        "R8::Raven",
        &snapshot([]),
        n,
        names,
        columns,
        Arc::new(meta),
    )
    .unwrap()
}

fn texts(cells: &[Option<&str>]) -> OwnedColumn {
    OwnedColumn::Character(cells.iter().copied().collect())
}

/// [`raven()`] of three rows, whose `id` and `code` are unique, one text missing.
fn labs() -> Table {
    raven(&[1, 2, 3], &[Some("x"), None, Some("z")], &["id", "code"])
}

fn of(made: Result<(Table, Notes), Error>) -> Table {
    made.unwrap().0
}

fn expr(text: &str) -> Logic {
    parse(text, ExprPlace::Calculation, &NoSession).unwrap()
}

/// The names of the columns of `x` that it marks `unique`.
fn unique(x: &Table) -> Vec<&str> {
    let marked = (0..x.columns().len()).filter(|&i| x.metadata().is_unique(i));
    marked.map(|i| x.names().get(i)).collect()
}

/// Checks that `x` marks the columns `columns`, and that it is valid.
#[track_caller]
fn assert_unique(x: &Table, columns: &[&str]) {
    assert_eq!(unique(x), columns);
    let found = problems(x);
    assert!(found.is_empty(), "{found:?}");
}

/// The codes of the problems of the whole table `x`, each with its place.
fn problems(x: &Table) -> Vec<(&'static str, String)> {
    let (view, cache) = (OwnedView::new(x), &mut RuleCache::new());
    let checked = check_access(
        view,
        x.type_name(),
        x.table_type(),
        cache,
        Options::default(),
    );
    let errors = checked.errors.into_iter();
    errors.map(|e| (e.code, e.path)).collect()
}

/// Checks that `made` is refused, since a value of the column `column` repeats.
#[track_caller]
fn assert_repeats(made: Result<(Table, Notes), Error>, column: &str) {
    let e = made.map(|made| unique(&made.0).join(", ")).unwrap_err();
    assert_eq!(e.code(), "value_problems");
    let text = e.diagnostic(&R8Syntax).render(&R8Syntax);
    assert!(text.contains(column), "{text}");
    assert!(text.contains("not_unique"), "{text}");
}

fn cells<'a>(column: &'a str, cells: &'a OwnedColumn) -> Assignment<'a> {
    Assignment {
        column,
        values: Values::Cells(cells),
        ty: None,
    }
}

/// The check of a table reads the mark of a column that no type declares, and missing
/// cells may repeat.
#[test]
fn a_table_whose_marked_column_repeats_a_value_is_invalid() {
    let some = [Some("x"), Some("x")];
    assert_eq!(problems(&raven(&[7, 7], &some, &[])), []);
    let found = problems(&raven(&[7, 7], &some, &["id", "code"]));
    let places: Vec<_> = found.iter().map(|(code, at)| (*code, &at[..])).collect();
    assert_eq!(places, [("not_unique", "/id/1"), ("not_unique", "/code/1")]);
    let missing = raven(&[i32::MIN; 2], &[None; 2], &["id", "code"]);
    assert_eq!(problems(&missing), []);
}

/// A result that holds each row at most once keeps the mark of each column that it
/// keeps, also without rows.
#[test]
fn rows_and_columns_that_are_kept_once_keep_the_mark() {
    let (s, x) = (Settings::default(), labs());
    let both = &["id", "code"];
    for y in [
        x.clone(),
        x.slice(1..3),
        x.to_codes().unwrap(),
        of(x.filter(&expr("id > 1"), &s)),
        of(x.filter(&expr("id > 9"), &s)),
        of(x.sort(&["code"], &["code"], &s)),
        of(x.take(&[2, 0], &s)),
        of(x.take(&[], &s)),
        of(x.drop(&["dose"], &s)),
    ] {
        assert_unique(&y, both);
    }
    assert_unique(&of(x.select(&["dose", "code"], &s)), &["code"]);
    assert_unique(&of(x.index(&[1, 0], &["arm", "id"], &s)), &["id"]);
    assert_unique(&of(x.rename(&["id"], &["key"], &s)), &["key", "code"]);
    let y = of(x.select(&["id"], &s));
    for how in [How::Semi, How::Anti] {
        let call = Join {
            how,
            ..Join::default().by(&["id"])
        };
        assert_unique(&of(x.join(&y, &call, &s)), both);
    }
}

/// A row that repeats is refused where the result keeps a marked column with a value
/// there, and a bind where two tables hold a value.
#[test]
fn rows_that_repeat_a_value_are_refused() {
    let (s, x) = (Settings::default(), labs());
    assert_repeats(x.take(&[0, 1, 0], &s), "id");
    assert_repeats(x.index(&[0, 0], &["dose", "code"], &s), "code");
    // The missing text may repeat, and an unmarked column.
    assert_unique(&of(x.index(&[1, 1], &["code"], &s)), &["code"]);
    assert_unique(&of(x.index(&[0, 0], &["dose", "arm"], &s)), &[]);
    let other = raven(&[4, 5], &[Some("y"), None], &["id", "code"]);
    let made = of(Table::bind(&[&x, &other], &s));
    assert_eq!(made.rows(), 5);
    assert_unique(&made, &["id", "code"]);
    assert_repeats(Table::bind(&[&x, &x], &s), "id");
    let other = raven(&[4], &[Some("z")], &["id", "code"]);
    assert_repeats(Table::bind(&[&x, &other], &s), "code");
}

/// A bind that combines the levels of a marked factor compares its labels.
#[test]
fn a_bind_compares_the_labels_of_a_marked_factor() {
    let s = Settings::default();
    let arm = |level: &str| {
        let levels = [level].map(Box::from).into();
        let x = OwnedColumn::Factor(FactorColumn::new(vec![1].into(), levels, false).unwrap());
        let mut meta = TableMetadata::builder(1);
        let open = FieldType::FactorOpen {
            ordered: false,
            missing: false,
        };
        meta.push(Some(open), ColumnFacts::default());
        let meta = Arc::new(meta.finish().with_unique(|_| true));
        Table::new(1, Arc::new(ColumnNames::from_iter(["arm"])), vec![x], meta).unwrap()
    };
    assert_unique(&of(Table::bind(&[&arm("A"), &arm("B")], &s)), &["arm"]);
    assert_repeats(Table::bind(&[&arm("A"), &arm("A")], &s), "arm");
}

/// A write of cells keeps the mark and checks the whole column; `set()` drops the mark
/// of the column that it replaces, in its place or not, and leaves the others.
#[test]
fn a_write_checks_a_marked_column_and_a_replacement_drops_its_mark() {
    let (s, x) = (Settings::default(), labs());
    let both = &["id", "code"];
    let write = |rows: &[u32], v: i32| {
        let v = OwnedColumn::Integer(vec![v].into());
        x.write_cells(rows, &[("id", &v)], &s)
    };
    assert_unique(&of(write(&[0], 9)), both);
    assert_repeats(write(&[0], 3), "id");
    assert_repeats(write(&[0, 1], 9), "id");
    assert_unique(&of(write(&[0, 1], i32::MIN)), both);
    let dose = OwnedColumn::Double(vec![2.5].into());
    assert_unique(&of(x.write_cells(&[0], &[("dose", &dose)], &s)), both);

    let id = OwnedColumn::Integer(vec![7, 7, 7].into());
    let dose = OwnedColumn::Double(vec![2.5; 3].into());
    let code = texts(&[Some("x"); 3]);
    let set = |given: &[Assignment<'_>]| of(x.assign(given, &[], &s));
    assert_unique(&set(&[cells("id", &id)]), &["code"]);
    assert_unique(&set(&[cells("dose", &dose)]), both);
    assert_unique(&set(&[cells("new", &dose)]), both);
    assert_unique(&set(&[cells("new", &dose), cells("code", &code)]), &["id"]);
    // A fact states nothing of the cells.
    let unit = Statement {
        column: "id".to_string(),
        fact: Fact::Description,
        text: Some("The patient".to_string()),
    };
    assert_unique(&of(x.assign_with_facts(&[], &[unit], &[], &s)), both);
}

/// The operations that make cells or repeat rows of a table by themselves give no mark.
#[test]
fn a_join_a_summary_and_a_reshape_give_no_mark() {
    let (s, x) = (Settings::default(), labs());
    let y = of(x.select(&["id", "dose"], &s));
    let call = Join::default()
        .by(&["id"])
        .relationship(Relationship::ManyToMany)
        .suffix_y("_y");
    assert_unique(&of(x.join(&y, &call, &s)), &[]);
    let n = expr("n()");
    let count = Aggregate {
        name: "n",
        expr: &n,
        ty: None,
    };
    assert_unique(&of(x.summarize(&[count], &["id"], &s)), &[]);
    let call = Unpivot {
        columns: Columns::One(&["dose"]),
        names_to: "name",
        values_to: Some("value"),
        labels: None,
        drop_missing: false,
        row_order: RowOrder::default(),
        memory_limit: MemoryLimit::Available,
        threads: 1,
    };
    assert_unique(&of(x.unpivot(&call, &s)), &[]);
    let call = Pivot {
        names_from: "arm",
        values_from: Some(&["dose"]),
        aggregates: None,
        by: Some(&["id"]),
        separator: "_",
        max_columns: MAX_COLUMNS,
        memory_limit: MemoryLimit::Available,
        threads: 1,
    };
    assert_unique(&of(x.pivot(&call, None, &s)), &[]);
}

/// A file keeps the mark, and a read refuses one whose cells break it.
#[test]
fn a_file_keeps_the_mark_and_a_read_checks_it() {
    let docs = snapshot([]);
    let read = |x: &Table| {
        let bytes = write(Vec::new(), OwnedView::new(x), x.type_name(), &docs).unwrap();
        Table::from_file(&mut Reader::open(Cursor::new(bytes))?, None, &docs)
    };
    assert_unique(&of(read(&labs())), &["id", "code"]);
    let broken = raven(&[7, 7], &[Some("x"), Some("y")], &["id"]);
    assert_repeats(read(&broken), "id");
}

/// A table that a host gives is stored with its marks, in the order of its type.
#[test]
fn a_copy_of_a_host_s_table_keeps_the_mark() {
    let x = labs();
    let copy = Table::copied(OwnedView::new(&x), Some(x.table_type().clone()), &[], true).unwrap();
    assert_unique(&copy, &["id", "code"]);
}

/// The equality and the hash of a table read no mark `unique`.
#[test]
fn equality_and_the_hash_leave_the_mark_out() {
    let s = Settings::default();
    let x = labs();
    let plain = raven(&[1, 2, 3], &[Some("x"), None, Some("z")], &[]);
    assert!(x == plain && x.metadata() != plain.metadata());
    let hash = |x: &Table| x.content_hash(SensitiveMode::Refuse, &s).unwrap();
    assert_eq!(hash(&x), hash(&plain));
}
