//! The mark `unique` of a column that no type declares, in every table made from its
//! table: it holds, or the call drops it or refuses.

use std::io::Cursor;
use std::sync::Arc;

use super::test_support::{made, snapshot};
use super::{
    Aggregate, Assignment, ColumnNames, ConvertOptions, ConvertedCells, Error, FactorColumn, Notes,
};
use super::{OwnedColumn, OwnedView, Settings, Table, Values};
use crate::access::ColumnFacts;
use crate::compiled::Snapshot;
use crate::hash::SensitiveMode;
use crate::ir::{ColumnDef, FieldDef, FieldType, Logic, TableDef};
use crate::memory::MemoryLimit;
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name::{Name, QualifiedName};
use crate::problem::{R8Syntax, RSyntax, Syntax};
use crate::r8d::{Reader, write};
use crate::rules::fault::ExprPlace;
use crate::rules::parse::parse;
use crate::rules::session::NoSession;
use crate::table::facts::{Fact, MARKED, Statement};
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

/// The open type `t::Visits` of the unique integers `id`, the doubles `dose`, and the
/// optional texts `code`, and `t::Plain`, which declares `id` and `code` without the mark
/// and `code` with a description.
fn types() -> Snapshot {
    let column = |name: &str, kind: ColumnKind, unique: bool, required: bool| ColumnDef {
        unique,
        required,
        ..ColumnDef::new(FieldDef::new(
            Name::new(name).unwrap(),
            kind.default_type().unwrap(),
        ))
    };
    let table = |name: &str, columns: Vec<ColumnDef>| TableDef {
        name: Name::new(name).unwrap(),
        description: String::new(),
        version: 1,
        columns,
        open: true,
        rules: Vec::new(),
        extensions: Default::default(),
    };
    let id = |unique: bool| column("id", ColumnKind::Integer, unique, true);
    let code = column("code", ColumnKind::Character, false, false);
    let mut described = code.clone();
    described.field.description = "The code".into();
    let dose = column("dose", ColumnKind::Double, false, true);
    snapshot([
        table("Visits", vec![id(true), dose, code]),
        table("Plain", vec![id(false), described]),
    ])
}

/// [`labs()`] as a value of `t::Visits`, whose column `key`, which no type declares, is
/// `code` under another name.
fn visits(docs: &Snapshot) -> Table {
    let s = Settings::default();
    let x = of(labs().rename(&["code"], &["key"], &s));
    let to = docs.table_type(&QualifiedName::parse("t::Visits").unwrap());
    of(x.convert(&to.unwrap(), &ConvertOptions::default(), &s))
}

/// A raven of some columns of a value marks those that the type declares `unique`.
#[test]
fn a_raven_marks_the_columns_that_the_type_declares_unique() {
    let (s, docs) = (Settings::default(), types());
    let x = visits(&docs);
    // The type states the mark of `id`.
    assert_unique(&x, &["key"]);
    let y = of(x.select(&["key", "id"], &s));
    assert_eq!(y.type_name().to_string(), "R8::Raven");
    assert_unique(&y, &["key", "id"]);
    assert_unique(&of(x.drop(&["id"], &s)), &["key"]);
    assert_unique(&of(x.index(&[2, 0], &["id", "arm"], &s)), &["id"]);
    assert_repeats(x.index(&[0, 0], &["id", "arm"], &s), "id");
    // A value of the type marks what the type does not declare alone.
    assert_unique(&of(x.drop(&["arm"], &s)), &["key"]);
}

/// A conversion keeps the marks of the columns that the type does not declare, and states
/// each that the type drops.
#[test]
fn a_conversion_states_the_mark_that_the_type_does_not_declare() {
    let (s, docs) = (Settings::default(), types());
    let to = |name: &str| {
        docs.table_type(&QualifiedName::parse(name).unwrap())
            .unwrap()
    };
    let convert = |x: &Table, name: &str| x.convert(&to(name), &ConvertOptions::default(), &s);
    let text = |notes: Notes, function: &str| {
        let replaced = notes.replaced.expect("what the type replaces");
        assert_eq!(replaced.function, function);
        replaced.record(&R8Syntax).unwrap().render(&R8Syntax)
    };
    let stated =
        "`id`: the mark `unique` is removed, since `t::Plain` declares the column without it";
    for x in [labs(), visits(&docs)] {
        let (y, notes) = convert(&x, "t::Plain").unwrap();
        assert!(text(notes, "R8::convert").contains(stated));
        let key = if x.names().find("key").first().is_some() {
            vec!["key"]
        } else {
            vec![]
        };
        assert_unique(&y, &key);
    }
    // A marked column needs no check under a type that declares it unique, and one that is
    // not marked is checked.
    let (_, notes) = convert(&labs(), "t::Visits").unwrap();
    let replaced = notes.replaced.unwrap().columns;
    let replaced: Vec<_> = replaced.iter().map(|c| c.column.as_str()).collect();
    assert_eq!(replaced, ["code"]);
    assert_repeats(convert(&raven(&[7, 7], &[None; 2], &[]), "t::Visits"), "id");
    // A rename to a declared name states the same.
    let x = visits(&docs);
    let (y, notes) = x.rename(&["key"], &["code"], &s).unwrap();
    assert_unique(&y, &[]);
    let text = text(notes, "R8::rename");
    assert!(
        text.contains("`code`: the mark `unique` is removed, since `t::Visits` declares"),
        "{text}"
    );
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
        let open = FieldType::FactorOpen { ordered: false };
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

/// `x` joined to `y` by `id`, in the kind `how`, where each row matches as `relationship`
/// states.
/// Levels that stay apart keep the values apart: those stated for a column, and new names of
/// them. Two levels of one name may make one value of two, so that the call drops the mark
/// and states it.
#[test]
fn a_call_on_levels_keeps_the_mark_where_the_levels_stay_apart() {
    let settings = Settings::default();
    let (x, notes) = labs()
        .set_levels("code", Some(&["z", "y", "x"]), &settings)
        .unwrap();
    assert_unique(&x, &["id", "code"]);
    assert!(notes.facts_dropped.function.is_none());
    let (x, notes) = x.set_levels("code", Some(&["x", "z"]), &settings).unwrap();
    assert_unique(&x, &["id", "code"]);
    assert!(notes.facts_dropped.function.is_none());
    let rename = |to: &[&str]| x.rename_levels("code", &["x", "z"], to, &settings);
    for to in [["a", "b"], ["z", "x"]] {
        let (x, notes) = rename(&to).unwrap();
        assert_unique(&x, &["id", "code"]);
        assert!(notes.facts_dropped.function.is_none());
    }
    let (x, notes) = rename(&["a", "a"]).unwrap();
    assert_unique(&x, &["id"]);
    let dropped = notes.facts_dropped.function.as_deref();
    assert_eq!(dropped, Some("R8::rename_levels"));
}

/// The cells of a conversion that a caller gives are checked, and drop or refuse the mark as
/// other cells do.
#[test]
fn converted_cells_of_a_caller_keep_no_mark_unchecked() {
    let same = OwnedColumn::Integer(vec![7, 7, 7].into());
    let id = Assignment {
        column: "id",
        values: Values::Converted(ConvertedCells::new(&same)),
        ty: None,
    };
    match labs().assign(&[id], &[], &Settings::default()) {
        Ok((x, _)) => assert!(!unique(&x).contains(&"id")),
        Err(e) => assert!(format!("{e:?}").contains("epeat"), "{e:?}"),
    }
}

fn joined(x: &Table, y: &Table, how: How, relationship: Relationship) -> Table {
    let call = Join::default().by(&["id"]).how(how).suffix_y("_y");
    of(x.join(y, &call.relationship(relationship), &Settings::default()))
}

/// A join keeps the marks of each table whose rows the call lets match one row at most.
#[test]
fn a_join_keeps_the_mark_of_a_table_whose_rows_it_holds_once() {
    use How::{Full, Inner, Left, Right};
    use Relationship::{ManyToMany, ManyToOne, OneToMany, OneToOne};
    let x = labs();
    let y = raven(&[2, 3, 4], &[Some("p"), Some("q"), None], &["id", "code"]);
    let both = &["id", "code", "code_y"][..];
    for how in [Left, Inner, Right, Full] {
        assert_unique(&joined(&x, &y, how, OneToOne), both);
        assert_unique(&joined(&x, &y, how, ManyToOne), &both[..2]);
        assert_unique(&joined(&x, &y, how, ManyToMany), &[]);
    }
    // The key shows the cells of `y` alone where every row has one.
    for (how, marked) in [
        (Left, &both[2..]),
        (Inner, &["id", "code_y"][..]),
        (Right, &["id", "code_y"]),
        (Full, &both[2..]),
    ] {
        assert_unique(&joined(&x, &y, how, OneToMany), marked);
    }
}

/// A key that shows the cells of both tables is unique where it is so in both, and is the
/// one key.
#[test]
fn a_key_of_both_tables_is_unique_where_each_holds_it_once() {
    let x = labs();
    let y = raven(&[4, 4], &[Some("p"), Some("q")], &["code"]);
    let made = joined(&x, &y, How::Full, Relationship::ManyToOne);
    assert_unique(&made, &["code"]);
    // Of two keys, a row of `y` that differs in `arm` holds an `id` of `x`.
    let y = raven(&[9, 1], &[Some("p"), Some("q")], &["id"]);
    let call = Join::default().by(&["id", "arm"]).suffix_y("_y");
    let call = call.how(How::Full).relationship(Relationship::OneToOne);
    let made = of(x.join(&y, &call, &Settings::default()));
    assert_eq!(made.rows(), 5);
    assert_unique(&made, &["code"]);
}

/// The columns that the types of two tables declare unique are marked in the raven that
/// their join, summary, and pivot give.
#[test]
fn a_raven_made_from_a_typed_table_marks_the_columns_that_its_type_declares_unique() {
    let (s, x) = (Settings::default(), visits(&types()));
    let count = expr("n()");
    let count = Aggregate {
        name: "n",
        expr: &count,
        ty: None,
    };
    assert_unique(&of(x.summarize(&[count], &["id"], &s)), &["id"]);
    let once = Relationship::OneToOne;
    let made = joined(&labs(), &x, How::Left, once);
    assert_unique(&made, &["id", "code", "key"]);
    // The join keeps the type of `x`, which states its mark, and marks the columns of `y`.
    let y = of(labs().select(&["id", "code"], &s));
    let y = of(y.rename(&["code"], &["other"], &s));
    let made = joined(&x, &y, How::Left, once);
    assert_eq!(made.type_name(), x.type_name());
    assert_unique(&made, &["key", "other"]);
    let made = joined(&x, &y, How::Full, once);
    assert_eq!(made.type_name().to_string(), "R8::Raven");
    assert_unique(&made, &["id", "key", "other"]);
}

/// A summary and a pivot hold each group once, so a key keeps its mark, and the columns
/// that they compute or spread have none.
#[test]
fn a_summary_and_a_pivot_keep_the_marks_of_their_keys() {
    let (s, x) = (Settings::default(), labs());
    let n = expr("n()");
    let count = |by: &[&str]| {
        let count = Aggregate {
            name: "n",
            expr: &n,
            ty: None,
        };
        of(x.summarize(&[count], by, &s))
    };
    assert_unique(&count(&["id"]), &["id"]);
    assert_unique(&count(&["arm", "code"]), &["code"]);
    assert_unique(&count(&["arm"]), &[]);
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
    assert_unique(&of(x.pivot(&call, None, &s)), &["id"]);
    let y = visits(&types());
    assert_unique(&of(y.pivot(&call, None, &s)), &["id"]);
}

/// An unpivot marks no column, and its message names the unique columns of the table.
#[test]
fn an_unpivot_names_the_unique_columns_whose_mark_it_leaves() {
    let s = Settings::default();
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
    let said = |x: &Table| {
        let (made, notes) = x.unpivot(&call, &s).unwrap();
        assert_unique(&made, &[]);
        let said = notes.diagnostics(&RSyntax).into_iter();
        said.map(|d| (d.code, d.headline)).collect::<Vec<_>>()
    };
    let message = |of: &str| {
        let text = format!(
            "The {of} values may repeat in the result, which has a row for every stacked column of each row of `x`."
        );
        vec![("unique_not_kept".into(), text)]
    };
    assert_eq!(
        said(&labs()),
        message("columns `id` and `code` are unique in `x`, and their")
    );
    assert_eq!(
        said(&visits(&types())),
        message("columns `id` and `key` are unique in `x`, and their")
    );
    assert_eq!(
        said(&raven(&[1, 2], &[None, None], &["id"])),
        message("column `id` is unique in `x`, and its")
    );
    assert_eq!(said(&raven(&[1], &[None], &[])), []);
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

fn states(marks: &[(&str, bool)]) -> Vec<Statement> {
    let state = |&(column, on): &(&str, bool)| Statement {
        column: column.to_string(),
        fact: Fact::Unique,
        text: on.then(|| MARKED.to_string()),
    };
    marks.iter().map(state).collect()
}

/// `x` with the columns `given` and the marks `marks`.
fn set(
    x: &Table,
    given: &[Assignment<'_>],
    marks: &[(&str, bool)],
) -> Result<(Table, Notes), Error> {
    x.assign_with_facts(given, &states(marks), &[], &Settings::default())
}

/// The text of the refusal in R8's syntax and in R's.
#[track_caller]
fn refused(made: Result<(Table, Notes), Error>) -> [String; 2] {
    let e = made.map(|made| unique(&made.0).join(", ")).unwrap_err();
    [&R8Syntax as &dyn Syntax, &RSyntax].map(|s| e.diagnostic(s).render(s))
}

/// A statement checks the cells of the column that it marks, those that the call gives
/// it included, and `false` removes the mark.
#[test]
fn a_statement_checks_and_marks_a_column_and_removes_the_mark() {
    let x = raven(&[1, 2, 2], &[Some("x"), None, None], &[]);
    let marked = of(set(&x, &[], &[("code", true)]));
    assert_unique(&marked, &["code"]);
    assert_unique(&of(set(&marked, &[], &[("code", true)])), &["code"]);
    assert_unique(&of(set(&marked, &[], &[("code", false)])), &[]);
    // Each repeated value is refused at its row, and the text names no mark to remove.
    for text in refused(set(&x, &[], &[("code", true), ("id", true)])) {
        assert!(text.contains("not_unique") && text.contains('2'), "{text}");
        assert!(!text.contains("removes the mark"), "{text}");
    }
    assert_repeats(set(&x, &[], &[("dose", true)]), "dose");
    assert_repeats(set(&x, &[], &[("arm", true)]), "arm");
    // The cells that the call gives and computes, in place and after the others.
    let id = OwnedColumn::Integer(vec![1, 2, 3].into());
    let same = OwnedColumn::Integer(vec![7; 3].into());
    for name in ["id", "new"] {
        let made = of(set(&x, &[cells(name, &id)], &[(name, true)]));
        assert_unique(&made, &[name]);
        assert_repeats(set(&x, &[cells(name, &same)], &[(name, true)]), name);
        let twice = expr("id * 2");
        let twice = Assignment {
            column: name,
            values: Values::Expr(&twice),
            ty: None,
        };
        assert_repeats(set(&x, &[twice], &[(name, true)]), name);
        // `id * 2` of the distinct integers.
        if name == "id" {
            assert_unique(&of(set(&made, &[twice], &[(name, true)])), &[name]);
        }
    }
    for text in refused(set(&x, &[], &[("cod", true)])) {
        assert!(text.contains("unknown_column"), "{text}");
    }
}

/// A repeated value of a column that one call marks `unique` and sensitive is withheld.
#[test]
fn a_repeated_value_of_a_column_marked_sensitive_is_withheld() {
    let x = raven(&[7001, 7001], &[Some("zq1"), Some("zq1")], &[]);
    let code = texts(&[Some("zq9"), Some("zq9")]);
    let call = |given: &[Assignment<'_>], column: &str, sensitive: bool| {
        let mut stated = states(&[(column, true)]);
        if sensitive {
            stated.push(Statement {
                fact: Fact::Sensitive,
                ..stated[0].clone()
            });
        }
        refused(x.assign_with_facts(given, &stated, &[], &Settings::default()))
    };
    for sensitive in [false, true] {
        let mut found = Vec::new();
        found.extend(call(&[], "id", sensitive));
        found.extend(call(&[], "code", sensitive));
        found.extend(call(&[cells("code", &code)], "code", sensitive));
        found.extend(call(&[cells("new", &code)], "new", sensitive));
        for text in found {
            assert!(text.contains("not_unique"), "{text}");
            let shown = text.contains("7001") || text.contains("zq");
            assert_eq!(shown, !sensitive, "{text}");
        }
    }
}

/// A call refused for the mark of a column of its table names the call that removes it.
#[test]
fn a_refusal_names_the_call_that_removes_the_mark() {
    let (s, x) = (Settings::default(), labs());
    let three = OwnedColumn::Integer(vec![3].into());
    let found = [
        refused(x.take(&[0, 0], &s)),
        refused(Table::bind(&[&x, &x], &s)),
        refused(x.write_cells(&[0], &[("id", &three)], &s)),
    ];
    for [r8, r] in found {
        assert!(
            r8.contains("set(x, unique = {id: false}) removes the mark"),
            "{r8}"
        );
        assert!(
            r.contains(r#"r8set(x, unique = c("id" = FALSE)) removes the mark"#),
            "{r}"
        );
    }
}

/// `set()` states the mark that it drops with the cells of a column, and the call that
/// states it again; a call that states the mark drops none.
#[test]
fn a_replacement_states_the_mark_that_it_drops() {
    let x = labs();
    let id = OwnedColumn::Integer(vec![4, 5, 6].into());
    let stated = |marks: &[(&str, bool)]| {
        let (_, notes) = set(&x, &[cells("id", &id)], marks).unwrap();
        let texts = notes.diagnostics(&R8Syntax);
        let texts: Vec<_> = texts.iter().map(|d| d.render(&R8Syntax)).collect();
        texts.join("\n")
    };
    let text = stated(&[]);
    let lost = "Replacing the column `id` removed its mark `unique`, so its values may repeat.";
    assert!(text.contains(lost), "{text}");
    assert!(
        text.contains("set(x, unique = {id: true}) checks the new values"),
        "{text}"
    );
    for on in [false, true] {
        assert_eq!(stated(&[("id", on)]), "");
    }
}

/// Tables that differ in the mark of a column do not bind.
#[test]
fn a_bind_refuses_columns_that_differ_in_the_mark() {
    let x = labs();
    let plain = raven(&[4], &[Some("y")], &["code"]);
    for (tables, value) in [([&x, &plain], "value 2"), ([&plain, &x], "the first value")] {
        for text in refused(Table::bind(&tables, &Settings::default())) {
            assert!(text.contains("Column `id` is"), "{text}");
            assert!(text.contains("unique in value 2"), "{text}");
            let way = format!("marks the column, where `x` is {value}");
            assert!(text.contains(&way), "{text}");
        }
    }
}
