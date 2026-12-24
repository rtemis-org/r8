use serde_json::json;

use super::*;
use crate::access::{ColumnFacts, Json};
use crate::ir::{Bound, DoubleType, FieldDef, FieldType, TableDef};
use crate::memory::MemoryLimit;
use crate::rules::NoLookup;
use crate::rules::calc::{Kind, NoFunctions, OwnColumns, compute};
use crate::table::assign::{AssignCall, GivenColumn, assign};
use crate::table::convert::convert;
use crate::table::extract::{ExtractCall, extract};
use crate::table::gather::tests::panic_of;
use crate::table::owned::FactorColumn;
use crate::table::owned::table::raven;
use crate::table::owned::test_support::{made, snapshot, typed};
use crate::table::reshape::pivot::{Aggregate, MAX_COLUMNS, Pivot, aggregate, pivot};
use crate::table::reshape::{Columns, RowOrder, Unpivot, unpivot};
use crate::table::summary;
use crate::validate::{RuleCache, validate_field_access};

const ZONE: &str = "America/New_York";

/// A table of `n` rows and one column of each kind, two of texts, every
/// seventh cell missing.
fn every_kind(n: usize) -> OwnedTable {
    let cells = |f: fn(usize) -> i32| -> ArcSlice<i32> {
        let cell = |i| if i % 7 == 6 { i32::MIN } else { f(i) };
        (0..n).map(cell).collect::<Vec<_>>().into()
    };
    let instants = |by: i64| -> ArcSlice<i64> {
        let cell = |i| if i % 7 == 6 { i64::MIN } else { i as i64 * by };
        (0..n).map(cell).collect::<Vec<_>>().into()
    };
    let texts = |by: usize| -> OwnedColumn {
        let cell = |i: usize| (i % 7 != 6).then(|| &"ééé"[..2 * (i % by)]);
        OwnedColumn::Character((0..n).map(cell).collect())
    };
    let levels = ["low", "high"].map(Box::from).into();
    let zone = Some(Arc::from(ZONE));
    let columns = vec![
        OwnedColumn::Logical(LogicalColumn::new(cells(|i| i as i32 % 2)).unwrap()),
        OwnedColumn::Integer(cells(|i| i as i32)),
        OwnedColumn::Double((0..n).map(|i| i as f64 / 2.0).collect::<Vec<_>>().into()),
        texts(4),
        texts(3),
        OwnedColumn::Date(cells(|i| 18_000 + i as i32)),
        OwnedColumn::DateTime(DateTimeColumn::new(instants(1_000_000), zone).unwrap()),
        OwnedColumn::CivilDatetime(instants(60_000_000)),
        OwnedColumn::Factor(FactorColumn::new(cells(|i| 1 + i as i32 % 2), levels, true).unwrap()),
    ];
    let mut metadata = TableMetadata::builder(columns.len());
    for c in &columns {
        let ty = match c {
            OwnedColumn::DateTime(_) => crate::ir::build::posixct(Some(ZONE), false).ok(),
            OwnedColumn::Factor(f) => Some(FieldType::Factor {
                levels: f.levels().to_vec().into(),
                ordered: true,
                missing: true,
            }),
            _ => None,
        };
        metadata.push(ty, ColumnFacts::default());
    }
    let names = ["l", "i", "d", "t1", "t2", "day", "at", "civil", "f"];
    let names = Arc::new(ColumnNames::from_iter(names));
    OwnedTable::new(n, names, columns, Arc::new(metadata.finish()))
        .unwrap()
        .with_type(Of::Raven)
}

/// The table type that declares no column.
fn open() -> TableDef {
    TableDef {
        name: crate::name::Name::new("Open").unwrap(),
        description: String::new(),
        version: 1,
        columns: Vec::new(),
        open: true,
        rules: Vec::new(),
        extensions: Default::default(),
    }
}

fn unlimited() -> Budget<'static> {
    Budget::new("R8::filter", MemoryLimit::default())
}

/// Checks that the cells of `a` are those of `b` at `rows`, with the levels
/// and the zone of `b`.
fn assert_cells(a: &OwnedColumn, b: &OwnedColumn, rows: &[u32]) {
    fn at<T: Copy>(b: &[T], rows: &[u32]) -> Vec<T> {
        rows.iter().map(|&i| b[i as usize]).collect()
    }
    use OwnedColumn::*;
    match (a, b) {
        (Logical(a), Logical(b)) => assert_eq!(a.cells()[..], at(b.cells(), rows)),
        (Integer(a), Integer(b)) | (Date(a), Date(b)) => assert_eq!(a[..], at(b, rows)),
        (Double(a), Double(b)) => assert_eq!(a[..], at(b, rows)),
        (Character(a), Character(b)) => {
            let b = rows.iter().map(|&i| b.get(i as usize));
            assert!(a.len() == rows.len() && a.iter().eq(b));
        }
        (DateTime(a), DateTime(b)) => {
            assert_eq!(
                (&a.cells()[..], a.zone()),
                (&at(b.cells(), rows)[..], b.zone())
            );
        }
        (CivilDatetime(a), CivilDatetime(b)) => assert_eq!(a[..], at(b, rows)),
        (Factor(a), Factor(b)) => {
            assert_eq!(a.codes()[..], at(b.codes(), rows));
            assert_eq!((a.levels(), a.is_ordered()), (b.levels(), b.is_ordered()));
        }
        _ => panic!("{:?} and {:?}", a.kind(), b.kind()),
    }
}

/// Checks that the rows of `a` are those of `b` at `rows`.
fn assert_rows(a: &OwnedTable, b: &OwnedTable, rows: &[u32]) {
    assert_eq!(
        (a.rows(), a.columns().len()),
        (rows.len(), b.columns().len())
    );
    for (a, b) in a.columns().iter().zip(b.columns()) {
        assert_cells(a, b, rows);
    }
}

/// The rows of a table whose two columns of texts hold the cells from which a
/// gather takes threads.
const ROWS: usize = crate::table::gather::CELLS_FOR_THREADS / 2 + 1;

#[test]
fn rows_are_taken_from_every_kind_by_one_and_by_four_threads() {
    let x = every_kind(5_000);
    let rows: Vec<u32> = (0..ROWS).map(|i| (i * 7919 % 5_000) as u32).collect();
    for threads in [1, 4] {
        assert_rows(&x.take(&rows, &unlimited(), threads).unwrap(), &x, &rows);
    }
}

#[test]
fn no_rows_give_empty_columns_of_the_same_kinds() {
    let x = every_kind(9);
    let none = x.take(&[], &unlimited(), 4).unwrap();
    let kinds = |t: &OwnedTable| {
        t.columns()
            .iter()
            .map(OwnedColumn::kind)
            .collect::<Vec<_>>()
    };
    assert_eq!((none.rows(), kinds(&none)), (0, kinds(&x)));
    assert_rows(&none.take(&[], &unlimited(), 1).unwrap(), &x, &[]);
}

#[test]
fn a_position_outside_the_table_panics() {
    let x = every_kind(9);
    panic_of(|| drop(x.take(&[0, 9], &unlimited(), 1)));
    panic_of(|| drop(x.take(&[0, u32::MAX], &unlimited(), 1)));
    let bare = x.with_rows(9, Vec::new());
    panic_of(|| drop(bare.take(&[0, 9], &unlimited(), 1)));
}

#[test]
fn the_texts_of_the_new_columns_are_admitted_before_they_are_written() {
    let x = every_kind(2_000);
    let limit = |bytes: u64| MemoryLimit::of_number(bytes as f64).unwrap();
    let rows: Vec<u32> = (0..2_000).collect();
    let bytes: u64 = (x.columns().iter())
        .filter_map(|c| match c {
            OwnedColumn::Character(t) => Some(t.byte_lens().flatten().sum::<u64>()),
            _ => None,
        })
        .sum();
    // Logicals, integers, dates, and codes of 4 bytes a cell; doubles, date-times,
    // civil date-times, and the offsets of two columns of texts of 8, with a bit
    // a cell.
    let numbers = 2_000 * (4 * 4 + 5 * 8) + 2 * 250;
    let take = |bytes| x.take(&rows, &Budget::new("R8::filter", limit(bytes)), 1);
    assert!(take(numbers + bytes).is_ok());
    let refused = take(numbers + bytes - 1).unwrap_err();
    assert!(
        refused.need_text().contains("the texts of the new columns"),
        "{}",
        refused.need_text()
    );
    assert!(take(numbers - 1).is_err());
}

#[test]
fn a_join_that_keeps_the_rows_shares_the_columns_of_x() {
    use crate::table::join::{How, Join, MustMatch, Relationship, join};
    let (docs, x, y) = (snapshot([]), every_kind(9), every_kind(5));
    let call = Join {
        by: Some(&["i"]),
        by_y: None,
        how: How::Left,
        relationship: Relationship::ManyToMany,
        must_match: MustMatch::None,
        suffix_y: Some("_y"),
        memory_limit: MemoryLimit::default(),
        threads: 1,
        ordered: None,
    };
    let joined = |x: &OwnedTable, y: &OwnedTable| {
        let view = crate::table::owned::OwnedView::new;
        let joined = join(view(x), &open(), view(y), &open(), &call).unwrap();
        OwnedTable::from_join(&typed(x, &docs), y, joined, &unlimited(), 1).unwrap()
    };
    let made = joined(&x, &y);
    let (OwnedColumn::Double(a), OwnedColumn::Double(b)) = (&x.columns()[2], &made.columns()[2])
    else {
        panic!("a column of doubles")
    };
    assert!(std::ptr::eq(a.as_ptr(), b.as_ptr()));
    assert_eq!((made.rows(), made.columns().len()), (9, 17));
    let none = joined(&x.slice(0..0), &y);
    assert_eq!((none.rows(), none.columns().len()), (0, 17));
    // The rows of `y` that the join holds count toward the limit, and the one
    // message of the call is that of its budget.
    let made = |bytes: u64| {
        let view = crate::table::owned::OwnedView::new;
        let joined = join(view(&x), &open(), view(&y), &open(), &call).unwrap();
        let limit = MemoryLimit::of_number(bytes as f64).unwrap();
        let budget = Budget::new("R8::join", limit);
        let made = OwnedTable::from_join(&typed(&x, &docs), &y, joined, &budget, 1);
        made.map(|_| budget.share().is_some())
    };
    let need = (100..2_000).find(|&bytes| made(bytes).is_ok()).unwrap();
    assert!(made(need).unwrap());
    let refused = made(need - 1).unwrap_err().need_text();
    assert!(refused.contains(PAIRS), "{refused}");
}

#[test]
fn a_new_level_of_a_fill_makes_one_list_for_the_columns_of_a_source() {
    let x = every_kind(9);
    let (code, level) = (3, "none");
    let column = || GatherColumn {
        from: &x.columns()[8],
        positions: GatherPositions::Rows(&[0, u32::MAX]),
        fill: Some(crate::table::gather::Fill::NewLevel { code, level }),
    };
    let made = gathered(&[column(), column()], &unlimited(), 1).unwrap();
    let [OwnedColumn::Factor(a), OwnedColumn::Factor(b)] = &made[..] else {
        panic!("two factors")
    };
    assert_eq!((&a.codes()[..], a.levels().len()), (&[1, 3][..], 3));
    assert!(Arc::ptr_eq(a.levels(), b.levels()));
}

#[test]
fn an_unpivot_of_no_rows_and_of_several_threads() {
    let call = |threads| Unpivot {
        columns: Columns::One(&["t1", "t2"]),
        names_to: "name",
        values_to: None,
        labels: None,
        drop_missing: false,
        row_order: RowOrder::default(),
        memory_limit: MemoryLimit::default(),
        threads,
    };
    let long = |x: &OwnedTable, threads| {
        let view = crate::table::owned::OwnedView::new(x);
        let long = unpivot(view, &open(), &call(threads)).unwrap();
        OwnedTable::from_unpivot(x, long, &unlimited(), threads).unwrap()
    };
    let x = every_kind(ROWS);
    let every: Vec<u32> = (0..2 * ROWS as u32).collect();
    assert_rows(&long(&x, 4), &long(&x, 1), &every);
    assert_eq!((long(&x.slice(0..0), 4)).rows(), 0);
}

#[test]
fn a_computed_column_has_the_cells_of_its_kind() {
    let column = |kind, data, zone: Option<&str>| {
        let computed = Computed {
            kind,
            unit: None,
            data: Some(data),
            zone: zone.map(Box::from),
            non_finite: None,
        };
        OwnedColumn::from_computed(computed, "x", None, false).unwrap()
    };
    let same = |kind, data, zone, want: OwnedColumn| {
        let rows: Vec<u32> = (0..want.len() as u32).collect();
        assert_cells(&column(kind, data, zone), &want, &rows);
    };
    let text = |t: &str| Some(t.to_string());
    let flags = LogicalColumn::new(vec![1, i32::MIN, 0].into()).unwrap();
    let data = Data::Logical(vec![Some(true), None, Some(false)]);
    same(Kind::Logical, data, None, OwnedColumn::Logical(flags));
    let want = OwnedColumn::Integer(vec![3, i32::MIN].into());
    same(
        Kind::Integer,
        Data::Integer(vec![Some(3), None]),
        None,
        want,
    );
    let want = OwnedColumn::Double(vec![0.5, f64::INFINITY].into());
    same(
        Kind::Double,
        Data::Double(vec![0.5, f64::INFINITY]),
        None,
        want,
    );
    let want = OwnedColumn::Character([Some("é"), None, Some("")].into_iter().collect());
    let data = Data::Character(vec![text("é"), None, text("")]);
    same(Kind::Character, data, None, want);
    let want = OwnedColumn::Date(vec![-1, i32::MIN].into());
    same(Kind::Date, Data::Date(vec![Some(-1), None]), None, want);
    let zoned = DateTimeColumn::new(vec![5, i64::MIN].into(), Some(Arc::from(ZONE))).unwrap();
    let data = Data::DateTime(vec![Some(5), None]);
    same(
        Kind::DateTime,
        data,
        Some(ZONE),
        OwnedColumn::DateTime(zoned),
    );
    let want = OwnedColumn::CivilDatetime(vec![i64::MIN, 5].into());
    same(Kind::Civil, Data::Civil(vec![None, Some(5)]), None, want);
}

#[test]
fn a_computed_date_beyond_an_i32_is_refused() {
    for days in [i64::from(i32::MIN), i64::from(i32::MAX) + 1] {
        let computed = Computed {
            kind: Kind::Date,
            unit: None,
            data: Some(Data::Date(vec![None, Some(days)])),
            zone: None,
            non_finite: None,
        };
        let refused = OwnedColumn::from_computed(computed, "x", None, false).unwrap_err();
        let TableError::Invalid(e) = refused else {
            panic!("{refused:?}")
        };
        assert_eq!(
            (e.len(), e[0].code, &*e[0].path),
            (1, "invalid_date", "/x/1")
        );
    }
}

/// Each pair of kinds that [`ColumnKind::admits()`] converts has the outcome of
/// the validator over the same cells as JSON; every other pair is refused.
#[test]
fn a_computed_column_takes_the_storage_of_the_type_that_the_call_states() {
    let column = |(kind, data), ty| {
        let computed = Computed {
            kind,
            unit: None,
            data: Some(data),
            zone: None,
            non_finite: None,
        };
        OwnedColumn::from_computed(computed, "x", Some(ty), false)
    };
    let int = |v| (Kind::Integer, Data::Integer(vec![Some(v)]));
    let dbl = |v| (Kind::Double, Data::Double(vec![v]));
    let text = |t: &str| (Kind::Character, Data::Character(vec![Some(t.into())]));
    let integers = |v: i32| Some(OwnedColumn::Integer(vec![v].into()));
    let three = Some(OwnedColumn::Double(vec![3.0].into()));
    let arms = ["a", "b"].map(Box::from);
    let b = FactorColumn::new(vec![2].into(), arms.clone().into(), false).unwrap();
    let factor = FieldType::Factor {
        levels: arms.into(),
        ordered: false,
        missing: true,
    };
    let integer = FieldType::Integer(Default::default());
    let double = FieldType::Double(Default::default());
    let (max, above) = (2_147_483_647.0, 2_147_483_648.0);
    for (data, cell, ty, want) in [
        (int(3), json!(3), &double, three),
        (dbl(-3.0), json!(-3.0), &integer, integers(-3)),
        (dbl(max), json!(max), &integer, integers(i32::MAX)),
        (dbl(above), json!(above), &integer, None),
        (dbl(1.5), json!(1.5), &integer, None),
        (dbl(f64::NAN), json!("NaN"), &integer, None),
        (
            text("b"),
            json!(["b"]),
            &factor,
            Some(OwnedColumn::Factor(b)),
        ),
        (text("c"), json!(["c"]), &factor, None),
    ] {
        let cache = &mut RuleCache::new();
        let errors = validate_field_access(Json::new(&cell), ty, &NoLookup, cache);
        assert_eq!(errors.is_empty(), want.is_some(), "{cell}: {errors:?}");
        match (column(data, ty), want) {
            (Ok(made), Some(want)) => assert_cells(&made, &want, &[0]),
            (Err(TableError::Invalid(_)), None) => {}
            (made, _) => panic!("{cell}: {made:?}"),
        }
    }
    let optional = crate::ir::build::with_na(integer.clone(), true);
    let missing = column(dbl(f64::from_bits(NA_DOUBLE_BITS)), &optional).unwrap();
    assert_cells(&missing, &integers(i32::MIN).unwrap(), &[0]);
    let (ordered, missing) = (false, true);
    let open = FieldType::FactorOpen { ordered, missing };
    let zoned = crate::ir::build::posixct(Some(ZONE), false).unwrap();
    let instant = (Kind::DateTime, Data::DateTime(vec![Some(1)]));
    for (data, ty) in [
        (text("a"), &open),
        (int(1), &FieldType::Date),
        (instant, &zoned),
    ] {
        assert!(
            matches!(column(data, ty), Err(TableError::Invalid(_))),
            "{ty:?}"
        );
    }
}

/// An aggregate that is missing over the rows of a cell is refused under a type
/// that takes no missing cell, as the validator words it.
#[test]
fn an_aggregate_of_a_pivot_keeps_its_stated_type() {
    let columns = vec![
        OwnedColumn::Character([Some("u"), Some("u")].into_iter().collect()),
        OwnedColumn::Integer(vec![1, i32::MIN].into()),
    ];
    let mut metadata = TableMetadata::builder(2);
    (0..2).for_each(|_| metadata.push(None, ColumnFacts::default()));
    let names = Arc::new(ColumnNames::from_iter(["name", "value"]));
    let x = OwnedTable::new(2, names, columns, Arc::new(metadata.finish())).unwrap();
    let view = OwnedView::new(&x);
    let expr = serde_json::from_value(json!({"max": [{"val": ["value"]}]})).unwrap();
    let integer = FieldType::Integer(Default::default());
    let made = |ty: &FieldType, sensitive| {
        let entry = Aggregate {
            name: "most",
            expr: &expr,
            ty: Some(ty),
        };
        let call = Pivot {
            names_from: "name",
            values_from: None,
            aggregates: Some(&[entry]),
            by: Some(&[]),
            separator: "_",
            max_columns: MAX_COLUMNS,
            memory_limit: MemoryLimit::Available,
            threads: 1,
        };
        let p = pivot(view, &open(), &call, None, &NoLookup).unwrap();
        let (none, own) = (&NoFunctions, &mut OwnColumns);
        let over = aggregate(view, &open(), &p, &call, &NoLookup, none, own).unwrap();
        let mut over = over.columns.into_iter();
        let over = OwnedColumn::from_computed(over.next().unwrap(), "most", Some(ty), sensitive)?;
        let made = OwnedTable::from_pivot(&x, p, &[over], &[], None, &unlimited(), 1);
        Ok::<_, TableError>(made?)
    };
    let Err(TableError::Invalid(found)) = made(&integer, false) else {
        panic!("a missing cell is refused")
    };
    let want = "`/most/0` must be a value; found a missing value.";
    assert_eq!((found.len(), &*found[0].message), (1, want));
    let optional = crate::ir::build::with_na(integer, true);
    let made = made(&optional, true).unwrap();
    assert_cells(
        &made.columns()[0],
        &OwnedColumn::Integer(vec![i32::MIN].into()),
        &[0],
    );
}

/// `fill`, a text, takes the code of its level in the columns of an aggregate
/// of a factor type.
#[test]
fn the_fill_of_an_aggregate_of_a_factor_type_is_a_level() {
    let text = |t: [&str; 2]| OwnedColumn::Character(t.into_iter().map(Some).collect());
    let columns = vec![OwnedColumn::Integer(vec![1, 2].into()), text(["a", "b"])];
    let mut metadata = TableMetadata::builder(2);
    (0..2).for_each(|_| metadata.push(None, ColumnFacts::default()));
    let names = Arc::new(ColumnNames::from_iter(["id", "name"]));
    let x = OwnedTable::new(2, names, columns, Arc::new(metadata.finish())).unwrap();
    let view = OwnedView::new(&x);
    let expr = serde_json::from_value(json!({"first": [{"val": ["name"]}]})).unwrap();
    let ty = FieldType::Factor {
        levels: ["b", "a"].map(Box::from).into(),
        ordered: false,
        missing: false,
    };
    let entry = Aggregate {
        name: "most",
        expr: &expr,
        ty: Some(&ty),
    };
    let call = Pivot {
        names_from: "name",
        values_from: None,
        aggregates: Some(&[entry]),
        by: Some(&["id"]),
        separator: "_",
        max_columns: MAX_COLUMNS,
        memory_limit: MemoryLimit::Available,
        threads: 1,
    };
    let fill = OwnedColumn::Character([Some("b")].into_iter().collect());
    let cell = OwnedView::of_cell(&fill, 0);
    let p = pivot(view, &open(), &call, Some(cell), &NoLookup).unwrap();
    let (none, own) = (&NoFunctions, &mut OwnColumns);
    let over = aggregate(view, &open(), &p, &call, &NoLookup, none, own).unwrap();
    let over = over.columns.into_iter().next().unwrap();
    let over = OwnedColumn::from_computed(over, "most", Some(&ty), false).unwrap();
    let made = OwnedTable::from_pivot(&x, p, &[over], &[], Some(&fill), &unlimited(), 1).unwrap();
    let codes = |i: usize| match &made.columns()[i] {
        OwnedColumn::Factor(f) => f.codes().to_vec(),
        c => panic!("{:?}", c.kind()),
    };
    assert_eq!((codes(1), codes(2)), (vec![2, 1], vec![1, 1]));
}

/// A summary of the core refuses a missing aggregate under a type that takes
/// none, as a pivot does, and gives one row without keys.
#[test]
fn a_summary_keeps_its_stated_type() {
    let x = every_kind(9);
    let view = OwnedView::new(&x);
    let expr = serde_json::from_value(json!({"max": [{"val": ["i"]}]})).unwrap();
    let made = |by: &[&str], ty: FieldType| {
        let (none, types) = (&NoFunctions, [Some(ty.clone())]);
        let out = compute(
            view,
            &open(),
            by,
            &[&expr],
            &types,
            &NoLookup,
            none,
            true,
            1,
        )
        .unwrap();
        let first = out.groups.map_or(Vec::new(), |g| g.first);
        let c = out.columns.into_iter().next().unwrap();
        let column = summary::Computed {
            name: "most",
            from: None,
            ty: ty.clone(),
            stated: true,
            unit: None,
        };
        let c = OwnedColumn::from_computed(c, "most", Some(&ty), false)?;
        let at = |keys: &[&str]| keys.iter().map(|k| x.names().find(k).first()).collect();
        let s = Summary::of(view, &open(), x.metadata(), &at, by, [column]);
        let made = OwnedTable::from_summary(&x, s, &first, vec![c], &unlimited(), 1);
        Ok::<_, TableError>(made?)
    };
    let integer = FieldType::Integer(Default::default());
    for by in [&["t1", "f"][..], &[]] {
        let Err(TableError::Invalid(found)) = made(by, integer.clone()) else {
            panic!("a missing cell is refused")
        };
        assert_eq!(found[0].code, "missing_value");
        let optional = crate::ir::build::with_na(integer.clone(), true);
        let made = made(by, optional).unwrap();
        assert_eq!(made.columns().len(), by.len() + 1);
        assert_eq!(made.rows() == 1, by.is_empty());
    }
}

/// An extract of every row shares the columns of `x`, and one of some rows is a
/// raven of the columns kept.
#[test]
fn an_extract_shares_the_columns_of_every_row() {
    let x = every_kind(9);
    let docs = snapshot([]);
    let ty = raven().clone();
    let made = |rows: Rows<'_>| {
        let position = |n: &str| x.names().find(n).first();
        let name_at = |i: usize| Cow::Owned(x.names().get(i).to_string());
        let (meta, at) = (x.metadata(), &[8, 2]);
        let call = ExtractCall::Select;
        let e = extract(
            &open(),
            &ty,
            &docs,
            meta,
            &position,
            &name_at,
            at,
            rows,
            call,
        );
        OwnedTable::from_extract(&typed(&x, &docs), e.unwrap(), rows, &unlimited(), 1).unwrap()
    };
    let doubles = |t: &OwnedTable, i: usize| match &t.columns()[i] {
        OwnedColumn::Double(c) => c.as_ptr(),
        c => panic!("{:?}", c.kind()),
    };
    let all = made(Rows::Every);
    assert_eq!(all.names().iter().collect::<Vec<_>>(), ["f", "d"]);
    assert_eq!((all.rows(), doubles(&all, 1)), (9, doubles(&x, 2)));
    let some = made(Rows::Once(&[4, 0]));
    assert_cells(&some.columns()[0], &x.columns()[8], &[4, 0]);
    assert_cells(&some.columns()[1], &x.columns()[2], &[4, 0]);
}

/// A rename shares every column but one that takes a declared name in another
/// storage, which it stores as declared, with the validator's change; it refuses
/// a cell that the declaration does not take, and the memory of the new column.
#[test]
fn a_rename_stores_a_column_as_the_name_that_it_takes_declares() {
    let x = every_kind(7);
    let meta = x.metadata();
    let budget = Budget::new("R8::rename", MemoryLimit::default());
    let made = |def: &TableDef, to: &str, budget: &Budget<'_>| {
        let columns = None;
        let meta = TableMetadata::clone(meta);
        let docs = snapshot([def.clone()]);
        let ty = QualifiedName::parse("t::Open").unwrap();
        let x = x.clone().with_type(Of::registered(&ty, &docs).unwrap());
        let renamed = Renamed { columns, meta };
        OwnedTable::from_rename(&typed(&x, &docs), renamed, &[1], &[to], budget)
    };
    let (y, changes) = made(&open(), "count", &budget).unwrap();
    assert!(changes.is_empty());
    assert_eq!(
        y.names().iter().take(3).collect::<Vec<_>>(),
        ["l", "count", "d"]
    );
    let (OwnedColumn::Integer(a), OwnedColumn::Integer(b)) = (&x.columns()[1], &y.columns()[1])
    else {
        panic!("two columns of integers")
    };
    assert_eq!(a.as_ptr(), b.as_ptr());
    let declared = |ty: DoubleType| {
        let w = crate::name::Name::new("w").unwrap();
        let columns = vec![ColumnDef::new(FieldDef::new(
            w,
            crate::ir::build::with_na(FieldType::Double(ty), true),
        ))];
        TableDef { columns, ..open() }
    };
    let (y, changes) = made(&declared(DoubleType::default()), "w", &budget).unwrap();
    let want = a.iter().map(|&v| match v {
        i32::MIN => f64::from_bits(NA_DOUBLE_BITS),
        v => f64::from(v),
    });
    assert_eq!(
        y.columns()[1],
        OwnedColumn::Double(want.collect::<Vec<_>>().into())
    );
    assert_eq!(changes.len(), 1);
    assert_eq!(
        (changes[0].code, &*changes[0].path),
        ("stored_as_double", "/w")
    );
    let bounded = DoubleType {
        lower: Some(Bound {
            value: 1e9,
            exclusive: false,
        }),
        ..Default::default()
    };
    let refused = made(&declared(bounded), "w", &budget).unwrap_err();
    assert!(
        matches!(&refused, TableError::Invalid(e) if e[0].code == "below_min"),
        "{refused:?}"
    );
    let none = Budget::new("R8::rename", MemoryLimit::Bytes(1));
    let refused = made(&declared(DoubleType::default()), "w", &none).unwrap_err();
    assert!(matches!(refused, TableError::Memory(_)), "{refused:?}");
}

/// A write of `d` of a table that declares it a double: integers are stored as
/// doubles within the budget, the other columns are shared, and every column that
/// its type refuses is reported.
#[test]
fn an_assign_stores_the_given_columns_as_declared() {
    let double = |name: &str, lower: f64| {
        let bound = Bound {
            value: lower,
            exclusive: false,
        };
        let ty = DoubleType {
            lower: Some(bound),
            ..Default::default()
        };
        let name = crate::name::Name::new(name).unwrap();
        ColumnDef::new(FieldDef::new(name, FieldType::Double(ty)))
    };
    let def = TableDef {
        columns: vec![double("d", 0.0), double("e", 0.0)],
        ..open()
    };
    let doubles = |x: [f64; 2]| OwnedColumn::Double(x.to_vec().into());
    let integers = |x: [i32; 2]| OwnedColumn::Integer(x.to_vec().into());
    let name = QualifiedName::parse("t::Open").unwrap();
    let names = Arc::new(ColumnNames::from_iter(["d", "e"]));
    let columns = vec![doubles([1.0, 2.0]), doubles([3.0, 4.0])];
    let meta = Arc::new(TableMetadata::empty(2));
    let docs = snapshot([def.clone()]);
    let x = made("t::Open", &docs, 2, names, columns, meta).unwrap();
    let made = |given: &[(&str, OwnedColumn)], bytes: u64| {
        let asked: Vec<GivenColumn<'_>> = given
            .iter()
            .map(|(name, _)| GivenColumn {
                name,
                ..Default::default()
            })
            .collect();
        let a = assign(
            &def,
            &name,
            x.metadata(),
            &|n| x.names().find(n).first(),
            &|i| x.names().get(i).to_string().into(),
            &|i| Some(def.columns[i].ty.clone()),
            &asked,
            true,
            false,
            AssignCall::Write,
        );
        let budget = Budget::new("R8::set", MemoryLimit::Bytes(bytes));
        OwnedTable::from_assign(&typed(&x, &docs), a.unwrap(), given, &budget)
    };
    let (y, changes) = made(&[("d", integers([5, 6]))], 16).unwrap();
    assert_eq!(y.columns(), [doubles([5.0, 6.0]), doubles([3.0, 4.0])]);
    assert!(Arc::ptr_eq(y.metadata(), x.metadata()));
    let (OwnedColumn::Double(a), OwnedColumn::Double(b)) = (&x.columns()[1], &y.columns()[1])
    else {
        panic!("two columns of doubles")
    };
    assert_eq!(a.as_ptr(), b.as_ptr());
    let codes = |c: &[Change]| c.iter().map(|c| c.code).collect::<Vec<_>>();
    assert_eq!(codes(&changes), ["stored_as_double"]);
    let over = made(&[("d", integers([5, 6]))], 15);
    assert!(matches!(over, Err(TableError::Memory(_))));
    let refused = made(&[("e", doubles([-1.0, 1.0])), ("d", integers([1, -2]))], 16);
    match refused {
        Err(TableError::Invalid(e)) => {
            let at: Vec<_> = e.iter().map(|e| (&*e.path, e.code)).collect();
            assert_eq!(at, [("/d/1", "below_min"), ("/e/0", "below_min")]);
        }
        other => panic!("{other:?}"),
    }
}

/// A raven of `note`, `w`, and `id` converts to a type that declares `id` and
/// `w`: the declared columns lead, `w` is stored as doubles, and the others are
/// shared; a table without a required column does not convert.
#[test]
fn a_conversion_stores_and_orders_the_declared_columns() {
    let column = |name: &str, ty: FieldType| {
        let field = FieldDef::new(crate::name::Name::new(name).unwrap(), ty);
        let mut c = ColumnDef::new(field);
        c.required = true;
        c
    };
    let to = TableDef {
        columns: vec![
            column("id", FieldType::Integer(Default::default())),
            column("w", FieldType::Double(Default::default())),
        ],
        ..open()
    };
    let name = QualifiedName::parse("t::Open").unwrap();
    let integers = |x: [i32; 2]| OwnedColumn::Integer(x.to_vec().into());
    let columns = [integers([7, 8]), integers([1, 2]), integers([3, 4])];
    let converted = |n: usize| {
        let names = ["note", "w", "id"];
        let held = Arc::new(ColumnNames::from_iter(names[..n].iter().copied()));
        let meta = Arc::new(TableMetadata::empty(n));
        let x = OwnedTable::new(2, held, columns[..n].to_vec(), meta).unwrap();
        let ty = |_| Some(Cow::Owned(FieldType::Integer(Default::default())));
        let c = convert(&open(), x.metadata(), &names[..n], &ty, &to, "t::Open");
        let made = OwnedTable::from_convert(&x, c, &name, &snapshot([to.clone()]), &unlimited());
        made.map(|(y, changes)| (x, y, changes))
    };
    let (x, y, changes) = converted(3).unwrap();
    assert_eq!(y.names().iter().collect::<Vec<_>>(), ["id", "w", "note"]);
    let w = OwnedColumn::Double(vec![1.0, 2.0].into());
    assert_eq!(y.columns(), [integers([3, 4]), w, integers([7, 8])]);
    let cells = |x: &OwnedTable, i: usize| x.columns()[i].i32_slice().unwrap().as_ptr();
    assert_eq!((cells(&x, 0), cells(&x, 2)), (cells(&y, 2), cells(&y, 0)));
    assert_eq!(y.type_name(), Some(&name));
    assert_eq!(changes.len(), 1);
    assert_eq!(
        (changes[0].code, &*changes[0].path),
        ("stored_as_double", "/w")
    );
    assert!(matches!(converted(2), Err(TableError::Parts(_))));
}
