use serde_json::json;

use super::*;
use crate::access::Json;
use crate::memory::{Budget, MemoryLimit};
use crate::rules::calc::Kind;
use crate::table::gather::{GatherColumn, GatherPositions};
use crate::table::owned::host::gathered;
use crate::table::owned::test_support::{ROWS, ZONE, assert_cells, assert_rows, every_kind};
use crate::table::owned::{FactorColumn, Settings};
use crate::validate::{RuleCache, validate_field_access};

fn unlimited() -> Budget<'static> {
    Budget::new("R8::filter", MemoryLimit::default())
}

/// The rows `rows` of `x`, taken on `threads` threads.
fn rows_of(x: &Table, rows: &[u32], threads: usize) -> Table {
    let settings = Settings {
        threads,
        ..Settings::default()
    };
    x.take(rows, &settings).unwrap().0
}

#[test]
fn rows_are_taken_from_every_kind_by_one_and_by_four_threads() {
    let x = every_kind(5_000);
    let rows: Vec<u32> = (0..ROWS).map(|i| (i * 7919 % 5_000) as u32).collect();
    for threads in [1, 4] {
        assert_rows(&rows_of(&x, &rows, threads), &x, &rows);
    }
}

#[test]
fn no_rows_give_empty_columns_of_the_same_kinds() {
    let x = every_kind(9);
    let none = rows_of(&x, &[], 4);
    let kinds = |t: &Table| {
        t.columns()
            .iter()
            .map(OwnedColumn::kind)
            .collect::<Vec<_>>()
    };
    assert_eq!((none.rows(), kinds(&none)), (0, kinds(&x)));
    assert_rows(&rows_of(&none, &[], 1), &x, &[]);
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
    let take = |bytes| {
        let column = |from| GatherColumn {
            from,
            positions: GatherPositions::Rows(&rows),
            fill: None,
        };
        let columns: Vec<_> = x.columns().iter().map(column).collect();
        gathered(&columns, &Budget::new("R8::join", limit(bytes)), 1)
    };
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
fn a_computed_column_has_the_cells_of_its_kind() {
    let column = |kind, data, zone: Option<&str>| {
        let computed = Computed {
            nan: None,
            compared: Vec::new(),
            kind,
            unit: None,
            data: Some(data),
            zone: zone.map(Box::from),
            levels: None,
            non_finite: None,
            sensitive: false,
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
            nan: None,
            compared: Vec::new(),
            kind: Kind::Date,
            unit: None,
            data: Some(Data::Date(vec![None, Some(days)])),
            zone: None,
            levels: None,
            non_finite: None,
            sensitive: false,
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
            nan: None,
            compared: Vec::new(),
            kind,
            unit: None,
            data: Some(data),
            zone: None,
            levels: None,
            non_finite: None,
            sensitive: false,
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
    let factor = FieldType::of_option(FieldType::Factor {
        levels: arms.into(),
        ordered: false,
    });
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
    let optional = crate::ir::build::with_missing(integer.clone(), true);
    let missing = column(dbl(f64::from_bits(NA_DOUBLE_BITS)), &optional).unwrap();
    assert_cells(&missing, &integers(i32::MIN).unwrap(), &[0]);
    let (ordered, missing) = (false, true);
    let open = crate::ir::build::with_missing(FieldType::FactorOpen { ordered }, missing);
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
