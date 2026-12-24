use super::*;
use crate::access::ColumnFacts;
use crate::ir::FieldType;
use crate::memory::MemoryLimit;
use crate::rules::calc::Kind;
use crate::table::gather::tests::panic_of;
use crate::table::owned::FactorColumn;
use crate::table::reshape::{Columns, RowOrder, Unpivot, unpivot};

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
    OwnedTable::new(None, n, names, columns, Arc::new(metadata.finish())).unwrap()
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
    let (x, y) = (every_kind(9), every_kind(5));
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
        OwnedTable::from_join(x, &open(), y, joined, &unlimited(), 1).unwrap()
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
        let made = OwnedTable::from_join(&x, &open(), &y, joined, &budget, 1);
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
        OwnedColumn::from_computed(computed).unwrap()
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
        let refused = OwnedColumn::from_computed(computed).unwrap_err();
        let NotOwned::Cell(why) = refused else {
            panic!("{refused:?}")
        };
        assert!(
            why.starts_with(&format!("the date at index 1, from 0, is {days} days")),
            "{why}"
        );
    }
}
