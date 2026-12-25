use super::super::test_support::{made, snapshot};
use super::super::{ArcSlice, DateTimeColumn, FactorColumn, Settings, TextColumn};
use super::*;
use crate::access::ColumnFacts;
use crate::ir::{ColumnDef, FieldDef, TableDef, build};
use crate::memory::{Budget, MemoryLimit};
use crate::name::Name;
use crate::name_index::Found;

fn factor(codes: &[i32], levels: &[&str]) -> OwnedColumn {
    factor_of(codes, levels, false)
}

fn factor_of(codes: &[i32], levels: &[&str], ordered: bool) -> OwnedColumn {
    let levels = levels.iter().map(|&l| Box::from(l)).collect();
    OwnedColumn::Factor(FactorColumn::new(codes.to_vec().into(), levels, ordered).unwrap())
}

fn instants(cells: &[i64], zone: Option<&str>) -> OwnedColumn {
    OwnedColumn::DateTime(DateTimeColumn::new(cells.to_vec().into(), zone.map(Arc::from)).unwrap())
}

fn doubles(cells: &[f64]) -> OwnedColumn {
    OwnedColumn::Double(cells.to_vec().into())
}

fn metadata(types: &[Option<FieldType>]) -> Arc<TableMetadata> {
    let mut b = TableMetadata::builder(types.len());
    for t in types {
        b.push(t.clone(), ColumnFacts::default());
    }
    Arc::new(b.finish())
}

fn levels_type(levels: &[&str], ordered: bool) -> FieldType {
    FieldType::Factor {
        levels: levels.iter().map(|&l| Box::from(l)).collect(),
        ordered,
        missing: true,
    }
}

fn zone_type(zone: Option<&str>) -> FieldType {
    build::posixct(zone, false).unwrap()
}

/// The table of one column `x` of 2 cells that stores the type `ty`, of the
/// type `t::Visits`, declared `def`.
fn one(
    def: Option<&TableDef>,
    column: OwnedColumn,
    ty: Option<FieldType>,
) -> Result<OwnedTable, String> {
    let names = Arc::new(ColumnNames::from_iter(["x"]));
    let (columns, types) = (vec![column], metadata(&[ty]));
    match def {
        Some(def) => made(
            "t::Visits",
            &snapshot([def.clone()]),
            2,
            names,
            columns,
            types,
        ),
        None => OwnedTable::of_parts(2, names, columns, types).map_err(TableError::parts),
    }
}

fn table_def(columns: &[(&str, FieldType)]) -> TableDef {
    let name = |n: &str| Name::new(n).unwrap();
    let column = |(n, ty): &(&str, FieldType)| ColumnDef::new(FieldDef::new(name(n), ty.clone()));
    TableDef {
        name: name("Visits"),
        description: String::new(),
        version: 1,
        columns: columns.iter().map(column).collect(),
        open: true,
        rules: Vec::new(),
        extensions: Default::default(),
    }
}

fn any() -> Budget<'static> {
    Budget::new("R8::slice", MemoryLimit::default())
}

/// Three rows of a double, a text, and a factor.
fn visits() -> OwnedTable {
    let texts: TextColumn = [Some("a"), None, Some("c")].into_iter().collect();
    let columns = vec![
        doubles(&[1.5, 2.5, 3.5]),
        OwnedColumn::Character(texts),
        factor_of(&[2, 1, 2], &["low", "high"], true),
    ];
    let types = metadata(&[None, None, Some(levels_type(&["low", "high"], true))]);
    let names = Arc::new(["crp", "note", "arm"].into_iter().collect());
    OwnedTable::of_parts(3, names, columns, types).unwrap()
}

#[test]
fn a_table_holds_its_columns_by_name() {
    let x = visits();
    assert_eq!((x.rows(), x.columns().len()), (3, 3));
    assert_eq!(x.names().iter().collect::<Vec<_>>(), ["crp", "note", "arm"]);
    assert_eq!(x.names().find("arm"), Found::One(2));
    assert_eq!(x.names().find("age"), Found::Absent);
    let twice: ColumnNames = ["crp", "arm", "crp"].into_iter().collect();
    assert_eq!(twice.find("crp"), Found::Repeated(0));
}

#[test]
fn a_table_whose_counts_disagree_is_refused() {
    let new = |rows, names: &[&str], columns, types: usize| {
        let names = Arc::new(names.iter().copied().collect());
        let made = OwnedTable::of_parts(rows, names, columns, metadata(&vec![None; types]));
        made.err().map(TableError::parts)
    };
    let x = || vec![doubles(&[1.0, 2.0])];
    assert_eq!(new(2, &["x"], x(), 1), None);
    for (refused, text) in [
        (
            new(3, &["x"], x(), 1),
            "column `x` has 2 cells, and the table has 3 rows",
        ),
        (
            new(2, &["x", "y"], x(), 1),
            "the number of columns is 1, and that of the names is 2",
        ),
        (
            new(2, &["x"], x(), 0),
            "the number of columns is 1, and that of the columns of the metadata is 0",
        ),
        (
            new(1 << 31, &[], Vec::new(), 0),
            "the table has 2,147,483,648 rows, more than the 2,147,483,647 of a table",
        ),
    ] {
        assert_eq!(refused.as_deref(), Some(text));
    }
}

#[test]
fn a_column_of_another_kind_than_its_type_is_refused() {
    let integer = || FieldType::Integer(Default::default());
    let refused = one(None, doubles(&[1.0, 2.0]), Some(integer()));
    assert_eq!(
        refused.unwrap_err(),
        "column `x` holds a double vector, and its type is an integer"
    );
    let codes = || factor(&[1, 1], &["a"]);
    let refused = one(None, codes(), Some(integer()));
    assert_eq!(
        refused.unwrap_err(),
        "column `x` holds a factor vector, and its type is an integer"
    );
    let days = OwnedColumn::Date(ArcSlice::from(vec![1, 2]));
    assert!(one(None, days.clone(), Some(integer())).is_err());
    assert!(one(None, days, Some(FieldType::Date)).is_ok());
    // An option.
    let option = build::with_na(integer(), true);
    assert!(one(None, OwnedColumn::Integer(vec![1, 2].into()), Some(option)).is_ok());
}

/// A factor is held to the ordered flag of a type of stated levels and of an
/// open one, a declared one among them.
#[test]
fn a_factor_of_another_order_than_its_type_is_refused() {
    let column = |ordered| factor_of(&[1, 1], &["a"], ordered);
    let open = |ordered| FieldType::FactorOpen {
        ordered,
        missing: true,
    };
    let texts = [
        "column `x` holds a factor vector, and its type is an ordered factor",
        "column `x` holds an ordered factor vector, and its type is a factor",
    ];
    for ordered in [false, true] {
        for ty in [levels_type(&["a"], !ordered), open(!ordered)] {
            let refused = one(None, column(ordered), Some(ty.clone()));
            assert_eq!(refused.unwrap_err(), texts[ordered as usize]);
            let def = table_def(&[("x", ty)]);
            assert!(one(Some(&def), column(ordered), None).is_err());
        }
        for ty in [levels_type(&["a"], ordered), open(ordered)] {
            assert!(one(None, column(ordered), Some(ty)).is_ok());
        }
    }
    // Two columns that share one list of levels and one type.
    let names = Arc::new(["x", "y"].into_iter().collect());
    let ty = Some(levels_type(&["a"], false));
    let two = vec![column(false), column(true)];
    let two = OwnedTable::of_parts(2, names, two, metadata(&[ty.clone(), ty]));
    assert!(two.unwrap_err().parts().starts_with("column `y`"));
}

#[test]
fn a_factor_of_other_levels_than_its_type_is_refused() {
    let column = || factor(&[1, 2], &["a", "b"]);
    let refused = one(None, column(), Some(levels_type(&["b", "a"], false)));
    assert_eq!(
        refused.unwrap_err(),
        "column `x` is a factor of 2 levels, and its type has 2; the first that differs is at index 0, from 0"
    );
    let refused = one(None, column(), Some(levels_type(&["a", "b", "c"], false)));
    assert_eq!(
        refused.unwrap_err(),
        "column `x` is a factor of 2 levels, and its type has 3; the first that differs is at index 2, from 0"
    );
    assert!(one(None, column(), Some(levels_type(&["a", "b"], false))).is_ok());
    let open = FieldType::FactorOpen {
        ordered: false,
        missing: true,
    };
    assert!(one(None, column(), Some(open)).is_ok());
    // The columns share one list, and the second stores another type.
    let types = [&["a", "b"][..], &["a", "c"]].map(|l| Some(levels_type(l, false)));
    let names = Arc::new(["x", "y"].into_iter().collect());
    let two = OwnedTable::of_parts(2, names, vec![column(), column()], metadata(&types));
    assert!(two.unwrap_err().parts().starts_with("column `y`"));
}

#[test]
fn a_date_time_of_another_zone_than_its_type_is_refused() {
    let athens = || instants(&[0, i64::MIN], Some("Europe/Athens"));
    let refused = one(None, athens(), Some(zone_type(Some("UTC"))));
    assert_eq!(
        refused.unwrap_err(),
        "column `x` holds date-times in the zone \"Europe/Athens\", and its type is a date-time in the zone \"UTC\""
    );
    assert!(one(None, athens(), Some(zone_type(Some("Europe/Athens")))).is_ok());
    let open = build::posixct_open(false);
    assert!(one(None, athens(), Some(open)).is_ok());
}

#[test]
fn a_column_that_stores_no_type_has_the_declared_or_the_default() {
    let zoned = || instants(&[0, 1], Some("UTC"));
    let codes = || factor(&[1, 1], &["a"]);
    // `y` is declared before `x`, so that the place of `x` is another.
    let declares = |ty: FieldType| table_def(&[("y", FieldType::Logical), ("x", ty)]);
    let other = table_def(&[("y", FieldType::Logical)]);
    for def in [None, Some(&other)] {
        assert!(one(def, instants(&[0, 1], None), None).is_ok());
        assert!(one(def, zoned(), None).is_err());
        assert!(one(def, codes(), None).is_err());
    }
    for (column, agrees, differs) in [
        (zoned(), zone_type(Some("UTC")), zone_type(None)),
        (
            codes(),
            levels_type(&["a"], false),
            levels_type(&["b"], false),
        ),
        (
            doubles(&[1.0, 2.0]),
            FieldType::Double(Default::default()),
            FieldType::Logical,
        ),
    ] {
        let table = one(Some(&declares(agrees.clone())), column.clone(), None).unwrap();
        assert_eq!(table.type_name().to_string(), "t::Visits");
        assert!(one(Some(&declares(differs.clone())), column.clone(), None).is_err());
        // The type that a column stores stands before the declared one.
        assert!(one(Some(&declares(differs)), column, Some(agrees)).is_ok());
    }
}

/// Two columns that share one list of levels, declared of other levels.
#[test]
fn each_declared_factor_is_compared_with_its_own_type() {
    let two = [
        ("x", levels_type(&["a"], false)),
        ("y", levels_type(&["b"], false)),
    ];
    let def = table_def(&two);
    let columns = vec![factor(&[1], &["a"]), factor(&[1], &["a"])];
    let names = Arc::new(["x", "y"].into_iter().collect());
    let types = metadata(&[None, None]);
    let refused = made("t::Visits", &snapshot([def]), 1, names, columns, types);
    assert!(refused.unwrap_err().starts_with("column `y`"));
}

#[test]
fn columns_of_equal_levels_share_one_list() {
    let columns = vec![
        factor(&[1], &["a", "b"]),
        factor(&[1], &["c"]),
        factor(&[2], &["a", "b"]),
        factor(&[2], &["a", "b"]),
    ];
    let types = [&["a", "b"][..], &["c"], &["a", "b"], &["a", "b"]];
    let types = types.map(|l| Some(levels_type(l, false)));
    let names = Arc::new(["w", "x", "y", "z"].into_iter().collect());
    let x = OwnedTable::of_parts(1, names, columns.clone(), metadata(&types)).unwrap();
    assert_eq!(x.columns(), &columns[..]);
    let list = |i: usize| match &x.columns()[i] {
        OwnedColumn::Factor(f) => f.levels().as_ptr(),
        other => panic!("{other:?}"),
    };
    assert_eq!((list(0), list(0)), (list(2), list(3)));
    assert_ne!(list(0), list(1));
}

#[test]
fn a_slice_of_rows_shares_the_cells() {
    let x = visits();
    let y = x.slice(1..3);
    assert_eq!((y.rows(), y.names().len()), (2, 3));
    for (a, b) in x.columns().iter().zip(y.columns()) {
        assert_eq!(&a.slice(1..3), b);
    }
    assert!(Arc::ptr_eq(x.metadata(), y.metadata()));
    let none = x.slice(3..3);
    assert_eq!((none.rows(), none.columns().len()), (0, 3));
    assert!(none.columns().iter().all(OwnedColumn::is_empty));
    assert!(std::panic::catch_unwind(|| x.slice(2..4)).is_err());
}

/// The columns of a table are admitted together, before the first is copied.
#[test]
fn a_compact_table_has_the_rows_of_its_window() {
    let x = visits().slice(1..3);
    let made = |bytes: u64| {
        let limit = MemoryLimit::of_number(bytes as f64).unwrap();
        x.to_compact(&Budget::new("R8::filter", limit))
    };
    let need = x.columns().iter().map(OwnedColumn::compact_bytes).sum();
    assert!(made(need - 1).is_err());
    let y = made(need).unwrap();
    assert_eq!((y.rows(), y.columns()), (2, x.columns()));
    assert!(Arc::ptr_eq(x.metadata(), y.metadata()) && Arc::ptr_eq(x.names(), y.names()));
    let held = |c: &OwnedColumn| c.allocated_bytes() == c.compact_bytes();
    assert!(y.columns().iter().all(held) && !x.columns().iter().any(held));
}

/// Half the rows or more share the storage of their columns, and fewer are
/// copied, whether the range is that of a table or of a slice of one.
#[test]
fn a_range_of_rows_copies_a_small_part_and_shares_a_large_one() {
    let n = 1_000;
    let texts: TextColumn = (0..n).map(|i| (i != 7).then_some("text")).collect();
    let texts = OwnedColumn::Character(texts);
    let columns = vec![
        doubles(&vec![0.5; n]),
        texts.to_compact(&any()).unwrap(),
        factor(&vec![1; n], &["a", "b"]),
    ];
    let types = metadata(&[None, None, Some(levels_type(&["a", "b"], false))]);
    let names = Arc::new(["x", "t", "f"].into_iter().collect());
    let x = OwnedTable::of_parts(n, names, columns, types).unwrap();
    let shares = |x: &OwnedTable, range: Range<usize>| {
        let made = x.take_range(range.clone(), &any()).unwrap();
        assert_eq!(made.rows(), range.len());
        assert_eq!(made.columns(), x.slice(range).columns());
        let whole =
            |(a, b): (&OwnedColumn, &OwnedColumn)| a.allocated_bytes() == b.allocated_bytes();
        let all: Vec<bool> = x.columns().iter().zip(made.columns()).map(whole).collect();
        assert!(all.iter().all(|s| *s == all[0]), "{all:?}");
        all[0]
    };
    assert!(shares(&x, 0..n) && shares(&x, 200..710) && !shares(&x, 200..690));
    // A run of slices is measured against the storage that they share: 400 of
    // the 600 rows of a slice are two thirds of it, and less than half of 1,000.
    let part = x.take_range(0..600, &any()).unwrap();
    assert!(shares(&part, 0..510) && !shares(&part, 0..400));
    // A copy is admitted, and shared rows admit nothing.
    let none = Budget::new("R8::slice", MemoryLimit::of_number(1.0).unwrap());
    assert!(x.take_range(0..n - 1, &none).is_ok() && x.take_range(0..9, &none).is_err());
    assert_eq!(x.take_range(5..5, &none).unwrap().rows(), 0);
}

#[test]
fn a_table_without_columns_has_rows() {
    let names = Arc::new(ColumnNames::from_iter([]));
    let x = OwnedTable::of_parts(5, names, Vec::new(), metadata(&[])).unwrap();
    assert_eq!((x.rows(), x.slice(1..4).rows()), (5, 3));
    assert!(x.names().is_empty());
    assert!(std::panic::catch_unwind(|| x.slice(0..6)).is_err());
}

/// A cell beyond the limits of its kind, at each end, and a text with a NUL
/// character, in a column that stores no type and in one that stores another
/// zone.
#[test]
fn a_cell_beyond_the_limits_of_its_kind_is_refused() {
    use crate::access::{DATE_MAX_DAYS, DATE_MIN_DAYS, POSIXCT_MICROS};
    let days = |d: i64| OwnedColumn::Date(vec![i32::MIN, d as i32].into());
    let civil = |m: i64| OwnedColumn::CivilDatetime(vec![i64::MIN, m].into());
    let zoned = |m: i64| instants(&[i64::MIN, m], Some("Europe/Athens"));
    let text = |t: &str| OwnedColumn::Character([None, Some(t)].into_iter().collect());
    let new = |column: OwnedColumn| {
        let ty = match column {
            OwnedColumn::DateTime(_) => Some(zone_type(Some("Europe/Athens"))),
            _ => None,
        };
        let names = Arc::new(ColumnNames::from_iter(["x"]));
        OwnedTable::of_parts(2, names, vec![column], metadata(&[ty]))
    };
    let instant = [-POSIXCT_MICROS, POSIXCT_MICROS];
    for within in [
        [DATE_MIN_DAYS, DATE_MAX_DAYS].map(days),
        instant.map(civil),
        instant.map(zoned),
        [text(""), text("a")],
    ] {
        within.into_iter().for_each(|c| drop(new(c).unwrap()));
    }
    let instant = instant.map(|m| m + m.signum());
    for (code, beyond) in [
        (
            "invalid_date",
            [DATE_MIN_DAYS - 1, DATE_MAX_DAYS + 1].map(days),
        ),
        ("invalid_civil_datetime", instant.map(civil)),
        ("invalid_posixct", instant.map(zoned)),
        ("nul_character", [text("\0"), text("a\0b")]),
    ] {
        for column in beyond {
            // A slice without the cell is within them.
            assert!(new(column.clone()).is_err() && column.slice(0..1).within_limits());
            match new(column) {
                Err(TableError::Invalid(e)) => {
                    assert_eq!((e.len(), e[0].code, &*e[0].path), (1, code, "/x/1"));
                }
                other => panic!("{other:?}"),
            }
        }
    }
}

/// A table made of its parts is a raven, checked whole, which an operation takes.
#[test]
fn a_new_table_is_a_raven_and_is_checked() {
    let cells = || OwnedColumn::Integer(vec![3, 1].into());
    let made = |names: [&str; 2]| {
        let names = Arc::new(ColumnNames::from_iter(names));
        let metadata = Arc::new(TableMetadata::empty(2));
        OwnedTable::new(2, names, vec![cells(), cells()], metadata)
    };
    let x = made(["a", "b"]).unwrap();
    assert!(x.table_type().is_raven());
    assert_eq!(
        x.select(&["b"], &Settings::default())
            .unwrap()
            .0
            .names()
            .get(0),
        "b"
    );
    match made(["a", "a"]) {
        Err(TableError::Invalid(e)) => assert_eq!(e[0].code, "duplicate_column"),
        other => panic!("{other:?}"),
    }
}
