use super::super::{ArcSlice, DateTimeColumn, FactorColumn, TextColumn};
use super::*;
use crate::access::ColumnFacts;
use crate::ir::build;
use crate::name_index::Found;

fn factor(codes: &[i32], levels: &[&str]) -> OwnedColumn {
    let levels = levels.iter().map(|&l| Box::from(l)).collect();
    OwnedColumn::Factor(FactorColumn::new(codes.to_vec().into(), levels).unwrap())
}

fn instants(cells: &[i64], zone: Option<&str>) -> OwnedColumn {
    OwnedColumn::DateTime(DateTimeColumn::new(
        cells.to_vec().into(),
        zone.map(Arc::from),
    ))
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

/// The table of one column `x` of 2 cells that stores the type `ty`.
fn one(
    type_name: Option<&str>,
    column: OwnedColumn,
    ty: Option<FieldType>,
) -> Result<OwnedTable, String> {
    let name = type_name.map(|n| QualifiedName::parse(n).unwrap());
    let names = Arc::new(ColumnNames::from_iter(["x"]));
    OwnedTable::new(name, 2, names, vec![column], metadata(&[ty]))
}

/// Three rows of a double, a text, and a factor.
fn visits() -> OwnedTable {
    let texts: TextColumn = [Some("a"), None, Some("c")].into_iter().collect();
    let columns = vec![
        doubles(&[1.5, 2.5, 3.5]),
        OwnedColumn::Character(texts),
        factor(&[2, 1, 2], &["low", "high"]),
    ];
    let types = metadata(&[None, None, Some(levels_type(&["low", "high"], true))]);
    let names = Arc::new(["crp", "note", "arm"].into_iter().collect());
    OwnedTable::new(None, 3, names, columns, types).unwrap()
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
        OwnedTable::new(None, rows, names, columns, metadata(&vec![None; types])).err()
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
    // An option, and an ordered factor, whose order the type alone states.
    let option = build::with_na(integer(), true);
    assert!(one(None, OwnedColumn::Integer(vec![1, 2].into()), Some(option)).is_ok());
    assert!(one(None, codes(), Some(levels_type(&["a"], true))).is_ok());
}

#[test]
fn a_factor_of_other_levels_than_its_type_is_refused() {
    let column = || factor(&[1, 2], &["a", "b"]);
    let refused = one(None, column(), Some(levels_type(&["b", "a"], false)));
    assert!(refused.unwrap_err().contains("a factor of the levels"));
    assert!(one(None, column(), Some(levels_type(&["a", "b"], false))).is_ok());
    let open = FieldType::FactorOpen {
        ordered: false,
        missing: true,
    };
    assert!(one(None, column(), Some(open)).is_ok());
    // The columns share one list, and the second stores another type.
    let types = [&["a", "b"][..], &["a", "c"]].map(|l| Some(levels_type(l, false)));
    let names = Arc::new(["x", "y"].into_iter().collect());
    let two = OwnedTable::new(None, 2, names, vec![column(), column()], metadata(&types));
    assert!(two.unwrap_err().starts_with("column `y`"));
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

/// A column that stores no type has the default of its kind, except where the
/// declaration of a named type may state another.
#[test]
fn a_column_that_stores_no_type_has_the_default() {
    let zoned = || instants(&[0, 1], Some("UTC"));
    for table in [None, Some("R8::Raven")] {
        assert!(one(table, instants(&[0, 1], None), None).is_ok());
        assert!(one(table, zoned(), None).is_err());
        assert!(one(table, factor(&[1, 1], &["a"]), None).is_err());
    }
    assert!(one(Some("clinic::Visits"), zoned(), None).is_ok());
    assert!(one(Some("clinic::Visits"), factor(&[1, 1], &["a"]), None).is_ok());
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
    let x = OwnedTable::new(None, 1, names, columns.clone(), metadata(&types)).unwrap();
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

#[test]
fn a_table_without_columns_has_rows() {
    let names = Arc::new(ColumnNames::from_iter([]));
    let x = OwnedTable::new(None, 5, names, Vec::new(), metadata(&[])).unwrap();
    assert_eq!((x.rows(), x.slice(1..4).rows()), (5, 3));
    assert!(x.names().is_empty());
    assert!(std::panic::catch_unwind(|| x.slice(0..6)).is_err());
}

#[test]
fn a_selection_shares_its_columns_and_checks_their_types() {
    let x = visits();
    let y = x
        .select(&[2, 0], None, Arc::new(x.metadata().gather(&[2, 0])))
        .unwrap();
    assert_eq!(y.names().iter().collect::<Vec<_>>(), ["arm", "crp"]);
    assert_eq!(y.names().find("crp"), Found::One(1));
    assert_eq!(y.columns()[0], x.columns()[2]);
    let cells = |t: &OwnedTable, i: usize| match &t.columns()[i] {
        OwnedColumn::Double(c) => c.as_ptr(),
        other => panic!("{other:?}"),
    };
    assert_eq!(cells(&x, 0), cells(&y, 1));
    let none = x.select(&[], None, metadata(&[])).unwrap();
    assert_eq!((none.rows(), none.columns().len()), (3, 0));
    // The metadata of the columns in another order.
    let refused = x.select(&[2, 0], None, Arc::new(x.metadata().gather(&[0, 2])));
    assert!(refused.is_err());
}
