//! The columns that the tests of a read expect.
#![allow(dead_code, unused_imports)]

use rtemis_r8::table::owned::{DateTimeColumn, FactorColumn, LogicalColumn};
pub use rtemis_r8::table::owned::{OwnedColumn as Column, TextColumn as Texts};

/// A column of logicals, 0, 1, or missing.
pub fn logical(cells: Vec<i32>) -> Column {
    Column::Logical(LogicalColumn::new(cells.into()).unwrap())
}

/// A column of date-times, whose zone takes no part in equality.
pub fn date_time(cells: Vec<i64>) -> Column {
    Column::DateTime(DateTimeColumn::new(cells.into(), None).unwrap())
}

/// An unordered factor of `levels`.
pub fn factor(codes: Vec<i32>, levels: &[&str]) -> Column {
    let levels = levels.iter().map(|l| Box::from(*l)).collect();
    Column::Factor(FactorColumn::new(codes.into(), levels, false).unwrap())
}

/// The codes of a factor.
pub fn codes(c: &Column) -> &[i32] {
    let Column::Factor(x) = c else {
        panic!("a factor: {c:?}")
    };
    x.codes()
}
