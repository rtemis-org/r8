//! The value of a field, as the core stores it.

use std::sync::Arc;

use super::{
    OwnedDense, OwnedDirectory, OwnedFile, OwnedList, OwnedMap, OwnedSparse, OwnedTree, OwnedValue,
    check_length,
};
use crate::access::{Read, is_na_real};
use crate::ir::Double;
use crate::table::owned::{OwnedColumn, Table};

/// The value of a field, or of an item of a list or a map, in the form in which the
/// core stores its type. A clone shares what stands behind a pointer and copies none.
///
/// A missing value has one form, [`Cell::Missing`]: [`Cell::integer()`] and each other
/// constructor of a scalar give it for the number by which a column marks a missing
/// cell, and are the way to make one of these variants.
#[derive(Debug, Clone, Default)]
#[non_exhaustive]
pub enum Cell {
    /// A member that a construction does not give. A value that the core has checked
    /// holds none.
    #[default]
    Omitted,
    /// The null of an option, and the content of a host-only field.
    Absent,
    /// The missing value of a scalar type.
    Missing,
    /// A logical.
    Logical(bool),
    /// An integer.
    Integer(i32),
    /// A position, from 0.
    Position(i32),
    /// A double.
    Double(f64),
    /// The days since 1970-01-01.
    Date(i32),
    /// The microseconds since the civil reading 1970-01-01 00:00:00.
    CivilDatetime(i64),
    /// A date-time with its zone.
    Datetime(Arc<Instant>),
    /// A text.
    Text(Arc<str>),
    /// The bytes of `type_raw()`.
    Raw(Arc<[u8]>),
    /// A vector of a scalar type, or a factor.
    Column(Arc<OwnedColumn>),
    /// A vector of another type.
    List(Arc<OwnedList>),
    /// A map.
    Map(Arc<OwnedMap>),
    /// A dense matrix or an array.
    Dense(Arc<OwnedDense>),
    /// A sparse matrix.
    Sparse(Arc<OwnedSparse>),
    /// A value of `type_semi_structured()`.
    SemiStructured(Arc<OwnedTree>),
    /// A file.
    File(Arc<OwnedFile>),
    /// A directory.
    Directory(Arc<OwnedDirectory>),
    /// A table. That of a field that declares its columns, `type_table()` or
    /// `type_table_of()`, has no type of its own, and [`Table::table_type()`] panics for it.
    Table(Arc<Table>),
    /// A value of a struct or an enum, also in a field of `type_dyn()` or
    /// `type_subtype()`.
    Value(OwnedValue),
}

/// A date-time: the microseconds since 1970-01-01T00:00:00Z, and the zone in which a
/// host shows it, `None` for an unset one.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Instant {
    /// The microseconds.
    pub micros: i64,
    /// The zone.
    pub zone: Option<Arc<str>>,
}

impl Cell {
    /// An integer; the missing value for `i32::MIN`.
    pub fn integer(x: i32) -> Cell {
        match x {
            i32::MIN => Cell::Missing,
            x => Cell::Integer(x),
        }
    }

    /// A position from 0; the missing value for `i32::MIN`.
    pub fn position(x: i32) -> Cell {
        match x {
            i32::MIN => Cell::Missing,
            x => Cell::Position(x),
        }
    }

    /// A double, `-0.0` with its sign, and every `NaN` as the one of `f64::NAN`; the
    /// missing value for the `NaN` that [`is_na_real()`] names.
    pub fn double(x: f64) -> Cell {
        match is_na_real(x) {
            true => Cell::Missing,
            false => Cell::Double(Double::value(x).get()),
        }
    }

    /// The days since 1970-01-01; the missing value for `i32::MIN`.
    pub fn date(days: i32) -> Cell {
        match days {
            i32::MIN => Cell::Missing,
            days => Cell::Date(days),
        }
    }

    /// The microseconds of a civil reading; the missing value for `i64::MIN`.
    pub fn civil_datetime(micros: i64) -> Cell {
        match micros {
            i64::MIN => Cell::Missing,
            micros => Cell::CivilDatetime(micros),
        }
    }

    /// The microseconds of an instant in `zone`; the missing value for `i64::MIN`.
    pub fn datetime(micros: i64, zone: Option<Arc<str>>) -> Cell {
        match micros {
            i64::MIN => Cell::Missing,
            micros => Cell::Datetime(Arc::new(Instant { micros, zone })),
        }
    }

    /// A vector of a scalar type, or a factor, of at most as many items as a table has
    /// rows ([`check_length()`]).
    pub fn column(x: OwnedColumn) -> Read<Cell> {
        check_length(x.len())?;
        Ok(Cell::Column(Arc::new(x)))
    }

    /// The item of `x` at `i`; a cell of a factor is a factor of one cell.
    pub(crate) fn item_of(x: &OwnedColumn, i: usize) -> Cell {
        match x {
            OwnedColumn::Logical(x) => match x.cells()[i] {
                i32::MIN => Cell::Missing,
                x => Cell::Logical(x == 1),
            },
            OwnedColumn::Integer(x) => Cell::integer(x[i]),
            OwnedColumn::Double(x) => Cell::double(x[i]),
            OwnedColumn::Character(x) => x.get(i).map_or(Cell::Missing, |t| Cell::Text(t.into())),
            OwnedColumn::Date(x) => Cell::date(x[i]),
            OwnedColumn::DateTime(x) => Cell::datetime(x.cells()[i], x.zone().map(Arc::from)),
            OwnedColumn::CivilDatetime(x) => Cell::civil_datetime(x[i]),
            OwnedColumn::Factor(_) => Cell::Column(Arc::new(x.slice(i..i + 1))),
        }
    }

    /// What the cell holds, as a refusal names the value found.
    pub(crate) fn noun(&self) -> &'static str {
        match self {
            Cell::Omitted | Cell::Absent | Cell::Missing => "a missing value",
            Cell::Logical(_) => "a logical",
            Cell::Integer(_) => "an integer",
            Cell::Position(_) => "a position",
            Cell::Double(_) => "a double",
            Cell::Date(_) => "a date",
            Cell::CivilDatetime(_) => "a civil date-time",
            Cell::Datetime(_) => "a date-time",
            Cell::Text(_) => "a character",
            Cell::Raw(_) => "a vector of bytes",
            Cell::Column(_) => "a vector",
            Cell::List(_) => "a list",
            Cell::Map(_) => "a map",
            Cell::Dense(_) => "a matrix",
            Cell::Sparse(_) => "a sparse matrix",
            Cell::SemiStructured(_) => "a semi-structured value",
            Cell::File(_) => "a file",
            Cell::Directory(_) => "a directory",
            Cell::Table(_) => "a table",
            Cell::Value(_) => "a value of an R8 type",
        }
    }

    /// The levels that the cell nests, itself included, as the check of a value counts
    /// them: 0 for a scalar, a factor, a matrix, and a table of no named type.
    pub(super) fn depth(&self) -> u32 {
        match self {
            Cell::Column(x) => u32::from(!matches!(**x, OwnedColumn::Factor(_))),
            Cell::List(x) => x.depth(),
            Cell::Map(x) => x.depth(),
            Cell::SemiStructured(x) => x.depth(),
            Cell::Value(x) => x.depth(),
            Cell::Table(x) => u32::from(x.of().is_some()),
            _ => 0,
        }
    }
}
