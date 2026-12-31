//! The equality and the hash of the items of a vector that a host holds apart from
//! the value of its field, such as Python's `Vec`.

use std::hash::{Hash, Hasher};

use super::Cell;
use crate::access::is_na_real;
use crate::hash::double_bits;
use crate::table::owned::OwnedColumn;

/// Whether the cells `a` and `b` are equal, item by item, as the fields of two values
/// are ([`crate::equal::equal_access()`]): a missing item equals a missing one, a `NaN` a
/// `NaN`, and `-0.0` `0.0`. Items of two types are unequal, such as `1` of integers and
/// `1.0` of doubles.
pub fn equal_cells(a: &[Cell], b: &[Cell]) -> bool {
    a.len() == b.len() && a.iter().zip(b).all(|(a, b)| equal(a, b))
}

/// Whether the cell is missing, in any of its forms.
fn is_missing(x: &Cell) -> bool {
    matches!(x, Cell::Missing) || matches!(x, Cell::Double(x) if is_na_real(*x))
}

fn equal(a: &Cell, b: &Cell) -> bool {
    match (a, b) {
        (a, b) if is_missing(a) || is_missing(b) => is_missing(a) && is_missing(b),
        (Cell::Omitted, Cell::Omitted) | (Cell::Absent, Cell::Absent) => true,
        (Cell::Logical(a), Cell::Logical(b)) => a == b,
        (Cell::Integer(a), Cell::Integer(b))
        | (Cell::Position(a), Cell::Position(b))
        | (Cell::Date(a), Cell::Date(b)) => a == b,
        (Cell::Double(a), Cell::Double(b)) => double_bits(*a) == double_bits(*b),
        (Cell::CivilDatetime(a), Cell::CivilDatetime(b)) => a == b,
        (Cell::Datetime(a), Cell::Datetime(b)) => a.micros == b.micros,
        (Cell::Text(a), Cell::Text(b)) => a == b,
        (Cell::Raw(a), Cell::Raw(b)) => a == b,
        (Cell::Column(a), Cell::Column(b)) => a == b,
        (Cell::List(a), Cell::List(b)) => equal_cells(a.items(), b.items()),
        (Cell::Map(a), Cell::Map(b)) => a.names() == b.names() && equal(a.values(), b.values()),
        (Cell::Dense(a), Cell::Dense(b)) => {
            a.shape() == b.shape() && a.names() == b.names() && a.data() == b.data()
        }
        (Cell::Sparse(a), Cell::Sparse(b)) => {
            a.shape() == b.shape()
                && a.offsets() == b.offsets()
                && a.rows() == b.rows()
                && a.names() == b.names()
                && a.data() == b.data()
        }
        (Cell::SemiStructured(a), Cell::SemiStructured(b)) => a.value() == b.value(),
        (Cell::File(a), Cell::File(b)) => a == b,
        (Cell::Directory(a), Cell::Directory(b)) => a == b,
        (Cell::Table(a), Cell::Table(b)) => a == b,
        (Cell::Value(a), Cell::Value(b)) => a == b,
        _ => false,
    }
}

/// Feeds `cells` to `h`, so that equal cells ([`equal_cells()`]) have one hash in a
/// process. A matrix, a semi-structured value, and a table enter by their form alone.
///
/// The hash stays inside the process, as that of Python's `hash()` does: it reads the cells
/// as this build holds them, and no value is saved, shown, or compared with another
/// process's by it. The hash of a value's identity reads its canonical form
/// ([`crate::hash`]).
pub fn hash_cells(cells: &[Cell], h: &mut impl Hasher) {
    cells.len().hash(h);
    for x in cells {
        let x = if is_missing(x) { &Cell::Missing } else { x };
        std::mem::discriminant(x).hash(h);
        match x {
            Cell::Logical(x) => x.hash(h),
            Cell::Integer(x) | Cell::Position(x) | Cell::Date(x) => x.hash(h),
            Cell::Double(x) => double_bits(*x).hash(h),
            Cell::CivilDatetime(x) => x.hash(h),
            Cell::Datetime(x) => x.micros.hash(h),
            Cell::Text(x) => x.hash(h),
            Cell::Raw(x) => x.hash(h),
            Cell::File(x) => x.hash(h),
            Cell::Directory(x) => x.hash(h),
            Cell::Column(x) => hash_column(x, h),
            Cell::List(x) => hash_cells(x.items(), h),
            Cell::Map(x) => {
                x.names().hash(h);
                hash_cells(std::slice::from_ref(x.values()), h);
            }
            Cell::Value(x) => {
                x.value_type().name().hash(h);
                hash_cells(x.cells(), h);
            }
            _ => {}
        }
    }
}

/// [`hash_cells()`] of the cells of a column, a hash inside one process as well.
pub fn hash_column(x: &OwnedColumn, h: &mut impl Hasher) {
    std::mem::discriminant(x).hash(h);
    x.len().hash(h);
    match x {
        OwnedColumn::Logical(x) => x.cells()[..].hash(h),
        OwnedColumn::Integer(x) | OwnedColumn::Date(x) => x[..].hash(h),
        OwnedColumn::Double(x) => {
            // A missing item enters by its own bits, and every other `NaN` as one.
            x.iter().for_each(|&x| match is_na_real(x) {
                true => crate::abi::NA_DOUBLE_BITS.hash(h),
                false => double_bits(x).hash(h),
            });
        }
        OwnedColumn::Character(text) => (0..text.len()).for_each(|i| text.get(i).hash(h)),
        OwnedColumn::DateTime(x) => x.cells()[..].hash(h),
        OwnedColumn::CivilDatetime(x) => x[..].hash(h),
        OwnedColumn::Factor(x) => {
            x.levels().hash(h);
            x.codes()[..].hash(h);
        }
    }
}

#[cfg(test)]
mod tests {
    use std::hash::DefaultHasher;
    use std::sync::Arc;

    use super::*;
    use crate::value::OwnedList;

    /// The double that is a missing value.
    const NA: f64 = f64::from_bits(crate::abi::NA_DOUBLE_BITS);

    fn hash(cells: &[Cell]) -> u64 {
        let mut h = DefaultHasher::new();
        hash_cells(cells, &mut h);
        h.finish()
    }

    #[test]
    fn equal_items_have_one_hash() {
        let doubles = |x: Vec<f64>| Cell::column(OwnedColumn::Double(x.into())).unwrap();
        let list = |x: Vec<Cell>| Cell::List(Arc::new(OwnedList::new(x).unwrap()));
        let zone = |z: &str| Cell::datetime(5, Some(z.into()));
        let alike = [
            (Cell::double(0.0), Cell::double(-0.0)),
            (Cell::double(f64::NAN), Cell::double(-f64::NAN)),
            (Cell::double(NA), Cell::Missing),
            (doubles(vec![0.0, 1.0]), doubles(vec![-0.0, 1.0])),
            (zone("Asia/Tokyo"), zone("Europe/Paris")),
            (
                list(vec![doubles(vec![0.0]), Cell::Absent]),
                list(vec![doubles(vec![-0.0]), Cell::Absent]),
            ),
        ];
        for (a, b) in alike.map(|(a, b)| ([a], [b])) {
            assert!(equal_cells(&a, &b), "{a:?}");
            assert_eq!(hash(&a), hash(&b), "{a:?}");
        }
        let unlike = [
            (Cell::integer(1), Cell::double(1.0)),
            (Cell::Absent, Cell::Missing),
            (doubles(vec![1.0]), doubles(vec![1.0, 1.0])),
            (list(vec![]), doubles(vec![])),
        ];
        for (a, b) in unlike {
            assert!(!equal_cells(&[a], &[b]));
        }
        let missing_and_nan = [
            (Cell::double(f64::NAN), Cell::Missing),
            (doubles(vec![f64::NAN]), doubles(vec![NA])),
        ];
        for (a, b) in missing_and_nan.map(|(a, b)| ([a], [b])) {
            assert!(!equal_cells(&a, &b), "{a:?}");
            assert_ne!(hash(&a), hash(&b), "{a:?}");
        }
    }
}
