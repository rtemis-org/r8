//! Whether a cell is in the form in which the core stores its type.

use super::of::{declared_names, vector_kind};
use super::{Cell, Within};
use crate::ir::{Column, FieldType, TypeDef};
use crate::metadata::ColumnKind;
use crate::rules::TypeLookup;
use crate::table::owned::{OwnedColumn, Table};

impl Cell {
    /// Whether the cell is in the form in which the core stores `ty`, which
    /// [`Cell::of()`] gives: the kind of its cells, the zone, the levels, the order of a
    /// map's names, and the declaration of each value of a named type.
    pub(super) fn is_stored(&self, ty: &FieldType, within: &Within<'_>) -> bool {
        match (ty, self) {
            (FieldType::AllowMissing { inner }, Cell::Missing | Cell::Absent) => inner.is_scalar(),
            (FieldType::Option { .. }, Cell::Absent) => true,
            (FieldType::Option { inner } | FieldType::AllowMissing { inner }, x) => {
                x.is_stored(inner, within)
            }
            (FieldType::Logical, Cell::Logical(_))
            | (FieldType::Integer(_), Cell::Integer(_))
            | (FieldType::Position, Cell::Position(_))
            | (FieldType::Double(_), Cell::Double(_))
            | (FieldType::Character(_), Cell::Text(_))
            | (FieldType::Raw, Cell::Raw(_))
            | (FieldType::Date, Cell::Date(_))
            | (FieldType::CivilDatetime, Cell::CivilDatetime(_))
            | (FieldType::PosixctOpen { .. }, Cell::Datetime(_))
            | (FieldType::SemiStructured, Cell::SemiStructured(_))
            | (FieldType::File { .. }, Cell::File(_))
            | (FieldType::Directory { .. }, Cell::Directory(_)) => true,
            (FieldType::Posixct { zone, .. }, Cell::Datetime(x)) => {
                x.zone.as_deref() == zone.as_deref()
            }
            (FieldType::Factor { .. } | FieldType::FactorOpen { .. }, Cell::Column(x)) => {
                is_factor(x, ty)
            }
            (FieldType::Vec { element, .. }, Cell::Column(x)) => is_vector(x, element),
            (FieldType::Vec { element, .. }, Cell::List(x)) => {
                vector_kind(element).is_none()
                    && x.items().iter().all(|x| x.is_stored(element, within))
            }
            (FieldType::BtreeMap { value, .. }, Cell::Map(x)) => {
                x.names().is_sorted()
                    && match x.values() {
                        Cell::Column(x) => is_vector(x, value),
                        Cell::List(x) => {
                            vector_kind(value).is_none()
                                && x.items().iter().all(|x| x.is_stored(value, within))
                        }
                        _ => false,
                    }
            }
            (FieldType::IndexMap { value, .. }, Cell::Map(x)) => {
                matches!(x.values(), Cell::List(x)
                    if x.items().iter().all(|x| x.is_stored(value, within)))
            }
            (
                FieldType::Matrix { element, .. } | FieldType::Array { element, .. },
                Cell::Dense(x),
            ) => is_vector(x.data(), element),
            (FieldType::MatrixOf { of }, Cell::Dense(x)) => match within.find(of) {
                Some(TypeDef::Struct(s)) => {
                    s.fields.first().is_some_and(|f| is_vector(x.data(), &f.ty))
                }
                _ => false,
            },
            (FieldType::SparseMatrix { element, .. }, Cell::Sparse(x)) => {
                is_vector(x.data(), element)
            }
            (FieldType::Table { columns, .. }, Cell::Table(x)) => {
                x.of().is_none() && has_columns(x, columns)
            }
            (FieldType::TableOf { of }, Cell::Table(x)) => match within.find(of) {
                Some(TypeDef::Struct(s)) => x.of().is_none() && has_columns(x, &s.fields),
                _ => false,
            },
            (FieldType::Named { name }, Cell::Table(x)) => {
                x.of().is_some_and(|t| t.name() == name) && is_registered(x, within)
            }
            (FieldType::Dyn { .. } | FieldType::Subtype { .. }, Cell::Table(x)) => {
                is_registered(x, within)
            }
            (FieldType::Named { name }, Cell::Value(x)) => {
                x.value_type().name() == name && is_declared(x, within)
            }
            (FieldType::Dyn { .. } | FieldType::Subtype { .. }, Cell::Value(x)) => {
                is_declared(x, within)
            }
            _ => false,
        }
    }
}

/// Whether the value `x` is of the declaration that `within` holds of its type.
fn is_declared(x: &super::OwnedValue, within: &Within<'_>) -> bool {
    let ty = within.value_type(x.value_type().name());
    ty.is_some_and(|t| t.is_same(x.value_type()))
}

/// Whether the table `x` is of the declaration that the session holds of its type.
fn is_registered(x: &Table, within: &Within<'_>) -> bool {
    let of = x
        .of()
        .and_then(|t| Some((t, within.docs().find_table_type(t.name())?)));
    of.is_some_and(|(a, b)| a.hash() == b.hash())
}

/// Whether the table `x` holds the declared `columns` first and in order, each stored as
/// its type.
fn has_columns<C: Column>(x: &Table, columns: &[C]) -> bool {
    let held = x.names().iter().zip(x.columns());
    columns.len() <= x.columns().len()
        && (declared_names(columns).zip(columns).zip(held)).all(|((name, c), (n, x))| {
            name == n && (is_vector(x, &c.field().ty) || is_factor(x, &c.field().ty))
        })
}

/// Whether `x` is a vector of the scalar type `element` as the core stores it.
fn is_vector(x: &OwnedColumn, element: &FieldType) -> bool {
    let zone = match (element.split_missing().0, x) {
        (FieldType::Posixct { zone, .. }, OwnedColumn::DateTime(x)) => x.zone() == zone.as_deref(),
        _ => true,
    };
    zone && vector_kind(element) == Some(x.kind())
}

/// Whether `x` is a factor of the type `ty`, with the levels that it declares.
fn is_factor(x: &OwnedColumn, ty: &FieldType) -> bool {
    let ty = ty.present();
    let (Some((levels, _)), OwnedColumn::Factor(f)) = (ty.factor_parts(), x) else {
        return false;
    };
    ColumnKind::of(ty) == Some(x.kind()) && levels.is_none_or(|l| l == &**f.levels())
}
