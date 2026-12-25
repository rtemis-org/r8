//! The storage in which the cells that `x[i, j] <- value` writes enter a
//! column. Each column keeps its type: the host splices the new cells into a
//! copy of the column, in the storage that [`StoredAs::of()`] chooses from a
//! description of the column ([`ColumnCells`]) and of the value
//! ([`GivenCells`]), and the write of whole columns then checks the new columns
//! against their types and the rules that read them.
//!
//! A value of the column's storage is spliced as given; a value of missing
//! cells of no kind gives missing cells of any column; an integer value of a
//! column of doubles is stored as doubles, and whole doubles of a column of
//! integers as integers, each after a check of the value alone that states the
//! change of storage. Doubles of a column of integers that are not all whole
//! give a column of doubles, which the write refuses at the rows of the
//! fractions (`not_integer`). Any other value is checked alone against the
//! type of the column's cells, which refuses a value that the type does not
//! admit, and is spliced in the stored form that the check gives it.
//!
//! spec: R8/class-system#writes

use std::borrow::Cow;

use crate::access::{HostZone, is_na_real};
use crate::ir::FieldType;

/// The column that a write of cells writes into, as the host holds it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ColumnCells {
    /// Plain integers: R's integer vector without a class.
    Integers,
    /// Plain doubles: R's double vector without a class.
    Doubles,
    /// Any other storage, such as a factor, a `Date`, or texts.
    Other,
}

/// The value that a write of cells writes, as the host holds it.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum GivenCells<'a> {
    /// Plain integers: R's integer vector without a class.
    Integers,
    /// Plain doubles, the cells as the host holds them, R's `NA` among them.
    Doubles(&'a [f64]),
    /// Missing cells of no kind alone: R's logical `NA`, or Python's `None`.
    Missing,
    /// Any other value.
    Other,
}

/// The storage in which the cells of a value enter a column, which
/// [`StoredAs::of()`] chooses.
#[derive(Debug, Clone, PartialEq)]
pub enum StoredAs<'t> {
    /// The value has the column's storage: its cells are written as given.
    Given,
    /// The value is missing cells of no kind: each written cell is the
    /// column's missing value.
    Missing,
    /// Integers for a column of doubles, written as doubles. The value is
    /// checked alone against the type first, which states the change
    /// `stored_as_double`.
    Doubles(Cow<'t, FieldType>),
    /// Whole doubles for a column of integers, written as integers
    /// ([`whole_integers()`]). The value is checked alone against the type
    /// first, which states the change `stored_as_integer`. The doubles are
    /// read twice: once by [`StoredAs::of()`] to find each whole, and once
    /// into the new vector of integers, so a value with a fraction allocates
    /// none. spec: R8/class-system#writes
    Integers(Cow<'t, FieldType>),
    /// Doubles with a fraction for a column of integers: the column's cells
    /// and the value's are written as doubles, which the write of the column
    /// refuses at the rows of the fractions (`not_integer`).
    Fractions,
    /// Any other value, checked alone against the type of the column's cells,
    /// and written in the stored form that the check gives it, or refused.
    ByType(Cow<'t, FieldType>),
}

impl<'t> StoredAs<'t> {
    /// The storage of the cells of `value` written into the column `column`.
    ///
    /// `same_storage` is the host's test that the value has the column's
    /// storage: for R, one R type, one class, the same levels, and the same
    /// zone, an unset zone and `""` being one; for a host of NumPy or Arrow,
    /// one dtype, a categorical's categories and a date-time's zone included.
    /// `zone` is the zone of a column that holds date-times, and `None` for
    /// any other column. `ty` gives the column's type, which the routes that
    /// check the value alone read and the others never call. A column without
    /// a type that reads is checked as `type_double()` on the route
    /// [`StoredAs::Doubles`] and as `type_integer()` on [`StoredAs::Integers`];
    /// on [`StoredAs::ByType`], `None` is the result.
    pub fn of(
        column: ColumnCells,
        value: GivenCells<'_>,
        same_storage: bool,
        zone: Option<&HostZone<'_>>,
        ty: impl FnOnce() -> Option<Cow<'t, FieldType>>,
    ) -> Option<StoredAs<'t>> {
        if same_storage {
            return Some(StoredAs::Given);
        }
        match (column, value) {
            (_, GivenCells::Missing) => Some(StoredAs::Missing),
            (ColumnCells::Doubles, GivenCells::Integers) => Some(StoredAs::Doubles(
                ty().unwrap_or(Cow::Owned(FieldType::Double(Default::default()))),
            )),
            (ColumnCells::Integers, GivenCells::Doubles(d)) => {
                if d.iter().all(|&x| whole(x).is_some()) {
                    Some(StoredAs::Integers(ty().unwrap_or(Cow::Owned(
                        FieldType::Integer(Default::default()),
                    ))))
                } else {
                    Some(StoredAs::Fractions)
                }
            }
            _ => ty().map(|t| StoredAs::ByType(type_of_cells(t, zone))),
        }
    }
}

/// Writes into `out` the integers of the whole doubles `value`, element by
/// element, R's missing integer (`i32::MIN`, `NA_integer_`) for a missing
/// double ([`is_na_real()`], whatever its sign), and gives whether every
/// element was whole. It stops at the first double that is a fraction, a
/// `NaN` other than R's `NA`, infinite, or outside the integers of R
/// (`i32::MIN + 1` to `i32::MAX`), and leaves `out` written up to it. `out`
/// holds as many elements as `value`. A host whose integers have no missing
/// value, such as NumPy's `int32`, masks the cells that hold `i32::MIN`.
pub fn whole_integers(value: &[f64], out: &mut [i32]) -> bool {
    for (o, &x) in out.iter_mut().zip(value) {
        match whole(x) {
            Some(i) => *o = i,
            None => return false,
        }
    }
    true
}

/// The integer of R of the double `x`: missing for R's `NA`, and `None` for a
/// fraction, another `NaN`, an infinity, or a magnitude above `i32::MAX`.
#[inline]
fn whole(x: f64) -> Option<i32> {
    if is_na_real(x) {
        Some(i32::MIN)
    } else if x.is_finite() && x.fract() == 0.0 && x.abs() <= f64::from(i32::MAX) {
        Some(x as i32)
    } else {
        None
    }
}

/// `(type, levels) -> type`: the type that the cells written into a factor
/// column of the type `ty` are checked against. The cells of a column of
/// `type_factor_open()` share the column's levels, which `levels` gives, so
/// that a text that names one is stored as that level, a text that names none
/// is refused (`not_a_level`), and a factor of other levels too
/// (`levels_absent`, `levels_order`). Any other type is its own, borrowed as
/// given, and leaves `levels` uncalled, as does a column without levels to
/// give.
///
/// spec: R8/class-system#writes
pub fn closed_to_levels<'t>(
    ty: Cow<'t, FieldType>,
    levels: impl FnOnce() -> Option<Box<[Box<str>]>>,
) -> Cow<'t, FieldType> {
    fn closed(
        ty: &FieldType,
        levels: impl FnOnce() -> Option<Box<[Box<str>]>>,
    ) -> Option<FieldType> {
        let (inner, option) = match ty {
            FieldType::Option { inner } => (&**inner, true),
            _ => (ty, false),
        };
        let FieldType::FactorOpen { ordered, missing } = *inner else {
            return None;
        };
        let t = FieldType::Factor {
            levels: levels()?,
            ordered,
            missing,
        };
        Some(if option {
            FieldType::Option { inner: Box::new(t) }
        } else {
            t
        })
    }
    match closed(&ty, levels) {
        Some(t) => Cow::Owned(t),
        None => ty,
    }
}

/// The type of the cells of a column of the type `ty`: the cells of a column
/// of `type_posixct_open()` that holds date-times share the column's zone
/// `zone`, so that a cell of another zone is refused (`zone_mismatch`); any
/// other type is its own, borrowed as given.
fn type_of_cells<'t>(ty: Cow<'t, FieldType>, zone: Option<&HostZone<'_>>) -> Cow<'t, FieldType> {
    match (zone, of_zone(&ty, zone)) {
        (Some(_), Some(t)) => Cow::Owned(t),
        _ => ty,
    }
}

/// The type `ty` with each `type_posixct_open()` in it closed to the zone
/// `zone`, or `None` where it holds none or `zone` is `None`.
fn of_zone(ty: &FieldType, zone: Option<&HostZone<'_>>) -> Option<FieldType> {
    let zone = zone?;
    match ty {
        FieldType::Option { inner } => {
            of_zone(inner, Some(zone)).map(|t| FieldType::Option { inner: Box::new(t) })
        }
        FieldType::PosixctOpen {
            round_to_microsecond,
        } => Some(FieldType::Posixct {
            zone: zone.name().map(Into::into),
            round_to_microsecond: *round_to_microsecond,
        }),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn int() -> FieldType {
        FieldType::Integer(Default::default())
    }

    fn dbl() -> FieldType {
        FieldType::Double(Default::default())
    }

    fn of<'t>(
        column: ColumnCells,
        value: GivenCells<'_>,
        same: bool,
        ty: Option<&'t FieldType>,
    ) -> Option<StoredAs<'t>> {
        StoredAs::of(column, value, same, None, || ty.map(Cow::Borrowed))
    }

    #[test]
    fn a_value_of_the_columns_storage_is_given_and_reads_no_type() {
        let got = StoredAs::of(
            ColumnCells::Other,
            GivenCells::Other,
            true,
            None,
            || -> Option<Cow<'_, FieldType>> { panic!("the route reads no type") },
        );
        assert_eq!(got, Some(StoredAs::Given));
        let got = StoredAs::of(
            ColumnCells::Integers,
            GivenCells::Missing,
            false,
            None,
            || -> Option<Cow<'_, FieldType>> { panic!("the route reads no type") },
        );
        assert_eq!(got, Some(StoredAs::Missing));
    }

    #[test]
    fn integers_enter_a_column_of_doubles_as_doubles() {
        let t = dbl();
        assert_eq!(
            of(ColumnCells::Doubles, GivenCells::Integers, false, Some(&t)),
            Some(StoredAs::Doubles(Cow::Borrowed(&t)))
        );
        assert_eq!(
            of(ColumnCells::Doubles, GivenCells::Integers, false, None),
            Some(StoredAs::Doubles(Cow::Owned(dbl())))
        );
    }

    #[test]
    fn whole_doubles_enter_a_column_of_integers_as_integers() {
        let t = int();
        let na = f64::from_bits(0x7FF0_0000_0000_07A2);
        assert_eq!(
            of(
                ColumnCells::Integers,
                GivenCells::Doubles(&[1.0, -3.0, na, -na]),
                false,
                Some(&t)
            ),
            Some(StoredAs::Integers(Cow::Borrowed(&t)))
        );
        assert_eq!(
            of(
                ColumnCells::Integers,
                GivenCells::Doubles(&[2.0]),
                false,
                None
            ),
            Some(StoredAs::Integers(Cow::Owned(int())))
        );
        for bad in [1.5, f64::NAN, f64::INFINITY, f64::NEG_INFINITY, 3e9] {
            assert_eq!(
                of(
                    ColumnCells::Integers,
                    GivenCells::Doubles(&[1.0, bad]),
                    false,
                    Some(&t)
                ),
                Some(StoredAs::Fractions),
                "{bad}"
            );
        }
    }

    #[test]
    fn any_other_value_is_checked_by_the_type_of_the_cells() {
        let t = FieldType::Date;
        assert_eq!(
            of(ColumnCells::Other, GivenCells::Integers, false, Some(&t)),
            Some(StoredAs::ByType(Cow::Borrowed(&t)))
        );
        assert_eq!(of(ColumnCells::Other, GivenCells::Other, false, None), None);
    }

    #[test]
    fn the_cells_of_an_open_date_time_column_take_its_zone() {
        let open = FieldType::PosixctOpen {
            round_to_microsecond: false,
        };
        let opt = FieldType::Option {
            inner: Box::new(open.clone()),
        };
        let zone = HostZone::Named(Cow::Borrowed("Europe/Athens"));
        let closed = FieldType::Posixct {
            zone: Some("Europe/Athens".into()),
            round_to_microsecond: false,
        };
        let got = StoredAs::of(
            ColumnCells::Other,
            GivenCells::Other,
            false,
            Some(&zone),
            || Some(Cow::Borrowed(&opt)),
        );
        assert_eq!(
            got,
            Some(StoredAs::ByType(Cow::Owned(FieldType::Option {
                inner: Box::new(closed)
            })))
        );
        let unset = StoredAs::of(
            ColumnCells::Other,
            GivenCells::Other,
            false,
            Some(&HostZone::Unset),
            || Some(Cow::Borrowed(&open)),
        );
        assert_eq!(
            unset,
            Some(StoredAs::ByType(Cow::Owned(FieldType::Posixct {
                zone: None,
                round_to_microsecond: false
            })))
        );
        // A column that holds no date-times keeps the open type.
        let other = StoredAs::of(ColumnCells::Other, GivenCells::Other, false, None, || {
            Some(Cow::Borrowed(&open))
        });
        assert_eq!(other, Some(StoredAs::ByType(Cow::Borrowed(&open))));
    }

    #[test]
    fn the_cells_of_an_open_factor_column_take_its_levels() {
        let levels = || -> Option<Box<[Box<str>]>> { Some(["a", "b"].map(Box::from).into()) };
        let opt = |t: FieldType| FieldType::Option { inner: Box::new(t) };
        for (ordered, missing) in [(false, false), (true, false), (false, true)] {
            let open = FieldType::FactorOpen { ordered, missing };
            let closed = FieldType::Factor {
                levels: levels().unwrap(),
                ordered,
                missing,
            };
            let got = closed_to_levels(Cow::Borrowed(&open), levels);
            assert_eq!(*got, closed);
            let given = opt(open.clone());
            let got = closed_to_levels(Cow::Borrowed(&given), levels);
            assert_eq!(*got, opt(closed));
            // A column without levels to give keeps the open type.
            assert_eq!(*closed_to_levels(Cow::Borrowed(&open), || None), open);
        }
        let stated = FieldType::Factor {
            levels: ["x"].map(Box::from).into(),
            ordered: false,
            missing: false,
        };
        for ty in [stated, opt(FieldType::Date), int()] {
            let got = closed_to_levels(Cow::Borrowed(&ty), || panic!("the type reads no levels"));
            assert_eq!(*got, ty);
        }
    }

    #[test]
    fn whole_integers_writes_rs_integers_and_stops_at_a_fraction() {
        let na = f64::from_bits(0x7FF0_0000_0000_07A2);
        let mut out = [0; 5];
        assert!(whole_integers(
            &[1.0, -2.0, na, -na, 2147483647.0],
            &mut out
        ));
        assert_eq!(out, [1, -2, i32::MIN, i32::MIN, i32::MAX]);
        let mut out = [0; 3];
        assert!(!whole_integers(&[4.0, 0.5, 6.0], &mut out));
        assert_eq!(out[0], 4);
        assert!(!whole_integers(&[-2147483648.0], &mut [0]));
        assert!(whole_integers(&[], &mut []));
    }
}
