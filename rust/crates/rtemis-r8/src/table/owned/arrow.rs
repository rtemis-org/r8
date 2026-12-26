//! The cells of a column in the memory layout of Apache Arrow, for a host that hands
//! them to a reader of Arrow without a copy of its own.

use std::borrow::Cow;
use std::sync::Arc;

use super::OwnedColumn;
use crate::access::{count_where, is_na_real};
use crate::memory::{MemoryRefusal, try_collect};

mod given;

pub use given::{GivenBuffers, GivenValues};

/// The part of a call's memory that the buffers take, which a refusal names.
const PART: &str = "the arrays";

/// The cells of a column in Arrow's layout ([`OwnedColumn::arrow_buffers()`]).
#[derive(Debug, Clone, PartialEq)]
pub struct ArrowBuffers<'a> {
    /// The cells. What stands in the place of a missing one is not stated, but for a
    /// logical, whose bit is 0, a factor, whose code is 0, and a text, which is empty.
    pub values: ArrowValues<'a>,
    /// Arrow's validity bitmap: the bit `i % 8` of the byte `i / 8`, from the lowest,
    /// is 1 where the cell `i` holds a value, a `NaN` that is not the missing double
    /// among them. The bits past the last cell are 0. `None` where no cell is missing,
    /// and only there.
    pub validity: Option<Vec<u8>>,
    /// The number of missing cells, Arrow's null count.
    pub missing: usize,
}

/// The values of [`ArrowBuffers`], one variant for each kind of column, with the type
/// of Arrow that each has.
#[derive(Debug, Clone, PartialEq)]
pub enum ArrowValues<'a> {
    /// `bool`: a bit for each cell, in the order of the validity bitmap; the bits past
    /// the last cell are 0.
    Logical(Vec<u8>),
    /// `int32`.
    Integer(&'a [i32]),
    /// `float64`.
    Double(&'a [f64]),
    /// `large_utf8`: the text of the cell `i` is `bytes[offsets[i]..offsets[i + 1]]`,
    /// in UTF-8.
    Character {
        /// One offset more than the cells, so one for a column without a cell. No
        /// offset is less than the one before it, and each fits an `i64`. The first is
        /// above 0 where the column is a slice of a longer one.
        offsets: Cow<'a, [u64]>,
        /// The bytes that the offsets index, which may hold texts of other cells
        /// before the first offset and after the last.
        bytes: Cow<'a, [u8]>,
    },
    /// `date32`: the days since 1970-01-01.
    Date(&'a [i32]),
    /// `timestamp[us, tz]`: the microseconds since 1970-01-01T00:00:00Z.
    DateTime {
        /// The microseconds.
        cells: &'a [i64],
        /// The zone in which a host shows them, `None` where it is unset.
        zone: Option<&'a str>,
    },
    /// `timestamp[us]`: the microseconds since the civil reading 1970-01-01 00:00:00.
    CivilDatetime(&'a [i64]),
    /// `dictionary<int32, utf8>`.
    Factor {
        /// The place of each cell's level in `levels`, from 0.
        codes: Vec<i32>,
        /// The levels, in order.
        levels: &'a Arc<[Box<str>]>,
        /// Whether the factor is ordered.
        ordered: bool,
    },
}

/// The bits of `cells`, 1 where `is` holds, from the lowest bit of the first byte; the
/// bits past the last cell are 0.
fn bits<T: Copy>(cells: &[T], is: impl Fn(T) -> bool) -> Result<Vec<u8>, MemoryRefusal> {
    let byte = |cells: &[T]| {
        let bits = cells.iter().enumerate();
        bits.fold(0, |byte, (i, &x)| byte | (u8::from(is(x)) << i))
    };
    try_collect(cells.chunks(8).map(byte), PART)
}

/// The validity bitmap of `cells`, of which `missing` tells a missing one, and the
/// number of these.
fn validity<T: Copy>(
    cells: &[T],
    missing: impl Fn(T) -> bool,
) -> Result<(Option<Vec<u8>>, usize), MemoryRefusal> {
    let n = count_where(cells, &missing);
    let bitmap = (n > 0).then(|| bits(cells, |x| !missing(x)));
    Ok((bitmap.transpose()?, n))
}

impl OwnedColumn {
    /// `column -> buffers`: the cells in the layout of Apache Arrow, for a host's array,
    /// such as a table of pyarrow or a typed array of a browser. Integers, doubles,
    /// dates, date-times, and the texts of a column that holds each in its place are
    /// borrowed. The bits of logicals, the codes of a factor, the validity bitmap, and
    /// repeated texts that the column holds once are made, so that one kind of column
    /// has one type of Arrow whatever its storage.
    ///
    /// The buffers hold the cells of a sensitive column as those of any other: the
    /// table states which column is sensitive ([`super::Table::sensitive_columns()`]),
    /// and the caller asks it first. They are as long as their cells, without Arrow's
    /// padding to 64 bytes. The refusal is that of the memory of a buffer made.
    pub fn arrow_buffers(&self) -> Result<ArrowBuffers<'_>, MemoryRefusal> {
        let no_integer = |x: i32| x == i32::MIN;
        let no_instant = |x: i64| x == i64::MIN;
        let (values, (validity, missing)) = match self {
            OwnedColumn::Logical(x) => (
                ArrowValues::Logical(bits(x.cells(), |x| x == 1)?),
                validity(x.cells(), no_integer)?,
            ),
            OwnedColumn::Integer(x) => (ArrowValues::Integer(x), validity(x, no_integer)?),
            OwnedColumn::Double(x) => (ArrowValues::Double(x), validity(x, is_na_real)?),
            OwnedColumn::Character(x) => {
                let (offsets, bytes, validity) = x.arrow_parts(PART)?;
                (
                    ArrowValues::Character { offsets, bytes },
                    (validity, x.count_missing()),
                )
            }
            OwnedColumn::Date(x) => (ArrowValues::Date(x), validity(x, no_integer)?),
            OwnedColumn::DateTime(x) => {
                let (cells, zone) = (&x.cells()[..], x.zone());
                (
                    ArrowValues::DateTime { cells, zone },
                    validity(cells, no_instant)?,
                )
            }
            OwnedColumn::CivilDatetime(x) => {
                (ArrowValues::CivilDatetime(x), validity(x, no_instant)?)
            }
            OwnedColumn::Factor(x) => {
                let from_zero = |&c: &i32| if c == i32::MIN { 0 } else { c - 1 };
                let values = ArrowValues::Factor {
                    codes: try_collect(x.codes().iter().map(from_zero), PART)?,
                    levels: x.levels(),
                    ordered: x.is_ordered(),
                };
                (values, validity(x.codes(), no_integer)?)
            }
        };
        Ok(ArrowBuffers {
            values,
            validity,
            missing,
        })
    }
}

#[cfg(test)]
mod tests;
