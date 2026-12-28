//! The text of a scalar, in each of two grammars.
//!
//! A declared type reads every text that has one meaning as that type: `+5`, `007`,
//! and `5.` are numbers. Inference reads a text as a type where the type gives the
//! text's whole meaning back: `007` may be an identifier, and is text. Spaces around
//! a number, a logical, or a date are not part of it.

use rtemis_r8::cell_text::{beyond_whole, decimal};
pub use rtemis_r8::cell_text::{date, datetime, double, is_double, logical, trim};
pub(crate) use rtemis_r8::cell_text::{in_range, instant, reading};

/// A whole number in the domain of R8's integers, -2147483647 to 2147483647.
pub fn integer(t: &str, declared: bool) -> Option<i32> {
    // The common text: digits without a sign and a zero before them.
    let b = t.as_bytes();
    if (1..10).contains(&b.len())
        && (b[0] != b'0' || b.len() == 1)
        && b.iter().all(u8::is_ascii_digit)
    {
        return Some(b.iter().fold(0, |v, c| v * 10 + i32::from(c - b'0')));
    }
    let d = decimal(t)?;
    let zeros = d.fraction.bytes().all(|b| b == b'0');
    let whole = if declared {
        // `40.0` is 40.
        !d.exponent && zeros && !d.whole.is_empty()
    } else {
        !d.plus && !d.point && !d.exponent && (d.whole.len() == 1 || !d.whole.starts_with('0'))
    };
    if !whole || (!declared && t == "-0") {
        return None;
    }
    let sign = if t.starts_with('-') { -1 } else { 1 };
    let v = d.whole.parse::<i64>().ok()? * sign;
    i32::try_from(v).ok().filter(|v| *v != i32::MIN)
}

/// The side of a limit: a value below its number, or above it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Side {
    /// `<`, `<=`, or `≤`.
    Below,
    /// `>`, `>=`, or `≥`.
    Above,
}

/// A limit: `<`, `<=`, `≤`, `>`, `>=`, or `≥`, optional spaces, and a finite number
/// of the inference grammar, such as `<0.3`, `> 1000`, and `≤5`.
pub fn limit(t: &str) -> Option<(Side, f64)> {
    let below = ["<=", "\u{2264}", "<"];
    let above = [">=", "\u{2265}", ">"];
    let (side, rest) = below
        .iter()
        .find_map(|p| t.strip_prefix(p).map(|r| (Side::Below, r)))
        .or_else(|| {
            above
                .iter()
                .find_map(|p| t.strip_prefix(p).map(|r| (Side::Above, r)))
        })?;
    double(trim(rest), false)
        .filter(|v| v.is_finite())
        .map(|v| (side, v))
}

/// Whether a text is a number of the declared grammar alone: one with a zero before
/// its digits (`02139`), a sign `+`, or a whole number beyond 2^53. Such a number
/// marks a column of identifiers.
pub fn marks_identifier(t: &str) -> bool {
    double(t, false).is_none()
        && decimal(t).is_some_and(|d| {
            d.plus
                || (d.whole.len() > 1 && d.whole.starts_with('0'))
                || (!d.point && !d.exponent && beyond_whole(d.whole))
        })
}

/// Whether a text holds a digit.
pub fn has_digit(t: &str) -> bool {
    t.bytes().any(|b| b.is_ascii_digit())
}

/// The civil date-time of a date-time without an offset, `2020-01-31 12:00:00`,
/// `2020-01-31T12:00:00.5`, or `2020-01-31 12:00`, as the microseconds since
/// the civil reading 1970-01-01 00:00:00, within the range of the type
/// (`rtemis_r8::civil::parse()`).
pub fn clock(t: &str) -> Option<i64> {
    rtemis_r8::civil::parse(t)
}
