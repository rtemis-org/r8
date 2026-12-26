//! The text of a scalar, in each of two grammars.
//!
//! A declared type reads every text that has one meaning as that type: `+5`, `007`,
//! and `5.` are numbers. Inference reads a text as a type where the type gives the
//! text's whole meaning back: `007` may be an identifier, and is text. Spaces around
//! a number, a logical, or a date are not part of it.

use rtemis_r8::cell_text::{beyond_whole, decimal};
pub use rtemis_r8::cell_text::{date, double, trim};

/// `TRUE`, `True`, `true`, and their opposites.
pub fn logical(t: &str) -> Option<bool> {
    match t {
        "TRUE" | "True" | "true" => Some(true),
        "FALSE" | "False" | "false" => Some(false),
        _ => None,
    }
}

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

/// The microseconds since 1970-01-01T00:00:00Z of an ISO 8601 date-time with an
/// offset: `2020-01-31T12:00:00Z`, `2020-01-31 12:00:00.5+02:00`, `2020-01-31 12:00+02`,
/// and `2020-01-31 12:00:00+0200`. The offset is `Z`, or a sign and its hours, with
/// its minutes after a colon or without one. One outside the range of
/// `type_posixct()` (`rtemis_r8::access::POSIXCT_MICROS`) reads as none, as [`clock()`] reads one.
pub fn datetime(t: &str) -> Option<i64> {
    instant(t).filter(|m| in_range(*m))
}

/// Whether the microseconds `m` of a date-time or of a clock reading are in the
/// range of `type_posixct()` and `type_civil_datetime()`
/// (`rtemis_r8::access::POSIXCT_MICROS`).
pub(crate) fn in_range(m: i64) -> bool {
    m.unsigned_abs() <= rtemis_r8::access::POSIXCT_MICROS as u64
}

/// The microseconds of a date-time with an offset, in range or not: a missing
/// code such as `9999-12-31T00:00:00Z` names a stored value beyond the range.
pub(crate) fn instant(t: &str) -> Option<i64> {
    let (clock, at) = clock_part(t)?;
    let b = t.as_bytes();
    let offset = match b.get(at)? {
        b'Z' if b.len() == at + 1 => 0,
        sign @ (b'+' | b'-') => {
            let h = two(b, at + 1)?;
            let m = match b.len() - at {
                3 => 0,
                5 => two(b, at + 3)?,
                6 if b[at + 3] == b':' => two(b, at + 4)?,
                _ => return None,
            };
            if h > 23 || m > 59 {
                return None;
            }
            let o = h * 3600 + m * 60;
            if *sign == b'-' { -o } else { o }
        }
        _ => return None,
    };
    Some(clock - offset * 1_000_000)
}

/// The civil date-time of a date-time without an offset, `2020-01-31 12:00:00`,
/// `2020-01-31T12:00:00.5`, or `2020-01-31 12:00`, as the microseconds since
/// the civil reading 1970-01-01 00:00:00, within the range of the type
/// (`rtemis_r8::civil::parse()`).
pub fn clock(t: &str) -> Option<i64> {
    rtemis_r8::civil::parse(t)
}

/// The microseconds of a date-time without an offset, in range or not, as
/// [`instant()`] gives those of one with an offset.
pub(crate) fn reading(t: &str) -> Option<i64> {
    clock_part(t)
        .filter(|(_, at)| *at == t.len())
        .map(|(m, _)| m)
}

/// Two digits at `k`.
fn two(b: &[u8], k: usize) -> Option<i64> {
    let (x, y) = (*b.get(k)?, *b.get(k + 1)?);
    (x.is_ascii_digit() && y.is_ascii_digit())
        .then(|| i64::from(x - b'0') * 10 + i64::from(y - b'0'))
}

/// The microseconds of the date and the time of day at the start of a date-time,
/// and the place after them. The seconds may be left out, and a fraction of a
/// second follows seconds alone.
fn clock_part(t: &str) -> Option<(i64, usize)> {
    let b = t.as_bytes();
    if b.len() < 16 || !matches!(b[10], b'T' | b' ') || b[13] != b':' {
        return None;
    }
    let days = i64::from(date(t.get(..10)?)?);
    let (h, m) = (two(b, 11)?, two(b, 14)?);
    let seconds = b.get(16) == Some(&b':');
    let s = if seconds { two(b, 17)? } else { 0 };
    if h > 23 || m > 59 || s > 59 {
        return None;
    }
    let mut at = if seconds { 19 } else { 16 };
    let mut micros = 0;
    if seconds && b.get(at) == Some(&b'.') {
        let n = b[at + 1..]
            .iter()
            .take_while(|b| b.is_ascii_digit())
            .count();
        if n == 0 || n > 6 {
            return None;
        }
        for k in 0..6 {
            let d = if k < n {
                i64::from(b[at + 1 + k] - b'0')
            } else {
                0
            };
            micros = micros * 10 + d;
        }
        at += 1 + n;
    }
    Some((
        (days * 86_400 + h * 3600 + m * 60 + s) * 1_000_000 + micros,
        at,
    ))
}
