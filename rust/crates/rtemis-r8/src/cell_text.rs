//! The text of a number and of a date, as every reader of text takes it: a column of a
//! file and a function of an expression.
//!
//! A declared type reads every text that has one meaning as that type: `+5`, `007`,
//! and `5.` are numbers. Inference reads a text as a type where the type gives the
//! text's whole meaning back: `007` may be an identifier, and is text.

use crate::canonical::days_from_civil;

/// The digits of 2^53, the greatest integer below which a double holds every one.
const WHOLE: &str = "9007199254740992";

/// The text without the spaces and tabs around it.
pub fn trim(t: &str) -> &str {
    t.trim_matches([' ', '\t'])
}

/// The digits of a decimal number: those before and after the point, and of the
/// exponent.
pub struct Decimal<'t> {
    /// Whether it begins with `+`.
    pub plus: bool,
    /// The digits before the point.
    pub whole: &'t str,
    /// Whether it has a point.
    pub point: bool,
    /// The digits after the point.
    pub fraction: &'t str,
    /// Whether it has an exponent.
    pub exponent: bool,
}

/// The parts of the text of a decimal number, `None` for another text.
pub fn decimal(t: &str) -> Option<Decimal<'_>> {
    let digits = |t: &str| t.bytes().take_while(u8::is_ascii_digit).count();
    let plus = t.starts_with('+');
    let t = t.strip_prefix(['-', '+']).unwrap_or(t);
    let n = digits(t);
    let (whole, mut rest) = t.split_at(n);
    let mut fraction = "";
    let point = rest.starts_with('.');
    if point {
        let after = &rest[1..];
        let k = digits(after);
        (fraction, rest) = after.split_at(k);
    }
    if whole.is_empty() && fraction.is_empty() {
        return None;
    }
    let exponent = rest.starts_with(['e', 'E']);
    if exponent {
        let after = &rest[1..];
        let after = after.strip_prefix(['-', '+']).unwrap_or(after);
        if after.is_empty() || digits(after) != after.len() {
            return None;
        }
    } else if !rest.is_empty() {
        return None;
    }
    Some(Decimal {
        plus,
        whole,
        point,
        fraction,
        exponent,
    })
}

/// Whether the digits of a whole number, without zeros before them, are of a
/// number beyond 2^53.
pub fn beyond_whole(digits: &str) -> bool {
    digits.len() > WHOLE.len() || (digits.len() == WHOLE.len() && digits > WHOLE)
}

/// A double: `NaN`, `Inf`, `Infinity`, `-Inf`, and `-Infinity` read as `NaN`
/// and the infinite values in every inferred or declared column of doubles, as
/// the default type of a raven's column of doubles admits them. A whole number,
/// without an exponent and with no digit but zeros after a point, reads where a
/// double holds it exactly: `9007199254740993` (2^53 + 1) does not read, and
/// 2^60 does.
pub fn double(t: &str, declared: bool) -> Option<f64> {
    match t {
        "NaN" => return Some(f64::NAN),
        "Inf" | "Infinity" => return Some(f64::INFINITY),
        "-Inf" | "-Infinity" => return Some(f64::NEG_INFINITY),
        _ => {}
    }
    let d = decimal(t)?;
    if !declared && (d.plus || (d.whole.len() > 1 && d.whole.starts_with('0'))) {
        return None;
    }
    // A long number without a point is an identifier more often than a quantity,
    // and a double does not hold its digits. Its digits are compared, not its
    // double: the double nearest to 2^53 + 1 is 2^53.
    if !declared && !d.point && !d.exponent && beyond_whole(d.whole) {
        return None;
    }
    let v: f64 = t.parse().ok().filter(|v: &f64| v.is_finite())?;
    let whole = !d.exponent && d.fraction.bytes().all(|b| b == b'0');
    let digits = d.whole.trim_start_matches('0');
    if whole && beyond_whole(digits) && format!("{:.0}", v.abs()) != digits {
        return None;
    }
    Some(v)
}

/// `TRUE`, `True`, `true`, and their opposites.
pub fn logical(t: &str) -> Option<bool> {
    match t {
        "TRUE" | "True" | "true" => Some(true),
        "FALSE" | "False" | "false" => Some(false),
        _ => None,
    }
}

/// The days since 1970-01-01 of an ISO 8601 date, `2020-01-31`.
pub fn date(t: &str) -> Option<i32> {
    let b: &[u8; 10] = t.as_bytes().try_into().ok()?;
    if b[4] != b'-' || b[7] != b'-' {
        return None;
    }
    let mut n = [0i64; 3];
    for (v, part) in n.iter_mut().zip([&b[..4], &b[5..7], &b[8..]]) {
        for c in part {
            if !c.is_ascii_digit() {
                return None;
            }
            *v = *v * 10 + i64::from(c - b'0');
        }
    }
    let [y, m, d] = n;
    day(y, m, d)
}

/// The days since 1970-01-01 of the day `d` of the month `m` of the year `y`, `None` for a
/// day that the calendar does not have.
pub fn day(y: i64, m: i64, d: i64) -> Option<i32> {
    let leap = y % 4 == 0 && (y % 100 != 0 || y % 400 == 0);
    let last = match m {
        4 | 6 | 9 | 11 => 30,
        2 => 28 + i64::from(leap),
        _ => 31,
    };
    if !(1..=12).contains(&m) || !(1..=last).contains(&d) {
        return None;
    }
    i32::try_from(days_from_civil(y, m, d)).ok()
}
