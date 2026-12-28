//! The text of a number, a date, a date-time, and a logical, as every reader of text takes it: a column of a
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

/// The number of ASCII digits at the start of `t`, read eight at a time.
fn digits(t: &str) -> usize {
    const EACH: u64 = u64::from_ne_bytes([1; 8]);
    let mut n = 0;
    let (words, rest) = t.as_bytes().as_chunks::<8>();
    for word in words {
        // A digit gives 0 to 9, and 0x76 more sets the high bit of a byte from 10 on. The
        // high bits are kept apart, so that no byte carries into the next.
        let v = u64::from_le_bytes(*word) ^ (EACH * 0x30);
        let other = (((v & (EACH * 0x7F)) + EACH * 0x76) | v) & (EACH * 0x80);
        if other != 0 {
            return n + other.trailing_zeros() as usize / 8;
        }
        n += 8;
    }
    n + rest.iter().take_while(|b| b.is_ascii_digit()).count()
}

/// The parts of the text of a decimal number, `None` for another text.
pub fn decimal(t: &str) -> Option<Decimal<'_>> {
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

/// Whether [`double()`] reads `t`. The value of a number of at most 15 whole digits, without
/// an exponent, a plus, or a zero before them, is not formed: it is finite, and a double
/// holds a whole one exactly.
pub fn is_double(t: &str, declared: bool) -> bool {
    let is_plain = |d: Decimal<'_>| {
        let has_zero = d.whole.len() > 1 && d.whole.starts_with('0');
        !d.exponent && !d.plus && !has_zero && d.whole.len() <= 15
    };
    decimal(t).is_some_and(is_plain) || double(t, declared).is_some()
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

/// The microseconds since 1970-01-01T00:00:00Z of an ISO 8601 date-time with an
/// offset: `2020-01-31T12:00:00Z`, `2020-01-31 12:00:00.5+02:00`, `2020-01-31 12:00+02`,
/// and `2020-01-31 12:00:00+0200`. The offset is `Z`, or a sign and its hours, with
/// its minutes after a colon or without one. One outside the range of
/// `type_posixct()` (`crate::access::POSIXCT_MICROS`) reads as none, as [`crate::civil::parse()`] reads one.
pub fn datetime(t: &str) -> Option<i64> {
    instant(t).filter(|m| in_range(*m))
}

/// Whether the microseconds `m` of a date-time or of a clock reading are in the
/// range of `type_posixct()` and `type_civil_datetime()`
/// (`crate::access::POSIXCT_MICROS`).
pub fn in_range(m: i64) -> bool {
    m.unsigned_abs() <= crate::access::POSIXCT_MICROS as u64
}

/// The microseconds of a date-time with an offset, in range or not: a missing
/// code such as `9999-12-31T00:00:00Z` names a stored value beyond the range.
pub fn instant(t: &str) -> Option<i64> {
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

/// The microseconds of a date-time without an offset, in range or not, as
/// [`instant()`] gives those of one with an offset.
pub fn reading(t: &str) -> Option<i64> {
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

#[cfg(test)]
mod tests {
    use super::*;

    /// The number of digits at the start of `t`, one byte at a time.
    fn by_byte(t: &str) -> usize {
        t.bytes().take_while(u8::is_ascii_digit).count()
    }

    #[test]
    fn digits_stop_at_every_other_byte() {
        for at in 0..20 {
            for c in (0..=255u8).map(char::from) {
                let t = format!("{}{c}{}", "7".repeat(at), "0".repeat(20 - at));
                assert_eq!(digits(&t), by_byte(&t), "{t:?}");
            }
            let t = "9".repeat(at);
            assert_eq!(digits(&t), at);
        }
    }

    /// Random numbers of 1 to 24 digits on each side of the point, with zeros before them, a
    /// sign, and an exponent, read as the double that `str::parse()` gives, bit by bit; one
    /// changed character is read as the grammar of a decimal number states.
    #[test]
    fn random_numbers_read_as_parse_reads_them() {
        let mut state = 0x9E37_79B9_7F4A_7C15_u64;
        let mut next = |n: usize| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            (state >> 33) as usize % n
        };
        let mut read = 0;
        for _ in 0..200_000 {
            let mut t = String::from(["", "", "-", "+"][next(4)]);
            t.push_str(&"0".repeat([0, 0, 1, 9][next(4)]));
            let mut add = |t: &mut String, most: usize| {
                for _ in 0..next(most) {
                    t.push(char::from(b'0' + next(10) as u8));
                }
            };
            add(&mut t, 25);
            let has_point = t.len() % 3 != 0;
            if has_point {
                t.push('.');
                add(&mut t, 25);
            }
            if t.len() % 5 == 0 {
                t.push_str(["e", "E-", "e+"][next(3)]);
                t.push_str(&next(340).to_string());
            }
            if next(8) == 0 && !t.is_empty() {
                let at = next(t.len());
                let other = ["x", "/", ":", ".", " ", "e", "é", "-", ""][next(9)];
                t.replace_range(at..=at, other);
            }

            let parts = decimal(&t);
            let unsigned = t.strip_prefix(['-', '+']).unwrap_or(&t);
            let whole = &unsigned[..by_byte(unsigned)];
            if let Some(d) = &parts {
                assert_eq!(d.whole, whole, "{t:?}");
                if d.point {
                    let after = &unsigned[whole.len() + 1..];
                    assert_eq!(d.fraction, &after[..by_byte(after)], "{t:?}");
                }
            }
            // `str::parse()` also reads the names of the infinite values and of `NaN`, which
            // no text here holds.
            let parsed = t.parse::<f64>().ok();
            assert_eq!(parts.is_some(), parsed.is_some(), "{t:?}");
            if let Some(v) = double(&t, true) {
                assert_eq!(Some(v.to_bits()), parsed.map(f64::to_bits), "{t:?}");
                read += 1;
            } else if let Some(v) = parsed {
                // Refused: an infinite value, or a whole number that no double holds.
                let digits = whole.trim_start_matches('0');
                assert!(
                    v.is_infinite() || format!("{:.0}", v.abs()) != digits,
                    "{t:?}"
                );
            }
            for declared in [false, true] {
                let is_read = double(&t, declared).is_some();
                assert_eq!(is_double(&t, declared), is_read, "{t:?}");
            }
        }
        assert!(read > 100_000, "{read}");
    }
}
