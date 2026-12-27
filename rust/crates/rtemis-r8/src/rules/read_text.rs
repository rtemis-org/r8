//! The values that `parse_double()` and the other functions named `parse_*()` read from a
//! string, by the grammar of a declared column of a file ([`crate::cell_text`]), by a format
//! of dates, by the strings that a call states for true and false, or in the zone of a call.

use super::date_format::DateFormat;
use super::eval_error::Undefined;
use crate::cell_text;
use crate::civil::{Refusal, Zone};

/// The number that `text` writes, without the spaces around it: `+5`, `007`, `1e3`,
/// `NaN`, and `-Inf` are numbers. A decimal comma, a unit, and a whole number that a
/// double cannot hold are none.
pub(super) fn double(text: &str) -> Result<f64, Undefined> {
    let read = cell_text::double(cell_text::trim(text), true);
    read.ok_or_else(|| cause(text, Undefined::NotNumber))
}

/// The days since 1970-01-01 of the date that `text` writes, without the spaces around
/// it: in `format`, and as `2026-01-31` without one.
pub(super) fn date(text: &str, format: Option<&DateFormat>) -> Result<i32, Undefined> {
    let t = cell_text::trim(text);
    let read = format.map_or_else(|| cell_text::date(t), |f| f.read(t));
    read.ok_or_else(|| cause(text, Undefined::NotDate))
}

/// The strings that a call of `parse_logical()` states for true and for false, without the
/// spaces around them. No string stands for both.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LogicalStrings {
    trues: Box<[Box<str>]>,
    falses: Box<[Box<str>]>,
}

impl LogicalStrings {
    /// The strings `trues` and `falses`, and the first one of both as the error.
    pub(super) fn new<T: AsRef<str>>(trues: &[T], falses: &[T]) -> Result<LogicalStrings, String> {
        let trimmed = |of: &[T]| -> Box<[Box<str>]> {
            of.iter()
                .map(|x| cell_text::trim(x.as_ref()).into())
                .collect()
        };
        let (trues, falses) = (trimmed(trues), trimmed(falses));
        match trues.iter().find(|x| falses.contains(x)) {
            Some(x) => Err(x.to_string()),
            None => Ok(LogicalStrings { trues, falses }),
        }
    }
}

/// The logical that `text` writes, without the spaces around it: one of the strings `of`,
/// and without them `TRUE`, `True`, or `true`, or their opposites.
pub(super) fn logical(text: &str, of: Option<&LogicalStrings>) -> Result<bool, Undefined> {
    let t = cell_text::trim(text);
    let is_in = |of: &[Box<str>]| of.iter().any(|x| **x == *t);
    let read = match of {
        None => cell_text::logical(t),
        Some(of) if is_in(&of.trues) => Some(true),
        Some(of) => is_in(&of.falses).then_some(false),
    };
    read.ok_or_else(|| cause(text, Undefined::NotLogical))
}

/// The instant that `text` writes, without the spaces around it, in microseconds since
/// 1970-01-01T00:00:00Z: by its offset, and without one as a clock of `zone` reads.
pub(super) fn instant(text: &str, zone: Option<&Zone>) -> Result<i64, Undefined> {
    let t = cell_text::trim(text);
    if let Some(m) = cell_text::datetime(t) {
        return Ok(m);
    }
    let clock = crate::civil::parse(t).ok_or_else(|| cause(text, Undefined::NotDateTime))?;
    let zone = zone.ok_or(Undefined::LacksOffset)?;
    zone.instant(clock).map_err(|why| match why {
        Refusal::Skipped { .. } => Undefined::SkippedReading,
        Refusal::Repeated { .. } => Undefined::RepeatedReading,
        Refusal::UnknownZone | Refusal::OutOfRange => Undefined::NotDateTime,
    })
}

/// The civil date-time that `text` writes, without the spaces around it, in microseconds
/// since the civil reading 1970-01-01T00:00:00.
pub(super) fn civil(text: &str) -> Result<i64, Undefined> {
    let t = cell_text::trim(text);
    crate::civil::parse(t).ok_or_else(|| match cell_text::datetime(t) {
        Some(_) => Undefined::HasOffset,
        None => cause(text, Undefined::NotDateTime),
    })
}

/// Why `text` does not read: it is empty or holds white space alone, or `other`.
fn cause(text: &str, other: Undefined) -> Undefined {
    match text.trim().is_empty() {
        true => Undefined::EmptyText,
        false => other,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_number_reads_as_a_declared_column_reads_it() {
        let numbers = [
            (" 5.4\t", 5.4),
            ("+5", 5.0),
            ("007", 7.0),
            ("-.5", -0.5),
            ("1e3", 1000.0),
            ("-Inf", f64::NEG_INFINITY),
        ];
        for (text, x) in numbers {
            assert_eq!(double(text), Ok(x), "{text}");
        }
        assert!(double("NaN").is_ok_and(f64::is_nan));
        for text in ["<0.3", "NA", "1,5", "5 mg", "0x10", "9007199254740993", "٣"] {
            assert_eq!(double(text), Err(Undefined::NotNumber), "{text}");
        }
        for text in ["", "  ", "\u{a0}"] {
            assert_eq!(double(text), Err(Undefined::EmptyText), "{text:?}");
            assert_eq!(date(text, None), Err(Undefined::EmptyText), "{text:?}");
            assert_eq!(logical(text, None), Err(Undefined::EmptyText), "{text:?}");
        }
    }

    #[test]
    fn a_date_time_reads_by_its_offset_or_in_the_zone_of_the_call() {
        const HOUR: i64 = 3_600_000_000;
        let oslo = Zone::from_name("Europe/Oslo").expect("a zone");
        for (text, zone, hours) in [
            ("1970-01-01T10:00Z", None, 10),
            (" 1970-01-01 10:00:00+02:00", None, 8),
            ("1970-01-01 10:00", Some(&oslo), 9),
            ("1970-01-01 10:00Z", Some(&oslo), 10),
        ] {
            assert_eq!(instant(text, zone), Ok(hours * HOUR), "{text}");
        }
        for (text, zone, why) in [
            ("1970-01-01 10:00", None, Undefined::LacksOffset),
            ("2026-03-29 02:30", Some(&oslo), Undefined::SkippedReading),
            ("2026-10-25 02:30", Some(&oslo), Undefined::RepeatedReading),
            ("1970-01-01", Some(&oslo), Undefined::NotDateTime),
            ("1/2/2026 10:00", None, Undefined::NotDateTime),
            (" ", None, Undefined::EmptyText),
        ] {
            assert_eq!(instant(text, zone), Err(why), "{text}");
        }
        assert_eq!(civil(" 1970-01-01T10:00 "), Ok(10 * HOUR));
        for (text, why) in [
            ("1970-01-01T10:00Z", Undefined::HasOffset),
            ("1970-01-01", Undefined::NotDateTime),
            ("", Undefined::EmptyText),
        ] {
            assert_eq!(civil(text), Err(why), "{text}");
        }
    }

    #[test]
    fn a_logical_reads_by_the_strings_of_a_file_or_by_those_of_the_call() {
        for (text, x) in [("TRUE", true), (" True\t", true), ("false", false)] {
            assert_eq!(logical(text, None), Ok(x), "{text}");
        }
        for text in ["tRUE", "T", "1", "yes", "NA"] {
            assert_eq!(logical(text, None), Err(Undefined::NotLogical), "{text}");
        }
        let of = LogicalStrings::new(&["Yes", " Y "], &["No", ""]).expect("no string of both");
        for (text, x) in [("Yes", true), ("Y", true), (" No", false), (" ", false)] {
            assert_eq!(logical(text, Some(&of)), Ok(x), "{text}");
        }
        for text in ["yes", "TRUE"] {
            assert_eq!(
                logical(text, Some(&of)),
                Err(Undefined::NotLogical),
                "{text}"
            );
        }
        assert_eq!(
            LogicalStrings::new(&["1", "x"], &["0", "x "]),
            Err("x".into())
        );
    }
}
