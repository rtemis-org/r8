//! The format of the dates that `parse_date()` reads: the constant `date_format`,
//! compiled once for each expression.

use crate::cell_text;

/// The names of the months in English, whatever the language of the session. The first
/// three letters of each are its short name.
const MONTHS: [&str; 12] = [
    "January",
    "February",
    "March",
    "April",
    "May",
    "June",
    "July",
    "August",
    "September",
    "October",
    "November",
    "December",
];

/// A part of a text that writes a date.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Part {
    /// A text as it is written.
    Text(Box<str>),
    /// `%Y`: a year of four digits.
    Year,
    /// `%m`: the number of the month, of one or two digits, and of two where `two`
    /// states that another digit may stand beside it.
    Month { two: bool },
    /// `%d`: the day of the month, of the digits of `%m`.
    Day { two: bool },
    /// `%b`, a month's short name, or `%B`, its whole name, in letters of either case.
    Name { short: bool },
}

/// The format of a date: the year, the month, and the day, each once, and the text
/// between them.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DateFormat {
    parts: Vec<Part>,
    /// Whether it is `%Y-%m-%d`, whose dates of ten characters [`cell_text::date()`] reads.
    is_iso: bool,
}

/// Why a text is no format of a date.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum FormatFault {
    /// The year, the month, or the day has no directive, or two.
    NotOnce,
    /// `%y`, a year of two digits, which does not state its century.
    Century,
    /// A directive of a time of day or of a time zone.
    Time,
    /// Another directive, or `%` alone.
    Unknown,
}

impl DateFormat {
    /// The format that `text` states, without the spaces around it, which the text of a
    /// cell is read without as well.
    pub(super) fn new(text: &str) -> Result<DateFormat, FormatFault> {
        let mut parts = Vec::new();
        let mut between = String::new();
        let mut chars = cell_text::trim(text).chars();
        while let Some(c) = chars.next() {
            let part = match c {
                '%' => match chars.next() {
                    Some('%') => {
                        between.push('%');
                        continue;
                    }
                    Some('Y') => Part::Year,
                    Some('m') => Part::Month { two: false },
                    Some('d') => Part::Day { two: false },
                    Some('b') => Part::Name { short: true },
                    Some('B') => Part::Name { short: false },
                    Some('y') => return Err(FormatFault::Century),
                    Some('H' | 'I' | 'M' | 'S' | 'f' | 'p' | 'R' | 'T' | 'z' | 'Z') => {
                        return Err(FormatFault::Time);
                    }
                    _ => return Err(FormatFault::Unknown),
                },
                c => {
                    between.push(c);
                    continue;
                }
            };
            if !between.is_empty() {
                parts.push(Part::Text(std::mem::take(&mut between).into()));
            }
            parts.push(part);
        }
        if !between.is_empty() {
            parts.push(Part::Text(between.into()));
        }
        let count = |of: fn(&Part) -> bool| parts.iter().filter(|p| of(p)).count();
        let counts = [
            count(|p| matches!(p, Part::Year)),
            count(|p| matches!(p, Part::Month { .. } | Part::Name { .. })),
            count(|p| matches!(p, Part::Day { .. })),
        ];
        if counts != [1; 3] {
            return Err(FormatFault::NotOnce);
        }
        for i in 0..parts.len() {
            let is_beside = |at: Option<usize>, is_last: bool| {
                at.and_then(|at| parts.get(at))
                    .is_some_and(|p| p.has_digit(is_last))
            };
            let beside = is_beside(i.checked_sub(1), true) || is_beside(Some(i + 1), false);
            if let Part::Month { two } | Part::Day { two } = &mut parts[i] {
                *two = beside;
            }
        }
        let is_iso = matches!(
            &parts[..],
            [Part::Year, Part::Text(a), Part::Month { .. }, Part::Text(b), Part::Day { .. }]
                if **a == *"-" && **b == *"-"
        );
        Ok(DateFormat { parts, is_iso })
    }

    /// The days since 1970-01-01 of the date that `text` writes in the format; `None` for
    /// another text, and for a day that the calendar does not have.
    pub(super) fn read(&self, text: &str) -> Option<i32> {
        if self.is_iso
            && let Some(day) = cell_text::date(text)
        {
            return Some(day);
        }
        let mut rest = text;
        let (mut y, mut m, mut d) = (0, 0, 0);
        for part in &self.parts {
            match part {
                Part::Text(between) => rest = rest.strip_prefix(&**between)?,
                Part::Year => (y, rest) = digits(rest, 4, 4)?,
                Part::Month { two } => (m, rest) = digits(rest, 1 + usize::from(*two), 2)?,
                Part::Day { two } => (d, rest) = digits(rest, 1 + usize::from(*two), 2)?,
                Part::Name { short } => (m, rest) = month(rest, *short)?,
            }
        }
        rest.is_empty().then(|| cell_text::day(y, m, d)).flatten()
    }
}

impl Part {
    /// Whether the last character of the part, or its first one, is a digit.
    fn has_digit(&self, is_last: bool) -> bool {
        match self {
            Part::Text(t) if is_last => t.ends_with(|c: char| c.is_ascii_digit()),
            Part::Text(t) => t.starts_with(|c: char| c.is_ascii_digit()),
            Part::Name { .. } => false,
            Part::Year | Part::Month { .. } | Part::Day { .. } => true,
        }
    }
}

/// The number at the start of `text`, of `least` to `most` digits, and the text after it.
fn digits(text: &str, least: usize, most: usize) -> Option<(i64, &str)> {
    let is_digit = |b: &u8| b.is_ascii_digit();
    let n = text.bytes().take(most).take_while(is_digit).count();
    let (number, rest) = text.split_at(n);
    let value = number.bytes().fold(0, |v, b| v * 10 + i64::from(b - b'0'));
    (n >= least).then_some((value, rest))
}

/// The month whose name, or whose short name, begins `text`, from 1, and the text after it.
fn month(text: &str, short: bool) -> Option<(i64, &str)> {
    let names = (1..).zip(MONTHS);
    names.into_iter().find_map(|(k, name)| {
        let name = if short { &name[..3] } else { name };
        let (own, rest) = text.split_at_checked(name.len())?;
        own.eq_ignore_ascii_case(name).then_some((k, rest))
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn read(format: &str, text: &str) -> Option<String> {
        let format = DateFormat::new(format).expect("a format");
        let day = format.read(text)?;
        Some(crate::canonical::date_text(i64::from(day)))
    }

    #[test]
    fn a_date_reads_by_its_format() {
        for (format, text) in [
            ("%d/%m/%Y", "31/01/2026"),
            ("%m/%d/%Y", "1/31/2026"),
            ("%Y%m%d", "20260131"),
            ("%d %b %Y", "31 jan 2026"),
            ("%B %d, %Y", "JANUARY 31, 2026"),
            ("%d%b%Y", "31Jan2026"),
            (" %d. %m. %Y ", "31. 1. 2026"),
            ("day %d of %Y-%m, 100%%", "day 31 of 2026-01, 100%"),
        ] {
            assert_eq!(read(format, text).as_deref(), Some("2026-01-31"), "{text}");
        }
        assert_eq!(
            read("%d %B %Y", "1 May 2026").as_deref(),
            Some("2026-05-01")
        );
    }

    /// The reader of ISO 8601 dates, which stands first for `%Y-%m-%d`, takes no text that
    /// the format refuses, and gives the same day.
    #[test]
    fn an_iso_format_reads_as_its_parts_do() {
        let iso = DateFormat::new("%Y-%m-%d").expect("a format");
        assert!(iso.is_iso && !DateFormat::new("%Y/%m/%d").expect("a format").is_iso);
        let parts = DateFormat {
            is_iso: false,
            ..iso.clone()
        };
        for (text, is_date) in [
            ("2026-01-31", true),
            ("2024-02-29", true),
            ("0000-01-01", true),
            ("2026-1-2", true),
            ("2026-01-2", true),
            ("2026-02-30", false),
            ("2023-02-29", false),
            ("2026-00-10", false),
            ("2026-13-01", false),
            ("2026-01-00", false),
            ("2026-01-31 10:30", false),
            ("2026-01-31T10:30", false),
            (" 2026-01-31", false),
            ("2026-01-31 ", false),
            ("2026 -01-31", false),
            ("+2026-01-31", false),
            ("-2026-01-31", false),
            ("+026-01-31", false),
            ("2026-+1-31", false),
            ("202-01-31", false),
            ("202-001-31", false),
            ("20260-01-31", false),
            ("20260-1-31", false),
            ("2026/01/31", false),
            ("2026-01/31", false),
            ("2026-011-1", false),
            ("2026\u{2013}01-31", false),
            ("202\u{663}-01-31", false),
            ("", false),
            ("-", false),
        ] {
            assert_eq!(iso.read(text), parts.read(text), "{text:?}");
            assert_eq!(iso.read(text).is_some(), is_date, "{text:?}");
        }
    }

    /// Two digits belong to a number that touches another digit, so that a text has one
    /// date alone.
    #[test]
    fn another_text_does_not_read() {
        for (format, text) in [
            ("%d/%m/%Y", "31/13/2026"),
            ("%d/%m/%Y", "30/02/2026"),
            ("%d/%m/%Y", "00/01/2026"),
            ("%d/%m/%Y", "1/1/26"),
            ("%d/%m/%Y", "1/1/2026 10:30"),
            ("%d/%m/%Y", "001/1/2026"),
            ("%d/%m/%Y", "1-1-2026"),
            ("%d/%m/%Y", "+1/1/2026"),
            ("%Y%m%d", "2026131"),
            ("%Y1%m-%d", "202611-31"),
            ("%d %b %Y", "31 January 2026"),
            ("%d %B %Y", "31 Jan 2026"),
            ("%d %b %Y", "31 é 2026"),
            ("%d %b %Y", "31 Mai 2026"),
            ("%d/%m/%Y", "٣/1/2026"),
        ] {
            assert_eq!(read(format, text), None, "{text} by {format}");
        }
    }

    #[test]
    fn a_format_states_each_part_once() {
        use FormatFault as F;
        for (format, fault) in [
            ("", F::NotOnce),
            ("dd/mm/yyyy", F::NotOnce),
            ("%d/%m", F::NotOnce),
            ("%d/%m/%Y %d", F::NotOnce),
            ("%d %b %m %Y", F::NotOnce),
            ("%d/%m/%y", F::Century),
            ("%Y-%m-%d %H:%M", F::Time),
            ("%F", F::Unknown),
            ("%Y-%m-%d%", F::Unknown),
        ] {
            assert_eq!(DateFormat::new(format), Err(fault), "{format}");
        }
    }
}
