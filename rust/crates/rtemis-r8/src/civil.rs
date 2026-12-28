//! Civil date-times: a calendar date and a time of day without a zone
//! (`FieldType::CivilDatetime`), held as whole microseconds from the civil
//! reading 1970-01-01T00:00:00, and their conversions to and from instants,
//! which take a zone of the bundled IANA database (`zone`). An instant reads
//! as one civil date-time in a zone; a civil date-time reads as one instant
//! in a zone, except where the zone skips the reading (a gap, such as a
//! change to daylight saving time) or repeats it (a fold), which is refused.
//! The range of a civil date-time is that of an instant
//! (`access::POSIXCT_MICROS`), so that each reading converts to an instant in
//! UTC.

use std::cell::{Cell, RefCell};

use crate::access::POSIXCT_MICROS;
use crate::canonical::civil_from_days;

/// A refusal of a conversion between an instant and a civil date-time.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum Refusal {
    /// The zone is no name of the bundled database (`zone::is_known()`).
    UnknownZone,
    /// The zone skips the civil date-time: the clocks move past it, from the
    /// offset `before` to the offset `after`, in seconds east of UTC.
    Skipped {
        /// The offset before the transition.
        before: i32,
        /// The offset after the transition.
        after: i32,
    },
    /// The zone reads the civil date-time twice: at the offset `first`, and
    /// again at the offset `second`, in seconds east of UTC.
    Repeated {
        /// The offset of the first reading.
        first: i32,
        /// The offset of the second reading.
        second: i32,
    },
    /// The result lies outside the range of the type (`POSIXCT_MICROS`).
    OutOfRange,
}

/// The text of a civil date-time for display: `YYYY-MM-DD HH:MM:SS`, with
/// the fraction of a second where it is not zero, without trailing zeros,
/// as `2026-01-31 10:00:00.5`.
pub fn display(micros: i64) -> String {
    let secs = micros.div_euclid(1_000_000);
    let frac = micros.rem_euclid(1_000_000);
    let (y, m, d) = civil_from_days(secs.div_euclid(86_400));
    let s = secs.rem_euclid(86_400);
    let fraction = if frac == 0 {
        String::new()
    } else {
        format!(".{}", format!("{frac:06}").trim_end_matches('0'))
    };
    format!(
        "{y:04}-{m:02}-{d:02} {:02}:{:02}:{:02}{fraction}",
        s / 3600,
        (s / 60) % 60,
        s % 60
    )
}

/// The text of a number of microseconds since 1970-01-01T00:00:00 for
/// display: that of its civil date-time ([`display()`]) for a whole number,
/// and the number with its unit for another, which is no civil date-time.
pub fn display_number(micros: f64) -> String {
    if micros.is_finite() && micros.fract() == 0.0 {
        display(micros as i64)
    } else {
        format!("{micros} microseconds")
    }
}

/// The civil date-time of a text: a date `YYYY-MM-DD`, `T` or a space, and a
/// time of day `HH:MM`, with seconds `:SS` and a fraction of at most six
/// digits optional, without an offset or a zone; `None` for any other text
/// and for a reading outside the range of the type.
pub fn parse(text: &str) -> Option<i64> {
    let b = text.as_bytes();
    if b.len() < 16 || !(b[10] == b'T' || b[10] == b' ') || b[13] != b':' {
        return None;
    }
    if !crate::access::valid_date(&text[..10]) {
        return None;
    }
    let num = |r: std::ops::Range<usize>| -> Option<i64> {
        let t = text.get(r)?;
        t.bytes()
            .all(|c| c.is_ascii_digit())
            .then(|| t.parse().ok())?
    };
    let h = num(11..13).filter(|h| *h <= 23)?;
    let mi = num(14..16).filter(|m| *m <= 59)?;
    let (sec, frac) = match b.len() {
        16 => (0, 0),
        n if n >= 19 && b[16] == b':' => {
            let sec = num(17..19).filter(|s| *s <= 59)?;
            let frac = match n {
                19 => 0,
                _ if b[19] == b'.' && (21..=26).contains(&n) => {
                    let digits = num(20..n)?;
                    digits * 10_i64.pow((26 - n) as u32)
                }
                _ => return None,
            };
            (sec, frac)
        }
        _ => return None,
    };
    let days = crate::canonical::date_days(&text[..10]);
    let micros = ((days * 86_400 + h * 3600 + mi * 60 + sec) * 1_000_000) + frac;
    (micros.abs() <= POSIXCT_MICROS).then_some(micros)
}

/// A zone of the bundled IANA database, resolved once for the conversions of
/// many values.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Zone {
    tz: jiff::tz::TimeZone,
    name: Box<str>,
}

impl Zone {
    /// The zone named `name`, spelled as the database spells it
    /// (`zone::is_known()`).
    pub fn from_name(name: &str) -> Result<Zone, Refusal> {
        if !crate::zone::is_known(name) {
            return Err(Refusal::UnknownZone);
        }
        crate::zone::db()
            .get(name)
            .map(|tz| Zone {
                tz,
                name: name.into(),
            })
            .map_err(|_| Refusal::UnknownZone)
    }

    /// The zone's name, as the database spells it.
    pub fn name(&self) -> &str {
        &self.name
    }

    /// The civil date-time at which the instant `micros` reads in the zone.
    pub fn civil(&self, micros: i64) -> Result<i64, Refusal> {
        let reading = self.clock(micros);
        let reading = reading.filter(|out| out.abs() <= POSIXCT_MICROS);
        reading.ok_or(Refusal::OutOfRange)
    }

    /// What a clock of the zone reads at the instant `micros`, in microseconds from the
    /// reading 1970-01-01T00:00:00: [`Zone::civil()`], also past the range of a civil
    /// date-time. Every instant of the type has one.
    pub(crate) fn clock(&self, micros: i64) -> Option<i64> {
        let at = jiff::Timestamp::from_second(micros.div_euclid(1_000_000)).ok()?;
        Some(micros + i64::from(self.tz.to_offset(at).seconds()) * 1_000_000)
    }

    /// `() -> function`: [`Zone::civil()`] for many instants, `None` where it refuses one.
    pub(crate) fn readings(self) -> impl Fn(i64) -> Option<i64> {
        let clock = self.clocks();
        move |micros| clock(micros).filter(|out| out.abs() <= POSIXCT_MICROS)
    }

    /// `() -> function`: [`Zone::clock()`] for many instants. The offset of a span between two changes of the zone is looked up once, since the
    /// rule that follows the last change of the database costs more than the rest of a
    /// cell's work.
    pub(crate) fn clocks(self) -> impl Fn(i64) -> Option<i64> {
        // The spans found, in ascending order, each with its first second, the second after
        // its last one, and its offset; and the one that holds the latest instant.
        let spans: RefCell<Vec<[i64; 3]>> = RefCell::default();
        let latest = Cell::new([0; 3]);
        move |micros| {
            let secs = micros.div_euclid(1_000_000);
            let mut span = latest.get();
            if !(span[0]..span[1]).contains(&secs) {
                let mut spans = spans.borrow_mut();
                let at = spans.partition_point(|s| s[0] <= secs);
                if at == 0 || secs >= spans[at - 1][1] {
                    spans.insert(at, self.span(secs)?);
                    span = spans[at];
                } else {
                    span = spans[at - 1];
                }
                latest.set(span);
            }
            Some(micros + span[2] * 1_000_000)
        }
    }

    /// The span between two changes of the zone that holds the second `secs`: its first
    /// second, the second after its last one, and its offset.
    fn span(&self, secs: i64) -> Option<[i64; 3]> {
        let at = jiff::Timestamp::from_second(secs).ok()?;
        // The changes before the next second hold one at `secs`, where the span begins.
        let next = jiff::Timestamp::from_second(secs + 1).unwrap_or(at);
        let first = self.tz.preceding(next).next();
        let end = self.tz.following(at).next();
        Some([
            first.map_or(i64::MIN, |t| t.timestamp().as_second()),
            end.map_or(i64::MAX, |t| t.timestamp().as_second()),
            i64::from(self.tz.to_offset(at).seconds()),
        ])
    }

    /// The instant at which the civil date-time `micros` reads in the zone,
    /// refused where the zone skips the reading or reads it twice.
    pub fn instant(&self, micros: i64) -> Result<i64, Refusal> {
        let secs = micros.div_euclid(1_000_000);
        let frac = micros.rem_euclid(1_000_000);
        let dt = jiff::Timestamp::from_second(secs)
            .map_err(|_| Refusal::OutOfRange)?
            .to_zoned(jiff::tz::TimeZone::UTC)
            .datetime();
        let offset = match self.tz.to_ambiguous_timestamp(dt).offset() {
            jiff::tz::AmbiguousOffset::Unambiguous { offset } => offset,
            jiff::tz::AmbiguousOffset::Gap { before, after } => {
                return Err(Refusal::Skipped {
                    before: before.seconds(),
                    after: after.seconds(),
                });
            }
            jiff::tz::AmbiguousOffset::Fold { before, after } => {
                return Err(Refusal::Repeated {
                    first: before.seconds(),
                    second: after.seconds(),
                });
            }
        };
        let out = (secs - i64::from(offset.seconds())) * 1_000_000 + frac;
        if out.abs() > POSIXCT_MICROS {
            return Err(Refusal::OutOfRange);
        }
        Ok(out)
    }
}

/// The first value of a sequence that a conversion refuses, with its
/// position from 0, the refusal, and the number of values refused.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Refused<T, E> {
    /// The position of the first value refused, from 0.
    pub index: usize,
    /// The first value refused, as given.
    pub value: T,
    /// Why the first value is refused.
    pub refusal: E,
    /// The number of values refused.
    pub count: usize,
}

/// Converts each present value of `values` with `f`, and passes each result
/// to `out`, `None` for a missing value and for a value that `f` refuses; the
/// first value refused, and the number refused, where `f` refuses any.
pub fn convert<T, E>(
    values: impl Iterator<Item = Option<T>>,
    mut f: impl FnMut(&T) -> Result<i64, E>,
    mut out: impl FnMut(Option<i64>),
) -> Result<(), Refused<T, E>> {
    let mut first: Option<Refused<T, E>> = None;
    for (i, v) in values.enumerate() {
        let Some(v) = v else {
            out(None);
            continue;
        };
        match f(&v) {
            Ok(m) => out(Some(m)),
            Err(e) => {
                out(None);
                match &mut first {
                    Some(r) => r.count += 1,
                    None => {
                        first = Some(Refused {
                            index: i,
                            value: v,
                            refusal: e,
                            count: 1,
                        })
                    }
                }
            }
        }
    }
    first.map_or(Ok(()), Err)
}

/// An offset from UTC in seconds as `±HH:MM`, with `:SS` where the seconds
/// are not zero, as `-05:00` and `+05:45`.
pub fn offset_text(seconds: i32) -> String {
    let sign = if seconds < 0 { '-' } else { '+' };
    let a = seconds.unsigned_abs();
    let (h, m, s) = (a / 3600, (a / 60) % 60, a % 60);
    if s == 0 {
        format!("{sign}{h:02}:{m:02}")
    } else {
        format!("{sign}{h:02}:{m:02}:{s:02}")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn at(text: &str) -> i64 {
        parse(text).expect("a civil date-time")
    }

    /// A number of microseconds that is no civil date-time keeps its number.
    #[test]
    fn a_number_of_microseconds_displays() {
        assert_eq!(display_number(500_000.0), "1970-01-01 00:00:00.5");
        assert_eq!(display_number(1.5), "1.5 microseconds");
        assert_eq!(display_number(f64::INFINITY), "inf microseconds");
    }

    #[test]
    fn a_civil_date_time_reads_and_displays() {
        assert_eq!(at("1970-01-01 00:00"), 0);
        assert_eq!(at("1970-01-01T00:00:01.5"), 1_500_000);
        assert_eq!(
            display(at("2026-01-31 10:00:00.250")),
            "2026-01-31 10:00:00.25"
        );
        assert_eq!(
            display(at("1969-12-31T23:59:59.999999")),
            "1969-12-31 23:59:59.999999"
        );
        for bad in [
            "2026-01-31",
            "2026-01-31 24:00",
            "2026-02-30 10:00",
            "2026-01-31 10:00Z",
            "2026-01-31 10:00:00+01:00",
            "2026-01-31 10:00:00.1234567",
            "2200-01-01 00:00",
        ] {
            assert_eq!(parse(bad), None, "{bad}");
        }
    }

    fn zone(name: &str) -> Zone {
        Zone::from_name(name).expect("a zone of the database")
    }

    #[test]
    fn a_reading_that_a_zone_skips_or_repeats_is_refused() {
        let ny = zone("America/New_York");
        assert!(matches!(
            ny.instant(at("2024-03-10 02:30")),
            Err(Refusal::Skipped {
                before: -18_000,
                after: -14_400
            })
        ));
        assert!(matches!(
            ny.instant(at("2024-11-03 01:30")),
            Err(Refusal::Repeated {
                first: -14_400,
                second: -18_000
            })
        ));
        let i = ny.instant(at("2024-07-01 12:00")).unwrap();
        assert_eq!(
            crate::canonical::datetime_text(i),
            "2024-07-01T16:00:00.000000Z"
        );
        assert_eq!(ny.civil(i), Ok(at("2024-07-01 12:00")));
        assert!(matches!(
            Zone::from_name("Nowhere/City"),
            Err(Refusal::UnknownZone)
        ));
        assert!(matches!(
            Zone::from_name("america/new_york"),
            Err(Refusal::UnknownZone)
        ));
    }

    #[test]
    fn the_readings_of_many_instants_are_those_of_each() {
        const DAY: i64 = 86_400_000_000;
        // Zones without a change, with a rule, with one of the south, and without a rule.
        for name in [
            "UTC",
            "America/New_York",
            "Australia/Lord_Howe",
            "Asia/Tokyo",
        ] {
            let read = zone(name).readings();
            let same = |i: i64| assert_eq!(read(i), zone(name).civil(i).ok(), "{name} at {i}");
            // Out of order, and from 1850 to 2100, which holds the changes of the database
            // and those of the rule after them.
            (0..2_000).for_each(|k| same((k * 7_919 % 91_000 - 43_800) * DAY + k));
            // A microsecond before a change, the change, and one after it.
            for change in ["2024-03-10 07:00", "2024-11-03 06:00", "2061-03-13 07:00"] {
                (-1..=1).for_each(|k| same(at(change) + k));
            }
            [-POSIXCT_MICROS, POSIXCT_MICROS].into_iter().for_each(same);
        }
    }

    #[test]
    fn an_instant_whose_dates_differ_by_zone_reads_in_its_zone() {
        let i = crate::canonical::datetime_micros("2024-07-01T23:30:00.000000Z");
        assert_eq!(
            display(zone("Asia/Tokyo").civil(i).unwrap()),
            "2024-07-02 08:30:00"
        );
        assert_eq!(
            display(zone("UTC").civil(i).unwrap()),
            "2024-07-01 23:30:00"
        );
        assert_eq!(
            zone("Asia/Tokyo").civil(POSIXCT_MICROS),
            Err(Refusal::OutOfRange)
        );
    }

    #[test]
    fn a_conversion_of_a_sequence_counts_its_refusals() {
        let ny = zone("America/New_York");
        let values = [
            Some(at("2024-03-10 01:00")),
            None,
            Some(at("2024-03-10 02:30")),
            Some(at("2024-11-03 01:30")),
        ];
        let mut out = Vec::new();
        let r = convert(values.into_iter(), |m| ny.instant(*m), |v| out.push(v));
        let r = r.unwrap_err();
        assert_eq!((r.index, r.value, r.count), (2, at("2024-03-10 02:30"), 2));
        assert!(matches!(r.refusal, Refusal::Skipped { .. }));
        assert_eq!(out.len(), 4);
        assert_eq!(out[1], None);
        let texts = [Some("2024-01-01 00:00"), Some("2024-13-01 00:00")];
        let r = convert(texts.into_iter(), |t| parse(t).ok_or(()), |_| {});
        assert_eq!(r.unwrap_err().index, 1);
        assert_eq!(offset_text(-18_000), "-05:00");
        assert_eq!(offset_text(20_700), "+05:45");
        assert_eq!(offset_text(-17_762), "-04:56:02");
    }
}
