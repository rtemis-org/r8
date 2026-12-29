//! The parts of a date-time, from what a clock reads: whole microseconds from the reading
//! 1970-01-01T00:00:00, which a civil date-time holds and [`crate::civil::Zone::clock()`]
//! gives for an instant.

use crate::canonical::civil_from_days;
use crate::ir::Operator;

const HOUR: i64 = 3_600_000_000;
const DAY: i64 = 24 * HOUR;

/// A part of a time, which a function of its name reads.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TimePart {
    /// The date, in days since 1970-01-01.
    Date,
    Year,
    /// 1 to 12.
    Month,
    /// The day of the month, 1 to 31.
    Day,
    /// The day of the week, from 1, Monday, to 7, as ISO 8601 counts.
    Weekday,
    /// 0 to 23.
    Hour,
}

impl TimePart {
    pub(super) fn operator(self) -> Operator {
        match self {
            TimePart::Date => Operator::Date,
            TimePart::Year => Operator::Year,
            TimePart::Month => Operator::Month,
            TimePart::Day => Operator::Day,
            TimePart::Weekday => Operator::Weekday,
            TimePart::Hour => Operator::Hour,
        }
    }

    /// Whether the part is one of a date: `date()` of a date is refused, and a date holds no
    /// hour.
    pub(super) fn is_of_date(self) -> bool {
        !matches!(self, TimePart::Date | TimePart::Hour)
    }

    /// The part of the reading `clock`.
    pub(super) fn of(self, clock: i64) -> i64 {
        let days = clock.div_euclid(DAY);
        match self {
            TimePart::Date => days,
            TimePart::Year => civil_from_days(days).0,
            TimePart::Month => civil_from_days(days).1.into(),
            TimePart::Day => civil_from_days(days).2.into(),
            // 1970-01-01 is a Thursday.
            TimePart::Weekday => (days + 3).rem_euclid(7) + 1,
            TimePart::Hour => clock.rem_euclid(DAY) / HOUR,
        }
    }
}

/// A unit of elapsed time.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TimeUnit {
    Minute,
    Hour,
    /// 24 hours.
    Day,
}

impl TimeUnit {
    pub(super) fn operator(self) -> Operator {
        match self {
            TimeUnit::Minute => Operator::MinutesBetween,
            TimeUnit::Hour => Operator::HoursBetween,
            TimeUnit::Day => Operator::DaysBetween,
        }
    }

    /// The time from the instant `start` to `end`. The microseconds between two instants are
    /// below 2^53, so their count is exact as a double, and one division rounds once.
    pub(super) fn between(self, start: i64, end: i64) -> f64 {
        let unit = match self {
            TimeUnit::Minute => HOUR / 60,
            TimeUnit::Hour => HOUR,
            TimeUnit::Day => DAY,
        };
        (end - start) as f64 / unit as f64
    }
}

/// The reading of midnight at the start of the date `days`.
pub(super) fn clock_of_date(days: i64) -> i64 {
    days * DAY
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::access::POSIXCT_MICROS;
    use crate::canonical::{date_text, datetime_micros};
    use crate::civil::{Zone, parse};

    #[test]
    fn a_reading_before_1970_has_its_date_and_its_hour() {
        for (text, date, hour) in [
            ("1970-01-01 00:00", "1970-01-01", 0),
            ("1969-12-31 23:59:59.999999", "1969-12-31", 23),
            ("1968-02-29 00:00", "1968-02-29", 0),
            ("2024-02-29 23:59:59", "2024-02-29", 23),
        ] {
            let clock = parse(text).expect("a civil date-time");
            assert_eq!(date_text(TimePart::Date.of(clock)), date, "{text}");
            assert_eq!(TimePart::Hour.of(clock), hour, "{text}");
        }
    }

    #[test]
    fn a_date_has_its_year_its_month_and_its_days() {
        for (text, of) in [
            ("1970-01-01", [1970, 1, 1, 4]),
            ("1969-12-31", [1969, 12, 31, 3]),
            ("2024-02-29", [2024, 2, 29, 4]),
            ("1900-03-01", [1900, 3, 1, 4]),
            ("2026-01-04", [2026, 1, 4, 7]),
            ("2026-01-05", [2026, 1, 5, 1]),
            ("0001-01-01", [1, 1, 1, 1]),
            ("9999-12-31", [9999, 12, 31, 5]),
        ] {
            let days = crate::canonical::date_days(text);
            let parts = [
                TimePart::Year,
                TimePart::Month,
                TimePart::Day,
                TimePart::Weekday,
            ];
            assert_eq!(parts.map(|p| p.of(clock_of_date(days))), of, "{text}");
            assert_eq!(parts.map(|p| p.of(clock_of_date(days) + DAY - 1)), of);
        }
    }

    #[test]
    fn a_whole_count_of_a_unit_is_exact() {
        for k in [0, 1, 31, 7 * 60 + 13, 1_000_003] {
            assert_eq!(TimeUnit::Minute.between(0, k * HOUR / 60), k as f64);
            assert_eq!(TimeUnit::Hour.between(k * HOUR, 0), -(k as f64));
        }
        assert_eq!(TimeUnit::Day.between(0, 36 * HOUR), 1.5);
        let limits = (-POSIXCT_MICROS, POSIXCT_MICROS);
        assert!(
            limits.1 - limits.0 <= 1 << 53,
            "a count that a double holds"
        );
    }

    /// Both changes of a clock, an offset of 45 minutes, and the limits of an instant, whose
    /// reading a civil date-time cannot hold in every zone.
    #[test]
    fn an_instant_has_the_date_and_the_hour_of_a_clock_of_its_zone() {
        for (instant, zone, date, hour) in [
            (
                "2026-03-29T00:59:59.000000Z",
                "Europe/Oslo",
                "2026-03-29",
                1,
            ),
            (
                "2026-03-29T01:00:00.000000Z",
                "Europe/Oslo",
                "2026-03-29",
                3,
            ),
            (
                "2026-10-25T00:30:00.000000Z",
                "Europe/Oslo",
                "2026-10-25",
                2,
            ),
            (
                "2026-10-25T01:30:00.000000Z",
                "Europe/Oslo",
                "2026-10-25",
                2,
            ),
            (
                "2026-01-31T18:15:00.000000Z",
                "Asia/Kathmandu",
                "2026-02-01",
                0,
            ),
            (
                "2026-01-31T18:14:59.000000Z",
                "Asia/Kathmandu",
                "2026-01-31",
                23,
            ),
            (
                crate::access::POSIXCT_MAX,
                "Pacific/Kiritimati",
                "2112-09-18",
                13,
            ),
        ] {
            let zone = Zone::from_name(zone).expect("a zone");
            let micros = datetime_micros(instant);
            let clock = zone.clock(micros).expect("a reading");
            assert_eq!(zone.clone().clocks()(micros), Some(clock), "{instant}");
            assert_eq!(date_text(TimePart::Date.of(clock)), date, "{instant}");
            assert_eq!(TimePart::Hour.of(clock), hour, "{instant}");
        }
        let east = Zone::from_name("Pacific/Kiritimati").expect("a zone");
        assert!(east.civil(POSIXCT_MICROS).is_err());
    }
}
