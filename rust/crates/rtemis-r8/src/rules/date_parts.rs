//! The parts of a date-time, from what a clock reads: whole microseconds from the reading
//! 1970-01-01T00:00:00, which a civil date-time holds and [`crate::civil::Zone::clock()`]
//! gives for an instant.

use crate::canonical::{civil_from_days, days_from_civil};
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
    /// The name of the day of the week, one of [`WEEKDAYS`].
    WeekdayName,
    /// The name of the month, one of [`MONTHS`].
    MonthName,
}

/// The days of the week in their order, the levels of `weekday_name()`.
const WEEKDAYS: [&str; 7] = [
    "Monday",
    "Tuesday",
    "Wednesday",
    "Thursday",
    "Friday",
    "Saturday",
    "Sunday",
];

/// The months in their order, the levels of `month_name()`.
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

impl TimePart {
    pub(super) fn operator(self) -> Operator {
        match self {
            TimePart::Date => Operator::Date,
            TimePart::Year => Operator::Year,
            TimePart::Month => Operator::Month,
            TimePart::Day => Operator::Day,
            TimePart::Weekday => Operator::Weekday,
            TimePart::Hour => Operator::Hour,
            TimePart::WeekdayName => Operator::WeekdayName,
            TimePart::MonthName => Operator::MonthName,
        }
    }

    /// Whether the part is one of a date: `date()` of a date is refused, and a date holds no
    /// hour.
    pub(super) fn is_of_date(self) -> bool {
        !matches!(self, TimePart::Date | TimePart::Hour)
    }

    /// The names of the part in their order, where it is one of names. English in every
    /// locale, so that each host gives the same levels.
    pub fn names(self) -> Option<&'static [&'static str]> {
        match self {
            TimePart::WeekdayName => Some(&WEEKDAYS),
            TimePart::MonthName => Some(&MONTHS),
            _ => None,
        }
    }

    /// The part as a number, whose order is that of its names.
    pub(super) fn numbered(self) -> TimePart {
        match self {
            TimePart::WeekdayName => TimePart::Weekday,
            TimePart::MonthName => TimePart::Month,
            part => part,
        }
    }

    /// The part of the reading `clock`, that of a name its place among the names, from 1.
    pub(super) fn of(self, clock: i64) -> i64 {
        let days = clock.div_euclid(DAY);
        match self {
            TimePart::Date => days,
            TimePart::Year => civil_from_days(days).0,
            TimePart::Month | TimePart::MonthName => civil_from_days(days).1.into(),
            TimePart::Day => civil_from_days(days).2.into(),
            // 1970-01-01 is a Thursday.
            TimePart::Weekday | TimePart::WeekdayName => (days + 3).rem_euclid(7) + 1,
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
    /// From a birthday to the next one.
    Year,
}

impl TimeUnit {
    pub(super) fn operator(self) -> Operator {
        match self {
            TimeUnit::Minute => Operator::MinutesBetween,
            TimeUnit::Hour => Operator::HoursBetween,
            TimeUnit::Day => Operator::DaysBetween,
            TimeUnit::Year => Operator::YearsBetween,
        }
    }

    /// Whether the unit counts the time between two dates too.
    pub(super) fn is_of_dates(self) -> bool {
        matches!(self, TimeUnit::Day | TimeUnit::Year)
    }

    /// The time from the date `start` to `end`, in days or in years.
    pub(super) fn between_dates(self, start: i64, end: i64) -> f64 {
        match self {
            TimeUnit::Year if end < start => -years(clock_of_date(end), clock_of_date(start)),
            TimeUnit::Year => years(clock_of_date(start), clock_of_date(end)),
            _ => (end - start) as f64,
        }
    }

    /// The time from the instant `start` to `end`, in a unit other than the year
    /// ([`years_in_zone()`]). The microseconds between two instants are
    /// below 2^53, so their count is exact as a double, and one division rounds once.
    pub(super) fn between(self, start: i64, end: i64) -> f64 {
        let unit = match self {
            TimeUnit::Minute => HOUR / 60,
            TimeUnit::Hour => HOUR,
            TimeUnit::Day | TimeUnit::Year => DAY,
        };
        (end - start) as f64 / unit as f64
    }
}

/// The years from the instant `start` to `end`, whose readings `clock` gives, the negative of
/// the swapped call where `end` is earlier.
pub(super) fn years_in_zone(
    start: i64,
    end: i64,
    clock: impl Fn(i64) -> Option<i64>,
) -> Option<f64> {
    let (from, to) = (clock(start.min(end))?, clock(start.max(end))?);
    // The reading of a later instant is the earlier one within an hour that a clock repeats.
    let years = years(from, to.max(from));
    Some(if end < start { -years } else { years })
}

/// The birthdays of the reading `start` that have passed at `end`, not earlier, and the share
/// of the year from the last one to the next. In a year without 29 February, its birthday is
/// 1 March.
fn years(start: i64, end: i64) -> f64 {
    let (year, month, day) = civil_from_days(start.div_euclid(DAY));
    let time_of_day = start.rem_euclid(DAY);
    let birthday = |k: i64| {
        let days = days_from_civil(year + k, month.into(), day.into());
        clock_of_date(days) + time_of_day
    };
    let of_year = TimePart::Year.of(end) - year;
    let passed = of_year - i64::from(birthday(of_year) > end);
    let (last, next) = (birthday(passed), birthday(passed + 1));
    passed as f64 + (end - last) as f64 / (next - last) as f64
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

    #[test]
    fn a_birthday_is_a_whole_count_of_years() {
        let of = |start: &str, end: &str| {
            let days = [start, end].map(crate::canonical::date_days);
            let (there, back) = (days, [days[1], days[0]]);
            let years = TimeUnit::Year.between_dates(there[0], there[1]);
            assert_eq!(TimeUnit::Year.between_dates(back[0], back[1]), -years);
            years
        };
        assert_eq!(of("2008-05-05", "2026-05-05"), 18.0);
        assert!(of("2008-05-05", "2026-05-04") < 18.0);
        assert_eq!(of("2008-05-05", "2026-05-04"), 17.0 + 364.0 / 365.0);
        // The birthday of 29 February in a year without one is 1 March.
        assert_eq!(of("2004-02-29", "2022-03-01"), 18.0);
        assert_eq!(of("2004-02-29", "2022-02-28"), 17.0 + 364.0 / 365.0);
        assert_eq!(of("2004-02-29", "2024-02-29"), 20.0);
        assert_eq!(of("2023-03-01", "2024-02-29"), 365.0 / 366.0);
        assert_eq!(of("1969-12-31", "1970-01-01"), 1.0 / 365.0);
        assert_eq!(of("2026-01-01", "2026-01-01"), 0.0);
    }

    /// The years of two instants follow the clock of the zone, and the hour that it repeats
    /// gives no negative time.
    #[test]
    fn the_years_between_two_instants_have_a_calendar() {
        let oslo = Zone::from_name("Europe/Oslo").expect("a zone");
        let years = |a: &str, b: &str| {
            years_in_zone(datetime_micros(a), datetime_micros(b), |t| oslo.clock(t))
        };
        // Midnight of 1 July in Oslo in a summer, and of 1 January in a winter.
        let (summer, next) = ("2008-06-30T22:00:00.000000Z", "2026-06-30T22:00:00.000000Z");
        assert_eq!(years(summer, next), Some(18.0));
        assert_eq!(years(next, summer), Some(-18.0));
        let (first, second) = ("2026-10-25T00:50:00.000000Z", "2026-10-25T01:10:00.000000Z");
        assert_eq!(years(first, second), Some(0.0));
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
