//! The parts of a date-time, from what a clock reads: whole microseconds from the reading
//! 1970-01-01T00:00:00, which a civil date-time holds and [`crate::civil::Zone::clock()`]
//! gives for an instant.

const HOUR: i64 = 3_600_000_000;
const DAY: i64 = 24 * HOUR;

/// The date of the reading `clock`, in days since 1970-01-01.
pub(super) fn date_of(clock: i64) -> i64 {
    clock.div_euclid(DAY)
}

/// The hour of the reading `clock`, 0 to 23.
pub(super) fn hour_of(clock: i64) -> i64 {
    clock.rem_euclid(DAY) / HOUR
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
            assert_eq!(date_text(date_of(clock)), date, "{text}");
            assert_eq!(hour_of(clock), hour, "{text}");
        }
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
            assert_eq!(date_text(date_of(clock)), date, "{instant}");
            assert_eq!(hour_of(clock), hour, "{instant}");
        }
        let east = Zone::from_name("Pacific/Kiritimati").expect("a zone");
        assert!(east.civil(POSIXCT_MICROS).is_err());
    }
}
