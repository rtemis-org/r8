//! The units of a duration, from microseconds to weeks of 7 days, each a
//! whole number of microseconds. A duration is a number of one unit: the
//! greatest distance of an as-of join (`table::join::MaxDistance`), and a
//! value of a suggested call (`diagnostic::call::CallExpr::Duration`), which
//! each host's syntax writes in its own form.
//!
//! spec: R8/joins#ordered-joins

/// The unit of a duration.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DurationUnit {
    /// Microseconds.
    Microseconds,
    /// Seconds.
    Seconds,
    /// Minutes.
    Minutes,
    /// Hours.
    Hours,
    /// Days of 24 hours.
    Days,
    /// Weeks of 7 days.
    Weeks,
}

impl DurationUnit {
    /// Every unit, from the shortest.
    const ALL: [DurationUnit; 6] = [
        DurationUnit::Microseconds,
        DurationUnit::Seconds,
        DurationUnit::Minutes,
        DurationUnit::Hours,
        DurationUnit::Days,
        DurationUnit::Weeks,
    ];

    /// The unit's name: `"microseconds"`, `"seconds"`, `"minutes"`,
    /// `"hours"`, `"days"`, or `"weeks"`.
    pub fn name(self) -> &'static str {
        match self {
            DurationUnit::Microseconds => "microseconds",
            DurationUnit::Seconds => "seconds",
            DurationUnit::Minutes => "minutes",
            DurationUnit::Hours => "hours",
            DurationUnit::Days => "days",
            DurationUnit::Weeks => "weeks",
        }
    }

    /// The unit of the name `name`.
    pub fn parse(name: &str) -> Option<DurationUnit> {
        DurationUnit::ALL.into_iter().find(|u| u.name() == name)
    }

    /// The microseconds of one unit, each a whole number below 2^53.
    pub(crate) fn microseconds(self) -> f64 {
        match self {
            DurationUnit::Microseconds => 1.0,
            DurationUnit::Seconds => 1e6,
            DurationUnit::Minutes => 6e7,
            DurationUnit::Hours => 3.6e9,
            DurationUnit::Days => 8.64e10,
            DurationUnit::Weeks => 6.048e11,
        }
    }
}
