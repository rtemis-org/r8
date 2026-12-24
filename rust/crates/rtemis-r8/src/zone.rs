//! The names of time zones: the IANA time zone database that the crate
//! bundles (`jiff`'s `tzdb-bundle-always`), the same in every host and on
//! every machine, so that a date-time type's zone means one set of rules
//! wherever R8 runs.
//!
//! A date-time instant's type states its zone as a name of this database, or
//! leaves it unset (`FieldType::Posixct`). Names compare as text: a stated
//! zone is spelled exactly as the database spells it, so `"Asia/Tokyo"` is a
//! zone and `"asia/tokyo"` is not, and two names of one set of rules, such as
//! `"UTC"` and `"Etc/UTC"`, are two zones. No name depends on the machine's
//! zone or on the session.
//!
//! Every zone of R8 is read through [`db()`], the bundled database itself.
//! `jiff::tz::db()` reads the machine's zoneinfo directory first wherever a
//! crate of the same build enables `jiff`'s feature `tzdb-zoneinfo`, as
//! `jiff`'s default features do: cargo unifies features, so a package's
//! compiled code or a Python extension built beside R8 would change it.

use std::sync::LazyLock;

use jiff::tz::TimeZoneDatabase;

/// The version of the bundled IANA database, such as `"2026f"`, which a
/// refusal of a zone outside it names (`zone_unknown`).
pub const VERSION: Option<&str> = jiff_tzdb::VERSION;

/// The bundled database, whatever the features of `jiff` in the build.
static BUNDLED: LazyLock<TimeZoneDatabase> = LazyLock::new(TimeZoneDatabase::bundled);

/// The IANA time zone database that every zone of R8 is read through: the
/// database that the crate bundles, of [`VERSION`].
pub fn db() -> &'static TimeZoneDatabase {
    &BUNDLED
}

/// The bundled database as a message names it: "the IANA time zone database
/// 2026f".
pub fn database_text() -> String {
    match VERSION {
        Some(v) => format!("the IANA time zone database {v}"),
        None => "the IANA time zone database".to_string(),
    }
}

/// `true` where `name` is a name of the bundled IANA database, spelled as the
/// database spells it.
pub fn is_known(name: &str) -> bool {
    !name.is_empty() && db().get(name).is_ok_and(|tz| tz.iana_name() == Some(name))
}

/// How the zone `zone` that `place` holds is refused: "`at` holds the zone
/// "Mars/Base", which the IANA time zone database 2025b does not name"; `None`
/// for a name of the database ([`is_known()`]).
pub(crate) fn unknown_text(place: &str, zone: &str) -> Option<String> {
    (!is_known(zone)).then(|| {
        format!(
            "{place} holds the zone {}, which {} does not name",
            crate::problem::neutral_string(zone),
            database_text()
        )
    })
}

/// The names of the bundled IANA database, sorted.
pub fn names() -> Vec<String> {
    let mut v: Vec<String> = db().available().map(|n| n.as_str().to_string()).collect();
    v.sort_unstable();
    v
}

/// The database's spelling of `name` where they differ only in case, such as
/// `"Asia/Tokyo"` for `"asia/tokyo"`; otherwise the nearest name of the
/// database by edit distance (`name::nearest()`), or `None`. An abbreviation,
/// such as `"JST"`, and an offset, such as `"JST-9"` or `"+05:30"`, have no
/// nearest name: the nearest by edit distance is another zone, `"EST"` for
/// `"JST"`.
pub fn nearest(name: &str) -> Option<String> {
    if let Ok(tz) = db().get(name)
        && let Some(n) = tz.iana_name()
    {
        return Some(n.to_string());
    }
    if is_abbreviation_or_offset(name) {
        return None;
    }
    let all = names();
    crate::name::nearest(name, all.iter().map(String::as_str)).map(str::to_string)
}

/// Whether `name`, outside the database, is an abbreviation or an offset: a
/// name without `/` of capital letters alone, or with a digit, `+`, or `:`.
fn is_abbreviation_or_offset(name: &str) -> bool {
    !name.contains('/')
        && (name.chars().all(|c| c.is_ascii_uppercase())
            || name
                .chars()
                .any(|c| c.is_ascii_digit() || c == '+' || c == ':'))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn names_are_exact() {
        assert!(is_known("Asia/Tokyo"));
        assert!(is_known("UTC"));
        assert!(is_known("America/New_York"));
        assert!(!is_known("asia/tokyo"));
        assert!(!is_known(""));
        assert!(!is_known("Mars/Olympus"));
        assert_eq!(nearest("asia/tokyo").as_deref(), Some("Asia/Tokyo"));
        assert_eq!(nearest("Asia/Tokio").as_deref(), Some("Asia/Tokyo"));
        assert!(names().len() > 300);
    }

    #[test]
    fn an_abbreviation_and_an_offset_have_no_nearest_name() {
        for name in ["JST", "BST", "CEST", "JST-9", "+05:30", "UTC+3", "GMT+0530"] {
            assert!(!is_known(name), "{name}");
            assert_eq!(nearest(name), None, "{name}");
        }
        assert_eq!(nearest("utc").as_deref(), Some("UTC"));
        assert_eq!(nearest("Japn").as_deref(), Some("Japan"));
        assert!(database_text().starts_with("the IANA time zone database 20"));
    }

    /// The database that every zone is read through is the bundle, whose
    /// names are those of `jiff_tzdb`, the crate whose version a refusal
    /// names; a database of the machine's zoneinfo directory prints as
    /// `ZoneInfo`.
    #[test]
    fn zones_are_read_from_the_bundled_database() {
        assert!(format!("{:?}", db()).starts_with("TimeZoneDatabase(Bundled"));
        let mut bundled: Vec<String> = jiff_tzdb::available().map(str::to_string).collect();
        bundled.sort_unstable();
        assert_eq!(names(), bundled);
        let tokyo = crate::civil::Zone::from_name("Asia/Tokyo").expect("a zone of the bundle");
        assert_eq!(tokyo.name(), "Asia/Tokyo");
    }
}
