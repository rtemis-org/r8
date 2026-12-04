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
//! zone or on the session. spec: R8/class-system#ir-document

/// `true` where `name` is a name of the bundled IANA database, spelled as the
/// database spells it.
pub fn is_known(name: &str) -> bool {
    !name.is_empty()
        && jiff::tz::db()
            .get(name)
            .is_ok_and(|tz| tz.iana_name() == Some(name))
}

/// The names of the bundled IANA database, sorted.
pub fn names() -> Vec<String> {
    let mut v: Vec<String> = jiff::tz::db()
        .available()
        .map(|n| n.as_str().to_string())
        .collect();
    v.sort_unstable();
    v
}

/// The database's spelling of `name` where they differ only in case, such as
/// `"Asia/Tokyo"` for `"asia/tokyo"`; otherwise the nearest name of the
/// database by edit distance (`name::nearest()`), or `None`.
pub fn nearest(name: &str) -> Option<String> {
    if let Ok(tz) = jiff::tz::db().get(name)
        && let Some(n) = tz.iana_name()
    {
        return Some(n.to_string());
    }
    let all = names();
    crate::name::nearest(name, all.iter().map(String::as_str)).map(str::to_string)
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
}
