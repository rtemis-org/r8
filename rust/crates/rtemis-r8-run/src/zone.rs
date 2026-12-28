//! The time zone of the user, in which the name of a run's folder states its start.

use std::path::Path;

use rtemis_r8::civil::Zone;

/// The folder of the zones in the path that `/etc/localtime` links to.
const ZONES: &str = "zoneinfo/";

/// The zone in which this computer shows the time to the user: that of the variable `TZ`, or
/// else the one that `/etc/localtime` links to. `None`, which is UTC, where neither names a
/// zone of the bundled database.
pub fn user_zone() -> Option<Zone> {
    let own = std::env::var("TZ").ok();
    let link = std::fs::read_link("/etc/localtime").ok();
    zone_of(own.as_deref(), link.as_deref())
}

/// `TZ` is a name of a zone or the path of its file, each also after a colon. An empty one is
/// UTC.
fn zone_of(own: Option<&str>, link: Option<&Path>) -> Option<Zone> {
    let named = |text: &str| {
        let name = text.rsplit_once(ZONES).map_or(text, |(_, name)| name);
        Zone::from_name(name).ok()
    };
    match own {
        Some("") => None,
        Some(own) => named(own.strip_prefix(':').unwrap_or(own)),
        None => named(link?.to_str()?),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_variable_stands_before_the_link() {
        let link = Path::new("/var/db/timezone/zoneinfo/America/Los_Angeles");
        let name = |own| zone_of(own, Some(link)).map(|z| z.name().to_string());
        assert_eq!(name(None).as_deref(), Some("America/Los_Angeles"));
        assert_eq!(name(Some("Asia/Tokyo")).as_deref(), Some("Asia/Tokyo"));
        let file = ":/usr/share/zoneinfo/Europe/Athens";
        assert_eq!(name(Some(file)).as_deref(), Some("Europe/Athens"));
        assert_eq!(name(Some("")), None);
        assert_eq!(name(Some("nowhere")), None);
        assert!(zone_of(None, None).is_none());
    }
}
