//! What a prompt shows as it starts: r8's logo, and beside it the versions,
//! the system, and the first keys.

use rtemis_r8::text::{Color, Role, Span};
#[cfg(feature = "program")]
use rtemis_r8::text::{ColorDepth, Style, Theme, encode_ansi, span_text};

/// The logo in braille, 7 lines of at most [`LOGO_WIDTH`] characters.
pub(crate) const LOGO: &str = include_str!("logo.braille");
pub(crate) const LOGO_WIDTH: usize = 30;
/// The colors of the first and of the last column of the logo: rtemis teal and
/// orange.
const ENDS: [[u8; 3]; 2] = [[0x6C, 0xA3, 0xA0], [0xF0, 0x89, 0x04]];
/// What stands between the logo and the text.
#[cfg(feature = "program")]
const GAP: usize = 3;
/// The width of a terminal below which the text stands alone.
#[cfg(feature = "program")]
const WIDE: usize = 72;

/// `(width, colors) -> text`: the lines of the start, for a terminal of `width`
/// characters, in the depth `colors`, and plain without one.
#[cfg(feature = "program")]
pub fn banner(width: usize, colors: Option<ColorDepth>) -> String {
    let machine = machine();
    let keys = ["? for help, :quit to end", "; for the system's shell"];
    render(&about(&[&machine, keys[0], keys[1]]), width, colors)
}

/// The lines beside the logo in a web page, whose module runs on one thread.
pub(crate) fn page_lines() -> Vec<Vec<Span>> {
    about(&["WebAssembly, 1 thread", "? for help, Ctrl+C to interrupt"])
}

/// The name and version of the shell, and the lines after it, with `host` among them: the
/// system and the first keys. None names the user, the machine, or a path.
fn about(host: &[&str]) -> Vec<Vec<Span>> {
    let muted = |text: &str| Span::new(text, Role::Muted);
    let name = concat!("r8 ", env!("CARGO_PKG_VERSION"));
    let title = muted("the r8 shell, in development");
    let core = format!("rtemis-r8 {}", rtemis_r8::VERSION);
    let first = vec![
        Span::new(name, Role::Strong),
        Span::new("  ", Role::Plain),
        title,
    ];
    let further = [&[&*core], host, &["https://r8.rtemis.org"]].concat();
    let further = further.into_iter().map(|line| vec![muted(line)]);
    std::iter::once(first).chain(further).collect()
}

/// The system, the architecture, the cores that r8 may use, and the memory:
/// `macOS 27.3, arm64, 10 cores, 32 GiB`.
#[cfg(feature = "program")]
fn machine() -> String {
    let architecture = match (std::env::consts::OS, std::env::consts::ARCH) {
        ("macos", "aarch64") => "arm64",
        (_, other) => other,
    };
    let cores = rtemis_r8::resources::cores_available();
    let cores = rtemis_r8::message::pluralize(cores, "core", "cores");
    let mut parts = vec![system(), architecture.into(), cores];
    if let Some((bytes, _)) = rtemis_r8::memory::read().total {
        parts.push(format!("{:.0} GiB", bytes as f64 / f64::from(1 << 30)));
    }
    parts.join(", ")
}

/// The name of the system, with its version where a file of the system states it.
#[cfg(feature = "program")]
fn system() -> String {
    let read = |file| std::fs::read_to_string(file).unwrap_or_default();
    match std::env::consts::OS {
        "macos" => {
            let file = read("/System/Library/CoreServices/SystemVersion.plist");
            match product_version(&file) {
                Some(version) => format!("macOS {version}"),
                None => "macOS".into(),
            }
        }
        "linux" => pretty_name(&read("/etc/os-release")).unwrap_or("Linux".into()),
        "windows" => "Windows".into(),
        other => other.into(),
    }
}

/// The version that macOS's `SystemVersion.plist` states.
#[cfg(feature = "program")]
fn product_version(plist: &str) -> Option<&str> {
    let (_, rest) = plist.split_once("<key>ProductVersion</key>")?;
    let (_, rest) = rest.split_once("<string>")?;
    Some(rest.split_once("</string>")?.0)
}

/// The name that Linux's `os-release` states, such as `Ubuntu 24.04.1 LTS`.
#[cfg(feature = "program")]
fn pretty_name(release: &str) -> Option<String> {
    let mut lines = release.lines();
    let name = lines.find_map(|l| l.strip_prefix("PRETTY_NAME="))?;
    Some(name.trim_matches('"').to_string()).filter(|n| !n.is_empty())
}

#[cfg(feature = "program")]
fn render(text: &[Vec<Span>], width: usize, colors: Option<ColorDepth>) -> String {
    let length = |line: &Vec<Span>| line.iter().map(|s| s.text.chars().count()).sum();
    let widest: usize = text.iter().map(length).max().unwrap_or(0);
    let logo = width >= WIDE.max(LOGO_WIDTH + GAP + widest);
    let text: Vec<String> = text.iter().map(|line| styled(line, colors)).collect();
    let mut out = String::new();
    if !logo {
        for line in &text {
            out += line;
            out.push('\n');
        }
        return out;
    }
    // The text begins beside the second line of the logo.
    let beside = std::iter::once("").chain(text.iter().map(|line| &**line));
    for (part, line) in LOGO.lines().zip(beside) {
        let mut row = String::new();
        for (column, c) in part.chars().enumerate() {
            match (c, colors) {
                (' ', _) | (_, None) => row.push(c),
                (_, Some(depth)) => {
                    let style = Style {
                        color: Some(shade(column)),
                        ..Style::default()
                    };
                    let theme = Theme::rtemis().with(Role::Highlight, style);
                    let c = span_text(&c.to_string(), Role::Highlight);
                    row += &encode_ansi(&c, &theme, depth);
                }
            }
        }
        if !line.is_empty() {
            row += &" ".repeat(LOGO_WIDTH + GAP - part.chars().count());
            row += line;
        }
        out += &row;
        out.push('\n');
    }
    out
}

/// `line` in the styles of its parts.
#[cfg(feature = "program")]
fn styled(line: &[Span], colors: Option<ColorDepth>) -> String {
    let part = |s: &Span| match colors {
        Some(depth) => encode_ansi(&span_text(&s.text, s.role), &Theme::rtemis(), depth),
        None => s.text.to_string(),
    };
    line.iter().map(part).collect()
}

/// The color of the column `column` of the logo, between those of its ends.
pub(crate) fn shade(column: usize) -> Color {
    let [first, last] = ENDS;
    let at = column as f64 / (LOGO_WIDTH - 1) as f64;
    let mix = |k: usize| {
        let (a, b) = (f64::from(first[k]), f64::from(last[k]));
        (a + (b - a) * at).round() as u8
    };
    let hex = format!("#{:02X}{:02X}{:02X}", mix(0), mix(1), mix(2));
    Color::from_hex(&hex).expect("a hex code")
}

#[cfg(feature = "program")]
#[cfg(test)]
mod tests {
    use super::*;

    const VERSION: &str = env!("CARGO_PKG_VERSION");

    fn sample(machine: &str) -> Vec<Vec<Span>> {
        about(&[
            machine,
            "? for help, :quit to end",
            "; for the system's shell",
        ])
    }

    const MACHINE: &str = "macOS 27.3, arm64, 10 cores, 32 GiB";

    #[test]
    fn the_logo_has_its_text_beside_it() {
        let text = render(&sample(MACHINE), 80, None);
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines.len(), 7);
        for (line, end) in lines[1..].iter().zip([
            &format!("r8 {VERSION}  the r8 shell, in development"),
            &format!("rtemis-r8 {VERSION}"),
            "macOS 27.3, arm64, 10 cores, 32 GiB",
            "? for help, :quit to end",
            "; for the system's shell",
            "https://r8.rtemis.org",
        ]) {
            let beside: String = line.chars().skip(LOGO_WIDTH + GAP).collect();
            assert_eq!(beside, end);
        }
        assert!(LOGO.lines().all(|l| l.chars().count() <= LOGO_WIDTH));
    }

    /// A narrow terminal has the text alone, and a text that is wider than another
    /// needs a wider one.
    #[test]
    fn a_narrow_terminal_has_no_logo() {
        let narrow = render(&sample(MACHINE), 71, None);
        assert_eq!(narrow.lines().count(), 6);
        assert!(
            narrow.starts_with(&format!("r8 {VERSION}  the r8 shell")),
            "{narrow}"
        );
        assert!(render(&sample(MACHINE), 72, None).lines().count() == 7);
        let long = sample(&"x".repeat(60));
        assert_eq!(render(&long, 80, None).lines().count(), 6);
    }

    /// The colors go from teal to orange, and change no character.
    #[test]
    fn the_logo_goes_from_teal_to_orange() {
        assert_eq!(
            (shade(0).hex(), shade(29).hex()),
            ("#6CA3A0".into(), "#F08904".into())
        );
        let deep = render(&sample(MACHINE), 80, Some(ColorDepth::TrueColor));
        let colors = render(&sample(MACHINE), 80, Some(ColorDepth::Colors256));
        assert!(
            deep.contains("\x1b[38;2;108;163;160m")
                && deep.contains(&format!("\x1b[1mr8 {VERSION}"))
        );
        assert!(colors.contains("\x1b[38;5;") && !colors.contains("38;2;"));
        let mut plain = String::new();
        let mut parts = deep.split('\x1b');
        plain += parts.next().unwrap_or_default();
        parts.for_each(|p| plain += p.split_once('m').expect("a code").1);
        assert_eq!(plain, render(&sample(MACHINE), 80, None));
    }

    #[test]
    fn the_system_states_its_version() {
        let plist = "<key>ProductVersion</key>\n\t<string>27.3</string>\n<key>x</key>";
        assert_eq!(product_version(plist), Some("27.3"));
        assert_eq!(product_version(""), None);
        let release = "NAME=\"Ubuntu\"\nPRETTY_NAME=\"Ubuntu 24.04.1 LTS\"\n";
        assert_eq!(pretty_name(release).as_deref(), Some("Ubuntu 24.04.1 LTS"));
        assert_eq!(pretty_name("PRETTY_NAME=\n"), None);
        assert!(machine().contains(" core"), "{}", machine());
    }
}
