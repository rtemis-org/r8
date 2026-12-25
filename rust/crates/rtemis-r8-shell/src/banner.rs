//! What the prompt prints as it starts: r8's logo, and beside it the versions,
//! the system, and how to end.

use rtemis_r8::text::{Color, ColorDepth, Role, Style, Theme, encode_ansi, span_text};

/// The logo in braille, 7 lines of at most [`LOGO_WIDTH`] characters.
const LOGO: &str = include_str!("logo.braille");
const LOGO_WIDTH: usize = 30;
/// What stands between the logo and the text.
const GAP: usize = 3;
/// The width of a terminal below which the text stands alone.
const WIDE: usize = 72;
/// The colors of the first and of the last column of the logo: rtemis teal and
/// orange.
const ENDS: [[u8; 3]; 2] = [[0x6C, 0xA3, 0xA0], [0xF0, 0x89, 0x04]];

/// `(width, colors) -> text`: the lines of the start, for a terminal of `width`
/// characters, in the depth `colors`, and plain without one.
pub fn banner(width: usize, colors: Option<ColorDepth>) -> String {
    render(&about(), width, colors)
}

/// The name and version of the shell, and the lines after it. None names the
/// user, the machine, or a path.
fn about() -> (String, [String; 5]) {
    let version = env!("CARGO_PKG_VERSION");
    let lines = [
        format!("rtemis-r8 {}", rtemis_r8::VERSION),
        machine(),
        ":help for help, :quit to end".into(),
        "; for the system's shell".into(),
        "https://r8.rtemis.org".into(),
    ];
    (format!("r8 {version}"), lines)
}

/// The system, the architecture, the cores that r8 may use, and the memory:
/// `macOS 27.3, arm64, 10 cores, 32 GiB`.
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
fn product_version(plist: &str) -> Option<&str> {
    let (_, rest) = plist.split_once("<key>ProductVersion</key>")?;
    let (_, rest) = rest.split_once("<string>")?;
    Some(rest.split_once("</string>")?.0)
}

/// The name that Linux's `os-release` states, such as `Ubuntu 24.04.1 LTS`.
fn pretty_name(release: &str) -> Option<String> {
    let mut lines = release.lines();
    let name = lines.find_map(|l| l.strip_prefix("PRETTY_NAME="))?;
    Some(name.trim_matches('"').to_string()).filter(|n| !n.is_empty())
}

fn render(
    (name, lines): &(String, [String; 5]),
    width: usize,
    colors: Option<ColorDepth>,
) -> String {
    let title = "the r8 shell, in development";
    let mut text = vec![(
        format!("{name}  {title}"),
        format!(
            "{}  {}",
            styled(name, Role::Strong, colors),
            styled(title, Role::Muted, colors)
        ),
    )];
    text.extend(
        lines
            .iter()
            .map(|l| (l.clone(), styled(l, Role::Muted, colors))),
    );
    let widest = text.iter().map(|(plain, _)| plain.chars().count()).max();
    let logo = width >= WIDE.max(LOGO_WIDTH + GAP + widest.unwrap_or(0));
    let mut out = String::new();
    if !logo {
        for (plain, line) in text.iter().filter(|(plain, _)| !plain.is_empty()) {
            out += if colors.is_some() { line } else { plain };
            out.push('\n');
        }
        return out;
    }
    // The text begins beside the second line of the logo.
    let beside = std::iter::once("").chain(text.iter().map(|(_, line)| &**line));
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

/// `text` in the style of `role`.
fn styled(text: &str, role: Role, colors: Option<ColorDepth>) -> String {
    match colors {
        Some(depth) => encode_ansi(&span_text(text, role), &Theme::rtemis(), depth),
        None => text.to_string(),
    }
}

/// The color of the column `column` of the logo, between those of its ends.
fn shade(column: usize) -> Color {
    let [first, last] = ENDS;
    let at = column as f64 / (LOGO_WIDTH - 1) as f64;
    let mix = |k: usize| {
        let (a, b) = (f64::from(first[k]), f64::from(last[k]));
        (a + (b - a) * at).round() as u8
    };
    let hex = format!("#{:02X}{:02X}{:02X}", mix(0), mix(1), mix(2));
    Color::from_hex(&hex).expect("a hex code")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sample() -> (String, [String; 5]) {
        let machine = "macOS 27.3, arm64, 10 cores, 32 GiB";
        let lines = [
            "rtemis-r8 0.8.0",
            machine,
            ":help for help, :quit to end",
            "; for the system's shell",
            "https://r8.rtemis.org",
        ];
        ("r8 0.8.0".into(), lines.map(String::from))
    }

    #[test]
    fn the_logo_has_its_text_beside_it() {
        let text = render(&sample(), 80, None);
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines.len(), 7);
        for (line, end) in lines[1..].iter().zip([
            "r8 0.8.0  the r8 shell, in development",
            "rtemis-r8 0.8.0",
            "macOS 27.3, arm64, 10 cores, 32 GiB",
            ":help for help, :quit to end",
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
        let narrow = render(&sample(), 71, None);
        assert_eq!(narrow.lines().count(), 6);
        assert!(narrow.starts_with("r8 0.8.0  the r8 shell"), "{narrow}");
        assert!(render(&sample(), 72, None).lines().count() == 7);
        let mut long = sample();
        long.1[1] = "x".repeat(60);
        assert_eq!(render(&long, 80, None).lines().count(), 6);
    }

    /// The colors go from teal to orange, and change no character.
    #[test]
    fn the_logo_goes_from_teal_to_orange() {
        assert_eq!(
            (shade(0).hex(), shade(29).hex()),
            ("#6CA3A0".into(), "#F08904".into())
        );
        let deep = render(&sample(), 80, Some(ColorDepth::TrueColor));
        let colors = render(&sample(), 80, Some(ColorDepth::Colors256));
        assert!(deep.contains("\x1b[38;2;108;163;160m") && deep.contains("\x1b[1mr8 0.8.0"));
        assert!(colors.contains("\x1b[38;5;") && !colors.contains("38;2;"));
        let mut plain = String::new();
        let mut parts = deep.split('\x1b');
        plain += parts.next().unwrap_or_default();
        parts.for_each(|p| plain += p.split_once('m').expect("a code").1);
        assert_eq!(plain, render(&sample(), 80, None));
    }

    #[test]
    fn the_system_states_its_version() {
        let plist = "<key>ProductVersion</key>\n\t<string>27.3</string>\n<key>x</key>";
        assert_eq!(product_version(plist), Some("27.3"));
        assert_eq!(product_version(""), None);
        let release = "NAME=\"Ubuntu\"\nPRETTY_NAME=\"Ubuntu 24.04.1 LTS\"\n";
        assert_eq!(pretty_name(release).as_deref(), Some("Ubuntu 24.04.1 LTS"));
        assert_eq!(pretty_name("PRETTY_NAME=\n"), None);
        let (name, lines) = about();
        assert!(
            name.starts_with("r8 ") && lines[1].contains(" core"),
            "{lines:?}"
        );
    }
}
