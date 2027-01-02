//! The messages of R8's functions, which every host writes alike: the wording
//! of each message, and the line that a host prints, `<timestamp> <text>
//! [<caller>]`, the layout of rtemis.core's `msg()`. A message is an [`Event`];
//! the host gives the timestamp and its own caller where it has one, encodes
//! the line's roles ([`line_text`]) with its theme, and prints the line on its
//! thread, or hands the event to a host's function. A function builds a
//! message only at a verbosity of 1 or more.

use crate::text::{Line, Role, Span, Text};

/// A message: its level, its phase, `"start"` or `"end"` of a map, its
/// text, and the function that writes it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Event {
    /// The severity, `"info"`.
    pub level: &'static str,
    /// The moment of the work the message marks, `"start"` or `"end"`.
    pub phase: &'static str,
    /// The message.
    pub text: String,
    /// The function that writes it, by its qualified name for a function of R8,
    /// such as `"R8::map"`.
    pub caller: String,
}

/// The code that makes the calls of a map's typed functions: R8's Rust, as for
/// a table, or a loop of the host, as for a list.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Path {
    /// R8's Rust code calls the bodies.
    Rust,
    /// A loop of the host calls them.
    Host,
}

/// A typed function that a map calls, and whether its body is compiled code.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Body {
    /// The function's qualified name.
    pub function: String,
    /// Whether a package registered its body in compiled code.
    pub in_rust: bool,
}

/// Where the work of a map runs: the code that makes its calls, and the
/// bodies of the functions it calls.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Place {
    /// The code that makes the calls.
    pub path: Path,
    /// The functions called.
    pub bodies: Vec<Body>,
}

/// The languages a map's work runs in.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Engine {
    /// Rust alone.
    Rust,
    /// The host's language alone.
    Host,
    /// Rust and the host's language.
    Both,
}

impl Engine {
    /// The engine's name, of the host whose language is `host`: `"rust"`, the
    /// host's language in lower case, such as `"r"`, or both, `"rust+r"`.
    pub fn name(self, host: &str) -> String {
        match self {
            Engine::Rust => "rust".to_string(),
            Engine::Host => host.to_lowercase(),
            Engine::Both => format!("rust+{}", host.to_lowercase()),
        }
    }
}

impl Place {
    /// The languages the work runs in: a table's map runs in Rust, with the
    /// bodies in the host's language of the functions that have them; a list's
    /// map runs in the host, with the compiled bodies in Rust.
    pub fn engine(&self) -> Engine {
        let other = match self.path {
            Path::Rust => self.bodies.iter().any(|b| !b.in_rust),
            Path::Host => self.bodies.iter().any(|b| b.in_rust),
        };
        match (self.path, other) {
            (Path::Rust, false) => Engine::Rust,
            (Path::Host, false) => Engine::Host,
            _ => Engine::Both,
        }
    }

    /// The threads that the map's calls use of the `threads` the call may use:
    /// one where every body is in the host's language, whose calls run on the
    /// host's one thread, and `threads` otherwise.
    pub fn threads_used(&self, threads: u64) -> u64 {
        if !self.bodies.is_empty() && self.bodies.iter().all(|b| !b.in_rust) {
            1
        } else {
            threads
        }
    }

    /// `in Rust`, or `in Rust, with the body of `f` in R`, as `host` names the
    /// host's language.
    pub fn text(&self, host: &str) -> String {
        let (lang, other, other_lang) = match self.path {
            Path::Rust => ("Rust", false, host),
            Path::Host => (host, true, "Rust"),
        };
        let others: Vec<&str> = self
            .bodies
            .iter()
            .filter(|b| b.in_rust == other)
            .map(|b| b.function.as_str())
            .collect();
        if others.is_empty() {
            return format!("in {lang}");
        }
        format!(
            "in {lang}, with the {} of {} in {other_lang}",
            if others.len() == 1 { "body" } else { "bodies" },
            crate::problem::name_series(others.iter().copied(), "and")
        )
    }
}

/// The size of a map: its columns and groups, or its items, and its calls.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Size {
    /// The columns mapped, of a table.
    pub columns: Option<u64>,
    /// The groups of its rows.
    pub groups: Option<u64>,
    /// The items, of a list or a vector.
    pub items: Option<u64>,
    /// The calls of the typed function.
    pub calls: Option<u64>,
}

/// The label of a map of a `calc()` value whose expression the host writes
/// `expression`: `calc(mean(each()))`.
pub fn calc_label(expression: &str) -> String {
    format!("calc({expression})")
}

/// The text of the start of a long map of `label`:
/// `r8map(): pkgr::f over 10 columns and 100,000 groups, 1,000,000 calls, in Rust`.
pub fn map_start_text(label: &str, size: &Size, place: &Place, host: &str) -> String {
    start_text("R8::map", label, size, place, host)
}

/// The text of the start of the work of `function`, a qualified name, as
/// [`map_start_text`] writes it for `R8::map`, which the host names
/// ([`crate::problem::function_as`]).
pub(crate) fn start_text(
    function: &str,
    label: &str,
    size: &Size,
    place: &Place,
    host: &str,
) -> String {
    let mut parts = Vec::new();
    match (size.columns, size.groups, size.items) {
        (Some(c), Some(g), _) => parts.push(format!(
            "{} and {}",
            pluralize(c, "column", "columns"),
            pluralize(g, "group", "groups")
        )),
        (Some(c), None, _) => parts.push(pluralize(c, "column", "columns")),
        (None, _, Some(i)) => parts.push(pluralize(i, "item", "items")),
        _ => {}
    }
    let over = if parts.is_empty() {
        String::new()
    } else {
        format!(" over {}", parts.join(""))
    };
    let calls = size
        .calls
        .map(|n| format!(", {}", pluralize(n, "call", "calls")))
        .unwrap_or_default();
    format!(
        "{}(): {label}{over}{calls}, {}",
        crate::problem::function_as(function, host),
        place.text(host)
    )
}

/// The text of the end of a long map: its wall time, the CPU time of the
/// process, the threads that its calls use of the `threads` that its work may
/// use ([`Place::threads_used`]), and where it ran:
/// `r8map(): completed in 3.3 s, CPU 3.2 s of 1 thread, in Rust`; without a
/// CPU time, `r8map(): completed in 3.3 s on 1 thread, in Rust`.
pub fn map_end_text(
    wall: f64,
    cpu: Option<f64>,
    threads: u64,
    place: &Place,
    host: &str,
) -> String {
    let cpu = cpu.map_or(" on".to_string(), |c| format!(", CPU {} s of", seconds(c)));
    format!(
        "{}(): completed in {} s{cpu} {}, {}",
        crate::problem::function_as("R8::map", host),
        seconds(wall),
        pluralize(place.threads_used(threads), "thread", "threads"),
        place.text(host)
    )
}

/// The text of the long maps of a command whose end lines its throttle
/// counted, of one kind: nested where another map was open at their start,
/// outer otherwise; their count, the sum of their wall times, and the sum of
/// the CPU time of the process over them:
/// `999 more nested maps of r8map() completed: 298 s, CPU 297 s`, without the
/// clause `CPU 297 s` where `cpu` is `None`.
pub fn maps_completed_text(
    nested: bool,
    count: u64,
    wall: f64,
    cpu: Option<f64>,
    host: &str,
) -> String {
    format!(
        "{} more {} {} of {}() completed: {}{}",
        group_digits(count),
        if nested { "nested" } else { "outer" },
        if count == 1 { "map" } else { "maps" },
        crate::problem::function_as("R8::map", host),
        duration(wall),
        cpu.map(|c| format!(", CPU {}", duration(c)))
            .unwrap_or_default()
    )
}

/// The text of a benchmark's result: its wall time, the CPU time of the
/// process, its ratio to the wall time, the threads that R8's work may use,
/// the most memory that the process of the host held, and the languages of R8's work,
/// where the expression ran a table function of R8:
/// `r8bench(): 3.3 s, CPU 3.2 s (1.0 of 4 threads), peak memory of the R process 1.2 GiB, in Rust`.
/// A time under 1 s is in milliseconds. Without a CPU time, the threads stand
/// alone: `r8bench(): 3.3 s, up to 4 threads`. `host` names the host's
/// language.
pub fn bench_result_text(
    wall: f64,
    cpu: Option<f64>,
    threads: u64,
    peak: Option<u64>,
    engine: Option<Engine>,
    host: &str,
) -> String {
    let threads = pluralize(threads, "thread", "threads");
    let cpu = match cpu {
        Some(c) => {
            let ratio = if wall > 0.0 { c / wall } else { 0.0 };
            format!("CPU {} ({ratio:.1} of {threads})", duration(c))
        }
        None => format!("up to {threads}"),
    };
    let memory = peak
        .map(|p| {
            format!(
                ", peak memory of the {host} process {}",
                crate::text::format_size(p)
            )
        })
        .unwrap_or_default();
    let place = match engine {
        Some(Engine::Rust) => ", in Rust".to_string(),
        Some(Engine::Host) => format!(", in {host}"),
        Some(Engine::Both) => format!(", in Rust and {host}"),
        None => String::new(),
    };
    format!(
        "{}(): {}, {cpu}{memory}{place}",
        crate::problem::function_as("R8::bench", host),
        duration(wall),
    )
}

/// A message as text, `<timestamp> <text> [<caller>]`, whose text is `lines`,
/// each on a line of its own, the caller at the end of the last, as the host of
/// the language `host` names it; without a caller, the timestamp and the text.
pub fn line(
    timestamp: &str,
    lines: &[impl AsRef<str>],
    caller: Option<&str>,
    host: &str,
) -> String {
    crate::text::encode_plain(&line_text(timestamp, lines, caller, host))
}

/// The line of [`line()`] in roles, by the rules of a message
/// ([`crate::diagnostic::styled`]): the timestamp and the caller in brackets
/// [`Role::Muted`], as rtemis writes the caller of its messages, and each
/// name of the text in backticks [`Role::Name`]. A message has the lines that
/// its composer gives: a line break within one, such as that of a file's
/// name, is escaped as every control character is.
pub fn line_text(
    timestamp: &str,
    lines: &[impl AsRef<str>],
    caller: Option<&str>,
    host: &str,
) -> Text {
    let mut text = Vec::with_capacity(lines.len());
    let mut spans = vec![
        Span::new(timestamp, Role::Muted),
        Span::new(" ", Role::Plain),
    ];
    for (i, line) in lines.iter().enumerate() {
        if i > 0 {
            text.push(Line::new(0, std::mem::take(&mut spans)));
        }
        crate::diagnostic::styled::named(line.as_ref(), Role::Plain, &mut spans);
    }
    if let Some(c) = caller.filter(|c| !c.is_empty()) {
        spans.push(Span::new(" ", Role::Plain));
        spans.push(Span::new(
            format!("[{}]", crate::problem::function_as(c, host)),
            Role::Muted,
        ));
    }
    text.push(Line::new(0, spans));
    Text { lines: text }
}

/// The line that R prints when R8 is attached: R8's version `r8_version`,
/// the core's version, and the `threads` of the table functions
/// with the option that sets them: `R8 0.7.0 (rtemis-r8 0.7.0); 8 threads
/// available (option r8.n_threads)`. A build without checks of values
/// (`unchecked`, the binding's feature for the table benchmark) says so,
/// since it holds only values that are valid for their types.
pub fn startup_text(r8_version: &str, threads: u64, unchecked: bool) -> String {
    let option = crate::settings::setting("n_threads")
        .and_then(|s| {
            s.r_sources.iter().find_map(|src| match src {
                crate::settings::Source::Option(name) => Some(*name),
                _ => None,
            })
        })
        .unwrap_or_default();
    let mut text = format!(
        "R8 {r8_version} (rtemis-r8 {}); {} available (option {option})",
        crate::VERSION,
        pluralize(threads, "thread", "threads")
    );
    if unchecked {
        text.push_str(
            "; this build checks no values (feature `unchecked`), for benchmarks: it holds only values that are valid for their types",
        );
    }
    text
}

/// `n` with its noun, the digits grouped by thousands: `1,000,000 calls`.
pub fn pluralize(n: u64, one: &str, many: &str) -> String {
    format!("{} {}", group_digits(n), if n == 1 { one } else { many })
}

/// The text `t` as a message shows it: `t`, or, where it is wider than `at`
/// display columns, its first grapheme clusters within `at - 3` columns and
/// `...`, a cut that keeps each character with its combining marks.
pub fn cut_text(t: &str, at: usize) -> String {
    crate::layout::cut(t, at, false)
}

/// `code` in the marks that show where it starts and ends in a sentence:
/// backticks, and for code that holds a backtick, whose pair around it would
/// read as the end of the first, parentheses, which are code too:
/// ``(`mean crp` > 2)``. A name, `` `site.text` ``, and a call,
/// ``mean(`mean crp`)``, show their own ends and stand as they are.
pub(crate) fn in_backticks(code: &str) -> String {
    match code {
        _ if !code.contains('`') => format!("`{code}`"),
        _ if shows_its_ends(code) => code.to_string(),
        _ => format!("({code})"),
    }
}

/// `code -> logical`: whether `code` is one quoted name, one call, or an
/// expression in one pair of parentheses: no character outside its quotes and
/// its brackets is a space or follows a closed pair.
fn shows_its_ends(code: &str) -> bool {
    let (mut depth, mut quote, mut is_closed) = (0_u32, None, false);
    let mut chars = code.chars();
    while let Some(c) = chars.next() {
        if let Some(q) = quote {
            match c {
                '\\' => drop(chars.next()),
                _ if c == q => (quote, is_closed) = (None, depth == 0),
                _ => {}
            }
            continue;
        }
        if depth == 0 && (is_closed || c.is_whitespace()) {
            return false;
        }
        match c {
            '`' | '"' | '\'' => quote = Some(c),
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' => {
                depth = depth.saturating_sub(1);
                is_closed = depth == 0;
            }
            _ => {}
        }
    }
    true
}

/// `text` with its first letter in upper case, where that is an ASCII letter. For
/// text that may begin with code, [`crate::rules::fault::Fault::capitalized()`]
/// tells the two apart.
pub(crate) fn capitalized(text: &str) -> String {
    let mut out = text.to_string();
    if let Some(c) = out.get_mut(..1) {
        c.make_ascii_uppercase();
    }
    out
}

/// `count -> text`: the count of the items that a list leaves out, `994 more`.
pub fn more_items(n: u64) -> String {
    format!("{} more", group_digits(n))
}

/// The digits of `n` in groups of three, separated by commas.
pub fn group_digits(n: u64) -> String {
    let digits = n.to_string();
    let mut out = String::with_capacity(digits.len() + digits.len() / 3);
    for (i, c) in digits.chars().enumerate() {
        if i > 0 && (digits.len() - i).is_multiple_of(3) {
            out.push(',');
        }
        out.push(c);
    }
    out
}

/// A time in seconds: two decimals below 1 s, one below 10 s, and none above.
fn seconds(x: f64) -> String {
    let x = x.max(0.0);
    if x < 1.0 {
        format!("{x:.2}")
    } else if x < 10.0 {
        format!("{x:.1}")
    } else {
        format!("{x:.0}")
    }
}

/// A duration with its unit: milliseconds under 1 s, with two significant
/// digits from 1 ms, and seconds from 1 s, with one decimal under 10 s:
/// `0.45 ms`, `350 ms`, `2.4 s`, `14 s`.
pub fn duration(x: f64) -> String {
    let x = x.max(0.0);
    if x >= 1.0 {
        return format!("{} s", seconds(x));
    }
    let ms = x * 1e3;
    if ms < 1.0 {
        format!("{ms:.2} ms")
    } else if ms < 10.0 {
        format!("{ms:.1} ms")
    } else {
        format!("{ms:.0} ms")
    }
}

/// The message of a fault of r8 itself at `place` where no statement ran, such as one of a
/// help that a page asks for.
pub fn call_fault_text(place: &str) -> String {
    faulted(
        " and gave no answer. Each name keeps its value.",
        "ask again, and report ",
        place,
    )
}

/// The message of a fault, which `more` ends: its suggestion is `what` and the place.
pub fn faulted(more: &str, what: &str, place: &str) -> String {
    let repository = env!("CARGO_PKG_REPOSITORY");
    let report = format!("{what}`{place}`, where r8's code failed, at {repository}/issues");
    format!("r8 failed by a fault of its own{more}\n  Suggestion: {report}")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn place(path: Path, bodies: &[(&str, bool)]) -> Place {
        Place {
            path,
            bodies: bodies
                .iter()
                .map(|(f, r)| Body {
                    function: f.to_string(),
                    in_rust: *r,
                })
                .collect(),
        }
    }

    #[test]
    fn code_in_a_sentence_shows_where_it_ends() {
        for (code, shown) in [
            ("crp > 2", "`crp > 2`"),
            ("`mean crp`", "`mean crp`"),
            ("mean(`mean crp`)", "mean(`mean crp`)"),
            ("`mean crp` > 2.0", "(`mean crp` > 2.0)"),
            ("`mean crp`.text", "(`mean crp`.text)"),
            ("`a b` > `c d`", "(`a b` > `c d`)"),
            ("f(`a b`) + g(1)", "(f(`a b`) + g(1))"),
            ("(`a b` + 1) * 2", "((`a b` + 1) * 2)"),
            ("f(\"a)\", `b c`)", "f(\"a)\", `b c`)"),
            ("labs |> filter(`a b` > 1)", "(labs |> filter(`a b` > 1))"),
        ] {
            assert_eq!(in_backticks(code), shown);
        }
    }

    #[test]
    fn startup_text_states_the_versions_and_the_threads() {
        let v = crate::VERSION;
        assert_eq!(
            startup_text("0.7.0", 1, false),
            format!("R8 0.7.0 (rtemis-r8 {v}); 1 thread available (option r8.n_threads)")
        );
        assert!(
            startup_text("0.7.0", 8, true).starts_with(&format!(
                "R8 0.7.0 (rtemis-r8 {v}); 8 threads available (option r8.n_threads); this build checks no values"
            ))
        );
    }

    #[test]
    fn the_counted_maps_of_a_command_read_as_one_line_of_each_kind() {
        assert_eq!(
            maps_completed_text(true, 999, 298.2, Some(297.0), "R"),
            "999 more nested maps of r8map() completed: 298 s, CPU 297 s"
        );
        assert_eq!(
            maps_completed_text(false, 1, 0.45, Some(0.4), "R"),
            "1 more outer map of r8map() completed: 450 ms, CPU 400 ms"
        );
    }

    #[test]
    fn a_place_names_the_bodies_in_the_other_language() {
        let p = place(Path::Rust, &[("pkgr::spread", true)]);
        assert_eq!((p.engine(), p.text("R")), (Engine::Rust, "in Rust".into()));
        let p = place(Path::Rust, &[("pkgr::a", false), ("pkgr::b", true)]);
        assert_eq!(p.engine().name("R"), "rust+r");
        assert_eq!(p.text("R"), "in Rust, with the body of `pkgr::a` in R");
        let p = place(Path::Host, &[("pkgr::a", true), ("pkgr::b", true)]);
        assert_eq!(
            p.text("R"),
            "in R, with the bodies of `pkgr::a` and `pkgr::b` in Rust"
        );
        assert_eq!(place(Path::Host, &[("f", false)]).engine(), Engine::Host);
    }

    #[test]
    fn a_message_writes_its_lines_and_escapes_a_line_break_within_one() {
        let lines = ["Read a.csv.", "  text: `b\nc`."];
        assert_eq!(
            line("T", &lines, Some("R8::read"), "R"),
            "T Read a.csv.\n  text: `b\\nc`. [r8read]"
        );
        let text = line_text("T", &lines, Some("R8::read"), "R");
        assert_eq!(text.lines[1].spans[1], Span::new("`b\nc`", Role::Name));
        assert_eq!(line("T", &["a\nb"], None, "R"), "T a\\nb");
    }

    #[test]
    fn the_lines_of_a_map() {
        let p = place(Path::Rust, &[("pkgr::spread", true)]);
        let size = Size {
            columns: Some(10),
            groups: Some(100_000),
            calls: Some(1_000_000),
            ..Size::default()
        };
        assert_eq!(
            map_start_text("pkgr::spread", &size, &p, "R"),
            "r8map(): pkgr::spread over 10 columns and 100,000 groups, 1,000,000 calls, in Rust"
        );
        assert_eq!(calc_label("mean(each())"), "calc(mean(each()))");
        assert_eq!(
            map_end_text(3.31, Some(3.2), 1, &p, "R"),
            "r8map(): completed in 3.3 s, CPU 3.2 s of 1 thread, in Rust"
        );
        assert_eq!(
            line(
                "2026-11-27 10:04:12",
                &["r8map(): completed"],
                Some("R8::map"),
                "R"
            ),
            "2026-11-27 10:04:12 r8map(): completed [r8map]"
        );
        assert_eq!(
            bench_result_text(
                3.31,
                Some(3.2),
                4,
                Some(1_300_000_000),
                Some(Engine::Both),
                "R"
            ),
            "r8bench(): 3.3 s, CPU 3.2 s (1.0 of 4 threads), peak memory of the R process 1.21 GiB, in Rust and R"
        );
        assert_eq!(
            bench_result_text(0.05, Some(0.0), 1, None, None, "R"),
            "r8bench(): 50 ms, CPU 0.00 ms (0.0 of 1 thread)"
        );
        // An operating system that gives no CPU time.
        assert_eq!(
            map_end_text(3.31, None, 1, &p, "R"),
            "r8map(): completed in 3.3 s on 1 thread, in Rust"
        );
        assert_eq!(
            maps_completed_text(true, 2, 0.45, None, "R"),
            "2 more nested maps of r8map() completed: 450 ms"
        );
        assert_eq!(
            bench_result_text(3.31, None, 4, None, None, "R"),
            "r8bench(): 3.3 s, up to 4 threads"
        );
        assert_eq!(duration(0.000_514), "0.51 ms");
        assert_eq!(duration(0.003_21), "3.2 ms");
        assert_eq!(duration(0.999), "999 ms");
        assert_eq!(duration(12.4), "12 s");
        assert_eq!(seconds(0.254), "0.25");
        assert_eq!(seconds(12.4), "12");
        assert_eq!(group_digits(999), "999");
    }
}
