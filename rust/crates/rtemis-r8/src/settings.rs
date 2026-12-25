//! R8's settings: the values that R8's functions take where an argument whose
//! default the function decides is `NULL`, such as `n_threads`, and the
//! settings of a session that no argument takes, such as `string_writes`.
//!
//! The list is fixed. Each setting has a key, the name of the argument whose
//! default it gives, or of the session's setting; the calls that read it
//! ([`Reads`]); the declared type of its value; and, for each host, its
//! sources in the order the host reads them, the last one always present: the
//! built-in value, or what the session shows. A host reads a setting from its
//! sources at each call that takes it, and the first source that holds a value
//! gives it ([`first`]); an environment variable ([`Source::Env`]) gives the
//! value that the host read once, when it loaded, and a call checks that value
//! as it checks an option's. The core checks the value of a source against the
//! declared type ([`crate::arguments::field_type`]), and words the message of
//! the value, its source, and the order of the sources ([`message`]). R's
//! `r8setting(key = "n_threads")` returns the value that a call takes at that
//! moment, with that message.
//!
//! spec: R8/class-system#settings

use crate::diagnostic::{Diagnostic, Kind, Severity};
use crate::layout::display_width;
use crate::message::pluralize;
use crate::text::{Line, Role, Span, Text};

/// A place where a host reads a setting.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Source {
    /// The value of the running print of an R8 value or text, which a method
    /// that writes with the host's own output reads.
    RunningPrint,
    /// A session option of the host, such as R's `r8.n_threads`.
    Option(&'static str),
    /// An environment variable of the process, such as `R8_OUTPUT_TYPE`, as
    /// the host read it when it loaded.
    Env(&'static str),
    /// What the host's session shows, from the facts the host gathers
    /// ([`crate::text::determine`]).
    Detected,
    /// The built-in value of the setting.
    Builtin,
}

impl Source {
    /// The source as R names it in a message, such as "the option
    /// `r8.n_threads`"; the last source of `setting`, the session or the
    /// built-in value, takes the name in [`Setting::last`].
    pub fn r_name(self, setting: &Setting) -> String {
        match self {
            Source::RunningPrint => "the running `print()`".to_string(),
            Source::Option(name) => format!("the option `{name}`"),
            Source::Env(name) => format!("the environment variable `{name}`"),
            Source::Detected | Source::Builtin => setting.last.0.to_string(),
        }
    }
}

/// The built-in value of a setting.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Builtin {
    /// The count of [`builtin_threads()`].
    Threads,
    /// A string, such as `"box"`.
    Text(&'static str),
    /// R8's theme, which R holds as `NULL` and `r8theme()` writes.
    Theme,
    /// A count, such as `100000`.
    Count(u64),
    /// The memory available at the call, a reading of the machine's current
    /// use ([`crate::memory::read()`]), in bytes.
    Memory,
}

/// The calls that read a setting.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Reads {
    /// Each call whose argument named by the setting's key is `NULL`, as
    /// where the call omits it.
    Argument,
    /// Each call that does the work that the text states, such as "that
    /// writes the strings of a new character vector"; the session alone sets
    /// the setting, which no function takes as an argument.
    Calls(&'static str),
}

/// One of R8's settings.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Setting {
    /// The key: the name of the argument whose default the setting gives, or,
    /// for a setting of the session, its name.
    pub key: &'static str,
    /// The calls that read the setting.
    pub reads: Reads,
    /// The key of the value's declared type in
    /// [`crate::arguments::field_type`]; `None` for a theme of text, an object
    /// of the host, `r8theme()` in R.
    pub argument: Option<&'static str>,
    /// What the setting sets, a sentence.
    pub description: &'static str,
    /// The built-in value, R's last source of the setting; `None` for the
    /// output type, whose last source is the session.
    pub builtin: Option<Builtin>,
    /// The last source, always present: its name, such as "the built-in
    /// count", and its rule, such as "half the logical cores".
    pub last: (&'static str, &'static str),
    /// R's sources, in the order R reads them.
    pub r_sources: &'static [Source],
    /// The lines that the message of a value adds, each after the value as
    /// the message writes it, such as `"direct"`.
    pub value_notes: &'static [(&'static str, &'static str)],
}

/// The built-in value of the setting `pivot_max_columns`: the new columns
/// that a pivot gives at most.
pub const PIVOT_MAX_COLUMNS: u64 = 100_000;

/// The keys of R8's settings, in the order of [`SETTINGS`].
pub const KEYS: [&str; 8] = [
    "n_threads",
    "table_style",
    "html_style",
    "theme",
    "output_type",
    "string_writes",
    "pivot_max_columns",
    "memory_limit",
];

/// R8's settings, in the order of [`KEYS`].
pub static SETTINGS: [Setting; 8] = [
    Setting {
        key: "n_threads",
        reads: Reads::Argument,
        argument: Some("threads"),
        description: "The threads that the work of a function in Rust uses.",
        builtin: Some(Builtin::Threads),
        last: (
            "the built-in count",
            "the performance cores of a processor that also has efficiency cores, otherwise half the logical cores, at least 1, at most 2 where the environment variable `_R_CHECK_LIMIT_CORES_` is set, and at most `OMP_THREAD_LIMIT`",
        ),
        r_sources: &[Source::Option("r8.n_threads"), Source::Builtin],
        value_notes: &[],
    },
    Setting {
        key: "table_style",
        reads: Reads::Argument,
        argument: Some("table_style"),
        description: "The style of a printed table: \"box\", a box of light lines around the grid, or \"grid\", the grid without lines.",
        builtin: Some(Builtin::Text("box")),
        last: ("the built-in style", "\"box\""),
        r_sources: &[Source::Option("r8.table_style"), Source::Builtin],
        value_notes: &[],
    },
    Setting {
        key: "html_style",
        reads: Reads::Argument,
        argument: Some("html_style"),
        description: "The style of HTML output: \"inline\", a `style` attribute on each span, or \"classes\", a class on each span for the stylesheet of `r8css()`.",
        builtin: Some(Builtin::Text("inline")),
        last: ("the built-in style", "\"inline\""),
        r_sources: &[Source::Option("r8.html_style"), Source::Builtin],
        value_notes: &[],
    },
    Setting {
        key: "theme",
        reads: Reads::Argument,
        argument: None,
        description: "The styles of the roles of text, a theme of `r8theme()`.",
        builtin: Some(Builtin::Theme),
        last: ("the built-in theme", "R8's theme, `r8theme()`"),
        r_sources: &[
            Source::RunningPrint,
            Source::Option("r8.theme"),
            Source::Builtin,
        ],
        value_notes: &[],
    },
    Setting {
        key: "output_type",
        reads: Reads::Argument,
        argument: Some("output_type"),
        description: "The output type of printed text: \"plain\", \"ansi\", \"html\", or \"markdown\".",
        builtin: None,
        last: (
            "the session",
            "\"plain\" where `NO_COLOR` is set or knitr runs, \"ansi\" in Positron, in RStudio with console color, and where standard output is a terminal, other than in R.app and Rgui, and \"plain\" otherwise",
        ),
        r_sources: &[
            Source::RunningPrint,
            Source::Option("r8.output_type"),
            Source::Env("R8_OUTPUT_TYPE"),
            Source::Detected,
        ],
        value_notes: &[],
    },
    Setting {
        key: "string_writes",
        reads: Reads::Calls("that writes the strings of a new character vector"),
        argument: Some("string_writes"),
        description: "The form in which R8 writes the strings of a new character vector: \"api\", each through R's `SET_STRING_ELT()`, or \"direct\", stores of their pointers into the vector's array, which leave the reference counts of the strings below their references.",
        builtin: Some(Builtin::Text("api")),
        last: ("the built-in form", "\"api\""),
        r_sources: &[
            Source::Option("r8.string_writes"),
            Source::Env("R8_STRING_WRITES"),
            Source::Builtin,
        ],
        value_notes: &[(
            "\"direct\"",
            "Direct stores leave the reference counts of the strings below their references, which `SET_STRING_ELT()` keeps. R8 stores strings directly on R 4.6 and earlier, the versions on which it checked the stores, and through `SET_STRING_ELT()` on a newer R. The startup message of `library(R8)` states the setting where it is `\"direct\"` at attach, and no call signals it.",
        )],
    },
    Setting {
        key: "pivot_max_columns",
        reads: Reads::Calls("that pivots a table"),
        argument: Some("count"),
        description: "The new columns that a pivot gives at most; a pivot that gives more is refused, naming the names column.",
        builtin: Some(Builtin::Count(PIVOT_MAX_COLUMNS)),
        last: ("the built-in limit", "100,000"),
        r_sources: &[Source::Option("r8.pivot_max_columns"), Source::Builtin],
        value_notes: &[],
    },
    Setting {
        key: "memory_limit",
        reads: Reads::Calls(
            "whose allocation grows with its result or with its groups: a pivot, a join, an unpivot, and a summary, a map, or a computation by keys",
        ),
        argument: Some("bytes"),
        description: "The bytes that a call may allocate: a call that needs more is refused, and a call that needs more than half runs with a message of its cost; `Inf` leaves the address space as the only bound.",
        builtin: Some(Builtin::Memory),
        last: (
            "the built-in limit",
            "the memory available at the call, a reading of the machine's current use: on Linux, `MemAvailable` of `/proc/meminfo` and the limit of the process's cgroup less the memory it holds, the smaller; on macOS, the free, inactive, and purgeable pages; on Windows, the smaller of the physical memory available and the commit charge left; a call that needs less than 64 MiB reads nothing and runs",
        ),
        r_sources: &[
            Source::Option("r8.memory_limit"),
            Source::Env("R8_MEMORY_LIMIT"),
            Source::Builtin,
        ],
        value_notes: &[],
    },
];

/// The setting of the key `key`; `None` for another key.
pub fn setting(key: &str) -> Option<&'static Setting> {
    SETTINGS.iter().find(|s| s.key == key)
}

impl Setting {
    /// The notation of the value's declared type
    /// ([`crate::ir::notation::notation`]), such as `integer [1, Inf), whole
    /// doubles admitted`; a theme is `` theme of `r8theme()` ``.
    pub fn type_notation(&self, s: &dyn crate::problem::Syntax) -> String {
        self.argument
            .and_then(crate::arguments::field_type)
            .map_or_else(
                || "theme of `r8theme()`".to_string(),
                |t| crate::ir::notation::notation(&t, s),
            )
    }

    /// R's sources in order, each named, the last with its rule: "the option
    /// `r8.table_style`; the built-in style, \"box\"".
    pub fn r_rule(&self) -> String {
        self.r_sources
            .iter()
            .map(|s| match s {
                Source::Detected | Source::Builtin => {
                    format!("{}, {}", self.last.0, self.last.1)
                }
                _ => s.r_name(self),
            })
            .collect::<Vec<_>>()
            .join("; ")
    }

    /// The value as a message and the table of `r8setting()` write it: `value`,
    /// written as R writes it, such as `4` or `"box"`; a theme, which `value`
    /// leaves `None`, is "R8's theme" from the built-in value and "a theme of
    /// `r8theme()`" from another source.
    pub fn value_text(&self, value: Option<&str>, source: usize) -> String {
        match value {
            Some(v) => v.to_string(),
            None if self.r_sources.get(source) == Some(&Source::Builtin) => {
                "R8's theme".to_string()
            }
            None => "a theme of `r8theme()`".to_string(),
        }
    }
}

/// The form in which R's binding writes the strings of a new character
/// vector: the setting `string_writes`. spec: R8/class-system#settings
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StringWrites {
    /// Each string through R's `SET_STRING_ELT()`, which keeps the write
    /// barrier and the reference count of the string.
    Api,
    /// Stores of the pointers of strings into the array of a vector that the
    /// call allocated, of strings that its input columns hold: the strings
    /// are as old as the vector or older, so the write barrier has nothing to
    /// record, and their reference counts stay below their references.
    Direct,
}

/// The newest major and minor version of R on which R8 checked direct stores
/// of strings ([`StringWrites::Direct`]).
pub const R_CHECKED: (u32, u32) = (4, 6);

impl StringWrites {
    /// The value's name, `"api"` or `"direct"`.
    pub fn name(self) -> &'static str {
        match self {
            StringWrites::Api => "api",
            StringWrites::Direct => "direct",
        }
    }

    /// The form of the name `name`.
    pub fn from_name(name: &str) -> Option<StringWrites> {
        match name {
            "api" => Some(StringWrites::Api),
            "direct" => Some(StringWrites::Direct),
            _ => None,
        }
    }

    /// The form that a call takes on R of the version `r`, major and minor:
    /// the form chosen, and [`StringWrites::Api`] for
    /// [`StringWrites::Direct`] on an R newer than [`R_CHECKED`].
    pub fn on_r(self, r: (u32, u32)) -> StringWrites {
        match self {
            StringWrites::Direct if r > R_CHECKED => StringWrites::Api,
            w => w,
        }
    }

    /// The line of the startup message on R of the version `r`, where the
    /// setting is this form, read from the source that `source` names, such
    /// as "the option `r8.string_writes`" ([`Source::r_name()`]): `None` for
    /// [`StringWrites::Api`]; for [`StringWrites::Direct`], that R8 stores
    /// strings directly and that their reference counts stay below their
    /// references, or, on an R newer than [`R_CHECKED`], that it writes
    /// through `SET_STRING_ELT()`. The startup message alone states the
    /// setting: no call signals it.
    ///
    /// ```text
    /// `string_writes` is "direct", from the option `r8.string_writes`: R8 stores the strings of new character vectors directly, without `SET_STRING_ELT()`, and their reference counts stay below their references.
    /// ```
    pub fn startup_line(self, r: (u32, u32), source: &str) -> Option<String> {
        if self == StringWrites::Api {
            return None;
        }
        let form = crate::problem::Lit::Str(self.name().to_string());
        let head = format!(
            "`string_writes` is {}, from {source}",
            crate::problem::Syntax::lit(&crate::problem::RSyntax, &form)
        );
        Some(if self.on_r(r) == StringWrites::Direct {
            format!(
                "{head}: R8 stores the strings of new character vectors directly, without `SET_STRING_ELT()`, and their reference counts stay below their references."
            )
        } else {
            let (major, minor) = R_CHECKED;
            format!(
                "{head}, and R {}.{} is newer than R {major}.{minor}, the newest version on which R8 checked direct stores: R8 writes the strings of new character vectors through `SET_STRING_ELT()`.",
                r.0, r.1
            )
        })
    }
}

/// The first of `sources` that holds a value, by `read`, with its position;
/// `None` where none does. R's last source of each setting always holds one.
pub fn first<V>(
    sources: &[Source],
    mut read: impl FnMut(Source) -> Option<V>,
) -> Option<(V, usize)> {
    sources
        .iter()
        .enumerate()
        .find_map(|(i, s)| read(*s).map(|v| (v, i)))
}

/// The built-in count of threads: the performance cores of a processor that
/// also has efficiency cores (`performance_cores()`), otherwise half the
/// logical cores, at least 1 and at most the logical cores that the process
/// may use; at most 2 where the environment variable `_R_CHECK_LIMIT_CORES_`
/// is set to a value other than `false`, as R CMD check sets it for a
/// package's checks; and at most `OMP_THREAD_LIMIT`, where it is a whole
/// number of at least 1. The count is read once in a process, at its first
/// use: the cores, by system calls, and the two environment variables, which
/// R CMD check and the shell set before the process starts.
pub fn builtin_threads() -> usize {
    static COUNT: std::sync::OnceLock<usize> = std::sync::OnceLock::new();
    *COUNT.get_or_init(read_builtin_threads)
}

/// The built-in count of threads, read from the system and the environment.
fn read_builtin_threads() -> usize {
    let cores = std::thread::available_parallelism().map_or(1, |n| n.get());
    let mut n = performance_cores()
        .map_or(cores / 2, |p| p.min(cores))
        .max(1);
    let limited = std::env::var("_R_CHECK_LIMIT_CORES_")
        .is_ok_and(|v| !v.is_empty() && !v.eq_ignore_ascii_case("false"));
    if limited {
        n = n.min(2);
    }
    if let Some(max) = std::env::var("OMP_THREAD_LIMIT")
        .ok()
        .and_then(|v| v.trim().parse::<usize>().ok())
        .filter(|&m| m >= 1)
    {
        n = n.min(max);
    }
    n
}

/// The performance cores of a processor that also has efficiency cores, whose
/// threads end the same work after the performance cores' threads; `None` for
/// a processor of one kind of core, and where the system does not report the
/// kinds. macOS reports the cores of each kind (`hw.nperflevels`,
/// `hw.perflevel0.physicalcpu`).
#[cfg(target_os = "macos")]
fn performance_cores() -> Option<usize> {
    use std::ffi::{CStr, c_char, c_int, c_void};
    unsafe extern "C" {
        fn sysctlbyname(
            name: *const c_char,
            oldp: *mut c_void,
            oldlenp: *mut usize,
            newp: *mut c_void,
            newlen: usize,
        ) -> c_int;
    }
    let read = |name: &CStr| -> Option<i32> {
        let mut value: i32 = 0;
        let mut len = std::mem::size_of::<i32>();
        // SAFETY: `name` is a C string, and `value` holds the `len` bytes of
        // the integer that the call writes.
        let status = unsafe {
            sysctlbyname(
                name.as_ptr(),
                (&raw mut value).cast::<c_void>(),
                &raw mut len,
                std::ptr::null_mut(),
                0,
            )
        };
        (status == 0 && len == std::mem::size_of::<i32>()).then_some(value)
    };
    if read(c"hw.nperflevels")? < 2 {
        return None;
    }
    usize::try_from(read(c"hw.perflevel0.physicalcpu")?)
        .ok()
        .filter(|&n| n >= 1)
}

/// The performance cores of a processor that also has efficiency cores, as
/// on macOS. Linux reports the logical processors of each kind of core of a
/// hybrid processor of Intel (`/sys/devices/cpu_core/cpus`,
/// `/sys/devices/cpu_atom/cpus`), and the core of each logical processor
/// (`topology/core_id` and `topology/physical_package_id`), so that a core
/// of two logical processors counts once.
#[cfg(target_os = "linux")]
fn performance_cores() -> Option<usize> {
    let read = |path: &str| std::fs::read_to_string(path).ok();
    if cpu_list(&read("/sys/devices/cpu_atom/cpus")?).is_empty() {
        return None;
    }
    let mut cores = std::collections::HashSet::new();
    for cpu in cpu_list(&read("/sys/devices/cpu_core/cpus")?) {
        let at = |f: &str| read(&format!("/sys/devices/system/cpu/cpu{cpu}/topology/{f}"));
        cores.insert((at("physical_package_id")?, at("core_id")?));
    }
    (!cores.is_empty()).then_some(cores.len())
}

/// The performance cores of a processor that also has efficiency cores:
/// `None` on a system other than macOS and Linux.
#[cfg(not(any(target_os = "macos", target_os = "linux")))]
fn performance_cores() -> Option<usize> {
    None
}

/// The logical processors of a list in the form of Linux, such as
/// `0-7,16,18-19`; an entry that is not a number or a range is left out.
#[cfg(any(target_os = "linux", test))]
fn cpu_list(text: &str) -> Vec<usize> {
    text.trim()
        .split(',')
        .filter_map(|part| match part.split_once('-') {
            Some((a, b)) => Some((a.trim().parse().ok()?..=b.trim().parse().ok()?).collect()),
            None => part.trim().parse().ok().map(|c| vec![c]),
        })
        .flat_map(|v: Vec<usize>| v)
        .collect()
}

/// The message of the value of `setting` that a call takes at that moment, from
/// R's source at the position `source`: the value ([`Setting::value_text`]),
/// its source, R's sources in order, the calls that read the setting
/// ([`Reads`]), and the lines that the value adds ([`Setting::value_notes`]).
/// Its code is `setting_value`, and its class `r8_setting`.
///
/// ```text
/// `table_style` is "grid", from the option `r8.table_style`. [setting_value]
///   Sources, in order: the option `r8.table_style`; the built-in style, "box".
///   A function of R8 reads the setting at each call whose `table_style` is `NULL`, as where the call omits it.
/// ```
pub fn message(setting: &Setting, value: Option<&str>, source: usize) -> Diagnostic {
    message_noted(setting, value, source, None)
}

/// The message of [`message()`], with the line `note` after the others: for
/// the built-in value of `memory_limit`, the reading of the machine and where
/// it was read ([`crate::memory::Reading::text()`]).
pub fn message_noted(
    setting: &Setting,
    value: Option<&str>,
    source: usize,
    note: Option<&str>,
) -> Diagnostic {
    let from = setting
        .r_sources
        .get(source)
        .map_or_else(String::new, |s| s.r_name(setting));
    let reads = match setting.reads {
        Reads::Argument => format!(
            "A function of R8 reads the setting at each call whose `{}` is `NULL`, as where the call omits it.",
            setting.key
        ),
        Reads::Calls(work) => format!(
            "A function of R8 reads the setting at each call {work}, and the session alone sets it: no function takes it as an argument."
        ),
    };
    let notes: String = setting
        .value_notes
        .iter()
        .filter(|(v, _)| Some(*v) == value)
        .map(|(_, line)| *line)
        .chain(note)
        .map(|line| format!("\n  {line}"))
        .collect();
    Diagnostic {
        function: Some("R8::r8setting".to_string()),
        detail: Some(format!(
            "  Sources, in order: {}.\n  {reads}{notes}",
            setting.r_rule()
        )),
        ..Diagnostic::new(
            "setting_value",
            Kind::Setting,
            Severity::Info,
            format!(
                "`{}` is {}, from {from}.",
                setting.key,
                setting.value_text(value, source)
            ),
        )
    }
    .checked()
}

/// A row of the table of R8's settings: the key of a setting, its value as the
/// message writes it ([`Setting::value_text`]), and the source of the value.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SettingRow {
    /// The setting's key.
    pub key: String,
    /// The value.
    pub value: String,
    /// The source's name.
    pub source: String,
}

/// `(rows, host) -> text`: the print of the table of R8's settings in the
/// language `host`, one line for each setting with its value and its source,
/// and the call that gives the sources of one.
/// spec: R8/class-system#settings
///
/// ```text
/// <R8::Settings table> 8 settings
///   n_threads    2      the option `r8.n_threads`
///   table_style  "box"  the built-in style
///   r8setting(key = "n_threads") gives a setting's sources, in order
/// ```
pub fn table_text(rows: &[SettingRow], host: &str) -> Text {
    let width = |of: fn(&SettingRow) -> &str| {
        let widths = rows.iter().map(|r| display_width(of(r)));
        widths.max().unwrap_or(0) + 2
    };
    let (keys, values) = (width(|r| &r.key), width(|r| &r.value));
    let padded = |t: &str, to: usize| format!("{t}{}", " ".repeat(to - display_width(t)));
    let mut lines = vec![Line::new(
        0,
        vec![
            Span::new("<", Role::Bracket),
            Span::new("R8::", Role::Muted),
            Span::new("Settings", Role::TypeName),
            Span::new(" table", Role::Muted),
            Span::new(">", Role::Bracket),
            Span::new(
                format!(" {}", pluralize(rows.len() as u64, "setting", "settings")),
                Role::Summary,
            ),
        ],
    )];
    lines.extend(rows.iter().map(|r| {
        Line::new(
            1,
            vec![
                Span::new(padded(&r.key, keys), Role::FieldName),
                Span::new(padded(&r.value, values), Role::Scalar),
                Span::new(r.source.clone(), Role::Plain),
            ],
        )
    }));
    if let Some(first) = rows.first() {
        let call = crate::problem::function_as("R8::setting", host);
        lines.push(Line::new(
            1,
            vec![Span::new(
                format!(
                    "{call}(key = \"{}\") gives a setting's sources, in order",
                    first.key
                ),
                Role::Muted,
            )],
        ));
    }
    Text { lines }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The values and the sources of the settings stand in columns, and a
    /// table without a row has its header alone.
    #[test]
    fn the_table_of_settings_has_one_line_for_each() {
        let row = |key: &str, value: &str, source: &str| SettingRow {
            key: key.into(),
            value: value.into(),
            source: source.into(),
        };
        let rows = [
            row("n_threads", "2", "the option `r8.n_threads`"),
            row("table_style", "\"box\"", "the built-in style"),
        ];
        let lines = |rows: &[SettingRow]| table_text(rows, "R").plain_lines().join("\n");
        assert_eq!(
            lines(&rows),
            "<R8::Settings table> 2 settings\n  \
             n_threads    2      the option `r8.n_threads`\n  \
             table_style  \"box\"  the built-in style\n  \
             r8setting(key = \"n_threads\") gives a setting's sources, in order"
        );
        assert_eq!(lines(&[]), "<R8::Settings table> 0 settings");
    }

    #[test]
    fn a_list_of_logical_processors_reads_numbers_and_ranges() {
        assert_eq!(cpu_list("0-3,8,10-11\n"), vec![0, 1, 2, 3, 8, 10, 11]);
        assert_eq!(cpu_list("5"), vec![5]);
        assert_eq!(cpu_list(""), Vec::<usize>::new());
        assert_eq!(cpu_list("x,2"), vec![2]);
    }

    #[test]
    fn the_built_in_threads_are_the_performance_cores_of_a_hybrid_processor() {
        let cores = std::thread::available_parallelism().map_or(1, |n| n.get());
        let builtin = read_builtin_threads();
        assert!(builtin >= 1 && builtin <= cores);
        // Under R CMD check or OMP_THREAD_LIMIT the count is lower; the
        // comparison holds without them.
        let free = std::env::var_os("_R_CHECK_LIMIT_CORES_").is_none()
            && std::env::var_os("OMP_THREAD_LIMIT").is_none();
        if free {
            let expected = performance_cores()
                .map_or(cores / 2, |p| p.min(cores))
                .max(1);
            assert_eq!(builtin, expected);
            if let Some(p) = performance_cores() {
                assert!(p < cores, "a hybrid processor has efficiency cores too");
            }
        }
    }

    #[test]
    fn each_key_names_one_setting_in_order() {
        let keys: Vec<&str> = SETTINGS.iter().map(|s| s.key).collect();
        assert_eq!(keys, KEYS);
        for k in KEYS {
            assert_eq!(setting(k).map(|s| s.key), Some(k));
        }
        assert!(setting("threads").is_none());
    }

    #[test]
    fn each_declared_type_is_an_argument_key_and_holds_the_built_in_value() {
        for s in &SETTINGS {
            if let Some(a) = s.argument {
                assert!(crate::arguments::field_type(a).is_some(), "{a}");
            }
            if let Some(Builtin::Text(b)) = s.builtin {
                let crate::ir::FieldType::Character(c) =
                    crate::arguments::field_type(s.argument.unwrap()).unwrap()
                else {
                    panic!("{}", s.key)
                };
                assert!(c.values.unwrap().iter().any(|v| &**v == b), "{}", s.key);
                assert_eq!(s.last.1, format!("\"{b}\""));
            }
        }
        assert_eq!(
            setting("n_threads")
                .unwrap()
                .type_notation(&crate::problem::Neutral),
            "integer [1, Inf), whole doubles admitted"
        );
        assert_eq!(
            setting("theme")
                .unwrap()
                .type_notation(&crate::problem::Neutral),
            "theme of `r8theme()`"
        );
    }

    #[test]
    fn the_last_source_alone_always_holds_a_value() {
        for s in &SETTINGS {
            let (last, rest) = s.r_sources.split_last().unwrap();
            assert!(
                matches!(last, Source::Builtin | Source::Detected),
                "{}",
                s.key
            );
            assert_eq!(*last == Source::Builtin, s.builtin.is_some(), "{}", s.key);
            assert!(
                rest.iter()
                    .all(|x| !matches!(x, Source::Builtin | Source::Detected)),
                "{}",
                s.key
            );
        }
    }

    #[test]
    fn the_first_source_with_a_value_gives_it() {
        let s = setting("output_type").unwrap();
        let read = |x: Source| match x {
            Source::Env(_) => Some("html"),
            Source::Detected => Some("ansi"),
            _ => None,
        };
        assert_eq!(first(s.r_sources, read), Some(("html", 2)));
        assert_eq!(first(s.r_sources, |_| None::<&str>), None);
    }

    #[test]
    fn the_built_in_count_is_at_least_one() {
        assert!(builtin_threads() >= 1);
    }

    #[test]
    fn the_message_states_the_value_its_source_and_the_order() {
        let d = message(setting("table_style").unwrap(), Some("\"grid\""), 0);
        assert_eq!(d.code, "setting_value");
        assert_eq!(d.kind.classes(d.severity), &["r8_setting"]);
        assert_eq!(
            d.headline,
            "`table_style` is \"grid\", from the option `r8.table_style`."
        );
        assert_eq!(
            d.detail.as_deref(),
            Some(
                "  Sources, in order: the option `r8.table_style`; the built-in style, \"box\".\n  A function of R8 reads the setting at each call whose `table_style` is `NULL`, as where the call omits it."
            )
        );
        let theme = setting("theme").unwrap();
        assert_eq!(
            message(theme, None, 2).headline,
            "`theme` is R8's theme, from the built-in theme."
        );
        assert_eq!(
            message(theme, None, 1).headline,
            "`theme` is a theme of `r8theme()`, from the option `r8.theme`."
        );
        let threads = message(setting("n_threads").unwrap(), Some("4"), 1);
        assert_eq!(
            threads.headline,
            "`n_threads` is 4, from the built-in count."
        );
        assert!(threads.detail.unwrap().contains(
            "Sources, in order: the option `r8.n_threads`; the built-in count, the performance cores of a processor that also has efficiency cores, otherwise half the logical cores"
        ));
    }

    #[test]
    fn the_message_of_a_session_setting_states_who_sets_it_and_the_risk_of_its_value() {
        let s = setting("string_writes").unwrap();
        let api = message(s, Some("\"api\""), 2);
        assert_eq!(
            api.headline,
            "`string_writes` is \"api\", from the built-in form."
        );
        assert_eq!(
            api.detail.as_deref(),
            Some(
                "  Sources, in order: the option `r8.string_writes`; the environment variable `R8_STRING_WRITES`; the built-in form, \"api\".\n  A function of R8 reads the setting at each call that writes the strings of a new character vector, and the session alone sets it: no function takes it as an argument."
            )
        );
        let direct = message(s, Some("\"direct\""), 1);
        assert_eq!(
            direct.headline,
            "`string_writes` is \"direct\", from the environment variable `R8_STRING_WRITES`."
        );
        let detail = direct.detail.unwrap();
        assert!(detail.ends_with("\n  Direct stores leave the reference counts of the strings below their references, which `SET_STRING_ELT()` keeps. R8 stores strings directly on R 4.6 and earlier, the versions on which it checked the stores, and through `SET_STRING_ELT()` on a newer R. The startup message of `library(R8)` states the setting where it is `\"direct\"` at attach, and no call signals it."));
        let (major, minor) = R_CHECKED;
        assert!(detail.contains(&format!("on R {major}.{minor} and earlier")));
        assert_eq!(
            s.type_notation(&crate::problem::Neutral),
            "character {\"api\", \"direct\"}"
        );
    }

    #[test]
    fn direct_stores_hold_on_r_through_the_version_checked() {
        use StringWrites::{Api, Direct};
        assert_eq!(R_CHECKED, (4, 6));
        assert_eq!(Direct.on_r((4, 6)), Direct);
        assert_eq!(Direct.on_r((4, 2)), Direct);
        assert_eq!(Direct.on_r((4, 7)), Api);
        assert_eq!(Direct.on_r((5, 0)), Api);
        assert_eq!(Api.on_r((4, 6)), Api);
        for w in [Api, Direct] {
            assert_eq!(StringWrites::from_name(w.name()), Some(w));
        }
        assert_eq!(StringWrites::from_name("barrier"), None);
    }

    #[test]
    fn the_startup_line_states_direct_stores_and_their_risk() {
        use StringWrites::{Api, Direct};
        let s = setting("string_writes").unwrap();
        let source = s.r_sources[0].r_name(s);
        assert_eq!(Api.startup_line((4, 6), &source), None);
        assert_eq!(
            Direct.startup_line((4, 6), &source).unwrap(),
            "`string_writes` is \"direct\", from the option `r8.string_writes`: R8 stores the strings of new character vectors directly, without `SET_STRING_ELT()`, and their reference counts stay below their references."
        );
        assert_eq!(
            Direct
                .startup_line((4, 7), &s.r_sources[1].r_name(s))
                .unwrap(),
            "`string_writes` is \"direct\", from the environment variable `R8_STRING_WRITES`, and R 4.7 is newer than R 4.6, the newest version on which R8 checked direct stores: R8 writes the strings of new character vectors through `SET_STRING_ELT()`."
        );
    }
}
