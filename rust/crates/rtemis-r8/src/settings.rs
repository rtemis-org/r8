//! R8's settings: the values that R8's functions take where an argument whose
//! default the function decides is `NULL`, such as `n_threads`.
//!
//! The list is fixed. Each setting has a key, the name of the argument whose
//! default it gives; the declared type of its value; and, for each host, its
//! sources in the order the host reads them, the last one always present: the
//! built-in value, or what the session shows. A host reads a setting from its
//! sources at each call that takes it, and the first source that holds a value
//! gives it ([`first`]). The core checks the value of a source against the
//! declared type ([`crate::arguments::field_type`]), and words the message of
//! the value, its source, and the order of the sources ([`message`]). R's
//! `r8setting(key = "n_threads")` returns the value that a call takes at that
//! moment, with that message.
//!
//! spec: R8/class-system#settings

use crate::diagnostic::{Diagnostic, Kind, Severity};

/// A place where a host reads a setting.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Source {
    /// The value of the running print of an R8 value or text, which a method
    /// that writes with the host's own output reads.
    RunningPrint,
    /// A session option of the host, such as R's `r8.n_threads`.
    Option(&'static str),
    /// An environment variable of the process, such as `R8_OUTPUT_TYPE`.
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
}

/// One of R8's settings.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Setting {
    /// The key, the name of the argument whose default the setting gives.
    pub key: &'static str,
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
}

/// The keys of R8's settings, in the order of [`SETTINGS`].
pub const KEYS: [&str; 5] = [
    "n_threads",
    "table_style",
    "html_style",
    "theme",
    "output_type",
];

/// R8's settings, in the order of [`KEYS`].
pub static SETTINGS: [Setting; 5] = [
    Setting {
        key: "n_threads",
        argument: Some("threads"),
        description: "The threads that the work of a function in Rust uses.",
        builtin: Some(Builtin::Threads),
        last: (
            "the built-in count",
            "half the logical cores, at least 1, at most 2 where the environment variable `_R_CHECK_LIMIT_CORES_` is set, and at most `OMP_THREAD_LIMIT`",
        ),
        r_sources: &[Source::Option("r8.n_threads"), Source::Builtin],
    },
    Setting {
        key: "table_style",
        argument: Some("table_style"),
        description: "The style of a printed table: \"box\", a box of light lines around the grid, or \"grid\", the grid without lines.",
        builtin: Some(Builtin::Text("box")),
        last: ("the built-in style", "\"box\""),
        r_sources: &[Source::Option("r8.table_style"), Source::Builtin],
    },
    Setting {
        key: "html_style",
        argument: Some("html_style"),
        description: "The style of HTML output: \"inline\", a `style` attribute on each span, or \"classes\", a class on each span for the stylesheet of `r8css()`.",
        builtin: Some(Builtin::Text("inline")),
        last: ("the built-in style", "\"inline\""),
        r_sources: &[Source::Option("r8.html_style"), Source::Builtin],
    },
    Setting {
        key: "theme",
        argument: None,
        description: "The styles of the roles of text, a theme of `r8theme()`.",
        builtin: Some(Builtin::Theme),
        last: ("the built-in theme", "R8's theme, `r8theme()`"),
        r_sources: &[
            Source::RunningPrint,
            Source::Option("r8.theme"),
            Source::Builtin,
        ],
    },
    Setting {
        key: "output_type",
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
    pub fn type_notation(&self) -> String {
        self.argument
            .and_then(crate::arguments::field_type)
            .map_or_else(
                || "theme of `r8theme()`".to_string(),
                |t| crate::ir::notation::notation(&t),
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

/// The built-in count of threads: half the logical cores, at least 1; at most
/// 2 where the environment variable `_R_CHECK_LIMIT_CORES_` is set to a value
/// other than `false`, as R CMD check sets it for a package's checks; and at
/// most `OMP_THREAD_LIMIT`, where it is a whole number of at least 1. The
/// cores are read once in a process, since the query is a system call.
pub fn builtin_threads() -> usize {
    static CORES: std::sync::OnceLock<usize> = std::sync::OnceLock::new();
    let cores = *CORES.get_or_init(|| std::thread::available_parallelism().map_or(1, |n| n.get()));
    let mut n = (cores / 2).max(1);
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

/// The message of the value of `setting` that a call takes at that moment, from
/// R's source at the position `source`: the value ([`Setting::value_text`]),
/// its source, R's sources in order, and the calls that read the setting. Its
/// code is `setting_value`, and its class `r8_setting`.
///
/// ```text
/// `table_style` is "grid", from the option `r8.table_style`. [setting_value]
///   Sources, in order: the option `r8.table_style`; the built-in style, "box".
///   A function of R8 reads the setting at each call whose `table_style` is `NULL`, as where the call omits it.
/// ```
pub fn message(setting: &Setting, value: Option<&str>, source: usize) -> Diagnostic {
    let from = setting
        .r_sources
        .get(source)
        .map_or_else(String::new, |s| s.r_name(setting));
    Diagnostic {
        code: "setting_value".to_string(),
        kind: Kind::Setting,
        severity: Severity::Info,
        function: Some("R8::r8setting".to_string()),
        headline: format!(
            "`{}` is {}, from {from}.",
            setting.key,
            setting.value_text(value, source)
        ),
        detail: Some(format!(
            "  Sources, in order: {}.\n  A function of R8 reads the setting at each call whose `{}` is `NULL`, as where the call omits it.",
            setting.r_rule(),
            setting.key
        )),
        expected: None,
        received: None,
        suggestions: Vec::new(),
        problems: Vec::new(),
        cause: None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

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
            setting("n_threads").unwrap().type_notation(),
            "integer [1, Inf), whole doubles admitted"
        );
        assert_eq!(
            setting("theme").unwrap().type_notation(),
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
            "Sources, in order: the option `r8.n_threads`; the built-in count, half the logical cores"
        ));
    }
}
