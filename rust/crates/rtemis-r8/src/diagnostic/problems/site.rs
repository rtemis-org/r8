//! The suggestions of the site of a value's problems: an argument of one of
//! R8's functions or an option, whose facts the host reads where the value is
//! refused, and which the record states after the suggestions that the
//! problems decide ([`super::record()`]).
//!
//! spec: R8/cleanup#typed-messages

use crate::diagnostic::Suggestion;
use crate::diagnostic::call::{CallExpr, call, variable};
use crate::diagnostic::messages::named_argument;
use crate::problem::Syntax;
use crate::problem::action::HostAction;

/// A suggestion of the site of a value's problems, with the facts that its
/// words read, which the core words through the host's [`Syntax`].
/// spec: R8/cleanup#typed-messages
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SiteSuggestion {
    /// The option `r8.n_threads`, which sets the default threads of R8's
    /// functions, for a refused `n_threads`.
    ThreadsOption,
    /// The option `option` set to `value`, the first value that its type
    /// allows.
    OptionValue {
        /// The option's name, such as `r8.math`.
        option: String,
        /// The value, a string.
        value: String,
    },
    /// The option `option` unset, which takes its default.
    OptionDefault {
        /// The option's name.
        option: String,
    },
    /// The compression of a file written, given as a logical: `gzip` for
    /// `TRUE`, none for `FALSE`.
    Compression {
        /// Whether the logical given is `TRUE`.
        gzip: bool,
    },
    /// The replacement of a value's fields by their names, for field names
    /// given in another form.
    FieldsByName,
    /// The names of the columns of the table `of` at the positions `index`,
    /// for column names given as positions.
    ColumnNamesAt {
        /// The table's name in the call.
        of: String,
        /// The positions as the host writes them, `None` where they take
        /// more than 40 characters.
        index: Option<Box<str>>,
    },
    /// The parameter `parameter`, which names columns, given the names
    /// `names` of the columns at the positions it received.
    ColumnsByName {
        /// The parameter's name.
        parameter: String,
        /// The names of the columns, in the order of the positions.
        names: Vec<String>,
    },
    /// The call of R8's function `function` with a `calc()` in its list of
    /// entries and the key columns by name, for a `calc()` given to `by`.
    ByCalc {
        /// The function's qualified name, such as `R8::summarize`.
        function: String,
    },
    /// `to_raven()` with `rownames_to = column`, which keeps the row names
    /// in the column `column`, for row names that the rule `rownames_both`
    /// refuses.
    RownamesTo {
        /// The column of the row names.
        column: String,
    },
    /// A suggestion that a package of R8's runtime words, which begins with
    /// its action.
    Text(String),
}

impl SiteSuggestion {
    /// `SiteSuggestion -> Suggestion`: the suggestion in the syntax `s`: the
    /// call and its gloss, or the host's code and its gloss, or the action in
    /// words where the host has no code.
    pub fn suggestion(&self, s: &dyn Syntax) -> Suggestion {
        let options = |option: &str, value: CallExpr| call("options", &[(option, value)]);
        match self {
            SiteSuggestion::ThreadsOption => Suggestion::call(
                options("r8.n_threads", CallExpr::Integer(2)),
                "sets the default",
            ),
            SiteSuggestion::OptionValue { option, value } => Suggestion::call(
                options(option, CallExpr::Text(value.clone())),
                "sets the option",
            ),
            SiteSuggestion::OptionDefault { option } => {
                Suggestion::call(options(option, CallExpr::Null), "uses the default")
            }
            SiteSuggestion::Compression { gzip } => {
                let (value, gloss) = if *gzip {
                    ("gzip", "compresses the file")
                } else {
                    ("none", "writes the file without one")
                };
                let code = named_argument(s, "compression", &CallExpr::from(value));
                Suggestion::words(format!("{code} {gloss}"))
            }
            SiteSuggestion::FieldsByName => host_code(
                s,
                &HostAction::FieldsByName,
                "replaces fields by name",
                "replace fields by name",
            ),
            SiteSuggestion::ColumnNamesAt { of, index } => host_code(
                s,
                &HostAction::ColumnNamesAt {
                    of: of.clone(),
                    index: index.clone(),
                },
                "gives the names of the columns at these positions",
                "give the names of the columns at these positions",
            ),
            SiteSuggestion::ColumnsByName { parameter, names } => {
                let code = named_argument(s, parameter, &CallExpr::from(names.as_slice()));
                Suggestion::words(format!("{code} names the columns at these positions"))
            }
            SiteSuggestion::ByCalc { function } => Suggestion::call(
                call(
                    function,
                    &[
                        ("", variable("x")),
                        ("", call("calcs", &[("n", call("n", &[]))])),
                        ("by", CallExpr::from("ward")),
                    ],
                ),
                "gives the calc() in the list of entries and the key columns by name",
            ),
            SiteSuggestion::RownamesTo { column } => Suggestion::call(
                call(
                    "R8::to_raven",
                    &[
                        ("", variable("x")),
                        ("rownames_to", CallExpr::from(column.as_str())),
                    ],
                ),
                format!("keeps the row names in the column {}", s.name(column)),
            ),
            SiteSuggestion::Text(t) => Suggestion::words(t.clone()),
        }
    }

    /// `SiteSuggestion -> String`: the suggestion's line in the syntax `s`
    /// ([`Suggestion::text()`]).
    pub fn text(&self, s: &dyn Syntax) -> String {
        self.suggestion(s).text(s)
    }
}

/// The suggestion of the action `a`, whose code the host alone has: the
/// host's code followed by `gloss`, or `words` alone where the host has no
/// code.
fn host_code(s: &dyn Syntax, a: &HostAction, gloss: &str, words: &str) -> Suggestion {
    match s.action(a) {
        Some(code) => Suggestion::words(format!("{code} {gloss}")),
        None => Suggestion::words(words),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::{Neutral, RSyntax};

    /// Each suggestion's line in R, as R8's functions state it.
    #[test]
    fn each_suggestion_of_a_site_is_worded_in_r() {
        let cases = [
            (
                SiteSuggestion::ThreadsOption,
                "options(r8.n_threads = 2L) sets the default",
            ),
            (
                SiteSuggestion::OptionValue {
                    option: "r8.math".into(),
                    value: "platform".into(),
                },
                "options(r8.math = \"platform\") sets the option",
            ),
            (
                SiteSuggestion::OptionDefault {
                    option: "r8.n_threads".into(),
                },
                "options(r8.n_threads = NULL) uses the default",
            ),
            (
                SiteSuggestion::Compression { gzip: true },
                "compression = \"gzip\" compresses the file",
            ),
            (
                SiteSuggestion::Compression { gzip: false },
                "compression = \"none\" writes the file without one",
            ),
            (
                SiteSuggestion::FieldsByName,
                "x[c(\"a\", \"b\")] <- list(v, w) replaces fields by name",
            ),
            (
                SiteSuggestion::ColumnNamesAt {
                    of: "d".into(),
                    index: Some("1:2".into()),
                },
                "names(d)[1:2] gives the names of the columns at these positions",
            ),
            (
                SiteSuggestion::ColumnNamesAt {
                    of: "x".into(),
                    index: None,
                },
                "names(x)[i] gives the names of the columns at these positions",
            ),
            (
                SiteSuggestion::ColumnsByName {
                    parameter: "columns".into(),
                    names: vec!["a".into(), "b c".into()],
                },
                "columns = c(\"a\", \"b c\") names the columns at these positions",
            ),
            (
                SiteSuggestion::ByCalc {
                    function: "R8::summarize".into(),
                },
                "r8summarize(x, calcs(n = n()), by = \"ward\") gives the calc() in the list of entries and the key columns by name",
            ),
            (
                SiteSuggestion::RownamesTo {
                    column: "id".into(),
                },
                "r8to_raven(x, rownames_to = \"id\") keeps the row names in the column `id`",
            ),
            (SiteSuggestion::Text("set `n` to 1".into()), "set `n` to 1"),
        ];
        for (suggestion, line) in cases {
            assert_eq!(suggestion.text(&RSyntax), line, "{suggestion:?}");
        }
    }

    /// A host without code of an action states the action in words.
    #[test]
    fn a_host_without_the_code_states_the_action_in_words() {
        assert_eq!(
            SiteSuggestion::FieldsByName.text(&Neutral),
            "replace fields by name"
        );
        assert_eq!(
            SiteSuggestion::ColumnNamesAt {
                of: "x".into(),
                index: None
            }
            .text(&Neutral),
            "give the names of the columns at these positions"
        );
    }
}
