//! The message of the calls of typed functions whose body is in the host's
//! language, which an expression of a table function made: R8's Rust calls
//! the host once for each group of each column that calls the function, and
//! the body runs on the host's one thread. The message is of the severity
//! `info` and the kind `cost`, whose condition class `r8_cost` every message
//! of a cost that a call meets shares:
//!
//! ```text
//! `global::cv()` ran in R, on one thread: 24 calls, over 12 groups and 2 columns. [calls_in_host]
//!   Suggestion: use a word of the dialect, or a typed function whose body is in Rust, which R8 calls without R
//! ```
//!
//! A message of several functions gives each a line. A host raises the
//! message once the call's work is done, under the throttle of the messages of
//! conversion: a call whose table function's message the host's command has
//! printed is counted, and one message states the counted calls when the
//! command ends ([`repeated`]).
//!
//! spec: R8/raven#summaries

use super::{Diagnostic, Kind, Severity, Suggestion};
use crate::message::pluralize;
use crate::problem::Syntax;

/// The calls of one typed function whose body is in the host's language.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HostBody {
    /// The typed function's qualified name, such as `global::cv`.
    pub function: String,
    /// The calls made.
    pub calls: u64,
    /// The groups of the rows, each a call for each column.
    pub groups: u64,
    /// The computed columns whose expression calls the function.
    pub columns: u64,
}

impl HostBody {
    /// The sizes of the calls: `24 calls, over 12 groups and 2 columns`.
    fn sizes(&self) -> String {
        format!(
            "{}, over {} and {}",
            pluralize(self.calls, "call", "calls"),
            pluralize(self.groups, "group", "groups"),
            pluralize(self.columns, "column", "columns")
        )
    }
}

/// The typed functions whose body is in the host's language that one call of
/// a table function called.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HostCalls {
    /// The qualified name of the table function, such as `R8::summarize`.
    pub function: String,
    /// The language of the host, such as `R`.
    pub host: String,
    /// The typed functions, in the order of their first call.
    pub bodies: Vec<HostBody>,
}

impl HostCalls {
    /// Whether the call made no call of a body in the host's language.
    pub fn is_empty(&self) -> bool {
        self.bodies.is_empty()
    }

    /// The message, `None` where the call made no call of a body in the
    /// host's language.
    pub fn record(&self, _s: &dyn Syntax) -> Option<Diagnostic> {
        let (headline, detail) = match self.bodies.as_slice() {
            [] => return None,
            [b] => (
                format!(
                    "`{}()` ran in {}, on one thread: {}.",
                    b.function,
                    self.host,
                    b.sizes()
                ),
                None,
            ),
            bodies => (
                format!(
                    "{} typed functions ran in {}, on one thread:",
                    bodies.len(),
                    self.host
                ),
                Some(
                    bodies
                        .iter()
                        .map(|b| format!("  `{}()`: {}", b.function, b.sizes()))
                        .collect::<Vec<_>>()
                        .join("\n"),
                ),
            ),
        };
        let mut d = message(
            "calls_in_host",
            Some(self.function.clone()),
            headline,
            detail,
        );
        d.suggestions = vec![Suggestion::words(format!(
            "use a word of the dialect, or a typed function whose body is in Rust, which R8 calls without {}",
            self.host
        ))];
        Some(d)
    }
}

/// The message of the calls that a command counted, each table function with
/// its number of calls, in the order of their first call: `None` where it
/// counted none.
///
/// ```text
/// Typed functions ran in R in 999 further calls of `r8summarize()`. [calls_in_host_repeated]
/// ```
pub fn repeated(calls: &[(String, u64)], host: &str, s: &dyn Syntax) -> Option<Diagnostic> {
    let total: u64 = calls.iter().map(|(_, n)| n).sum();
    let further = |n: u64| pluralize(n, "further call", "further calls");
    let function = |f: &str| format!("`{}`", s.call(&super::call::call(f, &[])));
    match calls {
        [] => None,
        [(f, n)] => Some(message(
            "calls_in_host_repeated",
            Some(f.clone()),
            format!(
                "Typed functions ran in {host} in {} of {}.",
                further(*n),
                function(f)
            ),
            None,
        )),
        _ => Some(message(
            "calls_in_host_repeated",
            None,
            format!("Typed functions ran in {host} in {}.", further(total)),
            Some(
                calls
                    .iter()
                    .map(|(f, n)| format!("  {}: {}", function(f), further(*n)))
                    .collect::<Vec<_>>()
                    .join("\n"),
            ),
        )),
    }
}

/// The message of the code `code`, of the severity `info` and the kind
/// `cost`.
fn message(
    code: &str,
    function: Option<String>,
    headline: String,
    detail: Option<String>,
) -> Diagnostic {
    Diagnostic {
        code: code.to_string(),
        kind: Kind::Cost,
        severity: Severity::Info,
        function,
        headline,
        detail,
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
    use crate::problem::r::RSyntax;

    fn body(function: &str, calls: u64, groups: u64, columns: u64) -> HostBody {
        HostBody {
            function: function.into(),
            calls,
            groups,
            columns,
        }
    }

    #[test]
    fn one_function_is_named_in_the_headline() {
        let c = HostCalls {
            function: "R8::summarize".into(),
            host: "R".into(),
            bodies: vec![body("global::cv", 24, 12, 2)],
        };
        let d = c.record(&RSyntax).unwrap();
        assert_eq!(d.code, "calls_in_host");
        assert_eq!(d.kind.classes(d.severity), &["r8_cost"]);
        assert_eq!(d.function.as_deref(), Some("R8::summarize"));
        assert_eq!(
            d.render(&RSyntax),
            "`global::cv()` ran in R, on one thread: 24 calls, over 12 groups and 2 columns. [calls_in_host]\n  \
             Suggestion: use a word of the dialect, or a typed function whose body is in Rust, which R8 calls without R"
        );
    }

    #[test]
    fn several_functions_have_a_line_each() {
        let c = HostCalls {
            function: "R8::set".into(),
            host: "R".into(),
            bodies: vec![
                body("global::cv", 1, 1, 1),
                body("demo::top", 2_000, 1_000, 2),
            ],
        };
        let d = c.record(&RSyntax).unwrap();
        assert_eq!(d.headline, "2 typed functions ran in R, on one thread:");
        assert_eq!(
            d.detail.as_deref(),
            Some(
                "  `global::cv()`: 1 call, over 1 group and 1 column\n  \
                 `demo::top()`: 2,000 calls, over 1,000 groups and 2 columns"
            )
        );
        assert!(
            HostCalls {
                bodies: Vec::new(),
                ..c
            }
            .record(&RSyntax)
            .is_none()
        );
    }

    #[test]
    fn the_counted_calls_end_the_command() {
        assert_eq!(repeated(&[], "R", &RSyntax), None);
        let d = repeated(&[("R8::summarize".into(), 999)], "R", &RSyntax).unwrap();
        assert_eq!(d.code, "calls_in_host_repeated");
        assert_eq!(
            d.headline,
            "Typed functions ran in R in 999 further calls of `r8summarize()`."
        );
        let d = repeated(
            &[("R8::summarize".into(), 1), ("R8::set".into(), 3)],
            "R",
            &RSyntax,
        )
        .unwrap();
        assert_eq!(d.headline, "Typed functions ran in R in 4 further calls.");
        assert_eq!(
            d.detail.as_deref(),
            Some("  `r8summarize()`: 1 further call\n  `r8set()`: 3 further calls")
        );
    }
}
