//! The message of the keys that a join takes where the call does not give
//! `by`: the names that both tables share, in the order of `x`
//! ([`super::shared_names()`]). It names the keys, counts the rows of `x` that
//! match a row of `y`, and repeats the call with the keys stated. It is of the
//! severity `info` and the kind `default`, whose condition class is
//! `r8_default`:
//!
//! ```text
//! The join is by `patient_id`, the column that `x` and `y` share. [join_by_default]
//!   matched: 4 of 5 rows of `x`
//!   Suggestion: r8join(x, y = y, by = "patient_id") states the key
//! ```
//!
//! A column that both tables gain later changes the keys of the same call; the
//! message names the keys of each call, and the count of matched rows shows a
//! key that matches fewer rows than the user expects. A host raises it after
//! each such join, before the messages of the rules and the types, under the
//! throttle of its kind: a call of a function whose message the host's command
//! has printed is counted, and one message states the counted calls when the
//! command ends ([`repeated`]).
//!
//! spec: R8/joins#the-default-of-by

use super::Given;
use crate::diagnostic::call::call;
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::message::{group_digits, pluralize};
use crate::problem::{Syntax, and_list};

/// The keys that one join took, with the count of the rows of `x` that
/// match.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DefaultKeys {
    /// The qualified name of the function, `R8::join`.
    pub function: String,
    /// The arguments of the call, with the keys, which the suggested call
    /// repeats.
    pub given: Given,
    /// The keys, in the order of `x`.
    pub keys: Vec<String>,
    /// The rows of `x`.
    pub x_rows: u64,
    /// The rows of `x` that match a row of `y`.
    pub x_matched: u64,
}

impl DefaultKeys {
    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let names: Vec<String> = self.keys.iter().map(|k| s.name(k)).collect();
        let one = self.keys.len() == 1;
        let headline = format!(
            "The join is by {}, the {} that {} and {} share.",
            and_list(&names),
            if one { "column" } else { "columns" },
            s.name("x"),
            s.name("y")
        );
        let detail = format!(
            "  matched: {} of {} of {}",
            group_digits(self.x_matched),
            pluralize(self.x_rows, "row", "rows"),
            s.name("x")
        );
        Diagnostic {
            code: "join_by_default".to_string(),
            kind: Kind::Default,
            severity: Severity::Info,
            function: Some(self.function.clone()),
            headline,
            detail: Some(detail),
            expected: None,
            received: None,
            suggestions: vec![Suggestion::call(
                self.given.call(&[]),
                if one {
                    "states the key"
                } else {
                    "states the keys"
                },
            )],
            problems: Vec::new(),
            cause: None,
        }
    }
}

/// The message of the calls without `by` that a command counted, joins
/// (`join_by_default`) and pivots (`pivot_by_default`), each function with its
/// number of calls, in the order of their first call: `None` where it counted
/// none.
///
/// ```text
/// Keys taken by default in 3 further calls of `r8join()`. [by_default_repeated]
/// ```
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let total: u64 = calls.iter().map(|(_, n)| n).sum();
    let further = |n: u64| pluralize(n, "further call", "further calls");
    let function = |f: &str| format!("`{}`", s.call(&call(f, &[])));
    let (function_name, headline) = match calls {
        [] => return None,
        [(f, n)] => (
            Some(f.clone()),
            format!(
                "Keys taken by default in {} of {}.",
                further(*n),
                function(f)
            ),
        ),
        _ => (
            None,
            format!("Keys taken by default in {}.", further(total)),
        ),
    };
    Some(Diagnostic {
        code: "by_default_repeated".to_string(),
        kind: Kind::Default,
        severity: Severity::Info,
        function: function_name,
        headline,
        detail: None,
        expected: None,
        received: None,
        suggestions: Vec::new(),
        problems: Vec::new(),
        cause: None,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::r::RSyntax;
    use crate::table::join::How;

    fn keys(keys: &[&str], how: How) -> DefaultKeys {
        let keys: Vec<String> = keys.iter().map(|k| k.to_string()).collect();
        DefaultKeys {
            function: "R8::join".into(),
            given: Given {
                how,
                by: keys.clone().into(),
                by_y: None,
                shared: true,
            },
            keys,
            x_rows: 5,
            x_matched: 4,
        }
    }

    #[test]
    fn the_message_names_the_keys_and_the_rows_matched() {
        let d = keys(&["patient_id"], How::Left).record(&RSyntax);
        assert_eq!(d.code, "join_by_default");
        assert_eq!(d.kind.classes(d.severity), &["r8_default"]);
        assert_eq!(
            d.headline,
            "The join is by `patient_id`, the column that `x` and `y` share."
        );
        assert_eq!(d.detail.as_deref(), Some("  matched: 4 of 5 rows of `x`"));
        assert_eq!(
            d.suggestions[0].text(&RSyntax),
            "r8join(x, y = y, by = \"patient_id\") states the key"
        );
        let d = keys(&["patient_id", "day"], How::Inner).record(&RSyntax);
        assert_eq!(
            d.headline,
            "The join is by `patient_id` and `day`, the columns that `x` and `y` share."
        );
        let said = d.suggestions[0].text(&RSyntax);
        assert!(
            said.contains("by = c(\"patient_id\", \"day\")") && said.contains("how = \"inner\""),
            "{said}"
        );
    }

    #[test]
    fn counted_calls_are_one_message() {
        let d = repeated(&[("R8::join".into(), 3)], &RSyntax).unwrap();
        assert_eq!(d.code, "by_default_repeated");
        assert_eq!(
            d.headline,
            "Keys taken by default in 3 further calls of `r8join()`."
        );
        assert!(repeated(&[], &RSyntax).is_none());
    }
}
