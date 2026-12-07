//! The message of the rules that a join's result keeps and leaves: the rules
//! of each table whose rows the result holds whole are kept, and the others
//! are left. The message is of the severity `info` and the kind `rules`, whose
//! condition class `r8_rules` it shares with the message of the rules that a
//! select leaves ([`super::rules_dropped`]):
//!
//! ```text
//! The join keeps 2 rules and leaves 1. [join_rules]
//!   kept: rule `PRESSURES` of `x` and rule 2 of `x`
//!   left: rule `ADULT` of `y`
//!   Suggestion: r8rules() lists the result's rules
//!   Suggestion: r8set_rules() sets the result's rules, checked on every row
//! ```
//!
//! A host raises it after each join of tables that carry rules, one that
//! leaves no rule included, under the throttle of the messages of rules: a call of a
//! function whose message the host's command has printed is counted, and one
//! message states the counted calls when the command ends ([`repeated`]).
//!
//! spec: R8/joins#rules

use super::call::call;
use super::{Diagnostic, Kind, Severity, Suggestion};
use crate::message::pluralize;
use crate::problem::{Syntax, and_list};

/// A rule of one of the tables of a join.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct JoinRule {
    /// The table, `x` or `y`.
    pub table: String,
    /// The rule's ID.
    pub id: Option<String>,
    /// The rule's position among the table's rules, from 1.
    pub position: usize,
}

impl JoinRule {
    /// The rule as a message names it: `` rule `PRESSURES` of `x` `` or
    /// `` rule 2 of `y` ``.
    fn label(&self, s: &dyn Syntax) -> String {
        let table = s.name(&self.table);
        match &self.id {
            Some(id) => format!("rule {} of {table}", s.name(id)),
            None => format!("rule {} of {table}", self.position),
        }
    }
}

/// The rules of the two tables of one join: those that the result keeps and
/// those that it leaves, each in the order of its table's rules, `x`'s first.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct JoinRules {
    /// The qualified name of the function, `R8::join`.
    pub function: String,
    /// The rules that the result keeps.
    pub kept: Vec<JoinRule>,
    /// The rules that the result leaves.
    pub left: Vec<JoinRule>,
}

impl JoinRules {
    /// Whether neither table carries a rule.
    pub fn is_empty(&self) -> bool {
        self.kept.is_empty() && self.left.is_empty()
    }

    /// The message, `None` where neither table carries a rule.
    pub fn record(&self, s: &dyn Syntax) -> Option<Diagnostic> {
        if self.is_empty() {
            return None;
        }
        let count = |n: usize| match n {
            0 => "no rule".to_string(),
            n => pluralize(n as u64, "rule", "rules"),
        };
        let headline = match self.left.len() {
            0 => format!("The join keeps {}.", count(self.kept.len())),
            n => format!(
                "The join keeps {} and leaves {}.",
                count(self.kept.len()),
                if self.kept.is_empty() {
                    count(n)
                } else {
                    n.to_string()
                }
            ),
        };
        let line = |label: &str, rules: &[JoinRule]| {
            (!rules.is_empty()).then(|| {
                let names: Vec<String> = rules.iter().map(|r| r.label(s)).collect();
                format!("  {label}: {}", and_list(&names))
            })
        };
        let detail: Vec<String> = [line("kept", &self.kept), line("left", &self.left)]
            .into_iter()
            .flatten()
            .collect();
        Some(Diagnostic {
            code: "join_rules".to_string(),
            kind: Kind::Rules,
            severity: Severity::Info,
            function: Some(self.function.clone()),
            headline,
            detail: Some(detail.join("\n")),
            expected: None,
            received: None,
            suggestions: vec![
                Suggestion::call(call("R8::rules", &[]), "lists the result's rules"),
                Suggestion::call(
                    call("R8::set_rules", &[]),
                    "sets the result's rules, checked on every row",
                ),
            ],
            problems: Vec::new(),
            cause: None,
        })
    }
}

/// The message of the joins that a command counted, each function with its
/// number of calls, in the order of their first call: `None` where it counted
/// none.
///
/// ```text
/// Rules kept and left in 999 further calls of `r8join()`. [join_rules_repeated]
/// ```
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let total: u64 = calls.iter().map(|(_, n)| n).sum();
    let further = |n: u64| pluralize(n, "further call", "further calls");
    let function = |f: &str| format!("`{}`", s.call(&super::call::call(f, &[])));
    let (function_name, headline) = match calls {
        [] => return None,
        [(f, n)] => (
            Some(f.clone()),
            format!("Rules kept and left in {} of {}.", further(*n), function(f)),
        ),
        _ => (None, format!("Rules kept and left in {}.", further(total))),
    };
    Some(Diagnostic {
        code: "join_rules_repeated".to_string(),
        kind: Kind::Rules,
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

    fn rule(table: &str, id: Option<&str>, position: usize) -> JoinRule {
        JoinRule {
            table: table.into(),
            id: id.map(str::to_string),
            position,
        }
    }

    #[test]
    fn kept_and_left_rules_have_a_line_each() {
        let r = JoinRules {
            function: "R8::join".into(),
            kept: vec![rule("x", Some("PRESSURES"), 1), rule("x", None, 2)],
            left: vec![rule("y", Some("ADULT"), 1)],
        };
        let d = r.record(&RSyntax).unwrap();
        assert_eq!(d.code, "join_rules");
        assert_eq!(d.kind.classes(d.severity), &["r8_rules"]);
        assert_eq!(d.headline, "The join keeps 2 rules and leaves 1.");
        assert_eq!(
            d.detail.as_deref(),
            Some("  kept: rule `PRESSURES` of `x` and rule 2 of `x`\n  left: rule `ADULT` of `y`")
        );
        assert_eq!(d.suggestions.len(), 2);
    }

    #[test]
    fn a_join_that_keeps_none_or_leaves_none_says_so() {
        let none_kept = JoinRules {
            function: "R8::join".into(),
            kept: Vec::new(),
            left: vec![rule("x", None, 1), rule("y", None, 1)],
        };
        assert_eq!(
            none_kept.record(&RSyntax).unwrap().headline,
            "The join keeps no rule and leaves 2 rules."
        );
        let all_kept = JoinRules {
            function: "R8::join".into(),
            kept: vec![rule("x", None, 1)],
            left: Vec::new(),
        };
        assert_eq!(
            all_kept.record(&RSyntax).unwrap().headline,
            "The join keeps 1 rule."
        );
        let empty = JoinRules {
            function: "R8::join".into(),
            kept: Vec::new(),
            left: Vec::new(),
        };
        assert!(empty.record(&RSyntax).is_none());
    }

    #[test]
    fn counted_calls_are_one_message() {
        let d = repeated(&[("R8::join".into(), 3)], &RSyntax).unwrap();
        assert_eq!(d.code, "join_rules_repeated");
        assert_eq!(
            d.headline,
            "Rules kept and left in 3 further calls of `r8join()`."
        );
        assert!(repeated(&[], &RSyntax).is_none());
    }
}
