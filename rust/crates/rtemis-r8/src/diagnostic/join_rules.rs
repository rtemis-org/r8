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
//!   Suggestion: r8to_raven(x, rules = ) sets the result's rules, checked on every row
//! ```
//!
//! A rule of `y` whose ID another rule of the result has takes another ID, and
//! a rule of `y` that `x` holds too is held once
//! ([`crate::metadata::merge_rules`]):
//!
//! ```text
//! The join keeps 3 rules. [join_rules]
//!   kept: rule `ID` of `x`, rule `BP` of `x`, and rule `BP` of `y` as `BP_2`
//!   held once: rule `ID` of `y`, equal to rule `ID` of `x`
//! ```
//!
//! A host raises it after each join of tables that carry rules, one that
//! leaves no rule included, under the throttle of the messages of rules: a call of a
//! function whose message the host's command has printed is counted, and one
//! message states the counted calls when the command ends ([`repeated`]). A semi
//! and an anti join raise none, as a filter raises none: their result holds rows of
//! `x` with the type and the rules of `x` unchanged, and no column of `y`
//! ([`JoinRules::for_message()`]).
//!
//! spec: R8/joins#rules

use super::call::{call, hole, reference};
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
    /// The rule's position among the table's rules, from 0.
    pub position: usize,
    /// The rule's ID in the result, where it is another than `id`.
    pub id_to: Option<String>,
}

impl JoinRule {
    /// The rule as a message names it: `` rule `PRESSURES` of `x` `` or
    /// `` rule 2 of `y` ``.
    fn name(&self, s: &dyn Syntax) -> String {
        let table = s.name(&self.table);
        match &self.id {
            Some(id) => format!("rule {} of {table}", s.name(id)),
            None => format!(
                "rule {} of {table}",
                crate::problem::Position(self.position as u64).text(s)
            ),
        }
    }

    /// The rule's name, with its ID in the result where it is another:
    /// `` rule `BP` of `y` as `BP_2` ``.
    fn label(&self, s: &dyn Syntax) -> String {
        match &self.id_to {
            Some(to) => format!("{} as {}", self.name(s), s.name(to)),
            None => self.name(s),
        }
    }
}

/// A rule of `y` that the result holds as a rule of `x`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EqualRule {
    /// The rule of `y`.
    pub rule: JoinRule,
    /// The rule of `x`.
    pub of: JoinRule,
    /// Whether the rule of `y` has another description, which the result
    /// leaves.
    pub other_description: bool,
}

impl EqualRule {
    /// The two rules as a message names them: `` rule `ID` of `y`, equal to
    /// rule `ID` of `x` ``.
    fn label(&self, s: &dyn Syntax) -> String {
        let end = if self.other_description {
            " but for its description"
        } else {
            ""
        };
        format!("{}, equal to {}{end}", self.rule.name(s), self.of.name(s))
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
    /// The rules of `y` that the result holds as rules of `x`.
    pub equal: Vec<EqualRule>,
    /// The rules that the result leaves.
    pub left: Vec<JoinRule>,
}

impl JoinRules {
    /// The rules that the message of a join of the kind `how` names: `None`
    /// for a semi and an anti join, whose result holds rows of `x` with the
    /// type and the rules of `x` unchanged and no column of `y`, so that every
    /// host raises no message of rules for them; `self` for every other join.
    /// The dry run of such a join lists the rules of both tables, those of `x`
    /// kept and those of `y` not kept. spec: R8/joins#rules
    pub fn for_message(&self, how: crate::table::join::How) -> Option<&JoinRules> {
        (!how.filters()).then_some(self)
    }

    /// Whether neither table carries a rule.
    pub fn is_empty(&self) -> bool {
        self.kept.is_empty() && self.equal.is_empty() && self.left.is_empty()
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
        // Each pair holds a comma, so the pairs are set apart by semicolons.
        let equal: Vec<String> = self.equal.iter().map(|e| e.label(s)).collect();
        let equal = (!equal.is_empty()).then(|| format!("  held once: {}", equal.join("; ")));
        let detail: Vec<String> = [line("kept", &self.kept), equal, line("left", &self.left)]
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
                    call(
                        "R8::to_raven",
                        &[("x", reference("x")), ("rules", hole("the rules"))],
                    ),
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
            id_to: None,
        }
    }

    /// A semi and an anti join raise no message of rules; every other join
    /// raises the message of its rules.
    #[test]
    fn a_filtering_join_raises_no_message_of_rules() {
        use crate::table::join::How;
        let r = JoinRules {
            function: "R8::join".into(),
            kept: vec![rule("x", Some("A"), 0)],
            equal: Vec::new(),
            left: vec![rule("y", Some("B"), 0)],
        };
        for how in [How::Semi, How::Anti] {
            assert!(r.for_message(how).is_none(), "{how:?}");
        }
        for how in [How::Left, How::Inner, How::Right, How::Full] {
            assert_eq!(r.for_message(how), Some(&r), "{how:?}");
        }
    }

    #[test]
    fn kept_and_left_rules_have_a_line_each() {
        let r = JoinRules {
            function: "R8::join".into(),
            kept: vec![rule("x", Some("PRESSURES"), 0), rule("x", None, 1)],
            equal: Vec::new(),
            left: vec![rule("y", Some("ADULT"), 0)],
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
            equal: Vec::new(),
            left: vec![rule("x", None, 0), rule("y", None, 0)],
        };
        assert_eq!(
            none_kept.record(&RSyntax).unwrap().headline,
            "The join keeps no rule and leaves 2 rules."
        );
        let all_kept = JoinRules {
            function: "R8::join".into(),
            kept: vec![rule("x", None, 0)],
            equal: Vec::new(),
            left: Vec::new(),
        };
        assert_eq!(
            all_kept.record(&RSyntax).unwrap().headline,
            "The join keeps 1 rule."
        );
        let empty = JoinRules {
            function: "R8::join".into(),
            kept: Vec::new(),
            equal: Vec::new(),
            left: Vec::new(),
        };
        assert!(empty.record(&RSyntax).is_none());
    }

    #[test]
    fn a_rule_of_another_id_and_a_rule_held_once_are_named() {
        let r = JoinRules {
            function: "R8::join".into(),
            kept: vec![
                rule("x", Some("ID"), 0),
                rule("x", Some("BP"), 1),
                JoinRule {
                    id_to: Some("BP_2".into()),
                    ..rule("y", Some("BP"), 1)
                },
            ],
            equal: vec![
                EqualRule {
                    rule: rule("y", Some("ID"), 0),
                    of: rule("x", Some("ID"), 0),
                    other_description: false,
                },
                EqualRule {
                    rule: rule("y", None, 2),
                    of: rule("x", None, 2),
                    other_description: true,
                },
            ],
            left: Vec::new(),
        };
        let d = r.record(&RSyntax).unwrap();
        assert_eq!(d.headline, "The join keeps 3 rules.");
        assert_eq!(
            d.detail.as_deref(),
            Some(
                "  kept: rule `ID` of `x`, rule `BP` of `x`, and rule `BP` of `y` as `BP_2`\n  \
                 held once: rule `ID` of `y`, equal to rule `ID` of `x`; rule 3 of `y`, equal to \
                 rule 3 of `x` but for its description"
            )
        );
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
