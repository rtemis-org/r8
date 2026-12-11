//! The message of the rules that an operation's result leaves: the rules of a
//! table that read a column that the result lacks, such as one that a select,
//! a drop, or an index of columns does not keep. The message is of the severity `info` and the kind `rules`,
//! whose condition class `r8_rules` every message of the rules of an
//! operation's result shares:
//!
//! ```text
//! Rule `PRESSURES` dropped: it reads column `dbp`, which the result lacks. [rules_dropped]
//! ```
//!
//! A message of several rules gives each a line, with the columns that it
//! reads and the result lacks:
//!
//! ```text
//! 2 rules dropped: each reads a column that the result lacks. [rules_dropped]
//!   rule `PRESSURES`: `dbp`
//!   rule 2: `age` and `sex`
//! ```
//!
//! A rule of the type that reads an optional column that the table lacks
//! leaves a raven made from the table ([`Lacking::Table`]), whether by a
//! conversion, a selection, or a rename:
//!
//! ```text
//! Rule `LEAN` dropped: it reads column `height`, which the table lacks. [rules_dropped]
//! ```
//!
//! A message of several rules of which some read a column that the call
//! removed names the result in its headline, and marks each line of a rule
//! whose columns the table lacked:
//!
//! ```text
//! 2 rules dropped: each reads a column that the result lacks. [rules_dropped]
//!   rule `PRESSURES`: `dbp`
//!   rule `LEAN`: `height`, which the table lacks
//! ```
//!
//! A host raises the message once the call's work is done, under the
//! throttle of the messages of conversion: a call whose function's message
//! the host's command has printed is counted, and one message states the
//! counted calls when the command ends ([`repeated`]).
//!
//! spec: R8/class-system#a-tables-own-rules

use super::{Diagnostic, Kind, Severity};
use crate::ir::RuleDef;
use crate::message::pluralize;
use crate::problem::{Syntax, and_list};

/// A rule that an operation's result leaves.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DroppedRule {
    /// The rule's ID.
    pub id: Option<String>,
    /// The rule's position among the table's rules, from 0.
    pub position: usize,
    /// The columns that the rule reads and the table of `lacking` lacks.
    pub columns: Vec<String>,
    /// The table that lacks the columns.
    pub lacking: Lacking,
}

impl DroppedRule {
    /// The rule as a message names it: `` rule `PRESSURES` `` or `rule 2`.
    fn label(&self, s: &dyn Syntax) -> String {
        match &self.id {
            Some(id) => format!("rule {}", s.name(id)),
            None => format!(
                "rule {}",
                crate::problem::Position(self.position as u64).text(s)
            ),
        }
    }
}

/// The table that lacks the columns that the rules of a message read.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Lacking {
    /// The result of the call, which keeps only some columns of its table.
    Result,
    /// The table of the call: a rule of its type reads an optional column that
    /// the table lacks. The result may give that name to another column.
    Table,
}

impl Lacking {
    /// The table as a message names it.
    fn noun(self) -> &'static str {
        match self {
            Lacking::Result => "the result",
            Lacking::Table => "the table",
        }
    }
}

/// The rules that one call's result leaves, with the function of the call.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RulesDropped {
    /// The qualified name of the function, such as `R8::select`, or the
    /// host's name of an operation of its own, such as `` `[` ``.
    pub function: String,
    /// The rules, in their order among the table's rules.
    pub rules: Vec<DroppedRule>,
}

impl RulesDropped {
    /// The rules of `rules` that `dropped` names by their position from 0,
    /// each with the columns that it reads and the table `lacking` lacks, as
    /// [`crate::metadata::TableMetadata::split_rules`] gives them.
    pub fn of(
        function: impl Into<String>,
        rules: &[RuleDef],
        dropped: Vec<(usize, Vec<String>)>,
        lacking: Lacking,
    ) -> RulesDropped {
        RulesDropped::by(function, rules, dropped, |_| lacking)
    }

    /// The rules of `rules` that a selection's result leaves, as
    /// [`RulesDropped::of`] gives them, each of [`Lacking::Result`] where the
    /// selection removed a column that it reads, a column that `input` holds,
    /// and otherwise of [`Lacking::Table`].
    pub fn of_selection(
        function: impl Into<String>,
        rules: &[RuleDef],
        dropped: Vec<(usize, Vec<String>)>,
        input: &dyn Fn(&str) -> bool,
    ) -> RulesDropped {
        RulesDropped::by(function, rules, dropped, |columns| {
            if columns.iter().any(|c| input(c)) {
                Lacking::Result
            } else {
                Lacking::Table
            }
        })
    }

    /// The rules of `rules` that `dropped` names, each with the table that
    /// `lacking` gives for its columns.
    fn by(
        function: impl Into<String>,
        rules: &[RuleDef],
        dropped: Vec<(usize, Vec<String>)>,
        lacking: impl Fn(&[String]) -> Lacking,
    ) -> RulesDropped {
        RulesDropped {
            function: function.into(),
            rules: dropped
                .into_iter()
                .map(|(at, columns)| DroppedRule {
                    id: rules
                        .get(at)
                        .and_then(|r| r.id.as_ref())
                        .map(|n| n.as_str().to_string()),
                    position: at,
                    lacking: lacking(&columns),
                    columns,
                })
                .collect(),
        }
    }

    /// Whether the call's result leaves no rule.
    pub fn is_empty(&self) -> bool {
        self.rules.is_empty()
    }

    /// The message, `None` where the result leaves no rule.
    pub fn record(&self, s: &dyn Syntax) -> Option<Diagnostic> {
        let columns = |r: &DroppedRule| -> String {
            and_list(&r.columns.iter().map(|c| s.name(c)).collect::<Vec<_>>())
        };
        // The result lacks every column that a rule of the message reads; the
        // table, only those of a rule of `Lacking::Table`.
        let all_table = self.rules.iter().all(|r| r.lacking == Lacking::Table);
        let table = if all_table {
            Lacking::Table.noun()
        } else {
            Lacking::Result.noun()
        };
        let (headline, detail) = match self.rules.as_slice() {
            [] => return None,
            [r] => {
                let noun = if r.columns.len() == 1 {
                    "column"
                } else {
                    "columns"
                };
                let label = r.label(s);
                let mut chars = label.chars();
                let label = chars
                    .next()
                    .map(|c| c.to_uppercase().chain(chars).collect::<String>())
                    .unwrap_or_default();
                (
                    format!(
                        "{label} dropped: it reads {noun} {}, which {} lacks.",
                        columns(r),
                        r.lacking.noun()
                    ),
                    None,
                )
            }
            rules => (
                format!(
                    "{} rules dropped: each reads a column that {table} lacks.",
                    rules.len()
                ),
                Some(
                    rules
                        .iter()
                        .map(|r| {
                            let mark = if !all_table && r.lacking == Lacking::Table {
                                ", which the table lacks"
                            } else {
                                ""
                            };
                            format!("  {}: {}{mark}", r.label(s), columns(r))
                        })
                        .collect::<Vec<_>>()
                        .join("\n"),
                ),
            ),
        };
        Some(message(
            "rules_dropped",
            Some(self.function.clone()),
            headline,
            detail,
        ))
    }
}

/// The message of the calls that a command counted, each function with its
/// number of calls, in the order of their first call: `None` where it counted
/// none.
///
/// ```text
/// Rules dropped in 999 further calls of `r8select()`. [rules_dropped_repeated]
/// ```
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let total: u64 = calls.iter().map(|(_, n)| n).sum();
    let further = |n: u64| pluralize(n, "further call", "further calls");
    // A function as its call without arguments, `r8select()`; an operator,
    // such as `[`, by its name.
    let function = |f: &str| {
        let short = super::call::short_name(f);
        if short
            .chars()
            .all(|c| c.is_alphanumeric() || c == '_' || c == '.')
        {
            format!("`{}`", s.call(&super::call::call(f, &[])))
        } else {
            format!("`{short}`")
        }
    };
    match calls {
        [] => None,
        [(f, n)] => Some(message(
            "rules_dropped_repeated",
            Some(f.clone()),
            format!("Rules dropped in {} of {}.", further(*n), function(f)),
            None,
        )),
        _ => Some(message(
            "rules_dropped_repeated",
            None,
            format!("Rules dropped in {}.", further(total)),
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
/// `rules`.
fn message(
    code: &str,
    function: Option<String>,
    headline: String,
    detail: Option<String>,
) -> Diagnostic {
    Diagnostic {
        code: code.to_string(),
        kind: Kind::Rules,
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

    fn dropped(id: Option<&str>, position: usize, columns: &[&str]) -> DroppedRule {
        DroppedRule {
            id: id.map(str::to_string),
            position,
            columns: columns.iter().map(|c| c.to_string()).collect(),
            lacking: Lacking::Result,
        }
    }

    fn lacked(id: Option<&str>, position: usize, columns: &[&str]) -> DroppedRule {
        DroppedRule {
            lacking: Lacking::Table,
            ..dropped(id, position, columns)
        }
    }

    #[test]
    fn one_rule_is_named_in_the_headline() {
        let r = RulesDropped {
            function: "R8::select".into(),
            rules: vec![dropped(Some("PRESSURES"), 0, &["dbp"])],
        };
        let d = r.record(&RSyntax).unwrap();
        assert_eq!(d.code, "rules_dropped");
        assert_eq!(d.kind.classes(d.severity), &["r8_rules"]);
        assert_eq!(
            d.headline,
            "Rule `PRESSURES` dropped: it reads column `dbp`, which the result lacks."
        );
        assert_eq!(d.detail, None);
        assert_eq!(d.function.as_deref(), Some("R8::select"));
    }

    #[test]
    fn several_rules_have_a_line_each() {
        let r = RulesDropped {
            function: "R8::drop".into(),
            rules: vec![
                dropped(Some("PRESSURES"), 0, &["dbp"]),
                dropped(None, 1, &["age", "sex"]),
            ],
        };
        let d = r.record(&RSyntax).unwrap();
        assert_eq!(
            d.headline,
            "2 rules dropped: each reads a column that the result lacks."
        );
        assert_eq!(
            d.detail.as_deref(),
            Some("  rule `PRESSURES`: `dbp`\n  rule 2: `age` and `sex`")
        );
    }

    #[test]
    fn a_rule_without_an_id_is_named_by_its_position() {
        let r = RulesDropped {
            function: "R8::select".into(),
            rules: vec![dropped(None, 2, &["a", "b"])],
        };
        assert_eq!(
            r.record(&RSyntax).unwrap().headline,
            "Rule 3 dropped: it reads columns `a` and `b`, which the result lacks."
        );
        assert!(
            RulesDropped {
                function: "R8::select".into(),
                rules: Vec::new(),
            }
            .record(&RSyntax)
            .is_none()
        );
    }

    #[test]
    fn a_rule_over_a_column_that_the_table_lacks_names_the_table() {
        let mut r = RulesDropped {
            function: "R8::to_raven".into(),
            rules: vec![lacked(Some("LEAN"), 0, &["height"])],
        };
        assert_eq!(
            r.record(&RSyntax).unwrap().headline,
            "Rule `LEAN` dropped: it reads column `height`, which the table lacks."
        );
        r.rules.push(lacked(None, 1, &["height"]));
        assert_eq!(
            r.record(&RSyntax).unwrap().headline,
            "2 rules dropped: each reads a column that the table lacks."
        );
    }

    #[test]
    fn a_selection_names_the_table_of_each_rule() {
        let rules: Vec<RuleDef> = ["PRESSURES", "LEAN"]
            .iter()
            .map(|id| RuleDef {
                id: Some(crate::name::Name::new(*id).unwrap()),
                invariant: crate::ir::Logic::Bool(true),
                when: None,
                description: None,
                inherited_from: None,
            })
            .collect();
        let held = |c: &str| c == "dbp";
        let one = RulesDropped::of_selection(
            "R8::select",
            &rules,
            vec![(1, vec!["height".into()])],
            &held,
        );
        assert_eq!(
            one.record(&RSyntax).unwrap().headline,
            "Rule `LEAN` dropped: it reads column `height`, which the table lacks."
        );
        let both = RulesDropped::of_selection(
            "R8::select",
            &rules,
            vec![(0, vec!["dbp".into()]), (1, vec!["height".into()])],
            &held,
        );
        let d = both.record(&RSyntax).unwrap();
        assert_eq!(
            d.headline,
            "2 rules dropped: each reads a column that the result lacks."
        );
        assert_eq!(
            d.detail.as_deref(),
            Some("  rule `PRESSURES`: `dbp`\n  rule `LEAN`: `height`, which the table lacks")
        );
    }

    #[test]
    fn the_counted_calls_are_one_message() {
        let one = repeated(&[("R8::select".into(), 999)], &RSyntax).unwrap();
        assert_eq!(one.code, "rules_dropped_repeated");
        assert_eq!(
            one.headline,
            "Rules dropped in 999 further calls of `r8select()`."
        );
        let two = repeated(
            &[("R8::select".into(), 2), ("R8::drop".into(), 1)],
            &RSyntax,
        )
        .unwrap();
        assert_eq!(two.headline, "Rules dropped in 3 further calls.");
        assert_eq!(
            two.detail.as_deref(),
            Some("  `r8select()`: 2 further calls\n  `r8drop()`: 1 further call")
        );
        assert!(repeated(&[], &RSyntax).is_none());
    }
}
