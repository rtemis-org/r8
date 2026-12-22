//! The message of the facts that a write of whole columns drops
//! ([`FactsDropped`], `facts_dropped`): the unit, the description, `of`, and
//! the source name of a column whose vector the call replaces, and `of` of a
//! column that names a replaced one.
//!
//! spec: R8/class-system#writes

use crate::access::ColumnFacts;
use crate::diagnostic::{Diagnostic, Kind, Severity};
use crate::message::pluralize;
use crate::problem::{Lit, Syntax};
use crate::table::facts::Fact;

/// The facts that a write of whole columns drops, each column with the facts
/// that it held and that the result lacks:
///
/// ```text
/// The write of whole columns drops what the table states of 1 column. [facts_dropped]
///   `dose`: the unit, "mg"; the description, "Dose given"
/// ```
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct FactsDropped {
    /// The qualified name of the function of the call, `R8::set`; `None` for
    /// an assignment, which names no function.
    pub function: Option<String>,
    /// The columns, in the order of the table, each with its facts.
    pub columns: Vec<(String, Vec<(Fact, String)>)>,
}

impl FactsDropped {
    /// Adds the facts of the column `name` that `held` states and `kept`
    /// states no text for.
    pub fn add(&mut self, name: &str, held: &ColumnFacts, kept: Option<&ColumnFacts>) {
        let lost: Vec<(Fact, String)> = Fact::ALL
            .into_iter()
            .filter(|f| kept.is_none_or(|k| f.of(k).is_none()))
            .filter_map(|f| f.of(held).map(|t| (f, t.to_string())))
            .collect();
        if !lost.is_empty() {
            self.columns.push((name.to_string(), lost));
        }
    }

    /// Whether the write drops no fact.
    pub fn is_empty(&self) -> bool {
        self.columns.is_empty()
    }

    /// The message, `None` where the write drops no fact.
    pub fn record(&self, s: &dyn Syntax) -> Option<Diagnostic> {
        if self.is_empty() {
            return None;
        }
        let lines: Vec<String> = self
            .columns
            .iter()
            .map(|(name, facts)| {
                let facts: Vec<String> = facts
                    .iter()
                    .map(|(f, t)| format!("{}, {}", f.noun(), s.lit(&Lit::Str(t.clone()))))
                    .collect();
                format!("  {}: {}", s.name(name), facts.join("; "))
            })
            .collect();
        Some(
            Diagnostic {
                code: "facts_dropped".to_string(),
                kind: Kind::Types,
                severity: Severity::Info,
                function: self.function.clone(),
                headline: format!(
                    "The write of whole columns drops what the table states of {}.",
                    pluralize(self.columns.len() as u64, "column", "columns")
                ),
                detail: Some(lines.join("\n")),
                expected: None,
                received: None,
                suggestions: Vec::new(),
                cause: None,
            }
            .checked(),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::r::RSyntax;

    #[test]
    fn the_message_lists_each_fact_that_the_result_lacks() {
        let held = ColumnFacts {
            unit: Some("mg".into()),
            description: Some("Dose given".into()),
            ..ColumnFacts::default()
        };
        let kept = ColumnFacts {
            unit: Some("g".into()),
            ..ColumnFacts::default()
        };
        let mut d = FactsDropped::default();
        assert!(d.record(&RSyntax).is_none());
        d.add("same", &held, Some(&held));
        assert!(d.is_empty());
        d.add("dose", &held, None);
        d.add("mass", &held, Some(&kept));
        let r = d.record(&RSyntax).expect("a message");
        assert_eq!(
            r.headline,
            "The write of whole columns drops what the table states of 2 columns."
        );
        assert_eq!(
            r.detail.as_deref(),
            Some(
                "  `dose`: the unit, \"mg\"; the description, \"Dose given\"\n  `mass`: the description, \"Dose given\""
            )
        );
    }
}
