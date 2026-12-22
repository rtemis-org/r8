//! The message of the facts that a write of whole columns drops
//! ([`FactsDropped`], `facts_dropped`): the unit, the description, `of`, and
//! the source name of a column whose vector the call replaces, and `of` of a
//! column that names a replaced one.
//!
//! spec: R8/class-system#writes

use crate::diagnostic::call::{CallExpr, call, reference, suggested};
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::message::pluralize;
use crate::problem::{Lit, Syntax};
use crate::table::facts::Fact;

/// The facts that a write of whole columns drops, each column with the facts
/// that it held and that the result lacks:
///
/// ```text
/// The write of whole columns drops what the table states of 1 column. [facts_dropped]
///   `dose`: the unit, "mg"; the description, "Dose given"
/// Suggestion: r8set(x, unit = c("dose" = "mg"), description = c("dose" = "Dose given")) states them again
/// Suggestion: x[i, "dose"] <- value writes the cells of the rows `i` and keeps them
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
    /// Whether the write drops no fact.
    pub fn is_empty(&self) -> bool {
        self.columns.is_empty()
    }

    /// The call of `set()` that states the facts again, where it holds a few
    /// values, and the write of cells, which keeps them.
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        let mut arguments = vec![("x", reference("x"))];
        for fact in [Fact::Unit, Fact::Description, Fact::Of] {
            let texts: Vec<(&str, CallExpr)> = self
                .columns
                .iter()
                .filter_map(|(name, facts)| {
                    let (_, t) = facts.iter().find(|(f, _)| *f == fact)?;
                    Some((name.as_str(), CallExpr::from(t.as_str())))
                })
                .collect();
            if !texts.is_empty() {
                arguments.push((fact.name(), CallExpr::record(texts)));
            }
        }
        let mut out = Vec::new();
        if arguments.len() > 1
            && let Some(c) = suggested(call("R8::set", &arguments))
        {
            out.push(Suggestion::call(c, "states them again"));
        }
        // A column that lost `of` alone is one that names a written column.
        let written = |facts: &[(Fact, String)]| facts.iter().any(|(f, _)| *f != Fact::Of);
        if let Some((name, _)) = self.columns.iter().find(|(_, facts)| written(facts)) {
            out.push(Suggestion::words(format!(
                "x[i, {}] <- value writes the cells of the rows `i` and keeps them",
                s.lit(&Lit::Str(name.clone()))
            )));
        }
        out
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
                suggestions: self.suggestions(s),
                problems: Vec::new(),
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
        assert!(FactsDropped::default().record(&RSyntax).is_none());
        let (unit, description) = (
            (Fact::Unit, "mg".to_string()),
            (Fact::Description, "Dose given".to_string()),
        );
        let d = FactsDropped {
            function: None,
            columns: vec![
                ("dose".into(), vec![unit, description.clone()]),
                ("mass".into(), vec![description]),
            ],
        };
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
        let texts: Vec<String> = r
            .suggestions
            .iter()
            .map(|x| match &x.call {
                Some(c) => format!("{} {}", RSyntax.call_line(c), x.gloss),
                None => x.gloss.clone(),
            })
            .collect();
        assert_eq!(
            texts,
            [
                "r8set(x, unit = c(\"dose\" = \"mg\"), description = c(\"dose\" = \"Dose given\", \"mass\" = \"Dose given\")) states them again",
                "x[i, \"dose\"] <- value writes the cells of the rows `i` and keeps them",
            ]
        );
    }
}
