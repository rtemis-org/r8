//! The message of the facts that a write of whole columns drops
//! ([`FactsDropped`], `facts_dropped`): the unit, the description, `of`, and
//! the source name of a column whose vector the call replaces, its mark `unique`,
//! and `of` of a column that names a replaced one.

use crate::diagnostic::call::{CallExpr, call, reference, suggested};
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::message::pluralize;
use crate::problem::{Lit, Notation, Syntax};
use crate::table::facts::Fact;

/// Why a column of a write lost facts.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Loss {
    /// The call replaces the column.
    Replaced,
    /// The call converts the column to a kind other than texts, which holds no
    /// original texts.
    Converted,
    /// The call replaces the column whose original texts the column holds.
    OfReplaced,
}

/// A column that lost facts in a write of whole columns.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DroppedFacts {
    /// The column's name.
    pub column: String,
    /// Why it lost them.
    pub loss: Loss,
    /// The facts that it held and that the result lacks, each with its text.
    pub facts: Vec<(Fact, String)>,
}

impl DroppedFacts {
    /// Whether the column lost its link to the column whose original texts it
    /// holds, and nothing else.
    fn is_link(&self) -> bool {
        self.facts.iter().all(|(f, _)| *f == Fact::Of)
    }

    /// Whether the column lost marks, and nothing else.
    fn is_mark(&self) -> bool {
        self.facts.iter().all(|(f, _)| f.is_mark())
    }
}

/// The facts that a write of whole columns drops, which the message calls the
/// metadata of the columns:
///
/// ```text
/// Replacing the column `dose` removed its metadata: the unit, "mg"; the description, "Dose given". [facts_dropped]
/// Suggestion: r8set(x, unit = c("dose" = "mg"), description = c("dose" = "Dose given")) states the metadata again
/// Suggestion: x[i, "dose"] <- value changes rows and keeps the metadata
/// ```
///
/// The headline holds the facts of one column; those of several are listed, a
/// line for each column:
///
/// ```text
/// Replacing the column `dose` removed metadata of 2 columns. [facts_dropped]
///   `dose`: the unit, "mg"
///   `dose_text`: its link to `dose`, whose original texts it holds
/// ```
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct FactsDropped {
    /// The qualified name of the function of the call, `R8::set`; `None` for
    /// an assignment, which names no function.
    pub function: Option<String>,
    /// The columns that lost facts, in the order of the table.
    pub columns: Vec<DroppedFacts>,
}

/// The fact `fact` with its text `text`, as a sentence names it after the
/// column that holds it.
fn fact_text(fact: Fact, text: &str, s: &dyn Syntax) -> String {
    match fact {
        Fact::Of => format!(
            "its link to {}, whose original texts it holds",
            s.name(text)
        ),
        _ if fact.is_mark() => fact.noun().to_string(),
        _ => format!("{}, {}", fact.noun(), s.lit(&Lit::Str(text.to_string()))),
    }
}

impl FactsDropped {
    /// Whether the write drops no fact.
    pub fn is_empty(&self) -> bool {
        self.columns.is_empty()
    }

    /// The call of `set()` that states the facts again, where it holds a few
    /// values, and the write of cells, which keeps them; for one converted
    /// column alone, the conversion of a copy, which keeps the column's link.
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        let mut arguments = vec![("x", reference("x"))];
        for fact in [Fact::Unit, Fact::Description, Fact::Of, Fact::Unique] {
            let value = |text: &str| match fact.is_mark() {
                true => CallExpr::from(true),
                false => CallExpr::from(text),
            };
            let texts: Vec<(&str, CallExpr)> = self
                .columns
                .iter()
                // A converted column holds no texts, so it takes no `of`.
                .filter(|c| c.loss != Loss::Converted || fact != Fact::Of)
                .filter_map(|c| {
                    let (_, t) = c.facts.iter().find(|(f, _)| *f == fact)?;
                    Some((c.column.as_str(), value(t)))
                })
                .collect();
            if !texts.is_empty() {
                arguments.push((fact.name(), CallExpr::record(texts)));
            }
        }
        let mut out = Vec::new();
        if let [one] = self.columns.as_slice()
            && one.loss == Loss::Converted
            && one.is_link()
        {
            out.push(Suggestion::words(format!(
                "to keep the link, convert a copy of {} in a new column",
                s.name(&one.column)
            )));
        }
        if arguments.len() > 1
            && let Some(c) = suggested(call("R8::set", &arguments))
        {
            let links = self.columns.iter().all(DroppedFacts::is_link);
            let what = if links {
                "states the link again"
            } else if self.columns.iter().all(DroppedFacts::is_mark) {
                "checks the new values and marks the column again"
            } else {
                "states the metadata again"
            };
            out.push(Suggestion::call(c, what));
        }
        // The text of r8 writes no cells.
        if !matches!(s.notation(), Notation::R8)
            && let Some(c) = self.columns.iter().find(|c| c.loss == Loss::Replaced)
        {
            let kept = if c.is_mark() { "mark" } else { "metadata" };
            out.push(Suggestion::words(format!(
                "x[i, {}] <- value changes rows and keeps the {kept}",
                s.lit(&Lit::Str(c.column.clone()))
            )));
        }
        out
    }

    /// The columns that the call writes, as the headline counts them: each
    /// replaced or converted column that lost facts, and each replaced one
    /// whose original texts another column holds.
    fn written(&self) -> Vec<&str> {
        let mut out: Vec<&str> = Vec::new();
        for c in &self.columns {
            let of = c.facts.iter().find(|(f, _)| *f == Fact::Of);
            let name = match (c.loss, of) {
                (Loss::OfReplaced, Some((_, of))) => of.as_str(),
                _ => c.column.as_str(),
            };
            if !out.contains(&name) {
                out.push(name);
            }
        }
        out
    }

    /// The message, `None` where the write drops no fact.
    pub fn record(&self, s: &dyn Syntax) -> Option<Diagnostic> {
        if self.is_empty() {
            return None;
        }
        let converted = |c: &DroppedFacts| c.loss == Loss::Converted;
        let verb = if self.columns.iter().all(converted) {
            "Converting"
        } else if self.columns.iter().any(converted) {
            "Changing"
        } else {
            "Replacing"
        };
        let written = self.written();
        let (subject, its) = match written.as_slice() {
            [one] => (format!("the column {}", s.name(one)), "its"),
            many => (pluralize(many.len() as u64, "column", "columns"), "their"),
        };
        let texts = |c: &DroppedFacts| {
            let facts: Vec<String> = (c.facts.iter()).map(|(f, t)| fact_text(*f, t, s)).collect();
            facts.join("; ")
        };
        let own = self.columns.iter().all(|c| c.loss != Loss::OfReplaced);
        let (removed, detail) = match self.columns.as_slice() {
            [one] if !own => {
                let holder = s.name(&one.column);
                let link =
                    format!("its link to {holder}, the column that holds its original texts");
                (link, None)
            }
            [one] if converted(one) && one.is_link() => {
                let of: Vec<String> = one.facts.iter().map(|(_, t)| s.name(t)).collect();
                let link = format!(
                    "its link to {}: only a column of text can hold the original texts of another column",
                    of.join(", ")
                );
                (link, None)
            }
            [one] if one.is_link() => (texts(one), None),
            [one] if one.is_mark() => {
                let marks: Vec<String> =
                    (one.facts.iter()).map(|(f, _)| s.name(f.name())).collect();
                let marks = marks.join(", ");
                let text = format!("its mark {marks}, so its values may repeat");
                (text, None)
            }
            [one] => (format!("its metadata: {}", texts(one)), None),
            many => {
                let lines: Vec<String> = (many.iter())
                    .map(|c| format!("  {}: {}", s.name(&c.column), texts(c)))
                    .collect();
                let what = if own {
                    format!("{its} metadata")
                } else {
                    let columns = pluralize(many.len() as u64, "column", "columns");
                    format!("metadata of {columns}")
                };
                (what, Some(lines.join("\n")))
            }
        };
        Some(
            Diagnostic {
                function: self.function.clone(),
                detail,
                suggestions: self.suggestions(s),
                ..Diagnostic::new(
                    "facts_dropped",
                    Kind::Types,
                    Severity::Info,
                    format!("{verb} {subject} removed {removed}."),
                )
            }
            .checked(),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::r::RSyntax;

    fn lost(column: &str, loss: Loss, facts: &[(Fact, &str)]) -> DroppedFacts {
        DroppedFacts {
            column: column.to_string(),
            loss,
            facts: facts.iter().map(|(f, t)| (*f, t.to_string())).collect(),
        }
    }

    /// The headline, the detail, and the suggestions of the message.
    fn message(columns: Vec<DroppedFacts>) -> (String, Option<String>, Vec<String>) {
        let d = FactsDropped {
            function: None,
            columns,
        };
        let r = d.record(&RSyntax).expect("a message");
        let suggestions = (r.suggestions.iter())
            .map(|x| match &x.call {
                Some(c) => format!("{} {}", RSyntax.call_line(c), x.gloss),
                None => x.gloss.clone(),
            })
            .collect();
        (r.headline, r.detail, suggestions)
    }

    #[test]
    fn the_headline_holds_the_facts_of_one_column() {
        assert!(FactsDropped::default().record(&RSyntax).is_none());
        let facts = [(Fact::Unit, "mg"), (Fact::Description, "Dose given")];
        let (headline, detail, suggestions) = message(vec![lost("dose", Loss::Replaced, &facts)]);
        assert_eq!(
            headline,
            "Replacing the column `dose` removed its metadata: the unit, \"mg\"; the description, \"Dose given\"."
        );
        assert_eq!(detail, None);
        assert_eq!(
            suggestions,
            [
                "r8set(x, unit = c(\"dose\" = \"mg\"), description = c(\"dose\" = \"Dose given\")) states the metadata again",
                "x[i, \"dose\"] <- value changes rows and keeps the metadata",
            ]
        );
    }

    #[test]
    fn the_facts_of_several_columns_are_listed() {
        let (headline, detail, suggestions) = message(vec![
            lost("dose", Loss::Replaced, &[(Fact::Unit, "mg")]),
            lost("mass", Loss::Replaced, &[(Fact::Description, "Mass")]),
        ]);
        assert_eq!(headline, "Replacing 2 columns removed their metadata.");
        assert_eq!(
            detail.as_deref(),
            Some("  `dose`: the unit, \"mg\"\n  `mass`: the description, \"Mass\"")
        );
        assert_eq!(
            suggestions[0],
            "r8set(x, unit = c(\"dose\" = \"mg\"), description = c(\"mass\" = \"Mass\")) states the metadata again"
        );
    }

    #[test]
    fn a_column_of_original_texts_names_the_replaced_column() {
        let text = || lost("dose_text", Loss::OfReplaced, &[(Fact::Of, "dose")]);
        let (headline, detail, suggestions) = message(vec![text()]);
        assert_eq!(
            headline,
            "Replacing the column `dose` removed its link to `dose_text`, the column that holds its original texts."
        );
        assert_eq!(detail, None);
        assert_eq!(
            suggestions,
            ["r8set(x, of = c(\"dose_text\" = \"dose\")) states the link again"]
        );
        let (headline, detail, _) = message(vec![
            lost("dose", Loss::Replaced, &[(Fact::Unit, "mg")]),
            text(),
        ]);
        assert_eq!(
            headline,
            "Replacing the column `dose` removed metadata of 2 columns."
        );
        assert_eq!(
            detail.as_deref(),
            Some(
                "  `dose`: the unit, \"mg\"\n  `dose_text`: its link to `dose`, whose original texts it holds"
            )
        );
    }

    #[test]
    fn a_converted_column_names_the_rule_and_the_copy() {
        let factor = lost("dose_text", Loss::Converted, &[(Fact::Of, "dose")]);
        let (headline, _, suggestions) = message(vec![factor.clone()]);
        assert_eq!(
            headline,
            "Converting the column `dose_text` removed its link to `dose`: only a column of text can hold the original texts of another column."
        );
        assert_eq!(
            suggestions,
            ["to keep the link, convert a copy of `dose_text` in a new column"]
        );
        let mass = lost("mass", Loss::Replaced, &[(Fact::Unit, "kg")]);
        assert_eq!(
            message(vec![factor, mass]).0,
            "Changing 2 columns removed their metadata."
        );
    }
}
