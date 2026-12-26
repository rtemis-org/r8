//! The message of the marks `sensitive` that a call leaves on columns of original
//! texts it does not name ([`TextMarks`], `texts_sensitive`).

use std::collections::HashSet;

use crate::diagnostic::call::{CallExpr, call, reference, suggested};
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::problem::{Syntax, and_list, listed_names};

/// The columns of original texts whose marks a call that states `sensitive` of their
/// columns decides, each before the column whose original texts it holds:
///
/// ```text
/// `crp.text` is marked as sensitive together with `crp`, because it holds the original texts of `crp`. A print shows `<sensitive>` in place of its values. [texts_sensitive]
/// Suggestion: r8set(x, sensitive = c("crp" = TRUE, "crp.text" = FALSE)) shows the values of `crp.text`
/// ```
///
/// ```text
/// `crp` is not sensitive, but `crp.text`, which holds its original texts, still is. [texts_sensitive]
/// Suggestion: r8set(x, sensitive = c("crp" = FALSE, "crp.text" = FALSE)) shows the values of `crp.text`
/// ```
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct TextMarks {
    /// Those that the call marks with their columns.
    pub marked: Vec<(String, String)>,
    /// Those that stay marked where the call removes the mark of their columns.
    pub kept: Vec<(String, String)>,
}

impl TextMarks {
    /// Whether the call decides the mark of no such column.
    pub fn is_empty(&self) -> bool {
        self.marked.is_empty() && self.kept.is_empty()
    }

    /// The message, `None` where the call decides no such mark.
    pub fn record(&self, s: &dyn Syntax) -> Option<Diagnostic> {
        let names = |columns: &[String]| and_list(&listed_names(columns, s));
        let sentence = |pairs: &[(String, String)], is_marked: bool| {
            let texts: Vec<String> = pairs.iter().map(|(t, _)| t.clone()).collect();
            let mut of: Vec<String> = pairs.iter().map(|(_, of)| of.clone()).collect();
            let mut seen = HashSet::new();
            of.retain(|of| seen.insert(of.clone()));
            let (texts, of) = (names(&texts), names(&of));
            let is_one = pairs.len() == 1;
            let (is, it, holds, its) = match is_one {
                true => ("is", "it", "holds", "its"),
                false => ("are", "they", "hold", "their"),
            };
            let of_one = if seen.len() == 1 { "its" } else { "their" };
            let of_is = if seen.len() == 1 { "is" } else { "are" };
            match (pairs.is_empty(), is_marked) {
                (true, _) => None,
                (_, true) => Some(format!(
                    "{texts} {is} marked as sensitive together with {of}, because {it} {holds} \
                     the original texts of {of}. A print shows `<sensitive>` in place of {its} values."
                )),
                (_, false) => Some(format!(
                    "{of} {of_is} not sensitive, but {texts}, which {holds} {of_one} original \
                     texts, still {is}."
                )),
            }
        };
        let (marked, kept) = (sentence(&self.marked, true), sentence(&self.kept, false));
        let (headline, detail) = match (marked, kept) {
            (Some(marked), kept) => (marked, kept),
            (None, kept) => (kept?, None),
        };
        // The marks of the whole call, since it applies to the table before the call.
        let mut marks: Vec<(&str, CallExpr)> = Vec::new();
        let mut seen = HashSet::new();
        for (pairs, on) in [(&self.marked, true), (&self.kept, false)] {
            for (text, of) in pairs {
                if seen.insert(of) {
                    marks.push((of, CallExpr::from(on)));
                }
                marks.push((text, CallExpr::from(false)));
            }
        }
        let arguments = [
            ("x", reference("x")),
            ("sensitive", CallExpr::record(marks)),
        ];
        let texts = self.marked.iter().chain(&self.kept);
        let texts: Vec<String> = texts.map(|(t, _)| t.clone()).collect();
        let what = format!("shows the values of {}", names(&texts));
        let unmark = suggested(call("R8::set", &arguments)).map(|c| Suggestion::call(c, what));
        Some(
            Diagnostic {
                function: Some("R8::set".to_string()),
                detail,
                suggestions: unmark.into_iter().collect(),
                ..Diagnostic::new("texts_sensitive", Kind::Types, Severity::Info, headline)
            }
            .checked(),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::r::RSyntax;

    fn pairs(of: &[(&str, &str)]) -> Vec<(String, String)> {
        let text = str::to_string;
        of.iter().map(|(a, b)| (text(a), text(b))).collect()
    }

    #[test]
    fn a_message_names_the_columns_of_texts_and_their_columns() {
        let text = |marked: &[(&str, &str)], kept: &[(&str, &str)]| {
            let (marked, kept) = (pairs(marked), pairs(kept));
            let d = TextMarks { marked, kept }.record(&RSyntax).unwrap();
            let first = &d.suggestions[0];
            let call = RSyntax.call_line(first.call.as_ref().unwrap());
            let first = format!("{call} {}", first.gloss);
            (d.headline, d.detail, first)
        };
        let crp = ("crp.text", "crp");
        let ldl = ("ldl.text", "ldl");
        let off = |on: &str| {
            let marks = format!(r#"c("crp" = {on}, "crp.text" = FALSE)"#);
            format!("r8set(x, sensitive = {marks}) shows the values of `crp.text`")
        };
        assert_eq!(
            text(&[crp], &[]),
            (
                "`crp.text` is marked as sensitive together with `crp`, because it holds the original texts of `crp`. A print shows `<sensitive>` in place of its values.".into(),
                None,
                off("TRUE")
            )
        );
        assert_eq!(
            text(&[], &[crp]),
            (
                "`crp` is not sensitive, but `crp.text`, which holds its original texts, still is."
                    .into(),
                None,
                off("FALSE")
            )
        );
        assert_eq!(
            text(&[crp, ldl], &[]).0,
            "`crp.text` and `ldl.text` are marked as sensitive together with `crp` and `ldl`, because they hold the original texts of `crp` and `ldl`. A print shows `<sensitive>` in place of their values."
        );
        let (_, kept, both) = text(&[crp], &[ldl, ("ldl.raw", "ldl")]);
        assert_eq!(
            kept.as_deref(),
            Some(
                "`ldl` is not sensitive, but `ldl.text` and `ldl.raw`, which hold its original texts, still are."
            )
        );
        let marks = r#"c("crp" = TRUE, "crp.text" = FALSE, "ldl" = FALSE, "ldl.text" = FALSE, "ldl.raw" = FALSE)"#;
        assert!(both.contains(marks), "{both}");
        assert!(TextMarks::default().record(&RSyntax).is_none());
    }
}
