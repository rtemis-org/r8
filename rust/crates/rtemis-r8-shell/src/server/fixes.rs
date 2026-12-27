//! The corrections of a document's errors, as edits that the editor offers.

use crate::Failure;
use gen_lsp_types::{CodeAction, CodeActionKind, CodeActionParams, TextEdit, WorkspaceEdit};

use super::diagnostic;
use super::document::Document;

/// The edit of each of `failures`, the errors of `document`, that one edit corrects
/// and that the place of `asked` touches. The title states a name that takes the place of another,
/// and otherwise the corrected line. An editor that asks for actions of other
/// kinds alone, as at a save, takes none.
pub fn fixes(
    document: &Document,
    failures: impl Iterator<Item = Failure>,
    asked: &CodeActionParams,
) -> Vec<CodeAction> {
    let is_fix = |k: &CodeActionKind| matches!(k, CodeActionKind::Empty | CodeActionKind::QuickFix);
    if (asked.context.only.as_ref()).is_some_and(|only| !only.iter().any(is_fix)) {
        return Vec::new();
    }
    let from = document.offset(asked.range.start);
    let to = document.offset(asked.range.end);
    let touched = failures.filter(|f| f.at.start <= to && from <= f.at.end);
    let fixes = touched.filter_map(|mut failure| {
        let correction = failure.correction.take()?;
        let lines: Vec<_> = correction.line.lines().map(str::trim).collect();
        let is_name = !correction.new.is_empty()
            && (correction.new.chars()).all(|c| c.is_alphanumeric() || c == '_');
        let (verb, code) = match is_name {
            true => ("Use", correction.new.clone()),
            false => ("Write", lines.join(" ")),
        };
        let edit = TextEdit::new(document.range(correction.at), correction.new);
        Some(CodeAction {
            title: format!("{verb} `{code}`"),
            kind: Some(CodeActionKind::QuickFix),
            diagnostics: Some(vec![diagnostic(document, failure)]),
            is_preferred: Some(true),
            edit: Some(WorkspaceEdit {
                changes: Some([(asked.text_document.uri.clone(), vec![edit])].into()),
                ..WorkspaceEdit::default()
            }),
            ..CodeAction::default()
        })
    });
    fixes.collect()
}
