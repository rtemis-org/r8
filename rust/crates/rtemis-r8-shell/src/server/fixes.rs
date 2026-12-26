//! The corrections of a document's errors, as edits that the editor offers.

use gen_lsp_types::{CodeAction, CodeActionKind, CodeActionParams, TextEdit, WorkspaceEdit};
use rtemis_r8_shell::Failure;

use super::diagnostic;
use super::document::Document;

/// The edit of each of `failures`, the errors of `document`, that one edit corrects
/// and that the place of `asked` touches. An editor that asks for actions of other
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
        let edit = TextEdit::new(document.range(correction.at), correction.new);
        let lines: Vec<_> = correction.line.lines().map(str::trim).collect();
        Some(CodeAction {
            title: format!("Write `{}`", lines.join(" ")),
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
