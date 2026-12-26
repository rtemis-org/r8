//! The type of what each statement gives, beside its line before it runs.

use gen_lsp_types::{InlayHint, InlayHintKind, Label, Position, Range};
use rtemis_r8_shell::Followed;

use super::document::Document;
use super::files::START;

/// The columns that the text of the pointer lists.
const COLUMNS: usize = 20;

/// The types of the statements of `document` that end in the lines of `range`, each at
/// the end of its statement. What the text alone does not tell has none.
pub fn hints(document: &Document, range: Range) -> Vec<InlayHint> {
    let (from, to) = (document.offset(range.start), document.offset(range.end));
    let statements = document.statements().iter().zip(document.followed());
    let shown = statements.filter(|(s, _)| (from..=to).contains(&s.span().end));
    let all = shown.filter_map(|(s, f)| hint(f, document.position(s.span().end as usize)));
    all.collect()
}

fn hint(of: &Followed, position: Position) -> Option<InlayHint> {
    let label = of.value.type_line();
    if label.is_empty() {
        return None;
    }
    let tooltip = of.value.columns_text(COLUMNS).map(|columns| match &of.guessed[..] {
        [] => columns,
        files => format!(
            "{columns}\n\nThe types come from the first {} KB of {}. The whole file can change them.",
            START / 1024,
            files.join(", ")
        ),
    });
    Some(InlayHint {
        position,
        label: Label::String(label),
        kind: Some(InlayHintKind::Type),
        text_edits: None,
        tooltip: tooltip.map(Into::into),
        padding_left: Some(true),
        padding_right: None,
        data: None,
    })
}
