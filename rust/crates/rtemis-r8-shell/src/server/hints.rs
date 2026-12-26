//! The type of what each statement gives, beside its line before it runs.

use gen_lsp_types::{InlayHint, InlayHintKind, Label, Position, Range};
use rtemis_r8_shell::{Followed, Value};

use super::document::Document;
use super::files::START;

/// The columns that the text of the pointer lists.
const COLUMNS: usize = 20;

/// The types of the statements of `document` in the lines of `range`: that of a statement
/// at its end, and in a pipeline of several lines that of the last step of each line.
/// What the text alone does not tell has none.
pub fn hints(document: &Document, range: Range) -> Vec<InlayHint> {
    let (from, to) = (document.offset(range.start), document.offset(range.end));
    let statements = document.statements().iter().zip(document.followed());
    let shown = statements.filter(|(s, _)| s.span().start <= to && from <= s.span().end);
    let all = shown.flat_map(|(s, f)| {
        let steps = f.steps.iter();
        let steps = steps.filter_map(|(v, at)| Some((v, end_of_step(document, at.end)?)));
        let whole = [(&f.value, s.span().end)];
        steps
            .chain(whole)
            .filter_map(|(value, end)| hint(value, f, document.position(end as usize)))
    });
    all.collect()
}

/// The end of the line's code after the step that ends at `end`, with the `|>` behind it;
/// `None` where another step begins on the line.
fn end_of_step(document: &Document, end: u32) -> Option<u32> {
    let rest = &document.text()[end as usize..];
    let line = rest.lines().next().unwrap_or_default();
    let is_last = |rest: &str| {
        let rest = rest.trim_start();
        rest.is_empty() || rest.starts_with('#')
    };
    if is_last(line) {
        return Some(end);
    }
    let after = line.find("|>")? + "|>".len();
    let is_pipe = line[..after].trim() == "|>";
    (is_pipe && is_last(&line[after..])).then_some(end + after as u32)
}

fn hint(value: &Value, of: &Followed, position: Position) -> Option<InlayHint> {
    let label = value.type_line();
    if label.is_empty() {
        return None;
    }
    let tooltip = value.columns_text(COLUMNS).map(|columns| match &of.guessed[..] {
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
