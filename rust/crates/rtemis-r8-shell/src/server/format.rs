//! The edits that lay a document out in r8's one style.

use gen_lsp_types::{Position, Range, TextEdit};
use rtemis_r8_lang::{SourceSpan, format, indentation};

use super::document::Document;

/// The edit of the whole text; none where nothing changes, and `None` for a text with
/// an error, which the editor shows beside its place.
pub fn whole(document: &Document) -> Option<Vec<TextEdit>> {
    edits(document, document.whole(), |new| new)
}

/// The edit of the statements that `range` touches, whole, by their own text: an error
/// elsewhere changes nothing.
pub fn part(document: &Document, range: Range) -> Option<Vec<TextEdit>> {
    let (from, to) = (document.offset(range.start), document.offset(range.end));
    let spans = document.statements().iter().map(|s| s.whole_span());
    let mut touched = spans.filter(|s| s.start <= to && from <= s.end);
    let Some(first) = touched.next() else {
        return Some(Vec::new());
    };
    // With the spaces before the first one.
    let start = document.offset(gen_lsp_types::Position {
        character: 0,
        ..document.position(first.start as usize)
    });
    let end = touched.next_back().unwrap_or(first).end;
    edits(document, SourceSpan { start, end }, |new| new.trim_end())
}

/// The edit of the indentation of the line at `position`, where the user began a line, or typed
/// the closing bracket `typed` as its first character. A bracket after other text moves nothing.
pub fn typed(document: &Document, position: Position, typed: &str) -> Option<Vec<TextEdit>> {
    let text = document.part(document.whole());
    let place = document.offset(position) as usize;
    let start = text[..place].rfind('\n').map_or(0, |n| n + 1);
    if typed != "\n" && text[start..place].trim_start() != typed {
        return Some(Vec::new());
    }
    let line = &text[start..];
    let own = &line[..line.len() - line.trim_start_matches([' ', '\t']).len()];
    let new = " ".repeat(indentation(text, start)?);
    let at = SourceSpan {
        start: start as u32,
        end: (start + own.len()) as u32,
    };
    let edit = || TextEdit::new(document.range(at), new.clone());
    Some((new != own).then(edit).into_iter().collect())
}

/// The edit of the text `at` as `of` takes it from its new text.
fn edits(document: &Document, at: SourceSpan, of: fn(&str) -> &str) -> Option<Vec<TextEdit>> {
    let text = document.part(at);
    let new = format(text).ok()?;
    let edit = || TextEdit::new(document.range(at), of(&new).to_string());
    Some((of(&new) != text).then(edit).into_iter().collect())
}
