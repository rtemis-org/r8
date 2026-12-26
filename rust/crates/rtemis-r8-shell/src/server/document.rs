//! The text of an open document, its statements, and its places in the editor's
//! count.

use gen_lsp_types::{Position, Range};
use rtemis_r8_lang::{SourceSpan, StatementText, statements};

/// An open document.
pub struct Document {
    text: String,
    /// The byte at which each line begins.
    lines: Vec<usize>,
    statements: Vec<StatementText>,
}

impl Document {
    pub fn new(text: String) -> Document {
        let ends = text.match_indices('\n').map(|(i, _)| i + 1);
        Document {
            lines: std::iter::once(0).chain(ends).collect(),
            statements: statements(&text),
            text,
        }
    }

    /// The statements, in order.
    pub fn statements(&self) -> &[StatementText] {
        &self.statements
    }

    /// The text at `at`.
    pub fn part(&self, at: SourceSpan) -> &str {
        &self.text[at.start as usize..at.end as usize]
    }

    /// The editor's place of the bytes `at`.
    pub fn range(&self, at: SourceSpan) -> Range {
        Range {
            start: self.position(at.start as usize),
            end: self.position(at.end as usize),
        }
    }

    /// The line of the byte `offset`, from 0, and the UTF-16 units before it there:
    /// the count that every editor takes.
    fn position(&self, offset: usize) -> Position {
        let line = self.lines.partition_point(|start| *start <= offset) - 1;
        let before = &self.text[self.lines[line]..offset];
        Position {
            line: line as u32,
            character: before.encode_utf16().count() as u32,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_place_counts_utf_16_units_from_its_line() {
        let d = Document::new("a\r\né日😀b\n".into());
        let of = |c: char| {
            let start = d.text.find(c).expect("the character") as u32;
            let end = start + c.len_utf8() as u32;
            let Range { start, end } = d.range(SourceSpan { start, end });
            [start.line, start.character, end.line, end.character]
        };
        assert_eq!(of('a'), [0, 0, 0, 1]);
        assert_eq!(of('é'), [1, 0, 1, 1]);
        assert_eq!(of('日'), [1, 1, 1, 2]);
        assert_eq!(of('😀'), [1, 2, 1, 4]);
        assert_eq!(of('b'), [1, 4, 1, 5]);
        let end = d.text.len() as u32;
        let Range { start, .. } = d.range(SourceSpan { start: end, end });
        assert_eq!((start.line, start.character), (2, 0));
    }
}
