//! The text of an open document, its statements, and its places in the editor's
//! count.

use crate::arguments::ARGS;
use crate::{Command, Failure, Followed, Session, statements_in_prose};
use gen_lsp_types::{Position, Range, TextDocumentContentChangeEvent as Change};
use rtemis_r8::diagnostic::Severity;
use rtemis_r8_lang::{Section, SourceSpan, StatementText, parse, sections, statements};

/// An open document, a script or a cell of a notebook.
pub struct Document {
    text: String,
    /// The editor's number of the text.
    version: i32,
    /// The byte at which each line begins.
    lines: Vec<usize>,
    statements: Vec<StatementText>,
    sections: Vec<Section>,
    /// What each statement gives, as far as the text and the files tell.
    followed: Vec<Followed>,
    /// The session before the first statement: in a cell, with the names of the cells before.
    start: Session,
    /// Whether a cell before this one runs a file, whose names no text here binds.
    is_after_file: bool,
}

/// What the cells of a notebook before a place leave to those after it.
pub struct CellsBefore {
    /// The session, with the names that they bind.
    pub session: Session,
    /// Whether one of them runs a file.
    pub runs_file: bool,
    /// Whether one of them holds a statement, after which no block `metadata` stands.
    pub has_statement: bool,
}

impl Document {
    /// The document of `text`, whose statements `session` follows.
    pub fn new(text: String, version: i32, session: Session) -> Document {
        let statements = statements(&text);
        let mut document = Document::of(text, version, statements);
        document.follow(session);
        document
    }

    /// The cell of `text`, whose statements no session has followed yet. A command, such as
    /// `:values`, is a whole cell and has no statement.
    pub fn cell(text: String, version: i32) -> Document {
        let statements = match Command::of(&text) {
            Some(_) => Vec::new(),
            None => statements(&text),
        };
        Document::of(text, version, statements)
    }

    fn of(text: String, version: i32, statements: Vec<StatementText>) -> Document {
        let ends = text.match_indices('\n').map(|(i, _)| i + 1);
        Document {
            lines: std::iter::once(0).chain(ends).collect(),
            sections: sections(&text, &statements),
            statements,
            text,
            version,
            followed: Vec::new(),
            start: Session::following(),
            is_after_file: false,
        }
    }

    /// The cell after `changes`, each a change of the text that the one before it left.
    pub fn changed(&self, version: i32, changes: Vec<Change>) -> Document {
        let mut cell = Document::cell(self.text.clone(), version);
        for change in changes {
            let text = match change {
                Change::TextDocumentContentChangeWholeDocument(c) => c.text,
                Change::TextDocumentContentChangePartial(c) => {
                    let [from, to] = [c.range.start, c.range.end].map(|p| cell.offset(p) as usize);
                    [&cell.text[..from], &c.text, &cell.text[to..]].concat()
                }
            };
            cell = Document::cell(text, version);
        }
        cell
    }

    /// Follows the statements again in `session`, one without values, as after the
    /// columns of a file have changed, and gives the session after the last one.
    pub fn follow(&mut self, mut session: Session) -> Session {
        self.start = session.clone();
        let statements = self.statements.iter();
        self.followed = statements.map(|s| session.follow(s, &self.text)).collect();
        session
    }

    /// Follows the cell as [`Document::follow()`] does, after the cells `before`, and gives
    /// what it leaves with them to the cell after it. A block `metadata` after a cell with a
    /// statement gets a warning: it runs, since the kernel reads each cell alone, and the
    /// script that the notebook is begins with it.
    pub fn follow_cell(&mut self, before: CellsBefore) -> CellsBefore {
        self.is_after_file = before.runs_file;
        let runs_file = matches!(Command::of(&self.text), Some(Command::Run(_)));
        let mut session = self.follow(before.session);
        session.end_cell();
        if before.has_statement {
            self.warn_of_block();
        }
        CellsBefore {
            session,
            runs_file: before.runs_file || runs_file,
            has_statement: before.has_statement || !self.statements.is_empty(),
        }
    }

    /// Gives the block `metadata` that begins the cell a warning in the words of the error that
    /// a block after a statement of one text has.
    fn warn_of_block(&mut self) {
        const STATEMENT: &str = "0\n";
        let Some(first) = self.statements.first().map(|s| s.span()) else {
            return;
        };
        if !is_block(self.part(first)) {
            return;
        }
        let text = [STATEMENT, self.part(first)].concat();
        let failure = statements(&text)
            .get(1)
            .and_then(|s| Session::following().follow(s, &text).failure);
        if let (Some(mut failure), Some(of)) = (failure, self.followed.first_mut()) {
            let before = STATEMENT.len() as u32;
            failure.at.start = failure.at.start - before + first.start;
            failure.at.end = failure.at.end - before + first.start;
            failure.correction = None;
            failure.error.severity = Severity::Warning;
            of.warnings.push(failure);
        }
    }

    /// The session before the first statement.
    pub fn start(&self) -> &Session {
        &self.start
    }

    /// What each of the statements gives, in their order.
    pub fn followed(&self) -> &[Followed] {
        &self.followed
    }

    /// The error of each statement that has one, that of a run of the document's file,
    /// which holds no name of the prompt; and the warnings of the others. A name that a file
    /// run before can hold is no error.
    pub fn failures(&self) -> impl Iterator<Item = Failure> {
        let of = |f: &Followed| {
            f.failure
                .iter()
                .chain(&f.warnings)
                .cloned()
                .collect::<Vec<_>>()
        };
        let can_be_held =
            |f: &Failure| self.is_after_file && f.error.code == "session_value_unknown";
        let prose = statements_in_prose(&self.text, &self.statements);
        let all = self.followed.iter().flat_map(of).chain(prose);
        all.filter(move |f| !can_be_held(f))
    }

    pub fn version(&self) -> i32 {
        self.version
    }

    #[cfg(test)]
    pub fn text(&self) -> &str {
        &self.text
    }

    /// The statements, in order.
    pub fn statements(&self) -> &[StatementText] {
        &self.statements
    }

    /// The names that the statements bind, in order, each with its line, from 1.
    pub fn names(&self) -> impl Iterator<Item = (Box<str>, usize)> {
        self.statements.iter().flat_map(|s| {
            let script = parse(self.part(s.span())).ok();
            let statement = script.as_ref().and_then(|s| s.statements().first());
            let names = statement.map(crate::changes::all_bound).unwrap_or_default();
            let is_block = names.len() > 1;
            let line = |at: u32| self.position(at as usize).line as usize + 1;
            let named = names.into_iter().map(|n| {
                let within = if is_block { n.span().start } else { 0 };
                (n.name().into(), line(s.span().start + within))
            });
            named.collect::<Vec<_>>()
        })
    }

    /// The sections and the cells, in order.
    pub fn sections(&self) -> &[Section] {
        &self.sections
    }

    /// The statement that is written at the byte `offset`, up to the end of its line or
    /// of the statement, and what the statements before it give. A line that ends in `|>` goes on.
    /// The blocks `metadata` and `args` are there whole, since a name after `offset` is one
    /// that they state.
    /// Between two statements it is the text of the line.
    pub fn written_at(&self, offset: u32) -> (SourceSpan, &[Followed]) {
        let line = |at: u32| self.text[at as usize..].find('\n');
        let line_end = line(offset).map_or(self.whole().end, |n| offset + n as u32);
        let count = self
            .statements
            .partition_point(|s| s.span().start <= offset);
        let goes_on = |s: &&StatementText| {
            let end = s.span().end;
            offset <= end
                || !self.text[end as usize..offset as usize].contains('\n')
                || s.error().is_some_and(|e| e.is_incomplete())
        };
        let (start, before) = match self.statements[..count].last().filter(goes_on) {
            Some(s) => (s.span().start, count - 1),
            None => {
                let line = self.text[..offset as usize].rfind('\n');
                (line.map_or(0, |n| n as u32 + 1), count)
            }
        };
        let end = match self.statements.get(before) {
            Some(s) if s.span().start == start && is_block(self.part(s.span())) => {
                line_end.max(s.span().end)
            }
            _ => line_end,
        };
        (SourceSpan { start, end }, &self.followed[..before])
    }

    /// The place of the whole text.
    pub fn whole(&self) -> SourceSpan {
        SourceSpan {
            start: 0,
            end: self.text.len() as u32,
        }
    }

    /// The statements and the texts between them, in order, which together are the text.
    pub fn pieces(&self) -> impl Iterator<Item = &str> {
        let end = self.whole().end;
        let spans = self
            .statements
            .iter()
            .map(|s| (s.span().start, s.span().end));
        let mut before = 0;
        spans.chain([(end, end)]).flat_map(move |(start, end)| {
            let between = SourceSpan {
                start: before,
                end: start,
            };
            before = end;
            [self.part(between), self.part(SourceSpan { start, end })]
        })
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
    pub fn position(&self, offset: usize) -> Position {
        let line = self.lines.partition_point(|start| *start <= offset) - 1;
        let before = &self.text[self.lines[line]..offset];
        Position {
            line: line as u32,
            character: before.encode_utf16().count() as u32,
        }
    }

    /// The byte of the editor's place `position`: a place past the end of its line is
    /// that end, and one past the last line the end of the text.
    pub fn offset(&self, position: Position) -> u32 {
        let Some(&start) = self.lines.get(position.line as usize) else {
            return self.whole().end;
        };
        let line = self.text[start..]
            .split(['\r', '\n'])
            .next()
            .unwrap_or_default();
        let mut units = 0;
        let before = line.chars().take_while(|c| {
            units += c.len_utf16() as u32;
            units <= position.character
        });
        (start + before.map(char::len_utf8).sum::<usize>()) as u32
    }
}

/// Whether `statement` is a block `metadata` or `args`, also one that r8 refuses.
fn is_block(statement: &str) -> bool {
    let rest = (statement.strip_prefix("metadata")).or_else(|| statement.strip_prefix(ARGS));
    rest.is_some_and(|rest| rest.trim_start().starts_with('{'))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_place_counts_utf_16_units_from_its_line() {
        let d = Document::new("a\r\né日😀b\n".into(), 1, Session::following());
        let of = |c: char| {
            let start = d.text.find(c).expect("the character") as u32;
            let end = start + c.len_utf8() as u32;
            let range = d.range(SourceSpan { start, end });
            assert_eq!([d.offset(range.start), d.offset(range.end)], [start, end]);
            let Range { start, end } = range;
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
        let of = |line, character| d.offset(Position { line, character });
        assert_eq!([of(0, 9), of(1, 3), of(9, 0)], [1, 8, end]);
    }
}
