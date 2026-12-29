//! The sections and the cells into which comments divide a text of statements.

use rtemis_r8_parser::{Aside, SourceSpan, asides};

use crate::split::StatementText;

/// What begins a [`Section`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum SectionKind {
    /// `# Read the data ----`: a title, and four or more `-`.
    Heading,
    /// `# %%`, or `# %% high`, with a title; also the statements before the first mark.
    Cell,
}

/// A part of a text, from the comment that begins it to the next one that begins
/// another.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Section {
    kind: SectionKind,
    title: Box<str>,
    span: SourceSpan,
}

impl Section {
    /// What begins the section.
    pub fn kind(&self) -> SectionKind {
        self.kind
    }

    /// The title, empty for a cell without one.
    pub fn title(&self) -> &str {
        &self.title
    }

    /// The section's place, from the start of its first line.
    pub fn span(&self) -> SourceSpan {
        self.span
    }
}

/// `text, statements -> passages`: the place of each passage of prose of `text`, its marks
/// included, in order, where `statements` are those that [`crate::statements()`] gives of it.
pub fn passages(text: &str, statements: &[StatementText]) -> Vec<SourceSpan> {
    let mut found = Vec::new();
    let mut start = 0;
    let ends = statements.iter().map(|s| (s.span().start, s.span().end));
    for (before, after) in ends.chain([(text.len() as u32, 0)]) {
        for (aside, place) in asides(&text[start as usize..before as usize]) {
            if aside == Aside::Passage {
                found.push(SourceSpan {
                    start: start + place.start as u32,
                    end: start + place.end as u32,
                });
            }
        }
        start = after;
    }
    found
}

/// `text, statements -> sections`: the sections of `text`, in order, where
/// `statements` are those that [`crate::statements()`] gives of it.
///
/// A section ends where the next begins, whatever their kinds, and the last at the
/// end of the text. Statements before the first mark are a cell without a title, so
/// a text without marks is one cell. A mark stands on a line of its own; inside a
/// statement it is a comment like any other, and inside a passage of prose it is prose.
pub fn sections(text: &str, statements: &[StatementText]) -> Vec<Section> {
    let prose = passages(text, statements);
    let mut found: Vec<Section> = Vec::new();
    let mut add = |kind, title: &str, start: usize| {
        if let Some(before) = found.last_mut() {
            before.span.end = start as u32;
        }
        let span = SourceSpan {
            start: start as u32,
            end: text.len() as u32,
        };
        let title = title.into();
        found.push(Section { kind, title, span });
    };
    let mut is_first = true;
    let mut start = 0;
    for line in text.split_inclusive('\n') {
        let place = start;
        start += line.len();
        let Some((kind, title)) = mark(line.trim()) else {
            continue;
        };
        let is_prose = |p: &SourceSpan| (p.start as usize..p.end as usize).contains(&place);
        if prose.iter().any(is_prose) {
            continue;
        }
        let before = statements.partition_point(|s| (s.span().start as usize) < place);
        if before > 0 {
            if statements[before - 1].span().end as usize > place {
                continue;
            }
            if is_first {
                add(SectionKind::Cell, "", 0);
            }
        }
        is_first = false;
        add(kind, title, place);
    }
    if is_first && !statements.is_empty() {
        add(SectionKind::Cell, "", 0);
    }
    found
}

/// The kind and the title of the section that `line` begins.
fn mark(line: &str) -> Option<(SectionKind, &str)> {
    let title = line.strip_prefix("# %%");
    if let Some(title) = title.filter(|t| t.is_empty() || t.starts_with(char::is_whitespace)) {
        return Some((SectionKind::Cell, title.trim()));
    }
    let title = line.strip_prefix('#')?.strip_suffix("----")?;
    let title = title.trim_start_matches('#').trim_matches('-').trim();
    (!title.is_empty()).then_some((SectionKind::Heading, title))
}
