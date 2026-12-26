//! The outline of a text, and the part of it around a place.

use gen_lsp_types::{DocumentSymbol, Position, SelectionRange, SymbolKind};
use rtemis_r8_lang::{SourceSpan, StatementKind, parse};

use super::document::Document;

/// The sections and cells of `document`, each a module that holds the names bound in
/// it, or the names alone in a text without a mark. A cell without a title takes its
/// number among them.
pub fn outline(document: &Document) -> Vec<DocumentSymbol> {
    let sections = document.sections();
    if let [one] = sections
        && one.span().start == 0
        && one.title().is_empty()
        && !document.part(one.span()).starts_with('#')
    {
        return names(document, one.span());
    }
    let numbered = sections.iter().zip(1..);
    let symbol = numbered.map(|(s, number)| {
        let at = s.span();
        let line = document.part(at).lines().next().unwrap_or_default();
        let end = at.start + line.len() as u32;
        let name = match s.title() {
            "" => format!("Cell {number}"),
            title => title.to_string(),
        };
        let children = Some(names(document, at));
        symbol(
            document,
            name,
            SymbolKind::Module,
            at,
            SourceSpan { end, ..at },
            children,
        )
    });
    symbol.collect()
}

/// The names that the statements at `section` bind, each over its statement.
fn names(document: &Document, section: SourceSpan) -> Vec<DocumentSymbol> {
    let statements = document.statements().iter();
    let held = statements.filter(|s| (section.start..section.end).contains(&s.span().start));
    let named = held.filter_map(|s| {
        let at = s.span();
        let script = parse(document.part(at)).ok()?;
        let StatementKind::Binding { name, .. } = script.statements().first()?.kind() else {
            return None;
        };
        let place = SourceSpan {
            start: at.start + name.span().start,
            end: at.start + name.span().end,
        };
        let name = name.name().to_string();
        Some(symbol(
            document,
            name,
            SymbolKind::Variable,
            at,
            place,
            None,
        ))
    });
    named.collect()
}

#[expect(deprecated, reason = "the type has no other constructor")]
fn symbol(
    document: &Document,
    name: String,
    kind: SymbolKind,
    at: SourceSpan,
    place: SourceSpan,
    children: Option<Vec<DocumentSymbol>>,
) -> DocumentSymbol {
    DocumentSymbol {
        name,
        detail: None,
        kind,
        tags: None,
        deprecated: None,
        range: document.range(at),
        selection_range: document.range(place),
        children,
    }
}

/// The ranges around `position`, the smallest first: the statement, the section or
/// cell, and the whole text. An editor runs the smallest one.
///
/// The statement is the one on the line of `position`, or else the next one, whose
/// range then begins at `position`. After the last statement the smallest range is
/// empty.
pub fn around(document: &Document, position: Position) -> SelectionRange {
    let place = document.offset(position);
    let line = document.position(place as usize).line;
    let next = document
        .statements()
        .iter()
        .find(|s| document.position(s.span().end as usize).line >= line);
    let statement = next.map_or((place, place), |s| {
        (s.span().start.min(place), s.span().end.max(place))
    });
    let mut around = SelectionRange {
        range: document.range(document.whole()),
        parent: None,
    };
    let holds = |s: SourceSpan| s.start <= statement.0 && statement.1 <= s.end;
    let section = document
        .sections()
        .iter()
        .map(|s| s.span())
        .find(|s| holds(*s));
    let (start, end) = statement;
    for at in section.into_iter().chain([SourceSpan { start, end }]) {
        around = SelectionRange {
            range: document.range(at),
            parent: Some(Box::new(around)),
        };
    }
    around
}
