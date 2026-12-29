//! The outline of a text, and the part of it around a place.

use gen_lsp_types::{DocumentSymbol, Position, SelectionRange, SymbolKind};
use rtemis_r8_lang::{Entry, SourceSpan, StatementKind, Value, ValueKind, parse};
use rtemis_r8_parser::ParsedExprKind;

use super::document::Document;
use crate::arguments::ARGS;
use crate::changes::bound;

/// The sections and cells of `document`, each a module that holds the names bound in
/// it, or the names alone in a text without a mark. A cell without a title takes its
/// number among them. The blocks `metadata` and `args` before the first mark stand alone, the
/// first with the script's title beside it and the second over its arguments, and are no cell.
pub fn outline(document: &Document) -> Vec<DocumentSymbol> {
    let sections = document.sections();
    if let [one] = sections
        && one.span().start == 0
        && one.title().is_empty()
        && !document.part(one.span()).starts_with('#')
    {
        return names(document, one.span());
    }
    let first = sections
        .first()
        .filter(|s| s.title().is_empty() && sections.len() > 1);
    let blocks = first.map_or(Vec::new(), |s| {
        let of_section = document.statements().iter();
        let of_section = of_section.take_while(|of| of.span().start < s.span().end);
        let held = names(document, s.span());
        let is_whole = held.len() == of_section.count();
        match is_whole && held.iter().all(|h| h.kind == SymbolKind::Object) {
            true => held,
            false => Vec::new(),
        }
    });
    let cells = &sections[usize::from(!blocks.is_empty())..];
    let numbered = cells.iter().zip(1..);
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
    blocks.into_iter().chain(symbol).collect()
}

/// The names that the statements at `section` bind, each over its statement, and the blocks
/// `metadata` and `args`.
fn names(document: &Document, section: SourceSpan) -> Vec<DocumentSymbol> {
    let statements = document.statements().iter();
    let held = statements.filter(|s| (section.start..section.end).contains(&s.span().start));
    let named = held.filter_map(|s| {
        let at = s.span();
        let script = parse(document.part(at)).ok()?;
        let statement = script.statements().first()?;
        let block = |word: &str, children| {
            let end = at.start + word.len() as u32;
            let place = SourceSpan { end, ..at };
            symbol(
                document,
                word.into(),
                SymbolKind::Object,
                at,
                place,
                children,
            )
        };
        let (name, kind) = match statement.kind() {
            StatementKind::Metadata(record) => {
                return Some(DocumentSymbol {
                    detail: title(record),
                    ..block("metadata", None)
                });
            }
            StatementKind::Arguments(arguments) => {
                let children = arguments.iter().map(|a| {
                    let p = a.parameter();
                    let place = |s: SourceSpan| SourceSpan {
                        start: at.start + s.start,
                        end: at.start + s.end,
                    };
                    let end = p.default().map_or(p.ty().span, |v| v.span()).end;
                    let whole = place(SourceSpan {
                        end,
                        ..p.name().span()
                    });
                    let own = place(p.name().span());
                    let name = p.name().name().to_string();
                    symbol(document, name, SymbolKind::Constant, whole, own, None)
                });
                return Some(block(ARGS, Some(children.collect())));
            }
            StatementKind::Workflow(w) => (w.name(), SymbolKind::Function),
            _ => (bound(statement)?, SymbolKind::Variable),
        };
        let place = SourceSpan {
            start: at.start + name.span().start,
            end: at.start + name.span().end,
        };
        let name = name.name().to_string();
        Some(symbol(document, name, kind, at, place, None))
    });
    named.collect()
}

/// The title that the block `record` states.
fn title(record: &Value) -> Option<String> {
    let ValueKind::Record(entries) = record.kind() else {
        return None;
    };
    let is_title = |e: &&Entry| e.name().is_some_and(|n| n.name() == "title");
    match entries.iter().find(is_title)?.value().kind() {
        ValueKind::Expression(e) => match e.kind() {
            ParsedExprKind::String(title) => Some(title.to_string()),
            _ => None,
        },
        _ => None,
    }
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
/// The statement, with the lines of `///` above it, is the one on the line of `position`, or else the next one, whose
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
        let at = s.whole_span();
        (at.start.min(place), at.end.max(place))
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
