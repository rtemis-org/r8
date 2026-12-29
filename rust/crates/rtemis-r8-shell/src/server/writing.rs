//! What an editor shows beside a statement that is being written: its completions, the
//! help of a function, and that of the arguments of a call.

use std::ops::Range;

use crate::{CallHelp, Completion, Followed, FunctionHelp, Highlight, Session, highlight_tokens};
use gen_lsp_types::{
    CompletionItem, CompletionItemKind, CompletionList, Hover, InsertTextFormat, MarkupContent,
    MarkupKind, ParameterInformation, Position, SignatureHelp, SignatureInformation, TextEdit,
};
use rtemis_r8_lang::{Rationale, SourceSpan};

use super::document::Document;
use super::help;
use crate::arguments::FollowedArgument;
use crate::value::type_of;

/// The statement of `document` at `position`, the byte of `position` in it, and the
/// session that holds the names bound before it.
struct Written<'a> {
    at: SourceSpan,
    text: &'a str,
    cursor: usize,
    session: Session,
}

fn written(document: &Document, position: Position) -> Written<'_> {
    let mut session = document.start().clone();
    let offset = document.offset(position);
    let (at, before) = document.written_at(offset);
    for followed in before {
        session.hold(followed);
    }
    Written {
        at,
        text: document.part(at),
        cursor: (offset - at.start) as usize,
        session,
    }
}

/// What the statement at `position` can go on with, as at the prompt, in its order. A
/// function takes both parentheses, with the cursor between them, where the editor
/// `takes_snippets`. The editor asks again at each letter, since some texts wait for
/// the first one.
pub fn completions(
    document: &Document,
    position: Position,
    takes_snippets: bool,
) -> CompletionList {
    let w = written(document, position);
    let found = w.session.completions(w.text, w.cursor);
    let items = found.into_iter().enumerate();
    let item = |(place, c): (usize, Completion)| {
        let at = SourceSpan {
            start: w.at.start + c.at.start,
            end: w.at.start + c.at.end,
        };
        let is_function = c.text.ends_with('(');
        let is_called = w.text[c.at.end as usize..].starts_with('(');
        let (new, format) = match is_function {
            true if is_called => (c.text.trim_end_matches('(').to_string(), None),
            true if takes_snippets => (format!("{}$0)", c.text), Some(InsertTextFormat::Snippet)),
            _ => (c.text.clone(), None),
        };
        let kind = match &c.text {
            _ if is_function => CompletionItemKind::Function,
            t if t.ends_with(" = ") || t.ends_with(": ") => CompletionItemKind::Property,
            t if t.starts_with('"') => CompletionItemKind::Value,
            _ => CompletionItemKind::Variable,
        };
        CompletionItem {
            label: c.text,
            kind: Some(kind),
            detail: Some(c.about).filter(|a| !a.is_empty()),
            sort_text: Some(format!("{place:04}")),
            insert_text_format: format,
            text_edit: Some(TextEdit::new(document.range(at), new).into()),
            ..CompletionItem::default()
        }
    };
    CompletionList {
        is_incomplete: true,
        items: items.map(item).collect(),
        ..CompletionList::default()
    }
}

/// The help of the function of the shell whose name stands at `position`, or of the
/// argument of a call or the field of the block `metadata` whose name stands there, in HTML
/// inside the Markdown where the editor `takes_html`; or what the script and the value say of the
/// name of a value there.
pub fn hover(document: &Document, position: Position, takes_html: bool) -> Option<Hover> {
    let offset = document.offset(position);
    let (at, _) = document.written_at(offset);
    let text = document.part(at);
    let mut start = 0;
    let of = (offset - at.start) as usize;
    let (kind, part) = highlight_tokens(text).into_iter().find(|(_, part)| {
        let is_there = (start..start + part.len()).contains(&of);
        if !is_there {
            start += part.len();
        }
        is_there
    })?;
    if let Some((name, value)) = value_at(document, offset, kind) {
        return Some(shown(document, at, name, value));
    }
    let session = Session::following();
    let (name, value) = match kind {
        Highlight::Word if part == "metadata" => (start..start + part.len(), help::metadata()),
        Highlight::Function | Highlight::Type | Highlight::Word | Highlight::Constant => {
            let help = session.function_help(part)?;
            let value = match takes_html {
                true => help::function_in_html(&help),
                false => help::function_in_markdown(&help),
            };
            (start..start + part.len(), value)
        }
        Highlight::Plain | Highlight::Argument => {
            if let Some((name, about)) = field_at(text, of) {
                let value = help::field(&text[name.clone()], &about);
                return Some(shown(document, at, name, value));
            }
            let name = named_at(text, of)?;
            let call = session.call_help(text, name.end + text[name.end..].find('=')? + 1)?;
            let help = session.function_help(&call.function)?;
            let help = help
                .arguments
                .iter()
                .find(|a| a.name == text[name.clone()])?;
            let value = match takes_html {
                true => help::argument_in_html(help),
                false => help::argument_in_markdown(help),
            };
            (name, value)
        }
        _ => return None,
    };
    Some(shown(document, at, name, value))
}

/// The place in its statement of the name of a value at the byte `offset` of `document`, a part
/// of the kind `kind`, and the text of its lines of `///` with the description of the value;
/// `None` where the name has neither.
///
/// The name of the statement has the text above it, and a name that the statement reads the one
/// of the last statement before it that gave the name a value.
fn value_at(document: &Document, offset: u32, kind: Highlight) -> Option<(Range<usize>, String)> {
    let (at, before) = document.written_at(offset);
    let text = document.part(at);
    let place = word_at(text, (offset - at.start) as usize);
    let name = &text[place.clone()];
    let is_marked = text[..place.start].ends_with('@');
    let now = document.followed().get(before.len());
    if let Some(a) = argument_at(text, &place, kind, before, now) {
        return Some((place, help::script_argument(a)));
    }
    let gives = |f: &&Followed| f.name.as_deref() == Some(name);
    let of = match kind {
        Highlight::SessionValue if is_marked => before.iter().rfind(gives),
        Highlight::Plain | Highlight::Function if !name.is_empty() && !is_marked => {
            let is_target =
                place.start == 0 || ["const", "workflow"].contains(&text[..place.start].trim());
            match now.filter(gives) {
                Some(now) if is_target => Some(now),
                _ if named_at(text, place.start).is_some() => None,
                _ => {
                    let is_read = now?.reads.iter().any(|n| **n == *name);
                    before.iter().rfind(gives).filter(|_| is_read)
                }
            }
        }
        _ => None,
    };
    let session = match of {
        Some(of) => (
            of.rationale.as_deref(),
            of.value.description(),
            of.type_line(),
        ),
        // A cell of a notebook reads a name of the cells before it.
        None => {
            let start = document.start();
            let is_read = is_marked || now?.reads.iter().any(|n| **n == *name);
            let is_given = before.iter().chain(now).any(|f| gives(&f));
            let value = start.get(name).filter(|_| is_read && !is_given)?;
            (start.rationale(name), value.description(), type_of(value))
        }
    };
    let (rationale, description, ty) = session;
    let rationale = Rationale::paragraphs(rationale.unwrap_or_default());
    let is_silent = rationale.is_empty() && description.is_none();
    (!is_silent).then(|| {
        (
            place.clone(),
            help::value(name, &ty, &rationale, description),
        )
    })
}

/// The argument of the block `args` that the name at `place` of the statement `text` declares or
/// reads, a part of the kind `kind`. `before` holds the statements before it, and `now` is what
/// the statement itself gives.
fn argument_at<'a>(
    text: &str,
    place: &Range<usize>,
    kind: Highlight,
    before: &'a [Followed],
    now: Option<&'a Followed>,
) -> Option<&'a FollowedArgument> {
    let name = &text[place.clone()];
    let of = |f: &'a Followed| f.arguments.iter().find(|a| *a.name == *name);
    match kind {
        Highlight::SessionValue => {}
        Highlight::Plain => match now {
            Some(now) if !now.arguments.is_empty() => return of(now),
            now => {
                let is_read = now?.reads.iter().any(|n| **n == *name);
                if !is_read || named_at(text, place.start).is_some() {
                    return None;
                }
            }
        },
        _ => return None,
    }
    // A later statement can give the name another value.
    let last = before.iter().rev();
    let last = last.map(|f| (f.name.as_deref() == Some(name), of(f)));
    last.filter(|(is_bound, a)| *is_bound || a.is_some())
        .map(|(_, a)| a)
        .next()?
}

/// The Markdown `value` for the part `name` of the statement at `at`.
fn shown(document: &Document, at: SourceSpan, name: Range<usize>, value: String) -> Hover {
    let range = document.range(SourceSpan {
        start: at.start + name.start as u32,
        end: at.start + name.end as u32,
    });
    let contents = MarkupContent {
        kind: MarkupKind::Markdown,
        value,
    };
    Hover {
        contents: contents.into(),
        range: Some(range),
    }
}

/// The function whose name stands at `position`, or else that of the call around it.
pub fn function_at(document: &Document, position: Position) -> Option<FunctionHelp> {
    let offset = document.offset(position);
    let (at, _) = document.written_at(offset);
    let text = document.part(at);
    let of = (offset - at.start) as usize;
    let is_part = |c: char| c.is_alphanumeric() || c == '_';
    let start = text[..of].trim_end_matches(is_part).len();
    let end = text.len() - text[of..].trim_start_matches(is_part).len();
    let session = Session::following();
    session.function_help(&text[start..end]).or_else(|| {
        let call = session.call_help(text, of)?;
        session.function_help(&call.function)
    })
}

/// The place in `text` of the name at the byte `at` that an `=` follows.
fn named_at(text: &str, at: usize) -> Option<Range<usize>> {
    let name = word_at(text, at);
    let rest = text[name.end..].trim_start().strip_prefix('=')?;
    (!name.is_empty() && !rest.starts_with('=')).then_some(name)
}

/// The place in `text` of the word around the byte `at`.
fn word_at(text: &str, at: usize) -> Range<usize> {
    let is_part = |c: char| c.is_alphanumeric() || c == '_';
    let start = text[..at].trim_end_matches(is_part).len();
    let end = text.len() - text[at..].trim_start_matches(is_part).len();
    start..end
}

/// The place in `text` of the field of the block `metadata` at the byte `at`, and what it
/// means: what completes the block where the name stands.
fn field_at(text: &str, at: usize) -> Option<(Range<usize>, String)> {
    let name = word_at(text, at);
    if name.is_empty() || !text.trim_start().starts_with("metadata") {
        return None;
    }
    let without = [&text[..name.start], &text[name.end..]].concat();
    let found = Session::following().completions(&without, name.start);
    let field = found.into_iter().find(|c| c.text == text[name.clone()])?;
    Some((name, field.about))
}

/// The function of the call around `position` and its arguments, with the one there
/// marked.
pub fn call_help(document: &Document, position: Position) -> Option<SignatureHelp> {
    let offset = document.offset(position);
    let (at, _) = document.written_at(offset);
    let cursor = (offset - at.start) as usize;
    let CallHelp {
        function,
        about,
        arguments,
        active,
        ..
    } = Session::following().call_help(document.part(at), cursor)?;
    let mut label = format!("{function}(");
    let mut parameters = Vec::with_capacity(arguments.len());
    for (name, takes) in arguments {
        if !parameters.is_empty() {
            label += ", ";
        }
        // The names of functions and arguments are ASCII, one unit of UTF-16 a byte.
        let start = label.len() as u32;
        label += &name;
        parameters.push(ParameterInformation {
            label: (start, label.len() as u32).into(),
            documentation: Some(takes.into()),
        });
    }
    label.push(')');
    // A place past the last one marks none.
    let active = active.unwrap_or(parameters.len()) as u32;
    let signature = SignatureInformation {
        label,
        documentation: Some(format!("{function} {about}.").into()),
        parameters: Some(parameters),
        active_parameter: Some(active.into()),
    };
    Some(SignatureHelp {
        signatures: vec![signature],
        active_signature: Some(0),
        active_parameter: Some(active.into()),
    })
}
