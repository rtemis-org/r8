//! What an editor shows beside a statement that is being written: its completions, the
//! help of a function, and that of the arguments of a call.

use gen_lsp_types::{
    CompletionItem, CompletionItemKind, CompletionList, Hover, InsertTextFormat, MarkupContent,
    MarkupKind, ParameterInformation, Position, SignatureHelp, SignatureInformation, TextEdit,
};
use rtemis_r8_lang::SourceSpan;
use rtemis_r8_shell::{CallHelp, Completion, FunctionHelp, Highlight, Session, highlight_tokens};

use super::document::Document;

/// The statement of `document` at `position`, the byte of `position` in it, and the
/// session that holds the names bound before it.
struct Written<'a> {
    at: SourceSpan,
    text: &'a str,
    cursor: usize,
    session: Session,
}

fn written(document: &Document, position: Position, mut session: Session) -> Written<'_> {
    let offset = document.offset(position);
    let (at, before) = document.written_at(offset);
    for s in before {
        session.follow(s, document.text());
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
    session: Session,
    takes_snippets: bool,
) -> CompletionList {
    let w = written(document, position, session);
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

/// The help of the function of the shell whose name stands at `position`.
pub fn hover(document: &Document, position: Position) -> Option<Hover> {
    let offset = document.offset(position);
    let (at, _) = document.written_at(offset);
    let mut start = at.start;
    for (kind, part) in highlight_tokens(document.part(at)) {
        let end = start + part.len() as u32;
        if (start..end).contains(&offset) {
            if kind != Highlight::Function {
                return None;
            }
            let help = Session::following().function_help(part)?;
            let contents = MarkupContent {
                kind: MarkupKind::Markdown,
                value: markdown(&help),
            };
            return Some(Hover {
                contents: contents.into(),
                range: Some(document.range(SourceSpan { start, end })),
            });
        }
        start = end;
    }
    None
}

/// `help` in Markdown: its examples in blocks of code, and its arguments in lists.
fn markdown(help: &FunctionHelp) -> String {
    let code = |calls: &[&str]| format!("```r8\n{}\n```\n", calls.join("\n"));
    let mut out = format!("**{}** {}.\n\n", help.function, escaped(help.about));
    out += &code(help.examples);
    if let Some((does, calls)) = help.more {
        out += &format!("\n{}\n\n{}", escaped(does), code(calls));
    }
    for (heading, of) in help.arguments() {
        out += &format!("\n**{heading}**\n\n");
        for (name, takes) in of {
            out += &format!("- `{name}`: {}\n", escaped(takes));
        }
    }
    out
}

/// `text` with the marks of Markdown escaped outside the code between its backticks.
fn escaped(text: &str) -> String {
    let mut is_code = false;
    let mut out = String::with_capacity(text.len());
    for c in text.chars() {
        is_code ^= c == '`';
        if !is_code && r"\*_[]<>".contains(c) {
            out.push('\\');
        }
        out.push(c);
    }
    out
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
