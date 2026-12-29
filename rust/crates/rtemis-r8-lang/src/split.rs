//! The statements of a text apart, each read alone, for an editor: a text that is
//! still being written has a refusal in one statement and none in the others.

use rtemis_r8_parser::{Mode, ParseErrorKind, SourceSpan, Token, Tokens, is_infix};

use crate::error::{SyntaxError, SyntaxErrorKind};
use crate::parse::{Parser, parse};

/// The place of a statement in a text of several, and its refusal.
#[derive(Debug, Clone, PartialEq)]
pub struct StatementText {
    span: SourceSpan,
    error: Option<SyntaxError>,
}

impl StatementText {
    /// The statement's place in the whole text, without the end of its line.
    pub fn span(&self) -> SourceSpan {
        self.span
    }

    /// The refusal, whose places are those of the statement's own text, from its
    /// first byte: [`SyntaxError::record()`] takes that text, not the whole one.
    /// `None` for a statement that [`parse()`] reads.
    pub fn error(&self) -> Option<&SyntaxError> {
        self.error.as_ref()
    }
}

/// `text -> statements`: the place of each statement of `text`, in order, with its
/// first refusal, where [`parse()`] gives the first of the whole text alone.
///
/// - A refused statement ends at the end of its line, or goes on where the line
///   ends in an operator, a `=`, or a `|>`, unless the next line gives a name a
///   value.
/// - A bracket that nothing closes takes the lines after it, which are its content.
/// - A line that begins with an operator belongs to the statement before it, which
///   is then refused.
/// - A passage of prose is in no statement, and one without its last mark is a refused
///   statement to the end of the text.
/// - A string without its closing quote ends at the end of its line. A closing
///   bracket in its text counts, so that `read("labs.csv)` takes one line.
pub fn statements(text: &str) -> Vec<StatementText> {
    let whole = || {
        let end = u32::try_from(text.len()).unwrap_or(0);
        let error = parse(text).err();
        let span = SourceSpan { start: 0, end };
        vec![StatementText { span, error }]
    };
    if u32::try_from(text.len()).is_err() {
        return whole();
    }
    let Ok(tokens) = Tokens::new(&readable(text), Mode::Statements) else {
        return whole();
    };
    let mut p = Parser::new(tokens);
    // The place of each statement, and its refusal by its place among the others.
    let mut found: Vec<(SourceSpan, Option<SyntaxError>)> = Vec::new();
    loop {
        match p.tokens.peek().0 {
            Token::End => break,
            Token::LineEnd => {
                p.tokens.next();
                continue;
            }
            _ => {}
        }
        let first = p.tokens.position();
        let start = p.tokens.peek().1.start;
        match p.statement() {
            Ok(s) => found.push((s.span(), None)),
            Err(e) => {
                p.tokens.set_position(first);
                let end = pass_statement(&mut p.tokens);
                let of_line_before = matches!(e.kind(), SyntaxErrorKind::OperatorAtStart { .. });
                match found.last_mut().filter(|_| of_line_before) {
                    Some(before) => before.0.end = end,
                    None => found.push((SourceSpan { start, end }, Some(e.counted_from(start)))),
                }
            }
        }
        p.leave_brackets();
    }
    let read = found.into_iter().map(|(span, by_place)| {
        // Alone, `namespace trial` is the first statement of its text.
        let alone = parse(&text[span.start as usize..span.end as usize]);
        let before = || text[..span.start as usize].matches('\n').count() as u32;
        let error = alone.err().map(|e| match e.is_open_passage() {
            true => e.after_lines(before()),
            false => e,
        });
        let error = error.or(by_place);
        StatementText { span, error }
    });
    read.collect()
}

/// Passes over the statement at the position, which the grammar refuses, and gives
/// the end of its last token.
fn pass_statement(tokens: &mut Tokens) -> u32 {
    let (mut last, at) = tokens.next();
    let mut end = at.end;
    let is_workflow = last.is("workflow");
    // The brackets open, among them the braces of a `workflow`, whose lines have ends.
    let mut open = 0_u32;
    loop {
        match tokens.peek().0 {
            Token::End => return end,
            Token::LineEnd => {
                let goes_on = ["=", "|>", "!", "else"].iter().any(|p| last.is(p));
                let after = tokens.peek_nth(1).0;
                if open > 0 || is_workflow && (after.is("->") || after.is("{")) {
                    tokens.next();
                    continue;
                }
                // An `else` on a line of its own belongs to the `if` that lacks it.
                if after.is("else") && !tokens.peek_nth(2).0.is("=") {
                    tokens.next();
                    continue;
                }
                let is_new = matches!(after, Token::LineEnd | Token::End)
                    || matches!(after, Token::Name(_)) && tokens.peek_nth(2).0.is("=");
                if is_new || !(goes_on || is_infix(&last)) {
                    return end;
                }
                tokens.next();
            }
            _ => {
                let (token, at) = tokens.next();
                if ["(", "[", "{", "#["].iter().any(|p| token.is(p)) {
                    open += 1;
                } else if [")", "]", "}"].iter().any(|p| token.is(p)) {
                    open = open.saturating_sub(1);
                }
                (last, end) = (token, at.end);
            }
        }
    }
}

/// `text` with `@` at each byte of a malformed token, so that every other token
/// keeps its place and the lexer reads them all. `@` is a token of its own beside
/// any other, and no statement holds one that no name follows.
fn readable(text: &str) -> String {
    let mut text = text.to_string();
    let mut from = 0;
    while let Err(e) = Tokens::new(&text[from..], Mode::Statements) {
        let rest = &text[from..];
        let (start, end) = (e.span().start as usize, e.span().end as usize);
        let line_end = rest[start..]
            .find(['\n', '\r'])
            .map_or(rest.len(), |n| start + n);
        // The string or the name in backticks that holds the malformed part.
        let quote = match e.kind() {
            ParseErrorKind::QuoteUnclosed => Some(start),
            _ => Tokens::new(&rest[..start], Mode::Statements)
                .err()
                .map(|e| e.span().start as usize),
        };
        let is_unclosed = *e.kind() == ParseErrorKind::QuoteUnclosed || end > line_end;
        let (at, next, new) = match quote {
            Some(quote) if is_unclosed => {
                let part = &rest[quote..line_end];
                let closing = |c| matches!(c, ')' | ']' | '}');
                (quote..line_end, line_end, blank(part, '@', closing))
            }
            // Another part of the same string can be malformed.
            Some(quote) => (start..end, quote, blank(&rest[start..end], ' ', |_| false)),
            None => {
                // The text after `//` is a comment of another language.
                let end = match e.kind() {
                    ParseErrorKind::SlashesDoubled => line_end,
                    _ => end,
                };
                (start..end, end, blank(&rest[start..end], '@', |_| false))
            }
        };
        text.replace_range(from + at.start..from + at.end, &new);
        from += next;
    }
    text
}

/// `text` with each byte as `by`, but for the characters that `keeps` names.
fn blank(text: &str, by: char, keeps: impl Fn(char) -> bool) -> String {
    let mut out = String::with_capacity(text.len());
    for c in text.chars() {
        match keeps(c) {
            true => out.push(c),
            false => out.extend(std::iter::repeat_n(by, c.len_utf8())),
        }
    }
    out
}
