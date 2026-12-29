//! The indentation of a line that is still to be written, for an editor.

use rtemis_r8_parser::{Mode, Token, Tokens, is_infix};

use crate::format::STEP;
use crate::split::readable;

/// What stands between two brackets, or outside of all, up to the line.
struct Level {
    /// The closing bracket, and none outside of all brackets.
    closing: Option<&'static str>,
    /// The spaces of the line that holds the opening bracket.
    of_opening: usize,
    /// The spaces of the line on which the last statement, argument, or entry begins.
    of_part: Option<usize>,
    /// Those of the last one that begins its line, which the next one takes.
    of_line: Option<usize>,
}

impl Level {
    fn new(closing: Option<&'static str>, of_opening: usize) -> Level {
        Level {
            closing,
            of_opening,
            of_part: None,
            of_line: None,
        }
    }
}

/// `text, start of a line -> spaces`: the indentation that the line at the byte `start` of
/// `text` takes in the layout of [`format()`](crate::format()), read from the text before it,
/// which can have mistakes and open brackets. `None` within a passage of prose, which keeps its
/// lines as written.
///
/// - A line that goes on after an operator, a `=`, or a `|>` stands one step within the line on
///   which its statement, argument, or entry begins.
/// - A line in an open bracket stands below the part before it, and the first one a step within
///   the line of the opening bracket.
/// - A line that begins with the closing bracket stands below the line of the opening one.
/// - Any other line begins a statement, below the one before it.
///
/// Each step counts from the lines as they stand, so that a text with another indentation goes
/// on in its own.
pub fn indentation(text: &str, start: usize) -> Option<usize> {
    let before = text.get(..start)?;
    if ends_in_passage(before) {
        return None;
    }
    // A text above the size that the parser reads has no layout.
    let mut tokens = Tokens::new(&readable(before), Mode::Statements).ok()?;
    // The places of the tokens within a malformed character are no ends of characters.
    let bytes = before.as_bytes();
    let spaces_at = |byte: usize| {
        let line = bytes[..byte].iter().rposition(|b| *b == b'\n');
        let line = &bytes[line.map_or(0, |n| n + 1)..];
        line.iter().take_while(|b| b" \t".contains(b)).count()
    };
    let mut levels = vec![Level::new(None, 0)];
    let mut last = Token::LineEnd;
    let (mut end, mut is_part_over) = (0, true);
    loop {
        let (token, at) = tokens.next();
        let (from, to) = (at.start as usize, at.end as usize);
        match token {
            Token::End => break,
            Token::Rationale(_) => continue,
            // One end of a line stands before the operand of an operator, and an empty line ends
            // the statement.
            Token::LineEnd => {
                is_part_over |= !goes_on(&last) || tokens.peek().0 == &Token::LineEnd;
                continue;
            }
            _ => {}
        }
        let is_on_new_line = bytes[end..from].contains(&b'\n') || end == 0;
        let level = levels
            .last_mut()
            .expect("the level outside of all brackets");
        if level.closing.is_some_and(|c| token.is(c)) {
            levels.pop();
            is_part_over = false;
        } else {
            let is_new = is_part_over || is_on_new_line && !goes_on(&last) && !token.is("else");
            if token.is(",") {
                is_part_over = true;
            } else if is_new {
                level.of_part = Some(spaces_at(from));
                if is_on_new_line {
                    level.of_line = level.of_part;
                }
                is_part_over = false;
            }
            let closing = match token {
                Token::Punctuation("(") => Some(")"),
                Token::Punctuation("[" | "#[") => Some("]"),
                Token::Punctuation("{") => Some("}"),
                // The members of a type, `BTreeMap<`, on lines of their own. An operator has a
                // space before it.
                Token::Punctuation("<") if end == from && bytes.get(to) == Some(&b'\n') => {
                    Some(">")
                }
                _ => None,
            };
            if closing.is_some() {
                levels.push(Level::new(closing, spaces_at(from)));
                is_part_over = true;
            }
        }
        (last, end) = (token, to);
    }
    let level = levels.last().expect("the level outside of all brackets");
    let line = text[start..].trim_start_matches([' ', '\t']);
    if level.closing.is_some_and(|c| line.starts_with(c)) {
        return Some(level.of_opening);
    }
    if !is_part_over && goes_on(&last) {
        return Some(level.of_part.unwrap_or(level.of_opening) + STEP);
    }
    let first = level.closing.map_or(0, |_| level.of_opening + STEP);
    Some(level.of_line.unwrap_or(first))
}

/// Whether a statement goes on in the line after `token`, outside of brackets too.
fn goes_on(token: &Token) -> bool {
    is_infix(token)
        || ["=", "|>", "!", ":", "->", "else"]
            .iter()
            .any(|p| token.is(p))
}

/// Whether `text` ends between the marks of a passage of prose, each a line of three quotes or
/// more, and as many in the second as in the first.
fn ends_in_passage(text: &str) -> bool {
    let marks = text.split_inclusive('\n').map(str::trim);
    let mut open = None;
    for mark in marks.filter(|l| l.len() >= 3 && l.bytes().all(|b| b == b'"')) {
        match open {
            None => open = Some(mark.len()),
            Some(quotes) if quotes == mark.len() => open = None,
            Some(_) => {}
        }
    }
    open.is_some()
}
