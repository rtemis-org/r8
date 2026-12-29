//! What an editor of statements adds to the keys: the closing half of a bracket or a
//! quote, the indentation of a new line, and the step back of a closing bracket. Each
//! function reads the text and the byte offset of its cursor, and changes nothing.

use rtemis_r8_lang::SourceSpan;
use rtemis_r8_parser::{Mode, ParseErrorKind, Token, Tokens, is_infix};

use crate::Completion;

/// The brackets and the quotes that an editor closes, each with its closing half.
pub const PAIRS: [(char, char); 5] = [('(', ')'), ('[', ']'), ('{', '}'), ('"', '"'), ('`', '`')];

/// The spaces of one step of the indentation.
const STEP: usize = 2;

/// What a text leaves open at its end.
#[derive(Default)]
struct Open {
    /// The place of each bracket without its closing half.
    brackets: Vec<usize>,
    /// The places of each bracket and its closing half.
    pairs: Vec<(usize, usize)>,
    /// The closing brackets without an opening one.
    closers: usize,
    /// Where the string, the name in backticks, the comment, the line of `///`, or the passage
    /// of prose begins that the end of the text stands in.
    inside: Option<usize>,
    /// The last token before the end, and where it ends.
    last: Option<Token>,
    end: usize,
}

impl Open {
    /// What `text` leaves open. A malformed token, such as `1.`, counts for nothing.
    fn of(text: &str) -> Open {
        let mut open = Open::default();
        let mut from = 0;
        loop {
            open.end = from;
            let rest = &text[from..];
            let error = match Tokens::new(rest, Mode::Statements) {
                Ok(tokens) => {
                    open.read(tokens, text, from);
                    let end = open.end;
                    if let Some(Token::Rationale(_)) = open.last
                        && !text[end..].contains('\n')
                    {
                        let line = text[..end].rfind('\n').map_or(0, |n| n + 1);
                        open.inside = text[line..].find("///").map(|n| line + n);
                        return open;
                    }
                    // Only spaces and comments follow the last token.
                    let line = text[end..].rfind('\n').map_or(end, |n| end + n + 1);
                    open.inside = text[line..].find('#').map(|n| line + n);
                    return open;
                }
                Err(e) => e,
            };
            let (start, end) = (error.span().start as usize, error.span().end as usize);
            // The tokens before the malformed one, or before the string that holds it.
            let string = match Tokens::new(&rest[..start], Mode::Statements) {
                Ok(tokens) => {
                    open.read(tokens, text, from);
                    let is_open = matches!(
                        error.kind(),
                        ParseErrorKind::QuoteUnclosed | ParseErrorKind::PassageOpen { .. }
                    );
                    is_open.then_some(start)
                }
                Err(string) => {
                    let start = string.span().start as usize;
                    if let Ok(tokens) = Tokens::new(&rest[..start], Mode::Statements) {
                        open.read(tokens, text, from);
                    }
                    Some(start)
                }
            };
            open.inside = string.map(|s| from + s);
            if string.is_some() || end == 0 {
                return open;
            }
            open.last = None;
            from += end;
        }
    }

    /// Reads `tokens`, whose text begins at the byte `from` of `text`.
    fn read(&mut self, mut tokens: Tokens, text: &str, from: usize) {
        loop {
            let (token, at) = tokens.next();
            match &token {
                Token::End => return,
                Token::Punctuation("(" | "[" | "{" | "#[") => {
                    // The last character, which is the bracket of `#[`.
                    self.brackets.push(from + at.end as usize - 1);
                }
                Token::Punctuation(closing @ (")" | "]" | "}")) => match self.brackets.pop() {
                    Some(opening) => {
                        let is_pair = |(o, c): &(char, char)| {
                            text[opening..].starts_with(*o) && closing.starts_with(*c)
                        };
                        if PAIRS.iter().any(is_pair) {
                            self.pairs.push((opening, from + at.start as usize));
                        }
                    }
                    None => self.closers += 1,
                },
                _ => {}
            }
            self.end = from + at.end as usize;
            self.last = Some(token);
        }
    }

    /// Whether the text goes on after its last token: it ends in an opening bracket, a
    /// comma, a colon, `=`, or an operator.
    fn goes_on(&self) -> bool {
        self.last.as_ref().is_some_and(|t| {
            let marks = ["(", "[", "{", "#[", ",", ":", "=", "|>"];
            is_infix(t) || marks.iter().any(|m| t.is(m))
        })
    }
}

/// The spaces at the start of the line of `text` that holds the byte `at`.
fn indentation(text: &str, at: usize) -> usize {
    let line = text[..at].rfind('\n').map_or(0, |n| n + 1);
    text[line..].bytes().take_while(|b| *b == b' ').count()
}

/// Whether a bracket or a quote, typed at `cursor`, takes its closing half
/// along: not in a string, a name in backticks, a comment, or a passage of prose, not
/// directly before a name, a number, or a quote, which it would open, and not after two
/// quotes that begin a line, where a third one begins a passage.
pub fn takes_closing_half(text: &str, cursor: usize) -> bool {
    let next = text[cursor..].chars().next();
    let begins = |c: char| c.is_alphanumeric() || matches!(c, '_' | '@' | '"' | '`');
    let line = text[..cursor].rsplit('\n').next().unwrap_or_default();
    !next.is_some_and(begins)
        && line.trim_start() != "\"\""
        && Open::of(&text[..cursor]).inside.is_none()
}

/// `(text, completion) -> (place, closing)`: the part of `text` that a completion replaces,
/// with a bracket after it that serves as the one of its function, and the closing half
/// that follows the cursor: `)` for a function, and `"` for a directory that opens a string.
pub fn completion_place(text: &str, completion: &Completion) -> (SourceSpan, Option<char>) {
    let (mut at, new) = (completion.at, &completion.text);
    let end = at.end as usize;
    let is_function = new.ends_with('(');
    if is_function && text[end..].starts_with('(') {
        at.end += 1;
        return (at, None);
    }
    let half = if is_function { ')' } else { '"' };
    let opens = || {
        let before = [&text[..at.start as usize], new].concat();
        is_function || Open::of(&before).inside.is_some()
    };
    let closing = (takes_closing_half(text, end) && opens()).then_some(half);
    (at, closing)
}

/// Whether `closing`, typed directly before the same character, moves the cursor over it:
/// a quote that ends the string at the cursor, and a bracket that every open one before
/// the cursor has after it. Of `((a‸)`, the closing bracket is the outer one's.
pub fn is_typed_over(text: &str, cursor: usize, closing: char) -> bool {
    let (before, after) = text.split_at(cursor);
    let open = Open::of(before);
    match open.inside {
        Some(at) => {
            text[at..].starts_with(closing)
                && matches!(closing, '"' | '`')
                && Open::of(&[before, closing.encode_utf8(&mut [0; 4])].concat())
                    .inside
                    .is_none()
        }
        None => !matches!(closing, '"' | '`') && open.brackets.len() <= Open::of(after).closers,
    }
}

/// Whether the character after `cursor` is the quote that ends the string, or the name in
/// backticks, that the cursor stands in.
pub fn is_closed(text: &str, cursor: usize) -> bool {
    let next = text[cursor..].chars().next();
    next.is_some_and(|c| matches!(c, '"' | '`') && is_typed_over(text, cursor, c))
}

/// The places of the bracket at `cursor` and of its other half, in their order: of the
/// bracket directly before the cursor, or else of the one directly after it. `None`
/// without such a bracket, and for one that has no other half or stands in a string, a
/// name in backticks, or a comment.
pub fn matching_bracket(text: &str, cursor: usize) -> Option<(usize, usize)> {
    let pairs = Open::of(text).pairs;
    let of = |at: usize| pairs.iter().find(|(o, c)| *o == at || *c == at).copied();
    cursor.checked_sub(1).and_then(of).or_else(|| of(cursor))
}

/// Whether the removal of the opening half directly before `cursor` takes the closing
/// half after it along: two halves inside a string are two characters of it.
pub fn is_removed_as_pair(text: &str, cursor: usize) -> bool {
    let inside = Open::of(&text[..cursor]).inside;
    inside.is_none_or(|at| at + 1 == cursor)
}

/// Whether the key Enter at `cursor` of a text whose statements are whole starts a new
/// line: only closing brackets follow, and the text before them goes on, as in
/// `set({a: 1,‸})`.
pub fn is_open_before_closers(text: &str, cursor: usize) -> bool {
    let (before, after) = text.split_at(cursor);
    let is_closer = |c: char| matches!(c, ')' | ']' | '}') || c.is_whitespace();
    let open = Open::of(before);
    after.contains([')', ']', '}'])
        && after.chars().all(is_closer)
        && open.inside.is_none()
        && open.goes_on()
}

/// `(text, cursor) -> (inserted, moved)`: the text of a new line at `cursor`, with its
/// indentation, and the bytes of it before the cursor. The line stands one step after the
/// line of the innermost open bracket, and one step more after an operator or a `|>`, as
/// the formatter lays a statement out.
/// Between a bracket and its closing half, `{‸}`, the closing half takes a line of its
/// own, at the indentation of the line that opens it. A line inside a string has none.
pub fn new_line(text: &str, cursor: usize) -> (String, usize) {
    let (before, after) = text.split_at(cursor);
    let open = Open::of(before);
    // A comment and a line of `///` end with their line.
    let in_string = (open.inside).is_some_and(|at| !text[at..].starts_with(['#', '/']));
    let bracket = open.brackets.last().filter(|_| !in_string);
    let of_bracket = bracket.map(|at| indentation(text, *at));
    // The first line of the parts in a bracket, `join(labs |>`, holds no whole part.
    let ends_line = |at: &usize| before[*at + 1..].split('\n').next().is_some_and(is_blank);
    let goes_on = |t: &Token| t.is("|>") || is_infix(t);
    let is_continued =
        !in_string && bracket.is_none_or(ends_line) && open.last.as_ref().is_some_and(goes_on);
    let step = if is_continued { STEP } else { 0 };
    let spaces = of_bracket.map_or(0, |line| line + STEP) + step;
    let mut inserted = ["\n", &" ".repeat(spaces)].concat();
    let moved = inserted.len();
    if let (Some(at), Some(line)) = (bracket, of_bracket)
        && before[*at + 1..].trim().is_empty()
        && PAIRS
            .iter()
            .any(|(o, c)| text[*at..].starts_with(*o) && after.starts_with(*c))
    {
        inserted += "\n";
        inserted += &" ".repeat(line);
    }
    (inserted, moved)
}

/// The spaces before `cursor` that a closing bracket, typed as the first character of its
/// line, removes: those after the indentation of the line that opens it.
pub fn step_of_closer(text: &str, cursor: usize) -> usize {
    let before = &text[..cursor];
    let spaces = leading(before);
    match Open::of(before) {
        Open {
            brackets,
            inside: None,
            ..
        } if spaces > 0 => match brackets.last() {
            Some(at) => spaces.saturating_sub(indentation(text, *at)),
            None => 0,
        },
        _ => 0,
    }
}

/// The spaces before `cursor` that the key Backspace removes at once: those of one step,
/// where only spaces stand before the cursor in its line, and otherwise none.
pub fn step_of_backspace(text: &str, cursor: usize) -> usize {
    match leading(&text[..cursor]) {
        0 => 0,
        spaces => match spaces % STEP {
            0 => STEP,
            over => over,
        },
    }
}

/// Whether `line` holds no code.
fn is_blank(line: &str) -> bool {
    let line = line.trim_start();
    line.is_empty() || line.starts_with('#')
}

/// The spaces of the last line of `before`, where it holds nothing else.
fn leading(before: &str) -> usize {
    let line = before.rsplit('\n').next().unwrap_or_default();
    match line.bytes().all(|b| b == b' ') {
        true => line.len(),
        false => 0,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Session;

    /// The cursor stands where `‸` is, and the first completion that begins with the second
    /// text is taken.
    #[test]
    fn a_completion_closes_what_it_opens() {
        for (marked, new, expected) in [
            ("filt‸", "filter", "filter(‸)"),
            ("filt‸(crp > 1)", "filter", "filter(‸crp > 1)"),
            ("filt‸ labs", "filter", "filter(‸) labs"),
            (
                "x |> filter(is_mis‸)",
                "is_missing",
                "x |> filter(is_missing(‸))",
            ),
            ("filt‸labs", "filter", "filter(‸labs"),
            ("cutoff = 1\ncut‸", "cutoff", "cutoff = 1\ncutoff‸"),
        ] {
            let (text, cursor) = at(marked);
            let mut session = Session::new();
            session
                .run("cutoff = 1", &mut crate::Transcript::default())
                .unwrap();
            let found = session.completions(&text, cursor);
            let one = found
                .iter()
                .find(|c| c.text.starts_with(new))
                .expect(marked);
            assert_eq!(taken(&text, one), expected);
        }
        let of = |text: &str, new: &str, start: u32, end: u32| {
            let at = SourceSpan { start, end };
            let (text_, about) = (new.to_string(), String::new());
            taken(
                text,
                &Completion {
                    text: text_,
                    at,
                    about,
                },
            )
        };
        assert_eq!(
            of("read_table()", "\"data/", 11, 11),
            "read_table(\"data/‸\")"
        );
        assert_eq!(
            of("read_table(\"da\")", "\"data/", 11, 14),
            "read_table(\"data/‸\")"
        );
        assert_eq!(
            of("read_table()", "\"a.csv\"", 11, 11),
            "read_table(\"a.csv\"‸)"
        );
        assert_eq!(
            of("read_table(\"a\")", "\"a.csv\"", 11, 14),
            "read_table(\"a.csv\"‸)"
        );
    }

    /// `text` with `completion` in its place, and the cursor as `‸`.
    fn taken(text: &str, completion: &Completion) -> String {
        let (at, closing) = completion_place(text, completion);
        let closing = closing.map(String::from).unwrap_or_default();
        let (before, after) = (&text[..at.start as usize], &text[at.end as usize..]);
        [before, &completion.text, "‸", &closing, after].concat()
    }

    /// The text and the cursor that `‸` marks in `marked`.
    fn at(marked: &str) -> (String, usize) {
        let cursor = marked.find('‸').expect(marked);
        (marked.replace('‸', ""), cursor)
    }

    #[test]
    fn a_bracket_is_closed_but_in_a_string_and_before_a_name() {
        for (marked, expected) in [
            ("‸", true),
            ("filter‸", true),
            ("f(‸)", true),
            ("f(\"a\", ‸)", true),
            ("a = 1. ‸", true),
            ("‸ a", true),
            ("a # (\n‸", true),
            ("‸a", false),
            ("‸10", false),
            ("‸@a", false),
            ("‸\"a\"", false),
            ("‸`a b`", false),
            ("\"a‸", false),
            ("\"a‸\"", false),
            ("\"\\q ‸", false),
            ("`a ‸", false),
            ("a # it‸", false),
            ("a\n/// it ‸", false),
            ("/// it\n‸", true),
            ("\"\"‸", false),
            ("a\n  \"\"‸", false),
            ("a = \"\"‸", true),
            ("\"\"\"\nthe ‸", false),
            ("\"\"\"\nthe\n\"\"\"\n‸", true),
        ] {
            let (text, cursor) = at(marked);
            assert_eq!(takes_closing_half(&text, cursor), expected, "{marked}");
        }
    }

    #[test]
    fn a_closing_half_is_typed_over_where_it_ends_what_is_open() {
        for (marked, closing, expected) in [
            ("f(‸)", ')', true),
            ("f((a‸)", ')', false),
            ("f((a‸))", ')', true),
            ("f([a‸])", ']', true),
            ("f({a: 1‸\n})", '}', true),
            ("f(\"(‸)", ')', false),
            ("\"a‸\"", '"', true),
            ("\"a\\‸\"", '"', false),
            ("‸\"a\"", '"', false),
            ("`a‸`", '`', true),
            ("\"a‸`", '`', false),
        ] {
            let (text, cursor) = at(marked);
            let found = is_typed_over(&text, cursor, closing);
            assert_eq!(found, expected, "{marked}");
        }
    }

    #[test]
    fn a_pair_is_removed_whole_but_in_a_string() {
        for (marked, expected) in [("f(‸)", true), ("\"‸\"", true), ("\"(‸)\"", false)] {
            let (text, cursor) = at(marked);
            assert_eq!(is_removed_as_pair(&text, cursor), expected, "{marked}");
        }
    }

    #[test]
    fn enter_opens_a_line_where_the_text_goes_on_before_closers() {
        for (marked, expected) in [
            ("inspect(‸)", true),
            ("set({a: 1,‸})", true),
            ("set({a:‸ })", true),
            ("f(a +‸)", true),
            ("f(a in‸)", true),
            ("f(a |>‸)", true),
            ("f({‸\n})", true),
            ("inspect()‸", false),
            ("f(a‸)", false),
            ("f(‸a)", false),
            ("f(\"a,‸\")", false),
            ("a +‸", false),
        ] {
            let (text, cursor) = at(marked);
            assert_eq!(is_open_before_closers(&text, cursor), expected, "{marked}");
        }
    }

    #[test]
    fn a_new_line_stands_a_step_after_the_line_that_opens_it() {
        for (marked, expected) in [
            ("a‸", "a\n‸"),
            ("/// a (‸", "/// a (\n‸"),
            ("labs |>‸", "labs |>\n  ‸"),
            ("labs |>\n  filter(a) |>‸", "labs |>\n  filter(a) |>\n  ‸"),
            ("labs |>\n  filter(a)‸", "labs |>\n  filter(a)\n‸"),
            ("labs |> set({‸})", "labs |> set({\n  ‸\n})"),
            ("labs |> set({a: 1,‸})", "labs |> set({a: 1,\n  ‸})"),
            ("labs |>\n  set({‸})", "labs |>\n  set({\n    ‸\n  })"),
            ("labs |>\n  join(b |>‸)", "labs |>\n  join(b |>\n    ‸)"),
            ("f(\n  a,‸\n)", "f(\n  a,\n  ‸\n)"),
            ("f(\")\",‸", "f(\")\",\n  ‸"),
            ("f(a, # one (‸", "f(a, # one (\n  ‸"),
            ("f(\"a‸", "f(\"a\n‸"),
        ] {
            let (text, cursor) = at(marked);
            let (inserted, moved) = new_line(&text, cursor);
            let (before, after) = text.split_at(cursor);
            let (left, right) = inserted.split_at(moved);
            assert_eq!(format!("{before}{left}‸{right}{after}"), expected);
        }
    }

    #[test]
    fn a_closer_and_backspace_step_back_in_the_leading_spaces() {
        for (marked, closer, backspace) in [
            ("f(\n  ‸", 2, 2),
            ("labs |>\n  set({\n    ‸", 2, 2),
            ("f(\n   ‸", 3, 1),
            ("f(\n‸", 0, 0),
            ("f(\n  a‸", 0, 0),
            ("labs |>\n  ‸", 0, 2),
        ] {
            let (text, cursor) = at(marked);
            assert_eq!(step_of_closer(&text, cursor), closer, "{marked}");
            assert_eq!(step_of_backspace(&text, cursor), backspace, "{marked}");
        }
    }

    /// The places of the bracket at `‸` and of its other half.
    #[test]
    fn a_bracket_finds_its_other_half() {
        let marks = |text: &str| {
            let (text, cursor) = at(text);
            matching_bracket(&text, cursor)
        };
        assert_eq!(marks("f(‸[{a}])"), Some((1, 7)));
        assert_eq!(marks("f([‸{a}])"), Some((2, 6)));
        assert_eq!(marks("f([{a‸}])"), Some((3, 5)));
        assert_eq!(marks("f([{a}‸])"), Some((3, 5)));
        assert_eq!(marks("f(‸)"), Some((1, 2)));
        assert_eq!(marks("f‸()"), Some((1, 2)));
        assert_eq!(marks("a = [\n  (1),\n  2\n]‸"), Some((4, 17)));
        for text in [
            "f(‸",
            "a‸ + b",
            "(]‸",
            "\"(‸)\"",
            "`(‸)`",
            "a # (‸)",
            "\"‸a\"",
            "a ‸|> f",
        ] {
            assert_eq!(marks(text), None, "{text}");
        }
        assert_eq!(marks("(\")\", `)`, # )\n)‸"), Some((0, 15)));
    }
}
