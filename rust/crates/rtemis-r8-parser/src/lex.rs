//! The lexer of r8's text: the tokens of a text over its bytes, each with its
//! place in the text, and the refusal of a malformed token: a number, a
//! string, a name in backticks, or a character outside the text's tokens.
//!
//! [`Mode::Expression`] reads the text of one expression, where a line's end
//! is a space. [`Mode::Statements`] reads statements and declarations: it adds
//! `|>`, `:`, `#[`, a comment from `#` to the line's end, a passage of prose between two
//! lines of `"""`, the description of a declaration after `///`, and the end of a line, which it gives outside
//! brackets alone, between the statements in the braces of a `workflow`, between the rules
//! in those of a block `rules`, and between the conditions in those of an `assert`. An operator at the end of a line does not join the next
//! line here, since the `>` of `vec<double>` ends one: the parser of
//! expressions passes over a line's end where an operand must follow.

use crate::Operator;
use crate::error::{ParseError, ParseErrorKind, TokenFound};

/// A half-open range of byte offsets into the text.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SourceSpan {
    /// The offset of the first byte.
    pub start: u32,
    /// The offset after the last byte.
    pub end: u32,
}

impl SourceSpan {
    /// The span from this one's start to `other`'s end.
    pub(super) fn to(self, other: SourceSpan) -> SourceSpan {
        SourceSpan {
            start: self.start,
            end: other.end,
        }
    }
}

/// A result of the lexer or the parser.
pub(super) type Parse<T> = Result<T, ParseError>;

/// What a text holds, which decides its tokens.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Mode {
    /// One expression, such as the text of a rule.
    Expression,
    /// Statements and declarations, each to the end of its line.
    Statements,
}

/// A token of the text. A reader of the tokens handles every variant, so a further
/// one is a breaking change.
#[derive(Debug, Clone, PartialEq)]
pub enum Token {
    /// A number's text and whether it is a double.
    Number(String, bool),
    /// A string, its escapes read.
    String(String),
    /// A bare name or a reserved word.
    Name(String),
    /// A name in backticks, its escapes read.
    QuotedName(String),
    /// An operator or a bracket.
    Punctuation(&'static str),
    /// The text after `///`, the rationale of the name that the next statement defines, to the
    /// end of its line, without the one space after the slashes.
    Rationale(String),
    /// The end of a line outside brackets, or directly within the braces of a
    /// `workflow`, of an `assert`, or of the block `rules` of a declaration. A line that holds a comment alone, a line of
    /// a passage of prose, or a line of `///` has none, and an empty line has its own.
    LineEnd,
    /// The end of the text.
    End,
}

impl Token {
    /// The token as a refusal names it.
    pub fn found(&self) -> TokenFound {
        match self {
            Token::Number(..) => TokenFound::Number,
            Token::String(_) => TokenFound::String,
            Token::Name(n) | Token::QuotedName(n) => TokenFound::Name(n.as_str().into()),
            Token::Punctuation(p) => TokenFound::Punctuation(p),
            Token::Rationale(_) => TokenFound::Rationale,
            Token::LineEnd => TokenFound::EndOfLine,
            Token::End => TokenFound::EndOfText,
        }
    }

    /// Whether the token is the operator, the bracket, or the bare word `p`.
    pub fn is(&self, p: &str) -> bool {
        matches!(self, Token::Punctuation(q) if *q == p) || matches!(self, Token::Name(n) if n == p)
    }
}

/// The operators and brackets, each before its prefixes.
const PUNCT: &[&str] = &[
    "==", "!=", "<=", ">=", "&&", "||", "??", "::", "<", ">", "+", "-", "*", "/", "%", "^", "!",
    "=", "(", ")", "[", "]", "{", "}", ",", ".", "@", "|>",
];

/// The operators and brackets that statements add, tried after [`PUNCT`], so
/// that `::` is one token.
const STATEMENT_PUNCT: &[&str] = &["#[", ":"];

/// The arrow before the type of a result, tried before [`PUNCT`] in statements.
const ARROW: &str = "->";

/// The bar on each side of the parameter of a closure, tried last, so that `||` and
/// `|>` are one token each.
const BAR: &str = "|";

fn span(start: usize, end: usize) -> SourceSpan {
    // The text's length fits in `u32`, checked by `lex()`.
    SourceSpan {
        start: start as u32,
        end: end as u32,
    }
}

/// The tokens of `text` in `mode`, each with its place, ending in
/// [`Token::End`], or the refusal of its first malformed token.
pub(super) fn lex(text: &str, mode: Mode) -> Parse<Vec<(Token, SourceSpan)>> {
    if u32::try_from(text.len()).is_err() {
        let at = SourceSpan { start: 0, end: 0 };
        return Err(ParseError::new(ParseErrorKind::TextTooLong, at));
    }
    let b = text.as_bytes();
    let statements = mode == Mode::Statements;
    let line_end = |from: usize| text[from..].find('\n').map_or(b.len(), |n| from + n);
    let mut out: Vec<(Token, SourceSpan)> = Vec::new();
    // The brackets that are open, each with whether it holds statements, and whether the
    // line holds a comment alone.
    let mut open: Vec<bool> = Vec::new();
    // The token `workflow` or `assert` of a statement whose braces are not open yet.
    let mut declaration = None;
    let mut comment_alone = false;
    let mut i = 0;
    while i < b.len() {
        let c = b[i];
        let start = i;
        if matches!(c, b' ' | b'\t' | b'\n' | b'\r') {
            i += 1;
            let ends_line = open.last().is_none_or(|holds_statements| *holds_statements);
            if c == b'\n' && statements && ends_line && !comment_alone {
                out.push((Token::LineEnd, span(start, i)));
            }
            comment_alone &= c != b'\n';
            continue;
        }
        if statements && c == b'#' && b.get(i + 1) != Some(&b'[') {
            let line_start = text[..i].rfind('\n').map_or(0, |n| n + 1);
            comment_alone = text[line_start..i].trim().is_empty();
            i = line_end(i);
            continue;
        }
        if statements && text[i..].starts_with(FENCE) {
            let line_start = text[..i].rfind('\n').map_or(0, |n| n + 1);
            let is_between = open.last().is_none_or(|holds_statements| *holds_statements)
                && text[line_start..i].trim().is_empty();
            i = passage(text, i, is_between)?;
            comment_alone = true;
            continue;
        }
        let tok = if statements && text[i..].starts_with("///") {
            let end = line_end(i);
            let words = &text[i + 3..end];
            let words = words.strip_prefix(' ').unwrap_or(words).trim_end();
            // The token ends with its text, and its line with the token.
            i = (end + 1).min(b.len());
            let at = span(start, start + text[start..end].trim_end().len());
            out.push((Token::Rationale(words.to_string()), at));
            continue;
        } else if text[i..].starts_with("//") {
            return Err(refusal(ParseErrorKind::SlashesDoubled, start, i + 2));
        } else if c.is_ascii_digit() {
            let digits = |i: &mut usize| {
                let s = *i;
                while *i < b.len() && b[*i].is_ascii_digit() {
                    *i += 1;
                }
                *i > s
            };
            digits(&mut i);
            if let Some((kind, end)) = of_other_base(&text[start..]) {
                return Err(refusal(kind, start, start + end));
            }
            if c == b'0' && i - start > 1 {
                return Err(refusal(ParseErrorKind::LeadingZero, start, i));
            }
            let mut double = false;
            if i < b.len() && b[i] == b'.' {
                i += 1;
                double = true;
                if !digits(&mut i) {
                    return Err(refusal(ParseErrorKind::FractionDigitsMissing, start, i));
                }
            }
            if i < b.len() && matches!(b[i], b'e' | b'E') {
                i += 1;
                double = true;
                if i < b.len() && matches!(b[i], b'+' | b'-') {
                    i += 1;
                }
                if !digits(&mut i) {
                    return Err(refusal(ParseErrorKind::ExponentDigitsMissing, start, i));
                }
            }
            if i < b.len() && (b[i].is_ascii_alphanumeric() || b[i] == b'_' || b[i] == b'.') {
                return Err(refusal(ParseErrorKind::NumberSuffixed, start, i + 1));
            }
            Token::Number(text[start..i].to_string(), double)
        } else if c.is_ascii_alphabetic() || c == b'_' {
            while i < b.len() && (b[i].is_ascii_alphanumeric() || b[i] == b'_') {
                i += 1;
            }
            Token::Name(text[start..i].to_string())
        } else if c == b'"' || c == b'`' {
            let (s, end) = quoted(text, start)?;
            i = end;
            if c == b'"' {
                Token::String(s)
            } else {
                Token::QuotedName(s)
            }
        } else if c == b'.' && b.get(i + 1).is_some_and(u8::is_ascii_digit) {
            return Err(refusal(ParseErrorKind::LeadingDigitMissing, start, i + 1));
        } else if let Some(p) = statements
            .then_some(&ARROW)
            .into_iter()
            .chain(PUNCT)
            .chain(STATEMENT_PUNCT.iter().filter(|_| statements))
            .chain([&BAR])
            .find(|p| text[i..].starts_with(**p))
        {
            i += p.len();
            match *p {
                "(" | "[" | "{" | "#[" => {
                    // `workflow name`, `assert name`, and `assert` alone.
                    let is_named = |at: usize| match &out[at..] {
                        [(word, _)] => word.is(ASSERT),
                        [(word, _), (Token::Name(_), _), rest @ ..] => {
                            !word.is(ASSERT) || rest.is_empty()
                        }
                        _ => false,
                    };
                    let is_body = *p == "{" && open.is_empty();
                    let is_of_steps = is_body && declaration.take().is_some_and(is_named);
                    open.push(is_of_steps || *p == "{" && !open.is_empty() && follows_rules(&out));
                }
                ")" | "]" | "}" => {
                    open.pop();
                }
                _ => {}
            }
            Token::Punctuation(p)
        } else {
            let ch = text[i..].chars().next().map_or(1, char::len_utf8);
            let kind = match c {
                b'&' => ParseErrorKind::LogicalOperatorIncomplete { op: Operator::And },
                _ => ParseErrorKind::CharacterUnexpected,
            };
            return Err(refusal(kind, start, i + ch));
        };
        let begins_line = matches!(
            out.last(),
            None | Some((Token::LineEnd | Token::Rationale(_), _))
        );
        // The type of the result and the braces may stand on lines of their own.
        if statements && open.is_empty() && begins_line && !tok.is(ARROW) {
            declaration = (tok.is("workflow") || tok.is(ASSERT)).then_some(out.len());
        }
        out.push((tok, span(start, i)));
    }
    out.push((Token::End, span(b.len(), b.len())));
    Ok(out)
}

/// The word before the braces of an assertion, or before the name of the table that it tests.
const ASSERT: &str = "assert";

/// Whether `tokens` end in the word `rules` where a member of a declaration begins, whose
/// braces hold one rule on each line.
fn follows_rules(tokens: &[(Token, SourceSpan)]) -> bool {
    let [.., (before, _), (word, _)] = tokens else {
        return false;
    };
    word.is("rules") && (before.is("{") || before.is(",") || matches!(before, Token::Rationale(_)))
}

/// The least mark of a passage of prose, which stands alone on the line before it and on the
/// line after it. More quotes make a mark too, so that a passage can hold a line of three.
const FENCE: &str = "\"\"\"";

/// The count of the quotes of `line` where it is the mark of a passage, `None` for another.
fn fence(line: &str) -> Option<usize> {
    let line = line.trim();
    let is_mark = line.starts_with(FENCE) && line.bytes().all(|c| c == b'"');
    is_mark.then_some(line.len())
}

/// The offset after the mark that ends the passage of prose whose first mark is at `start`.
/// `is_between` states that the line stands between two statements.
fn passage(text: &str, start: usize, is_between: bool) -> Parse<usize> {
    let first = text[start..]
        .split_inclusive('\n')
        .next()
        .unwrap_or_default();
    let Some(quotes) = fence(first).filter(|_| is_between) else {
        let end = start + first.trim_end().len();
        return Err(refusal(ParseErrorKind::PassageMisplaced, start, end));
    };
    if let Some(length) = passage_length(&text[start..]) {
        return Ok(start + length);
    }
    let marks = text.lines().enumerate().filter(|(_, l)| fence(l).is_some());
    let lines = marks.map(|(n, _)| n as u32 + 1).collect();
    let quotes = quotes as u32;
    let kind = ParseErrorKind::PassageOpen { quotes, lines };
    Err(refusal(kind, start, text.len()))
}

/// The length of the passage of prose at the start of `text`, its marks included; `None` where
/// no passage begins there, or it has no end.
pub fn passage_length(text: &str) -> Option<usize> {
    let mut lines = text.split_inclusive('\n');
    let first = lines.next()?;
    let quotes = fence(first).filter(|_| first.starts_with('"'))?;
    let mut at = first.len();
    for line in lines {
        if fence(line) == Some(quotes) {
            return Some(at + line.trim_end().len());
        }
        at += line.len();
    }
    None
}

/// What stands between two tokens of statements beside spaces and the ends of lines.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Aside {
    /// A comment, from its `#` to the end of its line.
    Comment,
    /// A line of `///`, from its marks to its end.
    Rationale,
    /// A passage of prose with the marks around it.
    Passage,
}

/// `text between two tokens -> asides`: each comment, each line of `///`, and each passage
/// of prose of `gap`, in order, with its place there. No other text stands between two
/// statements.
pub fn asides(gap: &str) -> Vec<(Aside, std::ops::Range<usize>)> {
    let mut found = Vec::new();
    let mut at = 0;
    while let Some(n) = gap[at..].find(['#', '/', '"']) {
        let start = at + n;
        let line = gap[start..].lines().next().unwrap_or_default().trim_end();
        let (aside, length) = match passage_length(&gap[start..]) {
            Some(length) => (Aside::Passage, length),
            None if line.starts_with('/') => (Aside::Rationale, line.len()),
            None => (Aside::Comment, line.len()),
        };
        at = start + length;
        found.push((aside, start..at));
    }
    found
}

/// The text of the string or the name in backticks at `start`, and the offset
/// after its closing quote.
fn quoted(text: &str, start: usize) -> Parse<(String, usize)> {
    let quote = text.as_bytes()[start] as char;
    let mut out = String::new();
    let mut chars = text[start + 1..]
        .char_indices()
        .map(|(k, c)| (start + 1 + k, c));
    let bad = |kind: ParseErrorKind, at: usize, len: usize| refusal(kind, at, at + len);
    while let Some((k, c)) = chars.next() {
        match c {
            c if c == quote => return Ok((out, k + 1)),
            '\\' => {
                let Some((_, e)) = chars.next() else { break };
                let one = match (quote, e) {
                    (_, '\\') => '\\',
                    (q, e) if e == q => q,
                    ('"', 'n') => '\n',
                    ('"', 'r') => '\r',
                    ('"', 't') => '\t',
                    ('"', '0') => '\0',
                    ('"', 'u') => {
                        let rest = &text[k + 2..];
                        let close = rest.find('}').filter(|_| rest.starts_with('{'));
                        let scalar = close
                            .and_then(|c| {
                                u32::from_str_radix(&rest[1..c], 16)
                                    .ok()
                                    .filter(|_| (2..=7).contains(&c))
                            })
                            .and_then(char::from_u32);
                        let (Some(c), Some(close)) = (scalar, close) else {
                            return Err(bad(ParseErrorKind::UnicodeEscapeInvalid, k, 2));
                        };
                        for _ in 0..=close {
                            chars.next();
                        }
                        c
                    }
                    _ => {
                        let in_name = quote == '`';
                        let kind = ParseErrorKind::EscapeInvalid { in_name };
                        return Err(bad(kind, k, 1 + e.len_utf8()));
                    }
                };
                out.push(one);
            }
            c if c.is_control() => {
                return Err(bad(
                    ParseErrorKind::ControlCharacterUnescaped {
                        in_name: quote == '`',
                    },
                    k,
                    c.len_utf8(),
                ));
            }
            c => out.push(c),
        }
    }
    Err(refusal(ParseErrorKind::QuoteUnclosed, start, text.len()))
}

/// The refusal `kind` of the bytes from `start` to `end`.
fn refusal(kind: ParseErrorKind, start: usize, end: usize) -> ParseError {
    ParseError::new(kind, span(start, end))
}

/// The number in base 2, 8, or 16 with which `text` starts, `0x10`, and its length;
/// `None` for another text, `0xyz` among them. R's integer `0x10L` is one.
fn of_other_base(text: &str) -> Option<(ParseErrorKind, usize)> {
    let is_part = |c: char| c.is_ascii_alphanumeric() || c == '_' || c == '.';
    let word = &text[..text.find(|c| !is_part(c)).unwrap_or(text.len())];
    let base = match word.get(..2)? {
        "0x" | "0X" => 16,
        "0b" | "0B" => 2,
        "0o" | "0O" => 8,
        _ => return None,
    };
    let digits = word[2..].strip_suffix('L').unwrap_or(&word[2..]);
    if digits.is_empty() || !digits.chars().all(|c| c.is_digit(base)) {
        return None;
    }
    let value = i32::from_str_radix(digits, base).ok();
    Some((
        ParseErrorKind::NumberOfOtherBase { base, value },
        word.len(),
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn toks(text: &str) -> Vec<Token> {
        lex(text, Mode::Expression)
            .expect(text)
            .into_iter()
            .map(|(t, _)| t)
            .collect()
    }

    fn refuses(text: &str) -> SourceSpan {
        let e = lex(text, Mode::Expression).expect_err(text);
        assert_eq!(e.kind().code(), "rule_syntax", "{text}: {:?}", e.kind());
        e.span()
    }

    #[test]
    fn lexes_each_kind_of_token_with_its_place() {
        let out = lex("a1 <= 2.5e-3 `p q`(\"x\")", Mode::Expression).expect("tokens");
        assert_eq!(
            out,
            vec![
                (Token::Name("a1".into()), span(0, 2)),
                (Token::Punctuation("<="), span(3, 5)),
                (Token::Number("2.5e-3".into(), true), span(6, 12)),
                (Token::QuotedName("p q".into()), span(13, 18)),
                (Token::Punctuation("("), span(18, 19)),
                (Token::String("x".into()), span(19, 22)),
                (Token::Punctuation(")"), span(22, 23)),
                (Token::End, span(23, 23)),
            ]
        );
        assert!(out[0].0.is("a1") && out[1].0.is("<=") && !out[3].0.is("p q"));
        assert_eq!(out[0].1.to(out[1].1), span(0, 5));
        assert_eq!(out[3].0.found(), TokenFound::Name("p q".into()));
        assert_eq!(
            toks("10 1E2 a::b"),
            vec![
                Token::Number("10".into(), false),
                Token::Number("1E2".into(), true),
                Token::Name("a".into()),
                Token::Punctuation("::"),
                Token::Name("b".into()),
                Token::End,
            ]
        );
        assert_eq!(toks(" \t\n\r"), vec![Token::End]);
    }

    #[test]
    fn reads_the_escapes_of_strings_and_names() {
        assert_eq!(
            toks(r#""a\n\r\t\\\"\0\u{1F600}""#),
            vec![Token::String("a\n\r\t\\\"\0\u{1F600}".into()), Token::End]
        );
        assert_eq!(
            toks(r"`a\`b\\`"),
            vec![Token::QuotedName("a`b\\".into()), Token::End]
        );
    }

    #[test]
    fn refuses_each_malformed_token_at_its_place() {
        for (text, start, end) in [
            ("01", 0, 2),
            ("1.", 0, 2),
            ("1e", 0, 2),
            ("1e+", 0, 3),
            ("1_000", 0, 2),
            ("0x10", 0, 4),
            ("0xyz", 0, 2),
            (".5", 0, 1),
            ("a & b", 2, 3),
            ("a $ b", 2, 3),
            ("a // b", 2, 4),
            ("a # b", 2, 3),
            ("a: b", 1, 2),
            ("a \u{e9}", 2, 4),
            ("\"a", 0, 2),
            ("\"\\x41\"", 1, 3),
            ("\"\\u{110000}\"", 1, 3),
            ("\"\\u{}\"", 1, 3),
            ("\"a\u{1}\"", 2, 3),
            ("`a\\n`", 2, 4),
        ] {
            assert_eq!(refuses(text), span(start, end), "{text}");
        }
    }

    fn statements(text: &str) -> Vec<Token> {
        let toks = lex(text, Mode::Statements).expect(text);
        toks.into_iter().map(|(t, _)| t).collect()
    }

    fn name(n: &str) -> Token {
        Token::Name(n.into())
    }

    /// A passage of prose is no token and ends no line, and its mark has as many quotes at
    /// its end as at its start.
    #[test]
    fn a_passage_of_prose_stands_between_statements() {
        let one = || vec![name("a"), Token::LineEnd, name("b"), Token::End];
        for text in [
            "a\n\"\"\"\nThe b's, it says \"x\" # y.\n\"\"\"\nb",
            "a\n  \"\"\"  \r\nb = (\r\n  \"\"\"\r\nb",
            "a\n\"\"\"\"\n\"\"\"\n\"\"\"\"\nb",
            "a\n\"\"\"\n\"\"\"\nb",
        ] {
            assert_eq!(statements(text), one(), "{text}");
        }
        let refused = |text: &str| {
            let e = lex(text, Mode::Statements).expect_err(text);
            (e.kind().clone(), e.span())
        };
        let open = |quotes, lines: &[u32]| ParseErrorKind::PassageOpen {
            quotes,
            lines: lines.to_vec(),
        };
        let text = "a\n\"\"\"\nb\n\"\"\"\nc\n\"\"\"\nd";
        assert_eq!(refused(text), (open(3, &[2, 4, 6]), span(14, 19)));
        let text = "\"\"\"\"\na\n\"\"\"";
        assert_eq!(refused(text), (open(4, &[1, 3]), span(0, 10)));
        for (text, start, end) in [
            ("\"\"\"md\na\n\"\"\"", 0, 5),
            ("a = \"\"\"\nb\n\"\"\"", 4, 7),
            ("f(\n\"\"\"\nb\n\"\"\"\n)", 3, 6),
            ("\"\"\"a\"\"\"", 0, 7),
        ] {
            let kind = ParseErrorKind::PassageMisplaced;
            assert_eq!(refused(text), (kind, span(start, end)), "{text}");
        }
        assert_eq!(
            asides("  # a \n\"\"\"\n# b\n\"\"\"\n\n # \"\"\"\n/// # \"\n"),
            [
                (Aside::Comment, 2..5),
                (Aside::Passage, 7..18),
                (Aside::Comment, 21..26),
                (Aside::Rationale, 27..34)
            ]
        );
    }

    /// Statements add the pipe, the colon, and the opening of an attribute,
    /// each a token of its own beside `||`, `::`, and `[`.
    #[test]
    fn statements_have_tokens_of_their_own() {
        use Token::Punctuation as P;
        assert_eq!(
            statements("a |> b || c: d::e #[f]"),
            vec![
                name("a"),
                P("|>"),
                name("b"),
                P("||"),
                name("c"),
                P(":"),
                name("d"),
                P("::"),
                name("e"),
                P("#["),
                name("f"),
                P("]"),
                Token::End
            ]
        );
    }

    /// A line ends outside brackets alone, those of an attribute included; a
    /// comment is no token, a line of a comment alone has no end, and an empty
    /// line has its own.
    #[test]
    fn a_line_ends_outside_brackets() {
        let end = Token::LineEnd;
        assert_eq!(
            statements("a # one\n  # two\r\nb\n\nc"),
            vec![
                name("a"),
                end.clone(),
                name("b"),
                end.clone(),
                end.clone(),
                name("c"),
                Token::End
            ]
        );
        let ends = |text: &str| statements(text).iter().filter(|t| **t == end).count();
        for (text, n) in [
            ("f(\n a, # x\n b\n)\n", 1),
            ("{\n a: [\n 1\n ]\n}", 0),
            ("#[unit(\n\"mg\")\n]\na", 1),
            (")\na\n", 2),
            ("a \"#\" `#`\n", 1),
            ("s {\n a: b,\n rules {\n  c(\n)\n  d\n }\n}", 3),
            ("if rules {\n 1\n}", 0),
            ("assert labs {\n a\n f(\n)\n}\n", 4),
            ("assert {\n a\n}", 2),
            ("assert labs[a] {\n a\n}", 0),
            ("f(assert {\n a\n})", 0),
            ("x = assert {\n a\n}", 0),
            ("f(if rules {\n 1\n})", 0),
        ] {
            assert_eq!(ends(text), n, "{text}");
        }
    }

    /// `///` takes its line, which then has no end of its own, without the one space after it.
    #[test]
    fn a_line_of_slashes_is_one_token() {
        let text = "/// C-reactive \"protein # 1\r\n///  two\n///\na";
        let toks = lex(text, Mode::Statements).expect(text);
        assert_eq!(
            toks.iter().map(|(t, _)| t.clone()).collect::<Vec<_>>(),
            vec![
                Token::Rationale("C-reactive \"protein # 1".into()),
                Token::Rationale(" two".into()),
                Token::Rationale("".into()),
                name("a"),
                Token::End
            ]
        );
        assert_eq!(toks[0].1, span(0, 27));
        assert_eq!(statements("/// a").len(), 2);
    }

    /// `//` is no token of either mode, at its two characters.
    #[test]
    fn doubled_slashes_are_refused() {
        for mode in [Mode::Expression, Mode::Statements] {
            let e = lex("a //b", mode).expect_err("//");
            assert_eq!(e.kind(), &ParseErrorKind::SlashesDoubled);
            assert_eq!(e.span(), span(2, 4));
        }
    }

    #[test]
    fn a_single_ampersand_suggests_the_double() {
        let e = lex("a & b", Mode::Expression).expect_err("&");
        let op = Operator::And;
        assert_eq!(e.kind(), &ParseErrorKind::LogicalOperatorIncomplete { op });
    }
}
