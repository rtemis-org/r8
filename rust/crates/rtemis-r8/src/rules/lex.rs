//! The lexer of r8's rule text: the tokens of a text over its bytes, each with
//! its place in the text, and the refusal of a malformed token: a number, a
//! string, a name in backticks, or a character outside the text's tokens.
//! spec: R8/cleanup#aggregates-if-val-and--in-r8s-rule-text

use crate::rules::fault::{Fault, Part, Phrase, Shape, phrase};

/// The escapes of a string.
const ESCAPES: &str = r#"\n \r \t \\ \" \0 \u{...}"#;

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

/// A refusal of the text: its code, its place, and what it gets wrong.
#[derive(Debug, Clone, PartialEq)]
pub struct ParseError {
    /// The code, such as `rule_syntax` or `rule_na_rm`.
    pub code: &'static str,
    /// The place in the text.
    pub at: SourceSpan,
    /// What the text gets wrong.
    pub fault: Box<Fault>,
}

/// A result of the lexer or the parser.
pub(super) type Parse<T> = Result<T, Box<ParseError>>;

/// A token of the text.
#[derive(Debug, Clone, PartialEq)]
pub(super) enum Tok {
    /// A number's text and whether it is a double.
    Num(String, bool),
    /// A string, its escapes read.
    Str(String),
    /// A bare name or a reserved word.
    Name(String),
    /// A name in backticks, its escapes read.
    Ticked(String),
    /// An operator or a bracket.
    Punct(&'static str),
    /// The end of the text.
    End,
}

impl Tok {
    /// The token as a message names it.
    pub(super) fn part(&self) -> Part {
        match self {
            Tok::Num(..) => Part::Words("a number"),
            Tok::Str(_) => Part::Words("a string"),
            Tok::Name(n) | Tok::Ticked(n) => Part::Name(n.clone()),
            Tok::Punct(p) => Part::Token(p),
            Tok::End => Part::Words("the end of the text"),
        }
    }

    /// Whether the token is the operator, the bracket, or the bare word `p`.
    pub(super) fn is(&self, p: &str) -> bool {
        matches!(self, Tok::Punct(q) if *q == p) || matches!(self, Tok::Name(n) if n == p)
    }
}

/// The operators and brackets, each before its prefixes.
const PUNCT: &[&str] = &[
    "==", "!=", "<=", ">=", "&&", "||", "::", "<", ">", "+", "-", "*", "/", "%", "^", "!", "=",
    "(", ")", "[", "]", "{", "}", ",", ".",
];

fn span(start: usize, end: usize) -> SourceSpan {
    // The text's length fits in `u32`, checked by `lex()`.
    SourceSpan {
        start: start as u32,
        end: end as u32,
    }
}

/// The tokens of `text`, each with its place, ending in [`Tok::End`], or the
/// refusal of its first malformed token.
pub(super) fn lex(text: &str) -> Parse<Vec<(Tok, SourceSpan)>> {
    if u32::try_from(text.len()).is_err() {
        let at = SourceSpan { start: 0, end: 0 };
        return Err(syntax(
            at,
            "a text of at most 4,294,967,295 bytes",
            Part::Words("a longer text"),
        ));
    }
    let b = text.as_bytes();
    let mut out = Vec::new();
    let mut i = 0;
    while i < b.len() {
        let c = b[i];
        let start = i;
        if matches!(c, b' ' | b'\t' | b'\n' | b'\r') {
            i += 1;
            continue;
        }
        let tok = if c.is_ascii_digit() {
            let digits = |i: &mut usize| {
                let s = *i;
                while *i < b.len() && b[*i].is_ascii_digit() {
                    *i += 1;
                }
                *i > s
            };
            digits(&mut i);
            if c == b'0' && i - start > 1 {
                return Err(syntax(
                    span(start, i),
                    "a number without a leading zero",
                    Part::Words("a leading zero"),
                ));
            }
            let mut double = false;
            if i < b.len() && b[i] == b'.' {
                i += 1;
                double = true;
                if !digits(&mut i) {
                    return Err(syntax(
                        span(start, i),
                        "digits after the decimal point",
                        Part::Words("none"),
                    ));
                }
            }
            if i < b.len() && matches!(b[i], b'e' | b'E') {
                i += 1;
                double = true;
                if i < b.len() && matches!(b[i], b'+' | b'-') {
                    i += 1;
                }
                if !digits(&mut i) {
                    return Err(syntax(
                        span(start, i),
                        "digits in the exponent",
                        Part::Words("none"),
                    ));
                }
            }
            if i < b.len() && (b[i].is_ascii_alphanumeric() || b[i] == b'_' || b[i] == b'.') {
                return Err(syntax(
                    span(start, i + 1),
                    "a number in decimal digits",
                    Part::Words("a number joined to other characters"),
                ));
            }
            Tok::Num(text[start..i].to_string(), double)
        } else if c.is_ascii_alphabetic() || c == b'_' {
            while i < b.len() && (b[i].is_ascii_alphanumeric() || b[i] == b'_') {
                i += 1;
            }
            Tok::Name(text[start..i].to_string())
        } else if c == b'"' || c == b'`' {
            let (s, end) = quoted(text, start)?;
            i = end;
            if c == b'"' {
                Tok::Str(s)
            } else {
                Tok::Ticked(s)
            }
        } else if c == b'.' && b.get(i + 1).is_some_and(u8::is_ascii_digit) {
            return Err(syntax(
                span(start, i + 1),
                "a number that starts with a digit",
                Part::Token("."),
            ));
        } else if let Some(p) = PUNCT.iter().find(|p| text[i..].starts_with(**p)) {
            i += p.len();
            Tok::Punct(p)
        } else {
            let ch = text[i..].chars().next().map_or(1, char::len_utf8);
            let at = span(start, i + ch);
            return Err(match c {
                b'&' | b'|' => {
                    let (one, two) = if c == b'&' { ("&", "&&") } else { ("|", "||") };
                    refusal(
                        "rule_syntax",
                        at,
                        Fault::wrong(
                            Shape::Form,
                            "the text",
                            "takes",
                            phrase![Part::Token(two), " for ", Part::Token(one)],
                        )
                        .hint(phrase!["write ", Part::Token(two)]),
                    )
                }
                _ => syntax(
                    at,
                    "an operand, an operator, or a bracket",
                    Part::Words("another character"),
                ),
            });
        };
        out.push((tok, span(start, i)));
    }
    out.push((Tok::End, span(b.len(), b.len())));
    Ok(out)
}

/// The text of the string or the name in backticks at `start`, and the offset
/// after its closing quote.
fn quoted(text: &str, start: usize) -> Parse<(String, usize)> {
    let quote = text.as_bytes()[start] as char;
    let mut out = String::new();
    let mut chars = text[start + 1..]
        .char_indices()
        .map(|(k, c)| (start + 1 + k, c));
    let bad = |at: usize, len: usize, expected: Phrase| {
        syntax(
            span(at, at + len),
            expected,
            Part::Words("another character"),
        )
    };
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
                            return Err(bad(
                                k,
                                2,
                                phrase![
                                    "an escape ",
                                    Part::Token("\\u{...}"),
                                    " of a Unicode scalar value"
                                ],
                            ));
                        };
                        for _ in 0..=close {
                            chars.next();
                        }
                        c
                    }
                    _ => {
                        return Err(bad(
                            k,
                            1 + e.len_utf8(),
                            phrase!["one of the escapes ", Part::Token(ESCAPES)],
                        ));
                    }
                };
                out.push(one);
            }
            c if c.is_control() => return Err(bad(k, c.len_utf8(), "a printing character".into())),
            c => out.push(c),
        }
    }
    Err(syntax(
        span(start, text.len()),
        "a closing quote",
        Part::Words("the end of the text"),
    ))
}

/// A refusal of the text's form under `rule_syntax`.
pub(super) fn syntax(at: SourceSpan, expected: impl Into<Phrase>, found: Part) -> Box<ParseError> {
    refusal(
        "rule_syntax",
        at,
        Fault::wrong(Shape::Form, "the text", "takes", expected).found(found),
    )
}

/// A refusal of the text under `code`.
pub(super) fn refusal(code: &'static str, at: SourceSpan, fault: Fault) -> Box<ParseError> {
    Box::new(ParseError {
        code,
        at,
        fault: Box::new(fault),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn toks(text: &str) -> Vec<Tok> {
        lex(text).expect(text).into_iter().map(|(t, _)| t).collect()
    }

    fn refuses(text: &str) -> SourceSpan {
        let e = lex(text).expect_err(text);
        assert_eq!(e.code, "rule_syntax", "{text}: {:?}", e.fault);
        assert!(!e.fault.sentence(&crate::problem::Neutral).is_empty());
        e.at
    }

    #[test]
    fn lexes_each_kind_of_token_with_its_place() {
        let out = lex("a1 <= 2.5e-3 `p q`(\"x\")").expect("tokens");
        assert_eq!(
            out,
            vec![
                (Tok::Name("a1".into()), span(0, 2)),
                (Tok::Punct("<="), span(3, 5)),
                (Tok::Num("2.5e-3".into(), true), span(6, 12)),
                (Tok::Ticked("p q".into()), span(13, 18)),
                (Tok::Punct("("), span(18, 19)),
                (Tok::Str("x".into()), span(19, 22)),
                (Tok::Punct(")"), span(22, 23)),
                (Tok::End, span(23, 23)),
            ]
        );
        assert!(out[0].0.is("a1") && out[1].0.is("<=") && !out[3].0.is("p q"));
        assert_eq!(out[0].1.to(out[1].1), span(0, 5));
        assert_eq!(out[3].0.part(), Part::Name("p q".into()));
        assert_eq!(
            toks("10 1E2 a::b"),
            vec![
                Tok::Num("10".into(), false),
                Tok::Num("1E2".into(), true),
                Tok::Name("a".into()),
                Tok::Punct("::"),
                Tok::Name("b".into()),
                Tok::End,
            ]
        );
        assert_eq!(toks(" \t\n\r"), vec![Tok::End]);
    }

    #[test]
    fn reads_the_escapes_of_strings_and_names() {
        assert_eq!(
            toks(r#""a\n\r\t\\\"\0\u{1F600}""#),
            vec![Tok::Str("a\n\r\t\\\"\0\u{1F600}".into()), Tok::End]
        );
        assert_eq!(
            toks(r"`a\`b\\`"),
            vec![Tok::Ticked("a`b\\".into()), Tok::End]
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
            ("0x10", 0, 2),
            (".5", 0, 1),
            ("a & b", 2, 3),
            ("a | b", 2, 3),
            ("a @ b", 2, 3),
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

    #[test]
    fn a_single_ampersand_suggests_the_double() {
        let e = lex("a & b").expect_err("&");
        let hint = e.fault.hint_text(&crate::problem::Neutral).expect("a hint");
        assert!(hint.contains("&&"), "{hint}");
    }
}
