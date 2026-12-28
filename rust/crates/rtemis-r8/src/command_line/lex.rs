//! The words and the signs of a command line, as sh, bash, and zsh read them.

use rtemis_r8_parser::SourceSpan;

use super::{LineFault, LineFaultKind as Kind};

/// A word, without its quotes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Word {
    pub text: String,
    /// The byte of `text` at which the first part in quotes or after a backslash stands.
    pub quoted_from: Option<usize>,
    pub span: SourceSpan,
}

impl Word {
    pub fn is_quoted(&self) -> bool {
        self.quoted_from.is_some()
    }
}

/// A sign between words.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Sign {
    /// `|`.
    Pipe,
    /// `&&`, `;`, and the end of a line.
    End,
    /// `<`.
    Input,
    /// `>`, also as `1>` and `>|`.
    Output,
    /// `2>` and `2>>`.
    Errors,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum Token {
    Word(Word),
    Sign(Sign, SourceSpan),
}

/// `line -> words and signs`, or the refusal of the first part that has no form in r8.
pub(super) fn tokens(line: &str) -> Result<Vec<Token>, LineFault> {
    let mut lexer = Lexer { line, at: 0 };
    let mut out = Vec::new();
    while let Some(token) = lexer.next()? {
        // A pipe goes on in the next line.
        let is_piped = matches!(out.last(), Some(Token::Sign(Sign::Pipe, _)));
        if !(is_piped && lexer.line[..lexer.at].ends_with('\n')) {
            out.push(token);
        }
    }
    Ok(out)
}

struct Lexer<'a> {
    line: &'a str,
    at: usize,
}

/// The signs, a longer one before its beginning.
const SIGNS: [(&str, Result<Sign, Kind>); 23] = [
    ("&&", Ok(Sign::End)),
    ("||", Err(Kind::Script)),
    ("|&", Err(Kind::ErrorsJoined)),
    ("|", Ok(Sign::Pipe)),
    ("&>", Err(Kind::ErrorsJoined)),
    ("&", Err(Kind::Script)),
    (";", Ok(Sign::End)),
    ("\n", Ok(Sign::End)),
    ("2>&1", Err(Kind::ErrorsJoined)),
    ("2>>", Ok(Sign::Errors)),
    ("2>", Ok(Sign::Errors)),
    ("1>&2", Err(Kind::ErrorsJoined)),
    ("1>>", Err(Kind::Append)),
    ("1>", Ok(Sign::Output)),
    (">>", Err(Kind::Append)),
    (">&2", Err(Kind::ErrorsJoined)),
    (">&", Err(Kind::ErrorsJoined)),
    (">|", Ok(Sign::Output)),
    (">(", Err(Kind::Script)),
    (">", Ok(Sign::Output)),
    ("<<", Err(Kind::Script)),
    ("<(", Err(Kind::Script)),
    ("<", Ok(Sign::Input)),
];

impl Lexer<'_> {
    fn rest(&self) -> &str {
        &self.line[self.at..]
    }

    fn span(&self, start: usize) -> SourceSpan {
        SourceSpan {
            start: start as u32,
            end: self.at as u32,
        }
    }

    /// Refuses the next `bytes` bytes.
    fn refuse<T>(&mut self, bytes: usize, kind: Kind) -> Result<T, LineFault> {
        let start = self.at;
        self.at += bytes;
        let at = self.span(start);
        Err(LineFault { kind, at })
    }

    fn next(&mut self) -> Result<Option<Token>, LineFault> {
        loop {
            let rest = self.rest();
            let blank = rest.len() - rest.trim_start_matches([' ', '\t', '\r']).len();
            if blank > 0 {
                self.at += blank;
            } else if rest.starts_with("\\\n") {
                self.at += 2;
            } else if rest.starts_with('#') {
                self.at += rest.find('\n').unwrap_or(rest.len());
            } else {
                break;
            }
        }
        if self.rest().is_empty() {
            return Ok(None);
        }
        let start = self.at;
        for (sign, kind) in SIGNS {
            if self.rest().starts_with(sign) {
                return match kind {
                    Ok(kind) => {
                        self.at += sign.len();
                        Ok(Some(Token::Sign(kind, self.span(start))))
                    }
                    Err(kind) => self.refuse(sign.len(), kind),
                };
            }
        }
        let digits = self.rest().trim_start_matches(|c: char| c.is_ascii_digit());
        if digits.len() < self.rest().len() && digits.starts_with(['<', '>']) {
            let bytes = self.rest().len() - digits.len() + 1;
            return self.refuse(bytes, Kind::Script);
        }
        self.word().map(|w| Some(Token::Word(w)))
    }

    fn word(&mut self) -> Result<Word, LineFault> {
        let start = self.at;
        let mut text = String::new();
        let mut quoted_from = None;
        while let Some(c) = self.rest().chars().next() {
            match c {
                ' ' | '\t' | '\r' | '\n' | '|' | '&' | ';' | '<' | '>' => break,
                '(' | ')' => return self.refuse(1, Kind::Script),
                '\'' | '"' => {
                    quoted_from.get_or_insert(text.len());
                    self.quoted(c, &mut text)?;
                }
                '\\' => {
                    let Some(next) = self.rest()[1..].chars().next() else {
                        return self.refuse(1, Kind::Unclosed);
                    };
                    self.at += 1 + next.len_utf8();
                    if next != '\n' {
                        quoted_from.get_or_insert(text.len());
                        text.push(next);
                    }
                }
                '$' if self.rest()[1..].starts_with(['\'', '"']) => {
                    return self.refuse(2, Kind::Script);
                }
                '$' | '`' => self.expansion(&mut text)?,
                '*' | '?' | '[' => return self.pattern(start, Kind::Glob),
                '{' if self.is_brace_expansion() => return self.pattern(start, Kind::Braces),
                '~' if text.is_empty() && quoted_from.is_none() && self.is_other_home() => {
                    return self.pattern(start, Kind::Home);
                }
                c => {
                    text.push(c);
                    self.at += c.len_utf8();
                }
            }
        }
        Ok(Word {
            text,
            quoted_from,
            span: self.span(start),
        })
    }

    /// The text within the quotes `quote`, which begin at the next character.
    fn quoted(&mut self, quote: char, text: &mut String) -> Result<(), LineFault> {
        let start = self.at;
        self.at += 1;
        loop {
            let mut next = self.rest().chars();
            match (next.next(), next.next()) {
                (None, _) => {
                    self.at = start;
                    return self.refuse(1, Kind::Unclosed);
                }
                (Some(c), _) if c == quote => {
                    self.at += 1;
                    return Ok(());
                }
                (Some('\\'), Some(c)) if quote == '"' && "$`\"\\\n".contains(c) => {
                    self.at += 2;
                    if c != '\n' {
                        text.push(c);
                    }
                }
                (Some('$' | '`'), _) if quote == '"' => self.expansion(text)?,
                (Some(c), _) => {
                    text.push(c);
                    self.at += c.len_utf8();
                }
            }
        }
    }

    /// Refuses `$NAME`, `$(...)`, and a backtick, which stand next, and takes a `$` that
    /// begins nothing as itself.
    fn expansion(&mut self, text: &mut String) -> Result<(), LineFault> {
        let rest = &self.rest()[1..];
        let of_name = |c: char| c.is_ascii_alphanumeric() || c == '_';
        if self.rest().starts_with('`') || rest.starts_with('(') {
            let end = if rest.starts_with('(') { ')' } else { '`' };
            let bytes = rest.find(end).map_or(self.rest().len(), |i| i + 2);
            return self.refuse(bytes, Kind::Substitution);
        }
        let bytes = match rest.chars().next() {
            Some('{') => rest.find('}').map_or(rest.len(), |i| i + 1),
            Some('@' | '*' | '#' | '?' | '$' | '!' | '-') => 1,
            _ => rest.find(|c| !of_name(c)).unwrap_or(rest.len()),
        };
        if bytes > 0 {
            return self.refuse(bytes + 1, Kind::Variable);
        }
        text.push('$');
        self.at += 1;
        Ok(())
    }

    /// Refuses the word that began at `start`, up to the next blank or sign.
    fn pattern<T>(&mut self, start: usize, kind: Kind) -> Result<T, LineFault> {
        self.at = start;
        let rest = self.rest();
        let end = rest.find([' ', '\t', '\n', '|', '&', ';', '<', '>']);
        self.refuse(end.unwrap_or(rest.len()), kind)
    }

    /// Whether `{a,b}` or `{1..3}` stands next.
    fn is_brace_expansion(&self) -> bool {
        let end = self.rest().find([' ', '\n', '}']);
        let inner = end.filter(|i| self.rest()[*i..].starts_with('}'));
        inner.is_some_and(|i| self.rest()[..i].contains(',') || self.rest()[..i].contains(".."))
    }

    /// Whether `~name` stands next, the home directory of another user.
    fn is_other_home(&self) -> bool {
        let next = self.rest()[1..].chars().next();
        next.is_some_and(|c| c.is_ascii_alphanumeric() || matches!(c, '_' | '+' | '-'))
    }
}
