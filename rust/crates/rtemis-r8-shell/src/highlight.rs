//! The parts of a text of r8 that a prompt or a page shows in colors.
//!
//! The parts are those of the grammar's tokens, which stand for a text that is
//! still being written, and the marks of names are those of its tree, which only
//! a whole text has. The space between two tokens holds the comments.

use std::ops::Range;

use rtemis_r8_lang::{Call, ParsedExpr, SourceSpan, Statement, StatementKind, Value, ValueKind};
use rtemis_r8_parser::{Mode, ParseErrorKind, ParsedExprKind, Token, Tokens};

use crate::call::FUNCTIONS;
use crate::session::Session;

/// What a part of a text is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum Highlight {
    /// A name, an operator, a bracket, or a space.
    Plain,
    /// A string, also one without its closing quote.
    String,
    /// A number.
    Number,
    /// `true`, `false`, `missing`, or `nothing`.
    Constant,
    /// A word of the grammar, such as `rule` or `if`.
    Word,
    /// A comment, or the description of a declaration.
    Comment,
    /// The name of a function that is called.
    Function,
    /// `@name`, a value of the session.
    SessionValue,
    /// A name that the session lacks, or a function that the shell lacks.
    Unknown,
    /// The part that a syntax error marks.
    Error,
}

impl Session {
    /// `text -> parts`: the parts of `text` in order, which together are the
    /// text, each with what it is. A text that another line, or more of its last
    /// word, can complete has no marks of errors and of unknown names.
    pub fn highlight<'a>(&self, text: &'a str) -> Vec<(Highlight, &'a str)> {
        let mut painted = Painted(vec![Highlight::Plain; text.len()]);
        if tokens(text, &mut painted) {
            match rtemis_r8_lang::parse(text) {
                Ok(script) => {
                    let mut names = Names {
                        session: self,
                        bound: Vec::new(),
                        painted: &mut painted,
                    };
                    script.statements().iter().for_each(|s| names.statement(s));
                }
                // The next character may complete a word at the end.
                Err(e)
                    if e.is_incomplete()
                        || e.span().end as usize == text.len()
                            && text.ends_with(|c: char| c.is_alphanumeric() || c == '_') => {}
                Err(e) => painted.mark(e.span(), Highlight::Error),
            }
        }
        painted.parts(text)
    }
}

/// What each byte of a text is.
struct Painted(Vec<Highlight>);

impl Painted {
    fn paint(&mut self, at: Range<usize>, as_: Highlight) {
        self.0[at].fill(as_);
    }

    fn mark(&mut self, at: SourceSpan, as_: Highlight) {
        self.paint(at.start as usize..at.end as usize, as_);
    }

    /// The runs of one kind. A run begins and ends with a token, a comment, or
    /// a marked part, so at whole characters.
    fn parts<'a>(&self, text: &'a str) -> Vec<(Highlight, &'a str)> {
        let mut start = 0;
        let runs = self.0.chunk_by(|a, b| a == b);
        runs.map(|run| {
            let part = &text[start..start + run.len()];
            start += run.len();
            (run[0], part)
        })
        .collect()
    }
}

/// Paints the tokens and the comments of `text`, and gives whether every token
/// is well formed. The tokens after a malformed one are read on from its end,
/// and a malformed string goes to the end of the text.
fn tokens(text: &str, painted: &mut Painted) -> bool {
    let mut from = 0;
    let mut whole = true;
    while from < text.len() {
        let rest = &text[from..];
        let error = match Tokens::new(rest, Mode::Statements) {
            Ok(tokens) => {
                paint_tokens(tokens, rest, from, painted);
                return whole;
            }
            Err(e) => e,
        };
        whole = false;
        let at = error.span().start as usize..error.span().end as usize;
        if at.is_empty() {
            return false;
        }
        match Tokens::new(&rest[..at.start], Mode::Statements) {
            Ok(tokens) => paint_tokens(tokens, &rest[..at.start], from, painted),
            // The malformed part is inside the string that begins here.
            Err(string) => {
                let start = string.span().start as usize;
                if let Ok(tokens) = Tokens::new(&rest[..start], Mode::Statements) {
                    paint_tokens(tokens, &rest[..start], from, painted);
                }
                painted.paint(from + start..text.len(), Highlight::String);
                painted.paint(from + at.start..from + at.end, Highlight::Error);
                return false;
            }
        }
        use ParseErrorKind as K;
        let as_ = match error.kind() {
            K::QuoteUnclosed => Highlight::String,
            // The next character may complete it.
            K::LogicalOperatorIncomplete { .. }
            | K::FractionDigitsMissing
            | K::ExponentDigitsMissing
                if at.end == rest.len() =>
            {
                Highlight::Plain
            }
            _ => Highlight::Error,
        };
        painted.paint(from + at.start..from + at.end, as_);
        from += at.end;
    }
    whole
}

/// Paints `tokens`, those of `text`, which begins at `from`, and the comments
/// between them.
fn paint_tokens(mut tokens: Tokens, text: &str, from: usize, painted: &mut Painted) {
    let mut end = 0;
    let mut before = Token::LineEnd;
    loop {
        let (token, at) = tokens.next();
        let at = at.start as usize..at.end as usize;
        // Only spaces and comments stand between two tokens.
        let mut line = end;
        for part in text[end..at.start].split_inclusive('\n') {
            if let Some(n) = part.find('#') {
                painted.paint(
                    from + line + n..from + line + part.len(),
                    Highlight::Comment,
                );
            }
            line += part.len();
        }
        let (next, next_at) = tokens.peek();
        let as_ = match &token {
            Token::End => return,
            Token::Number(..) => Highlight::Number,
            Token::String(_) => Highlight::String,
            Token::Description(_) => Highlight::Comment,
            Token::Name(_) | Token::QuotedName(_) if before.is("@") => Highlight::SessionValue,
            Token::Punctuation("@") if matches!(next, Token::Name(_) | Token::QuotedName(_)) => {
                Highlight::SessionValue
            }
            Token::Name(n) => match n.as_str() {
                "true" | "false" | "missing" | "nothing" => Highlight::Constant,
                "if" | "else" | "in" => Highlight::Word,
                "rule" if next.is("{") => Highlight::Word,
                "namespace" if matches!(next, Token::Name(_)) => Highlight::Word,
                _ if before.is("|>") || next.is("(") && next_at.start as usize == at.end => {
                    Highlight::Function
                }
                _ => Highlight::Plain,
            },
            _ => Highlight::Plain,
        };
        painted.paint(from + at.start..from + at.end, as_);
        end = at.end;
        before = token;
    }
}

/// The marks of the names that the session lacks.
struct Names<'a> {
    session: &'a Session,
    /// The names that the statements before bind.
    bound: Vec<&'a str>,
    painted: &'a mut Painted,
}

impl<'a> Names<'a> {
    fn statement(&mut self, s: &'a Statement) {
        match s.kind() {
            StatementKind::Value(v) => self.value(v, true),
            StatementKind::Binding { name, value } => {
                self.value(value, true);
                self.bound.push(name.name());
            }
            _ => {}
        }
    }

    /// The names of `v`. A bare name is a value of the session where
    /// `of_session`, and else the call that takes it decides what it names.
    fn value(&mut self, v: &Value, of_session: bool) {
        match v.kind() {
            ValueKind::Expression(e) => self.expression(e, of_session),
            ValueKind::Rule(e) => self.expression(e, false),
            ValueKind::Call(c) => self.call(c),
            ValueKind::List(items) => items.iter().for_each(|v| self.value(v, of_session)),
            ValueKind::Record(entries) => entries.iter().for_each(|e| self.value(e.value(), false)),
            ValueKind::Pipeline { input, calls } => {
                self.value(input, true);
                calls.iter().for_each(|c| self.call(c));
            }
            _ => {}
        }
    }

    fn call(&mut self, c: &Call) {
        if c.namespace().is_none() && !FUNCTIONS.contains(&c.name().name()) {
            self.painted.mark(c.name().span(), Highlight::Unknown);
        }
        c.arguments()
            .iter()
            .for_each(|a| self.value(a.value(), false));
    }

    fn expression(&mut self, e: &ParsedExpr, of_session: bool) {
        match e.kind() {
            ParsedExprKind::SessionValue(names) => self.name(&names[0].0, e.span()),
            ParsedExprKind::Path(names) if of_session => self.name(&names[0].0, e.span()),
            ParsedExprKind::Array(items) | ParsedExprKind::Call { args: items, .. } => {
                items.iter().for_each(|e| self.expression(e, false));
            }
            _ => {}
        }
    }

    fn name(&mut self, name: &str, at: SourceSpan) {
        if self.session.get(name).is_none() && !self.bound.contains(&name) {
            self.painted.mark(at, Highlight::Unknown);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Transcript;

    /// The parts of `text` other than plain ones, each `kind text`, in a session
    /// that holds `labs` and `cutoff`.
    fn shown(text: &str) -> String {
        let mut session = Session::new();
        let ran = session.run("labs = 1\ncutoff = 10", &mut Transcript::default());
        ran.expect("a session");
        let parts = session.highlight(text);
        assert_eq!(parts.iter().map(|(_, p)| *p).collect::<String>(), text);
        let parts = parts.iter().filter(|(k, _)| *k != Highlight::Plain);
        let parts: Vec<_> = parts.map(|(k, p)| format!("{k:?} {p}")).collect();
        parts.join("; ")
    }

    #[test]
    fn each_token_has_its_part() {
        for (text, expected) in [
            (
                "a = -1.5e3 # one\n# two",
                "Number 1.5e3; Comment # one; Comment # two",
            ),
            ("[\"é # a\", true]", "String \"é # a\"; Constant true"),
            (
                "labs |> filter(crp > @cutoff && !is_missing(age))",
                "Function filter; SessionValue @cutoff; Function is_missing",
            ),
            (
                "rule { if a { b } else { c in [missing] } }",
                "Word rule; Word if; Word else; Word in; Constant missing",
            ),
            ("rule = 1", "Number 1"),
            ("", ""),
        ] {
            assert_eq!(shown(text), expected, "{text}");
        }
    }

    /// A text that is being written keeps its parts and has no mark.
    #[test]
    fn an_open_text_has_its_parts() {
        for (text, expected) in [
            ("labs |> filt", "Function filt"),
            (
                "labs |> filter(site == \"no",
                "Function filter; String \"no",
            ),
            ("x = [1, @cutof", "Number 1; SessionValue @cutof"),
            ("a = 1.", ""),
            ("rule { a &", "Word rule"),
            ("labs |> set({a: 1,\n", "Function set; Number 1"),
        ] {
            assert_eq!(shown(text), expected, "{text}");
        }
    }

    #[test]
    fn a_syntax_error_marks_its_place() {
        for (text, expected) in [
            ("a = 2x + 1 # b", "Error 2x; Number 1; Comment # b"),
            ("a = )", "Error )"),
            ("a = $ + \"b\"", "Error $; String \"b\""),
            ("\"a\\q\" + 1", "String \"a; Error \\q; String \" + 1"),
            ("a = 1. + 2", "Error 1.; Number 2"),
        ] {
            assert_eq!(shown(text), expected, "{text}");
        }
    }

    /// The tree tells a name of the session from a column. A name that an earlier
    /// line of the text binds is known.
    #[test]
    fn a_name_that_the_session_lacks_is_marked() {
        for (text, expected) in [
            ("cutof", "Unknown cutof"),
            ("[labs, lab]", "Unknown lab"),
            (
                "lab |> filter(crp > @cutof)",
                "Unknown lab; Function filter; Unknown @cutof",
            ),
            ("labs |> filtr(a)", "Unknown filtr"),
            ("a = 1\na", "Number 1"),
            ("a = a", "Unknown a"),
        ] {
            assert_eq!(shown(text), expected, "{text}");
        }
    }
}
