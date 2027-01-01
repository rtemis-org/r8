//! The parts of a text of r8 that a prompt or a page shows in colors.
//!
//! The parts are those of the grammar's tokens, which stand for a text that is
//! still being written, and the marks of names are those of its tree, which only
//! a whole text has. The space between two tokens holds the comments and the passages of prose.

use std::ops::Range;

use rtemis_r8::ir::type_text;
use rtemis_r8_lang::{
    Call, ParsedExpr, SourceSpan, Statement, StatementKind, SyntaxErrorKind, Value, ValueKind,
};
use rtemis_r8_parser::{
    Aside, Mode, ParseErrorKind, ParsedExprKind, Token, Tokens, asides, is_expression_function,
};

use crate::arguments::ARGS;
use crate::call::FUNCTIONS;
use crate::parameters::{Parameters, ends_value};
use crate::remove::REMOVE;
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
    /// A word of the grammar, such as `rule`, `if`, or `metadata`.
    Word,
    /// A comment, or the description of a declaration.
    Comment,
    /// A passage of prose between two statements, with its marks, `"""`.
    Prose,
    /// The name of a function that is called.
    Function,
    /// `@name`, a value of the session.
    SessionValue,
    /// The item that a function reads, `.x`, or the name that the function gives it, `v` in
    /// `|v| v > 1`.
    Parameter,
    /// The name of an argument in a call, `by` in `join(labs, sites, by = site)`.
    Argument,
    /// The name of a type, `integer` in `integer(min = 1)`.
    Type,
    /// A name that the session lacks, or a function that the shell lacks.
    Unknown,
    /// The part that a syntax error marks.
    Error,
}

/// `part -> colors`: the color of a part of r8's text on a light and on a dark page, for a host
/// that has no theme of its own, such as the browser; `None` for a part in the color of text.
pub fn page_colors(part: Highlight) -> Option<[&'static str; 2]> {
    Some(match part {
        Highlight::Function => ["#345B82", "#79A2CE"],
        Highlight::SessionValue | Highlight::Parameter | Highlight::Argument => {
            ["#955301", "#DB9557"]
        }
        Highlight::Type => ["#8F3799", "#E397EA"],
        Highlight::Word => ["#5B58A5", "#A3A4F8"],
        Highlight::Number | Highlight::Constant => ["#00757A", "#00BDC5"],
        Highlight::String => ["#346B69", "#6CA3A0"],
        _ => return None,
    })
}

/// `part -> name`: the name of the color of a part of r8's text in an editor, `r8-function`, which
/// a page of VS Code reads as `--vscode-r8-function`; `None` for a part in the color of text. The
/// extension contributes each as a color, `r8.function`, whose default is the color of r8's prompt
/// in the theme's terminal, and the browser's page states [`page_colors()`].
pub fn theme_color(part: Highlight) -> Option<&'static str> {
    Some(match part {
        Highlight::Function => "r8-function",
        Highlight::SessionValue | Highlight::Parameter | Highlight::Argument => "r8-argument",
        Highlight::Type => "r8-type",
        Highlight::Word => "r8-keyword",
        Highlight::Number | Highlight::Constant => "r8-number",
        Highlight::String => "r8-string",
        _ => return None,
    })
}

impl Session {
    /// `text -> parts`: the parts of `text` in order, which together are the
    /// text, each with what it is.
    ///
    /// `cursor` is the place, in bytes, where a user writes `text`, and `None` for
    /// a text that is written. With a cursor, [`Highlight::Unknown`] and
    /// [`Highlight::Error`] mark what no further typing there corrects: the word
    /// at the cursor has no mark, nor has a name that `=` may still follow, and an
    /// error is marked once the cursor is past it.
    pub fn highlight<'a>(&self, text: &'a str, cursor: Option<usize>) -> Vec<(Highlight, &'a str)> {
        let mut painted = Painted {
            bytes: vec![Highlight::Plain; text.len()],
            cursor,
        };
        if tokens(text, &mut painted) {
            let parsed = rtemis_r8_lang::parse(text);
            let mut names = Names {
                session: self,
                text,
                bound: Vec::new(),
                workflows: Vec::new(),
                painted: &mut painted,
            };
            match &parsed {
                Ok(script) => script.statements().iter().for_each(|s| names.statement(s)),
                Err(e) => {
                    names.open_text();
                    let at = e.span();
                    // `else` may still follow an `if`.
                    let without_else = matches!(
                        e.kind(),
                        SyntaxErrorKind::Expression(e)
                            if matches!(e.kind(), ParseErrorKind::IfWithoutElse { .. })
                    );
                    let rest = text[at.end as usize..].trim();
                    let open = cursor.is_some() && without_else && "else".starts_with(rest);
                    // `|` may still become `|>` or `||`.
                    let before = cursor.map(|c| text[..c].trim_end());
                    let half = before.is_some_and(|t| t.ends_with('|') && !t.ends_with("||"));
                    if !e.is_incomplete() && !open && !half {
                        painted.error(at.start as usize..at.end as usize, Highlight::Plain);
                    }
                }
            }
        }
        painted.parts(text)
    }
}

/// `text -> parts`: the parts of `text` in order as [`Session::highlight()`] gives them,
/// but by the tokens alone: no name is unknown, and a [`Highlight::Error`] is a
/// malformed token.
pub fn highlight_tokens(text: &str) -> Vec<(Highlight, &str)> {
    let mut painted = Painted {
        bytes: vec![Highlight::Plain; text.len()],
        cursor: None,
    };
    tokens(text, &mut painted);
    painted.parts(text)
}

/// `text -> parts`: the parts of `text`, code in a help, as [`highlight_tokens()`] gives them,
/// and where the whole of it is a type, `Array<string>`, its names as [`Highlight::Type`]. A
/// character that is no token of r8, such as `~` in a path, is [`Highlight::Plain`].
pub fn highlight_code(text: &str) -> Vec<(Highlight, &str)> {
    let mut painted = Painted {
        bytes: vec![Highlight::Plain; text.len()],
        cursor: None,
    };
    match Tokens::new(text, Mode::Statements) {
        Ok(tokens) if type_text::parse(text, &|_| None).is_ok() => {
            paint_tokens(tokens, text, 0, &mut painted, Types::of_type());
            painted.parts(text)
        }
        _ => {
            let mut parts = highlight_tokens(text);
            for (part, _) in &mut parts {
                if *part == Highlight::Error {
                    *part = Highlight::Plain;
                }
            }
            parts
        }
    }
}

/// The places of types among the tokens of a text: in the header of a workflow, after the `:` of
/// a parameter and after `->`, and in the block `args` after the `:` of an argument.
#[derive(Default)]
struct Types {
    /// The brackets that are open in the header or the block, `None` outside one.
    brackets: Option<usize>,
    /// Whether they are those of the block `args`.
    is_block: bool,
    /// The brackets that were open where the type began.
    began: Option<usize>,
}

impl Types {
    /// The places in a text that is a type alone.
    fn of_type() -> Types {
        Types {
            brackets: Some(0),
            began: Some(0),
            is_block: false,
        }
    }

    /// Reads `token`, between `before` and `next`, and gives whether it is the name of a type.
    fn read(&mut self, before: &Token, token: &Token, next: &Token) -> bool {
        let Some(brackets) = &mut self.brackets else {
            self.is_block = token.is(ARGS) && next.is("{") && matches!(before, Token::LineEnd);
            let begins = token.is("workflow") && matches!(next, Token::Name(_));
            self.brackets = (begins || self.is_block).then_some(0);
            return false;
        };
        if self.is_block && (token.is("{") || token.is("}")) {
            self.began = None;
            self.brackets = token.is("{").then_some(1);
            return false;
        }
        // `min` in `integer(min = 1)` is the name of a limit, and `integer` in `n: integer = 5` is
        // a type before a default.
        let is_limit = next.is("=") && self.began < Some(*brackets);
        let is_any = |of: &[&str]| of.iter().any(|p| token.is(p));
        if self.began == Some(*brackets) && is_any(&[",", "=", ")", "{"]) {
            self.began = None;
        }
        if is_any(&["(", "[", "<", "#["]) {
            *brackets += 1;
        } else if is_any(&[")", "]", ">"]) {
            *brackets = brackets.saturating_sub(1);
        } else if token.is(":") && *brackets == 1 || token.is("->") && *brackets == 0 {
            self.began = Some(*brackets);
        } else if token.is("{") && *brackets == 0 {
            self.brackets = None;
        }
        let is_constant = matches!(token, Token::Name(n) if n == "true" || n == "false");
        self.began.is_some() && matches!(token, Token::Name(_)) && !is_constant && !is_limit
    }
}

/// What each byte of a text is, and the place where the text is written.
struct Painted {
    bytes: Vec<Highlight>,
    cursor: Option<usize>,
}

impl Painted {
    fn paint(&mut self, at: Range<usize>, as_: Highlight) {
        self.bytes[at].fill(as_);
    }

    /// Marks the name at `at` as unknown, but for the word at the cursor.
    fn unknown(&mut self, at: SourceSpan) {
        let at = at.start as usize..at.end as usize;
        if self.cursor.is_none_or(|c| c < at.start || c > at.end) {
            self.paint(at, Highlight::Unknown);
        }
    }

    /// Marks the error at `at` where the cursor is past it; it is `else_` before.
    fn error(&mut self, at: Range<usize>, else_: Highlight) {
        let past = self.cursor.is_none_or(|c| c > at.end);
        match (past, else_) {
            (true, _) => self.paint(at, Highlight::Error),
            (false, Highlight::Plain) => {}
            (false, _) => self.paint(at, else_),
        }
    }

    /// The runs of one kind. A run begins and ends with a token, a comment, or
    /// a marked part, so at whole characters.
    fn parts<'a>(&self, text: &'a str) -> Vec<(Highlight, &'a str)> {
        let mut start = 0;
        let runs = self.bytes.chunk_by(|a, b| a == b);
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
                paint_tokens(tokens, rest, from, painted, Types::default());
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
            Ok(tokens) => {
                paint_tokens(tokens, &rest[..at.start], from, painted, Types::default());
            }
            // The malformed part is inside the string that begins here.
            Err(string) => {
                let start = string.span().start as usize;
                if let Ok(tokens) = Tokens::new(&rest[..start], Mode::Statements) {
                    paint_tokens(tokens, &rest[..start], from, painted, Types::default());
                }
                painted.paint(from + start..text.len(), Highlight::String);
                // `\u{e9}` is an escape once it is whole.
                let code = rest[at.start..].strip_prefix("\\u{");
                let open = code.is_some_and(|c| c.chars().all(|c| c.is_ascii_hexdigit()));
                if !open || painted.cursor.is_none() {
                    painted.error(from + at.start..from + at.end, Highlight::String);
                }
                return false;
            }
        }
        use ParseErrorKind as K;
        let place = from + at.start..from + at.end;
        match error.kind() {
            K::QuoteUnclosed => painted.paint(place, Highlight::String),
            K::PassageOpen { .. } => painted.paint(place, Highlight::Prose),
            _ => painted.error(place, Highlight::Plain),
        }
        from += at.end;
    }
    whole
}

/// Paints `tokens`, those of `text`, which begins at `from`, and the comments and the
/// passages of prose between them. `types` tells the names of types.
fn paint_tokens(
    mut tokens: Tokens,
    text: &str,
    from: usize,
    painted: &mut Painted,
    mut types: Types,
) {
    let mut end = 0;
    let mut before = Token::LineEnd;
    let mut parameters = Parameters::default();
    // Whether the last token is the dot of `.x`.
    let mut is_item = false;
    // Whether each open bracket is the parenthesis of a call.
    let mut calls = Vec::new();
    loop {
        let (token, at) = tokens.next();
        let at = at.start as usize..at.end as usize;
        for (aside, place) in asides(&text[end..at.start]) {
            let part = match aside {
                Aside::Comment | Aside::Rationale => Highlight::Comment,
                Aside::Passage => Highlight::Prose,
            };
            painted.paint(from + end + place.start..from + end + place.end, part);
        }
        let (next, next_at) = tokens.peek();
        let is_parameter = parameters.read(&before, &token);
        let is_type = types.read(&before, &token, next);
        let is_name = |t: &Token| matches!(t, Token::Name(_) | Token::QuotedName(_));
        let is_argument =
            matches!(token, Token::Name(_)) && next.is("=") && calls.last() == Some(&true);
        if ["(", "[", "{", "#["].iter().any(|p| token.is(p)) {
            calls.push(token.is("(") && is_name(&before) && end == at.start);
        } else if [")", "]", "}"].iter().any(|p| token.is(p)) {
            calls.pop();
        }
        let begins_item = token.is(".") && next.is("x") && !ends_value(&before);
        let is_item = std::mem::replace(&mut is_item, begins_item);
        let as_ = match &token {
            Token::End => return,
            _ if is_type => Highlight::Type,
            _ if is_argument => Highlight::Argument,
            _ if is_parameter || is_item || begins_item => Highlight::Parameter,
            Token::Number(..) => Highlight::Number,
            Token::String(_) => Highlight::String,
            Token::Rationale(_) => {
                painted.paint(from + at.start..from + at.end, Highlight::Comment);
                (end, before) = (at.end, Token::LineEnd);
                continue;
            }
            Token::Name(_) | Token::QuotedName(_) if before.is("@") => Highlight::SessionValue,
            Token::Punctuation("@") if matches!(next, Token::Name(_) | Token::QuotedName(_)) => {
                Highlight::SessionValue
            }
            Token::Name(n) => match n.as_str() {
                "true" | "false" | "missing" | "nothing" | "Inf" | "NaN" => Highlight::Constant,
                "if" | "else" | "in" => Highlight::Word,
                "metadata" | ARGS if next.is("{") && matches!(before, Token::LineEnd) => {
                    Highlight::Word
                }
                _ if before.is("#[") => Highlight::Word,
                "const" | "namespace" | "workflow" if matches!(next, Token::Name(_)) => {
                    Highlight::Word
                }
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
    text: &'a str,
    /// The names that the statements before bind.
    bound: Vec<String>,
    /// The workflows that the statements before declare.
    workflows: Vec<String>,
    painted: &'a mut Painted,
}

impl<'a> Names<'a> {
    fn statement(&mut self, s: &'a Statement) {
        match s.kind() {
            // `=` may still follow a name that begins the statement.
            StatementKind::Value(v) if self.is_open_name(v) => {}
            StatementKind::Value(v) => self.value(v, true),
            StatementKind::Binding { name, value, .. } => {
                self.value(value, true);
                self.workflows.retain(|w| w != name.name());
                self.bound.push(name.name().to_string());
            }
            StatementKind::Workflow(w) => self.declare(w.name().name()),
            StatementKind::Arguments(arguments) => {
                let names = arguments.iter().map(|a| a.parameter().name().name());
                self.bound.extend(names.map(str::to_string));
            }
            _ => {}
        }
    }

    /// The name `name` is that of a workflow from here on.
    fn declare(&mut self, name: &str) {
        self.workflows.push(name.to_string());
        self.bound.push(name.to_string());
    }

    /// Whether a call of `name` runs one of r8's functions, or a workflow of the session or of a
    /// statement before.
    fn is_function(&self, name: &str) -> bool {
        FUNCTIONS.contains(&name)
            || self.workflows.iter().any(|w| w == name)
            || !self.bound.iter().any(|b| b == name) && self.session.workflow(name).is_some()
    }

    /// Whether `v` is a name after which the text is still written.
    fn is_open_name(&self, v: &Value) -> bool {
        let rest = &self.text[v.span().end as usize..];
        let named = |e: &ParsedExpr| matches!(e.kind(), ParsedExprKind::Path(n) if n.len() == 1);
        self.painted.cursor.is_some()
            && rest.chars().all(|c| c == ' ')
            && matches!(v.kind(), ValueKind::Expression(e) if named(e))
    }

    /// The names of a text without a tree, those that no further text changes:
    /// `@name`, the value before a `|>`, and the function after one.
    fn open_text(&mut self) {
        let Ok(mut tokens) = Tokens::new(self.text, Mode::Statements) else {
            return;
        };
        // The two tokens before the one that is read.
        let (mut first, mut before) = (Token::LineEnd, Token::LineEnd);
        loop {
            let (token, at) = tokens.next();
            let next = tokens.peek().0;
            if let Token::Name(n) | Token::QuotedName(n) = &token {
                let begins = matches!(before, Token::LineEnd | Token::Rationale(_));
                let bound_first = before.is("=") && matches!(first, Token::Name(_));
                if before.is("workflow") && next.is("(") {
                    self.declare(n);
                } else if begins && next.is("=") {
                    self.bound.push(n.to_string());
                } else if before.is("@") {
                    let start = at.start - 1;
                    self.name(n, SourceSpan { start, ..at });
                } else if (begins || bound_first) && next.is("|>") {
                    self.name(n, at);
                } else if before.is("|>")
                    && next.is("(")
                    && !self.is_function(n)
                    && !is_expression_function(n)
                {
                    self.painted.unknown(at);
                }
            } else if matches!(token, Token::End) {
                return;
            }
            first = std::mem::replace(&mut before, token);
        }
    }

    /// The names of `v`. A bare name is a value of the session where
    /// `of_session`, and else the call that takes it decides what it names.
    fn value(&mut self, v: &Value, of_session: bool) {
        match v.kind() {
            ValueKind::Expression(e) => self.expression(e, of_session),
            ValueKind::Call(c) => self.call(c),
            ValueKind::List(items) => items.iter().for_each(|v| self.value(v, of_session)),
            ValueKind::Record(entries) => entries.iter().for_each(|e| self.value(e.value(), false)),
            ValueKind::Pipeline {
                expression: Some(e),
                ..
            } => self.expression(e, of_session),
            ValueKind::Pipeline { input, calls, .. } => {
                self.value(input, true);
                calls.iter().for_each(|c| self.call(c));
            }
            _ => {}
        }
    }

    fn call(&mut self, c: &Call) {
        if c.namespace().is_none() && !self.is_function(c.name().name()) {
            self.painted.unknown(c.name().span());
        }
        let removes = c.name().name() == REMOVE;
        for a in c.arguments() {
            self.value(a.value(), removes && a.name().is_none());
        }
    }

    fn expression(&mut self, e: &ParsedExpr, of_session: bool) {
        match e.kind() {
            ParsedExprKind::SessionValue(names) => self.name(&names[0].0, e.span()),
            ParsedExprKind::Path(names) if of_session => self.name(&names[0].0, e.span()),
            _ => (e.operands().iter()).for_each(|e| self.expression(e, of_session)),
        }
    }

    fn name(&mut self, name: &str, at: SourceSpan) {
        if self.session.get(name).is_none() && !self.bound.iter().any(|b| b == name) {
            self.painted.unknown(at);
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
        shown_at(text, None)
    }

    /// The parts of `text`, which is written at `cursor`.
    fn shown_at(text: &str, cursor: Option<usize>) -> String {
        let mut session = Session::new();
        let ran = session.run("labs = 1\ncutoff = 10", &mut Transcript::default());
        ran.expect("a session");
        let parts = session.highlight(text, cursor);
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
            (
                "a = 1\n\"\"\"\nb = 2 # c\n\"\"\"\n# d",
                "Number 1; Prose \"\"\"\nb = 2 # c\n\"\"\"; Comment # d",
            ),
            ("a = 1\n\"\"\"\nb = 2", "Number 1; Prose \"\"\"\nb = 2"),
            ("[\"é # a\", true]", "String \"é # a\"; Constant true"),
            (
                "labs |> filter(crp > @cutoff && !is_missing(age))",
                "Function filter; SessionValue @cutoff; Function is_missing",
            ),
            (
                "if a { b } else { c in [missing] }",
                "Word if; Unknown a; Unknown b; Word else; Unknown c; Word in; Constant missing",
            ),
            ("rule = 1", "Number 1"),
            (
                "workflow f(x: File) -> File { g(x) }",
                "Word workflow; Function f; Type File; Type File; Function g",
            ),
            (
                "workflow f(n: integer = 5, by: string = \"a\") -> File { g(n) }",
                "Word workflow; Function f; Type integer; Number 5; Type string; String \"a\"; \
                 Type File; Function g",
            ),
            (
                "workflow f(n: integer(min = 1) = 5, a: Array<string> = [\"b\"], c: double) -> File {\n  \
                 x = g({n: n})\n}",
                "Word workflow; Function f; Type integer; Argument min; Number 1; Number 5; \
                 Type Array; Type string; String \"b\"; Type double; Type File; Function g",
            ),
            (
                "args {\n  /// Why.\n  #[unit(\"mg/L\")]\n  a: double(min = 0) = 5,\n  \
                 b: Array<string>,\n}\nc = [a, b, d]",
                "Word args; Comment /// Why.; Word unit; String \"mg/L\"; Type double; Argument min; \
                 Number 0; Number 5; Type Array; Type string; Unknown d",
            ),
            ("args = 1", "Number 1"),
            (
                "labs |> filter(crp |> log() > 1)",
                "Function filter; Function log; Number 1",
            ),
            (
                "y = [mean((cutoff + 1) |> sqrt()), 2]",
                "Function mean; Number 1; Function sqrt; Number 2",
            ),
            (
                "labs |> filter(|v| v > v.v && any(w, .x > v)) |> sort(v)",
                "Function filter; Parameter v; Parameter v; Parameter v; Function any; \
                 Parameter .x; Parameter v; Function sort",
            ),
            (
                "map(x, |v| v + labs.x, v = v)\nv",
                "Function map; Parameter v; Parameter v; Argument v; Unknown v",
            ),
            (
                "labs |> sort([\"crp\"], descending = [\"crp\"])",
                "Function sort; String \"crp\"; Argument descending; String \"crp\"",
            ),
            (
                "x = f({a: g(n = 1)}, b = (n))",
                "Unknown f; Unknown g; Argument n; Number 1; Argument b",
            ),
            (
                "map(x, |v| round(v, digits = v))",
                "Function map; Parameter v; Function round; Parameter v; Argument digits; Parameter v",
            ),
            ("", ""),
        ] {
            assert_eq!(shown(text), expected, "{text}");
        }
    }

    #[test]
    fn a_type_in_a_help_has_one_color_with_or_without_limits() {
        for (text, expected) in [
            ("string", "Type string"),
            ("Array<double, 2>", "Type Array; Type double; Number 2"),
            ("integer(min = 1)", "Type integer; Argument min; Number 1"),
            (
                "categorical(levels = [\"a\", \"b\"])",
                "Type categorical; Argument levels; String \"a\"; String \"b\"",
            ),
            (
                "optional(Array<string>)",
                "Type optional; Type Array; Type string",
            ),
            ("output_file()", "Function output_file"),
            ("crp > 10", "Number 10"),
            ("~", ""),
        ] {
            let parts = highlight_code(text).into_iter();
            let parts = parts.filter(|(k, _)| *k != Highlight::Plain);
            let parts: Vec<_> = parts.map(|(k, p)| format!("{k:?} {p}")).collect();
            assert_eq!(parts.join("; "), expected, "{text}");
        }
    }

    /// A line that is right in the end has no mark while it is written, at the
    /// place of each character.
    #[test]
    fn a_right_line_has_no_mark_while_it_is_written() {
        for line in [
            "labz = read_table(\"labs.csv\") # a file",
            "high = labs |> filter(crp > @cutoff && !is_missing(age))",
            "labs |> select([\"site\", \"crp\"]) |> sort([\"crp\"], descending = [\"crp\"])",
            "adult = rule(if age >= 1.5e3 { crp in [1, missing] } else { true })",
            "labs |> set({a: -crp / 2, `b c`: \"\\u{e9}\\n\"}, by = [\"site\"])",
            "a = 1\na |> join(labs, by = [\"k\"])",
            "high = labs |> filter(crp > 1 || all(doses, |dose| dose > @cutoff))",
            "high = labs |> filter(crp |> log() > 1 && (age |> sqrt()) > @cutoff)",
            "y = mean(cutoff |> sqrt()) + (cutoff |> abs())",
        ] {
            for (n, _) in line.char_indices().chain([(line.len(), ' ')]) {
                let parts = shown_at(&line[..n], Some(n));
                let marked = parts.contains("Unknown") || parts.contains("Error");
                assert!(!marked, "{}: {parts}", &line[..n]);
            }
        }
    }

    /// A mark shows as soon as nothing that follows corrects its place.
    #[test]
    fn a_wrong_line_has_its_mark_once_it_is_certain() {
        for (text, expected) in [
            ("labz", ""),
            ("labz ", ""),
            ("labz =", ""),
            ("labz |> ", "Unknown labz"),
            ("a = labz", ""),
            ("a = labz |> f", "Unknown labz; Function f"),
            ("labs |> filtr", "Function filtr"),
            ("labs |> filtr(", "Unknown filtr"),
            ("filtr(labs, crp > ", "Function filtr"),
            ("filtr(labs, crp)", "Unknown filtr"),
            (
                "labs |> filter(crp > @cutof",
                "Function filter; SessionValue @cutof",
            ),
            (
                "labs |> filter(crp > @cutof ",
                "Function filter; Unknown @cutof",
            ),
            ("a = )", ""),
            ("a = ) ", "Error )"),
            ("a = 1. ", "Error 1."),
            ("a = \"b\\q", "String \"b\\q"),
            ("a = \"b\\qr", "String \"b; Error \\q; String r"),
        ] {
            assert_eq!(shown_at(text, Some(text.len())), expected, "{text}");
        }
        // The word at the cursor, in the middle of a text.
        let line = "x = lab |> filter(crp > 1)";
        for (cursor, marked) in [(0, true), (4, false), (7, false), (8, true)] {
            let parts = shown_at(line, Some(cursor));
            assert_eq!(parts.contains("Unknown lab"), marked, "{cursor}: {parts}");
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
            ("x = sort(labs, by = [", "Function sort; Argument by"),
            ("rule(a &", "Function rule"),
            ("labs |> set({a: 1,\n", "Function set; Number 1"),
        ] {
            assert_eq!(shown_at(text, Some(text.len())), expected, "{text}");
        }
    }

    /// A call of a workflow that the session or the text before declares is that of a function.
    #[test]
    fn a_call_of_a_declared_workflow_has_no_mark() {
        let declared = "workflow sorted(a: File) -> File {\n  \
                        program(\"sort\", [a], stdout = output_file(\"o.txt\"))\n}";
        let mut session = Session::new();
        let ran = session.run(declared, &mut Transcript::default());
        ran.expect("a workflow");
        let in_text = declared.replace("sorted", "again");
        for (text, unknown) in [
            ("sorted(File(\"a.txt\"))".to_string(), None),
            ("File(\"a.txt\") |> sorted()".to_string(), None),
            (format!("{in_text}\nagain(File(\"a.txt\"))"), None),
            (
                format!("{in_text}\nx = File(\"a.txt\") |> again() |> so"),
                None,
            ),
            ("again(File(\"a.txt\"))".to_string(), Some("again")),
            (format!("again(1)\n{in_text}"), Some("again")),
            ("sorted = 1\nsorted(2)".to_string(), Some("sorted")),
        ] {
            let parts = session.highlight(&text, None);
            let found = parts.iter().find(|(k, _)| *k == Highlight::Unknown);
            assert_eq!(found.map(|(_, p)| *p), unknown, "{text}");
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
