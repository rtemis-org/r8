//! The parser of statements, by recursive descent over the cursor of
//! `rtemis-r8-parser`, which reads each expression.
//!
//! `name(...)` is an expression where `name` is a function of the dialect, and
//! a call otherwise. A call stands as a whole value alone: `log(crp) + 1` is an
//! expression, and `read_table("a.csv") + 1` is refused.

use rtemis_r8_parser::{
    MAX_EXPRESSION_DEPTH, Mode, SourceSpan, Token, Tokens, is_expression_function, is_identifier,
    is_infix,
};

use crate::error::{Expected, SyntaxError, SyntaxErrorKind as K};
use crate::tree::{Argument, Call, Identifier, Script, Statement, StatementKind, Value, ValueKind};

type Parse<T> = Result<T, SyntaxError>;

/// The statements of `text`, or its first refusal. Calls nest at most
/// [`MAX_EXPRESSION_DEPTH`] levels, beside the levels of each expression.
pub fn parse(text: &str) -> Result<Script, SyntaxError> {
    read(text).map_err(|e| {
        // Another line can complete the text where the end of its last line
        // changes nothing: the refusal is still of the end of the text.
        let line = || format!("{}\n", text.trim_end());
        if e.is_at_end() && read(&line()).is_err_and(|e| e.is_at_end()) {
            e.into_incomplete()
        } else {
            e
        }
    })
}

fn read(text: &str) -> Parse<Script> {
    let mut p = Parser {
        tokens: Tokens::new(text, Mode::Statements)?,
        depth: 0,
    };
    let mut statements = Vec::new();
    loop {
        match p.tokens.peek().0 {
            Token::End => return Ok(Script { statements }),
            Token::LineEnd => {
                p.tokens.next();
            }
            _ => statements.push(p.statement()?),
        }
    }
}

struct Parser {
    tokens: Tokens,
    depth: u32,
}

fn refuse(kind: K, at: SourceSpan) -> SyntaxError {
    SyntaxError::new(kind, at)
}

fn join(a: SourceSpan, b: SourceSpan) -> SourceSpan {
    SourceSpan {
        start: a.start,
        end: b.end,
    }
}

impl Parser {
    /// The refusal of the token at the position, where the grammar takes
    /// `expected`.
    fn unexpected(&self, expected: Expected) -> SyntaxError {
        let (token, at) = self.tokens.peek();
        let found = token.found();
        refuse(K::Unexpected { expected, found }, at)
    }

    /// Passes over the token `p`, or refuses the one found.
    fn expect(&mut self, p: &str, expected: Expected) -> Parse<SourceSpan> {
        if self.tokens.peek().0.is(p) {
            Ok(self.tokens.next().1)
        } else {
            Err(self.unexpected(expected))
        }
    }

    /// Passes over the end of one line, where the statement goes on: after
    /// `=` and `|>`. An empty line then stands where a value must, and ends the
    /// statement with a refusal.
    fn next_line(&mut self) {
        if *self.tokens.peek().0 == Token::LineEnd {
            self.tokens.next();
        }
    }

    fn statement(&mut self) -> Parse<Statement> {
        let (first, start) = self.tokens.peek();
        if first.is("|>") || is_infix(first) {
            let operator = match first {
                Token::Punctuation(p) => (*p).into(),
                Token::Name(n) => n.as_str().into(),
                _ => unreachable!("an operator is punctuation or a word"),
            };
            return Err(refuse(K::OperatorAtStart { operator }, start));
        }
        self.arrow_binding()?;
        let kind = if self.tokens.peek_nth(1).0.is("=") {
            let name = self.bound_name()?;
            self.tokens.next();
            self.next_line();
            let value = self.pipeline()?;
            StatementKind::Binding { name, value }
        } else {
            StatementKind::Value(self.pipeline()?)
        };
        let value = match &kind {
            StatementKind::Binding { value, .. } | StatementKind::Value(value) => value.span,
        };
        let span = join(start, value);
        match self.tokens.peek().0 {
            Token::LineEnd | Token::End => Ok(Statement { kind, span }),
            t if t.is("=") => Err(refuse(K::BindingTargetInvalid, span)),
            _ => Err(self.unexpected(Expected::EndOfStatement)),
        }
    }

    /// Refuses `name <- value`: a name, a `<`, and a `-` that touches it.
    fn arrow_binding(&self) -> Parse<()> {
        let [name, less, minus] = [0, 1, 2].map(|n| self.tokens.peek_nth(n));
        let (Token::Name(n) | Token::QuotedName(n)) = name.0 else {
            return Ok(());
        };
        if less.0.is("<") && minus.0.is("-") && less.1.end == minus.1.start {
            let kind = K::ArrowBinding {
                name: n.as_str().into(),
            };
            return Err(refuse(kind, join(less.1, minus.1)));
        }
        Ok(())
    }

    /// The name before the `=` of a binding.
    fn bound_name(&mut self) -> Parse<Identifier> {
        match self.tokens.next() {
            (Token::Name(n), span) if is_identifier(&n) => Ok(Identifier {
                name: n.into(),
                span,
            }),
            (Token::Name(n) | Token::QuotedName(n), span) => {
                Err(refuse(K::BindingNameInvalid { name: n.into() }, span))
            }
            (_, span) => Err(refuse(K::BindingTargetInvalid, span)),
        }
    }

    /// `value { "|>" call }`.
    fn pipeline(&mut self) -> Parse<Value> {
        let input = self.value()?;
        let mut calls = Vec::new();
        while self.tokens.peek().0.is("|>") {
            self.tokens.next();
            self.next_line();
            calls.push(self.piped_call()?);
        }
        let Some(last) = calls.last() else {
            return Ok(input);
        };
        let span = join(input.span, last.span);
        let kind = ValueKind::Pipeline {
            input: Box::new(input),
            calls: calls.into(),
        };
        Ok(Value { kind, span })
    }

    /// The call after `|>`, which names every function, those of the dialect
    /// included.
    fn piped_call(&mut self) -> Parse<Call> {
        let (token, at) = self.tokens.peek();
        let Token::Name(n) = token else {
            return Err(self.unexpected(Expected::CallAfterPipe));
        };
        let after = self.tokens.peek_nth(1).0;
        if !after.is("(") && !after.is("::") {
            let name = n.as_str().into();
            return Err(refuse(K::PipedNameWithoutCall { name }, at));
        }
        self.call()
    }

    /// A call or an expression.
    fn value(&mut self) -> Parse<Value> {
        let (token, at) = self.tokens.peek();
        if matches!(token, Token::LineEnd | Token::End) {
            return Err(self.unexpected(Expected::Value));
        }
        let after = self.tokens.peek_nth(1).0;
        let qualified = matches!(token, Token::Name(_)) && after.is("::");
        let called = matches!(token, Token::Name(n)
            if after.is("(") && !is_expression_function(n));
        if qualified {
            // A typed function's call is an operand of the dialect too:
            // `stats::scaled(x = crp) > 1.0`.
            let start = self.tokens.position();
            let read = self.tokens.expression().ok();
            let end = self.tokens.position();
            self.tokens.set_position(start);
            let call = self.call();
            return match (read, call) {
                // The expression goes on where the call has ended.
                (Some(e), Ok(call)) if self.tokens.position() < end => {
                    debug_assert!(call.span.end <= e.span().end);
                    self.tokens.set_position(end);
                    Ok(expression(e))
                }
                (read, Ok(mut call)) => {
                    self.ends(&call)?;
                    call.expression = read.map(Box::new);
                    Ok(called_value(call))
                }
                (_, Err(e)) => Err(e),
            };
        }
        if called {
            let call = self.call()?;
            self.ends(&call)?;
            return Ok(called_value(call));
        }
        let e = self.tokens.expression()?;
        debug_assert!(at.start <= e.span().start);
        Ok(expression(e))
    }

    /// Refuses an operator after `call`, which stands as a whole value.
    fn ends(&self, call: &Call) -> Parse<()> {
        if is_infix(self.tokens.peek().0) {
            let name = call.name.name.clone();
            return Err(refuse(K::CallAsOperand { name }, call.span));
        }
        Ok(())
    }

    /// `[namespace ::] name ( [argument { "," argument } [","]] )`, at a name.
    fn call(&mut self) -> Parse<Call> {
        let mut name = self.function_name()?;
        let start = name.span;
        let mut namespace = None;
        if self.tokens.peek().0.is("::") {
            self.tokens.next();
            namespace = Some(name);
            name = self.function_name()?;
        }
        self.expect("(", Expected::OpeningParenthesis)?;
        self.depth += 1;
        if self.depth > MAX_EXPRESSION_DEPTH {
            return Err(refuse(K::TooDeep, name.span));
        }
        let arguments = self.arguments()?;
        self.depth -= 1;
        let end = self.expect(")", Expected::CommaOrClosingParenthesis)?;
        Ok(Call {
            namespace,
            name,
            arguments: arguments.into(),
            expression: None,
            span: join(start, end),
        })
    }

    fn function_name(&mut self) -> Parse<Identifier> {
        match self.tokens.peek().0 {
            Token::Name(n) => {
                let name = n.as_str().into();
                let span = self.tokens.next().1;
                Ok(Identifier { name, span })
            }
            _ => Err(self.unexpected(Expected::FunctionName)),
        }
    }

    /// The arguments up to the closing parenthesis, a comma after the last
    /// accepted.
    fn arguments(&mut self) -> Parse<Vec<Argument>> {
        let mut out: Vec<Argument> = Vec::new();
        while !self.tokens.peek().0.is(")") {
            let argument = self.argument()?;
            let named = |a: &Argument| a.name.as_ref().map(|n| n.name.clone());
            match &argument.name {
                Some(n) if out.iter().any(|a| named(a).as_ref() == Some(&n.name)) => {
                    let name = n.name.clone();
                    return Err(refuse(K::ArgumentRepeated { name }, n.span));
                }
                None if out.last().is_some_and(|a| a.name.is_some()) => {
                    let at = argument.value.span;
                    return Err(refuse(K::ArgumentPositionalAfterNamed, at));
                }
                _ => out.push(argument),
            }
            if !self.tokens.peek().0.is(",") {
                break;
            }
            self.tokens.next();
        }
        Ok(out)
    }

    /// `[name "="] value`.
    fn argument(&mut self) -> Parse<Argument> {
        let named = self.tokens.peek_nth(1).0.is("=");
        let name = match self.tokens.peek().0 {
            Token::Name(_) if named => {
                let name = self.function_name()?;
                self.tokens.next();
                Some(name)
            }
            _ => None,
        };
        let value = self.value()?;
        Ok(Argument { name, value })
    }
}

fn expression(e: rtemis_r8_parser::ParsedExpr) -> Value {
    let span = e.span();
    let kind = ValueKind::Expression(e);
    Value { kind, span }
}

fn called_value(call: Call) -> Value {
    let span = call.span;
    let kind = ValueKind::Call(call);
    Value { kind, span }
}
