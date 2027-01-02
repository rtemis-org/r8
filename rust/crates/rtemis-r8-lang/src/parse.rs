//! The parser of statements, by recursive descent over the cursor of
//! `rtemis-r8-parser`, which reads each expression.
//!
//! `name(...)` is an expression where `name` is a function of the dialect, and
//! a call otherwise. A call stands as a whole value alone: `log(crp) + 1` is an
//! expression, and `read_table("a.csv") + 1` is refused. A list stands as a
//! whole value or as an operand, which the token after its bracket decides.

use rtemis_r8_parser::{
    MAX_EXPRESSION_DEPTH, Mode, Operator, ParseErrorKind, ParsedExpr, ParsedExprKind, SourceSpan,
    Token, TokenFound, Tokens, is_column_name, is_expression_function, is_identifier, is_infix,
};

use crate::error::{ExpectedPart, RationalePlace, SyntaxError, SyntaxErrorKind as K};
use crate::metadata::check_metadata;
use crate::tree::{
    Argument, Call, Entry, Identifier, Parameter, Rationale, Script, ScriptArgument, Statement,
    StatementKind, TypeName, Value, ValueKind, Workflow,
};

mod assertion;
mod declare;

/// The words that begin a declaration. A value takes none of them as its name, and a column
/// can: `filter(trait == "height")`.
const DECLARING: [&str; 7] = ["const", "enum", "fn", "impl", "struct", "trait", "workflow"];

type Parse<T> = Result<T, SyntaxError>;

/// The statements of `text`, or its first refusal. Calls, lists, and
/// records nest at most [`MAX_EXPRESSION_DEPTH`] levels, beside the levels of each expression.
pub fn parse(text: &str) -> Result<Script, SyntaxError> {
    read(text).map_err(|e| {
        // Another line can complete the text where the end of its last line
        // changes nothing: the refusal is still of the end of the text.
        let line = || format!("{}\n", text.trim_end());
        if e.is_open_passage() {
            return e.into_incomplete();
        }
        if e.is_at_end() && read(&line()).is_err_and(|e| e.is_at_end()) {
            e.into_incomplete()
        } else {
            e
        }
    })
}

fn read(text: &str) -> Parse<Script> {
    let mut p = Parser::new(text, Tokens::new(text, Mode::Statements)?);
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

pub(crate) struct Parser {
    pub(crate) tokens: Tokens,
    pub(crate) depth: u32,
    before: Before,
    /// Whether the position is within the braces of a `workflow`.
    in_workflow: bool,
    /// The byte at which each line of the text begins.
    lines: Vec<u32>,
    /// The lines that hold no character, from 1.
    empty_lines: Vec<usize>,
    /// The names that the statements before define, each with its line, from 1, and whether it
    /// is a constant. The steps of a workflow are none of them.
    defined: Vec<(Box<str>, usize, bool)>,
}

/// What stands before a statement.
#[derive(Clone, Copy, PartialEq)]
enum Before {
    Nothing,
    /// The block `metadata` alone.
    Metadata,
    /// The block `args`, after the block `metadata` where the text has one.
    Arguments,
    /// Another statement.
    Statement,
}

fn refuse(kind: K, at: SourceSpan) -> SyntaxError {
    SyntaxError::new(kind, at)
}

fn statement(kind: StatementKind, span: SourceSpan) -> Statement {
    Statement {
        kind,
        span,
        rationale: None,
    }
}

fn join(a: SourceSpan, b: SourceSpan) -> SourceSpan {
    SourceSpan {
        start: a.start,
        end: b.end,
    }
}

impl Parser {
    /// A parser at the position of `tokens`, those of `text`, outside every bracket.
    pub(crate) fn new(text: &str, tokens: Tokens) -> Parser {
        let ends = text.match_indices('\n').map(|(i, _)| i as u32 + 1);
        Parser {
            tokens,
            depth: 0,
            before: Before::Nothing,
            in_workflow: false,
            lines: std::iter::once(0).chain(ends).collect(),
            empty_lines: text
                .lines()
                .enumerate()
                .filter(|(_, l)| l.trim().is_empty())
                .map(|(i, _)| i + 1)
                .collect(),
            defined: Vec::new(),
        }
    }

    /// Leaves every bracket, for the statement after a refused one.
    pub(crate) fn leave_brackets(&mut self) {
        self.depth = 0;
        self.in_workflow = false;
    }

    /// The line of the byte `at`, from 1.
    fn line(&self, at: u32) -> usize {
        self.lines.partition_point(|&b| b <= at)
    }

    /// The refusal of the token at the position, where the grammar takes
    /// `expected`.
    fn unexpected(&self, expected: ExpectedPart) -> SyntaxError {
        let (token, at) = self.tokens.peek();
        let found = token.found();
        refuse(K::Unexpected { expected, found }, at)
    }

    /// Passes over the token `p`, or refuses the one found.
    fn expect(&mut self, p: &str, expected: ExpectedPart) -> Parse<SourceSpan> {
        if self.tokens.peek().0.is(p) {
            Ok(self.tokens.next().1)
        } else {
            Err(self.unexpected(expected))
        }
    }

    /// Passes over the end of one line, where the statement goes on: after
    /// `=`, `|>`, and `->`. An empty line then stands where a value must, and ends the
    /// statement with a refusal.
    fn next_line(&mut self) {
        if *self.tokens.peek().0 == Token::LineEnd {
            self.tokens.next();
        }
    }

    /// The statement at the position with the lines of `///` above it.
    fn statement(&mut self) -> Parse<Statement> {
        let rationale = self.rationale();
        self.statement_below(rationale)
    }

    /// Passes over the lines of `///` at the position.
    pub(crate) fn rationale(&mut self) -> Option<Rationale> {
        let mut lines = Vec::new();
        let mut span = self.tokens.peek().1;
        while let (Token::Rationale(line), at) = self.tokens.peek() {
            lines.push(line.clone());
            span.end = at.end;
            self.tokens.next();
        }
        (!lines.is_empty()).then(|| Rationale {
            text: lines.join("\n").into(),
            span,
        })
    }

    /// The statement at the position, directly below the lines `rationale`, which stand above a
    /// statement that defines a name. A refused one stands before the next as well.
    pub(crate) fn statement_below(&mut self, rationale: Option<Rationale>) -> Parse<Statement> {
        let misplaced = |place, at| refuse(K::RationaleMisplaced(place), at);
        if let Some(rationale) = &rationale {
            let place = match self.tokens.peek().0 {
                Token::LineEnd => Some(RationalePlace::AboveEmptyLine),
                Token::End => Some(RationalePlace::AboveEnd),
                t if self.in_workflow && t.is("}") => Some(RationalePlace::AboveClosingBrace),
                _ => None,
            };
            if let Some(place) = place {
                return Err(misplaced(place, rationale.span));
            }
        }
        let mut statement = self.statement_alone().map_err(|e| match e.found() {
            Some(TokenFound::Rationale) => misplaced(RationalePlace::InStatement, e.span()),
            _ => e,
        })?;
        let is_named = matches!(
            statement.kind,
            StatementKind::Binding { .. }
                | StatementKind::Workflow(_)
                | StatementKind::Struct(_)
                | StatementKind::Table(_)
                | StatementKind::Enum(_)
                | StatementKind::Type(_)
        );
        match rationale {
            Some(rationale) if !is_named => {
                let place = match statement.kind {
                    StatementKind::Assertion(_) => RationalePlace::AboveAssertion,
                    _ => RationalePlace::AboveUnnamed,
                };
                Err(misplaced(place, rationale.span))
            }
            rationale => {
                statement.rationale = rationale.filter(|r| !r.text.trim().is_empty());
                Ok(statement)
            }
        }
    }

    /// Adds `name` to those defined, a constant where `is_constant`. A name has one definition
    /// where one of its definitions is a constant.
    fn define(&mut self, name: &Identifier, is_constant: bool) -> Parse<()> {
        if self.in_workflow {
            return Ok(());
        }
        let line = self.line(name.span.start);
        let before = self.defined.iter().find(|(n, ..)| *n == name.name);
        match before {
            Some((_, first, was_constant)) if is_constant || *was_constant => {
                let kind = K::ConstantRepeated {
                    name: name.name.clone(),
                    lines: [*first, line],
                };
                Err(refuse(kind, name.span))
            }
            Some(_) => Ok(()),
            None => {
                self.defined.push((name.name.clone(), line, is_constant));
                Ok(())
            }
        }
    }

    fn statement_alone(&mut self) -> Parse<Statement> {
        let before = std::mem::replace(&mut self.before, Before::Statement);
        // No statement that a line could go on stands before it.
        let alone = before != Before::Statement;
        let start = self.tokens.peek().1;
        let attributes = self.attributes_of_statement()?;
        let first = self.tokens.peek().0;
        // `in = 1` gives a name a value, and `in` is no name.
        let is_bound = matches!(first, Token::Name(_)) && self.tokens.peek_nth(1).0.is("=");
        if !is_bound && (first.is("|>") || is_infix(first)) && !(alone && first.is("-")) {
            let operator = match first {
                Token::Punctuation(p) => (*p).into(),
                Token::Name(n) => n.as_str().into(),
                _ => unreachable!("an operator is punctuation or a word"),
            };
            return Err(refuse(K::OperatorAtStart { operator }, start));
        }
        let is_constant = first.is("const") && !is_bound;
        self.arrow_binding(usize::from(is_constant))?;
        let second = self.tokens.peek_nth(1).0;
        let named = matches!(second, Token::Name(_) | Token::QuotedName(_)) && !is_infix(second);
        // The closing brace of a declaration.
        let mut end = start;
        let kind = if first.is("namespace") && named {
            if !alone {
                return Err(refuse(K::NamespaceNotFirst, start));
            }
            self.tokens.next();
            StatementKind::Namespace(self.bound_name()?)
        } else if first.is("metadata") && second.is("{") {
            if before != Before::Nothing {
                return Err(refuse(K::MetadataNotFirst, start));
            }
            self.before = Before::Metadata;
            self.tokens.next();
            let record = self.record(false)?;
            check_metadata(&record)?;
            StatementKind::Metadata(record)
        } else if first.is("args") && second.is("{") {
            if !matches!(before, Before::Nothing | Before::Metadata) || self.in_workflow {
                return Err(refuse(K::ArgumentsNotFirst, start));
            }
            self.before = Before::Arguments;
            self.tokens.next();
            let (arguments, brace) = self.script_arguments()?;
            end = brace;
            StatementKind::Arguments(arguments)
        } else if first.is("workflow") && named {
            if self.in_workflow {
                return Err(refuse(K::WorkflowNested, start));
            }
            self.tokens.next();
            let (workflow, brace) = self.workflow()?;
            end = brace;
            StatementKind::Workflow(workflow)
        } else if first.is(assertion::ASSERT) && (named || second.is("{")) {
            if self.in_workflow {
                return Err(refuse(K::AssertionInWorkflow, start));
            }
            let assertion;
            (assertion, end) = self.assertion()?;
            StatementKind::Assertion(assertion)
        } else if let Some(word) = self.declares_type() {
            if self.in_workflow {
                return Err(refuse(K::DeclarationInWorkflow { word }, start));
            }
            let declared;
            (declared, end) = self.declaration(word, attributes)?;
            declared
        } else if second.is("=") || is_constant && named {
            if is_constant {
                if self.in_workflow {
                    return Err(refuse(K::ConstantInWorkflow, start));
                }
                self.tokens.next();
            }
            let name = self.bound_name()?;
            self.expect("=", ExpectedPart::ValueOfConstant)?;
            self.next_line();
            let value = self.pipeline()?;
            StatementKind::Binding {
                name,
                value,
                is_constant,
            }
        } else {
            StatementKind::Value(self.pipeline()?)
        };
        match &kind {
            StatementKind::Binding {
                name, is_constant, ..
            } => self.define(name, *is_constant)?,
            StatementKind::Workflow(w) => self.define(w.name(), false)?,
            StatementKind::Struct(s) => self.define(s.name(), false)?,
            StatementKind::Table(t) => self.define(t.name(), false)?,
            StatementKind::Enum(e) => self.define(e.name(), false)?,
            StatementKind::Type(t) => self.define(t.name(), false)?,
            StatementKind::Arguments(arguments) => {
                for a in arguments {
                    self.define(a.parameter.name(), true)?;
                }
            }
            _ => {}
        }
        let last = match &kind {
            StatementKind::Namespace(name) => name.span,
            StatementKind::Binding { value, .. }
            | StatementKind::Value(value)
            | StatementKind::Metadata(value) => value.span,
            StatementKind::Workflow(_)
            | StatementKind::Struct(_)
            | StatementKind::Table(_)
            | StatementKind::Enum(_)
            | StatementKind::Type(_)
            | StatementKind::Assertion(_)
            | StatementKind::Arguments(_) => end,
        };
        let span = join(start, last);
        match self.tokens.peek().0 {
            Token::LineEnd | Token::End => Ok(statement(kind, span)),
            t if self.in_workflow && t.is("}") => Ok(statement(kind, span)),
            t if t.is("=") => Err(refuse(K::BindingTargetInvalid, span)),
            _ => Err(self.unexpected(ExpectedPart::EndOfStatement)),
        }
    }

    /// `name ( [parameter { "," parameter } [","]] ) "->" type "{" step { step } "}"`, the
    /// text after `workflow`, and the place of its last brace. The arrow and the braces may each begin a line.
    fn workflow(&mut self) -> Parse<(Workflow, SourceSpan)> {
        let name = self.bound_name()?;
        self.expect("(", ExpectedPart::ParametersOfWorkflow)?;
        let parameters = self.items(")", name.span, Parser::parameter)?;
        self.expect(")", ExpectedPart::CommaOrClosingParenthesis)?;
        self.line_before("->");
        self.expect("->", ExpectedPart::TypeOfResult)?;
        self.next_line();
        let (result, tables) = self.typed()?;
        self.line_before("{");
        self.expect("{", ExpectedPart::StepsOfWorkflow)?;
        self.in_workflow = true;
        let mut steps = Vec::new();
        loop {
            match self.tokens.peek().0 {
                Token::LineEnd => {
                    self.tokens.next();
                }
                t if t.is("}") && steps.is_empty() => {
                    return Err(self.unexpected(ExpectedPart::Step));
                }
                t if t.is("}") => break,
                Token::End => return Err(self.unexpected(ExpectedPart::ClosingBraceOfWorkflow)),
                _ => steps.push(self.statement()?),
            }
        }
        let end = self.tokens.next().1;
        self.in_workflow = false;
        let workflow = Workflow {
            name,
            parameters: parameters.into(),
            result,
            tables,
            steps: steps.into(),
        };
        Ok((workflow, end))
    }

    /// Passes over the end of a line where the next one begins with `p`, or where the
    /// text ends, which another line can then complete.
    fn line_before(&mut self, p: &str) {
        let after = self.tokens.peek_nth(1).0;
        if *self.tokens.peek().0 == Token::LineEnd && (after.is(p) || *after == Token::End) {
            self.tokens.next();
        }
    }

    /// `"{" [argument { "," argument } [","]] "}"` of the block `args`, and the place of its
    /// last brace.
    fn script_arguments(&mut self) -> Parse<(Box<[ScriptArgument]>, SourceSpan)> {
        let start = self.tokens.next().1;
        let read = self.items("}", start, Parser::script_argument);
        let read = read.and_then(|arguments| {
            let end = self.expect("}", ExpectedPart::CommaOrClosingBrace)?;
            Ok((arguments.into(), end))
        });
        read.map_err(declare::misplaced_in_member)
    }

    /// `{ "///" text } { attribute } name ":" type ["=" value]`, added to the `arguments`
    /// before it.
    fn script_argument(&mut self, arguments: &mut Vec<ScriptArgument>) -> Parse<()> {
        let rationale = self.rationale_of_member()?;
        let attributes = self.attributes(&ScriptArgument::ATTRIBUTES, &[])?;
        let (token, at) = self.tokens.peek();
        if token.is("optional")
            && let Token::Name(n) | Token::QuotedName(n) = self.tokens.peek_nth(1).0
        {
            let name = n.as_str().into();
            return Err(refuse(K::ScriptArgumentOptional { name }, at));
        }
        if let Token::Name(n) = token {
            if arguments.iter().any(|a| *a.parameter.name.name == **n) {
                let name = n.as_str().into();
                return Err(refuse(K::ScriptArgumentRepeated { name }, at));
            }
            if n == "help" {
                return Err(refuse(K::ScriptArgumentReserved, at));
            }
        }
        let parameter =
            self.declared([ExpectedPart::ArgumentName, ExpectedPart::TypeOfArgument])?;
        arguments.push(ScriptArgument {
            parameter,
            attributes,
            rationale,
        });
        Ok(())
    }

    /// `name ":" type ["=" value]`, added to the `parameters` before it.
    fn parameter(&mut self, parameters: &mut Vec<Parameter>) -> Parse<()> {
        let (token, at) = self.tokens.peek();
        if let Token::Name(n) = token
            && parameters.iter().any(|p| *p.name.name == **n)
        {
            let name = n.as_str().into();
            return Err(refuse(K::ParameterRepeated { name }, at));
        }
        let parameter =
            self.declared([ExpectedPart::ParameterName, ExpectedPart::TypeOfParameter])?;
        parameters.push(parameter);
        Ok(())
    }

    /// `name ":" type ["=" value]`, of which a refusal expects `parts`: a name with its type,
    /// and the type after a name.
    fn declared(&mut self, parts: [ExpectedPart; 2]) -> Parse<Parameter> {
        if !matches!(self.tokens.peek().0, Token::Name(_) | Token::QuotedName(_)) {
            return Err(self.unexpected(parts[0]));
        }
        let name = self.bound_name()?;
        self.expect(":", parts[1])?;
        let (ty, tables) = self.typed()?;
        let mut default = None;
        if self.tokens.peek().0.is("=") {
            self.tokens.next();
            default = Some(self.value()?);
        }
        Ok(Parameter {
            name,
            ty,
            tables,
            default,
        })
    }

    /// Refuses `name <- value` at the token `from` after the position: a name, a `<`, and a `-`
    /// that touches it.
    fn arrow_binding(&self, from: usize) -> Parse<()> {
        let [name, less, minus] = [0, 1, 2].map(|n| self.tokens.peek_nth(from + n));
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

    /// The name of a binding or a namespace.
    fn bound_name(&mut self) -> Parse<Identifier> {
        match self.tokens.next() {
            (Token::Name(n), span) if is_identifier(&n) && !DECLARING.contains(&&*n) => {
                Ok(Identifier {
                    name: n.into(),
                    span,
                })
            }
            (Token::Name(n) | Token::QuotedName(n), span) => {
                Err(refuse(K::NameNotIdentifier { name: n.into() }, span))
            }
            (_, span) => Err(refuse(K::BindingTargetInvalid, span)),
        }
    }

    /// `value { "|>" call }`.
    fn pipeline(&mut self) -> Parse<Value> {
        let start = self.tokens.position();
        let input = self.value()?;
        self.piped(input, start)
    }

    /// The pipeline that goes on after `input`, which begins at the token `start`, or
    /// `input` alone. A pipeline whose result an operator takes is an expression.
    fn piped(&mut self, input: Value, start: usize) -> Parse<Value> {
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
        let goes_on = is_infix(self.tokens.peek().0);
        let mut read = None;
        if goes_on || calls.iter().any(is_of_dialect) {
            let end = self.tokens.position();
            self.tokens.set_position(start);
            read = match self.tokens.piped_expression() {
                Ok(e) if goes_on => return Ok(expression(e)),
                Err(e) if goes_on && is_calculated(&input, &calls) => return Err(e.into()),
                // `labs |> head() > 1`.
                Err(_) if goes_on => return Err(refuse(K::PipelineMisplaced, span)),
                read => read.ok().map(Box::new),
            };
            self.tokens.set_position(end);
        }
        let kind = ValueKind::Pipeline {
            input: Box::new(input),
            calls: calls.into(),
            expression: read,
        };
        Ok(Value { kind, span })
    }

    /// `value`, an item of a list or an entry of a record, whose pipeline is an expression.
    fn item(&mut self) -> Parse<Value> {
        let start = self.tokens.position();
        let value = self.pipeline()?;
        self.calculated(value, start, true)
    }

    /// `value`, which begins at the token `start`, with a pipeline of functions of the
    /// dialect as the expression that it is, and every other pipeline refused where
    /// `is_part`.
    fn calculated(&mut self, value: Value, start: usize, is_part: bool) -> Parse<Value> {
        let ValueKind::Pipeline { input, calls, .. } = &value.kind else {
            return Ok(value);
        };
        if !is_part && !calls.iter().any(is_of_dialect) {
            return Ok(value);
        }
        let end = self.tokens.position();
        self.tokens.set_position(start);
        match self.tokens.piped_expression() {
            Ok(e) => Ok(expression(e)),
            Err(e) if is_calculated(input, calls) => Err(e.into()),
            Err(_) if is_part => Err(refuse(K::PipelineMisplaced, value.span)),
            Err(_) => {
                self.tokens.set_position(end);
                Ok(value)
            }
        }
    }

    /// The call after `|>`, which names every function, those of the dialect
    /// included.
    fn piped_call(&mut self) -> Parse<Call> {
        let (token, at) = self.tokens.peek();
        let Token::Name(n) = token else {
            return Err(self.unexpected(ExpectedPart::CallAfterPipe));
        };
        let after = self.tokens.peek_nth(1).0;
        if !after.is("(") && !after.is("::") {
            let name = n.as_str().into();
            return Err(refuse(K::PipedNameWithoutCall { name }, at));
        }
        self.call()
    }

    /// A list, a record, a rule, `nothing`, a call, or an expression.
    fn value(&mut self) -> Parse<Value> {
        let (token, at) = self.tokens.peek();
        if matches!(token, Token::LineEnd | Token::End) {
            return Err(self.unexpected(ExpectedPart::Value));
        }
        let after = self.tokens.peek_nth(1).0;
        let qualified = matches!(token, Token::Name(_)) && after.is("::");
        let is_of_both = matches!(token, Token::Name(n) if after.is("(") && is_of_both(n));
        let called = matches!(token, Token::Name(n)
            if after.is("(") && is_identifier(n) && !is_expression_function(n));
        if token.is("[") {
            let start = self.tokens.position();
            let list = self.list()?;
            if !is_infix(self.tokens.peek().0) {
                return Ok(list);
            }
            self.tokens.set_position(start);
        } else if token.is("(") {
            return self.parenthesized();
        } else if token.is("{") {
            return self.record(false);
        } else if token.is("nothing") && !after.is("(") && !after.is(".") && !is_infix(after) {
            self.tokens.next();
            let kind = ValueKind::Nothing;
            return Ok(Value { kind, span: at });
        }
        if qualified && let Some(variant) = self.variant_value()? {
            return Ok(variant);
        }
        if qualified || is_of_both {
            // A typed function's call is an operand of the dialect too:
            // `stats::scaled(x = crp) > 1.0`.
            let start = self.tokens.position();
            let read = match self.tokens.expression() {
                Err(e) if matches!(e.kind(), ParseErrorKind::OperatorBeforePipe { .. }) => {
                    return Err(e.into());
                }
                read => read.ok(),
            };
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
                (Some(e), Err(_)) if is_of_both => {
                    self.tokens.set_position(end);
                    Ok(expression(e))
                }
                (_, Err(e)) => Err(e),
            };
        }
        if called {
            let start = self.tokens.position();
            let call = self.call()?;
            // `map(x, sqrt) + 1`: over an array, the call gives an operand.
            let gives_array = is_array_function(&call.name.name);
            if !(gives_array && is_infix(self.tokens.peek().0)) {
                self.ends(&call)?;
                return Ok(called_value(call));
            }
            self.tokens.set_position(start);
        }
        let e = self.tokens.expression()?;
        debug_assert!(at.start <= e.span().start);
        Ok(expression(e))
    }

    /// `[namespace ::] enum :: variant` at the position, which no parenthesis follows; `None`
    /// where a call or a longer name stands there. The name of an enum begins with a capital:
    /// `stats::scaled` is a function whose parentheses are missing.
    fn variant_value(&mut self) -> Parse<Option<Value>> {
        let is_name = |n| matches!(self.tokens.peek_nth(n).0, Token::Name(_));
        let is_joined = |n| self.tokens.peek_nth(n).0.is("::") && is_name(n + 1);
        let n_names = 1 + (0..2).take_while(|n| is_joined(2 * n + 1)).count();
        let is_enum = |n: usize| matches!(self.tokens.peek_nth(n).0, Token::Name(n) if n.starts_with(char::is_uppercase));
        if n_names == 1
            || !is_enum(2 * (n_names - 2))
            || self.tokens.peek_nth(2 * n_names - 1).0.is("(")
        {
            return Ok(None);
        }
        let mut names = Vec::new();
        for i in 0..n_names {
            if i > 0 {
                self.tokens.next();
            }
            names.push(self.function_name()?);
        }
        let span = join(names[0].span, names[n_names - 1].span);
        let name = names.pop().expect("two names at least");
        let of = TypeName {
            name: names.pop().expect("two names at least"),
            namespace: names.pop(),
        };
        let kind = ValueKind::Variant { of, name };
        Ok(Some(Value { kind, span }))
    }

    /// An expression that begins with a parenthesis, or a call or a pipeline of tables in
    /// parentheses, `(labs |> head(5))`, which is the value of the call.
    fn parenthesized(&mut self) -> Parse<Value> {
        let start = self.tokens.position();
        let read = self.tokens.expression();
        let is_step = |e: &ParsedExpr| {
            matches!(e.kind(), ParsedExprKind::Call { op, .. }
                if matches!(op, Operator::Map | Operator::Filter))
        };
        if matches!(&read, Ok(e) if !is_step(e)) {
            return Ok(expression(read?));
        }
        let end = self.tokens.position();
        self.tokens.set_position(start);
        let open = self.tokens.next().1;
        if let Ok(value) = self.pipeline()
            && matches!(value.kind, ValueKind::Call(_) | ValueKind::Pipeline { .. })
            && self.tokens.peek().0.is(")")
        {
            let span = join(open, self.tokens.next().1);
            if !is_infix(self.tokens.peek().0) {
                return Ok(Value { span, ..value });
            }
        }
        self.tokens.set_position(end);
        Ok(expression(read?))
    }

    /// `[ [value { "," value } [","]] ]`.
    fn list(&mut self) -> Parse<Value> {
        let start = self.tokens.next().1;
        let items = self.items("]", start, |p, items| {
            items.push(p.item()?);
            Ok(())
        })?;
        let end = self.expect("]", ExpectedPart::CommaOrClosingBracket)?;
        let kind = ValueKind::List(items.into());
        let span = join(start, end);
        Ok(Value { kind, span })
    }

    /// `{ [entry { "," entry } [","]] }`, an entry `name ":" value`, or a
    /// calculation alone where `takes_unnamed`, in an argument of a call.
    fn record(&mut self, takes_unnamed: bool) -> Parse<Value> {
        let start = self.tokens.next().1;
        let entries = self.items("}", start, |p, entries: &mut Vec<Entry>| {
            if takes_unnamed && p.is_calculation() {
                let value = p.item()?;
                entries.push(Entry { name: None, value });
                return Ok(());
            }
            let name = p.entry_name()?;
            let same = |e: &Entry| e.name.as_ref().is_some_and(|n| n.name == name.name);
            if entries.iter().any(same) {
                return Err(refuse(K::EntryRepeated { name: name.name }, name.span));
            }
            p.expect(":", ExpectedPart::ColonAfterEntryName)?;
            let value = p.item()?;
            let name = Some(name);
            entries.push(Entry { name, value });
            Ok(())
        })?;
        let end = self.expect("}", ExpectedPart::CommaOrClosingBrace)?;
        let kind = ValueKind::Record(entries.into());
        let span = join(start, end);
        Ok(Value { kind, span })
    }

    /// Whether the entry that begins here is a calculation without a name. A name
    /// before `=` or before another value, as in `{crp mean(crp)}`, is the name of
    /// an entry whose colon is missing.
    fn is_calculation(&self) -> bool {
        let after = self.tokens.peek_nth(1).0;
        match self.tokens.peek().0 {
            Token::Name(_) | Token::QuotedName(_) => {
                let is_value = matches!(
                    after,
                    Token::Name(_) | Token::QuotedName(_) | Token::Number(..) | Token::String(_)
                );
                is_infix(after) || !(is_value || after.is(":") || after.is("="))
            }
            Token::Number(..) | Token::String(_) => true,
            t => ["(", "-", "!", "@"].iter().any(|p| t.is(p)),
        }
    }

    /// The name of an entry, a column's or a field's, written as an expression
    /// writes it: an identifier bare, and any other name in backticks.
    fn entry_name(&mut self) -> Parse<Identifier> {
        let (name, ticked) = match self.tokens.peek().0 {
            Token::Name(n) => (Box::<str>::from(n.as_str()), false),
            Token::QuotedName(n) => (n.as_str().into(), true),
            _ => return Err(self.unexpected(ExpectedPart::EntryName)),
        };
        let span = self.tokens.next().1;
        let kind = match (is_identifier(&name), ticked) {
            (true, false) => return Ok(Identifier { name, span }),
            (true, true) => K::EntryBackticksUnnecessary { name },
            (false, false) => K::EntryBackticksRequired { name },
            (false, true) if is_column_name(&name) => return Ok(Identifier { name, span }),
            (false, true) => K::EntryNameInvalid { name },
        };
        Err(refuse(kind, span))
    }

    /// The items up to the bracket `close`, each added by `read`, a comma after
    /// the last accepted. `at` is the place of a refusal of the depth.
    fn items<T>(
        &mut self,
        close: &str,
        at: SourceSpan,
        read: impl Fn(&mut Parser, &mut Vec<T>) -> Parse<()>,
    ) -> Parse<Vec<T>> {
        self.depth += 1;
        if self.depth > MAX_EXPRESSION_DEPTH {
            return Err(refuse(K::TooDeep, at));
        }
        let mut items = Vec::new();
        while !self.tokens.peek().0.is(close) {
            read(self, &mut items)?;
            if !self.tokens.peek().0.is(",") {
                break;
            }
            self.tokens.next();
        }
        self.depth -= 1;
        Ok(items)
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
        self.expect("(", ExpectedPart::OpeningParenthesis)?;
        let arguments = self.items(")", name.span, Parser::argument)?;
        let end = self.expect(")", ExpectedPart::CommaOrClosingParenthesis)?;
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
            _ => Err(self.unexpected(ExpectedPart::FunctionName)),
        }
    }

    /// `[name "="] value`, added to the `arguments` before it.
    fn argument(&mut self, arguments: &mut Vec<Argument>) -> Parse<()> {
        let named = self.tokens.peek_nth(1).0.is("=");
        let name = match self.tokens.peek().0 {
            Token::Name(_) if named => {
                let name = self.function_name()?;
                self.tokens.next();
                Some(name)
            }
            _ => None,
        };
        let start = self.tokens.position();
        let input = match self.tokens.peek().0.is("{") {
            true => self.record(true)?,
            false => self.value()?,
        };
        let value = self.piped(input, start)?;
        let value = self.calculated(value, start, false)?;
        if let Some(n) = &name {
            let same = |a: &Argument| a.name.as_ref().is_some_and(|b| b.name == n.name);
            if arguments.iter().any(same) {
                let name = n.name.clone();
                return Err(refuse(K::ArgumentRepeated { name }, n.span));
            }
        } else if arguments.last().is_some_and(|a| a.name.is_some()) {
            return Err(refuse(K::ArgumentPositionalAfterNamed, value.span));
        }
        arguments.push(Argument { name, value });
        Ok(())
    }
}

/// Whether `name` is a function of an array and of a table alike, which a statement calls
/// over either.
fn is_array_function(name: &str) -> bool {
    matches!(name, "map" | "filter")
}

/// Whether `name` is a function of the dialect and one of a table: `nan_to_missing(crp)` in a
/// calculation, and `nan_to_missing(labs, crp)` alone.
fn is_of_both(name: &str) -> bool {
    matches!(
        name,
        "nan_to_missing" | "omit_missing" | "require_nonmissing"
    )
}

/// Whether `c` calls a function of the dialect.
fn is_of_dialect(c: &Call) -> bool {
    c.namespace.is_none() && is_expression_function(&c.name.name)
}

/// Whether an expression can hold each call of the pipeline of `calls` over `input`:
/// `read_table("a.csv") |> mean()` calls a function of a table.
fn is_calculated(input: &Value, calls: &[Call]) -> bool {
    let is_read =
        |c: &Call| c.namespace.is_some() || is_of_dialect(c) || is_array_function(&c.name.name);
    let is_operand = match &input.kind {
        ValueKind::Expression(_) | ValueKind::List(_) => true,
        ValueKind::Call(c) => is_read(c),
        _ => false,
    };
    is_operand && calls.iter().all(is_read)
}

fn expression(e: ParsedExpr) -> Value {
    let span = e.span();
    let kind = ValueKind::Expression(e);
    Value { kind, span }
}

fn called_value(call: Call) -> Value {
    let span = call.span;
    let kind = ValueKind::Call(call);
    Value { kind, span }
}
