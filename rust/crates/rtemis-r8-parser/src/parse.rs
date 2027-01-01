//! r8's parser of rule text: a parser by precedence (Pratt) over the tokens
//! of the lexer that builds a [`ParsedExpr`], the IR's tree with the place
//! of each node in the text, and stops at the first refusal, a typed
//! [`ParseError`] with its place in the text. `rtemis-r8` converts the tree
//! into its IR (`rules::parsed`) and words the refusal
//! (`rules::parse_fault`).
//!
//! The text has one spelling of each tree: two texts of one IR differ only in
//! whitespace, in redundant parentheses, and in the digits of a number. The
//! parser builds a call at any count of arguments, and the compiler refuses a
//! wrong count. The depth of the tree is bounded as the declaration's check
//! bounds it ([`MAX_EXPRESSION_DEPTH`] levels of calls and arrays, a leaf one level),
//! and the recursion of the parser counts each expression and each `if`.

use crate::error::{Expected, ParseError, ParseErrorKind as K, TokenFound};
use crate::expr::{ParsedExpr, ParsedExprKind};
use crate::lex::{Mode, Parse, SourceSpan, Token, lex};
use crate::name::{check_name, is_column_name, is_foreign_missing, is_identifier};
use crate::spelling::{
    ArgumentOrder, R8_COALESCE, R8_COMPARISON, R8_INFIX, R8_PREFIX, foreign_function,
    foreign_replacement, is_arithmetic, is_na_rm_allowed, is_variadic, named_arguments,
    operand_names, r8_function, renamed_function,
};
use crate::{INTEGER_MIN, MAX_EXPRESSION_DEPTH, Operator};

/// The precedence of `??` while [`Tokens::coalesce_first`]: above every other one.
const COALESCE_FIRST: u8 = 9;

/// The keys of `each()` after its names, in the order of the IR's pairs.
const EACH_KEYS: &[&str] = &[
    "names",
    "base_type",
    "starts_with",
    "ends_with",
    "matches",
    "exclude",
];

/// The tree of the rule text `text`, each node with its place, or its first
/// refusal.
pub fn parse(text: &str) -> Result<ParsedExpr, ParseError> {
    let mut p = Tokens::new(text, Mode::Expression)?;
    let expr = p.piped_expression()?;
    let (tok, at) = p.peek();
    if *tok != Token::End {
        return Err(unexpected(at, Expected::OperatorOrEnd, tok));
    }
    debug_assert_eq!(p.toks.last().map(|t| t.1.end as usize), Some(text.len()));
    Ok(expr)
}

/// A tree and its depth, in the levels of [`MAX_EXPRESSION_DEPTH`].
type Built = (ParsedExpr, u32);

/// The argument `skip_missing` of a call: its place, and its value, a constant or a
/// name.
type Skip = (SourceSpan, ParsedExpr);

/// The arguments of a call of `op`, each operand that the call gives by its name in its
/// place and without the name, so that `quantile(p = 0.9, x = crp)` has the tree of
/// `quantile(crp, 0.9)`. The other arguments follow in the order of the call.
fn operands_in_place(op: Operator, args: Vec<Arg>) -> Parse<Vec<Arg>> {
    let names = operand_names(op);
    let place = |a: &Arg| names.iter().position(|n| a.name.as_deref() == Some(n));
    if !args.iter().any(|a| place(a).is_some()) {
        return Ok(args);
    }
    let mut operands: Vec<Option<Arg>> = names.iter().map(|_| None).collect();
    let mut rest = Vec::new();
    let mut is_named = false;
    for (i, mut a) in args.into_iter().enumerate() {
        let at = place(&a).or_else(|| (a.name.is_none() && i < names.len()).then_some(i));
        if a.name.is_none() && is_named {
            return Err(refuse(K::ArgumentPositionalAfterNamed, a.at));
        }
        is_named |= a.name.is_some();
        match at {
            Some(at) if operands[at].is_some() => {
                return Err(refuse(K::ArgumentRepeated { name: names[at] }, a.at));
            }
            Some(at) => {
                a.name = None;
                operands[at] = Some(a);
            }
            None => rest.push(a),
        }
    }
    // An operand left out before one that the call gives.
    let is_given = |(i, a): (usize, &Option<Arg>)| a.as_ref().map(|a| (i, a.at));
    if let Some((given, named)) = operands.iter().enumerate().rev().find_map(is_given)
        && let Some(at) = operands[..given].iter().position(Option::is_none)
    {
        let name = names[at];
        return Err(refuse(K::ArgumentMissing { op, name }, named));
    }
    Ok(operands.into_iter().flatten().chain(rest).collect())
}

/// The names of a path, each with its place, and the place of the path.
type Names = (Box<[(Box<str>, SourceSpan)]>, SourceSpan);

/// The leaf of `kind` at `span`, one level deep.
fn leaf(kind: ParsedExprKind, span: SourceSpan) -> Built {
    (ParsedExpr::new(kind, span), 1)
}

/// The refusal `kind` at `at`.
pub(crate) fn refuse(kind: K, at: SourceSpan) -> ParseError {
    ParseError::new(kind, at)
}

/// The refusal of the token `tok` at `at`, where the grammar takes `expected`.
pub(crate) fn unexpected(at: SourceSpan, expected: Expected, tok: &Token) -> ParseError {
    let found = tok.found();
    refuse(K::Unexpected { expected, found }, at)
}

/// An argument of a call: its name, if named, its value, and its place.
struct Arg {
    name: Option<String>,
    value: Built,
    at: SourceSpan,
}

/// The tokens of a text and a position among them, from which
/// [`Tokens::expression`] reads one expression. A grammar that holds
/// expressions, such as that of statements, reads its own tokens by
/// [`Tokens::peek`] and [`Tokens::next`] and calls it at each expression, so
/// that every text of r8 has one lexer and one parser of expressions.
#[derive(Debug, Clone)]
pub struct Tokens {
    toks: Vec<(Token, SourceSpan)>,
    pos: usize,
    pub(crate) recursion: u32,
    /// The parameters of the closures around the position, the nearest last.
    parameters: Vec<String>,
    around: Around,
    /// Whether `??` takes its operands before every other operator, for the other reading
    /// of a text that is refused.
    coalesce_first: bool,
}

/// The expression around the position up to its bracket, its comma, or its end, which
/// decides what `|>` takes: one value, and no operation.
#[derive(Debug, Clone, Copy)]
struct Around {
    /// Its first token.
    start: SourceSpan,
    /// Whether an operator, a sign and `!` included, stands before the position.
    has_operator: bool,
    /// Whether the expression ends before a `|>`, which the grammar around it reads.
    ends_at_pipe: bool,
}

impl Tokens {
    /// The tokens of `text` in `mode`, at the first, or the refusal of the
    /// first malformed token.
    pub fn new(text: &str, mode: Mode) -> Result<Tokens, ParseError> {
        Ok(Tokens {
            toks: lex(text, mode)?,
            pos: 0,
            recursion: 0,
            parameters: Vec::new(),
            around: Around {
                start: SourceSpan { start: 0, end: 0 },
                has_operator: false,
                ends_at_pipe: false,
            },
            coalesce_first: false,
        })
    }

    /// [`Tokens::piped_expression()`] up to a `|>` outside its brackets, which the grammar
    /// around it reads. An operation before that `|>` is refused.
    pub fn expression(&mut self) -> Result<ParsedExpr, ParseError> {
        self.outermost(true)
    }

    /// The expression at the position, which moves past it to the first token
    /// that continues no expression, or its first refusal. `x |> f(1)` is the tree of
    /// `f(x, 1)`: one value stands before `|>`, and the operators after the call take its
    /// result, so that `x |> f(1) + 2` is `f(x, 1) + 2`. The end of one line
    /// stands before an operand, so that an operator at the end of a line takes
    /// its right operand from the next one; an empty line does not.
    pub fn piped_expression(&mut self) -> Result<ParsedExpr, ParseError> {
        self.outermost(false)
    }

    fn outermost(&mut self, ends_at_pipe: bool) -> Result<ParsedExpr, ParseError> {
        self.recursion = 0;
        self.parameters.clear();
        self.within(ends_at_pipe, Tokens::full_at)
            .map(|built| built.0)
    }

    /// What `read` reads at the position as an expression of its own.
    fn within(
        &mut self,
        ends_at_pipe: bool,
        read: impl Fn(&mut Tokens) -> Parse<Built>,
    ) -> Parse<Built> {
        let own = Around {
            start: self.peek().1,
            has_operator: false,
            ends_at_pipe,
        };
        let around = std::mem::replace(&mut self.around, own);
        let built = read(self);
        self.around = around;
        built
    }

    /// The token at the position and its place; [`Token::End`] at the end of
    /// the text.
    pub fn peek(&self) -> (&Token, SourceSpan) {
        let (t, s) = &self.toks[self.pos];
        (t, *s)
    }

    /// The token `n` after the one at the position, and its place;
    /// [`Token::End`] past the end.
    pub fn peek_nth(&self, n: usize) -> (&Token, SourceSpan) {
        let (t, s) = &self.toks[(self.pos + n).min(self.toks.len() - 1)];
        (t, *s)
    }

    fn peek_second(&self) -> &Token {
        self.peek_nth(1).0
    }

    /// The position, the number of tokens before it, to which
    /// [`Tokens::set_position`] returns.
    pub fn position(&self) -> usize {
        self.pos
    }

    /// Moves to `position`, one that [`Tokens::position`] gave.
    pub fn set_position(&mut self, position: usize) {
        self.pos = position.min(self.toks.len() - 1);
    }

    /// Moves to the token that begins at the byte `start`, or to the first one after it.
    pub fn set_byte(&mut self, start: u32) {
        let before = self.toks.partition_point(|(_, at)| at.start < start);
        self.set_position(before);
    }

    /// The token at the position and its place, which moves past it;
    /// [`Token::End`] stays.
    #[expect(
        clippy::should_implement_trait,
        reason = "a cursor that ends in `End`, not an iterator that ends in `None`"
    )]
    pub fn next(&mut self) -> (Token, SourceSpan) {
        let t = self.toks[self.pos].clone();
        if t.0 != Token::End {
            self.pos += 1;
        }
        t
    }

    pub(crate) fn expect(&mut self, p: &'static str, expected: Expected) -> Parse<SourceSpan> {
        let (tok, at) = self.peek();
        if tok.is(p) {
            Ok(self.next().1)
        } else {
            Err(unexpected(at, expected, tok))
        }
    }

    /// Reads a `>=` at the position as `>` and `=`.
    pub(crate) fn split_greater_or_equal(&mut self) {
        let (tok, at) = &self.toks[self.pos];
        if !tok.is(">=") {
            return;
        }
        let middle = at.start + 1;
        let (first, last) = (
            SourceSpan { end: middle, ..*at },
            SourceSpan {
                start: middle,
                ..*at
            },
        );
        let parts = [
            (Token::Punctuation(">"), first),
            (Token::Punctuation("="), last),
        ];
        self.toks.splice(self.pos..=self.pos, parts);
    }

    pub(crate) fn previous_end(&self) -> SourceSpan {
        self.toks[self.pos.saturating_sub(1)].1
    }

    /// The node `op` of `args` at `span`, refused at `at` where it nests
    /// deeper than [`MAX_EXPRESSION_DEPTH`].
    fn node(
        &self,
        op: Operator,
        args: Vec<Built>,
        span: SourceSpan,
        at: SourceSpan,
    ) -> Parse<Built> {
        let depth = 1 + args.iter().map(|a| a.1).max().unwrap_or(0);
        if depth > MAX_EXPRESSION_DEPTH {
            return Err(refuse(K::TooDeep, at));
        }
        let args = args.into_iter().map(|a| a.0).collect();
        Ok((
            ParsedExpr::new(ParsedExprKind::Call { op, args }, span),
            depth,
        ))
    }

    /// One more level of the parser's recursion, refused at `at` past twice
    /// [`MAX_EXPRESSION_DEPTH`].
    pub(crate) fn recurse(&mut self, at: SourceSpan) -> Parse<()> {
        self.recursion += 1;
        if self.recursion > 2 * MAX_EXPRESSION_DEPTH {
            return Err(refuse(K::RecursionLimitExceeded, at));
        }
        Ok(())
    }

    /// An expression where an `if` stands bare: the whole text, an argument,
    /// an item, a branch's value, or the inside of parentheses.
    fn full(&mut self) -> Parse<Built> {
        self.within(false, Tokens::full_at)
    }

    fn full_at(&mut self) -> Parse<Built> {
        if !self.peek().0.is("if") {
            return self.expr(1);
        }
        // An `if` in a branch recurses here without `expr()`, so it counts.
        self.recurse(self.peek().1)?;
        let built = self.if_else();
        self.recursion -= 1;
        let built = built?;
        let (tok, at) = self.peek();
        let ends = matches!(tok, Token::End | Token::LineEnd);
        if !(ends || [")", "]", "}", ","].iter().any(|p| tok.is(p))) {
            let found = Some(tok.found());
            return Err(refuse(K::IfOperandUnparenthesized { found }, at));
        }
        Ok(built)
    }

    fn expr(&mut self, min: u8) -> Parse<Built> {
        self.recurse(self.peek().1)?;
        let (begin, start) = (self.pos, self.peek().1);
        // `!x` without parentheses, until an operator takes it as its left
        // operand.
        let mut negation = self.peek().0.is("!");
        let mut left = self.operand()?;
        while self.peek().0.is("|>") {
            if self.around.has_operator {
                return Err(self.operator_before_pipe(start, left));
            }
            if self.around.ends_at_pipe {
                break;
            }
            left = self.piped(left, start)?;
        }
        loop {
            let (tok, at) = self.peek();
            if tok.is("|") {
                let op = Operator::Or;
                return Err(refuse(K::LogicalOperatorIncomplete { op }, at));
            }
            let Some(&(_, op, prec)) = R8_INFIX.iter().find(|(s, ..)| tok.is(s)) else {
                break;
            };
            let prec = match op {
                Operator::Coalesce if self.coalesce_first => COALESCE_FIRST,
                _ => prec,
            };
            if prec < min {
                break;
            }
            if op == Operator::Coalesce {
                left = self.coalesced(left, prec, begin)?;
                continue;
            }
            self.next();
            self.around.has_operator = true;
            // R's `%/%`, whose first `%` is r8's operator.
            if op == Operator::FloorMod && self.peek().0.is("/") && self.peek_second().is("%") {
                return Err(self.floor_division(left, prec, at));
            }
            let right = self.expr(if op == Operator::Pow { prec } else { prec + 1 })?;
            if negation && (R8_COMPARISON..R8_PREFIX).contains(&prec) {
                let (negation, right) = (left.0, right.0);
                return Err(refuse(
                    K::NegationAmbiguous {
                        negation,
                        op,
                        right,
                    },
                    start.to(at),
                ));
            }
            negation = false;
            let compared = prec == R8_COMPARISON;
            let span = start.to(self.previous_end());
            left = self.node(op, vec![left, right], span, start.to(at))?;
            let (next, next_at) = self.peek();
            if let Some(&(_, next_op, _)) = R8_INFIX
                .iter()
                .find(|(s, _, p)| *p == R8_COMPARISON && next.is(s))
                && compared
            {
                return Err(self.comparison_chained(left, next_op, next_at));
            }
        }
        self.recursion -= 1;
        Ok(left)
    }

    /// The refusal of R's `%/%`, whose first `%`, at `at`, stands before the position, after
    /// `left`.
    fn floor_division(&mut self, left: Built, prec: u8, at: SourceSpan) -> ParseError {
        self.next();
        let (_, end) = self.next();
        let right = match self.expr(prec + 1) {
            Ok(right) => right,
            Err(e) => return e,
        };
        let kind = K::FunctionRenamed {
            name: "%/%".into(),
            op: Operator::FloorDiv,
            args: vec![left.0, right.0],
        };
        refuse(kind, at.to(end))
    }

    /// The refusal of the comparison `next_op`, at `at` and at the position, after the
    /// comparison `first`.
    fn comparison_chained(
        &mut self,
        first: Built,
        next_op: Operator,
        at: SourceSpan,
    ) -> ParseError {
        self.next();
        let last = self.expr(R8_COMPARISON + 1).ok().map(|x| x.0);
        let first = first.0;
        refuse(
            K::ComparisonChained {
                first,
                next_op,
                last,
            },
            at,
        )
    }

    /// `??` at the position and the operands after it, each of operators tighter than
    /// `prec`, with `first`, the operand before it, whose first token is at `begin`:
    /// `a ?? b ?? c` is `a ?? (b ?? c)`. Arithmetic without parentheses is refused, with
    /// both of its readings, and with one where it stands between two `??`.
    fn coalesced(&mut self, first: Built, prec: u8, begin: usize) -> Parse<Built> {
        // Arithmetic in parentheses begins after the first of its tokens.
        let is_bare = |at: SourceSpan, x: &Built| {
            matches!(x.0.kind(), ParsedExprKind::Call { op, args }
                if args.len() == 2 && is_arithmetic(*op) && x.0.span().start == at.start)
        };
        self.around.has_operator = true;
        let first_token = |t: &Tokens, at: usize| match t.toks[at] {
            (Token::LineEnd, _) => t.toks[at + 1].1,
            (_, place) => place,
        };
        let start = first_token(self, begin);
        let mut ambiguous = is_bare(start, &first).then(|| first.0.clone());
        let (is_first, mut is_between) = (ambiguous.is_some(), false);
        let mut operands = vec![(start, first)];
        while self.peek().0.is("??") {
            self.next();
            let at = first_token(self, self.pos);
            let operand = self.expr(prec + 1)?;
            if is_bare(at, &operand) {
                is_between |= self.peek().0.is("??");
                ambiguous.get_or_insert_with(|| operand.0.clone());
            }
            operands.push((at, operand));
        }
        let end = self.previous_end();
        let (_, mut whole) = operands.pop().expect("an operand after `??`");
        while let Some((at, x)) = operands.pop() {
            whole = self.node(Operator::Coalesce, vec![x, whole], at.to(end), at.to(end))?;
        }
        let Some(operand) = ambiguous.filter(|_| !self.coalesce_first) else {
            return Ok(whole);
        };
        self.pos = begin;
        self.coalesce_first = true;
        self.around.has_operator = false;
        let tight = self.expr(R8_COALESCE).ok().map(|x| x.0);
        self.coalesce_first = false;
        let loose = (!is_between).then_some(whole.0);
        let readings = if is_first {
            [loose, tight]
        } else {
            [tight, loose]
        };
        let readings = readings.into_iter().flatten().collect();
        let kind = K::CoalesceAmbiguous { operand, readings };
        Err(refuse(kind, start.to(end)))
    }

    /// `|>` and the call after it, whose first argument is `value`, which begins at
    /// `start`.
    fn piped(&mut self, value: Built, start: SourceSpan) -> Parse<Built> {
        let at = start.to(self.previous_end());
        self.next();
        if *self.peek().0 == Token::LineEnd {
            self.next();
        }
        let (tok, name_at) = self.next();
        let Token::Name(name) = tok else {
            return Err(unexpected(name_at, Expected::CallAfterPipe, &tok));
        };
        let name_of = |name: String| name.into();
        let value = Arg {
            name: None,
            value,
            at,
        };
        match self.peek().0 {
            t if t.is("::") => self.typed_call(name, name_at, Some(value)),
            t if !t.is("(") => {
                let name = name_of(name);
                Err(refuse(K::PipedNameWithoutCall { name }, name_at))
            }
            _ if name == "val" => Err(refuse(K::ValCall, name_at)),
            _ => self.function(name, name_at, Some(value)),
        }
    }

    /// The refusal of the operation before the `|>` at the position, whose last operand is
    /// `operand`, from `start`.
    fn operator_before_pipe(&mut self, start: SourceSpan, operand: Built) -> ParseError {
        let whole = self.around.start.to(self.previous_end());
        // The end of a line stands before an operand on the next one.
        let first = |t: &&(Token, SourceSpan)| t.1.start >= start.start && t.0 != Token::LineEnd;
        let start = self.toks.iter().find(first).map_or(start, |t| t.1);
        let mut piped = Ok(operand);
        while self.peek().0.is("|>") {
            piped = match piped {
                Ok(value) => self.piped(value, start),
                Err(_) => break,
            };
        }
        let piped = piped.ok().map(|_| start.to(self.previous_end()));
        refuse(K::OperatorBeforePipe { piped }, whole)
    }

    fn operand(&mut self) -> Parse<Built> {
        if *self.peek().0 == Token::LineEnd {
            self.next();
        }
        let (tok, at) = self.next();
        if let Token::Name(word) = &tok
            && let Some(kind) = constant(word)
        {
            return Ok(leaf(kind, at));
        }
        match tok {
            Token::Number(text, double) => number(&text, double, false, at),
            Token::String(s) => Ok(leaf(ParsedExprKind::String(s.into()), at)),
            Token::Punctuation("-") | Token::Punctuation("!") => {
                self.around.has_operator = true;
                let negative = tok.is("-");
                if negative && let Some(x) = self.negative_number(at) {
                    return x;
                }
                let x = self.expr(R8_PREFIX + 1)?;
                let op = if negative {
                    Operator::Sub
                } else {
                    Operator::Not
                };
                self.node(op, vec![x], at.to(self.previous_end()), at)
            }
            Token::Punctuation("+") => Err(refuse(K::PrefixPlus, at)),
            Token::Punctuation("(") => {
                let x = self.full()?;
                self.expect(")", Expected::ClosingParenthesis)?;
                Ok(x)
            }
            Token::Punctuation("[") => {
                let items = self.list("]")?;
                let span = at.to(self.previous_end());
                self.node_array(items.into_iter().map(|a| a.value).collect(), span, at)
            }
            Token::Punctuation(".") => match self.next() {
                (Token::Name(n), s) if n == "x" => {
                    let (names, at) = self.names(ELEMENT.into(), at.to(s))?;
                    Ok(leaf(ParsedExprKind::Element(names), at))
                }
                (Token::Name(n), s) if is_dotted_name(&format!(".{n}")) => {
                    self.path(format!(".{n}"), at.to(s))
                }
                (t, s) => Err(unexpected(s, Expected::DottedName, &t)),
            },
            Token::Punctuation("|") => self.closure(at),
            Token::Punctuation("||") => Err(unexpected(at, Expected::ClosureParameter, &tok)),
            Token::Punctuation("@") => match self.next() {
                (Token::Name(n) | Token::QuotedName(n), s) => {
                    bare_or_ticked(&n, self.is_ticked(), false, s)?;
                    let (names, span) = self.names(n, s)?;
                    self.elements(leaf(ParsedExprKind::SessionValue(names), at.to(span)))
                }
                (t, s) => Err(unexpected(s, Expected::NameAfterAt, &t)),
            },
            Token::Name(n) if n == "nothing" => Err(refuse(K::NothingAsOperand, at)),
            Token::Name(n) if is_foreign_missing(&n) && !self.peek().0.is("(") => {
                let word = n.into();
                Err(refuse(K::MissingWordForeign { word }, at))
            }
            Token::Name(n) if n == "val" && self.peek().0.is("(") => Err(refuse(K::ValCall, at)),
            Token::Name(n) if n == "if" => {
                Err(refuse(K::IfOperandUnparenthesized { found: None }, at))
            }
            Token::Name(n) if self.peek().0.is("::") => self.typed_call(n, at, None),
            Token::Name(n) if self.peek().0.is("(") => self.function(n, at, None),
            Token::Name(n) | Token::QuotedName(n) => {
                bare_or_ticked(&n, self.is_ticked(), true, at)?;
                let path = self.path(n, at)?;
                self.elements(path)
            }
            other => Err(unexpected(at, Expected::Operand, &other)),
        }
    }

    /// The literal of the number or the `Inf` after the `-` at `at`; `None` before another
    /// operand, and before the base of a power, whose sign is that of the power.
    fn negative_number(&mut self, at: SourceSpan) -> Option<Parse<Built>> {
        if self.peek_second().is("^") {
            return None;
        }
        match self.peek().0 {
            Token::Number(..) => {}
            Token::Name(n) if n == "Inf" => {}
            _ => return None,
        }
        let (tok, n) = self.next();
        Some(match tok {
            Token::Number(text, double) => number(&text, double, true, at.to(n)),
            _ => Ok(leaf(ParsedExprKind::Double(f64::NEG_INFINITY), at.to(n))),
        })
    }

    /// `x`, or the element of `x` that the brackets after it take, and of that one the
    /// element of the next: `x[i]`, `x[i][j]`.
    fn elements(&mut self, mut x: Built) -> Parse<Built> {
        while self.peek().0.is("[") {
            let open = self.next().1;
            let mut items = Vec::new();
            let mut is_one = true;
            while !self.peek().0.is("]") {
                if self.peek().0.is(",") {
                    is_one = false;
                    self.next();
                    continue;
                }
                items.push(self.full()?);
                if !self.peek().0.is(",") {
                    break;
                }
            }
            self.expect("]", Expected::CommaOrClosingBracket)?;
            let (of, depth) = x;
            let at = of.span().to(self.previous_end());
            if !is_one || items.len() != 1 {
                let items = items.into_iter().map(|(i, _)| i).collect();
                return Err(refuse(K::ElementNotOne { of, items }, open));
            }
            let (index, below) = items.remove(0);
            let depth = depth.max(below) + 1;
            if depth > MAX_EXPRESSION_DEPTH {
                return Err(refuse(K::TooDeep, open));
            }
            let (of, index) = (Box::new(of), Box::new(index));
            x = (
                ParsedExpr::new(ParsedExprKind::Item { of, index }, at),
                depth,
            );
        }
        Ok(x)
    }

    /// The closure whose first bar is at `at`: the name of its element, and its body, a
    /// whole expression.
    fn closure(&mut self, at: SourceSpan) -> Parse<Built> {
        let (tok, name_at) = self.next();
        let name = match &tok {
            Token::Name(n) => n.clone(),
            Token::QuotedName(n) if n != ELEMENT && !is_dotted_name(n) => n.clone(),
            _ => return Err(unexpected(name_at, Expected::ClosureParameter, &tok)),
        };
        bare_or_ticked(&name, self.is_ticked(), true, name_at)?;
        if !is_column_name(&name) {
            let name = name.into();
            return Err(refuse(K::PathNameInvalid { name }, name_at));
        }
        self.expect("|", Expected::ClosureBar)?;
        self.parameters.push(name.clone());
        let (body, depth) = self.full()?;
        self.parameters.pop();
        if depth >= MAX_EXPRESSION_DEPTH {
            return Err(refuse(K::TooDeep, at));
        }
        let kind = ParsedExprKind::Closure {
            parameter: (name.into(), name_at),
            body: Box::new(body),
        };
        let span = at.to(self.previous_end());
        Ok((ParsedExpr::new(kind, span), depth + 1))
    }

    /// The array of `items` at `span`, refused at `at` where it nests deeper
    /// than [`MAX_EXPRESSION_DEPTH`].
    fn node_array(&self, items: Vec<Built>, span: SourceSpan, at: SourceSpan) -> Parse<Built> {
        let depth = 1 + items.iter().map(|a| a.1).max().unwrap_or(0);
        if depth > MAX_EXPRESSION_DEPTH {
            return Err(refuse(K::TooDeep, at));
        }
        let items = items.into_iter().map(|a| a.0).collect();
        Ok((ParsedExpr::new(ParsedExprKind::Array(items), span), depth))
    }

    /// A path whose first name is `first` at `at`: `.result`, which the caller
    /// reads from a `.` and a name, or a name that the caller reads bare or
    /// in backticks (`` `.` ``). The parameter of a closure around it is its element.
    fn path(&mut self, first: String, at: SourceSpan) -> Parse<Built> {
        let of_closure = self.parameters.contains(&first);
        let (names, at) = self.names(first, at)?;
        let kind = match of_closure {
            true => ParsedExprKind::Element(names),
            false => ParsedExprKind::Path(names),
        };
        Ok(leaf(kind, at))
    }

    /// Whether the last token read is a name in backticks.
    fn is_ticked(&self) -> bool {
        matches!(self.toks[self.pos - 1].0, Token::QuotedName(_))
    }

    /// The names of a path or of a session's value from `first` at `at`, each
    /// after a `.`, with the place of the whole.
    fn names(&mut self, first: String, at: SourceSpan) -> Parse<Names> {
        let mut names = vec![(first, at)];
        while self.peek().0.is(".") {
            self.next();
            let (t, s) = self.next();
            match t {
                Token::Name(n) | Token::QuotedName(n) => {
                    bare_or_ticked(&n, self.is_ticked(), false, s)?;
                    names.push((n, s));
                }
                t => return Err(unexpected(s, Expected::NameAfterDot, &t)),
            }
        }
        let at = at.to(self.previous_end());
        if let Some((bad, _)) = names.iter().find(|(n, _)| !is_column_name(n)) {
            let name = bad.as_str().into();
            return Err(refuse(K::PathNameInvalid { name }, at));
        }
        let names = names.into_iter().map(|(n, s)| (n.into(), s)).collect();
        Ok((names, at))
    }

    /// The items of a bracket up to `close`, each named or not.
    fn list(&mut self, close: &'static str) -> Parse<Vec<Arg>> {
        let mut out = Vec::new();
        while !self.peek().0.is(close) {
            let start = self.peek().1;
            let name = match (self.peek().0.clone(), self.peek_second().is("=")) {
                (Token::Name(n), true) if close == ")" => {
                    self.next();
                    self.next();
                    Some(n)
                }
                _ => None,
            };
            let value = self.full()?;
            out.push(Arg {
                name,
                value,
                at: start.to(self.previous_end()),
            });
            if !self.peek().0.is(",") {
                break;
            }
            let comma = self.next().1;
            if self.peek().0.is(close) {
                let found = TokenFound::Punctuation(close);
                let expected = Expected::ItemAfterComma;
                return Err(refuse(K::Unexpected { expected, found }, comma));
            }
        }
        let expected = if close == ")" {
            Expected::CommaOrClosingParenthesis
        } else {
            Expected::CommaOrClosingBracket
        };
        self.expect(close, expected)?;
        Ok(out)
    }

    fn if_else(&mut self) -> Parse<Built> {
        let start = self.next().1;
        let mut args = Vec::new();
        loop {
            args.push(self.within(false, |t| t.expr(1))?);
            self.expect("{", Expected::OpeningBraceAfterCondition)?;
            args.push(self.full()?);
            self.expect("}", Expected::ClosingBrace)?;
            if !self.peek().0.is("else") {
                let at = start.to(self.previous_end());
                let mut trees = args.into_iter().map(|a| a.0);
                let mut branches = Vec::new();
                while let (Some(condition), Some(value)) = (trees.next(), trees.next()) {
                    branches.push((condition, value));
                }
                return Err(refuse(K::IfWithoutElse { branches }, at));
            }
            self.next();
            if self.peek().0.is("if") {
                self.next();
                continue;
            }
            self.expect("{", Expected::OpeningBraceOrIfAfterElse)?;
            args.push(self.full()?);
            self.expect("}", Expected::ClosingBrace)?;
            let whole = start.to(self.previous_end());
            return self.node(Operator::If, args, whole, whole);
        }
    }

    /// A call of the dialect's function `name`, `each()`, or the refused
    /// `skip_missing()`. `piped` is the value before `|>`, its first argument.
    fn function(&mut self, name: String, at: SourceSpan, piped: Option<Arg>) -> Parse<Built> {
        self.next();
        let start = piped.as_ref().map_or(at, |a| a.at);
        let mut args = self.list(")")?;
        args.splice(0..0, piped);
        let whole = start.to(self.previous_end());
        if name == "each" {
            return self.each(args, whole);
        }
        if let Some(name) = na_rm_word(&name) {
            let args = args.into_iter().map(|a| a.value.0).collect();
            return Err(refuse(K::NaRmAsFunction { name, args }, whole));
        }
        if let Some(op) = renamed_function(&name) {
            let args = args.into_iter().map(|a| a.value.0).collect();
            let name = name.into();
            return Err(refuse(K::FunctionRenamed { name, op, args }, whole));
        }
        if let Some((op, order)) = foreign_function(&name) {
            let (op, args) = translated(&name, op, order, args);
            let name = name.into();
            return Err(refuse(K::FunctionRenamed { name, op, args }, whole));
        }
        let Some(op) = r8_function(&name) else {
            let name = name.into();
            return Err(refuse(K::FunctionUnknown { name }, at));
        };
        let args = operands_in_place(op, args)?;
        let mut positional = Vec::new();
        let mut na_rm: Option<Skip> = None;
        if let Some(named) = named_arguments(op) {
            return self.function_with_names(op, named, args, whole);
        }
        let mut args = args.into_iter();
        while let Some(a) = args.next() {
            let word = a.name.as_deref().and_then(na_rm_word);
            if let Some(name) = word.filter(|_| !is_na_rm_allowed(op)) {
                return Err(refuse(K::NaRmNotAllowed { op, name }, a.at));
            }
            match a.name.as_deref() {
                None if na_rm.is_some() => {
                    let at = na_rm.map_or(a.at, |skip| skip.0);
                    return Err(refuse(K::NaRmNotLast { op }, at));
                }
                None => positional.push(a.value),
                Some(NA_RM) if na_rm.is_some() => {
                    return Err(refuse(K::NaRmRepeated { op }, a.at));
                }
                // The word of the IR, refused with the call in r8's words.
                Some("na_rm") => {
                    let value = a.value.0;
                    let rest = args.filter(|x| x.name.is_none()).map(|x| x.value);
                    let operands = positional.into_iter().chain(rest).map(|x| x.0).collect();
                    return Err(refuse(
                        K::NaRmRenamed {
                            op,
                            value,
                            operands,
                        },
                        a.at,
                    ));
                }
                Some(NA_RM) => na_rm = Some(skip_missing(op, a)?),
                Some(n) => {
                    let name = n.into();
                    return Err(refuse(K::ArgumentNameNotAllowed { op, name }, a.at));
                }
            }
        }
        // `and(a, b)` and the like: a second spelling of the infix form.
        let mut positional = match <[Built; 2]>::try_from(positional) {
            Ok([a, b]) if na_rm.is_none() && is_variadic(op) => {
                let args = [a.0, b.0];
                return Err(refuse(K::InfixRequired { op, args }, whole));
            }
            Ok(two) => Vec::from(two),
            Err(positional) => positional,
        };
        // The condition is a function of an element, a level of its own; the bare name of
        // a function stands for its call with the element, two levels.
        let takes_closure = matches!(
            op,
            Operator::All | Operator::Any | Operator::Map | Operator::Filter
        );
        if let (true, [_, condition]) = (takes_closure, positional.as_mut_slice())
            && !matches!(condition.0.kind(), ParsedExprKind::Closure { .. })
        {
            let function = matches!(condition.0.kind(), ParsedExprKind::Path(names)
                if matches!(&**names, [(name, _)] if r8_function(name).is_some()));
            condition.1 += if function { 2 } else { 1 };
        }
        self.aggregate(op, positional, na_rm, whole)
    }

    /// The call of `op` on `operands` at `whole`, with its `skip_missing` as `skip`: the
    /// call without the argument where it is `false`, so that both are one tree.
    fn aggregate(
        &self,
        op: Operator,
        mut operands: Vec<Built>,
        skip: Option<Skip>,
        whole: SourceSpan,
    ) -> Parse<Built> {
        if let Some((at, value)) = skip {
            match value.kind() {
                ParsedExprKind::Bool(false) => {}
                ParsedExprKind::Bool(true) => {
                    operands = vec![self.node(Operator::NaRm, operands, at, at)?];
                }
                _ => {
                    operands.push((value, 1));
                    let (e, depth) = self.node(Operator::NaRm, operands, at, at)?;
                    let items = e.operands().into();
                    let e = ParsedExpr::new(ParsedExprKind::SkipMissing(items), at);
                    operands = vec![(e, depth)];
                }
            }
        }
        self.node(op, operands, whole, whole)
    }

    /// A call of `op`, whose arguments `names` are written by their names, after the
    /// `before` others. An aggregate takes `skip_missing` after them too. A
    /// `coefficient` that the call has without it is left out, so that both calls are one
    /// tree. Where a call gives some of `names`, a missing value stands for each other, which
    /// the compiler of the expression refuses.
    fn function_with_names(
        &mut self,
        op: Operator,
        (names, before): (&'static [&'static str], usize),
        args: Vec<Arg>,
        whole: SourceSpan,
    ) -> Parse<Built> {
        let mut out: Vec<Built> = Vec::with_capacity(args.len());
        let mut named: Vec<Option<Built>> = names.iter().map(|_| None).collect();
        let mut na_rm: Option<Skip> = None;
        // The first name that the call gives twice, or that an argument lacks.
        let mut wrong: Option<&'static str> = None;
        // The name in another language of an argument given, and the one here.
        let mut renamed: Option<(&'static str, &'static str)> = None;
        for a in args {
            match a.name.as_deref() {
                None => {
                    if named.iter().any(Option::is_some) {
                        wrong.get_or_insert(names[0]);
                    }
                    if let Some((at, _)) = na_rm {
                        return Err(refuse(K::NaRmNotLast { op }, at));
                    }
                    out.push(a.value);
                }
                // The word of R, Python, and others for the coefficient.
                Some("method") if op == Operator::Cor && named[0].is_none() => {
                    renamed.get_or_insert(("method", names[0]));
                    named[0] = Some(a.value);
                }
                // R's choice of the rows where a cell is missing.
                Some("use") if op == Operator::Cor && na_rm.is_none() => {
                    renamed.get_or_insert(("use", NA_RM));
                    let skips = ParsedExpr::new(ParsedExprKind::Bool(true), a.at);
                    na_rm = leaves_missing_out(&a.value.0).then_some((a.at, skips));
                }
                Some(n) => {
                    if let Some(at) = names.iter().position(|name| *name == n) {
                        match named[at] {
                            Some(_) => _ = wrong.get_or_insert(names[at]),
                            None => named[at] = Some(a.value),
                        }
                        continue;
                    }
                    let is_aggregate = is_na_rm_allowed(op);
                    match na_rm_word(n) {
                        Some(name) if !is_aggregate => {
                            return Err(refuse(K::NaRmNotAllowed { op, name }, a.at));
                        }
                        Some(_) if na_rm.is_some() => {
                            return Err(refuse(K::NaRmRepeated { op }, a.at));
                        }
                        Some(NA_RM) => {
                            na_rm = Some(skip_missing(op, a)?);
                            continue;
                        }
                        Some(_) => {
                            let value = a.value.0;
                            let operands = out.into_iter().chain(named.into_iter().flatten());
                            let operands = operands.map(|x| x.0).collect();
                            let kind = K::NaRmRenamed {
                                op,
                                value,
                                operands,
                            };
                            return Err(refuse(kind, a.at));
                        }
                        None => {}
                    }
                    let name = n.into();
                    return Err(refuse(K::ArgumentNameNotAllowed { op, name }, a.at));
                }
            }
        }
        // A third column of `cor()` is no coefficient without its name.
        let is_meant =
            |x: &Built| op != Operator::Cor || matches!(x.0.kind(), ParsedExprKind::String(_));
        let is_given = named.iter().any(Option::is_some);
        let is_beyond = (before + 1..=before + names.len()).contains(&out.len());
        if !is_given && is_beyond && out.last().is_some_and(is_meant) {
            wrong.get_or_insert(names[0]);
        }
        let is_default = |x: &Built| {
            op == Operator::Cor
                && matches!(x.0.kind(), ParsedExprKind::String(s) if **s == *DEFAULT_COEFFICIENT)
        };
        let is_refused = wrong.is_some() || renamed.is_some();
        if is_given {
            let absent = || leaf(ParsedExprKind::Missing, whole);
            for x in named {
                let x = x.unwrap_or_else(absent);
                if is_refused || !is_default(&x) {
                    out.push(x);
                }
            }
        }
        if is_refused {
            let args = out.into_iter().map(|a| a.0).collect();
            let args = skipping(args, na_rm.as_ref());
            let kind = match renamed {
                Some((name, to)) => K::ArgumentRenamed { op, name, to, args },
                None => K::ArgumentNameRequired {
                    op,
                    name: wrong.unwrap_or(names[0]),
                    args,
                },
            };
            return Err(refuse(kind, whole));
        }
        self.aggregate(op, out, na_rm, whole)
    }

    /// `each(...)`: its names, then each named key in the IR's order with its
    /// list: one string alone is the list of it, and a session's value stands for
    /// one string or a list, which the reader of the text checks. A bare name among the
    /// names and those of `exclude` is a column's, `each(crp)` for `each("crp")`.
    fn each(&mut self, args: Vec<Arg>, whole: SourceSpan) -> Parse<Built> {
        let mut names = Vec::new();
        let mut pairs: Vec<Built> = Vec::new();
        let mut last = 0;
        for mut a in args {
            if matches!(a.name.as_deref(), None | Some("names" | "exclude")) {
                a.value.0 = column_name(a.value.0);
            }
            match a.name {
                None if last > 0 => return Err(refuse(K::EachPositionalAfterKey, a.at)),
                None => match a.value.0.kind() {
                    _ if is_each_name(&a.value.0) => names.push(a.value),
                    _ => return Err(refuse(K::EachNameNotString, a.at)),
                },
                Some(key) => {
                    let Some(k) = EACH_KEYS.iter().position(|x| *x == key) else {
                        let key = key.into();
                        return Err(refuse(K::EachKeyUnknown { key }, a.at));
                    };
                    if k < last || (k == 0 && !names.is_empty()) {
                        let key = key.into();
                        return Err(refuse(K::EachKeyOutOfOrder { key }, a.at));
                    }
                    last = k.max(1);
                    let values = match a.value.0.kind() {
                        ParsedExprKind::Array(items) if k == 0 && items.is_empty() => a.value,
                        kind if k == 0 => {
                            let named = match kind {
                                ParsedExprKind::Array(items) => items.iter().all(is_each_name),
                                _ => is_each_name(&a.value.0),
                            };
                            let names = a.value.0;
                            let kind = if named {
                                K::EachNamesByKey { names }
                            } else {
                                K::EachNameNotString
                            };
                            return Err(refuse(kind, a.at));
                        }
                        ParsedExprKind::Array(_) => a.value,
                        _ if is_each_name(&a.value.0) => {
                            let span = a.value.0.span();
                            self.node_array(vec![a.value], span, whole)?
                        }
                        _ => {
                            let (key, value) = (key.into(), a.value.0);
                            return Err(refuse(K::EachValueNotStrings { key, value }, a.at));
                        }
                    };
                    let key = ParsedExprKind::String(EACH_KEYS[k].into());
                    pairs.extend([leaf(key, a.at), values]);
                }
            }
        }
        let mut all = Vec::new();
        if !names.is_empty() {
            let span = names[0].0.span().to(names[names.len() - 1].0.span());
            all.push(leaf(ParsedExprKind::String("names".into()), span));
            all.push(self.node_array(names, span, whole)?);
        }
        all.extend(pairs);
        self.node(Operator::Each, all, whole, whole)
    }

    /// A typed function's call, `pkg::f(p = v, ...)`, which refuses the value `piped`
    /// before `|>` as an argument without a name.
    fn typed_call(
        &mut self,
        namespace: String,
        at: SourceSpan,
        piped: Option<Arg>,
    ) -> Parse<Built> {
        self.next();
        let (tok, f_at) = self.next();
        let Token::Name(f) = tok else {
            return Err(unexpected(f_at, Expected::TypedFunctionName, &tok));
        };
        self.expect("(", Expected::OpeningParenthesisAfterTypedFunction)?;
        let mut args = self.list(")")?;
        args.splice(0..0, piped);
        let whole = at.to(self.previous_end());
        let named = |n: &str, at: SourceSpan| {
            check_name(n).map_err(|reason| {
                let name = n.into();
                refuse(K::TypedCallNameInvalid { name, reason }, at)
            })
        };
        named(&namespace, at)?;
        named(&f, f_at)?;
        let function = ParsedExprKind::String(format!("{namespace}::{f}").into());
        let mut out = vec![leaf(function, at.to(f_at))];
        for a in args {
            let Some(p) = a.name else {
                return Err(refuse(K::TypedCallArgumentPositional, a.at));
            };
            named(&p, a.at)?;
            out.extend([leaf(ParsedExprKind::String(p.into()), a.at), a.value]);
        }
        self.node(Operator::Call, out, whole, whole)
    }
}

/// The constant that r8's text writes by the word `word`.
fn constant(word: &str) -> Option<ParsedExprKind> {
    Some(match word {
        "true" => ParsedExprKind::Bool(true),
        "false" => ParsedExprKind::Bool(false),
        "missing" => ParsedExprKind::Missing,
        "Inf" => ParsedExprKind::Double(f64::INFINITY),
        "NaN" => ParsedExprKind::Double(f64::NAN),
        _ => return None,
    })
}

/// The literal of the number token `text`, negative after a prefix `-`.
pub(crate) fn number(text: &str, double: bool, negative: bool, at: SourceSpan) -> Parse<Built> {
    if double {
        let x: f64 = text.parse().unwrap_or(f64::INFINITY);
        let x = if negative { -x } else { x };
        if negative && x == 0.0 {
            return Err(refuse(K::NegativeZero { is_double: true }, at));
        }
        if !x.is_finite() {
            return Err(refuse(K::DoubleNotFinite, at));
        }
        return Ok(leaf(ParsedExprKind::Double(x), at));
    }
    let n: i64 = text.parse().map_err(|_| refuse(K::IntegerOutOfRange, at))?;
    let n = if negative { -n } else { n };
    if negative && n == 0 {
        return Err(refuse(K::NegativeZero { is_double: false }, at));
    }
    match i32::try_from(n) {
        Ok(i) if i >= INTEGER_MIN => Ok(leaf(ParsedExprKind::Integer(i), at)),
        _ => Err(refuse(K::IntegerOutOfRange, at)),
    }
}

/// Whether `e` is a name of `each()` by position: a string, or a session's
/// value, which gives one name or a list of them.
fn is_each_name(e: &ParsedExpr) -> bool {
    matches!(
        e.kind(),
        ParsedExprKind::String(_) | ParsedExprKind::SessionValue(_)
    )
}

/// The string of the bare name `e` in `each()`, and of each bare name of the list `e`;
/// another expression as it is.
fn column_name(e: ParsedExpr) -> ParsedExpr {
    let span = e.span();
    let kind = match e.kind() {
        ParsedExprKind::Path(names) => match &**names {
            [(name, _)] if &**name != ".result" => ParsedExprKind::String(name.clone()),
            _ => return e,
        },
        ParsedExprKind::Array(items) => {
            ParsedExprKind::Array(items.iter().cloned().map(column_name).collect())
        }
        _ => return e,
    };
    ParsedExpr::new(kind, span)
}

/// Whether the token is an operator between two operands: `&&`, `<`, `in`. The bar `|`
/// after a value is one, which the expression that takes it refuses with `||`.
pub fn is_infix(token: &Token) -> bool {
    infix_precedence(token).is_some() || token.is("|")
}

/// `token -> precedence`: how tightly an operator between two operands binds them, a
/// higher number tighter, and `None` for another token.
pub fn infix_precedence(token: &Token) -> Option<u8> {
    let found = R8_INFIX.iter().find(|(s, ..)| token.is(s));
    found.map(|(.., precedence)| *precedence)
}

/// The argument of an aggregate that leaves out the missing cells: the call
/// `na_rm` of the IR.
const NA_RM: &str = "skip_missing";

/// The `coefficient` of a call of `cor()` that states none.
pub const DEFAULT_COEFFICIENT: &str = "pearson";

/// Whether `rows`, the `use` of R's `cor()`, leaves out the rows where a cell is missing:
/// `"complete.obs"`, `"pairwise.complete.obs"`, or a start of the second.
pub fn is_of_complete_rows(rows: &str) -> bool {
    rows.contains("complete") || rows.starts_with("pair")
}

/// [`is_of_complete_rows()`] of the argument `x`.
fn leaves_missing_out(x: &ParsedExpr) -> bool {
    matches!(x.kind(), ParsedExprKind::String(rows) if is_of_complete_rows(rows))
}

/// The arguments `args` of an aggregate, with its `skip_missing` as `skip`, for a
/// message.
fn skipping(mut args: Vec<ParsedExpr>, skip: Option<&Skip>) -> Vec<ParsedExpr> {
    let Some((at, value)) = skip.filter(|_| !args.is_empty()) else {
        return args;
    };
    let kind = match value.kind() {
        ParsedExprKind::Bool(false) => return args,
        ParsedExprKind::Bool(_) => ParsedExprKind::Call {
            op: Operator::NaRm,
            args: args.into(),
        },
        _ => {
            args.push(value.clone());
            ParsedExprKind::SkipMissing(args.into())
        }
    };
    vec![ParsedExpr::new(kind, *at)]
}

/// The argument `a`, the `skip_missing` of `op`: `true`, `false`, or a name, whose value
/// the reader of the text checks; the refusal of another value.
fn skip_missing(op: Operator, a: Arg) -> Parse<Skip> {
    use ParsedExprKind as E;
    match a.value.0.kind() {
        E::Bool(_) | E::SessionValue(_) | E::Path(_) => Ok((a.at, a.value.0)),
        _ => {
            let value = a.value.0;
            Err(refuse(K::NaRmNotLogical { op, value }, a.at))
        }
    }
}

/// `name` where it is [`NA_RM`] or the word of the IR for it.
fn na_rm_word(name: &str) -> Option<&'static str> {
    [NA_RM, "na_rm"].into_iter().find(|w| *w == name)
}

/// Whether an expression reads `name(...)` as a call of its own: a function of
/// the dialect, `each`, or a word that the parser refuses with r8's own, such
/// as `is_na` and `val`. `filter(...)` and `map(...)` are none, since a statement calls
/// them over a table; within an expression they read an array.
pub fn is_expression_function(name: &str) -> bool {
    if matches!(name, "filter" | "map") {
        return false;
    }
    matches!(name, "each" | "val")
        || na_rm_word(name).is_some()
        || r8_function(name).is_some()
        || renamed_function(name).is_some()
        || foreign_function(name).is_some()
}

/// `(the name of a function of another language, r8's function, the order of the
/// arguments, the arguments of a call of the other one) -> r8's function and its
/// arguments`: `grepl` of `("a", x)` gives `matches` and `(x, "a")`, and `contains`
/// where the call states `fixed = TRUE`. An aggregate keeps `skip_missing = true`. No
/// arguments where another one has a name,
/// which r8's function may lack, and where a replacement has no translation
/// ([`foreign_replacement()`]).
fn translated(
    name: &str,
    op: Operator,
    order: ArgumentOrder,
    args: Vec<Arg>,
) -> (Operator, Vec<ParsedExpr>) {
    let is_true = |x: &ParsedExpr| match x.kind() {
        ParsedExprKind::Bool(x) => *x,
        ParsedExprKind::Path(names) => matches!(&names[..], [(n, _)] if &**n == "TRUE"),
        _ => false,
    };
    let mut op = op;
    let mut skips: Option<SourceSpan> = None;
    let mut out = Vec::with_capacity(args.len());
    for a in args {
        match a.name.as_deref() {
            None => out.push(a.value.0),
            Some(n) if na_rm_word(n).is_some() && is_na_rm_allowed(op) && is_true(&a.value.0) => {
                skips = Some(a.at);
            }
            Some("fixed") if op == Operator::Matches && is_true(&a.value.0) => {
                op = Operator::Contains;
            }
            Some("fixed") if op == Operator::ReplaceMatches && is_true(&a.value.0) => {
                op = Operator::Replace;
            }
            Some("group") if op == Operator::ExtractMatch && out.len() == 2 => {
                out.push(a.value.0);
            }
            Some("format" | "date_format") if op == Operator::ParseDate && out.len() == 1 => {
                out.push(a.value.0);
            }
            Some("tz" | "time_zone") if op == Operator::ParseInstant && out.len() == 1 => {
                out.push(a.value.0);
            }
            Some("tzone" | "time_zone") if op == Operator::WithTimeZone && out.len() == 1 => {
                out.push(a.value.0);
            }
            Some("method" | "coefficient") if op == Operator::Cor && out.len() == 2 => {
                out.push(a.value.0);
            }
            Some("use") if op == Operator::Cor => {
                skips = skips.or(leaves_missing_out(&a.value.0).then_some(a.at));
            }
            Some(_) => return (op, Vec::new()),
        }
    }
    if op == Operator::Coalesce {
        return (op, nested(out));
    }
    match order {
        // A further argument of `if_else()` is the value where the condition is missing.
        ArgumentOrder::Same if op == Operator::If && out.len() != 3 => out.clear(),
        ArgumentOrder::Same => {}
        ArgumentOrder::StringLast if out.is_empty() => {}
        ArgumentOrder::StringLast => out.rotate_right(1),
        ArgumentOrder::Other => out.clear(),
    }
    // SQL writes the parts of a date as letters alone: `DD/MM/YYYY`.
    let is_format =
        |x: &ParsedExpr| matches!(x.kind(), ParsedExprKind::String(f) if f.contains('%'));
    if op == Operator::ParseDate && out.get(1).is_some_and(|x| !is_format(x)) {
        out.clear();
    }
    if op == Operator::ReplaceMatches && out.len() == 3 {
        let to = out.remove(2);
        let written = match to.kind() {
            ParsedExprKind::String(text) => foreign_replacement(name, text),
            _ => None,
        };
        match written {
            Some(text) => {
                let span = to.span();
                out.push(ParsedExpr::new(ParsedExprKind::String(text.into()), span));
            }
            None => out.clear(),
        }
    }
    let skips = skips.map(|at| (at, ParsedExpr::new(ParsedExprKind::Bool(true), at)));
    (op, skipping(out, skips.as_ref()))
}

/// The two operands of `??` that give the first of `values` that is not missing, as
/// `coalesce(a, b, c)` does: `a` and `b ?? c`. None for fewer than two values.
fn nested(mut values: Vec<ParsedExpr>) -> Vec<ParsedExpr> {
    while values.len() > 2
        && let (Some(last), Some(before)) = (values.pop(), values.pop())
    {
        let span = before.span().to(last.span());
        let (op, args) = (Operator::Coalesce, [before, last].into());
        values.push(ParsedExpr::new(ParsedExprKind::Call { op, args }, span));
    }
    if values.len() < 2 { Vec::new() } else { values }
}

/// The element of the nearest closure without a parameter.
const ELEMENT: &str = ".x";

/// Whether `name`, the first name of a path, is one that r8's text writes bare
/// with its dot: `.result`, the function's value in a guarantee (`ensures`), which
/// the IR holds as the first name of the path. A bare `.x` is the element of a
/// closure ([`ParsedExprKind::Element`]), and a column of that name is written in
/// backticks. The spelling belongs to r8's text and to R's: a host whose names take
/// no leading dot, such as Python, writes a name of its own.
pub fn is_dotted_name(name: &str) -> bool {
    name == ".result"
}

/// Refuses a bare name that r8's text writes in backticks, and a name in
/// backticks that it writes bare: an identifier, and a dotted name
/// ([`is_dotted_name`]) as the `first` name of a path; after another name, a
/// dotted name is written in backticks.
fn bare_or_ticked(name: &str, ticked: bool, first: bool, at: SourceSpan) -> Parse<()> {
    if ticked && ((first && is_dotted_name(name)) || is_identifier(name)) {
        let name = name.into();
        return Err(refuse(K::NameBackticksUnnecessary { name }, at));
    }
    if !ticked && !is_identifier(name) {
        let name = name.into();
        return Err(refuse(K::NameBackticksRequired { name }, at));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The texts of the expressions of `text` in the mode of statements, each
    /// after the token before it, and the tokens between them.
    fn read(text: &str) -> Parse<Vec<String>> {
        let mut t = Tokens::new(text, Mode::Statements)?;
        let mut out = Vec::new();
        while *t.peek().0 != Token::End {
            let s = t.expression()?.span();
            out.push(text[s.start as usize..s.end as usize].to_string());
            let (tok, at) = t.next();
            if tok != Token::End {
                out.push(text[at.start as usize..at.end as usize].to_string());
            }
        }
        Ok(out)
    }

    /// An expression ends at the first token that continues none, which the
    /// grammar around it reads.
    #[test]
    fn an_expression_ends_where_its_statement_goes_on() {
        assert_eq!(
            read("(a + 1) |> b"),
            Ok(vec!["a + 1".into(), "|>".into(), "b".into()])
        );
        assert!(read("a + 1 |> b").is_err());
        assert_eq!(read("a\nb"), Ok(vec!["a".into(), "\n".into(), "b".into()]));
        assert_eq!(
            read("crp > 2.0 {"),
            Ok(vec!["crp > 2.0".into(), "{".into()])
        );
        assert_eq!(read("a: b"), Ok(vec!["a".into(), ":".into(), "b".into()]));
        assert_eq!(
            read("if a { b } else { c }\nd"),
            Ok(vec![
                "if a { b } else { c }".into(),
                "\n".into(),
                "d".into()
            ])
        );
        assert!(read("(if a { b } else { c }) |> d").is_ok());
    }

    /// `|>` gives one value to the call after it as its first argument, in every place that
    /// takes an expression, and the operators after the call take its result.
    #[test]
    fn a_pipeline_is_the_tree_of_its_calls() {
        for (piped, call) in [
            ("a |> log() > 1", "log(a) > 1"),
            ("a |> sum() + 1", "sum(a) + 1"),
            ("a |> abs() ^ 2 * b", "abs(a) ^ 2 * b"),
            ("(a + 1) |> abs()", "abs(a + 1)"),
            ("(-a) |> abs()", "abs(-a)"),
            ("a.b |> round(1) |> abs()", "abs(round(a.b, 1))"),
            ("[1, 2] |> sum()", "sum([1, 2])"),
            ("@a |> abs()", "abs(@a)"),
            (
                "a |> sum(skip_missing = true)",
                "sum(a, skip_missing = true)",
            ),
            ("mean(a |> map(.x + 1))", "mean(map(a, .x + 1))"),
            ("map(a, .x |> sqrt())", "map(a, sqrt(.x))"),
            ("a |> map(|v| v |> sqrt())", "map(a, |v| sqrt(v))"),
            (
                "a |> map(sqrt) |> filter(.x > 1)",
                "filter(map(a, sqrt), .x > 1)",
            ),
            ("(a |> abs()) * 2", "abs(a) * 2"),
            ("[a |> abs(), b]", "[abs(a), b]"),
            (
                "if a |> sum() > 1 { b |> abs() } else { 0 }",
                "if sum(a) > 1 { abs(b) } else { 0 }",
            ),
            ("\"b\" |> each() |> mean()", "mean(each(\"b\"))"),
        ] {
            let read = |t: &str| parse(t).unwrap_or_else(|e| panic!("{t}: {e:?}"));
            assert!(read(piped).is_same(&read(call)), "{piped}");
        }
        // The place of a call is that of its value too, and of the whole pipeline.
        let e = parse("b + 0 * (a |> abs())").unwrap();
        let at = e.at(&[1, 1]).unwrap().span();
        assert_eq!((at.start, at.end), (9, 19));
    }

    /// An operator at the end of a line takes the next line's operand, past a
    /// comment, and an operator at the start of a line continues nothing.
    #[test]
    fn an_operator_at_the_end_of_a_line_takes_the_next_line() {
        for text in [
            "a &&\n  b",
            "a && # why\n # more\n b",
            "f_x >=\n-1",
            "abs(\n\na\n)",
            "!\na",
        ] {
            assert_eq!(read(text), Ok(vec![text.to_string()]), "{text}");
        }
        let found = |text: &str| match read(text).map_err(|e| (e.kind().clone(), e.span())) {
            Err((
                K::Unexpected {
                    expected: Expected::Operand,
                    found,
                },
                at,
            )) => (found, at.start),
            other => panic!("{text}: {other:?}"),
        };
        assert_eq!(found("a &&\n\nb"), (TokenFound::EndOfLine, 5));
        assert_eq!(found("a &&"), (TokenFound::EndOfText, 4));
        assert_eq!(found("a &&\n"), (TokenFound::EndOfText, 5));
        assert_eq!(found("a\n&& b"), (TokenFound::Punctuation("&&"), 2));
        assert_eq!(found("a +\n/// b"), (TokenFound::Rationale, 4));
    }

    /// Each expression counts its own depth, so a long text of shallow ones
    /// reads whole.
    #[test]
    fn each_expression_of_a_text_counts_its_own_depth() {
        let text = vec!["((a + 1) * 2)"; 500].join("\n");
        assert_eq!(read(&text).map(|r| r.len()), Ok(999));
    }
}
