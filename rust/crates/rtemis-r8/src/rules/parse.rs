//! r8's parser of rule text: a parser by precedence (Pratt) over the tokens
//! of `rules::lex` that builds the IR's [`Logic`] directly and stops at the
//! first refusal, each refusal with its code, its place in the text, and its
//! typed [`Fault`].
//!
//! The text has one spelling of each tree: two texts of one IR differ only in
//! whitespace, in redundant parentheses, and in the digits of a number. The
//! parser builds a call at any count of arguments, and the compiler refuses a
//! wrong count. The depth of the tree is bounded as the declaration's check
//! bounds it ([`MAX_EXPRESSION_DEPTH`] levels of calls and arrays, a leaf one level),
//! and the recursion of the parser counts each expression and each `if`.
//! spec: R8/cleanup#aggregates-if-val-and--in-r8s-rule-text

use crate::ir::build::call;
use crate::ir::{Double, FieldPath, Logic, Operator};
use crate::name::{Name, is_identifier, nearest};
use crate::rules::INTEGER_MIN;
use crate::rules::MAX_EXPRESSION_DEPTH;
use crate::rules::fault::{Among, Fault, Part, Phrase, Shape, if_without_else, phrase};
use crate::rules::lex::{Parse, ParseError, SourceSpan, Tok, lex, refusal, syntax};
use crate::rules::spelling::{
    R8_COMPARISON, R8_INFIX, R8_PREFIX, is_variadic, r8_function, r8_function_name, takes_na_rm,
};

/// The order of the arguments of `each()`.
const EACH_ORDER: &str = "names, base_type, starts_with, ends_with, matches, exclude";

/// The keys of `each()` after its names, in the order of the IR's pairs.
const EACH_KEYS: &[&str] = &[
    "names",
    "base_type",
    "starts_with",
    "ends_with",
    "matches",
    "exclude",
];

/// The tree that a text spells.
#[derive(Debug, Clone, PartialEq)]
pub struct ParsedLogic {
    logic: Logic,
}

impl ParsedLogic {
    /// The tree.
    pub fn logic(&self) -> &Logic {
        &self.logic
    }

    /// The tree, owned.
    pub fn into_logic(self) -> Logic {
        self.logic
    }
}

/// The tree of the rule text `text`, or its first refusal.
pub fn parse(text: &str) -> Result<ParsedLogic, Box<ParseError>> {
    let mut p = Parser {
        toks: lex(text)?,
        pos: 0,
        recursion: 0,
    };
    let (logic, _) = p.full()?;
    let (tok, at) = p.peek();
    if *tok != Tok::End {
        return Err(syntax(at, "an operator or the end of the text", tok.part()));
    }
    debug_assert_eq!(p.toks.last().map(|t| t.1.end as usize), Some(text.len()));
    Ok(ParsedLogic { logic })
}

/// A tree and its depth, in the levels of [`MAX_EXPRESSION_DEPTH`].
type Built = (Logic, u32);

/// An argument of a call: its name, if named, its value, and its place.
struct Arg {
    name: Option<String>,
    value: Built,
    at: SourceSpan,
}

struct Parser {
    toks: Vec<(Tok, SourceSpan)>,
    pos: usize,
    recursion: u32,
}

impl Parser {
    fn peek(&self) -> (&Tok, SourceSpan) {
        let (t, s) = &self.toks[self.pos];
        (t, *s)
    }

    fn peek2(&self) -> &Tok {
        &self.toks[(self.pos + 1).min(self.toks.len() - 1)].0
    }

    fn next(&mut self) -> (Tok, SourceSpan) {
        let t = self.toks[self.pos].clone();
        if t.0 != Tok::End {
            self.pos += 1;
        }
        t
    }

    fn expect(&mut self, p: &'static str, expected: impl Into<Phrase>) -> Parse<SourceSpan> {
        let (tok, at) = self.peek();
        if tok.is(p) {
            Ok(self.next().1)
        } else {
            Err(syntax(at, expected, tok.part()))
        }
    }

    fn previous_end(&self) -> SourceSpan {
        self.toks[self.pos.saturating_sub(1)].1
    }

    /// The node `op` of `args`, refused where it nests deeper than
    /// [`MAX_EXPRESSION_DEPTH`].
    fn node(&self, op: Operator, args: Vec<Built>, at: SourceSpan) -> Parse<Built> {
        let depth = 1 + args.iter().map(|a| a.1).max().unwrap_or(0);
        if depth > MAX_EXPRESSION_DEPTH {
            return Err(too_deep(at));
        }
        Ok((call(op, args.into_iter().map(|a| a.0).collect()), depth))
    }

    /// An expression where an `if` stands bare: the whole text, an argument,
    /// an item, a branch's value, or the inside of parentheses.
    fn full(&mut self) -> Parse<Built> {
        if !self.peek().0.is("if") {
            return self.expr(1);
        }
        // An `if` in a branch recurses here without `expr()`, so it counts.
        self.recursion += 1;
        if self.recursion > 2 * MAX_EXPRESSION_DEPTH {
            return Err(too_deep(self.peek().1));
        }
        let built = self.if_else();
        self.recursion -= 1;
        let built = built?;
        let (tok, at) = self.peek();
        if !(matches!(tok, Tok::End) || [")", "]", "}", ","].iter().any(|p| tok.is(p))) {
            return Err(refusal(
                "rule_syntax",
                at,
                Fault::wrong(Shape::Form, if_operand(), "takes", "parentheses")
                    .found(tok.part())
                    .hint(phrase!["write ", Part::Token("(if a { b } else { c })")]),
            ));
        }
        Ok(built)
    }

    fn expr(&mut self, min: u8) -> Parse<Built> {
        self.recursion += 1;
        if self.recursion > 2 * MAX_EXPRESSION_DEPTH {
            return Err(too_deep(self.peek().1));
        }
        let start = self.peek().1;
        // `!x` without parentheses, until an operator takes it as its left
        // operand.
        let mut negation = self.peek().0.is("!");
        let mut left = self.operand()?;
        loop {
            let (tok, at) = self.peek();
            let Some(&(sym, op, prec)) = R8_INFIX.iter().find(|(s, ..)| tok.is(s)) else {
                break;
            };
            if prec < min {
                break;
            }
            self.next();
            let right = self.expr(if op == Operator::Pow { prec } else { prec + 1 })?;
            if negation && (R8_COMPARISON..R8_PREFIX).contains(&prec) {
                return Err(negation_ambiguous(start.to(at), left.0, sym, op, right.0));
            }
            negation = false;
            let compared = (prec == R8_COMPARISON).then(|| right.0.clone());
            left = self.node(op, vec![left, right], start.to(at))?;
            let (next, next_at) = self.peek();
            if let Some(&(_, op2, _)) = R8_INFIX
                .iter()
                .find(|(s, _, p)| *p == R8_COMPARISON && next.is(s))
                && let Some(b) = compared
            {
                return Err(chained(next_at, left.0.clone(), op2, b));
            }
        }
        self.recursion -= 1;
        Ok(left)
    }

    fn operand(&mut self) -> Parse<Built> {
        let (tok, at) = self.next();
        match tok {
            Tok::Num(text, double) => number(&text, double, false, at),
            Tok::Str(s) => Ok((Logic::String(s.into()), 1)),
            Tok::Punct("-") | Tok::Punct("!") => {
                let negative = tok.is("-");
                if negative
                    && let Tok::Num(text, double) = self.peek().0.clone()
                    && !self.peek2().is("^")
                {
                    let (_, n) = self.next();
                    return number(&text, double, true, at.to(n));
                }
                let x = self.expr(R8_PREFIX + 1)?;
                let op = if negative {
                    Operator::Sub
                } else {
                    Operator::Not
                };
                self.node(op, vec![x], at)
            }
            Tok::Punct("+") => Err(refusal(
                "rule_syntax",
                at,
                Fault::wrong(
                    Shape::Form,
                    "the text",
                    "takes",
                    phrase!["no prefix ", Part::Token("+")],
                )
                .hint("write the operand alone"),
            )),
            Tok::Punct("(") => {
                let x = self.full()?;
                self.expect(")", "a closing parenthesis")?;
                Ok(x)
            }
            Tok::Punct("[") => {
                let items = self.list("]")?;
                self.node_array(items.into_iter().map(|a| a.value).collect(), at)
            }
            Tok::Punct(".") => self.path(String::from("."), at),
            Tok::Name(n) if n == "true" || n == "false" => Ok((Logic::Bool(n == "true"), 1)),
            Tok::Name(n) if n == "null" => Ok((Logic::Null, 1)),
            Tok::Name(n) if n == "val" && self.peek().0.is("(") => Err(refusal(
                "val_in_text",
                at,
                Fault::wrong(
                    Shape::Form,
                    Part::Token("val()"),
                    "takes",
                    "an outside value, which r8's text holds as a constant",
                )
                .hint("write the value as a constant"),
            )),
            Tok::Name(n) if n == "if" => Err(refusal(
                "rule_syntax",
                at,
                Fault::wrong(Shape::Form, if_operand(), "takes", "parentheses")
                    .hint(phrase!["write ", Part::Token("(if a { b } else { c })")]),
            )),
            Tok::Name(n) if self.peek().0.is("::") => self.typed_call(n, at),
            Tok::Name(n) if self.peek().0.is("(") => self.function(n, at),
            Tok::Name(n) | Tok::Ticked(n) => {
                bare_or_ticked(&n, matches!(self.toks[self.pos - 1].0, Tok::Ticked(_)), at)?;
                self.path(n, at)
            }
            other => Err(syntax(at, "an operand", other.part())),
        }
    }

    fn node_array(&self, items: Vec<Built>, at: SourceSpan) -> Parse<Built> {
        let depth = 1 + items.iter().map(|a| a.1).max().unwrap_or(0);
        if depth > MAX_EXPRESSION_DEPTH {
            return Err(too_deep(at));
        }
        Ok((
            Logic::Array(items.into_iter().map(|a| a.0).collect()),
            depth,
        ))
    }

    /// A path whose first name is `first`: `.x` after a `.`, or a name.
    fn path(&mut self, first: String, at: SourceSpan) -> Parse<Built> {
        let mut names = vec![first];
        if names[0] == "." {
            match self.next() {
                (Tok::Name(x), _) if x == "x" => names[0] = String::from(".x"),
                (t, s) => return Err(syntax(s, Part::Token(".x"), t.part())),
            }
        }
        while self.peek().0.is(".") {
            self.next();
            let (t, s) = self.next();
            match t {
                Tok::Name(n) | Tok::Ticked(n) => {
                    bare_or_ticked(&n, matches!(self.toks[self.pos - 1].0, Tok::Ticked(_)), s)?;
                    names.push(n);
                }
                t => {
                    return Err(syntax(
                        s,
                        phrase!["a name after ", Part::Token(".")],
                        t.part(),
                    ));
                }
            }
        }
        let at = at.to(self.previous_end());
        FieldPath::new(&names)
            .map(|p| (Logic::Path(p), 1))
            .map_err(|f| refusal("rule_path", at, Fault::Read(f)))
    }

    /// The items of a bracket up to `close`, each named or not.
    fn list(&mut self, close: &'static str) -> Parse<Vec<Arg>> {
        let mut out = Vec::new();
        while !self.peek().0.is(close) {
            let start = self.peek().1;
            let name = match (self.peek().0.clone(), self.peek2().is("=")) {
                (Tok::Name(n), true) if close == ")" => {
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
                return Err(syntax(
                    comma,
                    phrase!["an item after ", Part::Token(",")],
                    Part::Token(close),
                ));
            }
        }
        self.expect(close, phrase![Part::Token(","), " or ", Part::Token(close)])?;
        Ok(out)
    }

    fn if_else(&mut self) -> Parse<Built> {
        let start = self.next().1;
        let mut args = Vec::new();
        loop {
            args.push(self.expr(1)?);
            self.expect("{", phrase![Part::Token("{"), " after the condition"])?;
            args.push(self.full()?);
            self.expect("}", Part::Token("}"))?;
            if !self.peek().0.is("else") {
                let at = start.to(self.previous_end());
                let refs: Vec<&Logic> = args.iter().map(|a| &a.0).collect();
                return Err(refusal("rule_if_without_else", at, if_without_else(&refs)));
            }
            self.next();
            if self.peek().0.is("if") {
                self.next();
                continue;
            }
            self.expect(
                "{",
                phrase![
                    Part::Token("{"),
                    " or ",
                    Part::Token("if"),
                    " after ",
                    Part::Token("else")
                ],
            )?;
            args.push(self.full()?);
            self.expect("}", Part::Token("}"))?;
            return self.node(Operator::If, args, start.to(self.previous_end()));
        }
    }

    /// A call of the dialect's function `name`, `each()`, or the refused
    /// `na_rm()`.
    fn function(&mut self, name: String, at: SourceSpan) -> Parse<Built> {
        self.next();
        let args = self.list(")")?;
        let whole = at.to(self.previous_end());
        if name == "each" {
            return self.each(args, whole);
        }
        if name == "na_rm" {
            let positional: Vec<Logic> = args.into_iter().map(|a| a.value.0).collect();
            let example = call(Operator::Sum, vec![call(Operator::NaRm, positional)]);
            return Err(refusal(
                "rule_na_rm",
                whole,
                Fault::wrong(
                    Shape::Form,
                    Part::Token("na_rm"),
                    "is",
                    "the last argument of an aggregate",
                )
                .hint(phrase!["write ", Part::Expr(Box::new(example))]),
            ));
        }
        let Some(op) = r8_function(&name) else {
            return Err(refusal("rule_operator", at, unknown_function(&name)));
        };
        let mut positional = Vec::new();
        let mut na_rm: Option<SourceSpan> = None;
        for a in args {
            match a.name.as_deref() {
                None if na_rm.is_some() => {
                    return Err(na_rm_refusal(
                        na_rm.unwrap_or(a.at),
                        op,
                        "is",
                        "the last argument",
                        None,
                    ));
                }
                None => positional.push(a.value),
                Some("na_rm") if na_rm.is_some() => {
                    return Err(na_rm_refusal(a.at, op, "is", "given once", None));
                }
                Some("na_rm") if !takes_na_rm(op) => {
                    return Err(refusal(
                        "rule_na_rm",
                        a.at,
                        Fault::wrong(
                            Shape::Form,
                            op,
                            "takes",
                            phrase!["no ", Part::Token("na_rm")],
                        ),
                    ));
                }
                Some("na_rm") => match a.value.0 {
                    Logic::Bool(true) => na_rm = Some(a.at),
                    other => {
                        let without = call(op, positional.iter().map(|x| x.0.clone()).collect());
                        let hint = matches!(other, Logic::Bool(false))
                            .then(|| phrase!["write ", Part::Expr(Box::new(without))]);
                        return Err(na_rm_refusal(
                            a.at,
                            op,
                            "takes",
                            Part::Token("true"),
                            Some((other, hint)),
                        ));
                    }
                },
                Some(_) => {
                    return Err(syntax(
                        a.at,
                        phrase![
                            "arguments by position, and ",
                            Part::Token("na_rm = true"),
                            " last"
                        ],
                        Part::Words("an argument by name"),
                    ));
                }
            }
        }
        // `and(a, b)` and the like: a second spelling of the infix form.
        if na_rm.is_none() && positional.len() == 2 && is_variadic(op) {
            let infix = call(op, positional.into_iter().map(|x| x.0).collect());
            return Err(syntax(
                whole,
                phrase![
                    "the operator between two operands, ",
                    Part::Expr(Box::new(infix))
                ],
                Part::Words("a function of two operands"),
            ));
        }
        if let Some(at) = na_rm {
            let inner = self.node(Operator::NaRm, positional, at)?;
            self.node(op, vec![inner], whole)
        } else {
            self.node(op, positional, whole)
        }
    }

    /// `each(...)`: its names, then each named key in the IR's order.
    fn each(&mut self, args: Vec<Arg>, whole: SourceSpan) -> Parse<Built> {
        let mut names = Vec::new();
        let mut pairs: Vec<Built> = Vec::new();
        let mut last = 0;
        for a in args {
            match a.name {
                None if last > 0 => {
                    return Err(syntax(
                        a.at,
                        "the names before the arguments by name",
                        Part::Words("a name after them"),
                    ));
                }
                None => match a.value.0 {
                    Logic::String(_) => names.push(a.value),
                    _ => {
                        return Err(syntax(
                            a.at,
                            "a string, the name of a column",
                            Part::Words("another operand"),
                        ));
                    }
                },
                Some(key) => {
                    let Some(k) = EACH_KEYS.iter().position(|x| *x == key) else {
                        return Err(syntax(
                            a.at,
                            phrase!["a key of ", Operator::Each, ": ", Part::Token(EACH_ORDER)],
                            Part::Name(key),
                        ));
                    };
                    if k < last || (k == 0 && !names.is_empty()) {
                        return Err(syntax(
                            a.at,
                            phrase![
                                "the arguments of ",
                                Operator::Each,
                                " in the order ",
                                Part::Token(EACH_ORDER)
                            ],
                            Part::Name(key),
                        ));
                    }
                    last = k.max(1);
                    let values = match a.value {
                        (Logic::Array(items), _)
                            if items.len() == 1 || (k == 0 && !items.is_empty()) =>
                        {
                            return Err(syntax(
                                a.at,
                                "one string without brackets, and a list of names by position",
                                Part::Words("a list of one item"),
                            ));
                        }
                        (Logic::Array(items), d) => (Logic::Array(items), d),
                        (x, d) => (Logic::Array(Box::new([x])), d + 1),
                    };
                    pairs.extend([(Logic::String(EACH_KEYS[k].into()), 1), values]);
                }
            }
        }
        let mut all = Vec::new();
        if !names.is_empty() {
            all.push((Logic::String("names".into()), 1));
            all.push(self.node_array(names, whole)?);
        }
        all.extend(pairs);
        self.node(Operator::Each, all, whole)
    }

    /// A typed function's call, `pkg::f(p = v, ...)`.
    fn typed_call(&mut self, namespace: String, at: SourceSpan) -> Parse<Built> {
        self.next();
        let (tok, f_at) = self.next();
        let Tok::Name(f) = tok else {
            return Err(syntax(f_at, "the name of a typed function", tok.part()));
        };
        self.expect(
            "(",
            phrase![Part::Token("("), " after the name of a typed function"],
        )?;
        let args = self.list(")")?;
        let whole = at.to(self.previous_end());
        let named = |n: &str, at: SourceSpan| {
            Name::new(n).map_err(|_| {
                refusal(
                    "rule_call",
                    at,
                    Fault::wrong(
                        Shape::Form,
                        Part::Name(n.to_string()),
                        "is",
                        "a name of letters, digits, and underscores that starts with a letter",
                    ),
                )
            })
        };
        named(&namespace, at)?;
        named(&f, f_at)?;
        let mut out = vec![(Logic::String(format!("{namespace}::{f}").into()), 1)];
        for a in args {
            let Some(p) = a.name else {
                return Err(refusal(
                    "rule_call",
                    a.at,
                    Fault::wrong(
                        Shape::Form,
                        "a typed function's call",
                        "takes",
                        "each argument by the name of its parameter",
                    ),
                ));
            };
            named(&p, a.at)?;
            out.extend([(Logic::String(p.into()), 1), a.value]);
        }
        self.node(Operator::Call, out, whole)
    }
}

/// The literal of the number token `text`, negative after a prefix `-`.
fn number(text: &str, double: bool, negative: bool, at: SourceSpan) -> Parse<Built> {
    let range = || {
        refusal(
            "rule_number",
            at,
            Fault::wrong(
                Shape::Form,
                "an integer",
                "is",
                "from -2,147,483,647 to 2,147,483,647",
            )
            .hint("write a double, with a fraction or an exponent"),
        )
    };
    let zero = |s: &'static str| {
        refusal(
            "rule_number",
            at,
            Fault::wrong(Shape::Form, "a zero", "takes", "no sign")
                .hint(phrase!["write ", Part::Token(s)]),
        )
    };
    if double {
        let x: f64 = text.parse().unwrap_or(f64::INFINITY);
        let x = if negative { -x } else { x };
        if negative && x == 0.0 {
            return Err(zero("0.0"));
        }
        return Double::constant(x)
            .map(|d| (Logic::Double(d), 1))
            .map_err(|_| {
                refusal(
                    "rule_number",
                    at,
                    Fault::wrong(Shape::Form, "a double", "is", "finite"),
                )
            });
    }
    let n: i64 = text.parse().map_err(|_| range())?;
    let n = if negative { -n } else { n };
    if negative && n == 0 {
        return Err(zero("0"));
    }
    match i32::try_from(n) {
        Ok(i) if i >= INTEGER_MIN => Ok((Logic::Integer(i), 1)),
        _ => Err(range()),
    }
}

/// Refuses a bare name that r8's text writes in backticks, and a name in
/// backticks that it writes bare.
fn bare_or_ticked(name: &str, ticked: bool, at: SourceSpan) -> Parse<()> {
    let bare = is_identifier(name);
    if ticked && name == ".x" {
        return Err(refusal(
            "rule_syntax",
            at,
            Fault::wrong(
                Shape::Form,
                Part::Token(".x"),
                "is",
                "written without backticks",
            ),
        ));
    }
    if bare == ticked {
        let (expected, hint) = if ticked {
            ("written without backticks", "write the name without them")
        } else {
            (
                "written in backticks, since it is a reserved word or no identifier",
                "write the name in backticks",
            )
        };
        return Err(refusal(
            "rule_syntax",
            at,
            Fault::wrong(Shape::Form, Part::Name(name.to_string()), "is", expected).hint(hint),
        ));
    }
    Ok(())
}

fn unknown_function(name: &str) -> Fault {
    let known: Vec<&str> = Operator::ALL
        .iter()
        .filter_map(|op| r8_function_name(*op))
        .collect();
    Fault::Unknown {
        name: name.to_string(),
        among: Among::Operators,
        known: known.iter().take(8).map(|s| s.to_string()).collect(),
        total: known.len(),
        nearest: nearest(name, known.iter().copied()).map(str::to_string),
    }
}

fn na_rm_refusal(
    at: SourceSpan,
    op: Operator,
    verb: &'static str,
    expected: impl Into<Phrase>,
    found: Option<(Logic, Option<Phrase>)>,
) -> Box<ParseError> {
    let mut fault = Fault::wrong(
        Shape::Form,
        phrase![Part::Token("na_rm"), " of ", op],
        verb,
        expected,
    );
    if let Some((x, hint)) = found {
        fault = fault.found(Part::Expr(Box::new(x))).hint_of(hint);
    }
    refusal("rule_na_rm", at, fault)
}

/// `a < b < c`, refused with `a < b && b < c` as its suggestion.
fn chained(at: SourceSpan, first: Logic, op2: Operator, b: Logic) -> Box<ParseError> {
    let example = call(
        Operator::And,
        vec![
            first,
            call(
                op2,
                vec![b, Logic::Path(FieldPath::new(&["c"]).expect("a name"))],
            ),
        ],
    );
    refusal(
        "rule_comparison_chained",
        at,
        Fault::wrong(
            Shape::Form,
            "a comparison",
            "takes",
            "no comparison as an operand without parentheses",
        )
        .hint(phrase!["write ", Part::Expr(Box::new(example))]),
    )
}

/// The refusal of an ungrouped `!x` as the left operand of arithmetic, a
/// comparison, or `in`, which R reads with `!` around the whole operation:
/// R reads `!a == b` as `!(a == b)`, and r8 binds `!` tighter. The hint gives
/// both groupings of the text, `!(a == b)` and `(!a) == b`.
/// spec: R8/cleanup#aggregates-if-val-and--in-r8s-rule-text
fn negation_ambiguous(
    at: SourceSpan,
    negation: Logic,
    sym: &'static str,
    op: Operator,
    right: Logic,
) -> Box<ParseError> {
    let Logic::Call { args, .. } = &negation else {
        unreachable!("a negation is a call of `!`")
    };
    let x = args[0].clone();
    let outer = call(Operator::Not, vec![call(op, vec![x, right.clone()])]);
    let inner = call(op, vec![negation.clone(), right]);
    refusal(
        "rule_negation_ambiguous",
        at,
        Fault::wrong(
            Shape::Form,
            phrase![
                Part::Expr(Box::new(negation)),
                " as the left operand of ",
                Part::Token(sym)
            ],
            "takes",
            "parentheses",
        )
        .hint(phrase![
            "write ",
            Part::Expr(Box::new(outer)),
            " or ",
            Part::Expr(Box::new(inner))
        ]),
    )
}

fn if_operand() -> Phrase {
    phrase!["an ", Part::Token("if"), " as an operand"]
}

fn too_deep(at: SourceSpan) -> Box<ParseError> {
    refusal("too_deep", at, crate::rules::too_deep_fault())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn ir(v: serde_json::Value) -> Logic {
        serde_json::from_value(v).expect("a tree")
    }

    fn reads(text: &str, v: serde_json::Value) {
        assert_eq!(
            parse(text).map(ParsedLogic::into_logic),
            Ok(ir(v)),
            "{text}"
        );
    }

    fn refuses(text: &str, code: &str) -> SourceSpan {
        let e = parse(text).expect_err(text);
        assert_eq!(e.code, code, "{text}: {:?}", e.fault);
        assert!(!e.fault.sentence(&crate::problem::Neutral).is_empty());
        e.at
    }

    fn i(n: i32) -> serde_json::Value {
        json!({"$integer": n})
    }

    #[test]
    fn reads_literals_and_paths() {
        reads("1", i(1));
        reads("-1", i(-1));
        reads("- 1", i(-1));
        reads("2147483647", i(2147483647));
        reads("-2147483647", i(-2147483647));
        reads("1.0", json!(1.0));
        reads("1e21", json!(1e21));
        reads("1.5e-3", json!(0.0015));
        reads("true", json!(true));
        reads("null", json!(null));
        reads(r#""a\n\"\u{e9}""#, json!("a\n\"é"));
        reads("[]", json!([]));
        reads("[1.0, [null], \"x\"]", json!([1.0, [null], "x"]));
        reads("a.b", json!({"val": ["a", "b"]}));
        reads(".x.b", json!({"val": [".x", "b"]}));
        reads(
            "`Sepal.Length` > 5.0",
            json!({">": [{"val": ["Sepal.Length"]}, 5.0]}),
        );
        reads(
            "`true` == `a\\`b`",
            json!({"===": [{"val": ["true"]}, {"val": ["a`b"]}]}),
        );
    }

    #[test]
    fn a_minus_folds_into_one_number_token_alone() {
        reads("-(1)", json!({"-": [i(1)]}));
        reads("--1", json!({"-": [i(-1)]}));
        reads("-1^2", json!({"-": [{"^": [i(1), i(2)]}]}));
        reads("(-1)^2", json!({"^": [i(-1), i(2)]}));
        reads("a^-1", json!({"^": [{"val": ["a"]}, i(-1)]}));
        reads(
            "a^-1^2",
            json!({"^": [{"val": ["a"]}, {"-": [{"^": [i(1), i(2)]}]}]}),
        );
        reads("a-1", json!({"-": [{"val": ["a"]}, i(1)]}));
        reads("a - -1", json!({"-": [{"val": ["a"]}, i(-1)]}));
        reads("-a", json!({"-": [{"val": ["a"]}]}));
    }

    #[test]
    fn reads_precedence_and_grouping() {
        reads(
            "a + b * c",
            json!({"+": [{"val": ["a"]}, {"*": [{"val": ["b"]}, {"val": ["c"]}]}]}),
        );
        reads(
            "a - b - c",
            json!({"-": [{"-": [{"val": ["a"]}, {"val": ["b"]}]}, {"val": ["c"]}]}),
        );
        reads(
            "a ^ b ^ c",
            json!({"^": [{"val": ["a"]}, {"^": [{"val": ["b"]}, {"val": ["c"]}]}]}),
        );
        reads("!a ^ 2", json!({"!": [{"^": [{"val": ["a"]}, i(2)]}]}));
        reads(
            "a % b",
            json!({"floor_mod": [{"val": ["a"]}, {"val": ["b"]}]}),
        );
        reads("a in [1, 2]", json!({"in": [{"val": ["a"]}, [i(1), i(2)]]}));
        reads(
            "a || b && c",
            json!({"or": [{"val": ["a"]}, {"and": [{"val": ["b"]}, {"val": ["c"]}]}]}),
        );
        reads(
            "a && b && c",
            json!({"and": [{"and": [{"val": ["a"]}, {"val": ["b"]}]}, {"val": ["c"]}]}),
        );
        reads(
            "(a < b) == c",
            json!({"===": [{"<": [{"val": ["a"]}, {"val": ["b"]}]}, {"val": ["c"]}]}),
        );
        reads("a != b", json!({"!==": [{"val": ["a"]}, {"val": ["b"]}]}));
    }

    #[test]
    fn reads_calls() {
        reads(
            "floor_div(a, 2)",
            json!({"floor_div": [{"val": ["a"]}, i(2)]}),
        );
        reads("n()", json!({"n": []}));
        reads("is_null(x)", json!({"is_null": [{"val": ["x"]}]}));
        reads(
            "sum(x, na_rm = true)",
            json!({"sum": [{"na_rm": [{"val": ["x"]}]}]}),
        );
        reads(
            "quantile(x, 0.9, na_rm = true)",
            json!({"quantile": [{"na_rm": [{"val": ["x"]}, 0.9]}]}),
        );
        reads(
            "abs(x, y)",
            json!({"abs": [{"val": ["x"]}, {"val": ["y"]}]}),
        );
        reads(
            "pkg::f(p = 1, q = a)",
            json!({"call": ["pkg::f", "p", i(1), "q", {"val": ["a"]}]}),
        );
        reads("each()", json!({"each": []}));
        reads(
            r#"each("alpha", "beta", base_type = "double", exclude = ["a", "b"])"#,
            json!({"each": ["names", ["alpha", "beta"], "base_type", ["double"], "exclude", ["a", "b"]]}),
        );
        reads("each(names = [])", json!({"each": ["names", []]}));
    }

    /// `and`, `or`, `+`, and `*` of another count of operands than two are
    /// functions, which read as one call of that count; two operands are
    /// infix, and the function of two is refused as a second spelling, with
    /// the infix text as the expected form.
    #[test]
    fn reads_an_operator_of_another_count_than_two_as_a_function() {
        let (a, b, c) = (
            json!({"val": ["a"]}),
            json!({"val": ["b"]}),
            json!({"val": ["c"]}),
        );
        reads("and(a, b, c)", json!({"and": [a, b, c]}));
        reads("or(a)", json!({"or": [a]}));
        reads("and()", json!({"and": []}));
        reads("add(a, b, c)", json!({"+": [a, b, c]}));
        reads("mul(a, b, c, 2)", json!({"*": [a, b, c, i(2)]}));
        reads("add(a)", json!({"+": [a]}));
        reads(
            "!and(a, b, c) || d",
            json!({"or": [{"!": [{"and": [a, b, c]}]}, {"val": ["d"]}]}),
        );
        for (t, infix) in [
            ("and(a, b)", "a && b"),
            ("or(a, b)", "a || b"),
            ("add(a, b)", "a + b"),
            ("mul(a, 2)", "a * 2"),
        ] {
            assert_eq!(
                refuses(t, "rule_syntax"),
                SourceSpan {
                    start: 0,
                    end: t.len() as u32
                }
            );
            let e = parse(t).expect_err(t);
            let sentence = e.fault.sentence(&crate::problem::Neutral);
            assert!(sentence.contains(infix), "{t}: {sentence}");
        }
        for e in [
            json!({"and": [a, b, c]}),
            json!({"or": [a]}),
            json!({"+": [a, b, c]}),
            json!({"*": [a, {"+": [b, c, a]}, c]}),
            json!({"+": [{"and": [a, b, c]}, a]}),
        ] {
            let e = ir(e);
            let written = crate::rules::text::text(&e);
            assert_eq!(
                parse(&written).map(ParsedLogic::into_logic),
                Ok(e),
                "{written}"
            );
        }
    }

    #[test]
    fn reads_if_flat_nested_and_bare() {
        let v = |s: &str| json!({"val": [s]});
        let (a, b, c, d, e) = (v("a"), v("b"), v("c"), v("d"), v("e"));
        reads("if a { b } else { c }", json!({"if": [a, b, c]}));
        reads(
            "if a { b } else if c { d } else { e }",
            json!({"if": [a, b, c, d, e]}),
        );
        reads(
            "if a { b } else { if c { d } else { e } }",
            json!({"if": [a, b, {"if": [c, d, e]}]}),
        );
        reads(
            "1 + (if a { b } else { c })",
            json!({"+": [i(1), {"if": [a, b, c]}]}),
        );
        reads(
            "max(if a { b } else { c }, 1)",
            json!({"max": [{"if": [a, b, c]}, i(1)]}),
        );
    }

    #[test]
    fn whitespace_and_redundant_parentheses_read_to_one_tree() {
        let one = parse("a+b*c").expect("a tree");
        for t in ["a + b * c", " a\n+\tb * (c) ", "(a + (b * c))"] {
            assert_eq!(parse(t).expect("a tree").logic(), one.logic(), "{t}");
        }
    }

    #[test]
    fn refuses_each_second_spelling_and_malformed_text() {
        for t in [
            "01",
            "+1",
            "a &&",
            "(a",
            "[1,]",
            "f(1,)",
            "`a`",
            "`.x`",
            "TRUE",
            "_a",
            "a.",
            "if a { b } else { c } + 1",
            "1 + if a { b } else { c }",
            "each(\"a\", base_type = [\"x\"])",
            "each(exclude = \"a\", base_type = \"b\")",
            "each(base_type = \"b\", \"a\")",
            "sum(x, y = 1)",
            "pkg::f(1)",
        ] {
            let e = parse(t).expect_err(t);
            let code = e.code;
            assert!(!e.fault.sentence(&crate::problem::Neutral).is_empty());
            assert!(["rule_syntax", "rule_call"].contains(&code), "{t}: {code}");
        }
        assert_eq!(
            refuses("a + )", "rule_syntax"),
            SourceSpan { start: 4, end: 5 }
        );
        assert_eq!(
            refuses("a b", "rule_syntax"),
            SourceSpan { start: 2, end: 3 }
        );
    }

    #[test]
    fn refuses_numbers_out_of_range_and_signed_zeros() {
        for t in [
            "2147483648",
            "-2147483648",
            "99999999999999999999",
            "1e400",
            "-0",
            "-0.0",
        ] {
            refuses(t, "rule_number");
        }
    }

    #[test]
    fn refuses_with_the_codes_of_the_dialect() {
        assert_eq!(
            refuses("a < b < c", "rule_comparison_chained"),
            SourceSpan { start: 6, end: 7 }
        );
        refuses("a == b <= c", "rule_comparison_chained");
        assert_eq!(
            refuses("val(x) > 1", "val_in_text"),
            SourceSpan { start: 0, end: 3 }
        );
        assert_eq!(
            refuses("cost < sums(x)", "rule_operator"),
            SourceSpan { start: 7, end: 11 }
        );
        refuses("if a { b }", "rule_if_without_else");
        refuses("if a { b } else if c { d }", "rule_if_without_else");
        refuses("sum(x, na_rm = false)", "rule_na_rm");
        refuses("sum(x, na_rm = 1)", "rule_na_rm");
        refuses("sum(x, na_rm = true, na_rm = true)", "rule_na_rm");
        refuses("sum(na_rm = true, x)", "rule_na_rm");
        refuses("abs(x, na_rm = true)", "rule_na_rm");
        refuses("na_rm(x)", "rule_na_rm");
        refuses("my_pkg::f(`p q` = 1)", "rule_syntax");
    }

    /// An ungrouped `!x` as the left operand of arithmetic, a comparison, or
    /// `in` is refused; elsewhere `!` binds tighter than every binary
    /// operator but `^`. spec: R8/cleanup#aggregates-if-val-and--in-r8s-rule-text
    #[test]
    fn refuses_an_ungrouped_negation_before_a_looser_operator() {
        assert_eq!(
            refuses("!a == b", "rule_negation_ambiguous"),
            SourceSpan { start: 0, end: 5 }
        );
        for t in [
            "!a < 1",
            "!a in [1, 2]",
            "!a + b",
            "!a - b",
            "!a * b",
            "!a / b",
            "!a % b",
            "!a ^ 2 == b",
            "!(a) == b",
            "a == !b + c",
            "a && !b <= c",
        ] {
            refuses(t, "rule_negation_ambiguous");
        }
        let e = parse("!a == b").expect_err("ambiguous");
        let sentence = e.fault.sentence(&crate::problem::Neutral);
        assert!(sentence.contains("!(a == b)"), "{sentence}");
        assert!(sentence.contains("(!a) == b"), "{sentence}");
        let a = || json!({"val": ["a"]});
        let b = || json!({"val": ["b"]});
        reads("!a && b", json!({"and": [{"!": [a()]}, b()]}));
        reads("!a || b", json!({"or": [{"!": [a()]}, b()]}));
        reads("a == !b", json!({"===": [a(), {"!": [b()]}]}));
        reads("(!a) == b", json!({"===": [{"!": [a()]}, b()]}));
        reads("!(a == b)", json!({"!": [{"===": [a(), b()]}]}));
        reads(
            "a * !b + c",
            json!({"+": [{"*": [a(), {"!": [b()]}]}, {"val": ["c"]}]}),
        );
        reads("-!a == b", json!({"===": [{"-": [{"!": [a()]}]}, b()]}));
        reads("!!a", json!({"!": [{"!": [a()]}]}));
    }

    /// The writer groups `!` so that the parser reads its text back to the
    /// same tree.
    #[test]
    fn the_written_negation_reads_back() {
        for t in [
            "(!a) == b",
            "!(a == b)",
            "(!a) + b",
            "!(a + b)",
            "!a && b",
            "!!a",
            "!a ^ 2",
            "-!a == b",
        ] {
            let tree = parse(t).map(ParsedLogic::into_logic).expect(t);
            let written = crate::rules::text::text(&tree);
            let again = parse(&written).map(ParsedLogic::into_logic);
            assert_eq!(again, Ok(tree), "{t} is written {written}");
        }
        let tree = |t| parse(t).map(ParsedLogic::into_logic).expect(t);
        assert_eq!(crate::rules::text::text(&tree("(!a) == b")), "(!a) == b");
        assert_eq!(crate::rules::text::text(&tree("!(a == b)")), "!(a == b)");
    }

    #[test]
    fn the_unknown_function_names_the_nearest() {
        let e = parse("sums(x)").expect_err("unknown");
        assert!(
            matches!(&*e.fault, Fault::Unknown { nearest: Some(n), .. } if n == "sum"),
            "{:?}",
            e.fault
        );
    }

    #[test]
    fn na_rm_false_suggests_the_aggregate_without_it() {
        let e = parse("sum(x, na_rm = false)").expect_err("false");
        let hint = e.fault.hint_text(&crate::problem::Neutral).expect("a hint");
        assert!(hint.contains("sum(x)"), "{hint}");
    }

    #[test]
    fn a_call_is_one_level_of_the_depth() {
        let nested = |n: usize| format!("{}x{}", "abs(".repeat(n), ")".repeat(n));
        assert!(parse(&nested(MAX_EXPRESSION_DEPTH as usize - 1)).is_ok());
        refuses(&nested(MAX_EXPRESSION_DEPTH as usize), "too_deep");
    }

    #[test]
    fn the_depth_is_the_declaration_s_bound() {
        let nested = |n: usize| format!("{}x{}", "[".repeat(n), "]".repeat(n));
        assert!(parse(&nested(MAX_EXPRESSION_DEPTH as usize - 1)).is_ok());
        refuses(&nested(MAX_EXPRESSION_DEPTH as usize), "too_deep");
        let chain = |n: usize| vec!["x == 1"; n].join(" || ");
        assert!(parse(&chain(MAX_EXPRESSION_DEPTH as usize - 2)).is_ok());
        refuses(&chain(MAX_EXPRESSION_DEPTH as usize), "too_deep");
        refuses(
            &format!("{}x{}", "(".repeat(100_000), ")".repeat(100_000)),
            "too_deep",
        );
        refuses(&vec!["x"; 100_000].join(" + "), "too_deep");
    }

    #[test]
    fn an_if_in_a_branch_counts_its_depth_and_its_recursion() {
        let nested = |n: usize| format!("{}x{}", "if a { ".repeat(n), " } else { 0 }".repeat(n));
        let n = MAX_EXPRESSION_DEPTH as usize - 1;
        assert!(parse(&nested(n)).is_ok());
        refuses(&nested(n + 1), "too_deep");
        refuses(&nested(100_000), "too_deep");
    }

    #[test]
    fn the_depth_matches_the_declaration_s_check() {
        let check = |l: &Logic, levels: u32| -> bool {
            fn fits(l: &Logic, levels: u32) -> bool {
                let Some(inner) = levels.checked_sub(1) else {
                    return false;
                };
                match l {
                    Logic::Array(a) | Logic::Call { args: a, .. } => {
                        a.iter().all(|x| fits(x, inner))
                    }
                    _ => true,
                }
            }
            fits(l, levels)
        };
        // `n` arrays around a path are `n + 1` levels.
        let deepest = MAX_EXPRESSION_DEPTH as usize - 1;
        for n in [1, 2, 30, deepest - 1, deepest] {
            let t = format!("{}x{}", "[".repeat(n), "]".repeat(n));
            let l = parse(&t).expect("fits").into_logic();
            assert!(check(&l, MAX_EXPRESSION_DEPTH), "{n}");
        }
    }
}
