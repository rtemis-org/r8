//! r8's parser of rule text: a parser by precedence (Pratt) over the tokens
//! of `rules::lex` that builds the IR's [`Logic`] directly and stops at the
//! first refusal, each refusal with its code, its place in the text, and its
//! typed [`Fault`].
//!
//! The text has one spelling of each tree: two texts of one IR differ only in
//! whitespace, in redundant parentheses, and in the digits of a number. The
//! parser builds a call at any count of arguments, and the compiler refuses a
//! wrong count. The depth of the tree is bounded as the declaration's check
//! bounds it ([`MAX_NESTING`] levels of calls and arrays, a leaf one level).
//! spec: R8/cleanup#aggregates-if-val-and--in-r8s-rule-text

use crate::ir::build::call;
use crate::ir::{Double, FieldPath, Logic, Operator};
use crate::name::is_identifier;
use crate::rules::INTEGER_MIN;
use crate::rules::fault::{Fault, Part, Phrase, Shape, if_without_else, phrase};
use crate::rules::lex::{Parse, ParseError, SourceSpan, Tok, lex, refusal, syntax};
use crate::rules::spelling::{R8_COMPARISON, R8_INFIX, R8_PREFIX};
use crate::validate::MAX_NESTING;

/// The words that r8's text reserves: a name among them is written in
/// backticks.
const RESERVED: &[&str] = &["true", "false", "null", "if", "else", "in", "val"];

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

/// A tree and its depth, in the levels of [`MAX_NESTING`].
type Built = (Logic, u32);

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
    /// [`MAX_NESTING`].
    fn node(&self, op: Operator, args: Vec<Built>, at: SourceSpan) -> Parse<Built> {
        let depth = 1 + args.iter().map(|a| a.1).max().unwrap_or(0);
        if depth > MAX_NESTING {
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
        let built = self.if_else()?;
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
        if self.recursion > 2 * MAX_NESTING {
            return Err(too_deep(self.peek().1));
        }
        let start = self.peek().1;
        let mut left = self.operand()?;
        loop {
            let (tok, at) = self.peek();
            let Some(&(_, op, prec)) = R8_INFIX.iter().find(|(s, ..)| tok.is(s)) else {
                break;
            };
            if prec < min {
                break;
            }
            self.next();
            let right = self.expr(if op == Operator::Pow { prec } else { prec + 1 })?;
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
                self.node_array(items, at)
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
            Tok::Name(n) | Tok::Ticked(n) => {
                bare_or_ticked(&n, matches!(self.toks[self.pos - 1].0, Tok::Ticked(_)), at)?;
                self.path(n, at)
            }
            other => Err(syntax(at, "an operand", other.part())),
        }
    }

    fn node_array(&self, items: Vec<Built>, at: SourceSpan) -> Parse<Built> {
        let depth = 1 + items.iter().map(|a| a.1).max().unwrap_or(0);
        if depth > MAX_NESTING {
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

    /// The items of a bracket up to `close`.
    fn list(&mut self, close: &'static str) -> Parse<Vec<Built>> {
        let mut out = Vec::new();
        while !self.peek().0.is(close) {
            out.push(self.full()?);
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
    let bare = is_identifier(name) && !RESERVED.contains(&name);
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

fn if_operand() -> Phrase {
    phrase!["an ", Part::Token("if"), " as an operand"]
}

fn too_deep(at: SourceSpan) -> Box<ParseError> {
    refusal(
        "too_deep",
        at,
        Fault::wrong(
            Shape::Form,
            "an expression",
            "nests",
            phrase![
                "at most ",
                Part::Count(MAX_NESTING as usize, "level", "levels")
            ],
        )
        .hint(phrase![
            "write a long chain of ",
            Part::Token("||"),
            " over one field as ",
            Part::Token("x in [1, 2, 3]")
        ]),
    )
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
            "`a`",
            "`.x`",
            "TRUE",
            "_a",
            "a.",
            "if a { b } else { c } + 1",
            "1 + if a { b } else { c }",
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
        refuses("if a { b }", "rule_if_without_else");
        refuses("if a { b } else if c { d }", "rule_if_without_else");
    }

    #[test]
    fn the_depth_is_the_declaration_s_bound() {
        let nested = |n: usize| format!("{}x{}", "[".repeat(n), "]".repeat(n));
        assert!(parse(&nested(MAX_NESTING as usize - 1)).is_ok());
        refuses(&nested(MAX_NESTING as usize), "too_deep");
        let chain = |n: usize| vec!["x == 1"; n].join(" || ");
        assert!(parse(&chain(MAX_NESTING as usize - 2)).is_ok());
        refuses(&chain(MAX_NESTING as usize), "too_deep");
        refuses(
            &format!("{}x{}", "(".repeat(100_000), ")".repeat(100_000)),
            "too_deep",
        );
        refuses(&vec!["x"; 100_000].join(" + "), "too_deep");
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
        for n in [1, 2, 50, 98, 99] {
            let t = format!("{}x{}", "[".repeat(n), "]".repeat(n));
            let l = parse(&t).expect("fits").into_logic();
            assert!(check(&l, MAX_NESTING), "{n}");
        }
    }
}
