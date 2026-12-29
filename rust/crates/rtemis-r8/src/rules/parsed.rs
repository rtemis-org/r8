//! The IR's tree of a parsed rule text: [`from_parsed`] converts a [`ParsedExpr`]
//! node for node, so that `ParsedExpr::at` and `Logic::at` name the same node
//! at every list of positions, and puts the value of each `@name` in its
//! place. [`logic`] converts a tree that a message shows, where `@name` stays
//! as written.
//!
//! The conversion checks each double by `Double::constant` and each path by
//! `FieldPath::new`, and refuses a node that fails at the node's place, with
//! the parser's kinds. A tree of r8's parser passes both checks, since the
//! parser applies the same predicates.

use crate::ir::closure::{ELEMENT, takes_closure};
use crate::ir::{Double, Element, FieldPath, Logic, Operator, Spelling};
use crate::name::is_column_name;
use crate::rules::closures::{Closures, of_function};
use crate::rules::compile::{element_misplaced, operand_counts};
use crate::rules::fault::{ExprPlace, Fault, Part, Shape, code, phrase};
use crate::rules::parse_fault::{ParseFault, skip_missing_fault, word_kind};
use crate::rules::read::{ClosureFault, ReadFault};
use crate::rules::session::{self, SessionValues};
use crate::rules::text::text;
use rtemis_r8_parser::{
    MAX_EXPRESSION_DEPTH, ParseErrorKind, ParsedExpr, ParsedExprKind, SourceSpan, r8_function,
};

/// The IR's tree of `e`, an expression that `rtemis_r8_parser` has read,
/// standing at `place`, with each `@name` replaced by its value in `values`,
/// or the worded refusal of its first node that the IR does not hold. A host
/// whose text holds more than an expression, such as a statement, parses the
/// text once and converts its expressions here; [`crate::rules::parse`] reads
/// the text of one expression.
pub fn from_parsed(
    e: &ParsedExpr,
    place: ExprPlace,
    values: &dyn SessionValues,
) -> Result<Logic, Box<ParseFault>> {
    convert(e, place, Some(values), MAX_EXPRESSION_DEPTH)
}

/// `(operation, array, function, place, values) -> call`: the call of `op`, `map()` or
/// `filter()`, on `of` with the function that `f` writes: `|v| v > 1`, an expression of
/// `.x`, or the name of a function, `sqrt`. A host whose text gives the array apart from the
/// call, as before `|>`, reads the function here; [`from_parsed`] reads the whole call.
pub fn call_with_function(
    op: Operator,
    of: Logic,
    f: &ParsedExpr,
    place: ExprPlace,
    values: &dyn SessionValues,
) -> Result<Logic, Box<ParseFault>> {
    let mut reader = Reader {
        place,
        values: Some(values),
        closures: Closures::default(),
    };
    let args = reader.with_function(op, of, f, MAX_EXPRESSION_DEPTH)?;
    Ok(crate::ir::build::call(op, args.into_vec()))
}

/// The tree of `e` as a message shows it: [`from_parsed`]'s, with `@name` as written.
pub(crate) fn logic(e: &ParsedExpr, place: ExprPlace) -> Result<Logic, Box<ParseFault>> {
    convert(e, place, None, MAX_EXPRESSION_DEPTH)
}

/// The tree of `e`, which nests at most `levels` levels; `values` is `None`
/// for a tree that a message shows.
fn convert(
    e: &ParsedExpr,
    place: ExprPlace,
    values: Option<&dyn SessionValues>,
    levels: u32,
) -> Result<Logic, Box<ParseFault>> {
    let closures = Closures::default();
    let mut reader = Reader {
        place,
        values,
        closures,
    };
    reader.expr(e, levels)
}

/// `(expression, place) -> text`: the element `x[i]`, or an operand of one, in r8's text.
fn item_text(e: &ParsedExpr, place: ExprPlace) -> Result<String, Box<ParseFault>> {
    Ok(match e.kind() {
        ParsedExprKind::Item { of, index } => {
            format!("{}[{}]", item_text(of, place)?, item_text(index, place)?)
        }
        _ => text(&logic(e, place)?),
    })
}

/// `expression -> name`: the name by which a calculation over arrays reads the value of the
/// element `e`, `labs[crp]` ([`crate::table::owned::ArrayValue::calculate()`]).
pub fn item_name(e: &ParsedExpr) -> Result<String, Box<ParseFault>> {
    let path = FieldPath::item(&item_text(e, ExprPlace::Arrays)?);
    Ok(path.names().join("."))
}

/// The fault of the element `written` where an expression reads the rows of a table or the
/// fields of a value.
fn item_misplaced(written: &str, place: ExprPlace) -> Fault {
    let written = written.trim_start_matches('@');
    let before = match place {
        ExprPlace::Rule => "under a name first, since a rule reads only columns and saved values",
        _ => "under a name first, since the call of a table reads only columns and saved values",
    };
    let fault = Fault::required(Shape::Form, code(written), "must be saved", before);
    fault.hint(phrase![
        "write ",
        code(&format!("value = {written}")),
        " on the line before, and ",
        Part::Token("@value"),
        " here"
    ])
}

/// What the conversion of a node reads beside the node.
struct Reader<'a> {
    place: ExprPlace,
    values: Option<&'a dyn SessionValues>,
    closures: Closures,
}

impl Reader<'_> {
    fn expr(&mut self, e: &ParsedExpr, levels: u32) -> Result<Logic, Box<ParseFault>> {
        let place = self.place;
        Ok(match e.kind() {
            ParsedExprKind::Missing => Logic::Null,
            ParsedExprKind::Bool(b) => Logic::Bool(*b),
            ParsedExprKind::Integer(i) => Logic::Integer(*i),
            ParsedExprKind::Double(x) => Logic::Double(
                Double::constant(*x)
                    .map_err(|_| word_kind(&ParseErrorKind::DoubleNotFinite, e.span(), place))?,
            ),
            ParsedExprKind::String(s) => Logic::String(s.clone()),
            ParsedExprKind::Array(items) => {
                let items = self.all(items, levels)?;
                match self.values {
                    // A message shows the items as they are written.
                    None => Logic::Array(items),
                    Some(_) => Logic::array(items),
                }
            }
            ParsedExprKind::Path(names) => {
                let names: Vec<&str> = names.iter().map(|(n, _)| &**n).collect();
                FieldPath::new(&names).map(Logic::Path).map_err(|_| {
                    let bad = names.iter().find(|n| !is_column_name(n));
                    let name = bad.copied().unwrap_or_default().into();
                    word_kind(&ParseErrorKind::PathNameInvalid { name }, e.span(), place)
                })?
            }
            ParsedExprKind::SessionValue(names) => {
                let names: Vec<&str> = names.iter().map(|(n, _)| &**n).collect();
                match self.values {
                    None => Logic::Path(FieldPath::session(names.into_iter())),
                    Some(values) => session::enter(&names, e.span(), values, levels)?,
                }
            }
            // The host computes the element, and the calculation reads it by its text.
            ParsedExprKind::Item { .. } if self.values.is_none() || place == ExprPlace::Arrays => {
                Logic::Path(FieldPath::item(&item_text(e, place)?))
            }
            ParsedExprKind::Item { .. } => {
                let fault = item_misplaced(&item_text(e, place)?, place);
                return Err(Box::new(ParseFault {
                    code: "rule_syntax",
                    at: e.span(),
                    fault: Box::new(fault),
                }));
            }
            ParsedExprKind::Element(names) => {
                let names: Vec<&str> = names.iter().map(|(n, _)| &**n).collect();
                self.element(&names, e.span())?
            }
            ParsedExprKind::Closure { parameter, body } => {
                if self.values.is_some() {
                    return Err(closure_fault(ClosureFault::Misplaced(place), e.span()));
                }
                self.closures.enter(Some(&parameter.0));
                let body = self.expr(body, levels.saturating_sub(1))?;
                Logic::Closure(Box::new(self.closures.leave_unchecked(body)))
            }
            // The operand of an aggregate, which `aggregate()` reads with its call.
            ParsedExprKind::SkipMissing(items) => {
                crate::ir::build::call(Operator::NaRm, self.all(items, levels)?.into_vec())
            }
            ParsedExprKind::Call { op, args } => {
                if let [one] = &**args
                    && let ParsedExprKind::SkipMissing(items) = one.kind()
                {
                    return self.aggregate(*op, items, levels);
                }
                let args = match (op, &**args) {
                    (op, [of, condition]) if takes_closure(*op, 1) => {
                        self.quantified(*op, of, condition, levels)?
                    }
                    // One operand has no condition, which the compiler refuses.
                    (op, [_]) if takes_closure(*op, 1) => {
                        self.closures.enter(None);
                        let args = self.all(args, levels)?;
                        self.closures.leave_unchecked(Logic::Null);
                        args
                    }
                    (Operator::Each, args) if self.values.is_some() => {
                        session::each_arguments(args, self.all(args, levels)?)?
                    }
                    (_, args) => self.all(args, levels)?,
                };
                crate::ir::build::call(*op, args.into_vec())
            }
        })
    }

    /// The aggregate `op` over `items`, its operands and then the name that gives its
    /// `skip_missing`: the call with `skip_missing = true` or the call without it, by the
    /// value of the name. The name of a value has the mark `@` where the names without it
    /// are columns.
    fn aggregate(
        &mut self,
        op: Operator,
        items: &[ParsedExpr],
        levels: u32,
    ) -> Result<Logic, Box<ParseFault>> {
        let Some((flag, operands)) = items.split_last() else {
            return Ok(crate::ir::build::call(op, Vec::new()));
        };
        let operands = self.all(operands, levels.saturating_sub(1))?.into_vec();
        let (ParsedExprKind::SessionValue(names) | ParsedExprKind::Path(names)) = flag.kind()
        else {
            unreachable!("the parser gives a name");
        };
        let names: Vec<&str> = names.iter().map(|(n, _)| &**n).collect();
        let is_marked = matches!(flag.kind(), ParsedExprKind::SessionValue(_));
        let flag = match self.values {
            Some(values) if is_marked || self.place == ExprPlace::Arrays => {
                session::skips_missing(op, &names, flag.span(), values)?
            }
            Some(values) => {
                let found = phrase!["the name ", Part::Name(names.join("."))];
                let mut fault = skip_missing_fault(op, found);
                if values.value(&names).is_some() {
                    let flag = Logic::Path(FieldPath::session(names.iter().copied()));
                    let written = crate::ir::build::call_skipping(op, operands, flag);
                    fault = fault.hint(phrase!["write ", Part::Expr(Box::new(written))]);
                }
                return Err(Box::new(ParseFault {
                    code: "rule_na_rm",
                    at: flag.span(),
                    fault: Box::new(fault),
                }));
            }
            // A message shows the name as it is written.
            None => self.expr(flag, levels)?,
        };
        Ok(crate::ir::build::call_skipping(op, operands, flag))
    }

    /// The operands `items` of a node of `levels` levels.
    fn all(&mut self, items: &[ParsedExpr], levels: u32) -> Result<Box<[Logic]>, Box<ParseFault>> {
        let levels = levels.saturating_sub(1);
        items.iter().map(|x| self.expr(x, levels)).collect()
    }

    /// The element that `names` name, at `at`.
    fn element(&self, names: &[&str], at: SourceSpan) -> Result<Logic, Box<ParseFault>> {
        let found = match names {
            [ELEMENT, members @ ..] => self.closures.unnamed(members),
            names => self.closures.named(names),
        };
        match (found, self.values) {
            (Ok(Some(x)), _) => Ok(x),
            (Err(fault), _) => Err(refused(fault, at)),
            // A message shows a part of a condition without the call around it.
            (Ok(None), None) => {
                let (first, members) = names.split_first().unwrap_or((&ELEMENT, &[]));
                Element::new(0, members, Spelling::of(first))
                    .map(|x| Logic::Element(Box::new(x)))
                    .map_err(|fault| refused(fault, at))
            }
            (Ok(None), Some(_)) => Err(Box::new(ParseFault {
                code: "rule_element",
                at,
                fault: Box::new(element_misplaced(self.place)),
            })),
        }
    }

    /// The operands of `op`, a call that takes a function, over the array `of`.
    fn quantified(
        &mut self,
        op: Operator,
        of: &ParsedExpr,
        condition: &ParsedExpr,
        levels: u32,
    ) -> Result<Box<[Logic]>, Box<ParseFault>> {
        let of = self.expr(of, levels.saturating_sub(1))?;
        self.with_function(op, of, condition, levels)
    }

    /// The operands of `op` over `of` with the function `condition`.
    fn with_function(
        &mut self,
        op: Operator,
        of: Logic,
        condition: &ParsedExpr,
        levels: u32,
    ) -> Result<Box<[Logic]>, Box<ParseFault>> {
        let levels = levels.saturating_sub(1);
        // The bare name of a function is the function.
        if let Some(function) = bare_function(condition) {
            return Ok(Box::new([of, of_function(function)]));
        }
        let (parameter, body) = match condition.kind() {
            ParsedExprKind::Closure { parameter, body } => (Some(&*parameter.0), &**body),
            _ => (None, condition),
        };
        self.closures.enter(parameter);
        // The closure is a level of its own.
        let body = self.expr(body, levels.saturating_sub(1))?;
        let closure = match self.values {
            None => Logic::Closure(Box::new(self.closures.leave_unchecked(body))),
            Some(_) => (self.closures.leave(op, &of, body))
                .map_err(|fault| closure_fault(fault, condition.span()))?,
        };
        Ok(Box::new([of, closure]))
    }
}

/// The function that `condition`, the function of `all()`, `any()`, `map()`, or `filter()`, names without a
/// call, as `is_missing` in `any(x, is_missing)`.
pub fn bare_function(condition: &ParsedExpr) -> Option<Operator> {
    let ParsedExprKind::Path(names) = condition.kind() else {
        return None;
    };
    let [(name, _)] = &**names else { return None };
    let takes_one = |op: &Operator| operand_counts(*op).is_none_or(|n| n.contains(&1));
    r8_function(name).filter(takes_one)
}

/// The refusal `fault` of the closure at `at`.
fn closure_fault(fault: ClosureFault, at: SourceSpan) -> Box<ParseFault> {
    refused(ReadFault::Closure(fault), at)
}

/// The refusal `fault` of the node at `at`.
fn refused(fault: ReadFault, at: SourceSpan) -> Box<ParseFault> {
    Box::new(ParseFault {
        code: fault.code(),
        at,
        fault: Box::new(Fault::Read(fault)),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::build::call;
    use rtemis_r8_parser::parse;

    /// Every list of positions into `l`: each node's, and one past the last
    /// operand of each call.
    fn positions(l: &Logic, at: &mut Vec<usize>, out: &mut Vec<Vec<usize>>) {
        out.push(at.clone());
        if let Logic::Call { args, .. } = l {
            for (i, a) in args.iter().enumerate() {
                at.push(i);
                positions(a, at, out);
                at.pop();
            }
            at.push(args.len());
            out.push(at.clone());
            at.pop();
        }
    }

    /// Asserts that the tree of `text` mirrors its IR at every position, and
    /// that every node's place lies within the text.
    fn mirrors(text: &str) {
        let e = parse(text).expect(text);
        let l = logic(&e, ExprPlace::Rule).expect(text);
        let mut all = Vec::new();
        positions(&l, &mut Vec::new(), &mut all);
        for p in all {
            let node = e.at(&p);
            assert_eq!(
                node.map(|n| logic(n, ExprPlace::Rule).expect(text))
                    .as_ref(),
                l.at(&p),
                "{text} at {p:?}"
            );
            if let Some(n) = node {
                let s = n.span();
                assert!(
                    s.start < s.end && s.end as usize <= text.len(),
                    "{text} at {p:?}"
                );
            }
        }
    }

    /// An expression read on its own gives the tree that its text gives.
    #[test]
    fn a_parsed_expression_reads_as_its_text() {
        use crate::rules::session::NoSession;
        for t in TEXTS {
            let read = from_parsed(&parse(t).expect(t), ExprPlace::Rule, &NoSession);
            assert_eq!(
                read,
                crate::rules::parse(t, ExprPlace::Rule, &NoSession),
                "{t}"
            );
        }
        let unset = parse("crp > @cutoff").expect("a text");
        let e = from_parsed(&unset, ExprPlace::Rule, &NoSession).expect_err("no value");
        assert_eq!(e.at.start, 6);
    }

    /// The texts of each form of r8's rule text: literals, paths, arrays,
    /// operators of every precedence, calls, `skip_missing`, `each()`, a typed
    /// function's call, and `if`.
    const TEXTS: &[&str] = &[
        "1",
        "-2147483647",
        "1.5e-3",
        "true",
        "missing",
        r#""a\n\"\u{e9}""#,
        "[]",
        "[1.0, [missing], \"x\"]",
        "a.b",
        ".x.b",
        "`Sepal.Length` > 5.0",
        "-(1)",
        "--1",
        "-1^2",
        "a^-1^2",
        "a - -1",
        "!a ^ 2",
        "a + b * c - d / e",
        "a % b",
        "a in [1, 2]",
        "a || b && c",
        "(a < b) == c",
        "floor_div(a, 2)",
        "n()",
        "sum(x, skip_missing = true)",
        "cor(x, y)",
        "cor(x, y, coefficient = \"pearson\", skip_missing = true)",
        "cor(x, y, skip_missing = true, coefficient = \"spearman\")",
        "quantile(x, 0.9, skip_missing = true) > 1",
        "pkg::f(p = 1, q = a)",
        "each()",
        r#"each("alpha", "beta", base_type = ["double"], exclude = ["a", "b"])"#,
        r#"each(starts_with = ["x"])"#,
        "each(names = [])",
        "and(a, b, c)",
        "!and(a, b, c) || d",
        "if a { b } else if c { d } else { e }",
        "max(if a { b } else { c }, 1)",
        "all(.x.v > 0)",
        "all(v, .x.w > a)",
        "all(v, |x| x.w > a) || any(v, |`a b`| `a b`)",
    ];

    /// The tree mirrors the IR at every position of each form of the text.
    #[test]
    fn the_tree_mirrors_the_ir_at_every_position() {
        for t in TEXTS {
            mirrors(t);
        }
    }

    /// The tree mirrors the IR for the text that r8's writer gives of each
    /// operator over two operands and over one, where r8's parser reads it.
    #[test]
    fn the_tree_mirrors_the_ir_of_each_written_operator() {
        let v = |s: &str| Logic::Path(FieldPath::new(&[s]).expect("a name"));
        let mut read = 0;
        for &op in Operator::ALL {
            for args in [vec![v("a"), v("b")], vec![v("a")]] {
                let written = crate::rules::text::text(&call(op, args));
                if parse(&written).is_ok() {
                    mirrors(&written);
                    read += 1;
                }
            }
        }
        assert!(read > 40, "{read}");
    }

    /// Where a node is written in the text, the text at its place reads
    /// back to the node.
    #[test]
    fn a_written_node_s_place_reads_back_to_the_node() {
        for t in TEXTS.iter().filter(|t| {
            !t.contains("|x|")
                && !t.contains("skip_missing")
                && !t.contains("each")
                && !t.contains("::")
        }) {
            let e = parse(t).expect(t);
            let l = logic(&e, ExprPlace::Rule).expect(t);
            let mut all = Vec::new();
            positions(&l, &mut Vec::new(), &mut all);
            for p in all {
                let Some(n) = e.at(&p) else { continue };
                let s = n.span();
                let piece = &t[s.start as usize..s.end as usize];
                let back = parse(piece).map(|b| logic(&b, ExprPlace::Rule).expect(piece));
                assert_eq!(
                    back.as_ref().ok(),
                    Some(&logic(n, ExprPlace::Rule).expect(t)),
                    "{t}: {piece}"
                );
            }
        }
    }
}
