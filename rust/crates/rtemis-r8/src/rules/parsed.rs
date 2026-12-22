//! The IR's tree of a parsed rule text: [`logic`] converts a [`ParsedExpr`]
//! node for node, so that `ParsedExpr::at` and `Logic::at` name the same node
//! at every list of positions.
//!
//! The conversion checks each double by `Double::constant` and each path by
//! `FieldPath::new`, and refuses a node that fails at the node's place, with
//! the parser's kinds. A tree of r8's parser passes both checks, since the
//! parser applies the same predicates.
//! spec: R8/cleanup#aggregates-if-val-and--in-r8s-rule-text

use crate::ir::{Double, FieldPath, Logic};
use crate::name::is_column_name;
use crate::rules::fault::ExprPlace;
use crate::rules::parse_fault::{ParseFault, word_kind};
use rtemis_r8_parser::{ParseErrorKind, ParsedExpr, ParsedExprKind};

/// The IR's tree of `e`, standing at `place`, or the worded refusal of its
/// first node that the IR does not hold.
pub(crate) fn logic(e: &ParsedExpr, place: ExprPlace) -> Result<Logic, Box<ParseFault>> {
    let all = |items: &[ParsedExpr]| {
        (items.iter())
            .map(|x| logic(x, place))
            .collect::<Result<_, _>>()
    };
    Ok(match e.kind() {
        ParsedExprKind::Null => Logic::Null,
        ParsedExprKind::Bool(b) => Logic::Bool(*b),
        ParsedExprKind::Integer(i) => Logic::Integer(*i),
        ParsedExprKind::Double(x) => Logic::Double(
            Double::constant(*x)
                .map_err(|_| word_kind(&ParseErrorKind::DoubleNotFinite, e.span(), place))?,
        ),
        ParsedExprKind::String(s) => Logic::String(s.clone()),
        ParsedExprKind::Array(items) => Logic::Array(all(items)?),
        ParsedExprKind::Path(names) => {
            let names: Vec<&str> = names.iter().map(|(n, _)| &**n).collect();
            Logic::Path(FieldPath::new(&names).map_err(|_| {
                let bad = names.iter().find(|n| !is_column_name(n));
                let name = bad.copied().unwrap_or_default().into();
                word_kind(&ParseErrorKind::PathNameInvalid { name }, e.span(), place)
            })?)
        }
        ParsedExprKind::Call { op, args } => Logic::Call {
            op: *op,
            args: all(args)?,
        },
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::Operator;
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

    /// The texts of each form of r8's rule text: literals, paths, arrays,
    /// operators of every precedence, calls, `na_rm`, `each()`, a typed
    /// function's call, and `if`.
    const TEXTS: &[&str] = &[
        "1",
        "-2147483647",
        "1.5e-3",
        "true",
        "null",
        r#""a\n\"\u{e9}""#,
        "[]",
        "[1.0, [null], \"x\"]",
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
        "sum(x, na_rm = true)",
        "quantile(x, 0.9, na_rm = true) > 1",
        "pkg::f(p = 1, q = a)",
        "each()",
        r#"each("alpha", "beta", base_type = "double", exclude = ["a", "b"])"#,
        r#"each(starts_with = "x")"#,
        "each(names = [])",
        "and(a, b, c)",
        "!and(a, b, c) || d",
        "if a { b } else if c { d } else { e }",
        "max(if a { b } else { c }, 1)",
        "all(.x.v > 0)",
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
        for t in TEXTS
            .iter()
            .filter(|t| !t.contains("na_rm") && !t.contains("each") && !t.contains("::"))
        {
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
