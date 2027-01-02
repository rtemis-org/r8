//! The expressions that a host makes of objects: [`Operation`] is an operator of the
//! host between two operands, such as Python's `col.age > 65`, and gives the tree that
//! r8's text `age > 65` has.
//!
//! The operation is read by the parser of the text, with each operand as one value in
//! its place, so that an object and a text of one expression are equal and have one
//! hash. Two readings of a host differ from the text's: the host's `&` and `|` bind
//! tighter than a comparison, and it can give a constant where a comparison was meant.
//! Each leaves a condition as an operand of a comparison, or a constant beside `&`, which
//! [`Operation::read`] refuses.

use crate::diagnostic::Diagnostic;
use crate::diagnostic::messages::expression::{
    ComparedCondition, JoinedConstant, OperandForm, OperandInteger,
};
use crate::ir::{Logic, Operator};
use crate::problem::Syntax;
use crate::rules::fault::ExprPlace;
use crate::rules::session::SessionValue;
use crate::rules::template::{Interpolation, TextGiven};
use crate::rules::text::call_text_in;
use rtemis_r8_parser::{Form, r8_spelling};

/// An operator of a host and its operands, in the order in which they are written: one
/// for `-` and `!`, and two for the others.
#[derive(Debug, Clone)]
pub struct Operation {
    /// The operator of r8.
    pub op: Operator,
    /// The operator as the host writes it, such as `&`.
    pub symbol: &'static str,
    /// The operands.
    pub operands: Vec<SessionValue>,
}

/// Whether `e` joins conditions: `a && b`, `a || b`, or `!a`.
fn joins(e: &Logic) -> bool {
    use Operator::{And, Not, Or};
    matches!(e, Logic::Call { op, .. } if matches!(op, And | Or | Not))
}

/// The expression that `x` holds, without a constant.
fn expression_of(x: &SessionValue) -> Option<&Logic> {
    match x {
        SessionValue::Expr(e) => Some(e),
        SessionValue::Rule(r) => Some(&r.invariant),
        _ => None,
    }
}

impl Operation {
    /// The side of the operand `i`, as a message names it.
    fn side(&self, i: usize) -> String {
        let of = match (self.operands.len(), i) {
            (1, _) => "The operand",
            (_, 0) => "The left side",
            _ => "The right side",
        };
        format!("{of} of `{}`", self.symbol)
    }

    /// The expression of the operation, or its refusal in the syntax `s`.
    pub fn read(self, s: &dyn Syntax) -> Result<Logic, Box<Diagnostic>> {
        use Operator as O;
        let refused =
            |m: &dyn crate::diagnostic::messages::Message| Box::new(Diagnostic::message(m, s));
        let is_comparison = matches!(
            self.op,
            O::StrictEq | O::StrictNe | O::Lt | O::Le | O::Gt | O::Ge
        );
        for (i, x) in self.operands.iter().enumerate() {
            let found = match x {
                SessionValue::IntegerOutOfRange => {
                    let side = self.side(i);
                    return Err(refused(&OperandInteger { side }));
                }
                SessionValue::Other(r) => Some((r, false)),
                SessionValue::OtherItem(r) => Some((r, true)),
                _ => None,
            };
            if let Some((r, item)) = found {
                return Err(refused(&OperandForm {
                    side: self.side(i),
                    given: r.words(s),
                    item,
                    missing: matches!(r.object, crate::diagnostic::Object::Null),
                }));
            }
            let e = expression_of(x);
            if let (O::And | O::Or, None, SessionValue::Constant(l)) = (self.op, e, x) {
                return Err(refused(&JoinedConstant {
                    side: self.side(i),
                    given: call_text_in(l, s),
                    symbol: self.symbol.to_string(),
                }));
            }
            if let Some(e) = e.filter(|e| is_comparison && joins(e)) {
                return Err(refused(&ComparedCondition {
                    symbol: self.symbol.to_string(),
                    given: call_text_in(e, s),
                }));
            }
        }
        let infix = r8_spelling(self.op, Form::Infix).unwrap_or_default();
        let parts: Vec<String> = match (self.op, self.operands.len()) {
            (O::Not, _) => vec!["!".into(), String::new()],
            (_, 1) => vec![infix.to_string(), String::new()],
            (O::FloorDiv, _) => vec!["floor_div(".into(), ", ".into(), ")".into()],
            _ => vec![String::new(), format!(" {infix} "), String::new()],
        };
        let shown = |x: &SessionValue| match (expression_of(x), x) {
            (Some(e), _) | (_, SessionValue::Constant(e)) => call_text_in(e, s),
            _ => String::new(),
        };
        let values = (self.operands.into_iter())
            .map(|value| Interpolation {
                source: shown(&value),
                conversion: None,
                format: String::new(),
                value,
            })
            .collect();
        let text = TextGiven::template(parts.iter().map(|t| &**t).collect(), values);
        text.parse(ExprPlace::Calculation, s)
            .map_err(|e| Box::new(text.refused("expression", &e, s)))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::Double;
    use crate::problem::PythonSyntax;
    use crate::rules::parse;
    use crate::rules::session::NoSession;

    fn of(text: &str) -> SessionValue {
        let read = parse(text, ExprPlace::Calculation, &NoSession).expect("an expression");
        SessionValue::Expr(Box::new(read))
    }

    fn read(
        op: Operator,
        symbol: &'static str,
        operands: Vec<SessionValue>,
    ) -> Result<Logic, String> {
        let made = Operation {
            op,
            symbol,
            operands,
        };
        made.read(&PythonSyntax).map_err(|d| d.headline)
    }

    /// Each operator gives the tree of the text.
    #[test]
    fn an_operation_is_the_expression_of_the_text() {
        use Operator as O;
        for (op, symbol, text) in [
            (O::StrictEq, "==", "a + 1 == b"),
            (O::StrictNe, "!=", "a + 1 != b"),
            (O::Lt, "<", "a + 1 < b"),
            (O::Le, "<=", "a + 1 <= b"),
            (O::Gt, ">", "a + 1 > b"),
            (O::Ge, ">=", "a + 1 >= b"),
            (O::Add, "+", "a + 1 + b"),
            (O::Sub, "-", "a + 1 - b"),
            (O::Mul, "*", "(a + 1) * b"),
            (O::Div, "/", "(a + 1) / b"),
            (O::FloorMod, "%", "(a + 1) % b"),
            (O::FloorDiv, "//", "floor_div(a + 1, b)"),
            (O::Pow, "**", "(a + 1) ^ b"),
        ] {
            let made = read(op, symbol, vec![of("a + 1"), of("b")]);
            assert_eq!(
                made.map(|e| SessionValue::Expr(Box::new(e))),
                Ok(of(text)),
                "{text}"
            );
        }
        let (a, b) = (of("a > 1"), of("b > 2"));
        let both = read(O::And, "&", vec![a.clone(), b.clone()]).expect("joined");
        let chain = vec![SessionValue::Expr(Box::new(both)), of("c")];
        let chain = read(O::Or, "|", chain).expect("joined");
        assert_eq!(
            SessionValue::Expr(Box::new(chain)),
            of("a > 1 && b > 2 || c")
        );
        let not = read(O::Not, "~", vec![a]).expect("negated");
        assert_eq!(SessionValue::Expr(Box::new(not)), of("!(a > 1)"));
        let minus = read(O::Sub, "-", vec![of("x")]).expect("negated");
        assert_eq!(SessionValue::Expr(Box::new(minus)), of("-x"));
    }

    /// What Python reads of a comparison without its parentheses is refused.
    #[test]
    fn a_forgotten_parenthesis_is_refused() {
        use Operator as O;
        let one = || SessionValue::Constant(Logic::Integer(1));
        // col.x > 1 & (col.y == "b")
        assert_eq!(
            read(O::And, "&", vec![one(), of("y == \"b\"")]),
            Err("The left side of `&` must be a condition on columns, not `1`.".to_string())
        );
        for (op, symbol) in [(O::StrictEq, "=="), (O::Gt, ">")] {
            for joined in ["b && c", "b || c", "!b"] {
                let said = format!(
                    "The sides of `{symbol}` must be values, not the joined condition `{joined}`."
                );
                assert_eq!(
                    read(op, symbol, vec![of("a"), of(joined)]),
                    Err(said.clone())
                );
                assert_eq!(read(op, symbol, vec![of(joined), of("a")]), Err(said));
            }
        }
    }

    #[test]
    fn a_constant_keeps_its_kind() {
        let whole = SessionValue::Constant(Logic::Integer(10));
        let double = SessionValue::Constant(Logic::Double(Double::value(10.0)));
        let of_kind = |x| read(Operator::Gt, ">", vec![of("a"), x]).expect("compared");
        assert_ne!(of_kind(whole), of_kind(double));
    }
}
