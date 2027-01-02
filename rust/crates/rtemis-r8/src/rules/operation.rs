//! The expressions that a host makes of objects: [`Operation`] is an operator of the
//! host between two operands, such as Python's `col.age > 65`, and gives the tree that
//! r8's text `age > 65` has. [`FunctionCall`] is a function of r8 that the host calls on
//! them, such as `r8.mean(col.age)`, and [`host_functions`] are the functions that it calls
//! so.
//!
//! The operation is read by the parser of the text, with each operand as one value in
//! its place, so that an object and a text of one expression are equal and have one
//! hash. Two readings of a host differ from the text's: the host's `&` and `|` bind
//! tighter than a comparison, and it can give a constant where a comparison was meant.
//! Each leaves a condition as an operand of a comparison, or a constant beside `&`, which
//! [`Operation::read`] refuses.

use crate::diagnostic::Diagnostic;
use crate::diagnostic::messages::expression::{
    BranchCondition, BranchCount, ComparedCondition, ExpressionConstant, FunctionOperands,
    JoinedConstant, OperandForm, OperandInteger,
};
use crate::ir::{Logic, Operator};
use crate::problem::Syntax;
use crate::rules::fault::ExprPlace;
use crate::rules::session::SessionValue;
use crate::rules::template::{Interpolation, TextGiven};
use crate::rules::text::call_text_in;
use rtemis_r8_parser::{
    Form, foreign_function, named_arguments, operand_names, r8_function, r8_spelling,
};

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

/// The refusal of the operand `x`, named `side`, where it is no expression and no constant;
/// `call` is the operator of the function whose argument it is.
fn refused_operand(
    side: String,
    x: &SessionValue,
    call: Option<Operator>,
    s: &dyn Syntax,
) -> Option<Box<Diagnostic>> {
    let (r, item) = match x {
        SessionValue::IntegerOutOfRange => {
            let m = OperandInteger { side };
            return Some(Box::new(Diagnostic::message(&m, s)));
        }
        SessionValue::Other(r) => (r, false),
        SessionValue::OtherItem(r) => (r, true),
        _ => return None,
    };
    let m = OperandForm {
        side,
        given: r.words(s),
        item,
        missing: matches!(r.object, crate::diagnostic::Object::Null),
        call: call.is_some(),
        branch: call == Some(Operator::If),
    };
    Some(Box::new(Diagnostic::message(&m, s)))
}

/// The expression of the text whose `parts` stand around `operands`, each one value of it.
fn read_text(
    parts: &[String],
    operands: Vec<SessionValue>,
    s: &dyn Syntax,
) -> Result<Logic, Box<Diagnostic>> {
    let shown = |x: &SessionValue| match (expression_of(x), x) {
        (Some(e), _) | (_, SessionValue::Constant(e)) => call_text_in(e, s),
        _ => String::new(),
    };
    let values = (operands.into_iter())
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
            if let Some(d) = refused_operand(self.side(i), x, None, s) {
                return Err(d);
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
        read_text(&parts, self.operands, s)
    }
}

/// The names by which a host calls `in`, `if`, and `??`, which r8's text writes without a
/// name of a function, with the names of their operands. The operands of `if_else` repeat:
/// a condition and its value, any number of times, then the value of the other rows.
const FORMS: [(&str, Operator, &[&str]); 3] = [
    ("is_in", Operator::In, &["x", "values"]),
    ("if_else", Operator::If, &["condition", "yes", "no"]),
    ("fill_missing", Operator::Coalesce, &["x", "value"]),
];

/// A function of r8 that a host calls on objects.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct HostFunction {
    /// Its name.
    pub name: &'static str,
    /// The operator of the tree.
    pub op: Operator,
    /// The names of its operands; empty for a function of any number of values and for one
    /// of none.
    pub operands: &'static [&'static str],
    /// The arguments that a call gives by their names alone, and can leave out.
    pub named: &'static [&'static str],
}

impl HostFunction {
    /// The function of the name `name`; `None` for a name that is none of
    /// [`host_functions`].
    pub fn of(name: &str) -> Option<HostFunction> {
        if let Some((name, op, operands)) = FORMS.into_iter().find(|f| f.0 == name) {
            let named = &[];
            return Some(HostFunction {
                name,
                op,
                operands,
                named,
            });
        }
        use Operator as O;
        let op = r8_function(name)?;
        // The host writes the first by its operators. The next take a function of each item,
        // which r8's text writes. The host tests a value for a missing or an absent one by
        // functions of its own.
        let is_other = matches!(op, O::And | O::Or | O::Add | O::Mul)
            || matches!(op, O::All | O::Any | O::Map | O::Filter)
            || matches!(op, O::IsNa | O::IsNull);
        (!is_other).then(|| HostFunction {
            name: r8_spelling(op, Form::Function).unwrap_or_default(),
            op,
            operands: operand_names(op),
            named: named_arguments(op).map_or(&[], |n| n.0),
        })
    }

    /// The function that does the task of `name`, a method or a function of another
    /// library, such as `std` and `isin`; that of the name itself where it is one.
    pub fn for_task(name: &str) -> Option<HostFunction> {
        let name = match name {
            "isin" => "is_in",
            "fillna" | "fill_null" => "fill_missing",
            _ => name,
        };
        HostFunction::of(name).or_else(|| {
            let (op, _) = foreign_function(name)?;
            host_functions().into_iter().find(|f| f.op == op)
        })
    }
}

/// The functions of r8 that a host calls on objects: each function of r8's text but those
/// that [`HostFunction::of`] leaves to the text, and `is_in`, `if_else`, and `fill_missing`.
pub fn host_functions() -> Vec<HostFunction> {
    let of_text = Operator::ALL.iter();
    let of_text = of_text.filter_map(|op| r8_spelling(*op, Form::Function));
    (of_text.chain(FORMS.map(|f| f.0)))
        .filter_map(HostFunction::of)
        .collect()
}

/// A call of a function of r8 on the objects of a host. One argument at least is an
/// expression, except of `n()` and `row_number()`: a host that holds the values computes
/// with them itself.
#[derive(Debug, Clone)]
pub struct FunctionCall {
    /// The function.
    pub function: HostFunction,
    /// The operands, in their order.
    pub operands: Vec<SessionValue>,
    /// The arguments given by their names.
    pub named: Vec<(&'static str, SessionValue)>,
}

impl FunctionCall {
    /// The operand `i`, as a message names it.
    fn argument(&self, i: usize, s: &dyn Syntax) -> String {
        let of = s.function(&format!("R8::{}", self.function.name));
        let names = self.function.operands;
        match names.get(i) {
            Some(name) if self.operands.len() <= names.len() => {
                format!("The argument `{name}` of `{of}`")
            }
            _ => format!("Argument {} of `{of}`", i + 1),
        }
    }

    /// The expression of the call, or its refusal in the syntax `s`.
    pub fn read(self, s: &dyn Syntax) -> Result<Logic, Box<Diagnostic>> {
        use Operator as O;
        let refused =
            |m: &dyn crate::diagnostic::messages::Message| Box::new(Diagnostic::message(m, s));
        let HostFunction { name, op, .. } = self.function;
        let function = s.function(&format!("R8::{name}"));
        let has_expression = self.operands.iter().any(|x| expression_of(x).is_some());
        if !has_expression && !matches!(op, O::N | O::RowNumber | O::If) {
            let first = self.operands.first();
            return Err(refused(&FunctionOperands {
                function: function.trim_end_matches("()").to_string(),
                given: first.map(|x| match x {
                    SessionValue::Constant(l) => constant_words(l, s),
                    SessionValue::Other(r) => r.words(s),
                    SessionValue::OtherItem(_) => "a list of values".to_string(),
                    _ => "an integer".to_string(),
                }),
                name: match first {
                    Some(SessionValue::Constant(Logic::String(name))) => Some(name.to_string()),
                    _ => None,
                },
            }));
        }
        for (i, x) in self.operands.iter().enumerate() {
            if let Some(d) = refused_operand(self.argument(i, s), x, Some(op), s) {
                return Err(d);
            }
        }
        for (name, x) in &self.named {
            let side = format!("The argument `{name}` of `{function}`");
            if let Some(d) = refused_operand(side, x, Some(op), s) {
                return Err(d);
            }
        }
        let count = self.operands.len();
        if op == O::If {
            if count.is_multiple_of(2) {
                return Err(refused(&BranchCount {
                    count: count as u64,
                }));
            }
            for x in self.operands[..count - 1].iter().step_by(2) {
                match x {
                    SessionValue::Constant(Logic::Bool(given)) => {
                        return Err(refused(&ExpressionConstant {
                            argument: "condition".to_string(),
                            given: *given,
                        }));
                    }
                    SessionValue::Constant(l) => {
                        let given = constant_words(l, s);
                        return Err(refused(&BranchCondition { given }));
                    }
                    _ => {}
                }
            }
        }
        let mut parts: Vec<String> = match op {
            O::If => {
                let between = (1..count).map(|i| match i {
                    _ if i == count - 1 => " } else { ",
                    _ if i % 2 == 1 => " { ",
                    _ => " } else if ",
                });
                let between = between.map(str::to_string);
                ["if ".to_string()].into_iter().chain(between).collect()
            }
            O::In | O::Coalesce => {
                let infix = r8_spelling(op, Form::Infix).unwrap_or_default();
                vec![String::new(), format!(" {infix} ")]
            }
            _ => {
                let next = (1..count).map(|_| ", ".to_string());
                let named = self.named.iter().enumerate().map(|(i, (name, _))| {
                    let comma = if count + i > 0 { ", " } else { "" };
                    format!("{comma}{name} = ")
                });
                let mut parts = vec![format!("{name}(")];
                parts.extend(next);
                match count {
                    0 => parts[0].push(')'),
                    _ => parts.extend(named),
                }
                parts
            }
        };
        let end = match op {
            O::If => " }",
            O::In | O::Coalesce => "",
            _ => ")",
        };
        if count > 0 {
            parts.push(end.to_string());
        }
        let named = self.named.into_iter().map(|(_, x)| x);
        read_text(&parts, self.operands.into_iter().chain(named).collect(), s)
    }
}

/// The constant `l` as a message states it: its text, or the count of the items of a list.
fn constant_words(l: &Logic, s: &dyn Syntax) -> String {
    match l {
        Logic::Array(items) => match items.len() {
            1 => "a list of 1 constant".to_string(),
            n => format!("a list of {n} constants"),
        },
        l => format!("`{}`", call_text_in(l, s)),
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

    fn call(name: &str, operands: Vec<SessionValue>) -> Result<Logic, String> {
        let function = HostFunction::of(name).expect("a function");
        let named = Vec::new();
        let made = FunctionCall {
            function,
            operands,
            named,
        };
        made.read(&PythonSyntax).map_err(|d| d.headline)
    }

    /// A call of each form gives the tree of the text.
    #[test]
    fn a_call_is_the_expression_of_the_text() {
        let constant = |x: &str| SessionValue::Constant(Logic::String(x.into()));
        for (name, operands, text) in [
            ("n", vec![], "n()"),
            ("mean", vec![of("a + 1")], "mean(a + 1)"),
            ("is_in", vec![of("a + 1"), of("b")], "a + 1 in b"),
            ("fill_missing", vec![of("a > 1"), of("b")], "(a > 1) ?? b"),
            (
                "if_else",
                vec![of("a"), constant("x"), constant("y")],
                "if a { \"x\" } else { \"y\" }",
            ),
            (
                "if_else",
                vec![of("a"), constant("x"), of("b"), constant("y"), of("c")],
                "if a { \"x\" } else if b { \"y\" } else { c }",
            ),
        ] {
            let made = call(name, operands);
            let made = made.map(|e| SessionValue::Expr(Box::new(e)));
            assert_eq!(made, Ok(of(text)), "{text}");
        }
    }

    /// Every function is found by its name, one time.
    #[test]
    fn a_function_has_one_name() {
        let all = host_functions();
        for f in &all {
            assert_eq!(HostFunction::of(f.name), Some(*f));
            assert_eq!(all.iter().filter(|g| g.name == f.name).count(), 1);
        }
        for (foreign, name) in [("std", "sd"), ("isin", "is_in"), ("mean", "mean")] {
            assert_eq!(HostFunction::for_task(foreign).map(|f| f.name), Some(name));
        }
        for name in ["all", "map", "and", "is_missing", "each", "foo"] {
            assert_eq!(HostFunction::of(name), None, "{name}");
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
