//! The text of an expression of the rule dialect, in the syntax that rules
//! are written in: `lo <= hi`, `length(x) == length(y)`, `kernel$gamma <= 10`.
//!
//! [`text`] writes operators infix with R's precedence and parentheses where
//! the precedence needs them, binary operators between spaces, functions by
//! the names that rules call them, fields with `$`, and constants as literals;
//! an expression without such a form, such as an operator that the dialect
//! does not define, is its JSON text. A name of a field or a column that is not
//! an identifier ([`crate::name::is_identifier`]) is written in backticks, with
//! a backslash before each backtick and backslash inside it, as R reads it:
//! `` `Sepal.Length` ``, `` `Age (years)` ``. A double is its shortest exact
//! text, an integer literal the host's ([`Syntax::integer`]): `1L` in R, which
//! R reads back as an integer, and `1` in the host-neutral syntax; a vector of
//! constants is `c(...)`.
//!
//! Every host writes the text of a rule and of a computed expression with this
//! writer and its own syntax ([`text_in`]), so that one rule has one text in
//! every print and message of a host; a document holds the host-neutral text
//! ([`text`]). spec: R8/raven#summaries

use crate::ir::{Logic, Number, Operator};
use crate::problem::{Neutral, Syntax};

/// The text of `e` in the host-neutral syntax.
pub fn text(e: &Logic) -> String {
    text_in(e, &Neutral)
}

/// The text of `e` in the syntax `s`.
pub fn text_in(e: &Logic, s: &dyn Syntax) -> String {
    Writer { s }.write(e)
}

/// The writer of the text of an expression in a host's syntax.
struct Writer<'s> {
    s: &'s dyn Syntax,
}

/// The binding strength of an infix or prefix operator, after R's
/// `?Syntax`: a larger value binds more tightly.
fn precedence(op: Operator, unary: bool) -> Option<u8> {
    Some(match op {
        Operator::Pow => 9,
        Operator::Sub if unary => 8,
        Operator::In => 7,
        Operator::FloorMod | Operator::FloorDiv => 7,
        Operator::Mul | Operator::Div => 6,
        Operator::Add | Operator::Sub => 5,
        Operator::StrictEq
        | Operator::StrictNe
        | Operator::Lt
        | Operator::Le
        | Operator::Gt
        | Operator::Ge => 4,
        Operator::Not => 3,
        Operator::And => 2,
        Operator::Or => 1,
        _ => return None,
    })
}

/// The infix spelling of a binary operator.
fn infix(op: Operator) -> Option<&'static str> {
    Some(match op {
        Operator::StrictEq => "==",
        Operator::StrictNe => "!=",
        Operator::Lt => "<",
        Operator::Le => "<=",
        Operator::Gt => ">",
        Operator::Ge => ">=",
        Operator::Add => "+",
        Operator::Sub => "-",
        Operator::Mul => "*",
        Operator::Div => "/",
        Operator::FloorMod => "%%",
        Operator::FloorDiv => "%/%",
        Operator::And => "&&",
        Operator::Or => "||",
        Operator::In => "%in%",
        Operator::Pow => "^",
        _ => return None,
    })
}

/// The name that a rule calls a function of the dialect by.
pub(crate) fn function(op: Operator) -> Option<&'static str> {
    Some(match op {
        Operator::Cat => "paste0",
        Operator::IsNull => "is.null",
        Operator::IsNa => "is.na",
        Operator::IsVariant => "is_variant",
        Operator::Length => "length",
        Operator::Nrow => "nrow",
        Operator::Ncol => "ncol",
        Operator::Dim => "dim",
        Operator::Levels => "levels",
        Operator::Floor => "floor",
        Operator::Ceiling => "ceiling",
        Operator::Round => "round",
        Operator::Min => "min",
        Operator::Max => "max",
        Operator::Abs => "abs",
        Operator::Sqrt => "sqrt",
        Operator::Log => "log",
        Operator::Exp => "exp",
        Operator::Sum => "sum",
        Operator::Mean => "mean",
        Operator::Pmin => "pmin",
        Operator::Pmax => "pmax",
        Operator::Nchar => "nchar",
        Operator::All => "all",
        Operator::Any => "any",
        Operator::Subset => "subset",
        Operator::InBounds => "in_bounds",
        Operator::Disjoint => "disjoint",
        Operator::NonIncreasing => "non_increasing",
        Operator::NonDecreasing => "non_decreasing",
        Operator::N => "n",
        Operator::Count => "count",
        Operator::Median => "median",
        Operator::Sd => "sd",
        Operator::Variance => "var",
        Operator::Quantile => "quantile",
        Operator::NUnique => "n_unique",
        Operator::NaCount => "na_count",
        Operator::First => "first",
        Operator::Last => "last",
        Operator::Log10 => "log10",
        Operator::Log2 => "log2",
        Operator::Log1p => "log1p",
        Operator::Sign => "sign",
        Operator::Trunc => "trunc",
        Operator::IsFinite => "is.finite",
        Operator::Coalesce => "coalesce",
        Operator::AsInteger => "as_integer",
        Operator::AsDouble => "as_double",
        _ => return None,
    })
}

/// Whether `e` is `na_rm` of one or more operands.
fn is_na_rm(e: &Logic) -> bool {
    matches!(e, Logic::Call { op: Operator::NaRm, args, .. } if !args.is_empty())
}

/// A name of a field or a column: as it is where it is an identifier, and in
/// backticks otherwise, each backtick and backslash inside them after a
/// backslash.
fn name(s: &str) -> String {
    if crate::name::is_identifier(s) {
        return s.to_string();
    }
    let mut out = String::with_capacity(s.len() + 2);
    out.push('`');
    for c in s.chars() {
        if c == '`' || c == '\\' {
            out.push('\\');
        }
        out.push(c);
    }
    out.push('`');
    out
}

/// A field path as `a$b`, `.x` the element of an enclosing `all()` or
/// `any()`.
fn path(p: &str) -> String {
    let (head, rest) = match p.strip_prefix(".x") {
        Some(r) if r.is_empty() || r.starts_with('.') => (".x", r.strip_prefix('.').unwrap_or(r)),
        _ => ("", p),
    };
    let mut parts: Vec<String> = Vec::new();
    if !head.is_empty() {
        parts.push(head.to_string());
    }
    parts.extend(rest.split('.').filter(|s| !s.is_empty()).map(name));
    parts.join("$")
}

/// The text of a double, its shortest exact form.
fn double(x: f64) -> String {
    serde_json::Number::from_f64(x)
        .map(|n| crate::canonical::canonical_text(&serde_json::Value::Number(n)))
        .unwrap_or_else(|| x.to_string())
}

fn string(s: &str) -> String {
    serde_json::to_string(s).unwrap_or_default()
}

/// The JSON text of an expression that has no form in the syntax of rules.
fn json(e: &Logic) -> String {
    serde_json::to_string(e).unwrap_or_default()
}

impl Writer<'_> {
    /// The text of `e` as the operand of an operator of precedence `outer`, in
    /// parentheses when it binds less tightly, or as tightly on the side that
    /// the operator does not group from (`right`).
    fn operand(&self, e: &Logic, outer: u8, right: bool) -> String {
        let inner = match e {
            Logic::Call { op, args, .. } => precedence(*op, args.len() == 1),
            _ => None,
        };
        let t = self.write(e);
        match inner {
            Some(p) if p < outer || (right && p == outer) => format!("({t})"),
            _ => t,
        }
    }

    /// The text of a number: an integer literal in the host's syntax, a
    /// double in its shortest exact form.
    fn number(&self, n: &Number) -> String {
        match n {
            Number::I64(i) => self.s.integer(&i.to_string()),
            Number::U64(u) => self.s.integer(&u.to_string()),
            Number::F64(x) => double(*x),
        }
    }

    fn write(&self, e: &Logic) -> String {
        match e {
            Logic::Null => "NA".to_string(),
            Logic::Bool(true) => "TRUE".to_string(),
            Logic::Bool(false) => "FALSE".to_string(),
            Logic::Number(n) => self.number(n),
            Logic::String(s) => string(s),
            Logic::Array(items) => {
                let parts: Vec<String> = items.iter().map(|x| self.write(x)).collect();
                format!("c({})", parts.join(", "))
            }
            Logic::Var(p) => path(p),
            Logic::Other(_) => json(e),
            Logic::Call { op, args, .. } => {
                let args = &**args;
                match (op, args.len()) {
                    (Operator::Var, 1) => match &args[0] {
                        Logic::String(p) => path(p),
                        _ => json(e),
                    },
                    // `.x` first is the element of an enclosing `all()` or `any()`.
                    (Operator::Path, _) => {
                        let parts: Option<Vec<String>> = args
                            .iter()
                            .enumerate()
                            .map(|(i, a)| {
                                a.as_str().map(|s| {
                                    if i == 0 && s == ".x" {
                                        s.to_string()
                                    } else {
                                        name(s)
                                    }
                                })
                            })
                            .collect();
                        parts.map_or_else(|| json(e), |p| p.join("$"))
                    }
                    (Operator::Not, 1) => format!("!{}", self.operand(&args[0], 3, false)),
                    // `^` groups from the right: `a^b^c` is `a^(b^c)`.
                    (Operator::Pow, 2) => {
                        // R reads `-2^2` as `-(2^2)`.
                        let base = match &args[0] {
                            Logic::Number(n) if self.number(n).starts_with('-') => {
                                format!("({})", self.number(n))
                            }
                            x => self.operand(x, 10, false),
                        };
                        format!("{base}^{}", self.operand(&args[1], 9, false))
                    }
                    // An aggregate of the cells that are not missing.
                    (op, 1) if function(*op).is_some() && is_na_rm(&args[0]) => {
                        let Logic::Call { args: inner, .. } = &args[0] else {
                            unreachable!()
                        };
                        let operands: Vec<String> = inner.iter().map(|x| self.write(x)).collect();
                        format!(
                            "{}({}, na.rm = TRUE)",
                            function(*op).unwrap_or_default(),
                            operands.join(", ")
                        )
                    }
                    (Operator::Sub, 1) => format!("-{}", self.operand(&args[0], 8, false)),
                    // A typed function: its qualified name, then its arguments by
                    // name.
                    (Operator::Call, n) if n % 2 == 1 => {
                        let Some(name) = args[0].as_str() else {
                            return json(e);
                        };
                        let mut parts = Vec::with_capacity(n / 2);
                        for pair in args[1..].chunks(2) {
                            let Some(p) = pair[0].as_str() else {
                                return json(e);
                            };
                            parts.push(format!("{p} = {}", self.write(&pair[1])));
                        }
                        format!("{name}({})", parts.join(", "))
                    }
                    // A selection of columns: the names given, then each other
                    // argument by its name, one string as itself.
                    (Operator::Each, n) if n % 2 == 0 => {
                        let mut parts = Vec::with_capacity(n / 2);
                        for pair in args.chunks(2) {
                            let (Some(key), Logic::Array(values)) = (pair[0].as_str(), &pair[1])
                            else {
                                return json(e);
                            };
                            if key == "names" {
                                parts.extend(values.iter().map(|x| self.write(x)));
                            } else if let [one] = &**values {
                                parts.push(format!("{key} = {}", self.write(one)));
                            } else {
                                parts.push(format!("{key} = {}", self.write(&pair[1])));
                            }
                        }
                        format!("each({})", parts.join(", "))
                    }
                    (Operator::If, 2 | 3) => {
                        let mut t =
                            format!("if ({}) {}", self.write(&args[0]), self.write(&args[1]));
                        if let Some(no) = args.get(2) {
                            t.push_str(&format!(" else {}", self.write(no)));
                        }
                        t
                    }
                    (op, 2) if infix(*op).is_some() => {
                        let p = precedence(*op, false).unwrap_or(0);
                        format!(
                            "{} {} {}",
                            self.operand(&args[0], p, false),
                            infix(*op).unwrap_or_default(),
                            self.operand(&args[1], p, true)
                        )
                    }
                    (op, _) => match function(*op) {
                        Some(name) => {
                            let parts: Vec<String> = args.iter().map(|x| self.write(x)).collect();
                            format!("{name}({})", parts.join(", "))
                        }
                        None => json(e),
                    },
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::text;
    use crate::ir::Logic;

    fn t(j: serde_json::Value) -> String {
        let e: Logic = serde_json::from_value(j).unwrap();
        text(&e)
    }

    #[test]
    fn writes_the_syntax_of_rules() {
        use serde_json::json;
        assert_eq!(t(json!({"<=": [{"var": "lo"}, {"var": "hi"}]})), "lo <= hi");
        assert_eq!(
            t(json!({"===": [{"length": {"var": "a"}}, {"length": {"var": "b"}}]})),
            "length(a) == length(b)"
        );
        assert_eq!(
            t(json!({"*": [{"+": [{"var": "a"}, 1]}, 2]})),
            "(a + 1) * 2"
        );
        assert_eq!(
            t(json!({"-": [{"var": "a"}, {"-": [{"var": "b"}, 1]}]})),
            "a - (b - 1)"
        );
        assert_eq!(t(json!({"!": {"is_null": {"var": "x"}}})), "!is.null(x)");
        assert_eq!(
            t(json!({"in": [{"var": "k"}, ["a", "b"]]})),
            "k %in% c(\"a\", \"b\")"
        );
        assert_eq!(
            t(json!({"<=": [{"var": "kernel.gamma"}, 10]})),
            "kernel$gamma <= 10"
        );
        assert_eq!(
            t(json!({"all": [{"var": "v"}, {">": [{"var": ".x"}, 0.5]}]})),
            "all(v, .x > 0.5)"
        );
        assert_eq!(
            t(json!({"or": [{"and": [{"var": "a"}, {"var": "b"}]}, {"var": "c"}]})),
            "a && b || c"
        );
        assert_eq!(
            t(json!({"and": [{"or": [{"var": "a"}, {"var": "b"}]}, {"var": "c"}]})),
            "(a || b) && c"
        );
        assert_eq!(t(json!({"if": [{"var": "a"}, 1, 2]})), "if (a) 1 else 2");
        assert_eq!(
            t(json!({"/": [{"var": "w"}, {"^": [{"var": "h"}, 2]}]})),
            "w / h^2"
        );
        assert_eq!(t(json!({"^": [{"^": [{"var": "a"}, 2]}, 3]})), "(a^2)^3");
        assert_eq!(t(json!({"^": [{"-": {"var": "a"}}, 2]})), "(-a)^2");
        assert_eq!(t(json!({"^": [-2, 2]})), "(-2)^2");
        assert_eq!(
            t(json!({"mean": {"na_rm": {"var": "sbp"}}})),
            "mean(sbp, na.rm = TRUE)"
        );
        assert_eq!(t(json!({"n": []})), "n()");
        assert_eq!(
            t(json!({"count": {">": [{"var": "x"}, 0]}})),
            "count(x > 0)"
        );
        assert_eq!(
            t(json!({"if": [{"===": [{"var": "d"}, 0]}, null, {"var": "d"}]})),
            "if (d == 0) NA else d"
        );
        assert_eq!(
            t(json!({"call": ["pkg::trimmed_mean", "x", {"each": []}, "trim", 0.2]})),
            "pkg::trimmed_mean(x = each(), trim = 0.2)"
        );
    }

    #[test]
    fn quotes_a_name_that_is_not_an_identifier() {
        use serde_json::json;
        assert_eq!(
            t(json!({">": [{"path": ["Sepal.Length"]}, 5]})),
            "`Sepal.Length` > 5"
        );
        assert_eq!(
            t(json!({">=": [{"var": "Age (years)"}, 18]})),
            "`Age (years)` >= 18"
        );
        assert_eq!(t(json!({"var": "a`b"})), "`a\\`b`");
        assert_eq!(t(json!({"var": "a\\b"})), "`a\\\\b`");
        assert_eq!(t(json!({"var": "if"})), "`if`");
        assert_eq!(t(json!({"var": "kernel.gamma"})), "kernel$gamma");
        assert_eq!(
            t(json!({"all": [{"var": "v"}, {">": [{"path": [".x", "a b"]}, 0]}]})),
            "all(v, .x$`a b` > 0)"
        );
        assert_eq!(t(json!({"var": ".x.Sepal_Width"})), ".x$Sepal_Width");
    }

    #[test]
    fn writes_numbers_in_their_shortest_exact_form() {
        use serde_json::json;
        assert_eq!(
            t(json!({">": [{"/": [{"var": "a"}, 2]}, 100000.0]})),
            "a / 2 > 100000"
        );
        assert_eq!(t(json!({">=": [{"var": "n"}, 100]})), "n >= 100");
        assert_eq!(t(json!({"<": [{"var": "p"}, 0.05]})), "p < 0.05");
        assert_eq!(t(json!({"<": [{"var": "p"}, 1e-7]})), "p < 1e-7");
        assert_eq!(t(json!({"<": [{"var": "p"}, 1e21]})), "p < 1e+21");
    }

    /// An integer literal is the host's, so that R reads its text back to the
    /// same literal: `a + 1L` is an integer and `a + 1` a double.
    #[test]
    fn writes_an_integer_literal_in_the_host_syntax() {
        use crate::problem::r::RSyntax;
        use serde_json::json;
        let r = |j: serde_json::Value| {
            let e: Logic = serde_json::from_value(j).unwrap();
            super::text_in(&e, &RSyntax)
        };
        assert_eq!(r(json!({"+": [{"var": "a"}, 1]})), "a + 1L");
        assert_eq!(r(json!({"+": [{"var": "a"}, 1.0]})), "a + 1");
        assert_eq!(r(json!({"-": [{"var": "a"}, -2]})), "a - -2L");
        assert_eq!(r(json!({"^": [-2, 2]})), "(-2L)^2L");
        assert_eq!(
            r(json!({">": [{"var": "a"}, 3000000000u64]})),
            "a > int64(\"3000000000\")"
        );
        assert_eq!(t(json!({"+": [{"var": "a"}, 1]})), "a + 1");
    }
}
