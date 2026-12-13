//! The reader of the dialect's document form: a JSON tree to an expression,
//! [`Logic`], each form outside the dialect refused with its code at its JSON
//! Pointer.
//!
//! An operation is an object of one member whose key names the operator and
//! whose value is the array of its operands; a path is `val` of an array of
//! one or more column names; a whole number is an integer of R8, from
//! -2147483647 to 2147483647, and a number written with a fraction or an
//! exponent a double. The reader refuses an object of another number of
//! members (`rule_operation`), an operator outside the dialect
//! (`rule_operator`, `var` and `path` among them, and `%` as
//! `rule_truncated_remainder`), operands written without their array, as
//! JSONLogic's shorthand of one operand writes them (`rule_operands_form`),
//! an operand of `val` that is no array of column names (`rule_path`), and a
//! whole number outside R8's integers (`rule_number`).
//! spec: R8/class-system#rules

use crate::ir::{Double, FieldPath, Logic, Number, Operator};
use crate::rules::RuleError;
use crate::rules::fault::{Among, Fault, Shape};
use crate::tree::Tree;

/// The codes of the reader's refusals.
pub const READ_CODES: [&str; 6] = [
    "rule_operation",
    "rule_operator",
    "rule_truncated_remainder",
    "rule_operands_form",
    "rule_path",
    "rule_number",
];

/// The least integer of R8, `-2147483647`: R's integers, whose `i32::MIN` is
/// the missing value.
pub const INTEGER_MIN: i32 = -i32::MAX;

/// The expression of the document `tree`, read at the JSON Pointer `path`,
/// or every refusal of a form outside the dialect, each at its JSON Pointer
/// under `path`.
/// spec: R8/class-system#rules
pub fn read(tree: &Tree, path: &str) -> Result<Logic, Vec<RuleError>> {
    let mut errors = Vec::new();
    let logic = node(tree, &mut String::from(path), &mut errors);
    if errors.is_empty() {
        Ok(logic)
    } else {
        Err(errors)
    }
}

/// `f` at the element `i` under the JSON Pointer `path`, one buffer that
/// every node of a read extends and restores, so that a pointer is written
/// as text only for a refusal.
fn at_index<T>(path: &mut String, i: usize, f: impl FnOnce(&mut String) -> T) -> T {
    use std::fmt::Write;
    let len = path.len();
    // Writing to a `String` cannot fail.
    let _ = write!(path, "/{i}");
    let out = f(path);
    path.truncate(len);
    out
}

/// `f` at the member `key` under the JSON Pointer `path`, its `~` and `/`
/// escaped as `~0` and `~1` (RFC 6901), as [`at_index`] extends the buffer.
fn at_key<T>(path: &mut String, key: &str, f: impl FnOnce(&mut String) -> T) -> T {
    let len = path.len();
    path.push('/');
    for c in key.chars() {
        match c {
            '~' => path.push_str("~0"),
            '/' => path.push_str("~1"),
            c => path.push(c),
        }
    }
    let out = f(path);
    path.truncate(len);
    out
}

/// The expression of `t` at `path`; a refusal goes to `errors`, and its node
/// reads as `null`.
fn node(t: &Tree, path: &mut String, errors: &mut Vec<RuleError>) -> Logic {
    match t {
        Tree::Null => Logic::Null,
        Tree::Bool(b) => Logic::Bool(*b),
        Tree::Num(n) => number(*n, path, errors),
        Tree::Str(s) => Logic::String(s.clone()),
        Tree::Array(items) => Logic::Array(
            (items.iter().enumerate())
                .map(|(i, x)| at_index(path, i, |p| node(x, p, errors)))
                .collect(),
        ),
        Tree::Doubles(xs) => Logic::Array(
            (xs.iter().enumerate())
                .map(|(i, x)| {
                    if x.to_bits() == crate::abi::NA_DOUBLE_BITS {
                        Logic::Null
                    } else {
                        at_index(path, i, |p| number(Number::F64(*x), p, errors))
                    }
                })
                .collect(),
        ),
        Tree::Object(m) => object(m, path, errors),
    }
}

/// The constant of the number `n`: an integer of R8 for a whole number, and
/// a double for a number written with a fraction or an exponent.
fn number(n: Number, path: &str, errors: &mut Vec<RuleError>) -> Logic {
    let whole = match n {
        Number::F64(x) => {
            return match Double::constant(x) {
                Ok(d) => Logic::Double(d),
                Err(_) => refuse(
                    errors,
                    "rule_number",
                    path,
                    Fault::wrong(Shape::Form, "a number of a rule", "is", "finite")
                        .found(x.to_string()),
                ),
            };
        }
        Number::I64(i) => i128::from(i),
        Number::U64(u) => i128::from(u),
    };
    match i32::try_from(whole) {
        Ok(i) if i >= INTEGER_MIN => Logic::Integer(i),
        _ => refuse(
            errors,
            "rule_number",
            path,
            Fault::wrong(
                Shape::Form,
                "a whole number of a rule",
                "is",
                "an integer from -2147483647 to 2147483647",
            )
            .found(whole.to_string())
            .hint(format!("write `{whole}.0`, a double")),
        ),
    }
}

/// The expression of the object `m` at `path`: an operation, or a path.
fn object(m: &[(Box<str>, Tree)], path: &mut String, errors: &mut Vec<RuleError>) -> Logic {
    let [(key, operand)] = m else {
        return refuse(
            errors,
            "rule_operation",
            path,
            Fault::wrong(Shape::Form, "an operation", "is", "an object of one member")
                .found(format!("an object of {} members", m.len())),
        );
    };
    at_key(path, key, |at| member(key, operand, at, errors))
}

/// The expression of the member `key` of an operation, whose value
/// `operand` is at `at`.
fn member(key: &str, operand: &Tree, at: &mut String, errors: &mut Vec<RuleError>) -> Logic {
    match key {
        "val" => match operand {
            Tree::Array(items) => {
                let names: Option<Vec<&str>> = (items.iter())
                    .map(|x| match x {
                        Tree::Str(s) => Some(&**s),
                        _ => None,
                    })
                    .collect();
                match names.map(|n| FieldPath::new(&n)) {
                    Some(Ok(p)) => Logic::Path(p),
                    _ => refuse(errors, "rule_path", at, path_form(operand)),
                }
            }
            _ => refuse(
                errors,
                "rule_operands_form",
                at,
                operands_form("val", operand),
            ),
        },
        "%" => refuse(
            errors,
            "rule_truncated_remainder",
            at,
            truncated_remainder(),
        ),
        "var" => refuse(errors, "rule_operator", at, var_operator(operand)),
        op => match Operator::parse(op) {
            Some(op) => match operand {
                Tree::Array(items) => Logic::Call {
                    op,
                    args: (items.iter().enumerate())
                        .map(|(i, x)| at_index(at, i, |p| node(x, p, errors)))
                        .collect(),
                },
                Tree::Doubles(_) => Logic::Call {
                    op,
                    args: match node(operand, at, errors) {
                        Logic::Array(args) => args,
                        _ => Box::new([]),
                    },
                },
                _ => refuse(
                    errors,
                    "rule_operands_form",
                    at,
                    operands_form(op.as_str(), operand),
                ),
            },
            None => refuse(errors, "rule_operator", at, unknown_operator(op)),
        },
    }
}

/// `null`, after the refusal of `code` at `path` for `fault`.
fn refuse(errors: &mut Vec<RuleError>, code: &'static str, path: &str, fault: Fault) -> Logic {
    errors.push(RuleError::new(code, path, fault));
    Logic::Null
}

/// The fault of `op`, which is no operator of R8 rules, with the nearest
/// operator.
fn unknown_operator(op: &str) -> Fault {
    Fault::Unknown {
        name: op.to_string(),
        among: Among::Operators,
        known: Vec::new(),
        nearest: crate::name::nearest(op, Operator::ALL.iter().map(|o| o.as_str()))
            .map(str::to_string),
    }
}

/// What an operand of the document is, as Received names it: `a string`, `a
/// number`.
fn operand_kind(x: &Tree) -> &'static str {
    match x {
        Tree::Null => "`null`",
        Tree::Bool(_) => "a boolean",
        Tree::Num(_) => "a number",
        Tree::Str(_) => "a string",
        Tree::Array(_) | Tree::Doubles(_) => "an array",
        Tree::Object(_) => "an object",
    }
}

/// The fault of the operands of `op`, written without their array, as
/// JSONLogic's shorthand of one operand writes them, `{"!": {"val": ["a"]}}`;
/// the hint writes the array form.
/// spec: R8/class-system#rules
fn operands_form(op: &str, operand: &Tree) -> Fault {
    let example = if op == "val" {
        match operand {
            Tree::Str(s) => crate::layout::quote(s),
            _ => "\"name\"".to_string(),
        }
    } else {
        "x".to_string()
    };
    Fault::wrong(
        Shape::Form,
        format!("the operands of `{op}`"),
        "are",
        "an array",
    )
    .found(operand_kind(operand))
    .hint(format!(
        "write `{{{}: [{example}]}}`, the operand in an array",
        crate::layout::quote(op)
    ))
}

/// The fault of JSONLogic's `%`, the truncated remainder of JavaScript, of
/// the sign of the dividend (`-5 % 3` is -2), with the suggestion of
/// `floor_mod`, the floored remainder that R writes `%%` and Python `%`
/// (`floor_mod(-5, 3)` is 1), so that no document holds a remainder that a
/// JSONLogic engine and R8 evaluate to two numbers.
/// spec: R8/class-system#rules
fn truncated_remainder() -> Fault {
    Fault::wrong(
        Shape::Form,
        "the remainder in R8 rules",
        "is",
        "floored, `floor_mod`",
    )
    .found("`%`, JSONLogic's truncated remainder")
    .hint("write `{\"floor_mod\": [x, y]}`, which R writes `x %% y` and Python `x % y`")
}

/// The fault of `val` whose operand `operand` is an array that is not one or
/// more names, each a column name (`rule_path`): `{"val": []}`,
/// `{"val": ["arr", 1]}`, or an empty name.
/// spec: R8/class-system#rules
fn path_form(operand: &Tree) -> Fault {
    let fault = Fault::wrong(
        Shape::Form,
        "the operand of `val`",
        "is",
        "an array of one or more names, such as `[\"visit\", \"sbp\"]`",
    );
    let found = match operand {
        Tree::Array(items) if items.is_empty() => "an empty array".to_string(),
        Tree::Array(items) => match items.iter().position(|x| !matches!(x, Tree::Str(_))) {
            Some(i) => format!("{}, at position {i}", operand_kind(&items[i])),
            None => {
                let bad = items.iter().find_map(|x| match x {
                    Tree::Str(s) if !crate::name::is_column_name(s) => Some(&**s),
                    _ => None,
                });
                match bad {
                    Some("") => "an empty name".to_string(),
                    Some(s) => crate::name::column_name_text(s),
                    None => "an array of names".to_string(),
                }
            }
        },
        other => operand_kind(other).to_string(),
    };
    fault.found(found)
}

/// The fault of JSONLogic's `var` (`rule_operator`), with the path in R8's
/// form, `val` of an array of names: a string with a period reads as the
/// path of the names between the periods or as one name, and the hint writes
/// both.
/// spec: R8/class-system#rules
fn var_operator(operand: &Tree) -> Fault {
    use crate::layout::quote;
    let val = |names: &[&str]| {
        let quoted: Vec<String> = names.iter().map(|n| quote(n)).collect();
        format!("`{{\"val\": [{}]}}`", quoted.join(", "))
    };
    let hint = match operand {
        Tree::Str(s) if s.contains('.') => {
            let names: Vec<&str> = s.split('.').collect();
            let last = names[names.len() - 1];
            let parent = names[..names.len() - 1].join(".");
            format!(
                "write {} for the field `{last}` of `{parent}`, or {} for the name `{s}`",
                val(&names),
                val(&[s]),
            )
        }
        Tree::Str(s) => format!("write {}", val(&[s])),
        _ => format!("write {}", val(&["visit", "sbp"])),
    };
    Fault::wrong(
        Shape::Form,
        "a path in R8 rules",
        "is",
        "`val` of an array of names",
    )
    .found("`var`, JSONLogic's operator of a path")
    .hint(hint)
}
