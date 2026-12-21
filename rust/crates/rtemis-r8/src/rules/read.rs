//! The reader of the dialect's document form: a JSON tree to an expression,
//! [`Logic`], each form outside the dialect refused with its code at its JSON
//! Pointer.
//!
//! An operation is an object of one member whose key names the operator and
//! whose value is the array of its operands; a path is `val` of an array of
//! one or more column names. A number keeps its kind in the tree: an integer
//! ([`Number::I64`], [`Number::U64`]) is an integer of R8, from -2147483647
//! to 2147483647, and a double ([`Number::F64`]) a double. R8's JSON form
//! reaches the reader through [`crate::semi_structured::read_json_numbers`],
//! which reads `{"$integer": n}` as an integer and a plain number as a
//! double; the reader reads `{"$integer": n}` of a host's tree the same way.
//! The reader refuses an object of another number of members
//! (`rule_operation`), an operator outside the dialect (`rule_operator`,
//! `var` and `path` among them, and `%` as `rule_truncated_remainder`),
//! operands written without their array, as JSONLogic's shorthand of one
//! operand writes them (`rule_operands_form`), an operand of `val` that is
//! no array of column names (`rule_path`), and an integer outside R8's
//! integers and `{"$integer": n}` whose `n` is no integer of R8
//! (`rule_number`).
//! spec: R8/class-system#rules

use crate::ir::{Double, FieldPath, Logic, Number, Operator};
use crate::rules::RuleError;
use crate::rules::fault::{
    Among, Doc, DocOperand, Example, Fault, Part, Phrase, Shape, count, name, phrase,
};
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

/// The constant of the number `n`: an integer of R8 for an integer of the
/// tree, and a double for a double.
fn number(n: Number, path: &str, errors: &mut Vec<RuleError>) -> Logic {
    let whole = match n {
        Number::F64(x) => {
            return match Double::constant(x) {
                Ok(d) => Logic::Double(d),
                Err(_) => refuse(errors, path, ReadFault::NotFinite(x)),
            };
        }
        Number::I64(i) => i128::from(i),
        Number::U64(u) => i128::from(u),
    };
    match i32::try_from(whole) {
        Ok(i) if i >= INTEGER_MIN => Logic::Integer(i),
        _ => refuse(errors, path, ReadFault::Whole(whole)),
    }
}

/// The expression of the object `m` at `path`: an operation, or a path.
fn object(m: &[(Box<str>, Tree)], path: &mut String, errors: &mut Vec<RuleError>) -> Logic {
    let [(key, operand)] = m else {
        return refuse(errors, path, ReadFault::Members(m.len()));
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
                match names {
                    Some(n) => match FieldPath::new(&n) {
                        Ok(p) => Logic::Path(p),
                        Err(fault) => refuse(errors, at, fault),
                    },
                    None => {
                        let i = items.iter().position(|x| !matches!(x, Tree::Str(_)));
                        let found = PathFound::NotName {
                            kind: Kind::of(&items[i.unwrap_or(0)]),
                            position: i.unwrap_or(0),
                        };
                        refuse(errors, at, ReadFault::Path(found))
                    }
                }
            }
            _ => refuse(errors, at, operands_form("val", operand)),
        },
        crate::semi_structured::INTEGER_TAG => match crate::semi_structured::tag_member(operand) {
            Some(i) => Logic::Integer(i),
            None => refuse(errors, at, ReadFault::IntegerTag(TagFound::of(operand))),
        },
        "%" => refuse(errors, at, ReadFault::TruncatedRemainder),
        "var" => refuse(
            errors,
            at,
            ReadFault::Var(match operand {
                Tree::Str(s) => Some(String::from(&**s)),
                _ => None,
            }),
        ),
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
                _ => refuse(errors, at, operands_form(op.as_str(), operand)),
            },
            None => refuse(errors, at, ReadFault::operator(op)),
        },
    }
}

/// `null`, after the refusal `fault` at `path`.
fn refuse(errors: &mut Vec<RuleError>, path: &str, fault: ReadFault) -> Logic {
    errors.push(RuleError::new(fault.code(), path, Fault::Read(fault)));
    Logic::Null
}

/// The refusal of the operands of `op` written without their array.
fn operands_form(op: &str, operand: &Tree) -> ReadFault {
    ReadFault::OperandsForm {
        operator: op.to_string(),
        found: Kind::of(operand),
        operand: match operand {
            Tree::Str(s) if op == "val" => Some(String::from(&**s)),
            _ => None,
        },
    }
}

/// The kind of a value of a document, as a refusal names it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Kind {
    /// `null`.
    Null,
    /// `true` or `false`.
    Boolean,
    /// A number.
    Number,
    /// A string.
    String,
    /// An array.
    Array,
    /// An object.
    Object,
}

impl Kind {
    /// Every kind, in the order of [`Kind::as_str`]'s facts.
    pub const ALL: [Kind; 6] = [
        Kind::Null,
        Kind::Boolean,
        Kind::Number,
        Kind::String,
        Kind::Array,
        Kind::Object,
    ];

    /// The kind of `t`.
    pub fn of(t: &Tree) -> Kind {
        match t {
            Tree::Null => Kind::Null,
            Tree::Bool(_) => Kind::Boolean,
            Tree::Num(_) => Kind::Number,
            Tree::Str(_) => Kind::String,
            Tree::Array(_) | Tree::Doubles(_) => Kind::Array,
            Tree::Object(_) => Kind::Object,
        }
    }

    /// The kind as a fact of a message: `null`, `boolean`, `number`,
    /// `string`, `array`, or `object`.
    pub fn as_str(self) -> &'static str {
        match self {
            Kind::Null => "null",
            Kind::Boolean => "boolean",
            Kind::Number => "number",
            Kind::String => "string",
            Kind::Array => "array",
            Kind::Object => "object",
        }
    }

    /// The kind of the fact `s`.
    pub fn parse(s: &str) -> Option<Kind> {
        Kind::ALL.into_iter().find(|k| k.as_str() == s)
    }

    /// The kind as Received names it: `null` as the document writes it, and
    /// another kind by its noun.
    fn phrase(self) -> Phrase {
        match self {
            Kind::Null => phrase![Part::Doc(Doc::Key("null".into()))],
            Kind::Boolean => phrase!["a boolean"],
            Kind::Number => phrase!["a number"],
            Kind::String => phrase!["a string"],
            Kind::Array => phrase!["an array"],
            Kind::Object => phrase!["an object"],
        }
    }
}

/// What a path holds in place of one or more column names.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PathFound {
    /// No name: `{"val": []}`, and a path of no name in a host's rule.
    Empty,
    /// An item that is no string, at its position from 0:
    /// `{"val": ["arr", 1]}`.
    NotName {
        /// The item's kind.
        kind: Kind,
        /// The item's position, from 0.
        position: usize,
    },
    /// A name that is no column name ([`crate::name::is_column_name`]): an
    /// empty name, a name that begins with `$`, or a name that holds a
    /// control character.
    Name(String),
}

/// What the member of `{"$integer": n}` holds in place of an integer of R8.
#[derive(Debug, Clone, PartialEq)]
pub enum TagFound {
    /// A number: a fraction, or a whole number beyond R8's integers.
    Number(Number),
    /// A value of another kind.
    Kind(Kind),
}

impl TagFound {
    /// What the member `t` holds.
    fn of(t: &Tree) -> TagFound {
        match t {
            Tree::Num(n) => TagFound::Number(*n),
            t => TagFound::Kind(Kind::of(t)),
        }
    }
}

/// A form of a document of a rule that the reader refuses. The variant gives
/// the code, and its members are the facts of the message.
/// spec: R8/class-system#rules
#[derive(Debug, Clone, PartialEq)]
pub enum ReadFault {
    /// An object of this number of members, which is no operation
    /// (`rule_operation`).
    Members(usize),
    /// JSONLogic's `var`, with its operand where it is a string
    /// (`rule_operator`).
    Var(Option<String>),
    /// A key that is no operator of the dialect (`rule_operator`), with the
    /// operator nearest to it.
    Operator {
        /// The key.
        operator: String,
        /// The operator of the dialect nearest to the key.
        nearest: Option<String>,
    },
    /// JSONLogic's `%`, the truncated remainder of JavaScript, of the sign of
    /// the dividend (`-5 % 3` is -2) (`rule_truncated_remainder`). The hint
    /// writes `floor_mod`, the floored remainder that R writes `%%` and
    /// Python `%` (`floor_mod(-5, 3)` is 1), so that no document holds a
    /// remainder that a JSONLogic engine and R8 evaluate to two numbers.
    TruncatedRemainder,
    /// The operands of `operator` written without their array, as
    /// JSONLogic's shorthand of one operand writes them, `{"!": {"val":
    /// ["a"]}}` (`rule_operands_form`).
    OperandsForm {
        /// The operator's key.
        operator: String,
        /// The kind of the value in place of the array.
        found: Kind,
        /// The string of `val` written without its array, which the hint
        /// writes in one.
        operand: Option<String>,
    },
    /// A path that is not one or more column names (`rule_path`).
    Path(PathFound),
    /// A number that is not finite (`rule_number`).
    NotFinite(f64),
    /// A whole number outside R8's integers, from -2147483647 to 2147483647
    /// (`rule_number`).
    Whole(i128),
    /// `{"$integer": n}`, R8's JSON form of an integer, whose `n` is no
    /// whole number from -2147483647 to 2147483647 (`rule_number`).
    IntegerTag(TagFound),
}

impl ReadFault {
    /// The refusal of the key `op`, which is no operator of the dialect, with
    /// the operator nearest to it.
    pub fn operator(op: &str) -> ReadFault {
        ReadFault::Operator {
            operator: op.to_string(),
            nearest: crate::name::nearest(op, Operator::ALL.iter().map(|o| o.as_str()))
                .map(str::to_string),
        }
    }

    /// The code of the refusal, one of [`READ_CODES`].
    pub fn code(&self) -> &'static str {
        match self {
            ReadFault::Members(_) => "rule_operation",
            ReadFault::Var(_) | ReadFault::Operator { .. } => "rule_operator",
            ReadFault::TruncatedRemainder => "rule_truncated_remainder",
            ReadFault::OperandsForm { .. } => "rule_operands_form",
            ReadFault::Path(_) => "rule_path",
            ReadFault::NotFinite(_) | ReadFault::Whole(_) | ReadFault::IntegerTag(_) => {
                "rule_number"
            }
        }
    }

    /// The fault that words the refusal, in the document's own form.
    pub fn fault(&self) -> Fault {
        let key = |k: &str| Part::Doc(Doc::Key(k.to_string()));
        let operation = |op: &str, operands: Vec<DocOperand>| {
            Part::Doc(Doc::Operation {
                op: op.to_string(),
                operands,
            })
        };
        match self {
            ReadFault::Members(n) => {
                Fault::wrong(Shape::Form, "an operation", "is", "an object of one member")
                    .found(phrase!["an object of ", count(*n, "member", "members")])
            }
            ReadFault::Var(operand) => {
                let val = |names: &[&str]| {
                    operation(
                        "val",
                        names
                            .iter()
                            .map(|n| DocOperand::Str(n.to_string()))
                            .collect(),
                    )
                };
                let hint = match operand.as_deref() {
                    Some(s) if s.contains('.') => {
                        let names: Vec<&str> = s.split('.').collect();
                        let (last, parent) = names.split_last().expect("one name or more");
                        phrase![
                            "write ",
                            val(&names),
                            " for the field ",
                            name(*last),
                            " of ",
                            name(parent.join(".")),
                            ", or ",
                            val(&[s]),
                            " for the name ",
                            name(s),
                        ]
                    }
                    Some(s) => phrase!["write ", val(&[s])],
                    None => phrase!["write ", val(&["visit", "sbp"])],
                };
                Fault::wrong(
                    Shape::Form,
                    "a path in R8 rules",
                    "is",
                    phrase![key("val"), " of an array of names"],
                )
                .found(phrase![key("var"), ", JSONLogic's operator of a path"])
                .hint(hint)
            }
            ReadFault::Operator { operator, nearest } => Fault::Unknown {
                name: operator.clone(),
                among: Among::Operators,
                known: Vec::new(),
                total: 0,
                nearest: nearest.clone(),
            },
            ReadFault::TruncatedRemainder => Fault::wrong(
                Shape::Form,
                "the remainder in R8 rules",
                "is",
                phrase!["floored, ", key("floor_mod")],
            )
            .found(phrase![key("%"), ", JSONLogic's truncated remainder"])
            .hint(phrase![
                "write ",
                operation(
                    "floor_mod",
                    vec![DocOperand::Placeholder("x"), DocOperand::Placeholder("y")],
                ),
                ", ",
                Example::FloorMod,
                " in a rule's text",
            ]),
            ReadFault::OperandsForm {
                operator,
                found,
                operand,
            } => {
                let example = match (operator.as_str(), operand) {
                    ("val", Some(s)) => DocOperand::Str(s.clone()),
                    ("val", None) => DocOperand::Str("name".to_string()),
                    _ => DocOperand::Placeholder("x"),
                };
                Fault::wrong(
                    Shape::Form,
                    phrase!["the operands of ", key(operator)],
                    "are",
                    "an array",
                )
                .found(found.phrase())
                .hint(phrase![
                    "write ",
                    operation(operator, vec![example]),
                    ", the operand in an array",
                ])
            }
            ReadFault::Path(found) => {
                let found = match found {
                    PathFound::Empty => phrase!["no name"],
                    PathFound::NotName { kind, position } => {
                        let mut p = kind.phrase();
                        p.0.push(Part::Words(" at position "));
                        p.0.push(Part::Integer(*position as i128));
                        p
                    }
                    PathFound::Name(s) if s.is_empty() => phrase!["an empty name"],
                    PathFound::Name(s) if s.starts_with('$') => phrase![
                        Part::Str(s.clone()),
                        ", which begins with ",
                        Part::Token("$"),
                    ],
                    PathFound::Name(s) => {
                        phrase![Part::Str(s.clone()), ", which holds a control character"]
                    }
                };
                Fault::wrong(
                    Shape::Form,
                    "a path of a rule",
                    "holds",
                    "one or more column names",
                )
                .found(found)
            }
            ReadFault::NotFinite(x) => {
                Fault::wrong(Shape::Form, "a number of a rule", "is", "finite")
                    .found(Part::Double(*x))
            }
            ReadFault::Whole(w) => Fault::wrong(
                Shape::Form,
                "a whole number of a rule",
                "is",
                "an integer from -2147483647 to 2147483647",
            )
            .found(Part::Integer(*w))
            .hint(phrase!["write ", key(&format!("{w}.0")), ", a double"]),
            ReadFault::IntegerTag(found) => {
                let fault = Fault::wrong(
                    Shape::Form,
                    phrase![
                        "the value of ",
                        key(crate::semi_structured::INTEGER_TAG),
                        " in a rule"
                    ],
                    "is",
                    "a whole number from -2147483647 to 2147483647",
                );
                // A plain number of R8's JSON form is a double, which the
                // hint writes as it reads back.
                let (found, plain) = match found {
                    TagFound::Number(Number::I64(i)) => {
                        (Part::Integer(i128::from(*i)), Some(i.to_string()))
                    }
                    TagFound::Number(Number::U64(u)) => {
                        (Part::Integer(i128::from(*u)), Some(u.to_string()))
                    }
                    TagFound::Number(Number::F64(x)) => {
                        (Part::Double(*x), x.is_finite().then(|| format!("{x:?}")))
                    }
                    TagFound::Kind(k) => return fault.found(k.phrase()),
                };
                match plain {
                    Some(t) => fault
                        .found(found)
                        .hint(phrase!["write ", key(&t), ", a double"]),
                    None => fault.found(found),
                }
            }
        }
    }
}
