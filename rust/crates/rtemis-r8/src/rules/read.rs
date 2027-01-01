//! The reader of the dialect's document form: a JSON tree to an expression,
//! [`Logic`], each form outside the dialect refused with its code at its JSON
//! Pointer.
//!
//! An operation is an object of one member whose key names the operator and
//! whose value is the array of its operands; a path is `val` of an array of
//! one or more column names. The condition of `all` and `any` is a closure, `closure`
//! of the name of its element and its body, which reads the element as `element` of
//! that name and of the names of a member. A number keeps its kind in the tree: an integer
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

use crate::ir::closure::takes_closure;
use crate::ir::{Closure, Double, Element, FieldPath, Logic, Number, Operator, Spelling};
use crate::rules::RuleError;
use crate::rules::compile::closure_calls;
use crate::rules::fault::{
    Among, Doc, DocOperand, Example, ExprPlace, Fault, Part, Phrase, Shape, count, expr, name,
    phrase,
};
use crate::tree::Tree;

/// The codes of the reader's refusals.
pub const READ_CODES: [&str; 7] = [
    "rule_operation",
    "rule_operator",
    "rule_truncated_remainder",
    "rule_operands_form",
    "rule_path",
    "rule_number",
    "rule_closure",
];

pub use rtemis_r8_parser::INTEGER_MIN;

/// The expression of the document `tree`, read at the JSON Pointer `path`,
/// or every refusal of a form outside the dialect, each at its JSON Pointer
/// under `path`.
pub fn read(tree: &Tree, path: &str) -> Result<Logic, Vec<RuleError>> {
    let mut r = Reading::default();
    let logic = node(tree, &mut String::from(path), &mut r);
    if r.errors.is_empty() {
        Ok(logic)
    } else {
        Err(r.errors)
    }
}

/// What the reader holds beside the tree: its refusals, and the name of the element of
/// each closure around the node, the nearest last.
#[derive(Default)]
struct Reading {
    errors: Vec<RuleError>,
    elements: Vec<String>,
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

/// The expression of `t` at `path`; a refusal goes to `r`, and its node
/// reads as `null`.
fn node(t: &Tree, path: &mut String, r: &mut Reading) -> Logic {
    match t {
        Tree::Null => Logic::Null,
        Tree::Bool(b) => Logic::Bool(*b),
        Tree::Num(n) => number(*n, path, r),
        Tree::Str(s) => Logic::String(s.clone()),
        Tree::Array(items) => Logic::array(
            (items.iter().enumerate())
                .map(|(i, x)| at_index(path, i, |p| node(x, p, r)))
                .collect(),
        ),
        Tree::Doubles(xs) => Logic::Array(
            (xs.iter().enumerate())
                .map(|(i, x)| {
                    if x.to_bits() == crate::abi::NA_DOUBLE_BITS {
                        Logic::Null
                    } else {
                        at_index(path, i, |p| number(Number::F64(*x), p, r))
                    }
                })
                .collect(),
        ),
        Tree::Object(m) => object(m, path, r),
    }
}

/// The constant of the number `n`: an integer of R8 for an integer of the
/// tree, and a double for a double.
fn number(n: Number, path: &str, r: &mut Reading) -> Logic {
    let whole = match n {
        Number::F64(x) => {
            return Logic::Double(Double::of_expression(x));
        }
        Number::I64(i) => i128::from(i),
        Number::U64(u) => i128::from(u),
    };
    match i32::try_from(whole) {
        Ok(i) if i >= INTEGER_MIN => Logic::Integer(i),
        _ => refuse(r, path, ReadFault::Whole(whole)),
    }
}

/// The expression of the object `m` at `path`: an operation, or a path.
fn object(m: &[(Box<str>, Tree)], path: &mut String, r: &mut Reading) -> Logic {
    let [(key, operand)] = m else {
        return refuse(r, path, ReadFault::Members(m.len()));
    };
    at_key(path, key, |at| member(key, operand, at, r))
}

/// The expression of the member `key` of an operation, whose value
/// `operand` is at `at`.
fn member(key: &str, operand: &Tree, at: &mut String, r: &mut Reading) -> Logic {
    match key {
        "val" => match names(key, operand).and_then(|n| FieldPath::new(&n)) {
            Ok(p) => Logic::Path(p),
            Err(fault) => refuse(r, at, fault),
        },
        "source" => match names(key, operand).and_then(|n| FieldPath::new(&n)) {
            Ok(p) => Logic::Source(p),
            Err(fault) => refuse(r, at, fault),
        },
        "element" => match element(operand, &r.elements) {
            Ok(x) => Logic::Element(Box::new(x)),
            Err(fault) => refuse(r, at, fault),
        },
        "closure" => refuse(
            r,
            at,
            ReadFault::Closure(ClosureFault::Misplaced(ExprPlace::Rule)),
        ),
        crate::semi_structured::INTEGER_TAG => match crate::semi_structured::tag_member(operand) {
            Some(i) => Logic::Integer(i),
            None => refuse(r, at, ReadFault::IntegerTag(TagFound::of(operand))),
        },
        crate::ir::logic::DOUBLE_TAG => match crate::ir::logic::named_double(operand) {
            Some(x) => Logic::Double(x),
            None => refuse(r, at, ReadFault::DoubleTag(TagFound::of(operand))),
        },
        "%" => refuse(r, at, ReadFault::TruncatedRemainder),
        "var" => refuse(
            r,
            at,
            ReadFault::Var(match operand {
                Tree::Str(s) => Some(String::from(&**s)),
                _ => None,
            }),
        ),
        op => match Operator::parse(op) {
            Some(op) => match operand {
                Tree::Array(items) => {
                    let args = (items.iter().enumerate())
                        .map(|(i, x)| match takes_closure(op, i) && items.len() == 2 {
                            true => at_index(at, i, |p| closure(op, x, p, r)),
                            false => at_index(at, i, |p| node(x, p, r)),
                        })
                        .collect();
                    crate::ir::build::call(op, args)
                }
                Tree::Doubles(_) => Logic::Call {
                    op,
                    args: match node(operand, at, r) {
                        Logic::Array(args) => args,
                        _ => Box::new([]),
                    },
                },
                _ => refuse(r, at, operands_form(op.as_str(), operand)),
            },
            None => refuse(r, at, ReadFault::operator(op)),
        },
    }
}

/// The names of a path, the operand of `key`.
fn names<'t>(key: &str, operand: &'t Tree) -> Result<Vec<&'t str>, ReadFault> {
    let Tree::Array(items) = operand else {
        return Err(operands_form(key, operand));
    };
    let name = |(position, x): (usize, &'t Tree)| match x {
        Tree::Str(s) => Ok(&**s),
        x => Err(ReadFault::Path(PathFound::NotName {
            kind: Kind::of(x),
            position,
        })),
    };
    items.iter().enumerate().map(name).collect()
}

/// The element that `operand` names, by the name of its closure among `elements` and
/// the names of a member.
fn element(operand: &Tree, elements: &[String]) -> Result<Element, ReadFault> {
    let names = names("element", operand)?;
    let Some((first, members)) = names.split_first() else {
        return Err(ReadFault::Path(PathFound::Empty));
    };
    let depth = elements.iter().rev().position(|e| e == first);
    let Some(depth) = depth.and_then(|d| u8::try_from(d).ok()) else {
        let name = first.to_string();
        return Err(ReadFault::Closure(ClosureFault::Unbound { name }));
    };
    Element::new(depth, members, Spelling::of(first))
}

/// The closure `t`, the condition of `op`: `{"closure": [name, body]}`.
fn closure(op: Operator, t: &Tree, path: &mut String, r: &mut Reading) -> Logic {
    let operand = match t {
        Tree::Object(m) => match &**m {
            [(key, operand)] if &**key == "closure" => operand,
            _ => return refuse(r, path, ReadFault::Closure(ClosureFault::Expected { op })),
        },
        _ => return refuse(r, path, ReadFault::Closure(ClosureFault::Expected { op })),
    };
    at_key(path, "closure", |at| {
        let Tree::Array(items) = operand else {
            return refuse(r, at, operands_form("closure", operand));
        };
        let [Tree::Str(name), body] = &**items else {
            return refuse(r, at, ReadFault::Closure(ClosureFault::Expected { op }));
        };
        let name = name.to_string();
        if r.elements.contains(&name) {
            return refuse(r, at, ReadFault::Closure(ClosureFault::Repeated { name }));
        }
        if let Err(fault) = FieldPath::new(&[&name]) {
            return at_index(at, 0, |p| refuse(r, p, fault));
        }
        let written = Spelling::of(&name);
        r.elements.push(name);
        let body = at_index(at, 1, |p| node(body, p, r));
        r.elements.pop();
        Logic::Closure(Box::new(Closure::new(written, body)))
    })
}

/// `null`, after the refusal `fault` at `path`.
fn refuse(r: &mut Reading, path: &str, fault: ReadFault) -> Logic {
    r.errors
        .push(RuleError::new(fault.code(), path, Fault::Read(fault)));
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

/// What is wrong with a function inside a call, a closure (`rule_closure`).
#[derive(Debug, Clone, PartialEq)]
pub enum ClosureFault {
    /// The condition of `op` is no `closure` of a name and a body, in a document.
    Expected {
        /// `all` or `any`.
        op: Operator,
    },
    /// The element of a closure within another has the name of the other's, in a
    /// document.
    Repeated {
        /// The name.
        name: String,
    },
    /// An `element` of a name that no closure around it gives, in a document.
    Unbound {
        /// The name.
        name: String,
    },
    /// A closure at a place where no call takes a function, in an expression of the place.
    Misplaced(ExprPlace),
    /// A function of a host that takes another count of arguments than one, or a
    /// default, in place of a closure.
    Parameters,
    /// Two nested closures without a name for their elements, with the call that names
    /// one.
    Nested {
        /// The call.
        named: Box<Logic>,
    },
    /// `.x` where each closure around it names its element.
    Named {
        /// The name of the nearest.
        name: String,
    },
    /// A closure without a name whose body does not read its element, with a call that
    /// reads it, or that names it where the body is meant.
    Unread {
        /// `all` or `any`.
        op: Operator,
        /// The call; `None` where the body is a value that is no condition.
        named: Option<Box<Logic>>,
        /// Whether `named` reads the element.
        reads: bool,
    },
}

/// A form of a document of a rule that the reader refuses. The variant gives
/// the code, and its members are the facts of the message.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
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
    /// A function inside a call (`rule_closure`).
    Closure(ClosureFault),
    /// A whole number outside R8's integers, from -2147483647 to 2147483647
    /// (`rule_number`).
    Whole(i128),
    /// `{"$integer": n}`, R8's JSON form of an integer, whose `n` is no
    /// whole number from -2147483647 to 2147483647 (`rule_number`).
    IntegerTag(TagFound),
    /// `{"$double": name}`, R8's JSON form of a double that JSON has no number for, whose
    /// `name` is none of `"NaN"`, `"Infinity"`, and `"-Infinity"` (`rule_number`).
    DoubleTag(TagFound),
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
            ReadFault::Closure(_) => "rule_closure",
            ReadFault::Whole(_) | ReadFault::IntegerTag(_) | ReadFault::DoubleTag(_) => {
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
            ReadFault::Members(n) => Fault::wrong(
                Shape::Form,
                "an operation",
                "must be",
                "an object of one member",
            )
            .found(phrase!["an object of ", count(*n, "member", "members")]),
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
                    "must be",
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
                "must be",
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
                    "must be",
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
                    "must hold",
                    "one or more column names",
                )
                .found(found)
            }
            ReadFault::Closure(found) => found.fault(),
            ReadFault::DoubleTag(found) => {
                let fault = Fault::wrong(
                    Shape::Form,
                    phrase![
                        "the value of ",
                        key(crate::ir::logic::DOUBLE_TAG),
                        " in a rule"
                    ],
                    "must be",
                    r#""NaN", "Infinity", or "-Infinity""#,
                );
                match found {
                    TagFound::Number(Number::F64(x)) => fault.found(Part::Double(*x)),
                    TagFound::Number(Number::I64(i)) => fault.found(Part::Integer(i128::from(*i))),
                    TagFound::Number(Number::U64(u)) => fault.found(Part::Integer(i128::from(*u))),
                    TagFound::Kind(k) => fault.found(k.phrase()),
                }
            }
            ReadFault::Whole(w) => Fault::wrong(
                Shape::Form,
                "a whole number of a rule",
                "must be",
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
                    "must be",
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

impl ClosureFault {
    /// The fault that words the refusal.
    fn fault(&self) -> Fault {
        let key = |k: &str| Part::Doc(Doc::Key(k.to_string()));
        let condition = |op: &Operator| match op {
            Operator::Map => phrase!["the function of ", *op],
            op => phrase!["the condition of ", *op],
        };
        let quantifiers = || phrase!["the condition of ", Operator::All, " or ", Operator::Any];
        let written = |named: &Logic| phrase!["write ", expr(named)];
        match self {
            ClosureFault::Expected { op } => Fault::wrong(
                Shape::Form,
                phrase!["the second operand of ", key(op.as_str())],
                "must be",
                phrase![key("closure"), " of the name of an element and a condition"],
            ),
            ClosureFault::Repeated { name } => Fault::wrong(
                Shape::Form,
                phrase!["the name of an element in ", key("closure")],
                "must be",
                "another than that of a closure around it",
            )
            .found(Part::Str(name.clone())),
            ClosureFault::Unbound { name } => Fault::wrong(
                Shape::Form,
                key("element"),
                "must start with",
                phrase!["the name that a ", key("closure"), " around it gives"],
            )
            .found(Part::Str(name.clone())),
            ClosureFault::Misplaced(place) => Fault::wrong(
                Shape::Place,
                "a function of an item",
                "must be",
                match place {
                    ExprPlace::Arrays => closure_calls("the second argument of ", *place),
                    _ => quantifiers(),
                },
            )
            .hint("give the call the values to test first, and then this function"),
            ClosureFault::Parameters => Fault::wrong(
                Shape::Form,
                phrase![
                    "the function in the condition of ",
                    Operator::All,
                    " or ",
                    Operator::Any
                ],
                "must have",
                "one argument, without a default",
            ),
            ClosureFault::Named { name } => Fault::wrong(
                Shape::Form,
                "each item",
                "must be read by",
                phrase![
                    "the name that the function gives it, ",
                    Part::Name(name.clone())
                ],
            )
            .found(Part::Token(".x")),
            ClosureFault::Nested { named } => Fault::wrong(
                Shape::Form,
                "the item of the outer condition",
                "must have",
                phrase![
                    "a name of its own, since the inner condition also reads ",
                    Part::Token(".x")
                ],
            )
            .hint(written(named)),
            ClosureFault::Unread { op, named, reads } => {
                let fault = Fault::wrong(
                    Shape::Form,
                    condition(op),
                    "must read",
                    phrase![Part::Token(".x"), ", which stands for each item"],
                );
                match named {
                    None => fault,
                    Some(named) if *reads => fault.hint(written(named)),
                    Some(named) => {
                        let same = match op {
                            Operator::Map => "to give the same for every item, write ",
                            _ => "to test the same for every item, write ",
                        };
                        fault.hint(phrase![same, expr(named)])
                    }
                }
            }
        }
    }
}
