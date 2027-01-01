//! Expressions of the rule dialect, held in the IR.
//!
//! A rule's invariant and condition and a computed field's expression are
//! JSONLogic expressions in the strict dialect of
//! `rtemis-schema`, extended by R8's intrinsics. The IR holds each as a typed
//! syntax tree, [`Logic`], whose serde implementations read and write the
//! JSONLogic encoding: an expression reads back to the text it was read from.
//!
//! A path to a field or a column is a [`FieldPath`], its names in order, which
//! the document writes `{"val": ["visit", "sbp"]}`: the operator `val` of the
//! JSON Logic community, whose names are keys taken literally, so that a name
//! with a period or a space, `{"val": ["Sepal.Length"]}`, has one form. The
//! first name `.result` is the function's value in a guarantee (`ensures`). The
//! condition of `all()` and `any()` is a [`Closure`], `{"closure": ["v", body]}`,
//! whose element its body reads as `{"element": ["v"]}`. In R,
//! `val(x)` inside a rule is R's value of `x`, a constant, which R evaluates
//! before the IR is built; the document's `val` is a path alone.
//!
//! In a step of a workflow alone, `{"source": ["min_age"]}` is the value of a parameter
//! or of an earlier step, or of a field of one, which a run puts in its place
//! ([`Logic::with_sources`]).

use serde::de::{self, Deserializer};
use serde::ser::{SerializeMap, SerializeSeq, Serializer};
use serde::{Deserialize, Serialize};

use crate::ir::closure::document_name;
use crate::ir::{Closure, Double, Element, Number};
use crate::rules::read::{PathFound, ReadFault};
use crate::tree::Tree;

// An operator of the rule dialect, declared in `rtemis-r8-parser` so that
// r8's parser and the derive read the same operators.
pub use rtemis_r8_parser::Operator;

/// The path of a field or a column that a rule reads: its names in order,
/// at least one, each a column name ([`crate::name::is_column_name`]). One path
/// has one value, so two paths are `==` exactly where their names are. The first name `.result`
/// is the function's value in a guarantee ([`FieldPath::starts_at_result`]).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct FieldPath(Box<[Box<str>]>);

/// The name of a function's value in its guarantees, which no parameter takes.
pub(crate) const RESULT: &str = ".result";

/// The mark before the names of a session's value in a message
/// ([`FieldPath::session`]).
const SESSION: &str = "$session";

/// The mark before the text of an element of a session's value
/// ([`FieldPath::item`]).
const ITEM: &str = "$item";

impl FieldPath {
    /// The path of `names`; the reader's `rule_path` where it holds no name
    /// or a name that is not a column name.
    pub fn new<S: AsRef<str>>(names: &[S]) -> Result<FieldPath, ReadFault> {
        if names.is_empty() {
            return Err(ReadFault::Path(PathFound::Empty));
        }
        if let Some(bad) = names
            .iter()
            .map(AsRef::as_ref)
            .find(|n| !crate::name::is_column_name(n))
        {
            return Err(ReadFault::Path(PathFound::Name(bad.to_string())));
        }
        Ok(FieldPath(names.iter().map(|n| n.as_ref().into()).collect()))
    }

    /// The names of a session's value, `@name.member`, as the message of a
    /// refusal shows them: after [`SESSION`], which no path of a declaration
    /// holds, since no column name starts with `$`.
    pub(crate) fn session<'a>(names: impl Iterator<Item = &'a str>) -> FieldPath {
        FieldPath([SESSION].into_iter().chain(names).map(Into::into).collect())
    }

    /// The names of the session's value that the path shows
    /// ([`FieldPath::session`]); `None` for a path of a field or a column.
    pub(crate) fn session_names(&self) -> Option<&[Box<str>]> {
        (self.first() == SESSION).then(|| &self.0[1..])
    }

    /// The element `labs[crp]` of a value outside a table, which a calculation over arrays
    /// reads by its text `written`: after [`ITEM`], which no path of a declaration holds.
    pub(crate) fn item(written: &str) -> FieldPath {
        FieldPath([ITEM, written].map(Into::into).into())
    }

    /// The text of the element that the path reads ([`FieldPath::item`]); `None` for a
    /// path of names.
    pub(crate) fn item_text(&self) -> Option<&str> {
        (self.first() == ITEM).then(|| &*self.0[1])
    }

    /// The names, in order.
    pub fn names(&self) -> &[Box<str>] {
        &self.0
    }

    /// The path of the first `n` names, at least one: the value of which the next
    /// name is a field.
    pub(crate) fn first_names(&self, n: usize) -> FieldPath {
        FieldPath(self.0[..n.max(1)].into())
    }

    /// The first name, the field, the column, or `.result`.
    pub fn first(&self) -> &str {
        &self.0[0]
    }

    /// Whether the first name is `.result`, the function's value in a
    /// guarantee (`ensures`). In the rules of a table's rows it is the column
    /// of that name.
    pub fn starts_at_result(&self) -> bool {
        self.first() == RESULT
    }

    /// The path with `name` in place of its first name, the path of a field
    /// or a column after a rename; the reader's `rule_path` where `name` is
    /// not a column name.
    pub fn with_first(&self, name: &str) -> Result<FieldPath, ReadFault> {
        if !crate::name::is_column_name(name) {
            return Err(ReadFault::Path(PathFound::Name(name.to_string())));
        }
        let mut names = self.0.clone();
        names[0] = name.into();
        Ok(FieldPath(names))
    }
}

/// A JSONLogic expression of the rule dialect, as declared.
///
/// An operation is an object of one member, the operator, whose value is the
/// array of its operands. A constant is `null`, a logical, an integer of R8,
/// a double, or a string; R8's JSON form writes an integer as
/// `{"$integer": 1}` and a double as a plain number, so that each reads back
/// as its kind, and a host's form keeps each kind as the host holds it.
/// [`crate::rules::read()`] reads the host's form and refuses each form outside
/// the dialect with its code and path.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Logic {
    /// `null`.
    Null,
    /// A logical.
    Bool(bool),
    /// An integer of R8, from -2147483647 to 2147483647
    /// ([`crate::rules::INTEGER_MIN`]).
    Integer(i32),
    /// A double, `-0.0` as `0.0` ([`Double::of_expression`]).
    Double(Double),
    /// A string.
    String(Box<str>),
    /// An array literal.
    Array(Box<[Logic]>),
    /// `{"val": ["visit", "sbp"]}`, a field or a column, or a path into one.
    Path(FieldPath),
    /// `{"op": [operands]}`.
    Call {
        /// The operator.
        op: Operator,
        /// The operands.
        args: Box<[Logic]>,
    },
    /// `{"closure": ["v", body]}`, the function of an element that `all()` and `any()`
    /// take as their condition.
    Closure(Box<Closure>),
    /// `{"element": ["v", "dose"]}`, the element of an enclosing closure, or a member
    /// of it.
    Element(Box<Element>),
    /// `{"source": ["min_age"]}`, the value of a workflow's parameter or of an earlier
    /// step, or of a field of one, in an expression of a step. Every other expression
    /// refuses it (`rule_source`).
    Source(FieldPath),
}

impl Logic {
    /// The subexpression at `positions`, each the position of an operand from
    /// 0, from the expression down: `[0]` is `sum(p)` in `sum(p) <= 1`, and
    /// `[1, 0]` the left operand of the condition of an `all()`, whose closure
    /// takes no position; `None` where a position is past the operands or below a
    /// constant.
    pub fn at(&self, positions: &[usize]) -> Option<&Logic> {
        positions.iter().try_fold(self, |e, &i| match e {
            Logic::Call { args, .. } => args.get(i).map(Logic::body),
            _ => None,
        })
    }

    /// Whether the expression is a constant: a literal, an array of constants,
    /// or an operation of constants alone, such as `paste0("avg_", "x")`. An
    /// operation without operands, such as `n()`, reads the rows.
    pub fn is_constant(&self) -> bool {
        match self {
            Logic::Path(_) | Logic::Element(_) | Logic::Source(_) => false,
            Logic::Closure(c) => c.body().is_constant(),
            Logic::Call { args, .. } => !args.is_empty() && args.iter().all(Logic::is_constant),
            Logic::Array(items) => items.iter().all(Logic::is_constant),
            _ => true,
        }
    }

    /// `items -> array literal`: the array of `items`, in which a whole number among
    /// doubles is a double, `[0, 0.5]`, since every integer of R8 is exact as one.
    /// Each reader of a text and of a host's form makes its literals here, so that
    /// `[1, 2.5]` and `[1.0, 2.5]` are one array with one hash.
    pub fn array(mut items: Box<[Logic]>) -> Logic {
        if items.iter().any(|x| matches!(x, Logic::Double(_))) {
            for x in &mut items {
                if let Logic::Integer(i) = *x {
                    *x = Logic::Double(Double::value(f64::from(i)));
                }
            }
        }
        Logic::Array(items)
    }

    /// The JSON Pointer of the subexpression at `positions` ([`Logic::at`]),
    /// each step the operator and the operand's position, `/<=/0`, with `~`
    /// and `/` of an operator escaped (`/~1/0` in `a / b`), as the diagnosis
    /// of a value's problem exports it; `None` where [`Logic::at`] gives none.
    pub fn pointer(&self, positions: &[usize]) -> Option<String> {
        let mut out = String::new();
        let mut e = self;
        for &i in positions {
            let Logic::Call { op, args } = e else {
                return None;
            };
            e = args.get(i)?;
            let key = op.as_str().replace('~', "~0").replace('/', "~1");
            out.push_str(&format!("/{key}/{i}"));
            if let Logic::Closure(c) = e {
                e = c.body();
                out.push_str(CLOSURE_BODY);
            }
        }
        Some(out)
    }

    /// The string of a string literal.
    pub fn as_str(&self) -> Option<&str> {
        match self {
            Logic::String(s) => Some(s),
            _ => None,
        }
    }

    /// The tree of the expression in a host's form: an integer as a whole
    /// number and a double as a double, each kept as its kind. A document
    /// writes the tree's numbers through
    /// [`crate::semi_structured::serialize_untyped`].
    pub fn to_tree(&self) -> Tree {
        self.tree(&mut Vec::new())
    }

    /// The tree of the expression within closures whose elements have the names
    /// `around`, the nearest last.
    fn tree(&self, around: &mut Vec<String>) -> Tree {
        let mut all = |xs: &[Logic]| Tree::Array(xs.iter().map(|x| x.tree(around)).collect());
        let of = |key: &str, x: Tree| Tree::Object(Box::new([(key.into(), x)]));
        match self {
            Logic::Null => Tree::Null,
            Logic::Bool(b) => Tree::Bool(*b),
            Logic::Integer(i) => Tree::Num(match u64::try_from(*i) {
                Ok(u) => Number::U64(u),
                Err(_) => Number::I64(i64::from(*i)),
            }),
            Logic::Double(d) => match double_name(d.get()) {
                Some(name) => of(DOUBLE_TAG, Tree::Str(name.into())),
                None => Tree::Num(Number::F64(d.get())),
            },
            Logic::String(s) => Tree::Str(s.clone()),
            Logic::Array(items) => all(items),
            Logic::Path(p) | Logic::Source(p) => {
                let names = p.names().iter().map(|n| Tree::Str(n.clone()));
                of(path_key(self), Tree::Array(names.collect()))
            }
            Logic::Call { op, args } => of(op.as_str(), all(args)),
            Logic::Closure(c) => {
                let name = document_name(c, around);
                let written = Tree::Str(name.as_str().into());
                around.push(name);
                let body = c.body().tree(around);
                around.pop();
                of("closure", Tree::Array([written, body].into()))
            }
            Logic::Element(x) => {
                let names = [element_name(x, around)];
                let names = names.into_iter().chain(x.members().iter().map(|m| &**m));
                let names = names.map(|n| Tree::Str(n.into()));
                of("element", Tree::Array(names.collect()))
            }
        }
    }
}

/// The one name of the JSON form of a double of an expression that JSON has no number for:
/// `{"$double": "NaN"}`, whose text is that of the double in a document of a value.
pub(crate) const DOUBLE_TAG: &str = "$double";

/// The text of `x` in a document where JSON has no number for it.
fn double_name(x: f64) -> Option<&'static str> {
    match x {
        f64::INFINITY => Some("Infinity"),
        f64::NEG_INFINITY => Some("-Infinity"),
        x if x.is_nan() => Some("NaN"),
        _ => None,
    }
}

/// The double of `t`, the text under [`DOUBLE_TAG`].
pub(crate) fn named_double(t: &Tree) -> Option<Double> {
    let Tree::Str(name) = t else { return None };
    let of = [f64::INFINITY, f64::NEG_INFINITY, f64::NAN];
    of.into_iter()
        .find(|x| double_name(*x) == Some(name))
        .map(Double::value)
}

/// The key of a path in a document: `source` for a value of a workflow.
fn path_key(e: &Logic) -> &'static str {
    match e {
        Logic::Source(_) => "source",
        _ => "val",
    }
}

/// Writes a constant in R8's JSON form to a human-readable format, such as
/// JSON text, an integer as `{"$integer": n}` and a double as a plain number
/// in its shortest text, and in its kind to a host's form, such as R's lists. A double that
/// is not finite is `{"$double": "NaN"}` in both, since a host's reader of a declaration
/// takes finite numbers alone.
impl Serialize for Logic {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        Within(self, &[]).serialize(s)
    }
}

/// The JSON Pointer from a closure to its body, the second item of `closure`.
pub(crate) const CLOSURE_BODY: &str = "/closure/1";

/// The name of the element `x` in a document, within closures whose elements have the
/// names `around`; the one that the user gave outside its closure.
fn element_name<'a>(x: &'a Element, around: &'a [String]) -> &'a str {
    let given = around.iter().rev().nth(usize::from(x.depth()));
    given.map_or(x.name(), String::as_str)
}

/// An expression within closures whose elements have these names, the nearest last.
struct Within<'a>(&'a Logic, &'a [String]);

impl Serialize for Within<'_> {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        let Within(e, around) = *self;
        match e {
            Logic::Null => s.serialize_unit(),
            Logic::Bool(b) => s.serialize_bool(*b),
            Logic::Integer(i) if s.is_human_readable() => {
                let mut m = s.serialize_map(Some(1))?;
                m.serialize_entry(crate::semi_structured::INTEGER_TAG, i)?;
                m.end()
            }
            Logic::Integer(i) => s.serialize_i32(*i),
            Logic::Double(d) => match double_name(d.get()) {
                Some(name) => {
                    let mut m = s.serialize_map(Some(1))?;
                    m.serialize_entry(DOUBLE_TAG, name)?;
                    m.end()
                }
                None if s.is_human_readable() => Number::of_f64(d.get()).serialize(s),
                None => s.serialize_f64(d.get()),
            },
            Logic::String(t) => s.serialize_str(t),
            Logic::Array(items) => {
                let mut seq = s.serialize_seq(Some(items.len()))?;
                for x in items.iter() {
                    seq.serialize_element(&Within(x, around))?;
                }
                seq.end()
            }
            Logic::Path(path) | Logic::Source(path) => {
                let mut m = s.serialize_map(Some(1))?;
                m.serialize_entry(path_key(e), path.names())?;
                m.end()
            }
            Logic::Call { op, args } => {
                let mut m = s.serialize_map(Some(1))?;
                let args: Vec<Within> = args.iter().map(|x| Within(x, around)).collect();
                m.serialize_entry(op.as_str(), &args)?;
                m.end()
            }
            Logic::Closure(c) => {
                let name = document_name(c, around);
                let within = [around, std::slice::from_ref(&name)].concat();
                let mut m = s.serialize_map(Some(1))?;
                m.serialize_entry("closure", &(name, Within(c.body(), &within)))?;
                m.end()
            }
            Logic::Element(x) => {
                let mut names = vec![element_name(x, around)];
                names.extend(x.members().iter().map(|m| &**m));
                let mut m = s.serialize_map(Some(1))?;
                m.serialize_entry("element", &names)?;
                m.end()
            }
        }
    }
}

/// Reads the expression through [`crate::rules::read()`], its numbers in R8's
/// JSON form from a human-readable format and in their kinds from a host's
/// form ([`crate::semi_structured::untyped`]); a form outside the dialect is
/// an error that names the first refusal, its code, and its path.
impl<'de> Deserialize<'de> for Logic {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let tree = crate::semi_structured::untyped(d)?;
        crate::rules::read(&tree, "").map_err(|errors| {
            let e = &errors[0];
            de::Error::custom(format!(
                "{} [{} at {}]",
                e.message(&crate::problem::Neutral),
                e.code,
                e.path
            ))
        })
    }
}

#[cfg(feature = "schema")]
impl schemars::JsonSchema for Logic {
    fn schema_name() -> std::borrow::Cow<'static, str> {
        "Logic".into()
    }

    fn json_schema(g: &mut schemars::SchemaGenerator) -> schemars::Schema {
        let integer = g.subschema_for::<crate::semi_structured::IntegerForm>();
        schemars::json_schema!({
            "description": "A JSONLogic expression of the rule dialect. A constant is null, a logical, a string, an array, a double as a plain number, `{\"$double\": \"NaN\"}`, `{\"$double\": \"Infinity\"}`, or `{\"$double\": \"-Infinity\"}` for a double that JSON has no number for, or an integer as `{\"$integer\": n}`.",
            "anyOf": [
                integer,
                {"not": {"type": "object", "required": [crate::semi_structured::INTEGER_TAG]}}
            ]
        })
    }
}

#[cfg(test)]
mod tests {
    use super::{Logic, Operator};
    use crate::ir::{Closure, Spelling};

    fn call(op: Operator, args: Vec<Logic>) -> Logic {
        Logic::Call {
            op,
            args: args.into(),
        }
    }

    /// A subexpression is found by the positions of its operands, and named
    /// by its pointer: `[1, 0]` in `all(xs, sum(p) / n <= 1)`.
    #[test]
    fn a_subexpression_is_at_its_positions() {
        let field = |n: &str| Logic::String(n.into());
        let ratio = call(Operator::Div, vec![field("p"), field("n")]);
        let condition = call(Operator::Le, vec![ratio.clone(), Logic::Integer(1)]);
        let of_each = |body| Logic::Closure(Box::new(Closure::new(Spelling::Dot, body)));
        let all = call(Operator::All, vec![field("xs"), of_each(condition.clone())]);
        assert_eq!(all.at(&[]), Some(&all));
        assert_eq!(all.at(&[1]), Some(&condition));
        assert_eq!(all.at(&[1, 0]), Some(&ratio));
        assert_eq!(
            all.pointer(&[1, 0]).as_deref(),
            Some("/all/1/closure/1/<=/0")
        );
        assert_eq!(
            all.pointer(&[1, 0, 1]).as_deref(),
            Some("/all/1/closure/1/<=/0/~1/1")
        );
        // Past the operands, and below a constant.
        assert_eq!(all.at(&[2]), None);
        assert_eq!(all.at(&[1, 1, 0]), None);
        assert_eq!(all.pointer(&[1, 1, 0]), None);
    }

    /// The key of the remainder is `floor_mod`; JSONLogic's `%` is no key of
    /// the dialect.
    #[test]
    fn the_remainder_is_floor_mod() {
        assert_eq!(Operator::parse("%"), None);
        assert_eq!(Operator::parse("floor_mod"), Some(Operator::FloorMod));
    }
}
