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
//! first name `.x` is the element of an enclosing `all()` or `any()`, and
//! `.result` is the function's value in a guarantee (`ensures`). In R,
//! `val(x)` inside a rule is R's value of `x`, a constant, which R evaluates
//! before the IR is built; the document's `val` is a path alone.

use serde::de::{self, Deserializer};
use serde::ser::{SerializeMap, SerializeSeq, Serializer};
use serde::{Deserialize, Serialize};

use crate::ir::{Double, Number};
use crate::rules::read::{PathFound, ReadFault};
use crate::tree::Tree;

// An operator of the rule dialect, declared in `rtemis-r8-parser` so that
// r8's parser and the derive read the same operators.
pub use rtemis_r8_parser::Operator;

/// The path of a field or a column that a rule reads: its names in order,
/// at least one, each a column name ([`crate::name::is_column_name`]). The
/// first name `.x` is the element of an enclosing `all()` or `any()`, which
/// the compiler of rules resolves by scope; a column named `.x` is read
/// outside a quantifier and shadowed inside one. One path has one value, so
/// two paths are `==` exactly where their names are. The first name `.result`
/// is the function's value in a guarantee ([`FieldPath::starts_at_result`]).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct FieldPath(Box<[Box<str>]>);

/// The name of a function's value in its guarantees, which no parameter takes.
pub(crate) const RESULT: &str = ".result";

/// The mark before the names of a session's value in a message
/// ([`FieldPath::session`]).
const SESSION: &str = "$session";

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

    /// The path `.x`, the element of an enclosing `all()` or `any()`.
    pub(crate) fn element() -> FieldPath {
        FieldPath(Box::new([".x".into()]))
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

    /// The names, in order.
    pub fn names(&self) -> &[Box<str>] {
        &self.0
    }

    /// The path of the first `n` names, at least one: the value of which the next
    /// name is a field.
    pub(crate) fn first_names(&self, n: usize) -> FieldPath {
        FieldPath(self.0[..n.max(1)].into())
    }

    /// The first name, the field, the column, `.x`, or `.result`.
    pub fn first(&self) -> &str {
        &self.0[0]
    }

    /// Whether the first name is `.x`, the element of an enclosing `all()` or
    /// `any()`.
    pub fn starts_at_element(&self) -> bool {
        self.first() == ".x"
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
    /// A double, finite ([`Double::constant`]).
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
}

impl Logic {
    /// The subexpression at `positions`, each the position of an operand from
    /// 0, from the expression down: `[0]` is `sum(p)` in `sum(p) <= 1`, and
    /// `[1, 0]` the left operand of the condition of an `all()`; `None` where
    /// a position is past the operands or below a constant.
    pub fn at(&self, positions: &[usize]) -> Option<&Logic> {
        positions.iter().try_fold(self, |e, &i| match e {
            Logic::Call { args, .. } => args.get(i),
            _ => None,
        })
    }

    /// Whether the expression is a constant: a literal, an array of constants,
    /// or an operation of constants alone, such as `paste0("avg_", "x")`. An
    /// operation without operands, such as `n()`, reads the rows.
    pub fn is_constant(&self) -> bool {
        match self {
            Logic::Path(_) => false,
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
        match self {
            Logic::Null => Tree::Null,
            Logic::Bool(b) => Tree::Bool(*b),
            Logic::Integer(i) => Tree::Num(match u64::try_from(*i) {
                Ok(u) => Number::U64(u),
                Err(_) => Number::I64(i64::from(*i)),
            }),
            Logic::Double(d) => Tree::Num(Number::F64(d.get())),
            Logic::String(s) => Tree::Str(s.clone()),
            Logic::Array(items) => Tree::Array(items.iter().map(Logic::to_tree).collect()),
            Logic::Path(p) => Tree::Object(Box::new([(
                "val".into(),
                Tree::Array(p.names().iter().map(|n| Tree::Str(n.clone())).collect()),
            )])),
            Logic::Call { op, args } => Tree::Object(Box::new([(
                op.as_str().into(),
                Tree::Array(args.iter().map(Logic::to_tree).collect()),
            )])),
        }
    }
}

/// Writes a constant in R8's JSON form to a human-readable format, such as
/// JSON text, an integer as `{"$integer": n}` and a double as a plain number
/// in its shortest text, and in its kind to a host's form, such as R's lists.
impl Serialize for Logic {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        match self {
            Logic::Null => s.serialize_unit(),
            Logic::Bool(b) => s.serialize_bool(*b),
            Logic::Integer(i) if s.is_human_readable() => {
                let mut m = s.serialize_map(Some(1))?;
                m.serialize_entry(crate::semi_structured::INTEGER_TAG, i)?;
                m.end()
            }
            Logic::Integer(i) => s.serialize_i32(*i),
            Logic::Double(d) if s.is_human_readable() => Number::of_f64(d.get()).serialize(s),
            Logic::Double(d) => s.serialize_f64(d.get()),
            Logic::String(t) => s.serialize_str(t),
            Logic::Array(items) => {
                let mut seq = s.serialize_seq(Some(items.len()))?;
                for x in items.iter() {
                    seq.serialize_element(x)?;
                }
                seq.end()
            }
            Logic::Path(path) => {
                let mut m = s.serialize_map(Some(1))?;
                m.serialize_entry("val", path.names())?;
                m.end()
            }
            Logic::Call { op, args } => {
                let mut m = s.serialize_map(Some(1))?;
                m.serialize_entry(op.as_str(), &**args)?;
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
            "description": "A JSONLogic expression of the rule dialect. A constant is null, a logical, a string, an array, a double as a plain number, or an integer as `{\"$integer\": n}`.",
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
        let all = call(Operator::All, vec![field("xs"), condition.clone()]);
        assert_eq!(all.at(&[]), Some(&all));
        assert_eq!(all.at(&[1]), Some(&condition));
        assert_eq!(all.at(&[1, 0]), Some(&ratio));
        assert_eq!(all.pointer(&[1, 0]).as_deref(), Some("/all/1/<=/0"));
        assert_eq!(all.pointer(&[1, 0, 1]).as_deref(), Some("/all/1/<=/0/~1/1"));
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
