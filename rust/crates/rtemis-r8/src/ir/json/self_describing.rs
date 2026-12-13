//! The form of a literal in the kinds that read without a declared type:
//! null, logical, integer, double, character, list, and map. The value of an
//! extension takes this form ([`SelfDescribing`]).
//!
//! A document holds the value in the JSON form of a value of `type_json()`:
//! an integer as `{"$integer": n}`, a plain number as a double, and an
//! object as a map in the code-point order of its names, read by
//! [`crate::semi_structured::literal`] and written by
//! [`crate::semi_structured::JsonNumbers`]. A host's form, such as R's
//! lists, holds each number in its kind: a whole number is an integer and a
//! number written with a fraction or an exponent a double
//! ([`Double::constant`]). In both, a whole number outside R8's integers,
//! and a value that nests deeper than [`MAX_NESTING`] levels, do not read.
//! spec: R8/class-system#typed-literals

use std::collections::BTreeMap;

use serde::{Deserialize, Deserializer, Serialize, Serializer};

use crate::ir::{Double, Literal, Number};
use crate::rules::INTEGER_MIN;
use crate::tree::{Exact, Tree};
use crate::validate::MAX_NESTING;

/// A literal in the kinds without a declared type, with the reader and the
/// writer of its JSON form.
#[derive(Debug, Clone, PartialEq)]
pub struct SelfDescribing(pub Literal);

/// Why a tree has no literal: the JSON Pointer of the place below the value,
/// and the message.
struct Refusal(String, String);

impl std::fmt::Display for Refusal {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self.0.as_str() {
            "" => f.write_str(&self.1),
            at => write!(f, "{} (at `{at}`)", self.1),
        }
    }
}

impl Refusal {
    /// The same refusal, within the value at the step `token`.
    fn within(mut self, token: &str) -> Self {
        self.0
            .insert_str(0, &format!("/{}", crate::problem::pointer_token(token)));
        self
    }
}

/// The literal of the tree `t`, at `depth` levels below the value.
fn literal(t: &Tree, depth: u32) -> Result<Literal, Refusal> {
    if depth > MAX_NESTING {
        let message = format!("the value nests deeper than {MAX_NESTING} levels");
        return Err(Refusal(String::new(), message));
    }
    Ok(match t {
        Tree::Null => Literal::Null,
        Tree::Bool(b) => Literal::Logical(*b),
        Tree::Num(n) => number(*n)?,
        Tree::Str(s) => Literal::Character(s.clone()),
        Tree::Array(xs) => Literal::List(
            (xs.iter().enumerate())
                .map(|(i, x)| literal(x, depth + 1).map_err(|e| e.within(&i.to_string())))
                .collect::<Result<_, _>>()?,
        ),
        // A document's value reads without runs ([`Exact`]); a run's item
        // `NA_real_` is `null`.
        Tree::Doubles(xs) => Literal::List(
            (xs.iter().enumerate())
                .map(|(i, &x)| match x.to_bits() == crate::abi::NA_DOUBLE_BITS {
                    true => Ok(Literal::Null),
                    false => number(Number::F64(x)).map_err(|e| e.within(&i.to_string())),
                })
                .collect::<Result<_, _>>()?,
        ),
        Tree::Object(m) => {
            let mut members = (m.iter())
                .map(|(k, x)| {
                    let l = literal(x, depth + 1).map_err(|e| e.within(k))?;
                    Ok((k.clone(), l))
                })
                .collect::<Result<Vec<_>, Refusal>>()?;
            members.sort_by(|a, b| a.0.cmp(&b.0));
            Literal::Map(members.into_boxed_slice())
        }
    })
}

/// The literal of the number `n`: an integer of R8 for a whole number, and
/// a double for a number written with a fraction or an exponent.
fn number(n: Number) -> Result<Literal, Refusal> {
    let whole = match n {
        Number::F64(x) => {
            return Double::constant(x)
                .map(Literal::Double)
                .map_err(|e| Refusal(String::new(), e.to_string()));
        }
        Number::I64(i) => i128::from(i),
        Number::U64(u) => i128::from(u),
    };
    match i32::try_from(whole) {
        Ok(i) if i >= INTEGER_MIN => Ok(Literal::Integer(i)),
        _ => Err(Refusal(
            String::new(),
            format!(
                "{whole} lies outside R8's integers, -2147483647 to 2147483647; \
                 write `{whole}.0`, a double, or the digits as a string"
            ),
        )),
    }
}

/// The tree of the literal `l`, which holds the kinds without a declared
/// type alone, in a host's form: each number in its kind.
fn tree(l: &Literal) -> Result<Tree, String> {
    Ok(match l {
        Literal::Null => Tree::Null,
        Literal::Logical(b) => Tree::Bool(*b),
        Literal::Integer(i) => Tree::Num(match u64::try_from(*i) {
            Ok(u) => Number::U64(u),
            Err(_) => Number::I64(i64::from(*i)),
        }),
        Literal::Double(d) => Tree::Num(Number::F64(d.get())),
        Literal::Character(s) => Tree::Str(s.clone()),
        Literal::List(xs) => Tree::Array(xs.iter().map(tree).collect::<Result<_, _>>()?),
        Literal::Map(m) => Tree::Object(
            (m.iter())
                .map(|(k, x)| Ok((k.clone(), tree(x)?)))
                .collect::<Result<_, String>>()?,
        ),
        other => {
            return Err(format!(
                "a value without a declared type holds null, a logical, a number, a string, \
                 a list, or a map, not {}",
                other.kind()
            ));
        }
    })
}

impl SelfDescribing {
    /// The literal of the tree `t` of a host's form, each number in its
    /// kind. An error is a whole number outside R8's integers, or a value
    /// that nests deeper than [`MAX_NESTING`] levels.
    pub fn of_tree(t: &Tree) -> Result<Literal, String> {
        literal(t, 0).map_err(|e| e.to_string())
    }

    /// The literal of the tree `t` of a document, in the JSON form of a
    /// value of `type_json()`. An error is the first refusal of
    /// [`crate::semi_structured::literal`], at its place below the value.
    pub fn of_json(t: &Tree) -> Result<Literal, String> {
        let node = crate::access::JsonOf::V(crate::tree::TreeRef::new(t));
        crate::semi_structured::literal(node, MAX_NESTING)
            .map_err(|e| Refusal(e.pointer(), e.reason.to_string()).to_string())
    }
}

/// The extensions of the IR of their forms.
pub(super) fn literals(m: BTreeMap<String, SelfDescribing>) -> BTreeMap<String, Literal> {
    m.into_iter().map(|(k, v)| (k, v.0)).collect()
}

/// The forms of the IR's extensions.
pub(super) fn forms(m: &BTreeMap<String, Literal>) -> BTreeMap<String, SelfDescribing> {
    (m.iter())
        .map(|(k, v)| (k.clone(), SelfDescribing(v.clone())))
        .collect()
}

/// Reads a document's JSON form from a human-readable format, such as JSON
/// text, and a host's form from another, such as R's lists, or inside
/// [`crate::semi_structured::in_host_form`].
impl<'de> Deserialize<'de> for SelfDescribing {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let json = crate::semi_structured::reads_json_form(&d);
        let t = Exact::deserialize(d)?.0;
        let read = if json {
            SelfDescribing::of_json(&t)
        } else {
            SelfDescribing::of_tree(&t)
        };
        read.map(SelfDescribing).map_err(serde::de::Error::custom)
    }
}

/// Writes a document's JSON form to a human-readable format, an integer as
/// `{"$integer": n}`, and a host's form to another
/// ([`crate::semi_structured::serialize_untyped`]).
impl Serialize for SelfDescribing {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        let t = tree(&self.0).map_err(serde::ser::Error::custom)?;
        crate::semi_structured::serialize_untyped(&t, s)
    }
}
