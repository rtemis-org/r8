//! The form of a literal in the kinds that read without a declared type:
//! null, logical, integer, double, character, list, and map. The value of an
//! extension takes this form ([`SelfDescribing`]).
//!
//! A whole number is an integer and a number written with a fraction or an
//! exponent a double ([`Double::constant`]), as a rule's constant is, so `1`
//! and `1.0` are two values; an object is a map in the code-point order of
//! its names; and the writer writes each literal back as the reader read it.
//! A whole number outside R8's integers, and a value that nests deeper than
//! [`MAX_NESTING`] levels, do not read. The reading of a `type_json()`
//! value, whose numbers are each a double, is another function
//! (`ir/literal/json.rs`).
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

/// The JSON form of the literal `l`, which holds the kinds without a
/// declared type alone.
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
    /// The literal of the tree `t` of a document, its numbers as written.
    /// An error is a whole number outside R8's integers, or a value that
    /// nests deeper than [`MAX_NESTING`] levels.
    pub fn of_tree(t: &Tree) -> Result<Literal, String> {
        literal(t, 0).map_err(|e| e.to_string())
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

impl<'de> Deserialize<'de> for SelfDescribing {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let t = Exact::deserialize(d)?.0;
        SelfDescribing::of_tree(&t)
            .map(SelfDescribing)
            .map_err(serde::de::Error::custom)
    }
}

impl Serialize for SelfDescribing {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        tree(&self.0)
            .map_err(serde::ser::Error::custom)?
            .serialize(s)
    }
}
