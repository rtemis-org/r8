//! The form of a literal in the kinds that read without a declared type:
//! null, logical, integer, double, character, list, and map. The value of an
//! extension takes this form ([`SelfDescribing`]). A read holds the value's
//! tree in the form it was read in, and the lowering builds its literal
//! ([`SelfDescribing::literal`]), so that a value without a literal is
//! `extension_value_invalid` at its place in the document.
//!
//! A document holds the value in the JSON form of a value of `type_semi_structured()`:
//! an integer as `{"$integer": n}`, a plain number as a double, and an
//! object as a map in the code-point order of its names, read by
//! [`crate::semi_structured::literal`] and written by
//! [`crate::semi_structured::JsonNumbers`]. A host's form, such as R's
//! lists, holds each number in its kind: a whole number is an integer and a
//! number written with a fraction or an exponent a double
//! ([`Double::constant`]). In both, a whole number outside R8's integers,
//! and a value that nests deeper than [`MAX_NESTING`] levels, do not read.
//! spec: R8/class-system#typed-literals

use std::borrow::Cow;
use std::collections::BTreeMap;

use serde::{Deserialize, Deserializer, Serialize, Serializer};

use crate::ir::{Double, Literal, Number};
use crate::rules::INTEGER_MIN;
use crate::tree::{Exact, Tree};
use crate::validate::MAX_NESTING;

/// A value in the kinds without a declared type, with the reader and the
/// writer of its JSON form.
#[derive(Debug, Clone, PartialEq)]
pub enum SelfDescribing {
    /// A tree as read: in R8's JSON form (`json`) or in a host's form.
    Read {
        /// The value's tree.
        tree: Tree,
        /// Whether the tree is in R8's JSON form.
        json: bool,
    },
    /// A literal, as a writer gives it.
    Literal(Literal),
}

/// Why a tree has no literal: the JSON Pointer of the place below the value,
/// and the message.
pub(super) struct Refusal(pub String, pub String);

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
            // A map whose only name is `$integer`, the JSON form of an
            // integer, and a map with an empty name hold no value.
            let reserved = crate::semi_structured::is_integer_form(m);
            if reserved || m.iter().any(|(k, _)| k.is_empty()) {
                let form = match reserved {
                    true => crate::semi_structured::reserved_form(),
                    false => crate::semi_structured::empty_name(),
                };
                let reason = crate::ir::literal::Reason::Form(form).to_string();
                return Err(Refusal(String::new(), reason));
            }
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

/// The literal of the tree `t` of a document, in the JSON form of a value
/// of `type_semi_structured()`, or the first refusal of
/// [`crate::semi_structured::literal`], at its place below the value. A
/// refusal of a tag's number, a fraction or a whole number beyond R8's
/// integers, suggests the number as a double.
fn of_json(t: &Tree) -> Result<Literal, Refusal> {
    let node = crate::access::JsonOf::V(crate::tree::TreeRef::new(t));
    crate::semi_structured::literal(node, MAX_NESTING).map_err(|e| {
        let at = e.pointer();
        let mut reason = e.reason.to_string();
        if at.ends_with(crate::semi_structured::TAG_SUFFIX)
            && let Some(Tree::Num(n)) = node_at(t, &at)
        {
            let plain = match n {
                Number::F64(x) => x.is_finite().then(|| format!("{x:?}")),
                Number::I64(i) => Some(i.to_string()),
                Number::U64(u) => Some(u.to_string()),
            };
            if let Some(plain) = plain {
                reason.push_str(&format!(" Write `{plain}`, a double."));
            }
        }
        Refusal(at, reason)
    })
}

/// The node of `t` at the JSON Pointer `at`.
fn node_at<'t>(t: &'t Tree, at: &str) -> Option<&'t Tree> {
    let mut node = t;
    for token in at.split('/').skip(1) {
        let token = token.replace("~1", "/").replace("~0", "~");
        node = match node {
            Tree::Object(m) => &m.iter().find(|(k, _)| **k == *token)?.1,
            Tree::Array(xs) => xs.get(token.parse::<usize>().ok()?)?,
            _ => return None,
        };
    }
    Some(node)
}

impl SelfDescribing {
    /// The literal of the tree `t` of a host's form, each number in its
    /// kind. An error is a whole number outside R8's integers, or a value
    /// that nests deeper than [`MAX_NESTING`] levels. The tests' entry to the
    /// read of a host's form.
    #[cfg(test)]
    pub(crate) fn of_tree(t: &Tree) -> Result<Literal, String> {
        literal(t, 0).map_err(|e| e.to_string())
    }

    /// The literal of the tree `t` of a document, in the JSON form of a
    /// value of `type_semi_structured()`. An error is the first refusal of
    /// [`crate::semi_structured::literal`], at its place below the value.
    pub fn of_json(t: &Tree) -> Result<Literal, String> {
        of_json(t).map_err(|e| e.to_string())
    }

    /// The literal of the value, or the refusal of its tree: the JSON
    /// Pointer of the place below the value, and the reason.
    pub(super) fn literal(self) -> Result<Literal, Refusal> {
        match self {
            SelfDescribing::Read { tree, json: true } => of_json(&tree),
            SelfDescribing::Read { tree, json: false } => literal(&tree, 0),
            SelfDescribing::Literal(l) => Ok(l),
        }
    }
}

/// The forms of the IR's extensions.
pub(super) fn forms(m: &BTreeMap<String, Literal>) -> BTreeMap<String, SelfDescribing> {
    (m.iter())
        .map(|(k, v)| (k.clone(), SelfDescribing::Literal(v.clone())))
        .collect()
}

/// Reads the tree of a document's JSON form from a human-readable format,
/// such as JSON text, and of a host's form from another, such as R's lists,
/// or inside [`crate::semi_structured::in_host_form`].
impl<'de> Deserialize<'de> for SelfDescribing {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let json = crate::semi_structured::reads_json_form(&d);
        let tree = crate::semi_structured::read_untyped(json, || Exact::deserialize(d))?.0;
        Ok(SelfDescribing::Read { tree, json })
    }
}

/// Writes a document's JSON form to a human-readable format, an integer as
/// `{"$integer": n}`, and a host's form to another
/// ([`crate::semi_structured::serialize_untyped`]); a tree as read is written
/// by its literal.
impl Serialize for SelfDescribing {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        let l = match self {
            SelfDescribing::Literal(l) => Cow::Borrowed(l),
            read => Cow::Owned(
                (read.clone().literal()).map_err(|e| serde::ser::Error::custom(e.to_string()))?,
            ),
        };
        let t = tree(&l).map_err(serde::ser::Error::custom)?;
        crate::semi_structured::serialize_untyped(&t, s)
    }
}
