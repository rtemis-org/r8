//! The values of `type_json()`: the seven kinds of a value without a
//! declared type, read through the typed view of a host's form
//! ([`Access::semi_structured`], [`SemiNode`]).
//!
//! A value is null, a logical, an integer of R8's domain, a finite double, a
//! string, a list of values, or a map of distinct, non-empty names, each with
//! a value. An integer and a double are two kinds: `list(n = 12L)` and
//! `list(n = 12)` are two values with two hashes. The stored form holds the
//! names of each map in code-point order and `-0` as `0`. A map whose only
//! name is `$integer` is refused (`map_name_reserved`), since its JSON form
//! is the JSON form of an integer.
//!
//! [`literal`] builds a value's [`Literal`]; [`tagged_integer`] reads the
//! JSON form of an integer, `{"$integer": n}`, in a document; and
//! [`check_literal`] checks the names of a literal that a `.r8d` file holds.
//! The validator, the content hash, and the writer of documents walk the
//! nodes in their own modules.
//!
//! spec: R8/class-system#free-form-values

use std::borrow::Cow;

use crate::access::{Access, Form, Read, SemiNode, out_of_range};
use crate::ir::literal::{Reason, Step};
use crate::ir::{Double, Literal, LiteralError};
use crate::problem::Problem;
use crate::rules::Shown;

/// The one name of the JSON form of an integer, `{"$integer": n}`.
pub const INTEGER_TAG: &str = "$integer";

/// The JSON Pointer suffix of the member that holds the integer.
const TAG_SUFFIX: &str = "/$integer";

/// The integer of `{"$integer": n}`, read from `v`, the handle of `n`: a
/// whole number of R8's integers, -2147483647 to 2147483647. A fraction is
/// refused as `not_integer`, a whole number beyond the domain as
/// `out_of_range`, and another kind as `type_mismatch`, each at the member.
pub fn tagged_integer<'a, A: Access<'a>>(v: A) -> Read<i32> {
    let x = v.integer().map_err(|f| f.at(TAG_SUFFIX))?;
    match i32::try_from(x) {
        Ok(x) if x != i32::MIN => Ok(x),
        _ => Err(out_of_range(Shown::Number(x.to_string())).at(TAG_SUFFIX)),
    }
}

/// Whether a map of these entries is the JSON form of an integer: its one
/// name is `$integer`.
pub fn is_integer_form<K: AsRef<str>, T>(entries: &[(K, T)]) -> bool {
    matches!(entries, [(k, _)] if k.as_ref() == INTEGER_TAG)
}

/// The refusal of a map whose only name is `$integer`
/// (`map_name_reserved`): the problem, the map as found, and the suggestion.
pub fn reserved_name() -> (Problem, Shown, String) {
    (
        Problem::ReservedName {
            name: INTEGER_TAG.to_string(),
        },
        Shown::Kind(format!("a map whose only name is `{INTEGER_TAG}`")),
        format!("give the member a name other than `{INTEGER_TAG}`"),
    )
}

/// [`reserved_name`] as the problem of a host form.
fn reserved_form() -> Form {
    let (problem, found, _) = reserved_name();
    Form::problem("map_name_reserved", problem, Some(found))
}

/// The literal of a value of `type_json()` in a host's form, whose lists and
/// maps nest at most `levels` deep: `-0` held as `0`, and the names of each
/// map in code-point order. A node outside the seven kinds, a map of an
/// empty or a repeated name, and a map whose only name is `$integer` are
/// refused at their place.
pub fn literal<'a, A: Access<'a>>(v: A, levels: u32) -> Result<Literal, LiteralError> {
    Ok(match v.semi_structured()? {
        SemiNode::Null => Literal::Null,
        SemiNode::Logical(b) => Literal::Logical(b),
        SemiNode::Integer(x) => Literal::Integer(x),
        SemiNode::Double(x) => Literal::Double(Double::constant(x).map_err(Reason::Constant)?),
        SemiNode::Character(s) => Literal::Character(s.into()),
        SemiNode::List(n) => {
            if levels == 0 {
                return Err(Reason::TooDeep.into());
            }
            Literal::List(
                (0..n)
                    .map(|i| literal(v.item(i), levels - 1).map_err(|e| e.within(Step::Item(i))))
                    .collect::<Result<_, _>>()?,
            )
        }
        SemiNode::Map(entries) => {
            if levels == 0 {
                return Err(Reason::TooDeep.into());
            }
            if is_integer_form(&entries) {
                return Err(reserved_form().into());
            }
            let mut members = entries
                .into_iter()
                .map(|(k, x)| {
                    let name: Box<str> = k.into();
                    if name.is_empty() {
                        return Err(LiteralError::from(empty_name()));
                    }
                    let l =
                        literal(x, levels - 1).map_err(|e| e.within(Step::Member(name.clone())))?;
                    Ok((name, l))
                })
                .collect::<Result<Vec<_>, LiteralError>>()?;
            members.sort_by(|a, b| a.0.cmp(&b.0));
            if let Some(w) = members.windows(2).find(|w| w[0].0 == w[1].0) {
                return Err(Reason::RepeatedKey(w[0].0.clone()).into());
            }
            Literal::Map(members.into_boxed_slice())
        }
    })
}

/// The extensions of a field in a host's form: a map whose names are
/// distinct and non-empty, each with a value of `type_json()`, or an empty
/// list, which holds none. Another value is refused (`type_mismatch`), and a
/// value of an extension as [`literal`] refuses it, at its place.
/// spec: R8/class-system#free-form-values
pub fn extensions<'a, A: Access<'a>>(
    v: A,
) -> Result<std::collections::BTreeMap<String, Literal>, LiteralError> {
    match literal(v, crate::validate::MAX_NESTING + 1)? {
        Literal::Map(m) => Ok(m
            .into_vec()
            .into_iter()
            .map(|(k, x)| (k.into(), x))
            .collect()),
        Literal::List(xs) if xs.is_empty() => Ok(Default::default()),
        other => Err(Form::mismatch("a named list of extensions", other.kind()).into()),
    }
}

/// The problem of an empty name of a map (`invalid_key`).
fn empty_name() -> Form {
    Form::problem("invalid_key", Problem::NonEmptyKey, None)
}

/// Whether `l`, the literal that a `.r8d` file holds for a value of
/// `type_json()`, read in the one encoding of the seven kinds
/// ([`crate::record`]), is a value of the type: the names of each map
/// non-empty and other than `$integer` alone. The first departure, as a
/// sentence, where it is not.
pub fn check_literal(l: &Literal) -> Result<(), String> {
    match l {
        Literal::List(xs) => xs.iter().try_for_each(check_literal),
        Literal::Map(m) => {
            if is_integer_form(m) {
                return Err(format!("holds a map whose only name is `{INTEGER_TAG}`"));
            }
            if m.iter().any(|(k, _)| k.is_empty()) {
                return Err("holds a map with an empty name".to_string());
            }
            m.iter().try_for_each(|(_, x)| check_literal(x))
        }
        _ => Ok(()),
    }
}

/// The node of `l`, a literal of the seven kinds, for
/// [`crate::ir::LiteralRef`]: a double that is not finite and a literal of a
/// declared type are refused (`not_json`).
pub(crate) fn literal_node<'a, A>(
    l: &'a Literal,
    item: impl Fn(&'a Literal) -> A,
) -> Read<SemiNode<'a, A>> {
    Ok(match l {
        Literal::Null => SemiNode::Null,
        Literal::Logical(b) => SemiNode::Logical(*b),
        Literal::Integer(x) => SemiNode::Integer(*x),
        Literal::Double(d) if d.get().is_finite() => SemiNode::Double(d.get()),
        Literal::Double(_) => {
            return Err(Form::new(
                "not_json",
                "a NaN or an infinity is no value of type_json()",
            ));
        }
        Literal::Character(s) => SemiNode::Character(Cow::Borrowed(s)),
        Literal::List(xs) => SemiNode::List(xs.len()),
        Literal::Map(m) => SemiNode::Map(
            m.iter()
                .map(|(k, x)| (Cow::Borrowed(&**k), item(x)))
                .collect(),
        ),
        other => return Err(kind_refusal(other)),
    })
}

/// `not_json`: `l`, a literal of a declared type, such as a date, is no
/// node of a value of `type_json()`.
pub fn kind_refusal(l: &Literal) -> Form {
    Form::new(
        "not_json",
        format!("{} is no value of type_json()", l.kind()),
    )
}

#[cfg(test)]
mod tests;
