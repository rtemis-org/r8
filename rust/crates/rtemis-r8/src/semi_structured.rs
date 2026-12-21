//! The values of `type_semi_structured()`: the seven kinds of a value without a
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
//! [`SemiStructured`] is the Rust type of `type_semi_structured()`, a
//! [`Literal`] of the seven kinds in the stored form. [`literal`] builds a
//! value's [`Literal`] from a host's form; [`tagged_integer`] reads the
//! JSON form of an integer, `{"$integer": n}`, in a document; and
//! [`check_literal`] checks the names of a literal that a `.r8d` file holds.
//! The validator, the content hash, and the writer of documents walk the
//! nodes in their own modules.
//!
//! The same JSON form holds every number whose kind no declared type
//! decides: a rule's constant and an extension's value as well.
//! [`read_json_numbers`] reads a document's tree there, each plain number a
//! double; [`JsonNumbers`] writes a host's tree there; and [`untyped`] and
//! [`serialize_untyped`] choose between R8's JSON form and a host's form,
//! which keeps each number's kind, by the format's
//! [`serde::Serializer::is_human_readable`] and, for a host's deserializer,
//! by [`in_host_form`] and [`in_json_form`].
//!
//! spec: R8/class-system#free-form-values

use std::borrow::Cow;
use std::cell::Cell;

use serde::ser::{SerializeMap, SerializeSeq};
use serde::{Deserialize, Deserializer, Serialize, Serializer};

use crate::access::{Access, Form, Read, SemiNode, out_of_range};
use crate::ir::literal::{Reason, Step};
use crate::ir::{Double, Literal, LiteralError, Number};
use crate::problem::Problem;
use crate::rules::Shown;
use crate::tree::{Exact, Tree};

/// The one name of the JSON form of an integer, `{"$integer": n}`.
pub const INTEGER_TAG: &str = "$integer";

/// The JSON Pointer suffix of the member that holds the integer.
pub(crate) const TAG_SUFFIX: &str = "/$integer";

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
/// (`map_name_reserved`): the problem, whose remedy is another name
/// ([`crate::problem::reserved_name_remedy`]), and the map as found.
pub fn reserved_name() -> (Problem, Shown) {
    (
        Problem::ReservedName {
            name: INTEGER_TAG.to_string(),
        },
        Shown::Kind(format!("a map whose only name is `{INTEGER_TAG}`")),
    )
}

/// [`reserved_name`] as the problem of a host form.
pub(crate) fn reserved_form() -> Form {
    let (problem, found) = reserved_name();
    Form::problem("map_name_reserved", problem, Some(found))
}

/// The literal of a value of `type_semi_structured()` in a host's form, whose lists and
/// maps nest at most `levels` deep: `-0` held as `0`, and the names of each
/// map in code-point order. A node outside the seven kinds, an integer
/// outside R8's domain (R's `NA_integer_` among them), a map of an empty or
/// a repeated name, and a map whose only name is `$integer` are refused at
/// their place.
pub fn literal<'a, A: Access<'a>>(v: A, levels: u32) -> Result<Literal, LiteralError> {
    Ok(match v.semi_structured()? {
        SemiNode::Null => Literal::Null,
        SemiNode::Logical(b) => Literal::Logical(b),
        SemiNode::Integer(x) => Literal::Integer(integer(x)?),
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

/// `x`, an integer of a host's form, where it is one of R8's integers;
/// `i32::MIN`, R's `NA_integer_`, is refused.
fn integer(x: i32) -> Result<i32, LiteralError> {
    if x == i32::MIN {
        Err(Reason::IntegerRange(i64::from(x)).into())
    } else {
        Ok(x)
    }
}

/// A value of `type_semi_structured()`: a [`Literal`] of the seven kinds in
/// the stored form, which [`TryFrom<Literal>`] checks. A list and a map nest
/// at most [`crate::validate::MAX_NESTING`] levels; an integer is one of R8's
/// integers, -2147483647 to 2147483647; a double is finite, and `-0.0` is
/// held as `0.0`; the names of each map are non-empty, distinct, and in
/// code-point order, as given, and a map whose only name is `$integer` is
/// refused.
/// spec: R8/class-system#free-form-values
#[derive(Debug, Clone, PartialEq)]
pub struct SemiStructured(Literal);

impl SemiStructured {
    /// The value's literal.
    pub fn as_literal(&self) -> &Literal {
        &self.0
    }

    /// The value's literal, owned.
    pub fn into_literal(self) -> Literal {
        self.0
    }
}

impl AsRef<Literal> for SemiStructured {
    fn as_ref(&self) -> &Literal {
        &self.0
    }
}

impl TryFrom<Literal> for SemiStructured {
    type Error = LiteralError;

    /// The value of `l` where `l` is a value of `type_semi_structured()` in
    /// the stored form; the first departure, at its place, where it is not.
    fn try_from(mut l: Literal) -> Result<Self, LiteralError> {
        stored(&mut l, crate::validate::MAX_NESTING)?;
        Ok(SemiStructured(l))
    }
}

/// Checks that `l`, nesting at most `levels` deep, is a value of
/// `type_semi_structured()` in the stored form, and writes each `-0.0` as
/// `0.0`.
fn stored(l: &mut Literal, levels: u32) -> Result<(), LiteralError> {
    match l {
        Literal::Null | Literal::Logical(_) | Literal::Character(_) => {}
        Literal::Integer(x) => {
            integer(*x)?;
        }
        Literal::Double(d) => *d = Double::constant(d.get()).map_err(Reason::Constant)?,
        Literal::List(xs) => {
            if levels == 0 {
                return Err(Reason::TooDeep.into());
            }
            for (i, x) in xs.iter_mut().enumerate() {
                stored(x, levels - 1).map_err(|e| e.within(Step::Item(i)))?;
            }
        }
        Literal::Map(m) => {
            if levels == 0 {
                return Err(Reason::TooDeep.into());
            }
            if is_integer_form(m) {
                return Err(reserved_form().into());
            }
            if m.iter().any(|(k, _)| k.is_empty()) {
                return Err(empty_name().into());
            }
            for w in m.windows(2) {
                if w[0].0 == w[1].0 {
                    return Err(Reason::RepeatedKey(w[0].0.clone()).into());
                }
                if w[0].0 > w[1].0 {
                    return Err(Reason::KeysOutOfOrder {
                        first: w[0].0.clone(),
                        second: w[1].0.clone(),
                    }
                    .into());
                }
            }
            for (k, x) in m.iter_mut() {
                stored(x, levels - 1).map_err(|e| e.within(Step::Member(k.clone())))?;
            }
        }
        other => return Err(kind_refusal(other).into()),
    }
    Ok(())
}

/// The extensions of a field in a host's form: a map whose names are
/// distinct and non-empty, each with a value of `type_semi_structured()`, or an empty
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
        other => {
            Err(Form::mismatch(crate::problem::ValueKind::Extensions, None, other.kind()).into())
        }
    }
}

/// The extensions of a host's declaration, `v`, read as [`extensions`]
/// reads them, each value validated as a value of `type_semi_structured()` against
/// `lookup`, so that a value of a host's class, such as R's `Date` or
/// factor, is refused as a field of that type refuses it. The refusal of one
/// extension's value is `extension_value_invalid` at `{path}/{key}` and the
/// pointer within the value, its sentence in the syntax `s`; the refusal of
/// the extensions themselves, such as an unnamed list, is `declaration_not_read`
/// at `path`.
/// spec: R8/class-system#free-form-values
pub fn host_extensions<'a, A: Access<'a>>(
    v: A,
    path: &str,
    lookup: &dyn crate::rules::TypeLookup,
    s: &dyn crate::problem::Syntax,
) -> Result<std::collections::BTreeMap<String, Literal>, crate::ir::DeclError> {
    let refusal = |within: &str, key: Option<&str>, why: String| {
        let at = format!("{path}{within}");
        match key {
            Some(key) => crate::ir::extension_value_invalid_error(&at, key, &why),
            None => crate::ir::DeclError {
                code: "declaration_not_read",
                path: at,
                message: why,
                fault: None,
                kind: None,
            },
        }
    };
    let read = extensions(v).map_err(|e| {
        let key = match e.path.first() {
            Some(Step::Member(k)) => Some(&**k),
            _ => None,
        };
        refusal(&e.pointer(), key, e.message_in(s))
    })?;
    let mut cache = crate::validate::RuleCache::new();
    let errors = crate::validate::validate_field_access(
        v,
        &crate::ir::FieldType::SemiStructured,
        lookup,
        &mut cache,
    );
    if let Some(e) = errors.into_iter().next() {
        let key = read.keys().find(|k| {
            let token = format!("/{}", crate::problem::pointer_token(k));
            e.path == token || e.path.starts_with(&format!("{token}/"))
        });
        let within = e
            .segments
            .get(usize::from(key.is_some())..)
            .unwrap_or_default();
        let why = e
            .sentence_at(within, s)
            .unwrap_or_else(|| e.message.clone());
        return Err(refusal(&e.path, key.map(String::as_str), why));
    }
    Ok(read)
}

/// The problem of an empty name of a map (`invalid_key`).
pub(crate) fn empty_name() -> Form {
    Form::problem("invalid_key", Problem::NonEmptyKey, None)
}

/// Whether `l`, the literal that a `.r8d` file holds for a value of
/// `type_semi_structured()`, read in the one encoding of the seven kinds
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
/// declared type are refused (`not_semi_structured`).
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
                "not_semi_structured",
                "a NaN or an infinity is no value of type_semi_structured()",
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

/// `not_semi_structured`: `l`, a literal of a declared type, such as a date, is no
/// node of a value of `type_semi_structured()`.
pub fn kind_refusal(l: &Literal) -> Form {
    Form::new(
        "not_semi_structured",
        format!("{} is no value of type_semi_structured()", l.kind()),
    )
}

/// Reads the numbers of `t`, a document's tree at a place where no declared
/// type decides a number's kind, from R8's JSON form into their kinds, the
/// form of a host's tree: a plain number is a double, `10`, `10.0`, and
/// `1e1` alike, and `{"$integer": n}` is the integer `n` where `n` is a whole
/// number of R8's integers, written `10` or `10.0`. Another object whose
/// only name is `$integer` stays as it is, for the reader of the place to
/// refuse.
/// spec: R8/class-system#ir-document
pub fn read_json_numbers(t: &mut Tree) {
    match t {
        Tree::Num(n) => *n = Number::F64(n.as_f64()),
        Tree::Array(items) => items.iter_mut().for_each(read_json_numbers),
        Tree::Object(m) if is_integer_form(m) => {
            if let Some(i) = tag_member(&m[0].1) {
                *t = Tree::Num(Number::I64(i64::from(i)));
            }
        }
        Tree::Object(m) => m.iter_mut().for_each(|(_, x)| read_json_numbers(x)),
        Tree::Null | Tree::Bool(_) | Tree::Str(_) | Tree::Doubles(_) => {}
    }
}

/// The integer of the member `n` of `{"$integer": n}`: a whole number from
/// -2147483647 to 2147483647, which [`crate::rules::read()`] reads as well.
pub(crate) fn tag_member(n: &Tree) -> Option<i32> {
    let Tree::Num(n) = n else { return None };
    let x = n.as_f64();
    let whole = x.fract() == 0.0 && x.abs() <= f64::from(i32::MAX);
    whole.then_some(x as i32)
}

/// A host's tree at a place where no declared type decides a number's kind,
/// written in R8's JSON form: an integer as `{"$integer": n}`, and a double
/// as a plain number in the shortest text that reads back to it
/// ([`Number::of_f64`]).
/// spec: R8/class-system#ir-document
pub struct JsonNumbers<'a>(pub &'a Tree);

impl Serialize for JsonNumbers<'_> {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        match self.0 {
            Tree::Num(Number::F64(x)) => Number::of_f64(*x).serialize(s),
            Tree::Num(n) => {
                let mut m = s.serialize_map(Some(1))?;
                m.serialize_entry(INTEGER_TAG, n)?;
                m.end()
            }
            Tree::Array(items) => {
                let mut q = s.serialize_seq(Some(items.len()))?;
                for x in items.iter() {
                    q.serialize_element(&JsonNumbers(x))?;
                }
                q.end()
            }
            Tree::Doubles(xs) => {
                let mut q = s.serialize_seq(Some(xs.len()))?;
                for &x in xs.iter() {
                    if x.to_bits() == crate::abi::NA_DOUBLE_BITS {
                        q.serialize_element(&())?;
                    } else {
                        q.serialize_element(&Number::of_f64(x))?;
                    }
                }
                q.end()
            }
            Tree::Object(members) => {
                let mut m = s.serialize_map(Some(members.len()))?;
                for (k, x) in members.iter() {
                    m.serialize_entry(&**k, &JsonNumbers(x))?;
                }
                m.end()
            }
            Tree::Null | Tree::Bool(_) | Tree::Str(_) => self.0.serialize(s),
        }
    }
}

/// Writes `t`, a host's tree at a place where no declared type decides a
/// number's kind: in R8's JSON form ([`JsonNumbers`]) to a human-readable
/// format, such as JSON text or a `serde_json::Value`, and as it is to a
/// host's form, such as R's lists, whose integer and double are two kinds.
/// spec: R8/class-system#ir-document
pub fn serialize_untyped<S: Serializer>(t: &Tree, s: S) -> Result<S::Ok, S::Error> {
    if s.is_human_readable() {
        JsonNumbers(t).serialize(s)
    } else {
        t.serialize(s)
    }
}

/// [`serialize_untyped`] of an optional tree.
pub fn serialize_untyped_option<S: Serializer>(t: &Option<Tree>, s: S) -> Result<S::Ok, S::Error> {
    match t {
        Some(t) => serialize_untyped(t, s),
        None => s.serialize_none(),
    }
}

thread_local! {
    /// Whether this thread reads in a host's form: inside [`in_host_form`]
    /// and outside an inner [`in_json_form`].
    static HOST_FORM: Cell<bool> = const { Cell::new(false) };
    /// Whether this thread reads a host's tree at a place where no declared
    /// type decides a number's kind ([`untyped`], [`untyped_option`], an
    /// extension's value).
    static UNTYPED_HOST: Cell<bool> = const { Cell::new(false) };
    /// Whether the trees that this thread builds take R8's JSON form into a
    /// host's kinds: inside [`in_json_form`] within an untyped read of a
    /// host's form ([`json_numbers`]).
    static JSON_NUMBERS: Cell<bool> = const { Cell::new(false) };
}

/// Runs `read` with `flag` set to `on`, and restores its enclosing value when
/// `read` returns or unwinds.
fn scoped<T>(
    flag: &'static std::thread::LocalKey<Cell<bool>>,
    on: bool,
    read: impl FnOnce() -> T,
) -> T {
    struct Restore(&'static std::thread::LocalKey<Cell<bool>>, bool);
    impl Drop for Restore {
        fn drop(&mut self) {
            self.0.with(|h| h.set(self.1));
        }
    }
    let _restore = Restore(flag, flag.with(|h| h.replace(on)));
    read()
}

/// Runs `read`, a host's deserialization, such as of R's lists, with every
/// number without a declared type read in the host's form: each keeps the
/// kind that the host's deserializer gives it. serde reads the members of an
/// internally tagged enum, such as a type's form, which `kind` tags, from a
/// buffer whose `is_human_readable()` is `true` whatever the deserializer
/// that filled it; the scope keeps a host's numbers in their kinds there.
/// Every reader of JSON text inside the scope runs in [`in_json_form`].
/// spec: R8/class-system#ir-document
pub fn in_host_form<T>(read: impl FnOnce() -> T) -> T {
    scoped(&HOST_FORM, true, read)
}

/// Runs `read`, a reader of JSON text, such as the text of R's `json_ir()`
/// inside a host's deserialization, with every number without a declared
/// type read in R8's JSON form: a plain number is a double and
/// `{"$integer": n}` an integer, inside an enclosing [`in_host_form`] as
/// well. Where the text stands at a place without a declared type of a
/// host's tree, the tree that the text builds takes the host's kinds of
/// those numbers (`json_numbers()`), each plain number a double and each
/// tag an integer.
/// spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type
pub fn in_json_form<T>(read: impl FnOnce() -> T) -> T {
    let numbers = UNTYPED_HOST.with(Cell::get);
    scoped(&HOST_FORM, false, || {
        scoped(&JSON_NUMBERS, numbers, || {
            scoped(&UNTYPED_HOST, false, read)
        })
    })
}

/// Whether a tree built on this thread takes R8's JSON form into a host's
/// kinds ([`in_json_form`]): each number a double, and an object of
/// `$integer` alone whose member [`tag_member`] reads an integer.
pub(crate) fn json_numbers() -> bool {
    JSON_NUMBERS.with(Cell::get)
}

/// Runs `read`, the read of a tree at a place where no declared type decides
/// a number's kind, in R8's JSON form (`json`) or in a host's form.
pub(crate) fn read_untyped<T>(json: bool, read: impl FnOnce() -> T) -> T {
    if json {
        read()
    } else {
        scoped(&UNTYPED_HOST, true, read)
    }
}

/// Whether `d` reads a number without a declared type in R8's JSON form: a
/// human-readable format, such as JSON text, outside [`in_host_form`] or
/// inside an inner [`in_json_form`].
pub fn reads_json_form<'de, D: Deserializer<'de>>(d: &D) -> bool {
    d.is_human_readable() && !HOST_FORM.with(Cell::get)
}

/// The tree at a place where no declared type decides a number's kind, read
/// from `d`: R8's JSON form ([`reads_json_form`]) through
/// [`read_json_numbers`], and a host's form, such as R's lists, with each
/// number's kind as the host holds it.
/// spec: R8/class-system#ir-document
pub fn untyped<'de, D: Deserializer<'de>>(d: D) -> Result<Tree, D::Error> {
    let json = reads_json_form(&d);
    let mut t = read_untyped(json, || Exact::deserialize(d))?.0;
    if json {
        read_json_numbers(&mut t);
    }
    Ok(t)
}

/// [`untyped`] of an optional tree.
pub fn untyped_option<'de, D: Deserializer<'de>>(d: D) -> Result<Option<Tree>, D::Error> {
    let json = reads_json_form(&d);
    let mut t = read_untyped(json, || Option::<Exact>::deserialize(d))?.map(|e| e.0);
    if json && let Some(t) = &mut t {
        read_json_numbers(t);
    }
    Ok(t)
}

/// The JSON Schema of R8's JSON form of an integer where no declared type
/// decides a number's kind: `{"$integer": n}`, n a whole number of R8's
/// integers. The IR document's schema defines it once, as `Integer`.
/// spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type
#[cfg(feature = "schema")]
pub struct IntegerForm;

#[cfg(feature = "schema")]
impl schemars::JsonSchema for IntegerForm {
    fn schema_name() -> Cow<'static, str> {
        "Integer".into()
    }

    fn json_schema(_: &mut schemars::SchemaGenerator) -> schemars::Schema {
        schemars::json_schema!({
            "description": "An integer where no declared type decides a number's kind, `{\"$integer\": n}`; a plain number there is a double.",
            "type": "object",
            "properties": {INTEGER_TAG: {
                "type": "integer",
                "minimum": crate::rules::INTEGER_MIN,
                "maximum": i32::MAX
            }},
            "required": [INTEGER_TAG],
            "additionalProperties": false
        })
    }
}

/// The JSON Schema of a value in the kinds without a declared type, such as
/// an extension's value: null, a logical, a double as a plain number, a
/// string, an array of values, an integer as `{"$integer": n}`
/// ([`IntegerForm`]), and an object of non-empty names other than
/// `$integer` alone. The IR document's schema defines it once, as
/// `SemiStructured`.
#[cfg(feature = "schema")]
pub struct SemiStructuredForm;

#[cfg(feature = "schema")]
impl schemars::JsonSchema for SemiStructuredForm {
    fn schema_name() -> Cow<'static, str> {
        "SemiStructured".into()
    }

    fn json_schema(g: &mut schemars::SchemaGenerator) -> schemars::Schema {
        let node = g.subschema_for::<SemiStructuredForm>();
        let integer = g.subschema_for::<IntegerForm>();
        schemars::json_schema!({
            "description": "A value without a declared type: a plain number is a double and `{\"$integer\": n}` an integer.",
            "anyOf": [
                {"type": ["null", "boolean", "number", "string"]},
                {"type": "array", "items": node},
                integer,
                {
                    "type": "object",
                    "propertyNames": {"minLength": 1},
                    "additionalProperties": node,
                    "not": {"required": [INTEGER_TAG], "maxProperties": 1}
                }
            ]
        })
    }
}

#[cfg(test)]
mod tests;
