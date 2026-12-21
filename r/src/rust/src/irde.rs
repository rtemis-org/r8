//! A serde `Deserializer` over the R objects that the declaration functions
//! build, so the IR types' own derives read a declaration from R directly.
//!
//! A named list is a map; an unnamed list is a sequence; an atomic vector is
//! a sequence where the IR type expects one, and otherwise a scalar when its
//! length is one and a sequence when it is not; `NULL` is `null`. An object of
//! class `r8_json_ir`, from `json_ir(text)`, reads as its JSON text, read
//! straight from the text. Where the IR expects an integer, a whole double of
//! magnitude at most 2^53 reads as that integer, and a string of class
//! `r8_int64`, from `int64(text)`, as the integer of its decimal digits; an
//! `r8_int64` reads as a number anywhere. A declaration holds no `NA` and no
//! number that is not finite; an error names the path of the value.
//! spec: R8/class-system#declaring-types

use std::borrow::Cow;
use std::fmt;

use extendr_ffi::{INTEGER, LOGICAL, REAL, SEXP, SEXPTYPE, VECTOR_ELT};
use rtemis_r8::ir::Mirrored;
use rtemis_r8::rules::TypeLookup;
use serde::de::{self, DeserializeSeed, IntoDeserializer, MapAccess, SeqAccess, Visitor};
use serde::forward_to_deserialize_any;

use crate::rview::{attr, inherits, sexptype, string_elt, sym_names, xlen};

/// A path into a declaration, built as a chain and rendered for an error
/// only.
#[derive(Clone, Copy)]
enum Path<'p> {
    Root,
    /// The root of a member whose values no declared type decides, such as
    /// a declaration's rules read on their own ([`from_r_untyped`]).
    UntypedRoot,
    Key(&'p Path<'p>, &'p str),
    Idx(&'p Path<'p>, usize),
}

impl fmt::Display for Path<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Path::Root | Path::UntypedRoot => Ok(()),
            Path::Key(p, k) => write!(f, "{p}/{k}"),
            Path::Idx(p, i) => write!(f, "{p}/{i}"),
        }
    }
}

/// The deepest path into a declaration; a field type and an expression within the
/// limit of `rtemis_r8::validate::MAX_NESTING` nest less.
const MAX_PATH: usize = 256;

impl Path<'_> {
    /// Whether the path is longer than a declaration's.
    fn too_deep(&self) -> bool {
        let mut at = self;
        for _ in 0..MAX_PATH {
            at = match at {
                Path::Root | Path::UntypedRoot => return false,
                Path::Key(p, _) | Path::Idx(p, _) => p,
            };
        }
        true
    }

    /// Whether the path passes through a member whose values no declared type
    /// decides: a declaration's rules, its computed fields, or extensions. A
    /// text of `json_ir()` there is refused: serde buffers a type's form,
    /// which its member `kind` tags, before it reads such a place, so the text
    /// would read in R's kinds of numbers; `rule()` and `calc()` read their
    /// text through the core's reader of rules.
    /// spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type
    fn untyped(&self) -> bool {
        match self {
            Path::Root => false,
            Path::UntypedRoot => true,
            Path::Key(p, k) => matches!(*k, "rules" | "compute" | "extensions") || p.untyped(),
            Path::Idx(p, _) => p.untyped(),
        }
    }
}

/// An error of reading a declaration: its message, and the problem that the
/// core words where one does ([`Path::untyped`]).
#[derive(Debug)]
pub(crate) struct Error(pub(crate) String, Option<rtemis_r8::ir::DeclError>);

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for Error {}

impl Error {
    /// The problem of a member read at `path` of a declaration: the typed
    /// problem that the read states, such as a text of `json_ir()` where no
    /// declared type decides each number's kind, at its path below `path`,
    /// or `declaration_not_read` at `path` with the reader's text.
    /// spec: R8/class-system#ir-document
    pub(crate) fn problem_at(self, path: &str) -> rtemis_r8::ir::DeclError {
        match self.1 {
            Some(mut p) => {
                p.path.insert_str(0, path);
                p
            }
            None => rtemis_r8::ir::DeclError::not_read_at(path, self.0),
        }
    }
}

impl de::Error for Error {
    fn custom<T: fmt::Display>(m: T) -> Self {
        Error(m.to_string(), None)
    }
}

/// Reads an IR type from the R object `x`, each number without a declared
/// type in R's kinds (`rtemis_r8::semi_structured::in_host_form`).
pub(crate) fn from_r<T: de::DeserializeOwned>(x: SEXP) -> Result<T, Error> {
    let path = &Path::Root;
    rtemis_r8::semi_structured::in_host_form(|| T::deserialize(De { x, elt: None, path }))
}

/// [`from_r`] of a member whose values no declared type decides, such as a
/// declaration's rules: a text of `json_ir()` anywhere in `x` is refused
/// ([`Path::untyped`]).
/// spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type
pub(crate) fn from_r_untyped<T: de::DeserializeOwned>(x: SEXP) -> Result<T, Error> {
    let path = &Path::UntypedRoot;
    rtemis_r8::semi_structured::in_host_form(|| T::deserialize(De { x, elt: None, path }))
}

/// Reads a declaration from the R object `x`: its form
/// (`rtemis_r8::ir::json::forms`), then each default as a literal of its
/// type, against `lookup`, such as the registry's snapshot, and each rule's
/// expressions by `rtemis_r8::rules::read`. A default that is no value of its
/// type is an error that names its path.
/// spec: R8/class-system#ir-document
pub(crate) fn declaration_from_r<T: Mirrored>(
    x: SEXP,
    lookup: &dyn TypeLookup,
) -> Result<T, Error> {
    declaration_or_problems(x, lookup)
        .map_err(|ps| Error(rtemis_r8::ir::ReadError::Declaration(ps).to_string(), None))
}

/// [`declaration_from_r`], with the problems of the read, each a
/// `rtemis_r8::ir::DeclError` with its code at its JSON Pointer, which the
/// declaration's check reports with its own: those of its defaults and its
/// rules, `declaration_not_read` for a structure that is no form of the IR, and
/// the problem the read states, such as a text of `json_ir()` where no
/// declared type decides each number's kind ([`Path::untyped`]).
/// spec: R8/class-system#rules
pub(crate) fn declaration_or_problems<T: Mirrored>(
    x: SEXP,
    lookup: &dyn TypeLookup,
) -> Result<T, Vec<rtemis_r8::ir::DeclError>> {
    let form: T::Form = from_r(x)
        .map_err(|Error(m, p)| vec![p.unwrap_or_else(|| rtemis_r8::ir::DeclError::not_read(m))])?;
    T::from_form(form, lookup).map_err(rtemis_r8::ir::ReadError::problems)
}

/// An R object, or the element `elt` of an atomic vector.
#[derive(Clone, Copy)]
struct De<'p> {
    x: SEXP,
    elt: Option<usize>,
    path: &'p Path<'p>,
}

const NA_INTEGER: i32 = i32::MIN;
const NA_LOGICAL: i32 = i32::MIN;

impl De<'_> {
    fn fail(&self, message: &str) -> Error {
        Error(format!("{}: {message}", self.path), None)
    }

    /// The JSON text of a `json_ir()` object, refused where no declared type
    /// decides each number's kind ([`Path::untyped`]).
    fn json_ir(&self) -> Option<Result<Cow<'static, str>, Error>> {
        let text = self.one_string("r8_json_ir", Some, "json_ir() holds one string")?;
        if self.path.untyped() {
            let p = rtemis_r8::ir::DeclError::json_text_untyped(self.path.to_string());
            return Some(Err(Error(p.to_string(), Some(p))));
        }
        Some(text)
    }

    /// The integer of an `int64()` object.
    fn int64(&self) -> Option<Result<Int64, Error>> {
        let wrong = "int64() holds the decimal digits of one integer";
        self.one_string("r8_int64", |t| int64_of(&t), wrong)
    }

    /// The one string of an object of the class `class`, read by `read`; an
    /// object of the class that holds no such string is the error `wrong`.
    fn one_string<T>(
        &self,
        class: &str,
        read: impl FnOnce(Cow<'static, str>) -> Option<T>,
        wrong: &str,
    ) -> Option<Result<T, Error>> {
        if self.elt.is_some() || !inherits(self.x, class) {
            return None;
        }
        Some(
            (sexptype(self.x) == SEXPTYPE::STRSXP && xlen(self.x) == 1)
                .then(|| string_elt(self.x, 0))
                .flatten()
                .and_then(read)
                .ok_or_else(|| self.fail(wrong)),
        )
    }

    /// A whole double of magnitude at most 2^53, where the IR expects an
    /// integer.
    fn whole(&self) -> Option<i64> {
        if sexptype(self.x) != SEXPTYPE::REALSXP || (self.elt.is_none() && xlen(self.x) != 1) {
            return None;
        }
        let d = unsafe { *REAL(self.x).add(self.elt.unwrap_or(0)) };
        (d.fract() == 0.0 && d.abs() <= 9007199254740992.0).then_some(d as i64)
    }

    /// An integer member: `int64()`, a whole double, or any other value.
    fn integer<'de, V: Visitor<'de>>(self, v: V) -> Result<V::Value, Error> {
        if let Some(n) = self.int64() {
            return match n? {
                Int64::Signed(i) => v.visit_i64(i),
                Int64::Unsigned(u) => v.visit_u64(u),
            };
        }
        match self.whole() {
            Some(i) => v.visit_i64(i),
            None => de::Deserializer::deserialize_any(self, v),
        }
    }

    /// The `i`th element of an atomic vector, visited as a scalar.
    fn scalar<'de, V: Visitor<'de>>(&self, i: usize, v: V) -> Result<V::Value, Error> {
        let x = self.x;
        unsafe {
            match sexptype(x) {
                SEXPTYPE::LGLSXP => match *LOGICAL(x).add(i) {
                    NA_LOGICAL => Err(self.fail("a declaration holds no NA")),
                    b => v.visit_bool(b != 0),
                },
                SEXPTYPE::INTSXP => match *INTEGER(x).add(i) {
                    NA_INTEGER => Err(self.fail("a declaration holds no NA")),
                    n => v.visit_i64(i64::from(n)),
                },
                SEXPTYPE::REALSXP => {
                    let d = *REAL(x).add(i);
                    if d.is_finite() {
                        v.visit_f64(d)
                    } else {
                        Err(self.fail("a declaration holds finite numbers only"))
                    }
                }
                SEXPTYPE::STRSXP => match string_elt(x, i) {
                    Some(s) => v.visit_str(&s),
                    None => Err(self.fail("a declaration holds no NA")),
                },
                other => Err(self.fail(&format!(
                    "a declaration cannot hold an R object of type {other:?}"
                ))),
            }
        }
    }

    /// The names of a list, when any is not empty.
    fn names(&self) -> Option<SEXP> {
        let names = attr(self.x, sym_names());
        (sexptype(names) == SEXPTYPE::STRSXP
            && (0..xlen(names)).any(|i| string_elt(names, i).is_some_and(|s| !s.is_empty())))
        .then_some(names)
    }

    fn seq<'de, V: Visitor<'de>>(&self, v: V) -> Result<V::Value, Error> {
        v.visit_seq(Seq {
            x: self.x,
            list: sexptype(self.x) == SEXPTYPE::VECSXP,
            i: 0,
            n: xlen(self.x),
            path: self.path,
        })
    }
}

/// Deserializes `json_ir()` text through `f`, from a reader over the text, so
/// that its strings are owned and it serves a visitor of any lifetime. The
/// text is R8's JSON form: each number without a declared type reads as JSON
/// writes it (`rtemis_r8::semi_structured::in_json_form`), inside the R
/// form of `from_r()`.
/// spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type
fn from_text<'de, V: Visitor<'de>>(
    path: &Path<'_>,
    text: &str,
    v: V,
    f: impl FnOnce(
        &mut serde_json::Deserializer<serde_json::de::IoRead<&[u8]>>,
        V,
    ) -> Result<V::Value, serde_json::Error>,
) -> Result<V::Value, Error> {
    let fail = |e| {
        Error(
            format!("{path}: the text of json_ir() does not read: {e}"),
            None,
        )
    };
    let mut de = serde_json::Deserializer::from_reader(text.as_bytes());
    let out = rtemis_r8::semi_structured::in_json_form(|| f(&mut de, v)).map_err(fail)?;
    de.end().map_err(fail)?;
    Ok(out)
}

/// An integer of `int64()`'s decimal digits.
enum Int64 {
    Signed(i64),
    Unsigned(u64),
}

fn int64_of(text: &str) -> Option<Int64> {
    text.parse::<i64>()
        .map(Int64::Signed)
        .ok()
        .or_else(|| text.parse::<u64>().map(Int64::Unsigned).ok())
}

/// The methods of the integer types, each of which reads an integer member
/// ([`De::integer`]).
macro_rules! integers {
    ($($method:ident)*) => {$(
        fn $method<V: Visitor<'de>>(self, v: V) -> Result<V::Value, Error> {
            self.integer(v)
        }
    )*};
}

impl<'de> de::Deserializer<'de> for De<'_> {
    type Error = Error;

    fn deserialize_any<V: Visitor<'de>>(self, v: V) -> Result<V::Value, Error> {
        if let Some(text) = self.json_ir() {
            return from_text(self.path, &text?, v, |de, v| {
                de::Deserializer::deserialize_any(de, v)
            });
        }
        if let Some(n) = self.int64() {
            return match n? {
                Int64::Signed(i) => v.visit_i64(i),
                Int64::Unsigned(u) => v.visit_u64(u),
            };
        }
        if let Some(i) = self.elt {
            return self.scalar(i, v);
        }
        match sexptype(self.x) {
            SEXPTYPE::NILSXP => v.visit_unit(),
            SEXPTYPE::VECSXP => match self.names() {
                Some(names) => v.visit_map(Map {
                    x: self.x,
                    names,
                    i: 0,
                    n: xlen(self.x),
                    path: self.path,
                }),
                None => self.seq(v),
            },
            _ if xlen(self.x) == 1 => self.scalar(0, v),
            _ => self.seq(v),
        }
    }

    fn deserialize_option<V: Visitor<'de>>(self, v: V) -> Result<V::Value, Error> {
        if let Some(text) = self.json_ir() {
            return from_text(self.path, &text?, v, |de, v| {
                de::Deserializer::deserialize_option(de, v)
            });
        }
        if self.elt.is_none() && sexptype(self.x) == SEXPTYPE::NILSXP {
            v.visit_none()
        } else {
            v.visit_some(self)
        }
    }

    fn deserialize_seq<V: Visitor<'de>>(self, v: V) -> Result<V::Value, Error> {
        if let Some(text) = self.json_ir() {
            return from_text(self.path, &text?, v, |de, v| {
                de::Deserializer::deserialize_seq(de, v)
            });
        }
        if self.elt.is_some() || self.names().is_some() {
            return self.deserialize_any(v);
        }
        match sexptype(self.x) {
            SEXPTYPE::VECSXP
            | SEXPTYPE::LGLSXP
            | SEXPTYPE::INTSXP
            | SEXPTYPE::REALSXP
            | SEXPTYPE::STRSXP => self.seq(v),
            _ => self.deserialize_any(v),
        }
    }

    fn deserialize_enum<V: Visitor<'de>>(
        self,
        name: &'static str,
        variants: &'static [&'static str],
        v: V,
    ) -> Result<V::Value, Error> {
        if let Some(text) = self.json_ir() {
            return from_text(self.path, &text?, v, |de, v| {
                de::Deserializer::deserialize_enum(de, name, variants, v)
            });
        }
        let i = self.elt.unwrap_or(0);
        if sexptype(self.x) == SEXPTYPE::STRSXP && (self.elt.is_some() || xlen(self.x) == 1) {
            match string_elt(self.x, i) {
                Some(s) => v.visit_enum(s.as_ref().into_deserializer()),
                None => Err(self.fail("a declaration holds no NA")),
            }
        } else {
            self.deserialize_any(v)
        }
    }

    fn deserialize_newtype_struct<V: Visitor<'de>>(
        self,
        _name: &'static str,
        v: V,
    ) -> Result<V::Value, Error> {
        v.visit_newtype_struct(self)
    }

    integers! {
        deserialize_i8 deserialize_i16 deserialize_i32 deserialize_i64
        deserialize_u8 deserialize_u16 deserialize_u32 deserialize_u64
    }

    forward_to_deserialize_any! {
        bool i128 u128 f32 f64 char str string bytes
        byte_buf unit unit_struct tuple tuple_struct map struct identifier ignored_any
    }
}

struct Map<'p> {
    x: SEXP,
    names: SEXP,
    i: usize,
    n: usize,
    path: &'p Path<'p>,
}

impl<'de> MapAccess<'de> for Map<'_> {
    type Error = Error;

    fn next_key_seed<K: DeserializeSeed<'de>>(
        &mut self,
        seed: K,
    ) -> Result<Option<K::Value>, Error> {
        if self.i >= self.n {
            return Ok(None);
        }
        let key = string_elt(self.names, self.i).unwrap_or_default();
        seed.deserialize(key.as_ref().into_deserializer()).map(Some)
    }

    fn next_value_seed<S: DeserializeSeed<'de>>(&mut self, seed: S) -> Result<S::Value, Error> {
        let key = string_elt(self.names, self.i).unwrap_or_default();
        let path = Path::Key(self.path, &key);
        if path.too_deep() {
            return Err(Error("the declaration nests too deep".to_string(), None));
        }
        let x = unsafe { VECTOR_ELT(self.x, self.i as isize) };
        self.i += 1;
        seed.deserialize(De {
            x,
            elt: None,
            path: &path,
        })
    }

    fn size_hint(&self) -> Option<usize> {
        Some(self.n - self.i)
    }
}

struct Seq<'p> {
    x: SEXP,
    list: bool,
    i: usize,
    n: usize,
    path: &'p Path<'p>,
}

impl<'de> SeqAccess<'de> for Seq<'_> {
    type Error = Error;

    fn next_element_seed<S: DeserializeSeed<'de>>(
        &mut self,
        seed: S,
    ) -> Result<Option<S::Value>, Error> {
        if self.i >= self.n {
            return Ok(None);
        }
        let path = Path::Idx(self.path, self.i);
        if path.too_deep() {
            return Err(Error("the declaration nests too deep".to_string(), None));
        }
        let de = if self.list {
            De {
                x: unsafe { VECTOR_ELT(self.x, self.i as isize) },
                elt: None,
                path: &path,
            }
        } else {
            De {
                x: self.x,
                elt: Some(self.i),
                path: &path,
            }
        };
        self.i += 1;
        seed.deserialize(de).map(Some)
    }

    fn size_hint(&self) -> Option<usize> {
        Some(self.n - self.i)
    }
}
