//! Field types of the IR: the base types, the composite types, and the
//! containers that compose them.
//!
//! Each variant serializes as an object whose `kind` member names it, so
//! `option(vec(type_double(min = 0)))` is
//! `{"kind": "option", "inner": {"kind": "vec", "element": {"kind": "double", "min": 0}}}`.

use std::borrow::Cow;

use serde::{Deserialize, Serialize};

use super::decl::RuleDef;
use super::logic::Logic;
use crate::name::QualifiedName;

fn is_false(b: &bool) -> bool {
    !*b
}

/// A bound of a numeric range: the value, and whether the range excludes it.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Bound<T> {
    /// The bound's value.
    pub value: T,
    /// The range excludes `value` itself.
    pub exclusive: bool,
}

impl<T: PartialOrd + Copy> Bound<T> {
    /// An inclusive bound.
    pub fn inclusive(value: T) -> Self {
        Bound {
            value,
            exclusive: false,
        }
    }

    /// An exclusive bound.
    pub fn exclusive(value: T) -> Self {
        Bound {
            value,
            exclusive: true,
        }
    }

    /// Whether `x` lies on the admitted side of this lower bound.
    #[inline(always)]
    pub fn admits_above(&self, x: T) -> bool {
        if self.exclusive {
            x > self.value
        } else {
            x >= self.value
        }
    }

    /// Whether `x` lies on the admitted side of this upper bound.
    #[inline(always)]
    pub fn admits_below(&self, x: T) -> bool {
        if self.exclusive {
            x < self.value
        } else {
            x <= self.value
        }
    }
}

/// The bound of a side of a range, from the IR's inclusive and exclusive
/// members, which a declaration sets one of at most.
fn side<T: PartialOrd + Copy>(
    inclusive: Option<T>,
    exclusive: Option<T>,
    names: (&str, &str),
) -> Result<Option<Bound<T>>, String> {
    match (inclusive, exclusive) {
        (Some(_), Some(_)) => Err(format!(
            "a numeric type sets `{}` or `{}`, not both",
            names.0, names.1
        )),
        (Some(v), None) => Ok(Some(Bound::inclusive(v))),
        (None, Some(v)) => Ok(Some(Bound::exclusive(v))),
        (None, None) => Ok(None),
    }
}

/// The IR's inclusive and exclusive members of a side of a range.
fn members<T: Copy>(b: Option<Bound<T>>) -> (Option<T>, Option<T>) {
    match b {
        Some(Bound {
            value,
            exclusive: false,
        }) => (Some(value), None),
        Some(Bound {
            value,
            exclusive: true,
        }) => (None, Some(value)),
        None => (None, None),
    }
}

/// Constraints of `type_integer()`, whose domain is −2147483647 to
/// 2147483647. Its bounds are inclusive: an integer above `k` is one at least
/// `k + 1`.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct IntegerType {
    /// The smallest value, the IR's `min`.
    pub min: Option<i32>,
    /// The largest value, the IR's `max`.
    pub max: Option<i32>,
    /// The admitted values, when the domain is a closed set.
    pub values: Option<Box<[i32]>>,
    /// A double whose elements are finite, whole, and within the domain is a
    /// form of the value, stored as integers without a change to report: the
    /// declaration states the conversion.
    pub whole_doubles: bool,
}

impl IntegerType {
    /// Whether `x` lies within both bounds.
    #[inline(always)]
    pub fn in_range(&self, x: i32) -> bool {
        self.min.is_none_or(|m| x >= m) && self.max.is_none_or(|m| x <= m)
    }

    /// Whether the whole number `x` is a value of the type.
    #[inline(always)]
    pub fn admits(&self, x: i64) -> bool {
        (-(i32::MAX as i64)..=i32::MAX as i64).contains(&x) && {
            let y = x as i32;
            self.in_range(y) && self.values.as_ref().is_none_or(|v| v.contains(&y))
        }
    }
}

/// Constraints of `type_integer()`, whose domain is −2147483647 to
/// 2147483647.
#[derive(Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "IntegerType"))]
#[serde(deny_unknown_fields)]
struct IntegerTypeJson<'a> {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// The smallest value, included.
    min: Option<i32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// The largest value, included.
    max: Option<i32>,
    /// The admitted values, when the domain is a closed set.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    values: Option<Cow<'a, [i32]>>,
    #[serde(default, skip_serializing_if = "is_false")]
    /// A double whose elements are finite, whole, and within -2147483647 to
    /// 2147483647 is a form of the value, stored as integers.
    whole_doubles: bool,
}

impl TryFrom<IntegerTypeJson<'_>> for IntegerType {
    type Error = String;
    fn try_from(j: IntegerTypeJson<'_>) -> Result<Self, String> {
        Ok(IntegerType {
            min: j.min,
            max: j.max,
            values: j.values.map(|v| v.into_owned().into_boxed_slice()),
            whole_doubles: j.whole_doubles,
        })
    }
}

/// The document's form of `t`, which borrows its admitted values.
impl<'a> From<&'a IntegerType> for IntegerTypeJson<'a> {
    fn from(t: &'a IntegerType) -> Self {
        IntegerTypeJson {
            min: t.min,
            max: t.max,
            values: t.values.as_deref().map(Cow::Borrowed),
            whole_doubles: t.whole_doubles,
        }
    }
}

impl Serialize for IntegerType {
    fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        IntegerTypeJson::from(self).serialize(s)
    }
}

impl<'de> Deserialize<'de> for IntegerType {
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        IntegerTypeJson::deserialize(d)?
            .try_into()
            .map_err(serde::de::Error::custom)
    }
}

#[cfg(feature = "schema")]
impl schemars::JsonSchema for IntegerType {
    fn schema_name() -> std::borrow::Cow<'static, str> {
        "IntegerType".into()
    }
    fn json_schema(g: &mut schemars::SchemaGenerator) -> schemars::Schema {
        IntegerTypeJson::json_schema(g)
    }
}

/// Constraints of `type_double()`. The infinities are numbers, which the bounds
/// admit or exclude: an exclusive upper bound of infinity excludes it alone.
/// `NaN` is a double too, which a type without a bound and without `values` admits:
/// it lies on neither side of a bound. A side without a bound has none: an inclusive bound that
/// admits every number, such as an upper one of infinity, is no bound
/// ([`DoubleType::sides`]). A bound and an
/// admitted value are the `f64` as given, `-0.0` included: `==` and the
/// identity's hash take `-0.0` as `0.0`, and the declaration record keeps its
/// bits.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct DoubleType {
    /// The lower bound.
    pub lower: Option<Bound<f64>>,
    /// The upper bound.
    pub upper: Option<Bound<f64>>,
    /// The admitted values.
    pub values: Option<Box<[f64]>>,
    /// Integers are a form of the value, stored as doubles without a change to
    /// report: the declaration states the conversion.
    pub integers: bool,
}

impl DoubleType {
    /// The inclusive lower bound, the IR's `min`.
    pub fn min(&self) -> Option<f64> {
        self.lower.filter(|b| !b.exclusive).map(|b| b.value)
    }

    /// The inclusive upper bound, the IR's `max`.
    pub fn max(&self) -> Option<f64> {
        self.upper.filter(|b| !b.exclusive).map(|b| b.value)
    }

    /// The exclusive lower bound, the IR's `exclusive_min`.
    pub fn exclusive_min(&self) -> Option<f64> {
        self.lower.filter(|b| b.exclusive).map(|b| b.value)
    }

    /// The exclusive upper bound, the IR's `exclusive_max`.
    pub fn exclusive_max(&self) -> Option<f64> {
        self.upper.filter(|b| b.exclusive).map(|b| b.value)
    }

    /// The lower and the upper bound as the type holds them: an inclusive one
    /// that admits every number, a lower one of negative infinity or an upper
    /// one of infinity, is no bound.
    pub fn sides(
        lower: Option<Bound<f64>>,
        upper: Option<Bound<f64>>,
    ) -> (Option<Bound<f64>>, Option<Bound<f64>>) {
        (
            lower.filter(|b| b.exclusive || b.value != f64::NEG_INFINITY),
            upper.filter(|b| b.exclusive || b.value != f64::INFINITY),
        )
    }

    /// Whether the lower bound (`lower`) or the upper bound `b` leaves numbers
    /// on its side: a finite number, or the infinity that it alone excludes.
    pub(crate) fn is_bound(b: Bound<f64>, lower: bool) -> bool {
        let far = if lower {
            f64::NEG_INFINITY
        } else {
            f64::INFINITY
        };
        b.value.is_finite() || (b.exclusive && b.value == far)
    }

    /// Whether `x` lies within both bounds.
    #[inline(always)]
    pub fn in_range(&self, x: f64) -> bool {
        self.lower.is_none_or(|b| b.admits_above(x)) && self.upper.is_none_or(|b| b.admits_below(x))
    }

    /// Whether `x`, a number or a `NaN` that is no missing double, is a value of the
    /// type. No bound and no set of values admits a `NaN`.
    #[inline(always)]
    pub fn admits(&self, x: f64) -> bool {
        self.in_range(x) && self.values.as_ref().is_none_or(|v| v.contains(&x))
    }
}

/// A bound of `type_double()` in a document: a number, or the text `"Infinity"`
/// or `"-Infinity"`, which JSON's numbers do not hold.
#[derive(Clone, Copy)]
struct BoundJson(f64);

/// The texts of the infinities in a document.
#[derive(Serialize, Deserialize)]
enum InfinityText {
    #[serde(rename = "Infinity")]
    Positive,
    #[serde(rename = "-Infinity")]
    Negative,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum NumberOrText {
    Number(f64),
    Text(InfinityText),
}

impl Serialize for BoundJson {
    fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        match self.0 {
            f64::INFINITY => InfinityText::Positive.serialize(s),
            f64::NEG_INFINITY => InfinityText::Negative.serialize(s),
            x => s.serialize_f64(x),
        }
    }
}

impl<'de> Deserialize<'de> for BoundJson {
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        Ok(BoundJson(match NumberOrText::deserialize(d)? {
            NumberOrText::Number(x) => x,
            NumberOrText::Text(InfinityText::Positive) => f64::INFINITY,
            NumberOrText::Text(InfinityText::Negative) => f64::NEG_INFINITY,
        }))
    }
}

#[cfg(feature = "schema")]
impl schemars::JsonSchema for BoundJson {
    fn inline_schema() -> bool {
        true
    }
    fn schema_name() -> std::borrow::Cow<'static, str> {
        "Bound".into()
    }
    fn json_schema(_: &mut schemars::SchemaGenerator) -> schemars::Schema {
        schemars::json_schema!({
            "anyOf": [{"type": "number"}, {"enum": ["Infinity", "-Infinity"]}]
        })
    }
}

/// Constraints of `type_double()`. The infinities are numbers, which the bounds
/// admit or exclude. A type without a bound and without `values` admits `NaN`.
#[derive(Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "DoubleType"))]
#[serde(deny_unknown_fields)]
struct DoubleTypeJson<'a> {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// The smallest value.
    min: Option<BoundJson>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// The largest value.
    max: Option<BoundJson>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// Values are above this.
    exclusive_min: Option<BoundJson>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// Values are below this.
    exclusive_max: Option<BoundJson>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// The admitted values.
    values: Option<Cow<'a, [f64]>>,
    #[serde(default, skip_serializing_if = "is_false")]
    /// Integers are a form of the value, stored as doubles.
    integers: bool,
}

impl TryFrom<DoubleTypeJson<'_>> for DoubleType {
    type Error = String;
    fn try_from(j: DoubleTypeJson<'_>) -> Result<Self, String> {
        let x = |b: Option<BoundJson>| b.map(|b| b.0);
        let (lower, upper) = DoubleType::sides(
            side(x(j.min), x(j.exclusive_min), ("min", "exclusive_min"))?,
            side(x(j.max), x(j.exclusive_max), ("max", "exclusive_max"))?,
        );
        Ok(DoubleType {
            lower,
            upper,
            values: j.values.map(|v| v.into_owned().into_boxed_slice()),
            integers: j.integers,
        })
    }
}

/// The document's form of `t`, which borrows its admitted values.
impl<'a> From<&'a DoubleType> for DoubleTypeJson<'a> {
    fn from(t: &'a DoubleType) -> Self {
        let (min, exclusive_min) = members(t.lower);
        let (max, exclusive_max) = members(t.upper);
        DoubleTypeJson {
            min: min.map(BoundJson),
            max: max.map(BoundJson),
            exclusive_min: exclusive_min.map(BoundJson),
            exclusive_max: exclusive_max.map(BoundJson),
            values: t.values.as_deref().map(Cow::Borrowed),
            integers: t.integers,
        }
    }
}

impl Serialize for DoubleType {
    fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        DoubleTypeJson::from(self).serialize(s)
    }
}

impl<'de> Deserialize<'de> for DoubleType {
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        DoubleTypeJson::deserialize(d)?
            .try_into()
            .map_err(serde::de::Error::custom)
    }
}

#[cfg(feature = "schema")]
impl schemars::JsonSchema for DoubleType {
    fn schema_name() -> std::borrow::Cow<'static, str> {
        "DoubleType".into()
    }
    fn json_schema(g: &mut schemars::SchemaGenerator) -> schemars::Schema {
        DoubleTypeJson::json_schema(g)
    }
}

/// Constraints of `type_character()`, and of the keys of `btree_map()` and
/// `index_map()`.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct CharacterType {
    /// A regular expression in Rust `regex` syntax, compiled at declaration.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub pattern: Option<Box<Pattern>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// The admitted values.
    pub values: Option<Box<[Box<str>]>>,
}

impl CharacterType {
    /// The text of the pattern.
    pub fn pattern_text(&self) -> Option<&str> {
        self.pattern.as_deref().map(Pattern::as_str)
    }
}

/// The regular expression of a character type: its text, in Rust `regex`
/// syntax, and its compiled form, compiled on its first use from the
/// process's compiled patterns ([`crate::validate::compiled_pattern`]) and
/// kept with the type, so that a check of a string reads it without a lookup.
/// Two patterns are equal when their texts are; its JSON form is its text.
pub struct Pattern {
    text: Box<str>,
    compiled: std::sync::OnceLock<Option<regex::Regex>>,
}

impl Pattern {
    /// The pattern of the text `text`, not yet compiled.
    pub fn new(text: impl Into<Box<str>>) -> Self {
        Pattern {
            text: text.into(),
            compiled: std::sync::OnceLock::new(),
        }
    }

    /// The text of the pattern.
    pub fn as_str(&self) -> &str {
        &self.text
    }

    /// The compiled form, `None` when the text does not compile.
    pub fn regex(&self) -> Option<&regex::Regex> {
        self.compiled
            .get_or_init(|| crate::validate::compiled_pattern(&self.text))
            .as_ref()
    }
}

impl Clone for Pattern {
    fn clone(&self) -> Self {
        Pattern {
            text: self.text.clone(),
            compiled: self.compiled.clone(),
        }
    }
}

impl PartialEq for Pattern {
    fn eq(&self, other: &Self) -> bool {
        self.text == other.text
    }
}

impl Eq for Pattern {}

impl std::hash::Hash for Pattern {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.text.hash(state);
    }
}

impl std::fmt::Debug for Pattern {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Debug::fmt(&*self.text, f)
    }
}

impl std::fmt::Display for Pattern {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.text)
    }
}

impl From<&str> for Box<Pattern> {
    fn from(text: &str) -> Self {
        Box::new(Pattern::new(text))
    }
}

impl From<String> for Box<Pattern> {
    fn from(text: String) -> Self {
        Box::new(Pattern::new(text))
    }
}

impl From<Box<str>> for Box<Pattern> {
    fn from(text: Box<str>) -> Self {
        Box::new(Pattern::new(text))
    }
}

impl Serialize for Pattern {
    fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        s.serialize_str(&self.text)
    }
}

impl<'de> Deserialize<'de> for Pattern {
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        Box::<str>::deserialize(d).map(Pattern::new)
    }
}

#[cfg(feature = "schema")]
impl schemars::JsonSchema for Pattern {
    fn inline_schema() -> bool {
        true
    }
    fn schema_name() -> std::borrow::Cow<'static, str> {
        "String".into()
    }
    fn json_schema(g: &mut schemars::SchemaGenerator) -> schemars::Schema {
        String::json_schema(g)
    }
}

/// Who fills an absent value of a struct field of type `option()`; a field
/// without a policy keeps its absent value.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[serde(
    tag = "policy",
    rename_all = "snake_case",
    deny_unknown_fields,
    remote = "Self"
)]
pub enum Resolve {
    /// `r8resolve()` fills the value from an expression over other fields.
    Computed {
        /// The expression over the other fields.
        expr: Logic,
    },
    /// `r8resolve(x, context = )` fills the value from its `context`.
    Context,
}

crate::ir::tagged::text_tagged!(Resolve, "policy");

/// A field type.
#[derive(Debug, Clone, PartialEq)]
pub enum FieldType {
    /// `type_logical()`: a boolean, not `NA`.
    Logical,
    /// `type_integer()`.
    Integer(IntegerType),
    /// `type_position()`: the position of an element in a sequence, a whole
    /// number held from 0, which each host reads and writes in its own
    /// convention, from 1 in R and from 0 in Python (`problem::Syntax::base`).
    /// It takes no bounds: a rule bounds it (`in_bounds()`).
    Position,
    /// `type_double()`.
    Double(DoubleType),
    /// `type_character()`: a string without U+0000.
    Character(CharacterType),
    /// `type_raw()`: bytes, written as padded base64 (RFC 4648 section 4).
    Raw,
    /// `type_date()`: a calendar date from 0000-01-01 to 9999-12-31.
    Date,
    /// `type_posixct(zone = )`: an instant, in whole microseconds since
    /// 1970-01-01T00:00:00Z, from 1827-04-16T00:06:12.629505Z to
    /// 2112-09-17T23:53:47.370495Z, at most 2^52 - 1 microseconds from 1970
    /// (`access::POSIXCT_MICROS`), the range in which a double of seconds
    /// holds each microsecond. Its zone is a member of the type: a name of
    /// the IANA database bundled in the crate (`zone::is_known()`), or unset
    /// (`None`), which R holds as `tzone = ""` or no `tzone`. A value of a
    /// stated zone fits only that zone, and an unset value only the unset
    /// type; the instant is the same in every zone, and the zone decides how
    /// it reads as a date and a time of day.
    Posixct {
        /// The zone's name, or `None` for an unset zone.
        zone: Option<Box<str>>,
        /// A date-time below the microsecond is a form of the value, read as
        /// its nearest whole count of microseconds without a change to
        /// report: the declaration states the rounding, which is lossy.
        round_to_microsecond: bool,
    },
    /// `type_posixct_open()`: an instant of a stated or an unset zone, which
    /// keeps its zone; the declaration states that the zone is not part of
    /// the type, so equality and the hash compare the instants.
    PosixctOpen {
        /// A date-time below the microsecond is a form of the value, read as
        /// its nearest whole count of microseconds without a change to
        /// report: the declaration states the rounding, which is lossy.
        round_to_microsecond: bool,
    },
    /// `type_civil_datetime()`: a civil date-time, a calendar date and a time
    /// of day without a zone, the same reading in every zone, in whole
    /// microseconds from the civil reading 1970-01-01T00:00:00. Its range is
    /// that of `type_posixct()` read as a civil reading, from
    /// 1827-04-16T00:06:12.629505 to 2112-09-17T23:53:47.370495, at most
    /// 2^52 - 1 microseconds from 1970 (`access::POSIXCT_MICROS`), so that
    /// each reading converts to an instant in UTC within that range. R holds
    /// it as R8's class `r8_civil_datetime`, a double of whole microseconds.
    CivilDatetime,
    /// `type_factor(levels, ordered = )`: a vector of categorical values whose
    /// levels, in order, unused ones included, and ordered flag are part of
    /// the type. A factor has at least one level (`factor_no_levels`), each
    /// distinct (`duplicate_level`).
    Factor {
        /// The levels, in order.
        levels: Box<[Box<str>]>,
        /// An ordered factor.
        ordered: bool,
    },
    /// `type_factor_open(ordered = )`: a factor whose levels each value carries,
    /// at least one, with the declared ordered flag; a type of struct fields,
    /// typed arguments, items of `type_vec()`, and table columns. In a table,
    /// each value's column has its own levels, and a bind combines them in
    /// the order of R's `c()`: the first value's levels, then each new level
    /// of a later value in its order.
    FactorOpen {
        /// An ordered factor.
        ordered: bool,
    },
    /// `type_matrix(type = T, nrow = , ncol = )`: a dense matrix of a scalar type.
    Matrix {
        /// The element type.
        element: Box<FieldType>,
        /// The number of rows, when declared.
        nrow: Option<u32>,
        /// The number of columns, when declared.
        ncol: Option<u32>,
    },
    /// `type_array(type = T, dim = )`: a dense array of a scalar type.
    Array {
        /// The element type.
        element: Box<FieldType>,
        /// The extent of each dimension, when declared.
        dim: Option<Box<[u32]>>,
    },
    /// `type_sparse_matrix(type = T)`: a matrix in compressed sparse column form,
    /// `dgCMatrix` in R and `{"shape", "indptr", "indices", "data"}` in JSON.
    SparseMatrix {
        /// The element type.
        element: Box<FieldType>,
        /// The number of rows, when declared.
        nrow: Option<u32>,
        /// The number of columns, when declared.
        ncol: Option<u32>,
    },
    /// `type_matrix(of = S)`: a matrix whose columns are the fields of the struct
    /// `of`, all of one scalar type.
    MatrixOf {
        /// The struct whose fields are the columns.
        of: QualifiedName,
    },
    /// `type_table(columns = , open = , rules = )`: a data.frame of equal-length
    /// columns. An open table also accepts columns the declaration does not
    /// name, each of a column type, whose types its JSON records in
    /// `"$columns"`. Each rule runs once per row and reads the row's columns
    /// by name.
    Table {
        /// The declared columns.
        columns: Box<[super::decl::ColumnDef]>,
        /// Columns the declaration does not list are admitted.
        open: bool,
        /// The rules every row satisfies.
        rules: Box<[RuleDef]>,
    },
    /// `type_table(of = S)`: a data.frame whose columns are the fields of the
    /// struct `of`.
    TableOf {
        /// The struct whose fields are the columns.
        of: QualifiedName,
    },
    /// `type_semi_structured()`: a value of R8's seven kinds without a
    /// declared type: null, a logical, an integer, a double, a string, a list,
    /// or a map ([`crate::semi_structured`]).
    SemiStructured,
    /// `type_file(format = , secondary_files = )`: a file, known by its
    /// contents. Both arguments are checked by [`super::build::file`].
    File {
        /// The format of the contents, such as `bam`, where one is required.
        format: Option<Box<str>>,
        /// The endings of the files that stand beside it, such as `.bai`,
        /// each distinct, in the order of their UTF-8 bytes; an ending after
        /// `^` replaces the last ending of the file's name.
        secondary_files: Box<[Box<str>]>,
    },
    /// `type_directory(must_contain = )`: a directory, known by the contents
    /// of its files and their paths in it.
    Directory {
        /// The relative paths that it holds, with `/` between the names,
        /// each distinct, in the order of their UTF-8 bytes.
        must_contain: Box<[Box<str>]>,
    },
    /// `option(host_class(class))`: a value of a class of another class
    /// system of the host language, such as R's `lm`, held by the host and
    /// absent from documents (host-only); the members of
    /// [`super::decl::TypeRef::HostClass`].
    HostClass {
        /// The host language, such as `"r"`.
        host: Box<str>,
        /// The package that defines the class, when the declaration names
        /// one.
        package: Box<str>,
        /// The class name.
        class: Box<str>,
        /// The class system.
        system: super::decl::ClassSystem,
    },
    /// `vec(T, min_length, max_length, unique)`.
    Vec {
        /// The element type.
        element: Box<FieldType>,
        /// The fewest elements.
        min_length: Option<u32>,
        /// The most elements.
        max_length: Option<u32>,
        /// The elements are distinct.
        unique: bool,
    },
    /// `option(T)`: the value may be absent, `Option<T>`.
    Option {
        /// The type of a present value.
        inner: Box<FieldType>,
    },
    /// A type that states `allow_missing = true`, of an atomic type or of a factor type:
    /// the value may be missing, and in a factor its codes may be, R's `NA`. In a document
    /// it is the member `allow_missing` of the type.
    AllowMissing {
        /// The type of a value that is not missing.
        inner: Box<FieldType>,
    },
    /// `btree_map(T, keys)`: `BTreeMap<String, T>`, string keys in code-point
    /// order, equal by key.
    BtreeMap {
        /// The value type.
        value: Box<FieldType>,
        /// The constraints on keys.
        keys: CharacterType,
    },
    /// `index_map(T, keys)`: unique string keys in insertion order; a named
    /// list in R and an array of `{"name", "value"}` pairs in JSON. Order is
    /// part of the value.
    IndexMap {
        /// The value type.
        value: Box<FieldType>,
        /// The constraints on keys.
        keys: CharacterType,
    },
    /// A named struct or enum, by its qualified name.
    Named {
        /// The type's qualified name.
        name: QualifiedName,
    },
    /// `dyn(Trait)`: any type that implements the trait.
    Dyn {
        /// The trait.
        r#trait: QualifiedName,
    },
    /// `subtype(Parent)`: the struct `of` or any struct that extends a
    /// subtype of it.
    Subtype {
        /// The struct.
        of: QualifiedName,
    },
}

pub(super) fn is_default_keys(k: &CharacterType) -> bool {
    *k == CharacterType::default()
}

/// A sensitive column whose mark a value does not keep
/// ([`FieldType::unmarked_sensitive_column`]).
pub(crate) struct UnmarkedColumn<'t> {
    /// The column's name.
    pub column: &'t str,
    /// The struct whose fields are the columns.
    pub of: Option<&'t QualifiedName>,
    /// Whether the value is a matrix, and no data frame.
    pub matrix: bool,
}

impl FieldType {
    /// Pushes onto `out` the types that this field type names, in order,
    /// through vectors, matrices, arrays, options, maps, and the columns of a
    /// table: a named type, the struct of `type_matrix(of = )` and of
    /// `type_table(of = )`, and, with `subtypes`, the struct of
    /// `type_subtype()`.
    pub fn collect_named_types<'t>(&'t self, subtypes: bool, out: &mut Vec<&'t QualifiedName>) {
        self.each_inner(&mut |t| match t {
            FieldType::Named { name }
            | FieldType::MatrixOf { of: name }
            | FieldType::TableOf { of: name } => out.push(name),
            FieldType::Subtype { of } if subtypes => out.push(of),
            _ => {}
        });
    }

    /// The first sensitive column of a table or a matrix that a value of this
    /// type holds as an object of the host, which keeps no mark. The value is
    /// the table or the matrix, or holds it in an option, a vector, or a map.
    /// The column is one of `type_table(columns = )`, or a field of the struct
    /// of `type_table(of = )` or `type_matrix(of = )`, which is given with it.
    /// `None` where `lookup` does not hold that struct, and for a table type
    /// with a name, whose value holds its marks.
    pub(crate) fn unmarked_sensitive_column<'t>(
        &'t self,
        lookup: &'t dyn crate::rules::TypeLookup,
    ) -> Option<UnmarkedColumn<'t>> {
        match self {
            FieldType::Vec { element: ty, .. }
            | FieldType::Option { inner: ty }
            | FieldType::AllowMissing { inner: ty }
            | FieldType::BtreeMap { value: ty, .. }
            | FieldType::IndexMap { value: ty, .. } => ty.unmarked_sensitive_column(lookup),
            FieldType::Table { columns, .. } => {
                let c = columns.iter().find(|c| c.sensitive)?;
                Some(UnmarkedColumn {
                    column: c.name.as_str(),
                    of: None,
                    matrix: false,
                })
            }
            FieldType::TableOf { of } | FieldType::MatrixOf { of } => match lookup.find(of)? {
                super::document::TypeDef::Struct(s) => {
                    let f = s.fields.iter().find(|f| f.sensitive)?;
                    Some(UnmarkedColumn {
                        column: f.name.as_str(),
                        of: Some(of),
                        matrix: matches!(self, FieldType::MatrixOf { .. }),
                    })
                }
                _ => None,
            },
            _ => None,
        }
    }

    /// Pushes onto `out` the traits that this field type names by
    /// `type_dyn()`, in order, through what [`FieldType::collect_named_types`]
    /// goes through.
    pub(crate) fn collect_traits<'t>(&'t self, out: &mut Vec<&'t QualifiedName>) {
        self.each_inner(&mut |t| {
            if let FieldType::Dyn { r#trait } = t {
                out.push(r#trait);
            }
        });
    }

    /// Gives `f` each type inside this one, through vectors, matrices, arrays,
    /// options, maps, and the columns of a table, or this type where it holds
    /// no other.
    fn each_inner<'t>(&'t self, f: &mut impl FnMut(&'t FieldType)) {
        match self {
            FieldType::Matrix { element: ty, .. }
            | FieldType::Array { element: ty, .. }
            | FieldType::SparseMatrix { element: ty, .. }
            | FieldType::Vec { element: ty, .. }
            | FieldType::Option { inner: ty }
            | FieldType::AllowMissing { inner: ty }
            | FieldType::BtreeMap { value: ty, .. }
            | FieldType::IndexMap { value: ty, .. } => ty.each_inner(f),
            FieldType::Table { columns, .. } => {
                columns.iter().for_each(|c| c.ty.each_inner(f));
            }
            _ => f(self),
        }
    }

    /// `ty -> bool`: whether a value of the type may hold a value of a type
    /// that the declaration does not name: an implementor of the trait of
    /// `type_dyn()`, or a descendant of the struct of `type_subtype()`, also
    /// within an option, a vector, or a map. Whether it may hold a value at all
    /// is [`FieldType::may_hold_value()`].
    pub fn may_hold_unnamed(&self) -> bool {
        match self {
            FieldType::Dyn { .. } | FieldType::Subtype { .. } => true,
            FieldType::Option { inner: ty }
            | FieldType::AllowMissing { inner: ty }
            | FieldType::Vec { element: ty, .. }
            | FieldType::BtreeMap { value: ty, .. }
            | FieldType::IndexMap { value: ty, .. } => ty.may_hold_unnamed(),
            _ => false,
        }
    }

    /// `ty -> bool`: whether a value of the type may hold a value of a declared
    /// type, one that the declaration names or not: a walk over the values that
    /// a value holds reads such a field alone. Whether it may hold a value of a
    /// type that the declaration does not name is
    /// [`FieldType::may_hold_unnamed()`].
    pub fn may_hold_value(&self) -> bool {
        let mut named = Vec::new();
        self.collect_named_types(false, &mut named);
        !named.is_empty() || self.may_hold_unnamed()
    }

    /// `true` for the base types that hold one value: logical, integer,
    /// position, double, character, date, date-time, and civil date-time.
    pub fn is_scalar(&self) -> bool {
        matches!(
            self,
            FieldType::Logical
                | FieldType::Integer(_)
                | FieldType::Position
                | FieldType::Double(_)
                | FieldType::Character(_)
                | FieldType::Date
                | FieldType::Posixct { .. }
                | FieldType::PosixctOpen { .. }
                | FieldType::CivilDatetime
        )
    }

    /// The parts of a factor type: its levels, `None` for
    /// `type_factor_open()`, whose levels each value carries, and its
    /// ordered flag; `None` for another type. A factor type may admit missing codes.
    pub fn factor_parts(&self) -> Option<(Option<&[Box<str>]>, bool)> {
        match self.split_missing().0 {
            FieldType::Factor { levels, ordered } => Some((Some(levels), *ordered)),
            FieldType::FactorOpen { ordered } => Some((None, *ordered)),
            _ => None,
        }
    }

    /// `ty -> bool`: whether the type admits a missing value, R's `NA`, by
    /// `allow_missing = true`. An option admits an absent value, R's `NULL`.
    pub fn admits_missing(&self) -> bool {
        matches!(self, FieldType::AllowMissing { .. })
    }

    /// `ty -> (type, bool)`: the type without its missing value, and whether
    /// it admits one ([`FieldType::admits_missing()`]).
    pub fn split_missing(&self) -> (&FieldType, bool) {
        match self {
            FieldType::AllowMissing { inner } => (inner, true),
            t => (t, false),
        }
    }

    /// `ty -> type`: the type of a value that is there, neither absent nor missing: that
    /// inside `optional()` and `allow_missing = true`.
    pub fn present(&self) -> &FieldType {
        match self {
            FieldType::Option { inner } | FieldType::AllowMissing { inner } => inner.present(),
            t => t,
        }
    }

    /// `ty -> type`: the type of a Rust `Option<T>`, where `T` has the type `ty`: `ty` with
    /// its missing value for an atomic or a factor type, and `optional(ty)` for any other.
    pub fn of_option(ty: FieldType) -> FieldType {
        match ty.is_scalar() || ty.is_factor() {
            true => super::build::with_missing(ty, true),
            false => FieldType::Option {
                inner: Box::new(ty),
            },
        }
    }

    /// `ty -> bool`: whether one missing value stands for the whole value: an atomic type
    /// that admits it. In a factor type that admits it, each code may be missing.
    pub fn is_missing_whole(&self) -> bool {
        matches!(self, FieldType::AllowMissing { inner } if inner.is_scalar())
    }

    /// `ty -> bool`: whether a value of the type can be absent and can be missing: an option
    /// of an atomic type that admits a missing value.
    pub fn holds_both(&self) -> bool {
        matches!(self, FieldType::Option { inner } if inner.is_missing_whole())
    }

    /// `ty -> literal`: what stands where a value of the type is not there:
    /// [`Literal::Missing`] at an atomic type that admits it, and [`Literal::Null`] at any
    /// other type.
    ///
    /// [`Literal::Missing`]: crate::ir::Literal::Missing
    /// [`Literal::Null`]: crate::ir::Literal::Null
    pub fn no_value(&self) -> crate::ir::Literal {
        match self.is_missing_whole() {
            true => crate::ir::Literal::Missing,
            false => crate::ir::Literal::Null,
        }
    }

    /// `ty -> type?`: `T` where one null stands for the whole value: that of
    /// `optional(T)`, and that of an atomic type `T` with its missing value. `None` for
    /// another type.
    pub fn nullable(&self) -> Option<&FieldType> {
        match self {
            FieldType::Option { inner } => Some(inner),
            FieldType::AllowMissing { inner } if inner.is_scalar() => Some(inner),
            _ => None,
        }
    }

    /// `true` for the types whose missing value is a host's missing value of
    /// no type of its own, R's logical `NA`: the atomic types, and a factor
    /// type of declared levels. `type_factor_open()`, whose levels each value
    /// carries, is not one.
    pub fn takes_untyped_missing(&self) -> bool {
        self.is_scalar() || matches!(self.split_missing().0, FieldType::Factor { .. })
    }

    /// `true` for a factor type, of fixed or open levels, whose codes may be missing or not.
    pub fn is_factor(&self) -> bool {
        matches!(
            self.split_missing().0,
            FieldType::Factor { .. } | FieldType::FactorOpen { .. }
        )
    }

    /// `true` for a date-time instant type, of a stated, unset, or open zone.
    pub fn is_posixct(&self) -> bool {
        matches!(
            self,
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. }
        )
    }

    /// The kind of the type, the name of its `type_` constructor without the
    /// prefix and the tag `kind` of its document: `double`, also where it
    /// admits a missing value, `vec`,
    /// `btree_map`, `table_of`, and so on.
    pub fn kind(&self) -> &'static str {
        match self {
            FieldType::Logical => "logical",
            FieldType::Integer(_) => "integer",
            FieldType::Position => "position",
            FieldType::Double(_) => "double",
            FieldType::Character(_) => "character",
            FieldType::Raw => "raw",
            FieldType::Date => "date",
            FieldType::Posixct { .. } => "posixct",
            FieldType::PosixctOpen { .. } => "posixct_open",
            FieldType::CivilDatetime => "civil_datetime",
            FieldType::Factor { .. } => "factor",
            FieldType::FactorOpen { .. } => "factor_open",
            FieldType::Matrix { .. } => "matrix",
            FieldType::Array { .. } => "array",
            FieldType::SparseMatrix { .. } => "sparse_matrix",
            FieldType::MatrixOf { .. } => "matrix_of",
            FieldType::Table { .. } => "table",
            FieldType::TableOf { .. } => "table_of",
            FieldType::SemiStructured => "semi_structured",
            FieldType::File { .. } => "file",
            FieldType::Directory { .. } => "directory",
            FieldType::HostClass { .. } => "host_class",
            FieldType::Vec { .. } => "vec",
            FieldType::Option { .. } => "option",
            FieldType::AllowMissing { inner } => inner.kind(),
            FieldType::BtreeMap { .. } => "btree_map",
            FieldType::IndexMap { .. } => "index_map",
            FieldType::Named { .. } => "named",
            FieldType::Dyn { .. } => "dyn",
            FieldType::Subtype { .. } => "subtype",
        }
    }
}

/// `(class, package) -> name`: the name that `host_class()` takes for the
/// class of a [`FieldType::HostClass`], which holds an S7 class of a package as
/// `pkg::Class` and refuses that form as an argument.
pub(crate) fn host_class_name<'a>(class: &'a str, package: &str) -> &'a str {
    let of_package = class.strip_prefix(package);
    of_package
        .and_then(|c| c.strip_prefix("::"))
        .unwrap_or(class)
}

crate::ir::tagged::map_only!(CharacterType);
