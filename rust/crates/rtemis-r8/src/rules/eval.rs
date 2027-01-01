//! Evaluation of compiled expressions over values in any host form.
//!
//! The evaluator reads a value through [`Access`]. A `var` evaluates to a
//! reference into the value with its declared type, read as a [`Scalar`]
//! only where an operator needs its value: a number, a logical, a string, a
//! date, a date-time, or an array of them. `is.null()`, `length()`, `nrow()`,
//! `ncol()`, `dim()`, `levels()`, `all()`, and `any()` read the reference
//! directly, `in`, `non_increasing()`, and `non_decreasing()` scan a vector
//! in place, `subset()`, and an `in` that a quantifier makes for each
//! element, search a large set by an index ([`super::search`]), and `==`
//! compares two struct or enum values with [`crate::equal`]. A rule's literals, JSONLogic in the IR, become scalars
//! when the rule is evaluated.
//!
//! Every read is by the value's type: the declared type of a field, the
//! value type of a map, the element type of a vector or of a table's
//! column, and the concrete type of a `dyn()` or a `subtype()` value. A value
//! of `type_semi_structured()`, each member and item within it, and a value
//! whose type the evaluator does not know read as one of the seven kinds of a
//! semi-structured value ([`crate::access::SemiNode`]). A value without a
//! scalar reading, such as a map, a struct, or a table, is
//! [`Scalar::Other`], which no scalar equals and every operator of numbers,
//! strings, logicals, or order refuses.
//!
//! A `var` that reaches an absent value (a missing member or `null`) makes
//! the expression [`Absent`], and so does a comparison with `NaN`. The absence
//! propagates through every operator except `is_nothing()`, `is_missing()`, and an
//! `and` or an `or` that another operand decides, and a rule with an absent
//! result holds. An operand that decides an `and` or an `or` decides it over
//! an error of another operand too. Conditional positions take logicals only.

use std::borrow::Cow;
use std::cmp::Ordering;
use std::rc::Rc;
use std::sync::{Arc, LazyLock};

use super::compile::{Collection, Expr, Op, Root, Step, VariantTag};
use super::correlation::to_one;
use super::date_format::DateFormat;
use super::date_parts::{TimePart, TimeUnit, clock_of_date, years_in_zone};
use super::diagnose::shown_scalar;
use super::eval_error::{Condition, EvalError, Misplaced, Takes, Undefined};
use super::exact::ExactSum;
use super::guarantee::Kept;
use super::read_text::LogicalStrings;
use super::rewrite::Rewrite;
use super::search::{Items, SCAN, Searches};
use super::sought::Sought;
use super::ty::{Ty, TypeLookup};
use crate::access::{
    Access, Dense, Dimnames, Names, Read, SemiNode, Sparse, State, Table, absent_at,
    infer_column_type, state_at, valid_civil_datetime, valid_date, valid_posixct,
};
use crate::canonical::{
    civil_datetime_micros, civil_datetime_text, date_days, date_text, datetime_micros,
    datetime_text,
};
use crate::civil::Zone;
use crate::emit::number_text;
use crate::ir::{ColumnDef, FieldDef, FieldType, Operator, TableDef, TypeDef, VariantKind};
use crate::math::{cube, fourth_power, has_exact_products};
use crate::name::QualifiedName;
use crate::name_index::{NameIndex, find_at};

/// An expression read an absent value.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Absent;

/// Whether `x` is absent, by its type `ty` where it has one: R's typed `NA` at
/// one value of an option of a scalar type.
fn no_value<'a, A: Access<'a>>(x: A, ty: Option<&FieldType>) -> bool {
    ty.map_or(x.is_absent(), |t| absent_at(x, t))
}

/// A value of the rule dialect.
#[derive(Debug, Clone, PartialEq)]
pub enum Scalar {
    /// `null`, from a literal.
    Null,
    /// A logical.
    Bool(bool),
    /// A number; integers and doubles alike.
    Num(f64),
    /// A string.
    Str(String),
    /// Days since 1970-01-01.
    Date(i64),
    /// Microseconds since 1970-01-01T00:00:00Z.
    DateTime(i64),
    /// Microseconds since the civil reading 1970-01-01T00:00:00, a civil
    /// date-time.
    Civil(i64),
    /// An array, from a vector, a factor, a list of a semi-structured value,
    /// `levels()`, or `dim()`.
    Array(Vec<Scalar>),
    /// The types of a table's columns, in order (`column_types()`).
    Types(Arc<[ColumnType]>),
    /// A value without a scalar reading, by its type: a map, a struct or an
    /// enum value of fields, a matrix, a table, or a value whose type the
    /// evaluator does not know and that is none of the seven kinds of a
    /// semi-structured value. No scalar equals it, and an operator that reads
    /// a number, a string, a logical, or an order refuses it, naming its type.
    Other(Ty),
    /// The compiled constants of a function that searches a string, its second
    /// operand alone.
    Sought(Arc<Sought>),
    /// The compiled constants of a function that rewrites a string, its second
    /// operand alone.
    Rewrite(Arc<Rewrite>),
    /// The compiled format of `parse_date()`, its second operand alone.
    DateFormat(Arc<DateFormat>),
    /// The strings that `parse_logical()` reads, its second operand alone.
    LogicalStrings(Arc<LogicalStrings>),
    /// The zone of `parse_instant()`, `with_time_zone()`, `date()`, and `hour()`, their
    /// second operand alone.
    Zone(Arc<Zone>),
}

/// The type of a column, as `column_types()` gives it. Two are equal where the
/// types are, by `==` over the typed IR.
#[derive(Debug, Clone)]
pub struct ColumnType {
    /// The column's name, by which a message finds it.
    pub name: Box<str>,
    /// The type.
    pub ty: FieldType,
    /// The table's type marks the column `sensitive`, so that a message states
    /// the number of a factor's levels in their place.
    pub sensitive: bool,
}

impl PartialEq for ColumnType {
    fn eq(&self, other: &Self) -> bool {
        self.ty == other.ty
    }
}

impl Scalar {
    /// The kind of the value, as a message names it: "null", "a logical", "a
    /// number", "a string", "a date", "a date-time", "a civil date-time", "an
    /// array", and the type of a value without a scalar reading.
    pub fn kind(&self) -> String {
        match self {
            Scalar::Null => "null".to_string(),
            Scalar::Bool(_) => "a logical".to_string(),
            Scalar::Num(_) => "a number".to_string(),
            Scalar::Str(_) => "a string".to_string(),
            Scalar::Date(_) => "a date".to_string(),
            Scalar::DateTime(_) => "a date-time".to_string(),
            Scalar::Civil(_) => "a civil date-time".to_string(),
            Scalar::Array(_) => "an array".to_string(),
            Scalar::Types(_) => Ty::ColumnTypes.describe(),
            Scalar::Other(t) => t.describe(),
            Scalar::Sought(_)
            | Scalar::Rewrite(_)
            | Scalar::DateFormat(_)
            | Scalar::LogicalStrings(_)
            | Scalar::Zone(_) => "a string".to_string(),
        }
    }

    /// A number.
    fn number(&self) -> Option<f64> {
        match self {
            Scalar::Num(x) => Some(*x),
            _ => None,
        }
    }

    fn is_num(&self) -> bool {
        matches!(self, Scalar::Num(_))
    }

    /// The days of a date, or of a date literal.
    pub(super) fn days(&self) -> Option<i64> {
        match self {
            Scalar::Date(d) => Some(*d),
            Scalar::Str(s) if valid_date(s) => Some(date_days(s)),
            _ => None,
        }
    }

    /// The microseconds of a date-time, or of a date-time literal.
    pub(super) fn micros(&self) -> Option<i64> {
        match self {
            Scalar::DateTime(m) => Some(*m),
            Scalar::Str(s) if valid_posixct(s) => Some(datetime_micros(s)),
            _ => None,
        }
    }

    /// The microseconds of a civil date-time, or of a civil date-time
    /// literal.
    pub(super) fn civil_micros(&self) -> Option<i64> {
        match self {
            Scalar::Civil(m) => Some(*m),
            Scalar::Str(s) if valid_civil_datetime(s) => Some(civil_datetime_micros(s)),
            _ => None,
        }
    }
}

/// An evaluated expression: a scalar, a reference into the host form with
/// its type, if known, or the cells of a table's column with their type.
pub(crate) enum Val<'l, A> {
    V(Scalar),
    R(A, Option<&'l FieldType>),
    /// The cells of a column, a sequence of the column's type, which a rule
    /// reads as a `vec()` of it.
    Cells(A, &'l FieldType),
}

/// The element `.x` of a quantifier: a value within the host's form with its
/// type, if known, or a scalar of an array that an operator computes.
#[derive(Clone)]
pub(crate) enum Element<'l, A> {
    Held(A, Option<&'l FieldType>),
    Computed(Scalar),
}

impl<'l, A> From<Element<'l, A>> for Val<'l, A> {
    fn from(e: Element<'l, A>) -> Self {
        match e {
            Element::Held(a, ty) => Val::R(a, ty),
            Element::Computed(v) => Val::V(v),
        }
    }
}

/// An operand of an operation of two operands: a literal of the compiled rule,
/// borrowed, or an evaluated value.
pub(crate) enum Operand<'e, 'l, A> {
    Lit(&'e Scalar),
    Val(Val<'l, A>),
}

impl<'l, A> Operand<'_, 'l, A> {
    /// The operand as a value; a literal is copied.
    fn into_val(self) -> Val<'l, A> {
        match self {
            Operand::Lit(v) => Val::V(v.clone()),
            Operand::Val(v) => v,
        }
    }
}

/// The error of an evaluation, boxed, so that a result that succeeds is no
/// larger than its value.
pub(crate) type Failure = Box<EvalError>;

/// The result of evaluating an expression: a value, or absence. An `Err` is
/// a failure that compilation did not exclude, such as a division by zero
/// ([`EvalError`]).
pub(crate) type Evaluated<'l, A> = Result<Result<Val<'l, A>, Absent>, Failure>;

/// The error of the operand `found` of `op`, which takes what `takes` names.
fn operand_error(op: Operator, takes: Takes, found: &Scalar) -> Failure {
    Box::new(EvalError::Operand {
        op,
        takes,
        found: shown_scalar(found.clone()),
    })
}

/// The error of the operand of `op` whose kind, described, is `kind`.
fn kind_error(op: Operator, takes: Takes, kind: String) -> Failure {
    Box::new(EvalError::Operand {
        op,
        takes,
        found: crate::rules::Shown::Kind(kind),
    })
}

/// An element's place in its collection, borrowed from the host form, so a
/// passing element allocates nothing.
pub enum Suffix<'s> {
    /// The element at an index of a vector, and how the vector holds its
    /// elements.
    Index(usize, crate::problem::Held),
    /// The value at a key of a `btree_map()`, and its position.
    Key(std::borrow::Cow<'s, str>, usize),
    /// The value of the item at an index of an `index_map()`.
    Item(usize),
}

impl Suffix<'_> {
    /// The element's path below its collection.
    pub fn segments(&self) -> Vec<crate::problem::Segment> {
        use crate::problem::Segment;
        match self {
            Suffix::Index(i, held) => vec![Segment::Element(*i as u64, *held)],
            Suffix::Key(k, i) => vec![Segment::Key(k.to_string(), Some(*i as u64))],
            Suffix::Item(i) => vec![
                Segment::Element(*i as u64, crate::problem::Held::Boxed),
                Segment::Form("/value".to_string()),
            ],
        }
    }
}

/// The types of the cells of a factor column that an open table holds
/// without a declared type: an unordered factor, then an ordered one, each
/// of the host's levels.
static FACTOR_OPEN: std::sync::LazyLock<[FieldType; 2]> = std::sync::LazyLock::new(|| {
    [false, true].map(|ordered| crate::ir::build::factor_open(ordered, true))
});

/// The type of a member or an item of a semi-structured value, and the type
/// by which the evaluator reads a value whose type it does not know: one of
/// the seven kinds ([`SemiNode`]).
pub(crate) static SEMI_STRUCTURED: FieldType = FieldType::SemiStructured;

/// The type of the names of a dimension, which `colnames()` and `rownames()`
/// give as a value read in place.
static NAMES: LazyLock<FieldType> = LazyLock::new(|| FieldType::Vec {
    element: Box::new(FieldType::Character(Default::default())),
    min_length: None,
    max_length: None,
    unique: false,
});

/// Strict equality of scalars: numbers by value, with `NaN` equal to
/// itself; a date or date-time equal to the literal of the same instant;
/// arrays element by element. A value without a scalar reading equals none.
pub(super) fn scalar_eq(a: &Scalar, b: &Scalar) -> bool {
    match (a, b) {
        (Scalar::Other(_), _) | (_, Scalar::Other(_)) => false,
        (Scalar::Num(_), _) | (_, Scalar::Num(_)) => match (a.number(), b.number()) {
            (Some(x), Some(y)) => x == y || (x.is_nan() && y.is_nan()),
            _ => false,
        },
        (Scalar::Array(x), Scalar::Array(y)) => {
            x.len() == y.len() && x.iter().zip(y).all(|(p, q)| scalar_eq(p, q))
        }
        (Scalar::Date(_), _) | (_, Scalar::Date(_)) => match (a.days(), b.days()) {
            (Some(x), Some(y)) => x == y,
            _ => false,
        },
        (Scalar::DateTime(_), _) | (_, Scalar::DateTime(_)) => match (a.micros(), b.micros()) {
            (Some(x), Some(y)) => x == y,
            _ => false,
        },
        (Scalar::Civil(_), _) | (_, Scalar::Civil(_)) => {
            match (a.civil_micros(), b.civil_micros()) {
                (Some(x), Some(y)) => x == y,
                _ => false,
            }
        }
        _ => a == b,
    }
}

/// Whether a scalar is the number `NaN`.
fn is_nan(v: &Scalar) -> bool {
    matches!(v, Scalar::Num(x) if x.is_nan())
}

/// Whether the factor `a` of the type `ft` is the missing value, R's `NA`: a
/// factor of one cell, whose code is missing. A factor of another number of
/// cells is refused, as `is.na()` takes one value.
fn factor_is_na<'a, A: Access<'a>>(a: A, ft: &FieldType) -> Result<bool, Failure> {
    let (levels, ordered) = ft.factor_parts().unwrap_or((None, false));
    let f = a.factor(levels, ordered)?;
    let mut missing = false;
    f.codes.each_in(0, f.codes.len().min(1), |_, c| {
        missing = f.level(c).is_none();
    });
    match f.codes.len() {
        1 => Ok(missing),
        n => Err(kind_error(
            Operator::IsNa,
            Takes::OneValue,
            format!(
                "a factor of {} values",
                crate::message::group_digits(n as u64)
            ),
        )),
    }
}

/// The order of two scalars: numbers, dates, date-times, civil date-times,
/// and strings.
fn scalar_cmp(a: &Scalar, b: &Scalar) -> Result<Option<Ordering>, Failure> {
    if (a.is_num() || b.is_num())
        && let (Some(x), Some(y)) = (a.number(), b.number())
    {
        return Ok(x.partial_cmp(&y));
    }
    if (matches!(a, Scalar::Date(_)) || matches!(b, Scalar::Date(_)))
        && let (Some(x), Some(y)) = (a.days(), b.days())
    {
        return Ok(Some(x.cmp(&y)));
    }
    if (matches!(a, Scalar::DateTime(_)) || matches!(b, Scalar::DateTime(_)))
        && let (Some(x), Some(y)) = (a.micros(), b.micros())
    {
        return Ok(Some(x.cmp(&y)));
    }
    if (matches!(a, Scalar::Civil(_)) || matches!(b, Scalar::Civil(_)))
        && let (Some(x), Some(y)) = (a.civil_micros(), b.civil_micros())
    {
        return Ok(Some(x.cmp(&y)));
    }
    match (a, b) {
        (Scalar::Str(x), Scalar::Str(y)) => Ok(Some(x.cmp(y))),
        _ => Err(Box::new(EvalError::Incomparable {
            left: shown_scalar(a.clone()),
            right: shown_scalar(b.clone()),
        })),
    }
}

/// The number `v`, an operand of `op`.
fn want_number(v: &Scalar, op: Op) -> Result<f64, Failure> {
    v.number()
        .ok_or_else(|| operand_error(op.operator(), Takes::Numbers, v))
}

/// The logical `v`, at the condition `at`.
pub(super) fn want_bool(v: &Scalar, at: Condition) -> Result<bool, Failure> {
    match v {
        Scalar::Bool(b) => Ok(*b),
        other => Err(Box::new(EvalError::NotLogical {
            at,
            found: shown_scalar(other.clone()),
        })),
    }
}

/// A value of the host form read as a scalar by its type: a scalar type, a
/// factor, and a vector of these; an enum's unit variant as its name; and a
/// value of `type_semi_structured()` by its kind ([`semi_scalar`]). A value
/// whose type the evaluator does not know reads by its kind, as
/// [`Scalar::Other`] of an unknown type where it is none of the seven kinds,
/// and as the error of its form for any other problem of its form. A
/// value of another type is [`Scalar::Other`]. A value that does not read as
/// its type is an error that states the problem of its form.
pub(crate) fn read_scalar<'a, A: Access<'a>>(
    a: A,
    ty: Option<&FieldType>,
    lookup: &dyn TypeLookup,
) -> Result<Scalar, Failure> {
    let Some(ft) = ty.map(FieldType::present) else {
        // A form that is none of the seven kinds (`not_semi_structured`) is a
        // value of a type the evaluator does not know; another problem of the
        // form, such as an integer's JSON form `{"$integer": n}` whose `n` is
        // beyond R8's integers, is the error.
        return match semi_scalar(a) {
            Err(f) if f.code == "not_semi_structured" => Ok(Scalar::Other(Ty::Any)),
            read => Ok(read?),
        };
    };
    Ok(match ft {
        FieldType::Logical => Scalar::Bool(a.logical()?),
        FieldType::Integer(_) => Scalar::Num(a.integer()? as f64),
        FieldType::Position => Scalar::Num(a.position()? as f64),
        FieldType::Double(_) => Scalar::Num(a.double()?),
        FieldType::Character(_) => Scalar::Str(a.character()?.into_owned()),
        FieldType::Date => Scalar::Date(a.date()?),
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
            Scalar::DateTime(a.datetime()?)
        }
        FieldType::CivilDatetime => Scalar::Civil(a.civil_datetime()?),
        FieldType::Vec { element, .. } => {
            let n = a.vec(element)?;
            Scalar::Array(read_items(a, element, n, lookup)?)
        }
        FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
            let (levels, ordered) = ft.factor_parts().unwrap_or((None, false));
            let f = a.factor(levels, ordered)?;
            let mut items = Vec::with_capacity(f.codes.len());
            f.codes.each_in(0, f.codes.len(), |_, c| {
                items.push(
                    f.level(c)
                        .map_or(Scalar::Null, |l| Scalar::Str(l.to_string())),
                );
            });
            Scalar::Array(items)
        }
        FieldType::SemiStructured => semi_scalar(a)?,
        FieldType::Named { name } => match lookup.find(name) {
            Some(TypeDef::Enum(def)) => {
                let variant = a.variant(name, def)?;
                match def.variants.iter().find(|v| v.name.as_str() == variant) {
                    Some(v) if matches!(v.kind, VariantKind::Unit) => {
                        Scalar::Str(variant.into_owned())
                    }
                    _ => Scalar::Other(Ty::of(ft, None)),
                }
            }
            _ => Scalar::Other(Ty::of(ft, None)),
        },
        other => Scalar::Other(Ty::of(other, None)),
    })
}

/// A value of `type_semi_structured()` as a scalar, by its kind
/// ([`SemiNode`]): null, a logical, a number from an integer or a double, a
/// string, and an array from a list; a map is [`Scalar::Other`]. A node that
/// is none of the seven kinds is the problem of its form.
pub(crate) fn semi_scalar<'a, A: Access<'a>>(a: A) -> crate::access::Read<Scalar> {
    Ok(match a.semi_structured()? {
        SemiNode::Null => Scalar::Null,
        SemiNode::Logical(b) => Scalar::Bool(b),
        SemiNode::Integer(x) => Scalar::Num(f64::from(x)),
        SemiNode::Double(x) => Scalar::Num(x),
        SemiNode::Character(s) => Scalar::Str(s.into_owned()),
        SemiNode::List(n) => Scalar::Array(
            (0..n)
                .map(|i| semi_scalar(a.item(i)))
                .collect::<crate::access::Read<_>>()?,
        ),
        SemiNode::Map(_) => Scalar::Other(semi_map()),
    })
}

/// The type of a map of a semi-structured value, as a message names it.
fn semi_map() -> Ty {
    Ty::Map {
        value: Box::new(Ty::SemiStructured),
        ordered: false,
    }
}

/// Whether `read_scalar` reads a value of `ft` as a scalar of its own: a
/// scalar type, a factor, or a vector of these.
pub(crate) fn readable(ft: &FieldType) -> bool {
    match ft.present() {
        FieldType::Logical
        | FieldType::Integer(_)
        | FieldType::Position
        | FieldType::Double(_)
        | FieldType::Character(_)
        | FieldType::Date
        | FieldType::Posixct { .. }
        | FieldType::PosixctOpen { .. }
        | FieldType::CivilDatetime
        | FieldType::Factor { .. }
        | FieldType::FactorOpen { .. } => true,
        FieldType::Vec { element, .. } => readable(element),
        _ => false,
    }
}

/// Whether `==` compares two values of `ft` with [`crate::equal::rule_equal`],
/// in which integers and doubles of `type_semi_structured()` compare as numbers at every
/// depth: every type but a scalar, whose comparison follows `scalar_eq`, and
/// a factor, which compares by labels.
fn compares_in_place(ft: &FieldType) -> bool {
    if ft.is_factor() {
        return false;
    }
    !matches!(
        ft,
        FieldType::Logical
            | FieldType::Integer(_)
            | FieldType::Position
            | FieldType::Double(_)
            | FieldType::Character(_)
            | FieldType::Date
            | FieldType::Posixct { .. }
            | FieldType::PosixctOpen { .. }
    )
}

/// Items `0..n` of a sequence of `element` as scalars.
fn read_items<'a, A: Access<'a>>(
    a: A,
    element: &FieldType,
    n: usize,
    lookup: &dyn TypeLookup,
) -> Result<Vec<Scalar>, Failure> {
    let mut out = Vec::with_capacity(n);
    each_item(a, element, n, lookup, |x| {
        out.push(x);
        true
    })?;
    Ok(out)
}

/// Calls `f` with items `0..n` of a sequence of `element` as scalars, in
/// order, until `f` returns `false`. Reads blocks of 4096 items in place. An
/// item that does not read as `element` is an error ([`read_scalar`]).
fn each_item<'a, A: Access<'a>>(
    a: A,
    element: &FieldType,
    n: usize,
    lookup: &dyn TypeLookup,
    mut f: impl FnMut(Scalar) -> bool,
) -> Result<(), Failure> {
    const BLOCK: usize = 4096;
    let inner = element.present();
    let mut go = true;
    let mut start = 0;
    while go && start < n {
        let end = (start + BLOCK).min(n);
        let mut put = |x: Scalar| {
            if go {
                go = f(x);
            }
        };
        let or_null = |o: Option<Scalar>| o.unwrap_or(Scalar::Null);
        match inner {
            FieldType::Double(_) => a.each_double_in(start, end, |_, r| {
                put(or_null(r.ok().flatten().map(Scalar::Num)))
            }),
            FieldType::Integer(_) => a.each_integer_in(start, end, |_, r| {
                put(or_null(r.ok().flatten().map(|x| Scalar::Num(x as f64))))
            }),
            FieldType::Position => a.each_position_in(start, end, |_, r| {
                put(or_null(r.ok().flatten().map(|p| Scalar::Num(p as f64))))
            }),
            FieldType::Logical => a.each_logical_in(start, end, |_, r| {
                put(or_null(r.ok().flatten().map(Scalar::Bool)))
            }),
            FieldType::Character(_) => a.each_character_in(start, end, |_, r| {
                put(or_null(
                    r.ok().flatten().map(|s| Scalar::Str(s.into_owned())),
                ))
            }),
            FieldType::Date => a.each_date_in(start, end, |_, r| {
                put(or_null(r.ok().flatten().map(Scalar::Date)))
            }),
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                a.each_datetime_in(start, end, |_, r| {
                    put(or_null(r.ok().flatten().map(Scalar::DateTime)))
                })
            }
            FieldType::CivilDatetime => a.each_civil_datetime_in(start, end, |_, r| {
                put(or_null(r.ok().flatten().map(Scalar::Civil)))
            }),
            _ => {
                for i in start..end {
                    let x = a.item(i);
                    put(if absent_at(x, element) {
                        Scalar::Null
                    } else {
                        read_scalar(x, Some(element), lookup)?
                    });
                }
            }
        }
        start = end;
    }
    Ok(())
}

fn present<'l, A>(v: Scalar) -> Evaluated<'l, A> {
    Ok(Ok(Val::V(v)))
}

macro_rules! value {
    ($self:ident, $e:expr) => {
        match $e? {
            Ok(v) => $self.scalar(v)?,
            Err(Absent) => return Ok(Err(Absent)),
        }
    };
}

macro_rules! val {
    ($e:expr) => {
        match $e? {
            Ok(v) => v,
            Err(Absent) => return Ok(Err(Absent)),
        }
    };
}

/// The field `name` among `fields`: at the position `at` where the field
/// there has that name, and found by name otherwise.
fn field_named<'f>(fields: &'f [FieldDef], at: Option<u32>, name: &str) -> Option<&'f FieldDef> {
    at.and_then(|i| fields.get(i as usize))
        .filter(|f| f.name.as_str() == name)
        .or_else(|| fields.iter().find(|f| f.name.as_str() == name))
}

/// An evaluation environment: the value a rule belongs to and the fields in
/// its scope, the sets that its quantifiers search, and the element of an
/// enclosing quantifier.
pub(crate) struct Env<'l, A> {
    pub data: A,
    pub scope: &'l [FieldDef],
    pub lookup: &'l dyn TypeLookup,
    pub sets: &'l Searches,
    pub element: Option<Element<'l, A>>,
    /// The elements of the quantifiers around that one.
    pub outer: Option<Rc<Outer<'l, A>>>,
    /// At the exit of a call, what its guarantees read; `None` elsewhere.
    pub exit: Option<&'l Exit<'l, A>>,
    /// The expression is of a guarantee, which refuses without an answer.
    pub of_guarantee: bool,
    /// Whether an operation that gives `NaN` is an error, as in a rule and a
    /// guarantee, which a `NaN` would leave without an answer.
    pub refuses_nan: bool,
}

/// The element of a quantifier around another, and those around it.
pub(crate) struct Outer<'l, A> {
    element: Element<'l, A>,
    outer: Option<Rc<Outer<'l, A>>>,
}

/// What the guarantees of a function read at the exit of a call.
pub(crate) struct Exit<'l, A> {
    /// The values of the kept parts, by [`Expr::Kept`].
    pub kept: &'l [Kept<A>],
    /// The function's value and its type.
    pub result: (A, &'l FieldType),
}

impl<'a, 'l, A: Access<'a>> Env<'l, A> {
    /// The environment of a quantifier's condition at the element `el`.
    pub fn at(&self, el: Element<'l, A>) -> Env<'l, A> {
        Env {
            element: Some(el),
            ..self.within()
        }
    }

    /// The environment of a quantifier's condition before its first element.
    fn within(&self) -> Env<'l, A> {
        Env {
            data: self.data,
            scope: self.scope,
            lookup: self.lookup,
            sets: self.sets,
            element: None,
            outer: self.element.clone().map(|element| {
                Rc::new(Outer {
                    element,
                    outer: self.outer.clone(),
                })
            }),
            exit: self.exit,
            of_guarantee: self.of_guarantee,
            refuses_nan: self.refuses_nan,
        }
    }

    /// The environment of the operand of `is_missing()`, `is_nan()`, and `nan_to_missing()`,
    /// which ask for the answer of a calculation without one: `is_nan(mean(x))` of no
    /// numbers is true.
    fn tested(&self) -> Env<'l, A> {
        Env {
            element: self.element.clone(),
            outer: self.outer.clone(),
            refuses_nan: false,
            ..self.within()
        }
    }

    /// The element of the quantifier `depth` quantifiers out from the nearest. A rule
    /// reads the nearest one for every item, so its path holds no call.
    #[inline(always)]
    fn element(&self, depth: u8) -> Option<&Element<'l, A>> {
        match depth {
            0 => self.element.as_ref(),
            farther => self.farther_element(farther - 1),
        }
    }

    /// The element of the quantifier `farther` quantifiers out from the one around the
    /// nearest.
    #[cold]
    #[inline(never)]
    fn farther_element(&self, farther: u8) -> Option<&Element<'l, A>> {
        let mut around = self.outer.as_deref()?;
        for _ in 0..farther {
            around = around.outer.as_deref()?;
        }
        Some(&around.element)
    }

    /// What an element without an answer counts as in `all()`, where `all` holds,
    /// and in `any()`: as one that decides nothing in a rule of a value, by which a
    /// rule over a missing value holds; and as no answer in a guarantee, `None`, by
    /// which the quantifier has none unless another element decides it.
    pub(super) fn unanswered_element(&self, all: bool) -> Option<bool> {
        (!self.of_guarantee).then_some(all)
    }

    /// The value of an evaluated expression, read by its declared type.
    pub fn scalar(&self, v: Val<'l, A>) -> Result<Scalar, Failure> {
        match v {
            Val::V(v) => Ok(v),
            Val::R(a, ty) => read_scalar(a, ty, self.lookup),
            Val::Cells(a, ty) => {
                let n = a.vec(ty)?;
                read_items(a, ty, n, self.lookup).map(Scalar::Array)
            }
        }
    }

    /// The fields of a value of type `ty`; `None` means the rule's scope. A
    /// `dyn()` or a `subtype()` value's fields are those of its concrete type.
    fn fields_of(&self, ty: Option<&'l FieldType>, cur: A) -> Option<&'l [FieldDef]> {
        let lookup = self.lookup;
        let Some(ft) = ty else {
            return Some(self.scope);
        };
        let name = &*self.type_name(cur, ft)?;
        let def = lookup.find(name)?;
        let variant = match def {
            TypeDef::Enum(e) => Some(cur.variant(name, e).ok()?),
            _ => None,
        };
        def.fields(variant.as_deref(), lookup)
    }

    /// The type that the table's type `ty` declares for the column `name` of
    /// `table`; `None` for a column that it does not declare.
    fn declared_column(
        &self,
        ty: Option<&'l FieldType>,
        table: A,
        name: &str,
    ) -> Option<&'l FieldType> {
        let of = |columns: &'l [ColumnDef]| {
            let c = columns.iter().find(|c| c.field.name.as_str() == name);
            c.map(|c| &c.field.ty)
        };
        match ty.map(FieldType::present)? {
            FieldType::Table { columns, .. } => of(columns),
            FieldType::TableOf { of } => match self.lookup.find(of)? {
                TypeDef::Struct(s) => field_named(&s.fields, None, name).map(|f| &f.ty),
                _ => None,
            },
            FieldType::Dyn { .. } if table.is_untyped_table() => None,
            ft => of(&self.table_def(table, ft)?.columns),
        }
    }

    /// The table type of `a`, a value of the type `ft`: a declared table type,
    /// or the one that a value of `dyn()` states.
    fn table_def(&self, a: A, ft: &FieldType) -> Option<&'l TableDef> {
        let lookup = self.lookup;
        match lookup.find(&*self.type_name(a, ft)?)? {
            TypeDef::Table(t) => Some(t),
            _ => None,
        }
    }

    /// The cells of the column `name` of the table at `path`, of the type `ty`,
    /// read by the type that the table's type declares for the column, and for
    /// another column of an open table by the type of its kind, from the host
    /// form of its cells. A declared column that the table leaves out is
    /// absent, and a column that no type declares is there or is refused
    /// ([`EvalError::NoColumn`]), so that no rule holds for the lack of the
    /// column that it reads.
    fn column(
        &self,
        ty: Option<&'l FieldType>,
        table: A,
        name: &str,
        path: &[Step],
    ) -> Evaluated<'l, A> {
        let declared = self.declared_column(ty, table, name);
        let cells = table.member(name);
        if cells.is_absent() {
            if declared.is_some() {
                return Ok(Err(Absent));
            }
            return Err(Box::new(EvalError::NoColumn {
                table: super::var_segments(path).unwrap_or_default(),
                column: name.to_string(),
            }));
        }
        let kind = || match table.column_kind(name, cells).ok()? {
            crate::metadata::ColumnKind::Factor { ordered } => Some(&FACTOR_OPEN[ordered as usize]),
            kind => kind.default_of(),
        };
        Ok(Ok(match declared.or_else(kind) {
            Some(t) if !t.present().is_factor() => Val::Cells(cells, t),
            t => Val::R(cells, t),
        }))
    }

    fn var(&self, root: Root, steps: &[Step]) -> Evaluated<'l, A> {
        self.var_as(root, steps, |cur, ty| {
            if no_value(cur, ty) {
                Ok(Err(Absent))
            } else {
                Ok(Ok(Val::R(cur, ty)))
            }
        })
    }

    /// Whether `e`, which has no value, is a missing value of the host, such as
    /// R's `NA`, and no null, such as R's `NULL`: a path to one, and every
    /// computed value. An element of a vector of an atomic type is a missing
    /// value, which a vector holds in place of no null.
    pub(super) fn is_missing(&self, e: &Expr) -> bool {
        match e {
            Expr::Var { root, steps } => {
                let element = matches!(root, Root::Element(_)) && steps.is_empty();
                let missing = self.var_as(*root, steps, |cur, ty| {
                    let atomic = element && ty.is_some_and(|t| t.present().is_scalar());
                    let state = ty.map(|t| state_at(cur, t));
                    let is_null = cur.is_absent() && state != Some(State::Missing);
                    present(Scalar::Bool(atomic || !is_null))
                });
                matches!(missing, Ok(Ok(Val::V(Scalar::Bool(true)))))
            }
            Expr::Kept { at, part } => match self.exit {
                Some(x) => !matches!(x.kept[*at], super::Kept::Null),
                None => self.is_missing(part),
            },
            _ => true,
        }
    }

    /// `e -> state?`: what the field that `e` names holds, where its type admits an absent
    /// and a missing value, which `is_nothing()` and `is_missing()` tell apart. `None` for any
    /// other expression, whose type states which of the two it lacks.
    fn of_both(&self, e: &Expr) -> Option<State> {
        let (root, steps) = match e {
            Expr::Var { root, steps } => (*root, steps),
            Expr::Kept { part, .. } if self.exit.is_none() => return self.of_both(part),
            _ => return None,
        };
        let mut state = None;
        let _ = self.var_as(root, steps, |cur, ty| {
            state = ty.filter(|t| t.holds_both()).map(|t| state_at(cur, t));
            Ok(Err(Absent))
        });
        state
    }

    /// The value of a path as `last` gives it of the value read at its end and
    /// that value's type.
    fn var_as(
        &self,
        root: Root,
        steps: &[Step],
        last: impl FnOnce(A, Option<&'l FieldType>) -> Evaluated<'l, A>,
    ) -> Evaluated<'l, A> {
        let (mut cur, mut ty) = match root {
            Root::Data => (self.data, None),
            Root::Result => match self.exit {
                Some(x) => (x.result.0, Some(x.result.1)),
                None => return Err(Box::new(EvalError::Misplaced(Misplaced::Result))),
            },
            Root::Element(depth) => match self.element(depth) {
                Some(Element::Held(a, ty)) => (*a, *ty),
                // A member of a computed element is one of a value without
                // members.
                Some(Element::Computed(v)) if steps.is_empty() => return present((*v).clone()),
                Some(Element::Computed(_)) => return Ok(Err(Absent)),
                None => return Err(Box::new(EvalError::Misplaced(Misplaced::Element))),
            },
        };
        let mut at_root = root == Root::Data;
        for (i, s) in steps.iter().enumerate() {
            // The path of the value that holds `s`; an element's is not told.
            let above = if matches!(root, Root::Element(_)) {
                &[]
            } else {
                &steps[..i]
            };
            if no_value(cur, ty) {
                return Ok(Err(Absent));
            }
            match s {
                // A column is the last step of a path: its cells are an
                // array, which has no member.
                Step::Column(k) => return self.column(ty, cur, k, above),
                // A value of `dyn()` states whether it is a table.
                Step::Field(k, _)
                    if ty.is_some_and(|ft| {
                        matches!(ft.present(), FieldType::Dyn { .. })
                            && (cur.is_untyped_table() || self.table_def(cur, ft).is_some())
                    }) =>
                {
                    return self.column(ty, cur, k, above);
                }
                Step::Field(k, _) | Step::Key(k) => {
                    let at = match s {
                        Step::Field(_, at) => *at,
                        _ => None,
                    };
                    let next_ty = match ty.map(FieldType::present) {
                        Some(FieldType::BtreeMap { value, .. }) => Some(value.as_ref()),
                        Some(FieldType::SemiStructured) => Some(&SEMI_STRUCTURED),
                        _ if at_root || ty.is_some() => self
                            .fields_of(if at_root { None } else { ty }, cur)
                            .and_then(|f| field_named(f, at, k))
                            .map(|f| &f.ty),
                        _ => None,
                    };
                    cur = match ty.map(FieldType::present) {
                        Some(FieldType::BtreeMap { value, .. }) => {
                            let mut found = None;
                            cur.each_entry(value, false, |_, e| {
                                if let Ok((key, x)) = e
                                    && found.is_none()
                                    && key == k.as_str()
                                {
                                    found = Some(x);
                                }
                            });
                            match found {
                                Some(x) => x,
                                None => return Ok(Err(Absent)),
                            }
                        }
                        _ => match at {
                            Some(i) => cur.member_at(i as usize, k),
                            None => cur.member(k),
                        },
                    };
                    ty = next_ty;
                }
                Step::OrderedKey(k) => {
                    ty = match ty.map(FieldType::present) {
                        Some(FieldType::IndexMap { value, .. }) => Some(value.as_ref()),
                        _ => None,
                    };
                    let mut found = None;
                    let value = ty.unwrap_or(&SEMI_STRUCTURED);
                    cur.each_entry(value, true, |_, e| {
                        if let Ok((key, x)) = e
                            && found.is_none()
                            && key == k.as_str()
                        {
                            found = Some(x);
                        }
                    });
                    match found {
                        Some(x) => cur = x,
                        None => return Ok(Err(Absent)),
                    }
                }
            }
            at_root = false;
        }
        last(cur, ty)
    }

    pub fn eval(&self, e: &Expr) -> Evaluated<'l, A> {
        match e {
            Expr::Lit(v) => present(v.clone()),
            Expr::Var { root, steps } => self.var(*root, steps),
            Expr::Kept { at, part } => match self.exit {
                Some(x) => x.kept[*at].read(),
                None => self.eval(part),
            },
            Expr::If(parts) => {
                let mut i = 0;
                while i + 1 < parts.len() {
                    let c = value!(self, self.eval(&parts[i]));
                    if want_bool(&c, Condition::If)? {
                        return self.eval(&parts[i + 1]);
                    }
                    i += 2;
                }
                self.eval(&parts[i])
            }
            Expr::And(parts) => self.short_circuit(parts, false),
            Expr::Or(parts) => self.short_circuit(parts, true),
            Expr::Cell(_) | Expr::Aggregate { .. } | Expr::Call { .. } => {
                Err(Box::new(EvalError::Misplaced(Misplaced::Cell)))
            }
            Expr::IsNa(inner) => match self.tested().eval(inner)? {
                Ok(Val::R(a, Some(ft))) if ft.is_factor() => {
                    present(Scalar::Bool(factor_is_na(a, ft)?))
                }
                Ok(v) => present(Scalar::Bool(missing_element(&self.scalar(v)?))),
                Err(Absent) => present(Scalar::Bool(self.of_both(inner) != Some(State::Absent))),
            },
            Expr::IsNan(inner) => match self.tested().eval(inner)? {
                Ok(v) => present(Scalar::Bool(is_nan(&self.scalar(v)?))),
                Err(Absent) => present(Scalar::Bool(false)),
            },
            // `is.null()` asks whether an open table has the column.
            Expr::IsNull(inner) => present(Scalar::Bool(match self.eval(inner) {
                Err(e) if matches!(*e, EvalError::NoColumn { .. }) => true,
                v => v?.is_err() && self.of_both(inner) != Some(State::Missing),
            })),
            Expr::IsVariant {
                value,
                variant,
                tag,
            } => {
                let v = val!(self.eval(value));
                if let Val::R(a, Some(ft)) = &v
                    && let Some(name) = self.type_name(*a, ft)
                    && let Some(TypeDef::Enum(def)) = self.lookup.find(&name)
                {
                    return match a.variant(&name, def) {
                        Ok(n) => present(Scalar::Bool(n == variant.as_str())),
                        Err(f) => Err(f.into()),
                    };
                }
                present(Scalar::Bool(self.variant_name(v, tag)? == variant.as_str()))
            }
            Expr::Levels { value, declared } => {
                let v = val!(self.eval(value));
                if let Val::R(a, Some(ft)) = &v
                    && let Some((levels, ordered)) = ft.present().factor_parts()
                {
                    return match a.factor(levels, ordered) {
                        Ok(f) => match (levels, declared.as_deref()) {
                            (Some(d), _) | (None, Some(d)) => present(strings(d)),
                            _ => present(Scalar::Array(
                                f.levels
                                    .iter()
                                    .map(|l| Scalar::Str(l.to_string()))
                                    .collect(),
                            )),
                        },
                        Err(e) => Err(e.into()),
                    };
                }
                match declared {
                    Some(d) => present(strings(d)),
                    None => Err(kind_error(Operator::Levels, Takes::Factor, self.kind_of(v))),
                }
            }
            Expr::Quantifier {
                all,
                collection,
                kind,
                condition,
                reads_every,
            } => {
                let c = val!(self.eval(collection));
                if *all
                    && let Expr::Op(Op::Not, not) = condition.as_ref()
                    && let [Expr::Op(Op::In, of)] = not.as_slice()
                    && let [
                        Expr::Var {
                            root: Root::Element(0),
                            steps,
                        },
                        set,
                    ] = of.as_slice()
                    && steps.is_empty()
                    && let Some(apart) = self.none_in(&c, set)
                {
                    return present(Scalar::Bool(apart));
                }
                let mut result = None;
                let mut unanswered = false;
                // One environment, whose element changes.
                let mut env = self.within();
                self.each_element(c, *kind, &mut |_, el| {
                    env.element = Some(el);
                    let holds = match env.eval(condition)? {
                        Ok(v) => Some(want_bool(&env.scalar(v)?, Condition::Quantifier)?),
                        Err(Absent) => self.unanswered_element(*all),
                    };
                    unanswered |= holds.is_none();
                    if holds == Some(!*all) {
                        result = Some(!*all);
                        return Ok(*reads_every);
                    }
                    Ok(true)
                })?;
                match result {
                    None if unanswered => Ok(Err(Absent)),
                    decided => present(Scalar::Bool(decided.unwrap_or(*all))),
                }
            }
            Expr::Op(op, args) => {
                if args.len() == 1
                    && matches!(
                        op,
                        Op::Length
                            | Op::Nrow
                            | Op::Ncol
                            | Op::Dim
                            | Op::Colnames
                            | Op::Rownames
                            | Op::ColumnTypes
                    )
                {
                    let v = val!(self.eval(&args[0]));
                    if let Val::R(a, Some(ft)) = &v
                        && let Some(r) = self.measure(*op, *a, ft)
                    {
                        return r;
                    }
                    if let Val::Cells(a, ft) = &v
                        && *op == Op::Length
                    {
                        let n = a.vec(ft)?;
                        return present(Scalar::Num(n as f64));
                    }
                    if *op != Op::Length {
                        return Err(kind_error(
                            op.operator(),
                            takes_extent(*op),
                            self.kind_of(v),
                        ));
                    }
                    return apply(*op, &[self.scalar(v)?], self.refuses_nan).map(|v| Ok(Val::V(v)));
                }
                if *op == Op::NanToMissing {
                    let v = val!(self.tested().eval(&args[0]));
                    return match want_number(&self.scalar(v)?, *op)? {
                        x if x.is_nan() => Ok(Err(Absent)),
                        x => present(Scalar::Num(x)),
                    };
                }
                if let [x, Expr::Lit(Scalar::Rewrite(rewrite)), to @ ..] = args.as_slice() {
                    return self.rewritten(*op, rewrite, x, to.first());
                }
                if let [x, y] = args.as_slice() {
                    return self.binary(*op, x, y);
                }
                let mut vals = Vec::with_capacity(args.len());
                let mut absent = false;
                for a in args {
                    match self.eval(a)? {
                        Ok(v) => vals.push(v),
                        Err(Absent) => absent = true,
                    }
                }
                if absent {
                    return Ok(Err(Absent));
                }
                if let Some(r) = self.in_place(*op, &vals) {
                    return r.map(|v| v.map(Val::V));
                }
                let scalars = vals
                    .into_iter()
                    .map(|v| self.scalar(v))
                    .collect::<Result<Vec<Scalar>, Failure>>()?;
                apply(*op, &scalars, self.refuses_nan).map(|v| Ok(Val::V(v)))
            }
        }
    }

    /// Whether no item of the vector `c` is in the set `set`, read in blocks as
    /// `subset()` reads them: the condition of `disjoint(c, set)`, whose
    /// violation the quantifier's own walk names. A missing item decides
    /// nothing in a rule of a value. `None` where the walk decides: a short or
    /// computed vector, a set that reads the element or is no array, an item
    /// that does not read, and a guarantee's item without an answer.
    fn none_in(&self, c: &Val<'l, A>, set: &Expr) -> Option<bool> {
        let (a, element) = sequence(c)?;
        let n = a.vec(element).ok().filter(|&n| n > SCAN)?;
        // The set stands in the condition.
        let read = || self.within().array(set);
        let set = match self.sets.all_items(set, read) {
            Some(items) => items,
            // A set that reads an element of a quantifier farther out is read for each.
            None => match super::diagnose::nearest_element(set) {
                None | Some(0) => return None,
                Some(_) => Rc::new(Items::new(Cow::Owned(read()?), n)),
            },
        };
        let (mut at, mut decided, mut apart) = (0, true, true);
        each_item(a, element, n, self.lookup, |x| {
            match x {
                Scalar::Null => decided = !self.of_guarantee && absent_at(a.item(at), element),
                // No item of a set equals `NaN`.
                x if is_nan(&x) => {}
                x => apart = !set.contains(&x),
            }
            at += 1;
            decided && apart
        })
        .ok()?;
        decided.then_some(apart)
    }

    /// What `rewrite`, the constants of `op`, gives for the string `x`, absent where it
    /// gives none; `to` is the string that `replace()` takes from the row.
    fn rewritten(
        &self,
        op: Op,
        rewrite: &Rewrite,
        x: &Expr,
        to: Option<&Expr>,
    ) -> Evaluated<'l, A> {
        let x = self.eval(x)?;
        let to = match to {
            Some(to) => match self.eval(to)? {
                Ok(to) => Some(self.scalar(to)?),
                Err(Absent) => return Ok(Err(Absent)),
            },
            None => None,
        };
        let Ok(x) = x else { return Ok(Err(Absent)) };
        let x = self.scalar(x)?;
        let string = |x: &Scalar| match x {
            Scalar::Str(text) => Ok(text.clone()),
            other => Err(operand_error(op.operator(), Takes::String, other)),
        };
        let (x, to) = (string(&x)?, to.as_ref().map(string).transpose()?);
        let mut out = String::new();
        let given = rewrite.write(&x, to.as_deref(), &mut out);
        match given.expect("the memory of one string") {
            true => present(Scalar::Str(out)),
            false => Ok(Err(Absent)),
        }
    }

    /// An operation of two operands, as `Expr::Op` evaluates one of any number,
    /// without a vector of them. `===` and `!==` of two strings read each where
    /// it is: a literal in the compiled rule, and a value of a character
    /// field in the host's form.
    fn binary(&self, op: Op, x: &Expr, y: &Expr) -> Evaluated<'l, A> {
        if op == Op::In
            && self.element.is_some()
            && let Some(set) = self.sets.items(y, || self.array(y))
        {
            let needle = value!(self, self.eval(x));
            return present(Scalar::Bool(!is_nan(&needle) && set.contains(&needle)));
        }
        let (a, b) = (self.operand(x)?, self.operand(y)?);
        let (Ok(a), Ok(b)) = (a, b) else {
            return Ok(Err(Absent));
        };
        if matches!(op, Op::Eq | Op::Ne)
            && let Some(eq) = self
                .with_text(&a, |s| self.with_text(&b, |t| s == t))
                .flatten()
        {
            return present(Scalar::Bool(eq == (op == Op::Eq)));
        }
        if let Operand::Lit(Scalar::Sought(sought)) = &b
            && let Some(found) = self.with_text(&a, |t| sought.is_in(t))
        {
            return present(Scalar::Bool(found));
        }
        let vals = [a.into_val(), b.into_val()];
        if let Some(r) = self.in_place(op, &vals) {
            return r.map(|v| v.map(Val::V));
        }
        let [a, b] = vals;
        let scalars = [self.scalar(a)?, self.scalar(b)?];
        apply(op, &scalars, self.refuses_nan).map(|v| Ok(Val::V(v)))
    }

    /// The items of the array that `e` gives; `None` where it gives another
    /// value, none, or an error.
    fn array(&self, e: &Expr) -> Option<Vec<Scalar>> {
        match self.scalar(self.eval(e).ok()?.ok()?) {
            Ok(Scalar::Array(xs)) => Some(xs),
            _ => None,
        }
    }

    /// An operand of an operation of two: a literal, borrowed from the
    /// compiled rule, or the value of another expression.
    fn operand<'e>(&self, e: &'e Expr) -> Result<Result<Operand<'e, 'l, A>, Absent>, Failure> {
        Ok(match e {
            Expr::Lit(v) => Ok(Operand::Lit(v)),
            e => self.eval(e)?.map(Operand::Val),
        })
    }

    /// `f` of the text of `o`, where `o` is a string: a literal, or a value
    /// of a character field read in place; `None` for another operand and for
    /// a string that the host form does not give as text.
    fn with_text<R>(&self, o: &Operand<'_, 'l, A>, f: impl FnOnce(&str) -> R) -> Option<R> {
        match o {
            Operand::Lit(Scalar::Str(s)) | Operand::Val(Val::V(Scalar::Str(s))) => Some(f(s)),
            Operand::Val(Val::R(v, Some(ft)))
                if matches!(ft.present(), FieldType::Character(_)) =>
            {
                v.character().ok().map(|s| f(&s))
            }
            _ => None,
        }
    }

    /// `and` and `or`: the first operand that is `deciding` decides; otherwise
    /// an error, then an absent operand, is the result.
    fn short_circuit(&self, parts: &[Expr], deciding: bool) -> Evaluated<'l, A> {
        let what = if deciding {
            Condition::Or
        } else {
            Condition::And
        };
        let mut error = None;
        let mut absent = false;
        for p in parts {
            let found = match self.eval(p) {
                Ok(Ok(v)) => self.scalar(v).and_then(|v| want_bool(&v, what)),
                Ok(Err(Absent)) => {
                    absent = true;
                    continue;
                }
                Err(e) => Err(e),
            };
            match found {
                Ok(b) if b == deciding => return present(Scalar::Bool(deciding)),
                Ok(_) => {}
                Err(e) => error = error.or(Some(e)),
            }
        }
        match (error, absent) {
            (Some(e), _) => Err(e),
            (None, true) => Ok(Err(Absent)),
            (None, false) => present(Scalar::Bool(!deciding)),
        }
    }

    /// The operators that read references in place: `==` and `!=` of two
    /// struct or enum values, `in` over a vector, and `non_increasing()` and
    /// `non_decreasing()` of a vector, and the aggregates of a vector of
    /// numbers; `None` for the others. A column's cells read as a vector.
    fn in_place(
        &self,
        op: Op,
        vals: &[Val<'l, A>],
    ) -> Option<Result<Result<Scalar, Absent>, Failure>> {
        let lookup = self.lookup;
        let scalar = |v: &Val<'l, A>| match v {
            Val::V(s) => Ok(s.clone()),
            Val::R(x, t) => read_scalar(*x, *t, lookup),
            Val::Cells(x, t) => {
                let n = x.vec(t)?;
                read_items(*x, t, n, lookup).map(Scalar::Array)
            }
        };
        match (op, vals) {
            (Op::Eq | Op::Ne, [Val::R(a, ta), Val::R(b, tb)]) => {
                let (ta, tb) = (ta.map(FieldType::present), tb.map(FieldType::present));
                let eq = match (ta, tb) {
                    // Two values of one declared type that is not a scalar
                    // or a factor: compared in place, with each integer and
                    // double of `type_semi_structured()` compared as numbers;
                    // and two vectors of strings, whatever their constraints.
                    (Some(fa), Some(fb))
                        if (fa == fb && compares_in_place(fa)) || (is_text(fa) && is_text(fb)) =>
                    {
                        crate::equal::rule_equal(fa, *a, *b, lookup)
                    }
                    // A value without a scalar reading, or of an unknown
                    // type, read as a semi-structured value: compared by the
                    // digests of `R8V2` in which an integer enters as a
                    // double.
                    _ if !ta.is_some_and(readable) || !tb.is_some_and(readable) => {
                        crate::equal::canonical_equal(
                            ta.unwrap_or(&SEMI_STRUCTURED),
                            *a,
                            tb.unwrap_or(&SEMI_STRUCTURED),
                            *b,
                            lookup,
                        )
                    }
                    _ => return None,
                };
                Some(Ok(Ok(Scalar::Bool(eq == (op == Op::Eq)))))
            }
            (Op::In, [needle, haystack]) => {
                let (a, element) = sequence(haystack)?;
                let needle = match scalar(needle) {
                    Ok(x) => x,
                    Err(e) => return Some(Err(e)),
                };
                if is_nan(&needle) {
                    return Some(Ok(Ok(Scalar::Bool(false))));
                }
                let n = a.vec(element).ok()?;
                Some(contains(a, element, n, &needle, lookup).map(|found| Ok(Scalar::Bool(found))))
            }
            (Op::Subset, [subset, set]) => {
                let (a, element) = sequence(subset)?;
                let set = match scalar(set) {
                    Ok(Scalar::Array(set)) => set,
                    Ok(_) => return None,
                    Err(e) => return Some(Err(e)),
                };
                let n = a.vec(element).ok()?;
                let set = Items::new(Cow::Owned(set), n);
                let mut all = true;
                let read = each_item(a, element, n, lookup, |x| {
                    all = !is_nan(&x) && set.contains(&x);
                    all
                });
                Some(read.map(|()| Ok(Scalar::Bool(all))))
            }
            (Op::IsSubsequence, [Val::R(a, Some(ta)), Val::R(b, Some(tb))])
                if is_text(ta) && is_text(tb) =>
            {
                Some(text_subsequence(*a, *b).map(|found| Ok(Scalar::Bool(found))))
            }
            (Op::Sum | Op::Mean | Op::Median | Op::Min | Op::Max | Op::Sd | Op::Variance, [v])
            | (Op::Quantile, [v, Val::V(_)]) => {
                let (a, element) = sequence(v)?;
                let n = a.vec(element).ok()?;
                let mut r = match vals {
                    [_, Val::V(p)] => match Reduce::quantile(p) {
                        Ok(r) => r,
                        Err(e) => return Some(Err(e)),
                    },
                    _ => Reduce::new(op),
                };
                Some(match each_number(a, element, n, r.op, |x| r.push(x)) {
                    Ok(true) => r.finish(self.refuses_nan).map(|x| match x {
                        Scalar::Null => Err(Absent),
                        x => Ok(x),
                    }),
                    Ok(false) => Ok(Err(Absent)),
                    Err(e) => Err(e),
                })
            }
            (Op::NonIncreasing | Op::NonDecreasing, [v]) => {
                let (a, element) = sequence(v)?;
                let n = a.vec(element).ok()?;
                Some(monotone(a, element, n, op == Op::NonIncreasing, lookup).map(Ok))
            }
            _ => None,
        }
    }

    /// `length()`, `nrow()`, `ncol()`, `dim()`, `colnames()`, and `rownames()`
    /// of a reference, read without converting the value; `None` where the
    /// value's type gives no direct reading, and absent for the names that a
    /// matrix does not have. A value that does not read as its type is an error that
    /// states the problem of its form.
    fn measure(&self, op: Op, a: A, ft: &FieldType) -> Option<Evaluated<'l, A>> {
        let ft = ft.present();
        let n = |x: u64| Ok(Val::V(Scalar::Num(x as f64)));
        if op == Op::Length {
            return Some(match ft {
                FieldType::Vec { element, .. } => {
                    a.vec(element).map(|k| n(k as u64)).map_err(Into::into)
                }
                FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
                    let (levels, ordered) = ft.factor_parts()?;
                    a.factor(levels, ordered)
                        .map(|f| n(f.codes.len() as u64))
                        .map_err(Into::into)
                }
                FieldType::Raw => a.bytes().map(|b| n(b.len() as u64)).map_err(Into::into),
                _ => return None,
            });
        }
        if op == Op::ColumnTypes {
            let read = self.column_types(a, ft)?.map_err(Failure::from);
            return Some(read.map(|types| Ok(Val::V(Scalar::Types(types.into())))));
        }
        let extent = match self.extent(a, ft)? {
            Ok(read) => read,
            Err(e) => return Some(Err(e.into())),
        };
        if matches!(op, Op::Colnames | Op::Rownames) {
            return extent.names(a, usize::from(op == Op::Colnames)).map(Ok);
        }
        let (shape, table) = extent.shape();
        let v = match op {
            Op::Nrow => n(*shape.first()?),
            Op::Ncol => n(*shape.get(1)?),
            Op::Dim if !table => Ok(Val::V(Scalar::Array(
                shape.iter().map(|&x| Scalar::Num(x as f64)).collect(),
            ))),
            _ => return None,
        };
        Some(Ok(v))
    }

    /// The name of the type of `a`, a value of `ft`: the one that `ft` names,
    /// or the one that a value of `dyn()` or `subtype()` states.
    pub(super) fn type_name<'f>(&self, a: A, ft: &'f FieldType) -> Option<Cow<'f, QualifiedName>> {
        match ft.present() {
            FieldType::Named { name } => Some(Cow::Borrowed(name)),
            ft => Some(Cow::Owned(
                crate::access::concrete(a, ft, self.lookup)?.ok()?.0,
            )),
        }
    }

    /// The types of the columns of `a`, a table of the type `ft`, in order: the
    /// type that the table stores for a column, the one that its type declares,
    /// or the one that the column's vector states
    /// ([`crate::access::infer_column_type`]): its kind, a factor's levels and
    /// order, and a date-time's zone, which no cell changes. `None` for a value
    /// that is no table.
    fn column_types(&self, a: A, ft: &FieldType) -> Option<Read<Vec<ColumnType>>> {
        fn read<'a, A: Access<'a>, C: crate::ir::Column>(
            a: A,
            columns: &[C],
            open: bool,
        ) -> Read<Vec<ColumnType>> {
            let t = a.table(columns, open)?;
            let meta = a.table_metadata(columns, &t)?;
            let index = NameIndex::new(columns.len());
            let named = |j: usize| columns[j].field().name.as_str();
            (t.columns.iter().enumerate())
                .map(|(i, (name, cells))| {
                    let declared = find_at(&index, i, name, named).map(|j| columns[j].field());
                    let ty = match (meta.stored_type(i), declared) {
                        (Some(stored), _) => stored.clone(),
                        (None, Some(f)) => f.ty.clone(),
                        // A column of no kind is refused with its reason.
                        (None, None) => a.column_kind(name, *cells).map(|_| {
                            infer_column_type(a, name, *cells)
                                .expect("a column of a kind states a type")
                        })?,
                    };
                    let sensitive = crate::access::is_sensitive(declared, &meta, i);
                    Ok(ColumnType {
                        name: Box::from(&**name),
                        ty,
                        sensitive,
                    })
                })
                .collect()
        }
        Some(match ft.present() {
            FieldType::Table { columns, open, .. } => read(a, columns, *open),
            FieldType::TableOf { of } => match self.lookup.find(of)? {
                TypeDef::Struct(s) => read(a, &s.fields, false),
                _ => return None,
            },
            FieldType::Dyn { .. } if a.is_untyped_table() => read::<A, ColumnDef>(a, &[], true),
            ft => {
                let t = self.table_def(a, ft)?;
                read(a, &t.columns, t.open)
            }
        })
    }

    /// The dimensions of `a`, a matrix, an array, or a table of the type
    /// `ft`, and whether it is a table: a value of a table type, and one of
    /// `dyn()` that is a table, a data frame of the host included; `None` for a
    /// value of another type.
    pub fn shape(&self, a: A, ft: &FieldType) -> Option<Read<(Vec<u64>, bool)>> {
        Some(self.extent(a, ft)?.map(|x| x.shape()))
    }

    /// What states the dimensions of `a` and their names ([`Extent`]), of the
    /// values that [`Env::shape`] reads.
    fn extent(&self, a: A, ft: &FieldType) -> Option<Read<Extent<'a, A>>> {
        let dense = |element| a.dense(element).map(Extent::Dense);
        let fields = |of| match self.lookup.find(of)? {
            TypeDef::Struct(s) => Some(&s.fields),
            _ => None,
        };
        Some(match ft.present() {
            FieldType::Matrix { element, .. } | FieldType::Array { element, .. } => dense(element),
            FieldType::MatrixOf { of } => dense(&fields(of)?.first()?.ty),
            FieldType::SparseMatrix { element, .. } => a.sparse(element).map(Extent::Sparse),
            FieldType::Table { columns, open, .. } => a.table(columns, *open).map(Extent::Table),
            FieldType::TableOf { of } => a.table(fields(of)?, false).map(Extent::Table),
            FieldType::Dyn { .. } if a.is_untyped_table() => {
                a.table::<ColumnDef>(&[], true).map(Extent::Table)
            }
            ft => {
                let t = self.table_def(a, ft)?;
                a.table(&t.columns, t.open).map(Extent::Table)
            }
        })
    }

    /// Calls `f` with each element of a collection and its JSON Pointer
    /// suffix, until `f` returns `false`.
    pub fn each_element(
        &self,
        c: Val<'l, A>,
        kind: Collection,
        f: &mut dyn FnMut(Suffix<'a>, Element<'l, A>) -> Result<bool, Failure>,
    ) -> Result<(), Failure> {
        let not_collection = |found| Err(Box::new(EvalError::NotCollection(found)));
        if let Some((a, element)) = sequence(&c) {
            let n = a.vec(element)?;
            let held = crate::problem::Held::of_element(element);
            for i in 0..n {
                if !f(
                    Suffix::Index(i, held),
                    Element::Held(a.item(i), Some(element)),
                )? {
                    break;
                }
            }
            return Ok(());
        }
        let (a, ty) = match c {
            Val::R(a, ty) => (a, ty.map(FieldType::present)),
            // The items of an array that an operator computes, such as
            // `levels()`.
            Val::V(Scalar::Array(items)) => {
                let held = crate::problem::Held::of_element(&SEMI_STRUCTURED);
                for (i, x) in items.into_iter().enumerate() {
                    if !f(Suffix::Index(i, held), Element::Computed(x))? {
                        break;
                    }
                }
                return Ok(());
            }
            Val::V(v) => return not_collection(shown_scalar(v)),
            Val::Cells(..) => unreachable!("a column's cells are a sequence"),
        };
        let value = match ty {
            Some(FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. }) => value,
            // A semi-structured value, and a value whose type the evaluator
            // does not know: a list's items and a map's entries, each a
            // semi-structured value.
            None | Some(FieldType::SemiStructured) => {
                let semi = Some(&SEMI_STRUCTURED);
                return match a.semi_structured()? {
                    SemiNode::List(n) => {
                        let held = crate::problem::Held::of_element(&SEMI_STRUCTURED);
                        for i in 0..n {
                            if !f(Suffix::Index(i, held), Element::Held(a.item(i), semi))? {
                                break;
                            }
                        }
                        Ok(())
                    }
                    SemiNode::Map(entries) => {
                        for (i, (k, x)) in entries.into_iter().enumerate() {
                            if !f(Suffix::Key(k, i), Element::Held(x, semi))? {
                                break;
                            }
                        }
                        Ok(())
                    }
                    node => not_collection(crate::rules::Shown::Kind(node.kind().to_string())),
                };
            }
            Some(ft) => {
                return not_collection(crate::rules::Shown::Kind(Ty::of(ft, None).describe()));
            }
        };
        let ordered =
            kind == Collection::IndexMap || matches!(ty, Some(FieldType::IndexMap { .. }));
        a.map(value, ordered)?;
        let mut entries = Vec::new();
        a.each_entry(value, ordered, |i, e| {
            if let Ok((k, x)) = e {
                let suffix = if ordered {
                    Suffix::Item(i)
                } else {
                    Suffix::Key(k, i)
                };
                entries.push((suffix, x));
            }
        });
        for (suffix, x) in entries {
            if !f(suffix, Element::Held(x, Some(value.as_ref())))? {
                break;
            }
        }
        Ok(())
    }

    /// The kind of a value, as a message names it: the kind of a value of
    /// `type_semi_structured()`, or of a value whose type the evaluator does
    /// not know ([`SemiNode::kind`]), and the type of another.
    fn kind_of(&self, v: Val<'l, A>) -> String {
        match v {
            Val::V(s) => s.kind(),
            Val::Cells(_, ft) => Ty::Array(Box::new(Ty::of(ft, None))).describe(),
            Val::R(a, ty) => match ty.map(FieldType::present) {
                None | Some(FieldType::SemiStructured) => a
                    .semi_structured()
                    .map_or_else(|_| Ty::Any.describe(), |n| n.kind().to_string()),
                Some(ft) => Ty::of(ft, None).describe(),
            },
        }
    }

    /// The name of the variant of a value that `is_variant()` tests, where
    /// the lookup holds no enum of the value's type: the value's text, or the
    /// member `tag` of a map that names the variant, read as a
    /// semi-structured value.
    fn variant_name(&self, v: Val<'l, A>, tag: &VariantTag) -> Result<String, Failure> {
        let not_enum = |found| Box::new(EvalError::NotVariant(found));
        let a = match v {
            Val::V(Scalar::Str(s)) if !matches!(tag, VariantTag::Member(_)) => return Ok(s),
            Val::V(s) => return Err(not_enum(shown_scalar(s))),
            Val::Cells(..) => return Err(not_enum(crate::rules::Shown::Kind(self.kind_of(v)))),
            Val::R(a, _) => a,
        };
        let node = a.semi_structured()?;
        match (tag, node) {
            (VariantTag::UnitOnly | VariantTag::Unknown, SemiNode::Character(s)) => {
                Ok(s.into_owned())
            }
            (VariantTag::Unknown, SemiNode::Map(_)) => Err(Box::new(EvalError::UnknownEnum)),
            (VariantTag::Member(m), SemiNode::Map(entries)) => entries
                .into_iter()
                .find(|(k, _)| k == m)
                .and_then(|(_, x)| match x.semi_structured() {
                    Ok(SemiNode::Character(s)) => Some(s.into_owned()),
                    _ => None,
                })
                .ok_or_else(|| Box::new(EvalError::NoVariantMember(m.to_string()))),
            _ => Err(not_enum(semi_scalar(a).map_or_else(
                |_| crate::rules::Shown::Kind(Ty::Any.describe()),
                shown_scalar,
            ))),
        }
    }
}

/// A value with dimensions, as the host form holds it.
enum Extent<'a, A> {
    Dense(Dense<A>),
    Sparse(Sparse<A>),
    Table(Table<'a, A>),
}

impl<'a, A: Access<'a>> Extent<'a, A> {
    /// The dimensions, and whether the value is a table.
    fn shape(self) -> (Vec<u64>, bool) {
        match self {
            Extent::Dense(d) => (d.shape, false),
            Extent::Sparse(s) => (s.shape.to_vec(), false),
            Extent::Table(t) => (vec![t.rows, t.columns.len() as u64], true),
        }
    }

    /// The names of the dimension at `at`, 0 for the rows and 1 for the
    /// columns, of the value `a`: a reference to the host's strings where the
    /// host holds them in one vector. Empty for a dimension of size 0, whose
    /// names a host such as R cannot hold; absent for a dimension of a matrix
    /// with elements and without names; `None` for a dimension that the value
    /// does not have, and for the rows of a table.
    fn names<'l>(self, a: A, at: usize) -> Option<Result<Val<'l, A>, Absent>> {
        let held = |names: Names<A>| Val::R(names.seq, Some(&*NAMES));
        let of = |size: u64, dimnames: Option<Dimnames<A>>| {
            if size == 0 {
                return Ok(Val::V(Scalar::Array(Vec::new())));
            }
            dimnames
                .and_then(|names| names.into_iter().nth(at).flatten())
                .map(held)
                .ok_or(Absent)
        };
        match self {
            Extent::Dense(d) if at < d.shape.len() => Some(of(d.shape[at], d.dimnames)),
            Extent::Sparse(s) => Some(of(s.shape[at], s.dimnames)),
            Extent::Table(t) if at == 1 => Some(Ok(match a.column_names() {
                Some(names) => held(names),
                None => Val::V(Scalar::Array(
                    t.columns
                        .into_iter()
                        .map(|(name, _)| Scalar::Str(name.into_owned()))
                        .collect(),
                )),
            })),
            _ => None,
        }
    }
}

/// What an operator that reads the dimensions of a value takes.
fn takes_extent(op: Op) -> Takes {
    match op {
        Op::Rownames => Takes::Matrix,
        Op::ColumnTypes => Takes::Table,
        _ => Takes::TableOrMatrix,
    }
}

/// Whether `ft` is a vector of strings, none of them missing.
fn is_text(ft: &FieldType) -> bool {
    matches!(ft.present(), FieldType::Vec { element, .. }
        if matches!(**element, FieldType::Character(_)))
}

/// Whether the strings of `x` are those of `y` with some left out and the order
/// kept, in one pass over both, each read in place by blocks.
fn text_subsequence<'a, A: Access<'a>>(x: A, y: A) -> Result<bool, Failure> {
    let FieldType::Vec { element, .. } = &*NAMES else {
        unreachable!("the names of a dimension are a vector")
    };
    let (n, m) = (x.vec(element.as_ref())?, y.vec(element.as_ref())?);
    let block = |a: A, start: usize, len: usize| -> Result<Vec<Option<Cow<'a, str>>>, Failure> {
        let end = (start + TEXT_BLOCK).min(len);
        let mut out = Vec::with_capacity(end - start);
        let mut failed = None;
        a.each_character_in(start, end, |_, s| match s {
            Ok(s) => out.push(s),
            Err(e) => failed = failed.take().or(Some(e)),
        });
        failed.map_or(Ok(out), |e| Err(e.into()))
    };
    // The strings of `x` before `found` are matched, `wanted` holds those from
    // `at`, and `start` is the place of the next block of `y`.
    let (mut found, mut at, mut start) = (0, 0, 0);
    let mut wanted = block(x, 0, n)?;
    while found < n && n - found <= m - start {
        for s in block(y, start, m)? {
            if wanted[found - at] == s {
                found += 1;
                if found == n {
                    return Ok(true);
                }
                if found - at == wanted.len() {
                    at = found;
                    wanted = block(x, at, n)?;
                }
            }
        }
        start = (start + TEXT_BLOCK).min(m);
    }
    Ok(found == n)
}

/// The strings that [`text_subsequence`] reads at a time.
const TEXT_BLOCK: usize = 4096;

/// The handle and the element type of a reference to a sequence: a value of
/// a `vec()` type, or a column's cells; `None` for another value.
pub(super) fn sequence<'l, A: Copy>(v: &Val<'l, A>) -> Option<(A, &'l FieldType)> {
    match v {
        Val::R(a, Some(ft)) => match ft.present() {
            FieldType::Vec { element, .. } => Some((*a, element.as_ref())),
            _ => None,
        },
        Val::Cells(a, ft) => Some((*a, *ft)),
        _ => None,
    }
}

fn strings(items: &[Box<str>]) -> Scalar {
    Scalar::Array(items.iter().map(|s| Scalar::Str(s.to_string())).collect())
}

/// Whether items `0..n` of a vector hold `needle`, scanning doubles and
/// integers in place.
fn contains<'a, A: Access<'a>>(
    a: A,
    element: &FieldType,
    n: usize,
    needle: &Scalar,
    lookup: &dyn TypeLookup,
) -> Result<bool, Failure> {
    match (element.present(), needle) {
        (FieldType::Double(_) | FieldType::Integer(_), Scalar::Num(x)) => {
            if let Some(s) = a.f64_slice() {
                return Ok(s[..n.min(s.len())].iter().any(|&v| {
                    !crate::access::is_na_real(v) && scalar_eq(&Scalar::Num(v), needle)
                }));
            }
            if let Some(s) = a.i32_slice() {
                return Ok(s[..n.min(s.len())]
                    .iter()
                    .any(|&v| v != i32::MIN && f64::from(v) == *x));
            }
            vector_contains(a, element, n, needle, lookup)
        }
        _ => vector_contains(a, element, n, needle, lookup),
    }
}

/// Whether items `0..n` of a vector hold `needle`, read in blocks until the
/// first match.
fn vector_contains<'a, A: Access<'a>>(
    a: A,
    element: &FieldType,
    n: usize,
    needle: &Scalar,
    lookup: &dyn TypeLookup,
) -> Result<bool, Failure> {
    let mut found = false;
    each_item(a, element, n, lookup, |x| {
        found = scalar_eq(&x, needle);
        !found
    })?;
    Ok(found)
}

/// Whether items `0..n` of a vector are in order, scanning doubles in
/// place.
fn monotone<'a, A: Access<'a>>(
    a: A,
    element: &FieldType,
    n: usize,
    non_increasing: bool,
    lookup: &dyn TypeLookup,
) -> Result<Scalar, Failure> {
    let ok_pair = |o: Option<Ordering>| match o {
        Some(Ordering::Less) => !non_increasing,
        Some(Ordering::Greater) => non_increasing,
        Some(Ordering::Equal) => true,
        None => false,
    };
    let unordered = || Box::new(EvalError::Unordered);
    let inner = element.present();
    if matches!(inner, FieldType::Double(_))
        && let Some(s) = a.f64_slice()
    {
        let s = &s[..n.min(s.len())];
        let mut ok = true;
        for (i, &x) in s.iter().enumerate() {
            if crate::access::is_na_real(x) {
                return Err(unordered());
            }
            if i > 0 {
                ok &= ok_pair(s[i - 1].partial_cmp(&x));
            }
        }
        return Ok(Scalar::Bool(ok));
    }
    // Numbers, dates, and date-times streamed in place; `NA` is not
    // ordered.
    let mut prev: Option<f64> = None;
    let (mut ok, mut missing) = (true, false);
    let mut step = |r: Option<f64>| match r {
        None => missing = true,
        Some(x) => {
            if let Some(p) = prev {
                ok &= ok_pair(p.partial_cmp(&x));
            }
            prev = Some(x);
        }
    };
    match inner {
        FieldType::Double(_) => a.each_double(n, |_, r| step(r.ok().flatten())),
        FieldType::Integer(_) => a.each_integer(n, |_, r| step(r.ok().flatten().map(|x| x as f64))),
        FieldType::Date => a.each_date(n, |_, r| step(r.ok().flatten().map(|d| d as f64))),
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
            a.each_datetime(n, |_, r| step(r.ok().flatten().map(|m| m as f64)))
        }
        _ => {
            let items = read_items(a, element, n, lookup)?;
            let mut ok = true;
            for w in items.windows(2) {
                ok &= ok_pair(scalar_cmp(&w[0], &w[1]).map_err(|_| unordered())?);
            }
            return Ok(Scalar::Bool(ok));
        }
    }
    if missing {
        Err(unordered())
    } else {
        Ok(Scalar::Bool(ok))
    }
}

/// Items `0..n` of a vector of numbers, passed to `f` in order and read in
/// place; whether none is missing.
fn each_number<'a, A: Access<'a>>(
    a: A,
    element: &FieldType,
    n: usize,
    op: Op,
    mut f: impl FnMut(f64),
) -> Result<bool, Failure> {
    let inner = element.present();
    if matches!(inner, FieldType::Double(_))
        && let Some(s) = a.f64_slice()
    {
        for &x in &s[..n.min(s.len())] {
            if crate::access::is_na_real(x) {
                return Ok(false);
            }
            f(x);
        }
        return Ok(true);
    }
    let mut whole = true;
    match inner {
        FieldType::Double(_) => a.each_double(n, |_, r| match r.ok().flatten() {
            Some(x) => f(x),
            None => whole = false,
        }),
        FieldType::Integer(_) => a.each_integer(n, |_, r| match r.ok().flatten() {
            Some(x) => f(x as f64),
            None => whole = false,
        }),
        _ => {
            return Err(kind_error(
                op.operator(),
                Takes::NumberArray,
                Ty::Array(Box::new(Ty::of(element, None))).describe(),
            ));
        }
    }
    Ok(whole)
}

/// `sum()`, `mean()`, `median()`, `min()`, `max()`, `sd()`, `var()`, or
/// `quantile()` of numbers: the sum is exact, rounded once, and the mean is
/// that sum over the count; each is `NaN` of numbers that hold it.
pub(super) struct Reduce {
    op: Op,
    sum: ExactSum,
    n: u64,
    extreme: f64,
    /// The numbers of a median, a standard deviation, a variance, or a
    /// quantile.
    values: Vec<f64>,
    /// Whether one of `values` is `NaN`.
    has_nan: bool,
    /// The probability of a quantile.
    p: f64,
}

impl Reduce {
    pub fn new(op: Op) -> Reduce {
        Reduce {
            op,
            sum: ExactSum::default(),
            n: 0,
            extreme: if op == Op::Min {
                f64::INFINITY
            } else {
                f64::NEG_INFINITY
            },
            values: Vec::new(),
            has_nan: false,
            p: 0.0,
        }
    }

    /// The quantile at the probability `p`, an error where `p` is no number
    /// from 0 to 1.
    pub fn quantile(p: &Scalar) -> Result<Reduce, Failure> {
        let p = match p.number() {
            Some(x) if (0.0..=1.0).contains(&x) => x,
            _ => return Err(Box::new(EvalError::Probability(shown_scalar(p.clone())))),
        };
        Ok(Reduce {
            p,
            ..Reduce::new(Op::Quantile)
        })
    }

    pub fn push(&mut self, x: f64) {
        self.n += 1;
        match self.op {
            Op::Sum | Op::Mean => self.sum.add(x),
            Op::Median | Op::Sd | Op::Variance | Op::Quantile => {
                self.has_nan |= x.is_nan();
                self.values.push(x);
            }
            _ if x.is_nan() || self.extreme.is_nan() => self.extreme = f64::NAN,
            Op::Min => self.extreme = extreme(true, self.extreme, x),
            _ => self.extreme = extreme(false, self.extreme, x),
        }
    }

    /// The value of the numbers. That of too few, such as the mean of none and the
    /// standard deviation of one, is an error where `refuses_nan`; elsewhere it is `NaN`,
    /// and the least and the greatest of none are missing.
    pub fn finish(self, refuses_nan: bool) -> Result<Scalar, Failure> {
        let fewest = match self.op {
            Op::Sum => 0,
            Op::Sd | Op::Variance => 2,
            _ => 1,
        };
        if self.n < fewest {
            return match self.op {
                op if refuses_nan => Err(Box::new(EvalError::NoValue {
                    op: op.operator(),
                    one: self.n == 1,
                })),
                Op::Min | Op::Max => Ok(Scalar::Null),
                _ => Ok(Scalar::Num(f64::NAN)),
            };
        }
        // The selection of a median and a quantile takes numbers that have an order.
        if self.has_nan {
            return Ok(Scalar::Num(f64::NAN));
        }
        Ok(Scalar::Num(match self.op {
            Op::Sum => self.sum.value(),
            Op::Mean => self.sum.mean(self.n),
            Op::Median => median(&mut { self.values }),
            Op::Sd => sd(&self.values).unwrap_or(f64::NAN),
            Op::Variance => variance(&self.values).unwrap_or(f64::NAN),
            Op::Quantile => quantile7(&mut { self.values }, self.p),
            _ => self.extreme,
        }))
    }
}

/// The middle number of `xs`, or the mean of the two middle ones: their sum,
/// rounded once, over 2, also where the sum is beyond the doubles. `xs` is not empty and holds no `NaN`; the selection
/// reorders it.
pub(super) fn median(xs: &mut [f64]) -> f64 {
    let n = xs.len();
    let mid = n / 2;
    let (_, &mut hi, _) = xs.select_nth_unstable_by(mid, f64::total_cmp);
    if n % 2 == 1 {
        return hi;
    }
    let lo = xs[..mid].iter().copied().fold(f64::NEG_INFINITY, f64::max);
    lo.midpoint(hi)
}

/// The sample variance of `xs`, over n − 1: the squares of the deviations
/// from the mean, the exact sum of `xs` rounded once over n, summed exactly
/// and rounded once, so that the result does not depend on the order of
/// `xs`; `None` for fewer than two numbers. A variance beyond the greatest double
/// is `Inf`, and one below the least is 0.
pub(super) fn variance(xs: &[f64]) -> Option<f64> {
    (xs.len() > 1).then(|| Moments::of(xs).variance())
}

/// The sample standard deviation of `xs`, the square root of [`variance()`], also
/// where the variance is beyond the doubles; `None` for fewer than two numbers.
pub(super) fn sd(xs: &[f64]) -> Option<f64> {
    (xs.len() > 1).then(|| Moments::of(xs).sd())
}

/// The mean and the variance of numbers, each multiplied by a power of 2.
struct Moments {
    /// The mean of the numbers times `by`.
    mean: f64,
    /// The variance of the numbers times `by`, 0 for one number.
    variance: f64,
    /// 1, or the power of 2 that brings the greatest magnitude near 1.
    by: f64,
}

impl Moments {
    /// The moments of `xs`, which is not empty: of the numbers as they are, or, where the
    /// sum or a square leaves the normal doubles, of the numbers times a power of 2.
    /// The variance of equal numbers is 0, also where their mean, whose sum is rounded, is
    /// another number: that of three times 0.1 is 0.10000000000000002.
    fn of(xs: &[f64]) -> Moments {
        // The comparison ends at the first number that differs.
        if xs[0].is_finite() && xs.iter().all(|&x| x == xs[0]) {
            let (n, by) = (xs.len() as f64, to_one(xs[0].abs()));
            return Moments {
                // The sum of `n` equal numbers, rounded once, is this product. That of
                // zeros is 0 and never -0.
                mean: xs[0] * by * n / n + 0.0,
                variance: 0.0,
                by,
            };
        }
        let (made, squares) = Moments::times(xs, 1.0);
        // Each square below the normal doubles is off by at most half the least double, so
        // that a sum of squares from here on keeps every digit.
        let least = f64::MIN_POSITIVE / f64::EPSILON * xs.len() as f64;
        if squares >= least && squares.is_finite() {
            return made;
        }
        let most = xs.iter().fold(0.0f64, |m, x| m.max(x.abs()));
        if !most.is_finite() {
            return made;
        }
        Moments::times(xs, to_one(most)).0
    }

    /// The moments of `xs` times `by`, and the sum of the squares of the deviations.
    fn times(xs: &[f64], by: f64) -> (Moments, f64) {
        let n = xs.len();
        let mut sum = ExactSum::default();
        for &x in xs {
            sum.add(x * by);
        }
        let mean = sum.value() / n as f64;
        let mut squares = ExactSum::default();
        for &x in xs {
            let d = x * by - mean;
            squares.add(d * d);
        }
        let squares = squares.value();
        let variance = squares / (n.max(2) - 1) as f64;
        (Moments { mean, variance, by }, squares)
    }

    /// The mean of the numbers, as [`ExactSum::mean()`] gives it.
    fn mean(&self) -> f64 {
        let mean = self.mean / self.by;
        match self.mean.is_finite() {
            true => mean.clamp(-f64::MAX, f64::MAX),
            false => mean,
        }
    }

    fn variance(&self) -> f64 {
        self.variance / self.by / self.by
    }

    fn sd(&self) -> f64 {
        self.variance.sqrt() / self.by
    }
}

/// The statistics of finite numbers, each as the function of its name gives it.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Statistics {
    /// How many numbers they are of.
    pub n: u64,
    pub mean: f64,
    /// `None` for one number, which has no standard deviation.
    pub sd: Option<f64>,
    pub lower_quartile: f64,
    pub median: f64,
    pub upper_quartile: f64,
}

impl Statistics {
    /// The statistics of `xs`, which it may reorder; `None` where `xs` is empty.
    pub fn of(xs: &mut [f64]) -> Option<Statistics> {
        if xs.is_empty() {
            return None;
        }
        let moments = Moments::of(xs);
        Some(Statistics {
            n: xs.len() as u64,
            mean: moments.mean(),
            sd: (xs.len() > 1).then(|| moments.sd()),
            median: median(xs),
            lower_quartile: quantile7(xs, 0.25),
            upper_quartile: quantile7(xs, 0.75),
        })
    }
}

/// The quantile of `xs` at the probability `p`, R's type 7, computed as R
/// computes it: with the 1-based index `h = 1 + (n − 1) p`, the order
/// statistic `a` at `floor(h)`, and `b` at `ceiling(h)`, the quantile is `a`,
/// or `(1 − f) a + f b` with `f = h − floor(h)` where `h` is not whole and `b`
/// differs from `a`. `xs` is not empty and holds no `NaN`; `p` is in [0, 1];
/// the selection reorders `xs`.
pub(super) fn quantile7(xs: &mut [f64], p: f64) -> f64 {
    let n = xs.len();
    let index = 1.0 + (n - 1) as f64 * p;
    let lo = index.floor();
    let at = lo as usize - 1;
    let (_, &mut a, above) = xs.select_nth_unstable_by(at, f64::total_cmp);
    if index <= lo || above.is_empty() {
        return a;
    }
    let b = above.iter().copied().fold(f64::INFINITY, f64::min);
    if b == a {
        return a;
    }
    let f = index - lo;
    (1.0 - f) * a + f * b
}

/// Whether an element of an array is missing: `null`, or R's missing double.
fn missing_element(x: &Scalar) -> bool {
    match x {
        Scalar::Null => true,
        Scalar::Num(v) => crate::access::is_na_real(*v),
        _ => false,
    }
}

/// The number of distinct elements of `xs`: the missing ones count as one
/// value, `NaN` as another, and `-0` is `0`, as R's `length(unique(xs))`
/// counts them, at every depth of an array. An element that compares to no
/// value, such as a map of a semi-structured value ([`Scalar::Other`]), is
/// refused, as the other operators refuse it.
fn distinct(xs: &[Scalar], op: Operator) -> Result<usize, Failure> {
    #[derive(Hash, PartialEq, Eq)]
    enum Key<'s> {
        Missing,
        Bool(bool),
        Num(u64),
        Str(&'s str),
        Date(i64),
        DateTime(i64),
        Civil(i64),
        Array(Vec<Key<'s>>),
    }
    fn key<'s>(x: &'s Scalar, op: Operator) -> Result<Key<'s>, Failure> {
        Ok(match x {
            x if missing_element(x) => Key::Missing,
            Scalar::Bool(b) => Key::Bool(*b),
            Scalar::Num(v) if v.is_nan() => Key::Num(f64::NAN.to_bits()),
            Scalar::Num(v) => Key::Num((if *v == 0.0 { 0.0 } else { *v }).to_bits()),
            Scalar::Str(t) => Key::Str(t),
            Scalar::Date(d) => Key::Date(*d),
            Scalar::DateTime(t) => Key::DateTime(*t),
            Scalar::Civil(t) => Key::Civil(*t),
            Scalar::Array(xs) => {
                Key::Array(xs.iter().map(|x| key(x, op)).collect::<Result<_, _>>()?)
            }
            other => return Err(operand_error(op, Takes::Elements, other)),
        })
    }
    let mut seen: hashbrown::HashSet<Key<'_>> = hashbrown::HashSet::new();
    for x in xs {
        seen.insert(key(x, op)?);
    }
    Ok(seen.len())
}

/// -1, 0, or 1, as `x` is negative, zero, or positive, and `NaN` for `NaN`;
/// the sign of `-0` is 0, as in R.
pub(super) fn sign(x: f64) -> f64 {
    if x > 0.0 {
        1.0
    } else if x < 0.0 {
        -1.0
    } else if x == 0.0 {
        0.0
    } else {
        x
    }
}

/// The least or the greatest of numbers, `NaN` where one is; `-0` is below
/// `0`, so that the result does not depend on the order of the numbers.
pub(super) fn extreme(least: bool, a: f64, b: f64) -> f64 {
    if a.is_nan() || b.is_nan() {
        f64::NAN
    } else if (a.total_cmp(&b) == Ordering::Less) == least {
        a
    } else {
        b
    }
}

/// Whether a power has no real value: a negative number to a power that is not
/// a whole number. `-Inf` has one, as in the library's function: `Inf` for a positive power
/// and 0 for a negative one.
#[inline]
pub(super) fn power_undefined(x: f64, y: f64) -> bool {
    x < 0.0 && x.is_finite() && y.is_finite() && y.fract() != 0.0
}

/// `x^y` by the function `power` of the session's library ([`crate::math`]),
/// except for a base of 0 with a negative exponent, and by products for the
/// exponents 2, 3, and 4 ([`small_power()`]).
#[inline]
pub(super) fn power_of(power: crate::math::Power, x: f64, y: f64) -> f64 {
    if matches!(y, 2.0 | 3.0 | 4.0) {
        small_power(power, x, y)
    } else {
        power.of(x, y)
    }
}

/// `x^y` where `x` or `y` may be a `NaN`: 1 where `x` is 1 or `y` is 0, a `NaN`
/// as the other included, as in R, and `power` elsewhere.
///
/// The test stands before the library's function: for a signaling `NaN`, `pow()`
/// of glibc gives a `NaN` in both cases, where that of macOS gives 1.
#[inline(always)]
pub(super) fn one_or(x: f64, y: f64, power: impl FnOnce() -> f64) -> f64 {
    if x == 1.0 || y == 0.0 { 1.0 } else { power() }
}

/// `x^y` for the exponents 2, 3, and 4. `x^2` is `x * x`, one rounded product,
/// as in R. `x^3` and `x^4` are the nearest doubles, by products, where
/// [`has_exact_products()`] admits `x`.
///
/// It stays out of line: with the products in [`power_of()`], the compiler
/// calls a function for each cell of every other power, a sixth of its time.
#[inline(never)]
fn small_power(power: crate::math::Power, x: f64, y: f64) -> f64 {
    if y == 2.0 {
        x * x
    } else if !has_exact_products(x) {
        power.of(x, y)
    } else if y == 3.0 {
        cube(x)
    } else {
        fourth_power(x)
    }
}

/// The remainder of floored division, of the sign of `y`, as R's `%%` and
/// Python's `%`: `x - floor_div(x, y) * y`, computed from `fmod`, which is
/// exact. A remainder of 0 is `0`, never `-0`. Where the sum of `fmod` and
/// `y` rounds to `y`, as of a tiny negative `x`, the remainder is 0, as in R,
/// which gives the sum for a `y` above 2^52 in size.
///
/// The sign of a row chooses between two values, a select, since a branch on
/// it mispredicts over rows of both signs; the one branch is of a value equal
/// to `y`, which is rare.
pub(super) fn floored_mod(x: f64, y: f64) -> f64 {
    let r = x % y;
    let m = if (r < 0.0) != (y < 0.0) { r + y } else { r };
    if m == y {
        return if r == 0.0 || y.abs() <= 1.0 / f64::EPSILON {
            0.0
        } else {
            m
        };
    }
    // `-0.0 + 0.0` is `0.0`.
    m + 0.0
}

/// Floored division, the greatest whole number at most `x / y`, as R's `%/%`
/// and Python's `//`; Python's algorithm, so that `x` equals
/// `floor_div(x, y) * y + floored_mod(x, y)` where both are finite.
pub(super) fn floor_div(x: f64, y: f64) -> f64 {
    let m = x % y;
    let mut d = (x - m) / y;
    if m != 0.0 && (y < 0.0) != (m < 0.0) {
        d -= 1.0;
    }
    if d == 0.0 {
        return (0.0f64).copysign(x / y);
    }
    if !d.is_finite() {
        return (x / y).floor();
    }
    let f = d.floor();
    if d - f > 0.5 { f + 1.0 } else { f }
}

/// The largest magnitude of R's integers; `i32::MIN` is R's missing integer.
pub(super) const INTEGER_MAX: f64 = i32::MAX as f64;

/// The error of `x` as an integer: `x` is not whole, is outside R's integers, or is `NaN`.
pub(super) fn integer_error(x: f64) -> Option<Undefined> {
    if x.is_finite() && x.fract() != 0.0 {
        Some(Undefined::NotWhole)
    } else if x.is_nan() {
        Some(Undefined::IntegerOfNan)
    } else if x.abs() <= INTEGER_MAX {
        None
    } else {
        Some(Undefined::IntegerOverflow)
    }
}

/// `op` of the operands `a`. An operation on numbers without a value, such as
/// `0 / 0`, is an error where `refuses_nan`, and `NaN` elsewhere; so is a choice of an
/// item among none, which is missing elsewhere.
fn apply(op: Op, a: &[Scalar], refuses_nan: bool) -> Result<Scalar, Failure> {
    let bool_ = |b: bool| Ok(Scalar::Bool(b));
    let undefined = |cause: Undefined| match refuses_nan {
        true => Err(cause.into()),
        false => Ok(Scalar::Num(f64::NAN)),
    };
    // The result `v` of an operation whose other faults are tested: `NaN` of operands that
    // are not follows from infinite ones.
    let number = |v: f64, operands: &[f64]| match v.is_nan() {
        true if !operands.iter().any(|x| x.is_nan()) => undefined(Undefined::InfiniteValues),
        _ => Ok(Scalar::Num(v)),
    };
    match op {
        // A comparison with `NaN` is false, and `!=` is true.
        Op::Eq | Op::Ne if a.iter().any(is_nan) => bool_(op == Op::Ne),
        Op::Eq => bool_(scalar_eq(&a[0], &a[1])),
        Op::Ne => bool_(!scalar_eq(&a[0], &a[1])),
        Op::Lt | Op::Le | Op::Gt | Op::Ge => {
            let Some(o) = scalar_cmp(&a[0], &a[1])? else {
                return bool_(false);
            };
            bool_(match op {
                Op::Lt => o == Ordering::Less,
                Op::Le => o != Ordering::Greater,
                Op::Gt => o == Ordering::Greater,
                _ => o != Ordering::Less,
            })
        }
        Op::Not => bool_(!want_bool(&a[0], Condition::Not)?),
        Op::Sum | Op::Mean | Op::Median | Op::Min | Op::Max | Op::Sd | Op::Variance
            if a.len() == 1 && matches!(a[0], Scalar::Array(_)) =>
        {
            let Scalar::Array(xs) = &a[0] else {
                unreachable!()
            };
            let mut r = Reduce::new(op);
            for x in xs {
                r.push(want_element(x, op)?);
            }
            r.finish(refuses_nan)
        }
        Op::Quantile if matches!(a[0], Scalar::Array(_)) => {
            let Scalar::Array(xs) = &a[0] else {
                unreachable!()
            };
            let mut r = Reduce::quantile(&a[1])?;
            for x in xs {
                r.push(want_element(x, op)?);
            }
            r.finish(refuses_nan)
        }
        Op::Sum | Op::Mean | Op::Median | Op::Sd | Op::Variance | Op::Quantile => {
            Err(operand_error(op.operator(), Takes::NumberArray, &a[0]))
        }
        Op::Sqrt => match want_number(&a[0], op)? {
            x if x < 0.0 => undefined(Undefined::NegativeRoot),
            x => Ok(Scalar::Num(x.sqrt())),
        },
        Op::Log => match want_number(&a[0], op)? {
            x if x < 0.0 => undefined(Undefined::NegativeLog),
            x => Ok(Scalar::Num(crate::math::log(x))),
        },
        Op::Exp => Ok(Scalar::Num(crate::math::exp(want_number(&a[0], op)?))),
        Op::Log10 | Op::Log2 => match want_number(&a[0], op)? {
            x if x < 0.0 => undefined(Undefined::NegativeLog),
            x if op == Op::Log10 => Ok(Scalar::Num(crate::math::log10(x))),
            x => Ok(Scalar::Num(crate::math::log2(x))),
        },
        Op::Log1p => match want_number(&a[0], op)? {
            x if x < -1.0 => undefined(Undefined::NegativeLog),
            x => Ok(Scalar::Num(crate::math::log1p(x))),
        },
        Op::Sign => Ok(Scalar::Num(sign(want_number(&a[0], op)?))),
        Op::Trunc => Ok(Scalar::Num(want_number(&a[0], op)?.trunc())),
        // `NaN` as a missing value; the evaluator of a rule gives one that is absent.
        Op::NanToMissing => Ok(match want_number(&a[0], op)? {
            x if x.is_nan() => Scalar::Null,
            x => Scalar::Num(x),
        }),
        Op::AsInteger => {
            let x = want_number(&a[0], op)?;
            match integer_error(x) {
                Some(e) => Err(e.into()),
                None => Ok(Scalar::Num(x)),
            }
        }
        Op::AsDouble => Ok(Scalar::Num(want_number(&a[0], op)?)),
        Op::InBounds => {
            let p = want_number(&a[0], op)?;
            let n = want_number(&a[1], op)?;
            bool_(p >= 0.0 && p < n)
        }
        Op::Pow => {
            let (x, y) = (want_number(&a[0], op)?, want_number(&a[1], op)?);
            match (x, y) {
                (x, y) if power_undefined(x, y) => undefined(Undefined::NegativePower),
                // The library gives `-Inf` for `-0` to a negative odd power.
                (0.0, y) if y < 0.0 => Ok(Scalar::Num(f64::INFINITY)),
                _ => Ok(Scalar::Num(one_or(x, y, || {
                    power_of(crate::math::power(), x, y)
                }))),
            }
        }
        Op::N | Op::Count | Op::Cor | Op::Rank | Op::RowNumber => Err(Box::new(
            EvalError::Misplaced(Misplaced::Aggregate(op.operator())),
        )),
        Op::Required => undefined(Undefined::MissingValue),
        Op::OmitMissing => match &a[0] {
            Scalar::Array(xs) => {
                let present = xs.iter().filter(|x| !missing_element(x));
                Ok(Scalar::Array(present.cloned().collect()))
            }
            other => Err(operand_error(op.operator(), Takes::Array, other)),
        },
        Op::NDistinct | Op::NaCount | Op::NNonmissing | Op::First | Op::Last => {
            let Scalar::Array(xs) = &a[0] else {
                return Err(operand_error(op.operator(), Takes::Array, &a[0]));
            };
            match op {
                Op::NDistinct => Ok(Scalar::Num(distinct(xs, op.operator())? as f64)),
                Op::NaCount | Op::NNonmissing => {
                    let missing = xs.iter().filter(|x| missing_element(x)).count();
                    let n = if op == Op::NaCount {
                        missing
                    } else {
                        xs.len() - missing
                    };
                    Ok(Scalar::Num(n as f64))
                }
                _ => {
                    let x = if op == Op::First {
                        xs.first()
                    } else {
                        xs.last()
                    };
                    match x {
                        Some(x) => Ok(x.clone()),
                        None if !refuses_nan => Ok(Scalar::Null),
                        None => Err(Box::new(EvalError::NoValue {
                            op: op.operator(),
                            one: false,
                        })),
                    }
                }
            }
        }
        Op::Abs => Ok(Scalar::Num(want_number(&a[0], op)?.abs())),
        Op::Nchar => match &a[0] {
            Scalar::Str(s) => Ok(Scalar::Num(s.chars().count() as f64)),
            other => Err(operand_error(op.operator(), Takes::String, other)),
        },
        Op::ParseDouble => match &a[0] {
            Scalar::Str(s) => Ok(Scalar::Num(super::read_text::double(s)?)),
            other => Err(operand_error(op.operator(), Takes::String, other)),
        },
        Op::ParseDate => match (&a[0], a.get(1)) {
            (Scalar::Str(s), Some(Scalar::DateFormat(format))) => Ok(Scalar::Date(
                super::read_text::date(s, Some(format))?.into(),
            )),
            (Scalar::Str(s), _) => Ok(Scalar::Date(super::read_text::date(s, None)?.into())),
            (other, _) => Err(operand_error(op.operator(), Takes::String, other)),
        },
        Op::ParseInstant => match (&a[0], a.get(1)) {
            (Scalar::Str(s), Some(Scalar::Zone(zone))) => {
                Ok(Scalar::DateTime(super::read_text::instant(s, Some(zone))?))
            }
            (Scalar::Str(s), _) => Ok(Scalar::DateTime(super::read_text::instant(s, None)?)),
            (other, _) => Err(operand_error(op.operator(), Takes::String, other)),
        },
        Op::ParseCivilDatetime => match &a[0] {
            Scalar::Str(s) => Ok(Scalar::Civil(super::read_text::civil(s)?)),
            other => Err(operand_error(op.operator(), Takes::String, other)),
        },
        Op::WithTimeZone => match &a[0] {
            Scalar::DateTime(t) => Ok(Scalar::DateTime(*t)),
            other => Err(operand_error(op.operator(), Takes::Instant, other)),
        },
        Op::Between(unit) => match (&a[0], &a[1], a.get(2)) {
            (Scalar::DateTime(x), Scalar::DateTime(y), Some(Scalar::Zone(zone))) => {
                Ok(years_in_zone(*x, *y, |t| zone.clock(t)).map_or(Scalar::Null, Scalar::Num))
            }
            (Scalar::DateTime(x), Scalar::DateTime(y), _) if unit != TimeUnit::Year => {
                Ok(Scalar::Num(unit.between(*x, *y)))
            }
            (Scalar::Date(x), Scalar::Date(y), _) if unit.is_of_dates() => {
                Ok(Scalar::Num(unit.between_dates(*x, *y)))
            }
            (x, y, _) => {
                let is_time = |v: &Scalar| match v {
                    Scalar::DateTime(_) => true,
                    Scalar::Date(_) => unit.is_of_dates(),
                    _ => false,
                };
                let found = if is_time(x) { y } else { x };
                let takes = match unit {
                    _ if unit.is_of_dates() => Takes::TwoTimes,
                    _ => Takes::Instants,
                };
                Err(operand_error(op.operator(), takes, found))
            }
        },
        Op::Part(part) => {
            let clock = match (&a[0], a.get(1)) {
                (Scalar::DateTime(t), Some(Scalar::Zone(zone))) => zone.clock(*t),
                (Scalar::Civil(t), _) => Some(*t),
                (Scalar::Date(days), _) if part.is_of_date() => Some(clock_of_date(*days)),
                _ => None,
            };
            match clock {
                Some(t) if part == TimePart::Date => Ok(Scalar::Date(part.of(t))),
                Some(t) => Ok(match part.names() {
                    Some(names) => Scalar::Str(names[part.of(t) as usize - 1].into()),
                    None => Scalar::Num(part.of(t) as f64),
                }),
                None => Err(operand_error(op.operator(), Takes::ClockTime, &a[0])),
            }
        }
        Op::ParseLogical => match (&a[0], a.get(1)) {
            (Scalar::Str(s), Some(Scalar::LogicalStrings(words))) => {
                bool_(super::read_text::logical(s, Some(words))?)
            }
            (Scalar::Str(s), _) => bool_(super::read_text::logical(s, None)?),
            (other, _) => Err(operand_error(op.operator(), Takes::String, other)),
        },
        Op::Trim | Op::ToLowercase | Op::ToUppercase => match &a[0] {
            Scalar::Str(s) => Ok(Scalar::Str(super::changed::changed(op, s))),
            other => Err(operand_error(op.operator(), Takes::String, other)),
        },
        Op::Contains | Op::StartsWith | Op::EndsWith | Op::Matches => match (&a[0], &a[1]) {
            (Scalar::Str(t), Scalar::Sought(sought)) => bool_(sought.is_in(t)),
            (Scalar::Str(t), Scalar::Str(sought)) => {
                bool_(super::sought::holds(op.operator(), t, sought))
            }
            (Scalar::Str(_), other) | (other, _) => {
                Err(operand_error(op.operator(), Takes::String, other))
            }
        },
        // `Evaluator::rewritten()` evaluates a call with its compiled constants.
        Op::Replace | Op::ReplaceMatches | Op::ExtractMatch | Op::ExtractPart => {
            Err(operand_error(op.operator(), Takes::String, &a[0]))
        }
        Op::Add | Op::Mul | Op::Min | Op::Max => {
            let mut xs = Vec::with_capacity(a.len());
            for v in a {
                xs.push(want_number(v, op)?);
            }
            let v = match op {
                Op::Add => xs.iter().sum(),
                Op::Mul => xs.iter().product(),
                Op::Min => xs.iter().fold(f64::INFINITY, |m, &x| extreme(true, m, x)),
                _ => xs
                    .iter()
                    .fold(f64::NEG_INFINITY, |m, &x| extreme(false, m, x)),
            };
            number(v, &xs)
        }
        Op::Sub => {
            let x = want_number(&a[0], op)?;
            match a.get(1) {
                Some(y) => {
                    let y = want_number(y, op)?;
                    number(x - y, &[x, y])
                }
                None => Ok(Scalar::Num(-x)),
            }
        }
        Op::Div | Op::FloorMod | Op::FloorDiv | Op::IntegerMod | Op::IntegerDiv => {
            let (x, y) = (want_number(&a[0], op)?, want_number(&a[1], op)?);
            match op {
                // Integers have no `NaN`.
                Op::IntegerMod if y == 0.0 => return Err(Undefined::RemainderByZero.into()),
                Op::IntegerDiv if y == 0.0 => {
                    return Err(Undefined::IntegerDivisionByZero.into());
                }
                Op::FloorMod if y == 0.0 && !x.is_nan() => {
                    return undefined(Undefined::RemainderByZero);
                }
                Op::Div | Op::FloorDiv if y == 0.0 && x == 0.0 => {
                    return undefined(Undefined::DivisionByZero);
                }
                _ => {}
            }
            let v = match op {
                Op::Div => x / y,
                Op::FloorMod | Op::IntegerMod => floored_mod(x, y),
                _ => floor_div(x, y),
            };
            number(v, &[x, y])
        }
        Op::Floor => Ok(Scalar::Num(want_number(&a[0], op)?.floor())),
        Op::Ceiling => Ok(Scalar::Num(want_number(&a[0], op)?.ceil())),
        // A half goes to the even number (IEC 60559), to `digits` places where stated.
        Op::Round => {
            let x = want_number(&a[0], op)?;
            Ok(Scalar::Num(match a.get(1) {
                Some(digits) => crate::math::round_to(x, want_number(digits, op)? as i32),
                None => x.round_ties_even(),
            }))
        }
        Op::In => match (&a[0], &a[1]) {
            (needle, Scalar::Array(hay)) => {
                bool_(!is_nan(needle) && hay.iter().any(|i| scalar_eq(i, needle)))
            }
            (_, other) => Err(operand_error(Operator::In, Takes::Searchable, other)),
        },
        Op::Cat => {
            let mut out = String::new();
            for v in a {
                match v {
                    Scalar::Str(s) => out.push_str(s),
                    Scalar::Num(x) => out.push_str(&number_text(*x)),
                    Scalar::Date(d) => out.push_str(&date_text(*d)),
                    Scalar::DateTime(m) => out.push_str(&datetime_text(*m)),
                    Scalar::Civil(m) => out.push_str(&civil_datetime_text(*m)),
                    other => return Err(operand_error(Operator::Cat, Takes::Joinable, other)),
                }
            }
            Ok(Scalar::Str(out))
        }
        Op::Length => match &a[0] {
            Scalar::Array(i) => Ok(Scalar::Num(i.len() as f64)),
            other => Err(operand_error(Operator::Length, Takes::Countable, other)),
        },
        Op::Subset => match (&a[0], &a[1]) {
            (Scalar::Array(x), Scalar::Array(y)) => {
                let set = Items::new(Cow::Borrowed(y), x.len());
                bool_(x.iter().all(|i| set.contains(i)))
            }
            (Scalar::Array(_), other) | (other, _) => {
                Err(operand_error(Operator::Subset, Takes::Arrays, other))
            }
        },
        Op::IsSubsequence => match (&a[0], &a[1]) {
            (Scalar::Array(x), Scalar::Array(y)) => {
                let mut rest = y.iter();
                bool_(x.iter().all(|p| rest.any(|q| scalar_eq(p, q))))
            }
            (Scalar::Array(_), other) | (other, _) => {
                Err(operand_error(op.operator(), Takes::Arrays, other))
            }
        },
        Op::NonIncreasing | Op::NonDecreasing => {
            let Scalar::Array(xs) = &a[0] else {
                return Err(operand_error(op.operator(), Takes::Array, &a[0]));
            };
            let mut ok = true;
            for w in xs.windows(2) {
                let o = scalar_cmp(&w[0], &w[1]).map_err(|_| Box::new(EvalError::Unordered))?;
                ok &= match o {
                    Some(Ordering::Less) => op == Op::NonDecreasing,
                    Some(Ordering::Greater) => op == Op::NonIncreasing,
                    Some(Ordering::Equal) => true,
                    None => false,
                };
            }
            bool_(ok)
        }
        Op::Nrow | Op::Ncol | Op::Dim | Op::Colnames | Op::Rownames | Op::ColumnTypes => {
            Err(kind_error(op.operator(), takes_extent(op), a[0].kind()))
        }
    }
}

/// The number `x`, an element of the array that the aggregate `op` reads.
fn want_element(x: &Scalar, op: Op) -> Result<f64, Failure> {
    x.number()
        .ok_or_else(|| operand_error(op.operator(), Takes::NumberElements, x))
}

#[cfg(test)]
mod tests {
    use super::{Absent, Evaluated, Failure, Val};
    use crate::access::Json;

    /// The boxed error leaves an evaluation's result no larger than an error
    /// of text would.
    #[test]
    fn an_evaluations_error_leaves_its_result_small() {
        type WithText<'l> = Result<Result<Val<'l, Json<'l>>, Absent>, String>;
        assert!(size_of::<Evaluated<'static, Json<'static>>>() <= size_of::<WithText<'static>>());
        assert_eq!(size_of::<Failure>(), size_of::<usize>());
    }

    /// `n_distinct()` keys the elements of nested arrays as it keys an array's
    /// own: `-0` is `0`, and a missing double is `null`; an element without a
    /// scalar reading is refused.
    #[test]
    fn n_distinct_keys_nested_arrays_and_refuses_an_element_without_a_reading() {
        use super::{Scalar, distinct};
        use crate::ir::Operator;
        let nested = |x: Scalar| Scalar::Array(vec![x]);
        let na = f64::from_bits(0x7FF0_0000_0000_07A2);
        let xs = [nested(Scalar::Num(-0.0)), nested(Scalar::Num(0.0))];
        assert_eq!(distinct(&xs, Operator::NDistinct).ok(), Some(1));
        let xs = [nested(Scalar::Num(na)), nested(Scalar::Null)];
        assert_eq!(distinct(&xs, Operator::NDistinct).ok(), Some(1));
        let map = Scalar::Other(super::semi_map());
        assert!(distinct(&[map.clone(), map], Operator::NDistinct).is_err());
    }

    /// A value of unknown type reads by its kind, and a problem of its form
    /// is the error, as `out_of_range` for an integer's JSON form beyond R8's
    /// integers.
    #[test]
    fn a_value_of_unknown_type_gives_the_problem_of_its_form() {
        use super::{Scalar, read_scalar};
        use crate::rules::NoLookup;
        let integer = serde_json::json!({"$integer": 7});
        let read = read_scalar(Json::new(&integer), None, &NoLookup);
        assert!(matches!(read, Ok(Scalar::Num(x)) if x == 7.0));
        let beyond = serde_json::json!({"$integer": 4_294_967_296_i64});
        let read = read_scalar(Json::new(&beyond), None, &NoLookup);
        let code = read.err().map(|f| match *f {
            super::EvalError::Read(form) => form.code,
            _ => "",
        });
        assert_eq!(code, Some("out_of_range"));
    }

    /// The moments of numbers whose squares leave the normal doubles are those of the
    /// same numbers times a power of 2, bit for bit, in any order.
    #[test]
    fn the_moments_of_numbers_of_any_magnitude() {
        use super::{Statistics, sd, variance};
        let of = [1.0, 2.0, 4.5, -3.25, 7.0];
        for by in [
            2f64.powi(1000),
            2f64.powi(-1000),
            2f64.powi(-530),
            2f64.powi(-1022),
        ] {
            let mut xs = of.map(|x| x * by);
            assert_eq!(sd(&xs), sd(&of).map(|x| x * by), "{by:e}");
            xs.reverse();
            assert_eq!(sd(&xs), sd(&of).map(|x| x * by), "{by:e}");
            let made = Statistics::of(&mut xs).unwrap();
            assert_eq!(
                made.mean,
                Statistics::of(&mut of.clone()).unwrap().mean * by
            );
        }
        assert_eq!(variance(&[f64::MAX, -f64::MAX]), Some(f64::INFINITY));
        assert_eq!(sd(&[5e-324, 1e-323]), Some(5e-324));
        for x in [0.0, -0.0, 0.1, f64::MAX, 5e-324] {
            assert_eq!(
                (variance(&[x; 7]), sd(&[x; 7])),
                (Some(0.0), Some(0.0)),
                "{x:e}"
            );
            assert_eq!(Statistics::of(&mut [x; 7]).unwrap().mean, x);
        }
        assert!(sd(&[1.0, f64::INFINITY]).unwrap().is_nan());
        assert!(sd(&[f64::INFINITY; 2]).unwrap().is_nan());
        assert_eq!(sd(&[1.0]), None);
    }

    /// Equal numbers deviate by 0, whatever the rounding of their mean, and the mean of
    /// their statistics is that of `mean()`.
    #[test]
    fn equal_numbers_have_no_deviation() {
        use super::{ExactSum, Statistics, sd, variance};
        for x in [0.1, -0.7, 3.3, 1e300, f64::MAX, 1e-160, 5e-324, -0.0] {
            for n in 2..200 {
                let mut xs = vec![x; n];
                assert_eq!((variance(&xs), sd(&xs)), (Some(0.0), Some(0.0)), "{x} {n}");
                let mut sum = ExactSum::default();
                xs.iter().for_each(|&x| sum.add(x));
                let made = Statistics::of(&mut xs).unwrap();
                let mean = sum.mean(n as u64);
                assert_eq!((made.mean.to_bits(), made.sd), (mean.to_bits(), Some(0.0)));
            }
        }
        assert!(sd(&[0.1, 0.1, 0.2]).unwrap() > 0.05);
    }
}
