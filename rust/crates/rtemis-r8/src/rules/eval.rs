//! Evaluation of compiled expressions over values in any host form.
//!
//! The evaluator reads a value through [`Access`]. A `var` evaluates to a
//! reference into the value with its declared type, read as a [`Scalar`]
//! only where an operator needs its value: a number, a logical, a string, a
//! date, a date-time, or an array of them. `is.null()`, `length()`, `nrow()`,
//! `ncol()`, `dim()`, `levels()`, `all()`, and `any()` read the reference
//! directly, `in`, `non_increasing()`, and `non_decreasing()` scan a vector
//! in place, and `==` compares two struct or enum values with
//! [`crate::equal`]. A rule's literals, JSONLogic in the IR, become scalars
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
//! propagates through every operator except `is_null()`, `is_na()`, and an
//! `and` or an `or` that another operand decides, and a rule with an absent
//! result holds. An operand that decides an `and` or an `or` decides it over
//! an error of another operand too. Conditional positions take logicals only.

use std::cmp::Ordering;

use super::compile::{Collection, Expr, Op, Root, Step, VariantTag};
use super::exact::ExactSum;
use super::ty::{Ty, TypeLookup};
use crate::access::{Access, SemiNode, absent_at, valid_civil_datetime, valid_date, valid_posixct};
use crate::canonical::{
    civil_datetime_micros, civil_datetime_text, date_days, date_text, datetime_micros,
    datetime_text,
};
use crate::emit::number_text;
use crate::ir::{FieldDef, FieldType, TypeDef, VariantKind};

/// An expression read an absent value.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Absent;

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
    /// A value without a scalar reading, by its type: a map, a struct or an
    /// enum value of fields, a matrix, a table, or a value whose type the
    /// evaluator does not know and that is none of the seven kinds of a
    /// semi-structured value. No scalar equals it, and an operator that reads
    /// a number, a string, a logical, or an order refuses it, naming its type.
    Other(Ty),
}

impl Scalar {
    /// The value as a rule's message shows it, in the host-neutral syntax
    /// ([`crate::problem::Neutral`]), since a rule's evaluation words its
    /// error before a host reads it: `null`, `true`, a number, a string
    /// literal, a date, an array in brackets, and a value without a scalar
    /// reading by its type, such as "a map".
    pub fn shown_text(&self) -> String {
        match self {
            Scalar::Null => "null".to_string(),
            Scalar::Bool(b) => b.to_string(),
            Scalar::Num(x) => number_text(*x),
            Scalar::Str(s) => crate::problem::Syntax::lit(
                &crate::problem::Neutral,
                &crate::problem::Lit::Str(s.clone()),
            ),
            Scalar::Date(d) => date_text(*d),
            Scalar::DateTime(m) => datetime_text(*m),
            Scalar::Civil(m) => civil_datetime_text(*m),
            Scalar::Array(a) => format!(
                "[{}]",
                a.iter()
                    .map(Scalar::shown_text)
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
            Scalar::Other(t) => t.describe(),
        }
    }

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
            Scalar::Other(t) => t.describe(),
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
    fn days(&self) -> Option<i64> {
        match self {
            Scalar::Date(d) => Some(*d),
            Scalar::Str(s) if valid_date(s) => Some(date_days(s)),
            _ => None,
        }
    }

    /// The microseconds of a date-time, or of a date-time literal.
    fn micros(&self) -> Option<i64> {
        match self {
            Scalar::DateTime(m) => Some(*m),
            Scalar::Str(s) if valid_posixct(s) => Some(datetime_micros(s)),
            _ => None,
        }
    }

    /// The microseconds of a civil date-time, or of a civil date-time
    /// literal.
    fn civil_micros(&self) -> Option<i64> {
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

/// The result of evaluating an expression: a value, or absence. An `Err` is
/// a failure that compilation did not exclude, such as a division by zero.
pub(crate) type Evaluated<'l, A> = Result<Result<Val<'l, A>, Absent>, String>;

/// An element's place in its collection, borrowed from the host form, so a
/// passing element allocates nothing.
pub enum Suffix<'s> {
    /// The element at an index of a vector, and how the vector holds its
    /// elements.
    Index(usize, crate::problem::Held),
    /// The value at a key of a `btree_map()`.
    Key(std::borrow::Cow<'s, str>),
    /// The value of the item at an index of an `index_map()`.
    Item(usize),
}

impl Suffix<'_> {
    /// The element's path below its collection.
    pub fn segments(&self) -> Vec<crate::problem::Segment> {
        use crate::problem::Segment;
        match self {
            Suffix::Index(i, held) => vec![Segment::Element(*i as u64, *held)],
            Suffix::Key(k) => vec![Segment::Key(k.to_string())],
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
static FACTOR_OPEN: [FieldType; 2] = [
    FieldType::FactorOpen {
        ordered: false,
        missing: true,
    },
    FieldType::FactorOpen {
        ordered: true,
        missing: true,
    },
];

/// The type of a member or an item of a semi-structured value, and the type
/// by which the evaluator reads a value whose type it does not know: one of
/// the seven kinds ([`SemiNode`]).
pub(crate) static SEMI_STRUCTURED: FieldType = FieldType::SemiStructured;

/// Strict equality of scalars: numbers by value, with `NaN` equal to
/// itself; a date or date-time equal to the literal of the same instant;
/// arrays element by element. A value without a scalar reading equals none.
fn scalar_eq(a: &Scalar, b: &Scalar) -> bool {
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

/// The order of two scalars: numbers, dates, date-times, civil date-times,
/// and strings.
fn scalar_cmp(a: &Scalar, b: &Scalar) -> Result<Option<Ordering>, String> {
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
        _ => Err(format!(
            "cannot compare {} and {}",
            a.shown_text(),
            b.shown_text()
        )),
    }
}

fn want_number(v: &Scalar, op: &str) -> Result<f64, String> {
    v.number()
        .ok_or_else(|| format!("`{op}` takes numbers, found {}", v.shown_text()))
}

fn want_bool(v: &Scalar, what: &str) -> Result<bool, String> {
    match v {
        Scalar::Bool(b) => Ok(*b),
        other => Err(format!(
            "{what} is a logical condition, found {}",
            other.shown_text()
        )),
    }
}

pub(crate) fn unwrap_option(ft: &FieldType) -> &FieldType {
    match ft {
        FieldType::Option { inner, .. } => inner,
        other => other,
    }
}

/// A value of the host form read as a scalar by its type: a scalar type, a
/// factor, and a vector of these; an enum's unit variant as its name; and a
/// value of `type_semi_structured()` by its kind ([`semi_scalar`]). A value
/// whose type the evaluator does not know reads by its kind, and as
/// [`Scalar::Other`] of an unknown type where it is none of the seven kinds. A
/// value of another type is [`Scalar::Other`]. A value that does not read as
/// its type is an error that states the problem of its form.
pub(crate) fn read_scalar<'a, A: Access<'a>>(
    a: A,
    ty: Option<&FieldType>,
    lookup: &dyn TypeLookup,
) -> Result<Scalar, String> {
    let Some(ft) = ty.map(unwrap_option) else {
        return Ok(semi_scalar(a).unwrap_or(Scalar::Other(Ty::Any)));
    };
    let form = crate::access::Form::into_message;
    Ok(match ft {
        FieldType::Logical => Scalar::Bool(a.logical().map_err(form)?),
        FieldType::Integer(_) => Scalar::Num(a.integer().map_err(form)? as f64),
        FieldType::Position => Scalar::Num(a.position().map_err(form)? as f64),
        FieldType::Double(_) => Scalar::Num(a.double().map_err(form)?),
        FieldType::Character(_) => Scalar::Str(a.character().map_err(form)?.into_owned()),
        FieldType::Date => Scalar::Date(a.date().map_err(form)?),
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
            Scalar::DateTime(a.datetime().map_err(form)?)
        }
        FieldType::CivilDatetime => Scalar::Civil(a.civil_datetime().map_err(form)?),
        FieldType::Vec { element, .. } => {
            let n = a.vec(element).map_err(form)?;
            Scalar::Array(read_items(a, element, n, lookup)?)
        }
        FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
            let (levels, ordered) = ft.factor_parts().unwrap_or((None, false));
            let f = a.factor(levels, ordered).map_err(form)?;
            let mut items = Vec::with_capacity(f.codes.len());
            f.codes.each_in(0, f.codes.len(), |_, c| {
                items.push(
                    f.level(c)
                        .map_or(Scalar::Null, |l| Scalar::Str(l.to_string())),
                );
            });
            Scalar::Array(items)
        }
        FieldType::SemiStructured => semi_scalar(a).map_err(form)?,
        FieldType::Named { name } => match lookup.find(name) {
            Some(TypeDef::Enum(def)) => {
                let variant = a.variant(name, def).map_err(form)?;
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
        value: Box::new(Ty::Json),
        ordered: false,
    }
}

/// Whether `read_scalar` reads a value of `ft` as a scalar of its own: a
/// scalar type, a factor, or a vector of these.
pub(crate) fn readable(ft: &FieldType) -> bool {
    match unwrap_option(ft) {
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
/// spec: R8/cleanup#the-free-form-field-type
fn compares_in_place(ft: &FieldType) -> bool {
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
            | FieldType::Factor { .. }
            | FieldType::FactorOpen { .. }
    )
}

/// Items `0..n` of a sequence of `element` as scalars.
fn read_items<'a, A: Access<'a>>(
    a: A,
    element: &FieldType,
    n: usize,
    lookup: &dyn TypeLookup,
) -> Result<Vec<Scalar>, String> {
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
) -> Result<(), String> {
    const BLOCK: usize = 4096;
    let inner = unwrap_option(element);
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
/// its scope, and the element of an enclosing quantifier.
pub(crate) struct Env<'l, A> {
    pub data: A,
    pub scope: &'l [FieldDef],
    pub lookup: &'l dyn TypeLookup,
    pub element: Option<(A, Option<&'l FieldType>)>,
}

impl<'a, 'l, A: Access<'a>> Env<'l, A> {
    /// The value of an evaluated expression, read by its declared type.
    pub fn scalar(&self, v: Val<'l, A>) -> Result<Scalar, String> {
        match v {
            Val::V(v) => Ok(v),
            Val::R(a, ty) => read_scalar(a, ty, self.lookup),
            Val::Cells(a, ty) => {
                let n = a.vec(ty).map_err(crate::access::Form::into_message)?;
                read_items(a, ty, n, self.lookup).map(Scalar::Array)
            }
        }
    }

    /// The fields of a value of type `ty`; `None` means the rule's scope. A
    /// `dyn()` or a `subtype()` value's fields are those of its concrete type.
    fn fields_of(&self, ty: Option<&'l FieldType>, cur: A) -> Option<&'l [FieldDef]> {
        let lookup = self.lookup;
        let concrete;
        let name = match ty.map(unwrap_option) {
            None => return Some(self.scope),
            Some(FieldType::Named { name }) => name,
            Some(ft @ (FieldType::Dyn { .. } | FieldType::Subtype { .. })) => {
                concrete = crate::access::concrete(cur, ft, lookup)?.ok()?.0;
                &concrete
            }
            _ => return None,
        };
        match lookup.find(name)? {
            TypeDef::Struct(s) => Some(&s.fields),
            TypeDef::Enum(e) => {
                let variant = cur.variant(name, e).ok()?;
                match &e.variants.iter().find(|v| v.name.as_str() == variant)?.kind {
                    VariantKind::Struct { fields, .. } => Some(fields),
                    VariantKind::Newtype { of } => match lookup.find(of)? {
                        TypeDef::Struct(s) => Some(&s.fields),
                        TypeDef::Enum(_) | TypeDef::Table(_) => None,
                    },
                    VariantKind::Unit => None,
                }
            }
            TypeDef::Table(_) => None,
        }
    }

    /// The type of the cells of the column `name` of a table of the type
    /// `ty`, whose handle is `table`: the type that the table's type declares
    /// for the column, and for another column of an open table, the type of
    /// its kind, from the host form of its cells.
    fn column_type(
        &self,
        ty: Option<&'l FieldType>,
        table: A,
        name: &str,
        cells: A,
    ) -> Option<&'l FieldType> {
        let declared = match ty.map(unwrap_option) {
            Some(FieldType::Table { columns, .. }) => columns
                .iter()
                .find(|c| c.field.name.as_str() == name)
                .map(|c| &c.field.ty),
            Some(FieldType::TableOf { of }) => match self.lookup.find(of)? {
                TypeDef::Struct(s) => field_named(&s.fields, None, name).map(|f| &f.ty),
                _ => None,
            },
            _ => return None,
        };
        declared.or_else(|| match table.column_kind(name, cells).ok()? {
            crate::metadata::ColumnKind::Factor { ordered } => Some(&FACTOR_OPEN[ordered as usize]),
            kind => kind.default_of(),
        })
    }

    fn var(&self, root: Root, steps: &[Step]) -> Evaluated<'l, A> {
        let (mut cur, mut ty) = match root {
            Root::Data => (self.data, None),
            Root::Element => match self.element {
                Some(e) => e,
                None => return Err("`.x` outside `all()` or `any()`".to_string()),
            },
        };
        let mut at_root = root == Root::Data;
        // A value is absent by its type where the step has one: R's typed
        // `NA` at one value of an option of a scalar type.
        let absent =
            |cur: A, ty: Option<&FieldType>| ty.map_or(cur.is_absent(), |t| absent_at(cur, t));
        for s in steps {
            if absent(cur, ty) {
                return Ok(Err(Absent));
            }
            match s {
                // A column is the last step of a path: its cells are an
                // array, which has no member.
                Step::Column(k) => {
                    let cells = cur.member(k);
                    let cells_ty = self.column_type(ty, cur, k, cells);
                    if cells.is_absent() {
                        return Ok(Err(Absent));
                    }
                    return Ok(Ok(match cells_ty {
                        Some(t) if !unwrap_option(t).is_factor() => Val::Cells(cells, t),
                        t => Val::R(cells, t),
                    }));
                }
                Step::Field(k, _) | Step::Key(k) => {
                    let at = match s {
                        Step::Field(_, at) => *at,
                        _ => None,
                    };
                    let next_ty = match ty.map(unwrap_option) {
                        Some(FieldType::BtreeMap { value, .. }) => Some(value.as_ref()),
                        Some(FieldType::SemiStructured) => Some(&SEMI_STRUCTURED),
                        _ if at_root || ty.is_some() => self
                            .fields_of(if at_root { None } else { ty }, cur)
                            .and_then(|f| field_named(f, at, k))
                            .map(|f| &f.ty),
                        _ => None,
                    };
                    cur = match ty.map(unwrap_option) {
                        Some(FieldType::BtreeMap { .. }) => {
                            let mut found = None;
                            cur.each_entry(|_, e| {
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
                    let mut found = None;
                    cur.each_entry(|_, e| {
                        if let Ok((key, x)) = e
                            && found.is_none()
                            && key == k.as_str()
                        {
                            found = Some(x);
                        }
                    });
                    ty = match ty.map(unwrap_option) {
                        Some(FieldType::IndexMap { value, .. }) => Some(value.as_ref()),
                        _ => None,
                    };
                    match found {
                        Some(x) => cur = x,
                        None => return Ok(Err(Absent)),
                    }
                }
            }
            at_root = false;
        }
        if absent(cur, ty) {
            Ok(Err(Absent))
        } else {
            Ok(Ok(Val::R(cur, ty)))
        }
    }

    pub fn eval(&self, e: &Expr) -> Evaluated<'l, A> {
        match e {
            Expr::Lit(v) => present(v.clone()),
            Expr::Var { root, steps } => self.var(*root, steps),
            Expr::If(parts) => {
                let mut i = 0;
                while i + 1 < parts.len() {
                    let c = value!(self, self.eval(&parts[i]));
                    if want_bool(&c, "an `if` condition")? {
                        return self.eval(&parts[i + 1]);
                    }
                    i += 2;
                }
                self.eval(&parts[i])
            }
            Expr::And(parts) => self.short_circuit(parts, false),
            Expr::Or(parts) => self.short_circuit(parts, true),
            Expr::Cell(_) | Expr::Aggregate { .. } | Expr::Call { .. } => {
                Err("a cell is read by the rows of a table".to_string())
            }
            Expr::IsNa(inner) => match self.eval(inner)? {
                Ok(v) => present(Scalar::Bool(is_nan(&self.scalar(v)?))),
                Err(Absent) => present(Scalar::Bool(true)),
            },
            Expr::IsNull(inner) => present(Scalar::Bool(self.eval(inner)?.is_err())),
            Expr::IsVariant {
                value,
                variant,
                tag,
            } => {
                let v = val!(self.eval(value));
                if let Val::R(a, Some(ft)) = &v
                    && let FieldType::Named { name } = unwrap_option(ft)
                    && let Some(TypeDef::Enum(def)) = self.lookup.find(name)
                {
                    return match a.variant(name, def) {
                        Ok(n) => present(Scalar::Bool(n == variant.as_str())),
                        Err(f) => Err(f.into_message()),
                    };
                }
                present(Scalar::Bool(self.variant_name(v, tag)? == variant.as_str()))
            }
            Expr::Levels { value, declared } => {
                let v = val!(self.eval(value));
                if let Val::R(a, Some(ft)) = &v
                    && let Some((levels, ordered)) = unwrap_option(ft).factor_parts()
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
                        Err(e) => Err(e.into_message()),
                    };
                }
                match declared {
                    Some(d) => present(strings(d)),
                    None => Err(format!(
                        "`levels` takes a factor, found {}",
                        self.kind_of(v)
                    )),
                }
            }
            Expr::Quantifier {
                all,
                collection,
                kind,
                condition,
            } => {
                let c = val!(self.eval(collection));
                let mut result = None;
                self.each_element(c, *kind, &mut |_, el| {
                    let env = Env {
                        data: self.data,
                        scope: self.scope,
                        lookup: self.lookup,
                        element: Some(el),
                    };
                    let holds = match env.eval(condition)? {
                        Ok(v) => want_bool(&env.scalar(v)?, "a quantifier's condition")?,
                        // An absent operand: the element holds.
                        Err(Absent) => *all,
                    };
                    if holds != *all {
                        result = Some(!*all);
                        return Ok(false);
                    }
                    Ok(true)
                })?;
                present(Scalar::Bool(result.unwrap_or(*all)))
            }
            Expr::Op(op, args) => {
                if args.len() == 1 && matches!(op, Op::Length | Op::Nrow | Op::Ncol | Op::Dim) {
                    let v = val!(self.eval(&args[0]));
                    if let Val::R(a, Some(ft)) = &v
                        && let Some(r) = self.measure(*op, *a, ft)
                    {
                        return r.map(Ok);
                    }
                    if let Val::Cells(a, ft) = &v
                        && *op == Op::Length
                    {
                        let n = a.vec(ft).map_err(crate::access::Form::into_message)?;
                        return present(Scalar::Num(n as f64));
                    }
                    if *op != Op::Length {
                        return Err(format!(
                            "`{}` takes a table or a matrix, found {}",
                            measure_name(*op),
                            self.kind_of(v)
                        ));
                    }
                    return apply(*op, &[self.scalar(v)?]).map(|v| Ok(Val::V(v)));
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
                    .collect::<Result<Vec<Scalar>, String>>()?;
                // `NaN` is missing, to an operator whose result is no number.
                if matches!(
                    op,
                    Op::Eq | Op::Ne | Op::Lt | Op::Le | Op::Gt | Op::Ge | Op::In | Op::Cat
                ) && scalars.iter().any(is_nan)
                {
                    return Ok(Err(Absent));
                }
                apply(*op, &scalars).map(|v| Ok(Val::V(v)))
            }
        }
    }

    /// An operation of two operands, as `Expr::Op` evaluates one of any number,
    /// without a vector of them. `===` and `!==` of two strings read each where
    /// it is: a literal in the compiled rule, and a value of a character
    /// field in the host's form.
    fn binary(&self, op: Op, x: &Expr, y: &Expr) -> Evaluated<'l, A> {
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
        let vals = [a.into_val(), b.into_val()];
        if let Some(r) = self.in_place(op, &vals) {
            return r.map(|v| v.map(Val::V));
        }
        let [a, b] = vals;
        let scalars = [self.scalar(a)?, self.scalar(b)?];
        // `NaN` is missing, to an operator whose result is no number.
        if matches!(
            op,
            Op::Eq | Op::Ne | Op::Lt | Op::Le | Op::Gt | Op::Ge | Op::In | Op::Cat
        ) && scalars.iter().any(is_nan)
        {
            return Ok(Err(Absent));
        }
        apply(op, &scalars).map(|v| Ok(Val::V(v)))
    }

    /// An operand of an operation of two: a literal, borrowed from the
    /// compiled rule, or the value of another expression.
    fn operand<'e>(&self, e: &'e Expr) -> Result<Result<Operand<'e, 'l, A>, Absent>, String> {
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
                if matches!(unwrap_option(ft), FieldType::Character(_)) =>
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
            "an operand of `or`"
        } else {
            "an operand of `and`"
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
    ) -> Option<Result<Result<Scalar, Absent>, String>> {
        let lookup = self.lookup;
        let scalar = |v: &Val<'l, A>| match v {
            Val::V(s) => Ok(s.clone()),
            Val::R(x, t) => read_scalar(*x, *t, lookup),
            Val::Cells(x, t) => {
                let n = x.vec(t).map_err(crate::access::Form::into_message)?;
                read_items(*x, t, n, lookup).map(Scalar::Array)
            }
        };
        match (op, vals) {
            (Op::Eq | Op::Ne, [Val::R(a, ta), Val::R(b, tb)]) => {
                let (ta, tb) = (ta.map(unwrap_option), tb.map(unwrap_option));
                let eq = match (ta, tb) {
                    // Two values of one declared type that is not a scalar
                    // or a factor: compared in place, with each integer and
                    // double of `type_semi_structured()` compared as numbers.
                    (Some(fa), Some(fb)) if fa == fb && compares_in_place(fa) => {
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
                    return Some(Ok(Err(Absent)));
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
                let mut all = true;
                let read = each_item(a, element, n, lookup, |x| {
                    all = set.iter().any(|y| scalar_eq(&x, y));
                    all
                });
                Some(read.map(|()| Ok(Scalar::Bool(all))))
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
                Some(match each_number(a, element, n, r.name(), |x| r.push(x)) {
                    Ok(true) => r.finish().map(Ok),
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

    /// `length()`, `nrow()`, `ncol()`, and `dim()` of a reference, read
    /// without converting the value; `None` where the declared type gives no
    /// direct reading. A value that does not read as its type is an error that
    /// states the problem of its form.
    fn measure(&self, op: Op, a: A, ft: &'l FieldType) -> Option<Result<Val<'l, A>, String>> {
        let ft = unwrap_option(ft);
        let lookup = self.lookup;
        let n = |x: u64| Val::V(Scalar::Num(x as f64));
        let shape = |s: &[u64]| match op {
            Op::Nrow => s.first().map(|&x| n(x)),
            Op::Ncol => s.get(1).map(|&x| n(x)),
            Op::Dim => Some(Val::V(Scalar::Array(
                s.iter().map(|&x| Scalar::Num(x as f64)).collect(),
            ))),
            _ => None,
        };
        let rows_columns = |t: crate::access::Table<'a, A>| {
            n(if op == Op::Nrow {
                t.rows
            } else {
                t.columns.len() as u64
            })
        };
        let form = crate::access::Form::into_message;
        Some(match (op, ft) {
            (Op::Length, FieldType::Vec { element, .. }) => {
                a.vec(element).map(|k| n(k as u64)).map_err(form)
            }
            (Op::Length, t @ (FieldType::Factor { .. } | FieldType::FactorOpen { .. })) => {
                let (levels, ordered) = t.factor_parts()?;
                a.factor(levels, ordered)
                    .map(|f| n(f.codes.len() as u64))
                    .map_err(form)
            }
            (
                Op::Nrow | Op::Ncol | Op::Dim,
                FieldType::Matrix { element, .. } | FieldType::Array { element, .. },
            ) => match a.dense(element) {
                Ok(d) => Ok(shape(&d.shape)?),
                Err(e) => Err(form(e)),
            },
            (Op::Nrow | Op::Ncol | Op::Dim, FieldType::SparseMatrix { element, .. }) => {
                match a.sparse(element) {
                    Ok(s) => Ok(shape(&s.shape)?),
                    Err(e) => Err(form(e)),
                }
            }
            (Op::Nrow | Op::Ncol, FieldType::Table { columns, open, .. }) => {
                a.table(columns, *open).map(rows_columns).map_err(form)
            }
            (Op::Nrow | Op::Ncol, FieldType::TableOf { of }) => {
                let TypeDef::Struct(s) = lookup.find(of)? else {
                    return None;
                };
                a.table(&s.fields, false).map(rows_columns).map_err(form)
            }
            _ => return None,
        })
    }

    /// Calls `f` with each element of a collection and its JSON Pointer
    /// suffix, until `f` returns `false`.
    pub fn each_element(
        &self,
        c: Val<'l, A>,
        kind: Collection,
        f: &mut dyn FnMut(Suffix<'a>, (A, Option<&'l FieldType>)) -> Result<bool, String>,
    ) -> Result<(), String> {
        let form = crate::access::Form::into_message;
        if let Some((a, element)) = sequence(&c) {
            let n = a.vec(element).map_err(form)?;
            let held = crate::problem::Held::of_element(element);
            for i in 0..n {
                if !f(Suffix::Index(i, held), (a.item(i), Some(element)))? {
                    break;
                }
            }
            return Ok(());
        }
        let (a, ty) = match c {
            Val::R(a, ty) => (a, ty.map(unwrap_option)),
            Val::V(v) => return Err(format!("{} is not a collection", v.shown_text())),
            Val::Cells(..) => unreachable!("a column's cells are a sequence"),
        };
        let value = match ty {
            Some(FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. }) => value,
            // A semi-structured value, and a value whose type the evaluator
            // does not know: a list's items and a map's entries, each a
            // semi-structured value.
            None | Some(FieldType::SemiStructured) => {
                let semi = Some(&SEMI_STRUCTURED);
                return match a.semi_structured().map_err(form)? {
                    SemiNode::List(n) => {
                        let held = crate::problem::Held::of_element(&SEMI_STRUCTURED);
                        for i in 0..n {
                            if !f(Suffix::Index(i, held), (a.item(i), semi))? {
                                break;
                            }
                        }
                        Ok(())
                    }
                    SemiNode::Map(entries) => {
                        for (k, x) in entries {
                            if !f(Suffix::Key(k), (x, semi))? {
                                break;
                            }
                        }
                        Ok(())
                    }
                    node => Err(format!("{} is not a collection", node.kind())),
                };
            }
            Some(ft) => {
                return Err(format!(
                    "{} is not a collection",
                    Ty::of(ft, None).describe()
                ));
            }
        };
        let ordered =
            kind == Collection::IndexMap || matches!(ty, Some(FieldType::IndexMap { .. }));
        a.map(value, ordered).map_err(form)?;
        let mut entries = Vec::new();
        a.each_entry(|i, e| {
            if let Ok((k, x)) = e {
                let suffix = if ordered {
                    Suffix::Item(i)
                } else {
                    Suffix::Key(k)
                };
                entries.push((suffix, x));
            }
        });
        for (suffix, x) in entries {
            if !f(suffix, (x, Some(value.as_ref())))? {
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
            Val::R(a, ty) => match ty.map(unwrap_option) {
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
    fn variant_name(&self, v: Val<'l, A>, tag: &VariantTag) -> Result<String, String> {
        let not_enum = |shown: String| format!("{shown} is not a value of the enum");
        let a = match v {
            Val::V(Scalar::Str(s)) if !matches!(tag, VariantTag::Member(_)) => return Ok(s),
            Val::V(s) => return Err(not_enum(s.shown_text())),
            Val::Cells(..) => return Err(not_enum(self.kind_of(v))),
            Val::R(a, _) => a,
        };
        let node = a
            .semi_structured()
            .map_err(crate::access::Form::into_message)?;
        match (tag, node) {
            (VariantTag::UnitOnly | VariantTag::Unknown, SemiNode::Character(s)) => {
                Ok(s.into_owned())
            }
            (VariantTag::Unknown, SemiNode::Map(_)) => {
                Err("the variant of an enum outside the lookup cannot be read".to_string())
            }
            (VariantTag::Member(m), SemiNode::Map(entries)) => entries
                .into_iter()
                .find(|(k, _)| k == m)
                .and_then(|(_, x)| match x.semi_structured() {
                    Ok(SemiNode::Character(s)) => Some(s.into_owned()),
                    _ => None,
                })
                .ok_or_else(|| not_enum(format!("a map without a string in `{m}`"))),
            _ => Err(not_enum(
                semi_scalar(a).map_or_else(|_| Ty::Any.describe(), |s| s.shown_text()),
            )),
        }
    }
}

/// The handle and the element type of a reference to a sequence: a value of
/// a `vec()` type, or a column's cells; `None` for another value.
fn sequence<'l, A: Copy>(v: &Val<'l, A>) -> Option<(A, &'l FieldType)> {
    match v {
        Val::R(a, Some(ft)) => match unwrap_option(ft) {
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
) -> Result<bool, String> {
    match (unwrap_option(element), needle) {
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
) -> Result<bool, String> {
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
) -> Result<Scalar, String> {
    let ok_pair = |o: Option<Ordering>| match o {
        Some(Ordering::Less) => !non_increasing,
        Some(Ordering::Greater) => non_increasing,
        Some(Ordering::Equal) => true,
        None => false,
    };
    let unordered = || "an ordered array holds numbers, dates, or date-times".to_string();
    let inner = unwrap_option(element);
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
    op: &str,
    mut f: impl FnMut(f64),
) -> Result<bool, String> {
    let inner = unwrap_option(element);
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
        _ => return Err(format!("`{op}` takes an array of numbers")),
    }
    Ok(whole)
}

/// `sum()`, `mean()`, `median()`, `min()`, `max()`, `sd()`, `var()`, or
/// `quantile()` of numbers: the sum is exact, rounded once, and the mean is
/// that sum over the count; `NaN` is the least and the greatest of numbers
/// that hold it. All but the sum of no numbers are errors, and `sd()` and
/// `var()` of one number.
pub(super) struct Reduce {
    op: Op,
    sum: ExactSum,
    n: u64,
    extreme: f64,
    /// The numbers of a median, a standard deviation, a variance, or a
    /// quantile.
    values: Vec<f64>,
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
            p: 0.0,
        }
    }

    /// The quantile at the probability `p`, an error outside [0, 1].
    pub fn quantile(p: &Scalar) -> Result<Reduce, String> {
        let p = want_number(p, "the probability of `quantile`")?;
        if !(0.0..=1.0).contains(&p) {
            return Err(format!(
                "the probability of `quantile` is from 0 to 1, found {p}"
            ));
        }
        Ok(Reduce {
            p,
            ..Reduce::new(Op::Quantile)
        })
    }

    pub fn name(&self) -> &'static str {
        match self.op {
            Op::Sum => "sum",
            Op::Mean => "mean",
            Op::Min => "min",
            Op::Median => "median",
            Op::Sd => "sd",
            Op::Variance => "var",
            Op::Quantile => "quantile",
            _ => "max",
        }
    }
    pub fn push(&mut self, x: f64) {
        self.n += 1;
        match self.op {
            Op::Sum | Op::Mean => self.sum.add(x),
            Op::Median | Op::Sd | Op::Variance | Op::Quantile => self.values.push(x),
            _ if x.is_nan() || self.extreme.is_nan() => self.extreme = f64::NAN,
            Op::Min => self.extreme = extreme(true, self.extreme, x),
            _ => self.extreme = extreme(false, self.extreme, x),
        }
    }
    pub fn finish(self) -> Result<Scalar, String> {
        if self.n == 0 && self.op != Op::Sum {
            return Err(format!("`{}` of an empty array has no value", self.name()));
        }
        let spread = |op: Op, xs: &[f64]| match variance(xs) {
            Some(v) if op == Op::Sd => Ok(v.sqrt()),
            Some(v) => Ok(v),
            None => Err(format!("`{}` of one number has no value", self.name())),
        };
        Ok(Scalar::Num(match self.op {
            Op::Sum => self.sum.value(),
            Op::Mean => self.sum.value() / self.n as f64,
            Op::Median => median(&mut { self.values }),
            Op::Sd | Op::Variance => spread(self.op, &self.values)?,
            Op::Quantile => quantile7(&mut { self.values }, self.p),
            _ => self.extreme,
        }))
    }
}

/// The middle number of `xs`, or the mean of the two middle ones: their sum,
/// rounded once, over 2. `xs` is not empty and holds no `NaN`; the selection
/// reorders it.
pub(super) fn median(xs: &mut [f64]) -> f64 {
    let n = xs.len();
    let mid = n / 2;
    let (_, &mut hi, _) = xs.select_nth_unstable_by(mid, f64::total_cmp);
    if n % 2 == 1 {
        return hi;
    }
    let lo = xs[..mid].iter().copied().fold(f64::NEG_INFINITY, f64::max);
    (lo + hi) / 2.0
}

/// The sample variance of `xs`, over n − 1: the squares of the deviations
/// from the mean, the exact sum of `xs` rounded once over n, summed exactly
/// and rounded once, so that the result does not depend on the order of
/// `xs`; `None` for fewer than two numbers.
pub(super) fn variance(xs: &[f64]) -> Option<f64> {
    let n = xs.len();
    if n < 2 {
        return None;
    }
    let mut sum = ExactSum::default();
    for &x in xs {
        sum.add(x);
    }
    let mean = sum.value() / n as f64;
    let mut squares = ExactSum::default();
    for &x in xs {
        let d = x - mean;
        squares.add(d * d);
    }
    Some(squares.value() / (n - 1) as f64)
}

/// The quantile of `xs` at the probability `p`, R's type 7, computed as R
/// computes it: with the 1-based index `h = 1 + (n − 1) p`, the order
/// statistic `a` at `floor(h)`, and `b` at `ceiling(h)`, the quantile is `a`,
/// or `(1 − f) a + f b` with `f = h − floor(h)` where `h` is not whole and `b`
/// differs from `a`. `xs` is not empty and holds no `NaN`; `p` is in [0, 1];
/// the selection reorders `xs`.
/// spec: R8/raven#summaries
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
/// counts them.
fn distinct(xs: &[Scalar]) -> usize {
    #[derive(Hash, PartialEq, Eq)]
    enum Key<'s> {
        Missing,
        Bool(bool),
        Num(u64),
        Str(&'s str),
        Date(i64),
        DateTime(i64),
        Civil(i64),
        Other(String),
    }
    let mut seen: hashbrown::HashSet<Key<'_>> = hashbrown::HashSet::new();
    for x in xs {
        seen.insert(match x {
            x if missing_element(x) => Key::Missing,
            Scalar::Bool(b) => Key::Bool(*b),
            Scalar::Num(v) if v.is_nan() => Key::Num(f64::NAN.to_bits()),
            Scalar::Num(v) => Key::Num((if *v == 0.0 { 0.0 } else { *v }).to_bits()),
            Scalar::Str(t) => Key::Str(t),
            Scalar::Date(d) => Key::Date(*d),
            Scalar::DateTime(t) => Key::DateTime(*t),
            Scalar::Civil(t) => Key::Civil(*t),
            other => Key::Other(other.shown_text()),
        });
    }
    seen.len()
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

/// A negative number to a power that is not a whole number.
pub(super) const POWER: &str = "a negative number to a power that is not a whole number";

/// `x^y`, or the error of a power without a real value: a negative number to
/// a power that is not a whole number, and 0 to a negative power, a division
/// by zero. `x^2` is `x * x`, rounded once; another power is `pow()` of the
/// session's library ([`crate::math`]).
pub(super) fn power(x: f64, y: f64) -> Result<f64, &'static str> {
    if x < 0.0 && y.is_finite() && y.fract() != 0.0 {
        return Err(POWER);
    }
    if x == 0.0 && y < 0.0 {
        return Err(ZERO);
    }
    // The square is one rounded product, as in R.
    if y == 2.0 {
        return Ok(x * x);
    }
    Ok(crate::math::pow(x, y))
}

/// The remainder of floored division, of the sign of `y`, as R's `%%` and
/// Python's `%`: `x - floor_div(x, y) * y`, computed from `fmod`, which is
/// exact.
/// spec: R8/raven#summaries
pub(super) fn floored_mod(x: f64, y: f64) -> f64 {
    let r = x % y;
    if r != 0.0 && (r < 0.0) != (y < 0.0) {
        r + y
    } else {
        r
    }
}

/// Floored division, the greatest whole number at most `x / y`, as R's `%/%`
/// and Python's `//`; Python's algorithm, so that `x` equals
/// `floor_div(x, y) * y + floored_mod(x, y)` where both are finite.
/// spec: R8/raven#summaries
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

/// Division by zero.
pub(super) const ZERO: &str = "division by zero";
/// The root of a number below 0.
pub(super) const ROOT: &str = "`sqrt` of a negative number";
/// The logarithm of a number that is not above 0: `log`, `log10`, and `log2`
/// of it, and `log1p` of a number that is not above -1.
pub(super) const LOGARITHM: &str = "a logarithm of a number that is not positive";
/// A number that `as_integer` takes, or that an operation of integers gives,
/// outside R's integers, `-2147483647..=2147483647`.
pub(super) const OVERFLOW: &str = "an integer outside the range of R's integers";
/// A number that is not whole, given to `as_integer`.
pub(super) const NOT_WHOLE: &str = "`as_integer` of a number that is not whole";

/// The largest magnitude of R's integers; `i32::MIN` is R's missing integer.
pub(super) const INTEGER_MAX: f64 = i32::MAX as f64;

/// The error of `x` as an integer: `x` is not whole, or is outside R's
/// integers. A `NaN` has none: it is a missing integer, as R's
/// `as.integer(NaN)` is.
pub(super) fn integer_error(x: f64) -> Option<&'static str> {
    if x.is_nan() {
        None
    } else if x.is_finite() && x.fract() != 0.0 {
        Some(NOT_WHOLE)
    } else if x.abs() > INTEGER_MAX {
        Some(OVERFLOW)
    } else {
        None
    }
}

fn apply(op: Op, a: &[Scalar]) -> Result<Scalar, String> {
    let bool_ = |b: bool| Ok(Scalar::Bool(b));
    match op {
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
        Op::Not => bool_(!want_bool(&a[0], "the operand of `!`")?),
        Op::Sum | Op::Mean | Op::Median | Op::Min | Op::Max | Op::Sd | Op::Variance
            if a.len() == 1 && matches!(a[0], Scalar::Array(_)) =>
        {
            let Scalar::Array(xs) = &a[0] else {
                unreachable!()
            };
            let mut r = Reduce::new(op);
            for x in xs {
                r.push(want_number(x, "an array's element")?);
            }
            r.finish()
        }
        Op::Quantile if matches!(a[0], Scalar::Array(_)) => {
            let Scalar::Array(xs) = &a[0] else {
                unreachable!()
            };
            let mut r = Reduce::quantile(&a[1])?;
            for x in xs {
                r.push(want_number(x, "an array's element")?);
            }
            r.finish()
        }
        Op::Sum | Op::Mean | Op::Median | Op::Sd | Op::Variance | Op::Quantile => Err(format!(
            "`{}` takes an array of numbers, found {}",
            Reduce::new(op).name(),
            a[0].shown_text()
        )),
        Op::Sqrt => match want_number(&a[0], "sqrt")? {
            x if x < 0.0 => Err(ROOT.to_string()),
            x => Ok(Scalar::Num(x.sqrt())),
        },
        Op::Log => match want_number(&a[0], "log")? {
            x if x <= 0.0 => Err(LOGARITHM.to_string()),
            x => Ok(Scalar::Num(crate::math::log(x))),
        },
        Op::Exp => Ok(Scalar::Num(crate::math::exp(want_number(&a[0], "exp")?))),
        Op::Log10 | Op::Log2 => match want_number(&a[0], "a logarithm")? {
            x if x <= 0.0 => Err(LOGARITHM.to_string()),
            x if op == Op::Log10 => Ok(Scalar::Num(crate::math::log10(x))),
            x => Ok(Scalar::Num(crate::math::log2(x))),
        },
        Op::Log1p => match want_number(&a[0], "log1p")? {
            x if x <= -1.0 => Err(LOGARITHM.to_string()),
            x => Ok(Scalar::Num(crate::math::log1p(x))),
        },
        Op::Sign => Ok(Scalar::Num(sign(want_number(&a[0], "sign")?))),
        Op::Trunc => Ok(Scalar::Num(want_number(&a[0], "trunc")?.trunc())),
        Op::AsInteger => {
            let x = want_number(&a[0], "as_integer")?;
            match integer_error(x) {
                Some(e) => Err(e.to_string()),
                None if x.is_nan() => Ok(Scalar::Null),
                None => Ok(Scalar::Num(x)),
            }
        }
        Op::AsDouble => Ok(Scalar::Num(want_number(&a[0], "as_double")?)),
        Op::InBounds => {
            let p = want_number(&a[0], "in_bounds")?;
            let n = want_number(&a[1], "in_bounds")?;
            bool_(p >= 0.0 && p < n)
        }
        Op::Pow => {
            let (x, y) = (want_number(&a[0], "^")?, want_number(&a[1], "^")?);
            power(x, y).map(Scalar::Num).map_err(str::to_string)
        }
        Op::N | Op::Count => Err("the aggregate reads the rows of a table".to_string()),
        Op::NUnique | Op::NaCount | Op::First | Op::Last => {
            let name = match op {
                Op::NUnique => "n_unique",
                Op::NaCount => "na_count",
                Op::First => "first",
                _ => "last",
            };
            let Scalar::Array(xs) = &a[0] else {
                return Err(format!("`{name}` takes an array, found {}", a[0].shown_text()));
            };
            match op {
                Op::NUnique => Ok(Scalar::Num(distinct(xs) as f64)),
                Op::NaCount => Ok(Scalar::Num(
                    xs.iter().filter(|x| missing_element(x)).count() as f64,
                )),
                _ => {
                    let x = if op == Op::First {
                        xs.first()
                    } else {
                        xs.last()
                    };
                    x.cloned()
                        .ok_or_else(|| format!("`{name}` of an empty array has no value"))
                }
            }
        }
        Op::Abs => Ok(Scalar::Num(want_number(&a[0], "abs")?.abs())),
        Op::Nchar => match &a[0] {
            Scalar::Str(s) => Ok(Scalar::Num(s.chars().count() as f64)),
            other => Err(format!("`nchar` takes a string, found {}", other.shown_text())),
        },
        Op::Add | Op::Mul | Op::Min | Op::Max => {
            let mut xs = Vec::with_capacity(a.len());
            for v in a {
                xs.push(want_number(v, "arithmetic")?);
            }
            Ok(Scalar::Num(match op {
                Op::Add => xs.iter().sum(),
                Op::Mul => xs.iter().product(),
                Op::Min => xs.iter().fold(f64::INFINITY, |m, &x| extreme(true, m, x)),
                _ => xs
                    .iter()
                    .fold(f64::NEG_INFINITY, |m, &x| extreme(false, m, x)),
            }))
        }
        Op::Sub => {
            let x = want_number(&a[0], "-")?;
            Ok(Scalar::Num(match a.get(1) {
                Some(y) => x - want_number(y, "-")?,
                None => -x,
            }))
        }
        Op::Div | Op::FloorMod | Op::FloorDiv => {
            let (x, y) = (want_number(&a[0], "/")?, want_number(&a[1], "/")?);
            if y == 0.0 && !x.is_nan() {
                return Err(ZERO.to_string());
            }
            Ok(Scalar::Num(match op {
                Op::Div => x / y,
                Op::FloorMod => floored_mod(x, y),
                _ => floor_div(x, y),
            }))
        }
        Op::Floor => Ok(Scalar::Num(want_number(&a[0], "floor")?.floor())),
        Op::Ceiling => Ok(Scalar::Num(want_number(&a[0], "ceiling")?.ceil())),
        // R's round(): halves to even (IEC 60559).
        Op::Round => Ok(Scalar::Num(want_number(&a[0], "round")?.round_ties_even())),
        Op::In => match (&a[0], &a[1]) {
            (Scalar::Str(n), Scalar::Str(s)) => bool_(s.contains(n.as_str())),
            (other, Scalar::Str(_)) => Err(format!(
                "`in` over a string takes a string, found {}",
                other.shown_text()
            )),
            (needle, Scalar::Array(hay)) => bool_(hay.iter().any(|i| scalar_eq(i, needle))),
            (_, other) => Err(format!("`in` searches an array, found {}", other.shown_text())),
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
                    other => {
                        return Err(format!(
                            "`cat` joins strings and numbers, found {}",
                            other.shown_text()
                        ));
                    }
                }
            }
            Ok(Scalar::Str(out))
        }
        Op::Length => match &a[0] {
            Scalar::Array(i) => Ok(Scalar::Num(i.len() as f64)),
            Scalar::Str(_) => Err(
                "`length` counts the elements of an array, found a string; `nchar` counts a string's characters"
                    .to_string(),
            ),
            other => Err(format!("`length` counts the elements of an array, found {}", other.shown_text())),
        },
        Op::Subset => match (&a[0], &a[1]) {
            (Scalar::Array(x), Scalar::Array(y)) => {
                bool_(x.iter().all(|i| y.iter().any(|j| scalar_eq(i, j))))
            }
            _ => Err("`subset` takes arrays".to_string()),
        },
        Op::NonIncreasing | Op::NonDecreasing => {
            let Scalar::Array(xs) = &a[0] else {
                return Err("`non_increasing` takes an array".to_string());
            };
            let mut ok = true;
            for w in xs.windows(2) {
                let o = scalar_cmp(&w[0], &w[1]).map_err(|_| {
                    "an ordered array holds numbers, dates, or date-times".to_string()
                })?;
                ok &= match o {
                    Some(Ordering::Less) => op == Op::NonDecreasing,
                    Some(Ordering::Greater) => op == Op::NonIncreasing,
                    Some(Ordering::Equal) => true,
                    None => false,
                };
            }
            bool_(ok)
        }
        Op::Nrow | Op::Ncol | Op::Dim => Err(format!(
            "`{}` takes a table or a matrix, found {}",
            measure_name(op),
            a[0].kind()
        )),
    }
}

/// The name of `nrow()`, `ncol()`, or `dim()`.
fn measure_name(op: Op) -> &'static str {
    match op {
        Op::Nrow => "nrow",
        Op::Ncol => "ncol",
        _ => "dim",
    }
}
