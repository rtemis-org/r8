//! The literals of the IR: a value of a field type in R8's own kinds, such
//! as a field's default, normalized through its type where it is built.
//!
//! A [`Literal`] holds a value as its type reads it: a number is an integer
//! or a double as its type decides, a date is a count of days, a date-time a
//! count of microseconds, a factor of declared levels the level of each
//! cell, and a record the members present, by name. A value of `type_semi_structured()`
//! holds the kinds without a declared type alone: null, logical, integer,
//! double, character, list, and map. Equality and the hash are derived, and
//! a double compares by its bits ([`Double`]), so that two literals of one
//! type are equal exactly where their forms are.
//!
//! [`Literal::of`] builds a literal from a value in any host's form through
//! [`crate::access::Access`], and [`LiteralRef`] reads a literal through the
//! same trait, so that every reader of the core (validation, the hash,
//! equality, and `.r8d` files) reads a literal as it reads a host's value.
//! The JSON form of a literal, an export, is written and read in the module
//! `json` ([`Literal::to_tree`], [`Literal::from_tree`]); the binary form is
//! the declaration record's ([`crate::record::literal_bytes`]).

mod access;
mod build;
mod fill;
mod json;

use super::double::{ConstantError, Double};
use crate::access::Form;
use crate::name::QualifiedName;
use crate::problem::{Lit, Syntax};

pub use access::LiteralRef;

/// The members of a record, a struct variant, or a map: each name and its
/// value.
pub type Members = Box<[(Box<str>, Literal)]>;

/// A value of the IR in R8's kinds.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Literal {
    /// No value: the absent value of an option, the names of a dimension without names, or
    /// the null of a value of `type_semi_structured()`.
    Null,
    /// The missing value of a type that admits one: that of an atomic type, or a missing item
    /// of a sequence.
    Missing,
    /// A value of `type_logical()`.
    Logical(bool),
    /// A whole number of R8's integer domain, -2147483647 to 2147483647: a
    /// value of `type_integer()`, a value of `type_position()` counted from
    /// 0, or an integer of a value without a declared type.
    Integer(i32),
    /// A value of `type_double()`, or a number of a value of `type_semi_structured()`.
    Double(Double),
    /// A string: a value of `type_character()`, the level of a cell of
    /// `type_factor()`, or a string of a value of `type_semi_structured()`.
    Character(Box<str>),
    /// The bytes of a value of `type_raw()`.
    Raw(Box<[u8]>),
    /// A value of `type_date()`: days since 1970-01-01.
    Date(i32),
    /// A value of `type_posixct()` or `type_posixct_open()`.
    Datetime {
        /// Microseconds since 1970-01-01T00:00:00Z.
        micros: i64,
        /// The zone that a value of `type_posixct_open()` states; `None` for
        /// an unset zone, and for a value of `type_posixct()`, whose zone is
        /// its type's.
        zone: Option<Box<str>>,
    },
    /// A value of `type_civil_datetime()`: microseconds since the civil
    /// reading 1970-01-01T00:00:00.
    CivilDatetime(i64),
    /// A value of `type_factor_open()`, which carries its levels.
    Factor {
        /// The levels, in order, unused ones included.
        levels: Box<[Box<str>]>,
        /// The code of each cell, from 1, and
        /// [`crate::access::MISSING_CODE`] for a missing cell.
        codes: Box<[i32]>,
    },
    /// The items of a sequence, in order: a value of `vec()`, the cells of
    /// `type_factor()` (each a [`Literal::Character`] level or
    /// [`Literal::Null`]), or an array of a value of `type_semi_structured()`.
    List(Box<[Literal]>),
    /// A dense matrix or array of `type_matrix()` or `type_array()`.
    Dense {
        /// The extent of each dimension.
        shape: Box<[u64]>,
        /// The items, in column-major order.
        data: Box<[Literal]>,
        /// The names of each dimension, where the value has names: a
        /// [`Literal::List`] of [`Literal::Character`] names, a missing name
        /// [`Literal::Null`], or [`Literal::Null`] for a dimension without
        /// names.
        dimnames: Option<Box<[Literal]>>,
    },
    /// A value of a struct: the members present, by name, in declared order.
    /// A member that the record does not hold is omitted, and takes its
    /// field's default where it is read.
    Record(Members),
    /// A value of an enum: the name of its variant and its members.
    Variant {
        /// The variant's name.
        name: Box<str>,
        /// The members, by the variant's kind.
        value: VariantValue,
    },
    /// The entries of a map: of `btree_map()`, its keys in code-point order;
    /// of `index_map()`, its entries in their order; of an object of a value
    /// of `type_semi_structured()`, its names in code-point order. The keys are
    /// distinct.
    Map(Members),
    /// A value of `dyn()` or `subtype()`: the concrete type that it names,
    /// and its value as a value of that type.
    Concrete {
        /// The concrete type.
        ty: QualifiedName,
        /// The value.
        value: Box<Literal>,
    },
}

/// The members of an enum's value, by the kind of its variant.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum VariantValue {
    /// A unit variant, which holds no member.
    Unit,
    /// A struct variant: its members present, by name, in declared order.
    Struct(Members),
    /// A newtype variant: the members present of its value of the wrapped
    /// struct, by name, in declared order.
    Newtype(Members),
}

impl VariantValue {
    /// The members, empty for a unit variant.
    pub fn members(&self) -> &[(Box<str>, Literal)] {
        match self {
            VariantValue::Unit => &[],
            VariantValue::Struct(m) | VariantValue::Newtype(m) => m,
        }
    }
}

impl Literal {
    /// A double of a value ([`Double::value`]).
    pub fn double(x: f64) -> Literal {
        Literal::Double(Double::value(x))
    }

    /// Clears the sign of each double of `self` that is zero, at every depth:
    /// the form in which a declaration's identity reads a default, so that a
    /// default of `-0` and one of `0` make one declaration.
    pub fn clear_zero_signs(&mut self) {
        let members = |m: &mut Members| m.iter_mut().for_each(|(_, x)| x.clear_zero_signs());
        match self {
            Literal::Double(d) if d.get() == 0.0 => *d = Double::value(0.0),
            Literal::List(xs) | Literal::Dense { data: xs, .. } => {
                xs.iter_mut().for_each(Literal::clear_zero_signs);
            }
            Literal::Record(m)
            | Literal::Map(m)
            | Literal::Variant {
                value: VariantValue::Struct(m) | VariantValue::Newtype(m),
                ..
            } => members(m),
            Literal::Concrete { value, .. } => value.clear_zero_signs(),
            _ => {}
        }
    }

    /// The member `name` of a record or of a variant's value, through the
    /// value of a `dyn()` or `subtype()`.
    pub fn member(&self, name: &str) -> Option<&Literal> {
        let members: &[(Box<str>, Literal)] = match self {
            Literal::Record(m) => m,
            Literal::Variant { value, .. } => value.members(),
            Literal::Concrete { value, .. } => return value.member(name),
            _ => return None,
        };
        members.iter().find(|(k, _)| &**k == name).map(|(_, x)| x)
    }

    /// Whether the literal is a value, neither [`Literal::Null`] nor [`Literal::Missing`].
    pub fn is_value(&self) -> bool {
        !matches!(self, Literal::Null | Literal::Missing)
    }

    /// The kind of the literal, for a message: "null", "an integer", and so
    /// on.
    pub fn kind(&self) -> &'static str {
        match self {
            Literal::Null => "null",
            Literal::Missing => "a missing value",
            Literal::Logical(_) => "a logical",
            Literal::Integer(_) => "an integer",
            Literal::Double(_) => "a double",
            Literal::Character(_) => "a string",
            Literal::Raw(_) => "bytes",
            Literal::Date(_) => "a date",
            Literal::Datetime { .. } => "a date-time",
            Literal::CivilDatetime(_) => "a civil date-time",
            Literal::Factor { .. } => "a factor",
            Literal::List(_) => "a list",
            Literal::Dense { .. } => "a matrix",
            Literal::Record(_) => "a record",
            Literal::Variant { .. } => "a variant",
            Literal::Map(_) => "a map",
            Literal::Concrete { .. } => "a value of a named type",
        }
    }
}

/// A step from a value to a value within it, for the place of a
/// [`LiteralError`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Step {
    /// The member of a record, a variant, or a map, by its name.
    Member(Box<str>),
    /// The item of a sequence, a factor, or a matrix, by its position from 0.
    Item(usize),
}

/// Why a value has no literal of its type, or a literal no form of its type.
#[derive(Debug, Clone, PartialEq)]
pub enum Reason {
    /// The host form does not read as a value of the type: the problem that
    /// the host's reader reports.
    Form(Form),
    /// A whole number outside R8's integer domain, -2147483647 to
    /// 2147483647.
    IntegerRange(i64),
    /// A date outside the days that an `i32` counts.
    DateRange(i64),
    /// A number of a value of `type_semi_structured()` that is not finite.
    Constant(ConstantError),
    /// A member that the record's type does not declare.
    UnknownMember(Box<str>),
    /// A key that a map holds twice.
    RepeatedKey(Box<str>),
    /// Two keys of a map out of code-point order: the first as given, and
    /// the key after it, which comes before it in that order.
    KeysOutOfOrder {
        /// The key given first.
        first: Box<str>,
        /// The key given after `first`.
        second: Box<str>,
    },
    /// A variant that the enum does not declare.
    UnknownVariant(Box<str>),
    /// A named type that the lookup does not hold.
    UnknownType(QualifiedName),
    /// A value of `dyn()` or `subtype()` that names no type: what the host
    /// reports.
    Unnamed(String),
    /// A code of a factor outside its levels: the code.
    Code(i32),
    /// A date-time whose stated zone differs from the zone of its type.
    Zone {
        /// The zone of the type, `None` for an unset zone.
        declared: Option<Box<str>>,
        /// The zone that the value states, `None` for an unset zone.
        stated: Option<Box<str>>,
    },
    /// A value nests deeper than [`crate::validate::MAX_NESTING`] levels.
    TooDeep,
    /// A value of a type that holds no literal: a sparse matrix, a table,
    /// or a host-only value. The type's notation. Its message names the two
    /// ways to declare such a field or parameter: an option of the type,
    /// whose default is its missing value, and the value given where it is
    /// built.
    NoLiteral(&'static str),
    /// A value of a table or a sparse matrix, whose type's notation is
    /// `ty`, within the member `member` of a value of `of` that a holder of a
    /// type declared in Rust holds: the reason that the read of a document of
    /// a type of `#[derive(R8)]` gives in place of [`Reason::NoLiteral`]
    /// there.
    HolderMemberTypeUnsupported {
        /// The held value's type.
        of: QualifiedName,
        /// The member of `of` that holds the value.
        member: Box<str>,
        /// The notation of the value's type.
        ty: &'static str,
    },
    /// A literal of another kind than its type's: the kind of the type, and
    /// the literal's kind.
    Kind {
        /// What the type reads.
        expected: &'static str,
        /// The literal's kind ([`Literal::kind`]).
        found: &'static str,
    },
}

/// Why a value has no literal of its type, or a literal no form of its type,
/// at the place within the value that [`LiteralError::path`] names.
#[derive(Debug, Clone, PartialEq)]
pub struct LiteralError {
    /// The steps from the value to the place of the problem, empty for the
    /// value itself.
    pub path: Vec<Step>,
    /// The problem.
    pub reason: Reason,
}

impl LiteralError {
    /// The problem `reason` at the value itself.
    pub fn new(reason: Reason) -> Self {
        LiteralError {
            path: Vec::new(),
            reason,
        }
    }

    /// The same problem, within the value at the step `step`.
    pub(crate) fn within(mut self, step: Step) -> Self {
        self.path.insert(0, step);
        self
    }

    /// The problem of a value of `of` that a holder holds: a table or a
    /// sparse matrix within a member of `of` is
    /// [`Reason::HolderMemberTypeUnsupported`]; any other problem is unchanged.
    pub(crate) fn held_in(self, of: &QualifiedName) -> Self {
        match (&self.reason, self.path.first()) {
            (
                Reason::NoLiteral(ty @ ("type_table()" | "type_sparse_matrix()")),
                Some(Step::Member(member)),
            ) => LiteralError {
                reason: Reason::HolderMemberTypeUnsupported {
                    of: of.clone(),
                    member: member.clone(),
                    ty,
                },
                path: self.path,
            },
            _ => self,
        }
    }
}

impl LiteralError {
    /// The JSON Pointer of the place of the problem below the value: each
    /// step, then the place below it that a problem of the host form names.
    pub fn pointer(&self) -> String {
        let mut out = String::new();
        for s in &self.path {
            out.push('/');
            match s {
                Step::Member(name) => out.push_str(&crate::problem::pointer_token(name)),
                Step::Item(i) => out.push_str(&i.to_string()),
            }
        }
        if let Reason::Form(f) = &self.reason {
            out.push_str(&f.suffix);
        }
        out
    }

    /// The problem as the validator reports one, at the typed path of its
    /// place: a problem of the host form, an integer outside R8's domain, and
    /// a date-time of another zone by their requirement and the value found,
    /// and another reason as its text.
    pub(crate) fn into_value_error(self) -> crate::validate::ValueError {
        use crate::problem::{Held, Problem, Segment};
        use crate::rules::Shown;
        let mut at: Vec<Segment> = (self.path.into_iter())
            .map(|s| match s {
                Step::Member(name) => Segment::Key(name.into(), None),
                Step::Item(i) => Segment::Element(i as u64, Held::Boxed),
            })
            .collect();
        let zone = |z: Option<Box<str>>| z.map(String::from);
        let mut form = match self.reason {
            Reason::Form(form) => form,
            Reason::IntegerRange(x) => crate::access::out_of_range(Shown::Number(x.to_string())),
            Reason::Zone { declared, stated } => Form::problem(
                "zone_differs",
                Problem::Zone(zone(declared)),
                Some(Shown::Zone(zone(stated))),
            ),
            other => Form::new("no_literal", other.to_string()),
        };
        if !form.suffix.is_empty() {
            at.push(Segment::Form(std::mem::take(&mut form.suffix)));
        }
        crate::validate::ValueError::of_form(form, at)
    }

    /// The message in the syntax `s`: a problem of the host form stated by
    /// its parts, with the action that it decides for an atomic vector of a
    /// length other than one given for a value of `type_semi_structured()`,
    /// with `as.list()` in R
    /// ([`crate::problem::action::HostAction::VectorAsList`]); the zones of
    /// [`Reason::Zone`] as string literals of `s`; another reason in the
    /// host-neutral syntax.
    pub fn message_in(&self, s: &dyn Syntax) -> String {
        let form = match &self.reason {
            Reason::Form(form) => form,
            Reason::Zone { declared, stated } => return zone_reason(declared, stated, s),
            other => return other.to_string(),
        };
        let (problem, found) = &*form.parts;
        if let crate::problem::Problem::Text(_) = problem {
            return self.reason.to_string();
        }
        let out = problem.sentence(&[], found.as_ref(), None, None, s);
        match problem {
            crate::problem::Problem::SemiStructured { vector: true, .. } => {
                let fix = crate::problem::action::HostAction::VectorAsList { path: Vec::new() };
                format!("{}; {}.", out.trim_end_matches('.'), fix.text(s))
            }
            _ => out,
        }
    }
}

/// The sentence of [`Reason::Zone`] in the syntax `s`, each zone a string
/// literal, or "an unset zone".
fn zone_reason(declared: &Option<Box<str>>, stated: &Option<Box<str>>, s: &dyn Syntax) -> String {
    let zone = |z: &Option<Box<str>>| match z {
        Some(z) => format!("the zone {}", s.lit(&Lit::Str(z.to_string()))),
        None => "an unset zone".to_string(),
    };
    format!(
        "the date-time states {}, and its type {}",
        zone(stated),
        zone(declared)
    )
}

impl std::fmt::Display for Reason {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Reason::Form(form) => f.write_str(&form.message()),
            Reason::IntegerRange(x) => write!(
                f,
                "{x} lies outside R8's integers, -2147483647 to 2147483647"
            ),
            Reason::DateRange(d) => write!(
                f,
                "the date {d} days from 1970-01-01 lies outside the days that R8 counts"
            ),
            Reason::Constant(e) => write!(f, "{e}"),
            Reason::UnknownMember(m) => write!(f, "the type declares no member `{m}`"),
            Reason::RepeatedKey(k) => write!(f, "the key `{k}` appears twice"),
            Reason::KeysOutOfOrder { first, second } => write!(
                f,
                "the key `{second}` follows `{first}`, which it precedes in code-point order"
            ),
            Reason::UnknownVariant(v) => write!(f, "the enum declares no variant `{v}`"),
            Reason::UnknownType(q) => write!(f, "the type `{q}` is not declared"),
            Reason::Unnamed(m) => f.write_str(m),
            Reason::Code(c) => write!(f, "the code {c} lies outside the factor's levels"),
            Reason::Zone { declared, stated } => {
                f.write_str(&zone_reason(declared, stated, &crate::problem::Neutral))
            }
            Reason::TooDeep => write!(
                f,
                "the value nests deeper than {} levels",
                crate::validate::MAX_NESTING
            ),
            Reason::NoLiteral(n) => {
                let open = n.strip_suffix(')').unwrap_or(n);
                write!(
                    f,
                    "a declaration holds no value of `{n}`: declare `optional({open}...))` \
                     with the missing value as its default, or give the value where the struct \
                     is built or the function is called"
                )
            }
            Reason::HolderMemberTypeUnsupported { of, member, ty } => write!(
                f,
                "within the member `{member}` of `{of}`, a value of `{ty}`, which a field of \
                 `subtype()` or `dyn()` of a type declared in Rust does not hold"
            ),
            Reason::Kind { expected, found } => write!(f, "expected {expected}, found {found}"),
        }
    }
}

impl std::fmt::Display for LiteralError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.reason.fmt(f)
    }
}

impl std::error::Error for LiteralError {}

impl From<Reason> for LiteralError {
    fn from(reason: Reason) -> Self {
        LiteralError::new(reason)
    }
}

impl From<Form> for LiteralError {
    fn from(f: Form) -> Self {
        LiteralError::new(Reason::Form(f))
    }
}

#[cfg(test)]
mod tests;
