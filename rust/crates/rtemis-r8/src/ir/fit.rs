//! The fit of one field type to another: a type that a declared type
//! admits, by the relation that required fields of traits use, and that the
//! return types of methods use; and the connection of one field type to
//! another, which states whether the values of the first satisfy the second.

use super::document::TypeDef;
use super::types::{CharacterType, DoubleType, FieldType};
use crate::name::QualifiedName;
use crate::refine::{as_double, character_within, double_within, is_column_within};
use crate::rules::TypeLookup;

/// `true` when a value of type `have` is always a value of type `want`:
/// the two are equal; `want` is `option(T)` and `have` is `T'` or
/// `option(T')` with `T'` fitting `T`; `want` admits a missing value and `have` fits it
/// without its own; `want` is `subtype(P)` and `have`
/// is a struct type, or `subtype()` of one, that is a subtype of `P`; or
/// `want` is `dyn(Tr)` and `have` is a type that implements `Tr`, or
/// `dyn(Tr)` itself. A constraint narrows nothing: `type_double(min = 0)`
/// fits `type_double(min = 0)` only.
pub fn fits(lookup: &dyn TypeLookup, have: &FieldType, want: &FieldType) -> bool {
    if have == want {
        return true;
    }
    match want {
        FieldType::Option { inner: w } => match have {
            FieldType::Option { inner: h } => fits(lookup, h, w),
            h => fits(lookup, h, w),
        },
        FieldType::AllowMissing { inner: w } => fits(lookup, have.split_missing().0, w),
        FieldType::Subtype { of } => match have {
            FieldType::Named { name } | FieldType::Subtype { of: name } => {
                lookup.is_subtype(name, of)
            }
            _ => false,
        },
        FieldType::Dyn { r#trait } => match have {
            FieldType::Named { name } => lookup.implements(r#trait, name).is_some(),
            _ => false,
        },
        _ => false,
    }
}

/// Whether the values of one type satisfy another, as [`connection`] finds it
/// from the two types.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Connection {
    /// Every value does, or does after a change of storage that keeps the
    /// value, as an integer at a double.
    Always,
    /// Some values may, so that the value decides.
    Depends,
    /// No value does, but for an empty container and a missing value, which
    /// satisfy types that have nothing else in common: an empty sequence of
    /// dates is a sequence of texts too, at any depth of vectors, maps,
    /// matrices, arrays, and options. A step that gives dates to one that takes
    /// texts is a mistake even where a run would meet an empty value.
    Never,
}

/// Whether a value of type `have` satisfies the type `want`, where a host
/// passes the value itself, with its class, and not its document.
///
/// [`Connection::Always`] holds for every value in every host, and
/// [`Connection::Never`] for every value but those that it names. A pair that
/// the types do not decide is [`Connection::Depends`]:
///
/// - One value at a sequence of its type, and a sequence at one value,
///   depend: a value of R is a vector of length one, and one of Python is not.
/// - Two date-time types of other zones depend: a value may state no zone.
/// - An object of a host's class, a value of `type_semi_structured()`, and a
///   type that `lookup` does not hold depend.
///
/// [`fits`] is the stricter relation, of a declared type that another admits.
pub fn connection(lookup: &dyn TypeLookup, have: &FieldType, want: &FieldType) -> Connection {
    use Connection::{Always, Depends, Never};
    use FieldType as T;
    if fits(lookup, have, want) {
        return Always;
    }
    match (have, want) {
        // The null of an option satisfies every option.
        (T::Option { inner: h }, T::Option { inner: w })
        | (T::AllowMissing { inner: h }, T::AllowMissing { inner: w }) => connection(lookup, h, w),
        (h, T::Option { inner }) if !matches!(h, T::Option { .. }) => connection(lookup, h, inner),
        (T::Option { inner } | T::AllowMissing { inner }, w) => {
            match connection(lookup, inner, w) {
                Never => Never,
                _ => Depends,
            }
        }
        (h, T::AllowMissing { inner }) => connection(lookup, h, inner),
        (T::SemiStructured | T::HostClass { .. }, _)
        | (_, T::SemiStructured | T::HostClass { .. }) => Depends,
        (T::Integer(_), T::Integer(_)) | (T::Double(_), T::Double(_)) => {
            numbers(have, want, is_column_within(have, want))
        }
        (T::Integer(h), T::Double(w)) => numbers(have, want, double_within(&as_double(h), w)),
        (T::Double(_), T::Integer(_)) => numbers(have, want, false),
        (T::Character(h), T::Character(w)) => match &w.values {
            _ if character_within(h, w) => Always,
            Some(values) if excludes(h, values) => Never,
            _ => Depends,
        },
        (T::Character(h), T::Factor { levels, .. }) if excludes(h, levels) => Never,
        // The rounding below the microsecond is the one difference of two
        // date-time types beside their zones.
        (
            T::Posixct {
                zone: h,
                round_to_microsecond: rounds,
            },
            T::Posixct {
                zone: w,
                round_to_microsecond,
            },
        ) => always_or_depends(h == w && (*round_to_microsecond || !rounds)),
        (
            T::Posixct {
                round_to_microsecond: rounds,
                ..
            }
            | T::PosixctOpen {
                round_to_microsecond: rounds,
            },
            T::PosixctOpen {
                round_to_microsecond,
            },
        ) => always_or_depends(*round_to_microsecond || !rounds),
        (T::Factor { levels: h, .. }, T::Factor { levels: w, .. })
            if !h.iter().any(|l| w.contains(l)) =>
        {
            Never
        }
        (T::Factor { .. }, T::Factor { .. }) => always_or_depends(is_column_within(have, want)),
        // Two stated formats that differ share no file.
        (
            T::File {
                format: h,
                secondary_files: hs,
            },
            T::File {
                format: w,
                secondary_files: ws,
            },
        ) => match (h, w) {
            (Some(h), Some(w)) if h != w => Never,
            (None, Some(_)) => Depends,
            _ => always_or_depends(ws.iter().all(|x| hs.contains(x))),
        },
        (T::Directory { must_contain: h }, T::Directory { must_contain: w }) => {
            always_or_depends(w.iter().all(|x| h.contains(x)))
        }
        (T::FactorOpen { .. }, T::FactorOpen { .. }) => {
            always_or_depends(is_column_within(have, want))
        }
        (
            T::Vec {
                element: h,
                min_length: h_min,
                max_length: h_max,
                unique: h_unique,
            },
            T::Vec {
                element: w,
                min_length: w_min,
                max_length: w_max,
                unique: w_unique,
            },
        ) => {
            let (h_min, w_min) = (h_min.unwrap_or(0), w_min.unwrap_or(0));
            let below = |max: &Option<u32>, min: u32| max.is_some_and(|m| m < min);
            let items = connection(lookup, h, w);
            if items == Never || below(h_max, w_min) || below(w_max, h_min) {
                return Never;
            }
            let length = h_min >= w_min && w_max.is_none_or(|w| h_max.is_some_and(|h| h <= w));
            always_or_depends(items == Always && length && (*h_unique || !w_unique))
        }
        (
            h,
            T::Vec {
                element,
                min_length,
                max_length,
                ..
            },
        ) if h.is_scalar() => one_value(connection(lookup, h, element), *min_length, *max_length),
        (
            T::Vec {
                element,
                min_length,
                max_length,
                ..
            },
            w,
        ) if w.is_scalar() => one_value(connection(lookup, element, w), *min_length, *max_length),
        (T::BtreeMap { value: h, keys: hk }, T::BtreeMap { value: w, keys: wk })
        | (T::IndexMap { value: h, keys: hk }, T::IndexMap { value: w, keys: wk }) => {
            let apart = (wk.values.as_ref()).is_some_and(|values| excludes(hk, values));
            match connection(lookup, h, w) {
                Never => Never,
                _ if apart => Never,
                items => always_or_depends(items == Always && character_within(hk, wk)),
            }
        }
        (
            T::Matrix {
                element: h,
                nrow: hr,
                ncol: hc,
            },
            T::Matrix {
                element: w,
                nrow: wr,
                ncol: wc,
            },
        )
        | (
            T::SparseMatrix {
                element: h,
                nrow: hr,
                ncol: hc,
            },
            T::SparseMatrix {
                element: w,
                nrow: wr,
                ncol: wc,
            },
        ) => sized(connection(lookup, h, w), &[(hr, wr), (hc, wc)]),
        (
            T::Array {
                element: h,
                dim: hd,
            },
            T::Array {
                element: w,
                dim: wd,
            },
        ) => sized(connection(lookup, h, w), &[(hd, wd)]),
        // The class of a data frame may implement a trait, as its impl in the host
        // states, except that of R8's tables.
        (T::Table { .. } | T::TableOf { .. }, T::Dyn { r#trait }) => {
            if r#trait.to_string() == crate::ir::dispatch::TABLE {
                Never
            } else {
                Depends
            }
        }
        (
            T::Named { .. } | T::Subtype { .. } | T::Dyn { .. },
            T::Named { .. } | T::Subtype { .. } | T::Dyn { .. },
        ) => objects(lookup, have, want),
        _ => match (items(have), items(want)) {
            // Two containers of other forms.
            (Some(h), Some(w)) if connection(lookup, h, w) == Never => Never,
            _ => match (Kind::of(lookup, have), Kind::of(lookup, want)) {
                (Some(h), Some(w)) if !h.shares(w) => Never,
                _ => Depends,
            },
        },
    }
}

/// The type of the items of a container.
pub(crate) fn items(t: &FieldType) -> Option<&FieldType> {
    match t {
        FieldType::Vec { element, .. }
        | FieldType::Matrix { element, .. }
        | FieldType::SparseMatrix { element, .. }
        | FieldType::Array { element, .. } => Some(element),
        FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. } => Some(value),
        _ => None,
    }
}

fn always_or_depends(always: bool) -> Connection {
    if always {
        Connection::Always
    } else {
        Connection::Depends
    }
}

/// The connection of two types of numbers, where `within` states that every
/// number of `have` is one of `want`.
fn numbers(have: &FieldType, want: &FieldType, within: bool) -> Connection {
    let as_doubles = |t: &FieldType| match t {
        FieldType::Integer(i) => Some(as_double(i)),
        FieldType::Double(d) => Some(d.clone()),
        _ => None,
    };
    match (as_doubles(have), as_doubles(want)) {
        _ if within => Connection::Always,
        (Some(h), Some(w)) if disjoint(&h, &w) => Connection::Never,
        _ => Connection::Depends,
    }
}

/// Whether no number is a value of both types.
fn disjoint(a: &DoubleType, b: &DoubleType) -> bool {
    for (x, y) in [(a, b), (b, a)] {
        if let Some(values) = &x.values {
            return !values.iter().any(|v| x.admits(*v) && y.admits(*v));
        }
    }
    [(a.lower, b.upper), (b.lower, a.upper)]
        .into_iter()
        .any(|(lower, upper)| match (lower, upper) {
            (Some(l), Some(u)) => {
                l.value > u.value || (l.value == u.value && (l.exclusive || u.exclusive))
            }
            _ => false,
        })
}

/// Whether `t` states its values and `texts` holds none of them.
fn excludes(t: &CharacterType, texts: &[Box<str>]) -> bool {
    (t.values.as_ref()).is_some_and(|values| !values.iter().any(|v| texts.contains(v)))
}

/// The connection of one value and a sequence of `min` to `max` items, by the
/// connection of the value and an item.
fn one_value(item: Connection, min: Option<u32>, max: Option<u32>) -> Connection {
    if item == Connection::Never || min.is_some_and(|m| m > 1) || max == Some(0) {
        Connection::Never
    } else {
        Connection::Depends
    }
}

/// The connection of two matrices or arrays, by that of their elements and the
/// extents that each type states.
fn sized<T: PartialEq>(element: Connection, sizes: &[(&Option<T>, &Option<T>)]) -> Connection {
    let apart = |(h, w): &(&Option<T>, &Option<T>)| h.is_some() && w.is_some() && h != w;
    if element == Connection::Never || sizes.iter().any(apart) {
        return Connection::Never;
    }
    let within = sizes.iter().all(|(h, w)| w.is_none() || h == w);
    always_or_depends(element == Connection::Always && within)
}

/// The connection of two types of objects, each a named type, `subtype()`, or
/// `dyn()`, where `have` does not fit `want`.
fn objects(lookup: &dyn TypeLookup, have: &FieldType, want: &FieldType) -> Connection {
    use Connection::{Always, Depends, Never};
    use FieldType as T;
    let known = |q: &QualifiedName| lookup.find(q).is_some();
    let is_table = |q: &QualifiedName| matches!(lookup.find(q), Some(TypeDef::Table(_)));
    match (have, want) {
        // A subtype inherits the impls of its ancestors, and may have impls of
        // its own.
        (T::Subtype { of }, T::Dyn { r#trait }) => {
            if lookup.implements(r#trait, of).is_some() {
                Always
            } else {
                Depends
            }
        }
        (T::Named { name }, T::Dyn { r#trait }) | (T::Dyn { r#trait }, T::Named { name })
            if known(name)
                && lookup.trait_of(r#trait).is_some()
                && lookup.implements(r#trait, name).is_none()
                // The host writes the impl for tables.
                && !(is_table(name)
                    && r#trait.to_string() == crate::diagnostic::dispatch::TABULAR) =>
        {
            Never
        }
        (
            T::Named { name: h } | T::Subtype { of: h },
            T::Named { name: w } | T::Subtype { of: w },
        ) if known(h)
            && known(w)
            && !(is_table(h) && is_table(w))
            && !lookup.is_subtype(h, w)
            && !lookup.is_subtype(w, h) =>
        {
            Never
        }
        _ => Depends,
    }
}

/// A kind of value that a host tells from every other.
#[derive(Debug, Clone, Copy, PartialEq)]
enum Kind {
    Logical,
    Number,
    Text,
    Raw,
    Date,
    Instant,
    Civil,
    Factor,
    File,
    Directory,
    /// A data frame.
    Table,
    /// A value of a struct.
    Struct,
    /// A value of another type of R8: an enum, a table, or a type that a
    /// trait or a type outside the lookup names.
    Object,
}

impl Kind {
    /// The kind of the values of `t`; `None` for a container, whose form
    /// differs from host to host.
    fn of(lookup: &dyn TypeLookup, t: &FieldType) -> Option<Kind> {
        Some(match t {
            FieldType::Logical => Kind::Logical,
            FieldType::Integer(_) | FieldType::Position | FieldType::Double(_) => Kind::Number,
            FieldType::Character(_) => Kind::Text,
            FieldType::Raw => Kind::Raw,
            FieldType::Date => Kind::Date,
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => Kind::Instant,
            FieldType::CivilDatetime => Kind::Civil,
            FieldType::Factor { .. } | FieldType::FactorOpen { .. } => Kind::Factor,
            FieldType::Table { .. } | FieldType::TableOf { .. } => Kind::Table,
            FieldType::Subtype { .. } => Kind::Struct,
            FieldType::Named { name } => match lookup.find(name) {
                Some(TypeDef::Struct(_)) => Kind::Struct,
                _ => Kind::Object,
            },
            FieldType::File { .. } => Kind::File,
            FieldType::Directory { .. } => Kind::Directory,
            FieldType::Dyn { .. } => Kind::Object,
            FieldType::Matrix { .. }
            | FieldType::Array { .. }
            | FieldType::SparseMatrix { .. }
            | FieldType::MatrixOf { .. }
            | FieldType::SemiStructured
            | FieldType::HostClass { .. }
            | FieldType::Vec { .. }
            | FieldType::Option { .. }
            | FieldType::AllowMissing { .. }
            | FieldType::BtreeMap { .. }
            | FieldType::IndexMap { .. } => return None,
        })
    }

    /// Whether a value of one kind may be one of the other: a text names a
    /// level of a factor or a variant of an enum, and a data frame has the
    /// columns of a table type or of a struct.
    fn shares(self, other: Kind) -> bool {
        use Kind::{Factor, Object, Struct, Table, Text};
        let one_way = |a, b| matches!((a, b), (Text, Factor | Object) | (Table, Object | Struct));
        self == other || one_way(self, other) || one_way(other, self)
    }
}

#[cfg(test)]
mod tests;
