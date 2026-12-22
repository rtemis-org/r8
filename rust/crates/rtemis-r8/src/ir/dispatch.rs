//! Multiple dispatch: the positions of an impl, the orphan rule over them,
//! coherence across namespaces, ambiguity, and the selection of a call's
//! impl.
//!
//! A trait dispatches on the parameters its methods mark, the first when
//! none is marked ([`TraitDef::dispatch_arity`]). An impl gives one type per
//! dispatched position: its `target`, then the first `arity - 1` of its
//! `type_args`; [`TypeRef::Any`] matches any value. A position's types are
//! ordered by `extends`, with any above every type, so an impl is more
//! specific than another when it is at least as specific in every position
//! and more specific in one. With single inheritance, a call is ambiguous
//! exactly when two applicable impls are each more specific in some position
//! and no impl is declared at their meet, which [`ambiguities`] finds from
//! the impls alone.
//! spec: R8/class-system#multiple-dispatch

use super::check::DeclError;
use super::decl::{BaseShape, ClassSystem, ImplDef, RequiredField, ReturnType, TraitDef, TypeRef};
use super::decl_error::{DeclErrorKind as K, Unfit};
use super::types::FieldType;
use crate::name::{Name, QualifiedName};
use crate::rules::{DocumentSet, TypeLookup};

/// The dispatched positions of an impl of a trait of `arity` positions: its
/// target, then its first `arity - 1` type arguments.
pub fn positions(imp: &ImplDef, arity: usize) -> Vec<&TypeRef> {
    std::iter::once(&imp.target)
        .chain(imp.type_args.iter())
        .take(arity)
        .collect()
}

/// `true` when two impls are of one trait for one tuple of types.
pub fn same_tuple(a: &ImplDef, b: &ImplDef) -> bool {
    a.r#trait == b.r#trait && a.target == b.target && a.type_args == b.type_args
}

/// The problems of an impl declared in the namespace `ns`, at `path`: a number
/// of types that differs from the trait's dispatched positions and type
/// parameters (`impl_arity`), any in every dispatched position
/// (`impl_all_any`), any in a type
/// parameter (`impl_type_param`), and an impl outside the trait's namespace
/// that names no type of its own namespace in a position with only types before
/// it (`impl_orphan`, Rust's orphan rule over the tuple). An impl of
/// [`TABLE`] other than R8's own, for [`RAVEN`] in R8's namespace, is
/// `impl_sealed` alone: R8 implements the trait for every table type, so that
/// `dyn(R8::Table)` admits the values of tables alone. The checks that read the
/// trait run when `lookup` holds it.
pub fn check_impl(lookup: &dyn TypeLookup, ns: &Name, imp: &ImplDef, path: &str) -> Vec<DeclError> {
    let tuple = || {
        std::iter::once(&imp.target)
            .chain(&imp.type_args)
            .cloned()
            .collect::<Vec<_>>()
    };
    if is_table_trait(&imp.r#trait) {
        let own = ns.as_str() == "R8"
            && imp.type_args.is_empty()
            && matches!(&imp.target, TypeRef::Named { name } if name.namespace.as_str() == "R8" && name.name.as_str() == "Raven");
        if !own {
            return vec![DeclError::of_kind(
                path,
                K::ImplSealed {
                    namespace: ns.to_string(),
                    tuple: tuple(),
                },
            )];
        }
    }
    let mut out = check_impl_arity(lookup, imp, path);
    out.extend(check_required(lookup, imp, path));
    out.extend(check_signatures(lookup, imp, path));
    if imp.r#trait.namespace != *ns && !names_own_type(ns, imp) {
        out.push(DeclError::of_kind(
            path,
            K::ImplOrphan {
                r#trait: imp.r#trait.to_string(),
                namespace: ns.to_string(),
                tuple: tuple(),
            },
        ));
    }
    out
}

/// Whether `q` is [`TABLE`].
fn is_table_trait(q: &QualifiedName) -> bool {
    q.namespace.as_str() == "R8" && q.name.as_str() == "Table"
}

/// The required fields of the trait `tr` and of its supertraits, each once,
/// when `lookup` holds them.
pub fn required_fields(lookup: &dyn TypeLookup, tr: &QualifiedName) -> Vec<RequiredField> {
    fn collect(
        lookup: &dyn TypeLookup,
        tr: &QualifiedName,
        seen: &mut Vec<QualifiedName>,
        out: &mut Vec<RequiredField>,
    ) {
        if seen.contains(tr) {
            return;
        }
        seen.push(tr.clone());
        let Some(t) = lookup.trait_of(tr) else { return };
        for f in &t.required_fields {
            if !out.iter().any(|g| g.name == f.name) {
                out.push(f.clone());
            }
        }
        for s in &t.supertraits {
            collect(lookup, s, seen, out);
        }
    }
    let mut out = Vec::new();
    collect(lookup, tr, &mut Vec::new(), &mut out);
    out
}

/// The problems of an impl against the required fields of its trait and its
/// supertraits: an implementor that is not a struct
/// (`required_field_target`), a struct without a required field
/// (`required_field_missing`), and a field whose type does not fit the
/// required type (`required_field_type`, [`super::fit::fits`]).
pub fn check_required(lookup: &dyn TypeLookup, imp: &ImplDef, path: &str) -> Vec<DeclError> {
    let required = required_fields(lookup, &imp.r#trait);
    if required.is_empty() {
        return Vec::new();
    }
    let fields = match &imp.target {
        TypeRef::Named { name } => match lookup.find(name) {
            Some(crate::ir::TypeDef::Struct(s)) => Some((name, &s.fields)),
            Some(_) => None,
            // A target outside the lookup is checked where it is declared.
            None => return Vec::new(),
        },
        _ => None,
    };
    let Some((name, fields)) = fields else {
        return vec![DeclError::of_kind(
            format!("{path}/target"),
            K::RequiredFieldTarget {
                r#trait: imp.r#trait.to_string(),
                target: imp.target.clone(),
            },
        )];
    };
    let mut out = Vec::new();
    for r in &required {
        match fields.iter().find(|f| f.name == r.name) {
            None => out.push(DeclError::of_kind(
                format!("{path}/target"),
                K::RequiredFieldMissing {
                    r#trait: imp.r#trait.to_string(),
                    field: r.name.to_string(),
                    target: name.to_string(),
                },
            )),
            Some(f) if !super::fit::fits(lookup, &f.ty, &r.ty) => out.push(DeclError::of_kind(
                format!("{path}/target"),
                K::RequiredFieldType {
                    r#trait: imp.r#trait.to_string(),
                    field: r.name.to_string(),
                    target: name.to_string(),
                },
            )),
            Some(_) => {}
        }
    }
    out
}

/// The problems of an impl against its trait's method signatures, when
/// `lookup` holds the trait: a position that a dispatched parameter's type
/// does not admit (`dispatch_param_type`), and a method's return type that
/// does not fit its trait method's (`return_type_unfit`,
/// [`super::fit::fits`]), including one on a method whose trait method
/// declares none, returns `Self`, or replaces.
pub fn check_signatures(lookup: &dyn TypeLookup, imp: &ImplDef, path: &str) -> Vec<DeclError> {
    let Some(tr) = lookup.trait_of(&imp.r#trait) else {
        return Vec::new();
    };
    let mut out = Vec::new();
    let arity = tr.dispatch_arity();
    let at = positions(imp, arity);
    for m in &tr.methods {
        for (k, i) in m.dispatch_positions().into_iter().enumerate() {
            let (Some(t), Some(p)) = (m.params[i].ty(), at.get(k)) else {
                continue;
            };
            if !admits(lookup, t, p) {
                let at = if k == 0 {
                    format!("{path}/target")
                } else {
                    format!("{path}/type_args/{}", k - 1)
                };
                out.push(DeclError::of_kind(
                    at,
                    K::ImplParamType {
                        param: m.params[i].name().to_string(),
                        r#trait: imp.r#trait.to_string(),
                        method: m.name.to_string(),
                        position: (*p).clone(),
                    },
                ));
            }
        }
    }
    for (j, im) in imp.methods.iter().enumerate() {
        let Some(have) = im.return_type() else {
            continue;
        };
        let Some(m) = tr.methods.iter().find(|m| &m.name == im.name()) else {
            continue;
        };
        let unfit = match &m.return_type {
            _ if m.name.is_replacement() => Some(Unfit::Replaces),
            None => Some(Unfit::Undeclared),
            Some(ReturnType::SelfType(_)) => Some(Unfit::ReturnsSelf),
            Some(ReturnType::Type(want)) => {
                (!super::fit::fits(lookup, have, want)).then_some(Unfit::NotFitting)
            }
        };
        if let Some(why) = unfit {
            out.push(DeclError::of_kind(
                format!("{path}/methods/{j}/return_type"),
                K::ReturnTypeUnfit {
                    method: m.name.to_string(),
                    r#trait: imp.r#trait.to_string(),
                    target: imp.target.clone(),
                    why,
                },
            ));
        }
    }
    out
}

/// `true` when a dispatched parameter of type `t` admits the values of the
/// position `p`: any; under an R8 type, that type; under `subtype(S)`, `S`
/// or a struct that extends it; under `dyn(Trait)`, an implementor of the
/// trait; under `host_class()`, a host class.
fn admits(lookup: &dyn TypeLookup, t: &FieldType, p: &TypeRef) -> bool {
    match (t, p) {
        (_, TypeRef::Any) => true,
        (FieldType::Named { name }, TypeRef::Named { name: n }) => name == n,
        (FieldType::Subtype { of }, TypeRef::Named { name }) => lookup.is_subtype(name, of),
        (FieldType::Dyn { r#trait }, TypeRef::Named { name }) => {
            lookup.implements(r#trait, name).is_some()
        }
        (FieldType::HostClass { .. }, TypeRef::HostClass { .. }) => true,
        _ => false,
    }
}

/// The problems of an impl's positions against its trait, when `lookup`
/// holds the trait: `impl_arity`, `impl_all_any`, and `impl_type_param` of
/// [`check_impl`].
pub fn check_impl_arity(lookup: &dyn TypeLookup, imp: &ImplDef, path: &str) -> Vec<DeclError> {
    match lookup.trait_of(&imp.r#trait) {
        Some(tr) => check_arity(tr, imp, path),
        None => Vec::new(),
    }
}

fn check_arity(tr: &TraitDef, imp: &ImplDef, path: &str) -> Vec<DeclError> {
    let mut out = Vec::new();
    let arity = tr.dispatch_arity();
    let expected = arity - 1 + usize::from(tr.extra_type_params);
    if imp.type_args.len() != expected {
        out.push(DeclError::of_kind(
            format!("{path}/type_args"),
            K::ImplArity {
                r#trait: imp.r#trait.to_string(),
                given: imp.type_args.len(),
                arity,
                type_params: tr.extra_type_params,
            },
        ));
        return out;
    }
    if positions(imp, arity)
        .iter()
        .all(|p| matches!(p, TypeRef::Any))
    {
        out.push(DeclError::of_kind(
            path,
            K::ImplAllAny {
                r#trait: imp.r#trait.to_string(),
            },
        ));
    }
    for (k, p) in imp.type_args.iter().enumerate().skip(arity - 1) {
        if matches!(p, TypeRef::Any) {
            out.push(DeclError::of_kind(
                format!("{path}/type_args/{k}"),
                K::ImplTypeParam {
                    r#trait: imp.r#trait.to_string(),
                },
            ));
        }
    }
    out
}

/// `true` when a position of `imp` names a type of the namespace `ns`, or a
/// host class whose package is `ns`, and every position before it names a
/// type or a class.
fn names_own_type(ns: &Name, imp: &ImplDef) -> bool {
    for p in std::iter::once(&imp.target).chain(&imp.type_args) {
        match p {
            TypeRef::Named { name } if name.namespace == *ns => return true,
            TypeRef::HostClass { package, .. } if package.as_str() == ns.as_str() => {
                return true;
            }
            TypeRef::Named { .. } | TypeRef::HostClass { .. } | TypeRef::Base { .. } => {}
            TypeRef::Any => return false,
        }
    }
    false
}

/// A tuple of positions as text, `ns::A, ns::B, any`.
pub fn tuple_text<'a>(ps: impl IntoIterator<Item = &'a TypeRef>) -> String {
    ps.into_iter()
        .map(ToString::to_string)
        .collect::<Vec<_>>()
        .join(", ")
}

/// The impls of the trait `tr` in every document of `docs`, each with the
/// namespace that declares it.
pub fn impls_by_namespace<'a>(
    docs: &'a DocumentSet,
    tr: &QualifiedName,
) -> Vec<(&'a Name, &'a ImplDef)> {
    docs.documents()
        .iter()
        .flat_map(|d| {
            d.impls
                .iter()
                .filter(move |i| &i.r#trait == tr)
                .map(move |i| (&d.namespace, i))
        })
        .collect()
}

/// The impl of the same trait and tuple as `imp` that another namespace than
/// `ns` declares (`duplicate_impl`): a trait has one impl per tuple across
/// the registry.
pub fn duplicate_impls(docs: &DocumentSet, ns: &Name, imp: &ImplDef, path: &str) -> Vec<DeclError> {
    docs.documents()
        .iter()
        .filter(|d| d.namespace != *ns && d.impls.iter().any(|i| same_tuple(i, imp)))
        .map(|d| {
            DeclError::of_kind(
                path,
                K::DuplicateImpl {
                    r#trait: imp.r#trait.to_string(),
                    tuple: std::iter::once(&imp.target)
                        .chain(&imp.type_args)
                        .cloned()
                        .collect(),
                    namespace: d.namespace.to_string(),
                },
            )
        })
        .collect()
}

/// The order of two positions' types.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Order {
    Equal,
    /// The first is more specific.
    Below,
    /// The second is more specific.
    Above,
    /// Neither descends from the other.
    Apart,
}

/// Whether every object that one of the types takes the other takes: one type,
/// or two host classes that a call cannot tell apart, of one name and class
/// system, since an object states the package of an S4 class alone.
/// spec: R8/class-system#host-classes
fn one_position(a: &TypeRef, b: &TypeRef) -> bool {
    match (a, b) {
        (
            TypeRef::HostClass {
                host: hx,
                class: x,
                system: sx,
                ..
            },
            TypeRef::HostClass {
                host: hy,
                class: y,
                system: sy,
                ..
            },
        ) if *sx != ClassSystem::S4 => hx == hy && x == y && sx == sy,
        _ => a == b,
    }
}

/// `true` when two impls of one trait are for two tuples that no call tells
/// apart ([`one_position()`]), such as two S3 classes of one name with
/// different packages.
pub fn indistinct(a: &ImplDef, b: &ImplDef) -> bool {
    a.r#trait == b.r#trait
        && a.type_args.len() == b.type_args.len()
        && !same_tuple(a, b)
        && std::iter::once((&a.target, &b.target))
            .chain(a.type_args.iter().zip(&b.type_args))
            .all(|(x, y)| one_position(x, y))
}

/// The refusal of the impl `imp` at `path`, for a tuple that no call tells
/// apart from that of `other` ([`indistinct()`]).
pub fn conflict_error(imp: &ImplDef, other: &ImplDef, path: &str) -> DeclError {
    let packages = std::iter::once((&imp.target, &other.target))
        .chain(imp.type_args.iter().zip(&other.type_args))
        .find_map(|(x, y)| match (x, y) {
            (
                TypeRef::HostClass { class, package, .. },
                TypeRef::HostClass { package: held, .. },
            ) if package != held => Some((class.clone(), package.clone(), held.clone())),
            _ => None,
        });
    let (class, package, held) = packages.unwrap_or_default();
    DeclError::of_kind(
        path,
        K::ImplsConflict {
            r#trait: imp.r#trait.to_string(),
            class,
            package,
            held,
        },
    )
}

fn order(lookup: &dyn TypeLookup, a: &TypeRef, b: &TypeRef) -> Order {
    use TypeRef::{Any, Base, HostClass, Named};
    match (a, b) {
        (Any, Any) => Order::Equal,
        (Any, _) => Order::Above,
        (_, Any) => Order::Below,
        // A base kind of one element type is more specific than its shape of
        // any element.
        (
            Base {
                shape: sa,
                element: ea,
            },
            Base {
                shape: sb,
                element: eb,
            },
        ) if sa == sb => match (ea, eb) {
            (Some(x), Some(y)) if x == y => Order::Equal,
            (Some(_), Some(_)) => Order::Apart,
            (Some(_), None) => Order::Below,
            (None, Some(_)) => Order::Above,
            (None, None) => Order::Equal,
        },
        (Named { name: x }, Named { name: y }) => {
            if x == y {
                Order::Equal
            } else if lookup.is_subtype(x, y) {
                Order::Below
            } else if lookup.is_subtype(y, x) {
                Order::Above
            } else {
                Order::Apart
            }
        }
        _ if one_position(a, b) => Order::Equal,
        // Every object of an S4 class has the S3 class of its name.
        (
            HostClass {
                host: hx,
                class: x,
                system: sx,
                ..
            },
            HostClass {
                host: hy,
                class: y,
                system: sy,
                ..
            },
        ) if hx == hy && x == y => match (sx, sy) {
            (ClassSystem::S4, ClassSystem::S3) => Order::Below,
            (ClassSystem::S3, ClassSystem::S4) => Order::Above,
            _ => Order::Apart,
        },
        _ => Order::Apart,
    }
}

/// Two impls of a trait that are each more specific in some position, with
/// no impl declared at their meet, the tuple whose impl disambiguates them, or
/// that no call can tell apart ([`indistinct()`]), which have no meet.
#[derive(Debug, Clone, PartialEq)]
pub struct Ambiguity {
    /// The position of the first impl in the list given; of two that no call
    /// can tell apart, the later one.
    pub first: usize,
    /// The position of the second impl.
    pub second: usize,
    /// The positionwise more specific tuple; `None` for two impls that no call
    /// can tell apart.
    pub meet: Option<Vec<TypeRef>>,
}

/// The ambiguous pairs among `impls`, the impls of one trait of `arity`
/// dispatched positions, for the pairs that `pair` admits by their indices.
/// Complete and exact for R8 types under single inheritance: a call is
/// ambiguous if and only if a pair reported here applies to it.
pub fn ambiguities(
    lookup: &dyn TypeLookup,
    impls: &[&ImplDef],
    arity: usize,
    pair: &dyn Fn(usize, usize) -> bool,
) -> Vec<Ambiguity> {
    let tuples: Vec<Vec<&TypeRef>> = impls.iter().map(|i| positions(i, arity)).collect();
    let mut out = Vec::new();
    for i in 0..impls.len() {
        for j in (i + 1)..impls.len() {
            if !pair(i, j) || tuples[i].len() != arity || tuples[j].len() != arity {
                continue;
            }
            if indistinct(impls[i], impls[j]) {
                out.push(Ambiguity {
                    first: j,
                    second: i,
                    meet: None,
                });
                continue;
            }
            let mut below = false;
            let mut above = false;
            let mut meet = Vec::with_capacity(arity);
            let mut apart = false;
            for (a, b) in tuples[i].iter().zip(&tuples[j]) {
                match order(lookup, a, b) {
                    Order::Equal => meet.push((*a).clone()),
                    Order::Below => {
                        below = true;
                        meet.push((*a).clone());
                    }
                    Order::Above => {
                        above = true;
                        meet.push((*b).clone());
                    }
                    Order::Apart => apart = true,
                }
            }
            if apart || !(below && above) {
                continue;
            }
            let declared = tuples
                .iter()
                .any(|t| t.iter().zip(&meet).all(|(x, y)| one_position(x, y)));
            if !declared {
                out.push(Ambiguity {
                    first: i,
                    second: j,
                    meet: Some(meet),
                });
            }
        }
    }
    out
}

/// A class of a host, without a package, whose objects a field type of R8
/// states. A dispatched position, a field, a parameter, and a return type name
/// its objects by that field type: `host_class()` of it is refused at a
/// dispatched position (`dispatched_position_field_type`) and in the check of
/// the IR (`host_class_field_type`, `ir/check.rs`).
///
/// spec: R8/class-system#host-classes
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FieldTypeClass {
    /// The host, `"r"`.
    pub host: &'static str,
    /// The class, as the host names it.
    pub class: &'static str,
    /// The field type that admits the class's objects, in the host's syntax,
    /// written in a field, a parameter, or a return type.
    pub field_type: &'static str,
    /// The field types that name the class's objects at a dispatched
    /// position, in the host's syntax.
    pub position: &'static str,
}

/// R's classes whose objects a field type states, the one table that
/// [`field_type_class()`] reads: the implicit classes of a vector, a matrix,
/// and an array, and the S3 classes `factor`, `Date`, `POSIXct`, and
/// `r8_civil_datetime`, whose positions [`base_position()`] gives.
pub const FIELD_TYPE_CLASSES: &[FieldTypeClass] = &[
    r_class(
        "logical",
        "type_vec(type_logical())",
        "type_vec(type_logical())",
    ),
    r_class(
        "integer",
        "type_vec(type_integer())",
        "type_vec(type_integer())",
    ),
    r_class(
        "double",
        "type_vec(type_double())",
        "type_vec(type_double())",
    ),
    r_class(
        "numeric",
        "type_vec(type_double())",
        "type_vec(type_integer()) and type_vec(type_double()), one method each",
    ),
    r_class(
        "character",
        "type_vec(type_character())",
        "type_vec(type_character())",
    ),
    r_class("raw", "type_vec(type_raw())", "type_vec(type_raw())"),
    r_class(
        "matrix",
        "type_matrix()",
        "type_matrix(), or type_matrix(type = type_double()) for one element type",
    ),
    r_class(
        "array",
        "type_array()",
        "type_array(), or type_array(type = type_double()) for one element type",
    ),
    r_class(
        "factor",
        "type_vec(type_factor_open())",
        "type_vec(type_factor_open())",
    ),
    r_class("Date", "type_vec(type_date())", "type_vec(type_date())"),
    r_class(
        "POSIXct",
        "type_vec(type_posixct_open())",
        "type_vec(type_posixct_open())",
    ),
    r_class(
        "r8_civil_datetime",
        "type_vec(type_civil_datetime())",
        "type_vec(type_civil_datetime())",
    ),
];

const fn r_class(
    class: &'static str,
    field_type: &'static str,
    position: &'static str,
) -> FieldTypeClass {
    FieldTypeClass {
        host: "r",
        class,
        field_type,
        position,
    }
}

/// The entry of [`FIELD_TYPE_CLASSES`] of the class `class` of the host
/// `host` without a package, or `None` for a class that no field type states.
pub fn field_type_class(host: &str, class: &str) -> Option<&'static FieldTypeClass> {
    FIELD_TYPE_CLASSES
        .iter()
        .find(|c| c.host == host && c.class == class)
}

/// Why a field type names no dispatched position on an R object.
#[derive(Debug, Clone, PartialEq)]
pub enum NoPosition {
    /// A scalar type of a kind that a position names, refused at declaration:
    /// R holds one value as a vector of one, and dispatch reads the kind, not
    /// the length or the contents. The field type held is the `type_vec()`
    /// form that names the position, `type_vec(type_double())` for
    /// `type_double()`.
    Scalar(FieldType),
    /// A field type with constraints, or of no kind that a position names.
    Other,
}

/// The dispatched position that the field type `ft` names on an R object.
///
/// A kind of a vector is written `type_vec()` of its element, without
/// constraints: of a logical, an integer, a double, a string, or a raw byte,
/// it names the base kind (`vector of double`); of `type_factor_open()`,
/// `type_date()`, `type_civil_datetime()`, or `type_posixct_open()`, it names
/// the S3 class `factor`, `Date`, `r8_civil_datetime`, or `POSIXct`, whose
/// objects that field type states. A matrix or an array of a base element
/// names its shape and element. A scalar type of these kinds is refused as
/// [`NoPosition::Scalar`], with its `type_vec()` form; a factor of stated
/// levels, a date-time of a stated or unset zone, `type_posixct_open()` with
/// `round_to_microsecond`, `type_factor_open()` with `ordered` or `na`, and a
/// type with constraints are [`NoPosition::Other`]: a position is a class
/// alone, which states no rounding and no order of levels. The key and the
/// cache of a call's dispatch read the position alone.
///
/// spec: R8/class-system#host-classes
pub fn base_position(ft: &FieldType) -> Result<TypeRef, NoPosition> {
    use super::types::{CharacterType, DoubleType, IntegerType};
    use crate::ir::{BaseElement, BaseShape};
    fn element(ft: &FieldType) -> Option<BaseElement> {
        match ft {
            FieldType::Logical => Some(BaseElement::Logical),
            FieldType::Integer(t) if *t == IntegerType::default() => Some(BaseElement::Integer),
            FieldType::Double(t) if *t == DoubleType::default() => Some(BaseElement::Double),
            FieldType::Character(t) if *t == CharacterType::default() => {
                Some(BaseElement::Character)
            }
            FieldType::Raw => Some(BaseElement::Raw),
            _ => None,
        }
    }
    // The S3 class of R whose objects the field type states, an entry of
    // `FIELD_TYPE_CLASSES`.
    fn class(ft: &FieldType) -> Option<&'static str> {
        let class = match ft {
            FieldType::FactorOpen {
                ordered: false,
                missing: false,
            } => "factor",
            FieldType::Date => "Date",
            FieldType::CivilDatetime => "r8_civil_datetime",
            FieldType::PosixctOpen {
                round_to_microsecond: false,
            } => "POSIXct",
            _ => return None,
        };
        field_type_class("r", class).map(|c| c.class)
    }
    let base = |shape: BaseShape, e: Option<BaseElement>| {
        e.map(|e| TypeRef::Base {
            shape,
            element: Some(e),
        })
        .ok_or(NoPosition::Other)
    };
    match ft {
        FieldType::Vec {
            element: e,
            min_length: None,
            max_length: None,
            unique: false,
        } => match class(e) {
            Some(c) => Ok(TypeRef::HostClass {
                host: "r".to_string(),
                package: String::new(),
                class: c.to_string(),
                system: ClassSystem::S3,
            }),
            None => base(BaseShape::Vector, element(e)),
        },
        FieldType::Matrix {
            element: e,
            nrow: None,
            ncol: None,
        } => base(BaseShape::Matrix, element(e)),
        FieldType::Array {
            element: e,
            dim: None,
        } => base(BaseShape::Array, element(e)),
        scalar if element(scalar).is_some() || class(scalar).is_some() => {
            Err(NoPosition::Scalar(FieldType::Vec {
                element: Box::new(scalar.clone()),
                min_length: None,
                max_length: None,
                unique: false,
            }))
        }
        _ => Err(NoPosition::Other),
    }
}

/// The keys of the base positions that an object of the storage `storage`,
/// as the host's implicit class names it, with a `dim` of `dims` elements,
/// matches, most specific first: the shape of its element type, the shape of
/// any element, and, without `dim`, its implicit class, as
/// [`TypeRef`]'s `to_string()` and a host class's key (`"\"list\""`) write them.
pub fn base_keys(storage: &str, dims: usize) -> Vec<String> {
    use crate::ir::{BaseElement, BaseShape};
    let shape = BaseShape::of_dims(dims);
    let mut out = Vec::new();
    if let Some(e) = BaseElement::from_name(storage) {
        out.push(
            TypeRef::Base {
                shape,
                element: Some(e),
            }
            .to_string(),
        );
    }
    if shape != BaseShape::Vector {
        out.push(
            TypeRef::Base {
                shape,
                element: None,
            }
            .to_string(),
        );
    } else {
        out.push(format!("\"{storage}\""));
    }
    out
}

/// A class of an object of a host.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ObjectClass {
    /// The class's name.
    pub name: String,
    /// The package that defines the class, where the object states it, as an
    /// S4 object of R does for its class and each class that it extends;
    /// empty for another object.
    pub package: String,
}

impl From<String> for ObjectClass {
    fn from(name: String) -> ObjectClass {
        ObjectClass {
            name,
            package: String::new(),
        }
    }
}

/// The type of a call's argument in one dispatched position.
#[derive(Debug, Clone, PartialEq)]
pub enum Arg {
    /// A value of an R8 type.
    Type(QualifiedName),
    /// An object of a class of a host.
    Classes {
        /// The host, as [`TypeRef::HostClass`] names it, such as `"r"`.
        host: String,
        /// The object's classes, the most specific first: R's class vector,
        /// or the method resolution order of a Python class.
        classes: Vec<ObjectClass>,
    },
    /// An object of the host without a class: the name of its storage, as
    /// the host's implicit class names it (`double`, `list`, `function`), and
    /// the number of elements of its `dim`.
    Base {
        /// The host, whose implicit classes the object has.
        host: String,
        /// The storage's name.
        storage: String,
        /// The number of elements of the object's `dim`; 0 without one.
        dims: usize,
    },
    /// A value that no position names but any, such as `NULL`.
    Other,
    /// An object with the class of an R8 value that is no R8 value, which a
    /// call refuses.
    Altered,
    /// A value made under another declaration of its type than the
    /// registered one, which a call refuses.
    OtherDeclaration(QualifiedName),
}

/// The impl that dispatch selects for a call.
#[derive(Debug, Clone, PartialEq)]
pub enum Selection {
    /// The impl at this index of the list given, which provides every method
    /// of the trait.
    Impl(usize),
    /// No impl applies. A call without a running impl has no method
    /// (`method_missing`): a trait's default implementation serves the types
    /// that implement the trait, as a provided method of a Rust trait does.
    /// After a running impl, the trait's default implementation is next.
    None,
    /// Two applicable impls, each more specific in some position.
    Ambiguous(usize, usize),
    /// An argument's type is stale.
    Stale(QualifiedName),
}

/// The open table of no declared column, which every table is.
pub const RAVEN: &str = "R8::Raven";

/// The trait of R8 that every table type implements, through its impl for
/// [`RAVEN`], and no other type: an R8 table.
pub const TABLE: &str = "R8::Table";

/// The chain of an argument in one position: the R8 type and its
/// ancestors, or a host object's class vector. A type position matches an
/// R8 chain only and a host-class position a host chain only, so an object
/// whose class vector names an R8 type is not a value of that type.
enum Chain {
    Type(Vec<QualifiedName>),
    /// An object's host and its classes.
    Host(String, Vec<ObjectClass>),
    /// An object of a base kind: its host, its storage, and its shape.
    Base(String, String, BaseShape),
    None,
}

/// The chain of an argument: an R8 value's type, its ancestors, and, for a
/// table, `R8::Raven`; an object's class vector; or an object's base kind.
fn chain(lookup: &dyn TypeLookup, a: &Arg) -> Chain {
    match a {
        Arg::Type(t) => {
            // Every table is a raven, the open table of no declared column:
            // an impl for `R8::Raven` applies to a value of any table type,
            // after one for the value's own type.
            let raven = QualifiedName::parse(RAVEN).expect("a qualified name");
            let table = matches!(lookup.find(t), Some(crate::ir::TypeDef::Table(_)));
            Chain::Type(
                std::iter::once(t.clone())
                    .chain(lookup.ancestors(t))
                    .chain((table && *t != raven).then_some(raven))
                    .collect(),
            )
        }
        Arg::Classes { host, classes } => Chain::Host(host.clone(), classes.clone()),
        Arg::Base {
            host,
            storage,
            dims,
        } => Chain::Base(host.clone(), storage.clone(), BaseShape::of_dims(*dims)),
        Arg::Other | Arg::Altered | Arg::OtherDeclaration(_) => Chain::None,
    }
}

/// For each of `impls`, of a trait of `arity` dispatched positions, the
/// positions that apply to the arguments `args`, each `true` where its type
/// matches the argument's.
pub fn applying(
    lookup: &dyn TypeLookup,
    impls: &[&ImplDef],
    arity: usize,
    args: &[Arg],
) -> Vec<Vec<bool>> {
    let chains: Vec<Chain> = args.iter().map(|a| chain(lookup, a)).collect();
    impls
        .iter()
        .map(|imp| {
            positions(imp, arity)
                .iter()
                .zip(&chains)
                .map(|(p, c)| rank(p, c).is_some())
                .collect()
        })
        .collect()
}

/// An argument's kind in words: an R8 value's type, an object's first class,
/// an object's base kind (`vector of double`, `function`), or `another object`.
pub fn arg_text(a: &Arg) -> String {
    match a {
        Arg::Type(t) | Arg::OtherDeclaration(t) => t.to_string(),
        Arg::Classes { classes, .. } => {
            classes.first().map_or_else(String::new, |c| c.name.clone())
        }
        Arg::Base { storage, dims, .. } => base_keys(storage, *dims)
            .into_iter()
            .next()
            .unwrap_or_default()
            .replace('"', ""),
        Arg::Other | Arg::Altered => "another object".to_string(),
    }
}

/// The rank of an impl's position for an argument, lower where it is more
/// specific: its index in the argument's chain, or the top for any; `None`
/// when the position does not apply. An S4 class applies to an object that
/// states its package, and ranks before the S3 class of its name, which
/// applies to every object of the name.
fn rank(p: &TypeRef, chain: &Chain) -> Option<usize> {
    match (p, chain) {
        (TypeRef::Any, _) => Some(usize::MAX),
        (TypeRef::Named { name }, Chain::Type(c)) => c.iter().position(|x| x == name),
        (
            TypeRef::HostClass {
                host,
                package,
                class,
                system,
            },
            Chain::Host(h, c),
        ) if host == h => {
            let s4 = *system == ClassSystem::S4;
            c.iter()
                .position(|x| x.name == *class && (!s4 || x.package == *package))
                .map(|i| 2 * i + usize::from(!s4))
        }
        // An implicit class names one base kind without `dim`, such as
        // `list` or `function`.
        (
            TypeRef::HostClass {
                host,
                class,
                system: ClassSystem::Implicit,
                ..
            },
            Chain::Base(h, storage, BaseShape::Vector),
        ) if host == h => (class == storage).then_some(0),
        // A base kind is a field type's, which every host has.
        (TypeRef::Base { shape, element }, Chain::Base(_, storage, s)) if shape == s => {
            match element {
                Some(e) => (e.name() == storage).then_some(0),
                None => Some(1),
            }
        }
        _ => None,
    }
}

/// Selects the impl for a call of a trait of `arity` dispatched positions, whose
/// arguments are `args`, among `impls`: the most specific applicable impl.
/// With `above`, the impl at that index is the running one, and the result
/// is the most specific applicable impl that is less specific than it, for
/// `r8next_impl()`.
pub fn select(
    lookup: &dyn TypeLookup,
    impls: &[&ImplDef],
    arity: usize,
    args: &[Arg],
    above: Option<usize>,
) -> Selection {
    for a in args {
        if let Arg::Type(t) = a
            && lookup.is_stale(t)
        {
            return Selection::Stale(t.clone());
        }
    }
    let tuples: Vec<Vec<&TypeRef>> = impls.iter().map(|i| positions(i, arity)).collect();
    most_specific(&ranks(lookup, &tuples, args), above)
}

/// For each of `tuples`, the types of an impl's positions, the rank of each
/// for its argument of `args`, lower where it is more specific; `None` for a
/// tuple that does not apply to the arguments.
pub(crate) fn ranks(
    lookup: &dyn TypeLookup,
    tuples: &[Vec<&TypeRef>],
    args: &[Arg],
) -> Vec<Option<Vec<usize>>> {
    let chains: Vec<Chain> = args.iter().map(|a| chain(lookup, a)).collect();
    tuples
        .iter()
        .map(|ps| {
            if ps.len() != chains.len() {
                return None;
            }
            ps.iter().zip(&chains).map(|(p, c)| rank(p, c)).collect()
        })
        .collect()
}

/// The impl whose ranks ([`ranks`]) are the lowest in every position, among
/// those that apply and, with `above`, that are less specific than the impl
/// at that index, which applies.
pub(crate) fn most_specific(ranks: &[Option<Vec<usize>>], above: Option<usize>) -> Selection {
    let at_most = |a: &[usize], b: &[usize]| a.iter().zip(b).all(|(x, y)| x <= y);
    let floor = above.and_then(|k| ranks[k].clone());
    let candidates: Vec<usize> = (0..ranks.len())
        .filter(|&k| match (&ranks[k], &floor) {
            (None, _) => false,
            (Some(_), None) => true,
            (Some(r), Some(f)) => Some(k) != above && at_most(f, r) && r != f,
        })
        .collect();
    let minimal: Vec<usize> = candidates
        .iter()
        .copied()
        .filter(|&k| {
            let rk = ranks[k].as_ref().expect("a candidate applies");
            !candidates.iter().any(|&o| {
                let ro = ranks[o].as_ref().expect("a candidate applies");
                o != k && at_most(ro, rk) && ro != rk
            })
        })
        .collect();
    match minimal.as_slice() {
        [] => Selection::None,
        [k] => Selection::Impl(*k),
        [a, b, ..] => Selection::Ambiguous(*a, *b),
    }
}

/// `(a, b, args) -> types`: the types whose impl resolves a call with `args`
/// that the impls `a` and `b` of a trait of `arity` dispatched positions both
/// serve ([`Selection::Ambiguous`]); `None` where no impl resolves it, as for
/// two classes of one name that the call cannot tell apart.
pub fn ambiguous_meet(
    lookup: &dyn TypeLookup,
    a: &ImplDef,
    b: &ImplDef,
    arity: usize,
    args: &[Arg],
) -> Option<Vec<TypeRef>> {
    let tuples = [positions(a, arity), positions(b, arity)];
    match ranks(lookup, &tuples, args).as_slice() {
        [Some(ra), Some(rb)] => meet(&tuples[0], ra, &tuples[1], rb),
        _ => None,
    }
}

/// The tuple of the more specific position of each of the tuples `a` and `b`,
/// of the ranks `ra` and `rb` for a call, whose impl resolves the call's
/// ambiguity; `None` where the call ranks the two equally in every position,
/// as it does two classes of one name in two packages.
pub(crate) fn meet(
    a: &[&TypeRef],
    ra: &[usize],
    b: &[&TypeRef],
    rb: &[usize],
) -> Option<Vec<TypeRef>> {
    (ra != rb).then(|| {
        a.iter()
            .zip(b)
            .zip(ra.iter().zip(rb))
            .map(|((&x, &y), (rx, ry))| if ry < rx { y } else { x }.clone())
            .collect()
    })
}
