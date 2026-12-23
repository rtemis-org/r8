//! Support for `#[derive(R8)]`: Rust types as R8 types.
//!
//! [`FieldValue`] gives a Rust type its R8 field type and its typed form, a
//! [`Literal`] of its field type (`to_literal`, `from_literal`). It is
//! implemented for `bool`; `i8`, `i16`, `i32`, `u8`, and `u16` (integer);
//! `u32`, `f32`, `f64`, `i64`, and `u64` (double); `String`; `Vec<T>`;
//! `Option<T>`; `HashMap<String, T>` and `BTreeMap<String, T>`;
//! [`SemiStructured`](crate::semi_structured::SemiStructured)
//! (`type_semi_structured()`); and [`Bytes`] (`type_raw()`).
//! `usize` has no implementation, so a field of that type does not compile.
//! The derive implements [`FieldValue`] and [`R8`] for a struct or an enum.
//!
//! A derived type validates through the same checks as a type declared in R:
//! [`R8::to_document`] validates the value's literal, rules included, and
//! writes a document; [`R8::from_document`] reads and validates a document,
//! then builds the value from its literal. A struct extends another by embedding it
//! ([`Extensible`], [`Subtype`]). A field of any struct that extends another
//! is a [`SubtypeOf`], and one of any implementor of a trait an
//! [`ImplementorOf`].

use std::collections::{BTreeMap, HashMap};

use crate::compiled::Snapshot;
use crate::identity::{Digest, declaration_hash};
use crate::ir::{FieldType, InheritedChange, Literal, LiteralError, StructDef, TypeDef};
use crate::name::{Name, QualifiedName};
use crate::rules::{DocumentSet, TypeLookup};
use crate::validate::ValueError;

#[doc(hidden)]
pub use crate::open::implementor_type;
pub use crate::open::{ImplementorOf, SubtypeOf, TraitObject};

/// A Rust type with an R8 field type and a typed form.
pub trait FieldValue: Sized {
    /// The R8 field type of the Rust type.
    fn field_type() -> FieldType;
    /// The value as a literal of [`field_type`](FieldValue::field_type); an `Err`
    /// for a value outside R8's domain, such as `i32::MIN`, which R reads as
    /// `NA`.
    fn to_literal(&self) -> Result<Literal, String>;
    /// The value of a literal of [`field_type`](FieldValue::field_type) that
    /// validation accepted. The value takes the literal's parts, so that a
    /// text moves into a `String` without a copy.
    fn from_literal(l: Literal) -> Result<Self, String>;
    /// Adds the declarations of the named types this type reaches.
    fn register(_set: &mut DocumentSet) {}
}

/// A struct or enum declared in Rust with `#[derive(R8)]`.
pub trait R8: FieldValue {
    /// The qualified name, `namespace::Type`.
    const NAME: &'static str;

    /// The type's declaration.
    fn type_def() -> TypeDef;

    /// The qualified name, parsed.
    fn qualified_name() -> QualifiedName {
        QualifiedName::parse(Self::NAME).expect("the derive checks the name")
    }

    /// The declarations of the type and every named type it reaches.
    fn declarations() -> DocumentSet {
        let mut set = DocumentSet::default();
        <Self as FieldValue>::register(&mut set);
        set
    }

    /// Validates the value and writes it as a document.
    fn to_document(&self) -> Result<String, Vec<ValueError>> {
        write(self, &Self::declarations())
    }

    /// Reads and validates a document, then decodes it.
    fn from_document(text: &str) -> Result<Self, Vec<ValueError>> {
        read(text, &Self::declarations())
    }

    /// [`to_document`](R8::to_document) with the declarations of `types`, for
    /// a value that holds values of types that the type does not reach
    /// ([`SubtypeOf`], [`ImplementorOf`]). `types` holds the type and each
    /// named type it reaches as [`declarations`](R8::declarations) does.
    fn to_document_in(&self, types: &dyn TypeLookup) -> Result<String, Vec<ValueError>> {
        same_declarations::<Self>(types)?;
        write(self, types)
    }

    /// [`from_document`](R8::from_document) with the declarations of `types`,
    /// as for [`to_document_in`](R8::to_document_in).
    fn from_document_in(text: &str, types: &dyn TypeLookup) -> Result<Self, Vec<ValueError>> {
        same_declarations::<Self>(types)?;
        read(text, types)
    }

    /// The declarations of `types`, checked once against the type's own as
    /// [`to_document_in`](R8::to_document_in) checks them on each call, for
    /// writing and reading many documents: the check compares a declaration
    /// hash per type, which costs more than a small document's write. Each
    /// type's rules are compiled once, with the type ([`Snapshot`]).
    fn check_in(types: &Snapshot) -> Result<Checked<'_, Self>, Vec<ValueError>>
    where
        Self: Sized,
    {
        same_declarations::<Self>(types)?;
        Ok(Checked {
            types,
            hashes: std::cell::RefCell::new(HashMap::new()),
            of: std::marker::PhantomData,
        })
    }
}

/// Declarations that hold a type `T` and each named type it reaches as `T`
/// declares them ([`R8::check_in`]); the borrow keeps them unchanged while
/// the handle lives, so it keeps their declaration hashes, and the snapshot
/// its compiled types, between documents.
pub struct Checked<'a, T> {
    types: &'a Snapshot,
    hashes: std::cell::RefCell<HashMap<QualifiedName, Digest>>,
    of: std::marker::PhantomData<fn() -> T>,
}

impl<T: R8> Checked<'_, T> {
    /// The declaration hash of `q` in the declarations, computed once.
    fn hash(&self, q: &QualifiedName) -> Digest {
        if let Some(h) = self.hashes.borrow().get(q) {
            return *h;
        }
        let h = crate::identity::value_declaration_hash(q, self.types);
        self.hashes.borrow_mut().insert(q.clone(), h);
        h
    }

    /// [`R8::to_document_in`] without the check of the declarations.
    pub fn to_document(&self, value: &T) -> Result<String, Vec<ValueError>> {
        let hash = |q: &QualifiedName| self.hash(q);
        write_typed(value, self.types, &hash)
    }

    /// [`R8::from_document_in`] without the check of the declarations.
    pub fn from_document(&self, text: &str) -> Result<T, Vec<ValueError>> {
        let hash = |q: &QualifiedName| self.hash(q);
        read_typed(text, self.types, &hash)
    }
}

/// `(value, types) -> document`: the value's literal, validated under the
/// declarations `types`, then written as a document.
/// spec: R8/class-system#types-declared-in-rust
fn write<T: R8>(value: &T, types: &dyn TypeLookup) -> Result<String, Vec<ValueError>> {
    let hash = |q: &QualifiedName| crate::identity::value_declaration_hash(q, types);
    write_typed(value, types, &hash)
}

/// `(document, types) -> value`: the document read and validated into a
/// tree under the declarations `types`, with each absent field that has a
/// default given its default, then the literal of the tree and its value.
/// spec: R8/class-system#types-declared-in-rust
fn read<T: R8>(text: &str, types: &dyn TypeLookup) -> Result<T, Vec<ValueError>> {
    let hash = |q: &QualifiedName| crate::identity::value_declaration_hash(q, types);
    read_typed(text, types, &hash)
}

/// The literal of `value`, validated against `T`'s declaration in `types`,
/// written as a document whose `$declarations` holds the hashes of `hash`.
fn write_typed<T: R8>(
    value: &T,
    types: &dyn TypeLookup,
    hash: crate::canonical::HashOf<'_>,
) -> Result<String, Vec<ValueError>> {
    use crate::ir::LiteralRef;
    let l = value.to_literal().map_err(|e| vec![encode_error(e)])?;
    let name = T::qualified_name();
    let errors = crate::validate::validate_access(
        LiteralRef::new(&l),
        &name,
        types,
        &mut crate::validate::RuleCache::new(),
    );
    if !errors.is_empty() {
        return Err(errors);
    }
    Ok(crate::canonical::document_with(
        LiteralRef::new(&l),
        &name,
        types,
        false,
        hash,
    ))
}

/// The value of `T` that the document `text` holds, read under `types` with
/// the declaration hashes of `hash`; the literal of the read tree converts
/// inside [`crate::open::reading`], so that a holder keeps the declarations
/// it is read under.
fn read_typed<T: R8>(
    text: &str,
    types: &dyn TypeLookup,
    hash: crate::canonical::HashOf<'_>,
) -> Result<T, Vec<ValueError>> {
    let name = T::qualified_name();
    let options = crate::canonical::ReadOptions {
        any_declaration: false,
        hash,
    };
    let tree = crate::canonical::read_tree_with(
        text,
        &name,
        types,
        &mut crate::validate::RuleCache::new(),
        options,
    )?;
    let l =
        Literal::from_derived_document(&tree, &name, types).map_err(|e| vec![read_error(&e)])?;
    // The tree is dropped before the value is made, so that the read holds
    // two forms of the value at once, the literal and the value.
    drop(tree);
    crate::open::reading(types, || T::from_literal(l)).map_err(|e| vec![encode_error(e)])
}

/// Checks that `types` declares `T` and the named types it reaches as `T`
/// does: `T` decodes a value by its own declaration.
fn same_declarations<T: R8>(types: &dyn TypeLookup) -> Result<(), Vec<ValueError>> {
    let own = T::declarations();
    let mut errors = Vec::new();
    for d in own.documents() {
        for t in &d.types {
            let q = QualifiedName {
                namespace: d.namespace.clone(),
                name: t.name().clone(),
            };
            let (code, message) = if types.find(&q).is_none() {
                (
                    "unknown_type",
                    format!("the declarations do not hold `{q}`"),
                )
            } else if declaration_hash(&q, types) != declaration_hash(&q, &own) {
                (
                    "declaration_changed",
                    format!("the declarations declare `{q}` in another way than its Rust type"),
                )
            } else {
                continue;
            };
            errors.push(ValueError {
                code,
                message,
                ..Default::default()
            });
        }
    }
    if errors.is_empty() {
        Ok(())
    } else {
        Err(errors)
    }
}

/// A subtype of the struct `P`: `P` itself, or a struct that extends a
/// subtype of `P`.
///
/// The derive implements it for a struct of `#[r8(extensible)]`, as a
/// subtype of itself, and for a struct with a field of `#[r8(extends)]`, as
/// a subtype of each type that the field's type is a subtype of, whichever
/// crates declare them. The interface trait `PLike` of an extensible struct
/// `P` is implemented for every `Subtype<P>`.
#[diagnostic::on_unimplemented(
    message = "`{Self}` is not a subtype of `{P}`",
    note = "a struct extends another with a field of `#[r8(extends)]`, whose type is declared with `#[r8(extensible)]`"
)]
pub trait Subtype<P> {
    /// The value of `P` that the value holds: the value itself, or its
    /// embedded ancestor.
    fn upcast(&self) -> &P;

    /// The value that holds `value` in place of its value of `P`: `value`
    /// itself, or a value with another embedded ancestor, whose other fields
    /// are clones of this one's.
    fn with_upcast(&self, value: P) -> Self
    where
        Self: Sized;
}

/// A struct that other structs extend, declared with `#[r8(extensible)]`.
/// Its `Clone` gives the parent value of a child's value.
///
/// A child embeds its parent as its first field, marked `#[r8(extends)]`.
/// The derive writes the interface trait of an extensible struct, named with
/// `Like` after the struct: an accessor per field, the struct's value, and
/// the child with another value of the struct.
///
#[cfg_attr(
    feature = "macros",
    doc = r##"
```
use rtemis_r8::R8;
use rtemis_r8::derive::{R8 as _, Subtype};

/// A numeric range.
#[derive(R8, Clone)]
#[r8(namespace = "demo", version = 1, extensible)]
pub struct Range {
    pub lo: f64,
    pub hi: f64,
}

/// A labeled range, whose `lo` is 0 by default.
#[derive(R8, Clone)]
#[r8(namespace = "demo", version = 1)]
pub struct Window {
    #[r8(extends, inherited(lo(default = 0.0)))]
    pub base: Range,
    pub label: String,
}

// A function for `Range` and every struct that extends it.
fn width(x: &impl RangeLike) -> f64 {
    x.hi() - x.lo()
}

let w = Window::from_document(
    r#"{"$type": "demo::Window", "$types": {"demo::Window": 1}, "hi": 4, "label": "w"}"#,
)
.unwrap();
assert_eq!(width(&w), 4.0);
let range: &Range = w.upcast();
assert_eq!(range.hi, w.to_range().hi);

// A function that keeps the type of its argument.
fn shift<T: RangeLike>(x: &T, by: f64) -> T {
    x.with_range(Range { lo: x.lo() + by, hi: x.hi() + by })
}

let w = shift(&w, 1.0);
assert_eq!((w.lo(), w.hi(), w.label.as_str()), (&1.0, &5.0, "w"));
```
"##
)]
#[diagnostic::on_unimplemented(
    message = "`{Self}` is not extensible",
    label = "a struct that others extend is required here",
    note = "a struct that others extend is declared with `#[r8(extensible)]`"
)]
pub trait Extensible: R8 + Clone + Subtype<Self> + StructMembers {
    /// The interface trait of the struct as a trait object, `dyn RangeLike`
    /// for `Range`, whose accessors type the default of an inherited field
    /// ([`inherited_default`]).
    #[doc(hidden)]
    type Interface: ?Sized;
}

/// The members of the literal of a struct of `#[derive(R8)]`, which the
/// derive implements for each struct: an extended struct reads and writes
/// its base's members through it, and a newtype variant its struct's.
/// spec: R8/class-system#types-declared-in-rust
#[doc(hidden)]
#[diagnostic::on_unimplemented(
    message = "`{Self}` is not a struct of `#[derive(R8)]`",
    label = "a newtype variant wraps a struct of `#[derive(R8)]`"
)]
pub trait StructMembers: Sized {
    /// The members of the value's record, each field's literal, in declared
    /// order; a struct that extends another starts from its base's members.
    /// A refusal withholds the value of a sensitive field: one that the
    /// struct marks, or one that `sensitive` names, which a struct that
    /// extends it marks in `inherited(...)`.
    fn members_to_literal(&self, sensitive: &[&str]) -> Result<Vec<(Box<str>, Literal)>, String>;
    /// The value of the members `m`, which validation accepted, read in
    /// declared order; a member that the struct does not declare, such as a
    /// member of a struct that extends it, is skipped and stays in `m`. Each
    /// member read is taken from `m` (`member()`). A refusal withholds the
    /// value of a sensitive field, as in `members_to_literal()`.
    fn from_members(m: &mut [(Box<str>, Literal)], sensitive: &[&str]) -> Result<Self, String>;
}

/// The literal of the member `name` of `m`, searched from `*cursor` on, past
/// which the search moves: the derive reads a struct's fields in declared
/// order, so each search starts where the last ended. The literal is taken,
/// and `Literal::Null` left in its place, since each field is read once.
/// `Literal::Null` where no member after the cursor is `name`.
#[doc(hidden)]
pub fn member(m: &mut [(Box<str>, Literal)], cursor: &mut usize, name: &str) -> Literal {
    for (i, (k, x)) in m.iter_mut().enumerate().skip(*cursor) {
        if &**k == name {
            *cursor = i + 1;
            return std::mem::replace(x, Literal::Null);
        }
    }
    Literal::Null
}

/// Declarations that the derive refuses when the crate compiles.
///
/// A rule text that r8's parser refuses, such as a parenthesis left open
/// (`rule_syntax`):
///
/// ```compile_fail
/// use rtemis_r8::R8;
/// #[derive(R8)]
/// #[r8(namespace = "demo", version = 1, rule(id = "SET", invariant = "!is_null(lo"))]
/// struct Range { lo: Option<f64> }
/// ```
///
/// A parent that is not extensible:
///
/// ```compile_fail,E0277
/// use rtemis_r8::R8;
/// #[derive(R8, Clone)]
/// #[r8(namespace = "demo", version = 1)]
/// struct Range { lo: f64 }
/// #[derive(R8)]
/// #[r8(namespace = "demo", version = 1)]
/// struct Window { #[r8(extends)] base: Range, label: String }
/// ```
///
/// An extensible struct without `Clone`:
///
/// ```compile_fail,E0277
/// use rtemis_r8::R8;
/// #[derive(R8)]
/// #[r8(namespace = "demo", version = 1, extensible)]
/// struct Range { lo: f64 }
/// ```
///
/// A parent that is not the first field:
///
/// ```compile_fail
/// use rtemis_r8::R8;
/// #[derive(R8, Clone)]
/// #[r8(namespace = "demo", version = 1, extensible)]
/// struct Range { lo: f64 }
/// #[derive(R8)]
/// #[r8(namespace = "demo", version = 1)]
/// struct Window { label: String, #[r8(extends)] base: Range }
/// ```
///
/// A constraint beside `extends`, and a change that changes nothing:
///
/// ```compile_fail
/// use rtemis_r8::R8;
/// #[derive(R8, Clone)]
/// #[r8(namespace = "demo", version = 1, extensible)]
/// struct Range { lo: f64 }
/// #[derive(R8)]
/// #[r8(namespace = "demo", version = 1)]
/// struct Window { #[r8(extends, min = 0)] base: Range }
/// ```
///
/// ```compile_fail
/// use rtemis_r8::R8;
/// #[derive(R8, Clone)]
/// #[r8(namespace = "demo", version = 1, extensible)]
/// struct Range { lo: f64 }
/// #[derive(R8)]
/// #[r8(namespace = "demo", version = 1)]
/// struct Window { #[r8(extends, inherited(lo()))] base: Range }
/// ```
///
/// A default of another type than its field's, an inherited field that the
/// parent lacks, and `None` for an inherited field that is no option:
///
/// ```compile_fail,E0308
/// use rtemis_r8::R8;
/// #[derive(R8)]
/// #[r8(namespace = "demo", version = 1)]
/// struct Range { #[r8(default = 1)] lo: f64 }
/// ```
///
/// ```compile_fail,E0599
/// use rtemis_r8::R8;
/// #[derive(R8, Clone)]
/// #[r8(namespace = "demo", version = 1, extensible)]
/// pub struct Range { pub lo: f64 }
/// #[derive(R8)]
/// #[r8(namespace = "demo", version = 1)]
/// struct Window { #[r8(extends, inherited(width(default = 1.0)))] base: Range }
/// ```
///
/// ```compile_fail,E0308
/// use rtemis_r8::R8;
/// #[derive(R8, Clone)]
/// #[r8(namespace = "demo", version = 1, extensible)]
/// pub struct Range { pub lo: f64 }
/// #[derive(R8)]
/// #[r8(namespace = "demo", version = 1)]
/// struct Window { #[r8(extends, inherited(lo(default = None)))] base: Range }
/// ```
///
/// A field named as a method of the values that extend the struct:
///
/// ```compile_fail
/// use rtemis_r8::R8;
/// #[derive(R8, Clone)]
/// #[r8(namespace = "demo", version = 1, extensible)]
/// struct Range { to_range: f64 }
/// ```
///
/// A child with a field of a type that is not `Clone`:
///
/// ```compile_fail,E0277
/// use rtemis_r8::R8;
/// #[derive(R8, Clone)]
/// #[r8(namespace = "demo", version = 1, extensible)]
/// struct Range { lo: f64 }
/// #[derive(R8)]
/// #[r8(namespace = "demo", version = 1)]
/// enum Side { Left, Right }
/// #[derive(R8)]
/// #[r8(namespace = "demo", version = 1)]
/// struct Window { #[r8(extends)] base: Range, side: Side }
/// ```
///
/// `extensible` on an enum, and `extends` in a variant:
///
/// ```compile_fail
/// use rtemis_r8::R8;
/// #[derive(R8, Clone)]
/// #[r8(namespace = "demo", version = 1, extensible)]
/// enum Kernel { Linear, Rbf { gamma: f64 } }
/// ```
///
/// ```compile_fail
/// use rtemis_r8::R8;
/// #[derive(R8, Clone)]
/// #[r8(namespace = "demo", version = 1, extensible)]
/// struct Range { lo: f64 }
/// #[derive(R8)]
/// #[r8(namespace = "demo", version = 1)]
/// enum Figure { Flat { #[r8(extends)] base: Range, n: i32 } }
/// ```
#[cfg(all(doctest, feature = "macros"))]
struct RefusedByTheDerive;

/// The default of the field `field` of type `ty`, from `#[r8(default =
/// expr)]`: `value`, an expression of the field's Rust type that rustc
/// checks, as its literal ([`FieldValue::to_literal`]). `None` for an
/// `Option` of a scalar type is the default `NA`, without which the field is
/// required, and for an `Option` of another type no default
/// ([`crate::ir::field_default`]). The expression runs each time
/// the declaration builds.
///
/// # Panics
///
/// When `value` has no literal, such as `i32::MIN`, R's `NA_integer_`; the
/// message names the field and withholds the value of a sensitive one.
/// spec: R8/class-system#types-declared-in-rust
#[doc(hidden)]
pub fn default_literal<T: FieldValue>(
    field: &str,
    sensitive: bool,
    ty: &FieldType,
    value: T,
) -> Option<Box<Literal>> {
    let l = literal_or_panic(&format!("field `{field}`"), sensitive, &value);
    crate::ir::field_default(Some(Box::new(l)), ty)
}

/// The default of the inherited field `field` of the extensible struct `P`,
/// from `#[r8(extends, inherited(field(default = expr)))]`: `value`, of the
/// type of the parent's accessor `field`, the method of `P`'s interface
/// trait that rustc finds, so that an unknown name and a value of another
/// type are compile errors. `None` for an `Option` is the field's null, as in
/// [`default_literal`].
///
/// # Panics
///
/// As [`default_literal`].
/// spec: R8/class-system#types-declared-in-rust
#[doc(hidden)]
pub fn inherited_default<P: Extensible, T: FieldValue>(
    field: &str,
    sensitive: bool,
    _accessor: fn(&P::Interface) -> &T,
    value: T,
) -> Option<Box<Literal>> {
    Some(Box::new(literal_or_panic(
        &format!("field `{field}`"),
        sensitive,
        &value,
    )))
}

/// The default of the parameter `param` of `#[r8::methods]` or
/// `#[r8::function]`, from `#[r8(default = expr)]`: `value`, of the
/// parameter's owned type (`FromR::Default` or `Borrowed::Default` of
/// `rtemis-r8-api`), which rustc checks, as its literal. The null of an
/// option stays a default, since a parameter without one is required.
///
/// # Panics
///
/// As [`default_literal`].
/// spec: R8/class-system#signatures-of-impls-in-rust
#[doc(hidden)]
pub fn param_default<T: FieldValue>(param: &str, value: T) -> Box<Literal> {
    Box::new(literal_or_panic(
        &format!("parameter `{param}`"),
        false,
        &value,
    ))
}

/// The literal of the default `value` of `owner`, a field or a parameter
/// named as a message names it (``field `x` ``).
fn literal_or_panic<T: FieldValue>(owner: &str, sensitive: bool, value: &T) -> Literal {
    value.to_literal().unwrap_or_else(|e| {
        panic!(
            "the default of {}",
            refusal::field_refusal(owner, sensitive, &e)
        )
    })
}

/// The declaration of `child`, which holds the fields and rules it adds,
/// lowered onto its parent `P` with the changes to inherited fields.
///
/// # Panics
///
/// When the declaration cannot extend `P`; the message lists each problem.
#[doc(hidden)]
pub fn extend<P: Extensible>(mut child: StructDef, changes: &[InheritedChange]) -> TypeDef {
    let parent = P::qualified_name();
    let TypeDef::Struct(def) = P::type_def() else {
        unreachable!("the derive implements `Extensible` for structs only");
    };
    if let Err(errors) = crate::ir::extend(&mut child, &parent, &def, changes) {
        let lines: Vec<String> = errors
            .iter()
            .map(|e| format!("{} [{}]", e.message_in(&crate::problem::Neutral), e.code))
            .collect();
        panic!(
            "`{}` does not extend `{parent}`: {}",
            child.name,
            lines.join("; ")
        );
    }
    TypeDef::Struct(child)
}

/// The error of `e`, a read document's value without a literal: a table or a
/// sparse matrix in a held value is `holder_member_type_unsupported` at its place; any
/// other problem is `encode_failed` ([`refusal::literal_refusal`]).
/// spec: R8/class-system#types-declared-in-rust
fn read_error(e: &LiteralError) -> ValueError {
    use crate::ir::literal::{Reason, Step};
    use crate::problem::{Held, Problem, Segment};
    let Reason::HolderMemberTypeUnsupported { of, member, ty } = &e.reason else {
        return encode_error(refusal::literal_refusal(e));
    };
    let segments = e
        .path
        .iter()
        .map(|s| match s {
            Step::Member(m) => Segment::Field(m.to_string()),
            Step::Item(i) => Segment::Element(*i as u64, Held::Boxed),
        })
        .collect();
    let mut out = ValueError {
        code: "holder_member_type_unsupported",
        path: e.pointer(),
        segments,
        problem: Some(Problem::HolderMemberTypeUnsupported {
            of: of.to_string(),
            member: member.to_string(),
            ty: ty.to_string(),
        }),
        ..Default::default()
    };
    out.message = out.sentence(&crate::problem::Neutral).unwrap_or_default();
    out
}

fn encode_error(message: String) -> ValueError {
    ValueError {
        code: "encode_failed",
        path: String::new(),
        rule: None,
        rule_index: None,
        message,
        diagnosis: None,
        ..Default::default()
    }
}

/// Bytes, `type_raw()`, written as canonical padded base64.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct Bytes(pub Vec<u8>);

impl FieldValue for Bytes {
    fn field_type() -> FieldType {
        FieldType::Raw
    }
    fn to_literal(&self) -> Result<Literal, String> {
        Ok(Literal::Raw(self.0.clone().into_boxed_slice()))
    }
    fn from_literal(l: Literal) -> Result<Self, String> {
        match l {
            Literal::Raw(b) => Ok(Bytes(b.into_vec())),
            _ => Err("bytes".to_string()),
        }
    }
}

macro_rules! integer {
    ($($t:ty),*) => {$(
        impl FieldValue for $t {
            fn field_type() -> FieldType {
                FieldType::Integer(Default::default())
            }
            fn to_literal(&self) -> Result<Literal, String> {
                let x = i64::from(*self);
                if x == i64::from(i32::MIN) {
                    return Err(refusal::na_integer_refusal());
                }
                Ok(Literal::Integer(x as i32))
            }
            fn from_literal(l: Literal) -> Result<Self, String> {
                let x = number(&l).ok_or("an integer")?;
                if x == f64::from(i32::MIN) {
                    return Err(refusal::na_integer_refusal());
                }
                whole(x, stringify!($t))
            }
        }
    )*};
}
integer!(i8, i16, i32, u8, u16);

/// The largest integer a double holds exactly, 2^53 - 1.
const EXACT: i64 = 9_007_199_254_740_991;

macro_rules! double {
    ($($t:ty => $lit:expr, $unlit:expr);*) => {$(
        impl FieldValue for $t {
            fn field_type() -> FieldType {
                FieldType::Double(Default::default())
            }
            fn to_literal(&self) -> Result<Literal, String> {
                let f: fn(&$t) -> Result<f64, String> = $lit;
                f(self).map(|x| Literal::Double(crate::ir::Double::value(x)))
            }
            fn from_literal(l: Literal) -> Result<Self, String> {
                let f: fn(f64) -> Result<$t, String> = $unlit;
                f(number(&l).ok_or("a number")?)
            }
        }
    )*};
}
double!(
    f64 => |x| real(*x), Ok;
    f32 => |x| real(f64::from(*x)), single;
    u32 => |x| Ok(f64::from(*x)), |x| whole(x, "u32");
    i64 => |x| exact(x.unsigned_abs(), *x as f64), |x| whole(x, "i64");
    u64 => |x| exact(*x, *x as f64), |x| whole(x, "u64")
);

/// The number of an integer or a double literal.
fn number(l: &Literal) -> Option<f64> {
    match l {
        Literal::Integer(i) => Some(f64::from(*i)),
        Literal::Double(d) => Some(d.get()),
        _ => None,
    }
}

/// `x` as a value of the integer type `ty`: a whole number within 2^53 - 1
/// and within the type's range, each other number refused.
fn whole<T: TryFrom<i64>>(x: f64, ty: &str) -> Result<T, String> {
    if !x.is_finite() || x.fract() != 0.0 {
        return Err(refusal::not_whole_refusal(x, ty));
    }
    if x.abs() > EXACT as f64 {
        return Err(refusal::beyond_safe_integer_refusal(
            &crate::problem::number_text(x),
        ));
    }
    T::try_from(x as i64).map_err(|_| refusal::integer_out_of_range_refusal(x, ty))
}

/// The double of an integer of magnitude `magnitude`, within 2^53 - 1.
fn exact(magnitude: u64, x: f64) -> Result<f64, String> {
    if magnitude <= EXACT as u64 {
        Ok(x)
    } else {
        Err(refusal::beyond_safe_integer_refusal(&magnitude_text(
            magnitude, x,
        )))
    }
}

/// The text of the integer of magnitude `magnitude` and the sign of `x`.
fn magnitude_text(magnitude: u64, x: f64) -> String {
    if x < 0.0 {
        format!("-{magnitude}")
    } else {
        magnitude.to_string()
    }
}

/// A double's literal: Rust's `-0.0` as `0.0`, and R's `NA_real_` refused,
/// so that a missing value is `Option`'s `None` alone. A NaN and an infinity
/// are numbers, which validation admits where the field's type does.
fn real(x: f64) -> Result<f64, String> {
    if crate::access::is_na_real(x) {
        return Err(refusal::na_double_refusal());
    }
    Ok(if x == 0.0 { 0.0 } else { x })
}

/// `x` as an `f32`: a NaN, an infinity, and a double that `f32` holds
/// exactly; each other double refused.
fn single(x: f64) -> Result<f32, String> {
    let y = x as f32;
    if x.is_nan() || f64::from(y) == x {
        Ok(y)
    } else {
        Err(refusal::inexact_f32_refusal(x))
    }
}

impl FieldValue for bool {
    fn field_type() -> FieldType {
        FieldType::Logical
    }
    fn to_literal(&self) -> Result<Literal, String> {
        Ok(Literal::Logical(*self))
    }
    fn from_literal(l: Literal) -> Result<Self, String> {
        match l {
            Literal::Logical(b) => Ok(b),
            _ => Err("a logical".to_string()),
        }
    }
}

impl FieldValue for String {
    fn field_type() -> FieldType {
        FieldType::Character(Default::default())
    }
    fn to_literal(&self) -> Result<Literal, String> {
        if self.contains('\0') {
            return Err("a string holds U+0000, which R cannot represent".to_string());
        }
        Ok(Literal::Character(self.as_str().into()))
    }
    fn from_literal(l: Literal) -> Result<Self, String> {
        match l {
            // `into_string()` moves the bytes of the `Box<str>` into the
            // `String`, without a copy.
            Literal::Character(s) => Ok(s.into_string()),
            _ => Err("a string".to_string()),
        }
    }
}

impl FieldValue for crate::semi_structured::SemiStructured {
    fn field_type() -> FieldType {
        FieldType::SemiStructured
    }
    fn to_literal(&self) -> Result<Literal, String> {
        Ok(self.as_literal().clone())
    }
    fn from_literal(l: Literal) -> Result<Self, String> {
        Self::try_from(l).map_err(|e| refusal::literal_refusal(&e))
    }
}

impl<T: FieldValue> FieldValue for Vec<T> {
    fn field_type() -> FieldType {
        FieldType::Vec {
            element: Box::new(T::field_type()),
            min_length: None,
            max_length: None,
            unique: false,
        }
    }
    fn to_literal(&self) -> Result<Literal, String> {
        self.iter()
            .map(FieldValue::to_literal)
            .collect::<Result<Box<[_]>, _>>()
            .map(Literal::List)
    }
    fn from_literal(l: Literal) -> Result<Self, String> {
        match l {
            Literal::List(xs) => xs.into_iter().map(T::from_literal).collect(),
            _ => Err("a sequence".to_string()),
        }
    }
    fn register(set: &mut DocumentSet) {
        T::register(set);
    }
}

impl<T: FieldValue> FieldValue for Option<T> {
    fn field_type() -> FieldType {
        FieldType::Option {
            inner: Box::new(T::field_type()),
        }
    }
    fn to_literal(&self) -> Result<Literal, String> {
        match self {
            Some(x) => x.to_literal(),
            None => Ok(Literal::Null),
        }
    }
    fn from_literal(l: Literal) -> Result<Self, String> {
        match l {
            Literal::Null => Ok(None),
            other => T::from_literal(other).map(Some),
        }
    }
    fn register(set: &mut DocumentSet) {
        T::register(set);
    }
}

macro_rules! map {
    ($($m:ident),*) => {$(
        impl<T: FieldValue> FieldValue for $m<String, T> {
            fn field_type() -> FieldType {
                FieldType::BtreeMap { value: Box::new(T::field_type()), keys: Default::default() }
            }
            fn to_literal(&self) -> Result<Literal, String> {
                // `String`'s order is the code-point order of a map's keys.
                let mut keys: Vec<&String> = self.keys().collect();
                keys.sort();
                keys.into_iter()
                    .map(|k| Ok((k.as_str().into(), self[k].to_literal()?)))
                    .collect::<Result<Box<[_]>, String>>()
                    .map(Literal::Map)
            }
            fn from_literal(l: Literal) -> Result<Self, String> {
                match l {
                    Literal::Map(m) => m
                        .into_iter()
                        .map(|(k, x)| T::from_literal(x).map(|t| (k.into_string(), t)))
                        .collect(),
                    _ => Err("a map".to_string()),
                }
            }
            fn register(set: &mut DocumentSet) {
                T::register(set);
            }
        }
    )*};
}
map!(HashMap, BTreeMap);

/// The constraints of a derived field's attributes.
#[doc(hidden)]
#[derive(Debug, Default, Clone, Copy, PartialEq)]
pub struct Constraints {
    pub min: Option<f64>,
    pub max: Option<f64>,
    pub exclusive_min: Option<f64>,
    pub exclusive_max: Option<f64>,
    pub pattern: Option<&'static str>,
    pub infinite: bool,
    pub nan: bool,
    pub min_length: Option<u32>,
    pub max_length: Option<u32>,
    pub unique: bool,
    pub whole_doubles: bool,
    pub integers: bool,
}

/// An integer bound of a constraint: a whole number in the integer range.
fn int_bound(x: Option<f64>, what: &str) -> Result<Option<i32>, String> {
    x.map(|v| {
        if v.fract() == 0.0 && (-2_147_483_647.0..=2_147_483_647.0).contains(&v) {
            Ok(v as i32)
        } else {
            Err(format!(
                "`{what}` of an integer field is a whole number in the integer range"
            ))
        }
    })
    .transpose()
}

/// The bound of a side from an inclusive and an exclusive value.
fn bound<T: PartialOrd + Copy>(
    inclusive: Option<T>,
    exclusive: Option<T>,
    names: (&str, &str),
) -> Result<Option<crate::ir::Bound<T>>, String> {
    use crate::ir::Bound;
    match (inclusive, exclusive) {
        (Some(_), Some(_)) => Err(format!(
            "`{}` and `{}` bound the same side",
            names.0, names.1
        )),
        (Some(v), None) => Ok(Some(Bound::inclusive(v))),
        (None, Some(v)) => Ok(Some(Bound::exclusive(v))),
        (None, None) => Ok(None),
    }
}

/// Applies a derived field's constraints to its field type: `min_length`,
/// `max_length`, and `unique` on the outermost `vec()`, every other
/// constraint on the innermost scalar, through `option()` and `vec()`, and
/// checks that a field with a fill policy (`filled`) is `option()`; a
/// constraint that the scalar's type does not take is an error.
#[doc(hidden)]
pub fn constrain(mut ft: FieldType, c: Constraints, filled: bool) -> Result<FieldType, String> {
    fn outer_vec(ft: &mut FieldType) -> Option<&mut FieldType> {
        match ft {
            FieldType::Vec { .. } => Some(ft),
            FieldType::Option { inner, .. } => outer_vec(inner),
            _ => None,
        }
    }
    fn scalar(ft: &mut FieldType) -> &mut FieldType {
        match ft {
            FieldType::Option { inner, .. } => scalar(inner),
            FieldType::Vec { element, .. } => scalar(element),
            other => other,
        }
    }
    if c.min_length.is_some() || c.max_length.is_some() || c.unique {
        match outer_vec(&mut ft) {
            Some(FieldType::Vec {
                min_length,
                max_length,
                unique,
                ..
            }) => {
                *min_length = c.min_length.or(*min_length);
                *max_length = c.max_length.or(*max_length);
                *unique |= c.unique;
            }
            _ => return Err("min_length, max_length, and unique apply to a Vec field".to_string()),
        }
    }
    let numeric = c.min.is_some()
        || c.max.is_some()
        || c.exclusive_min.is_some()
        || c.exclusive_max.is_some();
    let target = scalar(&mut ft);
    if c.whole_doubles && !matches!(target, FieldType::Integer(_)) {
        return Err("`whole_doubles` applies to an integer field".to_string());
    }
    if c.integers && !matches!(target, FieldType::Double(_)) {
        return Err("`integers` applies to a double field".to_string());
    }
    match target {
        FieldType::Double(d) => {
            if c.pattern.is_some() {
                return Err("`pattern` applies to a String field".to_string());
            }
            d.integers |= c.integers;
            if c.min.is_some() || c.exclusive_min.is_some() {
                d.lower = bound(c.min, c.exclusive_min, ("min", "exclusive_min"))?;
            }
            if c.max.is_some() || c.exclusive_max.is_some() {
                d.upper = bound(c.max, c.exclusive_max, ("max", "exclusive_max"))?;
            }
            d.infinite |= c.infinite;
            d.nan |= c.nan;
        }
        FieldType::Integer(i) => {
            if c.pattern.is_some() || c.infinite || c.nan {
                return Err(
                    "`pattern`, `infinite`, and `nan` do not apply to an integer field".to_string(),
                );
            }
            i.whole_doubles |= c.whole_doubles;
            // An integer's bounds are inclusive: `exclusive_min = k` is
            // `min = k + 1`. spec: R8/class-system#ir-document
            if let Some(k) = c.exclusive_min {
                return Err(format!(
                    "the bounds of an integer field are inclusive: write `min = {}` for `exclusive_min = {k}`",
                    k + 1.0
                ));
            }
            if let Some(k) = c.exclusive_max {
                return Err(format!(
                    "the bounds of an integer field are inclusive: write `max = {}` for `exclusive_max = {k}`",
                    k - 1.0
                ));
            }
            if c.min.is_some() {
                i.min = int_bound(c.min, "min")?;
            }
            if c.max.is_some() {
                i.max = int_bound(c.max, "max")?;
            }
        }
        FieldType::Character(ch) => {
            if numeric || c.infinite || c.nan {
                return Err("numeric constraints do not apply to a String field".to_string());
            }
            if let Some(p) = c.pattern {
                ch.pattern = Some(p.into());
            }
        }
        _ => {
            if numeric || c.infinite || c.nan || c.pattern.is_some() {
                return Err("value constraints apply to a number or a String field".to_string());
            }
        }
    }
    if filled && !matches!(ft, FieldType::Option { .. }) {
        return Err("context applies to an Option field".to_string());
    }
    Ok(ft)
}

/// Adds a declaration to the document of its namespace, once. Returns
/// `true` when the declaration is new, so a recursive type registers its
/// fields once.
#[doc(hidden)]
pub fn register_def(set: &mut DocumentSet, name: &str, def: impl FnOnce() -> TypeDef) -> bool {
    let q = QualifiedName::parse(name).expect("the derive checks the name");
    if crate::rules::TypeLookup::find(&*set, &q).is_some() {
        return false;
    }
    set.put_type(&q.namespace, def());
    true
}

/// The named field type of a derived type.
#[doc(hidden)]
pub fn named_type(name: &str) -> FieldType {
    FieldType::Named {
        name: QualifiedName::parse(name).expect("the derive checks the name"),
    }
}

/// A name, checked.
#[doc(hidden)]
pub fn name(s: &str) -> Name {
    Name::new(s).expect("the derive checks names")
}

/// The tree of the rule text `text` of the rule `id` of the type `owner`,
/// which `#[derive(R8)]` checked with r8's parser when the crate compiled:
/// the text read into the IR by [`crate::rules::parse::parse`], the one
/// conversion of a rule's text, at the place of a rule.
///
/// # Panics
///
/// When the text does not parse, which only a derive and a core of different
/// parsers give, as [`assert_parser_version`] checks; the message names the
/// type, the rule, and the refusal.
/// spec: R8/cleanup#aggregates-if-val-and--in-r8s-rule-text
#[doc(hidden)]
pub fn rule_logic(owner: &str, id: Option<&str>, text: &str) -> crate::ir::Logic {
    match crate::rules::parse::parse(text, crate::rules::ExprPlace::Rule) {
        Ok(l) => l.into_logic(),
        Err(f) => {
            let rule = match id {
                Some(id) => format!("rule `{id}`"),
                None => "a rule".to_string(),
            };
            panic!(
                "type `{owner}`: {rule}, `{text}`, does not parse: {} at bytes {}..{}: {}",
                f.code,
                f.at.start,
                f.at.end,
                f.fault.sentence(&crate::problem::Neutral)
            )
        }
    }
}

/// Stops the compilation of a crate whose `#[derive(R8)]` checked its rules
/// with another version of r8's parser than the core's, `version` being the
/// version of the macros' parser: the derive emits it as a constant.
/// spec: R8/cleanup#aggregates-if-val-and--in-r8s-rule-text
#[doc(hidden)]
pub const fn assert_parser_version(version: &str) {
    let (a, b) = (version.as_bytes(), rtemis_r8_parser::VERSION.as_bytes());
    let mut same = a.len() == b.len();
    let mut i = 0;
    while same && i < a.len() {
        same = a[i] == b[i];
        i += 1;
    }
    assert!(
        same,
        "rtemis-r8-macros and rtemis-r8 read rule text with two versions of rtemis-r8-parser; give the two crates one version"
    );
}

/// The sentences of a refused typed form, which the derive's generated code,
/// `rtemis-r8-api`, and the core's impls of [`FieldValue`] give, so that the core
/// words each.
/// spec: R8/class-system#types-declared-in-rust
pub mod refusal {
    use crate::ir::LiteralError;
    use crate::problem::number_text;

    /// The refusal of `i32::MIN`, R's `NA_integer_`.
    pub fn na_integer_refusal() -> String {
        "-2147483648 is R's NA_integer_ and has no R8 form".to_string()
    }

    /// The refusal of an `f64` that holds R's `NA_real_`.
    pub fn na_double_refusal() -> String {
        "the value is R's NA_real_, which an `f64` does not hold; an `Option<f64>` holds a missing value as `None`".to_string()
    }

    /// The refusal of `x`, a number that is not whole, at the integer type `ty`.
    pub fn not_whole_refusal(x: f64, ty: &str) -> String {
        format!(
            "{} is not a whole number, which `{ty}` holds",
            number_text(x)
        )
    }

    /// The refusal of an integer whose text is `x`, beyond 2^53 - 1.
    pub fn beyond_safe_integer_refusal(x: &str) -> String {
        format!("{x} is beyond 2^53 - 1, the range a double holds exactly")
    }

    /// The refusal of `x`, a whole number outside the range of `ty`.
    pub fn integer_out_of_range_refusal(x: f64, ty: &str) -> String {
        format!("{} is outside the range of `{ty}`", number_text(x))
    }

    /// The refusal of `x`, a double that `f32` does not hold exactly.
    pub fn inexact_f32_refusal(x: f64) -> String {
        format!(
            "{} is a double that `f32` does not hold exactly",
            number_text(x)
        )
    }

    /// The refusal of a literal, `e`: its message, after the place within
    /// the value where `e` names one.
    pub fn literal_refusal(e: &LiteralError) -> String {
        let at = e.pointer();
        let message = e.message_in(&crate::problem::Neutral);
        if at.is_empty() {
            message
        } else {
            format!("at `{at}`: {message}")
        }
    }

    /// The refusal of a value that validation refuses with `e`: its sentence
    /// in the neutral syntax, or its message, or, for a rule that words no
    /// message, the rule it breaks, after the place within the value.
    pub fn invalid_value_refusal(e: &crate::validate::ValueError) -> String {
        if let Some(s) = e.sentence(&crate::problem::Neutral) {
            return s;
        }
        let message = match &e.rule {
            Some(rule) if e.message.is_empty() => format!("the value breaks the rule `{rule}`"),
            _ => e.message.clone(),
        };
        if e.path.is_empty() {
            message
        } else {
            format!("at `{}`: {message}", e.path)
        }
    }

    /// The refusal of the field `name`: `reason`, or, for a sensitive field,
    /// a sentence that withholds the value.
    pub fn field_refusal(name: &str, sensitive: bool, reason: &str) -> String {
        if sensitive {
            format!("{name}: the value is refused, and withheld since the field is sensitive")
        } else {
            format!("{name}: {reason}")
        }
    }

    /// The refusal of `l`, a literal of another type than `ty`, a struct or
    /// an enum of `#[derive(R8)]`: a variant by its name, and another
    /// literal by its kind.
    pub fn not_value_of_refusal(ty: &str, l: &crate::ir::Literal) -> String {
        match l {
            crate::ir::Literal::Variant { name, .. } => {
                format!("the variant `{name}` is not a value of `{ty}`")
            }
            other => format!("{} is not a value of `{ty}`", other.kind()),
        }
    }

    /// The refusal of the newtype variant `variant`, whose value is no record.
    pub fn variant_wraps_struct(variant: &str) -> String {
        format!("variant `{variant}` wraps a struct")
    }

    /// The refusal of `NA` in a buffer of logicals.
    pub fn na_logical_refusal() -> String {
        "NA has no form in a type_vec(type_logical())".to_string()
    }

    /// The refusal of a holder of a kept R value, of the type `name`.
    pub fn kept_value_refusal(name: &str) -> String {
        format!("the value of a `{name}` is an R value, whose document R reads and writes")
    }
}
