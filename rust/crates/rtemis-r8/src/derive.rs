//! Support for `#[derive(R8)]`: Rust types as R8 types.
//!
//! [`Encode`] gives a Rust type its R8 field type, its JSON form, and its
//! typed form, a [`Literal`] of its field type (`to_literal`, `from_literal`).
//! It is
//! implemented for `bool`; `i8`, `i16`, `i32`, `u8`, and `u16` (integer);
//! `u32`, `f32`, `f64`, `i64`, and `u64` (double); `String`; `Vec<T>`;
//! `Option<T>`; `HashMap<String, T>` and `BTreeMap<String, T>`;
//! `serde_json::Value` (`type_semi_structured()`); and [`Bytes`] (`type_raw()`).
//! `usize` has no implementation, so a field of that type does not compile.
//! The derive implements [`Encode`] and [`R8`] for a struct or an enum.
//!
//! A derived type validates and encodes through the same checks as a type
//! declared in R: [`R8::to_document`] validates the encoded value, rules
//! included, and writes a document; [`R8::from_document`] reads and validates
//! a document, then decodes it. A struct extends another by embedding it
//! ([`Extensible`], [`Subtype`]). A field of any struct that extends another
//! is a [`SubtypeOf`], and one of any implementor of a trait an
//! [`ImplementorOf`].

use std::collections::{BTreeMap, HashMap};

use serde_json::Value;

use crate::canonical::{read_document, to_document};
use crate::compiled::Snapshot;
use crate::identity::{Digest, declaration_hash};
use crate::ir::{FieldType, InheritedChange, Literal, LiteralError, StructDef, TypeDef};
use crate::name::{Name, QualifiedName};
use crate::rules::{DocumentSet, NoLookup, TypeLookup};
use crate::tree::Tree;
use crate::validate::ValueError;

#[doc(hidden)]
pub use crate::open::implementor_type;
#[doc(hidden)]
pub use crate::open::typed::{TypedImplementorOf, TypedSubtypeOf};
pub use crate::open::{ImplementorOf, SubtypeOf, TraitObject};
#[doc(hidden)]
pub use serde_json;

/// A Rust type with an R8 field type and a JSON form.
pub trait Encode: Sized {
    /// The R8 field type of the Rust type.
    fn field_type() -> FieldType;
    /// The JSON form of a value; an `Err` for a value outside the R8 domain,
    /// such as `i32::MIN`, which R reads as `NA`.
    fn encode(&self) -> Result<Value, String>;
    /// A value from its JSON form, which validation has accepted.
    fn decode(v: &Value) -> Result<Self, String>;
    /// The value as a literal of [`field_type`](Encode::field_type); an `Err`
    /// for a value outside R8's domain. A type that implements no typed form
    /// gives the `Err` of [`refusal::no_typed_form`].
    fn to_literal(&self) -> Result<Literal, String> {
        Err(refusal::no_typed_form(std::any::type_name::<Self>()))
    }
    /// The value of a literal of [`field_type`](Encode::field_type) that
    /// validation accepted.
    fn from_literal(_l: &Literal) -> Result<Self, String> {
        Err(refusal::no_typed_form(std::any::type_name::<Self>()))
    }
    /// Adds the declarations of the named types this type reaches.
    fn register(_set: &mut DocumentSet) {}
}

/// A struct or enum declared in Rust with `#[derive(R8)]`.
pub trait R8: Encode {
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
        <Self as Encode>::register(&mut set);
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
        let mut v = value.encode().map_err(|e| vec![encode_error(e)])?;
        let name = T::qualified_name();
        crate::open::name_tags(&mut v, &name, self.types);
        let errors = crate::validate::validate(&v, &name, self.types);
        if !errors.is_empty() {
            return Err(errors);
        }
        let hash = |q: &QualifiedName| self.hash(q);
        Ok(crate::canonical::document_with(
            crate::access::Json::new(&v),
            &name,
            self.types,
            false,
            &hash,
        ))
    }

    /// [`R8::from_document_in`] without the check of the declarations.
    pub fn from_document(&self, text: &str) -> Result<T, Vec<ValueError>> {
        let name = T::qualified_name();
        let hash = |q: &QualifiedName| self.hash(q);
        let options = crate::canonical::ReadOptions {
            any_declaration: false,
            hash: &hash,
        };
        let mut v = crate::canonical::read_document_with(
            text,
            &name,
            self.types,
            &mut crate::validate::RuleCache::new(),
            options,
        )?;
        crate::open::name_types(&mut v, &name, self.types);
        crate::open::reading(self.types, || T::decode(&v)).map_err(|e| vec![encode_error(e)])
    }

    /// [`write_literal_in`] without the check of the declarations, with the
    /// declaration hashes kept.
    #[doc(hidden)]
    pub fn write_literal(&self, value: &T) -> Result<String, Vec<ValueError>> {
        let hash = |q: &QualifiedName| self.hash(q);
        write_typed(value, self.types, &hash)
    }

    /// [`read_literal_in`] without the check of the declarations, with the
    /// declaration hashes kept.
    #[doc(hidden)]
    pub fn read_literal(&self, text: &str) -> Result<T, Vec<ValueError>> {
        let hash = |q: &QualifiedName| self.hash(q);
        read_typed(text, self.types, &hash)
    }
}

fn write<T: R8>(value: &T, types: &dyn TypeLookup) -> Result<String, Vec<ValueError>> {
    let mut v = value.encode().map_err(|e| vec![encode_error(e)])?;
    let name = T::qualified_name();
    crate::open::name_tags(&mut v, &name, types);
    to_document(&v, &name, types)
}

fn read<T: R8>(text: &str, types: &dyn TypeLookup) -> Result<T, Vec<ValueError>> {
    let name = T::qualified_name();
    let mut v = read_document(text, &name, types)?;
    crate::open::name_types(&mut v, &name, types);
    crate::open::reading(types, || T::decode(&v)).map_err(|e| vec![encode_error(e)])
}

/// `value -> document`: [`R8::to_document`] through the typed form: the
/// value's literal is validated under the type's declarations, then written
/// as a document. spec: R8/class-system#types-declared-in-rust
#[doc(hidden)]
pub fn write_literal<T: R8>(value: &T) -> Result<String, Vec<ValueError>> {
    let types = T::declarations();
    let hash = |q: &QualifiedName| crate::identity::value_declaration_hash(q, &types);
    write_typed(value, &types, &hash)
}

/// `(value, types) -> document`: [`write_literal`] under the declarations of
/// `types`, checked as [`R8::to_document_in`] checks them.
#[doc(hidden)]
pub fn write_literal_in<T: R8>(
    value: &T,
    types: &dyn TypeLookup,
) -> Result<String, Vec<ValueError>> {
    same_declarations::<T>(types)?;
    let hash = |q: &QualifiedName| crate::identity::value_declaration_hash(q, types);
    write_typed(value, types, &hash)
}

/// `document -> value`: [`R8::from_document`] through the typed form: the
/// document read and validated into a tree, with each absent field that has
/// a default given its default, then the literal of the tree and its value.
/// spec: R8/class-system#types-declared-in-rust
#[doc(hidden)]
pub fn read_literal<T: R8>(text: &str) -> Result<T, Vec<ValueError>> {
    let types = T::declarations();
    let hash = |q: &QualifiedName| crate::identity::value_declaration_hash(q, &types);
    read_typed(text, &types, &hash)
}

/// `(document, types) -> value`: [`read_literal`] under the declarations of
/// `types`, checked as [`R8::from_document_in`] checks them.
#[doc(hidden)]
pub fn read_literal_in<T: R8>(text: &str, types: &dyn TypeLookup) -> Result<T, Vec<ValueError>> {
    same_declarations::<T>(types)?;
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
    crate::open::reading(types, || T::from_literal(&l)).map_err(|e| vec![encode_error(e)])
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
    #[r8(extends, inherited(lo(default = "0")))]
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
pub trait Extensible: R8 + Clone + Subtype<Self> + StructMembers {}

/// The members of the literal of a struct of `#[derive(R8)]`, which the
/// derive implements for each struct: an extended struct reads and writes
/// its base's members through it, and a newtype variant its struct's.
/// spec: R8/class-system#types-declared-in-rust
#[doc(hidden)]
#[diagnostic::on_unimplemented(
    message = "`{Self}` is no struct of `#[derive(R8)]`",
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
    /// member of a struct that extends it, is skipped. A refusal withholds
    /// the value of a sensitive field, as in `members_to_literal()`.
    fn from_members(m: &[(Box<str>, Literal)], sensitive: &[&str]) -> Result<Self, String>;
}

/// The literal of the member `name` of `m`, searched from `*cursor` on, past
/// which the search moves: the derive reads a struct's fields in declared
/// order, so each search starts where the last ended. `Literal::Null` where
/// no member after the cursor is `name`.
#[doc(hidden)]
pub fn member<'m>(m: &'m [(Box<str>, Literal)], cursor: &mut usize, name: &str) -> &'m Literal {
    static NULL: Literal = Literal::Null;
    for (i, (k, x)) in m.iter().enumerate().skip(*cursor) {
        if &**k == name {
            *cursor = i + 1;
            return x;
        }
    }
    &NULL
}

/// Declarations that the derive refuses when the crate compiles.
///
/// A rule outside the dialect, such as JSONLogic's shorthand of one operand,
/// which [`crate::rules::read()`] refuses as `rule_operands_form`:
///
/// ```compile_fail
/// use rtemis_r8::R8;
/// #[derive(R8)]
/// #[r8(namespace = "demo", version = 1, rule(id = "SET", invariant = r#"{"!": {"is_null": [{"val": ["lo"]}]}}"#))] // rewrite-operands: keep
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

thread_local! {
    /// Set while the derive collects the declarations that a default reads
    /// against ([`literal_of`]): each declaration then holds no default, so
    /// that a default of a type that reaches back to the type it is the
    /// default of reads once.
    static SHAPES: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Restores the flag of [`SHAPES`] when dropped, a panic included.
struct Restore(bool);

impl Drop for Restore {
    fn drop(&mut self) {
        SHAPES.set(self.0);
    }
}

/// The literal of `tree`, the JSON form that an attribute of the derive
/// writes, as a value of `ty`: read without a lookup, and where that fails,
/// against the declarations, without their defaults, that `register` adds,
/// the named types that the Rust type of the field or the parameter
/// reaches. spec: R8/class-system#types-declared-in-rust
#[doc(hidden)]
pub fn literal_of(
    tree: &Tree,
    ty: &FieldType,
    register: impl FnOnce(&mut DocumentSet),
) -> Result<Literal, LiteralError> {
    Literal::from_tree(tree, ty, &NoLookup).or_else(|_| {
        let _restore = Restore(SHAPES.replace(true));
        let mut set = DocumentSet::default();
        register(&mut set);
        Literal::from_tree(tree, ty, &set)
    })
}

/// The default of the field `field` of type `ty`, from `#[r8(default =
/// "...")]` ([`literal_of`]): none for the null of an option
/// ([`crate::ir::field_default`]), and none while the derive collects the
/// declarations that a default reads against.
///
/// # Panics
///
/// When `tree` is no value of `ty`; the message names the field.
#[doc(hidden)]
pub fn field_default(
    field: &str,
    ty: &FieldType,
    tree: Tree,
    register: impl FnOnce(&mut DocumentSet),
) -> Option<Box<Literal>> {
    if SHAPES.get() {
        return None;
    }
    let l = literal_of(&tree, ty, register)
        .unwrap_or_else(|e| panic!("field `{field}`: the default is invalid: {e}"));
    crate::ir::field_default(Some(Box::new(l)), ty)
}

/// A change to an inherited field as `#[r8(extends, inherited(...))]`
/// writes it: its default as the JSON form of the field's type, which
/// [`extend`] reads by the type of the parent's field.
#[doc(hidden)]
pub struct Inherited {
    /// The inherited field.
    pub name: Name,
    /// `Some(Some(d))` replaces the inherited default, and `Some(None)`
    /// removes it from an `option()` field.
    pub default: Option<Option<Tree>>,
    /// The child marks the field sensitive.
    pub sensitive: bool,
    /// The child's description, which replaces the inherited one.
    pub description: Option<Box<str>>,
}

/// The declaration of `child`, which holds the fields and rules it adds,
/// lowered onto its parent `P` with the changes to inherited fields, each
/// default read by the type of the parent's field.
///
/// # Panics
///
/// When the declaration cannot extend `P`, such as a field of a name that
/// `P` holds, or a default is no value of its field's type; the message
/// lists each problem.
#[doc(hidden)]
pub fn extend<P: Extensible>(mut child: StructDef, changes: &[Inherited]) -> TypeDef {
    let parent = P::qualified_name();
    let TypeDef::Struct(def) = P::type_def() else {
        unreachable!("the derive implements `Extensible` for structs only");
    };
    let changes: Vec<InheritedChange> = (changes.iter())
        .map(|c| {
            let field = def.fields.iter().find(|f| f.name == c.name);
            let default = match (&c.default, field) {
                (Some(Some(t)), Some(f)) if !SHAPES.get() => {
                    let l = literal_of(t, &f.ty, P::register).unwrap_or_else(|e| {
                        panic!("inherited field `{}`: the default is invalid: {e}", c.name)
                    });
                    Some(Some(Box::new(l)))
                }
                (Some(Some(_)), _) => None,
                (d, _) => d.as_ref().map(|_| None),
            };
            InheritedChange {
                name: c.name.clone(),
                default,
                sensitive: c.sensitive,
                description: c.description.clone(),
            }
        })
        .collect();
    if let Err(errors) = crate::ir::extend(&mut child, &parent, &def, &changes) {
        let lines: Vec<String> = errors
            .iter()
            .map(|e| format!("{} [{}]", e.message, e.code))
            .collect();
        panic!(
            "`{}` does not extend `{parent}`: {}",
            child.name,
            lines.join("; ")
        );
    }
    TypeDef::Struct(child)
}

/// The members of the JSON form of an embedded parent, which the child's
/// object continues.
#[doc(hidden)]
pub fn inherited_members<P: Extensible>(
    base: &P,
) -> Result<serde_json::Map<String, Value>, String> {
    match base.encode()? {
        Value::Object(m) => Ok(m),
        _ => Err(format!("`{}` is not an object", P::NAME)),
    }
}

/// The error of `e`, a read document's value without a literal: a table or a
/// sparse matrix in a held value is `holder_unsupported` at its place; any
/// other problem is `encode_failed` ([`refusal::literal_failed`]).
/// spec: R8/class-system#types-declared-in-rust
pub(crate) fn read_error(e: &LiteralError) -> ValueError {
    use crate::ir::literal::{Reason, Step};
    use crate::problem::{Held, Problem, Segment};
    let Reason::HolderUnsupported { of, member, ty } = &e.reason else {
        return encode_error(refusal::literal_failed(e));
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
        code: "holder_unsupported",
        path: e.pointer(),
        segments,
        problem: Some(Problem::HolderUnsupported {
            of: of.to_string(),
            member: member.to_string(),
            ty: ty.to_string(),
        }),
        ..Default::default()
    };
    out.message = out.sentence(&crate::problem::Neutral).unwrap_or_default();
    out
}

pub(crate) fn encode_error(message: String) -> ValueError {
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

const B64: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

impl Encode for Bytes {
    fn field_type() -> FieldType {
        FieldType::Raw
    }
    fn encode(&self) -> Result<Value, String> {
        let mut out = String::new();
        for chunk in self.0.chunks(3) {
            let b = [
                chunk[0],
                *chunk.get(1).unwrap_or(&0),
                *chunk.get(2).unwrap_or(&0),
            ];
            let n = (u32::from(b[0]) << 16) | (u32::from(b[1]) << 8) | u32::from(b[2]);
            for i in 0..4 {
                if i <= chunk.len() {
                    out.push(B64[((n >> (18 - 6 * i)) & 63) as usize] as char);
                } else {
                    out.push('=');
                }
            }
        }
        Ok(Value::from(out))
    }
    fn decode(v: &Value) -> Result<Self, String> {
        let s = v.as_str().ok_or("bytes are a base64 string")?;
        let val = |c: u8| B64.iter().position(|&x| x == c).map(|p| p as u32);
        let mut out = Vec::new();
        for chunk in s.as_bytes().chunks(4) {
            let mut n = 0u32;
            let mut len: usize = 0;
            for (i, &c) in chunk.iter().enumerate() {
                if c != b'=' {
                    n |= val(c).ok_or("invalid base64")? << (18 - 6 * i);
                    len += 1;
                }
            }
            for i in 0..len.saturating_sub(1) {
                out.push((n >> (16 - 8 * i)) as u8);
            }
        }
        Ok(Bytes(out))
    }
    fn to_literal(&self) -> Result<Literal, String> {
        Ok(Literal::Raw(self.0.clone().into_boxed_slice()))
    }
    fn from_literal(l: &Literal) -> Result<Self, String> {
        match l {
            Literal::Raw(b) => Ok(Bytes(b.to_vec())),
            _ => Err("bytes".to_string()),
        }
    }
}

macro_rules! integer {
    ($($t:ty),*) => {$(
        impl Encode for $t {
            fn field_type() -> FieldType {
                FieldType::Integer(Default::default())
            }
            fn encode(&self) -> Result<Value, String> {
                let x = i64::from(*self);
                if x == i64::from(i32::MIN) {
                    return Err("-2147483648 is R's NA_integer_ and has no R8 form".to_string());
                }
                Ok(Value::from(x))
            }
            fn decode(v: &Value) -> Result<Self, String> {
                let x = v.as_f64().ok_or("an integer")?;
                <$t>::try_from(x as i64).map_err(|e| e.to_string())
            }
            fn to_literal(&self) -> Result<Literal, String> {
                let x = i64::from(*self);
                if x == i64::from(i32::MIN) {
                    return Err(refusal::na_integer());
                }
                Ok(Literal::Integer(x as i32))
            }
            fn from_literal(l: &Literal) -> Result<Self, String> {
                let x = number(l).ok_or("an integer")?;
                if x == f64::from(i32::MIN) {
                    return Err(refusal::na_integer());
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
    ($($t:ty => $to:expr, $from:expr, $lit:expr, $unlit:expr);*) => {$(
        impl Encode for $t {
            fn field_type() -> FieldType {
                FieldType::Double(Default::default())
            }
            fn encode(&self) -> Result<Value, String> {
                let f: fn(&$t) -> Result<f64, String> = $to;
                let x = f(self)?;
                serde_json::Number::from_f64(x)
                    .map(Value::Number)
                    .ok_or_else(|| format!("{x} is not finite"))
            }
            fn decode(v: &Value) -> Result<Self, String> {
                let x = v.as_f64().ok_or("a number")?;
                let f: fn(f64) -> Result<$t, String> = $from;
                f(x)
            }
            fn to_literal(&self) -> Result<Literal, String> {
                let f: fn(&$t) -> Result<f64, String> = $lit;
                f(self).map(|x| Literal::Double(crate::ir::Double::value(x)))
            }
            fn from_literal(l: &Literal) -> Result<Self, String> {
                let f: fn(f64) -> Result<$t, String> = $unlit;
                f(number(l).ok_or("a number")?)
            }
        }
    )*};
}
double!(
    f64 => |x| Ok(if *x == 0.0 { 0.0 } else { *x }), Ok, |x| real(*x), Ok;
    f32 => |x| Ok(if *x == 0.0 { 0.0 } else { f64::from(*x) }), |x| Ok(x as f32),
           |x| real(f64::from(*x)), single;
    u32 => |x| Ok(f64::from(*x)), |x| u32::try_from(x as i64).map_err(|e| e.to_string()),
           |x| Ok(f64::from(*x)), |x| whole(x, "u32");
    i64 => |x| if x.abs() <= EXACT { Ok(*x as f64) } else { Err(format!("{x} is beyond 2^53 - 1, the range a double holds exactly")) },
           |x| Ok(x as i64),
           |x| exact(x.unsigned_abs(), *x as f64), |x| whole(x, "i64");
    u64 => |x| if *x <= EXACT as u64 { Ok(*x as f64) } else { Err(format!("{x} is beyond 2^53 - 1, the range a double holds exactly")) },
           |x| Ok(x as u64),
           |x| exact(*x, *x as f64), |x| whole(x, "u64")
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
        return Err(refusal::not_whole(x, ty));
    }
    if x.abs() > EXACT as f64 {
        return Err(refusal::beyond_exact(&crate::problem::number_text(x)));
    }
    T::try_from(x as i64).map_err(|_| refusal::out_of_range(x, ty))
}

/// The double of an integer of magnitude `magnitude`, within 2^53 - 1.
fn exact(magnitude: u64, x: f64) -> Result<f64, String> {
    if magnitude <= EXACT as u64 {
        Ok(x)
    } else {
        Err(refusal::beyond_exact(&magnitude_text(magnitude, x)))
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
        return Err(refusal::na_real());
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
        Err(refusal::not_single(x))
    }
}

impl Encode for bool {
    fn field_type() -> FieldType {
        FieldType::Logical
    }
    fn encode(&self) -> Result<Value, String> {
        Ok(Value::Bool(*self))
    }
    fn decode(v: &Value) -> Result<Self, String> {
        v.as_bool().ok_or_else(|| "a logical".to_string())
    }
    fn to_literal(&self) -> Result<Literal, String> {
        Ok(Literal::Logical(*self))
    }
    fn from_literal(l: &Literal) -> Result<Self, String> {
        match l {
            Literal::Logical(b) => Ok(*b),
            _ => Err("a logical".to_string()),
        }
    }
}

impl Encode for String {
    fn field_type() -> FieldType {
        FieldType::Character(Default::default())
    }
    fn encode(&self) -> Result<Value, String> {
        if self.contains('\0') {
            return Err("a string holds U+0000, which R cannot represent".to_string());
        }
        Ok(Value::from(self.as_str()))
    }
    fn decode(v: &Value) -> Result<Self, String> {
        v.as_str()
            .map(str::to_string)
            .ok_or_else(|| "a string".to_string())
    }
    fn to_literal(&self) -> Result<Literal, String> {
        if self.contains('\0') {
            return Err("a string holds U+0000, which R cannot represent".to_string());
        }
        Ok(Literal::Character(self.as_str().into()))
    }
    fn from_literal(l: &Literal) -> Result<Self, String> {
        match l {
            Literal::Character(s) => Ok(s.to_string()),
            _ => Err("a string".to_string()),
        }
    }
}

impl Encode for Value {
    fn field_type() -> FieldType {
        FieldType::SemiStructured
    }
    fn encode(&self) -> Result<Value, String> {
        Ok(self.clone())
    }
    fn decode(v: &Value) -> Result<Self, String> {
        Ok(v.clone())
    }
}

impl Encode for crate::semi_structured::SemiStructured {
    fn field_type() -> FieldType {
        FieldType::SemiStructured
    }
    fn encode(&self) -> Result<Value, String> {
        let t = self
            .as_literal()
            .to_tree(&FieldType::SemiStructured, &NoLookup)
            .map_err(|e| refusal::literal_failed(&e))?;
        serde_json::to_value(&t).map_err(|e| e.to_string())
    }
    fn decode(v: &Value) -> Result<Self, String> {
        Literal::of(
            crate::access::Json::new(v),
            &FieldType::SemiStructured,
            &NoLookup,
        )
        .and_then(Self::try_from)
        .map_err(|e| refusal::literal_failed(&e))
    }
    fn to_literal(&self) -> Result<Literal, String> {
        Ok(self.as_literal().clone())
    }
    fn from_literal(l: &Literal) -> Result<Self, String> {
        Self::try_from(l.clone()).map_err(|e| refusal::literal_failed(&e))
    }
}

impl<T: Encode> Encode for Vec<T> {
    fn field_type() -> FieldType {
        FieldType::Vec {
            element: Box::new(T::field_type()),
            min_length: None,
            max_length: None,
            unique: false,
        }
    }
    fn encode(&self) -> Result<Value, String> {
        self.iter()
            .map(Encode::encode)
            .collect::<Result<Vec<_>, _>>()
            .map(Value::Array)
    }
    fn decode(v: &Value) -> Result<Self, String> {
        v.as_array()
            .ok_or("an array")?
            .iter()
            .map(T::decode)
            .collect()
    }
    fn to_literal(&self) -> Result<Literal, String> {
        self.iter()
            .map(Encode::to_literal)
            .collect::<Result<Box<[_]>, _>>()
            .map(Literal::List)
    }
    fn from_literal(l: &Literal) -> Result<Self, String> {
        match l {
            Literal::List(xs) => xs.iter().map(T::from_literal).collect(),
            _ => Err("a sequence".to_string()),
        }
    }
    fn register(set: &mut DocumentSet) {
        T::register(set);
    }
}

impl<T: Encode> Encode for Option<T> {
    fn field_type() -> FieldType {
        FieldType::Option {
            inner: Box::new(T::field_type()),
        }
    }
    fn encode(&self) -> Result<Value, String> {
        match self {
            Some(x) => x.encode(),
            None => Ok(Value::Null),
        }
    }
    fn decode(v: &Value) -> Result<Self, String> {
        if v.is_null() {
            Ok(None)
        } else {
            T::decode(v).map(Some)
        }
    }
    fn to_literal(&self) -> Result<Literal, String> {
        match self {
            Some(x) => x.to_literal(),
            None => Ok(Literal::Null),
        }
    }
    fn from_literal(l: &Literal) -> Result<Self, String> {
        match l {
            Literal::Null => Ok(None),
            _ => T::from_literal(l).map(Some),
        }
    }
    fn register(set: &mut DocumentSet) {
        T::register(set);
    }
}

macro_rules! map {
    ($($m:ident),*) => {$(
        impl<T: Encode> Encode for $m<String, T> {
            fn field_type() -> FieldType {
                FieldType::BtreeMap { value: Box::new(T::field_type()), keys: Default::default() }
            }
            fn encode(&self) -> Result<Value, String> {
                let mut m = serde_json::Map::new();
                let mut keys: Vec<&String> = self.keys().collect();
                keys.sort();
                for k in keys {
                    m.insert(k.clone(), self[k].encode()?);
                }
                Ok(Value::Object(m))
            }
            fn decode(v: &Value) -> Result<Self, String> {
                v.as_object()
                    .ok_or("an object")?
                    .iter()
                    .map(|(k, x)| T::decode(x).map(|t| (k.clone(), t)))
                    .collect()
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
            fn from_literal(l: &Literal) -> Result<Self, String> {
                match l {
                    Literal::Map(m) => m
                        .iter()
                        .map(|(k, x)| T::from_literal(x).map(|t| (k.to_string(), t)))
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
    pub min_length: Option<u64>,
    pub max_length: Option<u64>,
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

/// The sentences of a refused typed form, which the derive's generated code,
/// `rtemis-r8-api`, and the core's impls of [`Encode`] give, so that the core
/// words each.
/// spec: R8/class-system#types-declared-in-rust
pub mod refusal {
    use crate::ir::LiteralError;
    use crate::problem::number_text;

    /// The refusal of a type that implements no typed form.
    pub fn no_typed_form(ty: &str) -> String {
        format!("`{ty}` implements no typed form (`to_literal`, `from_literal`)")
    }

    /// The refusal of `i32::MIN`, R's `NA_integer_`.
    pub fn na_integer() -> String {
        "-2147483648 is R's NA_integer_ and has no R8 form".to_string()
    }

    /// The refusal of an `f64` that holds R's `NA_real_`.
    pub fn na_real() -> String {
        "the value is R's NA_real_, which an `f64` does not hold; an `Option<f64>` holds a missing value as `None`".to_string()
    }

    /// The refusal of `x`, a number that is not whole, at the integer type `ty`.
    pub fn not_whole(x: f64, ty: &str) -> String {
        format!(
            "{} is not a whole number, which `{ty}` holds",
            number_text(x)
        )
    }

    /// The refusal of an integer whose text is `x`, beyond 2^53 - 1.
    pub fn beyond_exact(x: &str) -> String {
        format!("{x} is beyond 2^53 - 1, the range a double holds exactly")
    }

    /// The refusal of `x`, a whole number outside the range of `ty`.
    pub fn out_of_range(x: f64, ty: &str) -> String {
        format!("{} is outside the range of `{ty}`", number_text(x))
    }

    /// The refusal of `x`, a double that `f32` does not hold exactly.
    pub fn not_single(x: f64) -> String {
        format!(
            "{} is a double that `f32` does not hold exactly",
            number_text(x)
        )
    }

    /// The refusal of a literal, `e`: its message, after the place within
    /// the value where `e` names one.
    pub fn literal_failed(e: &LiteralError) -> String {
        let at = e.pointer();
        let message = e.message_in(&crate::problem::Neutral);
        if at.is_empty() {
            message
        } else {
            format!("at `{at}`: {message}")
        }
    }

    /// The refusal of the field `name`: `reason`, or, for a sensitive field,
    /// a sentence that withholds the value.
    pub fn field_failed(name: &str, sensitive: bool, reason: &str) -> String {
        if sensitive {
            format!("{name}: the value is refused, and withheld since the field is sensitive")
        } else {
            format!("{name}: {reason}")
        }
    }

    /// The refusal of `l`, a literal of another type than `ty`, a struct or
    /// an enum of `#[derive(R8)]`: a variant by its name, and another
    /// literal by its kind.
    pub fn not_value_of(ty: &str, l: &crate::ir::Literal) -> String {
        match l {
            crate::ir::Literal::Variant { name, .. } => {
                format!("the variant `{name}` is no value of `{ty}`")
            }
            other => format!("{} is no value of `{ty}`", other.kind()),
        }
    }

    /// The refusal of the newtype variant `variant`, whose value is no record.
    pub fn variant_wraps_struct(variant: &str) -> String {
        format!("variant `{variant}` wraps a struct")
    }

    /// The refusal of `NA` in a buffer of logicals.
    pub fn logical_missing() -> String {
        "NA has no form in a type_vec(type_logical())".to_string()
    }

    /// The refusal of a holder of a kept R value, of the type `name`.
    pub fn stub_refusal(name: &str) -> String {
        format!("the value of a `{name}` is an R value, whose document R reads and writes")
    }
}
