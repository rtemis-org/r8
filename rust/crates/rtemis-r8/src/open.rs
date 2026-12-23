//! Open fields of derived types: [`SubtypeOf`], a field of any struct that
//! extends another, `subtype(P)`, and [`ImplementorOf`], a field of any
//! implementor of a trait, `dyn(Trait)`. A holder keeps the whole value as
//! typed literals, of a type that the crate does not know too. A holder
//! holds no table and no sparse matrix: the read of a document refuses one
//! within a held value as `holder_member_type_unsupported`.
//! spec: R8/class-system#types-declared-in-rust

use std::any::TypeId;
use std::collections::HashMap;
use std::fmt;
use std::marker::PhantomData;
use std::sync::{Arc, Mutex, OnceLock};

use crate::compiled::Snapshot;

use crate::derive::{Extensible, FieldValue, R8, StructMembers, Subtype};
use crate::identity::Digest;
use crate::ir::{FieldType, Literal};
use crate::name::QualifiedName;
use crate::rules::{DocumentSet, TypeLookup};

/// The members of a record, each with its literal.
type Members = Vec<(Box<str>, Literal)>;

/// The type's name and the value of `l`, a held value's literal.
fn concrete(l: &Literal) -> Result<(&QualifiedName, &Literal), String> {
    match l {
        Literal::Concrete { ty, value } => Ok((ty, value)),
        other => Err(format!(
            "a held value is a value of a named type, not {}",
            other.kind()
        )),
    }
}

/// The declarations of `T` with their compiled types, made once for each
/// Rust type of a holder's constructor: `T::declarations()` is fixed by the
/// type's code.
fn own_types<T: R8 + 'static>() -> Arc<Snapshot> {
    static OWN: OnceLock<Mutex<HashMap<TypeId, Arc<Snapshot>>>> = OnceLock::new();
    let own = OWN.get_or_init(Default::default);
    let key = TypeId::of::<T>();
    if let Some(s) = own.lock().unwrap_or_else(|e| e.into_inner()).get(&key) {
        return Arc::clone(s);
    }
    let made = Arc::new(Snapshot::new(Arc::new(T::declarations())));
    let mut own = own.lock().unwrap_or_else(|e| e.into_inner());
    Arc::clone(own.entry(key).or_insert(made))
}

/// The literal of `value`, validated against `T`'s own declarations
/// ([`own_types`]): a holder's constructor refuses what a document of `T`
/// refuses, such as a double that is not finite or a broken rule, with the
/// first error ([`crate::derive::refusal::invalid_value_refusal`]). A holder
/// within `value` can hold a type that `T`'s declarations do not reach, so
/// `unknown_type` and `not_implementor` are left to the write of the
/// document, under the declarations that hold its types.
/// spec: R8/class-system#types-declared-in-rust
fn valid_literal<T: R8 + 'static>(value: &T) -> Result<Literal, String> {
    let l = value.to_literal()?;
    let types = own_types::<T>();
    let errors = crate::validate::validate_access(
        crate::ir::LiteralRef::new(&l),
        &T::qualified_name(),
        &*types,
        &mut crate::validate::RuleCache::new(),
    );
    let held =
        |e: &crate::validate::ValueError| matches!(e.code, "unknown_type" | "not_implementor");
    match errors.into_iter().find(|e| !held(e)) {
        None => Ok(l),
        Some(e) => Err(crate::derive::refusal::invalid_value_refusal(&e)),
    }
}

/// A field of `P` or of any struct that extends it, `subtype(P)`.
///
/// The holder keeps a value of a type that the crate does not know: the
/// value of `P` and the typed members that `P` does not declare, in the held
/// type's declared order, written unchanged. The value's fields that `P`
/// declares are the value
/// of `P` ([`Subtype::upcast`]), so the holder implements the interface
/// traits of `P` and its ancestors: an accessor per field, `to_p()`, and
/// `with_p(value)`.
///
/// A document's declarations are those that `T::declarations()` reaches,
/// `P` among them. [`R8::to_document_in`] and [`R8::from_document_in`] take
/// the declarations of the structs that extend `P`.
#[cfg_attr(
    feature = "macros",
    doc = r##"

```
use rtemis_r8::R8;
use rtemis_r8::derive::{FieldValue, R8 as _, SubtypeOf};

/// A numeric range.
#[derive(R8, Clone)]
#[r8(namespace = "demo", version = 1, extensible)]
pub struct Range {
    pub lo: f64,
    pub hi: f64,
}

/// A labeled range.
#[derive(R8, Clone)]
#[r8(namespace = "demo", version = 1)]
pub struct Window {
    #[r8(extends)]
    pub base: Range,
    pub label: String,
}

/// An axis over any range.
#[derive(R8, Clone)]
#[r8(namespace = "demo", version = 1)]
pub struct Axis {
    pub range: SubtypeOf<Range>,
}

let window = Window { base: Range { lo: 0.0, hi: 4.0 }, label: "w".into() };
let axis = Axis { range: SubtypeOf::new(&window)? };

// The fields of `Range`, and the value of a type that the crate knows.
assert_eq!(*axis.range.hi(), 4.0);
let held: Option<Window> = axis.range.downcast()?;
assert_eq!(held.unwrap().label, "w");

// The declarations of `Axis`, and that of `Window`, which extends `Range`.
let mut types = Axis::declarations();
Window::register(&mut types);
let text = axis.to_document_in(&types).unwrap();
let read = Axis::from_document_in(&text, &types).unwrap();
assert_eq!(read.range.type_name().to_string(), "demo::Window");
# Ok::<(), String>(())
```
"##
)]
#[derive(Debug, Clone)]
pub struct SubtypeOf<P: Extensible> {
    name: QualifiedName,
    base: P,
    rest: Members,
    /// The declaration hash of the value's type in the declarations that a
    /// document was read with; `None` for a holder made in Rust.
    declaration: Option<Digest>,
}

impl<P: Extensible + PartialEq> PartialEq for SubtypeOf<P> {
    /// The same type, value of `P`, and members; the declaration that a
    /// document was read with is not a part of the value.
    fn eq(&self, other: &Self) -> bool {
        self.name == other.name && self.base == other.base && self.rest == other.rest
    }
}

thread_local! {
    /// The declarations that the current read of a document validated the
    /// value with ([`reading`]).
    static READING: std::cell::Cell<Option<*const (dyn TypeLookup + 'static)>> =
        const { std::cell::Cell::new(None) };
}

/// Runs `f`, the decoding of a document that `types` validated, so that a
/// [`SubtypeOf`] records the declaration of its value's type in `types`.
pub(crate) fn reading<T>(types: &dyn TypeLookup, f: impl FnOnce() -> T) -> T {
    // The pointer lives for the call of `f`, and the cell is restored after.
    let p: *const (dyn TypeLookup + '_) = types;
    let p: *const (dyn TypeLookup + 'static) = unsafe { std::mem::transmute(p) };
    let before = READING.with(|c| c.replace(Some(p)));
    struct Restore(Option<*const (dyn TypeLookup + 'static)>);
    impl Drop for Restore {
        fn drop(&mut self) {
            READING.with(|c| c.set(self.0));
        }
    }
    let _restore = Restore(before);
    f()
}

/// The declaration hash of `name` in the declarations of the current read.
fn read_declaration(name: &QualifiedName) -> Option<crate::identity::Digest> {
    let p = READING.with(|c| c.get())?;
    // SAFETY: `reading()` keeps the lookup alive while the cell holds it.
    let types = unsafe { &*p };
    types
        .find(name)
        .map(|_| crate::identity::declaration_hash(name, types))
}

impl<P: Extensible> SubtypeOf<P> {
    /// The holder of `value`; an `Err` for a value that a document of `T`
    /// refuses.
    pub fn new<T: R8 + Subtype<P> + 'static>(value: &T) -> Result<Self, String> {
        let Literal::Record(members) = valid_literal(value)? else {
            return Err(format!("`{}` is not a struct", T::NAME));
        };
        let base = value.upcast().clone();
        let rest = rest_of(&base, members.into_vec())?;
        Ok(SubtypeOf {
            name: T::qualified_name(),
            base,
            rest,
            declaration: None,
        })
    }

    /// The qualified name of the value's type.
    pub fn type_name(&self) -> &QualifiedName {
        &self.name
    }

    /// The literal of the value: its type's name and its record, the
    /// members of `P` first, then the others in declared order.
    fn literal(&self) -> Result<Literal, String> {
        let mut members = self.base.members_to_literal(&[])?;
        members.extend(self.rest.iter().cloned());
        Ok(Literal::Concrete {
            ty: self.name.clone(),
            value: Box::new(Literal::Record(members.into_boxed_slice())),
        })
    }

    /// The holder of `l`, a literal of `subtype(P)` that validation
    /// accepted; inside a read, with the declaration of its type that the
    /// read holds.
    fn of_literal(l: Literal) -> Result<Self, String> {
        concrete(&l)?;
        let Literal::Concrete { ty, value } = l else {
            unreachable!("concrete() admits a value of a named type alone")
        };
        let Literal::Record(mut members) = *value else {
            return Err(format!("the value of `{ty}` is not a record"));
        };
        let base = P::from_members(&mut members, &[])?;
        // The members that the base took hold `Literal::Null`, and `rest_of()`
        // removes them by name.
        let rest = rest_of(&base, members.into_vec())?;
        let declaration = read_declaration(&ty);
        Ok(SubtypeOf {
            name: ty,
            base,
            rest,
            declaration,
        })
    }

    /// The value as a `T`, when its type is `T` exactly; an `Err` for a value
    /// that `T` does not read, and for a value made under another
    /// declaration of `T`, the sentence of `declaration_changed` with its
    /// code.
    pub fn downcast<T: R8 + Subtype<P>>(&self) -> Result<Option<T>, String> {
        if self.name.to_string() != T::NAME {
            return Ok(None);
        }
        if let Some(read) = &self.declaration {
            let own = crate::identity::declaration_hash(&self.name, &T::declarations());
            if *read != own {
                return Err(format!(
                    "The value is made under another declaration of `{}` than the one this code is compiled with. [declaration_changed]",
                    self.name
                ));
            }
        }
        let Literal::Concrete { value, .. } = self.literal()? else {
            unreachable!("to_literal() gives a value of a named type")
        };
        T::from_literal(*value).map(Some)
    }
}

/// The members of `members` that `base`, a value of `P`, does not declare,
/// in their order.
fn rest_of<P: StructMembers>(base: &P, mut members: Members) -> Result<Members, String> {
    let own = base.members_to_literal(&[])?;
    let index = crate::name_index::NameIndex::new(own.len());
    members.retain(|(k, _)| index.find(k, |i| &own[i].0) == crate::name_index::Found::Absent);
    Ok(members)
}

impl<P: Extensible + Subtype<Q>, Q> Subtype<Q> for SubtypeOf<P> {
    fn upcast(&self) -> &Q {
        self.base.upcast()
    }
    fn with_upcast(&self, value: Q) -> Self {
        SubtypeOf {
            name: self.name.clone(),
            base: self.base.with_upcast(value),
            rest: self.rest.clone(),
            declaration: self.declaration,
        }
    }
}

/// A Rust trait that stands for an R8 trait in the type of an open field,
/// `dyn Shape`. `#[r8::methods(trait = "ns::Shape", dyn)]` of
/// `rtemis-r8-api` implements it; a crate without it writes the name of a
/// trait that another one declares:
///
/// ```
/// pub trait Shape {}
///
/// impl rtemis_r8::derive::TraitObject for dyn Shape {
///     const NAME: &'static str = "demo::Shape";
/// }
/// ```
#[diagnostic::on_unimplemented(
    message = "`{Self}` does not name an R8 trait",
    note = "`#[r8::methods(trait = \"ns::Trait\", dyn)]` on the trait, or `impl rtemis_r8::derive::TraitObject for dyn Trait`, names one"
)]
pub trait TraitObject {
    /// The trait's qualified name, `namespace::Trait`.
    const NAME: &'static str;
}

/// The qualified name of the R8 trait that `D` names.
///
/// # Panics
///
/// When the name is not a qualified name.
pub(crate) fn trait_name<D: TraitObject + ?Sized>() -> QualifiedName {
    QualifiedName::parse(D::NAME).unwrap_or_else(|e| panic!("the trait `{}`: {e}", D::NAME))
}

/// The field type `dyn(Trait)` of the trait that `D`, a trait object, names.
#[doc(hidden)]
pub fn implementor_type<D: TraitObject + ?Sized>() -> FieldType {
    FieldType::Dyn {
        r#trait: trait_name::<D>(),
    }
}

/// A field of any implementor of a trait, `dyn(Trait)`, written
/// `ImplementorOf<dyn Shape>` ([`TraitObject`]).
///
/// The holder keeps a value of a type that the crate does not know as its
/// literal, a value of its named type, written unchanged. A derived type's declarations hold no trait and no
/// impl, so a document is written and read with declarations that hold them
/// ([`R8::to_document_in`], [`R8::from_document_in`]), which decide whether the
/// value's type implements the trait.
pub struct ImplementorOf<D: TraitObject + ?Sized> {
    /// A [`Literal::Concrete`].
    held: Literal,
    of: PhantomData<fn() -> Box<D>>,
}

impl<D: TraitObject + ?Sized> ImplementorOf<D> {
    /// The holder of `value`; an `Err` for a value that a document of `T`
    /// refuses.
    pub fn new<T: R8 + 'static>(value: &T) -> Result<Self, String> {
        Ok(Self::of(Literal::Concrete {
            ty: T::qualified_name(),
            value: Box::new(valid_literal(value)?),
        }))
    }

    fn of(held: Literal) -> Self {
        ImplementorOf {
            held,
            of: PhantomData,
        }
    }

    /// The qualified name of the value's type.
    pub fn type_name(&self) -> &QualifiedName {
        concrete(&self.held)
            .expect("the holder holds a value of a named type")
            .0
    }

    /// The value as a `T`, when its type is `T`; an `Err` for a value that
    /// `T` does not read.
    pub fn downcast<T: R8>(&self) -> Result<Option<T>, String> {
        let (ty, value) = concrete(&self.held)?;
        if ty.to_string() != T::NAME {
            return Ok(None);
        }
        // `self` keeps its value, so the read takes a copy.
        T::from_literal(value.clone()).map(Some)
    }
}

impl<P: Extensible> FieldValue for SubtypeOf<P> {
    fn field_type() -> FieldType {
        FieldType::Subtype {
            of: P::qualified_name(),
        }
    }
    fn to_literal(&self) -> Result<Literal, String> {
        self.literal()
    }
    fn from_literal(l: Literal) -> Result<Self, String> {
        Self::of_literal(l)
    }
    fn register(set: &mut DocumentSet) {
        P::register(set);
    }
}

impl<D: TraitObject + ?Sized> FieldValue for ImplementorOf<D> {
    fn field_type() -> FieldType {
        implementor_type::<D>()
    }
    fn to_literal(&self) -> Result<Literal, String> {
        Ok(self.held.clone())
    }
    fn from_literal(l: Literal) -> Result<Self, String> {
        concrete(&l)?;
        Ok(Self::of(l))
    }
}

impl<D: TraitObject + ?Sized> Clone for ImplementorOf<D> {
    fn clone(&self) -> Self {
        Self::of(self.held.clone())
    }
}

impl<D: TraitObject + ?Sized> PartialEq for ImplementorOf<D> {
    fn eq(&self, other: &Self) -> bool {
        self.held == other.held
    }
}

impl<D: TraitObject + ?Sized> fmt::Debug for ImplementorOf<D> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("ImplementorOf")
            .field("held", &self.held)
            .finish()
    }
}
