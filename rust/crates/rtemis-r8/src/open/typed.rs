//! The typed holders: [`TypedSubtypeOf`] and [`TypedImplementorOf`] hold a
//! value of a type that the crate does not know as typed literals, beside
//! [`SubtypeOf`] and [`ImplementorOf`], which hold it in its JSON form. Each
//! converts from the holder of the JSON form under its declarations
//! (`from_holder()`), so that the tests compare the two on every holder.
//! spec: R8/class-system#types-declared-in-rust

use std::fmt;
use std::marker::PhantomData;

use super::{ImplementorOf, SubtypeOf, TraitObject, implementor_type, read_declaration};
use crate::derive::{Encode, Extensible, R8, StructMembers, Subtype};
use crate::identity::Digest;
use crate::ir::{FieldType, Literal};
use crate::name::QualifiedName;
use crate::rules::TypeLookup;
use crate::validate::ValueError;

/// The members of a record, each with its literal.
type Members = Vec<(Box<str>, Literal)>;

/// The literal of `value`, a holder's value in its JSON form, as a value of
/// `ft` under `types`, read as a document's value is read: an implementor of
/// the trait `tagged` named by the trait's tag member, and a table or a
/// sparse matrix within it `holder_unsupported`.
fn held_literal<T: Encode>(
    value: &T,
    ft: &FieldType,
    tagged: Option<&QualifiedName>,
    types: &dyn TypeLookup,
) -> Result<Literal, Vec<ValueError>> {
    let mut v = value
        .encode()
        .map_err(|e| vec![crate::derive::encode_error(e)])?;
    if let Some(tr) = tagged {
        super::implementor(&mut v, tr, types, super::Form::Tags);
    }
    Literal::of_held(crate::access::Json::new(&v), ft, types)
        .map_err(|e| vec![crate::derive::read_error(&e)])
}

/// The members of `l`, a held value's literal, and its type's name.
fn concrete(l: &Literal) -> Result<(&QualifiedName, &Literal), String> {
    match l {
        Literal::Concrete { ty, value } => Ok((ty, value)),
        other => Err(format!(
            "a held value is a value of a named type, not {}",
            other.kind()
        )),
    }
}

/// The candidate of [`SubtypeOf`]: a value of `P` or of a struct that
/// extends it, held as the value of `P` and the typed members that `P` does
/// not declare, in the held type's declared order.
#[doc(hidden)]
#[derive(Debug, Clone)]
pub struct TypedSubtypeOf<P: Extensible> {
    name: QualifiedName,
    base: P,
    rest: Members,
    /// The declaration hash of the value's type in the declarations that a
    /// document was read with; `None` for a holder made in Rust.
    declaration: Option<Digest>,
}

impl<P: Extensible + PartialEq> PartialEq for TypedSubtypeOf<P> {
    /// The same type, value of `P`, and members; the declaration that a
    /// document was read with is not a part of the value.
    fn eq(&self, other: &Self) -> bool {
        self.name == other.name && self.base == other.base && self.rest == other.rest
    }
}

impl<P: Extensible> TypedSubtypeOf<P> {
    /// The holder of `value`; an `Err` for a value outside R8's domain
    /// ([`Encode::to_literal`]).
    pub fn new<T: R8 + Subtype<P>>(value: &T) -> Result<Self, String> {
        let Literal::Record(members) = value.to_literal()? else {
            return Err(format!("`{}` is not a struct", T::NAME));
        };
        let base = value.upcast().clone();
        let rest = rest_of(&base, members.into_vec())?;
        Ok(TypedSubtypeOf {
            name: T::qualified_name(),
            base,
            rest,
            declaration: None,
        })
    }

    /// The holder of the value that `holder` holds, converted under `types`,
    /// the declarations it was read or is written with; a table or a sparse
    /// matrix within it is `holder_unsupported`.
    pub fn from_holder(
        holder: &SubtypeOf<P>,
        types: &dyn TypeLookup,
    ) -> Result<Self, Vec<ValueError>> {
        let l = held_literal(holder, &Self::field_type(), None, types)?;
        super::reading(types, || Self::from_literal(&l))
            .map_err(|e| vec![crate::derive::encode_error(e)])
    }

    /// The qualified name of the value's type.
    pub fn type_name(&self) -> &QualifiedName {
        &self.name
    }

    /// The literal of the value: its type's name and its record, the
    /// members of `P` first, then the others in declared order.
    pub fn to_literal(&self) -> Result<Literal, String> {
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
    pub fn from_literal(l: &Literal) -> Result<Self, String> {
        let (ty, value) = concrete(l)?;
        let Literal::Record(members) = value else {
            return Err(format!("the value of `{ty}` is not a record"));
        };
        let base = P::from_members(members, &[])?;
        let rest = rest_of(&base, members.to_vec())?;
        Ok(TypedSubtypeOf {
            name: ty.clone(),
            base,
            rest,
            declaration: read_declaration(ty),
        })
    }

    /// The field type, `subtype(P)`.
    pub fn field_type() -> FieldType {
        FieldType::Subtype {
            of: P::qualified_name(),
        }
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
        let Literal::Concrete { value, .. } = self.to_literal()? else {
            unreachable!("to_literal() gives a value of a named type")
        };
        T::from_literal(&value).map(Some)
    }
}

/// The members of `members` that `base`, a value of `P`, does not declare,
/// in their order.
fn rest_of<P: StructMembers>(base: &P, mut members: Members) -> Result<Members, String> {
    let own = base.members_to_literal(&[])?;
    members.retain(|(k, _)| !own.iter().any(|(n, _)| n == k));
    Ok(members)
}

impl<P: Extensible + Subtype<Q>, Q> Subtype<Q> for TypedSubtypeOf<P> {
    fn upcast(&self) -> &Q {
        self.base.upcast()
    }
    fn with_upcast(&self, value: Q) -> Self {
        TypedSubtypeOf {
            name: self.name.clone(),
            base: self.base.with_upcast(value),
            rest: self.rest.clone(),
            declaration: self.declaration,
        }
    }
}

/// The candidate of [`ImplementorOf`]: a value of any implementor of the
/// trait that `D` names, held as its literal, a value of its named type.
#[doc(hidden)]
pub struct TypedImplementorOf<D: TraitObject + ?Sized> {
    /// A [`Literal::Concrete`].
    held: Literal,
    of: PhantomData<fn() -> Box<D>>,
}

impl<D: TraitObject + ?Sized> TypedImplementorOf<D> {
    /// The holder of `value`; an `Err` for a value outside R8's domain
    /// ([`Encode::to_literal`]).
    pub fn new<T: R8>(value: &T) -> Result<Self, String> {
        Ok(Self::of(Literal::Concrete {
            ty: T::qualified_name(),
            value: Box::new(value.to_literal()?),
        }))
    }

    fn of(held: Literal) -> Self {
        TypedImplementorOf {
            held,
            of: PhantomData,
        }
    }

    /// The holder of the value that `holder` holds, converted under `types`,
    /// as [`TypedSubtypeOf::from_holder`] converts.
    pub fn from_holder(
        holder: &ImplementorOf<D>,
        types: &dyn TypeLookup,
    ) -> Result<Self, Vec<ValueError>> {
        let tr = super::trait_name::<D>();
        let l = held_literal(holder, &Self::field_type(), Some(&tr), types)?;
        Self::from_literal(&l).map_err(|e| vec![crate::derive::encode_error(e)])
    }

    /// The qualified name of the value's type.
    pub fn type_name(&self) -> &QualifiedName {
        concrete(&self.held)
            .expect("the holder holds a value of a named type")
            .0
    }

    /// The literal of the value.
    pub fn to_literal(&self) -> Result<Literal, String> {
        Ok(self.held.clone())
    }

    /// The holder of `l`, a literal of `dyn(Trait)` that validation accepted.
    pub fn from_literal(l: &Literal) -> Result<Self, String> {
        concrete(l)?;
        Ok(Self::of(l.clone()))
    }

    /// The field type, `dyn(Trait)`.
    pub fn field_type() -> FieldType {
        implementor_type::<D>()
    }

    /// The value as a `T`, when its type is `T`; an `Err` for a value that
    /// `T` does not read.
    pub fn downcast<T: R8>(&self) -> Result<Option<T>, String> {
        let (ty, value) = concrete(&self.held)?;
        if ty.to_string() != T::NAME {
            return Ok(None);
        }
        T::from_literal(value).map(Some)
    }
}

impl<D: TraitObject + ?Sized> Clone for TypedImplementorOf<D> {
    fn clone(&self) -> Self {
        Self::of(self.held.clone())
    }
}

impl<D: TraitObject + ?Sized> PartialEq for TypedImplementorOf<D> {
    fn eq(&self, other: &Self) -> bool {
        self.held == other.held
    }
}

impl<D: TraitObject + ?Sized> fmt::Debug for TypedImplementorOf<D> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("TypedImplementorOf")
            .field("held", &self.held)
            .finish()
    }
}
