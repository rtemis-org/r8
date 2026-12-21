//! `Field`: a field type of a Rust-stored struct, with its conversions from
//! and to R, and the memory Rust owns for it; and `Encode` for [`Buffer`], its declaration and JSON form. A
//! Rust-stored type is a field type, whose R value is a value of the type.

use rtemis_r8::derive::{Bytes, Encode, refusal};
use rtemis_r8::diagnostic::messages::services::{TypeMismatch, TypeRead};
use rtemis_r8::ir::{FieldType, Literal};
use serde_json::Value;

use crate::api::{self, Check, Error, Lent, Result};
use crate::buffer::{Buffer, Element, Logical};
use crate::call::{Receiver, rust_value};
use crate::reader::{Node, Reader};
use crate::rust_stored::RustStored;
use crate::sys::{self, SEXP};

/// A field type of a Rust-stored struct. R8 validates a field and converts
/// it to its stored form before `from_r` reads it, so `from_r` checks only
/// what Rust needs.
#[diagnostic::on_unimplemented(
    message = "`{Self}` is not a field type of a Rust-stored type",
    note = "a field is a `bool`, an `i32`, an `f64`, a `String`, a `Buffer`, a Rust-stored type that is `Clone`, a `SubtypeValue`, an `ImplementorValue`, or an `Option` of one"
)]
pub trait Field: Clone + Send + Sync + 'static {
    /// The field from its R value in its stored form.
    ///
    /// # Safety
    ///
    /// On R's main thread, with a valid `x`.
    unsafe fn from_r(x: SEXP) -> Result<Self>;
    /// The field from the node of a value R8 has read from a document and
    /// validated.
    fn from_node<'a>(r: &Reader<'a>, n: Node<'a>) -> Result<Self>;
    /// The field as an R value; `owner` keeps the struct's state alive, for
    /// a view of its memory.
    fn to_r(&self, owner: SEXP) -> Result<SEXP>;
    /// The memory Rust owns for the field beyond its inline size.
    fn owned_bytes(&self) -> usize {
        0
    }
    /// Builds the field's R value when it holds another value than the one
    /// it was read with ([`crate::RustStoredStruct::settle()`]).
    fn settle(&self) -> Result<()> {
        Ok(())
    }
    /// R's form of the field's absent value, the `None` of an `Option` of
    /// it: the typed `NA` of a scalar, and `NULL` of another field.
    /// spec: R8/class-system#values-in-r
    fn missing_r() -> Result<SEXP> {
        Ok(unsafe { sys::R_NilValue })
    }
    /// Whether the field is one value of a scalar type, whose absent value
    /// R holds as its typed `NA`.
    const SCALAR: bool = false;
}

/// Whether `x` is R's missing value of one value: a vector of length 1 whose
/// element is `NA`, of a logical, an integer, a double, or a character vector.
///
/// # Safety
///
/// On R's main thread, with a valid `x`.
pub(crate) unsafe fn missing_one(x: SEXP) -> bool {
    if unsafe { sys::Rf_xlength(x) } != 1 {
        return false;
    }
    match unsafe { sys::TYPEOF(x) } {
        sys::LGLSXP => unsafe { sys::LOGICAL_ELT(x, 0) == sys::R_NaInt },
        sys::INTSXP => unsafe { sys::INTEGER_ELT(x, 0) == sys::R_NaInt },
        sys::REALSXP => rtemis_r8::access::is_na_real(unsafe { sys::REAL_ELT(x, 0) }),
        sys::STRSXP => unsafe { sys::STRING_ELT(x, 0) == sys::R_NaString },
        _ => false,
    }
}

/// An R object allocated through `R8Api.protect`.
fn alloc<F: Fn() -> SEXP>(f: &F) -> Result<SEXP> {
    api::protect(f).map_err(api::Jumped::into_error)
}

/// `x`, `t` -> `()` where `x` is an R vector of the type `t` and length 1,
/// otherwise `type_mismatch` of the form `"scalar"`, which the core words.
/// spec: R8/cleanup#the-catalog
fn scalar(x: SEXP, t: std::ffi::c_int) -> Result<()> {
    let length = unsafe { sys::Rf_xlength(x) };
    if unsafe { sys::TYPEOF(x) } != t || length != 1 {
        return Err(api::worded(&TypeMismatch {
            reads: TypeRead::Scalar,
            service: None,
            type_name: Some(sys::type_name(t)),
            held: Some(sys::type_name(unsafe { sys::TYPEOF(x) })),
            length: Some(length as u64),
        }));
    }
    Ok(())
}

impl Field for f64 {
    const SCALAR: bool = true;
    fn missing_r() -> Result<SEXP> {
        alloc(&|| unsafe { sys::Rf_ScalarReal(sys::R_NaReal) })
    }
    unsafe fn from_r(x: SEXP) -> Result<Self> {
        scalar(x, sys::REALSXP)?;
        Ok(unsafe { sys::REAL_ELT(x, 0) })
    }
    fn from_node<'a>(r: &Reader<'a>, n: Node<'a>) -> Result<Self> {
        r.number(n)
    }
    fn to_r(&self, _owner: SEXP) -> Result<SEXP> {
        let v = *self;
        alloc(&|| unsafe { sys::Rf_ScalarReal(v) })
    }
}

impl Field for i32 {
    const SCALAR: bool = true;
    fn missing_r() -> Result<SEXP> {
        alloc(&|| unsafe { sys::Rf_ScalarInteger(sys::R_NaInt) })
    }
    unsafe fn from_r(x: SEXP) -> Result<Self> {
        scalar(x, sys::INTSXP)?;
        Ok(unsafe { sys::INTEGER_ELT(x, 0) })
    }
    fn from_node<'a>(r: &Reader<'a>, n: Node<'a>) -> Result<Self> {
        if r.is_none(n) {
            return Ok(i32::MIN);
        }
        let x = r.number(n)?;
        if x.fract() == 0.0 && (-2147483647.0..=2147483647.0).contains(&x) {
            Ok(x as i32)
        } else {
            // R8 validates the document against the field's type, whose
            // integers are whole and in R's range.
            Err(api::internal(Check::Lent(Lent::Integer)))
        }
    }
    fn to_r(&self, _owner: SEXP) -> Result<SEXP> {
        let v = *self;
        alloc(&|| unsafe { sys::Rf_ScalarInteger(v) })
    }
}

impl Field for bool {
    const SCALAR: bool = true;
    fn missing_r() -> Result<SEXP> {
        alloc(&|| unsafe { sys::Rf_ScalarLogical(sys::R_NaInt) })
    }
    unsafe fn from_r(x: SEXP) -> Result<Self> {
        scalar(x, sys::LGLSXP)?;
        Logical(unsafe { sys::LOGICAL_ELT(x, 0) })
            .get()
            .ok_or_else(|| Error::new("na_value", "the logical is NA"))
    }
    fn from_node<'a>(r: &Reader<'a>, n: Node<'a>) -> Result<Self> {
        match r.logical(n)? {
            0 => Ok(false),
            1 => Ok(true),
            _ => Err(Error::new("na_value", "the logical is NA")),
        }
    }
    fn to_r(&self, _owner: SEXP) -> Result<SEXP> {
        let v = i32::from(*self);
        alloc(&|| unsafe { sys::Rf_ScalarLogical(v) })
    }
}

impl Field for String {
    const SCALAR: bool = true;
    fn missing_r() -> Result<SEXP> {
        alloc(&|| unsafe {
            let v = sys::Rf_protect(sys::Rf_allocVector(sys::STRSXP, 1));
            sys::SET_STRING_ELT(v, 0, sys::R_NaString);
            sys::Rf_unprotect(1);
            v
        })
    }
    unsafe fn from_r(x: SEXP) -> Result<Self> {
        scalar(x, sys::STRSXP)?;
        let c = unsafe { sys::STRING_ELT(x, 0) };
        if c == unsafe { sys::R_NaString } {
            return Err(Error::new("na_value", "the string is NA"));
        }
        let p = unsafe { sys::Rf_translateCharUTF8(c) };
        Ok(unsafe { std::ffi::CStr::from_ptr(p) }
            .to_string_lossy()
            .into_owned())
    }
    fn from_node<'a>(r: &Reader<'a>, n: Node<'a>) -> Result<Self> {
        r.string(n).map(str::to_string)
    }
    fn to_r(&self, _owner: SEXP) -> Result<SEXP> {
        let s: &str = self;
        let n = i32::try_from(s.len()).map_err(|_| api::string_length_exceeded(s.len()))?;
        alloc(&|| unsafe {
            let v = sys::Rf_protect(sys::Rf_allocVector(sys::STRSXP, 1));
            sys::SET_STRING_ELT(
                v,
                0,
                sys::Rf_mkCharLenCE(s.as_ptr().cast(), n, sys::CE_UTF8),
            );
            sys::Rf_unprotect(1);
            v
        })
    }
    fn owned_bytes(&self) -> usize {
        self.capacity()
    }
}

impl<T: Field> Field for Option<T> {
    unsafe fn from_r(x: SEXP) -> Result<Self> {
        if x == unsafe { sys::R_NilValue } || (T::SCALAR && unsafe { missing_one(x) }) {
            return Ok(None);
        }
        unsafe { T::from_r(x) }.map(Some)
    }
    fn from_node<'a>(r: &Reader<'a>, n: Node<'a>) -> Result<Self> {
        if r.is_none(n) {
            return Ok(None);
        }
        T::from_node(r, n).map(Some)
    }
    fn to_r(&self, owner: SEXP) -> Result<SEXP> {
        match self {
            Some(v) => v.to_r(owner),
            None => T::missing_r(),
        }
    }
    fn owned_bytes(&self) -> usize {
        self.as_ref().map_or(0, Field::owned_bytes)
    }
    fn settle(&self) -> Result<()> {
        self.as_ref().map_or(Ok(()), Field::settle)
    }
}

impl<T: Element> Field for Buffer<T> {
    unsafe fn from_r(x: SEXP) -> Result<Self> {
        unsafe { Buffer::from_r(x) }
    }
    fn from_node<'a>(r: &Reader<'a>, n: Node<'a>) -> Result<Self> {
        T::from_node(r, n).map(Buffer::from)
    }
    fn to_r(&self, owner: SEXP) -> Result<SEXP> {
        Buffer::to_r(self, owner)
    }
    fn owned_bytes(&self) -> usize {
        Buffer::owned_bytes(self)
    }
}

/// A value of a Rust-stored type `T` exactly, which the holding value owns; its
/// R value is another value of `T`.
impl<T: RustStored + Clone> Field for T {
    unsafe fn from_r(x: SEXP) -> Result<Self> {
        match unsafe { Receiver::<T>::from_named_arg(x, "value") }? {
            Receiver::Borrowed(t) => Ok(t.clone()),
            Receiver::Built(t) => Ok(t),
        }
    }
    fn from_node<'a>(r: &Reader<'a>, n: Node<'a>) -> Result<Self> {
        <T as RustStored>::from_node(r, n)
    }
    fn to_r(&self, _owner: SEXP) -> Result<SEXP> {
        rust_value(self.clone()).map_err(api::Jumped::into_error)
    }
    fn owned_bytes(&self) -> usize {
        self.heap_bytes()
    }
    fn settle(&self) -> Result<()> {
        self.settle_fields()
    }
}

/// The declaration, JSON form, and typed form of a [`Buffer`]'s elements,
/// which `Encode` for the buffer uses for documents.
pub trait ElementType: Element {
    /// The buffer's field type.
    fn buffer_type() -> FieldType;
    /// The buffer's JSON form.
    fn encode_all(items: &[Self]) -> std::result::Result<Value, String>;
    /// The buffer from its JSON form.
    fn decode_all(v: &Value) -> std::result::Result<Vec<Self>, String>;
    /// The buffer as a literal of [`buffer_type`](ElementType::buffer_type).
    fn to_literal_all(items: &[Self]) -> std::result::Result<Literal, String>;
    /// The buffer from a literal of its type that validation accepted.
    fn from_literal_all(l: &Literal) -> std::result::Result<Vec<Self>, String>;
}

macro_rules! vec_element {
    ($t:ty) => {
        impl ElementType for $t {
            fn buffer_type() -> FieldType {
                <Vec<$t> as Encode>::field_type()
            }
            fn encode_all(items: &[Self]) -> std::result::Result<Value, String> {
                items.to_vec().encode()
            }
            fn decode_all(v: &Value) -> std::result::Result<Vec<Self>, String> {
                <Vec<$t> as Encode>::decode(v)
            }
            fn to_literal_all(items: &[Self]) -> std::result::Result<Literal, String> {
                items
                    .iter()
                    .map(Encode::to_literal)
                    .collect::<std::result::Result<Box<[_]>, _>>()
                    .map(Literal::List)
            }
            fn from_literal_all(l: &Literal) -> std::result::Result<Vec<Self>, String> {
                <Vec<$t> as Encode>::from_literal(l)
            }
        }
    };
}
vec_element!(f64);
vec_element!(i32);

impl ElementType for Logical {
    fn buffer_type() -> FieldType {
        <Vec<bool> as Encode>::field_type()
    }
    fn encode_all(items: &[Self]) -> std::result::Result<Value, String> {
        items
            .iter()
            .map(|l| {
                l.get()
                    .map(Value::Bool)
                    .ok_or_else(refusal::logical_missing)
            })
            .collect::<std::result::Result<Vec<_>, _>>()
            .map(Value::Array)
    }
    fn decode_all(v: &Value) -> std::result::Result<Vec<Self>, String> {
        Ok(<Vec<bool> as Encode>::decode(v)?
            .into_iter()
            .map(Logical::from)
            .collect())
    }
    /// A list of logicals; `NA` is refused, since a `type_vec(type_logical())`
    /// holds none.
    fn to_literal_all(items: &[Self]) -> std::result::Result<Literal, String> {
        items
            .iter()
            .map(|l| {
                l.get()
                    .map(Literal::Logical)
                    .ok_or_else(refusal::logical_missing)
            })
            .collect::<std::result::Result<Box<[_]>, _>>()
            .map(Literal::List)
    }
    fn from_literal_all(l: &Literal) -> std::result::Result<Vec<Self>, String> {
        Ok(<Vec<bool> as Encode>::from_literal(l)?
            .into_iter()
            .map(Logical::from)
            .collect())
    }
}

impl ElementType for u8 {
    fn buffer_type() -> FieldType {
        <Bytes as Encode>::field_type()
    }
    fn encode_all(items: &[Self]) -> std::result::Result<Value, String> {
        Bytes(items.to_vec()).encode()
    }
    fn decode_all(v: &Value) -> std::result::Result<Vec<Self>, String> {
        Ok(<Bytes as Encode>::decode(v)?.0)
    }
    /// Raw bytes, as [`Bytes`] gives them, distinct from a `Vec<u8>`'s list
    /// of integers.
    fn to_literal_all(items: &[Self]) -> std::result::Result<Literal, String> {
        Ok(Literal::Raw(items.into()))
    }
    fn from_literal_all(l: &Literal) -> std::result::Result<Vec<Self>, String> {
        Ok(<Bytes as Encode>::from_literal(l)?.0)
    }
}

impl<T: ElementType> Encode for Buffer<T> {
    fn field_type() -> FieldType {
        T::buffer_type()
    }
    fn encode(&self) -> std::result::Result<Value, String> {
        T::encode_all(self)
    }
    fn decode(v: &Value) -> std::result::Result<Self, String> {
        T::decode_all(v).map(Buffer::from)
    }
    fn to_literal(&self) -> std::result::Result<Literal, String> {
        T::to_literal_all(self)
    }
    fn from_literal(l: &Literal) -> std::result::Result<Self, String> {
        T::from_literal_all(l).map(Buffer::from)
    }
}

#[cfg(test)]
mod tests {
    use rtemis_r8::access::Json;
    use rtemis_r8::rules::NoLookup;

    use super::*;

    /// The typed form of `items` equals the literal of their JSON form, and
    /// reads back as the items. A `Buffer`'s `Encode` passes its elements
    /// to these functions.
    fn same_forms<T: ElementType + PartialEq + std::fmt::Debug>(items: Vec<T>) {
        let json = T::encode_all(&items).unwrap();
        let l = T::to_literal_all(&items).unwrap();
        let of = Literal::of(Json::new(&json), &T::buffer_type(), &NoLookup).unwrap();
        assert_eq!(l, of);
        assert_eq!(T::from_literal_all(&l).unwrap(), items);
    }

    #[test]
    fn a_buffer_s_typed_form_is_its_json_form() {
        same_forms(vec![1.5, -0.25, 3.0]);
        same_forms(vec![i32::MAX, -i32::MAX, 0]);
        same_forms(vec![Logical::from(true), Logical::from(false)]);
        same_forms(vec![0u8, 255]);
        same_forms(Vec::<f64>::new());
        // Bytes are raw, apart from a `Vec<u8>`'s list of integers.
        assert_eq!(
            u8::to_literal_all(&[1, 2]),
            Ok(Literal::Raw(Box::new([1, 2])))
        );
        assert!(matches!(vec![1u8, 2].to_literal(), Ok(Literal::List(_))));
    }

    #[test]
    fn a_logical_buffer_refuses_na_in_both_forms() {
        let items = [Logical::from(true), Logical::NA];
        assert_eq!(
            Logical::encode_all(&items).unwrap_err(),
            refusal::logical_missing()
        );
        assert_eq!(
            Logical::to_literal_all(&items).unwrap_err(),
            refusal::logical_missing()
        );
        assert_eq!(
            refusal::logical_missing(),
            "NA has no form in a type_vec(type_logical())"
        );
    }
}
