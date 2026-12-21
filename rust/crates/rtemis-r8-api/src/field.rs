//! `Field`: a field type of a Rust-stored struct, with its conversions from
//! and to R, and the memory Rust owns for it; and `FieldValue` for [`Buffer`], its declaration and typed form. A
//! Rust-stored type is a field type, whose R value is a value of the type.

use rtemis_r8::derive::{Bytes, FieldValue, refusal};
use rtemis_r8::diagnostic::messages::services::{TypeMismatch, TypeRead};
use rtemis_r8::ir::{FieldType, Literal};

use crate::api::{self, Check, Lent, Result};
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
            .ok_or_else(|| api::na_value(TypeRead::Scalar, "logical"))
    }
    fn from_node<'a>(r: &Reader<'a>, n: Node<'a>) -> Result<Self> {
        match r.logical(n)? {
            0 => Ok(false),
            1 => Ok(true),
            // A codec's misuse alone reaches `NA` here: R8 validates a
            // document before a codec reads it, and a required logical holds
            // no null.
            _ => Err(api::na_value(TypeRead::Scalar, "logical")),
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
            return Err(api::na_value(TypeRead::Scalar, "character"));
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

/// The declaration and the typed form of a [`Buffer`]'s elements,
/// which `FieldValue` for the buffer uses for documents.
pub trait ElementType: Element {
    /// The buffer's field type.
    fn buffer_type() -> FieldType;
    /// The buffer as a literal of [`buffer_type`](ElementType::buffer_type).
    fn slice_to_literal(items: &[Self]) -> std::result::Result<Literal, String>;
    /// The buffer from a literal of its type that validation accepted.
    fn vec_from_literal(l: &Literal) -> std::result::Result<Vec<Self>, String>;
}

macro_rules! vec_element {
    ($t:ty) => {
        impl ElementType for $t {
            fn buffer_type() -> FieldType {
                <Vec<$t> as FieldValue>::field_type()
            }
            fn slice_to_literal(items: &[Self]) -> std::result::Result<Literal, String> {
                items
                    .iter()
                    .map(FieldValue::to_literal)
                    .collect::<std::result::Result<Box<[_]>, _>>()
                    .map(Literal::List)
            }
            fn vec_from_literal(l: &Literal) -> std::result::Result<Vec<Self>, String> {
                <Vec<$t> as FieldValue>::from_literal(l)
            }
        }
    };
}
vec_element!(f64);
vec_element!(i32);

impl ElementType for Logical {
    fn buffer_type() -> FieldType {
        <Vec<bool> as FieldValue>::field_type()
    }
    /// A list of logicals; `NA` is refused, since a `type_vec(type_logical())`
    /// holds none.
    fn slice_to_literal(items: &[Self]) -> std::result::Result<Literal, String> {
        items
            .iter()
            .map(|l| {
                l.get()
                    .map(Literal::Logical)
                    .ok_or_else(refusal::na_logical_refusal)
            })
            .collect::<std::result::Result<Box<[_]>, _>>()
            .map(Literal::List)
    }
    fn vec_from_literal(l: &Literal) -> std::result::Result<Vec<Self>, String> {
        Ok(<Vec<bool> as FieldValue>::from_literal(l)?
            .into_iter()
            .map(Logical::from)
            .collect())
    }
}

impl ElementType for u8 {
    fn buffer_type() -> FieldType {
        <Bytes as FieldValue>::field_type()
    }
    /// Raw bytes, as [`Bytes`] gives them, distinct from a `Vec<u8>`'s list
    /// of integers.
    fn slice_to_literal(items: &[Self]) -> std::result::Result<Literal, String> {
        Ok(Literal::Raw(items.into()))
    }
    fn vec_from_literal(l: &Literal) -> std::result::Result<Vec<Self>, String> {
        Ok(<Bytes as FieldValue>::from_literal(l)?.0)
    }
}

impl<T: ElementType> FieldValue for Buffer<T> {
    fn field_type() -> FieldType {
        T::buffer_type()
    }
    fn to_literal(&self) -> std::result::Result<Literal, String> {
        T::slice_to_literal(self)
    }
    fn from_literal(l: &Literal) -> std::result::Result<Self, String> {
        T::vec_from_literal(l).map(Buffer::from)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A host that gives no values, for a reader whose reads are of plain
    /// nodes alone.
    struct NoValues;

    impl rtemis_r8::reader::HostValues for NoValues {
        fn value(
            &self,
            _: &rtemis_r8::tree::Tree,
            _: &FieldType,
        ) -> std::result::Result<sys::SEXP, rtemis_r8::reader::HostFailure> {
            unreachable!("the test reads no host value")
        }
    }

    /// A null node read as a required logical, which a codec's misuse alone
    /// reaches, is `na_value`.
    #[test]
    fn a_null_read_as_a_logical_is_na_value() {
        let null = rtemis_r8::tree::Tree::Null;
        let lent = rtemis_r8::reader::TreeReader::new(&NoValues, &rtemis_r8::problem::Neutral);
        let table = lent.table();
        let r = unsafe { Reader::new(&table) }.unwrap();
        let e = <bool as Field>::from_node(&r, r.root(rtemis_r8::reader::node(&null))).unwrap_err();
        assert_eq!(
            (e.code.as_str(), e.message.as_str()),
            (
                "na_value",
                "The compiled code reads an R value of type `logical` that is not NA; it received NA."
            )
        );
    }

    /// The typed form of `items` reads back as the items. A `Buffer`'s
    /// `FieldValue` passes its elements to these functions.
    fn round_trips<T: ElementType + PartialEq + std::fmt::Debug>(items: Vec<T>) {
        let l = T::slice_to_literal(&items).unwrap();
        assert_eq!(T::vec_from_literal(&l).unwrap(), items);
    }

    #[test]
    fn a_buffer_s_typed_form_reads_back() {
        round_trips(vec![1.5, -0.25, 3.0]);
        round_trips(vec![i32::MAX, -i32::MAX, 0]);
        round_trips(vec![Logical::from(true), Logical::from(false)]);
        round_trips(vec![0u8, 255]);
        round_trips(Vec::<f64>::new());
        assert_eq!(
            f64::slice_to_literal(&[1.5]),
            Ok(Literal::List(Box::new([Literal::Double(
                rtemis_r8::ir::Double::value(1.5)
            )])))
        );
        // Bytes are raw, apart from a `Vec<u8>`'s list of integers.
        assert_eq!(
            u8::slice_to_literal(&[1, 2]),
            Ok(Literal::Raw(Box::new([1, 2])))
        );
        assert!(matches!(vec![1u8, 2].to_literal(), Ok(Literal::List(_))));
    }

    #[test]
    fn a_logical_buffer_refuses_na() {
        let items = [Logical::from(true), Logical::NA];
        assert_eq!(
            Logical::slice_to_literal(&items).unwrap_err(),
            refusal::na_logical_refusal()
        );
        assert_eq!(
            refusal::na_logical_refusal(),
            "NA has no form in a type_vec(type_logical())"
        );
    }
}
