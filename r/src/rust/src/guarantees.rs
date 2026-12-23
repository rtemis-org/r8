//! The guarantees of a typed function at a call: the entry, which keeps what
//! they read of the arguments, and the exit, which checks the function's value
//! over it.
//! spec: R8/class-system#guarantees

use std::ffi::CStr;
use std::sync::Arc;

use extendr_api::Result;
use extendr_api::prelude::*;
use extendr_ffi::{
    PRINTNAME, R_CHAR, R_ClearExternalPtr, R_ExternalPtrAddr, R_ExternalPtrTag, R_MakeExternalPtr,
    R_RegisterCFinalizerEx, R_SetExternalPtrAddr, R_xlen_t, Rf_allocVector, Rf_install, Rf_protect,
    Rf_unprotect, SET_VECTOR_ELT, SEXP, SEXPTYPE, VECTOR_ELT,
};
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::ir::{FieldDef, FieldType, RuleDef};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::{Guarantees, KeptValues};
use rtemis_r8::validate::ValueError;

use crate::construct::problems;
use crate::rview::*;

/// The guarantees of a function compiled against a registry, or the problem of the
/// first that does not compile.
pub(crate) struct Ensured {
    guarantees: std::result::Result<Arc<Guarantees>, Box<ValueError>>,
    docs: Arc<Snapshot>,
}

impl Ensured {
    /// The guarantees `ensures` of a function whose typed parameters are `scope`
    /// and whose value is of the type `result`.
    pub(crate) fn of(
        ensures: &[RuleDef],
        scope: &[FieldDef],
        result: &FieldType,
        docs: &Arc<Snapshot>,
    ) -> Arc<Ensured> {
        Arc::new(Ensured {
            guarantees: Guarantees::compile(ensures, scope, result, &**docs).map(Arc::new),
            docs: docs.clone(),
        })
    }

    /// The entry of a call of the function whose key is the symbol `key`: what the
    /// call keeps of the arguments, or the problems of class `r8_problems`. `list`
    /// is a list that the caller protects, whose names are those of the typed
    /// parameters at their values; its last element takes the list of the copies,
    /// which the values kept read and which lives as long as they do. A copy that
    /// R cannot allocate leaves the others to the collector with `list`. Copies above
    /// half the memory limit are noted for the call's message `memory_share` before
    /// they are made; a source of the setting `memory_limit` whose value is refused
    /// leaves the built-in limit, since the entry refuses no call by its memory.
    pub(crate) fn enter(
        &self,
        key: SEXP,
        list: SEXP,
    ) -> Result<std::result::Result<KeptCall, Robj>> {
        let guarantees = match &self.guarantees {
            Ok(g) => g,
            Err(e) => return problems(std::slice::from_ref(&**e)).map(Err),
        };
        let copies = unsafe {
            let copies = Rf_allocVector(SEXPTYPE::VECSXP, guarantees.parts() as R_xlen_t);
            SET_VECTOR_ELT(list, xlen(list) as R_xlen_t - 1, copies);
            copies
        };
        let mut n = 0;
        let mut copy = |x: SEXP| unsafe {
            let copy = crate::table::duplicate(x);
            SET_VECTOR_ELT(copies, n, copy);
            n += 1;
            copy
        };
        let note = |kept: &KeptValues<RView<'static>>| {
            let function = unsafe { CStr::from_ptr(R_CHAR(PRINTNAME(key))) }.to_string_lossy();
            let setting = || {
                let limit = crate::settings::memory_limit().ok();
                limit.and_then(|l| l.ok()).unwrap_or_default()
            };
            if let Some(m) = kept.memory_share(&function, setting, copy_bytes, &RSyntax) {
                crate::conversion::note_memory_share(m);
            }
        };
        let args = RView::Draft(list, "", None);
        let kept = guarantees.enter(args, &*self.docs, note, |x| match x {
            RView::Whole(x) => RView::Whole(copy(x)),
            RView::Elem(x, i) => RView::Elem(copy(x), i),
            RView::Row(x, i) => RView::Row(copy(x), i),
            x => x,
        });
        Ok(match kept {
            Ok(kept) => Ok(KeptCall {
                key: key as usize,
                kept,
                docs: self.docs.clone(),
            }),
            Err(errors) => Err(problems(&errors)?),
        })
    }
}

/// The bytes of the elements of a copy of the vector that `x` reads.
fn copy_bytes(x: RView<'_>) -> u64 {
    let (RView::Whole(x) | RView::Elem(x, _) | RView::Row(x, _)) = x else {
        return 0;
    };
    let width = match sexptype(x) {
        SEXPTYPE::RAWSXP => 1,
        SEXPTYPE::LGLSXP | SEXPTYPE::INTSXP => 4,
        SEXPTYPE::CPLXSXP => 16,
        _ => 8,
    };
    rtemis_r8::memory::bytes(xlen(x) as u64, width)
}

/// What a call keeps from its entry to its exit, whose copies the list given to
/// [`Ensured::enter()`] holds, and then the external pointer of the call.
pub(crate) struct KeptCall {
    /// The address of the function's key, a symbol, which lives for the session.
    key: usize,
    kept: KeptValues<RView<'static>>,
    docs: Arc<Snapshot>,
}

impl KeptCall {
    /// The exit of the call: the problems, of class `r8_problems`, of the
    /// function's value `value`, in its stored form; `None` where every guarantee
    /// holds.
    pub(crate) fn check(&self, value: SEXP) -> Result<Option<Robj>> {
        let errors = self.kept.check(RView::Whole(value), &*self.docs);
        if errors.is_empty() {
            return Ok(None);
        }
        problems(&errors).map(Some)
    }

    /// An external pointer that holds the call and protects the list `copies`.
    fn into_pointer(self, copies: SEXP) -> Robj {
        unsafe {
            let p = Rf_protect(R_MakeExternalPtr(
                std::ptr::null_mut(),
                kept_call_tag(),
                copies,
            ));
            R_RegisterCFinalizerEx(p, Some(drop_call), extendr_ffi::Rboolean::TRUE);
            R_SetExternalPtrAddr(p, Box::into_raw(Box::new(self)).cast());
            let out = Robj::from_sexp(p);
            Rf_unprotect(1);
            out
        }
    }

    /// The call that the pointer `p` of [`KeptCall::into_pointer()`] holds; `None`
    /// for another object, whose address holds no call, such as a pointer of
    /// another package and one that R read from a file.
    fn at<'a>(p: SEXP) -> Option<&'a KeptCall> {
        unsafe {
            if sexptype(p) != SEXPTYPE::EXTPTRSXP || R_ExternalPtrTag(p) != kept_call_tag() {
                return None;
            }
            R_ExternalPtrAddr(p).cast::<KeptCall>().as_ref()
        }
    }
}

/// The tag of the external pointer of a call.
fn kept_call_tag() -> SEXP {
    unsafe { Rf_install(c"r8_kept_call".as_ptr()) }
}

/// The finalizer of a pointer of [`KeptCall::into_pointer()`].
unsafe extern "C" fn drop_call(p: SEXP) {
    unsafe {
        let call = R_ExternalPtrAddr(p).cast::<KeptCall>();
        if !call.is_null() {
            R_ClearExternalPtr(p);
            drop(Box::from_raw(call));
        }
    }
}

/// The entry of a call: evaluates what the guarantees of a function read of its
/// arguments, after their types and rules, and copies each vector, which the
/// body can change in place.
///
/// @param key The function's key, a symbol.
/// @param values List: The values of the forced parameters, in their stored
///   forms, by name, and a last element, which takes the list of the copies.
/// @return An external pointer, which `r8_guarantees_check()` takes and which
///   protects the copies; or the problems of the guarantees that no value of the
///   function can meet, of class `r8_problems`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_guarantees_enter(key: Robj, values: Robj) -> Result<Robj> {
    let (key, values) = unsafe { (key.get(), values.get()) };
    crate::interrupt::interruptible(values, || {
        let ensured = crate::signature::ensured(key)?;
        Ok(match ensured.enter(key, values)? {
            Ok(call) => {
                let copies = unsafe { VECTOR_ELT(values, xlen(values) as R_xlen_t - 1) };
                call.into_pointer(copies)
            }
            Err(problems) => problems,
        })
    })
}

/// The exit of a call: checks the guarantees of a function over its value.
///
/// @param key The function's key, a symbol.
/// @param kept The external pointer of `r8_guarantees_enter()`.
/// @param value The function's value, in its stored form.
/// @return `NULL` where every guarantee holds; the problems, of class
///   `r8_problems`; or `FALSE` where `kept` is of no call of the function.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_guarantees_check(key: Robj, kept: Robj, value: Robj) -> Result<Robj> {
    let (key, kept, value) = unsafe { (key.get(), kept.get(), value.get()) };
    crate::interrupt::interruptible(value, || match KeptCall::at(kept) {
        Some(call) if call.key == key as usize => {
            Ok(call.check(value)?.unwrap_or_else(|| ().into()))
        }
        _ => Ok(false.into()),
    })
}

extendr_module! {
    mod guarantees;
    fn r8_guarantees_enter;
    fn r8_guarantees_check;
}
