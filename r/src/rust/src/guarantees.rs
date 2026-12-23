//! The guarantees of a typed function at a call: the entry, which keeps what
//! they read of the arguments, and the exit, which checks the function's value
//! over it.
//! spec: R8/class-system#guarantees

use std::sync::Arc;

use extendr_api::Result;
use extendr_api::prelude::*;
use extendr_ffi::{Rf_duplicate, SEXP, VECTOR_ELT};
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::ir::{FieldDef, FieldType, RuleDef};
use rtemis_r8::rules::{Guarantees, Kept};
use rtemis_r8::validate::ValueError;

use crate::construct::problems;
use crate::rview::*;

/// The guarantees of a function compiled against a registry, or the problem of the
/// first that does not compile.
pub(crate) struct Ensured {
    guarantees: std::result::Result<Guarantees, Box<ValueError>>,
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
            guarantees: Guarantees::compile(ensures, scope, result, &**docs),
            docs: docs.clone(),
        })
    }
}

/// What a call keeps from its entry to its exit. R's list of the copies is the
/// protected value of the pointer that holds it.
pub(crate) struct KeptCall {
    /// The address of the function's key, a symbol, which lives for the session.
    key: usize,
    ensured: Arc<Ensured>,
    kept: Vec<Kept<RView<'static>>>,
}

impl KeptCall {
    /// The entry of a call of the function whose key is the symbol `key`, over
    /// `values`, a list whose first elements are the values of the forced
    /// parameters: what the call keeps, and the list of the copies, which lives as
    /// long; or the problems of class `r8_problems`. `ensured` and `typed` are those
    /// of `crate::signature::ensured()`.
    pub(crate) fn enter(
        key: SEXP,
        ensured: &Arc<Ensured>,
        typed: &[(usize, &str)],
        values: SEXP,
    ) -> Result<std::result::Result<(KeptCall, Robj), Robj>> {
        let guarantees = match &ensured.guarantees {
            Ok(g) => g,
            Err(e) => return problems(std::slice::from_ref(&**e)).map(Err),
        };
        let args: Vec<SEXP> = (typed.iter())
            .map(|(at, _)| unsafe { VECTOR_ELT(values, *at as isize) })
            .collect();
        let names: Vec<&str> = typed.iter().map(|(_, n)| *n).collect();
        let held = crate::table::named_list(&args, &names);
        let mut copies: Vec<Robj> = Vec::new();
        let mut copy = |x: SEXP| {
            let copy = unsafe { Robj::from_sexp(Rf_duplicate(x)) };
            let x = unsafe { copy.get() };
            copies.push(copy);
            x
        };
        let view = RView::Draft(unsafe { held.get() }, "", None);
        let kept = guarantees.enter(view, &*ensured.docs, |x| match x {
            RView::Whole(x) => RView::Whole(copy(x)),
            RView::Elem(x, i) => RView::Elem(copy(x), i),
            RView::Row(x, i) => RView::Row(copy(x), i),
            x => x,
        });
        Ok(match kept {
            Ok(kept) => Ok((
                KeptCall {
                    key: key as usize,
                    ensured: ensured.clone(),
                    kept,
                },
                List::from_values(copies).into(),
            )),
            Err(errors) => Err(problems(&errors)?),
        })
    }

    /// The exit of the call: the problems, of class `r8_problems`, of the
    /// function's value `value`, in its stored form; `None` where every guarantee
    /// holds.
    pub(crate) fn check(&self, value: SEXP) -> Result<Option<Robj>> {
        let Ok(guarantees) = &self.ensured.guarantees else {
            return Ok(None);
        };
        let errors = guarantees.check(&self.kept, RView::Whole(value), &*self.ensured.docs);
        if errors.is_empty() {
            return Ok(None);
        }
        problems(&errors).map(Some)
    }
}

/// The entry of a call: evaluates what the guarantees of a function read of its
/// arguments, after their types and rules, and copies each vector, which the
/// body can change in place.
///
/// @param key The function's key, a symbol.
/// @param values List: The values of the forced parameters, in their stored
///   forms.
/// @return An external pointer, which `r8_guarantees_check()` takes; or the
///   problems of the guarantees that no value of the function can meet, of class
///   `r8_problems`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_guarantees_enter(key: Robj, values: Robj) -> Result<Robj> {
    let (key, values) = unsafe { (key.get(), values.get()) };
    crate::interrupt::interruptible(values, || {
        crate::signature::with_ensured(key, |ensured, typed| {
            let (call, copies) = match KeptCall::enter(key, ensured, typed, values)? {
                Ok(entered) => entered,
                Err(problems) => return Ok(problems),
            };
            let pointer: Robj = ExternalPtr::new(call).into();
            unsafe { extendr_ffi::R_SetExternalPtrProtected(pointer.get(), copies.get()) };
            Ok(pointer)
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
    let value = unsafe { value.get() };
    crate::interrupt::interruptible(value, || match <&ExternalPtr<KeptCall>>::try_from(&kept) {
        Ok(call) if call.key == unsafe { key.get() } as usize => {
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
