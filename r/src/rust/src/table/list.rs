//! `r8convert(x, Raven)` of a named list, R8's impl of `From` of a list for
//! `R8::Raven`: whether the list holds columns, each named once, which the core
//! decides ([`rtemis_r8::table::list::shape()`]), before the columns are
//! checked as `Raven()` checks them.
//!
//! spec: R8/raven#values

use extendr_api::prelude::*;
use extendr_ffi::{R_xlen_t, Rboolean, Rf_isObject, SEXPTYPE, VECTOR_ELT};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::facts::ListColumns;
use rtemis_r8::problem::RSyntax;

use super::refusal;
use crate::diagnostic::received_of;
use crate::rview::{attr, is_null, sexptype, strings, sym_names, xlen};

/// `NULL` where the list `x` holds columns, each named once; otherwise the
/// refusal of its shape: a list of lists (`list_of_records`), or elements
/// without a name (`list_without_names`).
///
/// @param x A list without a class.
/// @param argument Character: The argument, for messages.
/// @return `NULL`, or a refusal (class `r8_refused`).
/// @keywords internal
/// @noRd
#[extendr]
fn r8_list_columns(x: Robj, argument: &str) -> Robj {
    let sx = unsafe { x.get() };
    let n = xlen(sx);
    let names_attr = attr(sx, sym_names());
    let held = (!is_null(names_attr)).then(|| strings(names_attr));
    let names: Option<Vec<Option<&str>>> = held
        .as_ref()
        .map(|v| v.iter().map(|s| s.as_deref()).collect());
    let is_list = |i: usize| {
        let e = unsafe { VECTOR_ELT(sx, i as R_xlen_t) };
        sexptype(e) == SEXPTYPE::VECSXP && unsafe { Rf_isObject(e) } == Rboolean::FALSE
    };
    match rtemis_r8::table::list::shape(n, names.as_deref(), is_list) {
        Ok(()) => Robj::from(()),
        Err(fault) => refusal(&Diagnostic::refusal(
            &ListColumns {
                argument: argument.to_string(),
                fault,
                received: received_of(sx),
            },
            &RSyntax,
        )),
    }
}

extendr_module! {
    mod list;
    fn r8_list_columns;
}
