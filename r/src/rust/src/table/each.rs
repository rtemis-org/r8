//! The columns of a table that an `each()` value selects, `r8select()`, and
//! the table without them, `r8drop()`: the methods of the generics `R8::select`
//! and `R8::drop` for a table and an `each()`, functions of R8 whose bodies are
//! in Rust ([`SELECT_EACH`], [`DROP_EACH`]). The core resolves the selection
//! against the table's columns and base types without reading a cell
//! (`super::each_columns()`), each by its position, and the body keeps or
//! leaves out the columns selected as the methods for names do
//! (`super::kept()`), over the table that it reads once. The dry-run body of
//! each describes the result and the columns that the `each()` considers.
//!
//! spec: R8/raven#selections

use extendr_api::Result;
use extendr_api::SEXP;
use extendr_api::prelude::*;
use rtemis_r8::diagnostic::tables::{Check, Internal};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::table::extract::ExtractCall;

use super::{
    Give, Held, body_arguments_refusal, each_columns, each_selections, is_refusal, kept,
    not_held_refusal_of, refusal, with_members,
};

/// The row of `select_each()`, the method of `r8select()` for an `each()`,
/// among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`).
pub(crate) const SELECT_EACH: crate::exports::Own = crate::exports::Own {
    name: "R8::select_each",
    params: &["x", "columns", "verbosity"],
    body: select_each_body,
    dry_run: Some(select_each_dry_run),
    explain: None,
    generic: Some("R8::select"),
};

/// The row of `drop_each()`, the method of `r8drop()` for an `each()`, among
/// R8's functions whose bodies are in Rust.
pub(crate) const DROP_EACH: crate::exports::Own = crate::exports::Own {
    name: "R8::drop_each",
    params: &["x", "columns", "verbosity"],
    body: drop_each_body,
    dry_run: Some(drop_each_dry_run),
    explain: None,
    generic: Some("R8::drop"),
};

/// What the method `own` gives, as `give` states, of the checked arguments
/// `argv`, `n` of them in the order of its row's `params`: the table value `x`
/// and the `each()` value `columns`, with the columns that the `each()`
/// considers, as [`each_selections()`](super::each_selections) gives them; or
/// the refusal: of arguments of another count, of `x` that R8 does not hold
/// as a table, of an `each()` without its call, and of a selection that does
/// not fit the table (`selection_problems`). The table is read once
/// ([`Held`]). The message of the rules that the result leaves names the
/// generic, `r8select()` or `r8drop()`.
fn kept_of(
    own: &crate::exports::Own,
    give: Give,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
) -> Result<std::result::Result<(Robj, Robj), Robj>> {
    if n != own.params.len() {
        return Ok(Err(body_arguments_refusal(own, n)));
    }
    let (x, each) = unsafe { (*argv as SEXP, *argv.add(1) as SEXP) };
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    let Some(expr) = crate::rview::list_member(each, "expr") else {
        return Ok(Err(refusal(&Internal::record_of(
            &Check::EachCall,
            &RSyntax,
        ))));
    };
    let e = match each_columns(&h, x, expr)? {
        Ok(e) => e,
        Err(refused) => return Ok(Err(refused)),
    };
    let selections = each_selections(&e.text, &e.considered);
    // `select_each()` keeps the columns selected, and `drop_each()` the others.
    let call = match own.generic {
        g if g == SELECT_EACH.generic => ExtractCall::Select,
        _ => ExtractCall::Drop,
    };
    let v = kept(&h, e.selected, call, give)?;
    if is_refusal(&v) {
        return Ok(Err(v));
    }
    Ok(Ok((v, selections)))
}

/// The body of the method `own` that gives `give`: the
/// value of [`kept_of()`], or for `r8dry_run()` a list of `result` and
/// `rows_after` (`super::kept_description()`) and `selections`, the columns
/// that the `each()` considers. A refusal is the slot's
/// (`crate::exports::refuse()`), and the routine `native` raises the message
/// of the rules that the result leaves at the call's `verbosity`.
fn body(
    own: &crate::exports::Own,
    give: Give,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(own, result, err, || {
        Ok(kept_of(own, give, argv, n)?.map(|(v, s)| match give {
            Give::Value => v,
            Give::DryRun => with_members(v, &[("selections", s)]),
        }))
    })
}

/// The body of `select_each()`: the columns of the table value `x` that the
/// `each()` value `columns` selects, in selection order.
///
/// # Safety
///
/// R8's routine `native` calls it with the three checked arguments.
unsafe extern "C" fn select_each_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    body(&SELECT_EACH, Give::Value, argv, n, result, err)
}

/// The dry-run body of `select_each()`.
///
/// # Safety
///
/// R8's routine `companion` calls it with the three checked arguments.
unsafe extern "C" fn select_each_dry_run(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    body(&SELECT_EACH, Give::DryRun, argv, n, result, err)
}

/// The body of `drop_each()`: the table value `x` without the columns that
/// the `each()` value `columns` selects.
///
/// # Safety
///
/// R8's routine `native` calls it with the three checked arguments.
unsafe extern "C" fn drop_each_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    body(&DROP_EACH, Give::Value, argv, n, result, err)
}

/// The dry-run body of `drop_each()`.
///
/// # Safety
///
/// R8's routine `companion` calls it with the three checked arguments.
unsafe extern "C" fn drop_each_dry_run(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    body(&DROP_EACH, Give::DryRun, argv, n, result, err)
}
