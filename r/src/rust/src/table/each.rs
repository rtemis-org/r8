//! The columns of a table that an `each()` value selects, `r8select()`, and
//! the table without them, `r8drop()`: the methods of the generics `R8::select`
//! and `R8::drop` for a table and an `each()`, functions of R8 whose bodies are
//! in Rust ([`SELECT_EACH`], [`DROP_EACH`]). The core resolves the selection
//! against the table's columns and base types without reading a cell
//! (`super::each_columns()`), and the body keeps or leaves out the columns
//! selected as the methods for names do (`super::table_get()`,
//! `super::table_drop()`). The dry-run body of each describes the result and
//! the columns that the `each()` considers.
//!
//! spec: R8/raven#selections

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use rtemis_r8::table::extract::ExtractCall;

use super::{
    Held, each_columns, each_selections, is_refusal, kept_description, not_held_refusal_of,
    table_drop, table_get, with_members,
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

/// The operation of a method: keep the columns selected, or leave them out.
#[derive(Clone, Copy)]
enum Keep {
    Selected,
    Others,
}

/// The result of the method `keep` of the table value `x` and the `each()`
/// value `each`, with the columns that the `each()` considers, as
/// [`each_selections()`](super::each_selections) gives them; or the refusal:
/// of `x` that R8 does not hold as a table, and of a selection that does not
/// fit the table (`selection_problems`). The message of the rules that the
/// result leaves names the generic, `r8select()` or `r8drop()`.
fn kept(keep: Keep, x: SEXP, each: SEXP) -> Result<std::result::Result<(Robj, Robj), Robj>> {
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    let expr = crate::rview::list_member(each, "expr")
        .ok_or_else(|| Error::Other("an `each()` value without its call".to_string()))?;
    let e = match each_columns(&h, x, expr)? {
        Ok(e) => e,
        Err(refused) => return Ok(Err(refused)),
    };
    let selections = each_selections(&e.text, &e.considered);
    let j: Robj = Strings::from_values(e.selected.iter().map(String::as_str)).into();
    let v = match keep {
        Keep::Selected => table_get(
            x,
            unsafe { extendr_ffi::R_NilValue },
            unsafe { j.get() },
            ("i", "columns"),
            unsafe { extendr_ffi::R_NilValue },
            ExtractCall::Select,
            1,
        )?,
        Keep::Others => table_drop(&unsafe { Robj::from_sexp(x) }, &j, ExtractCall::Drop)?,
    };
    if is_refusal(&v) {
        return Ok(Err(v));
    }
    Ok(Ok((v, selections)))
}

/// The table value and the `each()` value of the checked arguments `argv`,
/// `n` of them in the order of the rows' `params`.
fn arguments(argv: *const rtemis_r8::abi::Sexp, n: usize) -> Result<(SEXP, SEXP)> {
    if n != SELECT_EACH.params.len() {
        return Err(Error::Other(format!(
            "the body of a method for an `each()` takes {} arguments, and received {n}",
            SELECT_EACH.params.len()
        )));
    }
    Ok(unsafe { (*argv as SEXP, *argv.add(1) as SEXP) })
}

/// The body of the method `keep`: the result of [`kept()`]. A refusal is the
/// slot's (`crate::exports::refuse()`), and the routine `native` raises the
/// message of the rules that the result leaves at the call's `verbosity`.
fn body(
    keep: Keep,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(result, err, || {
        let (x, each) = arguments(argv, n)?;
        Ok(kept(keep, x, each)?.map(|(v, _)| v))
    })
}

/// The dry-run body of the method `keep`, for `r8dry_run()`: a list of
/// `result` and `rows_after` (`super::kept_description()`), and
/// `selections`, the columns that the `each()` considers.
fn dry_run(
    keep: Keep,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(result, err, || {
        let (x, each) = arguments(argv, n)?;
        let (v, selections) = match kept(keep, x, each)? {
            Ok(k) => k,
            Err(refused) => return Ok(Err(refused)),
        };
        // A dry run writes no message: the notes of the rules that the
        // result leaves go.
        crate::conversion::r8_conversion_clear();
        Ok(Ok(with_members(
            kept_description(x, &v)?,
            &[("selections", selections)],
        )))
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
    body(Keep::Selected, argv, n, result, err)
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
    dry_run(Keep::Selected, argv, n, result, err)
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
    body(Keep::Others, argv, n, result, err)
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
    dry_run(Keep::Others, argv, n, result, err)
}
