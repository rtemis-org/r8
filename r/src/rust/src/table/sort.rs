//! The rows of a table in the order of key columns, `r8sort()`, a function of R8
//! whose body is in Rust ([`SORT`]): the routine `native` checks the arguments
//! against the declaration and calls the body.

use extendr_api::Result;
use extendr_api::SEXP;
use extendr_api::prelude::*;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::memory::CallMemory;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::key_cells::key_columns;
use rtemis_r8::table::extract::{ExtractCall, Rows};
use rtemis_r8::table::sort::{directions, order_rows};

use super::{
    Held, call_threads, column_positions, columns_refusal, extracted_value, is_refusal,
    not_computed_refusal, not_held_refusal_of, refusal, threads, with_threads,
};
use crate::rview::{RView, is_null, xlen};

/// The row of `r8sort()` among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`): its body, which the routine `native`
/// calls with the checked arguments.
pub(crate) const SORT: crate::exports::Own = crate::exports::Own {
    name: "R8::sort",
    params: &["x", "by", "descending", "n_threads", "verbosity"],
    body: sort_body,
    dry_run: None,
    explain: None,
    generic: None,
};

/// The body of `r8sort()`: the rows of the table value `x` in the order of the
/// columns `by`, the first foremost, each descending where `descending` names
/// it; rows of one key stay in the order they are in. A refusal is the slot's
/// (`crate::exports::refuse()`).
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in
/// the order of `SORT.params`.
unsafe extern "C" fn sort_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&SORT, result, err, || {
        super::rename::arity(&SORT, n)?;
        let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
        let (x, by, descending) = (arg(0), arg(1), arg(2));
        let n_threads = match call_threads(arg(3))? {
            Ok(t) => t,
            Err(refused) => return Ok(Err(refused)),
        };
        crate::interrupt::interruptible(x, || with_threads(n_threads, || sorted(x, by, descending)))
    })
}

/// The table value `x` sorted, or the refusal of `x`, of a column of `by` or of
/// `descending` that it lacks, of a column of `descending` outside `by`, or of
/// the memory of the order. It
/// checks no values: a sort permutes rows that are valid, and a table type's
/// rules over each row hold in any order. The core reads each key column by the
/// kind of its type and orders the rows (`table::sort::order_rows()`).
fn sorted(x: SEXP, by: SEXP, descending: SEXP) -> Result<std::result::Result<Robj, Robj>> {
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    let names = |j: SEXP, arg: &str| {
        if is_null(j) {
            return Ok(Vec::new());
        }
        column_positions(j, &h)
            .map(|at| at.iter().map(|&k| h.name(k as usize)).collect::<Vec<_>>())
            .map_err(|e| columns_refusal(e, arg, &h, j))
    };
    let (by, down) = match (names(by, "by"), names(descending, "descending")) {
        (Ok(b), Ok(d)) => (b, d),
        (Err(r), _) | (_, Err(r)) => return Ok(Err(r)),
    };
    let down = match directions(&by, &down) {
        Ok(d) => d,
        Err(r) => return Ok(Err(refusal(&Diagnostic::refusal(&*r, &RSyntax)))),
    };
    // The names of the keys alone are read.
    let by: Vec<&str> = by.iter().map(|n| n.as_ref()).collect();
    let keys = match key_columns(RView::Whole(h.x), h.def(), &by) {
        Ok(k) => k,
        Err(e) => return Ok(Err(not_computed_refusal(e.into(), &[], false, false))),
    };
    let at = match order_rows(&keys, &down, threads()) {
        Ok(at) => at,
        Err(memory) => {
            let refused = CallMemory {
                function: Some(SORT.name),
                memory: &memory,
                rows: Some(keys.rows as u64),
            };
            return Ok(Err(refusal(&Diagnostic::refusal(&refused, &RSyntax))));
        }
    };
    let cols: Vec<usize> = (0..xlen(h.names_of)).collect();
    // The sort's order holds each row once.
    let v = extracted_value(&h, &cols, Rows::Once(&at), ExtractCall::Sort)?;
    Ok(if is_refusal(&v) { Err(v) } else { Ok(v) })
}
