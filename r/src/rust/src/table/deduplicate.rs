//! The first row of each combination of values of a table, `r8deduplicate()`, a function
//! of R8 whose body is in Rust ([`DEDUPLICATE`]): the routine `native` checks the
//! arguments against the declaration and calls the body.

use extendr_api::{Result, Robj, SEXP};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::table::distinct::{first_rows, has_compared};
use rtemis_r8::table::extract::{ExtractCall, Rows};

use super::{
    Held, column_positions, columns_refusal, extracted_value, is_refusal, keys_at, memory_refused,
    not_held_refusal_of, refusal,
};
use crate::rview::{is_null, xlen};

/// The row of `r8deduplicate()` among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`): its body, which the routine `native`
/// calls with the checked arguments.
pub(crate) const DEDUPLICATE: crate::exports::Own = crate::exports::Own {
    name: "R8::deduplicate",
    params: &["x", "by", "verbosity"],
    body: deduplicate_body,
    dry_run: None,
    explain: None,
    generic: None,
};

/// The body of `r8deduplicate()`: the first row of each combination of the cells of the
/// columns `by` of the table value `x`, of every column where `by` is `NULL`, in the
/// order of `x`. A refusal is the slot's (`crate::exports::refuse()`).
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in
/// the order of `DEDUPLICATE.params`.
unsafe extern "C" fn deduplicate_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&DEDUPLICATE, result, err, || {
        super::rename::arity(&DEDUPLICATE, n)?;
        let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
        let (x, by) = (arg(0), arg(1));
        crate::interrupt::interruptible(x, || deduplicated(x, by))
    })
}

/// The table value `x` without the rows that repeat one, or the refusal of `x`, of a
/// column of `by` that it lacks, of a `by` without a column, or of the memory of the
/// comparison. The rows kept are valid, and a table type's rules over each row hold in
/// them. The core reads each column by the kind of its type and finds the rows
/// (`table::distinct::first_rows()`).
fn deduplicated(x: SEXP, by: SEXP) -> Result<std::result::Result<Robj, Robj>> {
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    let at = match is_null(by) {
        true => (0..h.names.len() as u32).collect(),
        false => {
            if let Err(none) = has_compared(xlen(by), "by", DEDUPLICATE.name) {
                return Ok(Err(refusal(&Diagnostic::refusal(&none, &RSyntax))));
            }
            match column_positions(by, &h) {
                Ok(at) => at,
                Err(e) => return Ok(Err(columns_refusal(e, "by", &h, by))),
            }
        }
    };
    let keys = match keys_at(&h, &at) {
        Ok(k) => k,
        Err(refused) => return Ok(Err(refused)),
    };
    let budget = match super::call_budget(DEDUPLICATE.name) {
        Ok(b) => b,
        Err(refused) => return Ok(Err(refused)),
    };
    let rows = match first_rows(&keys, &budget) {
        Ok(rows) => rows,
        Err(memory) => {
            let refused = memory_refused(DEDUPLICATE.name, &memory, Some(h.rows));
            return Ok(Err(refusal(&refused)));
        }
    };
    if let Some(share) = budget.share() {
        crate::conversion::note_memory_share(share);
    }
    let cols: Vec<usize> = (0..h.names.len()).collect();
    let rows = match rows.len() as u64 == h.rows {
        true => Rows::Every,
        false => Rows::Once(&rows),
    };
    let v = extracted_value(&h, &cols, rows, ExtractCall::Deduplicate)?;
    Ok(if is_refusal(&v) { Err(v) } else { Ok(v) })
}
