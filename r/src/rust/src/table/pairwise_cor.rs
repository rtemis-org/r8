//! The correlation of each pair of columns of a table, `r8pairwise_cor()`, a function of
//! R8 whose body is in Rust ([`PAIRWISE_COR`]): the routine `native` checks the arguments
//! against the declaration and calls the body.

use std::collections::HashMap;

use extendr_api::prelude::*;
use extendr_api::{Result, SEXP};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::table::correlation::Coefficient;
use rtemis_r8::table::correlation::pairwise::{
    NoPairs, RESULT, nan_result, pairwise, result_facts,
};

use super::{
    Held, call_threads, column_positions, columns_refusal, computed_table, keys_at, memory_refused,
    named_list, not_held_refusal_of, refusal, threads, with_threads,
};
use crate::rview::string_elt;

/// The row of `r8pairwise_cor()` among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`): its body, which the routine `native`
/// calls with the checked arguments.
pub(crate) const PAIRWISE_COR: crate::exports::Own = crate::exports::Own {
    name: "R8::pairwise_cor",
    params: &[
        "x",
        "columns",
        "coefficient",
        "skip_missing",
        "n_threads",
        "verbosity",
    ],
    body: pairwise_cor_body,
    dry_run: None,
    explain: None,
    generic: None,
};

/// The body of `r8pairwise_cor()`: a raven with one row for each pair of the columns
/// `columns` of the table value `x`: their names, their correlation, and the number of
/// rows that it reads. A refusal is the slot's (`crate::exports::refuse()`).
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in
/// the order of `PAIRWISE_COR.params`.
unsafe extern "C" fn pairwise_cor_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&PAIRWISE_COR, result, err, || {
        super::rename::arity(&PAIRWISE_COR, n)?;
        let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
        let (x, columns) = (arg(0), arg(1));
        // The declaration has checked the name and the flag.
        let coefficient = string_elt(arg(2), 0).and_then(|name| Coefficient::parse(&name).ok());
        let coefficient = coefficient.unwrap_or_default();
        let skip_missing = unsafe { extendr_ffi::LOGICAL_ELT(arg(3), 0) } == 1;
        let n_threads = match call_threads(arg(4))? {
            Ok(t) => t,
            Err(refused) => return Ok(Err(refused)),
        };
        crate::interrupt::interruptible(x, || {
            with_threads(n_threads, || {
                correlated(x, columns, coefficient, skip_missing)
            })
        })
    })
}

/// The table of the correlations, or the refusal of `x`, of a column of `columns` that
/// it lacks or that holds no numbers, of the number of the columns, or of the memory.
/// The core reads the columns and computes each pair
/// (`table::correlation::pairwise::pairwise()`).
fn correlated(
    x: SEXP,
    columns: SEXP,
    coefficient: Coefficient,
    skip_missing: bool,
) -> Result<std::result::Result<Robj, Robj>> {
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    let at = match column_positions(columns, &h) {
        Ok(at) => at,
        Err(e) => return Ok(Err(columns_refusal(e, "columns", &h, columns))),
    };
    let names: Vec<_> = at.iter().map(|&k| h.name(k as usize)).collect();
    let names: Vec<&str> = names.iter().map(|n| n.as_ref()).collect();
    let keys = match keys_at(&h, &at) {
        Ok(k) => k,
        Err(refused) => return Ok(Err(refused)),
    };
    let budget = match super::call_budget(PAIRWISE_COR.name) {
        Ok(b) => b,
        Err(refused) => return Ok(Err(refused)),
    };
    let pairs = match pairwise(&keys, coefficient, skip_missing, &budget, threads()) {
        Ok(pairs) => pairs,
        Err(NoPairs::Columns(why)) => {
            return Ok(Err(refusal(&Diagnostic::refusal(&why, &RSyntax))));
        }
        Err(NoPairs::Memory(memory)) => {
            let refused = memory_refused(PAIRWISE_COR.name, &memory, Some(h.rows));
            return Ok(Err(refusal(&refused)));
        }
    };
    if let Some(share) = budget.share() {
        crate::conversion::note_memory_share(share);
    }
    let nan = nan_result(&pairs, &names).into_iter().collect();
    crate::conversion::note_nan(PAIRWISE_COR.name, nan);
    let named = |of: fn(&rtemis_r8::table::correlation::pairwise::Pair) -> usize| -> Robj {
        let names: Vec<&str> = pairs.iter().map(|p| names[of(p)]).collect();
        unsafe { Robj::from_sexp(crate::value::strings(&names)) }
    };
    let made = [
        named(|p| p.x),
        named(|p| p.y),
        pairs.iter().map(|p| p.value()).collect::<Vec<f64>>().into(),
        pairs
            .iter()
            .map(|p| p.of.rows as i32)
            .collect::<Vec<i32>>()
            .into(),
    ];
    let made = made.each_ref().map(|c| unsafe { c.get() });
    let facts = RESULT.iter().map(|name| name.to_string());
    let facts = facts.zip(result_facts(&keys)).collect();
    let given = HashMap::new();
    computed_table(
        named_list(&made, &RESULT),
        facts,
        given,
        &|m| m,
        &|_| {},
        &[],
    )
}
