//! The rows of a table without a missing value, `r8omit_missing()`, and the table whose
//! columns hold none, `r8require_nonmissing()`, functions of R8 whose bodies are in Rust
//! ([`OMIT_MISSING`], [`REQUIRE_NONMISSING`]): the routine `native` checks the arguments
//! against the declaration and calls the body.

use extendr_api::{GetSexp, Result, Robj, SEXP, list};
use extendr_ffi::{SEXPTYPE, STRING_ELT, VECTOR_ELT};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::table::extract::{ExtractCall, Rows};
use rtemis_r8::table::omit_missing::{Gaps, OMIT, REQUIRE, never_missing};

use super::gather::gather_rows;
use super::{
    Held, Mode, column_positions, columns_refusal, dry_run_columns, extracted_value, is_refusal,
    memory_refused, not_held_refusal_of, refusal, value_of,
};
use crate::rview::{
    NA_INT, column_kind, for_ints, for_reals, int_elt, is_na_real, is_null, refusal_syntax,
    sexptype, xlen,
};

/// The row of `r8omit_missing()` among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`).
pub(crate) const OMIT_MISSING: crate::exports::Own = crate::exports::Own {
    name: OMIT,
    params: &["x", "columns", "verbosity"],
    body: omit_missing_body,
    dry_run: Some(omit_missing_dry_run),
    explain: None,
    generic: None,
};

/// The row of `r8require_nonmissing()` among R8's functions whose bodies are in Rust.
pub(crate) const REQUIRE_NONMISSING: crate::exports::Own = crate::exports::Own {
    name: REQUIRE,
    params: &["x", "columns"],
    body: require_nonmissing_body,
    dry_run: None,
    explain: None,
    generic: None,
};

/// The body of `r8omit_missing()`: the rows of the table value `x` that have a value in each
/// of the columns `columns`, where `NULL` takes every column. A refusal is the slot's
/// (`crate::exports::refuse()`).
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in the order of
/// `OMIT_MISSING.params`.
unsafe extern "C" fn omit_missing_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&OMIT_MISSING, result, err, || {
        super::rename::arity(&OMIT_MISSING, n)?;
        let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
        let _mode = Mode::of_call(int_elt(arg(2), 0), false, false, false);
        over(&OMIT_MISSING, arg(0), arg(1), omitted)
    })
}

/// The dry-run body of `r8omit_missing()`, for `r8dry_run(r8omit_missing(...))`: the call's
/// checks and the rows that it keeps, without the gathering of their cells. The result is a
/// list of `result`, every column of `x` with its type in the result (as `result_columns()`
/// gives them), and `rows_after`, the number of the rows.
///
/// # Safety
///
/// As [`omit_missing_body`].
unsafe extern "C" fn omit_missing_dry_run(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&OMIT_MISSING, result, err, || {
        super::rename::arity(&OMIT_MISSING, n)?;
        let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
        over(&OMIT_MISSING, arg(0), arg(1), |h, at, gaps| {
            let rows = match kept(h, &gaps) {
                Ok(rows) => rows.map_or(h.rows, |rows| rows.len() as u64),
                Err(refused) => return Ok(Err(refused)),
            };
            // A table of no row has the types of the result.
            let none = match narrowed(h, &at, Some(&[]))? {
                Ok(made) => made,
                Err(refused) => return Ok(Err(refused)),
            };
            Ok(Ok(list!(
                result = dry_run_columns(unsafe { none.get() }, |_, _| None)?,
                rows_after = rows as f64
            )
            .into()))
        })
    })
}

/// The body of `r8require_nonmissing()`: the table value `x`, whose columns `columns`, every
/// one for `NULL`, have a value in every row, or the refusal of a missing one. A refusal is
/// the slot's (`crate::exports::refuse()`).
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in the order of
/// `REQUIRE_NONMISSING.params`.
unsafe extern "C" fn require_nonmissing_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&REQUIRE_NONMISSING, result, err, || {
        super::rename::arity(&REQUIRE_NONMISSING, n)?;
        let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
        over(
            &REQUIRE_NONMISSING,
            arg(0),
            arg(1),
            |h, at, gaps| match gaps.refusal(|i| h.name(i).to_string()) {
                Some(why) => Ok(Err(refusal(&Diagnostic::refusal(&why, &refusal_syntax())))),
                None => narrowed(h, &at, None),
            },
        )
    })
}

/// The result of a call: a value, or a refusal.
type Answer = Result<std::result::Result<Robj, Robj>>;

/// `f` of the table `x`, of the positions of the columns `columns`, every one for `NULL`, and
/// of their missing values; or the refusal of `x`, of a column that it lacks, or of the
/// memory. An interrupt of the user ends the call.
fn over(
    own: &crate::exports::Own,
    x: SEXP,
    columns: SEXP,
    f: impl FnOnce(&Held, Vec<usize>, Gaps) -> Answer,
) -> Answer {
    crate::interrupt::interruptible(x, || {
        let h = match Held::from_value(x) {
            Ok(h) => h,
            Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
        };
        let at: Vec<usize> = match is_null(columns) {
            true => (0..h.names.len()).collect(),
            false => match column_positions(columns, &h) {
                Ok(at) => at.into_iter().map(|k| k as usize).collect(),
                Err(e) => return Ok(Err(columns_refusal(e, "columns", &h, columns))),
            },
        };
        let mut gaps = match Gaps::new(h.rows as usize) {
            Ok(gaps) => gaps,
            Err(m) => return Ok(Err(refusal(&memory_refused(own.name, &m, Some(h.rows))))),
        };
        for &i in &at {
            gaps.add(i, |mark| each_missing(h.column(i), mark));
        }
        f(&h, at, gaps)
    })
}

/// Calls `mark` with the row of each missing cell of the column `x`, from 0, in order. A
/// `NaN` among doubles is a value; the number of a date or of a date-time holds none.
fn each_missing(x: SEXP, mark: &mut dyn FnMut(usize)) {
    let n = xlen(x);
    match sexptype(x) {
        SEXPTYPE::REALSXP => for_reals(x, 0, n, |i, d| {
            if is_na_real(d) {
                mark(i);
            }
        }),
        SEXPTYPE::STRSXP => {
            let na = crate::strings::na();
            // SAFETY: the table holds `x` for the whole call.
            match unsafe { crate::strings::held(x) } {
                Some(cells) => {
                    let cells = cells.iter().enumerate();
                    cells.filter(|(_, c)| **c == na).for_each(|(i, _)| mark(i));
                }
                None => {
                    let is_missing = |i: &usize| unsafe { STRING_ELT(x, *i as isize) } == na.0;
                    (0..n).filter(is_missing).for_each(mark);
                }
            }
        }
        _ => for_ints(x, 0, n, |i, k| {
            if k == NA_INT {
                mark(i);
            }
        }),
    }
}

/// The positions of the rows that `r8omit_missing()` keeps, `None` for every row, or the
/// refusal of their memory.
fn kept(h: &Held, gaps: &Gaps) -> std::result::Result<Option<Vec<u32>>, Robj> {
    gaps.kept()
        .map_err(|m| refusal(&memory_refused(OMIT, &m, Some(h.rows))))
}

/// The rows of `h` without a missing value in the columns at `at`, whose missing values are
/// `gaps`, with the message of those left out.
fn omitted(h: &Held, at: Vec<usize>, gaps: Gaps) -> Answer {
    let rows = match kept(h, &gaps) {
        Ok(rows) => rows,
        Err(refused) => return Ok(Err(refused)),
    };
    let made = narrowed(h, &at, rows.as_deref())?;
    if let (Ok(_), Some(note)) = (&made, gaps.rows_omitted(|i| h.name(i).to_string())) {
        crate::conversion::note_rows_omitted(note);
    }
    Ok(made)
}

/// The rows of `h` at `rows`, every one for `None`, in which the columns at `at` hold no
/// missing value, with the types that state it
/// (`rtemis_r8::table::omit_missing::never_missing()`). A call that changes neither a row nor
/// a type gives the value of `h` itself.
fn narrowed(h: &Held, at: &[usize], rows: Option<&[u32]>) -> Answer {
    let is_declared = |i: usize| h.declared(Some(i), &h.name(i)).is_some();
    let kind = |i: usize| column_kind(h.column(i));
    let Some(meta) = never_missing(&h.meta, at, is_declared, kind) else {
        let Some(rows) = rows else {
            return Ok(Ok(unsafe { Robj::from_sexp(h.x) }));
        };
        let every: Vec<usize> = (0..h.names.len()).collect();
        let v = extracted_value(h, &every, Rows::Once(rows), ExtractCall::OmitMissing)?;
        return Ok(if is_refusal(&v) { Err(v) } else { Ok(v) });
    };
    let columns: Vec<SEXP> = (0..h.names.len()).map(|i| h.column(i)).collect();
    let gathered = match rows {
        None => None,
        Some(rows) => match crate::strings::writes_for(columns.iter().copied())? {
            Ok(writes) => Some(gather_rows(&columns, rows, writes)),
            Err(refused) => return Ok(Err(refused)),
        },
    };
    let columns = match &gathered {
        None => columns,
        // SAFETY: `gathered` is a list of one vector for each column.
        Some(g) => (0..columns.len())
            .map(|i| unsafe { VECTOR_ELT(g.get(), i as isize) })
            .collect(),
    };
    let n = rows.map_or(h.rows, |rows| rows.len() as u64);
    // SAFETY: on R's main thread; `h` and `gathered` hold the columns, and `h` the names,
    // which are those of the result.
    unsafe { value_of(&h.q, &columns, h.names_of, meta, &*h.docs, n) }.map(Ok)
}
