//! The table with a missing value for each `NaN`, `r8nan_to_missing()`, a function of R8
//! whose body is in Rust ([`NAN_TO_MISSING`]): the routine `native` checks the arguments
//! against the declaration and calls the body, which sets each column that it changes as
//! `r8set()` sets one that it converts (`super::set_columns()`).

use extendr_api::{GetSexp, Result, Robj, SEXP};
use extendr_ffi::{REAL, Rf_allocVector, SEXPTYPE};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::types::TypeChanged;
use rtemis_r8::ir::FieldType;
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::table::assign::NotAssigned;
use rtemis_r8::table::correlation::ColumnsRefusal;
use rtemis_r8::table::join::optional;
use rtemis_r8::table::nan_to_missing::NanMadeMissing;

use super::{
    Conversion, Held, Mode, call_budget, column_positions, columns_refusal, memory_refused,
    not_held_refusal_of, refusal, set_columns,
};
use crate::construct::{NA_REAL, problems};
use crate::rview::{column_kind, for_reals, is_na_real, is_null, refusal_syntax, xlen};

/// The row of `r8nan_to_missing()` among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`).
pub(crate) const NAN_TO_MISSING: crate::exports::Own = crate::exports::Own {
    name: "R8::nan_to_missing",
    params: &["x", "columns", "verbosity"],
    body: nan_to_missing_body,
    dry_run: None,
    explain: None,
    generic: None,
};

/// The body of `r8nan_to_missing()`: the table value `x` with a missing value for each `NaN`
/// of the columns `columns`, where `NULL` takes every column of doubles. A refusal is the
/// slot's (`crate::exports::refuse()`).
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in the order of
/// `NAN_TO_MISSING.params`.
unsafe extern "C" fn nan_to_missing_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&NAN_TO_MISSING, result, err, || {
        super::rename::arity(&NAN_TO_MISSING, n)?;
        let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
        let (x, columns) = (arg(0), arg(1));
        crate::interrupt::interruptible(x, || {
            let h = match Held::from_value(x) {
                Ok(h) => h,
                Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
            };
            let _mode = Mode::of_call(crate::rview::int_elt(arg(2), 0), false, false, false);
            without_nan(&h, columns)
        })
    })
}

/// The number of `NaN` among the doubles `x`, without its missing cells.
fn nan_count(x: SEXP) -> u64 {
    let mut count = 0;
    for_reals(x, 0, xlen(x), |_, d| {
        count += u64::from(d.is_nan() && !is_na_real(d));
    });
    count
}

/// The doubles `x` with a missing cell for each `NaN`.
fn missing_for_nan(x: SEXP) -> Robj {
    let new = super::own(unsafe { Rf_allocVector(SEXPTYPE::REALSXP, xlen(x) as isize) });
    let to = unsafe { REAL(new.get()) };
    // SAFETY: `new` has the length of `x`, and `for_reals()` gives each place of `x` once.
    for_reals(x, 0, xlen(x), |i, d| unsafe {
        *to.add(i) = if d.is_nan() { NA_REAL } else { d };
    });
    new
}

/// The table value `h` with a missing value for each `NaN` of the columns `columns`, or the
/// refusal.
fn without_nan(h: &Held, columns: SEXP) -> Result<std::result::Result<Robj, Robj>> {
    let mut left = None;
    let made = converted(h, columns, &mut left)?;
    if let (Ok(_), Some(t)) = (&made, left) {
        crate::conversion::note_type_changed(t);
    }
    Ok(made)
}

/// [`without_nan()`], which sets `left` where the result leaves the type of `h`.
fn converted(
    h: &Held,
    columns: SEXP,
    left: &mut Option<TypeChanged>,
) -> Result<std::result::Result<Robj, Robj>> {
    let named = !is_null(columns);
    let at: Vec<usize> = match named {
        false => (0..h.names.len()).collect(),
        true => match column_positions(columns, h) {
            Ok(at) => at.into_iter().map(|k| k as usize).collect(),
            Err(e) => return Ok(Err(columns_refusal(e, "columns", h, columns))),
        },
    };
    // A type that declares one of the columns without missing values does not take the
    // result, which is a raven.
    let is_refusing = |&at: &usize| {
        let ty = h.declared(Some(at), &h.name(at)).map(|c| &c.ty);
        let is_double = column_kind(h.column(at)) == Some(ColumnKind::Double);
        is_double && ty.is_some_and(|t| !t.admits_missing())
    };
    let refusing = at.iter().copied().filter(is_refusing);
    let refusing: Vec<String> = refusing.map(|at| h.name(at).to_string()).collect();
    if !refusing.is_empty() {
        let (raven, changed) = super::value_as_raven(h, NAN_TO_MISSING.name, refusing)?;
        let held = match Held::from_value(unsafe { raven.get() }) {
            Ok(held) => held,
            Err(e) => return Ok(Err(not_held_refusal_of(e, "x", unsafe { raven.get() }))),
        };
        let made = converted(&held, columns, left);
        *left = changed;
        return made;
    }
    let function = NAN_TO_MISSING.name;
    let budget = match call_budget(function) {
        Ok(budget) => budget,
        Err(refused) => return Ok(Err(refused)),
    };
    let (mut names, mut made, mut types) = (Vec::new(), Vec::new(), Vec::new());
    let (mut counts, mut bytes) = (Vec::new(), 0);
    for at in at {
        let (v, name) = (h.column(at), h.name(at));
        let kind = column_kind(v);
        match kind {
            Some(ColumnKind::Double) => {}
            Some(ColumnKind::Integer) => continue,
            Some(held) if named => {
                let column = name.to_string();
                let refused = ColumnsRefusal::NoNan { column, held };
                return Ok(Err(refusal(&Diagnostic::refusal(
                    &refused,
                    &refusal_syntax(),
                ))));
            }
            _ => continue,
        }
        let count = nan_count(v);
        let declared = h.declared(Some(at), &name).is_some();
        let stored = h.meta.stored_type(at).cloned();
        let ty: Option<FieldType> = optional(stored.clone()).filter(|_| !declared);
        // A column without `NaN` whose type admits missing values stays as it is.
        if count == 0 && (declared || ty == stored) {
            continue;
        }
        let new = match count {
            0 => unsafe { Robj::from_sexp(v) },
            count => {
                bytes += 8 * h.rows;
                if let Err(m) = budget.admit(rtemis_r8::memory::WITHOUT_NAN, bytes) {
                    return Ok(Err(refusal(&memory_refused(function, &m, Some(h.rows)))));
                }
                counts.push((name.to_string(), count));
                missing_for_nan(v)
            }
        };
        names.push(name);
        made.push(new);
        types.push(ty);
    }
    if names.is_empty() {
        return Ok(Ok(unsafe { Robj::from_sexp(h.x) }));
    }
    let keys: Vec<&str> = names.iter().map(|n| &**n).collect();
    let columns: Vec<SEXP> = made.iter().map(|v| unsafe { v.get() }).collect();
    // A unique column holds one `NaN` at most, and missing cells may repeat.
    let converts = vec![Conversion::Distinct; keys.len()];
    let set = set_columns(
        h,
        &keys,
        &columns,
        &[],
        &types,
        &[],
        &[],
        &[],
        None,
        &[],
        &converts,
    )?;
    Ok(match set {
        Ok(v) => {
            if let Some(m) = budget.share() {
                crate::conversion::note_memory_share(m);
            }
            if !counts.is_empty() {
                crate::conversion::note_nan_made_missing(NanMadeMissing {
                    columns: counts,
                    rows: h.rows,
                });
            }
            Ok(v)
        }
        Err(NotAssigned::Refused(r)) => Err(refusal(&r.diagnostic(&refusal_syntax()))),
        Err(NotAssigned::Memory(m)) => Err(refusal(&memory_refused(function, &m, Some(h.rows)))),
        Err(NotAssigned::Problems(errors)) => Err(problems(&errors)?),
    })
}
