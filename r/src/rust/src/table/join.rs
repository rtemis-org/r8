//! The join of two table values, `r8join()`: the core decides the rows, the
//! columns, the result's type and metadata, and the rules
//! (`rtemis_r8::table::join`); this module reads the two values, gathers the
//! cells, and makes the value.
//!
//! spec: R8/joins#the-result

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{
    INTEGER, INTEGER_ELT, LOGICAL, LOGICAL_ELT, R_xlen_t, REAL, REAL_ELT, Rf_coerceVector,
    Rf_protect, Rf_unprotect, SET_STRING_ELT, SEXPTYPE, STRING_ELT, VECTOR_ELT,
};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::ir::TypeDef;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::table::join::{How, Join, Joined, MustMatch, NONE, Relationship, Source};

use super::{
    Held, gather_at, internal, not_held_refusal_of, raven, refusal, threads, value_of,
    with_columns, with_threads,
};
use crate::rview::{RView, is_null, sexptype, strings};

/// The join of the table values `x` and `y` by the keys `by` of `x` and
/// `by_y` of `y`: the rows of the kind `how`, checked against `relationship`
/// and `must_match`, with `suffix_y` on the names of the columns of `y` that
/// `x` holds. The result is a value of the type of `x` where the call
/// guarantees one, and a raven otherwise; a semi and an anti join keep the
/// identity of `x`. The keys that the call takes by default, the rules that
/// the result keeps and leaves, and the column types that it changes are
/// noted for the call's messages (`join_by_default`, `join_rules`,
/// `join_types`).
///
/// @param x,y Values of tables.
/// @param by Optional Character: The key columns of `x`; `NULL` for the
///   names that `x` and `y` share.
/// @param by_y Optional Character: The key columns of `y`, in the order of
///   `by`; `NULL` for the names of `by`.
/// @param how Character: The kind of join.
/// @param relationship Character: How many rows of the other table each row
///   may match.
/// @param must_match Character: The tables whose every row matches.
/// @param suffix_y Optional Character: The suffix of the names of the columns
///   of `y` that `x` holds.
/// @param threads Integer: The threads that the keys, the matches, and the
///   gathering may use.
/// @return The value, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn r8_table_join(
    x: Robj,
    y: Robj,
    by: Robj,
    by_y: Robj,
    how: &str,
    relationship: &str,
    must_match: &str,
    suffix_y: Robj,
    threads: i32,
) -> Result<Robj> {
    let (x, y) = unsafe { (x.get(), y.get()) };
    let long = crate::interrupt::long(x) || crate::interrupt::long(y);
    with_threads(threads, || {
        crate::interrupt::interruptible_if(long, || {
            table_join(
                x,
                y,
                unsafe { by.get() },
                unsafe { by_y.get() },
                (how, relationship, must_match),
                unsafe { suffix_y.get() },
            )
        })
    })
}

/// The strings of the character vector `x`, `None` for `NULL`; the empty
/// string stands for a missing one, which names no column.
fn names_arg(x: SEXP) -> Option<Vec<String>> {
    (!is_null(x)).then(|| {
        strings(x)
            .into_iter()
            .map(|s| s.map(|s| s.into_owned()).unwrap_or_default())
            .collect()
    })
}

/// [`r8_table_join`]. The caller keeps `x`, `y`, and the arguments protected
/// for the call.
fn table_join(
    x: SEXP,
    y: SEXP,
    by: SEXP,
    by_y: SEXP,
    (how, relationship, must_match): (&str, &str, &str),
    suffix_y: SEXP,
) -> Result<Robj> {
    let hx = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(not_held_refusal_of(e, "x", x)),
    };
    let hy = match Held::from_value(y) {
        Ok(h) => h,
        Err(e) => return Ok(not_held_refusal_of(e, "y", y)),
    };
    let (Some(how), Some(relationship), Some(must_match)) = (
        How::parse(how),
        Relationship::parse(relationship),
        MustMatch::parse(must_match),
    ) else {
        return Ok(internal(
            "the arguments of the join",
            &format!("how = {how}, relationship = {relationship}, must_match = {must_match}"),
        ));
    };
    let by = names_arg(by);
    let by: Option<Vec<&str>> = by.as_ref().map(|b| b.iter().map(String::as_str).collect());
    let by_y = names_arg(by_y);
    let by_y: Option<Vec<&str>> = by_y
        .as_ref()
        .map(|b| b.iter().map(String::as_str).collect());
    let suffix_y = names_arg(suffix_y).and_then(|s| s.into_iter().next());
    let call = Join {
        by: by.as_deref(),
        by_y: by_y.as_deref(),
        how,
        relationship,
        must_match,
        suffix_y: suffix_y.as_deref(),
        threads: threads(),
    };
    let joined = match rtemis_r8::table::join::join(
        RView::Whole(x),
        hx.def(),
        RView::Whole(y),
        hy.def(),
        &call,
    ) {
        Ok(j) => j,
        Err(e) => {
            let mut d = Diagnostic::refusal(&e, &RSyntax);
            d.function = Some("R8::join".to_string());
            return Ok(refusal(&d));
        }
    };
    if let Some(d) = joined.default_keys.clone() {
        crate::conversion::note_default_keys(d);
    }
    crate::conversion::note_join_rules(joined.table.rules.clone());
    crate::conversion::note_join_types(joined.table.types.clone());
    if how.filters() {
        return rows_of_x(&hx, &joined);
    }
    joined_value(&hx, &hy, joined)
}

/// The value of a semi and an anti join: the rows of `x` that `joined` gives,
/// every column of `x` in its place, of the type and the identity of `x`
/// ([`with_columns`]).
fn rows_of_x(hx: &Held, joined: &Joined) -> Result<Robj> {
    let cols: Vec<usize> = (0..hx.names.len()).collect();
    match &joined.x_rows {
        None => with_columns(hx, &cols, hx.rows, &|i| hx.column(i), None),
        Some(at) => {
            let from: Vec<SEXP> = cols.iter().map(|&k| hx.column(k)).collect();
            let rows = gather_at(&from, at, false);
            with_columns(
                hx,
                &cols,
                at.len() as u64,
                &|i| unsafe { VECTOR_ELT(rows.get(), i as R_xlen_t) },
                None,
            )
        }
    }
}

/// The value of a left, an inner, a right, and a full join: each column of
/// the result from its source in `joined`, the columns of `x` shared where
/// its rows are the rows of `x`, each once and in order, and gathered
/// otherwise, with a missing cell at a row that only `y` has; the columns of
/// `y` gathered, with a missing cell at a row of `x` that matches none; and
/// each key of a right and a full join with the key of `y` at the rows that
/// only `y` has. spec: R8/joins#the-result
fn joined_value(hx: &Held, hy: &Held, joined: Joined) -> Result<Robj> {
    let Joined {
        rows,
        x_rows,
        y_rows,
        columns,
        table,
        ..
    } = joined;
    // The columns of `x`, in its order.
    let x_cols: Vec<SEXP> = (0..hx.names.len()).map(|k| hx.column(k)).collect();
    let x_gathered = x_rows
        .as_deref()
        .map(|at| gather_at(&x_cols, at, at.contains(&NONE)));
    let x_column = |k: usize| match &x_gathered {
        Some(g) => unsafe { VECTOR_ELT(g.get(), k as R_xlen_t) },
        None => x_cols[k],
    };
    // The columns of `y` outside its keys, in the order of the result.
    let y_at = y_rows.as_deref().unwrap_or(&[]);
    let y_used: Vec<usize> = columns
        .iter()
        .filter_map(|c| match c.source {
            Source::Y(j) => Some(j),
            _ => None,
        })
        .collect();
    let y_cols: Vec<SEXP> = y_used.iter().map(|&j| hy.column(j)).collect();
    let y_gathered = gather_at(&y_cols, y_at, y_at.contains(&NONE));
    let mut out: Vec<SEXP> = Vec::with_capacity(columns.len());
    let mut next_y = 0;
    for c in &columns {
        let v = match c.source {
            Source::X(i) => x_column(i),
            Source::Key { x: i, y: j } => {
                let v = x_column(i);
                if let Some(xr) = &x_rows
                    && xr.last() == Some(&NONE)
                {
                    key_of_y_alone(v, hy.column(j), xr, y_at)?;
                }
                v
            }
            Source::Y(_) => {
                let v = unsafe { VECTOR_ELT(y_gathered.get(), next_y as R_xlen_t) };
                next_y += 1;
                v
            }
        };
        out.push(v);
    }
    let q = if table.keeps_type {
        hx.q.clone()
    } else {
        let q = raven();
        if !matches!(hx.docs.find(&q), Some(TypeDef::Table(_))) {
            return Err(Error::Other("`R8::Raven` is not registered".to_string()));
        }
        q
    };
    let names: Vec<&str> = columns.iter().map(|c| c.name.as_str()).collect();
    unsafe {
        let names = Rf_protect(crate::value::strings(&names));
        let value = value_of(&q, &out, names, table.meta, &*hx.docs, rows as u64);
        Rf_unprotect(1);
        value
    }
}

/// Writes into `v`, a key of `x` gathered at the rows `x_rows` of the result,
/// the cells of `y_key`, the key of `y` that it pairs with, at the rows `y_rows`
/// where a row has no row of `x`: the rows that only `y` has, which are the
/// last. The two keys are of one kind (`join_outer_kinds`), and `y_key` takes
/// the storage of `v` where it differs. spec: R8/joins#the-result
fn key_of_y_alone(v: SEXP, y_key: SEXP, x_rows: &[u32], y_rows: &[u32]) -> Result<()> {
    let t = sexptype(v);
    let from: Robj = if sexptype(y_key) == t {
        unsafe { Robj::from_sexp(y_key) }
    } else {
        unsafe {
            let c = Rf_protect(Rf_coerceVector(y_key, t));
            let r = Robj::from_sexp(c);
            Rf_unprotect(1);
            r
        }
    };
    let y_key = unsafe { from.get() };
    let start = x_rows.iter().rposition(|&r| r != NONE).map_or(0, |k| k + 1);
    // The rows of the result that only `y` has, with their rows of `y`.
    let alone = || {
        y_rows[start..x_rows.len()]
            .iter()
            .enumerate()
            .map(move |(k, &j)| (start + k, j as R_xlen_t))
    };
    unsafe {
        match t {
            SEXPTYPE::REALSXP => {
                let p = REAL(v);
                alone().for_each(|(r, j)| *p.add(r) = REAL_ELT(y_key, j));
            }
            SEXPTYPE::INTSXP => {
                let p = INTEGER(v);
                alone().for_each(|(r, j)| *p.add(r) = INTEGER_ELT(y_key, j));
            }
            SEXPTYPE::LGLSXP => {
                let p = LOGICAL(v);
                alone().for_each(|(r, j)| *p.add(r) = LOGICAL_ELT(y_key, j));
            }
            SEXPTYPE::STRSXP => {
                alone().for_each(|(r, j)| SET_STRING_ELT(v, r as R_xlen_t, STRING_ELT(y_key, j)));
            }
            _ => {
                return Err(Error::Other(format!(
                    "a key of a right or a full join is stored as {t:?}"
                )));
            }
        }
    }
    Ok(())
}

extendr_module! {
    mod join;
    fn r8_table_join;
}
