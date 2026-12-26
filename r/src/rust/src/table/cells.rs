//! `x[i, j] <- value` of a table: the cells of the rows `i` of the named
//! columns `j` take `value`, as `x$a[i] <- value` writes them for each column
//! `a`. The core chooses the storage of the new cells in each column
//! ([`StoredAs::of()`]) from the host's description of the column and of the
//! value; this module describes them, splices the cells into a copy of the
//! column in that storage, and passes the new columns to the write of whole
//! columns ([`super::written()`] of [`AssignCall::WriteCells`]), which checks
//! the written rows against the columns' types and the rules that read them,
//! or every row where the core's description of the part names none
//! ([`rtemis_r8::table::part::Part::rows`]).

use std::borrow::Cow;

use extendr_api::Result;
use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_ffi::{
    INTEGER, LOGICAL, R_NaReal, R_NaString, R_compute_identical, R_xlen_t, REAL, Rf_allocVector,
    Rf_duplicate, SET_STRING_ELT, SEXPTYPE, STRING_ELT,
};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::relations::{Operation, OperationRefused};
use rtemis_r8::diagnostic::tables::{Check, Internal};
use rtemis_r8::ir::{ColumnDef, FieldDef, FieldType};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::ChosenFor;
use rtemis_r8::table::assign::cells::{
    ColumnCells, GivenCells, StoredAs, closed_to_levels, whole_integers,
};
use rtemis_r8::table::assign::{AssignCall, NotAssigned, WriteRefusal};
use rtemis_r8::table::part::number_rows;
use rtemis_r8::tree::first_repeated;
use rtemis_r8::validate::{Change, ValueError};

use super::{
    Held, NotHeld, choose, column_positions, columns_refusal, held_column_type, memory_refused,
    named_list, not_held_refusal, positions, refusal, rows_refusal,
};
use crate::construct::{problems, with_cache};
use crate::rview::{
    RView, attr, inherits, is_null, set_rows, sexptype, sym_class, sym_levels, sym_tzone, xlen,
};

/// The table value `x` with the cells of the rows `i` of the columns `j` set to
/// `value`, for `x[i, j] <- value`: `i` is `NULL` for every row, row positions,
/// a logical vector of the rows, or a list of one `rule()`; `j` names columns
/// that the table has, or gives their positions. R8's C routine `set_cells`
/// passes an index that the call gives as `NULL` as `integer(0)`, no row or no
/// column.
///
/// @param x An R8 table.
/// @param i The rows, or `NULL`.
/// @param j The columns.
/// @param value The new cells: one value, or one for each row of `i`.
/// @param written Language object: `i` as the user's call writes it, which
///   the refusal of a logical index with missing elements names; `NULL`
///   without `i`.
/// @return The new value, the problems of its columns (class `r8_problems`),
///   or a refusal (class `r8_refused`).
/// @keywords internal
/// @noRd
#[extendr]
fn r8_set_cells(x: Robj, i: Robj, j: Robj, value: Robj, written: Robj) -> Result<Robj> {
    let (xs, is, js, vs) = unsafe { (x.get(), i.get(), j.get(), value.get()) };
    let written = unsafe { written.get() };
    crate::interrupt::interruptible(xs, || set_cells(xs, is, js, vs, written))
}

/// [`r8_set_cells()`].
fn set_cells(x: SEXP, is: SEXP, js: SEXP, value: SEXP, written: SEXP) -> Result<Robj> {
    // A value made under another declaration of its type is refused with the
    // problem `declaration_changed`, as a write of whole columns refuses it.
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(NotHeld::Other(m)) => return problems(&[super::declaration_changed(&m)]),
        Err(e) => return Ok(not_held_refusal(e, x)),
    };
    // A name that the table lacks is a column that `r8set()` adds. Each name
    // is found by the address of its string, so that a write of a wide table
    // reads no other name; a missing name, a name given twice, and positions
    // take the reader of positions, and its refusal.
    let asked = crate::rview::strings(js);
    let mut cols: Vec<usize> = Vec::with_capacity(asked.len());
    for k in asked.iter().flatten() {
        let Some(p) = h.position(k) else {
            return Ok(refusal(&WriteRefusal::added(k).diagnostic(&RSyntax)));
        };
        cols.push(p);
    }
    let texts = asked.iter().map(|a| a.as_deref().unwrap_or_default());
    if cols.is_empty() || cols.len() != asked.len() || first_repeated(texts).is_some() {
        cols = match column_positions(js, &h) {
            Ok(at) => at.into_iter().map(|p| p as usize).collect(),
            Err(e) => return Ok(columns_refusal(e, "j", &h, js)),
        };
    }
    let n = h.rows as usize;
    let at: Vec<u32> = if is_null(is) {
        (0..n as u32).collect()
    } else {
        let asked = if sexptype(is) == SEXPTYPE::VECSXP {
            choose(&h, x, is, "base::[<-", ChosenFor::Write)
        } else {
            positions(is, n)
        };
        match asked {
            Ok(at) => at,
            Err(e) => return Ok(rows_refusal(e, "i", n, is, written)),
        }
    };
    let len = xlen(value);
    if len != 1 && len != at.len() {
        let refused = OperationRefused {
            operation: Operation::CellsValueLength {
                values: len as u64,
                rows: at.len() as u64,
            },
            what: None,
            name: None,
        };
        return Ok(refusal(&Diagnostic::condition(&refused, &RSyntax)));
    }
    let lookup = &*h.docs;
    let mut made: Vec<Change> = Vec::new();
    let mut new: Vec<Robj> = Vec::with_capacity(cols.len());
    let given = given_cells(value);
    let names: Vec<Cow<'static, str>> = cols.iter().map(|&c| h.name(c)).collect();
    for (&c, k) in cols.iter().zip(&names) {
        let k = &**k;
        let col = h.column(c);
        let same = same_storage(col, value);
        let zone = inherits(col, "POSIXct").then(|| crate::rview::host_zone(col));
        let stored = StoredAs::of(column_cells(col), given, same, zone.as_ref(), || {
            held_column_type(&h, Some(c), k)
                .map(|t| closed_to_levels(Cow::Owned(t), || levels(col)))
        });
        let spliced = match stored {
            Some(StoredAs::Given) => splice(col, value, &at),
            Some(StoredAs::Missing) => splice_missing(col, &at),
            // The write checks the cells against the column's type at their
            // rows; the check alone gives the change of storage.
            Some(StoredAs::Doubles(ty)) => {
                let (_, changes) = alone(&h, c, k, &ty, value, lookup)?;
                made.extend(changes);
                let doubles = as_doubles(value);
                splice(col, unsafe { doubles.get() }, &at)
            }
            Some(StoredAs::Integers(ty)) => {
                let (_, changes) = alone(&h, c, k, &ty, value, lookup)?;
                made.extend(changes);
                let ints =
                    own(unsafe { Rf_allocVector(SEXPTYPE::INTSXP, xlen(value) as R_xlen_t) });
                whole_integers(doubles(value), integers_mut(unsafe { ints.get() }));
                splice(col, unsafe { ints.get() }, &at)
            }
            // The write of a column of doubles refuses the fractions at their
            // rows.
            Some(StoredAs::Fractions) => spliced_doubles(col, value, &at),
            Some(StoredAs::ByType(ty)) => {
                let (mut checked, changes) = alone(&h, c, k, &ty, value, lookup)?;
                if !checked.is_empty() {
                    number_rows(&mut checked, &at, xlen(value));
                    super::withhold_own_levels(&mut checked, &h, &|_| false);
                    return problems(&checked);
                }
                // A value that the column's type admits in another storage,
                // such as texts that name levels of a factor column, is
                // spliced in the stored form that construction gives it, with
                // the message of each change.
                match crate::construct::normalize(value, &ty, lookup)? {
                    Some(stored) if same_storage(col, unsafe { stored.get() }) => {
                        made.extend(changes);
                        splice(col, unsafe { stored.get() }, &at)
                    }
                    _ => return Ok(cells_stored_refusal(k)),
                }
            }
            // A column whose type does not read has no stored form of cells.
            None => return Ok(cells_stored_refusal(k)),
        };
        new.push(spliced);
    }
    let changes: Vec<(&str, SEXP)> = names
        .iter()
        .zip(&new)
        .map(|(k, v)| (&**k, unsafe { v.get() }))
        .collect();
    // Without `i`, the write is of whole columns, as `x$a <- value` is, and
    // drops their facts.
    let call = if is_null(is) {
        AssignCall::Write
    } else {
        AssignCall::WriteCells { rows: &at }
    };
    match super::written(&h, &changes, call)? {
        Ok((v, more)) => {
            made.extend(more);
            if !made.is_empty() {
                let type_name = crate::value::type_name(x).unwrap_or_default();
                crate::conversion::note(
                    crate::conversion::given_values_of_type(&type_name, ""),
                    made,
                );
            }
            Ok(v)
        }
        Err(NotAssigned::Refused(r)) => Ok(refusal(&r.diagnostic(&RSyntax))),
        Err(NotAssigned::Problems(errors)) => problems(&errors),
        Err(NotAssigned::Memory(m)) => Ok(refusal(&memory_refused("base::[<-", &m, Some(h.rows)))),
    }
}

/// The problems of `value` checked alone as the column `k`, at `at` of `h`, of the
/// type `ty`, and the changes that its stored form makes, as the write of a column checks it.
fn alone(
    h: &Held,
    at: usize,
    k: &str,
    ty: &FieldType,
    value: SEXP,
    lookup: &dyn rtemis_r8::rules::TypeLookup,
) -> Result<(Vec<ValueError>, Vec<Change>)> {
    let draft = named_list(&[value], &[k]);
    set_rows(unsafe { draft.get() }, xlen(value) as u64);
    let name =
        rtemis_r8::name::Name::column(k).map_err(|e| extendr_api::Error::Other(e.to_string()))?;
    let sensitive = h.is_sensitive(at, k);
    let columns = [ColumnDef::new(FieldDef {
        sensitive,
        ..FieldDef::new(name, ty.clone())
    })];
    let checked = with_cache(|cache| {
        crate::checks::check_table_access(
            RView::Draft(unsafe { draft.get() }, "", None),
            &columns,
            true,
            &[],
            lookup,
            cache,
            crate::conversion::options(),
        )
    });
    Ok((checked.errors, checked.changes))
}

/// Whether `v` is an R vector of the type `t` without a class.
fn plain(v: SEXP, t: SEXPTYPE) -> bool {
    sexptype(v) == t && is_null(attr(v, sym_class()))
}

/// Whether `value` has the storage of the column `col`: one R type, one class,
/// the same levels, and the same zone, an absent zone and `""` being one.
fn same_storage(col: SEXP, value: SEXP) -> bool {
    let identical =
        |a: SEXP, b: SEXP| unsafe { R_compute_identical(a, b, 16) } == extendr_ffi::Rboolean::TRUE;
    let zone = |v: SEXP| {
        let z = attr(v, sym_tzone());
        crate::rview::strings(z)
            .into_iter()
            .flatten()
            .next()
            .map(|s| s.to_string())
            .unwrap_or_default()
    };
    sexptype(col) == sexptype(value)
        && identical(attr(col, sym_class()), attr(value, sym_class()))
        && identical(attr(col, sym_levels()), attr(value, sym_levels()))
        && (!inherits(col, "POSIXct") || zone(col) == zone(value))
}

/// The column `col` as [`StoredAs::of()`] reads it.
fn column_cells(col: SEXP) -> ColumnCells {
    if plain(col, SEXPTYPE::INTSXP) {
        ColumnCells::Integers
    } else if plain(col, SEXPTYPE::REALSXP) {
        ColumnCells::Doubles
    } else {
        ColumnCells::Other
    }
}

/// The levels of the factor `col`, or `None` for another column.
fn levels(col: SEXP) -> Option<Box<[Box<str>]>> {
    inherits(col, "factor").then(|| {
        let held = crate::rview::strings(attr(col, sym_levels()));
        held.into_iter().flatten().map(Box::from).collect()
    })
}

/// The value `value` as [`StoredAs::of()`] reads it.
fn given_cells<'a>(value: SEXP) -> GivenCells<'a> {
    if plain(value, SEXPTYPE::INTSXP) {
        GivenCells::Integers
    } else if plain(value, SEXPTYPE::REALSXP) {
        GivenCells::Doubles(doubles(value))
    } else if plain(value, SEXPTYPE::LGLSXP) && crate::rview::logical_na_alone(value) {
        GivenCells::Missing
    } else {
        GivenCells::Other
    }
}

/// The cells of the double vector `v`, which the caller keeps protected.
fn doubles<'a>(v: SEXP) -> &'a [f64] {
    let n = xlen(v);
    if n == 0 {
        return &[];
    }
    unsafe { std::slice::from_raw_parts(REAL(v), n) }
}

/// The cells of the new integer vector `v`, to write.
fn integers_mut<'a>(v: SEXP) -> &'a mut [i32] {
    let n = xlen(v);
    if n == 0 {
        return &mut [];
    }
    unsafe { std::slice::from_raw_parts_mut(INTEGER(v), n) }
}

/// A column of doubles of the plain integers `col`, missing for `NA`, whose
/// cells at `at` take the doubles `value`, one for every row or one for each
/// row of `at`, in one pass over the column.
fn spliced_doubles(col: SEXP, value: SEXP, at: &[u32]) -> Robj {
    let out = as_doubles(col);
    let o = unsafe { out.get() };
    let v = doubles(value);
    let one = v.len() == 1;
    for (k, &r) in at.iter().enumerate() {
        unsafe { *REAL(o).add(r as usize) = v[if one { 0 } else { k }] };
    }
    out
}

/// The doubles of the plain integers `v`, missing for `NA`.
fn as_doubles(v: SEXP) -> Robj {
    let n = xlen(v);
    let kept = own(unsafe { Rf_allocVector(SEXPTYPE::REALSXP, n as R_xlen_t) });
    let out = unsafe { kept.get() };
    for i in 0..n {
        let x = unsafe { *INTEGER(v).add(i) };
        let d = if x == i32::MIN {
            unsafe { R_NaReal }
        } else {
            f64::from(x)
        };
        unsafe { *REAL(out).add(i) = d };
    }
    kept
}

/// A copy of the column `col` whose cells at `at` take the cells of `value`, of
/// the column's storage: one value for every row, or one for each row of `at`,
/// in order.
fn splice(col: SEXP, value: SEXP, at: &[u32]) -> Robj {
    let out = own(unsafe { Rf_duplicate(col) });
    let o = unsafe { out.get() };
    let one = xlen(value) == 1;
    let from = |k: usize| if one { 0 } else { k };
    unsafe {
        match sexptype(o) {
            SEXPTYPE::LGLSXP => {
                for (k, &r) in at.iter().enumerate() {
                    *LOGICAL(o).add(r as usize) = *LOGICAL(value).add(from(k));
                }
            }
            SEXPTYPE::INTSXP => {
                for (k, &r) in at.iter().enumerate() {
                    *INTEGER(o).add(r as usize) = *INTEGER(value).add(from(k));
                }
            }
            SEXPTYPE::REALSXP => {
                for (k, &r) in at.iter().enumerate() {
                    *REAL(o).add(r as usize) = *REAL(value).add(from(k));
                }
            }
            SEXPTYPE::STRSXP => {
                for (k, &r) in at.iter().enumerate() {
                    SET_STRING_ELT(o, r as R_xlen_t, STRING_ELT(value, from(k) as R_xlen_t));
                }
            }
            _ => {}
        }
    }
    out
}

/// A copy of the column `col` whose cells at `at` are missing.
fn splice_missing(col: SEXP, at: &[u32]) -> Robj {
    let out = own(unsafe { Rf_duplicate(col) });
    let o = unsafe { out.get() };
    unsafe {
        match sexptype(o) {
            SEXPTYPE::LGLSXP => at
                .iter()
                .for_each(|&r| *LOGICAL(o).add(r as usize) = i32::MIN),
            SEXPTYPE::INTSXP => at
                .iter()
                .for_each(|&r| *INTEGER(o).add(r as usize) = i32::MIN),
            SEXPTYPE::REALSXP => at.iter().for_each(|&r| *REAL(o).add(r as usize) = R_NaReal),
            SEXPTYPE::STRSXP => at
                .iter()
                .for_each(|&r| SET_STRING_ELT(o, r as R_xlen_t, R_NaString)),
            _ => {}
        }
    }
    out
}

/// The R object `x`, protected while the result lives.
fn own(x: SEXP) -> Robj {
    unsafe { Robj::from_sexp(x) }
}

extendr_module! {
    mod cells;
    fn r8_set_cells;
}

/// R8's internal error of the check of the stored form of the cells written
/// to the column `k` (`Check::CellsStored`), which the core words.
fn cells_stored_refusal(k: &str) -> Robj {
    let check = Check::CellsStored {
        column: k.to_string(),
    };
    refusal(&Diagnostic::condition(
        &Internal::of(&check, &RSyntax),
        &RSyntax,
    ))
}
