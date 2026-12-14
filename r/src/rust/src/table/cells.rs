//! `x[i, j] <- value` of a table: the cells of the rows `i` of the named
//! columns `j` take `value`, as `x$a[i] <- value` writes them for each column
//! `a`. Each column keeps its type: the new cells are spliced into a copy of
//! the column in the column's storage, and the new columns go through the
//! write of whole columns ([`super::write_columns()`]), which checks them
//! against their types and the rules that read them once.
//!
//! A value of the column's storage is spliced as it is; a logical vector of
//! missing values gives missing cells of any kind; an integer value of a
//! double column is stored as doubles, and whole doubles of an integer column
//! as integers, each with the message of the change. Doubles of an integer
//! column that are not all whole give a column of doubles, which the write
//! refuses at the rows of the fractions (`not_integer`). Any other value is
//! checked alone against the column's type: a value that the type admits in
//! another storage, such as texts that name levels of a factor column or a
//! `Date` held as integers, is spliced in its stored form with the message of
//! each change, and the type refuses any other, such as a text that names no
//! level (`not_a_level`), a factor of other levels, or a date-time of another
//! zone than the column's.
//!
//! spec: R8/class-system#writes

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
use rtemis_r8::validate::{Change, ValueError};

use super::{
    Held, IndexPart, choose, column_positions, held_column_type, named_list, not_asked_refusal,
    not_held_refusal, positions, refusal, rows_refusal, write_columns,
};
use crate::construct::{problems, with_cache};
use crate::rview::{
    RView, attr, inherits, is_null, set_rows, sexptype, sym_class, sym_levels, sym_tzone, xlen,
};

/// The table value `x` with the cells of the rows `i` of the columns `j` set to
/// `value`, for `x[i, j] <- value`: `i` is `NULL` for every row, row positions,
/// a logical vector of the rows, or a list of one `rule()`; `j` names columns
/// that the table has, or gives their positions.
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
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(not_held_refusal(e, x)),
    };
    // A name that the table lacks is a column that `r8set()` adds.
    if sexptype(js) == SEXPTYPE::STRSXP {
        for k in crate::rview::strings(js).into_iter().flatten() {
            if !h.names.contains(&k) {
                return Ok(operation_refusal(
                    Operation::ColumnAddedByWrite,
                    Some(k.to_string()),
                ));
            }
        }
    }
    let cols: Vec<usize> = match column_positions(js, &h.names) {
        Ok(at) => at.into_iter().map(|p| p as usize).collect(),
        Err(e) => {
            return Ok(not_asked_refusal(
                e,
                "j",
                IndexPart::Column,
                &h.names,
                h.names.len(),
                js,
            ));
        }
    };
    let n = h.rows as usize;
    let at: Vec<u32> = if is_null(is) {
        (0..n as u32).collect()
    } else {
        let asked = if sexptype(is) == SEXPTYPE::VECSXP {
            choose(&h, x, is)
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
        return Ok(operation_refusal(
            Operation::CellsValueLength {
                values: len as u64,
                rows: at.len() as u64,
            },
            None,
        ));
    }
    let lookup = &*h.docs;
    let mut made: Vec<Change> = Vec::new();
    let mut new: Vec<Robj> = Vec::with_capacity(cols.len());
    for &c in &cols {
        let k = &*h.names[c];
        let col = h.column(c);
        let spliced = if same_storage(col, value) {
            splice(col, value, &at)
        } else if all_missing_logical(value) {
            splice_missing(col, &at)
        } else if plain(col, SEXPTYPE::REALSXP) && plain(value, SEXPTYPE::INTSXP) {
            // The write checks the cells against the column's type at their
            // rows; the check alone gives the change of storage.
            let ty = held_column_type(&h, k).unwrap_or(FieldType::Double(Default::default()));
            let (_, changes) = alone(&h, k, &ty, value, lookup)?;
            made.extend(changes);
            let doubles = as_doubles(value);
            splice(col, unsafe { doubles.get() }, &at)
        } else if plain(col, SEXPTYPE::INTSXP) && plain(value, SEXPTYPE::REALSXP) {
            match whole_integers(value) {
                Some(ints) => {
                    let ty =
                        held_column_type(&h, k).unwrap_or(FieldType::Integer(Default::default()));
                    let (_, changes) = alone(&h, k, &ty, value, lookup)?;
                    made.extend(changes);
                    splice(col, unsafe { ints.get() }, &at)
                }
                // The write of a column of doubles refuses the fractions at
                // their rows.
                None => {
                    let doubles = as_doubles(col);
                    splice(unsafe { doubles.get() }, value, &at)
                }
            }
        } else {
            let Some(ty) = held_column_type(&h, k) else {
                return Err(extendr_api::Error::Other(format!(
                    "the type of the column `{k}` does not read"
                )));
            };
            let ty = of_cells(ty, col);
            let (checked, changes) = alone(&h, k, &ty, value, lookup)?;
            if !checked.is_empty() {
                return problems(&at_rows(checked, &at, xlen(value)));
            }
            // A value that the column's type admits in another storage, such
            // as texts that name levels of a factor column, is spliced in the
            // stored form that construction gives it, with the message of
            // each change. spec: R8/class-system#writes
            match crate::construct::normalize(value, &ty, lookup)? {
                Some(stored) if same_storage(col, unsafe { stored.get() }) => {
                    made.extend(changes);
                    splice(col, unsafe { stored.get() }, &at)
                }
                _ => {
                    return Ok(refusal(&Diagnostic::condition(
                        &Internal::of(
                            &Check::CellsStored {
                                column: k.to_string(),
                            },
                            &RSyntax,
                        ),
                        &RSyntax,
                    )));
                }
            }
        };
        new.push(spliced);
    }
    let changes: Vec<(&str, SEXP)> = cols
        .iter()
        .zip(&new)
        .map(|(&c, v)| (&*h.names[c], unsafe { v.get() }))
        .collect();
    match write_columns(x, &changes)? {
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
        Err(errors) => problems(&errors),
    }
}

/// The refusal of the operation `operation`, which reads the name `name`.
fn operation_refusal(operation: Operation, name: Option<String>) -> Robj {
    let d = Diagnostic::condition(
        &OperationRefused {
            operation,
            what: None,
            name,
        },
        &RSyntax,
    );
    refusal(&d)
}

/// The problems of `value` checked alone as the column `k` of the type `ty`, and
/// the changes that its stored form makes, as the write of a column checks it.
fn alone(
    h: &Held,
    k: &str,
    ty: &FieldType,
    value: SEXP,
    lookup: &dyn rtemis_r8::rules::TypeLookup,
) -> Result<(Vec<ValueError>, Vec<Change>)> {
    let draft = named_list(&[value], &[k]);
    set_rows(unsafe { draft.get() }, xlen(value) as u64);
    let columns = [ColumnDef {
        field: FieldDef {
            name: rtemis_r8::name::Name::column(k)
                .map_err(|e| extendr_api::Error::Other(e.to_string()))?,
            ty: ty.clone(),
            default: None,
            description: "".into(),
            sensitive: h
                .def()
                .columns
                .iter()
                .any(|c| c.name.as_str() == k && c.sensitive),
            unit: None,
            resolve: None,
            inherited_from: None,
            extensions: None,
        },
        unique: false,
        required: true,
    }];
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

/// The problems of a value checked alone (`alone()`), each at the row of the
/// table that its cell writes: the element `e` of a value of one cell for each
/// row of `at` is the row `at[e]`, and the one cell of a value of length 1 is
/// the first row that it writes, `at[0]`. A problem without an element, such
/// as a value of another kind, keeps its path. spec: R8/class-system#writes
fn at_rows(errors: Vec<ValueError>, at: &[u32], len: usize) -> Vec<ValueError> {
    use rtemis_r8::problem::{Segment, pointer};
    errors
        .into_iter()
        .map(|mut e| {
            let row = e.segments.iter_mut().find_map(|s| match s {
                Segment::Element(i, _) => Some(i),
                _ => None,
            });
            if let Some(i) = row {
                let k = if len == 1 { 0 } else { *i as usize };
                if let Some(&r) = at.get(k) {
                    *i = u64::from(r);
                    e.path = pointer(&e.segments);
                }
            }
            e
        })
        .collect()
}

/// The type of the cells of the column `col` of the type `ty`: the cells of a
/// column of `type_posixct_open()` share the column's zone, so that a cell of
/// another zone is refused (`zone_mismatch`); any other type is its own.
/// spec: R8/class-system#writes
fn of_cells(ty: FieldType, col: SEXP) -> FieldType {
    match ty {
        FieldType::Option { inner } => FieldType::Option {
            inner: Box::new(of_cells(*inner, col)),
        },
        FieldType::PosixctOpen {
            round_to_microsecond,
        } if inherits(col, "POSIXct") => FieldType::Posixct {
            zone: crate::rview::host_zone(col).name().map(Into::into),
            round_to_microsecond,
        },
        ty => ty,
    }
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

/// Whether `value` is a logical vector of missing values alone, R's `NA`.
fn all_missing_logical(value: SEXP) -> bool {
    plain(value, SEXPTYPE::LGLSXP)
        && (0..xlen(value)).all(|i| unsafe { *LOGICAL(value).add(i) } == i32::MIN)
}

/// The integers of the whole doubles `value`, all within R's integers, missing
/// for `NA`; `None` where one is a fraction, `NaN`, infinite, or outside them.
fn whole_integers(value: SEXP) -> Option<Robj> {
    let n = xlen(value);
    let kept = own(unsafe { Rf_allocVector(SEXPTYPE::INTSXP, n as R_xlen_t) });
    let out = unsafe { kept.get() };
    for i in 0..n {
        let d = unsafe { *REAL(value).add(i) };
        let cell = if d.to_bits() == unsafe { R_NaReal }.to_bits() {
            i32::MIN
        } else if d.is_finite() && d.fract() == 0.0 && d.abs() <= f64::from(i32::MAX) {
            d as i32
        } else {
            return None;
        };
        unsafe { *INTEGER(out).add(i) = cell };
    }
    Some(kept)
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
