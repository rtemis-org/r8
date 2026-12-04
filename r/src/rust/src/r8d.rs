//! The R8 data file, `.r8d`, of a table value: the bodies of `r8write()` and
//! `r8read()`. `rtemis_r8::r8d` writes and reads the bytes, checks them, and
//! words the refusals and the message of a read; this module gives it the R
//! value and makes the R vectors of the columns read, in the stored forms of
//! their types.
//!
//! spec: R8/r8d#files

use std::fs::File;
use std::path::Path;
use std::sync::Arc;
use std::time::Instant;

use extendr_api::prelude::*;
use extendr_api::{Result, SEXP};
use extendr_ffi::{
    INTEGER, LOGICAL, R_NaString, R_xlen_t, REAL, Rf_allocVector, Rf_protect, Rf_setAttrib,
    Rf_unprotect, SET_STRING_ELT, SET_VECTOR_ELT, SEXPTYPE, STRING_ELT,
};
use rtemis_r8::diagnostic::call::{call, reference};
use rtemis_r8::diagnostic::facts::{Takes, WrongKind};
use rtemis_r8::diagnostic::rules_dropped::RulesDropped;
use rtemis_r8::diagnostic::{Diagnostic, Kind, Object, Severity, Suggestion};
use rtemis_r8::ir::{FieldType, TypeDef};
use rtemis_r8::metadata::{ColumnKind, TableMetadata};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::r8d::{Buffer, Column, R8dError, Reader};
use rtemis_r8::rules::TypeLookup;

use crate::construct::{character, mkchar};
use crate::diagnostic::received_of;
use crate::rview::{RView, is_null, sym_class, sym_levels, sym_tzone};
use crate::table::refusal;

/// R's `NA_real_`.
const NA_REAL: f64 = f64::from_bits(rtemis_r8::abi::NA_DOUBLE_BITS);

/// The function that the messages of `r8read()` name.
const READ: &str = "R8::read";

/// The error of a call that R ended by a jump, which continues once the call
/// returns.
fn stopped() -> extendr_api::Error {
    extendr_api::Error::Other("R8 stopped".to_string())
}

/// The refusal of the file that R names `label`, of the code and the text of
/// `e`.
fn refused(e: &R8dError, label: &str) -> Robj {
    let text = e.text(&format!("`{label}`"));
    refusal(&Diagnostic::coded(
        e.code().to_string(),
        Kind::File,
        Severity::Error,
        &text,
    ))
}

/// The refusal of `x`, an object that is no table value, as an argument of
/// `r8write()`: a data frame and a named list are suggested as the raven of
/// their columns.
fn not_a_table(x: SEXP) -> Robj {
    let s = RSyntax;
    let received = received_of(x);
    let object = received.object;
    let mut d = WrongKind {
        argument: "x".to_string(),
        takes: Takes::Table,
        received,
    }
    .record(&s);
    let raven = match object {
        Object::Table => Some(call("R8::to_raven", &[("x", reference("x"))])),
        Object::List => Some(rtemis_r8::diagnostic::call::splice(
            "R8::Raven",
            reference("x"),
        )),
        _ => None,
    };
    if let Some(r) = raven {
        d.suggestions = vec![Suggestion::call(
            call("R8::write", &[("x", r), ("file", reference("file"))]),
            "writes a raven, an R8 table, of its columns",
        )];
    }
    refusal(&d)
}

/// Writes the table value `x` as the `.r8d` file `file`, under the
/// declarations that it was made under: the registered ones, or those that its
/// identity holds (`rtemis_r8::r8d::write_table_file()`). A new file in the
/// directory of `file` replaces it once written.
///
/// @param x An R8 table value.
/// @param file Character: The path.
/// @param label Character: The file, as a refusal names it.
/// @return `NULL`, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_write_r8d(x: Robj, file: &str, label: &str) -> Result<Robj> {
    let xs = unsafe { x.get() };
    let (Some(id), Some(name)) = (crate::value::id(xs), crate::value::type_name(xs)) else {
        return Ok(not_a_table(xs));
    };
    let Ok(q) = QualifiedName::parse(&name) else {
        return Ok(not_a_table(xs));
    };
    let registry = crate::declare::registry().snapshot();
    let docs = if crate::value::of_registered(id, &q, &*registry) {
        registry
    } else {
        match crate::value::made_under(id) {
            Some(d) => d,
            None => {
                let e = R8dError::Value(
                    "r8d_value",
                    format!(
                        "it is a value of `{q}` made under a declaration that this version of R8 does not read"
                    ),
                );
                return Ok(refused(&e, label));
            }
        }
    };
    let lookup: &dyn TypeLookup = &*docs;
    if !matches!(lookup.find(&q), Some(TypeDef::Table(_))) {
        return Ok(not_a_table(xs));
    }
    crate::interrupt::interruptible_if(true, || {
        let written = crate::value::looking(|| {
            rtemis_r8::r8d::write_table_file(Path::new(file), RView::Whole(xs), &q, lookup)
        });
        match written {
            Some(Ok(())) => Ok(().into()),
            Some(Err(e)) => Ok(refused(&e, label)),
            None => Err(stopped()),
        }
    })
}

/// Reads the `.r8d` file `file` as the table value it holds, of the columns
/// `columns` or every column: the cells of each column read into an R vector
/// in the stored form of its type; the value made under the declarations
/// that the file holds, of the registered declaration where it is the same;
/// and the value validated under them. A read of some columns gives the value
/// that `r8select()` gives of the whole value, and notes the rules that it
/// leaves.
///
/// @param file Character: The path.
/// @param label Character: The file, as the message and a refusal name it.
/// @param columns Optional Character: The columns, by name, each once.
/// @return `list(value = <value>, message = <text>)`, or an object of class
///   `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_read_r8d(file: &str, label: &str, columns: Robj) -> Result<Robj> {
    let start = Instant::now();
    let columns = unsafe { columns.get() };
    crate::interrupt::interruptible_if(true, || read(file, label, columns, start))
}

/// [`r8_read_r8d`].
fn read(file: &str, label: &str, columns: SEXP, start: Instant) -> Result<Robj> {
    let mut reader = match rtemis_r8::r8d::open_file(Path::new(file)) {
        Ok(r) => r,
        Err(e) => return Ok(refused(&e, label)),
    };
    let contents = reader.contents().clone();
    let names: Vec<&str> = contents.columns.iter().map(|c| c.name.as_str()).collect();
    let at: Vec<usize> = if is_null(columns) {
        (0..names.len()).collect()
    } else {
        match crate::table::named_columns(columns, &names) {
            Ok(at) => at,
            Err(r) => return Ok(r),
        }
    };
    let every = at.len() == names.len() && at.iter().enumerate().all(|(i, &k)| i == k);
    let registry = crate::declare::registry().snapshot();
    let raven = crate::table::raven();
    // The value's type, its columns in their order, and its metadata.
    let (keeps_type, order, meta): (bool, Vec<usize>, TableMetadata) = if every {
        (true, at.clone(), contents.metadata.clone())
    } else {
        let def = contents.table();
        let raven_def = match registry.find(&raven) {
            Some(TypeDef::Table(t)) => t,
            _ => {
                return Err(extendr_api::Error::Other(
                    "`R8::Raven` is not registered".into(),
                ));
            }
        };
        let s = rtemis_r8::metadata::select(def, raven_def, &names, &contents.metadata, &at);
        if !s.dropped.is_empty() {
            crate::conversion::note_rules(RulesDropped::of(READ, &s.rules, s.dropped));
        }
        let order = s.order.iter().map(|&k| at[k]).collect();
        (s.keeps_type, order, s.meta)
    };
    let q = if keeps_type {
        contents.type_name.clone()
    } else {
        raven.clone()
    };
    // The declarations of the value: the registered ones where they declare
    // its type alike, and the file's otherwise.
    let under_file = Arc::new(contents.lookup.clone());
    let registered = keeps_type
        && registry.find(&q).is_some()
        && crate::value::declaration(&q, &*registry)
            == crate::value::declaration_under(&q, &contents.declaration_hash, &*under_file);
    let rows = contents.rows;
    unsafe {
        let list = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, order.len() as R_xlen_t));
        let strings = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, order.len() as R_xlen_t));
        for (j, &k) in order.iter().enumerate() {
            let c = &contents.columns[k];
            SET_STRING_ELT(strings, j as R_xlen_t, mkchar(&c.name));
            match column_vector(&mut reader, k, c, rows as usize) {
                Ok(v) => {
                    SET_VECTOR_ELT(list, j as R_xlen_t, v);
                }
                Err(e) => {
                    Rf_unprotect(2);
                    return Ok(refused(&e, label));
                }
            }
        }
        let value = if keeps_type && !registered {
            crate::value::table_identity_under(
                &q,
                &contents.declaration_hash,
                under_file.clone(),
                strings,
                Arc::new(meta),
            )
            .map(|id| {
                let id = Rf_protect(id);
                let x = Robj::from_sexp(crate::value::new(list, id));
                if order.is_empty() && rows > 0 {
                    crate::rview::set_rows(x.get(), rows);
                }
                Rf_unprotect(1);
                x
            })
            .map_err(|(_, m)| extendr_api::Error::Other(m))
        } else {
            crate::table::value_of_list(&q, list, strings, meta, &*registry, rows)
        };
        Rf_unprotect(2);
        let x = value?;
        let lookup: &dyn TypeLookup = if keeps_type && !registered {
            &*under_file
        } else {
            &*registry
        };
        // The value is validated under the declarations it is made under.
        let errors = crate::value::looking(|| {
            crate::construct::with_cache(|cache| {
                crate::checks::validate_access(RView::Whole(x.get()), &q, lookup, cache)
            })
        })
        .ok_or_else(stopped)?;
        // A file that a host wrote holds a valid value; the problems of any
        // other are the read's error (`value_problems_file`).
        if !errors.is_empty() {
            return crate::construct::problems(&errors);
        }
        let declaration = if !keeps_type {
            None
        } else if registry.find(&q).is_none() {
            Some(format!(
                "`{q}` is not registered: the value has the declaration that the file holds."
            ))
        } else {
            crate::value::other(x.get()).map(|o| format!("The value was {}.", o.message()))
        };
        let message = rtemis_r8::r8d::read_message(
            label,
            (q != raven).then(|| q.to_string()).as_deref(),
            rows,
            order.len() as u64,
            (!every).then_some(names.len() as u64),
            start.elapsed().as_secs_f64(),
            declaration.as_deref(),
        );
        Ok(list!(value = x, message = message).into())
    }
}

/// The R vector of the column `k` of the file that `reader` reads, whose
/// footer states `c`, of `n` rows, in the stored form of its type:
/// `NA_integer_`, `NA_real_`, and `NA_character_` for a missing cell; a date
/// or a date-time as doubles, also where the file holds `i32` cells; a
/// date-time with the zone of its type or of its buffer as `tzone`, `""` for
/// an unset zone, and no `tzone` where the form states none; a factor of its
/// type's levels or of those of its buffer. Unprotected.
///
/// # Safety
///
/// On R's main thread.
unsafe fn column_vector(
    reader: &mut Reader<File>,
    k: usize,
    c: &Column,
    n: usize,
) -> std::result::Result<SEXP, R8dError> {
    let inner = match &c.ty {
        FieldType::Option { inner } => inner.as_ref(),
        other => other,
    };
    unsafe {
        let (v, zone, levels) = match (c.form.kind, c.buffer) {
            (ColumnKind::Logical, _) => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::LGLSXP, n as R_xlen_t));
                let read = reader.logicals(k, ints(v, LOGICAL, n), |x| match x {
                    Some(false) => 0,
                    Some(true) => 1,
                    None => i32::MIN,
                });
                (v, read.map(|_| None), None)
            }
            (ColumnKind::Integer, _) | (ColumnKind::Factor { .. }, Buffer::Int32) => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::INTSXP, n as R_xlen_t));
                (v, reader.i32s(k, ints(v, INTEGER, n)), None)
            }
            (ColumnKind::Date | ColumnKind::DateTime, Buffer::Int32) => {
                let mut cells = vec![0i32; n];
                let read = reader.i32s(k, &mut cells);
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::REALSXP, n as R_xlen_t));
                for (x, &i) in doubles(v, n).iter_mut().zip(&cells) {
                    *x = if i == i32::MIN { NA_REAL } else { f64::from(i) };
                }
                (v, read, None)
            }
            (ColumnKind::Double | ColumnKind::Date | ColumnKind::DateTime, _) => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::REALSXP, n as R_xlen_t));
                (v, reader.f64s(k, doubles(v, n)), None)
            }
            (ColumnKind::CivilDatetime, _) => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::REALSXP, n as R_xlen_t));
                let read = reader.i64s(k, doubles(v, n), |x| x.map_or(NA_REAL, |m| m as f64));
                (v, read.map(|_| None), None)
            }
            (ColumnKind::Character, _) => {
                let mut codes = vec![0i32; n];
                let entries = reader.dictionary(k, &mut codes)?;
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, n as R_xlen_t));
                let dict = Rf_protect(strings_of(&entries));
                for (i, &code) in codes.iter().enumerate() {
                    let s = if code == i32::MIN {
                        R_NaString
                    } else {
                        STRING_ELT(dict, (code - 1) as R_xlen_t)
                    };
                    SET_STRING_ELT(v, i as R_xlen_t, s);
                }
                Rf_unprotect(1);
                (v, Ok(None), None)
            }
            (ColumnKind::Factor { .. }, _) => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::INTSXP, n as R_xlen_t));
                let read = reader.dictionary(k, ints(v, INTEGER, n));
                match read {
                    Ok(entries) => (v, Ok(None), Some(entries)),
                    Err(e) => (v, Err(e), None),
                }
            }
        };
        let zone = match zone {
            Ok(z) => z,
            Err(e) => {
                Rf_unprotect(1);
                return Err(e);
            }
        };
        let set = |name: SEXP, items: &[&str]| {
            Rf_setAttrib(v, name, character(items).get());
        };
        match c.form.kind {
            ColumnKind::Date => set(sym_class(), &["Date"]),
            ColumnKind::CivilDatetime => set(sym_class(), &["r8_civil_datetime"]),
            ColumnKind::DateTime => {
                set(sym_class(), &["POSIXct", "POSIXt"]);
                let stated = match inner {
                    FieldType::Posixct { zone, .. } => zone.as_deref(),
                    _ => None,
                };
                match (stated, zone.as_deref()) {
                    (Some(z), _) => set(sym_tzone(), &[z]),
                    (None, Some(z)) if !z.is_empty() => set(sym_tzone(), &[z]),
                    _ if c.form.zone_unstated => {}
                    _ => set(sym_tzone(), &[""]),
                }
            }
            ColumnKind::Factor { ordered } => {
                let levels: Vec<&str> = match (&levels, inner) {
                    (Some(l), _) => l.iter().map(String::as_str).collect(),
                    (None, FieldType::Factor { levels, .. }) => {
                        levels.iter().map(|l| l.as_ref()).collect()
                    }
                    _ => Vec::new(),
                };
                Rf_setAttrib(v, sym_levels(), strings_of(&levels));
                if ordered {
                    set(sym_class(), &["ordered", "factor"]);
                } else {
                    set(sym_class(), &["factor"]);
                }
            }
            _ => {}
        }
        Rf_unprotect(1);
        Ok(v)
    }
}

/// The `n` integers of the vector `v`, through `data`, `INTEGER` or `LOGICAL`.
///
/// # Safety
///
/// `v` is a vector of `n` integers or logicals that nothing else reads while
/// the slice lives.
unsafe fn ints<'a>(
    v: SEXP,
    data: unsafe extern "C" fn(SEXP) -> *mut i32,
    n: usize,
) -> &'a mut [i32] {
    if n == 0 {
        return &mut [];
    }
    unsafe { std::slice::from_raw_parts_mut(data(v), n) }
}

/// The `n` doubles of the vector `v`.
///
/// # Safety
///
/// `v` is a vector of `n` doubles that nothing else reads while the slice
/// lives.
unsafe fn doubles<'a>(v: SEXP, n: usize) -> &'a mut [f64] {
    if n == 0 {
        return &mut [];
    }
    unsafe { std::slice::from_raw_parts_mut(REAL(v), n) }
}

/// A character vector of `items`, each marked UTF-8; unprotected.
///
/// # Safety
///
/// On R's main thread.
unsafe fn strings_of<S: AsRef<str>>(items: &[S]) -> SEXP {
    unsafe {
        let v = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, items.len() as R_xlen_t));
        for (i, s) in items.iter().enumerate() {
            SET_STRING_ELT(v, i as R_xlen_t, mkchar(s.as_ref()));
        }
        Rf_unprotect(1);
        v
    }
}

extendr_module! {
    mod r8d;
    fn r8_write_r8d;
    fn r8_read_r8d;
}
