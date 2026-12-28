//! The write of Parquet files, the module of the feature `parquet`.

use extendr_api::Result;
use extendr_api::prelude::*;
use extendr_ffi::{
    INTEGER, LOGICAL, R_NaString, R_xlen_t, REAL, SEXP, SEXPTYPE, STRING_ELT, TYPEOF,
};
use rtemis_r8::access::micros_nearest;
use rtemis_r8_io::parquet::{Column as Out, TextCells, write_parquet};
use rtemis_r8_io::{MISSING_DATETIME, MISSING_INTEGER};

use super::vectors::{Form, Vector};

/// The texts of a character vector of UTF-8.
struct Strings(SEXP);

impl Strings {
    /// Whether the text at `i` is not missing and not UTF-8.
    fn not_utf8(&self, i: usize) -> bool {
        unsafe {
            let c = STRING_ELT(self.0, i as R_xlen_t);
            c != R_NaString
                && std::ffi::CStr::from_ptr(extendr_ffi::R_CHAR(c))
                    .to_str()
                    .is_err()
        }
    }
}

impl TextCells for Strings {
    fn text(&self, i: usize) -> Option<&str> {
        unsafe {
            let c = STRING_ELT(self.0, i as R_xlen_t);
            if c == R_NaString {
                return None;
            }
            // The vector is protected by its caller, and its texts are UTF-8.
            std::ffi::CStr::from_ptr(extendr_ffi::R_CHAR(c))
                .to_str()
                .ok()
        }
    }
}

/// The cells of R's vector, as Parquet takes them.
enum Held {
    Slice(Vector),
    Days(Vec<i32>),
    Micros(Vec<i64>),
    Civil(Vec<i64>),
}

/// Writes columns as a Parquet file to `to`, whose key-value metadata holds
/// `keys`, such as the key `r8` of the table's descriptor in base64.
///
/// `columns` holds the columns by name, of UTF-8. The outer error is R's; the
/// inner one, why the file is not written.
pub(super) fn parquet_cells(
    columns: &List,
    to: &mut std::io::BufWriter<std::fs::File>,
    keys: &[(&str, &str)],
) -> Result<std::result::Result<(), String>> {
    {
        let names: Vec<String> = columns.iter().map(|(k, _)| k.to_string()).collect();
        let names: Vec<&str> = names.iter().map(String::as_str).collect();
        let held: Vec<Robj> = columns.values().collect();
        let vectors = held.iter().map(Vector::of).collect::<Result<Vec<_>>>()?;
        let rows = held.first().map_or(0, |c| c.len());
        let cells: Vec<Held> = vectors
            .into_iter()
            .map(|v| match v.form {
                Form::Date => Held::Days(
                    (0..rows)
                        .map(|i| v.number(i).map_or(MISSING_INTEGER, |d| d.floor() as i32))
                        .collect(),
                ),
                Form::DateTime => Held::Micros(
                    (0..rows)
                        .map(|i| v.number(i).map_or(MISSING_DATETIME, micros_nearest))
                        .collect(),
                ),
                Form::Civil => Held::Civil(
                    (0..rows)
                        .map(|i| v.number(i).map_or(MISSING_DATETIME, |m| m as i64))
                        .collect(),
                ),
                _ => Held::Slice(v),
            })
            .collect();
        let strings: Vec<Strings> = cells
            .iter()
            .map(|c| match c {
                Held::Slice(v) => Strings(v.x),
                _ => Strings(std::ptr::null_mut()),
            })
            .collect();
        let out: Vec<Out<'_>> = cells
            .iter()
            .zip(&strings)
            .map(|(c, text)| match c {
                Held::Days(d) => Out::Date(d),
                Held::Micros(m) => Out::DateTime(m),
                Held::Civil(m) => Out::Civil(m),
                Held::Slice(v) => unsafe {
                    let n = rows;
                    let ints = |x: SEXP| -> &[i32] {
                        if n == 0 {
                            &[]
                        } else {
                            std::slice::from_raw_parts(INTEGER(x), n)
                        }
                    };
                    match v.form {
                        Form::Logical => Out::Logical(if n == 0 {
                            &[]
                        } else {
                            std::slice::from_raw_parts(LOGICAL(v.x), n)
                        }),
                        Form::Integer => Out::Integer(ints(v.x)),
                        Form::Double => Out::Double(if n == 0 {
                            &[]
                        } else {
                            std::slice::from_raw_parts(REAL(v.x), n)
                        }),
                        Form::Text => Out::Text(text),
                        Form::Factor => Out::Factor {
                            codes: ints(v.x),
                            levels: &v.levels,
                        },
                        Form::Date | Form::DateTime | Form::Civil => {
                            unreachable!("held as days and microseconds")
                        }
                    }
                },
            })
            .collect();
        // A text that is not UTF-8 has no Parquet form; a null would be another value.
        for (k, text) in strings.iter().enumerate() {
            if !text.0.is_null()
                && unsafe { TYPEOF(text.0) } == SEXPTYPE::STRSXP
                && (0..rows).any(|i| text.not_utf8(i))
            {
                return Ok(Err(format!(
                    "the column `{}` holds a text that is not UTF-8",
                    names[k]
                )));
            }
        }
        Ok(write_parquet(&mut *to, &names, &out, rows, keys).map_err(|e| e.to_string()))
    }
}
