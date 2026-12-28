//! The reads and the writes of Parquet files, the module of the feature
//! `parquet`.

use std::cell::RefCell;

use extendr_api::Result;
use extendr_api::prelude::*;
use extendr_ffi::{
    INTEGER, LOGICAL, R_NaString, R_xlen_t, REAL, SEXP, SEXPTYPE, STRING_ELT, TYPEOF,
};
use rtemis_r8::access::micros_nearest;
use rtemis_r8_io::memory::{ReadMemory, Source};
use rtemis_r8_io::parquet::{Column as Out, Parquet, ParquetError, TextCells, write_parquet};
use rtemis_r8_io::{Condition, MISSING_DATETIME, MISSING_INTEGER, NotKept, ReadError};

use super::read::{
    OfRows, chosen, column_specs, condition_of, is_described, limit_of, memory_refusal, not_kept,
    outcome, read_options, settings_of, undeclared_kind,
};
use super::records::{argument_record, header_refusal, record_refusal, unreadable};
use super::vectors::{Form, Vector};
use crate::interrupt::interruptible_if;

/// Reads a Parquet file.
///
/// @param file Character or external pointer: The path of the file, or the file
///   that `parquet_open()` opens, which the read takes and closes.
/// @param columns Optional character: The columns to read of the file at a path, as
///   `read_delimited()` takes them. An open file holds those of `parquet_open()`.
/// @param filter Optional `rule()`: As `read_delimited()` takes it.
/// @param declared,infer_types,na_strings,na_strings_in,recode_in,limits,limits_in,keep_text_in,open,categoricals,limit,time_zone,label,profile,memory_limit,caller
///   As `read_delimited()` takes them.
/// @return List: what was read, with `memory`, or `refused` and `record`. The stored cells' need is checked from the file's metadata
///   before they are read, the columns' before they are built, and R's
///   vectors' before they are built (`rtemis_r8_io::memory`).
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn read_parquet(
    file: Robj,
    columns: Robj,
    filter: Robj,
    declared: Robj,
    infer_types: &str,
    na_strings: Robj,
    na_strings_in: Robj,
    recode_in: Robj,
    limits: Robj,
    limits_in: Robj,
    keep_text_in: Robj,
    open: bool,
    categoricals: Robj,
    limit: i32,
    time_zone: Option<&str>,
    label: &str,
    profile: bool,
    memory_limit: Robj,
    caller: &str,
) -> Result<Robj> {
    interruptible_if(true, move || {
        let options = or_refused!(read_options(
            limit,
            time_zone,
            &categoricals,
            false,
            profile,
            false
        ));
        let undeclared = or_refused!(undeclared_kind(infer_types, &options, Source::File));
        let rule = or_refused!(condition_of(&filter));
        let columns = chosen(&columns);
        let mut memory = ReadMemory::new(limit_of(&memory_limit), caller, label, Source::File);
        let file = match file.as_str() {
            Some(path) => match Parquet::open_for(path, columns.as_deref(), rule.as_ref()) {
                Ok(f) => f,
                Err(e) => return Ok(parquet_refusal(e, label)),
            },
            None => or_refused!(take_opened(&file)),
        };
        let header = file.columns().clone();
        if let Some(r) = header_refusal(header.names(), label) {
            return Ok(r);
        }
        let mut specs = or_refused!(column_specs(
            header.names(),
            &declared,
            &undeclared,
            &na_strings,
            &na_strings_in,
            &recode_in,
            &limits,
            &limits_in,
            &keep_text_in,
            open
        ));
        if !is_described(&declared) {
            match file.order_refusal(&specs, &mut memory) {
                Ok(None) => {}
                Ok(Some(r)) => return Ok(argument_record(&*r)),
                Err(e) => return Ok(parquet_refusal(e, label)),
            }
        }
        let rows = file.rows();
        let settings = settings_of(&memory_limit);
        let kept = match &rule {
            None => None,
            Some(rule) => {
                let condition = Condition {
                    rule,
                    settings: &settings,
                    label,
                };
                match file.rows_where(&specs, &options, condition, &mut memory) {
                    Ok(kept) => Some(kept),
                    Err(NotKept::Cells {
                        error: ReadError::Parquet(e),
                        ..
                    }) => {
                        return Ok(parquet_refusal(e, label));
                    }
                    Err(e) => {
                        return not_kept(e, &header, &specs, label, &mut memory, rows, None);
                    }
                }
            }
        };
        // The columns of the condition alone stand after those that the call names.
        let taken: Vec<usize> = (0..columns.map_or(specs.len(), |c| c.len())).collect();
        specs.truncate(taken.len());
        let (file, header) = match header.is_chosen() {
            true => (file.only(&taken), header.only(&taken)),
            false => (file, header),
        };
        let read = match &kept {
            Some(kept) => file.read_kept_within(&specs, &options, &mut memory, kept),
            None => file.read_within(&specs, &options, &mut memory),
        };
        if let Err(ReadError::Parquet(e)) = read {
            return Ok(parquet_refusal(e, label));
        }
        drop(file);
        let of_rows = kept
            .as_ref()
            .map_or(OfRows::Every, |k| OfRows::Kept(k, is_described(&declared)));
        outcome(
            &header,
            &specs,
            read,
            label,
            profile,
            &mut memory,
            rows,
            of_rows,
            None,
        )
    })
}

/// A Parquet file open for one read, with its footer parsed: `read_parquet()`
/// takes the file and closes it at the end of the read, and `parquet_close()`
/// closes it where a refusal ends the read first.
struct Opened(RefCell<Option<Parquet>>);

/// Takes the file that an external pointer of `parquet_open()` holds, which leaves
/// it empty; the record of R8's failure `internal` (`Check::ParquetFile`)
/// where a read or `parquet_close()` has taken it, or `file` holds none.
fn take_opened(file: &Robj) -> std::result::Result<Parquet, Robj> {
    use rtemis_r8::{diagnostic::tables::*, problem::RSyntax};
    let held = ExternalPtr::<Opened>::try_from(file).ok();
    let taken = held.is_some();
    let d = || Internal::record_of(&Check::ParquetFile { taken }, &RSyntax);
    (held.and_then(|h| h.0.borrow_mut().take())).ok_or_else(|| record_refusal("internal", &d()))
}

/// Opens a Parquet file and parses its footer once for a read: the schema, and
/// the key `r8` of its key-value metadata, a table's descriptor in base64.
///
/// @param path Character: The file.
/// @param label Character: The file as the call gave it, which a refusal names.
/// @param columns Optional character: The columns to read, as `read_delimited()` takes
///   them.
/// @param filter Optional `rule()`: The condition of the read, whose columns the open file
///   holds after those of `columns`.
/// @return List: `file`, an external pointer to the open file, which
///   `read_parquet()` takes; and `key`, the text of the key `r8`, or `NULL` for a
///   file without the key; or `refused` and `record` for a file that does not open.
/// @keywords internal
/// @noRd
#[extendr]
fn parquet_open(path: &str, label: &str, columns: Robj, filter: Robj) -> Result<Robj> {
    let rule = or_refused!(condition_of(&filter));
    Ok(
        match Parquet::open_for(path, chosen(&columns).as_deref(), rule.as_ref()) {
            Ok(p) => {
                let key: Robj = p.key("r8").map_or_else(|| ().into(), Robj::from);
                list!(
                    file = ExternalPtr::new(Opened(RefCell::new(Some(p)))),
                    key = key
                )
                .into()
            }
            Err(e) => parquet_refusal(e, label),
        },
    )
}

/// Closes a Parquet file of `parquet_open()` that a read has not taken; a file
/// that a read has taken, which the read closed, leaves nothing to close.
///
/// @param file External pointer: What `parquet_open()` gives as `file`.
/// @return `NULL`, invisibly.
/// @keywords internal
/// @noRd
#[extendr(invisible)]
fn parquet_close(file: Robj) {
    drop(take_opened(&file));
}

/// What a Parquet file that does not read gives R: a malformed file's
/// message; the record `file_unreadable` of a file with columns that R8 does
/// not read, each named with its form, with the calls that read the others
/// (`records::columns_unread_record()`); the record of a choice of columns that names
/// one that the file lacks; or the record `read_memory`.
fn parquet_refusal(e: ParquetError, label: &str) -> Robj {
    match e {
        ParquetError::File(m) => unreadable(label, m, false),
        ParquetError::Columns(mut c) => {
            c.file = label.to_string();
            let s = &rtemis_r8::problem::RSyntax;
            let d = rtemis_r8_io::records::columns_unread_record(&c, s);
            record_refusal("column", &d)
        }
        ParquetError::Choice(r) => argument_record(&*r),
        ParquetError::Memory(r) => memory_refusal(&r),
        e => unreadable(label, e.to_string(), false),
    }
}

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

extendr_module! {
    mod parquet;
    fn read_parquet;
    fn parquet_open;
    fn parquet_close;
}
