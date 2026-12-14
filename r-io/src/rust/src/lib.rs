//! The R bindings of `rtemis-r8-io`: R's vectors of the columns that are read, and
//! the cells of R's vectors that are written.

use std::cell::RefCell;
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::sync::atomic::{AtomicPtr, Ordering};

use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{
    INTEGER, INTEGER_ELT, LOGICAL, LOGICAL_ELT, R_NaString, R_xlen_t, REAL, REAL_ELT,
    Rf_allocVector, Rf_mkCharLenCE, Rf_protect, Rf_unprotect, SET_STRING_ELT, SEXP, SEXPTYPE,
    STRING_ELT, TYPEOF, cetype_t,
};
use rtemis_r8::canonical::{date_text, datetime_text};
use rtemis_r8::diagnostic::messages::{FactError, FactProblem};
use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::memory::MemoryLimit;
use rtemis_r8_io::memory::{Layout, MemoryRefused, ReadMemory, Source};
use rtemis_r8_io::parquet::{Column as Out, Parquet, ParquetError, TextColumn, write_parquet};
use rtemis_r8_io::{
    Categoricals, Cells, Column, ColumnSpec, Csv, Encoding, Kind, Limits, MISSING_DATETIME,
    MISSING_INTEGER, Options, Placed, Read, ReadOptions, Replacement, Scalar, Stored, Texts, Zone,
    decode, is_missing_double, number_text, read_stored,
};

const NA_INTEGER: i32 = i32::MIN;

/// R8's class of a civil date-time, a double of whole microseconds since the
/// civil reading 1970-01-01 00:00:00.
const CIVIL: &str = "r8_civil_datetime";

static INTERRUPTED: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());

/// Receives `interrupted()` of `entrypoint.c`.
///
/// # Safety
///
/// The argument is that function.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_io_set_interrupted(check: *mut ()) {
    INTERRUPTED.store(check, Ordering::Release);
}

/// The payload of the unwinding of a call that the user or a time limit ends.
struct Ended;

fn hook() {
    let f = INTERRUPTED.load(Ordering::Acquire);
    if f.is_null() {
        return;
    }
    let f: unsafe extern "C" fn() -> i32 = unsafe { std::mem::transmute(f) };
    if unsafe { f() } != 0 {
        resume_unwind(Box::new(Ended));
    }
}

/// The outcome of `f`, which the user's interrupt and R's time limits end.
fn interruptible<T>(f: impl FnOnce() -> Result<T>) -> Result<T> {
    let before = rtemis_r8::progress::set_hook(Some(hook));
    let out = catch_unwind(AssertUnwindSafe(f));
    rtemis_r8::progress::set_hook(before);
    match out {
        Ok(v) => v,
        Err(p) if p.is::<Ended>() => Err(Error::Other(
            "R8.io stopped: interrupted, or at a time limit".to_string(),
        )),
        Err(p) => resume_unwind(p),
    }
}

fn own(x: SEXP) -> Robj {
    unsafe { Robj::from_sexp(x) }
}

/// A `CHARSXP` of a text.
fn charsxp(t: &str) -> SEXP {
    unsafe { Rf_mkCharLenCE(t.as_ptr().cast(), t.len() as i32, cetype_t::CE_UTF8) }
}

/// A character vector of `n` texts.
fn strings<'t>(n: usize, text: impl Fn(usize) -> Option<&'t str>) -> Robj {
    unsafe {
        let out = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, n as R_xlen_t));
        for i in 0..n {
            if i % 1024 == 0 {
                rtemis_r8::progress::tick_block();
            }
            let s = match text(i) {
                Some(t) => charsxp(t),
                None => R_NaString,
            };
            SET_STRING_ELT(out, i as R_xlen_t, s);
        }
        let r = own(out);
        Rf_unprotect(1);
        r
    }
}

fn integers(x: &[i32]) -> Robj {
    unsafe {
        let out = Rf_protect(Rf_allocVector(SEXPTYPE::INTSXP, x.len() as R_xlen_t));
        if !x.is_empty() {
            std::slice::from_raw_parts_mut(INTEGER(out), x.len()).copy_from_slice(x);
        }
        let r = own(out);
        Rf_unprotect(1);
        r
    }
}

fn logicals(x: &[i32]) -> Robj {
    unsafe {
        let out = Rf_protect(Rf_allocVector(SEXPTYPE::LGLSXP, x.len() as R_xlen_t));
        if !x.is_empty() {
            std::slice::from_raw_parts_mut(LOGICAL(out), x.len()).copy_from_slice(x);
        }
        let r = own(out);
        Rf_unprotect(1);
        r
    }
}

fn doubles<T: Copy>(x: &[T], value: impl Fn(T) -> f64) -> Robj {
    unsafe {
        let out = Rf_protect(Rf_allocVector(SEXPTYPE::REALSXP, x.len() as R_xlen_t));
        for (k, &v) in x.iter().enumerate() {
            *REAL(out).add(k) = value(v);
        }
        let r = own(out);
        Rf_unprotect(1);
        r
    }
}

/// R's vector of a column whose cells read as `kind` ([`Read::kind_of`]): a
/// date-time vector of the zone `zone`, `""` for none, a civil date-time of
/// R8's class `r8_civil_datetime`, its whole microseconds as doubles, and a
/// factor of the levels and the ordered flag of `kind`. spec: R8/io#the-package
fn vector(c: &Column, kind: &Kind, zone: Option<&str>) -> Result<Robj> {
    let na = rtemis_r8_io::missing_double();
    Ok(match c {
        Column::Logical(x) => logicals(x),
        Column::Integer(x) => integers(x),
        Column::Double(x) => doubles(x, |v| v),
        Column::Text(x) => texts(x),
        Column::Date(x) => {
            let mut r = doubles(x, |v| {
                if v == MISSING_INTEGER {
                    na
                } else {
                    f64::from(v)
                }
            });
            r.set_class(["Date"])?;
            r
        }
        Column::DateTime(x) => {
            let mut r = doubles(x, |v| {
                if v == MISSING_DATETIME {
                    na
                } else {
                    v as f64 / 1e6
                }
            });
            r.set_class(["POSIXct", "POSIXt"])?;
            r.set_attrib("tzone", zone.unwrap_or(""))?;
            r
        }
        Column::Civil(x) => {
            let mut r = doubles(x, |v| if v == MISSING_DATETIME { na } else { v as f64 });
            r.set_class(["r8_civil_datetime"])?;
            r
        }
        Column::Factor(x) => {
            let mut r = integers(x);
            let mut ordered = false;
            if let Kind::Factor { levels, ordered: o } = kind {
                r.set_attrib("levels", strings(levels.len(), |i| Some(&levels[i])))?;
                ordered = *o;
            }
            if ordered {
                r.set_class(["ordered", "factor"])?;
            } else {
                r.set_class(["factor"])?;
            }
            r
        }
    })
}

fn texts(x: &Texts) -> Robj {
    strings(x.len(), |i| x.get(i))
}

/// The strings of a character vector without `NA`, or `NULL`.
fn non_na_strings(x: &Robj) -> Vec<String> {
    // An empty vector's data pointer is no slice.
    if x.len() == 0 {
        return Vec::new();
    }
    x.as_str_iter()
        .map(|it| it.filter(|s| !s.is_na()).map(|s| s.to_string()).collect())
        .unwrap_or_default()
}

/// The elements of a list by their names.
fn named_elements(x: &Robj) -> Vec<(String, Robj)> {
    let Some(l) = x.as_list() else {
        return Vec::new();
    };
    l.iter().map(|(k, v)| (k.to_string(), v)).collect()
}

/// The value at `i` of a vector, as a column's kind takes it.
fn scalar(x: &Robj, i: usize, kind: &Kind) -> Option<Scalar> {
    if x.len() <= i {
        return None;
    }
    let number = || -> Option<f64> {
        match (x.as_real_slice(), x.as_integer_slice()) {
            (Some(s), _) => Some(s[i]).filter(|v| !v.is_nan()),
            (_, Some(s)) => Some(s[i]).filter(|v| *v != NA_INTEGER).map(f64::from),
            _ => None,
        }
    };
    if x.inherits("factor") {
        return None;
    }
    if matches!(kind, Kind::Smart) {
        // The value of a column whose kind the samples decide has the kind of
        // R's vector; a whole double is an integer, which a double column takes.
        let k = if x.inherits("Date") {
            Kind::Date
        } else if x.inherits("POSIXct") {
            Kind::DateTime
        } else if x.inherits(CIVIL) {
            Kind::Civil
        } else if x.as_logical_slice().is_some() {
            Kind::Logical
        } else if x.as_str_vector().is_some() {
            Kind::Text
        } else if number().is_some_and(|v| v.fract() == 0.0 && v.abs() <= 2_147_483_647.0) {
            Kind::Integer
        } else {
            Kind::Double
        };
        return scalar(x, i, &k);
    }
    match kind {
        Kind::Logical => x
            .as_logical_slice()
            .filter(|s| !s[i].is_na())
            .map(|s| Scalar::Logical(s[i].is_true())),
        Kind::Text | Kind::Factor { .. } | Kind::FactorOpen { .. } => x
            .as_str_vector()
            .and_then(|s| s.get(i).map(|t| Scalar::Text(t.to_string()))),
        Kind::Date if x.inherits("Date") => number().map(|v| Scalar::Date(v as i32)),
        Kind::DateTime if x.inherits("POSIXct") => {
            number().map(|v| Scalar::DateTime((v * 1e6).round() as i64))
        }
        Kind::Civil if x.inherits(CIVIL) => number()
            .filter(|v| v.fract() == 0.0)
            .map(|v| Scalar::Civil(v as i64)),
        _ if x.inherits("Date") || x.inherits("POSIXct") || x.inherits(CIVIL) => None,
        Kind::Integer => number()
            .filter(|v| v.fract() == 0.0 && v.abs() <= 2_147_483_647.0)
            .map(|v| Scalar::Integer(v as i32)),
        Kind::Double => number().map(Scalar::Double),
        _ => None,
    }
}

/// The kind that a read gives a column of the kind `k` of `R8::.table_type()`,
/// or of `"infer"`, `"smart"`, or `"character"`: a factor with its levels and
/// its ordered flag, and an open factor with the levels of its cells
/// ([`Kind::FactorOpen`]). A factor of no levels reads as one, and the read
/// refuses it ([`Read::factor_without_levels`]).
fn kind(k: &str, levels: &Robj, ordered: bool) -> Kind {
    match k {
        "logical" => Kind::Logical,
        "integer" => Kind::Integer,
        "double" => Kind::Double,
        "date" => Kind::Date,
        "posixct" | "posixct_open" => Kind::DateTime,
        "civil_datetime" => Kind::Civil,
        "factor_open" => Kind::FactorOpen { ordered },
        "factor" => Kind::Factor {
            levels: non_na_strings(levels),
            ordered,
        },
        "infer" => Kind::Infer,
        "smart" => Kind::Smart,
        _ => Kind::Text,
    }
}

/// What is refused: its kind and the parts that R's message names.
fn refusal(kind: &str, message: String) -> Robj {
    list!(refused = kind, message = message).into()
}

/// The JSON text of a record, worded in R's syntax, which R raises with
/// `R8::.raise()`.
fn record_json(d: &rtemis_r8::diagnostic::Diagnostic) -> String {
    d.to_json(&rtemis_r8::problem::RSyntax).to_string()
}

/// What is refused as a record: its kind and the record's JSON text.
fn record_refusal(kind: &str, d: &rtemis_r8::diagnostic::Diagnostic) -> Robj {
    list!(refused = kind, record = record_json(d)).into()
}

/// The record of an argument that a read refuses, of R8's records or R8.io's.
fn argument_record(r: &dyn rtemis_r8::diagnostic::Refusal) -> Robj {
    record_refusal(
        "argument",
        &rtemis_r8::diagnostic::Diagnostic::refusal(r, &rtemis_r8::problem::RSyntax),
    )
}

/// The record of a header of the file `label` in which a column has no name
/// (`header_unnamed`), or in which a name repeats (`header_repeated`)
/// (`rtemis_r8_io::records::header_state()`).
fn header_refusal(header: &[String], label: &str) -> Option<Robj> {
    rtemis_r8_io::records::header_state(label, header).map(|state| {
        record_refusal(
            "header",
            &rtemis_r8::diagnostic::Diagnostic::condition(&state, &rtemis_r8::problem::RSyntax),
        )
    })
}

/// The record of the refusal of `keep_text_in`, or `None`: a name given twice,
/// a name that is no column of `header`, a column whose column of original
/// texts is in `header` already, and a closed type, which holds no column that
/// it does not declare.
fn keep_text_record(header: &[String], keep: &[String], open: bool) -> Option<Robj> {
    use rtemis_r8::diagnostic::facts::UnknownColumn;
    use rtemis_r8::diagnostic::relations::{ColumnOf, Relation};
    use rtemis_r8_io::records::{IoRefusal, text};
    let argument = "keep_text_in".to_string();
    if let Some(k) = rtemis_r8::tree::first_repeated(keep.iter()) {
        return Some(argument_record(&Relation::NameRepeated {
            argument,
            name: k.clone(),
            received: text(k),
        }));
    }
    keep.iter().find_map(|k| {
        let t = rtemis_r8_io::text_column_name(k);
        if !header.contains(k) {
            Some(argument_record(&UnknownColumn {
                name: k.clone(),
                columns: header.to_vec(),
                received: text(k),
            }))
        } else if header.contains(&t) {
            Some(argument_record(&Relation::ColumnExists {
                argument: argument.clone(),
                name: t.clone(),
                of: ColumnOf::Table,
                received: text(&t),
            }))
        } else if !open {
            Some(argument_record(&IoRefusal::KeepTextClosed {
                column: t.clone(),
                received: text(&t),
            }))
        } else {
            None
        }
    })
}

/// The declared columns of a read, from the data frame `columns` of
/// `R8::.table_type()`, or `NULL` for none: each column's name, kind, levels,
/// ordered flag, and zone, `""` for an unset or an open zone.
struct Declared {
    names: Vec<String>,
    kinds: Vec<String>,
    levels: Vec<Robj>,
    ordered: Vec<bool>,
    zones: Vec<String>,
}

impl Declared {
    fn of(x: &Robj) -> Declared {
        let member = |name: &str| -> Robj {
            x.as_list()
                .and_then(|l| l.iter().find(|(k, _)| *k == name).map(|(_, v)| v))
                .unwrap_or_else(|| ().into())
        };
        Declared {
            names: non_na_strings(&member("name")),
            kinds: non_na_strings(&member("kind")),
            levels: member("levels")
                .as_list()
                .map(|l| l.values().collect())
                .unwrap_or_default(),
            ordered: member("ordered")
                .as_logical_slice()
                .map(|s| s.iter().map(|b| b.is_true()).collect())
                .unwrap_or_default(),
            zones: non_na_strings(&member("zone")),
        }
    }
}

/// How the columns of a header are read, or what is refused. A declared
/// date-time column has the zone of its type; another has the zone that the
/// read gives it ([`Read::zone_of`]).
#[allow(clippy::too_many_arguments)]
fn column_specs(
    header: &[String],
    declared: &Robj,
    other: &str,
    na_strings: &Robj,
    na_strings_in: &Robj,
    recode_in: &Robj,
    limits: &Robj,
    limits_in: &Robj,
    keep_text_in: &Robj,
    open: bool,
) -> std::result::Result<Vec<ColumnSpec>, Robj> {
    let declared = Declared::of(declared);
    let keep = non_na_strings(keep_text_in);
    if let Some(r) = keep_text_record(header, &keep, open) {
        return Err(r);
    }
    let missing = non_na_strings(na_strings);
    let missing_in = named_elements(na_strings_in);
    let recode_in = named_elements(recode_in);
    let limits_in = named_elements(limits_in);
    let all_limits = factors(limits);
    for (arg, of) in [
        ("na_strings_in", &missing_in),
        ("recode_in", &recode_in),
        ("limits_in", &limits_in),
    ] {
        if let Some((k, _)) = of.iter().find(|(k, _)| !header.contains(k)) {
            let _ = arg;
            return Err(argument_record(
                &rtemis_r8::diagnostic::facts::UnknownColumn {
                    name: k.clone(),
                    columns: header.to_vec(),
                    received: rtemis_r8_io::records::text(k),
                },
            ));
        }
    }
    let mut specs = Vec::with_capacity(header.len());
    for h in header {
        let at = declared.names.iter().position(|n| n == h);
        let k = match at {
            Some(i) => kind(
                &declared.kinds[i],
                &declared.levels[i],
                declared.ordered.get(i).copied().unwrap_or(false),
            ),
            None => kind(other, &().into(), false),
        };
        let mut recode = Vec::new();
        if let Some((_, v)) = recode_in.iter().find(|(n, _)| n == h) {
            for (i, t) in v.names().into_iter().flatten().enumerate() {
                match scalar(v, i, &k) {
                    Some(s) => recode.push((t.to_string(), s)),
                    None if k == Kind::Infer => {
                        recode.push((t.to_string(), Scalar::Logical(true)));
                    }
                    None => {
                        return Err(argument_record(&rtemis_r8_io::records::IoRefusal::Read {
                            why: rtemis_r8_io::Refused::Kind(0),
                            sentence: rtemis_r8_io::message::recode_of_another_type(t, h),
                            received: rtemis_r8_io::records::text(t),
                        }));
                    }
                }
            }
        }
        let mut spec = ColumnSpec::new(k).declared(at.is_some());
        if let Some(i) = at {
            let zone = declared.zones.get(i).filter(|z| !z.is_empty()).cloned();
            spec = spec.zone(zone);
        }
        let spec = spec
            .missing(missing.clone())
            .missing_here(
                missing_in
                    .iter()
                    .filter(|(n, _)| n == h)
                    .flat_map(|(_, v)| non_na_strings(v)),
            )
            .recode(recode)
            .limits(all_limits)
            .limits_here(
                limits_in
                    .iter()
                    .find(|(n, _)| n == h)
                    .map_or(Limits::default(), |(_, l)| factors(l)),
            )
            .keep_text(keep.contains(h));
        specs.push(spec);
    }
    Ok(specs)
}

/// The factors of a limit below and above, from R's `c(below, above)`, where
/// `NA` gives no factor. The struct `R8io::Limits` declares the bounds that
/// `Limits::new()` checks, `below` in [0, 1] and `above` in [1, Inf), and R
/// refuses a factor outside them as it builds the value, before the read, so
/// every factor here is within them. spec: R8/io#the-package
fn factors(x: &Robj) -> Limits {
    let side = |i: usize| -> Option<f64> {
        x.as_real_slice()
            .and_then(|s| s.get(i).copied())
            .filter(|v| !v.is_nan())
    };
    Limits::new(side(0), side(1))
        .expect("`R8io::Limits` declares the bounds that `Limits::new()` checks")
}

/// The options of a read, or the refusal of the time zone; `time_zone` `None`
/// reads a date-time without an offset as a civil date-time.
fn read_options(
    limit: i32,
    time_zone: Option<&str>,
    categoricals: &Robj,
    every_cell: bool,
    profile: bool,
    na_quoted: bool,
) -> std::result::Result<ReadOptions, Robj> {
    let zone = match time_zone.map(Zone::from_name) {
        None => None,
        Some(Ok(z)) => Some(z),
        Some(Err(_)) => {
            let zone = time_zone.unwrap_or_default();
            return Err(argument_record(
                &rtemis_r8_io::records::IoRefusal::TimeZoneUnknown {
                    zone: zone.to_string(),
                    nearest: rtemis_r8::zone::nearest(zone),
                    received: rtemis_r8_io::records::text(zone),
                },
            ));
        }
    };
    let most = |i: usize| -> usize {
        categoricals
            .as_integer_slice()
            .and_then(|s| s.get(i).copied())
            .and_then(|v| usize::try_from(v).ok())
            .unwrap_or(0)
    };
    Ok(ReadOptions::default()
        .limit(usize::try_from(limit).unwrap_or(0))
        .zone(zone)
        .every_cell(every_cell)
        .profile(profile)
        .na_quoted(na_quoted)
        .categoricals(Categoricals::new(most(0), most(1))))
}

/// The setting `memory_limit` as `R8::.memory_limit()` gives it: `NULL` for
/// the built-in limit, the memory available at the call; a number of bytes;
/// or `Inf`.
fn limit_of(x: &Robj) -> MemoryLimit {
    x.as_real()
        .and_then(MemoryLimit::of_number)
        .unwrap_or_default()
}

/// The record of the refusal `read_memory`, which R raises with `R8::.raise()`.
fn memory_refusal(r: &MemoryRefused) -> Robj {
    record_refusal(
        "memory",
        &rtemis_r8::diagnostic::Diagnostic::refusal(r, &rtemis_r8::problem::RSyntax),
    )
}

/// What was read, or what is refused, for R; with the record of the column
/// types where `profile` is set. A column that the allocator refused, and a
/// need of R's vectors above the limit, are the refusal `read_memory` of a
/// read of at most `rows` rows; the record of the message `memory_share` of
/// the read's largest need above half the limit is `memory`.
/// spec: R8/io#memory
fn outcome(
    header: &[String],
    specs: &[ColumnSpec],
    mut read: Read,
    label: &str,
    profile: bool,
    memory: &mut ReadMemory,
    rows: u64,
) -> Result<Robj> {
    let columns = header.len() as u64;
    if let Some(e) = read.memory.take() {
        return Ok(memory_refusal(&memory.refused(e, rows, columns)));
    }
    if let Some(r) = &read.refused {
        return Ok(record_refusal(
            "argument",
            &rtemis_r8_io::records::read_refusal(header, specs, r, &rtemis_r8::problem::RSyntax),
        ));
    }
    if let Some(k) = read.factor_without_levels(specs) {
        return Ok(argument_record(
            &rtemis_r8_io::records::IoRefusal::FactorNoLevels {
                column: header[k].clone(),
                received: rtemis_r8_io::records::factor_without_levels(),
            },
        ));
    }
    if read.rows > i32::MAX as u64 {
        return Ok(record_refusal(
            "rows",
            &rtemis_r8::diagnostic::Diagnostic::condition(
                &rtemis_r8_io::records::FileState::TooManyRows {
                    file: label.to_string(),
                    rows: read.rows,
                },
                &rtemis_r8::problem::RSyntax,
            ),
        ));
    }
    let result = read.result_need(specs, Layout::R);
    if let Err(r) = memory.admit(&result, read.rows, columns) {
        return Ok(memory_refusal(&r));
    }
    let share = memory
        .share()
        .map(|m| record_json(&m.record(&rtemis_r8::problem::RSyntax)));
    read_to_list(header, specs, read, profile, share)
}

macro_rules! or_refused {
    ($e:expr) => {
        match $e {
            Ok(v) => v,
            Err(r) => return Ok(r),
        }
    };
}

/// Reads a delimited file.
///
/// @param bytes Raw: The bytes of the file, or `NULL` for those of `path`.
/// @param path Character: The file.
/// @param delimiter Integer: The byte between two cells.
/// @param encoding Character: `"UTF-8"`, `"latin1"`, or `"windows-1252"`.
/// @param declared Data frame: The declared columns, as `R8::.table_type()` gives
///   them in `columns`, or `NULL` for none.
/// @param other Character: The kind of the other columns: `"infer"` or `"character"`.
/// @param na_strings Character: The texts of missing cells.
/// @param na_strings_in List: Those of columns, by name.
/// @param recode_in List: The values of texts of columns, by name, named vectors.
/// @param limits Double: The factors of a limit below and above, `NA` for none.
/// @param limits_in List: Those of columns, by name.
/// @param keep_text_in Character: The columns whose original texts are kept, each
///   in a column `<name>.text` after it in `columns`.
/// @param open Logical: Whether the type is open, or there is none.
/// @param categoricals Integer: The most levels of an inferred column of text and
///   of integer codes read as categorical, 0 for none.
/// @param limit Integer: The cells that do not read that each column lists.
/// @param time_zone Optional character: The zone of the date-times without an
///   offset; `NULL` reads them as civil date-times.
/// @param label Character: The name of the file in a message, as the call
///   gave it.
/// @param profile Logical: Whether the read describes each column for a report.
/// @param na_quoted Logical: Whether a missing code makes a quoted cell missing.
/// @param memory_limit Optional double: The setting `memory_limit`, as
///   `R8::.memory_limit()` gives it: `NULL` for the built-in limit, a number of
///   bytes, or `Inf`.
/// @param caller Character: The qualified name of the function that reads,
///   such as `"R8io::read_table"`, which the messages of its memory name.
/// @return List: what was read, with `memory`, the record of the message
///   `memory_share` or `NULL`; or `refused` and `message` or `record`. The
///   text's need is checked from the file's size before it is loaded, the
///   columns' from the bound of the rows before they are built, and R's
///   vectors' before they are built, with the text freed
///   (`rtemis_r8_io::memory`).
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn read_delimited(
    bytes: Robj,
    path: &str,
    delimiter: i32,
    encoding: &str,
    declared: Robj,
    other: &str,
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
    na_quoted: bool,
    memory_limit: Robj,
    caller: &str,
) -> Result<Robj> {
    interruptible(|| {
        let options = or_refused!(read_options(
            limit,
            time_zone,
            &categoricals,
            false,
            profile,
            na_quoted
        ));
        let mut memory = ReadMemory::new(limit_of(&memory_limit), caller, label, Source::File);
        let encoding = match encoding {
            "latin1" => Encoding::Latin1,
            "windows-1252" => Encoding::Windows1252,
            _ => Encoding::Utf8,
        };
        // The bytes that R gives, for a compressed file; `None` for those of
        // `path`, which the binding loads.
        let given: Option<&[u8]> = match bytes.as_raw_slice() {
            Some(_) if bytes.len() == 0 => Some(&[]),
            Some(b) => Some(b),
            None => None,
        };
        // The text's need, from the file's size and its first bytes, before
        // it is loaded. spec: R8/io#memory
        let text_need = match given {
            Some(b) => rtemis_r8_io::memory::text_need(b.len() as u64, b, encoding),
            None => {
                let size = std::fs::metadata(path)
                    .map_err(|e| Error::Other(e.to_string()))?
                    .len();
                let mut head = [0u8; 2];
                let n = std::io::Read::read(
                    &mut std::fs::File::open(path).map_err(|e| Error::Other(e.to_string()))?,
                    &mut head,
                )
                .unwrap_or(0);
                rtemis_r8_io::memory::text_need(size, &head[..n], encoding)
            }
        };
        if let Err(r) = memory.admit_unshaped(&text_need) {
            return Ok(memory_refusal(&r));
        }
        let mut held: Vec<u8> = match given {
            Some(_) => Vec::new(),
            None => std::fs::read(path).map_err(|e| Error::Other(e.to_string()))?,
        };
        // A text decoded into another string frees the file's bytes; a text of
        // UTF-8 is the bytes.
        let (owned, borrowed) = {
            let b: &[u8] = given.unwrap_or(&held);
            match decode(b, encoding) {
                Ok(std::borrow::Cow::Owned(t)) => (Some(t), 0..0),
                Ok(std::borrow::Cow::Borrowed(t)) => {
                    let at = t.as_ptr() as usize - b.as_ptr() as usize;
                    (None, at..at + t.len())
                }
                Err(e) => return Ok(refusal("encoding", e.to_string())),
            }
        };
        if owned.is_some() {
            held = Vec::new();
        }
        let text: &str = match &owned {
            Some(t) => t,
            // SAFETY: `decode()` checked these bytes as UTF-8.
            None => unsafe { std::str::from_utf8_unchecked(&given.unwrap_or(&held)[borrowed]) },
        };
        let held_bytes = (given.map_or(0, <[u8]>::len) + held.len()) as u64
            + owned.as_ref().map_or(0, |t| t.len() as u64);
        let delimiter = u8::try_from(delimiter).unwrap_or(0);
        let csv = match Csv::new(text, Options::default().delimiter(delimiter)) {
            Ok(c) => c,
            Err(e) => return Ok(refusal("malformed", e.to_string())),
        };
        let header = csv.header().to_vec();
        if let Some(r) = header_refusal(&header, label) {
            return Ok(r);
        }
        let specs = or_refused!(column_specs(
            &header,
            &declared,
            other,
            &na_strings,
            &na_strings_in,
            &recode_in,
            &limits,
            &limits_in,
            &keep_text_in,
            open
        ));
        // The columns' need, from the bound of the rows, before they are built.
        let rows = csv.rows_bound();
        let columns_need = csv.need(&specs, held_bytes);
        if let Err(r) = memory.admit(&columns_need, rows, header.len() as u64) {
            return Ok(memory_refusal(&r));
        }
        let read = match csv.read(&specs, &options) {
            Ok(r) => r,
            Err(e) => return Ok(refusal("malformed", e.to_string())),
        };
        // The text is freed before R's vectors are built.
        drop(csv);
        drop(owned);
        drop(held);
        outcome(&header, &specs, read, label, profile, &mut memory, rows)
    })
}

/// Reads a Parquet file.
///
/// @param file Character or external pointer: The path of the file, or the file
///   that `parquet_open()` opens, which the read takes and closes.
/// @param declared,other,na_strings,na_strings_in,recode_in,limits,limits_in,keep_text_in,open,categoricals,limit,time_zone,label,profile,memory_limit,caller
///   As `read_delimited()` takes them.
/// @return List: what was read, with `memory`, or `refused` and `message` or
///   `record`. The stored cells' need is checked from the file's metadata
///   before they are read, the columns' before they are built, and R's
///   vectors' before they are built (`rtemis_r8_io::memory`).
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn read_parquet(
    file: Robj,
    declared: Robj,
    other: &str,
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
    interruptible(|| {
        let options = or_refused!(read_options(
            limit,
            time_zone,
            &categoricals,
            false,
            profile,
            false
        ));
        let mut memory = ReadMemory::new(limit_of(&memory_limit), caller, label, Source::File);
        let file = match file.as_str() {
            Some(path) => match Parquet::open(path) {
                Ok(f) => f,
                Err(e) => return Ok(parquet_refusal(e)),
            },
            None => take_opened(&file)?.ok_or_else(|| {
                Error::Other("R8.io: the Parquet file of the read is closed".to_string())
            })?,
        };
        let header = file.header();
        if let Some(r) = header_refusal(header, label) {
            return Ok(r);
        }
        let specs = or_refused!(column_specs(
            header,
            &declared,
            other,
            &na_strings,
            &na_strings_in,
            &recode_in,
            &limits,
            &limits_in,
            &keep_text_in,
            open
        ));
        let read = match file.read_within(&specs, &options, &mut memory) {
            Ok(r) => r,
            Err(e) => return Ok(parquet_refusal(e)),
        };
        let rows = file.rows();
        let header = header.to_vec();
        drop(file);
        outcome(&header, &specs, read, label, profile, &mut memory, rows)
    })
}

/// Reads the vectors of a table in memory as the columns of a file: a character
/// vector as texts, which an undeclared column reads by the grammar of a file's
/// cells, and a vector of another type as stored values, which a declared kind
/// reads where they are of it exactly. `"smart"` decides on every cell.
///
/// @param columns List: The vectors, by name.
/// @param declared,other,na_strings,na_strings_in,recode_in,limits,limits_in,keep_text_in,open,categoricals,limit,time_zone,label,profile,memory_limit,caller
///   As `read_delimited()` takes them.
/// @return List: what was read, with `memory`, or `refused` and `message` or
///   `record`. The columns are reserved for the rows, and R's vectors' need
///   is checked before they are built (`rtemis_r8_io::memory`).
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn read_vectors(
    columns: List,
    declared: Robj,
    other: &str,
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
    interruptible(|| {
        let options = or_refused!(read_options(
            limit,
            time_zone,
            &categoricals,
            true,
            profile,
            true
        ));
        let mut memory = ReadMemory::new(limit_of(&memory_limit), caller, label, Source::Table);
        let header: Vec<String> = columns.iter().map(|(k, _)| k.to_string()).collect();
        let held: Vec<Robj> = columns.values().collect();
        let vectors = held.iter().map(Vector::of).collect::<Result<Vec<_>>>()?;
        let rows = held.first().map_or(0, |c| c.len());
        let mut specs = or_refused!(column_specs(
            &header,
            &declared,
            other,
            &na_strings,
            &na_strings_in,
            &recode_in,
            &limits,
            &limits_in,
            &keep_text_in,
            open
        ));
        // A factor that no type declares keeps its levels and its ordered flag,
        // a date-time its zone, and a civil date-time its kind, which
        // `time_zone` does not change; a column of text reads as a file's
        // cells. spec: R8/io#stored-cells
        for (spec, v) in specs.iter_mut().zip(&vectors) {
            if spec.declared {
                continue;
            }
            match v.form {
                Form::Factor => {
                    spec.kind = Kind::Factor {
                        levels: v.levels.clone(),
                        ordered: v.ordered,
                    }
                }
                Form::DateTime => spec.zone = v.zone.clone(),
                Form::Civil => spec.kind = Kind::Civil,
                Form::Text => spec.infer_texts = true,
                _ => {}
            }
        }
        let read = read_stored(
            &specs,
            rows as u64,
            |k| {
                let v = &vectors[k];
                (0..rows).map(move |i| v.stored_cell(i))
            },
            |k| vectors[k].kind(),
            &options,
        );
        outcome(
            &header,
            &specs,
            read,
            label,
            profile,
            &mut memory,
            rows as u64,
        )
    })
}

/// A Parquet file open for one read, with its footer parsed: `read_parquet()`
/// takes the file and closes it at the end of the read, and `parquet_close()`
/// closes it where a refusal ends the read first.
struct Opened(RefCell<Option<Parquet>>);

/// Takes the file that an external pointer of `parquet_open()` holds, which leaves
/// it empty; `None` where a read or `parquet_close()` has taken it.
fn take_opened(file: &Robj) -> Result<Option<Parquet>> {
    let held = ExternalPtr::<Opened>::try_from(file)
        .map_err(|_| Error::Other("R8.io: no Parquet file of `parquet_open()`".to_string()))?;
    Ok(held.0.borrow_mut().take())
}

/// Opens a Parquet file and parses its footer once for a read: the schema, and
/// the key `r8` of its key-value metadata, a table's descriptor in base64.
///
/// @param path Character: The file.
/// @return List: `file`, an external pointer to the open file, which
///   `read_parquet()` takes; and `key`, the text of the key `r8`, or `NULL` for a
///   file without the key; or `refused` and `message` for a file that does not open.
/// @keywords internal
/// @noRd
#[extendr]
fn parquet_open(path: &str) -> Result<Robj> {
    Ok(match Parquet::open(path) {
        Ok(p) => {
            let key: Robj = p.key("r8").map_or_else(|| ().into(), Robj::from);
            list!(
                file = ExternalPtr::new(Opened(RefCell::new(Some(p)))),
                key = key
            )
            .into()
        }
        Err(e) => parquet_refusal(e),
    })
}

/// Closes a Parquet file of `parquet_open()` that a read has not taken.
///
/// @param file External pointer: What `parquet_open()` gives as `file`.
/// @return `NULL`, invisibly.
/// @keywords internal
/// @noRd
#[extendr(invisible)]
fn parquet_close(file: Robj) -> Result<()> {
    drop(take_opened(&file)?);
    Ok(())
}

/// What a Parquet file that does not read gives R: a malformed file's
/// message; the record `file_unreadable` of a file with columns that R8 does
/// not read, each named with its form, with the code in R that reads the
/// others and sets their types (`records::columns_unread_record()`); or the
/// record `read_memory`. spec: R8/io#parquet
fn parquet_refusal(e: ParquetError) -> Robj {
    match e {
        ParquetError::File(m) => refusal("malformed", m),
        ParquetError::Columns { file, unread, read } => record_refusal(
            "column",
            &rtemis_r8_io::records::columns_unread_record(
                &file,
                &unread,
                read,
                &rtemis_r8::problem::RSyntax,
            ),
        ),
        ParquetError::Memory(r) => memory_refusal(&r),
    }
}

/// What was read, as R's vectors; with `types`, the record of each column's type
/// ([`Read::column_type`], `rtemis_r8::record::encode_column_types()`), where
/// `profile` is set, and `NULL` otherwise; and `memory`, the record of the
/// message `memory_share`, or `NULL`. Each column of the read is freed once
/// its vector is built, as `Read::result_need()` counts. spec: R8/io#memory
fn read_to_list(
    header: &[String],
    specs: &[ColumnSpec],
    mut read: Read,
    profile: bool,
    memory: Option<String>,
) -> Result<Robj> {
    let row = |r: u64| r as i32 + 1;
    let inference =
        rtemis_r8_io::message::inference_lines(header, &read, &rtemis_r8::problem::RSyntax);
    // The kinds of the columns whose texts a message states.
    let forms: Vec<Option<&str>> = read
        .columns
        .iter()
        .map(|c| match c.kind() {
            Kind::Date => Some("date"),
            Kind::DateTime => Some("date-time"),
            Kind::Civil => Some("civil date-time"),
            _ => None,
        })
        .collect();
    let types: Robj = if profile {
        let types: Vec<rtemis_r8::ir::FieldType> = (0..header.len())
            .map(|k| read.column_type(k, &specs[k]))
            .collect();
        Raw::from_bytes(&rtemis_r8::record::encode_column_types(
            header.iter().map(String::as_str).zip(&types),
        ))
        .into()
    } else {
        ().into()
    };
    let placed = read.table_columns(header);
    let (mut columns, mut names): (Vec<Robj>, Vec<String>) = (
        Vec::with_capacity(placed.len()),
        Vec::with_capacity(placed.len()),
    );
    let mut of: Vec<(String, String)> = Vec::new();
    for (name, place) in placed {
        match place {
            Placed::Column(k) => {
                let kind = read.kind_of(k, &specs[k]);
                let cells = std::mem::replace(&mut read.columns[k], Column::Logical(Vec::new()));
                columns.push(vector(&cells, &kind, read.zone_of(k, &specs[k]))?);
            }
            Placed::Texts(k) => {
                let at = read
                    .texts
                    .iter()
                    .position(|(c, _)| *c == k)
                    .expect("the texts of a placed column");
                let t = std::mem::take(&mut read.texts[at].1);
                columns.push(texts(&t));
                of.push((name.clone(), header[k].clone()));
            }
            _ => unreachable!("a column of the header or of its texts"),
        }
        names.push(name);
    }
    read.columns.clear();
    let mut columns: Robj = List::from_values(columns).into();
    columns.set_attrib("names", strings(names.len(), |i| Some(&names[i])))?;
    let of: Robj = if of.is_empty() {
        ().into()
    } else {
        let mut v = strings(of.len(), |i| Some(&of[i].1));
        v.set_attrib("names", strings(of.len(), |i| Some(&of[i].0)))?;
        v
    };
    let unread = &read.unread;
    let unread: Robj = list!(
        column = strings(unread.len(), |i| Some(&header[unread[i].column])),
        text = strings(unread.len(), |i| unread[i].text.as_deref()),
        cells = unread.iter().map(|u| u.cells as f64).collect::<Vec<_>>(),
        form = strings(unread.len(), |i| forms[unread[i].column]),
        rows = List::from_values(
            unread
                .iter()
                .map(|u| u.rows.iter().map(|&r| row(r)).collect::<Vec<_>>())
        )
    )
    .into();
    let cells = &read.unread_cells;
    let cells: Robj = list!(
        column = strings(cells.len(), |i| Some(&header[cells[i].column])),
        row = cells.iter().map(|c| row(c.row)).collect::<Vec<_>>(),
        text = strings(cells.len(), |i| Some(&cells[i].text))
    )
    .into();
    let recoded = &read.recoded;
    let recoded: Robj = list!(
        column = strings(recoded.len(), |i| Some(&header[recoded[i].column])),
        text = strings(recoded.len(), |i| Some(
            &specs[recoded[i].column].recode[recoded[i].text].0
        )),
        value = recoded
            .iter()
            .map(|r| value_text(&specs[r.column].recode[r.text].1))
            .collect::<Vec<_>>(),
        cells = recoded.iter().map(|r| r.cells as f64).collect::<Vec<_>>()
    )
    .into();
    let lines: Robj = list!(
        line = read
            .widths
            .iter()
            .map(|w| w.line as f64)
            .collect::<Vec<_>>(),
        cells = read
            .widths
            .iter()
            .map(|w| w.cells as i32)
            .collect::<Vec<_>>(),
        all = read.other_widths as f64,
        width = header.len() as i32
    )
    .into();
    let replaced = &read.replaced;
    let values: Vec<Option<String>> = replaced
        .iter()
        .map(|r| r.value.as_ref().map(value_text))
        .collect();
    let replaced: Robj = list!(
        column = strings(replaced.len(), |i| Some(&header[replaced[i].column])),
        text = strings(replaced.len(), |i| Some(&replaced[i].text)),
        value = strings(replaced.len(), |i| values[i].as_deref()),
        cells = replaced.iter().map(|r| r.cells as f64).collect::<Vec<_>>(),
        first_row = replaced
            .iter()
            .map(|r| row(r.first_row))
            .collect::<Vec<_>>(),
        why = replaced
            .iter()
            .map(|r| match r.why {
                Replacement::Missing => "missing code",
                Replacement::Residue => "missing by smart",
                Replacement::Limit => "limit",
                Replacement::Recoded => "recoded",
            })
            .collect::<Vec<_>>()
    )
    .into();
    let decided = &read.decided;
    let decided: Robj = list!(
        column = strings(decided.len(), |i| Some(&header[decided[i].column])),
        sampled = decided.iter().map(|d| d.sampled as f64).collect::<Vec<_>>(),
        sample_fits = decided
            .iter()
            .map(|d| d.sample_fits as f64)
            .collect::<Vec<_>>(),
        cells = decided.iter().map(|d| d.cells as f64).collect::<Vec<_>>(),
        fits = decided.iter().map(|d| d.fits as f64).collect::<Vec<_>>(),
        again = decided.iter().map(|d| d.again).collect::<Vec<_>>(),
        identifiers = decided.iter().map(|d| d.identifiers).collect::<Vec<_>>()
    )
    .into();
    let profiles = &read.profiles;
    let profiles: Robj = list!(
        column = strings(profiles.len(), |i| Some(&header[i])),
        type_basis = profiles
            .iter()
            .map(|p| p.type_basis.name())
            .collect::<Vec<_>>(),
        missing = profiles
            .iter()
            .map(|p| p.missing as f64)
            .collect::<Vec<_>>(),
        distinct = profiles
            .iter()
            .map(|p| p.distinct as f64)
            .collect::<Vec<_>>(),
        fits = profiles
            .iter()
            .map(|p| p.fits.unwrap_or(f64::NAN))
            .collect::<Vec<_>>()
    )
    .into();
    // The texts that `"smart"` read as missing, by column.
    let mut residues: Vec<(String, Vec<String>)> = Vec::new();
    for r in read
        .replaced
        .iter()
        .filter(|r| r.why == Replacement::Residue)
    {
        let column = &header[r.column];
        match residues.iter_mut().find(|(c, _)| c == column) {
            Some((_, texts)) => texts.push(r.text.clone()),
            None => residues.push((column.clone(), vec![r.text.clone()])),
        }
    }
    let na_strings_in: Robj = {
        let mut l = List::from_values(residues.iter().map(|(_, t)| Robj::from(t.clone())));
        l.set_names(residues.iter().map(|(c, _)| c.as_str()))?;
        l.into()
    };
    let places: Robj = match read.places {
        Some(p) => list!(taken = p.taken as i32, of = p.of as i32).into(),
        None => ().into(),
    };
    Ok(list!(
        rows = read.rows as i32,
        columns = columns,
        unread = unread,
        cells = cells,
        recoded = recoded,
        lines = lines,
        replaced = replaced,
        decided = decided,
        places = places,
        profiles = profiles,
        na_strings_in = na_strings_in,
        of = of,
        inference = inference,
        types = types,
        memory = memory.map_or_else(|| Robj::from(()), Robj::from)
    )
    .into())
}

/// A value as R writes it.
fn value_text(v: &Scalar) -> String {
    match v {
        Scalar::Logical(b) => (if *b { "TRUE" } else { "FALSE" }).to_string(),
        Scalar::Integer(i) => i.to_string(),
        Scalar::Double(d) => number_text(*d),
        Scalar::Text(t) => format!("{t:?}"),
        Scalar::Date(d) => date_text(i64::from(*d)),
        Scalar::DateTime(m) => datetime_text(*m),
        Scalar::Civil(m) => rtemis_r8::civil::display(*m),
    }
}

/// How the elements of R's vector are written.
#[derive(Clone, Copy, PartialEq)]
enum Form {
    Logical,
    Integer,
    Double,
    Text,
    Date,
    DateTime,
    /// A civil date-time of R8's class `r8_civil_datetime`.
    Civil,
    Factor,
}

/// The cells of R's vector, with a factor's levels and ordered flag and a
/// date-time's zone, `None` where its `tzone` is absent or `""`.
struct Vector {
    x: SEXP,
    form: Form,
    levels: Vec<String>,
    ordered: bool,
    zone: Option<String>,
}

impl Vector {
    fn of(x: &Robj) -> Result<Vector> {
        let s = unsafe { x.get() };
        let form = if x.inherits("factor") {
            Form::Factor
        } else if x.inherits("Date") {
            Form::Date
        } else if x.inherits("POSIXct") {
            Form::DateTime
        } else if x.inherits(CIVIL) {
            Form::Civil
        } else {
            match unsafe { TYPEOF(s) } {
                SEXPTYPE::LGLSXP => Form::Logical,
                SEXPTYPE::INTSXP => Form::Integer,
                SEXPTYPE::REALSXP => Form::Double,
                SEXPTYPE::STRSXP => Form::Text,
                _ => return Err(Error::Other("a column has no text".to_string())),
            }
        };
        let levels = match form {
            Form::Factor => x
                .get_attrib("levels")
                .map(|l| non_na_strings(&l))
                .unwrap_or_default(),
            _ => Vec::new(),
        };
        let zone = match form {
            Form::DateTime => x
                .get_attrib("tzone")
                .and_then(|z| z.as_str().map(str::to_string))
                .filter(|z| !z.is_empty()),
            _ => None,
        };
        Ok(Vector {
            x: s,
            form,
            levels,
            ordered: form == Form::Factor && x.inherits("ordered"),
            zone,
        })
    }

    /// The cell at `i` as a stored cell: a text unquoted, the label of a factor as a
    /// text, and a value of another type as itself.
    fn stored_cell(&self, i: usize) -> Stored<'_> {
        let at = i as R_xlen_t;
        unsafe {
            match self.form {
                Form::Text => {
                    let c = STRING_ELT(self.x, at);
                    if c == R_NaString {
                        return Stored::Missing;
                    }
                    let t = std::ffi::CStr::from_ptr(extendr_ffi::R_CHAR(c));
                    Stored::Text {
                        text: t.to_string_lossy(),
                        quoted: false,
                    }
                }
                Form::Factor => match INTEGER_ELT(self.x, at) {
                    NA_INTEGER => Stored::Missing,
                    k => match self.levels.get((k - 1) as usize) {
                        Some(l) => Stored::Text {
                            text: std::borrow::Cow::Borrowed(l),
                            quoted: false,
                        },
                        None => Stored::Missing,
                    },
                },
                Form::Logical => match LOGICAL_ELT(self.x, at) {
                    NA_INTEGER => Stored::Missing,
                    v => Stored::Logical(v != 0),
                },
                Form::Integer => match INTEGER_ELT(self.x, at) {
                    NA_INTEGER => Stored::Missing,
                    v => Stored::Integer(i64::from(v)),
                },
                Form::Double => {
                    let v = REAL_ELT(self.x, at);
                    if is_missing_double(v) {
                        Stored::Missing
                    } else {
                        Stored::Double(v)
                    }
                }
                Form::Date => match self.number(i) {
                    None => Stored::Missing,
                    Some(d) => Stored::Date(d.floor() as i32),
                },
                Form::DateTime => match self.number(i) {
                    None => Stored::Missing,
                    Some(s) => Stored::DateTime((s * 1e6).round() as i64),
                },
                // R8 holds whole microseconds.
                Form::Civil => match self.number(i) {
                    None => Stored::Missing,
                    Some(m) => Stored::Clock(m as i64),
                },
            }
        }
    }

    /// The kind of the stored cells.
    fn kind(&self) -> Kind {
        match self.form {
            Form::Text => Kind::Text,
            Form::Factor => Kind::Factor {
                levels: self.levels.clone(),
                ordered: self.ordered,
            },
            Form::Logical => Kind::Logical,
            Form::Integer => Kind::Integer,
            Form::Double => Kind::Double,
            Form::Date => Kind::Date,
            Form::DateTime => Kind::DateTime,
            Form::Civil => Kind::Civil,
        }
    }

    /// The number at `i`, `None` for a missing one.
    fn number(&self, i: usize) -> Option<f64> {
        let i = i as R_xlen_t;
        unsafe {
            match TYPEOF(self.x) {
                SEXPTYPE::INTSXP => Some(INTEGER_ELT(self.x, i))
                    .filter(|v| *v != NA_INTEGER)
                    .map(f64::from),
                _ => Some(REAL_ELT(self.x, i)).filter(|v| !v.is_nan()),
            }
        }
    }
}

impl Cells for Vector {
    fn is_text(&self) -> bool {
        matches!(self.form, Form::Text | Form::Factor)
    }

    fn text(&self, row: usize, out: &mut String) -> bool {
        let i = row as R_xlen_t;
        unsafe {
            match self.form {
                Form::Logical => match LOGICAL_ELT(self.x, i) {
                    NA_INTEGER => return false,
                    v => out.push_str(if v != 0 { "TRUE" } else { "FALSE" }),
                },
                Form::Integer => match INTEGER_ELT(self.x, i) {
                    NA_INTEGER => return false,
                    v => out.push_str(&v.to_string()),
                },
                Form::Double => {
                    let v = REAL_ELT(self.x, i);
                    if is_missing_double(v) {
                        return false;
                    }
                    out.push_str(&number_text(v));
                }
                Form::Text => {
                    let c = STRING_ELT(self.x, i);
                    if c == R_NaString {
                        return false;
                    }
                    let t = std::ffi::CStr::from_ptr(extendr_ffi::R_CHAR(c));
                    out.push_str(&t.to_string_lossy());
                }
                Form::Factor => match INTEGER_ELT(self.x, i) {
                    NA_INTEGER => return false,
                    k => match self.levels.get((k - 1) as usize) {
                        Some(l) => out.push_str(l),
                        None => return false,
                    },
                },
                Form::Date => match self.number(row) {
                    None => return false,
                    Some(d) => out.push_str(&date_text(d as i64)),
                },
                Form::DateTime => match self.number(row) {
                    None => return false,
                    Some(s) => out.push_str(&datetime_text((s * 1e6).round() as i64)),
                },
                Form::Civil => match self.number(row) {
                    None => return false,
                    Some(m) => out.push_str(&rtemis_r8::civil::display(m as i64)),
                },
            }
        }
        true
    }
}

/// Writes columns as a delimited file to `to`.
///
/// `columns` holds the columns by name; `delimiter` is the byte between two
/// cells. The outer error is R's; the inner one, why the file is not written.
fn delimited_cells(
    columns: &List,
    to: &mut dyn std::io::Write,
    delimiter: i32,
) -> Result<std::result::Result<(), String>> {
    let names: Vec<String> = columns.iter().map(|(k, _)| k.to_string()).collect();
    let names: Vec<&str> = names.iter().map(String::as_str).collect();
    let held: Vec<Robj> = columns.values().collect();
    let vectors = held.iter().map(Vector::of).collect::<Result<Vec<_>>>()?;
    let cells: Vec<&dyn Cells> = vectors.iter().map(|v| v as &dyn Cells).collect();
    let rows = held.first().map_or(0, |c| c.len());
    let delimiter = u8::try_from(delimiter).unwrap_or(b',');
    Ok(rtemis_r8_io::write(to, &names, &cells, rows, delimiter).map_err(|e| e.to_string()))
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

impl TextColumn for Strings {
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
fn parquet_cells(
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
                        .map(|i| {
                            v.number(i)
                                .map_or(MISSING_DATETIME, |s| (s * 1e6).round() as i64)
                        })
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

/// The targets of a write of a table to `path`: `path`, and with a
/// descriptor beside a CSV or TSV file, `<path>.r8h`.
fn write_targets(path: &str, beside: bool) -> Vec<std::path::PathBuf> {
    let mut targets = vec![std::path::PathBuf::from(path)];
    if beside {
        targets.push(std::path::PathBuf::from(format!("{path}.r8h")));
    }
    targets
}

/// The record of a write of a table that does not write a file
/// (`rtemis_r8::file::NotWritten`), each target named as the call gave
/// `label`, `<label>.r8h` for the descriptor beside it; `cells`, where the
/// write placed the file of the cells before the failure, which the record
/// states.
fn not_written_record(
    e: &rtemis_r8::file::WriteError,
    path: &str,
    label: &str,
    cells: bool,
) -> String {
    let n = rtemis_r8::file::NotWritten::of(e, |p| {
        if p == std::path::Path::new(path) {
            label.to_string()
        } else {
            format!("{label}.r8h")
        }
    });
    record_json(&n.record(cells.then_some(label), &rtemis_r8::problem::RSyntax))
}

/// Checks the targets of a write of a table before any work
/// (`rtemis_r8::file::check()`): `path`, and with a descriptor beside a CSV or
/// TSV file, `<path>.r8h`. A target that exists without `overwrite` is
/// refused (`file_exists`), with every such file, and so is a directory
/// (`file_not_written`).
///
/// @param path Character: The file.
/// @param label Character: The file as the call gave it, which a refusal
///   names.
/// @param beside Logical: Whether the write writes a descriptor beside the
///   file, `<path>.r8h`.
/// @param overwrite Logical: Whether the write replaces the files that exist.
/// @return `NULL`, or the JSON text of the record.
/// @keywords internal
/// @noRd
#[extendr]
fn write_table_check(path: &str, label: &str, beside: bool, overwrite: bool) -> Robj {
    let targets = write_targets(path, beside);
    let targets: Vec<&std::path::Path> = targets.iter().map(|p| p.as_path()).collect();
    match rtemis_r8::file::check(&targets, overwrite) {
        Ok(()) => ().into(),
        Err(e) => not_written_record(&e, path, label, false).into(),
    }
}

/// Writes the columns of a table as the file `path` in its format, with the
/// table's descriptor where `descriptor` holds one, through a new file in the
/// directory of each file written, which then takes its place
/// (`rtemis_r8::file::Replacement`), and words the message of the write
/// (`rtemis_r8::file::write_message()`). The check of the targets refuses a
/// file that exists, the `.r8h` file of a descriptor beside a CSV or TSV file
/// included, without `overwrite` (`file_exists`), before anything is written;
/// the new files take their places once both are written, the cells first, so
/// that a write that fails before the places leaves every target as it was,
/// and the record of a place of the descriptor that fails states that the
/// cells are written. A write of a CSV or TSV file without a descriptor,
/// beside which a `.r8h` file stays, states it
/// (`rtemis_r8_io::message::descriptor_stays()`).
///
/// @param columns List: The columns by name, of UTF-8.
/// @param path Character: The file.
/// @param label Character: The file as the call gave it, which the message and
///   a refusal name.
/// @param format Character \{"csv", "tsv", "parquet"\}: The format.
/// @param delimiter Integer: The byte between two cells of a CSV or TSV file.
/// @param descriptor The table's descriptor, or `NULL`: a raw vector, the
///   bytes of the `.r8h` file beside a CSV or TSV file, or a character, its
///   base64 text, which a Parquet file holds under the key `r8`.
/// @param overwrite Logical: Whether the write replaces the files that exist.
/// @return `list(message = <text>, stays = <text or NULL>)`, `stays` the
///   message of a `.r8h` file that stays beside the file; or
///   `list(record = <JSON text>)`, the record of a file that is not written:
///   `file_exists`, or `file_not_written`.
/// @keywords internal
/// @noRd
#[extendr]
fn write_table_file(
    columns: List,
    path: &str,
    label: &str,
    format: &str,
    delimiter: i32,
    descriptor: Robj,
    overwrite: bool,
) -> Result<Robj> {
    use rtemis_r8::file::{DescriptorWritten, Replacement, WriteError};
    use std::io::Write;
    use std::path::Path;
    let parquet = format == "parquet";
    let key = descriptor.as_str().map(str::to_string);
    let bytes = descriptor.as_raw_slice().map(<[u8]>::to_vec);
    let r8h = format!("{path}.r8h");
    let r8h_label = format!("{label}.r8h");
    let target = Path::new(path);
    let refused = |e: &WriteError, cells: bool| -> Robj {
        list!(record = not_written_record(e, path, label, cells)).into()
    };
    let targets = write_targets(path, bytes.is_some());
    let targets: Vec<&Path> = targets.iter().map(|p| p.as_path()).collect();
    if let Err(e) = rtemis_r8::file::check(&targets, overwrite) {
        return Ok(refused(&e, false));
    }
    interruptible(|| {
        let (file, cells) = match Replacement::open(target, overwrite) {
            Ok(r) => r,
            Err(e) => return Ok(refused(&e, false)),
        };
        let mut out = std::io::BufWriter::new(file);
        let written = if parquet {
            let keys: Vec<(&str, &str)> = key.iter().map(|k| ("r8", k.as_str())).collect();
            parquet_cells(&columns, &mut out, &keys)?
        } else {
            delimited_cells(&columns, &mut out, delimiter)?
        };
        let written = written.and_then(|()| out.flush().map_err(|e| e.to_string()));
        drop(out);
        if let Err(why) = written {
            return Ok(refused(&WriteError::Io(target.to_path_buf(), why), false));
        }
        let beside = match &bytes {
            Some(b) => {
                let r = Path::new(&r8h);
                let (mut f, new) = match Replacement::open(r, overwrite) {
                    Ok(o) => o,
                    Err(e) => return Ok(refused(&e, false)),
                };
                if let Err(e) = f.write_all(b) {
                    return Ok(refused(
                        &WriteError::Io(r.to_path_buf(), e.to_string()),
                        false,
                    ));
                }
                drop(f);
                Some(new)
            }
            None => None,
        };
        let size = match cells.place() {
            Ok(n) => n,
            Err(e) => return Ok(refused(&e, false)),
        };
        let descriptor = match beside {
            Some(new) => match new.place() {
                Ok(n) => Some(DescriptorWritten::File(&r8h_label, n)),
                Err(e) => return Ok(refused(&e, true)),
            },
            None if key.is_some() => Some(DescriptorWritten::Key),
            None => None,
        };
        let rows = columns.values().next().map_or(0, |c| c.len()) as u64;
        let what = Received {
            rows: Some(rows),
            columns: Some(columns.len() as u64),
            ..Received::of(Object::Table)
        };
        let message = rtemis_r8::file::write_message(
            label,
            &what,
            format,
            size,
            descriptor,
            &rtemis_r8::problem::RSyntax,
        );
        let stays: Robj = if descriptor.is_none() && !parquet && Path::new(&r8h).exists() {
            rtemis_r8_io::message::descriptor_stays(label, &r8h_label).into()
        } else {
            ().into()
        };
        Ok(list!(message = message, stays = stays).into())
    })
}

/// The texts of the element `name` of a list of columns, `None` for `NA`.
fn column_texts(l: &List, name: &str) -> Vec<Option<String>> {
    let x = rview_element(l, name);
    x.as_str_iter()
        .map(|it| {
            it.map(|s| if s.is_na() { None } else { Some(s.to_string()) })
                .collect()
        })
        .unwrap_or_default()
}

/// The numbers of the element `name` of a list of columns, `NaN` for `NA`.
fn column_numbers(l: &List, name: &str) -> Vec<f64> {
    let x = rview_element(l, name);
    if let Some(s) = x.as_real_slice() {
        return s.to_vec();
    }
    x.as_integer_slice()
        .map(|s| {
            s.iter()
                .map(|&v| {
                    if v == NA_INTEGER {
                        f64::NAN
                    } else {
                        f64::from(v)
                    }
                })
                .collect()
        })
        .unwrap_or_default()
}

fn rview_element(l: &List, name: &str) -> Robj {
    l.iter()
        .find(|(n, _)| *n == name)
        .map(|(_, v)| v)
        .unwrap_or_else(|| Robj::from(()))
}

fn unread_rows(l: &List) -> Vec<rtemis_r8_io::message::UnreadRow> {
    let (column, text) = (column_texts(l, "column"), column_texts(l, "text"));
    let (cells, first) = (column_numbers(l, "cells"), column_numbers(l, "first_row"));
    let form = column_texts(l, "form");
    (0..column.len())
        .map(|i| rtemis_r8_io::message::UnreadRow {
            column: column[i].clone().unwrap_or_default(),
            text: text[i].clone(),
            cells: cells[i] as u64,
            first_row: first[i] as u64,
            form: form.get(i).cloned().flatten(),
        })
        .collect()
}

fn replaced_rows(l: &List) -> Vec<rtemis_r8_io::message::ReplacedRow> {
    let (column, text) = (column_texts(l, "column"), column_texts(l, "text"));
    let (value, why) = (column_texts(l, "value"), column_texts(l, "why"));
    let cells = column_numbers(l, "cells");
    (0..column.len())
        .map(|i| rtemis_r8_io::message::ReplacedRow {
            column: column[i].clone().unwrap_or_default(),
            text: text[i].clone().unwrap_or_default(),
            value: value[i].clone(),
            cells: cells[i] as u64,
            why: why[i].clone().unwrap_or_default(),
        })
        .collect()
}

fn column_rows(l: &List) -> Vec<rtemis_r8_io::message::ColumnRow> {
    let (column, kind) = (column_texts(l, "column"), column_texts(l, "type"));
    let type_basis = column_texts(l, "type_basis");
    let (missing, fits) = (column_numbers(l, "missing"), column_numbers(l, "fits"));
    let distinct = column_numbers(l, "distinct");
    (0..column.len())
        .map(|i| rtemis_r8_io::message::ColumnRow {
            column: column[i].clone().unwrap_or_default(),
            kind: kind[i].clone().unwrap_or_default(),
            type_basis: type_basis[i].clone().unwrap_or_default(),
            missing: missing[i] as u64,
            fits: Some(fits[i]).filter(|f| !f.is_nan()),
            distinct: distinct[i] as u64,
        })
        .collect()
}

/// The record of the texts that do not read (`cells_unread`): its headline,
/// the texts and the arguments that complete the read as its detail, and the
/// call that gives a report as its suggestion.
///
/// @param label Character: The name of the file or the table.
/// @param type_name Character: The type, or `NA` for none.
/// @param rows Double: The rows read.
/// @param unread List: `column`, `text`, `cells`, and `first_row` of the texts.
/// @param limits Double: The two factors of `limits` in the call, the factor
///   below first, each `NA` where the call gives none; the suggested
///   `limits()` keeps them.
/// @param received Character: The file or the table, as R8 describes it in JSON
///   (`R8::.received_json()`); a text that does not read is refused.
/// @param report Character: The call that gives a report, with its gloss.
/// @return Character: The record's JSON text.
/// @keywords internal
/// @noRd
#[extendr]
fn unread_record(
    label: &str,
    type_name: Robj,
    rows: f64,
    unread: List,
    limits: Robj,
    received: &str,
    report: &str,
) -> Result<String> {
    let received = Received::from_fact("cells_unread", "received", Some(received));
    let type_name = type_name
        .as_str()
        .filter(|_| !type_name.is_na())
        .map(str::to_string);
    let text = rtemis_r8_io::message::unread_error(
        label,
        type_name.as_deref(),
        rows as u64,
        &unread_rows(&unread),
        factors(&limits),
        &rtemis_r8::problem::RSyntax,
    );
    let record = rtemis_r8_io::records::unread_record(&text, received.map_err(fact_error)?, report);
    Ok(record_json(&record))
}

/// The refusal of a record's fact, in the core's words ([`FactError`]).
fn fact_error(e: FactError) -> Error {
    Error::Other(e.to_string())
}

/// The record of R8.io's message `key` from its facts, as R raises it with
/// `R8::.raise()` (`rtemis_r8_io::records`): an argument of a read or a write
/// that does not apply, or a file that does not read or write. A fact
/// `received` is the JSON text of `R8::.received_json()`; a missing fact and a
/// `received` that does not read are refused in the core's words.
///
/// @param key Character: The record's code.
/// @param facts List: The facts, by name.
/// @return Character: The record's JSON text.
/// @keywords internal
/// @noRd
#[extendr]
fn io_record(key: &str, facts: List) -> Result<String> {
    use rtemis_r8::diagnostic::Diagnostic;
    use rtemis_r8_io::records::{FileState, IoRefusal};
    let fact = |name: &str| -> Option<String> {
        facts
            .iter()
            .find(|(n, _)| *n == name)
            .and_then(|(_, v)| v.as_str().map(str::to_string))
    };
    let text = |name: &str| -> Result<String> {
        fact(name).ok_or_else(|| fact_error(FactError::new(key, name, FactProblem::Missing)))
    };
    let received = || -> Result<Received> {
        Received::from_fact(key, "received", fact("received").as_deref()).map_err(fact_error)
    };
    let s = rtemis_r8::problem::RSyntax;
    let refusal = match key {
        "no_columns" => Some(IoRefusal::NoColumns {
            received: received()?,
        }),
        "column_not_vector" => Some(IoRefusal::ColumnNotVector {
            column: text("column")?,
            received: received()?,
        }),
        "recode_missing" => Some(IoRefusal::RecodeMissing {
            column: text("column")?,
            text: text("text")?,
            received: received()?,
        }),
        "recode_not_admitted" => Some(IoRefusal::RecodeNotAdmitted {
            column: text("column")?,
            text: text("text")?,
            expected: text("expected")?,
            received: received()?,
        }),
        "format_unknown" => Some(IoRefusal::FormatUnknown {
            file: text("file")?,
            write: fact("call").as_deref() == Some("write"),
            received: received()?,
        }),
        "argument_of_delimited" => Some(IoRefusal::ArgumentOfDelimited {
            argument: text("argument")?,
            received: received()?,
        }),
        "parquet_compressed" => Some(IoRefusal::ParquetCompressed {
            received: received()?,
        }),
        // The descriptor as a refusal names it: the `.r8h` file, or the key
        // `r8` where the fact is empty.
        "descriptor_option" => Some(IoRefusal::DescriptorOption {
            argument: text("argument")?,
            file: text("file")?,
            descriptor: match fact("descriptor").unwrap_or_default() {
                d if d.is_empty() => rtemis_r8::r8d::Found::Key.citation(),
                d => rtemis_r8::r8d::Found::File(&d).citation(),
            },
            received: received()?,
        }),
        "descriptor_delimiter" => Some(IoRefusal::DescriptorDelimiter {
            received: received()?,
        }),
        "descriptor_invalid" => Some(IoRefusal::DescriptorInvalid {
            received: received()?,
        }),
        "delimited_compressed" => Some(IoRefusal::DelimitedCompressed {
            received: received()?,
        }),
        "delimiter_invalid" => Some(IoRefusal::DelimiterInvalid {
            received: received()?,
        }),
        "categorical_without_inference" => Some(IoRefusal::CategoricalWithoutInference {
            received: received()?,
        }),
        "column_not_read" => Some(IoRefusal::ColumnNotRead {
            argument: text("argument")?,
            name: text("name")?,
            read: facts
                .iter()
                .find(|(n, _)| *n == "read")
                .and_then(|(_, v)| {
                    v.as_str_vector()
                        .map(|v| v.into_iter().map(str::to_string).collect())
                })
                .unwrap_or_default(),
            received: received()?,
        }),
        _ => None,
    };
    if let Some(r) = refusal {
        return Ok(record_json(&Diagnostic::refusal(&r, &s)));
    }
    let state = match key {
        "file_missing" => FileState::Missing {
            file: text("file")?,
        },
        "file_unreadable" => FileState::Unreadable {
            file: text("file")?,
            why: text("why")?,
            encoding: fact("encoding").is_some(),
        },
        "file_not_decompressed" => FileState::NotDecompressed {
            file: text("file")?,
            why: text("why")?,
        },
        _ => return Err(Error::Other(format!("no record `{key}` of R8.io"))),
    };
    Ok(record_json(&Diagnostic::condition(&state, &s)))
}

/// The message of a read of a table from a file
/// (`rtemis_r8_io::message::table_read()`): the file, the type of the value,
/// its rows and columns, the time of the read from 0.2 s, and the lines of
/// the inference.
///
/// @param label Character: The name of the file.
/// @param value Optional character: The qualified name of the table type, or
///   `NULL` for a raven.
/// @param rows,columns Double: The rows and the columns of the value.
/// @param seconds Double: The time of the read.
/// @param inference Character: The lines of the inference, as the read gives
///   them.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn table_read_message(
    label: &str,
    value: Robj,
    rows: f64,
    columns: f64,
    seconds: f64,
    inference: Vec<String>,
) -> String {
    rtemis_r8_io::message::table_read(
        label,
        value.as_str(),
        rows as u64,
        columns as u64,
        seconds,
        &inference,
    )
}

/// The message of `r8set_types()` where it inferred a column of text
/// (`rtemis_r8_io::message::types_set()`): the table, its rows, and the lines
/// of the inference.
///
/// @param label Character: The table, as the call writes it.
/// @param rows Double: The rows of the table.
/// @param inference Character: The lines of the inference, as the read gives
///   them.
/// @return Character, or `NULL` where `inference` is empty.
/// @keywords internal
/// @noRd
#[extendr]
fn types_set_message(label: &str, rows: f64, inference: Vec<String>) -> Robj {
    match rtemis_r8_io::message::types_set(label, rows as u64, &inference) {
        Some(text) => text.into(),
        None => ().into(),
    }
}

/// The description of the file of a read in a record, as `R8::.received_json()`
/// describes an object in JSON (`rtemis_r8_io::records::file()`).
///
/// @param label Character: The name of the file.
/// @param rows,columns Double: The rows and the columns of the file.
/// @return Character: The JSON text.
/// @keywords internal
/// @noRd
#[extendr]
fn file_received(label: &str, rows: f64, columns: f64) -> String {
    rtemis_r8_io::records::file(label, rows as u64, columns as u64)
        .to_json()
        .to_string()
}

/// The record of the lines of another width than the header
/// (`lines_unequal`).
///
/// @param label Character: The name of the file.
/// @param width Integer: The cells of the header.
/// @param lines List: `line` and `cells` of the first lines, and `all`, their number.
/// @return Character: The record's JSON text.
/// @keywords internal
/// @noRd
#[extendr]
fn lines_record(label: &str, width: i32, lines: List) -> String {
    let (line, cells) = (
        column_numbers(&lines, "line"),
        column_numbers(&lines, "cells"),
    );
    let all = column_numbers(&lines, "all")
        .first()
        .copied()
        .unwrap_or(0.0);
    let shown: Vec<(u64, usize)> = line
        .iter()
        .zip(&cells)
        .map(|(&l, &c)| (l as u64, c as usize))
        .collect();
    record_json(&rtemis_r8::diagnostic::Diagnostic::condition(
        &rtemis_r8_io::records::FileState::LinesUnequal {
            file: label.to_string(),
            width: width.max(0) as usize,
            lines: shown,
            other: all as u64,
        },
        &rtemis_r8::problem::RSyntax,
    ))
}

/// The lines that a report of a file adds to those of its check.
///
/// @param other_lines Double: The lines of another width.
/// @param unread,columns,replaced,recoded List: The columns of the report's tables.
/// @return Character: Lines.
/// @keywords internal
/// @noRd
#[extendr]
fn file_report_lines(
    other_lines: f64,
    unread: List,
    columns: List,
    replaced: List,
    recoded: List,
) -> Vec<String> {
    let (column, text) = (
        column_texts(&recoded, "column"),
        column_texts(&recoded, "text"),
    );
    let (value, cells) = (
        column_texts(&recoded, "value"),
        column_numbers(&recoded, "cells"),
    );
    let recoded: Vec<rtemis_r8_io::message::RecodedRow> = (0..column.len())
        .map(|i| rtemis_r8_io::message::RecodedRow {
            column: column[i].clone().unwrap_or_default(),
            text: text[i].clone().unwrap_or_default(),
            value: value[i].clone().unwrap_or_default(),
            cells: cells[i] as u64,
        })
        .collect();
    rtemis_r8_io::message::file_report(
        other_lines as u64,
        &unread_rows(&unread),
        &column_rows(&columns),
        &replaced_rows(&replaced),
        &recoded,
    )
}

/// The lines of the report of an inference.
///
/// @param rows Double: The rows of the table.
/// @param columns,replaced,unread List: The columns of the report's tables.
/// @return Character: Lines.
/// @keywords internal
/// @noRd
#[extendr]
fn inference_report_lines(rows: f64, columns: List, replaced: List, unread: List) -> Vec<String> {
    rtemis_r8_io::message::inference_report(
        rows as u64,
        &column_rows(&columns),
        &replaced_rows(&replaced),
        &unread_rows(&unread),
    )
}

extendr_module! {
    mod R8_io;
    fn table_read_message;
    fn types_set_message;
    fn file_received;
    fn unread_record;
    fn lines_record;
    fn io_record;
    fn file_report_lines;
    fn inference_report_lines;
    fn read_delimited;
    fn read_parquet;
    fn read_vectors;
    fn write_table_file;
    fn write_table_check;
    fn parquet_open;
    fn parquet_close;
}
