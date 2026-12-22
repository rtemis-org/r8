//! R's vectors of the columns that are read, and the cells of R's vectors that
//! are written.

use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{
    INTEGER, INTEGER_ELT, LOGICAL, LOGICAL_ELT, R_NaString, R_xlen_t, REAL, REAL_ELT,
    Rf_allocVector, Rf_mkCharLenCE, Rf_protect, Rf_unprotect, SET_STRING_ELT, SEXP, SEXPTYPE,
    STRING_ELT, TYPEOF, cetype_t,
};
use rtemis_r8::access::micros_nearest;
use rtemis_r8::canonical::{date_text, datetime_text};
use rtemis_r8_io::{
    Cells, Column, Kind, Limits, MISSING_DATETIME, MISSING_INTEGER, Scalar, Stored, Texts,
    is_missing_double, number_text,
};

pub(super) const NA_INTEGER: i32 = i32::MIN;

/// R8's class of a civil date-time, a double of whole microseconds since the
/// civil reading 1970-01-01 00:00:00.
const CIVIL: &str = "r8_civil_datetime";

fn own(x: SEXP) -> Robj {
    unsafe { Robj::from_sexp(x) }
}

/// A `CHARSXP` of a text.
fn charsxp(t: &str) -> SEXP {
    unsafe { Rf_mkCharLenCE(t.as_ptr().cast(), t.len() as i32, cetype_t::CE_UTF8) }
}

/// A character vector of `n` texts.
pub(super) fn strings<'t>(n: usize, text: impl Fn(usize) -> Option<&'t str>) -> Robj {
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
pub(super) fn vector(c: &Column, kind: &Kind, zone: Option<&str>) -> Result<Robj> {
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

pub(super) fn texts(x: &Texts) -> Robj {
    strings(x.len(), |i| x.get(i))
}

/// The strings of a character vector without `NA`, or `NULL`.
pub(super) fn non_na_strings(x: &Robj) -> Vec<String> {
    // An empty vector's data pointer is no slice.
    if x.len() == 0 {
        return Vec::new();
    }
    x.as_str_iter()
        .map(|it| it.filter(|s| !s.is_na()).map(|s| s.to_string()).collect())
        .unwrap_or_default()
}

/// The elements of a list by their names.
pub(super) fn named_elements(x: &Robj) -> Vec<(String, Robj)> {
    let Some(l) = x.as_list() else {
        return Vec::new();
    };
    l.iter().map(|(k, v)| (k.to_string(), v)).collect()
}

/// The value at `i` of a vector, as a column's kind takes it.
pub(super) fn scalar(x: &Robj, i: usize, kind: &Kind) -> Option<Scalar> {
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
            number().map(|v| Scalar::DateTime(micros_nearest(v)))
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

/// The kind that a read gives a column of the kind `k` of `.table_type()`,
/// or of `"infer"`, `"smart"`, or `"character"`: a factor with its levels and
/// its ordered flag, and an open factor with the levels of its cells
/// ([`Kind::FactorOpen`]). A factor of no levels reads as one, and the read
/// refuses it ([`Read::factor_without_levels`]).
pub(super) fn kind(k: &str, levels: &Robj, ordered: bool) -> Kind {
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

/// The factors of a limit below and above, from R's `c(below, above)`, where
/// `NA` gives no factor. The struct `R8::Limits` declares the bounds that
/// `Limits::new()` checks, `below` in [0, 1] and `above` in [1, Inf), and R
/// refuses a factor outside them as it builds the value, before the read, so
/// every factor here is within them. spec: R8/io#the-package
pub(super) fn factors(x: &Robj) -> Limits {
    let side = |i: usize| -> Option<f64> {
        x.as_real_slice()
            .and_then(|s| s.get(i).copied())
            .filter(|v| !v.is_nan())
    };
    Limits::new(side(0), side(1))
        .expect("`R8::Limits` declares the bounds that `Limits::new()` checks")
}

/// How the elements of R's vector are written.
#[derive(Clone, Copy, PartialEq)]
pub(super) enum Form {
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
pub(super) struct Vector {
    pub(super) x: SEXP,
    pub(super) form: Form,
    pub(super) levels: Vec<String>,
    pub(super) ordered: bool,
    pub(super) zone: Option<String>,
}

impl Vector {
    pub(super) fn of(x: &Robj) -> Result<Vector> {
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
    pub(super) fn stored_cell(&self, i: usize) -> Stored<'_> {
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
                    Some(s) => Stored::DateTime(micros_nearest(s)),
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
    pub(super) fn kind(&self) -> Kind {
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
    pub(super) fn number(&self, i: usize) -> Option<f64> {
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
                    Some(s) => out.push_str(&datetime_text(micros_nearest(s))),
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
