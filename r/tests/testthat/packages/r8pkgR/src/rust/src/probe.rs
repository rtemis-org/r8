//! The `.Call()` entries of the package's own, outside R8's calls, each of
//! which reads its argument through `rtemis-r8-api`, and so R8's C
//! interface: [`r8pkgr_variant()`], for the tests of `value_without_variant`,
//! of `type_mismatch` of an object that is not an R8 value, and of
//! `api_unregistered`, in a session where R8 is not loaded; and
//! [`r8pkgr_double()`] and [`r8pkgr_doubles()`], for the tests of
//! `type_mismatch` of an R object of another type or length; and
//! [`r8pkgr_read()`], for the tests of `na_value` and `string_not_utf8`.
//! [`r8pkgr_codec_runs()`] takes no argument, and counts the runs of a codec,
//! for the tests of the check of a value at its first use.

use rtemis_r8_api as r8;
use rtemis_r8_api::sys::{self, R_xlen_t, SEXP};
use rtemis_r8_api::{Borrowed, Field, FromR};

/// `x -> character`: the variant of the R8 value `x`, which
/// `r8::call::r_variant()` reads, or the code and the message of its error;
/// registered in `src/entrypoint.c`.
///
/// # Safety
///
/// R calls it on its main thread with an R object.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8pkgr_variant(x: SEXP) -> SEXP {
    let out = match unsafe { r8::call::r_variant(x) } {
        Ok(v) => vec![v],
        Err(e) => vec![e.code, e.message],
    };
    unsafe { strings(&out) }
}

/// `x -> character`: `"read"` where `x` reads as one double of a field
/// (`Field::from_r()`), or the code and the message of its error;
/// registered in `src/entrypoint.c`.
///
/// # Safety
///
/// R calls it on its main thread with an R object.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8pkgr_double(x: SEXP) -> SEXP {
    let out = match unsafe { <f64 as Field>::from_r(x) } {
        Ok(_) => vec!["read".to_string()],
        Err(e) => vec![e.code, e.message],
    };
    unsafe { strings(&out) }
}

/// `x -> character`: `"read"` where `x` reads as the doubles of the argument
/// `x` (`Borrowed::hold()`), or the code and the message of its error;
/// registered in `src/entrypoint.c`.
///
/// # Safety
///
/// R calls it on its main thread with an R object.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8pkgr_doubles(x: SEXP) -> SEXP {
    let out = match unsafe { <[f64] as Borrowed>::hold(x, "x") } {
        Ok(_) => vec!["read".to_string()],
        Err(e) => vec![e.code, e.message],
    };
    unsafe { strings(&out) }
}

/// `(x, form) -> character`: `"read"` where `x` reads in the form `form`,
/// or the code and the message of its error: `"logical"` and `"string"`,
/// a field (`Field::from_r()`); `"double"`, an argument (`FromR::from_arg()`);
/// and `"logicals"` and any other form, a string, a borrowed argument
/// (`Borrowed::hold()`).
/// Registered in `src/entrypoint.c`.
///
/// # Safety
///
/// R calls it on its main thread with an R object and a string.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8pkgr_read(x: SEXP, form: SEXP) -> SEXP {
    let form = unsafe { <String as Field>::from_r(form) }.unwrap_or_default();
    let read = unsafe {
        match form.as_str() {
            "logical" => <bool as Field>::from_r(x).map(drop),
            "string" => <String as Field>::from_r(x).map(drop),
            "double" => <f64 as FromR>::from_arg(x, "x").map(drop),
            "logicals" => <[bool] as Borrowed>::hold(x, "x").map(drop),
            _ => <str as Borrowed>::hold(x, "x").map(drop),
        }
    };
    let out = match read {
        Ok(()) => vec!["read".to_string()],
        Err(e) => vec![e.code, e.message],
    };
    unsafe { strings(&out) }
}

/// `() -> integer`: the runs of the codec of `pkgr::Count` so far
/// ([`crate::even::runs()`]); registered in `src/entrypoint.c`.
///
/// # Safety
///
/// R calls it on its main thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8pkgr_codec_runs() -> SEXP {
    unsafe { sys::Rf_ScalarInteger(crate::even::runs()) }
}

/// `out -> character`: the R character vector of the strings `out`.
///
/// # Safety
///
/// On R's main thread.
unsafe fn strings(out: &[String]) -> SEXP {
    // R allocates a few short strings here; an allocation that fails jumps
    // over `out`, whose memory R does not reclaim.
    unsafe {
        let v = sys::Rf_protect(sys::Rf_allocVector(sys::STRSXP, out.len() as R_xlen_t));
        for (i, s) in out.iter().enumerate() {
            let c = sys::Rf_mkCharLenCE(s.as_ptr().cast(), s.len() as i32, 1);
            sys::SET_STRING_ELT(v, i as R_xlen_t, c);
        }
        sys::Rf_unprotect(1);
        v
    }
}
