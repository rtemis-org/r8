//! The `.Call()` entries of the package's own, outside R8's calls, each of
//! which reads its argument through `rtemis-r8-api`, and so R8's C
//! interface: [`r8pkgr_variant()`], for the tests of `value_without_variant`,
//! of `type_mismatch` of an object that is not an R8 value, and of
//! `api_unregistered`, in a session where R8 is not loaded; and
//! [`r8pkgr_double()`] and [`r8pkgr_doubles()`], for the tests of
//! `type_mismatch` of an R object of another type or length.

use rtemis_r8_api as r8;
use rtemis_r8_api::sys::{self, R_xlen_t, SEXP};
use rtemis_r8_api::{Borrowed, Field};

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
