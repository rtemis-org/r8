//! A `.Call()` entry of the package's own, outside R8's calls:
//! [`r8pkgr_variant()`], which reads the variant of a value through
//! `rtemis-r8-api`, and so R8's C interface, for the tests of
//! `value_without_variant` and of `api_unregistered`, in a session where R8
//! is not loaded.

use rtemis_r8_api as r8;
use rtemis_r8_api::sys::{self, R_xlen_t, SEXP};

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
