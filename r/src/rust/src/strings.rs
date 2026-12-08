//! The writes of the strings of a new character vector, in the form of the
//! setting `string_writes` (`rtemis_r8::settings::StringWrites`): each string
//! through `SET_STRING_ELT()`, R's API, which keeps R's write barrier and the
//! reference count of the string; or stores of the pointers into the vector's
//! array ([`stores()`]), the one place where the binding writes through the
//! cast of `STRING_PTR_RO()`.
//!
//! A call stores strings directly only into a vector that it allocated, and
//! only strings that its input columns hold, which predate the vector and
//! stay reachable through those columns until the call returns, and
//! `NA_STRING`. Each such string is as old as the vector or older, so that a
//! pointer from the vector to it is never one from an older object to a
//! younger, which the write barrier records; a collection while the call
//! stores, at a check of the user's interrupt, keeps that order. The stores
//! leave the reference counts of the strings below their references. An
//! ALTREP source, whose elements its class may create as it reads them, is
//! written through `SET_STRING_ELT()`.
//!
//! A call reads the setting where it writes a column of texts
//! ([`writes_for()`]), without allocating where the setting's source holds
//! `"api"` or `"direct"`, and signals nothing: the startup message of
//! `library(R8)` states the setting ([`startup_line()`]). On an R newer than
//! `rtemis_r8::settings::R_CHECKED`, `"direct"` writes through
//! `SET_STRING_ELT()`.
//!
//! spec: R8/class-system#string-writes

use std::cell::Cell;
use std::ffi::CStr;

use extendr_api::prelude::*;
use extendr_api::{Result, SEXP};
use extendr_ffi::{R_BaseEnv, SEXPTYPE};
use rtemis_r8::settings::StringWrites;

use crate::rview::{is_null, list_member, sexptype, string_elt, xlen};

/// A string of R, a `CHARSXP`, as an element that a kernel copies.
#[repr(transparent)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Str(pub(crate) SEXP);

// SAFETY: a kernel copies the pointer and never reads the string it points to.
unsafe impl Send for Str {}
unsafe impl Sync for Str {}

/// The strings of the character vector `x` as a slice, where R holds them as
/// an array; `None` for an ALTREP vector, whose array would materialize.
///
/// # Safety
///
/// `x` is a character vector that lives, unchanged, for `'a`.
pub(crate) unsafe fn held<'a>(x: SEXP) -> Option<&'a [Str]> {
    unsafe {
        if extendr_ffi::ALTREP(x) != 0 {
            return None;
        }
        let p = extendr_ffi::STRING_PTR_RO(x).cast::<Str>();
        Some(crate::rview::slice(p, xlen(x)))
    }
}

/// The array of `v` as a slice into which a kernel stores strings directly:
/// the one place where the binding writes through the cast of
/// `STRING_PTR_RO()`. Each store into the slice is checked against the
/// vector's length.
///
/// # Safety
///
/// `v` is a character vector, not ALTREP, that the running call allocated
/// and that no R code has read; each string stored is an element of an input
/// column of the call, which predates `v` and holds the string until the
/// call returns, or `NA_STRING`; the stores run on R's thread, and nothing
/// else reads or writes `v` while the slice lives.
pub(crate) unsafe fn stores<'a>(v: SEXP) -> &'a mut [Str] {
    debug_assert!(sexptype(v) == SEXPTYPE::STRSXP);
    unsafe {
        debug_assert!(extendr_ffi::ALTREP(v) == 0);
        let p = extendr_ffi::STRING_PTR_RO(v).cast_mut().cast::<Str>();
        crate::rview::slice_mut(p, xlen(v))
    }
}

/// `NA_STRING`, R's missing string.
pub(crate) fn na() -> Str {
    Str(unsafe { extendr_ffi::R_NaString })
}

thread_local! {
    // R calls these functions on one thread.
    /// The columns of texts written since the counts were last taken
    /// (`r8_string_writes_counts()`): those stored directly, and those
    /// written through `SET_STRING_ELT()`. A build with the feature `oracle`,
    /// for R8's tests, counts them.
    #[cfg(feature = "oracle")]
    static COUNTS: Cell<[u32; 2]> = const { Cell::new([0, 0]) };
    /// The major and minor version of R, read once in a session.
    static R_VERSION: Cell<Option<(u32, u32)>> = const { Cell::new(None) };
}

/// Counts a column of texts written in the form `w`, in a build with the
/// feature `oracle`; any other build counts nothing.
#[inline]
pub(crate) fn count(w: StringWrites) {
    #[cfg(feature = "oracle")]
    COUNTS.with(|c| {
        let mut n = c.get();
        n[usize::from(w == StringWrites::Api)] += 1;
        c.set(n);
    });
    #[cfg(not(feature = "oracle"))]
    let _ = w;
}

/// The major and minor version of the running R, from `R.version`: `(0, 0)`
/// where it does not read as two whole numbers.
fn r_version() -> (u32, u32) {
    if let Some(v) = R_VERSION.with(Cell::get) {
        return v;
    }
    #[allow(improper_ctypes)]
    unsafe extern "C" {
        fn Rf_eval(call: SEXP, env: SEXP) -> SEXP;
    }
    // A symbol of base R, whose value R reads without error.
    let v = unsafe { Rf_eval(crate::rview::sym_r_version(), R_BaseEnv) };
    let part = |name: &str| -> Option<u32> {
        let s = string_elt(list_member(v, name)?, 0)?;
        s.split('.').next()?.parse().ok()
    };
    let version = part("major").zip(part("minor")).unwrap_or((0, 0));
    R_VERSION.with(|c| c.set(Some(version)));
    version
}

/// The form that a value of the setting names, where it is a character
/// vector of one element without attributes, `"api"` or `"direct"`; `None`
/// for any other value.
fn plain_form(v: SEXP) -> Option<StringWrites> {
    if sexptype(v) != SEXPTYPE::STRSXP || xlen(v) != 1 || crate::rview::attrib_count(v) != 0 {
        return None;
    }
    let s = unsafe { extendr_ffi::STRING_ELT(v, 0) };
    if s == unsafe { extendr_ffi::R_NaString } {
        return None;
    }
    let text = unsafe { CStr::from_ptr(extendr_ffi::R_CHAR(s)) };
    StringWrites::from_name(text.to_str().ok()?)
}

/// The form that the setting `string_writes` gives, read from R's sources in
/// the core's order without allocating: the option `r8.string_writes`, then
/// the environment variable `R8_STRING_WRITES` as R8 read it when it loaded
/// ([`crate::settings::with_env_value()`]), then `"api"`. `None` where the
/// first source that holds a value holds another than `"api"` or `"direct"`,
/// which [`crate::settings::session_value()`] checks against the setting's
/// type.
fn plain_setting() -> Option<StringWrites> {
    let v = crate::rview::option(crate::rview::sym_r8_string_writes());
    if !is_null(v) {
        return plain_form(v);
    }
    crate::settings::with_env_value("R8_STRING_WRITES", |v| match v {
        Some(v) => StringWrites::from_name(v),
        None => Some(StringWrites::Api),
    })
}

/// The form in which the running call writes the strings of its new
/// character vectors, where any of `columns`, its sources, is a character
/// vector: the setting `string_writes` ([`plain_setting()`], or
/// [`crate::settings::session_value()`] for a value that it does not read),
/// and `"api"` for a `"direct"` on an R newer than the version checked. A
/// call without a character vector reads no setting and takes `"api"`. `Err`
/// holds the refusal of a source's value that is not of the setting's type,
/// of the class `r8_refused`, which the call returns.
pub(crate) fn writes_for(
    columns: impl IntoIterator<Item = SEXP>,
) -> Result<std::result::Result<StringWrites, Robj>> {
    if !columns.into_iter().any(|x| sexptype(x) == SEXPTYPE::STRSXP) {
        return Ok(Ok(StringWrites::Api));
    }
    let chosen = match plain_setting() {
        Some(w) => w,
        None => match crate::settings::session_value("string_writes")? {
            Ok((v, _)) => crate::utf8::one(&v)
                .and_then(|s| StringWrites::from_name(&s))
                .unwrap_or(StringWrites::Api),
            Err(refused) => return Ok(Err(refused)),
        },
    };
    Ok(Ok(match chosen {
        StringWrites::Api => StringWrites::Api,
        w => w.on_r(r_version()),
    }))
}

/// The line of the startup message on the setting `string_writes`
/// (`StringWrites::startup_line()`), read from R's sources as a call reads
/// it, with the name of its source; `None` for `"api"` and for a value that a
/// call refuses, which the call states.
pub(crate) fn startup_line() -> Result<Option<String>> {
    let Ok((v, at)) = crate::settings::session_value("string_writes")? else {
        return Ok(None);
    };
    let Some(form) = crate::utf8::one(&v).and_then(|s| StringWrites::from_name(&s)) else {
        return Ok(None);
    };
    let setting = rtemis_r8::settings::setting("string_writes");
    let source = setting
        .and_then(|s| s.r_sources.get(at).map(|src| src.r_name(s)))
        .unwrap_or_default();
    Ok(form.startup_line(r_version(), &source))
}

/// The columns of texts written since the last call, which it clears: those
/// stored directly, and those written through `SET_STRING_ELT()`. A build
/// with the feature `oracle` registers it, for R8's tests.
#[cfg(feature = "oracle")]
#[extendr]
fn r8_string_writes_counts() -> Robj {
    let [direct, api] = COUNTS.with(|c| c.replace([0, 0]));
    let mut r = Robj::from(vec![direct as i32, api as i32]);
    let _ = r.set_names(["direct", "api"]);
    r
}

#[cfg(feature = "oracle")]
extendr_module! {
    mod strings;
    fn r8_string_writes_counts;
}

#[cfg(not(feature = "oracle"))]
extendr_module! {
    mod strings;
}

#[cfg(test)]
mod tests {
    use rtemis_r8::settings::{Source, setting};

    #[test]
    fn the_plain_reader_reads_the_sources_of_the_core_in_order() {
        assert_eq!(
            setting("string_writes").unwrap().r_sources,
            [
                Source::Option("r8.string_writes"),
                Source::Env("R8_STRING_WRITES"),
                Source::Builtin
            ]
        );
    }
}
