//! R8's API table (`R8Api`), errors, and calls of R functions that can jump.

use std::cell::Cell;
use std::ffi::{c_char, c_void};
use std::sync::atomic::{AtomicPtr, Ordering};

use rtemis_r8::abi::{self, ABI_VERSION, OK, Status, UNWIND};
use rtemis_r8::diagnostic::abi::{AbiRefused, AbiTable};
use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::messages::api::{ApiUnregistered, Place, placed};
use rtemis_r8::diagnostic::relations::Relation;
use rtemis_r8::diagnostic::tables::Internal;
pub(crate) use rtemis_r8::diagnostic::tables::{Check, Lent};
use rtemis_r8::diagnostic::{Condition, Diagnostic, Object, Received, Refusal};
use rtemis_r8::problem::r::RSyntax;

use crate::sys::{self, SEXP};

/// An error an impl function or a codec returns to R8: a stable code, such
/// as `zero_divisor`, and a message that says what went wrong and how to fix
/// it. R raises it as an error whose message ends with the code in
/// brackets.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Error {
    /// The stable code.
    pub code: String,
    /// The message.
    pub message: String,
}

impl Error {
    /// An error of `code` with `message`.
    pub fn new(code: impl Into<String>, message: impl Into<String>) -> Self {
        Error {
            code: code.into(),
            message: message.into(),
        }
    }

    /// Writes the error into R8's fixed buffers through R8's own fill
    /// ([`abi::Error::fill()`]), so that a code and a message of R8 that
    /// this error carries are the bytes R8 wrote.
    pub(crate) fn fill(&self, err: *mut abi::Error) {
        if let Some(e) = unsafe { err.as_mut() } {
            e.fill(&self.code, &self.message);
        }
    }

    /// The error R8 filled into `err`.
    pub(crate) fn from_abi(status: Status, err: &abi::Error) -> Self {
        if status == UNWIND {
            UNWOUND.with(|u| u.set(true));
        }
        Error::new(text(&err.code), text(&err.message))
    }
}

impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{} [{}]", self.message, self.code)
    }
}

impl std::error::Error for Error {}

/// The result of an impl function or a conversion.
pub type Result<T> = std::result::Result<T, Error>;

fn text(b: &[c_char]) -> String {
    let bytes: Vec<u8> = b
        .iter()
        .take_while(|&&c| c != 0)
        .map(|&c| c as u8)
        .collect();
    String::from_utf8_lossy(&bytes).into_owned()
}

/// An empty error report, for R8 to fill.
pub(crate) fn blank() -> abi::Error {
    abi::Error {
        code: [0; 64],
        message: [0; 1024],
    }
}

static API: AtomicPtr<abi::Api> = AtomicPtr::new(std::ptr::null_mut());

/// `table`, `found` -> the refusal of R8's table whose version or size
/// differs from the one that this crate reads, `abi_version_differs` or
/// `abi_size_differs`, which the core words ([`AbiRefused`]).
/// spec: R8/class-system#c-interface
pub(crate) fn abi_refused(table: AbiTable, found: usize) -> Error {
    let r = AbiRefused { table, found };
    Error::new(r.code(), r.sentence(&RSyntax))
}

/// `name`, `e` -> the refusal `e` of the argument `name`: its code, and its
/// message after the argument's name, as the core places it ([`placed()`]).
/// spec: R8/cleanup#the-catalog
pub(crate) fn argument_error(name: &str, e: Error) -> Error {
    let message = placed(Place::Argument(name), &e.message);
    Error::new(e.code, message)
}

/// `name`, `e` -> the refusal `e` of the field `name`, which the code that
/// `#[derive(R8)]` generates returns: its code, and its message after the
/// field's name, as the core places it ([`placed()`]).
/// spec: R8/cleanup#the-catalog
#[doc(hidden)]
pub fn field_error(name: &str, e: Error) -> Error {
    let message = placed(Place::Field(name), &e.message);
    Error::new(e.code, message)
}

/// `type_name`, `name` -> `unknown_field`: `name` is no field of the
/// Rust-stored type `type_name`, as the core words the relation
/// ([`Relation::UnknownField`]), for the code that `#[derive(R8)]` generates.
/// spec: R8/cleanup#the-catalog
#[doc(hidden)]
pub fn unknown_field(type_name: &str, name: &str) -> Error {
    refusal(&Relation::UnknownField {
        type_name: type_name.to_string(),
        name: name.to_string(),
        fields: Vec::new(),
        received: Received::of(Object::Text),
    })
}

/// `type_name`, `name` -> `unknown_variant`: `name` is no variant of the
/// Rust-stored enum `type_name`, as the core words the relation
/// ([`Relation::UnknownVariant`]), for the code that `#[derive(R8)]`
/// generates. spec: R8/cleanup#the-catalog
#[doc(hidden)]
pub fn unknown_variant(type_name: &str, name: &str) -> Error {
    refusal(&Relation::UnknownVariant {
        type_name: type_name.to_string(),
        name: name.to_string(),
        variants: Vec::new(),
        received: Received::of(Object::Text),
    })
}

/// `type_name`, `declared`, `given` -> the error `internal` of a codec of
/// `#[derive(R8)]` that R8 passes `given` fields, where the type
/// `type_name` declares `declared`: R8 passes one for each declared field,
/// so another number is a defect of R8. spec: R8/cleanup#the-catalog
#[doc(hidden)]
pub fn fields_passed(type_name: &str, declared: usize, given: usize) -> Error {
    internal(Check::FieldsPassed {
        type_name: type_name.to_string(),
        declared,
        given,
    })
}

/// `r` -> the error of the refusal `r`, which the core words: its code and
/// headline.
fn refusal(r: &dyn Refusal) -> Error {
    let d = Diagnostic::refusal(r, &RSyntax);
    Error::new(d.code, d.headline)
}

/// `check` -> the error `internal` of the failed check `check` of R8's own,
/// in the one line of the core ([`Internal::line_of()`]): a defect of R8.
/// spec: R8/cleanup#the-catalog
pub(crate) fn internal(check: Check) -> Error {
    Error::new("internal", Internal::line_of(&check, &RSyntax))
}

/// `m` -> the error of the message `m` of the catalog, which the core words:
/// the record's code and headline, which R8 raises as the package's compiled
/// error. spec: R8/cleanup#the-catalog
pub(crate) fn worded(m: &dyn Message) -> Error {
    let d = Diagnostic::message(m, &RSyntax);
    Error::new(d.code, d.headline)
}

/// `(reads, type_name) -> Error`: `na_value`, an R value of the R type
/// `type_name` (as `typeof()` gives it), or an element of a vector of it
/// where `reads` is `TypeRead::Vector`, that is `NA` where the code reads one
/// that cannot be missing. spec: R8/cleanup#the-catalog
pub(crate) fn na_value(
    reads: rtemis_r8::diagnostic::messages::services::TypeRead,
    type_name: &str,
) -> Error {
    let type_name = type_name.to_string();
    worded(&rtemis_r8::diagnostic::messages::api::NaValue { reads, type_name })
}

/// `bytes` -> `string_length_exceeded`: a string of `bytes` bytes, longer
/// than an R string. spec: R8/cleanup#the-catalog
pub(crate) fn string_length_exceeded(bytes: usize) -> Error {
    worded(
        &rtemis_r8::diagnostic::messages::api::StringLengthExceeded {
            bytes: bytes as u64,
            limit: i32::MAX as u64,
        },
    )
}

/// `member` -> the error `internal` of a member of R8's API table that is
/// absent: R8's table of this crate's ABI version and size, which [`api()`]
/// checks, holds every member, so an absent one is a defect of R8.
/// spec: R8/cleanup#the-catalog
pub(crate) fn member_absent(member: &str) -> Error {
    internal(Check::ApiMember {
        member: member.to_string(),
    })
}

/// R8's API table of ABI version `ABI_VERSION`, fetched on first use
/// ([`r8_api_entry()`]); `api_unregistered` where R8 is not loaded.
pub(crate) fn api() -> Result<&'static abi::Api> {
    let p = API.load(Ordering::Acquire);
    if !p.is_null() {
        return Ok(unsafe { &*p });
    }
    let Some(f) = r8_api_entry() else {
        return Err(worded(&ApiUnregistered {}));
    };
    let f: unsafe extern "C" fn(u32) -> *const abi::Api = unsafe { std::mem::transmute(f) };
    let a = unsafe { f(ABI_VERSION) };
    if a.is_null() {
        return Err(abi_refused(AbiTable::ApiVersion, ABI_VERSION as usize));
    }
    // A table is read only at the size of this crate's header.
    let size = unsafe { (*a).size } as usize;
    if size != abi::API_SIZE {
        return Err(abi_refused(AbiTable::Api, size));
    }
    API.store(a.cast_mut(), Ordering::Release);
    Ok(unsafe { &*a })
}

/// `R_GetCCallable("R8", "r8_api")` under `R_tryCatchError()`: the address
/// of R8's entry, or `None` where R raises its error, as it does for a
/// package whose R8 is not loaded. Called on R's main thread.
/// spec: R8/class-system#c-interface
fn r8_api_entry() -> Option<*const c_void> {
    // R's error jumps over this frame to `R_tryCatchError()`: it holds no
    // value with a destructor.
    unsafe extern "C" fn body(data: *mut c_void) -> SEXP {
        unsafe {
            *data.cast::<*const c_void>() = sys::R_GetCCallable(c"R8".as_ptr(), c"r8_api".as_ptr());
            sys::R_NilValue
        }
    }
    unsafe extern "C" fn handler(_condition: SEXP, _data: *mut c_void) -> SEXP {
        unsafe { sys::R_NilValue }
    }
    let mut f: *const c_void = std::ptr::null();
    unsafe { sys::R_tryCatchError(body, (&raw mut f).cast(), handler, std::ptr::null_mut()) };
    (!f.is_null()).then_some(f)
}

/// The outcome of a call through `protect()` when R jumped: R8 keeps the
/// jump and continues it once the impl function returns.
#[derive(Debug)]
pub enum Jumped {
    /// R jumped (an error or an interrupt).
    Unwind(Error),
    /// R8 refused the call.
    Error(Error),
}

thread_local! {
    /// Whether a call through `R8Api` in the running call of a package's
    /// function returned `R8_UNWIND`: R8 holds a jump of R, which it
    /// continues once the function returns `R8_UNWIND`. The mark is kept
    /// apart from the [`Error`], since `Receiver::lent()`, `argument_error()`
    /// in `open.rs`, and a package's own code build a new error from R8's,
    /// and the function still returns `R8_UNWIND`.
    static UNWOUND: Cell<bool> = const { Cell::new(false) };
}

/// Runs `f`, a call of a package's function by R8, and gives whether R8
/// reported a jump of R during it, so that the function returns
/// `R8_UNWIND` by R8's status alone and never by the code of an error the
/// package wrote. The mark of an enclosing call is restored.
pub(crate) fn unwound_in<T>(f: impl FnOnce() -> T) -> (T, bool) {
    let outer = UNWOUND.with(|u| u.replace(false));
    let out = f();
    (out, UNWOUND.with(|u| u.replace(outer)))
}

impl Jumped {
    /// The error, for code that carries a [`crate::Result`]: a jump keeps the
    /// code [`abi::CODE_UNWIND`], which the function R8 called reports as
    /// `R8_UNWIND`.
    pub(crate) fn into_error(self) -> Error {
        match self {
            // R8 continues the jump by the status `R8_UNWIND` and reads no
            // message.
            Jumped::Unwind(_) => Error::new(abi::CODE_UNWIND, ""),
            Jumped::Error(e) => e,
        }
    }
}

/// Calls `f`, which may call R functions that jump, through
/// `R8Api.protect`. A jump skips the rest of `f`, so `f` owns nothing that
/// needs dropping: it borrows, and returns an R object.
pub(crate) fn protect<F: Fn() -> SEXP>(f: &F) -> std::result::Result<SEXP, Jumped> {
    extern "C" fn trampoline<F: Fn() -> SEXP>(data: *mut c_void) -> SEXP {
        let f = unsafe { &*data.cast::<F>() };
        f()
    }
    let a = api().map_err(Jumped::Error)?;
    let Some(p) = a.protect else {
        return Err(Jumped::Error(member_absent("protect")));
    };
    let mut value: abi::Sexp = unsafe { sys::R_NilValue };
    let mut err = blank();
    let status: Status = unsafe {
        p(
            trampoline::<F>,
            std::ptr::from_ref(f).cast_mut().cast(),
            &mut value,
            &mut err,
        )
    };
    match status {
        OK => Ok(value),
        UNWIND => Err(Jumped::Unwind(Error::from_abi(status, &err))),
        _ => Err(Jumped::Error(Error::from_abi(status, &err))),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A refusal of an argument keeps its code and names the argument.
    #[test]
    fn an_argument_refusal_keeps_its_code() {
        let e = argument_error("n", Error::new("na_value", "the integer is NA"));
        assert_eq!(
            (e.code.as_str(), e.message.as_str()),
            ("na_value", "`n`: the integer is NA")
        );
    }

    /// The crate's errors of the catalog carry the code and the headline that
    /// the core words.
    #[test]
    fn the_crates_named_errors_are_worded_by_the_core() {
        let e = string_length_exceeded(2_147_483_648);
        assert_eq!(e.code, "string_length_exceeded");
        assert_eq!(
            e.message,
            "The string holds 2,147,483,648 bytes; an R string holds at most 2,147,483,647 bytes."
        );
        let e = worded(&ApiUnregistered {});
        assert_eq!(e.code, "api_unregistered");
        assert!(e.message.starts_with("R holds no C interface of R8"));
    }

    /// R8's tables of another version or size take the core's codes, and an
    /// absent member of R8's API table is `internal`.
    #[test]
    fn r8s_tables_of_another_interface_take_the_cores_codes() {
        assert_eq!(
            abi_refused(AbiTable::ApiVersion, ABI_VERSION as usize).code,
            "abi_version_differs"
        );
        let e = abi_refused(AbiTable::Api, 8);
        assert_eq!(e.code, "abi_size_differs");
        assert!(
            e.message
                .ends_with("reinstall the package against the installed R8")
        );
        assert_eq!(abi_refused(AbiTable::Reader, 8).code, "abi_size_differs");
        let e = member_absent("pin");
        assert_eq!(e.code, "internal");
        assert_eq!(
            e.message,
            "R8 failed while checking its C interface, `R8Api`: the table of the ABI version 1 has no member `pin`."
        );
    }

    /// The errors of the code that `#[derive(R8)]` generates are worded by
    /// the core: a field's place, an unknown field or variant, and the
    /// fields that R8 passes a codec, an error `internal`.
    #[test]
    fn the_derives_errors_are_worded_by_the_core() {
        let e = field_error("rows", Error::new("pkgr_odd", "3 is odd"));
        assert_eq!(
            (e.code.as_str(), e.message.as_str()),
            ("pkgr_odd", "field `rows`: 3 is odd")
        );
        let e = unknown_field("pkgr::Fold", "cols");
        assert_eq!(
            (e.code.as_str(), e.message.as_str()),
            ("unknown_field", "`cols` is not a field of `pkgr::Fold`.")
        );
        let e = unknown_variant("pkgr::Shape", "Hexagon");
        assert_eq!(
            (e.code.as_str(), e.message.as_str()),
            (
                "unknown_variant",
                "`Hexagon` is not a variant of `pkgr::Shape`."
            )
        );
        let e = fields_passed("pkgr::Shape@Square", 1, 0);
        assert_eq!(
            (e.code.as_str(), e.message.as_str()),
            (
                "internal",
                "R8 failed while checking the fields that it passes the codec of `pkgr::Shape@Square`: the codec takes 1 field, and received 0."
            )
        );
    }
}
