//! Rust-stored values: the values of a type whose codec (`R8Codec`) a
//! package registered, held as an `ALTLIST` over the codec's state
//! (`src/rust_stored.c`), and the value functions of `R8Api` (`src/view.c`).

use std::ffi::{CStr, c_char, c_void};
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::sync::atomic::{AtomicBool, AtomicPtr, Ordering};

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_ffi::{R_xlen_t, SEXPTYPE, VECTOR_ELT};
use rtemis_r8::abi::{self, Codec, ERROR, Error, OK, Sexp, Status, UNWIND};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::messages::dispatch::compiled_refusal;
use rtemis_r8::diagnostic::messages::r_package::CodecMissing;
use rtemis_r8::diagnostic::messages::services::{
    CodecStateBuildFailed, CodecVariant, FieldCountDiffers, FieldsNotList, FieldsOf,
    HostCallFailed, PointerNull, TypeMismatch, TypeRead, VariantMismatch, ViewLengthExceeded,
};
use rtemis_r8::diagnostic::problems::SiteSuggestion;
use rtemis_r8::diagnostic::relations::Relation;
use rtemis_r8::name::{NameError, QualifiedName};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::problem::r::r_path;
use rtemis_r8::rules::TypeLookup;

use crate::declare::registry;
use crate::rview::xlen;
use crate::value::Admission;

static WRAP: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static STREAMED_FIELDS: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static GIVE: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static STATE: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static PARTS: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static MEMORY: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static PROTECT: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static SYMBOLS: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static TAKE: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
/// Whether the validation of a value that Rust code made panics, read once
/// from `R8_TEST_PANIC_IN_VALIDATION` when R8 loads: the tests' path of a
/// panic after the value owns its state.
static PANIC_IN_VALIDATION: AtomicBool = AtomicBool::new(false);

/// Receives the functions of `rust_stored.c` from `R_init_R8()`.
///
/// # Safety
///
/// `wrap`, `streamed_fields`, `give`, `state`, `parts`, `memory`, `protect`,
/// `symbols`, and `take` are `r8_rust_stored_wrap()`,
/// `r8_rust_stored_streamed_fields()`, `r8_rust_stored_give()`,
/// `r8_rust_stored_state()`, `r8_rust_stored_parts()`,
/// `r8_rust_stored_memory()`, `r8_protect()`, `r8_native_symbols()`, and
/// `r8_rust_stored_take()`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_set_rust_stored_functions(
    wrap: *mut (),
    streamed_fields: *mut (),
    give: *mut (),
    state: *mut (),
    parts: *mut (),
    memory: *mut (),
    protect: *mut (),
    symbols: *mut (),
    take: *mut (),
) {
    WRAP.store(wrap, Ordering::Release);
    STREAMED_FIELDS.store(streamed_fields, Ordering::Release);
    GIVE.store(give, Ordering::Release);
    STATE.store(state, Ordering::Release);
    PARTS.store(parts, Ordering::Release);
    MEMORY.store(memory, Ordering::Release);
    PROTECT.store(protect, Ordering::Release);
    SYMBOLS.store(symbols, Ordering::Release);
    TAKE.store(take, Ordering::Release);
    let panics = std::env::var_os("R8_TEST_PANIC_IN_VALIDATION").is_some();
    PANIC_IN_VALIDATION.store(panics, Ordering::Relaxed);
}

/// Takes the state back from `x`, a value that [`wrap()`] made
/// (`r8_rust_stored_take()`).
fn take(x: SEXP) {
    let f = TAKE.load(Ordering::Acquire);
    assert!(!f.is_null(), "R8 is loaded through R_init_R8()");
    let f: unsafe extern "C" fn(SEXP) = unsafe { std::mem::transmute(f) };
    unsafe { f(x) }
}

/// The parts of a Rust-stored value that `r8size()` adds up: the bytes of
/// its state and the cached fields that are not views of the state.
///
/// @param x An R8 value.
/// @return List: `state` and `fields`, or `NULL` for an R-stored value.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rust_stored_parts(x: Robj) -> Robj {
    let f = PARTS.load(Ordering::Acquire);
    assert!(!f.is_null(), "R8 is loaded through R_init_R8()");
    let f: unsafe extern "C" fn(SEXP) -> SEXP = unsafe { std::mem::transmute(f) };
    unsafe { Robj::from_sexp(f(x.get())) }
}

/// The bytes of the states of Rust-stored values reachable from R, and the
/// level at which R8 requests a collection.
///
/// @return Double: `c(live, threshold)`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rust_stored_memory() -> Robj {
    let f = MEMORY.load(Ordering::Acquire);
    assert!(!f.is_null(), "R8 is loaded through R_init_R8()");
    let f: unsafe extern "C" fn() -> SEXP = unsafe { std::mem::transmute(f) };
    unsafe { Robj::from_sexp(f()) }
}

/// The native symbols of R8's C routines that R calls through `.Call()`
/// (`r8_native_symbols()` in `src/view.c`).
///
/// @return List: The symbols by name, such as `invoke`, which calls an impl
///   function, and `exports`, which fetches a package's exports table.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_native_symbols() -> Robj {
    let f = SYMBOLS.load(Ordering::Acquire);
    assert!(!f.is_null(), "R8 is loaded through R_init_R8()");
    let f: unsafe extern "C" fn() -> SEXP = unsafe { std::mem::transmute(f) };
    unsafe { Robj::from_sexp(f()) }
}

extendr_module! {
    mod rust_stored;
    fn r8_rust_stored_parts;
    fn r8_rust_stored_memory;
    fn r8_format_size;
    fn r8_format_size_with_bytes;
    fn r8_native_symbols;
}

/// A size in bytes in IEC binary units to three significant digits, as the
/// Rust core formats it (`rtemis_r8::text::format_size()`).
///
/// @param bytes Numeric: A size in bytes.
/// @return Character: The size, such as `"7.63 MiB"`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_format_size(bytes: f64) -> String {
    rtemis_r8::text::format_size(bytes.max(0.0) as u64)
}

/// A size in bytes in IEC binary units with the exact bytes from 1 KiB, the
/// print of an `r8_size` object (`rtemis_r8::text::format_size_with_bytes()`).
///
/// @param bytes Numeric: A size in bytes.
/// @return Character: The size, such as `"7.07 KiB (7,240 B)"`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_format_size_with_bytes(bytes: f64) -> String {
    rtemis_r8::text::format_size_with_bytes(bytes.max(0.0) as u64)
}

/// The value of the identity `id` over `state`; the value owns the state.
pub(crate) fn wrap(vt: *const Codec, state: *mut c_void, id: SEXP) -> SEXP {
    wrap_from(vt, state, id, unsafe { extendr_ffi::R_NilValue }, -1)
}

/// `wrap()` for a value derived from the Rust-stored value `from`, whose
/// read fields, except field `skip`, the new value keeps.
pub(crate) fn wrap_from(
    vt: *const Codec,
    state: *mut c_void,
    id: SEXP,
    from: SEXP,
    skip: R_xlen_t,
) -> SEXP {
    let f = WRAP.load(Ordering::Acquire);
    assert!(!f.is_null(), "R8 is loaded through R_init_R8()");
    let f: unsafe extern "C" fn(*const Codec, *mut c_void, SEXP, SEXP, R_xlen_t) -> SEXP =
        unsafe { std::mem::transmute(f) };
    unsafe { f(vt, state, id, from, skip) }
}

/// A state built by the codec from `state` with the field `name` replaced
/// by `value`, validated and in its stored form.
pub(crate) fn with_field(
    vt: *const Codec,
    state: *const c_void,
    name: &str,
    value: SEXP,
) -> Result<*mut c_void, Box<Diagnostic>> {
    let codec = unsafe { &*vt };
    let f = codec
        .with_field
        .ok_or_else(|| call_failed("the codec has no `with_field`".to_string()))?;
    let field = std::ffi::CString::new(name).map_err(|e| call_failed(e.to_string()))?;
    let mut new_state: *mut c_void = std::ptr::null_mut();
    let mut err = blank();
    let status = unsafe {
        f(
            state,
            field.as_ptr(),
            value.cast(),
            &mut new_state,
            &mut err,
        )
    };
    if status != OK || new_state.is_null() {
        return Err(Box::new(err.refusal(&RSyntax)));
    }
    // A replacement keeps the variant of an enum's state.
    if let Some(v) = state_variant(vt, state) {
        check_variant(vt, new_state, &v)?;
    }
    Ok(new_state)
}

/// The state and codec of a Rust-stored value; `None` for any other
/// object.
pub(crate) fn state_of(x: SEXP) -> Option<(*const c_void, *const Codec)> {
    let f = STATE.load(Ordering::Acquire);
    assert!(!f.is_null(), "R8 is loaded through R_init_R8()");
    let f: unsafe extern "C" fn(SEXP, *mut *const Codec) -> *const c_void =
        unsafe { std::mem::transmute(f) };
    let mut vt: *const Codec = std::ptr::null();
    let state = unsafe { f(x, &mut vt) };
    (!state.is_null()).then_some((state, vt))
}

/// The fields of a Rust-stored value that a stream gave and that has no state;
/// `None` for any other object.
fn streamed_fields(x: SEXP) -> Option<SEXP> {
    let f = STREAMED_FIELDS.load(Ordering::Acquire);
    assert!(!f.is_null(), "R8 is loaded through R_init_R8()");
    let f: unsafe extern "C" fn(SEXP) -> SEXP = unsafe { std::mem::transmute(f) };
    let fields = unsafe { f(x) };
    (!fields.is_null()).then_some(fields)
}

/// `(x, type, number, declarations) -> Admission`: whether the codec of the
/// type `q` that a registration after `number` gave admits the value `x`, whose
/// nested values are checked: its fields pass the validator, and the codec
/// builds a state from them. A value that a stream gave without a state takes
/// that state, and any other keeps its form, whose state is dropped. A type
/// without such a codec admits `x` unread. A codec whose type was declared
/// otherwise after its registration refuses it (`codec_stale`). The validator
/// reads the fields of `x`, whose own standing is the caller's to decide, and
/// refuses a value of another declaration in one of them: the declaration of
/// `x` does not cover a value of a type that it does not name.
/// spec: R8/class-system#rust-impls-and-rust-stored-types-rtemis-r8-api
pub(crate) fn check(x: SEXP, q: &QualifiedName, number: u64, lookup: &dyn TypeLookup) -> Admission {
    let vt = match crate::exports::codec_after(&q.to_string(), number) {
        Ok(Some(vt)) => vt,
        Ok(None) => return Admission::Admitted,
        Err(e) => return Admission::Refused(Box::new(Diagnostic::message(&e, &RSyntax))),
    };
    let variant = crate::value::variant(x);
    let draft = crate::rview::RView::Draft(x, variant.as_deref().unwrap_or(""), None);
    let errors = crate::construct::with_cache(|cache| {
        crate::checks::validate_access(draft, q, lookup, cache)
    });
    if !errors.is_empty() {
        return Admission::Invalid;
    }
    let streamed = streamed_fields(x);
    let fields = streamed.unwrap_or_else(|| crate::value::fields(x));
    let state = match variant.as_deref() {
        None => from_fields(vt, fields),
        Some(v) => from_variant(vt, v, fields),
    };
    match state {
        Err(d) => return Admission::Refused(Box::new(codec_refusal(q, &d))),
        Ok(state) if streamed.is_some() => {
            let f = GIVE.load(Ordering::Acquire);
            assert!(!f.is_null(), "R8 is loaded through R_init_R8()");
            let f: unsafe extern "C" fn(SEXP, *const Codec, *mut c_void) =
                unsafe { std::mem::transmute(f) };
            unsafe { f(x, vt, state) };
        }
        Ok(state) => {
            if let Some(d) = unsafe { (*vt).drop } {
                unsafe { d(state) };
            }
        }
    }
    Admission::Admitted
}

/// An empty error report, for a callee to fill.
pub(crate) fn blank() -> Error {
    Error {
        code: [0; 64],
        message: [0; 1024],
    }
}

/// The text of a buffer of an error report.
fn report_text(b: &[c_char]) -> String {
    let bytes: Vec<u8> = b
        .iter()
        .take_while(|&&c| c != 0)
        .map(|&c| c as u8)
        .collect();
    String::from_utf8_lossy(&bytes).into_owned()
}

/// The codec's error as text: its message followed by its code in brackets.
fn error_text(err: &Error) -> String {
    format!("{} [{}]", report_text(&err.message), report_text(&err.code))
}

/// R8's failure to call a package's codec, as stated by `text`: a codec table
/// without the function, or a name with a NUL.
fn call_failed(text: String) -> Box<Diagnostic> {
    Box::new(compiled_refusal("", &text, &RSyntax))
}

/// The functions of `view.c` around compiled code of a package that R8 calls
/// from a Rust frame and around a held jump of R, set by `R_init_R8()`:
/// `r8_in_scope()`, `r8_scope_suspend()`, `r8_scope_close()`,
/// `r8_jump_held()`, `r8_continue_held()`, `r8_package_protect()`, and
/// `r8_with_sites_named()`.
static COMPILED: [std::sync::atomic::AtomicPtr<()>; 7] =
    [const { std::sync::atomic::AtomicPtr::new(std::ptr::null_mut()) }; 7];

/// Receives the functions of [`COMPILED`] from `R_init_R8()`.
///
/// # Safety
///
/// The arguments are those functions.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_set_compiled_functions(
    in_scope: *mut (),
    suspend: *mut (),
    close: *mut (),
    is_held: *mut (),
    resume: *mut (),
    protect: *mut (),
    named: *mut (),
) {
    for (slot, f) in COMPILED
        .iter()
        .zip([in_scope, suspend, close, is_held, resume, protect, named])
    {
        slot.store(f, std::sync::atomic::Ordering::Release);
    }
}

/// The function of `COMPILED` at `k`, or `None` before `R_init_R8()`.
fn compiled_fn(k: usize) -> Option<*mut ()> {
    let f = COMPILED[k].load(std::sync::atomic::Ordering::Acquire);
    (!f.is_null()).then_some(f)
}

/// The value of `f`, run in the scope of a frame that continues a held jump
/// of R once the code it calls has returned (`r8_in_scope()` in `view.c`).
/// The outermost frame of R8 over an evaluation of R opens the scope, and its
/// return and a jump of R that passes it close it, so that no scope outlives
/// its frame; `jumped` runs at such a jump, before it continues, and calls no
/// R. Inside an open scope, `f` runs in it. A panic of `f` continues after
/// the C frames have returned.
/// spec: R8/class-system#c-interface
pub(crate) fn in_scope<T, F: FnOnce() -> T, J: Fn()>(f: F, jumped: J) -> T {
    struct Scoped<G, T, K> {
        f: Option<G>,
        out: Option<std::thread::Result<T>>,
        jumped: K,
    }
    extern "C" fn run<G: FnOnce() -> T, T, K>(p: *mut c_void) -> SEXP {
        let b = unsafe { &mut *p.cast::<Scoped<G, T, K>>() };
        if let Some(f) = b.f.take() {
            b.out = Some(catch_unwind(AssertUnwindSafe(f)));
        }
        unsafe { extendr_ffi::R_NilValue }
    }
    extern "C" fn on_jump<G, T, K: Fn()>(p: *mut c_void) {
        let b = unsafe { &*p.cast::<Scoped<G, T, K>>() };
        let _ = catch_unwind(AssertUnwindSafe(|| (b.jumped)()));
    }
    let Some(g) = compiled_fn(0) else {
        return f();
    };
    let g: unsafe extern "C" fn(
        extern "C" fn(*mut c_void) -> SEXP,
        *mut c_void,
        extern "C" fn(*mut c_void),
    ) -> SEXP = unsafe { std::mem::transmute::<*mut (), _>(g) };
    let mut b = Scoped {
        f: Some(f),
        out: None,
        jumped,
    };
    unsafe {
        g(
            run::<F, T, J>,
            (&raw mut b).cast::<c_void>(),
            on_jump::<F, T, J>,
        )
    };
    match b.out {
        Some(Ok(v)) => v,
        Some(Err(panic)) => std::panic::resume_unwind(panic),
        None => unreachable!("R8's scope returns after running its code"),
    }
}

/// Restores the scope `before`, which `r8_scope_suspend()` returned.
pub(crate) fn scope_close(before: std::os::raw::c_int) {
    if let Some(f) = compiled_fn(2) {
        let f: unsafe extern "C" fn(std::os::raw::c_int) =
            unsafe { std::mem::transmute::<*mut (), _>(f) };
        unsafe { f(before) };
    }
}

/// The value of `f`, an evaluation of R code outside a protection, with the
/// scope suspended, so that an entry of R8 that the code reaches starts
/// outside it and holds no jump whose target the code may leave, and with the
/// messages of the running call set aside (`crate::conversion::aside()`).
pub(crate) fn unscoped<T>(f: impl FnOnce() -> T) -> T {
    crate::conversion::aside(|| without_scope(f))
}

/// The value of `f`, run with the scope suspended ([`unscoped()`]).
fn without_scope<T>(f: impl FnOnce() -> T) -> T {
    let before = compiled_fn(1).map_or(0, |g| {
        let g: unsafe extern "C" fn() -> std::os::raw::c_int =
            unsafe { std::mem::transmute::<*mut (), _>(g) };
        unsafe { g() }
    });
    let out = catch_unwind(AssertUnwindSafe(f));
    scope_close(before);
    out.unwrap_or_else(|p| std::panic::resume_unwind(p))
}

/// The failure of a protection of R8's own code that R jumped out of: the
/// protocol signal `unwind` where the jump is held, which the frame that
/// opened the scope continues, and the record of `host_call_failed` with
/// `text` where the jump was dropped, outside a scope.
pub(crate) fn jumped(text: &str) -> Failed {
    if is_jump_held() {
        (
            abi::CODE_UNWIND,
            "R jumped; R8 continues the jump once the compiled code returns".to_string(),
        )
            .into()
    } else {
        Failed::of(&HostCallFailed {
            message: text.to_string(),
        })
    }
}

/// The refusal of a value whose field R left by a jump as it was read.
pub(crate) fn field_unread() -> Box<Diagnostic> {
    let m = HostCallFailed {
        message: "R raised an error, or a handler of R left the call, while a field was read"
            .to_string(),
    };
    Box::new(Diagnostic::message(&m, &RSyntax))
}

/// The value of `f`, a batch of calls of compiled bodies whose calls are at
/// the place `site` among the calls that run, which `r8_with_sites_named()`
/// of `view.c` runs under one calling handler of R's errors that names the
/// call of an error, in place of a handler in each call's `R8Api.protect`. A
/// panic of `f` continues after the C frames have returned.
pub(crate) fn with_sites_named<T, F: FnOnce() -> T>(site: usize, f: F) -> T {
    struct Batch<G, T> {
        f: Option<G>,
        out: Option<std::thread::Result<T>>,
    }
    extern "C" fn run<G: FnOnce() -> T, T>(p: *mut c_void) -> SEXP {
        let b = unsafe { &mut *p.cast::<Batch<G, T>>() };
        if let Some(f) = b.f.take() {
            b.out = Some(std::panic::catch_unwind(std::panic::AssertUnwindSafe(f)));
        }
        unsafe { extendr_ffi::R_NilValue }
    }
    let (Some(named), Ok(site)) = (compiled_fn(6), std::os::raw::c_int::try_from(site)) else {
        return f();
    };
    let named: unsafe extern "C" fn(
        extern "C" fn(*mut c_void) -> SEXP,
        *mut c_void,
        std::os::raw::c_int,
    ) -> SEXP = unsafe { std::mem::transmute::<*mut (), _>(named) };
    let mut b = Batch {
        f: Some(f),
        out: None,
    };
    unsafe { named(run::<F, T>, (&raw mut b).cast::<c_void>(), site) };
    match b.out {
        Some(Ok(v)) => v,
        Some(Err(panic)) => std::panic::resume_unwind(panic),
        None => unreachable!("R8's handler of a batch returns after running it"),
    }
}

/// Whether a jump of R is held: an `R8Api.protect` in the scope
/// ([`in_scope()`]) caught it, and it stays held until [`resume_jump()`]
/// continues it. While a jump is held, every protection refuses to run.
pub(crate) fn is_jump_held() -> bool {
    compiled_fn(3).is_some_and(|f| {
        let f: unsafe extern "C" fn() -> std::os::raw::c_int =
            unsafe { std::mem::transmute::<*mut (), _>(f) };
        unsafe { f() != 0 }
    })
}

/// Continues the held jump of R, once the Rust frames that called the body
/// have returned; R's jump leaves the frame, so the function returns only
/// where the C function is not registered, with the error of the protection
/// ([`crate::interrupt::walk_ended()`]). Its callers call it where
/// [`is_jump_held()`] holds, and `R_init_R8()` registers the C function before
/// any call of R8.
pub(crate) fn resume_jump() -> extendr_api::Error {
    if let Some(f) = compiled_fn(4) {
        let f: unsafe extern "C" fn() = unsafe { std::mem::transmute::<*mut (), _>(f) };
        unsafe { f() };
    }
    crate::interrupt::walk_ended()
}

/// The outcome of an R call that R8's Rust makes with R's handlers visible
/// ([`eval_holding_jump()`]).
pub(crate) enum Called {
    /// The call's value, unprotected.
    Value(SEXP),
    /// R jumped out of the call; the jump is held.
    Held,
    /// The call did not run.
    Failed(String),
}

/// Evaluates `call` in `env` from a Rust frame as R code evaluates it, with the
/// handlers of R's conditions visible, so that `suppressMessages()` and the
/// caller's handlers see its conditions: inside the `R8Api.protect` of
/// packages, in the scope ([`in_scope()`]). R's jump out of
/// the call, such as that of an exiting handler or an interrupt, is held as a
/// body's is, until the Rust frames have returned; no code calls R after it.
/// The messages of the running call are set aside
/// (`crate::conversion::aside()`).
pub(crate) fn eval_holding_jump(call: SEXP, env: SEXP) -> Called {
    #[allow(improper_ctypes)]
    unsafe extern "C" {
        fn Rf_eval(call: SEXP, env: SEXP) -> SEXP;
    }
    struct Eval {
        call: SEXP,
        env: SEXP,
    }
    extern "C" fn eval_body(p: *mut c_void) -> SEXP {
        let e = unsafe { &*p.cast::<Eval>() };
        unsafe { Rf_eval(e.call, e.env) }
    }
    let Some(f) = compiled_fn(5) else {
        return Called::Failed("R8 is loaded without R_init_R8()".to_string());
    };
    let f: unsafe extern "C" fn(
        extern "C" fn(*mut c_void) -> SEXP,
        *mut c_void,
        *mut SEXP,
        *mut Error,
    ) -> Status = unsafe { std::mem::transmute::<*mut (), _>(f) };
    let mut data = Eval { call, env };
    let mut value: SEXP = unsafe { extendr_ffi::R_NilValue };
    let mut err = blank();
    let status = crate::conversion::aside(|| {
        in_scope(
            || unsafe {
                f(
                    eval_body,
                    std::ptr::from_mut(&mut data).cast(),
                    &mut value,
                    &mut err,
                )
            },
            || {},
        )
    });
    if is_jump_held() {
        return Called::Held;
    }
    if status == OK {
        Called::Value(value)
    } else {
        Called::Failed(error_text(&err))
    }
}

/// A state built by the codec from the fields of `fields`, a list in
/// declaration order whose fields are validated and in their stored forms.
pub(crate) fn from_fields(vt: *const Codec, fields: SEXP) -> Result<*mut c_void, Box<Diagnostic>> {
    let codec = unsafe { &*vt };
    let f = codec
        .from_fields
        .ok_or_else(|| call_failed("the codec has no `from_fields`".to_string()))?;
    let items: Vec<Sexp> = (0..xlen(fields))
        .map(|i| unsafe { VECTOR_ELT(fields, i as R_xlen_t) }.cast())
        .collect();
    let mut state: *mut c_void = std::ptr::null_mut();
    let mut err = blank();
    let status = unsafe { f(items.as_ptr(), items.len(), &mut state, &mut err) };
    if status != OK || state.is_null() {
        return Err(Box::new(err.refusal(&RSyntax)));
    }
    Ok(state)
}

/// `service -> report`: the failure of one of R8's services, which
/// [`report()`] fills into the package's report: a code and its text, for a
/// protocol signal (`abi::PROTOCOL_CODES`) and a code that a reader of the
/// text handles, such as `declaration_changed`; or the record of a refusal,
/// which the report repeats and R8 keeps until the package returns it
/// ([`Error::fill_record()`], [`abi::take_if_matches()`]).
/// spec: R8/class-system#c-interface
pub(crate) enum Failed {
    /// A code and its text.
    Text(std::borrow::Cow<'static, str>, String),
    /// The record of a refusal.
    Record(Box<Diagnostic>),
}

impl From<(&'static str, String)> for Failed {
    fn from((code, text): (&'static str, String)) -> Self {
        Failed::Text(code.into(), text)
    }
}

impl From<(std::borrow::Cow<'static, str>, String)> for Failed {
    fn from((code, text): (std::borrow::Cow<'static, str>, String)) -> Self {
        Failed::Text(code, text)
    }
}

impl From<Diagnostic> for Failed {
    fn from(d: Diagnostic) -> Self {
        Failed::Record(Box::new(d))
    }
}

impl Failed {
    /// The refusal of a service, the record of the message `m`.
    pub(crate) fn of(m: &dyn Message) -> Failed {
        Diagnostic::message(m, &RSyntax).into()
    }

    /// The failure's code.
    pub(crate) fn code(&self) -> &str {
        match self {
            Failed::Text(code, _) => code,
            Failed::Record(d) => &d.code,
        }
    }

    /// The failure as one text, for a caller that raises no record: the
    /// text, or the record's rendering.
    pub(crate) fn text(&self) -> String {
        match self {
            Failed::Text(_, text) => text.clone(),
            Failed::Record(d) => d.render(&RSyntax),
        }
    }

    /// Fills `err`, when it is writable: a record through
    /// [`Error::fill_record()`], which keeps it, and a text through
    /// [`Error::fill()`].
    fn fill(self, err: *mut Error) {
        let Some(e) = (unsafe { err.as_mut() }) else {
            return;
        };
        match self {
            Failed::Text(code, text) => e.fill(&code, &text),
            Failed::Record(d) => e.fill_record(*d, &RSyntax),
        }
    }
}

/// The refusal of the codec of `q`, the codec's record `d`, as
/// `codec_state_build_failed` with the codec's code and message as facts.
fn codec_refusal(q: &QualifiedName, d: &Diagnostic) -> Diagnostic {
    let m = CodecStateBuildFailed {
        type_name: q.to_string(),
        code: d.code.clone(),
        message: d.headline.clone(),
    };
    Diagnostic::message(&m, &RSyntax)
}

/// The refusal of the value of the type `label` whose problems are
/// `errors`, the record of `value_problems`.
pub(crate) fn value_refused(
    errors: &[rtemis_r8::validate::ValueError],
    label: &str,
    lookup: &dyn TypeLookup,
) -> Failed {
    value_refusal(errors, label, lookup).into()
}

/// The record of [`value_refused()`], which hides the content of every value
/// found under `options(r8.show_values = FALSE)`.
pub(crate) fn value_refusal(
    errors: &[rtemis_r8::validate::ValueError],
    label: &str,
    lookup: &dyn TypeLookup,
) -> Diagnostic {
    use rtemis_r8::diagnostic::problems::{Context, NoObjects, Site, record};
    let context = Context {
        hide_values: crate::rview::hides_values(),
        ..Context::of(Site::Value, label)
    };
    record(errors, &context, &NoObjects, lookup, &RSyntax)
}

/// The refusal of a null pointer among `arguments` of the service `service`,
/// the record of `pointer_null`.
fn pointer_null<A: AsRef<str>>(service: &str, arguments: &[A]) -> Failed {
    Failed::of(&PointerNull {
        table: rtemis_r8::diagnostic::messages::services::FunctionTable::Api,
        service: service.to_string(),
        arguments: arguments.iter().map(|a| a.as_ref().to_string()).collect(),
    })
}

/// The text of a NUL-terminated string from C.
fn c_text(p: *const c_char) -> Option<String> {
    (!p.is_null()).then(|| unsafe { CStr::from_ptr(p) }.to_string_lossy().into_owned())
}

/// `(service, first, second, err) -> ()`: fills `err` with the record of
/// `pointer_null` for a service of R8's C code (`view.c`), which received a
/// null pointer for the argument `first`, or for `second`, where it is not
/// NULL.
/// spec: R8/class-system#c-interface
///
/// # Safety
///
/// `service` and `first` are NUL-terminated, `second` NUL-terminated or
/// NULL; `err` is writable or NULL; called on R's main thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_refuse_null(
    service: *const c_char,
    first: *const c_char,
    second: *const c_char,
    err: *mut Error,
) {
    let arguments: Vec<String> = [first, second].into_iter().filter_map(c_text).collect();
    pointer_null(&c_text(service).unwrap_or_default(), &arguments).fill(err);
}

/// `(service, length, limit, err) -> ()`: fills `err` with the record of
/// `view_length_exceeded` for a view service of R8's C code (`view.c`),
/// which received `length` above `limit`, R's `R_XLEN_T_MAX`.
/// spec: R8/class-system#c-interface
///
/// # Safety
///
/// `service` is NUL-terminated; `err` is writable or NULL; called on R's
/// main thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_refuse_view_length(
    service: *const c_char,
    length: usize,
    limit: usize,
    err: *mut Error,
) {
    Failed::of(&ViewLengthExceeded {
        service: c_text(service).unwrap_or_default(),
        length: length as u64,
        limit: limit as u64,
    })
    .fill(err);
}

/// `(message, err) -> ()`: fills `err` with the record of `host_call_failed`
/// for a service of R8's C code (`view.c`), whose call of R failed as
/// `message` states.
/// spec: R8/class-system#c-interface
///
/// # Safety
///
/// `message` is NUL-terminated; `err` is writable or NULL; called on R's
/// main thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_refuse_host_call(message: *const c_char, err: *mut Error) {
    let message = c_text(message).unwrap_or_default();
    Failed::of(&HostCallFailed { message }).fill(err);
}

/// Whether a codec table is an enum's: it sets both enum members.
pub(crate) fn is_enum_codec(vt: *const Codec) -> bool {
    let codec = unsafe { &*vt };
    codec.variant.is_some() && codec.from_variant.is_some()
}

/// A state built by the codec's `from_reader` from the value at `root`,
/// which `reader` lends.
pub(crate) fn from_reader(
    vt: *const Codec,
    reader: &rtemis_r8::abi::Reader,
    root: rtemis_r8::abi::Node,
) -> Result<*mut c_void, Box<Diagnostic>> {
    let f = unsafe { &*vt }
        .from_reader
        .ok_or_else(|| call_failed("the codec has no `from_reader`".to_string()))?;
    let mut state: *mut c_void = std::ptr::null_mut();
    let mut err = blank();
    let status = unsafe { f(reader, root, &mut state, &mut err) };
    if status != OK || state.is_null() {
        return Err(Box::new(err.refusal(&RSyntax)));
    }
    Ok(state)
}

/// The variant of a state of an enum's codec; `None` for a struct's codec.
pub(crate) fn state_variant(vt: *const Codec, state: *const c_void) -> Option<String> {
    if !is_enum_codec(vt) {
        return None;
    }
    let f = unsafe { &*vt }.variant?;
    c_text(unsafe { f(state) })
}

/// A state built by an enum's codec from the fields of `fields`, a list in
/// the declaration order of the variant `variant`, validated and in their
/// stored forms. The state's variant is checked against `variant`.
pub(crate) fn from_variant(
    vt: *const Codec,
    variant: &str,
    fields: SEXP,
) -> Result<*mut c_void, Box<Diagnostic>> {
    if !is_enum_codec(vt) {
        return Err(call_failed(
            "the codec has no `variant` and `from_variant`".to_string(),
        ));
    }
    let f = unsafe { &*vt }
        .from_variant
        .expect("checked by is_enum_codec");
    let name = std::ffi::CString::new(variant).map_err(|e| call_failed(e.to_string()))?;
    let items: Vec<Sexp> = (0..xlen(fields))
        .map(|i| unsafe { VECTOR_ELT(fields, i as R_xlen_t) }.cast())
        .collect();
    let mut state: *mut c_void = std::ptr::null_mut();
    let mut err = blank();
    let status = unsafe {
        f(
            name.as_ptr(),
            items.as_ptr(),
            items.len(),
            &mut state,
            &mut err,
        )
    };
    if status != OK || state.is_null() {
        return Err(Box::new(err.refusal(&RSyntax)));
    }
    check_variant(vt, state, variant)?;
    Ok(state)
}

/// Checks that a new state of an enum's codec has the variant `expected`;
/// on a mismatch, drops the state and returns the record of `codec_variant`
/// in the form `built`. spec: R8/class-system#rust-impls-and-rust-stored-types-rtemis-r8-api
pub(crate) fn check_variant(
    vt: *const Codec,
    state: *mut c_void,
    expected: &str,
) -> Result<(), Box<Diagnostic>> {
    let found = state_variant(vt, state);
    if found.as_deref() == Some(expected) {
        return Ok(());
    }
    if let Some(d) = unsafe { (*vt).drop } {
        unsafe { d(state) };
    }
    let m = CodecVariant {
        form: VariantMismatch::Built,
        type_name: c_text(unsafe { (*vt).type_name }).unwrap_or_default(),
        state: found,
        expected: Some(expected.to_string()),
    };
    Err(Box::new(Diagnostic::message(&m, &RSyntax)))
}

/// `R8Api.new_value`: wraps a state of a registered Rust-stored struct or
/// enum, which the caller's module built, as an R8 value. R8 owns the state
/// once it returns `OK`; an enum value takes the variant that the codec's
/// `variant` names.
///
/// # Safety
///
/// `type_name` is NUL-terminated or NULL; `state` was built by `module`;
/// `value` and `err` are writable or NULL.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_api_new_value(
    type_name: *const c_char,
    module: *const c_void,
    state: *mut c_void,
    value: *mut Sexp,
    err: *mut Error,
) -> Status {
    report(
        err,
        "R8 panicked while wrapping the state",
        AssertUnwindSafe(|| new_value(type_name, module, state, value)),
    )
}

/// Runs an API function: its failure fills `err` ([`Failed::fill()`]), and
/// R8's panic the record of `internal` that `on_panic` states. The failure
/// `unwind` returns `R8_UNWIND`. Only a failure fills `err`, so a call that
/// succeeds keeps no record ([`abi::take_if_matches()`]).
pub(crate) fn report(
    err: *mut Error,
    on_panic: &str,
    f: impl FnOnce() -> Result<(), Failed> + std::panic::UnwindSafe,
) -> Status {
    match catch_unwind(f) {
        Ok(Ok(())) => OK,
        Ok(Err(failed)) => {
            let status = if failed.code() == abi::CODE_UNWIND {
                UNWIND
            } else {
                ERROR
            };
            failed.fill(err);
            status
        }
        Err(_) => {
            let check = rtemis_r8::diagnostic::tables::Check::Service {
                what: on_panic.to_string(),
            };
            let d = rtemis_r8::diagnostic::tables::Internal::record_of(&check, &RSyntax);
            Failed::from(d).fill(err);
            ERROR
        }
    }
}

fn new_value(
    type_name: *const c_char,
    module: *const c_void,
    state: *mut c_void,
    value: *mut Sexp,
) -> Result<(), Failed> {
    if value.is_null() || state.is_null() {
        return Err(pointer_null("new_value", &["state", "value"]));
    }
    let name = c_text(type_name).unwrap_or_default();
    let Some(vt) = crate::exports::codec(&name).map_err(|e| (e.key(), e.text(&RSyntax)))? else {
        let m = CodecMissing {
            qname: name,
            package: None,
        };
        return Err(Failed::of(&m));
    };
    if unsafe { (*vt).module } != module {
        return Err(Failed::from((
            abi::CODE_CODEC_OTHER_MODULE,
            format!(
                "the codec of `{name}` is in the compiled code of another package, which builds its states"
            ),
        )));
    }
    let q = QualifiedName::parse(&name).map_err(NameError::type_fault)?;
    let docs = registry().snapshot();
    let lookup: &dyn TypeLookup = &*docs;
    if lookup.find(&q).is_none() {
        return Err(Relation::unknown_type_fault(&name, &RSyntax).into());
    }
    let variant = state_variant(vt, state);
    let jumped = || jumped("R could not allocate the value");
    let id = catch_jump(|| crate::value::identity(&q, variant.as_deref(), lookup))
        .ok_or_else(jumped)?
        .map_err(|_| {
            Failed::of(&CodecVariant {
                form: VariantMismatch::Undeclared,
                type_name: name.clone(),
                state: variant.clone(),
                expected: None,
            })
        })?;
    // The value takes the state only when the wrapper returns.
    let out = catch_jump(|| wrap(vt, state, id)).ok_or_else(jumped)?;
    // The caller drops the state of a value that fails or panics, so the
    // value gives it back before the panic continues.
    let checked = catch_unwind(AssertUnwindSafe(|| validate(out, &q, lookup)));
    if !matches!(checked, Ok(Ok(()))) {
        take(out);
    }
    checked.unwrap_or_else(|p| resume_unwind(p))?;
    unsafe { *value = out.cast() };
    Ok(())
}

/// `R8Api.protect` (`r8_protect()` in `view.c`).
fn protect(
    f: extern "C" fn(*mut c_void) -> SEXP,
    data: *mut c_void,
    value: &mut SEXP,
    err: &mut Error,
) -> Status {
    let p = PROTECT.load(Ordering::Acquire);
    assert!(!p.is_null(), "R8 is loaded through R_init_R8()");
    let p: unsafe extern "C" fn(
        extern "C" fn(*mut c_void) -> SEXP,
        *mut c_void,
        *mut SEXP,
        *mut Error,
    ) -> Status = unsafe { std::mem::transmute(p) };
    unsafe { p(f, data, value, err) }
}

/// `R8Api.pin`: gives R8 the declarations, a record of `len` bytes at `record`,
/// that `module` was compiled against.
///
/// # Safety
///
/// `record` points to `len` readable bytes; `err` is writable or NULL; called
/// on R's main thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_api_pin(
    module: *const c_void,
    record: *const u8,
    len: usize,
    err: *mut Error,
) -> Status {
    report(
        err,
        "R8 panicked while reading the declarations",
        AssertUnwindSafe(|| {
            if module.is_null() || record.is_null() {
                return Err(pointer_null("pin", &["module", "record"]));
            }
            crate::pins::add(module, unsafe { std::slice::from_raw_parts(record, len) })
        }),
    )
}

/// The outcome of `f`, which may call R functions that jump, run by
/// `R8Api.protect`: `None` when R jumped out of it, which leaks what `f`
/// allocated in Rust. A panic in `f` continues in the caller.
pub(crate) fn catch_jump<T>(f: impl FnMut() -> T) -> Option<T> {
    catch_jump_and_message(f).ok()
}

/// [`catch_jump()`], with the protection's report of the jump that ended
/// `f` (`R8Error::message` of `R8Api.protect`), which names no R condition.
pub(crate) fn catch_jump_and_message<T>(mut f: impl FnMut() -> T) -> Result<T, String> {
    struct Run<'a, T> {
        f: &'a mut dyn FnMut() -> T,
        out: Option<std::thread::Result<T>>,
    }
    extern "C" fn run<T>(p: *mut c_void) -> SEXP {
        let r = unsafe { &mut *p.cast::<Run<T>>() };
        r.out = Some(catch_unwind(AssertUnwindSafe(|| (r.f)())));
        unsafe { extendr_ffi::R_NilValue }
    }
    let mut r = Run {
        f: &mut f,
        out: None,
    };
    let mut value: SEXP = unsafe { extendr_ffi::R_NilValue };
    let mut err = blank();
    let status = protect(
        run::<T>,
        std::ptr::from_mut(&mut r).cast(),
        &mut value,
        &mut err,
    );
    match r.out.filter(|_| status == OK) {
        Some(Ok(v)) => Ok(v),
        Some(Err(p)) => std::panic::resume_unwind(p),
        None => Err(report_text(&err.message)),
    }
}

/// Whether values of the type `q` are validated when Rust code makes them
/// (`rtemis_r8::validate::constrains()`), kept per registry generation.
fn constrains(q: &QualifiedName, lookup: &dyn TypeLookup) -> bool {
    use std::collections::HashMap;
    use std::sync::Mutex;
    static KEPT: Mutex<Option<(u64, HashMap<String, bool>)>> = Mutex::new(None);
    let now = crate::construct::GENERATION.load(Ordering::Relaxed);
    let mut kept = KEPT.lock().unwrap_or_else(|e| e.into_inner());
    if kept.as_ref().is_none_or(|(g, _)| *g != now) {
        *kept = Some((now, HashMap::new()));
    }
    let (_, by_name) = kept.as_mut().expect("set above");
    *by_name
        .entry(q.to_string())
        .or_insert_with(|| rtemis_r8::validate::constrains(q, lookup))
}

/// Validates `x`, a value of the type `q` that Rust code made, when its type
/// constrains it: every problem, as the record of `value_problems`, a field
/// among them whose `Field::to_r()` gives another storage than its
/// `FieldValue::field_type()` declares, such as integers for a double, or an R
/// error raised while a field was read, such as the build of a replaced
/// `type_subtype()` field.
fn validate(x: SEXP, q: &QualifiedName, lookup: &dyn TypeLookup) -> Result<(), Failed> {
    if !constrains(q, lookup) {
        return Ok(());
    }
    let (mut errors, stored) = catch_jump_and_message(|| unsafe {
        extendr_ffi::Rf_protect(x);
        let found = catch_unwind(AssertUnwindSafe(|| {
            assert!(
                !PANIC_IN_VALIDATION.load(Ordering::Relaxed),
                "R8_TEST_PANIC_IN_VALIDATION"
            );
            let checked = crate::construct::with_cache(|cache| {
                let options = rtemis_r8::validate::Options::default();
                crate::checks::check_access(
                    crate::rview::RView::Whole(x),
                    q,
                    lookup,
                    cache,
                    options,
                )
            });
            // A read of a Rust-stored value's field runs the package's code
            // again, so no conversion here would reach the reader.
            let stored: Vec<_> = (checked.changes.iter())
                .filter_map(|c| c.problem())
                .collect();
            (checked.errors, stored)
        }));
        extendr_ffi::Rf_unprotect(1);
        found.unwrap_or_else(|p| resume_unwind(p))
    })
    .map_err(|_| {
        jumped("R raised an error, or a handler of R left the call, while a field was read")
    })?;
    let fault = (!stored.is_empty()).then(|| {
        let fields = stored.iter().map(|e| r_path(&e.segments)).collect();
        let of = q.to_string();
        SiteSuggestion::ReportToAuthor { of, fields }.suggestion(&RSyntax)
    });
    errors.extend(stored);
    if errors.is_empty() {
        return Ok(());
    }
    let mut refusal = value_refusal(&errors, &q.to_string(), lookup);
    refusal.suggestions.extend(fault);
    Err(refusal.into())
}

/// `R8Api.value_of_fields`: builds a value of a registered struct, or of a
/// variant of an enum, from the list of its fields, which is not validated;
/// the codec of a Rust-stored type builds its state.
///
/// # Safety
///
/// `type_name` is NUL-terminated or NULL, as is `variant`, NULL for a struct;
/// `declaration_hash` points at 32 bytes or is NULL; `fields` is a protected list that nothing
/// else refers to; `value` and `err` are writable or NULL; called on R's main
/// thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_api_value_of_fields(
    type_name: *const c_char,
    variant: *const c_char,
    declaration_hash: *const u8,
    fields: Sexp,
    value: *mut Sexp,
    err: *mut Error,
) -> Status {
    report(
        err,
        "R8 panicked while building the value",
        AssertUnwindSafe(|| {
            if value.is_null() || type_name.is_null() || declaration_hash.is_null() {
                return Err(pointer_null(
                    "value_of_fields",
                    &["type_name", "declaration_hash", "value"],
                ));
            }
            let name = c_text(type_name).unwrap_or_default();
            let q = QualifiedName::parse(&name).map_err(NameError::type_fault)?;
            let docs = registry().snapshot();
            if docs.find(&q).is_none() {
                return Err(Relation::unknown_type_fault(&name, &RSyntax).into());
            }
            let hash = rtemis_r8::identity::Digest(unsafe { *declaration_hash.cast() });
            if hash != crate::construct::registry_declaration_hash(&q, &*docs) {
                return Err(Failed::from((
                    "declaration_changed",
                    format!(
                        "the registered declaration of `{q}` differs from the one that the caller was compiled against; reinstall the caller's package"
                    ),
                )));
            }
            let x = value_of_fields(&q, c_text(variant).as_deref(), fields.cast(), &*docs, true)
                .map_err(|r| match r {
                    ValueRefused::R8(failed) => failed,
                    ValueRefused::Codec(d) => codec_refusal(&q, &d).into(),
                })?;
            validate(x, &q, &*docs)?;
            unsafe { *value = x.cast() };
            Ok(())
        }),
    )
}

/// A refusal of [`value_of_fields()`]: R8's failure, or the record of the
/// codec's refusal, which `r8upcast()` raises and R8's service fills as
/// `codec_state_build_failed`.
pub(crate) enum ValueRefused {
    /// R8's failure.
    R8(Failed),
    /// The codec's record.
    Codec(Box<Diagnostic>),
}

impl From<(&'static str, String)> for ValueRefused {
    fn from(code_and_text: (&'static str, String)) -> Self {
        ValueRefused::R8(code_and_text.into())
    }
}

impl From<Failed> for ValueRefused {
    fn from(failed: Failed) -> Self {
        ValueRefused::R8(failed)
    }
}

/// The value of the type `q`, of the variant `variant` for an enum, over
/// `fields`, the list of its fields in declaration order and in their stored
/// forms, which are not validated: a value over the list itself, or, for a
/// type whose codec is registered, a Rust-stored value of the state that the
/// codec builds from them. R allocates under `catch_jump()` with `guard`, for a
/// caller that R must not jump out of, and otherwise in the caller's frame.
pub(crate) fn value_of_fields(
    q: &QualifiedName,
    variant: Option<&str>,
    fields: SEXP,
    lookup: &dyn TypeLookup,
    guard: bool,
) -> Result<SEXP, ValueRefused> {
    let jumped = || jumped("R could not allocate the value");
    let identity = || crate::value::identity(q, variant, lookup);
    let id = if guard {
        catch_jump(identity).ok_or_else(jumped)??
    } else {
        identity()?
    };
    let n = xlen(crate::value::names_of(id));
    let is_list = unsafe { extendr_ffi::TYPEOF(fields) } == SEXPTYPE::VECSXP
        && unsafe { extendr_ffi::ALTREP(fields) } == 0
        && crate::rview::attrib_count(fields) == 0;
    if !is_list {
        return Err(Failed::of(&FieldsNotList {
            type_name: q.to_string(),
            count: n as i64,
        })
        .into());
    }
    if xlen(fields) != n {
        return Err(Failed::of(&FieldCountDiffers {
            fields_of: FieldsOf::List,
            type_name: q.to_string(),
            declared: n as i64,
            given: xlen(fields) as i64,
        })
        .into());
    }
    if !crate::value::fit(fields) {
        return Err(("too_deep", rtemis_r8::access::too_deep().into_message()).into());
    }
    let Some(vt) =
        crate::exports::codec(&q.to_string()).map_err(|e| (e.key(), e.text(&RSyntax)))?
    else {
        return if guard {
            catch_jump(|| crate::value::new(fields, id)).ok_or_else(|| jumped().into())
        } else {
            Ok(crate::value::new(fields, id))
        };
    };
    let state = match variant {
        None => from_fields(vt, fields),
        Some(v) => from_variant(vt, v, fields),
    }
    .map_err(ValueRefused::Codec)?;
    if !guard {
        return Ok(wrap(vt, state, id));
    }
    catch_jump(|| wrap(vt, state, id)).ok_or_else(|| {
        if let Some(d) = unsafe { (*vt).drop } {
            unsafe { d(state) };
        }
        jumped().into()
    })
}

/// Raises the messages of the running service, by R8's `service_inform()`,
/// which reads the verbosity of the function of R that called the package's
/// code, and gives whether R returned; a service without messages calls no R.
fn service_inform() -> bool {
    #[allow(improper_ctypes)]
    unsafe extern "C" {
        fn Rf_eval(call: SEXP, env: SEXP) -> SEXP;
    }
    if crate::conversion::r8_conversion_pending() == 0 {
        return true;
    }
    let call = extendr_api::lang!("service_inform");
    let Ok(ns) = extendr_api::R!("asNamespace('R8')") else {
        return false;
    };
    catch_jump(|| {
        without_scope(|| unsafe {
            Rf_eval(call.get(), ns.get());
        });
    })
    .is_some()
}

/// `R8Api.with_fields`: the value of `value` with the fields of `fields`, a
/// named list, replaced, as `value[names] <- fields` gives it. Its last step
/// raises the message of the changes that the fields' stored forms make, as
/// `value[names] <- fields` does, so that no change waits for another call.
///
/// # Safety
///
/// `value` and `fields` are protected; `new_value` and `err` are writable or
/// NULL; called on R's main thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_api_with_fields(
    value: Sexp,
    fields: Sexp,
    new_value: *mut Sexp,
    err: *mut Error,
) -> Status {
    report(
        err,
        "R8 panicked while replacing the fields",
        AssertUnwindSafe(|| {
            if new_value.is_null() {
                return Err(pointer_null("with_fields", &["new_value"]));
            }
            // A codec calls the service while R8 builds the value of a call,
            // whose own changes the message leaves out.
            crate::conversion::aside(|| {
                let made =
                    catch_jump(|| crate::construct::with_fields(value.cast(), fields.cast()))
                        .transpose()?;
                let out = made
                    .map(|v| unsafe { extendr_api::Robj::from_sexp(v) })
                    .filter(|_| service_inform())
                    .ok_or_else(|| jumped("R raised an error, or a handler of R left the call"))?;
                unsafe { *new_value = out.get().cast() };
                Ok(())
            })
        }),
    )
}

/// `R8Api.value_state`: lends the state of a value of the type `type_name` to
/// the caller's module.
///
/// # Safety
///
/// `type_name` is NUL-terminated or NULL; `state` and `err` are writable or
/// NULL; called on R's main thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_api_value_state(
    value: Sexp,
    type_name: *const c_char,
    module: *const c_void,
    state: *mut *const c_void,
    err: *mut Error,
) -> Status {
    report(
        err,
        "R8 panicked while reading the state",
        AssertUnwindSafe(|| lend(value, type_name, module, state, false)),
    )
}

/// `R8Api.upcast_state`: lends the state of a value of the type `type_name`,
/// or, for a value of a struct that extends it, the state that its state
/// embeds.
///
/// # Safety
///
/// As for [`r8_api_value_state`].
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_api_upcast_state(
    value: Sexp,
    type_name: *const c_char,
    module: *const c_void,
    state: *mut *const c_void,
    err: *mut Error,
) -> Status {
    report(
        err,
        "R8 panicked while reading the state",
        AssertUnwindSafe(|| lend(value, type_name, module, state, true)),
    )
}

/// Lends the state of `value`, a value of the type `type_name` or, with
/// `upcast`, of a struct that extends it, to `module`: the codec of the
/// value has the same module and, for another type, embeds the state of
/// `type_name`. `state_not_lent` reports any other value of the type, or of a
/// registered subtype with `upcast`, whose fields the module may read, and
/// `pins::check()`'s codes one whose fields it may not; the record of
/// `type_mismatch` any other object. A value that no codec has checked, such as
/// one read from a stream, is checked first, which builds its state
/// (`crate::value::admit()`); a value that a codec refuses is that refusal.
fn lend(
    value: Sexp,
    type_name: *const c_char,
    module: *const c_void,
    state: *mut *const c_void,
    upcast: bool,
) -> Result<(), Failed> {
    let service = if upcast {
        "upcast_state"
    } else {
        "value_state"
    };
    if state.is_null() || type_name.is_null() {
        return Err(pointer_null(service, &["type_name", "state"]));
    }
    let x: SEXP = value.cast();
    // One read of the identity settles a current value; any other object is
    // checked, or refused.
    if !crate::value::is_current(x) {
        if let Some(o) = crate::value::other(x) {
            return Err(Failed::from((
                "declaration_changed",
                format!("the value was {}", o.message(&RSyntax)),
            )));
        }
        if let Some(d) = crate::value::refusal(x) {
            // A held jump is the protocol signal `unwind`, not the record.
            return Err(if is_jump_held() {
                jumped(&d.headline)
            } else {
                Failed::Record(d)
            });
        }
    }
    let name = unsafe { CStr::from_ptr(type_name) };
    if let Some((s, vt)) = state_of(x) {
        let codec = unsafe { &*vt };
        if codec.module == module && !module.is_null() {
            let lent = if unsafe { CStr::from_ptr(codec.type_name) } == name {
                s
            } else {
                match codec.upcast {
                    Some(f) if upcast => unsafe { f(s, type_name) },
                    _ => std::ptr::null(),
                }
            };
            if !lent.is_null() {
                unsafe { *state = lent };
                return Ok(());
            }
        }
    }
    let name = name.to_string_lossy();
    let held = crate::value::type_name(x).unwrap_or_default();
    let is_one = held == name
        || (upcast
            && match (QualifiedName::parse(&held), QualifiedName::parse(&name)) {
                (Ok(h), Ok(n)) => {
                    let docs = registry().snapshot();
                    let lookup: &dyn TypeLookup = &*docs;
                    lookup.is_subtype(&h, &n) && !lookup.is_stale(&h)
                }
                _ => false,
            });
    if !is_one {
        return Err(Failed::of(&TypeMismatch {
            reads: TypeRead::State,
            service: Some(service.to_string()),
            type_name: Some(name.into_owned()),
            held: (!held.is_empty()).then(|| held.into_owned()),
            length: None,
        }));
    }
    let refused = match crate::pins::check(module, &name) {
        Ok(()) => (
            abi::CODE_STATE_NOT_LENT,
            format!("the state of the `{held}` is not this module's to read"),
        ),
        Err(refused) => refused,
    };
    Err(refused.into())
}
