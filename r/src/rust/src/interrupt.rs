//! The user's interrupt and R's time limits during a long walk of a value.
//!
//! R raises both by a jump. [`interruptible`] runs a walk with the hook of
//! `rtemis_r8::progress`, which asks R in a C frame that holds the jump under
//! the scope of the walk's frame (`r8_check_interrupt()` in `view.c`) and ends
//! the walk by unwinding, so that no jump crosses a Rust frame; the frame then
//! continues the jump, and the caller receives R's own interrupt or error. In
//! a build whose panics abort, such as the build for WebAssembly, no hook is
//! installed: a long walk runs to its end, and R's check after it receives the
//! interrupt or the time limit's error.

use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::sync::atomic::{AtomicPtr, Ordering};

use extendr_api::{Error, Result, SEXP};
use extendr_ffi::{SEXPTYPE, VECTOR_ELT};

use crate::rview::{sexptype, xlen};

static CHECK: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());

/// Receives `r8_check_interrupt()` from `R_init_R8()`.
///
/// # Safety
///
/// The argument is this function.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_set_interrupt_functions(check: *mut ()) {
    CHECK.store(check, Ordering::Release);
}

/// The payload of the unwinding that a held jump of R starts: the user's
/// interrupt, or the error of a time limit of R.
struct Ended;

fn hook() {
    let f = CHECK.load(Ordering::Acquire);
    if f.is_null() {
        return;
    }
    let f: unsafe extern "C" fn() -> i32 = unsafe { std::mem::transmute(f) };
    if unsafe { f() } != 0 {
        resume_unwind(Box::new(Ended));
    }
}

/// Ends a long read of a vector's elements when the user or a time limit does.
pub(crate) fn tick_block() {
    rtemis_r8::progress::tick_block();
}

/// The elements of a vector above which a walk of it asks for an interrupt.
const LONG: usize = 1 << 16;

/// Whether a walk of `x`, a value, the list of its fields, or a field, may take
/// long: it holds a long vector, or a list, whose content is not looked at.
pub(crate) fn long(x: SEXP) -> bool {
    if sexptype(x) != SEXPTYPE::VECSXP {
        return xlen(x) > LONG;
    }
    let fields = crate::value::fields(x);
    if xlen(fields) > LONG || (fields == x && unsafe { extendr_ffi::ALTREP(x) } != 0) {
        return true;
    }
    (0..xlen(fields)).any(|i| {
        let f = unsafe { VECTOR_ELT(fields, i as isize) };
        sexptype(f) == SEXPTYPE::VECSXP || xlen(f) > LONG
    })
}

/// The outcome of `f`, a walk of `x`, which the user's interrupt and R's time
/// limits end when it may take long. A jump of R out of the walk, such as that of
/// another package's vector, is held, and continues from here once the walk has
/// returned (`interruptible_if()`).
pub(crate) fn interruptible<T>(x: SEXP, f: impl FnOnce() -> Result<T>) -> Result<T> {
    interruptible_if(long(x), f)
}

/// The state that a call of R8 sets for its length, which a jump of R out of
/// [`interruptible_if()`] would leave set: the mode of the call's messages and
/// its permissions, and the holds that collect messages (`crate::conversion`),
/// its threads (`crate::table`), and its open maps (`crate::progress`).
/// Each body enters it inside `interruptible_if()`, which takes the state at
/// its entry and restores it before a held jump continues across the Rust
/// frames, whose values are not dropped, and as a jump that no protection
/// catches passes the outermost frame.
struct CallState {
    conversion: std::os::raw::c_int,
    holds: usize,
    threads: usize,
    maps: crate::progress::Maps,
}

impl CallState {
    fn now() -> CallState {
        CallState {
            conversion: crate::conversion::conversion_state(),
            holds: crate::conversion::holds(),
            threads: crate::table::call_threads_now(),
            maps: crate::progress::Maps::now(),
        }
    }

    fn restore(&self) {
        crate::conversion::r8_conversion_leave(self.conversion);
        crate::conversion::cut(self.holds);
        crate::table::set_call_threads(self.threads);
        self.maps.cut();
    }
}

/// [`interruptible`] of a walk that may take long when `long` holds. Both
/// branches run in the scope of a held jump of R (`crate::rust_stored::in_scope()`):
/// a jump that a protection inside the walk catches is held while the walk
/// returns, and continues here, where no frame of the walk remains, after the
/// call's state is restored. A jump of R that no protection catches, such as
/// that of an allocation that fails, passes the frame and restores the call's
/// state as it passes. The long walk runs inside R8's protection, which holds
/// a jump out of the walk itself, and with the hook of the user's interrupt;
/// a walk that the held jump ends returns [`walk_ended()`].
/// spec: R8/class-system#c-interface
pub(crate) fn interruptible_if<T>(long: bool, f: impl FnOnce() -> Result<T>) -> Result<T> {
    let state = CallState::now();
    if !long {
        let out =
            crate::rust_stored::in_scope(|| catch_unwind(AssertUnwindSafe(f)), || state.restore());
        if crate::rust_stored::is_jump_held() {
            drop(out);
            state.restore();
            return Err(crate::rust_stored::resume_jump());
        }
        return out.unwrap_or_else(|p| resume_unwind(p));
    }
    // No hook where panics abort, since its unwinding would abort the process.
    let before = rtemis_r8::progress::set_hook(cfg!(panic = "unwind").then_some(hook as fn()));
    let mut f = Some(f);
    let out = crate::rust_stored::in_scope(
        || {
            catch_unwind(AssertUnwindSafe(|| {
                crate::rust_stored::catch_jump(|| f.take().map(|f| f()))
            }))
        },
        || {
            rtemis_r8::progress::set_hook(before);
            state.restore();
        },
    );
    rtemis_r8::progress::set_hook(before);
    if crate::rust_stored::is_jump_held() {
        drop(out);
        state.restore();
        return Err(crate::rust_stored::resume_jump());
    }
    match out {
        Ok(Some(Some(v))) => v,
        Err(p) if !p.is::<Ended>() => resume_unwind(p),
        // The protection ran nothing, or a jump ended the walk and is not held.
        _ => Err(protection_failed()),
    }
}

/// The error that ends a walk of [`interruptible_if()`] that R left by a
/// jump, which a protection inside the walk holds (`crate::value::looking()`):
/// each frame returns it unchanged, and the frame of `interruptible_if()`
/// drops it and continues the held jump. Where no jump is held, the caller
/// receives it, the record of `Check::JumpProtection`.
pub(crate) fn walk_ended() -> Error {
    protection_failed()
}

/// The error of the protection of a long walk that ran nothing, or of a jump
/// that ended the walk and is not held: the core's record of
/// `Check::JumpProtection`, whose text R raises as its error.
fn protection_failed() -> Error {
    use rtemis_r8::diagnostic::tables::{Check, Internal};
    Error::Other(Internal::text_of(
        &Check::JumpProtection,
        &rtemis_r8::problem::RSyntax,
    ))
}
