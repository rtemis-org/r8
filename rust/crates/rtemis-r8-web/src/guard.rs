//! What ends a statement before its end: a stop that the page asks for, and a fault of r8.
//!
//! The hook of the core's long walks asks whether the page wants a stop, and ends the walk
//! by unwinding. A name is bound to a whole value alone, so that a statement that ends
//! early binds none, and the session goes on.

use std::cell::{Cell, RefCell};
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind, set_hook, take_hook};
use std::sync::Once;

use rtemis_r8::progress;

/// What a stopped walk unwinds with.
struct Stopped;

/// How a run of [`guarded()`] ends.
#[derive(Debug, PartialEq)]
pub enum Ended<T> {
    /// It gave its value.
    Whole(T),
    /// The page stopped it.
    Stopped,
    /// A panic at this place ended it, `calculation.rs:47`.
    Fault(String),
}

thread_local! {
    /// The place of the first panic of the run.
    static PLACE: RefCell<Option<String>> = const { RefCell::new(None) };
    /// Whether a run goes on, during which a panic prints nothing.
    static RUNS: Cell<bool> = const { Cell::new(false) };
}

/// Whether the page asks for a stop, which answers it once. The page clears an earlier
/// question before it asks for a run.
#[cfg(target_os = "emscripten")]
fn stop_asked() -> bool {
    unsafe extern "C" {
        safe fn r8_web_stop_asked() -> i32;
    }
    r8_web_stop_asked() != 0
}

#[cfg(not(target_os = "emscripten"))]
thread_local! {
    /// The page's question, of a test.
    pub static STOP: Cell<bool> = const { Cell::new(false) };
}

#[cfg(test)]
thread_local! {
    /// Whether the next run fails by a fault.
    pub static FAULT: Cell<bool> = const { Cell::new(false) };
}

#[cfg(not(target_os = "emscripten"))]
fn stop_asked() -> bool {
    STOP.take()
}

/// `run -> how it ended`: what `run` gives, a stop, or the place of its panic, which
/// prints nothing itself.
pub fn guarded<T>(run: impl FnOnce() -> T) -> Ended<T> {
    static HOOK: Once = Once::new();
    HOOK.call_once(|| {
        let earlier = take_hook();
        set_hook(Box::new(move |panic| {
            if !RUNS.get() {
                return earlier(panic);
            }
            let place = panic.location().map_or_else(String::new, |l| {
                let file = l.file().rsplit(['/', '\\']).next().unwrap_or_default();
                format!("{file}:{}", l.line())
            });
            PLACE.with_borrow_mut(|first| {
                first.get_or_insert(place);
            });
        }));
    });
    PLACE.take();
    RUNS.set(true);
    let earlier = progress::set_hook(Some(|| {
        if stop_asked() {
            // Unlike a panic, this calls no hook.
            resume_unwind(Box::new(Stopped));
        }
    }));
    let ran = catch_unwind(AssertUnwindSafe(|| {
        #[cfg(test)]
        assert!(!FAULT.take(), "a fault that a test asks for");
        run()
    }));
    progress::set_hook(earlier);
    RUNS.set(false);
    match ran {
        Ok(value) => Ended::Whole(value),
        Err(cause) if cause.is::<Stopped>() => Ended::Stopped,
        Err(_) => Ended::Fault(PLACE.take().unwrap_or_default()),
    }
}
