//! The signals that ask this process to end, while programs of a step run.

use std::mem::MaybeUninit;
use std::sync::atomic::{AtomicI32, Ordering};
use std::sync::{Mutex, MutexGuard, PoisonError};

const SIGNALS: [libc::c_int; 2] = [libc::SIGTERM, libc::SIGHUP];

/// The signal that has arrived; 0 where none has.
static ARRIVED: AtomicI32 = AtomicI32::new(0);

/// The steps that run in this process, and the actions that the signals had before the
/// first of them.
static HELD: Mutex<Held> = Mutex::new(Held {
    steps: 0,
    earlier: [None; 2],
});

struct Held {
    steps: usize,
    earlier: [Option<libc::sigaction>; 2],
}

fn held() -> MutexGuard<'static, Held> {
    HELD.lock().unwrap_or_else(PoisonError::into_inner)
}

/// Holds the signals for one step. The last value to be dropped restores the earlier
/// actions, and raises the signal that has arrived.
pub(crate) struct Hold;

impl Hold {
    pub(crate) fn new() -> Hold {
        let mut held = held();
        if held.steps == 0 {
            for (signal, earlier) in SIGNALS.into_iter().zip(&mut held.earlier) {
                *earlier = note(signal);
            }
        }
        held.steps += 1;
        Hold
    }

    /// Whether a signal has asked this process to end.
    pub(crate) fn has_arrived(&self) -> bool {
        ARRIVED.load(Ordering::Relaxed) != 0
    }
}

impl Drop for Hold {
    fn drop(&mut self) {
        let mut held = held();
        held.steps -= 1;
        if held.steps > 0 {
            return;
        }
        for (signal, earlier) in SIGNALS.into_iter().zip(&mut held.earlier) {
            if let Some(action) = earlier.take() {
                // SAFETY: `action` is what `sigaction` gave for this signal.
                unsafe { libc::sigaction(signal, &action, std::ptr::null_mut()) };
            }
        }
        let arrived = ARRIVED.swap(0, Ordering::Relaxed);
        drop(held);
        if arrived != 0 {
            // SAFETY: `raise` takes a number alone.
            unsafe { libc::raise(arrived) };
        }
    }
}

/// Lets `signal` be noted alone, and gives its earlier action; `None` where the process
/// ignores the signal, as under `nohup`, or the system refuses.
fn note(signal: libc::c_int) -> Option<libc::sigaction> {
    let mut earlier = MaybeUninit::<libc::sigaction>::zeroed();
    // SAFETY: zeros are a value of `sigaction`, whose mask `sigemptyset` sets, and the
    // system writes the earlier action into `earlier`. The handler stores one atomic
    // number, which is safe in a signal's handler.
    unsafe {
        if libc::sigaction(signal, std::ptr::null(), earlier.as_mut_ptr()) != 0 {
            return None;
        }
        let earlier = earlier.assume_init();
        if earlier.sa_sigaction == libc::SIG_IGN {
            return None;
        }
        let mut action = MaybeUninit::<libc::sigaction>::zeroed().assume_init();
        action.sa_sigaction = arrive as extern "C" fn(libc::c_int) as libc::sighandler_t;
        action.sa_flags = libc::SA_RESTART;
        libc::sigemptyset(&mut action.sa_mask);
        (libc::sigaction(signal, &action, std::ptr::null_mut()) == 0).then_some(earlier)
    }
}

extern "C" fn arrive(signal: libc::c_int) {
    ARRIVED.store(signal, Ordering::Relaxed);
}
