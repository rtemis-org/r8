//! The signals that ask this process to end, while the steps of a run go on.

use std::mem::MaybeUninit;
use std::sync::atomic::{AtomicI32, Ordering};
use std::sync::{Mutex, MutexGuard, PoisonError};

const SIGNALS: [libc::c_int; 2] = [libc::SIGTERM, libc::SIGHUP];

/// The signal that has arrived; 0 where none has.
static ARRIVED: AtomicI32 = AtomicI32::new(0);

/// The number of holds in this process, and the actions that the signals had before the
/// first of them.
static HELD: Mutex<Held> = Mutex::new(Held {
    holds: 0,
    earlier: [None; 2],
});

struct Held {
    holds: usize,
    earlier: [Option<libc::sigaction>; 2],
}

fn held() -> MutexGuard<'static, Held> {
    HELD.lock().unwrap_or_else(PoisonError::into_inner)
}

/// Holds the signals SIGTERM and SIGHUP, which ask this process to end, so that the caller
/// first writes its records.
///
/// [`crate::run()`] holds them while the programs of one step run. A caller that writes after
/// it takes a value of its own before, and drops it after its last write. The last value to be
/// dropped restores the earlier actions, and raises the signal that has arrived, which under
/// its usual action ends the process there. A signal that the process ignores stays ignored.
#[derive(Debug)]
pub struct SignalHold(());

impl Default for SignalHold {
    fn default() -> SignalHold {
        SignalHold::new()
    }
}

impl SignalHold {
    /// Holds the signals until the value is dropped.
    pub fn new() -> SignalHold {
        let mut held = held();
        if held.holds == 0 {
            for (signal, earlier) in SIGNALS.into_iter().zip(&mut held.earlier) {
                *earlier = note(signal);
            }
        }
        held.holds += 1;
        SignalHold(())
    }

    /// Whether a signal has asked this process to end.
    pub fn has_arrived(&self) -> bool {
        has_arrived()
    }
}

/// Whether a signal that a [`SignalHold`] holds has arrived.
pub(crate) fn has_arrived() -> bool {
    ARRIVED.load(Ordering::Relaxed) != 0
}

impl Drop for SignalHold {
    fn drop(&mut self) {
        let mut held = held();
        held.holds -= 1;
        if held.holds > 0 {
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
