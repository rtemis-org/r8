//! What ends a statement before its end: Ctrl-C, another signal, and a fault of r8.
//!
//! A signal sets a flag, and the hook of the core's long walks reads it on the
//! thread that runs the statement and ends the walk by unwinding. A name is
//! bound to a whole value alone, so a statement that ends early binds none.

#[cfg(unix)]
use std::fs::File;
#[cfg(unix)]
use std::io::{IsTerminal, Write};
#[cfg(unix)]
use std::os::fd::AsFd;
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind, set_hook, take_hook};
#[cfg(unix)]
use std::sync::atomic::{AtomicBool, Ordering::SeqCst};
use std::sync::atomic::{AtomicUsize, Ordering::Relaxed};
use std::sync::{Arc, LazyLock, Mutex, Once, PoisonError};
#[cfg(unix)]
use std::time::Duration;

use rtemis_r8::progress;

/// What an interrupted walk unwinds with, the signal.
struct Interrupted(usize);

/// How a run of [`guarded()`] ends.
#[derive(Debug, PartialEq)]
pub enum Ended<T> {
    /// It gave its value.
    Whole(T),
    /// This signal ended it.
    Signal(usize),
    /// A panic at this place ended it, `calculation.rs:47`.
    Fault(String),
}

/// The signal that came since the run began, 0 for none.
static SIGNAL: LazyLock<Arc<AtomicUsize>> = LazyLock::new(Default::default);

/// The signal that [`is_asked()`] took since the run began, 0 for none.
static TAKEN: AtomicUsize = AtomicUsize::new(0);

/// The number of runs under a guard, during which a panic prints nothing.
static GUARDED: AtomicUsize = AtomicUsize::new(0);

/// The place of the first panic since the guard began.
static PLACE: Mutex<Option<String>> = Mutex::new(None);

/// Lets each of `signals` end a statement in place of the program. Where the
/// system takes no handler, the signal ends the program.
pub fn listen(signals: &[i32]) {
    for &signal in signals {
        let _ = signal_hook::flag::register_usize(signal, Arc::clone(&SIGNAL), signal as usize);
    }
}

/// Ends the statement that runs, as Ctrl-C does.
#[cfg(feature = "kernel")]
pub fn stop() {
    SIGNAL.store(signal_hook::consts::SIGINT as usize, Relaxed);
}

/// Whether a signal came since the last call, for a wait that ends its programs by itself
/// where a walk would end by unwinding.
pub fn is_asked() -> bool {
    let signal = SIGNAL.swap(0, Relaxed);
    if signal != 0 {
        TAKEN.store(signal, Relaxed);
    }
    signal != 0
}

/// `run -> how it ended`: [`guarded()`] of a run of programs, which a signal ended where it
/// failed after [`is_asked()`] took the signal.
pub fn by_signal(run: impl FnOnce() -> bool) -> Ended<bool> {
    #[cfg(test)]
    let _one = alone();
    match (guarded_alone(run), TAKEN.load(Relaxed)) {
        (Ended::Whole(false), signal @ 1..) => Ended::Signal(signal),
        (ended, _) => ended,
    }
}

/// Whether the terminal has closed, by the signal SIGHUP.
#[cfg(unix)]
static CLOSED: LazyLock<Arc<AtomicBool>> = LazyLock::new(Default::default);

/// Whether SIGHUP ends the program at once: it does but where a statement runs, whose
/// walk it ends first, so that the statement removes its unfinished file.
#[cfg(unix)]
static ENDS: LazyLock<Arc<AtomicBool>> = LazyLock::new(|| Arc::new(AtomicBool::new(true)));

/// Lets the end of the terminal end the prompt, with the status 129 of a program that
/// SIGHUP ends. The handler also stands where the program that started r8 ignores the
/// signal, as `nohup` does: the editor would read the end of a closed terminal's input
/// without end, on a whole core.
#[cfg(unix)]
pub fn end_with_terminal() {
    use signal_hook::{consts::SIGHUP, flag};
    let _ = flag::register(SIGHUP, Arc::clone(&CLOSED));
    let _ = flag::register_usize(SIGHUP, Arc::clone(&SIGNAL), SIGHUP as usize);
    let _ = flag::register_conditional_shutdown(SIGHUP, 129, Arc::clone(&ENDS));
    if let Ok(terminal) = std::io::stdout().as_fd().try_clone_to_owned()
        && terminal.is_terminal()
    {
        std::thread::spawn(move || watch(&terminal.into()));
    }
}

/// Asks each second whether `terminal` still answers, and does what SIGHUP does once it
/// has closed. The signal reaches no program that started with it blocked, and a program
/// that waits for a closed terminal, for its size or for the place of its cursor, waits
/// without end.
#[cfg(unix)]
fn watch(terminal: &File) {
    loop {
        if has_closed(terminal) {
            CLOSED.store(true, SeqCst);
            SIGNAL.store(signal_hook::consts::SIGHUP as usize, SeqCst);
            if ENDS.load(SeqCst) {
                signal_hook::low_level::exit(129);
            }
        }
        std::thread::sleep(Duration::from_secs(1));
    }
}

/// `terminal -> whether it has closed`: Linux then calls it no terminal. macOS still
/// does, and refuses a write, also one of no bytes, with the error EIO.
#[cfg(unix)]
fn has_closed(mut terminal: &File) -> bool {
    const EIO: i32 = 5;
    !terminal.is_terminal()
        || cfg!(target_os = "macos")
            && matches!(terminal.write(&[]), Err(e) if e.raw_os_error() == Some(EIO))
}

/// `run -> value`: runs a statement of the prompt, and ends the program after it where the
/// terminal has closed.
pub fn within_terminal<T>(run: impl FnOnce() -> T) -> T {
    #[cfg(unix)]
    ENDS.store(false, SeqCst);
    let value = run();
    #[cfg(unix)]
    {
        ENDS.store(true, SeqCst);
        if CLOSED.load(SeqCst) {
            std::process::exit(129);
        }
    }
    value
}

/// `read -> value`: waits for a line of the user in a run of [`within_terminal()`]. The end of
/// the terminal ends the program meanwhile, as no statement runs.
pub fn while_waiting<T>(read: impl FnOnce() -> T) -> T {
    #[cfg(unix)]
    let earlier = ENDS.swap(true, SeqCst);
    let value = read();
    #[cfg(unix)]
    ENDS.store(earlier, SeqCst);
    value
}

/// `run -> how it ended`: what `run` gives, the signal that ended it, or the
/// place of its panic, which prints nothing itself, on whichever thread it is.
pub fn guarded<T>(run: impl FnOnce() -> T) -> Ended<T> {
    #[cfg(test)]
    let _one = alone();
    guarded_alone(run)
}

/// Waits for the guarded run of another test: the tests of one program run at the same
/// time, and a program runs one part.
#[cfg(test)]
fn alone() -> std::sync::MutexGuard<'static, ()> {
    static ONE: Mutex<()> = Mutex::new(());
    ONE.lock().unwrap_or_else(PoisonError::into_inner)
}

/// [`guarded()`], where no other run is under a guard.
fn guarded_alone<T>(run: impl FnOnce() -> T) -> Ended<T> {
    static HOOK: Once = Once::new();
    HOOK.call_once(|| {
        let earlier = take_hook();
        set_hook(Box::new(move |panic| {
            if GUARDED.load(Relaxed) == 0 {
                return earlier(panic);
            }
            let place = panic.location().map_or_else(String::new, |l| {
                let file = l.file().rsplit(['/', '\\']).next().unwrap_or_default();
                format!("{file}:{}", l.line())
            });
            let mut first = PLACE.lock().unwrap_or_else(PoisonError::into_inner);
            first.get_or_insert(place);
        }));
    });
    let place = || PLACE.lock().unwrap_or_else(PoisonError::into_inner).take();
    place();
    SIGNAL.store(0, Relaxed);
    TAKEN.store(0, Relaxed);
    GUARDED.fetch_add(1, Relaxed);
    let walks = progress::set_hook(Some(|| {
        let signal = SIGNAL.swap(0, Relaxed);
        if signal != 0 {
            // Unlike a panic, this calls no hook.
            resume_unwind(Box::new(Interrupted(signal)));
        }
    }));
    let ran = catch_unwind(AssertUnwindSafe(run));
    progress::set_hook(walks);
    GUARDED.fetch_sub(1, Relaxed);
    match ran {
        Ok(value) => Ended::Whole(value),
        Err(cause) => match cause.downcast_ref() {
            Some(Interrupted(signal)) => Ended::Signal(*signal),
            None => Ended::Fault(place().unwrap_or_default()),
        },
    }
}

/// `run -> value`: what `run` gives, or `other` where it panics, for a part of
/// the editor, such as a completion, which prints no message.
pub fn or_else<T>(other: T, run: impl FnOnce() -> T) -> T {
    match guarded(run) {
        Ended::Whole(value) => value,
        _ => other,
    }
}

#[cfg(test)]
mod tests {
    use std::sync::Arc;

    use rtemis_r8::ir::{Logic, Operator, build::call};
    use rtemis_r8::metadata::TableMetadata;
    use rtemis_r8::table::owned::{ArcSlice, Assignment, OwnedColumn, Settings, Table, Values};
    use rtemis_r8::table::reshape::pivot::Aggregate;

    use super::*;

    /// An operation on one thread and on several ends at the first point of its
    /// walk after Ctrl-C, and the next one runs.
    #[test]
    fn an_interrupt_ends_an_operation_on_any_number_of_threads() {
        let n: i32 = 1 << 21;
        let x: Vec<f64> = (0..n).map(|i| f64::from(i % 1009 * 7919 % 1013)).collect();
        let names = Arc::new(["x"].into_iter().collect());
        let columns = vec![OwnedColumn::Double(ArcSlice::from(x))];
        let table = Table::new(
            n as usize,
            names,
            columns,
            Arc::new(TableMetadata::empty(1)),
        );
        let table = &table.expect("a table");
        let x = || Logic::Path(rtemis_r8::ir::FieldPath::new(&["x"]).expect("a name"));
        let high = &call(Operator::Gt, vec![x(), Logic::Integer(5)]);
        let double = &call(Operator::Add, vec![x(), x()]);
        let mean = &call(Operator::Mean, vec![x()]);
        for threads in [1, 4] {
            let mut settings = Settings::default();
            settings.threads = threads;
            let settings = &settings;
            let runs: [(&str, &dyn Fn() -> bool); 4] = [
                ("sort", &|| table.sort(&["x"], &[], settings).is_ok()),
                ("filter", &|| table.filter(high, settings).is_ok()),
                ("set", &|| {
                    let y = Assignment {
                        column: "y",
                        values: Values::Expr(double),
                        ty: None,
                    };
                    table.assign(&[y], &[], settings).is_ok()
                }),
                ("summarize", &|| {
                    let m = Aggregate {
                        name: "m",
                        expr: mean,
                        ty: None,
                    };
                    table.summarize(&[m], &["x"], settings).is_ok()
                }),
            ];
            for (name, run) in runs {
                let pressed = || {
                    SIGNAL.store(2, Relaxed);
                    run()
                };
                assert_eq!(
                    guarded(pressed),
                    Ended::Signal(2),
                    "{name}, {threads} threads"
                );
                assert_eq!(
                    guarded(run),
                    Ended::Whole(true),
                    "{name}, {threads} threads"
                );
            }
        }
    }

    /// A script that the signal of a wait ended has its status.
    #[test]
    fn a_signal_that_a_wait_takes_ends_a_failed_run() {
        let waits = |is_whole| {
            by_signal(move || {
                SIGNAL.store(15, Relaxed);
                assert!(is_asked() && !is_asked());
                is_whole
            })
        };
        assert_eq!(waits(false), Ended::Signal(15));
        assert_eq!(waits(true), Ended::Whole(true));
        assert_eq!(by_signal(|| false), Ended::Whole(false));
    }

    /// A panic gives its place, also one on a thread that the run waits for, and
    /// the next run goes on.
    #[test]
    fn a_panic_gives_its_place() {
        let of = |line: u32| Ended::Fault::<()>(format!("interrupt.rs:{line}"));
        let line = line!() + 1;
        assert_eq!(guarded(|| panic!("a fault")), of(line));
        let line = line!() + 2;
        let on_a_thread = || {
            let ran = std::thread::spawn(|| panic!("a fault")).join();
            resume_unwind(ran.expect_err("a panic"));
        };
        assert_eq!(guarded(on_a_thread), of(line));
        assert_eq!(guarded(|| 1), Ended::Whole(1));
        assert_eq!(or_else(0, || panic!("a fault")), 0);
    }
}
