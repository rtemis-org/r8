//! Ctrl-C while a statement runs.
//!
//! The signal sets a flag, and the hook of the core's long walks reads it on the
//! thread that runs the statement and ends the walk by unwinding. A name is
//! bound to a whole value alone, so an interrupted statement binds none.

use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, LazyLock};

use rtemis_r8::progress::set_hook;

/// What an interrupted walk unwinds with.
struct Interrupted;

/// Whether Ctrl-C was pressed since the statement began.
static PRESSED: LazyLock<Arc<AtomicBool>> = LazyLock::new(Default::default);

/// Lets Ctrl-C end a statement in place of the program. Where the system takes
/// no handler, Ctrl-C ends the program.
pub fn listen() {
    let _ = signal_hook::flag::register(signal_hook::consts::SIGINT, Arc::clone(&PRESSED));
}

/// `run -> result`: what `run` gives, or `None` where Ctrl-C ended it. A panic of
/// another cause goes on.
pub fn interruptible<T>(run: impl FnOnce() -> T) -> Option<T> {
    PRESSED.store(false, Ordering::Relaxed);
    let earlier = set_hook(Some(|| {
        if PRESSED.swap(false, Ordering::Relaxed) {
            // Unlike a panic, this prints no message.
            resume_unwind(Box::new(Interrupted));
        }
    }));
    let ran = catch_unwind(AssertUnwindSafe(run));
    set_hook(earlier);
    match ran {
        Ok(value) => Some(value),
        Err(cause) if cause.is::<Interrupted>() => None,
        Err(cause) => resume_unwind(cause),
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
                    PRESSED.store(true, Ordering::Relaxed);
                    run()
                };
                assert_eq!(interruptible(pressed), None, "{name}, {threads} threads");
                assert_eq!(interruptible(run), Some(true), "{name}, {threads} threads");
            }
        }
    }

    #[test]
    fn a_panic_of_another_cause_goes_on() {
        let ran = catch_unwind(|| interruptible(|| resume_unwind(Box::new(1))));
        assert!(ran.is_err_and(|cause: Box<dyn std::any::Any + Send>| cause.is::<i32>()));
    }
}
