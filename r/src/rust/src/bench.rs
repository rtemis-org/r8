//! The probes of `r8bench()`, over `rtemis_r8::resources`: the CPU time and
//! the memory of R's process, a thread that samples its memory, the cores
//! that it may use, and the line that the core words for a benchmark; and the
//! collector of the plans of the calls that a benchmark runs.
//!
//! The collector holds a flag, [`r8_collecting`], a stack of the calls open,
//! and the plans of the calls that ended. R8's C code reads the flag at the
//! check of a call of a typed function (the routine `check`) and at the check
//! of its result (`value`), and the binding of a table function at its call;
//! a call that no benchmark watches pays these reads alone. While the flag
//! holds, the check of a call of a table function that records its plan,
//! `R8::join`, `R8::unpivot`, `R8::pivot`, `R8::set`, or `R8::summarize`, opens
//! its record, which holds the call's frame, its call, and its start; the
//! binding runs the core traced and records the plan with the times of `check`,
//! the core's stages, and `gather`, and the typed functions that the call calls
//! ([`calls()`]); and the check of the result stamps `assemble` and ends the
//! record. The binding ends the record of a call that the core refuses, with
//! the plan of the refusal. A call of `R8::set` without a computed column
//! leaves no plan. Such a call that starts while a call is open, a join's, an
//! unpivot's, a pivot's, a set's, a summary's, or a map's (`r8_bench_mark()`),
//! records nothing. A record whose frame has left the stack ends `failed` at
//! the next record's opening and at the benchmark's end; one whose core did not
//! run leaves no plan.
//!
//! spec: R8/raven#benchmarks

use std::cell::RefCell;
use std::sync::atomic::{AtomicI32, Ordering};
use std::sync::{Mutex, OnceLock};
use std::time::{Duration, Instant};

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_ffi::{
    CAR, CDR, R_NilValue, R_tryEvalSilent, Rf_install, Rf_lang1, Rf_protect, Rf_unprotect,
};
use rtemis_r8::message::{Engine, bench_result_text};
use rtemis_r8::plan::trace::{finish, stamp};
use rtemis_r8::plan::{Plan, Status};
use rtemis_r8::resources::{Sampler, cores_available, usage};

/// A count of bytes as a double, `NA` where the system gives none.
fn bytes(n: Option<u64>) -> Rfloat {
    n.map_or(Rfloat::na(), |n| Rfloat::from(n as f64))
}

/// The CPU time and the memory of R's process.
///
/// @return A list of `user` and `system`, the seconds of CPU time of all its
///   threads, `rss`, the bytes it holds, and `peak`, the most it has held, the
///   operating system's high-water mark; a figure that the system does not
///   give is `NA`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_usage() -> List {
    let u = usage();
    list!(
        user = u.user,
        system = u.system,
        rss = bytes(u.rss),
        peak = bytes(u.peak)
    )
}

/// Seconds on a monotonic clock, from the first read in the process: the
/// clock of the times of a plan's stages in R, which match the core's.
///
/// @return Double.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_clock() -> f64 {
    clock()
}

/// The first read of the clock in the process.
fn origin() -> Instant {
    static ORIGIN: OnceLock<Instant> = OnceLock::new();
    *ORIGIN.get_or_init(Instant::now)
}

/// Seconds on the clock of [`r8_clock()`].
pub(crate) fn clock() -> f64 {
    origin().elapsed().as_secs_f64()
}

/// The instant `t` as seconds on the clock of [`r8_clock()`].
pub(crate) fn secs(t: Instant) -> f64 {
    t.saturating_duration_since(origin()).as_secs_f64()
}

/// Whether `r8bench()` collects the plans of the calls that its expression
/// runs: 1 while it runs, 0 otherwise. R8's C code reads it as an `int`.
#[allow(non_upper_case_globals)]
#[unsafe(no_mangle)]
pub static r8_collecting: AtomicI32 = AtomicI32::new(0);

/// A call open on the collector's stack.
enum Open {
    /// A map's call, which R marks (`r8_bench_mark()`).
    Marker,
    /// The record of a call of a table function that records its plan.
    Call(Record),
}

/// The record of a call of a table function that records its plan.
struct Record {
    /// The call's frame, protected while the record is open.
    env: Robj,
    /// The call, as `sys.call()` gives it in the frame.
    call: Robj,
    /// The call's start, seconds on the clock.
    start: f64,
    /// The plan of the run, once the core has run, with the end of `gather`,
    /// seconds from the call's start.
    run: Option<(Plan, f64)>,
    /// The typed functions that the call calls, a list by qualified name,
    /// or `NULL`.
    functions: Robj,
}

/// The plan of a call that ended.
struct Done {
    /// The call's end, seconds on the clock.
    end: f64,
    /// The call.
    call: Robj,
    /// Its plan.
    plan: Plan,
    /// The typed functions that the call calls, a list by qualified name,
    /// or `NULL`.
    functions: Robj,
}

thread_local! {
    static OPEN: RefCell<Vec<Open>> = const { RefCell::new(Vec::new()) };
    static DONE: RefCell<Vec<Done>> = const { RefCell::new(Vec::new()) };
}

impl Record {
    /// The plan of a call whose frame left the stack before its result: the
    /// times of the run, the call `failed` at the end of `gather`; `None`
    /// where the core did not run.
    fn failed(self) -> Option<Done> {
        let (mut plan, gathered) = self.run?;
        finish(&mut plan, Status::Failed, gathered);
        Some(Done {
            end: self.start + gathered,
            call: self.call,
            plan,
            functions: self.functions,
        })
    }
}

/// The value of the function named `fun` called with no argument in the
/// frame `env`, or `NULL` for an error, which does not jump.
///
/// # Safety
///
/// `fun` names a function of base R, and `env` is an environment.
unsafe fn eval_in(fun: &std::ffi::CStr, env: SEXP) -> Robj {
    unsafe {
        let call = Rf_protect(Rf_lang1(Rf_install(fun.as_ptr())));
        let mut failed = 0;
        let value = R_tryEvalSilent(call, env, &mut failed);
        let out = if failed == 0 {
            Robj::from_sexp(value)
        } else {
            ().into()
        };
        Rf_unprotect(1);
        out
    }
}

/// Whether the frame `frame` is on the stack of the call whose frame is
/// `env`, at or above it.
///
/// # Safety
///
/// `env` is the frame of a call on the stack.
unsafe fn on_stack(frame: SEXP, env: SEXP) -> bool {
    unsafe {
        let frames = eval_in(c"sys.frames", env);
        let mut p = frames.get();
        while p != R_NilValue {
            if CAR(p) == frame {
                return true;
            }
            p = CDR(p);
        }
        false
    }
}

/// Seconds on the clock of [`r8_clock()`], for R8's C code.
#[unsafe(no_mangle)]
pub extern "C" fn r8_bench_clock() -> f64 {
    clock()
}

/// Opens the record of a call of a table function that records its plan,
/// whose frame is `env` and whose check started at `start`, seconds on the
/// clock, once the check passes. A record on the stack whose frame has left
/// it ends `failed`; a call that starts while another is open records
/// nothing.
///
/// # Safety
///
/// `env` is the frame of the call, on the stack.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_bench_open(env: SEXP, start: f64) {
    let nested = OPEN.with(|o| {
        let mut o = o.borrow_mut();
        while let Some(Open::Call(r)) = o.last() {
            if unsafe { on_stack(r.env.get(), env) } {
                break;
            }
            if let Some(Open::Call(r)) = o.pop()
                && let Some(done) = r.failed()
            {
                DONE.with(|d| d.borrow_mut().push(done));
            }
        }
        !o.is_empty()
    });
    if nested {
        return;
    }
    let record = Record {
        env: unsafe { Robj::from_sexp(env) },
        call: unsafe { eval_in(c"sys.call", env) },
        start,
        run: None,
        functions: ().into(),
    };
    OPEN.with(|o| o.borrow_mut().push(Open::Call(record)));
}

/// Ends the record of the call whose frame is `env` at the check of its
/// result: `assemble` from the end of `gather` to the close, and the call
/// `completed`.
///
/// # Safety
///
/// `env` is an environment.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_bench_close(env: SEXP) {
    let record = OPEN.with(|o| {
        let mut o = o.borrow_mut();
        match o.last() {
            Some(Open::Call(r)) if unsafe { r.env.get() } == env => match o.pop() {
                Some(Open::Call(r)) => Some(r),
                _ => None,
            },
            _ => None,
        }
    });
    let Some(Record {
        call,
        start,
        run: Some((mut plan, gathered)),
        functions,
        ..
    }) = record
    else {
        return;
    };
    let now = clock() - start;
    stamp(&mut plan, "assemble", gathered, now);
    finish(&mut plan, Status::Completed, now);
    DONE.with(|d| {
        d.borrow_mut().push(Done {
            end: start + now,
            call,
            plan,
            functions,
        })
    });
}

/// The start of the record of the call whose core runs, seconds on the clock,
/// where a benchmark collects and the top of the stack is a record whose
/// core has not run.
pub(crate) fn run_start() -> Option<f64> {
    if r8_collecting.load(Ordering::Relaxed) == 0 {
        return None;
    }
    OPEN.with(|o| match o.borrow().last() {
        Some(Open::Call(r)) if r.run.is_none() => Some(r.start),
        _ => None,
    })
}

/// Records in the top record the plan of its run, `gathered` the end of
/// `gather`, seconds from the call's start.
pub(crate) fn ran(plan: Plan, gathered: f64) {
    OPEN.with(|o| {
        if let Some(Open::Call(r)) = o.borrow_mut().last_mut() {
            r.run = Some((plan, gathered));
        }
    });
}

/// Records in the top record the typed functions that its call calls, a list
/// by qualified name, whose identities its plan states (R8's `plan_of()`).
pub(crate) fn calls(functions: Robj) {
    OPEN.with(|o| {
        if let Some(Open::Call(r)) = o.borrow_mut().last_mut() {
            r.functions = functions;
        }
    });
}

/// Ends the top record with the plan of the core's refusal, which ends at
/// `end`, seconds from the call's start.
pub(crate) fn refused(plan: Plan, end: f64) {
    let record = OPEN.with(|o| {
        let mut o = o.borrow_mut();
        match o.last() {
            Some(Open::Call(_)) => o.pop(),
            _ => None,
        }
    });
    if let Some(Open::Call(r)) = record {
        DONE.with(|d| {
            d.borrow_mut().push(Done {
                end: r.start + end,
                call: r.call,
                plan,
                functions: r.functions,
            })
        });
    }
}

/// Sets whether `r8bench()` collects plans.
///
/// @param on Logical.
/// @return Logical: The setting before.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_bench_collect(on: bool) -> bool {
    r8_collecting.swap(i32::from(on), Ordering::Relaxed) != 0
}

/// Marks the entry of a map's call on the collector's stack, or its exit,
/// so that a join or an unpivot that the map runs records nothing.
///
/// @param enter Logical: `TRUE` at the entry, `FALSE` at the exit.
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_bench_mark(enter: bool) {
    OPEN.with(|o| {
        let mut o = o.borrow_mut();
        if enter {
            o.push(Open::Marker);
        } else {
            while let Some(open) = o.pop() {
                if matches!(open, Open::Marker) {
                    break;
                }
            }
        }
    });
}

/// The plans of the calls that ended, in the order of their ends, and of the
/// records open, which end `failed`; the collector holds none after.
///
/// @return List: For each call, a list of `end`, seconds on the clock,
///   `call`, `nodes`, its plan's nodes, and `functions`, the typed functions
///   that it calls, by qualified name, or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_bench_take() -> extendr_api::Result<List> {
    let open = OPEN.with(|o| std::mem::take(&mut *o.borrow_mut()));
    let mut done = DONE.with(|d| std::mem::take(&mut *d.borrow_mut()));
    done.extend(open.into_iter().filter_map(|o| match o {
        Open::Call(r) => r.failed(),
        Open::Marker => None,
    }));
    done.sort_by(|a, b| a.end.total_cmp(&b.end));
    let mut out = Vec::with_capacity(done.len());
    for d in done {
        let nodes = crate::irser::to_r(&d.plan.nodes)
            .map_err(|e| extendr_api::Error::Other(e.to_string()))?;
        out.push(list!(
            end = d.end,
            call = d.call,
            nodes = nodes,
            functions = d.functions
        ));
    }
    Ok(List::from_values(out))
}

/// A sampler of the memory of R's process, which holds its thread.
struct Held(Mutex<Option<Sampler>>);

/// Starts a thread that reads the memory of R's process every `every_ms`
/// milliseconds; it calls no function of R.
///
/// @param every_ms Integer: The interval.
/// @return An external pointer to the sampler, for `r8_sampler_stop()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_sampler_start(every_ms: i32) -> ExternalPtr<Held> {
    let every = Duration::from_millis(u64::try_from(every_ms).unwrap_or(10).max(1));
    ExternalPtr::new(Held(Mutex::new(Some(Sampler::start(every)))))
}

/// Stops a sampler and gives the most memory that it read.
///
/// @param sampler The external pointer that `r8_sampler_start()` gives.
/// @return Double: The bytes, or `NA` where the system gives no reading or
///   the sampler has stopped.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_sampler_stop(sampler: ExternalPtr<Held>) -> Rfloat {
    let taken = sampler.0.lock().ok().and_then(|mut s| s.take());
    bytes(taken.and_then(Sampler::stop))
}

/// The cores that R's process may use: those that the operating system gives
/// it, and at most `SLURM_CPUS_PER_TASK` in a Slurm job.
///
/// @return Integer.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_cores_available() -> i32 {
    i32::try_from(cores_available()).unwrap_or(i32::MAX)
}

/// The line of a benchmark's result, in the core's words.
///
/// @param wall,cpu Double: The seconds of wall and CPU time.
/// @param threads Integer: The threads that R8's work may use.
/// @param peak Double: The most bytes that the process held, or `NA`.
/// @param engine Character: `"rust"`, `"r"`, `"rust+r"`, or `""` where the
///   expression ran no table function of R8.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_bench_line(wall: f64, cpu: f64, threads: i32, peak: f64, engine: &str) -> String {
    let engine = match engine {
        "rust" => Some(Engine::Rust),
        "r" => Some(Engine::Host),
        "rust+r" => Some(Engine::Both),
        _ => None,
    };
    // `NA` is a `NaN` of R.
    let peak = (!peak.is_nan()).then(|| peak.max(0.0) as u64);
    bench_result_text(
        wall,
        cpu,
        u64::try_from(threads).unwrap_or(1).max(1),
        peak,
        engine,
        "R",
    )
}

extendr_module! {
    mod bench;
    fn r8_clock;
    fn r8_usage;
    fn r8_sampler_start;
    fn r8_sampler_stop;
    fn r8_cores_available;
    fn r8_bench_line;
    fn r8_bench_collect;
    fn r8_bench_mark;
    fn r8_bench_take;
}
