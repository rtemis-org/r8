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
//! `R8::join`, `R8::unpivot`, `R8::pivot`, `R8::set`, `R8::summarize`, or
//! `R8::map_columns`, the method of `r8map()` for a table, opens its record,
//! which holds the call's frame, its call, and its start; the binding runs the
//! core traced and records the plan with the times of `check`, the core's
//! stages, and `gather`, and the typed functions that the call calls
//! ([`calls()`]); and the check of the result stamps `assemble` and ends the
//! record. The record of a map holds the call of `r8map()` ([`called()`]).
//! The binding ends the record of a call that the core refuses, with the plan
//! of the refusal. A call of `R8::set` without a computed column leaves no
//! plan. A map over the items of a list or a vector, whose calls R makes,
//! opens and ends its own record ([`r8_items_plan()`], [`r8_items_plan_end()`]).
//! A call that starts while a call is open records nothing. A record whose
//! frame has left the stack ends `failed` at the next record's opening and at
//! the benchmark's end; one whose run did not start leaves no plan.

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

/// Seconds as an R number, `NA` where the operating system gives none.
fn seconds(s: Option<f64>) -> Rfloat {
    s.map_or(Rfloat::na(), Rfloat::from)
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
        user = seconds(u.user),
        system = seconds(u.system),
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
    static OPEN: RefCell<Vec<Record>> = const { RefCell::new(Vec::new()) };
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

/// The call of the function that called the call whose frame is `frame`,
/// `depth` callers up: for `depth` 1, the call from whose frame `frame`'s call
/// was made. Base R's `parent.frame()` and `sys.call()` are evaluated in the
/// frames without R's top-level context, which would hide the frames above
/// it from `sys.call()`; neither fails.
///
/// # Safety
///
/// `frame` is the frame of a call on the stack, `depth` calls deep at least.
pub(crate) unsafe fn caller_call(frame: SEXP, depth: usize) -> Robj {
    #[allow(improper_ctypes)]
    unsafe extern "C" {
        fn Rf_eval(call: SEXP, env: SEXP) -> SEXP;
    }
    unsafe {
        let parent = Rf_protect(Rf_lang1(Rf_install(c"parent.frame".as_ptr())));
        let mut env = frame;
        let mut n = 1;
        for _ in 0..depth {
            env = Rf_protect(Rf_eval(parent, env));
            n += 1;
        }
        let sys_call = Rf_protect(Rf_lang1(Rf_install(c"sys.call".as_ptr())));
        let call = Robj::from_sexp(Rf_eval(sys_call, env));
        Rf_unprotect(n + 1);
        call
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
    let call = unsafe { eval_in(c"sys.call", env) };
    unsafe { open_record(env, call, start) };
}

/// Opens the record of the call whose frame is `env`, its call `call`, which
/// started at `start`, seconds on the clock, as [`r8_bench_open()`] does, and
/// gives whether it opened it: a call that starts while another is open
/// records nothing.
///
/// # Safety
///
/// `env` is the frame of the call, on the stack.
unsafe fn open_record(env: SEXP, call: Robj, start: f64) -> bool {
    let nested = OPEN.with(|o| {
        let mut o = o.borrow_mut();
        while let Some(r) = o.last() {
            if unsafe { on_stack(r.env.get(), env) } {
                break;
            }
            if let Some(r) = o.pop()
                && let Some(done) = r.failed()
            {
                DONE.with(|d| d.borrow_mut().push(done));
            }
        }
        !o.is_empty()
    });
    if nested {
        return false;
    }
    let record = Record {
        env: unsafe { Robj::from_sexp(env) },
        call,
        start,
        run: None,
        functions: ().into(),
    };
    OPEN.with(|o| o.borrow_mut().push(record));
    true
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
            Some(r) if unsafe { r.env.get() } == env => o.pop(),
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
        Some(r) if r.run.is_none() => Some(r.start),
        _ => None,
    })
}

/// Records in the top record the plan of its run, `gathered` the end of
/// `gather`, seconds from the call's start.
pub(crate) fn ran(plan: Plan, gathered: f64) {
    OPEN.with(|o| {
        if let Some(r) = o.borrow_mut().last_mut() {
            r.run = Some((plan, gathered));
        }
    });
}

/// Records in the top record the typed functions that its call calls, a list
/// by qualified name, whose identities its plan states (R8's `plan_of()`).
pub(crate) fn calls(functions: Robj) {
    OPEN.with(|o| {
        if let Some(r) = o.borrow_mut().last_mut() {
            r.functions = functions;
        }
    });
}

/// Records in the top record, whose run has not started, the call `call` in
/// place of its own: a method of R8 whose body is in Rust records the call of
/// its generic, such as `r8map()`'s.
pub(crate) fn called(call: Robj) {
    OPEN.with(|o| {
        if let Some(r) = o.borrow_mut().last_mut()
            && r.run.is_none()
        {
            r.call = call;
        }
    });
}

/// Ends the top record with the plan of the core's refusal, which ends at
/// `end`, seconds from the call's start.
pub(crate) fn refused(plan: Plan, end: f64) {
    let record = OPEN.with(|o| o.borrow_mut().pop());
    if let Some(r) = record {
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

/// The run of a map over the items of a list or a vector, whose calls R
/// makes, whose plan a benchmark collects or a progress hook takes.
struct ItemsRun {
    /// The plan, until the run ends.
    plan: RefCell<Option<Plan>>,
    /// The call's start, seconds on the clock, and the start of its calls,
    /// seconds from it, once they start.
    start: f64,
    calls_at: std::cell::Cell<Option<f64>>,
    /// Whether the collector holds the call's record, whose frame is `env`.
    recorded: bool,
    env: Robj,
    /// The call of `r8map()`, and the typed function, by qualified name.
    call: Robj,
    functions: Robj,
}

/// Opens the plan of a map over the items of a list or a vector, whose calls
/// R makes, while `r8bench()` collects plans or where the progress hook
/// takes the plan (`stages`): the plan of `rtemis_r8::plan::list_plan()`, and,
/// while a benchmark collects, the call's record on the collector's stack,
/// which a map that starts while a call is open does not open.
///
/// @param typed Character: The typed function's qualified name.
/// @param items Number: The items.
/// @param f Function: The typed function.
/// @param stages Logical: Whether the progress hook takes the plan.
/// @param frame Environment: The frame of the map's method, which `r8map()`
///   called.
/// @return `NULL` where neither takes the plan, or an external pointer to the
///   run, for `r8_items_calls()` and `r8_items_plan_end()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_items_plan(
    typed: &str,
    items: f64,
    f: Robj,
    stages: bool,
    frame: Robj,
) -> extendr_api::Result<Robj> {
    let collecting = r8_collecting.load(Ordering::Relaxed) != 0;
    if !collecting && !stages {
        return Ok(().into());
    }
    let start = clock();
    let env = unsafe { frame.get() };
    let call = unsafe { caller_call(env, 1) };
    let recorded = collecting && unsafe { open_record(env, call.clone(), start) };
    if !recorded && !stages {
        return Ok(().into());
    }
    let q = rtemis_r8::name::QualifiedName::parse(typed)
        .map_err(|e| extendr_api::Error::Other(e.to_string()))?;
    let docs = crate::declare::registry().snapshot();
    let plan = rtemis_r8::plan::list_plan(
        &rtemis_r8::plan::ListCall {
            function: "R8::map",
            typed: &q,
            items: items.max(0.0) as u64,
            in_rust: crate::message::in_rust(typed),
            host: "r",
        },
        &*docs,
    );
    Ok(ExternalPtr::new(ItemsRun {
        plan: RefCell::new(Some(plan)),
        start,
        calls_at: std::cell::Cell::new(None),
        recorded,
        env: frame,
        call,
        functions: List::from_pairs([(typed, f)]).into(),
    })
    .into())
}

/// Marks the start of the calls of a map over items, which ends its `check`.
///
/// @param run The external pointer of `r8_items_plan()`.
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_items_calls(run: Robj) {
    if let Ok(run) = ExternalPtr::<ItemsRun>::try_from(run) {
        run.calls_at.set(Some(clock() - run.start));
    }
}

/// Ends the plan of a map over items with `status`, at the time of the call:
/// `check` from the map's start to its calls, or to the end where they did not
/// start; `call` from their start to the end, `completed`, or, with the item from 1 whose call failed and
/// its error's message, `failed`, or with the status of a map that ended
/// otherwise; `assemble` of a map that completed; and the call's node with
/// `status`. The record that the collector holds takes the plan. A run whose
/// plan has ended gives `NULL`.
///
/// @param run The external pointer of `r8_items_plan()`.
/// @param status Character \{"completed", "failed", "aborted"\}: How the
///   map ended.
/// @param item Optional integer: The item whose call failed.
/// @param message Optional character: Its error's message.
/// @return `NULL`, or a list of `nodes`, the plan's nodes, `call`, the call
///   of `r8map()`, and `functions`, the typed function by its qualified name.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_items_plan_end(
    run: Robj,
    status: &str,
    item: Robj,
    message: Robj,
) -> extendr_api::Result<Robj> {
    let Ok(run) = ExternalPtr::<ItemsRun>::try_from(run) else {
        return Ok(().into());
    };
    let Some(mut plan) = run.plan.borrow_mut().take() else {
        return Ok(().into());
    };
    let status = match status {
        "completed" => Status::Completed,
        "aborted" => Status::Aborted,
        _ => Status::Failed,
    };
    let end = clock() - run.start;
    let calls_at = run.calls_at.get().map(|t| t.min(end));
    stamp(&mut plan, "check", 0.0, calls_at.unwrap_or(end));
    if let Some(at) = calls_at {
        stamp(&mut plan, "call", at, end);
        if status != Status::Completed
            && let Some(i) = rtemis_r8::plan::trace::stage_of(&plan, "call")
        {
            let n = &mut plan.nodes[i];
            n.status = status;
            if let Some(row) = item.as_integer() {
                n.meta.row = u64::try_from(row).ok();
                n.meta.message = message.as_str().map(str::to_string);
            }
        }
    }
    if status == Status::Completed {
        stamp(&mut plan, "assemble", end, end);
    }
    finish(&mut plan, status, end);
    if run.recorded {
        let env = unsafe { run.env.get() };
        let record = OPEN.with(|o| {
            let mut o = o.borrow_mut();
            match o.last() {
                Some(r) if unsafe { r.env.get() } == env => o.pop(),
                _ => None,
            }
        });
        if record.is_some() {
            DONE.with(|d| {
                d.borrow_mut().push(Done {
                    end: run.start + end,
                    call: run.call.clone(),
                    plan: plan.clone(),
                    functions: run.functions.clone(),
                })
            });
        }
    }
    let nodes =
        crate::irser::to_r(&plan.nodes).map_err(|e| extendr_api::Error::Other(e.to_string()))?;
    Ok(list!(
        nodes = nodes,
        call = run.call.clone(),
        functions = run.functions.clone()
    )
    .into())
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
    done.extend(open.into_iter().filter_map(Record::failed));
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
/// @param wall,cpu Double: The seconds of wall and CPU time, the latter `NA`
///   where the system gives none.
/// @param threads Integer: The threads that R8's work may use.
/// @param peak Double: The most bytes that the process held, or `NA`.
/// @param engine Character: `"rust"`, `"r"`, `"rust+r"`, or `""` where the
///   expression ran no table function of R8.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_bench_line(wall: f64, cpu: Rfloat, threads: i32, peak: Rfloat, engine: &str) -> String {
    let engine = match engine {
        "rust" => Some(Engine::Rust),
        "r" => Some(Engine::Host),
        "rust+r" => Some(Engine::Both),
        _ => None,
    };
    let peak = Option::<f64>::from(peak).map(|p| p.max(0.0) as u64);
    bench_result_text(
        wall,
        cpu.into(),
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
    fn r8_bench_take;
    fn r8_items_plan;
    fn r8_items_calls;
    fn r8_items_plan_end;
}
