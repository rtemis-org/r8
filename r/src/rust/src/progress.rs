//! The progress of a map over a table's columns, whose calls R8's Rust makes
//! (`crate::table::map`): the hook of the option `r8.progress`, which a host
//! draws, and the start and end lines of a long map at `verbosity` 1 and
//! above, in the words of `rtemis_r8::message`.
//!
//! A map reads the option once ([`hook()`]). The calls of its typed functions
//! report at the points of `rtemis_r8::progress::Stride`
//! (`crate::typed_calls::RFunctions`); the first report after 0.2 s calls the
//! hook's `begin(total, label, kind)` and writes the start line, and each
//! report once begun calls `update(handle, current)`. The map's end calls
//! `update` with the total where it completes, `stages(handle, plan)` where
//! the hook has `stages`, and `end(handle, status)`, `"completed"` or
//! `"failed"`; the end line follows a map that completes after 0.2 s. A map
//! whose frame R leaves by a jump, such as the user's interrupt or an exiting
//! handler, ends `"aborted"`: the map registers R8's `progress_unwound()` on
//! the exit of its frame ([`r8_progress_unwound()`]).
//!
//! Each call of the hook and of R8's `.message()` runs as R code runs, its
//! conditions seen by the caller's handlers, through R8's `hook_call()`,
//! which gives the condition of an error; a jump out of it is held until the
//! Rust frames have returned (`crate::rust_stored::eval_holding_jump()`).
//!
//! spec: R8/raven#summaries

use std::cell::RefCell;
use std::time::Instant;

use extendr_api::Result;
use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_ffi::{
    R_BaseEnv, R_NilValue, Rf_findFun, Rf_install, Rf_lcons, Rf_protect, Rf_unprotect, SET_TAG,
};
use rtemis_r8::message::{Body, Path, Place, Size, map_end_text, map_start_text};

use crate::rust_stored::{Called, eval_holding_jump};
use crate::typed_calls::{Report, Reported};

/// The seconds after a map's start before which it reports nothing.
const QUIET: f64 = 0.2;

/// The option `r8.progress`, checked: `NULL`, or a list of the functions
/// `begin`, `update`, and `end`, and optionally the functions `message` and
/// `stages`. `Err` holds the refusal of any other value (`not_progress_hook`).
pub(crate) fn hook() -> Result<std::result::Result<Robj, Robj>> {
    let hook =
        unsafe { Robj::from_sexp(crate::rview::option(Rf_install(c"r8.progress".as_ptr()))) };
    if hook.is_null() {
        return Ok(Ok(hook));
    }
    let function = |name: &str| crate::rview::element(&hook, name).is_function();
    let optional = |name: &str| {
        let f = crate::rview::element(&hook, name);
        f.is_null() || f.is_function()
    };
    let valid = hook.is_list()
        && function("begin")
        && function("update")
        && function("end")
        && optional("message")
        && optional("stages");
    if valid {
        return Ok(Ok(hook));
    }
    Ok(Err(crate::table::wrong_kind(
        "r8.progress",
        "progress_hook",
        unsafe { hook.get() },
    )?))
}

/// The state of a map's progress that its reports change.
struct State {
    /// The hook's handle, once `begin` has given it.
    handle: Option<Robj>,
    /// Whether the start line was written.
    said: bool,
    /// The calls done, their total, and the expressions computed.
    done: u64,
    total: u64,
    columns: u64,
}

/// The progress of a map over a table's columns.
pub(crate) struct Progress {
    /// The option `r8.progress`, or `NULL`.
    hook: Robj,
    /// Whether the hook takes the map's progress: a map of a typed function
    /// with a hook.
    hooked: bool,
    /// Whether the map writes its start and end lines: at `verbosity` 1 and
    /// above, without a hook or to a hook with `message`.
    talk: bool,
    /// The map's label, the typed function's name or the `calc()` value as
    /// written.
    label: String,
    /// Where the map's work runs.
    place: Place,
    /// The threads that the map's work may use.
    threads: u64,
    /// The frame of the map's call, whose exit by a jump ends a begun hook.
    frame: SEXP,
    /// The map's start, and the CPU time of the process at it.
    start: Instant,
    cpu: f64,
    state: RefCell<State>,
}

thread_local! {
    /// The frames of the maps whose hook has begun and not ended, with the
    /// hook's `end` and its handle, for R8's `progress_unwound()`.
    static BEGUN: RefCell<Vec<(usize, Robj, Robj)>> = const { RefCell::new(Vec::new()) };
}

/// The count `n` of calls as the hook takes it: an integer, or a double above
/// R's largest integer.
fn count(n: u64) -> Robj {
    i32::try_from(n).map_or_else(|_| Robj::from(n as f64), Robj::from)
}

/// The user and system CPU time of R's process, in seconds.
fn cpu_now() -> f64 {
    let u = rtemis_r8::resources::usage();
    u.user + u.system
}

/// The call of R8's `hook_call()` of the function `f` with the arguments
/// `args`, each named by its tag, `None` for one by position: the value of
/// `f`, the condition of its error, or the jump held. A call or a symbol among
/// the arguments is passed quoted, as a value: R would evaluate it.
fn hook_call(f: SEXP, args: &[(Option<&std::ffi::CStr>, SEXP)]) -> Called {
    let callers = crate::typed_calls::callers();
    let call_fn = crate::rview::element(&callers, "hook");
    if !call_fn.is_function() {
        return Called::Failed("R8 registered no hook_call()".to_string());
    }
    let call = unsafe {
        let quote = Rf_findFun(Rf_install(c"quote".as_ptr()), R_BaseEnv);
        let mut tail = R_NilValue;
        let mut n = 0;
        for (tag, v) in args.iter().rev() {
            let v = match crate::rview::sexptype(*v) {
                extendr_ffi::SEXPTYPE::LANGSXP | extendr_ffi::SEXPTYPE::SYMSXP => {
                    let quoted = Rf_protect(Rf_lcons(*v, R_NilValue));
                    n += 2;
                    Rf_protect(Rf_lcons(quote, quoted))
                }
                _ => *v,
            };
            tail = Rf_protect(Rf_lcons(v, tail));
            n += 1;
            if let Some(tag) = tag {
                SET_TAG(tail, Rf_install(tag.as_ptr()));
            }
        }
        tail = Rf_protect(Rf_lcons(f, tail));
        let call = Rf_protect(Rf_lcons(call_fn.get(), tail));
        let out = Robj::from_sexp(call);
        Rf_unprotect(n + 2);
        out
    };
    eval_holding_jump(unsafe { call.get() }, unsafe { extendr_ffi::R_GlobalEnv })
}

/// The outcome of a call of [`hook_call()`]: the value, or the report of a
/// failure or a held jump.
fn value_of(called: Called) -> std::result::Result<Robj, Reported> {
    match called {
        Called::Value(v) => {
            let v = unsafe { Robj::from_sexp(v) };
            if v.inherits("condition") {
                return Err(Reported::Failed(v));
            }
            Ok(v.as_list()
                .and_then(|l| l.elt(0).ok())
                .unwrap_or_else(|| ().into()))
        }
        Called::Held => Err(Reported::Held),
        Called::Failed(m) => Err(Reported::Failed(Robj::from(m))),
    }
}

impl Progress {
    /// The progress of a map labeled `label`, at `verbosity`, whose typed
    /// functions are `functions`, by qualified name, on `threads` threads,
    /// from the frame `frame`; `hooked`: a map of a typed function, whose
    /// progress the hook `hook` takes. `None` where the map neither reports
    /// to the hook nor writes a line. A map whose hook takes its progress
    /// registers R8's `progress_unwound()` on the exit of `frame`.
    pub(crate) fn of_map(
        hook: Robj,
        hooked: bool,
        verbosity: i32,
        label: String,
        functions: &[String],
        threads: u64,
        frame: SEXP,
    ) -> Result<Option<Progress>> {
        let hooked = hooked && !hook.is_null();
        let talk = verbosity >= 1
            && (hook.is_null() || crate::rview::element(&hook, "message").is_function());
        if !hooked && !talk {
            return Ok(None);
        }
        if hooked {
            unwound_on_exit(frame)?;
        }
        Ok(Some(Progress {
            hook,
            hooked,
            talk,
            label,
            place: Place {
                path: Path::Rust,
                bodies: functions
                    .iter()
                    .map(|f| Body {
                        function: f.clone(),
                        in_rust: crate::message::in_rust(f),
                    })
                    .collect(),
            },
            threads: threads.max(1),
            frame,
            start: Instant::now(),
            cpu: cpu_now(),
            state: RefCell::new(State {
                handle: None,
                said: false,
                done: 0,
                total: 0,
                columns: 0,
            }),
        }))
    }

    /// Whether the hook takes the plan of the map's run: a hook that takes
    /// the progress and has `stages`.
    pub(crate) fn wants_plan(&self) -> bool {
        self.hooked && crate::rview::element(&self.hook, "stages").is_function()
    }

    /// The hook's function `name`.
    fn hook_fn(&self, name: &str) -> Robj {
        crate::rview::element(&self.hook, name)
    }

    /// Writes the line of `text`, the phase `phase` of the map, through R8's
    /// `.message()`.
    fn say(&self, text: String, phase: &std::ffi::CStr) -> std::result::Result<(), Reported> {
        let callers = crate::typed_calls::callers();
        let message = crate::rview::element(&callers, "say");
        let text = Robj::from(text);
        let caller = Robj::from("R8::map");
        let phase = Robj::from(phase.to_str().unwrap_or("end"));
        value_of(hook_call(
            unsafe { message.get() },
            &[
                (None, unsafe { text.get() }),
                (None, unsafe { caller.get() }),
                (Some(c"phase"), unsafe { phase.get() }),
            ],
        ))
        .map(|_| ())
    }

    /// The size of the map at a report: its columns, groups, and calls.
    fn size(&self) -> Size {
        let s = self.state.borrow();
        let columns = s.columns;
        Size {
            columns: Some(columns),
            groups: (columns > 0).then(|| s.total / columns),
            items: None,
            calls: (columns > 0).then_some(s.total),
        }
    }

    /// Ends the map's progress with `status`, `"completed"` or `"failed"`:
    /// `update` with the total where it completes, `stages` with `plan`, an
    /// `r8_plan`, where the hook takes it, and `end`; then the end line of a
    /// map that completes after 0.2 s, after the call's message
    /// (`r8_inform()`) at `verbosity`. The condition of an error of the hook
    /// or of a message is `Err`.
    pub(crate) fn end(
        &self,
        status: &str,
        plan: Option<Robj>,
        verbosity: i32,
    ) -> std::result::Result<(), Reported> {
        let frame = self.frame as usize;
        let begun = BEGUN.with(|b| {
            let mut b = b.borrow_mut();
            b.iter()
                .rposition(|(f, _, _)| *f == frame)
                .map(|at| b.remove(at))
        });
        if let Some((_, end, handle)) = begun {
            if status == "completed" {
                let total = count(self.state.borrow().total);
                value_of(hook_call(
                    unsafe { self.hook_fn("update").get() },
                    &[
                        (None, unsafe { handle.get() }),
                        (None, unsafe { total.get() }),
                    ],
                ))?;
            }
            if let Some(plan) = plan.filter(|_| self.wants_plan()) {
                value_of(hook_call(
                    unsafe { self.hook_fn("stages").get() },
                    &[
                        (None, unsafe { handle.get() }),
                        (None, unsafe { plan.get() }),
                    ],
                ))?;
            }
            let status = Robj::from(status);
            value_of(hook_call(
                unsafe { end.get() },
                &[
                    (None, unsafe { handle.get() }),
                    (None, unsafe { status.get() }),
                ],
            ))?;
        }
        let wall = self.start.elapsed().as_secs_f64();
        if self.talk && status == "completed" && wall >= QUIET {
            let callers = crate::typed_calls::callers();
            let inform = crate::rview::element(&callers, "inform");
            let level = Robj::from(verbosity);
            value_of(hook_call(
                unsafe { inform.get() },
                &[(None, unsafe { level.get() })],
            ))?;
            let text = map_end_text(
                wall,
                cpu_now() - self.cpu,
                self.threads,
                &self.place,
                crate::message::HOST,
            );
            self.say(text, c"end")?;
        }
        Ok(())
    }
}

impl Report for Progress {
    /// At the first report after 0.2 s, calls the hook's `begin` and writes
    /// the start line; once begun, calls `update` with the calls done.
    fn report(&self, done: u64, total: u64, columns: usize) -> Reported {
        let (begun, said) = {
            let mut s = self.state.borrow_mut();
            s.done = done;
            s.total = total;
            s.columns = columns as u64;
            (s.handle.is_some(), s.said)
        };
        if !begun && !said && self.start.elapsed().as_secs_f64() < QUIET {
            return Reported::Done;
        }
        let run = || -> std::result::Result<(), Reported> {
            if self.hooked && !begun {
                let total = count(total);
                let label = Robj::from(self.label.as_str());
                let kind = Robj::from("R8::map");
                let handle = value_of(hook_call(
                    unsafe { self.hook_fn("begin").get() },
                    &[
                        (None, unsafe { total.get() }),
                        (None, unsafe { label.get() }),
                        (None, unsafe { kind.get() }),
                    ],
                ))?;
                let frame = self.frame as usize;
                let end = self.hook_fn("end");
                BEGUN.with(|b| b.borrow_mut().push((frame, end, handle.clone())));
                self.state.borrow_mut().handle = Some(handle);
            }
            if self.talk && !said {
                self.state.borrow_mut().said = true;
                let text =
                    map_start_text(&self.label, &self.size(), &self.place, crate::message::HOST);
                self.say(text, c"start")?;
            }
            let handle = self.state.borrow().handle.clone();
            if let Some(handle) = handle {
                let current = count(done);
                value_of(hook_call(
                    unsafe { self.hook_fn("update").get() },
                    &[
                        (None, unsafe { handle.get() }),
                        (None, unsafe { current.get() }),
                    ],
                ))?;
            }
            Ok(())
        };
        match run() {
            Ok(()) => Reported::Done,
            Err(r) => r,
        }
    }
}

/// The `r8_plan` of the nodes `nodes` of a map's run, through R8's
/// `plan_of()`, with the call `call` and the typed functions `functions` that
/// it calls; or the report of its failure or of a held jump.
pub(crate) fn plan_of(
    nodes: Robj,
    call: Robj,
    functions: Robj,
) -> std::result::Result<Robj, Reported> {
    let callers = crate::typed_calls::callers();
    let plan = crate::rview::element(&callers, "plan");
    value_of(hook_call(
        unsafe { plan.get() },
        &[
            (None, unsafe { nodes.get() }),
            (None, unsafe { call.get() }),
            (None, unsafe { functions.get() }),
        ],
    ))
}

/// The outcome of a body whose call of the hook or of a line reported
/// `reported`: for a held jump, `NULL`, after which the jump continues
/// (`crate::exports::own_status()`); for a failure, the refusal that R8's
/// `calc_refused()` raises, the hook's condition again or the error
/// `progress_hook_failed` of its text.
pub(crate) fn outcome_of(reported: Reported) -> std::result::Result<Robj, Robj> {
    match reported {
        Reported::Done | Reported::Held => Ok(().into()),
        Reported::Failed(hook) => {
            let mut r: Robj = list!(message = "the progress hook failed", hook = hook).into();
            let _ = r.set_class(["r8_refused"]);
            Err(r)
        }
    }
}

/// Registers R8's `progress_unwound(environment())` on the exit of the frame
/// `frame`, which ends a hook that a map began and did not end. Base R's
/// `on.exit()`, evaluated in the frame, adds to the exit of the frame's call;
/// it runs no R code that may fail.
fn unwound_on_exit(frame: SEXP) -> Result<()> {
    #[allow(improper_ctypes)]
    unsafe extern "C" {
        fn Rf_eval(call: SEXP, env: SEXP) -> SEXP;
    }
    let callers = crate::typed_calls::callers();
    let unwound = crate::rview::element(&callers, "unwound");
    if !unwound.is_function() {
        return Ok(());
    }
    let add = Robj::from(true);
    unsafe {
        let environment = Rf_findFun(Rf_install(c"environment".as_ptr()), R_BaseEnv);
        let on_exit = Rf_findFun(Rf_install(c"on.exit".as_ptr()), R_BaseEnv);
        // `on.exit(progress_unwound(environment()), add = TRUE)`, each cell
        // protected as the next is allocated.
        let env_call = Rf_protect(Rf_lcons(environment, R_NilValue));
        let arg = Rf_protect(Rf_lcons(env_call, R_NilValue));
        let expr = Rf_protect(Rf_lcons(unwound.get(), arg));
        let tail = Rf_protect(Rf_lcons(add.get(), R_NilValue));
        SET_TAG(tail, Rf_install(c"add".as_ptr()));
        let args = Rf_protect(Rf_lcons(expr, tail));
        let call = Rf_protect(Rf_lcons(on_exit, args));
        Rf_eval(call, frame);
        Rf_unprotect(6);
    }
    Ok(())
}

/// The hook that a map from the frame `frame` began and did not end, which
/// it forgets: R8's `progress_unwound()` calls its `end` with `"aborted"`.
///
/// @param frame Environment: The frame of the map's call.
/// @return `NULL`, or a list of `end`, the hook's function, and `handle`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_progress_unwound(frame: Robj) -> Robj {
    let frame = unsafe { frame.get() } as usize;
    let begun = BEGUN.with(|b| {
        let mut b = b.borrow_mut();
        b.iter()
            .rposition(|(f, _, _)| *f == frame)
            .map(|at| b.remove(at))
    });
    match begun {
        Some((_, end, handle)) => list!(end = end, handle = handle).into(),
        None => ().into(),
    }
}

extendr_module! {
    mod progress;
    fn r8_progress_unwound;
}
