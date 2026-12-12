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
//! the exit of its frame ([`r8_progress_unwound()`]). The error of a call
//! whose body is R code, which R raises while the body's frames are on the
//! stack, leaves the frame by a jump too: the map then ends `"failed"` there,
//! after `stages` with the plan of the run, whose failed call is that call
//! ([`Progress::failed_on_exit()`]).
//!
//! Each call of the hook and of R8's `.message()` runs as R code runs, its
//! conditions seen by the caller's handlers, through R8's `hook_call()`,
//! which gives the condition of an error; a jump out of it is held until the
//! Rust frames have returned (`crate::rust_stored::eval_holding_jump()`).
//!
//! A map is outer where no other map is open at its start, and nested
//! otherwise, fixed at its start; a nested map writes its lines at no more
//! than the verbosity of the map that encloses it ([`Open`]), so that
//! `verbosity = 0L` silences the maps inside the call. The start and end
//! lines are R8's conditions of the class `r8_progress`, which R8's
//! `map_line()` signals to every handler and gives to the hook's `message`
//! where it has one; without one, the command's throttle prints the first
//! line of each phase and kind (outer or nested), and counts the other end
//! lines into one line of each kind when the command ends
//! (`r8_map_throttle()`, `r8_maps_end()`, `crate::conversion`).
//!
//! Without a hook, a map of a typed function at `verbosity` 1 and above draws
//! the progress line in place of its start line, where the session draws
//! ([`Draw::begin()`]): R's `interactive()`, outside knitting, with the
//! option `r8.progress` unset. The open maps that draw form a stack, kept
//! across nested maps, which `rtemis_r8::progress::line_text()` composes into
//! one line; each report of a map that draws writes the line over the line
//! shown, by a carriage return, to standard error, and the map's end clears
//! it. A map of a table ends its level when its progress is dropped, as the
//! Rust frames return before a held jump continues; a map of a list ends its
//! level from `on.exit()` in R8's `map_progress()`.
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
use rtemis_r8::progress::Level;
use rtemis_r8::text::{ColorDepth, Theme};

use crate::rust_stored::{Called, eval_holding_jump};
use crate::typed_calls::{Report, Reported};

/// The seconds after a map's start before which it reports nothing.
const QUIET: f64 = 0.2;

/// The option `r8.progress`.
fn option() -> Robj {
    unsafe { Robj::from_sexp(crate::rview::option(Rf_install(c"r8.progress".as_ptr()))) }
}

/// Whether the option `r8.progress` is `FALSE`, which turns the progress line
/// off.
fn off(option: &Robj) -> bool {
    option
        .as_logical_vector()
        .is_some_and(|v| v.len() == 1 && v[0].is_false())
}

/// The option `r8.progress`, checked: `NULL`, `FALSE`, or a list of the
/// functions `begin`, `update`, and `end`, and optionally the functions
/// `message` and `stages`. `Err` holds the refusal of any other value
/// (`not_progress_hook`).
pub(crate) fn hook() -> Result<std::result::Result<Robj, Robj>> {
    let hook = option();
    if hook.is_null() || off(&hook) {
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
    /// Whether the start line was written, or the progress line took its
    /// place.
    said: bool,
    /// Whether the map draws the progress line.
    drawn: bool,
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
    /// Whether the map may draw the progress line in place of its start line:
    /// a map of a typed function at `verbosity` 1 and above, without a hook,
    /// with the option `r8.progress` other than `FALSE`.
    drawable: bool,
    /// Whether another map was open at the map's start.
    nested: bool,
    /// The verbosity at which the map writes its lines: its own, capped by
    /// the verbosity of the map that encloses it ([`Open`]).
    verbosity: i32,
    /// The map's label, the typed function's name or the `calc()` value as
    /// written.
    label: String,
    /// The typed functions that the map calls, a list by qualified name.
    typed: Robj,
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

/// A map whose hook has begun and not ended, for R8's `progress_unwound()`.
struct Begun {
    /// The map's frame.
    frame: usize,
    /// The hook's `end` and its handle.
    end: Robj,
    handle: Robj,
    /// The hook's `stages`, where it takes the plan, or `NULL`.
    stages: Robj,
    /// The typed functions that the map calls, by qualified name.
    functions: Robj,
    /// Where a call failed by an error that R raised in place, the plan of
    /// the run, ended `failed`, or `None` where the hook takes no plan.
    failed: Option<Option<rtemis_r8::plan::Plan>>,
}

thread_local! {
    /// The maps whose hook has begun and not ended.
    static BEGUN: RefCell<Vec<Begun>> = const { RefCell::new(Vec::new()) };
}

/// The begun map of the frame `frame`, which the list forgets.
fn begun_of(frame: usize) -> Option<Begun> {
    BEGUN.with(|b| {
        let mut b = b.borrow_mut();
        b.iter()
            .rposition(|x| x.frame == frame)
            .map(|at| b.remove(at))
    })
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

thread_local! {
    /// The maps open, outermost first: each one's number and the verbosity
    /// at which it writes its lines. A map of a table opens in Rust
    /// ([`Open::push()`]), a map of a list or a vector in R
    /// (`r8_map_open()`).
    static OPEN: RefCell<Vec<(u64, i32)>> = const { RefCell::new(Vec::new()) };
    /// The number of the next map that opens.
    static NEXT_OPEN: std::cell::Cell<u64> = const { std::cell::Cell::new(0) };
}

/// Opens a map called at `verbosity`: its number, whether another map is
/// open, which makes it nested, and the verbosity at which it writes its
/// lines, its own capped by the enclosing map's.
fn open_map(verbosity: i32) -> (u64, bool, i32) {
    let id = NEXT_OPEN.get();
    NEXT_OPEN.set(id.wrapping_add(1));
    OPEN.with(|o| {
        let mut o = o.borrow_mut();
        let nested = !o.is_empty();
        let capped = o.last().map_or(verbosity, |(_, v)| verbosity.min(*v));
        o.push((id, capped));
        (id, nested, capped)
    })
}

/// Closes the map numbered `id`, and every map opened inside it that is
/// still open, which a map that left by a panic leaves.
fn close_map(id: u64) {
    OPEN.with(|o| {
        let mut o = o.borrow_mut();
        if let Some(at) = o.iter().rposition(|(i, _)| *i == id) {
            o.truncate(at);
        }
    });
}

/// A map of a table, open from its start to its end, at every verbosity: its
/// kind (outer or nested), fixed at its start, and the verbosity at which it
/// writes its lines. Its drop closes it; a jump of R out of the map is held
/// while the Rust frames return, so the map closes before the jump continues.
/// spec: R8/raven#summaries
pub(crate) struct Open {
    id: u64,
    nested: bool,
    verbosity: i32,
}

impl Open {
    /// Opens a map called at `verbosity`.
    pub(crate) fn push(verbosity: i32) -> Open {
        let (id, nested, verbosity) = open_map(verbosity);
        Open {
            id,
            nested,
            verbosity,
        }
    }
}

impl Drop for Open {
    fn drop(&mut self) {
        close_map(self.id);
    }
}

/// Opens a map of a list or a vector, whose calls R makes (R8's
/// `map_progress()`), called at `verbosity`.
///
/// @param verbosity Integer: The map's verbosity.
/// @return List: `id`, the map's number, which `r8_map_close()` takes;
///   `nested`, whether another map is open; and `verbosity`, the verbosity at
///   which it writes its lines, its own capped by the enclosing map's.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_map_open(verbosity: i32) -> List {
    let (id, nested, verbosity) = open_map(verbosity);
    list!(id = id as f64, nested = nested, verbosity = verbosity)
}

/// Closes the map of a list or a vector numbered `id` (`r8_map_open()`), from
/// the `on.exit()` of R8's `map_progress()`.
///
/// @param id Number: The map's number.
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_map_close(id: f64) {
    close_map(id as u64);
}

impl Progress {
    /// The progress of a map labeled `label`, open as `open`, whose typed
    /// functions are `typed`, a list by qualified name, on `threads` threads,
    /// from the frame `frame`; `hooked`: a map of a typed function, whose
    /// progress the hook `hook` takes. `None` where the map neither reports
    /// to the hook nor writes a line. A map whose hook takes its progress
    /// registers R8's `progress_unwound()` on the exit of `frame`.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn of_map(
        hook: Robj,
        hooked: bool,
        open: &Open,
        label: String,
        typed: &Robj,
        threads: u64,
        frame: SEXP,
    ) -> Result<Option<Progress>> {
        let functions: Vec<String> = typed
            .as_list()
            .and_then(|l| l.names().map(|n| n.map(str::to_string).collect()))
            .unwrap_or_default();
        let verbosity = open.verbosity;
        let drawable = hooked && verbosity >= 1 && hook.is_null();
        let hook = if off(&hook) { ().into() } else { hook };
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
            drawable,
            nested: open.nested,
            verbosity,
            label,
            typed: typed.clone(),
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
                drawn: false,
                done: 0,
                total: 0,
                columns: 0,
            }),
        }))
    }

    /// Marks the map failed by the error of a call that R raised in place,
    /// with `plan`, the plan of its run ended `failed` where the hook takes
    /// it, so that R8's `progress_unwound()` ends the begun hook `"failed"`
    /// once the frame's exit runs. Calls no R: the error's jump is held.
    pub(crate) fn failed_on_exit(&self, plan: Option<rtemis_r8::plan::Plan>) {
        let frame = self.frame as usize;
        BEGUN.with(|b| {
            if let Some(begun) = b.borrow_mut().iter_mut().rev().find(|x| x.frame == frame) {
                begun.failed = Some(plan);
            }
        });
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
    /// `map_line()`, which signals it and prints it under the command's
    /// throttle, by the map's kind; `wall` and `cpu`, the seconds of an end
    /// line, which a counted end line adds to the command's summary.
    fn say(
        &self,
        text: String,
        phase: &std::ffi::CStr,
        wall: f64,
        cpu: f64,
    ) -> std::result::Result<(), Reported> {
        let callers = crate::typed_calls::callers();
        let line = crate::rview::element(&callers, "say");
        let text = Robj::from(text);
        let phase = Robj::from(phase.to_str().unwrap_or("end"));
        let nested = Robj::from(self.nested);
        let (wall, cpu) = (Robj::from(wall), Robj::from(cpu));
        value_of(hook_call(
            unsafe { line.get() },
            &[
                (None, unsafe { text.get() }),
                (None, unsafe { phase.get() }),
                (None, unsafe { nested.get() }),
                (None, unsafe { wall.get() }),
                (None, unsafe { cpu.get() }),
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
    /// (`r8_inform()`) at the map's verbosity, under the command's throttle
    /// (`say()`). The condition of an error of the hook or of a message is
    /// `Err`.
    pub(crate) fn end(
        &self,
        status: &str,
        plan: Option<Robj>,
    ) -> std::result::Result<(), Reported> {
        let frame = self.frame as usize;
        if self.state.borrow().drawn {
            Draw::end(frame);
        }
        if let Some(Begun { end, handle, .. }) = begun_of(frame) {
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
            let level = Robj::from(self.verbosity);
            value_of(hook_call(
                unsafe { inform.get() },
                &[(None, unsafe { level.get() })],
            ))?;
            let cpu = cpu_now() - self.cpu;
            let text = map_end_text(wall, cpu, self.threads, &self.place, crate::message::HOST);
            self.say(text, c"end", wall, cpu)?;
        }
        Ok(())
    }
}

impl Report for Progress {
    /// At the first report after 0.2 s, calls the hook's `begin` and writes
    /// the start line, or draws the progress line in its place where the
    /// session draws; once begun, calls `update` with the calls done, or
    /// draws the line.
    fn report(&self, done: u64, total: u64, columns: usize) -> Reported {
        let (begun, said, drawn) = {
            let mut s = self.state.borrow_mut();
            s.done = done;
            s.total = total;
            s.columns = columns as u64;
            (s.handle.is_some(), s.said, s.drawn)
        };
        if drawn {
            Draw::update(self.frame as usize, done, total);
            return Reported::Done;
        }
        if !begun && !said && self.start.elapsed().as_secs_f64() < QUIET {
            return Reported::Done;
        }
        let run = || -> std::result::Result<(), Reported> {
            if self.hooked && !begun {
                let total = count(total);
                let label = Robj::from(self.label.as_str());
                let kind = Robj::from(MAP);
                let handle = value_of(hook_call(
                    unsafe { self.hook_fn("begin").get() },
                    &[
                        (None, unsafe { total.get() }),
                        (None, unsafe { label.get() }),
                        (None, unsafe { kind.get() }),
                    ],
                ))?;
                let begun = Begun {
                    frame: self.frame as usize,
                    end: self.hook_fn("end"),
                    handle: handle.clone(),
                    stages: if self.wants_plan() {
                        self.hook_fn("stages")
                    } else {
                        ().into()
                    },
                    functions: self.typed.clone(),
                    failed: None,
                };
                BEGUN.with(|b| b.borrow_mut().push(begun));
                self.state.borrow_mut().handle = Some(handle);
            }
            if self.talk && !said {
                self.state.borrow_mut().said = true;
                let console = if self.drawable { console_of_r()? } else { None };
                if let Some(console) = console {
                    self.state.borrow_mut().drawn = true;
                    Draw::begin(
                        self.frame as usize,
                        Level {
                            label: self.label.clone(),
                            kind: MAP.to_string(),
                            done,
                            total,
                            started: crate::bench::secs(self.start),
                        },
                        console,
                    );
                } else {
                    let text = map_start_text(
                        &self.label,
                        &self.size(),
                        &self.place,
                        crate::message::HOST,
                    );
                    self.say(text, c"start", 0.0, 0.0)?;
                }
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

impl Drop for Progress {
    /// Ends the map's level of the progress line where the map drew it: a
    /// jump of R out of the map is held while the Rust frames return, so the
    /// level ends before the jump continues.
    fn drop(&mut self) {
        if self.state.borrow().drawn {
            Draw::end(self.frame as usize);
        }
    }
}

/// The qualified name of `r8map()`, the kind of a map's level.
const MAP: &str = "R8::map";

/// The console that draws the progress line: whether it shows characters
/// outside ASCII, and the theme and the color depth of ANSI output, or
/// `None` for plain text.
pub(crate) struct Console {
    unicode: bool,
    style: Option<(Theme, ColorDepth)>,
}

/// The width and the characters of the console that R8's tests set
/// ([`r8_progress_force()`]): the session draws, in plain text.
#[derive(Clone, Copy)]
struct Forced {
    width: usize,
    unicode: bool,
}

/// The progress line of the open maps that draw, outermost first, each by the
/// frame of its call; the display width of the line shown, 0 where none; the
/// spinner's frame; and the console of the last map that began.
struct Drawn {
    levels: Vec<(usize, Level)>,
    shown: usize,
    frame: u64,
    unicode: bool,
    style: Option<(Theme, ColorDepth)>,
}

thread_local! {
    static DRAWN: RefCell<Drawn> = const {
        RefCell::new(Drawn {
            levels: Vec::new(),
            shown: 0,
            frame: 0,
            unicode: false,
            style: None,
        })
    };
    static FORCED: std::cell::Cell<Option<Forced>> = const { std::cell::Cell::new(None) };
}

/// The console of the session where it draws the progress line, from the
/// facts `facts` that R8's `progress_console()` gives: R's `interactive()`
/// and outside knitting; `None` where it does not. The console that R8's
/// tests set draws in every session.
fn console_of(facts: &Robj) -> Result<Option<Console>> {
    if let Some(f) = FORCED.get() {
        return Ok(Some(Console {
            unicode: f.unicode,
            style: None,
        }));
    }
    let fact = |name: &str| crate::rview::element(facts, name).as_bool() == Some(true);
    if !fact("interactive") || fact("knitting") {
        return Ok(None);
    }
    Ok(Some(Console {
        unicode: fact("unicode"),
        style: crate::message::style_of(&crate::rview::element(facts, "style"))?,
    }))
}

/// The console of the session where it draws the progress line, through R8's
/// `progress_console()`; the report of a failure or of a held jump.
fn console_of_r() -> std::result::Result<Option<Console>, Reported> {
    if FORCED.get().is_some() {
        return console_of(&().into()).map_err(|e| Reported::Failed(Robj::from(e.to_string())));
    }
    let callers = crate::typed_calls::callers();
    let f = crate::rview::element(&callers, "console");
    let facts = value_of(hook_call(unsafe { f.get() }, &[]))?;
    console_of(&facts).map_err(|e| Reported::Failed(Robj::from(e.to_string())))
}

/// The width of the progress line: the option `width`, the console's width,
/// less 1, since a line that wraps breaks the carriage return's redraw.
fn line_width() -> usize {
    if let Some(f) = FORCED.get() {
        return f.width;
    }
    let w = unsafe { Robj::from_sexp(crate::rview::option(Rf_install(c"width".as_ptr()))) };
    let w = w
        .as_integer()
        .map(f64::from)
        .or_else(|| w.as_real())
        .unwrap_or(80.0);
    (w as usize).saturating_sub(1).max(1)
}

/// Writes `text` to standard error, through R's `REprintf()`, which a sink of
/// R's messages takes.
fn write_err(text: &str) {
    let Ok(c) = std::ffi::CString::new(text) else {
        return;
    };
    unsafe { extendr_ffi::REprintf(c"%s".as_ptr(), c.as_ptr()) };
}

/// The progress line of the open maps that draw.
pub(crate) struct Draw;

impl Draw {
    /// Opens the level `level` of the map from the frame `key` on the console
    /// `console`, and draws the line.
    pub(crate) fn begin(key: usize, level: Level, console: Console) {
        DRAWN.with(|d| {
            let mut d = d.borrow_mut();
            d.levels.retain(|(k, _)| *k != key);
            d.levels.push((key, level));
            d.unicode = console.unicode;
            d.style = console.style;
        });
        Self::draw();
    }

    /// Sets the steps done and their total of the map from the frame `key`,
    /// and draws the line.
    pub(crate) fn update(key: usize, done: u64, total: u64) {
        let open = DRAWN.with(|d| {
            let mut d = d.borrow_mut();
            let at = d.levels.iter_mut().rev().find(|(k, _)| *k == key);
            at.map(|(_, l)| {
                l.done = done;
                l.total = total;
            })
            .is_some()
        });
        if open {
            Self::draw();
        }
    }

    /// Ends the level of the map from the frame `key` where it is open, and
    /// clears the line; a report of another open map draws it again.
    pub(crate) fn end(key: usize) {
        let open = DRAWN.with(|d| {
            let mut d = d.borrow_mut();
            let before = d.levels.len();
            d.levels.retain(|(k, _)| *k != key);
            d.levels.len() < before
        });
        if open {
            Self::clear();
        }
    }

    /// Clears the line shown, so that the next output starts at the start of
    /// an empty line.
    pub(crate) fn clear() {
        let shown = DRAWN.with(|d| std::mem::take(&mut d.borrow_mut().shown));
        if shown > 0 {
            write_err(&rtemis_r8::progress::clear(shown));
        }
    }

    /// Writes the line of the open maps over the line shown, and turns the
    /// spinner.
    fn draw() {
        let out = DRAWN.with(|d| {
            let mut d = d.borrow_mut();
            if d.levels.is_empty() {
                return None;
            }
            let levels: Vec<Level> = d.levels.iter().map(|(_, l)| l.clone()).collect();
            let text = rtemis_r8::progress::line_text(
                &levels,
                crate::bench::clock(),
                line_width(),
                d.unicode,
                d.frame,
            );
            let width = rtemis_r8::progress::width(&text);
            let line = match &d.style {
                Some((theme, depth)) => rtemis_r8::text::encode_ansi(&text, theme, *depth),
                None => rtemis_r8::text::encode_plain(&text),
            };
            let out = rtemis_r8::progress::redraw(&line, width, d.shown);
            d.shown = width;
            d.frame = d.frame.wrapping_add(1);
            Some(out)
        });
        if let Some(out) = out {
            write_err(&out);
        }
    }
}

/// Draws the progress line of the map over a list or a vector from the frame
/// `frame`, whose calls R makes (R8's `map_progress()`), at a report after
/// 0.2 s: its first report opens its level where the session draws, with the
/// facts `facts` of `progress_console()`, and each later report draws the
/// line. The session draws without a hook in the option `r8.progress`, and
/// where that option is not `FALSE`.
///
/// @param frame Environment: The frame of the map's call.
/// @param label Character: The name of the function mapped.
/// @param total Number: The calls.
/// @param done Number: The calls done.
/// @param elapsed Number: The seconds since the map's start.
/// @param facts List or `NULL`: `interactive`, `knitting`, `unicode`, and
///   `style`, at the first report; `NULL` at a later one.
/// @return Logical: Whether the map draws the line.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_progress_draw(
    frame: Robj,
    label: &str,
    total: f64,
    done: f64,
    elapsed: f64,
    facts: Robj,
) -> Result<bool> {
    let key = unsafe { frame.get() } as usize;
    let (total, done) = (total.max(0.0) as u64, done.max(0.0) as u64);
    let open = DRAWN.with(|d| d.borrow().levels.iter().any(|(k, _)| *k == key));
    if open {
        Draw::update(key, done, total);
        return Ok(true);
    }
    if facts.is_null() || !option().is_null() {
        return Ok(false);
    }
    let Some(console) = console_of(&facts)? else {
        return Ok(false);
    };
    Draw::begin(
        key,
        Level {
            label: label.to_string(),
            kind: MAP.to_string(),
            done,
            total,
            started: crate::bench::clock() - elapsed.max(0.0),
        },
        console,
    );
    Ok(true)
}

/// Ends the level of the progress line of the map from the frame `frame`, and
/// clears the line.
///
/// @param frame Environment: The frame of the map's call.
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_progress_end(frame: Robj) {
    Draw::end(unsafe { frame.get() } as usize);
}

/// Clears the progress line shown, so that a message of R8 starts at the start
/// of an empty line.
///
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_progress_clear() {
    Draw::clear();
}

/// Sets the console of R8's tests, in which every session draws the progress
/// line, in plain text, `width` columns wide; `NULL` unsets it.
///
/// @param width Integer or `NULL`: The line's width.
/// @param unicode Logical: Whether the line shows characters outside ASCII.
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_progress_force(width: Robj, unicode: bool) {
    let width = width
        .as_integer()
        .map(f64::from)
        .or_else(|| width.as_real())
        .map(|w| w.max(1.0) as usize);
    FORCED.set(width.map(|width| Forced { width, unicode }));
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
/// it forgets: R8's `progress_unwound()` calls its `stages` with the plan,
/// where given, then its `end` with the status.
///
/// @param frame Environment: The frame of the map's call.
/// @return `NULL`, or a list of `end`, the hook's function, `handle`, and
///   `status`, `"failed"` where a call failed by an error that R raised in
///   place and `"aborted"` for another jump; for a failure whose plan the
///   hook takes, also `stages`, the hook's function, and `nodes`, `call`,
///   and `functions`, from which R8's `plan_of()` makes the plan.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_progress_unwound(frame: Robj) -> Result<Robj> {
    let key = unsafe { frame.get() } as usize;
    let Some(begun) = begun_of(key) else {
        return Ok(().into());
    };
    let status = if begun.failed.is_some() {
        "failed"
    } else {
        "aborted"
    };
    let Some(Some(plan)) = begun.failed else {
        return Ok(list!(end = begun.end, handle = begun.handle, status = status).into());
    };
    let nodes = crate::irser::to_r(&plan.nodes).map_err(|e| Error::Other(e.to_string()))?;
    let call = unsafe { crate::bench::caller_call(frame.get(), 2) };
    Ok(list!(
        end = begun.end,
        handle = begun.handle,
        status = status,
        stages = begun.stages,
        nodes = nodes,
        call = call,
        functions = begun.functions
    )
    .into())
}

extendr_module! {
    mod progress;
    fn r8_map_open;
    fn r8_map_close;
    fn r8_progress_unwound;
    fn r8_progress_draw;
    fn r8_progress_end;
    fn r8_progress_clear;
    fn r8_progress_force;
}
