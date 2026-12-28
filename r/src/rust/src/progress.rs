//! The progress of a map over a table's columns, whose calls R8's Rust makes
//! (`crate::table::map`), and of a map over the items of a list or a vector,
//! whose calls R makes ([`Items`]): the hook of the option `r8.progress`,
//! which a host draws, and the start and end lines of a long map at
//! `verbosity` 1 and above, in the words of `rtemis_r8::message`.
//!
//! A map reads the option once ([`hook()`]). The calls of its typed functions
//! report at the points of `rtemis_r8::progress::Stride`, which
//! `crate::typed_calls::RFunctions` counts for a table, and R's loop for a
//! list, which calls the binding at a point alone ([`r8_items_report()`]). The
//! first report after 0.2 s calls the hook's `begin(total, label, kind)` and
//! writes the start line, and each report once begun calls `update(handle,
//! current)`. The map's end calls `update` with the total where it completes,
//! `stages(handle, plan)` where the hook has `stages`, and `end(handle,
//! status)`, `"completed"` or `"failed"`; the end line follows a map that
//! completes after 0.2 s. A map whose frame R leaves by a jump, such as the
//! user's interrupt or an exiting handler, ends `"aborted"`. A map of a list
//! ends at the exit of its frame at every status ([`r8_items_end()`]), with the
//! plan of its run at each. A map of a table registers R8's
//! `progress_unwound()` on the exit of its frame ([`r8_progress_unwound()`]).
//! The error of a call whose body is R code, which R raises while the body's
//! frames are on the stack, leaves the frame by a jump too: the map then ends
//! `"failed"` there, after `stages` with the plan of the run, whose failed call
//! is that call ([`Progress::failed_on_exit()`]).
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
//! level at the exit of its frame ([`r8_items_end()`]).

use std::cell::RefCell;
use std::time::Instant;

use extendr_api::Result;
use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_ffi::{
    R_BaseEnv, R_NilValue, Rf_findFun, Rf_install, Rf_lcons, Rf_protect, Rf_unprotect, SET_TAG,
};
use rtemis_r8::diagnostic::progress::Progress as Line;
use rtemis_r8::message::{Body, Path, Place, Size, map_end_text, map_start_text};
use rtemis_r8::progress::{Level, QUIET, Stride};
use rtemis_r8::text::{ColorDepth, Theme};

use crate::rust_stored::{Called, eval_holding_jump};
use crate::typed_calls::{Report, Reported};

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

/// The label of a map, which its lines, the hook's `begin`, and its plan
/// take: a typed function's qualified name, or a `calc()` value's expression,
/// the R list of its IR, an element of the call's argument `f`, printed only
/// where one of them takes it.
#[derive(Clone)]
pub(crate) enum Label {
    Name(String),
    Calc(SEXP),
}

impl Label {
    /// The text of the label: the name, or `calc(<expression>)` as written.
    pub(crate) fn text(&self) -> Result<String> {
        match self {
            Label::Name(name) => Ok(name.clone()),
            Label::Calc(expr) => Ok(rtemis_r8::message::calc_label(&crate::format::expr_text(
                *expr,
            )?)),
        }
    }
}

/// The progress of a map over a table's columns, whose calls Rust makes, or
/// over the items of a list or a vector, whose calls R makes ([`Items`]).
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
    /// The map's label.
    label: Label,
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
    cpu: Option<f64>,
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

/// The user and system CPU time of R's process, in seconds; `None` where the
/// operating system gives none.
fn cpu_now() -> Option<f64> {
    rtemis_r8::resources::cpu_time()
}

/// The call of R8's `hook_call()` of the function `f` with the arguments
/// `args`, by position: the value of `f`, or the report of its error, the
/// condition, or of the jump held ([`value_of()`]). A call or a symbol among
/// the arguments is passed quoted, as a value: R would evaluate it.
fn hook_call(f: &Robj, args: &[&Robj]) -> std::result::Result<Robj, Reported> {
    let callers = crate::typed_calls::callers();
    let call_fn = crate::rview::element(&callers, "hook");
    if !call_fn.is_function() {
        return value_of(Called::Failed("R8 registered no hook_call()".to_string()));
    }
    let call = unsafe {
        let quote = Rf_findFun(Rf_install(c"quote".as_ptr()), R_BaseEnv);
        let mut tail = R_NilValue;
        let mut n = 0;
        for v in args.iter().rev().map(|v| v.get()) {
            let v = match crate::rview::sexptype(v) {
                extendr_ffi::SEXPTYPE::LANGSXP | extendr_ffi::SEXPTYPE::SYMSXP => {
                    let quoted = Rf_protect(Rf_lcons(v, R_NilValue));
                    n += 2;
                    Rf_protect(Rf_lcons(quote, quoted))
                }
                _ => v,
            };
            tail = Rf_protect(Rf_lcons(v, tail));
            n += 1;
        }
        tail = Rf_protect(Rf_lcons(f.get(), tail));
        let call = Rf_protect(Rf_lcons(call_fn.get(), tail));
        let out = Robj::from_sexp(call);
        Rf_unprotect(n + 2);
        out
    };
    value_of(eval_holding_jump(unsafe { call.get() }, unsafe {
        extendr_ffi::R_GlobalEnv
    }))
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
    /// at which it writes its lines ([`Open::push()`]).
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

/// The numbers of open maps and of maps that the progress line shows.
#[derive(Clone, Copy)]
pub(crate) struct Maps {
    open: usize,
    drawn: usize,
}

impl Maps {
    /// The numbers of the maps that run.
    pub(crate) fn now() -> Maps {
        Maps {
            open: OPEN.with(|o| o.borrow().len()),
            drawn: DRAWN.with(|d| d.borrow().levels.len()),
        }
    }

    /// Closes the maps that a jump of R left, those above these numbers. The
    /// next output of R8 clears the line shown. Calls no R.
    pub(crate) fn cut(self) {
        OPEN.with(|o| o.borrow_mut().truncate(self.open));
        DRAWN.with(|d| d.borrow_mut().levels.truncate(self.drawn));
    }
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

/// A map, open from its start to its end, at every verbosity: its kind (outer
/// or nested), fixed at its start, and the verbosity at which it writes its
/// lines. Its drop closes it. A jump of R out of a map of a table is held while
/// the Rust frames return, so the map closes before the jump continues; a map
/// of a list or a vector closes at the exit of its frame (`r8_items_end()`).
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
        label: Label,
        typed: &Robj,
        threads: u64,
        frame: SEXP,
    ) -> Result<Option<Progress>> {
        let progress = Self::new(hook, hooked, open, label, typed, Path::Rust, threads, frame);
        if progress.as_ref().is_some_and(|p| p.hooked) {
            unwound_on_exit(frame)?;
        }
        Ok(progress)
    }

    /// The progress of a map of the typed function `f`, of the qualified name
    /// `name`, over the items of a list or a vector, open as `open`, whose
    /// calls R makes on its one thread from the frame `frame`; `None` as for
    /// [`Progress::of_map()`]. The exit of the frame ends it at every status
    /// (`r8_items_end()`).
    fn of_items(hook: Robj, open: &Open, name: &str, f: &Robj, frame: SEXP) -> Option<Progress> {
        let label = Label::Name(name.to_string());
        let typed = List::from_pairs([(name, f.clone())]).into();
        Self::new(hook, true, open, label, &typed, Path::Host, 1, frame)
    }

    /// The progress of a map whose calls the code of `path` makes, as
    /// [`Progress::of_map()`] describes the others.
    #[allow(clippy::too_many_arguments)]
    fn new(
        hook: Robj,
        hooked: bool,
        open: &Open,
        label: Label,
        typed: &Robj,
        path: Path,
        threads: u64,
        frame: SEXP,
    ) -> Option<Progress> {
        let verbosity = open.verbosity;
        let drawable = hooked && verbosity >= 1 && hook.is_null();
        let hook = if off(&hook) { ().into() } else { hook };
        let hooked = hooked && !hook.is_null();
        let talk = verbosity >= 1
            && (hook.is_null() || crate::rview::element(&hook, "message").is_function());
        if !hooked && !talk {
            return None;
        }
        let functions: Vec<String> = typed
            .as_list()
            .and_then(|l| l.names().map(|n| n.map(str::to_string).collect()))
            .unwrap_or_default();
        Some(Progress {
            hook,
            hooked,
            talk,
            drawable,
            nested: open.nested,
            verbosity,
            label,
            typed: typed.clone(),
            place: Place {
                path,
                bodies: functions
                    .into_iter()
                    .map(|function| Body {
                        in_rust: crate::message::in_rust(&function),
                        function,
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
        })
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

    /// Whether the hook's `begin` has given its handle.
    fn has_begun(&self) -> bool {
        self.state.borrow().handle.is_some()
    }

    /// The hook's function `name`.
    fn hook_fn(&self, name: &str) -> Robj {
        crate::rview::element(&self.hook, name)
    }

    /// Writes the line `text` of the kind `line`, `map_started` or
    /// `map_completed`, through R8's `map_line()`, which signals its record and
    /// gives it to the hook's `message` or prints it under the command's
    /// throttle, by the map's kind; `wall` and `cpu`, the seconds of an end
    /// line, which a counted end line adds to the command's summary.
    fn say(
        &self,
        line: Line,
        text: String,
        wall: f64,
        cpu: Option<f64>,
    ) -> std::result::Result<(), Reported> {
        let callers = crate::typed_calls::callers();
        let say = crate::rview::element(&callers, "say");
        let phase = Robj::from(line.phase());
        let record = Robj::from(crate::message::progress(line, text));
        let nested = Robj::from(self.nested);
        let (wall, cpu) = (
            Robj::from(wall),
            Robj::from(cpu.map_or(Rfloat::na(), Rfloat::from)),
        );
        hook_call(&say, &[&record, &phase, &nested, &wall, &cpu, &self.hook]).map(|_| ())
    }

    /// The size of the map at a report: its columns, groups, and calls, or its
    /// items and calls.
    fn size(&self) -> Size {
        let s = self.state.borrow();
        if self.place.path == Path::Host {
            return Size {
                items: Some(s.total),
                calls: Some(s.total),
                ..Size::default()
            };
        }
        let columns = s.columns;
        Size {
            columns: Some(columns),
            groups: (columns > 0).then(|| s.total / columns),
            items: None,
            calls: (columns > 0).then_some(s.total),
        }
    }

    /// Ends the map's progress with `status`, `"completed"`, `"failed"`, or
    /// `"aborted"`, the last of a map of a list or a vector alone:
    /// `update` with the total where it completes, `stages` with `plan`, an
    /// `r8_plan`, where the hook takes it, and `end`; then the end line of a
    /// map that completes after 0.2 s, after the message of a table's call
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
                hook_call(&self.hook_fn("update"), &[&handle, &total])?;
            }
            if let Some(plan) = plan.filter(|_| self.wants_plan()) {
                hook_call(&self.hook_fn("stages"), &[&handle, &plan])?;
            }
            let status = Robj::from(status);
            hook_call(&end, &[&handle, &status])?;
        }
        let wall = self.start.elapsed().as_secs_f64();
        if self.talk && status == "completed" && wall >= QUIET.as_secs_f64() {
            if self.place.path == Path::Rust {
                let callers = crate::typed_calls::callers();
                let inform = crate::rview::element(&callers, "inform");
                let level = Robj::from(self.verbosity);
                hook_call(&inform, &[&level])?;
            }
            let cpu = cpu_now().zip(self.cpu).map(|(now, start)| now - start);
            let text = map_end_text(wall, cpu, self.threads, &self.place, crate::message::HOST);
            self.say(Line::MapCompleted, text, wall, cpu)?;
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
        if !begun && !said && self.start.elapsed() < QUIET {
            return Reported::Done;
        }
        let label = || self.label.text().map_err(failed);
        let run = || -> std::result::Result<(), Reported> {
            if self.hooked && !begun {
                let total = count(total);
                let label = Robj::from(label()?);
                let kind = Robj::from(MAP);
                let handle = hook_call(&self.hook_fn("begin"), &[&total, &label, &kind])?;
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
                            label: label()?,
                            kind: MAP.to_string(),
                            done,
                            total,
                            started: crate::bench::secs(self.start),
                        },
                        console,
                    );
                } else {
                    let text =
                        map_start_text(&label()?, &self.size(), &self.place, crate::message::HOST);
                    self.say(Line::MapStarted, text, 0.0, Some(0.0))?;
                }
            }
            let handle = self.state.borrow().handle.clone();
            if let Some(handle) = handle {
                let current = count(done);
                hook_call(&self.hook_fn("update"), &[&handle, &current])?;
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
    /// Ends the map's level of the progress line where the map drew it and did
    /// not end it: a jump of R out of a map of a table is held while the Rust
    /// frames return, so the level ends before the jump continues.
    fn drop(&mut self) {
        if self.state.borrow().drawn {
            Draw::end(self.frame as usize);
        }
    }
}

/// A map over the items of a list or a vector from its start to the exit of
/// its frame, whose calls R makes (R8's `map_items()`): its progress, `None`
/// where it neither reports to a hook nor writes a line; the points of its
/// count; its items; and its place among the open maps.
struct Items {
    progress: Option<Progress>,
    stride: RefCell<Stride>,
    total: u64,
    open: Open,
}

/// The external pointer to a map over items, `None` once the map has ended.
type ItemsHandle = ExternalPtr<RefCell<Option<Items>>>;

/// Opens a map over the items of a list or a vector, whose calls R makes: the
/// option `r8.progress`, read once, and the map's place among the open maps
/// (`Open`).
///
/// @param name Character: The typed function's qualified name.
/// @param f Function: The typed function.
/// @param total Number: The items.
/// @param verbosity Integer: The call's verbosity.
/// @param frame Environment: The frame of the map's method, whose exit calls
///   `r8_items_end()`.
/// @return List: `handle`, an external pointer to the map; `next_at`, the item
///   from 1 after which R calls `r8_items_report()`, `Inf` where the map
///   reports nothing; and `stages`, whether the hook takes the plan of the
///   run. The refusal `not_progress_hook` of another value of the option.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_items_progress(name: &str, f: Robj, total: f64, verbosity: i32, frame: Robj) -> Result<Robj> {
    let hook = match hook()? {
        Ok(hook) => hook,
        Err(refused) => return Ok(refused),
    };
    let open = Open::push(verbosity);
    let progress = Progress::of_items(hook, &open, name, &f, unsafe { frame.get() });
    let next_at = if progress.is_some() {
        1.0
    } else {
        f64::INFINITY
    };
    let stages = progress.as_ref().is_some_and(Progress::wants_plan);
    let handle = ItemsHandle::new(RefCell::new(Some(Items {
        progress,
        stride: RefCell::new(Stride::new()),
        total: total.max(0.0) as u64,
        open,
    })));
    Ok(list!(handle = handle, next_at = next_at, stages = stages).into())
}

/// Counts the items done at a point of the count of a map over items
/// (`rtemis_r8::progress::Stride`), which reports them where 0.05 s have
/// passed since the last report (`Progress`). A jump of R out of the hook or
/// of a line's handler continues from here.
///
/// @param handle The external pointer of `r8_items_progress()`.
/// @param done Number: The items done.
/// @return Number: The item from 1 after which R calls the routine again; or
///   the refusal of class `r8_refused` that holds the condition of an error of
///   the hook, `hook`, which R's `table_result()` raises.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_items_report(handle: Robj, done: f64) -> Result<Robj> {
    crate::interrupt::interruptible_if(false, || {
        let handle = ItemsHandle::try_from(handle)?;
        let items = handle.borrow();
        let Some((items, progress)) = items
            .as_ref()
            .and_then(|items| Some((items, items.progress.as_ref()?)))
        else {
            return Ok(f64::INFINITY.into());
        };
        let count = done.max(0.0) as u64;
        let reports = items.stride.borrow_mut().advance_to(count);
        if reports {
            match progress.report(count, items.total, 0) {
                Reported::Done => {}
                reported => return Ok(outcome_of(reported).unwrap_or_else(|refused| refused)),
            }
        }
        let ahead = items.stride.borrow().remaining(count);
        Ok((done + ahead as f64).into())
    })
}

/// Ends a map over items at the exit of its frame, whatever its status: closes
/// it among the open maps, then ends its progress (`Progress::end()`), with
/// the plan of its run where the hook has begun and takes it.
///
/// @param handle The external pointer of `r8_items_progress()`.
/// @param status Character \{"completed", "failed", "aborted"\}: How the map
///   ended.
/// @param plan List or `NULL`: `nodes`, `call`, and `functions` of the run's
///   plan (`r8_items_plan_end()`).
/// @return `NULL`, or the refusal that holds the condition of an error of the
///   hook, as `r8_items_report()` gives it.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_items_end(handle: Robj, status: &str, plan: Robj) -> Result<Robj> {
    crate::interrupt::interruptible_if(false, || {
        let ended = ItemsHandle::try_from(handle)?.take();
        let Some(Items { progress, open, .. }) = ended else {
            return Ok(().into());
        };
        drop(open);
        let Some(progress) = progress else {
            return Ok(().into());
        };
        let part = |name: &str| crate::rview::element(&plan, name);
        let takes_plan = progress.has_begun() && progress.wants_plan() && !plan.is_null();
        let ended = if takes_plan {
            plan_of(part("nodes"), part("call"), part("functions"))
                .and_then(|plan| progress.end(status, Some(plan)))
        } else {
            progress.end(status, None)
        };
        Ok(match ended {
            Ok(()) => ().into(),
            Err(reported) => outcome_of(reported).unwrap_or_else(|refused| refused),
        })
    })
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

/// The line of a long read of a file, which R's console shows and its end takes away.
pub(crate) struct ReadShown<'p> {
    line: rtemis_r8::progress::ReadLine<'p>,
    is_drawn: bool,
    /// The display width of the line shown.
    width: usize,
}

impl<'p> ReadShown<'p> {
    /// The line of a read of `path`, of `size` bytes where they are known. It is drawn where
    /// the progress line of a map is: in the console of the facts `facts`
    /// ([`console_of()`]), unless the option `r8.progress` is `FALSE`, and where `facts` is
    /// not `NULL`, which a call at `verbosity` 0 gives.
    pub(crate) fn new(path: &'p str, size: Option<u64>, facts: &Robj) -> Result<ReadShown<'p>> {
        Ok(ReadShown {
            line: rtemis_r8::progress::ReadLine::new(path, size, Instant::now()),
            is_drawn: !facts.is_null() && !off(&option()) && console_of(facts)?.is_some(),
            width: 0,
        })
    }

    /// Counts `bytes` more.
    pub(crate) fn add(&mut self, bytes: u64) {
        if let Some(line) = self.line.add(bytes, Instant::now())
            && self.is_drawn
        {
            let width = line.chars().count();
            write_err(&rtemis_r8::progress::redraw(&line, width, self.width));
            self.width = width;
        }
    }
}

impl Drop for ReadShown<'_> {
    fn drop(&mut self) {
        if self.width > 0 {
            write_err(&rtemis_r8::progress::clear(self.width));
        }
    }
}

/// The console of the session where it draws the progress line, through R8's
/// `progress_console()`; the report of a failure or of a held jump.
fn console_of_r() -> std::result::Result<Option<Console>, Reported> {
    if FORCED.get().is_some() {
        return console_of(&().into()).map_err(failed);
    }
    let callers = crate::typed_calls::callers();
    let f = crate::rview::element(&callers, "console");
    let facts = hook_call(&f, &[])?;
    console_of(&facts).map_err(failed)
}

/// The report of the error `e` of R8's Rust, by its text.
fn failed(e: Error) -> Reported {
    Reported::Failed(Robj::from(e.to_string()))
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
    hook_call(&plan, &[&nodes, &call, &functions])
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
    fn r8_items_progress;
    fn r8_items_report;
    fn r8_items_end;
    fn r8_progress_unwound;
    fn r8_progress_clear;
    fn r8_progress_force;
}
