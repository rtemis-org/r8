//! The caller's expressions of the arguments of the call that a body of R8
//! runs, read only when a refusal is written, so that a suggestion writes the
//! call as the caller wrote it: `r8set(dat, ...)` for `r8set(x, ...)`.
//!
//! [`Frame`] holds the frame of the R function whose body runs
//! ([`current_frame()`] as the body starts); [`argument()`] reads it only
//! while it is the current frame, so a refusal written in another function's
//! frame, such as an R function that a rule calls, keeps the parameters'
//! names.
//!
//! spec: R8/cleanup#the-calls-of-suggestions

use std::borrow::Cow;
use std::cell::RefCell;
use std::collections::HashMap;
use std::sync::atomic::{AtomicPtr, Ordering};

use extendr_api::Result;
use extendr_api::prelude::*;
use extendr_ffi::{CAR, CDR, R_MissingArg, R_NilValue, SEXP, SEXPTYPE};
use rtemis_r8::diagnostic::call::{CallExpr, caller_code, data_object, member, variable};
use rtemis_r8::diagnostic::{Diagnostic, Suggestion};
use rtemis_r8::ir::FieldType;
use rtemis_r8::problem::r::r_member_object;
use rtemis_r8::problem::{RSyntax, Segment};
use rtemis_r8::table::part::Stated;
use rtemis_r8::validate::ValueError;

use crate::fieldtype::symbol_name;
use crate::rview::{attr, is_null, sexptype, string_elt, sym_class, sym_names, xlen};

static CURRENT_FRAME: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());

/// Receives the function of `frame.c` from `R_init_R8()`.
///
/// # Safety
///
/// `current` is `r8_current_frame()`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_set_frame_function(current: *mut ()) {
    CURRENT_FRAME.store(current, Ordering::Release);
}

/// The frame of the R function that called the compiled code that runs, or the
/// global environment without one (`r8_current_frame()`).
pub(crate) fn current_frame() -> SEXP {
    let f = CURRENT_FRAME.load(Ordering::Acquire);
    // `R_init_R8()` sets it as R loads R8.
    assert!(!f.is_null());
    let f: unsafe extern "C" fn() -> SEXP = unsafe { std::mem::transmute(f) };
    unsafe { f() }
}

thread_local! {
    static FRAMES: RefCell<Held<SEXP>> = const { RefCell::new(Held(Vec::new())) };
}

/// The most frames that [`FRAMES`] holds; past it, [`Held::enter`] removes
/// the older half, so that the frames that jumps leave do not accumulate over
/// a session. A refusal of a body whose frame is removed names its
/// parameters, as a refusal outside a body does.
const HELD: usize = 1024;

/// The frames of the bodies that run, the latest last.
struct Held<T>(Vec<T>);

impl<T: Copy + PartialEq> Held<T> {
    /// Holds `frame` -> its position, which [`Held::leave`] takes.
    fn enter(&mut self, frame: T) -> usize {
        if self.0.len() >= HELD {
            self.0.drain(..HELD / 2);
        }
        self.0.push(frame);
        self.0.len() - 1
    }

    /// Removes the frame at `at` and every frame held after it.
    fn leave(&mut self, at: usize) {
        self.0.truncate(at.min(self.0.len()));
    }

    /// Whether `frame` is held.
    fn holds(&self, frame: T) -> bool {
        self.0.iter().rev().any(|&held| held == frame)
    }
}

/// The guard of the frame of a body that runs, held from [`Frame::enter`] to
/// its drop, which removes it and every frame held after it. A frame is valid
/// only while its call runs, and is read only when a refusal is written and
/// only while it equals [`current_frame()`] ([`current()`]). A jump out of a
/// body by `longjmp`, such as an interrupt or an error of R's API inside the
/// body, skips the drop and leaves the frame of the ended call held until the
/// drop of the body that called it; that rule keeps it unread, since a body
/// that catches the jump, such as a map that catches an error of the function
/// it calls, finds its own frame below it, and a refusal outside a body is
/// written in a frame of a call that still runs. Where the collector has
/// freed an ended frame and R gives its address to a new frame, a refusal
/// written outside a body in that new frame reads that frame's own
/// arguments.
/// spec: R8/cleanup#the-calls-of-suggestions
pub(crate) struct Frame(usize);

impl Frame {
    /// The current frame -> the guard that holds it for the body that starts.
    pub(crate) fn enter() -> Frame {
        Frame(FRAMES.with(|f| f.borrow_mut().enter(current_frame())))
    }
}

impl Drop for Frame {
    fn drop(&mut self) {
        FRAMES.with(|f| f.borrow_mut().leave(self.0));
    }
}

/// The frame of the body that runs, where it is the current frame: a held
/// frame that equals [`current_frame()`].
fn current() -> Option<SEXP> {
    let env = current_frame();
    FRAMES.with(|f| f.borrow().holds(env)).then_some(env)
}

/// The user's call, where a function of R8 called the function whose body
/// runs, such as `r8set_types(dat, ...)`, which sets its columns by `r8set()`:
/// the list `name`, the function's qualified name, and `call`, the call with
/// each argument named, as R's `outer_call()` gives it; `None` where the user
/// called the function itself.
/// spec: R8/cleanup#the-calls-of-suggestions
fn outer() -> Option<List> {
    let call = Language::from_values([Symbol::from_string("outer_call")]);
    // `as_list()` reads `NULL` as an empty list.
    crate::params::try_eval(unsafe { call.get() }, current()?)?
        .as_list()
        .filter(|l| !l.is_empty())
}

/// The problems `errors` of columns of the types `types` with the suggestions
/// of the core's `with_stated_types()` in the user's call: of `own`, the
/// function whose body runs, or of the function of R8 that called it, with
/// its argument `types`, or with its argument `type` where the user wrote it as
/// a `type_table()`; in words that name the argument for any other call.
/// spec: R8/cleanup#the-calls-of-suggestions
pub(crate) fn with_stated_types(
    own: Option<&str>,
    errors: &[ValueError],
    types: &HashMap<String, FieldType>,
) -> Vec<ValueError> {
    let outer = outer();
    let name = outer
        .as_ref()
        .and_then(|o| o.dollar("name").ok()?.as_str().map(str::to_string));
    let has = |k: &str| outer.as_ref().is_some_and(|o| given(o, k).is_some());
    let at = match (&outer, name.as_deref()) {
        (None, _) => own.map_or(Stated::Nowhere, Stated::Types),
        (_, Some(f)) if has("x") && has("types") => Stated::Types(f),
        (_, Some(function)) if has("file") && has("type") => match corrected_type(errors) {
            Some(ty) => Stated::TableType { function, ty },
            None => Stated::Argument("type"),
        },
        _ if has("types") => Stated::Argument("types"),
        _ if has("type") => Stated::Argument("type"),
        _ => Stated::Nowhere,
    };
    rtemis_r8::table::part::with_stated_types(&at, errors, types, &stated_type, &RSyntax)
}

/// The argument `name` of the call that `outer()` gives.
fn given(outer: &List, name: &str) -> Option<Robj> {
    let call = outer.dollar("call").ok()?;
    let arguments = crate::params::pairs(unsafe { CDR(call.get()) });
    let (_, x) = arguments.into_iter().find(|(k, _)| k == name)?;
    Some(unsafe { Robj::from_sexp(x) })
}

/// `name`, a parameter of the function whose body runs -> the caller's
/// expression of its argument as [`expression()`] reads it, or `None` where
/// no body runs in the current frame, `name` is no parameter, or its argument
/// is missing. A data object within the expression, such as the table of
/// `r8sort(<table>, "v")` in a call that `bquote()` builds, is written by the
/// parameter's name, `r8sort(x, "v")`, and so is a call whose function is such
/// an object.
/// spec: R8/cleanup#the-calls-of-suggestions
pub(crate) fn argument(name: &str) -> Option<CallExpr> {
    let e = language(name)?;
    if of_object(unsafe { e.get() }) {
        return None;
    }
    let e = without_data(&e, &|_| name.to_string(), &of_object).ok()?;
    expression(unsafe { e.get() })
}

/// Whether the value `x` of an expression is a data object, which its text
/// leaves out: any value but an atomic vector without a class, and under
/// `options(r8.show_values = FALSE)` a vector that no literal of R's code
/// gives, one with names or of another length than one.
fn is_data(x: SEXP) -> bool {
    match sexptype(x) {
        SEXPTYPE::NILSXP | SEXPTYPE::SYMSXP | SEXPTYPE::LANGSXP => false,
        SEXPTYPE::LGLSXP
        | SEXPTYPE::INTSXP
        | SEXPTYPE::REALSXP
        | SEXPTYPE::CPLXSXP
        | SEXPTYPE::STRSXP
        | SEXPTYPE::RAWSXP => {
            let named = !is_null(attr(x, sym_names()));
            !is_null(attr(x, sym_class()))
                || ((named || xlen(x) != 1) && crate::rview::hides_values())
        }
        _ => true,
    }
}

/// Whether `x` is a call whose function is an object, which has no name to
/// write.
fn of_object(x: SEXP) -> bool {
    sexptype(x) == SEXPTYPE::LANGSXP && is_data(unsafe { CAR(x) })
}

/// Whether the call `x` holds a data object ([`is_data()`]). Of `function(...)`
/// the body alone is read, since R's parser puts its formals and its source
/// reference in the call.
fn holds_data(x: SEXP) -> bool {
    (crate::params::pairs(x).into_iter().enumerate())
        .filter(|(i, _)| is_read(x, *i))
        .any(|(_, (_, e))| is_data(e) || (sexptype(e) == SEXPTYPE::LANGSXP && holds_data(e)))
}

/// Whether [`holds_data()`] reads the element `i` of the call `x`.
fn is_read(x: SEXP, i: usize) -> bool {
    i == 2 || !is_symbol(unsafe { CAR(x) }, "function")
}

/// `(expression, value -> name, call -> bool) -> expression`: the call `x`
/// with the name that `name` gives in place of each data object that it holds
/// ([`is_data()`]) and of each call within it that `whole` names; any other
/// `x` as it is.
/// spec: R8/class-system#values-withheld
fn without_data(
    x: &Robj,
    name: &dyn Fn(SEXP) -> String,
    whole: &dyn Fn(SEXP) -> bool,
) -> Result<Robj> {
    let call = unsafe { x.get() };
    if sexptype(call) != SEXPTYPE::LANGSXP || !holds_data(call) {
        return Ok(x.clone());
    }
    let pairs = crate::params::pairs(call).into_iter().enumerate();
    let parts = pairs.map(|(i, (tag, e))| {
        let part = unsafe { Robj::from_sexp(e) };
        let part = match is_read(call, i) {
            true if is_data(e) || whole(e) => Symbol::from_string(name(e)).into(),
            true => without_data(&part, name, whole)?,
            false => part,
        };
        Ok((tag, part))
    });
    call!(
        "as.call",
        List::from_pairs(parts.collect::<Result<Vec<_>>>()?)
    )
}

/// `expression -> expression`: the argument `x` of a call as a message writes
/// it: a name and a call as they are, with `<class>` in place of each data
/// object, such as `<data.frame>` in a call that `do.call()` builds. Under
/// `options(r8.show_values = FALSE)` every value that is the argument itself
/// is written so.
/// spec: R8/class-system#values-withheld
///
/// @param x The argument's expression.
/// @return A name or a call, or the value itself where a message shows it.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_written_argument(x: Robj) -> Result<Robj> {
    let class = |e: SEXP| {
        let class = call!("class", unsafe { Robj::from_sexp(e) });
        let first = class
            .ok()
            .and_then(|c| c.as_str_iter()?.next().map(str::to_string));
        data_object(first.as_deref().unwrap_or("object"))
    };
    let e = unsafe { x.get() };
    let value = !matches!(
        sexptype(e),
        SEXPTYPE::SYMSXP | SEXPTYPE::LANGSXP | SEXPTYPE::NILSXP
    );
    if is_data(e) || (value && crate::rview::hides_values()) {
        return Ok(Symbol::from_string(class(e)).into());
    }
    without_data(&x, &class, &|_| false)
}

extendr_module! {
    mod caller;
    fn r8_written_argument;
}

/// The constructors of a column's type, each of which takes `na`.
const COLUMN_CONSTRUCTORS: [&str; 10] = [
    "type_logical",
    "type_integer",
    "type_double",
    "type_character",
    "type_date",
    "type_posixct",
    "type_posixct_open",
    "type_civil_datetime",
    "type_factor",
    "type_factor_open",
];

/// The element `column` of the caller's argument `types` with
/// `na = TRUE`: the caller's own call of a type's constructor in a `list()`
/// written in the call, `type_factor(levels = lv)`, with the argument added,
/// `type_factor(levels = lv, na = TRUE)`; `None` for any other expression,
/// such as `tys$site`, the value that `do.call()` gives, and a call that holds
/// a data object ([`is_data()`]), whose type the core writes in full. spec: R8/class-system#writes
fn stated_type(column: &str) -> Option<CallExpr> {
    let types = language("types")?;
    let x = unsafe { types.get() };
    if sexptype(x) != SEXPTYPE::LANGSXP || !is_symbol(unsafe { CAR(x) }, "list") {
        return None;
    }
    let elements = crate::params::pairs(unsafe { CDR(x) });
    let (_, e) = elements.into_iter().find(|(k, _)| k == column)?;
    code(&with_na(e)?)
}

/// The caller's argument `type`, a call of `type_table()` whose `columns` is a
/// `list()`, with `na = TRUE` in the type of each column of which `errors`
/// holds a missing value ([`with_na()`]); `None` for any other expression.
/// spec: R8/class-system#writes
fn corrected_type(errors: &[ValueError]) -> Option<CallExpr> {
    let ty = language("type")?;
    let x = unsafe { ty.get() };
    if sexptype(x) != SEXPTYPE::LANGSXP || !names_one(unsafe { CAR(x) }, &["type_table"]) {
        return None;
    }
    let missing = |k: &str| {
        errors.iter().any(|e| {
            e.code == "missing_value"
                && matches!(e.segments.first(), Some(Segment::Column(c)) if c == k)
        })
    };
    let columns = |list: SEXP| {
        let is_list =
            sexptype(list) == SEXPTYPE::LANGSXP && is_symbol(unsafe { CAR(list) }, "list");
        is_list.then(|| replaced(list, &missing, &with_na))?
    };
    code(&replaced(x, &|k| k == "columns", &columns)?)
}

/// The call `x` with `f` of each argument whose name `named` accepts; `None`
/// where it accepts none or `f` gives none.
fn replaced(
    x: SEXP,
    named: &dyn Fn(&str) -> bool,
    f: &dyn Fn(SEXP) -> Option<Robj>,
) -> Option<Robj> {
    let pairs = crate::params::pairs(x);
    if !pairs.iter().any(|(k, _)| named(k)) {
        return None;
    }
    let parts = pairs.into_iter().map(|(k, e)| {
        let part = if named(&k) {
            f(e)?
        } else {
            unsafe { Robj::from_sexp(e) }
        };
        Some((k, part))
    });
    let parts: Vec<(String, Robj)> = parts.collect::<Option<_>>()?;
    call!("as.call", List::from_pairs(parts)).ok()
}

/// The call `e` of a constructor of a column's type with the argument
/// `na = TRUE`; `None` for any other expression.
fn with_na(e: SEXP) -> Option<Robj> {
    if sexptype(e) != SEXPTYPE::LANGSXP || !names_one(unsafe { CAR(e) }, &COLUMN_CONSTRUCTORS) {
        return None;
    }
    let mut parts: Vec<(String, Robj)> = crate::params::pairs(e)
        .into_iter()
        .filter(|(k, _)| k != "na")
        .map(|(k, a)| (k, unsafe { Robj::from_sexp(a) }))
        .collect();
    parts.push(("na".to_string(), true.into()));
    call!("as.call", List::from_pairs(parts)).ok()
}

/// The code of the caller's call `x` on one line, as [`caller_code()`] takes
/// it; `None` for a call that holds a data object ([`is_data()`]).
fn code(x: &Robj) -> Option<CallExpr> {
    let x = unsafe { x.get() };
    if holds_data(x) {
        return None;
    }
    let mut n = Vec::new();
    lengths(x, &mut n);
    caller_code(&one_line(x)?, &n)
}

/// Whether the head `f` of a call is one of the functions `names` of R8, by
/// its name or as `R8::type_double`.
fn names_one(f: SEXP, names: &[&str]) -> bool {
    let name = match sexptype(f) {
        SEXPTYPE::SYMSXP => f,
        SEXPTYPE::LANGSXP if is_symbol(unsafe { CAR(f) }, "::") => unsafe { CAR(CDR(CDR(f))) },
        _ => return false,
    };
    sexptype(name) == SEXPTYPE::SYMSXP && names.contains(&&*symbol_name(name))
}

/// The unevaluated argument `name` of the user's call: of the call whose body
/// runs, read by `missing()` and `substitute()` in its frame, or, where a
/// function of R8 made that call, the argument of that name of the user's own
/// call ([`outer()`]), so that no message names a variable of R8's code.
fn language(name: &str) -> Option<Robj> {
    let frame = current()?;
    if let Some(outer) = outer() {
        return given(&outer, name);
    }
    let read = |f: &str| {
        let call = Language::from_values([Symbol::from_string(f), Symbol::from_string(name)]);
        crate::params::try_eval(unsafe { call.get() }, frame)
    };
    if read("missing")?.as_bool() != Some(false) {
        return None;
    }
    read("substitute").filter(|e| unsafe { e.get() != R_MissingArg })
}

/// The R expression `x` -> its `CallExpr`: a name, `variable()`; `a$b` and
/// `a[["b"]]`, `member()`; another call, its code with the lengths of its
/// values, which the core's `caller_code()` takes up to `SUGGESTED` values;
/// `None` for a value, such as one that `do.call()` gives.
fn expression(x: SEXP) -> Option<CallExpr> {
    match sexptype(x) {
        SEXPTYPE::SYMSXP => Some(variable(&symbol_name(x))),
        SEXPTYPE::LANGSXP => {
            let f = unsafe { CAR(x) };
            let (object, name) = unsafe { (CAR(CDR(x)), CAR(CDR(CDR(x)))) };
            let two = unsafe { CDR(CDR(CDR(x))) } == unsafe { R_NilValue };
            let named = match sexptype(name) {
                SEXPTYPE::SYMSXP if is_symbol(f, "$") => Some(symbol_name(name)),
                SEXPTYPE::STRSXP
                    if (is_symbol(f, "$") || is_symbol(f, "[[")) && xlen(name) == 1 =>
                {
                    string_elt(name, 0).map(|n| n.into_owned())
                }
                _ => None,
            };
            match named {
                Some(n) if two => Some(member(self::object(object)?, &n)),
                _ => {
                    let mut n = Vec::new();
                    lengths(x, &mut n);
                    caller_code(&one_line(x)?, &n)
                }
            }
        }
        _ => None,
    }
}

/// The R expression `x` -> its code where R writes it on one line,
/// `deparse(x, 500L)`, whose second argument is `width.cutoff`; `None` where
/// it spans more, such as a `{` of two statements, whose lines joined on one
/// would not parse. `x` is quoted, so that R does not evaluate it.
fn one_line(x: SEXP) -> Option<String> {
    let quoted = lang!("quote", Robj::from_sexp(x));
    let lines = call!("deparse", quoted, 500i32).ok()?;
    match lines.as_str_vector()?.as_slice() {
        [line] => Some(line.to_string()),
        _ => None,
    }
}

/// The R expression `x`, the object of a member -> its `CallExpr` as
/// [`expression()`] reads it, which the core's `r_member_object()` puts in
/// parentheses where the function at its head binds less tightly than the
/// member: `(if (flag) tys else tys)$site`.
fn object(x: SEXP) -> Option<CallExpr> {
    let head = (sexptype(x) == SEXPTYPE::LANGSXP)
        .then(|| unsafe { CAR(x) })
        .filter(|f| sexptype(*f) == SEXPTYPE::SYMSXP)
        .map(symbol_name);
    Some(r_member_object(expression(x)?, head.as_deref()))
}

/// Pushes onto `out` the length of each value that the code `x` writes: an
/// atomic vector's length, and one for a name.
fn lengths(x: SEXP, out: &mut Vec<usize>) {
    match sexptype(x) {
        SEXPTYPE::LANGSXP | SEXPTYPE::LISTSXP => {
            for (_, e) in crate::params::pairs(x) {
                lengths(e, out);
            }
        }
        SEXPTYPE::SYMSXP => out.push(1),
        _ => out.push(xlen(x)),
    }
}

/// Whether `x` is the symbol `name`.
fn is_symbol(x: SEXP, name: &str) -> bool {
    sexptype(x) == SEXPTYPE::SYMSXP && symbol_name(x) == name
}

/// The record `d` -> `d` with each call of its suggestions written with the
/// caller's expressions of the arguments it references
/// ([`CallExpr::with_arguments`]), where a body runs in the current frame.
pub(crate) fn record(d: &Diagnostic) -> Cow<'_, Diagnostic> {
    if current().is_none() || d.suggestions.iter().all(|x| x.call.is_none()) {
        return Cow::Borrowed(d);
    }
    let mut d = d.clone();
    d.suggestions.iter_mut().for_each(written);
    Cow::Owned(d)
}

/// The problems `errors` -> each with the call of its suggestion written as
/// [`record()`] writes a record's.
pub(crate) fn problems(errors: &[ValueError]) -> Vec<ValueError> {
    let mut out = errors.to_vec();
    if current().is_some() {
        out.iter_mut()
            .filter_map(|e| e.suggestion.as_mut())
            .for_each(written);
    }
    out
}

/// Writes the call of `s` with the caller's expressions of its arguments.
fn written(s: &mut Suggestion) {
    s.call = s.call.take().map(|c| c.with_arguments(&argument));
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A body that catches the jump out of a nested body finds its own frame,
    /// which the single frame held by the nested body's guard hid; its drop
    /// removes the nested body's frame.
    #[test]
    fn a_body_finds_its_frame_after_a_nested_bodys_jump() {
        let mut held = Held(Vec::new());
        let outer = held.enter(1usize);
        held.enter(2);
        // The nested body's guard is never dropped: a jump skipped it.
        assert!(held.holds(1) && held.holds(2));
        held.leave(outer);
        assert!(!held.holds(1) && !held.holds(2));
    }

    /// The frames that jumps leave at the top level are bounded.
    #[test]
    fn the_frames_that_jumps_leave_are_bounded() {
        let mut held = Held(Vec::new());
        for frame in 0..10 * HELD {
            held.enter(frame);
        }
        assert!(held.0.len() <= HELD);
        assert!(held.holds(10 * HELD - 1));
    }
}
