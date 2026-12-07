//! The changes of the call that runs (`rtemis_r8::diagnostic::conversions`).
//! A Rust routine adds the changes that it made as its last step before it
//! returns (`note()`), and the C routine that ends the call raises their
//! message by R8's `r8_inform()` (`r8_inform_pending()` in `view.c`) once the
//! routine has returned: a handler of the message that exits by a jump then
//! leaves no Rust frame. A table function, which calls typed functions once
//! for each group, holds the message while it runs (`Hold`), so that its call
//! has one message, whose counts add the groups' changes.
//!
//! `r8_inform()` signals every call's message; one that no handler takes
//! prints or is counted under the throttle of R's top-level command
//! (`Throttle`), whose summary R8's task callback raises when the command
//! ends (`r8_conversion_end()`). The condition of a message is built in R
//! once for each distinct set of changes, and kept (`Messages::kept`), so
//! that the calls of a loop signal one condition. A call whose changes the
//! command has printed, while no handler that may take its message is
//! established, is counted by the C routine without R code
//! (`r8_conversion_is_repeated()`, `r8_conversion_count()`, and
//! `count_unheard()` in `view.c`): no handler would see its signal.
//!
//! The rules that a result leaves (`note_rules()`) and the calls of typed
//! functions whose body is R code (`note_host_calls()`) are messages of the
//! call of their own, raised with its changes and throttled by function.
//!
//! A call of a function of R8 sets the mode of the changes that its routines
//! add while it runs (`r8_conversion_enter()`): `verbosity = 0` adds none, so
//! that no message is signaled or counted, and a function whose purpose is
//! conversion and that names its target type adds only the changes that a
//! permission argument asked for (`Change::is_permitted()`), since the type
//! determines the others. The message lists each change at a verbosity of 2
//! and above, and groups the changes by kind below it.
//!
//! spec: R8/class-system#validation

use std::cell::{Cell, RefCell};
use std::ffi::c_int;

use extendr_api::prelude::*;
use rtemis_r8::diagnostic::conversions::{Conversions, Subject, Throttle};
use rtemis_r8::diagnostic::host_calls::HostCalls;
use rtemis_r8::diagnostic::rules_dropped::RulesDropped;
use rtemis_r8::diagnostic::{Kind, Severity};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::validate::Change;

/// The number of conditions kept for reuse.
const KEPT: usize = 16;

/// The mode of a function of R8 whose purpose is conversion and that names its
/// target type: the changes that the type determines are not added.
const EXPLICIT: i32 = 1;
/// The mode of `verbosity = 0`: no change is added.
const SILENT: i32 = 2;

/// The messages of R's current top-level command.
#[derive(Default)]
struct Messages {
    /// What prints and what is counted.
    throttle: Throttle,
    /// The conditions built for the changes of earlier calls, the latest
    /// first, with whether their message lists each change.
    kept: Vec<(Conversions, bool, Robj)>,
    /// The changes whose record R builds a condition for, which
    /// `r8_conversion_keep()` keeps.
    building: Option<(Conversions, bool)>,
    /// The functions whose message of the rules a result leaves the command
    /// printed.
    rules_printed: Vec<String>,
    /// The calls of the rules a result leaves that the command counted, by
    /// function, in the order of their first call.
    rules_counted: Vec<(String, u64)>,
    /// The table functions whose message of the calls of bodies in R the
    /// command printed.
    host_printed: Vec<String>,
    /// The calls of bodies in R that the command counted, by table function,
    /// in the order of their first call.
    host_counted: Vec<(String, u64)>,
}

impl Messages {
    /// Whether the command has printed no message of R8.
    fn has_printed_none(&self) -> bool {
        self.throttle.is_empty()
            && self.rules_printed.is_empty()
            && self.rules_counted.is_empty()
            && self.host_printed.is_empty()
            && self.host_counted.is_empty()
    }
}

thread_local! {
    // R calls these functions on one thread.
    static PENDING: RefCell<Conversions> = RefCell::new(Conversions::default());
    /// The rules that the call's result leaves (`note_rules()`).
    static RULES: RefCell<Option<RulesDropped>> = const { RefCell::new(None) };
    /// The calls of bodies in R that the call made (`note_host_calls()`).
    static HOST_CALLS: RefCell<Option<HostCalls>> = const { RefCell::new(None) };
    static HELD: Cell<u32> = const { Cell::new(0) };
    static MESSAGES: RefCell<Messages> = RefCell::new(Messages::default());
    static MODE: Cell<i32> = const { Cell::new(0) };
    /// The permission arguments of the running call, one bit each:
    /// [`REORDER_LEVELS`], [`ROUND_TO_MICROSECOND`], [`REMOVE_ATTRIBUTES`],
    /// and [`DROP_MEMBERS`]; and [`SORT_NAMES`], set by `r8conform()`.
    static PERMIT: Cell<i32> = const { Cell::new(0) };
}

/// The bit of `reorder_levels` among the permissions.
const REORDER_LEVELS: i32 = 1;
/// The bit of `round_to_microsecond`.
const ROUND_TO_MICROSECOND: i32 = 2;
/// The bit of `remove_attributes`.
const REMOVE_ATTRIBUTES: i32 = 4;
/// The bit of `drop_members`.
const DROP_MEMBERS: i32 = 8;
/// The bit of the sort of a map's names, which `r8conform()` makes.
const SORT_NAMES: i32 = 16;

/// The options of validation of the running call: the permission arguments
/// that a function of R8 entered (`r8_conversion_enter()`), and the sort of a
/// map's names by `r8conform()`; none otherwise.
/// spec: R8/class-system#validation
pub(crate) fn options() -> rtemis_r8::validate::Options {
    let p = PERMIT.with(Cell::get);
    rtemis_r8::validate::Options {
        reorder_levels: p & REORDER_LEVELS != 0,
        round_to_microsecond: p & ROUND_TO_MICROSECOND != 0,
        remove_attributes: p & REMOVE_ATTRIBUTES != 0,
        drop_members: p & DROP_MEMBERS != 0,
        sort_names: p & SORT_NAMES != 0,
        ..Default::default()
    }
}

/// Whether `a` and `b` are one R object.
fn same(a: &Robj, b: &Robj) -> bool {
    // SAFETY: the pointers are compared, not dereferenced.
    unsafe { a.get() == b.get() }
}

/// Adds the changes `changes` of `subject` to the call's message, those that
/// the mode of the running call adds (`r8_conversion_enter()`).
pub(crate) fn note(subject: Subject, mut changes: Vec<Change>) {
    match MODE.with(Cell::get) {
        SILENT => return,
        EXPLICIT => changes.retain(Change::is_permitted),
        _ => {}
    }
    if !changes.is_empty() {
        PENDING.with(|p| p.borrow_mut().add(subject, changes));
    }
}

/// Notes the rules that the result of the running call leaves, for the
/// call's message of the kind `rules` (`rules_dropped`), which the C routine
/// that ends the call raises as it raises the changes; `verbosity = 0` adds
/// none. spec: R8/class-system#a-tables-own-rules
pub(crate) fn note_rules(r: RulesDropped) {
    if r.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    RULES.with(|p| *p.borrow_mut() = Some(r));
}

/// Notes the calls of typed functions whose body is R code that the running
/// call made, for the call's message of the kind `cost` (`calls_in_host`),
/// which the C routine that ends the call raises as it raises the changes;
/// `verbosity = 0` adds none. spec: R8/raven#summaries
pub(crate) fn note_host_calls(c: HostCalls) {
    if c.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    HOST_CALLS.with(|p| *p.borrow_mut() = Some(c));
}

/// Whether the call noted rules that its result leaves, or calls of bodies in
/// R.
fn rules_pending() -> bool {
    RULES.with(|p| p.borrow().is_some()) || HOST_CALLS.with(|p| p.borrow().is_some())
}

/// Enters the mode `mode` for the changes that the routines of the running
/// call add, 1 the changes that a permission argument asked for, 2 none, and
/// 0 every change, and the permission arguments of its validation
/// ([`options()`]), each nonzero where given: `reorder_levels`,
/// `round_to_microsecond`, `remove_attributes`, `drop_members`, and
/// `sort_names`, the sort of a `type_btree_map()`'s names by `r8conform()`
/// (`names_sorted`). Within another call's, the stricter mode and each
/// permission of either hold. Returns the state before, which
/// [`r8_conversion_leave()`] restores. C calls it (`r8_c_enter()` in
/// `view.c`), so that the entry of each call of R8 costs one `.Call()`.
/// spec: R8/class-system#validation
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_enter(
    mode: c_int,
    reorder_levels: c_int,
    round_to_microsecond: c_int,
    remove_attributes: c_int,
    drop_members: c_int,
    sort_names: c_int,
) -> c_int {
    let before = MODE.with(Cell::get);
    let permit = PERMIT.with(Cell::get);
    let bit = |on: c_int, b: i32| if on != 0 { b } else { 0 };
    MODE.with(|m| m.set(before.max(mode)));
    PERMIT.with(|p| {
        p.set(
            permit
                | bit(reorder_levels, REORDER_LEVELS)
                | bit(round_to_microsecond, ROUND_TO_MICROSECOND)
                | bit(remove_attributes, REMOVE_ATTRIBUTES)
                | bit(drop_members, DROP_MEMBERS)
                | bit(sort_names, SORT_NAMES),
        )
    });
    before | permit << 2
}

/// Restores the state `state` that [`r8_conversion_enter()`] returned.
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_leave(state: c_int) {
    MODE.with(|m| m.set(state & 3));
    PERMIT.with(|p| p.set(state >> 2));
}

/// The subject of the values given to a type: `` `demo::Visit` ``, and a
/// variant as R8's messages write it, `` `demo::Shape@Circle` ``.
pub(crate) fn given_values_of_type(type_name: &str, variant: &str) -> Subject {
    if variant.is_empty() {
        Subject::given_values(format!("`{type_name}`"))
    } else {
        Subject::given_values(format!("`{type_name}@{variant}`"))
    }
}

/// Holds the call's message while it lives: no C routine raises it, and the
/// changes of each call that runs meanwhile join it. A hold dropped without
/// [`Hold::keep()`], by a routine that refuses, drops the changes.
pub(crate) struct Hold {
    kept: bool,
}

impl Hold {
    pub(crate) fn new() -> Hold {
        HELD.with(|h| h.set(h.get() + 1));
        Hold { kept: false }
    }

    /// Ends the hold and keeps its changes for the message.
    pub(crate) fn keep(mut self) {
        self.kept = true;
    }
}

impl Drop for Hold {
    fn drop(&mut self) {
        HELD.with(|h| h.set(h.get().saturating_sub(1)));
        if !self.kept {
            PENDING.with(|p| *p.borrow_mut() = Conversions::default());
        }
    }
}

/// Whether the call has a message to raise: changes, and no hold. A C routine
/// calls it once the Rust routine of the call has returned, and R8's
/// `r8_inform()` raises the message.
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_pending() -> c_int {
    let held = HELD.with(Cell::get) > 0;
    c_int::from(!held && (PENDING.with(|p| !p.borrow().is_empty()) || rules_pending()))
}

/// Whether the call has changes, no hold, and each of its changes printed by
/// R's current command, so that a call that no handler hears is counted
/// (`r8_conversion_count()`).
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_is_repeated() -> c_int {
    // A call that noted rules raises its message by R, which counts it.
    if HELD.with(Cell::get) > 0 || rules_pending() {
        return 0;
    }
    PENDING.with(|p| {
        let p = p.borrow();
        let repeated = !p.is_empty() && MESSAGES.with(|m| m.borrow().throttle.has_printed(&p));
        c_int::from(repeated)
    })
}

/// Drops the call's changes, which a call at `verbosity = 0` neither signals
/// nor counts.
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_clear() {
    PENDING.with(|p| *p.borrow_mut() = Conversions::default());
    RULES.with(|p| *p.borrow_mut() = None);
    HOST_CALLS.with(|p| *p.borrow_mut() = None);
}

/// Counts the call's changes, which it clears, in the throttle of R's
/// current command, for a call whose changes the command has printed
/// (`r8_conversion_is_repeated()`) and whose message no handler hears.
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_count() {
    let c = PENDING.with(|p| std::mem::take(&mut *p.borrow_mut()));
    if !c.is_empty() {
        MESSAGES.with(|m| m.borrow_mut().throttle.count(c));
    }
}

/// The classes of the condition of a call's changes, the most specific
/// first, whose handlers hear the call (`count_unheard()` in `view.c`).
///
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_conversion_classes() -> Vec<String> {
    crate::diagnostic::condition_class("converted", Kind::Conversion, Severity::Info)
}

/// The message of the call's changes, which it clears: the condition kept
/// for the same changes, or else the record from which R builds one, which
/// `r8_conversion_keep()` keeps, with the changes as data in `changes`;
/// `NULL` without changes or under a hold.
///
/// @param each Logical: Whether the message lists each change, at a verbosity
///   of 2 and above, rather than grouping the changes by kind.
/// @return A condition, a list (the record), or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_conversion_take(each: bool) -> Robj {
    if HELD.with(Cell::get) > 0 {
        return ().into();
    }
    let c = PENDING.with(|p| std::mem::take(&mut *p.borrow_mut()));
    if c.is_empty() {
        return ().into();
    }
    MESSAGES.with(|m| {
        let mut m = m.borrow_mut();
        if let Some(at) = m.kept.iter().position(|(k, e, _)| *k == c && *e == each) {
            let entry = m.kept.remove(at);
            let cond = entry.2.clone();
            m.kept.insert(0, entry);
            return cond;
        }
        let record = c.record(&RSyntax, each);
        let rows = changes_frame(&c);
        m.building = Some((c, each));
        match record {
            Some(d) => {
                let mut r = crate::diagnostic::record_r(&d);
                let _ = r.set_attrib("r8_changes", rows);
                r.into()
            }
            None => ().into(),
        }
    })
}

/// Keeps the condition `cond` that R built from the record that
/// `r8_conversion_take()` gave, for the next calls of the same changes.
///
/// @param cond A condition.
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_conversion_keep(cond: Robj) {
    MESSAGES.with(|m| {
        let mut m = m.borrow_mut();
        if let Some((c, each)) = m.building.take() {
            m.kept.insert(0, (c, each, cond));
            m.kept.truncate(KEPT);
        }
    });
}

/// Whether R prints the condition `cond`, which no handler took: 0 when the
/// command has printed each of its changes, and counts the call; 1 when it
/// prints; 2 when it prints the command's first message, after which R8's
/// task callback ends the command (`r8_command_end()`). A condition that the
/// binding does not keep prints.
///
/// @param cond A condition that `r8_conversion_take()` gave.
/// @return An integer.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_conversion_throttle(cond: Robj) -> i32 {
    MESSAGES.with(|m| {
        let m = &mut *m.borrow_mut();
        let first = m.has_printed_none();
        match m.kept.iter().find(|(_, _, k)| same(k, &cond)) {
            Some((c, _, _)) => match m.throttle.print(c) {
                false => 0,
                true if first => 2,
                true => 1,
            },
            None => 1,
        }
    })
}

/// Ends R's top-level command: the record of the message of its counted
/// calls, or `NULL`; the throttle and the kept conditions start empty.
///
/// @return A list, the record, or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_conversion_end() -> Robj {
    MESSAGES.with(|m| {
        let mut m = m.borrow_mut();
        m.kept.clear();
        m.building = None;
        match m.throttle.end(&RSyntax, false) {
            Some(d) => crate::diagnostic::record_r(&d).into(),
            None => ().into(),
        }
    })
}

/// Drops the changes of the call, which an error ends.
///
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_conversion_drop() {
    PENDING.with(|p| *p.borrow_mut() = Conversions::default());
    RULES.with(|p| *p.borrow_mut() = None);
    HOST_CALLS.with(|p| *p.borrow_mut() = None);
}

/// The record of the message of the rules that the call's result leaves,
/// which it clears (`rules_dropped`), or `NULL`.
///
/// @return A list, the record, or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rules_take() -> Robj {
    if HELD.with(Cell::get) > 0 {
        return ().into();
    }
    match RULES.with(|p| p.borrow_mut().take()) {
        Some(r) => match r.record(&RSyntax) {
            Some(d) => crate::diagnostic::record_r(&d).into(),
            None => ().into(),
        },
        None => ().into(),
    }
}

/// Whether R prints the message of the rules that a call of `fun` left,
/// which no handler took, as `r8_conversion_throttle()` answers: 0 when the
/// command has printed a message of the rules of `fun`, and counts the call;
/// 1 when it prints; 2 when it prints the command's first message.
///
/// @param fun Character: The qualified name of the call's function.
/// @return An integer.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rules_throttle(fun: &str) -> i32 {
    MESSAGES.with(|m| {
        let m = &mut *m.borrow_mut();
        let first = m.has_printed_none();
        if m.rules_printed.iter().any(|f| f == fun) {
            match m.rules_counted.iter_mut().find(|(f, _)| f == fun) {
                Some((_, n)) => *n += 1,
                None => m.rules_counted.push((fun.to_string(), 1)),
            }
            return 0;
        }
        m.rules_printed.push(fun.to_string());
        if first { 2 } else { 1 }
    })
}

/// Ends R's top-level command for the messages of rules: the record of the
/// message of its counted calls (`rules_dropped_repeated`), or `NULL`; the
/// state starts empty for the next command.
///
/// @return A list, the record, or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rules_end() -> Robj {
    MESSAGES.with(|m| {
        let mut m = m.borrow_mut();
        m.rules_printed.clear();
        let counted = std::mem::take(&mut m.rules_counted);
        match rtemis_r8::diagnostic::rules_dropped::repeated(&counted, &RSyntax) {
            Some(d) => crate::diagnostic::record_r(&d).into(),
            None => ().into(),
        }
    })
}

/// The record of the message of the calls of typed functions whose body is R
/// code that the call made, which it clears (`calls_in_host`), or `NULL`.
///
/// @return A list, the record, or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_host_calls_take() -> Robj {
    if HELD.with(Cell::get) > 0 {
        return ().into();
    }
    match HOST_CALLS.with(|p| p.borrow_mut().take()) {
        Some(c) => match c.record(&RSyntax) {
            Some(d) => crate::diagnostic::record_r(&d).into(),
            None => ().into(),
        },
        None => ().into(),
    }
}

/// Whether R prints the message of the calls of bodies in R that a call of
/// the table function `fun` made, which no handler took, as
/// `r8_rules_throttle()` answers: 0 when the command has printed a message
/// of the calls of `fun`, and counts the call; 1 when it prints; 2 when it
/// prints the command's first message.
///
/// @param fun Character: The qualified name of the call's function.
/// @return An integer.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_host_calls_throttle(fun: &str) -> i32 {
    MESSAGES.with(|m| {
        let m = &mut *m.borrow_mut();
        let first = m.has_printed_none();
        if m.host_printed.iter().any(|f| f == fun) {
            match m.host_counted.iter_mut().find(|(f, _)| f == fun) {
                Some((_, n)) => *n += 1,
                None => m.host_counted.push((fun.to_string(), 1)),
            }
            return 0;
        }
        m.host_printed.push(fun.to_string());
        if first { 2 } else { 1 }
    })
}

/// Ends R's top-level command for the messages of the calls of bodies in R:
/// the record of the message of its counted calls (`calls_in_host_repeated`),
/// or `NULL`; the state starts empty for the next command.
///
/// @return A list, the record, or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_host_calls_end() -> Robj {
    MESSAGES.with(|m| {
        let mut m = m.borrow_mut();
        m.host_printed.clear();
        let counted = std::mem::take(&mut m.host_counted);
        match rtemis_r8::diagnostic::host_calls::repeated(&counted, crate::message::HOST, &RSyntax)
        {
            Some(d) => crate::diagnostic::record_r(&d).into(),
            None => ().into(),
        }
    })
}

/// The changes of a call as a data frame, one row for each: `subject`, the
/// type or function, `returned`, `path`, the JSON Pointer of the value
/// changed, and `where`, its path as R writes it, as a problem's columns state
/// them (both empty for the value itself), `code`, `count` (`NA` for a change
/// of no items, such as a factor's levels), `from`, and `to`.
fn changes_frame(c: &Conversions) -> Robj {
    let rows = c.rows(&RSyntax);
    let col = |f: &dyn Fn(&rtemis_r8::diagnostic::conversions::Row) -> String| -> Robj {
        rows.iter().map(f).collect::<Vec<String>>().into()
    };
    let returned: Robj = rows
        .iter()
        .map(|r| r.returned)
        .collect::<Vec<bool>>()
        .into();
    let count: Robj = rows
        .iter()
        .map(|r| r.count.map_or(Rfloat::na(), |n| Rfloat::from(n as f64)))
        .collect::<Doubles>()
        .into();
    let names = [
        "subject", "returned", "path", "where", "code", "count", "from", "to",
    ];
    let values = [
        col(&|r| r.subject.clone()),
        returned,
        col(&|r| rtemis_r8::problem::pointer(&r.segments)),
        col(&|r| rtemis_r8::problem::r::r_path(&r.segments)),
        col(&|r| r.code.to_string()),
        count,
        col(&|r| r.from.clone()),
        col(&|r| r.to.clone()),
    ];
    let mut out: Robj = List::from_names_and_values(names, values)
        .map(Robj::from)
        .unwrap_or_default();
    let n = rows.len() as i32;
    let _ = out.set_attrib("row.names", Robj::from(vec![Rint::na(), Rint::from(-n)]));
    let _ = out.set_class(["data.frame"]);
    out
}

extendr_module! {
    mod conversion;
    fn r8_conversion_classes;
    fn r8_conversion_take;
    fn r8_conversion_keep;
    fn r8_conversion_throttle;
    fn r8_conversion_end;
    fn r8_conversion_drop;
    fn r8_rules_take;
    fn r8_rules_throttle;
    fn r8_rules_end;
    fn r8_host_calls_take;
    fn r8_host_calls_throttle;
    fn r8_host_calls_end;
}
