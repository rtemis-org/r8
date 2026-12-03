//! The changes of the call that runs (`rtemis_r8::diagnostic::conversions`).
//! A Rust routine adds the changes that it made as its last step before it
//! returns (`note()`), and the C routine or the R function that called it
//! raises their message, R8's `r8_inform()`, once the routine has returned: a
//! handler of the message that exits by a jump then leaves no Rust frame. A
//! table function, which calls typed functions once for each group, holds the
//! message while it runs (`Hold`), so that its call has one message, whose
//! counts add the groups' changes.
//!
//! `r8_inform()` signals every call's message; one that no handler takes
//! prints or is counted under the throttle of R's top-level command
//! (`Throttle`), whose summary R8's task callback raises when the command
//! ends (`r8_conversion_end()`). The condition of a message is built in R
//! once for each distinct set of changes, and kept (`Messages::kept`), so
//! that the calls of a loop signal one condition. A call whose changes the
//! command has printed, while no handler that may take its message is
//! established, is counted by the C routine without R code
//! (`r8_conversion_repeated()`, `r8_conversion_count()`, and
//! `count_unheard()` in `view.c`): no handler would see its signal.
//!
//! A call of a function of R8 sets the mode of the changes that its routines
//! add while it runs (`r8_conversion_enter()`): `verbosity = 0` adds none, so
//! that no message is signaled or counted, and a function whose purpose is
//! conversion and that names its target type adds only the changes that a
//! permission argument asked for (`Change::permitted()`), since the type
//! determines the others. The message lists each change at a verbosity of 2
//! and above, and groups the changes by kind below it.
//!
//! spec: R8/class-system#validation

use std::cell::{Cell, RefCell};
use std::ffi::c_int;

use extendr_api::prelude::*;
use rtemis_r8::diagnostic::conversions::{Conversions, Subject, Throttle};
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
}

thread_local! {
    // R calls these functions on one thread.
    static PENDING: RefCell<Conversions> = RefCell::new(Conversions::default());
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
        EXPLICIT => changes.retain(Change::permitted),
        _ => {}
    }
    if !changes.is_empty() {
        PENDING.with(|p| p.borrow_mut().add(subject, changes));
    }
}

/// Enters the mode `mode` for the changes that the routines of the running
/// call add, 1 the changes that a permission argument asked for, 2 none, and
/// 0 every change, and the permission arguments of its validation
/// ([`options()`]). Within another call's, the stricter mode and each
/// permission of either hold.
///
/// @param mode Integer: The mode.
/// @param reorder_levels,round_to_microsecond,remove_attributes,drop_members
///   Logical: The permissions.
/// @param sort_names Logical: Whether the names of a `type_btree_map()` given
///   in another order are sorted (`names_sorted`), as `r8conform()` sorts
///   them, or refused (`names_order`).
/// @return Integer: The state before, which `r8_conversion_leave()` restores.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_conversion_enter(
    mode: i32,
    reorder_levels: bool,
    round_to_microsecond: bool,
    remove_attributes: bool,
    drop_members: bool,
    sort_names: bool,
) -> i32 {
    let before = MODE.with(Cell::get);
    let permit = PERMIT.with(Cell::get);
    let bit = |on: bool, b: i32| if on { b } else { 0 };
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

/// Restores the state `state` that `r8_conversion_enter()` returned.
///
/// @param state Integer: The state.
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_conversion_leave(state: i32) {
    MODE.with(|m| m.set(state & 3));
    PERMIT.with(|p| p.set(state >> 2));
}

/// The subject of the values given to a type: `` `demo::Visit` ``, and a
/// variant as R8's messages write it, `` `demo::Shape@Circle` ``.
pub(crate) fn given_to_type(type_name: &str, variant: &str) -> Subject {
    if variant.is_empty() {
        Subject::given(format!("`{type_name}`"))
    } else {
        Subject::given(format!("`{type_name}@{variant}`"))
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
    c_int::from(!held && PENDING.with(|p| !p.borrow().is_empty()))
}

/// Whether the call has changes, no hold, and each of its changes printed by
/// R's current command, so that a call that no handler hears is counted
/// (`r8_conversion_count()`).
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_repeated() -> c_int {
    if HELD.with(Cell::get) > 0 {
        return 0;
    }
    PENDING.with(|p| {
        let p = p.borrow();
        let repeated = !p.is_empty() && MESSAGES.with(|m| m.borrow().throttle.printed(&p));
        c_int::from(repeated)
    })
}

/// Drops the call's changes, which a call at `verbosity = 0` neither signals
/// nor counts.
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_clear() {
    PENDING.with(|p| *p.borrow_mut() = Conversions::default());
}

/// Counts the call's changes, which it clears, in the throttle of R's
/// current command, for a call whose changes the command has printed
/// (`r8_conversion_repeated()`) and whose message no handler hears.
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
fn r8_conversion_unhandled(cond: Robj) -> i32 {
    MESSAGES.with(|m| {
        let m = &mut *m.borrow_mut();
        let first = m.throttle.is_empty();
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
}

/// The changes of a call as a data frame, one row for each: `subject`, the
/// type or function, `returned`, `path` (empty for the value itself), `code`,
/// `count` (`NA` for a factor's levels), `from`, and `to`.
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
    let names = ["subject", "returned", "path", "code", "count", "from", "to"];
    let values = [
        col(&|r| r.subject.clone()),
        returned,
        col(&|r| r.path.clone()),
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
    fn r8_conversion_enter;
    fn r8_conversion_leave;
    fn r8_conversion_classes;
    fn r8_conversion_take;
    fn r8_conversion_keep;
    fn r8_conversion_unhandled;
    fn r8_conversion_end;
    fn r8_conversion_drop;
}
