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
//! that the calls of a loop signal one condition. A call whose messages the
//! command has printed, each of its changes and the kind and the function of
//! each of its notes, while no handler that may take its messages is
//! established, is counted by the C routine without R code
//! (`r8_conversion_is_repeated()`, `r8_conversion_count()`, and
//! `count_unheard()` in `view.c`): no handler would see its signals.
//!
//! The keys that a join takes by default and the id columns that a pivot
//! takes by default (`note_default_keys()`, `note_pivot_by_default()`), the
//! rules of a result (`note_rules()`, `note_join_rules()`), the column types
//! that a join changes, that an unpivot widens, that a pivot makes optional, and
//! that a conversion to a table type replaces (`note_join_types()`,
//! `note_unpivot_types()`, `note_pivot_types()`, `note_replaced()`), the type
//! that a selection leaves (`note_type_changed()`), and the calls of typed
//! functions whose body is R
//! code (`note_host_calls()`), and the facts of a cleaning of names
//! (`note_names_cleaned()`), are messages of the call of their own
//! ([`Notes`]), raised after its changes and throttled by kind and function.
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
use rtemis_r8::diagnostic::conversions::{Conversions, Named, Subject, Throttle};
use rtemis_r8::diagnostic::host_calls::HostCalls;
use rtemis_r8::diagnostic::join_rules::JoinRules;
use rtemis_r8::diagnostic::rules_dropped::RulesDropped;
use rtemis_r8::diagnostic::{Diagnostic, Kind, Severity};
use rtemis_r8::memory::MemoryShare;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::table::convert::Replaced;
use rtemis_r8::table::join::types::JoinTypes;
use rtemis_r8::table::join::{DefaultKeys, MissingEndpoints};
use rtemis_r8::table::reshape::UnpivotTypes;
use rtemis_r8::table::reshape::pivot::{PivotByDefault, PivotTypes};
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
    /// The kinds and functions of the messages of [`Notes`] that the command
    /// printed.
    noted_printed: Vec<(String, String)>,
    /// The calls whose message of [`Notes`] the command counted, by kind and
    /// function, in the order of their first call.
    noted_counted: Vec<(String, String, u64)>,
    /// The end lines of maps that the command counted, outer first, then
    /// nested: their count, and the sums of their wall and CPU seconds.
    maps_counted: [(u64, f64, f64); 2],
}

impl Messages {
    /// Whether the command has printed no message of R8.
    fn has_printed_none(&self) -> bool {
        self.throttle.is_empty()
            && self.noted_printed.is_empty()
            && self.noted_counted.is_empty()
            && self.maps_counted.iter().all(|(n, _, _)| *n == 0)
    }

    /// Whether the command has printed a message of [`Notes`] of the kind
    /// `kind` of a call of `fun`.
    fn has_noted(&self, kind: &str, fun: &str) -> bool {
        self.noted_printed
            .iter()
            .any(|(k, f)| k == kind && f == fun)
    }

    /// Counts a call of `fun` whose message of [`Notes`] of the kind `kind`
    /// the command has printed.
    fn count_noted(&mut self, kind: &str, fun: &str) {
        match self
            .noted_counted
            .iter_mut()
            .find(|(k, f, _)| k == kind && f == fun)
        {
            Some((_, _, n)) => *n += 1,
            None => self
                .noted_counted
                .push((kind.to_string(), fun.to_string(), 1)),
        }
    }
}

/// The key by which the command's throttle counts a message of [`Notes`] of
/// the kind `kind` and the code `code`: its kind, and for a message of the
/// kind `cost`, whose messages state different costs (`calls_in_host`,
/// `memory_share`), its code.
fn throttle_key<'a>(kind: &'a str, code: &'a str) -> &'a str {
    if kind == Kind::Cost.name() {
        code
    } else {
        kind
    }
}

/// The key ([`throttle_key()`]) and the function of the message `d` of
/// [`Notes`], by which the command's throttle counts it: the function is
/// empty for a message that names none.
fn noted_key(d: &Diagnostic) -> (&str, &str) {
    (
        throttle_key(d.kind.name(), &d.code),
        d.function.as_deref().unwrap_or(""),
    )
}

/// The message of the rules of a call's result, of the kind `rules`: the
/// rules that a select, a drop, or an index of columns leaves
/// (`rules_dropped`), or the rules that a join keeps and leaves
/// (`join_rules`).
enum RulesNote {
    /// The rules that the result leaves.
    Dropped(RulesDropped),
    /// The rules that a join's result keeps and leaves.
    Join(JoinRules),
}

impl RulesNote {
    /// The message, `None` where it names no rule.
    fn record(&self) -> Option<Diagnostic> {
        match self {
            RulesNote::Dropped(r) => r.record(&RSyntax),
            RulesNote::Join(r) => r.record(&RSyntax),
        }
    }
}

/// The message of the column types of a call's result, of the kind `types`:
/// the types that a join changes (`join_types`), that an unpivot's value
/// columns widen (`unpivot_types`), that a pivot's new columns make optional
/// (`pivot_types`), or that a conversion to a table type replaces
/// (`convert_replaced`), or the type that a selection leaves (`type_changed`).
enum TypesNote {
    /// The types that a join's result changes.
    Join(JoinTypes),
    /// The types that an unpivot's value columns widen.
    Unpivot(UnpivotTypes),
    /// The new columns of a pivot that store the optional form of their
    /// sources' types.
    Pivot(PivotTypes),
    /// What the declaration of a table type replaces in the table converted.
    Converted(Replaced),
    /// The type that a selection's result leaves.
    Changed(rtemis_r8::diagnostic::types::TypeChanged),
}

impl TypesNote {
    /// The message, `None` where it names no column.
    fn record(&self) -> Option<Diagnostic> {
        match self {
            TypesNote::Join(t) => t.record(&RSyntax),
            TypesNote::Unpivot(t) => t.record(&RSyntax),
            TypesNote::Pivot(t) => t.record(&RSyntax),
            TypesNote::Converted(t) => t.record(&RSyntax),
            TypesNote::Changed(t) => Some(t.record(&RSyntax)),
        }
    }
}

/// The message of the columns that a call takes by default, of the kind
/// `default`: the keys of a join (`join_by_default`), or the id columns of a
/// pivot (`pivot_by_default`).
enum DefaultNote {
    /// The keys that a join takes by default.
    Join(DefaultKeys),
    /// The id columns that a pivot takes by default.
    Pivot(PivotByDefault),
}

impl DefaultNote {
    /// The message.
    fn record(&self) -> Diagnostic {
        match self {
            DefaultNote::Join(d) => d.record(&RSyntax),
            DefaultNote::Pivot(d) => d.record(&RSyntax),
        }
    }
}

/// The messages of a call beside its changes, each of its own kind: the
/// names of a cleaning that lose characters or differ from `like`
/// (`names_cleaned`, of the kind `conversion`), the
/// columns that a join or a pivot takes by default (`join_by_default`,
/// `pivot_by_default`, of the kind `default`), the intervals of an overlap
/// join of a missing endpoint (`join_endpoints_missing`, of the kind `cost`),
/// the rules of its result (of the kind `rules`), the column types of its
/// result (of the kind `types`), the calls of bodies in R
/// (`calls_in_host`, of the kind `cost`), and the share of the memory limit
/// that the call allocated (`memory_share`, of the kind `cost`), raised in
/// this order.
#[derive(Default)]
struct Notes {
    /// The facts of a cleaning of names (`note_names_cleaned()`).
    names: Option<rtemis_r8::name::clean::Cleaning>,
    /// The columns that the call takes by default (`note_default_keys()`,
    /// `note_pivot_by_default()`).
    default_keys: Option<DefaultNote>,
    /// The intervals of a missing endpoint (`note_endpoints_missing()`).
    endpoints: Option<MissingEndpoints>,
    /// The rules of the call's result (`note_rules()`, `note_join_rules()`).
    rules: Option<RulesNote>,
    /// The column types of the call's result (`note_join_types()`,
    /// `note_unpivot_types()`, `note_pivot_types()`, `note_replaced()`).
    types: Option<TypesNote>,
    /// The calls of bodies in R that the call made (`note_host_calls()`).
    host_calls: Option<HostCalls>,
    /// The memory of a call that needed more than half its limit
    /// (`note_memory_share()`).
    memory: Option<MemoryShare>,
    /// The messages of the notes above, built by [`Notes::build()`].
    built: Vec<Diagnostic>,
}

impl Notes {
    /// Whether the call noted no message.
    fn is_empty(&self) -> bool {
        self.names.is_none()
            && self.default_keys.is_none()
            && self.endpoints.is_none()
            && self.rules.is_none()
            && self.types.is_none()
            && self.host_calls.is_none()
            && self.memory.is_none()
            && self.built.is_empty()
    }

    /// The messages, in the order in which they are raised, built once from
    /// the notes.
    fn build(&mut self) -> &[Diagnostic] {
        let records = [
            self.names
                .take()
                .and_then(|c| c.record("R8::clean_names", &RSyntax)),
            self.default_keys.take().map(|d| d.record()),
            self.endpoints.take().map(|m| m.record(&RSyntax)),
            self.rules.take().and_then(|r| r.record()),
            self.types.take().and_then(|t| t.record()),
            self.host_calls.take().and_then(|c| c.record(&RSyntax)),
            self.memory.take().map(|m| m.record(&RSyntax)),
        ];
        self.built.extend(records.into_iter().flatten());
        &self.built
    }

    /// The messages, in the order in which they are raised; the notes start
    /// empty for the next call.
    fn take(&mut self) -> Vec<Diagnostic> {
        self.build();
        std::mem::take(self).built
    }
}

thread_local! {
    // R calls these functions on one thread.
    static PENDING: RefCell<Conversions> = RefCell::new(Conversions::default());
    /// The call's messages beside its changes.
    static NOTES: RefCell<Notes> = RefCell::new(Notes::default());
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
    NOTES.with(|n| n.borrow_mut().rules = Some(RulesNote::Dropped(r)));
}

/// Notes the rules that a join's result keeps and leaves, for the call's
/// message of the kind `rules` (`join_rules`), which the C routine that ends
/// the call raises as it raises the changes; a join of tables without rules,
/// and `verbosity = 0`, add none. spec: R8/joins#rules
pub(crate) fn note_join_rules(r: JoinRules) {
    if r.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    NOTES.with(|n| n.borrow_mut().rules = Some(RulesNote::Join(r)));
}

/// Notes what the declaration of a table type replaces in the table that the
/// running call converts to it, for the call's message of the kind `types`
/// (`convert_replaced`), which the C routine that ends the call raises as it
/// raises the changes; a declaration that replaces nothing, and `verbosity = 0`,
/// add none. spec: R8/class-system#conversion-to-a-table-type
pub(crate) fn note_replaced(r: Replaced) {
    if r.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    NOTES.with(|n| n.borrow_mut().types = Some(TypesNote::Converted(r)));
}

/// Notes the column types that a join's result changes, for the call's
/// message of the kind `types` (`join_types`), which the C routine that ends
/// the call raises as it raises the changes; a join that changes no type, and
/// `verbosity = 0`, add none. spec: R8/joins#the-result
pub(crate) fn note_join_types(t: JoinTypes) {
    if t.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    NOTES.with(|n| n.borrow_mut().types = Some(TypesNote::Join(t)));
}

/// Notes the type that a selection's result leaves, a raven of a value of a
/// named type without a required column, for the call's message of the kind
/// `types` (`type_changed`), which the C routine that ends the call raises as
/// it raises the changes; `verbosity = 0` adds none. spec: R8/raven#operations
pub(crate) fn note_type_changed(t: rtemis_r8::diagnostic::types::TypeChanged) {
    if MODE.with(Cell::get) == SILENT {
        return;
    }
    NOTES.with(|n| n.borrow_mut().types = Some(TypesNote::Changed(t)));
}

/// Notes the column types that an unpivot's value columns widen, for the
/// call's message of the kind `types` (`unpivot_types`), which the C routine
/// that ends the call raises as it raises the changes; an unpivot that widens
/// no type, and `verbosity = 0`, add none. spec: R8/reshape#the-result
pub(crate) fn note_unpivot_types(t: UnpivotTypes) {
    if t.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    NOTES.with(|n| n.borrow_mut().types = Some(TypesNote::Unpivot(t)));
}

/// Notes the facts of a cleaning of names by `r8clean_names()`, for the
/// call's message of the kind `conversion` (`names_cleaned`), which the C
/// routine that ends the call raises as it raises the changes; a cleaning
/// that states nothing, and `verbosity = 0`, add none.
/// spec: R8/io#cleaning-names
pub(crate) fn note_names_cleaned(c: rtemis_r8::name::clean::Cleaning) {
    if !c.is_stated() || MODE.with(Cell::get) == SILENT {
        return;
    }
    NOTES.with(|n| n.borrow_mut().names = Some(c));
}

/// Notes the keys that a join takes by default, the names that both tables
/// share, for the call's message of the kind `default` (`join_by_default`),
/// which the C routine that ends the call raises as it raises the changes;
/// `verbosity = 0` adds none. spec: R8/joins#the-default-of-by
pub(crate) fn note_default_keys(d: DefaultKeys) {
    if MODE.with(Cell::get) == SILENT {
        return;
    }
    NOTES.with(|n| n.borrow_mut().default_keys = Some(DefaultNote::Join(d)));
}

/// Notes the intervals of an overlap join of a missing endpoint, which match
/// no row, for the call's message of the kind `cost`
/// (`join_endpoints_missing`), which the C routine that ends the call raises
/// as it raises the changes; `verbosity = 0` adds none.
/// spec: R8/joins#ordered-joins
pub(crate) fn note_endpoints_missing(m: MissingEndpoints) {
    if MODE.with(Cell::get) == SILENT {
        return;
    }
    NOTES.with(|n| n.borrow_mut().endpoints = Some(m));
}

/// Notes the id columns that a pivot takes where the call gives no `by`, for
/// the call's message of the kind `default` (`pivot_by_default`), which the C
/// routine that ends the call raises as it raises the changes; `verbosity =
/// 0` adds none. spec: R8/reshape#the-wide-form
pub(crate) fn note_pivot_by_default(d: PivotByDefault) {
    if MODE.with(Cell::get) == SILENT {
        return;
    }
    NOTES.with(|n| n.borrow_mut().default_keys = Some(DefaultNote::Pivot(d)));
}

/// Notes the new columns of a pivot that store the optional form of their
/// sources' types, for the call's message of the kind `types`
/// (`pivot_types`), which the C routine that ends the call raises as it
/// raises the changes; a pivot whose new columns keep their sources' types,
/// and `verbosity = 0`, add none. spec: R8/reshape#the-wide-form
pub(crate) fn note_pivot_types(t: PivotTypes) {
    if t.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    NOTES.with(|n| n.borrow_mut().types = Some(TypesNote::Pivot(t)));
}

/// Notes the calls of typed functions whose body is R code that the running
/// call made, for the call's message of the kind `cost` (`calls_in_host`),
/// which the C routine that ends the call raises as it raises the changes;
/// `verbosity = 0` adds none. spec: R8/raven#summaries
pub(crate) fn note_host_calls(c: HostCalls) {
    if c.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    NOTES.with(|n| n.borrow_mut().host_calls = Some(c));
}

/// Notes the memory of a call that needed more than half its limit, for the
/// call's message of the kind `cost` (`memory_share`), which the C routine
/// that ends the call raises as it raises the changes; `verbosity = 0` adds
/// none. spec: R8/class-system#the-memory-of-a-call
pub(crate) fn note_memory_share(m: MemoryShare) {
    if MODE.with(Cell::get) == SILENT {
        return;
    }
    NOTES.with(|n| n.borrow_mut().memory = Some(m));
}

/// Whether the call noted a message beside its changes ([`Notes`]).
fn notes_pending() -> bool {
    NOTES.with(|n| !n.borrow().is_empty())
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

/// The mode and the permissions of the running call, in the form that
/// [`r8_conversion_enter()`] returns and [`r8_conversion_leave()`] restores.
pub(crate) fn conversion_state() -> c_int {
    MODE.with(Cell::get) | PERMIT.with(Cell::get) << 2
}

/// Restores the state `state` that [`r8_conversion_enter()`] returned.
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_leave(state: c_int) {
    MODE.with(|m| m.set(state & 3));
    PERMIT.with(|p| p.set(state >> 2));
}

/// The subject of the values given to the type `type_name`, or to its
/// variant `variant` where `variant` is not empty.
pub(crate) fn given_values_of_type(type_name: &str, variant: &str) -> Subject {
    Subject::given_values(if variant.is_empty() {
        Named::Type(type_name.to_string())
    } else {
        Named::Variant {
            ty: type_name.to_string(),
            variant: variant.to_string(),
        }
    })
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
    c_int::from(!held && (PENDING.with(|p| !p.borrow().is_empty()) || notes_pending()))
}

/// Whether the call has messages, no hold, and each of its messages printed
/// by R's current command: each of its changes, and the kind and the function
/// of each message of its notes ([`Notes`]), so that a call that no handler
/// hears is counted (`r8_conversion_count()`).
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_is_repeated() -> c_int {
    if HELD.with(Cell::get) > 0 {
        return 0;
    }
    MESSAGES.with(|m| {
        let m = m.borrow();
        let changes = PENDING.with(|p| {
            let p = p.borrow();
            (!p.is_empty(), p.is_empty() || m.throttle.has_printed(&p))
        });
        let notes = NOTES.with(|n| {
            let mut n = n.borrow_mut();
            let built = n.build();
            let printed = built.iter().all(|d| {
                let (kind, fun) = noted_key(d);
                m.has_noted(kind, fun)
            });
            (!built.is_empty(), printed)
        });
        c_int::from((changes.0 || notes.0) && changes.1 && notes.1)
    })
}

/// Drops the call's changes, which a call at `verbosity = 0` neither signals
/// nor counts.
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_clear() {
    PENDING.with(|p| *p.borrow_mut() = Conversions::default());
    NOTES.with(|n| *n.borrow_mut() = Notes::default());
}

/// Counts the call's messages, which it clears, in the throttle of R's
/// current command, for a call whose messages the command has printed
/// (`r8_conversion_is_repeated()`) and that no handler hears: its changes, and
/// each message of its notes by kind and function, as `r8_notes_throttle()`
/// counts it.
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_count() {
    let c = PENDING.with(|p| std::mem::take(&mut *p.borrow_mut()));
    let notes = NOTES.with(|n| n.borrow_mut().take());
    MESSAGES.with(|m| {
        let mut m = m.borrow_mut();
        if !c.is_empty() {
            m.throttle.count(c);
        }
        for d in &notes {
            let (kind, fun) = noted_key(d);
            m.count_noted(kind, fun);
        }
    });
}

/// The classes of the conditions of the messages that a call raises, of its
/// changes and of its notes (`Notes`), each once, whose handlers hear the
/// call (`count_unheard()` in `view.c`): the classes of every message of the
/// catalog of the severity `info` and of the kind `conversion`, `rules`,
/// `types`, `default`, or `cost`.
///
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_conversion_classes() -> Vec<String> {
    let mut classes: Vec<String> = Vec::new();
    for e in rtemis_r8::diagnostic::catalog::ENTRIES {
        let call = matches!(
            e.kind,
            Kind::Conversion | Kind::Rules | Kind::Types | Kind::Default | Kind::Cost
        );
        if call && e.severity == Severity::Info {
            for c in crate::diagnostic::condition_class(e.code, e.kind, e.severity) {
                if !classes.contains(&c) {
                    classes.push(c);
                }
            }
        }
    }
    classes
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
    NOTES.with(|n| *n.borrow_mut() = Notes::default());
}

/// The records of the call's messages beside its changes, which it clears
/// (`Notes`), in the order in which R raises them; empty while a table
/// function holds the call's messages.
///
/// @return A list of records.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_notes_take() -> List {
    if HELD.with(Cell::get) > 0 {
        return List::new(0);
    }
    let records = NOTES.with(|n| n.borrow_mut().take());
    List::from_values(
        records
            .iter()
            .map(|d| Robj::from(crate::diagnostic::record_r(d))),
    )
}

/// Whether R prints a message of `Notes` of the kind `kind` and the code
/// `code` of a call of `fun`, which no handler took, as
/// `r8_conversion_throttle()` answers: 0 when the command has printed a
/// message of this kind of `fun`, or of this code for the kind `cost`, and
/// counts the call; 1 when it prints; 2 when it prints the command's first
/// message.
///
/// @param kind Character: The kind of the message: `default`, `rules`,
///   `types`, or `cost`.
/// @param code Character: The code of the message.
/// @param fun Character: The qualified name of the call's function.
/// @return An integer.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_notes_throttle(kind: &str, code: &str, fun: &str) -> i32 {
    let kind = throttle_key(kind, code);
    MESSAGES.with(|m| {
        let m = &mut *m.borrow_mut();
        let first = m.has_printed_none();
        if m.has_noted(kind, fun) {
            m.count_noted(kind, fun);
            return 0;
        }
        m.noted_printed.push((kind.to_string(), fun.to_string()));
        if first { 2 } else { 1 }
    })
}

/// Ends R's top-level command for the messages of `Notes`: the records of
/// the messages of its counted calls, in the order in which R raises the
/// messages of a call: of the cleanings of names (`names_cleaned_repeated`),
/// of the columns that joins and pivots take by default
/// (`by_default_repeated`), of the intervals of a missing endpoint
/// (`join_endpoints_missing_repeated`), of the rules that results leave
/// (`rules_dropped_repeated`), of the rules of joins (`join_rules_repeated`),
/// of the column types of results (`types_repeated`), of the calls of bodies
/// in R (`calls_in_host_repeated`), and of the calls that allocated more than
/// half their memory limit (`memory_share_repeated`); the state starts empty
/// for the next command.
///
/// @return A list of records, empty where the command counted no call.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_notes_end() -> List {
    MESSAGES.with(|m| {
        let mut m = m.borrow_mut();
        m.noted_printed.clear();
        let counted = std::mem::take(&mut m.noted_counted);
        // The counted calls of the key `key` ([`throttle_key()`]), those of
        // the joins alone or of every function but them where `join` is given.
        let of_key = |key: &str, join: Option<bool>| -> Vec<(String, u64)> {
            counted
                .iter()
                .filter(|(k, f, _)| {
                    k == key && join.is_none_or(|j| JOINS.contains(&f.as_str()) == j)
                })
                .map(|(_, f, n)| (f.clone(), *n))
                .collect()
        };
        let of = |kind: Kind, join: Option<bool>| of_key(kind.name(), join);
        let records = [
            rtemis_r8::name::clean::repeated(&of(Kind::Conversion, None), &RSyntax),
            rtemis_r8::table::join::default_keys::repeated(&of(Kind::Default, None), &RSyntax),
            rtemis_r8::table::join::ordered::repeated(
                &of_key("join_endpoints_missing", None),
                &RSyntax,
            ),
            rtemis_r8::diagnostic::rules_dropped::repeated(&of(Kind::Rules, Some(false)), &RSyntax),
            rtemis_r8::diagnostic::join_rules::repeated(&of(Kind::Rules, Some(true)), &RSyntax),
            rtemis_r8::diagnostic::types::repeated(&of(Kind::Types, None), &RSyntax),
            rtemis_r8::diagnostic::host_calls::repeated(
                &of_key("calls_in_host", None),
                crate::message::HOST,
                &RSyntax,
            ),
            rtemis_r8::memory::repeated(&of_key("memory_share", None), &RSyntax),
        ];
        let records: Vec<Robj> = records
            .into_iter()
            .flatten()
            .map(|d| crate::diagnostic::record_r(&d).into())
            .collect();
        List::from_values(records)
    })
}

/// The qualified names of the joins, `r8join()`, `r8join_asof()`, and
/// `r8join_overlap()`, whose messages of rules have a summary of their own
/// (`join_rules_repeated`).
const JOINS: [&str; 3] = rtemis_r8::table::join::FUNCTIONS;

/// The qualified name of `r8map()`, the function of the start and end lines
/// of maps.
const MAP: &str = "R8::map";

/// Whether R prints the start or end line of a map, `phase` `"start"` or
/// `"end"`, of a map that is nested where `nested`, which no handler took,
/// as `r8_conversion_throttle()` answers: 0 when the command has printed a
/// line of this phase and kind of `R8::map`, and counts the line, an end
/// line with its `wall` and `cpu` seconds; 1 when it prints; 2 when it
/// prints the command's first message. A start line is counted without a
/// line of its own: the end line of its map states the map's completion.
/// spec: R8/raven#summaries
///
/// @param phase Character \{"start", "end"\}: The line's phase.
/// @param nested Logical: Whether another map was open at the map's start.
/// @param wall Number: The map's wall seconds, for an end line.
/// @param cpu Number: The CPU seconds of the process over the map, for an
///   end line.
/// @return An integer.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_map_throttle(phase: &str, nested: bool, wall: f64, cpu: f64) -> i32 {
    let end = phase == "end";
    let key = match (end, nested) {
        (false, false) => "map_start_outer",
        (false, true) => "map_start_nested",
        (true, false) => "map_end_outer",
        (true, true) => "map_end_nested",
    };
    MESSAGES.with(|m| {
        let m = &mut *m.borrow_mut();
        let first = m.has_printed_none();
        if m.has_noted(key, MAP) {
            if end {
                let (n, w, c) = &mut m.maps_counted[usize::from(nested)];
                *n += 1;
                *w += wall;
                *c += cpu;
            }
            return 0;
        }
        m.noted_printed.push((key.to_string(), MAP.to_string()));
        if first { 2 } else { 1 }
    })
}

/// Ends R's top-level command for the lines of maps: the line of the end
/// lines that it counted of each kind, outer then nested, worded by the core
/// (`rtemis_r8::message::maps_completed_text()`), with their count, wall
/// time, and CPU time; the counts start empty for the next command.
///
/// @return Character: The lines, empty where the command counted no end
///   line.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_maps_end() -> Vec<String> {
    MESSAGES.with(|m| {
        let counted = std::mem::take(&mut m.borrow_mut().maps_counted);
        counted
            .iter()
            .enumerate()
            .filter(|(_, (n, _, _))| *n > 0)
            .map(|(i, (n, wall, cpu))| {
                rtemis_r8::message::maps_completed_text(
                    i == 1,
                    *n,
                    *wall,
                    *cpu,
                    crate::message::HOST,
                )
            })
            .collect()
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
    fn r8_notes_take;
    fn r8_notes_throttle;
    fn r8_notes_end;
    fn r8_map_throttle;
    fn r8_maps_end;
}
