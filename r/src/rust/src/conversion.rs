//! The changes of the call that runs (`rtemis_r8::diagnostic::conversions`).
//! A Rust routine adds the changes that it made as its last step before it
//! returns (`note()`), and the C routine that ends the call raises their
//! message by R8's `r8_inform()` (`r8_inform_pending()` in `view.c`) once the
//! routine has returned: a handler of the message that exits by a jump then
//! leaves no Rust frame. The changes and the notes of the call that runs are
//! its own (`OWN`): a refusal, a dry run, or a call at `verbosity = 0` that
//! runs inside another call clears its own alone.
//!
//! A table function, which calls typed functions once for each group, collects
//! their messages while it runs (`Hold`, an entry of the stack `COLLECT`), so
//! that its call has one message, whose counts add the groups' changes. Code
//! of the user or of a package that R8's Rust runs elsewhere, such as a
//! progress hook, starts with nothing pending: the two functions that enter R
//! (`rust_stored::unscoped()` and `rust_stored::eval_holding_jump()`) set the
//! running call's messages aside (`aside()`). A jump of R that passes the Rust
//! frames ends the call: `interrupt::CallState` cuts the stack to its length at
//! entry and clears what the call had.
//!
//! `r8_inform()` signals every call's message; one that no handler takes
//! prints or is counted under the throttle of R's top-level command
//! (`Throttle`), whose summary R8's task callback raises when the command
//! ends (`r8_messages_end()`). The condition of a message is built in R
//! once for each distinct set of changes, and kept (`Messages::kept`), so
//! that the calls of a loop signal one condition. A call whose messages the
//! command has printed, each of its changes and the kind and the function of
//! each of its notes, while no handler that may take its messages is
//! established, is counted by the C routine without R code
//! (`r8_conversion_is_repeated()`, `r8_conversion_count()`, and
//! `count_unheard()` in `view.c`): no handler would see its signals.
//!
//! The messages of a join (`note_join()`), the id columns that a pivot takes
//! by default (`note_pivot_by_default()`), the rules that a result leaves
//! (`note_rules()`), the column types that an unpivot widens, that a pivot
//! makes optional, and that a conversion to a table type replaces
//! (`note_unpivot_types()`, `note_pivot_types()`, `note_replaced()`), the type
//! that a selection leaves (`note_type_changed()`), the facts of columns that a
//! write of whole columns drops (`note_facts_dropped()`), the calls of typed
//! functions whose body is R code (`note_host_calls()`), the memory of a call
//! that needed more than half its limit (`note_memory_share()`), and the facts
//! of a cleaning of names (`note_names_cleaned()`), are messages of the call
//! of their own ([`Notes`]), raised after its changes and throttled by kind
//! and function.
//!
//! A call of a function of R8 sets the mode of the changes that its routines
//! add while it runs (`r8_conversion_enter()`): `verbosity = 0` adds none, so
//! that no message is signaled or counted, and a function whose purpose is
//! conversion and that names its target type adds only the changes that a
//! permission argument asked for (`Change::is_permitted()`), since the type
//! determines the others. The message lists each change at a verbosity of 2
//! and above, and groups the changes by kind below it.

use std::cell::{Cell, RefCell};
use std::ffi::c_int;

use extendr_api::prelude::*;
use rtemis_r8::diagnostic::calculation_nan::CalculationNan;
use rtemis_r8::diagnostic::conversions::{Conversions, Named, Subject, Throttle};
use rtemis_r8::diagnostic::host_calls::HostCalls;
use rtemis_r8::diagnostic::join_rules::JoinRules;
use rtemis_r8::diagnostic::rules_dropped::RulesDropped;
use rtemis_r8::diagnostic::types::TypeChanged;
use rtemis_r8::diagnostic::unquoted::NameFromVariable;
use rtemis_r8::diagnostic::{Diagnostic, Kind, Severity, summary_key};
use rtemis_r8::memory::MemoryShare;
use rtemis_r8::problem::{RSyntax, positioned};
use rtemis_r8::rules::{RowsMissing, RowsNote};
use rtemis_r8::table::convert::Replaced;
use rtemis_r8::table::facts_dropped::FactsDropped;
use rtemis_r8::table::join::types::JoinTypes;
use rtemis_r8::table::join::{DefaultKeys, JoinMessages, MissingEndpoints, SortMemory};
use rtemis_r8::table::levels::LevelsRemoved;
use rtemis_r8::table::nan_to_missing::NanMadeMissing;
use rtemis_r8::table::reshape::pivot::{PivotByDefault, PivotTypes};
use rtemis_r8::table::reshape::unpivot::{UniqueNotKept, UnpivotTypes};
use rtemis_r8::table::summaries;
use rtemis_r8::table::text_marks::TextMarks;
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
    /// first, with the form of their message.
    kept: Vec<(Conversions, Form, Robj)>,
    /// The changes whose record R builds a condition for, which
    /// `r8_conversion_keep()` keeps.
    building: Option<(Conversions, Form)>,
    /// Whether the command counted a call under `options(r8.show_values =
    /// FALSE)`, whose summary then withholds the names of a map's entries,
    /// whatever the option holds when the command ends.
    hidden: bool,
    /// The kinds and functions of the messages of [`Notes`] that the command
    /// printed.
    noted_printed: Vec<(String, String)>,
    /// The calls whose message of [`Notes`] the command counted, by kind and
    /// function, in the order of their first call.
    noted_counted: Vec<(String, String, u64)>,
    /// The end lines of maps that the command counted, outer first, then
    /// nested: their count, and the sums of their wall and CPU seconds, the
    /// latter `None` where a map has no CPU time.
    maps_counted: [(u64, f64, Option<f64>); 2],
}

/// The form of a message of changes.
#[derive(Clone, Copy, PartialEq, Eq)]
struct Form {
    /// Whether the message lists each change, rather than grouping them.
    each: bool,
    /// Whether the message withholds the names of a map's entries, under
    /// `options(r8.show_values = FALSE)`.
    hidden: bool,
}

impl Messages {
    /// Counts a call of the changes `c` in the throttle.
    fn count(&mut self, c: Conversions) {
        self.hidden |= crate::rview::hides_values();
        self.throttle.count(c);
    }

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

/// The key (`rtemis_r8::diagnostic::summary_key()`) and the function of the
/// message `d` of [`Notes`], by which the command's throttle counts it: the
/// function is empty for a message that names none.
fn noted_key(d: &Diagnostic) -> (&str, &str) {
    (
        summary_key(d.kind.name(), &d.code),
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
/// (`convert_replaced`), the unique columns that an unpivot takes apart
/// (`unique_not_kept`), the type that a selection leaves (`type_changed`),
/// the facts of columns that a write of whole columns drops (`facts_dropped`), or the
/// levels that a call removes from a column (`levels_removed`), or the `NaN` that a call
/// makes missing (`nan_made_missing`).
enum TypesNote {
    /// The types that a join's result changes.
    Join(JoinTypes),
    /// The types that an unpivot's value columns widen.
    Unpivot(UnpivotTypes),
    /// The unique columns of a table that an unpivot takes apart.
    Unique(UniqueNotKept),
    /// The new columns of a pivot that store the optional form of their
    /// sources' types.
    Pivot(PivotTypes),
    /// What the declaration of a table type replaces in the table converted.
    Converted(Replaced),
    /// The type that a selection's result leaves.
    Changed(TypeChanged),
    /// The facts of columns that a write of whole columns drops.
    Facts(FactsDropped),
    /// The levels without cells that a call removes from a column.
    Levels(LevelsRemoved),
    /// The `NaN` of columns that a call makes missing.
    Nan(NanMadeMissing),
}

impl TypesNote {
    /// The message, `None` where it names no column.
    fn record(&self) -> Option<Diagnostic> {
        let s = &crate::rview::refusal_syntax();
        match self {
            TypesNote::Join(t) => t.record(s),
            TypesNote::Unpivot(t) => t.record(s),
            TypesNote::Unique(u) => u.record(s),
            TypesNote::Pivot(t) => t.record(s),
            TypesNote::Converted(t) => t.record(s),
            TypesNote::Changed(t) => Some(t.record(s)),
            TypesNote::Facts(f) => f.record(s),
            TypesNote::Levels(l) => Some(l.record(s)),
            TypesNote::Nan(n) => Some(n.record(s)),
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
/// arguments whose columns a variable names (`column_name_from_variable`, of the
/// kind `argument`), the
/// names of a cleaning that lose characters or differ from `like`
/// (`names_cleaned`, of the kind `conversion`), the
/// columns that a join or a pivot takes by default (`join_by_default`,
/// `pivot_by_default`, of the kind `default`), the missing values of a rule that
/// chooses rows (`rule_aggregate_na` or `rule_rows_missing`, of the kind
/// `cost`), the intervals of an overlap join of a missing endpoint (`join_endpoints_missing`, of the kind `cost`),
/// the sorts of an as-of or an overlap join that memory refused, with the
/// search or the sort in place taken in their place (`join_sort_memory`, of
/// the kind `cost`), the rules of its result (of the kind `rules`), the
/// column types of its result (of the kind `types`), the calls of bodies in R
/// (`calls_in_host`, of the kind `cost`), and the share of the memory limit
/// that the call allocated (`memory_share`, of the kind `cost`), raised in
/// this order.
#[derive(Default)]
struct Notes {
    /// The arguments given as the bare name of a column, whose variable names
    /// other columns (`note_variable()`).
    variables: Vec<NameFromVariable>,
    /// The facts of a cleaning of names (`note_names_cleaned()`).
    names: Option<rtemis_r8::name::clean::Cleaning>,
    /// The columns that the call takes by default (`note_join()`,
    /// `note_pivot_by_default()`).
    default_keys: Option<DefaultNote>,
    /// The missing values of a rule that chooses rows (`note_rows_missing()`).
    rows_missing: Option<RowsNote>,
    /// Where the calculations of the call of this function give `NaN` (`note_nan()`).
    nan: Option<(String, Vec<CalculationNan>)>,
    /// The intervals of a missing endpoint (`note_join()`).
    endpoints: Option<MissingEndpoints>,
    /// The sort of `x` that did not fit in memory (`note_join()`).
    sort_memory: Option<SortMemory>,
    /// The rules of the call's result (`note_rules()`, `note_join()`).
    rules: Option<RulesNote>,
    /// The column types of the call's result (`note_join()`,
    /// `note_unpivot_types()`, `note_pivot_types()`, `note_replaced()`).
    types: Option<TypesNote>,
    /// The type that a sensitive key of `y` makes the result of a join leave
    /// (`note_join()`), beside the column types that the join changes, and the unique
    /// columns that an unpivot takes apart (`note_unique_not_kept()`), beside the types
    /// that it widens, and the levels that `r8set_levels()` removes
    /// (`note_levels_removed()`), beside the facts that a call drops.
    remarked: Option<TypesNote>,
    /// The columns of original texts whose marks the call decides without naming them
    /// (`note_text_marks()`).
    text_marks: Option<TextMarks>,
    /// The calls of bodies in R that the call made (`note_host_calls()`).
    host_calls: Option<HostCalls>,
    /// The memory of a call that needed more than half its limit
    /// (`note_memory_share()`, `note_join()`).
    memory: Option<MemoryShare>,
    /// The messages of the notes above, built by [`Notes::build()`].
    built: Vec<Diagnostic>,
    /// The position in `built` of the message of `rows_missing`, and its facts,
    /// from which [`Notes::take_written()`] words it with the condition as the
    /// user's call writes it.
    rows: Option<(usize, RowsNote)>,
}

impl Notes {
    /// Whether the call noted no message.
    fn is_empty(&self) -> bool {
        self.variables.is_empty()
            && self.names.is_none()
            && self.default_keys.is_none()
            && self.rows_missing.is_none()
            && self.nan.is_none()
            && self.endpoints.is_none()
            && self.sort_memory.is_none()
            && self.rules.is_none()
            && self.types.is_none()
            && self.remarked.is_none()
            && self.text_marks.is_none()
            && self.host_calls.is_none()
            && self.memory.is_none()
            && self.built.is_empty()
    }

    /// Adds the messages of `other`, of a later call, after these.
    fn append(&mut self, mut other: Notes) {
        if self.is_empty() {
            *self = other;
        } else if !other.is_empty() {
            self.build();
            self.built.extend(other.take());
        }
    }

    /// The messages, in the order in which they are raised, built once from
    /// the notes.
    fn build(&mut self) -> &[Diagnostic] {
        let rows_missing = self.rows_missing.take();
        let (function, nan) = self.nan.take().unwrap_or_default();
        let records = [
            self.names
                .take()
                .and_then(|c| c.record("R8::clean_names", &RSyntax)),
            self.default_keys.take().map(|d| d.record()),
            rows_missing.as_ref().map(|m| m.record(&RSyntax)),
            self.endpoints.take().map(|m| m.record(&RSyntax)),
            self.sort_memory.take().map(|m| m.record(&RSyntax)),
            self.rules.take().and_then(|r| r.record()),
            self.types.take().and_then(|t| t.record()),
            self.remarked.take().and_then(|t| t.record()),
            self.text_marks.take().and_then(|t| t.record(&RSyntax)),
            self.host_calls.take().and_then(|c| c.record(&RSyntax)),
            self.memory.take().map(|m| m.record(&RSyntax)),
        ];
        let start = self.built.len();
        let variables = std::mem::take(&mut self.variables);
        (self.built).extend(variables.iter().map(|v| v.record(&RSyntax)));
        self.built.extend(records.into_iter().flatten());
        self.built.extend(nan.iter().map(|n| Diagnostic {
            function: Some(function.clone()),
            ..n.record(&RSyntax)
        }));
        if let Some(note @ RowsNote::Missing(_)) = rows_missing {
            let at = self.built[start..]
                .iter()
                .position(|d| d.code == RowsMissing::CODE);
            self.rows = at.map(|at| (start + at, note));
        }
        &self.built
    }

    /// [`Notes::take()`] for messages that R signals: the condition of the
    /// rows left out as the user's call writes it, `d1 > val(lo)`, where the
    /// call holds its `rule()`. It evaluates R code.
    fn take_written(mut self) -> Vec<Diagnostic> {
        self.build();
        if let Some((at, RowsNote::Missing(mut m))) = self.rows.take()
            && let Some(written) = crate::caller::condition(&m.function)
        {
            m.written = Some(written);
            self.built[at] = m.record(&RSyntax);
        }
        self.built
    }

    /// The messages, in the order in which they are raised; the notes start
    /// empty for the next call.
    fn take(&mut self) -> Vec<Diagnostic> {
        self.build();
        std::mem::take(self).built
    }
}

/// The messages of a call that it has not raised: its changes, and those
/// beside them.
#[derive(Default)]
struct Pending {
    changes: Conversions,
    notes: Notes,
}

impl Pending {
    fn is_empty(&self) -> bool {
        self.changes.is_empty() && self.notes.is_empty()
    }

    /// Adds the messages of `other`, of a later call, to these.
    fn append(&mut self, other: Pending) {
        if self.changes.is_empty() {
            self.changes = other.changes;
        } else {
            self.changes.append(other.changes);
        }
        self.notes.append(other.notes);
    }
}

thread_local! {
    // R calls these functions on one thread.
    /// The messages of the running call.
    static OWN: RefCell<Pending> = RefCell::new(Pending::default());
    /// The messages that each open [`Hold`] collects, the outermost first.
    static COLLECT: RefCell<Vec<Pending>> = const { RefCell::new(Vec::new()) };
    static MESSAGES: RefCell<Messages> = RefCell::new(Messages::default());
    static MODE: Cell<i32> = const { Cell::new(0) };
    /// The permission arguments of the running call, one bit each:
    /// [`REORDER_LEVELS`], [`ROUND_TO_MICROSECOND`], [`REMOVE_ATTRIBUTES`],
    /// [`DROP_MEMBERS`], and [`CONVERT_ZONES`].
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
/// The bit of `convert_zones`.
const CONVERT_ZONES: i32 = 16;

/// The options of validation of the running call: the permission arguments
/// that a function of R8 entered (`r8_conversion_enter()`); none otherwise.
pub(crate) fn options() -> rtemis_r8::validate::Options {
    let p = PERMIT.with(Cell::get);
    rtemis_r8::validate::Options {
        reorder_levels: p & REORDER_LEVELS != 0,
        round_to_microsecond: p & ROUND_TO_MICROSECOND != 0,
        remove_attributes: p & REMOVE_ATTRIBUTES != 0,
        drop_members: p & DROP_MEMBERS != 0,
        convert_zones: p & CONVERT_ZONES != 0,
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
        OWN.with(|p| p.borrow_mut().changes.add(subject, changes));
    }
}

/// Adds the changes `c` to the call's message, as [`note()`] adds those of one
/// subject.
pub(crate) fn note_all(c: Conversions) {
    if !is_silent() {
        OWN.with(|p| p.borrow_mut().changes.append(c));
    }
}

/// Notes the rules that the result of the running call leaves, for the
/// call's message of the kind `rules` (`rules_dropped`), which the C routine
/// that ends the call raises as it raises the changes; `verbosity = 0` adds
/// none.
pub(crate) fn note_rules(r: RulesDropped) {
    if r.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.rules = Some(RulesNote::Dropped(r)));
}

/// Notes what the declaration of a table type replaces in the table that the
/// running call converts to it, for the call's message of the kind `types`
/// (`convert_replaced`), which the C routine that ends the call raises as it
/// raises the changes; a declaration that replaces nothing, and `verbosity = 0`,
/// add none.
pub(crate) fn note_replaced(r: Replaced) {
    if r.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.types = Some(TypesNote::Converted(r)));
}

/// Notes the type that a selection's result leaves, a raven of a value of a
/// named type without a required column, for the call's message of the kind
/// `types` (`type_changed`), which the C routine that ends the call raises as
/// it raises the changes; `verbosity = 0` adds none.
pub(crate) fn note_type_changed(t: TypeChanged) {
    if MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.types = Some(TypesNote::Changed(t)));
}

/// Whether the running call signals no message, at `verbosity = 0`, so that a
/// caller gathers nothing for one.
pub(crate) fn is_silent() -> bool {
    MODE.with(Cell::get) == SILENT
}

/// Notes the facts of columns that a write of whole columns drops, for the
/// call's message of the kind `types` (`facts_dropped`), which the C routine
/// that ends the call raises as it raises the changes; a write that drops
/// none, and `verbosity = 0`, add none.
pub(crate) fn note_facts_dropped(f: FactsDropped) {
    if f.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.types = Some(TypesNote::Facts(f)));
}

/// Notes the columns of original texts whose marks `sensitive` a call decides without
/// naming them, for the call's message of the kind `types` (`texts_sensitive`), which
/// the C routine that ends the call raises as it raises the changes; none, and
/// `verbosity = 0`, add none.
pub(crate) fn note_text_marks(t: &TextMarks) {
    if t.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.text_marks = Some(t.clone()));
}

/// Notes the column types that an unpivot's value columns widen, for the
/// call's message of the kind `types` (`unpivot_types`), which the C routine
/// that ends the call raises as it raises the changes; an unpivot that widens
/// no type, and `verbosity = 0`, add none.
pub(crate) fn note_unpivot_types(t: UnpivotTypes) {
    if t.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.types = Some(TypesNote::Unpivot(t)));
}

/// Notes the unique columns of a table that an unpivot takes apart, for the call's
/// message of the kind `types` (`unique_not_kept`), which the C routine that ends the
/// call raises as it raises the changes; a table without one, and `verbosity = 0`, add
/// none.
pub(crate) fn note_unique_not_kept(u: UniqueNotKept) {
    if u.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.remarked = Some(TypesNote::Unique(u)));
}

/// Notes the levels without cells that `r8set_levels()` removes from a column, for the
/// call's message of the kind `types` (`levels_removed`), which the C routine that ends
/// the call raises as it raises the changes; `verbosity = 0` adds none.
pub(crate) fn note_levels_removed(l: LevelsRemoved) {
    if MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.remarked = Some(TypesNote::Levels(l)));
}

/// Notes the `NaN` that `r8nan_to_missing()` makes missing, for the call's message of the
/// kind `types` (`nan_made_missing`), as [`note_levels_removed()`] notes levels.
pub(crate) fn note_nan_made_missing(n: NanMadeMissing) {
    if MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.remarked = Some(TypesNote::Nan(n)));
}

/// Notes an argument given as the bare name of a column, whose variable names other
/// columns, for the call's message of the kind `argument`
/// (`column_name_from_variable`), which the C routine that checks the arguments raises;
/// `verbosity = 0` adds none.
pub(crate) fn note_variable(v: NameFromVariable) {
    if !is_silent() {
        OWN.with(|p| p.borrow_mut().notes.variables.push(v));
    }
}

/// Notes the facts of a cleaning of names by `r8clean_names()`, for the
/// call's message of the kind `conversion` (`names_cleaned`), which the C
/// routine that ends the call raises as it raises the changes; a cleaning
/// that states nothing, and `verbosity = 0`, add none.
pub(crate) fn note_names_cleaned(c: rtemis_r8::name::clean::Cleaning) {
    if !c.is_stated() || MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.names = Some(c));
}

/// Notes the messages of a join that the core gives, for the call's messages,
/// which the C routine that ends the call raises as it raises the changes, in
/// the order of [`JoinMessages::codes()`]: the keys taken by default
/// (`join_by_default`), the intervals of a missing endpoint
/// (`join_endpoints_missing`), the sorts that memory refused
/// (`join_sort_memory`), the rules kept and
/// left (`join_rules`), the column types changed (`join_types`), the type `x_type` of
/// `x` that a sensitive key of `y` makes the result leave (`type_changed`), and the
/// share of the memory limit (`memory_share`). A message that the join gives
/// replaces the note of its kind; `verbosity = 0` adds none.
pub(crate) fn note_join(m: JoinMessages<'_>, function: &str, x_type: &str) {
    if MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| {
        let n = &mut p.borrow_mut().notes;
        n.default_keys = m
            .default_keys
            .cloned()
            .map(DefaultNote::Join)
            .or(n.default_keys.take());
        n.endpoints = m.endpoints.cloned().or(n.endpoints.take());
        n.sort_memory = m.sort_memory.cloned().or(n.sort_memory.take());
        n.rules = m.rules.cloned().map(RulesNote::Join).or(n.rules.take());
        n.types = m.types.cloned().map(TypesNote::Join).or(n.types.take());
        n.remarked = TypeChanged::of_join(function, x_type, m.remarked)
            .map(TypesNote::Changed)
            .or(n.remarked.take());
        n.memory = m.memory.cloned().or(n.memory.take());
    });
}

/// Notes the missing values of the rule by which the call chose rows, for the
/// call's message of the kind `cost` (`rule_aggregate_na` where an aggregate is
/// missing, and otherwise `rule_rows_missing`), which the C routine that ends the call raises as it raises the changes; `verbosity =
/// 0` adds none.
pub(crate) fn note_rows_missing(note: RowsNote) {
    if MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.rows_missing = Some(note));
}

/// Notes where the calculations of the call of `function` give `NaN`, for the call's
/// messages of the kind `cost` (`calculation_nan`), one for each column; `verbosity = 0`
/// adds none.
pub(crate) fn note_nan(function: &str, nan: Vec<CalculationNan>) {
    if nan.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.nan = Some((function.to_string(), nan)));
}

/// Notes the id columns that a pivot takes where the call gives no `by`, for
/// the call's message of the kind `default` (`pivot_by_default`), which the C
/// routine that ends the call raises as it raises the changes; `verbosity =
/// 0` adds none.
pub(crate) fn note_pivot_by_default(d: PivotByDefault) {
    if MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.default_keys = Some(DefaultNote::Pivot(d)));
}

/// Notes the new columns of a pivot that store the optional form of their
/// sources' types, for the call's message of the kind `types`
/// (`pivot_types`), which the C routine that ends the call raises as it
/// raises the changes; a pivot whose new columns keep their sources' types,
/// and `verbosity = 0`, add none.
pub(crate) fn note_pivot_types(t: PivotTypes) {
    if t.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.types = Some(TypesNote::Pivot(t)));
}

/// Notes the calls of typed functions whose body is R code that the running
/// call made, for the call's message of the kind `cost` (`calls_in_host`),
/// which the C routine that ends the call raises as it raises the changes;
/// `verbosity = 0` adds none.
pub(crate) fn note_host_calls(c: HostCalls) {
    if c.is_empty() || MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.host_calls = Some(c));
}

/// Notes the memory of a call that needed more than half its limit, for the
/// call's message of the kind `cost` (`memory_share`), which the C routine
/// that ends the call raises as it raises the changes; `verbosity = 0` adds
/// none.
pub(crate) fn note_memory_share(m: MemoryShare) {
    if MODE.with(Cell::get) == SILENT {
        return;
    }
    OWN.with(|p| p.borrow_mut().notes.memory = Some(m));
}

/// Enters the mode `mode` for the changes that the routines of the running
/// call add, 1 the changes that a permission argument asked for, 2 none, and
/// 0 every change, and the permission arguments of its validation
/// ([`options()`]), each nonzero where given: `reorder_levels`,
/// `round_to_microsecond`, `convert_zones`, `remove_attributes`, and
/// `drop_members`. Within another call's, the stricter mode and each
/// permission of either hold. Returns the state before, which
/// [`r8_conversion_leave()`] restores. C calls it (`r8_c_enter()` in
/// `view.c`), so that the entry of each call of R8 costs one `.Call()`.
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_enter(
    mode: c_int,
    reorder_levels: c_int,
    round_to_microsecond: c_int,
    convert_zones: c_int,
    remove_attributes: c_int,
    drop_members: c_int,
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
                | bit(convert_zones, CONVERT_ZONES)
                | bit(remove_attributes, REMOVE_ATTRIBUTES)
                | bit(drop_members, DROP_MEMBERS),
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

/// Takes the messages of the running call.
fn take_own() -> Pending {
    OWN.with(|p| {
        let mut p = p.borrow_mut();
        if p.is_empty() {
            Pending::default()
        } else {
            std::mem::take(&mut *p)
        }
    })
}

/// Collects the messages of the calls that run while it lives, which the end
/// of each adds (`r8_conversion_collect()`), for the call that opened it. The
/// messages that this call had are its entry's first, so that none waits
/// while its typed functions run. A hold dropped without [`Hold::keep()`], by
/// a routine that refuses, drops its entry and the call's own messages, and
/// leaves those of the holds around it.
pub(crate) struct Hold {
    kept: bool,
}

impl Hold {
    pub(crate) fn new() -> Hold {
        COLLECT.with(|c| c.borrow_mut().push(take_own()));
        Hold { kept: false }
    }

    /// Ends the hold and gives its messages to the call.
    pub(crate) fn keep(mut self) {
        self.kept = true;
    }
}

impl Drop for Hold {
    fn drop(&mut self) {
        let mut all = COLLECT.with(|c| c.borrow_mut().pop()).unwrap_or_default();
        let own = take_own();
        if self.kept {
            all.append(own);
            OWN.with(|p| *p.borrow_mut() = all);
        }
    }
}

/// The value of `f`, which runs R code that may call R8, or a service that a
/// package's code calls: the messages of the running call are set aside, so
/// that `f` neither raises nor clears them, and return after it in place of
/// those that `f` leaves. The code runs without the call's permissions, which
/// the caller gave for the call's own arguments, and states its changes,
/// unless the call is at `verbosity = 0`.
pub(crate) fn aside<T>(f: impl FnOnce() -> T) -> T {
    let own = take_own();
    let (mode, permit) = (MODE.with(Cell::get), PERMIT.with(Cell::get));
    if mode == EXPLICIT {
        MODE.with(|m| m.set(0));
    }
    PERMIT.with(|p| p.set(0));
    let out = f();
    MODE.with(|m| m.set(mode));
    PERMIT.with(|p| p.set(permit));
    OWN.with(|p| *p.borrow_mut() = own);
    out
}

/// The number of open holds, for [`cut()`].
pub(crate) fn holds() -> usize {
    COLLECT.with(|c| c.borrow().len())
}

/// Ends the calls that a jump of R left: the holds above the `holds`
/// outermost, and the messages of the call that ran.
pub(crate) fn cut(holds: usize) {
    COLLECT.with(|c| c.borrow_mut().truncate(holds));
    r8_conversion_clear();
}

/// Whether the call has a message to raise or to collect. A C routine calls it
/// once the Rust routine of the call has returned, and R8's `r8_inform()`
/// raises the message.
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_pending() -> c_int {
    c_int::from(OWN.with(|p| !p.borrow().is_empty()))
}

/// Gives the messages of the call to the innermost open hold, and returns
/// whether one is open; a call outside a hold raises its messages.
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_collect() -> c_int {
    COLLECT.with(|c| {
        let mut c = c.borrow_mut();
        let Some(top) = c.last_mut() else { return 0 };
        top.append(take_own());
        1
    })
}

/// Whether the call has messages, each printed by R's current command: each
/// of its changes, and the kind and the function of each message of its notes
/// ([`Notes`]), so that a call that no handler hears is counted
/// (`r8_conversion_count()`).
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_is_repeated() -> c_int {
    MESSAGES.with(|m| {
        let m = m.borrow();
        OWN.with(|p| {
            let mut p = p.borrow_mut();
            if p.is_empty() || !(p.changes.is_empty() || m.throttle.has_printed(&p.changes)) {
                return 0;
            }
            c_int::from(p.notes.build().iter().all(|d| {
                let (kind, fun) = noted_key(d);
                m.has_noted(kind, fun)
            }))
        })
    })
}

/// Clears the messages of the running call: of one at `verbosity = 0`, which
/// neither signals nor counts them, of a dry run, and of one that an error
/// ends. The messages that a hold collects stay.
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_clear() {
    drop(take_own());
}

/// Counts the call's messages, which it clears, in the throttle of R's
/// current command, for a call whose messages the command has printed
/// (`r8_conversion_is_repeated()`) and that no handler hears: its changes, and
/// each message of its notes by kind and function, as `r8_notes_throttle()`
/// counts it.
#[unsafe(no_mangle)]
pub extern "C" fn r8_conversion_count() {
    let Pending {
        changes: c,
        mut notes,
    } = take_own();
    let notes = notes.take();
    MESSAGES.with(|m| {
        let mut m = m.borrow_mut();
        if !c.is_empty() {
            m.count(c);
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
    for e in rtemis_r8::diagnostic::catalog::entries() {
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
/// `NULL` without changes.
///
/// @param each Logical: Whether the message lists each change, at a verbosity
///   of 2 and above, rather than grouping the changes by kind.
/// @return A condition, a list (the record), or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_conversion_take(each: bool) -> Robj {
    let c = OWN.with(|p| std::mem::take(&mut p.borrow_mut().changes));
    if c.is_empty() {
        return ().into();
    }
    MESSAGES.with(|m| {
        let mut m = m.borrow_mut();
        let form = Form {
            each,
            hidden: crate::rview::hides_values(),
        };
        if let Some(at) = m.kept.iter().position(|(k, f, _)| *k == c && *f == form) {
            let entry = m.kept.remove(at);
            let cond = entry.2.clone();
            m.kept.insert(0, entry);
            return cond;
        }
        let record = c.record(&crate::rview::refusal_syntax(), each);
        let rows = changes_frame(&c);
        m.building = Some((c, form));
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
        if let Some((c, form)) = m.building.take() {
            m.kept.insert(0, (c, form, cond));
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
                false => {
                    m.hidden |= crate::rview::hides_values();
                    0
                }
                true if first => 2,
                true => 1,
            },
            None => 1,
        }
    })
}

/// Clears the messages of the call, which an error ends
/// (`r8_conversion_clear()`).
///
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_conversion_drop() {
    r8_conversion_clear();
}

/// The records of the call's messages beside its changes, which it clears
/// (`Notes`), in the order in which R raises them.
///
/// @return A list of records.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_notes_take() -> List {
    // The text of the user's call is read by R code, which may call R8.
    let notes = OWN.with(|p| std::mem::take(&mut p.borrow_mut().notes));
    let records = notes.take_written();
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
    let kind = summary_key(kind, code);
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

/// Ends R's top-level command for R8's messages: the record of the summary
/// of its counted conversions (`Throttle::end()`), then the records of the
/// summaries of its other counted messages (`rtemis_r8::table::summaries()`);
/// the throttles and the kept conditions start empty for the next command.
///
/// @return A list of records, empty where the command counted no call.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_messages_end() -> List {
    MESSAGES.with(|m| {
        let mut m = m.borrow_mut();
        m.kept.clear();
        m.building = None;
        m.noted_printed.clear();
        let mut syntax = crate::rview::refusal_syntax();
        syntax.hidden |= std::mem::take(&mut m.hidden);
        let mut records: Vec<_> = m.throttle.end(&syntax, false).into_iter().collect();
        let counted = std::mem::take(&mut m.noted_counted);
        records.extend(summaries(&counted, crate::message::HOST, &RSyntax));
        List::from_values(records.iter().map(crate::diagnostic::record_r))
    })
}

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
///
/// @param phase Character \{"start", "end"\}: The line's phase.
/// @param nested Logical: Whether another map was open at the map's start.
/// @param wall Number: The map's wall seconds, for an end line.
/// @param cpu Number: The CPU seconds of the process over the map, for an
///   end line; `NA` where the system gives none.
/// @return An integer.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_map_throttle(phase: &str, nested: bool, wall: f64, cpu: Rfloat) -> i32 {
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
                let sum = if *n == 0 { Some(0.0) } else { *c };
                *c = sum.zip(Option::<f64>::from(cpu)).map(|(c, cpu)| c + cpu);
                *n += 1;
                *w += wall;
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
/// time, and CPU time, each the record `map_completed_repeated`; the counts
/// start empty for the next command.
///
/// @return List: The records, empty where the command counted no end
///   line.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_maps_end() -> List {
    MESSAGES.with(|m| {
        let counted = std::mem::take(&mut m.borrow_mut().maps_counted);
        let ends = counted.into_iter().enumerate().filter(|(_, c)| c.0 > 0);
        ends.map(|(i, (n, wall, cpu))| crate::message::maps_completed(i == 1, n, wall, cpu))
            .collect()
    })
}

/// The changes of a call as a data frame, one row for each: `subject`, the
/// type or function, `returned`, `path`, the JSON Pointer of the value
/// changed, and `where`, its path as R writes it, as a problem's columns state
/// them (both empty for the value itself), `code`, `count` (`NA` for a change
/// of no items, such as a factor's levels), `from`, and `to`.
fn changes_frame(c: &Conversions) -> Robj {
    let hidden = crate::rview::hides_values();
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
        col(&|r| rtemis_r8::problem::pointer(&positioned(&r.segments, hidden))),
        col(&|r| rtemis_r8::problem::r::r_path(&positioned(&r.segments, hidden))),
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
    fn r8_conversion_drop;
    fn r8_notes_take;
    fn r8_notes_throttle;
    fn r8_messages_end;
    fn r8_map_throttle;
    fn r8_maps_end;
}
