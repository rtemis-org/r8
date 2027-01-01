//! Columns computed by an expression of the rule dialect, and summaries of
//! the groups of a table's rows.
//!
//! [`compute`] evaluates expressions over the rows of a table: a column of
//! every row, in which an aggregate is over all rows or over the row's group,
//! or, for a summary, a column of one value for each group. Groups are the
//! distinct values of key columns, numbered in the order of [`r8sort()`]'s
//! keys: ascending, missing last, strings by code point, factors by level.
//! [`expand`] expands each expression that holds `each()` into one
//! expression for each column of its selection, and names the columns.
//!
//! An expression calls a typed function through the host's [`Functions`]:
//! once over all rows, or once for each group, with the cells of the group
//! for each parameter of `vec(T)` and a constant for each scalar parameter.
//!
//! [`r8sort()`]: crate::rules

use std::borrow::Cow;
use std::collections::HashMap;
use std::hash::{BuildHasher, Hash};
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::Instant;

use super::compile::{ArgValue, Calc, Expr, Op, RowScope, Rows, RuleError, compile_calc};
pub use super::each::{
    Column, Considered, Entry, Expanded, Expansion, LeftOut, Naming, SelectItem, SelectItemsFault,
    Selection, holds_each,
};
use super::eval::Scalar;
use super::extremes::ExtremeBatch;
use super::kernel::Kernel;
use super::nan_causes::ComparedNan;
use super::rows::{
    Block, Eval, Groups, Held, MISSING, NA_NUMBER, Named, Placed, RowError, RowsNotEvaluated,
    typed_column,
};
use super::sums::SumBatch;
use super::{NanMeaning, Ty, TypeLookup, Undefined};
use crate::access::{Access, is_na_real};
use crate::diagnostic::{Object, PairKind, Received, Refusal, Suggestion};
use crate::ir::{ColumnDef, FieldType, Logic, TableDef};
use crate::memory::{
    self, Budget, GROUP_INDEX, GROUPING, MemoryLimit, MemoryRefusal, bytes, refusal_of, rows_text,
    try_push, try_reserve, try_vec, try_with_capacity, try_zeros,
};
use crate::message::{group_digits, pluralize};
use crate::metadata::ColumnKind;
use crate::name::QualifiedName;
use crate::name_index::NameIndex;
use crate::problem::Syntax;
use crate::table::keys::{self, KeyMap, MISSING_KEY, NAN_KEY, double_key, integer_key};

/// The rows of a block: 4,096 doubles, 32 KiB, an operand that stays in the
/// cache.
const BLOCK: usize = 4096;

/// The kind of a computed column.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Kind {
    /// A logical.
    Logical,
    /// An integer: `n()`, `count()`, and a choice among integers.
    Integer,
    /// A double.
    Double,
    /// A string.
    Character,
    /// A date.
    Date,
    /// A date-time.
    DateTime,
    /// A civil date-time.
    Civil,
}

impl Kind {
    /// The type of a computed column of the kind: the default type of the
    /// kind as a column of a table ([`ColumnKind::default_type`]).
    pub fn column_type(self) -> FieldType {
        self.column_kind().default_type().expect(
            "every kind but a factor has a default type, and no computed column is a factor",
        )
    }

    /// The kind of a table's column of the kind, whose
    /// [`ColumnKind::base_type`] names it: `"posixct"` for
    /// [`Kind::DateTime`].
    pub fn column_kind(self) -> ColumnKind {
        match self {
            Kind::Logical => ColumnKind::Logical,
            Kind::Integer => ColumnKind::Integer,
            Kind::Double => ColumnKind::Double,
            Kind::Character => ColumnKind::Character,
            Kind::Date => ColumnKind::Date,
            Kind::DateTime => ColumnKind::DateTime,
            Kind::Civil => ColumnKind::CivilDatetime,
        }
    }

    /// The kind with its article, for a message: "a civil date-time".
    pub fn noun(self) -> &'static str {
        match self {
            Kind::Logical => "a logical",
            Kind::Integer => "an integer",
            Kind::Double => "a double",
            Kind::Character => "a string",
            Kind::Date => "a date",
            Kind::DateTime => "a date-time",
            Kind::Civil => "a civil date-time",
        }
    }
}

/// The cells of a computed column; `None`, or `NA_NUMBER` for a double, is
/// missing.
#[derive(Debug, Clone, PartialEq)]
pub enum Data {
    /// Logicals.
    Logical(Vec<Option<bool>>),
    /// Integers.
    Integer(Vec<Option<i32>>),
    /// Doubles, `NA_NUMBER` where missing.
    Double(Vec<f64>),
    /// Strings.
    Character(Vec<Option<String>>),
    /// Days since 1970-01-01.
    Date(Vec<Option<i64>>),
    /// Microseconds since 1970-01-01T00:00:00Z.
    DateTime(Vec<Option<i64>>),
    /// Microseconds since the civil reading 1970-01-01T00:00:00.
    Civil(Vec<Option<i64>>),
}

/// A column that an expression computes.
#[derive(Debug, Clone, PartialEq)]
pub struct Computed {
    /// The column's kind.
    pub kind: Kind,
    /// The unit that the compiler infers.
    pub unit: Option<String>,
    /// The cells, or `None` where they are in the host's buffer
    /// ([`Output::doubles`]).
    pub data: Option<Data>,
    /// For a column of date-times, their zone, fixed before any row is
    /// evaluated (`rules::zones`): a name of the IANA database bundled in the
    /// crate, or `None` where it is unset; `None` for a column of another
    /// kind.
    pub zone: Option<Box<str>>,
    /// For a column of strings that `weekday_name()` or `month_name()` gives, and for which
    /// the call states no type, the names in their order: the column is an ordered factor of
    /// these levels, whatever its cells hold. `None` for another column.
    pub levels: Option<&'static [&'static str]>,
    /// For a column of doubles in the host's buffer, the values other than
    /// numbers and missing cells that it holds, found in the loops that write
    /// each block; a cell that its state then makes missing may count, so the
    /// finding errs toward a check. `None` for another column.
    pub non_finite: Option<NonFinite>,
    /// Whether the expression reads a sensitive column, whatever it computes of it: a mean
    /// of the column is sensitive, and `n()`, which reads no column, is not.
    pub sensitive: bool,
    /// The cells of the column that are `NaN` through an operation of the expression, for
    /// the message `calculation_nan`.
    pub nan: Option<NanFound>,
    /// Where a comparison of the expression met a `NaN`, for the messages `comparison_nan`,
    /// one for the expression and one for each of its aggregates, with the first row of the
    /// first group for places that are groups.
    pub compared: Vec<(ComparedNan, Option<usize>)>,
}

/// The places where an operation of an expression gives `NaN` of operands that are not.
#[derive(Debug, Clone, PartialEq)]
pub struct NanFound {
    /// The first place, from 0, the number of places, and the cause in the first: rows, or
    /// the groups of a summary.
    pub found: RowError,
    /// The number of rows, or of groups.
    pub of: usize,
    /// The first row of the first group, for places that are groups.
    pub first_row: Option<usize>,
    /// The expression that gives a missing value in those places, where one comparison
    /// states the fault.
    pub guarded: Option<Box<Logic>>,
    /// The infinite cells that the expression reads in the first row, for the cause
    /// [`Undefined::InfiniteValues`]; none for groups, and none of a sensitive column.
    pub infinite: Vec<(String, f64)>,
}

impl Computed {
    /// The column type of the column: `stated`, the type that the call states
    /// for it (`calc(type = )`), or else the default type of its kind
    /// ([`Kind::column_type`]), of a column of date-times in its zone, and that of an
    /// ordered factor for a column with levels.
    pub fn column_type(&self, stated: Option<&FieldType>) -> FieldType {
        kind_type(self.kind, &self.zone, self.levels, stated)
    }
}

/// What [`kinds()`] gives of the column that an expression computes.
#[derive(Debug, Clone, PartialEq)]
pub struct ComputedType {
    /// The column's type.
    pub ty: FieldType,
    /// The unit that the compiler infers.
    pub unit: Option<String>,
    /// Whether the expression reads a sensitive column ([`Computed::sensitive`]).
    pub sensitive: bool,
}

/// Whether `calc` reads a sensitive column.
fn reads_sensitive(calc: &Calc) -> bool {
    calc.rows.cells.iter().any(|c| c.sensitive)
}

/// The column type of a computed column of the kind `kind`, whose date-times
/// are in the zone `zone` and whose strings are the names `levels`: `stated`, or else the
/// default type of the kind, or an ordered factor of the levels, whose cells can be missing.
fn kind_type(
    kind: Kind,
    zone: &Option<Box<str>>,
    levels: Option<&[&str]>,
    stated: Option<&FieldType>,
) -> FieldType {
    match (stated, levels) {
        (Some(t), _) => t.clone(),
        (None, Some(levels)) => FieldType::of_option(FieldType::Factor {
            levels: levels.iter().map(|&l| l.into()).collect(),
            ordered: true,
        }),
        (None, None) => in_zone(kind.column_type(), zone),
    }
}

/// The values of a column of doubles other than finite numbers and missing
/// cells.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct NonFinite {
    /// An infinity.
    pub infinite: bool,
    /// A NaN other than R's missing value.
    pub nan: bool,
}

/// The argument of one parameter in a call of a typed function, for one
/// group of rows or for all rows.
#[derive(Debug, Clone, Copy)]
pub enum Argument<'c> {
    /// The cells of the table's column `name` in the rows `rows`, in order.
    Column {
        /// The column.
        name: &'c str,
        /// The rows, from 0.
        rows: &'c [u32],
    },
    /// The cells that an expression computes, in the rows `rows`.
    Cells {
        /// The cells of every row.
        data: &'c Data,
        /// The rows, from 0.
        rows: &'c [u32],
        /// For cells of date-times, their zone, fixed when the expression
        /// compiled (`rules::zones`): a name of the bundled database, or
        /// `None` where it is unset; `None` for cells of another kind.
        zone: Option<&'c str>,
    },
    /// A constant, as the expression writes it.
    Constant(&'c Logic),
    /// The parameter's default, a literal of its type, which the expression
    /// omits; a host reads it through [`crate::ir::LiteralRef`].
    Default(&'c crate::ir::Literal),
}

/// The value of a call of a typed function: one value of its return type.
#[derive(Debug, Clone, PartialEq)]
pub enum CallValue {
    /// A missing value, of a return type of `option()`.
    Missing,
    /// A logical.
    Logical(bool),
    /// An integer or a double.
    Number(f64),
    /// A string.
    Text(String),
    /// Days since 1970-01-01.
    Date(i64),
    /// Microseconds since 1970-01-01T00:00:00Z.
    DateTime(i64),
    /// Microseconds since the civil reading 1970-01-01T00:00:00.
    Civil(i64),
}

impl CallValue {
    /// The value's kind with its article, for a message: "a number".
    pub fn noun(&self) -> &'static str {
        match self {
            CallValue::Missing => "a missing value",
            CallValue::Logical(_) => "a logical",
            CallValue::Number(_) => "a number",
            CallValue::Text(_) => "a string",
            CallValue::Date(_) => "a date",
            CallValue::DateTime(_) => "a date-time",
            CallValue::Civil(_) => "a civil date-time",
        }
    }
}

/// The arguments of one call of a typed function, each by its parameter's
/// name, in the order of the parameters.
pub type Call<'c> = Vec<(&'c str, Argument<'c>)>;

/// A call of a typed function that is an error.
#[derive(Debug, Clone, PartialEq)]
pub struct CallFailed {
    /// The call, by its place among the calls.
    pub at: usize,
    /// The call's message.
    pub message: String,
}

/// What a call of a typed function gives in place of one value of a column,
/// which the host states and the call's message words.
#[derive(Debug, Clone, Copy, PartialEq)]
#[non_exhaustive]
pub enum NotCallValue {
    /// Another number of values than one.
    Count(usize),
    /// A civil date-time of a fraction of a microsecond: its microseconds.
    CivilFraction(f64),
    /// A value of another kind than [`CallValue`] holds.
    Kind,
}

impl std::fmt::Display for NotCallValue {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            NotCallValue::Count(n) => {
                write!(f, "the function gives {} values, and a call gives one", group_digits(*n as u64))
            }
            NotCallValue::CivilFraction(m) => write!(
                f,
                "the function gives a civil date-time of {m} microseconds, which is not a whole number of microseconds"
            ),
            NotCallValue::Kind => f.write_str(
                "the function gives a value that is not a logical, a number, a string, a date, or a date-time",
            ),
        }
    }
}

/// The host's calls of typed functions.
pub trait Functions {
    /// The values of `function` for each of `calls`, in order, one for each
    /// group; the first call that is an error stops the others.
    fn call(
        &self,
        function: &QualifiedName,
        calls: &[Call<'_>],
    ) -> Result<Vec<CallValue>, CallFailed>;

    /// Called before the calls of the expression at the place `at` of the
    /// expressions computed, so that a host can name the column of a call.
    fn expression(&self, _at: usize) {}
}

/// A host that calls no typed function.
pub struct NoFunctions;

impl Functions for NoFunctions {
    fn call(&self, function: &QualifiedName, _: &[Call<'_>]) -> Result<Vec<CallValue>, CallFailed> {
        Err(CallFailed {
            at: 0,
            message: format!("`{function}()` is called where the host calls no typed function"),
        })
    }
}

/// Why expressions compute no columns.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum NotComputed {
    /// Entry `at` of [`expand`] is refused: a selection of its `each()`, or
    /// the names of its columns; paths are into its expression.
    Entry {
        /// The entry's place.
        at: usize,
        /// Its errors.
        errors: Vec<RuleError>,
    },
    /// Expression `at` does not fit the columns; paths are into it.
    Rule {
        /// The expression's place.
        at: usize,
        /// Its errors.
        errors: Vec<RuleError>,
    },
    /// Expression `at` is an error in a row, or, for a summary, a group.
    Row {
        /// The expression's place.
        at: usize,
        /// The first row, or group, with an error.
        error: RowError,
        /// For a summary with keys, the first row of the group, from 0.
        first_row: Option<usize>,
        /// The expression that gives a missing value there, where one comparison states
        /// the fault: `if n == 0 { missing } else { x / n }` for `x / n`.
        guarded: Option<Box<Logic>>,
    },
    /// A call of a typed function in expression `at` is an error.
    Call {
        /// The expression's place.
        at: usize,
        /// The function's qualified name.
        function: String,
        /// The group of the call, from 0, or 0 for all rows.
        group: usize,
        /// The first row of the group, when there are groups.
        first_row: Option<usize>,
        /// The call's message.
        message: String,
    },
    /// A key column does not group rows.
    Key(KeyError),
    /// The memory of the grouping of the rows, or of a computed column, is
    /// refused ([`GroupingMemory`]); boxed, as the need and the reading are larger than the other errors.
    Memory(Box<GroupingMemory>),
    /// The table does not read.
    Table(super::rows::TableNotRead),
    /// One of R8's own checks failed, such as the groups of a pivot's cells
    /// that its host gives ([`crate::diagnostic::tables::Check`]).
    Internal(crate::diagnostic::tables::Check),
}

impl NotComputed {
    /// The refusal of an evaluation that gives no result: [`NotComputed::Table`]
    /// of the evaluator's refusal.
    pub(super) fn unread(e: RowsNotEvaluated) -> NotComputed {
        NotComputed::Table(super::rows::TableNotRead::Rows(e))
    }
}

/// Why the rows of a table are not grouped by its keys ([`groups_of()`]): a
/// key, the table, or the memory of the grouping. A computation states it as
/// [`NotComputed`].
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum NotGrouped {
    /// A key named twice, that is no column, or whose cells do not read.
    Key(KeyError),
    /// The table does not read.
    Table(super::rows::TableNotRead),
    /// The memory of the grouping is refused.
    Memory(Box<GroupingMemory>),
}

impl From<NotGrouped> for NotComputed {
    fn from(e: NotGrouped) -> NotComputed {
        match e {
            NotGrouped::Key(k) => NotComputed::Key(k),
            NotGrouped::Table(t) => NotComputed::Table(t),
            NotGrouped::Memory(m) => NotComputed::Memory(m),
        }
    }
}

/// A computation over the groups of a table's rows whose grouping the memory
/// refuses, before the grouping allocates by the data or as it allocates the
/// index of the groups: a need of the grouping above the limit of the call's
/// budget, or an allocation of the grouping that the allocator refused
/// ([`groups_of()`]); or a computed column that the allocator refused, which
/// names no key. It is the refusal of the call's function, such as
/// `summarize_memory` of `r8summarize()`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GroupingMemory {
    /// The qualified name of the call's function, such as `R8::summarize`.
    pub function: String,
    /// The refusal of the memory, with the need by part.
    pub memory: MemoryRefusal,
    /// The rows of the table.
    pub rows: u64,
    /// The key columns; empty for the refusal of a computed column.
    pub keys: Vec<String>,
}

impl Refusal for GroupingMemory {
    fn code(&self) -> String {
        refusal_of(&self.function).0.to_string()
    }

    fn kind(&self) -> PairKind {
        PairKind::Value
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        let subject = refusal_of(&self.function).1;
        self.memory.headline(subject, Some(&self.function), s)
    }

    fn expected(&self, s: &dyn Syntax) -> String {
        self.memory.expected(s)
    }

    fn received(&self, s: &dyn Syntax) -> Received {
        let keys: Vec<String> = self.keys.iter().map(|k| s.name(k)).collect();
        let by = match keys.is_empty() {
            true => String::new(),
            false => format!(" by {}", keys.join(", ")),
        };
        Received {
            text: Some(format!(
                "{}; the {} of {}{by}",
                self.memory.need_text(),
                pluralize(self.rows, "row", "rows"),
                s.name("x"),
            )),
            ..Received::of(Object::Other)
        }
    }

    fn detail(&self, s: &dyn Syntax) -> Option<String> {
        self.memory.detail(|| rows_text(self.rows, s))
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        let mut out = Vec::new();
        if self.keys.len() > 1 {
            out.push(Suggestion::words(format!(
                "group by fewer key columns with {}",
                s.name("by")
            )));
        }
        out.extend(self.memory.suggestion(s));
        out
    }

    fn function(&self) -> Option<String> {
        Some(self.function.clone())
    }
}

/// Why a key column does not group rows.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum KeyError {
    /// A name that the keys hold twice; `at` is its second place, from 0.
    Repeated {
        /// The name.
        name: String,
        /// Its second place among the keys, from 0.
        at: usize,
    },
    /// A name that is no column of the table.
    Unknown {
        /// The name.
        name: String,
        /// The columns of the table.
        columns: Vec<String>,
    },
    /// A column whose cells do not read.
    Unread {
        /// The column.
        name: String,
        /// Why its cells do not read.
        why: super::rows::TableNotRead,
    },
}

impl KeyError {
    /// The error in words, as a plan states it.
    pub fn text(&self) -> String {
        match self {
            KeyError::Repeated { name, .. } => format!("`{name}` is a key once"),
            KeyError::Unknown { name, columns } => {
                let near = crate::name::nearest(name, columns.iter().map(String::as_str))
                    .map(|n| format!("; the nearest column is `{n}`"))
                    .unwrap_or_default();
                format!("`{name}` is not a column of the table{near}")
            }
            KeyError::Unread { why, .. } => why.text(&crate::problem::Neutral),
        }
    }
}

/// The argument `aggregates` of a table function that computes columns, such
/// as `r8summarize()`, as the host reads it ([`aggregates_fault`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Aggregates<'a> {
    /// One `calc()` value.
    OneCalc,
    /// An object other than a list without a class of one entry or more, a
    /// list whose names hold a missing one included.
    Other,
    /// The entries of a list.
    Entries(&'a [AggregateEntry<'a>]),
}

/// An entry of the list `aggregates`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AggregateEntry<'a> {
    /// Its name, `""` for an entry without one.
    pub name: &'a str,
    /// Whether it is a `calc()` value.
    pub calc: bool,
    /// Whether it is a `calc()` value whose expression is a text, as
    /// `calcs(n(), by = "id")` gives the entry `by`.
    pub text: bool,
}

/// What a table function refuses of its argument `aggregates`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AggregatesFault {
    /// One `calc()` value in place of a list of them (`aggregates_not_list`).
    OneCalc,
    /// No list of `calc()` values (`not_calcs`).
    NotCalcs,
    /// The entry `at`, from 0, named `by`: the argument `by` written inside
    /// the list (`by_in_aggregates`).
    By {
        /// The entry's place.
        at: usize,
    },
    /// The entry `at`, from 0, which is no `calc()` value (`not_calc`).
    NotCalc {
        /// The entry's place.
        at: usize,
    },
}

/// The fault of the argument `aggregates`, in this order: one `calc()` value;
/// no list of them; the first entry that is no `calc()` value, which is
/// [`AggregatesFault::By`] where it is named `by`; and the first entry named
/// `by`, where its expression is a text. `None` where the argument is a list
/// of `calc()` values.
pub fn aggregates_fault(aggregates: Aggregates<'_>) -> Option<AggregatesFault> {
    let entries = match aggregates {
        Aggregates::OneCalc => return Some(AggregatesFault::OneCalc),
        Aggregates::Other => return Some(AggregatesFault::NotCalcs),
        Aggregates::Entries(e) => e,
    };
    if let Some(at) = entries.iter().position(|e| !e.calc) {
        return Some(if entries[at].name == "by" {
            AggregatesFault::By { at }
        } else {
            AggregatesFault::NotCalc { at }
        });
    }
    entries
        .iter()
        .position(|e| e.name == "by")
        .filter(|&at| entries[at].text)
        .map(|at| AggregatesFault::By { at })
}

/// What [`compute`] gives: the groups of the rows, by the keys, and the
/// columns.
#[derive(Debug, Clone)]
pub struct Outcome {
    /// The groups, when keys are given: those of [`Grouping::Given`], shared.
    pub groups: Option<Arc<Groups>>,
    /// The rows of the table.
    pub rows: usize,
    /// The computed columns, in the order of the expressions.
    pub columns: Vec<Computed>,
}

/// The index of the groups of one grouping of rows as it allocates: the
/// bytes that it holds, which each allocation of the index admits with its
/// own bytes by the call's budget ([`Budget::admit()`], the part
/// [`GROUP_INDEX`]) before it is made. A direct index is admitted at its
/// places times their width once the keys' range is known, and a hash before
/// each growth of its table, which `try_reserve()` then reserves. The threads
/// of a grouping share it.
struct Index<'b> {
    /// The call's budget.
    budget: &'b Budget<'b>,
    /// The bytes that the index holds.
    held: AtomicU64,
}

impl<'b> Index<'b> {
    /// The index of a grouping under `budget`, which holds nothing yet.
    fn new(budget: &'b Budget<'b>) -> Index<'b> {
        Index {
            budget,
            held: AtomicU64::new(0),
        }
    }

    /// The bytes that the index holds.
    fn held(&self) -> u64 {
        self.held.load(Ordering::Relaxed)
    }

    /// Admits `bytes` more than the index holds, and holds them: the refusal
    /// of the budget where the need is above its limit.
    fn take(&self, bytes: u64) -> Result<(), MemoryRefusal> {
        let held = self
            .held
            .fetch_add(bytes, Ordering::Relaxed)
            .saturating_add(bytes);
        self.budget
            .admit(GROUP_INDEX, held)
            .inspect_err(|_| self.give(bytes))
    }

    /// Releases `bytes` that the index freed.
    fn give(&self, bytes: u64) {
        self.held.fetch_sub(bytes, Ordering::Relaxed);
    }

    /// Releases every byte held since the index held `mark`.
    fn back_to(&self, mark: u64) {
        self.held.store(mark, Ordering::Relaxed);
    }

    /// The bytes of the table of a hash of `capacity` entries of keys `K` and
    /// values `V`, and `more` bytes for each entry of the vectors that grow
    /// beside it.
    fn table<K, V>(capacity: usize, more: u64) -> u64 {
        let entry = std::mem::size_of::<(K, V)>() as u64;
        memory::hash_bytes(capacity, entry).saturating_add(bytes(capacity as u64, more))
    }

    /// Room for one more entry in `map`, each of whose entries the index
    /// counts with `more` bytes of the vectors that grow beside it. Where the
    /// map is full, its table after the growth is admitted beside the table
    /// before it, which the growth holds while it moves the entries, and
    /// reserved by `try_reserve()`, whose failure is the refusal
    /// [`MemoryRefusal::Failed`] of [`GROUP_INDEX`].
    #[inline]
    fn room<K: Eq + Hash, V, S: BuildHasher>(
        &self,
        map: &mut HashMap<K, V, S>,
        more: u64,
    ) -> Result<(), MemoryRefusal> {
        if map.len() < map.capacity() {
            return Ok(());
        }
        self.grow(map, more)
    }

    /// The growth of [`Index::room()`].
    #[cold]
    fn grow<K: Eq + Hash, V, S: BuildHasher>(
        &self,
        map: &mut HashMap<K, V, S>,
        more: u64,
    ) -> Result<(), MemoryRefusal> {
        let add = map.capacity().max(3);
        let before = Self::table::<K, V>(map.capacity(), more);
        let after = Self::table::<K, V>(map.len() + add, more);
        self.take(after)?;
        if map.try_reserve(add).is_err() {
            self.give(after);
            return Err(MemoryRefusal::Failed {
                part: GROUP_INDEX,
                bytes: after,
            });
        }
        self.give(before);
        Ok(())
    }

    /// Releases the table of `map`, which is dropped, and `more` bytes for
    /// each of its entries; the vectors that outlive it stay held.
    fn release<K, V, S>(&self, map: &HashMap<K, V, S>, more: u64) {
        self.give(
            Self::table::<K, V>(map.capacity(), 0)
                .saturating_add(bytes(map.capacity() as u64, more)),
        );
    }
}

/// The bytes of a slot of [`HostKeys`]: a host's key and its place.
const HOST_SLOT: u64 = std::mem::size_of::<(usize, u32)>() as u64;

/// The slots of the first table of [`HostKeys`], which hold 3 keys and double
/// from them, so that a grouping of few distinct texts admits a table of about
/// their size.
const HOST_SLOTS: usize = 1 << 2;

/// The keys whose slots [`HostKeys::places()`] reads before it places any.
const HOST_BATCH: usize = 256;

/// The places of the host's keys of a column of texts, which are never 0
/// ([`Access::text_keys()`]), in a table of open addressing: each slot holds a
/// key and its place, `(0, 0)` where it is empty, and a key lies in the first
/// empty slot from the slot of its hash on. The slots are a power of two, at
/// most 3/4 of them full, and the table doubles before it is fuller. The index
/// of the groups admits each table with `more` bytes for each key it can hold,
/// for the vectors that grow beside it, and holds the table before a growth
/// while the keys move.
struct HostKeys {
    /// The slots.
    slots: Vec<(usize, u32)>,
    /// 64 less the base-2 logarithm of the slots: the shift that takes a
    /// slot from a hash.
    shift: u32,
    /// The keys that the table holds.
    len: usize,
    /// The bytes that the index counts for each key that the table can hold.
    more: u64,
}

impl HostKeys {
    /// An empty table of [`HOST_SLOTS`] slots, admitted by `index`.
    fn new(more: u64, index: &Index<'_>) -> Result<HostKeys, MemoryRefusal> {
        Ok(HostKeys {
            slots: Self::table(HOST_SLOTS, more, index)?,
            shift: 64 - HOST_SLOTS.trailing_zeros(),
            len: 0,
            more,
        })
    }

    /// The bytes of a table of `n` slots: the slots, and `more` bytes for each
    /// of the `3n/4` keys that it can hold.
    fn bytes_of(n: usize, more: u64) -> u64 {
        bytes(n as u64, HOST_SLOT).saturating_add(bytes((n / 4 * 3) as u64, more))
    }

    /// `n` empty slots, admitted by `index` and reserved by `try_reserve()`.
    fn table(n: usize, more: u64, index: &Index<'_>) -> Result<Vec<(usize, u32)>, MemoryRefusal> {
        let need = Self::bytes_of(n, more);
        index.take(need)?;
        try_vec(n, (0, 0), GROUP_INDEX).inspect_err(|_| index.give(need))
    }

    /// The slot of the hash of `h`: the high bits of its product with 2^64
    /// over the golden ratio, which spread a host's addresses, aligned and
    /// close together, over the slots.
    #[inline]
    fn home(&self, h: usize) -> usize {
        ((h as u64).wrapping_mul(0x9e37_79b9_7f4a_7c15) >> self.shift) as usize
    }

    /// The place of the key `h`, `None` where the table lacks it.
    #[inline]
    fn get(&self, h: usize) -> Option<u32> {
        let mask = self.slots.len() - 1;
        let mut i = self.home(h);
        loop {
            let (k, at) = self.slots[i];
            if k == h {
                return Some(at);
            }
            if k == 0 {
                return None;
            }
            i = (i + 1) & mask;
        }
    }

    /// Puts the key `h`, which is not 0 and not in the table, with its place
    /// `at` into the first empty slot from the slot of its hash.
    #[inline]
    fn put(&mut self, h: usize, at: u32) {
        let mask = self.slots.len() - 1;
        let mut i = self.home(h);
        while self.slots[i].0 != 0 {
            i = (i + 1) & mask;
        }
        self.slots[i] = (h, at);
    }

    /// Holds the key `h`, which is not 0 and not in the table, with its place
    /// `at`, after the table doubles where it would be more than 3/4 full.
    fn insert(&mut self, h: usize, at: u32, index: &Index<'_>) -> Result<(), MemoryRefusal> {
        if (self.len + 1) * 4 > self.slots.len() * 3 {
            self.grow(index)?;
        }
        self.put(h, at);
        self.len += 1;
        Ok(())
    }

    /// The table of twice the slots, admitted beside the table before it.
    #[cold]
    #[inline(never)]
    fn grow(&mut self, index: &Index<'_>) -> Result<(), MemoryRefusal> {
        let n = self.slots.len();
        let before = std::mem::replace(&mut self.slots, Self::table(2 * n, self.more, index)?);
        self.shift -= 1;
        for &(h, at) in before.iter().filter(|s| s.0 != 0) {
            self.put(h, at);
        }
        index.give(Self::bytes_of(n, self.more));
        Ok(())
    }

    /// Releases the slots, which are dropped; the bytes counted for the
    /// vectors beside them stay held.
    fn release(self, index: &Index<'_>) {
        index.give(bytes(self.slots.len() as u64, HOST_SLOT));
    }

    /// Writes the place of each of the keys `key(0)` to `key(out.len() - 1)`
    /// to `out`: `u32::MAX` for 0, a missing cell; the table's place of a key
    /// that it holds; and for a key new to the table, the place that `new(i)`
    /// gives the key `key(i)`, which the table then holds. Each batch of
    /// [`HOST_BATCH`] keys first reads the slot of each key's hash, reads
    /// independent of one another whose misses of the cache overlap, and then
    /// places its keys; a key found in that slot takes its place without
    /// another read.
    fn places(
        &mut self,
        key: impl Fn(usize) -> usize,
        out: &mut [u32],
        index: &Index<'_>,
        mut new: impl FnMut(usize) -> Result<u32, MemoryRefusal>,
    ) -> Result<(), MemoryRefusal> {
        let mut first = [(0usize, 0u32); HOST_BATCH];
        for lo in (0..out.len()).step_by(HOST_BATCH) {
            let hi = (lo + HOST_BATCH).min(out.len());
            for (i, f) in (lo..hi).zip(first.iter_mut()) {
                *f = self.slots[self.home(key(i))];
            }
            for (i, &(k, at)) in (lo..hi).zip(first.iter()) {
                let h = key(i);
                out[i] = if h == 0 {
                    u32::MAX
                } else if k == h {
                    at
                } else if let Some(at) = self.get(h) {
                    at
                } else {
                    let at = new(i)?;
                    self.insert(h, at, index)?;
                    at
                };
            }
        }
        Ok(())
    }
}

/// The bytes that the index of a grouping of texts counts for each distinct
/// text beside its entry in a hash: the text's place in the vector of the
/// distinct texts, which borrows the host's text where the host holds it in
/// UTF-8.
const TEXT_ENTRY: u64 = std::mem::size_of::<Cow<'static, str>>() as u64;

/// The bytes that the ranks of the distinct texts take for each text
/// (`keys::text_ranks()`): its first bytes as a number, 8; its place and its
/// place in a pass of the sort, 4 each; and its rank, 4.
const TEXT_RANKS: u64 = 8 + 4 + 4 + 4;

/// The bytes of the working memory of a grouping of `n` rows by key columns
/// of the kinds `kinds` ([`groups_of()`]), as the rows bound it: 8 bytes a
/// row for the group of each row and the copy that joins the parts of the
/// threads; the keys of each column, 8 bytes a row, and 8 more for a double,
/// its numbers before they are keys, but for one column of integers or of a
/// factor, whose array of integers or of codes the grouping reads, and one
/// column of texts, 12 bytes a row for the host's key of each text and its
/// rank; and 12 bytes for each group, at most one a row, for its rows, its
/// first row, and the row that it shows. The
/// index of the groups, a direct index or a hash whose size follows from the
/// values that the grouping reads, is admitted as the grouping allocates it
/// ([`memory::GROUP_INDEX`]).
pub fn grouping_bytes(n: u64, kinds: &[Option<ColumnKind>]) -> u64 {
    let keys: u64 = match kinds {
        [Some(ColumnKind::Integer | ColumnKind::Factor { .. })] => 0,
        [Some(ColumnKind::Character)] => 12,
        _ => kinds
            .iter()
            .map(|k| match k {
                Some(ColumnKind::Double) => 16,
                _ => 8,
            })
            .sum(),
    };
    bytes(n, keys.saturating_add(8 + 12))
}

/// The rows whose numbers among the key columns are a negative zero, which
/// shares a group with `0`; `None` where no row is. Only a column of doubles
/// holds such a number, so the others are not read.
fn odd_keys<'a, A: Access<'a>>(
    eval: &Eval<'a, A>,
    keys: usize,
    rows: usize,
) -> Result<Option<Vec<bool>>, MemoryRefusal> {
    let mut odd: Option<Vec<bool>> = None;
    for k in (0..keys).filter(|&k| eval.is_double(k)) {
        for lo in (0..rows).step_by(BLOCK) {
            let hi = (lo + BLOCK).min(rows);
            if let Block::Number(x, s) = eval.cells(k, lo, hi) {
                for (i, &v) in x.all().iter().enumerate() {
                    let is_odd = v.to_bits() == (-0.0_f64).to_bits();
                    if is_odd && s.as_ref().is_none_or(|s| s[i] == 0) {
                        if odd.is_none() {
                            odd = Some(try_vec(rows, false, GROUPING)?);
                        }
                        if let Some(odd) = odd.as_mut() {
                            odd[lo + i] = true;
                        }
                    }
                }
            }
        }
    }
    Ok(odd)
}

/// The keys of the rows of the column `k`, which order as `r8sort()` orders
/// the column. The keys of a column of texts are the ranks of its distinct
/// texts, whose hash and ranks the index of the groups admits.
fn column_keys<'a, A: Access<'a>>(
    eval: &Eval<'a, A>,
    k: usize,
    rows: usize,
    index: &Index<'_>,
) -> Result<Vec<u64>, MemoryRefusal> {
    let mut out: Vec<u64> = try_with_capacity(rows, GROUPING)?;
    if let Some(x) = eval.integers(k) {
        out.extend(x[..rows].iter().map(|&v| {
            if v == i32::MIN {
                MISSING_KEY
            } else {
                integer_key(i64::from(v))
            }
        }));
        return Ok(out);
    }
    if let Some((ranks, _)) = dense_text_ranks(eval, k, rows, index)? {
        out.extend(ranks.into_iter().map(|r| {
            if r == u32::MAX {
                MISSING_KEY
            } else {
                u64::from(r)
            }
        }));
        return Ok(out);
    }
    let mark = index.held();
    // Texts, by the text.
    let mut ranks_of_keys: KeyMap<usize, u32> = KeyMap::default();
    let mut texts: Vec<Cow<'a, str>> = Vec::new();
    let mut ranks_of_texts: TextRanks<'a> = HashMap::default();
    let mut is_text = false;
    // Numbers, which become keys once their kind is known.
    let mut numbers: Vec<f64> = Vec::new();
    for lo in (0..rows).step_by(BLOCK) {
        crate::progress::tick_block();
        let hi = (lo + BLOCK).min(rows);
        let state = |s: &Option<Vec<u8>>, i: usize| s.as_ref().map_or(0, |s| s[i]);
        match eval.cells(k, lo, hi) {
            Block::Number(x, s) => {
                if numbers.capacity() == 0 {
                    try_reserve(&mut numbers, rows, GROUPING)?;
                }
                numbers.extend(
                    x.all().iter().enumerate().map(
                        |(i, &v)| {
                            if state(&s, i) != 0 { NA_NUMBER } else { v }
                        },
                    ),
                )
            }
            Block::Bool(x) => out.extend(
                x.iter()
                    .map(|&v| keys::logical_key((v < 2).then_some(v == 1))),
            ),
            Block::Time(x, s, _) => out.extend(x.iter().enumerate().map(|(i, &t)| {
                if state(&s, i) != 0 || t == i64::MIN {
                    MISSING_KEY
                } else {
                    integer_key(t)
                }
            })),
            Block::Label(codes, levels) => {
                out.extend(codes.iter().map(|&c| keys::level_key(c, levels.len())))
            }
            Block::Text(x, s) => {
                is_text = true;
                let mut host = vec![0usize; hi - lo];
                let by_host = eval.text_keys(k, lo, &mut host);
                for (i, t) in x.into_iter().enumerate() {
                    if state(&s, i) != 0 {
                        out.push(MISSING_KEY);
                        continue;
                    }
                    let known = by_host.then(|| ranks_of_keys.get(&host[i])).flatten();
                    let rank = match known {
                        Some(&rank) => rank,
                        None => {
                            // The one call for a text with a key and without, which
                            // the compiler writes into the loop: a call for each cell
                            // takes 5% of a grouping by distinct texts.
                            let rank = text_rank(t, &mut ranks_of_texts, &mut texts, index)?;
                            if by_host {
                                index.room(&mut ranks_of_keys, 0)?;
                                ranks_of_keys.insert(host[i], rank);
                            }
                            rank
                        }
                    };
                    out.push(u64::from(rank));
                }
            }
            // The cells of a column are no strings that a function wrote.
            Block::One(_) | Block::Nothing(_) | Block::Written(..) => {
                out.extend(std::iter::repeat_n(MISSING_KEY, hi - lo))
            }
        }
    }
    if !numbers.is_empty() {
        // Whole numbers as integers, whose keys are dense; others as doubles;
        // `NaN` and a missing cell by their own keys.
        let whole = numbers
            .iter()
            .all(|v| v.is_nan() || (v.fract() == 0.0 && v.abs() < 9.0e15));
        out.clear();
        out.extend(numbers.iter().map(|&v| match v {
            v if v.is_nan() => double_key(v),
            v if whole => integer_key(v as i64),
            v => double_key(v),
        }));
    }
    if is_text {
        index.take(bytes(texts.len() as u64, TEXT_RANKS))?;
        let (rank, _) = keys::text_ranks(&texts, GROUP_INDEX)?;
        for k in out.iter_mut().filter(|k| **k != MISSING_KEY) {
            *k = u64::from(rank[*k as usize]);
        }
    }
    index.back_to(mark);
    Ok(out)
}

/// The distinct texts of a key, each with its place, under hashbrown's default
/// hasher, foldhash. A text that the host holds in UTF-8 is borrowed.
type TextRanks<'a> = HashMap<Cow<'a, str>, u32, hashbrown::DefaultHashBuilder>;

/// The place of the text `t` among the distinct texts `texts`, which `ranks`
/// maps to their places: a new place where `t` is new, whose entry in
/// `ranks` the index admits before the map grows.
#[inline]
fn text_rank<'a>(
    t: Cow<'a, str>,
    ranks: &mut TextRanks<'a>,
    texts: &mut Vec<Cow<'a, str>>,
    index: &Index<'_>,
) -> Result<u32, MemoryRefusal> {
    if let Some(&rank) = ranks.get(&t) {
        return Ok(rank);
    }
    index.room(ranks, TEXT_ENTRY)?;
    let rank = texts.len() as u32;
    try_push(texts, t.clone(), GROUP_INDEX)?;
    ranks.insert(t, rank);
    Ok(rank)
}

/// The groups of one key column of integers, `i32::MIN` missing, numbered in
/// the order of the integers, the missing last; `None` where their range is
/// too wide for a direct index. Where `levels` is given, the integers are the
/// codes of a factor of that many levels, whose groups are then in the order
/// of the levels, as [`keys::level_key()`] orders them, and a code outside
/// `1..=levels` gives `None`, so that the keys of each column group it as a
/// missing cell. The direct index, the count of each place on each thread
/// that counts, is admitted once the pass of the bounds gives its width.
fn integer_groups(
    x: &[i32],
    levels: Option<usize>,
    threads: usize,
    index: &Index<'_>,
) -> Result<Option<Groups>, MemoryRefusal> {
    let rows = x.len();
    let threads = super::parallel::threads_for(rows, threads);
    // The least and the greatest integer; a missing key, the least `i32`,
    // counts as the greatest for the least, which keeps the loop free of
    // branches.
    let bounds = super::parallel::over_rows(rows, threads, |lo, hi, _| {
        x[lo..hi].iter().fold((i32::MAX, i32::MIN), |(lo, hi), &v| {
            let least = if v == i32::MIN { i32::MAX } else { v };
            (lo.min(least), hi.max(v))
        })
    });
    let (lo, hi) = bounds
        .into_iter()
        .fold((i32::MAX, i32::MIN), |(a, b), (c, d)| (a.min(c), b.max(d)));
    if levels.is_some_and(|n| lo <= hi && (lo < 1 || hi as usize > n)) {
        return Ok(None);
    }
    // The range in 64 bits, so that a target of 32 bits takes the hash where
    // it does not fit.
    let width = if lo > hi {
        1
    } else {
        match usize::try_from(i64::from(hi) - i64::from(lo) + 2) {
            Ok(w) => w,
            Err(_) => return Ok(None),
        }
    };
    if width > DIRECT.max(2 * rows) {
        return Ok(None);
    }
    let place = |v: i32| {
        if v == i32::MIN {
            width - 1
        } else {
            (i64::from(v) - i64::from(lo)) as usize
        }
    };
    // A count of each place for each range of rows, on threads where each
    // range holds `ROWS_PER_PLACE` rows for each place at least.
    let threads = threads
        .min(rows / width.saturating_mul(ROWS_PER_PLACE))
        .max(1);
    if threads == 1 {
        return places_numbered(x, width, place, index).map(Some);
    }
    let mark = index.held();
    let ranges = |f: &RangeWork<'_>| {
        super::parallel::over_rows(rows, threads, |lo, hi, _| f(&x[lo..hi], lo))
    };
    // The count of each place, and of each place on each thread that counts.
    let counting = super::parallel::threads_for(rows, threads) as u64;
    let counts = bytes(width as u64, 4);
    index.take(counts.saturating_mul(1 + counting))?;
    let mut at: Vec<u32> = try_zeros(width, GROUP_INDEX)?;
    for part in ranges(&|xs, _| {
        let mut n: Vec<u32> = try_zeros(width, GROUP_INDEX)?;
        xs.iter().for_each(|&v| n[place(v)] += 1);
        Ok((n, Vec::new()))
    }) {
        let (n, _) = part?;
        at.iter_mut().zip(&n).for_each(|(a, &n)| *a += n);
    }
    index.give(counts.saturating_mul(counting));
    // Each place in use takes its rank, which orders as the integers.
    let mut sizes: Vec<u32> = try_with_capacity(width.min(rows), GROUPING)?;
    for a in at.iter_mut() {
        if *a > 0 {
            sizes.push(*a);
            *a = (sizes.len() - 1) as u32;
        } else {
            *a = u32::MAX;
        }
    }
    let count = sizes.len();
    // Each range numbers its rows and finds the first row of each group in
    // it; the first range that holds a group holds its first row.
    index.take(bytes(count as u64, 4).saturating_mul(counting))?;
    let parts = ranges(&|xs, lo| {
        let mut first = try_vec(count, u32::MAX, GROUP_INDEX)?;
        let mut ids = try_zeros(xs.len(), GROUPING)?;
        number_places(xs, lo, &place, &at, &mut ids, &mut first);
        Ok((ids, first))
    });
    let mut ids = try_with_capacity(rows, GROUPING)?;
    let mut first = try_vec(count, u32::MAX, GROUPING)?;
    for part in parts {
        let (part, firsts) = part?;
        ids.extend_from_slice(&part);
        for (f, &p) in first.iter_mut().zip(&firsts) {
            if *f == u32::MAX {
                *f = p;
            }
        }
    }
    index.back_to(mark);
    Groups::from_parts(ids, sizes, first, GROUPING).map(Some)
}

/// The groups of the keys `x` on one thread, `width` places of a direct
/// index, `place` the place of a key: one pass gives the place of each row,
/// the count of each place, and the first row of each, and each place in use
/// takes its rank, which orders as the integers. Where the places in use are
/// the first ones, as for keys that fill their range without a missing key,
/// each rank is its place, and the rows keep their places; otherwise a second
/// pass gives each row its rank. The index, the count and the first row of
/// each place, is admitted before it is allocated.
fn places_numbered(
    x: &[i32],
    width: usize,
    place: impl Fn(i32) -> usize,
    index: &Index<'_>,
) -> Result<Groups, MemoryRefusal> {
    let mark = index.held();
    index.take(bytes(width as u64, 8))?;
    let mut ids: Vec<u32> = try_zeros(x.len(), GROUPING)?;
    let mut at: Vec<u32> = try_zeros(width, GROUP_INDEX)?;
    let mut first_at = try_vec(width, u32::MAX, GROUP_INDEX)?;
    count_places(x, &place, &mut ids, &mut at, &mut first_at);
    // The places in use, at most the places and the rows.
    let most = width.min(x.len());
    let mut sizes: Vec<u32> = try_with_capacity(most, GROUPING)?;
    let mut first: Vec<u32> = try_with_capacity(most, GROUPING)?;
    for (a, &f) in at.iter_mut().zip(&first_at) {
        if *a > 0 {
            sizes.push(*a);
            first.push(f);
            *a = (sizes.len() - 1) as u32;
        } else {
            *a = u32::MAX;
        }
    }
    drop(first_at);
    let count = sizes.len();
    if !at[..count]
        .iter()
        .enumerate()
        .all(|(p, &a)| a as usize == p)
    {
        for id in &mut ids {
            *id = at[*id as usize];
        }
    }
    drop(at);
    index.back_to(mark);
    Groups::from_parts(ids, sizes, first, GROUPING)
}

/// The loop of [`places_numbered()`]: the place of each key of `x` in `ids`,
/// the count of each place in `at`, and the first row of each place in
/// `first_at`, which holds `u32::MAX` at each place before its first row. A
/// function of its own, so that the compiler keeps its slices in registers;
/// the first row is the least of the rows, as the rows come in order, which
/// keeps the loop free of branches.
#[inline(never)]
fn count_places(
    x: &[i32],
    place: &impl Fn(i32) -> usize,
    ids: &mut [u32],
    at: &mut [u32],
    first_at: &mut [u32],
) {
    // Slices of one length, so that one bounds check covers both.
    let first_at = &mut first_at[..at.len()];
    for (r, (&v, id)) in x.iter().zip(ids.iter_mut()).enumerate() {
        let p = place(v);
        *id = p as u32;
        at[p] += 1;
        first_at[p] = first_at[p].min(r as u32);
    }
}

/// The group of each key of `xs`, a range of rows that starts at the row
/// `lo`, from the group `at` of each place, in `ids`, and the first row of
/// each group in the range in `first`, which holds `u32::MAX` at each group
/// before its first row: the loop of [`integer_groups()`] on one thread,
/// with the form of [`count_places()`].
#[inline(never)]
fn number_places(
    xs: &[i32],
    lo: usize,
    place: &impl Fn(i32) -> usize,
    at: &[u32],
    ids: &mut [u32],
    first: &mut [u32],
) {
    for (r, (&v, id)) in xs.iter().zip(ids.iter_mut()).enumerate() {
        let g = at[place(v)];
        *id = g;
        first[g as usize] = first[g as usize].min((lo + r) as u32);
    }
}

/// The work of [`integer_groups`] on one range of keys, which starts at a row:
/// two vectors of its own, or the refusal of an allocation.
type RangeWork<'a> =
    dyn Fn(&[i32], usize) -> Result<(Vec<u32>, Vec<u32>), MemoryRefusal> + Sync + 'a;

/// The rows of a range for each place of a direct index of integer keys, below
/// which the count of each place for each range of rows costs more than the
/// range saves: the ranges of the keys are at most the rows over this count
/// for each place.
const ROWS_PER_PLACE: usize = 4;

/// The places of a direct index of groups: above them, a hash.
const DIRECT: usize = 1 << 22;

/// The ranks of the texts of the column `k` of strings, by code point, `u32::MAX` for
/// a missing cell, with the number of distinct texts, where the host has keys
/// of its strings: each text is read once. The ranks are `0..` that number.
/// The hash of the host's keys and the distinct texts, and their ranks, are
/// the index of the groups.
fn dense_text_ranks<'a, A: Access<'a>>(
    eval: &Eval<'a, A>,
    k: usize,
    rows: usize,
    index: &Index<'_>,
) -> Result<Option<(Vec<u32>, usize)>, MemoryRefusal> {
    if rows == 0 || !eval.text_keys(k, 0, &mut [0usize]) {
        return Ok(None);
    }
    let mark = index.held();
    let mut out: Vec<u32> = try_zeros(rows, GROUPING)?;
    let mut of_key = HostKeys::new(TEXT_ENTRY, index)?;
    let mut texts: Vec<Cow<'a, str>> = Vec::new();
    let mut host = vec![0usize; BLOCK];
    for lo in (0..rows).step_by(BLOCK) {
        crate::progress::tick_block();
        let hi = (lo + BLOCK).min(rows);
        let host = &mut host[..hi - lo];
        if !eval.text_keys(k, lo, host) {
            index.back_to(mark);
            return Ok(None);
        }
        of_key.places(
            |i| host[i],
            &mut out[lo..hi],
            index,
            |i| {
                Ok(match eval.text_at(k, lo + i) {
                    Some(t) => {
                        try_push(&mut texts, t, GROUP_INDEX)?;
                        (texts.len() - 1) as u32
                    }
                    None => u32::MAX,
                })
            },
        )?;
    }
    of_key.release(index);
    // One text may have two keys, in two encodings: equal texts take one
    // rank.
    index.take(bytes(texts.len() as u64, TEXT_RANKS))?;
    let (rank, distinct) = keys::text_ranks(&texts, GROUP_INDEX)?;
    for x in out.iter_mut().filter(|x| **x != u32::MAX) {
        *x = rank[*x as usize];
    }
    index.back_to(mark);
    Ok(Some((out, distinct)))
}

/// [`dense_text_ranks`] of the key column 0 over `threads` threads: the host's
/// keys are read on the calling thread, each range of rows numbers its keys on
/// a thread of its own, and the texts of the distinct keys are read and ranked
/// on the calling thread. The hash of each range, which the threads grow,
/// the hash of the distinct keys, and the ranks are the index of the groups.
fn parallel_text_ranks<'a, A: Access<'a>>(
    eval: &Eval<'a, A>,
    rows: usize,
    threads: usize,
    index: &Index<'_>,
) -> Result<Option<(Vec<u32>, usize)>, MemoryRefusal> {
    let mut keys: Vec<usize> = try_zeros(rows, GROUPING)?;
    for lo in (0..rows).step_by(BLOCK) {
        crate::progress::tick_block();
        let hi = (lo + BLOCK).min(rows);
        if !eval.text_keys(0, lo, &mut keys[lo..hi]) {
            return Ok(None);
        }
    }
    let mark = index.held();
    // Each range: the local number of each row's key, and the distinct keys
    // with the first row of each.
    let parts = super::parallel::over_rows(rows, threads, |lo, hi, _| {
        let mut of_key = HostKeys::new(4, index)?;
        let mut firsts: Vec<u32> = Vec::new();
        let mut local: Vec<u32> = try_zeros(hi - lo, GROUPING)?;
        let numbered = of_key.places(
            |i| keys[lo + i],
            &mut local,
            index,
            |i| {
                try_push(&mut firsts, (lo + i) as u32, GROUP_INDEX)?;
                Ok((firsts.len() - 1) as u32)
            },
        );
        // The first rows outlive the table.
        of_key.release(index);
        numbered.map(|()| (local, firsts))
    });
    let parts: Vec<(Vec<u32>, Vec<u32>)> =
        parts.into_iter().collect::<Result<_, MemoryRefusal>>()?;
    // The texts of the distinct keys, each key once.
    let mut of_key = HostKeys::new(TEXT_ENTRY, index)?;
    let mut texts: Vec<Cow<'a, str>> = Vec::new();
    let mut globals: Vec<Vec<u32>> = Vec::with_capacity(parts.len());
    for (_, firsts) in &parts {
        index.take(bytes(firsts.len() as u64, 4))?;
        let mut global: Vec<u32> = try_zeros(firsts.len(), GROUP_INDEX)?;
        let first = |i: usize| firsts[i] as usize;
        of_key.places(
            |i| keys[first(i)],
            &mut global,
            index,
            |i| {
                Ok(match eval.text_at(0, first(i)) {
                    Some(t) => {
                        try_push(&mut texts, t, GROUP_INDEX)?;
                        (texts.len() - 1) as u32
                    }
                    None => u32::MAX,
                })
            },
        )?;
        globals.push(global);
    }
    of_key.release(index);
    drop(keys);
    // One text may have two keys, in two encodings: equal texts take one
    // rank.
    index.take(bytes(texts.len() as u64, TEXT_RANKS))?;
    let (rank, distinct) = keys::text_ranks(&texts, GROUP_INDEX)?;
    let mut out: Vec<u32> = try_with_capacity(rows, GROUPING)?;
    for ((local, _), global) in parts.iter().zip(&globals) {
        let mut ranked: Vec<u32> = try_with_capacity(global.len(), GROUP_INDEX)?;
        ranked.extend(global.iter().map(|&g| {
            if g == u32::MAX {
                u32::MAX
            } else {
                rank[g as usize]
            }
        }));
        // A missing cell's place is `u32::MAX` in its range.
        out.extend(local.iter().map(|&l| match ranked.get(l as usize) {
            Some(&r) => r,
            None => u32::MAX,
        }));
    }
    index.back_to(mark);
    Ok(Some((out, distinct)))
}

/// The groups of one key column of texts whose host gives a key of each cell,
/// numbered in the order of the texts by code point, the missing last.
fn text_groups<'a, A: Access<'a>>(
    eval: &Eval<'a, A>,
    rows: usize,
    threads: usize,
    index: &Index<'_>,
) -> Result<Option<Groups>, MemoryRefusal> {
    let ranked = if super::parallel::threads_for(rows, threads) > 1 {
        parallel_text_ranks(eval, rows, threads, index)?
    } else {
        dense_text_ranks(eval, 0, rows, index)?
    };
    let Some((mut ids, distinct)) = ranked else {
        return Ok(None);
    };
    let mut missing = false;
    for x in ids.iter_mut().filter(|x| **x == u32::MAX) {
        *x = distinct as u32;
        missing = true;
    }
    Groups::new(ids, distinct + usize::from(missing), GROUPING).map(Some)
}

/// The groups of the rows by the keys of their columns, numbered in the
/// order of the keys. Each key refines the groups of the keys before it: by a
/// direct index where the groups so far times the range of the key are few,
/// admitted at its places times their width before it is allocated, and by a
/// hash otherwise, admitted before each growth.
fn group_ids(keys: &[Vec<u64>], rows: usize, index: &Index<'_>) -> Result<Groups, MemoryRefusal> {
    let mark = index.held();
    let mut ids: Vec<u32> = try_zeros(rows, GROUPING)?;
    let mut count = usize::from(rows > 0);
    // Groups numbered by direct places are in the order of their keys.
    let mut sorted = true;
    for key in keys {
        let (lo, hi) = key
            .iter()
            .filter(|&&k| k < NAN_KEY)
            .fold((u64::MAX, 0u64), |(lo, hi), &k| (lo.min(k), hi.max(k)));
        // The places of the key's values, then one for `NaN` and one for a
        // missing cell; the range in 64 bits, so that a target of 32 bits takes
        // the hash where it does not fit.
        let width = if lo > hi {
            Some(2)
        } else {
            usize::try_from(hi - lo).ok().and_then(|w| w.checked_add(3))
        };
        let direct = width.filter(|&w| {
            sorted
                && count
                    .checked_mul(w)
                    .is_some_and(|n| n <= DIRECT.max(2 * rows))
        });
        if let Some(width) = direct {
            let place = |k: u64| match k {
                MISSING_KEY => width - 1,
                NAN_KEY => width - 2,
                k => (k - lo) as usize,
            };
            // Each place in use, by the group so far and the key's value,
            // takes its rank among those in use, which orders as the keys.
            let places = bytes((count * width) as u64, 4);
            index.take(places)?;
            let mut at = try_vec(count * width, u32::MAX, GROUP_INDEX)?;
            count = refine_by_places(&mut ids, key, width, &place, &mut at);
            drop(at);
            index.give(places);
        } else {
            sorted = false;
            let mut at: KeyMap<(u32, u64), u32> = KeyMap::default();
            for (id, &k) in ids.iter_mut().zip(key) {
                index.room(&mut at, 0)?;
                let next = at.len() as u32;
                *id = *at.entry((*id, k)).or_insert(next);
            }
            count = at.len();
            index.release(&at, 0);
        }
    }
    index.back_to(mark);
    if sorted {
        return Groups::new(ids, count, GROUPING);
    }
    // The groups in the order of their keys.
    let mut first = try_vec(count, u32::MAX, GROUPING)?;
    for (r, &g) in ids.iter().enumerate() {
        if first[g as usize] == u32::MAX {
            first[g as usize] = r as u32;
        }
    }
    let mut order: Vec<u32> = try_with_capacity(count, GROUPING)?;
    order.extend(0..count as u32);
    order.sort_unstable_by(|&a, &b| {
        let (ra, rb) = (first[a as usize] as usize, first[b as usize] as usize);
        keys.iter()
            .map(|k| k[ra].cmp(&k[rb]))
            .find(|o| o.is_ne())
            .unwrap_or(std::cmp::Ordering::Equal)
    });
    let mut place: Vec<u32> = try_zeros(count, GROUPING)?;
    for (p, &g) in order.iter().enumerate() {
        place[g as usize] = p as u32;
    }
    for g in ids.iter_mut() {
        *g = place[*g as usize];
    }
    drop((first, order, place));
    Groups::new(ids, count, GROUPING)
}

/// The direct refinement of [`group_ids()`]: the groups `ids` refined by the
/// key `key`, `width` places for each group, `place` the place of a key, in
/// the places `at`, which hold `u32::MAX`; each place in use takes its rank
/// among those in use, which orders as the keys, and the count of the
/// groups is returned. A function of its own, so that the compiler keeps its
/// slices in registers.
#[inline(never)]
fn refine_by_places(
    ids: &mut [u32],
    key: &[u64],
    width: usize,
    place: &impl Fn(u64) -> usize,
    at: &mut [u32],
) -> usize {
    for (&id, &k) in ids.iter().zip(key) {
        at[id as usize * width + place(k)] = 0;
    }
    let mut next = 0u32;
    for a in at.iter_mut().filter(|a| **a == 0) {
        *a = next;
        next += 1;
    }
    for (id, &k) in ids.iter_mut().zip(key) {
        *id = at[*id as usize * width + place(k)];
    }
    next as usize
}

/// The groups of the rows by the key columns of `eval`, its first `keys`
/// columns, as [`groups_of()`] numbers them: by a direct index of one column
/// of integers or of the codes of a factor, by the ranks of one column of
/// texts whose host gives a key of each cell, and otherwise by the keys of
/// each column, with the row that each group shows. Each allocation sized by
/// the data is reserved by
/// `try_reserve()`, and the index of the groups is admitted by `budget` as it
/// is allocated ([`Index`]).
fn group_rows<'a, A: Access<'a>>(
    eval: &Eval<'a, A>,
    keys: usize,
    rows: usize,
    threads: usize,
    budget: &Budget<'_>,
) -> Result<Groups, MemoryRefusal> {
    let index = Index::new(budget);
    let mut one = None;
    if keys == 1 {
        if let Some(x) = eval.integers(0) {
            one = integer_groups(&x[..rows], None, threads, &index)?;
        } else if let Some((codes, levels)) = eval.factor_codes(0) {
            one = integer_groups(&codes[..rows], Some(levels), threads, &index)?;
        }
        if one.is_none() {
            one = text_groups(eval, rows, threads, &index)?;
        }
    }
    let groups = match one {
        Some(g) => g,
        None => {
            let mut columns: Vec<Vec<u64>> = Vec::with_capacity(keys);
            for k in 0..keys {
                columns.push(column_keys(eval, k, rows, &index)?);
            }
            group_ids(&columns, rows, &index)?
        }
    };
    match odd_keys(eval, keys, rows)? {
        Some(odd) => groups.showing(&odd, GROUPING),
        None => Ok(groups),
    }
}

/// The kind of a computed column of type `ty`: an integer where `ty` is of
/// R's integer kind ([`Ty::Number`]'s `int`), decided before evaluation.
pub(super) fn kind_of(ty: &Ty) -> Kind {
    match ty {
        Ty::Bool | Ty::Any => Kind::Logical,
        Ty::Number { int: true, .. } => Kind::Integer,
        Ty::Number { .. } => Kind::Double,
        Ty::Date => Kind::Date,
        Ty::Posixct => Kind::DateTime,
        Ty::Civil => Kind::Civil,
        _ => Kind::Character,
    }
}

/// The part of a call's memory that the columns of its expressions take.
pub(crate) const COMPUTED: &str = "the computed columns";

/// No cells of a kind, with room for `n`, or the refusal of the allocator.
pub(super) fn empty(kind: Kind, n: usize) -> Result<Data, MemoryRefusal> {
    Ok(match kind {
        Kind::Logical => Data::Logical(try_with_capacity(n, COMPUTED)?),
        Kind::Integer => Data::Integer(try_with_capacity(n, COMPUTED)?),
        Kind::Double => Data::Double(try_with_capacity(n, COMPUTED)?),
        Kind::Character => Data::Character(try_with_capacity(n, COMPUTED)?),
        Kind::Date => Data::Date(try_with_capacity(n, COMPUTED)?),
        Kind::DateTime => Data::DateTime(try_with_capacity(n, COMPUTED)?),
        Kind::Civil => Data::Civil(try_with_capacity(n, COMPUTED)?),
    })
}

/// The state of cell `i` of a block: 0 with a value, `MISSING`, or an error.
pub(super) fn cell_state(b: &Block<'_, '_>, i: usize) -> u8 {
    match b {
        Block::Bool(x) => match x[i] {
            0 | 1 => 0,
            v => v - 1,
        },
        Block::Number(x, s) => match s.as_ref().map_or(0, |s| s[i]) {
            0 if is_na_real(x.all()[i]) => MISSING,
            s => s,
        },
        Block::Time(x, s, _) => match s.as_ref().map_or(0, |s| s[i]) {
            0 if x[i] == i64::MIN => MISSING,
            s => s,
        },
        Block::Text(_, s) | Block::Written(_, s) => s.as_ref().map_or(0, |s| s[i]),
        Block::Label(..) => u8::from(b.text(i).is_err()) * MISSING,
        Block::One(Scalar::Null) => MISSING,
        Block::One(Scalar::Num(x)) if is_na_real(*x) => MISSING,
        Block::One(_) => 0,
        Block::Nothing(s) => *s,
    }
}

/// Records the error of state `s` at row `row`: the first error, at its row,
/// and the number of rows with one.
pub(super) fn note_error(error: &mut Option<RowError>, row: usize, s: u8) {
    match error {
        Some(e) => e.count += 1,
        None => {
            *error = Some(RowError {
                row,
                count: 1,
                cause: super::rows::cause_of_state(s),
            })
        }
    }
}

/// Writes the cells of a block of `buf.len()` rows from `lo` into `buf`,
/// `NA_NUMBER` where a cell is missing, and a `NaN` other than R's missing
/// double as a number; the first error, at its row, and the number of rows
/// with one, go to `error`.
pub(super) fn write_doubles(
    buf: &mut [f64],
    b: &Block<'_, '_>,
    lo: usize,
    error: &mut Option<RowError>,
) -> NonFinite {
    // Numbers of a block without states: R's missing double is missing, and
    // an infinity and another `NaN` are found in the loop that writes.
    if let Block::Number(x, None) = b {
        let n = buf.len();
        let mut infinite = 0u64;
        let mut nan = 0u64;
        for (o, &v) in buf.iter_mut().zip(&x.all()[..n]) {
            let na = is_na_real(v);
            *o = if na { NA_NUMBER } else { v };
            infinite |= u64::from(v.is_infinite());
            nan |= u64::from(v.is_nan() & !na);
        }
        return NonFinite {
            infinite: infinite != 0,
            nan: nan != 0,
        };
    }
    let mut seen = NonFinite::default();
    for (i, o) in buf.iter_mut().enumerate() {
        let (w, s) = double_of(b, i);
        if s > MISSING {
            note_error(error, lo + i, s);
        }
        *o = w;
        seen.infinite |= w.is_infinite();
        seen.nan |= w.is_nan() && !is_na_real(w);
    }
    seen
}

/// The double of cell `i` of a block, with its state: a number where the
/// block marks no state, R's missing double being missing and another `NaN` a
/// number; `NA_NUMBER` where the state marks the cell missing or in error.
fn double_of(b: &Block<'_, '_>, i: usize) -> (f64, u8) {
    let number_of = |v: f64| {
        if is_na_real(v) {
            (NA_NUMBER, MISSING)
        } else {
            (v, 0)
        }
    };
    match b {
        Block::Number(x, s) => match s.as_ref().map_or(0, |s| s[i]) {
            0 => number_of(x.all()[i]),
            s => (NA_NUMBER, s),
        },
        Block::One(Scalar::Num(v)) => number_of(*v),
        _ => match cell_state(b, i) {
            0 => (number(b, i), 0),
            s => (NA_NUMBER, s),
        },
    }
}

/// Evaluates `e` into `buf`, the cells of the rows from `lo`, a block at a
/// time: whether a cell is an infinity or a `NaN` other than R's missing
/// value, and the first error, at its row, with the number of rows with one.
/// `kernel`, the kernel of `e`, writes each block that it can,
/// and the evaluation by blocks writes the others ([`super::kernel`]). A range of another thread than the caller's stops at
/// a block where `cancel` is set.
fn doubles_in<'a, A: Access<'a>>(
    eval: &Eval<'a, A>,
    e: &Expr,
    kernel: Option<&Kernel<'a>>,
    lo: usize,
    buf: &mut [f64],
    cancel: Option<&std::sync::atomic::AtomicBool>,
) -> Result<(NonFinite, Option<RowError>), RowsNotEvaluated> {
    let mut seen = NonFinite::default();
    let mut error = None;
    let end = lo + buf.len();
    let mut scratch = kernel.map(|k| k.scratch(BLOCK.min(buf.len())));
    for at in (lo..end).step_by(BLOCK) {
        if cancel.is_some_and(|c| c.load(std::sync::atomic::Ordering::Relaxed)) {
            break;
        }
        crate::progress::tick_block();
        let hi = (at + BLOCK).min(end);
        let cells = &mut buf[at - lo..hi - lo];
        if let (Some(k), Some(s)) = (kernel, scratch.as_mut())
            && let Some(found) = k.write(at, cells, s)
        {
            seen.infinite |= found.infinite;
            seen.nan |= found.nan;
            continue;
        }
        match eval.numbers_into(e, at, hi, cells)? {
            Placed::Written(states, found) => {
                finish_doubles(cells, states.as_deref(), at, &mut error);
                seen.infinite |= found.infinite;
                seen.nan |= found.nan;
            }
            Placed::Block(b) => {
                let found = write_doubles(cells, &b, at, &mut error);
                seen.infinite |= found.infinite;
                seen.nan |= found.nan;
            }
        }
    }
    Ok((seen, error))
}

/// [`doubles_in`] of the rows `0..n` by ranges on at most `threads` threads
/// ([`super::parallel::over_rows`]), the calling thread with the first range
/// and the host's hook; the first error of the rows, and the number of rows
/// with one, as one thread finds them.
fn doubles_on_threads<'a, A: Access<'a>>(
    shared: &super::rows::Shared<'_, 'a, A>,
    e: &Expr,
    kernel: Option<&Kernel<'a>>,
    n: usize,
    threads: usize,
    buf: &mut [f64],
) -> Result<(NonFinite, Option<RowError>), RowsNotEvaluated> {
    debug_assert_eq!(buf.len(), n);
    let parts = super::parallel::over_parts(buf, threads, |lo, cells, cancel| {
        doubles_in(shared.eval(), e, kernel, lo, cells, Some(cancel))
    });
    let mut seen = NonFinite::default();
    let mut error: Option<RowError> = None;
    for part in parts {
        let (s, found) = part?;
        seen.infinite |= s.infinite;
        seen.nan |= s.nan;
        match (&mut error, found) {
            (Some(first), Some(later)) => first.count += later.count,
            (None, found) => error = found,
            (Some(_), None) => {}
        }
    }
    Ok((seen, error))
}

/// Sets the cells of `buf`, rows from `lo`, to `NA_NUMBER` where their state
/// is not 0; the first error, at its row, and the number of rows with one, go
/// to `error`.
fn finish_doubles(buf: &mut [f64], states: Option<&[u8]>, lo: usize, error: &mut Option<RowError>) {
    let Some(states) = states else {
        return;
    };
    for (i, (o, &s)) in buf.iter_mut().zip(states).enumerate() {
        if s > MISSING {
            note_error(error, lo + i, s);
        }
        if s != 0 {
            *o = NA_NUMBER;
        }
    }
}

/// Appends the cells of a block of `n` rows from `lo` to `out`; the first
/// error, at its row, and the number of rows with one, go to `error`.
pub(super) fn append(
    out: &mut Data,
    b: &Block<'_, '_>,
    lo: usize,
    n: usize,
    error: &mut Option<RowError>,
) {
    if let Data::Double(v) = out {
        let at = v.len();
        v.resize(at + n, 0.0);
        let _ = write_doubles(&mut v[at..], b, lo, error);
        return;
    }
    // Numbers stored as integers, in one loop over their array: a whole number
    // within R's integers is the one that `i32` holds unchanged.
    if let (Data::Integer(v), Block::Number(x, states)) = (&mut *out, b) {
        let states = states.as_deref();
        v.extend(x.all()[..n].iter().enumerate().map(|(i, &x)| {
            let s = states.map_or(0, |s| s[i]);
            let whole = x as i32;
            if s == 0 && f64::from(whole) == x && whole != i32::MIN {
                return Some(whole);
            }
            if s > MISSING {
                note_error(error, lo + i, s);
            } else if s == 0 && !x.is_nan() {
                note_error(error, lo + i, super::rows::OVERFLOW_STATE);
            }
            None
        }));
        return;
    }
    for i in 0..n {
        let s = cell_state(b, i);
        if s > MISSING {
            note_error(error, lo + i, s);
        }
        let present = s == 0;
        match out {
            Data::Logical(v) => v.push(present.then(|| match b {
                Block::Bool(x) => x[i] == 1,
                Block::One(Scalar::Bool(t)) => *t,
                _ => false,
            })),
            // Every integer of a computed column passed `as_integer`, or is
            // a cell, a count, or a choice of integers; a value outside R's
            // integers is an error of its row, never a saturated integer.
            Data::Integer(v) => v.push(if present {
                let x = number(b, i);
                if x.is_nan() {
                    None
                } else if super::eval::integer_error(x).is_some() {
                    note_error(error, lo + i, super::rows::OVERFLOW_STATE);
                    None
                } else {
                    Some(x as i32)
                }
            } else {
                None
            }),
            Data::Double(_) => unreachable!("written above"),
            Data::Character(v) => v.push(if present {
                b.text(i).ok().map(str::to_string).or_else(|| match b {
                    Block::One(Scalar::Num(x)) => Some(crate::emit::number_text(*x)),
                    _ => None,
                })
            } else {
                None
            }),
            Data::Date(v) | Data::DateTime(v) | Data::Civil(v) => {
                v.push(if present { b.time(i).ok() } else { None })
            }
        }
    }
}

/// The number of cell `i` of a block of numbers.
pub(super) fn number(b: &Block<'_, '_>, i: usize) -> f64 {
    match b {
        Block::Number(x, _) => x.all()[i],
        Block::One(Scalar::Num(x)) => *x,
        _ => NA_NUMBER,
    }
}

/// The columns that `entries` compute over a valid value of the table `def`,
/// keyed by `by`: each `each()` resolved against the table's columns and their
/// base types, each expression expanded into one for each column of its
/// selection, and each column named by `naming` ([`super::each`]). The table's
/// columns are read, without their cells, only where an entry holds `each()`.
/// The host passes the expressions of the expansion to [`compute`],
/// [`compute_into`], [`plan`], or [`kinds`], each with the stated type of
/// its entry.
pub fn expand<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
    entries: &[Entry<'_>],
    naming: Naming,
) -> Result<Expansion, NotComputed> {
    let reads_columns = |e: &Entry<'_>| holds_each(e.expr) || super::each::maps_columns(e.expr);
    if !entries.iter().any(reads_columns) {
        return super::each::expand(entries, &[], by, naming)
            .map_err(|(at, errors)| NotComputed::Entry { at, errors });
    }
    // A selection by names reads its named columns alone; a refusal is made
    // again over every column, for its suggestions.
    if let Some(named) = super::each::named_columns(entries)
        && let Some(columns) = named_selectable(table, def, &named)?
        && let Ok(expansion) = super::each::expand(entries, &columns, by, naming)
    {
        return Ok(expansion);
    }
    super::each::expand(entries, &selectable(table, def)?, by, naming)
        .map_err(|(at, errors)| NotComputed::Entry { at, errors })
}

/// The columns that the `each()` call `each` selects in a valid value of the
/// table `def`, each by its position from 0 in the value, in selection order,
/// and each column that it considers, for `r8select()`, `r8drop()`, and
/// `r8unpivot()` ([`super::each::select`]); a refused selection is
/// `NotComputed::Entry` at 0. A selection outside a grouped call leaves no key
/// out.
pub fn selection<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    each: &Logic,
) -> Result<(Vec<usize>, Vec<Considered>), NotComputed> {
    let columns = selectable(table, def)?;
    let (selected, considered) = super::each::select(each, &columns, &[])
        .map_err(|errors| NotComputed::Entry { at: 0, errors })?;
    Ok((positions_of(&selected, &columns), considered))
}

/// The columns that `items`, names and `each()` calls, give in a valid value of
/// the table `def`, each by its position from 0 in the value, in the order of
/// the items, and what each `each()` selects, for `r8select()` and `r8drop()`
/// ([`super::each::select_items`]). No cell is read. The outer error is of a
/// table that does not read, and the inner one of an item that does not fit.
#[allow(clippy::type_complexity)]
pub fn selection_of_items<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    items: &[SelectItem<'_>],
) -> Result<Result<(Vec<usize>, Vec<Selection>), SelectItemsFault>, NotComputed> {
    let columns = selectable(table, def)?;
    Ok(super::each::select_items(items, &columns)
        .map(|s| (positions_of(&s.columns, &columns), s.selections)))
}

/// The position of each of the names `selected` among `columns`, which a valid
/// value holds once each.
fn positions_of(selected: &[String], columns: &[Column]) -> Vec<usize> {
    let at = NameIndex::new(columns.len());
    selected
        .iter()
        .map(|name| {
            at.find(name, |i| columns[i].name.as_str())
                .first()
                .expect("a selected name is a column")
        })
        .collect()
}

/// The columns `names` of a valid value of the table `def`, each with its base
/// type, found by name ([`Access::columns_by_name()`]) and typed at its
/// position ([`typed_column()`]); `None` where `names` holds a name that is no
/// column. No other column is read.
fn named_selectable<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    names: &[String],
) -> Result<Option<Vec<Column>>, NotComputed> {
    let asked: Vec<&str> = names.iter().map(String::as_str).collect();
    let found = table
        .columns_by_name(&def.columns, def.open, &asked)
        .map_err(|f| NotComputed::Table(f.into()))?;
    let declared = NameIndex::new(def.columns.len());
    let mut out = Vec::with_capacity(names.len());
    for (&name, &(at, cells)) in asked.iter().zip(&found.columns) {
        let (Some(i), Some(cells)) = (at.first(), cells) else {
            return Ok(None);
        };
        let (cell, _) = typed_column(&def.columns, &declared, &found.meta, table, i, name, cells)
            .map_err(NotComputed::Table)?;
        out.push(Column {
            base_type: ColumnKind::of(&cell.ty).map(ColumnKind::base_type),
            name: name.to_string(),
        });
    }
    Ok(Some(out))
}

/// The columns of a valid value of the table `def`, each with its base type,
/// as `each()` selects among them; their cells are not read.
fn selectable<'a, A: Access<'a>>(table: A, def: &TableDef) -> Result<Vec<Column>, NotComputed> {
    Ok(column_types(table, def)?
        .into_iter()
        .map(|(name, ty)| Column {
            base_type: ty
                .as_ref()
                .and_then(ColumnKind::of)
                .map(ColumnKind::base_type),
            name,
        })
        .collect())
}

/// The columns of a valid value of the table `def`, in order, each with its
/// type: a declared column's type, and an extra column's type from the value's
/// metadata or its host form; `None` for a column that an expression does not
/// read. Their cells are not read.
pub fn column_types<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
) -> Result<Vec<(String, Option<FieldType>)>, NotComputed> {
    let unread = |f: crate::access::Form| NotComputed::Table(f.into());
    let t = table.table(&def.columns, def.open).map_err(unread)?;
    let meta = table.table_metadata(&def.columns, &t).map_err(unread)?;
    let held = Held::new(&def.columns, table, &t, &meta);
    let mut columns = Vec::with_capacity(t.columns.len());
    for (i, (name, _)) in t.columns.iter().enumerate() {
        let ty = match held.column_at(i) {
            Ok((cell, _)) => Some(cell.ty),
            Err(why) => return Err(NotComputed::Table(why)),
        };
        columns.push((name.to_string(), ty));
    }
    Ok(columns)
}

/// Reads the table, checks the keys, and numbers the groups of the rows, then
/// gives the columns that expressions read, the rows, and the groups to
/// `then`: the groups by the keys of [`Grouping::By`], the groups of
/// [`Grouping::Given`], or no row and no group for [`Grouping::NoRows`]. The
/// columns are read by name, those of the keys and of `exprs`
/// ([`super::reads()`]), and another name reads the whole table ([`Named`]). A
/// grouping by keys admits the index of the groups by its budget, and, where
/// `arrays`, the arrays that the rows bound before it ([`grouping_bytes()`]),
/// which a caller that holds them in its need leaves out.
#[allow(clippy::too_many_arguments)]
fn with_row_scope<'a, A: Access<'a>, R, E: From<NotGrouped>>(
    table: A,
    def: &TableDef,
    grouping: Grouping<'_>,
    (exprs, nan): (&[&Logic], NanMeaning),
    threads: usize,
    arrays: bool,
    then: impl FnOnce(&Named<'_, 'a, A, ColumnDef>, usize, Option<Arc<Groups>>, Instant) -> Result<R, E>,
) -> Result<R, E> {
    let begun = Instant::now();
    let read: Vec<String> = exprs.iter().flat_map(|e| super::reads(e)).collect();
    let mut names: Vec<&str> = match &grouping {
        Grouping::By(by, _) => by.to_vec(),
        _ => Vec::new(),
    };
    names.extend(read.iter().map(String::as_str));
    let held = Named::new(&def.columns, def.open, table, &names)
        .map_err(|f| E::from(NotGrouped::Table(f.into())))?
        .with_nan(nan);
    let rows = held.rows() as usize;
    if u32::try_from(rows).is_err() {
        return Err(E::from(NotGrouped::Table(
            super::rows::TableNotRead::TooManyRowsToGroup(rows),
        )));
    }
    let (by, budget) = match grouping {
        Grouping::By(by, budget) => (by, budget),
        Grouping::Given(groups) => return then(&held, rows, Some(groups), begun),
        Grouping::NoRows => return then(&held, 0, None, begun),
    };
    let scope: &dyn RowScope = &held;
    // The keys.
    let mut cells = Vec::with_capacity(by.len());
    let earlier = crate::name_index::earlier(by.len(), |i| by[i]);
    for (i, name) in by.iter().enumerate() {
        if earlier[i].is_some() {
            return Err(E::from(NotGrouped::Key(KeyError::Repeated {
                name: name.to_string(),
                at: i,
            })));
        }
        match scope.column(name) {
            Some(Ok((c, _))) => cells.push(c),
            Some(Err(why)) => {
                return Err(E::from(NotGrouped::Key(KeyError::Unread {
                    name: name.to_string(),
                    why,
                })));
            }
            None => {
                return Err(E::from(NotGrouped::Key(KeyError::Unknown {
                    name: name.to_string(),
                    columns: scope.names().map(str::to_string).collect(),
                })));
            }
        }
    }
    let groups = if by.is_empty() {
        None
    } else {
        // The grouping's need: the arrays that the rows bound, admitted
        // before the grouping where `arrays`, then the index of the groups,
        // admitted as the grouping allocates it.
        let unbounded;
        let budget = match budget {
            Some(b) => b,
            None => {
                unbounded = Budget::new("", MemoryLimit::Unlimited);
                &unbounded
            }
        };
        let refused = |memory| {
            E::from(NotGrouped::Memory(Box::new(GroupingMemory {
                function: budget.function().to_string(),
                memory,
                rows: rows as u64,
                keys: by.iter().map(|k| k.to_string()).collect(),
            })))
        };
        let holding;
        let budget = if arrays {
            let kinds: Vec<Option<ColumnKind>> =
                cells.iter().map(|c| ColumnKind::of(&c.ty)).collect();
            let need = grouping_bytes(rows as u64, &kinds);
            budget.admit(GROUPING, need).map_err(refused)?;
            holding = budget.holding(GROUPING, need);
            &holding
        } else {
            budget
        };
        let keys_of = Rows {
            invariant: Expr::Lit(Scalar::Null),
            when: None,
            cells,
            aggregates: 0,
            kept_missing: Vec::new(),
            refuses_nan: false,
        };
        let eval = Eval::new(&keys_of, &|n| held.cells(n), rows, None, 1)
            .map_err(|e| E::from(NotGrouped::Table(super::rows::TableNotRead::Rows(e))))?;
        Some(Arc::new(
            group_rows(&eval, by.len(), rows, threads, budget).map_err(refused)?,
        ))
    };
    then(&held, rows, groups, begun)
}

/// The column types that a call states for its expressions, `calc(type = )` in
/// R, by position, shorter than the expressions or empty where none states
/// one; and what the call does with date-times whose one zone is another than
/// that of the type stated for them.
#[derive(Debug, Clone, Copy, Default)]
pub struct StatedTypes<'t> {
    /// The type of each expression, `None` where the call states none.
    pub types: &'t [Option<FieldType>],
    /// Whether the column keeps the zone of its operands, which the check
    /// against the stated type then converts
    /// ([`crate::validate::Options::convert_zones`]); refused otherwise
    /// (`zone_mismatch`). `None` for a call without the argument
    /// `convert_zones`, whose refusal does not suggest it.
    pub convert_zones: Option<bool>,
    /// The meaning of a `NaN` in the expressions.
    pub nan: NanMeaning,
}

impl<'t> StatedTypes<'t> {
    /// The type stated for the expression at `at`.
    fn of(&self, at: usize) -> Option<&'t FieldType> {
        self.types.get(at).and_then(Option::as_ref)
    }
}

/// The types of a call without the argument `convert_zones`.
impl<'t, T: AsRef<[Option<FieldType>]> + ?Sized> From<&'t T> for StatedTypes<'t> {
    fn from(types: &'t T) -> StatedTypes<'t> {
        StatedTypes {
            types: types.as_ref(),
            convert_zones: None,
            nan: NanMeaning::Core,
        }
    }
}

/// Every expression of a call compiled, before any is evaluated, and what
/// each computes; `types` holds the column type that the call states for
/// each expression, by position.
fn compile_exprs(
    exprs: &[&Logic],
    types: StatedTypes<'_>,
    scope: &dyn RowScope,
    lookup: &dyn TypeLookup,
    summary: bool,
) -> Result<Vec<(Calc, ExprWork)>, NotComputed> {
    let mut out = Vec::with_capacity(exprs.len());
    for (at, e) in exprs.iter().enumerate() {
        let stated = types.of(at);
        let calc: Calc = compile_calc(e, scope, lookup, summary, stated, types.convert_zones)
            .map_err(|errors| NotComputed::Rule { at, errors })?;
        let mut w = ExprWork::default();
        let mut is_met = vec![false; calc.rows.aggregates];
        work(&calc.rows.invariant, &mut w, &mut is_met);
        w.rows = !summary;
        out.push((calc, w));
    }
    Ok(out)
}

/// A host's buffers for computed columns of doubles, which the core fills in
/// place of columns of its own, so that a column is written once, where the
/// host keeps it.
pub trait Output {
    /// A buffer of `n` doubles for the column of the expression at `at`, or
    /// `None` for a column that the core holds.
    fn doubles(&mut self, at: usize, n: usize) -> Option<&mut [f64]>;
}

/// A host that takes every column as the core holds it.
pub struct OwnColumns;

impl Output for OwnColumns {
    fn doubles(&mut self, _: usize, _: usize) -> Option<&mut [f64]> {
        None
    }
}

/// The columns that `exprs` compute over a valid value of the table `def`: of
/// every row, or, where `summary`, of each group of the rows by the columns
/// `by`, or of the table without them. In a column of every row, an
/// aggregate is over the row's group.
/// `types` holds the column type that the call states for each expression,
/// `calc(type = )` in R, by position, shorter than `exprs` or empty where none
/// states one; a stated type decides the zone of a column of date-times
/// (`rules::zones`).
#[allow(clippy::too_many_arguments)]
pub fn compute<'a, 't, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
    exprs: &[&Logic],
    types: impl Into<StatedTypes<'t>>,
    lookup: &dyn TypeLookup,
    functions: &dyn Functions,
    summary: bool,
    threads: usize,
) -> Result<Outcome, NotComputed> {
    let types = types.into();
    compute_into(
        table,
        def,
        by,
        exprs,
        types,
        lookup,
        functions,
        summary,
        threads,
        &mut OwnColumns,
        None,
    )
}

/// The plan of a run, filled as the run goes, for a collector: each stage's
/// status, the first time it started and the last time it ended, in seconds
/// from the call's start, and the seconds it was busy; a failed stage holds
/// its group, its first row, and its message, and the stages after it stay
/// `pending`.
pub struct Trace<'a> {
    /// The call, as its plan names it.
    pub call: crate::plan::TableCall<'a>,
    /// Whether a package registered a typed function's body in compiled code.
    pub in_rust: &'a dyn Fn(&QualifiedName) -> bool,
    /// The seconds from the call's start to the core's: the host's checks,
    /// which the host stamps on `check`.
    pub before: f64,
    /// The plan, once [`compute_into`] has returned.
    pub plan: Option<crate::plan::Plan>,
}

/// The stamps of a run's stages into its plan.
struct Timer {
    plan: crate::plan::Plan,
    index: crate::plan::StageIndex,
    entered: Instant,
    before: f64,
}

impl Timer {
    /// The seconds from the call's start to `t`.
    fn at(&self, t: Instant) -> f64 {
        self.before + t.saturating_duration_since(self.entered).as_secs_f64()
    }

    /// Records the work of stage `i` from `a` to `b` in its first start, its
    /// last end, and its busy seconds.
    fn time(&mut self, i: usize, a: Instant, b: Instant) {
        let (s, e) = (self.at(a), self.at(b));
        let n = &mut self.plan.nodes[i];
        n.t_start = Some(n.t_start.map_or(s, |t| t.min(s)));
        n.t_end = Some(n.t_end.map_or(e, |t| t.max(e)));
        n.meta.busy = Some(n.meta.busy.unwrap_or(0.0) + (e - s));
    }

    /// Records the work of stage `i` from `a` to `b`, and marks it completed.
    fn stamp(&mut self, i: usize, a: Instant, b: Instant) {
        self.time(i, a, b);
        self.plan.nodes[i].status = crate::plan::Status::Completed;
    }

    /// Marks stage `i` failed, or the call where `i` is `None`, with its
    /// message and, for a call of a typed function, its group and first row.
    fn fail(
        &mut self,
        i: Option<usize>,
        message: String,
        group: Option<usize>,
        row: Option<usize>,
    ) {
        self.plan.nodes[0].status = crate::plan::Status::Failed;
        let n = &mut self.plan.nodes[i.unwrap_or(0)];
        n.status = crate::plan::Status::Failed;
        n.meta.message = Some(message);
        n.meta.group = group.map(|g| g as u64 + 1);
        n.meta.row = row.map(|r| r as u64 + 1);
    }

    /// Marks stage `i` failed, or the call where `i` is `None`, at the row of
    /// `error`, with the code of the refusal that R raises for it,
    /// `expression_no_value`, and its cause's text as the message, as
    /// [`crate::plan::trace::fail_core`] marks a refused stage.
    fn fail_row(&mut self, i: Option<usize>, error: &super::rows::RowError) {
        self.fail(i, error.cause.text().to_string(), None, Some(error.row));
        let n = &mut self.plan.nodes[i.unwrap_or(0)];
        n.meta.code = Some("expression_no_value".to_string());
    }

    /// The first `call` stage of expression `at` that has not run, of the
    /// function `function` where it is given.
    fn pending_call(&self, at: usize, function: Option<&str>) -> Option<usize> {
        self.index.calls.get(at)?.iter().copied().find(|&i| {
            let n = &self.plan.nodes[i];
            n.status == crate::plan::Status::Pending
                && function.is_none_or(|f| n.meta.function.as_deref() == Some(f))
        })
    }
}

/// The columns of [`compute`], each column of doubles written into the
/// buffer that `out` gives for it, where it gives one; that column's `data` is
/// `None`. With `trace`, the run builds its plan by
/// [`table_plan`](crate::plan::table_plan) from its own compiled expressions,
/// before it evaluates any, stamps the times of its stages, and leaves the
/// plan in `trace`, whether the run completes or fails.
#[allow(clippy::too_many_arguments)]
pub fn compute_into<'a, 't, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
    exprs: &[&Logic],
    types: impl Into<StatedTypes<'t>>,
    lookup: &dyn TypeLookup,
    functions: &dyn Functions,
    summary: bool,
    threads: usize,
    out: &mut dyn Output,
    trace: Option<&mut Trace<'_>>,
) -> Result<Outcome, NotComputed> {
    let types = types.into();
    compute_grouped_into(
        table,
        def,
        Grouping::By(by, None),
        exprs,
        types,
        lookup,
        functions,
        summary,
        threads,
        out,
        trace,
    )
}

/// The grouping of the rows of a computation.
#[derive(Debug, Clone)]
pub enum Grouping<'g> {
    /// The groups of the rows by the values of these key columns, numbered in
    /// the order of `r8sort()`'s keys; none for no keys. The grouping admits
    /// its need by the budget, where one is given, before it allocates by the
    /// data: the arrays that the rows bound ([`grouping_bytes()`]), then the
    /// index of the groups as it allocates it; without a budget, the address
    /// space alone bounds it. A refusal is [`NotComputed::Memory`].
    By(&'g [&'g str], Option<&'g Budget<'g>>),
    /// These groups of the rows, each with a row: the cells of a pivot
    /// ([`mod@crate::table::reshape::pivot`]).
    Given(Arc<Groups>),
    /// No row, for a cell of a pivot that no row gives: a count and a sum are 0, and every
    /// other aggregate is missing, a mean, a spread, and a correlation included, which are
    /// `NaN` in a summary of a table of no rows.
    NoRows,
}

/// [`compute_into`] over the groups of `grouping`.
#[allow(clippy::too_many_arguments)]
pub fn compute_grouped_into<'a, 't, A: Access<'a>>(
    table: A,
    def: &TableDef,
    grouping: Grouping<'_>,
    exprs: &[&Logic],
    types: impl Into<StatedTypes<'t>>,
    lookup: &dyn TypeLookup,
    functions: &dyn Functions,
    summary: bool,
    threads: usize,
    out: &mut dyn Output,
    trace: Option<&mut Trace<'_>>,
) -> Result<Outcome, NotComputed> {
    let types = types.into();
    let entered = Instant::now();
    let mut timer: Option<Timer> = None;
    let is_of_no_rows = matches!(grouping, Grouping::NoRows);
    let function = match &grouping {
        Grouping::By(_, Some(budget)) => budget.function(),
        _ if summary => "R8::summarize",
        _ => "R8::set",
    }
    .to_string();
    let no_memory = |memory, rows: usize| {
        NotComputed::Memory(Box::new(GroupingMemory {
            function: function.clone(),
            memory,
            rows: rows as u64,
            keys: Vec::new(),
        }))
    };
    // A block that gives no cells, or whose memory is refused.
    let unread = |e: RowsNotEvaluated, rows: usize| match e {
        RowsNotEvaluated::Memory(memory) => no_memory(*memory, rows),
        e => NotComputed::unread(e),
    };
    let result = with_row_scope(
        table,
        def,
        grouping,
        (exprs, types.nan),
        threads,
        true,
        |held, rows, groups, begun| {
            let scope: &dyn RowScope = held;
            let grouped = Instant::now();
            let compiled_exprs = compile_exprs(exprs, types, scope, lookup, summary)?;
            let done_compiling = Instant::now();
            if let Some(t) = trace.as_deref() {
                let planned = Planned {
                    rows,
                    groups: groups.as_ref().map(|g| g.count),
                    exprs: compiled_exprs.iter().map(|(_, w)| w.clone()).collect(),
                    kernel_threads: super::parallel::kernel_threads(
                        rows,
                        groups.as_ref().map_or(1, |g| g.count),
                        threads.max(1),
                    ),
                };
                let (mut plan, index) =
                    crate::plan::table_plan_and_index(&t.call, &planned, lookup, t.in_rust);
                plan.nodes[0].status = crate::plan::Status::Running;
                let mut tm = Timer {
                    plan,
                    index,
                    entered,
                    before: t.before,
                };
                if let Some(g) = tm.index.group {
                    tm.stamp(g, begun, grouped);
                }
                tm.stamp(tm.index.compile, grouped, done_compiling);
                timer = Some(tm);
            }
            // The sums and means of one column of every expression, whose
            // kernel adds several columns in one pass over the rows, and the
            // columns of both a minimum and a maximum, which one pass gives.
            let batch = SumBatch::new(
                compiled_exprs.iter().map(|(calc, _)| &calc.rows),
                |c| Eval::array_of(c, held.cells(&c.name), rows),
                groups.clone(),
                rows,
                threads,
            );
            let extremes = ExtremeBatch::new(
                compiled_exprs.iter().map(|(calc, _)| &calc.rows),
                |c| Eval::array_of(c, held.cells(&c.name), rows),
                groups.clone(),
                rows,
                threads,
            );
            let mut columns = Vec::with_capacity(exprs.len());
            for (at, (calc, work)) in compiled_exprs.iter().enumerate() {
                let unit = match &calc.ty {
                    Ty::Number { unit, .. } => unit.clone(),
                    _ => None,
                };
                let kind = kind_of(&calc.ty);
                functions.expression(at);
                // The stage of each aggregate and call, by its place, for a plan.
                let mut stages: Vec<Option<usize>> = Vec::new();
                if let Some(tm) = &timer {
                    stages.resize(calc.rows.aggregates, None);
                    for &slot in &work.aggregate_slots {
                        stages[slot] = tm.index.aggregate;
                    }
                    let calls = tm.index.calls.get(at).into_iter().flatten();
                    for (&slot, &stage) in work.call_slots.iter().zip(calls) {
                        stages[slot] = Some(stage);
                    }
                }
                let evaluated = {
                    // A slot that fails keeps its stage's status for `fail()`.
                    let mut done = |slot: usize, started: Instant, ok: bool| {
                        if let Some(tm) = timer.as_mut()
                            && let Some(i) = stages[slot]
                        {
                            if ok {
                                tm.stamp(i, started, Instant::now());
                            } else {
                                tm.time(i, started, Instant::now());
                            }
                        }
                    };
                    Eval::with_functions(
                        &calc.rows,
                        &|n| held.cells(n),
                        rows,
                        groups.clone(),
                        threads,
                        functions,
                        Some(&batch),
                        Some(&extremes),
                        is_of_no_rows,
                        &mut done,
                    )
                };
                let eval = evaluated.map_err(|f| match f {
                    RowsNotEvaluated::Row(error) => {
                        if let Some(tm) = timer.as_mut() {
                            let i = tm.pending_call(at, None);
                            tm.fail_row(i, &error);
                        }
                        let first_row = groups
                            .as_ref()
                            .filter(|_| summary)
                            .and_then(|g| g.first.get(error.row))
                            .map(|&r| r as usize);
                        NotComputed::Row {
                            at,
                            error,
                            first_row,
                            guarded: None,
                        }
                    }
                    RowsNotEvaluated::Call {
                        function,
                        group,
                        cause,
                    } => {
                        let message = cause.to_string();
                        let first_row = groups.as_ref().map(|g| g.first[group] as usize);
                        if let Some(tm) = timer.as_mut() {
                            let i = tm.pending_call(at, Some(&function));
                            tm.fail(i, message.clone(), Some(group), first_row);
                        }
                        NotComputed::Call {
                            at,
                            function,
                            group,
                            first_row,
                            message,
                        }
                    }
                    e => unread(e, rows),
                })?;
                let n = if summary { eval.group_count() } else { rows };
                // A summary of a table of no rows, without keys, is one row.
                let n = if summary && groups.as_ref().is_some_and(|g| g.count == 0) {
                    0
                } else {
                    n
                };
                eval.set_over_groups(summary);
                let mut error: Option<RowError> = None;
                let buffer = if kind == Kind::Double {
                    out.doubles(at, n)
                } else {
                    None
                };
                let started = Instant::now();
                let mut non_finite = None;
                let e = &calc.rows.invariant;
                let mut nan = None;
                let data = match buffer {
                    Some(buf) => {
                        // By ranges of rows on the call's threads, where the
                        // blocks read only numbers that the host holds as arrays.
                        let shared = (!summary && super::parallel::threads_for(n, threads) > 1)
                            .then(|| eval.as_shared(e))
                            .flatten();
                        let kernel = if summary {
                            None
                        } else {
                            Kernel::compile(&eval, e)
                        };
                        let kernel = kernel.as_ref();
                        let (seen, found) = match shared {
                            Some(shared) => {
                                doubles_on_threads(&shared, e, kernel, n, threads, &mut *buf)
                            }
                            None => doubles_in(&eval, e, kernel, 0, &mut *buf, None),
                        }
                        .map_err(|e| unread(e, rows))?;
                        error = found;
                        non_finite = Some(seen);
                        if error.is_none() {
                            nan = eval
                                .nan_in_doubles(e, buf, seen.nan)
                                .map_err(|e| unread(e, rows))?;
                        }
                        None
                    }
                    None => {
                        let mut data = empty(kind, n).map_err(|m| no_memory(m, rows))?;
                        for lo in (0..n).step_by(BLOCK) {
                            crate::progress::tick_block();
                            let hi = (lo + BLOCK).min(n);
                            let b = eval.block(e, lo, hi).map_err(|e| unread(e, rows))?;
                            append(&mut data, &b, lo, hi - lo, &mut error);
                        }
                        if error.is_none()
                            && let Data::Double(cells) = &data
                        {
                            nan = (eval.nan_in_doubles(e, cells, true))
                                .map_err(|e| unread(e, rows))?;
                        }
                        Some(data)
                    }
                };
                let compared = match error {
                    None => eval.compared_with_nan(&calc.rows, n),
                    Some(_) => Ok(Vec::new()),
                };
                let compared = compared.map_err(|e| unread(e, rows))?;
                eval.set_over_groups(false);
                if let Some(tm) = timer.as_mut()
                    && work.rows
                    && let Some(i) = tm.index.evaluate
                {
                    let ended = Instant::now();
                    if let Some(e) = &error {
                        tm.time(i, started, ended);
                        tm.fail_row(Some(i), e);
                    } else {
                        tm.stamp(i, started, ended);
                    }
                }
                if let Some(error) = error {
                    let first_row = groups
                        .as_ref()
                        .filter(|_| summary)
                        .and_then(|g| g.first.get(error.row))
                        .map(|&r| r as usize);
                    return Err(NotComputed::Row {
                        at,
                        error,
                        first_row,
                        guarded: None,
                    });
                }
                let first_row_of = |place: usize| {
                    let of_group = groups.as_ref().filter(|_| summary);
                    of_group
                        .and_then(|g| g.first.get(place))
                        .map(|&r| r as usize)
                };
                let nan = nan.map(|found| NanFound {
                    infinite: match found.cause == Undefined::InfiniteValues
                        && !summary
                        && !reads_sensitive(calc)
                    {
                        true => eval.infinite_cells(&calc.rows, found.row),
                        false => Vec::new(),
                    },
                    of: if summary { n } else { rows },
                    first_row: first_row_of(found.row),
                    guarded: super::guarded::guarded(exprs[at], found.cause).map(Box::new),
                    found,
                });
                let with_row = |x: ComparedNan| {
                    let first_row = first_row_of(x.first).filter(|_| x.by_group);
                    (x, first_row)
                };
                let compared = compared.into_iter().map(with_row).collect();
                columns.push(Computed {
                    nan,
                    compared,
                    kind,
                    unit,
                    data,
                    zone: calc.zone.clone(),
                    levels: calc.levels.filter(|_| types.of(at).is_none()),
                    non_finite,
                    sensitive: reads_sensitive(calc),
                });
            }
            Ok(Outcome {
                groups,
                rows,
                columns,
            })
        },
    );
    let result = result.map_err(|mut e| {
        if let NotComputed::Row {
            at, error, guarded, ..
        } = &mut e
        {
            *guarded = super::guarded::guarded(exprs[*at], error.cause).map(Box::new);
        }
        e
    });
    if let Some(t) = trace {
        t.plan = Some(match timer {
            Some(mut tm) => {
                if let Err(e) = &result
                    && tm.plan.nodes[0].status != crate::plan::Status::Failed
                {
                    tm.fail(None, not_computed_text(e), None, None);
                }
                tm.plan
            }
            None => {
                let (stage, message) = match &result {
                    Err(NotComputed::Key(k)) => (Some("group"), k.text()),
                    Err(e @ NotComputed::Memory(_)) => (Some("group"), not_computed_text(e)),
                    Err(NotComputed::Rule { errors, .. }) => (
                        Some("compile"),
                        errors
                            .first()
                            .map(|e| e.message(&crate::problem::Neutral))
                            .unwrap_or_default(),
                    ),
                    Err(e) => (None, not_computed_text(e)),
                    Ok(_) => (None, String::new()),
                };
                crate::plan::failed_plan(&t.call, stage, &message)
            }
        });
    }
    result
}

/// The message of a run that computes no columns, for its plan.
fn not_computed_text(e: &NotComputed) -> String {
    match e {
        NotComputed::Rule { errors, .. } | NotComputed::Entry { errors, .. } => errors
            .first()
            .map(|e| e.message(&crate::problem::Neutral))
            .unwrap_or_default(),
        NotComputed::Row { error, .. } => error.cause.text().to_string(),
        NotComputed::Call { message, .. } => message.clone(),
        NotComputed::Key(k) => k.text(),
        NotComputed::Memory(m) => m.headline(&crate::problem::Neutral),
        NotComputed::Table(t) => t.text(&crate::problem::Neutral),
        NotComputed::Internal(check) => check.text(&crate::problem::Neutral),
    }
}

/// What one expression of a call computes, before any row is evaluated.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ExprWork {
    /// The typed functions that it calls, in the order of their calls.
    pub calls: Vec<QualifiedName>,
    /// For each call, whether its arguments read an aggregate.
    pub call_reads_aggregate: Vec<bool>,
    /// For each call, its place among the expression's aggregates and calls.
    pub call_slots: Vec<usize>,
    /// The places of its aggregates among its aggregates and calls.
    pub aggregate_slots: Vec<usize>,
    /// Its aggregates of the dialect.
    pub aggregates: usize,
    /// Its aggregates that run as a kernel over one column, which may take
    /// several threads: `sum()`, `mean()`, `min()`, or `max()` of a column.
    pub kernels: usize,
    /// It is evaluated for each row: an expression of a column of every row,
    /// whose aggregates and calls are over the row's group.
    pub rows: bool,
}

/// The expressions of a call compiled against a table and the groups of its
/// rows, before any row is evaluated.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Planned {
    /// The rows of the table.
    pub rows: usize,
    /// The number of groups, when keys are given.
    pub groups: Option<usize>,
    /// What each expression computes, in order.
    pub exprs: Vec<ExprWork>,
    /// The threads that an aggregate's kernel over the rows takes
    /// ([`super::parallel::kernel_threads`]).
    pub kernel_threads: usize,
}

/// The work of `exprs` over a valid value of the table `def`, as
/// [`compute`] does it, without evaluating a row or calling a typed
/// function: the table is read, the keys are checked, the groups are
/// numbered within `budget` ([`Grouping::By`]), and each expression is
/// compiled, with the errors of [`compute`] and its `types`.
#[allow(clippy::too_many_arguments)]
pub fn plan<'a, 't, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
    exprs: &[&Logic],
    types: impl Into<StatedTypes<'t>>,
    lookup: &dyn TypeLookup,
    summary: bool,
    threads: usize,
    budget: Option<&Budget<'_>>,
) -> Result<Planned, NotComputed> {
    let types = types.into();
    with_row_scope(
        table,
        def,
        Grouping::By(by, budget),
        (exprs, types.nan),
        threads,
        true,
        |held, rows, groups, _| {
            let scope: &dyn RowScope = held;
            let exprs = compile_exprs(exprs, types, scope, lookup, summary)?;
            let groups = groups.map(|g| g.count);
            Ok(Planned {
                rows,
                groups,
                exprs: exprs.into_iter().map(|(_, w)| w).collect(),
                kernel_threads: super::parallel::kernel_threads(
                    rows,
                    groups.unwrap_or(1),
                    threads.max(1),
                ),
            })
        },
    )
}

/// `(table, declaration, expression) -> bool`: whether `expr` gives a value for each row of
/// the table, as `crp / max(crp)` does, and not one value, as `max(crp)` does. `false` for
/// an expression that is refused. No cell is read.
pub fn gives_every_row<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    expr: &Logic,
    lookup: &dyn TypeLookup,
) -> bool {
    let of_one = with_row_scope(
        table,
        def,
        Grouping::By(&[], None),
        (&[expr], NanMeaning::Core),
        1,
        false,
        |held, _, _, _| {
            let scope: &dyn RowScope = held;
            compile_exprs(&[expr], StatedTypes::default(), scope, lookup, true).map(|_| ())
        },
    );
    let Err(NotComputed::Rule { errors, .. }) = of_one else {
        return false;
    };
    errors.iter().any(|e| e.code == "calc_summary")
}

/// The column type and the unit of the column that each expression of
/// `exprs` computes, and whether it is sensitive, over a value of the table `def`, or, where `summary`, for
/// each group of its rows: the expressions are compiled against the types of
/// the table's columns, and no cell is read. The type is the one that `types`
/// states for the expression, or else the default type of its kind
/// ([`Kind::column_type`]), of a column of date-times in their zone.
pub fn kinds<'a, 't, A: Access<'a>>(
    table: A,
    def: &TableDef,
    exprs: &[&Logic],
    types: impl Into<StatedTypes<'t>>,
    lookup: &dyn TypeLookup,
    summary: bool,
) -> Result<Vec<ComputedType>, NotComputed> {
    let types = types.into();
    with_row_scope(
        table,
        def,
        Grouping::By(&[], None),
        (exprs, types.nan),
        1,
        false,
        |held, _, _, _| {
            let scope: &dyn RowScope = held;
            Ok(compile_exprs(exprs, types, scope, lookup, summary)?
                .iter()
                .enumerate()
                .map(|(at, (calc, _))| {
                    let unit = match &calc.ty {
                        Ty::Number { unit, .. } => unit.clone(),
                        _ => None,
                    };
                    let stated = types.of(at);
                    ComputedType {
                        ty: kind_type(kind_of(&calc.ty), &calc.zone, calc.levels, stated),
                        unit,
                        sensitive: reads_sensitive(calc),
                    }
                })
                .collect())
        },
    )
}

/// `(table, expressions of R) -> the core's forms`: each expression of `exprs`, a filter's
/// condition or a calculation by `place`, over the columns of a valid value of the table
/// `def`, with the meaning that R gives a `NaN` written out (`r_meaning()`). No cell is
/// read, and an expression that does not compile is given back as it is.
pub fn r_meanings<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    exprs: &[&Logic],
    place: super::ExprPlace,
    lookup: &dyn TypeLookup,
) -> Vec<Logic> {
    use super::r_meaning::{differs, r_meaning};
    let as_given = || exprs.iter().map(|e| (*e).clone()).collect();
    if !exprs.iter().any(|e| differs(e)) {
        return as_given();
    }
    let written = with_row_scope(
        table,
        def,
        Grouping::NoRows,
        (exprs, NanMeaning::Core),
        1,
        false,
        |held, _, _, _| {
            let of = |e: &&Logic| match differs(e) {
                true => r_meaning(e, held, lookup, place),
                false => (*e).clone(),
            };
            Ok::<_, NotComputed>(exprs.iter().map(of).collect())
        },
    );
    written.unwrap_or_else(|_| as_given())
}

/// The groups of the rows of a valid value of the table `def` by the key
/// columns `by`, numbered in the order of `r8sort()`'s keys, as [`compute`]
/// groups them; `None` for no keys. A key that `by` names twice, that is no
/// column, or whose cells do not read is [`NotGrouped::Key`], and a table
/// that does not read is [`NotGrouped::Table`].
///
/// The grouping checks the memory of the index of the groups within
/// `budget`, whose need holds what the caller allocates beside the grouping,
/// the arrays that the rows bound included ([`grouping_bytes()`]): the direct
/// index of one key of integers at its places times their width, once the
/// pass of its bounds gives the width; the direct index of the keys of the
/// columns at the groups so far times the places of each key; and a hash
/// of the distinct keys before each growth of its table. Every allocation of
/// the grouping that the data sizes is reserved by `try_reserve()`. A need
/// above the budget's limit, or an allocation that the allocator refuses, is
/// [`NotGrouped::Memory`], naming the part [`GROUP_INDEX`] or
/// [`GROUPING`]; without a budget, the address space alone bounds the index.
pub fn groups_of<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
    threads: usize,
    budget: Option<&Budget<'_>>,
) -> Result<Option<Groups>, NotGrouped> {
    with_row_scope(
        table,
        def,
        Grouping::By(by, budget),
        (&[], NanMeaning::Core),
        threads,
        false,
        |_, _, groups, _| Ok(groups.map(|g| Arc::try_unwrap(g).unwrap_or_else(|g| (*g).clone()))),
    )
}

/// The column type `ty` with the zone `zone` where it is a date-time, which may admit
/// a missing cell.
fn in_zone(ty: FieldType, zone: &Option<Box<str>>) -> FieldType {
    match ty {
        FieldType::Posixct {
            round_to_microsecond,
            ..
        } => FieldType::Posixct {
            zone: zone.clone(),
            round_to_microsecond,
        },
        FieldType::AllowMissing { inner } => FieldType::AllowMissing {
            inner: Box::new(in_zone(*inner, zone)),
        },
        t => t,
    }
}

/// Adds the calls and the aggregates of `e` to `w`, each once: the compiler writes an
/// operand of `coalesce()` and of `is_finite()` in several places. `is_met` marks those
/// added, by their places.
fn work(e: &Expr, w: &mut ExprWork, is_met: &mut [bool]) {
    match e {
        Expr::Call {
            function,
            args,
            at: slot,
            ..
        } if !is_met[*slot] => {
            is_met[*slot] = true;
            let at = w.calls.len();
            w.calls.push(function.clone());
            w.call_reads_aggregate.push(false);
            w.call_slots.push(*slot);
            let before = w.aggregates;
            for a in args {
                if let ArgValue::Cells { expr, .. } = &a.value {
                    work(expr, w, is_met);
                }
            }
            w.call_reads_aggregate[at] = w.aggregates > before;
        }
        Expr::Aggregate {
            op,
            operands,
            at: slot,
            ..
        } if !is_met[*slot] => {
            is_met[*slot] = true;
            w.aggregates += 1;
            w.aggregate_slots.push(*slot);
            if matches!(op, Op::Sum | Op::Mean | Op::Min | Op::Max)
                && matches!(operands.as_slice(), [Expr::Cell(_)])
            {
                w.kernels += 1;
            }
            operands.iter().for_each(|o| work(o, w, is_met));
        }
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) | Expr::Op(_, xs) => {
            xs.iter().for_each(|x| work(x, w, is_met));
        }
        Expr::IsNa(x) | Expr::IsNan(x) | Expr::IsNull(x) => work(x, w, is_met),
        _ => {}
    }
}

#[cfg(test)]
mod tests;
