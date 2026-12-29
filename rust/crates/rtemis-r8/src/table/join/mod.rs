//! Joins of two tables by the values of key columns, `r8join()` in R: the
//! rows of `x` and of `y` whose keys are equal, paired.
//!
//! [`join()`] reads the key columns of both tables, checks that each pair of
//! keys compares and that the result's names are each one column's, gives
//! each row one key of 64 bits (`encode`), finds the matches of each row of
//! `x` among the rows of `y` (`kernel`), checks them against the call's
//! `relationship` and `must_match`, and gives the rows of the result as rows
//! of `x` and of `y`, with the source and name of each column, and the
//! result's type, metadata, and rules (`result`). The host gathers the cells.
//!
//! A missing key matches none, and `NaN` is a missing key. Keys compare by value
//! where the comparison is exact: an integer against a double, texts and
//! factors by label, and date-times by instant; a text against a number, a
//! logical against a number, a date against a date-time, and keys whose units
//! differ are refused. In a right and a full join, whose rows that only `y`
//! has take the key of `y`, the two keys are of one kind and, for factors, of
//! the same levels in the same order, ordered alike.
//!
//! The rows of the result are in the order of `x`, each row's matches in the
//! order of `y`, and the rows that only `y` has last, in the order of `y`, for
//! every kind of join and any number of threads.
//!
//! [`dry_run()`] describes the result, [`explain()`] gives the plan of the
//! call ([`plan`]), and [`traced()`] the join with the times of its stages;
//! each reads the keys and runs every check as [`join()`] does.

pub mod default_keys;
pub mod dry_run;
mod encode;
mod kernel;
pub mod ordered;
pub mod plan;
mod refusal;
mod result;
mod search;
pub mod types;

pub use crate::duration::DurationUnit;
use crate::table::NONE;
use crate::table::gather::{Fill, FillValue, GatherColumn, GatherPositions, HostColumns};
pub use default_keys::DefaultKeys;
pub use dry_run::{Change, ChangedColumn, JoinChanges, JoinKey, OrderedChanges};
pub use ordered::{
    AsOf, Bounds, DistanceProblem, MaxDistance, MissingEndpoints, Ordered, Overlap,
    SearchDirection, SortMemory, SortedInPlace,
};
pub use plan::PlanCall;
pub use refusal::{Breach, Given, JoinRefusal, LISTED, MAX_ROWS, Unmatched};

/// The qualified names of the functions of joins: `r8join()`,
/// `r8join_asof()`, and `r8join_overlap()` in R.
pub const FUNCTIONS: [&str; 3] = ["R8::join", "R8::join_asof", "R8::join_overlap"];
pub use result::{JoinedTable, fills, optional, union};

use crate::access::Access;
use crate::ir::TableDef;
use crate::metadata::ColumnKind;
use crate::name_index::{Found, NameIndex, earlier};
use crate::plan::trace::{Clock, Stamps};
use crate::rules::Shown;
use crate::rules::calc::KeyError;
use crate::rules::key_cells::{
    KeyColumns, KeysNotRead, NamedKeyColumns, key_columns, key_columns_named,
};
use encode::{Family, Key};

/// The kind of a join.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum How {
    /// Every row of `x`, with its matches, and missing cells of `y` where it
    /// has none.
    Left,
    /// The rows of `x` that match, with their matches.
    Inner,
    /// The rows of an inner join, then the rows of `y` that match no row of
    /// `x`.
    Right,
    /// The rows of a left join, then the rows of `y` that match no row of `x`.
    Full,
    /// The rows of `x` that match a row of `y`, each once.
    Semi,
    /// The rows of `x` that match no row of `y`.
    Anti,
}

impl How {
    /// Every kind, in the order of R's argument `how`.
    pub const ALL: [How; 6] = [
        How::Left,
        How::Inner,
        How::Right,
        How::Full,
        How::Semi,
        How::Anti,
    ];

    /// The kind's name: `"left"`, `"inner"`, `"right"`, `"full"`, `"semi"`,
    /// or `"anti"`.
    pub fn name(self) -> &'static str {
        match self {
            How::Left => "left",
            How::Inner => "inner",
            How::Right => "right",
            How::Full => "full",
            How::Semi => "semi",
            How::Anti => "anti",
        }
    }

    /// The kind of the name `name`.
    pub fn parse(name: &str) -> Option<How> {
        How::ALL.into_iter().find(|h| h.name() == name)
    }

    /// The join gives the rows of `y` that match no row of `x`.
    pub fn outer_y(self) -> bool {
        matches!(self, How::Right | How::Full)
    }

    /// The join chooses rows of `x`, and adds no column.
    pub fn filters(self) -> bool {
        matches!(self, How::Semi | How::Anti)
    }
}

/// How many rows of the other table each row of a table may match, counted
/// over the matches.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Relationship {
    /// Each row of `x` matches at most one row of `y`, and each row of `y` at
    /// most one row of `x`.
    OneToOne,
    /// Each row of `y` matches at most one row of `x`.
    OneToMany,
    /// Each row of `x` matches at most one row of `y`.
    ManyToOne,
    /// Any number of matches.
    ManyToMany,
}

impl Relationship {
    /// Every relationship, in the order of R's argument `relationship`.
    pub const ALL: [Relationship; 4] = [
        Relationship::ManyToOne,
        Relationship::OneToOne,
        Relationship::OneToMany,
        Relationship::ManyToMany,
    ];

    /// The relationship's name: `"one_to_one"`, `"one_to_many"`,
    /// `"many_to_one"`, or `"many_to_many"`.
    pub fn name(self) -> &'static str {
        match self {
            Relationship::OneToOne => "one_to_one",
            Relationship::OneToMany => "one_to_many",
            Relationship::ManyToOne => "many_to_one",
            Relationship::ManyToMany => "many_to_many",
        }
    }

    /// The relationship of the name `name`.
    pub fn parse(name: &str) -> Option<Relationship> {
        Relationship::ALL.into_iter().find(|r| r.name() == name)
    }

    /// The strictest relationship of tables where a row of `x` matches several rows of `y`
    /// as `x_several` states, and a row of `y` several of `x` as `y_several` does.
    pub(crate) fn strictest(x_several: bool, y_several: bool) -> Relationship {
        match (x_several, y_several) {
            (false, false) => Relationship::OneToOne,
            (false, true) => Relationship::ManyToOne,
            (true, false) => Relationship::OneToMany,
            (true, true) => Relationship::ManyToMany,
        }
    }

    /// Each row of `side` matches at most one row of the other table.
    pub fn once(self, side: Side) -> bool {
        match side {
            Side::X => matches!(self, Relationship::OneToOne | Relationship::ManyToOne),
            Side::Y => matches!(self, Relationship::OneToOne | Relationship::OneToMany),
        }
    }
}

/// The tables whose every row matches a row of the other.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MustMatch {
    /// No table.
    None,
    /// `x`.
    X,
    /// `y`.
    Y,
    /// Both tables.
    Both,
}

impl MustMatch {
    /// Every value, in the order of R's argument `must_match`.
    pub const ALL: [MustMatch; 4] = [MustMatch::None, MustMatch::X, MustMatch::Y, MustMatch::Both];

    /// The value's name: `"none"`, `"x"`, `"y"`, or `"both"`.
    pub fn name(self) -> &'static str {
        match self {
            MustMatch::None => "none",
            MustMatch::X => "x",
            MustMatch::Y => "y",
            MustMatch::Both => "both",
        }
    }

    /// The value of the name `name`.
    pub fn parse(name: &str) -> Option<MustMatch> {
        MustMatch::ALL.into_iter().find(|m| m.name() == name)
    }

    /// Every row of `side` matches a row of the other table.
    pub fn of(self, side: Side) -> bool {
        matches!(
            (self, side),
            (MustMatch::Both, _) | (MustMatch::X, Side::X) | (MustMatch::Y, Side::Y)
        )
    }
}

/// One of the two tables of a join.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Side {
    /// The first table, `x`.
    X,
    /// The second table, `y`.
    Y,
}

impl Side {
    /// The table's argument: `x` or `y`.
    pub fn name(self) -> &'static str {
        match self {
            Side::X => "x",
            Side::Y => "y",
        }
    }

    /// The other table.
    pub fn other(self) -> Side {
        match self {
            Side::X => Side::Y,
            Side::Y => Side::X,
        }
    }
}

/// A call of a join: the keys of `x` and of `y`, the kind of join, the checks
/// of its matches, the suffix of the names of `y`, and the threads. A host builds
/// it from `default()`, a left join by the names that both tables share whose rows
/// of `x` each match at most one row of `y`, and its setters.
///
/// ```
/// use rtemis_r8::table::join::{Join, Relationship};
/// let by_site = Join::default()
///     .by(&["site"])
///     .relationship(Relationship::OneToMany);
/// assert_eq!(by_site.by, Some(&["site"][..]));
/// ```
#[derive(Debug, Clone, Copy)]
#[non_exhaustive]
pub struct Join<'c> {
    /// The key columns of `x`, by name, whose names the result's keys take;
    /// `None` for the names that both tables share, in the order of `x`.
    pub by: Option<&'c [&'c str]>,
    /// The key columns of `y`, by name, in the order of `by`; `None` for the
    /// names of `by`.
    pub by_y: Option<&'c [&'c str]>,
    /// The kind of join.
    pub how: How,
    /// How many rows of the other table each row may match.
    pub relationship: Relationship,
    /// The tables whose every row matches a row of the other.
    pub must_match: MustMatch,
    /// A suffix of the names of the columns of `y` outside its keys that `x`
    /// holds.
    pub suffix_y: Option<&'c str>,
    /// The bytes that the call may allocate: the setting `memory_limit`.
    pub memory_limit: crate::memory::MemoryLimit,
    /// The threads that the work may use.
    pub threads: usize,
    /// The ordered match of an as-of or an overlap join; `None` for a join by
    /// equal keys alone.
    pub ordered: Option<Ordered<'c>>,
}

impl Default for Join<'_> {
    fn default() -> Self {
        Join {
            by: None,
            by_y: None,
            how: How::Left,
            relationship: Relationship::ManyToOne,
            must_match: MustMatch::None,
            suffix_y: None,
            memory_limit: crate::memory::MemoryLimit::default(),
            threads: 1,
            ordered: None,
        }
    }
}

impl<'c> Join<'c> {
    /// With the key columns `by`: of both tables, or of `x` where
    /// [`Join::by_y()`] names those of `y`.
    pub fn by(mut self, by: &'c [&'c str]) -> Self {
        self.by = Some(by);
        self
    }

    /// With the key columns `by_y` of `y`, in the order of those of `x`.
    pub fn by_y(mut self, by_y: &'c [&'c str]) -> Self {
        self.by_y = Some(by_y);
        self
    }

    /// With the kind of join.
    pub fn how(mut self, how: How) -> Self {
        self.how = how;
        self
    }

    /// With how many rows of the other table each row may match.
    pub fn relationship(mut self, relationship: Relationship) -> Self {
        self.relationship = relationship;
        self
    }

    /// With the tables whose every row matches a row of the other.
    pub fn must_match(mut self, must_match: MustMatch) -> Self {
        self.must_match = must_match;
        self
    }

    /// With the suffix of the names of the columns of `y` outside its keys that
    /// `x` holds.
    pub fn suffix_y(mut self, suffix_y: &'c str) -> Self {
        self.suffix_y = Some(suffix_y);
        self
    }

    /// With the bytes that the call may allocate. A join of two
    /// [`Table`](crate::table::owned::Table)s reads its settings instead.
    pub fn memory_limit(mut self, memory_limit: crate::memory::MemoryLimit) -> Self {
        self.memory_limit = memory_limit;
        self
    }

    /// With the threads that the work may use. A join of two
    /// [`Table`](crate::table::owned::Table)s reads its settings instead.
    pub fn threads(mut self, threads: usize) -> Self {
        self.threads = threads;
        self
    }

    /// With the ordered match of an as-of or an overlap join.
    pub fn ordered(mut self, ordered: Ordered<'c>) -> Self {
        self.ordered = Some(ordered);
        self
    }

    /// The qualified name of the call's function: `R8::join`,
    /// `R8::join_asof`, or `R8::join_overlap`.
    pub fn function(&self) -> &'static str {
        self.ordered.as_ref().map_or("R8::join", Ordered::function)
    }
}

/// Where the cells of a column of the result come from.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Source {
    /// The column of `x` at this place, at the result's rows of `x`.
    X(usize),
    /// The column of `y` at this place, at the result's rows of `y`, missing
    /// where a row has none.
    Y(usize),
    /// A key: the key of `x` at this place, at the result's rows of `x`, and
    /// the key of `y` at its place at a row that only `y` has.
    Key {
        /// The place of the key among the columns of `x`.
        x: usize,
        /// The place of the key among the columns of `y`.
        y: usize,
    },
}

/// A column of the result: its name and the source of its cells.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct JoinedColumn {
    /// The column's name.
    pub name: String,
    /// Where its cells come from.
    pub source: Source,
}

/// The result of a join: its rows, as rows of `x` and of `y`, its columns,
/// and its type, metadata, and rules.
#[derive(Debug, Clone, PartialEq)]
pub struct Joined {
    /// The rows of the result.
    pub rows: usize,
    /// The row of `x` of each row, [`NONE`] for a row that only `y` has;
    /// `None` where the rows are the rows of `x`, each once and in order, so
    /// that a host shares the columns of `x`.
    pub x_rows: Option<Vec<u32>>,
    /// The row of `y` of each row, [`NONE`] for a row that matches none;
    /// `None` for a semi and an anti join, which take no column of `y`.
    pub y_rows: Option<Vec<u32>>,
    /// The columns of the result, in order: those of `x`, its keys in their
    /// places under their names, then those of `y` outside its keys, in its
    /// order, with `suffix_y` where `x` holds their names.
    pub columns: Vec<JoinedColumn>,
    /// The result's type, the metadata of its columns, and the rules of the
    /// two tables that it keeps and leaves.
    pub table: JoinedTable,
    /// The keys that a call without `by` took, for the message
    /// `join_by_default`; `None` for a call that gives `by`.
    pub default_keys: Option<DefaultKeys>,
    /// The memory of a call that needs more than half its limit, for the
    /// message `memory_share`.
    pub memory: Option<crate::memory::MemoryShare>,
    /// The intervals of a missing or `NaN` endpoint of an overlap join, for
    /// the message `join_endpoints_missing`.
    pub endpoints_missing: Option<MissingEndpoints>,
    /// The sorts of an as-of or an overlap join that memory refused, for the
    /// message `join_sort_memory`.
    pub sort_memory: Option<SortMemory>,
    /// Whether `y_rows` holds [`NONE`]: a left or a full join with a row of
    /// `x` that matches none.
    y_none: bool,
}

/// The messages of a join, each where the call raises it: the keys that a
/// call without `by` took (`join_by_default`), the intervals of an overlap
/// join of a missing endpoint (`join_endpoints_missing`), the sorts of an
/// as-of or an overlap join that memory refused, with the search or the sort
/// in place taken in their place (`join_sort_memory`), the rules of the two
/// tables that the result keeps and leaves where either carries one and the
/// join is neither a semi nor an anti join (`join_rules`), the columns whose
/// types the result changes (`join_types`), the type that a sensitive key of `y` makes
/// the result leave (`type_changed`), and the memory of a call that
/// needs more than half its limit (`memory_share`). A host raises them in the order of
/// [`JoinMessages::codes()`].
#[derive(Debug, Clone, Copy)]
pub struct JoinMessages<'a> {
    /// The keys taken by default.
    pub default_keys: Option<&'a DefaultKeys>,
    /// The intervals of a missing endpoint.
    pub endpoints: Option<&'a MissingEndpoints>,
    /// The sorts that memory refused.
    pub sort_memory: Option<&'a SortMemory>,
    /// The rules kept and left.
    pub rules: Option<&'a crate::diagnostic::join_rules::JoinRules>,
    /// The types that the result changes.
    pub types: Option<&'a types::JoinTypes>,
    /// The keys whose mark makes the result a raven, from which a host that holds the
    /// type of `x` makes the message (`TypeChanged::of_join()`).
    pub remarked: &'a [crate::diagnostic::types::SensitiveKey],
    /// The memory of the call.
    pub memory: Option<&'a crate::memory::MemoryShare>,
}

impl JoinMessages<'_> {
    /// The codes of the messages, in the order in which a host raises them.
    pub fn codes(&self) -> Vec<&'static str> {
        [
            self.default_keys.map(|_| "join_by_default"),
            self.endpoints.map(|_| ordered::MissingEndpoints::CODE),
            self.sort_memory.map(|_| ordered::SortMemory::CODE),
            self.rules.map(|_| "join_rules"),
            self.types.map(|_| "join_types"),
            (!self.remarked.is_empty()).then_some("type_changed"),
            self.memory.map(|_| "memory_share"),
        ]
        .into_iter()
        .flatten()
        .collect()
    }
}

impl Joined {
    /// The columns of the result to gather, in its order, over `x` and `y`,
    /// the host's columns of the two tables in their order: each column of
    /// `x` at `x_rows` where it is `Some`, each column of `y` outside its keys
    /// at `y_rows`, and each key at `x_rows`, which takes the key of `y` at
    /// `y_rows` at a row that only `y` has ([`Fill::Column`]). A column
    /// takes `missing`, the missing value of each storage
    /// ([`FillValue::missing()`]), where its positions hold [`NONE`], and no
    /// fill otherwise: the kind of join and the rows of `x` that match none
    /// state where they do, without a pass over the positions. A host shares
    /// each column of `x` where `x_rows` is `None`, and takes every other
    /// column of the result from the gather, in order.
    pub fn columns_to_gather<'a, H: HostColumns>(
        &'a self,
        x: &[H::Column],
        y: &[H::Column],
        missing: FillValue<H::Text>,
    ) -> Vec<GatherColumn<'a, H>> {
        let x_at = self.x_rows.as_deref();
        // The rows that only `y` has are the last.
        let y_alone = x_at.is_some_and(|at| at.last() == Some(&NONE));
        let y_at = self.y_rows.as_deref().unwrap_or(&[]);
        let x_fill = y_alone.then_some(Fill::Value(missing));
        let y_fill = self.y_none.then_some(Fill::Value(missing));
        self.columns
            .iter()
            .filter_map(|c| match c.source {
                Source::X(i) => x_at.map(|at| GatherColumn {
                    from: x[i],
                    positions: GatherPositions::Rows(at),
                    fill: x_fill,
                }),
                Source::Key { x: i, y: j } => x_at.map(|at| GatherColumn {
                    from: x[i],
                    positions: GatherPositions::Rows(at),
                    fill: y_alone.then_some(Fill::Column {
                        column: y[j],
                        positions: y_at,
                    }),
                }),
                Source::Y(j) => Some(GatherColumn {
                    from: y[j],
                    positions: GatherPositions::Rows(y_at),
                    fill: y_fill,
                }),
            })
            .collect()
    }

    /// The messages of the join of the kind `how` that gave `self`. A semi
    /// and an anti join raise no message of rules, as a filter raises none:
    /// their result holds rows of `x` with the type and the rules of `x`
    /// unchanged and no column of `y`. Their dry run lists the rules of both
    /// tables, those of `x` kept and those of `y` not kept.
    pub fn messages(&self, how: How) -> JoinMessages<'_> {
        JoinMessages {
            default_keys: self.default_keys.as_ref(),
            endpoints: self.endpoints_missing.as_ref(),
            sort_memory: self.sort_memory.as_ref(),
            rules: (!how.filters())
                .then_some(&self.table.rules)
                .filter(|r| !r.is_empty()),
            types: Some(&self.table.types).filter(|t| !t.is_empty()),
            remarked: &self.table.remarked,
            memory: self.memory.as_ref(),
        }
    }
}

/// The join of the valid value `x` of the table `x_def` and the valid value
/// `y` of the table `y_def` that `call` states, or the refusal of the call.
/// A call without `by` takes as keys the names that both tables share, in
/// the order of `x` ([`shared_names()`]); its result names them for the
/// message `join_by_default` ([`Joined::default_keys`]), and its refusal
/// names them ([`JoinRefusal::SharedKeys`]).
pub fn join<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    y: A,
    y_def: &TableDef,
    call: &Join<'_>,
) -> Result<Joined, JoinRefusal> {
    run(x, x_def, y, y_def, call, &mut (), |m, clock| {
        joined(m, call, clock)
    })?
}

/// The dry run of the join that [`join()`] gives: the same keys, matches, and
/// checks, which refuse as the join refuses, and the description of the
/// result in place of its rows ([`JoinChanges`]), whose type is `x_type`, the
/// qualified name of the type of `x`, where the result keeps it. The types are
/// in the notation of `s`.
pub fn dry_run<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    x_type: &str,
    y: A,
    y_def: &TableDef,
    call: &Join<'_>,
    s: &dyn crate::problem::Syntax,
) -> Result<JoinChanges, JoinRefusal> {
    run(x, x_def, y, y_def, call, &mut (), |m, _| {
        dry_run::describe(m, (x, x_def, x_type), (y, y_def), call, s)
    })?
}

/// The plan of the join that [`join()`] gives, every node `pending`: the
/// same keys, matches, and checks, which refuse as the join refuses, and the
/// stages of the call with the facts of the data ([`plan`]).
pub fn explain<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    y: A,
    y_def: &TableDef,
    call: &Join<'_>,
    info: &PlanCall<'_>,
) -> Result<crate::plan::Plan, JoinRefusal> {
    run(x, x_def, y, y_def, call, &mut (), |m, _| {
        plan::plan_of(&plan::Facts::of(&m, call), call, info)
    })
}

/// A traced run of a join: the result or the refusal that [`join()`] gives,
/// the plan of a result, every node `pending`, and the times of the stages of
/// the core.
#[derive(Debug)]
pub struct Traced {
    /// The result and its plan, or the refusal.
    pub result: Result<(Joined, crate::plan::Plan), JoinRefusal>,
    /// The times of the stages of the core; [`plan::failed_plan()`] reads
    /// them for a refusal, and [`crate::plan::trace::stamp_core()`] records
    /// them.
    pub stamps: Stamps,
}

/// The join that [`join()`] gives, with the times of its stages, for a
/// collector of plans.
pub fn traced<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    y: A,
    y_def: &TableDef,
    call: &Join<'_>,
    info: &PlanCall<'_>,
) -> Traced {
    let mut stamps = Stamps::now();
    let out = run(x, x_def, y, y_def, call, &mut stamps, |m, clock| {
        let facts = plan::Facts::of(&m, call);
        joined(m, call, clock).map(|j| (j, facts))
    });
    stamps.left = Some(std::time::Instant::now());
    Traced {
        result: out
            .and_then(|r| r)
            .map(|(j, facts)| (j, plan::plan_of(&facts, call, info))),
        stamps,
    }
}

/// The join of `call` up to its rows ([`join_by()`]), by the keys of `by` or
/// by the names that both tables share, and then `finish`, which gives the
/// rows, the description of the result, or its plan. `clock` records the end
/// of each stage ([`Clock`]).
fn run<'a, A: Access<'a>, C: Clock, R>(
    x: A,
    x_def: &TableDef,
    y: A,
    y_def: &TableDef,
    call: &Join<'_>,
    clock: &mut C,
    finish: impl FnOnce(Matched<'_, 'a, A>, &mut C) -> R,
) -> Result<R, JoinRefusal> {
    let shape = arguments(call)?;
    clock.lap("check");
    let shape = shape.as_ref();
    if let Some(by) = call.by {
        return join_by(x, x_def, y, y_def, call, by, None, shape, clock, finish);
    }
    let names = |t: A, def: &TableDef, side: Side| {
        key_columns_named(t, def, &[])
            .map(|k| {
                k.names
                    .into_iter()
                    .map(std::borrow::Cow::into_owned)
                    .collect::<Vec<String>>()
            })
            .map_err(|e| unread_keys_refusal(e, side, "by"))
    };
    let (xn, yn) = (names(x, x_def, Side::X)?, names(y, y_def, Side::Y)?);
    // An ordered join's keys by default leave out its ordered columns.
    let apart = |names: &[String], ordered: Option<&[&str]>| -> Vec<String> {
        names
            .iter()
            .filter(|n| !ordered.is_some_and(|o| o.contains(&n.as_str())))
            .cloned()
            .collect()
    };
    let shared = shared_names(
        &apart(&xn, shape.map(|s| s.x.as_slice())),
        &apart(&yn, shape.map(|s| s.y.as_slice())),
    );
    if shared.is_empty() {
        let mut ordered: Vec<String> = Vec::new();
        for n in shape.iter().flat_map(|s| s.x.iter().chain(&s.y)) {
            if !ordered.iter().any(|o| o == n) {
                ordered.push(n.to_string());
            }
        }
        return Err(JoinRefusal::ByNone {
            x: xn,
            y: yn,
            ordered,
        });
    }
    let by: Vec<&str> = shared.iter().map(String::as_str).collect();
    join_by(
        x,
        x_def,
        y,
        y_def,
        call,
        &by,
        Some(&shared),
        shape,
        clock,
        finish,
    )
    .map_err(|e| JoinRefusal::SharedKeys {
        keys: shared.clone(),
        refusal: Box::new(e),
    })
}

/// A join up to its rows: the key columns of both tables, the matches of the
/// rows of `x`, their counts, every check of the call passed, the number of
/// rows of the result, and its columns, type, metadata, and rules.
/// [`joined()`] gives the rows from it, [`dry_run::describe()`] the
/// description of the result, and [`plan::Facts::of()`] the facts of its plan.
pub(super) struct Matched<'m, 'a, A: Access<'a>> {
    /// The key columns of `x`.
    pub xs: &'m NamedKeyColumns<'a, A>,
    /// The key columns of `y`.
    pub ys: &'m NamedKeyColumns<'a, A>,
    /// What each row of `x` matches.
    pub m: &'m kernel::Matches,
    /// The counts of the matches of the rows of `x`.
    pub counts: kernel::Counts,
    /// The keys of `y` that rows of `x` match, where a check or the kind of
    /// join reads them.
    pub hits: Option<kernel::Hits>,
    /// The rows of `y` that match no row of `x`, where a right or a full join
    /// gives them or `must_match` checks them; empty otherwise.
    pub only_y: Vec<u32>,
    /// The rows of the result.
    pub rows: usize,
    /// The columns of the result.
    pub columns: Vec<JoinedColumn>,
    /// The result's type, metadata, and rules.
    pub table: JoinedTable,
    /// The keys that a call without `by` took.
    pub default_keys: Option<DefaultKeys>,
    /// The memory of a call that needs more than half its limit.
    pub memory: Option<crate::memory::MemoryShare>,
    /// The intervals of a missing endpoint of an overlap join.
    pub endpoints_missing: Option<MissingEndpoints>,
    /// The sorts of an as-of or an overlap join that memory refused.
    pub sort_memory: Option<SortMemory>,
    /// The ordered match of an as-of or an overlap join.
    shape: Option<&'m ordered::Shape<'m>>,
    /// The ordered keys that the match read, those of `x` then those of `y`,
    /// which the dry run counts ([`dry_run::describe()`]) and the join drops
    /// before it pairs the rows ([`joined()`]).
    pub ordered_keys: Option<Vec<Vec<u64>>>,
}

/// The names of `x` that `y` also holds, in the order of `x`: the keys of a
/// join that does not give `by`. A function of the names alone, which reads
/// no cell.
pub fn shared_names(x: &[String], y: &[String]) -> Vec<String> {
    let in_y = NameIndex::new(y.len());
    x.iter()
        .filter(|n| in_y.find(n, |j| &y[j]) != Found::Absent)
        .cloned()
        .collect()
}

/// The join of `call` by the keys `by` of `x`, `shared` where they are the
/// names that both tables share, up to its rows, and then `finish`.
#[allow(clippy::too_many_arguments)]
fn join_by<'a, A: Access<'a>, C: Clock, R>(
    x: A,
    x_def: &TableDef,
    y: A,
    y_def: &TableDef,
    call: &Join<'_>,
    by: &[&str],
    shared: Option<&[String]>,
    shape: Option<&ordered::Shape<'_>>,
    clock: &mut C,
    finish: impl FnOnce(Matched<'_, 'a, A>, &mut C) -> R,
) -> Result<R, JoinRefusal> {
    let mut given = Given::of_join(
        call.how,
        by.iter().map(|k| k.to_string()).collect(),
        call.by_y.map(|b| b.iter().map(|k| k.to_string()).collect()),
        shared.is_some(),
    );
    ordered::given_of(call.ordered.as_ref(), &mut given);
    let by_y = call.by_y.unwrap_or(by);
    let y_argument = if call.by_y.is_some() { "by_y" } else { "by" };
    let mut xs =
        key_columns_named(x, x_def, by).map_err(|e| unread_keys_refusal(e, Side::X, "by"))?;
    let mut ys = key_columns_named(y, y_def, by_y)
        .map_err(|e| unread_keys_refusal(e, Side::Y, y_argument))?;
    // The cells of two keys that a join pairs are equal, so that a key that
    // either table marks `sensitive` is withheld in both.
    for (a, b) in xs.columns.keys.iter_mut().zip(&mut ys.columns.keys) {
        a.sensitive |= b.sensitive;
        b.sensitive = a.sensitive;
    }
    for (side, rows) in [(Side::X, xs.rows), (Side::Y, ys.rows)] {
        if rows as u64 > MAX_ROWS {
            return Err(JoinRefusal::Rows {
                rows: rows as u64,
                table: Some(side),
            });
        }
    }
    let kinds = pairs_of(&xs, &ys, call.how)?;
    // The ordered columns of each table, of kinds that order alike.
    let ordered_columns = match shape {
        Some(sh) => {
            let read = |t: A, def: &TableDef, names: &[&str], side: Side, argument: &str| {
                key_columns(t, def, names).map_err(|e| unread_keys_refusal(e, side, argument))
            };
            let xo = read(x, x_def, &sh.x, Side::X, sh.x_argument)?;
            let yo = read(y, y_def, &sh.y, Side::Y, sh.y_argument)?;
            let kinds = ordered_kinds(&xo, sh.x_argument, &yo, sh.y_argument)?;
            Some((xo, yo, kinds))
        }
        None => None,
    };
    let columns = result_columns(&xs, &ys, call, &given)?;
    // The memory of the match, from the counts of the rows and the key
    // columns, admitted before the keys are encoded; the call's budget holds
    // it for the sorts whose bytes follow from the sizes of the groups.
    let (nx, ny) = (xs.rows as u64, ys.rows as u64);
    let (match_need, by_need) = match_bytes(
        (nx, ny),
        kinds.len(),
        ordered_columns
            .as_ref()
            .map(|(xo, yo, _)| (xo.keys.len(), yo.keys.len())),
        call.threads,
    );
    let budget = crate::memory::Budget::new(call.function(), call.memory_limit);
    let match_refused = |memory| JoinRefusal::Memory {
        memory,
        rows: None,
        x_rows: nx,
    };
    budget.admit(MATCH, match_need).map_err(match_refused)?;
    let matching = budget.holding(MATCH, match_need);
    // One key for each row of each table, and the pairs of key columns whose
    // keys of `x` are unchecked (`encode::PairKeys::unchecked`).
    // The maps of distinct keys, whose bytes follow from the values, admit
    // within the budget of the match.
    let admit_maps = |bytes| matching.admit(KEY_MAPS, bytes);
    // The index of `y`, whose bytes follow from the range of its keys, admits
    // within the budget of the match.
    let admit_index = |bytes| matching.admit(INDEX, bytes);
    let encode_all = |defer: bool| -> Result<_, JoinRefusal> {
        let mut kx = Vec::with_capacity(kinds.len());
        let mut ky = Vec::with_capacity(kinds.len());
        let mut unchecked = Vec::new();
        for (k, &(a, b)) in kinds.iter().enumerate() {
            let p = encode::pair_keys(
                &Key { columns: &xs, k },
                a,
                &Key { columns: &ys, k },
                b,
                call.threads,
                defer,
                &admit_maps,
            )
            .map_err(match_refused)?;
            if p.unchecked {
                unchecked.push(k);
            }
            kx.push(p.x);
            ky.push(p.y);
        }
        let (kx, ky) = encode::combine(kx, ky, &admit_maps).map_err(match_refused)?;
        Ok((kx, ky, unchecked))
    };
    let mut endpoints_missing = None;
    let mut sort_memory = None;
    let mut ordered_keys = None;
    let (m, counts) = match (&ordered_columns, shape) {
        (Some((xo, yo, okinds)), Some(sh)) => {
            // The keys of `by`, read checked, which the match frees once it
            // numbers the groups, and the ordered keys in one space.
            let by_keys = match kinds.is_empty() {
                true => None,
                false => {
                    let (kx, ky, _) = encode_all(false)?;
                    Some((kx, ky))
                }
            };
            let sources: Vec<Key<'_, 'a, A>> = (0..xo.keys.len())
                .map(|k| Key { columns: xo, k })
                .chain((0..yo.keys.len()).map(|k| Key { columns: yo, k }))
                .collect();
            let columns: Vec<(&dyn encode::KeySource<'a>, ColumnKind)> = sources
                .iter()
                .zip(okinds)
                .map(|(c, &k)| (c as &dyn encode::KeySource<'a>, k))
                .collect();
            let (keys, doubles) =
                encode::ordered_keys(&columns, call.threads).map_err(match_refused)?;
            clock.lap("encode");
            // The budget of the match once its groups replace the keys of
            // `by`, which it frees then: the sorts and the lists admit beside
            // the rest of the match.
            let grouped = budget.holding(MATCH, match_need.saturating_sub(by_need));
            let budgets = search::Budgets {
                keyed: &matching,
                grouped: &grouped,
            };
            let m = match sh.kind {
                ordered::ShapeKind::AsOf { forward, exact } => {
                    let within = match call.ordered {
                        Some(Ordered::AsOf(AsOf {
                            max_distance: Some(d),
                            ..
                        })) => {
                            let kind = ordered::compared_kind(okinds[0], okinds[1]);
                            Some(ordered::within(d, kind, sh.x[0], doubles)?)
                        }
                        _ => None,
                    };
                    let rule = search::AsOfRule {
                        forward,
                        exact,
                        within,
                    };
                    let (m, refused) =
                        search::asof(by_keys, &keys[0], &keys[1], rule, call.threads, budgets)?;
                    if refused.x.is_some() || refused.y.is_some() {
                        sort_memory = Some(SortMemory {
                            function: call.function().to_string(),
                            x_rows: nx,
                            columns: xs
                                .keys
                                .iter()
                                .chain(&xo.keys)
                                .map(|k| k.name.clone())
                                .collect(),
                            y_keys: ys.keys.iter().map(|k| k.name.clone()).collect(),
                            y_ordered: yo.keys[0].name.clone(),
                            overlap: false,
                            x: refused.x,
                            y: refused.y,
                        });
                    }
                    m
                }
                ordered::ShapeKind::PointInY(bounds) => {
                    endpoints_missing = endpoints(&keys[1], &keys[2], yo, Side::Y, call)?;
                    let (m, in_place) = search::points_in_intervals(
                        by_keys,
                        &keys[0],
                        (&keys[1], &keys[2]),
                        bounds,
                        call.threads,
                        budgets,
                    )?;
                    sort_memory = in_place.map(|y| overlap_sort_memory(y, nx, &ys, yo, call));
                    m
                }
                ordered::ShapeKind::IntervalInX(bounds) => {
                    endpoints_missing = endpoints(&keys[0], &keys[1], xo, Side::X, call)?;
                    let (m, in_place) = search::intervals_holding_points(
                        by_keys,
                        (&keys[0], &keys[1]),
                        &keys[2],
                        bounds,
                        call.threads,
                        budgets,
                    )?;
                    sort_memory = in_place.map(|y| overlap_sort_memory(y, nx, &ys, yo, call));
                    m
                }
            };
            let counts = kernel::counts(&m, call.threads);
            ordered_keys = Some(keys);
            (m, counts)
        }
        _ => {
            let (kx, ky, unchecked) = encode_all(true)?;
            clock.lap("encode");
            let first =
                kernel::matches(&kx, &ky, call.threads, &admit_index).map_err(match_refused)?;
            let first_counts = kernel::counts(&first, call.threads);
            // The rows of `x` that match none take the check of their texts;
            // where one fails, every key is read checked, and the match runs
            // again.
            let all_shared = unchecked.is_empty() || first_counts.unmatched == 0 || {
                let rows =
                    kernel::choose(&first, |n| n == 0, call.threads).map_err(match_refused)?;
                unchecked
                    .iter()
                    .all(|&k| encode::shared_at(&Key { columns: &xs, k }, &rows))
            };
            if all_shared {
                (first, first_counts)
            } else {
                drop(first);
                let checked = encode_all(false)?;
                let m = kernel::matches(&checked.0, &checked.1, call.threads, &admit_index)
                    .map_err(match_refused)?;
                let counts = kernel::counts(&m, call.threads);
                (m, counts)
            }
        }
    };
    // The key columns that a refusal names for each table: those of `by`,
    // then the ordered columns.
    let x_named: Vec<&KeyColumns<'a, A>> = std::iter::once(&xs.columns)
        .chain(ordered_columns.as_ref().map(|o| &o.0))
        .collect();
    let y_named: Vec<&KeyColumns<'a, A>> = std::iter::once(&ys.columns)
        .chain(ordered_columns.as_ref().map(|o| &o.1))
        .collect();
    clock.lap("match");
    let filters = call.how.filters();
    // The keys of `y` that rows of `x` match, where a check or the kind of
    // join reads them.
    let hits = match call.how.outer_y()
        || call.must_match.of(Side::Y)
        || (!filters && call.relationship.once(Side::Y))
    {
        true => Some(kernel::hits(&m, call.threads).map_err(match_refused)?),
        false => None,
    };
    if !filters {
        if call.relationship.once(Side::X) && counts.several > 0 {
            // Without the memory for the matches of `y`, the relationship that admits any.
            let of_y = hits.or_else(|| kernel::hits(&m, call.threads).ok());
            let y_several = of_y.is_none_or(|h| m.first.iter().any(|&g| h.several(g)));
            let admits = Relationship::strictest(true, y_several);
            let refused = (call.relationship, admits);
            return Err(breach_of_x(&m, &x_named, refused, &given));
        }
        if call.relationship.once(Side::Y)
            && let Some(h) = &hits
            && let Some(e) = breach_of_y(
                &m,
                h,
                &y_named,
                (
                    call.relationship,
                    Relationship::strictest(counts.several > 0, true),
                ),
                &given,
            )
        {
            return Err(e);
        }
    }
    if call.must_match.of(Side::X) && counts.unmatched > 0 {
        let rows = kernel::choose(&m, |n| n == 0, call.threads).map_err(match_refused)?;
        return Err(must_match_refusal(
            &rows,
            &x_named,
            Side::X,
            call.must_match,
            &given,
        ));
    }
    let only_y = match &hits {
        Some(h) if call.how.outer_y() || call.must_match.of(Side::Y) => {
            kernel::unmatched_rows(&m, h).map_err(match_refused)?
        }
        _ => Vec::new(),
    };
    if call.must_match.of(Side::Y) && !only_y.is_empty() {
        return Err(must_match_refusal(
            &only_y,
            &y_named,
            Side::Y,
            call.must_match,
            &given,
        ));
    }
    clock.lap("verify");
    let rows = match call.how {
        How::Left => counts.pairs + counts.unmatched,
        How::Inner => counts.pairs,
        How::Right => counts.pairs + only_y.len() as u64,
        How::Full => counts.pairs + counts.unmatched + only_y.len() as u64,
        How::Semi => nx - counts.unmatched,
        How::Anti => counts.unmatched,
    };
    if rows > MAX_ROWS {
        return Err(JoinRefusal::Rows { rows, table: None });
    }
    // The memory of the result, admitted before its rows are allocated,
    // beside the matches that the call holds then; the call's message of
    // memory is that of its largest need above half the limit.
    let need = need_of(rows, &columns, &xs, x_def, &ys, y_def);
    let held = m
        .bytes()
        .saturating_add(hits.as_ref().map_or(0, kernel::Hits::bytes))
        .saturating_add(crate::memory::bytes(only_y.len() as u64, 4));
    budget
        .holding(MATCHES, held)
        .admit_need(&need)
        .map_err(|memory| memory_refusal(memory, rows, nx))?;
    let memory = budget.share();
    let rows = rows as usize;
    let table = result::joined_table(
        &crate::table::input::Input::new(x_def, &xs.meta, &xs.names),
        &crate::table::input::Input::new(y_def, &ys.meta, &ys.names),
        &columns,
        call,
        &given,
        result::Unmatched {
            x: counts.unmatched,
            y: only_y.len() as u64,
        },
    );
    let default_keys = shared.map(|keys| DefaultKeys {
        function: call.function().to_string(),
        given: given.clone(),
        keys: keys.to_vec(),
        x_rows: nx,
        x_matched: nx - counts.unmatched,
    });
    Ok(finish(
        Matched {
            xs: &xs,
            ys: &ys,
            m: &m,
            counts,
            hits,
            only_y,
            rows,
            columns,
            table,
            default_keys,
            memory,
            endpoints_missing,
            sort_memory,
            shape,
            ordered_keys,
        },
        clock,
    ))
}

/// The kinds of the ordered columns `xo` of `x` and `yo` of `y`, in that
/// order: numbers, dates, date-times, or civil date-times, each column of `x`
/// of the kind and the unit of each of `y`.
fn ordered_kinds<'a, A: Access<'a>>(
    xo: &KeyColumns<'a, A>,
    x_argument: &str,
    yo: &KeyColumns<'a, A>,
    y_argument: &str,
) -> Result<Vec<ColumnKind>, JoinRefusal> {
    let mut kinds = Vec::with_capacity(xo.keys.len() + yo.keys.len());
    for (cols, side, argument) in [(xo, Side::X, x_argument), (yo, Side::Y, y_argument)] {
        for c in &cols.keys {
            let kind = ColumnKind::of(&c.ty).ok_or_else(|| JoinRefusal::KeyType {
                table: side,
                name: c.name.clone(),
                ty: Box::new(c.ty.clone()),
            })?;
            if matches!(Family::of(kind), Family::Logical | Family::Label) {
                return Err(JoinRefusal::OrderedType {
                    table: side,
                    argument: argument.to_string(),
                    name: c.name.clone(),
                    kind,
                });
            }
            kinds.push(kind);
        }
    }
    let nx = xo.keys.len();
    for (i, a) in xo.keys.iter().enumerate() {
        for (j, b) in yo.keys.iter().enumerate() {
            let (ka, kb) = (kinds[i], kinds[nx + j]);
            if Family::of(ka) != Family::of(kb) {
                return Err(JoinRefusal::OrderedKinds {
                    x: a.name.clone(),
                    y: b.name.clone(),
                    x_kind: ka,
                    y_kind: kb,
                });
            }
            if let (Some(u), Some(v)) = (&a.unit, &b.unit)
                && u != v
            {
                return Err(JoinRefusal::OrderedUnits {
                    x: a.name.clone(),
                    y: b.name.clone(),
                    x_unit: u.clone(),
                    y_unit: v.clone(),
                });
            }
        }
    }
    Ok(kinds)
}

/// The message `join_sort_memory` of an overlap join whose large groups of
/// `y` sorted in place (`in_place`): `x` of `x_rows` rows, the keys of `y`
/// (`ys`), and its ordered columns (`yo`), whose first, the start of an
/// interval or the point, orders its groups.
fn overlap_sort_memory<'a, A: Access<'a>>(
    in_place: SortedInPlace,
    x_rows: u64,
    ys: &KeyColumns<'a, A>,
    yo: &KeyColumns<'a, A>,
    call: &Join<'_>,
) -> SortMemory {
    SortMemory {
        function: call.function().to_string(),
        x_rows,
        columns: Vec::new(),
        y_keys: ys.keys.iter().map(|k| k.name.clone()).collect(),
        y_ordered: yo.keys[0].name.clone(),
        overlap: true,
        x: None,
        y: Some(in_place),
    }
}

/// The intervals of the endpoint keys `start` and `end` of the endpoint
/// columns `cols` of the table `side`: the refusal of an interval whose start
/// is after its end, and the message of the intervals of a missing or `NaN`
/// endpoint, `None` where there is none.
fn endpoints<'a, A: Access<'a>>(
    start: &[u64],
    end: &[u64],
    cols: &KeyColumns<'a, A>,
    side: Side,
    call: &Join<'_>,
) -> Result<Option<MissingEndpoints>, JoinRefusal> {
    let found = ordered::Intervals::of(start, end);
    let columns = [cols.keys[0].name.clone(), cols.keys[1].name.clone()];
    let (count, rows) = found.inverted;
    if count > 0 {
        return Err(JoinRefusal::EndpointsInverted {
            table: side,
            columns,
            count,
            first: rows
                .iter()
                .map(|&r| {
                    (
                        r,
                        cols.shown_cell(0, r as usize),
                        cols.shown_cell(1, r as usize),
                    )
                })
                .collect(),
        });
    }
    let (count, rows) = found.missing;
    Ok((count > 0).then(|| MissingEndpoints {
        function: call.function().to_string(),
        table: side,
        columns,
        count,
        rows,
    }))
}

/// The bytes that a join of `rows` rows allocates at its peak, by part
/// ([`crate::memory::Need`]): the result's columns `columns` at the host's
/// widths, from the kinds of the columns of `x` and `y`, and the rows of `x`
/// and of `y` that each row of the result takes.
fn need_of<'a, A: Access<'a>>(
    rows: u64,
    columns: &[JoinedColumn],
    xs: &NamedKeyColumns<'a, A>,
    x_def: &TableDef,
    ys: &NamedKeyColumns<'a, A>,
    y_def: &TableDef,
) -> crate::memory::Need {
    use crate::memory::{bytes, cell_bytes};
    let x_input = crate::table::input::Input::new(x_def, &xs.meta, &xs.names);
    let y_input = crate::table::input::Input::new(y_def, &ys.meta, &ys.names);
    let width = |input: &crate::table::input::Input<'_>, i: usize| {
        cell_bytes(input.column(i).0.as_ref().and_then(ColumnKind::of))
    };
    let widths: u64 = columns
        .iter()
        .map(|c| match c.source {
            Source::X(i) | Source::Key { x: i, .. } => width(&x_input, i),
            Source::Y(i) => width(&y_input, i),
        })
        .sum();
    crate::memory::Need::default()
        .part("the result's columns", bytes(rows, widths))
        .part(PAIRS, bytes(rows, 8))
}

/// The bytes that the match of a join of `nx` and `ny` rows of `x` and `y`
/// allocates at most by `keys` key columns of `by` and, in an ordered join,
/// the counts of the ordered columns of each table, on `threads` threads
/// ([`MATCH`]), a bound from counts that holds at once every vector of the
/// match: the keys of `by` of both tables, each column's and their
/// combination where `by` names several, twice in a join by equal keys,
/// which reads them again where a text's check fails
/// (`encode::pair_keys()`); what each row of `x` matches; the rows of `y`
/// by group ([`kernel::Buckets::of()`]); the groups that rows of `x` match
/// ([`kernel::hits_bytes()`]); and the rows of `x` and of `y` that match none.
/// An ordered join adds the ordered keys, the groups of both tables, the
/// sorted rows of `y` without the sorts of its large groups
/// (`search::Sorted`), which its budget admits as [`SORT_Y`], and the first
/// row of each run; an overlap join, the ends of the intervals, their
/// greatest ends, and the offsets of the lists, whose rows its budget admits
/// as [`MATCHES`]. The index of `y` by key, whose size follows from the range
/// of the keys, the budget admits as [`INDEX`] once the keys are encoded.
/// The second value is the part of the bound that the keys of `by` hold,
/// which an ordered match frees once its groups replace them
/// ([`search::Budgets`]).
fn match_bytes(
    (nx, ny): (u64, u64),
    keys: usize,
    ordered: Option<(usize, usize)>,
    threads: usize,
) -> (u64, u64) {
    use crate::memory::bytes;
    let both = nx.saturating_add(ny);
    let columns = (keys + usize::from(keys > 1)) as u64;
    let read = if ordered.is_some() { 1 } else { 2 };
    let by = bytes(both, 8 * columns).saturating_mul(read);
    let common = bytes(nx, 4)
        .saturating_add(bytes(ny, 12).saturating_add(8))
        .saturating_add(kernel::hits_bytes(ny, threads))
        .saturating_add(bytes(both, 4));
    let ordered = match ordered {
        None => 0,
        Some((ox, oy)) => {
            let overlap = if ox + oy > 2 {
                bytes(ny, 48).saturating_add(bytes(nx.saturating_add(1), 4))
            } else {
                0
            };
            bytes(nx, 8 * ox as u64)
                .saturating_add(bytes(ny, 8 * oy as u64))
                .saturating_add(bytes(both, 4))
                .saturating_add(bytes(ny, 4))
                .saturating_add(search::Sorted::fixed_bytes(ny, ny))
                .saturating_add(bytes(ny, 4))
                .saturating_add(overlap)
        }
    };
    (by.saturating_add(common).saturating_add(ordered), by)
}

/// The part of the need of a join that holds the rows of `x` and of `y` of
/// each row of the result, and of the allocations that hold them.
pub(super) const PAIRS: &str = "the rows of `x` and `y` of each row";

/// The part of the need of a join that its match of the rows of `x` and `y`
/// allocates, from the counts of their rows and key columns
/// ([`match_bytes()`]): the keys, the groups and the ordered index of an
/// ordered join, and what each row of `x` matches.
pub(super) const MATCH: &str = "the match of the rows of `x` and `y`";

/// The part of the need of a join that the index of `y` by key allocates
/// (`kernel::Index::of()`), whose size follows from the range of the keys:
/// 4 bytes for each row of `y` and 4 for each place of the direct or the
/// hashed index.
pub(super) const INDEX: &str = "the index of `y` by key";

/// The part of the need of an as-of join that its sort of the rows of `x` by
/// group and ordered value allocates (`search::asof_merged()`), which the
/// join skips for the search where the budget refuses it.
pub(super) const SORT_X: &str = "the sort of `x` by group and ordered value";

/// The part of the need of an ordered join that the radix sort of the large
/// groups of `y` by ordered value allocates, whose size follows from the
/// sizes of the groups.
pub(super) const SORT_Y: &str = "the sort of the large groups of `y`";

/// The part of the need of a join that the maps of the distinct keys of `y`
/// allocate where the keys are texts without the host's keys or `by` names
/// several columns whose ranges do not pack into 64 bits
/// (`encode::pair_keys()`, `encode::combine()`), whose size follows from the
/// values.
pub(super) const KEY_MAPS: &str = "the maps of the distinct keys of `y`";

/// The part of the need of a join that the matches of its rows hold while
/// the result's rows are allocated.
pub(super) const MATCHES: &str = "the matches of the rows of `x`";

/// The refusal `join_memory` of a call of `rows` rows of the result from
/// `x_rows` rows of `x` that its memory refuses: a need above the limit, or an
/// allocation that the allocator refused.
fn memory_refusal(memory: crate::memory::MemoryRefusal, rows: u64, x_rows: u64) -> JoinRefusal {
    JoinRefusal::Memory {
        memory,
        rows: Some(rows),
        x_rows,
    }
}

/// The rows of the join `call` that `m` matched, by row of `x` and of `y`,
/// with the result's columns, type, metadata, and rules. Each column of rows
/// reserves its memory by `try_reserve_exact()`, and a failure is the refusal
/// `join_memory` ([`MemoryRefusal::Failed`](crate::memory::MemoryRefusal)).
fn joined<'a, A: Access<'a>>(
    m: Matched<'_, 'a, A>,
    call: &Join<'_>,
    clock: &mut impl Clock,
) -> Result<Joined, JoinRefusal> {
    use crate::memory::{try_reserve, try_with_capacity};
    let Matched {
        xs,
        m,
        counts,
        only_y,
        rows,
        columns,
        table,
        default_keys,
        memory,
        endpoints_missing,
        sort_memory,
        ordered_keys,
        ..
    } = m;
    // The ordered keys serve the dry run alone; the pairs and the columns
    // take their memory.
    drop(ordered_keys);
    let nx = xs.rows as u64;
    let refused = |memory| memory_refusal(memory, rows as u64, nx);
    let y_none = matches!(call.how, How::Left | How::Full) && counts.unmatched > 0;
    let (x_rows, y_rows) = match call.how {
        How::Semi | How::Anti => {
            let all = if call.how == How::Semi {
                counts.unmatched == 0
            } else {
                counts.unmatched == nx
            };
            let keep = call.how == How::Semi;
            let x_rows = if all {
                None
            } else {
                Some(kernel::chosen(m, |n| (n > 0) == keep, rows, call.threads).map_err(refused)?)
            };
            (x_rows, None)
        }
        how => {
            let unmatched = matches!(how, How::Left | How::Full);
            let alone = only_y.len();
            // Each row of `x` once, in order: its columns are shared.
            let once = counts.several == 0 && (unmatched || counts.unmatched == 0);
            let (mut xr, mut yr) = if once {
                let mut yr = try_with_capacity(m.rows() + alone, PAIRS).map_err(refused)?;
                m.extend_partners(&mut yr);
                (None, yr)
            } else {
                let p = kernel::pairs(m, unmatched, rows - alone, alone, call.threads)
                    .map_err(refused)?;
                (Some(p.x), p.y)
            };
            if alone > 0 {
                let xr = match &mut xr {
                    Some(xr) => xr,
                    None => {
                        let mut all = try_with_capacity(xs.rows + alone, PAIRS).map_err(refused)?;
                        all.extend(0..xs.rows as u32);
                        xr.insert(all)
                    }
                };
                try_reserve(xr, alone, PAIRS).map_err(refused)?;
                try_reserve(&mut yr, alone, PAIRS).map_err(refused)?;
                xr.extend(std::iter::repeat_n(NONE, alone));
                yr.extend_from_slice(&only_y);
            }
            (xr, Some(yr))
        }
    };
    clock.lap("pair");
    Ok(Joined {
        rows,
        x_rows,
        y_rows,
        columns,
        table,
        default_keys,
        memory,
        endpoints_missing,
        sort_memory,
        y_none,
    })
}

/// The refusals of the arguments alone, and the checked columns of the
/// ordered match of an as-of or an overlap join.
fn arguments<'c>(call: &Join<'c>) -> Result<Option<ordered::Shape<'c>>, JoinRefusal> {
    let shape = call.ordered.as_ref().map(Ordered::shape).transpose()?;
    if call.how.filters() {
        let refused = if call.relationship != Relationship::ManyToOne {
            Some("relationship")
        } else if call.must_match != MustMatch::None {
            Some("must_match")
        } else if call.suffix_y.is_some() {
            Some("suffix_y")
        } else {
            None
        };
        if let Some(argument) = refused {
            return Err(JoinRefusal::Filtering {
                how: call.how,
                argument: argument.to_string(),
            });
        }
    }
    let Some(by) = call.by else {
        if call.by_y.is_some() {
            return Err(JoinRefusal::ByYAlone);
        }
        // The ordered column of `y` may share its name with that of `x`.
        if let Some(suffix) = call.suffix_y
            && shape.is_none()
        {
            return Err(JoinRefusal::SuffixYAlone {
                suffix: suffix.to_string(),
            });
        }
        return Ok(shape);
    };
    if by.is_empty() && shape.is_none() {
        return Err(JoinRefusal::ByEmpty);
    }
    if let Some(b) = call.by_y
        && b.len() != by.len()
    {
        return Err(JoinRefusal::ByCount {
            by: by.len() as u64,
            by_y: b.len() as u64,
        });
    }
    Ok(shape)
}

/// The refusal of key columns that do not read.
fn unread_keys_refusal(e: KeysNotRead, table: Side, argument: &str) -> JoinRefusal {
    match e {
        KeysNotRead::Key(KeyError::Repeated { name, at }) => JoinRefusal::KeyRepeated {
            argument: argument.to_string(),
            name,
            at: at as u64,
        },
        KeysNotRead::Key(KeyError::Unknown { name, columns }) => JoinRefusal::KeyUnknown {
            table,
            argument: argument.to_string(),
            nearest: crate::name::nearest_column(&name, columns.iter().map(String::as_str))
                .map(str::to_string),
            name,
        },
        KeysNotRead::Key(KeyError::Unread { name, why }) => {
            JoinRefusal::KeyUnread { table, name, why }
        }
        KeysNotRead::Table(why) => JoinRefusal::TableUnread { table, why },
    }
}

/// The kinds of each pair of keys, which compare, and in a right and a full
/// join are of one kind and one set of levels.
fn pairs_of<'a, A: Access<'a>>(
    xs: &KeyColumns<'a, A>,
    ys: &KeyColumns<'a, A>,
    how: How,
) -> Result<Vec<(ColumnKind, ColumnKind)>, JoinRefusal> {
    let kind = |cols: &KeyColumns<'a, A>, side: Side, k: usize| {
        let c = &cols.keys[k];
        ColumnKind::of(&c.ty).ok_or_else(|| JoinRefusal::KeyType {
            table: side,
            name: c.name.clone(),
            ty: Box::new(c.ty.clone()),
        })
    };
    let mut out = Vec::with_capacity(xs.keys.len());
    for k in 0..xs.keys.len() {
        let (a, b) = (kind(xs, Side::X, k)?, kind(ys, Side::Y, k)?);
        let (cx, cy) = (&xs.keys[k], &ys.keys[k]);
        if Family::of(a) != Family::of(b) {
            return Err(JoinRefusal::KeyKinds {
                x: cx.name.clone(),
                y: cy.name.clone(),
                x_kind: a,
                y_kind: b,
            });
        }
        if let (Some(u), Some(v)) = (&cx.unit, &cy.unit)
            && u != v
        {
            return Err(JoinRefusal::KeyUnits {
                x: cx.name.clone(),
                y: cy.name.clone(),
                x_unit: u.clone(),
                y_unit: v.clone(),
            });
        }
        if how.outer_y() {
            if a != b {
                return Err(JoinRefusal::OuterKinds {
                    how,
                    x: cx.name.clone(),
                    y: cy.name.clone(),
                    x_kind: a,
                    y_kind: b,
                    x_type: Box::new(cx.ty.clone()),
                    sensitive: cx.sensitive,
                });
            }
            if let ColumnKind::Factor { ordered } = b {
                let y_levels = levels_of(ys, k);
                if levels_of(xs, k) != y_levels {
                    return Err(JoinRefusal::OuterLevels {
                        how,
                        x: cx.name.clone(),
                        y: cy.name.clone(),
                        y_levels: y_levels.into_iter().map(str::to_string).collect(),
                        y_ordered: ordered,
                        x_type: Box::new(cx.ty.clone()),
                        sensitive: cx.sensitive,
                    });
                }
            }
        }
        out.push((a, b));
    }
    Ok(out)
}

/// The levels of the factor key `k`: those of its type, or, for
/// `type_factor_open()`, those that its column holds.
fn levels_of<'s, 'a, A: Access<'a>>(cols: &'s KeyColumns<'a, A>, k: usize) -> Vec<&'s str> {
    match cols.keys[k].ty.factor_parts() {
        Some((Some(levels), _)) => levels.iter().map(|l| &**l).collect(),
        _ => cols
            .levels(k)
            .unwrap_or_default()
            .iter()
            .map(|l| l.as_ref())
            .collect(),
    }
}

/// The columns of the result, by name: those of `x`, then those of `y`
/// outside its keys, with `suffix_y` where `x` holds their names.
fn result_columns<'a, A: Access<'a>>(
    xs: &NamedKeyColumns<'a, A>,
    ys: &NamedKeyColumns<'a, A>,
    call: &Join<'_>,
    given: &Given,
) -> Result<Vec<JoinedColumn>, JoinRefusal> {
    let key_of = |i: usize| xs.keys.iter().position(|c| c.at == i);
    let mut out: Vec<JoinedColumn> = xs
        .names
        .iter()
        .enumerate()
        .map(|(i, name)| JoinedColumn {
            name: name.to_string(),
            source: match key_of(i) {
                Some(k) if !call.how.filters() => Source::Key {
                    x: i,
                    y: ys.keys[k].at,
                },
                _ => Source::X(i),
            },
        })
        .collect();
    if call.how.filters() {
        return Ok(out);
    }
    let x_names = NameIndex::new(xs.names.len());
    let held = |n: &str| x_names.find(n, |i| &xs.names[i]) != Found::Absent;
    let rest: Vec<(usize, &std::borrow::Cow<'_, str>)> = ys
        .names
        .iter()
        .enumerate()
        .filter(|(j, _)| !ys.keys.iter().any(|c| c.at == *j))
        .collect();
    let clash: Vec<String> = rest
        .iter()
        .filter(|(_, n)| held(n))
        .map(|(_, n)| n.to_string())
        .collect();
    if !clash.is_empty() && call.suffix_y.is_none() {
        return Err(JoinRefusal::Names {
            names: clash,
            given: Box::new(given.clone()),
        });
    }
    for (j, name) in rest {
        let name = match call.suffix_y {
            Some(s) if held(name) => format!("{name}{s}"),
            _ => name.to_string(),
        };
        out.push(JoinedColumn {
            name,
            source: Source::Y(j),
        });
    }
    // A suffixed name that another column holds.
    let mut twice: Vec<String> = Vec::new();
    let mut reported = vec![false; out.len()];
    for (c, e) in out.iter().zip(earlier(out.len(), |i| &out[i].name)) {
        if let Some(first) = e
            && !std::mem::replace(&mut reported[first], true)
        {
            twice.push(c.name.clone());
        }
    }
    if !twice.is_empty() {
        return Err(JoinRefusal::SuffixNames {
            suffix: call.suffix_y.unwrap_or_default().to_string(),
            names: twice,
        });
    }
    Ok(out)
}

/// The values of the keys of the row `r` of a table, by column: those of
/// each of `cols`, the keys of `by` and the ordered columns, in order.
fn key_of<'a, A: Access<'a>>(cols: &[&KeyColumns<'a, A>], r: usize) -> Vec<(String, Shown)> {
    cols.iter()
        .flat_map(|cols| {
            cols.keys
                .iter()
                .enumerate()
                .map(move |(k, c)| (c.name.clone(), cols.shown_cell(k, r)))
        })
        .collect()
}

/// The refusal of rows of `x` that match several rows of `y`: the number of
/// their keys, and the first. The relationships are that of the call and the strictest
/// that admits the matches.
fn breach_of_x<'a, A: Access<'a>>(
    m: &kernel::Matches,
    xs: &[&KeyColumns<'a, A>],
    (relationship, admits): (Relationship, Relationship),
    given: &Given,
) -> JoinRefusal {
    let mut seen = vec![false; m.first.len().max(m.rows())];
    let mut keys = 0u64;
    let mut first = None;
    for i in 0..m.rows() {
        if m.count(i) > 1 {
            let g = m.counted(i);
            if !seen[g] {
                seen[g] = true;
                keys += 1;
                first.get_or_insert(i);
            }
        }
    }
    let i = first.unwrap_or(0);
    let ys = m.rows_of(i);
    JoinRefusal::Relationship {
        relationship,
        admits,
        side: Side::X,
        keys,
        first: Breach {
            key: key_of(xs, i),
            row: i as u64,
            matches: ys.iter().take(LISTED).map(|&r| u64::from(r)).collect(),
            count: ys.len() as u64,
        },
        given: Box::new(given.clone()),
    }
}

/// The refusal of rows of `y` that several rows of `x` match, where some do:
/// the number of their keys, and the first, with the relationships of [`breach_of_x`].
fn breach_of_y<'a, A: Access<'a>>(
    m: &kernel::Matches,
    hits: &kernel::Hits,
    ys: &[&KeyColumns<'a, A>],
    (relationship, admits): (Relationship, Relationship),
    given: &Given,
) -> Option<JoinRefusal> {
    let first = &m.first;
    let mut keys = 0u64;
    let mut g = None;
    for (r, &f) in first.iter().enumerate() {
        if f as usize == r && hits.several(f) {
            keys += 1;
            g.get_or_insert(f);
        }
    }
    let g = g?;
    let xs: Vec<u64> = (0..m.rows())
        .filter(|&i| m.matches_group(i, g))
        .map(|i| i as u64)
        .collect();
    Some(JoinRefusal::Relationship {
        relationship,
        admits,
        side: Side::Y,
        keys,
        first: Breach {
            key: key_of(ys, g as usize),
            row: u64::from(g),
            matches: xs.iter().take(LISTED).copied().collect(),
            count: xs.len() as u64,
        },
        given: Box::new(given.clone()),
    })
}

/// The refusal of the rows `rows` of `side` that match no row of the other
/// table.
fn must_match_refusal<'a, A: Access<'a>>(
    rows: &[u32],
    cols: &[&KeyColumns<'a, A>],
    side: Side,
    must_match: MustMatch,
    given: &Given,
) -> JoinRefusal {
    JoinRefusal::MustMatch {
        must_match,
        side,
        count: rows.len() as u64,
        first: rows
            .iter()
            .take(LISTED)
            .map(|&r| Unmatched {
                row: u64::from(r),
                key: key_of(cols, r as usize),
            })
            .collect(),
        given: Box::new(given.clone()),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::access::Json;
    use serde_json::{Value, json};

    /// The argument of each option of a table operation takes the names of the
    /// option's enum, in their order ([`crate::arguments::field_type()`]).
    #[test]
    fn the_argument_of_an_option_takes_the_names_of_its_enum() {
        use crate::ir::FieldType;
        use crate::table::reshape::RowOrder;
        let options: [(&str, Vec<&str>); 6] = [
            ("how", How::ALL.map(How::name).to_vec()),
            (
                "relationship",
                Relationship::ALL.map(Relationship::name).to_vec(),
            ),
            ("must_match", MustMatch::ALL.map(MustMatch::name).to_vec()),
            (
                "search_direction",
                SearchDirection::ALL.map(SearchDirection::name).to_vec(),
            ),
            ("bounds", Bounds::ALL.map(Bounds::name).to_vec()),
            ("row_order", RowOrder::ALL.map(RowOrder::name).to_vec()),
        ];
        for (key, names) in options {
            let Some(FieldType::Character(t)) = crate::arguments::field_type(key) else {
                panic!("`{key}` is an argument of strings");
            };
            let values = t.values.expect("the names that the argument takes");
            assert_eq!(
                values.iter().map(|v| &**v).collect::<Vec<_>>(),
                names,
                "{key}"
            );
        }
    }

    /// A table of the columns `columns`, each `(name, kind)`, with an option
    /// for each.
    fn def(name: &str, columns: &[(&str, Value)]) -> TableDef {
        let columns: Vec<Value> = columns
            .iter()
            .map(|(n, t)| json!({"name": n, "type": {"kind": "option", "inner": t}}))
            .collect();
        crate::ir::json::test_support::from_value(
            json!({"name": name, "version": 1, "columns": columns}),
            &crate::rules::NoLookup,
        )
        .unwrap()
    }

    /// A call with the default arguments.
    fn call<'c>(by: &'c [&'c str], how: How) -> Join<'c> {
        Join::default().by(by).how(how)
    }

    /// A call that admits any number of matches, where the kind of join
    /// takes the argument.
    fn many<'c>(by: &'c [&'c str], how: How) -> Join<'c> {
        Join {
            relationship: if how.filters() {
                Relationship::ManyToOne
            } else {
                Relationship::ManyToMany
            },
            ..call(by, how)
        }
    }

    fn integers() -> Value {
        json!({"kind": "integer"})
    }

    /// Visits, by patient, and patients.
    fn visits() -> (TableDef, Value, TableDef, Value) {
        let x = def(
            "Visits",
            &[("id", integers()), ("sbp", json!({"kind": "double"}))],
        );
        let y = def("Patients", &[("id", integers()), ("age", integers())]);
        let xv = json!({"$length": 5, "id": [1, 1, 2, 3, null], "sbp": [120, 135, 118, 141, 125]});
        let yv = json!({"$length": 4, "id": [3, 1, 4, 2], "age": [70, 50, 40, 60]});
        (x, xv, y, yv)
    }

    /// A table of the columns `columns`, each `(name, type)` as the IR writes
    /// it, `open` where it admits other columns, with the rules `rules`.
    fn declared(name: &str, columns: &[(&str, Value)], open: bool, rules: Value) -> TableDef {
        let columns: Vec<Value> = columns
            .iter()
            .map(|(n, t)| json!({"name": n, "type": t}))
            .collect();
        crate::ir::json::test_support::from_value(
            json!({
                "name": name, "version": 1, "columns": columns, "open": open, "rules": rules
            }),
            &crate::rules::NoLookup,
        )
        .unwrap()
    }

    /// Patients of a key of whole numbers from 1 and ages from 0, and labs of
    /// any key and values from 0, each with a rule.
    fn typed(open: bool) -> (TableDef, Value, TableDef, Value) {
        let x = declared(
            "Patients",
            &[
                ("id", json!({"kind": "integer", "min": 1})),
                ("age", json!({"kind": "integer", "min": 0})),
            ],
            open,
            json!([{"id": "ADULT", "invariant": {">=": [{"val": ["age"]}, 18]}}]),
        );
        let y = declared(
            "Labs",
            &[
                (
                    "patient",
                    json!({"kind": "option", "inner": {"kind": "integer"}}),
                ),
                ("crp", json!({"kind": "double", "min": 0})),
            ],
            true,
            json!([{"id": "CRP", "invariant": {"<": [{"val": ["crp"]}, 500]}}]),
        );
        let xv = json!({"$length": 3, "id": [1, 2, 3], "age": [40, 50, 60]});
        let yv = json!({"$length": 3, "patient": [3, 1, 9], "crp": [1.5, 2.5, 0.5]});
        (x, xv, y, yv)
    }

    /// The result of a join of the tables of [`typed`] by their keys.
    fn typed_join(open: bool, how: How, must_match: MustMatch) -> Joined {
        let (x, xv, y, yv) = typed(open);
        let by_y: &[&str] = &["patient"];
        let c = Join {
            by_y: Some(by_y),
            must_match,
            ..call(&["id"], how)
        };
        join(Json::new(&xv), &x, Json::new(&yv), &y, &c).unwrap()
    }

    /// The text of the type that column `i` of a result stores.
    fn stored(j: &Joined, i: usize) -> Option<String> {
        j.table
            .meta
            .stored_type(i)
            .map(|t| crate::ir::notation::notation(t, &crate::problem::Neutral))
    }

    #[test]
    fn the_result_keeps_the_type_of_x_where_the_call_guarantees_its_rows() {
        // A left join of an open type adds the columns of `y`.
        assert!(
            typed_join(true, How::Left, MustMatch::None)
                .table
                .keeps_type
        );
        assert!(
            typed_join(true, How::Inner, MustMatch::None)
                .table
                .keeps_type
        );
        assert!(
            typed_join(false, How::Semi, MustMatch::None)
                .table
                .keeps_type
        );
        assert!(
            typed_join(false, How::Anti, MustMatch::None)
                .table
                .keeps_type
        );
        // A closed type admits no column of `y`.
        assert!(
            !typed_join(false, How::Left, MustMatch::None)
                .table
                .keeps_type
        );
        // A right and a full join may hold rows of `y` alone.
        assert!(
            !typed_join(true, How::Right, MustMatch::None)
                .table
                .keeps_type
        );
        assert!(
            !typed_join(true, How::Full, MustMatch::None)
                .table
                .keeps_type
        );
        // A relationship that lets a row of `x` match several rows.
        let (x, xv, y, yv) = typed(true);
        let by_y: &[&str] = &["patient"];
        let c = Join {
            by_y: Some(by_y),
            ..many(&["id"], How::Left)
        };
        let j = join(Json::new(&xv), &x, Json::new(&yv), &y, &c).unwrap();
        assert!(!j.table.keeps_type);
    }

    #[test]
    fn a_filled_table_stores_the_optional_form_of_its_types() {
        // A left join fills the columns of `y`; the declared columns of `x`
        // store nothing in a value of its type.
        let j = typed_join(true, How::Left, MustMatch::None);
        assert_eq!(stored(&j, 0), None);
        assert_eq!(stored(&j, 1), None);
        assert_eq!(stored(&j, 2).as_deref(), Some("double [0, Inf] or missing"));
        // `must_match` of `x` leaves no row of `x` alone.
        let (x, _, y, yv) = typed(false);
        let xv = json!({"$length": 2, "id": [3, 1], "age": [60, 40]});
        let by_y: &[&str] = &["patient"];
        let c = Join {
            by_y: Some(by_y),
            must_match: MustMatch::X,
            ..call(&["id"], How::Left)
        };
        let j = join(Json::new(&xv), &x, Json::new(&yv), &y, &c).unwrap();
        assert_eq!(stored(&j, 2).as_deref(), Some("double [0, Inf]"));
        // A full join fills both tables; its key holds the union of the keys'
        // types, the integer or missing of `y` without the bound of `x`.
        let j = typed_join(true, How::Full, MustMatch::None);
        assert_eq!(stored(&j, 0), None);
        assert_eq!(
            stored(&j, 1).as_deref(),
            Some("integer [0, Inf) or missing")
        );
        assert_eq!(stored(&j, 2).as_deref(), Some("double [0, Inf] or missing"));
        // An inner join fills neither; a raven stores the declared types.
        let j = typed_join(false, How::Inner, MustMatch::None);
        assert!(!j.table.keeps_type);
        assert_eq!(stored(&j, 0).as_deref(), Some("integer [1, Inf)"));
        assert_eq!(stored(&j, 2).as_deref(), Some("double [0, Inf]"));
    }

    #[test]
    fn a_call_without_by_takes_the_names_that_both_tables_share() {
        let (x, xv, y, yv) = visits();
        let c = Join {
            by: None,
            ..call(&[], How::Left)
        };
        let j = join(Json::new(&xv), &x, Json::new(&yv), &y, &c).unwrap();
        let keys = j.default_keys.as_ref().unwrap();
        assert_eq!(keys.keys, ["id"]);
        // The visit of a missing patient matches none.
        assert_eq!((keys.x_matched, keys.x_rows), (4, 5));
        assert!(keys.given.shared);
        assert_eq!(*keys.given.by, ["id"]);
        let names: Vec<&str> = j.columns.iter().map(|c| c.name.as_str()).collect();
        assert_eq!(names, ["id", "sbp", "age"]);
        // The same call with `by` gives the same rows and names no keys.
        let given = join(
            Json::new(&xv),
            &x,
            Json::new(&yv),
            &y,
            &call(&["id"], How::Left),
        )
        .unwrap();
        assert_eq!(
            (given.x_rows, given.y_rows),
            (j.x_rows.clone(), j.y_rows.clone())
        );
        assert!(given.default_keys.is_none());
        // Tables that share no name, `by_y` alone, and `suffix_y` alone.
        let (px, pv, ly, lv) = typed(true);
        let refused = |c: &Join<'_>, (tx, vx, ty, vy): (&TableDef, &Value, &TableDef, &Value)| {
            join(Json::new(vx), tx, Json::new(vy), ty, c).err()
        };
        assert!(matches!(
            refused(&c, (&px, &pv, &ly, &lv)),
            Some(JoinRefusal::ByNone { .. })
        ));
        let by_y: &[&str] = &["id"];
        let alone = Join {
            by_y: Some(by_y),
            ..c
        };
        assert_eq!(
            refused(&alone, (&x, &xv, &y, &yv)),
            Some(JoinRefusal::ByYAlone)
        );
        let suffixed = Join {
            suffix_y: Some("_y"),
            ..c
        };
        assert!(matches!(
            refused(&suffixed, (&x, &xv, &y, &yv)),
            Some(JoinRefusal::SuffixYAlone { .. })
        ));
        // A refusal after the keys are taken keeps its code and names them.
        let one = Join {
            relationship: Relationship::OneToOne,
            ..c
        };
        match refused(&one, (&x, &xv, &y, &yv)) {
            Some(JoinRefusal::SharedKeys { keys, refusal }) => {
                assert_eq!(keys, ["id"]);
                assert!(matches!(*refusal, JoinRefusal::Relationship { .. }));
            }
            other => panic!("{other:?}"),
        }
        assert_eq!(
            shared_names(
                &["b".into(), "a".into(), "c".into()],
                &["a".into(), "b".into()]
            ),
            ["b", "a"]
        );
    }

    #[test]
    fn the_result_lists_the_types_it_changes_with_the_rows_that_match_none() {
        let listed = |j: &Joined| -> Vec<String> {
            j.table
                .types
                .changes
                .iter()
                .map(|c| {
                    format!(
                        "{} {}: {} to {}",
                        c.table.map_or("key", Side::name),
                        c.name,
                        crate::ir::notation::notation(&c.from, &crate::problem::Neutral),
                        crate::ir::notation::notation(&c.to, &crate::problem::Neutral)
                    )
                })
                .collect()
        };
        // A left join changes the columns of `y`; patient 2 has no lab.
        let j = typed_join(true, How::Left, MustMatch::None);
        assert_eq!(
            listed(&j),
            ["y crp: double [0, Inf] to double [0, Inf] or missing"]
        );
        assert_eq!(j.table.types.x_unmatched, 1);
        // A full join changes the key, which takes the lab of patient 9, and
        // the columns of both tables.
        let j = typed_join(true, How::Full, MustMatch::None);
        assert_eq!(
            listed(&j),
            [
                "key id: integer [1, Inf) to integer or missing",
                "x age: integer [0, Inf) to integer [0, Inf) or missing",
                "y crp: double [0, Inf] to double [0, Inf] or missing",
            ]
        );
        // An inner join, and a join whose `must_match` leaves no row alone,
        // change none.
        assert!(
            typed_join(true, How::Inner, MustMatch::None)
                .table
                .types
                .is_empty()
        );
        let (x, _, y, yv) = typed(false);
        let xv = json!({"$length": 2, "id": [3, 1], "age": [60, 40]});
        let by_y: &[&str] = &["patient"];
        let c = Join {
            by_y: Some(by_y),
            must_match: MustMatch::X,
            ..call(&["id"], How::Left)
        };
        let j = join(Json::new(&xv), &x, Json::new(&yv), &y, &c).unwrap();
        assert!(j.table.types.is_empty());
    }

    #[test]
    fn the_result_keeps_the_rules_of_each_table_whose_rows_it_holds_whole() {
        let ids = |j: &Joined| {
            let ids = |rules: &[crate::diagnostic::join_rules::JoinRule]| -> Vec<String> {
                rules
                    .iter()
                    .map(|r| format!("{}:{}", r.table, r.id.as_deref().unwrap_or("")))
                    .collect()
            };
            (ids(&j.table.rules.kept), ids(&j.table.rules.left))
        };
        let own = |j: &Joined| -> Vec<String> {
            j.table
                .meta
                .rules()
                .iter()
                .map(|r| {
                    r.id.as_ref()
                        .map(|n| n.as_str().to_string())
                        .unwrap_or_default()
                })
                .collect()
        };
        let j = typed_join(false, How::Left, MustMatch::None);
        assert_eq!(ids(&j), (vec!["x:ADULT".into()], vec!["y:CRP".into()]));
        assert_eq!(own(&j), ["ADULT"]);
        let j = typed_join(false, How::Inner, MustMatch::None);
        assert_eq!(
            ids(&j),
            (vec!["x:ADULT".into(), "y:CRP".into()], Vec::<String>::new())
        );
        assert_eq!(own(&j), ["ADULT", "CRP"]);
        // A value of the type of `x` holds its type's rules in the type.
        let j = typed_join(true, How::Inner, MustMatch::None);
        assert_eq!(own(&j), ["CRP"]);
        let j = typed_join(false, How::Right, MustMatch::None);
        assert_eq!(ids(&j), (vec!["y:CRP".into()], vec!["x:ADULT".into()]));
        let j = typed_join(false, How::Full, MustMatch::None);
        assert_eq!(
            ids(&j),
            (Vec::<String>::new(), vec!["x:ADULT".into(), "y:CRP".into()])
        );
        assert!(own(&j).is_empty());
        let j = typed_join(false, How::Semi, MustMatch::None);
        assert_eq!(ids(&j), (vec!["x:ADULT".into()], vec!["y:CRP".into()]));
    }

    /// A semi and an anti join raise no message of rules; every other join
    /// raises the message of its rules.
    #[test]
    fn a_filtering_join_raises_no_message_of_rules() {
        for how in [How::Semi, How::Anti] {
            let j = typed_join(false, how, MustMatch::None);
            assert!(!j.table.rules.is_empty());
            assert!(j.messages(how).rules.is_none());
        }
        let j = typed_join(false, How::Left, MustMatch::None);
        assert_eq!(j.messages(How::Left).rules, Some(&j.table.rules));
    }

    /// A rule of a type over an optional column that its table lacks stays with
    /// the type and is left by a raven, also where the other table has a column
    /// of that name.
    #[test]
    fn a_raven_leaves_the_rules_over_a_column_that_their_table_lacks() {
        let x: TableDef = crate::ir::json::test_support::from_value(
            json!({
                "name": "Patients",
                "version": 1,
                "columns": [
                    {"name": "id", "type": {"kind": "integer", "min": 1}},
                    {"name": "weight", "type": {"kind": "double", "min": 0}},
                    {"name": "height", "type": {"kind": "double", "min": 0}, "required": false}
                ],
                "open": true,
                "rules": [
                    {"id": "LEAN", "invariant": {"<": [{"val": ["weight"]}, {"val": ["height"]}]}},
                    {"id": "LIGHT", "invariant": {"<": [{"val": ["weight"]}, 300]}}
                ]
            }),
            &crate::rules::NoLookup,
        )
        .unwrap();
        let xv = json!({"$length": 2, "id": [1, 2], "weight": [60.0, 70.0]});
        let ids = |rules: &[crate::diagnostic::join_rules::JoinRule]| -> Vec<String> {
            rules
                .iter()
                .map(|r| format!("{}:{}", r.table, r.id.as_deref().unwrap_or("")))
                .collect()
        };
        // `y` adds a column of the name that the rule LEAN reads, so the result
        // is a raven, and the cells of `y` are no evidence for the rule.
        let y = declared(
            "Labs",
            &[
                ("id", json!({"kind": "integer"})),
                ("height", json!({"kind": "double"})),
            ],
            true,
            json!([]),
        );
        let yv = json!({"$length": 2, "id": [1, 2], "height": [1.6, 1.7]});
        let j = join(
            Json::new(&xv),
            &x,
            Json::new(&yv),
            &y,
            &call(&["id"], How::Inner),
        )
        .unwrap();
        assert!(!j.table.keeps_type);
        assert_eq!(ids(&j.table.rules.kept), ["x:LIGHT"]);
        assert_eq!(ids(&j.table.rules.left), ["x:LEAN"]);
        assert_eq!(j.table.meta.rules().len(), 1);
        // The same for a rule of `y`.
        let j = join(
            Json::new(&yv),
            &y,
            Json::new(&xv),
            &x,
            &call(&["id"], How::Inner),
        )
        .unwrap();
        assert_eq!(ids(&j.table.rules.kept), ["y:LIGHT"]);
        assert_eq!(ids(&j.table.rules.left), ["y:LEAN"]);
        // A semi join keeps the type of `x`, which holds both rules.
        let j = join(
            Json::new(&xv),
            &x,
            Json::new(&yv),
            &y,
            &call(&["id"], How::Semi),
        )
        .unwrap();
        assert!(j.table.keeps_type);
        assert_eq!(ids(&j.table.rules.kept), ["x:LEAN", "x:LIGHT"]);
        assert!(j.table.meta.rules().is_empty());
    }

    #[test]
    fn the_rules_of_y_read_its_columns_under_their_names_in_the_result() {
        let (x, xv, _, yv) = typed(false);
        let y = declared(
            "Labs",
            &[
                (
                    "patient",
                    json!({"kind": "option", "inner": {"kind": "integer"}}),
                ),
                ("age", json!({"kind": "double", "min": 0})),
            ],
            true,
            json!([{"invariant": {"<": [{"val": ["patient"]}, {"val": ["age"]}]}}]),
        );
        let yv = json!({"$length": 3, "patient": yv["patient"], "age": [1.0, 2.0, 3.0]});
        let by_y: &[&str] = &["patient"];
        let c = Join {
            by_y: Some(by_y),
            suffix_y: Some("_lab"),
            ..call(&["id"], How::Inner)
        };
        let j = join(Json::new(&xv), &x, Json::new(&yv), &y, &c).unwrap();
        let rule = &j.table.meta.rules()[1];
        assert_eq!(
            serde_json::to_value(&rule.invariant).unwrap(),
            json!({"<": [{"val": ["id"]}, {"val": ["age_lab"]}]})
        );
    }

    /// Both tables have a rule of one ID: the result has each rule under an ID
    /// of its own, where it is a raven, where it keeps the type of `x`, and
    /// after a second join.
    #[test]
    fn a_rule_of_y_whose_id_is_taken_takes_a_number() {
        let pressures = |name: &str, columns: [&str; 2], rules: Value, open: bool| {
            let n = json!({"kind": "double"});
            declared(
                name,
                &[
                    ("id", json!({"kind": "integer", "min": 1})),
                    (columns[0], n.clone()),
                    (columns[1], n),
                ],
                open,
                rules,
            )
        };
        let above = |id: &str, a: &str, b: &str| json!({"id": id, "invariant": {">": [{"val": [a]}, {"val": [b]}]}});
        let of_key = json!({"id": "ID", "invariant": {"<": [{"val": ["id"]}, 100]}});
        let value = |a: &str, b: &str| json!({"$length": 2, "id": [1, 2], a: [120.0, 130.0], b: [80.0, 85.0]});
        let rules = |m: &crate::metadata::TableMetadata| -> Vec<(Option<String>, Value)> {
            m.rules()
                .iter()
                .map(|r| {
                    (
                        r.id.as_ref().map(|n| n.as_str().to_string()),
                        serde_json::to_value(&r.invariant).unwrap()[">"].clone(),
                    )
                })
                .collect()
        };
        let reads = |id: &str, a: &str, b: &str| {
            (Some(id.to_string()), json!([{"val": [a]}, {"val": [b]}]))
        };
        let c = Join {
            suffix_y: Some("_2"),
            ..call(&["id"], How::Inner)
        };
        for open in [false, true] {
            let x = pressures(
                "Visits",
                ["sbp", "dbp"],
                json!([of_key, above("BP", "sbp", "dbp")]),
                open,
            );
            let xv = value("sbp", "dbp");
            let j = join(Json::new(&xv), &x, Json::new(&xv), &x, &c).unwrap();
            assert_eq!(j.table.keeps_type, open);
            let of_y = reads("BP_2", "sbp_2", "dbp_2");
            let own = rules(&j.table.meta);
            assert_eq!(own.last(), Some(&of_y));
            assert_eq!(own.len(), if open { 1 } else { 3 });
            let declared: &[crate::ir::RuleDef] = if open { &x.rules } else { &[] };
            assert!(crate::metadata::distinct_rules(
                declared,
                j.table.meta.rules()
            ));
            // The rule of the key is one rule of both tables.
            let r = &j.table.rules;
            assert_eq!((r.kept.len(), r.equal.len(), r.left.len()), (3, 1, 0));
            assert_eq!(r.kept[2].id_to.as_deref(), Some("BP_2"));
            assert_eq!(r.equal[0].rule.id.as_deref(), Some("ID"));
            assert_eq!(r.equal[0].of.position, 0);
            assert!(!r.equal[0].other_description);
        }
        // No column of `y` is renamed, and `y` holds the first number itself.
        let x = pressures(
            "Visits",
            ["sbp", "dbp"],
            json!([above("BP", "sbp", "dbp")]),
            false,
        );
        let y = pressures(
            "Sizes",
            ["h", "w"],
            json!([above("BP", "h", "w"), above("BP_2", "h", "id")]),
            false,
        );
        let (xv, yv) = (value("sbp", "dbp"), value("h", "w"));
        let j = join(
            Json::new(&xv),
            &x,
            Json::new(&yv),
            &y,
            &call(&["id"], How::Inner),
        )
        .unwrap();
        assert_eq!(
            rules(&j.table.meta),
            [
                reads("BP", "sbp", "dbp"),
                reads("BP_3", "h", "w"),
                reads("BP_2", "h", "id")
            ]
        );
        // The rule of `x` that a right join leaves takes no ID.
        let j = join(
            Json::new(&xv),
            &x,
            Json::new(&yv),
            &y,
            &call(&["id"], How::Right),
        )
        .unwrap();
        assert_eq!(
            rules(&j.table.meta),
            [reads("BP", "h", "w"), reads("BP_2", "h", "id")]
        );
    }

    #[test]
    fn a_left_join_of_unique_keys_shares_the_rows_of_x() {
        let (x, xv, y, yv) = visits();
        let j = join(
            Json::new(&xv),
            &x,
            Json::new(&yv),
            &y,
            &call(&["id"], How::Left),
        )
        .unwrap();
        assert_eq!(j.rows, 5);
        assert_eq!(j.x_rows, None);
        assert_eq!(j.y_rows, Some(vec![1, 1, 3, 0, NONE]));
        let names: Vec<(&str, Source)> = j
            .columns
            .iter()
            .map(|c| (c.name.as_str(), c.source))
            .collect();
        assert_eq!(
            names,
            [
                ("id", Source::Key { x: 0, y: 0 }),
                ("sbp", Source::X(1)),
                ("age", Source::Y(1))
            ]
        );
    }

    #[test]
    fn each_kind_gives_its_rows_in_the_order_of_x_then_y() {
        let (x, xv, y, yv) = visits();
        let rows = |how| {
            let j = join(Json::new(&xv), &x, Json::new(&yv), &y, &call(&["id"], how)).unwrap();
            let xr = j.x_rows.unwrap_or_else(|| (0..j.rows as u32).collect());
            (xr, j.y_rows)
        };
        // Patient 4 matches no visit; the visit of a missing patient matches
        // none.
        assert_eq!(rows(How::Inner), (vec![0, 1, 2, 3], Some(vec![1, 1, 3, 0])));
        assert_eq!(
            rows(How::Right),
            (vec![0, 1, 2, 3, NONE], Some(vec![1, 1, 3, 0, 2]))
        );
        assert_eq!(
            rows(How::Full),
            (vec![0, 1, 2, 3, 4, NONE], Some(vec![1, 1, 3, 0, NONE, 2]))
        );
        assert_eq!(rows(How::Semi), (vec![0, 1, 2, 3], None));
        assert_eq!(rows(How::Anti), (vec![4], None));
        // `y` as the table of visits: each patient's visits in their order.
        let j = join(
            Json::new(&yv),
            &y,
            Json::new(&xv),
            &x,
            &many(&["id"], How::Left),
        )
        .unwrap();
        assert_eq!(j.x_rows, Some(vec![0, 1, 1, 2, 3]));
        assert_eq!(j.y_rows, Some(vec![3, 0, 1, NONE, 2]));
    }

    #[test]
    fn the_columns_to_gather_fill_where_a_row_has_no_partner() {
        use crate::table::gather::gather;
        use crate::table::gather::tests::{Col, Plain};
        let (x, xv, y, yv) = visits();
        // The host's columns of the two tables: a missing patient is -99.
        let xc = [
            Col::Integers(vec![1, 1, 2, 3, -99]),
            Col::Doubles(vec![120.0, 135.0, 118.0, 141.0, 125.0]),
        ];
        let yc = [
            Col::Integers(vec![3, 1, 4, 2]),
            Col::Integers(vec![70, 50, 40, 60]),
        ];
        let (xs, ys): (Vec<&Col>, Vec<&Col>) = (xc.iter().collect(), yc.iter().collect());
        let host = Plain::default();
        let missing = FillValue::missing(&host);
        let na = i32::MIN;
        // The cells of each gathered column, the doubles by their bits, and
        // the kind of its fill: 0 none, 1 a value, 2 a column.
        let gathered = |how| {
            let j = join(Json::new(&xv), &x, Json::new(&yv), &y, &call(&["id"], how)).unwrap();
            let columns = j.columns_to_gather::<Plain<'_>>(&xs, &ys, missing);
            let fills: Vec<u8> = columns
                .iter()
                .map(|c| match c.fill {
                    None => 0,
                    Some(Fill::Value(_)) => 1,
                    Some(Fill::Column { .. }) => 2,
                    Some(Fill::NewLevel { .. }) => 3,
                })
                .collect();
            let cells: Vec<Vec<i64>> = gather(&columns, &mut Plain::default(), 4)
                .unwrap()
                .into_iter()
                .map(|c| match c {
                    Col::Integers(v) => v.into_iter().map(i64::from).collect(),
                    Col::Doubles(v) => v.into_iter().map(|d| d.to_bits() as i64).collect(),
                    other => panic!("{other:?}"),
                })
                .collect();
            (fills, cells)
        };
        let bits = |v: &[f64]| -> Vec<i64> { v.iter().map(|d| d.to_bits() as i64).collect() };
        let na_double = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
        // A left join shares the columns of `x`; the visit of a missing
        // patient takes the missing age.
        assert_eq!(
            gathered(How::Left),
            (vec![1], vec![vec![50, 50, 60, 70, i64::from(na)]])
        );
        // An inner join gathers every column, without a fill.
        assert_eq!(
            gathered(How::Inner),
            (
                vec![0, 0, 0],
                vec![
                    vec![1, 1, 2, 3],
                    bits(&[120.0, 135.0, 118.0, 141.0]),
                    vec![50, 50, 60, 70],
                ]
            )
        );
        // A right join: patient 4, whom no visit names, takes the key of `y`.
        assert_eq!(
            gathered(How::Right),
            (
                vec![2, 1, 0],
                vec![
                    vec![1, 1, 2, 3, 4],
                    bits(&[120.0, 135.0, 118.0, 141.0, na_double]),
                    vec![50, 50, 60, 70, 40],
                ]
            )
        );
        // A full join: both, and the age of the visit that matches none.
        assert_eq!(
            gathered(How::Full),
            (
                vec![2, 1, 1],
                vec![
                    vec![1, 1, 2, 3, -99, 4],
                    bits(&[120.0, 135.0, 118.0, 141.0, 125.0, na_double]),
                    vec![50, 50, 60, 70, i64::from(na), 40],
                ]
            )
        );
    }

    #[test]
    fn a_semi_join_of_every_row_and_an_anti_join_of_none_keep_x_whole() {
        let x = def("A", &[("id", integers())]);
        let xv = json!({"$length": 3, "id": [2, 1, 2]});
        let yv = json!({"$length": 2, "id": [1, 2]});
        let semi = join(
            Json::new(&xv),
            &x,
            Json::new(&yv),
            &x,
            &call(&["id"], How::Semi),
        )
        .unwrap();
        assert_eq!((semi.rows, semi.x_rows, semi.y_rows), (3, None, None));
        let none = json!({"$length": 1, "id": [9]});
        let anti = join(
            Json::new(&xv),
            &x,
            Json::new(&none),
            &x,
            &call(&["id"], How::Anti),
        )
        .unwrap();
        assert_eq!((anti.rows, anti.x_rows), (3, None));
        assert_eq!(anti.columns.len(), 1);
        assert_eq!(anti.columns[0].source, Source::X(0));
    }

    #[test]
    fn relationship_and_must_match_refuse_by_the_counts() {
        let (x, xv, y, yv) = visits();
        let check = |relationship, must_match, how| {
            let c = Join {
                relationship,
                must_match,
                ..call(&["id"], how)
            };
            join(Json::new(&xv), &x, Json::new(&yv), &y, &c).err()
        };
        assert_eq!(
            check(Relationship::ManyToOne, MustMatch::None, How::Left),
            None
        );
        match check(Relationship::OneToOne, MustMatch::None, How::Left) {
            Some(JoinRefusal::Relationship {
                side, keys, first, ..
            }) => {
                assert_eq!((side, keys), (Side::Y, 1));
                assert_eq!((first.row, first.matches, first.count), (1, vec![0, 1], 2));
            }
            other => panic!("{other:?}"),
        }
        match check(Relationship::ManyToMany, MustMatch::X, How::Left) {
            Some(JoinRefusal::MustMatch {
                side, count, first, ..
            }) => {
                assert_eq!((side, count), (Side::X, 1));
                assert_eq!(first[0].row, 4);
            }
            other => panic!("{other:?}"),
        }
        match check(Relationship::ManyToMany, MustMatch::Y, How::Inner) {
            Some(JoinRefusal::MustMatch { side, first, .. }) => {
                assert_eq!((side, first[0].row), (Side::Y, 2));
            }
            other => panic!("{other:?}"),
        }
        // A key of `x` that matches several rows of `y`.
        let c = Join {
            relationship: Relationship::ManyToOne,
            ..call(&["id"], How::Left)
        };
        match join(Json::new(&yv), &y, Json::new(&xv), &x, &c) {
            Err(JoinRefusal::Relationship {
                side, keys, first, ..
            }) => {
                assert_eq!((side, keys), (Side::X, 1));
                assert_eq!((first.row, first.matches), (1, vec![0, 1]));
            }
            other => panic!("{other:?}"),
        }
    }

    #[test]
    fn names_that_both_tables_hold_take_the_suffix_or_are_refused() {
        let x = def(
            "A",
            &[("id", integers()), ("v", integers()), ("v_y", integers())],
        );
        let y = def("B", &[("id", integers()), ("v", integers())]);
        let xv = json!({"$length": 1, "id": [1], "v": [1], "v_y": [2]});
        let yv = json!({"$length": 1, "id": [1], "v": [3]});
        let run = |suffix_y| {
            let c = Join {
                suffix_y,
                ..call(&["id"], How::Left)
            };
            join(Json::new(&xv), &x, Json::new(&yv), &y, &c)
        };
        assert!(matches!(run(None), Err(JoinRefusal::Names { names, .. }) if names == ["v"]));
        assert!(
            matches!(run(Some("_y")), Err(JoinRefusal::SuffixNames { names, .. }) if names == ["v_y"])
        );
        let j = run(Some(".b")).unwrap();
        let names: Vec<&str> = j.columns.iter().map(|c| c.name.as_str()).collect();
        assert_eq!(names, ["id", "v", "v_y", "v.b"]);
    }

    #[test]
    fn the_arguments_and_the_kinds_of_keys_are_checked_first() {
        let (x, xv, y, yv) = visits();
        let run = |c: &Join<'_>| join(Json::new(&xv), &x, Json::new(&yv), &y, c).err();
        let semi = Join {
            relationship: Relationship::OneToOne,
            ..call(&["id"], How::Semi)
        };
        assert!(
            matches!(run(&semi), Some(JoinRefusal::Filtering { argument, .. }) if argument == "relationship")
        );
        assert!(matches!(
            run(&call(&[], How::Left)),
            Some(JoinRefusal::ByEmpty)
        ));
        let count = Join {
            by_y: Some(&["id", "age"]),
            ..call(&["id"], How::Left)
        };
        assert!(matches!(
            run(&count),
            Some(JoinRefusal::ByCount { by: 1, by_y: 2 })
        ));
        assert!(matches!(
            run(&call(&["idd"], How::Left)),
            Some(JoinRefusal::KeyUnknown { table: Side::X, nearest: Some(n), .. }) if n == "id"
        ));
        let kinds = Join {
            by_y: Some(&["id"]),
            ..call(&["sbp"], How::Full)
        };
        assert!(matches!(run(&kinds), Some(JoinRefusal::OuterKinds { .. })));
        let a = def("A", &[("k", json!({"kind": "character"}))]);
        let av = json!({"$length": 1, "k": ["1"]});
        let c = Join {
            by_y: Some(&["id"]),
            ..call(&["k"], How::Left)
        };
        assert!(matches!(
            join(Json::new(&av), &a, Json::new(&yv), &y, &c),
            Err(JoinRefusal::KeyKinds { .. })
        ));
    }

    /// Visits and labs by patient, each at a time in days, and an as-of call
    /// by `id` of `t` and `lt`.
    fn labs() -> (TableDef, Value, TableDef, Value) {
        let x = def("Visits", &[("id", integers()), ("t", integers())]);
        let y = def(
            "Labs",
            &[("id", integers()), ("lt", integers()), ("v", integers())],
        );
        let xv = json!({"$length": 5, "id": [1, 1, 2, 3, 1], "t": [10, 20, 5, 7, null]});
        let yv = json!({"$length": 5, "id": [1, 1, 1, 2, 1], "lt": [5, 15, 20, 6, null], "v": [1, 2, 3, 4, 5]});
        (x, xv, y, yv)
    }

    fn asof<'c>(direction: SearchDirection, exact: bool) -> Ordered<'c> {
        Ordered::AsOf(AsOf {
            asof: "t",
            asof_y: Some("lt"),
            search_direction: direction,
            allow_exact_matches: exact,
            max_distance: None,
        })
    }

    #[test]
    fn an_asof_join_matches_the_nearest_row_of_y_of_the_keys_in_its_direction() {
        let (x, xv, y, yv) = labs();
        let run = |ordered| {
            let c = Join {
                ordered: Some(ordered),
                ..call(&["id"], How::Left)
            };
            join(Json::new(&xv), &x, Json::new(&yv), &y, &c).map(|j| j.y_rows)
        };
        assert_eq!(
            run(asof(SearchDirection::Backward, true)).unwrap(),
            Some(vec![0, 2, NONE, NONE, NONE])
        );
        assert_eq!(
            run(asof(SearchDirection::Backward, false)).unwrap(),
            Some(vec![0, 1, NONE, NONE, NONE])
        );
        assert_eq!(
            run(asof(SearchDirection::Forward, true)).unwrap(),
            Some(vec![1, 2, 3, NONE, NONE])
        );
        let d = MaxDistance::Number(4.0);
        let near = Ordered::AsOf(AsOf {
            max_distance: Some(&d),
            ..match asof(SearchDirection::Backward, true) {
                Ordered::AsOf(a) => a,
                _ => unreachable!(),
            }
        });
        assert_eq!(run(near).unwrap(), Some(vec![NONE, 2, NONE, NONE, NONE]));
        // `y`'s ordered column is a column of the result.
        let c = Join {
            ordered: Some(asof(SearchDirection::Backward, true)),
            ..call(&["id"], How::Inner)
        };
        let j = join(Json::new(&xv), &x, Json::new(&yv), &y, &c).unwrap();
        let names: Vec<&str> = j.columns.iter().map(|c| c.name.as_str()).collect();
        assert_eq!(names, ["id", "t", "lt", "v"]);
        assert_eq!((j.x_rows, j.y_rows), (Some(vec![0, 1]), Some(vec![0, 2])));
    }

    #[test]
    fn an_asof_join_takes_its_keys_and_refuses_columns_that_do_not_order() {
        let (x, xv, y, yv) = labs();
        let run = |c: &Join<'_>| join(Json::new(&xv), &x, Json::new(&yv), &y, c);
        // Without `by`, the keys are the shared names other than the ordered
        // columns; with `by = character()`, the match is by the ordered columns
        // alone, and `id` of `y` takes `suffix_y`.
        let c = Join {
            by: None,
            ordered: Some(asof(SearchDirection::Backward, true)),
            ..call(&[], How::Left)
        };
        let j = run(&c).unwrap();
        assert_eq!(j.default_keys.map(|d| d.keys), Some(vec!["id".to_string()]));
        let c = Join {
            ordered: Some(asof(SearchDirection::Backward, true)),
            ..call(&[], How::Left)
        };
        assert!(matches!(run(&c), Err(JoinRefusal::Names { .. })));
        let c = Join {
            ordered: Some(asof(SearchDirection::Backward, true)),
            relationship: Relationship::ManyToMany,
            suffix_y: Some("_lab"),
            ..call(&[], How::Left)
        };
        assert_eq!(run(&c).unwrap().y_rows, Some(vec![3, 2, 0, 3, NONE]));
        let t = Ordered::AsOf(AsOf {
            asof: "id",
            asof_y: Some("v"),
            search_direction: SearchDirection::Backward,
            allow_exact_matches: true,
            max_distance: None,
        });
        let c = Join {
            ordered: Some(t),
            suffix_y: Some("_lab"),
            ..call(&[], How::Left)
        };
        assert!(run(&c).is_ok());
        let a = def("A", &[("k", json!({"kind": "character"}))]);
        let av = json!({"$length": 1, "k": ["1"]});
        let c = Join {
            ordered: Some(Ordered::AsOf(AsOf {
                asof: "k",
                asof_y: Some("lt"),
                search_direction: SearchDirection::Backward,
                allow_exact_matches: true,
                max_distance: None,
            })),
            ..call(&[], How::Left)
        };
        assert!(matches!(
            join(Json::new(&av), &a, Json::new(&yv), &y, &c),
            Err(JoinRefusal::OrderedType { table: Side::X, .. })
        ));
        // Ties at the matched value match every tied row, under
        // `relationship`.
        let tied = json!({"$length": 3, "id": [1, 1, 1], "lt": [5, 9, 9], "v": [1, 2, 3]});
        let c = Join {
            ordered: Some(asof(SearchDirection::Backward, true)),
            ..call(&["id"], How::Left)
        };
        assert!(matches!(
            join(Json::new(&xv), &x, Json::new(&tied), &y, &c),
            Err(JoinRefusal::Relationship { .. })
        ));
    }

    #[test]
    fn an_overlap_join_matches_points_and_intervals_of_the_keys() {
        let x = def("Doses", &[("id", integers()), ("at", integers())]);
        let y = def(
            "Stays",
            &[
                ("id", integers()),
                ("start", integers()),
                ("end", integers()),
            ],
        );
        let xv = json!({"$length": 4, "id": [1, 1, 2, 2], "at": [3, 9, 4, null]});
        let yv = json!({"$length": 4, "id": [1, 1, 2, 2], "start": [1, 3, null, 2], "end": [3, 5, 8, 6]});
        let ends = ["start", "end"];
        let overlap = |bounds| {
            Ordered::Overlap(Overlap {
                point: Some("at"),
                point_y: None,
                endpoints: None,
                endpoints_y: Some(&ends),
                bounds,
            })
        };
        let c = Join {
            ordered: Some(overlap(Some(Bounds::Closed))),
            ..many(&["id"], How::Left)
        };
        let j = join(Json::new(&xv), &x, Json::new(&yv), &y, &c).unwrap();
        assert_eq!(j.x_rows, Some(vec![0, 0, 1, 2, 3]));
        assert_eq!(j.y_rows, Some(vec![0, 1, NONE, 3, NONE]));
        let missing = j.endpoints_missing.unwrap();
        assert_eq!((missing.count, &missing.rows), (1, &vec![2]));
        // The dry run counts the point of `x` and the interval of `y` that
        // miss a value.
        let o = dry_run(
            Json::new(&xv),
            &x,
            "probe::Doses",
            Json::new(&yv),
            &y,
            &c,
            &crate::problem::Neutral,
        )
        .unwrap()
        .ordered
        .unwrap();
        assert_eq!(o.condition, "at in [start, end]");
        assert_eq!((o.x_missing, o.y_missing), (1, 1));
        let d = missing.record(&crate::problem::Neutral);
        assert_eq!(d.code, "join_endpoints_missing");
        assert_eq!(
            d.headline,
            "1 row of `y` holds a missing `start` or `end`, and matches no row."
        );
        let c = Join {
            ordered: Some(overlap(Some(Bounds::ClosedOpen))),
            ..many(&["id"], How::Inner)
        };
        let j = join(Json::new(&xv), &x, Json::new(&yv), &y, &c).unwrap();
        assert_eq!(j.y_rows, Some(vec![1, 3]));
        let c = Join {
            ordered: Some(overlap(None)),
            ..many(&["id"], How::Inner)
        };
        assert!(matches!(
            join(Json::new(&xv), &x, Json::new(&yv), &y, &c),
            Err(JoinRefusal::BoundsMissing)
        ));
        let inverted = json!({"$length": 2, "id": [1, 1], "start": [1, 7], "end": [3, 5]});
        let c = Join {
            ordered: Some(overlap(Some(Bounds::Closed))),
            ..many(&["id"], How::Inner)
        };
        match join(Json::new(&xv), &x, Json::new(&inverted), &y, &c) {
            Err(JoinRefusal::EndpointsInverted {
                table,
                count,
                first,
                ..
            }) => {
                assert_eq!((table, count, first.len()), (Side::Y, 1, 1));
                assert_eq!(first[0].0, 1);
            }
            other => panic!("{other:?}"),
        }
        // The interval in `x`, the point in `y`.
        let c = Join {
            ordered: Some(Ordered::Overlap(Overlap {
                point: None,
                point_y: Some("at"),
                endpoints: Some(&ends),
                endpoints_y: None,
                bounds: Some(Bounds::Closed),
            })),
            ..many(&["id"], How::Left)
        };
        let j = join(Json::new(&yv), &y, Json::new(&xv), &x, &c).unwrap();
        assert_eq!(j.x_rows, None);
        assert_eq!(j.y_rows, Some(vec![0, 0, NONE, 2]));
    }

    #[test]
    fn the_plan_of_an_ordered_join_names_its_function_and_its_match() {
        let (x, xv, y, yv) = labs();
        let (qx, qy) = (
            crate::name::QualifiedName::parse("t::Visits").unwrap(),
            crate::name::QualifiedName::parse("t::Labs").unwrap(),
        );
        let info = PlanCall {
            x: &qx,
            y: &qy,
            host: "r",
            lookup: &NoTypes,
        };
        let plan = |o| {
            let c = Join {
                ordered: Some(o),
                ..call(&["id"], How::Left)
            };
            explain(Json::new(&xv), &x, Json::new(&yv), &y, &c, &info).unwrap()
        };
        let p = plan(asof(SearchDirection::Backward, true));
        assert_eq!(p.nodes[0].kind, "R8::join_asof");
        assert_eq!(p.nodes[0].label, "left as-of join by id");
        let matched = p.nodes.iter().find(|n| n.kind.ends_with("match")).unwrap();
        assert_eq!(matched.label, "left, t >= lt");
        assert_eq!(matched.meta.index.as_deref(), Some("search"));
        let q = plan(asof(SearchDirection::Forward, true));
        assert_ne!(p.nodes[0].meta.plan_hash, q.nodes[0].meta.plan_hash);
    }

    #[test]
    fn the_dry_run_of_an_ordered_join_states_its_match_and_its_missing_rows() {
        let t = labs();
        let c = Join {
            ordered: Some(asof(SearchDirection::Backward, false)),
            ..call(&["id"], How::Left)
        };
        let o = dry(&t, &c).unwrap().ordered.unwrap();
        assert_eq!(
            (o.x.as_slice(), o.y.as_slice()),
            (&["t".to_string()][..], &["lt".to_string()][..])
        );
        assert_eq!(
            (o.condition.as_str(), o.max_distance.as_deref()),
            ("t > lt", None)
        );
        // The last row of each table holds a missing ordered value.
        assert_eq!((o.x_missing, o.y_missing), (1, 1));
        // The greatest distance as the call gives it.
        let d = MaxDistance::Number(5.0);
        let c = Join {
            ordered: Some(Ordered::AsOf(AsOf {
                max_distance: Some(&d),
                ..match asof(SearchDirection::Backward, false) {
                    Ordered::AsOf(a) => a,
                    _ => unreachable!(),
                }
            })),
            ..call(&["id"], How::Left)
        };
        let o = dry(&t, &c).unwrap().ordered.unwrap();
        assert_eq!(o.max_distance.as_deref(), Some("5"));
        // A join by equal keys alone states no ordered match.
        assert_eq!(dry(&t, &many(&["id"], How::Left)).unwrap().ordered, None);
    }

    #[test]
    fn threads_give_the_rows_of_one_thread() {
        let n = 1 << 16;
        let x = def("A", &[("id", integers())]);
        let y = def("B", &[("id", integers()), ("w", integers())]);
        let ids: Vec<Value> = (0..n).map(|i| json!((i * 7919) % 5000)).collect();
        let xv = json!({"$length": n, "id": ids});
        let yids: Vec<Value> = (0..3000).map(|i| json!(i % 2500)).collect();
        let w: Vec<Value> = (0..3000).map(|i| json!(i)).collect();
        let yv = json!({"$length": 3000, "id": yids, "w": w});
        for how in How::ALL {
            let one = join(Json::new(&xv), &x, Json::new(&yv), &y, &many(&["id"], how)).unwrap();
            let four = Join {
                threads: 4,
                ..many(&["id"], how)
            };
            assert_eq!(
                one,
                join(Json::new(&xv), &x, Json::new(&yv), &y, &four).unwrap(),
                "{how:?}"
            );
        }
    }

    /// The dry run of `c` over the tables of `t`.
    fn dry(
        (x, xv, y, yv): &(TableDef, Value, TableDef, Value),
        c: &Join<'_>,
    ) -> Result<JoinChanges, JoinRefusal> {
        dry_run(
            Json::new(xv),
            x,
            "probe::X",
            Json::new(yv),
            y,
            c,
            &crate::problem::Neutral,
        )
    }

    /// The columns of a dry run as lines: table, name, change, name after,
    /// and the two types.
    fn changed(d: &JoinChanges) -> Vec<String> {
        d.columns
            .iter()
            .map(|c| {
                format!(
                    "{} {} {} {} | {} -> {}",
                    c.table.name(),
                    c.column,
                    c.change.name(),
                    c.to.as_deref().unwrap_or("-"),
                    c.ty.as_deref().unwrap_or("-"),
                    c.ty_to.as_deref().unwrap_or("-")
                )
            })
            .collect()
    }

    #[test]
    fn a_dry_run_describes_the_result_without_its_rows() {
        let t = visits();
        let d = dry(&t, &call(&["id"], How::Left)).unwrap();
        assert_eq!((d.rows, d.rows_after, d.rows_y), (5, 5, 4));
        assert_eq!(
            changed(&d),
            [
                "x id kept id | integer or missing -> integer or missing",
                "x sbp kept sbp | double or missing -> double or missing",
                "y id merged id | integer or missing -> integer or missing",
                "y age kept age | integer or missing -> integer or missing",
            ]
        );
        assert_eq!(
            d.keys,
            [JoinKey {
                x: "id".into(),
                y: "id".into(),
                type_x: "integer or missing".into(),
                type_y: "integer or missing".into(),
            }]
        );
        assert!(!d.by_default);
        // The visit of a missing patient matches none, patient 4 has no
        // visit, and patient 1 has two.
        assert_eq!(
            (d.x_unmatched, d.x_several, d.y_unmatched, d.y_several),
            (1, 0, 1, 1)
        );
        assert_eq!(d.relationship_found, Relationship::ManyToOne);
        assert!(!d.keeps_type);
        // Without `by`, the dry run takes the shared names, as the join does.
        let d = dry(
            &t,
            &Join {
                by: None,
                ..call(&[], How::Left)
            },
        )
        .unwrap();
        assert!(d.by_default);
        assert_eq!(d.keys[0].x, "id");
    }

    #[test]
    fn a_dry_run_gives_the_rows_of_every_kind_and_refuses_as_the_join_refuses() {
        let t = visits();
        let (x, xv, y, yv) = &t;
        for how in How::ALL {
            let c = many(&["id"], how);
            let j = join(Json::new(xv), x, Json::new(yv), y, &c).unwrap();
            let d = dry(&t, &c).unwrap();
            assert_eq!(d.rows_after, j.rows as u64, "{how:?}");
            let dropped = d.columns.iter().filter(|c| c.change == Change::Dropped);
            assert_eq!(dropped.count(), if how.filters() { 2 } else { 0 });
        }
        // The checks of the matches refuse with the join's codes.
        use crate::diagnostic::Refusal;
        for c in [
            Join {
                relationship: Relationship::OneToOne,
                ..call(&["id"], How::Left)
            },
            Join {
                must_match: MustMatch::X,
                ..call(&["id"], How::Left)
            },
            Join {
                must_match: MustMatch::Y,
                ..call(&["id"], How::Left)
            },
            call(&["age"], How::Left),
        ] {
            let joined = join(Json::new(xv), x, Json::new(yv), y, &c).unwrap_err();
            let dried = dry(&t, &c).unwrap_err();
            assert_eq!(dried.code(), joined.code());
        }
    }

    #[test]
    fn a_dry_run_lists_the_types_the_join_changes_and_the_rules_it_keeps() {
        let t = typed(true);
        let by_y: &[&str] = &["patient"];
        let c = Join {
            by_y: Some(by_y),
            ..call(&["id"], How::Full)
        };
        let d = dry(&t, &c).unwrap();
        assert_eq!(
            changed(&d),
            [
                "x id retyped id | integer [1, Inf) -> integer or missing",
                "x age retyped age | integer [0, Inf) -> integer [0, Inf) or missing",
                "y patient merged id | integer or missing -> integer or missing",
                "y crp retyped crp | double [0, Inf] -> double [0, Inf] or missing",
            ]
        );
        // Patient 2 has no lab, and the lab of patient 9 no patient.
        assert_eq!((d.x_unmatched, d.y_unmatched, d.rows_after), (1, 1, 4));
        assert_eq!(d.relationship_found, Relationship::OneToOne);
        // A full join leaves the rules of both tables.
        assert!(d.rules.kept.is_empty());
        assert_eq!(d.rules.left.len(), 2);
        // A suffix renames a column of `y` whose name `x` holds.
        let renamed = Join {
            by_y: Some(by_y),
            suffix_y: Some("_lab"),
            ..call(&["id"], How::Inner)
        };
        let (x, xv, y, mut yv) = typed(true);
        yv["age"] = json!([1, 2, 3]);
        let mut y = y;
        y.columns.push(
            crate::ir::json::test_support::from_value(
                json!({"name": "age", "type": {"kind": "integer"}}),
                &crate::rules::NoLookup,
            )
            .unwrap(),
        );
        let d = dry(&(x, xv, y, yv), &renamed).unwrap();
        let age = d
            .columns
            .iter()
            .find(|c| c.table == Side::Y && c.column == "age");
        assert_eq!(age.unwrap().change, Change::Renamed);
        assert_eq!(age.unwrap().to.as_deref(), Some("age_lab"));
    }

    /// A lookup that holds no type: the plan hashes of the tests hash the
    /// names of the tables' types.
    struct NoTypes;

    impl crate::rules::TypeLookup for NoTypes {
        fn find(&self, _: &crate::name::QualifiedName) -> Option<&crate::ir::TypeDef> {
            None
        }
    }

    /// The plan that [`explain()`] gives of `c` over the tables of
    /// [`visits`], and the traced run of the same call.
    fn plans(c: &Join<'_>) -> (Result<crate::plan::Plan, JoinRefusal>, Traced) {
        let (x, xv, y, yv) = visits();
        let (qx, qy) = (
            crate::name::QualifiedName::parse("t::Visits").unwrap(),
            crate::name::QualifiedName::parse("t::Patients").unwrap(),
        );
        let info = PlanCall {
            x: &qx,
            y: &qy,
            host: "r",
            lookup: &NoTypes,
        };
        let explained = explain(Json::new(&xv), &x, Json::new(&yv), &y, c, &info);
        let traced = traced(Json::new(&xv), &x, Json::new(&yv), &y, c, &info);
        (explained, traced)
    }

    /// The stages of a plan, without `r8.`, each with its status.
    fn stages_of(p: &crate::plan::Plan) -> Vec<(String, crate::plan::Status)> {
        p.nodes[1..]
            .iter()
            .map(|n| (n.kind.trim_start_matches("r8.").to_string(), n.status))
            .collect()
    }

    #[test]
    fn the_plan_of_a_join_is_the_plan_of_its_traced_run() {
        use crate::plan::Status::{Completed, Pending};
        let c = call(&["id"], How::Left);
        let (explained, traced) = plans(&c);
        let explained = explained.unwrap();
        let (joined, mut plan) = traced.result.unwrap();
        // The same plan, before the times of the run.
        assert_eq!(explained, plan);
        let root = &plan.nodes[0];
        assert_eq!(root.kind, "R8::join");
        assert_eq!(root.label, "left join by id");
        let m = &root.meta;
        assert_eq!(
            (m.rows, m.rows_y, m.rows_after),
            (Some(5), Some(4), Some(5))
        );
        assert_eq!(m.rows_after, Some(joined.rows as u64));
        assert_eq!(m.index.as_deref(), Some("direct"));
        assert_eq!(
            stages_of(&plan)
                .iter()
                .map(|(k, _)| k.as_str())
                .collect::<Vec<_>>(),
            [
                "check", "encode", "match", "verify", "pair", "gather", "assemble"
            ]
        );
        assert_eq!(plan.nodes[4].label, "many_to_one");
        // Each stage reads the one before.
        for (i, node) in plan.nodes.iter().enumerate().skip(2) {
            assert_eq!(node.meta.inputs, [format!("s{i}")]);
        }
        // The run stamps the stages of the core, each from the end of the one
        // before; `gather` and `assemble` are the host's.
        let end = crate::plan::trace::stamp_core(&mut plan, &traced.stamps, 0.25);
        let status: Vec<_> = stages_of(&plan).into_iter().map(|(_, s)| s).collect();
        assert_eq!(
            status,
            [
                Completed, Completed, Completed, Completed, Completed, Pending, Pending
            ]
        );
        assert_eq!(plan.nodes[1].t_start, Some(0.0));
        assert!(plan.nodes[1].t_end.unwrap() >= 0.25);
        for i in 2..=5 {
            assert_eq!(plan.nodes[i].t_start, plan.nodes[i - 1].t_end);
            assert!(plan.nodes[i].t_end >= plan.nodes[i].t_start);
        }
        assert_eq!(plan.nodes[5].t_end, Some(end));
        // The traced run gives the join's result.
        let (x, xv, y, yv) = visits();
        assert_eq!(
            joined,
            join(Json::new(&xv), &x, Json::new(&yv), &y, &c).unwrap()
        );
    }

    #[test]
    fn a_join_plan_verifies_where_the_call_checks_a_match_and_hashes_the_keys_it_takes() {
        // The stages follow from the call alone.
        let of_call = |c: &Join<'_>| plan::failed_plan(c, "r", &Stamps::now(), "", "");
        let verify = |c: &Join<'_>| crate::plan::trace::stage_of(&of_call(c), "verify");
        assert_eq!(verify(&many(&["id"], How::Left)), None);
        assert_eq!(verify(&call(&["id"], How::Semi)), None);
        let must = Join {
            must_match: MustMatch::Y,
            ..many(&["id"], How::Inner)
        };
        assert_eq!(verify(&must), Some(4));
        assert_eq!(of_call(&must).nodes[4].label, "must_match y");
        let both = Join {
            must_match: MustMatch::Both,
            ..call(&["id"], How::Full)
        };
        assert_eq!(
            of_call(&both).nodes[4].label,
            "many_to_one, must_match both"
        );
        // Without `verify`, `match` ends where the checks would.
        let (_, traced) = plans(&many(&["id"], How::Left));
        let (_, mut plan) = traced.result.unwrap();
        crate::plan::trace::stamp_core(&mut plan, &traced.stamps, 0.0);
        assert_eq!(plan.nodes[4].t_start, plan.nodes[3].t_end);
        // The hash covers the keys that the call takes, from `by` or by default,
        // and each argument.
        let hash = |c: &Join<'_>| plans(c).0.unwrap().nodes[0].meta.plan_hash.clone();
        let by_default = Join {
            by: None,
            ..call(&["id"], How::Left)
        };
        assert_eq!(hash(&by_default), hash(&call(&["id"], How::Left)));
        assert_ne!(
            hash(&call(&["id"], How::Inner)),
            hash(&call(&["id"], How::Left))
        );
        assert!(hash(&by_default).is_some());
    }

    #[test]
    fn a_refused_run_fails_the_stage_where_the_refusal_arises() {
        use crate::plan::Status::{Completed, Failed, Pending};
        // Patient 1 has two visits: a check of one row of `y` for each row of
        // `x` holds, and one of each row of `x` once refuses.
        let once = Join {
            relationship: Relationship::OneToOne,
            ..call(&["id"], How::Left)
        };
        let (explained, traced) = plans(&once);
        assert!(matches!(explained, Err(JoinRefusal::Relationship { .. })));
        assert!(traced.result.is_err());
        let mut plan =
            plan::failed_plan(&once, "r", &traced.stamps, "join_relationship", "refused");
        crate::plan::trace::stamp_core(&mut plan, &traced.stamps, 0.0);
        let status: Vec<_> = stages_of(&plan).into_iter().map(|(_, s)| s).collect();
        assert_eq!(
            status,
            [
                Completed, Completed, Completed, Failed, Pending, Pending, Pending
            ]
        );
        assert_eq!(plan.nodes[0].status, Failed);
        assert_eq!(plan.nodes[0].label, "left join by id");
        assert_eq!(plan.nodes[4].meta.message.as_deref(), Some("refused"));
        assert_eq!(
            plan.nodes[4].meta.code.as_deref(),
            Some("join_relationship")
        );
        assert!(plan.nodes[4].t_end >= plan.nodes[4].t_start);
        assert_eq!(plan.nodes[0].meta.rows, None);
        // A refusal of the arguments fails `check`.
        let semi = Join {
            relationship: Relationship::OneToOne,
            by: None,
            ..call(&["id"], How::Semi)
        };
        let (_, traced) = plans(&semi);
        let plan = plan::failed_plan(&semi, "r", &traced.stamps, "join_filtering", "refused");
        assert_eq!(plan.nodes[0].label, "semi join");
        assert_eq!(stages_of(&plan)[0], ("check".to_string(), Failed));
    }

    #[test]
    fn a_sort_of_x_that_memory_refuses_raises_its_message_before_the_rules() {
        use crate::memory::{Limit, MemoryRefusal, MemoryShare, Need};
        let need = Need::default().part(SORT_X, 2 << 20);
        let sort = SortMemory {
            function: "R8::join_asof".to_string(),
            x_rows: 1 << 20,
            columns: vec!["id".to_string(), "t".to_string()],
            y_keys: vec!["id".to_string()],
            y_ordered: "t".to_string(),
            overlap: false,
            x: Some(MemoryRefusal::Over {
                need: need.clone(),
                limit: Limit::Setting(1 << 20),
            }),
            y: None,
        };
        let share = MemoryShare {
            function: "R8::join_asof".to_string(),
            need,
            limit: Limit::Setting(3 << 20),
        };
        let messages = JoinMessages {
            default_keys: None,
            endpoints: None,
            sort_memory: Some(&sort),
            rules: None,
            types: None,
            remarked: &[],
            memory: Some(&share),
        };
        assert_eq!(messages.codes(), ["join_sort_memory", "memory_share"]);
    }

    #[test]
    fn the_keys_of_by_are_the_part_of_the_match_that_an_ordered_match_frees() {
        use crate::memory::bytes;
        // One key column: its keys of both tables, read once by an ordered
        // match and twice by a join by equal keys; two columns: each
        // column's keys and their combination.
        let (need, by) = match_bytes((1000, 2000), 1, Some((1, 1)), 4);
        assert_eq!(by, bytes(3000, 8));
        assert!(need > by);
        assert_eq!(
            match_bytes((1000, 2000), 2, Some((1, 1)), 4).1,
            bytes(3000, 24)
        );
        assert_eq!(match_bytes((1000, 2000), 1, None, 4).1, bytes(3000, 16));
        assert_eq!(match_bytes((1000, 2000), 0, Some((1, 1)), 4).1, 0);
    }

    /// The refusals of the memory of `run` as its limit rises from 1 byte to
    /// each refusal's need, until it runs: each need's parts, the rows of the
    /// result that the call counted before it, and the need's bytes.
    fn admissions(
        run: impl Fn(crate::memory::MemoryLimit) -> Result<Joined, JoinRefusal>,
    ) -> Vec<(Vec<&'static str>, Option<u64>, u64)> {
        use crate::memory::{MemoryLimit, MemoryRefusal};
        let mut refused = Vec::new();
        let mut limit = 1;
        loop {
            match run(MemoryLimit::Bytes(limit)) {
                Ok(_) => return refused,
                Err(JoinRefusal::Memory {
                    memory: MemoryRefusal::Over { need, .. },
                    rows,
                    ..
                }) => {
                    assert!(need.total() > limit);
                    limit = need.total();
                    refused.push((
                        need.fixed_parts().iter().map(|p| p.0).collect(),
                        rows,
                        limit,
                    ));
                }
                Err(other) => panic!("{other:?}"),
            }
        }
    }

    #[test]
    fn a_result_above_the_limit_is_refused_with_its_count_of_rows() {
        // Five rows of `x` and five of `y` of one key give 25 rows, whose
        // columns and pairs, beside the matches, need more than the match.
        let x = def("X", &[("id", integers()), ("a", integers())]);
        let y = def("Y", &[("id", integers()), ("b", integers())]);
        let xv = json!({"$length": 5, "id": [1, 1, 1, 1, 1], "a": [1, 2, 3, 4, 5]});
        let yv = json!({"$length": 5, "id": [1, 1, 1, 1, 1], "b": [1, 2, 3, 4, 5]});
        let refused = admissions(|memory_limit| {
            let c = Join {
                memory_limit,
                ..many(&["id"], How::Inner)
            };
            join(Json::new(&xv), &x, Json::new(&yv), &y, &c)
        });
        let last = refused.last().unwrap();
        assert_eq!(
            (last.0.as_slice(), last.1),
            (&[MATCHES, "the result's columns", PAIRS][..], Some(25))
        );
        assert!(refused[..refused.len() - 1].iter().all(|r| r.1.is_none()));
    }

    #[test]
    fn a_need_above_the_limit_is_refused_by_the_call_its_dry_run_and_its_plan() {
        use crate::diagnostic::Refusal;
        use crate::memory::MemoryLimit;
        let (x, xv, y, yv) = visits();
        let at = |memory_limit| Join {
            memory_limit,
            ..call(&["id"], How::Left)
        };
        let run = |c: &Join<'_>| join(Json::new(&xv), &x, Json::new(&yv), &y, c);
        // The match refuses a limit below the bound from the counts of the
        // rows, before the result's rows are counted, and the index of `y`
        // one below its bytes beside it; here the result's need, beside the
        // matches, is below both.
        let refused = admissions(|limit| run(&at(limit)));
        let parts: Vec<_> = refused.iter().map(|r| (r.0.clone(), r.1)).collect();
        assert_eq!(parts, [(vec![MATCH], None), (vec![MATCH, INDEX], None)]);
        let need = refused.last().unwrap().2;
        let c = at(MemoryLimit::Bytes(need - 1));
        let (explained, traced) = plans(&c);
        let codes = [
            run(&c).err().map(|r| r.code()),
            dry_run(
                Json::new(&xv),
                &x,
                "probe::X",
                Json::new(&yv),
                &y,
                &c,
                &crate::problem::Neutral,
            )
            .err()
            .map(|r| r.code()),
            explained.err().map(|r| r.code()),
            traced.result.err().map(|r| r.code()),
        ];
        assert_eq!(codes, [0; 4].map(|_| Some("join_memory".to_string())));
        // From the need to twice the need less 1 byte, the call runs with the
        // facts of the message `memory_share`; from twice the need, and under
        // the built-in limit below the floor, without.
        let share = run(&at(MemoryLimit::Bytes(need))).unwrap().memory.unwrap();
        assert_eq!(
            (share.function.as_str(), share.need.total()),
            ("R8::join", need)
        );
        assert!(
            run(&at(MemoryLimit::Bytes(2 * need - 1)))
                .unwrap()
                .memory
                .is_some()
        );
        assert!(
            run(&at(MemoryLimit::Bytes(2 * need)))
                .unwrap()
                .memory
                .is_none()
        );
        assert!(run(&at(MemoryLimit::Unlimited)).unwrap().memory.is_none());
        assert!(run(&at(MemoryLimit::Available)).unwrap().memory.is_none());
    }

    #[test]
    fn an_allocation_of_the_rows_that_fails_is_the_refusal_join_memory() {
        use crate::diagnostic::Refusal;
        use crate::memory::MemoryRefusal;
        use crate::problem::r::RSyntax;
        let r = memory_refusal(
            MemoryRefusal::Failed {
                part: PAIRS,
                bytes: 16 << 30,
            },
            2_000_000_000,
            1_000_000,
        );
        assert_eq!(r.code(), "join_memory");
        assert_eq!(
            r.headline(&RSyntax),
            "`r8join()` ran out of memory: it needed at least 16.0 GiB more."
        );
        assert_eq!(
            r.detail(&RSyntax).as_deref(),
            Some("  The result has 2,000,000,000 rows, from the 1,000,000 rows of `x`.")
        );
        assert!(
            r.suggestions(&RSyntax)
                .iter()
                .any(|s| s.gloss.starts_with("use fewer rows or columns"))
        );
    }
}
