//! The wide form of a table, `r8pivot()` in R: one row for each group of the
//! rows by the id columns `by`, and one new column for each value of the names
//! column `names_from` and each value column or entry of aggregates.
//!
//! The pair of a group of `by` and a name is a cell of the wide form. With
//! `values_from`, the new column of a value column and a name holds, in the row
//! of each group, the value of the one row of the cell; a cell that two rows
//! give is refused (`pivot_cells_repeated`). With `aggregates`, the new column
//! of an entry and a name holds the entry's aggregate over the rows of each
//! cell, computed by [`aggregate()`] as `r8summarize()` computes it.
//!
//! [`pivot()`] checks the call, groups the rows by `by` and by the names
//! column, admits the memory that the call needs ([`crate::memory`]), places
//! each row in its cell, and gives the result's rows, the source of each
//! column, the names, the positions of each name ([`Pivoted::positions()`]), and
//! the result's type, metadata, and rules; the host writes the cells. The
//! placement takes the form whose working memory is the smaller: an index of
//! every cell where the cells are few beside the rows of `x`, and otherwise
//! the rows sorted by name, whose memory is proportional to the rows of `x`
//! and of the result whatever the number of cells (`Placement`). The rows
//! of the result are the groups of `by`, in the order of `r8summarize()`'s groups
//! ([`crate::rules::calc::groups_of()`]). The names are, for a closed factor,
//! its levels, every level, in order; for a text, an integer, an open factor,
//! and a date, the values present, in the order of `r8sort()`.
//!
//! A cell that no row gives is missing, or takes `fill`, or, with
//! `aggregates`, the entry's aggregate of no rows
//! ([`aggregate_of_no_rows()`]), computed only where such a cell takes it. A
//! new column that holds such a cell without `fill` stores the optional form
//! of its type, which the message `pivot_types` lists ([`types`]).
//!
//! [`dry_run()`] describes the result and [`explain()`] gives its plan, from
//! the same checks, without a cell of a new column; [`traced()`] gives the
//! result with the times of its stages ([`plan`]).

mod columns;
pub use columns::{ValueFill, value_fill};
pub mod dry_run;
pub mod plan;
mod refusal;
pub mod types;

pub use dry_run::{Change, ChangedColumn, KeptRule, PivotChanges};
pub use plan::PlanCall;
pub use refusal::{NameProblem, PivotRefusal};
pub use types::{PivotByDefault, PivotTypes, TypeChange};

use std::sync::Arc;

use crate::access::{Access, ColumnFacts};
use crate::diagnostic::rules_dropped::{Lacking, RulesDropped};
use crate::diagnostic::tables::Check;
use crate::ir::{FieldType, Logic, TableDef};
use crate::memory::{
    Budget, GROUPING, MemoryLimit, MemoryRefusal, MemoryShare, Need, bytes, cell_bytes,
    try_reserve, try_vec, try_with_capacity,
};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name_index::earlier;
use crate::plan::Plan;
use crate::plan::trace::{Clock, Stamps};
use crate::progress::tick_block;
use crate::rules::calc::{
    self, ComputedType, Functions, Grouping, KeyError, NotComputed, NotGrouped, Outcome, Output,
};
use crate::rules::key_cells::{KeyCells, KeyColumns, key_columns, key_columns_named};
use crate::rules::{Groups, STATES, Shown, TypeLookup};
use crate::table::NONE;
use crate::table::correlation::{Coefficient, pair_bytes, rank_bytes};
use crate::table::input::Input;
use crate::table::join::{MAX_ROWS, optional};
use crate::validate::{Options, RuleCache, check_field_access};

/// The rows of `x` between two checks of the cancel flag and two ticks of
/// progress.
const BLOCK: usize = 4096;

/// The part of the need of a pivot that places the rows of `x` in their
/// cells, and of the allocations that hold it.
pub(in crate::table) const PLACEMENT: &str = "the placement of the rows";

/// The part of the need of a pivot that holds the values of its aggregates.
pub(in crate::table) const AGGREGATES: &str = "the aggregates over the cells";

/// The new columns that a pivot gives at most where the call states no other
/// limit: the built-in value of the setting `pivot_max_columns`
/// ([`crate::settings::PIVOT_MAX_COLUMNS`]).
pub const MAX_COLUMNS: u64 = crate::settings::PIVOT_MAX_COLUMNS;

/// A call of a pivot: the names column, the value columns or the aggregates,
/// the id columns, the separator of the names of new columns, the limit of new
/// columns, the limit of memory, and the threads.
#[derive(Debug, Clone, Copy)]
pub struct Pivot<'c> {
    /// The names column, by name.
    pub names_from: &'c str,
    /// The value columns, by name; exactly one of `values_from` and
    /// `aggregates` is given.
    pub values_from: Option<&'c [&'c str]>,
    /// The entries of aggregates, each reduced over the rows of each cell.
    pub aggregates: Option<&'c [Aggregate<'c>]>,
    /// The id columns, by name; `None` for every column outside
    /// `names_from`, `values_from`, and the columns that `aggregates` reads.
    pub by: Option<&'c [&'c str]>,
    /// The text between a value column's or an entry's name and a name, in
    /// the names of the new columns of several value columns or entries.
    pub separator: &'c str,
    /// The new columns that the pivot gives at most: the setting
    /// `pivot_max_columns`.
    pub max_columns: u64,
    /// The bytes that the call may allocate: the setting `memory_limit`.
    pub memory_limit: MemoryLimit,
    /// The threads that the work may use.
    pub threads: usize,
}

/// An entry of aggregates: the name of its columns' stem, its expression,
/// and the column type that the call states for it.
#[derive(Debug, Clone, Copy)]
pub struct Aggregate<'c> {
    /// The entry's name, as `r8summarize()` names its column.
    pub name: &'c str,
    /// The expression, of the rule dialect, evaluated over the rows of each
    /// cell.
    pub expr: &'c Logic,
    /// The column type that the call states, `calc(type = )` in R.
    pub ty: Option<&'c FieldType>,
}

/// A pivot that the core does not give: a refusal of the call or the table,
/// or an expression of `aggregates` that does not compile.
#[derive(Debug, Clone)]
pub enum PivotError {
    /// The call or the table is refused.
    Refused(PivotRefusal),
    /// An expression of `aggregates` does not compile, as
    /// `r8summarize()` reports it.
    Aggregates(NotComputed),
}

impl From<PivotRefusal> for PivotError {
    fn from(r: PivotRefusal) -> PivotError {
        PivotError::Refused(r)
    }
}

/// The result of a pivot: its rows, the names, the rows of each name and the
/// row of the result that each row of `x` fills, the source of each column,
/// and its type, metadata, and rules.
#[derive(Debug, Clone)]
pub struct Pivoted {
    /// The rows of `x`.
    pub x_rows: usize,
    /// The rows of the result: the groups of `by`, 1 without `by`.
    pub rows: usize,
    /// The names, in order: the labels of the names column's values.
    pub names: Vec<String>,
    /// The row of `x` that each row of the result takes its ids from, as
    /// `r8summarize()` shows a group's keys; empty without `by`.
    pub first: Vec<u32>,
    /// The place of each row of `x` in its cell ([`Placement`]).
    placement: Placement,
    /// For each name, whether a cell of it is one that no row gives.
    pub absent: Vec<bool>,
    /// The cells that no row gives.
    pub cells_absent: u64,
    /// The columns of the result, in order: those of `by`, then, for each
    /// value column or entry in order, one for each name.
    pub columns: Vec<PivotedColumn>,
    /// Whether the call gives `fill`, which the cells that no row gives
    /// take.
    pub fill: bool,
    /// The changes of storage that `fill` takes in the new columns, each
    /// once, at the path `/fill`: a whole double for an integer column, an
    /// integer for a double column, or a text that names a level of a
    /// factor column, which the host converts and states in the message of
    /// its typed argument (`r8_conversion`).
    pub fill_changes: Vec<crate::validate::Change>,
    /// With `aggregates`, the cells that rows give as groups of the rows of
    /// `x`, numbered in the order of the result's rows and names, over which
    /// [`aggregate()`] computes.
    pub cells: Option<Arc<Groups>>,
    /// The metadata of the result's columns, a raven's, with the rules of `x`
    /// that it keeps.
    pub meta: TableMetadata,
    /// The rules of `x` that the result leaves, for the message
    /// `rules_dropped`.
    pub rules: RulesDropped,
    /// The new columns whose types are the optional form of their sources',
    /// for the message `pivot_types`.
    pub types: PivotTypes,
    /// The id columns that the call took where it gives no `by`, for the
    /// message `pivot_by_default`.
    pub by_default: Option<PivotByDefault>,
    /// The memory of a call that needs more than half its limit, for the
    /// message `memory_share`.
    pub memory: Option<MemoryShare>,
    /// With `fill`, the cell that it gives each value column, by the column's
    /// place among the columns of `x` ([`Pivoted::columns_to_gather()`]).
    fills: Vec<(usize, columns::ValueFill)>,
}

/// The place of each row of `x` in its cell, in the form whose working
/// memory is the smaller (`placement_bytes()`): an index of every cell where
/// the cells are few beside the rows of `x`, as in a pivot of a few names, and
/// the rows of `x` by name otherwise, whose memory is proportional to the rows
/// of `x` and of the result whatever the number of cells.
#[derive(Debug, Clone)]
enum Placement {
    /// For the name `j` and the row of the result `g`, at `j * rows + g`, the
    /// position of the cell: the row of `x` that gives it with `values_from`,
    /// or its group among [`Pivoted::cells`] with `aggregates`; [`NONE`] for
    /// a cell that no row gives.
    Index(Vec<u32>),
    /// The rows of `x` by name.
    ByName {
        /// The row of the result, the group of `by`, of each row of `x`;
        /// empty without `by`, where every row of `x` fills the result's one
        /// row.
        groups: Vec<u32>,
        /// The rows of `x` by name, each name's in the order of `x`: those of
        /// the name `j` are `by_name[starts[j]..starts[j + 1]]`.
        by_name: Vec<u32>,
        /// The start of each name's rows in `by_name`, and their end.
        starts: Vec<u32>,
    },
}

impl Pivoted {
    /// The bytes of the rows that the result holds: their placement, the first
    /// of each group, and the cells of the aggregates.
    pub(in crate::table) fn held_bytes(&self) -> u64 {
        let placed = match &self.placement {
            Placement::Index(x) => x.len(),
            Placement::ByName {
                groups,
                by_name,
                starts,
            } => groups.len() + by_name.len() + starts.len(),
        };
        let cells = self.cells.as_ref().map_or(0, |c| c.ids.len() + 3 * c.count);
        bytes((placed + self.first.len() + cells) as u64, 4)
    }

    /// The positions of the cells of the name `j`, one for each row of the
    /// result: the row of `x` that gives the cell with `values_from`, or the
    /// cell's group among [`Pivoted::cells`] with `aggregates`; [`NONE`] for a
    /// cell that no row gives. An index of every cell holds them in place;
    /// the rows by name write them into `buf`, which a host reuses from name
    /// to name, one buffer on each thread that gathers a column. The refusal
    /// is that of the buffer's memory.
    pub fn positions<'s>(
        &'s self,
        j: usize,
        buf: &'s mut Vec<u32>,
    ) -> Result<&'s [u32], MemoryRefusal> {
        let cells = self.cells.as_ref().map(|c| c.ids.as_slice());
        self.placement.positions(j, self.rows, cells, buf)
    }

    /// The positions of the cells of the name `j` ([`Pivoted::positions()`]),
    /// in a new vector.
    ///
    /// # Panics
    ///
    /// Panics where the allocator refuses the vector.
    pub fn at_name(&self, j: usize) -> Vec<u32> {
        let mut buf = Vec::new();
        let at = self.positions(j, &mut buf);
        at.expect("the memory of the positions").to_vec()
    }

    /// Whether the placement is an index of every cell, for the tests.
    #[cfg(test)]
    fn indexed(&self) -> bool {
        matches!(self.placement, Placement::Index(_))
    }

    /// The positions of every name, name by name, for the tests.
    #[cfg(test)]
    fn at(&self) -> Vec<u32> {
        (0..self.names.len())
            .flat_map(|j| self.at_name(j))
            .collect()
    }
}

impl Placement {
    /// The positions of the cells of the name `j` ([`Pivoted::positions()`])
    /// for `rows` rows of the result, where `cells` holds the group of each
    /// row of `x` among the cells with `aggregates`.
    fn positions<'s>(
        &'s self,
        j: usize,
        rows: usize,
        cells: Option<&[u32]>,
        buf: &'s mut Vec<u32>,
    ) -> Result<&'s [u32], MemoryRefusal> {
        Ok(match self {
            Placement::Index(at) => &at[j * rows..(j + 1) * rows],
            Placement::ByName {
                groups,
                by_name,
                starts,
            } => {
                buf.clear();
                try_reserve(buf, rows, PLACEMENT)?;
                buf.resize(rows, NONE);
                for &r in &by_name[starts[j] as usize..starts[j + 1] as usize] {
                    buf[group_of(groups, r as usize)] = cells.map_or(r, |ids| ids[r as usize]);
                }
                buf
            }
        })
    }
}

/// A column of the result: its name and the source of its cells.
#[derive(Debug, Clone, PartialEq)]
pub struct PivotedColumn {
    /// The column's name.
    pub name: String,
    /// Where its cells come from.
    pub source: Source,
}

/// Where the cells of a column of the result come from.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Source {
    /// The id column of `x` at this place, at the row [`Pivoted::first`] of
    /// each group.
    By(usize),
    /// The value column of `x` at the place `column`, at the rows that
    /// [`Pivoted::at_name()`] of the name `name` gives.
    Value {
        /// The value column's place among the columns of `x`.
        column: usize,
        /// The name, by its place among [`Pivoted::names`].
        name: usize,
    },
    /// The entry `entry` of aggregates, at the cells that
    /// [`Pivoted::at_name()`] of the name `name` gives among the values that
    /// [`aggregate()`] computes.
    Aggregate {
        /// The entry, by its place among the aggregates.
        entry: usize,
        /// The name, by its place among [`Pivoted::names`].
        name: usize,
    },
}

/// The pivot of the valid value `x` of the table `x_def` that `call` states,
/// with the value `fill` of the cells that no row gives, or its refusal.
/// `lookup` holds the declarations that the aggregates and `fill` read.
pub fn pivot<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    call: &Pivot<'_>,
    fill: Option<A>,
    lookup: &dyn TypeLookup,
) -> Result<Pivoted, PivotError> {
    let c = check(x, x_def, call, fill, lookup, &mut ())?;
    Ok(c.pivoted)
}

/// The description of the result that [`pivot()`] gives, without a cell of a
/// new column, or its refusal: the same checks, which read the id columns and
/// the names column. The types are in the notation of `s`.
pub fn dry_run<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    call: &Pivot<'_>,
    fill: Option<A>,
    lookup: &dyn TypeLookup,
    s: &dyn crate::problem::Syntax,
) -> Result<PivotChanges, PivotError> {
    let c = check(x, x_def, call, fill, lookup, &mut ())?;
    Ok(dry_run::describe(&c, x, x_def, s))
}

/// The plan of the pivot that [`pivot()`] gives, every node `pending`, or its
/// refusal: the same checks, which read the id columns and the names column.
pub fn explain<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    call: &Pivot<'_>,
    fill: Option<A>,
    info: &PlanCall<'_>,
) -> Result<Plan, PivotError> {
    let c = check(x, x_def, call, fill, info.lookup, &mut ())?;
    Ok(plan::plan_of(&plan::Facts::of(&c), call, info))
}

/// The result of a traced pivot, [`traced()`].
#[derive(Debug)]
pub struct Traced {
    /// The result and its plan, or the refusal.
    pub result: Result<(Pivoted, Plan), PivotError>,
    /// The times of the stages of the core; [`plan::failed_plan()`] reads
    /// them for a refusal, and [`crate::plan::trace::stamp_core()`] records
    /// them.
    pub stamps: Stamps,
}

/// The pivot that [`pivot()`] gives, with the times of its stages, for a
/// collector of plans.
pub fn traced<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    call: &Pivot<'_>,
    fill: Option<A>,
    info: &PlanCall<'_>,
) -> Traced {
    let mut stamps = Stamps::now();
    let out = check(x, x_def, call, fill, info.lookup, &mut stamps);
    stamps.left = Some(std::time::Instant::now());
    Traced {
        result: out.map(|c| {
            let plan = plan::plan_of(&plan::Facts::of(&c), call, info);
            (c.pivoted, plan)
        }),
        stamps,
    }
}

/// The values of the aggregates of the pivot `p` of `x` that `call` states:
/// for each expression, one value for each cell that rows give, in the order
/// of [`Pivoted::cells`]. `out` takes the columns of doubles where it gives a
/// buffer ([`Output`]).
#[allow(clippy::too_many_arguments)]
pub fn aggregate<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    p: &Pivoted,
    call: &Pivot<'_>,
    lookup: &dyn TypeLookup,
    functions: &dyn Functions,
    out: &mut dyn Output,
) -> Result<Outcome, NotComputed> {
    let (exprs, types) = entries(call);
    let cells = p
        .cells
        .clone()
        .ok_or(NotComputed::Internal(Check::PivotCells))?;
    calc::compute_grouped_into(
        x,
        x_def,
        Grouping::Given(cells),
        &exprs,
        &types,
        lookup,
        functions,
        true,
        call.threads,
        out,
        None,
    )
}

/// The aggregates of no rows of the pivot `p` of `x` that `call` states, one
/// value for each expression, which a cell that no row gives takes; `None`
/// where no cell takes it: every cell has rows, or the call gives `fill`.
pub fn aggregate_of_no_rows<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    p: &Pivoted,
    call: &Pivot<'_>,
    lookup: &dyn TypeLookup,
    functions: &dyn Functions,
) -> Result<Option<Outcome>, NotComputed> {
    if p.fill || !p.absent.iter().any(|a| *a) {
        return Ok(None);
    }
    let (exprs, types) = entries(call);
    calc::compute_grouped_into(
        x,
        x_def,
        Grouping::NoRows,
        &exprs,
        &types,
        lookup,
        functions,
        true,
        1,
        &mut calc::OwnColumns,
        None,
    )
    .map(Some)
}

/// Whether the aggregate of no rows of `expr` is a value: `n()`, `count()`,
/// `sum()`, `n_distinct()`, and `na_count()` give 0, `mean()`, `median()`,
/// `quantile()`, `sd()`, `variance()`, and `cor()` give `NaN`, and every
/// other expression may give a missing value.
fn counts(expr: &Logic) -> bool {
    use crate::ir::Operator;
    matches!(
        expr,
        Logic::Call {
            op: Operator::N
                | Operator::Count
                | Operator::Sum
                | Operator::NDistinct
                | Operator::NaCount
                | Operator::Mean
                | Operator::Median
                | Operator::Quantile
                | Operator::Sd
                | Operator::Variance
                | Operator::Cor,
            ..
        }
    )
}

/// The expressions of the aggregates of `call` and their stated types.
fn entries<'c>(call: &Pivot<'c>) -> (Vec<&'c Logic>, Vec<Option<FieldType>>) {
    let entries = call.aggregates.unwrap_or_default();
    (
        entries.iter().map(|a| a.expr).collect(),
        entries.iter().map(|a| a.ty.cloned()).collect(),
    )
}

/// A pivot checked and placed: the result, with what its dry run and its plan
/// read.
struct Checked<'a, A> {
    /// The names column and the value columns, in this order.
    cols: KeyColumns<'a, A>,
    /// The result.
    pivoted: Pivoted,
    /// The id columns, by name.
    by: Vec<String>,
    /// The type of each column of the result, as its metadata stores it;
    /// `None` for the default of its kind.
    types: Vec<Option<FieldType>>,
    /// The columns of `x` that the aggregates read.
    reads: Vec<String>,
    /// The ID of each rule of `x`, in order, `None` for a rule without one.
    rule_ids: Vec<Option<String>>,
}

/// The value columns or the entries of aggregates of a call.
enum Values<'c> {
    /// The value columns, by name.
    Columns(&'c [&'c str]),
    /// The entries of aggregates.
    Aggregates(&'c [Aggregate<'c>]),
}

impl Values<'_> {
    /// The value columns or the entries.
    fn len(&self) -> usize {
        match self {
            Values::Columns(c) => c.len(),
            Values::Aggregates(a) => a.len(),
        }
    }

    /// The name of the value column or the entry `v`.
    fn name(&self, v: usize) -> &str {
        match self {
            Values::Columns(c) => c[v],
            Values::Aggregates(a) => a[v].name,
        }
    }
}

/// The refusals of the arguments alone: neither or both of `values_from` and
/// `aggregates`, or one that names nothing, and a column that the arguments
/// name twice.
fn arguments<'c>(call: &Pivot<'c>) -> Result<Values<'c>, PivotRefusal> {
    let values = match (call.values_from, call.aggregates) {
        (Some(_), Some(_)) => return Err(PivotRefusal::ValuesBoth),
        (Some(v), None) if !v.is_empty() => Values::Columns(v),
        (None, Some(a)) if !a.is_empty() => Values::Aggregates(a),
        _ => {
            return Err(PivotRefusal::ValuesNone {
                names_from: call.names_from.to_string(),
            });
        }
    };
    // A column that one argument names twice, or that two name.
    let mut named: Vec<(&str, &str)> = vec![("names_from", call.names_from)];
    if let Values::Columns(v) = values {
        named.extend(v.iter().map(|c| ("values_from", *c)));
    }
    if let Some(by) = call.by {
        named.extend(by.iter().map(|c| ("by", *c)));
    }
    let first = earlier(named.len(), |i| named[i].1);
    if let Some((i, j)) = first
        .iter()
        .enumerate()
        .find_map(|(i, e)| e.map(|j| (i, j)))
    {
        return Err(PivotRefusal::ColumnRepeated {
            name: named[i].1.to_string(),
            arguments: (named[j].0.to_string(), named[i].0.to_string()),
        });
    }
    Ok(values)
}

/// The refusal of a column of the call that does not read, named by the
/// argument `argument`: `e`, a key, the table, or the memory of the grouping
/// that refuses the call -> the pivot's refusal.
fn unread_refusal(e: NotGrouped, argument: impl Fn(&str) -> &'static str) -> PivotRefusal {
    match e {
        NotGrouped::Key(KeyError::Unknown { name, columns }) => PivotRefusal::ColumnUnknown {
            argument: argument(&name).to_string(),
            nearest: crate::name::nearest_column(&name, columns.iter().map(String::as_str))
                .map(str::to_string),
            name,
        },
        NotGrouped::Key(KeyError::Unread { name, why }) => PivotRefusal::ColumnUnread { name, why },
        NotGrouped::Key(KeyError::Repeated { name, .. }) => PivotRefusal::ColumnRepeated {
            arguments: (argument(&name).to_string(), argument(&name).to_string()),
            name,
        },
        NotGrouped::Memory(m) => PivotRefusal::GroupingMemory {
            memory: Box::new(m.memory),
            x_rows: m.rows,
        },
        NotGrouped::Table(why) => PivotRefusal::TableUnread { why },
    }
}

/// The type `t` without its option.
fn inner(t: &FieldType) -> &FieldType {
    t.present()
}

/// The type `t` of a column of the kind `kind` in the form that admits no
/// missing cell; `None` for the default of the kind stands for its type.
fn required(t: Option<&FieldType>, kind: Option<ColumnKind>) -> Option<FieldType> {
    t.cloned()
        .or_else(|| kind.and_then(ColumnKind::default_type))
        .map(|t| t.split_missing().0.clone())
}

/// Whether the cell `i` of `cells` is missing; `levels` is the number of a
/// factor's levels, outside which a code is missing.
fn missing_at(cells: &KeyCells<'_, '_>, i: usize, levels: usize) -> bool {
    match cells {
        KeyCells::Integers(x) => x[i] == i32::MIN,
        KeyCells::Numbers(x) => x[i].is_nan(),
        KeyCells::Logicals(x) => x[i] > 1,
        KeyCells::Instants(x) => x[i] == i64::MIN,
        KeyCells::Texts(x) => x[i].is_none(),
        KeyCells::Codes(x) => x[i] < 1 || x[i] as usize > levels,
        KeyCells::Missing => true,
    }
}

/// The names of a pivot, and the name of each row of `x` by its place among
/// them.
struct Names {
    /// The labels, in order.
    labels: Vec<String>,
    /// The name of each row.
    of_row: Vec<u32>,
}

/// The names of the names column, the key 0 of `cols`: every level of a
/// closed factor `levels`, in order, or the values present, in the order of
/// `r8sort()`, grouped within `budget` ([`calc::groups_of()`]); a missing
/// name is refused with its count.
fn names_of<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    cols: &KeyColumns<'a, A>,
    levels: Option<Vec<String>>,
    names_from: &str,
    threads: usize,
    budget: &Budget<'_>,
) -> Result<Names, PivotRefusal> {
    let rows = cols.rows;
    let missing = |count: usize| PivotRefusal::NamesMissing {
        name: names_from.to_string(),
        count: count as u64,
        rows: rows as u64,
    };
    if let Some(levels) = levels {
        let n = levels.len();
        let mut of_row =
            try_with_capacity(rows, GROUPING).map_err(|memory| PivotRefusal::GroupingMemory {
                memory: Box::new(memory),
                x_rows: rows as u64,
            })?;
        let mut absent = 0usize;
        for lo in (0..rows).step_by(BLOCK) {
            tick_block();
            let hi = (lo + BLOCK).min(rows);
            let cells = cols.cells(0, lo, hi);
            for i in 0..hi - lo {
                let code = match &cells {
                    KeyCells::Integers(x) => x[i],
                    KeyCells::Codes(x) => x[i],
                    KeyCells::Texts(x) => x[i]
                        .as_deref()
                        .and_then(|t| levels.iter().position(|l| l == t))
                        .map_or(i32::MIN, |k| k as i32 + 1),
                    _ => i32::MIN,
                };
                if code < 1 || code as usize > n {
                    absent += 1;
                    of_row.push(0);
                } else {
                    of_row.push(code as u32 - 1);
                }
            }
        }
        if absent > 0 {
            return Err(missing(absent));
        }
        return Ok(Names {
            labels: levels,
            of_row,
        });
    }
    let groups = calc::groups_of(x, x_def, &[names_from], threads, Some(budget))
        .map_err(|e| unread_refusal(e, |_| "names_from"))?;
    let Some(groups) = groups else {
        return Ok(Names {
            labels: Vec::new(),
            of_row: Vec::new(),
        });
    };
    let open_levels: Vec<String> = cols
        .levels(0)
        .map(|l| l.iter().map(|s| s.to_string()).collect())
        .unwrap_or_default();
    let date = matches!(inner(&cols.keys[0].ty), FieldType::Date);
    let mut labels = Vec::with_capacity(groups.count);
    for k in 0..groups.count {
        let r = groups.first[k] as usize;
        let cells = cols.cells(0, r, r + 1);
        if missing_at(&cells, 0, open_levels.len()) {
            return Err(missing(groups.sizes().nth(k).unwrap_or(0)));
        }
        labels.push(match &cells {
            KeyCells::Integers(x) => x[0].to_string(),
            KeyCells::Numbers(x) => (x[0] as i64).to_string(),
            KeyCells::Instants(x) if date => crate::canonical::date_text(x[0]),
            KeyCells::Texts(x) => x[0].as_deref().map(str::to_string).unwrap_or_default(),
            KeyCells::Codes(x) => open_levels[x[0] as usize - 1].clone(),
            other => format!("{other:?}"),
        });
    }
    Ok(Names {
        labels,
        of_row: groups.ids,
    })
}

/// The description of a new column: the description of its source, if any,
/// followed by the clause that names its name.
fn described(description: Option<&str>, names_from: &str, name: &str) -> String {
    match description.map(str::trim).filter(|d| !d.is_empty()) {
        Some(d) => format!(
            "{}, where `{names_from}` is `{name}`.",
            d.trim_end_matches('.')
        ),
        None => format!("Where `{names_from}` is `{name}`."),
    }
}

/// The counts of a pivot from which its need of memory follows.
struct NeedFacts {
    /// The rows of `x`.
    x_rows: u64,
    /// The rows of the result.
    rows: u64,
    /// The names.
    names: u64,
    /// The bytes of a cell of every value column or entry together.
    value_width: u64,
    /// The bytes of a cell of every id column together.
    id_width: u64,
    /// Whether the call gives aggregates.
    aggregates: bool,
    /// The threads of the call.
    threads: u64,
    /// With aggregates, the bytes of their states for each cell
    /// ([`state_bytes()`]).
    cell_states: u64,
    /// With aggregates, the bytes of their states for each row of `x`
    /// ([`state_bytes()`]).
    row_states: u64,
}

/// The bytes of the working memory of the placement of a pivot in each form
/// ([`Placement`]): `(index, by_name)`. Both hold the group and the name of
/// each row of `x`. The index adds a position for each cell, with
/// `values_from` a bit for each cell once a cell is repeated, and with
/// aggregates the number of the cell of each row of `x`. The rows by name add
/// the rows sorted by name with the start of each name, a stamp for each row
/// of the result, and the positions of a name that the host gathers on each
/// thread and on its own, and with aggregates the number of the cell of each
/// row of `x`, the cells counted for each row of the result, and the number of
/// the cell of the name at hand of each row of the result.
fn placement_bytes(f: &NeedFacts) -> (u64, u64) {
    let cells = f.rows.saturating_mul(f.names);
    let rows_of_x = bytes(f.x_rows, 8);
    let mut index = rows_of_x.saturating_add(bytes(cells, 4));
    let mut by_name = rows_of_x
        .saturating_add(bytes(f.x_rows, 4))
        .saturating_add(bytes(f.names.saturating_add(1), 4))
        .saturating_add(bytes(f.rows, 8))
        .saturating_add(bytes(f.rows, 4).saturating_mul(f.threads.saturating_add(1)));
    if f.aggregates {
        index = index.saturating_add(bytes(f.x_rows, 4));
        by_name = by_name
            .saturating_add(bytes(f.x_rows, 4))
            .saturating_add(bytes(f.rows, 8));
    } else {
        index = index.saturating_add(bytes(cells.div_ceil(64), 8));
    }
    (index, by_name)
}

/// The bytes that a pivot allocates at its peak after it groups the rows, by
/// part ([`crate::memory::Need`]): the new columns, a column of the result's
/// rows for each value column or entry and each name; the id columns, and the
/// row of `x` that shows each group; with aggregates, their values over the
/// cells that rows give, at most one cell for each row of `x`, the groups of
/// those cells, 12 bytes a cell for its rows, its first row, and the row that
/// it shows, and the states of the aggregates ([`state_bytes()`]); and the
/// placement of the rows in the form whose memory is the smaller
/// ([`placement_bytes()`]).
fn need_of(f: &NeedFacts) -> Need {
    let cells = f.rows.saturating_mul(f.names);
    let (index, by_name) = placement_bytes(f);
    let mut need = Need::default().part("the new columns", bytes(cells, f.value_width));
    need = need.part(
        "the id columns",
        bytes(f.rows, f.id_width.saturating_add(4)),
    );
    if f.aggregates {
        let given = f.x_rows.min(cells);
        need = need
            .part(AGGREGATES, bytes(given, f.value_width))
            .part("the groups of the cells", bytes(given, 12))
            .part(
                STATES,
                bytes(given, f.cell_states).saturating_add(bytes(f.x_rows, f.row_states)),
            );
    }
    need.part(PLACEMENT, index.min(by_name))
}

/// The bytes of the states of the aggregates of the expressions `exprs` over
/// `cells` cells of `x_rows` rows of `x` on `threads` threads:
/// `(for each cell, for each row of x)`. A sum, a mean, a standard deviation,
/// and a variance take 80 bytes a cell: the sums of their pass, a block of 64
/// bytes, the rounded sums, and the marks of missing cells; a minimum and a
/// maximum 16 bytes a cell, the extreme and its marks; each of these on each
/// thread of the kernel ([`crate::rules::parallel::kernel_threads()`]), whose
/// states the threads merge. A median and a quantile take the rows of each
/// cell, 4 bytes a row of `x` and 12 a cell; a count of distinct values a
/// hash of at most one value a row, 16 bytes a row, and 8 a cell; a correlation the
/// numbers of both columns, for each row and for the rows of a cell, beside the rows of
/// each cell and the memory of one pair; and every other call a value for each cell, 8 bytes.
fn state_bytes(exprs: &[&Logic], x_rows: u64, cells: u64, threads: usize) -> (u64, u64) {
    use crate::ir::Operator;
    let kernel = crate::rules::parallel::kernel_threads(
        usize::try_from(x_rows).unwrap_or(usize::MAX),
        usize::try_from(cells).unwrap_or(usize::MAX),
        threads.max(1),
    ) as u64;
    fn walk(e: &Logic, kernel: u64, out: &mut (u64, u64)) {
        let Logic::Call { op, args, .. } = e else {
            return;
        };
        let (cell, row) = match op {
            Operator::Sum | Operator::Mean | Operator::Sd | Operator::Variance => (80 * kernel, 0),
            Operator::Min | Operator::Max => (16 * kernel, 0),
            Operator::Median | Operator::Quantile => (12, 4),
            Operator::NDistinct => (8, 16),
            // Of each row: its place among the rows of its group, its key, its rank, and
            // its state, beside the memory of the ranks of a group.
            Operator::Rank => (8, 4 + 8 + 8 + 1 + rank_bytes(1)),
            // Of each group: the rows counted; of each row: its place, a double, and its state.
            Operator::RowNumber => (8, 8 + 1),
            Operator::Cor => {
                let is_ranked = |x: &Logic| x.as_str() == Some("spearman");
                // `na_rm` holds the operands of a call that leaves out missing cells.
                let ranked = args.iter().any(|x| match x {
                    Logic::Call {
                        op: Operator::NaRm,
                        args,
                    } => args.iter().any(is_ranked),
                    x => is_ranked(x),
                });
                let coefficient = match ranked {
                    true => Coefficient::Spearman,
                    false => Coefficient::Pearson,
                };
                (8, 4 + 4 * 8 + pair_bytes(1, coefficient))
            }
            _ => (8, 0),
        };
        out.0 = out.0.saturating_add(cell);
        out.1 = out.1.saturating_add(row);
        for a in args.iter() {
            walk(a, kernel, out);
        }
    }
    let mut out = (0, 0);
    for e in exprs {
        walk(e, kernel, &mut out);
    }
    out
}

/// The rows of `x` sorted by name, each name's in the order of `x`, and the
/// start of each name's rows with the end of the last, from the name of each
/// row `of_row` among `n` names: a counting sort, whose allocations refuse
/// as [`MemoryRefusal::Failed`].
fn rows_by_name(of_row: &[u32], n: usize) -> Result<(Vec<u32>, Vec<u32>), MemoryRefusal> {
    let mut starts = try_vec(n + 1, 0u32, PLACEMENT)?;
    for &j in of_row {
        starts[j as usize + 1] += 1;
    }
    for j in 0..n {
        starts[j + 1] += starts[j];
    }
    let mut next = try_vec(n, 0u32, PLACEMENT)?;
    next.copy_from_slice(&starts[..n]);
    let mut by_name = try_vec(of_row.len(), 0u32, PLACEMENT)?;
    for (block, names) in of_row.chunks(BLOCK).enumerate() {
        tick_block();
        for (i, &j) in names.iter().enumerate() {
            let at = &mut next[j as usize];
            by_name[*at as usize] = (block * BLOCK + i) as u32;
            *at += 1;
        }
    }
    Ok((by_name, starts))
}

/// The rows of `x` placed in their cells ([`Placement`]).
struct Placed {
    /// The placement.
    placement: Placement,
    /// For each name, whether a cell of it is one that no row gives.
    absent: Vec<bool>,
    /// The cells that no row gives.
    cells_absent: u64,
    /// With aggregates, the cells that rows give, numbered in the order of the
    /// result's rows and names, as groups of the rows of `x`.
    cells: Option<Arc<Groups>>,
    /// With `values_from`, the cells that two rows or more give, and the
    /// first two rows of the first in the order of the result.
    repeated: Option<(u64, u32, u32)>,
}

/// The group of the row `r` among `groups`, 0 without groups.
fn group_of(groups: &[u32], r: usize) -> usize {
    if groups.is_empty() {
        0
    } else {
        groups[r] as usize
    }
}

/// The placement of the rows of `x`, whose names are `of_row` and whose
/// groups are `groups`, as an index of every cell of `rows` rows by `n`
/// names: one pass over the rows of `x`. With `values_from`, a bit for each
/// cell marks a repeated cell once, allocated at the first repeat; with
/// `aggregates`, the cells that rows give are numbered in the order of the
/// result's rows and names.
fn place_by_index(
    of_row: &[u32],
    groups: Vec<u32>,
    rows: usize,
    n: usize,
    aggregates: bool,
) -> Result<Placed, MemoryRefusal> {
    let mut at = try_vec(rows * n, NONE, PLACEMENT)?;
    let mut repeated: u64 = 0;
    let mut first_repeated: Option<(u64, u32, u32)> = None;
    let mut twice: Vec<u64> = Vec::new();
    for (block, names) in of_row.chunks(BLOCK).enumerate() {
        tick_block();
        for (i, &j) in names.iter().enumerate() {
            let r = block * BLOCK + i;
            let (g, j) = (group_of(&groups, r), j as usize);
            let c = j * rows + g;
            let before = at[c];
            if before == NONE {
                at[c] = r as u32;
            } else if !aggregates {
                if twice.is_empty() {
                    twice = try_vec((rows * n).div_ceil(64), 0u64, PLACEMENT)?;
                }
                if twice[c / 64] & (1 << (c % 64)) == 0 {
                    twice[c / 64] |= 1 << (c % 64);
                    repeated += 1;
                    let order = g as u64 * n as u64 + j as u64;
                    if first_repeated.is_none_or(|(o, _, _)| order < o) {
                        first_repeated = Some((order, before, r as u32));
                    }
                }
            }
        }
    }
    let mut cells_absent: u64 = 0;
    let absent: Vec<bool> = (0..n)
        .map(|j| {
            let none = at[j * rows..(j + 1) * rows]
                .iter()
                .filter(|&&p| p == NONE)
                .count();
            cells_absent += none as u64;
            none > 0
        })
        .collect();
    let cells = if aggregates {
        let mut next = 0u32;
        for g in 0..rows {
            if g % BLOCK == 0 {
                tick_block();
            }
            for j in 0..n {
                let c = j * rows + g;
                if at[c] != NONE {
                    at[c] = next;
                    next += 1;
                }
            }
        }
        let mut ids = try_vec(of_row.len(), 0u32, PLACEMENT)?;
        for (r, (id, &j)) in ids.iter_mut().zip(of_row).enumerate() {
            *id = at[j as usize * rows + group_of(&groups, r)];
        }
        Some(Arc::new(Groups::new(ids, next as usize, PLACEMENT)?))
    } else {
        None
    };
    Ok(Placed {
        placement: Placement::Index(at),
        absent,
        cells_absent,
        cells,
        repeated: first_repeated.map(|(_, a, b)| (repeated, a, b)),
    })
}

/// The placement of the rows of `x`, whose names are `of_row` and whose
/// groups are `groups`, as the rows by name, for `rows` rows of the result
/// and `n` names. A scan of each name's rows stamps each row of the result
/// with the name's number from 1 and the row of `x`, which finds a cell that
/// two rows give and the first such cell in the order of the result; with
/// `aggregates`, a first scan counts the cells of each row of the result, and
/// a second numbers them name by name from the row's first number, so that
/// the cells are numbered in the order of the result's rows and names.
fn place_by_name(
    of_row: &[u32],
    groups: Vec<u32>,
    rows: usize,
    n: usize,
    aggregates: bool,
) -> Result<Placed, MemoryRefusal> {
    let (by_name, starts) = rows_by_name(of_row, n)?;
    let rows_of = |j: usize| &by_name[starts[j] as usize..starts[j + 1] as usize];
    let g_of = |r: u32| group_of(&groups, r as usize);
    let mut absent = vec![false; n];
    let mut cells_absent: u64 = 0;
    let mut first_repeated: Option<(u64, u32, u32, u64)> = None;
    // The cells that the rows of the name at hand fill: for each row of the
    // result, the name's number from 1 in the upper 32 bits and its first row
    // in the lower 31, the bit 31 set once the cell is counted as repeated.
    const COUNTED: u64 = 1 << 31;
    const ROW: u64 = COUNTED - 1;
    let cells = if !aggregates {
        let mut seen = try_vec(rows, 0u64, PLACEMENT)?;
        let mut repeated: u64 = 0;
        let mut first: Option<(u64, u32, u32)> = None;
        for (j, absent_j) in absent.iter_mut().enumerate() {
            let stamp = (j as u64 + 1) << 32;
            let mut filled = 0usize;
            for block in rows_of(j).chunks(BLOCK) {
                tick_block();
                for &r in block {
                    let g = g_of(r);
                    let s = seen[g];
                    if s >> 32 != j as u64 + 1 {
                        seen[g] = stamp | u64::from(r);
                        filled += 1;
                    } else if s & COUNTED == 0 {
                        seen[g] = s | COUNTED;
                        repeated += 1;
                        let order = g as u64 * n as u64 + j as u64;
                        if first.is_none_or(|(o, _, _)| order < o) {
                            first = Some((order, (s & ROW) as u32, r));
                        }
                    }
                }
            }
            *absent_j = filled < rows;
            cells_absent += (rows - filled) as u64;
        }
        first_repeated = first.map(|(o, a, b)| (o, a, b, repeated));
        None
    } else {
        let mut seen = try_vec(rows, 0u32, PLACEMENT)?;
        let mut next = try_vec(rows + 1, 0u32, PLACEMENT)?;
        for (j, absent_j) in absent.iter_mut().enumerate() {
            let stamp = j as u32 + 1;
            let mut filled = 0usize;
            for block in rows_of(j).chunks(BLOCK) {
                tick_block();
                for &r in block {
                    let g = g_of(r);
                    if seen[g] != stamp {
                        seen[g] = stamp;
                        next[g + 1] += 1;
                        filled += 1;
                    }
                }
            }
            *absent_j = filled < rows;
            cells_absent += (rows - filled) as u64;
        }
        for g in 0..rows {
            next[g + 1] += next[g];
        }
        let count = next[rows] as usize;
        seen.fill(0);
        // The number of the cell of the name at hand of each row of the
        // result.
        let mut cell = try_vec(rows, 0u32, PLACEMENT)?;
        let mut ids = try_vec(of_row.len(), 0u32, PLACEMENT)?;
        for j in 0..n {
            let stamp = j as u32 + 1;
            for block in rows_of(j).chunks(BLOCK) {
                tick_block();
                for &r in block {
                    let g = g_of(r);
                    if seen[g] != stamp {
                        seen[g] = stamp;
                        cell[g] = next[g];
                        next[g] += 1;
                    }
                    ids[r as usize] = cell[g];
                }
            }
        }
        Some(Arc::new(Groups::new(ids, count, PLACEMENT)?))
    };
    Ok(Placed {
        placement: Placement::ByName {
            groups,
            by_name,
            starts,
        },
        absent,
        cells_absent,
        cells,
        repeated: first_repeated.map(|(_, a, b, count)| (count, a, b)),
    })
}

/// The pivot of `call`, checked and placed.
fn check<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    call: &Pivot<'_>,
    fill: Option<A>,
    lookup: &dyn TypeLookup,
    clock: &mut impl Clock,
) -> Result<Checked<'a, A>, PivotError> {
    let values = arguments(call)?;
    let value_columns: &[&str] = match values {
        Values::Columns(v) => v,
        Values::Aggregates(_) => &[],
    };
    let read: Vec<&str> = std::iter::once(call.names_from)
        .chain(value_columns.iter().copied())
        .collect();
    // A default `by` is every other column, which reads every name; a given
    // `by` reads the columns that the call names alone.
    let found = match call.by {
        None => key_columns_named(x, x_def, &read).map(|n| (n.columns, Some(n.names))),
        Some(_) => key_columns(x, x_def, &read).map(|c| (c, None)),
    };
    let (cols, names) = found.map_err(|e| {
        unread_refusal(e.into(), |n| {
            if n == call.names_from {
                "names_from"
            } else {
                "values_from"
            }
        })
    })?;
    // A row of `x` is placed as a `u32` below `u32::MAX`, and the rows of the
    // result index the host's vectors.
    if cols.rows as u64 > MAX_ROWS {
        return Err(PivotRefusal::Rows {
            rows: cols.rows as u64,
        }
        .into());
    }
    // The names column: a factor, a text, an integer, or a date.
    let names_key = &cols.keys[0];
    let names_kind = ColumnKind::of(&names_key.ty);
    match names_kind {
        Some(
            ColumnKind::Character
            | ColumnKind::Integer
            | ColumnKind::Date
            | ColumnKind::Factor { .. },
        ) => {}
        _ => {
            return Err(PivotRefusal::NamesType {
                name: names_key.name.clone(),
                ty: Box::new(names_key.ty.clone()),
                kind: names_kind,
            }
            .into());
        }
    }
    // The values become names, which hold no mark and which every print shows.
    if names_key.sensitive {
        return Err(PivotRefusal::NamesSensitive {
            name: names_key.name.clone(),
            declared: (x_def.columns.iter()).any(|c| c.name.as_str() == names_key.name),
        }
        .into());
    }
    let closed_levels: Option<Vec<String>> = match inner(&names_key.ty) {
        FieldType::Factor { levels, .. } => Some(levels.iter().map(|l| l.to_string()).collect()),
        _ => None,
    };
    for key in &cols.keys[1..] {
        if ColumnKind::of(&key.ty).is_none() {
            return Err(PivotRefusal::ValueType {
                name: key.name.clone(),
                ty: Box::new(key.ty.clone()),
            }
            .into());
        }
    }
    // The aggregates, compiled: the type and the unit of each, and whether it is sensitive.
    let (entry_types, reads): (Vec<ComputedType>, Vec<String>) = match values {
        Values::Columns(_) => (Vec::new(), Vec::new()),
        Values::Aggregates(entries) => {
            let exprs: Vec<&Logic> = entries.iter().map(|a| a.expr).collect();
            let types: Vec<Option<FieldType>> = entries.iter().map(|a| a.ty.cloned()).collect();
            let kinds = calc::kinds(x, x_def, &exprs, &types, lookup, true)
                .map_err(PivotError::Aggregates)?;
            let mut reads: Vec<String> = Vec::new();
            for e in &exprs {
                for r in crate::rules::reads(e) {
                    if !reads.contains(&r) {
                        reads.push(r);
                    }
                }
            }
            (kinds, reads)
        }
    };
    // The id columns.
    let by_default = call.by.is_none();
    let unread = |f: crate::access::Form| PivotRefusal::TableUnread { why: f.into() };
    let (by, by_at): (Vec<String>, Vec<usize>) = match (call.by, names.as_deref()) {
        (Some(by), _) => {
            let found = x
                .columns_by_name(&x_def.columns, x_def.open, by)
                .map_err(unread)?;
            let mut by_at = Vec::with_capacity(by.len());
            for (b, (f, _)) in by.iter().zip(&found.columns) {
                let Some(at) = f.first() else {
                    // The names of every column, read for the refusal alone.
                    let t = x.table(&x_def.columns, x_def.open).map_err(unread)?;
                    return Err(PivotRefusal::ColumnUnknown {
                        argument: "by".to_string(),
                        name: b.to_string(),
                        nearest: crate::name::nearest(b, t.columns.iter().map(|(n, _)| &**n))
                            .map(str::to_string),
                    }
                    .into());
                };
                by_at.push(at);
            }
            (by.iter().map(|b| b.to_string()).collect(), by_at)
        }
        (None, names) => names
            .unwrap_or_default()
            .iter()
            .enumerate()
            .filter(|(_, n)| {
                **n != call.names_from
                    && !value_columns.contains(&&***n)
                    && !reads.iter().any(|r| r == *n)
            })
            .map(|(i, n)| (n.to_string(), i))
            .unzip(),
    };
    clock.lap("check");
    // The memory of the grouping, admitted before the rows are grouped: the
    // grouping by `by`, then, with the groups of `by` held, by the names
    // column where it is no closed factor, whose names are the codes.
    let x_rows = cols.rows;
    let x_meta = &cols.meta;
    let has_sensitive = x_meta.has_sensitive() || x_def.columns.iter().any(|c| c.field.sensitive);
    let input = Input::new(x_def, x_meta, names.as_deref().unwrap_or_default());
    let n_x = x_rows as u64;
    let by_kinds: Vec<Option<ColumnKind>> = (by_at.iter().zip(&by))
        .map(|(&i, b)| input.column_named(i, b).0.as_ref().and_then(ColumnKind::of))
        .collect();
    let by_bytes = if by.is_empty() {
        0
    } else {
        calc::grouping_bytes(n_x, &by_kinds)
    };
    let names_bytes = if closed_levels.is_some() {
        bytes(n_x, 4)
    } else {
        calc::grouping_bytes(n_x, &[names_kind])
    };
    // The grouping's budget holds this need, and each grouping admits the
    // index of its groups within the limit less it.
    let grouping = by_bytes.max(bytes(n_x, 4).saturating_add(names_bytes));
    let budget = Budget::new("R8::pivot", call.memory_limit);
    budget
        .admit(GROUPING, grouping)
        .map_err(|memory| PivotRefusal::GroupingMemory {
            memory: Box::new(memory),
            x_rows: n_x,
        })?;
    let budget = budget.holding(GROUPING, grouping);
    // The groups of `by`, and the names.
    let by_refs: Vec<&str> = by.iter().map(String::as_str).collect();
    let by_groups = if by.is_empty() {
        None
    } else {
        calc::groups_of(x, x_def, &by_refs, call.threads, Some(&budget))
            .map_err(|e| unread_refusal(e, |_| "by"))?
    };
    let rows = by_groups.as_ref().map_or(1, |g| g.count);
    let names = names_of(
        x,
        x_def,
        &cols,
        closed_levels,
        call.names_from,
        call.threads,
        &budget,
    )?;
    clock.lap("group");
    // The new columns: their count, then their names.
    let n = names.labels.len();
    let v_count = values.len();
    let new_columns = n as u64 * v_count as u64;
    if new_columns > call.max_columns {
        return Err(PivotRefusal::Columns {
            columns: new_columns,
            names: n as u64,
            names_from: call.names_from.to_string(),
            max: call.max_columns,
        }
        .into());
    }
    let mut new_names: Vec<(String, usize, usize)> = Vec::with_capacity(n * v_count);
    for v in 0..v_count {
        for (j, label) in names.labels.iter().enumerate() {
            let name = if v_count == 1 {
                label.clone()
            } else {
                format!("{}{}{}", values.name(v), call.separator, label)
            };
            new_names.push((name, v, j));
        }
    }
    let problem = |name: &str, v: usize, j: usize, why: NameProblem| PivotRefusal::Name {
        name: name.to_string(),
        value: (v_count > 1).then(|| values.name(v).to_string()),
        label: names.labels[j].clone(),
        why,
        names_from: call.names_from.to_string(),
    };
    for (name, v, j) in &new_names {
        if !crate::name::is_column_name(name) {
            return Err(problem(name, *v, *j, NameProblem::Invalid).into());
        }
        if by.iter().any(|b| b == name) {
            return Err(problem(name, *v, *j, NameProblem::InBy).into());
        }
    }
    let repeats = earlier(new_names.len(), |i| new_names[i].0.as_str());
    if let Some(i) = repeats.iter().position(Option::is_some) {
        let (name, v, j) = &new_names[i];
        return Err(problem(name, *v, *j, NameProblem::Repeated).into());
    }
    // The memory of the call, admitted before any allocation sized by the
    // data: the new columns and the id columns at the host's widths, the
    // aggregates with their states, and the placement of the rows.
    let value_width: u64 = (0..v_count)
        .map(|v| match values {
            Values::Columns(_) => cell_bytes(ColumnKind::of(&cols.keys[1 + v].ty)),
            Values::Aggregates(_) => cell_bytes(ColumnKind::of(&entry_types[v].ty)),
        })
        .sum();
    let (cell_states, row_states) = match values {
        Values::Columns(_) => (0, 0),
        Values::Aggregates(entries) => {
            let exprs: Vec<&Logic> = entries.iter().map(|a| a.expr).collect();
            let cells = n_x.min((rows as u64).saturating_mul(n as u64));
            state_bytes(&exprs, n_x, cells, call.threads)
        }
    };
    let facts = NeedFacts {
        x_rows: x_rows as u64,
        rows: rows as u64,
        names: n as u64,
        value_width,
        id_width: by_kinds.iter().map(|&k| cell_bytes(k)).sum(),
        aggregates: matches!(values, Values::Aggregates(_)),
        threads: call.threads as u64,
        cell_states,
        row_states,
    };
    let need = need_of(&facts);
    let cells_count = (rows as u64).saturating_mul(new_columns);
    let memory_refusal = |memory| PivotRefusal::Memory {
        memory: Box::new(memory),
        cells: cells_count,
        rows: rows as u64,
        columns: new_columns,
        x_rows: x_rows as u64,
        names: n as u64,
        names_from: call.names_from.to_string(),
    };
    let memory =
        crate::memory::check("R8::pivot", &need, call.memory_limit).map_err(memory_refusal)?;
    // The message of the larger need of the two steps.
    let memory = match (budget.share(), memory) {
        (Some(a), Some(b)) => Some(if a.need.total() > b.need.total() {
            a
        } else {
            b
        }),
        (a, b) => b.or(a),
    };
    // Each row of `x` in its cell, in the form of the smaller memory.
    let (groups, first) = match by_groups {
        Some(g) => (g.ids, g.shown),
        None => (Vec::new(), Vec::new()),
    };
    let (index_bytes, by_name_bytes) = placement_bytes(&facts);
    let aggregates = matches!(values, Values::Aggregates(_));
    let placed = if index_bytes <= by_name_bytes {
        place_by_index(&names.of_row, groups, rows, n, aggregates)
    } else {
        place_by_name(&names.of_row, groups, rows, n, aggregates)
    }
    .map_err(memory_refusal)?;
    drop(names.of_row);
    let Placed {
        placement,
        absent,
        cells_absent,
        cells,
        repeated,
    } = placed;
    if let Some((repeated, a, b)) = repeated {
        // The first cell's group: the id columns at its first row.
        let group: Vec<(String, Shown)> = key_columns(x, x_def, &by_refs)
            .map(|k| {
                by.iter()
                    .enumerate()
                    .map(|(i, c)| (c.clone(), k.shown_cell(i, a as usize)))
                    .collect()
            })
            .unwrap_or_default();
        return Err(PivotRefusal::CellsRepeated {
            cells: repeated,
            names_from: call.names_from.to_string(),
            name: cols.shown_cell(0, a as usize),
            group,
            rows: (a, b),
            value: value_columns[0].to_string(),
        }
        .into());
    }
    // The result's columns, their types, and their metadata.
    let is_by = |name: &str| by.iter().any(|b| b == name);
    let mut b = TableMetadata::builder(by.len() + new_names.len());
    let mut columns: Vec<PivotedColumn> = Vec::with_capacity(by.len() + new_names.len());
    let mut types: Vec<Option<FieldType>> = Vec::with_capacity(by.len() + new_names.len());
    for (name, &i) in by.iter().zip(&by_at) {
        let (ty, mut facts) = input.column_named(i, name);
        facts.of = facts.of.filter(|o| is_by(o));
        types.push(ty.clone());
        b.push(ty, facts);
        columns.push(PivotedColumn {
            name: name.clone(),
            source: Source::By(i),
        });
    }
    let mut changes: Vec<TypeChange> = Vec::new();
    let mut fill_changes: Vec<crate::validate::Change> = Vec::new();
    let mut cache = RuleCache::default();
    // Whether the aggregate of no rows of each entry is a value: a count or a
    // sum, which a cell that no row gives takes in the entry's type.
    let counted: Vec<bool> = match values {
        Values::Columns(_) => Vec::new(),
        Values::Aggregates(entries) => entries.iter().map(|a| counts(a.expr)).collect(),
    };
    for (name, v, j) in &new_names {
        let (ty, kind, unit, description, sensitive, source) = match values {
            Values::Columns(_) => {
                let key = &cols.keys[1 + v];
                let (ty, facts) = input.column_named(key.at, &key.name);
                (
                    ty,
                    ColumnKind::of(&key.ty),
                    facts.unit,
                    facts.description,
                    facts.sensitive,
                    Source::Value {
                        column: key.at,
                        name: *j,
                    },
                )
            }
            Values::Aggregates(_) => {
                let ComputedType {
                    ty,
                    unit,
                    sensitive,
                } = &entry_types[*v];
                (
                    Some(ty.clone()),
                    ColumnKind::of(ty),
                    unit.clone(),
                    None,
                    *sensitive,
                    Source::Aggregate {
                        entry: *v,
                        name: *j,
                    },
                )
            }
        };
        // `fill`, which the type admits, with the changes of its storage, or
        // the optional form where a cell has no row.
        if let Some(f) = fill
            && let Some(t) = required(ty.as_ref(), kind)
        {
            let checked = check_field_access(f, &t, lookup, &mut cache, Options::default());
            if let Some(e) = checked.errors.first() {
                return Err(PivotRefusal::Fill {
                    column: name.clone(),
                    ty: Box::new(t),
                    why: e.message.clone(),
                    found: e.found.clone(),
                    sensitive: has_sensitive,
                }
                .into());
            }
            for mut c in checked.changes {
                c.path = format!("/fill{}", c.path);
                c.segments
                    .insert(0, crate::problem::Segment::Field("fill".to_string()));
                if !fill_changes.contains(&c) {
                    fill_changes.push(c);
                }
            }
        }
        let ty = if absent[*j] && fill.is_none() && !counted.get(*v).copied().unwrap_or(false) {
            let to = optional(ty.clone());
            if to != ty
                && let Some(to) = &to
            {
                let from = ty
                    .clone()
                    .or_else(|| kind.and_then(ColumnKind::default_type));
                if let Some(from) = from {
                    changes.push(TypeChange {
                        column: name.clone(),
                        value: values.name(*v).to_string(),
                        from,
                        to: to.clone(),
                    });
                }
            }
            to
        } else {
            ty
        };
        types.push(ty.clone());
        b.push(
            ty,
            ColumnFacts {
                unit,
                description: Some(described(
                    description.as_deref(),
                    call.names_from,
                    &names.labels[*j],
                )),
                of: None,
                source_name: None,
                sensitive,
            },
        );
        columns.push(PivotedColumn {
            name: name.clone(),
            source,
        });
    }
    // The cell that `fill`, checked against every new column's type above,
    // gives each value column: the code of its level for a factor's column.
    let fills: Vec<(usize, columns::ValueFill)> = match fill {
        Some(f) => (0..value_columns.len())
            .map(|v| {
                (
                    cols.keys[1 + v].at,
                    columns::value_fill(f, cols.levels(1 + v)),
                )
            })
            .collect(),
        None => Vec::new(),
    };
    // The rules of `x` that read the id columns alone.
    let all = x_meta.rules_with_type(x_def);
    // An id column that is unique in `x` is so in the result, which holds a row for each
    // combination of the id columns.
    let unique: Vec<bool> = (by.iter().zip(&by_at))
        .map(|(name, &i)| input.is_unique(i, name))
        .collect();
    let meta = match unique.contains(&true) {
        true => b.finish().with_unique(|k| unique.get(k) == Some(&true)),
        false => b.finish(),
    };
    let (meta, dropped) = meta.with_rules(all.clone()).split_rules(is_by);
    let rule_ids = all
        .iter()
        .map(|r| r.id.as_ref().map(|n| n.as_str().to_string()))
        .collect();
    clock.lap("place");
    let by_default = by_default.then(|| PivotByDefault {
        function: "R8::pivot".to_string(),
        by: by.clone(),
        names_from: call.names_from.to_string(),
        values_from: value_columns.iter().map(|v| v.to_string()).collect(),
        aggregates: matches!(values, Values::Aggregates(_)),
        rows: rows as u64,
        x_rows: x_rows as u64,
    });
    let pivoted = Pivoted {
        x_rows,
        rows,
        names: names.labels,
        first,
        placement,
        absent,
        cells_absent,
        columns,
        fill: fill.is_some(),
        fill_changes,
        cells,
        meta,
        rules: RulesDropped::of("R8::pivot", &all, dropped, Lacking::Result),
        types: PivotTypes {
            function: "R8::pivot".to_string(),
            changes,
            aggregates: matches!(values, Values::Aggregates(_)),
            sensitive: has_sensitive,
        },
        by_default,
        memory,
        fills,
    };
    Ok(Checked {
        cols,
        pivoted,
        by,
        types,
        reads,
        rule_ids,
    })
}

#[cfg(test)]
mod tests;
