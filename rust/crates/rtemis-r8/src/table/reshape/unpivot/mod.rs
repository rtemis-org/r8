//! The long form of a table, `r8unpivot()` in R: the columns of each group
//! stacked into one value column, beside a names column that names the
//! stacked column of each row, and every other column repeated.
//!
//! [`unpivot()`] checks the call and the stacked columns' types, and gives the
//! rows of the result as rows of the long form, the source of each column,
//! the names column's levels, and the result's type, metadata, and rules; the
//! host writes the cells with the [`super::kernel`] functions. The long form
//! holds a row for each row `i` of `x` and each stacked column `j` of a
//! group, in the order of `columns`, in the order of rows that the call
//! states ([`RowOrder`]): row-major, the default, where each row of `x` gives
//! its `k` rows together, so that the row `i * k + j` holds `(i, j)`; or
//! column-major, where each stacked position gives its `n` rows together, so
//! that the row `j * n + i` holds `(i, j)`. Column-major order is the
//! row-major result sorted stably by the names column; both orders hold the
//! same rows, the same columns, and the same type.
//!
//! The stacked columns of a group have one kind, one unit, one zone, and, for
//! factors, one set of levels in one order; unordered factors of
//! `type_factor_open()` whose levels differ take their levels combined, in the
//! order of the columns. Columns of one kind whose constraints differ give
//! the union of their types ([`crate::table::join::union()`]), which the
//! message `unpivot_types` lists ([`types`]).
//!
//! The result marks no column `unique`: a row of `x` gives one row for each stacked
//! column. The message `unique_not_kept` names the unique columns of `x`
//! ([`UniqueNotKept`]).
//!
//! [`dry_run()`] describes the result from the call and the types, and
//! [`explain()`] gives its plan; both read the stacked columns only to count
//! the rows that `drop_missing` drops. [`traced()`] gives the result with the
//! times of its stages ([`plan`]).

pub mod dry_run;
mod materialize;
pub mod plan;
mod refusal;
pub mod types;
mod unique_not_kept;

pub use dry_run::{Change, ChangedColumn, KeptRule, UnpivotChanges};
pub use plan::PlanCall;
pub use refusal::UnpivotRefusal;
pub use types::{TypeChange, UnpivotTypes};
pub use unique_not_kept::UniqueNotKept;

use std::sync::atomic::Ordering;

use crate::access::{Access, ColumnFacts};
use crate::diagnostic::rules_dropped::{Lacking, RulesDropped};
use crate::ir::{FieldType, TableDef};
use crate::memory::{MemoryRefusal, try_reserve, try_with_capacity};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name_index::{Found, NameIndex, earlier};
use crate::plan::Plan;
use crate::plan::trace::{Clock, Stamps};
use crate::progress::tick_block;
use crate::rules::calc::KeyError;
use crate::rules::key_cells::{
    KeyCells, KeyColumns, KeysNotRead, NamedKeyColumns, key_columns_named,
};
use crate::rules::parallel::over_rows;
use crate::table::input::Input;
use crate::table::join::{MAX_ROWS, union};

use super::kernel::Layout;

/// The rows of `x` between two checks of the cancel flag and two ticks of
/// progress.
const BLOCK: usize = 4096;

/// The name of the value column of one group without `values_to`.
pub const VALUE: &str = "value";

/// A call of an unpivot: the stacked columns, the names of the new columns,
/// the labels of the stacked columns, whether rows of missing values are
/// dropped, the order of the rows, and the threads.
#[derive(Debug, Clone, Copy)]
pub struct Unpivot<'c> {
    /// The stacked columns: one group, or several.
    pub columns: Columns<'c>,
    /// The name of the names column.
    pub names_to: &'c str,
    /// The name of the value column of one group, `None` for [`VALUE`]; a list
    /// of groups names its value columns.
    pub values_to: Option<&'c str>,
    /// The levels of the names column, one for each stacked column of a
    /// group, in order; `None` for the names of the stacked columns of one
    /// group.
    pub labels: Option<&'c [&'c str]>,
    /// Drops the rows whose value cells are all missing.
    pub drop_missing: bool,
    /// The order of the rows of the result.
    pub row_order: RowOrder,
    /// The bytes that the call may allocate: the setting `memory_limit`.
    pub memory_limit: crate::memory::MemoryLimit,
    /// The threads that the work may use.
    pub threads: usize,
}

/// The order of the rows of the long form, the cells of the block of `n` rows
/// of `x` by `k` stacked positions enumerated row by row or column by column.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum RowOrder {
    /// Each row of `x` gives its `k` rows together, in the order of the
    /// stacked columns: the row `i * k + j` holds `(i, j)`.
    #[default]
    RowMajor,
    /// Each stacked position gives its `n` rows together, in the order of the
    /// rows of `x`: the row `j * n + i` holds `(i, j)`. The result is the
    /// row-major result sorted stably by the names column.
    ColumnMajor,
}

impl RowOrder {
    /// Every order, in the order of the host's choices.
    pub const ALL: [RowOrder; 2] = [RowOrder::RowMajor, RowOrder::ColumnMajor];

    /// The order's name in a call: `"row_major"` or `"column_major"`.
    pub const fn name(self) -> &'static str {
        match self {
            RowOrder::RowMajor => "row_major",
            RowOrder::ColumnMajor => "column_major",
        }
    }

    /// The order that `name` names, or `None`.
    pub fn from_name(name: &str) -> Option<RowOrder> {
        RowOrder::ALL.into_iter().find(|o| o.name() == name)
    }

    /// The rows of a result in this order as places of the long form of `n`
    /// rows of `x` by `k` positions: every place, or the kept places `kept`,
    /// numbered in this order ([`Unpivoted::kept`]).
    pub fn layout(self, n: usize, k: usize, kept: Option<&[u32]>) -> Layout<'_> {
        match (self, kept) {
            (RowOrder::RowMajor, None) => Layout::RowMajor { n, k },
            (RowOrder::RowMajor, Some(at)) => Layout::RowMajorAt { k, at },
            (RowOrder::ColumnMajor, None) => Layout::ColumnMajor { n, k },
            (RowOrder::ColumnMajor, Some(at)) => Layout::ColumnMajorAt { n, at },
        }
    }
}

/// The stacked columns of an unpivot.
#[derive(Debug, Clone, Copy)]
pub enum Columns<'c> {
    /// One group of columns, by name, stacked into one value column.
    One(&'c [&'c str]),
    /// Several groups, each the entry of a list, of one length, each stacked
    /// into the value column of its entry's name, the stacked column `j` of
    /// each group in one row.
    Groups(&'c [Group<'c>]),
}

/// A group of stacked columns of a list: its value column's name and its
/// columns, by name.
#[derive(Debug, Clone, Copy)]
pub struct Group<'c> {
    /// The name of its value column.
    pub name: &'c str,
    /// Its columns, by name.
    pub columns: &'c [&'c str],
}

/// The result of an unpivot: its rows, as rows of the long form, its columns,
/// the levels of its names column, and its type, metadata, and rules.
#[derive(Debug, Clone, PartialEq)]
pub struct Unpivoted {
    /// The rows of `x`.
    pub x_rows: usize,
    /// The stacked columns of each group.
    pub k: usize,
    /// The rows of the result.
    pub rows: usize,
    /// The order of the rows of the result.
    pub row_order: RowOrder,
    /// The rows of the long form that the result holds, where `drop_missing`
    /// drops rows, in order, each by its number in the order of the result:
    /// `i * k + j` in row-major order and `j * n + i` in column-major order,
    /// for the row `i` of `x`, of `n`, and the stacked column `j`; `None`
    /// where the result holds every row of the long form.
    pub kept: Option<Vec<u32>>,
    /// The columns of the result, in order: those of `x` outside `columns`,
    /// in the order of `x`, the names column, then the value columns.
    pub columns: Vec<UnpivotedColumn>,
    /// The levels of the names column, in order: the row of the stacked
    /// column `j` holds the code `j + 1`.
    pub levels: Vec<String>,
    /// The metadata of the result's columns, a raven's, with the rules of `x`
    /// that it keeps.
    pub meta: TableMetadata,
    /// The rules of `x` that the result leaves, for the message
    /// `rules_dropped`.
    pub rules: RulesDropped,
    /// The stacked columns whose types the value columns widen, for the
    /// message `unpivot_types`.
    pub types: UnpivotTypes,
    /// The columns of `x` whose mark `unique` the result leaves, for the message
    /// `unique_not_kept`.
    pub unique: UniqueNotKept,
    /// The memory of a call that needs more than half its limit, for the
    /// message `memory_share`.
    pub memory: Option<crate::memory::MemoryShare>,
}

impl Unpivoted {
    /// The rows of the result as places of the long form, which the kernels
    /// of [`super::kernel`] write.
    pub fn layout(&self) -> Layout<'_> {
        self.row_order
            .layout(self.x_rows, self.k, self.kept.as_deref())
    }
}

/// A column of the result: its name and the source of its cells.
#[derive(Debug, Clone, PartialEq)]
pub struct UnpivotedColumn {
    /// The column's name.
    pub name: String,
    /// Where its cells come from.
    pub source: Source,
}

/// Where the cells of a column of the result come from.
#[derive(Debug, Clone, PartialEq)]
pub enum Source {
    /// The column of `x` at this place, each row repeated once for each
    /// stacked column ([`super::kernel::repeat()`]).
    Repeated(usize),
    /// The names column: the code of each row's stacked column
    /// ([`super::kernel::names()`]).
    Names,
    /// A value column: the cells of its stacked columns
    /// ([`super::kernel::values()`]).
    Values(Values),
}

/// The stacked columns of a value column.
#[derive(Debug, Clone, PartialEq)]
pub struct Values {
    /// The places of the stacked columns among the columns of `x`, in the
    /// order of `columns`.
    pub columns: Vec<usize>,
    /// The levels of a value column of factors whose levels differ, and the
    /// map of each stacked column's codes to them; `None` where the stacked
    /// columns' cells are the value column's as they are.
    pub recode: Option<Recode>,
}

/// The levels of a value column of factors of `type_factor_open()` whose
/// levels differ: those of each stacked column in turn, each once, in order
/// of appearance, as `c()` of factors combines them in R.
#[derive(Debug, Clone, PartialEq)]
pub struct Recode {
    /// The value column's levels.
    pub levels: Vec<String>,
    /// For each stacked column, the code in `levels` of each of its codes,
    /// from 1 ([`super::kernel::recode()`]).
    pub maps: Vec<Vec<i32>>,
}

/// The unpivot of the valid value `x` of the table `x_def` that `call`
/// states, or the refusal of the call.
pub fn unpivot<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    call: &Unpivot<'_>,
) -> Result<Unpivoted, UnpivotRefusal> {
    unpivoted(x, x_def, call, &mut (), |_, _| ()).map(|(u, ())| u)
}

/// The description of the result that [`unpivot()`] gives, without its
/// cells, or the refusal of the call: the same checks, and a count of the
/// rows that `drop_missing` keeps. The types are in the notation of `s`.
pub fn dry_run<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    call: &Unpivot<'_>,
    s: &dyn crate::problem::Syntax,
) -> Result<UnpivotChanges, UnpivotRefusal> {
    let c = check(x, x_def, call, &mut ())?;
    let rows = rows_after(&c, call)?;
    Ok(dry_run::describe(&c, x, x_def, rows, s))
}

/// The plan of the unpivot that [`unpivot()`] gives, every node `pending`,
/// or the refusal of the call: the same checks, and a count of the rows that
/// `drop_missing` keeps.
pub fn explain<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    call: &Unpivot<'_>,
    info: &PlanCall<'_>,
) -> Result<Plan, UnpivotRefusal> {
    let c = check(x, x_def, call, &mut ())?;
    let rows = rows_after(&c, call)?;
    Ok(plan::plan_of(&plan::Facts::of(&c, rows), call, info))
}

/// The result of a traced unpivot, [`traced()`].
#[derive(Debug)]
pub struct Traced {
    /// The result and its plan, or the refusal.
    pub result: Result<(Unpivoted, Plan), UnpivotRefusal>,
    /// The times of the stages of the core; [`plan::failed_plan()`] reads
    /// them for a refusal, and [`crate::plan::trace::stamp_core()`] records
    /// them.
    pub stamps: Stamps,
}

/// The unpivot that [`unpivot()`] gives, with the times of its stages, for a
/// collector of plans.
pub fn traced<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    call: &Unpivot<'_>,
    info: &PlanCall<'_>,
) -> Traced {
    let mut stamps = Stamps::now();
    let out = unpivoted(x, x_def, call, &mut stamps, plan::Facts::of);
    stamps.left = Some(std::time::Instant::now());
    Traced {
        result: out.map(|(u, facts)| (u, plan::plan_of(&facts, call, info))),
        stamps,
    }
}

/// The rows of the result of the checked call `c`: those of the long form,
/// or, with `drop_missing`, those that hold a cell of a value column, counted.
fn rows_after<'a, A: Access<'a>>(
    c: &Checked<'a, A>,
    call: &Unpivot<'_>,
) -> Result<usize, UnpivotRefusal> {
    if call.drop_missing {
        Ok(kept_parts::<Count, A>(&c.cols, c.groups, c.k, call.threads)
            .map_err(|memory| memory_refusal(memory, c))?
            .iter()
            .map(|p| p.count)
            .sum())
    } else {
        Ok(c.x_rows * c.k)
    }
}

/// The refusal `unpivot_memory` of the checked call `c` that its memory
/// refuses: a need above the limit, or an allocation that the allocator
/// refused.
fn memory_refusal<'a, A>(memory: MemoryRefusal, c: &Checked<'a, A>) -> UnpivotRefusal {
    UnpivotRefusal::Memory {
        memory,
        rows: (c.x_rows as u64).saturating_mul(c.k as u64),
        x_rows: c.x_rows as u64,
    }
}

/// [`unpivot()`], whose `clock` records the end of each stage (`check`,
/// `unify`, and, with `drop_missing`, `keep`), with what `facts` takes of the
/// checked call and the rows of the result.
fn unpivoted<'a, A: Access<'a>, F>(
    x: A,
    x_def: &TableDef,
    call: &Unpivot<'_>,
    clock: &mut impl Clock,
    facts: impl FnOnce(&Checked<'a, A>, usize) -> F,
) -> Result<(Unpivoted, F), UnpivotRefusal> {
    let c = check(x, x_def, call, clock)?;
    let kept = if call.drop_missing {
        let kept = kept_rows(&c.cols, c.groups, c.k, call.row_order, call.threads)
            .map_err(|memory| memory_refusal(memory, &c))?;
        clock.lap("keep");
        kept
    } else {
        None
    };
    let rows = kept.as_ref().map_or(c.x_rows * c.k, Vec::len);
    let facts = facts(&c, rows);
    let u = Unpivoted {
        x_rows: c.x_rows,
        k: c.k,
        rows,
        row_order: call.row_order,
        kept,
        columns: c.columns,
        levels: c.levels,
        meta: c.meta,
        rules: c.rules,
        types: c.types,
        unique: c.unique,
        memory: c.memory,
    };
    Ok((u, facts))
}

/// An unpivot up to its rows: the call checked, the stacked columns, and the
/// result's columns, type, metadata, and rules, which follow from the call
/// and the table's types alone.
struct Checked<'a, A> {
    /// The stacked columns, the groups in order, each in the order of its
    /// columns.
    cols: KeyColumns<'a, A>,
    /// The groups.
    groups: usize,
    /// The stacked columns of each group.
    k: usize,
    /// The rows of `x`.
    x_rows: usize,
    /// The result's columns.
    columns: Vec<UnpivotedColumn>,
    /// The levels of the names column.
    levels: Vec<String>,
    /// The result's metadata.
    meta: TableMetadata,
    /// The rules that the result leaves.
    rules: RulesDropped,
    /// The types that the value columns widen.
    types: UnpivotTypes,
    /// The columns of `x` that are unique.
    unique: UniqueNotKept,
    /// The type of the names column.
    names_type: FieldType,
    /// The type of each value column, in the order of the groups; `None`
    /// for a kind without a type of its own.
    value_types: Vec<Option<FieldType>>,
    /// The ID of each rule of `x`, in order, `None` for a rule without one.
    rule_ids: Vec<Option<String>>,
    /// The memory of a call that needs more than half its limit.
    memory: Option<crate::memory::MemoryShare>,
}

/// A group of the call: the entry of a list that names it, and its columns.
type CallGroup<'c> = (Option<&'c str>, &'c [&'c str]);

/// The refusals of the arguments alone, and the groups of the call with the
/// stacked columns of each.
fn arguments<'c>(call: &Unpivot<'c>) -> Result<(Vec<CallGroup<'c>>, usize), UnpivotRefusal> {
    let name = |argument: &str, name: &str| {
        if crate::name::is_column_name(name) {
            Ok(())
        } else {
            Err(UnpivotRefusal::ColumnName {
                argument: argument.to_string(),
                name: name.to_string(),
            })
        }
    };
    let groups: Vec<CallGroup<'c>> = match call.columns {
        Columns::One(columns) => {
            if columns.is_empty() {
                return Err(UnpivotRefusal::ColumnsEmpty { entry: None });
            }
            vec![(None, columns)]
        }
        Columns::Groups(groups) => {
            if groups.is_empty() {
                return Err(UnpivotRefusal::ColumnsEmpty { entry: None });
            }
            if let Some(g) = groups.iter().find(|g| g.columns.is_empty()) {
                return Err(UnpivotRefusal::ColumnsEmpty {
                    entry: Some(g.name.to_string()),
                });
            }
            if call.values_to.is_some() {
                return Err(UnpivotRefusal::ValuesToEntries);
            }
            groups.iter().map(|g| (Some(g.name), g.columns)).collect()
        }
    };
    name("names_to", call.names_to)?;
    if let Some(v) = call.values_to {
        name("values_to", v)?;
    }
    for (entry, _) in &groups {
        if let Some(e) = entry {
            name("columns", e)?;
        }
    }
    let k = groups[0].1.len();
    if groups.iter().any(|(_, c)| c.len() != k) {
        return Err(UnpivotRefusal::EntryLengths {
            entries: groups
                .iter()
                .map(|(e, c)| (e.unwrap_or_default().to_string(), c.len() as u64))
                .collect(),
        });
    }
    // A column that `columns` names twice, in one group or in two.
    let mut seen: std::collections::HashMap<&str, Option<&str>> = Default::default();
    for (entry, columns) in &groups {
        for c in *columns {
            if let Some(first) = seen.insert(c, *entry) {
                return Err(UnpivotRefusal::ColumnRepeated {
                    name: c.to_string(),
                    entries: first
                        .zip(*entry)
                        .map(|(a, b)| (a.to_string(), b.to_string())),
                });
            }
        }
    }
    match call.labels {
        None if matches!(call.columns, Columns::Groups(_)) => {
            return Err(UnpivotRefusal::LabelsRequired {
                entries: groups
                    .iter()
                    .map(|(e, c)| {
                        (
                            e.unwrap_or_default().to_string(),
                            c.iter().map(|n| n.to_string()).collect(),
                        )
                    })
                    .collect(),
            });
        }
        None => {}
        Some(labels) => {
            if labels.len() != k {
                return Err(UnpivotRefusal::LabelsLength {
                    labels: labels.len() as u64,
                    columns: k as u64,
                    entries: matches!(call.columns, Columns::Groups(_)),
                });
            }
            if let Some(i) = labels.iter().position(|l| l.is_empty()) {
                return Err(UnpivotRefusal::LabelEmpty { at: i as u64 });
            }
            let earlier = earlier(labels.len(), |i| labels[i]);
            if let Some(i) = earlier.iter().position(Option::is_some) {
                return Err(UnpivotRefusal::LabelsRepeated {
                    label: labels[i].to_string(),
                    at: i as u64,
                });
            }
        }
    }
    Ok((groups, k))
}

/// The refusal of stacked columns that do not read.
fn unread_refusal(e: KeysNotRead) -> UnpivotRefusal {
    match e {
        KeysNotRead::Key(KeyError::Unknown { name, columns }) => UnpivotRefusal::ColumnUnknown {
            nearest: crate::name::nearest_column(&name, columns.iter().map(String::as_str))
                .map(str::to_string),
            name,
        },
        KeysNotRead::Key(KeyError::Unread { name, why }) => {
            UnpivotRefusal::ColumnUnread { name, why }
        }
        KeysNotRead::Key(KeyError::Repeated { name, .. }) => UnpivotRefusal::ColumnRepeated {
            name,
            entries: None,
        },
        KeysNotRead::Table(why) => UnpivotRefusal::TableUnread { why },
    }
}

/// The type `t` of a column of the kind `kind` in the form that admits no
/// missing cell; `None` for the default of the kind stands for its type.
fn required(t: Option<FieldType>, kind: ColumnKind) -> Option<FieldType> {
    t.or_else(|| kind.default_type())
        .map(|t| t.split_missing().0.into_owned())
}

/// The type `t` without its option.
fn inner(t: &FieldType) -> &FieldType {
    match t {
        FieldType::Option { inner } => inner,
        other => other,
    }
}

/// Whether the items `items` hold one value: [`parts()`] of one part, without
/// its allocation.
fn one_part<T: PartialEq>(items: &[(T, &str)]) -> bool {
    items.windows(2).all(|w| w[0].0 == w[1].0)
}

/// The parts of the items `items`, each with the names that hold it, in the
/// order of the first name of each.
fn parts<T: PartialEq + Clone>(items: &[(T, &str)]) -> Vec<(T, Vec<String>)> {
    let mut out: Vec<(T, Vec<String>)> = Vec::new();
    for (t, name) in items {
        match out.iter_mut().find(|(u, _)| u == t) {
            Some((_, names)) => names.push(name.to_string()),
            None => out.push((t.clone(), vec![name.to_string()])),
        }
    }
    out
}

/// The unpivot of `call` up to its rows.
fn check<'a, A: Access<'a>>(
    x: A,
    x_def: &TableDef,
    call: &Unpivot<'_>,
    clock: &mut impl Clock,
) -> Result<Checked<'a, A>, UnpivotRefusal> {
    let (groups, k) = arguments(call)?;
    clock.lap("check");
    let flat: Vec<&str> = groups.iter().flat_map(|(_, c)| c.iter().copied()).collect();
    let NamedKeyColumns {
        columns: cols,
        names: x_names,
    } = key_columns_named(x, x_def, &flat).map_err(unread_refusal)?;
    let x_rows = cols.rows;
    let rows = x_rows as u64 * k as u64;
    if rows > MAX_ROWS {
        return Err(UnpivotRefusal::Rows { rows });
    }
    // The names of the result: the repeated columns, the names column, and
    // the value columns.
    let mut stacked = vec![false; x_names.len()];
    for c in &cols.keys {
        stacked[c.at] = true;
    }
    let repeated: Vec<usize> = (0..x_names.len()).filter(|&i| !stacked[i]).collect();
    let value_names: Vec<&str> = match call.columns {
        Columns::One(_) => vec![call.values_to.unwrap_or(VALUE)],
        Columns::Groups(gs) => gs.iter().map(|g| g.name).collect(),
    };
    let names: Vec<&str> = repeated
        .iter()
        .map(|&i| &*x_names[i])
        .chain(std::iter::once(call.names_to))
        .chain(value_names.iter().copied())
        .collect();
    let mut twice: Vec<String> = Vec::new();
    let mut reported = vec![false; names.len()];
    for (n, e) in names.iter().zip(earlier(names.len(), |i| names[i])) {
        if let Some(first) = e
            && !std::mem::replace(&mut reported[first], true)
        {
            twice.push(n.to_string());
        }
    }
    if !twice.is_empty() {
        return Err(UnpivotRefusal::Names { names: twice });
    }
    let levels: Vec<String> = match call.labels {
        Some(labels) => labels.iter().map(|l| l.to_string()).collect(),
        None => groups[0].1.iter().map(|n| n.to_string()).collect(),
    };
    let x_meta = &cols.meta;
    let input = Input::new(x_def, x_meta, &x_names);
    let repeated_names = NameIndex::new(repeated.len());
    let is_repeated = |n: &str| repeated_names.find(n, |j| &x_names[repeated[j]]) != Found::Absent;
    // The host's columns, read for the zones of date-times.
    let mut table: Option<crate::access::Table<'a, A>> = None;
    let one_required = call.drop_missing && groups.len() == 1;
    let mut b = TableMetadata::builder(repeated.len() + 1 + groups.len());
    let mut columns: Vec<UnpivotedColumn> = Vec::with_capacity(repeated.len() + 1 + groups.len());
    for &i in &repeated {
        let (ty, mut facts) = input.column(i);
        facts.of = facts.of.filter(|o| is_repeated(o));
        b.push(ty, facts);
        columns.push(UnpivotedColumn {
            name: x_names[i].to_string(),
            source: Source::Repeated(i),
        });
    }
    let names_type = FieldType::Factor {
        levels: levels.iter().map(|l| l.as_str().into()).collect(),
        ordered: false,
        missing: false,
    };
    b.push(Some(names_type.clone()), ColumnFacts::default());
    columns.push(UnpivotedColumn {
        name: call.names_to.to_string(),
        source: Source::Names,
    });
    let mut changes: Vec<TypeChange> = Vec::new();
    let mut value_types: Vec<Option<FieldType>> = Vec::with_capacity(groups.len());
    for (g, (entry, group)) in groups.iter().enumerate() {
        let entry = entry.map(str::to_string);
        let keys = &cols.keys[g * k..(g + 1) * k];
        // The columns that the type of the table declares, for a refusal.
        let declared = || -> Vec<String> {
            let is_declared = |n: &&&str| x_def.columns.iter().any(|c| c.name.as_str() == **n);
            group
                .iter()
                .filter(is_declared)
                .map(ToString::to_string)
                .collect()
        };
        // One kind.
        let mut kinds: Vec<(ColumnKind, &str)> = Vec::with_capacity(k);
        for c in keys {
            let kind = ColumnKind::of(&c.ty).ok_or_else(|| UnpivotRefusal::ColumnType {
                name: c.name.clone(),
                ty: Box::new(c.ty.clone()),
            })?;
            kinds.push((kind, &c.name));
        }
        if !one_part(&kinds) {
            // The type of the first column of doubles, which every integer
            // converts to.
            let to = kinds
                .iter()
                .position(|(k, _)| *k == ColumnKind::Double)
                .map_or(&keys[0].ty, |i| &keys[i].ty);
            return Err(UnpivotRefusal::Kinds {
                entry,
                declared: declared(),
                kinds: parts(&kinds),
                to: Box::new(to.clone()),
            });
        }
        let kind = kinds[0].0;
        let inputs: Vec<(Option<FieldType>, ColumnFacts)> =
            keys.iter().map(|c| input.column(c.at)).collect();
        // One unit.
        let units: Vec<(Option<String>, &str)> = inputs
            .iter()
            .zip(*group)
            .map(|((_, f), n)| (f.unit.clone(), *n))
            .collect();
        if !one_part(&units) {
            return Err(UnpivotRefusal::Units {
                entry,
                declared: declared(),
                units: parts(&units),
            });
        }
        // One zone.
        if kind == ColumnKind::DateTime {
            if table.is_none() {
                table = Some(
                    x.table(&x_def.columns, x_def.open)
                        .map_err(|f| UnpivotRefusal::TableUnread { why: f.into() })?,
                );
            }
            let t = table.as_ref().expect("the table, read above");
            let zones: Vec<(Option<String>, &str)> = keys
                .iter()
                .map(|c| {
                    let host = t.columns.get(c.at).and_then(|(_, a)| a.datetime_zone());
                    let zone = match host {
                        Some(z) => z.name().map(str::to_string),
                        None => match inner(&c.ty) {
                            FieldType::Posixct { zone, .. } => zone.as_deref().map(str::to_string),
                            _ => None,
                        },
                    };
                    (zone, c.name.as_str())
                })
                .collect();
            if !one_part(&zones) {
                return Err(UnpivotRefusal::Zones {
                    entry,
                    declared: declared(),
                    zones: parts(&zones),
                    missing: (keys.iter()).any(|c| matches!(c.ty, FieldType::Option { .. })),
                });
            }
        }
        // One set of levels, or the levels of open factors combined.
        let mut recode = None;
        if let ColumnKind::Factor { ordered } = kind {
            let levels_of = |j: usize| -> Vec<String> {
                match keys[j].ty.factor_parts() {
                    Some((Some(levels), _)) => levels.iter().map(|l| l.to_string()).collect(),
                    _ => cols
                        .levels(g * k + j)
                        .unwrap_or_default()
                        .iter()
                        .map(|l| l.to_string())
                        .collect(),
                }
            };
            let all: Vec<Vec<String>> = (0..k).map(levels_of).collect();
            if let Some(j) = (1..k).find(|&j| all[j] != all[0]) {
                let open = keys
                    .iter()
                    .all(|c| matches!(c.ty, FieldType::FactorOpen { .. }));
                if ordered || !open {
                    return Err(UnpivotRefusal::Levels {
                        entry,
                        declared: !declared().is_empty(),
                        column: keys[j].name.clone(),
                        levels: all[j].clone(),
                        sensitive: keys[j].sensitive || keys[0].sensitive,
                        ordered,
                        columns: group.iter().map(|n| n.to_string()).collect(),
                        to: Box::new(keys[0].ty.clone()),
                    });
                }
                recode = Some(combined(&all));
            }
        }
        // The union of the types, and its facts.
        let union_ty = inputs
            .iter()
            .map(|(t, _)| t.clone())
            .reduce(union)
            .flatten();
        let ty = if one_required {
            required(union_ty, kind)
        } else {
            union_ty
        };
        let value = value_names[g];
        let shown = |t: Option<FieldType>| t.or_else(|| kind.default_type());
        value_types.push(shown(ty.clone()));
        for (((from, _), name), key) in inputs.iter().zip(*group).zip(keys) {
            let compared = if one_required {
                required(from.clone(), kind)
            } else {
                from.clone()
            };
            if let (Some(f), Some(to)) = (shown(from.clone()), shown(ty.clone()))
                && shown(compared) != Some(to.clone())
            {
                changes.push(TypeChange {
                    column: name.to_string(),
                    value: value.to_string(),
                    from: f,
                    to,
                    sensitive: key.sensitive,
                });
            }
        }
        let shared = |f: &dyn Fn(&ColumnFacts) -> &Option<String>| -> Option<String> {
            let first = f(&inputs[0].1).clone()?;
            inputs
                .iter()
                .all(|(_, c)| f(c).as_deref() == Some(first.as_str()))
                .then_some(first)
        };
        let facts = ColumnFacts {
            unit: inputs[0].1.unit.clone(),
            description: shared(&|c| &c.description),
            of: shared(&|c| &c.of).filter(|o| is_repeated(o)),
            source_name: None,
            sensitive: inputs.iter().any(|(_, f)| f.sensitive),
        };
        b.push(ty, facts);
        columns.push(UnpivotedColumn {
            name: value.to_string(),
            source: Source::Values(Values {
                columns: keys.iter().map(|c| c.at).collect(),
                recode,
            }),
        });
    }
    // The memory of the call, admitted before the rows of the long form are
    // allocated: the repeated columns, the names column, and the value
    // columns at the host's widths, for each row of the long form, and the
    // rows that `drop_missing` keeps, 4 bytes a row of the long form in the
    // rows of the ranges of `x` and 4 in the rows that they join into.
    let width = |t: Option<&FieldType>| crate::memory::cell_bytes(t.and_then(ColumnKind::of));
    let widths: u64 = repeated
        .iter()
        .map(|&i| width(input.column(i).0.as_ref()))
        .chain(std::iter::once(4))
        .chain(value_types.iter().map(|t| width(t.as_ref())))
        .sum();
    let mut need = crate::memory::Need::default()
        .part("the result's columns", crate::memory::bytes(rows, widths));
    if call.drop_missing {
        need = need.part(KEPT, crate::memory::bytes(rows, 8));
    }
    let memory =
        crate::memory::check("R8::unpivot", &need, call.memory_limit).map_err(|memory| {
            UnpivotRefusal::Memory {
                memory,
                rows,
                x_rows: x_rows as u64,
            }
        })?;
    // The rules of `x` that read the repeated columns alone.
    let all = x_meta.rules_with_type(x_def);
    let (meta, dropped) = b
        .finish()
        .with_rules(all.clone())
        .split_rules(|n| is_repeated(n));
    let rule_ids = all
        .iter()
        .map(|r| r.id.as_ref().map(|n| n.as_str().to_string()))
        .collect();
    clock.lap("unify");
    Ok(Checked {
        groups: groups.len(),
        k,
        x_rows,
        columns,
        levels,
        meta,
        rules: RulesDropped::of("R8::unpivot", &all, dropped, Lacking::Result),
        types: UnpivotTypes {
            function: "R8::unpivot".to_string(),
            changes,
        },
        unique: UniqueNotKept {
            function: "R8::unpivot".to_string(),
            columns: (input.unique().iter())
                .map(|&i| x_names[i].to_string())
                .collect(),
        },
        names_type,
        value_types,
        rule_ids,
        cols,
        memory,
    })
}

/// The levels of factors `levels`, combined: those of each in turn, each
/// once, in order of appearance, and the map of each factor's codes to them.
fn combined(levels: &[Vec<String>]) -> Recode {
    let mut out: Vec<String> = Vec::new();
    let mut index: std::collections::HashMap<&str, i32> = Default::default();
    for l in levels.iter().flatten() {
        if !index.contains_key(l.as_str()) {
            index.insert(l, out.len() as i32 + 1);
            out.push(l.clone());
        }
    }
    let maps = levels
        .iter()
        .map(|ls| ls.iter().map(|l| index[l.as_str()]).collect())
        .collect();
    Recode { levels: out, maps }
}

/// Where a scan of the rows of the long form puts the rows that hold a cell
/// of a value column: their numbers in row-major order ([`ByRow`]), their
/// numbers in column-major order, by position ([`ByPosition`]), or their count
/// ([`Count`]).
trait Take: Send + Sized {
    /// The empty scan of a long form of `n` rows of `x` by `k` positions,
    /// with room for the rows of a range of `range` rows of `x`, reserved by
    /// `try_reserve_exact()`: [`MemoryRefusal::Failed`] of [`KEPT`] where the
    /// allocator refuses.
    fn new(n: usize, k: usize, range: usize) -> Result<Self, MemoryRefusal>;
    /// Takes the rows that `present` marks, `b` consecutive rows of `x` from
    /// `first` by `k` positions, `present[i * k + j]` for the row `first + i`,
    /// through `buf`, of at least `present.len()` elements.
    fn take(&mut self, present: &[bool], first: usize, buf: &mut [u32]);
}

/// The numbers `i * k + j` of the kept rows, in row-major order.
struct ByRow {
    /// The stacked positions.
    k: usize,
    /// The numbers, ascending.
    rows: Vec<u32>,
}

impl Take for ByRow {
    fn new(_: usize, k: usize, range: usize) -> Result<Self, MemoryRefusal> {
        Ok(ByRow {
            k,
            rows: try_with_capacity(range.saturating_mul(k), KEPT)?,
        })
    }

    #[inline]
    fn take(&mut self, present: &[bool], first: usize, buf: &mut [u32]) {
        let len = compact(present.iter().copied(), first * self.k, buf);
        self.rows.extend_from_slice(&buf[..len]);
    }
}

/// The numbers `j * n + i` of the kept rows, in column-major order, by
/// position: the scan of a range of rows of `x` keeps each position's rows
/// apart, and the ranges join position by position ([`kept_rows()`]).
struct ByPosition {
    /// The rows of `x`.
    n: usize,
    /// The numbers of each position, ascending.
    rows: Vec<Vec<u32>>,
}

impl Take for ByPosition {
    fn new(n: usize, k: usize, range: usize) -> Result<Self, MemoryRefusal> {
        let mut rows = Vec::with_capacity(k);
        for _ in 0..k {
            rows.push(try_with_capacity(range, KEPT)?);
        }
        Ok(ByPosition { n, rows })
    }

    #[inline]
    fn take(&mut self, present: &[bool], first: usize, buf: &mut [u32]) {
        let k = self.rows.len();
        for (j, rows) in self.rows.iter_mut().enumerate() {
            let marks = present[j..].iter().step_by(k).copied();
            let len = compact(marks, j * self.n + first, buf);
            rows.extend_from_slice(&buf[..len]);
        }
    }
}

/// The count of the rows that a scan keeps.
#[derive(Debug, Default, Clone, Copy)]
struct Count {
    /// The rows kept.
    count: usize,
}

impl Take for Count {
    fn new(_: usize, _: usize, _: usize) -> Result<Self, MemoryRefusal> {
        Ok(Count::default())
    }

    #[inline]
    fn take(&mut self, present: &[bool], _: usize, _: &mut [u32]) {
        self.count += present.iter().filter(|&&here| here).count();
    }
}

/// Writes to `buf` the numbers `first + p` of the marks `p` of `marks` that
/// hold, in order, and gives their count. Each number is written and
/// counted where it is marked, so that the compaction takes no branch on the
/// cells, whose missing cells fall at random.
#[inline(always)]
fn compact(marks: impl Iterator<Item = bool>, first: usize, buf: &mut [u32]) -> usize {
    let mut len = 0;
    for (p, here) in marks.enumerate() {
        buf[len] = (first + p) as u32;
        len += usize::from(here);
    }
    len
}

/// The part of the need of an unpivot with `drop_missing` that holds the rows
/// kept, and of the allocations that hold them.
pub(in crate::table) use crate::rules::KEPT;

/// The rows of the long form that hold a cell of a value column, in the order
/// `order`, each by its number in that order ([`Unpivoted::kept`]); `None`
/// where every row does. The stacked columns are `cols`, `groups` groups of
/// `k`. `NaN` is a missing cell. Each range of rows of `x` reserves room for
/// every row of its long form, and the ranges' rows join in one vector of the rows
/// kept, which a single range of row-major order gives as it is; each
/// reservation is by `try_reserve_exact()`, and a failure is
/// [`MemoryRefusal::Failed`] of [`KEPT`].
fn kept_rows<'a, A: Access<'a>>(
    cols: &KeyColumns<'a, A>,
    groups: usize,
    k: usize,
    order: RowOrder,
    threads: usize,
) -> Result<Option<Vec<u32>>, MemoryRefusal> {
    let all = cols.rows * k;
    match order {
        RowOrder::RowMajor => {
            let mut parts: Vec<ByRow> = kept_parts(cols, groups, k, threads)?;
            let total: usize = parts.iter().map(|p| p.rows.len()).sum();
            if total == all {
                return Ok(None);
            }
            if parts.len() == 1 {
                return Ok(parts.pop().map(|p| p.rows));
            }
            let mut out = try_with_capacity(total, KEPT)?;
            for p in parts {
                out.extend_from_slice(&p.rows);
            }
            Ok(Some(out))
        }
        RowOrder::ColumnMajor => {
            let parts: Vec<ByPosition> = kept_parts(cols, groups, k, threads)?;
            let total: usize = parts.iter().flat_map(|p| &p.rows).map(Vec::len).sum();
            if total == all {
                return Ok(None);
            }
            let mut out = Vec::new();
            try_reserve(&mut out, total, KEPT)?;
            for j in 0..k {
                for p in &parts {
                    out.extend_from_slice(&p.rows[j]);
                }
            }
            Ok(Some(out))
        }
    }
}

/// The marks of the long form that a block of a scan holds at most: the rows
/// of `x` of a block are [`BLOCK`], or fewer where `k` stacked columns would
/// take more marks, so that the buffers of each thread stay within a few
/// megabytes whatever the number of stacked columns.
const MARKS: usize = 1 << 16;

/// The rows of `x` of a block of a scan of `k` stacked columns: [`BLOCK`],
/// fewer where `BLOCK * k` exceeds [`MARKS`], and at least 64.
fn block_rows(k: usize) -> usize {
    (MARKS / k.max(1)).clamp(64, BLOCK)
}

/// Marks `present[i * k + j]` where `here` holds of the cell `i` of `x`, the
/// cells of a block of rows of the stacked column `j` of a group.
#[inline(always)]
fn mark<T>(present: &mut [bool], k: usize, j: usize, x: &[T], here: impl Fn(&T) -> bool) {
    for (i, v) in x.iter().enumerate() {
        present[i * k + j] |= here(v);
    }
}

/// The rows of the long form that hold a cell of a value column, in parts of
/// consecutive rows of `x`, in order: on the call's threads where every
/// stacked column is of numbers whose host holds an array, and on one thread
/// otherwise ([`kept_by_blocks()`]). Each block of rows of `x` is marked
/// column by column, then taken ([`Take::take()`]).
fn kept_parts<'a, K: Take, A: Access<'a>>(
    cols: &KeyColumns<'a, A>,
    groups: usize,
    k: usize,
    threads: usize,
) -> Result<Vec<K>, MemoryRefusal> {
    let n = cols.rows;
    let block = block_rows(k);
    /// The host's array of the cells of a stacked column of numbers.
    #[derive(Clone, Copy)]
    enum Numbers<'a> {
        Doubles(&'a [f64]),
        Integers(&'a [i32]),
    }
    let numbers: Option<Vec<Numbers<'a>>> = (0..groups * k)
        .map(|c| match ColumnKind::of(&cols.keys[c].ty) {
            Some(ColumnKind::Double) => cols.doubles(c).map(Numbers::Doubles),
            Some(ColumnKind::Integer) => cols.integers(c).map(Numbers::Integers),
            _ => None,
        })
        .collect();
    match numbers {
        Some(numbers) => over_rows(n, threads, |lo, hi, cancel| {
            let mut out = K::new(n, k, hi - lo)?;
            let mut present = vec![false; block * k];
            let mut buf = vec![0u32; block * k];
            for b0 in (lo..hi).step_by(block) {
                if cancel.load(Ordering::Relaxed) {
                    return Ok(out);
                }
                tick_block();
                let b1 = (b0 + block).min(hi);
                let present = &mut present[..(b1 - b0) * k];
                present.fill(false);
                for (c, col) in numbers.iter().enumerate() {
                    match *col {
                        Numbers::Doubles(x) => mark(present, k, c % k, &x[b0..b1], |v| !v.is_nan()),
                        Numbers::Integers(x) => {
                            mark(present, k, c % k, &x[b0..b1], |&v| v != i32::MIN)
                        }
                    }
                }
                out.take(present, b0, &mut buf);
            }
            Ok(out)
        })
        .into_iter()
        .collect(),
        None => Ok(vec![kept_by_blocks(cols, groups, k)?]),
    }
}

/// [`kept_parts()`] of stacked columns of any kind, read by blocks of rows on
/// one thread, as one part.
fn kept_by_blocks<'a, K: Take, A: Access<'a>>(
    cols: &KeyColumns<'a, A>,
    groups: usize,
    k: usize,
) -> Result<K, MemoryRefusal> {
    let n = cols.rows;
    let block = block_rows(k);
    let mut out = K::new(n, k, n)?;
    let mut present = vec![false; block * k];
    let mut buf = vec![0u32; block * k];
    for lo in (0..n).step_by(block) {
        tick_block();
        let hi = (lo + block).min(n);
        let present = &mut present[..(hi - lo) * k];
        present.fill(false);
        for g in 0..groups {
            for j in 0..k {
                let c = g * k + j;
                match cols.cells(c, lo, hi) {
                    KeyCells::Integers(x) => mark(present, k, j, x, |&v| v != i32::MIN),
                    KeyCells::Numbers(x) => mark(present, k, j, &x, |v| !v.is_nan()),
                    KeyCells::Logicals(x) => mark(present, k, j, &x, |&v| v <= 1),
                    KeyCells::Instants(x) => mark(present, k, j, &x, |&v| v != i64::MIN),
                    KeyCells::Texts(x) => mark(present, k, j, &x, Option::is_some),
                    KeyCells::Codes(x) => {
                        let levels = cols.levels(c).map_or(0, <[_]>::len) as i32;
                        mark(present, k, j, &x, |v| (1..=levels).contains(v))
                    }
                    KeyCells::Missing => {}
                }
            }
        }
        out.take(present, lo, &mut buf);
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn group<'c>(name: &'c str, columns: &'c [&'c str]) -> Group<'c> {
        Group { name, columns }
    }

    fn call<'c>(columns: Columns<'c>) -> Unpivot<'c> {
        Unpivot {
            columns,
            names_to: "name",
            values_to: None,
            labels: None,
            drop_missing: false,
            row_order: RowOrder::RowMajor,
            memory_limit: crate::memory::MemoryLimit::Available,
            threads: 1,
        }
    }

    #[test]
    fn the_arguments_refuse_before_a_cell_is_read() {
        let code = |c: &Unpivot<'_>| {
            use crate::diagnostic::Refusal;
            arguments(c).err().map(|r| r.code())
        };
        assert_eq!(
            code(&call(Columns::One(&[]))).as_deref(),
            Some("unpivot_columns_empty")
        );
        assert_eq!(
            code(&call(Columns::One(&["a", "b", "a"]))).as_deref(),
            Some("unpivot_column_repeated")
        );
        let gs = [group("sbp", &["s1", "s2"]), group("dbp", &["d1"])];
        let mut c = call(Columns::Groups(&gs));
        c.labels = Some(&["v1", "v2"]);
        assert_eq!(code(&c).as_deref(), Some("unpivot_entry_lengths"));
        let gs = [group("sbp", &["s1", "s2"]), group("dbp", &["d1", "d2"])];
        let c = call(Columns::Groups(&gs));
        assert_eq!(code(&c).as_deref(), Some("unpivot_labels_required"));
        let mut c = call(Columns::Groups(&gs));
        c.labels = Some(&["v1", "v1"]);
        assert_eq!(code(&c).as_deref(), Some("unpivot_labels_repeated"));
        c.labels = Some(&["", "v2"]);
        assert_eq!(code(&c).as_deref(), Some("unpivot_label_empty"));
        c.labels = Some(&["v1"]);
        assert_eq!(code(&c).as_deref(), Some("unpivot_labels_length"));
        c.labels = Some(&["v1", "v2"]);
        c.values_to = Some("v");
        assert_eq!(code(&c).as_deref(), Some("unpivot_values_to_entries"));
        c.values_to = None;
        c.names_to = "$visit";
        assert_eq!(code(&c).as_deref(), Some("unpivot_column_name"));
        let gs = [group("sbp", &["s1", "s2"]), group("dbp", &["d1", "s2"])];
        let mut c = call(Columns::Groups(&gs));
        c.labels = Some(&["v1", "v2"]);
        assert_eq!(
            arguments(&c).err(),
            Some(UnpivotRefusal::ColumnRepeated {
                name: "s2".into(),
                entries: Some(("sbp".into(), "dbp".into())),
            })
        );
        c.labels = Some(&["v1", "v2"]);
        let gs = [group("sbp", &["s1", "s2"]), group("dbp", &["d1", "d2"])];
        c.columns = Columns::Groups(&gs);
        assert_eq!(arguments(&c).map(|(g, k)| (g.len(), k)), Ok((2, 2)));
    }

    #[test]
    fn open_factors_combine_their_levels_in_order_of_appearance() {
        let r = combined(&[vec!["a".into(), "b".into()], vec!["c".into(), "a".into()]]);
        assert_eq!(r.levels, ["a", "b", "c"]);
        assert_eq!(r.maps, vec![vec![1, 2], vec![3, 1]]);
    }

    #[test]
    fn the_levels_of_a_marked_stacked_column_are_a_count_in_the_message_of_types() {
        use serde_json::json;
        for marked in [false, true] {
            let factor = json!({"kind": "factor", "levels": ["SECRET", "b"]});
            let def: TableDef = crate::ir::json::test_support::from_value(
                json!({"name": "T", "version": 1, "open": false, "columns": [
                    {"name": "f1", "type": factor, "sensitive": marked},
                    {"name": "f2", "type": {"kind": "factor", "levels": ["SECRET", "b"], "missing": true}},
                ]}),
                &crate::rules::NoLookup,
            )
            .unwrap();
            let v = json!({"$length": 1, "f1": ["b"], "f2": [null]});
            let c = call(Columns::One(&["f1", "f2"]));
            let u = unpivot(crate::access::Json::new(&v), &def, &c).unwrap();
            let d = u.types.record(&crate::problem::Neutral).unwrap();
            let text = d.detail.unwrap();
            assert_eq!(text.contains("SECRET"), !marked, "{text}");
            let count = "factor of 2 levels to factor of 2 levels or missing";
            assert_eq!(text.contains(count), marked, "{text}");
        }
    }

    /// A table of visits: an ID, two measures of two visits, and a rule.
    fn visits() -> (TableDef, serde_json::Value) {
        use serde_json::json;
        let double = json!({"kind": "option", "inner": {"kind": "double"}});
        let def: TableDef = crate::ir::json::test_support::from_value(
            json!({
                "name": "Visits", "version": 1, "open": false,
                "columns": [
                    {"name": "id", "type": {"kind": "integer"}},
                    {"name": "sbp_v1", "type": double},
                    {"name": "sbp_v2", "type": double},
                ],
            }),
            &crate::rules::NoLookup,
        )
        .unwrap();
        let v = json!({"$length": 3, "id": [1, 2, 3], "sbp_v1": [120, null, 118], "sbp_v2": [125, null, null]});
        (def, v)
    }

    /// A lookup that holds no type: the plan hashes of the tests hash the
    /// name of the table's type.
    struct NoTypes;

    impl crate::rules::TypeLookup for NoTypes {
        fn find(&self, _: &crate::name::QualifiedName) -> Option<&crate::ir::TypeDef> {
            None
        }
    }

    /// The plan that `explain()` gives of `c` over the visits, and the
    /// traced run of `c`.
    fn plans(c: &Unpivot<'_>) -> (Result<Plan, UnpivotRefusal>, Traced) {
        use crate::access::Json;
        let (def, v) = visits();
        let q = crate::name::QualifiedName::parse("t::Visits").unwrap();
        let info = PlanCall {
            x: &q,
            host: "r",
            lookup: &NoTypes,
        };
        (
            explain(Json::new(&v), &def, c, &info),
            traced(Json::new(&v), &def, c, &info),
        )
    }

    /// The stages of a plan, without `r8.`, each with its status.
    fn stages_of(p: &Plan) -> Vec<(String, crate::plan::Status)> {
        p.nodes[1..]
            .iter()
            .map(|n| (n.kind.trim_start_matches("r8.").to_string(), n.status))
            .collect()
    }

    #[test]
    fn the_plan_of_an_unpivot_is_the_plan_of_its_traced_run() {
        use crate::plan::Status::{Completed, Pending};
        use crate::plan::trace::{stamp, stamp_core};
        let mut c = call(Columns::One(&["sbp_v1", "sbp_v2"]));
        c.drop_missing = true;
        let (explained, traced) = plans(&c);
        let (u, mut plan) = traced.result.unwrap();
        // The same plan, before the times of the run.
        assert_eq!(explained.unwrap(), plan);
        let m = &plan.nodes[0].meta;
        assert_eq!(
            (m.rows, m.rows_after, m.columns),
            (Some(3), Some(3), Some(3))
        );
        assert_eq!(u.rows, 3);
        assert_eq!(
            stages_of(&plan)
                .iter()
                .map(|(k, _)| k.as_str())
                .collect::<Vec<_>>(),
            ["check", "unify", "keep", "gather", "assemble"]
        );
        // The run stamps the stages of the core, each from the end of the one
        // before; `gather` and `assemble` are the host's.
        let end = stamp_core(&mut plan, &traced.stamps, 0.25);
        let status: Vec<_> = stages_of(&plan).into_iter().map(|(_, s)| s).collect();
        assert_eq!(status, [Completed, Completed, Completed, Pending, Pending]);
        assert!(plan.nodes[1].t_end.unwrap() >= 0.25);
        assert_eq!(plan.nodes[3].t_end, Some(end));
        stamp(&mut plan, "gather", end, end + 0.5);
        assert_eq!(plan.nodes[4].status, Completed);
        // Without `drop_missing`, the plan has no `keep`, and the rows after
        // are those of the long form.
        let (explained, _) = plans(&call(Columns::One(&["sbp_v1", "sbp_v2"])));
        let p = explained.unwrap();
        assert!(crate::plan::trace::stage_of(&p, "keep").is_none());
        assert_eq!(p.nodes[0].meta.rows_after, Some(6));
    }

    #[test]
    fn a_refused_unpivot_fails_the_stage_where_the_refusal_arises() {
        use crate::plan::Status::{Completed, Failed, Pending};
        use crate::plan::trace::stamp_core;
        // An unknown column is refused once the arguments are checked.
        let c = call(Columns::One(&["sbp_v1", "sbp_v9"]));
        let (explained, traced) = plans(&c);
        assert!(matches!(
            explained,
            Err(UnpivotRefusal::ColumnUnknown { .. })
        ));
        assert!(traced.result.is_err());
        let mut plan =
            plan::failed_plan(&c, "r", &traced.stamps, "unpivot_column_unknown", "refused");
        stamp_core(&mut plan, &traced.stamps, 0.0);
        let status: Vec<_> = stages_of(&plan).into_iter().map(|(_, s)| s).collect();
        assert_eq!(status, [Completed, Failed, Pending, Pending]);
        assert_eq!(plan.nodes[0].status, Failed);
        assert_eq!(plan.nodes[2].meta.message.as_deref(), Some("refused"));
        assert_eq!(
            plan.nodes[2].meta.code.as_deref(),
            Some("unpivot_column_unknown")
        );
        assert_eq!(plan.nodes[0].meta.rows, None);
        // A refusal of the arguments fails `check`.
        let c = call(Columns::One(&[]));
        let (_, traced) = plans(&c);
        let plan = plan::failed_plan(&c, "r", &traced.stamps, "unpivot_columns_empty", "refused");
        assert_eq!(stages_of(&plan)[0], ("check".to_string(), Failed));
    }

    #[test]
    fn the_dry_run_counts_the_rows_that_drop_missing_keeps() {
        use crate::access::Json;
        let (def, v) = visits();
        let mut c = call(Columns::One(&["sbp_v1", "sbp_v2"]));
        let d = dry_run(Json::new(&v), &def, &c, &crate::problem::Neutral).unwrap();
        assert_eq!((d.rows, d.rows_after), (3, 6));
        c.drop_missing = true;
        let d = dry_run(Json::new(&v), &def, &c, &crate::problem::Neutral).unwrap();
        assert_eq!(d.rows_after, 3);
        assert_eq!(
            d.columns.iter().map(|c| c.change).collect::<Vec<_>>(),
            [
                Change::Kept,
                Change::Stacked,
                Change::Stacked,
                Change::Added,
                Change::Added
            ]
        );
        // The dry run gives the rows of the unpivot.
        assert_eq!(unpivot(Json::new(&v), &def, &c).unwrap().rows, 3);
    }

    #[test]
    fn drop_missing_keeps_the_rows_of_the_definition_on_every_path() {
        use serde_json::{Value, json};
        keeps_the_rows_of_the_definition([Value::Null, Value::Null], true);
        // A column of the tree that holds the text of a `NaN` is no array.
        keeps_the_rows_of_the_definition([Value::Null, json!("NaN")], false);
    }

    /// The rows kept of columns whose missing cells are `missing`, of the even and of
    /// the odd rows; `arrays` where the tree holds its doubles in arrays.
    fn keeps_the_rows_of_the_definition(missing: [serde_json::Value; 2], arrays: bool) {
        use crate::access::{Json, JsonOf};
        use crate::tree::{Tree, TreeRef};
        use serde_json::{Value, json};
        // Rows over several blocks and the ranges of two threads: two groups
        // of three columns of doubles, a fifth of their cells missing at
        // pseudo-random places.
        let n = 2 * (1 << 16) + 5000;
        let names = ["s1", "s2", "s3", "d1", "d2", "d3"];
        let double = json!({"kind": "option", "inner": {"kind": "double", "nan": true}});
        let mut columns = vec![json!({"name": "id", "type": {"kind": "integer"}})];
        columns.extend(names.iter().map(|c| json!({"name": c, "type": double})));
        let def: TableDef = crate::ir::json::test_support::from_value(
            json!({"name": "Visits", "version": 1, "open": false, "columns": columns}),
            &crate::rules::NoLookup,
        )
        .unwrap();
        let mut state = 7u64;
        let present: Vec<Vec<bool>> = names
            .iter()
            .map(|_| {
                (0..n)
                    .map(|_| {
                        state = state
                            .wrapping_mul(6_364_136_223_846_793_005)
                            .wrapping_add(1_442_695_040_888_963_407);
                        !(state >> 33).is_multiple_of(5)
                    })
                    .collect()
            })
            .collect();
        let mut v = serde_json::Map::new();
        v.insert("$length".into(), json!(n));
        v.insert("id".into(), json!((0..n).collect::<Vec<_>>()));
        for (c, p) in names.iter().zip(&present) {
            let cells: Vec<Value> = p
                .iter()
                .enumerate()
                .map(|(i, &here)| match here {
                    true => json!(i as f64),
                    false => missing[i % 2].clone(),
                })
                .collect();
            v.insert((*c).into(), Value::Array(cells));
        }
        let v = Value::Object(v);
        let tree: Tree = serde_json::from_value(v.clone()).unwrap();
        let q = crate::name::QualifiedName::parse("t::Visits").unwrap();
        let info = PlanCall {
            x: &q,
            host: "r",
            lookup: &NoTypes,
        };
        let gs = [
            group("sbp", &["s1", "s2", "s3"]),
            group("dbp", &["d1", "d2", "d3"]),
        ];
        for (columns, groups) in [
            (Columns::One(&["s1", "s2", "s3"]), 1),
            (Columns::Groups(&gs), 2),
        ] {
            // The place `(i, j)` holds a cell of a value column where a group
            // has the cell `i` of its column `j`; its number is `i * 3 + j` in
            // row-major order and `j * n + i` in column-major order, and the
            // kept places are those numbers, ascending.
            let here = |i: usize, j: usize| (0..groups).any(|g| present[g * 3 + j][i]);
            let by_row: Vec<u32> = (0..n * 3)
                .filter(|&r| here(r / 3, r % 3))
                .map(|r| r as u32)
                .collect();
            let by_column: Vec<u32> = (0..n * 3)
                .filter(|&r| here(r % n, r / n))
                .map(|r| r as u32)
                .collect();
            for (threads, (order, want)) in [1, 4].into_iter().flat_map(|t| {
                [
                    (RowOrder::RowMajor, &by_row),
                    (RowOrder::ColumnMajor, &by_column),
                ]
                .map(|o| (t, o))
            }) {
                let mut c = call(columns);
                c.drop_missing = true;
                c.row_order = order;
                c.threads = threads;
                if groups == 2 {
                    c.labels = Some(&["v1", "v2", "v3"]);
                }
                let by_tree = JsonOf::of(TreeRef::new(&tree));
                let by_value = Json::new(&v);
                assert_eq!(
                    unpivot(by_tree, &def, &c).unwrap().kept.as_ref(),
                    Some(want)
                );
                assert_eq!(
                    unpivot(by_value, &def, &c).unwrap().kept.as_ref(),
                    Some(want)
                );
                assert_eq!(
                    dry_run(by_tree, &def, &c, &crate::problem::Neutral)
                        .unwrap()
                        .rows_after,
                    want.len() as u64
                );
                assert_eq!(
                    dry_run(by_value, &def, &c, &crate::problem::Neutral)
                        .unwrap()
                        .rows_after,
                    want.len() as u64
                );
                // The tree holds arrays of doubles, scanned on the call's
                // threads; the JSON value's cells are read by blocks.
                let keep = |p: Plan| {
                    p.nodes[crate::plan::trace::stage_of(&p, "keep").unwrap()]
                        .meta
                        .threads
                };
                assert_eq!(
                    keep(explain(by_tree, &def, &c, &info).unwrap()),
                    Some(arrays && threads > 1)
                );
                assert_eq!(
                    keep(explain(by_value, &def, &c, &info).unwrap()),
                    Some(false)
                );
            }
        }
    }

    #[test]
    fn a_need_above_the_limit_is_refused_by_the_call_its_dry_run_and_its_plan() {
        use crate::access::Json;
        use crate::diagnostic::Refusal;
        use crate::memory::{MemoryLimit, MemoryRefusal};
        let (def, v) = visits();
        let columns = ["sbp_v1", "sbp_v2"];
        let at = |memory_limit| Unpivot {
            memory_limit,
            ..call(Columns::One(&columns))
        };
        let run = |c: &Unpivot<'_>| unpivot(Json::new(&v), &def, c);
        // The need, which the refusal under a limit of 1 byte states.
        let need = match run(&at(MemoryLimit::Bytes(1))) {
            Err(UnpivotRefusal::Memory {
                memory: MemoryRefusal::Over { need, .. },
                rows,
                x_rows,
            }) => {
                assert_eq!((rows, x_rows), (6, 3));
                need.total()
            }
            other => panic!("{other:?}"),
        };
        let c = at(MemoryLimit::Bytes(need - 1));
        let (explained, traced) = plans(&c);
        let codes = [
            run(&c).err().map(|r| r.code()),
            dry_run(Json::new(&v), &def, &c, &crate::problem::Neutral)
                .err()
                .map(|r| r.code()),
            explained.err().map(|r| r.code()),
            traced.result.err().map(|r| r.code()),
        ];
        assert_eq!(codes, [0; 4].map(|_| Some("unpivot_memory".to_string())));
        // From the need to twice the need less 1 byte, the call runs with the
        // facts of the message `memory_share`; from twice the need, and under
        // the built-in limit below the floor, without.
        let share = run(&at(MemoryLimit::Bytes(need))).unwrap().memory.unwrap();
        assert_eq!(
            (share.function.as_str(), share.need.total()),
            ("R8::unpivot", need)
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
    fn an_allocation_of_the_rows_kept_that_fails_is_the_refusal_unpivot_memory() {
        use crate::diagnostic::Refusal;
        use crate::problem::r::RSyntax;
        let (x, v) = visits();
        let c = check(
            crate::access::Json::new(&v),
            &x,
            &call(Columns::One(&["sbp_v1", "sbp_v2"])),
            &mut (),
        )
        .unwrap();
        let r = memory_refusal(
            MemoryRefusal::Failed {
                part: KEPT,
                bytes: 4 << 30,
            },
            &c,
        );
        assert_eq!(r.code(), "unpivot_memory");
        assert_eq!(
            r.headline(&RSyntax),
            "`r8unpivot()` ran out of memory: it needed at least 4.00 GiB more."
        );
        assert!(matches!(
            r,
            UnpivotRefusal::Memory { rows, x_rows, .. }
                if rows == x_rows * 2 && x_rows == c.x_rows as u64
        ));
        // A refused reservation of a range is the refusal of its part.
        assert!(matches!(
            ByRow::new(10, 3, usize::MAX / 2),
            Err(MemoryRefusal::Failed { part: KEPT, .. })
        ));
        assert!(matches!(
            ByPosition::new(10, 3, usize::MAX / 2),
            Err(MemoryRefusal::Failed { part: KEPT, .. })
        ));
    }

    #[test]
    fn a_block_of_the_scan_holds_at_most_its_marks() {
        assert_eq!(block_rows(1), BLOCK);
        assert_eq!(block_rows(3), BLOCK);
        assert_eq!(block_rows(100), MARKS / 100);
        assert_eq!(block_rows(100_000), 64);
    }
}
