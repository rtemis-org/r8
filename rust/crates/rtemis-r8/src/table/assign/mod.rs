//! Subset assignment of a table: the decisions of a call that writes columns
//! or cells of a table value and returns a new value.
//!
//! - [`assign()`]: the description of the result of a call that writes whole
//!   columns ([`Assigned`]), a write ([`AssignCall::Write`]), a write of cells
//!   ([`AssignCall::WriteCells`]), whose check reads the written rows where it
//!   can ([`Part::rows`]), or `r8set()` ([`AssignCall::Set`]), and
//!   [`dry_run()`], the part of it that the dry run of `r8set()` checks.
//! - [`cells`]: the storage in which the cells that `x[i, j] <- value` writes
//!   enter each column.
//! - [`SetCall`]: the reader of a call of `r8set()`, which reads the kind of
//!   each argument in the call's order of refusals.
//!
//! The host reads the table value and the vectors, checks the cells of the
//! part that the description names against its declarations and rules, puts
//! each given column in its stored form, and makes the value. The core reads
//! the table's columns through the host: the position of a name, and the name
//! at a position, so that a call that writes one column of a wide table reads
//! no other name.

pub mod cells;
mod set_call;

pub use set_call::{SetArgs, SetCall, SetColumn, SetFault, StatementArg, TypeArg, ValueEntry};

use std::borrow::Cow;
use std::collections::{HashMap, HashSet};

use crate::access::{ColumnFacts, is_sensitive};
use crate::diagnostic::facts::UnknownColumn;
use crate::diagnostic::relations::{Operation, OperationRefused};
use crate::diagnostic::{Diagnostic, Object, Received};
use crate::ir::{ColumnDef, FieldDef, FieldType, TableDef};
use crate::memory::{MemoryRefusal, try_collect};
use crate::metadata::{
    ColumnKind, Distinct, Part as ColumnPart, TableMetadata, column_order, is_default,
    retarget_facts,
};
use crate::name::{Name, QualifiedName};
use crate::name_index::{self, NameIndex};
use crate::problem::Syntax;
use crate::rules::rule_reads;
use crate::table::facts::{Fact, Statement, changed_facts};
use crate::table::facts_dropped::{DroppedFacts, FactsDropped, Loss};
use crate::table::part::{Numbers, Part, computed_type_problem};
use crate::validate::ValueError;

/// The part of a call's memory that holds the rows to write, each with its
/// cell where a column takes texts.
pub(in crate::table) const PLACES: &str = "the rows to write";

/// The call that writes columns of a table value.
#[derive(Debug, Clone, Copy)]
pub enum AssignCall<'a> {
    /// A write: `x$a <- value`, `x[["a"]] <- value`, `x["a"] <- list(value)`,
    /// `x[i, j] <- value`, and a host's write of fields. Each given column
    /// replaces a column that the table has, is checked against that column's
    /// type, which it keeps, and has no facts ([`Assigned::dropped`]).
    Write,
    /// `x[i, j] <- value`: a write ([`AssignCall::Write`]) of the cells of the
    /// rows `rows` of each given column, positions from 0, which may repeat a
    /// row. The check reads those rows alone where it can ([`Part::rows`]),
    /// and every column keeps its facts, since its other cells are those that
    /// the facts describe.
    WriteCells {
        /// The rows whose cells the call writes.
        rows: &'a [u32],
    },
    /// `r8set()`: each given column replaces a column or adds one. A column
    /// takes the type that the call states for it; a column that it replaces
    /// keeps its type otherwise, and a computed column of another kind is a
    /// problem (`column_type_changed`); a column that it adds takes the type of
    /// its vector. A column that the table's type does not declare has the
    /// unit that the call gives it as its one fact. `facts`, where the call
    /// states facts, gives those of every column of the result, in order.
    Set {
        /// The facts of every column of the result, in order, where the call
        /// states them.
        facts: Option<&'a [ColumnFacts]>,
        /// The statements of the call, of which one that removes a fact is no
        /// drop to report, and one that marks a column `unique` has its cells
        /// checked.
        statements: &'a [Statement],
    },
}

/// A column that a call gives, by its name.
#[derive(Debug, Clone, Default)]
pub struct GivenColumn<'a> {
    /// The name of the column.
    pub name: &'a str,
    /// The type that the call states for it (`r8set(types = )`,
    /// `calc(type = )`).
    pub stated_type: Option<FieldType>,
    /// For a column that the call computes, the default type of its vector's
    /// kind, which a column that it replaces keeps
    /// ([`computed_type_problem()`]).
    pub computed_type: Option<FieldType>,
    /// Where the numbers of a column that the call computes come from, which
    /// decides whether a column of the other kind of number stores them.
    pub numbers: Numbers,
    /// The unit that the call gives it.
    pub unit: Option<&'a str>,
    /// Whether the call computes it from a sensitive column, which makes it sensitive.
    pub sensitive: bool,
    /// Whether its vector is the column of `x` of its name, which the call
    /// converts to `stated_type`: the column keeps its facts, as a conversion of
    /// the table does.
    pub converts: bool,
    /// Whether that conversion gives distinct cells for distinct ones, missing cells
    /// aside, so that a unique column stays unique. The host's conversion itself
    /// establishes it, since the cells are not compared.
    pub keeps_distinct: bool,
    /// The type that the host infers of its vector, `None` for the default of
    /// the vector's kind.
    pub inferred_type: Option<FieldType>,
    /// Whether the call gives the host's absent value in place of a vector,
    /// `NULL` in R and `None` in Python, which a write refuses
    /// ([`WriteRefusal`]).
    pub removes: bool,
}

/// The refusal of a write ([`AssignCall::Write`], [`AssignCall::WriteCells`])
/// for the names that it gives, before any column is read. A write replaces
/// the cells of columns that the table has.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum WriteRefusal {
    /// The absent value for a name that the table lacks (`unknown_column`).
    Unknown(UnknownColumn),
    /// A column that the table lacks (`column_added_by_write`), which
    /// `r8set()` adds, or the absent value for a column that it has
    /// (`column_removed_by_write`), which `r8drop()` removes.
    Operation(OperationRefused),
}

impl WriteRefusal {
    /// The refusal of a write of the column `name`, which the table lacks.
    pub fn added(name: &str) -> WriteRefusal {
        WriteRefusal::operation(Operation::ColumnAddedByWrite, name)
    }

    fn operation(operation: Operation, name: &str) -> WriteRefusal {
        WriteRefusal::Operation(OperationRefused {
            operation,
            what: None,
            name: Some(name.to_string()),
        })
    }

    /// The record of the refusal in the syntax `s`.
    pub fn diagnostic(&self, s: &dyn Syntax) -> Diagnostic {
        match self {
            WriteRefusal::Unknown(r) => Diagnostic::refusal(r, s),
            WriteRefusal::Operation(r) => Diagnostic::condition(r, s),
        }
    }
}

/// Why [`assign()`] gives no description.
#[derive(Debug, Clone, PartialEq)]
pub enum NotAssigned {
    /// The names of a write refuse it.
    Refused(Box<WriteRefusal>),
    /// The problems of the given columns.
    Problems(Vec<ValueError>),
    /// The memory of the rows to write is refused.
    Memory(MemoryRefusal),
}

impl From<Vec<ValueError>> for NotAssigned {
    fn from(problems: Vec<ValueError>) -> NotAssigned {
        NotAssigned::Problems(problems)
    }
}

/// Where a column of the result comes from.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Source {
    /// The column of the table value at this position.
    X(usize),
    /// The given column at this position of the given columns.
    Given(usize),
}

/// The metadata `meta` with the column at `order[k]` moved to each position `k`: the
/// same columns, which keep their marks.
fn reordered(meta: &TableMetadata, order: &[usize]) -> TableMetadata {
    let made = meta.gather(order);
    made.keep_unique(meta, |k| Some(order[k]), Distinct::RowsOnce)
}

/// The result `columns` of the metadata `meta` with the column at `order[k]`
/// moved to each position `k`, and the part that its check reads moved with
/// them: the position of each column of the part, in order, and the metadata of
/// the part. The three move in one call, since the check reads the column of
/// the result that each position of the part names.
fn moved(
    order: &[usize],
    columns: &[Source],
    meta: &TableMetadata,
    part: &mut Part,
) -> (Vec<Source>, TableMetadata) {
    let mut place = vec![0; order.len()];
    for (k, &i) in order.iter().enumerate() {
        place[i] = k;
    }
    let mut at: Vec<(usize, usize)> = part.columns.iter().map(|&i| place[i]).zip(0..).collect();
    at.sort_unstable();
    part.columns = at.iter().map(|&(k, _)| k).collect();
    if let Some(meta) = &mut part.meta {
        let from: Vec<usize> = at.iter().map(|&(_, j)| j).collect();
        *meta = reordered(meta, &from);
    }
    let columns = order.iter().map(|&i| columns[i]).collect();
    (columns, reordered(meta, order))
}

/// The description of the result of a call that writes whole columns of a
/// table value ([`assign()`]).
#[derive(Debug, Clone, PartialEq)]
pub struct Assigned<'m> {
    /// The source of each column of the result, in order: the table's columns
    /// in their places, each given column in the place of the column that it
    /// replaces, and the columns that the call adds after them.
    pub columns: Vec<Source>,
    /// What the check of the result reads.
    pub part: Part,
    /// The type in which each given column is stored, by its position among
    /// the given columns: the type that it is checked against, for a column
    /// that the table's type does not declare; `None` for a declared column,
    /// and for a column without a type, which takes the type that `meta`
    /// stores, or that of its vector.
    pub stored_types: Vec<Option<FieldType>>,
    /// Whether the result is a value of the identity of the table value, whose
    /// metadata it shares: a call that keeps every column's name, stored type,
    /// and facts, of a value whose identity is current.
    pub keeps_identity: bool,
    /// The metadata of the result, by the position of its columns; that of the
    /// table value itself where the result keeps its identity.
    pub meta: Cow<'m, TableMetadata>,
    /// The facts of the table value that the result lacks, for the message
    /// `facts_dropped`: those of a column that the call writes whole, and `of`
    /// of a column that names one of them; empty where the call states none.
    pub dropped: FactsDropped,
}

/// The kind of call, with what each kind reads beside the given columns.
#[derive(Clone, Copy)]
enum Mode<'a> {
    Write,
    Set(Option<&'a [ColumnFacts]>, &'a [Statement]),
    DryRun(&'a [GivenColumn<'a>], &'a [Statement]),
}

impl<'a> Mode<'a> {
    /// The statements of the call.
    fn statements(self) -> &'a [Statement] {
        match self {
            Mode::Write => &[],
            Mode::Set(_, statements) | Mode::DryRun(_, statements) => statements,
        }
    }

    /// Whether the call makes the column at `k` of the result, before the order of
    /// its columns, sensitive by a statement.
    fn states_sensitive(self, k: usize) -> bool {
        matches!(self, Mode::Set(Some(facts), _) if facts.get(k).is_some_and(|f| f.sensitive))
    }
}

/// Whether each column that `statements` names is `unique` by the last statement of
/// the mark.
fn stated_unique(statements: &[Statement]) -> HashMap<&str, bool> {
    let marks = statements.iter().filter(|s| s.fact == Fact::Unique);
    marks
        .map(|s| (s.column.as_str(), s.text.is_some()))
        .collect()
}

/// The columns of a table value as the core reads them, through its host.
struct Table<'a> {
    def: &'a TableDef,
    /// The index of the names of the columns of `def`.
    declared: &'a NameIndex,
    type_name: &'a QualifiedName,
    meta: &'a TableMetadata,
    position: &'a dyn Fn(&str) -> Option<usize>,
    held_type: &'a dyn Fn(usize) -> Option<FieldType>,
}

/// The facts that a call drops from the columns of a table, the first of the
/// result, whose sources there are `columns`: `meta` holds the facts of the table
/// and of the result, and `name_at` gives the name of a column. The call gives the
/// columns `changed` new cells, `converts` states whether it converts the given
/// column at a position, and `(count, statement)` its statements, each the column
/// and the fact, which it drops itself.
fn lost_facts<'n, 's>(
    columns: &[Source],
    meta: (&TableMetadata, &TableMetadata),
    name_at: &dyn Fn(usize) -> Cow<'n, str>,
    changed: &HashSet<&str>,
    converts: &dyn Fn(usize) -> bool,
    (count, statement): (usize, &dyn Fn(usize) -> (&'s str, Fact)),
) -> Vec<DroppedFacts> {
    let restated: HashSet<(&str, &str)> = (0..count)
        .map(statement)
        .map(|(column, fact)| (column, fact.name()))
        .collect();
    let mut dropped = Vec::new();
    // The result holds the columns of the table first, each at its place, so a
    // column that the call writes is known by its position.
    for (i, source) in columns.iter().enumerate() {
        let read = |f: &ColumnFacts| f.of.as_deref().is_some_and(|t| changed.contains(t));
        let held = meta.0.facts(i);
        if match source {
            Source::X(_) => !held.is_some_and(read),
            Source::Given(_) => held.is_none() && !meta.0.is_unique(i),
        } {
            continue;
        }
        let name = name_at(i);
        let lost: Vec<(Fact, String)> = changed_facts(&name, i, meta.0, meta.1)
            .filter(|c| c.after.is_none())
            .filter(|c| !restated.contains(&(c.column, c.fact.name())))
            .filter_map(|c| Some((c.fact, c.before?.to_string())))
            .collect();
        if !lost.is_empty() {
            dropped.push(DroppedFacts {
                column: name.to_string(),
                loss: match *source {
                    Source::X(_) => Loss::OfReplaced,
                    Source::Given(j) if converts(j) => Loss::Converted,
                    Source::Given(_) => Loss::Replaced,
                },
                facts: lost,
            });
        }
    }
    dropped
}

/// The place of each given column in the result.
struct Placed {
    /// The source of each column of the result.
    columns: Vec<Source>,
    /// The position of each given column in the result.
    at: Vec<usize>,
}

/// What [`described()`] decides of a call, before the result's metadata.
struct Described {
    placed: Placed,
    part: Part,
    stored_types: Vec<Option<FieldType>>,
}

/// The description of the result of the call `call` that writes the columns
/// `given` of a table value of the type `type_name`, declared as `def`, whose
/// names `declared` indexes ([`crate::compiled::CompiledType::declared_names()`]), whose
/// metadata is `meta`, one entry for each of its columns, or the problems that
/// refuse it.
///
/// The host reads the value's columns: `position` gives the position of a
/// column by its name, and `name_at` the name of a column at a position; R's
/// host finds a name by the pointer of its string, and Python's by its own
/// lookup over its texts. `held_type` gives the type of the column at a
/// position as the value holds it: the type that `meta` stores, or the default
/// of its vector's kind. `current` is whether the value's identity is current
/// and holds `meta`. `states_dropped` is whether the call states the facts that
/// it drops, which [`Assigned::dropped`] lists; a call without messages reads no
/// column for them.
///
/// The problems: `unknown_column` for a column that a closed table's type
/// does not declare; `column_type_changed` for a computed column of another
/// kind than the column that it replaces; `calc_type_declared` for a type
/// that `r8set()` states for a declared column other than its declaration.
/// The names of a write are decided before them ([`WriteRefusal`]).
#[allow(clippy::too_many_arguments)]
pub fn assign<'m, 'n>(
    def: &TableDef,
    declared: &NameIndex,
    type_name: &QualifiedName,
    meta: &'m TableMetadata,
    position: &dyn Fn(&str) -> Option<usize>,
    name_at: &dyn Fn(usize) -> Cow<'n, str>,
    held_type: &dyn Fn(usize) -> Option<FieldType>,
    given: &[GivenColumn<'_>],
    current: bool,
    states_dropped: bool,
    call: AssignCall<'_>,
) -> Result<Assigned<'m>, NotAssigned> {
    let t = Table {
        def,
        declared,
        type_name,
        meta,
        position,
        held_type,
    };
    let mode = match call {
        AssignCall::Write | AssignCall::WriteCells { .. } => Mode::Write,
        AssignCall::Set { facts, statements } => Mode::Set(facts, statements),
    };
    let placed = placed(meta.len(), position, given.len(), |j| given[j].name);
    if matches!(mode, Mode::Write)
        && let Some(r) = write_refusal(given, &placed.at, meta.len(), name_at)
    {
        return Err(NotAssigned::Refused(Box::new(r)));
    }
    let mut d = described(&t, given, placed, mode)?;
    if let AssignCall::WriteCells { rows } = call
        && current
        && !d.part.declared.iter().any(|c| c.unique)
    {
        let mut rows = try_collect(rows.iter().copied(), PLACES).map_err(NotAssigned::Memory)?;
        rows.sort_unstable();
        rows.dedup();
        d.part.rows = Some(rows);
    }
    let width = meta.len();
    let declared = |k: &str| {
        t.declared
            .find(k, |j| def.columns[j].name.as_str())
            .first()
            .is_some()
    };
    let changed: HashSet<&str> = given
        .iter()
        .filter(|g| !g.converts)
        .map(|g| g.name)
        .collect();
    let cells = matches!(call, AssignCall::WriteCells { .. });
    // The facts of the given column `j` at the position `k` of the result: in
    // a write of cells and in a conversion, those of the column that it
    // replaces, without `of` where its cells are no texts; otherwise the unit
    // that `r8set()` gives a column that the table's type does not
    // declare.
    let facts_of = |k: usize, j: usize| -> ColumnFacts {
        if cells || given[j].converts {
            let mut facts = meta.facts(k).cloned().unwrap_or_default();
            let kind = given[j].stated_type.as_ref().and_then(ColumnKind::of);
            if kind.is_some_and(|k| k != ColumnKind::Character) {
                facts.of = None;
            }
            return facts;
        }
        // New cells of a sensitive column are sensitive, and so are those that an
        // expression computes from one.
        let mut facts = ColumnFacts {
            sensitive: !declared(given[j].name)
                && (given[j].sensitive || k < width && meta.is_sensitive(k)),
            ..ColumnFacts::default()
        };
        if matches!(mode, Mode::Set(..)) && !declared(given[j].name) {
            facts.unit = given[j].unit.map(str::to_string);
        }
        facts
    };
    // The type that the given column `j` stores at the position `k` of the
    // result: none for a declared column; in a write, the type that the
    // column it replaces stores; otherwise its given type, or that of its
    // vector.
    let type_of = |k: usize, j: usize| -> Option<FieldType> {
        if declared(given[j].name) {
            return None;
        }
        match mode {
            Mode::Write if k < width => meta.stored_type(k).cloned(),
            _ => d.stored_types[j]
                .clone()
                .or_else(|| given[j].inferred_type.clone()),
        }
    };
    let stated = match mode {
        Mode::Set(facts, _) => facts,
        _ => None,
    };
    let keeps_unique = |j: usize| matches!(mode, Mode::Write) || given[j].keeps_distinct;
    // A call that keeps the names, the stored types, and the facts of every
    // column gives a value of the identity of `x`, whose metadata it shares.
    let in_place = d.placed.columns.len() == width;
    let keeps_identity = width > 0
        && in_place
        && stated.is_none()
        && current
        && (cells || !meta.has_texts())
        && d.placed.at.iter().enumerate().all(|(j, &k)| {
            let kept = || {
                let facts = facts_of(k, j);
                !facts.has_texts()
                    && facts.sensitive == meta.is_sensitive(k)
                    && (keeps_unique(j) || !meta.is_unique(k))
            };
            (cells || kept())
                && type_of(k, j).filter(|t| !is_default(t)).as_ref() == meta.stored_type(k)
        });
    let mut columns = d.placed.columns;
    let mut dropped = FactsDropped::default();
    let out = if keeps_identity {
        Cow::Borrowed(meta)
    } else {
        // A column of the table that its type declares stores nothing. The
        // declared columns lead the table's columns, so each is looked for at
        // its own position first, and by its name where it is not there.
        let mut declared_at: Vec<usize> = def
            .columns
            .iter()
            .enumerate()
            .filter_map(|(k, c)| {
                if k < width && *name_at(k) == *c.name.as_str() {
                    Some(k)
                } else {
                    position(c.name.as_str())
                }
            })
            .collect();
        declared_at.sort_unstable();
        let part = |(k, s): (usize, &Source)| match *s {
            Source::X(i) if declared_at.binary_search(&i).is_ok() => {
                ColumnPart::new(None, ColumnFacts::default())
            }
            Source::X(i) => ColumnPart::At(i),
            Source::Given(j) => ColumnPart::new(type_of(k, j), facts_of(k, j)),
        };
        // A call that keeps every column of `x` in its place, each declared
        // one storing nothing, and adds the given columns after them extends
        // the metadata of `x`, at a cost in the added columns alone.
        let appends = d.placed.at.iter().all(|&k| k >= width)
            && declared_at
                .iter()
                .all(|&i| meta.stored_type(i).is_none() && meta.facts(i).is_none());
        let composed = if appends {
            meta.extend(columns.iter().enumerate().skip(width).map(part).collect())
        } else {
            meta.compose(columns.iter().enumerate().map(part).collect())
        };
        let composed = match stated {
            Some(facts) => composed.map_facts(|k, _| facts.get(k).cloned().unwrap_or_default()),
            None if cells => composed,
            None => retarget_facts(composed, &|t| (!changed.contains(t)).then(|| t.to_string())),
        };
        // A write keeps the mark `unique` of a column that it gives new cells, as does a
        // conversion that keeps distinct cells distinct, and `r8set()` drops it with the
        // cells, unless the call states it. The check of
        // the part reads the cells of each column whose mark the call adds or keeps
        // over new cells.
        let from = |k: usize| match columns[k] {
            Source::X(i) => Some(i),
            Source::Given(j) => keeps_unique(j).then(|| d.placed.at[j]),
        };
        let mut composed = composed.keep_unique(meta, from, Distinct::Checked);
        let marks = stated_unique(mode.statements());
        if !marks.is_empty() {
            let name = |k: usize| match columns[k] {
                Source::X(i) => name_at(i),
                Source::Given(j) => Cow::Borrowed(given[j].name),
            };
            let kept = composed.clone();
            composed = composed.with_unique(|k| {
                let stated = marks.get(&*name(k)).copied();
                stated.unwrap_or_else(|| kept.is_unique(k))
            });
        }
        // The write drops the facts of a column that it writes, `of` of a
        // column that names one, and `of` of a column that it converts to
        // another kind than texts; the call itself states any other removal.
        if states_dropped && (meta.has_texts() || meta.has_unique()) && !cells {
            let statements = mode.statements();
            let stated = |i: usize| (statements[i].column.as_str(), statements[i].fact);
            let result = &composed;
            dropped.columns = lost_facts(
                &columns[..width],
                (meta, result),
                name_at,
                &changed,
                &|j| given[j].converts,
                (statements.len(), &stated),
            );
            if !dropped.is_empty() && matches!(mode, Mode::Set(..)) {
                dropped.function = Some("R8::set".to_string());
            }
        }
        // A column that the call adds goes after the table's columns, and the
        // declared columns lead.
        if in_place || def.columns.is_empty() {
            Cow::Owned(composed)
        } else {
            let names: Vec<Cow<'_, str>> = columns
                .iter()
                .map(|s| match *s {
                    Source::X(i) => name_at(i),
                    Source::Given(j) => Cow::Borrowed(given[j].name),
                })
                .collect();
            let names: Vec<&str> = names.iter().map(|n| &**n).collect();
            let order = column_order(&def.columns, &names);
            if order.iter().enumerate().all(|(k, &i)| k == i) {
                Cow::Owned(composed)
            } else {
                let meta;
                (columns, meta) = moved(&order, &columns, &composed, &mut d.part);
                Cow::Owned(meta)
            }
        }
    };
    Ok(Assigned {
        columns,
        part: d.part,
        stored_types: d.stored_types,
        keeps_identity,
        meta: out,
        dropped,
    })
}

/// The columns of the result and the part of it that the dry run of
/// `r8set()` checks: as [`assign()`] of [`AssignCall::Set`] describes them, of
/// the columns `given`,
/// where the columns `pending`, whose cells the call computes, are checked
/// against a closed table's columns and the rules that read one of them are
/// left out, as is the mark `unique` that `statements` states of one; or the problems that refuse it, those of the types that the call
/// states or computes for the columns of `given` and of `pending` included.
#[allow(clippy::too_many_arguments)]
pub fn dry_run(
    def: &TableDef,
    declared: &NameIndex,
    type_name: &QualifiedName,
    meta: &TableMetadata,
    position: &dyn Fn(&str) -> Option<usize>,
    held_type: &dyn Fn(usize) -> Option<FieldType>,
    given: &[GivenColumn<'_>],
    pending: &[GivenColumn<'_>],
    statements: &[Statement],
) -> Result<(Vec<Source>, Part), Vec<ValueError>> {
    let t = Table {
        def,
        declared,
        type_name,
        meta,
        position,
        held_type,
    };
    let placed = placed(meta.len(), position, given.len(), |j| given[j].name);
    described(&t, given, placed, Mode::DryRun(pending, statements))
        .map(|d| (d.placed.columns, d.part))
}

/// The refusal of a write of the columns `given`, whose places in the result
/// are `at`, into a table of `width` columns: the first absent value for a name
/// that the table lacks, else the first name that it lacks, else the first
/// absent value. `name_at` gives the name of a column, read for a refusal
/// alone.
fn write_refusal<'n>(
    given: &[GivenColumn<'_>],
    at: &[usize],
    width: usize,
    name_at: &dyn Fn(usize) -> Cow<'n, str>,
) -> Option<WriteRefusal> {
    let first = |refused: &dyn Fn(bool, bool) -> bool| {
        given
            .iter()
            .zip(at)
            .find(|&(g, &k)| refused(k >= width, g.removes))
            .map(|(g, _)| g.name)
    };
    if let Some(name) = first(&|lacks, removes| lacks && removes) {
        return Some(WriteRefusal::Unknown(UnknownColumn {
            name: name.to_string(),
            columns: (0..width).map(|i| name_at(i).into_owned()).collect(),
            received: Received {
                text: Some(name.to_string()),
                length: Some(1),
                ..Received::of(Object::Text)
            },
        }));
    }
    if let Some(name) = first(&|lacks, _| lacks) {
        return Some(WriteRefusal::added(name));
    }
    first(&|_, removes| removes)
        .map(|name| WriteRefusal::operation(Operation::ColumnRemovedByWrite, name))
}

/// The places of the given columns: each takes the place of the column of its
/// name, or the place of an earlier given column of its name, or a new place
/// after the others.
///
/// The table has `width` columns, and `position` gives the position of one by
/// its name; `given` columns are given, the one at `j` named `name_at(j)`.
fn placed<'n>(
    width: usize,
    position: &dyn Fn(&str) -> Option<usize>,
    given: usize,
    name_at: impl Fn(usize) -> &'n str,
) -> Placed {
    let mut columns: Vec<Source> = (0..width).map(Source::X).collect();
    let mut at: Vec<usize> = Vec::with_capacity(given);
    let index = NameIndex::new(given);
    for j in 0..given {
        let name = name_at(j);
        let k = match position(name) {
            Some(i) => i,
            None => match index.find(name, &name_at).first() {
                Some(e) if e < j => at[e],
                _ => {
                    columns.push(Source::Given(j));
                    columns.len() - 1
                }
            },
        };
        columns[k] = Source::Given(j);
        at.push(k);
    }
    Placed { columns, at }
}

/// The types of the given columns, placed as `placed` holds, and the part
/// that the check reads, or the problems that refuse the call.
fn described(
    t: &Table<'_>,
    given: &[GivenColumn<'_>],
    placed: Placed,
    mode: Mode<'_>,
) -> Result<Described, Vec<ValueError>> {
    let (def, meta) = (t.def, t.meta);
    let width = meta.len();
    let declared = |k: &str| {
        t.declared
            .find(k, |j| def.columns[j].name.as_str())
            .first()
            .map(|j| &def.columns[j])
    };
    let pending: &[GivenColumn<'_>] = match mode {
        Mode::DryRun(pending, _) => pending,
        _ => &[],
    };
    if !def.open
        && let Some(k) = given
            .iter()
            .chain(pending)
            .map(|g| g.name)
            .find(|k| declared(k).is_none())
    {
        return Err(vec![ValueError::unknown_column(k, &def.columns)]);
    }
    // The type of each given column that the table's type does not declare:
    // in a write, the type of the column in the value; in `r8set()`, the type
    // that the call states, or else the type of the column that it replaces. A
    // declared column takes its declaration, and a type stated for it is
    // refused unless it is the declaration's. The columns that a dry run's call
    // computes store no cell here, and their types are checked as the call
    // checks them.
    let mut stored_types: Vec<Option<FieldType>> = vec![None; given.len()];
    let mut kind_problems = Vec::new();
    for (j, g) in given.iter().chain(pending).enumerate() {
        let held_at = match placed.at.get(j) {
            Some(&k) => Some(k).filter(|&k| k < width),
            None => (t.position)(g.name),
        };
        let ty = match mode {
            Mode::Write => held_at.and_then(t.held_type),
            Mode::Set(..) | Mode::DryRun(..) => match &g.stated_type {
                Some(ty) => Some(ty.clone()),
                None => {
                    let held = declared(g.name)
                        .map(|c| c.ty.clone())
                        .or_else(|| held_at.and_then(t.held_type));
                    if let (Some(held), Some(computed)) = (&held, &g.computed_type)
                        && let Some(p) = computed_type_problem(
                            g.name,
                            held,
                            computed,
                            g.numbers,
                            is_sensitive(
                                declared(g.name).map(|c| &c.field),
                                meta,
                                held_at.unwrap_or(usize::MAX),
                            ),
                        )
                    {
                        kind_problems.push(p);
                    }
                    held.filter(|_| declared(g.name).is_none())
                }
            },
        };
        let Some(ty) = ty else { continue };
        match declared(g.name) {
            None => {
                if let Some(stored) = stored_types.get_mut(j) {
                    *stored = Some(ty);
                }
            }
            Some(c) if !matches!(mode, Mode::Write) && c.ty != ty => {
                return Err(vec![calc_type_declared_problem(
                    g.name,
                    &c.ty,
                    c.sensitive,
                    t.type_name,
                )]);
            }
            Some(_) => {}
        }
    }
    if !kind_problems.is_empty() {
        return Err(kind_problems);
    }
    let pending: HashSet<&str> = pending.iter().map(|g| g.name).collect();
    let computes = |name: &str| pending.contains(name);
    let part = part_of(t, given, &placed, &stored_types, mode, &computes)?;
    Ok(Described {
        placed,
        part,
        stored_types,
    })
}

/// The part of the result that its check reads: the given columns, at their
/// places `placed`, with the rules that read them, the type's and the
/// table's own, and the columns that those rules read. A rule that reads a
/// column of which `pending` holds is left out. A column marked `unique` that a
/// write gives new cells is read as one that its type declares so, and so is each
/// column that the call marks, whose cells the part holds whole.
fn part_of(
    t: &Table<'_>,
    given: &[GivenColumn<'_>],
    placed: &Placed,
    stored_types: &[Option<FieldType>],
    mode: Mode<'_>,
    pending: &dyn Fn(&str) -> bool,
) -> Result<Part, Vec<ValueError>> {
    let (def, meta) = (t.def, t.meta);
    let Placed { columns, at } = placed;
    let changed: HashSet<&str> = given.iter().map(|g| g.name).collect();
    let reads_changed = |of: &[String]| {
        of.iter().any(|n| changed.contains(n.as_str())) && !of.iter().any(|n| pending(n))
    };
    let writes = matches!(mode, Mode::Write);
    let marks = stated_unique(mode.statements());
    let stated = |n: &str| marks.get(n) == Some(&true) && !pending(n);
    // The columns whose distinct cells the check reads, by their positions: the given
    // ones that the call marks or whose mark it keeps, and the others that it marks.
    let places = at.iter().zip(given).map(|(&k, g)| (k, g.name));
    let kept = |k: usize| writes && meta.is_unique(k);
    let mut unique: HashMap<usize, &str> = places.filter(|&(k, n)| stated(n) || kept(k)).collect();
    for &n in marks.keys().filter(|n| stated(n) && !changed.contains(*n)) {
        if let Some(k) = (t.position)(n).filter(|&k| !meta.is_unique(k)) {
            unique.insert(k, n);
        }
    }
    let is_unique = |k: usize| unique.contains_key(&k);
    let sensitive = |k: usize| mode.states_sensitive(k) || meta.is_sensitive(k);
    let mut rules = Vec::new();
    let mut own = Vec::new();
    let mut places = Vec::new();
    let mut read: Vec<String> = Vec::new();
    for (set, before, to) in [
        (&def.rules[..], 0, &mut rules),
        (meta.rules(), def.rules.len(), &mut own),
    ] {
        for (k, r) in set.iter().enumerate() {
            let of = rule_reads(r);
            if reads_changed(&of) {
                read.extend(of.into_iter().filter(|n| !changed.contains(n.as_str())));
                places.push(before + k);
                to.push(r.clone());
            }
        }
    }
    read.sort_unstable();
    read.dedup();
    let in_part =
        |n: &str| changed.contains(n) || read.binary_search_by(|r| r.as_str().cmp(n)).is_ok();
    let mut declared: Vec<ColumnDef> = def
        .columns
        .iter()
        .filter(|c| in_part(c.name.as_str()))
        .cloned()
        .collect();
    // A given column of a type is checked as a declared column of its type is.
    for ((g, ty), &k) in given.iter().zip(stored_types).zip(at) {
        if let Some(ty) = ty {
            let mut column = column_def(g.name, ty)?;
            column.field.sensitive = g.sensitive || sensitive(k);
            column.unique = is_unique(k);
            declared.push(column);
        }
    }
    // The part's columns, each with its name: the given columns, and the
    // columns of the table that a rule reads or that the call marks, found by name.
    let mut named: Vec<(usize, &str)> = at.iter().zip(given).map(|(&k, g)| (k, g.name)).collect();
    named.extend(
        read.iter()
            .filter_map(|n| (t.position)(n).map(|k| (k, n.as_str()))),
    );
    named.extend(unique.iter().map(|(&k, &n)| (k, n)));
    named.sort_unstable_by_key(|&(k, _)| k);
    named.dedup_by_key(|&mut (k, _)| k);
    // The metadata of a part whose own rules read what changed, or of which the call
    // marks a column: a column that the part declares stores no type, a column of the
    // table keeps its type, and a given column takes that of its vector.
    let part_meta = (!own.is_empty() || !unique.is_empty()).then(|| {
        let name_at = |i: usize| declared[i].name.as_str();
        let declares = name_index::places(declared.len(), name_at, named.iter().map(|n| n.1));
        meta.compose(
            named
                .iter()
                .zip(declares)
                .map(|(&(k, _), declared)| match columns[k] {
                    _ if declared.is_some() => ColumnPart::new(None, ColumnFacts::default()),
                    Source::X(i) if !mode.states_sensitive(i) => ColumnPart::At(i),
                    Source::X(i) => {
                        let mut facts = meta.facts(i).cloned().unwrap_or_default();
                        facts.sensitive = true;
                        ColumnPart::new(meta.stored_type(i).cloned(), facts)
                    }
                    Source::Given(j) => ColumnPart::new(
                        given[j].inferred_type.clone(),
                        ColumnFacts {
                            sensitive: given[j].sensitive || sensitive(k),
                            ..ColumnFacts::default()
                        },
                    ),
                })
                .collect(),
        )
        .with_rules(own)
        .with_unique(|j| is_unique(named[j].0))
    });
    let marked = at.iter().zip(given).filter(|&(&k, _)| kept(k));
    let marked = marked.map(|(_, g)| g.name.to_string()).collect();
    Ok(Part {
        columns: named.into_iter().map(|(k, _)| k).collect(),
        declared,
        rules,
        meta: part_meta,
        rows: None,
        places,
        marked,
    })
}

/// The declaration against which a given column `name` of the type `ty` is
/// checked: a required column of that type.
fn column_def(name: &str, ty: &FieldType) -> Result<ColumnDef, Vec<ValueError>> {
    let name = Name::column(name).map_err(|_| {
        vec![ValueError {
            code: "column_name",
            path: format!("/{name}"),
            message: crate::name::column_name_text(name),
            ..Default::default()
        }]
    })?;
    Ok(ColumnDef::new(FieldDef::new(name, ty.clone())))
}

/// The problem of a type that `r8set()` states for the column `name`, which
/// the table's type `type_name` declares of the type `declared`, whose levels
/// are withheld where it marks the column `sensitive`.
fn calc_type_declared_problem(
    name: &str,
    declared: &FieldType,
    sensitive: bool,
    type_name: &QualifiedName,
) -> ValueError {
    use crate::rules::fault::{Part, phrase};
    let what = phrase![
        "the type given must be the column's declared type, ",
        Part::Notation(Box::new(declared.clone()), sensitive),
        ", which ",
        Part::TypeName(type_name.to_string()),
        " gives it",
    ];
    ValueError {
        code: "calc_type_declared",
        path: format!("/{name}"),
        segments: vec![crate::problem::Segment::Column(name.to_string())],
        message: what.text(&crate::problem::Neutral),
        problem: Some(crate::problem::Problem::Typed(what)),
        ..Default::default()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{DoubleType, FieldPath, Logic, Operator, RuleDef};
    use crate::table::facts::Fact;

    /// A table type of the columns `columns`, each of doubles, open where
    /// `open`, with the rules `rules`.
    fn table(columns: &[&str], open: bool, rules: Vec<RuleDef>) -> TableDef {
        TableDef {
            name: Name::new("T").expect("a name"),
            description: String::new(),
            version: 1,
            columns: columns
                .iter()
                .map(|c| column_def(c, &double()).expect("a column"))
                .collect(),
            open,
            rules,
            extensions: Default::default(),
        }
    }

    fn double() -> FieldType {
        FieldType::Double(DoubleType::default())
    }

    /// The rule `id`: the column `a` less than the column `b`.
    fn less(id: &str, a: &str, b: &str) -> RuleDef {
        let at = |c: &str| Logic::Path(FieldPath::new(&[c]).expect("a path"));
        RuleDef {
            id: Some(Name::new(id).expect("a name")),
            invariant: Logic::Call {
                op: Operator::Lt,
                args: [at(a), at(b)].into(),
            },
            when: None,
            description: None,
            inherited_from: None,
        }
    }

    #[test]
    fn the_rules_of_a_part_are_chosen_in_time_linear_in_them() {
        crate::wide::assert_linear_at(|n| {
            let names: Vec<String> = (0..n).map(|i| format!("c{i}")).collect();
            let names: Vec<&str> = names.iter().map(String::as_str).collect();
            let rules = names.iter().map(|c| less(&format!("R{c}"), c, "z"));
            let rules: Vec<RuleDef> = rules.collect();
            let def = table(&[], true, vec![]);
            let meta = TableMetadata::empty(n + 1).with_rules(rules);
            let t = Table {
                def: &def,
                declared: &NameIndex::new(0),
                type_name: &QualifiedName::parse("pkg::T").expect("a name"),
                meta: &meta,
                position: &|k| (k == "z").then_some(n),
                held_type: &|_| None,
            };
            let given: Vec<_> = names.iter().map(|c| given(c)).collect();
            let placed = Placed {
                columns: (0..n).map(Source::Given).chain([Source::X(n)]).collect(),
                at: (0..n).collect(),
            };
            let asked = std::cell::Cell::new(0);
            let pending = |_: &str| {
                asked.set(asked.get() + 1);
                false
            };
            let part = part_of(
                &t,
                &given,
                &placed,
                &vec![None; n],
                Mode::Set(None, &[]),
                &pending,
            )
            .expect("a part");
            assert_eq!((part.columns.len(), part.places.len()), (n + 1, n));
            asked.get()
        });
    }

    #[test]
    fn the_facts_that_a_write_drops_are_found_in_time_linear_in_them() {
        crate::wide::assert_names_linear(|names| {
            let n = names.len();
            let mut held = TableMetadata::builder(n);
            for _ in 0..n {
                let unit = Some("mg".to_string());
                let facts = ColumnFacts {
                    unit,
                    ..Default::default()
                };
                held.push(None, facts);
            }
            let held = held.finish();
            let columns: Vec<_> = (0..n).map(Source::Given).collect();
            let name_at = |i: usize| Cow::Owned(format!("c{i}"));
            let lost = |fact: Fact| {
                let (held, after) = (&held, &TableMetadata::empty(n));
                let stated = |i: usize| (names.at(i), fact);
                let changed = HashSet::new();
                let of = (held, after);
                lost_facts(&columns, of, &name_at, &changed, &|_| false, (n, &stated)).len()
            };
            // A statement of the fact states its loss, and one of another does not.
            assert_eq!((lost(Fact::Unit), lost(Fact::Description)), (0, n));
        });
    }

    #[test]
    fn the_places_of_new_columns_are_found_in_time_linear_in_them() {
        crate::wide::assert_names_linear(|names| {
            let p = placed(2, &|_| None, names.len(), |j| names.at(j));
            assert!(p.at.into_iter().eq(2..2 + names.len()));
        });
        // A name given twice takes one place, and the last column of the name.
        let names = ["b", "n", "a", "n", "b"];
        let p = placed(1, &|k| (k == "a").then_some(0), 5, |j| names[j]);
        assert_eq!(p.at, [1, 2, 0, 2, 1]);
        let of = [2, 4, 3].map(Source::Given);
        assert_eq!(p.columns, of);
    }

    /// A column given by its name, of a vector of the default type of its kind.
    fn given(name: &str) -> GivenColumn<'_> {
        GivenColumn {
            name,
            ..Default::default()
        }
    }

    /// [`assign()`] over a value whose columns are `names`, each held as a
    /// column of doubles.
    fn assigned<'m>(
        def: &TableDef,
        meta: &'m TableMetadata,
        names: &[&str],
        g: &[GivenColumn<'_>],
        current: bool,
        call: AssignCall<'_>,
    ) -> Result<Assigned<'m>, NotAssigned> {
        let q = QualifiedName::parse("pkg::T").expect("a name");
        assign(
            def,
            &NameIndex::new(def.columns.len()),
            &q,
            meta,
            &|k| names.iter().position(|n| *n == k),
            &|i| Cow::Owned(names[i].to_string()),
            &|_| Some(double()),
            g,
            current,
            true,
            call,
        )
    }

    /// The problems that refuse a call.
    fn problems(r: Result<Assigned<'_>, NotAssigned>) -> Vec<ValueError> {
        match r {
            Err(NotAssigned::Problems(p)) => p,
            other => panic!("{other:?}"),
        }
    }

    #[test]
    fn a_write_of_one_column_keeps_the_identity_and_checks_that_column_alone() {
        let def = table(&[], true, vec![]);
        let meta = TableMetadata::empty(3);
        let a = assigned(
            &def,
            &meta,
            &["a", "b", "c"],
            &[given("b")],
            true,
            AssignCall::Write,
        )
        .expect("a description");
        assert_eq!(
            a.columns,
            vec![Source::X(0), Source::Given(0), Source::X(2)]
        );
        assert!(a.keeps_identity);
        assert!(matches!(a.meta, Cow::Borrowed(_)));
        assert_eq!(a.stored_types, vec![Some(double())]);
        assert_eq!(a.part.columns, vec![1]);
        assert_eq!(a.part.declared.len(), 1);
        assert_eq!(a.part.declared[0].name.as_str(), "b");
        assert!(a.part.rules.is_empty() && a.part.meta.is_none());
        // A value whose identity is not current gives a value of its own.
        let a = assigned(
            &def,
            &meta,
            &["a", "b", "c"],
            &[given("b")],
            false,
            AssignCall::Write,
        )
        .expect("a description");
        assert!(!a.keeps_identity);
        assert_eq!(a.meta.len(), 3);
    }

    #[test]
    fn the_names_of_a_write_are_decided_before_its_columns() {
        let def = table(&["a"], false, vec![]);
        let meta = TableMetadata::empty(2);
        let removes = |name| GivenColumn {
            removes: true,
            ..given(name)
        };
        let refused = |g: &[GivenColumn<'_>]| match assigned(
            &def,
            &meta,
            &["a", "dose"],
            g,
            true,
            AssignCall::Write,
        ) {
            Err(NotAssigned::Refused(r)) => *r,
            other => panic!("{other:?}"),
        };
        assert_eq!(
            refused(&[removes("a"), given("z")]),
            WriteRefusal::added("z")
        );
        let d = refused(&[given("z"), removes("dose2")]).diagnostic(&crate::problem::RSyntax);
        assert_eq!(d.code, "unknown_column");
        let text = d.render(&crate::problem::RSyntax);
        assert!(
            text.contains("one of the columns") && text.contains("dose"),
            "{text}"
        );
        let d = refused(&[given("a"), removes("a")]).diagnostic(&crate::problem::RSyntax);
        assert_eq!(d.code, "column_removed_by_write");
    }

    /// A declared column that the table lacks goes to its declared place, and
    /// the part names it, and each column that a rule reads with it, there.
    #[test]
    fn the_part_of_an_added_declared_column_is_at_its_place_in_the_result() {
        let mut def = table(&["a", "b"], true, vec![less("ab", "a", "b")]);
        def.columns.iter_mut().for_each(|c| c.required = false);
        let own = less("bz", "b", "z");
        let mut meta = TableMetadata::builder(2);
        meta.push(Some(FieldType::Date), ColumnFacts::default());
        meta.push(None, ColumnFacts::default());
        let meta = meta.finish().with_rules(vec![own]);
        let set = AssignCall::Set {
            facts: None,
            statements: &[],
        };
        let names = ["z", "y"];
        let a = assigned(&def, &meta, &names, &[given("b"), given("a")], true, set)
            .expect("a description");
        let (x, g) = (Source::X, Source::Given);
        assert_eq!(a.columns, vec![g(1), g(0), x(0), x(1)]);
        assert_eq!(a.part.columns, vec![0, 1, 2]);
        assert_eq!(a.part.rules.len(), 1);
        let part = a.part.meta.expect("the metadata of the part");
        assert_eq!(part.rules().len(), 1);
        let types: Vec<_> = (0..3).map(|k| part.stored_type(k)).collect();
        assert_eq!(types, [None, None, Some(&FieldType::Date)]);
    }

    #[test]
    fn a_set_adds_a_column_after_the_others_with_its_type_and_unit() {
        let def = table(&[], true, vec![]);
        let meta = TableMetadata::empty(2);
        let z = GivenColumn {
            unit: Some("mg"),
            inferred_type: Some(FieldType::Date),
            ..given("z")
        };
        let a = assigned(
            &def,
            &meta,
            &["a", "b"],
            &[z],
            true,
            AssignCall::Set {
                facts: None,
                statements: &[],
            },
        )
        .expect("a description");
        assert_eq!(
            a.columns,
            vec![Source::X(0), Source::X(1), Source::Given(0)]
        );
        assert!(!a.keeps_identity);
        assert_eq!(a.meta.stored_type(2), Some(&FieldType::Date));
        assert_eq!(a.meta.facts(2).and_then(|f| f.unit.as_deref()), Some("mg"));
        assert_eq!(a.part.columns, vec![2]);
        // A write gives no unit.
        let a = assigned(
            &def,
            &meta,
            &["a", "b"],
            &[given("a")],
            false,
            AssignCall::Write,
        )
        .expect("a description");
        assert!(a.meta.facts(0).is_none());
    }

    #[test]
    fn a_closed_table_refuses_a_column_that_its_type_does_not_declare() {
        let def = table(&["a", "b"], false, vec![]);
        let meta = TableMetadata::empty(2);
        let e = problems(assigned(
            &def,
            &meta,
            &["a", "b"],
            &[given("z")],
            true,
            AssignCall::Set {
                facts: None,
                statements: &[],
            },
        ));
        assert_eq!(e[0].code, "unknown_column");
        assert_eq!(
            e[0].message,
            "`/z` is not a column of the table's type, which takes `a` and `b` alone."
        );
    }

    #[test]
    fn a_type_stated_for_a_declared_column_is_its_declaration_or_a_problem() {
        let def = table(&["a"], false, vec![]);
        let meta = TableMetadata::empty(1);
        let stated = |ty: FieldType| GivenColumn {
            stated_type: Some(ty),
            ..given("a")
        };
        let e = problems(assigned(
            &def,
            &meta,
            &["a"],
            &[stated(FieldType::Date)],
            true,
            AssignCall::Set {
                facts: None,
                statements: &[],
            },
        ));
        assert_eq!(e[0].code, "calc_type_declared");
        assert_eq!(
            e[0].message,
            "the type given must be the column's declared type, double, which `pkg::T` gives it"
        );
        // The type in the words of each host: `null` in the message, and `NA`
        // in the item of R's refusal.
        let q = QualifiedName::parse("pkg::T").unwrap();
        let admits = FieldType::of_option(double());
        let e = calc_type_declared_problem("a", &admits, false, &q);
        assert_eq!(
            e.message,
            "the type given must be the column's declared type, double or missing, which `pkg::T` gives it"
        );
        assert_eq!(
            crate::diagnostic::problems::Item::of(&e, &crate::problem::RSyntax).requirement(),
            "The type given must be the column's declared type, double or NA, which `pkg::T` gives it."
        );
        // The number of the levels of a column marked `sensitive`.
        let arm = FieldType::Factor {
            levels: ["zq1".into(), "zq2".into()].into(),
            ordered: false,
        };
        let e = calc_type_declared_problem("arm", &arm, true, &q);
        assert_eq!(
            e.message,
            "the type given must be the column's declared type, factor of 2 levels, which `pkg::T` gives it"
        );
        let a = assigned(
            &def,
            &meta,
            &["a"],
            &[stated(double())],
            true,
            AssignCall::Set {
                facts: None,
                statements: &[],
            },
        )
        .expect("a description");
        // A declared column is checked against its declaration and stores no type.
        assert_eq!(a.stored_types, vec![None]);
        assert_eq!(a.part.declared[0].name.as_str(), "a");
        // The dry run refuses the call as the call does, of a vector and of a
        // column that the call computes, and gives no part.
        let q = QualifiedName::parse("pkg::T").expect("a name");
        let names = ["a"];
        for (given, pending) in [
            (vec![stated(FieldType::Date)], vec![]),
            (vec![], vec![stated(FieldType::Date)]),
        ] {
            let e = dry_run(
                &def,
                &NameIndex::new(def.columns.len()),
                &q,
                &meta,
                &|k| names.iter().position(|n| *n == k),
                &|_| Some(double()),
                &given,
                &pending,
                &[],
            )
            .expect_err("a problem");
            assert_eq!(e[0].code, "calc_type_declared");
        }
        let (columns, part) = dry_run(
            &def,
            &NameIndex::new(def.columns.len()),
            &q,
            &meta,
            &|k| names.iter().position(|n| *n == k),
            &|_| Some(double()),
            &[stated(double())],
            &[],
            &[],
        )
        .expect("a part");
        assert_eq!(columns, vec![Source::Given(0)]);
        assert_eq!(part.columns, vec![0]);
    }

    #[test]
    fn a_computed_column_of_another_kind_than_the_column_it_replaces_is_a_problem() {
        let def = table(&[], true, vec![]);
        let meta = TableMetadata::empty(1);
        let computed = GivenColumn {
            computed_type: Some(FieldType::Date),
            ..given("a")
        };
        let e = problems(assigned(
            &def,
            &meta,
            &["a"],
            &[computed],
            true,
            AssignCall::Set {
                facts: None,
                statements: &[],
            },
        ));
        assert_eq!(e[0].code, "column_type_changed");
    }

    #[test]
    fn the_part_holds_the_rules_that_read_a_given_column_and_the_columns_they_read() {
        let def = table(&[], true, vec![less("R", "a", "c"), less("S", "b", "c")]);
        let meta = TableMetadata::empty(3).with_rules(vec![less("O", "c", "a")]);
        let a = assigned(
            &def,
            &meta,
            &["a", "b", "c"],
            &[given("a")],
            true,
            AssignCall::Write,
        )
        .expect("a description");
        assert_eq!(a.part.columns, vec![0, 2]);
        assert_eq!(a.part.rules, vec![less("R", "a", "c")]);
        let own = a.part.meta.as_ref().expect("the own rules");
        assert_eq!(own.rules(), &[less("O", "c", "a")]);
        assert_eq!(own.len(), 2);
        assert_eq!(a.part.places, [0, 2]);
        // The dry run leaves out a rule that reads a column that the call computes.
        let q = QualifiedName::parse("pkg::T").expect("a name");
        let names = ["a", "b", "c"];
        let (_, part) = dry_run(
            &def,
            &NameIndex::new(def.columns.len()),
            &q,
            &meta,
            &|k| names.iter().position(|n| *n == k),
            &|_| Some(double()),
            &[given("a")],
            &[given("c")],
            &[],
        )
        .expect("a part");
        assert!(part.rules.is_empty() && part.meta.is_none());
        assert_eq!(part.columns, vec![0]);
    }

    #[test]
    fn a_write_of_cells_checks_its_rows_alone_where_the_value_is_current() {
        let def = table(&["a", "b"], false, vec![less("R", "a", "b")]);
        let meta = TableMetadata::empty(2);
        let cells = AssignCall::WriteCells { rows: &[7, 2, 7] };
        let a =
            assigned(&def, &meta, &["a", "b"], &[given("a")], true, cells).expect("a description");
        assert_eq!(a.part.rows, Some(vec![2, 7]));
        assert_eq!(a.part.columns, vec![0, 1]);
        assert_eq!(a.columns, vec![Source::Given(0), Source::X(1)]);
        assert!(a.keeps_identity);
        // A value whose identity is not current is checked at every row.
        let a =
            assigned(&def, &meta, &["a", "b"], &[given("a")], false, cells).expect("a description");
        assert_eq!(a.part.rows, None);
        // A write of whole columns is checked at every row.
        let a = assigned(
            &def,
            &meta,
            &["a", "b"],
            &[given("a")],
            true,
            AssignCall::Write,
        )
        .expect("a description");
        assert_eq!(a.part.rows, None);
    }

    #[test]
    fn a_write_of_cells_of_a_unique_column_is_checked_at_every_row() {
        let mut def = table(&["a", "b"], false, vec![]);
        def.columns[0].unique = true;
        let meta = TableMetadata::empty(2);
        let cells = AssignCall::WriteCells { rows: &[0] };
        let a =
            assigned(&def, &meta, &["a", "b"], &[given("a")], true, cells).expect("a description");
        assert_eq!(a.part.rows, None);
        // A unique column outside the part leaves the written rows alone.
        let a =
            assigned(&def, &meta, &["a", "b"], &[given("b")], true, cells).expect("a description");
        assert_eq!(a.part.rows, Some(vec![0]));
    }

    #[test]
    fn stated_facts_replace_those_of_every_column() {
        let def = table(&[], true, vec![]);
        let meta = TableMetadata::empty(2);
        let f = ColumnFacts {
            description: Some("dose".to_string()),
            ..ColumnFacts::default()
        };
        let facts = [ColumnFacts::default(), f.clone()];
        let a = assigned(
            &def,
            &meta,
            &["a", "b"],
            &[given("a")],
            true,
            AssignCall::Set {
                facts: Some(&facts),
                statements: &[],
            },
        )
        .expect("a description");
        assert!(!a.keeps_identity);
        assert_eq!(a.meta.facts(1), Some(&f));
    }

    #[test]
    fn a_write_of_cells_keeps_the_facts_and_a_write_of_a_column_lists_them() {
        let def = table(&[], true, vec![]);
        let dose = ColumnFacts {
            unit: Some("mg".to_string()),
            description: Some("Dose given".to_string()),
            ..ColumnFacts::default()
        };
        let text = ColumnFacts {
            of: Some("dose".to_string()),
            ..ColumnFacts::default()
        };
        let mut b = TableMetadata::builder(2);
        b.push(None, dose.clone());
        b.push(None, text.clone());
        let meta = b.finish();
        let names = ["dose", "dose_text"];
        let cells = AssignCall::WriteCells { rows: &[1] };
        for current in [true, false] {
            let a = assigned(&def, &meta, &names, &[given("dose")], current, cells)
                .expect("a description");
            assert_eq!(a.keeps_identity, current);
            assert_eq!(a.meta.facts(0), Some(&dose));
            assert_eq!(a.meta.facts(1), Some(&text));
            assert!(a.dropped.is_empty());
        }
        for (call, function) in [
            (AssignCall::Write, None),
            (
                AssignCall::Set {
                    facts: None,
                    statements: &[],
                },
                Some("R8::set"),
            ),
        ] {
            let a =
                assigned(&def, &meta, &names, &[given("dose")], true, call).expect("a description");
            assert_eq!((a.meta.facts(0), a.meta.facts(1)), (None, None));
            assert_eq!(a.dropped.function.as_deref(), function);
            assert_eq!(
                a.dropped.columns,
                vec![
                    DroppedFacts {
                        column: "dose".to_string(),
                        loss: Loss::Replaced,
                        facts: vec![
                            (Fact::Unit, "mg".to_string()),
                            (Fact::Description, "Dose given".to_string()),
                        ],
                    },
                    DroppedFacts {
                        column: "dose_text".to_string(),
                        loss: Loss::OfReplaced,
                        facts: vec![(Fact::Of, "dose".to_string())],
                    },
                ]
            );
        }
        // A unit that the call gives in place of another is no fact dropped.
        let g = GivenColumn {
            unit: Some("g"),
            ..given("dose")
        };
        let a = assigned(
            &def,
            &meta,
            &names,
            &[g],
            true,
            AssignCall::Set {
                facts: None,
                statements: &[],
            },
        )
        .expect("a description");
        assert_eq!(a.dropped.columns[0].facts.len(), 1);
        // A unit that the call removes is no drop to report.
        let set = |statements| AssignCall::Set {
            facts: None,
            statements,
        };
        let removed = [Statement {
            column: "dose".to_string(),
            fact: Fact::Unit,
            text: None,
        }];
        let a = assigned(&def, &meta, &names, &[given("dose")], true, set(&removed))
            .expect("a description");
        assert_eq!(a.dropped.columns[0].facts[0].0, Fact::Description);
        // A conversion keeps the facts, and `of` for a column of texts alone.
        let converted = |name, ty| GivenColumn {
            stated_type: Some(ty),
            converts: true,
            ..given(name)
        };
        let whole = [converted("dose", FieldType::Integer(Default::default()))];
        let a = assigned(&def, &meta, &names, &whole, true, set(&[])).expect("a description");
        assert_eq!(
            (a.meta.facts(0), a.meta.facts(1)),
            (Some(&dose), Some(&text))
        );
        assert!(a.dropped.is_empty());
        let factor = [converted(
            "dose_text",
            FieldType::FactorOpen { ordered: false },
        )];
        let a = assigned(&def, &meta, &names, &factor, true, set(&[])).expect("a description");
        assert_eq!(a.dropped.columns[0].loss, Loss::Converted);
        assert_eq!(
            a.dropped.columns[0].facts,
            vec![(Fact::Of, "dose".to_string())]
        );
    }
}
