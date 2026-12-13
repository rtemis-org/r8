//! The plan of an unpivot, `r8explain(r8unpivot(...))` in R, and the times
//! of the stages of a run, which `r8bench()` collects.
//!
//! The stages follow from the call: `check` of the arguments, in the host
//! and in the core; `unify`, the stacked columns' kinds, units, zones, and
//! levels checked and their types unified into each value column's type, with
//! the result's columns, metadata, and rules; `keep`, with `drop_missing`
//! alone, the rows of the long form that hold a cell of a value column;
//! `gather`, the cells of the result's columns in the call's order of rows,
//! which labels the stage, in the host's binding; and
//! `assemble`, the value, in the host. Each stage reads the one before. The
//! facts of the data, the rows of `x` and of the result and the result's
//! columns, are in the nodes' `meta`. The plan that [`super::explain()`]
//! gives and the plan of a run of the same call and table
//! ([`super::traced()`]) are equal but for their statuses and times.
//!
//! A run records the end of each stage of the core, by its kind, through a
//! [`crate::plan::trace::Clock`]: `check`, `unify`, and `keep`.
//!
//! spec: R8/reshape#the-plan

use serde_json::json;

use super::{Checked, Columns, Unpivot};
use crate::access::Access;
use crate::canonical::text_hash;
use crate::identity::declaration_hash;
use crate::message::pluralize;
use crate::metadata::ColumnKind;
use crate::name::QualifiedName;
use crate::plan::trace::{Stamps, fail_core};
use crate::plan::{Builder, FORMAT, Meta, Plan};
use crate::rules::TypeLookup;
use crate::rules::parallel::threads_for;

/// What the plan of an unpivot takes from its host.
#[derive(Clone, Copy)]
pub struct PlanCall<'a> {
    /// The type of `x`.
    pub x: &'a QualifiedName,
    /// The host's language, as an engine's name: `r`.
    pub host: &'a str,
    /// The declaration of the table's type, for the plan hash.
    pub lookup: &'a dyn TypeLookup,
}

/// The facts of the data of an unpivot that its plan states: the rows of `x`
/// and of the result, the result's columns, and whether the scan of `keep`
/// reads arrays of numbers on the call's threads.
#[derive(Debug, Clone, Copy)]
pub(super) struct Facts {
    rows: u64,
    rows_after: u64,
    columns: u64,
    numbers: bool,
}

impl Facts {
    /// The facts of the checked unpivot `c`, of `rows_after` rows.
    pub(super) fn of<'a, A: Access<'a>>(c: &Checked<'a, A>, rows_after: usize) -> Facts {
        Facts {
            rows: c.x_rows as u64,
            rows_after: rows_after as u64,
            columns: c.columns.len() as u64,
            numbers: c
                .cols
                .keys
                .iter()
                .enumerate()
                .all(|(i, key)| match ColumnKind::of(&key.ty) {
                    Some(ColumnKind::Double) => c.cols.doubles(i).is_some(),
                    Some(ColumnKind::Integer) => c.cols.integers(i).is_some(),
                    _ => false,
                }),
        }
    }
}

/// The groups of the call, each its value column's name, `None` for the one
/// group of a call without a list, and its stacked columns.
fn groups<'c>(call: &Unpivot<'c>) -> Vec<(Option<&'c str>, &'c [&'c str])> {
    match call.columns {
        Columns::One(c) => vec![(None, c)],
        Columns::Groups(gs) => gs.iter().map(|g| (Some(g.name), g.columns)).collect(),
    }
}

/// The plan of the unpivot `call` that the core checked, with the facts
/// `facts`, every node `pending`.
pub(super) fn plan_of(facts: &Facts, call: &Unpivot<'_>, info: &PlanCall<'_>) -> Plan {
    let hash = text_hash(&json!({
        "format": FORMAT,
        "function": "R8::unpivot",
        "x": declaration_hash(info.x, info.lookup).to_string(),
        "columns": groups(call),
        "names_to": call.names_to,
        "values_to": call.values_to,
        "labels": call.labels,
        "drop_missing": call.drop_missing,
        "row_order": call.row_order.name(),
    }));
    stages(call, info.host, Some(facts), Some(hash))
}

/// The plan of the unpivot `call` that the core refused, by the stamps of
/// its run: each stage of the core that ended `completed`, the first that did
/// not `failed` with the refusal's `code` and its headline, `message`, and the
/// call `failed`. The plan states no fact of the data and no hash.
pub fn failed_plan(
    call: &Unpivot<'_>,
    host: &str,
    stamps: &Stamps,
    code: &str,
    message: &str,
) -> Plan {
    let mut plan = stages(call, host, None, None);
    fail_core(&mut plan, stamps, code, message);
    plan
}

/// The stages of an unpivot plan, with the facts of the data where the core
/// checked the call.
fn stages(call: &Unpivot<'_>, host: &str, facts: Option<&Facts>, hash: Option<String>) -> Plan {
    let threads = |rows: u64| Some(threads_for(rows as usize, call.threads) > 1);
    let groups = groups(call);
    let k = groups.first().map_or(0, |(_, c)| c.len());
    let columns = pluralize(k as u64, "column", "columns");
    let label = match groups.len() {
        1 => format!("unpivot of {columns}"),
        n => format!("unpivot of {n} entries of {columns}"),
    };
    let into = match call.columns {
        Columns::One(_) => call.values_to.unwrap_or(super::VALUE).to_string(),
        Columns::Groups(gs) => gs.iter().map(|g| g.name).collect::<Vec<_>>().join(", "),
    };
    let root = Meta {
        engine: Some("rust".into()),
        path: Some("rust".into()),
        format: Some(FORMAT),
        plan_hash: hash,
        n_threads: Some(call.threads.max(1) as u64),
        rows: facts.map(|f| f.rows),
        rows_after: facts.map(|f| f.rows_after),
        columns: facts.map(|f| f.columns),
        ..Meta::default()
    };
    let mut b = Builder::new("R8::unpivot", &label, root);
    let check = b.stage("check", String::new(), host, &[], Meta::default());
    let unify = b.stage(
        "unify",
        format!("into {into}"),
        "rust",
        &[check],
        Meta {
            rows: facts.map(|f| f.rows),
            ..Meta::default()
        },
    );
    let before_gather = if call.drop_missing {
        b.stage(
            "keep",
            "drop_missing".to_string(),
            "rust",
            &[unify],
            Meta {
                rows_after: facts.map(|f| f.rows_after),
                threads: facts.and_then(|f| {
                    if f.numbers {
                        threads(f.rows)
                    } else {
                        Some(false)
                    }
                }),
                ..Meta::default()
            },
        )
    } else {
        unify
    };
    let gather = b.stage(
        "gather",
        call.row_order.name().to_string(),
        "rust",
        &[before_gather],
        Meta {
            rows_after: facts.map(|f| f.rows_after),
            columns: facts.map(|f| f.columns),
            threads: facts.and_then(|f| threads(f.rows_after)),
            ..Meta::default()
        },
    );
    b.stage("assemble", String::new(), host, &[gather], Meta::default());
    Plan { nodes: b.nodes }
}
