//! The plan of a join, `r8explain(r8join(...))` in R, and the times of the
//! stages of a run, which `r8bench()` collects.
//!
//! The stages are fixed by the call: `check` of the arguments, in the host;
//! `encode`, the keys of both tables read and encoded as one key for each
//! row; `match`, the rows of `y` that each row of `x` matches, by an index of
//! `y`; `verify`, the checks of `relationship` and `must_match`, where the
//! call checks a match ([`verifies()`]); `pair`, the rows of the result;
//! `gather`, its columns, in the host's binding; and `assemble`, the value, in
//! the host. Each stage reads the one before. The facts of the data, the rows
//! of each table and of the result, the rows of `x` that match none, and the
//! kind of the index, are in the nodes' `meta`. The plan that
//! [`super::explain()`] gives and the plan of a run of the same call and
//! tables ([`super::traced()`]) are equal but for their statuses and times.
//!
//! A run records the end of each stage of the core through a [`Clock`]: the
//! join of a call that no collector watches takes `()`, whose laps compile to
//! nothing, and a traced run takes [`Stamps`].
//!
//! spec: R8/joins#the-plan

use std::time::Instant;

use serde_json::json;

use super::{Join, Matched, MustMatch, Relationship};
use crate::access::Access;
use crate::canonical::{declaration_hash, text_hash};
use crate::name::QualifiedName;
use crate::plan::{Builder, FORMAT, Meta, Plan, Status};
use crate::rules::TypeLookup;
use crate::rules::parallel::threads_for;

/// What the plan of a join takes from its host.
#[derive(Clone, Copy)]
pub struct PlanCall<'a> {
    /// The type of `x`.
    pub x: &'a QualifiedName,
    /// The type of `y`.
    pub y: &'a QualifiedName,
    /// The host's language, as an engine's name: `r`.
    pub host: &'a str,
    /// The declarations of the tables' types, for the plan hash.
    pub lookup: &'a dyn TypeLookup,
}

/// The end of a stage of the core, in the order of the stages.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Lap {
    /// The arguments checked, the end of `check`.
    Checked,
    /// The keys read and encoded, the end of `encode`.
    Encoded,
    /// The matches of the rows of `x` found and counted, the end of `match`.
    Matched,
    /// The checks of the matches passed, the end of `verify`; the end of
    /// `match` where the call checks no match.
    Verified,
    /// The rows of the result found, the end of `pair`.
    Paired,
}

/// Where a join records the end of each stage of the core.
pub trait Clock {
    /// Records the end of the stage `lap`.
    fn lap(&mut self, lap: Lap);
}

/// The clock of a call that no collector watches, which records nothing.
impl Clock for () {
    #[inline(always)]
    fn lap(&mut self, _: Lap) {}
}

/// The times of a traced run of the core: its entry, the end of each stage,
/// and its exit.
#[derive(Debug, Clone, Copy)]
pub struct Stamps {
    /// The core's entry.
    pub entered: Instant,
    /// The end of each stage, by [`Lap`]; `None` for a stage that did not
    /// end.
    pub laps: [Option<Instant>; 5],
    /// The core's exit, with the result or the refusal.
    pub left: Option<Instant>,
}

impl Stamps {
    /// Stamps whose clock starts at the call of `now()`.
    pub fn now() -> Stamps {
        Stamps {
            entered: Instant::now(),
            laps: [None; 5],
            left: None,
        }
    }

    /// The end of the stage `lap`, where it ended.
    pub fn at(&self, lap: Lap) -> Option<Instant> {
        self.laps[lap as usize]
    }
}

impl Clock for Stamps {
    fn lap(&mut self, lap: Lap) {
        self.laps[lap as usize] = Some(Instant::now());
    }
}

/// Whether the call checks a match: a `relationship` other than
/// `many_to_many` in a join that is not a semi or an anti join, or a
/// `must_match` other than `none`.
pub fn verifies(call: &Join<'_>) -> bool {
    (!call.how.filters() && call.relationship != Relationship::ManyToMany)
        || call.must_match != MustMatch::None
}

/// The facts of the data of a join that its plan states: the keys, the rows
/// of each table and of the result, the rows of `x` that match none, the
/// columns of the result, and the kind of the index of `y`.
#[derive(Debug, Clone)]
pub(super) struct Facts {
    by: Vec<String>,
    by_y: Vec<String>,
    rows: u64,
    rows_y: u64,
    rows_after: u64,
    unmatched: u64,
    columns: u64,
    index: &'static str,
}

impl Facts {
    /// The facts of the join `call` that `m` matched.
    pub(super) fn of<'a, A: Access<'a>>(m: &Matched<'_, 'a, A>, call: &Join<'_>) -> Facts {
        let names = |k: &crate::rules::key_cells::KeyColumns<'a, A>| -> Vec<String> {
            k.keys.iter().map(|c| c.name.clone()).collect()
        };
        Facts {
            by: names(m.xs),
            by_y: names(m.ys),
            rows: m.xs.rows as u64,
            rows_y: m.ys.rows as u64,
            rows_after: m.rows as u64,
            unmatched: m.counts.unmatched,
            columns: if call.how.filters() {
                m.xs.names.len()
            } else {
                m.columns.len()
            } as u64,
            index: m.m.index.kind(),
        }
    }
}

/// The keys of a join as its labels write them: `patient_id`, or
/// `patient_id = id` for a key of `y` of another name, comma-separated.
fn keys_text<S: AsRef<str>>(by: &[S], by_y: &[S]) -> String {
    by.iter()
        .zip(by_y)
        .map(|(a, b)| {
            let (a, b) = (a.as_ref(), b.as_ref());
            if a == b {
                a.to_string()
            } else {
                format!("{a} = {b}")
            }
        })
        .collect::<Vec<_>>()
        .join(", ")
}

/// The plan of the join `call` that the core matched with the facts `facts`,
/// every node `pending`.
pub(super) fn plan_of(facts: &Facts, call: &Join<'_>, info: &PlanCall<'_>) -> Plan {
    let hash = text_hash(&json!({
        "format": FORMAT,
        "function": "R8::join",
        "x": declaration_hash(info.x, info.lookup),
        "y": declaration_hash(info.y, info.lookup),
        "by": facts.by,
        "by_y": facts.by_y,
        "how": call.how.name(),
        "relationship": call.relationship.name(),
        "must_match": call.must_match.name(),
        "suffix_y": call.suffix_y,
    }));
    stages(call, info.host, Some(facts), Some(hash))
}

/// The plan of the join `call` that the core refused, by the stamps of its
/// run: each stage of the core that ended `completed`, the first that did not
/// `failed` with `message`, and the call `failed`. The plan states no fact of
/// the data and no hash.
pub fn failed_plan(call: &Join<'_>, host: &str, stamps: &Stamps, message: &str) -> Plan {
    let mut plan = stages(call, host, None, None);
    plan.nodes[0].status = Status::Failed;
    for (i, lap) in core_stages(&plan) {
        if stamps.at(lap).is_some() {
            plan.nodes[i].status = Status::Completed;
        } else {
            plan.nodes[i].status = Status::Failed;
            plan.nodes[i].meta.message = Some(message.to_string());
            break;
        }
    }
    plan
}

/// The stages of a join plan, with the facts of the data where the core
/// matched the keys.
fn stages(call: &Join<'_>, host: &str, facts: Option<&Facts>, hash: Option<String>) -> Plan {
    let threads = |rows: u64| Some(threads_for(rows as usize, call.threads) > 1);
    let keys = match (facts, call.by) {
        (Some(f), _) => Some(keys_text(&f.by, &f.by_y)),
        (None, Some(by)) => Some(keys_text(by, call.by_y.unwrap_or(by))),
        (None, None) => None,
    };
    let label = match &keys {
        Some(k) => format!("{} join by {k}", call.how.name()),
        None => format!("{} join", call.how.name()),
    };
    let root = Meta {
        engine: Some("rust".into()),
        path: Some("rust".into()),
        format: Some(FORMAT),
        plan_hash: hash,
        n_threads: Some(call.threads.max(1) as u64),
        keys: facts.map(|f| f.by.clone()).unwrap_or_default(),
        rows: facts.map(|f| f.rows),
        rows_y: facts.map(|f| f.rows_y),
        rows_after: facts.map(|f| f.rows_after),
        unmatched: facts.map(|f| f.unmatched),
        columns: facts.map(|f| f.columns),
        index: facts.map(|f| f.index.to_string()),
        ..Meta::default()
    };
    let mut b = Builder::new("R8::join", &label, root);
    let check = b.stage("check", String::new(), host, &[], Meta::default());
    let encode = b.stage(
        "encode",
        keys.as_ref().map(|k| format!("by {k}")).unwrap_or_default(),
        "rust",
        &[check],
        Meta {
            keys: facts.map(|f| f.by.clone()).unwrap_or_default(),
            rows: facts.map(|f| f.rows),
            rows_y: facts.map(|f| f.rows_y),
            threads: facts.and_then(|f| threads(f.rows.max(f.rows_y))),
            ..Meta::default()
        },
    );
    let matched = b.stage(
        "match",
        call.how.name().to_string(),
        "rust",
        &[encode],
        Meta {
            index: facts.map(|f| f.index.to_string()),
            unmatched: facts.map(|f| f.unmatched),
            threads: facts.and_then(|f| threads(f.rows)),
            ..Meta::default()
        },
    );
    let before_pair = if verifies(call) {
        let mut checks = Vec::new();
        if !call.how.filters() && call.relationship != Relationship::ManyToMany {
            checks.push(call.relationship.name().to_string());
        }
        if call.must_match != MustMatch::None {
            checks.push(format!("must_match {}", call.must_match.name()));
        }
        b.stage(
            "verify",
            checks.join(", "),
            "rust",
            &[matched],
            Meta::default(),
        )
    } else {
        matched
    };
    let pair = b.stage(
        "pair",
        String::new(),
        "rust",
        &[before_pair],
        Meta {
            rows_after: facts.map(|f| f.rows_after),
            threads: facts.and_then(|f| threads(f.rows)),
            ..Meta::default()
        },
    );
    let gather = b.stage(
        "gather",
        String::new(),
        "rust",
        &[pair],
        Meta {
            columns: facts.map(|f| f.columns),
            ..Meta::default()
        },
    );
    b.stage("assemble", String::new(), host, &[gather], Meta::default());
    Plan { nodes: b.nodes }
}

/// The place among a join plan's nodes of its stage of kind `kind`, written
/// without `r8.`.
pub fn stage_of(plan: &Plan, kind: &str) -> Option<usize> {
    plan.nodes
        .iter()
        .position(|n| n.kind.strip_prefix("r8.") == Some(kind))
}

/// The stages of a join plan that end at a lap of the core, in order, each
/// with its place and its lap: `match` ends at [`Lap::Verified`] where the
/// plan has no `verify`.
fn core_stages(plan: &Plan) -> Vec<(usize, Lap)> {
    let verify = stage_of(plan, "verify").is_some();
    [
        ("check", Lap::Checked),
        ("encode", Lap::Encoded),
        ("match", if verify { Lap::Matched } else { Lap::Verified }),
        ("verify", Lap::Verified),
        ("pair", Lap::Paired),
    ]
    .into_iter()
    .filter_map(|(kind, lap)| stage_of(plan, kind).map(|i| (i, lap)))
    .collect()
}

/// Records the work of the stage of kind `kind` from `start` to `end`,
/// seconds from the call's start, and marks it `completed`.
pub fn stamp(plan: &mut Plan, kind: &str, start: f64, end: f64) {
    if let Some(i) = stage_of(plan, kind) {
        let n = &mut plan.nodes[i];
        n.t_start = Some(start);
        n.t_end = Some(end);
        n.meta.busy = Some(end - start);
        n.status = Status::Completed;
    }
}

/// Records the times of the stages of the core in `plan` from `stamps`, where
/// `before` is the seconds from the call's start to the core's entry: `check`
/// from the call's start, each other stage from the end of the one before, to
/// its lap; a stage that failed ends at the core's exit. Gives the end of the
/// last stage that ended.
pub fn stamp_core(plan: &mut Plan, stamps: &Stamps, before: f64) -> f64 {
    let at = |t: Instant| before + t.saturating_duration_since(stamps.entered).as_secs_f64();
    let mut prev = 0.0;
    for (i, lap) in core_stages(plan) {
        let failed = plan.nodes[i].status == Status::Failed;
        let end = match (stamps.at(lap), failed, stamps.left) {
            (Some(t), _, _) => at(t),
            (None, true, Some(t)) => at(t),
            _ => break,
        };
        let n = &mut plan.nodes[i];
        n.t_start = Some(prev);
        n.t_end = Some(end);
        n.meta.busy = Some(end - prev);
        if !failed {
            n.status = Status::Completed;
        }
        prev = end;
        if failed {
            break;
        }
    }
    prev
}

/// Marks the call of `plan` `status`, from 0 to `end`, seconds from its
/// start; a stage that did not end stays `pending`.
pub fn finish(plan: &mut Plan, status: Status, end: f64) {
    if let Some(root) = plan.nodes.first_mut() {
        if root.status != Status::Failed {
            root.status = status;
        }
        root.t_start = Some(0.0);
        root.t_end = Some(end);
    }
}
