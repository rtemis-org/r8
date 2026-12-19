//! The times of the stages of a traced run of a table function in the core,
//! which `r8bench()` collects, and their record in the run's plan.
//!
//! A function of the core records the end of each of its stages through a
//! [`Clock`], by the stage's kind, written without `r8.`: the call that no
//! collector watches takes `()`, whose laps compile to nothing, and a traced
//! run takes [`Stamps`]. [`stamp_core()`] gives the stages of the plan that
//! the core ended their times, each from the end of the one before, and
//! [`fail_core()`] marks the stage where a refusal arose. A lap of a kind that
//! the plan lacks marks no stage.
//!
//! spec: R8/joins#the-plan, R8/reshape#the-plan

use std::time::Instant;

use super::{Plan, Status};

/// Where a run of the core records the end of each stage.
pub trait Clock {
    /// Records the end of the stage of kind `stage`.
    fn lap(&mut self, stage: &'static str);
}

/// The clock of a call that no collector watches, which records nothing.
impl Clock for () {
    #[inline(always)]
    fn lap(&mut self, _: &'static str) {}
}

/// The times of a traced run of the core: its entry, the end of each stage,
/// and its exit.
#[derive(Debug, Clone)]
pub struct Stamps {
    /// The core's entry.
    pub entered: Instant,
    /// The end of each stage that ended, by its kind, in order.
    pub laps: Vec<(&'static str, Instant)>,
    /// The core's exit, with the result or the refusal.
    pub left: Option<Instant>,
}

impl Stamps {
    /// Stamps whose clock starts at the call of `now()`.
    pub fn now() -> Stamps {
        Stamps {
            entered: Instant::now(),
            laps: Vec::with_capacity(8),
            left: None,
        }
    }

    /// The end of the stage of kind `stage`, where it ended.
    pub fn at(&self, stage: &str) -> Option<Instant> {
        self.laps.iter().find(|(k, _)| *k == stage).map(|(_, t)| *t)
    }
}

impl Clock for Stamps {
    fn lap(&mut self, stage: &'static str) {
        self.laps.push((stage, Instant::now()));
    }
}

/// The place among a plan's nodes of its stage of kind `kind`, written
/// without `r8.`.
pub fn stage_of(plan: &Plan, kind: &str) -> Option<usize> {
    plan.nodes
        .iter()
        .position(|n| n.kind.strip_prefix("r8.") == Some(kind))
}

/// The kind of the node `i` of `plan`, without `r8.`.
fn kind_of(plan: &Plan, i: usize) -> &str {
    let k = &plan.nodes[i].kind;
    k.strip_prefix("r8.").unwrap_or(k)
}

/// Marks the plan of a run that the core refused by its stamps: the call
/// `failed`, each stage that ended `completed`, and the first that did not
/// `failed` with the refusal's `code` and its headline, `message`.
pub fn fail_core(plan: &mut Plan, stamps: &Stamps, code: &str, message: &str) {
    plan.nodes[0].status = Status::Failed;
    for i in 1..plan.nodes.len() {
        if stamps.at(kind_of(plan, i)).is_some() {
            plan.nodes[i].status = Status::Completed;
        } else {
            plan.nodes[i].status = Status::Failed;
            plan.nodes[i].meta.message = Some(message.to_string());
            plan.nodes[i].meta.code = Some(code.to_string());
            break;
        }
    }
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

/// Records the times of the stages that the core ended in `plan` from
/// `stamps`, where `before` is the seconds from the call's start to the
/// core's entry: the stages in order, the first from the call's start, each
/// other from the end of the one before, to its lap, up to the first stage
/// without one; a stage that failed ends at the core's exit. Gives the end of
/// the last stage that ended.
pub fn stamp_core(plan: &mut Plan, stamps: &Stamps, before: f64) -> f64 {
    let at = |t: Instant| before + t.saturating_duration_since(stamps.entered).as_secs_f64();
    let mut prev = 0.0;
    for i in 1..plan.nodes.len() {
        let failed = plan.nodes[i].status == Status::Failed;
        let end = match (stamps.at(kind_of(plan, i)), failed, stamps.left) {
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
