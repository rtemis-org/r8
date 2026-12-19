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
//! kind of the index, are in the nodes' `meta`. The plan of an as-of and an
//! overlap join names its function and states the ordered match in its labels,
//! and its hash reads the ordered match. The plan that
//! [`super::explain()`] gives and the plan of a run of the same call and
//! tables ([`super::traced()`]) are equal but for their statuses and times.
//!
//! A run records the end of each stage of the core, by its kind, through a
//! [`crate::plan::trace::Clock`]: `check`, `encode`, `match`, `verify`
//! (whether or not the plan has the stage), and `pair`.
//!
//! spec: R8/joins#the-plan

use super::{Join, Matched, MustMatch, Ordered, Relationship, ordered};
use crate::access::Access;
use crate::name::QualifiedName;
use crate::plan::trace::{Stamps, fail_core};
use crate::plan::{Builder, FORMAT, Meta, Plan, hash};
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
            index: m.m.index,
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
/// every node `pending`, with its plan hash
/// ([`crate::plan::hash::Arguments::Join`]), which reads the ordered match of
/// an as-of or an overlap join ([`ordered_match()`]).
pub(super) fn plan_of(facts: &Facts, call: &Join<'_>, info: &PlanCall<'_>) -> Plan {
    let shape = call.ordered.as_ref().and_then(|o| o.shape().ok());
    let args = hash::Arguments::Join {
        x: info.x,
        y: info.y,
        by: &facts.by,
        by_y: &facts.by_y,
        how: call.how.name(),
        relationship: call.relationship.name(),
        must_match: call.must_match.name(),
        suffix_y: call.suffix_y,
        ordered: shape.as_ref().map(|s| ordered_match(s, call)),
    };
    let hash = hash::plan_hash(call.function(), &args, info.lookup);
    stages(call, info.host, Some(facts), Some(hash))
}

/// The ordered match of `shape`, the columns that the call `call` resolves,
/// as the plan hash reads it, with `max_distance` as the call gives it: an
/// integer, a double, or a duration of its unit.
fn ordered_match<'s>(shape: &'s ordered::Shape<'_>, call: &Join<'_>) -> hash::OrderedMatch<'s> {
    use ordered::{MaxDistance, ShapeKind};
    match shape.kind {
        ShapeKind::AsOf { forward, exact } => {
            let given = match &call.ordered {
                Some(Ordered::AsOf(a)) => a.max_distance,
                _ => None,
            };
            let max_distance = given.and_then(|d| match *d {
                MaxDistance::Integer(v) => Some(hash::Distance::Integer(v)),
                MaxDistance::Number(v) => Some(hash::Distance::Double(v)),
                MaxDistance::Duration { value, unit } => Some(hash::Distance::Duration {
                    value,
                    unit: unit.name(),
                }),
                // Refused before the match (`ordered::within()`).
                MaxDistance::Other(_) => None,
            });
            hash::OrderedMatch::AsOf {
                x: shape.x[0],
                y: shape.y[0],
                forward,
                exact,
                max_distance,
            }
        }
        ShapeKind::PointInY(bounds) | ShapeKind::IntervalInX(bounds) => {
            hash::OrderedMatch::Overlap {
                point_in_y: matches!(shape.kind, ShapeKind::PointInY(_)),
                x: &shape.x,
                y: &shape.y,
                bounds: bounds.name(),
            }
        }
    }
}

/// The plan of the join `call` that the core refused, by the stamps of its
/// run: each stage of the core that ended `completed`, the first that did not
/// `failed` with the refusal's `code` and its headline, `message`, and the
/// call `failed` ([`fail_core()`]). The plan states no fact of the data and
/// no hash.
pub fn failed_plan(
    call: &Join<'_>,
    host: &str,
    stamps: &Stamps,
    code: &str,
    message: &str,
) -> Plan {
    let mut plan = stages(call, host, None, None);
    fail_core(&mut plan, stamps, code, message);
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
    let kind = match &call.ordered {
        Some(Ordered::AsOf(_)) => "as-of join",
        Some(Ordered::Overlap(_)) => "overlap join",
        None => "join",
    };
    let label = match keys.as_deref().filter(|k| !k.is_empty()) {
        Some(k) => format!("{} {kind} by {k}", call.how.name()),
        None => format!("{} {kind}", call.how.name()),
    };
    // The ordered match, where the call's arguments name its columns.
    let condition = call
        .ordered
        .as_ref()
        .and_then(|o| o.shape().ok())
        .map(|s| ordered::condition(&s));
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
    let mut b = Builder::new(call.function(), &label, root);
    let check = b.stage("check", String::new(), host, &[], Meta::default());
    let encode = b.stage(
        "encode",
        keys.as_deref()
            .filter(|k| !k.is_empty())
            .map(|k| format!("by {k}"))
            .unwrap_or_default(),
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
        match &condition {
            Some(c) => format!("{}, {c}", call.how.name()),
            None => call.how.name().to_string(),
        },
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
