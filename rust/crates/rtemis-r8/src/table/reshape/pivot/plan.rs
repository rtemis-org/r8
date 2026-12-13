//! The plan of a pivot, `r8explain(r8pivot(...))` in R, and the times of the
//! stages of a run, which `r8bench()` collects.
//!
//! The stages follow from the call: `check` of the arguments, in the host and
//! in the core, with the aggregates compiled; `group`, the rows grouped by the
//! id columns and by the names column; `place`, each row placed in its cell,
//! with the result's columns, types, metadata, and rules; `aggregate`, with
//! `aggregates` alone, the entries computed over the rows of each cell and,
//! where a cell that no row gives takes it, over no rows; `gather`, the cells
//! of the result's columns, in the host's binding; and `assemble`, the value,
//! in the host. Each stage reads the one before. The facts of the data, the
//! rows of `x` and of the result, the names, and the result's columns, are in
//! the nodes' `meta`, with the typed functions that the aggregates call and
//! the language of each body, which decide the call's engine; the plan hash
//! covers their declarations. The plan that [`super::explain()`] gives and the
//! plan of a run of the same call and table ([`super::traced()`]) are equal
//! but for their statuses and times.
//!
//! A run records the end of each stage of the core, by its kind, through a
//! [`crate::plan::trace::Clock`]: `check`, `group`, and `place`; the binding
//! stamps `aggregate`, `gather`, and `assemble`.
//!
//! spec: R8/reshape#the-plan

use serde_json::json;

use super::{Checked, Pivot};
use crate::access::Access;
use crate::canonical::text_hash;
use crate::identity::declaration_hash;
use crate::message::{Body, Path, Place, pluralize};
use crate::name::QualifiedName;
use crate::plan::trace::{Stamps, fail_core};
use crate::plan::{Builder, FORMAT, FunctionMeta, Meta, Plan, language, typed_function_hash};
use crate::rules::TypeLookup;
use crate::rules::parallel::threads_for;

/// What the plan of a pivot takes from its host.
#[derive(Clone, Copy)]
pub struct PlanCall<'a> {
    /// The type of `x`.
    pub x: &'a QualifiedName,
    /// The host's language, as an engine's name: `r`.
    pub host: &'a str,
    /// The declarations of the table's type and of the aggregates, for the
    /// plan hash and the checks.
    pub lookup: &'a dyn TypeLookup,
    /// Whether a package registered the body of a typed function in compiled
    /// code.
    pub in_rust: &'a dyn Fn(&QualifiedName) -> bool,
}

/// The facts of the data of a pivot that its plan states: the rows of `x` and
/// of the result, the names, and the result's columns.
#[derive(Debug, Clone, Copy)]
pub(super) struct Facts {
    rows: u64,
    rows_after: u64,
    names: u64,
    columns: u64,
}

impl Facts {
    /// The facts of the checked pivot `c`.
    pub(super) fn of<'a, A: Access<'a>>(c: &Checked<'a, A>) -> Facts {
        let p = &c.pivoted;
        Facts {
            rows: p.x_rows as u64,
            rows_after: p.rows as u64,
            names: p.names.len() as u64,
            columns: p.columns.len() as u64,
        }
    }
}

/// The value columns of the call, or the names of its entries of aggregates.
fn values(call: &Pivot<'_>) -> Vec<String> {
    match (call.values_from, call.aggregates) {
        (Some(v), _) => v.iter().map(|c| c.to_string()).collect(),
        (None, Some(a)) => a.iter().map(|e| e.name.to_string()).collect(),
        (None, None) => Vec::new(),
    }
}

/// The typed functions that the aggregates of `call` call, each once, in the
/// order of the entries.
fn functions(call: &Pivot<'_>) -> Vec<QualifiedName> {
    let mut out: Vec<QualifiedName> = Vec::new();
    for e in call.aggregates.unwrap_or_default() {
        for f in crate::rules::calls(e.expr) {
            if !out.contains(&f) {
                out.push(f);
            }
        }
    }
    out
}

/// The plan of the pivot `call` that the core checked, with the facts
/// `facts`, every node `pending`.
pub(super) fn plan_of(facts: &Facts, call: &Pivot<'_>, info: &PlanCall<'_>) -> Plan {
    let functions = functions(call);
    let bodies: Vec<Body> = functions
        .iter()
        .map(|f| Body {
            function: f.to_string(),
            in_rust: (info.in_rust)(f),
        })
        .collect();
    let hash = text_hash(&json!({
        "format": FORMAT,
        "function": "R8::pivot",
        "x": declaration_hash(info.x, info.lookup).to_string(),
        "names_from": call.names_from,
        "values_from": call.values_from,
        "aggregates": call.aggregates.map(|a| a
            .iter()
            .map(|e| json!({ "name": e.name, "expr": e.expr, "type": e.ty }))
            .collect::<Vec<_>>()),
        "by": call.by,
        "separator": call.separator,
        "functions": functions
            .iter()
            .map(|f| (f.to_string(), typed_function_hash(f, info.lookup)))
            .collect::<serde_json::Map<String, serde_json::Value>>(),
    }));
    stages(call, info.host, Some(facts), Some(hash), bodies)
}

/// The plan of the pivot `call` that the core refused, by the stamps of its
/// run: each stage of the core that ended `completed`, the first that did not
/// `failed` with the refusal's `code` and its headline, `message`, and the
/// call `failed`. The plan states no fact of the data, no hash, and no typed
/// function.
pub fn failed_plan(
    call: &Pivot<'_>,
    host: &str,
    stamps: &Stamps,
    code: &str,
    message: &str,
) -> Plan {
    let mut plan = stages(call, host, None, None, Vec::new());
    fail_core(&mut plan, stamps, code, message);
    plan
}

/// The stages of a pivot plan, with the facts of the data where the core
/// checked the call, and the bodies of the typed functions that the
/// aggregates call.
fn stages(
    call: &Pivot<'_>,
    host: &str,
    facts: Option<&Facts>,
    hash: Option<String>,
    bodies: Vec<Body>,
) -> Plan {
    let threads = |rows: u64| Some(threads_for(rows as usize, call.threads) > 1);
    let values = values(call);
    let label = format!(
        "pivot of {} by {}",
        if call.aggregates.is_some() {
            pluralize(values.len() as u64, "aggregate", "aggregates")
        } else {
            pluralize(values.len() as u64, "value column", "value columns")
        },
        call.names_from
    );
    let functions = bodies
        .iter()
        .map(|b| FunctionMeta {
            name: b.function.clone(),
            language: language(b.in_rust, host).into(),
            ..FunctionMeta::default()
        })
        .collect();
    let place = Place {
        path: Path::Rust,
        bodies,
    };
    let root = Meta {
        engine: Some(place.engine().name(host)),
        path: Some("rust".into()),
        format: Some(FORMAT),
        plan_hash: hash,
        n_threads: Some(call.threads.max(1) as u64),
        rows: facts.map(|f| f.rows),
        rows_after: facts.map(|f| f.rows_after),
        columns: facts.map(|f| f.columns),
        functions,
        ..Meta::default()
    };
    let mut b = Builder::new("R8::pivot", &label, root);
    let check = b.stage("check", String::new(), host, &[], Meta::default());
    let group = b.stage(
        "group",
        match call.by {
            Some(by) => format!("by {}", by.join(", ")),
            None => "by default".to_string(),
        },
        "rust",
        &[check],
        Meta {
            rows: facts.map(|f| f.rows),
            rows_after: facts.map(|f| f.rows_after),
            threads: facts.and_then(|f| threads(f.rows)),
            ..Meta::default()
        },
    );
    let place = b.stage(
        "place",
        facts.map_or_else(String::new, |f| pluralize(f.names, "name", "names")),
        "rust",
        &[group],
        Meta {
            rows: facts.map(|f| f.rows),
            threads: Some(false),
            ..Meta::default()
        },
    );
    let before_gather = if call.aggregates.is_some() {
        b.stage(
            "aggregate",
            values.join(", "),
            "rust",
            &[place],
            Meta {
                rows: facts.map(|f| f.rows),
                threads: facts.and_then(|f| threads(f.rows)),
                ..Meta::default()
            },
        )
    } else {
        place
    };
    let gather = b.stage(
        "gather",
        String::new(),
        "rust",
        &[before_gather],
        Meta {
            rows_after: facts.map(|f| f.rows_after),
            columns: facts.map(|f| f.columns),
            ..Meta::default()
        },
    );
    b.stage("assemble", String::new(), host, &[gather], Meta::default());
    Plan { nodes: b.nodes }
}
