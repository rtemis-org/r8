//! The runner of `identity` cases: the golden preimage of a type's own
//! digest and its declaration hashes, or the preimage and the hash of a typed
//! function or a trait, or those of a workflow with each declaration that it
//! reaches, each compared with the bytes that the corpus states.

use rtemis_r8::identity::{
    ReachedKind, Strip, declaration_hash, function_preimage, hex, own_preimage, trait_preimage,
    value_declaration_hash, workflow_hash, workflow_preimage,
};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::record::{Declaration, Entry};
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::{DocumentSet, TypeLookup};
use serde_json::{Value, json};

/// Runs one `identity` case.
pub fn run(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    let Some(docs) = ir else {
        return Some("an identity case needs the suite's `ir`".to_string());
    };
    let name = |v: &Value| v.as_str().and_then(|s| QualifiedName::parse(s).ok());
    let input = &case["input"];
    let got = if let Some(f) = name(&input["function"]) {
        let Some(def) = docs.function_of(&f) else {
            return Some(format!("the suite declares no function `{f}`"));
        };
        let bytes = function_preimage(def, docs);
        json!({
            "preimage": hex(&bytes),
            "hash": rtemis_r8::identity::Digest::of(&bytes).to_string(),
        })
    } else if let Some(t) = name(&input["trait"]) {
        let Some(def) = docs.trait_of(&t) else {
            return Some(format!("the suite declares no trait `{t}`"));
        };
        let bytes = trait_preimage(def);
        json!({
            "preimage": hex(&bytes),
            "hash": rtemis_r8::identity::Digest::of(&bytes).to_string(),
        })
    } else if let Some(w) = name(&input["workflow"]) {
        match workflow(docs, &w) {
            Ok(got) => got,
            Err(e) => return Some(e),
        }
    } else {
        let Some(ty) = name(&case["type"]) else {
            return Some(
                "an identity case names a `type`, a function, a trait, or a workflow".to_string(),
            );
        };
        let Some(def) = docs.find(&ty) else {
            return Some(format!("the suite declares no type `{ty}`"));
        };
        json!({
            "preimage": hex(&own_preimage(def, Strip::Declaration)),
            "hash": declaration_hash(&ty, docs).to_string(),
            "value_hash": value_declaration_hash(&ty, docs).to_string(),
        })
    };
    (got != case["expect"]).then(|| format!("identity {got}, expected {}", case["expect"]))
}

/// A registry that holds the types, the traits, the functions, and the
/// workflows of `docs`, or the first problem of one.
pub fn registry(docs: &DocumentSet) -> Result<Registry, String> {
    let mut entries = Vec::new();
    for d in docs
        .documents()
        .iter()
        .filter(|d| d.namespace.as_str() != "R8")
    {
        let all = (d.types.iter().cloned().map(Declaration::Type))
            .chain(d.traits.iter().cloned().map(Declaration::Trait))
            .chain(d.functions.iter().cloned().map(Declaration::Function))
            .chain(d.workflows.iter().cloned().map(Declaration::Workflow));
        entries.extend(all.map(|declaration| Entry {
            namespace: d.namespace.clone(),
            declaration,
        }));
    }
    let r = Registry::new();
    match r.declare_records(entries, "", true) {
        Ok((_, problems)) if problems.is_empty() => Ok(r),
        found => Err(format!("the suite's `ir` is not declared: {found:?}")),
    }
}

/// The preimage of the digest of the workflow `q`, its hash, and what it
/// reaches, as a registry that declares `docs` holds them.
fn workflow(docs: &DocumentSet, q: &QualifiedName) -> Result<Value, String> {
    let snapshot = registry(docs)?.snapshot();
    let doc = snapshot.document_set().namespace(&q.namespace);
    let w = doc.and_then(|d| d.workflows.iter().find(|w| w.name == q.name));
    let w = w.ok_or_else(|| format!("the suite declares no workflow `{q}`"))?;
    let reached = w.reached.iter().map(|r| {
        json!({
            "kind": match r.kind {
                ReachedKind::Type => "type",
                ReachedKind::Function => "function",
                ReachedKind::Generic => "generic",
                ReachedKind::Trait => "trait",
            },
            "name": r.name.to_string(),
            "digest": r.digest.map(|d| d.to_string()),
        })
    });
    Ok(json!({
        "preimage": hex(&workflow_preimage(w)),
        "hash": workflow_hash(w).to_string(),
        "reached": reached.collect::<Vec<_>>(),
    }))
}
