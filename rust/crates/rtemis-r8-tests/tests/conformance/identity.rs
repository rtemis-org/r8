//! The runner of `identity` cases: the golden preimage of a type's own
//! digest and its declaration hashes, or the preimage and the hash of a typed
//! function or a trait, each compared with the bytes that the corpus states.

use rtemis_r8::identity::{
    Strip, declaration_hash, function_preimage, hex, own_preimage, trait_preimage,
    value_declaration_hash,
};
use rtemis_r8::name::QualifiedName;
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
    } else {
        let Some(ty) = name(&case["type"]) else {
            return Some("an identity case names a `type`, a function, or a trait".to_string());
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
