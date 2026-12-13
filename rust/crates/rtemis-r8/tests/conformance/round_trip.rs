//! The round trips of the corpus's IR documents through the JSON of another
//! language: each set of IR documents that reads, written as JavaScript's
//! `JSON.stringify(JSON.parse(text))` writes it ([`javascript`]), reads to
//! the same typed IR and the same declaration hashes. Where
//! `target/conformance/javascript/round-trip.jsonl` holds the texts that
//! Node writes (`node conformance/tools/reference-canonical.mjs --round-trip
//! <suite>...`), each text is the one that [`javascript`] writes.
//! spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type

use std::path::Path;

use rtemis_r8::identity::{declaration_hash, value_declaration_hash};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::{DocumentSet, NoLookup};
use serde_json::Value;

/// The sets of IR documents of a suite, each by its place: `ir`, the suite's
/// own, and `case:<id>`, the input of a case of `declare`, `refine`, or
/// `update`.
pub fn documents(suite: &Value) -> Vec<(String, Vec<Value>)> {
    let set = |v: &Value| match v {
        Value::Array(a) => a.clone(),
        one => vec![one.clone()],
    };
    let mut out = Vec::new();
    if let Some(ir) = suite.get("ir") {
        out.push(("ir".to_string(), set(ir)));
    }
    for case in suite["cases"].as_array().into_iter().flatten() {
        if matches!(case["op"].as_str(), Some("declare" | "refine" | "update")) {
            let id = case["id"].as_str().unwrap_or_default();
            out.push((format!("case:{id}"), set(&case["input"])));
        }
    }
    out
}

/// The text of `v` as JavaScript's `JSON.stringify(JSON.parse(text))`
/// writes it: every number a double, written by `Number.prototype.toString`
/// ([`javascript_number`]); the members of an object in the order of
/// JavaScript's own properties, the names that are array indices (`"0"` to
/// `"4294967294"`, without a leading zero) first in ascending order, then the
/// others in their order; strings escaped as `JSON.stringify` escapes them;
/// and no space.
pub fn javascript(v: &Value) -> String {
    match v {
        Value::Number(n) => javascript_number(n.as_f64().expect("a JSON number")),
        Value::Array(a) => {
            let items: Vec<String> = a.iter().map(javascript).collect();
            format!("[{}]", items.join(","))
        }
        Value::Object(m) => {
            let index = |k: &str| {
                (k == "0" || (!k.starts_with('0') && k.bytes().all(|b| b.is_ascii_digit())))
                    .then(|| k.parse::<u64>().ok().filter(|i| *i < u64::from(u32::MAX)))
                    .flatten()
            };
            let mut indices: Vec<(u64, &String, &Value)> = m
                .iter()
                .filter_map(|(k, x)| index(k).map(|i| (i, k, x)))
                .collect();
            indices.sort_by_key(|(i, _, _)| *i);
            let members = (indices.into_iter().map(|(_, k, x)| (k, x)))
                .chain(m.iter().filter(|(k, _)| index(k).is_none()))
                .map(|(k, x)| format!("{}:{}", Value::String(k.clone()), javascript(x)));
            format!("{{{}}}", members.collect::<Vec<_>>().join(","))
        }
        other => other.to_string(),
    }
}

/// `Number.prototype.toString` of the finite double `x` (ECMA-262,
/// `Number::toString`): the shortest digits that read back to `x`, in fixed
/// notation for a decimal exponent from -6 to 21, and otherwise as `d.ddde±n`;
/// `-0` as `0`.
pub fn javascript_number(x: f64) -> String {
    if x == 0.0 {
        return "0".to_string();
    }
    let sci = format!("{:e}", x.abs());
    let (mantissa, exponent) = sci.split_once('e').expect("an exponent");
    let digits: String = mantissa.chars().filter(|c| *c != '.').collect();
    let k = digits.len() as i32;
    let n = exponent.parse::<i32>().expect("a whole exponent") + 1;
    let body = if k <= n && n <= 21 {
        format!("{digits}{}", "0".repeat((n - k) as usize))
    } else if 0 < n && n <= 21 {
        format!("{}.{}", &digits[..n as usize], &digits[n as usize..])
    } else if -6 < n && n <= 0 {
        format!("0.{}{digits}", "0".repeat(-n as usize))
    } else {
        let e = n - 1;
        let sign = if e < 0 { '-' } else { '+' };
        match digits.split_at(1) {
            (d, "") => format!("{d}e{sign}{}", e.abs()),
            (d, rest) => format!("{d}.{rest}e{sign}{}", e.abs()),
        }
    };
    if x < 0.0 { format!("-{body}") } else { body }
}

/// The difference between the declarations that `texts` read to and those
/// that `original_texts` read to, `original`: the reading's error, the typed
/// IR ([`DocumentSet::reads_same`]), or the hash of a type.
pub fn difference(
    original: &DocumentSet,
    original_texts: &[String],
    texts: &[String],
) -> Option<String> {
    let read = match DocumentSet::from_json(texts, &NoLookup) {
        Ok(read) => read,
        Err(e) => return Some(format!("does not read: {e}")),
    };
    if DocumentSet::reads_same(original_texts, texts) != Some(true) {
        return Some("reads to other typed IR".to_string());
    }
    for doc in original.documents() {
        for def in &doc.types {
            let q = QualifiedName::new(doc.namespace.clone(), def.name().clone());
            if declaration_hash(&q, &read) != declaration_hash(&q, original)
                || value_declaration_hash(&q, &read) != value_declaration_hash(&q, original)
            {
                return Some(format!("`{q}` has another declaration hash"));
            }
        }
    }
    None
}

/// The texts that Node wrote for each set of documents, by suite and place,
/// where `target/conformance/javascript/round-trip.jsonl` exists.
pub fn node_texts(
    target: &Path,
) -> Option<std::collections::HashMap<(String, String), Vec<String>>> {
    let text = std::fs::read_to_string(target.join("round-trip.jsonl")).ok()?;
    let lines = text.lines().map(|line| {
        let v: Value = serde_json::from_str(line).expect("a line of JSON");
        let key = (
            v["suite"].as_str().unwrap().to_string(),
            v["place"].as_str().unwrap().to_string(),
        );
        let texts = v["documents"]
            .as_array()
            .unwrap()
            .iter()
            .map(|d| d.as_str().unwrap().to_string());
        (key, texts.collect())
    });
    Some(lines.collect())
}

#[test]
fn javascript_writes_numbers_as_number_to_string() {
    for (x, text) in [
        (10.0, "10"),
        (-0.0, "0"),
        (0.1, "0.1"),
        (1.5, "1.5"),
        (123456789012.0, "123456789012"),
        (1e21, "1e+21"),
        (1.5e21, "1.5e+21"),
        (1e20, "100000000000000000000"),
        (0.000001, "0.000001"),
        (1e-7, "1e-7"),
        (-2.5e-7, "-2.5e-7"),
        (3000000000.0, "3000000000"),
        (9007199254740993.0, "9007199254740992"),
    ] {
        assert_eq!(javascript_number(x), text, "{x}");
    }
    let v: Value =
        serde_json::from_str(r#"{"b": 1.0, "10": [1e1, {"$integer": 2}], "2": null, "a": "\n"}"#)
            .unwrap();
    assert_eq!(
        javascript(&v),
        r#"{"2":null,"10":[10,{"$integer":2}],"b":1,"a":"\n"}"#
    );
}
