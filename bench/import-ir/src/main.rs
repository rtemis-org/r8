//! Times the import of IR documents, `IrDocument::from_json()`, over the IR
//! documents of the conformance corpus: every object with a member `$ir` in
//! `conformance/**/*.json`, as its JSON text.
//!
//! `list <corpus>` prints the key (`<file>#<n>`) of each document that the
//! build reads. `time <corpus> <keys> <passes> <runs>` reads the documents
//! that `keys` names and prints three tiers, each as the least and the median
//! of `runs` runs of `passes` passes over its documents, in milliseconds a
//! pass: `all`, every document; `rules`, the documents that hold an
//! invariant; and `parse`, the parse of every document's text into a JSON
//! tree alone, which every reader of the text pays.
//! spec: R8/cleanup#the-import-of-ir-documents

use std::path::{Path, PathBuf};
use std::time::Instant;

use rtemis_r8::ir::IrDocument;
use rtemis_r8::rules::NoLookup;
use serde_json::Value;

/// The suites of the corpus under `dir`, in path order.
fn suites(dir: &Path, out: &mut Vec<PathBuf>) {
    let mut entries: Vec<PathBuf> = std::fs::read_dir(dir)
        .expect("the corpus directory reads")
        .map(|e| e.expect("a directory entry reads").path())
        .collect();
    entries.sort();
    for p in entries {
        if p.is_dir() {
            suites(&p, out);
        } else if p.extension().is_some_and(|e| e == "json") {
            out.push(p);
        }
    }
}

/// Every object with a member `$ir` within `v`, as its JSON text.
fn documents(v: &Value, out: &mut Vec<String>) {
    match v {
        Value::Object(m) if m.contains_key("$ir") => out.push(v.to_string()),
        Value::Object(m) => m.values().for_each(|x| documents(x, out)),
        Value::Array(a) => a.iter().for_each(|x| documents(x, out)),
        _ => {}
    }
}

/// The IR documents of the corpus under `dir`, each with its key.
fn corpus(dir: &Path) -> Vec<(String, String)> {
    let mut files = Vec::new();
    suites(dir, &mut files);
    let mut out = Vec::new();
    for f in files {
        let text = std::fs::read_to_string(&f).expect("a suite reads");
        let Ok(v) = serde_json::from_str::<Value>(&text) else {
            continue;
        };
        let mut docs = Vec::new();
        documents(&v, &mut docs);
        let name = f.strip_prefix(dir).unwrap_or(&f).display().to_string();
        out.extend(
            docs.into_iter()
                .enumerate()
                .map(|(i, d)| (format!("{name}#{i}"), d)),
        );
    }
    out
}

/// The least and the median of `runs` runs of `passes` calls of `f`, in
/// milliseconds a pass.
fn time(passes: usize, runs: usize, mut f: impl FnMut()) -> (f64, f64) {
    let mut ms: Vec<f64> = (0..runs)
        .map(|_| {
            let t = Instant::now();
            (0..passes).for_each(|_| f());
            t.elapsed().as_secs_f64() * 1e3 / passes as f64
        })
        .collect();
    ms.sort_by(f64::total_cmp);
    (ms[0], ms[runs / 2])
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let docs = corpus(Path::new(&args[2]));
    match args[1].as_str() {
        "list" => {
            for (key, text) in &docs {
                if IrDocument::from_json(text, &NoLookup).is_ok() {
                    println!("{key}");
                }
            }
        }
        "time" => {
            let keys = std::fs::read_to_string(&args[3]).expect("the keys read");
            let keys: std::collections::HashSet<&str> = keys.lines().collect();
            let (passes, runs) = (args[4].parse().unwrap(), args[5].parse().unwrap());
            let all: Vec<&str> = docs
                .iter()
                .filter(|(k, _)| keys.contains(k.as_str()))
                .map(|(_, t)| t.as_str())
                .collect();
            let rules: Vec<&str> = all
                .iter()
                .copied()
                .filter(|t| t.contains("\"invariant\""))
                .collect();
            let bytes = |d: &[&str]| d.iter().map(|t| t.len()).sum::<usize>();
            let import = |d: &[&str]| {
                for t in d {
                    std::hint::black_box(IrDocument::from_json(t, &NoLookup).unwrap());
                }
            };
            let tiers: [(&str, &[&str], bool); 3] = [
                ("all", &all, false),
                ("rules", &rules, false),
                ("parse", &all, true),
            ];
            println!("tier\tdocuments\tbytes\tleast_ms\tmedian_ms");
            for (name, d, parse) in tiers {
                let (least, median) = time(passes, runs, || {
                    if parse {
                        for t in d {
                            std::hint::black_box(serde_json::from_str::<Value>(t).unwrap());
                        }
                    } else {
                        import(d);
                    }
                });
                println!("{name}\t{}\t{}\t{least:.3}\t{median:.3}", d.len(), bytes(d));
            }
        }
        other => panic!("unknown command {other}: list or time"),
    }
}
