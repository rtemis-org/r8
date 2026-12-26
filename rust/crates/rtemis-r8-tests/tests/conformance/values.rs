//! The cases of the corpus over the value of a struct or an enum that the core owns
//! (`rtemis_r8::value`): each case of an operation of the runner [`RUNNER`] whose type is
//! no table reads its input into an `OwnedValue` and gives, through `OwnedView`, what the
//! case expects.

use std::collections::BTreeMap;
use std::io::Cursor;
use std::path::Path;
use std::sync::Arc;

use rtemis_r8::access::{Access, Json, base64_decode, base64_encode};
use rtemis_r8::canonical::canonical_access;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::hash::SensitiveMode;
use rtemis_r8::ir::TypeDef;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::r8d::{FileLookup, Reader, write};
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::table::owned::{OwnedView, Settings, TableError};
use rtemis_r8::validate::{Options, RuleCache, check_access};
use rtemis_r8::value::{Cell, OwnedValue, Refused, Within};
use serde_json::Value;

/// The runner of this file in `conformance/hosts.json`, a case of whose `skips` that
/// passes fails the test.
const RUNNER: &str = "rtemis-r8-value";

/// The code of a refusal.
fn code(e: &Refused) -> String {
    match e {
        Refused::Invalid(e) => e[0].code.to_string(),
        Refused::Failed(e) => e.code().to_string(),
    }
}

/// The value `v` of the type `ty` as the core owns it, or the code of its refusal.
///
/// The value is made in each way that the core makes one: from the host's form, from its
/// own cells, by a change of every field to itself, and from its file. Each is equal.
fn owned<'a, A: Access<'a>>(
    v: A,
    ty: &QualifiedName,
    docs: &Snapshot,
    file: &Path,
) -> Result<OwnedValue, String> {
    let found = check_access(v, ty, docs, &mut RuleCache::new(), Options::default());
    if let Some(e) = found.errors.first() {
        return Err(e.code.to_string());
    }
    let made = Cell::of_named(v, ty, &Within::session(docs)).map_err(|e| code(&e))?;
    let Cell::Value(x) = made else {
        panic!("{made:?} of `{ty}`")
    };
    let of = x.value_type();
    let variant = x.variant().map_or(0, |v| of.variant(v).unwrap());
    let options = Options::default();
    let built = OwnedValue::construct(of, variant, x.cells().to_vec(), docs, options);
    let (built, changes) = built.map_err(|e| format!("the construction: {e:?}"))?;
    assert!(changes.is_empty(), "{changes:?}");
    let cells = x.cells().iter().cloned().enumerate().collect();
    let (changed, changes) = (x.with_fields(cells, docs, options)).expect("a change to itself");
    assert!(changes.is_empty(), "{changes:?}");
    for other in [&built, &changed] {
        assert!(*other == x, "{ty}: {:?} and {:?}", other.cells(), x.cells());
        for (a, b) in other.cells().iter().zip(x.cells()) {
            assert!(shares(a, b), "{ty}: {a:?} is a copy");
        }
    }
    std::fs::create_dir_all(file.parent().unwrap()).unwrap();
    x.write_file(file, true).map_err(|e| e.code().to_string())?;
    let mut reader = Reader::open(Cursor::new(std::fs::read(file).unwrap())).unwrap();
    for docs in [docs, &Snapshot::default()] {
        let (read, _) = Cell::from_file(&mut reader, docs).expect("the file of a value");
        let Cell::Value(read) = read else {
            panic!("{read:?}")
        };
        assert!(read == x, "{ty}: {:?} and {:?}", read.cells(), x.cells());
    }
    Ok(x)
}

/// Whether what stands behind the pointer of `a` is that of `b`.
fn shares(a: &Cell, b: &Cell) -> bool {
    match (a, b) {
        (Cell::Column(a), Cell::Column(b)) => Arc::ptr_eq(a, b),
        (Cell::List(a), Cell::List(b)) => Arc::ptr_eq(a, b),
        (Cell::Map(a), Cell::Map(b)) => Arc::ptr_eq(a, b),
        (Cell::Dense(a), Cell::Dense(b)) => Arc::ptr_eq(a, b),
        (Cell::Table(a), Cell::Table(b)) => Arc::ptr_eq(a, b),
        (Cell::SemiStructured(a), Cell::SemiStructured(b)) => Arc::ptr_eq(a, b),
        _ => true,
    }
}

/// What differs from `expect` in the hash of `x` and in the bytes of its file.
fn file_differs(x: &OwnedValue, docs: &dyn TypeLookup, expect: &Value) -> Option<String> {
    let ty = x.value_type().name();
    let bytes = write(Vec::new(), OwnedView::of_value(x), ty, docs).unwrap();
    let got = [
        x.content_hash(SensitiveMode::Include, &Settings::default())
            .unwrap(),
        base64_encode(&bytes),
    ];
    let want = [&expect["hash"], &expect["bytes"]];
    // The hash first: a case of the `skips` differs in its bytes alone.
    let differs = got.iter().zip(want).find(|(a, b)| **b != **a);
    differs.map(|(a, b)| format!("{a}, expected {b}"))
}

/// Runs a case of a type that is no table: what differs from its `expect`.
fn run_case(op: &str, docs: &Snapshot, case: &Value, file: &Path) -> Option<Option<String>> {
    let expect = &case["expect"];
    if op == "r8d_read" {
        let bytes = base64_decode(case["input"]["bytes"].as_str().unwrap());
        let mut reader = match Reader::open(Cursor::new(bytes.clone())) {
            Ok(r) => r,
            Err(_) => return None,
        };
        if reader.contents().table.is_some() {
            return None;
        }
        let read = Cell::from_file(&mut reader, &Snapshot::default());
        return Some(match read {
            Ok((Cell::Value(x), _)) => {
                let lookup = FileLookup(reader.contents());
                let want = serde_json::json!({
                    "hash": expect["hash"],
                    "bytes": case["input"]["bytes"],
                });
                file_differs(&x, &lookup, &want)
            }
            Ok((x, _)) => Some(format!("{x:?}")),
            Err(Refused::Failed(e)) => match e.why() {
                TableError::File(e) if expect["refused"] == e.code() => None,
                why => Some(format!("{why:?}, expected {expect}")),
            },
            Err(e) => Some(format!("{e:?}, expected {expect}")),
        });
    }
    let ty = super::type_name(&case["type"]).ok()?;
    if matches!(docs.find(&ty), Some(TypeDef::Table(_)) | None) {
        return None;
    }
    let made = match op {
        "r8d_write" => {
            let host = super::host::Host::read(&case["input"]).unwrap();
            owned(host.root(), &ty, docs, file)
        }
        _ => {
            let input = super::document_value(case["input"].clone());
            owned(Json::new(&input), &ty, docs, file)
        }
    };
    let x = match made {
        Ok(x) => x,
        Err(code) if expect["refused"] == code => return Some(None),
        Err(code) => return Some(Some(format!("refused as {code}, expected {expect}"))),
    };
    let view = OwnedView::of_value(&x);
    Some(match op {
        "canonical" => {
            let got = canonical_access(view, &ty, docs);
            (expect["json"] != got).then(|| format!("{got}, expected {}", expect["json"]))
        }
        "hash" => {
            let got = x
                .content_hash(SensitiveMode::Include, &Settings::default())
                .unwrap();
            (expect["hash"] != got).then(|| format!("{got}, expected {}", expect["hash"]))
        }
        "r8d_write" => match expect.get("refused") {
            Some(want) => Some(format!("written, expected {want}")),
            None => file_differs(&x, docs, expect),
        },
        _ => unreachable!("an operation of the runner"),
    })
}

#[test]
fn the_value_of_the_core_gives_what_the_corpus_states() {
    let dir = super::corpus_dir();
    let hosts = super::Hosts::read(&dir);
    let ops = hosts.runs("rust", RUNNER);
    let files = dir.join("../target/conformance").join(RUNNER);
    let mut report = super::Report::default();
    let (mut ran, mut skipped, mut failures) = (BTreeMap::new(), 0, Vec::new());
    for path in super::suites(&dir) {
        let file = path.strip_prefix(&dir).unwrap().display().to_string();
        let suite: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
        let docs = Snapshot::new(Arc::new(super::suite_ir(&suite).unwrap_or_default()));
        for case in suite["cases"].as_array().unwrap() {
            let op = case["op"].as_str().unwrap();
            if !ops.contains(op) {
                continue;
            }
            let id = case["id"].as_str().unwrap();
            let suite = file.trim_end_matches(".json");
            let at = files.join(suite.replace('/', "-"));
            let Some(why) = run_case(op, &docs, case, &at.join(format!("{id}.r8d"))) else {
                let reason = "a table, or a file that is not opened";
                report.case(&file, id, op, "skipped", Some(reason));
                continue;
            };
            let key = format!("{suite}:{id}");
            let (status, reason) = match (hosts.skip("rust", RUNNER, &key), &why) {
                (Some(_), None) => ("failed", Some("a case of the runner's `skips` passes")),
                (Some(reason), Some(why)) => {
                    assert!(!why.starts_with("sha256:"), "{key}: {why}");
                    ("skipped", Some(reason))
                }
                (None, Some(why)) => ("failed", Some(&**why)),
                (None, None) => ("passed", None),
            };
            report.case(&file, id, op, status, reason);
            match status {
                "failed" => failures.push(format!("{key}: {}", reason.unwrap())),
                "skipped" => skipped += 1,
                _ => *ran.entry(op.to_string()).or_insert(0) += 1,
            }
        }
    }
    report.write(&dir, RUNNER);
    println!("the value of the core: {ran:?}, {skipped} skipped");
    assert!(failures.is_empty(), "{failures:#?}");
    assert_eq!(ran.len(), ops.len(), "an operation without a case: {ran:?}");
}
