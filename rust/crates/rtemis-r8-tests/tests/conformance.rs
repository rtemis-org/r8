//! Runs the conformance corpus in `conformance/` at the repository root.
//!
//! Each suite is validated against `conformance/corpus.schema.json` before its
//! cases run. The runner runs the operations that `conformance/hosts.json`
//! lists for it, fails on a case of an operation that no runner runs, and
//! checks the tables of a case of another host's operation against their
//! reference hashes. It writes a report of each case to
//! `target/conformance/rtemis-r8/report.jsonl`.

use std::path::{Path, PathBuf};

use rtemis_r8::canonical::{canonical, canonical_text, content_hash};
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::ir::dispatch::{Arg, ObjectClass};
use rtemis_r8::ir::{ImplKey, IrDocument, TypeRef, check_document, check_trait, check_type};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::resolution::{Conversion, DispatchRefusal, MethodProvider, Upcast};
use rtemis_r8::rules::DocumentSet;
use rtemis_r8::validate::validate;
use serde_json::Value;

/// The columns of the result `names`, in order, that its metadata `meta` marks `unique`.
fn marked_unique<'n>(
    meta: &rtemis_r8::metadata::TableMetadata,
    names: impl Iterator<Item = &'n str>,
) -> Value {
    let marked = names.enumerate().filter(|&(i, _)| meta.is_unique(i));
    marked.map(|(_, n)| n).collect()
}

/// The notation of `t` in the words of the corpus.
fn neutral(t: &rtemis_r8::ir::FieldType) -> String {
    rtemis_r8::ir::notation::notation(t, &rtemis_r8::problem::Neutral)
}

/// A member that a runner reads from its case: the value, or why it is absent
/// or does not read.
trait Needed<T> {
    fn needed(self) -> Result<T, String>;
}

impl<T> Needed<T> for Option<T> {
    fn needed(self) -> Result<T, String> {
        self.ok_or_else(|| "is absent".to_string())
    }
}

impl<T, E: std::fmt::Display> Needed<T> for Result<T, E> {
    fn needed(self) -> Result<T, String> {
        self.map_err(|e| format!("does not read: {e}"))
    }
}

/// Why a member is absent or does not read, worded whole.
struct Why(String);

impl<T> Needed<T> for Result<T, Why> {
    fn needed(self) -> Result<T, String> {
        self.map_err(|w| w.0)
    }
}

/// The value of `$e`, an `Option` or a `Result`; where it has none, the runner
/// returns the case's failure, `<what> is absent` or `<what> does not read:
/// <error>`, to which the dispatcher adds the case's file and id. A runner
/// returns `None` for a pass, so a bare `?` would pass a case that lacks
/// what it reads.
macro_rules! need {
    ($e:expr, $what:expr) => {
        match Needed::needed($e) {
            Ok(v) => v,
            Err(why) => return Some(format!("{} {why}", $what)),
        }
    };
}

/// The qualified name that a case's `type` member holds.
fn type_name(v: &Value) -> Result<QualifiedName, Why> {
    let text = v.as_str().ok_or_else(|| Why("is absent".to_string()))?;
    QualifiedName::parse(text).map_err(|e| Why(format!("does not read: {e}")))
}

/// The tree of the JSON value `v`, its numbers kept as written.
fn tree_of(v: &Value) -> rtemis_r8::tree::Tree {
    let read: rtemis_r8::tree::Exact = serde_json::from_value(v.clone()).expect("a tree");
    read.0
}

#[path = "conformance/host.rs"]
mod host;

#[path = "conformance/r8d.rs"]
mod r8d_cases;

#[path = "conformance/identity.rs"]
mod identity_cases;

#[path = "conformance/plan_hash.rs"]
mod plan_hash_cases;

#[path = "conformance/owned.rs"]
mod owned_cases;

#[path = "conformance/arrays.rs"]
mod array_cases;

#[path = "conformance/values.rs"]
mod value_cases;

#[path = "conformance/round_trip.rs"]
mod round_trip;

fn corpus_dir() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../conformance")
}

fn suites(dir: &Path) -> Vec<PathBuf> {
    let mut out = Vec::new();
    for entry in std::fs::read_dir(dir).expect("conformance directory") {
        let path = entry.unwrap().path();
        if path.is_dir() {
            out.extend(suites(&path));
        } else if path.extension().is_some_and(|e| e == "json")
            && path
                .file_name()
                .is_some_and(|n| n != "corpus.schema.json" && n != "hosts.json")
        {
            out.push(path);
        }
    }
    out.sort();
    out
}

/// `(path, code, rule)` triples, sorted, for comparison as multisets; the
/// rule is its ID, or `#<index>` for a rule without one.
fn sorted_errors(
    errors: impl Iterator<Item = (String, String, Option<String>)>,
) -> Vec<(String, String, Option<String>)> {
    let mut v: Vec<_> = errors.collect();
    v.sort();
    v
}

fn expected_errors(expect: &Value) -> Vec<(String, String, Option<String>)> {
    sorted_errors(expect["errors"].as_array().unwrap().iter().map(|e| {
        (
            e["path"].as_str().unwrap().to_string(),
            e["code"].as_str().unwrap().to_string(),
            e.get("rule")
                .and_then(Value::as_str)
                .map(str::to_string)
                .or_else(|| {
                    e.get("rule_index")
                        .and_then(Value::as_u64)
                        .map(|i| format!("#{i}"))
                }),
        )
    }))
}

/// Runs one `declare` case and returns a failure description, if any.
fn run_declare(input: &Value, expect: &Value) -> Option<String> {
    let parsed = IrDocument::from_json(&input.to_string(), &rtemis_r8::rules::NoLookup);
    let wants_parse_error = expect.get("parse_error").is_some();
    match (parsed, wants_parse_error) {
        // A default that is no value of its type refuses the read with the
        // problems of a declaration.
        (Err(rtemis_r8::ir::ReadError::Declaration(problems)), false) => {
            let got = sorted_errors(
                problems
                    .into_iter()
                    .map(|e| (e.path, e.code.to_string(), None)),
            );
            let want = expected_errors(expect);
            (got != want).then(|| format!("errors {got:?} at the read, expected {want:?}"))
        }
        // A structure that is no IR document is `declaration_not_read`.
        (Err(e), true) => {
            let codes: Vec<&str> = e.problems().iter().map(|p| p.code).collect();
            (codes != ["declaration_not_read"])
                .then(|| format!("{codes:?}, expected declaration_not_read"))
        }
        (Err(e), false) => Some(format!("did not read: {e}")),
        (Ok(_), true) => Some("read, but a parse error was expected".to_string()),
        (Ok(doc), false) => {
            let all = check_document(&doc);
            // The check of one type or trait, with `check_defaults()`, which
            // a registry runs after `check_type()`, and `trait_defaults()`,
            // which it runs after `check_trait()`, reports what the check of
            // the document reports at its path.
            let declarations = (0..doc.types.len())
                .map(|i| {
                    let mut own = check_type(&doc, i);
                    if own.is_empty()
                        && let rtemis_r8::ir::TypeDef::Struct(s) = &doc.types[i]
                    {
                        let q = rtemis_r8::name::QualifiedName {
                            namespace: doc.namespace.clone(),
                            name: s.name.clone(),
                        };
                        own = rtemis_r8::ir::check_defaults(s, &q, &format!("/types/{i}"), &doc);
                    }
                    (format!("/types/{i}"), own)
                })
                .chain((0..doc.traits.len()).map(|i| {
                    let path = format!("/traits/{i}");
                    let mut own = check_trait(&doc, i);
                    if own.is_empty() {
                        own = rtemis_r8::ir::trait_defaults(&doc.traits[i], &path, &[], &doc);
                    }
                    (path, own)
                }));
            for (path, own) in declarations {
                let prefix = format!("{path}/");
                let mut whole: Vec<(String, String)> = all
                    .iter()
                    .filter(|e| e.path == path || e.path.starts_with(&prefix))
                    .map(|e| (e.path.clone(), e.code.to_string()))
                    .collect();
                let mut one: Vec<(String, String)> = own
                    .into_iter()
                    .map(|e| (e.path, e.code.to_string()))
                    .collect();
                whole.sort();
                one.sort();
                if one != whole {
                    return Some(format!(
                        "check_type at {path}: {one:?}, check_document: {whole:?}"
                    ));
                }
            }
            let got = sorted_errors(all.into_iter().map(|e| (e.path, e.code.to_string(), None)));
            let want = expected_errors(expect);
            (got != want).then(|| format!("errors {got:?}, expected {want:?}"))
        }
    }
}

/// Runs one `declare_workflow` case: each workflow of the input declared in a
/// registry of the suite's declarations.
fn run_declare_workflow(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    let docs = ir.cloned().unwrap_or_default();
    let doc = match IrDocument::from_json(&case["input"].to_string(), &docs) {
        Ok(doc) => doc,
        Err(e) => return Some(format!("did not read: {e}")),
    };
    let r = match identity_cases::registry(&docs) {
        Ok(r) => r,
        Err(e) => return Some(e),
    };
    let mut found = Vec::new();
    for (i, w) in doc.workflows.into_iter().enumerate() {
        match r.declare_workflow(&doc.namespace, w) {
            Ok(out) => found.extend((out.problems.into_iter()).map(|p| {
                (
                    format!("/workflows/{i}{}", p.path),
                    p.code.to_string(),
                    None,
                )
            })),
            Err(e) => return Some(e.to_string()),
        }
    }
    let (got, want) = (
        sorted_errors(found.into_iter()),
        expected_errors(&case["expect"]),
    );
    (got != want).then(|| format!("errors {got:?}, expected {want:?}"))
}

/// Runs one `constant_type` case: the type of a constant at a parameter without
/// one.
fn run_constant_type(case: &Value) -> Option<String> {
    use rtemis_r8::ir::build::constant_type;
    use rtemis_r8::ir::{FieldType, Literal, LiteralRef};
    let input = &case["input"];
    let ty = |v: &Value| -> FieldType { serde_json::from_value(v.clone()).expect("a type") };
    let tree = tree_of(&input["document"]);
    let value = match Literal::from_tree(&tree, &ty(&input["type"]), &DocumentSet::default()) {
        Ok(l) => l,
        Err(e) => return Some(format!("the value does not read: {e}")),
    };
    let found = constant_type(LiteralRef::new(&value), input["one"] == true);
    let expected = Some(ty(&case["expect"]["type"]));
    (found != expected).then(|| format!("found {found:?}, expected {expected:?}"))
}

/// Runs one `step_facts` case: what the declaration of the workflow of the
/// input states of each step, in a registry of the suite's declarations.
fn run_step_facts(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::ir::FieldType;
    let docs = ir.cloned().unwrap_or_default();
    let doc = match IrDocument::from_json(&case["input"].to_string(), &docs) {
        Ok(doc) => doc,
        Err(e) => return Some(format!("did not read: {e}")),
    };
    let r = match identity_cases::registry(&docs) {
        Ok(r) => r,
        Err(e) => return Some(e),
    };
    let w = &doc.workflows[0];
    match r.declare_workflow(&doc.namespace, w.clone()) {
        Ok(out) if out.problems.is_empty() => {}
        found => return Some(format!("the workflow is not declared: {found:?}")),
    }
    let snapshot = r.snapshot();
    let ty = |v: &Value| -> Option<FieldType> {
        serde_json::from_value(v.clone()).expect("the type of a fact")
    };
    let steps = rtemis_r8::ir::build::step_facts(w, &*snapshot);
    let want = case["expect"]["steps"].as_array().expect("steps");
    if steps.len() != want.len() {
        return Some(format!("{} steps, expected {}", steps.len(), want.len()));
    }
    for ((name, got), want) in steps.iter().zip(want) {
        let columns = |v: &Value| -> Vec<(String, Option<FieldType>, bool)> {
            (v["columns"].as_array().expect("columns").iter())
                .map(|c| {
                    let name = c["name"].as_str().expect("a name").to_string();
                    (name, ty(&c["type"]), c["always"] == true)
                })
                .collect()
        };
        let expected: Vec<_> = (want["values"].as_array().expect("values").iter())
            .map(|v| (ty(&v["type"]), columns(v), v["known"] == true))
            .collect();
        let found: Vec<_> = (got.sides.iter())
            .map(|s| {
                let listed = s.columns.listed();
                let listed = listed.map(|(n, t, always)| (n.to_string(), t.cloned(), always));
                (
                    s.ty.clone(),
                    listed.collect::<Vec<_>>(),
                    s.columns.is_known(),
                )
            })
            .collect();
        let same = want["name"] == **name && want["absent"] == got.absent;
        if !same || found != expected {
            return Some(format!(
                "step `{name}`, absent {}: {found:?}, expected {want}",
                got.absent
            ));
        }
    }
    None
}

/// The kind of a dispatched argument, as a case of `resolve` writes it.
fn dispatched(a: &Value) -> Option<Arg> {
    let host = || {
        a["host"]
            .as_str()
            .map_or_else(|| "r".into(), str::to_string)
    };
    Some(match a {
        Value::String(s) => Arg::Type(QualifiedName::parse(s).ok()?),
        Value::Object(o) if o.contains_key("base") => Arg::Base {
            host: host(),
            storage: o["base"]["storage"].as_str()?.to_string(),
            dims: o["base"]["dims"].as_u64()? as usize,
        },
        Value::Object(o) if o.contains_key("altered") => Arg::Altered,
        Value::Object(o) if o.contains_key("other_declaration") => {
            Arg::OtherDeclaration(QualifiedName::parse(o["other_declaration"].as_str()?).ok()?)
        }
        Value::Object(o) => Arg::Classes {
            host: host(),
            classes: o["classes"]
                .as_array()?
                .iter()
                .map(|c| {
                    Some(match c {
                        Value::Object(c) => ObjectClass {
                            name: c["name"].as_str()?.to_string(),
                            package: c["package"].as_str()?.to_string(),
                        },
                        c => c.as_str()?.to_string().into(),
                    })
                })
                .collect::<Option<_>>()?,
        },
        _ => Arg::Other,
    })
}

/// The refusal `r` as a case of `resolve`, `upcast`, or `conversion` states
/// it: its code, the position it names, the two impls of an ambiguous call with
/// their meet, the ancestors that an upcast could name, and the sources that
/// would convert a value.
fn refusal_value(r: &DispatchRefusal) -> Value {
    let mut out = serde_json::json!({ "refusal": r.code() });
    match r {
        DispatchRefusal::ObjectAltered { position }
        | DispatchRefusal::OtherDeclaration { position, .. }
        | DispatchRefusal::RunningDoesNotApply { position, .. }
        | DispatchRefusal::ImplDoesNotApply { position, .. } => {
            out["position"] = (*position).into()
        }
        DispatchRefusal::Ambiguous(a) => {
            out["impls"] = serde_json::json!([key_value(&a.first), key_value(&a.second)]);
            if let Some(m) = &a.meet {
                out["meet"] = serde_json::to_value(m).unwrap();
            }
        }
        DispatchRefusal::NotAncestor { ancestors } => {
            out["ancestors"] = ancestors.iter().map(ToString::to_string).collect();
        }
        DispatchRefusal::ConversionMissing { sources } => out["sources"] = sources.clone().into(),
        _ => {}
    }
    out
}

/// The types that an impl names, as a case writes them.
fn key_value(k: &ImplKey) -> Value {
    k.types()
        .map(|t| serde_json::to_value(t).unwrap())
        .collect()
}

/// Runs one `resolve` case: what a call of the method of the trait `type`
/// runs, with `after` what follows that provider, and with `named` the
/// provider of the impl of those types.
fn run_resolve(
    ir: Option<&DocumentSet>,
    tr: &Value,
    input: &Value,
    want: &Value,
) -> Option<String> {
    let Some(docs) = ir else {
        return Some("a `resolve` case needs the suite's `ir`".into());
    };
    let docs = Snapshot::new(std::sync::Arc::new(docs.clone()));
    let tr = need!(type_name(tr), "`type`");
    let method = need!(input["method"].as_str(), "`method`");
    let args: Option<Vec<Arg>> = need!(input["args"].as_array(), "`args`")
        .iter()
        .map(dispatched)
        .collect();
    let args = need!(args, "an argument of `args`");
    let key = |v: &Value| -> Result<ImplKey, String> {
        let types: Vec<TypeRef> = serde_json::from_value(v.clone()).map_err(|e| e.to_string())?;
        let mut types = types.into_iter();
        Ok(ImplKey {
            r#trait: tr.clone(),
            target: types.next().ok_or("no type")?,
            type_args: types.collect(),
        })
    };
    let provider = |p: &MethodProvider| match p {
        MethodProvider::Impl(k) => serde_json::json!({ "impl": key_value(k) }),
        MethodProvider::Default => serde_json::json!({ "default": true }),
    };
    let found = if let Some(after) = input.get("after") {
        let running = if after == "default" {
            MethodProvider::Default
        } else {
            MethodProvider::Impl(need!(key(after), "`after`"))
        };
        docs.next_impl(&tr, method, &running, &args).map(|p| {
            p.as_ref()
                .map_or_else(|| serde_json::json!({ "none": true }), provider)
        })
    } else if let Some(named) = input.get("named") {
        docs.named_impl(&need!(key(named), "`named`"), method, &args)
            .map(|p| provider(&p))
    } else {
        docs.resolve(&tr, method, &args).map(|m| {
            let mut out = provider(&m.provider);
            if let Some(k) = &m.from {
                out["from"] = key_value(&k.key);
            }
            out
        })
    };
    // The record of a refusal has the refusal's code.
    if let Err(r) = &found
        && let Some(d) = r.record(&docs, &tr, method, &args, &rtemis_r8::problem::RSyntax)
        && d.code != r.code()
    {
        return Some(format!("the record of {r:?} has the code `{}`", d.code));
    }
    let got = found.unwrap_or_else(|r| refusal_value(&r));
    (got != *want).then(|| format!("resolved {got}, expected {want}"))
}

/// Runs one `upcast` case: how a value of the type `type` becomes one of the
/// type `input`.
fn run_upcast(ir: Option<&DocumentSet>, ty: &Value, input: &Value, want: &Value) -> Option<String> {
    let Some(docs) = ir else {
        return Some("an `upcast` case needs the suite's `ir`".into());
    };
    let docs = Snapshot::new(std::sync::Arc::new(docs.clone()));
    let ty = need!(type_name(ty), "`type`");
    let to = need!(type_name(input), "`input`");
    let got = match docs.check_upcast(&ty, &to) {
        Ok(Upcast::Same) => serde_json::json!({ "same": true }),
        Ok(Upcast::Fields(n)) => serde_json::json!({ "fields": n }),
        Ok(Upcast::ToRaven) => serde_json::json!({ "raven": true }),
        Err(r) => refusal_value(&r),
    };
    (got != *want).then(|| format!("upcast {got}, expected {want}"))
}

/// Runs one `conversion` case: how a value of the kind `input` becomes one of
/// the type `type`.
fn run_conversion(
    ir: Option<&DocumentSet>,
    ty: &Value,
    input: &Value,
    want: &Value,
) -> Option<String> {
    let Some(docs) = ir else {
        return Some("a `conversion` case needs the suite's `ir`".into());
    };
    let docs = Snapshot::new(std::sync::Arc::new(docs.clone()));
    let ty = need!(type_name(ty), "`type`");
    let arg = need!(dispatched(input), "`input`");
    let found = docs.conversion(&ty, &arg);
    // The record of a refusal has the refusal's code.
    if let Err(r) = &found {
        let d = r.conversion_record(&docs, &ty, &arg, &rtemis_r8::problem::RSyntax);
        if d.as_ref().map(|d| d.code.as_str()) != Some(r.code()) {
            return Some(format!("the record of {r:?} is {d:?}"));
        }
    }
    let got = match found {
        Ok(Conversion::Identity) => serde_json::json!({ "identity": true }),
        Ok(Conversion::Upcast) => serde_json::json!({ "upcast": true }),
        Ok(Conversion::Impl(i)) => {
            serde_json::json!({ "impl": key_value(&i.key), "declared_by_r8": i.declared_by_r8 })
        }
        Ok(Conversion::ToRaven) => serde_json::json!({ "to_raven": true }),
        Ok(Conversion::ToTable) => serde_json::json!({ "to_table": true }),
        Err(r) => refusal_value(&r),
    };
    (got != *want).then(|| format!("conversion {got}, expected {want}"))
}

/// Runs one `decode` case against the suite's IR document.
fn run_decode(
    ir: Option<&DocumentSet>,
    ty: &Value,
    input: &Value,
    expect: &Value,
) -> Option<String> {
    let Some(doc) = ir else {
        return Some("a decode case needs the suite's `ir`".to_string());
    };
    let ty = need!(type_name(ty), "`type`");
    let got = sorted_errors(validate(input, &ty, doc).into_iter().map(|e| {
        let rule = match (&e.rule, e.rule_index) {
            (Some(r), _) => Some(r.to_string()),
            (None, Some(i)) => Some(format!("#{i}")),
            (None, None) => None,
        };
        (e.path, e.code.to_string(), rule)
    }));
    let want = if expect.get("valid").is_some() {
        Vec::new()
    } else {
        expected_errors(expect)
    };
    (got != want).then(|| format!("errors {got:?}, expected {want:?}"))
}

/// Runs one `document_read` case: reads the document's exact text by the
/// suite's declarations, as `canonical::read_document()` reads it, and
/// compares the errors, each by path and code, as a multiset, or the content
/// hash of the value read.
fn run_document_read(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    let Some(docs) = ir else {
        return Some("a `document_read` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let text = need!(case["input"]["text"].as_str(), "`input.text`");
    let expect = &case["expect"];
    match rtemis_r8::canonical::read_document(text, &ty, docs) {
        Ok(value) => {
            let Some(want) = expect.get("hash").and_then(Value::as_str) else {
                return Some(format!(
                    "the document reads, expected the errors {:?}",
                    expected_errors(expect)
                ));
            };
            match content_hash(&value, &ty, docs) {
                Ok(got) => (got != want).then(|| format!("hash {got}, expected {want}")),
                Err(e) => Some(format!("the value read is not valid: {e:?}")),
            }
        }
        Err(errors) => {
            let got =
                sorted_errors((errors.into_iter()).map(|e| (e.path, e.code.to_string(), None)));
            if expect.get("valid").is_some() {
                return Some(format!("errors {got:?}, expected a value"));
            }
            let want = expected_errors(expect);
            (got != want).then(|| format!("errors {got:?}, expected {want:?}"))
        }
    }
}

/// Runs one `conform` case: the errors of a value in a host's form, or the
/// changes that its stored form makes, each by path, code, and the number of
/// items it converts, merged by path and code as a host's message merges
/// them; a change of no item is not listed. The expected stored value is a
/// valid document of the type; a host that stores values compares it.
fn run_conform(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::validate::{Options, RuleCache, check_access};
    let Some(docs) = ir else {
        return Some("a `conform` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let host = match host::Host::read(&case["input"]) {
        Ok(h) => h,
        Err(e) => return Some(format!("the input does not read: {e}")),
    };
    let flag = |k: &str| {
        case.get("options")
            .and_then(|o| o.get(k))
            .and_then(Value::as_bool)
            .unwrap_or(false)
    };
    let options = Options {
        reorder_levels: flag("reorder_levels"),
        round_to_microsecond: flag("round_to_microsecond"),
        convert_zones: flag("convert_zones"),
        remove_attributes: flag("remove_attributes"),
        drop_members: flag("drop_members"),
        ..Options::default()
    };
    let checked = check_access(host.root(), &ty, docs, &mut RuleCache::new(), options);
    let expect = &case["expect"];
    let errors = sorted_errors(checked.errors.iter().map(|e| {
        let rule = match (&e.rule, e.rule_index) {
            (Some(r), _) => Some(r.to_string()),
            (None, Some(i)) => Some(format!("#{i}")),
            (None, None) => None,
        };
        (e.path.clone(), e.code.to_string(), rule)
    }));
    if expect.get("errors").is_some() {
        let want = expected_errors(expect);
        return (errors != want).then(|| format!("errors {errors:?}, expected {want:?}"));
    }
    if !errors.is_empty() {
        return Some(format!("refused: {errors:?}"));
    }
    let mut got: Vec<(String, String, Option<u64>)> = Vec::new();
    for c in &checked.changes {
        let count = c.converted.items();
        if count == Some(0) {
            continue;
        }
        match got.iter_mut().find(|(p, k, _)| *p == c.path && k == c.code) {
            Some((_, _, n)) => *n = n.zip(count).map(|(a, b)| a + b),
            None => got.push((c.path.clone(), c.code.to_string(), count)),
        }
    }
    got.sort();
    let mut want: Vec<(String, String, Option<u64>)> =
        need!(expect["changes"].as_array(), "`expect.changes`")
            .iter()
            .map(|c| {
                (
                    c["path"].as_str().unwrap_or_default().to_string(),
                    c["code"].as_str().unwrap_or_default().to_string(),
                    c.get("count").and_then(Value::as_u64),
                )
            })
            .collect();
    want.sort();
    if got != want {
        return Some(format!("changes {got:?}, expected {want:?}"));
    }
    let invalid = validate(&expect["value"], &ty, docs);
    (!invalid.is_empty())
        .then(|| format!("`value` is not a valid document of the type: {invalid:?}"))
}

/// Runs one `canonical` or `hash` case.
fn run_canonical(
    op: &str,
    ir: Option<&DocumentSet>,
    ty: &Value,
    input: &Value,
    expect: &Value,
) -> Option<String> {
    let Some(docs) = ir else {
        return Some(format!("a {op} case needs the suite's `ir`"));
    };
    let ty = need!(type_name(ty), "`type`");
    let (got, want) = if op == "canonical" {
        (
            canonical(input, &ty, docs),
            need!(expect["json"].as_str(), "`expect.json`"),
        )
    } else {
        (
            content_hash(input, &ty, docs),
            need!(expect["hash"].as_str(), "`expect.hash`"),
        )
    };
    match got {
        Ok(text) if text == want => None,
        Ok(text) => Some(format!("{op} {text}, expected {want}")),
        Err(errors) => Some(format!("the input is invalid: {errors:?}")),
    }
}

/// The canonical form of a suite's `ir`: each document as `to_json()`
/// writes it.
fn canonical_ir(ir: &Value) -> Value {
    let canon = |d: &Value| -> Value {
        serde_json::from_str(
            &IrDocument::from_json(&d.to_string(), &rtemis_r8::rules::NoLookup)
                .unwrap()
                .to_json(&rtemis_r8::rules::NoLookup)
                .unwrap(),
        )
        .unwrap()
    };
    match ir {
        Value::Array(a) => Value::Array(a.iter().map(canon).collect()),
        one => canon(one),
    }
}

/// Rewrites in canonical form the `ir` of each suite of `names`, the paths
/// under `dir` of the suites whose `ir` is in another form. A suite in
/// canonical form keeps its text: `serde_json` writes a whole double such as
/// `0` as `0.0`, which changes the text and not the form.
fn rewrite_canonical_ir(dir: &Path, names: &[String]) {
    for path in names.iter().map(|n| dir.join(n)) {
        let mut suite: Value =
            serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
        let Some(ir) = suite.get_mut("ir") else {
            continue;
        };
        *ir = canonical_ir(ir);
        std::fs::write(&path, serde_json::to_string_pretty(&suite).unwrap() + "\n").unwrap();
    }
}

#[test]
fn conformance_corpus() {
    let dir = corpus_dir();
    let schema: Value =
        serde_json::from_str(&std::fs::read_to_string(dir.join("corpus.schema.json")).unwrap())
            .unwrap();
    let validator = jsonschema::validator_for(&schema).expect("the corpus schema compiles");

    let hosts = Hosts::read(&dir);
    let runs = hosts.runs("rust", "rtemis-r8");
    let mut report = Report::default();
    let (mut passed, mut skipped, mut failures) = (0usize, 0usize, Vec::new());
    let mut not_canonical = Vec::new();
    let mut keys = std::collections::HashSet::new();
    for path in suites(&dir) {
        let name = path.strip_prefix(&dir).unwrap().display().to_string();
        let suite: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap())
            .unwrap_or_else(|e| panic!("{name}: not JSON: {e}"));
        let problems: Vec<String> = validator
            .iter_errors(&suite)
            .map(|e| format!("{e} at {}", e.instance_path()))
            .collect();
        assert!(
            problems.is_empty(),
            "{name} does not match the corpus schema: {problems:#?}"
        );

        // The corpus holds each IR document as the writer of the IR writes
        // it, compared as RFC 8785 text.
        if let Some(v) = suite.get("ir")
            && canonical_text(&canonical_ir(v)) != canonical_text(v)
        {
            not_canonical.push(name.clone());
        }
        // `ir` is one IR document or an array of them, one per namespace.
        let ir = suite.get("ir").map(|v| {
            let docs: Vec<&Value> = match v {
                Value::Array(a) => a.iter().collect(),
                one => vec![one],
            };
            let texts: Vec<String> = docs.iter().map(|d| d.to_string()).collect();
            let set = DocumentSet::from_json(&texts, &rtemis_r8::rules::NoLookup)
                .unwrap_or_else(|e| panic!("{name}: `ir` does not read: {e}"));
            for doc in set.documents() {
                let problems = check_document(doc);
                assert!(
                    problems.is_empty(),
                    "{name}: `ir` fails the declaration checks: {problems:#?}"
                );
            }
            set
        });
        let mut ids = std::collections::HashSet::new();
        for case in suite["cases"].as_array().unwrap() {
            let id = case["id"].as_str().unwrap();
            assert!(ids.insert(id), "{name}: duplicate case id `{id}`");
            keys.insert(format!("{}:{id}", name.trim_end_matches(".json")));
            let op = case["op"].as_str().unwrap();
            if let Some(why) = requires_differs(op, case) {
                failures.push(format!("{name} {id}: {why}"));
            }
            if !hosts.named(op) {
                failures.push(format!(
                    "{name} {id}: `{op}` is an operation that no runner of `conformance/hosts.json` runs"
                ));
                continue;
            }
            if !runs.contains(op) {
                // An operation of another host: the case's own tables are
                // checked against the reference hashes.
                skipped += 1;
                let declared = (op == "declared_again").then(|| declared_over(&suite, case));
                let why = check_table_case(declared.as_ref().or(ir.as_ref()), case);
                report.case(
                    &name,
                    id,
                    op,
                    if why.is_some() { "failed" } else { "skipped" },
                    why.as_deref().or(Some("an operation of another host")),
                );
                if let Some(why) = why {
                    failures.push(format!("{name} {id}: {why}"));
                }
                continue;
            }
            // A case that this runner lists in its `skips`, with the reason
            // that `conformance/hosts.json` gives.
            let key = format!("{}:{id}", name.trim_end_matches(".json"));
            if let Some(why) = hosts.skip("rust", "rtemis-r8", &key) {
                skipped += 1;
                report.case(&name, id, op, "skipped", Some(why));
                continue;
            }
            let outcome = match op {
                "declare" => run_declare(&case["input"], &case["expect"]),
                "declare_workflow" => run_declare_workflow(ir.as_ref(), case),
                "step_facts" => run_step_facts(ir.as_ref(), case),
                "constant_type" => run_constant_type(case),
                "decode" => run_decode(ir.as_ref(), &case["type"], &case["input"], &case["expect"]),
                "document_read" => run_document_read(ir.as_ref(), case),
                "conform" => run_conform(ir.as_ref(), case),
                "resolve" => {
                    run_resolve(ir.as_ref(), &case["type"], &case["input"], &case["expect"])
                }
                "upcast" => run_upcast(ir.as_ref(), &case["type"], &case["input"], &case["expect"]),
                "conversion" => {
                    run_conversion(ir.as_ref(), &case["type"], &case["input"], &case["expect"])
                }
                "update" => run_update(ir.as_ref(), &case["type"], &case["input"], &case["expect"]),
                "filter" => run_filter(ir.as_ref(), case),
                "join" => run_join(ir.as_ref(), case),
                "unpivot" => run_unpivot(ir.as_ref(), case),
                "pivot" => run_pivot(ir.as_ref(), case),
                op @ ("calc" | "summarize" | "map") => run_calc(op, ir.as_ref(), case),
                "check" => run_check(ir.as_ref(), case),
                "set_rules" => run_set_rules(ir.as_ref(), case),
                "keep_rules" => run_keep_rules(case),
                "rules_of" => run_rules_of(ir.as_ref(), case),
                "columns" => run_columns(ir.as_ref(), case),
                "schema" => run_schema(ir.as_ref(), case),
                "assign" => run_assign(ir.as_ref(), case),
                "rename" => run_rename(ir.as_ref(), case),
                "bind" => run_bind(ir.as_ref(), case),
                "call" => run_call(ir.as_ref(), case),
                "guarantee" => run_guarantee(ir.as_ref(), case),
                "message" => run_message(case),
                "unmatched" => run_unmatched(case),
                "missing" => run_missing(ir.as_ref(), case),
                "text" => run_text(case),
                "clean_names" => run_clean_names(case),
                "array" => array_cases::run(case),
                "map_columns" => array_cases::run_map_columns(case),
                "set_call" => run_set_call(case),
                "plan" => run_plan(ir.as_ref(), case),
                "refine" => run_refine(ir.as_ref(), &case["type"], &case["input"], &case["expect"]),
                "r8d_write" => r8d_cases::run_write(ir.as_ref(), case),
                "r8d_read" => r8d_cases::run_read(case),
                "descriptor_write" => r8d_cases::run_descriptor_write(ir.as_ref(), case),
                "descriptor_read" => r8d_cases::run_descriptor_read(case),
                "identity" => identity_cases::run(ir.as_ref(), case),
                "plan_hash" => plan_hash_cases::run(ir.as_ref(), case),
                op @ ("canonical" | "hash") => run_canonical(
                    op,
                    ir.as_ref(),
                    &case["type"],
                    &case["input"],
                    &case["expect"],
                ),
                _ => Some(format!(
                    "`conformance/hosts.json` names `{op}` among the operations of this runner, which has no runner of it"
                )),
            };
            report.case(
                &name,
                id,
                op,
                if outcome.is_some() {
                    "failed"
                } else {
                    "passed"
                },
                outcome.as_deref(),
            );
            match outcome {
                None => passed += 1,
                Some(why) => failures.push(format!("{name} {id}: {why}")),
            }
        }
    }
    report.write(&dir, "rtemis-r8");
    // A listed skip names a case of the corpus, so that a renamed or removed
    // case leaves no skip behind.
    for (key, host, runner) in hosts.skips() {
        if !keys.contains(&key) {
            failures.push(format!(
                "conformance/hosts.json: `{host}` runner `{runner}` skips `{key}`, which is no case of the corpus"
            ));
        }
    }
    failures.extend(hosts.unstated());
    let update = std::env::var_os("R8_UPDATE_CORPUS").is_some();
    if update {
        rewrite_canonical_ir(&dir, &not_canonical);
    }
    println!("conformance: {passed} passed, {skipped} skipped");
    // The failures of the cases print before the form of `ir`, whose
    // assertion would otherwise hide them.
    assert!(failures.is_empty(), "{failures:#?}");
    assert!(
        update || not_canonical.is_empty(),
        "`ir` is not in canonical form in {not_canonical:?}; R8_UPDATE_CORPUS=1 rewrites it"
    );
    assert!(passed > 0, "no conformance case ran");
}

/// The operations whose input is a value in a host's form
/// (`conformance/README.md`, "Host forms").
const HOST_FORMS: [&str; 4] = [
    "conform",
    "r8d_write",
    "descriptor_write",
    "descriptor_read",
];

/// The difference between the facts that a case lists in `requires` and those
/// that its input's tags state, for a case of an operation of `HOST_FORMS` and
/// a case that lists `requires`; `None` where they agree. `storage` beside a
/// `$map` is the case's to list, since whether the map's storage differs from
/// that of its stored form depends on the type.
fn requires_differs(op: &str, case: &Value) -> Option<String> {
    let listed = case.get("requires");
    if listed.is_none() && !HOST_FORMS.contains(&op) {
        return None;
    }
    let listed: std::collections::BTreeSet<&str> = listed
        .and_then(Value::as_array)
        .into_iter()
        .flatten()
        .filter_map(Value::as_str)
        .collect();
    let (stated, possible) = host::stated_facts(&case["input"]);
    let omitted: Vec<&str> = stated
        .iter()
        .filter(|f| !listed.contains(*f))
        .copied()
        .collect();
    let other: Vec<&str> = listed
        .iter()
        .filter(|f| !stated.contains(*f) && !possible.contains(*f))
        .copied()
        .collect();
    (!omitted.is_empty() || !other.is_empty()).then(|| {
        format!(
            "`requires` omits {omitted:?}, which the input's tags state, and lists {other:?}, which they do not"
        )
    })
}

/// The operations that each runner runs, from `conformance/hosts.json`.
struct Hosts(Value);

impl Hosts {
    fn read(dir: &Path) -> Self {
        let text = std::fs::read_to_string(dir.join("hosts.json")).expect("conformance/hosts.json");
        Hosts(serde_json::from_str(&text).expect("conformance/hosts.json is JSON"))
    }

    /// The operations that the runner `runner` of `host` runs.
    fn runs(&self, host: &str, runner: &str) -> std::collections::HashSet<String> {
        self.0["hosts"][host]["runners"][runner]["runs"]
            .as_array()
            .unwrap_or_else(|| {
                panic!("conformance/hosts.json names no runner `{runner}` of `{host}`")
            })
            .iter()
            .map(|op| op.as_str().unwrap().to_string())
            .collect()
    }

    /// The cases that some runner lists in its `skips`, each as
    /// `<suite without .json>:<id>`, with the host and the runner.
    fn skips(&self) -> Vec<(String, String, String)> {
        let mut out = Vec::new();
        for (host, h) in self.0["hosts"].as_object().unwrap() {
            for (runner, r) in h["runners"].as_object().unwrap() {
                if let Some(skips) = r["skips"].as_object() {
                    for key in skips.keys() {
                        out.push((key.clone(), host.clone(), runner.clone()));
                    }
                }
            }
        }
        out
    }

    /// The reason that the runner `runner` of `host` gives for its skip of
    /// the case `key`, `<suite without .json>:<id>`, where it lists one.
    fn skip(&self, host: &str, runner: &str, key: &str) -> Option<&str> {
        self.0["hosts"][host]["runners"][runner]["skips"][key].as_str()
    }

    /// Whether a runner of any host runs `op`.
    fn named(&self, op: &str) -> bool {
        let mut hosts = self.0["hosts"].as_object().unwrap().values();
        hosts.any(|h| Hosts::runs_in(h, op))
    }

    /// Whether a runner of the host `h` runs `op`.
    fn runs_in(h: &Value, op: &str) -> bool {
        let mut runners = h["runners"].as_object().unwrap().values();
        runners.any(|r| r["runs"].as_array().unwrap().iter().any(|o| o == op))
    }

    /// The operations that a host lists in its `without`, each of which every host either
    /// runs or lists: what differs from that.
    fn unstated(&self) -> Vec<String> {
        let hosts = self.0["hosts"].as_object().unwrap();
        let listed = hosts.values().filter_map(|h| h["without"].as_object());
        let ops: std::collections::BTreeSet<&String> = listed.flat_map(|w| w.keys()).collect();
        let mut out = Vec::new();
        for op in ops {
            for (host, h) in hosts {
                if Hosts::runs_in(h, op) == h["without"].get(op).is_some() {
                    out.push(format!(
                        "conformance/hosts.json: `{host}` must either run `{op}` or list it in `without`"
                    ));
                }
            }
        }
        out
    }
}

/// The report of a run: one line of JSON for each case.
#[derive(Default)]
struct Report(Vec<String>);

impl Report {
    fn case(&mut self, suite: &str, id: &str, op: &str, status: &str, reason: Option<&str>) {
        let mut line = serde_json::json!({"suite": suite, "id": id, "op": op, "status": status});
        if let Some(r) = reason {
            line["reason"] = Value::from(r);
        }
        self.0.push(line.to_string());
    }

    /// Writes the report to `target/conformance/<runner>/report.jsonl` at the
    /// root of the repository.
    fn write(&self, dir: &Path, runner: &str) {
        let out = dir.join("../target/conformance").join(runner);
        std::fs::create_dir_all(&out).unwrap();
        std::fs::write(out.join("report.jsonl"), self.0.join("\n") + "\n").unwrap();
    }
}

/// The declarations of a suite with those of `options.declared` of its case `case`,
/// a document of the namespace of the suite's one document, in place of the types of
/// their names.
fn declared_over(suite: &Value, case: &Value) -> DocumentSet {
    let mut ir = suite["ir"][0].clone();
    let types = ir["types"].as_array_mut().unwrap();
    for now in case["options"]["declared"]["types"].as_array().unwrap() {
        types.retain(|t| t["name"] != now["name"]);
        types.push(now.clone());
    }
    DocumentSet::from_json(&[ir.to_string()], &rtemis_r8::rules::NoLookup).unwrap()
}

/// Checks the tables of a case of an operation that another host runs: each
/// table of its input reads by its type, and its expected result table hashes
/// to the hash that `tools/reference-canonical.mjs` wrote. A table whose input
/// holds a host's form is read by the host alone.
fn check_table_case(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    let value = &case["expect"]["value"];
    if value.is_null() {
        return None;
    }
    let docs = need!(ir, "the suite's `ir`");
    let hash_of = |ty: &Value, doc: &Value| -> Result<String, String> {
        let ty = type_name(ty).map_err(|w| format!("`type` {}", w.0))?;
        content_hash(doc, &ty, docs).map_err(|e| format!("{e:?}"))
    };
    let inputs: Vec<(&Value, &Value)> = match case["input"].as_array() {
        Some(tables) => tables
            .iter()
            .map(|t| (&t["type"], &t["document"]))
            .collect(),
        None => vec![(&case["type"], &case["input"])],
    };
    if case.get("requires").is_none() {
        for (ty, doc) in inputs {
            if let Err(e) = hash_of(ty, doc) {
                return Some(format!("an input table does not read: {e}"));
            }
        }
    }
    let want = need!(value["hash"].as_str(), "`expect.value.hash`");
    match hash_of(&value["type"], &value["document"]) {
        Ok(h) if h == want => None,
        Ok(h) => Some(format!(
            "the expected table hashes to {h}, and the case states {}",
            value["hash"]
        )),
        Err(e) => Some(format!("the expected table does not read: {e}")),
    }
}

/// Runs one `message` case: the text of the progress message of a map's
/// start (`input.phase` `start`) or end, at the place `input.place`, its line
/// with `input.timestamp` and `input.caller`, and the name of its engine, for
/// the host `input.host`, compared exactly.
fn run_message(case: &Value) -> Option<String> {
    use rtemis_r8::message::{Body, Path, Place, Size, line, map_end_text, map_start_text};
    let input = &case["input"];
    let n = |v: &Value| v.as_u64();
    let place = Place {
        path: match need!(input["place"]["path"].as_str(), "`input.place.path`") {
            "rust" => Path::Rust,
            _ => Path::Host,
        },
        bodies: need!(input["place"]["bodies"].as_array(), "`input.place.bodies`")
            .iter()
            .map(|b| Body {
                function: b["function"].as_str().unwrap_or_default().to_string(),
                in_rust: b["in_rust"].as_bool().unwrap_or_default(),
            })
            .collect(),
    };
    let host = need!(input["host"].as_str(), "`input.host`");
    let text = match need!(input["phase"].as_str(), "`input.phase`") {
        "start" => {
            let size = Size {
                columns: n(&input["size"]["columns"]),
                groups: n(&input["size"]["groups"]),
                items: n(&input["size"]["items"]),
                calls: n(&input["size"]["calls"]),
            };
            map_start_text(
                need!(input["label"].as_str(), "`input.label`"),
                &size,
                &place,
                host,
            )
        }
        _ => map_end_text(
            need!(input["wall"].as_f64(), "`input.wall`"),
            input["cpu"].as_f64(),
            need!(n(&input["threads"]), "`input.threads`"),
            &place,
            host,
        ),
    };
    let got = serde_json::json!({
        "text": text,
        "line": line(need!(input["timestamp"].as_str(), "`input.timestamp`"), &[&text], input["caller"].as_str(), host),
        "engine": place.engine().name(host),
    });
    (got != case["expect"]).then(|| format!("expected {}, got {got}", case["expect"]))
}

/// Runs one `unmatched` case: the refusal of the arguments of a call that
/// match no parameter, its headline, what the call takes, what it got, and
/// each suggestion, in the syntax of `host`, compared exactly.
fn run_unmatched(case: &Value) -> Option<String> {
    use rtemis_r8::diagnostic::Diagnostic;
    use rtemis_r8::diagnostic::relations::{Relation, Unmatched, unmatched_received};
    use rtemis_r8::problem::{Neutral, RSyntax, Syntax};
    let input = &case["input"];
    let strings = |k: &str| -> Vec<String> {
        input[k]
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(Value::as_str)
            .map(String::from)
            .collect()
    };
    let arguments: Vec<Unmatched> = need!(input["arguments"].as_array(), "`input.arguments`")
        .iter()
        .map(|a| Unmatched {
            name: a["name"].as_str().map(String::from),
            text: a["text"].as_str().unwrap_or_default().to_string(),
        })
        .collect();
    let s: &dyn Syntax = match need!(input["host"].as_str(), "`input.host`") {
        "R" => &RSyntax,
        _ => &Neutral,
    };
    let relation = Relation::CallArgumentsUnmatched {
        function: need!(input["function"].as_str(), "`input.function`").to_string(),
        parameters: strings("parameters"),
        keyword: strings("keyword"),
        given: strings("given"),
        received: unmatched_received(&arguments, s),
        arguments,
    };
    let d = Diagnostic::refusal(&relation, s);
    let got = serde_json::json!({
        "code": d.code,
        "headline": d.headline,
        "expected": d.expected,
        "received": d.received.as_ref().map(|r| r.words(s)),
        "suggestions": d.suggestions.iter().map(|x| x.text(s)).collect::<Vec<_>>(),
    });
    (got != case["expect"]).then(|| format!("expected {}, got {got}", case["expect"]))
}

/// Runs one `missing` case: the refusal of a call of the suite's function
/// `type`, or of its trait's method `input.method`, that omits the argument
/// of the required parameter `input.parameter`, in the syntax of `input.host`,
/// compared exactly.
fn run_missing(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::problem::{Neutral, RSyntax, Syntax};
    use rtemis_r8::table::argument_missing;
    let Some(docs) = ir else {
        return Some("a `missing` case needs the suite's `ir`".into());
    };
    let input = &case["input"];
    let q = need!(type_name(&case["type"]), "`type`");
    let s: &dyn Syntax = match need!(input["host"].as_str(), "`input.host`") {
        "R" => &RSyntax,
        _ => &Neutral,
    };
    let method = input["method"].as_str();
    let Some(d) = argument_missing(
        docs,
        &q,
        method,
        need!(input["parameter"].as_str(), "`input.parameter`"),
        s,
    ) else {
        return Some("the suite declares no such parameter".into());
    };
    let got = serde_json::json!({
        "code": d.code,
        "headline": d.headline,
        "expected": d.expected,
        "received": d.received.as_ref().map(|r| r.words(s)),
        "suggestions": d.suggestions.iter().map(|x| x.text(s)).collect::<Vec<_>>(),
    });
    (got != case["expect"]).then(|| format!("expected {}, got {got}", case["expect"]))
}

/// A case of `set_call`: the reader of a call of `r8set()` over the kinds of
/// its arguments (`SetCall::of()`), then the columns of `x` that `types`
/// converts (`SetCall::add_converted()`), over `options.held`, and the
/// computed columns of `options.computed` (`SetCall::add_computed()`).
fn run_set_call(case: &Value) -> Option<String> {
    use rtemis_r8::ir::FieldType;
    use rtemis_r8::table::assign::{
        SetArgs, SetCall, SetColumn, SetFault, StatementArg, TypeArg, ValueEntry,
    };
    let input = &case["input"];
    let options = &case["options"];
    let values: Vec<(Option<&str>, ValueEntry)> = input["values"]
        .as_array()
        .map(|a| {
            a.iter()
                .map(|v| {
                    let kind = match v["kind"].as_str() {
                        Some("null") => ValueEntry::Null,
                        Some("vector") => ValueEntry::Vector,
                        Some("calc") => ValueEntry::Calc,
                        _ => ValueEntry::Other,
                    };
                    (v["name"].as_str(), kind)
                })
                .collect()
        })
        .unwrap_or_default();
    fn statement(v: &Value) -> StatementArg<'_> {
        match v {
            Value::Null => StatementArg::Null,
            Value::Array(a) => StatementArg::Texts(
                a.iter()
                    .map(|s| (s["column"].as_str(), s["text"].as_str()))
                    .collect(),
            ),
            _ => StatementArg::Other,
        }
    }
    fn marks<'v>(v: &'v Value, mark: &str) -> StatementArg<'v> {
        match v {
            Value::Null => StatementArg::Null,
            Value::Array(a) => StatementArg::Marks(
                a.iter()
                    .map(|s| (s["column"].as_str(), s[mark].as_bool()))
                    .collect(),
            ),
            _ => StatementArg::Other,
        }
    }
    let types: Vec<(&str, TypeArg)> = input["types"]
        .as_array()
        .map(|a| {
            a.iter()
                .map(|t| {
                    let ty = match t["type"].as_str() {
                        Some("other") => TypeArg::Other,
                        _ => TypeArg::Type(FieldType::Double(Default::default())),
                    };
                    (t["name"].as_str().unwrap_or_default(), ty)
                })
                .collect()
        })
        .unwrap_or_default();
    let args = SetArgs {
        values,
        by: input["by"].as_bool().unwrap_or(false),
        types,
        units: statement(&input["units"]),
        descriptions: statement(&input["descriptions"]),
        of: statement(&input["of"]),
        sensitive: marks(&input["sensitive"], "sensitive"),
        unique: marks(&input["unique"], "unique"),
    };
    let held: Vec<&str> = options["held"]
        .as_array()
        .map(|a| a.iter().filter_map(Value::as_str).collect())
        .unwrap_or_default();
    let position = |k: &str| held.iter().position(|h| *h == k);
    let strings = |v: &Value| -> Vec<String> {
        v.as_array()
            .map(|a| {
                a.iter()
                    .filter_map(|s| s.as_str().map(str::to_string))
                    .collect()
            })
            .unwrap_or_default()
    };
    let computed = strings(&options["computed"]["names"]);
    let entry: Vec<usize> = options["computed"]["entry"]
        .as_array()
        .map(|a| {
            a.iter()
                .filter_map(|e| e.as_u64().map(|e| e as usize))
                .collect()
        })
        .unwrap_or_default();
    let read = || -> Result<(SetCall, Vec<usize>), SetFault> {
        let mut call = SetCall::of(&args)?;
        let converted = call.add_converted(&position)?;
        if !computed.is_empty() {
            call.add_computed(&computed, &entry)?;
        }
        Ok((call, converted))
    };
    let got = match read() {
        Err(fault) => {
            let s = rtemis_r8::problem::RSyntax;
            let d = fault.record(
                rtemis_r8::diagnostic::Received::of(rtemis_r8::diagnostic::Object::Null),
                &s,
            );
            serde_json::json!({ "fault": d.code })
        }
        Ok((call, converted)) => {
            let columns: Vec<Value> = call
                .columns
                .iter()
                .map(|c| match *c {
                    SetColumn::Vector(i) => serde_json::json!({ "vector": i }),
                    SetColumn::Computed { entry, column } => {
                        serde_json::json!({ "computed": { "entry": entry, "column": column } })
                    }
                })
                .collect();
            let names: Vec<&str> = (0..call.columns.len()).map(|i| call.name(i)).collect();
            let statements: Vec<Value> = call
                .statements
                .iter()
                .map(|s| {
                    serde_json::json!({
                        "column": s.column,
                        "fact": s.fact.name(),
                        "text": s.text,
                    })
                })
                .collect();
            serde_json::json!({
                "columns": columns,
                "names": names,
                "converted": converted,
                "statements": statements,
            })
        }
    };
    (got != case["expect"]).then(|| format!("expected {}, got {got}", case["expect"]))
}

/// Runs one `clean_names` case: the clean names of the input's names in the
/// style of `options.style`, after the names of `like`, compared exactly.
fn run_clean_names(case: &Value) -> Option<String> {
    use rtemis_r8::name::clean::{Like, Style, clean_names};
    let style = need!(
        Style::parse(need!(case["options"]["style"].as_str(), "`options.style`")),
        "`options.style`"
    );
    let ascii = case["options"]["ascii"].as_bool().unwrap_or(true);
    let names: Vec<&str> = need!(case["input"]["names"].as_array(), "`input.names`")
        .iter()
        .filter_map(Value::as_str)
        .collect();
    let like: Vec<Like<'_>> = case["input"]["like"]
        .as_array()
        .map(|a| {
            a.iter()
                .filter_map(|l| {
                    Some(Like {
                        name: l["name"].as_str()?,
                        source_name: l["source_name"].as_str(),
                    })
                })
                .collect()
        })
        .unwrap_or_default();
    let got = clean_names(&names, style, ascii, &like);
    let want: Vec<&str> = need!(case["expect"]["names"].as_array(), "`expect.names`")
        .iter()
        .filter_map(Value::as_str)
        .collect();
    (got != want).then(|| format!("expected {want:?}, got {got:?}"))
}

/// Runs one `text` case: the host-neutral text of an expression of the IR,
/// and R's where the case gives it (`expect.r`), compared exactly.
fn run_text(case: &Value) -> Option<String> {
    let e: rtemis_r8::ir::Logic = match serde_json::from_value(case["input"].clone()) {
        Ok(e) => e,
        Err(e) => return Some(format!("the expression does not read: {e}")),
    };
    let got = rtemis_r8::rules::text::text(&e);
    let want = need!(case["expect"]["text"].as_str(), "`expect.text`");
    if got != want {
        return Some(format!("expected {want:?}, got {got:?}"));
    }
    let want_r = case["expect"]["r"].as_str().unwrap_or(want);
    let got_r = rtemis_r8::rules::text::text_in(&e, &rtemis_r8::problem::r::RSyntax);
    (got_r != want_r).then(|| format!("expected R's {want_r:?}, got {got_r:?}"))
}

/// The entries of a `calc`, `summarize`, `map`, or `plan` case
/// (`options.entries`): each one's name, expression, exact names of its
/// columns, and stated type.
struct CaseEntries {
    names: Vec<Option<String>>,
    exprs: Vec<rtemis_r8::ir::Logic>,
    given: Vec<Option<Vec<String>>>,
    types: Vec<Option<rtemis_r8::ir::FieldType>>,
}

/// Why a case's entries do not read: a refusal of the reader of rules, which
/// the case's expected errors name, or a fault of the case.
enum EntriesError {
    Refused(Vec<rtemis_r8::rules::RuleError>),
    Case(String),
}

impl CaseEntries {
    fn read(options: &Value) -> Result<CaseEntries, EntriesError> {
        let Some(items) = options["entries"].as_array() else {
            return Err(EntriesError::Case(
                "the case has no `options.entries`".into(),
            ));
        };
        let mut out = CaseEntries {
            names: Vec::new(),
            exprs: Vec::new(),
            given: Vec::new(),
            types: Vec::new(),
        };
        for (i, e) in items.iter().enumerate() {
            out.names.push(e["name"].as_str().map(str::to_string));
            out.exprs
                .push(rtemis_r8::ir::Logic::from_value(&e["expr"]).map_err(EntriesError::Refused)?);
            out.given.push(e["names"].as_array().map(|a| {
                a.iter()
                    .filter_map(|n| n.as_str().map(str::to_string))
                    .collect()
            }));
            out.types.push(match e.get("type") {
                Some(t) => Some(serde_json::from_value(t.clone()).map_err(|e| {
                    EntriesError::Case(format!("the stated type of entry {i} does not read: {e}"))
                })?),
                None => None,
            });
        }
        Ok(out)
    }

    fn entries(&self) -> Vec<rtemis_r8::rules::calc::Entry<'_>> {
        (0..self.exprs.len())
            .map(|i| rtemis_r8::rules::calc::Entry {
                name: self.names[i].as_deref(),
                expr: &self.exprs[i],
                names: self.given[i].as_deref(),
            })
            .collect()
    }
}

/// The selections of an expansion, as a case states them: each one's
/// host-neutral text, and R's where it differs (`r`).
fn selections_json(x: &rtemis_r8::rules::calc::Expansion) -> Value {
    x.selections
        .iter()
        .map(|s| {
            let text = rtemis_r8::rules::text::text(&s.each);
            let r = rtemis_r8::rules::text::text_in(&s.each, &rtemis_r8::problem::r::RSyntax);
            let mut out = serde_json::json!({
                "entry": s.entry,
                "each": text,
                "selected": s.columns.iter().filter(|c| c.left_out.is_none())
                    .map(|c| c.column.clone()).collect::<Vec<_>>(),
                "left_out": s.columns.iter().filter_map(|c| c.left_out
                    .map(|w| serde_json::json!([c.column, w.as_str()]))).collect::<Vec<_>>(),
            });
            if r != text {
                out["r"] = Value::String(r);
            }
            out
        })
        .collect()
}

/// The verdict of a case whose expansion is refused, by its errors.
fn entry_errors(errors: Vec<rtemis_r8::rules::RuleError>, case: &Value) -> Option<String> {
    let got = sorted_errors(errors.into_iter().map(|e| (e.path, e.code.into(), None)));
    if case["expect"].get("errors").is_none() {
        return Some(format!("errors {got:?}, expected {}", case["expect"]));
    }
    let want = expected_errors(&case["expect"]);
    (got != want).then(|| format!("errors {got:?}, expected {want:?}"))
}

fn run_plan(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::ir::{Logic, TypeDef};
    use rtemis_r8::plan::{ListCall, TableCall, headline, list_plan, mermaid, table_plan};
    use rtemis_r8::rules::TypeLookup;
    use rtemis_r8::rules::calc::{Naming, NotComputed, expand, plan};
    let Some(docs) = ir else {
        return Some("a `plan` case needs the suite's `ir`".to_string());
    };
    let options = &case["options"];
    let in_rust: Vec<QualifiedName> = options["in_rust"]
        .as_array()
        .map(|a| {
            a.iter()
                .filter_map(|q| QualifiedName::parse(q.as_str()?).ok())
                .collect()
        })
        .unwrap_or_default();
    let function = options["function"].as_str().unwrap_or("R8::map");
    let plan = if let Some(typed) = options["typed"].as_str() {
        let typed = need!(QualifiedName::parse(typed), "`options.typed`");
        let items = need!(case["input"].as_array(), "`input`").len() as u64;
        list_plan(
            &ListCall {
                function,
                typed: &typed,
                items,
                in_rust: in_rust.contains(&typed),
                host: "r",
            },
            docs,
        )
    } else {
        let ty = need!(type_name(&case["type"]), "`type`");
        let Some(TypeDef::Table(def)) = docs.find(&ty) else {
            return Some(format!("`{ty}` is not a table of the suite's `ir`"));
        };
        let by: Vec<&str> = options["by"]
            .as_array()
            .map(|a| a.iter().filter_map(Value::as_str).collect())
            .unwrap_or_default();
        let parsed = match CaseEntries::read(options) {
            Ok(p) => p,
            Err(EntriesError::Refused(errors)) => return entry_errors(errors, case),
            Err(EntriesError::Case(m)) => return Some(m),
        };
        let naming = if options["map"].as_bool().unwrap_or(false) {
            Naming::Columns
        } else {
            Naming::Entries
        };
        let expansion = match expand(
            rtemis_r8::access::Json::new(&case["input"]),
            def,
            &by,
            &parsed.entries(),
            naming,
        ) {
            Ok(x) => x,
            Err(NotComputed::Entry { errors, .. }) => return entry_errors(errors, case),
            Err(other) => return Some(format!("{other:?}")),
        };
        let names: Vec<String> = expansion.columns.iter().map(|c| c.name.clone()).collect();
        let exprs: Vec<Logic> = expansion.columns.iter().map(|c| c.expr.clone()).collect();
        let refs: Vec<&Logic> = exprs.iter().collect();
        let columns: Vec<&str> = names.iter().map(String::as_str).collect();
        let summary = options["summary"].as_bool().unwrap_or(true);
        let threads = options["threads"].as_u64().unwrap_or(1) as usize;
        let table = rtemis_r8::access::Json::new(&case["input"]);
        let planned = match plan(table, def, &by, &refs, &[], docs, summary, threads, None) {
            Ok(p) => p,
            Err(NotComputed::Key(m)) => {
                let got = serde_json::json!({"key_error": m.text()});
                return (got != case["expect"])
                    .then(|| format!("{got}, expected {}", case["expect"]));
            }
            Err(NotComputed::Rule { errors, .. }) => {
                let got = sorted_errors(errors.into_iter().map(|e| (e.path, e.code.into(), None)));
                let want = expected_errors(&case["expect"]);
                return (got != want).then(|| format!("errors {got:?}, expected {want:?}"));
            }
            Err(other) => return Some(format!("{other:?}")),
        };
        let call = TableCall {
            function,
            label: options["label"].as_str().unwrap_or(""),
            table: &ty,
            by: &by,
            columns: &columns,
            exprs: &refs,
            summary,
            threads,
            host: "r",
        };
        let plan = table_plan(&call, &planned, docs, &|f| in_rust.contains(f));
        // A run with a trace builds the plan that the dry run gives, by the same
        // compiled step; its statuses and times aside, the two are equal.
        let is_rust = |f: &QualifiedName| in_rust.contains(f);
        let mut trace = rtemis_r8::rules::calc::Trace {
            call,
            in_rust: &is_rust,
            before: 0.0,
            plan: None,
        };
        let _ = rtemis_r8::rules::calc::compute_into(
            rtemis_r8::access::Json::new(&case["input"]),
            def,
            &by,
            &refs,
            &[],
            docs,
            &rtemis_r8::rules::calc::NoFunctions,
            summary,
            threads,
            &mut rtemis_r8::rules::calc::OwnColumns,
            Some(&mut trace),
        );
        let mut run = need!(trace.plan, "the run's plan");
        for n in &mut run.nodes {
            n.status = rtemis_r8::plan::Status::Pending;
            n.t_start = None;
            n.t_end = None;
            n.meta.busy = None;
            n.meta.group = None;
            n.meta.row = None;
            n.meta.message = None;
        }
        if run != plan {
            return Some(format!(
                "the run's plan differs from the dry run's: {}",
                serde_json::to_string(&run).unwrap_or_default()
            ));
        }
        plan
    };
    let got = serde_json::json!({
        "plan": need!(serde_json::to_value(&plan), "the plan's JSON"),
        "headline": headline(&plan, "R"),
        "mermaid": mermaid(&plan, "R"),
    });
    (got != case["expect"]).then(|| format!("expected {}, got {got}", case["expect"]))
}

/// Runs one `call` case: the errors of the document of a call of the
/// function `type`, and the rules left unchecked. The arguments of a valid
/// call satisfy the function's JSON Schema of arguments, and those of a call
/// whose problems are all structural do not.
fn run_call(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::call::{arguments_schema, read_call};
    let Some(docs) = ir else {
        return Some("a `call` case needs the suite's `ir`".into());
    };
    let f = need!(type_name(&case["type"]), "`type`");
    let text = case["input"].to_string();
    let mut cache = rtemis_r8::validate::RuleCache::new();
    let rule_of = |e: &rtemis_r8::validate::ValueError| match (&e.rule, e.rule_index) {
        (Some(r), _) => Some(r.to_string()),
        (None, Some(i)) => Some(format!("#{i}")),
        (None, None) => None,
    };
    let (got, unchecked) = match read_call(&text, std::slice::from_ref(&f), docs, &mut cache) {
        Ok(call) => (
            Vec::new(),
            sorted_errors(
                call.unchecked
                    .iter()
                    .map(|e| (e.path.clone(), e.code.to_string(), rule_of(e))),
            ),
        ),
        Err(errors) => (
            sorted_errors(
                errors
                    .iter()
                    .map(|e| (e.path.clone(), e.code.to_string(), rule_of(e))),
            ),
            Vec::new(),
        ),
    };
    let want = expected_errors(&case["expect"]);
    let want_unchecked = match case["expect"].get("unchecked") {
        Some(u) => expected_errors(&serde_json::json!({ "errors": u })),
        None => Vec::new(),
    };
    if got != want {
        return Some(format!("errors {got:?}, expected {want:?}"));
    }
    if unchecked != want_unchecked {
        return Some(format!(
            "unchecked {unchecked:?}, expected {want_unchecked:?}"
        ));
    }
    if let (Ok(schema), Some(args)) = (
        arguments_schema(&f, docs, false),
        case["input"].get("arguments"),
    ) {
        let structural = |code: &str| {
            !matches!(
                code,
                "rule_violation"
                    | "rule_error"
                    | "version_missing"
                    | "version_older"
                    | "version_newer"
                    | "unknown_function"
                    | "call_form"
            )
        };
        let accepted = jsonschema::draft202012::is_valid(&schema, args);
        if got.is_empty() && !accepted {
            return Some("the schema of the arguments rejects a valid call".into());
        }
        if !got.is_empty() && got.iter().all(|(_, c, _)| structural(c)) && accepted {
            return Some("the schema of the arguments accepts an invalid call".into());
        }
    }
    None
}

/// Runs one `guarantee` case: the entry of a call of the function over its
/// arguments, and its exit over the value that the body gives, with the message
/// of the refusal.
fn run_guarantee(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::access::JsonOf;
    use rtemis_r8::diagnostic::problems::{Context, NoObjects, Site, record};
    use rtemis_r8::problem::RSyntax;
    use rtemis_r8::rules::{Guarantees, TypeLookup};
    use rtemis_r8::tree::TreeRef;
    let Some(docs) = ir else {
        return Some("a `guarantee` case needs the suite's `ir`".into());
    };
    let name = need!(type_name(&case["type"]), "`type`");
    let f = need!(docs.function_of(&name), "a function of the suite's `ir`");
    let Some(rtemis_r8::ir::ReturnType::Type(result)) = &f.return_type else {
        return Some("a `guarantee` case needs a function with `return_type`".into());
    };
    let g = match Guarantees::compile(&f.ensures, &f.rule_scope(), result, docs) {
        Ok(g) => std::sync::Arc::new(g),
        Err(e) => return Some(e.message),
    };
    let args = tree_of(&case["input"]["arguments"]);
    let value = tree_of(&case["input"]["value"]);
    let (at, errors) = match g.enter(JsonOf::of(TreeRef::new(&args)), docs, |_| (), |x| x) {
        Ok(kept) => {
            let value = JsonOf::of(TreeRef::new(&value));
            ("exit", kept.check(value, docs))
        }
        Err(errors) => ("entry", errors),
    };
    let rule_of = |e: &rtemis_r8::validate::ValueError| match (&e.rule, e.rule_index) {
        (Some(r), _) => Some(r.to_string()),
        (None, i) => i.map(|i| format!("#{i}")),
    };
    let got =
        sorted_errors((errors.iter()).map(|e| (e.path.clone(), e.code.to_string(), rule_of(e))));
    let want = expected_errors(&case["expect"]);
    if got != want {
        return Some(format!("errors {got:?}, expected {want:?}"));
    }
    let at = (!errors.is_empty()).then_some(at);
    if at != case["expect"]["refused_at"].as_str() {
        return Some(format!("refused at {at:?}"));
    }
    let site = match at {
        Some("entry") => Site::Argument,
        _ => Site::Result,
    };
    let mut context = Context::of(site, &format!("{}()", name.name));
    context.hide_values = case["options"]["hide_values"] == true;
    let text = at.map(|_| record(&errors, &context, &NoObjects, docs, &RSyntax).render(&RSyntax));
    let want = case["expect"]["r"].as_str();
    (text.as_deref() != want).then(|| format!("message\n{}", text.unwrap_or_default()))
}

/// Runs one `set_rules` case: the problems of a table value's rows against
/// the rules given as its own, in place of those it has, by
/// `check_own_rules()` and by the validation of the table holding them in
/// `"$rules"` with `Options::rules_given`, as `r8to_raven(x, rules = )` checks
/// them, which report each problem at the same place.
fn run_set_rules(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::ir::{RuleDef, TypeDef};
    use rtemis_r8::rules::TypeLookup;
    use rtemis_r8::validate::{Options, RuleCache, check_access, check_own_rules};
    let Some(docs) = ir else {
        return Some("a `set_rules` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let Some(TypeDef::Table(def)) = docs.find(&ty) else {
        return Some(format!("`{ty}` is not a table of the suite's `ir`"));
    };
    let own: Vec<RuleDef> = need!(
        serde_json::from_value(case["options"]["rules"].clone()),
        "`options.rules`"
    );
    let table = rtemis_r8::access::Json::new(&case["input"]);
    let found = check_own_rules(
        table,
        &def.columns,
        &def.rules,
        &own,
        docs,
        &mut RuleCache::new(),
    );
    let messages: Vec<String> = found.iter().map(|e| e.message.clone()).collect();
    let got = sorted_errors(found.into_iter().map(|e| {
        let rule = match (&e.rule, e.rule_index) {
            (Some(r), _) => Some(r.to_string()),
            (None, Some(i)) => Some(format!("#{i}")),
            (None, None) => None,
        };
        (e.path, e.code.to_string(), rule)
    }));
    let want = if case["expect"].get("valid").is_some() {
        Vec::new()
    } else {
        expected_errors(&case["expect"])
    };
    if got != want {
        return Some(format!(
            "errors {got:?}, expected {want:?}, messages {messages:?}"
        ));
    }
    let mut held = case["input"].clone();
    held["$rules"] = case["options"]["rules"].clone();
    let options = Options {
        rules_given: true,
        ..Options::default()
    };
    let checked = check_access(
        rtemis_r8::access::Json::new(&held),
        &ty,
        docs,
        &mut RuleCache::new(),
        options,
    );
    let given = sorted_errors(checked.errors.into_iter().map(|e| {
        let rule = match (&e.rule, e.rule_index) {
            (Some(r), _) => Some(r.to_string()),
            (None, Some(i)) => Some(format!("#{i}")),
            (None, None) => None,
        };
        (e.path, e.code.to_string(), rule)
    }));
    (given != want).then(|| format!("with `rules_given`, errors {given:?}, expected {want:?}"))
}

/// Runs one `keep_rules` case: the rules that a table keeps after the renames
/// of its columns and a change to the columns of `options.columns`, and the
/// rules that it leaves.
fn run_keep_rules(case: &Value) -> Option<String> {
    use rtemis_r8::ir::RuleDef;
    use rtemis_r8::metadata::TableMetadata;
    let rules: Vec<RuleDef> = need!(
        serde_json::from_value(case["input"]["rules"].clone()),
        "`input.rules`"
    );
    let renames: std::collections::BTreeMap<String, String> = match case["options"].get("renames") {
        Some(r) => need!(serde_json::from_value(r.clone()), "`options.renames`"),
        None => Default::default(),
    };
    let columns: Vec<String> = need!(
        serde_json::from_value(case["options"]["columns"].clone()),
        "`options.columns`"
    );
    let (kept, dropped) = TableMetadata::empty(columns.len())
        .with_rules(rules)
        .rename_rules(&|n| renames.get(n).cloned())
        .split_rules(|n| columns.iter().any(|c| c == n));
    let got = serde_json::json!({
        "rules": need!(serde_json::to_value(kept.rules()), "the rules' JSON"),
        "dropped": dropped
            .into_iter()
            .map(|(at, columns)| serde_json::json!({"rule_index": at, "columns": columns}))
            .collect::<Vec<_>>(),
    });
    (got != case["expect"]).then(|| format!("expected {}, got {got}", case["expect"]))
}

/// Runs one `rules_of` case: the rules that the rows of a value of the table
/// type `type` satisfy, whose own rules are `input.rules`, in order.
fn run_rules_of(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::ir::{RuleDef, TypeDef};
    use rtemis_r8::metadata::TableMetadata;
    use rtemis_r8::rules::TypeLookup;
    let Some(docs) = ir else {
        return Some("a `rules_of` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let Some(TypeDef::Table(def)) = docs.find(&ty) else {
        return Some(format!("`{ty}` is not a table of the suite's `ir`"));
    };
    let own: Vec<RuleDef> = need!(
        serde_json::from_value(case["input"]["rules"].clone()),
        "`input.rules`"
    );
    let rules = TableMetadata::empty(def.columns.len())
        .with_rules(own)
        .rules_with_type(def);
    let got = serde_json::json!({"rules": need!(serde_json::to_value(rules), "the rules' JSON")});
    (got != case["expect"]).then(|| format!("expected {}, got {got}", case["expect"]))
}

/// Runs one `columns` case: the rows of `R8::Columns` that `r8columns()` gives
/// of a value of the table type `type`, `input`, one for each of its columns,
/// in order (`rtemis_r8::table::columns::columns()`).
fn run_columns(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::rules::TypeLookup;
    let Some(docs) = ir else {
        return Some("a `columns` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let Some(TypeDef::Table(def)) = docs.find(&ty) else {
        return Some(format!("`{ty}` is not a table of the suite's `ir`"));
    };
    let problems = validate(&case["input"], &ty, docs);
    if !problems.is_empty() {
        return Some(format!("the input is invalid: {problems:?}"));
    }
    columns_of(rtemis_r8::access::Json::new(&case["input"]), def, case)
}

/// The outcome of a `columns` case over its table in any host's form.
fn columns_of<'a, A: rtemis_r8::access::Access<'a>>(
    doc: A,
    def: &rtemis_r8::ir::TableDef,
    case: &Value,
) -> Option<String> {
    use rtemis_r8::table::columns::{COLUMN_NAMES, columns};
    let table = match doc.table(&def.columns, def.open) {
        Ok(t) => t,
        Err(e) => return Some(format!("the input is no table: {e:?}")),
    };
    let meta = match doc.table_metadata(&def.columns, &table) {
        Ok(m) => m,
        Err(e) => return Some(format!("the input's metadata does not read: {e:?}")),
    };
    let names = table.columns.iter().map(|(n, _)| n.as_ref());
    let rows = columns(def, names.clone(), &meta, doc, |i| table.columns[i].1);
    let mut out = Vec::new();
    for (name, row) in names.zip(rows) {
        let row = match row {
            Ok(r) => r,
            Err(e) => return Some(format!("column `{name}` does not read: {e:?}")),
        };
        let mut m = serde_json::Map::new();
        m.insert("name".into(), name.into());
        m.insert("base_type".into(), row.base_type.into());
        m.insert("type".into(), neutral(&row.ty).into());
        for (k, v) in COLUMN_NAMES[3..7].iter().zip(row.facts()) {
            m.insert((*k).into(), v.map_or(Value::Null, Value::from));
        }
        m.insert("sensitive".into(), row.is_sensitive().into());
        m.insert("unique".into(), row.unique.into());
        m.insert("declared".into(), row.declared.is_some().into());
        out.push(Value::Object(m));
    }
    let got = serde_json::json!({ "columns": out });
    (got != case["expect"]).then(|| format!("expected {}, got {got}", case["expect"]))
}

/// Runs one `schema` case: the IR of the type that `r8schema()` gives of a
/// value of the table type `type`, `input`
/// (`rtemis_r8::table::columns::schema()`).
fn run_schema(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::rules::TypeLookup;
    let Some(docs) = ir else {
        return Some("a `schema` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let Some(TypeDef::Table(def)) = docs.find(&ty) else {
        return Some(format!("`{ty}` is not a table of the suite's `ir`"));
    };
    let problems = validate(&case["input"], &ty, docs);
    if !problems.is_empty() {
        return Some(format!("the input is invalid: {problems:?}"));
    }
    schema_of(rtemis_r8::access::Json::new(&case["input"]), def, case)
}

/// The outcome of a `schema` case over its table in any host's form.
fn schema_of<'a, A: rtemis_r8::access::Access<'a>>(
    doc: A,
    def: &rtemis_r8::ir::TableDef,
    case: &Value,
) -> Option<String> {
    use rtemis_r8::table::columns::schema;
    let table = need!(
        doc.table(&def.columns, def.open)
            .map_err(|e| format!("{e:?}")),
        "the input's table"
    );
    let meta = need!(
        doc.table_metadata(&def.columns, &table)
            .map_err(|e| format!("{e:?}")),
        "the input's metadata"
    );
    let names = table.columns.iter().map(|(n, _)| n.as_ref());
    let got = need!(
        schema(def, names, &meta, doc, |i| table.columns[i].1).map_err(|e| format!("{e:?}")),
        "the schema"
    );
    let got = serde_json::json!({ "type": need!(serde_json::to_value(&got), "the schema's JSON") });
    (got != case["expect"]).then(|| format!("expected {}, got {got}", case["expect"]))
}

/// Runs one `assign` case: the description of the result of a write of columns
/// or of cells, or of `r8set()`, of the columns `input.given` into a value of
/// the table `type`,
/// whose columns, in order, are `input.columns`, each with the type that it
/// holds and its unit, and whose own rules are `input.rules`.
fn run_assign(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::access::ColumnFacts;
    use rtemis_r8::ir::{FieldType, RuleDef, TypeDef};
    use rtemis_r8::metadata::{TableMetadata, is_default};
    use rtemis_r8::name_index::NameIndex;
    use rtemis_r8::rules::TypeLookup;
    use rtemis_r8::table::assign::{
        AssignCall, GivenColumn, NotAssigned, Source, WriteRefusal, assign, dry_run,
    };
    use rtemis_r8::table::facts::Fact;
    use rtemis_r8::table::part::Numbers;
    use rtemis_r8::table::part::Part;
    let Some(docs) = ir else {
        return Some("an `assign` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let Some(TypeDef::Table(def)) = docs.find(&ty) else {
        return Some(format!("`{ty}` is not a table of the suite's `ir`"));
    };
    let input = &case["input"];
    let options = &case["options"];
    let type_of = |v: &Value| -> Option<FieldType> { serde_json::from_value(v.clone()).ok() };
    let facts_of = |v: &Value| {
        let mut f = ColumnFacts::default();
        f.unit = v["unit"].as_str().map(str::to_string);
        f.description = v["description"].as_str().map(str::to_string);
        f.of = v["of"].as_str().map(str::to_string);
        f
    };
    let columns = need!(input["columns"].as_array(), "`input.columns`");
    let names: Vec<&str> = columns.iter().filter_map(|c| c["name"].as_str()).collect();
    let held: Vec<FieldType> = columns.iter().filter_map(|c| type_of(&c["type"])).collect();
    let mut b = TableMetadata::builder(columns.len());
    // A column that the type declares stores no type, nor one of the default
    // of its kind.
    for ((c, t), n) in columns.iter().zip(&held).zip(&names) {
        let declared = def.columns.iter().any(|d| d.name.as_str() == *n);
        b.push(
            Some(t.clone()).filter(|t| !is_default(t) && !declared),
            facts_of(c),
        );
    }
    let own: Vec<RuleDef> = match input.get("rules") {
        Some(r) => need!(serde_json::from_value(r.clone()), "`input.rules`"),
        None => Vec::new(),
    };
    let meta = b.finish().with_rules(own);
    // The origin of the numbers of a computed column, by its expression.
    let marks_integers = options["marks_integers"].as_bool().unwrap_or(false);
    let numbers = |g: &Value| match g.get("expression") {
        Some(e) => {
            let e = serde_json::from_value(e.clone()).expect("an expression of the IR");
            Numbers::of(&e, marks_integers)
        }
        None => Numbers::Data,
    };
    fn columns_of<'a>(
        given: &'a [Value],
        numbers: &dyn Fn(&Value) -> Numbers,
        type_of: &dyn Fn(&Value) -> Option<FieldType>,
    ) -> Vec<GivenColumn<'a>> {
        given
            .iter()
            .map(|g| GivenColumn {
                name: g["name"].as_str().unwrap_or_default(),
                stated_type: type_of(&g["stated_type"]),
                computed_type: type_of(&g["computed_type"]),
                numbers: numbers(g),
                unit: g["unit"].as_str(),
                converts: g["converts"].as_bool().unwrap_or(false),
                inferred_type: type_of(&g["inferred_type"]),
                removes: g["removes"].as_bool().unwrap_or(false),
                ..GivenColumn::default()
            })
            .collect()
    }
    let given = columns_of(
        need!(input["given"].as_array(), "`input.given`"),
        &numbers,
        &type_of,
    );
    let position = |k: &str| names.iter().position(|n| *n == k);
    let name_at = |i: usize| std::borrow::Cow::Borrowed(names[i]);
    let held_type = |i: usize| held.get(i).cloned();
    let sources = |columns: &[Source]| -> Vec<Value> {
        columns
            .iter()
            .map(|s| match *s {
                Source::X(i) => serde_json::json!({"x": i}),
                Source::Given(j) => serde_json::json!({"given": j}),
            })
            .collect()
    };
    let part_json = |p: &Part| {
        let ids = |rules: &[RuleDef]| -> Vec<Value> {
            rules
                .iter()
                .map(|r| r.id.as_ref().map_or(Value::Null, |i| i.as_str().into()))
                .collect()
        };
        let mut part = serde_json::json!({
            "columns": p.columns,
            "declared": p.declared.iter().map(|c| c.name.as_str()).collect::<Vec<_>>(),
            "rules": ids(&p.rules),
            "own_rules": p.meta.as_ref().map_or_else(Vec::new, |m| ids(m.rules())),
        });
        if let Some(rows) = &p.rows {
            part["rows"] = serde_json::json!(rows);
        }
        part
    };
    let errors = |e: Vec<rtemis_r8::validate::ValueError>| {
        let got = sorted_errors(e.into_iter().map(|e| (e.path, e.code.to_string(), None)));
        if case["expect"].get("errors").is_none() {
            return Some(format!("errors {got:?}, expected {}", case["expect"]));
        }
        let want = expected_errors(&case["expect"]);
        (got != want).then(|| format!("errors {got:?}, expected {want:?}"))
    };
    let pending = options["pending"]
        .as_array()
        .map(|a| columns_of(a, &numbers, &type_of))
        .unwrap_or_default();
    let stated: Option<Vec<ColumnFacts>> = options["facts"]
        .as_array()
        .map(|a| a.iter().map(facts_of).collect());
    let rows: Vec<u32> = options["rows"]
        .as_array()
        .map(|a| {
            a.iter()
                .filter_map(|r| r.as_u64().map(|r| r as u32))
                .collect()
        })
        .unwrap_or_default();
    let index = NameIndex::new(def.columns.len());
    let call = match options["call"].as_str() {
        Some("write") => AssignCall::Write,
        Some("write_cells") => AssignCall::WriteCells { rows: &rows },
        Some("set") => AssignCall::Set {
            facts: stated.as_deref(),
            statements: &[],
        },
        Some("dry_run") => {
            return match dry_run(
                def,
                &index,
                &ty,
                &meta,
                &position,
                &held_type,
                &given,
                &pending,
                &[],
            ) {
                Err(e) => errors(e),
                Ok((columns, part)) => {
                    let got = serde_json::json!({
                        "columns": sources(&columns),
                        "part": part_json(&part),
                    });
                    (got != case["expect"])
                        .then(|| format!("expected {}, got {got}", case["expect"]))
                }
            };
        }
        other => return Some(format!("an `assign` case's call {other:?}")),
    };
    let current = options["current"].as_bool().unwrap_or(true);
    match assign(
        def, &index, &ty, &meta, &position, &name_at, &held_type, &given, current, true, call,
    ) {
        Err(NotAssigned::Problems(e)) => errors(e),
        Err(NotAssigned::Memory(m)) => Some(format!("{m:?}")),
        Err(NotAssigned::Refused(r)) => {
            let name = match &*r {
                WriteRefusal::Unknown(u) => Some(&u.name),
                WriteRefusal::Operation(o) => o.name.as_ref(),
            };
            let code = r.diagnostic(&rtemis_r8::problem::RSyntax).code;
            let got = serde_json::json!({"refusal": code, "name": name});
            (got != case["expect"]).then(|| format!("expected {}, got {got}", case["expect"]))
        }
        Ok(a) => {
            let mut got = serde_json::json!({
                "columns": sources(&a.columns),
                "stored_types": a.stored_types.iter().map(|t| t.as_ref().map(neutral)).collect::<Vec<_>>(),
                "keeps_identity": a.keeps_identity,
                "types": (0..a.meta.len()).map(|k| a.meta.stored_type(k).map(neutral)).collect::<Vec<_>>(),
                "units": (0..a.meta.len()).map(|k| a.meta.facts(k).and_then(|f| f.unit.clone())).collect::<Vec<_>>(),
                "part": part_json(&a.part),
            });
            if !a.dropped.is_empty() {
                let of = |facts: &[(Fact, String)]| -> Value {
                    facts
                        .iter()
                        .map(|(f, t)| (f.name().to_string(), Value::from(t.as_str())))
                        .collect::<serde_json::Map<_, _>>()
                        .into()
                };
                got["dropped"] = a
                    .dropped
                    .columns
                    .iter()
                    .map(|c| serde_json::json!({"column": c.column, "facts": of(&c.facts)}))
                    .collect();
            }
            (got != case["expect"]).then(|| format!("expected {}, got {got}", case["expect"]))
        }
    }
}

/// Runs one `rename` case: the rename of the columns that `options.from`
/// names to the names `options.to`, in the table value `input` of the table
/// `type`. A rename that holds compares the result's names, in order, the
/// types of the columns that its type does not declare, its facts, and its own
/// rules with the expected document, whose cells are those of `input`; a
/// refusal compares its record in R's syntax exactly.
fn run_rename(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::access::{ColumnFacts, Json};
    use rtemis_r8::diagnostic::tables::{IndexRefusal, Part as IndexPart};
    use rtemis_r8::diagnostic::{Object, Received};
    use rtemis_r8::ir::{FieldType, RuleDef, TypeDef};
    use rtemis_r8::metadata::{TableMetadata, is_default};
    use rtemis_r8::problem::{RSyntax, Syntax};
    use rtemis_r8::rules::TypeLookup;
    use rtemis_r8::table::part::Part;
    use rtemis_r8::table::rename::{RenameRefusal, rename};
    use rtemis_r8::validate::{Options, RuleCache, check_table_access};
    let Some(docs) = ir else {
        return Some("a `rename` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let Some(TypeDef::Table(def)) = docs.find(&ty) else {
        return Some(format!("`{ty}` is not a table of the suite's `ir`"));
    };
    let input = &case["input"];
    let doc = need!(input.as_object(), "`input`");
    let names: Vec<&str> = doc
        .keys()
        .map(String::as_str)
        .filter(|k| !k.starts_with('$'))
        .collect();
    let declared = |n: &str| def.columns.iter().any(|c| c.name.as_str() == n);
    let facts_of = |v: &Value| -> ColumnFacts {
        let text = |k: &str| v[k].as_str().map(str::to_string);
        let mut f = ColumnFacts::default();
        f.unit = text("unit");
        f.description = text("description");
        f.of = text("of");
        f.source_name = text("source_name");
        f
    };
    let mut b = TableMetadata::builder(names.len());
    for n in &names {
        let held: Option<FieldType> = serde_json::from_value(input["$columns"][n].clone()).ok();
        b.push(
            held.filter(|t| !is_default(t) && !declared(n)),
            facts_of(&input["$facts"][n]),
        );
    }
    let own: Vec<RuleDef> = match input.get("$rules") {
        Some(r) => need!(serde_json::from_value(r.clone()), "`input.$rules`"),
        None => Vec::new(),
    };
    let meta = b.finish().with_rules(own);
    let strings = |k: &str| -> Vec<Option<&str>> {
        case["options"][k]
            .as_array()
            .into_iter()
            .flatten()
            .map(Value::as_str)
            .collect()
    };
    let (from, to) = (strings("from"), strings("to"));
    let s: &dyn Syntax = &RSyntax;
    let record = |d: rtemis_r8::diagnostic::Diagnostic| {
        serde_json::json!({"refused": {
            "code": d.code,
            "headline": d.headline,
            "expected": d.expected,
            "received": d.received.as_ref().map(|r| r.words(s)),
            "suggestions": d.suggestions.iter().map(|x| x.text(s)).collect::<Vec<_>>(),
        }})
    };
    let compare = |got: Value| {
        (got != case["expect"]).then(|| format!("expected {}, got {got}", case["expect"]))
    };
    let at = match rtemis_r8::index::by_name(&from, &names) {
        Ok(at) => at,
        Err(fault) => {
            let r = RenameRefusal::From(Box::new(IndexRefusal {
                argument: "from".to_string(),
                part: IndexPart::Column,
                count: names.len() as u64,
                fault,
                index: Received::elements(Object::Text, from.len() as u64),
                names: names.iter().map(|n| n.to_string()).collect(),
                one: false,
            }));
            return compare(record(need!(r.record(s), "the refusal's record")));
        }
    };
    // The table of the columns checked, each under its name in the result.
    let check = |part: &Part, named: &[&str]| {
        let mut draft = serde_json::Map::new();
        draft.insert("$length".into(), input["$length"].clone());
        for (&k, n) in part.columns.iter().zip(named) {
            draft.insert(n.to_string(), input[names[k]].clone());
        }
        let draft = Value::Object(draft);
        check_table_access(
            Json::new(&draft),
            &part.declared,
            def.open,
            &part.rules,
            docs,
            &mut RuleCache::new(),
            Options::default(),
        )
        .errors
    };
    let renamed = rename(
        def,
        &ty,
        &meta,
        &|t| names.iter().position(|n| *n == t),
        &|k| std::borrow::Cow::Borrowed(names[k]),
        &at,
        &to,
        check,
    );
    let r = match renamed {
        Ok(r) => r,
        Err(RenameRefusal::Values(e)) => {
            let got = sorted_errors(e.into_iter().map(|e| (e.path, e.code.to_string(), None)));
            return Some(format!("refused by the values: {got:?}"));
        }
        Err(r) => return compare(record(need!(r.record(s), "the refusal's record"))),
    };
    let order: Vec<usize> = r
        .columns
        .clone()
        .unwrap_or_else(|| (0..names.len()).collect());
    let new_name = |k: usize| {
        at.iter()
            .position(|&j| j as usize == k)
            .and_then(|i| to[i])
            .unwrap_or(names[k])
    };
    let result: Vec<&str> = order.iter().map(|&k| new_name(k)).collect();
    let mut columns = serde_json::Map::new();
    let mut facts = serde_json::Map::new();
    for (i, &k) in order.iter().enumerate() {
        if !declared(result[i]) {
            columns.insert(result[i].to_string(), input["$columns"][names[k]].clone());
        }
        if let Some(m) = r
            .meta
            .facts(i)
            .and_then(|f| rtemis_r8::canonical::facts_object(f, r.meta.is_unique(i)))
        {
            facts.insert(result[i].to_string(), Value::Object(m));
        }
    }
    let rules: Result<Vec<Value>, _> = r
        .meta
        .rules()
        .iter()
        .map(serde_json::to_value)
        .collect::<Result<_, _>>();
    let rules: Vec<Value> = need!(rules, "the rules' JSON");
    let got = serde_json::json!({
        "names": result,
        "$columns": columns,
        "$facts": facts,
        "$rules": rules,
    });
    let want = &case["expect"]["value"]["document"];
    let member = |k: &str, empty: Value| want.get(k).cloned().unwrap_or(empty);
    let want = serde_json::json!({
        "names": need!(want.as_object(), "`expect.value.document`").keys().filter(|k| !k.starts_with('$')).collect::<Vec<_>>(),
        "$columns": member("$columns", serde_json::json!({})),
        "$facts": member("$facts", serde_json::json!({})),
        "$rules": member("$rules", serde_json::json!([])),
    });
    if got != want {
        return Some(format!("expected {want}, got {got}"));
    }
    None
}

/// Runs one `bind` case: the table values `input`, each its `type` and its
/// `document`, bound by rows. The core checks the values
/// (`rtemis_r8::table::bind::bind_refusal()`) through each value's storage,
/// levels, and zone as its document holds them, in a host's form where the
/// case lists `requires` ([`host::Host`]); a refusal compares its record in
/// R's syntax exactly, and R's greatest integer is the most rows. A bind that
/// holds compares the result: the first value's type and members, the rows of
/// each value in order, and the combined levels of an unordered open factor,
/// to which each value's codes are mapped (`combined_levels()`,
/// `map_codes()`), with its hash.
fn run_bind(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::access::Json;
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::rules::TypeLookup;
    let Some(docs) = ir else {
        return Some("a `bind` case needs the suite's `ir`".into());
    };
    let inputs = need!(case["input"].as_array(), "`input`");
    let mut types = Vec::with_capacity(inputs.len());
    for t in inputs {
        let q = need!(type_name(&t["type"]), "`type`");
        let Some(TypeDef::Table(def)) = docs.find(&q) else {
            return Some(format!("`{q}` is not a table of the suite's `ir`"));
        };
        types.push((q, &**def));
    }
    let documents: Vec<&Value> = inputs.iter().map(|t| &t["document"]).collect();
    if case.get("requires").is_some() {
        let hosts: Vec<host::Host> = match documents.iter().map(|d| host::Host::read(d)).collect() {
            Ok(h) => h,
            Err(e) => return Some(format!("an input does not read: {e}")),
        };
        let values: Vec<host::HostJson<'_>> = hosts.iter().map(host::Host::root).collect();
        return bind_values(case, docs, &types, &values, None);
    }
    for (d, (q, _)) in documents.iter().zip(&types) {
        let problems = validate(d, q, docs);
        if !problems.is_empty() {
            return Some(format!("the input is invalid: {problems:?}"));
        }
    }
    let values: Vec<Json<'_>> = documents.iter().map(|d| Json::new(d)).collect();
    bind_values(case, docs, &types, &values, Some(&documents))
}

/// The outcome of the `bind` case `case` over `values`, each read through
/// `Access` by its type of `types`; `documents` holds the values' documents
/// where they hold no host's form, from which the result's document is built.
fn bind_values<'a, A: rtemis_r8::access::Access<'a>>(
    case: &Value,
    docs: &DocumentSet,
    types: &[(QualifiedName, &rtemis_r8::ir::TableDef)],
    values: &[A],
    documents: Option<&[&Value]>,
) -> Option<String> {
    use std::borrow::Cow;

    use rtemis_r8::access::{HostZone, MISSING_CODE, infer_column_type};
    use rtemis_r8::diagnostic::{Diagnostic, Object, Received};
    use rtemis_r8::ir::FieldType;
    use rtemis_r8::metadata::{ColumnKind, TableMetadata};
    use rtemis_r8::problem::{RSyntax, Syntax};
    use rtemis_r8::table::bind::{bind_refusal, combined_levels, map_codes};
    let mut read = Vec::with_capacity(values.len());
    for (v, (_, def)) in values.iter().zip(types) {
        let table = need!(
            v.table(&def.columns, def.open)
                .map_err(|e| format!("{e:?}")),
            "an input's table"
        );
        let meta = need!(
            v.table_metadata(&def.columns, &table)
                .map_err(|e| format!("{e:?}")),
            "an input's metadata"
        );
        read.push((table, meta));
    }
    let names_of =
        |k: usize| -> Vec<&str> { read[k].0.columns.iter().map(|(n, _)| n.as_ref()).collect() };
    let names = names_of(0);
    let cells = |k: usize, i: usize| read[k].0.columns[i].1;
    let kind = |k: usize, i: usize| values[k].column_kind(names[i], cells(k, i)).ok();
    // The type of column `i` of value `k` that its type declares or its
    // metadata stores, within `optional()` or not.
    let typed = |k: usize, i: usize| -> Option<&FieldType> {
        let declared = types[k]
            .1
            .columns
            .iter()
            .find(|c| c.name.as_str() == names[i]);
        let ty = declared
            .map(|c| &c.ty)
            .or_else(|| read[k].1.stored_type(i))?;
        Some(ty.present())
    };
    // A factor's levels: the type's where it states them, as the labels of a
    // document do not, else those of the host's form.
    let levels = |k: usize, i: usize| -> Vec<Option<String>> {
        let Some(ColumnKind::Factor { ordered }) = kind(k, i) else {
            return Vec::new();
        };
        if let Some(FieldType::Factor { levels, .. }) = typed(k, i).map(FieldType::present) {
            return levels.iter().map(|l| Some(l.to_string())).collect();
        }
        match cells(k, i).factor(None, ordered) {
            Ok(f) => f.levels.iter().map(|l| Some(l.to_string())).collect(),
            Err(_) => Vec::new(),
        }
    };
    // A date-time's zone: the host form's, else its type's.
    let zone = |k: usize, i: usize| -> Option<HostZone<'a>> {
        cells(k, i).datetime_zone().or_else(|| match typed(k, i) {
            Some(FieldType::Posixct { zone, .. }) => Some(match zone {
                Some(z) => HostZone::Named(Cow::Owned(z.to_string())),
                None => HostZone::Unset,
            }),
            _ => None,
        })
    };
    let metas: Vec<(&QualifiedName, &TableMetadata)> = types
        .iter()
        .zip(&read)
        .map(|((q, _), (_, m))| (q, &**m))
        .collect();
    let s: &dyn Syntax = &RSyntax;
    let bound = bind_refusal(
        types[0].1,
        &metas,
        &names,
        |k, i| match i {
            None => names_of(k) == names,
            Some(i) => kind(k, i) == kind(0, i),
        },
        |k, i| levels(k, i) == levels(0, i),
        levels,
        zone,
        |k, i| infer_column_type(values[k], names[i], cells(k, i)),
        |k| Received {
            class: Some(types[k].0.to_string()),
            rows: Some(read[k].0.rows),
            columns: Some(read[k].0.columns.len() as u64),
            ..Received::of(Object::Value)
        },
        |k| read[k].0.rows,
        i32::MAX as u64,
    );
    let compare = |got: Value| {
        (got != case["expect"]).then(|| format!("expected {}, got {got}", case["expect"]))
    };
    let combine = match bound {
        Ok(c) => c,
        Err(r) => {
            let d = Diagnostic::refusal(&*r, s);
            return compare(serde_json::json!({"refused": {
                "code": d.code,
                "headline": d.headline,
                "expected": d.expected,
                "received": d.received.as_ref().map(|r| r.words(s)),
                "suggestions": d.suggestions.iter().map(|x| x.text(s)).collect::<Vec<_>>(),
            }}));
        }
    };
    let Some(documents) = documents else {
        return Some("the runner builds no result of values in a host's form".into());
    };
    // The result: the first value's members, each column's cells in the
    // order of the values, and an open factor's levels and codes.
    let mut out = need!(documents[0].as_object(), "the first document").clone();
    let rows: u64 = read.iter().map(|(t, _)| t.rows).sum();
    out.insert("$length".into(), rows.into());
    for (i, name) in names.iter().enumerate() {
        let parts: Vec<&Value> = documents.iter().map(|d| &d[*name]).collect();
        let column = if parts[0].get("codes").is_some() {
            let levels_of = |v: &Value| -> Vec<Option<String>> {
                v["levels"]
                    .as_array()
                    .into_iter()
                    .flatten()
                    .map(|l| l.as_str().map(str::to_string))
                    .collect()
            };
            let (levels, maps) = if combine.contains(&i) {
                let c = combined_levels(
                    &parts.iter().map(|p| levels_of(p)).collect::<Vec<_>>(),
                    MISSING_CODE,
                );
                (c.levels.into_iter().map(Some).collect(), c.maps)
            } else {
                (levels_of(parts[0]), vec![None; parts.len()])
            };
            let mut codes = Vec::new();
            for (p, map) in parts.iter().zip(maps) {
                let from: Vec<i32> = p["codes"]
                    .as_array()
                    .into_iter()
                    .flatten()
                    .map(|c| c.as_i64().map_or(MISSING_CODE, |c| c as i32))
                    .collect();
                let mut to = from.clone();
                if let Some(map) = map {
                    map_codes(&from, &mut to, &map, MISSING_CODE);
                }
                codes.extend(to);
            }
            let codes: Vec<Value> = codes
                .into_iter()
                .map(|c| {
                    if c == MISSING_CODE {
                        Value::Null
                    } else {
                        c.into()
                    }
                })
                .collect();
            serde_json::json!({"levels": levels, "codes": codes})
        } else {
            Value::Array(
                parts
                    .iter()
                    .flat_map(|p| p.as_array().into_iter().flatten().cloned())
                    .collect(),
            )
        };
        out.insert((*name).to_string(), column);
    }
    let document = Value::Object(out);
    let hash = need!(
        content_hash(&document, &types[0].0, docs).map_err(|e| format!("{e:?}")),
        "the result's hash"
    );
    compare(serde_json::json!({"value": {
        "type": types[0].0.to_string(),
        "document": document,
        "hash": hash,
    }}))
}

/// Runs one `check` case.
fn run_check(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::rules::TypeLookup;
    let Some(docs) = ir else {
        return Some("a `check` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let Some(TypeDef::Table(def)) = docs.find(&ty) else {
        return Some(format!("`{ty}` is not a table of the suite's `ir`"));
    };
    check_of(
        rtemis_r8::access::Json::new(&case["input"]),
        def,
        docs,
        case,
    )
}

/// The outcome of a `check` case over its table in any host's form.
fn check_of<'a, A: rtemis_r8::access::Access<'a>>(
    table: A,
    def: &rtemis_r8::ir::TableDef,
    docs: &DocumentSet,
    case: &Value,
) -> Option<String> {
    use rtemis_r8::ir::RuleDef;
    use rtemis_r8::report::{Kind, Of, check_rules, check_table};
    let done = match case.get("options").and_then(|o| o.get("rules")) {
        Some(rules) => {
            let rules: Vec<RuleDef> =
                need!(serde_json::from_value(rules.clone()), "`options.rules`");
            check_rules(table, Some(&[]), &rules, docs, 10)
        }
        None => check_table(
            table,
            Some(&[]),
            &|_| None,
            &def.columns,
            def.open,
            &def.rules,
            docs,
            10,
        ),
    };
    let (rows, lines) = match done {
        Ok(found) => found,
        Err(f) => return Some(f.into_message()),
    };
    let lines: Vec<Value> = lines
        .into_iter()
        .map(|l| {
            let mut out = serde_json::json!({
                "checked": l.checked, "failed": l.failed, "missing": l.missing, "errors": l.errors,
            });
            match &l.of {
                Of::Column(c) => out["column"] = c.as_str().into(),
                Of::Rule(i) => out["rule"] = (*i).into(),
            }
            let problems: Vec<Value> = l
                .problems
                .iter()
                .map(|p| {
                    let code = match &p.kind {
                        Kind::Value(e) => e.code,
                        Kind::Violation(_) => "rule_violation",
                        Kind::Error(..) => "rule_error",
                        Kind::Unread(e) => e[0].code,
                    };
                    match p.row {
                        Some(r) => serde_json::json!({ "row": r, "code": code }),
                        None => serde_json::json!({ "code": code }),
                    }
                })
                .collect();
            if !problems.is_empty() {
                out["problems"] = problems.into();
            }
            out
        })
        .collect();
    let got = serde_json::json!({ "rows": rows, "lines": lines });
    (got != case["expect"]).then(|| format!("{got}, expected {}", case["expect"]))
}

/// Runs one `filter` case.
fn run_filter(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::rules::TypeLookup;
    let Some(docs) = ir else {
        return Some("a `filter` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let Some(TypeDef::Table(def)) = docs.find(&ty) else {
        return Some(format!("`{ty}` is not a table of the suite's `ir`"));
    };
    let problems = validate(&case["input"], &ty, docs);
    if !problems.is_empty() {
        return Some(format!("the input is invalid: {problems:?}"));
    }
    filter_of(
        rtemis_r8::access::Json::new(&case["input"]),
        def,
        docs,
        case,
    )
}

/// The outcome of a `filter` case over its table in any host's form.
fn filter_of<'a, A: rtemis_r8::access::Access<'a>>(
    table: A,
    def: &rtemis_r8::ir::TableDef,
    docs: &DocumentSet,
    case: &Value,
) -> Option<String> {
    use rtemis_r8::ir::Logic;
    use rtemis_r8::rules::{NotChosen, choose_rows, choose_true_rows};
    let rule = need!(
        Logic::from_value(&case["options"]["rule"]).map_err(|e| format!("{e:?}")),
        "`options.rule`"
    );
    let nan = rtemis_r8::rules::NanMeaning::Core;
    let got = match choose_true_rows(table, def, &rule, nan, docs, true) {
        Ok((chosen, _)) => {
            let mut got = serde_json::json!({ "rows": chosen.rows });
            let undecided = match choose_rows(table, def, &rule, nan, docs, true) {
                Ok(_) => None,
                Err(NotChosen::Undecided(e)) => Some(e.missing),
                Err(e) => return Some(format!("{e:?}, where a viewer shows {got}")),
            };
            if undecided != chosen.missing {
                return Some(format!("{undecided:?}, expected {:?}", chosen.missing));
            }
            if let Some(m) = undecided {
                got["undecided"] = serde_json::json!({ "row": m.first, "count": m.count });
            }
            got
        }
        Err(NotChosen::Row(e)) => {
            serde_json::json!({ "row_error": { "row": e.row, "count": e.count } })
        }
        Err(NotChosen::Rule(errors)) => {
            let got = sorted_errors(
                errors
                    .into_iter()
                    .map(|e| (e.path.replacen("/invariant", "", 1), e.code.into(), None)),
            );
            if case["expect"].get("errors").is_none() {
                return Some(format!("errors {got:?}, expected {}", case["expect"]));
            }
            let want = expected_errors(&case["expect"]);
            return (got != want).then(|| format!("errors {got:?}, expected {want:?}"));
        }
        Err(NotChosen::Table(m)) => return Some(m.text(&rtemis_r8::problem::Neutral)),
        Err(e @ (NotChosen::Memory(_) | NotChosen::Undecided(_))) => {
            return Some(format!("{e:?}"));
        }
    };
    let want = without("assertion_errors", &case["expect"]);
    (got != want).then(|| format!("{got}, expected {want}"))
}

/// `expect` without the member `name`, which the runner over the table of the core
/// compares.
fn without(name: &str, expect: &Value) -> Value {
    let mut expect = expect.clone();
    if let Some(members) = expect.as_object_mut() {
        members.shift_remove(name);
    }
    expect
}

/// What differs from the case's `expect.nan`, the headlines of the messages
/// `calculation_nan`, none where it is absent, in `found`.
fn nan_differs(notes: &rtemis_r8::table::owned::Notes, expect: &Value) -> Option<String> {
    let s = &rtemis_r8::problem::Neutral;
    let results = notes.nan_results.iter().map(|n| n.record(s).headline);
    let compared = notes.comparisons_nan.iter().map(|n| n.record(s).headline);
    let got: Vec<String> = results.chain(compared).collect();
    let want = expect["nan"].as_array().into_iter().flatten();
    (!want.eq(&got)).then(|| format!("the messages on NaN {got:?}, expected {}", expect["nan"]))
}

/// Runs one `join` case: the join of `input.x`, of the table `type`, and
/// `input.y`, of the table `options.type_y`, by the call's arguments in
/// `options`; the runner gathers each column's cells from the two documents,
/// a missing cell where a row has no row of a side, and a key's cell from `y`
/// at a row that only `y` has; and the type of each column of the result, as
/// R8 writes it, whether the result keeps the type of `x`, and the codes of
/// the messages that the join raises, in order.
fn run_join(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::rules::TypeLookup;
    let Some(docs) = ir else {
        return Some("a `join` case needs the suite's `ir`".into());
    };
    let options = &case["options"];
    let table = |name: &str| -> Result<_, String> {
        let ty = QualifiedName::parse(name).map_err(|e| e.to_string())?;
        match docs.find(&ty) {
            Some(TypeDef::Table(def)) => Ok((ty, def)),
            _ => Err(format!("`{ty}` is not a table of the suite's `ir`")),
        }
    };
    let ((tx, x), (ty, y)) = match (
        table(need!(case["type"].as_str(), "`type`")),
        table(need!(options["type_y"].as_str(), "`options.type_y`")),
    ) {
        (Ok(a), Ok(b)) => (a, b),
        (Err(m), _) | (_, Err(m)) => return Some(m),
    };
    let (xv, yv) = (&case["input"]["x"], &case["input"]["y"]);
    for (v, t) in [(xv, &tx), (yv, &ty)] {
        let problems = validate(v, t, docs);
        if !problems.is_empty() {
            return Some(format!("the input is invalid: {problems:?}"));
        }
    }
    let read = rtemis_r8::access::Json::new;
    join_of(read(xv), read(yv), (&tx, x), (&ty, y), docs, case, |_| None)
}

/// The outcome of a `join` case over its tables in any host's form, each with
/// its type, and, where it is what the case expects, a refusal included, what
/// `made` finds in the table that a host gives for the call.
fn join_of<'a, A: rtemis_r8::access::Access<'a>>(
    xa: A,
    ya: A,
    (tx, x): (&QualifiedName, &rtemis_r8::ir::TableDef),
    (ty, y): (&QualifiedName, &rtemis_r8::ir::TableDef),
    docs: &DocumentSet,
    case: &Value,
    made: impl Fn(&rtemis_r8::table::join::Join<'_>) -> Option<String>,
) -> Option<String> {
    use rtemis_r8::diagnostic::Refusal;
    use rtemis_r8::metadata::ColumnKind;
    use rtemis_r8::plan::{headline, mermaid};
    use rtemis_r8::table::NONE;
    use rtemis_r8::table::join::{
        AsOf, Bounds, DurationUnit, How, Join, JoinChanges, MaxDistance, MustMatch, Ordered,
        Overlap, PlanCall, Relationship, SearchDirection, Source, dry_run, explain, join,
    };
    let options = &case["options"];
    let (xv, yv) = (&case["input"]["x"], &case["input"]["y"]);
    let names = |key: &str| -> Option<Vec<&str>> {
        options[key]
            .as_array()
            .map(|a| a.iter().filter_map(Value::as_str).collect())
    };
    let by = names("by");
    let by_y = names("by_y");
    let word = |key: &str, default: &'static str| options[key].as_str().unwrap_or(default);
    // The ordered match: an as-of join where `options` gives `asof`, an overlap
    // join where it gives a point, endpoints, or `bounds`.
    let max_distance = match &options["max_distance"] {
        Value::Null => None,
        Value::Number(n) => n.as_f64().map(MaxDistance::Number),
        Value::Object(d) => match (
            d.get("value").and_then(Value::as_f64),
            d.get("unit")
                .and_then(Value::as_str)
                .and_then(DurationUnit::parse),
        ) {
            (Some(value), Some(unit)) => Some(MaxDistance::Duration { value, unit }),
            _ => return Some(format!("`max_distance` {d:?} is no duration")),
        },
        other => return Some(format!("`max_distance` {other} is no number or duration")),
    };
    // A word that names no value fails the case.
    let unknown = |key: &str| Some(format!("`{key}` {} names no value", options[key]));
    let Some(search_direction) = SearchDirection::parse(word("search_direction", "backward"))
    else {
        return unknown("search_direction");
    };
    let Some(how) = How::parse(word("how", "left")) else {
        return unknown("how");
    };
    let Some(relationship) = Relationship::parse(word("relationship", "many_to_one")) else {
        return unknown("relationship");
    };
    let Some(must_match) = MustMatch::parse(word("must_match", "none")) else {
        return unknown("must_match");
    };
    let bounds = match options["bounds"].as_str().map(Bounds::parse) {
        Some(None) => return unknown("bounds"),
        b => b.flatten(),
    };
    let (endpoints, endpoints_y) = (names("endpoints"), names("endpoints_y"));
    let ordered = if let Some(asof) = options["asof"].as_str() {
        Some(Ordered::AsOf(AsOf {
            asof,
            asof_y: options["asof_y"].as_str(),
            search_direction,
            allow_exact_matches: options["allow_exact_matches"].as_bool().unwrap_or(true),
            max_distance: max_distance.as_ref(),
        }))
    } else if ["point", "point_y", "endpoints", "endpoints_y", "bounds"]
        .iter()
        .any(|k| options.get(k).is_some())
    {
        Some(Ordered::Overlap(Overlap {
            point: options["point"].as_str(),
            point_y: options["point_y"].as_str(),
            endpoints: endpoints.as_deref(),
            endpoints_y: endpoints_y.as_deref(),
            bounds,
        }))
    } else {
        None
    };
    let mut call = Join::default()
        .how(how)
        .relationship(relationship)
        .must_match(must_match)
        .memory_limit(memory_limit(options));
    call.by = by.as_deref();
    call.by_y = by_y.as_deref();
    call.suffix_y = options["suffix_y"].as_str();
    call.ordered = ordered;
    // The dry run refuses as the join refuses, and gives its rows.
    let dried = dry_run(
        xa,
        x,
        case["type"].as_str().unwrap_or_default(),
        ya,
        y,
        &call,
        &rtemis_r8::problem::Neutral,
    );
    // The plan refuses as the join refuses.
    let info = PlanCall {
        x: tx,
        y: ty,
        host: "r",
        lookup: docs,
    };
    let explained = explain(xa, x, ya, y, &call, &info);
    let want = &case["expect"];
    match (&explained, want["refused"].as_str()) {
        (Err(r), Some(code)) if r.code() != code => {
            return Some(format!("the plan refuses with `{}`", r.code()));
        }
        (Ok(_), Some(_)) => return Some("the plan does not refuse".into()),
        (Err(r), None) => return Some(format!("the plan refuses with `{}`", r.code())),
        _ => {}
    }
    match (
        &dried,
        want["refused"].as_str(),
        want["columns"].as_object(),
    ) {
        (Err(r), Some(code), _) if r.code() != code => {
            return Some(format!("the dry run refuses with `{}`", r.code()));
        }
        (Ok(_), Some(_), _) => return Some("the dry run does not refuse".into()),
        (Err(r), None, _) => return Some(format!("the dry run refuses with `{}`", r.code())),
        (Ok(d), None, Some(cols)) => {
            let rows = cols
                .values()
                .next()
                .and_then(Value::as_array)
                .map_or(0, Vec::len);
            if d.rows_after != rows as u64 {
                return Some(format!(
                    "the dry run gives {} rows, expected {rows}",
                    d.rows_after
                ));
            }
        }
        _ => {}
    }
    // The description of the result, as the corpus writes it, with the
    // ordered match of an as-of or an overlap join.
    let described = |d: &JoinChanges| {
        let columns: Vec<Value> = d
            .columns
            .iter()
            .map(|c| {
                serde_json::json!({
                    "table": c.table.name(),
                    "column": c.column,
                    "to": c.to,
                    "change": c.change.name(),
                    "type": c.ty,
                    "type_to": c.ty_to,
                })
            })
            .collect();
        let mut out = serde_json::json!({
            "rows_after": d.rows_after,
            "columns": columns,
            "by_default": d.by_default,
            "x_unmatched": d.x_unmatched,
            "x_several": d.x_several,
            "y_unmatched": d.y_unmatched,
            "y_several": d.y_several,
            "relationship_found": d.relationship_found.name(),
            "keeps_type": d.keeps_type,
            "result_type": d.result_type,
        });
        if let Some(o) = &d.ordered {
            out["ordered"] = serde_json::json!({
                "x": o.x,
                "y": o.y,
                "condition": o.condition,
                "max_distance": o.max_distance,
                "x_missing": o.x_missing,
                "y_missing": o.y_missing,
            });
        }
        out
    };
    let got = match join(xa, x, ya, y, &call) {
        Err(r) => serde_json::json!({ "refused": r.code() }),
        Ok(j) => {
            let x_row = |i: usize| j.x_rows.as_ref().map_or(i as u32, |r| r[i]);
            let y_row = |i: usize| j.y_rows.as_ref().map_or(NONE, |r| r[i]);
            // The cell of the column at `at` of a side's document at `row`.
            let cell = |doc: &Value, def: &rtemis_r8::ir::TableDef, at: usize, row: u32| {
                if row == NONE {
                    return Value::Null;
                }
                doc[held_column(doc, def, at).0][row as usize].clone()
            };
            let mut columns = serde_json::Map::new();
            for c in &j.columns {
                let cells: Vec<Value> = (0..j.rows)
                    .map(|i| match c.source {
                        Source::X(a) => cell(xv, x, a, x_row(i)),
                        Source::Y(b) => cell(yv, y, b, y_row(i)),
                        Source::Key { x: a, y: b } => match x_row(i) {
                            NONE => cell(yv, y, b, y_row(i)),
                            r => cell(xv, x, a, r),
                        },
                    })
                    .collect();
                columns.insert(c.name.clone(), Value::Array(cells));
            }
            // The columns in the order of the result.
            if let Some(want) = case["expect"]["columns"].as_object() {
                let order: Vec<&String> = want.keys().collect();
                let names: Vec<&String> = columns.keys().collect();
                if order != names {
                    return Some(format!(
                        "columns {names:?}, expected in the order {order:?}"
                    ));
                }
            }
            let mut got = serde_json::json!({ "columns": columns });
            // The type of each column of the result: the declared type of a
            // column of `x` in a value of the type of `x`, the type that the
            // result stores otherwise, or the default of its kind; whether the
            // result keeps the type of `x`; and the codes of its messages.
            {
                let types: serde_json::Map<String, Value> =
                    j.columns
                        .iter()
                        .enumerate()
                        .map(|(i, c)| {
                            let ty = match c.source {
                                Source::X(a) | Source::Key { x: a, .. } => held_column(xv, x, a).1,
                                Source::Y(b) => held_column(yv, y, b).1,
                            };
                            let declared = j.table.keeps_type && !matches!(c.source, Source::Y(_));
                            let ty = if declared {
                                Some(ty)
                            } else {
                                j.table.meta.stored_type(i).cloned().or_else(|| {
                                    ColumnKind::of(&ty).and_then(ColumnKind::default_type)
                                })
                            };
                            (c.name.clone(), serde_json::json!(ty.as_ref().map(neutral)))
                        })
                        .collect();
                got["types"] = Value::Object(types);
            }
            got["keeps_type"] = Value::Bool(j.table.keeps_type);
            if want.get("unique").is_some() {
                let names = j.columns.iter().map(|c| c.name.as_str());
                got["unique"] = marked_unique(&j.table.meta, names);
            }
            got["messages"] = serde_json::json!(j.messages(call.how).codes());
            if want.get("dry_run").is_some()
                && let Ok(d) = &dried
            {
                got["dry_run"] = described(d);
            }
            if want.get("plan").is_some()
                && let Ok(p) = &explained
            {
                got["plan"] = serde_json::json!({
                    "plan": need!(serde_json::to_value(p), "the plan's JSON"),
                    "headline": headline(p, "R"),
                    "mermaid": mermaid(p, "R"),
                });
            }
            got
        }
    };
    match got == case["expect"] {
        true => made(&call),
        false => Some(format!("{got}, expected {}", case["expect"])),
    }
}

/// The name and the type of the column at `at` of the table `doc` of the type
/// `def`: a declared one, or one that `$columns` of the document gives, in its
/// order.
fn held_column<'d>(
    doc: &'d Value,
    def: &'d rtemis_r8::ir::TableDef,
    at: usize,
) -> (&'d str, rtemis_r8::ir::FieldType) {
    if let Some(c) = def.columns.get(at) {
        return (c.name.as_str(), c.ty.clone());
    }
    let mut own = doc["$columns"].as_object().unwrap().iter();
    let (name, ty) = own.nth(at - def.columns.len()).unwrap();
    (name, serde_json::from_value(ty.clone()).unwrap())
}

/// Runs one `unpivot` case: the long form of `input`, by the stacked columns
/// of `options.columns`, or of the groups of `options.groups`, in the order of
/// rows `options.row_order`, each written as the document writes its cells,
/// and, where `expect` holds them, the
/// levels of each factor column, the type that each column stores, the
/// stacked columns whose types the value columns widen, the rules kept and
/// left, the description of the result that the dry run gives, and the plan.
/// The dry run and the plan of every case refuse as the unpivot refuses, and
/// the dry run gives the rows of the result.
fn run_unpivot(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::rules::TypeLookup;
    let Some(docs) = ir else {
        return Some("an `unpivot` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let Some(TypeDef::Table(def)) = docs.find(&ty) else {
        return Some(format!("`{ty}` is not a table of the suite's `ir`"));
    };
    let input = &case["input"];
    let problems = validate(input, &ty, docs);
    if !problems.is_empty() {
        return Some(format!("the input is invalid: {problems:?}"));
    }
    let x = rtemis_r8::access::Json::new(input);
    unpivot_of(x, &ty, def, docs, case, |_| None)
}

/// The outcome of an `unpivot` case over its table in any host's form, as
/// [`join_of()`] gives that of a join.
fn unpivot_of<'a, A: rtemis_r8::access::Access<'a>>(
    x: A,
    ty: &QualifiedName,
    def: &rtemis_r8::ir::TableDef,
    docs: &DocumentSet,
    case: &Value,
    made: impl Fn(&rtemis_r8::table::reshape::Unpivot<'_>) -> Option<String>,
) -> Option<String> {
    use rtemis_r8::diagnostic::Refusal;
    use rtemis_r8::plan::{headline, mermaid};
    use rtemis_r8::table::reshape::unpivot::{PlanCall, UnpivotChanges, dry_run, explain};
    use rtemis_r8::table::reshape::{Columns, Group, RowOrder, Source, Unpivot, unpivot};
    let input = &case["input"];
    let options = &case["options"];
    fn strings(v: &Value) -> Vec<&str> {
        v.as_array()
            .map(|a| a.iter().filter_map(Value::as_str).collect())
            .unwrap_or_default()
    }
    let one = strings(&options["columns"]);
    let group_columns: Vec<(&str, Vec<&str>)> = options["groups"]
        .as_array()
        .map(|a| {
            a.iter()
                .map(|g| {
                    (
                        g["name"].as_str().unwrap_or_default(),
                        strings(&g["columns"]),
                    )
                })
                .collect()
        })
        .unwrap_or_default();
    let groups: Vec<Group<'_>> = group_columns
        .iter()
        .map(|(name, columns)| Group { name, columns })
        .collect();
    let labels = options.get("labels").map(strings);
    let row_order = match options.get("row_order") {
        None => RowOrder::default(),
        Some(v) => match v.as_str().and_then(RowOrder::from_name) {
            Some(o) => o,
            None => return Some(format!("`options.row_order` is {v}, not an order")),
        },
    };
    let call = Unpivot {
        columns: if options.get("groups").is_some() {
            Columns::Groups(&groups)
        } else {
            Columns::One(&one)
        },
        names_to: options["names_to"].as_str().unwrap_or("name"),
        values_to: options["values_to"].as_str(),
        labels: labels.as_deref(),
        drop_missing: options["drop_missing"].as_bool().unwrap_or(false),
        row_order,
        memory_limit: memory_limit(options),
        threads: 1,
    };
    let want = &case["expect"];
    let dried = dry_run(x, def, &call, &rtemis_r8::problem::Neutral);
    let info = PlanCall {
        x: ty,
        host: "r",
        lookup: docs,
    };
    let explained = explain(x, def, &call, &info);
    let refused = want["refused"].as_str();
    for (what, code) in [
        ("dry run", dried.as_ref().err().map(|r| r.code())),
        ("plan", explained.as_ref().err().map(|r| r.code())),
    ] {
        if code.as_deref() != refused {
            return Some(match code {
                Some(c) => format!("the {what} refuses with `{c}`"),
                None => format!("the {what} does not refuse"),
            });
        }
    }
    if let (Ok(d), Some(cols)) = (&dried, want["columns"].as_object()) {
        let rows = cols
            .values()
            .next()
            .and_then(Value::as_array)
            .map_or(0, Vec::len);
        if d.rows_after != rows as u64 {
            return Some(format!(
                "the dry run gives {} rows, expected {rows}",
                d.rows_after
            ));
        }
    }
    // The description of the result, as the corpus writes it.
    let described = |d: &UnpivotChanges| {
        let columns: Vec<Value> = d
            .columns
            .iter()
            .map(|c| {
                serde_json::json!({
                    "column": c.column,
                    "to": c.to,
                    "change": c.change.name(),
                    "type": c.ty,
                    "type_to": c.ty_to,
                })
            })
            .collect();
        let rules: Vec<Value> = d
            .rules
            .iter()
            .map(|r| serde_json::json!({ "position": r.position, "id": r.id, "kept": r.kept }))
            .collect();
        serde_json::json!({
            "rows": d.rows,
            "rows_after": d.rows_after,
            "columns": columns,
            "levels": d.levels,
            "rules": rules,
        })
    };
    let got = match unpivot(x, def, &call) {
        Err(r) => serde_json::json!({ "refused": r.code() }),
        Ok(u) => {
            let layout = u.layout();
            let name = |at: usize| def.columns[at].name.as_str();
            let cell = |at: usize, i: usize| document_cell(&input[name(at)], i);
            let mut columns = serde_json::Map::new();
            let mut levels = serde_json::Map::new();
            for c in &u.columns {
                let cells: Vec<Value> = (0..u.rows)
                    .map(|r| {
                        let (i, j) = layout.place(r);
                        match &c.source {
                            Source::Repeated(at) => cell(*at, i),
                            Source::Names => Value::String(u.levels[j].clone()),
                            Source::Values(v) => cell(v.columns[j], i),
                        }
                    })
                    .collect();
                columns.insert(c.name.clone(), Value::Array(cells));
                let factor_levels: Option<Vec<String>> = match &c.source {
                    Source::Names => Some(u.levels.clone()),
                    Source::Values(v) => match &v.recode {
                        Some(r) => Some(r.levels.clone()),
                        None => {
                            let at = v.columns[0];
                            match def.columns[at].ty.factor_parts() {
                                Some((Some(l), _)) => {
                                    Some(l.iter().map(|x| x.to_string()).collect())
                                }
                                Some((None, _)) => input[name(at)]["levels"].as_array().map(|a| {
                                    a.iter()
                                        .filter_map(Value::as_str)
                                        .map(str::to_string)
                                        .collect()
                                }),
                                None => None,
                            }
                        }
                    },
                    Source::Repeated(_) => None,
                };
                if let Some(l) = factor_levels {
                    levels.insert(c.name.clone(), serde_json::json!(l));
                }
            }
            // The columns in the order of the result.
            if let Some(w) = want["columns"].as_object() {
                let order: Vec<&String> = w.keys().collect();
                let names: Vec<&String> = columns.keys().collect();
                if order != names {
                    return Some(format!(
                        "columns {names:?}, expected in the order {order:?}"
                    ));
                }
            }
            let mut got = serde_json::json!({ "columns": columns });
            if want.get("levels").is_some() {
                got["levels"] = Value::Object(levels);
            }
            if want.get("types").is_some() {
                let types: serde_json::Map<String, Value> = u
                    .columns
                    .iter()
                    .enumerate()
                    .map(|(i, c)| {
                        let t = u.meta.stored_type(i).map(neutral);
                        (c.name.clone(), serde_json::json!(t))
                    })
                    .collect();
                got["types"] = Value::Object(types);
            }
            if u.meta.has_unique() {
                return Some("a column of the result is marked".to_string());
            }
            if !u.unique.is_empty() {
                got["unique_not_kept"] = serde_json::json!(u.unique.columns);
            }
            if want.get("widened").is_some() {
                got["widened"] = u
                    .types
                    .changes
                    .iter()
                    .map(|c| serde_json::json!([c.column, c.value]))
                    .collect();
            }
            if want.get("rules").is_some() {
                let dropped: Vec<Value> = u
                    .rules
                    .rules
                    .iter()
                    .map(|r| serde_json::json!({ "position": r.position, "columns": r.columns }))
                    .collect();
                got["rules"] = serde_json::json!({
                    "kept": u.meta.rules().len(),
                    "dropped": dropped,
                });
            }
            if want.get("dry_run").is_some()
                && let Ok(d) = &dried
            {
                got["dry_run"] = described(d);
            }
            if want.get("plan").is_some()
                && let Ok(p) = &explained
            {
                got["plan"] = serde_json::json!({
                    "plan": need!(serde_json::to_value(p), "the plan's JSON"),
                    "headline": headline(p, "R"),
                    "mermaid": mermaid(p, "R"),
                });
            }
            got
        }
    };
    match &got == want {
        true => made(&call),
        false => Some(format!("{got}, expected {want}")),
    }
}

/// The cell at `i` of the column `col` of a document: the label of a cell of
/// an open factor, which the document writes as its levels and codes, and the
/// cell as the document writes it otherwise.
fn document_cell(col: &Value, i: usize) -> Value {
    match (col.get("levels"), col.get("codes")) {
        (Some(levels), Some(codes)) => codes[i]
            .as_u64()
            .and_then(|c| levels.get(c as usize - 1).cloned())
            .unwrap_or(Value::Null),
        _ => col[i].clone(),
    }
}

/// A cell of a computed column as the corpus writes it: `null` for a missing
/// cell, a double that is not finite as its text, and a date or a date-time
/// as its canonical text.
fn data_cell(d: &rtemis_r8::rules::calc::Data, i: usize) -> Value {
    use rtemis_r8::canonical::{civil_datetime_text, date_text, datetime_text};
    use rtemis_r8::rules::calc::Data;
    match d {
        Data::Logical(v) => serde_json::json!(v[i]),
        Data::Integer(v) => serde_json::json!(v[i]),
        Data::Double(v) => match v[i] {
            x if rtemis_r8::access::is_na_real(x) => Value::Null,
            x if x.is_nan() => serde_json::json!("NaN"),
            f64::INFINITY => serde_json::json!("Infinity"),
            f64::NEG_INFINITY => serde_json::json!("-Infinity"),
            x => serde_json::json!(x),
        },
        Data::Character(v) => serde_json::json!(v[i]),
        Data::Date(v) => serde_json::json!(v[i].map(date_text)),
        Data::DateTime(v) => serde_json::json!(v[i].map(datetime_text)),
        Data::Civil(v) => serde_json::json!(v[i].map(civil_datetime_text)),
    }
}

/// The setting `memory_limit` of a case: `memory_limit` of its options, a
/// number of bytes, or the built-in value, whose floor no case of the corpus
/// reaches.
fn memory_limit(options: &Value) -> rtemis_r8::memory::MemoryLimit {
    options["memory_limit"]
        .as_f64()
        .and_then(rtemis_r8::memory::MemoryLimit::of_number)
        .unwrap_or_default()
}

/// Runs one `pivot` case: the wide form of `input` by the names column
/// `options.names_from`, of the value columns `options.values_from` or the
/// entries `options.aggregates`, by the id columns `options.by`, each cell as
/// the document writes it, and, where `expect` holds them, the names, the
/// type that each column stores, the new columns whose types take the
/// optional form, the id columns taken by default, the rules kept and left,
/// and the description of the result that the dry run gives. The dry run and
/// the plan of every case refuse as the pivot refuses.
fn run_pivot(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::rules::TypeLookup;
    let Some(docs) = ir else {
        return Some("a `pivot` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let Some(TypeDef::Table(def)) = docs.find(&ty) else {
        return Some(format!("`{ty}` is not a table of the suite's `ir`"));
    };
    let input = &case["input"];
    let problems = validate(input, &ty, docs);
    if !problems.is_empty() {
        return Some(format!("the input is invalid: {problems:?}"));
    }
    let read = rtemis_r8::access::Json::new;
    let fill = case["options"].get("fill").map(read);
    pivot_of(read(input), fill, &ty, def, docs, case, |_| None)
}

/// The outcome of a `pivot` case over its table, and its `fill`, in any host's
/// form, as [`join_of()`] gives that of a join.
fn pivot_of<'a, A: rtemis_r8::access::Access<'a>>(
    x: A,
    fill: Option<A>,
    ty: &QualifiedName,
    def: &rtemis_r8::ir::TableDef,
    docs: &DocumentSet,
    case: &Value,
    made: impl Fn(&rtemis_r8::table::reshape::Pivot<'_>) -> Option<String>,
) -> Option<String> {
    use rtemis_r8::diagnostic::Refusal;
    use rtemis_r8::ir::{FieldType, Logic};
    use rtemis_r8::table::NONE;
    use rtemis_r8::table::reshape::pivot::{
        Aggregate, MAX_COLUMNS, Pivot, PivotError, PlanCall, Source, aggregate,
        aggregate_of_no_rows, dry_run, explain, pivot,
    };
    let input = &case["input"];
    let options = &case["options"];
    fn strings(v: &Value) -> Option<Vec<&str>> {
        v.as_array()
            .map(|a| a.iter().filter_map(Value::as_str).collect())
    }
    let values_from = strings(&options["values_from"]);
    let by = strings(&options["by"]);
    let parsed: Vec<(String, Logic, Option<FieldType>)> = match options["aggregates"].as_array() {
        None => Vec::new(),
        Some(a) => {
            let mut out = Vec::new();
            for e in a {
                let expr: Logic = match serde_json::from_value(e["expr"].clone()) {
                    Ok(l) => l,
                    Err(m) => return Some(format!("an entry's `expr` does not read: {m}")),
                };
                let t: Option<FieldType> = match e.get("type") {
                    None => None,
                    Some(t) => match serde_json::from_value(t.clone()) {
                        Ok(t) => Some(t),
                        Err(m) => return Some(format!("an entry's `type` does not read: {m}")),
                    },
                };
                out.push((e["name"].as_str().unwrap_or_default().to_string(), expr, t));
            }
            out
        }
    };
    let entries: Vec<Aggregate<'_>> = parsed
        .iter()
        .map(|(name, expr, t)| Aggregate {
            name,
            expr,
            ty: t.as_ref(),
        })
        .collect();
    let call = Pivot {
        names_from: options["names_from"].as_str().unwrap_or_default(),
        values_from: values_from.as_deref(),
        aggregates: options.get("aggregates").map(|_| entries.as_slice()),
        by: by.as_deref(),
        separator: options["separator"].as_str().unwrap_or("_"),
        max_columns: options["max_columns"].as_u64().unwrap_or(MAX_COLUMNS),
        memory_limit: memory_limit(options),
        threads: 1,
    };
    let code = |e: &PivotError| match e {
        PivotError::Refused(r) => r.code(),
        PivotError::Aggregates(e) => format!("aggregates: {e:?}"),
    };
    let want = &without("nan", &case["expect"]);
    let dried = dry_run(x, def, &call, fill, docs, &rtemis_r8::problem::Neutral);
    let info = PlanCall {
        x: ty,
        host: "r",
        lookup: docs,
        in_rust: &|_| false,
    };
    let explained = explain(x, def, &call, fill, &info);
    let refused = want["refused"].as_str();
    for (what, c) in [
        ("dry run", dried.as_ref().err().map(code)),
        ("plan", explained.as_ref().err().map(code)),
    ] {
        if c.as_deref() != refused {
            return Some(match c {
                Some(c) => format!("the {what} refuses with `{c}`"),
                None => format!("the {what} does not refuse"),
            });
        }
    }
    let got = match pivot(x, def, &call, fill, docs) {
        Err(e) => serde_json::json!({ "refused": code(&e) }),
        Ok(p) => {
            let name = |at: usize| def.columns[at].name.as_str();
            let computed = if call.aggregates.is_some() {
                let over = aggregate(
                    x,
                    def,
                    &p,
                    &call,
                    docs,
                    &rtemis_r8::rules::calc::NoFunctions,
                    &mut rtemis_r8::rules::calc::OwnColumns,
                );
                let none = aggregate_of_no_rows(
                    x,
                    def,
                    &p,
                    &call,
                    docs,
                    &rtemis_r8::rules::calc::NoFunctions,
                );
                // An entry without a value over the rows of a cell, or over
                // no rows for a cell that no row gives, refuses the call
                // (`expression_no_value`).
                let no_value = |e: &rtemis_r8::rules::calc::NotComputed, no_rows: bool| match e {
                    rtemis_r8::rules::calc::NotComputed::Row { at, error, .. } => {
                        Some(serde_json::json!({ "no_value": {
                            "entry": parsed[*at].0,
                            "no_rows": no_rows,
                            "cause": error.cause.name(),
                        }}))
                    }
                    _ => None,
                };
                match (over, none) {
                    (Ok(o), Ok(n)) => Some((o, n)),
                    (Err(e), _) => match no_value(&e, false) {
                        Some(got) if &got == want => return made(&call),
                        Some(got) => return Some(format!("{got}, expected {want}")),
                        None => return Some(format!("the aggregates fail: {e:?}")),
                    },
                    (_, Err(e)) => match no_value(&e, true) {
                        Some(got) if &got == want => return made(&call),
                        Some(got) => return Some(format!("{got}, expected {want}")),
                        None => return Some(format!("the aggregates fail: {e:?}")),
                    },
                }
            } else {
                None
            };
            // The `fill` of a column of an open factor is a factor of one cell.
            let fill_cell = options.get("fill").map(|f| match f {
                Value::Object(_) => document_cell(f, 0),
                f => f.clone(),
            });
            let mut columns = serde_json::Map::new();
            for c in &p.columns {
                let cells: Vec<Value> = (0..p.rows)
                    .map(|g| match c.source {
                        Source::By(at) => document_cell(&input[name(at)], p.first[g] as usize),
                        Source::Value { column, name: j } => match p.at_name(j)[g] {
                            NONE => fill_cell.clone().unwrap_or(Value::Null),
                            r => document_cell(&input[name(column)], r as usize),
                        },
                        Source::Aggregate { entry, name: j } => {
                            let (over, none) = computed.as_ref().expect("computed above");
                            match p.at_name(j)[g] {
                                NONE => match &fill_cell {
                                    Some(f) => f.clone(),
                                    None => data_cell(
                                        none.as_ref().expect("a cell takes it").columns[entry]
                                            .data
                                            .as_ref()
                                            .expect("held"),
                                        0,
                                    ),
                                },
                                k => data_cell(
                                    over.columns[entry].data.as_ref().expect("held"),
                                    k as usize,
                                ),
                            }
                        }
                    })
                    .collect();
                columns.insert(c.name.clone(), Value::Array(cells));
            }
            if let Some(w) = want["columns"].as_object() {
                let order: Vec<&String> = w.keys().collect();
                let names: Vec<&String> = columns.keys().collect();
                if order != names {
                    return Some(format!(
                        "columns {names:?}, expected in the order {order:?}"
                    ));
                }
            }
            let mut got = serde_json::json!({ "columns": columns });
            // A host's columns hold the levels, which its own runner compares.
            if let Some(levels) = want.get("levels") {
                got["levels"] = levels.clone();
            }
            if want.get("names").is_some() {
                got["names"] = serde_json::json!(p.names);
            }
            if want.get("types").is_some() {
                let types: serde_json::Map<String, Value> = p
                    .columns
                    .iter()
                    .enumerate()
                    .map(|(i, c)| {
                        let t = p.meta.stored_type(i).map(neutral);
                        (c.name.clone(), serde_json::json!(t))
                    })
                    .collect();
                got["types"] = Value::Object(types);
            }
            if want.get("unique").is_some() {
                got["unique"] = marked_unique(&p.meta, p.columns.iter().map(|c| c.name.as_str()));
            }
            if want.get("optional").is_some() {
                got["optional"] = p
                    .types
                    .changes
                    .iter()
                    .map(|c| serde_json::json!([c.column, c.value]))
                    .collect();
            }
            if want.get("by_default").is_some() {
                got["by_default"] = serde_json::json!(p.by_default.as_ref().map(|d| &d.by));
            }
            if want.get("rules").is_some() {
                let dropped: Vec<Value> = p
                    .rules
                    .rules
                    .iter()
                    .map(|r| serde_json::json!({ "position": r.position, "columns": r.columns }))
                    .collect();
                got["rules"] = serde_json::json!({
                    "kept": p.meta.rules().len(),
                    "dropped": dropped,
                });
            }
            if want.get("dry_run").is_some()
                && let Ok(d) = &dried
            {
                let columns: Vec<Value> = d
                    .columns
                    .iter()
                    .map(|c| {
                        serde_json::json!({
                            "column": c.column,
                            "to": c.to,
                            "change": c.change.name(),
                            "type": c.ty,
                            "type_to": c.ty_to,
                        })
                    })
                    .collect();
                got["dry_run"] = serde_json::json!({
                    "rows": d.rows,
                    "rows_after": d.rows_after,
                    "columns": columns,
                    "names": d.names,
                    "cells": d.cells,
                    "cells_absent": d.cells_absent,
                    "by_default": d.by_default,
                    "rules": d.rules.iter().map(|r| serde_json::json!({ "position": r.position, "id": r.id, "kept": r.kept })).collect::<Vec<_>>(),
                });
            }
            got
        }
    };
    match &got == want {
        true => made(&call),
        false => Some(format!("{got}, expected {want}")),
    }
}

/// Runs one `calc`, `summarize`, or `map` case: the columns that the entries
/// of `options.entries` compute over the rows, or over the groups by
/// `options.by`, each expanded over the columns that its `each()` selects; a
/// `map` names each column after the column it reads.
fn run_calc(op: &str, ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::rules::TypeLookup;
    let Some(docs) = ir else {
        return Some(format!("a `{op}` case needs the suite's `ir`"));
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let Some(TypeDef::Table(def)) = docs.find(&ty) else {
        return Some(format!("`{ty}` is not a table of the suite's `ir`"));
    };
    let problems = validate(&case["input"], &ty, docs);
    if !problems.is_empty() {
        return Some(format!("the input is invalid: {problems:?}"));
    }
    let table = rtemis_r8::access::Json::new(&case["input"]);
    calc_of(op, table, def, docs, case, |_, _| None)
}

/// What differs from the case's `expect` in the columns that the case computes
/// over `table`, or, where they agree, what `made` finds in the summary by the
/// keys of the expressions, each under the name of its column with its stated
/// type.
fn calc_of<'a, A: rtemis_r8::access::Access<'a>>(
    op: &str,
    table: A,
    def: &rtemis_r8::ir::TableDef,
    docs: &DocumentSet,
    case: &Value,
    made: impl Fn(&[rtemis_r8::table::reshape::Aggregate<'_>], &[&str]) -> Option<String>,
) -> Option<String> {
    use rtemis_r8::canonical::{date_text, datetime_text};
    use rtemis_r8::ir::Logic;
    use rtemis_r8::rules::calc::{Data, Kind, Naming, NotComputed, compute, expand};
    let options = &case["options"];
    let by: Vec<&str> = options["by"]
        .as_array()
        .map(|a| a.iter().filter_map(Value::as_str).collect())
        .unwrap_or_default();
    let parsed = match CaseEntries::read(options) {
        Ok(p) => p,
        Err(EntriesError::Refused(errors)) => return entry_errors(errors, case),
        Err(EntriesError::Case(m)) => return Some(m),
    };
    let naming = if op == "map" {
        Naming::Columns
    } else {
        Naming::Entries
    };
    let expansion = match expand(table, def, &by, &parsed.entries(), naming) {
        Ok(x) => x,
        Err(NotComputed::Entry { errors, .. }) => return entry_errors(errors, case),
        Err(other) => return Some(format!("{other:?}")),
    };
    let names: Vec<String> = expansion.columns.iter().map(|c| c.name.clone()).collect();
    let exprs: Vec<Logic> = expansion.columns.iter().map(|c| c.expr.clone()).collect();
    let refs: Vec<&Logic> = exprs.iter().collect();
    // The column type that the call states for each expression, its entry's.
    let types: Vec<Option<rtemis_r8::ir::FieldType>> = expansion
        .columns
        .iter()
        .map(|c| parsed.types[c.entry].clone())
        .collect();
    let got = match compute(
        table,
        def,
        &by,
        &refs,
        &types,
        docs,
        &rtemis_r8::rules::calc::NoFunctions,
        op != "calc",
        1,
    ) {
        Ok(out) => {
            let mut columns = serde_json::Map::new();
            for (name, c) in names.iter().zip(&out.columns) {
                let kind = match c.kind {
                    Kind::Logical => "logical",
                    Kind::Integer => "integer",
                    Kind::Double => "double",
                    Kind::Character => "character",
                    Kind::Date => "date",
                    Kind::DateTime => "posixct",
                    Kind::Civil => "civil_datetime",
                };
                // `compute()` holds every column.
                let data = need!(c.data.as_ref(), format!("the data of `{name}`"));
                let cells: Vec<Value> = match data {
                    Data::Logical(v) => v.iter().map(|x| serde_json::json!(x)).collect(),
                    Data::Integer(v) => v.iter().map(|x| serde_json::json!(x)).collect(),
                    // R's missing double is `null`, and a double that is not
                    // finite its text.
                    Data::Double(v) => v
                        .iter()
                        .map(|&x| match x {
                            x if rtemis_r8::access::is_na_real(x) => Value::Null,
                            x if x.is_nan() => serde_json::json!("NaN"),
                            f64::INFINITY => serde_json::json!("Infinity"),
                            f64::NEG_INFINITY => serde_json::json!("-Infinity"),
                            x => serde_json::json!(x),
                        })
                        .collect(),
                    Data::Character(v) => v.iter().map(|x| serde_json::json!(x)).collect(),
                    Data::Date(v) => v
                        .iter()
                        .map(|x| serde_json::json!(x.map(date_text)))
                        .collect(),
                    Data::DateTime(v) => v
                        .iter()
                        .map(|x| serde_json::json!(x.map(datetime_text)))
                        .collect(),
                    Data::Civil(v) => v
                        .iter()
                        .map(|x| {
                            serde_json::json!(x.map(rtemis_r8::canonical::civil_datetime_text))
                        })
                        .collect(),
                };
                let mut entry = serde_json::json!({"kind": kind, "cells": cells});
                if let Some(u) = &c.unit {
                    entry["unit"] = Value::String(u.clone());
                }
                if let Some(levels) = c.levels {
                    entry["levels"] = serde_json::json!(levels);
                }
                if c.kind == Kind::DateTime {
                    entry["zone"] = serde_json::json!(c.zone.as_deref());
                }
                columns.insert(name.clone(), entry);
            }
            let mut got = serde_json::json!({"columns": columns});
            if let Some(g) = &out.groups {
                got["first"] = serde_json::json!(g.first);
            }
            // The result of a summary or a map, as the core describes it: each
            // key column, the cell of the input at the first row of each group,
            // with its unit and its description; and the type of every column.
            // A `calc` case computes a column of every row.
            if op != "calc" {
                let Some(summary) = summary_of(table, def, &by, &names, &out.columns, &types)
                else {
                    return Some("the input's table does not read".into());
                };
                if let Some(g) = &out.groups {
                    let mut keys = serde_json::Map::new();
                    for k in summary.key_columns() {
                        let cells: Vec<Value> = g
                            .first
                            .iter()
                            .map(|&i| case["input"][k.name][i as usize].clone())
                            .collect();
                        let mut key = serde_json::json!({"cells": cells});
                        if let Some(u) = &k.facts.unit {
                            key["unit"] = serde_json::json!(u);
                        }
                        if let Some(d) = &k.facts.description {
                            key["description"] = serde_json::json!(d);
                        }
                        keys.insert(k.name.to_string(), key);
                    }
                    got["keys"] = Value::Object(keys);
                }
                let types: serde_json::Map<String, Value> = summary
                    .columns
                    .iter()
                    .map(|c| {
                        let text = c.ty.as_ref().map(neutral);
                        (c.name.to_string(), serde_json::json!(text))
                    })
                    .collect();
                got["types"] = Value::Object(types);
            }
            if !expansion.selections.is_empty() {
                got["selections"] = selections_json(&expansion);
            }
            // The columns in the order of the result.
            if let Some(want) = case["expect"]["columns"].as_object()
                && want.len() == names.len()
            {
                let order: Vec<&String> = want.keys().collect();
                if order != names.iter().collect::<Vec<_>>() {
                    return Some(format!(
                        "columns {names:?}, expected in the order {order:?}"
                    ));
                }
            }
            got
        }
        Err(NotComputed::Row { at, error, .. }) => serde_json::json!({
            "row_error": {"column": names[at], "row": error.row, "count": error.count}
        }),
        Err(NotComputed::Rule { at, errors }) => {
            let got = sorted_errors(errors.into_iter().map(|e| (e.path, e.code.into(), None)));
            if case["expect"].get("errors").is_none() {
                return Some(format!(
                    "errors of `{}` {got:?}, expected {}",
                    names[at], case["expect"]
                ));
            }
            let want = expected_errors(&case["expect"]);
            return (got != want).then(|| format!("errors {got:?}, expected {want:?}"));
        }
        Err(NotComputed::Key(m)) => serde_json::json!({"key_error": m.text()}),
        Err(NotComputed::Call { function, .. }) => serde_json::json!({"call_error": function}),
        Err(e) => {
            return Some(format!("{e:?}"));
        }
    };
    let want = &without("nan", &case["expect"]);
    let same = match want.get("key_error") {
        Some(Value::String(_)) => got.get("key_error").is_some(),
        _ => got == *want,
    };
    if !same {
        return Some(format!("{got}, expected {want}"));
    }
    let named = names.iter().zip(&exprs).zip(&types);
    let entries: Vec<_> = named
        .map(|((name, expr), ty)| rtemis_r8::table::reshape::Aggregate {
            name,
            expr,
            ty: ty.as_ref(),
        })
        .collect();
    made(&entries, &by)
}

/// The result of a summary of the case's table `table`, of the table `def`, by
/// the keys `by`, of the columns `columns` named `names`, each of the type that
/// `types` states or of its kind, as the core describes it
/// (`table::summary::Summary`).
fn summary_of<'a, 't, A: rtemis_r8::access::Access<'t>>(
    table: A,
    def: &rtemis_r8::ir::TableDef,
    by: &[&'a str],
    names: &'a [String],
    columns: &[rtemis_r8::rules::calc::Computed],
    types: &[Option<rtemis_r8::ir::FieldType>],
) -> Option<rtemis_r8::table::summary::Summary<'a>> {
    use rtemis_r8::table::summary::{Computed, Summary};
    let t = table.table(&def.columns, def.open).ok()?;
    let meta = table.table_metadata(&def.columns, &t).ok()?;
    let held: Vec<&str> = t.columns.iter().map(|(n, _)| n.as_ref()).collect();
    let computed = names
        .iter()
        .zip(columns)
        .zip(types)
        .map(|((name, c), stated)| Computed {
            name: name.as_str(),
            from: None,
            ty: c.column_type(stated.as_ref()),
            stated: stated.is_some(),
            unit: c.unit.clone(),
            sensitive: c.sensitive,
        });
    let positions = |ks: &[&str]| -> Vec<Option<usize>> {
        ks.iter()
            .map(|k| held.iter().position(|m| m == k))
            .collect()
    };
    Some(Summary::of(table, def, &meta, &positions, by, computed))
}

fn run_refine(
    ir: Option<&DocumentSet>,
    ty: &Value,
    input: &Value,
    expect: &Value,
) -> Option<String> {
    let Some(compiled) = ir else {
        return Some("a `refine` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(ty), "`type`");
    let registered = match IrDocument::from_json(&input.to_string(), &rtemis_r8::rules::NoLookup) {
        Ok(d) => DocumentSet::from(vec![d]),
        Err(e) => return Some(format!("the input does not read: {e}")),
    };
    let mut got: Vec<Value> = rtemis_r8::refine::differences(&ty, compiled, &registered)
        .iter()
        .map(|d| serde_json::json!({"code": d.code, "type": d.type_name}))
        .collect();
    let mut want = match expect.get("differences") {
        Some(Value::Array(a)) => a.clone(),
        _ => Vec::new(),
    };
    got.sort_by_key(ToString::to_string);
    want.sort_by_key(ToString::to_string);
    (got != want).then(|| format!("expected {want:?}, got {got:?}"))
}

fn run_update(
    ir: Option<&DocumentSet>,
    ty: &Value,
    input: &Value,
    expect: &Value,
) -> Option<String> {
    use rtemis_r8::update::{Effect, changes, read_declaration_record};
    let Some(made) = ir else {
        return Some("an `update` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(ty), "`type`");
    // The declarations are read back from their record, whose decoded
    // declarations hash to the declaration hash.
    let record = rtemis_r8::canonical::declaration_record(&ty, made);
    let hash = rtemis_r8::identity::declaration_hash(&ty, made);
    let read = match read_declaration_record(&record, &ty, hash) {
        Ok(read) => read,
        Err(e) => return Some(format!("the record of the declarations does not read: {e}")),
    };
    if rtemis_r8::identity::declaration_hash(&ty, &read) != hash {
        return Some("the declarations read from the record hash to another hash".into());
    }
    if read_declaration_record(&record, &ty, rtemis_r8::identity::Digest([0; 32])).is_ok() {
        return Some("a record of another hash reads".into());
    }
    let registered = match IrDocument::from_json(&input.to_string(), &rtemis_r8::rules::NoLookup) {
        Ok(d) => DocumentSet::from(vec![d]),
        Err(e) => return Some(format!("the input does not read: {e}")),
    };
    let mut got: Vec<Value> = changes(&ty, &read, &registered, &rtemis_r8::problem::Neutral)
        .iter()
        .map(|c| {
            let effect = match c.effect {
                Effect::None => "none",
                Effect::Form => "form",
                Effect::Meaning => "meaning",
            };
            serde_json::json!({"code": c.code, "type": c.type_name, "effect": effect})
        })
        .collect();
    let mut want = match expect.get("changes") {
        Some(Value::Array(a)) => a.clone(),
        _ => Vec::new(),
    };
    got.sort_by_key(ToString::to_string);
    want.sort_by_key(ToString::to_string);
    (got != want).then(|| format!("expected {want:?}, got {got:?}"))
}

/// The suite's IR as a lookup.
fn suite_ir(suite: &Value) -> Option<DocumentSet> {
    let v = suite.get("ir")?;
    let docs: Vec<&Value> = match v {
        Value::Array(a) => a.iter().collect(),
        one => vec![one],
    };
    let texts: Vec<String> = docs.iter().map(|d| d.to_string()).collect();
    Some(DocumentSet::from_json(&texts, &rtemis_r8::rules::NoLookup).unwrap())
}

/// The value of a parsed document: `$value`, or the document without its
/// envelope (`$type`, `$types`, `$declarations`, and `$ir`).
fn document_value(mut doc: Value) -> Value {
    let m = doc.as_object_mut().unwrap();
    if let Some(v) = m.remove("$value") {
        return v;
    }
    for k in ["$type", "$types", "$declarations", "$ir"] {
        m.shift_remove(k);
    }
    doc
}

/// A document read in normalized form, as R8 writes it, is used as read; a
/// document in any other accepted form is normalized through the emitter's
/// text. Both give the normalized form R8 writes, for every valid decode
/// case of the corpus.
#[test]
fn documents_read_to_the_normalized_form() {
    use rtemis_r8::access::Json;
    use rtemis_r8::canonical::{document_access, normalize, read_document};
    let mut checked = 0;
    for path in suites(&corpus_dir()) {
        let suite: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
        let Some(set) = suite_ir(&suite) else {
            continue;
        };
        for case in suite["cases"].as_array().unwrap() {
            if case["op"] != "decode" || case["expect"].get("valid").is_none() {
                continue;
            }
            let id = case["id"].as_str().unwrap();
            let ty = QualifiedName::parse(case["type"].as_str().unwrap()).unwrap();
            let input = &case["input"];
            let written = document_access(Json::new(input), &ty, &set);
            let parsed: Value = serde_json::from_str(&written).unwrap();
            let types = parsed["$types"].clone();
            let want = document_value(parsed);
            let as_written = read_document(&written, &ty, &set)
                .unwrap_or_else(|e| panic!("{id}: the written document does not read: {e:?}"));
            assert_eq!(as_written, want, "{id}: the document as R8 writes it");
            let raw = match input {
                Value::Object(m) => {
                    let mut m = m.clone();
                    m.insert("$type".into(), Value::from(ty.to_string()));
                    m.insert("$types".into(), types);
                    Value::Object(m)
                }
                other => {
                    serde_json::json!({"$type": ty.to_string(), "$types": types, "$value": other})
                }
            };
            let as_input = read_document(&raw.to_string(), &ty, &set)
                .unwrap_or_else(|e| panic!("{id}: the input as a document does not read: {e:?}"));
            // The path of a file, which R8 writes only where it is asked to, is kept.
            let want = normalize(input, &ty, &set).unwrap();
            assert_eq!(as_input, want, "{id}: the input as a document");
            checked += 1;
        }
    }
    assert!(checked >= 31, "{checked} cases");
}

/// A document read into a compact tree (`read_tree_with`) holds the value
/// the reference read (`read_document`) gives, by R8's equality of
/// normalized forms, for every decode case of the corpus: the same value for
/// a valid case, and the same error codes for an invalid one.
#[test]
fn tree_reads_match_the_reference_read() {
    use rtemis_r8::access::Json;
    use rtemis_r8::canonical::{ReadOptions, document_access, read_document, read_tree_with};
    use rtemis_r8::equal::equal_access;
    use rtemis_r8::validate::RuleCache;
    let mut checked = 0;
    for path in suites(&corpus_dir()) {
        let suite: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
        let Some(set) = suite_ir(&suite) else {
            continue;
        };
        for case in suite["cases"].as_array().unwrap() {
            if case["op"] != "decode" {
                continue;
            }
            let id = case["id"].as_str().unwrap();
            let ty = QualifiedName::parse(case["type"].as_str().unwrap()).unwrap();
            let input = &case["input"];
            let types =
                serde_json::from_str::<Value>(&document_access(Json::new(input), &ty, &set))
                    .ok()
                    .and_then(|d| d.get("$types").cloned())
                    .unwrap_or_else(|| serde_json::json!({}));
            let raw = match input {
                Value::Object(m) => {
                    let mut m = m.clone();
                    m.insert("$type".into(), Value::from(ty.to_string()));
                    m.insert("$types".into(), types);
                    Value::Object(m)
                }
                other => {
                    serde_json::json!({"$type": ty.to_string(), "$types": types, "$value": other})
                }
            };
            let text = raw.to_string();
            let reference = read_document(&text, &ty, &set);
            let hash = |q: &QualifiedName| rtemis_r8::identity::value_declaration_hash(q, &set);
            let options = ReadOptions {
                any_declaration: false,
                hash: &hash,
            };
            let tree = read_tree_with(&text, &ty, &set, &mut RuleCache::new(), options);
            match (reference, tree) {
                (Ok(v), Ok(t)) => {
                    let tv = serde_json::json!(t);
                    assert!(
                        equal_access(&ty, Json::new(&v), Json::new(&tv), &set),
                        "{id}: the tree read differs from the reference read\n{tv}\n{v}"
                    );
                }
                (Err(a), Err(b)) => {
                    let codes = |e: &[rtemis_r8::validate::ValueError]| {
                        let mut c: Vec<&str> = e.iter().map(|x| x.code).collect();
                        c.sort();
                        c
                    };
                    assert_eq!(codes(&a), codes(&b), "{id}: the error codes differ");
                }
                (a, b) => panic!("{id}: the reference read gives {a:?}, the tree read {b:?}"),
            }
            checked += 1;
        }
    }
    assert!(checked >= 31, "{checked} cases");
}

/// Every set of IR documents of the corpus that reads, written as
/// JavaScript writes it after reading it, reads to the same typed IR and the
/// same declaration hashes; and each suite's digest of the texts that the
/// emulation writes is the one that Node wrote (`round_trip::node_digests`),
/// with a line for every suite and none for another.
#[test]
fn every_ir_document_reads_the_same_after_javascript_writes_it() {
    let dir = corpus_dir();
    let mut node = round_trip::node_digests(&dir);
    let (mut sets, mut failures) = (0, Vec::new());
    for path in suites(&dir) {
        let name = path
            .strip_prefix(&dir)
            .unwrap()
            .to_string_lossy()
            .replace('\\', "/");
        let suite: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
        let places = round_trip::documents(&suite);
        let written = (
            places.len(),
            round_trip::digest(&places, round_trip::javascript),
        );
        match node.remove(&name) {
            Some(n) if n == written => {}
            Some(_) => failures.push(format!("{name}: Node writes other texts")),
            None => failures.push(format!("{name}: node-round-trip.tsv lacks it")),
        }
        for (place, docs) in places {
            let texts: Vec<String> = docs.iter().map(Value::to_string).collect();
            let Ok(original) = DocumentSet::from_json(&texts, &rtemis_r8::rules::NoLookup) else {
                continue;
            };
            sets += 1;
            let written: Vec<String> = docs.iter().map(round_trip::javascript).collect();
            if let Some(why) = round_trip::difference(&original, &texts, &written) {
                failures.push(format!("{name} {place}: {why}"));
            }
        }
    }
    for name in node.keys() {
        failures.push(format!(
            "{name}: node-round-trip.tsv holds a suite the corpus lacks"
        ));
    }
    assert!(sets > 100, "only {sets} sets of IR documents read");
    assert!(
        failures.is_empty(),
        "{} differences, of {sets} sets: {failures:#?}\nAfter a change of the corpus, \
         `node conformance/tools/reference-canonical.mjs --round-trip` writes \
         node-round-trip.tsv.",
        failures.len()
    );
}
