//! Runs the cases of the operation `read` of the conformance corpus at the
//! repository root (`conformance/README.md`): a delimited text, or a table in
//! memory of a host's vectors of texts. `conformance/hosts.json` names the
//! operations of the runner `rtemis-r8-io` and the cases that it skips.

use std::borrow::Cow;
use std::path::Path;

mod columns;
use columns::{Column, Texts};
use rtemis_r8::canonical::{civil_datetime_text, date_text, datetime_text};
use rtemis_r8::ir::Logic;
use rtemis_r8::memory::MemoryLimit;
use rtemis_r8::table::owned::Settings;
use rtemis_r8_io::memory::{ReadMemory, Source};
use rtemis_r8_io::records::IoRefusal;
use rtemis_r8_io::text::Side;
use rtemis_r8_io::{
    Categoricals, ColumnSpec, ColumnsRead, Condition, Csv, Kind, Limits, MISSING_DATETIME,
    MISSING_INTEGER, NotKept, NotRead, Options, ReadError, ReadOptions, Replacement, Scalar,
    Stored, Zone, is_missing_double, number_text, read_stored,
};
use serde_json::{Value, json};

fn kind_of(v: &Value) -> Kind {
    match v {
        Value::String(k) => match k.as_str() {
            "logical" => Kind::Logical,
            "integer" => Kind::Integer,
            "double" => Kind::Double,
            "date" => Kind::Date,
            "posixct" => Kind::DateTime,
            "civil_datetime" => Kind::Civil,
            _ => Kind::Text,
        },
        // `{"factor": [levels]}`, or `{"factor": null}` for the open factor, each
        // with `"ordered": true` for an ordered one.
        Value::Object(o) => {
            let ordered = o.get("ordered").and_then(Value::as_bool).unwrap_or(false);
            match o["factor"].as_array() {
                Some(levels) => Kind::Factor {
                    levels: levels
                        .iter()
                        .map(|l| l.as_str().unwrap().to_string())
                        .collect(),
                    ordered,
                },
                None => Kind::FactorOpen { ordered },
            }
        }
        _ => panic!("a kind: {v}"),
    }
}

/// The value of a text of `recode_in`, of the column's kind; for an inferred
/// column, a whole number is an integer.
fn scalar(v: &Value, kind: &Kind) -> Scalar {
    match (v, kind) {
        (Value::Bool(b), _) => Scalar::Logical(*b),
        (Value::String(t), Kind::Date) => Scalar::Date(rtemis_r8_io::text::date(t).unwrap()),
        (Value::String(t), _) => Scalar::Text(t.clone()),
        (Value::Number(n), Kind::Double) => Scalar::Double(n.as_f64().unwrap()),
        (Value::Number(n), _) => match n.as_i64() {
            Some(i) => Scalar::Integer(i as i32),
            None => Scalar::Double(n.as_f64().unwrap()),
        },
        _ => panic!("a value: {v}"),
    }
}

/// The factors of `limits` or of an entry of `limits_in`, a double or the text
/// of one that is not finite, as `Limits::new()` checks them.
fn limits_of(v: Option<&Value>) -> Result<Limits, Box<IoRefusal>> {
    let side = |s: &str| {
        v.and_then(|v| v.get(s)).and_then(|x| {
            x.as_f64().or_else(|| match x.as_str() {
                Some("Infinity") => Some(f64::INFINITY),
                Some("-Infinity") => Some(f64::NEG_INFINITY),
                Some("NaN") => Some(f64::NAN),
                _ => None,
            })
        })
    };
    Limits::new(side("below"), side("above"))
}

fn texts(v: Option<&Value>) -> Vec<String> {
    v.and_then(Value::as_array)
        .map(|a| a.iter().map(|t| t.as_str().unwrap().to_string()).collect())
        .unwrap_or_default()
}

fn kind_name(kind: &Kind) -> &'static str {
    match kind {
        Kind::Logical => "logical",
        Kind::Integer => "integer",
        Kind::Double => "double",
        Kind::Date => "date",
        Kind::DateTime => "posixct",
        Kind::Civil => "civil_datetime",
        Kind::Factor { .. } => "factor",
        _ => "character",
    }
}

/// A column whose cells read as `kind` ([`ColumnsRead::kind_of`]) as the corpus writes
/// it: its kind, a factor's levels and ordered flag, and its cells.
fn column_json(c: &Column, kind: &Kind) -> Value {
    let levels = match kind {
        Kind::Factor { levels, .. } => Some(levels),
        _ => None,
    };
    let cells: Vec<Value> = match c {
        Column::Logical(x) => x
            .cells()
            .iter()
            .map(|&v| match v {
                MISSING_INTEGER => Value::Null,
                v => json!(v != 0),
            })
            .collect(),
        Column::Integer(x) => x
            .iter()
            .map(|&v| match v {
                MISSING_INTEGER => Value::Null,
                v => json!(v),
            })
            .collect(),
        // A double that is not finite is the string of R8's documents.
        Column::Double(x) => x
            .iter()
            .map(|&v| {
                if is_missing_double(v) {
                    Value::Null
                } else if v.is_nan() {
                    json!("NaN")
                } else if v.is_infinite() {
                    json!(if v > 0.0 { "Infinity" } else { "-Infinity" })
                } else {
                    json!(v)
                }
            })
            .collect(),
        Column::Character(x) => (0..x.len())
            .map(|i| x.get(i).map_or(Value::Null, |t| json!(t)))
            .collect(),
        Column::Date(x) => x
            .iter()
            .map(|&v| match v {
                MISSING_INTEGER => Value::Null,
                v => json!(date_text(i64::from(v))),
            })
            .collect(),
        Column::DateTime(x) => x
            .cells()
            .iter()
            .map(|&v| match v {
                MISSING_DATETIME => Value::Null,
                v => json!(datetime_text(v).replace(".000000Z", "Z")),
            })
            .collect(),
        Column::CivilDatetime(x) => x
            .iter()
            .map(|&v| match v {
                MISSING_DATETIME => Value::Null,
                v => json!(civil_datetime_text(v)),
            })
            .collect(),
        Column::Factor(x) => {
            let levels = levels.expect("the levels of a factor");
            x.codes()
                .iter()
                .map(|&v| match v {
                    MISSING_INTEGER => Value::Null,
                    v => json!(levels[(v - 1) as usize]),
                })
                .collect()
        }
        _ => unreachable!("a kind of column that a read gives"),
    };
    let mut out = json!({ "kind": kind_name(kind), "cells": cells });
    if let Kind::Factor { levels, ordered } = kind {
        out["kind"] = json!("factor");
        out["levels"] = json!(levels);
        if *ordered {
            out["ordered"] = json!(true);
        }
    }
    out
}

fn value_text(v: &Scalar) -> String {
    match v {
        Scalar::Logical(b) => (if *b { "TRUE" } else { "FALSE" }).to_string(),
        Scalar::Integer(i) => i.to_string(),
        Scalar::Double(d) => number_text(*d),
        Scalar::Text(t) => format!("{t:?}"),
        Scalar::Date(d) => date_text(i64::from(*d)),
        Scalar::DateTime(m) => datetime_text(*m),
        Scalar::Civil(m) => civil_datetime_text(*m),
    }
}

/// The parts of a read that a case compares, as the corpus writes them.
fn outcome(header: &[String], read: &ColumnsRead) -> Value {
    let mut columns = serde_json::Map::new();
    for (k, c) in read.columns.iter().enumerate() {
        columns.insert(header[k].clone(), column_json(c, &read.kind_of(k)));
    }
    let unread: Vec<Value> = read
        .unread
        .iter()
        .map(|u| {
            json!({
                "column": header[u.column],
                "text": u.text,
                "cells": u.cells,
                "first_row": u.rows[0],
            })
        })
        .collect();
    let replaced: Vec<Value> = read
        .replaced
        .iter()
        .map(|r| {
            json!({
                "column": header[r.column],
                "text": r.text,
                "value": r.value.as_ref().map(value_text),
                "cells": r.cells,
                "first_row": r.first_row,
                "why": match r.why {
                    Replacement::Missing => "missing code",
                    Replacement::Residue => "missing by smart",
                    Replacement::Limit => "limit",
                    Replacement::Recoded => "recoded",
                },
            })
        })
        .collect();
    let decided: Vec<Value> = read
        .decided
        .iter()
        .map(|d| {
            json!({
                "column": header[d.column],
                "kind": kind_name(&d.kind),
                "again": d.again,
            })
        })
        .collect();
    let texts: serde_json::Map<String, Value> = read
        .texts
        .iter()
        .map(|(k, t)| (header[*k].clone(), texts_json(t)))
        .collect();
    json!({
        "columns": columns,
        "unread": unread,
        "replaced": replaced,
        "decided": decided,
        "lines": read
            .widths
            .iter()
            .map(|w| json!({"line": w.line, "cells": w.cells}))
            .collect::<Vec<_>>(),
        "texts": texts,
    })
}

/// The original texts of a column, `null` where its cell read as written.
fn texts_json(t: &Texts) -> Value {
    (0..t.len())
        .map(|i| t.get(i).map_or(Value::Null, |t| json!(t)))
        .collect()
}

/// The elements of an array as sorted texts, for comparison as a multiset.
fn multiset(v: &Value) -> Vec<String> {
    let mut out: Vec<String> = v
        .as_array()
        .map(|a| a.iter().map(Value::to_string).collect())
        .unwrap_or_default();
    out.sort();
    out
}

/// The cells of the first `taken` columns in the rows that `rule` keeps, or of the columns
/// of `rule` where these did not read, and the places of the columns.
fn read_filtered(
    csv: &Csv<'_>,
    specs: &[ColumnSpec],
    taken: usize,
    options: &ReadOptions,
    rule: &Logic,
) -> (Result<ColumnsRead, ReadError>, Vec<usize>) {
    let limit = MemoryLimit::Unlimited;
    let mut memory = ReadMemory::new(limit, "R8::read_table", "x.csv", Source::File);
    let condition = Condition {
        rule,
        settings: &Settings::default(),
        label: "x.csv",
    };
    match csv.read_filtered(specs, taken, options, condition, 0, &mut memory) {
        Ok((_, Ok(read))) => (Ok(read), (0..taken).collect()),
        Ok((_, Err(NotRead::Cells(e)))) => (Err(e), (0..taken).collect()),
        Err(NotKept::Cells { columns, error }) => (Err(error), columns),
        other => panic!("{other:?}"),
    }
}

fn run(case: &Value) -> Option<String> {
    let options = case.get("options").cloned().unwrap_or(json!({}));
    // A table in memory: each column a host's vector of texts, `null` missing.
    let table: Option<Vec<(String, Vec<Stored<'static>>)>> = case["input"]
        .get("table")
        .and_then(Value::as_object)
        .map(|t| {
            t.iter()
                .map(|(name, cells)| {
                    let cells = cells
                        .as_array()
                        .unwrap()
                        .iter()
                        .map(|c| match c.as_str() {
                            Some(t) => Stored::Text {
                                text: Cow::Owned(t.to_string()),
                                quoted: false,
                            },
                            None => Stored::Missing,
                        })
                        .collect();
                    (name.clone(), cells)
                })
                .collect()
        });
    let rule = (options.get("filter")).map(|v| Logic::from_value(v).expect("a condition"));
    let csv = match &table {
        Some(_) => None,
        None => {
            let text = case["input"]["text"].as_str().unwrap();
            let delimiter = options
                .get("delimiter")
                .and_then(Value::as_str)
                .map_or(b',', |d| d.as_bytes()[0]);
            match Csv::new(text, Options::default().delimiter(delimiter)) {
                Ok(c) => Some(match options.get("chosen") {
                    Some(chosen) => (c.choose_for(&texts(Some(chosen)), rule.as_ref()))
                        .expect("names of columns"),
                    None => c,
                }),
                Err(e) => return compare_malformed(case, e.line),
            }
        }
    };
    let mut header: Vec<String> = match (&csv, &table) {
        (Some(c), _) => c.header().to_vec(),
        (None, Some(t)) => t.iter().map(|(name, _)| name.clone()).collect(),
        (None, None) => unreachable!("a text or a table"),
    };
    let other = match options.get("infer_types").and_then(Value::as_str) {
        Some("smart") => Kind::Smart,
        Some("none") => Kind::Text,
        _ => Kind::Infer,
    };
    let missing = match options.get("missing_strings") {
        Some(v) => texts(Some(v)),
        None => vec![String::new(), "NA".to_string()],
    };
    // The factors of `limits` and of `limits_in`: a case of `limits_refused`
    // names the side of the first factor outside its bounds.
    let all_limits = limits_of(options.get("limits"));
    let own_limits: Vec<Result<Limits, Box<IoRefusal>>> = header
        .iter()
        .map(|h| limits_of(options.get("limits_in").and_then(|l| l.get(h))))
        .collect();
    let refused_side = std::iter::once(&all_limits)
        .chain(&own_limits)
        .find_map(|l| match l.as_ref().err().map(AsRef::as_ref) {
            Some(IoRefusal::LimitsFactor { side, .. }) => Some(match side {
                Side::Below => "below",
                Side::Above => "above",
            }),
            _ => None,
        });
    let want_side = case["expect"].get("limits_refused").and_then(Value::as_str);
    match (refused_side, want_side) {
        (Some(got), Some(want)) if got == want => return None,
        (Some(got), _) => return Some(format!("limits refused: {got}")),
        (None, Some(_)) => {
            return Some("limits taken, where the case expects their refusal".to_string());
        }
        (None, None) => {}
    }
    let all_limits = all_limits.expect("factors within their bounds");
    let specs: Vec<ColumnSpec> = header
        .iter()
        .enumerate()
        .map(|(k, h)| {
            let kind = options
                .get("columns")
                .and_then(|c| c.get(h))
                .map_or(other.clone(), kind_of);
            let recode = options
                .get("recode_in")
                .and_then(|r| r.get(h))
                .and_then(Value::as_object)
                .map(|o| {
                    o.iter()
                        .map(|(t, v)| (t.clone(), scalar(v, &kind)))
                        .collect::<Vec<_>>()
                })
                .unwrap_or_default();
            let own = own_limits[k].clone().expect("factors within their bounds");
            let declared = options.get("columns").and_then(|c| c.get(h)).is_some();
            let keep_text = texts(options.get("keep_text_in")).contains(h);
            ColumnSpec::new(kind)
                .declared(declared)
                .keep_text(keep_text)
                .infer_texts(table.is_some() && !declared)
                .missing(missing.clone())
                .missing_here(texts(
                    options.get("missing_strings_in").and_then(|n| n.get(h)),
                ))
                .recode(recode)
                .limits(all_limits)
                .limits_here(own)
        })
        .collect();
    let most = |name: &str| {
        options
            .get(name)
            .and_then(Value::as_u64)
            .map_or(0, |v| v as usize)
    };
    let read_options = ReadOptions::default()
        .zone(
            options
                .get("time_zone")
                .and_then(Value::as_str)
                .map(|z| Zone::from_name(z).unwrap()),
        )
        .categoricals(Categoricals::new(
            most("categorical_text_max_levels"),
            most("categorical_integer_max_levels"),
        ))
        .missing_if_quoted(
            options
                .get("missing_if_quoted")
                .and_then(Value::as_bool)
                .unwrap_or(true),
        );
    let read = match (&csv, &table) {
        (Some(csv), _) => match &rule {
            None => csv.read(&specs, &read_options),
            Some(rule) => {
                let chosen = options.get("chosen").and_then(Value::as_array);
                let taken = chosen.map_or(header.len(), Vec::len);
                let (read, columns) = read_filtered(csv, &specs, taken, &read_options, rule);
                header = columns.into_iter().map(|k| header[k].clone()).collect();
                read
            }
        },
        (None, Some(t)) => read_stored(
            &specs,
            t.first().map_or(0, |(_, c)| c.len()) as u64,
            |k| t[k].1.clone().into_iter(),
            |_| Kind::Text,
            &read_options,
        ),
        (None, None) => unreachable!("a text or a table"),
    };
    let expect = &case["expect"];
    let read = match read.or_else(ReadError::into_columns) {
        Ok(r) => r,
        Err(ReadError::Malformed(e)) => return compare_malformed(case, e.line),
        Err(ReadError::Argument(r)) => {
            let got = rtemis_r8_io::message::refusal(&header, &specs, &r);
            return match expect["refused"].as_str() {
                Some(want) if want == got => None,
                _ => Some(format!("refused: {got}")),
            };
        }
        Err(e) => panic!("{e}"),
    };
    if let Some(k) = read.factor_without_levels(&specs) {
        let got = rtemis_r8::diagnostic::Refusal::headline(
            &rtemis_r8_io::records::IoRefusal::FactorNoLevels {
                column: header[k].clone(),
                received: rtemis_r8_io::records::factor_without_levels(),
            },
            &rtemis_r8::problem::Neutral,
        );
        let got = got.trim_end_matches('.');
        return match expect["refused"].as_str() {
            Some(want) if want == got => None,
            _ => Some(format!("refused: {got}")),
        };
    }
    if expect.get("refused").is_some() {
        return Some("read, where the case expects a refusal".to_string());
    }
    let got = outcome(&header, &read);
    if expect.get("malformed").is_some() {
        return Some("read, where the case expects a malformed text".to_string());
    }
    if got["columns"] != expect["columns"] {
        return Some(format!(
            "columns: got {}, expected {}",
            got["columns"], expect["columns"]
        ));
    }
    if let Some(want) = expect.get("texts")
        && got["texts"] != *want
    {
        return Some(format!("texts: got {}, expected {want}", got["texts"]));
    }
    for part in ["unread", "replaced", "decided", "lines"] {
        if let Some(want) = expect.get(part)
            && multiset(&got[part]) != multiset(want)
        {
            return Some(format!("{part}: got {}, expected {want}", got[part]));
        }
    }
    None
}

fn compare_malformed(case: &Value, line: u64) -> Option<String> {
    match case["expect"]["malformed"]["line"].as_u64() {
        Some(l) if l == line => None,
        _ => Some(format!("malformed at line {line}")),
    }
}

/// The suites of the corpus at `dir`, each as its path from `dir` and its
/// JSON, in the order of their paths: every `<area>/<suite>.json` outside
/// `tools/`.
fn suites(dir: &Path) -> Vec<(String, Value)> {
    let mut paths = Vec::new();
    for area in std::fs::read_dir(dir).expect("conformance/") {
        let area = area.unwrap().path();
        if !area.is_dir() || area.ends_with("tools") {
            continue;
        }
        for file in std::fs::read_dir(&area).unwrap() {
            let path = file.unwrap().path();
            if path.extension().is_some_and(|e| e == "json") {
                paths.push(path);
            }
        }
    }
    paths.sort();
    paths
        .into_iter()
        .map(|path| {
            let name = path.strip_prefix(dir).unwrap().display().to_string();
            let suite = serde_json::from_str(&std::fs::read_to_string(&path).unwrap())
                .unwrap_or_else(|e| panic!("{name}: not JSON: {e}"));
            (name, suite)
        })
        .collect()
}

/// Runs every case of the corpus whose operation `conformance/hosts.json`
/// names among this runner's, other than a case that its `skips` lists, and
/// writes one line of JSON for each case to
/// `target/conformance/rtemis-r8-io/report.jsonl` at the root of the
/// repository (`conformance/README.md`, "Hosts and reports"). It fails where a
/// case fails, and where a listed skip names no case of the runner's
/// operations.
#[test]
fn the_read_cases_of_the_corpus_pass() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../conformance");
    let hosts: Value =
        serde_json::from_str(&std::fs::read_to_string(dir.join("hosts.json")).unwrap())
            .expect("conformance/hosts.json is JSON");
    let runner = &hosts["hosts"]["rust"]["runners"]["rtemis-r8-io"];
    let runs: Vec<&str> = runner["runs"]
        .as_array()
        .expect("conformance/hosts.json names the runner `rtemis-r8-io`")
        .iter()
        .map(|op| op.as_str().unwrap())
        .collect();
    let skips = runner["skips"].as_object().cloned().unwrap_or_default();
    let mut lines = Vec::new();
    let mut failures = Vec::new();
    let mut keys = Vec::new();
    let mut passed = 0;
    for (name, suite) in suites(&dir) {
        for case in suite["cases"].as_array().unwrap() {
            let op = case["op"].as_str().unwrap();
            if !runs.contains(&op) {
                continue;
            }
            let id = case["id"].as_str().unwrap();
            let key = format!("{}:{id}", name.trim_end_matches(".json"));
            let mut line = json!({"suite": name, "id": id, "op": op});
            match skips.get(&key) {
                Some(reason) => {
                    line["status"] = json!("skipped");
                    line["reason"] = reason.clone();
                }
                None => match run(case) {
                    None => {
                        passed += 1;
                        line["status"] = json!("passed");
                    }
                    Some(why) => {
                        line["status"] = json!("failed");
                        line["reason"] = json!(why);
                        failures.push(format!("{key}: {why}"));
                    }
                },
            }
            lines.push(line.to_string());
            keys.push(key);
        }
    }
    for key in skips.keys() {
        if !keys.contains(key) {
            failures.push(format!(
                "conformance/hosts.json: the runner `rtemis-r8-io` skips `{key}`, which is no case of its operations"
            ));
        }
    }
    let out = dir.join("../target/conformance/rtemis-r8-io");
    std::fs::create_dir_all(&out).unwrap();
    std::fs::write(out.join("report.jsonl"), lines.join("\n") + "\n").unwrap();
    assert!(failures.is_empty(), "{failures:#?}");
    assert!(passed >= 22, "{passed} cases passed");
}
