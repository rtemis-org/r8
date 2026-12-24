//! The cases of the corpus over the table that the core owns
//! (`rtemis_r8::table::owned`): each case of an operation of [`OPS`] whose
//! type is a table reads its input into an `OwnedTable` and gives, through
//! `OwnedView`, what the case expects.

use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::sync::Arc;

use rtemis_r8::abi::NA_DOUBLE_BITS;
use rtemis_r8::access::{Access, HostZone, Json, Read, column_type};
use rtemis_r8::canonical::canonical_access;
use rtemis_r8::hash::{HashOptions, content_hash};
use rtemis_r8::ir::{FieldType, TableDef, TypeDef};
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::{DocumentSet, TypeLookup};
use rtemis_r8::table::owned::{ColumnBuilder, ColumnNames, OwnedColumn, OwnedTable, OwnedView};
use rtemis_r8::validate::{RuleCache, validate_access};
use serde_json::Value;

/// The operations that read one table through `Access`.
const OPS: [&str; 7] = [
    "canonical",
    "hash",
    "filter",
    "check",
    "columns",
    "schema",
    "r8d_write",
];

/// The case of dates and date-times that a host stores as integers.
const INTEGER_DATES: &str = "r8d/write:dates-of-integers";

/// The cases whose input, or the storage that it states, the table of the core
/// does not hold, each with the reason. A case that passes, and a name of no
/// case, fail the test.
const SKIPS: [(&str, &str); 3] = [
    (
        "check/check:closed",
        "a column of an open table without its type in the document, which reads as no table",
    ),
    (
        "check/check:unread-columns",
        "a column of doubles that holds a text, and a column holds cells of one kind",
    ),
    (
        INTEGER_DATES,
        "the table of the core holds a date as an i32 and a date-time as an i64, which states no storage, so the case's dates stored as integers have no form in it",
    ),
];

/// The column of the `n` cells `cells`, of the type `ty`, or why the table of
/// the core does not hold it.
fn column<'a, A: Access<'a>>(cells: A, ty: &FieldType, n: usize) -> Result<OwnedColumn, String> {
    let ty = match ty {
        FieldType::Option { inner } => inner,
        other => other,
    };
    let kind = ColumnKind::of(ty).ok_or("a type that no column has")?;
    let mut out =
        ColumnBuilder::with_capacity(kind, n, "a column").map_err(|e| format!("{e:?}"))?;
    let mut failed = None;
    /// Adds the cells that `$each` gives to `$x`, each by `$to`, which gives
    /// `None` for one beyond the storage.
    macro_rules! put {
        ($each:ident, $x:expr, $na:expr, $to:expr) => {
            cells.$each(n, |i, r: Read<Option<_>>| {
                $x.push(match r {
                    Ok(None) => $na,
                    Ok(Some(v)) => $to(v).unwrap_or_else(|| {
                        failed.get_or_insert(format!("cell {i} is beyond the storage"));
                        $na
                    }),
                    Err(e) => {
                        failed.get_or_insert(format!("cell {i} is of another kind: {e:?}"));
                        $na
                    }
                })
            })
        };
    }
    let narrow = |v: i64| i32::try_from(v).ok().filter(|&v| v != i32::MIN);
    match &mut out {
        ColumnBuilder::Logical(x) => {
            put!(each_logical, x, i32::MIN, |v| Some(i32::from(v)));
        }
        ColumnBuilder::Integer(x) => put!(each_integer, x, i32::MIN, narrow),
        ColumnBuilder::Double(x) => put!(each_double, x, f64::from_bits(NA_DOUBLE_BITS), Some),
        ColumnBuilder::Character(x) => cells.each_character(n, |i, r| match r {
            Ok(Some(t)) => x.push(&t),
            Ok(None) => x.push_missing(),
            Err(e) => {
                failed.get_or_insert(format!("cell {i} is of another kind: {e:?}"));
            }
        }),
        ColumnBuilder::Date(x) => put!(each_date, x, i32::MIN, narrow),
        ColumnBuilder::DateTime { cells: x, zone } => {
            put!(each_datetime, x, i64::MIN, Some);
            *zone = match ty {
                FieldType::Posixct { zone, .. } => zone.as_deref().map(Arc::from),
                _ => match cells.datetime_zone() {
                    Some(HostZone::Named(z)) => Some(Arc::from(&*z)),
                    _ => None,
                },
            };
        }
        ColumnBuilder::CivilDatetime(x) => put!(each_civil_datetime, x, i64::MIN, Some),
        ColumnBuilder::Factor { codes, levels, .. } => {
            let (declared, ordered) = ty.factor_parts().expect("a factor type");
            let f = (cells.factor(declared, ordered)).map_err(|e| format!("a factor: {e:?}"))?;
            *levels = match declared {
                Some(l) => l.into(),
                None => f.levels.iter().map(|l| Box::from(&**l)).collect(),
            };
            // The place of each level that the cells state among the type's.
            let place: Vec<Option<usize>> = (f.levels.iter())
                .map(|l| levels.iter().position(|d| **d == **l))
                .collect();
            f.codes.each_in(0, f.codes.len(), |i, c| {
                let level = usize::try_from(c).ok().filter(|&c| c > 0);
                codes.push(match level.map(|c| place.get(c - 1).copied().flatten()) {
                    None => i32::MIN,
                    Some(Some(k)) => k as i32 + 1,
                    Some(None) => {
                        failed.get_or_insert(format!("cell {i} has a level that the type lacks"));
                        i32::MIN
                    }
                });
            });
        }
    }
    match failed {
        Some(why) => Err(why),
        None => out.finish(),
    }
}

/// The table `v`, of the type `ty`, as the core owns it, or why it does not.
fn owned<'a, A: Access<'a>>(
    v: A,
    ty: &QualifiedName,
    def: &TableDef,
) -> Result<OwnedTable, String> {
    let read = |e: rtemis_r8::access::Form| format!("{e:?}");
    let table = v.table(&def.columns, def.open).map_err(read)?;
    let meta = v.table_metadata(&def.columns, &table).map_err(read)?;
    let mut columns = Vec::new();
    for (i, (name, cells)) in table.columns.iter().enumerate() {
        let declared = def.columns.iter().find(|c| c.name.as_str() == name);
        let held = column_type(&meta, i, name, declared.map(|c| &c.ty), v, *cells).map_err(read)?;
        let cells = column(*cells, &held, table.rows as usize);
        columns.push(cells.map_err(|e| format!("column `{name}`: {e}"))?);
    }
    let names: ColumnNames = table.columns.iter().map(|(n, _)| &**n).collect();
    OwnedTable::new(
        Some((ty.clone(), def)),
        table.rows as usize,
        Arc::new(names),
        columns,
        Arc::new(meta.into_owned()),
    )
}

/// What differs from the case's `expect` in the outcome of `op` over `x`.
fn run(
    op: &str,
    x: &OwnedTable,
    ty: &QualifiedName,
    def: &TableDef,
    docs: &DocumentSet,
    case: &Value,
) -> Option<String> {
    let v = OwnedView::new(x);
    let expect = &case["expect"];
    let differs = |what: &str, got: String| {
        let want = expect[what].as_str();
        (want != Some(&*got)).then(|| format!("{what} {got}, expected {want:?}"))
    };
    let hash = || content_hash(v, ty, docs, &HashOptions::default());
    if op != "check" {
        let errors = validate_access(v, ty, docs, &mut RuleCache::new());
        if !errors.is_empty() {
            return Some(format!("the table is invalid: {errors:?}"));
        }
    }
    match op {
        "canonical" => differs("json", canonical_access(v, ty, docs)),
        "hash" => differs("hash", hash()),
        "filter" => super::filter_of(v, def, docs, case),
        "check" => super::check_of(v, def, docs, case),
        "columns" => super::columns_of(v, def, case),
        "schema" => super::schema_of(v, def, case),
        "r8d_write" => match rtemis_r8::r8d::write(Vec::new(), v, ty, docs) {
            Ok(b) => differs("bytes", rtemis_r8::access::base64_encode(&b))
                .or_else(|| differs("hash", hash())),
            Err(e) => Some(format!("refused as {}: {e}", e.code())),
        },
        _ => Some("an operation without a runner".into()),
    }
}

#[test]
fn the_table_of_the_core_gives_what_the_corpus_states() {
    let dir = super::corpus_dir();
    let skips = HashMap::from(SKIPS);
    let (mut seen, mut ran, mut failures) = (BTreeSet::new(), BTreeMap::new(), Vec::new());
    for path in super::suites(&dir) {
        let file = path.strip_prefix(&dir).unwrap().display().to_string();
        let suite: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
        let Some(docs) = super::suite_ir(&suite) else {
            continue;
        };
        for case in suite["cases"].as_array().unwrap() {
            let op = case["op"].as_str().unwrap();
            let Some(op) = OPS.into_iter().find(|&o| o == op) else {
                continue;
            };
            let ty = super::type_name(&case["type"]).ok().unwrap();
            let Some(TypeDef::Table(def)) = docs.find(&ty) else {
                continue;
            };
            let id = case["id"].as_str().unwrap();
            let key = format!("{}:{id}", file.trim_end_matches(".json"));
            let x = if op == "r8d_write" {
                super::host::Host::read(&case["input"]).and_then(|h| owned(h.root(), &ty, def))
            } else {
                owned(Json::new(&case["input"]), &ty, def)
            };
            let why = match x {
                Ok(x) => run(op, &x, &ty, def, &docs, case),
                Err(e) => Some(format!("the table does not hold the input: {e}")),
            };
            let why = if skips.contains_key(&*key) {
                let passes = why.is_none();
                passes.then(|| "a case of `SKIPS` passes".into())
            } else {
                *ran.entry(op).or_insert(0) += 1;
                why
            };
            failures.extend(why.map(|why| format!("{key}: {why}")));
            seen.insert(key);
        }
    }
    for (key, _) in SKIPS {
        if !seen.contains(key) {
            failures.push(format!("`SKIPS` names `{key}`, which is no case of `OPS`"));
        }
    }
    println!("the table of the core: {ran:?}, {} skipped", SKIPS.len());
    assert!(failures.is_empty(), "{failures:#?}");
    assert_eq!(ran.len(), OPS.len(), "an operation without a case: {ran:?}");
}

/// The table of the case [`INTEGER_DATES`] has the hash that the case expects,
/// and its file is that of the same input with doubles for its storage.
#[test]
fn dates_stored_as_integers_are_written_as_doubles() {
    let (file, id) = INTEGER_DATES.split_once(':').unwrap();
    let path = super::corpus_dir().join(format!("{file}.json"));
    let suite: Value = serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();
    let docs = super::suite_ir(&suite).unwrap();
    let mut cases = suite["cases"].as_array().unwrap().iter();
    let case = cases.find(|c| c["id"] == id).unwrap();
    let ty = super::type_name(&case["type"]).ok().unwrap();
    let Some(TypeDef::Table(def)) = docs.find(&ty) else {
        panic!("`{ty}` is a table");
    };
    let mut doubles = case["input"].clone();
    for at in ["/d/$date/storage", "/t/$datetime/storage"] {
        let storage = doubles.pointer_mut(at).unwrap();
        assert_eq!(storage.take(), "integers");
        *storage = "doubles".into();
    }
    let integers = super::host::Host::read(&case["input"]).unwrap();
    let doubles = super::host::Host::read(&doubles).unwrap();
    let x = owned(integers.root(), &ty, def).unwrap();
    let v = OwnedView::new(&x);
    let hash = content_hash(v, &ty, &docs, &HashOptions::default());
    assert_eq!(case["expect"]["hash"], hash);
    let written = rtemis_r8::r8d::write(Vec::new(), v, &ty, &docs).unwrap();
    let want = rtemis_r8::r8d::write(Vec::new(), doubles.root(), &ty, &docs).unwrap();
    assert_eq!(written, want);
}
