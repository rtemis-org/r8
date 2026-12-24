//! The cases of the corpus over the table that the core owns
//! (`rtemis_r8::table::owned`): each case of an operation of [`OPS`] whose
//! type is a table reads its input into an `OwnedTable` and gives, through
//! `OwnedView`, what the case expects.

use std::borrow::Cow;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::sync::Arc;

use rtemis_r8::abi::NA_DOUBLE_BITS;
use rtemis_r8::access::{Access, HostZone, Json, Read, column_type};
use rtemis_r8::canonical::canonical_access;
use rtemis_r8::diagnostic::Refusal;
use rtemis_r8::diagnostic::conversions::{Conversions, Named, Subject};
use rtemis_r8::diagnostic::tables::Taking;
use rtemis_r8::hash::{HashOptions, content_hash};
use rtemis_r8::index::{IndexFault, Positions, by_name, positions, positions_once};
use rtemis_r8::ir::build::with_na;
use rtemis_r8::ir::{ColumnDef, FieldType, Logic, TableDef, TypeDef};
use rtemis_r8::memory::{Budget, MemoryLimit, MemoryRefusal};
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::calc::{Computed, selection};
use rtemis_r8::rules::key_cells::key_columns;
use rtemis_r8::rules::{DocumentSet, TypeLookup};
use rtemis_r8::table::assign::Source;
use rtemis_r8::table::convert::convert;
use rtemis_r8::table::extract::{ExtractCall, Rows, extract, kept_columns};
use rtemis_r8::table::owned::{
    ColumnBuilder, ColumnNames, NotOwned, OwnedColumn, OwnedTable, OwnedView,
};
use rtemis_r8::table::part::units_refusal;
use rtemis_r8::table::sort::{directions, order_rows};
use rtemis_r8::table::summary::Summary;
use rtemis_r8::validate::{Change, Options, RuleCache, check_table_access, validate_access};
use serde_json::Value;

/// The operations that read a table through `Access`, and those that give
/// another.
const OPS: [&str; 22] = [
    "canonical",
    "hash",
    "filter",
    "check",
    "columns",
    "schema",
    "r8d_write",
    "join",
    "pivot",
    "unpivot",
    "calc",
    "summarize",
    "map",
    "index",
    "take",
    "select",
    "drop",
    "sort",
    "rename",
    "bind",
    "assign",
    "convert",
];

/// The case of dates and date-times that a host stores as integers.
const INTEGER_DATES: &str = "r8d/write:dates-of-integers";

/// The cases whose input, or the storage that it states, the table of the core
/// does not hold, each with the reason. A case that passes, and a name of no
/// case, fail the test.
const SKIPS: [(&str, &str); 4] = [
    (
        "check/check:closed",
        "a column of an open table without its type in the document, which reads as no table",
    ),
    (
        "check/check:unread-columns",
        "a column of doubles that holds a text, and a column holds cells of one kind",
    ),
    (
        "table/select:select-a-name-twice",
        "a refusal of R's typed argument `columns`, before the core reads the names",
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

/// The cell of `x` at `i` as the corpus writes the cells of a result: `null`
/// for a missing one, a double that is not finite as its text, a date or a
/// date-time as its canonical text, and a factor's as its label.
fn cell(x: &OwnedColumn, i: usize) -> Value {
    use rtemis_r8::canonical::{civil_datetime_text, date_text, datetime_text};
    use serde_json::json;
    let day = |v: i32| (v != i32::MIN).then(|| i64::from(v));
    let instant = |v: i64| (v != i64::MIN).then_some(v);
    match x {
        OwnedColumn::Logical(x) => json!(day(x.cells()[i]).map(|v| v == 1)),
        OwnedColumn::Integer(x) => json!(day(x[i])),
        OwnedColumn::Double(x) => match x[i] {
            v if v.to_bits() == NA_DOUBLE_BITS => Value::Null,
            v if v.is_nan() => json!("NaN"),
            f64::INFINITY => json!("Infinity"),
            f64::NEG_INFINITY => json!("-Infinity"),
            v => json!(v),
        },
        OwnedColumn::Character(x) => json!(x.get(i)),
        OwnedColumn::Date(x) => json!(day(x[i]).map(date_text)),
        OwnedColumn::DateTime(x) => json!(instant(x.cells()[i]).map(datetime_text)),
        OwnedColumn::CivilDatetime(x) => json!(instant(x[i]).map(civil_datetime_text)),
        OwnedColumn::Factor(x) => json!(day(x.codes()[i]).map(|c| &*x.levels()[c as usize - 1])),
        other => panic!("no form in the corpus: {:?}", other.kind()),
    }
}

/// What differs between the table `made` and `expect`: the names of its
/// columns in order, their cells, and, where the case states them, the types
/// that they store and the levels of its factors; or why the table is invalid,
/// as a value of `ty`, the type of the input, or as a raven.
fn made_differs(
    made: Result<OwnedTable, MemoryRefusal>,
    expect: &Value,
    ty: &QualifiedName,
    docs: &DocumentSet,
) -> Option<String> {
    let made = match made {
        Ok(x) => x,
        Err(e) => return Some(format!("the table is refused: {e:?}")),
    };
    let (view, cache) = (OwnedView::new(&made), &mut RuleCache::new());
    let keeps_type = made.type_name() == Some(ty);
    let errors = if keeps_type {
        validate_access(view, ty, docs, cache)
    } else {
        let none: &[ColumnDef] = &[];
        check_table_access(view, none, true, &[], docs, cache, Options::default()).errors
    };
    if !errors.is_empty() || expect["keeps_type"] == !keeps_type {
        return Some(format!("the table of {:?}: {errors:?}", made.type_name()));
    }
    for (i, name) in made.names().iter().enumerate() {
        let stored = made.metadata().stored_type(i).cloned();
        let default = made.columns()[i].kind().default_type();
        let want = expect["types"].get(name).filter(|_| !keeps_type);
        let named = |t: &Option<FieldType>| serde_json::json!(t.as_ref().map(super::neutral));
        if want.is_some_and(|w| *w != named(&stored) && *w != named(&stored.clone().or(default))) {
            return Some(format!("the column `{name}` stores {stored:?}"));
        }
    }
    let want = expect["columns"].as_object().unwrap();
    let names: Vec<&str> = made.names().iter().collect();
    if names != want.keys().collect::<Vec<_>>() {
        return Some(format!("the table has the columns {names:?}"));
    }
    // The document writes a whole double as either number.
    let same = |a: &Value, b: &Value| a == b || (a.is_number() && a.as_f64() == b.as_f64());
    for ((name, want), x) in want.iter().zip(made.columns()) {
        let got: Vec<Value> = (0..made.rows()).map(|i| cell(x, i)).collect();
        let want = want.as_array().unwrap();
        if got.len() != want.len() || !got.iter().zip(want).all(|(a, b)| same(a, b)) {
            return Some(format!("the column `{name}` of the table holds {got:?}"));
        }
        if let (Some(want), OwnedColumn::Factor(f)) = (expect["levels"].get(name), x)
            && *want != serde_json::json!(f.levels().iter().collect::<Vec<_>>())
        {
            return Some(format!(
                "the column `{name}` has the levels {:?}",
                f.levels()
            ));
        }
    }
    None
}

/// What differs from the rows of `x` at `rows`, those that a case of a filter
/// expects, in the table that [`OwnedTable::take()`] gives of them.
fn taken(x: &OwnedTable, rows: &Value, ty: &QualifiedName, docs: &DocumentSet) -> Option<String> {
    let rows: Vec<u32> = serde_json::from_value(rows.clone()).ok()?;
    let columns = x.names().iter().zip(x.columns()).map(|(name, c)| {
        let cells = rows.iter().map(|&i| cell(c, i as usize)).collect();
        (name.to_string(), Value::Array(cells))
    });
    let expect = serde_json::json!({ "columns": columns.collect::<serde_json::Map<_, _>>() });
    let budget = Budget::new("R8::filter", MemoryLimit::default());
    made_differs(x.take(&rows, &budget, 1), &expect, ty, docs)
}

/// The positions that the index `index` of a case asks for among `n` parts
/// named `names`, or the code of its refusal: names, whole numbers of R's
/// dialect, or a logical value for each part. A part is asked for once where
/// `once` holds.
fn positions_of(index: &Value, names: &[&str], n: usize, once: bool) -> Result<Vec<u32>, String> {
    let integers = index.get("$integer");
    let cells = integers.unwrap_or(index).as_array().unwrap();
    let code = |e: IndexFault| e.code().to_string();
    if cells.iter().any(Value::is_string) || (once && cells.is_empty()) {
        let asked: Vec<Option<&str>> = cells.iter().map(Value::as_str).collect();
        return by_name(&asked, names).map_err(code);
    }
    let whole = |v: &Value| v.as_i64().map_or(i32::MIN, |v| v as i32);
    let ints: Vec<i32> = cells
        .iter()
        .map(|v| v.as_bool().map_or_else(|| whole(v), i32::from))
        .collect();
    let numbers: Vec<f64> = cells
        .iter()
        .map(|v| v.as_f64().unwrap_or(f64::NAN))
        .collect();
    let (values, missing) = (&ints[..], i32::MIN);
    let index = if cells.iter().any(Value::is_boolean) {
        Positions::Logical { values, missing }
    } else if integers.is_some() {
        Positions::Integers { values, missing }
    } else {
        Positions::Doubles(&numbers)
    };
    match once {
        true => positions_once(index, n, |i| names[i].to_string()),
        false => positions(index, n),
    }
    .map_err(code)
}

/// The rows, `None` for every row, and the columns that `op`, an index, a take,
/// a select, a drop, or a sort, asks for of `x`, or the code of its refusal.
#[allow(clippy::type_complexity)]
fn asked(
    op: &str,
    x: &OwnedTable,
    def: &TableDef,
    options: &Value,
) -> Result<(Option<Vec<u32>>, Vec<usize>), String> {
    let names: Vec<&str> = x.names().iter().collect();
    let every = || (0..names.len()).collect::<Vec<usize>>();
    let columns = |index: &Value| -> Result<Vec<usize>, String> {
        let at = positions_of(index, &names, names.len(), true)?;
        Ok(at.into_iter().map(|i| i as usize).collect())
    };
    let given = &options["columns"];
    match op {
        "index" => {
            let rows = options.get("i");
            let rows = rows.map(|i| positions_of(i, &names, x.rows(), false));
            let at = options.get("j").map_or_else(|| Ok(every()), columns);
            Ok((rows.transpose()?, at?))
        }
        "take" => {
            let rows = serde_json::from_value(options["rows"].clone()).unwrap();
            let at = match given.get("positions") {
                Some(p) => serde_json::from_value(p.clone()).unwrap(),
                None => columns(&given["names"])?,
            };
            Ok((Some(rows), at))
        }
        "sort" => {
            let strings = |k: &str| -> Vec<&str> {
                let names = options[k].as_array().into_iter().flatten();
                names.map(|v| v.as_str().unwrap()).collect()
            };
            let by = strings("by");
            columns(&serde_json::json!(by))?;
            let down = directions(&by, &strings("descending"));
            let down = down.map_err(|e| e.code().to_string())?;
            let keys = key_columns(OwnedView::new(x), def, &by).unwrap();
            Ok((Some(order_rows(&keys, &down, 1)), every()))
        }
        _ => {
            let at = match given.get("each") {
                Some(each) => {
                    // The rule form lists each argument's name before its values.
                    let each = each.as_object().unwrap().iter();
                    let each: Vec<Value> = each
                        .flat_map(|(k, v)| [k.clone().into(), v.clone()])
                        .collect();
                    let each = serde_json::json!({ "each": each });
                    let each: Logic = serde_json::from_value(each).unwrap();
                    selection(OwnedView::new(x), def, &each).unwrap().0
                }
                None => columns(&given["names"])?,
            };
            let drop = op == "drop";
            Ok((
                None,
                if drop {
                    kept_columns(&at, names.len())
                } else {
                    at
                },
            ))
        }
    }
}

/// What differs from the case's `expect` in the table that the core makes for
/// `op`, an index, a take, a select, a drop, or a sort of `x`: the code of a
/// refusal, or the codes of the messages, and the type and the hash of the
/// value, which every cell, type, fact, and rule enters.
fn extracted_differs(
    op: &str,
    x: &OwnedTable,
    ty: &QualifiedName,
    def: &TableDef,
    docs: &DocumentSet,
    case: &Value,
) -> Option<String> {
    let expect = &case["expect"];
    let refused = |code: &str| {
        let want = &expect["refused"]["code"];
        (want != code).then(|| format!("refused with `{code}`, expected {expect}"))
    };
    let (rows, columns) = match asked(op, x, def, &case["options"]) {
        Ok(a) => a,
        Err(code) => return refused(&code),
    };
    let (rows, call) = match (op, &rows) {
        ("select", _) => (Rows::Every, ExtractCall::Select),
        ("drop", _) => (Rows::Every, ExtractCall::Drop),
        ("sort", Some(rows)) => (Rows::Once(rows), ExtractCall::Sort),
        (_, Some(rows)) => (Rows::At(rows), ExtractCall::Index),
        (_, None) => (Rows::Every, ExtractCall::Index),
    };
    let e = extract(
        def,
        ty,
        docs,
        x.metadata(),
        &|name| x.names().find(name).first(),
        &|i| Cow::Owned(x.names().get(i).to_string()),
        &columns,
        rows,
        call,
    )
    .unwrap();
    let dropped = e.rules_dropped.as_ref().and_then(|d| d.record(&RSyntax));
    let changed = e.type_changed.as_ref().map(|c| c.record(&RSyntax));
    let codes = [dropped, changed].into_iter().flatten().map(|d| d.code);
    let codes: Vec<String> = codes.map(|c| c.to_string()).collect();
    let want = expect["messages"].as_array().into_iter().flatten();
    if !want
        .clone()
        .map(|m| m["code"].as_str())
        .eq(codes.iter().map(|c| Some(&**c)))
    {
        return Some(format!("the messages {codes:?}, expected {expect}"));
    }
    let checks_unique = e.checks_unique;
    let budget = Budget::new(call.function(), MemoryLimit::default());
    let made = OwnedTable::from_extract(x, def, e, rows, &budget, 1).unwrap();
    if checks_unique {
        return refused("value_problems").or_else(|| {
            let errors = validate_access(OwnedView::new(&made), ty, docs, &mut RuleCache::new());
            errors
                .is_empty()
                .then(|| "a repeated value is valid".into())
        });
    }
    value_differs(&made, docs, expect)
}

/// What differs from the messages of the case's `expect` in the message that a
/// host words from the changes of storage `changes` of a table of the type `ty`.
fn conversions_differ(ty: &QualifiedName, changes: Vec<Change>, expect: &Value) -> Option<String> {
    let mut made = Conversions::default();
    made.add(Subject::given_values(Named::Type(ty.to_string())), changes);
    let got: Vec<Value> = (made.record(&RSyntax, false).iter())
        .map(|d| {
            serde_json::json!({
                "code": d.code, "headline": d.headline, "detail": d.detail, "suggestions": [],
            })
        })
        .collect();
    let want = expect["messages"].as_array().into_iter().flatten();
    (!want.eq(&got)).then(|| format!("the messages {got:?}, expected {expect}"))
}

/// What differs between the table `made` and the value that `expect` states, by
/// its type, its errors, its hash, and the zones that the case states.
fn value_differs(made: &OwnedTable, docs: &DocumentSet, expect: &Value) -> Option<String> {
    let (view, ty) = (OwnedView::new(made), made.type_name().unwrap());
    let errors = validate_access(view, ty, docs, &mut RuleCache::new());
    let hash = content_hash(view, ty, docs, &HashOptions::default());
    let want = &expect["value"];
    let zones = made.names().iter().zip(made.columns()).all(|(name, c)| {
        let want = want["zones"].get(name);
        want.is_none_or(|z| matches!(c, OwnedColumn::DateTime(t) if t.zone() == z.as_str()))
    });
    let same = zones && want["type"] == ty.to_string() && want["hash"] == hash;
    (!same || !errors.is_empty()).then(|| format!("{ty} {hash} {errors:?}, expected {expect}"))
}

/// The column of the one cell `fill`, of the type of the value column `of`
/// where it is a factor or a text of a date or a date-time, and of its own kind
/// otherwise.
fn fill_column(fill: &Value, of: Option<&FieldType>) -> Result<OwnedColumn, String> {
    let own = match fill {
        Value::String(_) => serde_json::json!({"kind": "character"}),
        Value::Number(n) if n.is_i64() => serde_json::json!({"kind": "integer"}),
        Value::Number(_) => serde_json::json!({"kind": "double"}),
        Value::Object(_) => return column(Json::new(fill), of.ok_or("a value column")?, 1),
        _ => serde_json::json!({"kind": "logical"}),
    };
    let own: FieldType = serde_json::from_value(own).unwrap();
    let ty = match of.and_then(ColumnKind::of) {
        Some(ColumnKind::Date | ColumnKind::DateTime | ColumnKind::CivilDatetime) => of.unwrap(),
        _ => &own,
    };
    let cells = serde_json::json!([fill]);
    column(Json::new(&cells), ty, 1)
}

/// What differs from the case's `expect` in the outcome of `op`, a join, a
/// pivot, or an unpivot, over the tables of the case as the core owns them,
/// and in the table that the core makes of the result.
fn run_made(
    op: &str,
    ty: &QualifiedName,
    def: &TableDef,
    docs: &DocumentSet,
    case: &Value,
) -> Result<Option<String>, String> {
    let (input, options, expect) = (&case["input"], &case["options"], &case["expect"]);
    if op == "join" {
        let ty_y = super::type_name(&options["type_y"]).ok().unwrap();
        let Some(TypeDef::Table(def_y)) = docs.find(&ty_y) else {
            return Err(format!("`{ty_y}` is no table"));
        };
        let x = owned(Json::new(&input["x"]), ty, def)?;
        let y = owned(Json::new(&input["y"]), &ty_y, def_y)?;
        let (xa, ya) = (OwnedView::new(&x), OwnedView::new(&y));
        return Ok(super::join_of(
            xa,
            ya,
            (ty, def),
            (&ty_y, def_y),
            docs,
            case,
            |j, call| {
                let budget = Budget::new("R8::join", call.memory_limit);
                let made = OwnedTable::from_join(&x, def, &y, j, &budget, 1);
                made_differs(made, expect, ty, docs)
            },
        ));
    }
    let x = owned(Json::new(input), ty, def)?;
    if op == "rename" {
        return Ok(super::run_rename(Some(docs), case, |r, from, to| {
            let budget = Budget::new("R8::rename", MemoryLimit::default());
            match OwnedTable::from_rename(&x, def, r, from, to, &budget) {
                Ok((made, changes)) => conversions_differ(ty, changes, expect)
                    .or_else(|| value_differs(&made, docs, expect)),
                Err(why) => Some(format!("{why:?}")),
            }
        }));
    }
    let v = OwnedView::new(&x);
    if matches!(op, "calc" | "summarize" | "map") {
        let made =
            |s: Summary<'_>, first: &[u32], c: Vec<Computed>, types: &[Option<FieldType>]| {
                // The case states the cells of the keys and of the columns apart.
                let mut columns = serde_json::Map::new();
                for part in ["keys", "columns"] {
                    for (name, c) in expect[part].as_object().into_iter().flatten() {
                        columns.insert(name.clone(), c["cells"].clone());
                    }
                }
                let expect = serde_json::json!({ "columns": columns, "types": expect["types"] });
                let names = s.computed_columns().iter().map(|c| c.name);
                let columns = c.into_iter().zip(names).zip(types);
                let columns =
                    columns.map(|((c, n), t)| OwnedColumn::from_computed(c, n, t.as_ref(), false));
                let columns = columns.collect::<Result<_, _>>().unwrap();
                let budget = Budget::new("R8::summarize", MemoryLimit::default());
                let made = OwnedTable::from_summary(&x, s, first, columns, &budget, 1);
                made_differs(made, &expect, ty, docs)
            };
        return Ok(super::calc_of(op, v, def, docs, case, made));
    }
    if op == "unpivot" {
        return Ok(super::unpivot_of(v, ty, def, docs, case, |long, call| {
            let budget = Budget::new("R8::unpivot", call.memory_limit);
            let made = OwnedTable::from_unpivot(&x, long, &budget, 1);
            made_differs(made, expect, ty, docs)
        }));
    }
    let value = options["values_from"][0].as_str();
    let value = value.and_then(|n| def.columns.iter().find(|c| c.name.as_str() == n));
    let fill = options
        .get("fill")
        .map(|f| fill_column(f, value.map(|c| &c.ty)));
    let fill = fill.transpose()?;
    let filled = fill.as_ref().map(|f| OwnedView::of_cell(f, 0));
    Ok(super::pivot_of(
        v,
        filled,
        ty,
        def,
        docs,
        case,
        |p, call, over, none| {
            // A cell that no row gives takes the optional form of the type.
            let columns = |c: Vec<Computed>, absent: bool| -> Vec<OwnedColumn> {
                let entries = call.aggregates.unwrap_or_default();
                let made = c.into_iter().zip(entries).map(|(c, e)| {
                    let ty = e.ty.map(|t| with_na(t.clone(), absent));
                    OwnedColumn::from_computed(c, e.name, ty.as_ref(), false)
                });
                made.collect::<Result<_, _>>().unwrap()
            };
            let (over, none) = (columns(over, false), columns(none, true));
            let budget = Budget::new("R8::pivot", call.memory_limit);
            let made = OwnedTable::from_pivot(&x, p, &over, &none, fill.as_ref(), &budget, 1);
            made_differs(made, expect, ty, docs)
        },
    ))
}

/// What differs from the case's `expect` in the table that a bind of the tables
/// of `case` gives, or in the code of its refusal; the runner over JSON compares
/// the record of a refusal.
fn run_bind(docs: &DocumentSet, case: &Value) -> Result<Option<String>, String> {
    let (mut tables, mut first) = (Vec::new(), None);
    for t in case["input"].as_array().unwrap() {
        let ty = super::type_name(&t["type"]).ok().unwrap();
        let Some(TypeDef::Table(def)) = docs.find(&ty) else {
            return Err(format!("`{ty}` is no table"));
        };
        let document = &t["document"];
        tables.push(match case.get("requires") {
            Some(_) => owned(super::host::Host::read(document)?.root(), &ty, def)?,
            None => owned(Json::new(document), &ty, def)?,
        });
        first.get_or_insert(def);
    }
    let (tables, def) = (tables.iter().collect::<Vec<_>>(), first.unwrap());
    let expect = &case["expect"];
    let budget = Budget::new("R8::bind", MemoryLimit::default());
    let code = match OwnedTable::from_bind(&tables, def, &budget, 1, &RSyntax) {
        Ok(made) if expect["refused"].is_null() => return Ok(value_differs(&made, docs, expect)),
        Ok(_) => "no refusal".to_string(),
        Err(NotOwned::Refused(r)) => r.code().to_string(),
        Err(NotOwned::Invalid(_)) => "value_problems".to_string(),
        Err(why) => format!("{why:?}"),
    };
    let same = expect["refused"]["code"] == *code;
    Ok((!same).then(|| format!("{code}, expected {expect}")))
}

/// What differs from the case's `expect` in the table that a conversion of the
/// input to the type `options.to` gives, in the code of its message, or in the
/// code of its refusal.
fn run_convert(
    ty: &QualifiedName,
    def: &TableDef,
    docs: &DocumentSet,
    case: &Value,
) -> Result<Option<String>, String> {
    let x = owned(Json::new(&case["input"]), ty, def)?;
    let to = super::type_name(&case["options"]["to"]).ok().unwrap();
    let Some(TypeDef::Table(to_def)) = docs.find(&to) else {
        return Err(format!("`{to}` is no table"));
    };
    let (expect, meta) = (&case["expect"], x.metadata());
    let names: Vec<&str> = x.names().iter().collect();
    let refused = |code: &str| {
        let want = &expect["refused"]["code"];
        (want != code).then(|| format!("refused with `{code}`, expected {expect}"))
    };
    let unit = |i: usize| meta.facts(i).and_then(|f| f.unit.as_deref());
    let units = names.iter().enumerate().map(|(i, n)| (*n, unit(i)));
    let taking = |_| Taking::Converted { declared: false };
    if let Some(r) = units_refusal(units, &to_def.columns, &to, taking) {
        return Ok(refused(&r.code()));
    }
    let (view, declared) = (OwnedView::new(&x), |n: &str| {
        let mut columns = def.columns.iter();
        columns.find(|c| c.name.as_str() == n).map(|c| &c.ty)
    });
    let held = |i: usize| {
        let cells = view.table(&def.columns, def.open).ok()?.columns[i].1;
        column_type(meta, i, names[i], declared(names[i]), view, cells).ok()
    };
    let c = convert(def, meta, &names, &held, to_def, &to.to_string());
    let codes: Vec<Value> = (c.replaced.record(&RSyntax).iter())
        .map(|d| d.code.to_string().into())
        .collect();
    let want = expect["messages"].as_array().into_iter().flatten();
    let budget = Budget::new("R8::convert", MemoryLimit::default());
    Ok(
        match OwnedTable::from_convert(&x, c, &to, to_def, &budget) {
            Ok(_) if !want.map(|m| &m["code"]).eq(codes.iter()) => {
                Some(format!("the messages {codes:?}, expected {expect}"))
            }
            Ok((made, _)) => value_differs(&made, docs, expect),
            Err(NotOwned::Invalid(_)) => refused("value_problems"),
            Err(why) => Some(format!("{why:?}")),
        },
    )
}

/// One cell of the type `ty`, as a document writes it. A case of an assign
/// states the types of its columns alone.
fn one_cell(ty: &FieldType) -> Result<OwnedColumn, String> {
    let kind = ColumnKind::of(ty).ok_or("a type that no column has")?;
    let level = || {
        ty.factor_parts()
            .and_then(|(l, _)| Some(l?.first()?.to_string()))
    };
    let cell = match kind {
        ColumnKind::Logical => Value::from(true),
        ColumnKind::Integer | ColumnKind::Double => Value::from(1),
        ColumnKind::Date => Value::from("2026-01-02"),
        ColumnKind::Character => Value::from("a"),
        ColumnKind::Factor { .. } => level().into(),
        other => return Err(format!("no cell of {}", other.noun())),
    };
    let cells = Value::Array(vec![cell]);
    column(Json::new(&cells), ty, 1)
}

/// What differs from the description of the case's assign in the table that
/// [`OwnedTable::from_assign()`] makes of it.
fn run_assign(
    ty: &QualifiedName,
    def: &TableDef,
    docs: &DocumentSet,
    case: &Value,
) -> Result<Option<String>, String> {
    let read = |v: &Value| serde_json::from_value::<FieldType>(v.clone()).ok();
    let name = |v: &'_ Value| v["name"].as_str().unwrap().to_string();
    let columns = case["input"]["columns"].as_array().unwrap();
    let names: Vec<String> = columns.iter().map(name).collect();
    Ok(super::run_assign(Some(docs), case, |held, meta, a| {
        let made = || -> Result<Option<String>, String> {
            let cells = held.iter().map(one_cell).collect::<Result<_, _>>()?;
            let held_names = Arc::new(names.iter().map(String::as_str).collect::<ColumnNames>());
            let of = Some((ty.clone(), def));
            let x = OwnedTable::new(of, 1, held_names, cells, Arc::new(meta.clone()))?;
            // The type of a given column's vector: the one that the case states
            // or infers, or else that of the column that it writes.
            let mut given = Vec::new();
            for g in case["input"]["given"].as_array().unwrap() {
                let n = name(g);
                let declared = def.columns.iter().find(|c| c.name.as_str() == n);
                let own = names.iter().position(|m| *m == n).map(|i| held[i].clone());
                let ty = ["stated_type", "inferred_type", "computed_type"];
                let ty = ty.iter().find_map(|k| read(&g[*k])).or(own);
                let ty = ty.or_else(|| declared.map(|c| c.ty.clone()));
                given.push((n, one_cell(&ty.ok_or("a given column without a type")?)?));
            }
            let given: Vec<_> = given.iter().map(|(n, c)| (&**n, c.clone())).collect();
            let want: Vec<(&str, &OwnedColumn)> = (a.columns.iter())
                .map(|s| match *s {
                    Source::X(i) => (x.names().get(i), &x.columns()[i]),
                    Source::Given(j) => (given[j].0, &given[j].1),
                })
                .collect();
            let (meta, keeps) = (a.meta.clone().into_owned(), a.keeps_identity);
            let budget = Budget::new("R8::set", MemoryLimit::default());
            let (made, changes) = OwnedTable::from_assign(&x, def, a, &given, &budget)
                .map_err(|why| format!("{why:?}"))?;
            let got: Vec<_> = made.names().iter().zip(made.columns()).collect();
            let shares = Arc::ptr_eq(made.metadata(), x.metadata());
            let same = got == want && **made.metadata() == meta && shares == keeps;
            Ok((!same || !changes.is_empty()).then(|| format!("{made:?}, {changes:?}")))
        };
        made().unwrap_or_else(Some)
    }))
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
        "index" | "take" | "select" | "drop" | "sort" => {
            extracted_differs(op, x, ty, def, docs, case)
        }
        "canonical" => differs("json", canonical_access(v, ty, docs)),
        "hash" => differs("hash", hash()),
        "filter" => {
            super::filter_of(v, def, docs, case).or_else(|| taken(x, &expect["rows"], ty, docs))
        }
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
            // A bind names the type of each table of its input.
            let ty = match op {
                "bind" => &case["input"][0]["type"],
                _ => &case["type"],
            };
            let ty = super::type_name(ty).ok().unwrap();
            let Some(TypeDef::Table(def)) = docs.find(&ty) else {
                continue;
            };
            let id = case["id"].as_str().unwrap();
            let key = format!("{}:{id}", file.trim_end_matches(".json"));
            let x = match op {
                "bind" => run_bind(&docs, case),
                "assign" => run_assign(&ty, def, &docs, case),
                "convert" => run_convert(&ty, def, &docs, case),
                "join" | "pivot" | "unpivot" | "calc" | "summarize" | "map" | "rename" => {
                    run_made(op, &ty, def, &docs, case)
                }
                // An input in a host's form, such as cells with their zone.
                _ if op == "r8d_write" || case.get("requires").is_some() => {
                    super::host::Host::read(&case["input"])
                        .and_then(|h| owned(h.root(), &ty, def))
                        .map(|x| run(op, &x, &ty, def, &docs, case))
                }
                _ => owned(Json::new(&case["input"]), &ty, def)
                    .map(|x| run(op, &x, &ty, def, &docs, case)),
            };
            let why = match x {
                Ok(why) => why,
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
