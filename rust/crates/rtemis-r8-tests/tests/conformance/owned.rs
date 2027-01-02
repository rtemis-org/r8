//! The cases of the corpus over the table that the core owns
//! (`rtemis_r8::table::owned`): each case of an operation of the runner [`RUNNER`]
//! whose type is a table reads its input into a `Table` and gives, through
//! `OwnedView`, what the case expects.

use std::collections::BTreeMap;
use std::sync::Arc;

use rtemis_r8::Error;
use rtemis_r8::abi::NA_DOUBLE_BITS;
use rtemis_r8::access::{Access, Json, base64_decode, column_type};
use rtemis_r8::assertion::{AssertedCondition, NotTested, check_conditions};
use rtemis_r8::canonical::canonical_access;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::calculation_nan::NanSubject;
use rtemis_r8::diagnostic::conversions::{Conversions, Named, Subject};
use rtemis_r8::diagnostic::tables::select_items_problem;
use rtemis_r8::hash::{HashOptions, SensitiveMode, content_hash};
use rtemis_r8::index::{IndexFault, Positions, by_name, positions, positions_once};
use rtemis_r8::ir::build::call;
use rtemis_r8::ir::{
    ColumnDef, FieldType, IrDocument, Logic, Operator, RuleDef, TableDef, TypeDef,
};
use rtemis_r8::memory::MemoryLimit;
use rtemis_r8::metadata::{ColumnKind, TableMetadata};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::r8d::Reader;
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::rules::calc::{Naming, NotComputed, expand, selection, selection_of_items};
use rtemis_r8::rules::each::{Expanded as Column, SelectItem};
use rtemis_r8::table::correlation::Coefficient;
use rtemis_r8::table::owned::{
    Assignment, Classes, ColumnDistribution, ColumnNames, ConvertOptions, Group, Notes,
    OwnedColumn, OwnedView, SampleGroups, Settings, Table, TableError, Values,
};
use rtemis_r8::table::reshape::Aggregate;
use rtemis_r8::validate::{
    Change, Options, RuleCache, ValueError, check_table_access, validate_access,
};
use serde_json::Value;

/// The options of a hash that reads sensitive content as any other.
fn whole() -> HashOptions<'static> {
    HashOptions {
        sensitive: SensitiveMode::Include,
        ..HashOptions::default()
    }
}

/// The runner of this file in `conformance/hosts.json`, a case of whose `skips` that
/// passes fails the test. A case of `assign` describes an assignment without its
/// cells, which the runner over JSON reads.
const RUNNER: &str = "rtemis-r8-table";

/// The case of dates and date-times that a host stores as integers.
const INTEGER_DATES: &str = "r8d/write:dates-of-integers";

/// The column of the `n` cells `cells`, of the type `ty`, or why the table of
/// the core does not hold it.
fn column<'a, A: Access<'a>>(cells: A, ty: &FieldType, n: usize) -> Result<OwnedColumn, String> {
    OwnedColumn::from_access(cells, ty, n).map_err(|e| format!("{e:?}"))
}

thread_local! {
    /// Whether [`owned()`] gives each column of texts in codes.
    static CODED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// The `.r8d` file of the result table of the case that runs.
    static FILE: std::cell::RefCell<std::path::PathBuf> = std::cell::RefCell::default();
}

/// The table of [`read()`], its texts in the storage that [`CODED`] states.
fn owned<'a, A: Access<'a>>(v: A, ty: &QualifiedName, docs: &Snapshot) -> Result<Table, String> {
    let x = read(v, ty, docs)?;
    match CODED.get() {
        true => Ok(x.to_codes().unwrap()),
        false => Ok(x),
    }
}

/// The table `v`, of the type `ty`, as the core owns it, or why it does not. An
/// invalid one is held as the parts of a table, so that a case of a check reads it.
fn read<'a, A: Access<'a>>(v: A, ty: &QualifiedName, docs: &Snapshot) -> Result<Table, String> {
    let read = |e: rtemis_r8::access::Form| format!("{e:?}");
    let invalid = match Table::from_access(v, ty, docs, Options::default()) {
        Ok((x, _)) => return Ok(x),
        Err(why) => match why.into() {
            TableError::Invalid(e) => e,
            why => return Err(format!("{why:?}")),
        },
    };
    let Some(TypeDef::Table(def)) = docs.find(ty) else {
        return Err(format!("`{ty}` is no table"));
    };
    let table = v.table(&def.columns, def.open).map_err(read)?;
    let meta = v.table_metadata(&def.columns, &table).map_err(read)?;
    let mut columns = Vec::new();
    let mut held = TableMetadata::builder(table.columns.len());
    for (i, (name, cells)) in table.columns.iter().enumerate() {
        let declared = def.columns.iter().find(|c| c.name.as_str() == name);
        let ty = column_type(&meta, i, name, declared.map(|c| &c.ty), v, *cells).map_err(read)?;
        let cells = column(*cells, &ty, table.rows as usize);
        columns.push(cells.map_err(|e| format!("column `{name}`: {e}"))?);
        let facts = meta.facts(i).cloned().unwrap_or_default();
        held.push(declared.is_none().then(|| ty.into_owned()), facts);
    }
    let names = Arc::new(
        table
            .columns
            .iter()
            .map(|(n, _)| &**n)
            .collect::<ColumnNames>(),
    );
    let held = Arc::new(held.finish().with_rules(meta.rules().to_vec()));
    let x = Table::of_parts(table.rows as usize, names, columns, held);
    let x = x.map_err(|e| format!("{e:?}"))?;
    // A document without its `$order` is the one invalid form of a valid table.
    if let Ok((x, _)) = Table::from_access(OwnedView::new(&x), ty, docs, Options::default()) {
        return Ok(x);
    }
    let found = validate_access(OwnedView::new(&x), ty, docs, &mut RuleCache::new());
    // The order of the extra columns is a member of a document, `$order`, which
    // a table holds as its own order.
    let codes = |e: &[ValueError]| {
        let e = e.iter().filter(|e| e.code != "column_order");
        e.map(|e| (e.path.clone(), e.code)).collect::<Vec<_>>()
    };
    match codes(&found) == codes(&invalid) {
        true => Ok(x),
        false => Err(format!("{found:?} of the table, {invalid:?} of the value")),
    }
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

/// Whether `why` is the refusal that `expect` states: its code, or the column
/// of an expression without a value, in a row or over no rows, or of a key or a
/// typed function that fails.
fn refused_as(refused: &Error, expect: &Value) -> bool {
    let TableError::NotComputed {
        columns,
        why,
        no_rows,
        ..
    } = refused.why()
    else {
        return expect["refused"] == refused.code();
    };
    match &**why {
        NotComputed::Row { at, .. } => {
            let (entry, row) = (&expect["no_value"], &expect["row_error"]);
            (entry["entry"] == columns[*at] && entry["no_rows"] == *no_rows)
                || row["column"] == columns[*at]
        }
        NotComputed::Key(_) => expect.get("key_error").is_some(),
        NotComputed::Call { .. } => expect.get("call_error").is_some(),
        _ => false,
    }
}

/// What differs between `made`, the table of a call or its refusal, and `expect`:
/// the names of its columns in order, their cells, and, where the case states them,
/// the types that they store, the levels of its factors, and the messages of a
/// join; or why the table is invalid, as a value of `ty`, the type of the input, or
/// as a raven.
fn made_differs(
    made: Result<(Table, Notes), Error>,
    expect: &Value,
    ty: &QualifiedName,
    docs: &Snapshot,
) -> Option<String> {
    let (made, notes) = match made {
        Ok(x) if expect["columns"].is_object() => x,
        Ok(_) => return Some(format!("no refusal, expected {expect}")),
        Err(e) if refused_as(&e, expect) => return None,
        Err(e) => return Some(format!("the table is refused: {e:?}, expected {expect}")),
    };
    if let Some(differs) = super::nan_differs(&notes, expect) {
        return Some(differs);
    }
    if let Some(want) = expect["messages"].as_array() {
        let codes = [
            notes.default_keys.map(|_| "join_by_default"),
            notes.endpoints_missing.map(|_| "join_endpoints_missing"),
            notes.sort_memory.map(|_| "join_sort_memory"),
            notes.join_rules.map(|_| "join_rules"),
            notes.join_types.map(|_| "join_types"),
            notes.type_changed.map(|_| "type_changed"),
            notes.memory_share.map(|_| "memory_share"),
        ];
        let codes: Vec<&str> = codes.into_iter().flatten().collect();
        if *want != codes {
            return Some(format!("the messages {codes:?}, expected {want:?}"));
        }
    }
    let dropped = notes.unique_not_kept.map(|u| u.columns);
    if dropped != serde_json::from_value(expect["unique_not_kept"].clone()).unwrap() {
        return Some(format!("the unique columns {dropped:?} are named"));
    }
    let marked = super::marked_unique(made.metadata(), made.names().iter());
    if expect.get("unique").is_some_and(|want| *want != marked) {
        return Some(format!("the unique columns {marked}"));
    }
    let (view, cache) = (OwnedView::new(&made), &mut RuleCache::new());
    let keeps_type = made.type_name() == ty;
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

/// What differs in the assertion of the condition of a case of a filter over `x`: it holds
/// in the rows that the filter keeps, and it has no value in the rows that refuse the
/// filter, and in those of `assertion_errors`, where an operation gives `NaN`.
fn assertion_differs(x: &Table, docs: &Snapshot, rule: &Logic, expect: &Value) -> Option<String> {
    let condition = AssertedCondition {
        rule: RuleDef {
            id: None,
            description: None,
            invariant: rule.clone(),
            when: None,
            inherited_from: None,
        },
        written: None,
    };
    let own = match docs.find(x.type_name()) {
        Some(TypeDef::Table(def)) => Some(&def.columns[..]),
        _ => None,
    };
    let made = check_conditions(OwnedView::new(x), own, &[condition], docs);
    let tally = match (made, expect.get("errors")) {
        (Err(NotTested::Condition(..)), Some(_)) => return None,
        (Ok(tested), None) => tested.tallies.into_iter().next()?,
        (made, _) => return Some(format!("the assertion gives {made:?}, expected {expect}")),
    };
    let holds = tally.checked - tally.failed - tally.missing - tally.errors;
    let same = match expect["rows"].as_array() {
        // A condition of whole columns is read once, for every row.
        Some(rows) if !tally.is_of_rows => (holds == 1) == !rows.is_empty() || x.rows() == 0,
        Some(rows) => {
            let nan = expect["assertion_errors"].as_u64().unwrap_or(0);
            tally.errors == nan && holds == rows.len() as u64
        }
        None if !tally.is_of_rows => tally.errors == 1,
        None => expect["row_error"]["count"] == tally.errors,
    };
    (!same).then(|| format!("the assertion gives {tally:?}, expected {expect}"))
}

/// What differs from the rows of `x` that a case of a filter expects in the table
/// that [`Table::filter()`] gives, where the case expects rows.
fn filtered(x: &Table, docs: &Snapshot, case: &Value) -> Option<String> {
    let rows: Option<Vec<usize>> = serde_json::from_value(case["expect"]["rows"].clone()).ok();
    let rule = Logic::from_value(&case["options"]["rule"]).unwrap();
    if let Some(differs) = assertion_differs(x, docs, &rule, &case["expect"]) {
        return Some(differs);
    }
    let settings = Settings::default();
    let made = match (x.filter(&rule, &settings), &case["expect"]["undecided"]) {
        (made, Value::Null) => made,
        (Err(e), _) if e.code() == "condition_missing" => {
            let decided = vec![rule.clone(), Logic::Bool(false)];
            x.filter(&call(Operator::Coalesce, decided), &settings)
        }
        (made, _) => return Some(format!("{made:?}, expected a refusal")),
    };
    let (made, rows) = match (made, rows) {
        (Err(e), None) if matches!(e.why(), TableError::NotChosen(_)) => return None,
        (Ok((made, _)), Some(rows)) => (made, rows),
        (made, rows) => return Some(format!("{made:?}, expected the rows {rows:?}")),
    };
    let same = |(a, b): (&OwnedColumn, &OwnedColumn)| {
        let at = |(k, &i): (usize, &usize)| cell(a, k) == cell(b, i);
        a.len() == rows.len() && rows.iter().enumerate().all(at)
    };
    let same = made.rows() == rows.len() && made.columns().iter().zip(x.columns()).all(same);
    if !same || made.type_name() != x.type_name() {
        return Some(format!("{made:?}, expected the rows {rows:?}"));
    }
    let ty = made.type_name();
    let errors = validate_access(OwnedView::new(&made), ty, docs, &mut RuleCache::new());
    (!errors.is_empty()).then(|| format!("the result is invalid: {errors:?}"))
}

/// What differs from the case's `expect` in the rows that `op` finds in `x`, those at the
/// extremes of columns or those of a sample: their positions, or the refusal.
fn positions_differ(op: &str, x: &Table, case: &Value) -> Option<String> {
    let (options, expect) = (&case["options"], &case["expect"]);
    let strings =
        |of: &Value| -> Vec<String> { serde_json::from_value(of.clone()).unwrap_or_default() };
    let (columns, by) = (strings(&options["columns"]), strings(&options["by"]));
    let columns: Vec<&str> = columns.iter().map(|n| &**n).collect();
    let by: Vec<&str> = by.iter().map(|n| &**n).collect();
    let among: Option<Vec<u32>> = serde_json::from_value(options["among"].clone()).unwrap();
    let (among, settings) = (among.as_deref(), Settings::default());
    let number = |of: &str| options[of].as_u64().unwrap_or(0);
    let made = match op {
        "rows_sampled" => {
            let (n, at_least) = (number("n") as usize, number("at_least") as usize);
            let groups = (!by.is_empty()).then_some(SampleGroups { by: &by, at_least });
            x.rows_sampled(n, number("seed"), among, groups, &settings)
        }
        _ => x.rows_at_extremes(&columns, &by, among, &settings),
    };
    match made {
        Ok(rows) => (expect["rows"] != serde_json::json!(rows))
            .then(|| format!("the rows {rows:?}, expected {expect}")),
        Err(e) => refused_differs(refused(e, options), expect),
    }
}

/// What differs from the case's `expect` in the counts of the columns of `x`, of every
/// row and of the rows `among`, or in the refusal.
fn distributions_differ(x: &Table, case: &Value) -> Option<String> {
    let (options, expect) = (&case["options"], &case["expect"]);
    let columns: Option<Vec<String>> = serde_json::from_value(options["columns"].clone()).unwrap();
    let columns: Option<Vec<&str>> = (columns.as_ref()).map(|c| c.iter().map(|n| &**n).collect());
    let among: Option<Vec<u32>> = serde_json::from_value(options["among"].clone()).unwrap();
    let made = x.distributions(columns.as_deref(), among.as_deref(), &Settings::default());
    let made = match made {
        Ok(made) => made,
        Err(e) => return refused_differs(refused(e, options), expect),
    };
    let group = |g: &Group| {
        let mut of = serde_json::json!({"rows": g.rows, "missing": g.missing, "counts": g.counts});
        let others = [
            ("nan", g.nan),
            ("negative_infinite", g.negative_infinite),
            ("positive_infinite", g.positive_infinite),
        ];
        for (name, count) in others.into_iter().filter(|(_, count)| *count > 0) {
            of[name] = count.into();
        }
        of
    };
    let column = |c: &ColumnDistribution| {
        let mut d = c.counts.clone().unwrap();
        if let Some(most) = options["most_levels"].as_u64() {
            d = d.with_most_levels(most as usize);
        }
        let mut of = serde_json::json!({"name": c.name, "every_row": group(&d.every_row)});
        match &d.classes {
            Classes::Bins(bins) => {
                let edges =
                    || (bins.iter().take(1).map(|b| &b.lower)).chain(bins.iter().map(|b| &b.upper));
                of["edges"] = edges().map(|e| e.text.clone()).collect();
                of["values"] = edges().map(|e| e.value as i64).collect();
                of["labels"] = bins.iter().map(|b| b.label.clone()).collect();
            }
            Classes::Levels(levels) => of["levels"] = serde_json::json!(levels),
        }
        if d.merged > 0 {
            of["merged"] = d.merged.into();
        }
        if let Some(among) = &d.among {
            of["among"] = group(among);
        }
        of
    };
    let made: Vec<Value> = made.columns().iter().map(column).collect();
    (expect["columns"] != serde_json::json!(made))
        .then(|| format!("the columns {made:?}, expected {expect}"))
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

/// The code of a refusal, and its headline where the core words it for the call.
type Refused = (String, Option<String>);

/// The refusal `why` of a call whose `options` give the names of its arguments. A
/// refusal of a position or of a value is worded by the host, whose index states the
/// position in its own form, and has no headline here.
fn refused(why: Error, options: &Value) -> Refused {
    let code = why.code().to_string();
    let worded = why.diagnostic(&RSyntax);
    let record = match why.into() {
        TableError::Index(mut r) => {
            let named = options["arguments"][&r.argument].as_str();
            r.argument = named.unwrap_or(&r.argument).to_string();
            Some(r.record(&RSyntax))
        }
        TableError::Refused(r) => Some(Diagnostic::refusal(&*r, &RSyntax)),
        TableError::Other(_) => Some(worded),
        _ => None,
    };
    (code, record.map(|d| d.headline))
}

/// What differs from the refusal that `expect` states, by the code and the headline.
fn refused_differs((code, headline): Refused, expect: &Value) -> Option<String> {
    let want = &expect["refused"];
    let same = want["code"] == *code && headline.as_ref().is_none_or(|h| want["headline"] == **h);
    (!same).then(|| format!("refused with `{code}`, {headline:?}, expected {expect}"))
}

/// The table that `op`, an index, a take, a select, a drop, or a sort, gives of `x`
/// with the notes of its columns, or the code of its refusal and the headline
/// ([`refused()`]). An index and a take of
/// rows and columns are one call.
fn kept(op: &str, x: &Table, options: &Value) -> Result<(Table, Notes), Refused> {
    let names: Vec<&str> = x.names().iter().collect();
    let settings = Settings::default();
    let code = |e: Error| refused(e, options);
    let strings = |v: &Value| -> Vec<String> {
        let names = v.as_array().into_iter().flatten();
        names.map(|v| v.as_str().unwrap().to_string()).collect()
    };
    // The rule form of an `each()` lists each argument's name before its values.
    let logic = |each: &Value| -> Logic {
        let each = each.as_object().unwrap().iter();
        let each: Vec<Value> = each
            .flat_map(|(k, v)| [k.clone().into(), v.clone()])
            .collect();
        Logic::from_value(&serde_json::json!({ "each": each })).unwrap()
    };
    let given = &options["columns"];
    let columns: Option<Vec<String>> = match (op, given.get("each"), given.get("positions")) {
        ("index", _, _) => match options.get("j") {
            Some(j) => {
                let at = positions_of(j, &names, names.len(), true).map_err(|c| (c, None))?;
                Some(at.iter().map(|&i| names[i as usize].to_string()).collect())
            }
            None => None,
        },
        ("sort", _, _) => None,
        ("deduplicate", _, _) => (options.get("by")).map(strings),
        ("pairwise_cor", _, _) => Some(strings(given)),
        (_, Some(each), _) => {
            let each = logic(each);
            let (at, _) = selection(OwnedView::new(x), x.table_type().def(), &each).unwrap();
            Some(at.iter().map(|&i| names[i].to_string()).collect())
        }
        (_, _, Some(at)) => {
            let at: Vec<usize> = serde_json::from_value(at.clone()).unwrap();
            Some(at.iter().map(|&i| names[i].to_string()).collect())
        }
        _ if given.get("list").is_some() => {
            let listed = given["list"].as_array().unwrap();
            let calls: Vec<Option<Logic>> =
                (listed.iter().map(|i| i.get("each").map(logic))).collect();
            let items: Vec<SelectItem<'_>> = (listed.iter().zip(&calls))
                .map(|(i, call)| match call {
                    Some(call) => SelectItem::Each(call),
                    None => SelectItem::Name(i.as_str().unwrap()),
                })
                .collect();
            let def = x.table_type().def();
            let (at, _) = selection_of_items(OwnedView::new(x), def, &items)
                .unwrap()
                .map_err(|fault| {
                    let names: Vec<String> = names.iter().map(|n| n.to_string()).collect();
                    let d = select_items_problem(&fault, &items, &names, &RSyntax);
                    (d.code, Some(d.headline))
                })?;
            Some(at.iter().map(|&i| names[i].to_string()).collect())
        }
        _ => Some(strings(&given["names"])),
    };
    let columns: Option<Vec<&str>> = (columns.as_ref()).map(|c| c.iter().map(|n| &**n).collect());
    let rows: Option<Vec<u32>> = match op {
        "select" => {
            return x
                .select(&columns.unwrap(), &Settings::default())
                .map_err(code);
        }
        "drop" => {
            return x
                .drop(&columns.unwrap(), &Settings::default())
                .map_err(code);
        }
        "sort" => {
            let (by, down) = (strings(&options["by"]), strings(&options["descending"]));
            let by: Vec<&str> = by.iter().map(|n| &**n).collect();
            let down: Vec<&str> = down.iter().map(|n| &**n).collect();
            return x.sort(&by, &down, &settings).map_err(code);
        }
        "pairwise_cor" => {
            let coefficient = match options["coefficient"].as_str() {
                Some("spearman") => Coefficient::Spearman,
                _ => Coefficient::Pearson,
            };
            let skip_missing = options["skip_missing"] == true;
            return x
                .pairwise_cor(&columns.unwrap(), coefficient, skip_missing, &settings)
                .map_err(code);
        }
        "deduplicate" => return x.deduplicate(columns.as_deref(), &settings).map_err(code),
        "take" => serde_json::from_value(options["rows"].clone()).unwrap(),
        _ => {
            let rows = options.get("i");
            let rows = rows.map(|i| positions_of(i, &names, x.rows(), false));
            rows.transpose().map_err(|c| (c, None))?
        }
    };
    match (rows, columns) {
        (Some(rows), Some(columns)) => x.index(&rows, &columns, &settings),
        (Some(rows), None) => x.take(&rows, &settings),
        (None, Some(columns)) => x.select(&columns, &Settings::default()),
        (None, None) => Ok((x.clone(), Notes::default())),
    }
    .map_err(code)
}

/// What differs from the case's `expect` in the table that the core makes for
/// `op`, an index, a take, a select, a drop, a sort, the distinct rows, or the
/// correlations of `x`: the code of a refusal, or the codes of the messages, and the type and the hash of the
/// value, which every cell, type, fact, and rule enters.
fn kept_differs(op: &str, x: &Table, docs: &Snapshot, case: &Value) -> Option<String> {
    let expect = &case["expect"];
    let (made, notes) = match kept(op, x, &case["options"]) {
        Ok(made) => made,
        Err(refused) => return refused_differs(refused, expect),
    };
    let dropped = notes.rules_dropped.and_then(|d| d.record(&RSyntax));
    let changed = notes.type_changed.map(|c| c.record(&RSyntax));
    let codes = [dropped, changed].into_iter().flatten().map(|d| d.code);
    let codes: Vec<String> = codes.map(|c| c.to_string()).collect();
    let want = expect["messages"].as_array().into_iter().flatten();
    let same = want
        .map(|m| m["code"].as_str())
        .eq(codes.iter().map(|c| Some(&**c)));
    if !same {
        return Some(format!("the messages {codes:?}, expected {expect}"));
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
/// its type, its errors, its hash, and the zones that the case states. The table's
/// `.r8d` file is kept for the comparison of two hosts' files.
fn value_differs(made: &Table, docs: &Snapshot, expect: &Value) -> Option<String> {
    let (view, ty) = (OwnedView::new(made), made.type_name());
    let errors = validate_access(view, ty, docs, &mut RuleCache::new());
    let hash = content_hash(view, ty, docs, &whole()).unwrap();
    let want = &expect["value"];
    if !CODED.get() {
        let file = rtemis_r8::r8d::write(Vec::new(), view, ty, docs).unwrap();
        FILE.with_borrow(|path| {
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, file).unwrap();
        });
    }
    let same = want["type"] == ty.to_string() && want["hash"] == hash;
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
    docs: &Snapshot,
    case: &Value,
) -> Result<Option<String>, String> {
    let (input, options, expect) = (&case["input"], &case["options"], &case["expect"]);
    if op == "join" {
        let ty_y = super::type_name(&options["type_y"]).ok().unwrap();
        let Some(TypeDef::Table(def_y)) = docs.find(&ty_y) else {
            return Err(format!("`{ty_y}` is no table"));
        };
        let x = owned(Json::new(&input["x"]), ty, docs)?;
        let y = owned(Json::new(&input["y"]), &ty_y, docs)?;
        let (xa, ya) = (OwnedView::new(&x), OwnedView::new(&y));
        return Ok(super::join_of(
            xa,
            ya,
            (ty, def),
            (&ty_y, def_y),
            docs,
            case,
            |call| {
                let made = x.join(&y, call, &settings_of(call.memory_limit, call.threads));
                made_differs(made, expect, ty, docs)
            },
        ));
    }
    let x = owned(Json::new(input), ty, docs)?;
    if op == "rename" {
        return Ok(renamed_differs(&x, ty, docs, case));
    }
    let v = OwnedView::new(&x);
    if matches!(op, "calc" | "summarize" | "map") {
        let made = |entries: &[Aggregate<'_>], by: &[&str]| {
            if op == "calc" {
                return None;
            }
            // The case states the cells of the keys and of the columns apart.
            let mut stated = expect.clone();
            if expect.get("columns").is_some() {
                let mut columns = serde_json::Map::new();
                for part in ["keys", "columns"] {
                    for (name, c) in expect[part].as_object().into_iter().flatten() {
                        columns.insert(name.clone(), c["cells"].clone());
                    }
                }
                stated["columns"] = Value::Object(columns);
            }
            let made = x.summarize(entries, by, &Settings::default());
            made_differs(made, &stated, ty, docs)
        };
        let differs = super::calc_of(op, v, def, docs, case, made);
        return Ok(match (differs, op) {
            (None, "calc") => assigned_differs(ty, docs, case)?,
            (differs, _) => differs,
        });
    }
    if op == "unpivot" {
        return Ok(super::unpivot_of(v, ty, def, docs, case, |call| {
            made_differs(
                x.unpivot(call, &settings_of(call.memory_limit, call.threads)),
                expect,
                ty,
                docs,
            )
        }));
    }
    let value = options["values_from"][0].as_str();
    let value = value.and_then(|n| def.columns.iter().find(|c| c.name.as_str() == n));
    let fill = options
        .get("fill")
        .map(|f| fill_column(f, value.map(|c| &c.ty)));
    let fill = fill.transpose()?;
    let filled = fill.as_ref().map(|f| OwnedView::of_cell(f, 0));
    Ok(super::pivot_of(v, filled, ty, def, docs, case, |call| {
        let made = x.pivot(
            call,
            fill.as_ref(),
            &settings_of(call.memory_limit, call.threads),
        );
        made_differs(made, expect, ty, docs)
    }))
}

/// What differs from the case's `expect` in the table that a rename of `x` gives,
/// in its messages, or in the record of its refusal in R's syntax.
fn renamed_differs(x: &Table, ty: &QualifiedName, docs: &Snapshot, case: &Value) -> Option<String> {
    let names = |k: &str| -> Vec<&str> {
        let names = case["options"][k].as_array().into_iter().flatten();
        names.map(|n| n.as_str().unwrap()).collect()
    };
    let expect = &case["expect"];
    let refused = match x.rename(&names("from"), &names("to"), &Settings::default()) {
        Ok((made, notes)) => {
            return conversions_differ(ty, notes.changes, expect)
                .or_else(|| value_differs(&made, docs, expect));
        }
        Err(why) => why.diagnostic(&RSyntax),
    };
    let got = Some((refused.code, refused.headline));
    let want = |k: &str| {
        expect["refused"][k]
            .as_str()
            .unwrap_or_default()
            .to_string()
    };
    (got != Some((want("code"), want("headline")))).then(|| format!("{got:?}, expected {expect}"))
}

/// What differs from the case's `expect` in the table that the core makes for `op`,
/// levels of a column of `x` set or renamed, its `NaN` made missing, or its rows without a
/// missing value: the code, the
/// headline, and the suggestions of a refusal or of each message, and the type and the hash
/// of the value.
fn releveled_differs(op: &str, x: &Table, docs: &Snapshot, case: &Value) -> Option<String> {
    let (options, expect) = (&case["options"], &case["expect"]);
    let names = |k: &str| -> Option<Vec<&str>> {
        let names = options.get(k)?.as_array().unwrap().iter();
        Some(names.map(|n| n.as_str().unwrap()).collect())
    };
    let column = options["column"].as_str().unwrap_or_default();
    let settings = Settings::default();
    let made = match op {
        "set_levels" => x.set_levels(column, names("levels").as_deref(), &settings),
        "nan_to_missing" => x.nan_to_missing(names("columns").as_deref(), &settings),
        "omit_missing" => x.omit_missing(names("columns").as_deref(), &settings),
        "require_nonmissing" => x.require_nonmissing(names("columns").as_deref(), &settings),
        _ => {
            let [from, to] = ["from", "to"].map(|k| names(k).unwrap());
            x.rename_levels(column, &from, &to, &settings)
        }
    };
    let record = |d: Diagnostic| {
        let suggestions: Vec<String> = d.suggestions.iter().map(|s| s.text(&RSyntax)).collect();
        serde_json::json!({"code": d.code, "headline": d.headline, "suggestions": suggestions})
    };
    let differs = |got: Value, want: &Value| (got != *want).then(|| format!("{got}, not {want}"));
    match made {
        Ok((made, notes)) => {
            let got = notes.diagnostics(&RSyntax).into_iter().map(record);
            let none = serde_json::json!([]);
            differs(got.collect(), expect.get("messages").unwrap_or(&none))
                .or_else(|| value_differs(&made, docs, expect))
        }
        // The case states the whole refusal of R, whose cells its binding words.
        Err(why) if !op.ends_with("_levels") => refused_differs(refused(why, options), expect),
        Err(why) => differs(record(why.diagnostic(&RSyntax)), &expect["refused"]),
    }
}

/// What differs from the cells and the units of the case's `expect` in the
/// columns that [`Table::assign()`] adds to the input for the expressions of
/// the calc `case`, each under a new name in a table of the case's type made
/// open; or a refusal where the case computes, and none where it does not.
fn assigned_differs(
    ty: &QualifiedName,
    docs: &Snapshot,
    case: &Value,
) -> Result<Option<String>, String> {
    let mut open = (**docs.document_set()).clone();
    let Some(TypeDef::Table(def)) = docs.find(ty) else {
        return Err(format!("`{ty}` is no table"));
    };
    let def = TableDef {
        open: true,
        ..(**def).clone()
    };
    open.put_type(&ty.namespace, def.clone().into());
    let open = Snapshot::new(Arc::new(open));
    let x = owned(Json::new(&case["input"]), ty, &open)?;
    let (options, expect) = (&case["options"], &case["expect"]);
    let by: Vec<&str> = (options["by"].as_array().into_iter().flatten())
        .filter_map(Value::as_str)
        .collect();
    // `calc_of()` compares the refusal of entries that do not read or expand.
    let Ok(entries) = super::CaseEntries::read(options) else {
        return Ok(None);
    };
    let view = OwnedView::new(&x);
    let Ok(expansion) = expand(view, &def, &by, &entries.entries(), Naming::Entries) else {
        return Ok(None);
    };
    let columns = expansion.columns;
    let names: Vec<String> = columns.iter().map(|c| format!("new {}", c.name)).collect();
    let assignments: Vec<Assignment<'_>> = (names.iter().zip(&columns))
        .map(|(column, c)| Assignment {
            column,
            values: Values::Expr(&c.expr),
            ty: entries.types[c.entry].as_ref(),
        })
        .collect();
    let want = expect["columns"].as_object();
    let (made, notes) = match x.assign(&assignments, &by, &Settings::default()) {
        Ok(made) if want.is_some() => made,
        Err(e) if want.is_none() && matches!(e.why(), TableError::NotComputed { .. }) => {
            return Ok(None);
        }
        other => return Ok(Some(format!("{other:?}, expected {expect}"))),
    };
    // The columns take the names of the case with `new ` before them.
    let mut notes = notes;
    let results = notes.nan_results.iter_mut().map(|n| &mut n.subject);
    let compared = notes.comparisons_nan.iter_mut().map(|n| &mut n.subject);
    for subject in results.chain(compared) {
        if let NanSubject::Column(name) = subject {
            name.replace_range(.."new ".len(), "");
        }
    }
    if let Some(differs) = super::nan_differs(&notes, expect) {
        return Ok(Some(differs));
    }
    let differs = |((new, c), a): ((&String, &Column), &Assignment<'_>)| {
        let at = made.names().find(new).first()?;
        let cells: Vec<Value> = (0..made.rows())
            .map(|i| cell(&made.columns()[at], i))
            .collect();
        let unit = made.metadata().facts(at).and_then(|f| f.unit.as_deref());
        let want = &want?[&c.name];
        // A stated type can change the storage of the cells.
        let same = a.ty.is_some() || want["cells"] == Value::from(cells.clone());
        (!same || want["unit"].as_str() != unit)
            .then(|| format!("`{}` {cells:?} in {unit:?}, expected {want}", c.name))
    };
    let all = made.columns().len() == x.columns().len() + names.len();
    let mut found = names.iter().zip(&columns).zip(&assignments);
    Ok(found
        .find_map(differs)
        .or_else(|| (!all).then(|| "a column is lacking".into())))
}

/// What differs from the case's `expect` in the table that a bind of the tables
/// of `case` gives, or in the code of its refusal; the runner over JSON compares
/// the record of a refusal.
fn run_bind(docs: &Snapshot, case: &Value) -> Result<Option<String>, String> {
    let mut tables = Vec::new();
    for t in case["input"].as_array().unwrap() {
        let ty = super::type_name(&t["type"]).ok().unwrap();
        let document = &t["document"];
        tables.push(match case.get("requires") {
            Some(_) => owned(super::host::Host::read(document)?.root(), &ty, docs)?,
            None => owned(Json::new(document), &ty, docs)?,
        });
    }
    let tables: Vec<_> = tables.iter().collect();
    let expect = &case["expect"];
    Ok(match Table::bind(&tables, &Settings::default()) {
        Ok((made, _)) => value_differs(&made, docs, expect),
        Err(why) => refused_differs(refused(why, &case["options"]), expect),
    })
}

/// What differs from the case's `expect` in the table that a conversion of the
/// input to the type `options.to` gives, in the code of its message, or in the
/// code of its refusal.
fn run_convert(
    ty: &QualifiedName,
    docs: &Snapshot,
    case: &Value,
) -> Result<Option<String>, String> {
    let x = owned(Json::new(&case["input"]), ty, docs)?;
    let to = super::type_name(&case["options"]["to"]).ok().unwrap();
    let expect = &case["expect"];
    let Ok(to) = docs.table_type(&to) else {
        return Err(format!("`{to}` is no table"));
    };
    let flag = |name: &str| case["options"][name].as_bool().unwrap_or_default();
    let options = ConvertOptions::default()
        .with_reorder_levels(flag("reorder_levels"))
        .with_convert_zones(flag("convert_zones"));
    let (made, notes) = match x.convert(&to, &options, &Settings::default()) {
        Ok(made) => made,
        Err(why) => return Ok(refused_differs(refused(why, &case["options"]), expect)),
    };
    let codes: Vec<Value> = (notes.diagnostics(&RSyntax).iter())
        .map(|d| d.code.to_string().into())
        .collect();
    let mut want = (expect["messages"].as_array().into_iter().flatten()).map(|m| &m["code"]);
    if !want.by_ref().eq(codes.iter()) {
        return Ok(Some(format!("the messages {codes:?}, expected {expect}")));
    }
    Ok(value_differs(&made, docs, expect))
}

/// What differs from the case's `expect` in the outcome of `op` over `x`.
fn run(
    op: &str,
    x: &Table,
    ty: &QualifiedName,
    def: &TableDef,
    docs: &Snapshot,
    case: &Value,
) -> Option<String> {
    let v = OwnedView::new(x);
    let expect = &case["expect"];
    let differs = |what: &str, got: String| {
        let want = expect[what].as_str();
        (want != Some(&*got)).then(|| format!("{what} {got}, expected {want:?}"))
    };
    let hash = || content_hash(v, ty, docs, &whole()).unwrap();
    if op != "check" {
        let errors = validate_access(v, ty, docs, &mut RuleCache::new());
        if !errors.is_empty() {
            return Some(format!("the table is invalid: {errors:?}"));
        }
    }
    match op {
        "index" | "take" | "select" | "drop" | "sort" | "deduplicate" | "pairwise_cor" => {
            kept_differs(op, x, docs, case)
        }
        "set_levels" | "rename_levels" | "nan_to_missing" | "omit_missing"
        | "require_nonmissing" => releveled_differs(op, x, docs, case),
        "rows_at_extremes" | "rows_sampled" => positions_differ(op, x, case),
        "distributions" => distributions_differ(x, case),
        "canonical" => differs("json", canonical_access(v, ty, docs)),
        "hash" => differs("hash", hash()),
        "filter" => super::filter_of(v, def, docs, case).or_else(|| filtered(x, docs, case)),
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

/// The settings of a call whose case states `limit` and `threads`.
fn settings_of(limit: MemoryLimit, threads: usize) -> Settings {
    Settings::default()
        .with_memory_limit(limit)
        .with_threads(threads)
}

/// Registers the types of the IR document `ir` with `registry`.
fn declare(registry: &Registry, ir: &Value) {
    let ir = IrDocument::from_json(&ir.to_string(), &*registry.snapshot()).unwrap();
    for def in ir.types {
        let made = registry.declare_type(&ir.namespace, def).unwrap();
        assert_eq!(made.problems, []);
    }
}

/// What differs from the case's `expect` in the operation `options.operation` over a
/// table that is made before the declarations `options.declared` are registered:
/// the registered type is taken, or the table is refused, and the operation then
/// reads the type that the table holds.
fn run_declared_again(
    ty: &QualifiedName,
    ir: &Value,
    case: &Value,
) -> Result<Option<String>, String> {
    let (options, expect) = (&case["options"], &case["expect"]);
    let registry = Registry::new();
    for ir in ir.as_array().unwrap() {
        declare(&registry, ir);
    }
    let make = |docs: &Snapshot| owned(Json::new(&case["input"]), ty, docs);
    let x = make(&registry.snapshot())?;
    declare(&registry, &options["declared"]);
    let docs = registry.snapshot();
    if options["operation"] == "update" {
        let to = docs.table_type(ty).expect("a table type");
        return Ok(match x.update(&to, &Settings::default()) {
            Ok((made, _)) => value_differs(&made, &docs, expect),
            Err(why) => refused_differs(refused(why, options), expect),
        });
    }
    let x = match x.with_registered_type(&docs) {
        Ok(x) => x,
        Err(why) => return Ok(refused_differs(refused(why, options), expect)),
    };
    if options["operation"] == "sort" {
        return Ok(kept_differs("sort", &x, &docs, case));
    }
    let y = make(&docs)?;
    let tables = match options["operation"] == "bind" {
        true => [&x, &y],
        false => [&y, &x],
    };
    Ok(match Table::bind(&tables, &Settings::default()) {
        Ok((made, _)) => value_differs(&made, &docs, expect),
        Err(why) => refused_differs(refused(why, options), expect),
    })
}

/// Runs the case `case` of the operation `op`: what differs from its expectation, an
/// error where the table does not hold its input, or `None` for a case of a value of
/// no table type.
fn run_case(
    op: &str,
    ir: &Value,
    docs: &Snapshot,
    case: &Value,
) -> Option<Result<Option<String>, String>> {
    // A bind names the type of each table of its input, and a file its own.
    let ty = match op {
        "r8d_read" => return run_read(docs, case).map(Ok),
        "bind" => &case["input"][0]["type"],
        _ => &case["type"],
    };
    let ty = super::type_name(ty).ok().unwrap();
    let Some(TypeDef::Table(def)) = docs.find(&ty) else {
        return None;
    };
    Some(match op {
        "bind" => run_bind(docs, case),
        "declared_again" => run_declared_again(&ty, ir, case),
        "convert" => run_convert(&ty, docs, case),
        "join" | "pivot" | "unpivot" | "calc" | "summarize" | "map" | "rename" => {
            run_made(op, &ty, def, docs, case)
        }
        // An input in a host's form, such as cells with their zone.
        _ if op == "r8d_write" || case.get("requires").is_some() => {
            super::host::Host::read(&case["input"])
                .and_then(|h| owned(h.root(), &ty, docs))
                .map(|x| run(op, &x, &ty, def, docs, case))
        }
        _ => owned(Json::new(&case["input"]), &ty, docs).map(|x| run(op, &x, &ty, def, docs, case)),
    })
}

/// Runs a case of `r8d_read`: the table of the file `input.bytes`, read under the
/// file's own declarations, has the type, the hash, and the rows that the case
/// expects and writes the same file, or the read is refused with the code expected.
/// `None` for a file of a value of no table type, which the read refuses by its type.
fn run_read(docs: &Snapshot, case: &Value) -> Option<Option<String>> {
    let bytes = base64_decode(case["input"]["bytes"].as_str().unwrap());
    let expect = &case["expect"];
    let refused = |code: &str| {
        let as_expected = expect["refused"].as_str() == Some(code);
        Some((!as_expected).then(|| format!("refused as {code}, expected {expect}")))
    };
    let mut reader = match Reader::open(std::io::Cursor::new(&bytes)) {
        Ok(reader) => reader,
        Err(e) => return refused(e.code()),
    };
    let own = Snapshot::new(Arc::new(reader.contents().lookup.clone()));
    if reader.contents().table.is_none() {
        let q = reader.contents().type_name.to_string();
        let e = Table::from_file(&mut reader, None, docs).expect_err("no table");
        assert_eq!(e.code(), "r8d_not_table");
        assert!(
            e.to_string().contains(&format!("not a value of `{q}`")),
            "{e}"
        );
        return None;
    }
    let columns = &reader.contents().table.as_ref()?.columns;
    let integers = columns.iter().any(|c| c.form.integers);
    let x = match Table::from_file(&mut reader, None, docs) {
        Ok((x, _)) => x,
        Err(e) => return refused(e.code()),
    };
    let ty = x.type_name();
    let hash = content_hash(OwnedView::new(&x), ty, &own, &whole()).unwrap();
    let got = (ty.to_string(), hash, x.rows() as u64);
    let text = |member: &str| expect[member].as_str().unwrap_or_default().to_string();
    let want = (text("type"), text("hash"), expect["rows"].as_u64().unwrap());
    if got != want {
        return Some(Some(format!("read {got:?}, expected {want:?}")));
    }
    // The table holds no storage of a date, and writes each as a double.
    let again = rtemis_r8::r8d::write(Vec::new(), OwnedView::new(&x), ty, &own).unwrap();
    Some((!integers && again != bytes).then(|| "the table writes another file".to_string()))
}

#[test]
fn the_table_of_the_core_gives_what_the_corpus_states() {
    corpus();
}

/// The same cases over tables whose columns of texts hold codes.
#[test]
fn a_table_of_codes_gives_what_the_corpus_states() {
    CODED.set(true);
    corpus();
}

fn corpus() {
    let dir = super::corpus_dir();
    let hosts = super::Hosts::read(&dir);
    let ops = hosts.runs("rust", RUNNER);
    let files = dir.join("../target/conformance").join(RUNNER);
    let mut report = super::Report::default();
    let (mut ran, mut skipped, mut failures) = (BTreeMap::new(), 0, Vec::new());
    for path in super::suites(&dir) {
        let file = path.strip_prefix(&dir).unwrap().display().to_string();
        let suite: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
        let ir = suite["ir"].clone();
        // The files of a suite hold their own declarations.
        let docs = super::suite_ir(&suite).unwrap_or_default();
        let docs = Snapshot::new(Arc::new(docs));
        for case in suite["cases"].as_array().unwrap() {
            let op = case["op"].as_str().unwrap();
            if !ops.contains(op) {
                continue;
            }
            let id = case["id"].as_str().unwrap();
            let suite = file.trim_end_matches(".json");
            let key = format!("{suite}:{id}");
            FILE.set(
                files
                    .join(suite.replace('/', "-"))
                    .join(format!("{id}.r8d")),
            );
            let Some(x) = run_case(op, &ir, &docs, case) else {
                report.case(&file, id, op, "skipped", Some("a value of no table type"));
                continue;
            };
            let why = match x {
                Ok(why) => why,
                Err(e) => Some(format!("the table does not hold the input: {e}")),
            };
            let skip = hosts.skip("rust", RUNNER, &key);
            let (status, reason) = match (skip, &why) {
                (Some(_), None) => ("failed", Some("a case of the runner's `skips` passes")),
                (Some(reason), Some(_)) => ("skipped", Some(reason)),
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
    if !CODED.get() {
        report.write(&dir, RUNNER);
    }
    println!("the table of the core: {ran:?}, {skipped} skipped");
    assert!(failures.is_empty(), "{failures:#?}");
    assert_eq!(ran.len(), ops.len(), "an operation without a case: {ran:?}");
}

/// The table of the case [`INTEGER_DATES`] has the hash that the case expects,
/// and its file is that of the same input with doubles for its storage.
#[test]
fn dates_stored_as_integers_are_written_as_doubles() {
    let (file, id) = INTEGER_DATES.split_once(':').unwrap();
    let path = super::corpus_dir().join(format!("{file}.json"));
    let suite: Value = serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();
    let docs = Snapshot::new(Arc::new(super::suite_ir(&suite).unwrap()));
    let mut cases = suite["cases"].as_array().unwrap().iter();
    let case = cases.find(|c| c["id"] == id).unwrap();
    let ty = super::type_name(&case["type"]).ok().unwrap();
    let mut doubles = case["input"].clone();
    for at in ["/d/$date/storage", "/t/$datetime/storage"] {
        let storage = doubles.pointer_mut(at).unwrap();
        assert_eq!(storage.take(), "integers");
        *storage = "doubles".into();
    }
    let integers = super::host::Host::read(&case["input"]).unwrap();
    let doubles = super::host::Host::read(&doubles).unwrap();
    let x = owned(integers.root(), &ty, &docs).unwrap();
    let v = OwnedView::new(&x);
    let hash = content_hash(v, &ty, &docs, &whole()).unwrap();
    assert_eq!(case["expect"]["hash"], hash);
    let written = rtemis_r8::r8d::write(Vec::new(), v, &ty, &docs).unwrap();
    let want = rtemis_r8::r8d::write(Vec::new(), doubles.root(), &ty, &docs).unwrap();
    assert_eq!(written, want);
}
