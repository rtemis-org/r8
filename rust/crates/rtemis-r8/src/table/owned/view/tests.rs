use std::sync::Arc;

use serde_json::{Value, json};

use super::super::test_support::made;
use super::super::{ArcSlice, ColumnNames, DateTimeColumn, FactorColumn, LogicalColumn};
use super::*;
use crate::abi::NA_DOUBLE_BITS;
use crate::access::{ColumnFacts, Json};
use crate::canonical::canonical_access;
use crate::compiled::Snapshot;
use crate::equal::equal_access;
use crate::hash::{HashOptions, content_hash};
use crate::rules::{DocumentSet, NoLookup};
use crate::validate::{RuleCache, validate_access};

const NA: i32 = i32::MIN;
const NA64: i64 = i64::MIN;
const DAY: i64 = 86_400_000_000;

/// The types `clinic::Visits`, a declared column of each kind,
/// `clinic::Times`, the two kinds that are held as `i64`, and `clinic::Any`,
/// an open table without declared columns.
fn docs() -> Snapshot {
    let option = |inner: Value| json!({"kind": "option", "inner": inner});
    let column = |name: &str, ty: Value| json!({"name": name, "type": ty, "description": ""});
    let doc = json!({"$ir": 1, "namespace": "clinic", "traits": [], "impls": [], "types": [
        {"kind": "table", "name": "Visits", "description": "", "version": 1, "open": true, "columns": [
            column("flag", option(json!({"kind": "logical"}))),
            column("id", option(json!({"kind": "integer", "max": 100}))),
            column("dose", option(json!({"kind": "double"}))),
            column("note", option(json!({"kind": "character"}))),
            column("seen", option(json!({"kind": "date"}))),
            column("at", option(json!({"kind": "posixct", "zone": "Europe/Athens"}))),
            column("when", option(json!({"kind": "civil_datetime"}))),
            column("site", json!({"kind": "factor", "levels": ["north", "south"], "ordered": true, "missing": true})),
            column("arm", json!({"kind": "factor_open", "missing": true})),
        ]},
        {"kind": "table", "name": "Times", "description": "", "version": 1, "open": false, "columns": [
            column("at", option(json!({"kind": "posixct", "zone": "UTC"}))),
            column("when", option(json!({"kind": "civil_datetime"}))),
        ]},
        {"kind": "table", "name": "Any", "description": "", "version": 1, "open": true, "columns": []},
    ]});
    let docs = DocumentSet::from_json(&[doc.to_string()], &NoLookup).unwrap();
    Snapshot::new(Arc::new(docs))
}

fn name(q: &str) -> QualifiedName {
    QualifiedName::parse(q).unwrap()
}

fn factor(codes: &[i32], levels: &[&str], ordered: bool) -> OwnedColumn {
    let levels = levels.iter().map(|&l| Box::from(l)).collect();
    OwnedColumn::Factor(FactorColumn::new(codes.to_vec().into(), levels, ordered).unwrap())
}

fn instants(cells: Vec<i64>, zone: Option<&str>) -> OwnedColumn {
    OwnedColumn::DateTime(DateTimeColumn::new(cells.into(), zone.map(Arc::from)).unwrap())
}

type Columns = Vec<(&'static str, OwnedColumn)>;

/// Four rows of a column of each kind, the third row missing.
fn columns() -> Columns {
    let flags = LogicalColumn::new(vec![1, 0, NA, 1].into()).unwrap();
    let na = f64::from_bits(NA_DOUBLE_BITS);
    let notes = [Some("b"), Some(""), None, Some("é")];
    vec![
        ("flag", OwnedColumn::Logical(flags)),
        ("id", OwnedColumn::Integer(vec![3, -1, NA, 7].into())),
        (
            "dose",
            OwnedColumn::Double(vec![1.5, f64::NAN, na, -0.0].into()),
        ),
        ("note", OwnedColumn::Character(notes.into_iter().collect())),
        ("seen", OwnedColumn::Date(vec![0, -1, NA, 20_000].into())),
        (
            "at",
            instants(vec![0, -1, i64::MIN, 1_500_000], Some("Europe/Athens")),
        ),
        (
            "when",
            OwnedColumn::CivilDatetime(vec![0, DAY, i64::MIN, 1].into()),
        ),
        ("site", factor(&[2, 1, NA, 2], &["north", "south"], true)),
        ("arm", factor(&[1, 2, NA, 2], &["x", "a"], false)),
    ]
}

/// The rows `at` of the same table as a JSON document.
fn document(at: std::ops::Range<usize>) -> Value {
    let rows = |x: Value| Value::Array(x.as_array().unwrap()[at.clone()].to_vec());
    json!({
        "$length": at.len(),
        "flag": rows(json!([true, false, null, true])),
        "id": rows(json!([3, -1, null, 7])),
        "dose": rows(json!([1.5, "NaN", null, -0.0])),
        "note": rows(json!(["b", "", null, "é"])),
        "seen": rows(json!(["1970-01-01", "1969-12-31", null, "2024-10-04"])),
        "at": rows(json!(["1970-01-01T00:00:00.000000Z", "1969-12-31T23:59:59.999999Z", null,
            "1970-01-01T00:00:01.500000Z"])),
        "when": rows(json!(["1970-01-01T00:00:00.000000", "1970-01-02T00:00:00.000000", null,
            "1970-01-01T00:00:00.000001"])),
        "site": rows(json!(["south", "north", null, "south"])),
        "arm": {"levels": ["x", "a"], "codes": rows(json!([1, 2, null, 2]))},
    })
}

fn table(ty: &str, columns: Vec<(&str, OwnedColumn)>, types: Vec<Option<FieldType>>) -> Table {
    let mut b = TableMetadata::builder(types.len());
    for t in types {
        b.push(t, ColumnFacts::default());
    }
    let rows = columns.first().map_or(0, |c| c.1.len());
    let names = Arc::new(columns.iter().map(|c| c.0).collect::<ColumnNames>());
    let columns = columns.into_iter().map(|c| c.1).collect();
    made(ty, &docs(), rows, names, columns, Arc::new(b.finish())).unwrap()
}

fn visits() -> Table {
    table("clinic::Visits", columns(), vec![None; 9])
}

/// `(path, code)` of each error of `v` as a value of `clinic::Visits`.
fn errors<'a, A: Access<'a>>(v: A) -> Vec<(String, &'static str)> {
    let docs = docs();
    validate_access(v, &name("clinic::Visits"), &docs, &mut RuleCache::new())
        .into_iter()
        .map(|e| (e.path, e.code))
        .collect()
}

#[test]
fn a_table_reads_as_its_document_does() {
    let (docs, q, x) = (docs(), name("clinic::Visits"), visits());
    let options = HashOptions::default;
    for at in [0..4, 1..3, 2..3, 3..4, 2..2] {
        let (part, json) = (x.slice(at.clone()), document(at.clone()));
        let (v, j) = (OwnedView::new(&part), Json::new(&json));
        assert_eq!(errors(v), [], "{at:?}");
        assert_eq!(errors(j), [], "{at:?}");
        assert_eq!(
            content_hash(v, &q, &docs, &options()),
            content_hash(j, &q, &docs, &options()),
            "{at:?}"
        );
        assert_eq!(
            canonical_access(v, &q, &docs),
            canonical_access(j, &q, &docs)
        );
        assert_eq!(
            crate::r8d::write(Vec::new(), v, &q, &docs).unwrap(),
            crate::r8d::write(Vec::new(), j, &q, &docs).unwrap(),
            "{at:?}"
        );
    }
}

#[test]
fn tables_are_equal_by_their_cells_and_their_types() {
    let (docs, q, x) = (docs(), name("clinic::Visits"), visits());
    let equal =
        |a: &Table, b: &Table| equal_access(&q, OwnedView::new(a), OwnedView::new(b), &docs);
    assert!(equal(&x, &x) && equal(&x, &visits()));
    assert!(!equal(&x, &x.slice(0..3)));
    for k in 0..9 {
        // The first row in place of the second, and of the missing one.
        for row in [1, 2] {
            let mut other = columns();
            let cells = other.swap_remove(k).1;
            let changed = [cells.slice(0..1), cells.slice(row..row + 1)];
            let at = |c: &OwnedColumn| {
                let mut all = columns();
                all.iter_mut().for_each(|(_, x)| *x = x.slice(0..1));
                all[k].1 = c.clone();
                table("clinic::Visits", all, vec![None; 9])
            };
            assert!(equal(&at(&changed[0]), &x.slice(0..1)), "column {k}");
            assert!(!equal(&at(&changed[1]), &x.slice(0..1)), "column {k}");
        }
    }
}

/// What a table of a type that no code checked leaves to the validator.
#[test]
fn the_validator_checks_what_the_table_does_not() {
    let of = |f: &dyn Fn(&mut Columns)| {
        let mut all = columns();
        f(&mut all);
        let types = vec![None; all.len()];
        errors(OwnedView::new(&table("clinic::Visits", all, types)))
    };
    let at = |path: &str, code| vec![(path.to_string(), code)];
    // A limit, and the range of a date.
    let ids = |x: &mut Vec<_>| x[1] = ("id", OwnedColumn::Integer(vec![1, 2, 3, 101].into()));
    assert_eq!(of(&ids), at("/id/3", "above_max"));
    let days = |x: &mut Vec<_>| x[4] = ("seen", OwnedColumn::Date(vec![0, i32::MAX, 0, 0].into()));
    assert_eq!(of(&days), at("/seen/1", "invalid_date"));
    let far = |x: &mut Vec<_>| {
        x[6] = (
            "when",
            OwnedColumn::CivilDatetime(vec![0, i64::MAX, 0, 0].into()),
        )
    };
    assert_eq!(of(&far), at("/when/1", "invalid_civil_datetime"));
    let nul = [None, Some("a\0b"), Some("a"), Some("")];
    let nul = OwnedColumn::Character(nul.into_iter().collect());
    assert_eq!(
        of(&|x| x[3] = ("note", nul.clone())),
        at("/note/1", "nul_character")
    );
    // A declared column that the table lacks, a name that repeats, and a
    // missing cell of a type that admits none.
    assert_eq!(of(&|x| drop(x.remove(3))), at("/note", "missing_column"));
    let twice = |x: &mut Vec<_>| x.push(("id", OwnedColumn::Integer(vec![1; 4].into())));
    assert_eq!(of(&twice), at("", "duplicate_column"));
    let mut all = columns();
    all.push(("dose_2", OwnedColumn::Integer(vec![1, NA, 3, 4].into())));
    let mut types = vec![None; 9];
    types.push(Some(FieldType::Integer(Default::default())));
    let x = table("clinic::Visits", all, types);
    let found = errors(OwnedView::new(&x));
    assert_eq!(found.len(), 1);
    assert_eq!(found[0].0, "/dose_2/1");
}

#[test]
fn the_missing_cells_of_a_long_column_are_counted_across_blocks() {
    // A `NaN` that a calculation gives is a value, and so is a number.
    let n = 200_001;
    let na = f64::from_bits(NA_DOUBLE_BITS);
    let double = |i: usize| [na, f64::NAN, -na, 1954.0, 0.5][i % 5];
    let kinds = [
        OwnedColumn::Double((0..n).map(double).collect::<Vec<_>>().into()),
        OwnedColumn::Integer(
            (0..n)
                .map(|i| [NA, 0, -1][i % 3])
                .collect::<Vec<_>>()
                .into(),
        ),
        OwnedColumn::CivilDatetime((0..n).map(|i| [0, NA64][i % 2]).collect::<Vec<_>>().into()),
        OwnedColumn::Character((0..n).map(|i| (i % 7 != 3).then_some("t")).collect()),
    ];
    for c in &kinds {
        let v = OwnedView::of_column(c);
        let each = (0..n).filter(|&i| v.item(i).is_absent()).count();
        assert!(each > 0 && v.count_absent(n) == each, "{:?}", c.kind());
    }
}

#[test]
fn a_column_reads_whole_and_a_cell_as_its_kind_alone() {
    let x = visits();
    let v = OwnedView::new(&x);
    assert_eq!(v.member("dose").f64_slice().unwrap().len(), 4);
    assert_eq!(v.member("id").i32_slice(), Some(&[3, -1, NA, 7][..]));
    assert_eq!(v.member("site").i32_slice(), Some(&[2, 1, NA, 2][..]));
    assert_eq!(v.member("at").i64_slice().unwrap()[2..], [NA64, 1_500_000]);
    assert_eq!(v.member("when").i64_slice().unwrap()[1..], [DAY, NA64, 1]);
    for k in ["flag", "note", "seen", "at", "when"] {
        let c = v.member(k);
        assert!(c.f64_slice().is_none() && c.i32_slice().is_none(), "{k}");
    }
    for k in ["flag", "id", "dose", "note", "seen", "site", "arm"] {
        assert!(v.member(k).i64_slice().is_none(), "{k}");
        assert!(v.member(k).item(0).i64_slice().is_none(), "{k}");
    }
    assert_eq!(v.member("seen").item(3).date().unwrap(), 20_000);
    assert_eq!(v.row(3).member("note").character().unwrap(), "é");
    assert!(v.row(0).member("flag").logical().unwrap());
    assert!(v.member("dose").item(1).double().unwrap().is_nan());
    for (name, _) in columns() {
        let c = v.member(name);
        assert!(c.item(2).is_absent() && !c.item(2).is_omitted(), "{name}");
        assert!(c.item(4).is_omitted(), "{name}");
        assert!(!c.item(1).is_absent(), "{name}");
        assert_eq!(c.none_absent(4), Some(false), "{name}");
        assert_eq!(c.none_absent(3), None);
        assert_eq!([c.count_absent(4), c.count_absent(2)], [1, 0], "{name}");
        let two = x.slice(0..2);
        let c = OwnedView::new(&two).member(name);
        // The second `dose` is `NaN`, a missing value.
        assert_eq!(c.none_absent(2), Some(name != "dose"), "{name}");
    }
    assert!(v.member("age").is_omitted() && v.row(4).is_omitted());
    // A cell in the other storage of numbers, of another kind, and missing.
    let id = v.member("id").item(0);
    assert_eq!(id.double().unwrap(), id.integer().unwrap() as f64);
    let dose = v.member("dose").item(1);
    assert_eq!(dose.integer().unwrap_err().code, "not_integer");
    assert_eq!(id.date().unwrap_err().code, "type_mismatch");
    assert_eq!(
        v.member("id").item(2).integer().unwrap_err().code,
        "type_mismatch"
    );
    v.member("id")
        .each_date_in(0, 2, |_, r| assert!(r.is_err()));
}

#[test]
fn a_factor_and_a_date_time_state_their_levels_order_and_zone() {
    let x = visits();
    let v = OwnedView::new(&x);
    let site = v.member("site");
    let kind = v.column_kind("site", site).unwrap();
    assert_eq!(kind, ColumnKind::Factor { ordered: true });
    let f = site.factor(None, true).unwrap();
    assert_eq!(f.levels, ["north", "south"]);
    assert_eq!(f.codes.slice(), Some(&[2, 1, NA, 2][..]));
    assert!(f.stated);
    assert_eq!(
        site.factor(None, false).err().unwrap().code,
        "type_mismatch"
    );
    let zone = v.member("at").datetime_zone().unwrap();
    assert_eq!(zone.name(), Some("Europe/Athens"));
    let unset = instants(vec![0], None);
    let y = table("clinic::Any", vec![("t", unset)], vec![None]);
    assert_eq!(
        OwnedView::new(&y).member("t").datetime_zone(),
        Some(HostZone::Unset)
    );
    assert_eq!(v.member("when").datetime_zone(), None);
}

#[test]
fn a_table_names_its_type_and_lends_its_metadata() {
    let x = visits();
    let v = OwnedView::new(&x);
    assert_eq!(v.table_value().unwrap().0, name("clinic::Visits"));
    assert!(matches!(v.table_value().unwrap().1, Cow::Borrowed(_)));
    assert!(!v.is_untyped_table());
    assert!(v.record(&name("clinic::Visits")).is_ok());
    let docs = docs();
    let other = validate_access(v, &name("clinic::Any"), &docs, &mut RuleCache::new());
    assert_eq!(
        (other[0].code, other[0].message.as_str()),
        (
            "type_mismatch",
            "The value must be a value of `clinic::Any`; found a value of `clinic::Visits`."
        )
    );
    let names = Arc::new(ColumnNames::from_iter([""; 0]));
    let none = Table::of_parts(3, names, Vec::new(), Arc::new(TableMetadata::empty(0)));
    let none = none.unwrap();
    let v = OwnedView::new(&none);
    assert!(v.is_untyped_table() && v.table_value().is_none());
    assert_eq!(v.table::<crate::ir::ColumnDef>(&[], true).unwrap().rows, 3);
    let integers: ArcSlice<i32> = vec![1].into();
    let y = table(
        "clinic::Any",
        vec![("i", OwnedColumn::Integer(integers))],
        vec![None],
    );
    let any = FieldType::Integer(Default::default());
    assert!(OwnedView::new(&y).member("i").holds_only(&any));
    assert!(
        !OwnedView::new(&y)
            .member("i")
            .holds_only(&FieldType::Logical)
    );
}

#[test]
fn columns_by_name_reads_what_the_whole_table_gives() {
    let ones = || OwnedColumn::Integer(vec![1, 2].into());
    let twos = || OwnedColumn::Double(vec![0.5, 1.5].into());
    let columns = vec![("a", ones()), ("b", twos()), ("a", twos())];
    let bounded = FieldType::Integer(crate::ir::IntegerType {
        max: Some(9),
        ..Default::default()
    });
    let x = table("clinic::Any", columns, vec![Some(bounded), None, None]);
    let v = OwnedView::new(&x);
    let names = ["b", "z", "a", "b"];
    let none: &[crate::ir::ColumnDef] = &[];
    // More lookups than the scans after which the names are hashed.
    for _ in 0..3 {
        let named = v.columns_by_name(none, true, &names).unwrap();
        let whole = ColumnsByName::read_whole(v, none, true, &names).unwrap();
        assert_eq!((named.rows, named.width), (whole.rows, whole.width));
        assert_eq!(named.meta, whole.meta);
        assert!(matches!(named.meta, Cow::Borrowed(_)));
        for ((f, c), (g, d)) in named.columns.iter().zip(&whole.columns) {
            assert_eq!(f, g);
            assert_eq!(c.is_some(), d.is_some());
            assert!(c.zip(*d).is_none_or(|(c, d)| c.same(d)));
        }
        assert_eq!(named.columns[2].0, crate::name_index::Found::Repeated(0));
    }
    let cell = v.member("a");
    assert!(cell.columns_by_name(none, true, &names).is_err());
}

/// Date-times and civil date-times are read as arrays of `i64`, over more
/// than one block of each reader, as the items of the document are.
#[test]
fn counts_of_microseconds_read_as_the_items_do() {
    const N: usize = 5000;
    const LAST: i64 = crate::access::POSIXCT_MICROS;
    let cells: Vec<i64> = (0..N as i64)
        .map(|i| match i % 7 {
            3 => NA64,
            k => (i * 37 % 1009 - 500) * 1_000_001 + k,
        })
        .collect();
    let of = |at: &[i64], when: &[i64]| {
        let when = OwnedColumn::CivilDatetime(when.to_vec().into());
        let columns = vec![("at", instants(at.to_vec(), Some("UTC"))), ("when", when)];
        table("clinic::Times", columns, vec![None; 2])
    };
    let changed = |i: usize, t: i64| {
        let mut x = cells.clone();
        x[i] = t;
        x
    };
    let texts = |f: &dyn Fn(i64) -> String| {
        let text = |&t: &i64| (t != NA64).then(|| f(t));
        json!(cells.iter().map(text).collect::<Vec<_>>())
    };
    let json = json!({
        "$length": N,
        "at": texts(&crate::canonical::datetime_text),
        "when": texts(&crate::canonical::civil_datetime_text),
    });
    let (docs, q, x) = (docs(), name("clinic::Times"), of(&cells, &cells));
    let (v, j) = (OwnedView::new(&x), Json::new(&json));
    let check = |x: &Table| -> Vec<_> {
        validate_access(OwnedView::new(x), &q, &docs, &mut RuleCache::new())
            .iter()
            .map(|e| (e.path.to_string(), e.code))
            .collect()
    };
    let write = |x: &Table| crate::r8d::write(Vec::new(), OwnedView::new(x), &q, &docs);
    assert_eq!(check(&x), []);
    let hash = |o: &HashOptions| (content_hash(v, &q, &docs, o), content_hash(j, &q, &docs, o));
    let (a, b) = hash(&HashOptions::default());
    assert_eq!(a, b);
    assert_eq!(
        write(&x).unwrap(),
        crate::r8d::write(Vec::new(), j, &q, &docs).unwrap()
    );
    let Some(crate::ir::TypeDef::Table(def)) = docs.find(&q) else {
        panic!("a table type");
    };
    for by in ["at", "when"] {
        let owned = crate::rules::key_cells::key_columns(v, def, &[by])
            .ok()
            .unwrap();
        let json = crate::rules::key_cells::key_columns(j, def, &[by])
            .ok()
            .unwrap();
        for down in [false, true] {
            let order = crate::table::sort::order_rows(&owned, &[down], 1);
            assert_eq!(order, crate::table::sort::order_rows(&json, &[down], 1));
        }
    }
    // A cell of the last block, changed, missing, at the end of the range,
    // and beyond it.
    let last = N - 1;
    for t in [1, NA64, LAST, -LAST] {
        let c = changed(last, t);
        for y in [of(&c, &cells), of(&cells, &c)] {
            assert!(!equal_access(&q, v, OwnedView::new(&y), &docs), "{t}");
            assert_eq!(check(&y), [], "{t}");
        }
    }
    for t in [LAST + 1, -LAST - 1] {
        let c = changed(last, t);
        let found = check(&of(&c, &cells));
        assert_eq!(found, [(format!("/at/{last}"), "invalid_posixct")]);
        let y = of(&cells, &c);
        let found = check(&y);
        assert_eq!(found, [(format!("/when/{last}"), "invalid_civil_datetime")]);
        assert!(write(&y).is_err());
    }
}

#[test]
fn a_nan_equals_a_missing_cell_where_the_reasons_do_not_count() {
    let na = f64::from_bits(NA_DOUBLE_BITS);
    let (nan, missing) = ([1.0, f64::NAN], [1.0, na]);
    let column = |x: [f64; 2]| OwnedColumn::Double(x.to_vec().into());
    assert!(column(nan) != column(missing));
    assert!(column(nan).equal_but_reasons(&column(missing)));
    assert!(!column(nan).equal_but_reasons(&column([1.0, 2.0])));
    // An integer holds neither the `NaN` nor its reason.
    let (integers, doubles) = (FieldType::Integer(Default::default()), column(nan));
    let v = OwnedView::of_column(&doubles);
    let mut read = Vec::new();
    v.each_integer(2, |_, x| read.push(x.ok().flatten()));
    assert_eq!(read, [Some(1), None]);
    assert_eq!(v.count_nan_as_missing(&integers, 2), 1);
    assert_eq!(
        OwnedView::of_column(&column(missing)).count_nan_as_missing(&integers, 2),
        0
    );
}
