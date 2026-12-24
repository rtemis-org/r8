//! [`Pivoted::columns_to_gather()`] over the labs of the pivot's tests and
//! the host of plain vectors.

use serde_json::{Value, json};

use super::*;
use crate::access::Json;
use crate::ir::TableDef;
use crate::table::gather::gather;
use crate::table::gather::tests::{Col, Plain, expected, panic_of};
use crate::table::reshape::pivot::tests::{NoTypes, call, labs};
use crate::table::reshape::pivot::{Aggregate, Pivot, PivotError, PivotRefusal, pivot};

/// The labs' columns as the host of plain vectors holds them: `id`, `test`,
/// `value`, `score`, `code` (the codes of `a`, `b`, and `c`), and `day`.
fn columns() -> Vec<Col> {
    let na = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
    vec![
        Col::Integers(vec![2, 1, 2, 1, 3]),
        Col::Texts(vec!["ldl", "hba1c", "hba1c", "ldl", "ldl"]),
        Col::Doubles(vec![na, 6.1, 7.0, 2.4, 3.1]),
        Col::Doubles(vec![1.0, 2.0, 3.0, 4.0, 5.0]),
        Col::Integers(vec![1, 1, 2, 2, 1]),
        Col::Doubles(vec![18263.0, 18262.0, 18262.0, 18263.0, 18264.0]),
    ]
}

/// The pivot of the labs by `test` of the value columns `values`, by `id`,
/// with `fill`.
fn pivoted(def: &TableDef, v: &Value, values: &[&str], fill: Option<&Value>) -> Pivoted {
    pivot(
        Json::new(v),
        def,
        &call("test", values),
        fill.map(Json::new),
        &NoTypes,
    )
    .unwrap()
}

/// The new columns of `p` over `x`, gathered on 1 and 4 threads, the same on
/// both, and the levels that the host appended.
fn gathered(
    p: &Pivoted,
    x: &[Col],
    aggregates: &[Col],
    no_rows: &[Col],
    fill: Option<&Col>,
) -> (Vec<Col>, Vec<String>) {
    let xs: Vec<&Col> = x.iter().collect();
    let over: Vec<&Col> = aggregates.iter().collect();
    let none: Vec<&Col> = no_rows.iter().collect();
    let mut out = Vec::new();
    for threads in [1, 4] {
        let mut host = Plain::default();
        let columns = p.columns_to_gather(&|i| xs[i], &over, &none, fill, &host);
        let news = gather(&columns, &mut host, threads).unwrap();
        out.push((news, host.levels_added));
    }
    assert_eq!(out[0].1, out[1].1);
    assert_eq!(cells(&out[0].0), cells(&out[1].0));
    out.swap_remove(0)
}

/// The cells of `columns`, the doubles as their bits, so that R's missing
/// double, a NaN, equals itself.
fn cells(columns: &[Col]) -> Vec<(Vec<u64>, Vec<&'static str>)> {
    columns
        .iter()
        .map(|c| match c {
            Col::Doubles(d) => (d.iter().map(|x| x.to_bits()).collect(), Vec::new()),
            Col::Integers(i) | Col::Unheld(i) => {
                (i.iter().map(|&x| x as u64).collect(), Vec::new())
            }
            Col::Integers64(i) => (i.iter().map(|&x| x as u64).collect(), Vec::new()),
            Col::Texts(t) => (Vec::new(), t.clone()),
        })
        .collect()
}

/// Asserts that the gathered column `got` holds the cells of `want`.
fn assert_cells(got: &Col, want: Col) {
    assert_eq!(cells(std::slice::from_ref(got)), cells(&[want]));
}

/// The missing cell of each storage of the host of plain vectors.
fn missing() -> FillValue<&'static str> {
    FillValue::missing(&Plain::default())
}

#[test]
fn a_factors_fill_is_the_code_of_its_level_or_a_new_level_after_them() {
    let levels: Vec<Cow<'_, str>> = ["a", "b", "c"].map(Cow::Borrowed).to_vec();
    let fill_of = |f: Value| value_fill(Json::new(&f), Some(&levels));
    assert_eq!(fill_of(json!(["b"])), ValueFill::Code(2));
    assert_eq!(
        fill_of(json!(["z"])),
        ValueFill::NewLevel {
            code: 4,
            level: "z".to_string()
        }
    );
    // A column of another kind takes `fill` as the host holds it.
    assert_eq!(value_fill(Json::new(&json!(0.0)), None), ValueFill::AsGiven);
    assert_eq!(
        value_fill(Json::new(&json!(["z"])), None),
        ValueFill::AsGiven
    );
    // A missing `fill` is a factor's missing code.
    assert_eq!(fill_of(json!([null])), ValueFill::Code(MISSING_CODE));
}

#[test]
fn a_number_fill_takes_the_storage_of_its_column() {
    let (def, v) = labs();
    let x = columns();
    for (given, held) in [
        (json!(0.0), Col::Doubles(vec![0.0])),
        (json!(7), Col::Integers(vec![7])),
    ] {
        let p = pivoted(&def, &v, &["score"], Some(&given));
        assert!(p.absent.iter().any(|a| *a), "a cell that no row gives");
        let (news, added) = gathered(&p, &x, &[], &[], Some(&held));
        assert!(added.is_empty());
        let cell = match held {
            Col::Doubles(d) => d[0],
            Col::Integers(i) => f64::from(i[0]),
            _ => unreachable!(),
        };
        let fill = FillValue {
            double: cell,
            ..missing()
        };
        for j in 0..p.names.len() {
            assert_cells(&news[1 + j], expected(&x[3], &p.at_name(j), Some(fill)));
        }
    }
}

#[test]
fn a_factors_fill_takes_the_code_of_its_level_and_outside_a_declared_factor_is_refused() {
    let (def, v) = labs();
    let x = columns();
    // `code`'s levels as the labs hold them are `a` and `b`, those of its
    // data.
    let p = pivoted(&def, &v, &["code"], Some(&json!(["b"])));
    assert_eq!(p.fills, [(4, ValueFill::Code(2))]);
    let (news, added) = gathered(&p, &x, &[], &[], Some(&Col::Texts(vec!["b"])));
    assert!(added.is_empty());
    let fill = FillValue {
        integer: 2,
        ..missing()
    };
    for j in 0..p.names.len() {
        assert_cells(&news[1 + j], expected(&x[4], &p.at_name(j), Some(fill)));
    }
    // `code` declares its levels: a label outside them never reaches the
    // gather.
    match pivot(
        Json::new(&v),
        &def,
        &call("test", &["code"]),
        Some(Json::new(&json!(["z"]))),
        &NoTypes,
    ) {
        Err(PivotError::Refused(PivotRefusal::Fill { column, .. })) => assert_eq!(column, "hba1c"),
        other => panic!("{other:?}"),
    }
}

#[test]
fn a_new_level_fills_its_code_and_the_host_appends_the_level() {
    let (def, v) = labs();
    let x = columns();
    // `c`, a level that the type declares and the column's levels, those of
    // its data, lack.
    let p = pivoted(&def, &v, &["code"], Some(&json!(["c"])));
    assert_eq!(
        p.fills,
        [(
            4,
            ValueFill::NewLevel {
                code: 3,
                level: "c".to_string()
            }
        )]
    );
    let (news, added) = gathered(&p, &x, &[], &[], Some(&Col::Texts(vec!["c"])));
    let fill = FillValue {
        integer: 3,
        ..missing()
    };
    let absent = (0..p.names.len()).filter(|&j| p.absent[j]).count();
    assert!(absent > 0);
    assert_eq!(added, vec!["c".to_string(); absent]);
    for j in 0..p.names.len() {
        assert_cells(&news[1 + j], expected(&x[4], &p.at_name(j), Some(fill)));
    }
}

/// The pivot of the labs by `test`, by `id`, of the aggregates `n()` and
/// `mean(score)`, with `fill`.
fn aggregated(def: &TableDef, v: &Value, fill: Option<&Value>) -> Result<Pivoted, PivotError> {
    let n = serde_json::from_value(json!({"n": []})).unwrap();
    let mean = serde_json::from_value(json!({"mean": [{"val": ["score"]}]})).unwrap();
    let entries = [
        Aggregate {
            name: "n",
            expr: &n,
            ty: None,
        },
        Aggregate {
            name: "score_mean",
            expr: &mean,
            ty: None,
        },
    ];
    let c = Pivot {
        values_from: None,
        aggregates: Some(&entries),
        ..call("test", &[])
    };
    pivot(Json::new(v), def, &c, fill.map(Json::new), &NoTypes)
}

#[test]
fn an_aggregates_cell_without_rows_takes_its_aggregate_of_no_rows_in_its_storage() {
    let (def, v) = labs();
    let x = columns();
    let p = aggregated(&def, &v, None).unwrap();
    let cells = p.cells.as_ref().unwrap().count;
    let over = [
        Col::Integers((1..=cells as i32).collect()),
        Col::Doubles((0..cells).map(|c| c as f64 / 2.0).collect()),
    ];
    let na = missing();
    // `n()` of no rows is 0, `mean()` of no rows missing: the storages of
    // their aggregates over the cells.
    let no_rows = [Col::Integers(vec![0]), Col::Doubles(vec![na.double])];
    let (news, _) = gathered(&p, &x, &over, &no_rows, None);
    let names = p.names.len();
    for j in 0..names {
        let at = p.at_name(j);
        let zero = FillValue { integer: 0, ..na };
        assert_cells(&news[1 + j], expected(&over[0], &at, Some(zero)));
        assert_cells(&news[1 + names + j], expected(&over[1], &at, Some(na)));
    }
    // A whole double of no rows for an integer aggregate keeps its value, and
    // an aggregate of no rows of no cells is missing.
    let (news, _) = gathered(
        &p,
        &x,
        &over,
        &[Col::Doubles(vec![2.0]), Col::Doubles(vec![])],
        None,
    );
    for j in 0..names {
        let at = p.at_name(j);
        let two = FillValue { integer: 2, ..na };
        assert_cells(&news[1 + j], expected(&over[0], &at, Some(two)));
        assert_cells(&news[1 + names + j], expected(&over[1], &at, Some(na)));
    }
    // With `fill`, every aggregate's cell without rows takes it.
    let q = aggregated(&def, &v, Some(&json!(0))).unwrap();
    let (news, _) = gathered(&q, &x, &over, &[], Some(&Col::Integers(vec![0])));
    for j in 0..names {
        let at = q.at_name(j);
        let zero = FillValue {
            integer: 0,
            double: 0.0,
            ..na
        };
        assert_cells(&news[1 + j], expected(&over[0], &at, Some(zero)));
        assert_cells(&news[1 + names + j], expected(&over[1], &at, Some(zero)));
    }
}

#[test]
fn an_aggregate_of_a_factor_type_takes_the_code_of_its_level() {
    let (def, v) = labs();
    let x = columns();
    let p = aggregated(&def, &v, None).unwrap();
    let codes = Col::Integers(vec![1; p.cells.as_ref().unwrap().count]);
    let (mut host, na) = (Plain::default(), missing());
    let levels = [Some(ValueFill::Code(2)), None];
    // The aggregate of no rows of the first entry, a text, is not read.
    let (over, none) = ([&codes, &codes], [&Col::Texts(vec!["b"]), &codes]);
    let columns = p.columns_to_gather_with_levels(&|i| &x[i], &over, &none, None, &levels, &host);
    let news = gather(&columns, &mut host, 1).unwrap();
    for (j, new) in news[1..=p.names.len()].iter().enumerate() {
        let level = FillValue { integer: 2, ..na };
        assert_cells(new, expected(&codes, &p.at_name(j), Some(level)));
    }
}

#[test]
fn a_cell_that_its_columns_storage_does_not_keep_panics_and_the_check_refuses_it_first() {
    let (def, v) = labs();
    let x = columns();
    let p = aggregated(&def, &v, None).unwrap();
    let cells = p.cells.as_ref().unwrap().count;
    let over = [
        Col::Integers(vec![1; cells]),
        Col::Doubles(vec![0.5; cells]),
    ];
    for no_rows in [Col::Doubles(vec![1.5]), Col::Texts(vec!["one"])] {
        let said = panic_of(|| {
            gathered(&p, &x, &over, &[no_rows, Col::Doubles(vec![0.0])], None);
        });
        assert!(said.contains("keeps its value in the storage"), "{said}");
    }
    // The public path: `fill` is checked against each new column's type, so
    // that a fraction for the integers of `n()` and a text for a column of
    // doubles are refused before a column is gathered.
    for bad in [json!(1.5), json!("none")] {
        match aggregated(&def, &v, Some(&bad)) {
            Err(PivotError::Refused(PivotRefusal::Fill { .. })) => {}
            other => panic!("{other:?}"),
        }
    }
    // A column that the host holds in no array reads the field of its
    // storage, each storage that the cell keeps.
    let host = Plain::default();
    let unheld = Col::Unheld(vec![1, 2]);
    let two = cell_in_storage(&host, &Col::Doubles(vec![2.0]), &unheld, missing(), "fill");
    assert_eq!((two.double, two.integer), (2.0, 2));
    // A date-time fills a date-time alone, and its missing value is missing.
    let at = Col::Integers64(vec![5]);
    let five = cell_in_storage(&host, &at, &at, missing(), "fill");
    assert_eq!((five.integer64, five.integer), (5, crate::abi::NA_INTEGER));
    let none = Col::Integers64(vec![i64::MIN]);
    assert_eq!(
        cell_in_storage(&host, &none, &x[3], missing(), "fill").integer64,
        i64::MIN
    );
    let said = panic_of(|| {
        cell_in_storage(&host, &at, &x[3], missing(), "fill");
    });
    assert!(said.contains("keeps its value in the storage"), "{said}");
    let na = cell_in_storage(
        &host,
        &Col::Integers(vec![crate::abi::NA_INTEGER]),
        &x[3],
        missing(),
        "fill",
    );
    assert_eq!(na.double.to_bits(), crate::abi::NA_DOUBLE_BITS);
}

#[test]
fn a_cell_that_the_host_gives_in_no_array_panics_whatever_holds_its_column() {
    let (def, v) = labs();
    let p = pivoted(&def, &v, &["score"], Some(&json!(7)));
    assert!(p.absent.iter().any(|a| *a), "a cell that no row gives");
    // `score` in an array of doubles, and in no array, as the fill.
    for score in [Col::Doubles(vec![1.0; 5]), Col::Unheld(vec![1; 5])] {
        let mut x = columns();
        x[3] = score;
        let said = panic_of(|| {
            gathered(&p, &x, &[], &[], Some(&Col::Unheld(vec![7])));
        });
        assert!(said.contains("gives fill in an array"), "{said}");
    }
    // An aggregate of no rows.
    let p = aggregated(&def, &v, None).unwrap();
    let cells = p.cells.as_ref().unwrap().count;
    for n in [Col::Integers(vec![1; cells]), Col::Unheld(vec![1; cells])] {
        let over = [n, Col::Doubles(vec![0.5; cells])];
        let no_rows = [Col::Unheld(vec![0]), Col::Doubles(vec![0.0])];
        let said = panic_of(|| {
            gathered(&p, &columns(), &over, &no_rows, None);
        });
        assert!(said.contains("gives the aggregate of no rows in"), "{said}");
    }
}
