//! Columns of doubles written into a host's buffers (`compute_into()`) equal
//! the columns that the core holds (`compute()`), with the same errors, over
//! several blocks of rows.

use rtemis_r8::access::{Json, JsonOf};
use rtemis_r8::ir::{IrDocument, Logic, Number, TypeDef};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::plan::{Plan, Status, TableCall};
use rtemis_r8::rules::calc::{
    Data, NoFunctions, NonFinite, NotComputed, Outcome, Output, OwnColumns, Trace, compute,
    compute_into,
};
use rtemis_r8::rules::{DocumentSet, TypeLookup};
use rtemis_r8::tree::{Tree, TreeRef};
use serde_json::{Value, json};

/// The rows: more than two blocks of 4,096.
const ROWS: usize = 10_000;

fn docs() -> DocumentSet {
    let ir = json!({
        "$ir": 1,
        "namespace": "ns",
        "types": [{
            "kind": "table",
            "name": "T",
            "description": "",
            "version": 1,
            "columns": [
                {"name": "g", "type": {"kind": "character"}, "description": ""},
                {"name": "w", "type": {"kind": "double"}, "description": ""},
                {"name": "h", "type": {"kind": "double", "allow_missing": true}, "description": ""},
                {"name": "d", "type": {"kind": "double"}, "description": ""}
            ]
        }, {
            "kind": "table",
            "name": "N",
            "description": "",
            "version": 1,
            "columns": [
                {"name": "g", "type": {"kind": "character"}, "description": ""},
                {"name": "n", "type": {"kind": "double", "allow_missing": true}, "description": ""}
            ]
        }, {
            "kind": "table",
            "name": "S",
            "description": "",
            "version": 1,
            "columns": [
                {"name": "w", "type": {"kind": "double"}, "description": ""},
                {"name": "s", "type": {"kind": "double", "allow_missing": true}, "description": ""}
            ]
        }],
        "functions": [{
            "name": "spread",
            "description": "",
            "params": [{"name": "x", "type": {"kind": "vec", "element": {"kind": "double"}}}],
            "return_type": {"kind": "double"}
        }]
    });
    DocumentSet::from(vec![
        IrDocument::from_json(&ir.to_string(), &rtemis_r8::rules::NoLookup).unwrap(),
    ])
}

/// `h` is missing in every 7th row; `d` is 0 in row 9,000 alone.
fn input() -> Value {
    let g: Vec<Value> = (0..ROWS).map(|i| json!(["a", "b", "c"][i % 3])).collect();
    let w: Vec<Value> = (0..ROWS).map(|i| json!(40.0 + (i % 97) as f64)).collect();
    let h: Vec<Value> = (0..ROWS)
        .map(|i| {
            if i % 7 == 3 {
                Value::Null
            } else {
                json!(1.4 + (i % 13) as f64 / 20.0)
            }
        })
        .collect();
    let d: Vec<Value> = (0..ROWS)
        .map(|i| json!(if i == 9_000 { 0.0 } else { 1.0 + i as f64 }))
        .collect();
    json!({"$length": ROWS, "g": g, "w": w, "h": h, "d": d})
}

/// A host's buffers, one for each column.
struct Buffers(Vec<Option<Vec<f64>>>);

impl Output for Buffers {
    fn doubles(&mut self, at: usize, n: usize) -> Option<&mut [f64]> {
        self.0[at] = Some(vec![f64::NAN; n]);
        self.0[at].as_deref_mut()
    }
}

fn run(exprs: &[Value], by: &[&str], summary: bool, into: bool) -> Result<Vec<Vec<u64>>, String> {
    let docs = docs();
    let q = QualifiedName::parse("ns::T").unwrap();
    let Some(TypeDef::Table(def)) = docs.find(&q).cloned() else {
        panic!("a table")
    };
    let input = input();
    let logic: Vec<Logic> = exprs
        .iter()
        .map(|e| Logic::from_value(e).unwrap())
        .collect();
    let refs: Vec<&Logic> = logic.iter().collect();
    let table = Json::new(&input);
    let mut buffers = Buffers(vec![None; exprs.len()]);
    let out: Result<Outcome, NotComputed> = if into {
        compute_into(
            table,
            &def,
            by,
            &refs,
            &[],
            &docs,
            &NoFunctions,
            summary,
            1,
            &mut buffers,
            None,
        )
    } else {
        compute(table, &def, by, &refs, &[], &docs, &NoFunctions, summary, 1)
    };
    let out = out.map_err(|e| format!("{e:?}"))?;
    // Each column's cells as bits, so that a missing cell compares exactly.
    Ok(out
        .columns
        .iter()
        .enumerate()
        .map(|(at, c)| match (&c.data, &buffers.0[at]) {
            (Some(Data::Double(v)), _) | (None, Some(v)) => v.iter().map(|x| x.to_bits()).collect(),
            (other, _) => panic!("not doubles: {other:?}"),
        })
        .collect())
}

fn same(exprs: &[Value], by: &[&str], summary: bool) {
    let own = run(exprs, by, summary, false);
    let into = run(exprs, by, summary, true);
    assert_eq!(own, into, "{exprs:?}");
}

/// The numbers of one row of the columns that [`run`] gives.
trait Row {
    fn row_at(&self, row: usize) -> Vec<f64>;
}

impl Row for Vec<Vec<u64>> {
    fn row_at(&self, row: usize) -> Vec<f64> {
        self.iter().map(|c| f64::from_bits(c[row])).collect()
    }
}

#[test]
fn columns_written_in_place_equal_the_columns_the_core_holds() {
    let w = json!({"val": ["w"]});
    let h = json!({"val": ["h"]});
    let exprs = [
        json!({"/": [w, {"^": [h, 2]}]}),
        json!({"-": [w, h]}),
        json!({"*": [w, 2]}),
        json!({"/": [2, h]}),
        json!({"+": [w, w]}),
        w.clone(),
        h.clone(),
        json!({"+": [1.0, 2]}),
        json!({"/": [w, {"mean": [w]}]}),
        json!({"^": [w, 2]}),
        json!({"^": [w, 3]}),
        json!({"^": [w, 1.7]}),
        json!({"^": [2, h]}),
        json!({"^": [w, h]}),
    ];
    same(&exprs, &[], false);
    same(&exprs, &["g"], false);
    let summaries = [
        json!({"/": [{"sum": [w]}, {"n": []}]}),
        json!({"-": [{"max": [w]}, {"min": [w]}]}),
        json!({"mean": [{"na_rm": [h]}]}),
    ];
    same(&summaries, &["g"], true);
    same(&summaries, &[], true);
}

/// A power of a column that may have missing cells is that of each cell
/// alone, in place and in the core's columns: a constant exponent, exponents in
/// a column, those that take products among them, powers that are infinite, and
/// negative bases under whole exponents.
#[test]
fn a_power_beside_missing_cells_is_that_of_its_cells() {
    let (w, h) = (json!({"val": ["w"]}), json!({"val": ["h"]}));
    let minus = json!({"-": [w]});
    let zero = json!({"-": [w, 40]});
    let input = input();
    type Of = fn(f64, Option<f64>) -> Option<f64>;
    let cases: [(Value, Of); 8] = [
        (json!({"^": [h, 24]}), |_, h| h.map(|h| h.powf(24.0))),
        (json!({"^": [h, 1.7]}), |_, h| h.map(|h| h.powf(1.7))),
        (json!({"^": [h, w]}), |w, h| h.map(|h| h.powf(w))),
        (json!({"^": [w, h]}), |w, h| h.map(|h| w.powf(h))),
        (json!({"^": [minus, 5]}), |w, _| Some((-w).powf(5.0))),
        (json!({"^": [minus, -1]}), |w, _| Some((-w).powf(-1.0))),
        (json!({"^": [w, 190]}), |w, _| Some(w.powf(190.0))),
        // Bases of 0, 1, and more under exponents in a column. 1 to a missing
        // power is missing.
        (json!({"^": [zero, h]}), |w, h| {
            h.map(|h| (w - 40.0).powf(h))
        }),
    ];
    for (e, of) in cases {
        let expected: Vec<u64> = (0..ROWS)
            .map(|i| {
                of(input["w"][i].as_f64().unwrap(), input["h"][i].as_f64())
                    .map_or(rtemis_r8::abi::NA_DOUBLE_BITS, f64::to_bits)
            })
            .collect();
        for into in [false, true] {
            let got = run(std::slice::from_ref(&e), &[], false, into).unwrap();
            assert!(got == [expected.clone()], "{e}");
        }
    }
    // Exponents 0 to 4 and 1.7, in one column. A missing cell to the power 0 is
    // missing.
    let exponent = json!({"if": [{">": [w, 100]}, 1.7, {"floor_mod": [w, 5]}]});
    let mixed = json!({"^": [h, exponent]});
    let expected: Vec<u64> = (0..ROWS)
        .map(|i| {
            let w = input["w"][i].as_f64().unwrap();
            let Some(h) = input["h"][i].as_f64() else {
                return rtemis_r8::abi::NA_DOUBLE_BITS;
            };
            let power = match w % 5.0 {
                _ if w > 100.0 => h.powf(1.7),
                2.0 => h * h,
                3.0 => rtemis_r8::math::cube(h),
                4.0 => rtemis_r8::math::fourth_power(h),
                k => h.powf(k),
            };
            power.to_bits()
        })
        .collect();
    for into in [false, true] {
        let got = run(std::slice::from_ref(&mixed), &[], false, into).unwrap();
        assert!(got == [expected.clone()], "mixed");
    }
}

/// A missing cell leaves the third and the fourth power of the other cells of
/// its block as they are.
#[test]
fn a_third_and_a_fourth_power_beside_missing_cells_are_the_products() {
    let h = json!({"val": ["h"]});
    let powers = [json!({"^": [h, 3]}), json!({"^": [h, 4]})];
    let cells = input()["h"].as_array().unwrap().clone();
    let expected = |power: fn(f64) -> f64| -> Vec<u64> {
        cells
            .iter()
            .map(|x| {
                x.as_f64()
                    .map_or(rtemis_r8::abi::NA_DOUBLE_BITS, |x| power(x).to_bits())
            })
            .collect()
    };
    let expected = [
        expected(rtemis_r8::math::cube),
        expected(rtemis_r8::math::fourth_power),
    ];
    for into in [false, true] {
        assert_eq!(run(&powers, &[], false, into).unwrap(), expected);
    }
}

#[test]
fn a_zero_divisor_gives_the_same_cells_in_place() {
    let (w, d) = (json!({"val": ["w"]}), json!({"val": ["d"]}));
    let exprs = [
        json!({"/": [w, d]}),
        json!({"/": [d, d]}),
        json!({"floor_mod": [w, d]}),
    ];
    same(&exprs, &[], false);
    let cells = run(&exprs, &[], false, true).unwrap();
    let at_zero = cells.row_at(9_000);
    assert_eq!(at_zero[0], f64::INFINITY);
    assert!(at_zero[1].is_nan() && at_zero[2].is_nan(), "{at_zero:?}");
    // The error of an integer in place of the infinity, in both.
    let whole = [json!({"as_integer": [{"floor": [exprs[0]]}]})];
    let error = run(&whole, &[], false, false).unwrap_err();
    assert!(error.contains("row: 9000"), "{error}");
    assert_eq!(Err(error), run(&whole, &[], false, true));
}

#[test]
fn a_power_without_a_real_value_is_the_same_nan_in_place() {
    let minus = json!({"-": [{"val": ["w"]}]});
    let zero = json!({"^": [{"val": ["d"]}, -1]});
    let root = json!({"^": [minus, {"val": ["h"]}]});
    let cube = json!({"^": [minus, 3]});
    let beside = json!({"^": [{"-": [{"val": ["h"]}]}, 0.5]});
    let fifth = json!({"^": [minus, 5]});
    let inverse = json!({"^": [minus, -1]});
    let exprs = [zero, root, beside, cube, fifth, inverse];
    same(&exprs, &[], false);
    let cells = run(&exprs, &[], false, true).unwrap();
    assert_eq!(cells.row_at(9_000)[0], f64::INFINITY);
    let first = cells.row_at(0);
    assert!(first[1].is_nan() && first[2].is_nan(), "{first:?}");
}

/// The rows of a table that a calc evaluates on several threads: more than
/// two ranges of 65,536 rows.
const MANY: usize = 300_000;

/// A table of `MANY` rows whose columns of doubles are arrays, as a host that
/// holds them in one run gives them: `h` is missing in every 7th row, and `d`
/// is 0 in rows 70,000 and 250,000; `g` is a column of texts.
fn arrays() -> Tree {
    let doubles = |f: &dyn Fn(usize) -> f64| Tree::Doubles((0..MANY).map(f).collect());
    let na = f64::from_bits(rtemis_r8::abi::NA_DOUBLE_BITS);
    Tree::Object(
        vec![
            ("$length".into(), Tree::Num(Number::U64(MANY as u64))),
            (
                "g".into(),
                Tree::Array(
                    (0..MANY)
                        .map(|i| Tree::Str(["a", "b", "c"][i % 3].into()))
                        .collect(),
                ),
            ),
            ("w".into(), doubles(&|i| 40.0 + (i % 97) as f64)),
            (
                "h".into(),
                doubles(&|i| {
                    if i % 7 == 3 {
                        na
                    } else {
                        1.4 + (i % 13) as f64 / 20.0
                    }
                }),
            ),
            (
                "d".into(),
                doubles(&|i| {
                    if i == 70_000 || i == 250_000 {
                        0.0
                    } else {
                        1.0 + i as f64
                    }
                }),
            ),
        ]
        .into_boxed_slice(),
    )
}

/// A computed column of doubles: its cells as bits, and the values other
/// than numbers and missing cells that it holds.
type Bits = (Vec<u64>, Option<NonFinite>);

/// The columns of `exprs` over `arrays()` on `threads` threads, or the error.
fn on_threads(table: &Tree, exprs: &[Value], threads: usize) -> Result<Vec<Bits>, String> {
    let docs = docs();
    let q = QualifiedName::parse("ns::T").unwrap();
    let Some(TypeDef::Table(def)) = docs.find(&q).cloned() else {
        panic!("a table")
    };
    let logic: Vec<Logic> = exprs
        .iter()
        .map(|e| Logic::from_value(e).unwrap())
        .collect();
    let refs: Vec<&Logic> = logic.iter().collect();
    let mut buffers = Buffers(vec![None; exprs.len()]);
    let out = compute_into(
        JsonOf::of(TreeRef::new(table)),
        &def,
        &[],
        &refs,
        &[],
        &docs,
        &NoFunctions,
        false,
        threads,
        &mut buffers,
        None,
    )
    .map_err(|e| format!("{e:?}"))?;
    Ok(out
        .columns
        .iter()
        .enumerate()
        .map(|(at, c)| {
            let cells = buffers.0[at]
                .as_ref()
                .expect("a column of doubles in the host's buffer");
            (cells.iter().map(|x| x.to_bits()).collect(), c.non_finite)
        })
        .collect())
}

#[test]
fn a_calc_of_numbers_on_several_threads_equals_one_thread() {
    let table = arrays();
    let w = json!({"val": ["w"]});
    let h = json!({"val": ["h"]});
    let exprs = [
        json!({"/": [w, {"^": [h, 2]}]}),
        json!({"-": [w, h]}),
        json!({"+": [{"*": [w, 2]}, 1]}),
        json!({"/": [{"-": [w, {"mean": [w]}]}, {"sqrt": [h]}]}),
        json!({"exp": [{"*": [w, 10]}]}),
        json!({"round": [{"log": [h]}]}),
        json!({"abs": [{"-": [h, w]}]}),
    ];
    let one = on_threads(&table, &exprs, 1).unwrap();
    let four = on_threads(&table, &exprs, 4).unwrap();
    assert_eq!(one, four);
    // `exp(w * 10)` holds infinities, which the threads find as one does.
    assert_eq!(
        four[4].1,
        Some(NonFinite {
            infinite: true,
            nan: false
        })
    );
}

#[test]
fn a_calc_on_several_threads_gives_the_first_error_and_counts_every_row() {
    let table = arrays();
    let quotient = json!({"/": [{"val": ["w"]}, {"val": ["d"]}]});
    let quotient = [json!({"as_integer": [{"floor": [quotient]}]})];
    let one = on_threads(&table, &quotient, 1);
    let four = on_threads(&table, &quotient, 4);
    assert_eq!(one, four);
    let e = four.unwrap_err();
    assert!(e.contains("row: 70000") && e.contains("count: 2"), "{e}");
    // A number outside the integers in each row of the last range.
    let above = json!({"pmax": [{"-": [{"val": ["d"]}, 250_000]}, 0]});
    let above = [json!({"as_integer": [{"*": [above, 3_000_000_000.0]}]})];
    let one = on_threads(&table, &above, 1);
    assert_eq!(one, on_threads(&table, &above, 4));
    assert!(one.unwrap_err().contains("row: 250001"));
}

#[test]
fn a_calc_that_reads_texts_stays_on_the_calling_thread_with_the_same_cells() {
    let table = arrays();
    let exprs = [json!({"if": [{"===": [{"val": ["g"]}, "a"]}, {"val": ["w"]}, {"val": ["h"]}]})];
    assert_eq!(
        on_threads(&table, &exprs, 1).unwrap(),
        on_threads(&table, &exprs, 4).unwrap()
    );
}

/// The plan that a traced run leaves, of `exprs` by `by`.
fn traced(exprs: &[Value], by: &[&str], summary: bool) -> Plan {
    let docs = docs();
    let q = QualifiedName::parse("ns::T").unwrap();
    let Some(TypeDef::Table(def)) = docs.find(&q).cloned() else {
        panic!("a table")
    };
    let input = input();
    let logic: Vec<Logic> = exprs
        .iter()
        .map(|e| Logic::from_value(e).unwrap())
        .collect();
    let refs: Vec<&Logic> = logic.iter().collect();
    let names: Vec<String> = (0..exprs.len()).map(|i| format!("c{i}")).collect();
    let columns: Vec<&str> = names.iter().map(String::as_str).collect();
    let never = |_: &QualifiedName| false;
    let mut trace = Trace {
        call: TableCall {
            function: "r8set",
            label: "",
            table: &q,
            by,
            columns: &columns,
            exprs: &refs,
            summary,
            threads: 1,
            host: "r",
        },
        in_rust: &never,
        before: 0.5,
        plan: None,
    };
    let _ = compute_into(
        Json::new(&input),
        &def,
        by,
        &refs,
        &[],
        &docs,
        &NoFunctions,
        summary,
        1,
        &mut OwnColumns,
        Some(&mut trace),
    );
    trace.plan.expect("a plan")
}

fn statuses(plan: &Plan) -> Vec<(String, Status)> {
    plan.nodes
        .iter()
        .map(|n| (n.kind.clone(), n.status))
        .collect()
}

#[test]
fn a_traced_run_stamps_the_stages_it_runs() {
    let plan = traced(
        &[json!({"/": [{"val": ["w"]}, {"mean": [{"val": ["w"]}]}]})],
        &["g"],
        false,
    );
    let s = statuses(&plan);
    assert_eq!(
        s,
        vec![
            ("r8set".to_string(), Status::Running),
            ("r8.check".to_string(), Status::Pending),
            ("r8.compile".to_string(), Status::Completed),
            ("r8.group".to_string(), Status::Completed),
            ("r8.aggregate".to_string(), Status::Completed),
            ("r8.evaluate".to_string(), Status::Completed),
            ("r8.assemble".to_string(), Status::Pending),
        ]
    );
    for n in &plan.nodes[2..6] {
        let (a, b) = (n.t_start.unwrap(), n.t_end.unwrap());
        assert!(a >= 0.5 && b >= a, "{n:?}");
        assert!(n.meta.busy.unwrap() >= 0.0);
    }
}

#[test]
fn a_failed_stage_holds_its_row_and_the_later_stages_stay_pending() {
    let plan = traced(
        &[json!({"as_integer": [{"floor": [{"/": [{"val": ["w"]}, {"val": ["d"]}]}]}]})],
        &[],
        false,
    );
    let evaluate = &plan.nodes[3];
    assert_eq!(evaluate.kind, "r8.evaluate");
    assert_eq!(evaluate.status, Status::Failed);
    assert_eq!(evaluate.meta.row, Some(9_001));
    // The refusal's code, and its cause's text as the message.
    assert_eq!(evaluate.meta.code.as_deref(), Some("expression_no_value"));
    assert_eq!(
        evaluate.meta.message.as_deref(),
        Some(rtemis_r8::rules::Undefined::IntegerOverflow.text())
    );
    assert!(evaluate.t_end.unwrap() >= evaluate.t_start.unwrap());
    assert_eq!(plan.nodes[0].status, Status::Failed);
    assert_eq!(plan.nodes[4].status, Status::Pending);
}

#[test]
fn a_failed_call_holds_its_group_and_first_row() {
    let plan = traced(
        &[json!({"call": ["ns::spread", "x", {"val": ["w"]}]})],
        &["g"],
        true,
    );
    let call = plan.nodes.iter().find(|n| n.kind == "r8.call").unwrap();
    assert_eq!(call.status, Status::Failed);
    assert_eq!((call.meta.group, call.meta.row), (Some(1), Some(1)));
    // A failed stage holds the time that it ran.
    assert!(call.t_end.unwrap() >= call.t_start.unwrap());
    assert!(call.meta.busy.unwrap() >= 0.0);
    assert_eq!(plan.nodes[0].status, Status::Failed);
}

#[test]
fn a_key_that_is_no_column_fails_the_group_stage() {
    let plan = traced(&[json!({"val": ["w"]})], &["nope"], false);
    assert_eq!(
        statuses(&plan),
        vec![
            ("r8set".to_string(), Status::Failed),
            ("r8.check".to_string(), Status::Completed),
            ("r8.group".to_string(), Status::Failed),
        ]
    );
    let plan = traced(&[json!({"val": ["nope"]})], &[], false);
    assert_eq!(plan.nodes[2].kind, "r8.compile");
    assert_eq!(plan.nodes[2].status, Status::Failed);
}

/// A table of `MANY` rows of `ns::N`: `n` is missing in every 7th row, `NaN`
/// in every 5th other row, and a number elsewhere; `g` is `a` in the first
/// row of every 35 and `b` elsewhere.
fn nan_arrays() -> Tree {
    let na = f64::from_bits(rtemis_r8::abi::NA_DOUBLE_BITS);
    let n = (0..MANY)
        .map(|i| match i {
            i if i % 7 == 3 => na,
            i if i % 5 == 1 => f64::NAN,
            i => i as f64,
        })
        .collect();
    Tree::Object(
        vec![
            ("$length".into(), Tree::Num(Number::U64(MANY as u64))),
            (
                "g".into(),
                Tree::Array(
                    (0..MANY)
                        .map(|i| Tree::Str(if i % 35 == 0 { "a" } else { "b" }.into()))
                        .collect(),
                ),
            ),
            ("n".into(), Tree::Doubles(n)),
        ]
        .into_boxed_slice(),
    )
}

/// The columns of `exprs` over `nan_arrays()` on `threads` threads, by `by`,
/// as the bits of their cells, with what the writers found.
fn nan_columns(exprs: &[Value], by: &[&str], summary: bool, threads: usize) -> Vec<Bits> {
    let docs = docs();
    let q = QualifiedName::parse("ns::N").unwrap();
    let Some(TypeDef::Table(def)) = docs.find(&q).cloned() else {
        panic!("a table")
    };
    let table = nan_arrays();
    let logic: Vec<Logic> = exprs
        .iter()
        .map(|e| Logic::from_value(e).unwrap())
        .collect();
    let refs: Vec<&Logic> = logic.iter().collect();
    let mut buffers = Buffers(vec![None; exprs.len()]);
    let out = compute_into(
        JsonOf::of(TreeRef::new(&table)),
        &def,
        by,
        &refs,
        &[],
        &docs,
        &NoFunctions,
        summary,
        threads,
        &mut buffers,
        None,
    )
    .unwrap();
    out.columns
        .iter()
        .enumerate()
        .map(|(at, c)| {
            let cells: Vec<f64> = match (&c.data, &buffers.0[at]) {
                (Some(Data::Double(v)), _) | (None, Some(v)) => v.clone(),
                (other, _) => panic!("not doubles: {other:?}"),
            };
            (cells.iter().map(|x| x.to_bits()).collect(), c.non_finite)
        })
        .collect()
}

/// The kind of a cell: `NA` for R's missing double, `NaN` for another
/// `NaN`, and `number` for a number.
fn kind(bits: u64) -> &'static str {
    let x = f64::from_bits(bits);
    if rtemis_r8::access::is_na_real(x) {
        "NA"
    } else if x.is_nan() {
        "NaN"
    } else {
        "number"
    }
}

#[test]
fn a_nan_stays_apart_from_the_missing_cells_in_place_and_on_threads() {
    let n = json!({"val": ["n"]});
    let exprs = [
        json!({"+": [n, 1]}),
        json!({"+": [{"*": [n, 2]}, 1]}),
        json!({"abs": [{"-": [n, n]}]}),
        json!({"^": [n, 2]}),
        json!({"^": [n, 3]}),
        json!({"^": [{"abs": [n]}, 1.7]}),
    ];
    let one = nan_columns(&exprs, &[], false, 1);
    let four = nan_columns(&exprs, &[], false, 4);
    assert_eq!(one, four);
    for (cells, found) in &four {
        for (i, &bits) in cells.iter().enumerate() {
            let expected = match i {
                i if i % 7 == 3 => "NA",
                i if i % 5 == 1 => "NaN",
                _ => "number",
            };
            assert_eq!(kind(bits), expected, "row {i}");
        }
        // The writers find the `NaN`, so that a column type that refuses it
        // is checked.
        assert_eq!(found.map(|f| f.nan), Some(true));
    }
    // An aggregate of the column, read by the kernel over its array: missing
    // where a cell is missing, and a number by `na_rm`, which leaves out the
    // missing cells and the `NaN`.
    let summaries = [
        json!({"sum": [n]}),
        json!({"max": [n]}),
        json!({"mean": [{"na_rm": [n]}]}),
    ];
    let sums = nan_columns(&summaries, &[], true, 4);
    assert_eq!(kind(sums[0].0[0]), "NA");
    assert_eq!(kind(sums[1].0[0]), "NA");
    assert_eq!(kind(sums[2].0[0]), "number");
    assert_eq!(sums, nan_columns(&summaries, &[], true, 1));
    // Group `a` holds rows 0, 35, 70, ...: row 35k is missing where 35k % 7
    // is 3, which never holds, and `NaN` where 35k % 5 is 1, which never
    // holds; group `b` holds both.
    let by = nan_columns(&summaries, &["g"], true, 4);
    assert_eq!(kind(by[0].0[0]), "number");
    assert_eq!(kind(by[0].0[1]), "NA");
}

/// The columns of a run as the host's buffers receive them, and as the core
/// holds them, or the errors.
type Both = (Result<Vec<Bits>, String>, Result<Vec<Vec<u64>>, String>);

/// The columns of `exprs` over `table`, a table of the type `ns::<name>`, as
/// the host's buffers receive them on `threads` threads, where the kernel
/// writes the blocks whose values are finite, and as the core holds them,
/// evaluated by blocks: the bits of the cells, or the error.
fn kernel_and_blocks(table: &Tree, name: &str, exprs: &[Value], threads: usize) -> Both {
    let docs = docs();
    let q = QualifiedName::parse(&format!("ns::{name}")).unwrap();
    let Some(TypeDef::Table(def)) = docs.find(&q).cloned() else {
        panic!("a table")
    };
    let logic: Vec<Logic> = exprs
        .iter()
        .map(|e| Logic::from_value(e).unwrap())
        .collect();
    let refs: Vec<&Logic> = logic.iter().collect();
    let mut buffers = Buffers(vec![None; exprs.len()]);
    let written = compute_into(
        JsonOf::of(TreeRef::new(table)),
        &def,
        &[],
        &refs,
        &[],
        &docs,
        &NoFunctions,
        false,
        threads,
        &mut buffers,
        None,
    )
    .map(|out| {
        out.columns
            .iter()
            .enumerate()
            .map(|(at, c)| {
                let cells = buffers.0[at].as_ref().expect("a column in the buffer");
                (cells.iter().map(|x| x.to_bits()).collect(), c.non_finite)
            })
            .collect()
    })
    .map_err(|e| format!("{e:?}"));
    let held = compute(
        JsonOf::of(TreeRef::new(table)),
        &def,
        &[],
        &refs,
        &[],
        &docs,
        &NoFunctions,
        false,
        1,
    )
    .map(|out| {
        out.columns
            .iter()
            .map(|c| match &c.data {
                Some(Data::Double(v)) => v.iter().map(|x| x.to_bits()).collect(),
                other => panic!("not doubles: {other:?}"),
            })
            .collect()
    })
    .map_err(|e| format!("{e:?}"));
    (written, held)
}

/// What a column's cells hold beyond numbers and missing cells.
fn found(cells: &[u64]) -> NonFinite {
    let mut f = NonFinite::default();
    for &bits in cells {
        let x = f64::from_bits(bits);
        f.infinite |= x.is_infinite();
        f.nan |= x.is_nan() && !rtemis_r8::access::is_na_real(x);
    }
    f
}

/// Each expression alone, so that each error is its own.
fn same_by_kernel_and_blocks(table: &Tree, name: &str, exprs: &[Value]) {
    for e in exprs {
        let e = std::slice::from_ref(e);
        for threads in [1, 4] {
            let (written, held) = kernel_and_blocks(table, name, e, threads);
            match (written, held) {
                (Ok(w), Ok(h)) => {
                    let (cells, non_finite) = &w[0];
                    assert_eq!(cells, &h[0], "{e:?} on {threads} threads");
                    assert_eq!(
                        *non_finite,
                        Some(found(&h[0])),
                        "{e:?} on {threads} threads"
                    );
                }
                (w, h) => assert_eq!(w.map(|_| ()), h.map(|_| ()), "{e:?} on {threads} threads"),
            }
        }
    }
}

#[test]
fn the_kernel_writes_the_cells_and_errors_of_the_evaluation_by_blocks() {
    let w = json!({"val": ["w"]});
    let h = json!({"val": ["h"]});
    let d = json!({"val": ["d"]});
    let exprs = [
        json!({"+": [w, 1]}),
        json!({"-": [1, w]}),
        json!({"+": [{"*": [w, w]}, 1]}),
        json!({"/": [{"-": [w, h]}, {"+": [h, w]}]}),
        json!({"-": [w]}),
        json!({"abs": [{"-": [w, 90]}]}),
        json!({"^": [h, 2]}),
        json!({"*": [{"^": [w, 2]}, {"-": [d]}]}),
        json!({"+": [w, h, d, 2]}),
        json!({"-": [{"*": [2, w]}, {"/": [d, 4]}, {"*": [h, h]}]}),
        // Missing cells of `h` in every 7th row.
        json!({"*": [h, 3]}),
        // Zero divisors in two rows, and in blocks with missing cells.
        json!({"/": [w, d]}),
        json!({"/": [{"*": [w, 0]}, {"-": [d, d]}]}),
        json!({"/": [h, d]}),
        // A `NaN` of infinities and a missing cell of `h`, made a quiet
        // `NaN` by a product, in one row: missing, whichever operand's `NaN`
        // the processor keeps.
        json!({"+": [{"-": [{"*": [w, 1e307]}, {"*": [w, 1e307]}]}, {"*": [h, 2]}]}),
        // Infinities in the first and the last blocks alone, so that blocks
        // of finite values follow blocks with infinities, and blocks with
        // infinities follow them.
        json!({"*": [{"abs": [{"-": [d, 150_001]}]}, 1e304]}),
        // Values whose sums overflow, infinities, and an infinity that a
        // later step makes finite.
        json!({"*": [w, 1e306]}),
        json!({"*": [{"*": [w, 1e306]}, 100]}),
        json!({"/": [1, {"*": [{"*": [w, 1e306]}, 100]}]}),
    ];
    same_by_kernel_and_blocks(&arrays(), "T", &exprs);
    let n = json!({"val": ["n"]});
    let nan = [
        json!({"+": [n, 1]}),
        json!({"-": [{"*": [n, n]}, n]}),
        json!({"abs": [{"-": [n]}]}),
        json!({"/": [n, {"+": [n, 1]}]}),
    ];
    same_by_kernel_and_blocks(&nan_arrays(), "N", &nan);
}

/// A table of `MANY` rows of `ns::S`, whose column `s` is missing in some
/// blocks of 4,096 rows alone: in every 5th row of the blocks 10 to 12, in one
/// row of block 20, and in every 9th row from row 200,000; `s` is `1e300` in
/// row 45,000 and row 50,000, blocks with missing cells, in row 150,000, a
/// block without, and in row 210,000.
fn sparse_arrays() -> Tree {
    let na = f64::from_bits(rtemis_r8::abi::NA_DOUBLE_BITS);
    let s = (0..MANY)
        .map(|i| match i {
            45_000 | 50_000 | 150_000 | 210_000 => 1e300,
            40_960..53_248 if i % 5 == 2 => na,
            81_937 => na,
            200_000.. if i % 9 == 0 => na,
            i => 1.0 + (i % 11) as f64,
        })
        .collect();
    Tree::Object(
        vec![
            ("$length".into(), Tree::Num(Number::U64(MANY as u64))),
            (
                "w".into(),
                Tree::Doubles((0..MANY).map(|i| 40.0 + (i % 97) as f64).collect()),
            ),
            ("s".into(), Tree::Doubles(s)),
        ]
        .into_boxed_slice(),
    )
}

/// Blocks with missing cells after blocks without, and blocks without after
/// blocks with, so that the last step of the kernel writes the values alone and
/// writes R's missing double as it computes them; with infinities and a `NaN`
/// of infinities in blocks of each.
#[test]
fn the_kernel_writes_the_cells_of_the_evaluation_by_blocks_where_missing_cells_come_and_go() {
    let w = json!({"val": ["w"]});
    let s = json!({"val": ["s"]});
    let squares = json!({"*": [s, s]});
    let exprs = [
        json!({"+": [s, 1]}),
        json!({"+": [squares, 1]}),
        json!({"-": [s]}),
        json!({"abs": [{"-": [s, 5]}]}),
        json!({"^": [s, 2]}),
        json!({"/": [w, s]}),
        json!({"/": [s, w]}),
        json!({"-": [squares, squares]}),
        json!({"*": [{"-": [squares, squares]}, w]}),
        json!({"*": [{"*": [w, 1e306]}, s]}),
    ];
    same_by_kernel_and_blocks(&sparse_arrays(), "S", &exprs);
}
