//! Calls of typed functions in the expressions of table functions: the
//! arguments that the host receives for each group, and the values it gives.

use std::cell::RefCell;

use rtemis_r8::access::Json;
use rtemis_r8::ir::{IrDocument, Literal, Logic, TypeDef};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::calc::{
    Argument, Call, CallFailed, CallValue, Data, Functions, Kind, NotComputed, compute,
};
use rtemis_r8::rules::{
    CallCause, DocumentSet, OperandFault, RowsNotEvaluated, TypeLookup, Undefined,
};
use serde_json::{Value, json};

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
                {"name": "x", "type": {"kind": "double", "allow_missing": true}, "description": "", "unit": "kg"},
                {"name": "k", "type": {"kind": "integer"}, "description": ""}
            ]
        }],
        "functions": [
            {
                "name": "wmean",
                "description": "",
                "params": [
                    {"name": "x", "type": {"kind": "vec", "element": {"kind": "double", "allow_missing": true}}},
                    {"name": "w", "type": {"kind": "vec", "element": {"kind": "double"}}},
                    {"name": "shift", "type": {"kind": "double"}, "default": 0}
                ],
                "return_type": {"kind": "double", "allow_missing": true}
            },
            {
                "name": "label",
                "description": "",
                "params": [
                    {"name": "x", "type": {"kind": "vec", "element": {"kind": "character"}}}
                ],
                "return_type": {"kind": "character"}
            },
            {
                "name": "short",
                "description": "",
                "params": [{"name": "x", "type": {"kind": "vec", "element": {"kind": "integer"}}}],
                "return_type": {"kind": "double"}
            },
            {
                "name": "wrong",
                "description": "",
                "params": [{"name": "x", "type": {"kind": "vec", "element": {"kind": "integer"}}}],
                "return_type": {"kind": "double"}
            }
        ]
    });
    DocumentSet::from(vec![
        IrDocument::from_json(&ir.to_string(), &rtemis_r8::rules::NoLookup).unwrap(),
    ])
}

fn input() -> Value {
    json!({
        "$length": 5,
        "g": ["b", "a", "b", "a", "b"],
        "x": [1.0, 2.0, null, 4.0, 5.0],
        "k": [1, 2, 3, 4, 5]
    })
}

/// A host whose functions read the input's columns, and that records each
/// call's arguments.
struct Host {
    input: Value,
    seen: RefCell<Vec<String>>,
}

impl Host {
    fn numbers(&self, a: &Argument<'_>) -> Vec<Option<f64>> {
        match a {
            Argument::Column { name, rows } => rows
                .iter()
                .map(|&r| self.input[*name][r as usize].as_f64())
                .collect(),
            Argument::Cells {
                data: Data::Double(v),
                rows,
                ..
            } => rows
                .iter()
                .map(|&r| Some(v[r as usize]).filter(|x| !x.is_nan()))
                .collect(),
            Argument::Cells {
                data: Data::Integer(v),
                rows,
                ..
            } => rows.iter().map(|&r| v[r as usize].map(f64::from)).collect(),
            other => panic!("not cells: {other:?}"),
        }
    }
}

impl Functions for Host {
    fn call(
        &self,
        function: &QualifiedName,
        calls: &[Call<'_>],
    ) -> Result<Vec<CallValue>, CallFailed> {
        // `short` gives no value; `wrong` gives a text for its number.
        match function.to_string().as_str() {
            "ns::short" => return Ok(Vec::new()),
            "ns::wrong" => return Ok(vec![CallValue::Text("a".to_string()); calls.len()]),
            _ => {}
        }
        calls
            .iter()
            .enumerate()
            .map(|(at, args)| {
                self.one(function, args)
                    .map_err(|message| CallFailed { at, message })
            })
            .collect()
    }
}

impl Host {
    fn one(
        &self,
        function: &QualifiedName,
        args: &[(&str, Argument<'_>)],
    ) -> Result<CallValue, String> {
        let names: Vec<&str> = args.iter().map(|(n, _)| *n).collect();
        self.seen
            .borrow_mut()
            .push(format!("{function}({})", names.join(", ")));
        match function.to_string().as_str() {
            "ns::wmean" => {
                let x = self.numbers(&args[0].1);
                let w = self.numbers(&args[1].1);
                let shift = match args[2].1 {
                    Argument::Constant(Logic::Integer(i)) => f64::from(*i),
                    Argument::Constant(Logic::Double(d)) => d.get(),
                    Argument::Default(Literal::Double(d)) => d.get(),
                    ref other => panic!("not a constant: {other:?}"),
                };
                if x.iter().any(Option::is_none) {
                    return Ok(CallValue::Missing);
                }
                let total: f64 = w.iter().map(|w| w.unwrap()).sum();
                if total == 0.0 {
                    return Err("the weights sum to 0".to_string());
                }
                let s: f64 = x.iter().zip(&w).map(|(x, w)| x.unwrap() * w.unwrap()).sum();
                Ok(CallValue::Number(s / total + shift))
            }
            "ns::label" => match args[0].1 {
                Argument::Column { name, rows } => Ok(CallValue::Text(
                    rows.iter()
                        .map(|&r| self.input[name][r as usize].as_str().unwrap())
                        .collect::<Vec<_>>()
                        .join(""),
                )),
                ref other => panic!("not a column: {other:?}"),
            },
            other => Err(format!("no function {other}")),
        }
    }
}

fn run(
    exprs: &[Value],
    by: &[&str],
    summary: bool,
) -> (
    Result<rtemis_r8::rules::calc::Outcome, NotComputed>,
    Vec<String>,
) {
    let docs = docs();
    let q = QualifiedName::parse("ns::T").unwrap();
    let Some(TypeDef::Table(def)) = docs.find(&q).cloned() else {
        panic!("a table")
    };
    let input = input();
    let host = Host {
        input: input.clone(),
        seen: RefCell::new(Vec::new()),
    };
    let logic: Vec<Logic> = exprs
        .iter()
        .map(|e| Logic::from_value(e).unwrap())
        .collect();
    let refs: Vec<&Logic> = logic.iter().collect();
    let out = compute(
        Json::new(&input),
        &def,
        by,
        &refs,
        &[],
        &docs,
        &host,
        summary,
        1,
    );
    (out, host.seen.into_inner())
}

fn doubles(out: &rtemis_r8::rules::calc::Outcome, i: usize) -> Vec<Option<f64>> {
    match &out.columns[i].data {
        Some(Data::Double(v)) => v.iter().map(|&x| Some(x).filter(|x| !x.is_nan())).collect(),
        other => panic!("not doubles: {other:?}"),
    }
}

/// The cause of a `NaN` is read from a second evaluation of its rows, over the value that
/// the one call of the function gave.
#[test]
fn a_calculation_that_gives_nan_calls_a_function_once() {
    let k = || json!({"val": ["k"]});
    let of = json!({"call": ["ns::wmean", "x", k(), "w", k()]});
    let root = json!({"sqrt": [{"-": [k(), 4]}]});
    let (out, seen) = run(&[json!({"+": [of, root]})], &[], false);
    let out = out.unwrap();
    assert_eq!(seen, ["ns::wmean(x, w, shift)"]);
    let Some(nan) = &out.columns[0].nan else {
        panic!("{:?}", out.columns[0])
    };
    assert_eq!((nan.found.row, nan.found.count, nan.of), (0, 3, 5));
    assert_eq!(nan.found.cause, rtemis_r8::rules::Undefined::NegativeRoot);
}

#[test]
fn a_summary_calls_the_function_once_for_each_group() {
    let (out, seen) = run(
        &[
            json!({"call": ["ns::wmean", "x", {"val": ["x"]}, "w", {"val": ["k"]}]}),
            json!({"call": ["ns::label", "x", {"val": ["g"]}]}),
        ],
        &["g"],
        true,
    );
    let out = out.unwrap();
    // Group "a" is rows 1 and 3, and "b" rows 0, 2, and 4, of which x is
    // missing in row 2.
    assert_eq!(
        doubles(&out, 0),
        vec![Some((2.0 * 2.0 + 4.0 * 4.0) / 6.0), None]
    );
    assert_eq!(
        out.columns[1].data,
        Some(Data::Character(vec![
            Some("aa".to_string()),
            Some("bbb".to_string())
        ]))
    );
    assert_eq!(out.columns[0].unit, None);
    assert_eq!(
        seen,
        vec![
            "ns::wmean(x, w, shift)",
            "ns::wmean(x, w, shift)",
            "ns::label(x)",
            "ns::label(x)"
        ]
    );
}

#[test]
fn a_call_is_a_term_of_an_expression() {
    // Over all rows, each row's cell less the weighted mean, which an
    // expression argument and a constant give.
    let (out, _) = run(
        &[json!({"-": [
            {"val": ["k"]},
            {"call": ["ns::wmean", "x", {"val": ["k"]}, "w", {"*": [{"val": ["k"]}, 2]}, "shift", 1]}
        ]})],
        &[],
        false,
    );
    let out = out.unwrap();
    let m = (1.0 + 4.0 + 9.0 + 16.0 + 25.0) / 15.0 + 1.0;
    assert_eq!(
        doubles(&out, 0),
        (1..=5).map(|k| Some(f64::from(k) - m)).collect::<Vec<_>>()
    );
}

#[test]
fn a_column_of_every_row_takes_the_value_of_its_group() {
    let (out, _) = run(
        &[json!({"call": ["ns::wmean", "x", {"val": ["k"]}, "w", {"val": ["k"]}]})],
        &["g"],
        false,
    );
    let out = out.unwrap();
    let a = (4.0 + 16.0) / 6.0;
    let b = (1.0 + 9.0 + 25.0) / 9.0;
    assert_eq!(
        doubles(&out, 0),
        vec![Some(b), Some(a), Some(b), Some(a), Some(b)]
    );
}

#[test]
fn an_error_of_a_call_names_the_function_and_the_group() {
    let (out, seen) = run(
        &[
            json!({"call": ["ns::wmean", "x", {"val": ["x"]}, "w", {"-": [{"val": ["k"]}, {"val": ["k"]}]}]}),
        ],
        &["g"],
        true,
    );
    match out {
        Err(NotComputed::Call {
            at,
            function,
            group,
            first_row,
            message,
        }) => {
            assert_eq!((at, function.as_str(), group), (0, "ns::wmean", 0));
            assert_eq!(first_row, Some(1));
            assert_eq!(message, "the weights sum to 0");
        }
        other => panic!("not a call error: {other:?}"),
    }
    // The call stops at the first group.
    assert_eq!(seen.len(), 1);
}

#[test]
fn rules_call_no_function() {
    let docs = docs();
    let q = QualifiedName::parse("ns::T").unwrap();
    let Some(TypeDef::Table(def)) = docs.find(&q).cloned() else {
        panic!("a table")
    };
    let input = input();
    let condition = Logic::from_value(
        &json!({">": [{"call": ["ns::wmean", "x", {"val": ["x"]}, "w", {"val": ["k"]}]}, 0]}),
    )
    .unwrap();
    let nan = rtemis_r8::rules::NanMeaning::Core;
    let err = rtemis_r8::rules::choose_rows(Json::new(&input), &def, &condition, nan, &docs, true)
        .expect_err("a rule refuses a call");
    assert!(format!("{err:?}").contains("rule_call"), "{err:?}");
}

/// The message of a call whose host gives another count of values, or a value
/// of another kind than the function's declared return type.
#[test]
fn a_call_with_values_of_another_count_or_kind_is_refused() {
    let message = |f: &str| match run(&[json!({"call": [f, "x", {"val": ["k"]}]})], &["g"], true).0
    {
        Err(NotComputed::Call { message, .. }) => message,
        other => panic!("not a call error: {other:?}"),
    };
    assert_eq!(message("ns::short"), "the host gives 0 values for 2 calls");
    assert_eq!(
        message("ns::wrong"),
        "the function gives a string, and its declared return type is a double"
    );
}

/// A cell of a call's argument without a value refuses the computation by its
/// row and cause.
#[test]
fn an_argument_without_a_value_is_refused_by_its_row() {
    let (out, seen) = run(
        &[
            json!({"call": ["ns::wmean", "x", {"as_integer": [{"/": [{"val": ["k"]}, 0]}]}, "w", {"val": ["k"]}]}),
        ],
        &[],
        false,
    );
    match out {
        Err(NotComputed::Row { at, error, .. }) => {
            assert_eq!(
                (at, error.row, error.cause),
                (0, 0, Undefined::IntegerOverflow)
            );
        }
        other => panic!("not a row error: {other:?}"),
    }
    assert!(seen.is_empty(), "{seen:?}");
}

/// The evaluator's refusals write the texts that a message states after its
/// subject.
#[test]
fn the_evaluators_refusals_write_their_texts() {
    let call = |cause| RowsNotEvaluated::Call {
        function: "ns::wmean".to_string(),
        group: 1,
        cause,
    };
    let texts = [
        (
            call(CallCause::Host("the weights sum to 0".to_string())),
            "the weights sum to 0",
        ),
        (
            call(CallCause::Count { given: 1, calls: 2 }),
            "the host gives 1 values for 2 calls",
        ),
        (
            RowsNotEvaluated::Row(rtemis_r8::rules::RowError {
                row: 3,
                count: 1,
                cause: Undefined::DivisionByZero,
            }),
            Undefined::DivisionByZero.text(),
        ),
        (
            call(CallCause::Kind {
                given: CallValue::Text("a".to_string()),
                declared: Kind::Double,
            }),
            "the function gives a string, and its declared return type is a double",
        ),
        (
            RowsNotEvaluated::Internal(OperandFault::CompareKinds),
            "the operands of a comparison are of two kinds",
        ),
    ];
    for (e, text) in texts {
        assert_eq!(e.to_string(), text, "{e:?}");
    }
}

/// A table of more rows than `u32::MAX`, which a `usize` of 64 bits counts.
#[cfg(target_pointer_width = "64")]
#[test]
fn the_refusal_of_too_many_rows_states_the_limit() {
    assert_eq!(
        RowsNotEvaluated::TooManyRows(5_000_000_000).to_string(),
        "rows are chosen in a table of at most 4,294,967,295; this one has 5,000,000,000"
    );
}
