//! `NaN`, missing cells, and refusals of calculations: random expressions over the operators
//! that take or give `NaN` have one answer whether a table is computed whole or by its parts,
//! by the kernels or by blocks, and on 1, 2, or 4 threads.
//!
//! The parts are single rows for an expression that reads its own row, and groups for one
//! with aggregates. The values are compared by their bits, a refusal and a message by their
//! rows, their count, and their cause.

mod common;

use std::sync::Arc;

use rtemis_r8::access::{Json, is_na_real};
use rtemis_r8::ir::{FieldDef, Logic};
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::problem::Neutral;
use rtemis_r8::rules::{
    Computed, ComputedError, DocumentSet, ExprPlace, NoLookup, NoSession, Scalar, Undefined,
    evaluate_computed_access, parse,
};
use rtemis_r8::table::owned::{Assignment, ColumnNames, OwnedColumn, Settings, Table, Values};
use serde_json::{Value, json};

const NAN: f64 = f64::NAN;
const INF: f64 = f64::INFINITY;
/// The double of a missing cell, and the integer.
const NA: f64 = f64::from_bits(rtemis_r8::abi::NA_DOUBLE_BITS);
const NA_INTEGER: i32 = i32::MIN;
/// The rows of a block of an evaluation.
const BLOCK: usize = 4_096;
/// The fewest rows of which an evaluation takes 4 threads, and the ends of the ranges of 2
/// and of 4.
const MANY: usize = 4 << 16;

/// The expressions of each test, 400, or those of `R8_NAN_ROUNDS` for a longer search, which
/// draws others.
fn rounds() -> usize {
    let stated = std::env::var("R8_NAN_ROUNDS").ok();
    stated.and_then(|n| n.parse().ok()).unwrap_or(400)
}

struct Random(u64);

impl Random {
    fn next(&mut self, n: usize) -> usize {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        (self.0 >> 11) as usize % n
    }
    fn of<'a, T>(&mut self, xs: &'a [T]) -> &'a T {
        &xs[self.next(xs.len())]
    }
}

/// A row: two doubles and an integer.
type Row = (f64, f64, i32);

/// Rows of numbers alone, and rows with a cell that has no number, no whole one, or none
/// that is finite.
const PLAIN: [Row; 4] = [(1.0, 2.0, 1), (4.0, 1.0, 2), (2.0, 4.0, 3), (3.0, 3.0, 1)];
const X: [f64; 10] = [NAN, NAN, NAN, NA, NA, NA, 0.0, -1.5, INF, 3e9];
const I: [i32; 4] = [NA_INTEGER, 0, 1, -2];

/// The rows of a table with the place in `kinds` of each: the kinds after [`PLAIN`] stand at
/// the edges of blocks and of the ranges of threads, and here and there.
struct Rows {
    kinds: Vec<Row>,
    of: Vec<usize>,
}

fn rows(r: &mut Random, n: usize) -> Rows {
    let mut kinds = PLAIN.to_vec();
    // Of few kinds, a block holds one of them alone.
    let most = *r.of(&[2, 3, 8]);
    for _ in 0..1 + r.next(most) {
        let plain = *r.of(&PLAIN);
        let kind = (*r.of(&X), *r.of(&X), *r.of(&I));
        kinds.push(match r.next(4) {
            0 => (kind.0, plain.1, plain.2),
            1 => (plain.0, kind.1, plain.2),
            2 => (kind.0, kind.1, plain.2),
            _ => kind,
        });
    }
    let mut of: Vec<usize> = (0..n).map(|_| r.next(PLAIN.len())).collect();
    let edges = [0, BLOCK, 2 * BLOCK, n / 4, n / 2, 3 * (n / 4), n];
    let near = edges
        .into_iter()
        .flat_map(|e| [e.wrapping_sub(1), e, e + 1]);
    let places: Vec<usize> = near.chain((0..4).map(|_| r.next(n))).collect();
    for at in places.into_iter().filter(|&at| at < n) {
        if r.next(3) > 0 {
            of[at] = PLAIN.len() + r.next(kinds.len() - PLAIN.len());
        }
    }
    Rows { kinds, of }
}

/// The table of `rows`, with a column `p` that is true and the groups `g`.
fn table(rows: &[Row], g: &[i32]) -> Table {
    let columns = vec![
        OwnedColumn::Double(rows.iter().map(|r| r.0).collect::<Vec<_>>().into()),
        OwnedColumn::Double(rows.iter().map(|r| r.1).collect::<Vec<_>>().into()),
        OwnedColumn::Integer(rows.iter().map(|r| r.2).collect::<Vec<_>>().into()),
        OwnedColumn::Integer(g.to_vec().into()),
    ];
    let names = Arc::new(ColumnNames::from_iter(["x", "y", "i", "g"]));
    let meta = Arc::new(TableMetadata::empty(columns.len()));
    Table::new(rows.len(), names, columns, meta).unwrap()
}

/// A number of a row, of the operations that the kernels compute where `kernel`; with
/// aggregates over the row's group where `grouped`.
fn number(r: &mut Random, depth: usize, kernel: bool, grouped: bool) -> String {
    if depth == 0 || r.next(8) == 0 {
        return match r.next(8) {
            0 => r.of(&["0.0", "1.0", "2.5", "-2.0"]).to_string(),
            1 => "i".into(),
            k if k % 2 == 0 => "x".into(),
            _ => "y".into(),
        };
    }
    if grouped && r.next(3) == 0 {
        return aggregate(r, depth - 1);
    }
    let of = |r: &mut Random| number(r, depth - 1, kernel, grouped);
    match r.next(if kernel { 8 } else { 18 }) {
        0 => format!("({} + {})", of(r), of(r)),
        1 => format!("({} - {})", of(r), of(r)),
        2 => format!("({} * {})", of(r), of(r)),
        3 | 4 => format!("({} / {})", of(r), of(r)),
        5 => format!("{}({})", r.of(&["abs", "-"]), of(r)),
        6 => format!("as_integer({})", of(r)),
        7 => format!("as_double({})", of(r)),
        8 => format!("({} % {})", of(r), of(r)),
        9 => format!("floor_div({}, {})", of(r), of(r)),
        10 => format!("({} ^ {})", of(r), r.of(&["2.0", "0.5", "0.0", "-1.0"])),
        11 | 12 => {
            let f = r.of(&["sqrt", "log", "log2", "log10", "log1p", "exp"]);
            format!("{f}({})", of(r))
        }
        13 => format!(
            "{}({})",
            r.of(&["round", "floor", "ceiling", "trunc"]),
            of(r)
        ),
        14 => format!("nan_to_missing({})", of(r)),
        15 => format!("coalesce({}, {})", of(r), of(r)),
        16 => format!("{}({}, {})", r.of(&["pmin", "pmax"]), of(r), of(r)),
        _ => {
            let condition = logical(r, depth - 1, grouped);
            let a = number(r, depth - 1, kernel, grouped);
            let b = match r.next(4) {
                0 => "missing".into(),
                _ => number(r, depth - 1, kernel, grouped),
            };
            format!("(if {condition} {{ {a} }} else {{ {b} }})")
        }
    }
}

fn logical(r: &mut Random, depth: usize, grouped: bool) -> String {
    let compare = *r.of(&["<", "<=", ">", ">="]);
    if depth == 0 {
        let compare = *r.of(&[compare, "==", "!="]);
        return format!(
            "{} {compare} {}",
            r.of(&["x", "y"]),
            r.of(&["1.0", "y", "x"])
        );
    }
    let d = depth - 1;
    match r.next(8) {
        0 => format!("({} && {})", logical(r, d, grouped), logical(r, d, grouped)),
        1 => format!("({} || {})", logical(r, d, grouped), logical(r, d, grouped)),
        2 => format!("!({})", logical(r, d, grouped)),
        3 | 4 => {
            let test = *r.of(&["is_nan", "is_missing", "is_finite"]);
            format!("{test}({})", number(r, d, false, grouped))
        }
        _ => {
            let (a, b) = (number(r, d, false, grouped), number(r, d, false, grouped));
            format!("({a} {compare} {b})")
        }
    }
}

/// An aggregate over the rows of a group.
fn aggregate(r: &mut Random, depth: usize) -> String {
    let skip = *r.of(&["", ", skip_missing = true"]);
    match r.next(12) {
        0 => "n()".into(),
        1 | 2 => format!("count({}{skip})", logical(r, depth, false)),
        3 => format!(
            "cor({}, {}{skip})",
            number(r, depth, false, false),
            number(r, depth, false, false)
        ),
        4 => format!("quantile({}, 0.3{skip})", number(r, depth, false, false)),
        _ => {
            let f = r.of(&["sum", "mean", "median", "min", "max", "sd", "first", "last"]);
            format!("{f}({}{skip})", number(r, depth, false, false))
        }
    }
}

/// A cell of a result: numbers by their bits, and every `NaN` as one.
#[derive(Debug, Clone, Copy, PartialEq)]
enum Cell {
    Missing,
    NotANumber,
    Number(u64),
    Logical(bool),
}

fn cell_of(x: f64) -> Cell {
    match x {
        x if is_na_real(x) => Cell::Missing,
        x if x.is_nan() => Cell::NotANumber,
        x => Cell::Number(x.to_bits()),
    }
}

/// The rows of a refusal or of a message: the first, their number, and the cause in the
/// first.
#[derive(Debug, Clone, PartialEq)]
struct Found {
    first: usize,
    count: usize,
    cause: Option<Undefined>,
}

/// What a calculation gives.
#[derive(Debug, Clone, PartialEq)]
enum Answer {
    Cells {
        cells: Vec<Cell>,
        nan: Vec<Found>,
        compared: Vec<Found>,
    },
    Refused {
        first: usize,
        count: usize,
    },
}

/// The answer of `e` over `x`, by the groups `by`; `None` for an expression that does not
/// compile.
fn answer(x: &Table, e: &Logic, by: &[&str], threads: usize) -> Option<Answer> {
    let r = Assignment {
        column: "r",
        values: Values::Expr(e),
        ty: None,
    };
    let mut settings = Settings::default();
    settings.threads = threads;
    let (made, notes) = match x.assign(&[r], by, &settings) {
        Ok(made) => made,
        Err(why) => {
            let refused = (why.diagnostic(&Neutral).code == "expression_no_value").then_some(());
            // A refusal of an expression by groups states no rows.
            let rows = why.rows_without_value();
            return refused.map(|()| Answer::Refused {
                first: rows.map_or(0, |r| r.row),
                count: rows.map_or(0, |r| r.count),
            });
        }
    };
    let cells = match made.columns().last().unwrap() {
        OwnedColumn::Double(x) => x.iter().map(|&x| cell_of(x)).collect(),
        OwnedColumn::Integer(x) => x
            .iter()
            .map(|&x| match x {
                NA_INTEGER => Cell::Missing,
                x => cell_of(f64::from(x)),
            })
            .collect(),
        OwnedColumn::Logical(x) => (x.cells().iter())
            .map(|&x| match x {
                NA_INTEGER => Cell::Missing,
                x => Cell::Logical(x == 1),
            })
            .collect(),
        x => panic!("{x:?}"),
    };
    let found = |first: u64, count: u64, cause: Option<Undefined>| Found {
        first: first as usize,
        count: count as usize,
        cause,
    };
    let nan = notes.nan_results.iter();
    let compared = notes.comparisons_nan.iter();
    Some(Answer::Cells {
        cells,
        nan: nan
            .map(|n| found(n.first, n.count, Some(n.cause)))
            .collect(),
        compared: compared.map(|n| found(n.first, n.count, n.cause)).collect(),
    })
}

/// The one of `found`, each of a part of a table: the count of all, and the first of them
/// with its cause.
fn joined(found: impl Iterator<Item = Found>) -> Option<Found> {
    found.reduce(|a, b| Found {
        count: a.count + b.count,
        ..if a.first <= b.first { a } else { b }
    })
}

/// The answer over the whole table by those of its groups, of which `rows` gives the rows of
/// each.
fn of_parts(parts: Vec<Answer>, rows: &[Vec<usize>], n: usize) -> Answer {
    let mut refused: Option<Found> = None;
    let mut cells = vec![Cell::Missing; n];
    let (mut nan, mut compared) = (Vec::new(), Vec::new());
    for (part, rows) in parts.into_iter().zip(rows) {
        let placed = |f: Found| Found {
            first: rows[f.first],
            ..f
        };
        match part {
            Answer::Refused { first, count } => {
                let of_part = placed(Found {
                    first,
                    count,
                    cause: None,
                });
                refused = joined(refused.into_iter().chain([of_part]));
            }
            Answer::Cells {
                cells: made,
                nan: of_nan,
                compared: of_compared,
            } => {
                rows.iter().zip(made).for_each(|(&at, x)| cells[at] = x);
                nan.extend(of_nan.into_iter().map(placed));
                compared.extend(of_compared.into_iter().map(placed));
            }
        }
    }
    if let Some(Found { first, count, .. }) = refused {
        return Answer::Refused { first, count };
    }
    Answer::Cells {
        cells,
        nan: joined(nan.into_iter()).into_iter().collect(),
        compared: joined(compared.into_iter()).into_iter().collect(),
    }
}

/// The answer over the rows of which `kinds` gives the answer of each kind, alone, and `of`
/// the kind of each.
fn of_rows(kinds: &[Answer], of: &[usize]) -> Answer {
    // The rows of the kinds with a message, or with a refusal.
    let found = |of_kind: &dyn Fn(&Answer) -> Option<Option<Undefined>>| {
        let causes: Vec<_> = kinds.iter().map(of_kind).collect();
        let mut found: Option<Found> = None;
        for (row, &k) in of.iter().enumerate() {
            if let Some(cause) = causes[k] {
                let first = Found {
                    first: row,
                    count: 0,
                    cause,
                };
                found.get_or_insert(first).count += 1;
            }
        }
        found
    };
    let refused = |a: &Answer| matches!(a, Answer::Refused { .. }).then_some(None);
    if let Some(Found { first, count, .. }) = found(&refused) {
        return Answer::Refused { first, count };
    }
    let cells: Vec<Cell> = (kinds.iter())
        .map(|a| match a {
            Answer::Cells { cells, .. } => cells[0],
            Answer::Refused { .. } => Cell::Missing,
        })
        .collect();
    let nan = |a: &Answer| match a {
        Answer::Cells { nan, .. } => nan.first().map(|f| f.cause),
        Answer::Refused { .. } => None,
    };
    let compared = |a: &Answer| match a {
        Answer::Cells { compared, .. } => compared.first().map(|f| f.cause),
        Answer::Refused { .. } => None,
    };
    Answer::Cells {
        cells: of.iter().map(|&k| cells[k]).collect(),
        nan: found(&nan).into_iter().collect(),
        compared: found(&compared).into_iter().collect(),
    }
}

fn logic(text: &str) -> Logic {
    parse(text, ExprPlace::Calculation, &NoSession).unwrap_or_else(|e| panic!("{text}: {e:?}"))
}

/// The first place where `a` and `b` differ, for the message of a failure.
fn difference(a: &Answer, b: &Answer) -> String {
    if let (Answer::Cells { cells: a, .. }, Answer::Cells { cells: b, .. }) = (a, b)
        && let Some(at) = (0..a.len()).find(|&i| a[i] != b[i])
    {
        return format!("row {at}: {:?} and {:?}", a[at], b[at]);
    }
    let short = |x: &Answer| match x {
        Answer::Cells { nan, compared, .. } => format!("NaN {nan:?}, compared {compared:?}"),
        x => format!("{x:?}"),
    };
    format!("{}\n and {}", short(a), short(b))
}

/// The value of `e` for one row, read as a value; `made`, that of a table, for an expression
/// that a value does not take.
fn of_value(
    e: &Logic,
    row: Row,
    target: &FieldDef,
    fields: &[FieldDef],
    made: Option<Cell>,
) -> Option<Cell> {
    let double = |x: f64| match x {
        x if is_na_real(x) => Value::Null,
        x if x.is_nan() => json!("NaN"),
        INF => json!("Infinity"),
        x => json!(x),
    };
    let i = Some(row.2).filter(|&i| i != NA_INTEGER);
    let value = json!({"x": double(row.0), "y": double(row.1), "i": i});
    let docs = DocumentSet::from(Vec::new());
    match evaluate_computed_access(e, fields, &docs, target, Json::new(&value)) {
        Ok(None | Some(Computed::Scalar(Scalar::Null))) => Some(Cell::Missing),
        Ok(Some(Computed::Scalar(Scalar::Num(x)))) => Some(cell_of(x)),
        Ok(Some(Computed::Scalar(Scalar::Bool(x)))) => Some(Cell::Logical(x)),
        Ok(Some(_)) => panic!("a field: {e:?}"),
        // `is_missing()` of a field alone reads rows, and no value has it.
        Err(ComputedError::Compile(_)) => made,
        Err(_) => None,
    }
}

fn field(name: &str, kind: &str) -> FieldDef {
    let ty = json!({"kind": "option", "inner": {"kind": kind}});
    common::from_value(json!({"name": name, "type": ty}), &NoLookup).unwrap()
}

#[test]
fn a_calculation_of_a_row_is_the_same_by_kernel_by_block_and_on_every_thread() {
    let mut r = Random(0x9e37_79b9_7f4a_7c18 + rounds() as u64);
    let fields = [
        field("x", "double"),
        field("y", "double"),
        field("i", "integer"),
    ];
    let targets = [field("made", "double"), field("made", "logical")];
    let (mut refused, mut nan, mut compared, mut left_out) = (0, 0, 0, 0);
    for k in 0..rounds() {
        let many = k % 24 == 0;
        let n = match many {
            true => MANY + 1 + r.next(3),
            false => *r.of(&[BLOCK, BLOCK + 1, 2 * BLOCK + 1, 3 * BLOCK]),
        };
        let Rows { kinds, of } = rows(&mut r, n);
        let cells: Vec<Row> = of.iter().map(|&k| kinds[k]).collect();
        let is_logical = r.next(4) == 0;
        let kernel = r.next(2) == 0;
        let text = match is_logical {
            true => logical(&mut r, 3, false),
            // The last step of a kernel refuses a value.
            false if kernel && r.next(3) == 0 => {
                let depth = r.next(2);
                format!(
                    "as_double(as_integer({}))",
                    number(&mut r, depth, true, false)
                )
            }
            false => number(&mut r, 3, kernel, false),
        };
        let e = logic(&text);
        let x = table(&cells, &vec![1; n]);
        let what = |how: &str| format!("{text}\n{how}, {n} rows of {kinds:?}");

        let one = |&row: &Row| answer(&table(&[row], &[1]), &e, &[], 1);
        let Some(singles) = kinds.iter().map(one).collect::<Option<Vec<_>>>() else {
            assert_eq!(answer(&x, &e, &[], 1), None, "{}", what("not compiled"));
            left_out += 1;
            continue;
        };
        // Multiplied by 1, a number is computed and no field of the value.
        let of_one = match is_logical {
            true => e.clone(),
            false => logic(&format!("1.0 * {text}")),
        };
        // Arithmetic over a value refuses the constant `missing`.
        let is_read = |_: &(&Answer, &Row)| !text.contains("missing }");
        for (single, &row) in singles.iter().zip(&kinds).filter(is_read) {
            let made = match single {
                Answer::Cells { cells, .. } => Some(cells[0]),
                Answer::Refused { .. } => None,
            };
            let target = &targets[usize::from(is_logical)];
            // A column of integers holds no negative zero.
            let unsigned = |x: Cell| match x {
                Cell::Number(x) if f64::from_bits(x) == 0.0 => Cell::Number(0),
                x => x,
            };
            let made = made.map(unsigned);
            let value = of_value(&of_one, row, target, &fields, made).map(unsigned);
            assert_eq!(value, made, "{}", what(&format!("as a value, {row:?}")));
        }
        let expected = of_rows(&singles, &of);
        match &expected {
            Answer::Refused { .. } => refused += 1,
            Answer::Cells {
                nan: a,
                compared: b,
                ..
            } => {
                nan += a.len();
                compared += b.len();
            }
        }
        let by_block = logic(&format!("if g == 1 {{ {text} }} else {{ missing }}"));
        let threads: &[usize] = if many { &[1, 2, 4] } else { &[1] };
        for &threads in threads {
            for (e, how) in [(&e, "whole"), (&by_block, "by blocks")] {
                let made = answer(&x, e, &[], threads).unwrap();
                assert!(
                    made == expected,
                    "{}\n{}",
                    what(&format!("{how} on {threads} threads")),
                    difference(&made, &expected)
                );
            }
        }
    }
    // The expressions reach every answer.
    assert!(
        refused > 20 && nan > 10 && compared > 10 && left_out == 0,
        "{refused} {nan} {compared} {left_out}"
    );
}

#[test]
fn a_calculation_of_a_group_is_that_of_a_table_of_its_rows() {
    let mut r = Random(0xd1b5_4a32_d192_ed03 + rounds() as u64);
    let (mut refused, mut nan, mut compared, mut left_out) = (0, 0, 0, 0);
    for k in 0..rounds() {
        let many = k % 24 == 0;
        let n = match many {
            true => MANY + 1 + r.next(3),
            false => *r.of(&[5, 40, BLOCK, BLOCK + 1]),
        };
        let Rows { kinds, of } = rows(&mut r, n);
        let cells: Vec<Row> = of.iter().map(|&k| kinds[k]).collect();
        // The last group has one row, and the first the most.
        let g: Vec<i32> = (0..n)
            .map(|i| {
                if i == n / 2 {
                    3
                } else {
                    1 + (r.next(3) == 0) as i32
                }
            })
            .collect();
        let text = match r.next(4) {
            0 => logical(&mut r, 3, true),
            _ => number(&mut r, 3, false, true),
        };
        let e = logic(&text);
        let x = table(&cells, &g);
        let what = |how: &str| format!("{text}\n{how}, {n} rows of {kinds:?}");
        let rows_of = |k: i32| (0..n).filter(|&i| g[i] == k).collect::<Vec<_>>();
        let groups: Vec<Vec<usize>> = (1..=3).map(rows_of).filter(|r| !r.is_empty()).collect();
        let one = |rows: &Vec<usize>| {
            let cells: Vec<Row> = rows.iter().map(|&i| cells[i]).collect();
            answer(&table(&cells, &vec![1; rows.len()]), &e, &[], 1)
        };
        let Some(parts) = groups.iter().map(one).collect::<Option<Vec<_>>>() else {
            left_out += 1;
            continue;
        };
        let expected = of_parts(parts, &groups, n);
        // A message of each condition, and one refusal of the first aggregate that has no
        // value: neither states which one of a part is that of another.
        let comparable = |a: Answer| match a {
            Answer::Refused { .. } => Answer::Refused { first: 0, count: 0 },
            Answer::Cells {
                cells,
                nan,
                compared,
            } => Answer::Cells {
                cells,
                nan,
                compared: joined(compared.into_iter())
                    .map(|f| Found { cause: None, ..f })
                    .into_iter()
                    .collect(),
            },
        };
        let expected = comparable(expected);
        match &expected {
            Answer::Refused { .. } => refused += 1,
            Answer::Cells {
                nan: a,
                compared: b,
                ..
            } => {
                nan += a.len();
                compared += b.len();
            }
        }
        let first = answer(&x, &e, &["g"], 1).unwrap();
        let made = comparable(first.clone());
        assert!(
            made == expected,
            "{}\n{}",
            what("by group"),
            difference(&made, &expected)
        );
        for threads in if many { &[2, 4][..] } else { &[] } {
            let made = answer(&x, &e, &["g"], *threads).unwrap();
            assert!(
                made == first,
                "{}\n{}",
                what(&format!("by group on {threads} threads")),
                difference(&made, &first)
            );
        }
    }
    assert!(
        refused > 5 && nan > 10 && compared > 10 && left_out < rounds() / 5,
        "{refused} {nan} {compared} {left_out}"
    );
}
