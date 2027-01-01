//! Rules over the rows of a table: the evaluation by column gives what the
//! evaluation of each row as a value gives, over random expressions.

mod common;

use std::sync::Arc;

use rtemis_r8::access::Json;
use rtemis_r8::ir::{FieldDef, Logic, RuleDef};
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::rules::{
    Chosen, CompiledRule, Computed, DocumentSet, ExprPlace, NoSession, Outcome, RowRule, Scalar,
    evaluate_computed_access, parse,
};
use rtemis_r8::table::owned::{ColumnNames, OwnedColumn, Settings, Table};
use serde_json::{Value, json};

const ROWS: usize = 1500;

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

fn fields() -> Vec<FieldDef> {
    let option = common::nullable;
    let number = option(json!({"kind": "double"}));
    [
        ("a", number.clone()),
        ("b", number),
        ("i", option(json!({"kind": "integer"}))),
        ("p", option(json!({"kind": "logical"}))),
        ("s", option(json!({"kind": "character"}))),
        ("t", option(json!({"kind": "character"}))),
        ("d", option(json!({"kind": "date"}))),
        ("e", option(json!({"kind": "date"}))),
        (
            "u",
            option(json!({"kind": "posixct", "zone": "Asia/Kathmandu"})),
        ),
        ("c", option(json!({"kind": "civil_datetime"}))),
    ]
    .into_iter()
    .map(|(name, ty)| {
        common::from_value(
            json!({"name": name, "type": ty}),
            &rtemis_r8::rules::NoLookup,
        )
        .unwrap()
    })
    .collect()
}

/// The cells of each column.
fn table(r: &mut Random) -> Value {
    let numbers = [
        json!(null),
        json!("NaN"),
        json!("Infinity"),
        json!("-Infinity"),
        json!(0.0),
        json!(-1.5),
        json!(2.0),
        json!(3.25),
        json!(-0.0),
    ];
    let dates = [
        json!(null),
        json!("2020-01-01"),
        json!("2021-06-01"),
        json!("1969-12-31"),
    ];
    let instants = [
        json!(null),
        json!("2026-01-31T18:14:59.000000Z"),
        json!("2026-01-31T18:15:00.000000Z"),
        json!("1969-12-31T18:29:59.999999Z"),
    ];
    let civil = [
        json!(null),
        json!("2024-02-29T23:30:00.000000"),
        json!("1969-12-31T00:00:00.000000"),
    ];
    let texts = [json!(null), json!("a"), json!("b"), json!("ab"), json!("é")];
    let whole = [json!(null), json!(-2), json!(0), json!(1), json!(7)];
    let flags = [json!(null), json!(true), json!(false)];
    let mut column = |xs: &[Value]| -> Value { (0..ROWS).map(|_| r.of(xs).clone()).collect() };
    json!({
        "$length": ROWS,
        "a": column(&numbers), "b": column(&numbers), "i": column(&whole),
        "p": column(&flags), "s": column(&texts), "t": column(&texts),
        "d": column(&dates), "e": column(&dates),
        "u": column(&instants), "c": column(&civil),
    })
}

fn number(r: &mut Random, depth: usize) -> Value {
    if depth == 0 || r.next(4) == 0 {
        return match r.next(5) {
            0 => json!(*r.of(&[0.0, 1.0, -2.0, 2.5])),
            _ => json!({"val": [*r.of(&["a", "b", "i"])]}),
        };
    }
    let d = depth - 1;
    match r.next(16) {
        0 => json!({"+": [number(r, d), number(r, d)]}),
        1 => json!({"-": [number(r, d), number(r, d)]}),
        2 => json!({"*": [number(r, d), number(r, d)]}),
        3 => json!({"/": [number(r, d), number(r, d)]}),
        4 => json!({"floor_mod": [number(r, d), number(r, d)]}),
        5 => json!({"pmin": [number(r, d), number(r, d), number(r, d)]}),
        6 => json!({"pmax": [number(r, d), number(r, d)]}),
        7 => json!({*r.of(&["abs", "floor", "ceiling", "round", "-"]): [number(r, d)]}),
        12 => json!({"round": [number(r, d), r.next(5) as i64 - 2]}),
        13 => json!({"hour": [{"val": [*r.of(&["u", "c"])]}]}),
        14 => {
            let part = *r.of(&["year", "month", "day", "weekday"]);
            json!({part: [{"val": [*r.of(&["d", "u", "c"])]}]})
        }
        15 => {
            let (x, y) = *r.of(&[("d", "e"), ("u", "u"), ("e", "d")]);
            let between = *r.of(&["days_between", "years_between"]);
            json!({between: [{"val": [x]}, {"val": [y]}]})
        }
        8 => json!({*r.of(&["sqrt", "log", "exp"]): [number(r, d)]}),
        9 => json!({"nchar": [text(r, d)]}),
        10 => json!({"if": [logical(r, d), number(r, d), number(r, d)]}),
        11 => json!({"nan_to_missing": [number(r, d)]}),
        _ => json!({"val": ["a"]}),
    }
}

fn text(r: &mut Random, depth: usize) -> Value {
    if depth == 0 {
        return match r.next(4) {
            0 => json!(*r.of(&["a", "ab", "é"])),
            _ => json!({"val": [*r.of(&["s", "t"])]}),
        };
    }
    let d = depth - 1;
    match r.next(7) {
        0 => json!({"cat": [text(r, d), json!({"val": ["i"]})]}),
        1 => json!({"cat": [text(r, d), number(r, d), text(r, d)]}),
        2 => json!({"if": [logical(r, d), text(r, d), text(r, d)]}),
        3 => json!({*r.of(&["trim", "to_lowercase"]): [text(r, d)]}),
        // Joined to a text, since a comparison refuses a constant in lowercase
        // beside a text in uppercase.
        5 => json!({"cat": [text(r, d), {"val": ["d"]}]}),
        4 => json!({"cat": [{"to_uppercase": [text(r, d)]}, " "]}),
        _ => text(r, 0),
    }
}

fn date(r: &mut Random, depth: usize) -> Value {
    match r.next(if depth == 0 { 2 } else { 3 }) {
        2 => json!({"if": [logical(r, depth - 1), json!({"val": ["d"]}), json!({"val": ["e"]})]}),
        k => json!({"val": [(["d", "e"][k])]}),
    }
}

fn logical(r: &mut Random, depth: usize) -> Value {
    if depth == 0 {
        return json!({"val": ["p"]});
    }
    let d = depth - 1;
    let compare = *r.of(&["<", "<=", ">", ">=", "===", "!=="]);
    let equal = *r.of(&["===", "!=="]);
    match r.next(15) {
        0 | 1 => json!({"and": [logical(r, d), logical(r, d)]}),
        2 | 3 => json!({"or": [logical(r, d), logical(r, d), logical(r, d)]}),
        4 => json!({"!": [logical(r, d)]}),
        5 | 6 => {
            // Strict equality takes numbers that arithmetic has not rounded.
            let compare = if matches!(compare, "===" | "!==") {
                "<"
            } else {
                compare
            };
            json!({compare: [number(r, d), number(r, d)]})
        }
        7 => json!({equal: [{"val": ["a"]}, {"val": [*r.of(&["b", "i"])]}]}),
        8 => json!({equal: [text(r, d), text(r, d)]}),
        9 => json!({compare: [date(r, d), date(r, d)]}),
        10 => json!({compare: [date(r, d), *r.of(&["2020-01-01", "2020-07-01"])]}),
        11 => match r.next(3) {
            0 => json!({"in": [{"val": ["i"]}, [0, 7, 9]]}),
            1 => json!({"in": [text(r, d), ["a", "é"]]}),
            _ => json!({"in": [{"val": ["d"]}, ["2020-01-01"]]}),
        },
        12 => json!({"is_na": [match r.next(4) {
            0 => {
                let test = *r.of(&["is_na", "is_nan", "is_finite"]);
                return json!({test: [number(r, d)]});
            }
            1 => text(r, d),
            2 => date(r, d),
            _ => logical(r, d),
        }]}),
        13 => {
            let op = *r.of(&["contains", "starts_with", "ends_with", "matches"]);
            let sought = match r.next(if op == "matches" { 2 } else { 3 }) {
                0 => json!(*r.of(&["a", "b", "é"])),
                1 => json!(["b", "é"]),
                _ => json!({"val": [*r.of(&["s", "t"])]}),
            };
            json!({op: [json!({"cat": [{"val": ["s"]}, text(r, d)]}), sought]})
        }
        _ => json!({equal: [logical(r, d), logical(r, d)]}),
    }
}

fn rule(invariant: &Value, when: Option<&Value>) -> RuleDef {
    let mut r = json!({"invariant": invariant});
    if let Some(w) = when {
        r["when"] = w.clone();
    }
    serde_json::from_value(r).unwrap()
}

/// `Ok(Some(b))` for a logical result, `Ok(None)` for a missing one, `Err` for
/// an error, of a condition over the row as a value.
fn of_row(
    holds: &CompiledRule,
    negated: &CompiledRule,
    row: &Value,
    fields: &[FieldDef],
    docs: &DocumentSet,
) -> Result<Option<bool>, ()> {
    let of = |r: &CompiledRule| {
        r.check_access(Json::new(row), fields, docs)
            .map(|o| o == Outcome::Holds)
            .map_err(|_| ())
    };
    Ok(match (of(holds)?, of(negated)?) {
        (false, true) => Some(false),
        (true, false) => Some(true),
        (true, true) => None,
        (false, false) => panic!("a condition and its negation are both false"),
    })
}

#[test]
fn a_rule_over_rows_is_the_rule_over_each_row() {
    let mut r = Random(0x2545_f491_4f6c_dd1d);
    let fields = fields();
    let docs = DocumentSet::from(Vec::new());
    let table = table(&mut r);
    let rows: Vec<Value> = (0..ROWS)
        .map(|i| {
            let cells = fields.iter().map(|f| {
                let k = f.name.as_str();
                (k.to_string(), table[k][i].clone())
            });
            Value::Object(cells.collect())
        })
        .collect();
    let target = common::from_value(
        json!({"name": "made", "type": {"kind": "option", "inner": {"kind": "logical"}}}),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    let (mut chosen, mut failing, mut errors) = (0, 0, 0);
    for _ in 0..120 {
        let condition = logical(&mut r, 4);
        let columns = fields.as_slice();
        let of = |c: &Value| {
            CompiledRule::compile(&rule(c, None), &fields, &docs)
                .unwrap_or_else(|e| panic!("{condition}: {e:?}"))
        };
        let (holds, negated) = (of(&condition), of(&json!({"!": [condition]})));
        for row in &rows {
            // A condition and its negation are not both false.
            let _ = of_row(&holds, &negated, row, &fields, &docs);
        }
        // A filter takes a `NaN` that a rule refuses, as a calculation does.
        let condition_ir = Logic::from_value(&condition).unwrap();
        let want: Vec<Result<Option<bool>, ()>> = rows
            .iter()
            .map(|row| {
                let row = Json::new(row);
                match evaluate_computed_access(&condition_ir, &fields, &docs, &target, row) {
                    Ok(Some(Computed::Scalar(Scalar::Bool(b)))) => Ok(Some(b)),
                    Ok(None | Some(Computed::Scalar(Scalar::Null))) => Ok(None),
                    Ok(Some(_)) => panic!("not a logical: {condition}"),
                    Err(_) => Err(()),
                }
            })
            .collect();

        let filter = RowRule::filter(&condition_ir, &columns, &docs).unwrap();
        match filter.choose(Json::new(&table), ROWS, true).unwrap() {
            Ok(Chosen { rows: got, .. }) => {
                let expected: Vec<u32> = (0..ROWS as u32)
                    .filter(|&i| want[i as usize] == Ok(Some(true)))
                    .collect();
                assert_eq!(got, expected, "{condition}");
                assert!(want.iter().all(Result::is_ok), "{condition}");
                chosen += got.len();
            }
            Err(e) => {
                assert_eq!(
                    want.iter().position(Result::is_err),
                    Some(e.row),
                    "{condition}"
                );
                assert_eq!(
                    want.iter().filter(|w| w.is_err()).count(),
                    e.count,
                    "{condition}"
                );
            }
        }

        // The rule as one that the rows satisfy, with a condition on it.
        let when = logical(&mut r, 2);
        let checked = RowRule::compile(&rule(&condition, Some(&when)), &columns, &docs).unwrap();
        let by_row = CompiledRule::compile(&rule(&condition, Some(&when)), &fields, &docs).unwrap();
        let expected: Vec<(usize, bool)> = rows
            .iter()
            .enumerate()
            .filter_map(
                |(i, row)| match by_row.check_access(Json::new(row), &fields, &docs) {
                    Ok(Outcome::Holds) => None,
                    Ok(Outcome::Violated { .. }) => Some((i, false)),
                    Err(_) => Some((i, true)),
                },
            )
            .collect();
        let found = checked.failing(Json::new(&table), ROWS).unwrap();
        let got: Vec<(usize, bool)> = found.rows.iter().map(|&(i, e)| (i, e.is_some())).collect();
        let kept = expected.len().min(rtemis_r8::validate::ERROR_LIMIT);
        assert_eq!(got, expected[..kept], "{condition} when {when}");
        assert_eq!(
            found.total,
            expected.len() as u64,
            "{condition} when {when}"
        );
        failing += expected.len();
        errors += expected.iter().filter(|(_, is_error)| *is_error).count();
    }
    // The expressions reach every outcome.
    assert!(
        chosen > 5_000 && failing > 1_000 && errors > 5,
        "{chosen} {failing} {errors}"
    );
}

/// The functions that replace and extract, over a text, a factor, and each other's
/// strings: a filter by column gives the rows where the computed field of the row,
/// read as a value, is true.
#[test]
fn the_strings_of_a_block_are_those_of_each_row() {
    fn of(r: &mut Random, depth: usize) -> Value {
        if depth == 0 {
            return json!({"val": [*r.of(&["s", "t", "f"])]});
        }
        let x = of(r, depth - 1);
        match r.next(7) {
            0 => json!({"replace": [x, *r.of(&["a", "b", "é"]), *r.of(&["", "ab", "$1"])]}),
            1 => json!({"replace": [x, "a", {"val": [*r.of(&["s", "t", "f"])]}]}),
            2 => json!({"replace_matches": [x, "(a)|b", *r.of(&["", "<$1>", "$0$$"])]}),
            3 => json!({"extract_match": [x, "(a)?b", r.next(2)]}),
            4 => json!({"extract_match": [x, "b|é"]}),
            5 => json!({"extract_part": [x, "b", 1 + r.next(2)]}),
            _ => json!({"cat": [x, {"val": [*r.of(&["i", "d", "t"])]}]}),
        }
    }
    let field = |name: &str, ty: Value| -> FieldDef {
        let option = common::nullable(ty);
        common::from_value(
            json!({"name": name, "type": option}),
            &rtemis_r8::rules::NoLookup,
        )
        .unwrap()
    };
    let mut r = Random(0x9e37_79b9_7f4a_7c15);
    let mut fields = fields();
    fields.push(field(
        "f",
        json!({"kind": "factor", "levels": ["ab", "b", "aé"]}),
    ));
    let target = field("made", json!({"kind": "logical"}));
    let docs = DocumentSet::from(Vec::new());
    let mut table = table(&mut r);
    let labels = [json!(null), json!("ab"), json!("b"), json!("aé")];
    table["f"] = (0..ROWS).map(|_| r.of(&labels).clone()).collect();
    let row = |i: usize| -> Value {
        let cells = fields.iter().map(|f| f.name.as_str());
        Value::Object(
            cells
                .map(|k| (k.to_string(), table[k][i].clone()))
                .collect(),
        )
    };
    let rows: Vec<Value> = (0..ROWS).map(row).collect();
    // The row holds the label of the factor as a text.
    let mut texts = fields.clone();
    texts.pop();
    texts.push(field("f", json!({"kind": "character"})));
    let (mut chosen, mut missing) = (0, 0);
    for _ in 0..150 {
        let depth = 1 + r.next(3);
        let made = of(&mut r, depth);
        let conditions = [json!({"contains": [made, "b"]}), json!({"is_na": [made]})];
        for (k, condition) in conditions.iter().enumerate() {
            let logic = Logic::from_value(condition).unwrap();
            let filter = RowRule::filter(&logic, &fields.as_slice(), &docs).unwrap();
            let got = filter
                .choose(Json::new(&table), ROWS, true)
                .unwrap()
                .unwrap();
            let is_true = |row: &Value| {
                let value = Json::new(row);
                let made = evaluate_computed_access(&logic, &texts, &docs, &target, value);
                matches!(made.unwrap(), Some(Computed::Scalar(Scalar::Bool(true))))
            };
            let want = (0..ROWS as u32).filter(|&i| is_true(&rows[i as usize]));
            assert_eq!(got.rows, want.collect::<Vec<_>>(), "{condition}");
            *[&mut chosen, &mut missing][k] += got.rows.len();
        }
    }
    assert!(chosen > 10_000 && missing > 10_000, "{chosen} {missing}");
}

/// The conditions that read the texts of a column where the table holds them give the
/// rows of the same condition over `concat(x, "")`, whose texts are made first: in a
/// whole table, a slice, a filtered table, and a table of repeated texts, with and
/// without missing cells.
#[test]
fn a_text_read_in_place_answers_as_one_made_first() {
    let mut r = Random(0x2545_f491_4f6c_dd1d);
    let texts = ["", "a", "ab", "b", "é", "aé", "治験", "験", "2020-01-31"];
    let whole = |missing: bool, r: &mut Random| {
        let mut column = |of: &dyn Fn(&mut Random) -> String| -> OwnedColumn {
            let cell = |_| (!missing || r.next(5) > 0).then(|| of(r));
            let cells: Vec<Option<String>> = (0..ROWS * 2).map(cell).collect();
            OwnedColumn::Character(cells.iter().map(Option::as_deref).collect())
        };
        let columns = vec![
            column(&|r| r.of(&texts).to_string()),
            column(&|r| format!("{}", r.next(40) as f64 / 4.0)),
            column(&|r| format!("2020-01-{:02}", 1 + r.next(31))),
            OwnedColumn::Integer((0..ROWS as i32 * 2).collect::<Vec<_>>().into()),
        ];
        let names = Arc::new(ColumnNames::from_iter(["s", "n", "d", "row"]));
        let facts = Arc::new(TableMetadata::empty(4));
        Table::new(ROWS * 2, names, columns, facts).unwrap()
    };
    let settings = Settings::default();
    let rows = |table: &Table, rule: &str| -> Vec<i32> {
        let rule = format!("({rule}) ?? false");
        let rule = parse(&rule, ExprPlace::Filter, &NoSession).unwrap();
        let made = table.filter(&rule, &settings).unwrap().0;
        let OwnedColumn::Integer(rows) = &made.columns()[3] else {
            panic!("the numbers of the rows")
        };
        rows.to_vec()
    };
    let mut conditions = Vec::new();
    for t in texts {
        let calls = [
            "$ == \"t\"",
            "$ != \"t\"",
            "starts_with($, \"t\")",
            "ends_with($, \"t\")",
        ];
        // An empty prefix and an empty suffix are refused.
        for call in &calls[..if t.is_empty() { 2 } else { 4 }] {
            conditions.push(('s', call.replace("\"t\"", &format!("\"{t}\""))));
        }
    }
    let others = [
        ('s', "contains($, \"b\")"),
        ('s', "matches($, \"^a|験$\")"),
        ('s', "$ in [\"a\", \"\", \"治験\"]"),
        ('s', "n_chars($) == 2"),
        ('n', "parse_double($) > 4.5"),
        ('d', "parse_date($) > \"2020-01-15\""),
    ];
    conditions.extend(others.map(|(c, call)| (c, call.to_string())));
    for missing in [false, true] {
        let whole = whole(missing, &mut r);
        let slice = whole.slice(1203..ROWS * 2 - 5);
        let part = parse("row % 3 != 1", ExprPlace::Filter, &NoSession).unwrap();
        let filtered = slice.filter(&part, &settings).unwrap().0;
        let coded = slice.to_codes().unwrap();
        for (k, table) in [whole, slice, filtered, coded].iter().enumerate() {
            for (c, condition) in &conditions {
                let of = |x: &str| condition.replacen('$', x, 1);
                let (held, made) = (of(&c.to_string()), of(&format!("concat({c}, \"\")")));
                let mut found = 0;
                for test in [
                    |x: &str| x.to_string(),
                    |x: &str| format!("is_missing({x})"),
                ] {
                    let want = rows(table, &test(&made));
                    assert_eq!(rows(table, &test(&held)), want, "{held}, table {k}");
                    found += want.len();
                }
                assert!(found > 0, "{held}, table {k}");
            }
        }
    }
}

/// A sort by a column of mostly distinct texts, which reads the texts themselves, is the
/// sort of the same column stored as codes, which ranks them.
#[test]
fn a_sort_by_distinct_texts_is_the_sort_by_their_codes() {
    let mut r = Random(0x2545_f491_4f6c_dd1d);
    let rows = 1 << 17;
    let cell = |_| (r.next(50) > 0).then(|| format!("person {}", r.next(1_000_000)));
    let cells: Vec<Option<String>> = (0..rows).map(cell).collect();
    let texts = OwnedColumn::Character(cells.iter().map(Option::as_deref).collect());
    let names = Arc::new(ColumnNames::from_iter(["s"]));
    let facts = Arc::new(TableMetadata::empty(1));
    let table = Table::new(rows, names, vec![texts], facts).unwrap();
    let coded = table.to_codes().unwrap();
    let mut want: Vec<u32> = (0..rows as u32).collect();
    want.sort_by_key(|&k| (cells[k as usize].is_none(), &cells[k as usize]));
    let settings = Settings::default();
    for down in [&[][..], &["s"][..]] {
        let order = table.row_order(&["s"], down, &settings).unwrap();
        assert_eq!(order, coded.row_order(&["s"], down, &settings).unwrap());
        if down.is_empty() {
            assert_eq!(order, want);
        }
    }
}

/// Over every block, a number and a date read from their own text are the cell, and a text
/// that is neither is an error of its row.
#[test]
fn a_text_reads_as_the_cell_that_it_writes() {
    let fields = fields();
    let docs = DocumentSet::from(Vec::new());
    let table = table(&mut Random(0x51_7cc1_b727_220a));
    let choose = |condition: Value| {
        let logic = Logic::from_value(&condition).unwrap();
        let filter = RowRule::filter(&logic, &fields.as_slice(), &docs).unwrap();
        filter.choose(Json::new(&table), ROWS, true).unwrap()
    };
    let present = |name: &str| -> Vec<u32> {
        let cell = |i: &u32| !table[name][*i as usize].is_null();
        (0..ROWS as u32).filter(cell).collect()
    };
    for (name, read) in [
        ("i", json!({"parse_double": [{"cat": [{"val": ["i"]}]}]})),
        ("d", json!({"parse_date": [{"cat": [{"val": ["d"]}]}]})),
        (
            "d",
            json!({"parse_date": [{"cat": [{"val": ["d"]}, "."]}, "%Y-%m-%d."]}),
        ),
    ] {
        let chosen = choose(json!({"===": [read, {"val": [name]}]})).unwrap();
        assert_eq!(chosen.rows, present(name), "{read}");
    }
    for op in [
        "parse_double",
        "parse_date",
        "parse_logical",
        "parse_instant",
        "parse_civil_datetime",
    ] {
        let refused = choose(json!({"is_na": [{op: [{"val": ["s"]}]}]})).unwrap_err();
        let texts = present("s");
        assert_eq!(
            (refused.row, refused.count),
            (texts[0] as usize, texts.len())
        );
    }
}

#[test]
fn an_aggregate_reads_every_row_once() {
    let docs = DocumentSet::from(Vec::new());
    let fields = fields();
    let columns = fields.as_slice();
    let x: Vec<f64> = (0..ROWS).map(|i| (i as f64).sin() * 1e8).collect();
    let table = json!({"$length": ROWS, "a": x});
    let count = |c: Value| {
        RowRule::filter(&Logic::from_value(&c).unwrap(), &columns, &docs)
            .unwrap()
            .choose(Json::new(&table), ROWS, true)
            .unwrap()
            .unwrap()
            .rows
            .len()
    };
    let mean = {
        // The reference sums in the order of the magnitudes, which rounds least.
        let mut y = x.clone();
        y.sort_by(|a, b| a.abs().total_cmp(&b.abs()));
        y.iter().sum::<f64>() / ROWS as f64
    };
    let above = x.iter().filter(|&&v| v > mean).count();
    assert_eq!(
        count(json!({">": [{"val": ["a"]}, {"mean": [{"val": ["a"]}]}]})),
        above
    );
    let max = x.iter().copied().fold(f64::NEG_INFINITY, f64::max);
    let top = x.iter().filter(|&&v| v == max).count();
    assert_eq!(
        count(json!({"===": [{"val": ["a"]}, {"max": [{"val": ["a"]}]}]})),
        top
    );
    // An empty table has no row to read.
    let empty = json!({"$length": 0, "a": []});
    let none = RowRule::filter(
        &Logic::from_value(&json!({">": [{"val": ["a"]}, {"min": [{"val": ["a"]}]}]})).unwrap(),
        &columns,
        &docs,
    )
    .unwrap();
    assert_eq!(
        none.choose(Json::new(&empty), 0, true).unwrap(),
        Ok(Chosen::default())
    );
}

/// An aggregate that keeps the missing cells of its column is missing, and the
/// rows that a rule chooses give it with the columns that it reads: whether
/// the rule keeps no row or some; `na.rm`, `is.na()`, and a column without a
/// missing cell give none.
#[test]
fn a_missing_aggregate_is_given_with_the_rows_chosen() {
    let docs = DocumentSet::from(Vec::new());
    let fields = fields();
    let columns = fields.as_slice();
    let table = json!({
        "$length": 4,
        "a": [1.0, null, 3.0, 4.0],
        "b": [1.0, 2.0, 3.0, 4.0],
        "s": ["x", "y", "x", "y"],
    });
    let chosen = |c: Value| {
        RowRule::filter(&Logic::from_value(&c).unwrap(), &columns, &docs)
            .unwrap()
            .choose(Json::new(&table), 4, true)
            .unwrap()
            .unwrap()
    };
    let mean = |c: &str| json!({"mean": [{"val": [c]}]});
    let above = json!({">": [{"val": ["a"]}, mean("a")]});
    let missing = |c: &Chosen| -> Vec<(String, Vec<String>)> {
        c.na_aggregates
            .iter()
            .map(|a| (rtemis_r8::rules::text::text(&a.expr), a.columns.clone()))
            .collect()
    };
    let none = chosen(above.clone());
    assert!(none.rows.is_empty());
    assert_eq!(
        missing(&none),
        [(
            rtemis_r8::rules::text::text(&Logic::from_value(&mean("a")).unwrap()),
            vec!["a".to_string()]
        )]
    );
    let some = chosen(json!({"or": [above, {"===": [{"val": ["s"]}, "x"]}]}));
    assert_eq!(some.rows, [0, 2]);
    assert_eq!(missing(&some).len(), 1);
    let skipped = chosen(json!({">": [{"val": ["a"]}, {"mean": [{"na_rm": [{"val": ["a"]}]}]}]}));
    assert_eq!(skipped.rows, vec![2, 3]);
    assert!(skipped.na_aggregates.is_empty());
    let tested = chosen(json!({"is_na": [mean("a")]}));
    assert_eq!(tested.rows, vec![0, 1, 2, 3]);
    assert!(tested.na_aggregates.is_empty());
    let whole = chosen(json!({">": [{"val": ["b"]}, mean("b")]}));
    assert_eq!(whole.rows, vec![2, 3]);
    assert!(whole.na_aggregates.is_empty());
}

/// The rows where a condition is missing are counted, each column by the rows of
/// these that miss it, over every block of a table; `is.na()` of the condition
/// is true in the same rows.
#[test]
fn a_choice_of_rows_counts_those_where_the_condition_is_missing() {
    let docs = DocumentSet::from(Vec::new());
    let fields = fields();
    let columns = fields.as_slice();
    // Rows 1 and 3 of each five miss `a`, and row 2 of each three misses `s`.
    let n = 5_000usize;
    let a: Vec<Value> = (0..n)
        .map(|i| {
            if i % 5 == 1 || i % 5 == 3 {
                Value::Null
            } else {
                json!(i as f64)
            }
        })
        .collect();
    let s: Vec<Value> = (0..n)
        .map(|i| if i % 3 == 2 { Value::Null } else { json!("x") })
        .collect();
    let b: Vec<Value> = (0..n).map(|i| json!((i % 2) as f64)).collect();
    let table = json!({"$length": n, "a": a, "b": b, "s": s});
    let chosen = |c: &Value| {
        RowRule::filter(&Logic::from_value(c).unwrap(), &columns, &docs)
            .unwrap()
            .choose(Json::new(&table), n, true)
            .unwrap()
            .unwrap()
    };
    let counts = |c: &Value| -> (u64, Vec<(String, u64)>) {
        let found = chosen(c).missing.unwrap_or_default();
        let tested = chosen(&json!({"is_na": [c]}));
        assert_eq!(tested.rows.len() as u64, found.count, "{c}");
        assert_eq!(tested.missing, None);
        (found.count, found.columns)
    };
    let named = |xs: &[(&str, u64)]| {
        xs.iter()
            .map(|(c, k)| (c.to_string(), *k))
            .collect::<Vec<_>>()
    };
    let above = |c: &str, x: f64| json!({">": [{"val": [c]}, x]});
    let is_x = json!({"===": [{"val": ["s"]}, "x"]});
    let missing_a = (0..n).filter(|i| i % 5 == 1 || i % 5 == 3).count() as u64;
    let one = above("a", -1.0);
    assert_eq!(counts(&one), (missing_a, named(&[("a", missing_a)])));
    // Negated, and of arithmetic, whose cells are read again.
    assert_eq!(counts(&json!({"!": [one]})), counts(&one));
    let sum = json!({">": [{"+": [{"val": ["a"]}, 1.0]}, 0.0]});
    assert_eq!(counts(&sum), counts(&one));
    // `and` is missing where neither operand is false: every present cell is true.
    let both = json!({"and": [one, is_x]});
    let miss = |i: &usize| (i % 5 == 1 || i % 5 == 3, i % 3 == 2);
    let either = (0..n).filter(|i| miss(i).0 || miss(i).1).count() as u64;
    let missing_s = (0..n).filter(|i| miss(i).1).count() as u64;
    assert_eq!(
        counts(&both),
        (either, named(&[("a", missing_a), ("s", missing_s)]))
    );
    // An operand that decides the row leaves no missing condition there.
    let decided = json!({"and": [above("a", -1.0), above("b", 0.5)]});
    let odd = (0..n).filter(|i| miss(i).0 && i % 2 == 1).count() as u64;
    assert_eq!(counts(&decided), (odd, named(&[("a", odd)])));
    // No row: a condition over present cells, and one that tests its column.
    assert_eq!(counts(&above("b", 0.5)), (0, Vec::new()));
    let kept = json!({"or": [above("a", 9.0), {"is_na": [{"val": ["a"]}]}]});
    assert_eq!(counts(&kept), (0, Vec::new()));
}

/// Every row is left out where the column is missing in each.
#[test]
fn a_condition_missing_in_every_row_leaves_out_every_row() {
    let docs = DocumentSet::from(Vec::new());
    let fields = fields();
    let columns = fields.as_slice();
    let table =
        json!({"$length": 3, "a": [null, null, null], "b": [1.0, 2.0, 3.0], "s": ["x", "y", "x"]});
    let c = json!({">": [{"val": ["a"]}, {"val": ["b"]}]});
    let found = RowRule::filter(&Logic::from_value(&c).unwrap(), &columns, &docs)
        .unwrap()
        .choose(Json::new(&table), 3, true)
        .unwrap()
        .unwrap();
    assert!(found.rows.is_empty());
    let missing = found.missing.unwrap();
    assert_eq!(
        (missing.count, missing.columns),
        (3, vec![("a".to_string(), 3)])
    );
}
