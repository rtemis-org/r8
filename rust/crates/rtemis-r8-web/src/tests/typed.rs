//! The typed functions over tables, asked as the script of a page asks them.

use rtemis_r8::table::owned::{ColumnNames, LogicalColumn};

use super::*;

/// The number of the table of an answer.
fn number(document: &Json) -> usize {
    assert_eq!(document["kind"], "table_made", "{document}");
    document["table"].as_u64().expect("a number") as usize
}

/// The code of a refusal, or its text where it has none.
fn refusal(document: &str) -> String {
    let document = read(document);
    let is_error = document["severity"] == "error";
    assert!(is_error, "{document}");
    match document["code"].as_str() {
        Some(code) => code.to_string(),
        None => text(&document),
    }
}

/// The host with the file of `rows` rows open: `id`, `crp`, and `arm`, whose third row lacks
/// `crp`; and its table.
fn opened(name: &str, rows: usize) -> (Labs, Host, usize) {
    let labs = Labs::new(name, rows);
    let mut host = Host::default();
    let file = labs.0.join("labs.csv").display().to_string();
    let made = read(&host.open(&json!({"file": file}).to_string()));
    assert_eq!((&made["rows"], &made["columns"]), (&json!(rows), &json!(3)));
    let table = number(&made);
    (labs, host, table)
}

/// Three rows of a column of days, a factor, texts, and logicals, whose second cells are
/// missing, and a sensitive column.
fn kinds_table() -> rtemis_r8_shell::Table {
    let levels = ["low", "high"].map(Box::from).into();
    let factor = FactorColumn::new(vec![2, i32::MIN, 1].into(), levels, false).unwrap();
    let texts = [Some("é"), None, Some("")].into_iter().collect();
    let flags = LogicalColumn::new(vec![1, i32::MIN, 0].into()).unwrap();
    let columns = vec![
        OwnedColumn::Date(vec![18_000, i32::MIN, 18_002].into()),
        OwnedColumn::Factor(factor),
        OwnedColumn::Character(texts),
        OwnedColumn::Logical(flags),
        OwnedColumn::Character(["Ada", "Bo", "Cy"].map(Some).into_iter().collect()),
    ];
    let names = ["day", "group", "text", "flag", "name"];
    let mut meta = TableMetadata::builder(columns.len());
    for (name, c) in names.iter().zip(&columns) {
        let mut facts = ColumnFacts::default();
        facts.sensitive = *name == "name";
        meta.push(c.stored_type(), facts);
    }
    let names = Arc::new(ColumnNames::from_iter(names));
    rtemis_r8_shell::Table::new(3, names, columns, Arc::new(meta.finish())).unwrap()
}

fn above(column: &str, limit: f64) -> Json {
    json!({">": [{"val": [column]}, limit]})
}

/// The arrays of `names`, each its values as numbers or texts, `null` for a missing cell, as
/// the script of a page reads them from the bytes.
fn arrays(host: &Host, table: usize, names: &[&str]) -> Vec<Json> {
    let mut bytes = Vec::new();
    let mut take = |at: usize, part: &[u8], total: usize| {
        bytes.resize(total, 0);
        bytes[at..at + part.len()].copy_from_slice(part);
    };
    let made = read(&host.arrays(&json!(names).to_string(), table, &mut take));
    assert_eq!(made["kind"], "arrays", "{made}");
    let rows = made["rows"].as_u64().unwrap() as usize;
    let part = |range: &Json| {
        let [from, to] = [0, 1].map(|i| range[i].as_u64().unwrap() as usize);
        assert_eq!(from % 8, 0, "an array of any number begins here");
        &bytes[from..to]
    };
    let integers = |range: &Json| -> Vec<i32> {
        let (four, _) = part(range).as_chunks::<4>();
        four.iter().map(|b| i32::from_ne_bytes(*b)).collect()
    };
    let column = |c: &Json| -> Json {
        let values = part(&c["values"]);
        let cell = |i: usize| match c["kind"].as_str().unwrap() {
            "logical" => json!(values[i] == 1),
            "integer" | "date" => json!(integers(&c["values"])[i]),
            "double" => {
                json!(f64::from_ne_bytes(
                    values[i * 8..i * 8 + 8].try_into().unwrap()
                ))
            }
            "factor" => c["levels"][integers(&c["values"])[i] as usize].clone(),
            "character" => {
                let offsets = integers(&c["offsets"]);
                assert_eq!((offsets.len(), offsets[0]), (rows + 1, 0));
                let text = &values[offsets[i] as usize..offsets[i + 1] as usize];
                json!(std::str::from_utf8(text).unwrap())
            }
            _ => {
                json!(i64::from_ne_bytes(
                    values[i * 8..i * 8 + 8].try_into().unwrap()
                ))
            }
        };
        let is_valid =
            |i: usize| c["valid"].is_null() || part(&c["valid"])[i / 8] >> (i % 8) & 1 == 1;
        (0..rows)
            .map(|i| if is_valid(i) { cell(i) } else { Json::Null })
            .collect()
    };
    let columns = made["columns"].as_array().unwrap().iter();
    let given: Vec<_> = columns
        .clone()
        .map(|c| c["name"].as_str().unwrap())
        .collect();
    assert_eq!(given, names, "the order of the call");
    columns.map(column).collect()
}

#[test]
fn a_filter_keeps_positions_and_every_function_reads_its_rows() {
    let (_labs, mut host, labs) = opened("typed", 120);
    let made = read(&host.filter(&above("crp", 35.0).to_string(), labs));
    let high = number(&made);
    // The 40 values of `crp` run from 0.123456, three times; row 2 has none.
    assert_eq!(made["rows"], 15);
    let told = text(&made["messages"][0]);
    assert!(told.contains("`crp`"), "{told}");

    let page = read(&host.page(high, 1..3, 0..2));
    assert_eq!(page["rows"], 15);
    assert_eq!(page["first_number"], 2);
    assert_eq!(page["page"][0]["cells"], json!(["p36", "p37"]));

    // A filter of a filter, whose condition reads another column.
    let arm = json!({"===": [{"val": ["arm"]}, 0]});
    let made = read(&host.filter(&arm.to_string(), high));
    let both = number(&made);
    assert_eq!(made["messages"], json!([]));
    let cells = arrays(&host, both, &["crp", "id"]);
    let expected = ["p36", "p39", "p75", "p78", "p117"];
    assert_eq!(cells[1], json!(expected));
    assert_eq!(
        cells[0],
        json!([36.123456, 39.123456, 35.123456, 38.123456, 37.123456])
    );

    let mean = json!({"mean": [{"val": ["crp"]}]});
    let asked = json!({"columns": [["n", {"n": []}], ["crp_mean", mean]], "by": ["arm"]});
    let made = read(&host.summarize(&asked.to_string(), high));
    let by_arm = number(&made);
    let cells = arrays(&host, by_arm, &["n", "crp_mean", "arm"]);
    assert_eq!(cells[0], json!([5, 5, 5]));
    let mut arms = cells[2].as_array().unwrap().clone();
    arms.sort_by_key(|a| a.as_i64());
    assert_eq!(arms, [0, 1, 2]);

    // The first table is as it was.
    assert_eq!(read(&host.page(labs, 0..1, 0..1))["rows"], 120);
}

#[test]
fn a_summary_by_a_selection_reads_the_rows_of_the_filter() {
    let (_labs, mut host, labs) = opened("each", 120);
    let high = number(&read(&host.filter(&above("crp", 35.0).to_string(), labs)));
    let each = json!({"mean": [{"each": ["names", ["crp"]]}]});
    let asked = json!({"columns": [["mean", each]], "by": []}).to_string();
    let made = read(&host.summarize(&asked, high));
    let cells = arrays(&host, number(&made), &["crp_mean"]);
    assert!((cells[0][0].as_f64().unwrap() - 37.123456).abs() < 1e-9);
    let rows = json!({"columns": [["n", {"n": []}]], "by": []}).to_string();
    let made = number(&read(&host.summarize(&rows, high)));
    assert_eq!(arrays(&host, made, &["n"]), [json!([15])]);
}

#[test]
fn the_arrays_hold_each_kind_and_its_missing_cells() {
    let mut host = Host::default();
    let kinds = 1;
    host.tables.insert(kinds, Held::whole(kinds_table()));
    let names = ["day", "group", "text", "flag"];
    let cells = arrays(&host, kinds, &names);
    assert_eq!(cells[0], json!([18000, null, 18002]));
    assert_eq!(cells[1], json!(["high", null, "low"]));
    assert_eq!(cells[2], json!(["é", null, ""]));
    assert_eq!(cells[3], json!([true, null, false]));
    assert_eq!(
        refusal(&host.arrays(r#"["name"]"#, kinds, &mut |_, _, _| panic!("no cell"))),
        "column_sensitive"
    );
    let columns = read(&host.table_columns(kinds, 0, 9));
    let sensitive: Vec<_> = columns["columns"]
        .as_array()
        .unwrap()
        .iter()
        .map(|c| c["is_sensitive"].clone())
        .collect();
    assert_eq!(
        sensitive,
        [
            json!(false),
            json!(false),
            json!(false),
            json!(false),
            json!(true)
        ]
    );
}

#[test]
fn a_sort_keeps_positions_through_a_filter_and_another_sort() {
    let (_labs, mut host, labs) = opened("sort", 120);
    let sort = |host: &mut Host, on: usize, asked: Json| host.sort(&asked.to_string(), on);
    let down = json!({"by": ["crp", "id"], "descending": ["crp"]});
    let sorted = number(&read(&sort(&mut host, labs, down.clone())));
    let ids = arrays(&host, sorted, &["id"]);
    assert_eq!(ids[0].as_array().unwrap()[..3], ["p119", "p39", "p79"]);
    assert_eq!(ids[0][119], "c", "a missing cell is last");
    let page = read(&host.page(sorted, 0..2, 0..1));
    assert_eq!(page["page"][0]["cells"], json!(["p119", "p39"]));

    // A filter keeps the order of the rows, and a sort of a filter reads its rows alone.
    let high = number(&read(&host.filter(&above("crp", 37.0).to_string(), sorted)));
    let of_sorted = arrays(&host, high, &["id"]);
    let ids = [
        "p119", "p39", "p79", "p118", "p38", "p78", "p117", "p37", "p77",
    ];
    assert_eq!(of_sorted, [json!(ids)]);
    let high = number(&read(&host.filter(&above("crp", 37.0).to_string(), labs)));
    let of_high = number(&read(&sort(&mut host, high, down)));
    assert_eq!(arrays(&host, of_high, &["id"]), of_sorted);
    let by_arm = number(&read(&sort(&mut host, of_high, json!({"by": ["arm"]}))));
    let expected = [
        "p39", "p78", "p117", "p79", "p118", "p37", "p119", "p38", "p77",
    ];
    assert_eq!(arrays(&host, by_arm, &["id"]), [json!(expected)]);

    for asked in [
        json!({"by": ["cpr"]}),
        json!({"by": ["crp"], "descending": ["id"]}),
    ] {
        let whole = refusal(&sort(&mut host, labs, asked.clone()));
        assert_eq!(refusal(&sort(&mut host, high, asked)), whole);
    }
}

#[test]
fn a_table_takes_columns_of_expressions_over_its_own_rows() {
    let (_labs, mut host, labs) = opened("set", 120);
    let crp = json!({"val": ["crp"]});
    let above_mean = json!({"-": [crp, {"mean": [crp]}]});
    let asked =
        json!({"columns": [["above", above_mean], ["crp", {"*": [crp, 2]}]], "by": ["arm"]});
    let high = number(&read(&host.filter(&above("crp", 37.0).to_string(), labs)));
    let made = read(&host.set(&asked.to_string(), high));
    assert_eq!((&made["rows"], &made["columns"]), (&json!(9), &json!(4)));
    let table = number(&made);
    let cells = arrays(&host, table, &["id", "above", "crp"]);
    assert_eq!(cells[0][0], "p37");
    // Within its arm of the filter, `p37` stands with `p79` and `p118`.
    let near = |x: &Json, y: f64| (x.as_f64().unwrap() - y).abs() < 1e-9;
    assert!(
        near(&cells[1][0], 37.0 - (37.0 + 39.0 + 38.0) / 3.0),
        "{}",
        cells[1][0]
    );
    assert!(near(&cells[2][0], 74.246912), "{}", cells[2][0]);

    // The table that it was made from is as it was, and a refusal is that of the whole one.
    assert!(near(&arrays(&host, high, &["crp"])[0][0], 37.123456));
    let unknown = json!({"columns": [["x", {"val": ["cpr"]}]], "by": []}).to_string();
    assert_eq!(
        refusal(&host.set(&unknown, high)),
        refusal(&host.set(&unknown, labs))
    );
}

/// A refusal is a document, which leaves the tables as they are.
#[test]
fn a_call_that_is_refused_gives_a_document() {
    let (labs, mut host, table) = opened("refused", 9);
    let filter =
        |host: &mut Host, on: usize, asked: Json| refusal(&host.filter(&asked.to_string(), on));
    let high = number(&read(&host.filter(&above("crp", 1.0).to_string(), table)));
    for on in [table, high] {
        let unknown = filter(&mut host, on, above("cpr", 1.0));
        assert_eq!(unknown, filter(&mut host, table, above("cpr", 1.0)));
        assert_ne!(filter(&mut host, on, json!({"no": [1]})), "");
        let asked = json!({"columns": [["n", {"n": []}]], "by": ["cpr"]}).to_string();
        assert_eq!(
            refusal(&host.summarize(&asked, on)),
            refusal(&host.summarize(&asked, table))
        );
        let given = refusal(&host.arrays(r#"["cpr"]"#, on, &mut |_, _, _| panic!("no cell")));
        assert_eq!(
            given,
            refusal(&host.arrays(r#"["cpr"]"#, table, &mut |_, _, _| panic!()))
        );
    }
    let lacks = json!({"file": labs.0.join("none.csv")}).to_string();
    assert!(!refusal(&host.open(&lacks)).is_empty());
    assert!(refusal(&host.table("x")).starts_with("The session has no table `x`."));
    run(&mut host, "x = 1");
    let expected = "`x` must be a table, not a value of another type (integer, 1).";
    assert_eq!(refusal(&host.table("x")), expected);
    host.release(high);
    assert_eq!(
        refusal(&host.table_columns(high, 0, 1)),
        crate::typed::RELEASED
    );
    assert_eq!(read(&host.table_columns(table, 0, 1))["count"], 3);
}

/// A name of the session and the page share the table, which stays with the page.
#[test]
fn a_table_of_the_session_stays_with_the_page() {
    let mut host = Host::default();
    let labs = Labs::new("shared", 9);
    run(&mut host, &labs.read());
    let table = number(&read(&host.table("labs")));
    run(&mut host, "labs = 1");
    assert_eq!(arrays(&host, table, &["id"])[0][8], "p8");
}

/// A stop and a fault end a call over a table, whose tables stay as they were.
#[test]
fn a_call_that_ends_early_keeps_no_table() {
    let (_labs, mut host, table) = opened("ends", 120);
    let asked = above("crp", 1.0).to_string();
    guard::FAULT.set(true);
    assert!(refusal(&host.filter(&asked, table)).starts_with("r8 failed by a fault of its own"));
    let long = Labs::new("ends-long", 200_000);
    let file = json!({"file": long.0.join("labs.csv")}).to_string();
    guard::STOP.set(true);
    let stopped = read(&host.open(&file));
    assert_eq!(
        (&stopped["kind"], &stopped["state"]),
        (&json!("ended"), &json!("stopped"))
    );
    assert_eq!(host.tables.len(), 1);
    assert_eq!(number(&read(&host.filter(&asked, table))), 2);
}
