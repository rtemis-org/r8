//! The typed functions over tables, asked as the script of a page asks them.

use rtemis_r8::hash::SensitiveMode;
use rtemis_r8::table::facts::{Fact, Statement};
use rtemis_r8::table::owned::{
    Assignment, ColumnNames, DateTimeColumn, LogicalColumn, Settings, Values,
};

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
    assert_eq!(
        (&made["n_rows"], &made["n_columns"]),
        (&json!(rows), &json!(3))
    );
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
    json!({"??": [{">": [{"val": [column]}, limit]}, false]})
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
    let rows = made["n_rows"].as_u64().unwrap() as usize;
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
    let condition = json!({">": [{"val": ["crp"]}, 35.0]}).to_string();
    let refused = read(&host.filter(&condition, labs));
    assert_eq!(refused["code"], "condition_missing");
    let undecided = json!({"first_row_number": 3, "n_rows": 1});
    assert_eq!(refused["rows_undecided"], undecided);
    let made = read(&host.filter(&above("crp", 35.0).to_string(), labs));
    let high = number(&made);
    // The 40 values of `crp` run from 0.123456, three times; row 2 has none.
    assert_eq!(made["n_rows"], 15);
    assert_eq!(made["messages"], json!([]));

    let page = read(&host.page(high, 1..3, 0..2));
    assert_eq!(page["n_rows"], 15);
    assert_eq!(page["first_row_number"], 2);
    assert_eq!(page["columns"][0]["cells"], json!(["p36", "p37"]));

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
    assert_eq!(read(&host.page(labs, 0..1, 0..1))["n_rows"], 120);
}

#[test]
fn a_refusal_states_the_rows_in_which_an_expression_has_no_value() {
    let (_labs, mut host, labs) = opened("no-value", 5);
    let number = json!({"parse_double": [{"val": ["id"]}]});
    let all =
        json!({"reason": "a string that is not a number", "first_row_number": 1, "n_rows": 5});
    let set = json!({"columns": [["n", number]]}).to_string();
    let refused = read(&host.set(&set, labs, &mut |_, _| panic!("no array")));
    assert_eq!(refused["code"], "expression_no_value");
    assert_eq!(refused["rows_without_value"], all);
    let above = json!({">": [number, 1]}).to_string();
    assert_eq!(read(&host.filter(&above, labs))["rows_without_value"], all);

    // A summary has no value in a group, and an unknown column belongs to no row.
    let mean = json!({"columns": [["n", {"mean": [number]}]], "by": []}).to_string();
    let refused = read(&host.summarize(&mean, labs));
    assert_eq!(refused["severity"], "error");
    assert_eq!(refused["rows_without_value"], json!(null));
    let unknown = read(&host.filter(&self::above("cpr", 1.0).to_string(), labs));
    assert_eq!(
        (&unknown["severity"], &unknown["rows_without_value"]),
        (&json!("error"), &json!(null))
    );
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
        .map(|c| c["sensitive"].clone())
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
    assert_eq!(page["columns"][0]["cells"], json!(["p119", "p39"]));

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
fn equal_rows_are_kept_once_in_the_order_of_a_sort() {
    let (_labs, mut host, labs) = opened("deduplicate", 120);
    let down = json!({"by": ["crp", "id"], "descending": ["crp"]}).to_string();
    let sorted = number(&read(&host.sort(&down, labs)));
    let by = r#"{"by": ["arm"]}"#;
    let first = number(&read(&host.deduplicate(by, sorted)));
    // The highest value of each arm.
    let ids = json!(["p119", "p39", "p79"]);
    assert_eq!(arrays(&host, first, &["id"]), [ids]);
    let every = read(&host.deduplicate("{}", sorted));
    assert_eq!(every["n_rows"], 120);
    for (asked, code) in [
        (r#"{"by": ["cpr"]}"#, "unknown_column"),
        (r#"{"by": []}"#, "compared_columns"),
    ] {
        assert_eq!(refusal(&host.deduplicate(asked, sorted)), code);
        assert_eq!(refusal(&host.deduplicate(asked, labs)), code);
    }
}

#[test]
fn rows_without_a_missing_cell_are_kept_and_one_is_refused() {
    let (_labs, mut host, labs) = opened("omit-missing", 120);
    let of_high = json!({"if": [{">": [{"val": ["crp"]}, 1]}, {"val": ["crp"]}, null]});
    let set = json!({"columns": [["half", of_high]]});
    let halved = number(&read(
        &host.set(&set.to_string(), labs, &mut |_, _| panic!("no array")),
    ));
    let of_half = r#"{"columns": ["half"]}"#;
    let made = read(&host.omit_missing(of_half, halved));
    let every = read(&host.omit_missing("{}", halved));
    assert_eq!(made["n_rows"], every["n_rows"]);
    let kept = made["n_rows"].as_u64().expect("a count");
    assert!((1..120).contains(&kept), "{kept}");
    let id = read(&host.require_nonmissing(r#"{"columns": ["id"]}"#, halved));
    assert_eq!(id["n_rows"], 120);
    assert_eq!(
        refusal(&host.require_nonmissing(of_half, halved)),
        "cells_missing"
    );
    let whole = read(&host.require_nonmissing("{}", number(&made)));
    assert_eq!(whole["n_rows"], made["n_rows"]);
    let unknown = r#"{"columns": ["cpr"]}"#;
    assert_eq!(refusal(&host.omit_missing(unknown, labs)), "unknown_column");
}

#[test]
fn a_sample_is_repeated_by_its_seed_and_kept_by_a_filter() {
    let (_labs, mut host, labs) = opened("sample", 120);
    let ids = |host: &Host, table| -> Vec<String> {
        let of = arrays(host, table, &["id"]).remove(0);
        serde_json::from_value(of).unwrap()
    };
    let asked = |n: usize, seed: u64| json!({"n": n, "seed": seed}).to_string();
    let first = number(&read(&host.sample(&asked(40, 6), labs)));
    let again = number(&read(&host.sample(&asked(40, 6), labs)));
    let other = number(&read(&host.sample(&asked(40, 7), labs)));
    let sampled = ids(&host, first);
    assert_eq!((sampled.len(), &ids(&host, again)), (40, &sampled));
    assert_ne!(ids(&host, other), sampled);
    // The rows of the sample that a filter keeps are in the sample of the filtered rows.
    let high = above("crp", 20.0).to_string();
    let filtered = number(&read(&host.filter(&high, labs)));
    let of_filtered = number(&read(&host.sample(&asked(40, 6), filtered)));
    let kept = number(&read(&host.filter(&high, first)));
    let of_filtered = ids(&host, of_filtered);
    assert!(ids(&host, kept).iter().all(|id| of_filtered.contains(id)));
    // A sample of sorted rows has the rows of the first, in the order of the sort.
    let down = json!({"by": ["id"], "descending": ["id"]}).to_string();
    let sorted = number(&read(&host.sort(&down, labs)));
    let of_sorted = number(&read(&host.sample(&asked(40, 6), sorted)));
    let mut expected = sampled.clone();
    expected.sort();
    expected.reverse();
    assert_eq!(ids(&host, of_sorted), expected);
    // Each group has its least number.
    let by = json!({"n": 6, "seed": 6, "by": ["arm"], "min_per_group": 2}).to_string();
    let grouped = number(&read(&host.sample(&by, labs)));
    let arms = arrays(&host, grouped, &["arm"]).remove(0);
    let arms = arms.as_array().unwrap();
    assert!(
        arms.iter()
            .all(|a| arms.iter().filter(|b| a == *b).count() == 2)
    );
    let unknown = json!({"n": 6, "seed": 6, "by": ["site"], "min_per_group": 1}).to_string();
    assert_eq!(refusal(&host.sample(&unknown, labs)), "unknown_column");
}

#[test]
fn the_rows_at_extremes_are_those_of_a_filter_in_the_order_of_a_sort() {
    let (_labs, mut host, labs) = opened("extremes", 120);
    let asked = json!({"columns": ["crp"]}).to_string();
    let ends = number(&read(&host.rows_at_extremes(&asked, labs)));
    let cells = |host: &Host, table| arrays(host, table, &["crp"]).remove(0);
    let whole = cells(&host, labs);
    let whole: Vec<f64> = whole
        .as_array()
        .unwrap()
        .iter()
        .filter_map(Json::as_f64)
        .collect();
    let least = whole.iter().copied().fold(f64::INFINITY, f64::min);
    let greatest = whole.iter().copied().fold(f64::NEG_INFINITY, f64::max);
    assert_eq!(cells(&host, ends), json!([least, greatest]));
    let down = json!({"by": ["crp"], "descending": ["crp"]}).to_string();
    let sorted = number(&read(&host.sort(&down, labs)));
    let high = number(&read(&host.filter(&above("crp", 20.0).to_string(), sorted)));
    let ends = number(&read(&host.rows_at_extremes(&asked, high)));
    let above_20 = whole.iter().copied().filter(|x| *x > 20.0);
    let least = above_20.fold(f64::INFINITY, f64::min);
    assert_eq!(cells(&host, ends), json!([greatest, least]));
    let by = json!({"columns": ["crp"], "by": ["arm"]}).to_string();
    assert_eq!(read(&host.rows_at_extremes(&by, labs))["n_rows"], 6);
    let text = json!({"columns": ["id"]}).to_string();
    assert_eq!(
        refusal(&host.rows_at_extremes(&text, labs)),
        "extreme_column_type"
    );
}

#[test]
fn the_rows_among_are_counted_in_the_bins_of_every_row() {
    let (_labs, mut host, labs) = opened("distributions", 120);
    let of = |host: &Host, table, among: Json| {
        let columns = ["crp", "arm", "id"];
        let asked = json!({"columns": columns, "subgroup": among, "max_levels": 5});
        read(&host.distributions(&asked.to_string(), table))
    };
    let sum = |counts: &Json| -> u64 {
        let counts = counts.as_array().unwrap().iter();
        counts.map(|n| n.as_u64().unwrap()).sum()
    };
    let alone = of(&host, labs, Json::Null);
    let both = of(&host, labs, above("crp", 20.0));
    assert_eq!(
        (&both["n_rows"], &alone["n_subgroup_rows"]),
        (&json!(120), &Json::Null)
    );
    let (one, two) = (&alone["columns"][0], &both["columns"][0]);
    assert_eq!(
        (&one["bins"], &one["all_rows"]),
        (&two["bins"], &two["all_rows"])
    );
    assert_eq!(
        (&one["subgroup"], &one["missing_in_subgroup"]),
        (&Json::Null, &Json::Null)
    );
    let missing = two["missing"].as_u64().unwrap();
    assert!(missing > 0);
    assert_eq!(sum(&two["all_rows"]["counts"]), 120 - missing);
    assert_eq!(
        json!(sum(&two["subgroup"]["counts"])),
        both["n_subgroup_rows"]
    );
    assert_eq!(two["missing_in_subgroup"], 0);
    // Four texts have a count of their own, and the last one is that of the others.
    let ids = &both["columns"][2];
    assert_eq!(
        (&ids["n_other_levels"], &ids["all_rows"]["counts"]),
        (&json!(116), &json!([1, 1, 1, 1, 116]))
    );
    // A filter is counted by itself.
    let high = number(&read(&host.filter(&above("crp", 20.0).to_string(), labs)));
    let filtered = of(&host, high, above("crp", 30.0));
    assert_eq!(filtered["n_rows"], both["n_subgroup_rows"]);
    assert!(filtered["n_subgroup_rows"].as_u64() < filtered["n_rows"].as_u64());
    // More columns than one call of the core counts.
    let wide: Vec<_> = (0..300)
        .map(|i| json!([format!("c{i}"), {"val": ["crp"]}]))
        .collect();
    let names: Vec<_> = wide.iter().map(|c| c[0].clone()).collect();
    let made = number(&read(&set(
        &mut host,
        labs,
        &json!({"columns": wide, "by": []}),
    )));
    let asked = json!({"columns": names, "max_levels": 5}).to_string();
    let columns = read(&host.distributions(&asked, made))["columns"].take();
    let given: Vec<_> = columns
        .as_array()
        .unwrap()
        .iter()
        .map(|c| c["name"].clone())
        .collect();
    assert_eq!(given, names);
    let unknown = json!({"columns": ["cpr"], "max_levels": 5}).to_string();
    for table in [labs, high] {
        assert_eq!(
            refusal(&host.distributions(&unknown, table)),
            "unknown_column"
        );
    }
}

#[test]
fn a_sensitive_column_gives_its_missing_cells_over_every_row_alone() {
    let mut host = Host::default();
    host.tables.insert(1, Held::whole(kinds_table()));
    let among = json!({"??": [{"===": [{"val": ["flag"]}, true]}, false]});
    let asked = json!({"columns": ["name", "flag"], "subgroup": among, "max_levels": 5});
    let made = read(&host.distributions(&asked.to_string(), 1));
    let withheld = json!({
        "name": "name", "missing": 0, "missing_in_subgroup": null, "no_distribution": "sensitive",
    });
    assert_eq!(
        (&made["n_subgroup_rows"], &made["columns"][0]),
        (&json!(1), &withheld)
    );
    assert_eq!(made["columns"][1]["subgroup"]["counts"], json!([0, 1]));
}

#[test]
fn the_correlations_of_a_filter_read_its_rows_alone() {
    let (_labs, mut host, labs) = opened("pairwise_cor", 120);
    let twice = json!({"columns": [["twice", {"*": [{"val": ["crp"]}, 2]}]], "by": []});
    let made = number(&read(&set(&mut host, labs, &twice)));
    let high = number(&read(&host.filter(&above("crp", 37.0).to_string(), made)));
    let asked = json!({"columns": ["crp", "twice"], "coefficient": "spearman"}).to_string();
    let pairs = number(&read(&host.pairwise_cor(&asked, high)));
    let names = ["column_x", "column_y", "correlation", "n_used"];
    let expected = [json!(["crp"]), json!(["twice"]), json!([1.0]), json!([9])];
    assert_eq!(arrays(&host, pairs, &names), expected);
    // The cells that are missing are left out where the page asks for it.
    let asked = json!({"columns": ["crp", "twice"], "skip_missing": true}).to_string();
    let pairs = number(&read(&host.pairwise_cor(&asked, made)));
    assert!(arrays(&host, pairs, &["n_used"])[0][0].as_i64().unwrap() < 120);
    let unknown = json!({"columns": ["crp", "twice"], "coefficient": "kendall"}).to_string();
    assert_eq!(
        refusal(&host.pairwise_cor(&unknown, made)),
        "`coefficient` must be \"pearson\" or \"spearman\", not \"kendall\"."
    );
    let text = json!({"columns": ["crp", "id"]}).to_string();
    for on in [made, high] {
        let refused = refusal(&host.pairwise_cor(&text, on));
        assert_eq!(refused, "correlation_column_type");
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
    let made = read(&set(&mut host, high, &asked));
    assert_eq!(
        (&made["n_rows"], &made["n_columns"]),
        (&json!(9), &json!(4))
    );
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
    let unknown = json!({"columns": [["x", {"val": ["cpr"]}]], "by": []});
    let of_high = refusal(&set(&mut host, high, &unknown));
    assert_eq!(of_high, refusal(&set(&mut host, labs, &unknown)));
}

/// The table `on` with the expressions of `asked`.
fn set(host: &mut Host, on: usize, asked: &Json) -> String {
    host.set(&asked.to_string(), on, &mut |_, _| panic!("no array"))
}

/// The arrays of `names` as the page gives them back: an object for each, and the bytes.
fn given(host: &Host, table: usize, names: &[&str]) -> (Json, Vec<u8>) {
    let mut bytes = Vec::new();
    let mut take = |at: usize, part: &[u8], total: usize| {
        bytes.resize(total, 0);
        bytes[at..at + part.len()].copy_from_slice(part);
    };
    let mut made = read(&host.arrays(&json!(names).to_string(), table, &mut take));
    let rows = made["n_rows"].clone();
    for column in made["columns"].as_array_mut().expect("columns") {
        column["rows"] = rows.clone();
    }
    (made["columns"].take(), bytes)
}

/// The answer of `call` with the text of `columns` and what gives their bytes.
fn with_arrays(
    columns: &Json,
    bytes: &[u8],
    call: impl FnOnce(&str, crate::GiveBytes) -> String,
) -> Json {
    let asked = json!({"columns": columns, "by": []}).to_string();
    let mut give = |at: usize, to: &mut [u8]| to.copy_from_slice(&bytes[at..at + to.len()]);
    read(&call(&asked, &mut give))
}

#[test]
fn a_table_of_arrays_has_the_cells_of_the_table_that_gave_them() {
    let levels = ["low", "high"].map(Box::from).into();
    let ordered = FactorColumn::new(vec![1, 2, i32::MIN].into(), levels, true).unwrap();
    let zone = Some("Europe/Athens".into());
    let times = DateTimeColumn::new(vec![-1, i64::MIN, 7].into(), zone).unwrap();
    let doubles = vec![
        1.5,
        f64::NAN,
        f64::from_bits(rtemis_r8::abi::NA_DOUBLE_BITS),
    ];
    let more = [
        ("crp", OwnedColumn::Double(doubles.into())),
        ("n", OwnedColumn::Integer(vec![1, 2, i32::MIN].into())),
        ("at", OwnedColumn::DateTime(times)),
        ("clock", OwnedColumn::CivilDatetime(vec![0, 1, 2].into())),
        ("grade", OwnedColumn::Factor(ordered)),
    ];
    let more: Vec<_> = (more.iter())
        .map(|(column, cells)| Assignment {
            column,
            values: Values::Cells(cells),
            ty: None,
        })
        .collect();
    let facts = [(Fact::Unit, "mg/L"), (Fact::Description, "C-reactive")];
    let facts = facts.map(|(fact, text)| Statement {
        column: "crp".to_string(),
        fact,
        text: Some(text.to_string()),
    });
    let whole = kinds_table()
        .assign_with_facts(&more, &facts, &[], &Settings::default())
        .unwrap()
        .0;
    let mut host = Host::default();
    let names = [
        "day", "group", "text", "flag", "crp", "n", "at", "clock", "grade",
    ];
    for (whole_or_empty, rows) in [
        (whole.clone(), 3),
        (whole.take(&[], &Settings::default()).unwrap().0, 0),
    ] {
        host.tables.insert(90, Held::whole(whole_or_empty.clone()));
        let (columns, bytes) = given(&host, 90, &names);
        let made = with_arrays(&columns, &bytes, |a, give| host.table_from_arrays(a, give));
        let table = number(&made);
        assert_eq!(
            (&made["n_rows"], &made["n_columns"]),
            (&json!(rows), &json!(9))
        );
        assert_eq!(given(&host, table, &names), (columns, bytes));
        let hash = |t: &rtemis_r8_shell::Table| {
            let named = t.select(&names, &Settings::default()).unwrap().0;
            named
                .content_hash(SensitiveMode::Include, &Settings::default())
                .unwrap()
        };
        assert_eq!(hash(&host.tables[&table].table), hash(&whole_or_empty));
    }
}

#[test]
fn a_table_takes_columns_of_arrays_beside_expressions() {
    let (_labs, mut host, labs) = opened("arrays", 9);
    let high = number(&read(&host.filter(&above("crp", 5.0).to_string(), labs)));
    let (mut columns, bytes) = given(&host, high, &["crp"]);
    columns[0]["name"] = json!("dose");
    columns[0]["unit"] = json!("mg");
    columns[0]["sensitive"] = json!(true);
    let double = json!(["twice", {"*": [{"val": ["crp"]}, 2]}]);
    let both = json!([columns[0], double]);
    let made = with_arrays(&both, &bytes, |a, give| host.set(a, high, give));
    let table = number(&made);
    assert_eq!(made["n_columns"], 5);
    let of = read(&host.table_columns(table, 3, 1))["columns"][0].clone();
    assert_eq!(
        (&of["unit"], &of["sensitive"]),
        (&json!("mg"), &json!(true))
    );

    // A column without the mark in place of a sensitive one keeps the mark.
    columns[0]["sensitive"] = json!(false);
    let made = with_arrays(&columns, &bytes, |a, give| host.set(a, table, give));
    let of = read(&host.table_columns(number(&made), 3, 1))["columns"][0].clone();
    assert_eq!(of["sensitive"], true);

    // Another number of rows, a code without a level, and a repeated name are refused.
    let refused = |host: &mut Host, on: usize, columns: Json| {
        let made = with_arrays(&columns, &bytes, |a, give| host.set(a, on, give));
        refusal(&made.to_string())
    };
    let one = columns[0].clone();
    assert_eq!(refused(&mut host, labs, json!([one])), "value_problems");
    let mut code = one.clone();
    code["kind"] = json!("factor");
    code["levels"] = json!(["a"]);
    code["valid"] = Json::Null;
    assert_eq!(refused(&mut host, high, json!([code])), "column_buffers");
    let mut short = one.clone();
    short["rows"] = json!(1);
    short["name"] = json!("crp");
    for (columns, expected) in [
        (json!([one, short]), "Received: length 1"),
        (json!([one, one]), "Two columns are named `dose`"),
    ] {
        let made = with_arrays(&columns, &bytes, |a, give| host.table_from_arrays(a, give));
        assert_eq!(refusal(&made.to_string()), "value_problems");
        assert!(text(&made).contains(expected), "{made}");
    }
    let none = with_arrays(&json!([]), &[], |a, give| host.table_from_arrays(a, give));
    assert_eq!(
        (&none["n_rows"], &none["n_columns"]),
        (&json!(0), &json!(0))
    );
}

#[test]
fn columns_are_chosen_dropped_and_renamed_over_the_rows_of_a_filter() {
    let (_labs, mut host, labs) = opened("columns", 120);
    let high = number(&read(&host.filter(&above("crp", 37.0).to_string(), labs)));
    let some = read(&host.select(r#"["arm", "id"]"#, high));
    assert_eq!(
        (&some["n_rows"], &some["n_columns"]),
        (&json!(9), &json!(2))
    );
    let some = number(&some);
    let left = number(&read(&host.drop(r#"["crp"]"#, high)));
    assert_eq!(
        arrays(&host, some, &["id", "arm"]),
        arrays(&host, left, &["id", "arm"])
    );
    let names = json!({"from": ["crp", "id"], "to": ["dose", "person"]}).to_string();
    let renamed = number(&read(&host.rename(&names, high)));
    let cells = arrays(&host, renamed, &["person", "dose"]);
    assert_eq!(cells, arrays(&host, high, &["id", "crp"]));
    let twice = json!({"from": ["crp"], "to": ["id"]}).to_string();
    for refused in [
        host.select(r#"["cpr"]"#, high),
        host.drop(r#"["cpr"]"#, high),
        host.rename(&twice, high),
    ] {
        assert!(!refusal(&refused).is_empty());
    }
}

/// The levels are those of the rows of a filter, whose other cells hold no level.
#[test]
fn the_levels_of_a_column_are_set_and_renamed_over_the_rows_of_a_filter() {
    let (_labs, mut host, labs) = opened("relevel", 120);
    let set = |levels: &[&str]| json!({"column": "id", "levels": levels}).to_string();
    let two = json!({"in": [{"val": ["id"]}, ["p1", "p3"]]}).to_string();
    let some = number(&read(&host.filter(&two, labs)));
    let made = read(&host.relevel(&set(&["p3", "p1", "p0"]), some));
    assert_eq!(made["n_rows"], 2);
    let made = number(&made);
    let to = json!({"column": "id", "from": ["p1", "p3"], "to": ["a", "a"]}).to_string();
    let merged = number(&read(&host.relevel(&to, made)));
    let less = read(&host.relevel(&set(&["a"]), merged));
    assert!(less.to_string().contains("levels_removed"), "{less}");
    assert_eq!(refusal(&host.relevel(&set(&["p1"]), labs)), "levels_held");
    assert_eq!(refusal(&host.relevel(&to, labs)), "levels_column_type");
}

#[test]
fn a_slice_and_a_hash_read_the_rows_in_their_order() {
    let (_labs, mut host, labs) = opened("slice", 120);
    let down = json!({"by": ["crp", "id"], "descending": ["crp"]}).to_string();
    let sorted = number(&read(&host.sort(&down, labs)));
    let first = number(&read(&host.slice(sorted, 0..3)));
    assert_eq!(
        arrays(&host, first, &["id"]),
        [json!(["p119", "p39", "p79"])]
    );
    for (rows, count) in [(118..usize::MAX, 2), (500..501, 0)] {
        for on in [labs, sorted] {
            assert_eq!(read(&host.slice(on, rows.clone()))["n_rows"], count);
        }
    }
    // The rows at positions have the hash of a table that holds them alone.
    let hash = |host: &Host, on: usize| read(&host.hash(on, false))["hash"].clone();
    let (columns, bytes) = given(&host, first, &["id", "crp", "arm"]);
    let same = with_arrays(&columns, &bytes, |a, give| host.table_from_arrays(a, give));
    let whole = number(&same);
    assert_eq!(hash(&host, first), hash(&host, whole));
    assert_ne!(hash(&host, first), hash(&host, labs));
    assert!(hash(&host, first).as_str().unwrap().starts_with("sha256:"));
}

#[test]
fn rows_are_bound_below_those_of_a_filter() {
    let (_labs, mut host, labs) = opened("bound", 120);
    let high = number(&read(&host.filter(&above("crp", 38.0).to_string(), labs)));
    let first = number(&read(&host.slice(labs, 0..2)));
    let names = ["id", "crp", "arm"];
    let cells = |host: &Host, on: usize| arrays(host, on, &names);
    let bound = read(&host.bind_rows(high, first));
    let (above, below) = (cells(&host, high), cells(&host, first));
    let both: Vec<Json> = (above.iter().zip(&below))
        .map(|(a, b)| {
            json!([a.as_array().unwrap().clone(), b.as_array().unwrap().clone()].concat())
        })
        .collect();
    assert_eq!(cells(&host, number(&bound)).to_vec(), both);

    // The rows start in a table without one.
    let none = number(&read(&host.slice(labs, 0..0)));
    let started = number(&read(&host.bind_rows(none, first)));
    assert_eq!(cells(&host, started), below);

    // Other columns are refused, and so is a table that was released, on either side.
    let narrow = number(&read(&host.drop(r#"["crp"]"#, first)));
    assert!(!refusal(&host.bind_rows(labs, narrow)).is_empty());
    for (on, below) in [(labs, 999), (999, labs)] {
        assert!(
            host.bind_rows(on, below)
                .contains("no longer holds this table")
        );
    }
}

#[test]
fn a_table_with_a_sensitive_column_gives_its_hash_where_the_call_includes_it() {
    let mut host = Host::default();
    host.tables.insert(7, Held::whole(kinds_table()));
    assert_eq!(refusal(&host.hash(7, false)), "hash_columns_sensitive");
    let hash = read(&host.hash(7, true))["hash"].clone();
    assert!(hash.as_str().unwrap().starts_with("sha256:"));
}

#[test]
fn an_unpivot_reads_the_rows_of_the_filter() {
    let (_labs, mut host, labs) = opened("unpivot", 120);
    let high = number(&read(&host.filter(&above("crp", 38.0).to_string(), labs)));
    let twice = json!({"columns": [["twice", {"*": [{"val": ["crp"]}, 2]}]], "by": []});
    let wide = number(&read(&set(&mut host, high, &twice)));
    let asked = json!({"columns": ["crp", "twice"], "names_to": "of", "labels": ["a", "b"]});
    let made = read(&host.unpivot(&asked.to_string(), wide));
    let rows = arrays(&host, wide, &["id"])[0].as_array().unwrap().len();
    assert_eq!(
        (&made["n_rows"], &made["n_columns"]),
        (&json!(2 * rows), &json!(4))
    );
    let long = arrays(&host, number(&made), &["of", "value"]);
    let cells = arrays(&host, wide, &["crp", "twice"]);
    assert_eq!([&long[0][0], &long[0][1]], ["a", "b"]);
    assert_eq!([&long[1][0], &long[1][1]], [&cells[0][0], &cells[1][0]]);
    let unknown = json!({"columns": ["cpr"], "names_to": "of"}).to_string();
    assert!(!refusal(&host.unpivot(&unknown, wide)).is_empty());
}

#[test]
fn a_column_takes_the_type_that_the_page_states() {
    let (_labs, mut host, labs) = opened("types", 9);
    let typed = |host: &mut Host, column: &str, kind: &str| {
        let own = json!({"val": [column]});
        let asked = json!({"columns": [[column, own]], "by": [], "types": {column: kind}});
        read(&set(host, labs, &asked))
    };
    let made = number(&typed(&mut host, "arm", "double"));
    let of = read(&host.table_columns(made, 2, 1))["columns"][0].clone();
    assert!(of["type"].as_str().unwrap().starts_with("double"), "{of}");
    assert_eq!(arrays(&host, made, &["arm"])[0][1], 1.0);
    // The cells of `crp` are no whole numbers, and those of `id` no numbers.
    for column in ["crp", "id"] {
        let refused = typed(&mut host, column, "integer");
        assert!(!refusal(&refused.to_string()).is_empty());
    }
}

#[test]
fn cells_are_written_into_the_rows_of_the_table_that_the_page_sees() {
    let (_labs, mut host, labs) = opened("cells", 120);
    let high = number(&read(&host.filter(&above("crp", 37.0).to_string(), labs)));
    let (columns, bytes) = given(&host, high, &["crp"]);
    let mut one = columns[0].clone();
    one["rows"] = json!(1);
    let write = |host: &mut Host, rows: Json, column: &Json| {
        let asked = json!({"rows": rows, "columns": [column]}).to_string();
        let mut give = |at: usize, to: &mut [u8]| to.copy_from_slice(&bytes[at..at + to.len()]);
        read(&host.write_cells(&asked, high, &mut give))
    };
    let made = number(&write(&mut host, json!([8, 2]), &one));
    let (before, after) = (arrays(&host, high, &["crp"]), arrays(&host, made, &["crp"]));
    for i in 0..9 {
        let from = if i == 8 || i == 2 { 0 } else { i };
        assert_eq!(after[0][i], before[0][from]);
    }
    let refused = [
        (
            json!([9]),
            &one,
            "from 0 to 8, not 9, since the table has 9 rows",
        ),
        (
            json!([0, 1]),
            &columns[0],
            "each of the 2 positions in `rows`",
        ),
    ];
    for (rows, column, says) in refused {
        let document = write(&mut host, rows, column).to_string();
        assert!(!refusal(&document).is_empty());
        assert!(document.contains(says), "{document}");
    }
}

#[test]
fn a_table_is_written_to_files_and_read_again() {
    let (labs, mut host, table) = opened("files", 120);
    let high = number(&read(&host.filter(&above("crp", 37.0).to_string(), table)));
    let place = |name: &str| labs.0.join(name).display().to_string();
    let file = place("high.r8d");
    let asked = json!({"file": file}).to_string();
    assert_eq!(read(&host.write(&asked, high))["kind"], "written");
    let again = number(&read(&host.read(&file)));
    let names = ["id", "crp", "arm"];
    assert_eq!(arrays(&host, again, &names), arrays(&host, high, &names));
    assert_eq!(refusal(&host.write(&asked, high)), "file_exists");
    let asked = json!({"file": file, "overwrite": true}).to_string();
    assert_eq!(read(&host.write(&asked, high))["kind"], "written");

    let file = place("high.csv");
    let asked = json!({"file": file, "descriptor": true}).to_string();
    let written = read(&host.write_table(&asked, high));
    assert!(!written["messages"].as_array().unwrap().is_empty());
    let again = number(&read(&host.open(&json!({"file": file}).to_string())));
    assert_eq!(arrays(&host, again, &names), arrays(&host, high, &names));
    host.tables.insert(80, Held::whole(kinds_table()));
    let asked = json!({"file": place("k.csv")}).to_string();
    assert_eq!(refusal(&host.write_table(&asked, 80)), "columns_sensitive");
}

#[test]
fn a_name_of_the_session_takes_a_table_of_the_page() {
    let (_labs, mut host, labs) = opened("bind", 120);
    let high = number(&read(&host.filter(&above("crp", 37.0).to_string(), labs)));
    let line = read(&host.bind("high", high));
    assert_eq!(line["kind"], "binding");
    assert!(text(&line).starts_with("high: "), "{line}");
    run(&mut host, "n = high |> summarize({n: n()})");
    let n = number(&read(&host.table("n")));
    assert_eq!(arrays(&host, n, &["n"]), [json!([9])]);
    // The statement read the entry of the name, so that a page restores the name first.
    let entries = host.session.log().entries();
    assert_eq!(
        (entries[0].name(), entries[1].reads()),
        (Some("high"), &[0][..])
    );
    for (name, on) in [("two words", high), ("", high), ("high", 99)] {
        assert!(!refusal(&host.bind(name, on)).is_empty());
    }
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
    assert_eq!(read(&host.table_columns(table, 0, 1))["n_columns"], 3);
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
        (&json!("ended"), &json!("interrupted"))
    );
    assert_eq!(host.tables.len(), 1);
    assert_eq!(number(&read(&host.filter(&asked, table))), 2);
}

/// The document of `open()` states the form of a text file, which the read finds or the
/// file's ending gives. A Parquet file and a table made from another have none.
#[test]
fn the_form_of_a_text_file_stands_beside_its_table() {
    let (labs, mut host, table) = opened("text-form", 3);
    let mut open = |name: &str, text: Option<&str>| {
        let file = labs.0.join(name);
        if let Some(text) = text {
            std::fs::write(&file, text).unwrap();
        }
        let made = read(&host.open(&json!({"file": file.display().to_string()}).to_string()));
        assert_eq!(made["kind"], "table_made", "{made}");
        made["text_form"].clone()
    };
    let form = |delimiter: &str| json!({"delimiter": delimiter, "header": true});
    assert_eq!(open("labs.csv", None), form(","));
    assert_eq!(open("semi.csv", Some("a;b\n1;2\n")), form(";"));
    assert_eq!(open("tab.csv", Some("a\tb\n1\t2\n")), form("\t"));
    assert_eq!(open("tab.tsv", Some("a\tb\n1\t2\n")), form("\t"));
    let file = labs.0.join("labs.parquet").display().to_string();
    host.write_table(&json!({"file": file}).to_string(), table);
    let asked = json!({"file": file}).to_string();
    assert!(read(&host.open(&asked)).get("text_form").is_none());
    assert!(read(&host.slice(table, 0..1)).get("text_form").is_none());
}

/// What `recipe_calls()` states of the entry `op` of the text `r8`.
fn entry_of(host: &Host, op: &str, r8: &str) -> Json {
    let asked = json!([{"op": op, "r8": r8}]).to_string();
    read(&host.recipe_calls(&asked))["entries"][0].clone()
}

/// The condition of each question of a filter panel has a text in r8, which is that of the same
/// condition and has the form of the question.
#[test]
fn a_condition_of_a_panel_has_a_text_and_a_form() {
    let host = Host::default();
    let cell = || json!({"val": ["crp"]});
    let int = |i: i32| json!({"$integer": i});
    let missing = || json!({"is_na": [cell()]});
    let listed = || json!({"in": [cell(), ["a", "b"]]});
    let lower = || json!({"cat": [cell()]});
    let range = |ends: Json| {
        let mut of = json!({"kind": "range"});
        for (name, end) in ends.as_object().expect("ends") {
            of[name] = end.clone();
        }
        of
    };
    let of_list = |values: Json, is_negated: bool, or_missing: bool| json!({"kind": "in", "values": values, "is_negated": is_negated, "or_missing": or_missing});
    let ab = || json!(["a", "b"]);
    for (condition, text, form) in [
        (
            json!({">=": [cell(), int(40)]}),
            "crp >= 40",
            range(json!({"least": {"value": int(40)}})),
        ),
        (
            json!({"<": [cell(), 2.5]}),
            "crp < 2.5",
            range(json!({"greatest": {"value": 2.5, "exclusive": true}})),
        ),
        (
            json!({"and": [{">": [cell(), int(-5)]}, {"<=": [cell(), int(60)]}]}),
            "crp > -5 && crp <= 60",
            range(json!({
                "least": {"value": int(-5), "exclusive": true},
                "greatest": {"value": int(60)},
            })),
        ),
        (
            json!({"and": [{">=": [cell(), "2024-03-01"]}, {"<=": [cell(), "2024-03-31"]}]}),
            "crp >= \"2024-03-01\" && crp <= \"2024-03-31\"",
            range(json!({"least": {"value": "2024-03-01"}, "greatest": {"value": "2024-03-31"}})),
        ),
        (
            json!({"===": [cell(), "a"]}),
            "crp == \"a\"",
            json!({"kind": "equals", "value": "a"}),
        ),
        (
            listed(),
            "crp in [\"a\", \"b\"]",
            of_list(ab(), false, false),
        ),
        (
            json!({"!": [listed()]}),
            "!(crp in [\"a\", \"b\"])",
            of_list(ab(), true, false),
        ),
        (
            json!({"or": [missing(), listed()]}),
            "is_missing(crp) || crp in [\"a\", \"b\"]",
            of_list(ab(), false, true),
        ),
        (
            json!({"or": [missing(), {"!": [listed()]}]}),
            "is_missing(crp) || !(crp in [\"a\", \"b\"])",
            of_list(ab(), true, true),
        ),
        (
            json!({"or": [missing(), false]}),
            "is_missing(crp) || false",
            of_list(json!([]), false, true),
        ),
        (
            json!({"!": [missing()]}),
            "!is_missing(crp)",
            json!({"kind": "present"}),
        ),
        (
            json!({"contains": [cell(), "a.B"]}),
            "contains(crp, \"a.B\")",
            json!({"kind": "contains", "string": "a.B", "ignores_case": false}),
        ),
        (
            json!({"contains": [{"to_lowercase": [cell()]}, "a.b"]}),
            "contains(to_lowercase(crp), \"a.b\")",
            json!({"kind": "contains", "string": "a.b", "ignores_case": true}),
        ),
        (
            json!({"matches": [cell(), "(?i)a\\."]}),
            "matches(crp, \"(?i)a\\\\.\")",
            json!({"kind": "matches", "pattern": "(?i)a\\."}),
        ),
        (
            json!({"matches": [lower(), "1"]}),
            "matches(concat(crp), \"1\")",
            json!({"kind": "matches", "pattern": "1", "text": lower()}),
        ),
    ] {
        let given = read(&host.condition_text(&condition.to_string()));
        assert_eq!(given["text"], text);
        let entry = entry_of(&host, "filter", text);
        let mut form = form;
        form["column"] = json!("crp");
        assert_eq!(entry["condition"], form, "{text}: {entry}");
        assert_eq!(entry["reads"], json!(["crp"]));
        // The text gives the condition again.
        let again = host.session.recipe_arguments("filter", text, None);
        let rtemis_r8_shell::RecipeArguments::Filter(again) = again.expect(text) else {
            panic!("{text}")
        };
        assert_eq!(serde_json::to_value(&again).expect("json"), condition);
    }
    for text in [
        "crp > 2.0 * age",
        "crp > 1 && age < 2",
        "crp > 1 && crp > 2",
        "is_missing(crp) || age in [1, 2]",
        "matches(concat(crp, age), \"1\")",
        "crp != 3",
        "!(crp > 3)",
        "crp > mean(crp)",
    ] {
        let entry = entry_of(&host, "filter", text);
        assert_eq!(entry["kind"], "recipe_call", "{text}: {entry}");
        assert_eq!(entry["condition"], Json::Null, "{text}: {entry}");
    }
}

/// The conditions that a filter panel writes have their forms, whose ends and values stay as
/// they are written.
#[test]
fn a_panel_reads_each_condition_that_it_writes() {
    let host = Host::default();
    let int = |i: i32| json!({"$integer": i});
    let of_list = |values: Json, is_negated: bool, or_missing: bool| json!({"column": "crp", "kind": "in", "values": values, "is_negated": is_negated, "or_missing": or_missing});
    let months = |least: &str, greatest: &str| {
        (
            format!("seen >= \"{least}\" && seen < \"{greatest}\""),
            json!({
                "column": "seen",
                "kind": "range",
                "least": {"value": least},
                "greatest": {"value": greatest, "exclusive": true},
            }),
        )
    };
    let at_least = |column: &str, value: Json| json!({"column": column, "kind": "range", "least": {"value": value}});
    for (text, form) in [
        ("crp >= -5".into(), at_least("crp", int(-5))),
        ("crp >= -2.5".into(), at_least("crp", json!(-2.5))),
        months("2024-01-01", "2024-02-01"),
        months("2024-01-01T00:00:00Z", "2024-02-01T00:00:00Z"),
        months("2024-01-01 00:00:00", "2024-02-01 00:00:00"),
        ("crp in []".into(), of_list(json!([]), false, false)),
        (
            "is_missing(crp) || crp in []".into(),
            of_list(json!([]), false, true),
        ),
        ("crp in [true]".into(), of_list(json!([true]), false, false)),
        (
            "crp in [1, -1]".into(),
            of_list(json!([int(1), int(-1)]), false, false),
        ),
        (
            "crp in [1.0, -1.5]".into(),
            of_list(json!([1, -1.5]), false, false),
        ),
        (
            "!(crp in [\"a\"]) || is_missing(crp)".into(),
            of_list(json!(["a"]), true, true),
        ),
        (
            "is_missing(crp) || !(crp in [\"a\"])".into(),
            of_list(json!(["a"]), true, true),
        ),
        ("`body mass` >= 40".into(), at_least("body mass", int(40))),
    ] {
        let entry = entry_of(&host, "filter", &text);
        assert_eq!(entry["condition"], form, "{text}: {entry}");
    }
}

/// Each entry states the columns that it names, and an entry that stores no call is refused,
/// beside the others.
#[test]
fn a_recipe_states_what_each_entry_reads() {
    let mut host = Host::default();
    run(&mut host, "cutoff = 10");
    run(&mut host, "hidden = [\"a\", \"mean b\"]");
    for (op, r8, reads, by_type) in [
        ("filter", "crp > 2.0 * age", json!(["crp", "age"]), false),
        ("filter", "crp > max(doses)", json!(["crp", "doses"]), false),
        (
            "sort",
            "[arm, crp], descending = crp",
            json!(["arm", "crp"]),
            false,
        ),
        (
            "select",
            "[id, \"mean crp\"]",
            json!(["id", "mean crp"]),
            false,
        ),
        (
            "select",
            "[id, each(base_type = \"double\")]",
            json!(["id"]),
            true,
        ),
        ("select", "each(base_type = \"double\")", json!([]), true),
        (
            "select",
            "[id, each(exclude = [crp, `mean b`, id])]",
            json!(["id", "crp", "mean b"]),
            true,
        ),
        (
            "filter",
            "each(base_type = \"double\", exclude = dose) > age",
            json!(["age", "dose"]),
            true,
        ),
    ] {
        let entry = entry_of(&host, op, r8);
        assert_eq!(
            (&entry["reads"], &entry["reads_by_type"]),
            (&reads, &json!(by_type)),
            "{r8}: {entry}"
        );
    }
    for (op, r8, said) in [
        ("filter", "crp > @cutoff", "write `crp > 10`"),
        (
            "filter",
            "crp > @limit",
            "write a number or a string in place of `@limit`",
        ),
        (
            "select",
            "each(exclude = @hidden)",
            "write `each(exclude = [\"a\", \"mean b\"])`",
        ),
        (
            "select",
            "each(exclude = [id, @hidden])",
            "write `each(exclude = [id, \"a\", \"mean b\"])`",
        ),
        ("select", "[id, @hidden]", "write `[id, \"a\", \"mean b\"]`"),
        ("sort", "@hidden", "write `[\"a\", \"mean b\"]`"),
        (
            "select",
            "each(exclude = @gone)",
            "write the names of the columns in place of `@gone`",
        ),
        ("filter", "crp >", ""),
        (
            "filter",
            "crp > 1) |> set({a: 1}",
            "must hold that one call",
        ),
        (
            "filter",
            "crp > 1, verbosity = 0",
            "`verbosity` must be left out",
        ),
        ("sort", "crp, descending = true", "`descending = crp`"),
        ("group", "crp", "not `group`"),
    ] {
        let entry = entry_of(&host, op, r8);
        assert_eq!(entry["severity"], "error", "{entry}");
        assert!(text(&entry).contains(said), "{}", text(&entry));
    }
}

/// The document of a sort states its order, and that of a selection the columns that it names
/// and those that it leaves out, where no other condition selects them.
#[test]
fn a_recipe_states_the_order_and_the_selection() {
    let host = Host::default();
    let selection = |columns: Json, exclude: Json| json!({"columns": columns, "exclude": exclude});
    let abc = "each(exclude = [a, `mean b`, \"c\"])";
    let left_out = || json!(["a", "mean b", "c"]);
    for (op, r8, order, selected) in [
        (
            "sort",
            "[arm, crp], descending = crp",
            json!({"by": ["arm", "crp"], "descending": ["crp"]}),
            Json::Null,
        ),
        (
            "sort",
            "crp",
            json!({"by": ["crp"], "descending": []}),
            Json::Null,
        ),
        (
            "select",
            "[id, \"mean crp\"]",
            Json::Null,
            selection(json!(["id", "mean crp"]), Json::Null),
        ),
        ("select", abc, Json::Null, selection(json!([]), left_out())),
        (
            "select",
            &format!("[id, {abc}]"),
            Json::Null,
            selection(json!(["id"]), left_out()),
        ),
        (
            "select",
            "[id, each(crp, dose)]",
            Json::Null,
            selection(json!(["id", "crp", "dose"]), Json::Null),
        ),
        (
            "select",
            "each()",
            Json::Null,
            selection(json!([]), json!([])),
        ),
        ("select", &format!("[{abc}, id]"), Json::Null, Json::Null),
        (
            "select",
            "each(base_type = \"double\")",
            Json::Null,
            Json::Null,
        ),
        (
            "select",
            "[id, each(starts_with = \"m\", exclude = [a])]",
            Json::Null,
            Json::Null,
        ),
        ("filter", "crp > 1", Json::Null, Json::Null),
    ] {
        let entry = entry_of(&host, op, r8);
        assert_eq!(
            (&entry["order"], &entry["selection"]),
            (&order, &selected),
            "{r8}: {entry}"
        );
    }
}

/// A view that leaves out columns gives the same table after a rename of one of them, and is
/// refused where the table lacks one, which `reads` names.
#[test]
fn a_view_follows_the_columns_that_it_leaves_out() {
    let (_labs, mut host, table) = opened("recipe-hidden", 100);
    let recipe = json!([{"op": "select", "r8": "each(exclude = [crp])"}]);
    let made = read(&host.apply_recipe(&recipe.to_string(), table));
    let columns = made["n_columns"].clone();
    let made = number(&made);
    let names = json!({"recipe": recipe, "from": ["crp"], "to": ["CRP mg"]});
    let renamed = read(&host.rename_recipe(&names.to_string()))["recipe"].clone();
    assert_eq!(renamed[0]["r8"], "each(exclude = [`CRP mg`])");
    let other = number(&read(&host.rename(&names.to_string(), table)));
    let again = read(&host.apply_recipe(&renamed.to_string(), other));
    assert_eq!(again["n_columns"], columns);
    assert_eq!(host.hash(number(&again), true), host.hash(made, true));

    // Without the column, as after its deletion.
    let entry = entry_of(&host, "select", "each(exclude = [crp])");
    assert_eq!(entry["reads"], json!(["crp"]));
    let refused = read(&host.apply_recipe(&recipe.to_string(), made));
    assert_eq!(refused["entry"], 0, "{refused}");
    assert!(text(&refused).contains("crp"), "{}", text(&refused));
}

/// A recipe gives the rows and the columns of its calls one after another, its refusal states
/// the entry, and a rename keeps what it gives.
#[test]
fn a_recipe_makes_the_table_of_its_entries() {
    let (_labs, mut host, table) = opened("recipe", 100);
    let recipe = json!([
        {"op": "filter", "r8": "crp >= 10 ?? false  # high"},
        {"op": "sort", "r8": "crp, descending = crp"},
        {"op": "filter", "r8": "crp == max(crp)"},
        {"op": "filter", "r8": "true"},
        {"op": "select", "r8": "[each(base_type = \"double\"), id]"},
    ]);
    let made = read(&host.apply_recipe(&recipe.to_string(), table));
    assert_eq!(
        (&made["n_rows"], &made["n_columns"]),
        (&json!(2), &json!(2))
    );
    let said = made["messages"].to_string();
    assert!(said.contains("reads no column"), "{said}");
    let made = number(&made);
    let names = json!({"recipe": recipe, "from": ["crp", "id"], "to": ["id", "CRP mg"]});
    let renamed = read(&host.rename_recipe(&names.to_string()));
    let texts = renamed["recipe"].as_array().expect("entries").iter();
    let texts: Vec<_> = texts.map(|e| e["r8"].as_str().expect("a text")).collect();
    assert_eq!(
        texts,
        [
            "id >= 10 ?? false  # high",
            "id, descending = id",
            "id == max(id)",
            "true",
            "[each(base_type = \"double\"), `CRP mg`]"
        ]
    );
    let other = number(&read(&host.rename(&names.to_string(), table)));
    let again = number(&read(
        &host.apply_recipe(&renamed["recipe"].to_string(), other),
    ));
    let back = json!({"from": ["id", "CRP mg"], "to": ["crp", "id"]});
    let again = number(&read(&host.rename(&back.to_string(), again)));
    assert_eq!(host.hash(again, true), host.hash(made, true));

    let whole = number(&read(&host.apply_recipe("[]", table)));
    assert_eq!(host.hash(whole, true), host.hash(table, true));
    for (entry, code) in [
        (json!({"op": "filter", "r8": "crpp > 1"}), "crpp"),
        (json!({"op": "select", "r8": "[crpp]"}), "crpp"),
        (json!({"op": "filter", "r8": "crp >"}), ""),
        (json!({"op": "group", "r8": "crp"}), "group"),
        (json!({"op": "sort", "r8": "id"}), "id"),
    ] {
        let recipe = json!([{"op": "select", "r8": "crp"}, entry]);
        let refused = read(&host.apply_recipe(&recipe.to_string(), table));
        assert_eq!(
            (&refused["severity"], &refused["entry"]),
            (&json!("error"), &json!(1)),
            "{refused}"
        );
        assert!(text(&refused).contains(code), "{}", text(&refused));
    }
    assert_eq!(
        refusal(&host.apply_recipe("[]", 999)),
        crate::typed::RELEASED
    );
    let refused = read(&host.rename_recipe(
        &json!({"recipe": [{"op": "sort", "r8": "crp)"}], "from": [], "to": []}).to_string(),
    ));
    assert_eq!(refused["entry"], 0);
}
