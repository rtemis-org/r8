use std::collections::BTreeSet;
use std::path::PathBuf;
use std::sync::Arc;

use rtemis_r8::access::ColumnFacts;
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::table::owned::{FactorColumn, OwnedColumn};
use rtemis_r8_shell::{Table, Transcript};
use serde_json::{Value as Json, json};

use super::*;

/// The documents that `text` gives.
/// The documents of a text but for those of its statements' starts.
fn run(host: &mut Host, text: &str) -> Vec<Json> {
    let mut sent = all_of(host, text);
    sent.retain(|d| d["kind"] != "started");
    sent
}

fn all_of(host: &mut Host, text: &str) -> Vec<Json> {
    let mut sent = Vec::new();
    host.run(text, &mut |d| sent.push(read(&d)));
    sent
}

fn read(document: &str) -> Json {
    serde_json::from_str(document).expect("a document of JSON")
}

/// The text of a document's lines.
fn text(document: &Json) -> String {
    let line = |l: &Json| -> String {
        let spans = l.as_array().expect("a line").iter();
        spans.map(|s| s[0].as_str().expect("a text")).collect()
    };
    let lines = document["lines"].as_array().expect("the lines").iter();
    lines.map(line).collect::<Vec<_>>().join("\n")
}

fn kinds(sent: &[Json]) -> Vec<(&str, u64)> {
    sent.iter()
        .map(|d| {
            (
                d["kind"].as_str().unwrap(),
                d["statement_index"].as_u64().unwrap(),
            )
        })
        .collect()
}

/// A CSV file of `rows` rows in a folder of its own, which its drop removes.
struct Labs(PathBuf);

impl Labs {
    fn new(name: &str, rows: usize) -> Labs {
        let folder = std::env::temp_dir().join(format!("r8-web-{name}-{}", std::process::id()));
        std::fs::create_dir_all(&folder).expect("a folder");
        let row = |i: usize| match i {
            2 => "c,,2\n".to_string(),
            _ => format!("p{i},{}.123456,{}\n", i % 40, i % 3),
        };
        let csv: String = ["id,crp,arm\n".to_string()]
            .into_iter()
            .chain((0..rows).map(row))
            .collect();
        std::fs::write(folder.join("labs.csv"), csv).expect("a file");
        Labs(folder)
    }

    fn read(&self) -> String {
        let path = self.0.join("labs.csv").display().to_string();
        format!("labs = read_table({})", json!(path))
    }
}

impl Drop for Labs {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

/// The only document that `text`, a command, gives.
fn command(host: &mut Host, text: &str) -> String {
    let mut sent = Vec::new();
    host.run(text, &mut |d| sent.push(d));
    assert_eq!(sent.len(), 1, "{sent:?}");
    sent.remove(0)
}

/// Each output is a document of its statement as it comes, and one ends each statement
/// with its name, its position in the log, and what it read.
#[test]
fn each_output_is_a_document() {
    let mut host = Host::default();
    let sent = run(&mut host, "a = 10\na");
    let expected = [("binding", 0), ("ended", 0), ("value", 1), ("ended", 1)];
    assert_eq!(kinds(&sent), expected);
    assert_eq!(text(&sent[0]), "a: 10");
    assert_eq!(text(&sent[2]), "10");
    let place = |line: u32, character: u32| json!({"line": line, "character": character});
    let end = json!({
        "kind": "ended", "state": "value", "names": [], "log_index": 1, "reads": [0],
        "at": {"start": place(1, 0), "end": place(1, 1)}, "statement_index": 1,
        "type_label": {"type": "integer", "detail": "10"},
    });
    assert_eq!(sent[3], end);
    assert_eq!(sent[1]["names"], json!(["a"]));
}

/// A statement tells its place before it runs, one that fails too. A text with a mistake of
/// syntax starts none.
#[test]
fn a_statement_tells_its_start() {
    let mut host = Host::default();
    let sent = all_of(&mut host, "a = 1 # one\n\nnosuch\nb = 2");
    let expected = [
        ("started", 0),
        ("binding", 0),
        ("ended", 0),
        ("started", 1),
        ("error", 1),
        ("ended", 1),
    ];
    assert_eq!(kinds(&sent), expected);
    let place = |line: u32, character: u32| json!({"line": line, "character": character});
    assert_eq!(
        sent[0]["at"],
        json!({"start": place(0, 0), "end": place(0, 5)})
    );
    assert_eq!(
        sent[3]["at"],
        json!({"start": place(2, 0), "end": place(2, 6)})
    );
    let sent = all_of(&mut host, "a = 1\nx = = 3");
    assert_eq!(kinds(&sent), [("error", 0), ("ended", 0)]);
}

/// A table is a page of its first rows, and the host gives the others until the page lets
/// the output go.
#[test]
fn a_table_is_shown_by_pages() {
    let labs = Labs::new("pages", 120);
    let mut host = Host::default();
    run(&mut host, &labs.read());
    let sent = run(&mut host, "labs\nlabs |> filter(arm == 1)");
    let table = &sent[0];
    assert_eq!(
        (&table["kind"], &table["output_id"]),
        (&json!("table"), &json!(1))
    );
    assert_eq!(
        (&table["n_rows"], &table["n_columns"]),
        (&json!(120), &json!(3))
    );
    let crp = &table["columns"][1];
    assert_eq!(crp["cells"].as_array().map(Vec::len), Some(50));
    assert_eq!(
        (&crp["cells"][1], &crp["cells"][2]),
        (&json!("1.1235"), &Json::Null)
    );
    assert_eq!(
        (&crp["exact"][1], &crp["missing"]),
        (&json!("1.123456"), &json!(1))
    );
    assert_eq!(sent[2]["output_id"], 2);

    let next = read(&host.page(1, 118..200, 0..1));
    assert_eq!(
        (&next["row_offset"], &next["first_row_number"]),
        (&json!(118), &json!(119))
    );
    assert_eq!(next["columns"][0]["cells"], json!(["p118", "p119"]));
    assert_eq!(next["columns"].as_array().map(Vec::len), Some(1));
    host.release(1);
    let gone = read(&host.page(1, 0..1, 0..1));
    assert_eq!(gone["kind"], "message");
    assert_eq!(text(&gone), GONE);
    assert_eq!(read(&host.page(2, 0..1, 0..1))["n_rows"], 40);
}

/// A page shows a table as r8's prompt prints it: its first and last rows, and the columns
/// that the width holds.
#[test]
fn a_table_is_laid_out_as_the_prompt_prints_it() {
    let labs = Labs::new("layout", 120);
    let mut host = Host::default();
    run(&mut host, &labs.read());
    let output = &run(&mut host, "labs")[0];
    assert_eq!(output["output_id"], 1);
    assert_eq!(output["lines"], read(&host.layout(1, WIDTH))["lines"]);
    let mut session = Session::new();
    let mut given = Transcript::default();
    let typed = format!("{}\nlabs", labs.read());
    assert!(session.run(&typed, &mut given).is_ok());
    let Some(Value::Table(table)) = session.get("labs") else {
        panic!("`labs` holds a table");
    };
    for width in [80, 24] {
        let printed = Value::Table(table.clone()).layout(width).to_string();
        let shown = read(&host.layout(1, width));
        assert_eq!(shown["kind"], "value");
        assert_eq!(text(&shown), printed.trim_end(), "{width} characters");
        assert!(printed.contains("p119"), "the last row");
    }
    host.release(1);
    assert_eq!(text(&read(&host.layout(1, 80))), GONE);
}

/// `:view` gives the page of a viewer the number of its table, and the page then asks for its
/// cells, its rows by a condition and an order, and the completions of a condition.
#[test]
fn a_viewer_asks_for_the_rows_that_it_shows() {
    let labs = Labs::new("viewer", 120);
    let mut host = Host::default();
    run(&mut host, &labs.read());
    let printed = run(&mut host, "labs |> filter(arm == 2)")[0]["output_id"].clone();
    let entries = read(&command(&mut host, ":log"))["entries"].clone();
    let view = read(&command(&mut host, ":view labs |> filter(arm == 1)"));
    let (kind, output) = (&view["kind"], &view["output"]);
    assert_eq!(kind, "view");
    assert_eq!(view["text"], "labs |> filter(arm == 1)");
    assert!(text(&view).starts_with("`:view` must be run in a terminal of VS Code"));
    assert_eq!(read(&command(&mut host, ":log"))["entries"], entries);
    let ask = |method: &str, params: Json| {
        let question = json!({"method": method, "params": params}).to_string();
        let answer = read(&host.viewer(&question));
        assert_eq!(answer["kind"], "viewer_answer");
        answer["answer"].clone()
    };
    let page = |output: &Json| json!({"output": output, "rows": [0, 2], "columns": [0, 1]});
    assert_eq!(ask("r8/page", page(output))["n_rows"], 40);
    let opened = ask("r8/open", json!({"name": "labs"}))["output"].clone();
    assert_eq!(ask("r8/page", page(&opened))["n_rows"], 120);
    assert_eq!(
        ask("r8/open", json!({"name": "none"})),
        json!({"output": null})
    );
    let shown = json!({"shown": printed, "text": "labs |> filter(arm == 2)"});
    let shown = ask("r8/open", shown)["output"].clone();
    assert_eq!(ask("r8/page", page(&shown))["n_rows"], 40);
    let lost = json!({"shown": 99, "text": "labs"});
    assert_eq!(ask("r8/open", lost), json!({"output": null}));
    let by = json!([{"name": "arm", "descending": true}]);
    let of = json!({"output": opened, "request": 1, "condition": "crp > 20", "by": by});
    let found = ask("r8/arrange", of);
    assert!(found["rows"].as_u64().is_some_and(|n| n > 0 && n < 120));
    let statement = "labs |>\n  filter(crp > 20 ?? false) |>\n  sort(arm, descending = arm)";
    assert_eq!(found["statement"], statement);
    assert_eq!(ask("r8/page", page(&opened))["n_rows"], found["rows"]);
    let of = json!({"output": opened, "text": "cr", "cursor": 2});
    assert_eq!(ask("r8/condition", of)["completions"][0]["text"], "crp");
    assert!(ask("r8/role_styles", json!({}))["missing"]["dark"].is_string());
    for (method, output) in [("r8/none", &opened), ("r8/page", &json!(99))] {
        assert_eq!(ask(method, page(output)), Json::Null, "{method}");
    }
    ask("r8/close", json!({"output": opened}));
    assert_eq!(ask("r8/page", page(&opened)), Json::Null);
    assert_eq!(read(&host.viewer("{"))["answer"], Json::Null);
}

/// A stop ends the sort of a viewer, of all rows and of those of a condition. Its pages stay, and
/// the session goes on.
#[test]
fn a_stop_ends_the_sort_of_a_viewer() {
    let labs = Labs::new("viewer-stop", 200_000);
    let mut host = Host::default();
    run(&mut host, &labs.read());
    let output = read(&command(&mut host, ":view labs"))["output"].clone();
    let ask = |method: &str, of: Json| {
        let question = json!({"method": method, "params": of}).to_string();
        read(&host.viewer(&question))["answer"].clone()
    };
    let by = json!([{"name": "id", "descending": false}]);
    for (request, condition) in [(1, Json::Null), (2, json!("crp * 2 > arm"))] {
        let of = json!({"output": output, "request": request, "condition": condition, "by": by});
        guard::STOP.set(true);
        let stopped = ask("r8/arrange", of.clone());
        assert!(
            !guard::STOP.take(),
            "the walk of {request} asks for the stop"
        );
        assert_eq!(
            (&stopped["rows"], &stopped["total"]),
            (&Json::Null, &json!(200_000))
        );
        assert_eq!((&stopped["condition"], &stopped["by"]), (&condition, &by));
        assert!(
            stopped["message"]
                .as_str()
                .is_some_and(|m| m.starts_with("You stopped this filter or sort."))
        );
        let page = json!({"output": output, "rows": [0, 1], "columns": [0, 1]});
        assert_eq!(ask("r8/page", page)["n_rows"], 200_000);
        assert!(ask("r8/arrange", of)["rows"].is_number());
    }
    assert_eq!(run(&mut host, "labs")[0]["kind"], "table");
}

/// No document holds a cell of a sensitive column: neither the output of a table, nor
/// another page of it.
#[test]
fn a_document_withholds_a_sensitive_column() {
    let columns = vec![
        OwnedColumn::Integer(vec![1, 2].into()),
        OwnedColumn::Double(vec![7007.25, 7008.25].into()),
    ];
    let mut meta = TableMetadata::builder(2);
    for (c, sensitive) in columns.iter().zip([false, true]) {
        let mut facts = ColumnFacts::default();
        facts.sensitive = sensitive;
        meta.push(c.stored_type(), facts);
    }
    let names = Arc::new(["id", "crp"].into_iter().collect());
    let table = Table::new(2, names, columns, Arc::new(meta.finish())).expect("a table");
    let mut host = Host::default();
    host.session.set_plots("on").expect("the plots");
    let mut sent = Vec::new();
    let mut page = Page {
        options: options(&host.session),
        tables: &mut host.tables,
        shown: &mut host.shown,
        text: "",
        statement: 0,
        label: None,
        has_chart: false,
        n_logged: 0,
        send: &mut |d| sent.push(d),
    };
    page.value(&Value::Table(table), SourceSpan { start: 0, end: 0 });
    sent.push(host.page(1, 0..2, 0..2));
    assert_eq!(sent.len(), 2);
    for document in sent {
        assert!(!document.contains("700"), "{document}");
        let crp = &read(&document)["columns"][1];
        assert_eq!((&crp["sensitive"], crp.get("cells")), (&json!(true), None));
        assert_eq!(crp.get("exact"), None);
    }
}

/// An error has its place in UTF-16 units and the edit that corrects it, and ends the text.
#[test]
fn an_error_ends_the_text_and_states_its_place() {
    let mut host = Host::default();
    let sent = run(&mut host, "a = 1\n\"😀\" == nosuch\nb = 2");
    let expected = [("binding", 0), ("ended", 0), ("error", 1), ("ended", 1)];
    assert_eq!(kinds(&sent), expected);
    let start = json!({"line": 1, "character": 8});
    assert_eq!(sent[2]["at"]["start"], start, "{}", sent[2]);
    assert_eq!(
        (&sent[2]["severity"], &sent[3]["state"]),
        (&json!("error"), &json!("failed"))
    );
    assert!(text(&sent[2]).contains("nosuch"), "{}", sent[2]);
    let sent = run(&mut host, "b");
    assert_eq!(sent[0]["kind"], "error", "`b` was not run");

    let sent = run(&mut host, "x = = 3");
    assert_eq!(kinds(&sent), [("error", 0), ("ended", 0)]);
}

/// A stop and a fault end the statement, and the session keeps the names before it.
#[test]
fn a_stop_and_a_fault_keep_the_session() {
    let labs = Labs::new("stop", 200_000);
    let mut host = Host::default();
    run(&mut host, "kept = 1");
    guard::STOP.set(true);
    let sent = run(&mut host, &labs.read());
    let last = sent.last().expect("a document");
    assert_eq!(
        (&last["kind"], &last["state"]),
        (&json!("ended"), &json!("interrupted"))
    );
    let stopped = "The statement was stopped. It gave no value, and each name keeps the one \
                   that it had.";
    assert_eq!(text(last), stopped);
    assert_eq!(run(&mut host, "labs")[0]["kind"], "error");
    assert_eq!(text(&run(&mut host, "kept")[0]), "1");

    let line = line!() + 1;
    let ran = guarded(|| panic!("a fault"));
    assert_eq!(ran, Ended::<()>::Fault(format!("tests.rs:{line}")));
    assert_eq!(guarded(|| 1), Ended::Whole(1));
    let fault = OutputDocument::Ended(End::Fault("sort.rs:7")).json(0);
    let fault = read(&fault);
    assert_eq!(fault["state"], "fault");
    assert!(text(&fault).contains("`sort.rs:7`"), "{fault}");
}

/// The module that a page starts again words the end of the statement that the one before
/// it ran.
#[test]
fn a_statement_ends_in_another_worker() {
    let lost = read(&restarted("", 2, false));
    assert_eq!(
        (&lost["kind"], &lost["state"], &lost["statement_index"]),
        (&json!("ended"), &json!("lost"), &json!(2))
    );
    assert!(text(&lost).contains("no value, and each name keeps its value.\n"));
    let stopped = read(&restarted("a\nb\nc", 0, true));
    assert_eq!(stopped["state"], "interrupted");
    let expected = "The statement was stopped. It gave no value. The values of `a`, `b`, and `c` \
                    were lost.\n  Suggestion: run the statements that make them again";
    assert_eq!(text(&stopped), expected);
}

/// Each function of the page answers a fault of r8 with its message, and a completion with
/// none, and the session goes on.
#[test]
fn every_call_survives_a_fault() {
    let labs = Labs::new("faults", 120);
    let mut host = Host::default();
    run(&mut host, &[&labs.read(), "\nlabs"].concat());
    type Call = fn(&Host) -> String;
    let calls: [(&str, Call); 4] = [
        ("page", |h| h.page(1, 0..1, 0..1)),
        ("help", |h| h.help("filter")),
        ("values", |h| h.values()),
        ("columns", |h| h.columns("labs", 0, 1)),
    ];
    for (name, call) in calls {
        guard::FAULT.set(true);
        let failed = read(&call(&host));
        assert_eq!(failed["kind"], "message", "{name}");
        assert_eq!(failed["severity"], "error", "{name}");
        let told = text(&failed);
        assert!(
            told.starts_with("r8 failed by a fault of its own and gave no answer."),
            "{told}"
        );
        assert!(told.contains("`guard.rs:"), "{told}");
        assert_eq!(
            read(&call(&host))["kind"],
            if name == "page" { "table" } else { name }
        );
    }
    guard::FAULT.set(true);
    assert_eq!(read(&host.complete("lab", 0, 3))["completions"], json!([]));
    guard::FAULT.set(true);
    let call = read(&host.call_help("filter(", 0, 7));
    assert_eq!(call["function"], Json::Null);
    guard::FAULT.set(true);
    let failed = run(&mut host, "x = 1");
    assert_eq!((failed.len(), &failed[0]["state"]), (1, &json!("fault")));
    assert_eq!(run(&mut host, "labs")[0]["kind"], "table");
}

/// A call that the page makes from its `send()` gets an error message, and the statement
/// that runs goes on.
#[test]
fn a_call_from_send_gets_a_message() {
    let host = RefCell::new(Host::default());
    let (mut sent, mut answers) = (Vec::new(), Vec::new());
    let mut send = |d: String| {
        sent.push(read(&d));
        let mut answer = |d: String| answers.push(read(&d));
        with_host(&host, &mut answer, |h, send| send(h.page(1, 0..1, 0..1)));
    };
    with_host(&host, &mut send, |h, send| h.run("a = 1", send));
    assert_eq!(kinds(&sent), [("started", 0), ("binding", 0), ("ended", 0)]);
    assert_eq!(answers.len(), 3);
    assert!(answers.iter().all(|a| text(a) == BUSY), "{answers:?}");
}

#[test]
fn completions_and_help_are_documents() {
    let mut host = Host::default();
    run(&mut host, "labels = 1");
    let found = read(&host.complete("a = 1\nlab", 1, 3));
    let found = &found["completions"][0];
    assert_eq!(found["text"], "labels", "{found}");
    let place = |character: u32| json!({"line": 1, "character": character});
    assert_eq!(found["at"], json!({"start": place(0), "end": place(3)}));
    assert_eq!(found["closing"], "");
    let found = read(&host.complete("labels |> filt", 0, 14));
    assert_eq!(found["completions"][0]["closing"], ")", "{found}");
    for (question, start) in [("?fil", 1), (":help fil", 6), (" ? fil", 3)] {
        let found = read(&host.complete(question, 0, question.len()));
        let found = &found["completions"][0];
        assert_eq!(
            (&found["text"], &found["closing"]),
            (&json!("filter"), &json!(""))
        );
        assert_eq!(found["at"]["start"]["character"], start, "{question}");
    }
    assert_eq!(
        read(&host.complete("?nosuch", 0, 7))["completions"],
        json!([])
    );

    let help = read(&host.help("filter"));
    assert_eq!(help["kind"], "help");
    assert_eq!(help["lines"][0][0], json!(["filter", "function"]));
    let documents = run(&mut host, "filter");
    let title = documents.iter().find(|d| d["kind"] == "title");
    let title = title.expect("the title of the function");
    assert_eq!(
        (&title["topic"], &title["lines"]),
        (&json!("filter"), &json!([help["lines"][0]]))
    );
    for (question, topic) in [("?filter", "filter"), ("?Syntax", "syntax"), ("?", "")] {
        let help = &run(&mut host, question)[0];
        assert_eq!(
            (&help["kind"], &help["topic"]),
            (&json!("help"), &json!(topic))
        );
        assert!(
            help["title"].as_str().is_some_and(|t| t.contains(topic)),
            "{help}"
        );
    }
    let none = read(&host.help("nosuchtopic"));
    assert_eq!(
        (&none["kind"], &none["severity"]),
        (&json!("message"), &json!("error"))
    );
}

/// The names of the session and the columns of a table are documents without a cell.
#[test]
fn values_and_columns_are_documents() {
    let labs = Labs::new("values", 5);
    let mut host = Host::default();
    let none = read(&host.values());
    assert_eq!(none["values"], json!([]));
    let message = none["message"].as_str().expect("a message");
    assert!(
        message.starts_with("No name holds a value yet."),
        "{message}"
    );

    run(&mut host, &[&labs.read(), "\ncutoff = 10"].concat());
    let values = read(&host.values());
    let expected = json!([
        {"name": "labs", "line": "table, 5 rows × 3 columns", "n_columns": 3},
        {"name": "cutoff", "line": "integer, 10", "n_columns": null},
    ]);
    assert_eq!(
        (&values["values"], &values["message"]),
        (&expected, &Json::Null)
    );

    let columns = read(&host.columns("labs", 1, 1));
    let crp = json!({"name": "crp", "type": "double", "unit": null, "description": null});
    assert_eq!(
        (&columns["n_columns"], &columns["columns"]),
        (&json!(3), &json!([crp]))
    );
    let none = json!({"kind": "columns", "n_columns": 0, "columns": []});
    for name in ["cutoff", "nosuch"] {
        assert_eq!(read(&host.columns(name, 0, 9)), none, "{name}");
    }
}

#[test]
fn the_help_of_a_call_marks_its_argument() {
    let host = Host::default();
    let call = read(&host.call_help("a = 1\nsort(labs, by = ", 1, 16));
    assert_eq!(call["function"], "sort", "{call}");
    let active = call["active"].as_u64().expect("an argument") as usize;
    assert_eq!(call["arguments"][active]["name"], "by");
    assert_eq!(read(&host.call_help("a = 1", 0, 3))["function"], Json::Null);
}

/// A command gives one document of its answer, and the session's log holds no command.
#[test]
fn a_command_gives_its_answer() {
    let mut host = Host::default();
    let empty = &run(&mut host, ":log")[0];
    assert!(
        empty["message"]
            .as_str()
            .unwrap()
            .starts_with("No statement has run yet.")
    );
    run(&mut host, "a = 10\nb = a + 1");
    let answer = |host: &mut Host, text: &str| {
        let mut sent = run(host, text);
        assert_eq!(sent.len(), 1, "{text}");
        let sent = sent.remove(0);
        assert_eq!(sent.get("statement_index"), None, "{text}");
        sent
    };
    assert_eq!(answer(&mut host, ":values"), read(&host.values()));
    assert_eq!(answer(&mut host, "?filter"), read(&host.help("filter")));
    let log = answer(&mut host, ":log");
    let entries = json!([
        {"text": "a = 10", "name": "a", "reads": []},
        {"text": "b = a + 1", "name": "b", "reads": [0]},
    ]);
    assert_eq!((&log["kind"], &log["entries"]), (&json!("log"), &entries));
    for (command, message) in [
        (
            ":save a.r8",
            "`:save` must be run in r8 at a terminal, not on a web page.",
        ),
        (
            ":run a.r8",
            "`:run` must be run in r8 at a terminal, not on a web page.",
        ),
        (
            ":quit",
            "`:quit` must be run in r8 at a terminal, not on a web page.",
        ),
        (
            "help(filter)",
            "The help must be asked for with `?`.\n  Suggestion: ?filter",
        ),
        (
            ":qit",
            "r8 has no command `:qit`.\n  Suggestion: leave r8 with `:quit`, or Ctrl-D",
        ),
    ] {
        assert_eq!(text(&answer(&mut host, command)), message);
    }
}

/// A removed name has no value, and its statements stay in the log.
#[test]
fn a_removed_name_is_unknown_to_statements() {
    let mut host = Host::default();
    run(&mut host, "a = 1\nb = a\na = 2");
    host.remove("a");
    host.remove("none");
    let values = read(&host.values());
    let names: Vec<&Json> = values["values"].as_array().unwrap().iter().collect();
    assert_eq!(names.len(), 1, "{values}");
    assert_eq!(names[0]["name"], "b");
    let sent = run(&mut host, "c = a");
    assert_eq!(sent[0]["kind"], "error");
    assert!(text(&sent[0]).contains("`a`"), "{}", sent[0]);
    let sent = run(&mut host, "a = 3\nc = a");
    assert_eq!(sent.last().unwrap()["state"], "value");
    assert_eq!(sent.last().unwrap()["reads"], json!([3]));
}

/// The command sets the plots of the tables shown after it and of each page asked for, and
/// a wrong argument sets nothing.
#[test]
fn a_table_has_plots_after_the_command() {
    let mut host = Host::default();
    let labs = Labs::new("plots", 40);
    run(&mut host, &labs.read());
    let plot = |t: &Json, i: usize| t["columns"][i]["plot"].clone();
    assert_eq!(plot(&run(&mut host, "labs")[0], 1), Json::Null);
    let on = &run(&mut host, ":distributions on")[0];
    assert_eq!(text(on), "Tables print with a plot of each column.");
    assert_eq!(run(&mut host, ":distributions yes")[0]["severity"], "error");
    let shown = &run(&mut host, "labs")[0];
    let lines = plot(shown, 1);
    assert!(lines[1].as_str().expect("a line").contains('█'), "{lines}");
    // The texts are distinct.
    assert_eq!(plot(shown, 0), json!(["", ""]));
    assert_eq!(plot(&read(&host.page(1, 1..2, 0..2)), 1), lines);
    run(&mut host, ":distributions off");
    assert_eq!(plot(&run(&mut host, "labs")[0], 1), Json::Null);
}

/// The answer to the command says that the log is empty, and a page has no `:save` to name.
#[test]
fn a_reset_starts_the_session_of_a_page_over() {
    let mut host = Host::default();
    run(&mut host, "a = 1");
    let refused = &run(&mut host, ":reset")[0];
    assert_eq!(refused["severity"], "error");
    assert!(!text(refused).contains(":save") && refused.get("is_reset").is_none());
    run(&mut host, "b = 2");
    assert_eq!(run(&mut host, ":reset")[0]["severity"], "error");
    let done = &run(&mut host, ":reset")[0];
    assert_eq!(
        (&done["kind"], &done["is_reset"]),
        (&json!("message"), &json!(true))
    );
    let ended = &run(&mut host, "c = 3")[1];
    assert_eq!(
        (&ended["state"], &ended["reads"]),
        (&json!("value"), &json!([]))
    );
}

/// Enter runs a complete text, and starts a line in any other.
#[test]
fn a_text_is_complete_where_no_line_continues_it() {
    let host = Host::default();
    let of = |text: &str| read(&host.is_complete(text))["is_complete"] == json!(true);
    for text in [
        "",
        "a = 1",
        "labs |> filter(crp > 1)",
        ":values",
        "?filter",
        "a = )",
    ] {
        assert!(of(text), "{text}");
    }
    for text in [
        "labs |> filter(",
        "a =",
        "labs |>",
        "filter(labs,\n  crp > 1",
    ] {
        assert!(!of(text), "{text}");
    }
    let spaces = |text: &str| read(&host.is_complete(text))["indentation"].clone();
    assert_eq!(spaces("labs |>\n  filter("), json!(4));
    assert_eq!(spaces("a = 1"), json!(0));
    assert_eq!(spaces("\"\"\"\n  a"), json!(null));
}

/// The descriptor that the module writes gives a file of texts its factors, with their
/// order and an unused level, and `levels()` gives them back.
#[test]
fn the_levels_of_a_page_make_a_file_of_texts_factors() {
    let labs = Labs::new("levels", 3);
    let place = |name: &str| labs.0.join(name).display().to_string();
    let mut host = Host::default();
    let csv = "site,arm,n\nmid,b,1\nlow,\"a \"\"x\"\"\",2\n,b,3\nmid,b,4\n";
    std::fs::write(place("t.csv"), csv).expect("a file");
    let file = place("t.parquet");
    let write = format!("read_table({:?}) |> write_table({file:?})", place("t.csv"));
    assert_eq!(run(&mut host, &write).last().unwrap()["state"], "value");
    let of = |fields: &[&str]| fields.iter().map(|f| format!("{f}\0")).collect::<String>();
    let told = |fields: &[&str]| {
        let told = describe(&file, "t.parquet", &of(fields)).expect("a message");
        text(&read(&told))
    };
    let site = ["site", "1", "3", "low", "mid", "high"];
    for (fields, message) in [
        (
            &["site", "0", "1", "mid"][..],
            "The column `site` of `t.parquet` holds \"low\", which is none of the levels that were given.\n  \
             Suggestion: add \"low\" to the levels of `site`",
        ),
        (
            &["n", "0", "1", "1"],
            "The column `n` of `t.parquet` must hold text to have levels, not integer.",
        ),
        (
            &["sit", "0", "0"],
            "`t.parquet` has no column `sit`, for which levels were given.",
        ),
        (
            &["site", "0", "2", "low", "low"],
            "The levels of `site` must differ from one another, and \"low\" was given twice.",
        ),
        (
            &["site", "0", "9", "low"],
            "A column's name or a level holds an invisible character (U+0000), which r8 cannot store in a text.\n  \
             Suggestion: remove it from the names and the levels that were given",
        ),
    ] {
        assert_eq!(told(fields), message);
    }
    assert!(!labs.0.join("t.parquet.r8h").exists());
    let fields = of(&[&site[..], &["arm", "0", "2", "b", "a \"x\""]].concat());
    assert_eq!(describe(&file, "t.parquet", &fields), None);
    let statement = format!(
        "t = read_table({file:?}, descriptor = {:?})",
        place("t.parquet.r8h")
    );
    assert_eq!(run(&mut host, &statement).last().unwrap()["state"], "value");
    let shown = &run(&mut host, "t")[0]["columns"][0];
    assert_eq!(shown["qualifier"], "3 levels");
    assert_eq!(shown["cells"], json!(["mid", "low", null, "mid"]));
    let expected = json!([
        {"name": "site", "levels": ["low", "mid", "high"], "is_ordered": true},
        {"name": "arm", "levels": ["b", "a \"x\""], "is_ordered": false},
    ]);
    assert_eq!(read(&host.levels("t"))["columns"], expected);
    assert_eq!(read(&host.levels("nosuch"))["columns"], json!([]));
}

/// A call that opens a file with the levels of its factors makes them from its texts, writes
/// no descriptor, and refuses a text that is none of the levels.
#[test]
fn a_file_of_texts_opens_with_the_levels_of_its_factors() {
    let labs = Labs::new("open-levels", 3);
    let file = labs.0.join("t.csv").display().to_string();
    std::fs::write(&file, "site,n\nmid,1\nlow,2\n,3\n").expect("a file");
    let beside = labs.0.join("t.csv.r8h");
    let mut host = Host::default();
    let mut open = |of: Json| {
        let mut asked = json!({"file": file});
        asked
            .as_object_mut()
            .unwrap()
            .extend(of.as_object().unwrap().clone());
        read(&host.open(&asked.to_string()))
    };
    let site = |levels: Json| json!({"levels": {"site": levels}});
    let made = open(site(
        json!({"levels": ["low", "mid", "high"], "is_ordered": true}),
    ));
    let refused = [
        open(site(json!({"levels": ["mid"]}))),
        open(site(json!({"levels": ["low", "mid", "a\0"]}))),
    ]
    .map(|d| text(&d));
    assert!(refused[0].contains("holds \"low\", which is none of the levels"));
    assert!(refused[1].contains("an invisible character (U+0000)"));
    assert!(!beside.exists());
    let number = made["table"].as_u64().expect("a table") as usize;
    host.bind("t", number);
    let expected = json!([
        {"name": "site", "levels": ["low", "mid", "high"], "is_ordered": true},
    ]);
    assert_eq!(read(&host.levels("t"))["columns"], expected);
    assert_eq!(
        run(&mut host, "t")[0]["columns"][0]["cells"],
        json!(["mid", "low", null])
    );
}

/// The factors that a Parquet file marks have the file's levels in its order, those of no cell
/// included, without levels in the call; levels in the call take their place.
#[test]
fn a_parquet_file_opens_with_its_own_levels() {
    let fixtures = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../rtemis-r8-io/tests/fixtures"
    );
    let factor = |name: &str, levels: &[&str], is_ordered: bool| json!({"name": name, "levels": levels, "is_ordered": is_ordered});
    for (writer, last) in [("arrow", "z"), ("pandas", "z"), ("polars", "c")] {
        // Polars writes its file with zstd.
        if writer == "polars" && !cfg!(feature = "zstd") {
            continue;
        }
        let file = format!("{fixtures}/factors_{writer}.parquet");
        let mut host = Host::default();
        let mut open = |levels: Json| {
            let made = read(&host.open(&json!({"file": file, "levels": levels}).to_string()));
            let number = made["table"].as_u64().expect("a table") as usize;
            host.bind("t", number);
            read(&host.levels("t"))["columns"].clone()
        };
        let stage = factor("stage", &["low", "mid", "high", "none"], true);
        let of = |arm: Json| match writer {
            "polars" => json!([arm, stage]),
            _ => json!([stage, arm]),
        };
        let own = factor("arm", &["b", "a", last], false);
        assert_eq!(open(json!({})), of(own), "{writer}");
        let given = json!({"arm": {"levels": ["c", "a", "b"], "is_ordered": false}});
        let given_arm = factor("arm", &["c", "a", "b"], false);
        assert_eq!(open(given), of(given_arm), "{writer}");
    }
}

/// The columns of a file that r8 does not read are listed with the reason, and `open()` with
/// the others gives a table; with one of those it refuses, and lists it.
#[test]
fn a_file_opens_without_the_columns_that_do_not_read() {
    let fixtures = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../rtemis-r8-io/tests/fixtures"
    );
    let file = format!("{fixtures}/arrow_unread.parquet");
    let mut host = Host::default();
    let expected = json!([
        {"name": "s", "reason": "lists or records"},
        {"name": "l", "reason": "lists or records"},
        {"name": "ts", "reason": "date-times in the old INT96 form"},
    ]);
    let listed = read(&host.unread_columns(&file));
    assert_eq!(
        (&listed["kind"], &listed["columns"]),
        (&json!("unread_columns"), &expected)
    );
    let mut open =
        |columns: Json| read(&host.open(&json!({"file": file, "columns": columns}).to_string()));
    let made = open(json!(["x", "id"]));
    assert_eq!(
        (&made["n_rows"], &made["n_columns"]),
        (&json!(2), &json!(2))
    );
    let refused = [
        open(Json::Null),
        open(json!(["x", "ts"])),
        open(json!(["idd"])),
    ];
    let refused = refused.map(|d| text(&d));
    assert!(refused[0].contains("columns = [id, x]"), "{}", refused[0]);
    assert!(
        refused[1].contains("`columns` names 1 column"),
        "{}",
        refused[1]
    );
    assert!(refused[2].contains("idd"), "{}", refused[2]);
    let absent = text(&read(&host.unread_columns("no.parquet")));
    assert!(absent.contains("There is no file `no.parquet`"), "{absent}");
}

/// `open()` with a condition keeps its rows and says what it did not check, and refuses a
/// condition that is no expression or that does not fit the file.
#[test]
fn a_file_opens_with_the_rows_of_a_condition() {
    let file = std::env::temp_dir().join(format!("r8-web-rows-{}.csv", std::process::id()));
    std::fs::write(&file, "id,age\na,41\nb,70\nc,\n").expect("a file");
    let mut host = Host::default();
    let mut open = |filter: Json| {
        let asked = json!({"file": file, "columns": ["id"], "filter": filter});
        read(&host.open(&asked.to_string()))
    };
    let above = |column: &str| json!({">": [{"val": [column]}, 60]});
    let refused = open(above("age"));
    assert_eq!(refused["code"], "condition_missing", "{refused}");
    let made = open(json!({"??": [above("age"), false]}));
    assert_eq!(
        (&made["n_rows"], &made["n_columns"]),
        (&json!(1), &json!(1))
    );
    let said = made["messages"].to_string();
    assert!(said.contains("`filter` kept 1 of 3 rows"), "{said}");
    let unknown = text(&open(above("agee")));
    assert!(unknown.contains("agee"), "{unknown}");
    assert!(!text(&open(json!({"no such": []}))).is_empty());
    assert_eq!(open(Json::Null)["n_rows"], 3);
    std::fs::remove_file(&file).expect("the file");
}

/// `levels()` gives no level of a sensitive factor.
#[test]
fn the_levels_of_a_sensitive_column_are_left_out() {
    let factor = |level: &str| {
        let levels = vec![level.into()].into();
        OwnedColumn::Factor(FactorColumn::new(vec![1].into(), levels, false).expect("a factor"))
    };
    let columns = vec![factor("shown"), factor("zq7")];
    let mut meta = TableMetadata::builder(2);
    for (c, sensitive) in columns.iter().zip([false, true]) {
        let mut facts = ColumnFacts::default();
        facts.sensitive = sensitive;
        meta.push(c.stored_type(), facts);
    }
    let names = Arc::new(["a", "b"].into_iter().collect());
    let table = Table::new(1, names, columns, Arc::new(meta.finish())).expect("a table");
    let labs = Labs::new("sensitive-levels", 0);
    let path = labs.0.join("t.r8d");
    table.write_file(&path, false).expect("a file");
    let mut host = Host::default();
    run(
        &mut host,
        &format!("t = read({:?})", path.display().to_string()),
    );
    let given = host.levels("t");
    assert!(given.contains("shown") && !given.contains("zq7"), "{given}");
}

mod typed;

/// The script of a page asks for the functions that the module exports, by `FunctionName`.
#[test]
fn the_script_of_a_page_names_the_functions_of_the_module() {
    let protocol = include_str!("../../../../web/src/protocol.ts");
    let (_, union) = protocol
        .split_once("type FunctionName =")
        .expect("the type");
    let (union, _) = union.split_once(';').expect("its end");
    let asked: BTreeSet<&str> = union.split('"').skip(1).step_by(2).collect();
    let defined = include_str!("main.rs").split("extern \"C\" fn r8_").skip(1);
    let defined: BTreeSet<&str> = defined.filter_map(|f| f.split('(').next()).collect();
    assert_eq!(asked, defined);
}

/// A page keeps a removal as any statement, and drops it with those that bound the names.
#[test]
fn a_removal_ends_as_a_statement_that_read_the_names() {
    let mut host = Host::default();
    run(&mut host, "low = 1\nhigh = 2");
    let sent = run(&mut host, "remove(high)");
    assert_eq!(kinds(&sent), [("message", 0), ("ended", 0)]);
    let ended = &sent[1];
    assert_eq!(
        (&ended["state"], &ended["names"]),
        (&json!("value"), &json!([]))
    );
    assert_eq!(
        (&ended["log_index"], &ended["reads"]),
        (&json!(2), &json!([1]))
    );
    assert!(ended["at"].is_object() || ended["at"].is_array(), "{ended}");
}

/// An editor on the page gets what `r8 lsp` answers: the faults of its text, and a request's
/// answer, with the columns of a file of the page.
#[test]
fn an_editor_on_the_page_has_the_language_server() {
    let labs = Labs::new("editor", 5);
    let folder = format!("file://{}", labs.0.display());
    let uri = format!("{folder}/a.r8");
    let mut host = Host::default();
    let mut tell = |method: &str, id: Option<u32>, params: Json| {
        let mut message = json!({"jsonrpc": "2.0", "method": method, "params": params});
        if let Some(id) = id {
            message["id"] = json!(id);
        }
        let mut sent = Vec::new();
        host.editor(&message.to_string(), &mut |d| sent.push(read(&d)));
        sent
    };
    let started = tell(
        "initialize",
        Some(1),
        json!({
            "capabilities": {},
            "workspaceFolders": [{"uri": folder, "name": "files"}],
            "initializationOptions": {"readColumns": true},
        }),
    );
    assert_eq!(started[0]["result"]["serverInfo"]["name"], "r8");
    let text = "labs = read_table(\"labs.csv\")\nlabs |> filter(crpp > 1)\n";
    let document = json!({"uri": uri, "languageId": "r8", "version": 1, "text": text});
    let mut told = tell(
        "textDocument/didOpen",
        None,
        json!({"textDocument": document}),
    );
    for _ in 0..200 {
        let errors = |d: &Json| d["params"]["diagnostics"].as_array().map_or(0, Vec::len);
        if told.iter().any(|d| errors(d) > 0) {
            break;
        }
        // A thread reads the file here, whose columns come with a later message.
        std::thread::sleep(std::time::Duration::from_millis(20));
        told = tell("r8/none", Some(2), json!({}));
    }
    let told = told.iter().map(Json::to_string).collect::<String>();
    assert!(told.contains("The table has no column `crpp`."), "{told}");
    let help = tell("r8/help", Some(3), json!({"function": "filter"}));
    assert_eq!(help[0]["result"]["name"], "filter");
    // A topic that is no function has a page of its own, as `?syntax` at the prompt.
    for (topic, holds) in [("syntax", "A script"), ("differences", "na.rm")] {
        let help = tell("r8/help", Some(3), json!({"function": topic}));
        let result = &help[0]["result"];
        assert_eq!(result["name"], topic);
        let html = result["html"].as_str().expect("a page");
        assert!(
            html.contains(holds) && !html.contains("Index</h1>"),
            "{html}"
        );
    }
    let none = tell("r8/help", Some(3), json!({"function": "syntaxes"}));
    assert_eq!(none[0]["result"], Json::Null);
    let ended = tell("shutdown", Some(4), Json::Null);
    assert_eq!((ended.len(), &ended[0]["result"]), (1, &Json::Null));
}

/// A name that the script beside the session binds is refused with the line to run, and the end
/// of a statement states the size of its table.
#[test]
fn a_name_that_the_script_binds_states_its_line() {
    let labs = Labs::new("names", 5);
    let mut host = Host::default();
    let script = format!("# Read\n{}\nlab = 1\nlabs = 2\n", labs.read());
    let message = |method: &str, params: Json| {
        json!({"jsonrpc": "2.0", "id": 1, "method": method, "params": params}).to_string()
    };
    host.editor(
        &message("initialize", json!({"capabilities": {}})),
        &mut |_| {},
    );
    let document = json!({"uri": "file:///a.r8", "languageId": "r8", "version": 1, "text": script});
    let open = json!({"jsonrpc": "2.0", "method": "textDocument/didOpen", "params": {"textDocument": document}});
    host.editor(&open.to_string(), &mut |_| {});
    run(&mut host, "lab = 1");
    let refused = text(&run(&mut host, "labs |> nrow()")[0]);
    let hint = "run line 2 of the script, which gives the name its value";
    assert!(refused.contains(hint), "{refused}");
    let refused = text(&run(&mut host, "other")[0]);
    assert!(refused.contains("on a line before this one"), "{refused}");
    let sent = run(
        &mut host,
        &format!("{}\nlabs |> filter(arm == 1)\nlab", labs.read()),
    );
    let ended = sent.iter().filter(|d| d["kind"] == "ended");
    let tables: Vec<_> = ended.map(|d| d["type_label"].clone()).collect();
    let label = |of: &str, detail: &str| json!({"type": of, "detail": detail});
    let expected = [
        label("table", "5 × 3"),
        label("table", "2 × 3"),
        label("integer", "1"),
    ];
    assert_eq!(tables, expected);
}

/// The blocks `metadata` and `args` give no value, so a script shows no type beside them, also
/// after a statement that printed a table.
#[test]
fn a_block_has_no_type() {
    let labs = Labs::new("blocks", 5);
    let mut host = Host::default();
    run(&mut host, &format!("{}\nlabs", labs.read()));
    let blocks = "metadata {\n  title: \"Labs\",\n}\n\nargs {\n  low: double = 5.35,\n}\nx = low";
    let sent = run(&mut host, blocks);
    let ended = sent.iter().filter(|d| d["kind"] == "ended");
    let labels: Vec<_> = ended
        .map(|d| (d["at"]["end"]["line"].clone(), d["type_label"].clone()))
        .collect();
    let x = json!({"type": "double", "detail": "5.35"});
    assert_eq!(
        labels,
        [
            (json!(2), Json::Null),
            (json!(6), Json::Null),
            (json!(7), x)
        ]
    );
}

/// A run takes values for the arguments of a script, and the next one takes the defaults.
#[test]
fn a_run_takes_values_for_the_arguments() {
    let mut host = Host::default();
    let script = "args {\n  low: double = 5,\n  site: string,\n}\nlow";
    let mut give = |values: &str| {
        let mut sent = Vec::new();
        let asked = [script, values].concat();
        host.run_with_arguments(&asked, &mut |d| sent.push(read(&d)));
        sent.retain(|d| d["kind"] != "started");
        sent
    };
    let sent = give("\0low\x007.5\0site\0New York");
    assert_eq!(sent[2]["names"], json!(["low", "site"]));
    assert_eq!(text(&sent[3]), "7.5");
    for (values, told) in [
        ("\0low\0high", "`low` must be a number"),
        ("", "`site` must have a value"),
    ] {
        let sent = give(values);
        assert_eq!(kinds(&sent), [("error", 0), ("ended", 0)]);
        assert!(text(&sent[0]).contains(told), "{}", text(&sent[0]));
    }
    let sent = run(&mut host, "args {\n  low: double = 5,\n}\nlow");
    assert_eq!(text(&sent[2]), "5.0");
}

/// A text that is no message of the protocol gets a message in its place.
#[test]
fn an_editor_that_sends_no_message_is_refused() {
    let mut sent = Vec::new();
    Host::default().editor("{", &mut |d| sent.push(read(&d)));
    assert_eq!((sent.len(), &sent[0]["severity"]), (1, &json!("error")));
}

/// A chart gives its document, which the page draws, and the line that the prompt prints.
#[test]
fn a_chart_gives_its_document() {
    let labs = Labs::new("chart", 5);
    let mut host = Host::default();
    let path = labs.0.join("labs.csv");
    let sent = run(
        &mut host,
        &format!(
            "read_table({:?}) |> draw_histogram(crp)",
            path.display().to_string()
        ),
    );
    let chart = sent.iter().find(|d| d["kind"] == "chart").expect("a chart");
    assert!(text(chart).contains("crp"), "{chart}");
    let drawn = read(chart["chart_json"].as_str().expect("a text"));
    assert_eq!(drawn["type"], "histogram");
}

/// The end of a statement that drew a chart gives the statements that draw it in a new
/// session, with the paths as they stand in the text.
#[test]
fn the_end_of_a_chart_gives_its_code() {
    let labs = Labs::new("chart_code", 5);
    let mut host = Host::default();
    let path = labs.0.join("labs.csv").display().to_string();
    let read = format!("labs = read_table({path:?})");
    let draw = "labs |> draw_histogram(crp)";
    let sent = run(&mut host, &format!("{read}\nunused = 1\n{draw}\n"));
    let ended: Vec<_> = sent.iter().filter(|d| d["kind"] == "ended").collect();
    assert_eq!(ended.len(), 3);
    assert_eq!(
        (&ended[0]["code"], &ended[1]["code"]),
        (&Json::Null, &Json::Null)
    );
    assert_eq!(ended[2]["code"], format!("{read}\n{draw}\n"));
}

/// A path of a file keeps the suggestion of `File()` with that path.
#[test]
fn a_directory_that_is_not_there_suggests_the_files_of_the_page() {
    let labs = Labs::new("directory", 5);
    let mut host = Host::default();
    let mut refused = |path: PathBuf| {
        let call = format!("Directory({:?})", path.display().to_string());
        text(&run(&mut host, &call)[0])
    };
    let missing = refused(labs.0.join("runs"));
    assert!(missing.contains("There is no directory"), "{missing}");
    assert!(missing.contains(NO_DIRECTORIES), "{missing}");
    let file = refused(labs.0.join("labs.csv"));
    assert!(!file.contains(NO_DIRECTORIES), "{file}");
    assert!(file.contains("File("), "{file}");
}
