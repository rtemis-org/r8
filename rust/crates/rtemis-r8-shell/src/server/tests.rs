//! The server's messages, from an editor in memory. Each is compared as the text
//! that the editor reads.

use std::thread::JoinHandle;
use std::time::Duration;

use gen_lsp_types::{
    CodeAction, CodeActionContext, CompletionItemKind, InitializeParams, InitializeRequest,
    LanguageKind, Position, Request as Requested, TextDocumentContentChangeWholeDocument,
    TextDocumentItem, VersionedTextDocumentIdentifier,
};

use rtemis_r8_lang::{RATIONALE, SourceSpan};
use serde_json::Value as Json;

use super::*;

/// Runs `run`, whose panic ends the test.
fn unguarded(run: &mut dyn FnMut()) -> Option<String> {
    run();
    None
}

/// An editor of the document `a.r8`.
struct Editor {
    connection: Connection,
    server: JoinHandle<bool>,
}

fn uri() -> Uri {
    Uri("file:///a.r8".into())
}

impl Editor {
    /// An editor whose server has sent nothing.
    fn silent() -> Editor {
        let (connection, other) = Connection::memory();
        let server = std::thread::spawn(|| Server::new(other, unguarded).run());
        Editor { connection, server }
    }

    fn new() -> Editor {
        Editor::with(InitializeParams::default())
    }

    fn with(params: InitializeParams) -> Editor {
        let editor = Editor::silent();
        let told = editor.ask::<InitializeRequest>(params);
        assert!(
            told.contains(r#""serverInfo":{"name":"r8","version":""#),
            "{told}"
        );
        editor
    }

    fn send(&self, message: impl Into<Message>) {
        let sent = self.connection.sender.send(message.into());
        sent.expect("the server");
    }

    fn receive(&self) -> Message {
        let received = self
            .connection
            .receiver
            .recv_timeout(Duration::from_secs(60));
        received.expect("a message of the server")
    }

    /// The answer to `request`, or the code and the words of its refusal.
    fn answer(&self, request: Request) -> String {
        let (id, method) = (request.id.clone(), request.method.clone());
        self.send(request);
        let Message::Response(r) = self.receive() else {
            panic!("no answer to `{method}`");
        };
        assert_eq!(r.id, id);
        match r.response_result {
            Ok(answer) => answer.to_string(),
            Err(e) => format!("{}: {}", e.code, e.message),
        }
    }

    fn ask<R: Requested>(&self, params: R::Params) -> String {
        let method = R::METHOD.as_str().to_string();
        self.answer(Request::new(RequestId::from(1), method, params))
    }

    /// The answer to the request `method` without parameters.
    fn ask_by_name(&self, method: &str) -> String {
        self.answer(Request::new(RequestId::from(2), method.into(), ()))
    }

    fn tell<N: gen_lsp_types::Notification>(&self, params: N::Params) {
        self.send(Notification::new(N::METHOD.as_str().to_string(), params));
    }

    /// The errors that the server sends.
    fn errors(&self) -> String {
        let Message::Notification(n) = self.receive() else {
            panic!("no notification");
        };
        assert_eq!(n.method, "textDocument/publishDiagnostics");
        n.params.to_string()
    }

    fn open(&self, text: &str) -> String {
        self.tell::<DidOpenTextDocumentNotification>(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: uri(),
                language_id: LanguageKind::from("r8"),
                version: 1,
                text: text.into(),
            },
        });
        self.errors()
    }

    fn change(&self, version: i32, text: &str) -> String {
        let whole = TextDocumentContentChangeWholeDocument { text: text.into() };
        self.tell::<DidChangeTextDocumentNotification>(DidChangeTextDocumentParams {
            text_document: VersionedTextDocumentIdentifier {
                version,
                text_document_identifier: TextDocumentIdentifier { uri: uri() },
            },
            content_changes: vec![Change::TextDocumentContentChangeWholeDocument(whole)],
        });
        self.errors()
    }

    /// Ends the server, which gives whether it ended as the protocol states.
    fn end(self) -> bool {
        assert_eq!(self.ask_by_name("shutdown"), "null");
        self.send(Notification::new("exit".into(), ()));
        self.server.join().expect("the server")
    }
}

const NO_ERRORS: &str = r#"{"uri":"file:///a.r8","version":2,"diagnostics":[]}"#;

#[test]
fn each_statement_has_its_error_until_it_is_corrected() {
    let editor = Editor::new();
    let told = editor.open("é = 1\nb = \"日\" & c\nd = 2\nlabs |> type_of\n");
    for part in [
        r#""uri":"file:///a.r8","version":1"#,
        r#""range":{"start":{"line":0,"character":0},"end":{"line":0,"character":1}},"severity":1"#,
        r#"{"start":{"line":1,"character":8},"end":{"line":1,"character":9}}"#,
        r#""code":"rule_syntax","source":"r8","message":"`&` must be written `&&`.\n  Suggestion: b = \"日\" && c""#,
        r#"{"start":{"line":3,"character":8},"end":{"line":3,"character":15}}"#,
        r#"Suggestion: write it as in `labs |> type_of()`""#,
    ] {
        assert!(told.contains(part), "{part}\n{told}");
    }
    assert_eq!(told.matches(r#""severity""#).count(), 3, "{told}");
    assert_eq!(editor.change(2, "b = 1\n"), NO_ERRORS);
    // A document that is closed has no errors to show.
    editor.change(3, "b = $\n");
    editor.tell::<DidCloseTextDocumentNotification>(DidCloseTextDocumentParams {
        text_document: TextDocumentIdentifier { uri: uri() },
    });
    assert_eq!(
        editor.errors(),
        r#"{"uri":"file:///a.r8","diagnostics":[]}"#
    );
    assert!(editor.end());
}

#[test]
fn a_message_that_the_server_does_not_know_ends_nothing() {
    let editor = Editor::silent();
    let refused = editor.ask_by_name("textDocument/hover");
    assert_eq!(refused, "-32002: The first request must be `initialize`.");
    editor.ask::<InitializeRequest>(InitializeParams::default());
    let refused = editor.ask_by_name("r8/none");
    assert_eq!(refused, "-32601: r8 answers no request `r8/none`.");
    editor.send(Notification::new("r8/none".into(), ()));
    // A message of another form than the protocol's.
    editor.send(Notification::new("textDocument/didOpen".into(), 1));
    editor.open("a = 1");
    assert_eq!(editor.change(2, ""), NO_ERRORS);
    assert!(editor.end());
}

/// `answer` of an editor of `text`, without what each test leaves out.
fn asked<R: Requested>(text: &str, params: R::Params) -> String {
    let editor = Editor::new();
    editor.open(text);
    editor.ask::<R>(params)
}

fn document() -> TextDocumentIdentifier {
    TextDocumentIdentifier { uri: uri() }
}

#[test]
fn every_token_has_its_color_also_beside_an_error() {
    let of = |text: &str| {
        let params = SemanticTokensParams::new(document(), Default::default(), Default::default());
        asked::<SemanticTokensRequest>(text, params)
    };
    // The line and the unit after those of the token before, the length, the kind, and
    // whether the token is a constant.
    let text = "# é\n# b\r\n\na = f(\"😀\", @cutoff) # c\nb = \"open\nc = rule(crp > 1 || true)";
    let want = [
        "0,0,3,0,0",  // # é
        "1,0,3,0,0",  // # b
        "2,4,1,1,0",  // f
        "0,2,4,4,0",  // "😀"
        "0,6,7,5,0",  // @cutoff
        "0,9,3,0,0",  // # c
        "1,4,5,4,0",  // "open
        "1,4,4,1,0",  // rule
        "0,11,1,3,0", // 1
        "0,5,4,5,1",  // true
    ];
    assert_eq!(of(text), format!("{{\"data\":[{}]}}", want.join(",")));
    let block = of("metadata {title: 1}\nmetadata = 1");
    assert_eq!(block, r#"{"data":[0,0,8,2,0,0,17,1,3,0,1,11,1,3,0]}"#);
    let called = of("labs |> head(5)");
    assert_eq!(called, r#"{"data":[0,8,4,1,0,0,5,1,3,0]}"#);
    // The name of an item, where it is given and where it is read.
    let named = of("any(x, |v| v)");
    assert_eq!(named, r#"{"data":[0,0,3,1,0,0,8,1,6,0,0,3,1,6,0]}"#);
}

/// The request for the fixes of `text` at `mark`, for `only` these kinds.
fn at_mark(text: &str, mark: &str, only: Option<Vec<CodeActionKind>>) -> CodeActionParams {
    let start = text.find(mark).expect("the mark") as u32;
    let at = rtemis_r8_lang::SourceSpan { start, end: start };
    let context = CodeActionContext {
        only,
        ..CodeActionContext::default()
    };
    CodeActionParams {
        text_document: document(),
        range: Document::new(text.into(), 1, Session::following()).range(at),
        context,
        work_done_progress_params: Default::default(),
        partial_result_params: Default::default(),
    }
}

fn fixes_of(text: &str, mark: &str, only: Option<Vec<CodeActionKind>>) -> Vec<CodeAction> {
    let d = Document::new(text.into(), 1, Session::following());
    fixes::fixes(&d, d.failures(), &at_mark(text, mark, only))
}

/// `text` as the fix at `mark` leaves it, below the title of the fix.
fn fixed(text: &str, mark: &str) -> Option<String> {
    let fix = fixes_of(text, mark, None).pop()?;
    let (uris, edits): (Vec<_>, Vec<_>) = fix.edit?.changes?.into_iter().unzip();
    assert_eq!(uris, [uri()]);
    let [edit] = &edits[0][..] else {
        panic!("{edits:?}");
    };
    let d = Document::new(text.into(), 1, Session::following());
    let mut text = text.to_string();
    let at = d.offset(edit.range.start) as usize..d.offset(edit.range.end) as usize;
    text.replace_range(at, &edit.new_text);
    Some(format!("{}\n{text}", fix.title))
}

#[test]
fn a_fix_writes_the_corrected_line_in_its_place() {
    for (text, mark, title, after) in [
        (
            "é = 1\nb = \"日😀\" & c\nd = 2\n",
            "&",
            "b = \"日😀\" && c",
            "é = 1\nb = \"日😀\" && c\nd = 2\n",
        ),
        (
            "labs |> type_of\n",
            "type_of",
            "labs |> type_of()",
            "labs |> type_of()\n",
        ),
        ("a <- 1", "<-", "a = 1", "a = 1"),
        ("labs %>% nrow()", "%>%", "labs |> nrow()", "labs |> nrow()"),
        // The operator that begins a line ends the one before.
        (
            "labs\n  |> nrow()\n",
            "|>",
            "labs |> nrow()",
            "labs |>\n  nrow()\n",
        ),
        (
            "x = [1.0]\nx |> mean",
            "mean",
            "x |> mean()",
            "x = [1.0]\nx |> mean()",
        ),
        ("my.table = 5", "my.table", "my_table = 5", "my_table = 5"),
        (
            "workflow w(a: File) -> File {\n  read_table(a) |> write_table(output_file(\"o.csv\"))\n}\n",
            "read_table",
            "result_read_table = read_table(a) write_table(result_read_table, output_file(\"o.csv\"))",
            "workflow w(a: File) -> File {\n  result_read_table = read_table(a)\n  write_table(result_read_table, output_file(\"o.csv\"))\n}\n",
        ),
        (
            "labs = $\nlabs.drop(id)",
            "drop",
            "labs |> drop(id)",
            "labs = $\nlabs |> drop(id)",
        ),
        (
            "filter(labs, col(\"crp\") > 10)",
            "col",
            "filter(labs, crp > 10)",
            "filter(labs, crp > 10)",
        ),
    ] {
        let told = fixed(text, mark);
        // A name that takes the place of another stands in the title alone.
        let title = match mark {
            "my.table" => "Use `my_table`".to_string(),
            "col" => "Use `crp`".to_string(),
            _ => format!("Write `{title}`"),
        };
        assert_eq!(told, Some(format!("{title}\n{after}")), "{text}");
    }
}

#[test]
fn a_fix_is_offered_for_an_error_that_it_corrects_alone() {
    for (text, mark) in [
        // Another statement than the refused one.
        ("a = 1\nb <- 2", "a"),
        // A suggestion in words.
        ("a = labs[1]", "["),
        ("labs |> filter", "filter"),
        // A function that r8 lacks.
        ("labs |> head", "head"),
        // A column of `missing` alone has no type.
        ("set(labs, {crp: null})", "null"),
        ("a = 1", "a"),
    ] {
        assert_eq!(fixed(text, mark), None, "{text}");
    }
    let of = |only| fixes_of("a <- 1", "<-", Some(vec![only])).len();
    let kinds = [CodeActionKind::QuickFix, CodeActionKind::SourceFixAll];
    assert_eq!(kinds.map(of), [1, 0]);
    let told = asked::<CodeActionRequest>("a <- 1", at_mark("a <- 1", "<-", None));
    for part in [
        r#""title":"Write `a = 1`","kind":"quickfix","diagnostics":[{"range""#,
        r#""isPreferred":true,"edit":{"changes":{"file:///a.r8":[{"range""#,
        r#""newText":"=""#,
    ] {
        assert!(told.contains(part), "{part}\n{told}");
    }
}

/// The names and the kinds of the outline of `text`, a name inside its section.
fn outline_of(text: &str) -> Vec<(String, Vec<String>)> {
    let found = outline::outline(&Document::new(text.into(), 1, Session::following()));
    let of = |s: &gen_lsp_types::DocumentSymbol| {
        let children = s.children.iter().flatten().map(|c| c.name.clone());
        (s.name.clone(), children.collect())
    };
    found.iter().map(of).collect()
}

#[test]
fn the_outline_holds_the_sections_and_the_names_in_them() {
    let names = |n: &[&str]| n.iter().map(ToString::to_string).collect::<Vec<_>>();
    let text = "a = 1\n# Read ----\nb = 2\nb\nc = $\n# %%\n# %% high\nd = [\n1]\n";
    let want = [
        ("Cell 1", names(&["a"])),
        ("Read", names(&["b"])),
        ("Cell 3", names(&[])),
        ("high", names(&["d"])),
    ];
    assert_eq!(outline_of(text), want.map(|(n, c)| (n.to_string(), c)));
    let alone = outline_of("a = 1\nb = 2");
    assert_eq!(alone, ["a", "b"].map(|n| (n.to_string(), Vec::new())));
    let workflow = outline_of("a = 1\nworkflow sorted(x: File) -> File { f(x) }");
    assert_eq!(
        workflow,
        ["a", "sorted"].map(|n| (n.to_string(), Vec::new()))
    );
    // The block of a script is no cell of it.
    let block = "metadata {title: \"Labs\"}\n";
    let first = outline_of(&[block, "# %%\na = 1"].concat());
    let want = [("metadata", names(&[])), ("Cell 1", names(&["a"]))];
    assert_eq!(first, want.map(|(n, c)| (n.to_string(), c)));
    let beside = outline_of(&[block, "b = 1\n# %%\na = 1"].concat());
    let want = [
        ("Cell 1", names(&["metadata", "b"])),
        ("Cell 2", names(&["a"])),
    ];
    assert_eq!(beside, want.map(|(n, c)| (n.to_string(), c)));
    let blocks = outline_of(&[block, "args {a: double, b: integer = 1}\n# %%\nc = 1"].concat());
    let want = [
        ("metadata", names(&[])),
        ("args", names(&["a", "b"])),
        ("Cell 1", names(&["c"])),
    ];
    assert_eq!(blocks, want.map(|(n, c)| (n.to_string(), c)));
    let alone = outline::outline(&Document::new(block.into(), 1, Session::following()));
    assert_eq!(alone[0].detail.as_deref(), Some("Labs"));
    let told = asked::<DocumentSymbolRequest>(
        "\nab = 1",
        DocumentSymbolParams::new(document(), Default::default(), Default::default()),
    );
    let want = r#"[{"name":"ab","kind":13,"range":{"start":{"line":1,"character":0},"end":{"line":1,"character":6}},"selectionRange":{"start":{"line":1,"character":0},"end":{"line":1,"character":2}}}]"#;
    assert_eq!(told, want);
}

#[test]
fn a_place_gives_its_statement_its_cell_and_the_text() {
    let text = "a = 1 # one\n\n# %% two\nb = [\n  2]\n  c\n\n";
    let d = Document::new(text.into(), 1, Session::following());
    let around = |line, character| {
        let mut found = Vec::new();
        let mut next = Some(Box::new(outline::around(&d, Position { line, character })));
        while let Some(s) = next {
            let (start, end) = (d.offset(s.range.start), d.offset(s.range.end));
            found.push(&text[start as usize..end as usize]);
            next = s.parent;
        }
        found
    };
    let (one, two) = text.split_at(13);
    assert_eq!(around(0, 2), ["a = 1", one, text]);
    // A statement runs with the lines of `///` above it, from each of its lines.
    let above = Document::new("b = 0\n/// x\na = 1\n".into(), 1, Session::following());
    for line in [1, 2] {
        let found = outline::around(&above, Position { line, character: 2 });
        let at = [found.range.start, found.range.end].map(|p| above.offset(p));
        let [start, end] = at;
        assert_eq!(above.part(SourceSpan { start, end }), "/// x\na = 1");
    }
    assert_eq!(around(0, 7), ["a = 1 #", one, text]);
    assert_eq!(around(4, 0), ["b = [\n  2]", two, text]);
    // A comment and an empty line before a statement go to it, also from another cell.
    assert_eq!(around(2, 0), ["# %% two\nb = [\n  2]", two, text]);
    assert_eq!(around(1, 0), ["\n# %% two\nb = [\n  2]", text]);
    assert_eq!(around(5, 0), ["  c", two, text]);
    assert_eq!(around(6, 0), ["", two, text]);
    let told = asked::<SelectionRangeRequest>(
        "a",
        SelectionRangeParams::new(
            document(),
            vec![Position::default()],
            Default::default(),
            Default::default(),
        ),
    );
    assert!(told.starts_with(r#"[{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":1}},"parent":"#), "{told}");
}

/// The document of `text` without its `‸`, and the place of that mark.
fn marked(text: &str) -> (Document, Position) {
    let at = text.find('‸').expect("a mark");
    let d = Document::new(text.replace('‸', ""), 1, Session::following());
    let at = d.position(at);
    (d, at)
}

/// The first completions at the mark of `text`, each as the statement that it gives.
fn completed(text: &str) -> Vec<String> {
    let (d, at) = marked(text);
    let list = writing::completions(&d, at, true);
    let given = list.items.into_iter().take(4).map(|item| {
        let Some(gen_lsp_types::CompletionItemTextEdit::TextEdit(edit)) = item.text_edit else {
            panic!("{}", item.label);
        };
        let mut text = d.text().to_string();
        let at = d.offset(edit.range.start) as usize..d.offset(edit.range.end) as usize;
        text.replace_range(at, &edit.new_text);
        text.lines().last().unwrap_or_default().to_string()
    });
    given.collect()
}

#[test]
fn a_completion_takes_the_names_that_the_file_binds_before() {
    let read = "labs = read_table(\"labs.csv\")\nlow = $\n";
    for (line, expected) in [
        ("la‸", &["labs", "last($0)"][..]),
        (
            "x = l‸",
            &["x = labs", "x = low", "x = last($0)", "x = length($0)"],
        ),
        ("filter(l‸)", &["filter(labs)", "filter(low)"]),
        ("labs |> fil‸", &["labs |> filter($0)"]),
        ("labs |> fil‸(crp > 1)", &["labs |> filter(crp > 1)"]),
        (
            "labs |>\n  dr‸",
            &[
                "  draw_bar($0)",
                "  draw_boxplot($0)",
                "  draw_density($0)",
                "  draw_heatmap($0)",
            ],
        ),
        (
            "labs |> join(low, how = \"in‸\")",
            &["labs |> join(low, how = \"inner\")"],
        ),
        (
            "labs |> filter(crp > @lo‸)",
            &["labs |> filter(crp > @low)"],
        ),
        // The name of this statement, and one of a line after it.
        ("lat = lat‸", &[]),
        ("lat‸\nlater = 1", &[]),
        ("# la‸", &[]),
        // No directory is read.
        ("read_table(\"‸\")", &[]),
        (":run ‸", &[]),
    ] {
        assert_eq!(completed(&[read, line].concat()), expected, "{line}");
    }
    let block = "metadata {\n  title: \"Labs\",\n  da‸\n  date_started: \"2026-12-12\",\n}\n";
    let (d, at) = marked(block);
    let list = writing::completions(&d, at, true);
    let items: Vec<_> = list.items.iter().map(|i| (&*i.label, i.kind)).collect();
    let field = Some(CompletionItemKind::Property);
    assert_eq!(
        items,
        [("date_updated: ", field), ("data_sources: ", field)]
    );
    let detail = list.items[0].detail.as_deref();
    let about = "The date of the last change, such as \"2026-12-26\".";
    assert_eq!(detail, Some(about));
    assert_eq!(completed("é = 1\n日😀 # \"\nlow = 1\nlo‸")[..1], ["low"]);
}

#[test]
fn the_help_stands_beside_a_function_and_in_its_call() {
    let shown = |text: &str, takes_html: bool| {
        let (d, at) = marked(text);
        let hover = writing::hover(&d, at, takes_html)?;
        let gen_lsp_types::Contents::MarkupContent(help) = hover.contents else {
            panic!("{text}");
        };
        let range = hover.range.expect("a range");
        Some((help.value, range.start.character, range.end.character))
    };
    let hover = |text: &str| shown(text, false);
    let (help, start, end) = hover("a = 1\nlabs |> fil‸ter(crp > 1)").expect("a help");
    for part in [
        "**filter** keeps the rows where a condition is true\n\n**Usage**\n\n```r8\nfilter(x, rule, ",
        "\n**Examples**\n\n```r8\nfilter(labs, crp > 10)\n",
        "\n**Required arguments**: by position or by name\n\n- **x** table or array, required  \n  The table or the array to work on. `|>` can give it.\n",
        "\n**Keyword arguments**\n\n- **n\\_threads** `integer(min = 1)`, optional  \n  The most",
    ] {
        assert!(help.contains(part), "{help}");
    }
    assert_eq!((start, end), (8, 14));
    let (help, start, end) = hover("labs |> sort(crp, descen‸ding = \"crp\")").expect("a help");
    assert_eq!(
        help,
        "- **descending** column or list of columns, optional  \n  The columns of `by` to order \
         from high to low. Without it, every column is ordered from low to high.\n"
    );
    assert_eq!((start, end), (18, 28));
    let (help, ..) = shown("read_‸table(\"labs.csv\")", true).expect("a help");
    assert!(
        help.contains("[All 17 arguments](command:r8.openHelp?"),
        "{help}"
    );
    assert!(help.contains("<td align=\"right\">"), "{help}");
    // The usage at the pointer states the arguments that the list under it shows.
    let usage = help.lines().find(|l| l.contains("Usage")).expect("a usage");
    assert!(usage.contains("delimiter") && usage.ends_with("table</span></code></p>"));
    assert!(!usage.contains("time_zone"), "{usage}");
    for (text, function) in [
        ("labs |> fil‸ter(crp > 1)", Some("filter")),
        ("labs |> filter(crp ‸> 1)", Some("filter")),
        ("filter‸", Some("filter")),
        ("labs |> filter(me‸an(crp) > 1)", Some("mean")),
        ("labs |> filter(mean(cr‸p) > 1)", Some("mean")),
        ("la‸bs", None),
    ] {
        let (d, at) = marked(text);
        let help = writing::function_at(&d, at);
        assert_eq!(help.map(|h| h.function), function, "{text}");
    }
    for text in [
        "la‸bs = 1",
        "labs |> filter(c‸rp == 1)",
        "la‸bs |> filter(a)",
        "# fil‸ter()",
        "‸",
    ] {
        assert_eq!(hover(text), None, "{text}");
    }
    let (help, start, end) = hover("labs |> filter(me‸an(a) > 1)").expect("a help");
    let usage = "**mean** gives the mean of the numbers\n\n**Usage**\n\n```r8\nmean(x, skip_missing = false)";
    assert!(help.starts_with(usage), "{help}");
    assert_eq!((start, end), (15, 19));
    // The block `metadata` and its fields, also in one that r8 refuses.
    let (help, start, end) = hover("meta‸data {}").expect("a help");
    assert!(
        help.contains("\n- `title`: The title of the script, a string.\n"),
        "{help}"
    );
    assert_eq!((start, end), (0, 8));
    for text in [
        "metadata {\n  title: 1,\n  go‸al: \"a\",\n}",
        "metadata {go‸al: 1}",
    ] {
        let (help, ..) = hover(text).expect("a help");
        let about =
            "`goal`: The goal of the script, a string. A block states a question or a goal.\n";
        assert_eq!(help, about);
    }
    for text in [
        "metadata {custom: {go‸al: 1}}",
        "metadata {ago‸al: 1}",
        "meta‸data = 1",
    ] {
        assert_eq!(hover(text), None, "{text}");
    }
    // An argument of the script: its description and then its rationale.
    let block = "args {\n  /// The protocol states it.\n  #[description(\"The *lowest* CRP.\")]\n  \
                 #[unit(\"mg/L\")]\n  low: double = 5,\n  site: string,\n}\n";
    let low = "`low` double (mg/L)\n\n**Description**\n\nThe \\*lowest\\* CRP.\n\n**Rationale**\n\n\
               The protocol states it.\n";
    for (text, shown) in [
        (block.replace("low:", "lo‸w:"), Some(low)),
        (format!("{block}a = lo‸w + 1"), Some(low)),
        (format!("{block}labs |> filter(crp > @lo‸w)"), Some(low)),
        (format!("{block}a = si‸te"), Some("`site` string\n")),
        (format!("{block}labs |> filter(lo‸w > 1)"), None),
    ] {
        let found = hover(&text).map(|(help, ..)| help);
        assert_eq!(found.as_deref(), shown, "{text}");
    }
    let (help, ..) = hover("ar‸gs { a: double }").expect("a help");
    assert!(help.contains("declares the arguments"), "{help}");
    // The lines of `///` at each use of the name, of the statement before that gave it a value.
    let script = "/// Adults *only*.\n///\n/// Section 4,\n/// of the `protocol`.\nadults = 1\n";
    let first = "`adults` integer\n\nAdults \\*only\\*.\n\nSection 4, of the `protocol`.\n";
    for (text, shown) in [
        (
            format!("{script}\nb = 2").replacen("\nadults", "\nadu‸lts", 1),
            Some(first),
        ),
        (format!("{script}b = adu‸lts + 1"), Some(first)),
        (
            format!("{script}labs |> filter(crp > @adul‸ts)"),
            Some(first),
        ),
        (format!("{script}adults = 3\nb = adu‸lts"), None),
        (format!("{script}adu‸lts = 3"), None),
        (format!("{script}b = adults\nc = ‸b"), None),
        (format!("{script}labs |> filter(adu‸lts > 1)"), None),
        (format!("{script}f(adu‸lts = 1)"), None),
    ] {
        let help = hover(&text).map(|(help, ..)| help);
        assert_eq!(help.as_deref(), shown, "{text}");
    }
    // A backtick without its pair begins no code, and both texts have their headings.
    let both = super::help::value("a", "rule", &["# [x](y) `".into()], Some("Of *age*."));
    let want = "`a` rule\n\n**Rationale**\n\n\\# \\[x\\](y) \u{2019}\n\n**Description**\n\nOf \\*age\\*.\n";
    assert_eq!(both, want);
    let (d, at) = marked("labs |> sort(crp, descending = ‸");
    let help = writing::call_help(&d, at).expect("a call");
    let of = &help.signatures[0];
    assert!(of.label.starts_with("sort(by, descending"), "{}", of.label);
    let active = &of.parameters.as_ref().expect("the arguments")[1];
    assert_eq!(active.label, (9, 19).into());
    assert_eq!(help.active_parameter, Some(1.into()));
}

/// The errors of names stand beside those of the syntax.
#[test]
fn a_name_that_the_file_does_not_bind_is_an_error() {
    let text = "labs = read_table(\"no file.csv\")\ncutoff = 10\nlabs |> filter(crp > @cutof)\n";
    let editor = Editor::new();
    let told = editor.open(text);
    assert_eq!(told.matches(r#""severity""#).count(), 1, "{told}");
    let place = r#""range":{"start":{"line":2,"character":21},"end":{"line":2,"character":27}}"#;
    assert!(told.contains(place), "{told}");
    let title = "Write `labs |> filter(crp > @cutoff)`\n";
    let text = text.replace("@cutof)", "@cutoff)");
    let before = text.replace("@cutoff)", "@cutof)");
    assert_eq!(fixed(&before, "@cutof"), Some([title, &text].concat()));
}

/// Each request has its answer in the protocol's form.
#[test]
fn a_statement_that_is_written_has_its_answers() {
    let position = |character| gen_lsp_types::TextDocumentPositionParams {
        text_document: document(),
        position: Position { line: 0, character },
    };
    let text = "a |> filter(";
    let told = asked::<CompletionRequest>(
        "fil",
        CompletionParams {
            context: None,
            work_done_progress_params: Default::default(),
            partial_result_params: Default::default(),
            text_document_position_params: position(3),
        },
    );
    // An editor without snippets takes the text of the prompt.
    for part in [
        r#""isIncomplete":true"#,
        r#""newText":"filter(""#,
        r#""sortText":"0000""#,
    ] {
        assert!(told.contains(part), "{part}\n{told}");
    }
    let told = asked::<HoverRequest>(
        text,
        HoverParams {
            work_done_progress_params: Default::default(),
            text_document_position_params: position(6),
        },
    );
    assert!(told.contains(r#""kind":"markdown""#), "{told}");
    let told = asked::<SignatureHelpRequest>(
        text,
        SignatureHelpParams {
            context: None,
            work_done_progress_params: Default::default(),
            text_document_position_params: position(12),
        },
    );
    assert!(told.contains(r#""activeParameter":0"#), "{told}");
}

#[test]
fn a_document_that_is_not_open_has_no_answer() {
    let editor = Editor::new();
    let params = DocumentSymbolParams::new(document(), Default::default(), Default::default());
    assert_eq!(editor.ask::<DocumentSymbolRequest>(params), "null");
    let refused = editor.ask_by_name("textDocument/documentSymbol");
    assert!(refused.starts_with("-32602: "), "{refused}");
}

#[test]
fn an_editor_that_goes_without_a_word_ends_the_server() {
    let editor = Editor::new();
    editor.send(Notification::new("exit".into(), ()));
    assert!(!editor.server.join().expect("the server"));
    let Editor { connection, server } = Editor::new();
    drop(connection);
    assert!(!server.join().expect("the server"));
}

/// The text of `text` with the type beside each of its lines between brackets.
fn types_of(text: &str) -> String {
    let d = Document::new(text.into(), 1, Session::following());
    let mut out = text.to_string();
    for h in hints::hints(&d, d.range(d.whole())).iter().rev() {
        let gen_lsp_types::Label::String(label) = &h.label else {
            panic!("one text");
        };
        out.insert_str(d.offset(h.position) as usize, &format!(" [{label}]"));
    }
    out
}

/// A pipeline has a type for each of its lines, and what only a run gives has none.
#[test]
fn the_type_stands_after_the_code_of_a_line() {
    for (text, expected) in [
        ("cutoff = 2 * 5 # é", "cutoff = 2 * 5 [integer] # é"),
        ("a = 1.5\na", "a = 1.5 [double]\na [double]"),
        (
            "sites = [\"a\", \"b\"]",
            "sites = [\"a\", \"b\"] [Array<string>]",
        ),
        (
            "labs = read_table(\"no.csv\")",
            "labs = read_table(\"no.csv\")",
        ),
        ("a = $", "a = $"),
        ("a = b", "a = b"),
    ] {
        assert_eq!(types_of(text), expected);
    }
}

/// The errors of a file's columns come once the file is read, and again once it has
/// changed; without the editor's option no file is read.
#[test]
fn the_columns_of_a_file_arrive_beside_the_answers() {
    let folder = std::env::temp_dir().join(format!("r8 é {}", std::process::id()));
    std::fs::create_dir_all(&folder).expect("a folder");
    std::fs::write(folder.join("labs.csv"), "id,crp\na,1.5\n").expect("a file");
    let params = |reads: bool| {
        let path = folder.to_str().expect("a path");
        let path = path.replace(std::path::MAIN_SEPARATOR, "/");
        let path = path.replace(' ', "%20").replace('é', "%C3%A9");
        let root = if cfg!(windows) { "/" } else { "" };
        let uri = Uri(format!("file://{root}{path}"));
        let folders = vec![gen_lsp_types::WorkspaceFolder::new(uri, "labs".into())];
        let options = [("readColumns".to_string(), reads.into())];
        let options: gen_lsp_types::LspObject = options.into_iter().collect();
        let mut p = InitializeParams {
            initialization_options: Some(options.into()),
            ..InitializeParams::default()
        };
        let hints = gen_lsp_types::InlayHintWorkspaceClientCapabilities::new(Some(true));
        p.capabilities.workspace = Some(gen_lsp_types::WorkspaceClientCapabilities {
            inlay_hint: Some(hints),
            ..Default::default()
        });
        p.workspace_folders_initialize_params.workspace_folders =
            Some(WorkspaceFolders::WorkspaceFolderList(folders));
        p
    };
    let text = "labs = read_table(\"labs.csv\")\nlabs |> filter(crpp > 1)\n";
    let none =
        |version| format!(r#"{{"uri":"file:///a.r8","version":{version},"diagnostics":[]}}"#);
    let editor = Editor::with(params(true));
    assert_eq!(editor.open(text), none(1));
    let told = editor.errors();
    assert!(told.contains("The table has no column `crpp`."), "{told}");
    assert!(told.contains(r#""version":1"#), "{told}");
    // The editor is told to ask for the types again.
    let is_told = |editor: &Editor| match editor.receive() {
        Message::Request(r) => assert_eq!(r.method, "workspace/inlayHint/refresh"),
        other => panic!("{other:?}"),
    };
    is_told(&editor);
    assert_eq!(told.matches(r#""severity""#).count(), 1, "{told}");
    editor.change(2, "labs = read_table(\"labs.csv\")\nlabs |> filter(cr");
    let at = Position {
        line: 1,
        character: 17,
    };
    let start = Position {
        line: 0,
        character: 0,
    };
    let range = gen_lsp_types::Range { start, end: at };
    let types = InlayHintParams::new(document(), range, Default::default());
    let types = editor.ask::<InlayHintRequest>(types);
    assert!(
        types.contains(r#""label":"table, ? rows × 2 columns""#),
        "{types}"
    );
    assert!(
        types.contains(r#""tooltip":"id: string\ncrp: double""#),
        "{types}"
    );
    let found = editor.ask::<CompletionRequest>(CompletionParams::new(
        None,
        Default::default(),
        Default::default(),
        gen_lsp_types::TextDocumentPositionParams::new(document(), at),
    ));
    assert!(found.contains(r#""label":"crp","#), "{found}");
    assert!(found.contains(r#""detail":"double""#), "{found}");
    assert!(!found.contains("1.5"), "{found}");
    // The file is looked at again at a change some time after its read.
    std::fs::write(folder.join("labs.csv"), "id,crpp\na,1.5\nb,2\n").expect("a file");
    std::thread::sleep(Duration::from_millis(2100));
    let told = editor.change(3, text);
    assert!(told.contains("The table has no column `crpp`."), "{told}");
    assert_eq!(editor.errors(), none(3));
    is_told(&editor);
    // A pipeline of several lines has one type, at its end, and that of `type_of()` is `type`.
    let text = "labs = read_table(\"labs.csv\")\nlabs |> # é\n  sort(id) |> select(id) |>\n  \
                set({m: 1})\ntype_of(labs)\n";
    editor.change(4, text);
    let end = Position {
        line: 5,
        character: 0,
    };
    let range = gen_lsp_types::Range { start, end };
    let types = InlayHintParams::new(document(), range, Default::default());
    let types = editor.ask::<InlayHintRequest>(types);
    let mut found = Vec::new();
    for hint in types.split(r#"{"position":"#).skip(1) {
        let place: String = hint.chars().take_while(|c| *c != '}').collect();
        let label = hint.split(r#""label":""#).nth(1).expect("a label");
        found.push((place, label.split('"').next().expect("its end").to_string()));
    }
    let place = |line, character| format!(r#"{{"line":{line},"character":{character}"#);
    let expected = [
        (place(0, 29), "table, ? rows × 2 columns".to_string()),
        (place(3, 13), "table, ? rows × 2 columns".to_string()),
        (place(4, 13), "type".to_string()),
    ];
    assert_eq!(found, expected);
    let editor = Editor::with(params(false));
    assert_eq!(editor.open(text), none(1));
    std::fs::remove_dir_all(&folder).expect("the folder");
    assert!(editor.end());
}

/// An editor of the notebook `n.ipynb`, whose cells have the URIs `cell:a`, `cell:b`, and on.
struct Notebook(Editor);

impl Notebook {
    fn tell(&self, method: &str, params: serde_json::Value) {
        let method = format!("notebookDocument/{method}");
        self.0.send(Notification::new(method, params));
    }

    fn cell(name: &str) -> serde_json::Value {
        json!({"kind": 2, "document": format!("cell:{name}")})
    }

    fn text(name: &str, text: &str) -> serde_json::Value {
        json!({"uri": format!("cell:{name}"), "languageId": "r8", "version": 1, "text": text})
    }

    /// The cells `cells`, each with its name and text, in an open notebook.
    fn open(cells: &[(&str, &str)]) -> Notebook {
        let notebook = Notebook(Editor::new());
        let of: Vec<_> = cells.iter().map(|(n, _)| Self::cell(n)).collect();
        let texts: Vec<_> = cells.iter().map(|(n, t)| Self::text(n, t)).collect();
        let document = json!({
            "uri": "file:///n.ipynb", "notebookType": "jupyter-notebook", "version": 1, "cells": of,
        });
        notebook.tell(
            "didOpen",
            json!({"notebookDocument": document, "cellTextDocuments": texts}),
        );
        notebook
    }

    fn change(&self, cells: serde_json::Value) {
        self.tell(
            "didChange",
            json!({
                "notebookDocument": {"uri": "file:///n.ipynb", "version": 2},
                "change": {"cells": cells},
            }),
        );
    }

    /// The errors of the next `count` cells: `b: session_value_unknown`, or `b` without one.
    fn errors(&self, count: usize) -> String {
        let of = |_| {
            let told: serde_json::Value = serde_json::from_str(&self.0.errors()).expect("JSON");
            let codes = told["diagnostics"].as_array().expect("a list").iter();
            let codes = codes.map(|d| format!(": {}", d["code"].as_str().expect("a code")));
            let name = told["uri"]
                .as_str()
                .expect("a URI")
                .trim_start_matches("cell:");
            [name.to_string(), codes.collect()].concat()
        };
        (0..count).map(of).collect::<Vec<_>>().join(", ")
    }

    /// What the server gives at `line` and `character` of the cell `name`.
    fn at(&self, method: &str, name: &str, line: u32, character: u32) -> String {
        let place = json!({"line": line, "character": character});
        let params = json!({
            "textDocument": {"uri": format!("cell:{name}")},
            "position": place,
            "range": {"start": {"line": 0, "character": 0}, "end": place},
        });
        let method = format!("textDocument/{method}");
        self.0
            .answer(Request::new(RequestId::from(3), method, params))
    }
}

/// A cell has the names of the cells before it, in the order of the notebook.
#[test]
fn the_cells_of_a_notebook_are_read_as_one_script() {
    let n = Notebook::open(&[
        ("a", "cutoff = 5"),
        ("b", "limit = cutoff"),
        ("c", ":values"),
    ]);
    assert_eq!(n.errors(3), "a, b, c");
    let types = n.at("inlayHint", "b", 0, 15);
    assert!(types.contains(r#""label":"integer""#), "{types}");
    assert!(types.contains(r#""type":"integer""#), "{types}");
    let found = n.at("completion", "b", 0, 10);
    assert!(found.contains(r#""label":"cutoff""#), "{found}");
    assert!(!found.contains(r#""label":"limit""#), "{found}");

    // The block `metadata` after a cell with a statement runs, and gets a warning.
    let block = "# The labs\nmetadata {title: \"Labs\"}";
    let first = Notebook::open(&[("a", ":values"), ("b", block), ("c", "x = 1")]);
    assert_eq!(first.errors(3), "a, b, c");
    let last = Notebook::open(&[("a", "x = 1"), ("b", block)]);
    assert_eq!(last.errors(1), "a");
    let told = last.0.errors();
    assert!(
        told.contains(r#""severity":2"#) && told.contains("metadata_not_first"),
        "{told}"
    );

    // A change of the text of one cell, in two parts, reads the others again.
    let part = |from: u32, to: u32, text: &str| {
        json!({
            "range": {"start": {"line": 0, "character": from}, "end": {"line": 0, "character": to}},
            "text": text,
        })
    };
    let document = json!({"uri": "cell:a", "version": 2});
    let changes = json!([part(9, 10, "2.5"), part(0, 6, "cut")]);
    n.change(json!({"textContent": [{"document": document, "changes": changes}]}));
    assert_eq!(n.errors(3), "a, b: session_value_unknown, c");
    let types = n.at("inlayHint", "a", 0, 9);
    assert!(types.contains(r#""label":"double""#), "{types}");
    assert!(types.contains(r#""character":9"#), "{types}");

    // A cell that is added before `b` gives the name, and one that moves takes it away.
    let array = json!({"start": 1, "deleteCount": 0, "cells": [Notebook::cell("d")]});
    let opened = [Notebook::text("d", "cutoff = 1")];
    n.change(json!({"structure": {"array": array, "didOpen": opened}}));
    assert_eq!(n.errors(4), "a, d, b, c");
    let array = json!({
        "start": 1, "deleteCount": 2, "cells": [Notebook::cell("b"), Notebook::cell("d")],
    });
    n.change(json!({"structure": {"array": array}}));
    assert_eq!(n.errors(4), "a, b: session_value_unknown, d, c");
    // A removed cell loses its errors.
    let array = json!({"start": 1, "deleteCount": 1});
    let closed = json!([{"uri": "cell:b"}]);
    n.change(json!({"structure": {"array": array, "didClose": closed}}));
    assert_eq!(n.errors(4), "b, a, d, c");
    // A run of a cell changes no text.
    n.change(json!({"data": [Notebook::cell("a")]}));
    let texts: Vec<_> = ["a", "d", "c"]
        .map(|c| json!({"uri": format!("cell:{c}")}))
        .into();
    n.tell(
        "didClose",
        json!({"notebookDocument": {"uri": "file:///n.ipynb"}, "cellTextDocuments": texts}),
    );
    assert_eq!(n.errors(3), "a, d, c");
    assert!(n.0.end());
}

/// A file that a cell runs can bind any name, and a mistake of another kind stays one.
#[test]
fn a_name_after_a_cell_that_runs_a_file_is_no_error() {
    let cells = [
        ("a", "x"),
        ("b", ":run clean.r8"),
        ("c", "x"),
        ("d", "x = )"),
    ];
    let n = Notebook::open(&cells);
    assert_eq!(
        n.errors(4),
        "a: session_value_unknown, b, c, d: rule_syntax"
    );
    assert!(n.0.end());
}

#[test]
fn a_uri_gives_a_path_of_this_machine_alone() {
    let path = |uri: &str| files::path_of(&Uri(uri.into()));
    assert_eq!(path("file:///a%20b/%C3%A9.r8"), Some("/a b/é.r8".into()));
    for uri in [
        "untitled:Untitled-1",
        "file://host/a.r8",
        "file:///a%2",
        "file:///%FF",
    ] {
        assert_eq!(path(uri), None, "{uri}");
    }
}

#[test]
fn a_document_is_formatted_whole_or_at_a_selection() {
    let whole = |text: &str| {
        let params = DocumentFormattingParams {
            text_document: document(),
            options: Default::default(),
            work_done_progress_params: Default::default(),
        };
        asked::<DocumentFormattingRequest>(text, params)
    };
    let edit = |end: &str, new: &str| {
        format!(
            "[{{\"range\":{{\"start\":{{\"line\":0,\"character\":0}},\"end\":{end}}},\"newText\":\"{new}\"}}]"
        )
    };
    let end = r#"{"line":1,"character":0}"#;
    assert_eq!(whole("a=\"😀\"\n"), edit(end, r#"a = \"😀\"\n"#));
    assert_eq!([whole("a = 1\n"), whole("a=1\nb = = 2")], ["[]", "null"]);

    // The statements that the selection touches, whole, also beside an error.
    let text = "x = = 1\n  a=1 # one\nb=\n  2\nc=3\n";
    let d = Document::new(text.into(), 1, Session::following());
    let at = |from: &str, to: &str| {
        let of = |mark: &str| text.find(mark).expect(mark) as u32;
        let (start, end) = (of(from), of(to));
        let edits = format::part(&d, d.range(rtemis_r8_lang::SourceSpan { start, end }))?;
        let mut text = text.to_string();
        for e in edits {
            let at = d.offset(e.range.start) as usize..d.offset(e.range.end) as usize;
            text.replace_range(at, &e.new_text);
        }
        Some(text)
    };
    assert_eq!(
        at("a=", "2"),
        Some("x = = 1\na = 1  # one\nb = 2\nc=3\n".into())
    );
    assert_eq!(at("one", "ne").as_deref(), Some(text));
    assert_eq!(at("x", "a="), None);
}

/// Enter and a closing bracket that begins its line give the line the indentation of the layout.
#[test]
fn a_line_is_indented_as_it_is_typed() {
    let of = |marked: &str, typed: &str| {
        let place = marked.find('|').expect("a mark");
        let text = marked.replacen('|', "", 1);
        let d = Document::new(text.clone(), 1, Session::following());
        let edits = format::typed(&d, d.position(place), typed)?;
        let [edit] = &edits[..] else {
            return Some(text);
        };
        let at = d.offset(edit.range.start) as usize..d.offset(edit.range.end) as usize;
        Some([&text[..at.start], &edit.new_text, &text[at.end..]].concat())
    };
    let is = |marked: &str, typed: &str, new: &str| {
        assert_eq!(of(marked, typed).as_deref(), Some(new), "{marked}");
    };
    is("f(\n|\n)\nb = 1", "\n", "f(\n  \n)\nb = 1");
    is("f(\n    |a)", "\n", "f(\n  a)");
    is("f(é,\n  )|", ")", "f(é,\n)");
    is("f(\n  g()|", ")", "f(\n  g()");
    is("f(1)\n|", "\n", "f(1)\n");
    assert_eq!(of("\"\"\"\n  a\n|", "\n"), None);
    let params = DocumentOnTypeFormattingParams {
        text_document: document(),
        position: Position::new(1, 0),
        ch: "\n".into(),
        options: Default::default(),
    };
    let edit = r#"[{"range":{"start":{"line":1,"character":0},"end":{"line":1,"character":0}},"newText":"  "}]"#;
    assert_eq!(
        asked::<DocumentOnTypeFormattingRequest>("f(\n", params),
        edit
    );
}

/// A warning stands beside its place in its own color, with its correction.
#[test]
fn a_mistake_that_runs_is_a_warning() {
    let text = "crp = 5\nlabs = read(\"a.r8d\")\nlabs |> filter(crp > crp)\n";
    let d = Document::new(text.into(), 1, Session::following());
    let shown: Vec<_> = d.failures().map(|f| diagnostic(&d, f)).collect();
    let [shown] = &shown[..] else {
        panic!("{shown:?}");
    };
    assert_eq!(shown.severity, Some(DiagnosticSeverity::Warning));
    let new = fixed(text, "crp > crp").expect("a fix");
    assert!(new.ends_with("labs |> filter(crp > @crp)\n"), "{new}");
}

/// The forms of a statement stand above the functions, without a heading or a paragraph, which a
/// page's search narrows.
#[test]
fn the_list_of_functions_begins_with_the_forms() {
    let page = super::help::list(crate::Session::new().function_helps());
    let (_, rest) = page.split_once("<section>").expect("a section");
    let (forms, functions) = rest.rsplit_once("</section>").expect("its end");
    let count =
        crate::syntax::FORMS.len() + crate::syntax::PARTS.len() + crate::syntax::DIFFERENCES.len();
    assert_eq!(forms.matches("<tr>").count(), count);
    assert!(!forms.contains("<h2>") && !forms.contains("<p>"), "{forms}");
    assert!(functions.contains("<h2>Functions</h2>"));
}

/// `r8/analyze` gives the diagnostics and the types of a text beside the open documents, and no cell of a
/// file, no level of a factor, and nothing of a sensitive column but its name and type.
#[test]
fn an_analysis_gives_diagnostics_and_types_and_no_value() {
    let folder = std::env::temp_dir().join(format!("r8-check-{}", std::process::id()));
    std::fs::create_dir_all(&folder).expect("a folder");
    let path = |name: &str| crate::tests::path_text(folder.join(name));
    std::fs::write(
        folder.join("cells.csv"),
        "id,arm,ward\n".to_string() + &"mark1,mark2,mark3\nmark4,mark5,mark6\n".repeat(9),
    )
    .expect("a file");
    let write = format!(
        "read_table(\"{}\", categorical_text_max_levels = 9) |> set(sensitive = {{ward: true}}) \
         |> write(\"{}\")",
        path("cells.csv"),
        path("types.r8d")
    );
    let ran = crate::Session::new().run(&write, &mut crate::Transcript::default());
    ran.unwrap_or_else(|f| panic!("{write}: {}", f.error.headline));

    let mut local = Local::new(unguarded);
    let mut ask = |message: Json| {
        let mut told = Vec::new();
        let taken = local.take(&message.to_string(), &mut |m| told.push(m));
        taken.expect("a message");
        told.join("\n")
    };
    ask(
        json!({"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {
        "capabilities": {}, "initializationOptions": {"readColumns": true}}}),
    );
    let text = format!(
        "cells = read_table(\"{}\")\ntypes = read(\"{}\")\n\
         types |> filter(arm == \"other\" && ward == \"other\")\n\
         types |> filter(ward == 1)\ntypes |> filter(armm == \"other\")\n\
         types |> set({{ward: \"other\"}}) |>\n  summarize({{n: n()}}, by = arm)\n\
         cells |> set({{arm: ward + 1}})\ntypes |> mutate({{a: 1}})\n/// Why.\nz = 1",
        path("cells.csv"),
        path("types.r8d")
    );
    let asked = json!({"jsonrpc": "2.0", "id": 2, "method": "r8/analyze", "params": {
        "textDocument": {"uri": "file:///a.r8", "languageId": "r8", "version": 0, "text": text}}});
    let mut told = ask(asked.clone());
    // The files are read beside the answers.
    for _ in 0..200 {
        if told.contains("armm") && told.contains("? rows × 3 columns") {
            break;
        }
        std::thread::sleep(Duration::from_millis(20));
        told = ask(asked.clone());
    }
    std::fs::remove_dir_all(&folder).expect("the folder");
    assert!(!told.contains("mark"), "{told}");
    let answer: Json = serde_json::from_str(&told).expect("one answer");
    let answer = &answer["result"];
    let faults = answer["diagnostics"].as_array().expect("the diagnostics");
    let lines: Vec<_> = faults.iter().map(|f| f["line_number"].as_u64()).collect();
    assert_eq!(lines, [Some(5), Some(9)], "{answer}");
    let message = faults[1]["message"].as_str().expect("a message");
    assert!(
        message.contains("Suggestion: types |> set({a: 1})"),
        "{message}"
    );
    let last = &answer["statements"][8];
    assert_eq!([&last["name"], &last[RATIONALE]], ["z", "Why."]);
    let types = &answer["statements"][1];
    assert!(types[RATIONALE].is_null());
    assert_eq!(types["name"], "types");
    assert_eq!(types["n_columns"], 3);
    let arm = json!({"name": "arm", "type": "categorical (2 levels)"});
    assert_eq!(types["columns"][1], arm, "{types}");
    let summary = &answer["statements"][5];
    assert_eq!(
        [&summary["first_line_number"], &summary["last_line_number"]],
        [6, 7]
    );
    // The text is no open document, whose names the prompt would complete.
    assert!(local.script_bindings().is_empty());
}

/// The analysis of a script tells the arguments that a run of it takes.
#[test]
fn an_analysis_gives_the_arguments_of_a_script() {
    let text = "args {\n  /// Why.\n  #[description(\"What.\")] #[unit(\"mg/L\")]\n  low: double = 5,\n  \
                file: File,\n}\nb = low";
    let answer = analysis::analyze(&Document::new(text.into(), 0, Session::following()));
    assert_eq!(answer["diagnostics"], json!([]));
    let expected = json!([
        {"name": "low", "type": "double", "is_required": false, "description": "What.",
         "unit": "mg/L", "rationale": "Why."},
        {"name": "file", "type": "File", "is_required": true, "description": null,
         "unit": null, "rationale": null},
    ]);
    assert_eq!(answer["statements"][0]["arguments"], expected);
    let after = &answer["statements"][1];
    assert_eq!(after["type"], "double");
    assert!(after["arguments"].is_null());
}

/// With `hidden_values`, `r8/analyze` gives the text with marks, the values of the marks, and
/// diagnostics without a value, and `r8/restore` gives a text with marks its values.
#[test]
fn an_analysis_hides_the_values_of_a_text_and_a_restore_gives_them_back() {
    let mut local = Local::new(unguarded);
    let mut ask = |method: &str, params: Json| -> Json {
        let message = json!({"jsonrpc": "2.0", "id": 1, "method": method, "params": params});
        let mut told = Vec::new();
        let taken = local.take(&message.to_string(), &mut |m| told.push(m));
        taken.expect("a message");
        let answer: Json = serde_json::from_str(&told.join("\n")).expect("one answer");
        answer["result"].clone()
    };
    ask("initialize", json!({"capabilities": {}}));
    let text = "k = 4417 # Ada\nlabs = read(\"ada.r8d\")\n\
                labs |> filter(id == @k && site in [\"Ada\", \"Ada\"])";
    let document = json!({"uri": "file:///a.r8", "languageId": "r8", "version": 0, "text": text});
    let answer = ask(
        "r8/analyze",
        json!({"textDocument": document, "hidden_values": ["\"Ada\""]}),
    );
    let hidden = "k = \"<hidden 2>\" # <hidden 3>\nlabs = read(\"<hidden 4>\")\n\
                  labs |> filter(id == @k && site in [\"<hidden 1>\", \"<hidden 1>\"])";
    assert_eq!(answer["text"], hidden);
    let values = json!(["\"Ada\"", "4417", "# Ada", "\"ada.r8d\""]);
    assert_eq!(answer["hidden_values"], values);
    let fault = &answer["diagnostics"][0];
    assert_eq!(
        [&fault["line_number"], &fault["severity"]],
        [&json!(3), &json!("warning")]
    );
    let message = fault["message"].as_str().expect("a message");
    assert!(message.contains("<hidden 1>"), "{message}");
    assert_eq!(answer["statements"][0]["name"], "k");
    let told = format!("{} {}", answer["diagnostics"], answer["statements"]);
    assert!(!told.contains("Ada") && !told.contains("4417"), "{told}");

    let restored = ask(
        "r8/restore",
        json!({"text": hidden, "hidden_values": values}),
    );
    assert_eq!(restored, json!({"text": text}));
    let refused = ask(
        "r8/restore",
        json!({"text": "x = \"<hidden 9>\"", "hidden_values": values}),
    );
    let refused = refused["refused"].as_str().expect("a reason");
    assert!(refused.contains("not a new one"), "{refused}");
}

/// No probe stands in an answer with hidden values but in `hidden_values`, over the sessions and over
/// workflows whose types list values.
#[test]
fn an_answer_holds_no_hidden_value() {
    use crate::hidden::tests::{knowing, scripts};
    let mut probes = 0;
    for text in scripts() {
        let document = Document::new(text, 0, knowing());
        let mut answer = analysis::analyze_with_hidden_values(&document, &knowing(), Vec::new());
        let values = answer["hidden_values"].take().to_string();
        probes += values.matches("zq").count() / 2;
        for part in ["text", "diagnostics", "statements"] {
            let told = answer[part].to_string();
            // A number of a probe that is hidden once is hidden everywhere.
            let numbers = values.split('"').filter(|v| v.starts_with("77"));
            let found = numbers.chain(["zq"]).find_map(|v| told.find(v));
            let around = found.map(|i| told[i.saturating_sub(200)..].chars().take(400));
            assert!(
                found.is_none(),
                "{part}: {:?}",
                around.map(String::from_iter)
            );
        }
    }
    assert!(probes > 500, "{probes} probes");
}

/// The time of an analysis that hides 50 texts beside a table of 5,000 columns.
#[test]
#[ignore = "a measurement"]
fn time_of_an_analysis_beside_a_wide_table() {
    let folder = std::env::temp_dir().join(format!("r8-wide-{}", std::process::id()));
    std::fs::create_dir_all(&folder).expect("a folder");
    let names: Vec<String> = (0..5_000).map(|i| format!("column_{i}")).collect();
    let text = [names.join(","), vec!["1"; 5_000].join(",")].join("\n");
    std::fs::write(folder.join("wide.csv"), text).expect("a file");
    let known = crate::hidden::tests::knowing_of(&folder.join("wide.csv"));
    let line = "wide |> select([\"column_2\", \"a\", \"column_4999\", \"b\", \"c\"])\n";
    for lines in [0, 10] {
        let text = ["wide = read_table(\"wide.csv\")\n", &line.repeat(lines)].concat();
        let document = Document::new(text, 0, known.clone());
        let begun = std::time::Instant::now();
        let hidden = analysis::analyze_with_hidden_values(&document, &known, Vec::new());
        println!("{lines} lines: {:?}", begun.elapsed());
        let text = hidden["text"].to_string();
        assert_eq!(text.matches("column_4999").count(), lines);
        assert_eq!(text.matches("<hidden 2>").count(), lines);
    }
    std::fs::remove_dir_all(&folder).expect("the folder");
}

/// The blocks of a script with their places, and the edits of `metadata`, whose places are those
/// of the text that the editor sent last.
#[test]
fn an_editor_gets_the_parts_of_a_script_and_the_edits_of_metadata() {
    let editor = Editor::new();
    let ask = |method: &str, params: Json| -> Json {
        let mut params = params;
        params["textDocument"] = json!({"uri": "file:///a.r8"});
        let answer = editor.answer(Request::new(RequestId::from(7), method.to_string(), params));
        serde_json::from_str(&answer).expect("an answer")
    };
    editor.open(
        "metadata {\n  title: \"é\",\n  custom: {n: [1, 2.5], `a b`: true},\n}\n\nargs {\n  \
         #[unit(\"mg/L\")]\n  low: double = 5.0,\n  file: File,\n}\nb = low\n",
    );
    let parts = ask("r8/scriptParts", json!({}));
    let place = |line: u32, character: u32| json!({"line": line, "character": character});
    let metadata = json!({
        "range": {"start": place(0, 0), "end": place(3, 1)},
        "fields": {"title": "é", "custom": {"n": [1, 2.5], "a b": true}},
    });
    assert_eq!(parts["metadata"], metadata);
    let args = &parts["arguments"];
    assert_eq!(
        args["range"],
        json!({"start": place(5, 0), "end": place(9, 1)})
    );
    let low = &args["arguments"][0];
    let given = [&low["name"], &low["type"], &low["unit"], &low["default"]];
    assert_eq!(given, ["low", "double", "mg/L", "5.0"]);
    let file = &args["arguments"][1];
    assert_eq!(file["is_required"], true);
    assert!(file["default"].is_null());
    let known = parts["metadata_fields"].as_array().expect("the fields");
    assert_eq!(
        [&known[0]["name"], &known[3]["name"]],
        ["title", "date_started"]
    );

    let source = json!({"fields": {"data_sources": [{"name": "Labs"}], "title": null}});
    let edits = &ask("r8/editMetadata", source)["edits"];
    assert_eq!(edits.as_array().map(Vec::len), Some(1), "{edits}");
    let text = edits[0]["newText"].as_str().expect("a text");
    assert!(text.contains("name: \"Labs\""), "{text}");
    let refused = ask(
        "r8/editMetadata",
        json!({"fields": {"date_started": "today"}}),
    );
    let reason = refused["refused"].as_str().expect("a reason");
    assert!(
        reason.starts_with("`date_started` must be a date"),
        "{reason}"
    );
    assert_eq!(refused["is_of_block"], false);
    let same = ask("r8/editMetadata", json!({"fields": {"title": "é"}}));
    assert_eq!(same, json!({"edits": []}));
    // The block states no `date_updated`.
    let save = json!({"saved_text": "", "today": "2026-12-29"});
    assert_eq!(ask("r8/dateUpdated", save), json!({"edits": []}));
}

/// A block that r8 refuses has its place alone, so that an editor shows its text.
#[test]
fn a_block_with_an_error_has_no_fields() {
    let parts =
        |text: &str| super::parts::parts(&Document::new(text.into(), 0, Session::following()));
    let broken = parts("metadata {title: 1}\nargs {a: double = \"b\"}\n");
    assert!(broken["metadata"]["fields"].is_null(), "{broken}");
    assert_eq!(broken["metadata"]["range"]["end"]["character"], 19);
    assert!(broken["arguments"]["arguments"].is_null(), "{broken}");
    let none = parts("a = 1");
    assert!(none["metadata"].is_null() && none["arguments"].is_null());
}
