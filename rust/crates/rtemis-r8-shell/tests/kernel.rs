//! The kernel for Jupyter, `r8 kernel`, as a front end sees it over its sockets.

use std::io::{BufRead, BufReader, Read, Write};
use std::net::{TcpListener, TcpStream};
use std::path::PathBuf;
use std::process::{Child, Command, Output, Stdio};
use std::sync::atomic::{AtomicU32, Ordering::Relaxed};
use std::sync::{Mutex, MutexGuard, PoisonError};
use std::time::{Duration, Instant};

use serde_json::{Value as Json, json};

#[path = "../src/kernel/message.rs"]
mod message;

use message::{Key, PROTOCOL, Request, Writer};

const KEY: &[u8] = b"the key of a test";
/// How long an answer takes at most.
const LIMIT: Duration = Duration::from_secs(60);

/// A connection to a socket of the kernel, which speaks ZMTP 3.0 with short commands.
struct Peer(BufReader<TcpStream>);

impl Peer {
    fn new(port: u16, kind: &str, kernel: &mut Running) -> Peer {
        let from = Instant::now();
        let mut stream = loop {
            match TcpStream::connect(("127.0.0.1", port)) {
                Ok(stream) => break stream,
                Err(e) => {
                    let ended = kernel.0.try_wait().expect("a state");
                    if ended.is_some() || from.elapsed() > LIMIT {
                        let told = kernel.end();
                        panic!("no kernel at {port}: {e}; its end: {ended:?}; its errors: {told}");
                    }
                    std::thread::sleep(Duration::from_millis(10));
                }
            }
        };
        stream.set_read_timeout(Some(LIMIT)).expect("a limit");
        let mut hello = vec![0; 64];
        (hello[0], hello[9], hello[10]) = (0xff, 0x7f, 3);
        hello[12..16].copy_from_slice(b"NULL");
        let ready = format!(
            "\x05READY\x0bSocket-Type\0\0\0{}{kind}",
            kind.len() as u8 as char
        );
        hello.extend([4, ready.len() as u8]);
        hello.extend(ready.bytes());
        stream.write_all(&hello).expect("a greeting");
        let mut peer = Peer(BufReader::new(stream));
        peer.read(64);
        peer.frame();
        peer
    }

    fn read(&mut self, length: usize) -> Vec<u8> {
        let mut bytes = vec![0; length];
        self.0.read_exact(&mut bytes).expect("an answer in time");
        bytes
    }

    fn frame(&mut self) -> (u8, Vec<u8>) {
        let flags = self.read(1)[0];
        let length = self.read(if flags & 2 == 0 { 1 } else { 8 });
        let length = length.iter().fold(0, |n, b| n << 8 | usize::from(*b));
        (flags, self.read(length))
    }

    fn send(&mut self, frames: &[Vec<u8>]) {
        let mut bytes = Vec::new();
        for (i, f) in frames.iter().enumerate() {
            bytes.push(2 | u8::from(i + 1 < frames.len()));
            bytes.extend((f.len() as u64).to_be_bytes());
            bytes.extend(f);
        }
        self.0.get_mut().write_all(&bytes).expect("a write");
    }

    /// The next message, whose signature is right.
    fn message(&mut self) -> (Request, Json) {
        let mut frames = Vec::new();
        loop {
            let (flags, frame) = self.frame();
            frames.push(frame);
            if flags & 1 == 0 {
                break;
            }
        }
        let parent = serde_json::from_slice(&frames[frames.len() - 3]).expect("a parent");
        let key = Key::new(KEY).expect("a key");
        (Request::read(frames, &key).expect("a message"), parent)
    }
}

/// A program that ends with its test.
struct Running(Child);

impl Running {
    /// Ends the program, and gives what it wrote as errors.
    fn end(&mut self) -> String {
        let _ = self.0.kill();
        let _ = self.0.wait();
        let mut told = String::new();
        if let Some(mut errors) = self.0.stderr.take() {
            let _ = errors.read_to_string(&mut told);
        }
        told
    }
}

impl Drop for Running {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

/// A kernel that runs, with a front end, in a folder of its own.
struct Kernel {
    running: Running,
    /// The listener that keeps the kernel's ports from other tests.
    _held: TcpListener,
    folder: PathBuf,
    writer: Writer,
    shell: Peer,
    control: Peer,
    iopub: Peer,
}

impl Drop for Kernel {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.folder);
    }
}

/// Five ports in a row that nothing listens at, and the listener at the port before them. The
/// tests of every checkout of r8 take ports here, and none takes the five while that listener
/// is open. They lie below the ports that a system gives to the near end of a connection: one
/// of those can be taken before the kernel listens at it, by a connection of another test or
/// by the one that looks for the kernel.
fn free_ports() -> ([u16; 5], TcpListener) {
    static NEXT: AtomicU32 = AtomicU32::new(0);
    let listen = |port| TcpListener::bind(("127.0.0.1", port));
    loop {
        let next = std::process::id()
            .wrapping_mul(37)
            .wrapping_add(NEXT.fetch_add(1, Relaxed));
        let first = 20_000 + 6 * (next % 1_600) as u16;
        let ports = [1, 2, 3, 4, 5].map(|n| first + n);
        if let Ok(held) = listen(first)
            && ports.iter().all(|port| listen(*port).is_ok())
        {
            return (ports, held);
        }
    }
}

/// The lock of a test that opens a listener or starts a program. On macOS a program that starts
/// can inherit a listener that another thread opens at that moment, and a kernel cannot listen
/// at that port until the program ends.
fn alone() -> MutexGuard<'static, ()> {
    static START: Mutex<()> = Mutex::new(());
    START.lock().unwrap_or_else(PoisonError::into_inner)
}

impl Kernel {
    fn new(name: &str) -> Kernel {
        let folder = std::env::temp_dir().join(format!("r8-kernel-{name}-{}", std::process::id()));
        std::fs::create_dir_all(&folder).expect("a folder");
        let start = alone();
        let (ports, held) = free_ports();
        let file = json!({
            "shell_port": ports[0], "control_port": ports[1], "iopub_port": ports[2],
            "stdin_port": ports[3], "hb_port": ports[4], "ip": "127.0.0.1",
            "transport": "tcp", "signature_scheme": "hmac-sha256",
            "key": String::from_utf8_lossy(KEY),
        });
        std::fs::write(folder.join("kernel.json"), file.to_string()).expect("a file");
        let child = Command::new(env!("CARGO_BIN_EXE_r8"))
            .args(["kernel", "kernel.json"])
            .current_dir(&folder)
            .env("R8_DATA_DIR", folder.join("data"))
            .stderr(Stdio::piped())
            .spawn();
        let mut running = Running(child.expect("the binary"));
        drop(start);
        // The kernel listens at the port of its shell socket last.
        let shell = Peer::new(ports[0], "DEALER", &mut running);
        let control = Peer::new(ports[1], "DEALER", &mut running);
        let mut iopub = Peer::new(ports[2], "SUB", &mut running);
        iopub.send(&[vec![1]]);
        let mut kernel = Kernel {
            running,
            _held: held,
            folder,
            writer: Writer::new(Key::new(KEY).expect("a key")),
            shell,
            control,
            iopub,
        };
        // The subscription has arrived once an output of a request comes.
        kernel
            .iopub
            .0
            .get_ref()
            .set_read_timeout(Some(Duration::from_millis(300)))
            .unwrap();
        while {
            kernel.ask("kernel_info_request", json!({}));
            let (reply, _) = kernel.shell.message();
            assert_eq!(reply.content["protocol_version"], PROTOCOL);
            assert_eq!(reply.content["language_info"]["name"], "r8");
            kernel.iopub.0.fill_buf().is_err()
        } {}
        kernel
            .iopub
            .0
            .get_ref()
            .set_read_timeout(Some(LIMIT))
            .unwrap();
        kernel
    }

    /// Sends a request on the shell socket, and gives its ID.
    fn ask(&mut self, kind: &str, content: Json) -> Json {
        let frames = self.writer.frames(&[], kind, &content, None);
        self.shell.send(&frames);
        serde_json::from_slice::<Json>(&frames[2]).expect("a header")["msg_id"].clone()
    }

    fn cell(&mut self, code: &str) -> Json {
        self.cell_with(code, &json!({}))
    }

    /// Sends a cell with the metadata of its front end, and gives its ID.
    fn cell_with(&mut self, code: &str, metadata: &Json) -> Json {
        let content = json!({"code": code});
        let mut frames = self.writer.frames(&[], "execute_request", &content, None);
        frames[4] = metadata.to_string().into_bytes();
        frames[1] = Key::new(KEY).expect("a key").sign(&frames[2..]);
        self.shell.send(&frames);
        serde_json::from_slice::<Json>(&frames[2]).expect("a header")["msg_id"].clone()
    }

    /// The outputs of the request `id`, from `busy` to `idle`, each with its kind.
    fn outputs(&mut self, id: &Json) -> Vec<(String, Json)> {
        let mut outputs = Vec::new();
        loop {
            let (message, parent) = self.iopub.message();
            if parent["msg_id"] != *id {
                continue;
            }
            if message.content["execution_state"] == "idle" {
                assert_eq!(
                    outputs.remove(0),
                    ("status".into(), json!({"execution_state": "busy"}))
                );
                return outputs;
            }
            outputs.push((message.kind, message.content));
        }
    }

    /// Runs a cell: its outputs without its text, and its reply.
    fn run(&mut self, code: &str) -> (Vec<(String, Json)>, Json) {
        let id = self.cell(code);
        let mut outputs = self.outputs(&id);
        assert_eq!(outputs.remove(0).1["code"], code);
        let (reply, parent) = self.shell.message();
        assert_eq!((&*reply.kind, &parent["msg_id"]), ("execute_reply", &id));
        (outputs, reply.content)
    }

    /// The text of the one stream that `code` gives.
    fn stream(&mut self, code: &str) -> (String, String) {
        let (outputs, reply) = self.run(code);
        assert_eq!(
            (outputs.len(), &reply["status"]),
            (1, &json!("ok")),
            "{outputs:?}"
        );
        let text = |name: &str| outputs[0].1[name].as_str().expect("a stream").to_string();
        (text("name"), text("text"))
    }
}

#[test]
fn a_table_is_shown_as_html_and_as_text() {
    let mut kernel = Kernel::new("table");
    let csv = "id,crp\n<b>,1.5\nb,\n";
    std::fs::write(kernel.folder.join("labs.csv"), csv).expect("a file");
    let (outputs, reply) = kernel.run("labs = read_table(\"labs.csv\")\nlabs\n1 + 1");
    assert_eq!(
        (&reply["status"], &reply["execution_count"]),
        (&json!("ok"), &json!(1))
    );
    let results: Vec<&Json> = outputs
        .iter()
        .filter(|(kind, _)| kind == "execute_result")
        .map(|(_, content)| content)
        .collect();
    assert_eq!(results.len(), 2, "{outputs:?}");
    let html = results[0]["data"]["text/html"].as_str().expect("HTML");
    assert!(
        html.contains("&lt;b&gt;") && !html.contains("<b>"),
        "{html}"
    );
    // The box of the prompt, whose lines join.
    let pre = "<pre class=\"r8\" style=\"line-height:normal;white-space:pre;overflow-x:auto\">";
    assert!(html.starts_with(pre) && html.contains('┌'), "{html}");
    let plain = results[0]["data"]["text/plain"].as_str().expect("a text");
    assert!(plain.contains("2 rows × 2 columns"), "{plain}");
    let two = &results[1]["data"];
    assert_eq!(two["text/plain"], "2");
    let html = two["text/html"].as_str().expect("HTML");
    assert!(
        html.starts_with(pre) && html.contains(">2</span>"),
        "{html}"
    );
    assert_eq!(results[1]["execution_count"], 1);
    // The next cell has the names of this one, and the next number.
    let (outputs, reply) = kernel.run("labs |> filter(true)");
    let kinds: Vec<&str> = outputs.iter().map(|(kind, _)| &**kind).collect();
    assert_eq!(kinds, ["stream", "execute_result"]);
    assert_eq!(outputs[0].1["name"], "stderr");
    assert_eq!(reply["execution_count"], 2);
}

#[test]
fn an_error_leaves_out_the_cells_sent_with_it() {
    let mut kernel = Kernel::new("error");
    let ids = ["a = 1", "gone", "a = 2"].map(|code| kernel.cell(code));
    let replies = ids.each_ref().map(|_| kernel.shell.message().0.content);
    let states = replies.each_ref().map(|r| r["status"].as_str().unwrap());
    assert_eq!(states, ["ok", "error", "aborted"]);
    assert_eq!(replies[2]["execution_count"], Json::Null);
    let outputs = kernel.outputs(&ids[1]);
    let (kind, error) = &outputs[1];
    assert_eq!(kind, "error");
    // The code is the error's name, and the traceback's first line, in bold, states it.
    let told = error["evalue"].as_str().expect("a line");
    assert!(told.starts_with("`gone` must name a value"), "{told}");
    let line = format!(
        "\x1b[1m{told} [{}]\x1b[0m",
        error["ename"].as_str().unwrap()
    );
    assert_eq!(error["traceback"][0], line);
    assert_eq!(kernel.outputs(&ids[2]), []);
    // A cell after the reply runs, and the names keep their values.
    assert_eq!(kernel.run("a").0[0].1["data"]["text/plain"], "1");
    // A front end can ask for the cells after an error.
    let go_on = json!({"code": "gone", "stop_on_error": false});
    kernel.ask("execute_request", go_on);
    kernel.cell("a = 3");
    let states = [(); 2].map(|()| kernel.shell.message().0.content["status"].clone());
    assert_eq!(states, ["error", "ok"]);
}

#[test]
fn a_silent_cell_has_no_output_and_no_number() {
    let mut kernel = Kernel::new("silent");
    let id = kernel.ask(
        "execute_request",
        json!({"code": "a = 1\na", "silent": true}),
    );
    assert_eq!(kernel.outputs(&id), []);
    assert_eq!(kernel.shell.message().0.content["execution_count"], 0);
    assert_eq!(kernel.run("a").1["execution_count"], 1);
}

#[test]
fn a_command_runs_as_a_cell() {
    let mut kernel = Kernel::new("command");
    kernel.run("a = 1");
    let (stream, text) = kernel.stream(":values");
    assert_eq!((&*stream, &*text), ("stdout", "a  integer, 1\n"));
    assert_eq!(kernel.stream(":log").1, "1  a = 1\n");
    kernel.run("other = 2");
    kernel.run("b = a + 12");
    kernel.run(":save b.r8 b");
    let saved = std::fs::read_to_string(kernel.folder.join("b.r8")).expect("a file");
    assert_eq!(saved, "# %% a\na = 1\n\n# %% b\nb = a + 12\n");
    let (outputs, _) = kernel.run("filter");
    let (kind, shown) = &outputs[0];
    let html = shown["data"]["text/html"].as_str().expect("a title");
    assert!(html.starts_with("<details><summary>filter  keeps the rows"));
    assert!(kind == "display_data" && html.contains("Usage"), "{html}");
    kernel.run("metadata {title: \"Labs\", goal: \"a\"}");
    kernel.run(":title The labs");
    assert_eq!(kernel.stream(":save a.r8").0, "stdout");
    let saved = std::fs::read_to_string(kernel.folder.join("a.r8")).expect("a file");
    assert!(
        saved.starts_with("metadata {\n  title: \"The labs\",\n  goal: \"a\",\n}\n\n# %% a\n")
            && saved.contains("a = 1")
    );
    for (code, told) in [
        (
            ":quit",
            "`:quit` must be run in r8 at a terminal, not in a notebook.",
        ),
        (
            ":distributions yes",
            "`:distributions` must be followed by `on` or `off`, not `yes`.",
        ),
        (":view a", "`:view` must be given a table, not `1`."),
        (
            ":reset",
            "`:reset` must be run in r8 at a terminal, not in a notebook.",
        ),
        (":valus", "r8 has no command `:valus`."),
    ] {
        let (outputs, reply) = kernel.run(code);
        assert_eq!((&*outputs[0].0, &reply["evalue"]), ("error", &json!(told)));
    }
}

#[test]
fn a_table_has_plots_after_the_command() {
    let mut kernel = Kernel::new("plots");
    std::fs::write(kernel.folder.join("labs.csv"), "crp\n1\n2\n2\n").expect("a file");
    let html = |kernel: &mut Kernel| {
        let (outputs, _) = kernel.run("labs = read_table(\"labs.csv\")\nlabs");
        let mut shown = outputs.iter().filter(|(kind, _)| kind == "execute_result");
        let data = &shown.next().expect("a table").1["data"];
        data["text/html"].as_str().expect("HTML").to_string()
    };
    assert!(!html(&mut kernel).contains('█'));
    let on = "Tables print with a plot of each column.\n";
    assert_eq!(
        kernel.stream(":distributions on"),
        ("stdout".into(), on.into())
    );
    assert!(html(&mut kernel).contains('█'));
    kernel.run(":distributions off");
    assert!(!html(&mut kernel).contains('█'));
}

/// JupyterLab names a cell that runs, and those that the user deleted: the script of the
/// charts is in one output that the notebook still has.
#[test]
fn a_chart_is_drawn_by_one_script_of_the_notebook() {
    let mut kernel = Kernel::new("chart");
    let csv = "age,crp,site\n41,1.5,</script>\n52,8,b\n";
    std::fs::write(kernel.folder.join("labs.csv"), csv).expect("a file");
    kernel.run("labs = read_table(\"labs.csv\")");
    let chart = "labs |> draw_scatter(age, crp, group = site)";
    let mut ids = Vec::new();
    let mut has_script = |code: &str, metadata: Json| -> Vec<bool> {
        let id = kernel.cell_with(code, &metadata);
        let outputs = kernel.outputs(&id);
        kernel.shell.message();
        let charts = outputs.iter().filter(|(kind, _)| kind == "execute_result");
        let charts = charts.map(|(_, content)| {
            let data = &content["data"];
            assert_eq!(data["text/plain"], "scatter of crp by age, 2 points");
            let document = &data["application/vnd.r8.chart+json"];
            assert_eq!(document["type"], "scatter");
            assert_eq!(
                document["data"]["levels"]["site"],
                json!(["</script>", "b"])
            );
            let html = data["text/html"].as_str().expect("HTML");
            assert!(!html.contains("</script>\""), "{html}");
            let (_, id) = html.split_once("id=\"").expect("an ID");
            ids.push(id.split('"').next().map(str::to_string));
            html.contains("DecompressionStream")
        });
        charts.collect()
    };
    let twice = format!("{chart}\n{chart}");
    assert_eq!(has_script(&twice, json!({"cellId": "a"})), [true, false]);
    assert_eq!(has_script(chart, json!({"cellId": "b"})), [false]);
    assert_eq!(has_script(chart, json!({"cellId": "a"})), [true]);
    let deleted = json!({"cellId": "b", "deletedCells": ["c", "a"]});
    assert_eq!(has_script(chart, deleted), [true]);
    // The cell gives another output, so that its script goes.
    assert!(has_script("cutoff = 9", json!({"cellId": "b"})).is_empty());
    assert_eq!(has_script(chart, json!({})), [true]);
    // Quarto names no cell, and keeps every output.
    assert_eq!(has_script(chart, json!({})), [false]);
    let count = ids.len();
    ids.sort();
    ids.dedup();
    assert_eq!((count, ids.len()), (7, 7));
}

#[test]
fn a_cell_that_is_written_gets_completions_and_help() {
    let mut kernel = Kernel::new("write");
    kernel.run("cutoff = 9");
    for (kind, code, member, reply) in [
        ("complete", "cut", "matches", json!(["cutoff"])),
        ("inspect", "cutoff", "found", json!(true)),
        ("is_complete", "filter(", "status", json!("incomplete")),
    ] {
        let place = json!({"code": code, "cursor_pos": code.len(), "detail_level": 0});
        kernel.ask(&format!("{kind}_request"), place);
        let (told, _) = kernel.shell.message();
        assert_eq!(
            (told.kind, &told.content[member]),
            (format!("{kind}_reply"), &reply)
        );
    }
}

/// The help of a cell and the help at the cursor are one, as text and as HTML in r8's colors.
#[test]
fn a_help_is_shown_as_html_and_as_text() {
    let mut kernel = Kernel::new("help");
    let (outputs, reply) = kernel.run("?filter");
    assert_eq!((outputs.len(), &reply["status"]), (1, &json!("ok")));
    assert_eq!(outputs[0].0, "display_data");
    let data = &outputs[0].1["data"];
    let text = data["text/plain"].as_str().expect("text");
    let html = data["text/html"].as_str().expect("HTML");
    assert!(text.contains("filter(") && !text.contains('<'), "{text}");
    let name = "<span style=\"color:#567EA8;color:var(--vscode-r8-function,\
                light-dark(#345B82,#79A2CE))\">filter</span>";
    assert!(html.contains(name), "{html}");
    assert!(html.starts_with("<pre ") && html.ends_with("</pre>"));
    // The page shows the text of the help: the elements hold nothing else.
    let shown = html
        .split('<')
        .filter_map(|part| Some(part.split_once('>')?.1));
    let shown: String = shown.collect();
    let shown = shown.replace("&lt;", "<").replace("&gt;", ">");
    let lines = shown.replace("&amp;", "&");
    let lines: Vec<_> = lines.lines().map(str::trim_end).collect();
    assert_eq!(lines, text.lines().collect::<Vec<_>>());
    let place = json!({"code": "filter", "cursor_pos": 3, "detail_level": 0});
    kernel.ask("inspect_request", place);
    assert_eq!(&kernel.shell.message().0.content["data"], data);
}

impl Kernel {
    /// Sends a message of the comm `id`.
    fn say(&mut self, kind: &str, id: &str, data: Json) {
        let content = json!({"comm_id": id, "target_name": "r8.table", "data": data});
        self.ask(kind, content);
    }

    /// What the kernel tells the comm `id` next: the kind of the message, and its data.
    fn heard(&mut self, id: &str) -> (String, Json) {
        loop {
            let (told, parent) = self.iopub.message();
            if told.content["comm_id"] == id {
                assert_eq!(parent, json!({}));
                return (told.kind, told.content["data"].clone());
            }
        }
    }

    /// The answer to a question of the comm `id`.
    fn answer(&mut self, id: &str, method: &str, params: Json) -> Json {
        let asked = json!({"id": method, "method": method, "params": params});
        self.say("comm_msg", id, asked);
        let (_, told) = self.heard(id);
        assert_eq!(told["id"], method);
        told["result"].clone()
    }

    /// The answer to a question that stands in place of a cell.
    fn question(&mut self, method: &str, params: Json) -> Json {
        let code = format!(":viewer {}", json!({"method": method, "params": params}));
        let id = self.cell(&code);
        let outputs = self.outputs(&id);
        assert_eq!(self.shell.message().0.content["status"], "ok");
        assert_eq!((outputs.len(), &*outputs[0].0), (1, "display_data"));
        outputs[0].1["data"]["application/json"].clone()
    }
}

/// The metadata of the last output of a cell.
fn metadata(kernel: &mut Kernel, code: &str) -> Json {
    let (mut outputs, _) = kernel.run(code);
    outputs.pop().expect("an output").1["metadata"].clone()
}

const LABS: &str = "labs = read_table(\"labs.csv\") |> set(sensitive = {id: true})";

fn with_labs(of: &str) -> Kernel {
    let mut kernel = Kernel::new(of);
    let csv = "id,crp\nsecret1,1.5\nsecret2,\nsecret3,9.5\n";
    std::fs::write(kernel.folder.join("labs.csv"), csv).expect("a file");
    kernel.run(LABS);
    kernel
}

/// A page of the first rows, and the order that puts the highest `crp` first.
fn page_and_order() -> (Json, Json) {
    let page = json!({"rows": [0, 10], "columns": [0, 2], "decimals": []});
    let by = json!([{"name": "crp", "descending": true}]);
    (
        page,
        json!({"request": 1, "condition": "crp > 1", "by": by}),
    )
}

/// A viewer of JupyterLab opens the table of a name, pages through it, and orders it.
#[test]
fn a_viewer_shows_a_table_over_a_comm() {
    let mut kernel = with_labs("viewer");
    assert_eq!(
        metadata(&mut kernel, "labs"),
        json!({"r8": {"table": "labs"}})
    );
    assert_eq!(metadata(&mut kernel, "labs |> select(crp)"), json!({}));
    kernel.say("comm_open", "a", json!({"name": "labs"}));
    let (_, told) = kernel.heard("a");
    assert_eq!(told["opened"]["text"], "labs");
    let (page, order) = page_and_order();
    let shown = kernel.answer("a", "r8/page", page.clone());
    assert_eq!(shown["output_id"], told["opened"]["output"]);
    let text = shown.to_string();
    assert!(text.contains("9.5") && !text.contains("secret"), "{text}");
    let asked = kernel.answer("a", "r8/arrange", order);
    assert_eq!(asked["request"], 1);
    let (_, told) = kernel.heard("a");
    assert_eq!(
        (&told["arranged"]["rows"], &told["arranged"]["total"]),
        (&json!(2), &json!(3))
    );
    // The viewer keeps its table where the name takes another value, and no other one opens.
    kernel.run("labs = 1");
    let shown = kernel.answer("a", "r8/page", page.clone());
    assert!(shown.to_string().contains("9.5"), "{shown}");
    kernel.say("comm_open", "b", json!({"name": "labs"}));
    let (kind, told) = kernel.heard("b");
    let message = told["message"].as_str().expect("a message");
    assert_eq!(kind, "comm_close");
    assert!(
        message.starts_with("The session does not hold a table `labs`."),
        "{message}"
    );
    kernel.say("comm_close", "a", json!({}));
    kernel.say(
        "comm_msg",
        "a",
        json!({"id": 1, "method": "r8/page", "params": page}),
    );
    assert_eq!(kernel.heard("a").0, "comm_close");
}

/// The table of `:view` waits for its viewer, and a second one of the same text takes the
/// place of the first.
#[test]
fn a_command_gives_a_table_to_a_viewer() {
    let mut kernel = with_labs("view");
    let code = ":view labs |> filter(crp > 2 ?? false)";
    let first = metadata(&mut kernel, code)["r8"]["view"].clone();
    kernel.say("comm_open", "a", json!({"output": first}));
    let opened = json!({"output": first, "text": "labs |> filter(crp > 2 ?? false)"});
    assert_eq!(
        kernel.heard("a"),
        ("comm_msg".into(), json!({"opened": opened}))
    );
    let id = kernel.cell(code);
    assert_eq!(kernel.heard("a").0, "comm_close");
    kernel.shell.message();
    kernel.say("comm_open", "b", json!({"output": first}));
    let (kind, told) = kernel.heard("b");
    let message = told["message"].as_str().expect("a message");
    assert_eq!(kind, "comm_close", "{id}");
    assert!(
        message.starts_with("The session does not hold the table of this tab."),
        "{message}"
    );
    kernel.say("comm_open", "c", json!({"name": "none"}));
    assert_eq!(kernel.heard("c").0, "comm_close");
}

/// VS Code's extension asks by texts in place of cells, which take no number.
#[test]
fn a_question_in_place_of_a_cell_is_answered() {
    let mut kernel = with_labs("question");
    let gone = kernel.question("r8/open", json!({"name": "none"}));
    assert!(gone["message"].is_string(), "{gone}");
    let opened = kernel.question("r8/open", json!({"name": "labs"}));
    assert_eq!(opened["text"], "labs");
    let (mut page, mut order) = page_and_order();
    page["output"] = opened["output"].clone();
    order["output"] = opened["output"].clone();
    let found = kernel.question("r8/arrange", order);
    assert_eq!((&found["rows"], &found["request"]), (&json!(2), &json!(1)));
    page["request"] = json!(1);
    let text = kernel.question("r8/page", page.clone()).to_string();
    assert!(
        text.find("9.5") < text.find("1.5") && !text.contains("secret"),
        "{text}"
    );
    kernel.question("r8/close", json!({"output": opened["output"]}));
    assert_eq!(kernel.question("r8/page", page), Json::Null);
    assert_eq!(kernel.run("1").1["execution_count"], 2);
}

/// A page comes while a cell runs, which the user would else wait for.
#[test]
fn a_viewer_is_answered_while_a_cell_runs() {
    let mut kernel = with_labs("busy");
    let rows: String = (0..400_000).map(|i| format!("p{i},{}\n", i % 40)).collect();
    std::fs::write(kernel.folder.join("long.csv"), format!("id,crp\n{rows}")).expect("a file");
    kernel.say("comm_open", "a", json!({"name": "labs"}));
    kernel.heard("a");
    let cell = kernel.cell(&"read_table(\"long.csv\")\n".repeat(20));
    while kernel.iopub.message().0.kind != "execute_input" {}
    let (page, _) = page_and_order();
    kernel.say(
        "comm_msg",
        "a",
        json!({"id": 1, "method": "r8/page", "params": page}),
    );
    let mut has_ended = false;
    loop {
        let (told, parent) = kernel.iopub.message();
        has_ended |= parent["msg_id"] == cell && told.content["execution_state"] == "idle";
        if told.content["comm_id"] == "a" {
            break;
        }
    }
    assert!(!has_ended, "the page came after the cell");
}

/// A request to stop ends the statement that runs, and one between two cells does nothing.
#[test]
fn a_stop_ends_the_cell_that_runs() {
    let mut kernel = Kernel::new("stop");
    let rows: String = (0..400_000).map(|i| format!("p{i},{}\n", i % 40)).collect();
    std::fs::write(kernel.folder.join("long.csv"), format!("id,crp\n{rows}")).expect("a file");
    let stop = |kernel: &mut Kernel| {
        let frames = kernel
            .writer
            .frames(&[], "interrupt_request", &json!({}), None);
        kernel.control.send(&frames);
        let (reply, _) = kernel.control.message();
        assert_eq!(
            (&*reply.kind, &reply.content["status"]),
            ("interrupt_reply", &json!("ok"))
        );
    };
    stop(&mut kernel);
    kernel.run("a = 1");
    let reads = "read_table(\"long.csv\")\n".repeat(50);
    let id = kernel.cell(&format!("long = 1\n{reads}"));
    while kernel.iopub.message().0.kind != "execute_input" {}
    let from = Instant::now();
    stop(&mut kernel);
    let (reply, parent) = kernel.shell.message();
    assert_eq!(parent["msg_id"], id);
    assert_eq!(
        (&reply.content["status"], &reply.content["ename"]),
        (&json!("error"), &json!("interrupted"))
    );
    assert!(
        from.elapsed() < Duration::from_secs(20),
        "{:?}",
        from.elapsed()
    );
    assert_eq!(kernel.run("a").0[0].1["data"]["text/plain"], "1");
    // The notebooks of VS Code send the stop to the socket of the cells.
    let id = kernel.cell(&reads);
    while kernel.iopub.message().0.kind != "execute_input" {}
    kernel.ask("interrupt_request", json!({}));
    let replies = [(); 2].map(|()| kernel.shell.message());
    let of = |cell: bool| replies.iter().find(|r| (r.1["msg_id"] == id) == cell);
    assert_eq!(of(false).expect("a reply").0.content["status"], "ok");
    assert_eq!(of(true).expect("a reply").0.content["ename"], "interrupted");
}

#[test]
fn a_request_ends_the_kernel_and_the_cell_that_runs() {
    let mut kernel = Kernel::new("end");
    let frames = kernel
        .writer
        .frames(&[], "shutdown_request", &json!({"restart": true}), None);
    kernel.control.send(&frames);
    let (reply, _) = kernel.control.message();
    assert_eq!(
        (&*reply.kind, &reply.content["restart"]),
        ("shutdown_reply", &json!(true))
    );
    assert!(kernel.running.0.wait().expect("an end").success());
}

#[test]
fn a_file_that_is_not_jupyters_is_refused() {
    let r8 = |file: &str| -> Output {
        let mut r8 = Command::new(env!("CARGO_BIN_EXE_r8"));
        let r8 = r8.args(["kernel", file]).stdin(Stdio::null());
        let _start = alone();
        r8.output().expect("the binary")
    };
    for (file, told) in [
        ("none.json", "r8 could not read none.json"),
        ("Cargo.toml", "`r8 kernel` must be given"),
    ] {
        let out = r8(file);
        let text = String::from_utf8_lossy(&out.stderr);
        assert!(text.starts_with(told), "{text}");
        assert_eq!((out.stdout.len(), out.status.code()), (0, Some(2)));
    }
}

/// Jupyter finds the kernel by the file that `r8 kernel install` writes, whose place the
/// variable of Jupyter gives.
#[test]
fn an_install_writes_its_file_and_says_where() {
    let folder = std::env::temp_dir().join(format!("r8-kernel-install-{}", std::process::id()));
    let r8 = |arguments: &[&str]| -> Output {
        let mut r8 = Command::new(env!("CARGO_BIN_EXE_r8"));
        let r8 = r8.args(arguments).env("JUPYTER_DATA_DIR", &folder);
        let _start = alone();
        r8.stdin(Stdio::null()).output().expect("the binary")
    };
    let out = r8(&["kernel", "install"]);
    let file = folder.join("kernels").join("r8").join("kernel.json");
    let told = String::from_utf8_lossy(&out.stdout);
    assert!(told.contains(&*file.to_string_lossy()), "{told}");
    let text = std::fs::read_to_string(&file).expect("a file");
    let text: Json = serde_json::from_str(&text).expect("JSON");
    let argv = json!([env!("CARGO_BIN_EXE_r8"), "kernel", "{connection_file}"]);
    assert_eq!((&text["argv"], &text["language"]), (&argv, &json!("r8")));
    let _ = std::fs::remove_dir_all(&folder);
    let help = r8(&["--help"]);
    assert!(String::from_utf8_lossy(&help.stdout).contains("r8 kernel install"));
    // A question gets the help on the standard output, and a mistake gets it as an error.
    let line = "Usage: r8 kernel install\n";
    for asked in [&["kernel", "--help"][..], &["kernel", "install", "--help"]] {
        let out = r8(asked);
        assert!(String::from_utf8_lossy(&out.stdout).starts_with(line));
        assert_eq!((out.stderr.len(), out.status.code()), (0, Some(0)));
    }
    for wrong in [
        &["kernel"][..],
        &["kernel", "--hlep"],
        &["kernel", "install", "r8"],
    ] {
        let out = r8(wrong);
        assert!(String::from_utf8_lossy(&out.stderr).starts_with(line));
        assert_eq!((out.stdout.len(), out.status.code()), (0, Some(2)));
    }
    assert!(!folder.exists(), "a help writes no file");
}
