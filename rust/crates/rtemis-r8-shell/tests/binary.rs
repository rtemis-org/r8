//! The binary `r8` over a file and over its standard input.

use std::io::Write;
use std::process::{Command, Output, Stdio};

fn r8(arguments: &[&str], input: &str) -> Output {
    let mut child = Command::new(env!("CARGO_BIN_EXE_r8"))
        .args(arguments)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("the binary");
    // A run that reads no input closes the pipe first.
    let _ = child
        .stdin
        .take()
        .expect("a pipe")
        .write_all(input.as_bytes());
    child.wait_with_output().expect("an output")
}

fn text(bytes: &[u8]) -> &str {
    std::str::from_utf8(bytes).expect("UTF-8")
}

#[test]
fn values_and_messages_have_a_stream_each() {
    let out = r8(&[], "1\nb\n");
    assert_eq!(text(&out.stdout), "1\n");
    assert!(text(&out.stderr).starts_with("`b` must name a value"));
    assert_eq!(out.status.code(), Some(1));
}

/// The system's shell is the prompt's alone.
#[test]
fn a_pipe_refuses_a_command_of_the_shell() {
    let out = r8(&[], "1\n;echo out\n");
    assert_eq!((text(&out.stdout), out.status.code()), ("", Some(1)));
    let sentence = "A command of the system's shell must be typed at r8's prompt";
    assert!(
        text(&out.stderr).starts_with(sentence),
        "{}",
        text(&out.stderr)
    );
}

/// The line of a binding is the prompt's alone.
#[test]
fn a_script_prints_no_line_of_a_binding() {
    // An editor's byte-order mark is no part of the text.
    let out = r8(&[], "\u{feff}a = 1\na\n");
    assert_eq!((text(&out.stdout), text(&out.stderr)), ("1\n", ""));
    assert_eq!(out.status.code(), Some(0));
}

#[test]
fn a_failure_ends_a_file_with_status_1() {
    let file = std::env::temp_dir().join(format!("r8-binary-{}.r8", std::process::id()));
    // A file states its own values, and every form of a name reads them.
    for (line, name) in [("b", "b"), ("2 * @b", "@b"), ("b |> filter(x)", "b")] {
        std::fs::write(&file, format!("1\n{line}\n2\n")).expect("a file");
        let out = r8(&[file.to_str().expect("a path")], "");
        assert_eq!((text(&out.stdout), out.status.code()), ("1\n", Some(1)));
        let told = format!("`{name}` must name a value that the file defines above this line.");
        assert!(
            text(&out.stderr).starts_with(&told),
            "{}",
            text(&out.stderr)
        );
    }
    std::fs::remove_file(&file).expect("the file");
}

#[test]
fn a_wrong_use_ends_with_status_2() {
    let out = r8(&["no-such-file.r8"], "");
    assert_eq!(out.status.code(), Some(2));
    assert!(text(&out.stderr).starts_with("r8 could not read no-such-file.r8: "));
    let out = r8(&["--unknown"], "");
    assert_eq!(out.status.code(), Some(2));
    assert!(text(&out.stderr).starts_with("Usage: r8 [OPTION] [FILE]"));
}

#[test]
fn the_version_is_the_crate_s() {
    let out = r8(&["--version"], "");
    assert_eq!(
        text(&out.stdout),
        concat!("r8 ", env!("CARGO_PKG_VERSION"), "\n")
    );
}

/// Each call that lacks arguments is refused, and ends no program by a panic.
#[test]
fn a_call_of_subset_without_its_arguments_is_refused() {
    for call in ["subset()", "subset(labs)", "x = subset(labs)"] {
        let out = r8(&[], call);
        assert_eq!(out.status.code(), Some(1), "{call}");
        assert!(!text(&out.stderr).contains("fault of its own"), "{call}");
    }
}

/// A reader that closes the messages, or the values, ends no script.
#[test]
fn a_closed_output_ends_no_script() {
    let path = std::env::temp_dir().join(format!("r8-closed-{}.csv", std::process::id()));
    let file = path.to_str().expect("a path");
    std::fs::write(&path, "a\n1\n").expect("a file");
    let script = format!(
        "x = read_table(\"{file}\")\nx |> write_table(\"{file}\", overwrite = true)\n\
         x |> set({{b: a + 1}}) |> write_table(\"{file}\", overwrite = true)\nx\n"
    );
    let mut child = Command::new(env!("CARGO_BIN_EXE_r8"))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("the binary");
    drop((child.stdout.take(), child.stderr.take()));
    let mut input = child.stdin.take().expect("a pipe");
    input.write_all(script.as_bytes()).expect("the input");
    drop(input);
    assert_eq!(child.wait().expect("a status").code(), Some(0));
    let written = std::fs::read_to_string(&path).expect("the file");
    let _ = std::fs::remove_file(path.with_extension("csv.r8h"));
    std::fs::remove_file(&path).expect("the file");
    assert!(written.starts_with("a,b"), "{written}");
}

/// Ctrl-C ends the statement of a script, whose unfinished file goes, with the
/// status that a shell gives a program that the signal ends.
#[cfg(unix)]
#[test]
fn a_signal_ends_a_script_and_leaves_no_unfinished_file() {
    use std::io::Read;

    let dir = std::env::temp_dir().join(format!("r8-signal-{}", std::process::id()));
    std::fs::create_dir(&dir).expect("a directory");
    let cells: String = (0..200_000).map(|i| format!("{i}\n")).collect();
    std::fs::write(dir.join("a.csv"), format!("a\n{cells}")).expect("a file");
    let write = "x |> write_table(\"b.csv\", overwrite = true, verbosity = 0)\n".repeat(500);
    let script = format!("x = read_table(\"a.csv\")\n1\n{write}");
    std::fs::write(dir.join("s.r8"), script).expect("a script");
    for (signal, status) in [("-INT", 130), ("-TERM", 143)] {
        let mut child = Command::new(env!("CARGO_BIN_EXE_r8"))
            .arg("s.r8")
            .current_dir(&dir)
            .stdout(Stdio::piped())
            .spawn()
            .expect("the binary");
        let mut first = [0; 2];
        let out = child.stdout.as_mut().expect("a pipe");
        out.read_exact(&mut first).expect("the first value");
        let kill = Command::new("kill")
            .args([signal, &child.id().to_string()])
            .status();
        assert!(kill.expect("kill").success());
        assert_eq!(child.wait().expect("a status").code(), Some(status));
        let names = std::fs::read_dir(&dir).expect("the directory");
        let left = names.filter(|n| {
            let name = n.as_ref().expect("a name").file_name();
            name.to_string_lossy().ends_with(".tmp")
        });
        assert_eq!(left.count(), 0, "{signal}");
    }
    std::fs::remove_dir_all(&dir).expect("the directory");
}

/// The language server frames each message by its length, and writes nothing else.
#[test]
fn the_language_server_speaks_over_its_streams() {
    let frame = |m: &str| format!("Content-Length: {}\r\n\r\n{m}", m.len());
    let input = [
        r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#,
        r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#,
        r#"{"jsonrpc":"2.0","id":2,"method":"shutdown"}"#,
        r#"{"jsonrpc":"2.0","method":"exit"}"#,
    ];
    let whole = r8(&["lsp"], &input.map(frame).concat());
    let told = text(&whole.stdout);
    assert!(told.starts_with("Content-Length: "), "{told}");
    assert!(
        told.ends_with(r#"{"jsonrpc":"2.0","id":2,"result":null}"#),
        "{told}"
    );
    assert_eq!((text(&whole.stderr), whole.status.code()), ("", Some(0)));
    // An editor that ends without a word.
    let cut = r8(&["lsp"], &frame(input[0]));
    assert_eq!((text(&cut.stderr), cut.status.code()), ("", Some(1)));
}
