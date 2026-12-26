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
    // A string of r8 reads the `\` of a path of Windows as an escape.
    let file = path.to_str().expect("a path").replace('\\', "/");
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

/// `r8 format` writes the files that change, and `--check` none.
#[test]
fn a_file_is_formatted_in_place() {
    let place = std::env::temp_dir().join(format!("r8-format-{}", std::process::id()));
    std::fs::create_dir_all(&place).expect("a directory");
    let file = |name: &str, text: &str| {
        let path = place.join(name).to_str().expect("a path").to_string();
        std::fs::write(&path, text).expect("a file");
        path
    };
    let typed = "\u{feff}a=1 # one\r\nb = 2\r\n";
    let (long, spaced) = (file("a.r8", typed), file("b.r8", "a = 1\n\n\n"));
    let (same, wrong) = (file("c.r8", "a = 1\n"), file("d.r8", "a=1\nb = = 2\n"));
    let read = |path: &str| std::fs::read_to_string(path).expect("a file");

    let out = r8(&["format", "--check", &long, &spaced, &same], "");
    let told = format!(
        "{long}: 1 statement would change\n{spaced}: the lines between the statements would \
         change\n{same}: no change\n"
    );
    assert_eq!((text(&out.stdout), out.status.code()), (&*told, Some(1)));
    assert_eq!(read(&long), typed);

    let out = r8(&["format", &long, &wrong, &spaced], "");
    assert_eq!(out.status.code(), Some(2));
    assert_eq!(
        text(&out.stdout),
        told.replace("would change", "changed")
            .replace(&format!("{same}: no change\n"), "")
    );
    let sentence = format!("{wrong} was not formatted: r8 cannot read it.\nThe text must go on");
    assert!(
        text(&out.stderr).starts_with(&sentence),
        "{}",
        text(&out.stderr)
    );
    assert_eq!(read(&long), "\u{feff}a = 1  # one\r\nb = 2\r\n");
    assert_eq!(
        (read(&spaced), read(&wrong)),
        ("a = 1\n".into(), "a=1\nb = = 2\n".into())
    );

    let out = r8(&["format", &long], "");
    assert_eq!(
        (text(&out.stdout), out.status.code()),
        (&*format!("{long}: no change\n"), Some(0))
    );
    for wrong in [
        &["format"][..],
        &["format", "--check"],
        &["format", "--all", &long],
    ] {
        assert_eq!(r8(wrong, "").status.code(), Some(2), "{wrong:?}");
    }
    std::fs::remove_dir_all(&place).expect("the directory");
}

/// `r8 lint` prints the errors and the warnings at the lines of the file.
#[test]
fn a_file_is_checked_without_a_run() {
    let place = std::env::temp_dir().join(format!("r8-lint-{}", std::process::id()));
    std::fs::create_dir_all(&place).expect("a directory");
    let file = |name: &str, text: &str| {
        let path = place.join(name).to_str().expect("a path").to_string();
        std::fs::write(&path, text).expect("a file");
        path
    };
    let script =
        "\u{feff}labs = read_table(\"no.csv\")\nage = 65\nlabs |>\n  filter(age > age)\ncutof\n";
    let (wrong, right) = (file("a.r8", script), file("b.r8", "a = 1\na\n"));
    let out = r8(&["lint", &wrong, &right], "");
    let told = format!(
        "{wrong}: 1 error and 1 warning\n\
         `age > age` compares `age` with itself. [operands_equal]\n    \
         4 |   filter(age > age)\n      \
         |          ^^^^^^^^^\n  \
         Suggestion: filter(age > @age)\n\
         `cutof` must name a value that the file defines above this line. [session_value_unknown]\n    \
         5 | cutof\n      \
         | ^^^^^\n"
    );
    let (found, end) = text(&out.stdout).split_at(told.len());
    assert_eq!((found, out.status.code()), (&*told, Some(1)));
    assert!(end.ends_with(&format!("{right}: no warning\n")), "{end}");
    assert_eq!(r8(&["lint", &right], "").status.code(), Some(0));
    assert_eq!(r8(&["lint", "no-such-file.r8"], "").status.code(), Some(2));
    assert_eq!(r8(&["lint"], "").status.code(), Some(2));
    std::fs::remove_dir_all(&place).expect("the directory");
}
