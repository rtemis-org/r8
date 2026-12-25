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
    let out = r8(&[], "a = 1\na\n");
    assert_eq!((text(&out.stdout), text(&out.stderr)), ("1\n", ""));
    assert_eq!(out.status.code(), Some(0));
}

#[test]
fn a_failure_ends_a_file_with_status_1() {
    let file = std::env::temp_dir().join(format!("r8-binary-{}.r8", std::process::id()));
    std::fs::write(&file, "1\nb\n2\n").expect("a file");
    let out = r8(&[file.to_str().expect("a path")], "");
    std::fs::remove_file(&file).expect("the file");
    assert_eq!((text(&out.stdout), out.status.code()), ("1\n", Some(1)));
    assert!(text(&out.stderr).starts_with("`b` must name a value"));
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
