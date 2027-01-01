//! The binary `r8` over a file and over its standard input.

use std::io::Write;
use std::process::{Command, Output, Stdio};

fn r8(arguments: &[&str], input: &str) -> Output {
    given(
        Command::new(env!("CARGO_BIN_EXE_r8")).args(arguments),
        input,
    )
}

/// What `program` gives for `input`.
fn given(program: &mut Command, input: &str) -> Output {
    let mut child = program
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

/// A table that is printed where no terminal is takes 80 characters, and starts no program
/// to learn it.
#[cfg(unix)]
#[test]
fn a_table_without_a_terminal_starts_no_program() {
    use std::os::unix::fs::PermissionsExt;
    let directory = std::env::temp_dir().join(format!("r8-width-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let (program, started) = (directory.join("tput"), directory.join("started"));
    let script = format!("#!/bin/sh\necho 40 >> '{}'\necho 40\n", started.display());
    std::fs::write(&program, script).expect("a program");
    let mode = std::fs::Permissions::from_mode(0o700);
    std::fs::set_permissions(&program, mode).expect("a program");
    std::fs::write(directory.join("labs.csv"), "id\n1\n").expect("a file");
    let mut r8 = Command::new(env!("CARGO_BIN_EXE_r8"));
    r8.current_dir(&directory).env("PATH", &directory);
    let out = given(&mut r8, "read_table(\"labs.csv\")\n");
    assert!(text(&out.stdout).contains("1 row"), "{}", text(&out.stderr));
    assert!(!started.exists());
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// A path that begins with `~` counts from the user's home directory, and a relative one from
/// the working directory.
#[cfg(unix)]
#[test]
fn a_file_is_found_from_the_home_directory() {
    let directory = std::env::temp_dir().join(format!("r8-home-{}", std::process::id()));
    std::fs::create_dir_all(directory.join("home/runs")).expect("a directory");
    std::fs::write(directory.join("home/runs/s1.txt"), "ACGT").expect("a file");
    std::fs::write(directory.join("s2.txt"), "ACGTA").expect("a file");
    let mut r8 = Command::new(env!("CARGO_BIN_EXE_r8"));
    r8.current_dir(&directory)
        .env("HOME", directory.join("home"))
        .env("R8_DATA_DIR", directory.join("data"));
    let lines = "File(\"~/runs/s1.txt\")\nDirectory(\"~/runs\")\nFile(\"s2.txt\")\n";
    let out = given(&mut r8, lines);
    assert_eq!(
        (text(&out.stdout), text(&out.stderr)),
        (
            "File s1.txt (4 B)\nDirectory runs (1 file, 4 B)\nFile s2.txt (5 B)\n",
            ""
        )
    );
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// The arguments of a script stand after its file, and the options of r8 before it.
#[test]
fn a_script_takes_its_arguments_after_the_file() {
    let directory = std::env::temp_dir().join(format!("r8-arguments-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let file = directory.join("study.r8");
    std::fs::write(
        &file,
        "args { cutoff: double, site: string = \"a\" }\ncutoff\nsite",
    )
    .expect("a script");
    let file = file.to_str().expect("a path");
    let out = r8(&[file, "--site=New York", "--cutoff=50"], "");
    assert_eq!(
        (text(&out.stdout), text(&out.stderr)),
        ("50.0\n\"New York\"\n", "")
    );
    let out = r8(&["--allow-changed", file, "--cutoff=1"], "");
    assert!(out.status.success(), "{}", text(&out.stderr));
    let out = r8(&[file, "--site=a", "--sites=b"], "");
    assert_eq!((out.status.code(), text(&out.stdout)), (Some(2), ""));
    for stated in ["`--sites` must be", "`--cutoff` must be given"] {
        assert!(text(&out.stderr).contains(stated), "{}", text(&out.stderr));
    }
    // The help runs nothing, also beside a wrong argument.
    for arguments in [&[file, "--help"][..], &[file, "--sites=b", "--help"]] {
        let out = r8(arguments, "");
        assert_eq!((out.status.code(), text(&out.stderr)), (Some(0), ""));
        let help = text(&out.stdout);
        assert!(help.starts_with("Usage: r8 "), "{help}");
        assert!(help.contains(" --cutoff=VALUE [--NAME=VALUE]..."), "{help}");
        assert!(help.contains("  --site: string = \"a\"\n"), "{help}");
    }
    let wrong = directory.join("wrong.r8");
    std::fs::write(&wrong, "args { since: date }").expect("a script");
    let out = r8(&[wrong.to_str().expect("a path"), "--help"], "");
    assert_eq!((out.status.code(), text(&out.stdout)), (Some(1), ""));
    assert!(
        text(&out.stderr).contains("`since` must be"),
        "{}",
        text(&out.stderr)
    );
    // The standard input is a script without a command, which takes the defaults.
    let out = r8(&[], "args { a: integer = 3 }\na");
    assert_eq!(text(&out.stdout), "3\n");
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// A script that differs from its record runs from a pipe only under `--allow-changed`.
#[test]
fn a_changed_script_needs_an_answer_or_the_option() {
    let directory = std::env::temp_dir().join(format!("r8-changed-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let run = |arguments: &[&str], input: &str| {
        let mut r8 = Command::new(env!("CARGO_BIN_EXE_r8"));
        r8.args(arguments).current_dir(&directory);
        r8.env("R8_DATA_DIR", directory.join("data"));
        given(&mut r8, input)
    };
    let script = directory.join("clean.r8");
    let write = |text: &str| std::fs::write(&script, text).expect("a file");
    write("1\n");
    assert_eq!(
        text(&run(&["clean.r8"], "").stdout),
        "1\n",
        "without a record"
    );
    let hash = |bytes: &[u8]| rtemis_r8::identity::hex(&rtemis_r8::canonical::sha256(bytes));
    let path = std::fs::canonicalize(&script).expect("a path");
    let records = directory.join("data/scripts");
    std::fs::create_dir_all(&records).expect("a directory");
    let record = format!("sha256 {}\npath \"clean.r8\"\n\n1\n", hash(b"1\n"));
    let place = records.join(hash(path.as_os_str().as_encoded_bytes()));
    std::fs::write(&place, &record).expect("a record");
    write("# one\n1\n");
    assert_eq!(text(&run(&["clean.r8"], "").stderr), "", "a comment");
    write("2\n");
    let changed = "clean.r8 has changed since `:hash` was last run: 1 statement differs.";
    let refused = run(&["clean.r8"], "yes\n");
    assert_eq!(
        (text(&refused.stdout), refused.status.code()),
        ("", Some(2))
    );
    let told = text(&refused.stderr);
    assert!(
        told.starts_with(&format!(
            "{changed} r8 ran no statement of it. [script_changed]\n"
        )),
        "{told}"
    );
    assert!(
        told.ends_with("run `r8 --allow-changed clean.r8`\n"),
        "{told}"
    );
    let ran = run(&["--allow-changed", "clean.r8"], "");
    assert_eq!((text(&ran.stdout), ran.status.code()), ("2\n", Some(0)));
    assert!(text(&ran.stderr).starts_with(&format!("{changed}\n")));
    // The option records nothing.
    assert_eq!(std::fs::read_to_string(&place).expect("a record"), record);
    std::fs::remove_dir_all(&directory).expect("the directory");
    for wrong in [&["--allow-changed"][..], &["--allow-changed", "lint"]] {
        assert_eq!(r8(wrong, "").status.code(), Some(2), "{wrong:?}");
    }
}

/// No function of tables reads the zone of the user: a clock time without a zone stays one, and
/// the zone of an instant comes from the call or the text alone. So two users in two zones get
/// one table, and the key of a step need not state the zone.
#[cfg(unix)]
#[test]
fn a_table_does_not_depend_on_the_zone_of_the_user() {
    let directory = std::env::temp_dir().join(format!("r8-zones-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let cells = "id,at,sent\n1,2026-03-08 02:30,2026-03-08 02:30Z\n2,2026-07-01 23:30,2026-07-01 23:30+02:00\n";
    std::fs::write(directory.join("visits.csv"), cells).expect("a file");
    let script = r#"
workflow late(a: File) -> File {
  visits = read_table(a)
  added = set(visits, {
    civil: parse_civil_datetime("2026-03-08 02:30"),
    instant: parse_instant("2026-03-08 02:30Z"),
    in_oslo: parse_instant("2026-07-01 23:30", time_zone = "Europe/Oslo")
  })
  after = filter(added, at >= civil && sent >= instant)
  write_table(after, output_file("late.csv"), descriptor = true)
}
x = late(File("visits.csv"))
"#;
    let run = |zone: &str| {
        let mut r8 = Command::new(env!("CARGO_BIN_EXE_r8"));
        r8.current_dir(&directory).env("TZ", zone);
        r8.env("R8_DATA_DIR", directory.join("data"));
        let runs = directory.join(zone.rsplit('/').next().expect("a name"));
        r8.arg("--runs-dir").arg(&runs);
        let out = given(&mut r8, script);
        assert_eq!(out.status.code(), Some(0), "{}", text(&out.stderr));
        let folders = std::fs::read_dir(&runs).expect("a run");
        let paths = folders.map(|e| e.expect("a folder").path().join("04-result/work/late.csv"));
        let path = paths.into_iter().find(|p| p.exists()).expect("a file");
        let descriptor = std::fs::read(path.with_extension("csv.r8h")).expect("a descriptor");
        (std::fs::read_to_string(path).expect("a table"), descriptor)
    };
    let own = run("America/New_York");
    assert_eq!(own.0.lines().count(), 3, "{}", own.0);
    assert_eq!(run("Asia/Tokyo"), own);
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// The programs of a workflow start only after an answer or under `--allow-programs`, and the
/// options stand in any order before the file.
#[cfg(unix)]
#[test]
fn a_script_that_starts_programs_needs_an_answer_or_the_option() {
    let directory = std::env::temp_dir().join(format!("r8-asked-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let script = r#"1
workflow sorted(reads: File) -> File { program("sort", [reads], stdout = output_file("s.txt")) }
sorted(File("reads.r8"))
"#;
    std::fs::write(directory.join("reads.r8"), script).expect("a file");
    let run = |arguments: &[&str], input: &str| {
        let mut r8 = Command::new(env!("CARGO_BIN_EXE_r8"));
        r8.args(arguments).current_dir(&directory);
        r8.env("R8_DATA_DIR", directory.join("data"));
        given(&mut r8, input)
    };
    let hint = "or allow them for this run alone with";
    for (arguments, input, end) in [
        (&["reads.r8"][..], "yes\n", "`r8 --allow-programs reads.r8`"),
        (&[], script, "the option `--allow-programs`"),
    ] {
        let refused = run(arguments, input);
        assert_eq!(
            (text(&refused.stdout), refused.status.code()),
            ("", Some(2))
        );
        let told = text(&refused.stderr);
        let first = "`sorted` starts 1 program that you have not allowed. [programs_not_allowed]\n";
        assert!(told.starts_with(first), "{told}");
        assert!(told.ends_with(&format!("{hint} {end}\n")), "{told}");
    }
    for arguments in [
        &["--allow-programs", "reads.r8"][..],
        &[
            "--runs-dir",
            "runs",
            "--allow-programs",
            "--allow-changed",
            "-q",
            "reads.r8",
        ],
        &[
            "--allow-changed",
            "--quiet",
            "--allow-programs",
            "--runs-dir",
            "runs",
            "reads.r8",
        ],
    ] {
        let ran = run(arguments, "");
        assert_eq!(text(&ran.stdout).lines().next(), Some("1"), "{arguments:?}");
        assert!(!text(&ran.stderr).contains("programs_not_allowed"));
    }
    assert!(!directory.join("data/programs").exists(), "an answer");
    for wrong in [
        &["--allow-programs", "lint", "reads.r8"][..],
        &["--runs-dir"],
        &["--runs-dir", "", "reads.r8"],
        &["--runs-dir", "runs", "lsp"],
    ] {
        let refused = run(wrong, "");
        assert_eq!(refused.status.code(), Some(2), "{wrong:?}");
        assert!(text(&refused.stderr).starts_with("Usage: "), "{wrong:?}");
    }
    let refused = run(&["reads.r8", "--allow-programs"], "");
    assert_eq!(refused.status.code(), Some(2));
    let stated = "`--allow-programs` must stand before the file";
    assert!(
        text(&refused.stderr).starts_with(stated),
        "{}",
        text(&refused.stderr)
    );
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// A later run takes the result of an equal step. Where the program has changed, r8 needs an
/// answer or an option, and `--rerun-all` asks nothing.
#[cfg(unix)]
#[test]
fn a_script_runs_a_step_again_by_an_option() {
    use std::os::unix::fs::PermissionsExt;
    let directory = std::env::temp_dir().join(format!("r8-again-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let tool = directory.join("r8made");
    let write_tool = |word: &str| {
        std::fs::write(&tool, format!("#!/bin/sh\necho {word}\n")).expect("a program");
        let mode = std::fs::Permissions::from_mode(0o755);
        std::fs::set_permissions(&tool, mode).expect("a program");
    };
    let script = "1\nworkflow made() -> File { program(\"r8made\", [], stdout = output_file(\"s.txt\")) }\nmade()\n";
    std::fs::write(directory.join("a.r8"), script).expect("a file");
    let run = |options: &[&str]| {
        let mut r8 = Command::new(env!("CARGO_BIN_EXE_r8"));
        r8.arg("--allow-programs").args(options).arg("a.r8");
        r8.current_dir(&directory);
        r8.env("R8_DATA_DIR", directory.join("data"));
        r8.env("PATH", format!("{}:/usr/bin:/bin", directory.display()));
        let ran = given(&mut r8, "");
        (ran.status.code(), text(&ran.stderr).to_string())
    };
    let is_reused = |told: &str| told.contains("not started again, since r8 has its result");
    write_tool("one");
    assert!(run(&[]).1.contains("completed in "));
    let (code, told) = run(&[]);
    assert!(code == Some(0) && is_reused(&told), "{told}");
    let (code, told) = run(&["--rerun-all"]);
    assert!(code == Some(0) && !is_reused(&told), "{told}");

    write_tool("two");
    let (code, told) = run(&[]);
    assert_eq!(code, Some(2), "{told}");
    assert!(told.contains("[programs_changed]"), "{told}");
    assert!(told.contains("`r8 --on-code-change=rerun a.r8`"), "{told}");
    let (code, told) = run(&["--on-code-change=keep"]);
    assert_eq!(code, Some(0), "{told}");
    let kept = "not started again, although its program `r8made` changed; its result is from";
    assert!(told.contains(kept), "{told}");
    let (code, told) = run(&["--on-code-change=rerun"]);
    assert_eq!(code, Some(0), "{told}");
    assert!(told.contains("runs again, since its program "), "{told}");
    assert!(is_reused(&run(&[]).1));

    std::fs::remove_dir_all(&directory).expect("the directory");
    for wrong in [
        &["--on-code-change=no", "a.r8"][..],
        &["--on-code-change", "keep", "a.r8"],
        &["--rerun-all", "lint", "a.r8"],
    ] {
        assert!(
            text(&r8(wrong, "").stderr).starts_with("Usage: "),
            "{wrong:?}"
        );
    }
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
    // An editor's byte-order mark is no part of the text, and the block prints nothing.
    let out = r8(&[], "\u{feff}metadata {title: \"Labs\"}\na = 1\na\n");
    assert_eq!((text(&out.stdout), text(&out.stderr)), ("1\n", ""));
    assert_eq!(out.status.code(), Some(0));
}

#[test]
fn a_failure_ends_a_file_with_status_1() {
    let file = std::env::temp_dir().join(format!("r8-binary-{}.r8", std::process::id()));
    // A file states its own values, and every form of a name reads them.
    for (line, name) in [("b", "b"), ("2 * b", "b"), ("b |> filter(x)", "b")] {
        std::fs::write(&file, format!("1\n{line}\n2\n")).expect("a file");
        let out = r8(&[file.to_str().expect("a path")], "");
        assert_eq!((text(&out.stdout), out.status.code()), ("1\n", Some(1)));
        let told = format!("`{name}` must name a value that a line above defines.");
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
    assert!(text(&out.stderr).starts_with("Usage: r8 [OPTION]... [FILE [--NAME=VALUE]...]"));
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

/// Ctrl-C ends the program that a workflow runs, and with it the script, by the signal's status.
#[cfg(unix)]
#[test]
fn a_signal_ends_the_program_of_a_workflow() {
    let directory = std::env::temp_dir().join(format!("r8-stopped-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let script = r#"workflow slow() -> File {
  program("sh", ["-c", "echo started > ../../../started; exec sleep 60"], stdout = output_file("s"))
}
slow()
"#;
    std::fs::write(directory.join("s.r8"), script).expect("a script");
    let child = Command::new(env!("CARGO_BIN_EXE_r8"))
        .args(["--allow-programs", "s.r8"])
        .current_dir(&directory)
        .env("R8_DATA_DIR", directory.join("data"))
        .stderr(Stdio::piped())
        .spawn()
        .expect("the binary");
    let start = std::time::Instant::now();
    // The program runs in `r8_runs/<run>/<step>/work`.
    let started = directory.join("r8_runs").join("started");
    while !started.exists() && start.elapsed().as_secs() < 20 {
        std::thread::sleep(std::time::Duration::from_millis(20));
    }
    let kill = Command::new("kill")
        .args(["-INT", &child.id().to_string()])
        .status();
    assert!(kill.expect("kill").success());
    let ended = child.wait_with_output().expect("an end");
    let told = text(&ended.stderr);
    assert!(told.contains("[step_stopped]"), "{told}");
    assert_eq!(ended.status.code(), Some(130));
    assert!(start.elapsed().as_secs() < 50, "{told}");
    std::fs::remove_dir_all(&directory).expect("the directory");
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

/// The program that an editor starts for the tab of one file reads it, and again once it has
/// changed, and ends with its input.
#[test]
fn a_tab_has_the_table_of_its_file() {
    use lsp_server::{Message, Request};
    use serde_json::{Value as Json, json};

    let place = std::env::temp_dir().join(format!("r8-tab-of-file-{}", std::process::id()));
    std::fs::create_dir_all(place.join("data")).expect("a directory");
    let file = place.join("data/2024.csv");
    std::fs::write(&file, "id,crp\na,4\nb,\nc,18\n").expect("a file");
    let mut child = Command::new(env!("CARGO_BIN_EXE_r8"))
        .args(["table-server", "data/2024.csv"])
        .current_dir(&place)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .expect("the binary");
    let mut keys = child.stdin.take().expect("a pipe");
    let mut out = std::io::BufReader::new(child.stdout.take().expect("a pipe"));
    // The answer to a question, and the notification after an arrangement.
    let mut ask = |method: &str, params: Json| {
        let asked = Request::new(1.into(), method.to_string(), params);
        Message::Request(asked)
            .write(&mut keys)
            .expect("a question");
        let mut told = Json::Null;
        let mut answer = None;
        while answer.is_none() || (method == "r8/arrange" && told.is_null()) {
            match Message::read(&mut out).expect("a message") {
                Some(Message::Notification(n)) => told = n.params,
                Some(Message::Response(r)) => answer = r.response_result.ok(),
                other => panic!("an answer, not {other:?}"),
            }
        }
        if told.is_null() {
            answer.expect("an answer")
        } else {
            told
        }
    };
    let read = ask("r8/read", Json::Null);
    let statement = "table_2024 = read_table(\"data/2024.csv\")";
    assert_eq!(
        read,
        json!({"output": 1, "message": "", "statement": statement})
    );
    let page = |output: u64| json!({"output": output, "rows": [0, 9], "columns": [0, 9]});
    let shown = ask("r8/page", page(1));
    assert_eq!(shown["columns"][1]["cells"], json!(["4", null, "18"]));
    let by = json!([{"name": "crp", "descending": true}]);
    let asked = json!({"output": 1, "request": 1, "condition": "crp > 1", "by": by});
    let told = ask("r8/arrange", asked);
    assert_eq!((&told["rows"], &told["undecided"]), (&json!(2), &json!(1)));
    let sorted = "table_2024 |>\n  filter(crp > 1 ?? false) |>\n  sort(crp, descending = crp)";
    assert_eq!(told["statement"], sorted);

    // A file that is half written leaves the table of the last read.
    std::fs::write(&file, "id,age\na,4,").expect("a file");
    let refused = ask("r8/read", Json::Null);
    assert_eq!(refused["output"], Json::Null);
    let message = refused["message"].as_str().expect("a message");
    assert!(
        message.starts_with("`data/2024.csv` has 1 line"),
        "{message}"
    );
    assert_eq!(ask("r8/page", page(1))["numbers"], json!([3, 1]));
    std::fs::write(&file, "id,age\na,4\n").expect("a file");
    assert_eq!(ask("r8/read", Json::Null)["output"], 2);
    let asked = json!({
        "output": 2, "request": 2, "condition": "crp > 1", "by": by, "is_new": true,
    });
    let told = ask("r8/arrange", asked);
    assert_eq!(
        json!([
            told["rows"],
            told["condition"],
            told["by"],
            told["statement"]
        ]),
        json!([1, null, [], null])
    );
    let message = told["message"].as_str().expect("a message");
    assert!(
        message.starts_with("The sort by `crp` was turned off"),
        "{message}"
    );
    assert!(message.contains("\nThe filter was turned off"), "{message}");

    drop(keys);
    assert!(child.wait().expect("a status").success());
    std::fs::remove_dir_all(&place).expect("the directory");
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

/// `r8 convert` writes the table of a file to another one and says what it did.
#[test]
fn a_file_is_converted() {
    let place = std::env::temp_dir().join(format!("r8-convert-{}", std::process::id()));
    std::fs::create_dir_all(&place).expect("a directory");
    std::fs::write(place.join("labs.csv"), "id,crp\n1,2.5\n2,NA\n").expect("a file");
    let convert = |arguments: &[&str]| {
        let mut program = Command::new(env!("CARGO_BIN_EXE_r8"));
        let out = given(
            program.arg("convert").args(arguments).current_dir(&place),
            "",
        );
        let texts = [&out.stdout, &out.stderr].map(|t| text(t).to_string());
        (out.status.code(), texts)
    };
    let names = || {
        let entries = std::fs::read_dir(&place).expect("the directory");
        let name = |e: std::io::Result<std::fs::DirEntry>| e.expect("a name").file_name();
        let mut names: Vec<_> = entries.map(name).collect();
        names.sort();
        names
    };

    // One file gives a `.r8d` file beside it.
    let (status, [out, _]) = convert(&["labs.csv"]);
    assert_eq!(status, Some(0), "{out}");
    assert!(
        out.starts_with("labs.csv (18 B) to labs.r8d (")
            && out.contains("): 2 rows × 2 columns in "),
        "{out}"
    );
    assert!(
        out.contains(" to read, ") && out.ends_with(" to write)\n"),
        "{out}"
    );

    // A file that exists stays without the option.
    let written = std::fs::read(place.join("labs.r8d")).expect("a file");
    let (status, [out, refused]) = convert(&["labs.csv", "labs.r8d"]);
    assert_eq!((status, &*out), (Some(1), ""));
    assert!(refused.contains("`--overwrite`"), "{refused}");
    assert_eq!(
        std::fs::read(place.join("labs.r8d")).expect("a file"),
        written
    );
    assert_eq!(convert(&["labs.csv", "labs.r8d", "--overwrite"]).0, Some(0));

    // Each other format, and back to the same cells.
    for to in ["b.parquet", "b.tsv"] {
        assert_eq!(convert(&["labs.r8d", to]).0, Some(0), "{to}");
    }
    assert_eq!(convert(&["b.parquet", "c.csv"]).0, Some(0));
    let cells = std::fs::read_to_string(place.join("c.csv")).expect("a file");
    assert!(cells.starts_with("id,crp\n1,2.5\n2,"), "{cells}");

    let (_, [_, refused]) = convert(&["labs.csv", "d.xlsx"]);
    assert_eq!(
        refused,
        "The name of `d.xlsx` must end in .r8d, .csv, .tsv, or .parquet. [format_unknown]\n"
    );

    // A refusal comes before the read, writes nothing, and shows no statement.
    let before = names();
    for (arguments, code) in [
        (&["no.csv", "d.xlsx"][..], "[format_unknown]"),
        (&["no.csv", "d.csv.gz"], "[delimited_compressed]"),
        (&["no.csv"], "[file_missing]"),
        (
            &["labs.csv", "./labs.csv", "--overwrite"],
            "[file_not_written]",
        ),
        (&["labs.csv", "no/d.r8d"], "[file_not_written]"),
    ] {
        let (status, [out, refused]) = convert(arguments);
        assert_eq!((status, &*out), (Some(1), ""), "{arguments:?}");
        assert!(refused.contains(code), "{refused}");
        assert!(
            !refused.contains("|>") && !refused.contains("^^"),
            "{refused}"
        );
    }
    assert_eq!(names(), before);
    for wrong in [&[][..], &["a.csv", "b.csv", "c.csv"], &["--all", "a.csv"]] {
        assert_eq!(convert(wrong).0, Some(2), "{wrong:?}");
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
         `cutof` must name a value that a line above defines. [session_value_unknown]\n    \
         5 | cutof\n      \
         | ^^^^^\n"
    );
    let (found, end) = text(&out.stdout).split_at(told.len());
    assert_eq!((found, out.status.code()), (&*told, Some(1)));
    assert!(end.ends_with(&format!("{right}: no warning\n")), "{end}");
    assert_eq!(r8(&["lint", &right], "").status.code(), Some(0));
    // A statement in prose may be an example, so the file passes.
    let prose = file("c.r8", "\"\"\"\nlabs = f(1)\n\"\"\"\na = 1\n");
    let out = r8(&["lint", &prose], "");
    let told = format!(
        "{prose}: 1 warning\n\
         `labs = f(1)` stands between two lines of `\"\"\"`, so r8 does not run it. \
         [statement_in_prose]\n    \
         2 | labs = f(1)\n      \
         | ^^^^^^^^^^^\n  \
         Suggestion: to run it, move it below the passage\n"
    );
    assert_eq!((text(&out.stdout), out.status.code()), (&*told, Some(0)));
    assert_eq!(r8(&["lint", "no-such-file.r8"], "").status.code(), Some(2));
    assert_eq!(r8(&["lint"], "").status.code(), Some(2));
    std::fs::remove_dir_all(&place).expect("the directory");
}
