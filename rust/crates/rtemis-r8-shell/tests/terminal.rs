//! The binary `r8` at a terminal, a pseudo-terminal that the program `script`
//! opens.

#![cfg(unix)]

use std::io::{Read, Write};
use std::process::{Child, Command, Stdio};
use std::sync::mpsc::{Receiver, channel};
use std::time::{Duration, Instant};

/// A running `r8` whose keys are written and whose screen is read here.
struct Screen {
    child: Child,
    keys: std::process::ChildStdin,
    parts: Receiver<Vec<u8>>,
    shown: String,
}

impl Screen {
    /// `r8` in `directory`, at a terminal of `width` characters.
    /// The terminal is `dumb`, whose lines r8 reads without the editor.
    fn new(directory: &std::path::Path, width: usize) -> Screen {
        Screen::of("dumb", "", directory, width)
    }

    /// `r8` with `options`, at a terminal of the kind `term`.
    fn of(term: &str, options: &str, directory: &std::path::Path, width: usize) -> Screen {
        let r8 = env!("CARGO_BIN_EXE_r8");
        let line = format!("stty cols {width} && exec '{r8}' {options}");
        let mut script = Command::new("script");
        match cfg!(target_os = "macos") {
            true => script.args(["-q", "/dev/null", "sh", "-c", &line]),
            false => script.args(["-qec", &line, "/dev/null"]),
        };
        script.env("TERM", term).current_dir(directory);
        let pipes = script.stdin(Stdio::piped()).stdout(Stdio::piped());
        let mut child = pipes.spawn().expect("the program script");
        let mut out = child.stdout.take().expect("a pipe");
        let (send, parts) = channel();
        std::thread::spawn(move || {
            let mut part = [0; 4096];
            while let Ok(n @ 1..) = out.read(&mut part) {
                if send.send(part[..n].to_vec()).is_err() {
                    return;
                }
            }
        });
        Screen {
            keys: child.stdin.take().expect("a pipe"),
            child,
            parts,
            shown: String::new(),
        }
    }

    fn press(&mut self, keys: &str) {
        self.keys.write_all(keys.as_bytes()).expect("the keys");
        self.keys.flush().expect("the keys");
    }

    /// Reads until the screen shows `text` after what an earlier call read, and
    /// gives what stands before it.
    fn wait_for(&mut self, text: &str) -> String {
        let end = Instant::now() + Duration::from_secs(60);
        loop {
            if let Some(i) = self.shown.find(text) {
                let before = self.shown[..i].to_string();
                self.shown.drain(..i + text.len());
                return before;
            }
            let left = end.saturating_duration_since(Instant::now());
            let part = self.parts.recv_timeout(left);
            let part = part.unwrap_or_else(|_| panic!("no {text:?} in {:?}", self.shown));
            let part = String::from_utf8_lossy(&part);
            // The editor asks the terminal for the place of the cursor.
            for _ in part.matches("\u{1b}[6n") {
                self.press("\u{1b}[1;1R");
            }
            self.shown += &part;
        }
    }
}

impl Drop for Screen {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// Ctrl-C, pressed while a statement runs over a large table, ends the statement
/// alone: its name is not bound, and the session keeps its values.
#[test]
fn ctrl_c_ends_a_statement_and_no_session() {
    let directory = std::env::temp_dir().join(format!("r8-terminal-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let rows = (0..4_000).map(|i| format!("1,{}\n", i * 7_919 % 4_001));
    let text = std::iter::once("k,x\n".to_string()).chain(rows);
    std::fs::write(directory.join("x.csv"), text.collect::<String>()).expect("a file");
    let mut screen = Screen::new(&directory, 80);
    screen.wait_for("r8> ");
    screen.press("x = read_table(\"x.csv\")\n");
    screen.wait_for("x: 4,000 rows, 2 columns");
    screen.wait_for("r8> ");
    // Every row with every row, 16 million, and then their order.
    screen.press("pairs = x |> join(x, by = [\"k\"], relationship = \"many_to_many\", suffix_y = \"_y\") |> sort([\"x\"])\n");
    screen.wait_for("sort([\"x\"])");
    std::thread::sleep(Duration::from_millis(300));
    let pressed = Instant::now();
    screen.press("\u{3}");
    screen.wait_for("The statement was stopped by Ctrl-C and bound no name.");
    assert!(pressed.elapsed() < Duration::from_secs(10));
    screen.wait_for("r8> ");
    screen.press("pairs\n");
    screen.wait_for("`pairs` must name a value that the session holds.");
    screen.press("x |> summarize({n: n()})\n");
    screen.wait_for("4000");
    screen.press(":quit\n");
    drop(screen);
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// A table takes the width of the terminal: a wide one shows every column, and a
/// narrow one breaks no line.
#[test]
fn a_table_takes_the_width_of_the_terminal() {
    let directory = std::env::temp_dir().join(format!("r8-width-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let names: Vec<_> = (1..=12).map(|i| format!("measure_{i}")).collect();
    let text = format!("{}\n{}\n", names.join(","), ["1"; 12].join(","));
    std::fs::write(directory.join("x.csv"), text).expect("a file");
    for (width, whole) in [(200, true), (40, false)] {
        let mut screen = Screen::new(&directory, width);
        screen.wait_for("r8> ");
        screen.press("read_table(\"x.csv\")\n");
        screen.wait_for("12 columns");
        let table = screen.wait_for("r8> ");
        assert_eq!(table.contains("measure_12"), whole, "{table}");
        let widest = table.lines().map(|l| l.trim_end().chars().count()).max();
        assert!(widest.is_some_and(|w| w <= width), "{table}");
        screen.press(":quit\n");
    }
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// The prompt begins with the logo and the versions, but where `--quiet` or a
/// terminal that shows no more than lines leaves them out.
#[test]
fn a_prompt_begins_with_the_logo() {
    let directory = std::env::temp_dir();
    let mut screen = Screen::of("xterm", "", &directory, 100);
    let logo = screen.wait_for("https://r8.rtemis.org");
    assert!(
        logo.contains('⣿') && logo.contains("the r8 shell"),
        "{logo}"
    );
    let mut screen = Screen::of("xterm", "", &directory, 60);
    let text = screen.wait_for("https://r8.rtemis.org");
    assert!(!text.contains('⣿'), "{text}");
    for (term, options) in [("xterm", "--quiet"), ("xterm", "-q"), ("dumb", "")] {
        let mut screen = Screen::of(term, options, &directory, 100);
        let first = match term {
            "dumb" => screen.wait_for("r8> "),
            // The editor's first act, before its prompt.
            _ => screen.wait_for("\u{1b}["),
        };
        assert!(!first.contains("rtemis"), "{first}");
    }
}

/// `;` at an empty line goes to the system's shell at the key press, whose
/// commands have the terminal, and Backspace at an empty line goes back. Each of
/// the two recalls its own lines.
#[test]
fn a_semicolon_goes_to_the_shell_of_the_system() {
    let directory = std::env::temp_dir().join(format!("r8-system-{}", std::process::id()));
    std::fs::create_dir_all(directory.join("inner place")).expect("a directory");
    let mut screen = Screen::of("xterm", "-q", &directory, 100);
    screen.wait_for("r8> ");
    screen.press("a = 40 + 1\r");
    screen.wait_for("a: 41");
    screen.wait_for("r8> ");
    screen.press(";");
    screen.wait_for("shell> ");
    screen.press("test -t 0 && expr 1200 + 34\r");
    screen.wait_for("1234");
    screen.wait_for("shell> ");
    screen.press("sh -c 'exit 3'\r");
    screen.wait_for("The command ended with status 3.");
    screen.wait_for("shell> ");
    screen.press("cd 'inner place'\r");
    screen.wait_for("shell> ");
    screen.press("basename \"$PWD\" | tr a-z A-Z\r");
    screen.wait_for("INNER PLACE");
    screen.wait_for("shell> ");
    screen.press("cd -\r");
    screen.wait_for("r8-system-");
    screen.wait_for("shell> ");
    // Ctrl-C ends the command and leaves r8.
    screen.press("echo begun | tr a-z A-Z; sleep 50\r");
    screen.wait_for("BEGUN");
    let pressed = Instant::now();
    screen.press("\u{3}");
    screen.wait_for("shell> ");
    assert!(pressed.elapsed() < Duration::from_secs(10));
    screen.press("\u{7f}");
    screen.wait_for("r8> ");
    // Up recalls the line of r8 and not the command.
    screen.press("\u{1b}[A");
    screen.wait_for("40");
    screen.press("\r");
    screen.wait_for("a: 41");
    screen.wait_for("r8> ");
    screen.press(";");
    screen.wait_for("shell> ");
    screen.press("\u{1b}[A");
    screen.wait_for("sleep 50");
    // Ctrl-C at the prompt goes back as well.
    screen.press("\u{3}");
    screen.wait_for("r8> ");
    screen.press("[\";\", \"a\"]\r");
    screen.wait_for("r8> ");
    screen.press("a + 1000\r");
    screen.wait_for("@a");
    screen.press("@a + 1000\r");
    screen.wait_for("1041");
    drop(screen);
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// Tab lists the functions that have help, also where it comes in one read with
/// the key before it, and an answer without a completion draws nothing. The help
/// has its headings in bold, but at a terminal that is `dumb`.
#[test]
fn a_question_completes_and_its_help_has_bold_headings() {
    let directory = std::env::temp_dir();
    let heading = "Arguments, by position or by name:";
    let mut screen = Screen::of("xterm", "-q", &directory, 100);
    screen.wait_for("r8> ");
    screen.press("?\t");
    screen.wait_for("leaves out the columns that a list names");
    // The menu closes, and a name that no function has opens none.
    screen.press("\u{3}");
    screen.wait_for("r8> ");
    screen.press("?plot\t\r");
    let shown = screen.wait_for("r8 has no help for `plot`.");
    assert!(!shown.contains("NO RECORDS"), "{shown}");
    screen.wait_for("r8> ");
    screen.press("? fil");
    screen.wait_for("fil");
    screen.press("\t");
    screen.wait_for("filter");
    screen.press("\r");
    screen.wait_for(&format!("\u{1b}[1m{heading}\u{1b}[0m"));
    let mut screen = Screen::new(&directory, 100);
    screen.wait_for("r8> ");
    screen.press("?filter\n");
    let shown = screen.wait_for(heading);
    assert!(!shown.contains('\u{1b}'), "{shown}");
}
