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
            self.shown += &String::from_utf8_lossy(&part);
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
