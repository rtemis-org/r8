//! The binary `r8` at a terminal, a pseudo-terminal that the program `script`
//! opens.

#![cfg(unix)]

use std::io::{Read, Write};
use std::process::{Child, Command, Stdio};
use std::sync::mpsc::{Receiver, RecvTimeoutError, channel};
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
        Screen::after("", term, options, directory, width)
    }

    /// `r8` as [`Screen::of()`] starts it, in the shell that ran `first`, whose process
    /// r8 takes. The program that `first` names in `UNDER` starts r8 in its place.
    ///
    /// macOS refuses a terminal at times where many programs open one at once. `script`
    /// then ends before the shell starts, and it is run again.
    fn after(
        first: &str,
        term: &str,
        options: &str,
        directory: &std::path::Path,
        width: usize,
    ) -> Screen {
        let mut starts = (0..5).map(|_| Screen::start(first, term, options, directory, width));
        let screen = starts.find_map(|mut screen| screen.read_to("started\r\n").map(|_| screen));
        screen.expect("a terminal from the program script")
    }

    /// `script` with the shell of [`Screen::after()`], which first prints `started`.
    fn start(
        first: &str,
        term: &str,
        options: &str,
        directory: &std::path::Path,
        width: usize,
    ) -> Screen {
        let r8 = env!("CARGO_BIN_EXE_r8");
        let line = format!(
            "echo started; {first}stty rows 40 cols {width} && exec $UNDER '{r8}' {options}"
        );
        let mut script = Command::new("script");
        match cfg!(target_os = "macos") {
            true => script.args(["-q", "/dev/null", "sh", "-c", &line]),
            false => script.args(["-qec", &line, "/dev/null"]),
        };
        script.env("TERM", term).current_dir(directory);
        // The tests leave the user's own data alone.
        script.env("R8_DATA_DIR", directory.join("data"));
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

    /// Presses each of `keys` once the line has its drawing of the key before, and gives
    /// the last drawing without its colors.
    fn type_keys(&mut self, keys: &[&str]) -> String {
        let mut drawn = String::new();
        for key in keys {
            self.press(key);
            // The editor shows the cursor at the end of a drawing.
            drawn = self.wait_for("\u{1b}[?25h");
        }
        plain(&drawn)
    }

    /// Presses each character of `text` as [`Screen::type_keys()`] does.
    fn type_text(&mut self, text: &str) -> String {
        let keys: Vec<String> = text.chars().map(String::from).collect();
        self.type_keys(&keys.iter().map(|k| &**k).collect::<Vec<_>>())
    }

    /// Reads until the screen shows `text` after what an earlier call read, and
    /// gives what stands before it.
    fn wait_for(&mut self, text: &str) -> String {
        let before = self.read_to(text);
        before.unwrap_or_else(|| panic!("the terminal closed: no {text:?} in {:?}", self.shown))
    }

    /// What [`Screen::wait_for()`] gives, or `None` where the terminal closes first.
    fn read_to(&mut self, text: &str) -> Option<String> {
        let end = Instant::now() + Duration::from_secs(60);
        loop {
            if let Some(i) = self.shown.find(text) {
                let before = self.shown[..i].to_string();
                self.shown.drain(..i + text.len());
                return Some(before);
            }
            let left = end.saturating_duration_since(Instant::now());
            let part = match self.parts.recv_timeout(left) {
                Ok(part) => part,
                Err(RecvTimeoutError::Disconnected) => return None,
                Err(RecvTimeoutError::Timeout) => panic!("no {text:?} in {:?}", self.shown),
            };
            let part = String::from_utf8_lossy(&part);
            // The editor asks the terminal for the place of the cursor.
            for _ in part.matches("\u{1b}[6n") {
                self.press("\u{1b}[1;1R");
            }
            self.shown += &part;
        }
    }
}

/// The type of the line in the drawing `drawn`, which stands at the right end, between
/// the marks that keep the place of the cursor.
fn type_in(drawn: &str) -> Option<String> {
    Some(plain(&drawn[type_at(drawn)?]).trim().to_string())
}

fn type_at(drawn: &str) -> Option<std::ops::Range<usize>> {
    let mut kept = drawn.match_indices("\u{1b}7");
    // The text after the cursor is drawn between the same marks, without a move first.
    kept.find_map(|(i, mark)| {
        let start = i + mark.len();
        let place = drawn[start..].strip_prefix("\u{1b}[")?;
        let place = place.trim_start_matches(|c: char| c.is_ascii_digit() || c == ';');
        let end = drawn[start..].find("\u{1b}8")?;
        place.starts_with('H').then_some(start..start + end)
    })
}

/// `text` without its escape sequences and without the type of the line.
fn plain(text: &str) -> String {
    let mut out = String::new();
    let rest = type_at(text).map(|at| [&text[..at.start], &text[at.end..]].concat());
    let text = rest.as_deref().unwrap_or(text);
    let mut chars = text.chars();
    while let Some(c) = chars.next() {
        match c {
            '\u{1b}' if chars.next() == Some('[') => {
                chars.find(char::is_ascii_alphabetic);
            }
            '\r' | '\u{1b}' => {}
            c => out.push(c),
        }
    }
    out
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
    screen.wait_for("x: 4,000 rows × 2 columns");
    screen.wait_for("r8> ");
    // Every row with every row, 16 million, and then their order.
    screen.press("pairs = x |> join(x, by = [k], relationship = \"many_to_many\", suffix_y = \"_y\") |> sort([x])\n");
    screen.wait_for("sort([x])");
    std::thread::sleep(Duration::from_millis(300));
    screen.press("\u{3}");
    screen.wait_for("The statement was stopped. It gave no value, and each name keeps");
    screen.wait_for("r8> ");
    screen.press("pairs\n");
    screen.wait_for("`pairs` must name a value that the session holds.");
    screen.press("x |> summarize({n: n()})\n");
    screen.wait_for("4000");
    screen.press(":quit\n");
    drop(screen);
    std::fs::remove_dir_all(&directory).expect("the directory");
}

#[test]
fn a_server_of_an_editor_starts_at_no_terminal() {
    let mut screen = Screen::of("dumb", "lsp", &std::env::temp_dir(), 80);
    screen.wait_for("`r8 lsp` serves code editors and must be started by one, not at a terminal.");
    screen.wait_for("start r8's prompt with `r8`");
    let mut screen = Screen::of("dumb", "table-server labs.csv", &std::env::temp_dir(), 90);
    screen.wait_for("`r8 table-server` must be started by a code editor");
}

/// r8 ends with its terminal, also where the program that started it ignores SIGHUP or
/// blocks it, which no handler sees: while it asks the terminal for the place of the cursor, at the prompt, in an open statement, and while a statement runs.
#[test]
fn r8_ends_when_its_terminal_closes() {
    let directory = std::env::temp_dir().join(format!("r8-closed-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let rows = (0..4_000).map(|i| format!("1,{i}\n"));
    let text = std::iter::once("k,x\n".to_string()).chain(rows);
    std::fs::write(directory.join("x.csv"), text.collect::<String>()).expect("a file");
    let long = "read_table(\"x.csv\") |> join(read_table(\"x.csv\"), by = [k], \
                relationship = \"many_to_many\", suffix_y = \"_y\") |> sort([x])";
    let block = "use POSIX; sigprocmask(SIG_BLOCK, POSIX::SigSet->new(SIGHUP)); exec @ARGV;";
    std::fs::write(directory.join("block.pl"), block).expect("a file");
    for first in ["", "trap '' HUP; ", "UNDER='perl block.pl'; "] {
        for term in ["xterm", "dumb"] {
            for (keys, shown) in [
                ("", "asks"),
                ("", ""),
                ("a = [1,\r", "  > "),
                (long, "many_to_many"),
            ] {
                let first = format!("echo $$ > pid; {first}");
                let mut screen = Screen::after(&first, term, "-q", &directory, 250);
                // The terminal gives the place of the cursor where its output is read.
                if shown != "asks" {
                    screen.wait_for("r8> ");
                    screen.press(keys);
                    screen.wait_for(shown);
                }
                if keys == long {
                    screen.press("\r");
                }
                std::thread::sleep(Duration::from_millis(300));
                let id = std::fs::read_to_string(directory.join("pid")).expect("the process");
                let signal = |option: &str| {
                    let mut kill = Command::new("kill");
                    kill.args([option, id.trim()]).stderr(Stdio::null());
                    kill.status().expect("the program kill").success()
                };
                assert!(signal("-0"), "r8 runs before its terminal closes");
                drop(screen);
                let closed = Instant::now();
                while signal("-0") {
                    if closed.elapsed() > Duration::from_secs(30) {
                        signal("-9");
                        panic!("r8 outlives its terminal: {first:?}, {term}, {keys:?}");
                    }
                    std::thread::sleep(Duration::from_millis(20));
                }
            }
        }
    }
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
    // Ctrl-C ends the command, which would run on for ten minutes, and leaves r8. One
    // process prints and waits: a shell between two programs may take the signal and go on.
    screen.press("exec perl -e '$| = 1; print uc(begun); sleep 600'\r");
    screen.wait_for("BEGUN");
    screen.press("\u{3}");
    screen.wait_for("shell> ");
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
    screen.wait_for("sleep 600");
    // Ctrl-C at the prompt goes back as well.
    screen.press("\u{3}");
    screen.wait_for("r8> ");
    screen.press("[\";\", \"a\"]\r");
    screen.wait_for("r8> ");
    screen.press("a + 1000\r");
    screen.wait_for("1041");
    drop(screen);
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// `:save` writes a relative path as seen from the directory that `; cd` went to, and
/// Tab gives it a name of the session.
#[test]
fn a_saved_file_reads_from_the_directory_at_the_time() {
    let directory = std::env::temp_dir().join(format!("r8-saved-{}", std::process::id()));
    std::fs::create_dir_all(directory.join("inner")).expect("a directory");
    std::fs::write(directory.join("labs.csv"), "id,crp\n1,2.5\n").expect("a file");
    let mut screen = Screen::new(&directory, 100);
    for line in [
        "file = \"labs.csv\"",
        "labs = read_table(\"labs.csv\")",
        "; cd inner",
        "; true",
        "high = labs |> filter(crp > 1)",
        ":save clean.r8 high",
    ] {
        screen.wait_for("r8> ");
        screen.press(&format!("{line}\r"));
    }
    screen.wait_for("Wrote 2 of 3 statements to clean.r8.");
    screen.wait_for("and 1 path was rewritten to start there.");
    screen.wait_for("1 command of the system's shell was left out.");
    let text = std::fs::read_to_string(directory.join("inner/clean.r8")).expect("the file");
    let read = "# %% labs\nlabs = read_table(\"../labs.csv\")\n";
    assert!(text.starts_with(read), "{text}");
    for line in [
        "; cd ..",
        "again = read_table(file)",
        "; cd inner",
        ":save again.r8",
    ] {
        screen.wait_for("r8> ");
        screen.press(&format!("{line}\r"));
    }
    screen.wait_for("since statement 4, `again = read_table(file)`, ran, and");
    screen.wait_for("r8> ");
    screen.press(":log\r");
    screen.wait_for("3  high = labs |> filter(crp > 1)  (reads 2)");
    screen.wait_for("r8> ");
    screen.press(":run clean.r8\r");
    screen.wait_for("Ran 2 statements of clean.r8.");
    screen.wait_for("Replaced: `labs` and `high`.");
    screen.wait_for("r8> ");
    screen.press(":view high\r");
    screen.wait_for("or write `high` to print the table here");
    drop(screen);
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// `:save` writes the path of `File()` and of `Directory()` as seen from the directory at the
/// time.
#[test]
fn a_saved_file_value_reads_from_the_directory_at_the_time() {
    let directory = std::env::temp_dir().join(format!("r8-saved-value-{}", std::process::id()));
    std::fs::create_dir_all(directory.join("inner")).expect("a directory");
    std::fs::write(directory.join("s1.txt"), "ACGT").expect("a file");
    let mut screen = Screen::new(&directory, 100);
    for line in [
        "reads = File(\"s1.txt\")",
        "all = Directory(\"inner\")",
        "; cd inner",
        ":save clean.r8",
    ] {
        screen.wait_for("r8> ");
        screen.press(&format!("{line}\r"));
    }
    screen.wait_for("and 2 paths were rewritten to start there.");
    let text = std::fs::read_to_string(directory.join("inner/clean.r8")).expect("the file");
    assert!(text.contains("reads = File(\"../s1.txt\")\n"), "{text}");
    assert!(text.contains("all = Directory(\".\")\n"), "{text}");
    drop(screen);
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// A long read shows its line, and Ctrl-C ends the read, takes the line away, and binds
/// nothing. The file has no blocks on the drive.
#[test]
fn ctrl_c_ends_a_long_read_of_a_file() {
    let directory = std::env::temp_dir().join(format!("r8-long-read-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let file = std::fs::File::create(directory.join("s1.bin")).expect("a file");
    file.set_len(1 << 40).expect("the length");
    let mut screen = edited_in(&directory);
    screen.press("reads = File(\"s1.bin\")\r");
    screen.wait_for("Reading `s1.bin`: ");
    screen.wait_for(" of 1.00 TiB (0:0");
    screen.wait_for(" left)");
    screen.press("\u{3}");
    screen.wait_for("The statement was stopped. It gave no value, and each name keeps");
    screen.wait_for("r8> ");
    screen.wait_for("\u{1b}[?25h");
    screen.enters(
        "reads\r",
        "`reads` must name a value that the session holds.",
    );
    drop(screen);
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// A changed script waits for `yes`, `draft`, or `no`, also at a terminal without the editor.
#[test]
fn a_changed_script_runs_after_an_answer() {
    for (term, enter) in [("dumb", "\n"), ("xterm", "\r")] {
        let name = format!("r8-asked-{term}-{}", std::process::id());
        let directory = std::env::temp_dir().join(name);
        std::fs::create_dir_all(&directory).expect("a directory");
        let write = |text: &str| std::fs::write(directory.join("clean.r8"), text).expect("a file");
        let data = format!(
            "export R8_DATA_DIR='{}'; ",
            directory.join("data").display()
        );
        let mut screen = Screen::after(&data, term, "-q", &directory, 100);
        let mut told = |line: &str, waited: &[&str]| {
            screen.press(&format!("{line}{enter}"));
            for text in waited {
                screen.wait_for(text);
            }
        };
        write("a = 1\n");
        told(":hash clean.r8", &["Recorded clean.r8, sha256 `", "r8> "]);
        write("a = 2\n");
        let asked = ["now:    a = 2", "runs nothing: "];
        told(":run clean.r8", &asked);
        told("y", &["The answer must be", "runs nothing: "]);
        told("no", &["r8 ran no statement of clean.r8.", "r8> "]);
        told(":run clean.r8", &asked);
        // Ctrl-C and the end of the input are `no`.
        let end = if term == "dumb" { "\u{4}" } else { "\u{3}" };
        told(end, &["r8 ran no statement of clean.r8.", "r8> "]);
        told(":run clean.r8", &asked);
        told(
            "yes",
            &["Recorded clean.r8, sha256 `", "Ran 1 statement", "r8> "],
        );
        write("a = 3\n");
        told(":run clean.r8", &["now:    a = 3", "runs nothing: "]);
        told(
            "draft",
            &["Removed the record of clean.r8.", "Ran 1 statement", "r8> "],
        );
        write("a = 4\n");
        told(":run clean.r8", &["Ran 1 statement", "r8> "]);
        drop(screen);
        std::fs::remove_dir_all(&directory).expect("the directory");
    }
}

/// The tab of a terminal has the title of the session until r8 ends, and a dumb one gets
/// no sequence.
#[test]
fn a_title_stands_in_the_tab_until_r8_ends() {
    let mut screen = Screen::of("xterm", "-q", &std::env::temp_dir(), 100);
    screen.wait_for("r8> ");
    screen.press(":title The labs\r");
    screen.wait_for("\u{1b}]2;r8: The labs\u{7}");
    screen.wait_for("r8> ");
    screen.press(":quit\r");
    screen.wait_for("\u{1b}]2;\u{7}");
    let mut screen = Screen::of("dumb", "", &std::env::temp_dir(), 100);
    screen.wait_for("r8> ");
    screen.press(":title The labs\r");
    assert!(!screen.wait_for("is `The labs`.").contains("]2;"));
    let shown = screen.wait_for("r8> ");
    assert!(!shown.contains("]2;"), "{shown}");
}

/// `?` at an empty line asks for one topic of help, at a mark of its own. Enter shows
/// the help and goes back, and Backspace and Ctrl-C go back without it.
#[test]
fn a_question_mark_asks_for_help() {
    let mut screen = Screen::of("xterm", "-q", &std::env::temp_dir(), 100);
    let yellow = "\u{1b}[33mhelp> ";
    screen.wait_for("r8> ");
    screen.press("?");
    screen.wait_for(yellow);
    screen.type_text("filt");
    screen.press("\t");
    screen.wait_for("filter");
    screen.press("\r");
    screen.wait_for("filter\u{1b}[0m(labs, crp > ");
    screen.wait_for("r8> ");
    // The question is a line of r8, and its topic one of help.
    screen.press("\u{1b}[A");
    screen.wait_for("?filter");
    screen.press("\u{3}");
    screen.wait_for("r8> ");
    screen.press("?");
    screen.wait_for(yellow);
    screen.press("\u{1b}[A");
    let shown = plain(&screen.wait_for("filter"));
    assert!(!shown.contains('?'), "{shown}");
    for back in ["\u{3}", "\u{7f}", "\u{4}"] {
        screen.press("\u{3}");
        screen.wait_for("r8> ");
        screen.press("?");
        screen.wait_for(yellow);
        std::thread::sleep(Duration::from_millis(100));
        screen.press(back);
        let shown = screen.wait_for("r8> ");
        assert!(!shown.contains("Functions"), "{back:?}: {shown}");
    }
    // Tab without a letter lists the topics, and Enter shows the help of the prompt.
    screen.press("?");
    screen.wait_for(yellow);
    screen.press("\t");
    screen.wait_for("leaves out the columns that a list names");
    screen.press("\u{3}");
    screen.wait_for("r8> ");
    screen.press("?\r");
    screen.wait_for("Read a table, then give it to a function with");
    screen.wait_for("r8> ");
    screen.press(";");
    screen.wait_for("\u{1b}[35mshell> ");
}

/// Tab lists the functions that have help, also where it comes in one read with
/// the key before it, and an answer without a completion draws nothing. The help
/// has its names in bold, but at a terminal that is `dumb`.
#[test]
fn a_question_completes_and_its_help_has_bold_names() {
    let directory = std::env::temp_dir();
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
    screen.press("? filt");
    screen.wait_for("filt");
    screen.press("\t");
    screen.wait_for("filter");
    screen.press("\r");
    screen.wait_for("\u{1b}[1mReturns\u{1b}[0m");
    screen.wait_for("rule\u{1b}[0m");
    let mut screen = Screen::new(&directory, 100);
    screen.wait_for("r8> ");
    screen.press("?filter\n");
    let shown = screen.wait_for("Keyword arguments");
    assert!(!shown.contains('\u{1b}'), "{shown}");
}

/// `r8` at a terminal with its editor, whose first line is drawn.
fn edited() -> Screen {
    edited_in(&std::env::temp_dir())
}

/// [`edited()`], in `directory`.
fn edited_in(directory: &std::path::Path) -> Screen {
    let mut screen = Screen::of("xterm", "-q", directory, 100);
    screen.wait_for("r8> ");
    screen.wait_for("\u{1b}[?25h");
    screen
}

impl Screen {
    /// Presses `key`, which ends the line, and waits for `text` and the next line of r8.
    fn enters(&mut self, key: &str, text: &str) {
        self.press(key);
        self.wait_for(text);
        // Ctrl-C draws the line that it ends once more. The next line begins where the
        // editor asks the terminal to mark a paste. A drawing that no call reads would stand
        // for that of the next key, and the keys after it could reach r8 in one read.
        self.wait_for("\u{1b}[?2004h");
        self.wait_for("r8> ");
        self.wait_for("\u{1b}[?25h");
    }

    /// Presses the keys of `text` at once, which take no closing half, and waits until the
    /// line shows them all: the terminal can give them to r8 in several reads.
    fn type_at_once(&mut self, text: &str) {
        self.press(text);
        while !plain(&self.wait_for("\u{1b}[?25h")).ends_with(text) {}
    }
}

/// An opening bracket or quote comes with its closing half, which is typed over and
/// removed with it, but in a string, before a name, and in the system's shell.
#[test]
fn a_bracket_and_a_quote_come_with_their_closing_half() {
    let mut screen = edited();
    assert_eq!(screen.type_text("a = [1, (2"), "r8> a = [1, (2)]");
    assert_eq!(screen.type_text(")]"), "r8> a = [1, (2)]");
    assert_eq!(screen.type_keys(&["\u{7f}"]), "r8> a = [1, (2)");
    screen.type_text("]");
    screen.enters("\r", "a: 2 values");
    assert_eq!(screen.type_text("\"("), "r8> \"(\"");
    assert_eq!(screen.type_keys(&["\u{7f}"]), "r8> \"\"");
    assert_eq!(screen.type_keys(&["\u{7f}"]), "r8> ");
    assert_eq!(screen.type_keys(&["5", "\u{1b}[D", "("]), "r8> (5");
    screen.enters("\u{3}", "");
    // `;` ends one line editor and starts another, which draws its prompt later.
    screen.press(";");
    screen.wait_for("shell> ");
    screen.wait_for("\u{1b}[?25h");
    assert_eq!(screen.type_text("("), "shell> (");
}

/// The type of the line stands at its right end while it is typed, and is gone from the
/// line that has run. A command of the shell has none.
#[test]
fn a_typed_line_has_its_type_at_its_right_end() {
    let mut screen = edited();
    for (keys, expected) in [("a = 7 / 2", "double"), (" +", ""), (" 1", "double")] {
        let found = type_in(&screen_after(&mut screen, keys)).unwrap_or_default();
        assert_eq!(found, expected, "{keys}");
    }
    // The second Enter is that of a line typed while r8 starts.
    for (enter, next) in [("\r", "a = 7 / 2 + 1"), ("\n", "")] {
        screen.press(enter);
        let ran = screen.wait_for("a: 4.5");
        let last = ran.rsplit("r8> ").next().expect("the line");
        assert!(!last.contains("double"), "{ran:?}");
        screen.wait_for("\u{1b}[?25h");
        if !next.is_empty() {
            assert_eq!(
                type_in(&screen_after(&mut screen, next)).as_deref(),
                Some("double")
            );
        }
    }
    assert_eq!(type_in(&screen_after(&mut screen, ":values")), None);
}

/// A file that the line names gives its columns before the line runs.
#[test]
fn a_typed_file_has_its_columns() {
    let files = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files");
    let mut screen = edited_in(files.as_ref());
    screen_after(&mut screen, "read_table(\"labs.csv\"");
    // A read that takes longer than a key waits is drawn at the next one.
    let found = [")", " ", " "].map(|key| type_in(&screen_after(&mut screen, key)));
    let of = Some("table, ? rows × 5 columns".to_string());
    assert!(found.contains(&of), "{found:?}");
}

/// What the terminal draws after `keys`.
fn screen_after(screen: &mut Screen, keys: &str) -> String {
    screen.press(keys);
    screen.wait_for("\u{1b}[?25h")
}

/// Enter indents the line that it starts, a bracket that closes one steps back, and
/// Backspace removes a step. The last line runs the statement.
#[test]
fn a_new_line_is_indented() {
    let mut screen = edited();
    screen.type_text("a = [\r");
    assert_eq!(
        screen.type_text("1,\r2"),
        "r8> a = [\n  >   1,\n  >   2\n  > ]"
    );
    screen.enters("\r", "a: 2 values");
    // Without its closing half, which keys in one read leave out.
    screen.type_at_once("b = [1,");
    assert_eq!(screen.type_text("\r2"), "r8> b = [1,\n  >   2");
    assert_eq!(screen.type_text("\r]"), "r8> b = [1,\n  >   2\n  > ]");
    screen.enters("\r", "b: 2 values");
    assert_eq!(screen.type_text("labs |>\r"), "r8> labs |>\n  >   ");
    assert_eq!(screen.type_keys(&["\u{7f}"]), "r8> labs |>\n  > ");
    screen.enters("\u{3}", "");
    // Option+Enter starts a line where the statement is whole.
    screen.type_text("c = 1");
    screen.type_keys(&["\u{1b}\r"]);
    screen.type_text("d = 2");
    screen.press("\r");
    screen.wait_for("c: 1");
    screen.wait_for("d: 2");
}

/// A paste keeps its text: it takes no closing half and no indentation, also where the
/// terminal does not mark it and it comes as keys in one read.
#[test]
fn a_paste_keeps_its_text() {
    let mut screen = edited();
    screen.press("\u{1b}[200~a = [\n1,\n     2]\u{1b}[201~");
    let drawn = screen.wait_for("\u{1b}[?25h");
    assert_eq!(plain(&drawn), "r8> a = [\n  > 1,\n  >      2]");
    screen.enters("\r", "a: 2 values");
    screen.press("b = (1 +\r2)\r");
    screen.wait_for("b: 3");
}

/// Several statements as an editor sends them: the key F20, one paste, in which a line
/// ends as Enter does, and Enter.
const SENT: &str = "\u{1b}[57383u\u{1b}[200~# %% one\ra = [\r  1,\r  2\r]\r\r\
                    b = 3 # three\rb * 21\u{1b}[201~\r";

impl Screen {
    /// Sends [`SENT`], and waits for what r8 prints of it.
    fn takes_sent(&mut self) {
        self.press(SENT);
        for line in ["a: 2 values", "b: 3", "63", "r8> ", "\u{1b}[?25h"] {
            self.wait_for(line);
        }
    }
}

/// r8 runs what an editor sends as one text, whose lines and comments are no commands,
/// whatever the prompt holds: the key before the paste clears a line and goes back from
/// the system's shell, from the help, and from the search.
#[test]
fn what_an_editor_sends_runs_in_r8_from_every_prompt() {
    let mut screen = Screen::of("xterm", "-q", &std::env::temp_dir(), 80);
    // Before the first prompt, and at an empty line.
    screen.takes_sent();
    screen.takes_sent();
    for typed in ["d = [1, \"e", ";", ";echo d", "?", "?fil"] {
        screen.type_text(typed);
        screen.takes_sent();
    }
    screen.press("\u{1b}[200~d = [\r1,\u{1b}[201~");
    screen.wait_for("\u{1b}[?25h");
    screen.takes_sent();
    screen.press("\u{12}");
    screen.wait_for("(search: ");
    screen.takes_sent();
}

/// What an editor sends while a statement runs waits for its end, and stops nothing.
#[test]
fn what_an_editor_sends_stops_no_statement() {
    let directory = std::env::temp_dir().join(format!("r8-sent-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let rows = (0..2_000).map(|i| format!("1,{}\n", i * 7_919 % 4_001));
    let text = std::iter::once("k,x\n".to_string()).chain(rows);
    std::fs::write(directory.join("x.csv"), text.collect::<String>()).expect("a file");
    let mut screen = edited_in(&directory);
    screen.press("x = read_table(\"x.csv\")\r");
    screen.wait_for("x: 2,000 rows × 2 columns");
    screen.wait_for("\u{1b}[?25h");
    screen.press(
        "\u{1b}[200~y = 1\npairs = x |> join(x, by = [k], relationship = \
         \"many_to_many\", suffix_y = \"_y\") |> sort([x])\u{1b}[201~\r",
    );
    screen.wait_for("y: 1");
    screen.press(SENT);
    screen.wait_for("pairs: 4,000,000 rows");
    for line in ["a: 2 values", "b: 3", "63"] {
        screen.wait_for(line);
    }
    drop(screen);
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// The one completion of a function comes with both brackets, and keys go to the search
/// of the session's lines, whose Enter takes the line that it found.
#[test]
fn tab_closes_a_function_and_a_search_takes_its_keys() {
    let mut screen = edited();
    assert_eq!(screen.type_text("filt\t"), "r8> filter()");
    assert_eq!(screen.type_text("a"), "r8> filter(a)");
    screen.enters("\u{3}", "");
    screen.type_text("a = [1, 2]");
    screen.enters("\r", "a: 2 values");
    screen.type_text("f(1,");
    screen.press("\u{12}");
    screen.wait_for("(search: ");
    screen.press("[");
    screen.wait_for("(search: [) ");
    screen.press("\r");
    screen.wait_for("r8> ");
    screen.press("\r");
    screen.wait_for("a: 2 values");
}

/// A function that completes has both brackets and the cursor between them, where a typed
/// bracket has them, whether it is the one completion, which Tab takes, or an entry of the
/// menu, which Enter takes. The character `,` shows where the cursor is.
#[test]
fn a_function_of_the_menu_closes_as_the_one_completion_does() {
    let directory = std::env::temp_dir().join(format!("r8-menu-{}", std::process::id()));
    std::fs::create_dir_all(directory.join("data")).expect("a directory");
    let mut screen = edited_in(&directory);
    let (back, home) = ("\u{7f}", "\u{1}");
    // The first key of a line can come with the terminal's answer on the cursor, in one
    // read, where a bracket takes no closing half: such a line begins with another key.
    let cases = [
        (vec!["filt", "\t", ","], "filter(,)"),
        // The completion opens the string of a directory itself.
        (
            vec!["read_table(", "\t", "\r", ","],
            "read_table(\"data/,\")",
        ),
        (vec!["r", "\t", "\r", ","], "read(,)"),
        (vec!["r", "\t", "\t", "\r", ","], "read_table(,)"),
        (vec!["r", "\t", "\r", ")", ","], "read(),"),
        (vec!["r", "\t", "\r", back, ","], "read,"),
        (
            vec!["x |> filter(is_mis", "\t", ","],
            "x |> filter(is_missing(,))",
        ),
        (
            vec!["x |> filter(is_", "\t", "\r", ","],
            "x |> filter(is_finite(,))",
        ),
        (
            vec!["a", back, "(5", home, "r", "\t", "\r", ","],
            "read(,5)",
        ),
        (vec!["a", back, "(5", home, "filt", "\t", ","], "filter(,5)"),
        (vec!["a", home, "r", "\t", "\r", ","], "read(,a"),
        (vec!["a", home, "filt", "\t", ","], "filter(,a"),
        (vec![":help r", "\t", "\r", ","], ":help read,"),
    ];
    let mut wrong = Vec::new();
    for (keys, line) in cases {
        let mut drawn = String::new();
        for part in &keys {
            drawn = match part.len() > 1 {
                true => screen.type_text(part),
                false => screen.type_keys(&[part]),
            };
        }
        let shown = drawn.lines().next().unwrap_or_default().to_string();
        screen.enters("\u{3}", "");
        if shown != format!("r8> {line}") {
            wrong.push((keys, shown, line));
        }
    }
    drop(screen);
    std::fs::remove_dir_all(&directory).expect("the directory");
    assert!(wrong.is_empty(), "{wrong:#?}");
}

/// Tab leaves one closing quote and the cursor after it, in a line with that quote and in
/// one without it, and after a directory the cursor stays before it. The character `,`
/// after the keys shows where the cursor is.
#[test]
fn tab_leaves_one_closing_quote() {
    let directory = std::env::temp_dir().join(format!("r8-tab-{}", std::process::id()));
    std::fs::create_dir_all(directory.join("data/inner")).expect("a directory");
    for file in [
        "one.csv",
        "data/labs_1.csv",
        "data/labs_2.csv",
        "data/inner/penguins.csv",
    ] {
        std::fs::write(directory.join(file), "id,c reactive\n1,2\n").expect("a file");
    }
    let mut screen = edited_in(&directory);
    screen.type_text("x = read_table(\"one.csv\")");
    screen.enters("\r", "x: 1 row");
    // The typed start, the keys after it, and the line, without a closing half that the
    // start leaves out.
    let cases = [
        ("read_table(\"o", "\t,", "read_table(\"one.csv\",)"),
        ("read_table(\"d", "\t,", "read_table(\"data/,\")"),
        (
            "read_table(\"d",
            "\ti\tp\t,",
            "read_table(\"data/inner/penguins.csv\",)",
        ),
        (
            "read_table(\"d",
            "\ti\t\t,",
            "read_table(\"data/inner/penguins.csv\",)",
        ),
        ("read_table(\"data/l", "\t,", "read_table(\"data/labs_,\")"),
        (
            "read_table(\"data/l",
            "\t\t\r,",
            "read_table(\"data/labs_2.csv\",)",
        ),
        (
            "read_table(\"data/l",
            "\t2\t,",
            "read_table(\"data/labs_2.csv\",)",
        ),
        ("join(x, x, how = \"s", "\t,", "join(x, x, how = \"semi\",)"),
        ("x |> select([\"c", "\t,", "x |> select([\"c reactive\",])"),
        ("x |> filter(`c", "\t,", "x |> filter(`c reactive`,)"),
        ("x |> filter(`i", "\t,", "x |> filter(id,)"),
    ];
    let mut found = Vec::new();
    for (start, keys, line) in cases {
        for is_closed in [true, false] {
            match is_closed {
                true => _ = screen.type_text(start),
                // Keys in one read take no closing half.
                false => screen.type_at_once(start),
            }
            let drawn = screen.type_text(keys);
            let shown = drawn.lines().next().unwrap_or_default();
            let shown = shown.trim_start_matches("r8> ").to_string();
            let expected = match is_closed {
                true => line.to_string(),
                false => line.trim_end_matches([')', ']']).replace(",\"", ","),
            };
            found.push((start, is_closed, shown, expected));
            screen.enters("\u{3}", "");
        }
    }
    drop(screen);
    std::fs::remove_dir_all(&directory).expect("the directory");
    let wrong: Vec<_> = found.iter().filter(|(.., a, b)| a != b).collect();
    assert!(wrong.is_empty(), "{wrong:#?}");
}

/// The bracket at the cursor and its other half are bold and underlined, a move of the
/// cursor alone moves the marks, and the system's shell has none. A line that Enter or
/// Ctrl-C ends stands above the next prompt without them.
#[test]
fn the_bracket_at_the_cursor_and_its_other_half_are_marked() {
    /// The drawing after the key `key`, where `<` and `>` stand around each mark.
    fn marked(screen: &mut Screen, key: &str) -> String {
        screen.press(key);
        let drawn = screen.wait_for("\u{1b}[?25h");
        let parts = drawn.split("\u{1b}[1;4;39m").enumerate();
        let parts = parts.map(|(i, part)| match (i, part.split_at_checked(1)) {
            (1.., Some((bracket, rest))) => format!("<{bracket}>{rest}"),
            _ => part.to_string(),
        });
        plain(&parts.collect::<String>())
    }
    let mut screen = edited();
    screen.type_text("f([1, 2]");
    let left = "\u{1b}[D";
    assert_eq!(marked(&mut screen, ")"), "r8> f<(>[1, 2]<)>");
    assert_eq!(marked(&mut screen, left), "r8> f(<[>1, 2<]>)");
    assert_eq!(marked(&mut screen, left), "r8> f(<[>1, 2<]>)");
    assert_eq!(marked(&mut screen, left), "r8> f([1, 2])");
    assert_eq!(marked(&mut screen, "\u{3}"), "r8> f([1, 2])");
    screen.type_text("(1 + 2");
    assert_eq!(marked(&mut screen, ")"), "r8> <(>1 + 2<)>");
    assert_eq!(marked(&mut screen, "\r"), "r8> (1 + 2)");
    screen.press(";");
    screen.wait_for("shell> ");
    screen.wait_for("\u{1b}[?25h");
    assert_eq!(marked(&mut screen, "("), "shell> (");
    assert_eq!(marked(&mut screen, ")"), "shell> ()");
}

/// The editor's address and secret reach r8 alone, and no program that it starts; and the
/// editor learns that Ctrl-C stopped a statement.
#[test]
fn an_editor_is_told_and_its_secret_stays_in_r8() {
    use lsp_server::Message;

    let directory = std::env::temp_dir().join(format!("r8-editor-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let rows = (0..4_000).map(|i| format!("1,{i}\n"));
    let text = std::iter::once("k,x\n".to_string()).chain(rows);
    std::fs::write(directory.join("x.csv"), text.collect::<String>()).expect("a file");
    let own = std::os::unix::fs::PermissionsExt::from_mode(0o700);
    std::fs::set_permissions(&directory, own).expect("the directory's mode");
    let address = directory.join("socket");
    let listener = std::os::unix::net::UnixListener::bind(&address).expect("a socket");
    let first = format!(
        "export R8_EDITOR_ADDRESS='{}' R8_EDITOR_SECRET=hidden; ",
        address.display()
    );
    let mut screen = Screen::after(&first, "dumb", "-q", &directory, 200);
    screen.wait_for("r8> ");
    let (stream, _) = listener.accept().expect("a connection");
    let mut stream = std::io::BufReader::new(stream);
    let mut next = || match Message::read(&mut stream) {
        Ok(Some(Message::Notification(n))) => (n.method, n.params),
        other => panic!("a notification, not {other:?}"),
    };
    assert_eq!(next().1["secret"], "hidden");
    assert_eq!(next().0, "r8/prompt");
    screen.press("; env | grep -c R8_EDITOR\n");
    screen.wait_for("\n0");
    screen.wait_for("r8> ");
    assert_eq!([next().0, next().0], ["r8/ready", "r8/prompt"]);
    screen.press("x = read_table(\"x.csv\")\n");
    screen.wait_for("r8> ");
    screen.press(
        "x |> join(x, by = [k], relationship = \"many_to_many\", suffix_y = \"_y\") |> sort([x])\n",
    );
    let methods: Vec<_> = (0..5).map(|_| next().0).collect();
    assert_eq!(
        methods,
        [
            "r8/input",
            "r8/statement",
            "r8/ready",
            "r8/prompt",
            "r8/input"
        ]
    );
    std::thread::sleep(Duration::from_millis(300));
    screen.press("\u{3}");
    let (method, told) = next();
    assert_eq!(
        (&*method, &told["state"]),
        ("r8/statement", &"interrupted".into())
    );
    assert_eq!(told["lines"], serde_json::json!([0, 0]));
    // The editor opens the help from the line of a function's name, so no command follows it.
    screen.wait_for("r8> ");
    screen.press("filter\n");
    screen.wait_for("filter  keeps the rows");
    assert!(!screen.wait_for("r8> ").contains(":help filter"));
    screen.press(":quit\n");
    drop(screen);
    std::fs::remove_dir_all(&directory).expect("the directory");
}

#[test]
fn a_chart_opens_in_the_browser_and_its_page_goes_with_the_session() {
    let directory = std::env::temp_dir().join(format!("r8-page-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    std::fs::write(directory.join("x.csv"), "a,b\n1,2\n2,4\n").expect("a file");
    std::fs::write(directory.join("browser.sh"), "cp \"$2\" \"$1\"\n").expect("a file");
    let folder = directory.display();
    let first = format!(
        "export TMPDIR='{folder}' BROWSER='sh {folder}/browser.sh {folder}/seen.html %s'; "
    );
    let mut screen = Screen::after(&first, "dumb", "-q", &directory, 200);
    screen.wait_for("r8> ");
    screen.press("x = read_table(\"x.csv\")\n");
    screen.wait_for("r8> ");
    screen.press("x |> draw_scatter(a, b)\n");
    screen.wait_for("scatter of b by a, 2 points");
    screen.wait_for("The chart opens in your browser");
    let page = screen.wait_for(".html");
    let page = page.rsplit(' ').next().expect("a path").to_string() + ".html";
    screen.wait_for("r8> ");
    let seen = std::fs::read_to_string(directory.join("seen.html")).expect("the page");
    assert!(seen.contains("<title>scatter of b by a, 2 points</title>"));
    assert_eq!(std::fs::read_to_string(&page).expect("the page"), seen);
    // A file that the prompt runs draws as the prompt does.
    std::fs::write(
        directory.join("x.r8"),
        "x = read_table(\"x.csv\")\nx |> draw_scatter(b, a)\n",
    )
    .expect("a file");
    screen.press(":run x.r8\n");
    screen.wait_for("scatter of a by b, 2 points");
    screen.wait_for("The chart opens in your browser");
    screen.wait_for("r8> ");
    screen.press(":quit\n");
    screen.child.wait().expect("the end of r8");
    assert!(!std::path::Path::new(&page).exists());
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// A script asks once whether it may start its programs, and a `no` runs none of it.
#[test]
fn a_script_asks_before_it_starts_programs() {
    let directory = std::env::temp_dir().join(format!("r8-start-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let script = "\"first\"\nworkflow sorted(reads: File) -> File { program(\"sort\", [reads], stdout = output_file(\"s.txt\")) }\nsorted(File(\"reads.r8\"))\n";
    std::fs::write(directory.join("reads.r8"), script).expect("a file");
    let question = "Start them? `yes` or `no`: ";
    let ran_none = "r8 ran no statement of reads.r8.";

    let mut screen = Screen::of("dumb", "reads.r8", &directory, 100);
    let shown = screen.wait_for(question);
    assert!(
        shown.starts_with("r8 is about to start 1 program on this computer:"),
        "{shown}"
    );
    assert!(shown.contains("/sort"), "{shown}");
    screen.press("maybe\n");
    screen.wait_for("The answer must be `yes` or `no`.");
    screen.wait_for(question);
    screen.press("no\n");
    let shown = screen.wait_for(ran_none);
    assert!(!shown.contains("first"), "{shown}");
    let ended = screen.child.wait().expect("an end");
    assert_eq!(ended.code(), Some(2));

    // The editor's question, which Ctrl-C ends as a `no` does.
    let mut screen = Screen::of("xterm", "reads.r8", &directory, 100);
    screen.wait_for(question);
    screen.press("\u{3}");
    screen.wait_for(ran_none);
    screen.child.wait().expect("an end");

    let mut screen = Screen::of("dumb", "reads.r8", &directory, 100);
    screen.wait_for(question);
    screen.press("yes\n");
    screen.wait_for("first");
    screen.child.wait().expect("an end");

    // The prompt runs the file by the answer that the script has.
    let mut screen = Screen::of("dumb", "", &directory, 100);
    screen.wait_for("r8> ");
    screen.press(":run reads.r8\n");
    let shown = screen.wait_for("\nr8> ");
    assert!(
        shown.contains("first") && !shown.contains(question),
        "{shown}"
    );
    screen.press(":quit\n");
    screen.child.wait().expect("an end");
    std::fs::remove_dir_all(&directory).expect("the directory");
}

/// A changed program waits for `rerun` or `keep` at the call, and Ctrl-C and the end of the
/// input start nothing. `:rerun-all` asks nothing.
#[test]
fn a_changed_program_asks_whether_its_steps_run_again() {
    use std::os::unix::fs::PermissionsExt;
    let directory = std::env::temp_dir().join(format!("r8-changed-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("a directory");
    let tool = directory.join("r8made");
    let write_tool = |word: &str| {
        std::fs::write(&tool, format!("#!/bin/sh\necho {word}\n")).expect("a program");
        let mode = std::fs::Permissions::from_mode(0o755);
        std::fs::set_permissions(&tool, mode).expect("a program");
    };
    let place = directory.display();
    let question = "Run the steps again, or keep their results for this run? `rerun` or `keep`: ";
    let neither = "You chose neither `rerun` nor `keep`, so r8 did not start `made`.";
    for (term, enter, end) in [("dumb", "\n", "\u{4}"), ("xterm", "\r", "\u{3}")] {
        write_tool(&format!("{term} one"));
        let before = format!("export R8_DATA_DIR='{place}/{term}' PATH=\"{place}:$PATH\"; ");
        let mut screen = Screen::after(&before, term, "-q", &directory, 100);
        screen.wait_for("r8> ");
        let mut told = |line: &str, waited: &[&str]| {
            screen.press(&format!("{line}{enter}"));
            for text in waited {
                screen.wait_for(text);
            }
        };
        let workflow =
            "workflow made() -> File { program(\"r8made\", [], stdout = output_file(\"s.txt\")) }";
        told(workflow, &["r8> "]);
        told(":rerun-all made()", &["Start them? `yes` or `no`: "]);
        told("yes", &["completed in ", "r8> "]);
        write_tool(&format!("{term} two"));
        told("made()", &[question]);
        told("yes", &["The answer must be `rerun` or `keep`.", question]);
        told(end, &[neither, "r8> "]);
        told("made()", &[question]);
        told(
            "keep",
            &[
                "not started again, although its program `r8made` changed",
                "r8> ",
            ],
        );
        // `keep` holds for its run alone.
        told("made()", &[question]);
        told(
            "rerun",
            &["runs again, since its program ", "completed in ", "r8> "],
        );
        told(
            "made()",
            &["not started again, since r8 has its result", "r8> "],
        );
        write_tool(&format!("{term} three"));
        told(":rerun-all made()", &["completed in ", "r8> "]);
        drop(screen);
    }
    std::fs::remove_dir_all(&directory).expect("the directory");
}
