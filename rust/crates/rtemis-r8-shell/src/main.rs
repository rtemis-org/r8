//! The binary `r8`: a prompt, a file, or the standard input, each run by one
//! [`Session`].

use std::io::{self, BufRead, IsTerminal, Write};
use std::process::ExitCode;

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8_lang::SourceSpan;
use rtemis_r8_shell::{Session, Sink, Value, message_text};

const USAGE: &str = "\
Usage: r8 [FILE]

Without FILE, r8 reads statements at a prompt, or from its standard input where
that is no terminal. The prompt prints a line for each name that a statement
binds, and a file and the standard input print none. `:quit` ends the prompt.

Options:
  --help     prints this text
  --version  prints the version
";

/// Values on standard output, and messages on standard error.
struct Terminal {
    /// Whether the line of each binding is printed.
    bindings: bool,
}

impl Sink for Terminal {
    fn value(&mut self, value: &Value, _: SourceSpan) {
        // A reader that closes the pipe, such as `head`, ends no session.
        let _ = writeln!(io::stdout(), "{}", value.text());
    }

    fn binding(&mut self, line: &Diagnostic, at: SourceSpan) {
        if self.bindings {
            self.message(line, at);
        }
    }

    fn message(&mut self, message: &Diagnostic, _: SourceSpan) {
        eprintln!("{}", message_text(message));
    }
}

fn main() -> ExitCode {
    let arguments: Vec<_> = std::env::args_os().skip(1).collect();
    let text = match &arguments[..] {
        [] if io::stdin().is_terminal() => {
            prompt(&mut io::stdin().lock());
            return ExitCode::SUCCESS;
        }
        [] => io::read_to_string(io::stdin()).map_err(|e| format!("the standard input: {e}")),
        [a] if a == "--help" => {
            print!("{USAGE}");
            return ExitCode::SUCCESS;
        }
        [a] if a == "--version" => {
            println!("r8 {}", env!("CARGO_PKG_VERSION"));
            return ExitCode::SUCCESS;
        }
        [file] if !file.to_string_lossy().starts_with('-') => {
            std::fs::read_to_string(file).map_err(|e| format!("{}: {e}", file.to_string_lossy()))
        }
        _ => {
            eprint!("{USAGE}");
            return ExitCode::from(2);
        }
    };
    match text {
        Ok(text) if run(&mut Session::new(), &text, false) => ExitCode::SUCCESS,
        Ok(_) => ExitCode::FAILURE,
        Err(e) => {
            eprintln!("r8 could not read {e}");
            ExitCode::from(2)
        }
    }
}

/// Runs `text`, with the line of each binding where `bindings`, and gives
/// whether every statement ran.
fn run(session: &mut Session, text: &str, bindings: bool) -> bool {
    let ran = session.run(text, &mut Terminal { bindings });
    if let Err(failure) = &ran {
        eprintln!("{}", message_text(&failure.error));
    }
    ran.is_ok()
}

/// Reads statements from `lines` until `:quit` or the end of the input. A line
/// that leaves a statement open is read on with the next.
fn prompt(lines: &mut dyn BufRead) {
    let mut session = Session::new();
    let mut text = String::new();
    loop {
        print!("{}", if text.is_empty() { "r8> " } else { "  > " });
        let _ = io::stdout().flush();
        let read = lines.read_line(&mut text);
        let ended = !matches!(read, Ok(1..));
        if text.trim_start().starts_with(':') {
            match text.trim() {
                ":quit" => return,
                other => eprintln!("`{other}` must be a command of the shell, such as `:quit`."),
            }
            text.clear();
        }
        let open = rtemis_r8_lang::parse(&text).is_err_and(|e| e.is_incomplete());
        if !open || ended {
            run(&mut session, &text, true);
            text.clear();
        }
        if ended {
            println!();
            return;
        }
    }
}
