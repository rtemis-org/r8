//! The binary `r8`: a prompt, a file, or the standard input, each run by one
//! [`Session`]; the language server, `r8 lsp`, and the table of one file for an editor's
//! tab, `r8 table-server`; `r8 format` and `r8 lint`, which run no script; or `r8 convert`,
//! which writes the table of a file to another one.

mod browser;
mod channel;
mod convert;
mod interrupt;
#[cfg(feature = "kernel")]
mod kernel;
mod menu;
mod prompt;
mod question;
mod scripts;
mod system;
mod table_server;

use std::ffi::OsString;
use std::fmt::Display;
use std::io::{self, IsTerminal, Write};
use std::process::ExitCode;

use rtemis_r8::consent::OnCodeChange;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::layout::display_width;
use rtemis_r8::message::cut_text;
use rtemis_r8::progress;
use rtemis_r8::text::{
    ColorDepth, Facts, HostKind, OutputType, Theme, determine, encode_ansi, encode_plain,
};
use rtemis_r8_io::UserHashes;
use rtemis_r8_lang::SourceSpan;
use rtemis_r8_run::ConsentStore;
use rtemis_r8_shell::{
    ChangeAnswer, Failure, HelpTitle, ProgramCaller, ProgramOptions, Session, Sink, Value,
    asks_help, changed_script, fault_text, message_text, script_help, server,
};
use signal_hook::consts::{SIGINT, SIGTERM};

use crate::interrupt::{Ended, guarded, listen};

/// `run -> the place of its fault`: a [`server::Guard`] of the program.
fn fault_of(run: &mut dyn FnMut()) -> Option<String> {
    match guarded(run) {
        Ended::Whole(()) => None,
        Ended::Signal(_) => Some(String::new()),
        Ended::Fault(place) => Some(place),
    }
}

const USAGE: &str = "\
Usage: r8 [OPTION]... [FILE [--NAME=VALUE]...]
       r8 format [--check] FILE...
       r8 lint FILE...
       r8 convert [--overwrite] FILE [NEW]
       r8 lsp

Runs the statements of FILE. Without FILE, r8 starts a prompt, or runs the
statements that another program pipes to it. Only the prompt prints a line when
a name takes a value, such as `a: 1`. With `lsp`, r8 is the language server
that an editor starts; a file of that name is written `./lsp`.

The block `args` at the top of FILE declares the arguments that it takes, such as
`args {cutoff: double = 0.5}`, and `r8 study.r8 --cutoff=50` gives one a value.
Each argument stands after FILE with its name, an `=`, and the value, and one
without a default is required. `r8 study.r8 --help` lists the arguments of FILE
and runs nothing. A string is taken as you write it, so that
`--site=missing` gives the text \"missing\"; every other value is written as in
r8: `--strict=true`, `--sites='[\"north\", \"east\"]'`. Give no password and no other
secret this way, since other users of the computer can read a command line.

`r8 format` lays out each FILE in r8's one style, in place, and changes no
value, name, or comment. With `--check` it writes nothing and says which files
would change. The exit code is then 1 where a file would change.

`r8 lint` looks for mistakes in each FILE and runs none of it. It prints errors,
such as a name that has no value, and warnings of mistakes that run, such as
`age > age`. The exit code is 1 for both, and 0 for a warning about prose alone.

`r8 convert labs.csv labs.r8d` reads the table of FILE and writes it to NEW, and
says how large both files are and how long each step took. The ending of a name
gives its format: .csv, .tsv, .parquet, or .r8d, and FILE can also end in
.csv.gz or .tsv.gz. Without NEW, r8 writes `labs.r8d` beside `labs.csv`. FILE
stays as it is. Where NEW exists, only `--overwrite` replaces it. The exit code
is 1 where a file is not converted.

At the prompt:
  :help      explains the functions, and `:help filter` one of them
  :values    lists the names that hold a value
  :view      shows a table in a tab of VS Code, such as `:view labs`
  :log       lists the statements that ran
  :save      writes them to a file, such as `:save clean.r8`
  :run       runs the statements of a file and takes the names that it binds
  :rerun-all runs a statement and each step of its workflows again
  :hash      records a file, to tell when it changes, such as `:hash clean.r8`
  :title     gives the session a title, such as `:title Cleaning of the labs`
  :reset     removes every value and starts the session over
  :quit      ends r8, as Ctrl-D does
  Ctrl-C     clears the line, or stops the statement that runs
  ?          asks for help, such as `?filter`
  ;          goes to the system's shell, for a command such as `ls -l`;
             Backspace at an empty line, or Ctrl-C, goes back to r8

r8 asks before it runs a FILE that differs from the record that `:hash` made of
it. Where no terminal can answer, it runs nothing and the exit code is 2.

A workflow is a function of FILE whose steps start programs of this computer,
such as `samtools`. Before the first statement, r8 lists each program with its
path and asks once whether it may start them. After a `yes` it asks again only
where a call or the path of a program has changed. Where no terminal can answer,
it runs nothing and the exit code is 2.

A workflow writes its files into a folder of its own for each run, in `r8_runs`
beside FILE. Where r8 makes `r8_runs`, it adds a `.gitignore`, so that git
leaves the runs out. The name of a run holds the time of its start on your
clock.

A later run starts only the steps that differ. A step is the same where an
earlier run in the folder had the same programs, arguments, input files, and
variables of `env`; r8 then takes its result from that run. r8 does not compare
the libraries that a program loads, files that no step names, other variables,
what a program reads from the network, or an output that differs each time, as
one of random numbers or of several threads. `--rerun-all` starts every step.

Where a program has changed since a step ran, r8 asks once, when the workflow is
called, whether to run such steps again or to keep their results. Where no
terminal can answer, the run ends there and the exit code is 2.

Options, in any order before FILE:
  --allow-changed      runs a changed FILE without a question, and says what
                       differs
  --allow-programs     lets the workflows of this run start programs without a
                       question, and keeps no answer
  --rerun-all          runs each step of a workflow, also where r8 has its result
  --on-code-change=rerun
                       runs a step again where its program has changed
  --on-code-change=keep
                       keeps the result of such a step for this run
  --runs-dir FOLDER    writes the runs into FOLDER in place of `r8_runs`
  -q, --quiet          starts the prompt without the logo and the versions
  --help               prints this text
  --version            prints the version

The variable R8_RUNS_DIR names the folder of the runs for every call of r8, and
`--runs-dir` stands above it.
The variable NO_COLOR, set to any value, turns off the colors of the prompt.
";

/// The text of `r8 --help`.
fn usage() -> String {
    let usage = USAGE.trim_end();
    if !cfg!(feature = "kernel") {
        return usage.to_string();
    }
    usage
        .replacen("       r8 lsp\n", "       r8 lsp\n       r8 kernel install\n", 1)
        .replacen(
            "\nAt the prompt:",
            "\n`r8 kernel install` lets Jupyter start r8 for a notebook. It writes a file into your\n\
             folder of Jupyter's kernels, and says where.\n\nAt the prompt:",
            1,
        )
}

/// The text of `r8 kernel --help`.
#[cfg(feature = "kernel")]
const KERNEL_USAGE: &str = "\
Usage: r8 kernel install
       r8 kernel FILE

`r8 kernel install` lets JupyterLab, VS Code, and Quarto start r8 for a
notebook. It writes a file into your folder of Jupyter's kernels, and says
where. It also adds to JupyterLab the viewer that opens a table in a tab. Run
it again after you move r8 to another folder, and after you update r8.

Jupyter itself runs `r8 kernel FILE`, with a file that it writes, when you
open a notebook.

To take r8 out of Jupyter, run `jupyter kernelspec remove r8`, or delete the
folder of the file that `r8 kernel install` names. Delete the folder of the
viewer, which it names too.";

/// Prints `text` and a line break on standard output. A reader that closes the
/// pipe, such as `head`, ends no session.
fn print_line(text: impl Display) {
    let _ = writeln!(io::stdout(), "{text}");
}

/// Prints `text` and a line break on standard error, whose closed pipe ends no
/// session either.
fn print_message(text: impl Display) {
    let _ = writeln!(io::stderr(), "{text}");
}

/// Values on standard output, and messages on standard error.
#[derive(Default)]
struct Terminal {
    /// Whether the line of each binding is printed.
    bindings: bool,
    /// Whether the header of a table holds a plot of each column.
    plots: bool,
    /// The width of the line of a read that stands on the terminal.
    shown: usize,
}

impl Terminal {
    /// The text of `value`. At a terminal, a table and a structure take the terminal's width, and
    /// R8's colors where the terminal shows them.
    fn styled(&self, value: &Value) -> String {
        if !matches!(
            value,
            Value::Table(_) | Value::Type(_) | Value::Structure(..) | Value::Distributions(..)
        ) || !io::stdout().is_terminal()
        {
            return value.text();
        }
        let table = value.layout_with(width(), self.plots);
        match colors() {
            Some(depth) => encode_ansi(&table, &Theme::rtemis(), depth),
            None => encode_plain(&table),
        }
    }
}

/// The colors of the terminal at the standard output, and `None` where it takes
/// none.
fn colors() -> Option<ColorDepth> {
    let set = |name| std::env::var_os(name).filter(|v| !v.is_empty());
    let depth = set("COLORTERM").filter(|v| v == "truecolor" || v == "24bit");
    let facts = Facts {
        no_color: set("NO_COLOR").is_some() || set("TERM").is_some_and(|t| t == "dumb"),
        knitr: false,
        host: HostKind::Other,
        terminal: true,
        truecolor: depth.is_some(),
    };
    match determine(&facts) {
        (OutputType::Ansi, depth) => Some(depth),
        _ => None,
    }
}

/// The characters in a line of the terminal at the time of the call, and 80 where
/// the terminal states none.
///
/// `size()` alone starts the program `tput` twice where there is no terminal.
fn width() -> usize {
    use crossterm::terminal::{size, window_size};
    let columns = match cfg!(windows) {
        true => size().map(|(columns, _)| columns),
        false => window_size().map(|w| w.columns),
    };
    match columns {
        Ok(columns) if columns > 0 => usize::from(columns),
        _ => 80,
    }
}

impl Sink for Terminal {
    fn value(&mut self, value: &Value, _: SourceSpan) {
        print_line(self.styled(value));
    }

    fn binding(&mut self, line: &Diagnostic, at: SourceSpan) {
        if self.bindings {
            self.message(line, at);
        }
    }

    fn title(&mut self, title: &HelpTitle, _: SourceSpan) {
        print_line(prompt::painted(&title.text()));
    }

    fn message(&mut self, message: &Diagnostic, _: SourceSpan) {
        print_message(message_text(message));
    }

    fn ask(&mut self, text: &str) -> Option<bool> {
        question::can_ask().then(|| question::start(text))
    }

    fn ask_change(&mut self, text: &str) -> ChangeAnswer {
        match question::can_ask() {
            true => question::change(text),
            false => ChangeAnswer::NoTerminal,
        }
    }

    /// Draws the line on the terminal at the standard error, over the one before.
    fn progress(&mut self, line: &str) {
        let is_dumb = std::env::var_os("TERM").is_some_and(|t| t == "dumb");
        if is_dumb || !io::stderr().is_terminal() {
            return;
        }
        // A character in the last column of a terminal can begin the next line.
        let line = cut_text(line, width() - 1);
        let new = display_width(&line);
        let text = match new {
            0 => progress::clear(self.shown),
            _ => progress::redraw(&line, new, self.shown),
        };
        self.shown = new;
        let _ = io::stderr().write_all(text.as_bytes());
    }

    fn is_interrupted(&mut self) -> bool {
        interrupt::is_asked()
    }
}

fn main() -> ExitCode {
    let mut arguments: Vec<_> = std::env::args_os().skip(1).collect();
    let Some(Options {
        quiet,
        allows_changed,
        mut programs,
    }) = options(&mut arguments, io::stdin().is_terminal())
    else {
        print_message(usage());
        return ExitCode::from(2);
    };
    let text = match &arguments[..] {
        [] if io::stdin().is_terminal() => {
            prompt::prompt(quiet, programs);
            return ExitCode::SUCCESS;
        }
        [] => io::read_to_string(io::stdin()).map_err(|e| format!("the standard input: {e}")),
        [a] if a == "--help" => {
            print_line(usage());
            return ExitCode::SUCCESS;
        }
        [a] if a == "--version" => {
            print_line(concat!("r8 ", env!("CARGO_PKG_VERSION")));
            return ExitCode::SUCCESS;
        }
        [a] if a == "lsp" => {
            return match server::serve(fault_of) {
                Ok(true) => ExitCode::SUCCESS,
                Ok(false) => ExitCode::FAILURE,
                Err(e) => {
                    print_message(e);
                    ExitCode::from(2)
                }
            };
        }
        // An editor alone starts it, so that the help leaves it out.
        [a, path] if a == "table-server" => {
            return match table_server::serve(&path.to_string_lossy()) {
                Ok(()) => ExitCode::SUCCESS,
                Err(e) => {
                    print_message(e);
                    ExitCode::from(2)
                }
            };
        }
        #[cfg(feature = "kernel")]
        [a, b] if a == "kernel" && b == "install" => {
            return match kernel::install() {
                Ok(told) => {
                    print_line(told);
                    ExitCode::SUCCESS
                }
                Err(e) => {
                    print_message(e);
                    ExitCode::FAILURE
                }
            };
        }
        #[cfg(feature = "kernel")]
        [a, rest @ ..] if a == "kernel" && rest.last().is_some_and(|l| l == "--help") => {
            print_line(KERNEL_USAGE);
            return ExitCode::SUCCESS;
        }
        #[cfg(feature = "kernel")]
        [a, file] if a == "kernel" && !file.to_string_lossy().starts_with('-') => {
            return match kernel::serve(file.as_ref()) {
                Ok(never) => match never {},
                Err(e) => {
                    print_message(e);
                    ExitCode::from(2)
                }
            };
        }
        #[cfg(feature = "kernel")]
        [a, ..] if a == "kernel" => {
            print_message(KERNEL_USAGE);
            return ExitCode::from(2);
        }
        [a, files @ ..] if a == "format" && scripts::is_format(files) => {
            return ExitCode::from(scripts::format(files));
        }
        [a, files @ ..] if a == "lint" && scripts::are_files(files) => {
            return ExitCode::from(scripts::lint(files));
        }
        [a, rest @ ..] if a == "convert" && convert::asked(rest).is_some() => {
            let asked = convert::asked(rest).expect("files");
            listen(&[SIGINT, SIGTERM]);
            return status(guarded(|| convert::convert(&asked)));
        }
        [file, ..] if !is_word(file) => {
            std::fs::read_to_string(file).map_err(|e| format!("{}: {e}", file.to_string_lossy()))
        }
        _ => {
            print_message(usage());
            return ExitCode::from(2);
        }
    };
    let text = match text {
        Ok(text) => text,
        Err(e) => {
            print_message(format_args!("r8 could not read {e}"));
            return ExitCode::from(2);
        }
    };
    let words = arguments.iter().skip(1);
    let words: Vec<_> = words.map(|w| w.to_string_lossy().into_owned()).collect();
    if let [file, ..] = &arguments[..]
        && asks_help(&words)
    {
        let text = text.strip_prefix('\u{feff}').unwrap_or(&text);
        return match script_help(text, "r8", &file.to_string_lossy(), width()) {
            Ok(help) => {
                print_line(help);
                ExitCode::SUCCESS
            }
            Err(f) => {
                print_message(message_text(&f.error));
                ExitCode::FAILURE
            }
        };
    }
    if let [file, ..] = &arguments[..]
        && let Err(e) = allowed(file.as_ref(), &text, allows_changed)
    {
        print_message(e);
        return ExitCode::from(2);
    }
    // Some editors write a byte-order mark before the text.
    let text = text.strip_prefix('\u{feff}').unwrap_or(&text);
    let mut session = match &arguments[..] {
        [] => {
            programs.caller = ProgramCaller::Input;
            Session::new()
        }
        [file, ..] => {
            programs.caller = ProgramCaller::Script(file.to_string_lossy().into_owned());
            let mut session = Session::of_file();
            session.set_script(file.as_ref());
            session
        }
    };
    session.keep_hashes(Box::new(UserHashes::of_user()));
    session.set_program_options(programs);
    if let [file, ..] = &arguments[..] {
        let file = file.to_string_lossy();
        if let Err(errors) = session.take_arguments(text, &words, &file, &mut Terminal::default()) {
            errors.iter().for_each(|e| print_message(message_text(e)));
            return ExitCode::from(2);
        }
    }
    if let Err(e) = session.ask_before(text, &mut Terminal::default()) {
        let file = arguments.first().map(|f| f.to_string_lossy());
        print_message(e.text(file.as_deref()));
        return ExitCode::from(2);
    }
    // A signal ends the statement that runs, which removes its unfinished file.
    listen(&[SIGINT, SIGTERM]);
    let mut is_open = false;
    let ended = status(interrupt::by_signal(guarded(|| {
        let ran = told(session.run(text, &mut Terminal::default()));
        // A question that no one answered is the run's to settle, by an option.
        is_open = matches!(&ran, Err(f) if f.error.code == "programs_changed");
        ran.is_ok()
    })));
    if is_open { ExitCode::from(2) } else { ended }
}

/// What the options before a command or a file state.
#[derive(Default)]
struct Options {
    quiet: bool,
    allows_changed: bool,
    programs: ProgramOptions,
}

/// `(arguments, whether the standard input is a terminal) -> options`: takes the options from
/// the front of `arguments`, in any order. `None` where one lacks its folder, or does not
/// belong to what follows.
fn options(arguments: &mut Vec<OsString>, is_terminal: bool) -> Option<Options> {
    let mut options = Options::default();
    options.programs.store = ConsentStore::of_user();
    while let Some(first) = arguments.first() {
        match &*first.to_string_lossy() {
            "-q" | "--quiet" => options.quiet = true,
            "--allow-changed" => options.allows_changed = true,
            "--allow-programs" => options.programs.allows_all = true,
            "--rerun-all" => options.programs.rerun_all = true,
            word if let Some(answer) = word.strip_prefix("--on-code-change=") => {
                options.programs.on_code_change = Some(OnCodeChange::of(answer)?);
            }
            "--runs-dir" => {
                let folder = arguments.get(1).filter(|f| !f.is_empty())?;
                options.programs.runs = Some(std::path::absolute(folder).ok()?);
                arguments.remove(1);
            }
            _ => break,
        }
        arguments.remove(0);
    }
    let Options {
        allows_changed,
        programs,
        ..
    } = &options;
    let of_run = programs.allows_all || programs.rerun_all || programs.on_code_change.is_some();
    let belongs = match &arguments[..] {
        [file, ..] if !is_word(file) => true,
        // The prompt asks, and the standard input is no script with a record.
        [] => !allows_changed && !(of_run && is_terminal),
        _ => !allows_changed && !of_run && programs.runs.is_none(),
    };
    belongs.then_some(options)
}

/// The status of a run: 0 where it succeeded and 1 where it did not. A signal that ended it
/// gives its number added to 128, and a fault of r8 gives 101.
fn status(ended: Ended<bool>) -> ExitCode {
    match ended {
        Ended::Whole(true) => ExitCode::SUCCESS,
        Ended::Whole(false) => ExitCode::FAILURE,
        Ended::Signal(signal) => ExitCode::from(128 + signal as u8),
        Ended::Fault(place) => {
            print_message(fault_text(&place, false));
            ExitCode::from(101)
        }
    }
}

/// Whether the argument `a` is an option or a command of r8, and names no file.
fn is_word(a: &std::ffi::OsStr) -> bool {
    let commands = ["format", "lint", "convert", "lsp"];
    commands.iter().any(|c| a == *c) || a.to_string_lossy().starts_with('-')
}

/// Whether the script `file` of the text `text` may run: one that differs from its record needs
/// the option `--allow-changed` or an answer at the terminal.
fn allowed(file: &std::path::Path, text: &str, allows_changed: bool) -> Result<(), String> {
    let Some(changed) = changed_script(&file.to_string_lossy(), file, text)? else {
        return Ok(());
    };
    if allows_changed {
        print_message(changed.text());
        return Ok(());
    }
    match question::can_ask() {
        true => question::ask(&changed),
        false => Err(changed.refusal_without_terminal()),
    }
}

/// Prints the error that ended a text, and gives `ran` back.
fn told(ran: Result<(), Box<Failure>>) -> Result<(), Box<Failure>> {
    if let Err(failure) = &ran {
        print_message(message_text(&failure.error));
    }
    ran
}
