//! The prompt: statements read from a terminal, each run where it is whole.

use std::borrow::Cow;
use std::io::{self, IsTerminal, Write};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering::Relaxed};
use std::sync::{Arc, Mutex, PoisonError};
use std::time::{Duration, Instant};

use crossterm::event::{Event, KeyCode, KeyEvent, KeyModifiers};
use crossterm::terminal::enable_raw_mode;
use reedline::{
    AutoPairAction, AutoPairContext, AutoPairs, Color, ColumnarMenu, Completer, CompletionResult,
    EditCommand, EditMode, Emacs, FileBackedHistory, Highlighter, History, HistoryItem,
    HistoryItemId, HistorySessionId, MenuBuilder, PromptEditMode, PromptHistorySearch,
    PromptHistorySearchStatus, Reedline, ReedlineEvent, ReedlineMenu, ReedlineRawEvent,
    SearchQuery, Signal, Span, StyledText, Suggestion, ValidationResult, Validator,
    default_emacs_keybindings,
};
use rtemis_r8::text::escape_controls;
use rtemis_r8_io::UserHashes;
use rtemis_r8_shell::{
    Command, HelpPart, HelpText, Highlight, ProgramOptions, Session, editing, no_editor_text,
    server::files::Reads as Files, stopped_text,
};
use signal_hook::consts::SIGINT;

use crate::channel::{Channel, Ran, Told};
#[cfg(unix)]
use crate::interrupt::end_with_terminal;
use crate::interrupt::{Ended, guarded, listen, or_else, within_terminal};
use crate::menu::Completions;
use crate::question::ask;
use crate::system::System;
use crate::{Terminal, fault_text, print_line, print_message, told};

/// What stands before the first line of a statement.
const FIRST: &str = "r8> ";
/// What stands before each further line.
const FURTHER: &str = "  > ";
/// What stands before a command of the system's shell.
const SHELL: &str = "shell> ";
/// What stands before a question for help.
const HELP: &str = "help> ";
/// The commands of the prompt, each with what it does.
const COMMANDS: [(&str, &str); 12] = [
    (":help", "explains the functions"),
    (":values", "lists the names and their values"),
    (":view", "shows a table in a tab of VS Code"),
    (":log", "lists the statements that ran"),
    (":save", "writes the statements to a file"),
    (":run", "runs the statements of a file"),
    (":rerun-all", "runs a workflow's steps again"),
    (":hash", "records a file, to tell when it changes"),
    (":title", "gives the session a title"),
    (":reset", "removes every value and starts over"),
    (":distributions", "plots each column in a table's header"),
    (":quit", "ends r8"),
];
/// The name of the menu of completions, which the key Tab opens.
const MENU: &str = "completions";

/// What the line of the prompt is.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
enum Reads {
    /// Statements of r8, or a command of the prompt.
    #[default]
    R8,
    /// The topic of one question for help, after `?` at an empty line.
    Help,
    /// A command of the system's shell, after `;` at an empty line.
    Shell,
}

/// The columns up to which a table is known while a line is typed: each key follows the
/// line again.
const WIDEST: usize = 10_000;

/// The time that a key waits for the columns of a file that the line names. The next key
/// shows those that come later.
const PATIENCE: Duration = Duration::from_millis(20);

/// What the parts of the editor share: what the line is, and what the key Tab
/// completes.
#[derive(Default)]
struct Mode {
    reads: Mutex<Reads>,
    /// Whether the line is empty, as it was last drawn and no key since changed.
    empty: AtomicBool,
    /// The keys of the read at hand, all parsed before the line is drawn again.
    keys: AtomicUsize,
    /// Whether the menu of completions was open before those keys.
    menu: AtomicBool,
    /// Whether the keys go to the search of the session's lines by Ctrl-R.
    search: AtomicBool,
    /// Whether the last key was Enter or Ctrl-C, whose drawing stays above the next prompt,
    /// without the line's type and without the marks of two brackets.
    is_left: AtomicBool,
    /// The session that follows the line that is typed.
    typed: Mutex<Session>,
    /// The columns of the files that the lines name.
    files: Files,
    /// The session, and the line and its cursor as they were last drawn.
    line: Mutex<(Session, String, usize)>,
}

impl Mode {
    fn reads(&self) -> Reads {
        *self.reads.lock().unwrap_or_else(PoisonError::into_inner)
    }

    fn read(&self, to: Reads) {
        *self.reads.lock().unwrap_or_else(PoisonError::into_inner) = to;
    }

    /// What the line `text` can go on with at the byte `cursor`, and nothing for a
    /// command of the system's shell.
    fn suggestions(&self, session: &Session, text: &str, cursor: usize) -> Vec<Suggestion> {
        match self.reads() {
            Reads::R8 => suggestions(session, text, cursor),
            Reads::Help => {
                let mut found = suggestions(session, &question(text), cursor + 1);
                for s in &mut found {
                    s.span = Span::new(s.span.start - 1, s.span.end - 1);
                }
                found
            }
            Reads::Shell => Vec::new(),
        }
    }

    fn typed(&self) -> std::sync::MutexGuard<'_, Session> {
        self.typed.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// The type of what the line as it was last drawn gives, and nothing for a command.
    fn type_of_line(&self) -> String {
        if self.reads() != Reads::R8 || self.is_left.load(Relaxed) || self.search.load(Relaxed) {
            return String::new();
        }
        let text = self.line().1.clone();
        if is_command(text.trim()) {
            return String::new();
        }
        or_else(String::new(), || {
            let typed = self.typed();
            let line = typed.type_of_text(&text);
            // The file that the line names is read in a thread beside this one.
            let start = Instant::now();
            while self.files.is_reading() && start.elapsed() < PATIENCE {
                std::thread::sleep(Duration::from_millis(1));
            }
            match self.files.take_change() {
                true => typed.type_of_text(&text),
                false => line,
            }
        })
    }

    fn line(&self) -> std::sync::MutexGuard<'_, (Session, String, usize)> {
        self.line.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// Whether the line as it was last drawn, with `typed` at its cursor, has a
    /// completion, without which no menu opens or stays open.
    fn has_completion(&self, typed: Option<char>) -> bool {
        let (session, text, cursor) = &*self.line();
        let (mut text, mut cursor) = (text.clone(), *cursor);
        if let Some(c) = typed {
            text.insert(cursor, c);
            cursor += c.len_utf8();
        }
        !self.suggestions(session, &text, cursor).is_empty()
    }

    /// What the key `code` does to a line of r8 beyond the editor's own keys: Enter
    /// indents the line that it starts, and a closing bracket and Backspace step back in
    /// the leading spaces. `None` leaves the key to the editor.
    fn edits(&self, code: KeyCode, modifiers: KeyModifiers) -> Option<Vec<EditCommand>> {
        let (_, text, cursor) = &*self.line();
        let cursor = *cursor;
        let removed = |n| vec![EditCommand::Backspace; n];
        let is_plain = modifiers == KeyModifiers::NONE;
        let starts = match (code, modifiers) {
            (KeyCode::Enter, KeyModifiers::ALT | KeyModifiers::SHIFT) => true,
            (KeyCode::Enter, KeyModifiers::NONE) | (KeyCode::Char('j'), KeyModifiers::CONTROL) => {
                starts_line(text, cursor)
            }
            _ => false,
        };
        if starts {
            let (inserted, moved) = editing::new_line(text, cursor);
            let position = cursor + moved;
            let select = false;
            return Some(vec![
                EditCommand::InsertString(inserted),
                EditCommand::MoveToPosition { position, select },
            ]);
        }
        match code {
            KeyCode::Backspace if is_plain => {
                let step = editing::step_of_backspace(text, cursor);
                (step > 0).then(|| removed(step))
            }
            KeyCode::Char(c @ (')' | ']' | '}')) => {
                let step = editing::step_of_closer(text, cursor);
                let mut edits = removed(step);
                edits.push(EditCommand::InsertChar(c));
                (step > 0).then_some(edits)
            }
            _ => None,
        }
    }
}

/// Reads and runs statements until `:quit`, Ctrl-D, or the end of the input. A
/// line that leaves a statement open is read on with the next. A terminal that
/// takes no cursor movement (`TERM=dumb`), or a standard output or error that is
/// no terminal, has its lines read without the editor. The banner stands first,
/// but where `quiet`, at `TERM=dumb`, and where the output is no terminal.
pub fn prompt(quiet: bool, options: ProgramOptions) {
    // SAFETY: this is the program's first thread, and it has started no other.
    let mut channel = unsafe { Channel::open() };
    listen(&[SIGINT]);
    #[cfg(unix)]
    end_with_terminal();
    let dumb = std::env::var_os("TERM").is_some_and(|t| t == "dumb");
    if !quiet && !dumb && io::stdout().is_terminal() {
        print_line(rtemis_r8_shell::banner(crate::width(), crate::colors()));
    }
    if dumb || !io::stdout().is_terminal() || !io::stderr().is_terminal() {
        read_plain(&mut channel, options);
    } else if let Err(e) = read_edited(&mut channel, options) {
        print_message(format_args!("r8 could not read the terminal: {e}"));
    }
    // The terminal goes back to the title that it gives itself.
    show_title(&mut channel, None);
    channel.close();
}

/// The session of the prompt, whose workflows start programs by `options`.
fn session(options: ProgramOptions) -> Session {
    let mut session = Session::new();
    session.keep_hashes(Box::new(UserHashes::of_user()));
    session.set_program_options(options);
    session
}

/// Reads through the editor, which keeps the lines of the session in memory
/// alone.
fn read_edited(channel: &mut Channel, options: ProgramOptions) -> io::Result<()> {
    let mut session = session(options);
    let mut system = System::default();
    let mode = Arc::new(Mode::default());
    let mut editor = Reedline::create()
        .with_validator(Box::new(Whole(mode.clone())))
        .with_edit_mode(Box::new(Keys {
            emacs: Emacs::new(keys()),
            mode: mode.clone(),
            is_selected: false,
        }))
        .with_auto_pairs(AutoPairs::new(editing::PAIRS))
        .with_history(Box::new(Lines {
            mode: mode.clone(),
            r8: FileBackedHistory::default(),
            shell: FileBackedHistory::default(),
            help: FileBackedHistory::default(),
        }))
        .with_ansi_colors(colors(std::env::var_os("NO_COLOR").as_deref()))
        .with_menu(ReedlineMenu::EngineCompleter(Box::new(Completions(
            ColumnarMenu::default()
                .with_name(MENU)
                .with_marker(FIRST)
                .with_word_chars("_\"./"),
        ))))
        // The one completion, and the start that all have, need no choice.
        .with_quick_completions(true)
        .with_partial_completions(true)
        .use_bracketed_paste(true);
    loop {
        // A copy of a session shares its tables.
        editor = editor.with_highlighter(Box::new(Colors(session.clone(), mode.clone())));
        editor = editor.with_completer(Box::new(Names(session.clone(), mode.clone())));
        mode.line().0 = session.clone();
        // `cd` can have changed the directory.
        let folder = std::env::current_dir().unwrap_or_default();
        *mode.typed() = (session.without_rows(WIDEST)).with_files(mode.files.in_folder(folder));
        // The editor sets this mode at each line, and ends it after each.
        enable_raw_mode()?;
        channel.stands();
        match editor.read_line(&Marks(mode.clone()))? {
            Signal::Success(text) if mode.reads() == Reads::Shell => system.run(&text),
            Signal::Success(text) if mode.reads() == Reads::Help => {
                mode.read(Reads::R8);
                enter(&mut session, &mut system, channel, &question(&text));
            }
            Signal::Success(text) if !enter(&mut session, &mut system, channel, &text) => {
                return Ok(());
            }
            Signal::Success(_) => {}
            Signal::CtrlD if mode.reads() == Reads::R8 => return Ok(()),
            // Ctrl-C leaves the text and starts the next line, of r8.
            _ => mode.read(Reads::R8),
        }
    }
}

/// Reads line by line from the standard input, which the question of [`ask()`] reads as well.
fn read_plain(channel: &mut Channel, options: ProgramOptions) {
    let mut session = session(options);
    let mut system = System::default();
    let mut text = String::new();
    loop {
        let mark = if text.is_empty() { FIRST } else { FURTHER };
        let _ = write!(io::stdout(), "{mark}");
        let _ = io::stdout().flush();
        if text.is_empty() {
            channel.stands();
        }
        let ended = !matches!(io::stdin().read_line(&mut text), Ok(1..));
        if (is_whole(&text) || ended)
            && !enter(
                &mut session,
                &mut system,
                channel,
                &std::mem::take(&mut text),
            )
        {
            return;
        }
        if ended {
            print_line("");
            return;
        }
    }
}

/// Runs `text`, a command of the prompt, one of the system's shell after `;`, or
/// statements, and gives whether the prompt goes on. A fault of r8 ends the
/// statement alone.
pub fn enter(
    session: &mut Session,
    system: &mut System,
    channel: &mut Channel,
    text: &str,
) -> bool {
    if Command::of(text) == Some(Command::Quit) {
        return false;
    }
    if Command::of(text) != Some(Command::Reset) {
        session.forget_reset();
    }
    channel.begin(text);
    match guarded(|| answer(session, system, channel, text)) {
        Ended::Whole(()) => {}
        Ended::Signal(_) => {
            let told = stopped_text();
            print_message(&told);
            channel.broke(text, "interrupted", &told, &told, None);
        }
        Ended::Fault(place) => {
            let told = fault_text(&place, true);
            print_message(&told);
            let first = told.lines().next().unwrap_or_default();
            channel.broke(text, "failed", first, &told, None);
        }
    }
    channel.end(session);
    true
}

/// The color of a part of r8's text, one of the terminal's own sixteen, which its theme
/// makes legible. A type has the color of a word of the grammar, which is bold.
fn color_of(part: Highlight) -> Color {
    match part {
        Highlight::String => Color::Green,
        Highlight::Number | Highlight::Constant => Color::Cyan,
        Highlight::Word | Highlight::Type => Color::Purple,
        Highlight::Function => Color::Blue,
        // A parameter is a name that holds a value too.
        Highlight::SessionValue | Highlight::Parameter => Color::Yellow,
        Highlight::Unknown | Highlight::Error => Color::Red,
        _ => Color::Default,
    }
}

/// `help` in its colors and weights at a terminal, the weights alone where `NO_COLOR`
/// asks for no color, and plain at `TERM=dumb` and where the output is no terminal.
pub(crate) fn painted(help: &HelpText) -> String {
    if !io::stdout().is_terminal() || std::env::var_os("TERM").is_some_and(|t| t == "dumb") {
        return help.to_string();
    }
    let has_colors = crate::colors().is_some();
    let paint = |(part, text): &(HelpPart, String)| {
        let color = match part {
            HelpPart::Function => color_of(Highlight::Function),
            // An argument has the color of a name that holds a value.
            HelpPart::Argument => color_of(Highlight::SessionValue),
            HelpPart::Code(part) => color_of(*part),
            _ => Color::Default,
        };
        let mut style = match part {
            HelpPart::Strong | HelpPart::Argument => color.bold(),
            // A terminal can draw a bold blue as its bright blue, a gray in some themes.
            HelpPart::Function if !has_colors => color.bold(),
            HelpPart::Muted => color.dimmed(),
            HelpPart::Code(Highlight::Word) => color.bold(),
            _ => color.normal(),
        };
        style.foreground = Some(color).filter(|c| has_colors && *c != Color::Default);
        style.paint(text).to_string()
    };
    let lines = help.lines.iter();
    let lines = lines.map(|line| line.iter().map(paint).collect::<String>());
    lines.collect::<Vec<_>>().join("\n")
}

/// Runs `text` as [`enter()`] does, and prints what it gives.
fn answer(session: &mut Session, system: &mut System, channel: &mut Channel, text: &str) {
    // A line that is pasted, or read without the editor.
    if let Some(command) = text.trim().strip_prefix(';') {
        return system.run(command);
    }
    let command = Command::of(text);
    if let Some(help) = command.and_then(|c| c.function_help(session))
        && channel.help(&help)
    {
        return;
    }
    if let Some(help) = command.and_then(|c| c.help(session)) {
        return match help {
            Ok(text) => print_line(painted(&text)),
            Err(text) => print_message(text),
        };
    }
    match command {
        Some(Command::Values) => print_line(session.values(crate::width()).trim_end()),
        Some(Command::View(text)) => view(session, channel, text),
        Some(Command::Log) => print_line(session.log().text().trim_end()),
        Some(Command::Save(arguments)) => match session.save(arguments, system.commands) {
            Ok(message) | Err(message) => print_message(message),
        },
        Some(Command::Run(file)) => {
            let terminal = Terminal {
                bindings: false,
                plots: session.plots(),
                ..Terminal::default()
            };
            let mut sink = Ran {
                terminal,
                channel: &mut *channel,
                script: None,
                drawn: None,
            };
            let ran = session.log().entries().len();
            match within_terminal(|| session.run_file(file, &mut sink, &mut ask)) {
                Ok(message) | Err(message) => print_message(message),
            }
            channel.gained(session, ran);
        }
        Some(Command::Hash(file)) => match session.hash_file(file) {
            Ok(message) | Err(message) => print_message(message),
        },
        Some(Command::Title(title)) => {
            print_message(session.set_title(title));
            show_title(channel, session.title());
        }
        Some(Command::Reset) => match session.reset(true) {
            Ok(message) => {
                system.commands = 0;
                channel.reset();
                show_title(channel, None);
                print_message(message);
            }
            Err(message) => print_message(message),
        },
        Some(Command::Distributions(argument)) => match session.set_plots(argument) {
            Ok(message) | Err(message) => print_message(message),
        },
        _ => {
            let terminal = Terminal {
                bindings: true,
                plots: session.plots(),
                ..Terminal::default()
            };
            let mut sink = Told {
                terminal,
                channel,
                text,
                drawn: None,
            };
            let ran = within_terminal(|| match command {
                Some(Command::RerunAll(_)) => told(session.rerun_all(text, &mut sink)),
                _ => told(session.run(text, &mut sink)),
            });
            if let Err(failure) = ran {
                channel.failed(text, &failure);
            }
            // A block `metadata` in the text can state another one.
            show_title(channel, session.title());
        }
    }
}

/// Gives the tab of the terminal the title of the session, by the editor that holds the
/// terminal, or by the terminal's own sequence (OSC 2); `None` takes it away. The channel
/// knows which title the tab has, so that no title is taken from a tab that got none. At
/// `TERM=dumb`, and where the output is no terminal, nothing is written.
fn show_title(channel: &mut Channel, title: Option<&str>) {
    if !channel.title(title) || channel.is_open() {
        return;
    }
    if io::stdout().is_terminal() && std::env::var_os("TERM").is_none_or(|t| t != "dumb") {
        let title = title.map_or(String::new(), |t| format!("r8: {t}"));
        let _ = write!(io::stdout(), "\x1b]2;{title}\x07");
        let _ = io::stdout().flush();
    }
}

/// Shows the table that `text` gives in a tab of the editor.
fn view(session: &Session, channel: &mut Channel, text: &str) {
    // Without a table there is a mistake to correct first, also at a terminal of no editor.
    let table = within_terminal(|| {
        session.view(
            text,
            &mut Terminal {
                bindings: false,
                plots: false,
                ..Terminal::default()
            },
        )
    });
    match table {
        Ok(_) if !channel.is_open() => print_message(no_editor_text(text)),
        Ok(table) => channel.view(text, table),
        Err(message) => print_message(message),
    }
}

/// `":view labs" -> 6`: where the text of r8 stands in a command that takes one.
fn start_of_code(text: &str) -> Option<usize> {
    let name = match Command::of(text)? {
        Command::View(_) => ":view",
        Command::RerunAll(_) => ":rerun-all",
        _ => return None,
    };
    let after = text.find(name)? + name.len();
    let space = text[after..].chars().next()?.len_utf8();
    Some(after + space)
}

/// `"filter" -> "?filter"`: the line of r8 that asks for the help of `topic`.
fn question(topic: &str) -> String {
    format!("?{topic}")
}

/// Whether `text` is a command of the prompt, or statements that no further line
/// continues.
fn is_whole(text: &str) -> bool {
    let text = match Command::of(text) {
        Some(Command::RerunAll(statement)) => statement,
        _ => text,
    };
    is_command(text)
        || or_else(true, || {
            !rtemis_r8_lang::parse(text).is_err_and(|e| e.is_incomplete())
        })
}

/// Whether `text` is a command of the prompt and no statement.
fn is_command(text: &str) -> bool {
    text.trim_start().starts_with([':', ';', '?'])
}

/// Whether the key Enter at the byte `cursor` of `text` starts a new line: the
/// statements go on, or do so before the closing brackets after the cursor.
fn starts_line(text: &str, cursor: usize) -> bool {
    !is_whole(text) || !is_command(text) && editing::is_open_before_closers(text, cursor)
}

/// Whether the prompt has colors, by the value of `NO_COLOR`: any but an empty one
/// leaves them out.
fn colors(no_color: Option<&std::ffi::OsStr>) -> bool {
    no_color.is_none_or(std::ffi::OsStr::is_empty)
}

/// Ends the input at the key Enter where [`is_whole()`] holds.
struct Whole(Arc<Mode>);

impl Validator for Whole {
    fn validate(&self, text: &str) -> ValidationResult {
        match self.0.reads() != Reads::R8 || is_whole(text) {
            true => ValidationResult::Complete,
            false => ValidationResult::Incomplete,
        }
    }
}

/// The keys of Emacs, with Tab for the menu of completions and its next line, and
/// Shift-Tab for the line before.
fn keys() -> reedline::Keybindings {
    let mut keys = default_emacs_keybindings();
    let open = ReedlineEvent::UntilFound(vec![
        ReedlineEvent::Menu(MENU.into()),
        ReedlineEvent::MenuNext,
    ]);
    keys.add_binding(KeyModifiers::NONE, KeyCode::Tab, open);
    keys.add_binding(
        KeyModifiers::SHIFT,
        KeyCode::BackTab,
        ReedlineEvent::MenuPrevious,
    );
    keys
}

/// What the line can go on with.
struct Names(Session, Arc<Mode>);

impl Completer for Names {
    fn complete(&mut self, text: &str, cursor: usize) -> CompletionResult {
        match self.1.suggestions(&self.0, text, cursor) {
            // The menu draws nothing, where it would state in the editor's words
            // that an empty answer holds no records.
            found if found.is_empty() => CompletionResult::Pending,
            found => CompletionResult::fresh(found),
        }
    }
}

/// What the line `text` of r8 can go on with at the byte `cursor`: the functions
/// that have help where it asks for help, the commands after `:`, and otherwise
/// what its statement takes.
/// A fault of r8 gives none.
fn suggestions(session: &Session, text: &str, cursor: usize) -> Vec<Suggestion> {
    or_else(Vec::new(), || {
        if let Some(found) = help_topics(text, cursor) {
            return found;
        }
        let (before, after) = text.split_at_checked(cursor).unwrap_or_default();
        let start = before.len() - before.trim_start().len();
        let typed = &before[start..];
        if let Some(Command::Distributions(argument)) = Command::of(typed)
            && after.is_empty()
        {
            let states = ["on", "off"].into_iter();
            let state = |state: &str| Suggestion {
                span: Span::new(cursor - argument.len(), cursor),
                value: state.to_string(),
                ..Suggestion::default()
            };
            let fits = |s: &&str| typed.contains(' ') && s.starts_with(argument);
            return states.filter(fits).map(state).collect();
        }
        if typed.starts_with(':') && !typed.contains(' ') && after.is_empty() {
            let command = |(command, about): (&str, &str)| Suggestion {
                span: Span::new(start, cursor),
                value: command.to_string(),
                description: Some(about.to_string()),
                ..Suggestion::default()
            };
            let of = COMMANDS.into_iter().filter(|(c, _)| c.starts_with(typed));
            return of.map(command).collect();
        }
        let from = start_of_code(text).filter(|from| *from <= cursor);
        let from = from.unwrap_or_default();
        let suggestion = |c: rtemis_r8_shell::Completion| Suggestion {
            // The menu removes the closing quote after the cursor.
            span: Span::new(from + c.at.start as usize, cursor),
            display_override: match escape_controls(&c.text) {
                Cow::Owned(shown) => Some(shown),
                Cow::Borrowed(_) => None,
            },
            value: c.text,
            description: Some(c.about).filter(|a| !a.is_empty()),
            ..Suggestion::default()
        };
        let found = session.completions(&text[from..], cursor - from);
        found.into_iter().map(suggestion).collect()
    })
}

/// The functions that the question for help `text` can go on with at the byte
/// `cursor`, in each form that [`Command::of()`] reads; `None` for a text that is no
/// such question.
fn help_topics(text: &str, cursor: usize) -> Option<Vec<Suggestion>> {
    let (before, after) = text.split_at_checked(cursor)?;
    let question = before.trim_start();
    let of_r = question.strip_prefix("help(");
    let asked = || match Command::of(question) {
        Some(Command::Help { topic, .. }) => Some(topic),
        _ => None,
    };
    let topic = of_r.or_else(asked)?;
    let topic = topic.trim_start();
    let quote = topic.chars().next().filter(|c| of_r.is_some() && *c == '"');
    let typed = topic.strip_prefix('"').unwrap_or(topic);
    // A topic stands apart from `:help`.
    let lead = if question == ":help" { " " } else { "" };
    let end = match (of_r, quote) {
        (Some(_), _) if !after.is_empty() => "",
        (Some(_), Some(_)) => "\")",
        (Some(_), None) => ")",
        (None, _) => "",
    };
    let is_word = |c: char| c.is_ascii_alphanumeric() || c == '_';
    if !typed.chars().all(is_word) {
        return Some(Vec::new());
    }
    let topics = Session::new().help_topics(typed).into_iter();
    let found = topics.filter_map(|(name, about)| {
        let value = format!("{lead}{name}{end}");
        (value != typed).then(|| Suggestion {
            span: Span::new(cursor - typed.len(), cursor),
            display_override: Some(name.to_string()),
            value,
            description: Some(about),
            ..Suggestion::default()
        })
    });
    Some(found.collect())
}

/// The keys of the editor, of which `;` at an empty line of r8 goes to the
/// system's shell and `?` to a question for help, and Backspace at an empty line
/// there goes back. F20, which an editor sends before each text for r8, clears the
/// line in any of the three and goes back to r8: without it, the statements of a script
/// would run in the system's shell. It stops no statement that runs, as Ctrl-C would,
/// and it acts in the read that brings the text itself. Of the keys that
/// come in one read, those after the first act by the editor's own bindings alone,
/// since the line that they stand in is not drawn yet.
struct Keys {
    emacs: Emacs,
    mode: Arc<Mode>,
    /// Whether the key before selected text, which the next key replaces.
    is_selected: bool,
}

impl EditMode for Keys {
    fn parse_event(&mut self, event: ReedlineRawEvent) -> ReedlineEvent {
        let event = Event::from(event);
        if matches!(&event, Event::Key(k) if k.code == KeyCode::F(20)) {
            self.mode.read(Reads::R8);
            let clear = ReedlineEvent::Edit(vec![EditCommand::Clear]);
            return ReedlineEvent::Multiple(vec![ReedlineEvent::Esc, clear]);
        }
        // Enter that is pressed while r8 starts arrives as Ctrl-J.
        let leaves = matches!(&event, Event::Key(k) if k.code == KeyCode::Enter
            || matches!(k.code, KeyCode::Char('j' | 'c')) && k.modifiers == KeyModifiers::CONTROL);
        self.mode.is_left.store(leaves, Relaxed);
        let is_first = self.mode.keys.fetch_add(1, Relaxed) == 0;
        let was_empty = self.mode.empty.swap(false, Relaxed);
        let was_drawn = is_first && !self.mode.search.load(Relaxed);
        let to = match &event {
            Event::Key(KeyEvent {
                code,
                modifiers: KeyModifiers::NONE | KeyModifiers::SHIFT,
                ..
            }) => match (code, self.mode.reads()) {
                (KeyCode::Char(';'), Reads::R8) => Some(Reads::Shell),
                (KeyCode::Char('?'), Reads::R8) => Some(Reads::Help),
                (KeyCode::Backspace, Reads::Help | Reads::Shell) => Some(Reads::R8),
                _ => None,
            },
            _ => None,
        };
        if let Some(to) = to.filter(|_| was_empty) {
            self.mode.read(to);
            self.mode.empty.store(true, Relaxed);
            return ReedlineEvent::Repaint;
        }
        let is_tab = matches!(&event, Event::Key(k) if k.code == KeyCode::Tab);
        if is_tab
            && (self.mode.reads() == Reads::Shell || was_drawn && !self.mode.has_completion(None))
        {
            return ReedlineEvent::None;
        }
        if let Event::Key(KeyEvent {
            code, modifiers, ..
        }) = event
        {
            let was_selected = std::mem::replace(
                &mut self.is_selected,
                modifiers.contains(KeyModifiers::SHIFT)
                    && !matches!(code, KeyCode::Char(_) | KeyCode::Enter | KeyCode::BackTab),
            );
            let is_edited = was_drawn && !was_selected && self.mode.reads() == Reads::R8;
            if is_edited
                && !self.mode.menu.load(Relaxed)
                && let Some(edits) = or_else(None, || self.mode.edits(code, modifiers))
            {
                return ReedlineEvent::Edit(edits);
            }
        }
        // An open menu whose last completion the character leaves out closes.
        let closes = matches!(&event, Event::Key(k) if was_drawn
            && self.mode.reads() != Reads::Shell
            && matches!(k.modifiers, KeyModifiers::NONE | KeyModifiers::SHIFT)
            && matches!(k.code, KeyCode::Char(c) if !self.mode.has_completion(Some(c))));
        match ReedlineRawEvent::try_from(event) {
            Ok(event) if closes => {
                ReedlineEvent::Multiple(vec![ReedlineEvent::Esc, self.emacs.parse_event(event)])
            }
            Ok(event) => self.emacs.parse_event(event),
            Err(()) => ReedlineEvent::None,
        }
    }

    fn edit_mode(&self) -> PromptEditMode {
        self.emacs.edit_mode()
    }

    /// The editor calls this once for each read, before it parses the keys.
    fn set_menu_open(&mut self, open: bool) {
        let is_empty = !self.mode.search.load(Relaxed) && self.mode.line().1.is_empty();
        self.mode.empty.store(is_empty, Relaxed);
        self.mode.keys.store(0, Relaxed);
        self.mode.menu.store(open, Relaxed);
    }
}

/// The lines of the session, those of r8 apart from the commands of the system's
/// shell and from the topics of help: each mode recalls and searches its own. A
/// question for help is a line of r8 too, `?filter`.
struct Lines {
    mode: Arc<Mode>,
    r8: FileBackedHistory,
    shell: FileBackedHistory,
    help: FileBackedHistory,
}

impl Lines {
    fn of(&self) -> &FileBackedHistory {
        match self.mode.reads() {
            Reads::R8 => &self.r8,
            Reads::Help => &self.help,
            Reads::Shell => &self.shell,
        }
    }

    fn of_mut(&mut self) -> &mut FileBackedHistory {
        match self.mode.reads() {
            Reads::R8 => &mut self.r8,
            Reads::Help => &mut self.help,
            Reads::Shell => &mut self.shell,
        }
    }
}

impl History for Lines {
    fn save(&mut self, h: HistoryItem) -> reedline::Result<HistoryItem> {
        if self.mode.reads() == Reads::Help {
            let line = question(&h.command_line);
            self.r8.save(HistoryItem::from_command_line(line))?;
        }
        self.of_mut().save(h)
    }

    fn load(&self, id: HistoryItemId) -> reedline::Result<HistoryItem> {
        self.of().load(id)
    }

    fn count(&self, query: SearchQuery) -> reedline::Result<i64> {
        self.of().count(query)
    }

    fn search(&self, query: SearchQuery) -> reedline::Result<Vec<HistoryItem>> {
        self.of().search(query)
    }

    fn update(
        &mut self,
        id: HistoryItemId,
        updater: &dyn Fn(HistoryItem) -> HistoryItem,
    ) -> reedline::Result<()> {
        self.of_mut().update(id, updater)
    }

    fn clear(&mut self) -> reedline::Result<()> {
        self.of_mut().clear()
    }

    fn delete(&mut self, h: HistoryItemId) -> reedline::Result<()> {
        self.of_mut().delete(h)
    }

    fn sync(&mut self) -> io::Result<()> {
        self.of_mut().sync()
    }

    fn session(&self) -> Option<HistorySessionId> {
        self.of().session()
    }
}

/// The colors of the text, which marks the names that this session lacks. Each
/// drawing of the line keeps its text and its cursor for the keys.
struct Colors(Session, Arc<Mode>);

impl Highlighter for Colors {
    fn highlight(&self, text: &str, cursor: usize) -> StyledText {
        self.1.search.store(false, Relaxed);
        {
            let mut line = self.1.line();
            (line.1, line.2) = (text.to_string(), cursor);
        }
        let mut styled = StyledText::new();
        let parts = match text.trim() {
            _ if self.1.reads() == Reads::Shell => vec![(Highlight::Plain, text)],
            _ if self.1.reads() == Reads::Help => vec![(Highlight::Word, text)],
            command if command.starts_with(';') => vec![(Highlight::Plain, text)],
            _ if let Some(from) = start_of_code(text) => {
                let (command, table) = text.split_at(from);
                let mut parts = vec![(Highlight::Word, command)];
                parts.extend(or_else(vec![(Highlight::Plain, table)], || {
                    self.0.highlight(table, cursor.checked_sub(from))
                }));
                parts
            }
            command
                if let Some(command) = Command::of(command)
                    && !matches!(command, Command::HelpOfR(_)) =>
            {
                let part = match command {
                    Command::Unknown(_) => Highlight::Plain,
                    _ => Highlight::Word,
                };
                vec![(part, text)]
            }
            _ => or_else(vec![(Highlight::Plain, text)], || {
                self.0.highlight(text, Some(cursor))
            }),
        };
        let marked = match self.1.reads() {
            Reads::Help | Reads::Shell => None,
            Reads::R8 if self.1.is_left.load(Relaxed) => None,
            Reads::R8 => or_else(None, || editing::matching_bracket(text, cursor)),
        };
        let marked = marked.map_or(Vec::new(), |(open, close)| vec![open, close]);
        let mut start = 0;
        for (part, text) in parts {
            let style = match part {
                Highlight::Comment | Highlight::Prose => Color::Default.dimmed(),
                Highlight::Error => color_of(part).underline(),
                Highlight::Word => color_of(part).bold(),
                _ => color_of(part).normal(),
            };
            // The bracket at the cursor and its other half, in the terminal's own color.
            let mut rest = text;
            for at in marked.iter().filter(|_| part == Highlight::Plain) {
                let Some((before, after)) = at
                    .checked_sub(start)
                    .and_then(|at| rest.split_at_checked(at))
                    .filter(|(_, after)| !after.is_empty())
                else {
                    continue;
                };
                let (bracket, after) = after.split_at(1);
                styled.push((style, before.to_string()));
                styled.push((style.bold().underline(), bracket.to_string()));
                start = at + 1;
                rest = after;
            }
            styled.push((style, rest.to_string()));
            start += rest.len();
        }
        styled
    }

    /// Keys that come in one read, as a paste does in a terminal that does not mark it,
    /// open no pair.
    fn should_auto_pair(&self, at: &AutoPairContext<'_>) -> bool {
        let (text, cursor) = (at.buffer(), at.insertion_point());
        self.1.reads() == Reads::R8
            && at.selection().is_none()
            && or_else(false, || match at.action() {
                AutoPairAction::Open => {
                    self.1.keys.load(Relaxed) == 1 && editing::takes_closing_half(text, cursor)
                }
                AutoPairAction::SkipExistingCloser => {
                    editing::is_typed_over(text, cursor, at.pair().1)
                }
                AutoPairAction::BackspacePair => editing::is_removed_as_pair(text, cursor),
                _ => false,
            })
    }
}

/// The marks before the lines.
struct Marks(Arc<Mode>);

impl reedline::Prompt for Marks {
    fn render_prompt_left(&self) -> Cow<'_, str> {
        "".into()
    }

    /// The type of the line, at the right end of the terminal, where no key takes it as a
    /// text to accept. The editor leaves it out where the line reaches it.
    fn render_prompt_right(&self) -> Cow<'_, str> {
        self.0.type_of_line().into()
    }

    fn get_prompt_right_color(&self) -> Color {
        Color::DarkGray
    }

    fn render_prompt_indicator(&self, _: PromptEditMode) -> Cow<'_, str> {
        match self.0.reads() {
            Reads::R8 => FIRST,
            Reads::Help => HELP,
            Reads::Shell => SHELL,
        }
        .into()
    }

    /// The color of the mark, which tells the modes apart. Red is the color of an error.
    fn get_indicator_color(&self) -> Color {
        match self.0.reads() {
            Reads::R8 => reedline::DEFAULT_INDICATOR_COLOR,
            Reads::Help => Color::Yellow,
            Reads::Shell => Color::Purple,
        }
    }

    fn render_prompt_multiline_indicator(&self) -> Cow<'_, str> {
        FURTHER.into()
    }

    /// The mark of the search of the session's lines by Ctrl-R.
    fn render_prompt_history_search_indicator(&self, search: PromptHistorySearch) -> Cow<'_, str> {
        self.0.search.store(true, Relaxed);
        let found = match search.status {
            PromptHistorySearchStatus::Passing => "search",
            PromptHistorySearchStatus::Failing => "not found",
        };
        format!("({found}: {}) ", search.term).into()
    }
}

/// Held by a test that starts a program, and by one whose connection has to end when it is
/// closed: on macOS, a program that starts as a connection opens can inherit it, and what is
/// written to the connection is then lost without an error.
#[cfg(test)]
pub static STARTS: std::sync::Mutex<()> = std::sync::Mutex::new(());

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_text_is_whole_where_no_line_continues_it() {
        for text in [
            "",
            "a = 1",
            ":quit",
            ":open (",
            ";ls (",
            "a = )",
            "labs |> filter(a > 1)",
        ] {
            assert!(is_whole(text), "{text}");
        }
        for text in ["labs |>", "a = [1,", "set({", "1 +"] {
            assert!(!is_whole(text), "{text}");
        }
    }

    #[test]
    fn a_command_ends_the_prompt_and_an_error_does_not() {
        let _starts = STARTS.lock();
        let mut session = Session::new();
        let mut system = System::default();
        let mut channel = Channel::to(None);
        for (text, goes_on) in [
            ("a = 1", true),
            (";exit 0", true),
            ("b", true),
            (":qit", true),
            ("?filter", true),
            ("help(filter)", true),
            (" :quit\n", false),
        ] {
            assert_eq!(
                enter(&mut session, &mut system, &mut channel, text),
                goes_on,
                "{text}"
            );
        }
        assert!(session.get("a").is_some());
    }

    #[test]
    fn a_menu_stays_open_while_the_typed_line_has_a_completion() {
        let mode = Mode::default();
        *mode.line() = (Session::new(), "filt".into(), 4);
        assert!(mode.has_completion(None));
        assert!(mode.has_completion(Some('e')));
        assert!(!mode.has_completion(Some('é')));
    }

    #[test]
    fn the_command_of_plots_completes_its_name_and_its_states() {
        let values = |text: &str| -> Vec<String> {
            let found = suggestions(&Session::new(), text, text.len());
            found.into_iter().map(|s| s.value).collect()
        };
        assert_eq!(values(":dis"), [":distributions"]);
        assert_eq!(values(":distributions "), ["on", "off"]);
        assert_eq!(values(":distributions of"), ["off"]);
    }

    /// Each form of a question for help completes alike, and a name that is whole
    /// has nothing to go on with.
    #[test]
    fn a_question_for_help_completes_the_functions() {
        let lines = |text: &str| -> Vec<String> {
            let found = suggestions(&Session::new(), text, text.len());
            let line = |s: Suggestion| {
                assert!(s.description.is_some_and(|d| !d.is_empty()), "{text}");
                format!("{}{}", &text[..s.span.start], s.value)
            };
            found.into_iter().map(line).collect()
        };
        let topics = Session::new().help_topics("").len();
        assert!(topics > 0);
        for text in ["?", "? ", "??", ":help", ":help ", "help(", "help(\""] {
            assert_eq!(lines(text).len(), topics, "{text}");
        }
        for (text, expected) in [
            ("?filt", "?filter"),
            ("?syn", "?syntax"),
            ("? filt", "? filter"),
            (":help filt", ":help filter"),
            ("help(filt", "help(filter)"),
            ("?typeof", "?type_of"),
            ("help(\"filt", "help(\"filter\")"),
        ] {
            assert_eq!(lines(text), [expected], "{text}");
        }
        // A name that begins with the text stands before one with a later word that does.
        assert_eq!(lines("?fil"), ["?filter", "?output_file"]);
        assert!(lines(":help").contains(&":help filter".to_string()));
        assert_eq!(
            lines(":"),
            [
                ":help",
                ":values",
                ":view",
                ":log",
                ":save",
                ":run",
                ":rerun-all",
                ":hash",
                ":title",
                ":reset",
                ":distributions",
                ":quit"
            ]
        );
        assert_eq!(lines(" :q"), [" :quit"]);
        assert_eq!(lines(":view fil"), [":view filter("]);
        for text in ["?filter", "?plot", ":helpf", ":quit now"] {
            assert!(lines(text).is_empty(), "{text}");
        }
    }

    #[test]
    fn no_color_leaves_the_colors_out() {
        for (value, expected) in [(None, true), (Some(""), true), (Some("1"), false)] {
            assert_eq!(
                colors(value.map(std::ffi::OsStr::new)),
                expected,
                "{value:?}"
            );
        }
    }
}
