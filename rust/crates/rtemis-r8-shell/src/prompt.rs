//! The prompt: statements read from a terminal, each run where it is whole.

use std::borrow::Cow;
use std::io::{self, BufRead, IsTerminal, Write};

use reedline::{
    Color, Highlighter, PromptEditMode, PromptHistorySearch, PromptHistorySearchStatus, Reedline,
    Signal, StyledText, ValidationResult, Validator,
};
use rtemis_r8_shell::{Highlight, Session};

use crate::interrupt::{interruptible, listen};
use crate::run;

/// What stands before the first line of a statement.
const FIRST: &str = "r8> ";
/// What stands before each further line.
const FURTHER: &str = "  > ";

/// Reads and runs statements until `:quit`, Ctrl-D, or the end of the input. A
/// line that leaves a statement open is read on with the next. A terminal that
/// takes no cursor movement (`TERM=dumb`), or a standard output or error that is
/// no terminal, has its lines read without the editor. The banner stands first,
/// but where `quiet`, at `TERM=dumb`, and where the output is no terminal.
pub fn prompt(quiet: bool) {
    listen();
    let dumb = std::env::var_os("TERM").is_some_and(|t| t == "dumb");
    if !quiet && !dumb && io::stdout().is_terminal() {
        println!("{}", crate::banner::banner(crate::width(), crate::colors()));
    }
    if dumb || !io::stdout().is_terminal() || !io::stderr().is_terminal() {
        return read_plain(&mut io::stdin().lock());
    }
    if let Err(e) = read_edited() {
        eprintln!("r8 could not read the terminal: {e}");
    }
}

/// Reads through the editor, which keeps the lines of the session in memory
/// alone.
fn read_edited() -> io::Result<()> {
    let mut session = Session::new();
    let mut editor = Reedline::create()
        .with_validator(Box::new(Whole))
        .with_ansi_colors(colors(std::env::var_os("NO_COLOR").as_deref()))
        .use_bracketed_paste(true);
    loop {
        // A copy of a session shares its tables.
        editor = editor.with_highlighter(Box::new(Colors(session.clone())));
        match editor.read_line(&Marks)? {
            Signal::Success(text) if !enter(&mut session, &text) => return Ok(()),
            Signal::CtrlD => return Ok(()),
            // Ctrl-C leaves the text and starts the next line.
            _ => {}
        }
    }
}

/// Reads line by line from `lines`.
fn read_plain(lines: &mut dyn BufRead) {
    let mut session = Session::new();
    let mut text = String::new();
    loop {
        print!("{}", if text.is_empty() { FIRST } else { FURTHER });
        let _ = io::stdout().flush();
        let ended = !matches!(lines.read_line(&mut text), Ok(1..));
        if (is_whole(&text) || ended) && !enter(&mut session, &std::mem::take(&mut text)) {
            return;
        }
        if ended {
            println!();
            return;
        }
    }
}

/// Runs `text`, a command of the prompt or statements, and gives whether the
/// prompt goes on.
fn enter(session: &mut Session, text: &str) -> bool {
    match text.trim() {
        ":quit" => return false,
        command if command.starts_with(':') => {
            eprintln!("`{command}` must be a command of the shell, such as `:quit`.");
        }
        _ => {
            if interruptible(|| run(session, text, true)).is_none() {
                eprintln!("The statement was stopped by Ctrl-C and bound no name.");
            }
        }
    }
    true
}

/// Whether `text` is a command of the prompt, or statements that no further line
/// continues.
fn is_whole(text: &str) -> bool {
    text.trim_start().starts_with(':')
        || !rtemis_r8_lang::parse(text).is_err_and(|e| e.is_incomplete())
}

/// Whether the prompt has colors, by the value of `NO_COLOR`: any but an empty one
/// leaves them out.
fn colors(no_color: Option<&std::ffi::OsStr>) -> bool {
    no_color.is_none_or(std::ffi::OsStr::is_empty)
}

/// Ends the input at the key Enter where [`is_whole()`] holds.
struct Whole;

impl Validator for Whole {
    fn validate(&self, text: &str) -> ValidationResult {
        match is_whole(text) {
            true => ValidationResult::Complete,
            false => ValidationResult::Incomplete,
        }
    }
}

/// The colors of the text, which marks the names that this session lacks.
struct Colors(Session);

impl Highlighter for Colors {
    fn highlight(&self, text: &str, cursor: usize) -> StyledText {
        let mut styled = StyledText::new();
        let parts = match text.trim() {
            ":quit" => vec![(Highlight::Word, text)],
            command if command.starts_with(':') => vec![(Highlight::Plain, text)],
            _ => self.0.highlight(text, Some(cursor)),
        };
        for (part, text) in parts {
            // The terminal's own sixteen colors, which its theme makes legible.
            let style = match part {
                Highlight::String => Color::Green.normal(),
                Highlight::Number | Highlight::Constant => Color::Cyan.normal(),
                Highlight::Word => Color::Purple.normal(),
                Highlight::Function => Color::Blue.normal(),
                Highlight::SessionValue => Color::Yellow.normal(),
                Highlight::Comment => Color::Default.dimmed(),
                Highlight::Unknown => Color::Red.normal(),
                Highlight::Error => Color::Red.underline(),
                _ => Color::Default.normal(),
            };
            styled.push((style, text.to_string()));
        }
        styled
    }
}

/// The marks before the lines.
struct Marks;

impl reedline::Prompt for Marks {
    fn render_prompt_left(&self) -> Cow<'_, str> {
        "".into()
    }

    fn render_prompt_right(&self) -> Cow<'_, str> {
        "".into()
    }

    fn render_prompt_indicator(&self, _: PromptEditMode) -> Cow<'_, str> {
        FIRST.into()
    }

    fn render_prompt_multiline_indicator(&self) -> Cow<'_, str> {
        FURTHER.into()
    }

    /// The mark of the search of the session's lines by Ctrl-R.
    fn render_prompt_history_search_indicator(&self, search: PromptHistorySearch) -> Cow<'_, str> {
        let found = match search.status {
            PromptHistorySearchStatus::Passing => "search",
            PromptHistorySearchStatus::Failing => "not found",
        };
        format!("({found}: {}) ", search.term).into()
    }
}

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
        let mut session = Session::new();
        for (text, goes_on) in [
            ("a = 1", true),
            ("b", true),
            (":qit", true),
            (" :quit\n", false),
        ] {
            assert_eq!(enter(&mut session, text), goes_on, "{text}");
        }
        assert!(session.get("a").is_some());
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
