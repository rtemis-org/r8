//! The question at a terminal before a run of a script that differs from its record.

use std::borrow::Cow;
use std::io::{self, IsTerminal, Write};

use reedline::{Prompt, PromptEditMode, PromptHistorySearch, Reedline, Signal};
use rtemis_r8_shell::ChangedScript;

use crate::interrupt::while_waiting;
use crate::print_message;

const QUESTION: &str =
    "Run it? `yes` records it as it is, `draft` removes its record, `no` runs nothing: ";

/// Shows what differs, and lets the script run where the user answers `yes` or `draft`. The
/// error is the message that nothing ran.
pub fn ask(changed: &ChangedScript) -> Result<(), String> {
    print_message(changed.text());
    loop {
        let answer = while_waiting(line).unwrap_or_default();
        match answer.as_deref().map(str::trim) {
            Some("yes") => print_message(changed.record()?),
            Some("draft") => print_message(changed.forget()?),
            Some("no") | None => return Err(changed.nothing_ran()),
            Some(_) => {
                print_message("The answer must be `yes`, `draft`, or `no`.");
                continue;
            }
        }
        return Ok(());
    }
}

/// The line that the user types after the question; `None` for Ctrl-C and for the end of the
/// input.
fn line() -> io::Result<Option<String>> {
    if std::env::var_os("TERM").is_some_and(|t| t == "dumb") || !io::stdout().is_terminal() {
        eprint!("{QUESTION}");
        io::stderr().flush()?;
        let mut text = String::new();
        return Ok((io::stdin().read_line(&mut text)? > 0).then_some(text));
    }
    Ok(match Reedline::create().read_line(&Question)? {
        Signal::Success(text) => Some(text),
        _ => None,
    })
}

/// The question as the mark before the line.
struct Question;

impl Prompt for Question {
    fn render_prompt_left(&self) -> Cow<'_, str> {
        QUESTION.into()
    }

    fn render_prompt_right(&self) -> Cow<'_, str> {
        "".into()
    }

    fn render_prompt_indicator(&self, _: PromptEditMode) -> Cow<'_, str> {
        "".into()
    }

    fn render_prompt_multiline_indicator(&self) -> Cow<'_, str> {
        "".into()
    }

    fn render_prompt_history_search_indicator(&self, _: PromptHistorySearch) -> Cow<'_, str> {
        "".into()
    }
}
