//! The questions at a terminal: before a run of a script that differs from its record, before
//! the start of programs that the user has not allowed, and before a run whose programs have
//! changed since their kept results.

use std::borrow::Cow;
use std::io::{self, IsTerminal, Write};

use reedline::{Prompt, PromptEditMode, PromptHistorySearch, Reedline, Signal};
use rtemis_r8::consent::{self, OnCodeChange};
use rtemis_r8_shell::{ChangeAnswer, ChangedScript};

use crate::interrupt::while_waiting;
use crate::print_message;

const QUESTION: &str = "Run it? `yes` runs and records it, `draft` runs it and removes its record, `no` runs nothing: ";

/// Shows what differs, and lets the script run where the user answers `yes` or `draft`. The
/// error is the message that nothing ran.
pub fn ask(changed: &ChangedScript) -> Result<(), String> {
    print_message(changed.text());
    loop {
        let answer = answer(QUESTION);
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

/// Whether both ends of a question stand at a terminal.
pub fn can_ask() -> bool {
    io::stdin().is_terminal() && io::stderr().is_terminal()
}

/// `text -> whether they start`: shows `text`, which lists programs, and asks about them.
/// Ctrl-C and the end of the input are a `no`.
pub fn start(text: &str) -> bool {
    print_message(text);
    loop {
        match answer(consent::QUESTION).as_deref().map(str::trim) {
            Some("yes") => return true,
            Some("no") | None => return false,
            Some(_) => print_message("The answer must be `yes` or `no`."),
        }
    }
}

/// `text -> answer`: shows `text`, which lists changed programs, and asks whether their steps
/// run again. Ctrl-C and the end of the input end the question.
pub fn change(text: &str) -> ChangeAnswer {
    print_message(text);
    loop {
        let Some(answer) = answer(OnCodeChange::QUESTION) else {
            return ChangeAnswer::Ended;
        };
        match OnCodeChange::of(answer.trim()) {
            Some(answer) => return ChangeAnswer::Given(answer),
            None => print_message(OnCodeChange::NEITHER),
        }
    }
}

/// The line that the user types after `question`; `None` for Ctrl-C and for the end of the
/// input.
fn answer(question: &'static str) -> Option<String> {
    while_waiting(|| line(question)).unwrap_or_default()
}

fn line(question: &'static str) -> io::Result<Option<String>> {
    if std::env::var_os("TERM").is_some_and(|t| t == "dumb") || !io::stdout().is_terminal() {
        eprint!("{question}");
        io::stderr().flush()?;
        let mut text = String::new();
        return Ok((io::stdin().read_line(&mut text)? > 0).then_some(text));
    }
    Ok(match Reedline::create().read_line(&Question(question))? {
        Signal::Success(text) => Some(text),
        _ => None,
    })
}

/// The question as the mark before the line.
struct Question(&'static str);

impl Prompt for Question {
    fn render_prompt_left(&self) -> Cow<'_, str> {
        self.0.into()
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
