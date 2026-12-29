//! What a session gives its host: values and messages.

use std::path::Path;

use rtemis_r8::consent::OnCodeChange;
use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::{Diagnostic, Severity, Suggestion};
use rtemis_r8::message::{faulted, group_digits};
use rtemis_r8::problem::{Syntax, and_list};
use rtemis_r8_lang::{SourceSpan, shown};

use crate::help::HelpTitle;
use crate::session::{SYNTAX, Session};
use crate::value::Value;

/// The host's side of a session, which takes what the statements give, in
/// their order, each with `at`, the place of its statement in the text that
/// runs. The session gives every output, and the host decides what it shows and
/// where: a prompt prints the line of each binding, and a script leaves it out.
pub trait Sink {
    /// The value of a statement that binds no name.
    fn value(&mut self, value: &Value, at: SourceSpan);

    /// The line of a statement that binds a name: the name and its value in
    /// brief.
    fn binding(&mut self, line: &Diagnostic, at: SourceSpan);

    /// The title of a function whose name stands alone on a line.
    fn title(&mut self, title: &HelpTitle, at: SourceSpan) {
        let _ = (title, at);
    }

    /// Another message of a statement that runs. The error that ends a text is
    /// the [`crate::Failure`] of [`crate::Session::run`].
    fn message(&mut self, message: &Diagnostic, at: SourceSpan);

    /// The line that shows how far a long read is, in place of the one before, and an empty
    /// one where the read has ended. A host without a line that it can draw again leaves it.
    fn progress(&mut self, line: &str) {
        let _ = line;
    }

    /// Whether the user has asked to stop the run of a workflow since the last call. The first
    /// request lets its programs end by themselves, and the second ends them at once.
    fn is_interrupted(&mut self) -> bool {
        false
    }

    /// `text -> answer`: shows `text`, the programs that the statements are about to start, and
    /// asks the user whether r8 may start them. `None` where no terminal can answer, and
    /// nothing is shown.
    fn ask(&mut self, text: &str) -> Option<bool> {
        let _ = text;
        None
    }

    /// `text -> answer`: shows `text`, the programs that have changed since they gave results
    /// that r8 keeps, and asks the user whether their steps run again.
    fn ask_change(&mut self, text: &str) -> ChangeAnswer {
        let _ = text;
        ChangeAnswer::NoTerminal
    }

    /// The statements that follow are those of `text`, which the file at the absolute path
    /// `path` holds without a byte-order mark. They are until [`crate::Session::run_file`]
    /// returns, also where one of them fails; a sink that takes other statements afterwards
    /// forgets the file then.
    fn script(&mut self, path: &Path, text: &str) {
        let _ = (path, text);
    }

    /// The statement at `at` begins to run, before its outputs.
    fn started(&mut self, at: SourceSpan) {
        let _ = at;
    }

    /// The statement ran whole, after its outputs. Its entry is the last one in the log of
    /// `session`, which holds the value of its name.
    fn ended(&mut self, session: &Session, at: SourceSpan) {
        let _ = (session, at);
    }
}

/// What a host gives for the question about changed programs ([`Sink::ask_change()`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ChangeAnswer {
    /// The user's answer.
    Given(OnCodeChange),
    /// The user ended the question without one.
    Ended,
    /// No terminal can answer, and nothing is shown.
    NoTerminal,
}

/// One output of a session.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub enum Output {
    /// A value.
    Value(Value),
    /// The line of a binding.
    Binding(Box<Diagnostic>),
    /// The title of a function.
    Title(HelpTitle),
    /// A message.
    Message(Box<Diagnostic>),
}

/// A sink that keeps every output, in order.
#[derive(Debug, Clone, Default)]
pub struct Transcript {
    /// The outputs, each with the place of its statement.
    pub outputs: Vec<(Output, SourceSpan)>,
}

impl Transcript {
    /// The outputs as a terminal shows them, each ending its line.
    pub fn text(&self) -> String {
        let line = |(o, _): &(Output, SourceSpan)| match o {
            Output::Value(v) => v.text() + "\n",
            Output::Title(t) => t.text().to_string() + "\n",
            Output::Binding(m) | Output::Message(m) => message_text(m) + "\n",
        };
        self.outputs.iter().map(line).collect()
    }
}

impl Sink for Transcript {
    fn value(&mut self, value: &Value, at: SourceSpan) {
        self.outputs.push((Output::Value(value.clone()), at));
    }

    fn binding(&mut self, line: &Diagnostic, at: SourceSpan) {
        let line = Output::Binding(Box::new(line.clone()));
        self.outputs.push((line, at));
    }

    fn title(&mut self, title: &HelpTitle, at: SourceSpan) {
        self.outputs.push((Output::Title(title.clone()), at));
    }

    fn message(&mut self, message: &Diagnostic, at: SourceSpan) {
        let message = Output::Message(Box::new(message.clone()));
        self.outputs.push((message, at));
    }
}

/// The text of a message on a terminal: information without its code, and an
/// error or a warning with it. A part of the statement that the message repeats
/// holds nothing that a terminal obeys ([`shown()`]).
pub fn message_text(m: &Diagnostic) -> String {
    let text = shown(&m.render(SYNTAX));
    if m.severity != Severity::Info {
        return text;
    }
    text.replacen(&format!(" [{}]", m.code), "", 1)
}

/// What a statement that ends early leaves.
const KEPT: &str = "gave no value, and each name keeps the one that it had.";

/// The message of a statement that the user stopped.
pub fn stopped_text() -> String {
    format!("The statement was stopped. It {KEPT}")
}

/// The message of a statement with which r8 itself ended on a page, which started it again:
/// the user stopped the statement, or it ended r8. `lost` are the names whose values the
/// page could not restore.
pub fn restarted_text(is_stopped: bool, lost: &[&str]) -> String {
    let names: Vec<String> = lost.iter().map(|n| format!("`{n}`")).collect();
    let (kept, again) = match lost {
        [] => (", and each name keeps its value.".to_string(), None),
        _ => (
            format!(". The values of {} were lost.", and_list(&names)),
            Some("run the statements that make them again"),
        ),
    };
    let smaller = (!is_stopped)
        .then_some("select fewer columns or rows first, or run the statement in r8 at a terminal");
    let what = match is_stopped {
        true => "The statement was stopped. It",
        false => {
            "r8 stopped during this statement, which may need more memory than a web page has, and \
             started again. The statement"
        }
    };
    let actions: Vec<&str> = again.into_iter().chain(smaller).collect();
    let suggestion = match &actions[..] {
        [] => String::new(),
        actions => format!("\n  Suggestion: {}", actions.join("; ")),
    };
    format!("{what} gave no value{kept}{suggestion}")
}

/// The message of a fault of r8 itself at `place`, which the user can report;
/// `keeps` where the prompt goes on with the values of the session.
pub fn fault_text(place: &str, keeps: bool) -> String {
    let kept = match keeps {
        true => format!(" The statement {KEPT}"),
        false => String::new(),
    };
    let more = format!(", not of the statement.{kept}");
    faulted(&more, "report the statement and ", place)
}

/// The names whose values come from an earlier value of a constant.
pub(crate) struct Outdated {
    pub constant: Box<str>,
    /// Each name with the text of its statement, in the order in which they ran.
    pub names: Vec<(Box<str>, Box<str>)>,
}

impl Outdated {
    /// The most names that the message holds; the others are counted.
    const NAMES: usize = 10;

    /// `` `adult` was made`` or `` `a`, `b`, and 12 other names were made``.
    pub fn made(&self) -> String {
        let n = self.names.len();
        // One name takes no more room than its count.
        let shown = if n > Self::NAMES + 1 { Self::NAMES } else { n };
        let mut names: Vec<_> = self.names[..shown]
            .iter()
            .map(|(n, _)| format!("`{n}`"))
            .collect();
        if n > shown {
            names.push(format!("{} other names", group_digits((n - shown) as u64)));
        }
        let verb = if n == 1 { "was" } else { "were" };
        format!("{} {verb} made", and_list(&names))
    }

    /// What gives the names values from the present one.
    pub fn again(&self) -> String {
        match &self.names[..] {
            [(_, text)] if !text.contains('\n') && text.chars().count() <= 60 => {
                format!("run this statement again: `{text}`")
            }
            [(name, _)] => format!("run the statement that defines `{name}` again"),
            _ => "run the statements that define them again, in their order".to_string(),
        }
    }
}

impl Message for Outdated {
    fn key(&self) -> &'static str {
        "info_names_outdated"
    }

    fn text(&self, _: &dyn Syntax) -> String {
        format!(
            "{} with an earlier value of `{}`.",
            self.made(),
            self.constant
        )
    }

    fn suggestions(&self, _: &dyn Syntax) -> Vec<Suggestion> {
        vec![Suggestion::words(self.again())]
    }
}

/// The line of a binding: the name, its value in brief, and whether the name
/// held another value before.
pub(crate) struct Bound<'a> {
    pub name: &'a str,
    pub value: &'a Value,
    pub replaces: bool,
}

impl Message for Bound<'_> {
    fn key(&self) -> &'static str {
        "info_value_bound"
    }

    fn text(&self, _: &dyn Syntax) -> String {
        let replaces = if self.replaces {
            ", in place of its earlier value"
        } else {
            ""
        };
        format!("{}: {}{replaces}", self.name, self.value.summary())
    }
}
