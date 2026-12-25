//! What a session gives its host: values and messages.

use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::{Diagnostic, Severity};
use rtemis_r8::problem::Syntax;

use crate::session::SYNTAX;
use crate::value::Value;

/// The host's side of a session, which takes what the statements give, in
/// their order. A terminal prints it; a test, a kernel, and a browser take it
/// as it is.
pub trait Sink {
    /// The value of a statement that binds no name.
    fn value(&mut self, value: &Value);

    /// A message of a statement that ran, such as the line of a binding. The
    /// error that ends a text is the [`crate::Failure`] of
    /// [`crate::Session::run`].
    fn message(&mut self, message: &Diagnostic);
}

/// One output of a session.
#[derive(Debug, Clone, PartialEq)]
pub enum Output {
    /// A value.
    Value(Value),
    /// A message.
    Message(Box<Diagnostic>),
}

/// A sink that keeps every output, in order.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Transcript {
    /// The outputs.
    pub outputs: Vec<Output>,
}

impl Transcript {
    /// The outputs as a terminal shows them, each ending its line.
    pub fn text(&self) -> String {
        let line = |o: &Output| match o {
            Output::Value(v) => v.text() + "\n",
            Output::Message(m) => message_text(m) + "\n",
        };
        self.outputs.iter().map(line).collect()
    }
}

impl Sink for Transcript {
    fn value(&mut self, value: &Value) {
        self.outputs.push(Output::Value(value.clone()));
    }

    fn message(&mut self, message: &Diagnostic) {
        self.outputs
            .push(Output::Message(Box::new(message.clone())));
    }
}

/// The text of a message on a terminal: information without its code, and an
/// error or a warning with it.
pub fn message_text(m: &Diagnostic) -> String {
    let text = m.render(SYNTAX);
    if m.severity != Severity::Info {
        return text;
    }
    text.replacen(&format!(" [{}]", m.code), "", 1)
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
