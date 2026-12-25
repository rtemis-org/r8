//! A message whose facts another crate holds, such as the reader of table files.

use std::fmt;
use std::sync::Arc;

use super::{Error, TableError, TableType};
use crate::diagnostic::{Condition, Diagnostic, Refusal};
use crate::problem::{Neutral, Syntax};

/// `syntax -> diagnostic`: the message of facts that another crate holds, for an
/// [`Error`] or for the notes of a call ([`super::Notes::worded`]).
#[derive(Clone)]
#[doc(hidden)]
pub struct Worded(Arc<Word>);

/// `syntax -> diagnostic`: the message in a syntax.
type Word = dyn Fn(&dyn Syntax) -> Diagnostic + Send + Sync;

impl Worded {
    /// The message that `word` gives in a syntax.
    pub fn new(word: impl Fn(&dyn Syntax) -> Diagnostic + Send + Sync + 'static) -> Worded {
        Worded(Arc::new(word))
    }

    /// The message of a refusal.
    pub fn refusal(facts: impl Refusal + Send + Sync + 'static) -> Worded {
        Worded::new(move |s| Diagnostic::refusal(&facts, s))
    }

    /// The message of a state.
    pub fn condition(facts: impl Condition + Send + Sync + 'static) -> Worded {
        Worded::new(move |s| Diagnostic::condition(&facts, s))
    }

    /// The message in the syntax `s`.
    pub fn diagnostic(&self, s: &dyn Syntax) -> Diagnostic {
        (self.0)(s)
    }

    /// The error of the call of `function` that the message ends.
    pub fn error(self, function: &'static str) -> Error {
        TableError::Worded(self).of_named(Some(function), TableType::raven().name(), None)
    }
}

impl fmt::Debug for Worded {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.diagnostic(&Neutral).render(&Neutral))
    }
}

/// Two messages are equal where they say the same.
impl PartialEq for Worded {
    fn eq(&self, other: &Worded) -> bool {
        self.diagnostic(&Neutral) == other.diagnostic(&Neutral)
    }
}
