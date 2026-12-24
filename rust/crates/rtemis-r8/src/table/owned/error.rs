//! Why the core makes no table or column of its own.

use std::borrow::Cow;

use crate::diagnostic::Refusal;
use crate::diagnostic::tables::{CalcRefusal, TableRefusal, calc_refusal};
use crate::memory::MemoryRefusal;
use crate::problem::Neutral;
use crate::rules::calc::NotComputed;
use crate::update::OtherDeclaration;
use crate::validate::ValueError;

/// Why the core makes no table or column of its own.
#[derive(Debug)]
#[non_exhaustive]
pub enum TableError {
    /// The refusal of its memory.
    Memory(MemoryRefusal),
    /// The parts of a table or of a column that disagree, as a sentence, which
    /// quotes no cell and no level: a fault of the code that gives them.
    Parts(String),
    /// The first problems of the cells under their types and of the table under
    /// its declaration, as the validator words them.
    Invalid(Vec<ValueError>),
    /// A table made under another declaration of its type than the registered
    /// one.
    Other(Box<OtherDeclaration>),
    /// The refusal of the tables of an operation.
    Refused(Box<TableRefusal>),
    /// Expressions that compute no columns, which
    /// [`crate::diagnostic::tables::calc_refusal()`] words.
    NotComputed {
        /// The columns of the expressions, in order.
        columns: Vec<String>,
        /// Why.
        why: Box<NotComputed>,
    },
}

impl TableError {
    /// The code of the refusal in the catalog; `None` for the parts that
    /// disagree, and for the memory, whose code is that of the operation, such
    /// as `join_memory`.
    pub fn code(&self) -> Option<Cow<'static, str>> {
        match self {
            TableError::Memory(_) | TableError::Parts(_) => None,
            TableError::Invalid(_) => Some("value_problems".into()),
            TableError::Other(_) => Some("declaration_changed".into()),
            TableError::Refused(r) => Some(r.code().into()),
            TableError::NotComputed { columns, why } => {
                Some(match calc_refusal((**why).clone(), columns, &Neutral) {
                    CalcRefusal::Record(d) => d.code.into(),
                    CalcRefusal::NoValue { .. } => "expression_no_value".into(),
                })
            }
        }
    }

    /// The sentence of the parts that disagree.
    #[cfg(test)]
    pub(super) fn parts(self) -> String {
        match self {
            TableError::Parts(why) => why,
            other => panic!("{other:?}"),
        }
    }
}

impl From<MemoryRefusal> for TableError {
    fn from(refused: MemoryRefusal) -> Self {
        TableError::Memory(refused)
    }
}

impl From<ValueError> for TableError {
    fn from(problem: ValueError) -> Self {
        TableError::Invalid(vec![problem])
    }
}
