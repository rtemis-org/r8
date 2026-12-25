//! Why the core makes no table or column of its own.

use std::borrow::Cow;

use crate::diagnostic::Refusal;
use crate::diagnostic::tables::{
    CalcRefusal, Check, IndexRefusal, Internal, TableRefusal, calc_refusal, expression_problems,
};
use crate::memory::MemoryRefusal;
use crate::name::QualifiedName;
use crate::problem::Neutral;
use crate::r8d::R8dError;
use crate::rules::NotChosen;
use crate::rules::calc::NotComputed;
use crate::table::assign::WriteRefusal;
use crate::table::join::JoinRefusal;
use crate::table::rename::RenameRefusal;
use crate::table::reshape::{PivotRefusal, UnpivotRefusal};
use crate::table_type::Redeclared;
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
    /// A table of another declaration of its type than the registered one, or
    /// than that of the table beside it.
    Other(Box<Redeclared>),
    /// An index of rows or of columns that asks for what the table does not have.
    Index(Box<IndexRefusal>),
    /// A write of cells into a column that the table lacks, or of another number
    /// of cells than of rows.
    Write(Box<WriteRefusal>),
    /// A rename of the columns that the call names, or to its new names.
    Rename(Box<RenameRefusal>),
    /// The refusal of the tables of an operation.
    Refused(Box<TableRefusal>),
    /// Expressions that compute no columns, which
    /// [`crate::diagnostic::tables::calc_refusal()`] words.
    NotComputed {
        /// The columns of the expressions, in order.
        columns: Vec<String>,
        /// The key columns of the groups over which each gives one value; none for
        /// a value of each row.
        groups: Vec<String>,
        /// Why.
        why: Box<NotComputed>,
        /// Whether the expressions were computed over no rows, for the cells of a
        /// pivot that no row gives.
        no_rows: bool,
    },
    /// A rule that chooses no rows of the table.
    NotChosen(Box<NotChosen>),
    /// The refusal of a join.
    Join(Box<JoinRefusal>),
    /// The refusal of a pivot, but for its expressions.
    Pivot(Box<PivotRefusal>),
    /// The refusal of an unpivot.
    Unpivot(Box<UnpivotRefusal>),
    /// The refusal of a `.r8d` file, which [`crate::r8d::FileRefused`] words.
    File(Box<R8dError>),
}

impl TableError {
    /// The refusal of the name `ty`, which no table type has where a call reads one.
    pub fn unknown_type(ty: &QualifiedName) -> TableError {
        ValueError::unknown_type(String::new(), ty).into()
    }

    /// The code of the refusal in the catalog; `None` for the
    /// memory, whose code is that of the operation, such as `join_memory`.
    pub fn code(&self) -> Option<Cow<'static, str>> {
        match self {
            TableError::Memory(_) => None,
            TableError::Parts(_) => Some("value_problems_argument".into()),
            TableError::Invalid(_) => Some("value_problems".into()),
            TableError::Other(_) => Some("declaration_changed".into()),
            TableError::Index(r) => Some(r.code().into()),
            TableError::Write(r) => Some(r.diagnostic(&Neutral).code.into()),
            TableError::Rename(r) => Some(r.code().into()),
            TableError::Refused(r) => Some(r.code().into()),
            TableError::NotComputed { columns, why, .. } => {
                Some(match calc_refusal((**why).clone(), columns, &Neutral) {
                    CalcRefusal::Record(d) => d.code.into(),
                    CalcRefusal::NoValue { .. } => "expression_no_value".into(),
                })
            }
            TableError::Join(r) => Some(r.code().into()),
            TableError::Pivot(r) => Some(r.code().into()),
            TableError::Unpivot(r) => Some(r.code().into()),
            TableError::File(e) => Some(e.code().into()),
            TableError::NotChosen(why) => Some(match &**why {
                NotChosen::Rule(errors) => expression_problems(&[(None, errors.clone())], &Neutral)
                    .code
                    .into(),
                NotChosen::Row(_) => "expression_no_value".into(),
                NotChosen::Table(why) => Internal::record_of(&Check::from(why.clone()), &Neutral)
                    .code
                    .into(),
            }),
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

impl From<Redeclared> for TableError {
    fn from(refused: Redeclared) -> Self {
        TableError::Other(Box::new(refused))
    }
}

impl From<R8dError> for TableError {
    fn from(refused: R8dError) -> Self {
        TableError::File(Box::new(refused))
    }
}

impl From<ValueError> for TableError {
    fn from(problem: ValueError) -> Self {
        TableError::Invalid(vec![problem])
    }
}
