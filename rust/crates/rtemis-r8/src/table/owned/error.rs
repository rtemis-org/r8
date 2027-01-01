//! Why the core makes no table or column of its own.

use std::borrow::Cow;
use std::fmt;

use super::{OwnedView, Table, Worded};
use crate::compiled::Snapshot;
use crate::diagnostic::calculation_nan::CalculationNan;
use crate::diagnostic::tables::{
    CalcRefusal, Check, IndexRefusal, Internal, TableRefusal, calc_refusal, expression_problems,
};
use crate::diagnostic::{Diagnostic, Refusal, Suggestion};
use crate::ir::TypeDef;
use crate::memory::{MemoryRefusal, refusal_of};
use crate::name::{QualifiedName, nearest};
use crate::problem::{Neutral, Problem, Segment, Syntax, free_name};
use crate::r8d::R8dError;
use crate::registry::{Outcome, RegistryError};
use crate::rules::calc::NotComputed;
use crate::rules::key_cells::group_cells;
use crate::rules::{MissingRows, NotChosen, RowError, RowsUndecided, RuleError, Shown, TypeLookup};
use crate::table::assign::WriteRefusal;
use crate::table::facts::StatementFault;
use crate::table::join::JoinRefusal;
use crate::table::levels::LevelsRefusal;
use crate::table::rename::RenameRefusal;
use crate::table::reshape::{PivotRefusal, UnpivotRefusal};
use crate::table_type::{Redeclared, TableType};
use crate::validate::ValueError;

/// The code of the refusal of the memory of a read of a table file.
const READ_MEMORY: &str = "read_memory";

/// Why the core refuses a call: a file, a table, a column, or an expression that it
/// does not take, or the memory of the result.
///
/// An error holds every fact that its message states, so that it is worded in a
/// host's syntax after the call has ended. The code ([`Error::code()`]) is that of
/// the catalog and the same in every host, for a program to branch on.
///
/// `{}` writes the first line of the message, `{:#}` the whole message, and `{:?}`
/// the whole message too, which a `main()` that returns the error prints; each in
/// the syntax [`Neutral`]. A message can show cells of a table, but for those of a
/// `sensitive` column; a host that shows none words the error in
/// [`crate::problem::ValuesHidden`].
///
/// ```
/// use std::sync::Arc;
/// use rtemis_r8::metadata::TableMetadata;
/// use rtemis_r8::table::owned::{ColumnNames, OwnedColumn, Settings, Table};
///
/// let names = Arc::new(ColumnNames::from_iter(["age"]));
/// let age = OwnedColumn::Integer(vec![34, 51].into());
/// let x = Table::new(2, names, vec![age], Arc::new(TableMetadata::empty(1)))?;
/// let e = x.sort(&["agee"], &[], &Settings::default()).unwrap_err();
/// assert_eq!(e.code(), "unknown_column");
/// # Ok::<(), rtemis_r8::Error>(())
/// ```
pub struct Error(Box<Refused>);

/// The refusal of a call, with the facts of its message.
struct Refused {
    code: Cow<'static, str>,
    why: TableError,
    /// The qualified name of the function, `None` for a column made by itself.
    function: Option<&'static str>,
    /// The name of the table's type.
    name: QualifiedName,
    /// The type, `None` for a name that no table type has.
    of: Option<TableType>,
    /// The rows of the table of the call, `None` for a call without one.
    rows: Option<u64>,
    /// The keys of the first group in which an expression has no value.
    group: Option<Vec<(String, Shown)>>,
    /// A name that the table does not have for each column whose new values are of
    /// another type than its own.
    new_names: Vec<String>,
    /// The arguments of a chart that give it where each takes the column of the other.
    swap: Option<Swap>,
}

/// Two arguments of a chart, and the column that each takes from the other.
pub(super) struct Swap {
    pub arguments: [String; 2],
    pub columns: [String; 2],
}

/// A name that `x` does not have for each computed column of `errors` whose type is
/// another than that of the column of `x` which it replaces ([`free_name()`]), but for one
/// whose problem suggests a call.
fn new_names(errors: &[ValueError], x: &Table) -> Vec<String> {
    let replaced = errors
        .iter()
        .filter(|e| e.suggestion.is_none())
        .filter_map(|e| match (&e.problem, &*e.segments) {
            (Some(Problem::ColumnType { .. }), [Segment::Column(name)]) => Some(name),
            _ => None,
        });
    let is_held = |n: &str| x.names().iter().any(|held| held == n);
    replaced.map(|name| free_name(name, is_held)).collect()
}

impl Error {
    /// `error -> code`: the code of the message in the catalog.
    pub fn code(&self) -> &str {
        &self.0.code
    }

    /// `(error, syntax) -> diagnostic`: the parts of the message, worded in the
    /// syntax `s`.
    pub fn diagnostic(&self, s: &dyn Syntax) -> Diagnostic {
        let r = &*self.0;
        let of = r.of.as_ref();
        let mut d = (r.why).record(r.function, &r.name, of, r.rows, r.group.as_deref(), s);
        if let (TableError::Invalid(errors), Some(super::assign::FUNCTION)) = (&r.why, r.function) {
            // The calls that change the type of a column otherwise.
            let of_type = ["missing_value", "levels_order", "column_type_changed"];
            let errors = errors.iter().filter(|e| of_type.contains(&e.code));
            (d.suggestions).extend(errors.filter_map(|e| e.suggestion.clone()));
        }
        // A host with `calc()` states a type there.
        if !s.has("R8::calc") {
            d.suggestions.extend(r.new_names.iter().map(|name| {
                Suggestion::words(format!(
                    "give the result a new name, such as {}, since a column keeps its type",
                    s.name(name)
                ))
            }));
        }
        if let Some(Swap { arguments, columns }) = &r.swap {
            let [one, other] = [0, 1].map(|i| (s.name(&columns[i]), s.name(&arguments[i])));
            d.suggestions = vec![Suggestion::words(format!(
                "give {} as {} and {} as {}",
                one.0, one.1, other.0, other.1
            ))];
        }
        d
    }

    /// The error with the arguments of a chart that `swap` states.
    pub(super) fn with_swap(mut self, swap: Option<Swap>) -> Error {
        self.0.swap = swap;
        self
    }

    /// `error -> two arguments`: the arguments of a chart that give it where each takes the
    /// column of the other, for a call that is refused for the kind of a column. The message
    /// suggests the exchange.
    #[doc(hidden)]
    pub fn swapped_arguments(&self) -> Option<[&str; 2]> {
        let swap = self.0.swap.as_ref()?;
        Some([&swap.arguments[0], &swap.arguments[1]])
    }

    /// `error -> bool`: whether the memory of the result refuses the call: its limit,
    /// the address space, or the allocator.
    pub fn is_out_of_memory(&self) -> bool {
        match &self.0.why {
            TableError::Memory(_) => true,
            TableError::NotComputed { why, .. } => matches!(**why, NotComputed::Memory(_)),
            TableError::Worded(_) => self.0.code == READ_MEMORY,
            why => {
                let own = refusal_of(self.0.function.unwrap_or_default()).0;
                own != "table_memory" && why.code() == own
            }
        }
    }

    /// `error -> bool`: whether the call names a column that the table lacks, as an
    /// argument or in an expression.
    pub fn is_unknown_column(&self) -> bool {
        let unknown =
            |errors: &[RuleError]| (errors.iter()).any(|e| e.fault.is_unknown_column().is_some());
        let own = matches!(
            &*self.0.code,
            "unknown_column"
                | "join_key_unknown"
                | "pivot_column_unknown"
                | "unpivot_column_unknown"
        );
        own || match &self.0.why {
            TableError::NotChosen(why) => matches!(&**why, NotChosen::Rule(e) if unknown(e)),
            TableError::NotComputed { why, .. } => {
                matches!(&**why, NotComputed::Rule { errors, .. } if unknown(errors))
            }
            _ => false,
        }
    }

    /// `(error, row) -> error`: the refusal of a call over a table of some rows of a file,
    /// in which a message names the row `row(k)` in place of the row `k` of the table, both
    /// from 0. The numbers of rows that it counts stay.
    pub fn map_rows(mut self, row: impl Fn(u64) -> u64) -> Error {
        match &mut self.0.why {
            TableError::Invalid(errors) => errors.iter_mut().for_each(|e| e.map_rows(&row)),
            TableError::NotChosen(why) => match &mut **why {
                NotChosen::Row(e) => e.row = row(e.row as u64) as usize,
                NotChosen::Undecided(e) => e.missing.first = row(e.missing.first),
                _ => {}
            },
            _ => {}
        }
        self
    }

    /// `(error, change) -> error`: the refusal of a condition that is missing in some rows
    /// with what `change` states of it, such as its text as the user wrote it; any other
    /// error as it is.
    pub fn map_undecided(mut self, change: impl FnOnce(&mut RowsUndecided)) -> Error {
        if let TableError::NotChosen(why) = &mut self.0.why
            && let NotChosen::Undecided(e) = &mut **why
        {
            change(e);
        }
        self
    }

    /// `error -> rows`: the rows in which a condition that chooses rows is missing; `None`
    /// for any other error.
    pub fn rows_undecided(&self) -> Option<&MissingRows> {
        match &self.0.why {
            TableError::NotChosen(why) => match &**why {
                NotChosen::Undecided(e) => Some(&e.missing),
                _ => None,
            },
            _ => None,
        }
    }

    /// `error -> rows`: the rows in which a condition, or an expression of a column computed
    /// for each row, has no value: the first, from 0, their number, and why the first has
    /// none. `None` for any other error, that of an expression of groups included.
    pub fn rows_without_value(&self) -> Option<&RowError> {
        match &self.0.why {
            TableError::NotChosen(why) => match &**why {
                NotChosen::Row(rows) => Some(rows),
                _ => None,
            },
            TableError::NotComputed { why, groups, .. }
                if groups.is_empty() && self.0.function == Some(super::assign::FUNCTION) =>
            {
                match &**why {
                    NotComputed::Row { error, .. } => Some(error),
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// The sentence of the parts that disagree.
    #[cfg(test)]
    pub(super) fn parts(self) -> String {
        match self.0.why {
            TableError::Parts(why) => why,
            other => panic!("{other:?}"),
        }
    }

    /// The refusal itself, for the tests of the facts that it holds.
    #[doc(hidden)]
    pub fn why(&self) -> &TableError {
        &self.0.why
    }
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let text = self.diagnostic(&Neutral).render(&Neutral);
        match f.alternate() {
            true => f.write_str(&text),
            false => f.write_str(text.lines().next().unwrap_or_default()),
        }
    }
}

impl fmt::Debug for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{self:#}")
    }
}

impl std::error::Error for Error {}

/// The refusal of a column that is made outside a table.
impl From<TableError> for Error {
    fn from(why: TableError) -> Error {
        why.of_named(None, TableType::raven().name(), None)
    }
}

impl From<MemoryRefusal> for Error {
    fn from(refused: MemoryRefusal) -> Error {
        TableError::from(refused).into()
    }
}

/// The refusal of a `.r8d` file.
impl From<R8dError> for Error {
    fn from(refused: R8dError) -> Error {
        let of = TableType::raven();
        TableError::from(refused).of_named(Some("R8::read"), of.name(), None)
    }
}

/// The refusal of a column that an operation makes, which the operation then
/// states as its own.
impl From<Error> for TableError {
    fn from(e: Error) -> TableError {
        e.0.why
    }
}

/// Why the core makes no table or column of its own, as its operations hold it
/// before [`Error`] adds the facts of the call.
#[derive(Debug)]
#[doc(hidden)]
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
    /// of cells than of rows, or a fact stated of a name that is no column.
    Write(Box<WriteRefusal>),
    /// A rename of the columns that the call names, or to its new names.
    Rename(Box<RenameRefusal>),
    /// The levels that a call sets or renames.
    Levels(Box<LevelsRefusal>),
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
    /// A calculation that gives `NaN` in a column whose type has a bound.
    Nan(Box<CalculationNan>),
    /// A rule that chooses no rows of the table.
    NotChosen(Box<NotChosen>),
    /// The refusal of a join.
    Join(Box<JoinRefusal>),
    /// The refusal of a pivot, but for its expressions.
    Pivot(Box<PivotRefusal>),
    /// The refusal of an unpivot.
    Unpivot(Box<UnpivotRefusal>),
    /// A name that no type has, with the table type of the nearest name.
    UnknownType {
        /// The name.
        name: String,
        /// The nearest name of a table type.
        nearest: Option<String>,
    },
    /// The name of a type of another kind.
    NotTableType {
        /// The name.
        name: String,
        /// The kind of the type, as a message names it.
        given: &'static str,
    },
    /// The type given for an update, of another name than the table's.
    NotItsType {
        /// The name of the table's type.
        own: QualifiedName,
        /// The name of the type given.
        given: QualifiedName,
    },
    /// An update to a declaration under which the table may mean something else.
    NotUpdated(Box<Redeclared>),
    /// A declaration with problems.
    Declaration(Box<Outcome>),
    /// The refusal of the registry itself.
    Registry(RegistryError),
    /// The refusal of a `.r8d` file, which [`crate::r8d::FileRefused`] words.
    File(Box<R8dError>),
    /// A refusal whose facts another crate holds.
    Worded(Worded),
}

impl TableError {
    /// The refusal of the name `name`, which no table type of `docs` has.
    pub(crate) fn not_table_type(name: &QualifiedName, docs: &Snapshot) -> Error {
        let why = if let Some(found) = docs.find(name) {
            TableError::NotTableType {
                name: name.to_string(),
                given: match found {
                    TypeDef::Struct(_) => "a struct type",
                    TypeDef::Enum(_) => "an enum",
                    TypeDef::Table(_) => "a table type",
                },
            }
        } else {
            let documents = docs.document_set().documents().iter();
            let tables = documents.flat_map(|d| {
                let tables = d.types.iter().filter(|t| matches!(t, TypeDef::Table(_)));
                tables.map(|t| format!("{}::{}", d.namespace, t.name()))
            });
            let tables: Vec<String> = tables.collect();
            let name = name.to_string();
            let near = nearest(&name, tables.iter().map(String::as_str));
            TableError::UnknownType {
                nearest: near.map(str::to_string),
                name,
            }
        };
        why.of_named(None, name, None)
    }

    /// The error of the call of `function` over `x`.
    pub(super) fn of_call(self, function: &'static str, x: &Table) -> Error {
        let group = match &self {
            TableError::NotComputed { groups, why, .. } => match &**why {
                NotComputed::Row {
                    error, first_row, ..
                } => {
                    let by: Vec<&str> = groups.iter().map(|g| &**g).collect();
                    let row = first_row.unwrap_or(error.row);
                    group_cells(OwnedView::new(x), x.def(), &by, row)
                }
                _ => None,
            },
            _ => None,
        };
        let new_names = match &self {
            TableError::Invalid(errors) => new_names(errors, x),
            _ => Vec::new(),
        };
        let mut e = self.of_type(Some(function), x.table_type());
        e.0.rows = Some(x.rows() as u64);
        e.0.group = group;
        e.0.new_names = new_names;
        e
    }

    /// The error of the call of `function` that makes a table of the type `of`.
    pub(super) fn of_type(self, function: Option<&'static str>, of: &TableType) -> Error {
        self.of_named(function, of.name(), Some(of.clone()))
    }

    /// The error of the call of `function` that makes a table of the type `name`,
    /// which is `of`, `None` for a name that no table type has.
    pub(super) fn of_named(
        self,
        function: Option<&'static str>,
        name: &QualifiedName,
        of: Option<TableType>,
    ) -> Error {
        let code = match &self {
            TableError::Memory(_) => refusal_of(function.unwrap_or_default()).0.into(),
            why => why.code(),
        };
        Error(Box::new(Refused {
            code,
            why: self,
            function,
            name: name.clone(),
            of,
            rows: None,
            group: None,
            new_names: Vec::new(),
            swap: None,
        }))
    }

    /// The code of the refusal in the catalog, of the memory without the function of
    /// the call.
    fn code(&self) -> Cow<'static, str> {
        match self {
            TableError::Memory(_) => "table_memory".into(),
            TableError::Parts(_) => "value_problems_argument".into(),
            TableError::Invalid(_) => "value_problems".into(),
            TableError::Other(_) => "declaration_changed".into(),
            TableError::Nan(_) => "expression_no_value".into(),
            TableError::Index(r) => r.code().into(),
            TableError::Write(r) => r.diagnostic(&Neutral).code.into(),
            TableError::Rename(r) => r.code().into(),
            TableError::Levels(r) => r.code().into(),
            TableError::Refused(r) => r.code().into(),
            TableError::NotComputed { columns, why, .. } => {
                match calc_refusal((**why).clone(), columns, &Neutral) {
                    CalcRefusal::Record(d) => d.code.into(),
                    CalcRefusal::NoValue { .. } => "expression_no_value".into(),
                }
            }
            TableError::Join(r) => r.code().into(),
            TableError::Pivot(r) => r.code().into(),
            TableError::Unpivot(r) => r.code().into(),
            TableError::File(e) => e.code().into(),
            TableError::Worded(w) => w.diagnostic(&Neutral).code.into(),
            TableError::UnknownType { .. } => "unknown_type".into(),
            TableError::NotTableType { .. } | TableError::NotItsType { .. } => {
                "value_problems_argument".into()
            }
            TableError::NotUpdated(_) => "update_refused".into(),
            why @ (TableError::Declaration(_) | TableError::Registry(_)) => {
                let raven = TableType::raven();
                why.record(None, raven.name(), None, None, None, &Neutral)
                    .code
                    .into()
            }
            TableError::NotChosen(why) => match &**why {
                NotChosen::Rule(errors) => expression_problems(&[(None, errors.clone())], &Neutral)
                    .code
                    .into(),
                NotChosen::Row(_) => "expression_no_value".into(),
                NotChosen::Undecided(_) => RowsUndecided::CODE.into(),
                NotChosen::Table(why) => Internal::record_of(&Check::from(why.clone()), &Neutral)
                    .code
                    .into(),
                NotChosen::Memory(_) => "table_memory".into(),
            },
        }
    }
}

impl From<MemoryRefusal> for TableError {
    fn from(refused: MemoryRefusal) -> Self {
        TableError::Memory(refused)
    }
}

impl From<StatementFault> for TableError {
    fn from(fault: StatementFault) -> Self {
        match fault {
            StatementFault::Unknown(r) => TableError::Write(Box::new(WriteRefusal::Unknown(r))),
            StatementFault::Refused(r) => TableError::Refused(Box::new(r)),
        }
    }
}

impl From<Redeclared> for TableError {
    fn from(refused: Redeclared) -> Self {
        TableError::Other(Box::new(refused))
    }
}

impl From<R8dError> for TableError {
    fn from(refused: R8dError) -> Self {
        match refused {
            R8dError::Memory(refused) => TableError::Memory(refused),
            refused => TableError::File(Box::new(refused)),
        }
    }
}

impl From<ValueError> for TableError {
    fn from(problem: ValueError) -> Self {
        TableError::Invalid(vec![problem])
    }
}
