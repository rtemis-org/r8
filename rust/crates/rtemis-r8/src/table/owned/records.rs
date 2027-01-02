//! The records of the messages and of the refusals of an operation over a table of
//! the core, which every host raises as its conditions.

use super::update::FUNCTION as UPDATE;
use super::{Notes, OwnedView, Table, TableError};
use crate::diagnostic::conversions::{Conversions, Named, Subject};
use crate::diagnostic::messages::dispatch::UpdateRefused;
use crate::diagnostic::problems::{Attempt, Context, NoObjects, Site, record};
use crate::diagnostic::relations::Relation;
use crate::diagnostic::tables::{
    CalcRefusal, Check, ExpressionNoValue, Internal, calc_refusal, expression_problems,
};
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::layout::LayoutOptions;
use crate::memory::{CallMemory, MemoryRefusal};
use crate::name::{QualifiedName, nearest_clause};
use crate::problem::Syntax;
use crate::r8d::FileRefused;
use crate::rules::key_cells::group_text;
use crate::rules::{NoLookup, NotChosen, Shown, TypeLookup};
use crate::table_type::TableType;
use crate::text::Text;

impl Table {
    /// The result `made` of the call of `function` over the table, whose notes and
    /// whose error hold the facts of their messages.
    pub(super) fn done<T>(
        &self,
        function: &'static str,
        made: Result<(T, Notes), TableError>,
    ) -> Result<(T, Notes), super::Error> {
        match made {
            Ok((made, notes)) => Ok((made, notes.of(self.type_name()))),
            Err(why) => Err(why.of_call(function, self)),
        }
    }

    /// `(table, options) -> text`: the print of the table, the grid that every host
    /// shows: its type and shape, its columns with their types and units, its first
    /// and its last rows, and its own rules, in the width and with the number of
    /// rows that `options` states. The cells of a `sensitive` column are withheld.
    pub fn layout(&self, options: &LayoutOptions) -> Text {
        let ty = self.table_type();
        crate::layout::layout(OwnedView::new(self), ty.name(), ty, options)
    }
}

impl Notes {
    /// The notes of a call over a table of the type `ty`; notes without a message
    /// hold no type.
    pub(super) fn of(self, ty: &QualifiedName) -> Notes {
        match self.is_empty() {
            true => self,
            false => Notes {
                of: Some(ty.clone()),
                ..self
            },
        }
    }

    /// `notes -> bool`: whether the call has nothing to state.
    pub fn is_empty(&self) -> bool {
        *self == Notes::default()
    }

    /// `(notes, syntax) -> diagnostics`: the messages of the call, in the order in
    /// which a host raises them, worded in the syntax `s`.
    pub fn diagnostics(&self, s: &dyn Syntax) -> Vec<Diagnostic> {
        let mut changes = Conversions::default();
        let name = self.of.as_ref().map(ToString::to_string);
        let subject = Subject::given_values(Named::Type(name.unwrap_or_default()));
        changes.add(subject, self.changes.clone());
        [
            changes.record(s, false),
            self.default_keys.as_ref().map(|d| d.record(s)),
            self.pivot_by_default.as_ref().map(|d| d.record(s)),
            self.rows_missing.as_ref().map(|m| m.record(s)),
            self.endpoints_missing.as_ref().map(|m| m.record(s)),
            self.sort_memory.as_ref().map(|m| m.record(s)),
            self.rules_dropped.as_ref().and_then(|r| r.record(s)),
            self.join_rules.as_ref().and_then(|r| r.record(s)),
            self.join_types.as_ref().and_then(|t| t.record(s)),
            self.unpivot_types.as_ref().and_then(|t| t.record(s)),
            self.unique_not_kept.as_ref().and_then(|u| u.record(s)),
            self.pivot_types.as_ref().and_then(|t| t.record(s)),
            self.replaced.as_ref().and_then(|r| r.record(s)),
            self.levels_removed.as_ref().map(|l| l.record(s)),
            self.type_changed.as_ref().map(|t| t.record(s)),
            self.nan_made_missing.as_ref().map(|n| n.record(s)),
            self.rows_omitted.as_ref().map(|r| r.record(s)),
            self.facts_dropped.record(s),
            self.text_marks.record(s),
            self.memory_share.as_ref().map(|m| m.record(s)),
        ]
        .into_iter()
        .flatten()
        .chain(self.nan_results.iter().map(|n| n.record(s)))
        .chain(self.comparisons_nan.iter().map(|n| n.record(s)))
        .chain(self.worded.iter().map(|w| w.diagnostic(s)))
        .collect()
    }
}

/// The parts that disagree, `why`, as a sentence.
fn sentence(why: &str) -> String {
    let mut chars = why.chars();
    let first = chars.next().map(|c| c.to_ascii_uppercase());
    let first = first.map(String::from).unwrap_or_default();
    format!("{first}{}.", chars.as_str())
}

impl TableError {
    /// The record of the refusal of the call of `function` over a table of the type
    /// `name`, whose definition is `of`, and of `rows` rows, worded in the syntax
    /// `s`. `group` holds the
    /// keys of the first group in which an expression has no value.
    pub(super) fn record(
        &self,
        function: Option<&str>,
        name: &QualifiedName,
        of: Option<&TableType>,
        rows: Option<u64>,
        group: Option<&[(String, Shown)]>,
        s: &dyn Syntax,
    ) -> Diagnostic {
        match self {
            TableError::Memory(memory) => memory_refused(function, memory, rows, s),
            TableError::Parts(why) => Diagnostic::new(
                "value_problems_argument",
                Kind::Argument,
                Severity::Error,
                sentence(why),
            ),
            TableError::Other(o) => o.record(s),
            TableError::Invalid(errors) => {
                let mut context = Context::of(Site::Value, &name.to_string());
                if function == Some(UPDATE) {
                    context.attempt = Attempt::Update;
                }
                let docs = of.map_or(&NoLookup as &dyn TypeLookup, |of| of);
                record(errors, &context, &NoObjects, docs, s)
            }
            TableError::Index(r) => r.record(s),
            TableError::Write(r) => r.diagnostic(s),
            // A refusal without a record of its own holds problems, which
            // `TableError::Invalid` states.
            TableError::Levels(r) => r.record(s),
            TableError::Rename(r) => r.record(s).expect("a rename refused by its names"),
            TableError::UnknownType { name, nearest } => {
                let mut d = Diagnostic::refusal(&Relation::unknown_type(name), s);
                if let Some(near) = nearest {
                    let clause = nearest_clause(name, near);
                    let near = Suggestion::words(format!("use the type `{near}`, {clause}"));
                    d.suggestions.insert(0, near);
                }
                d
            }
            TableError::NotTableType { name, given } => Diagnostic::new(
                "value_problems_argument",
                Kind::Argument,
                Severity::Error,
                format!("`{name}` must be a table type, not {given}."),
            ),
            TableError::NotItsType { own, given } => Diagnostic {
                suggestions: vec![Suggestion::words(format!(
                    "to make a table of the type `{given}` of it, use {}",
                    s.function("R8::convert")
                ))],
                ..Diagnostic::new(
                    "value_problems_argument",
                    Kind::Argument,
                    Severity::Error,
                    format!(
                        "The type to update the table to must be `{own}`, the type of the table, not `{given}`."
                    ),
                )
            },
            TableError::NotUpdated(types) => {
                let found = types.difference(s);
                let message = format!("it was {}; {}", found.what(), found.reason());
                Diagnostic::message(&UpdateRefused { message }, s)
            }
            TableError::Declaration(o) => o.refusal(s).expect("a declaration with problems"),
            TableError::Registry(e) => e.record(s),
            TableError::Refused(r) => Diagnostic::refusal(&**r, s),
            TableError::Join(r) => Diagnostic::refusal(&**r, s),
            TableError::Pivot(r) => Diagnostic::refusal(&**r, s),
            TableError::Unpivot(r) => Diagnostic::refusal(&**r, s),
            TableError::File(e) => FileRefused::of_bytes(e).record(s),
            TableError::Worded(w) => w.diagnostic(s),
            TableError::Nan(n) => n.refusal(s),
            TableError::NotComputed {
                columns,
                why,
                no_rows,
                ..
            } => match calc_refusal((**why).clone(), columns, s) {
                CalcRefusal::Record(d) => *d,
                CalcRefusal::NoValue {
                    column,
                    row,
                    count,
                    cause,
                    guarded,
                } => {
                    let group = group.map(|g| group_text(g, s));
                    let no_value = ExpressionNoValue {
                        name: Some(column),
                        groups: group.is_some(),
                        first: group.unwrap_or_else(|| (row + 1).to_string()),
                        count,
                        cause,
                        no_rows: *no_rows,
                        guarded,
                    };
                    Diagnostic::refusal(&no_value, s)
                }
            },
            TableError::NotChosen(why) => match &**why {
                NotChosen::Rule(errors) => expression_problems(&[(None, errors.clone())], s),
                NotChosen::Row(e) => {
                    let no_value = ExpressionNoValue {
                        name: None,
                        groups: false,
                        first: (e.row + 1).to_string(),
                        count: e.count as u64,
                        cause: e.cause,
                        no_rows: false,
                        // The word of a condition is the user's answer for such a row.
                        guarded: None,
                    };
                    Diagnostic::refusal(&no_value, s)
                }
                NotChosen::Undecided(e) => Diagnostic::refusal(&**e, s),
                NotChosen::Table(why) => Internal::record_of(&Check::from(why.clone()), s),
                NotChosen::Memory(memory) => memory_refused(function, memory, rows, s),
            },
        }
    }
}

/// The record of the refusal `memory` of a call of `function` over a table of `rows` rows.
fn memory_refused(
    function: Option<&str>,
    memory: &MemoryRefusal,
    rows: Option<u64>,
    s: &dyn Syntax,
) -> Diagnostic {
    let refused = CallMemory {
        function,
        memory,
        rows,
    };
    Diagnostic::refusal(&refused, s)
}
