//! The records of the messages and of the refusals of an operation over a table of
//! the core, which every host raises as its conditions.

use super::{Notes, OwnedView, TableError, TypedTable};
use crate::diagnostic::Diagnostic;
use crate::diagnostic::conversions::{Conversions, Named, Subject};
use crate::diagnostic::problems::{Context, NoObjects, Site, record};
use crate::diagnostic::tables::{
    CalcRefusal, Check, ExpressionNoValue, Internal, calc_refusal, expression_problems,
};
use crate::name::QualifiedName;
use crate::problem::Syntax;
use crate::r8d::FileRefused;
use crate::rules::NotChosen;
use crate::rules::key_cells::group_shown;

impl Notes {
    /// The messages of the notes of an operation over a table of the type `ty`, in
    /// the order in which a host raises them, worded in the syntax `s`.
    pub fn records(self, ty: &QualifiedName, s: &dyn Syntax) -> Vec<Diagnostic> {
        let mut changes = Conversions::default();
        changes.add(
            Subject::given_values(Named::Type(ty.to_string())),
            self.changes,
        );
        [
            changes.record(s, false),
            self.default_keys.map(|d| d.record(s)),
            self.pivot_by_default.map(|d| d.record(s)),
            self.aggregates_na.map(|a| a.record(s)),
            self.endpoints_missing.map(|m| m.record(s)),
            self.sort_memory.map(|m| m.record(s)),
            self.rules_dropped.and_then(|r| r.record(s)),
            self.join_rules.and_then(|r| r.record(s)),
            self.join_types.and_then(|t| t.record(s)),
            self.unpivot_types.and_then(|t| t.record(s)),
            self.pivot_types.and_then(|t| t.record(s)),
            self.replaced.and_then(|r| r.record(s)),
            self.type_changed.map(|t| t.record(s)),
            self.facts_dropped.record(s),
            self.memory_share.map(|m| m.record(s)),
        ]
        .into_iter()
        .flatten()
        .collect()
    }
}

impl TableError {
    /// The sentence of a refusal without a record ([`TableError::record()`]) in the
    /// syntax `s`; `None` for one with a record.
    pub fn sentence(&self, s: &dyn Syntax) -> Option<String> {
        match self {
            TableError::Memory(m) => Some(m.headline("The result", s)),
            TableError::Parts(why) => Some(format!("{why}.")),
            TableError::Other(o) => Some(o.sentence(s)),
            _ => None,
        }
    }

    /// The record of the refusal of an operation over `x`, worded in the syntax `s`;
    /// `None` for the memory, whose code is that of the operation, for the parts that
    /// disagree, and for a table of another declaration, which [`TypedTable::new()`]
    /// refuses before an operation.
    pub fn record(&self, x: &TypedTable<'_>, s: &dyn Syntax) -> Option<Diagnostic> {
        Some(match self {
            TableError::Memory(_) | TableError::Parts(_) | TableError::Other(_) => return None,
            TableError::Invalid(errors) => {
                let name = x.table().type_name().expect("the type of a typed table");
                let context = Context::of(Site::Value, &name.to_string());
                record(errors, &context, &NoObjects, x.declarations(), s)
            }
            TableError::Index(r) => r.record(s),
            TableError::Write(r) => r.diagnostic(s),
            TableError::Rename(r) => return r.record(s),
            TableError::Refused(r) => Diagnostic::refusal(&**r, s),
            TableError::Join(r) => Diagnostic::refusal(&**r, s),
            TableError::Pivot(r) => Diagnostic::refusal(&**r, s),
            TableError::Unpivot(r) => Diagnostic::refusal(&**r, s),
            TableError::File(e) => FileRefused::of_bytes(e).record(s),
            TableError::NotComputed {
                columns,
                groups,
                why,
                no_rows,
            } => match calc_refusal((**why).clone(), columns, s) {
                CalcRefusal::Record(d) => *d,
                CalcRefusal::NoValue {
                    column,
                    row,
                    count,
                    cause,
                } => {
                    let by: Vec<&str> = groups.iter().map(|g| &**g).collect();
                    let group = group_shown(OwnedView::new(x.table()), x.def(), &by, row, s);
                    let no_value = ExpressionNoValue {
                        name: Some(column),
                        groups: group.is_some(),
                        first: group.unwrap_or_else(|| (row + 1).to_string()),
                        count,
                        cause,
                        no_rows: *no_rows,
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
                    };
                    Diagnostic::refusal(&no_value, s)
                }
                NotChosen::Table(why) => Internal::record_of(&Check::from(why.clone()), s),
            },
        })
    }
}
