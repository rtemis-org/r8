//! What the columns of a table are, without a cell of them.

use rtemis_r8::metadata::declared_facts;

use crate::complete::type_words;
use crate::value::Table;

/// A column as its type states it.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct ColumnSummary {
    pub name: String,
    /// The type in brief: `double`, or `factor (3 levels)` without the levels, which are
    /// values of the data.
    pub ty: String,
    pub unit: Option<String>,
    pub description: Option<String>,
}

/// `(table, from, count) -> columns`: at most `count` columns of `t` from the position
/// `from`, from 0. No other column is read.
pub fn column_summaries(t: &Table, from: usize, count: usize) -> Vec<ColumnSummary> {
    let end = from.saturating_add(count).min(t.columns().len());
    let declared = &t.table_type().def().columns;
    let facts = |i: usize| {
        let name = t.names().get(i);
        let is_own = |c: &&rtemis_r8::ir::ColumnDef| c.name.as_str() == name;
        // The declared columns stand first, in their order, and only an optional one lacks.
        let own = declared.get(i).filter(is_own);
        let own = own.or_else(|| declared.iter().find(is_own));
        let of = match own {
            Some(c) => declared_facts(c),
            None => t.metadata().facts(i).cloned().unwrap_or_default(),
        };
        ColumnSummary {
            name: name.to_string(),
            ty: type_words(&t.columns()[i]),
            unit: of.unit,
            description: of.description,
        }
    };
    (from.min(end)..end).map(facts).collect()
}
