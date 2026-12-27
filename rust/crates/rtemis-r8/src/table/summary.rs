//! The table that a summary of the groups of a table's rows gives, as
//! `r8summarize()` and `r8map()` make it: the key columns, each with the type
//! and the facts that it keeps, then the computed columns, each with its type
//! and its unit ([`Summary`]). A host assembles the result of a run and the
//! columns of a dry run from it.

use crate::access::{Access, ColumnFacts, column_type};
use crate::ir::{Column, FieldDef, FieldType, TableDef};
use crate::metadata::TableMetadata;
use crate::name_index::{Found, NameIndex, declared_at};

/// The origin of the type of a column of a summary.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TypeOrigin {
    /// A key column's declared type, or the type that the table's metadata
    /// stores for a column outside its type, which the result keeps, as a
    /// pivot's id columns keep theirs.
    Kept,
    /// The default type of a key column's kind, which the cells of the result
    /// give it.
    Cells,
    /// The type that the call states for a computed column, `calc(type = )`.
    Stated,
    /// The default type of the kind of a computed column, in its zone
    /// (`rules::calc::Computed::column_type()`).
    Computed,
}

/// A column of the result of a summary.
#[derive(Debug, Clone, PartialEq)]
pub struct SummaryColumn<'a> {
    /// The column's name.
    pub name: &'a str,
    /// The column of the table that the column comes from: a key column's own
    /// name, and the column that a map's `each()` stands for; `None` for any
    /// other computed column.
    pub from: Option<&'a str>,
    /// The position of a key's column in the table; `None` for a computed
    /// column and for a key that names no column.
    pub at: Option<usize>,
    /// The column's type; `None` for a key that names no column of the table,
    /// or whose type does not read, which only a dry run meets.
    pub ty: Option<FieldType>,
    /// Where the type comes from.
    pub origin: TypeOrigin,
    /// The column's facts: a key's unit, description, source name, and `of`
    /// where it names another key; a computed column's unit; and whether each is
    /// sensitive.
    pub facts: ColumnFacts,
    /// Whether the column is unique: a key that is unique in the table, of which each
    /// group holds other values.
    pub unique: bool,
}

/// A computed column of a summary, as a run computes it or a dry run infers
/// it.
#[derive(Debug, Clone, PartialEq)]
pub struct Computed<'a> {
    /// The column's name.
    pub name: &'a str,
    /// The column that a map's `each()` stands for, `None` for another column.
    pub from: Option<&'a str>,
    /// The column's type: the stated type, or the default type of its kind.
    pub ty: FieldType,
    /// Whether the call states `ty`.
    pub stated: bool,
    /// The unit of the cells.
    pub unit: Option<String>,
    /// Whether its expression reads a sensitive column.
    pub sensitive: bool,
}

/// The columns of the result of a summary, the keys first.
#[derive(Debug, Clone, PartialEq)]
pub struct Summary<'a> {
    /// The columns, in the order of the result.
    pub columns: Vec<SummaryColumn<'a>>,
    /// The number of key columns, which lead `columns`.
    pub keys: usize,
}

impl<'a> Summary<'a> {
    /// The result of a summary of the valid value `table` of the table `def`,
    /// whose metadata is `meta`, by the key columns `keys`, of the columns
    /// `computed`. The host finds the keys in one call of `positions`, which
    /// gives the first position of each name in order, so that a summary by
    /// many keys reads the table's names once.
    ///
    /// A key that `def` declares has its declared type, unit, and description.
    /// Another key has the type that `meta` stores for it and its facts there,
    /// its `of` kept where it names another key, or else, where `meta` stores
    /// no type, the default type of its kind ([`column_type`]). A fact whose
    /// text is empty is left out. A computed column has its type and its
    /// unit.
    pub fn of<'t, A: Access<'t>>(
        table: A,
        def: &TableDef,
        meta: &TableMetadata,
        positions: &dyn Fn(&[&str]) -> Vec<Option<usize>>,
        keys: &[&'a str],
        computed: impl IntoIterator<Item = Computed<'a>>,
    ) -> Summary<'a> {
        let found = if keys.is_empty() {
            Vec::new()
        } else {
            positions(keys)
        };
        let computed = computed.into_iter();
        let mut columns = Vec::with_capacity(keys.len() + computed.size_hint().0);
        columns.extend(key_columns(table, &def.columns, meta, found, keys));
        columns.extend(computed.map(|c| SummaryColumn {
            name: c.name,
            from: c.from,
            at: None,
            ty: Some(c.ty),
            origin: if c.stated {
                TypeOrigin::Stated
            } else {
                TypeOrigin::Computed
            },
            facts: ColumnFacts {
                unit: c.unit,
                sensitive: c.sensitive,
                ..ColumnFacts::default()
            },
            unique: false,
        }));
        Summary {
            columns,
            keys: keys.len(),
        }
    }

    /// `meta`, the metadata of the result's columns, with the mark `unique` of each key
    /// that has it.
    pub fn marked(&self, meta: TableMetadata) -> TableMetadata {
        match self.columns.iter().any(|c| c.unique) {
            true => meta.with_unique(|i| self.columns[i].unique),
            false => meta,
        }
    }

    /// The key columns.
    pub fn key_columns(&self) -> &[SummaryColumn<'a>] {
        &self.columns[..self.keys]
    }

    /// The computed columns.
    pub fn computed_columns(&self) -> &[SummaryColumn<'a>] {
        &self.columns[self.keys..]
    }
}

/// The key columns of a summary by `keys` of the table `table`, whose declared
/// columns are `declared`, as [`Summary::of`] describes them, each at its
/// position in `found`.
fn key_columns<'t, 'a, A: Access<'t>, C: Column>(
    table: A,
    declared: &[C],
    meta: &TableMetadata,
    found: Vec<Option<usize>>,
    keys: &[&'a str],
) -> Vec<SummaryColumn<'a>> {
    let index = NameIndex::new(declared.len());
    let in_keys = NameIndex::new(keys.len());
    let is_key = |name: &str| in_keys.find(name, |i| keys[i]) != Found::Absent;
    let columns = keys.iter().zip(found).map(|(&k, at)| {
        let c = declared_at(&index, declared, at.unwrap_or(usize::MAX), k);
        let unique = c.map_or_else(|| at.is_some_and(|i| meta.is_unique(i)), C::unique);
        SummaryColumn {
            unique,
            ..key_column(table, c.map(C::field), meta, at, &is_key, k)
        }
    });
    columns.collect()
}

/// The key column `k` of a summary of the table `table`, declared as
/// `declared`, at the position `at`, where `is_key` gives whether a name is a
/// key of the summary; its mark `unique` is the caller's.
fn key_column<'t, 'a, A: Access<'t>>(
    table: A,
    declared: Option<&FieldDef>,
    meta: &TableMetadata,
    at: Option<usize>,
    is_key: &dyn Fn(&str) -> bool,
    k: &'a str,
) -> SummaryColumn<'a> {
    let non_empty = |t: Option<String>| t.filter(|t| !t.is_empty());
    if let Some(c) = declared {
        return SummaryColumn {
            name: k,
            from: Some(k),
            at,
            ty: Some(c.ty.clone()),
            origin: TypeOrigin::Kept,
            facts: ColumnFacts {
                unit: non_empty(c.unit.as_deref().map(str::to_string)),
                description: non_empty(Some(c.description.to_string())),
                sensitive: c.sensitive,
                ..ColumnFacts::default()
            },
            unique: false,
        };
    }
    let stored = at.and_then(|i| meta.stored_type(i));
    let (ty, origin) = match (at, stored) {
        (_, Some(t)) => (Some(t.clone()), TypeOrigin::Kept),
        (Some(i), None) => (
            column_type(meta, i, k, None, table, table.member_at(i, k))
                .ok()
                .map(|t| t.into_owned()),
            TypeOrigin::Cells,
        ),
        (None, None) => (None, TypeOrigin::Cells),
    };
    let f = at.and_then(|i| meta.facts(i)).cloned().unwrap_or_default();
    SummaryColumn {
        name: k,
        from: Some(k),
        at,
        ty,
        origin,
        facts: ColumnFacts {
            unit: non_empty(f.unit),
            description: non_empty(f.description),
            of: non_empty(f.of).filter(|o| is_key(o)),
            source_name: non_empty(f.source_name),
            sensitive: f.sensitive,
        },
        unique: false,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_keys_of_a_summary_are_described_in_time_linear_in_them() {
        crate::wide::assert_linear(|declared, x| {
            let n = declared.len();
            let names: Vec<String> = (0..n).map(|i| format!("c{i}")).collect();
            let keys: Vec<&str> = names.iter().rev().map(String::as_str).collect();
            let found = (0..n).rev().map(Some).collect();
            let columns = key_columns(x, declared, &TableMetadata::empty(n), found, &keys);
            assert!(columns.iter().all(|c| c.origin == TypeOrigin::Kept));
        });
    }
}
