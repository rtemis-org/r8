//! The check of the table values that a bind joins by rows: one type, the same
//! columns in one order, and each column of one storage and one stored type,
//! so that each column of the result is one column of one type. The checks
//! cost per value and per column, not per cell, and the host reads its own
//! objects for the comparisons of its storage.
//!
//! spec: R8/raven#operations

use std::borrow::Cow;

use crate::diagnostic::Received;
use crate::diagnostic::call::field_type;
use crate::diagnostic::tables::TableRefusal;
use crate::ir::{ColumnDef, FieldType, TableDef};
use crate::metadata::TableMetadata;
use crate::name::QualifiedName;
use crate::name_index::NameIndex;
use crate::problem::Syntax;

/// The refusal of the first of `values` that differs from the first value,
/// each value its type's qualified name and its metadata, all of the type
/// `def`, whose columns are `names`; `None` where every value binds.
///
/// For each value after the first, in order: its type (`BindType`); its
/// columns (`BindColumns`), which `same(k, None)` compares with the first
/// value's; then, for each column `i`, its storage (`BindColumn` of a type),
/// which `same(k, Some(i))` compares; and the type that its metadata stores
/// (`BindColumn` of a type). The refusal of a type writes each value's type
/// of the column in `syntax`: the declared type, else the stored type, else
/// `held_type(k, i)`, the type that the host reads from its column, else
/// "another type". `received(k)` describes the value `k` as the host holds it.
///
/// `seam(k, None)`, after the columns, and `seam(k, Some(i))`, after the
/// storage of column `i`, are a temporary seam: the host's checks of own
/// rules and facts, and of levels and zones, which run at their places in
/// this order until the core checks them (rust-tables, slices 5.4b1-ii and
/// 5.4b1-iii, which delete the seam).
/// spec: R8/raven#operations
#[allow(clippy::too_many_arguments)]
pub fn bind_refusal<N: AsRef<str>>(
    def: &TableDef,
    values: &[(&QualifiedName, &TableMetadata)],
    names: &[N],
    same: impl Fn(usize, Option<usize>) -> bool,
    held_type: impl Fn(usize, usize) -> Option<FieldType>,
    received: impl Fn(usize) -> Received,
    mut seam: impl FnMut(usize, Option<usize>) -> Option<TableRefusal>,
    syntax: &dyn Syntax,
) -> Option<TableRefusal> {
    let (first, first_meta) = *values.first()?;
    // The declared column of a name, found through the index of the declared
    // names. spec: R8/raven#tables-of-many-columns
    let index = NameIndex::new(def.columns.len());
    let declared = |name: &str| -> Option<&ColumnDef> {
        index
            .find(name, |j| def.columns[j].name.as_str())
            .first()
            .map(|j| &def.columns[j])
    };
    let type_text = |k: usize, i: usize| -> String {
        let ty = declared(names[i].as_ref())
            .map(|c| Cow::Borrowed(&c.ty))
            .or_else(|| values[k].1.stored_type(i).map(Cow::Borrowed))
            .or_else(|| held_type(k, i).map(Cow::Owned));
        ty.as_deref()
            .and_then(field_type)
            .map_or_else(|| "another type".to_string(), |d| syntax.call(&d))
    };
    let differing_type = |k: usize, i: usize| TableRefusal::BindColumn {
        k: k as u64 + 1,
        column: names[i].as_ref().to_string(),
        differs: "type".to_string(),
        first: Some(type_text(0, i)),
        found: Some(type_text(k, i)),
        received: received(k),
    };
    for (k, &(q, meta)) in values.iter().enumerate().skip(1) {
        if q != first {
            return Some(TableRefusal::BindType {
                k: k as u64 + 1,
                type_name: q.to_string(),
                first: first.to_string(),
                received: received(k),
            });
        }
        if !same(k, None) {
            return Some(TableRefusal::BindColumns {
                k: k as u64 + 1,
                first: names.iter().map(|n| n.as_ref().to_string()).collect(),
                received: received(k),
            });
        }
        if let Some(r) = seam(k, None) {
            return Some(r);
        }
        for i in 0..names.len() {
            if !same(k, Some(i)) {
                return Some(differing_type(k, i));
            }
            if let Some(r) = seam(k, Some(i)) {
                return Some(r);
            }
            // A column of one type: the type that the metadata of each
            // stores, such as one that `r8to_raven(types = )` gives.
            if first_meta.stored_type(i) != meta.stored_type(i) {
                return Some(differing_type(k, i));
            }
        }
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::access::ColumnFacts;
    use crate::diagnostic::Object;
    use crate::ir::{DoubleType, FieldDef, IntegerType};
    use crate::metadata::Part;
    use crate::name::Name;
    use crate::problem::r::RSyntax;

    fn raven() -> TableDef {
        crate::ir::json::test_support::from_value(
            serde_json::json!({"name": "Raven", "version": 1, "columns": [], "open": true}),
            &crate::rules::NoLookup,
        )
        .expect("a table type")
    }

    /// A declaration of the column `a`, of integers, beside the open columns.
    fn visits() -> TableDef {
        TableDef {
            columns: vec![ColumnDef::new(FieldDef::new(
                Name::new("a").expect("a name"),
                FieldType::Integer(IntegerType::default()),
            ))],
            ..raven()
        }
    }

    fn q(s: &str) -> QualifiedName {
        QualifiedName::parse(s).expect("a name")
    }

    /// The metadata of the stored types `types`.
    fn stored(types: &[Option<FieldType>]) -> TableMetadata {
        let parts = types
            .iter()
            .map(|t| Part::new(t.clone(), ColumnFacts::default()))
            .collect();
        TableMetadata::empty(0).compose(parts)
    }

    fn double() -> FieldType {
        FieldType::Double(DoubleType::default())
    }

    /// The refusal of `values` of the type `def`, with columns `a` and `b`,
    /// where `same` compares the host's names and storage, column `b` reads
    /// as a double in the first value and as no column type in the others,
    /// and the seam refuses nothing.
    fn refusal(
        def: &TableDef,
        values: &[(&QualifiedName, &TableMetadata)],
        same: impl Fn(usize, Option<usize>) -> bool,
    ) -> Option<TableRefusal> {
        bind_refusal(
            def,
            values,
            &["a", "b"],
            same,
            |k, _| (k == 0).then(double),
            |_| Received::of(Object::Value),
            |_, _| None,
            &RSyntax,
        )
    }

    #[test]
    fn values_of_one_type_and_columns_bind() {
        let (r, m) = (q("pkg::Raven"), stored(&[None, None]));
        let values = [(&r, &m), (&r, &m), (&r, &m)];
        assert_eq!(refusal(&raven(), &values, |_, _| true), None);
        assert_eq!(refusal(&raven(), &values[..1], |_, _| false), None);
    }

    #[test]
    fn a_value_of_another_type_is_refused_at_its_place() {
        let (r, v, m) = (q("pkg::Raven"), q("pkg::Visits"), stored(&[None, None]));
        let Some(TableRefusal::BindType {
            k,
            type_name,
            first,
            ..
        }) = refusal(&raven(), &[(&r, &m), (&r, &m), (&v, &m)], |_, _| true)
        else {
            panic!("a refusal of the type");
        };
        assert_eq!(
            (k, type_name.as_str(), first.as_str()),
            (3, "pkg::Visits", "pkg::Raven")
        );
    }

    #[test]
    fn a_value_of_other_columns_is_refused_with_the_first_values_columns() {
        let (r, m) = (q("pkg::Raven"), stored(&[None, None]));
        let refused = refusal(&raven(), &[(&r, &m), (&r, &m)], |_, i| i.is_some());
        let Some(TableRefusal::BindColumns { k, first, .. }) = refused else {
            panic!("a refusal of the columns");
        };
        assert_eq!((k, first), (2, vec!["a".to_string(), "b".to_string()]));
    }

    #[test]
    fn a_column_of_another_storage_states_each_values_type() {
        let (r, m) = (q("pkg::Raven"), stored(&[None, None]));
        // The declared column `a` writes its declared type in each value.
        let refused = refusal(&visits(), &[(&r, &m), (&r, &m)], |_, i| i != Some(0));
        let Some(TableRefusal::BindColumn {
            column,
            differs,
            first,
            found,
            ..
        }) = refused
        else {
            panic!("a refusal of a column");
        };
        assert_eq!((column.as_str(), differs.as_str()), ("a", "type"));
        assert_eq!(first, found);
        assert_eq!(first.as_deref(), Some("type_integer()"));
        // Column `b` writes the type that the host reads, or "another type".
        let refused = refusal(&raven(), &[(&r, &m), (&r, &m)], |_, i| i != Some(1));
        let Some(TableRefusal::BindColumn { first, found, .. }) = refused else {
            panic!("a refusal of a column");
        };
        assert_eq!(first.as_deref(), Some("type_double()"));
        assert_eq!(found.as_deref(), Some("another type"));
    }

    #[test]
    fn a_column_of_another_stored_type_is_refused_by_its_stored_types() {
        let r = q("pkg::Raven");
        let (a, b) = (
            stored(&[None, Some(double())]),
            stored(&[None, Some(FieldType::Integer(IntegerType::default()))]),
        );
        let Some(TableRefusal::BindColumn {
            k,
            column,
            first,
            found,
            ..
        }) = refusal(&raven(), &[(&r, &a), (&r, &a), (&r, &b)], |_, _| true)
        else {
            panic!("a refusal of a stored type");
        };
        assert_eq!((k, column.as_str()), (3, "b"));
        assert_eq!(first.as_deref(), Some("type_double()"));
        assert_eq!(found.as_deref(), Some("type_integer()"));
    }

    #[test]
    fn the_seam_refuses_at_its_place_between_the_cores_checks() {
        let r = q("pkg::Raven");
        let (a, b) = (stored(&[None, None]), stored(&[None, Some(double())]));
        let at = std::cell::RefCell::new(Vec::new());
        let refused = bind_refusal(
            &raven(),
            &[(&r, &a), (&r, &b)],
            &["a", "b"],
            |_, _| true,
            |_, _| None,
            |_| Received::of(Object::Value),
            |k, i| {
                at.borrow_mut().push((k, i));
                (i == Some(1)).then_some(TableRefusal::BindRows { rows: 0, limit: 0 })
            },
            &RSyntax,
        );
        // The seam of column `b` refuses before the check of its stored type.
        assert!(matches!(refused, Some(TableRefusal::BindRows { .. })));
        assert_eq!(*at.borrow(), [(1, None), (1, Some(0)), (1, Some(1))]);
    }
}
