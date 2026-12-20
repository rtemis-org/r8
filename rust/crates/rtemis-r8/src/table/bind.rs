//! The check of the table values that a bind joins by rows: one type, the same
//! columns in one order, and each column of one storage, one stored type, one
//! set of levels, and one zone, so that each column of the result is one
//! column of one type; the columns of an unordered open factor take the
//! combined levels instead. The checks cost per value and per column, not per
//! cell, and the host reads its own objects for the comparisons of its storage
//! and its levels.
//!
//! spec: R8/raven#operations

use std::borrow::Cow;

use crate::access::HostZone;
use crate::diagnostic::Received;
use crate::diagnostic::call::field_type;
use crate::diagnostic::tables::TableRefusal;
use crate::ir::{ColumnDef, FieldType, TableDef};
use crate::message::group_digits;
use crate::metadata::TableMetadata;
use crate::name::QualifiedName;
use crate::name_index::NameIndex;
use crate::problem::{Lit, Syntax};
use crate::rules::Shown;

/// The most levels that the refusal of differing levels lists of each value.
const LISTED_LEVELS: usize = 8;

/// The positions of the columns whose levels a bind of `values` combines, in
/// the order of their first difference, or the refusal of the first value that
/// differs from the first value, boxed so that the `Result` stays small (a
/// [`TableRefusal`] exceeds the 128 bytes of clippy's `result_large_err`);
/// each value is its type's qualified name and its metadata, all of the type
/// `def`, whose columns are `names`.
///
/// For each value after the first, in order: its type (`BindType`); its
/// columns (`BindColumns`), which `same(k, None)` compares with the first
/// value's; then, for each column `i`: its storage (`BindColumn` of a type),
/// which `same(k, Some(i))` compares; its levels, which `same_levels(k, i)`
/// compares, where a column that the type declares, or that the first value
/// stores, as an unordered `type_factor_open()`, alone or within
/// `type_option()`, takes the combined levels and any other is refused
/// (`BindColumn` of levels, the first eight of each value's `levels(k, i)`
/// and their number); the zone that `zone(k, i)` gives a date-time column,
/// where an unset zone is one zone (`BindColumn` of a zone); and the type that
/// its metadata stores (`BindColumn` of a type). The refusal of a type writes
/// each value's type of the column in `syntax`: the declared type, else the
/// stored type, else `held_type(k, i)`, the type that the core infers from the
/// host's column ([`crate::access::infer_column_type`]), else "another type".
/// `received(k)` describes the value `k` as the host holds it.
///
/// `seam(k)`, after the columns, is a temporary seam: the host's checks of
/// own rules and facts, which run at their place until the core checks them
/// (rust-tables, slice 5.4b1-iii, which deletes the seam).
/// spec: R8/raven#operations
#[allow(clippy::too_many_arguments)]
pub fn bind_refusal<'z, N: AsRef<str>>(
    def: &TableDef,
    values: &[(&QualifiedName, &TableMetadata)],
    names: &[N],
    same: impl Fn(usize, Option<usize>) -> bool,
    same_levels: impl Fn(usize, usize) -> bool,
    levels: impl Fn(usize, usize) -> Vec<Option<String>>,
    zone: impl Fn(usize, usize) -> Option<HostZone<'z>>,
    held_type: impl Fn(usize, usize) -> Option<FieldType>,
    received: impl Fn(usize) -> Received,
    mut seam: impl FnMut(usize) -> Option<TableRefusal>,
    syntax: &dyn Syntax,
) -> Result<Vec<usize>, Box<TableRefusal>> {
    let Some(&(first, first_meta)) = values.first() else {
        return Ok(Vec::new());
    };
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
    let differing = |k: usize, i: usize, differs: &str, first: String, found: String| {
        Box::new(TableRefusal::BindColumn {
            k: k as u64 + 1,
            column: names[i].as_ref().to_string(),
            differs: differs.to_string(),
            first: Some(first),
            found: Some(found),
            received: received(k),
        })
    };
    let differing_type =
        |k: usize, i: usize| differing(k, i, "type", type_text(0, i), type_text(k, i));
    // The levels of a value's column, each a text or `NA`, the first eight
    // and the number of all where there are more.
    let levels_text = |k: usize, i: usize| -> String {
        let all = levels(k, i);
        let shown: Vec<String> = all
            .iter()
            .take(LISTED_LEVELS)
            .map(|l| match l {
                Some(l) => syntax.lit(&Lit::Str(l.clone())),
                None => syntax.shown(&Shown::Missing),
            })
            .collect();
        match all.len() {
            n if n > LISTED_LEVELS => format!(
                "{}, ... ({} levels)",
                shown.join(", "),
                group_digits(n as u64)
            ),
            _ => shown.join(", "),
        }
    };
    // Whether column `i` is an unordered `type_factor_open()`, declared or
    // stored by the first value, whose levels a bind combines.
    let combines = |i: usize| -> bool {
        let ty = declared(names[i].as_ref())
            .map(|c| &c.ty)
            .or_else(|| first_meta.stored_type(i));
        let ty = match ty {
            Some(FieldType::Option { inner }) => Some(inner.as_ref()),
            ty => ty,
        };
        matches!(ty, Some(FieldType::FactorOpen { ordered: false, .. }))
    };
    let zone_text = |z: &HostZone<'_>| match z.name() {
        Some(n) => syntax.lit(&Lit::Str(n.to_string())),
        None => "unset".to_string(),
    };
    let mut combine = Vec::new();
    let mut combined = Vec::new();
    for (k, &(q, meta)) in values.iter().enumerate().skip(1) {
        if q != first {
            return Err(Box::new(TableRefusal::BindType {
                k: k as u64 + 1,
                type_name: q.to_string(),
                first: first.to_string(),
                received: received(k),
            }));
        }
        if !same(k, None) {
            return Err(Box::new(TableRefusal::BindColumns {
                k: k as u64 + 1,
                first: names.iter().map(|n| n.as_ref().to_string()).collect(),
                received: received(k),
            }));
        }
        if let Some(r) = seam(k) {
            return Err(Box::new(r));
        }
        for i in 0..names.len() {
            if !same(k, Some(i)) {
                return Err(differing_type(k, i));
            }
            if !same_levels(k, i) {
                if !combines(i) {
                    return Err(differing(
                        k,
                        i,
                        "levels",
                        levels_text(0, i),
                        levels_text(k, i),
                    ));
                }
                if combined.is_empty() {
                    combined = vec![false; names.len()];
                }
                if !std::mem::replace(&mut combined[i], true) {
                    combine.push(i);
                }
            }
            // A date-time's zone is part of its type; the storage and the
            // class are one, so value `k` holds a zone where the first does.
            if let Some(a) = zone(0, i)
                && let Some(b) = zone(k, i)
                && a.name() != b.name()
            {
                return Err(differing(k, i, "zone", zone_text(&a), zone_text(&b)));
            }
            // A column of one type: the type that the metadata of each
            // stores, such as one that `r8to_raven(types = )` gives.
            if first_meta.stored_type(i) != meta.stored_type(i) {
                return Err(differing_type(k, i));
            }
        }
    }
    Ok(combine)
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

    fn factor_open() -> FieldType {
        FieldType::FactorOpen {
            ordered: false,
            missing: false,
        }
    }

    /// The refusal of `values` of the type `def`, with columns `a` and `b`,
    /// where `same` compares the host's names and storage, each column holds
    /// one set of levels and no zone, column `b` reads as a double in the
    /// first value and as no column type in the others, and the seam refuses
    /// nothing.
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
            |_, _| true,
            |_, _| Vec::new(),
            |_, _| None,
            |k, _| (k == 0).then(double),
            |_| Received::of(Object::Value),
            |_| None,
            &RSyntax,
        )
        .err()
        .map(|r| *r)
    }

    /// The result of `values` with columns `a` and `b`, where value `k` holds
    /// the levels `levels[k]` in each column, and `zones[k]` in column `a`.
    fn by_levels(
        values: &[(&QualifiedName, &TableMetadata)],
        levels: &[Vec<Option<String>>],
        zones: &[HostZone<'static>],
    ) -> Result<Vec<usize>, Box<TableRefusal>> {
        bind_refusal(
            &raven(),
            values,
            &["a", "b"],
            |_, _| true,
            |k, i| i != 0 || levels[k] == levels[0],
            |k, _| levels[k].clone(),
            |k, i| (i == 0).then(|| zones.get(k).cloned()).flatten(),
            |_, _| None,
            |_| Received::of(Object::Value),
            |_| None,
            &RSyntax,
        )
    }

    fn texts(n: usize) -> Vec<Option<String>> {
        (0..n).map(|j| Some(format!("l{j}"))).collect()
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
        // Column `b` writes the type that the core infers from the host's
        // column, or "another type".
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
    fn differing_levels_are_refused_with_the_first_eight_and_their_number() {
        let (r, m) = (q("pkg::Raven"), stored(&[None, None]));
        let mut two = texts(1);
        two.push(None);
        let Err(TableRefusal::BindColumn {
            k,
            column,
            differs,
            first,
            found,
            ..
        }) = by_levels(&[(&r, &m), (&r, &m)], &[two, texts(1_200)], &[]).map_err(|r| *r)
        else {
            panic!("a refusal of the levels");
        };
        assert_eq!((k, column.as_str(), differs.as_str()), (2, "a", "levels"));
        assert_eq!(first.as_deref(), Some("\"l0\", NA"));
        assert_eq!(
            found.as_deref(),
            Some(
                "\"l0\", \"l1\", \"l2\", \"l3\", \"l4\", \"l5\", \"l6\", \"l7\", ... (1,200 levels)"
            )
        );
    }

    #[test]
    fn an_unordered_open_factor_combines_its_levels_once() {
        let r = q("pkg::Raven");
        let open = Some(FieldType::Option {
            inner: Box::new(factor_open()),
        });
        let m = stored(&[open, None]);
        let combined = by_levels(
            &[(&r, &m), (&r, &m), (&r, &m)],
            &[texts(1), texts(2), texts(3)],
            &[],
        );
        assert_eq!(combined, Ok(vec![0]));
        // An ordered factor of other levels is refused.
        let ordered = stored(&[
            Some(FieldType::FactorOpen {
                ordered: true,
                missing: false,
            }),
            None,
        ]);
        let refused = by_levels(
            &[(&r, &ordered), (&r, &ordered)],
            &[texts(1), texts(2)],
            &[],
        );
        assert!(matches!(
            refused.map_err(|r| *r),
            Err(TableRefusal::BindColumn { ref differs, .. }) if differs == "levels"
        ));
    }

    #[test]
    fn a_date_time_of_another_zone_is_refused_with_each_zone() {
        let (r, m) = (q("pkg::Raven"), stored(&[None, None]));
        let one = [texts(1), texts(1)];
        let zones = [HostZone::Named("UTC".into()), HostZone::Unset];
        let Err(TableRefusal::BindColumn {
            differs,
            first,
            found,
            ..
        }) = by_levels(&[(&r, &m), (&r, &m)], &one, &zones).map_err(|r| *r)
        else {
            panic!("a refusal of the zone");
        };
        assert_eq!(differs, "zone");
        assert_eq!(
            (first.as_deref(), found.as_deref()),
            (Some("\"UTC\""), Some("unset"))
        );
        // Two unset zones are one zone.
        let unset = [HostZone::Unset, HostZone::Unset];
        assert_eq!(
            by_levels(&[(&r, &m), (&r, &m)], &one, &unset),
            Ok(Vec::new())
        );
    }

    #[test]
    fn the_seam_refuses_after_the_columns_and_before_each_column() {
        let r = q("pkg::Raven");
        let (a, b) = (stored(&[None, None]), stored(&[None, Some(double())]));
        let at = std::cell::RefCell::new(Vec::new());
        let refused = bind_refusal(
            &raven(),
            &[(&r, &a), (&r, &a), (&r, &b)],
            &["a", "b"],
            |_, _| true,
            |_, _| true,
            |_, _| Vec::new(),
            |_, _| None,
            |_, _| None,
            |_| Received::of(Object::Value),
            |k| {
                at.borrow_mut().push(k);
                (k == 2).then_some(TableRefusal::BindRows { rows: 0, limit: 0 })
            },
            &RSyntax,
        );
        // The seam of the third value refuses before the check of its stored
        // type.
        assert!(matches!(
            refused.map_err(|r| *r),
            Err(TableRefusal::BindRows { .. })
        ));
        assert_eq!(*at.borrow(), [1, 2]);
    }
}
