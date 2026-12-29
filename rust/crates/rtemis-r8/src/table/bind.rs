//! The check of the table values that a bind joins by rows: one type, the same
//! columns in one order, the same own rules, the same facts of each column,
//! each column of one storage, one stored type, one set of levels, and one
//! zone, so that each column of the result is one column of one type, and the
//! rows together within the host's limit; the columns of an unordered open
//! factor take the combined levels instead. The checks cost per value and per
//! column, not per cell, and the host reads its own objects for the
//! comparisons of its storage and its levels.

use std::borrow::Cow;

use crate::access::{HostZone, is_sensitive};
use crate::diagnostic::Received;
use crate::diagnostic::bind::ColumnDiffers;
use crate::diagnostic::tables::TableRefusal;
use crate::ir::{ColumnDef, FieldType, TableDef};
use crate::metadata::TableMetadata;
use crate::name::QualifiedName;
use crate::name_index::NameIndex;
use crate::table::facts::Fact;

/// The positions of the columns whose levels a bind of `values` combines, in
/// the order of their first difference, or the refusal of the first value that
/// differs from the first value, boxed so that the `Result` stays small (a
/// [`TableRefusal`] exceeds the 128 bytes of clippy's `result_large_err`);
/// each value is its type's qualified name and its metadata, all of the type
/// `def`, whose columns are `names`.
///
/// For each value after the first, in order: its type (`BindType`); its
/// columns (`BindColumns`), which `same(k, None)` compares with the first
/// value's; its own rules, compared by `==` over their typed IR
/// ([`crate::ir::same_rules`]; `BindRules`); the facts of each column, the first
/// column and the first fact that differ (`BindFact`); then, for each column `i`,
/// a `BindColumn` of one [`ColumnDiffers`]: its storage, which `same(k, Some(i))`
/// compares; its levels, which `same_levels(k, i)` compares and `levels(k, i)`
/// gives, where a column that the type declares, or that the first value stores,
/// as an unordered `type_factor_open()`, alone or within an option, takes the
/// combined levels and any other is refused; the zone that `zone(k, i)` gives a
/// date-time column, where an unset zone is one zone; and the type that its
/// metadata stores. The refusal of a type holds each value's type of the column:
/// the declared type, else the stored type, else `held_type(k, i)`, the type that
/// the core infers from the host's column ([`crate::access::infer_column_type`]).
/// `received(k)` describes the value `k` as the host holds it. After every
/// value, the rows of the values together, each value's `rows(k)`, are at
/// most `limit`, the most rows of a table of the host, such as R's greatest
/// integer, in which a data frame counts its rows (`BindRows`).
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
    rows: impl Fn(usize) -> u64,
    limit: u64,
) -> Result<Vec<usize>, Box<TableRefusal>> {
    let Some(&(first, first_meta)) = values.first() else {
        return Ok(Vec::new());
    };
    // The declared column of a name, found through the index of the declared
    // names.
    let index = NameIndex::new(def.columns.len());
    let declared = |name: &str| -> Option<&ColumnDef> {
        index
            .find(name, |j| def.columns[j].name.as_str())
            .first()
            .map(|j| &def.columns[j])
    };
    // A column is withheld where any of the values holds it sensitive.
    let sensitive = |i: usize| {
        let of = declared(names[i].as_ref()).map(|c| &c.field);
        values.iter().any(|(_, meta)| is_sensitive(of, meta, i))
    };
    let type_of = |k: usize, i: usize| {
        declared(names[i].as_ref())
            .map(|c| Cow::Borrowed(&c.ty))
            .or_else(|| values[k].1.stored_type(i).map(Cow::Borrowed))
            .or_else(|| held_type(k, i).map(Cow::Owned))
    };
    let differing = |k: usize, i: usize, differs: ColumnDiffers| {
        Box::new(TableRefusal::BindColumn {
            k: k as u64 + 1,
            column: names[i].as_ref().to_string(),
            differs: Box::new(differs),
            sensitive: sensitive(i),
            declared: declared(names[i].as_ref()).is_some(),
        })
    };
    let owned = |k: usize, i: usize| type_of(k, i).map(Cow::into_owned);
    let differing_type =
        |k: usize, i: usize| differing(k, i, ColumnDiffers::Type(owned(0, i), owned(k, i)));
    let differing_levels = |k: usize, i: usize| {
        let ty = owned(0, i);
        // The type given to each value admits the missing cells of both.
        let missing = ty.as_ref().is_some_and(FieldType::factor_missing)
            || type_of(k, i).is_some_and(|t| t.factor_missing());
        let differs = ColumnDiffers::Levels {
            first: levels(0, i),
            found: levels(k, i),
            ty,
            missing,
        };
        differing(k, i, differs)
    };
    // Whether column `i` is an unordered `type_factor_open()`, declared or
    // stored by the first value, whose levels a bind combines.
    let combines = |i: usize| -> bool {
        let ty = declared(names[i].as_ref())
            .map(|c| &c.ty)
            .or_else(|| first_meta.stored_type(i));
        matches!(ty, Some(FieldType::FactorOpen { ordered: false, .. }))
    };
    let mut combine = Vec::new();
    let mut combined = Vec::new();
    for (k, &(q, meta)) in values.iter().enumerate().skip(1) {
        if q != first {
            return Err(Box::new(TableRefusal::BindType {
                k: k as u64 + 1,
                type_name: q.to_string(),
                first: first.to_string(),
                fit: None,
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
        // One list of the tables' own rules, which each table's rows
        // satisfy.
        if !crate::ir::same_rules(meta.rules(), first_meta.rules()) {
            return Err(Box::new(TableRefusal::BindRules {
                k: k as u64 + 1,
                first: first_meta.rules().to_vec(),
                found: meta.rules().to_vec(),
            }));
        }
        if let Some(r) = differing_fact(k, first_meta, meta, names) {
            return Err(Box::new(r));
        }
        for i in 0..names.len() {
            if !same(k, Some(i)) {
                return Err(differing_type(k, i));
            }
            if !same_levels(k, i) {
                if !combines(i) {
                    return Err(differing_levels(k, i));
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
                let name = |z: &HostZone<'_>| z.name().map(str::to_string);
                return Err(differing(k, i, ColumnDiffers::Zone(name(&a), name(&b))));
            }
            // A column of one type: the type that the metadata of each
            // stores, such as one that `r8to_raven(types = )` gives.
            if first_meta.stored_type(i) != meta.stored_type(i) {
                return Err(differing_type(k, i));
            }
        }
    }
    // The rows together, which a sum past `u64` also exceeds.
    let together = (0..values.len()).try_fold(0u64, |n, k| n.checked_add(rows(k)));
    match together {
        Some(n) if n <= limit => Ok(combine),
        n => Err(Box::new(TableRefusal::BindRows {
            rows: n.unwrap_or(u64::MAX),
            limit,
        })),
    }
}

/// The refusal of the first column, and its first fact ([`Fact::ALL`]), whose
/// fact in `meta`, the metadata of value `k`, differs from the first value's.
fn differing_fact<N: AsRef<str>>(
    k: usize,
    first: &TableMetadata,
    meta: &TableMetadata,
    names: &[N],
) -> Option<TableRefusal> {
    names.iter().enumerate().find_map(|(i, n)| {
        if first.facts(i) == meta.facts(i) && first.is_unique(i) == meta.is_unique(i) {
            return None;
        }
        Fact::ALL.into_iter().find_map(|fact| {
            let (a, b) = (fact.held(first, i), fact.held(meta, i));
            (a != b).then(|| TableRefusal::BindFact {
                k: k as u64 + 1,
                column: n.as_ref().to_string(),
                fact: fact.name().to_string(),
                first: a.map(str::to_string),
                found: b.map(str::to_string),
            })
        })
    })
}

/// The levels that a bind gives a factor column of values whose levels are
/// `levels`, each level a text or `None` for `NA`, in the order of R's `c()` of
/// factors: the first value's levels in their order, then each level of a later
/// value that is not yet among them, in that value's order; with, for each
/// value, the map of its codes to the combined levels (`maps[k][c - 1]` is the
/// new code of the code `c`, from 1), or `None` where each code keeps its
/// value, as the first value's codes always do. An `NA` level maps to
/// `missing`.
pub fn combined_levels(levels: &[Vec<Option<String>>], missing: i32) -> CombinedLevels {
    let mut all: Vec<String> = Vec::new();
    let mut index: std::collections::HashMap<&str, i32> = std::collections::HashMap::new();
    for l in levels.iter().flatten().flatten() {
        if !index.contains_key(l.as_str()) {
            index.insert(l, all.len() as i32 + 1);
            all.push(l.clone());
        }
    }
    let maps = levels
        .iter()
        .map(|part| {
            let map: Vec<i32> = part
                .iter()
                .map(|l| {
                    l.as_deref()
                        .and_then(|l| index.get(l))
                        .copied()
                        .unwrap_or(missing)
                })
                .collect();
            let same = map.iter().enumerate().all(|(k, &c)| c == k as i32 + 1);
            (!same).then_some(map)
        })
        .collect();
    CombinedLevels { levels: all, maps }
}

/// The combined levels of a factor column of a bind, and the map of each
/// value's codes ([`combined_levels`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CombinedLevels {
    /// The levels of the result, in order.
    pub levels: Vec<String>,
    /// For each value, the new code of each of its codes, or `None` where its
    /// codes keep their values.
    pub maps: Vec<Option<Vec<i32>>>,
}

/// Writes into `to` each code of `from` through `map` ([`CombinedLevels`]'s
/// map of one value): `missing` stays `missing`, and a code outside the map
/// becomes `missing`.
pub fn map_codes(from: &[i32], to: &mut [i32], map: &[i32], missing: i32) {
    for (t, &c) in to.iter_mut().zip(from) {
        *t = match c {
            c if c == missing => missing,
            c => usize::try_from(c - 1)
                .ok()
                .and_then(|k| map.get(k))
                .copied()
                .unwrap_or(missing),
        };
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::access::ColumnFacts;
    use crate::diagnostic::Object;
    use crate::diagnostic::bind::rule_texts;
    use crate::ir::{DoubleType, FieldDef, FieldPath, IntegerType, Logic, Operator, RuleDef};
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

    /// The rule `a < b`, of the ID `id`, which applies where `b < a` with
    /// `when`.
    fn less(id: Option<&str>, when: bool) -> RuleDef {
        let at = |c: &str| Logic::Path(FieldPath::new(&[c]).expect("a path"));
        let lt = |a: &str, b: &str| Logic::Call {
            op: Operator::Lt,
            args: [at(a), at(b)].into(),
        };
        RuleDef {
            id: id.map(|id| Name::new(id).expect("a name")),
            invariant: lt("a", "b"),
            when: when.then(|| lt("b", "a")),
            description: None,
            inherited_from: None,
        }
    }

    /// The metadata of columns `a` and `b` with the facts `facts`.
    fn with_facts(facts: [ColumnFacts; 2]) -> TableMetadata {
        let parts = facts.into_iter().map(|f| Part::new(None, f)).collect();
        TableMetadata::empty(0).compose(parts)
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
    /// first value and as no column type in the others, and each value holds
    /// one row.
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
            |_| 1,
            u64::MAX,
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
        by_levels_of(&raven(), values, levels, zones)
    }

    /// [`by_levels`] of values of the table `def`.
    fn by_levels_of(
        def: &TableDef,
        values: &[(&QualifiedName, &TableMetadata)],
        levels: &[Vec<Option<String>>],
        zones: &[HostZone<'static>],
    ) -> Result<Vec<usize>, Box<TableRefusal>> {
        bind_refusal(
            def,
            values,
            &["a", "b"],
            |_, _| true,
            |k, i| i != 0 || levels[k] == levels[0],
            |k, _| levels[k].clone(),
            |k, i| (i == 0).then(|| zones.get(k).cloned()).flatten(),
            |_, _| None,
            |_| Received::of(Object::Value),
            |_| 1,
            u64::MAX,
        )
    }

    /// The column of `refused`, what differs, and each value's as R words it.
    fn worded(refused: Option<TableRefusal>) -> (u64, String, &'static str, [String; 2]) {
        let Some(TableRefusal::BindColumn {
            k,
            column,
            differs,
            sensitive,
            ..
        }) = refused
        else {
            panic!("a refusal of a column: {refused:?}");
        };
        let (first, found) = differs.texts(sensitive, &RSyntax);
        (k, column, differs.noun(), [first, found])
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
        let one = "type_integer()".to_string();
        assert_eq!(worded(refused), (2, "a".into(), "type", [one.clone(), one]));
        // Column `b` writes the type that the core infers from the host's
        // column, or "another type".
        let refused = refusal(&raven(), &[(&r, &m), (&r, &m)], |_, i| i != Some(1));
        let texts = ["type_double()", "another type"].map(String::from);
        assert_eq!(worded(refused), (2, "b".into(), "type", texts));
    }

    #[test]
    fn a_column_of_another_stored_type_is_refused_by_its_stored_types() {
        let r = q("pkg::Raven");
        let (a, b) = (
            stored(&[None, Some(double())]),
            stored(&[None, Some(FieldType::Integer(IntegerType::default()))]),
        );
        let refused = refusal(&raven(), &[(&r, &a), (&r, &a), (&r, &b)], |_, _| true);
        let texts = ["type_double()", "type_integer()"].map(String::from);
        assert_eq!(worded(refused), (3, "b".into(), "type", texts));
    }

    #[test]
    fn differing_levels_are_refused_with_the_first_eight_and_their_number() {
        let (r, m) = (q("pkg::Raven"), stored(&[None, None]));
        let mut two = texts(1);
        two.push(None);
        let refused = by_levels(&[(&r, &m), (&r, &m)], &[two, texts(1_200)], &[]);
        let eight =
            "\"l0\", \"l1\", \"l2\", \"l3\", \"l4\", \"l5\", \"l6\", \"l7\", ... (1,200 levels)";
        let texts = ["\"l0\", NA", eight].map(String::from);
        let refused = worded(refused.err().map(|r| *r));
        assert_eq!(refused, (2, "a".into(), "levels", texts));
    }

    /// Where values are hidden, or where the type marks the column, the levels are
    /// a count, and no suggestion writes them.
    #[test]
    fn withheld_levels_are_a_count() {
        use crate::diagnostic::{Diagnostic, Refusal};
        let mut def = visits();
        def.columns[0].field.ty = FieldType::FactorOpen {
            ordered: true,
            missing: false,
        };
        let (r, m) = (q("pkg::Visits"), stored(&[None, None]));
        let level = |l: &str| Some(l.to_string());
        let levels = [
            ["a", "b"].map(level).to_vec(),
            ["b", "a"].map(level).to_vec(),
        ];
        for (sensitive, hidden) in [(false, false), (false, true), (true, false)] {
            def.columns[0].field.sensitive = sensitive;
            let syntax = &RSyntax;
            let s = crate::problem::ValuesHidden { syntax, hidden };
            let refused = by_levels_of(&def, &[(&r, &m), (&r, &m)], &levels, &[]).unwrap_err();
            let text = Diagnostic::refusal(&*refused, &s).render(&s);
            let shown = !(sensitive || hidden);
            assert_eq!(text.contains("\"b\""), shown, "{text}");
            assert_eq!(text.contains("2 in number"), !shown, "{text}");
            assert_eq!(refused.suggestions(&s).len(), usize::from(shown));
        }
    }

    #[test]
    fn an_unordered_open_factor_combines_its_levels_once() {
        let r = q("pkg::Raven");
        let open = Some(crate::ir::build::with_missing(factor_open(), true));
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
            Err(TableRefusal::BindColumn { ref differs, .. }) if differs.noun() == "levels"
        ));
    }

    #[test]
    fn differing_levels_suggest_the_call_that_resolves_them() {
        use crate::diagnostic::Refusal;
        let r = q("pkg::Raven");
        let suggested = |m: &TableMetadata, levels: [Vec<Option<String>>; 2]| -> Vec<String> {
            match by_levels(&[(&r, m), (&r, m)], &levels, &[]) {
                Err(refused) => refused
                    .suggestions(&RSyntax)
                    .iter()
                    .map(|x| x.text(&RSyntax))
                    .collect(),
                Ok(_) => panic!("a refusal of the levels"),
            }
        };
        let level = |l: &str| Some(l.to_string());
        let (ab, ba) = (vec![level("a"), level("b")], vec![level("b"), level("a")]);
        // An unordered closed factor: the open factor, which a bind combines.
        let closed = stored(&[
            Some(FieldType::Factor {
                levels: ["a", "b"].map(Box::from).into(),
                ordered: false,
                missing: false,
            }),
            None,
        ]);
        let open = suggested(&closed, [ab.clone(), ba.clone()]);
        assert_eq!(open.len(), 1);
        assert!(open[0].contains("type_factor_open()"), "{open:?}");
        // With missing cells, the open factor that admits them.
        let missing = stored(&[
            Some(FieldType::Factor {
                levels: ["a", "b"].map(Box::from).into(),
                ordered: false,
                missing: true,
            }),
            None,
        ]);
        let open = suggested(&missing, [ab.clone(), ba.clone()]);
        assert!(
            open[0].contains("type_factor_open(allow_missing = TRUE)"),
            "{open:?}"
        );
        // An ordered factor whose levels are the first's in another order:
        // the first value's type, with `reorder_levels`.
        let ordered = stored(&[
            Some(FieldType::FactorOpen {
                ordered: true,
                missing: false,
            }),
            None,
        ]);
        let reorder = suggested(&ordered, [ab.clone(), ba]);
        assert_eq!(reorder.len(), 1);
        assert!(
            reorder[0].contains("reorder_levels = TRUE")
                && reorder[0].contains("ordered = TRUE")
                && reorder[0].ends_with("gives each value the first value's order of levels"),
            "{reorder:?}"
        );
        // Ordered levels of another set: no call decides their order.
        assert!(suggested(&ordered, [ab, vec![level("a"), level("c")]]).is_empty());
    }

    #[test]
    fn a_date_time_of_another_zone_is_refused_with_each_zone() {
        let (r, m) = (q("pkg::Raven"), stored(&[None, None]));
        let one = [texts(1), texts(1)];
        let zones = [HostZone::Named("UTC".into()), HostZone::Unset];
        let refused = by_levels(&[(&r, &m), (&r, &m)], &one, &zones)
            .err()
            .map(|r| *r);
        let texts = ["\"UTC\"", "unset"].map(String::from);
        assert_eq!(worded(refused), (2, "a".into(), "zone", texts));
        // Two unset zones are one zone.
        let unset = [HostZone::Unset, HostZone::Unset];
        assert_eq!(
            by_levels(&[(&r, &m), (&r, &m)], &one, &unset),
            Ok(Vec::new())
        );
    }

    #[test]
    fn other_own_rules_are_refused_with_each_values_rules_in_the_syntax() {
        let r = q("pkg::Raven");
        let none = stored(&[None, None]);
        let ruled =
            stored(&[None, None]).with_rules(vec![less(Some("A"), true), less(None, false)]);
        let Some(TableRefusal::BindRules { k, first, found }) =
            refusal(&raven(), &[(&r, &ruled), (&r, &none)], |_, _| true)
        else {
            panic!("a refusal of the rules");
        };
        // Each rule's ID and its condition, as R's binding writes it, with
        // the condition under which it applies.
        let a = (Some("A".to_string()), "a < b, where b < a".to_string());
        assert_eq!(
            (k, rule_texts(&first, &RSyntax), found),
            (2, vec![a, (None, "a < b".to_string())], vec![])
        );
        // One rule list in two values binds.
        assert_eq!(
            refusal(&raven(), &[(&r, &ruled), (&r, &ruled)], |_, _| true),
            None
        );
    }

    #[test]
    fn a_differing_fact_names_the_first_column_and_fact_that_differ() {
        let r = q("pkg::Raven");
        let facts = |unit: &str, description: &str| ColumnFacts {
            unit: Some(unit.to_string()),
            description: Some(description.to_string()),
            ..ColumnFacts::default()
        };
        let a = with_facts([ColumnFacts::default(), facts("kg", "weight")]);
        let b = with_facts([ColumnFacts::default(), facts("g", "mass")]);
        let Some(TableRefusal::BindFact {
            k,
            column,
            fact,
            first,
            found,
        }) = refusal(&raven(), &[(&r, &a), (&r, &b)], |_, _| true)
        else {
            panic!("a refusal of a fact");
        };
        assert_eq!((k, column.as_str(), fact.as_str()), (2, "b", "unit"));
        assert_eq!(
            (first.as_deref(), found.as_deref()),
            (Some("kg"), Some("g"))
        );
    }

    /// The result of `values` of `rows` rows each, under the limit `limit`.
    fn by_rows(
        values: &[(&QualifiedName, &TableMetadata)],
        rows: u64,
        limit: u64,
    ) -> Result<Vec<usize>, Box<TableRefusal>> {
        bind_refusal(
            &raven(),
            values,
            &["a", "b"],
            |_, _| true,
            |_, _| true,
            |_, _| Vec::new(),
            |_, _| None,
            |_, _| None,
            |_| Received::of(Object::Value),
            |_| rows,
            limit,
        )
    }

    #[test]
    fn rows_together_past_the_hosts_limit_are_refused() {
        let (r, m) = (q("pkg::Raven"), stored(&[None, None]));
        let values = [(&r, &m), (&r, &m)];
        assert_eq!(by_rows(&values, 5, 10), Ok(Vec::new()));
        assert_eq!(
            by_rows(&values, 5, 9).map_err(|r| *r),
            Err(TableRefusal::BindRows { rows: 10, limit: 9 })
        );
        // A sum past `u64` is past every limit.
        assert_eq!(
            by_rows(&values, u64::MAX, u64::MAX).map_err(|r| *r),
            Err(TableRefusal::BindRows {
                rows: u64::MAX,
                limit: u64::MAX
            })
        );
    }

    #[test]
    fn the_first_difference_refuses_in_the_order_of_the_checks() {
        let r = q("pkg::Raven");
        let plain = stored(&[None, Some(double())]);
        let ruled = stored(&[None, None]).with_rules(vec![less(None, false)]);
        let faced = with_facts([
            ColumnFacts {
                unit: Some("kg".to_string()),
                ..ColumnFacts::default()
            },
            ColumnFacts::default(),
        ])
        .with_rules(vec![less(None, false)]);
        let code = |values: &[(&QualifiedName, &TableMetadata)], same: bool| {
            refusal(&raven(), values, move |_, i| same || i.is_some()).map(|r| match r {
                TableRefusal::BindColumns { .. } => "columns",
                TableRefusal::BindRules { .. } => "rules",
                TableRefusal::BindFact { .. } => "fact",
                TableRefusal::BindColumn { .. } => "column",
                _ => "other",
            })
        };
        // The columns before the rules, the rules before the facts, and the
        // facts before each column's stored type; then the rows.
        assert_eq!(code(&[(&r, &plain), (&r, &ruled)], false), Some("columns"));
        assert_eq!(code(&[(&r, &plain), (&r, &faced)], true), Some("rules"));
        assert_eq!(code(&[(&r, &ruled), (&r, &faced)], true), Some("fact"));
        assert_eq!(code(&[(&r, &plain), (&r, &ruled)], true), Some("rules"));
        assert_eq!(
            code(
                &[
                    (&r, &ruled),
                    (
                        &r,
                        &stored(&[None, Some(double())]).with_rules(vec![less(None, false)])
                    )
                ],
                true
            ),
            Some("column")
        );
        assert_eq!(
            by_rows(&[(&r, &plain), (&r, &ruled)], 5, 9)
                .map_err(|e| matches!(*e, TableRefusal::BindRules { .. })),
            Err(true)
        );
    }

    #[test]
    fn combined_levels_follow_cs_order_and_map_each_later_values_codes() {
        let l = |v: &[Option<&str>]| v.iter().map(|x| x.map(str::to_string)).collect::<Vec<_>>();
        let combined = combined_levels(
            &[
                l(&[Some("a"), Some("b")]),
                l(&[Some("a"), Some("b")]),
                l(&[Some("c"), Some("a")]),
                l(&[None, Some("b")]),
            ],
            i32::MIN,
        );
        assert_eq!(combined.levels, ["a", "b", "c"]);
        // The first value's codes and those of a value of the same levels keep
        // their values; the others map.
        assert_eq!(
            combined.maps,
            [None, None, Some(vec![3, 1]), Some(vec![i32::MIN, 2])]
        );
        let mut to = [0; 5];
        map_codes(&[1, 2, i32::MIN, 3, 0], &mut to, &[3, 1], i32::MIN);
        // A missing code, and a code outside the map, are missing.
        assert_eq!(to, [3, 1, i32::MIN, i32::MIN, i32::MIN]);
    }
}
