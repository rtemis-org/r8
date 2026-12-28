//! The conversion of a table value to a declared table type, the conversion of
//! `r8convert()` from a raven or a value of another table type.
//!
//! The type decides the columns that it declares, and the result keeps the rest
//! of the table: the types and the facts of the other columns, and its rules. A
//! rule that the type declares is held once, by the type, and a rule whose ID
//! another rule of the type has takes a number
//! ([`crate::metadata::merge_rules`]). A rule that reads a column that the
//! table lacks is left, as a raven of the table leaves it, so that a value
//! converts as its raven does. [`Replaced`] lists what the declaration replaces,
//! for the message of the call.
//!
//! [`convert`] reads no cell. It gives the part of the result that the host
//! checks ([`Part`]): the declared columns whose types do not follow from those
//! of the table, the rules of the type that the table does not hold, and the
//! rules of the table that read a column whose type changes.

use std::borrow::Cow;
use std::collections::HashSet;

use super::facts::{Fact, MARKED};
use super::part::Part;
use crate::access::{ColumnFacts, is_sensitive};
use crate::diagnostic::rules_dropped::{Lacking, RulesDropped};
use crate::diagnostic::{Diagnostic, Kind, Severity};
use crate::ir::notation::column_notation;
use crate::ir::{ColumnDef, FieldType, RuleDef, TableDef};
use crate::message::pluralize;
use crate::metadata::{ColumnKind, Distinct, Merged, TableMetadata, declared_facts, merge_rules};
use crate::name_index::NameIndex;
use crate::problem::{Lit, Syntax};
use crate::refine::{is_column_within, loosens};
use crate::rules::rule_reads;

/// The qualified name of the function of a conversion, which an update replaces
/// with its own.
const FUNCTION: &str = "R8::convert";

/// The value that a conversion gives, before its check.
#[derive(Debug, Clone)]
pub struct Converted {
    /// The metadata of the result, in the order of the table's columns: a
    /// declared column stores nothing.
    pub meta: TableMetadata,
    /// The part of the result to check; `None` where the table lacks a required
    /// column of the type, or has a column that a closed type does not admit:
    /// the check of the whole result then lists every problem.
    pub part: Option<Part>,
    /// Whether the cells of each column of the table are checked and put in the
    /// stored form of the declared type, by the position in the table.
    pub cells: Vec<bool>,
    /// The rules of the table that read a column that it lacks.
    pub dropped: RulesDropped,
    /// What the declaration replaces.
    pub replaced: Replaced,
}

/// A column whose type or facts the declaration replaces.
#[derive(Debug, Clone, PartialEq)]
pub struct ReplacedColumn {
    /// The column.
    pub column: String,
    /// The type in the table and the declared type, where the table's states a
    /// constraint that the declared one does not.
    pub types: Option<(FieldType, FieldType)>,
    /// Whether the table's type or the declared one marks the column
    /// `sensitive`.
    pub sensitive: bool,
    /// Each fact that differs, with its text in the table and in the
    /// declaration.
    pub facts: Vec<(Fact, String, Option<String>)>,
}

impl ReplacedColumn {
    /// What the declaration `c` replaces of a column that it declares, which is of the
    /// type `held` in the table, `None` where no declaration and no call stated one,
    /// has the facts `facts`, and is `sensitive` and `unique` as `marks` gives;
    /// `None` where `c` states each of them.
    pub(super) fn of(
        held: Option<&FieldType>,
        facts: &ColumnFacts,
        (sensitive, unique): (bool, bool),
        c: &ColumnDef,
    ) -> Option<ReplacedColumn> {
        let types = held
            .filter(|t| loosens(t, &c.ty))
            .map(|t| (t.clone(), c.ty.clone()));
        let mut facts = replaced_facts(facts, c);
        if unique && !c.unique {
            facts.push((Fact::Unique, MARKED.to_string(), None));
        }
        (types.is_some() || !facts.is_empty()).then(|| ReplacedColumn {
            column: c.name.as_str().to_string(),
            types,
            sensitive: sensitive || c.field.sensitive,
            facts,
        })
    }
}

/// A rule of the table that the type declares with another description.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReplacedDescription {
    /// The rule's ID.
    pub id: Option<String>,
    /// The rule's place among the rules of the table, from 1.
    pub place: usize,
    /// The description in the table.
    pub held: Option<String>,
    /// The declared description.
    pub declared: Option<String>,
}

/// What the declaration of a type replaces in the table that a call converts to
/// it, for the message of the severity `info`, the kind `types`, and the code
/// `convert_replaced`:
///
/// ```text
/// `demo::Visits` changes 2 columns and 1 rule of the table. [convert_replaced]
///   `dbp`: the description "Diastolic" becomes "Diastolic pressure"
///   `sbp`: the type double [0, 300] becomes double
///   rule `BP` of the table is renamed `BP_2`, since `demo::Visits` has its own rule `BP`
/// ```
///
/// The type in the table is listed where the declared type admits a value that
/// it does not: a bound, a set of values, a pattern, or the absence of missing
/// cells. The type of a column that no declaration and no call stated, the
/// default of its kind, states none. A mark, such as `unique`, is listed where the type
/// declares the column without it.
#[derive(Debug, Clone, PartialEq)]
pub struct Replaced {
    /// The qualified name of the function of the call.
    pub function: &'static str,
    /// The qualified name of the type.
    pub type_name: String,
    /// The columns, in the order of the table.
    pub columns: Vec<ReplacedColumn>,
    /// The rules of the table that the type declares with another description,
    /// in the order of the table.
    pub descriptions: Vec<ReplacedDescription>,
    /// The rules of the table that take another ID: the ID in the table, and the
    /// ID in the result.
    pub renumbered: Vec<(String, String)>,
}

impl Replaced {
    /// Whether the declaration replaces nothing.
    pub fn is_empty(&self) -> bool {
        self.columns.is_empty() && self.descriptions.is_empty() && self.renumbered.is_empty()
    }

    /// The message, `None` where the declaration replaces nothing.
    pub fn record(&self, s: &dyn Syntax) -> Option<Diagnostic> {
        if self.is_empty() {
            return None;
        }
        let text = |t: &str| s.lit(&Lit::Str(t.to_string()));
        // A text of the table and the declared one, `None` for none.
        let becomes =
            |what: &str, held: Option<&str>, declared: Option<&str>| match (held, declared) {
                (Some(h), Some(d)) => format!("{what} {} becomes {}", text(h), text(d)),
                (Some(h), None) => format!("{what} {} is removed", text(h)),
                (None, d) => format!("{what} is {}", text(d.unwrap_or_default())),
            };
        let of = format!("`{}`", self.type_name);
        let mut lines: Vec<String> = Vec::new();
        for c in &self.columns {
            let mut parts: Vec<String> = Vec::new();
            if let Some((held, declared)) = &c.types {
                let text = |t| column_notation(t, c.sensitive, s);
                let (held, declared) = (text(held), text(declared));
                parts.push(format!("the type {held} becomes {declared}"));
            }
            for (fact, held, declared) in &c.facts {
                if fact.is_mark() {
                    parts.push(format!(
                        "{} is removed, since {of} declares the column without it",
                        fact.noun()
                    ));
                    continue;
                }
                parts.push(becomes(fact.noun(), Some(held), declared.as_deref()));
            }
            lines.push(format!("{}: {}", s.name(&c.column), parts.join("; ")));
        }
        for d in &self.descriptions {
            let rule = match &d.id {
                Some(id) => format!("rule {}", s.name(id)),
                None => format!("rule {}", d.place),
            };
            let what = Fact::Description.noun();
            let change = becomes(what, d.held.as_deref(), d.declared.as_deref());
            lines.push(format!("{rule}: {change}"));
        }
        for (id, to) in &self.renumbered {
            lines.push(format!(
                "rule {} of the table is renamed {}, since {of} has its own rule {}",
                s.name(id),
                s.name(to),
                s.name(id)
            ));
        }
        let columns = self.columns.len() as u64;
        let rules = (self.descriptions.len() + self.renumbered.len()) as u64;
        let mut what = Vec::new();
        if columns > 0 {
            what.push(pluralize(columns, "column", "columns"));
        }
        if rules > 0 {
            what.push(pluralize(rules, "rule", "rules"));
        }
        Some(Diagnostic::checked(Diagnostic {
            function: Some(self.function.to_string()),
            detail: Some(
                lines
                    .iter()
                    .map(|l| format!("  {l}"))
                    .collect::<Vec<_>>()
                    .join("\n"),
            ),
            ..Diagnostic::new(
                "convert_replaced",
                Kind::Types,
                Severity::Info,
                format!("{of} changes {} of the table.", what.join(" and ")),
            )
        }))
    }
}

/// Whether the rule `t` of a type is the rule `r` of a table: one ID, or none,
/// and one condition.
fn declares(t: &RuleDef, r: &RuleDef) -> bool {
    t.id == r.id && t.same_condition(r)
}

/// The conversion of a value of the table type `from`, whose columns are
/// `names` and whose metadata is `held`, to the table type `to` of the name
/// `type_name`. `ty` gives the effective type of the column at a position
/// ([`crate::access::column_type`]), `None` for a column whose type does not
/// read. The units of the table are those that the declaration admits
/// ([`super::part::units_refusal`]).
pub fn convert<'t>(
    from: &TableDef,
    held: &TableMetadata,
    names: &[&str],
    ty: &dyn Fn(usize) -> Option<Cow<'t, FieldType>>,
    to: &TableDef,
    type_name: &str,
) -> Converted {
    let in_from = NameIndex::new(from.columns.len());
    let in_to = NameIndex::new(to.columns.len());
    let find = |index: &NameIndex, def: &TableDef, i: usize| {
        // The declared columns lead the columns of a value of their type.
        match def.columns.get(i) {
            Some(c) if c.name.as_str() == names[i] => Some(i),
            _ => index
                .find(names[i], |j| def.columns[j].name.as_str())
                .first(),
        }
    };
    let mut parts = Vec::with_capacity(names.len());
    // The declaration of each column of the table, and the column of each
    // declaration.
    let mut declared: Vec<Option<usize>> = Vec::with_capacity(names.len());
    let mut column_of: Vec<Option<usize>> = vec![None; to.columns.len()];
    // Whether the type of each column changes, and whether its cells are
    // checked.
    let mut changes = vec![false; names.len()];
    let mut cells = vec![false; names.len()];
    // The columns of the table that hold no value twice and that `to` does not declare.
    let mut unique = Vec::new();
    let mut columns = Vec::new();
    for i in 0..names.len() {
        let was = find(&in_from, from, i).map(|j| &from.columns[j]);
        let was_unique = was.map_or(held.is_unique(i), |w| w.unique);
        let at = find(&in_to, to, i);
        declared.push(at);
        if let Some(j) = at {
            column_of[j] = Some(i);
        }
        let Some(c) = at.map(|j| &to.columns[j]) else {
            if was_unique {
                unique.push(i);
            }
            parts.push(match was {
                Some(c) => crate::metadata::Part::new(Some(c.ty.clone()), declared_facts(c)),
                None => crate::metadata::Part::At(i),
            });
            continue;
        };
        parts.push(crate::metadata::Part::new(None, ColumnFacts::default()));
        let own = ty(i);
        changes[i] = own.as_deref() != Some(&c.ty);
        cells[i] = (changes[i] && !own.as_deref().is_some_and(|t| follows(t, &c.ty)))
            || (c.unique && !was_unique);
        let was_facts = match was {
            Some(w) => Cow::Owned(declared_facts(w)),
            None => held.facts(i).map_or_else(Cow::default, Cow::Borrowed),
        };
        let sensitive = is_sensitive(was.map(|w| &w.field), held, i);
        let own = own.filter(|_| changes[i]);
        columns.extend(ReplacedColumn::of(
            own.as_deref(),
            &was_facts,
            (sensitive, was_unique),
            c,
        ));
    }
    // The position of a name that a rule reads, through an index of `names`.
    let in_names = NameIndex::new(names.len());
    let place = |n: &str| in_names.find(n, |j| names[j]).first();
    let changed = |r: &RuleDef| {
        rule_reads(r)
            .iter()
            .any(|n| place(n).is_some_and(|i| changes[i]))
    };

    // The rules of the table beside those that the type declares.
    let rules = held.rules_with_type(from);
    let mut descriptions = Vec::new();
    let mut kept = Vec::new();
    let mut lacked = Vec::new();
    let present: HashSet<&str> = if rules.is_empty() {
        HashSet::new()
    } else {
        names.iter().copied().collect()
    };
    for (k, r) in rules.iter().enumerate() {
        if let Some(t) = to.rules.iter().find(|t| declares(t, r)) {
            if r.description.is_some() && r.description != t.description {
                descriptions.push(ReplacedDescription {
                    id: r.id.as_ref().map(|n| n.as_str().to_string()),
                    place: k + 1,
                    held: r.description.clone(),
                    declared: t.description.clone(),
                });
            }
            continue;
        }
        let without: Vec<String> = rule_reads(r)
            .into_iter()
            .filter(|n| !present.contains(n.as_str()))
            .collect();
        if without.is_empty() {
            kept.push(r.clone());
        } else {
            lacked.push((k, without));
        }
    }
    let ids: Vec<Option<String>> = kept
        .iter()
        .map(|r| r.id.as_ref().map(|n| n.as_str().to_string()))
        .collect();
    let mut own = Vec::new();
    let renumbered = merge_rules(&to.rules, &mut own, kept)
        .into_iter()
        .zip(ids)
        .filter_map(|(m, id)| match m {
            Merged::Renumbered(n) => Some((id?, n.as_str().to_string())),
            _ => None,
        })
        .collect();

    let complete = to
        .columns
        .iter()
        .zip(&column_of)
        .all(|(c, i)| !c.required || i.is_some())
        && (to.open || declared.iter().all(Option::is_some));
    let meta =
        held.compose(parts)
            .with_rules(own)
            .keep_unique_of(&unique, Some, Distinct::RowsOnce);
    let part = complete.then(|| {
        // A rule of the type holds where the table holds a rule of its
        // condition over the same cells and types.
        let checked_of_type: Vec<usize> = (0..to.rules.len())
            .filter(|&k| {
                let t = &to.rules[k];
                changed(t) || !rules.iter().any(|r| t.same_condition(r))
            })
            .collect();
        let checked_own: Vec<usize> = (0..meta.rules().len())
            .filter(|&k| changed(&meta.rules()[k]))
            .collect();
        let mut read = cells.clone();
        // The names that the rules read and the table lacks: an optional column
        // stays declared in the part, so that a rule that reads it compiles.
        let mut lacked: HashSet<String> = HashSet::new();
        for r in checked_of_type
            .iter()
            .map(|&k| &to.rules[k])
            .chain(checked_own.iter().map(|&k| &meta.rules()[k]))
        {
            for n in rule_reads(r) {
                match place(&n) {
                    Some(i) => read[i] = true,
                    None => {
                        lacked.insert(n);
                    }
                }
            }
        }
        let columns: Vec<usize> = (0..names.len()).filter(|&i| read[i]).collect();
        let in_part = |j: usize| match column_of[j] {
            Some(i) => read[i],
            None => !lacked.is_empty() && lacked.contains(to.columns[j].name.as_str()),
        };
        Part {
            marked: Vec::new(),
            declared: (0..to.columns.len())
                .filter(|&j| in_part(j))
                .map(|j| to.columns[j].clone())
                .collect(),
            rules: checked_of_type
                .iter()
                .map(|&k| to.rules[k].clone())
                .collect(),
            meta: Some(
                meta.gather(&columns).with_rules(
                    checked_own
                        .iter()
                        .map(|&k| meta.rules()[k].clone())
                        .collect(),
                ),
            ),
            rows: None,
            places: checked_of_type
                .iter()
                .copied()
                .chain(checked_own.iter().map(|&k| to.rules.len() + k))
                .collect(),
            columns,
        }
    });
    Converted {
        meta,
        part,
        cells,
        dropped: RulesDropped::of(FUNCTION, &rules, lacked, Lacking::Table),
        replaced: Replaced {
            function: FUNCTION,
            type_name: type_name.to_string(),
            columns,
            descriptions,
            renumbered,
        },
    }
}

/// Whether the cells of a column of the type `held`, in their stored form, are
/// cells of the type `to` in its stored form: one kind, of texts or numbers,
/// and each value of `held` a value of `to`.
fn follows(held: &FieldType, to: &FieldType) -> bool {
    matches!(
        ColumnKind::of(to),
        Some(
            ColumnKind::Logical
                | ColumnKind::Integer
                | ColumnKind::Double
                | ColumnKind::Character
                | ColumnKind::Date
                | ColumnKind::CivilDatetime
        )
    ) && is_column_within(held, to)
}

/// The facts of `held` that the declaration `c` states otherwise or not at all.
fn replaced_facts(held: &ColumnFacts, c: &ColumnDef) -> Vec<(Fact, String, Option<String>)> {
    if held.is_empty() {
        return Vec::new();
    }
    let stated = declared_facts(c);
    Fact::ALL
        .into_iter()
        .filter_map(|f| {
            let (h, d) = (f.of(held)?, f.of(&stated));
            (d != Some(h)).then(|| (f, h.to_string(), d.map(str::to_string)))
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::metadata::Part as ColumnPart;
    use crate::problem::r::RSyntax;
    use serde_json::{Value, json};

    fn table(v: Value) -> TableDef {
        crate::ir::json::test_support::from_value(v, &crate::rules::NoLookup).expect("a table type")
    }

    fn raven() -> TableDef {
        table(json!({"name": "Raven", "version": 1, "columns": [], "open": true}))
    }

    fn ty(v: Value) -> FieldType {
        serde_json::from_value(v).expect("a type")
    }

    fn rule(v: Value) -> RuleDef {
        serde_json::from_value(v).expect("a rule")
    }

    /// The metadata of a raven of the columns `types`, each with a description
    /// where one is given, and of the rules `rules`.
    fn held(types: &[(FieldType, Option<&str>)], rules: Vec<RuleDef>) -> TableMetadata {
        let parts = types
            .iter()
            .map(|(t, d)| {
                let facts = ColumnFacts {
                    description: d.map(str::to_string),
                    ..Default::default()
                };
                ColumnPart::new(Some(t.clone()), facts)
            })
            .collect();
        TableMetadata::empty(0).compose(parts).with_rules(rules)
    }

    fn visits() -> TableDef {
        table(json!({
            "name": "Visits", "version": 1, "open": true,
            "columns": [
                {"name": "sbp", "type": {"kind": "double"}, "description": "Systolic pressure"},
                {"name": "dbp", "type": {"kind": "double", "min": 0.0}},
                {"name": "age", "type": {"kind": "integer"}, "required": false}
            ],
            "rules": [
                {"id": "BP", "invariant": {"<": [{"val": ["dbp"]}, {"val": ["sbp"]}]}},
                {"id": "AGE", "invariant": {">": [{"val": ["age"]}, 17]}}
            ]
        }))
    }

    /// The conversion of a raven of the columns `names` to `to`.
    fn of(names: &[&str], meta: &TableMetadata, to: &TableDef) -> Converted {
        let types: Vec<FieldType> = (0..names.len())
            .map(|i| {
                meta.stored_type(i)
                    .cloned()
                    .unwrap_or_else(|| ColumnKind::Double.default_type().unwrap())
            })
            .collect();
        convert(
            &raven(),
            meta,
            names,
            &|i| Some(Cow::Borrowed(&types[i])),
            to,
            "demo::Visits",
        )
    }

    #[test]
    fn a_type_decides_its_columns_and_the_table_keeps_the_rest() {
        let double = |min: f64, max: f64| ty(json!({"kind": "double", "min": min, "max": max}));
        let meta = held(
            &[
                (double(0.0, 300.0), Some("Systolic")),
                (double(10.0, 200.0), None),
                (double(0.0, 1.0), Some("A share")),
            ],
            vec![
                rule(json!({"id": "BP", "invariant": {"<": [{"val": ["dbp"]}, {"val": ["sbp"]}]}})),
                rule(
                    json!({"id": "AGE", "invariant": {"<": [{"val": ["share"]}, {"val": ["sbp"]}]}}),
                ),
                rule(json!({"invariant": {"<": [{"val": ["share"]}, 2]}})),
            ],
        );
        let c = of(&["sbp", "dbp", "share"], &meta, &visits());
        // The columns of the type store nothing; the other keeps its type and
        // its description.
        assert_eq!(c.meta.stored_type(0), None);
        assert_eq!(c.meta.stored_type(2), Some(&double(0.0, 1.0)));
        let description = |m: &TableMetadata, i| m.facts(i).and_then(|f| f.description.clone());
        assert_eq!(description(&c.meta, 0), None);
        assert_eq!(description(&c.meta, 2).as_deref(), Some("A share"));
        // The rule that the type declares is held once, and a rule of a taken
        // ID takes a number.
        let ids: Vec<Option<&str>> = c
            .meta
            .rules()
            .iter()
            .map(|r| r.id.as_ref().map(|n| n.as_str()))
            .collect();
        assert_eq!(ids, [Some("AGE_2"), None]);
        assert_eq!(c.replaced.renumbered, [("AGE".into(), "AGE_2".into())]);
        // The cells of neither column are read: each value of their types is one
        // of the declared types. The rules that read a column whose type
        // changes are, and the rule of the type that the table lacks.
        assert_eq!(c.cells, [false, false, false]);
        let p = c.part.expect("a complete table");
        assert_eq!(p.places, [0, 1, 2]);
        assert_eq!(p.columns, [0, 1, 2]);
        assert_eq!(
            p.declared
                .iter()
                .map(|c| c.name.as_str())
                .collect::<Vec<_>>(),
            ["sbp", "dbp", "age"]
        );
        let d = c.replaced.record(&RSyntax).unwrap();
        assert_eq!(
            d.headline,
            "`demo::Visits` changes 2 columns and 1 rule of the table."
        );
        assert_eq!(
            d.detail.as_deref(),
            Some(
                "  `sbp`: the type double [0, 300] becomes double; the description \"Systolic\" becomes \"Systolic pressure\"\n  `dbp`: the type double [10, 200] becomes double [0, Inf]\n  rule `AGE` of the table is renamed `AGE_2`, since `demo::Visits` has its own rule `AGE`"
            )
        );
        assert_eq!(d.kind.classes(d.severity), &["r8_types"]);
    }

    #[test]
    fn columns_that_no_call_typed_are_checked_and_give_no_message() {
        let meta = TableMetadata::empty(2);
        let c = of(&["sbp", "dbp"], &meta, &visits());
        assert!(c.replaced.is_empty() && c.replaced.record(&RSyntax).is_none());
        assert_eq!(c.cells, [true, true]);
        let p = c.part.expect("a complete table");
        assert_eq!(p.places, [0, 1]);
        // A table without a required column, or with a column that a closed
        // type does not admit, is checked whole.
        assert!(
            of(&["sbp"], &TableMetadata::empty(1), &visits())
                .part
                .is_none()
        );
        let mut closed = visits();
        closed.open = false;
        let three = TableMetadata::empty(3);
        assert!(of(&["sbp", "dbp", "z"], &three, &closed).part.is_none());
    }

    #[test]
    fn a_table_of_the_columns_of_the_type_checks_nothing() {
        let to = visits();
        let meta = held(
            &[
                (to.columns[0].ty.clone(), None),
                (to.columns[1].ty.clone(), None),
            ],
            vec![rule(
                json!({"id": "P", "invariant": {"<": [{"val": ["dbp"]}, {"val": ["sbp"]}]}}),
            )],
        );
        let mut to = to;
        to.rules.truncate(1);
        let p = of(&["sbp", "dbp"], &meta, &to).part.unwrap();
        assert!(p.is_empty(), "{p:?}");
        // A column of distinct values is read.
        to.columns[0].unique = true;
        let c = of(&["sbp", "dbp"], &meta, &to);
        assert_eq!(c.part.unwrap().columns, [0]);
        assert_eq!(c.cells, [true, false]);
    }

    #[test]
    fn a_rule_of_a_column_that_the_table_lacks_is_left() {
        let from = visits();
        let mut to = visits();
        to.rules.clear();
        let types: Vec<FieldType> = from.columns.iter().map(|c| c.ty.clone()).collect();
        let c = convert(
            &from,
            &TableMetadata::empty(2),
            &["sbp", "dbp"],
            &|i| Some(Cow::Borrowed(&types[i])),
            &to,
            "demo::Visits",
        );
        assert_eq!(c.meta.rules().len(), 1);
        assert_eq!(c.dropped.rules.len(), 1);
        assert_eq!(c.dropped.rules[0].columns, ["age"]);
        assert!(c.part.unwrap().is_empty());
        // Where the type declares the rule, it holds it.
        let c = convert(
            &from,
            &TableMetadata::empty(2),
            &["sbp", "dbp"],
            &|i| Some(Cow::Borrowed(&types[i])),
            &visits(),
            "demo::Visits",
        );
        assert!(c.dropped.is_empty() && c.meta.rules().is_empty());
    }

    #[test]
    fn a_type_loosens_another_where_it_admits_a_value_that_the_other_does_not() {
        let option = |t: Value| json!({"kind": "option", "inner": t});
        let integer = json!({"kind": "integer"});
        let percent = json!({"kind": "integer", "min": 0, "max": 100});
        let any = json!({"kind": "double"});
        let text = json!({"kind": "character"});
        let cases = [
            (integer.clone(), option(integer.clone()), true),
            (option(integer.clone()), integer.clone(), false),
            (option(any.clone()), json!({"kind": "double"}), false),
            (
                json!({"kind": "double", "exclusive_max": "Infinity"}),
                any.clone(),
                true,
            ),
            (option(any.clone()), percent.clone(), false),
            (percent.clone(), any.clone(), true),
            (
                percent.clone(),
                json!({"kind": "double", "min": 0.0, "max": 100.0}),
                false,
            ),
            (integer.clone(), any, false),
            (
                json!({"kind": "double", "min": 0.0, "max": 100.0}),
                percent,
                false,
            ),
            (json!({"kind": "double", "min": 0.0}), integer, true),
            (
                json!({"kind": "character", "values": ["a", "b"]}),
                json!({"kind": "character", "values": ["a"]}),
                false,
            ),
            (
                json!({"kind": "character", "pattern": "^a"}),
                text.clone(),
                true,
            ),
            (text, json!({"kind": "character", "pattern": "^a"}), false),
        ];
        for (held, to, want) in cases {
            assert_eq!(
                loosens(&ty(held.clone()), &ty(to.clone())),
                want,
                "{held} to {to}"
            );
        }
    }
}
