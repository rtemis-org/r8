//! The table that keeps some rows and some columns of a table, as `x[i, j]`,
//! `r8select()`, `r8drop()`, `r8filter()`, a sort, the semi and the anti
//! join, and a read of some columns of a file make it: its columns, its type
//! or a raven, its metadata, whether its rows are checked against the unique
//! columns, and the messages of the rules that it leaves and of its change of
//! type ([`Extracted`], [`extract()`]). A host gathers the rows ([`Rows`]) and
//! makes the value from it.
//!
//! spec: R8/raven#operations

use std::borrow::Cow;

use crate::diagnostic::rules_dropped::RulesDropped;
use crate::diagnostic::types::TypeChanged;
use crate::ir::dispatch::RAVEN;
use crate::ir::{TableDef, TypeDef};
use crate::metadata::{TableMetadata, select};
use crate::name::QualifiedName;
use crate::name_index::{NameIndex, find_at};
use crate::rules::TypeLookup;

/// The kind of call that makes an extract, by the function that its messages
/// name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExtractCall {
    /// An index of a table, `x[i, j]` and `x[j]`.
    Index,
    /// `r8select()`.
    Select,
    /// `r8drop()`.
    Drop,
    /// `r8filter()`.
    Filter,
    /// `r8sort()`.
    Sort,
    /// A semi and an anti join, `r8join()`.
    Join,
    /// A read of a file of R8, `r8read()`.
    Read,
}

/// The rows of `x` that an extract keeps, each by its position from 0.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Rows<'a> {
    /// Every row, in order: the host keeps the vectors of `x`.
    Every,
    /// The rows at these positions, which may repeat a row, as an index of
    /// rows `x[i, ]` asks for them.
    At(&'a [u32]),
    /// The rows at these positions, each at most once: a rule's rows, a
    /// sort's order, and the rows of a semi and an anti join.
    Once(&'a [u32]),
}

impl ExtractCall {
    /// The qualified name of the call's function: `base::[` for an index, R's
    /// name of its operator, and `R8::select`, `R8::drop`, `R8::filter`,
    /// `R8::sort`, `R8::join`, and `R8::read`.
    pub fn function(self) -> &'static str {
        match self {
            ExtractCall::Index => "base::[",
            ExtractCall::Select => "R8::select",
            ExtractCall::Drop => "R8::drop",
            ExtractCall::Filter => "R8::filter",
            ExtractCall::Sort => "R8::sort",
            ExtractCall::Join => "R8::join",
            ExtractCall::Read => "R8::read",
        }
    }
}

/// The lookup of an extract or a join holds no declaration of `R8::Raven`,
/// the type of an extract that lacks a required column of its table's type
/// and of a join whose result is no value of the type of `x`
/// ([`super::join::JoinedTable::keeps_type`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RavenUnregistered;

impl std::fmt::Display for RavenUnregistered {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "`{RAVEN}` is not registered")
    }
}

impl std::error::Error for RavenUnregistered {}

/// The columns of an extract of a table `x`, with the type, the metadata, and
/// the messages of its result.
#[derive(Debug, Clone, PartialEq)]
pub struct Extracted<'m> {
    /// The result's columns, each by its position in `x` from 0, in the order
    /// of the result: the columns that the type of the result declares, in
    /// declared order, and then the others, in the order asked.
    pub columns: Vec<usize>,
    /// Whether the result holds every column of `x`, each in its place, so
    /// that a host gives it the identity of `x` where `x` is of the
    /// declaration that the host registers for its type.
    pub keeps_columns: bool,
    /// Whether the result keeps the type of `x`; otherwise it is a raven,
    /// since it lacks a required column of the type.
    pub keeps_type: bool,
    /// The result's metadata, in the order of `columns`: that of `x` where
    /// the result keeps its columns.
    pub meta: Cow<'m, TableMetadata>,
    /// The rules that the result leaves, for the message `rules_dropped`.
    pub rules_dropped: Option<RulesDropped>,
    /// The result's change of type, for the message `type_changed`.
    pub type_changed: Option<TypeChanged>,
    /// Whether the host checks the result's unique columns for a repeated
    /// value: the rows repeat a row ([`Rows::At`]), and the result keeps a
    /// column that `def` declares unique.
    pub checks_unique: bool,
}

/// The extract of the columns `columns`, each by its position from 0, and of
/// the rows `rows` of a value `x` of the table type `ty`, declared `def`,
/// whose columns are named `names` and whose metadata is `meta`, made by the
/// call `call`. A result that lacks a required column of `def` is a raven, of
/// the declaration of `R8::Raven` that `lookup` holds ([`select`]).
///
/// A result that holds every column of `x` in its place keeps the type and
/// the metadata of `x`, leaves no rule, and reads neither `ty` nor `lookup`.
/// Another result leaves each rule that reads a column that it lacks: of the
/// result where `x` holds the column, and of the table where `x`, of a type
/// with an optional column, lacks it. Each test of a column reads a flag of
/// the column, found at its declared position by one comparison of its name,
/// or else by one lookup of its name ([`NameIndex`]), so that an extract of
/// `k` of the `n` columns of a type takes time in `n + k`. A repeated row is
/// found by one flag a row, where the rows may repeat one and the result keeps
/// a unique column ([`Extracted::checks_unique`]).
///
/// Refuses a result that lacks a required column of `def` where `lookup`
/// holds no table type `R8::Raven` ([`RavenUnregistered`]).
#[allow(clippy::too_many_arguments)]
pub fn extract<'m, S: AsRef<str>>(
    def: &TableDef,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    names: &[S],
    meta: &'m TableMetadata,
    columns: &[usize],
    rows: Rows<'_>,
    call: ExtractCall,
) -> Result<Extracted<'m>, RavenUnregistered> {
    if columns.len() == names.len() && columns.iter().enumerate().all(|(i, &k)| i == k) {
        return Ok(Extracted {
            columns: columns.to_vec(),
            keeps_columns: true,
            keeps_type: true,
            meta: Cow::Borrowed(meta),
            rules_dropped: None,
            type_changed: None,
            checks_unique: checks_unique(def, names, |_| true, rows),
        });
    }
    let raven = QualifiedName::parse(RAVEN).expect("a qualified name");
    let raven = match lookup.find(&raven) {
        Some(TypeDef::Table(t)) => Some(t),
        _ => None,
    };
    let names: Vec<&str> = names.iter().map(AsRef::as_ref).collect();
    let s = select(def, raven.unwrap_or(def), &names, meta, columns);
    if !s.keeps_type && raven.is_none() {
        return Err(RavenUnregistered);
    }
    let at = NameIndex::new(names.len());
    let mut kept = vec![false; names.len()];
    for &k in columns {
        kept[k] = true;
    }
    let position = |c: &str| at.find(c, |i| names[i]).first();
    let rules_dropped = (!s.dropped.is_empty()).then(|| {
        RulesDropped::of_selection(call.function(), &s.rules, s.dropped, &|c| {
            position(c).is_some()
        })
    });
    let type_changed = if s.keeps_type {
        None
    } else {
        // A declared column of `x` is at its declared position.
        TypeChanged::of_selection(call.function(), def, &ty.to_string(), &|j| {
            let c = def.columns[j].name.as_str();
            find_at(&at, j, c, |i| names[i]).is_some_and(|p| kept[p])
        })
    };
    Ok(Extracted {
        columns: s.order.iter().map(|&k| columns[k]).collect(),
        keeps_columns: false,
        keeps_type: s.keeps_type,
        meta: Cow::Owned(s.meta),
        rules_dropped,
        type_changed,
        checks_unique: checks_unique(def, &names, |p| kept[p], rows),
    })
}

/// Whether the rows `rows` repeat a row and the columns of `x`, named
/// `names`, that `kept` admits by position hold a column that `def` declares
/// unique ([`Extracted::checks_unique`]). Only rows that may repeat one are
/// read, and only where such a column is kept.
fn checks_unique<S: AsRef<str>>(
    def: &TableDef,
    names: &[S],
    kept: impl Fn(usize) -> bool,
    rows: Rows<'_>,
) -> bool {
    let Rows::At(at) = rows else {
        return false;
    };
    let index = NameIndex::new(names.len());
    let unique = def.columns.iter().enumerate().any(|(j, c)| {
        c.unique && find_at(&index, j, c.name.as_str(), |i| names[i].as_ref()).is_some_and(&kept)
    });
    if !unique {
        return false;
    }
    // One flag a row, up to the last row asked for.
    let mut seen = vec![false; at.iter().max().map_or(0, |&r| r as usize + 1)];
    at.iter()
        .any(|&r| std::mem::replace(&mut seen[r as usize], true))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::rules_dropped::{DroppedRule, Lacking};
    use crate::ir::{
        ColumnDef, DoubleType, FieldDef, FieldPath, FieldType, Logic, Operator, RuleDef,
    };
    use crate::name::Name;

    /// A lookup of the types it holds.
    struct Types(Vec<(QualifiedName, TypeDef)>);

    impl TypeLookup for Types {
        fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
            self.0.iter().find(|(q, _)| q == name).map(|(_, t)| t)
        }
    }

    fn table(name: &str, columns: Vec<ColumnDef>, open: bool, rules: Vec<RuleDef>) -> TableDef {
        TableDef {
            name: Name::new(name).expect("a name"),
            description: String::new(),
            version: 1,
            columns,
            open,
            rules,
            extensions: Default::default(),
        }
    }

    /// A column of doubles, required where `required`.
    fn column(name: &str, required: bool) -> ColumnDef {
        ColumnDef {
            field: FieldDef {
                name: Name::new(name).expect("a name"),
                ty: FieldType::Double(DoubleType::default()),
                default: None,
                description: "".into(),
                sensitive: false,
                unit: None,
                resolve: None,
                inherited_from: None,
                extensions: None,
            },
            unique: false,
            required,
        }
    }

    /// The column `c` in a rule.
    fn column_of(c: &str) -> Logic {
        Logic::Path(FieldPath::new(&[c]).expect("a path"))
    }

    /// The rule `id`: the column `a` less than `b`.
    fn less(id: &str, a: &str, b: Logic) -> RuleDef {
        RuleDef {
            id: Some(Name::new(id).expect("a name")),
            invariant: Logic::Call {
                op: Operator::Lt,
                args: [column_of(a), b].into(),
            },
            when: None,
            description: None,
            inherited_from: None,
        }
    }

    /// `pkg::Visits`, open: the required `sbp` and `dbp`, the optional `age`,
    /// and the rules `BP` (`dbp < sbp`) and `AGE` (`age < 120`).
    fn visits() -> (QualifiedName, TableDef) {
        let def = table(
            "Visits",
            vec![
                column("sbp", true),
                column("dbp", true),
                column("age", false),
            ],
            true,
            vec![
                less("BP", "dbp", column_of("sbp")),
                less("AGE", "age", Logic::Integer(120)),
            ],
        );
        (QualifiedName::parse("pkg::Visits").expect("a name"), def)
    }

    /// A lookup of `R8::Raven`, the open table of no declared column.
    fn ravens() -> Types {
        let raven = table("Raven", Vec::new(), true, Vec::new());
        Types(vec![(
            QualifiedName::parse(RAVEN).expect("a name"),
            TypeDef::Table(raven),
        )])
    }

    /// The columns of a value of `pkg::Visits` without `age`.
    const NAMES: [&str; 3] = ["sbp", "dbp", "note"];

    #[test]
    fn every_column_in_its_place_keeps_the_value_of_x() {
        let (q, def) = visits();
        let meta = TableMetadata::empty(3);
        let calls = [
            ExtractCall::Index,
            ExtractCall::Filter,
            ExtractCall::Sort,
            ExtractCall::Join,
        ];
        for call in calls {
            let e = extract(
                &def,
                &q,
                &ravens(),
                &NAMES,
                &meta,
                &[0, 1, 2],
                Rows::Every,
                call,
            )
            .unwrap();
            assert!(e.keeps_columns && e.keeps_type);
            assert_eq!(e.columns, [0, 1, 2]);
            assert!(matches!(e.meta, Cow::Borrowed(m) if std::ptr::eq(m, &meta)));
            assert_eq!((e.rules_dropped, e.type_changed), (None, None));
        }
        // The lookup is not read: a lookup without the raven gives the same.
        let none = Types(Vec::new());
        let e = extract(
            &def,
            &q,
            &none,
            &NAMES,
            &meta,
            &[0, 1, 2],
            Rows::Every,
            ExtractCall::Index,
        );
        assert!(e.is_ok_and(|e| e.keeps_columns));
    }

    #[test]
    fn another_order_keeps_the_type_in_the_declared_order() {
        let (q, def) = visits();
        let meta = TableMetadata::empty(3);
        let e = extract(
            &def,
            &q,
            &ravens(),
            &NAMES,
            &meta,
            &[2, 1, 0],
            Rows::Every,
            ExtractCall::Select,
        );
        let e = e.unwrap();
        assert!(!e.keeps_columns && e.keeps_type);
        // The declared columns in declared order, then the others.
        assert_eq!(e.columns, [0, 1, 2]);
        assert_eq!((e.rules_dropped, e.type_changed), (None, None));
    }

    #[test]
    fn a_value_keeps_its_type_and_leaves_its_own_rule_over_a_column_left() {
        let (q, def) = visits();
        let own = vec![less("NOTE", "note", column_of("sbp"))];
        let meta = TableMetadata::empty(3).with_rules(own);
        let e = extract(
            &def,
            &q,
            &ravens(),
            &NAMES,
            &meta,
            &[0, 1],
            Rows::Every,
            ExtractCall::Select,
        );
        let e = e.unwrap();
        assert!(e.keeps_type);
        assert_eq!(e.columns, [0, 1]);
        assert!(e.meta.rules().is_empty());
        let dropped = e.rules_dropped.expect("a rule left");
        assert_eq!(dropped.function, "R8::select");
        let note = DroppedRule {
            id: Some("NOTE".to_string()),
            position: 0,
            columns: vec!["note".to_string()],
            lacking: Lacking::Result,
        };
        assert_eq!(dropped.rules, [note]);
        assert_eq!(e.type_changed, None);
    }

    #[test]
    fn a_required_column_left_makes_a_raven_that_leaves_the_rules_it_cannot_read() {
        let (q, def) = visits();
        let meta = TableMetadata::empty(3);
        let e = extract(
            &def,
            &q,
            &ravens(),
            &NAMES,
            &meta,
            &[2, 0],
            Rows::Every,
            ExtractCall::Index,
        );
        let e = e.unwrap();
        assert!(!e.keeps_columns && !e.keeps_type);
        // A raven declares no column: the columns in the order asked.
        assert_eq!(e.columns, [2, 0]);
        let changed = e.type_changed.expect("a change of type");
        assert_eq!(changed.function, "base::[");
        assert_eq!(changed.type_name, "pkg::Visits");
        assert_eq!(changed.lacking, ["dbp"]);
        // `BP` reads `dbp`, which the call left; `AGE` reads `age`, which the
        // table lacks.
        let dropped = e.rules_dropped.expect("rules left");
        let lacking: Vec<(Option<&str>, Lacking)> = dropped
            .rules
            .iter()
            .map(|r| (r.id.as_deref(), r.lacking))
            .collect();
        let expected = [(Some("BP"), Lacking::Result), (Some("AGE"), Lacking::Table)];
        assert_eq!(lacking, expected);
    }

    #[test]
    fn no_columns_make_a_raven_that_lacks_each_required_column() {
        let (q, def) = visits();
        let meta = TableMetadata::empty(3);
        let e = extract(
            &def,
            &q,
            &ravens(),
            &NAMES,
            &meta,
            &[],
            Rows::Every,
            ExtractCall::Drop,
        )
        .unwrap();
        assert!(!e.keeps_type && e.columns.is_empty());
        let changed = e.type_changed.expect("a change of type");
        assert_eq!(changed.function, "R8::drop");
        assert_eq!(changed.lacking, ["sbp", "dbp"]);
    }

    #[test]
    fn a_raven_without_its_declaration_is_refused() {
        let (q, def) = visits();
        let meta = TableMetadata::empty(3);
        let none = Types(Vec::new());
        let e = extract(
            &def,
            &q,
            &none,
            &NAMES,
            &meta,
            &[0],
            Rows::Every,
            ExtractCall::Select,
        );
        assert_eq!(e, Err(RavenUnregistered));
        assert_eq!(
            RavenUnregistered.to_string(),
            "`R8::Raven` is not registered"
        );
        // A result that keeps the type reads no raven.
        let e = extract(
            &def,
            &q,
            &none,
            &NAMES,
            &meta,
            &[1, 0],
            Rows::Every,
            ExtractCall::Select,
        );
        assert!(e.is_ok_and(|e| e.keeps_type));
    }

    #[test]
    fn a_declared_column_away_from_its_place_is_found_by_its_name() {
        // `dbp` and `sbp` in each other's places.
        let (q, def) = visits();
        let names = ["dbp", "sbp", "note"];
        let meta = TableMetadata::empty(3);
        let e = extract(
            &def,
            &q,
            &ravens(),
            &names,
            &meta,
            &[1, 2],
            Rows::Every,
            ExtractCall::Select,
        );
        let e = e.unwrap();
        assert!(!e.keeps_type);
        assert_eq!(e.columns, [1, 2]);
        assert_eq!(e.type_changed.expect("a change of type").lacking, ["dbp"]);
        // The raven stores the declared type of `sbp`, and none for `note`.
        let double = FieldType::Double(DoubleType::default());
        assert_eq!(e.meta.stored_type(0), Some(&double));
        assert_eq!(e.meta.stored_type(1), None);
    }

    #[test]
    fn a_wide_type_lacks_the_required_columns_left() {
        // 10,000 required columns, every other one kept, in reverse order.
        let names: Vec<String> = (0..10_000).map(|i| format!("c{i}")).collect();
        let columns = names.iter().map(|n| column(n, true)).collect();
        let def = table("Wide", columns, false, Vec::new());
        let q = QualifiedName::parse("pkg::Wide").expect("a name");
        let meta = TableMetadata::empty(names.len());
        let at: Vec<usize> = (0..names.len()).rev().step_by(2).collect();
        let e = extract(
            &def,
            &q,
            &ravens(),
            &names,
            &meta,
            &at,
            Rows::Every,
            ExtractCall::Index,
        )
        .unwrap();
        assert_eq!(e.columns, at);
        let lacking = e.type_changed.expect("a change of type").lacking;
        assert_eq!(lacking.len(), 5_000);
        assert_eq!(lacking[0], "c0");
    }

    /// `pkg::Patients`: the required `id`, unique, and `sbp`, and the optional
    /// `code`, unique.
    fn patients() -> (QualifiedName, TableDef) {
        let unique = |name: &str, required: bool| ColumnDef {
            unique: true,
            ..column(name, required)
        };
        let columns = vec![
            unique("id", true),
            column("sbp", true),
            unique("code", false),
        ];
        let def = table("Patients", columns, true, Vec::new());
        (QualifiedName::parse("pkg::Patients").expect("a name"), def)
    }

    #[test]
    fn a_repeated_row_is_checked_where_a_unique_column_is_kept() {
        let (q, def) = patients();
        // A value without the optional `code`.
        let names = ["id", "sbp"];
        let meta = TableMetadata::empty(2);
        let checks = |columns: &[usize], rows: Rows<'_>| {
            let e = extract(
                &def,
                &q,
                &ravens(),
                &names,
                &meta,
                columns,
                rows,
                ExtractCall::Index,
            );
            e.unwrap().checks_unique
        };
        // Every column in its place, and `id` alone, which makes a raven.
        assert!(checks(&[0, 1], Rows::At(&[1, 0, 1])));
        assert!(checks(&[0], Rows::At(&[0, 0])));
        // Without `id`, the unique column that the value holds.
        assert!(!checks(&[1], Rows::At(&[0, 0])));
        // Rows without a repeat, a rule's rows, and every row.
        assert!(!checks(&[0, 1], Rows::At(&[1, 0])));
        assert!(!checks(&[0, 1], Rows::Once(&[0, 1])));
        assert!(!checks(&[0, 1], Rows::Every));
        // No row: nothing repeats.
        assert!(!checks(&[0, 1], Rows::At(&[])));
    }

    #[test]
    fn each_call_names_its_function() {
        let calls = [
            (ExtractCall::Index, "base::["),
            (ExtractCall::Select, "R8::select"),
            (ExtractCall::Drop, "R8::drop"),
            (ExtractCall::Filter, "R8::filter"),
            (ExtractCall::Sort, "R8::sort"),
            (ExtractCall::Join, "R8::join"),
            (ExtractCall::Read, "R8::read"),
        ];
        for (call, function) in calls {
            assert_eq!(call.function(), function);
        }
    }
}
