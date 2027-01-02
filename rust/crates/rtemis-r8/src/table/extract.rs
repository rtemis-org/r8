//! The table that keeps some rows and some columns of a table, as `x[i, j]`,
//! `r8select()`, `r8drop()`, `r8filter()`, a sort, the semi and the anti
//! join, and a read of some columns of a file make it: its columns, its type
//! or a raven, its metadata, the unique columns that are checked for a
//! repeated value, and the messages of the rules that it leaves and of its change of
//! type ([`Extracted`], [`extract()`]). A host gathers the rows ([`Rows`]) and
//! makes the value from it. The columns that a drop keeps
//! ([`kept_columns()`]) and the description of a result without its cells,
//! for a dry run ([`dry_run()`]), are the core's too.

use std::borrow::Cow;

use crate::access::{Access, Read, column_type};
use crate::diagnostic::rules_dropped::RulesDropped;
use crate::diagnostic::types::{TypeChanged, TypeLoss};
use crate::ir::dispatch::RAVEN;
use crate::ir::notation::notation;
use crate::ir::{FieldType, TableDef, TypeDef};
use crate::memory::try_zeros;
use crate::metadata::{Distinct, TableMetadata, select, select_as_raven};
use crate::name::QualifiedName;
use crate::name_index::{HostNames, NameIndex, find_at};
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
    /// The first row of each combination of cells.
    Deduplicate,
    /// `r8omit_missing()`.
    OmitMissing,
    /// A semi and an anti join, `r8join()`.
    Join,
    /// A read of a file of R8, `r8read()`.
    Read,
    /// A read of a table file by its descriptor, `r8read_table()`.
    ReadTable,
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
    /// sort's order, the distinct rows, and the rows of a semi and an anti join.
    Once(&'a [u32]),
}

impl ExtractCall {
    /// The qualified name of the call's function: `base::[` for an index, R's
    /// name of its operator, and `R8::select`, `R8::drop`, `R8::filter`,
    /// `R8::sort`, `R8::deduplicate`, `R8::omit_missing`, `R8::join`,
    /// `R8::read`, and `R8::read_table`.
    pub fn function(self) -> &'static str {
        match self {
            ExtractCall::Index => "base::[",
            ExtractCall::Select => "R8::select",
            ExtractCall::Drop => "R8::drop",
            ExtractCall::Filter => "R8::filter",
            ExtractCall::Sort => "R8::sort",
            ExtractCall::Deduplicate => "R8::deduplicate",
            ExtractCall::OmitMissing => super::omit_missing::OMIT,
            ExtractCall::Join => "R8::join",
            ExtractCall::Read => "R8::read",
            ExtractCall::ReadTable => "R8::read_table",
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
    /// The unique columns of the result ([`unique_columns()`]) that the host
    /// checks for a repeated value, each by its position in `x`: every one where
    /// the rows repeat a row ([`Rows::At`]), and none otherwise.
    pub unique: Vec<usize>,
}

/// The extract of the columns `columns`, each by its position from 0, and of
/// the rows `rows` of a value `x` of the table type `ty`, declared `def`,
/// whose metadata is `meta`, made by the call `call`. A result that lacks a
/// required column of `def` is a raven, of the declaration of `R8::Raven`
/// that `lookup` holds ([`select`]).
///
/// The host reads the names of the columns of `x`, of the width of `meta`, as
/// [`super::rename::rename()`] takes them: `position` gives the position of a
/// column by its name, and `name_at` the name of a column at a position. Up
/// to `name_index::LOOKUPS` lookups are answered by `position`, and past them
/// the names are read once into an index ([`NameIndex`]), so that an extract
/// that tests no declared column, no fact, and no rule reads no name.
///
/// A result that holds every column of `x` in its place keeps the type and
/// the metadata of `x`, leaves no rule, and reads neither `ty` nor `lookup`.
/// Another result leaves each rule that reads a column that it lacks: of the
/// result where `x` holds the column, and of the table where `x`, of a type
/// with an optional column, lacks it. Each test of a column reads a flag of
/// the column, found at its declared position by one comparison of its name,
/// or else by one lookup of its name, so that an extract of `k` of the `n`
/// columns of a type takes time in `n + k`. A repeated row is found by one
/// flag a row, where the rows may repeat one and the result keeps a unique
/// column ([`Extracted::unique`]).
///
/// Refuses a result that lacks a required column of `def` where `lookup`
/// holds no table type `R8::Raven` ([`RavenUnregistered`]).
#[allow(clippy::too_many_arguments)]
pub fn extract<'m, 'n>(
    def: &TableDef,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    meta: &'m TableMetadata,
    position: &dyn Fn(&str) -> Option<usize>,
    name_at: &dyn Fn(usize) -> Cow<'n, str>,
    columns: &[usize],
    rows: Rows<'_>,
    call: ExtractCall,
) -> Result<Extracted<'m>, RavenUnregistered> {
    let width = meta.len();
    let names = HostNames::new(width, position, name_at);
    if columns.len() == width && columns.iter().enumerate().all(|(i, &k)| i == k) {
        return Ok(Extracted {
            columns: columns.to_vec(),
            keeps_columns: true,
            keeps_type: true,
            meta: Cow::Borrowed(meta),
            rules_dropped: None,
            type_changed: None,
            unique: repeated(def, meta, &names, |_| true, rows),
        });
    }
    let raven = QualifiedName::parse(RAVEN).expect("a qualified name");
    let raven = match lookup.find(&raven) {
        Some(TypeDef::Table(t)) => Some(&**t),
        _ => None,
    };
    let s = select(def, raven.unwrap_or(def), &|i| names.name(i), meta, columns);
    if !s.keeps_type && raven.is_none() {
        return Err(RavenUnregistered);
    }
    let mut kept = vec![false; width];
    for &k in columns {
        kept[k] = true;
    }
    let rules_dropped = (!s.dropped.is_empty()).then(|| {
        RulesDropped::of_selection(call.function(), &s.rules, s.dropped, &|c| {
            names.find(c).is_some()
        })
    });
    let type_changed = if s.keeps_type {
        None
    } else {
        // A declared column of `x` is at its declared position.
        TypeChanged::of_selection(call.function(), def, &ty.to_string(), &|j| {
            let c = def.columns[j].name.as_str();
            names.find_at(j, c).is_some_and(|p| kept[p])
        })
    };
    let why = match rows {
        Rows::Every | Rows::Once(_) => Distinct::RowsOnce,
        Rows::At(_) => Distinct::Checked,
    };
    let from: Vec<usize> = s.order.iter().map(|&k| columns[k]).collect();
    // A raven marks the columns that the type of `x` declares unique, too.
    let made = match s.keeps_type {
        true => s.meta.keep_unique(meta, |k| Some(from[k]), why),
        false => {
            let unique = unique_columns(def, meta, |j, name| names.find_at(j, name));
            s.meta.keep_unique_of(&unique, |k| Some(from[k]), why)
        }
    };
    Ok(Extracted {
        keeps_columns: false,
        keeps_type: s.keeps_type,
        meta: Cow::Owned(made),
        columns: from,
        rules_dropped,
        type_changed,
        unique: repeated(def, meta, &names, |p| kept[p], rows),
    })
}

/// The raven of every column of a value `x` of the table type `ty`, declared `def`, that the
/// call of `function` makes where its result gives the columns `takes_missing` a type that
/// admits missing values, which `def` does not allow. The other arguments are those of
/// [`extract()`].
#[allow(clippy::too_many_arguments)]
pub fn as_raven<'n>(
    def: &TableDef,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    meta: &TableMetadata,
    position: &dyn Fn(&str) -> Option<usize>,
    name_at: &dyn Fn(usize) -> Cow<'n, str>,
    function: &str,
    takes_missing: Vec<String>,
) -> Result<Extracted<'static>, RavenUnregistered> {
    let raven = QualifiedName::parse(RAVEN).expect("a qualified name");
    let Some(TypeDef::Table(raven)) = lookup.find(&raven) else {
        return Err(RavenUnregistered);
    };
    let names = HostNames::new(meta.len(), position, name_at);
    let s = select_as_raven(def, raven, &|i| names.name(i), meta);
    let unique = unique_columns(def, meta, |j, name| names.find_at(j, name));
    let columns = s.order;
    Ok(Extracted {
        keeps_columns: false,
        keeps_type: false,
        meta: Cow::Owned((s.meta).keep_unique_of(
            &unique,
            |k| Some(columns[k]),
            Distinct::RowsOnce,
        )),
        columns,
        rules_dropped: None,
        type_changed: Some(TypeChanged {
            function: function.to_string(),
            type_name: ty.to_string(),
            why: TypeLoss::TakesMissing(takes_missing),
        }),
        unique: Vec::new(),
    })
}

/// The unique columns of `x`, a value of the table `def` with the metadata
/// `meta`, that `kept` admits by position, where the rows `rows` repeat a row, and
/// none otherwise ([`Extracted::unique`]). Only rows that may repeat one are
/// read, and only where such a column is kept.
fn repeated(
    def: &TableDef,
    meta: &TableMetadata,
    names: &HostNames<'_, '_>,
    kept: impl Fn(usize) -> bool,
    rows: Rows<'_>,
) -> Vec<usize> {
    let Rows::At(at) = rows else {
        return Vec::new();
    };
    let mut unique = unique_columns(def, meta, |j, name| names.find_at(j, name));
    unique.retain(|&i| kept(i));
    if unique.is_empty() {
        return unique;
    }
    // One flag a row, up to the last row asked for. Without the memory for them,
    // the check of the cells decides, as where a row repeats.
    let count = at.iter().max().map_or(0, |&r| r as usize + 1);
    let Ok(mut seen) = try_zeros::<bool>(count, "the rows taken") else {
        return unique;
    };
    let repeats = at
        .iter()
        .any(|&r| std::mem::replace(&mut seen[r as usize], true));
    if !repeats {
        unique.clear();
    }
    unique
}

/// The positions, in order, of the unique columns of a value of the table `def`
/// whose metadata is `meta`: those that `def` declares `unique`, and those that
/// the value marks so ([`TableMetadata::is_unique`]). `position` gives the
/// position of the column of a name that `def` declares at a place.
pub fn unique_columns(
    def: &TableDef,
    meta: &TableMetadata,
    position: impl Fn(usize, &str) -> Option<usize>,
) -> Vec<usize> {
    let declared = def.columns.iter().enumerate().filter(|(_, c)| c.unique);
    let mut unique: Vec<usize> = declared
        .filter_map(|(j, c)| position(j, c.name.as_str()))
        .collect();
    if meta.has_unique() {
        unique.extend((0..meta.len()).filter(|&i| meta.is_unique(i)));
    }
    unique.sort_unstable();
    unique.dedup();
    unique
}

/// The columns of a table of `n` columns that a drop of the columns `dropped`
/// keeps, each by its position from 0, in the order of the table: the
/// columns that `r8drop()` passes to [`extract()`]. Each position of
/// `dropped` is below `n`, and a position given twice drops its column once.
pub fn kept_columns(dropped: &[usize], n: usize) -> Vec<usize> {
    let mut left = vec![false; n];
    for &k in dropped {
        left[k] = true;
    }
    (0..n).filter(|&k| !left[k]).collect()
}

/// A column of an extract's result, as [`dry_run()`] describes it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct KeptColumn {
    /// The column's name, that of its column in `x`.
    pub name: String,
    /// The position from 0 of its column in `x`.
    pub from: usize,
    /// Its type in the result, as [`notation()`](crate::ir::notation::notation)
    /// writes it.
    pub ty: String,
}

/// The description of an extract's result, which [`dry_run()`] gives.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExtractChanges {
    /// Each column of the result, in its order.
    pub columns: Vec<KeptColumn>,
    /// The rows of the result.
    pub rows_after: u64,
}

/// The description of the result of the extract `e` of a value `x` of the
/// table `def`, whose columns are named `names` and whose column at position
/// `k` holds the cells `cells(k)`, with `rows_after` rows: `r8dry_run()` of
/// `r8select()` and `r8drop()`. Each column's type is its type in the result:
/// the declared type where the result keeps the type of `x` and `def`
/// declares the column, and otherwise the type that the result's metadata
/// stores for it, or the default of the kind of its cells
/// ([`column_type()`](crate::access::column_type)). It reads the extract and
/// the kinds of the cells of the result's extra columns, and makes no result.
/// The types are in the notation of `s`.
///
/// An error is the type of a column that does not read: a factor column
/// whose metadata states no levels.
pub fn dry_run<'a, A: Access<'a>, S: AsRef<str>>(
    e: &Extracted<'_>,
    def: &TableDef,
    names: &[S],
    rows_after: u64,
    x: A,
    cells: impl Fn(usize) -> A,
    s: &dyn crate::problem::Syntax,
) -> Read<ExtractChanges> {
    // The declared column of each column of `x` that the result's type
    // declares, by its position in `x`.
    let mut declared: Vec<Option<&FieldType>> = vec![None; names.len()];
    if e.keeps_type {
        let at = NameIndex::new(names.len());
        for (j, c) in def.columns.iter().enumerate() {
            if let Some(k) = find_at(&at, j, c.name.as_str(), |i| names[i].as_ref()) {
                declared[k] = Some(&c.ty);
            }
        }
    }
    let columns = e
        .columns
        .iter()
        .enumerate()
        .map(|(p, &k)| {
            let name = names[k].as_ref();
            let ty = match declared[k] {
                Some(t) => notation(t, s),
                None => notation(&*column_type(&e.meta, p, name, None, x, cells(k))?, s),
            };
            Ok(KeptColumn {
                name: name.to_string(),
                from: k,
                ty,
            })
        })
        .collect::<Read<Vec<KeptColumn>>>()?;
    Ok(ExtractChanges {
        columns,
        rows_after,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::rules_dropped::{DroppedRule, Lacking};
    use crate::ir::{
        ColumnDef, DoubleType, FieldDef, FieldPath, FieldType, Logic, Operator, RuleDef,
    };
    use crate::name::Name;

    /// [`extract()`] of a value whose columns are named `names`, each found
    /// by a scan of them.
    #[allow(clippy::too_many_arguments)]
    fn extract_of<'m, S: AsRef<str>>(
        def: &TableDef,
        ty: &QualifiedName,
        lookup: &dyn TypeLookup,
        names: &[S],
        meta: &'m TableMetadata,
        columns: &[usize],
        rows: Rows<'_>,
        call: ExtractCall,
    ) -> Result<Extracted<'m>, RavenUnregistered> {
        extract(
            def,
            ty,
            lookup,
            meta,
            &|c| names.iter().position(|n| n.as_ref() == c),
            &|i| Cow::Borrowed(names[i].as_ref()),
            columns,
            rows,
            call,
        )
    }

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
        let field = FieldDef::new(
            Name::new(name).expect("a name"),
            FieldType::Double(DoubleType::default()),
        );
        ColumnDef {
            required,
            ..ColumnDef::new(field)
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
            raven.into(),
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
            let e = extract_of(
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
        let e = extract_of(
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
        let e = extract_of(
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
        let e = extract_of(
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

    /// The required columns that a selection lacks, by which its result changes its type.
    fn lacks(changed: TypeChanged) -> Vec<String> {
        match changed.why {
            TypeLoss::Lacking(columns) => columns,
            why => panic!("{why:?}"),
        }
    }

    #[test]
    fn a_required_column_left_makes_a_raven_that_leaves_the_rules_it_cannot_read() {
        let (q, def) = visits();
        let meta = TableMetadata::empty(3);
        let e = extract_of(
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
        assert_eq!(lacks(changed), ["dbp"]);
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
        let e = extract_of(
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
        assert_eq!(lacks(changed), ["sbp", "dbp"]);
    }

    #[test]
    fn a_raven_without_its_declaration_is_refused() {
        let (q, def) = visits();
        let meta = TableMetadata::empty(3);
        let none = Types(Vec::new());
        let e = extract_of(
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
        let e = extract_of(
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
        let e = extract_of(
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
        assert_eq!(lacks(e.type_changed.expect("a change of type")), ["dbp"]);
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
        let e = extract_of(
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
        let lacking = lacks(e.type_changed.expect("a change of type"));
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
        // A value without the optional `code`, and with `site`, which it marks.
        let names = ["id", "sbp", "site"];
        let meta = TableMetadata::empty(3).with_unique(|i| i == 2);
        let extracted = |columns: &[usize], rows: Rows<'_>| {
            let call = ExtractCall::Index;
            let e = extract_of(&def, &q, &ravens(), &names, &meta, columns, rows, call).unwrap();
            // The mark goes with its column, and a raven marks the declared `id`.
            let marked = (0..e.columns.len()).filter(|&k| e.meta.is_unique(k));
            let unique = |i: usize| i == 2 || i == 0 && !e.keeps_type;
            assert!(
                marked
                    .map(|k| e.columns[k])
                    .eq(columns.iter().copied().filter(|&i| unique(i)))
            );
            e.unique
        };
        // Every column in its place, and some, which make a raven.
        assert_eq!(extracted(&[0, 1, 2], Rows::At(&[1, 0, 1])), [0, 2]);
        assert_eq!(extracted(&[2, 0], Rows::At(&[0, 0])), [0, 2]);
        assert_eq!(extracted(&[0], Rows::At(&[0, 0])), [0]);
        assert_eq!(extracted(&[1, 2], Rows::At(&[0, 0])), [2]);
        // Without a unique column that the value holds.
        assert_eq!(extracted(&[1], Rows::At(&[0, 0])), [0; 0]);
        // Rows without a repeat, a rule's rows, every row, and no row.
        for rows in [
            Rows::At(&[1, 0]),
            Rows::Once(&[0, 1]),
            Rows::Every,
            Rows::At(&[]),
        ] {
            assert_eq!(extracted(&[0, 1, 2], rows), [0; 0]);
        }
    }

    #[test]
    fn a_drop_keeps_the_other_columns_in_table_order() {
        assert_eq!(kept_columns(&[2, 0, 2], 4), [1, 3]);
        assert_eq!(kept_columns(&[], 2), [0, 1]);
        assert!(kept_columns(&[1, 0], 2).is_empty());
        assert!(kept_columns(&[], 0).is_empty());
    }

    /// A value of `pkg::Visits` of two rows with the columns of [`NAMES`],
    /// whose extra column `note` is of `type_character()` where `listed`.
    fn visits_value(listed: bool) -> serde_json::Value {
        let mut v = serde_json::json!({
            "$length": 2,
            "sbp": [120.0, 130.0],
            "dbp": [80.0, 85.0],
            "note": ["a", "b"],
        });
        if listed {
            v["$columns"] = serde_json::json!({"note": {"kind": "character"}});
        }
        v
    }

    /// The name, the position in `x`, and the type of each column of `d`.
    fn described(d: &ExtractChanges) -> Vec<(&str, usize, &str)> {
        d.columns
            .iter()
            .map(|c| (c.name.as_str(), c.from, c.ty.as_str()))
            .collect()
    }

    #[test]
    fn a_dry_run_describes_each_column_by_its_place_in_x_and_its_type() {
        let (q, def) = visits();
        let meta = TableMetadata::empty(3);
        let v = visits_value(true);
        let x = crate::access::Json::new(&v);
        // An extra column's type is the default of its kind, an option.
        let (double, text) = ("double", "character or missing");
        let describe = |columns: &[usize], call| {
            let e = extract_of(
                &def,
                &q,
                &ravens(),
                &NAMES,
                &meta,
                columns,
                Rows::Every,
                call,
            )
            .unwrap();
            dry_run(&e, &def, &NAMES, 2, x, |_| x, &crate::problem::Neutral).unwrap()
        };
        // The type kept: the declared columns in declared order, then `note`.
        let d = describe(&[2, 1, 0], ExtractCall::Select);
        assert_eq!(d.rows_after, 2);
        let kept = [("sbp", 0, double), ("dbp", 1, double), ("note", 2, text)];
        assert_eq!(described(&d), kept);
        // A raven, in the order asked: `sbp` of the type that it stores.
        let d = describe(&kept_columns(&[1], 3), ExtractCall::Drop);
        let raven = [("sbp", 0, double), ("note", 2, text)];
        assert_eq!(described(&d), raven);
        let d = describe(&[2, 0], ExtractCall::Select);
        let raven = [("note", 2, text), ("sbp", 0, double)];
        assert_eq!(described(&d), raven);
        // No column.
        assert!(describe(&[], ExtractCall::Select).columns.is_empty());
    }

    #[test]
    fn a_dry_run_refuses_a_column_whose_type_does_not_read() {
        let (q, def) = visits();
        let meta = TableMetadata::empty(3);
        let v = visits_value(false);
        let x = crate::access::Json::new(&v);
        let e = extract_of(
            &def,
            &q,
            &ravens(),
            &NAMES,
            &meta,
            &[0, 2],
            Rows::Every,
            ExtractCall::Select,
        )
        .unwrap();
        let d = dry_run(&e, &def, &NAMES, 2, x, |_| x, &crate::problem::Neutral);
        assert!(d.is_err_and(|f| f.message().contains("`note`")));
        // A declared column reads no cells.
        let e = extract_of(
            &def,
            &q,
            &ravens(),
            &NAMES,
            &meta,
            &[1, 0],
            Rows::Every,
            ExtractCall::Select,
        )
        .unwrap();
        assert!(dry_run(&e, &def, &NAMES, 2, x, |_| x, &crate::problem::Neutral).is_ok());
    }

    #[test]
    fn a_dry_run_of_a_wide_type_finds_each_declared_column_away_from_its_place() {
        // 20 declared columns, which the value holds in reverse order.
        let names: Vec<String> = (0..20).map(|i| format!("c{i}")).collect();
        let columns = names.iter().map(|n| column(n, true)).collect();
        let def = table("Wide", columns, false, Vec::new());
        let q = QualifiedName::parse("pkg::Wide").expect("a name");
        let reversed: Vec<String> = names.iter().rev().cloned().collect();
        let meta = TableMetadata::empty(20);
        let v = serde_json::json!({"$length": 0});
        let x = crate::access::Json::new(&v);
        let all: Vec<usize> = (0..20).collect();
        let e = extract_of(
            &def,
            &q,
            &ravens(),
            &reversed,
            &meta,
            &all,
            Rows::Every,
            ExtractCall::Select,
        )
        .unwrap();
        let d = dry_run(&e, &def, &reversed, 0, x, |_| x, &crate::problem::Neutral).unwrap();
        let from: Vec<usize> = d.columns.iter().map(|c| c.from).collect();
        assert_eq!(from, (0..20).collect::<Vec<_>>());
        let double = notation(
            &FieldType::Double(DoubleType::default()),
            &crate::problem::Neutral,
        );
        assert!(d.columns.iter().all(|c| c.ty == double));
        assert_eq!(d.columns[0].name, "c19");
    }

    #[test]
    fn each_call_names_its_function() {
        let calls = [
            (ExtractCall::Index, "base::["),
            (ExtractCall::Select, "R8::select"),
            (ExtractCall::Drop, "R8::drop"),
            (ExtractCall::Filter, "R8::filter"),
            (ExtractCall::Sort, "R8::sort"),
            (ExtractCall::Deduplicate, "R8::deduplicate"),
            (ExtractCall::Join, "R8::join"),
            (ExtractCall::Read, "R8::read"),
            (ExtractCall::ReadTable, "R8::read_table"),
        ];
        for (call, function) in calls {
            assert_eq!(call.function(), function);
        }
    }
}
