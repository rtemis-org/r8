//! The metadata of a table value: the type that each column stores and the
//! facts of each column, by position, and the table's own rules, in one
//! structure that a host holds once for a value and that the record codec
//! encodes ([`crate::record::encode_table_metadata`]).
//!
//! A column that the table's type declares stores nothing: its type is its
//! declaration. Any other column stores a type only where its type differs
//! from the default of its kind ([`ColumnKind::default_type`]), R's own type
//! of that kind. A factor's type states its levels, so a factor column has no
//! default of its kind and stores its type, a fixed factor or the open factor.
//! One builder ([`Builder`]) makes every structure and drops
//! a type equal to its column's default, so one set of column types has one
//! form. The distinct stored types are held once, in the order of their
//! encoded bytes ([`crate::record::type_bytes`]), and a dense index gives each
//! column's entry: 0 for its default, `k` for the `k`th type, in 1, 2, or 4
//! bytes by the number of types. A column's facts are found by its position
//! in one step. [`crate::access::column_type`] gives a column's effective type
//! from the structure and the host's form of the column.
//!
//! A table's own rules are rules over its rows, beside those of its type, which
//! read its columns by name: a raven's rules. A structure made from another
//! shares its rules ([`TableMetadata::compose`]); the caller of an operation
//! that removes or renames columns keeps those whose columns remain
//! ([`TableMetadata::keep_rules`]).
//!
//! A column's mark `unique` states a property of its cells, so a structure made
//! from another has it only where the caller states why it holds
//! ([`TableMetadata::keep_unique`], [`Distinct`]).

use std::borrow::Cow;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use crate::access::ColumnFacts;
use crate::diagnostic::{Object, Received};
use crate::ir::{ColumnDef, FieldType, RuleDef, TableDef};
use crate::name::Name;
use crate::name_index::{NameIndex, find_at};
use crate::problem::Syntax;

/// The kind of a table column's cells, as a host holds them: a logical, an
/// integer, a double, a text, a date, a date-time, a civil date-time, or a
/// factor vector.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ColumnKind {
    /// Logical values.
    Logical,
    /// Integers.
    Integer,
    /// Doubles.
    Double,
    /// Texts.
    Character,
    /// Calendar dates.
    Date,
    /// Date-time instants.
    DateTime,
    /// Civil date-times.
    CivilDatetime,
    /// A factor.
    Factor {
        /// An ordered factor.
        ordered: bool,
    },
}

impl ColumnKind {
    /// The kind of the column type `ty`, within an option too; `None`
    /// for a type that is no column type ([`crate::ir::is_column_type`]).
    pub fn of(ty: &FieldType) -> Option<ColumnKind> {
        let inner = ty.present();
        Some(match inner {
            FieldType::Logical => ColumnKind::Logical,
            FieldType::Integer(_) => ColumnKind::Integer,
            FieldType::Double(_) => ColumnKind::Double,
            FieldType::Character(_) => ColumnKind::Character,
            FieldType::Date => ColumnKind::Date,
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => ColumnKind::DateTime,
            FieldType::CivilDatetime => ColumnKind::CivilDatetime,
            FieldType::Factor { ordered, .. } | FieldType::FactorOpen { ordered, .. } => {
                ColumnKind::Factor { ordered: *ordered }
            }
            _ => return None,
        })
    }

    /// The type of a column of this kind that stores none, R's own type of
    /// the kind: an option of a logical, an integer, a double, a text of any
    /// value, a date, a date-time of an unset zone, or a civil date-time. `None`
    /// for a factor, whose type states its levels and is stored.
    pub fn default_type(self) -> Option<FieldType> {
        self.default_of().cloned()
    }

    /// [`ColumnKind::default_type`], built once for each kind and borrowed.
    pub fn default_of(self) -> Option<&'static FieldType> {
        static DEFAULTS: std::sync::OnceLock<[FieldType; 7]> = std::sync::OnceLock::new();
        let defaults = DEFAULTS.get_or_init(|| {
            let option = FieldType::of_option;
            [
                option(FieldType::Logical),
                option(FieldType::Integer(Default::default())),
                option(FieldType::Double(Default::default())),
                option(FieldType::Character(Default::default())),
                option(FieldType::Date),
                option(FieldType::Posixct {
                    zone: None,
                    round_to_microsecond: false,
                }),
                option(FieldType::CivilDatetime),
            ]
        });
        Some(
            &defaults[match self {
                ColumnKind::Logical => 0,
                ColumnKind::Integer => 1,
                ColumnKind::Double => 2,
                ColumnKind::Character => 3,
                ColumnKind::Date => 4,
                ColumnKind::DateTime => 5,
                ColumnKind::CivilDatetime => 6,
                ColumnKind::Factor { .. } => return None,
            }],
        )
    }

    /// The base type of a column of this kind: its type without
    /// an option and without its constraints, named by its constructor
    /// without `type_` and `_open`, one of [`ColumnKind::BASE_TYPES`]; a
    /// factor of either order is `factor`, and a date-time of any zone
    /// `posixct`.
    pub fn base_type(self) -> &'static str {
        match self {
            ColumnKind::Logical => "logical",
            ColumnKind::Integer => "integer",
            ColumnKind::Double => "double",
            ColumnKind::Character => "character",
            ColumnKind::Factor { .. } => "factor",
            ColumnKind::Date => "date",
            ColumnKind::DateTime => "posixct",
            ColumnKind::CivilDatetime => "civil_datetime",
        }
    }

    /// The eight base types, in the order that R8's documentation lists
    /// them.
    pub const BASE_TYPES: [&'static str; 8] = [
        "logical",
        "integer",
        "double",
        "character",
        "factor",
        "date",
        "posixct",
        "civil_datetime",
    ];

    /// Whether a type of this kind, given for a column whose cells are of
    /// the kind `held`, admits them: the same kind, a factor of either order,
    /// numbers in the other storage, integers for doubles or doubles for
    /// integers, or texts for a factor, each the label of a level, which the
    /// check of the cells converts or refuses.
    pub fn admits(self, held: ColumnKind) -> bool {
        use ColumnKind::{Character, Double, Factor, Integer};
        self == held
            || matches!(
                (self, held),
                (Factor { .. }, Factor { .. })
                    | (Integer, Double)
                    | (Double, Integer)
                    | (Factor { .. }, Character)
            )
    }

    /// The kind in words, after an article: `a factor`, `an integer`.
    pub fn noun(self) -> &'static str {
        match self {
            ColumnKind::Logical => "a logical",
            ColumnKind::Integer => "an integer",
            ColumnKind::Double => "a double",
            ColumnKind::Character => "a character",
            ColumnKind::Date => "a date",
            ColumnKind::DateTime => "a date-time",
            ColumnKind::CivilDatetime => "a civil date-time",
            ColumnKind::Factor { ordered: false } => "a factor",
            ColumnKind::Factor { ordered: true } => "an ordered factor",
        }
    }

    /// The kind before the noun "column", as `s` names it: `a double`, and `a factor` or, by the
    /// types of r8's text, `a categorical`.
    pub(crate) fn noun_in(self, s: &dyn Syntax) -> &'static str {
        match self {
            ColumnKind::Factor { ordered } if s.has_type_text() => {
                ["a categorical", "an ordinal"][usize::from(ordered)]
            }
            kind => kind.noun(),
        }
    }

    /// `(what, s) -> text`: `what` of each kind that a table operation reads.
    pub(crate) fn any_of(what: &str, s: &dyn Syntax) -> String {
        let factor = match s.has_type_text() {
            true => "levels",
            false => "a factor",
        };
        format!(
            "{what} of logicals, numbers, strings, {factor}, dates, date-times, or civil date-times"
        )
    }

    /// A column of the kind in words, as `s` names it: `a column of integers`, `a factor`.
    pub(crate) fn column_in(self, s: &dyn Syntax) -> &'static str {
        match self {
            ColumnKind::Logical => "a column of logicals",
            ColumnKind::Integer => "a column of integers",
            ColumnKind::Double => "a column of doubles",
            ColumnKind::Character => "a column of strings",
            ColumnKind::Date => "a column of dates",
            ColumnKind::DateTime => "a column of date-times",
            ColumnKind::CivilDatetime => "a column of civil date-times",
            ColumnKind::Factor { ordered } => factor_words(ordered, true, s),
        }
    }

    /// What a column of the kind holds: `integers`, `texts`.
    pub(crate) fn plural(self) -> &'static str {
        match self {
            ColumnKind::Logical => "logicals",
            ColumnKind::Integer => "integers",
            ColumnKind::Double => "doubles",
            ColumnKind::Character => "texts",
            ColumnKind::Date => "dates",
            ColumnKind::DateTime => "date-times",
            ColumnKind::CivilDatetime => "civil date-times",
            ColumnKind::Factor { ordered: false } => "the cells of a factor",
            ColumnKind::Factor { ordered: true } => "the cells of an ordered factor",
        }
    }
}

/// `(is_ordered, is_one, s) -> words`: what `s` calls the columns with levels, a factor or, as
/// the types of r8's text, a categorical or an ordinal column.
pub fn factor_words(is_ordered: bool, is_one: bool, s: &dyn Syntax) -> &'static str {
    match (s.has_type_text(), is_ordered, is_one) {
        (false, false, true) => "a factor",
        (false, false, false) => "factors",
        (false, true, true) => "an ordered factor",
        (false, true, false) => "ordered factors",
        (true, false, true) => "a categorical column",
        (true, false, false) => "categorical columns",
        (true, true, true) => "an ordinal column",
        (true, true, false) => "ordinal columns",
    }
}

/// Whether `ty` is the default of its kind ([`ColumnKind::default_type`]),
/// which a column stores as no type.
pub fn is_default(ty: &FieldType) -> bool {
    ColumnKind::of(ty)
        .and_then(ColumnKind::default_of)
        .is_some_and(|d| d == ty)
}

/// The difference between the type `ty` that a table's metadata or its
/// type's declaration gives the column `column`, `None` for a column that
/// stores none and takes the default of its vector's kind, and what the
/// column's vector states of it, in a table value read from a stream: the
/// vector's kind `kind`, `None` for an object that is no column, a factor's
/// levels `levels` in order, and a date-time's zone `zone`, `None` where
/// unset. The kinds whose vectors state a part of their type, a factor and a
/// date-time, are compared, each against any other kind; a vector of numbers,
/// texts, or logicals states its storage alone, which `r8validate()` checks
/// with the cells. A factor's column stores its type, so a factor vector in a
/// column that stores none differs. `None` where the two agree.
pub fn saved_column_difference(
    column: &str,
    ty: Option<&FieldType>,
    kind: Option<ColumnKind>,
    levels: &[&str],
    zone: Option<&str>,
) -> Option<String> {
    column_difference(column, ty, kind, levels, zone, false, 0).map(|d| d.text)
}

/// The difference between a column's vector and its type: the sentence that a
/// message prints, and its two parts, which a condition holds as fields.
#[derive(Debug, Clone, PartialEq)]
pub struct ColumnDifference {
    /// The difference in words, without its final period.
    pub text: String,
    /// What the type of the column has, such as `the level "b"`; `None` where
    /// the table stores no type.
    pub expected: Option<String>,
    /// What the column holds: the level, whose position is counted from 0, or
    /// the column in words.
    pub received: Received,
}

/// [`saved_column_difference()`] without the text of a level, for a column
/// whose content is withheld: the numbers of levels, and the position of the
/// first that differs, counted from `base` as the host counts
/// (`Syntax::base()`).
pub fn withheld_column_difference(
    column: &str,
    ty: Option<&FieldType>,
    kind: Option<ColumnKind>,
    levels: &[&str],
    zone: Option<&str>,
    base: u64,
) -> Option<String> {
    column_difference(column, ty, kind, levels, zone, true, base).map(|d| d.text)
}

/// [`saved_column_difference()`] with its parts. No text of a level is in it
/// where `withheld`, and the positions in its sentence are counted from
/// `base`, as the host counts (`Syntax::base()`).
pub fn column_difference(
    column: &str,
    ty: Option<&FieldType>,
    kind: Option<ColumnKind>,
    levels: &[&str],
    zone: Option<&str>,
    withheld: bool,
    base: u64,
) -> Option<ColumnDifference> {
    let name = format!("column `{column}`");
    let words = |t: String| Received {
        text: Some(t),
        ..Received::of(Object::Other)
    };
    let found = |text: String, expected: Option<String>, received: String| {
        Some(ColumnDifference {
            text,
            expected,
            received: words(received),
        })
    };
    let Some(kind) = kind else {
        let want = ty.and_then(ColumnKind::of).map(ColumnKind::noun);
        let holds = "an object that is not a column vector";
        let its = want.map_or_else(String::new, |w| format!(", and its type is {w}"));
        return found(
            format!("{name} holds {holds}{its}"),
            want.map(str::to_string),
            holds.to_string(),
        );
    };
    let vector = format!("{} vector", kind.noun());
    let default;
    let ty = match ty {
        Some(ty) => ty,
        None => match kind.default_type() {
            Some(d) => {
                default = d;
                &default
            }
            None => {
                return found(
                    format!("{name} holds {vector}, and the table stores no type for it"),
                    None,
                    vector,
                );
            }
        },
    };
    let want = ColumnKind::of(ty)?;
    let states = |k: ColumnKind| matches!(k, ColumnKind::Factor { .. } | ColumnKind::DateTime);
    if !states(want) && !states(kind) {
        return None;
    }
    if want != kind {
        return found(
            format!("{name} holds {vector}, and its type is {}", want.noun()),
            Some(want.noun().to_string()),
            vector,
        );
    }
    let lit = |t: &str| {
        crate::problem::Syntax::lit(
            &crate::problem::Neutral,
            &crate::problem::Lit::Str(t.to_string()),
        )
    };
    let inner = ty.present();
    match inner {
        FieldType::Factor {
            levels: declared, ..
        } if declared.len() != levels.len()
            || declared.iter().zip(levels).any(|(a, b)| **a != **b) =>
        {
            let declared: Vec<&str> = declared.iter().map(|l| &**l).collect();
            let same = (declared.iter().zip(levels))
                .take_while(|(a, b)| a == b)
                .count();
            let at = crate::message::group_digits(same as u64 + base);
            if withheld {
                let count =
                    |l: &[&str]| format!("a factor of {}", crate::problem::column_levels(l, true));
                let (holds, its) = (count(levels), count(&declared));
                return found(
                    format!(
                        "{name} holds {holds}, and its type is {its}; the first that differs is at position {at}"
                    ),
                    Some(its),
                    holds,
                );
            }
            let level = |of: &[&str]| of.get(same).map(|l| lit(l));
            let expected = level(&declared).map_or_else(
                || format!("no level at position {at}"),
                |l| format!("the level {l}"),
            );
            let received = levels.get(same).map_or_else(
                || words("no level".to_string()),
                |l| Received::element(Object::Text, *l, same as u64),
            );
            let text = match (level(levels), level(&declared)) {
                (Some(a), Some(b)) => {
                    format!("{name} has the level {a} at position {at}, where its type has {b}")
                }
                (Some(a), None) => {
                    format!("{name} has the level {a} at position {at}, where its type has none")
                }
                (None, b) => format!(
                    "{name} has no level at position {at}, where its type has {}",
                    b.unwrap_or_default()
                ),
            };
            Some(ColumnDifference {
                text,
                expected: Some(expected),
                received,
            })
        }
        FieldType::Posixct { zone: stated, .. } if stated.as_deref() != zone => {
            let text = |z: Option<&str>| match z {
                Some(z) => format!("in the zone {}", lit(z)),
                None => "whose zone is unset".to_string(),
            };
            let holds = format!("date-times {}", text(zone));
            let its = format!("a date-time {}", text(stated.as_deref()));
            found(
                format!("{name} holds {holds}, and its type is {its}"),
                Some(its),
                holds,
            )
        }
        _ => None,
    }
}

/// The columns of `names`, which are distinct, by their place in a value of
/// a table that declares `declared`: the declared ones in declaration order, then the others in
/// the order given. A name at its declared position is found without a
/// lookup; the others through an index of the names
/// ([`crate::name_index::NameIndex`]).
pub fn column_order(declared: &[ColumnDef], names: &[&str]) -> Vec<usize> {
    if declared.is_empty() {
        return (0..names.len()).collect();
    }
    let at = NameIndex::new(names.len());
    let mut out: Vec<usize> = declared
        .iter()
        .enumerate()
        .filter_map(|(k, c)| match names.get(k) {
            Some(&n) if n == c.name.as_str() => Some(k),
            _ => at.find(c.name.as_str(), |i| names[i]).first(),
        })
        .collect();
    let index = NameIndex::new(declared.len());
    out.extend((0..names.len()).filter(|&i| {
        let at_place = declared.get(i).is_some_and(|c| c.name.as_str() == names[i]);
        !at_place
            && index
                .find(names[i], |j| declared[j].name.as_str())
                .first()
                .is_none()
    }));
    out
}

/// Whether the columns that `held` admits hold each required column of `def`,
/// the columns that the type's constructor requires. A rule of `def` that
/// reads an optional column holds for a value without it, so the rules ask
/// for no column; `held` is asked only where `def` declares a required column.
pub fn satisfies(def: &TableDef, held: &dyn Fn(&str) -> bool) -> bool {
    def.columns
        .iter()
        .all(|c| !c.required || held(c.name.as_str()))
}

/// The first rename of `renames`, each a column's name and the name it takes,
/// that renames a column that `def` declares: a declared column's name is
/// part of its type, so a rename of it is refused (`rename_declared`), and a
/// raven, which declares no column, renames any. A column that keeps its name
/// is no rename.
pub fn renamed_declared<'a>(
    def: &TableDef,
    renames: impl IntoIterator<Item = (&'a str, &'a str)>,
) -> Option<(&'a str, &'a str)> {
    renames
        .into_iter()
        .find(|(from, to)| from != to && def.columns.iter().any(|c| c.name.as_str() == *from))
}

/// The unit of the column `name` at position `k` of a value of the table type
/// `def` whose metadata is `meta`: that of its declaration in `def`, or the
/// fact that the table holds. `declared` is the index of the names of
/// `def`'s columns, which a caller of many columns passes to each call.
pub fn unit_at<'m>(
    def: &'m TableDef,
    declared: &crate::name_index::NameIndex,
    meta: &'m TableMetadata,
    name: &str,
    k: usize,
) -> Option<&'m str> {
    let columns = &def.columns;
    match declared.find(name, |j| columns[j].name.as_str()).first() {
        Some(j) => columns[j].unit.as_deref(),
        None => meta.facts(k).and_then(|f| f.unit.as_deref()),
    }
}

/// The unit, the description, and the mark `sensitive` of the declaration of `c`,
/// as the facts of a column that no type declares.
pub fn declared_facts(c: &crate::ir::ColumnDef) -> ColumnFacts {
    ColumnFacts {
        unit: c.unit.as_deref().map(str::to_string),
        description: (!c.description.is_empty()).then(|| c.description.to_string()),
        sensitive: c.sensitive,
        ..Default::default()
    }
}

/// The units of a column, `held`, and of the declaration that it takes,
/// `declared`, where they differ as texts. A column without a unit takes the
/// declared one, and a declaration without a unit admits every unit.
pub fn differing_units<'a>(
    held: Option<&'a str>,
    declared: Option<&'a str>,
) -> Option<(&'a str, &'a str)> {
    let (held, declared) = (held?, declared?);
    (held != declared).then_some((held, declared))
}

/// The problem of a column in `unit` held against the column `declared` of a
/// table type, at the column: `unit_differs`, where
/// [`crate::table::part::units_refusal`] refuses the column.
pub fn unit_problem<C: crate::ir::Column>(
    unit: Option<&str>,
    declared: &C,
) -> Option<crate::validate::ValueError> {
    use crate::problem::{Neutral, Problem, Segment, pointer};
    let f = declared.field();
    let (held, stated) = differing_units(unit, f.unit.as_deref())?;
    let segments = vec![Segment::Column(f.name.to_string())];
    let problem = Problem::Unit(stated.to_string());
    let found = crate::rules::Shown::Unit(held.to_string());
    Some(crate::validate::ValueError {
        code: "unit_differs",
        path: pointer(&segments),
        message: problem.sentence(&segments, Some(&found), None, None, &Neutral),
        segments,
        problem: Some(problem),
        found: Some(found),
        ..Default::default()
    })
}

/// The facts `f` of one column, whose fact `of` names the column that `to`
/// gives for it, or none where `to` gives `None`.
pub fn retarget(f: Option<&ColumnFacts>, to: &dyn Fn(&str) -> Option<String>) -> ColumnFacts {
    let mut f = f.cloned().unwrap_or_default();
    f.of = f.of.as_deref().and_then(to);
    f
}

/// `meta` with the fact `of` of each column naming the column that `to` gives
/// for it, or none where `to` gives `None`; `meta` itself where no column has
/// a fact that is a text.
pub fn retarget_facts(meta: TableMetadata, to: &dyn Fn(&str) -> Option<String>) -> TableMetadata {
    if !meta.has_texts() {
        return meta;
    }
    meta.map_facts(|_, f| retarget(f, to))
}

/// The value that keeps some columns of a value of a table type, as a select
/// gives it ([`select`]).
#[derive(Debug, Clone)]
pub struct Selected {
    /// Whether the value keeps the type, or becomes a raven: a value that
    /// lacks a required column of its type is a raven ([`satisfies`]).
    pub keeps_type: bool,
    /// The columns kept, each by its place among the positions asked for, in
    /// the order of the value ([`column_order`]).
    pub order: Vec<usize>,
    /// The value's metadata, in that order.
    pub meta: TableMetadata,
    /// The rules of the value before those whose columns it lacks are dropped.
    pub rules: Vec<RuleDef>,
    /// The rules dropped, as [`TableMetadata::split_rules`] gives them.
    pub dropped: Vec<(usize, Vec<String>)>,
}

/// The value of the columns at `at`, 0-based, of a value of the table `def`
/// whose column at position `i` is named `name_at(i)` and whose metadata is
/// `meta`: of the type `def` where the columns kept satisfy it
/// ([`satisfies`]), and otherwise a raven, of the declaration `raven`, which
/// keeps the declared types of the columns of `def` as stored types, with the
/// unit and the description of their declarations, and the rules of `def` as
/// its own. A fact `of` that names a column not kept is dropped, and so is a
/// rule that reads one.
///
/// The names of the columns kept are read where `def` declares a column or
/// `meta` holds a fact or a rule. Otherwise the value keeps `def`, which every
/// set of columns satisfies, and each column kept with its stored type, in
/// the order of `at`, and no name is read. The rules of `def` and `raven` are
/// read only where the value leaves `def` ([`raven_rules`]), which requires a
/// declared column; a value that keeps `def` keeps its rules through its type.
pub fn select<'n>(
    def: &TableDef,
    raven: &TableDef,
    name_at: &dyn Fn(usize) -> Cow<'n, str>,
    meta: &TableMetadata,
    at: &[usize],
) -> Selected {
    if def.columns.is_empty() && !meta.has_texts() && meta.rules().is_empty() {
        return Selected {
            keeps_type: true,
            order: (0..at.len()).collect(),
            meta: meta.compose(at.iter().map(|&i| Part::At(i)).collect()),
            rules: Vec::new(),
            dropped: Vec::new(),
        };
    }
    let names: Vec<Cow<'n, str>> = at.iter().map(|&i| name_at(i)).collect();
    selected(def, raven, &names, meta, at, false)
}

/// The raven of every column of a value of the table `def`, as [`select()`] makes one of a
/// value that lacks a required column of `def`: a call uses it that gives a column a type
/// that `def` does not allow.
pub fn select_as_raven<'n>(
    def: &TableDef,
    raven: &TableDef,
    name_at: &dyn Fn(usize) -> Cow<'n, str>,
    meta: &TableMetadata,
) -> Selected {
    let at: Vec<usize> = (0..meta.len()).collect();
    let names: Vec<Cow<'n, str>> = at.iter().map(|&i| name_at(i)).collect();
    selected(def, raven, &names, meta, &at, true)
}

/// [`select`] of the columns at `at`, named `kept`, which reads each name, and a raven where
/// `leaves`, whatever the columns.
fn selected(
    def: &TableDef,
    raven: &TableDef,
    kept: &[Cow<'_, str>],
    meta: &TableMetadata,
    at: &[usize],
    leaves: bool,
) -> Selected {
    let kept: Vec<&str> = kept.iter().map(|n| &**n).collect();
    // Each kept name is hashed once, by the hasher of `crate::name_index`.
    let set: hashbrown::HashSet<&str> = kept.iter().copied().collect();
    let keeps_type = !leaves && satisfies(def, &|n| set.contains(n));
    let to = if keeps_type { def } else { raven };
    let order = column_order(&to.columns, &kept);
    // Each kept column is found among the columns of each type at its place
    // in the value, or by one lookup of its name.
    let in_to = NameIndex::new(to.columns.len());
    let in_def = NameIndex::new(def.columns.len());
    let composed = meta.compose(
        order
            .iter()
            .map(|&k| {
                let name = kept[k];
                if find_at(&in_to, at[k], name, |j| to.columns[j].name.as_str()).is_some() {
                    return Part::new(None, ColumnFacts::default());
                }
                match find_at(&in_def, at[k], name, |j| def.columns[j].name.as_str()) {
                    Some(j) => {
                        let c = &def.columns[j];
                        Part::new(Some(c.ty.clone()), declared_facts(c))
                    }
                    None => Part::At(at[k]),
                }
            })
            .collect(),
    );
    let composed = retarget_facts(composed, &|t| set.contains(t).then(|| t.to_string()));
    let RavenRules {
        meta,
        rules,
        dropped,
    } = if keeps_type {
        let rules = composed.rules().to_vec();
        let (meta, dropped) = composed.split_rules(|n| set.contains(n));
        RavenRules {
            meta,
            rules,
            dropped,
        }
    } else {
        raven_rules(composed, meta, def, |n| set.contains(n))
    };
    Selected {
        keeps_type,
        order,
        meta,
        rules,
        dropped,
    }
}

/// The rules of a raven made from a value of a table type ([`raven_rules`]).
#[derive(Debug, Clone)]
pub struct RavenRules {
    /// The raven's metadata, with the rules that it keeps as its own.
    pub meta: TableMetadata,
    /// The rules that the rows of the value satisfy
    /// ([`TableMetadata::rules_with_type`]).
    pub rules: Vec<RuleDef>,
    /// The rules that the raven leaves, as [`TableMetadata::split_rules`] gives
    /// them.
    pub dropped: Vec<(usize, Vec<String>)>,
}

/// The metadata `meta` of a raven made from a value of the table type `def`,
/// whose metadata is `value`, with the rules that the rows of the value satisfy
/// as its own, except each that reads a column that `held` does not admit.
/// `held` admits the columns that the raven takes from the value, by their names
/// in the value. Every rule of a raven reads only columns that the raven has: a
/// rule of `def` over an optional column that the value lacks holds for the
/// value, and a raven has no type of such a column to read the rule by.
pub fn raven_rules(
    meta: TableMetadata,
    value: &TableMetadata,
    def: &TableDef,
    held: impl Fn(&str) -> bool,
) -> RavenRules {
    let rules = value.rules_with_type(def);
    let (meta, dropped) = meta.with_rules(rules.clone()).split_rules(held);
    RavenRules {
        meta,
        rules,
        dropped,
    }
}

/// A column of a table's metadata made from another table's
/// ([`TableMetadata::compose`]). A part takes two words, its own column
/// behind a box, so that the parts of a table of thousands of columns, most
/// of them [`Part::At`], are one small allocation.
#[derive(Debug, Clone, PartialEq)]
pub enum Part {
    /// Column `i` of the other table: its stored type and its facts.
    At(usize),
    /// A column of its own ([`Part::new`]).
    New(Box<OwnColumn>),
}

/// The column of [`Part::New`]: its type, `None` for the default of its kind,
/// and its facts.
#[derive(Debug, Clone, PartialEq)]
pub struct OwnColumn {
    /// The type, `None` for the default of its kind.
    pub ty: Option<FieldType>,
    /// The facts.
    pub facts: ColumnFacts,
}

impl Part {
    /// A column of its own, of the type `ty`, `None` for the default of its
    /// kind, and the facts `facts`.
    pub fn new(ty: Option<FieldType>, facts: ColumnFacts) -> Part {
        Part::New(Box::new(OwnColumn { ty, facts }))
    }
}

/// The number of distinct types up to which the builder compares a type by
/// value with each of them before it encodes the type.
const SMALL: usize = 8;

/// The number of types that a structure does not store up to which
/// [`TableMetadata::extend`] adds them to its types. Each new type is compared
/// by value with every stored type and with each new type before it, so the
/// limit bounds that scan, which grows with the product of their numbers; past
/// it, the builder interns the types by their bytes.
const NEW_TYPES: usize = 8;

/// The index of a structure's column types: for each column, 0 for its
/// default or `k` for the `k`th stored type, in the narrowest width that
/// holds the number of types.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Index {
    /// Every column at its default: no type stored.
    Default,
    /// Up to 255 types.
    U8(Box<[u8]>),
    /// Up to 65,535 types.
    U16(Box<[u16]>),
    /// More types.
    U32(Box<[u32]>),
}

impl Index {
    /// The index of `entries`, whose largest value is `count`.
    fn new(entries: &[u32], count: usize) -> Index {
        match width(count) {
            0 => Index::Default,
            1 => Index::U8(entries.iter().map(|&e| e as u8).collect()),
            2 => Index::U16(entries.iter().map(|&e| e as u16).collect()),
            _ => Index::U32(entries.into()),
        }
    }

    /// A new index of `count` types: the entries of this index of `len`
    /// columns, each renumbered by `old` where it is given (entry `e` becomes `old[e - 1]`),
    /// followed by the entries `more`, in the width of `count`. Where `old` is
    /// none and the width is that of this index, the entries are copied as
    /// they are.
    #[must_use]
    fn extend(&self, len: usize, old: Option<&[u32]>, more: &[u32], count: usize) -> Index {
        fn cat<T: Copy>(v: &[T], more: impl Iterator<Item = T>) -> Box<[T]> {
            let mut out = Vec::with_capacity(v.len() + more.size_hint().0);
            out.extend_from_slice(v);
            out.extend(more);
            out.into()
        }
        fn renumbered<T: Copy + Default>(
            index: &Index,
            len: usize,
            old: Option<&[u32]>,
            more: &[u32],
            to: fn(u32) -> T,
        ) -> Box<[T]> {
            let mut out: Vec<T> = Vec::with_capacity(len + more.len());
            match index {
                Index::Default => out.resize(len, T::default()),
                _ => out.extend((0..len).map(|i| {
                    let e = index.get(i);
                    to(match old {
                        Some(o) if e > 0 => o[e as usize - 1],
                        _ => e,
                    })
                })),
            }
            out.extend(more.iter().map(|&e| to(e)));
            out.into()
        }
        let w = width(count);
        match (self, old) {
            (Index::Default, _) if w == 0 => Index::Default,
            (Index::U8(v), None) if w == 1 => Index::U8(cat(v, more.iter().map(|&e| e as u8))),
            (Index::U16(v), None) if w == 2 => Index::U16(cat(v, more.iter().map(|&e| e as u16))),
            (Index::U32(v), None) if w == 4 => Index::U32(cat(v, more.iter().copied())),
            _ => match w {
                1 => Index::U8(renumbered(self, len, old, more, |e| e as u8)),
                2 => Index::U16(renumbered(self, len, old, more, |e| e as u16)),
                _ => Index::U32(renumbered(self, len, old, more, |e| e)),
            },
        }
    }

    /// Column `i`'s entry.
    fn get(&self, i: usize) -> u32 {
        match self {
            Index::Default => 0,
            Index::U8(v) => u32::from(v[i]),
            Index::U16(v) => u32::from(v[i]),
            Index::U32(v) => v[i],
        }
    }
}

/// The bytes of one entry of the index for `count` types: 0 where no type is
/// stored, then 1 up to 255 types, 2 up to 65,535, and 4 beyond.
pub fn width(count: usize) -> usize {
    match count {
        0 => 0,
        1..=0xff => 1,
        0x100..=0xffff => 2,
        _ => 4,
    }
}

/// The metadata of a table value: the type that each column stores and each
/// column's facts, by position. See the module's documentation.
#[derive(Debug, Clone, PartialEq)]
pub struct TableMetadata {
    /// The number of columns.
    len: usize,
    /// The distinct stored types, in the order of their encoded bytes; shared
    /// by a structure of some of the columns that keeps every type.
    types: Arc<[FieldType]>,
    /// Each column's entry.
    index: Index,
    /// Each column's facts that are texts, or none where no column has any; the
    /// marks of `marks` are in them too.
    facts: Box<[Option<Box<ColumnFacts>>]>,
    /// A byte for each column, of the bits [`SENSITIVE`] and [`UNIQUE`], or none where
    /// every byte is 0, so that a table of many marked columns holds no box for each.
    marks: Box<[u8]>,
    /// The table's own rules, which its rows satisfy beside the rules of its
    /// type; shared by a structure made from this one, and `None` where the
    /// table has none, so that a structure without rules allocates none.
    rules: Option<Arc<[RuleDef]>>,
}

/// What becomes of a rule that [`merge_rules`] adds to the rules of a table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Merged {
    /// The table holds the rule as it is.
    Held,
    /// The table holds the rule under another ID, since another rule has its
    /// own.
    Renumbered(Name),
    /// The table holds an equal rule, at this position among the rules of its
    /// type and then its own, from 0.
    Equal(usize),
    /// Neither rule has an ID, and the table holds one of the same condition
    /// and another description, at this position.
    SameCondition(usize),
}

/// Adds the rules `added`, a valid set of rules ([`crate::ir::rule_set`]) that
/// a second table's rows satisfy, to the own rules `own` of a table whose type
/// declares `declared`, and gives what becomes of each. The result is a valid
/// set: its IDs are distinct, and no condition repeats without an ID. It is the
/// one function that combines the rules of two tables.
///
/// - A rule equal to one of the table ([`RuleDef::same_rule`]) is held
///   once, as is a rule without an ID whose condition a rule without an ID has.
/// - A rule whose ID another rule has takes the ID with the least number from 2
///   that no rule of either list has: `BP` becomes `BP_2`.
pub fn merge_rules(
    declared: &[RuleDef],
    own: &mut Vec<RuleDef>,
    added: Vec<RuleDef>,
) -> Vec<Merged> {
    if added.is_empty() {
        return Vec::new();
    }
    if declared.is_empty() && own.is_empty() {
        let out = vec![Merged::Held; added.len()];
        *own = added;
        return out;
    }
    let id = |r: &RuleDef| r.id.as_ref().map(|n| n.as_str().to_string());
    let mut ids: HashSet<String> = declared.iter().chain(own.iter()).filter_map(id).collect();
    let reserved: HashSet<String> = added.iter().filter_map(id).collect();
    let first = own.len();
    let mut out = Vec::with_capacity(added.len());
    for mut r in added {
        // The rules of `added` are distinct among themselves.
        let same = declared.iter().chain(&own[..first]).position(|h| {
            h.id == r.id
                && if r.id.is_none() {
                    h.same_condition(&r)
                } else {
                    h.same_rule(&r)
                }
        });
        if let Some(i) = same {
            let h = declared.get(i).unwrap_or_else(|| &own[i - declared.len()]);
            out.push(if h.description == r.description {
                Merged::Equal(i)
            } else {
                Merged::SameCondition(i)
            });
            continue;
        }
        let taken = r.id.as_ref().filter(|n| ids.contains(n.as_str())).cloned();
        out.push(match taken {
            Some(of) => {
                let to = (2u64..)
                    .map(|n| format!("{of}_{n}"))
                    .find(|s| !ids.contains(s) && !reserved.contains(s))
                    .and_then(|s| Name::new(s).ok())
                    .expect("an identifier followed by a number is an identifier");
                r.id = Some(to.clone());
                Merged::Renumbered(to)
            }
            None => Merged::Held,
        });
        ids.extend(id(&r));
        own.push(r);
    }
    debug_assert!(
        distinct_rules(declared, own),
        "the rules of a table have distinct IDs"
    );
    out
}

/// Whether the rules `declared` of a table's type and its own rules `own` have
/// distinct IDs, and no condition repeats without an ID: the invariant of the
/// rules of every table value.
pub fn distinct_rules(declared: &[RuleDef], own: &[RuleDef]) -> bool {
    if own.is_empty() {
        return true;
    }
    let all: Vec<RuleDef> = declared.iter().chain(own).cloned().collect();
    crate::ir::rule_set(&all, "")
        .iter()
        .all(|(_, e)| e.code != "duplicate_rule")
}

/// The rules `rules` as a structure holds them: `None` for none.
fn own_rules(rules: Vec<RuleDef>) -> Option<Arc<[RuleDef]>> {
    (!rules.is_empty()).then(|| rules.into())
}

/// The stored types `types` as a structure holds them: an empty list is one
/// list shared by every structure, so that a structure without stored types
/// allocates none.
fn stored_types(types: Vec<FieldType>) -> Arc<[FieldType]> {
    static EMPTY: std::sync::OnceLock<Arc<[FieldType]>> = std::sync::OnceLock::new();
    if types.is_empty() {
        Arc::clone(EMPTY.get_or_init(|| Arc::from(Vec::new())))
    } else {
        types.into()
    }
}

/// The bit of a column's mark that states it sensitive.
const SENSITIVE: u8 = 1;

/// The bit of a column's mark that states that no two of its present cells are equal.
/// The equality and the hash of a table do not read it.
const UNIQUE: u8 = 2;

/// The marks `each`, a byte for each column, in the one form of [`TableMetadata`]: none
/// where no column has one.
fn marks(each: impl IntoIterator<Item = u8>) -> Box<[u8]> {
    let marks: Vec<u8> = each.into_iter().collect();
    match marks.iter().any(|&m| m != 0) {
        true => marks.into(),
        false => Box::default(),
    }
}

/// The mark of a column that is sensitive where `sensitive`, and unique where `unique`.
fn mark(sensitive: bool, unique: bool) -> u8 {
    (u8::from(sensitive) * SENSITIVE) | (u8::from(unique) * UNIQUE)
}

/// Why no two present cells of a column of a result are equal, where they are not in
/// the column of the table that the result is made from. An operation that gives a
/// result the `unique` marks of a table states one, since cells that repeat break the
/// mark.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Distinct {
    /// The result holds each row of the table at most once, with its cells.
    RowsOnce,
    /// The call checks each unique column whose cells the result repeats, joins with
    /// those of another table, or writes, and refuses a value that is there twice; a
    /// conversion of a column that gives distinct cells for distinct ones needs no check.
    Checked,
}

/// The facts `facts` as a table holds those of a column: none without a text, since the
/// marks have their own place.
fn boxed(facts: ColumnFacts) -> Option<Box<ColumnFacts>> {
    facts.has_texts().then(|| Box::new(facts))
}

impl TableMetadata {
    /// The metadata of `len` columns that store no type and have no facts.
    pub fn empty(len: usize) -> TableMetadata {
        TableMetadata {
            len,
            types: stored_types(Vec::new()),
            index: Index::Default,
            facts: Box::new([]),
            marks: Box::new([]),
            rules: None,
        }
    }

    /// A builder of the metadata of `len` columns, given in order.
    pub fn builder(len: usize) -> Builder {
        Builder {
            stored: Vec::with_capacity(len),
            facts: Vec::new(),
            marks: Vec::new(),
        }
    }

    /// The number of columns.
    pub fn len(&self) -> usize {
        self.len
    }

    /// Whether the table has no columns.
    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// Whether no column stores a type or has a fact and the table has no
    /// rules of its own, so that a value of a named table with these columns
    /// needs no metadata of its own.
    pub fn stores_nothing(&self) -> bool {
        self.types.is_empty() && !self.has_texts() && self.marks.is_empty() && self.rules.is_none()
    }

    /// The distinct stored types, in the order of their encoded bytes.
    pub fn types(&self) -> &[FieldType] {
        &self.types
    }

    /// The entry of column `i`: 0 for its default, `k` for the `k`th of
    /// [`TableMetadata::types`]. `i` is less than [`TableMetadata::len`].
    pub fn entry(&self, i: usize) -> u32 {
        self.index.get(i)
    }

    /// The type that column `i` stores, or `None` where its type is its
    /// default.
    pub fn stored_type(&self, i: usize) -> Option<&FieldType> {
        match self.index.get(i) {
            0 => None,
            k => self.types.get(k as usize - 1),
        }
    }

    /// The facts of column `i`, or `None` where it has none.
    pub fn facts(&self, i: usize) -> Option<&ColumnFacts> {
        (self.facts.get(i).and_then(|f| f.as_deref()))
            .or_else(|| self.is_sensitive(i).then_some(&ColumnFacts::SENSITIVE))
    }

    /// Whether column `i` is marked sensitive, which its declaration states for a
    /// column of a named type ([`crate::access::is_sensitive()`]).
    pub fn is_sensitive(&self, i: usize) -> bool {
        self.marks.get(i).is_some_and(|m| m & SENSITIVE != 0)
    }

    /// Whether some column is marked sensitive.
    pub fn has_sensitive(&self) -> bool {
        self.marks.iter().any(|m| m & SENSITIVE != 0)
    }

    /// Whether column `i` is marked `unique`: no two of its present cells are equal. The
    /// declaration states it for a column of a named type.
    pub fn is_unique(&self, i: usize) -> bool {
        self.marks.get(i).is_some_and(|m| m & UNIQUE != 0)
    }

    /// Whether some column is marked `unique`.
    pub fn has_unique(&self) -> bool {
        self.marks.iter().any(|m| m & UNIQUE != 0)
    }

    /// This structure with the mark `unique` on the columns that `unique` admits by
    /// position, and on no other. The caller has checked their cells, or knows them to be
    /// distinct from the rows that its result holds.
    pub fn with_unique(self, unique: impl Fn(usize) -> bool) -> TableMetadata {
        let each = (0..self.len).map(|i| mark(self.is_sensitive(i), unique(i)));
        TableMetadata {
            marks: marks(each),
            ..self
        }
    }

    /// This structure, of a result made from a table of the structure `of`, with the
    /// `unique` marks of that table: column `i` has the mark of the column of `of` at
    /// `from(i)`, `None` for a column that the call makes. The caller states why the
    /// marks hold in the result. It is the one way that a mark passes from a table to
    /// another: [`TableMetadata::compose`], [`TableMetadata::gather`], and
    /// [`TableMetadata::extend`] give none, so an operation that does not call it
    /// drops the marks.
    pub fn keep_unique(
        self,
        of: &TableMetadata,
        from: impl Fn(usize) -> Option<usize>,
        _why: Distinct,
    ) -> TableMetadata {
        match of.has_unique() {
            true => self.with_unique(|i| from(i).is_some_and(|i| of.is_unique(i))),
            false => self,
        }
    }

    /// This structure, of a result that is no value of the type of the table that it
    /// is made from, with the mark `unique` on each column that the table holds distinct:
    /// `unique` gives the positions of those in the table, in order, those that its type
    /// declares included ([`crate::table::extract::unique_columns()`]), and `from` and
    /// the reason are those of [`TableMetadata::keep_unique`].
    pub fn keep_unique_of(
        self,
        unique: &[usize],
        from: impl Fn(usize) -> Option<usize>,
        _why: Distinct,
    ) -> TableMetadata {
        match unique.is_empty() {
            true => self,
            false => {
                self.with_unique(|i| from(i).is_some_and(|i| unique.binary_search(&i).is_ok()))
            }
        }
    }

    /// Whether some column has a fact that is a text, such as its unit; the marks are
    /// apart ([`TableMetadata::has_sensitive()`]).
    pub fn has_texts(&self) -> bool {
        !self.facts.is_empty()
    }

    /// The table's own rules, in order.
    pub fn rules(&self) -> &[RuleDef] {
        self.rules.as_deref().unwrap_or_default()
    }

    /// The rules that the rows of a value of the table type `def` with this
    /// structure satisfy, in order: the rules of `def`, inherited ones
    /// included without their marks of inheritance, then each own rule that
    /// is not among them. A raven made from the value holds these as its own,
    /// and `r8rules()` gives them, so that a value and the raven made from it
    /// give one list.
    pub fn rules_with_type(&self, def: &TableDef) -> Vec<RuleDef> {
        let mut rules = crate::rules::without_origin(&def.rules);
        for r in self.rules() {
            if !rules.iter().any(|t| t.same_rule(r)) {
                rules.push(r.clone());
            }
        }
        rules
    }

    /// This structure with no type stored for a column whose type is the
    /// default of its kind, as [`Builder::push_given`] stores one until the
    /// cells are of the type's kind: the structure of a table made of the
    /// converted cells. It reads each distinct type once, and no column where
    /// none is a default.
    pub fn without_defaults(self) -> TableMetadata {
        if !self.types.iter().any(is_default) {
            return self;
        }
        let kept: Vec<FieldType> = (self.types.iter())
            .filter(|t| !is_default(t))
            .cloned()
            .collect();
        let mut last = 0;
        let entries: Vec<u32> = (self.types.iter())
            .map(|t| match is_default(t) {
                true => 0,
                false => {
                    last += 1;
                    last
                }
            })
            .collect();
        let of = |i| match self.entry(i) {
            0 => 0,
            k => entries[k as usize - 1],
        };
        let index: Vec<u32> = (0..self.len).map(of).collect();
        TableMetadata {
            index: Index::new(&index, kept.len()),
            types: stored_types(kept),
            ..self
        }
    }

    /// This structure with the rules `rules` in place of its own; the types
    /// and the facts are kept.
    pub fn with_rules(self, rules: Vec<RuleDef>) -> TableMetadata {
        TableMetadata {
            rules: own_rules(rules),
            ..self
        }
    }

    /// This structure with those of its rules whose every column, among the
    /// names that each reads ([`crate::rules::rule_reads`]), `held` admits: the
    /// rules of a table that keeps those columns under their names, such as
    /// after a select or a rename. The rules are shared where every one is
    /// kept.
    pub fn keep_rules(self, held: impl Fn(&str) -> bool) -> TableMetadata {
        self.split_rules(held).0
    }

    /// [`TableMetadata::keep_rules`], and the rules that it leaves: for each,
    /// its position among the rules, from 0, and the names that it reads that
    /// `held` does not admit, which a host's message of the call names
    /// (`rules_dropped`, [`crate::diagnostic::rules_dropped`]).
    pub fn split_rules(
        self,
        held: impl Fn(&str) -> bool,
    ) -> (TableMetadata, Vec<(usize, Vec<String>)>) {
        if self.rules.is_none() {
            return (self, Vec::new());
        }
        let lacked: Vec<Vec<String>> = self
            .rules()
            .iter()
            .map(|r| {
                crate::rules::rule_reads(r)
                    .into_iter()
                    .filter(|n| !held(n))
                    .collect()
            })
            .collect();
        if lacked.iter().all(Vec::is_empty) {
            return (self, Vec::new());
        }
        let rules: Vec<RuleDef> = self
            .rules()
            .iter()
            .zip(&lacked)
            .filter(|(_, l)| l.is_empty())
            .map(|(r, _)| r.clone())
            .collect();
        let dropped = lacked
            .into_iter()
            .enumerate()
            .filter(|(_, l)| !l.is_empty())
            .collect();
        (self.with_rules(rules), dropped)
    }

    /// This structure with its rules reading each column that `to` renames
    /// under its new name ([`crate::rules::rename`]): the rules of a table
    /// after a rename, which hold on the same cells. The rules are shared
    /// where none reads a renamed column.
    pub fn rename_rules(self, to: &dyn Fn(&str) -> Option<String>) -> TableMetadata {
        if self.rules.is_none() {
            return self;
        }
        let renamed: Vec<Option<RuleDef>> = self
            .rules()
            .iter()
            .map(|r| crate::rules::rename(r, to))
            .collect();
        if renamed.iter().all(Option::is_none) {
            return self;
        }
        let rules: Vec<RuleDef> = self
            .rules()
            .iter()
            .zip(renamed)
            .map(|(r, n)| n.unwrap_or_else(|| r.clone()))
            .collect();
        self.with_rules(rules)
    }

    /// The metadata of the columns at `positions`, in that order: the
    /// structure of a select, a drop, or a reorder. The result shares the
    /// list of types where it keeps every type, and renumbers its index
    /// otherwise; the order of the types stays that of their bytes. Each
    /// position is less than [`TableMetadata::len`]. No column is marked `unique`
    /// ([`TableMetadata::keep_unique`]).
    pub fn gather(&self, positions: &[usize]) -> TableMetadata {
        self.compose(positions.iter().map(|&p| Part::At(p)).collect())
    }

    /// The metadata of the columns `parts`, in that order, each a column of
    /// this structure or one of its own: the structure of a table made from
    /// this one, such as by a select, a rename, or a computed column. Where
    /// no part of its own stores a type, the result takes the types of the
    /// columns it keeps from this structure without a copy, as
    /// [`TableMetadata::gather`] does; otherwise the builder makes it. The
    /// result shares the rules of this structure, of which the caller keeps
    /// those whose columns the result holds ([`TableMetadata::keep_rules`]).
    /// Each position is less than [`TableMetadata::len`]. No column is marked `unique`
    /// ([`TableMetadata::keep_unique`]).
    pub fn compose(&self, parts: Vec<Part>) -> TableMetadata {
        let typed = parts.iter().any(|p| match p {
            Part::New(c) => c.ty.as_ref().is_some_and(|t| !is_default(t)),
            Part::At(_) => false,
        });
        if typed {
            let mut b = TableMetadata::builder(parts.len());
            for p in parts {
                match p {
                    Part::At(i) => b.push(
                        self.stored_type(i).cloned(),
                        self.facts(i).cloned().unwrap_or_default(),
                    ),
                    Part::New(c) => {
                        let OwnColumn { ty, facts } = *c;
                        b.push(ty, facts)
                    }
                }
            }
            return TableMetadata {
                rules: self.rules.clone(),
                ..b.finish()
            };
        }
        let entries: Vec<u32> = parts
            .iter()
            .map(|p| match p {
                Part::At(i) => self.index.get(*i),
                Part::New(..) => 0,
            })
            .collect();
        let mut used = vec![false; self.types.len()];
        for &e in &entries {
            if e > 0 {
                used[e as usize - 1] = true;
            }
        }
        let (types, entries) = if used.iter().all(|&u| u) {
            (Arc::clone(&self.types), entries)
        } else {
            let mut renumbered = vec![0u32; self.types.len()];
            let mut kept = Vec::new();
            for (k, ty) in self.types.iter().enumerate() {
                if used[k] {
                    kept.push(ty.clone());
                    renumbered[k] = kept.len() as u32;
                }
            }
            let entries = entries
                .into_iter()
                .map(|e| {
                    if e == 0 {
                        0
                    } else {
                        renumbered[e as usize - 1]
                    }
                })
                .collect();
            (Arc::from(kept), entries)
        };
        // The marks are gathered in the one pass over the parts, and take no
        // byte until a column is sensitive.
        let mut marks = Vec::new();
        let gathered: Vec<Option<Box<ColumnFacts>>> = parts
            .into_iter()
            .enumerate()
            .map(|(i, p)| {
                let mark = self.mark_of(&p);
                if mark != 0 {
                    marks.resize(entries.len(), 0);
                    marks[i] = mark;
                }
                match p {
                    Part::At(i) => self.facts.get(i).cloned().flatten(),
                    Part::New(c) => boxed(c.facts),
                }
            })
            .collect();
        let facts: Box<[Option<Box<ColumnFacts>>]> = if gathered.iter().all(Option::is_none) {
            Box::new([])
        } else {
            gathered.into()
        };
        TableMetadata {
            len: entries.len(),
            index: Index::new(&entries, types.len()),
            types,
            facts,
            marks: marks.into(),
            rules: self.rules.clone(),
        }
    }

    /// The mark of the column that `part` gives, without `unique`.
    fn mark_of(&self, part: &Part) -> u8 {
        let sensitive = match part {
            Part::At(i) => self.is_sensitive(*i),
            Part::New(c) => c.facts.sensitive,
        };
        mark(sensitive, false)
    }

    /// A new structure: the metadata of the columns of this structure, in
    /// their order, followed by the columns `added`, as a table holds them
    /// that adds columns after those of this one; this structure is
    /// unchanged. It is equal to [`TableMetadata::compose`] of each column of
    /// this structure and then `added`, and reads the parts `added` alone:
    /// where each part of its own stores no type or a type equal to one that
    /// this structure stores, the result shares the list of types and copies
    /// the index; a type that this structure does not store joins the types
    /// in the order of their bytes, and the index is written again in the
    /// width of their number, its entries renumbered. Past eight such types
    /// (`NEW_TYPES`), the result is composed: each new type is compared by
    /// value with the stored types and the new types before it, a scan that
    /// the limit bounds, and the builder interns more by their bytes. The result shares the rules of this
    /// structure. Each position of a [`Part::At`] is less than
    /// [`TableMetadata::len`]. No column is marked `unique`
    /// ([`TableMetadata::keep_unique`]).
    #[must_use]
    pub fn extend(&self, added: Vec<Part>) -> TableMetadata {
        let own = |p: &Part| match p {
            Part::New(c) => c.ty.clone().filter(|t| !is_default(t)),
            Part::At(_) => None,
        };
        // Each type of its own that this structure does not store, once by
        // value, in the order of the columns.
        let mut fresh: Vec<FieldType> = Vec::new();
        for t in added.iter().filter_map(own) {
            if fresh.len() > NEW_TYPES {
                break;
            }
            if !self.types.contains(&t) && !fresh.contains(&t) {
                fresh.push(t);
            }
        }
        if fresh.len() > NEW_TYPES {
            return self.compose((0..self.len).map(Part::At).chain(added).collect());
        }
        // The types, and each one's entry among them (`rank`, the stored
        // types first): every type in the order of its bytes, a type that
        // encodes as an earlier one taking that one's entry, as the builder
        // merges them.
        let n = self.types.len();
        let (types, rank) = if fresh.is_empty() {
            (Arc::clone(&self.types), None)
        } else {
            let all: Vec<&FieldType> = self.types.iter().chain(&fresh).collect();
            let bytes: Vec<Vec<u8>> = all.iter().map(|t| crate::record::type_bytes(t)).collect();
            let mut order: Vec<usize> = (0..all.len()).collect();
            order.sort_by(|&a, &b| bytes[a].cmp(&bytes[b]));
            let mut rank = vec![0u32; all.len()];
            let mut types = Vec::new();
            for (p, &k) in order.iter().enumerate() {
                if p > 0 && bytes[order[p - 1]] == bytes[k] {
                    rank[k] = rank[order[p - 1]];
                } else {
                    types.push(all[k].clone());
                    rank[k] = types.len() as u32;
                }
            }
            (stored_types(types), Some(rank))
        };
        let entry = |k: usize| rank.as_ref().map_or(k as u32 + 1, |r| r[k]);
        let more: Vec<u32> = added
            .iter()
            .map(|p| match (p, own(p)) {
                (Part::At(i), _) => match self.index.get(*i) {
                    0 => 0,
                    e => entry(e as usize - 1),
                },
                (_, None) => 0,
                (_, Some(t)) => {
                    entry(self.types.iter().position(|s| *s == t).unwrap_or_else(|| {
                        n + fresh
                            .iter()
                            .position(|f| *f == t)
                            .expect("a type of its own is stored or fresh")
                    }))
                }
            })
            .collect();
        // The entries of this structure keep their numbers where every stored
        // type keeps its place.
        let old = rank
            .as_deref()
            .map(|r| &r[..n])
            .filter(|r| r.iter().enumerate().any(|(k, &e)| e != k as u32 + 1));
        let index = self.index.extend(self.len, old, &more, types.len());
        let unmarked = self.marks.is_empty() && added.iter().all(|p| self.mark_of(p) == 0);
        let marks = match unmarked {
            true => Box::default(),
            false => marks(
                (0..self.len)
                    .map(|i| mark(self.is_sensitive(i), false))
                    .chain(added.iter().map(|p| self.mark_of(p))),
            ),
        };
        let tail: Vec<Option<Box<ColumnFacts>>> = added
            .into_iter()
            .map(|p| match p {
                Part::At(i) => self.facts.get(i).cloned().flatten(),
                Part::New(c) => boxed(c.facts),
            })
            .collect();
        // The facts are none, or one entry for each column.
        let facts = if self.facts.is_empty() && tail.iter().all(Option::is_none) {
            Box::new([]) as Box<[_]>
        } else {
            let mut all = if self.facts.is_empty() {
                vec![None; self.len]
            } else {
                self.facts.to_vec()
            };
            all.extend(tail);
            all.into()
        };
        TableMetadata {
            len: self.len + more.len(),
            types,
            index,
            facts,
            marks,
            rules: self.rules.clone(),
        }
    }

    /// This structure with the facts that `f` gives each column from its
    /// position and its facts; the types and the rules are shared, and the marks
    /// `unique` are kept, since the cells are. A column of empty facts has none.
    pub fn map_facts(
        &self,
        mut f: impl FnMut(usize, Option<&ColumnFacts>) -> ColumnFacts,
    ) -> TableMetadata {
        let mut marked = Vec::with_capacity(self.len);
        let each: Vec<Option<Box<ColumnFacts>>> = (0..self.len)
            .map(|i| {
                let g = f(i, self.facts(i));
                marked.push(mark(g.sensitive, self.is_unique(i)));
                boxed(g)
            })
            .collect();
        TableMetadata {
            len: self.len,
            types: Arc::clone(&self.types),
            index: self.index.clone(),
            facts: if each.iter().all(Option::is_none) {
                Box::new([])
            } else {
                each.into()
            },
            marks: marks(marked),
            rules: self.rules.clone(),
        }
    }

    /// The metadata of the parts that a record holds, or what is wrong with
    /// them: `types` in strictly increasing order of their encoded bytes
    /// `keys`, each a column type that its checks admit
    /// ([`crate::ir::check_column_type`]) and each the type of some column;
    /// `entries` empty where `types` is, and otherwise one for each column,
    /// at most the number of types; `facts` at positions in increasing order,
    /// each below `len`, with whether the column is unique, and with at least
    /// one fact or that mark; `rules` a set of rules
    /// that [`crate::ir::rule_set`] admits, none inherited from a type.
    pub fn from_parts(
        len: usize,
        types: Vec<FieldType>,
        keys: &[&[u8]],
        entries: &[u32],
        facts: Vec<(usize, ColumnFacts, bool)>,
        rules: Vec<RuleDef>,
    ) -> Result<TableMetadata, String> {
        if keys.windows(2).any(|w| w[0] >= w[1]) {
            return Err("its column types are not distinct and in the order of their bytes".into());
        }
        for (k, ty) in types.iter().enumerate() {
            if let Some(e) = crate::ir::check_column_type(ty).first() {
                return Err(format!(
                    "the column type at index {k}, from 0, fails its check: {}",
                    e.message_in(&crate::problem::Neutral)
                ));
            }
        }
        if types.is_empty() != entries.is_empty() || (!entries.is_empty() && entries.len() != len) {
            return Err("its index does not give one entry for each column".into());
        }
        let mut used = vec![false; types.len()];
        for &e in entries {
            match e as usize {
                0 => {}
                k if k <= types.len() => used[k - 1] = true,
                k => return Err(format!("an entry of its index, {k}, names no column type")),
            }
        }
        if let Some(k) = used.iter().position(|&u| !u) {
            return Err(format!(
                "the column type at index {k}, from 0, is the type of no column"
            ));
        }
        let mut by_column: Vec<Option<Box<ColumnFacts>>> = Vec::new();
        let mut marked = Vec::new();
        if !facts.is_empty() {
            if facts.iter().any(|(_, f, _)| f.has_texts()) {
                by_column = vec![None; len];
            }
            marked = vec![0; len];
            let mut last: Option<usize> = None;
            for (p, f, unique) in facts {
                if p >= len || last.is_some_and(|l| p <= l) {
                    return Err("its facts are not at increasing positions of its columns".into());
                }
                if f.is_empty() && !unique {
                    return Err(format!(
                        "the facts of the column at index {p}, from 0, are none"
                    ));
                }
                last = Some(p);
                marked[p] = mark(f.sensitive, unique);
                if f.has_texts() {
                    by_column[p] = Some(Box::new(f));
                }
            }
        }
        if let Some((k, e)) = crate::ir::rule_set(&rules, "").first() {
            return Err(format!(
                "the rule at index {k}, from 0, fails its check: {}",
                e.message_in(&crate::problem::Neutral)
            ));
        }
        if let Some(k) = rules.iter().position(|r| r.inherited_from.is_some()) {
            return Err(format!(
                "rule {} names a type that it is inherited from",
                k + 1
            ));
        }
        Ok(TableMetadata {
            len,
            index: Index::new(entries, types.len()),
            types: stored_types(types),
            facts: by_column.into(),
            marks: marks(marked),
            rules: own_rules(rules),
        })
    }
}

/// The builder of a table's metadata, the one way a structure is made from
/// columns: each column's type and facts, given in order.
#[derive(Debug)]
pub struct Builder {
    /// Each column's stored type, `None` for its default.
    stored: Vec<Option<FieldType>>,
    /// Each column's facts, filled once a column has any.
    facts: Vec<Option<Box<ColumnFacts>>>,
    /// Whether each column is sensitive, filled once one is.
    marks: Vec<bool>,
}

impl Builder {
    /// Adds the next column: its type `ty`, `None` for the default of its
    /// kind. A type equal to the default of its kind
    /// ([`ColumnKind::default_type`]) is that default and is not stored. Its
    /// facts, `facts`, stored where it has any.
    pub fn push(&mut self, ty: Option<FieldType>, facts: ColumnFacts) {
        let i = self.stored.len();
        self.stored.push(ty.filter(|t| !is_default(t)));
        if facts.sensitive {
            self.marks.resize(i, false);
            self.marks.push(true);
        }
        if facts.has_texts() {
            self.facts.resize(i, None);
            self.facts.push(Some(Box::new(facts)));
        }
    }

    /// Adds the next column, of the type `ty` given for cells of the kind
    /// `held`, as [`Builder::push`] does, except that a type of another kind
    /// than the cells is stored as given, the default of its kind included: a
    /// column that stores no type has the default of its cells' own kind, for
    /// which neither the check refuses the cells nor the host converts them.
    /// Once the cells are converted, [`TableMetadata::without_defaults`]
    /// leaves such a type out.
    pub fn push_given(&mut self, ty: FieldType, held: Option<ColumnKind>, facts: ColumnFacts) {
        let differs = held.zip(ColumnKind::of(&ty)).is_some_and(|(h, k)| h != k);
        if differs {
            let i = self.stored.len();
            self.push(None, facts);
            self.stored[i] = Some(ty);
        } else {
            self.push(Some(ty), facts);
        }
    }

    /// The metadata of the columns added, the distinct types in the order of
    /// their encoded bytes.
    pub fn finish(self) -> TableMetadata {
        let len = self.stored.len();
        // Each distinct type once. A type equal to the previous stored one,
        // or by value to one of up to `SMALL` distinct types, takes its entry
        // without an encoding; past `SMALL` distinct types, each type is
        // encoded once and found by its bytes. The bytes order the types and
        // merge those that encode alike, so that a structure of one distinct
        // type encodes none.
        let mut distinct: Vec<(Option<Vec<u8>>, FieldType)> = Vec::new();
        let mut seen: HashMap<Vec<u8>, u32> = HashMap::new();
        let mut provisional = vec![0u32; len];
        let mut last: Option<u32> = None;
        for (i, ty) in self.stored.into_iter().enumerate() {
            let Some(ty) = ty else { continue };
            let by_value = last
                .filter(|&id| distinct[id as usize - 1].1 == ty)
                .or_else(|| {
                    (distinct.len() <= SMALL)
                        .then(|| distinct.iter().position(|(_, d)| *d == ty))
                        .flatten()
                        .map(|k| k as u32 + 1)
                });
            let id = match by_value {
                Some(id) => id,
                None if distinct.len() < SMALL => {
                    distinct.push((None, ty));
                    distinct.len() as u32
                }
                None => {
                    for (k, (bytes, t)) in distinct.iter_mut().enumerate() {
                        if bytes.is_none() {
                            let b = crate::record::type_bytes(t);
                            seen.entry(b.clone()).or_insert(k as u32 + 1);
                            *bytes = Some(b);
                        }
                    }
                    let bytes = crate::record::type_bytes(&ty);
                    match seen.get(&bytes) {
                        Some(&id) => id,
                        None => {
                            let id = distinct.len() as u32 + 1;
                            seen.insert(bytes.clone(), id);
                            distinct.push((Some(bytes), ty));
                            id
                        }
                    }
                }
            };
            provisional[i] = id;
            last = Some(id);
        }
        // Two or more types: each encoded, and those of the first `SMALL`,
        // which no bytes compared, merged into the first that encodes alike.
        let mut same = (1..=distinct.len() as u32).collect::<Vec<u32>>();
        if distinct.len() > 1 {
            for (bytes, t) in distinct.iter_mut() {
                if bytes.is_none() {
                    *bytes = Some(crate::record::type_bytes(t));
                }
            }
            for k in 1..distinct.len().min(SMALL) {
                if let Some(first) = (0..k).find(|&f| distinct[f].0 == distinct[k].0) {
                    same[k] = same[first];
                }
            }
        }
        let kept: Vec<usize> = (0..distinct.len())
            .filter(|&k| same[k] == k as u32 + 1)
            .collect();
        let mut order = kept.clone();
        order.sort_by(|&a, &b| distinct[a].0.cmp(&distinct[b].0));
        let mut final_id = vec![0u32; distinct.len()];
        for (rank, &k) in order.iter().enumerate() {
            final_id[k] = rank as u32 + 1;
        }
        for k in 0..distinct.len() {
            final_id[k] = final_id[same[k] as usize - 1];
        }
        let entries: Vec<u32> = provisional
            .into_iter()
            .map(|p| if p == 0 { 0 } else { final_id[p as usize - 1] })
            .collect();
        let mut slots: Vec<Option<FieldType>> =
            distinct.into_iter().map(|(_, t)| Some(t)).collect();
        let types: Vec<FieldType> = order
            .iter()
            .map(|&k| slots[k].take().expect("each type once"))
            .collect();
        let mut facts = self.facts;
        if !facts.is_empty() {
            facts.resize(len, None);
        }
        let mut marked = self.marks;
        if !marked.is_empty() {
            marked.resize(len, false);
        }
        TableMetadata {
            len,
            index: Index::new(&entries, types.len()),
            types: stored_types(types),
            facts: facts.into(),
            marks: marks(marked.into_iter().map(|s| mark(s, false))),
            rules: None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::DoubleType;

    fn double(min: f64) -> FieldType {
        FieldType::Double(DoubleType {
            lower: Some(crate::ir::Bound {
                value: min,
                exclusive: false,
            }),
            ..Default::default()
        })
    }

    fn factor(levels: &[&str], ordered: bool) -> FieldType {
        FieldType::Factor {
            levels: levels.iter().map(|&l| l.into()).collect(),
            ordered,
        }
    }

    fn unit(u: &str) -> ColumnFacts {
        ColumnFacts {
            unit: Some(u.to_string()),
            ..Default::default()
        }
    }

    /// The metadata of `marked.len()` columns, column `i` sensitive where `marked[i]`.
    fn with_marks(marked: &[bool]) -> TableMetadata {
        let mut b = TableMetadata::builder(marked.len());
        for &sensitive in marked {
            b.push(
                None,
                ColumnFacts {
                    sensitive,
                    ..Default::default()
                },
            );
        }
        b.finish()
    }

    fn marked(m: &TableMetadata) -> Vec<bool> {
        (0..m.len()).map(|i| m.is_sensitive(i)).collect()
    }

    /// A column that has the mark alone takes a byte and no box, and columns without a
    /// mark take no byte, however they are made: two equal tables have one form.
    #[test]
    fn a_mark_takes_a_byte_a_column() {
        let every = with_marks(&[true; 5_000]);
        assert_eq!((every.facts.len(), every.marks.len()), (0, 5_000));
        assert_eq!(every.facts(4_999), Some(&ColumnFacts::SENSITIVE));
        assert!(every.has_sensitive() && !every.has_texts() && !every.stores_nothing());
        let one = with_marks(&[false, true, false]);
        for none in [
            one.gather(&[0, 2]),
            one.compose(vec![Part::At(2), Part::new(None, ColumnFacts::default())]),
            one.map_facts(|_, _| ColumnFacts::default()),
        ] {
            assert_eq!(none, TableMetadata::empty(none.len()));
            assert!(none.stores_nothing());
        }
    }

    /// Each structure made from another one carries the marks to the columns' new
    /// places, beside facts that are texts and beside types.
    #[test]
    fn a_mark_follows_its_column() {
        let one = with_marks(&[false, true, false]);
        let hidden = |facts: ColumnFacts| ColumnFacts {
            sensitive: true,
            ..facts
        };
        assert_eq!(marked(&one.gather(&[1, 0, 1])), [true, false, true]);
        for ty in [None, Some(double(0.0))] {
            let new = || Part::new(ty.clone(), hidden(unit("mg")));
            let made = one.compose(vec![new(), Part::At(0), Part::At(1)]);
            assert_eq!(marked(&made), [true, false, true]);
            assert_eq!(made.facts(0), Some(&hidden(unit("mg"))));
            let made = one.extend(vec![Part::At(1), Part::At(0), new()]);
            assert_eq!(marked(&made), [false, true, false, true, false, true]);
            assert_eq!(made.facts(5), Some(&hidden(unit("mg"))));
            let plain = TableMetadata::empty(2).extend(vec![new()]);
            assert_eq!(marked(&plain), [false, false, true]);
        }
        let shown = one.map_facts(|i, f| match i {
            1 => ColumnFacts::default(),
            _ => hidden(f.cloned().unwrap_or_default()),
        });
        assert_eq!(marked(&shown), [true, false, true]);
    }

    /// The mark `unique` shares the byte of `sensitive`. A structure made from another
    /// has it where the caller carries it alone, and a change of the facts keeps it.
    #[test]
    fn the_mark_unique_passes_where_the_caller_carries_it_alone() {
        let one = with_marks(&[false, true, false]).with_unique(|i| i > 0);
        let unique = |m: &TableMetadata| (0..m.len()).map(|i| m.is_unique(i)).collect::<Vec<_>>();
        assert_eq!(&one.marks[..], [0, SENSITIVE | UNIQUE, UNIQUE]);
        assert!(one.has_unique() && !one.stores_nothing());
        let new = |ty| Part::new(ty, ColumnFacts::default());
        for made in [
            one.gather(&[2, 1]),
            one.compose(vec![Part::At(1), new(None)]),
            one.compose(vec![Part::At(1), new(Some(double(0.0)))]),
            one.extend(vec![Part::At(1)]),
        ] {
            assert!(!made.has_unique());
        }
        // A column that the call makes has no mark, and the other marks stay.
        let from = [Some(2), None, Some(1)];
        let made = one.compose(vec![Part::At(2), new(None), Part::At(1)]);
        let kept = made.keep_unique(&one, |i| from[i], Distinct::RowsOnce);
        assert_eq!(unique(&kept), [true, false, true]);
        assert_eq!(marked(&kept), [false, false, true]);
        let facts = one.map_facts(|_, _| unit("mg"));
        assert_eq!(unique(&facts), [false, true, true]);
        assert_eq!(marked(&facts), [false; 3]);
        // Without a mark, the structure has its one form.
        assert_eq!(
            one.with_unique(|_| false),
            with_marks(&[false, true, false])
        );
        let none = TableMetadata::empty(2).with_unique(|_| false);
        assert!(none.marks.is_empty());
    }

    #[test]
    fn the_rules_of_two_tables_make_one_valid_set() {
        let rule = |id: Option<&str>, column: &str, description: Option<&str>| RuleDef {
            id: id.map(|s| Name::new(s).unwrap()),
            invariant: serde_json::from_value(serde_json::json!({">": [{"val": [column]}, 0]}))
                .unwrap(),
            when: None,
            description: description.map(str::to_string),
            inherited_from: None,
        };
        let declared = [rule(Some("A"), "a", None), rule(None, "b", None)];
        let mut own = vec![rule(Some("B"), "b", None), rule(Some("A_2"), "c", None)];
        let added = vec![
            rule(Some("A"), "a", None),             // a rule of the type
            rule(None, "b", Some("b is positive")), // the same condition
            rule(Some("B"), "b", Some("other")),    // one ID, another description
            rule(None, "d", None),
        ];
        let name = |s: &str| Name::new(s).unwrap();
        assert_eq!(
            merge_rules(&declared, &mut own, added),
            [
                Merged::Equal(0),
                Merged::SameCondition(1),
                Merged::Renumbered(name("B_2")),
                Merged::Held,
            ]
        );
        assert_eq!(own.len(), 4);
        // `A_2` is an own rule, so the next `A` is `A_3`; the one after it
        // follows that.
        for to in ["A_3", "A_4"] {
            let column = to.to_lowercase();
            let out = merge_rules(&declared, &mut own, vec![rule(Some("A"), &column, None)]);
            assert_eq!(out, [Merged::Renumbered(name(to))]);
        }
        assert!(distinct_rules(&declared, &own));
        own.push(rule(Some("A"), "z", None));
        assert!(!distinct_rules(&declared, &own));
        // The rules of a table beside one without rules are held as they are.
        let mut own = Vec::new();
        let out = merge_rules(&[], &mut own, vec![rule(Some("A"), "a", None)]);
        assert_eq!((out, own.len()), (vec![Merged::Held], 1));
    }

    #[test]
    fn a_values_rules_are_its_types_then_its_own() {
        let rule = |j: serde_json::Value| -> RuleDef { serde_json::from_value(j).expect("a rule") };
        let positive =
            rule(serde_json::json!({"id": "POSITIVE", "invariant": {">": [{"val": ["a"]}, 0]}}));
        let small = rule(serde_json::json!({"invariant": {"<": [{"val": ["a"]}, 9]}}));
        let mut inherited = positive.clone();
        inherited.inherited_from = Some(Box::new(
            crate::name::QualifiedName::parse("pkg::Base").expect("a name"),
        ));
        let def = |rules: Vec<RuleDef>| TableDef {
            name: crate::name::Name::new("T").expect("a name"),
            description: String::new(),
            version: 1,
            columns: Vec::new(),
            open: false,
            rules,
            extensions: Default::default(),
        };
        let own = TableMetadata::empty(1).with_rules(vec![small.clone(), positive.clone()]);
        // The type's rules come first, without their marks; an own rule among
        // them is not repeated.
        assert_eq!(
            own.rules_with_type(&def(vec![inherited])),
            vec![positive.clone(), small.clone()]
        );
        // A type without rules gives the own rules, and no rules give none.
        assert_eq!(
            own.rules_with_type(&def(Vec::new())),
            vec![small, positive.clone()]
        );
        assert_eq!(
            TableMetadata::empty(1).rules_with_type(&def(vec![positive.clone()])),
            vec![positive]
        );
        assert!(
            TableMetadata::empty(1)
                .rules_with_type(&def(Vec::new()))
                .is_empty()
        );
    }

    #[test]
    fn a_raven_keeps_the_rules_whose_columns_it_has() {
        let rule = |j: serde_json::Value| -> RuleDef { serde_json::from_value(j).expect("a rule") };
        let lean = rule(serde_json::json!(
            {"id": "LEAN", "invariant": {"<": [{"val": ["weight"]}, {"val": ["height"]}]}}
        ));
        let light = rule(serde_json::json!({"invariant": {"<": [{"val": ["weight"]}, 300]}}));
        let def = TableDef {
            name: crate::name::Name::new("T").expect("a name"),
            description: String::new(),
            version: 1,
            columns: Vec::new(),
            open: false,
            rules: vec![lean.clone()],
            extensions: Default::default(),
        };
        let value = TableMetadata::empty(1).with_rules(vec![light.clone()]);
        // Without `height`, the rule of the type that reads it is left, at its
        // position among the rules that the value satisfies.
        let r = raven_rules(value.clone(), &value, &def, |n| n == "weight");
        assert_eq!(r.rules, vec![lean.clone(), light.clone()]);
        assert_eq!(r.meta.rules(), std::slice::from_ref(&light));
        assert_eq!(r.dropped, vec![(0, vec!["height".to_string()])]);
        // With both columns, the raven keeps every rule.
        let r = raven_rules(value.clone(), &value, &def, |_| true);
        assert_eq!(r.meta.rules(), [lean, light]);
        assert!(r.dropped.is_empty());
    }

    #[test]
    fn a_select_reads_the_names_kept_where_a_declaration_a_fact_or_a_rule_reads_them() {
        let names = ["a", "b", "c", "d"];
        let reads = std::cell::Cell::new(0);
        let name_at = |i: usize| {
            reads.set(reads.get() + 1);
            Cow::Borrowed(names[i])
        };
        let table = |columns: Vec<crate::ir::ColumnDef>, rules: Vec<RuleDef>| TableDef {
            name: Name::new("T").expect("a name"),
            description: String::new(),
            version: 1,
            columns,
            open: true,
            rules,
            extensions: Default::default(),
        };
        let column = |n: &str| crate::ir::ColumnDef {
            required: true,
            ..crate::ir::ColumnDef::new(crate::ir::FieldDef::new(
                Name::new(n).expect("a name"),
                double(0.0),
            ))
        };
        let rule: RuleDef =
            serde_json::from_value(serde_json::json!({"invariant": {"<": [{"val": ["a"]}, 9]}}))
                .expect("a rule");
        let plain = table(Vec::new(), Vec::new());
        let mut b = TableMetadata::builder(4);
        for t in [None, Some(double(1.0)), None, Some(double(2.0))] {
            b.push(t, ColumnFacts::default());
        }
        let stored = b.finish();
        let mut b = TableMetadata::builder(4);
        for k in 0..4 {
            b.push(
                None,
                if k == 3 {
                    unit("kg")
                } else {
                    ColumnFacts::default()
                },
            );
        }
        let facts = b.finish();
        let ruled = TableMetadata::empty(4).with_rules(vec![rule.clone()]);
        let at = [3, 1];
        let kept: Vec<Cow<'_, str>> = at.iter().map(|&i| Cow::Borrowed(names[i])).collect();
        // A table that declares no column, with stored types and without facts
        // or rules of its own, reads no name, whatever the raven declares, and
        // gives what the reading path gives: the same metadata, rules, and
        // rules dropped where the type holds a rule and no column, whose rules
        // neither path reads.
        let unread = [
            (plain.clone(), plain.clone()),
            (plain.clone(), table(vec![column("b")], Vec::new())),
            (table(Vec::new(), vec![rule]), plain.clone()),
        ];
        for (def, raven) in unread {
            reads.set(0);
            let s = select(&def, &raven, &name_at, &stored, &at);
            let r = selected(&def, &raven, &kept, &stored, &at, false);
            assert_eq!(reads.get(), 0);
            assert_eq!(
                (s.keeps_type, s.order, s.meta, s.rules, s.dropped),
                (r.keeps_type, r.order, r.meta, r.rules, r.dropped)
            );
        }
        // A declared column, a fact, or a rule reads each name kept once.
        let cases = [
            (table(vec![column("d")], Vec::new()), &stored),
            (table(vec![column("a")], Vec::new()), &stored),
            (plain.clone(), &facts),
            (plain.clone(), &ruled),
        ];
        for (def, meta) in cases {
            reads.set(0);
            select(&def, &plain, &name_at, meta, &at);
            assert_eq!(reads.get(), at.len());
        }
    }

    #[test]
    fn a_type_equal_to_the_default_is_not_stored() {
        let r_double = ColumnKind::Double.default_type().unwrap();
        let mut b = TableMetadata::builder(3);
        b.push(Some(r_double.clone()), ColumnFacts::default());
        b.push(None, ColumnFacts::default());
        b.push(Some(double(0.0)), ColumnFacts::default());
        let m = b.finish();
        assert_eq!(m.len(), 3);
        assert_eq!(m.stored_type(0), None);
        assert_eq!(m.stored_type(1), None);
        assert_eq!(m.stored_type(2), Some(&double(0.0)));
        assert_eq!(m.types().len(), 1);
        assert!(!m.has_texts());
        // A declaration of R's own types gives the structure of none.
        let mut b = TableMetadata::builder(2);
        b.push(Some(r_double.clone()), ColumnFacts::default());
        b.push(None, ColumnFacts::default());
        assert_eq!(b.finish(), TableMetadata::empty(2));
    }

    #[test]
    fn the_types_are_distinct_and_in_the_order_of_their_bytes() {
        let types = [
            factor(&["b", "a"], false),
            double(1.0),
            factor(&["b", "a"], false),
            factor(&["a", "b"], true),
        ];
        let mut b = TableMetadata::builder(types.len());
        for t in &types {
            b.push(Some(t.clone()), ColumnFacts::default());
        }
        let m = b.finish();
        assert_eq!(m.types().len(), 3);
        let keys: Vec<Vec<u8>> = m.types().iter().map(crate::record::type_bytes).collect();
        assert!(keys.windows(2).all(|w| w[0] < w[1]));
        for (i, t) in types.iter().enumerate() {
            assert_eq!(m.stored_type(i), Some(t));
        }
        assert_eq!(m.entry(0), m.entry(2));
        // The order of the columns does not change the list of types.
        let mut b = TableMetadata::builder(types.len());
        for t in types.iter().rev() {
            b.push(Some(t.clone()), ColumnFacts::default());
        }
        assert_eq!(b.finish().types(), m.types());
    }

    #[test]
    fn past_the_types_compared_by_value_the_types_stay_distinct_and_in_order() {
        // 20 distinct types, more than `SMALL`, each pushed twice: the first
        // of each early, among those compared by value, and again past them.
        let distinct: Vec<FieldType> = (0..20).map(|i| double(f64::from(19 - i))).collect();
        let pushed: Vec<FieldType> = distinct
            .iter()
            .chain(distinct.iter().rev())
            .cloned()
            .collect();
        let built = |order: &[FieldType]| {
            let mut b = TableMetadata::builder(order.len());
            for t in order {
                b.push(Some(t.clone()), ColumnFacts::default());
            }
            b.finish()
        };
        let m = built(&pushed);
        assert_eq!(m.types().len(), 20);
        let keys: Vec<Vec<u8>> = m.types().iter().map(crate::record::type_bytes).collect();
        assert!(keys.windows(2).all(|w| w[0] < w[1]));
        for (i, t) in pushed.iter().enumerate() {
            assert_eq!(m.stored_type(i), Some(t));
        }
        let reversed: Vec<FieldType> = pushed.iter().rev().cloned().collect();
        assert_eq!(built(&reversed).types(), m.types());
        // One distinct type, stored once.
        let one = built(&[double(1.0), double(1.0)]);
        assert_eq!(one.types(), &[double(1.0)]);
        assert_eq!(one.entry(0), one.entry(1));
    }

    #[test]
    fn the_index_takes_the_narrowest_width() {
        assert_eq!(width(0), 0);
        assert_eq!(width(1), 1);
        assert_eq!(width(255), 1);
        assert_eq!(width(256), 2);
        assert_eq!(width(65_535), 2);
        assert_eq!(width(65_536), 4);
        let mut b = TableMetadata::builder(300);
        for i in 0..300 {
            b.push(Some(double(f64::from(i))), ColumnFacts::default());
        }
        let m = b.finish();
        assert!(matches!(m.index, Index::U16(_)));
        for i in 0..300 {
            assert_eq!(m.stored_type(i), Some(&double(f64::from(i as u32))));
        }
    }

    #[test]
    fn facts_are_found_by_position() {
        let mut b = TableMetadata::builder(4);
        b.push(None, ColumnFacts::default());
        b.push(None, unit("mmHg"));
        b.push(None, ColumnFacts::default());
        b.push(None, ColumnFacts::default());
        let m = b.finish();
        assert_eq!(m.facts(0), None);
        assert_eq!(m.facts(1).and_then(|f| f.unit.as_deref()), Some("mmHg"));
        assert_eq!(m.facts(3), None);
        assert!(m.has_texts());
        assert!(!m.stores_nothing());
    }

    #[test]
    fn a_gather_keeps_the_columns_named_and_shares_the_types_it_keeps() {
        let mut b = TableMetadata::builder(4);
        b.push(Some(double(1.0)), ColumnFacts::default());
        b.push(Some(factor(&["x"], false)), unit("kg"));
        b.push(None, ColumnFacts::default());
        b.push(Some(double(1.0)), ColumnFacts::default());
        let m = b.finish();
        // A reorder of every column shares the list.
        let all = m.gather(&[3, 2, 1, 0]);
        assert!(Arc::ptr_eq(&all.types, &m.types));
        assert_eq!(all.stored_type(2), Some(&factor(&["x"], false)));
        assert_eq!(all.facts(2).and_then(|f| f.unit.as_deref()), Some("kg"));
        // A select that drops a type renumbers the index.
        let some = m.gather(&[2, 3]);
        assert_eq!(some.types(), &[double(1.0)]);
        assert_eq!(some.stored_type(0), None);
        assert_eq!(some.stored_type(1), Some(&double(1.0)));
        assert!(!some.has_texts());
        // Equal to the structure built from the same columns.
        let mut b = TableMetadata::builder(2);
        b.push(None, ColumnFacts::default());
        b.push(Some(double(1.0)), ColumnFacts::default());
        assert_eq!(some, b.finish());
        assert_eq!(m.gather(&[2]), TableMetadata::empty(1));
    }

    #[test]
    fn a_composition_keeps_the_columns_it_takes_and_adds_its_own() {
        let mut b = TableMetadata::builder(3);
        b.push(Some(factor(&["x", "y"], false)), unit("kg"));
        b.push(None, ColumnFacts::default());
        b.push(Some(double(1.0)), ColumnFacts::default());
        let m = b.finish();
        // Parts of their own that store no type share the list of types.
        let r_double = ColumnKind::Double.default_type();
        let c = m.compose(vec![
            Part::At(2),
            Part::new(r_double.clone(), unit("m")),
            Part::At(0),
        ]);
        assert!(Arc::ptr_eq(&c.types, &m.types));
        assert_eq!(c.stored_type(0), Some(&double(1.0)));
        assert_eq!(c.stored_type(1), None);
        assert_eq!(c.stored_type(2), Some(&factor(&["x", "y"], false)));
        assert_eq!(c.facts(1).and_then(|f| f.unit.as_deref()), Some("m"));
        assert_eq!(c.facts(2).and_then(|f| f.unit.as_deref()), Some("kg"));
        // A part of its own that stores a type gives the structure that the
        // builder makes of the same columns.
        let c = m.compose(vec![
            Part::new(Some(double(2.0)), ColumnFacts::default()),
            Part::At(0),
        ]);
        let mut b = TableMetadata::builder(2);
        b.push(Some(double(2.0)), ColumnFacts::default());
        b.push(Some(factor(&["x", "y"], false)), unit("kg"));
        assert_eq!(c, b.finish());
        // New facts for every column keep the types.
        let f = m.map_facts(|i, _| {
            if i == 1 {
                unit("s")
            } else {
                ColumnFacts::default()
            }
        });
        assert!(Arc::ptr_eq(&f.types, &m.types));
        assert_eq!(f.facts(0), None);
        assert_eq!(f.facts(1).and_then(|f| f.unit.as_deref()), Some("s"));
        assert!(!m.map_facts(|_, _| ColumnFacts::default()).has_texts());
    }

    #[test]
    fn an_extension_is_the_composition_of_every_column_and_the_added_ones() {
        let every = |m: &TableMetadata, added: &[Part]| {
            m.compose(
                (0..m.len())
                    .map(Part::At)
                    .chain(added.iter().cloned())
                    .collect(),
            )
        };
        let r_double = ColumnKind::Double.default_type();
        // Columns that store no type, of a structure that stores none.
        let m = TableMetadata::empty(3);
        let added = vec![
            Part::new(r_double.clone(), ColumnFacts::default()),
            Part::new(None, ColumnFacts::default()),
        ];
        let e = m.extend(added.clone());
        assert_eq!(e.len(), 5);
        assert_eq!(e, every(&m, &added));
        assert!(e.stores_nothing());
        // Facts, a type that the structure stores, and a column of its own.
        let mut b = TableMetadata::builder(3);
        b.push(Some(factor(&["x", "y"], false)), unit("kg"));
        b.push(None, ColumnFacts::default());
        b.push(Some(double(1.0)), ColumnFacts::default());
        let m = b.finish().with_rules(vec![RuleDef {
            id: Some(Name::new("R").unwrap()),
            invariant: crate::ir::Logic::Bool(true),
            when: None,
            description: None,
            inherited_from: None,
        }]);
        for added in [
            vec![Part::new(r_double.clone(), ColumnFacts::default())],
            vec![
                Part::new(Some(double(1.0)), unit("m")),
                Part::At(0),
                Part::new(None, ColumnFacts::default()),
            ],
            Vec::new(),
        ] {
            let e = m.extend(added.clone());
            assert!(Arc::ptr_eq(&e.types, &m.types));
            assert_eq!(e, every(&m, &added));
        }
        // Types that the structure does not store join its types in the order
        // of their bytes: before and after those it stores, the same type
        // twice, and past eight such types.
        for added in [
            vec![Part::new(Some(double(2.0)), ColumnFacts::default())],
            vec![
                Part::new(Some(factor(&["a"], true)), ColumnFacts::default()),
                Part::new(Some(double(-1.0)), unit("m")),
                Part::new(Some(double(-1.0)), ColumnFacts::default()),
                Part::At(2),
            ],
            (0..12)
                .map(|k| Part::new(Some(double(10.0 + k as f64)), ColumnFacts::default()))
                .collect(),
        ] {
            let e = m.extend(added.clone());
            assert_eq!(e, every(&m, &added));
        }
        // A type of its own in a structure that stores none, and an index past
        // 255 types.
        let added = vec![Part::new(Some(double(0.0)), ColumnFacts::default())];
        assert_eq!(
            TableMetadata::empty(4).extend(added.clone()),
            every(&TableMetadata::empty(4), &added)
        );
        let mut b = TableMetadata::builder(255);
        for k in 0..255 {
            b.push(Some(double(k as f64)), ColumnFacts::default());
        }
        let wide = b.finish();
        let added = vec![Part::new(Some(double(-5.0)), ColumnFacts::default())];
        let e = wide.extend(added.clone());
        assert_eq!(e.types().len(), 256);
        assert_eq!(e, every(&wide, &added));
        // Facts of the added columns alone.
        let m = TableMetadata::empty(2);
        let added = vec![Part::new(None, unit("s"))];
        let e = m.extend(added.clone());
        assert_eq!(e.facts(2).and_then(|f| f.unit.as_deref()), Some("s"));
        assert_eq!(e.facts(0), None);
        assert_eq!(e, every(&m, &added));
    }

    #[test]
    fn a_type_given_for_cells_of_another_kind_is_stored_as_given() {
        let r_logical = ColumnKind::Logical.default_type().unwrap();
        let r_double = ColumnKind::Double.default_type().unwrap();
        let mut b = TableMetadata::builder(4);
        // The default of the cells' own kind stores nothing, and that of
        // numbers in the other storage is kept until the cells are converted.
        b.push_given(
            r_double.clone(),
            Some(ColumnKind::Double),
            ColumnFacts::default(),
        );
        b.push_given(
            r_double.clone(),
            Some(ColumnKind::Integer),
            ColumnFacts::default(),
        );
        // The default of another kind is kept, for the check to refuse.
        b.push_given(
            r_logical.clone(),
            Some(ColumnKind::Double),
            ColumnFacts::default(),
        );
        b.push_given(
            ColumnKind::DateTime.default_type().unwrap(),
            Some(ColumnKind::CivilDatetime),
            ColumnFacts::default(),
        );
        let m = b.finish();
        assert_eq!(m.stored_type(0), None);
        assert_eq!(m.stored_type(1), Some(&r_double));
        assert_eq!(m.stored_type(2), Some(&r_logical));
        assert!(m.stored_type(3).is_some());
        assert_eq!(m.without_defaults(), TableMetadata::empty(4));
        let mut b = TableMetadata::builder(3);
        for ty in [double(0.0), r_double.clone(), double(-1.0)] {
            b.push_given(ty, Some(ColumnKind::Integer), ColumnFacts::default());
        }
        let mut same = TableMetadata::builder(3);
        for ty in [Some(double(0.0)), None, Some(double(-1.0))] {
            same.push(ty, ColumnFacts::default());
        }
        assert_eq!(b.finish().without_defaults(), same.finish());
        assert!(ColumnKind::Factor { ordered: true }.admits(ColumnKind::Factor { ordered: false }));
        assert!(!ColumnKind::Date.admits(ColumnKind::Double));
        assert!(ColumnKind::Factor { ordered: false }.admits(ColumnKind::Character));
        assert!(ColumnKind::Factor { ordered: true }.admits(ColumnKind::Character));
        assert!(!ColumnKind::Date.admits(ColumnKind::Character));
    }

    #[test]
    fn the_default_of_each_kind() {
        let opt = FieldType::of_option;
        assert_eq!(
            ColumnKind::DateTime.default_type(),
            Some(opt(FieldType::Posixct {
                zone: None,
                round_to_microsecond: false,
            }))
        );
        assert_eq!(ColumnKind::Factor { ordered: false }.default_type(), None);
        for k in [
            ColumnKind::Logical,
            ColumnKind::Integer,
            ColumnKind::Double,
            ColumnKind::Character,
            ColumnKind::Date,
            ColumnKind::DateTime,
        ] {
            assert_eq!(ColumnKind::of(&k.default_type().unwrap()), Some(k));
        }
        assert_eq!(
            ColumnKind::of(&factor(&["a"], true)),
            Some(ColumnKind::Factor { ordered: true })
        );
        assert_eq!(ColumnKind::of(&FieldType::Raw), None);
    }

    #[test]
    fn a_saved_column_states_its_factor_and_zone() {
        let f = factor(&["u", "v"], false);
        let unordered = ColumnKind::Factor { ordered: false };
        assert_eq!(
            saved_column_difference("f", Some(&f), Some(unordered), &["u", "v"], None),
            None
        );
        assert_eq!(
            saved_column_difference("f", Some(&f), Some(unordered), &["w", "v"], None).as_deref(),
            Some("column `f` has the level \"w\" at position 0, where its type has \"u\"")
        );
        // The parts of the difference, whose position a handler counts from 0.
        let parts = |levels: &[&str], withheld| {
            column_difference("f", Some(&f), Some(unordered), levels, None, withheld, 1)
                .map(|d| (d.expected.unwrap_or_default(), d.received))
        };
        assert_eq!(
            parts(&["u", "w"], false),
            Some((
                "the level \"v\"".to_string(),
                Received::element(Object::Text, "w", 1)
            ))
        );
        let (expected, received) = parts(&["u", "w"], true).unwrap();
        assert_eq!(expected, "a factor of 2 levels");
        assert_eq!(received.text.as_deref(), Some("a factor of 2 levels"));
        // A withheld column states no level, and the position as a host counts.
        let withheld = |levels: &[&str], base| {
            withheld_column_difference("f", Some(&f), Some(unordered), levels, None, base)
        };
        assert_eq!(withheld(&["u", "v"], 1), None);
        assert_eq!(
            withheld(&["u", "w"], 1).as_deref(),
            Some(
                "column `f` holds a factor of 2 levels, and its type is a factor of 2 levels; the first that differs is at position 2"
            )
        );
        assert_eq!(
            withheld(&["u"], 0).as_deref(),
            Some(
                "column `f` holds a factor of 1 level, and its type is a factor of 2 levels; the first that differs is at position 1"
            )
        );
        assert_eq!(
            saved_column_difference(
                "f",
                Some(&f),
                Some(ColumnKind::Factor { ordered: true }),
                &["u", "v"],
                None
            )
            .as_deref(),
            Some("column `f` holds an ordered factor vector, and its type is a factor")
        );
        assert_eq!(
            saved_column_difference("f", Some(&f), Some(ColumnKind::Integer), &[], None).as_deref(),
            Some("column `f` holds an integer vector, and its type is a factor")
        );
        let utc = FieldType::of_option(FieldType::Posixct {
            zone: Some("UTC".into()),
            round_to_microsecond: false,
        });
        assert_eq!(
            saved_column_difference(
                "t",
                Some(&utc),
                Some(ColumnKind::DateTime),
                &[],
                Some("UTC")
            ),
            None
        );
        assert_eq!(
            saved_column_difference("t", Some(&utc), Some(ColumnKind::DateTime), &[], None)
                .as_deref(),
            Some(
                "column `t` holds date-times whose zone is unset, and its type is a date-time in the zone \"UTC\""
            )
        );
        let open = FieldType::PosixctOpen {
            round_to_microsecond: false,
        };
        assert_eq!(
            saved_column_difference(
                "t",
                Some(&open),
                Some(ColumnKind::DateTime),
                &[],
                Some("EST")
            ),
            None
        );
        assert_eq!(
            saved_column_difference("f", None, Some(unordered), &["u"], None).as_deref(),
            Some("column `f` holds a factor vector, and the table stores no type for it")
        );
        assert_eq!(
            saved_column_difference("t", None, Some(ColumnKind::DateTime), &[], None),
            None
        );
        assert_eq!(
            saved_column_difference("t", None, Some(ColumnKind::DateTime), &[], Some("UTC"))
                .as_deref(),
            Some(
                "column `t` holds date-times in the zone \"UTC\", and its type is a date-time whose zone is unset"
            )
        );
        assert_eq!(
            saved_column_difference("f", Some(&f), None, &[], None).as_deref(),
            Some(
                "column `f` holds an object that is not a column vector, and its type is a factor"
            )
        );
        // A vector of numbers states its storage alone.
        assert_eq!(
            saved_column_difference(
                "a",
                Some(&double(0.0)),
                Some(ColumnKind::Integer),
                &[],
                None
            ),
            None
        );
        assert_eq!(
            saved_column_difference(
                "a",
                Some(&double(0.0)),
                Some(ColumnKind::DateTime),
                &[],
                None
            )
            .as_deref(),
            Some("column `a` holds a date-time vector, and its type is a double")
        );
    }
}
