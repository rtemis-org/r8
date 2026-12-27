//! A rename of the columns of a table value: new names for columns of `x`,
//! exchanged at once, with their facts and the rules that read them, the
//! rename of `r8rename()` and of `r8clean_names()`.
//!
//! [`rename()`] reads the names of `x` through the host's lookups, as
//! [`super::assign::assign()`] does, so that a call that renames a few
//! columns reads no other name, and a call of many names reads each once:
//! every check is linear in the columns and the names renamed. It checks the
//! call in a fixed order, each refusal a [`RenameRefusal`]: the number of new
//! names, each a column name, no name taken twice, no declared column renamed,
//! the unit and the mark `sensitive` of each column that takes a declared name, and the values of
//! those columns against the declarations and the type's rules that read
//! them. The result, [`Renamed`], states the order of the result's columns
//! where it moves one and the result's metadata.
//!
//! [`clean_names()`] cleans the names of a table's columns
//! ([`crate::name::clean::cleaning()`]) and renames each column whose name
//! changes by one [`rename()`], by position, so that it is linear in the
//! columns.

use hashbrown::{HashMap, HashSet};
use std::borrow::Cow;

use super::convert::{Replaced, ReplacedColumn};
use crate::access::ColumnFacts;
use crate::access::is_column_name;
use crate::diagnostic::relations::{ColumnOf, Relation, declared_repairs};
use crate::diagnostic::tables::{IndexRefusal, TableRefusal, Taking};
use crate::diagnostic::{Diagnostic, Object, PairKind, Received, Refusal, Suggestion};
use crate::ir::TableDef;
use crate::message::pluralize;
use crate::metadata::{
    Distinct, Part as ColumnPart, TableMetadata, column_order, renamed_declared, retarget_facts,
    unit_at,
};
use crate::name::QualifiedName;
use crate::name::clean::{Cleaning, Like, Style, cleaning};
use crate::name_index::{HostNames, NameIndex};
use crate::problem::Syntax;
use crate::table::part::{Part, sensitive_refusal, units_refusal};
use crate::validate::ValueError;

/// The most columns that a rename finds among the names one by one. A call of
/// more columns reads the names of the table once, since each check of a new
/// name otherwise scans the renamed columns too.
const FEW: usize = 8;

/// The result of a rename that [`rename()`] admits. The new name of the
/// column at `from[i]` is `to[i]`, which the host holds.
#[derive(Debug, Clone, PartialEq)]
pub struct Renamed {
    /// The position in `x` of each column of the result, in the result's
    /// order; `None` where every column keeps its place, which a rename does
    /// unless a column takes the name of a declared column that `x` lacks.
    pub columns: Option<Vec<usize>>,
    /// The metadata of the result's columns, in the result's order: each
    /// column's stored type and facts, the facts `of` and `source_name` that
    /// name a renamed column under its new name, and the table's own rules
    /// reading each renamed column by its new name.
    pub meta: TableMetadata,
    /// What the declarations of the names that columns take replace in those
    /// columns, for the message of the call.
    pub replaced: Replaced,
}

/// A rename that the call or the values of `x` refuse.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum RenameRefusal {
    /// `from`, an index that asks for no column of `x` once each: the record
    /// of the index that every call of columns shares.
    From(Box<IndexRefusal>),
    /// `to` holds another number of names than `from` the columns.
    Count {
        /// The columns of `from`.
        from: u64,
        /// The names of `to`.
        to: u64,
    },
    /// A name of `to` that is no column name (`column_name_invalid`).
    Name(Box<TableRefusal>),
    /// A name that two columns of the result take: `name_repeated` where `to`
    /// holds it twice, and otherwise `column_exists`.
    Relation(Box<Relation>),
    /// A rename of a column that the type of `x` declares: its name is part
    /// of the type, so the rename is refused, and a raven renames it.
    Declared {
        /// The column.
        column: String,
        /// The name it would take.
        to: String,
        /// The type's qualified name.
        type_name: String,
    },
    /// A column whose unit differs from that of the declared column whose name
    /// it takes (`unit_differs`).
    Unit(Box<TableRefusal>),
    /// A sensitive column that takes a name that the type declares without `sensitive`.
    Sensitive(Box<TableRefusal>),
    /// The problems of the values of the columns that take a declared name,
    /// which a host reports as `value_problems`.
    Values(Vec<ValueError>),
}

impl RenameRefusal {
    /// The code of the refusal's record, `value_problems` for
    /// [`RenameRefusal::Values`].
    pub fn code(&self) -> String {
        match self {
            RenameRefusal::From(r) => r.code(),
            RenameRefusal::Count { .. } | RenameRefusal::Declared { .. } => Own(self).code(),
            RenameRefusal::Name(r) | RenameRefusal::Unit(r) | RenameRefusal::Sensitive(r) => {
                r.code()
            }
            RenameRefusal::Relation(r) => r.code(),
            RenameRefusal::Values(_) => "value_problems".to_string(),
        }
    }

    /// The record of the refusal in the syntax `s`; `None` for
    /// [`RenameRefusal::Values`], whose problems the host reports with the
    /// columns that it checked.
    pub fn record(&self, s: &dyn Syntax) -> Option<Diagnostic> {
        Some(match self {
            RenameRefusal::From(r) => r.record(s),
            RenameRefusal::Count { .. } | RenameRefusal::Declared { .. } => {
                Diagnostic::refusal(&Own(self), s)
            }
            RenameRefusal::Name(r) | RenameRefusal::Unit(r) | RenameRefusal::Sensitive(r) => {
                Diagnostic::refusal(&**r, s)
            }
            RenameRefusal::Relation(r) => Diagnostic::refusal(&**r, s),
            RenameRefusal::Values(_) => return None,
        })
    }
}

/// The wording of the refusals that a rename alone raises,
/// [`RenameRefusal::Count`] and [`RenameRefusal::Declared`].
struct Own<'a>(&'a RenameRefusal);

impl Refusal for Own<'_> {
    fn code(&self) -> String {
        match self.0 {
            RenameRefusal::Count { .. } => "rename_count",
            _ => "rename_declared",
        }
        .to_string()
    }

    fn kind(&self) -> PairKind {
        PairKind::Argument
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        match self.0 {
            RenameRefusal::Count { from, .. } => format!(
                "{} holds another number of names than the {} of {}.",
                s.name("to"),
                pluralize(*from, "column", "columns"),
                s.name("from")
            ),
            RenameRefusal::Declared {
                column, type_name, ..
            } => format!(
                "Column {} is declared by `{type_name}`, so its name is part of the type.",
                s.name(column)
            ),
            _ => String::new(),
        }
    }

    fn expected(&self, s: &dyn Syntax) -> String {
        match self.0 {
            RenameRefusal::Count { from, .. } => format!(
                "{}, one for each column of {}",
                pluralize(*from, "name", "names"),
                s.name("from")
            ),
            RenameRefusal::Declared { type_name, .. } => {
                format!("a column that `{type_name}` does not declare")
            }
            _ => String::new(),
        }
    }

    fn received(&self, _s: &dyn Syntax) -> Received {
        match self.0 {
            RenameRefusal::Count { to, .. } => Received {
                text: Some(pluralize(*to, "name", "names")),
                ..Received::of(Object::Other)
            },
            RenameRefusal::Declared { column, .. } => Received {
                text: Some(column.clone()),
                ..Received::of(Object::Text)
            },
            _ => Received::of(Object::Other),
        }
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        match self.0 {
            RenameRefusal::Declared { to, .. } => declared_repairs(to, s),
            _ => Vec::new(),
        }
    }
    fn argument(&self) -> Option<&str> {
        Some(match self.0 {
            RenameRefusal::Count { .. } => "to",
            _ => "from",
        })
    }
}

/// The rename of the columns at the positions `from` of a value of the table
/// type `type_name`, declared as `def`, whose metadata is `meta`, to the names
/// `to`, `None` for a missing name; or the refusal of it.
///
/// The host reads the value's columns: `position` gives the position of a
/// column by its name, and `name_at` the name of a column at a position; R's
/// host finds a name by the pointer of its string. `from` holds distinct
/// positions, each below the width of `meta`, which the host reads from the
/// call's index; a fault of the index is [`RenameRefusal::From`].
///
/// The checks, in order: `to` of the number of `from`
/// ([`RenameRefusal::Count`]); each name of `to` a column name
/// ([`RenameRefusal::Name`]); no name taken by two columns of the result, the
/// first in the order of the columns at its second place
/// ([`RenameRefusal::Relation`]); no declared column renamed
/// ([`RenameRefusal::Declared`]); the unit of each renamed column against the
/// declared column whose name it takes ([`RenameRefusal::Unit`]); no sensitive column
/// under a name declared without `sensitive` ([`RenameRefusal::Sensitive`]); and the
/// values of each column that takes a declared name, with the columns that the
/// type's rules reading it read, against those declarations and rules
/// ([`RenameRefusal::Values`]). For the last, the core calls `check` once with
/// the part of `x` to check, those columns with the type's rules that read one
/// that takes a declared name, and the name in the result of each column of the
/// part; `check` gives the problems of the host's table of those columns under
/// those names, which the core places in the table ([`Part::place()`]). A rename
/// that takes no declared name does not call it.
#[allow(clippy::too_many_arguments)]
pub fn rename<'n>(
    def: &TableDef,
    type_name: &QualifiedName,
    meta: &TableMetadata,
    position: &dyn Fn(&str) -> Option<usize>,
    name_at: &dyn Fn(usize) -> Cow<'n, str>,
    from: &[u32],
    to: &[Option<&str>],
    check: impl FnOnce(&Part, &[&str]) -> Vec<ValueError>,
) -> Result<Renamed, RenameRefusal> {
    let replaced = |columns| Replaced {
        function: "R8::rename",
        type_name: type_name.to_string(),
        columns,
        descriptions: Vec::new(),
        renumbered: Vec::new(),
    };
    if to.len() != from.len() {
        return Err(RenameRefusal::Count {
            from: from.len() as u64,
            to: to.len() as u64,
        });
    }
    let mut renamed: Vec<(usize, &str)> = Vec::with_capacity(from.len());
    for (i, (&k, t)) in from.iter().zip(to).enumerate() {
        let t = t.unwrap_or_default();
        if !is_column_name(t) {
            return Err(RenameRefusal::Name(Box::new(
                TableRefusal::ColumnNameInvalid {
                    argument: "to".to_string(),
                    name: t.to_string(),
                    at: (to.len() > 1).then_some(i as u64),
                },
            )));
        }
        renamed.push((k as usize, t));
    }
    // A rename of every column of a table without declared columns, facts,
    // and rules of its own reads no name of `x`: the result's names are `to`,
    // and its metadata that of `x`.
    let plain = def.columns.is_empty() && !meta.has_texts() && meta.rules().is_empty();
    if plain && from.len() == meta.len() {
        return match first_repeated(&renamed, meta.len()) {
            Some(name) => Err(RenameRefusal::Relation(Box::new(relation(name, to)))),
            None => Ok(Renamed {
                columns: None,
                meta: meta.clone(),
                replaced: replaced(Vec::new()),
            }),
        };
    }
    // A call of many names reads the names of `x` once, into an index.
    let names = HostNames::new(meta.len(), position, name_at);
    let texts = (from.len() > FEW).then(|| names.texts());
    let find = |t: &str| names.find(t);
    let old = |k: usize| names.name(k);
    // The new name of each column of `x`: by position where many are renamed,
    // and by a scan of the few otherwise.
    let new_at: Option<Vec<Option<&str>>> = texts.map(|_| {
        let mut v = vec![None; meta.len()];
        for &(k, t) in &renamed {
            v[k] = Some(t);
        }
        v
    });
    let new_of = |k: usize| match &new_at {
        Some(v) => v[k],
        None => renamed.iter().find(|&&(j, _)| j == k).map(|&(_, t)| t),
    };
    let scan = texts.zip(new_at.as_deref());
    if let Some(r) = repeated(&renamed, &find, to, scan) {
        return Err(RenameRefusal::Relation(Box::new(r)));
    }
    // The old names are read where a declared column, a fact, or a rule of
    // the table can name a renamed column.
    let olds: Vec<Cow<'n, str>> = match plain {
        true => Vec::new(),
        false => renamed.iter().map(|&(k, _)| old(k)).collect(),
    };
    let renames = olds.iter().zip(&renamed).map(|(o, &(_, t))| (&**o, t));
    if let Some((column, to)) = renamed_declared(def, renames) {
        return Err(RenameRefusal::Declared {
            column: column.to_string(),
            to: to.to_string(),
            type_name: type_name.to_string(),
        });
    }
    // The unit of a column that takes a declared name, the fact that the
    // table holds or the unit of its declaration, is that of the column it
    // takes, where both state one.
    let declared = NameIndex::new(def.columns.len());
    let is_declared = |n: &str| {
        declared
            .find(n, |j| def.columns[j].name.as_str())
            .first()
            .is_some()
    };
    // A declaration without columns has no units to compute.
    let units = renamed
        .iter()
        .zip(&olds)
        .take_while(|_| !def.columns.is_empty())
        .map(|(&(k, t), o)| (t, unit_at(def, &declared, meta, o, k)));
    let taking = |i: usize| Taking::Renamed {
        declared: is_declared(&olds[i]),
        from: olds[i].to_string(),
    };
    if let Some(r) = units_refusal(units, &def.columns, type_name, taking) {
        return Err(RenameRefusal::Unit(Box::new(r)));
    }
    let marks = renamed.iter().map(|&(k, t)| (t, meta.is_sensitive(k)));
    if let Some(r) = sensitive_refusal(marks, &def.columns, type_name, taking) {
        return Err(RenameRefusal::Sensitive(Box::new(r)));
    }
    // A declaration without columns has no declared name to take.
    let taken: HashSet<&str> = renamed
        .iter()
        .take_while(|_| !def.columns.is_empty())
        .map(|&(_, t)| t)
        .filter(|t| is_declared(t))
        .collect();
    if !taken.is_empty() {
        values(def, &taken, &renamed, &new_of, &find, check)?;
    }
    // A column that takes a declared name moves to its declared place; the
    // result's names are read where one does.
    let columns = (!taken.is_empty() && !def.columns.is_empty())
        .then(|| {
            let names: Vec<Cow<'_, str>> = (0..meta.len())
                .map(|j| new_of(j).map_or_else(|| old(j), Cow::Borrowed))
                .collect();
            let refs: Vec<&str> = names.iter().map(|n| &**n).collect();
            column_order(&def.columns, &refs)
        })
        .filter(|order| order.iter().enumerate().any(|(k, &i)| k != i));
    // A column of a declared name stores no type and no fact.
    let part = |k: usize| match new_of(k) {
        Some(t) if taken.contains(t) => ColumnPart::new(None, ColumnFacts::default()),
        _ => ColumnPart::At(k),
    };
    let of = meta;
    let meta = match &columns {
        _ if taken.is_empty() => meta.clone(),
        None => meta.compose((0..meta.len()).map(part).collect()),
        Some(order) => meta.compose(order.iter().map(|&k| part(k)).collect()),
    };
    // A column of a declared name is unique as its declaration states.
    let meta = meta.keep_unique(
        of,
        |i| {
            let k = columns.as_ref().map_or(i, |order| order[i]);
            Some(k).filter(|&k| !new_of(k).is_some_and(|t| taken.contains(t)))
        },
        Distinct::RowsOnce,
    );
    // The facts `of` and `source_name` that name a renamed column, and the
    // table's own rules, read each renamed column by its new name.
    // The map from old names to new ones is made only where a fact or a rule
    // reads it.
    let meta = if meta.has_texts() || !meta.rules().is_empty() {
        let moved: HashMap<&str, &str> = olds
            .iter()
            .zip(&renamed)
            .map(|(o, &(_, t))| (&**o, t))
            .collect();
        let to_new = |t: &str| moved.get(t).map(|n| n.to_string());
        let meta = retarget_facts(meta, &|t| Some(to_new(t).unwrap_or_else(|| t.to_string())));
        meta.rename_rules(&to_new)
    } else {
        meta
    };
    // What the declaration of a name states otherwise than the column that takes it.
    let taking = renamed.iter().filter(|(_, t)| taken.contains(t));
    let found = taking.filter_map(|&(k, t)| {
        let found = declared.find(t, |j| def.columns[j].name.as_str());
        let facts = of.facts(k).map_or_else(Cow::default, Cow::Borrowed);
        let marks = (of.is_sensitive(k), of.is_unique(k));
        ReplacedColumn::of(
            of.stored_type(k),
            &facts,
            marks,
            &def.columns[found.first()?],
        )
    });
    let replaced = replaced(found.collect());
    Ok(Renamed {
        columns,
        meta,
        replaced,
    })
}

/// The clean names of the columns of a table value, as [`clean_names()`]
/// gives them: the columns whose names change and their rename.
#[derive(Debug, Clone)]
pub struct NamesCleaned {
    /// The position of each column whose name the cleaning changes, in the
    /// order of the columns.
    pub from: Vec<u32>,
    /// The rename of the columns of `from` to their clean names; `None` where
    /// every name is clean.
    pub renamed: Option<Renamed>,
    /// The cleaning: the clean name of every column, in the order of `x`, and
    /// the facts that a host states.
    pub cleaning: Cleaning,
}

/// The clean names of the columns of a value of the table type `type_name`,
/// declared as `def`, whose metadata is `meta` and whose columns are named
/// `names`, in the style `style`, in ASCII where `ascii` holds, after the
/// names of `like`, a table's declaration, metadata, and names; or the
/// refusal of the rename that they make.
///
/// The names of `like` are its columns' names, with the fact `source_name`
/// of each column that its type does not declare. The cleaning
/// ([`cleaning()`]) gives each column its clean name, and the columns whose
/// names change are renamed in one [`rename()`], with `position`, the
/// host's lookup of a name, and `check`, as [`rename()`] takes them. With
/// `keep_names`, each renamed column that the type does not declare and that
/// holds no fact `source_name` takes its name in `x` as that fact. Each
/// column is found by its position, and the declared names by an index, so
/// that the call is linear in the columns of `x` and `like`.
#[allow(clippy::too_many_arguments)]
pub fn clean_names<'n>(
    def: &TableDef,
    type_name: &QualifiedName,
    meta: &TableMetadata,
    names: &[&'n str],
    position: &dyn Fn(&str) -> Option<usize>,
    (style, ascii, keep_names): (Style, bool, bool),
    like: Option<(&TableDef, &'n TableMetadata, &[&'n str])>,
    check: impl FnOnce(&Part, &[&str]) -> Vec<ValueError>,
) -> Result<NamesCleaned, RenameRefusal> {
    let like: Vec<Like<'n>> = like.map_or_else(Vec::new, |(def, meta, names)| {
        let declared = NameIndex::new(def.columns.len());
        let is_declared = |n: &str| {
            let found = declared.find(n, |j| def.columns[j].name.as_str());
            found.first().is_some()
        };
        let source = |i: usize| meta.facts(i).and_then(|f| f.source_name.as_deref());
        let like = names.iter().enumerate().map(|(i, &name)| Like {
            name,
            source_name: (!is_declared(name)).then(|| source(i)).flatten(),
        });
        like.collect()
    });
    let cleaning = cleaning(names, style, ascii, &like);
    let from: Vec<u32> = (0..names.len())
        .filter(|&k| cleaning.names[k] != names[k])
        .map(|k| k as u32)
        .collect();
    if from.is_empty() {
        return Ok(NamesCleaned {
            from,
            renamed: None,
            cleaning,
        });
    }
    let to: Vec<Option<&str>> = from
        .iter()
        .map(|&k| Some(cleaning.names[k as usize].as_str()))
        .collect();
    let name_at = |k: usize| Cow::Borrowed(names[k]);
    let mut r = rename(def, type_name, meta, position, &name_at, &from, &to, check)?;
    r.replaced.function = "R8::clean_names";
    if keep_names {
        let declared = NameIndex::new(def.columns.len());
        let at = |j: usize| r.columns.as_ref().map_or(j, |order| order[j]);
        r.meta = r.meta.map_facts(|j, f| {
            let mut f = f.cloned().unwrap_or_default();
            let k = at(j);
            let new = cleaning.names[k].as_str();
            let undeclared = || {
                let found = declared.find(new, |i| def.columns[i].name.as_str());
                found.first().is_none()
            };
            if f.source_name.is_none() && new != names[k] && undeclared() {
                f.source_name = Some(names[k].to_string());
            }
            f
        });
    }
    Ok(NamesCleaned {
        from,
        renamed: Some(r),
        cleaning,
    })
}

/// The names of `x` and the new name of each renamed column, by position.
type Scan<'t, 'a> = (&'t [Cow<'t, str>], &'a [Option<&'t str>]);

/// The first name that two columns of the result take, in the order of the
/// columns at its second place, as a scan of the result's names in order
/// finds it: `name_repeated` where `to` holds the name twice, and otherwise
/// `column_exists`, a column of `x` that keeps the name. The names of `x`
/// are distinct, so each such name is the new name of a renamed column.
///
/// Where `scan` gives the names of `x` and the new name of each renamed
/// column by position, as a call of many names reads them, one pass over
/// the result's names through a set finds the first name seen twice;
/// otherwise each new name is looked for among the renamed columns and the
/// kept one, by `find`.
fn repeated<'t>(
    renamed: &[(usize, &'t str)],
    find: &dyn Fn(&str) -> Option<usize>,
    to: &[Option<&str>],
    scan: Option<Scan<'t, '_>>,
) -> Option<Relation> {
    let name = match scan {
        Some((texts, new_at)) => {
            let mut seen: HashSet<&str> = HashSet::with_capacity(texts.len());
            texts
                .iter()
                .zip(new_at)
                .map(|(old, new)| new.unwrap_or(old))
                .find(|&t| !seen.insert(t))?
        }
        None => {
            let moved: HashSet<usize> = renamed.iter().map(|&(k, _)| k).collect();
            renamed
                .iter()
                .filter_map(|&(_, t)| {
                    let mut at: Vec<usize> = renamed
                        .iter()
                        .filter(|&&(_, u)| u == t)
                        .map(|&(k, _)| k)
                        .chain(find(t).filter(|k| !moved.contains(k)))
                        .collect();
                    at.sort_unstable();
                    at.get(1).map(|&second| (t, second))
                })
                .min_by_key(|&(_, second)| second)?
                .0
        }
    };
    Some(relation(name, to))
}

/// The first name that two columns of the result of a rename of every column
/// take, in the order of the columns at its second place: the new names
/// `renamed`, by the position of each of the `n` columns.
fn first_repeated<'t>(renamed: &[(usize, &'t str)], n: usize) -> Option<&'t str> {
    let mut placed: Vec<&str> = Vec::new();
    if renamed.iter().enumerate().any(|(i, &(k, _))| k != i) {
        placed = vec![""; n];
        renamed.iter().for_each(|&(k, t)| placed[k] = t);
    }
    let mut seen: HashSet<&str> = HashSet::with_capacity(n);
    match placed.is_empty() {
        true => renamed.iter().map(|&(_, t)| t).find(|&t| !seen.insert(t)),
        false => placed.into_iter().find(|&t| !seen.insert(t)),
    }
}

/// The refusal of the name `name` that two columns of the result take:
/// `name_repeated` where `to` holds it twice, and otherwise `column_exists`.
fn relation(name: &str, to: &[Option<&str>]) -> Relation {
    let received = Received {
        text: Some(name.to_string()),
        ..Received::of(Object::Text)
    };
    let twice = to.iter().filter(|t| **t == Some(name)).count() > 1;
    if twice {
        Relation::NameRepeated {
            argument: "to".to_string(),
            name: name.to_string(),
            received,
        }
    } else {
        Relation::ColumnExists {
            argument: "to".to_string(),
            name: name.to_string(),
            of: ColumnOf::Table,
            received,
        }
    }
}

/// The check of the values of the columns whose new names `taken` are
/// declared by `def`: those columns and the columns that the type's rules
/// reading one of them read, checked against their declarations and those
/// rules, by `check`; the problems, each rule at its place among the type's
/// rules, refuse.
fn values<'t>(
    def: &TableDef,
    taken: &HashSet<&str>,
    renamed: &[(usize, &'t str)],
    new_of: &dyn Fn(usize) -> Option<&'t str>,
    find: &dyn Fn(&str) -> Option<usize>,
    check: impl FnOnce(&Part, &[&str]) -> Vec<ValueError>,
) -> Result<(), RenameRefusal> {
    let checked = |of: &[String]| of.iter().any(|n| taken.contains(n.as_str()));
    let (mut rules, mut places) = (Vec::new(), Vec::new());
    let mut read: HashSet<String> = HashSet::new();
    for (k, r) in def.rules.iter().enumerate() {
        let of = crate::rules::rule_reads(r);
        if checked(&of) {
            read.extend(of);
            places.push(k);
            rules.push(r.clone());
        }
    }
    // Each column of the result named in `taken` or `read`, by its position
    // in `x`: a renamed column by its new name, and another by its own.
    let at_new: HashMap<&str, usize> = renamed.iter().map(|&(k, t)| (t, k)).collect();
    let mut pick: Vec<(usize, &str)> = taken
        .iter()
        .copied()
        .chain(read.iter().map(String::as_str))
        .collect::<HashSet<&str>>()
        .into_iter()
        .filter_map(|n| match at_new.get(n) {
            Some(&k) => Some((k, n)),
            None => find(n).filter(|&k| new_of(k).is_none()).map(|k| (k, n)),
        })
        .collect();
    pick.sort_unstable();
    let in_part = |n: &str| taken.contains(n) || read.contains(n);
    let declared = def.columns.iter().filter(|c| in_part(c.name.as_str()));
    let (columns, names): (Vec<usize>, Vec<&str>) = pick.into_iter().unzip();
    let part = Part {
        columns,
        declared: declared.cloned().collect(),
        rules,
        meta: None,
        rows: None,
        places,
        marked: Vec::new(),
    };
    let mut errors = check(&part, &names);
    if errors.is_empty() {
        return Ok(());
    }
    part.place(&mut errors);
    Err(RenameRefusal::Values(errors))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{
        ColumnDef, DoubleType, FieldDef, FieldPath, FieldType, Logic, Operator, RuleDef,
    };
    use crate::name::Name;
    use crate::rules::rule_reads;

    fn double() -> FieldType {
        FieldType::Double(DoubleType::default())
    }

    /// A column of doubles `name`, required where `required`, in `unit`.
    fn column(name: &str, required: bool, unit: Option<&str>) -> ColumnDef {
        let mut c = ColumnDef::new(FieldDef::new(Name::column(name).expect("a name"), double()));
        c.required = required;
        c.field.unit = unit.map(Into::into);
        c
    }

    /// A table type of the columns `columns` and the rules `rules`.
    fn table(columns: Vec<ColumnDef>, rules: Vec<RuleDef>) -> TableDef {
        TableDef {
            name: Name::new("T").expect("a name"),
            description: String::new(),
            version: 1,
            columns,
            open: true,
            rules,
            extensions: Default::default(),
        }
    }

    /// The rule `id`: the column `a` less than the column `b`.
    fn less(id: &str, a: &str, b: &str) -> RuleDef {
        let at = |c: &str| Logic::Path(FieldPath::new(&[c]).expect("a path"));
        RuleDef {
            id: Some(Name::new(id).expect("a name")),
            invariant: Logic::Call {
                op: Operator::Lt,
                args: [at(a), at(b)].into(),
            },
            when: None,
            description: None,
            inherited_from: None,
        }
    }

    /// [`rename()`] of a value whose columns are `names`; `check` gives the
    /// problems of the columns that it is called with.
    fn renamed(
        def: &TableDef,
        meta: &TableMetadata,
        names: &[&str],
        from: &[u32],
        to: &[Option<&str>],
        check: impl FnOnce(&Part, &[&str]) -> Vec<ValueError>,
    ) -> Result<Renamed, RenameRefusal> {
        let q = QualifiedName::parse("pkg::T").expect("a name");
        rename(
            def,
            &q,
            meta,
            &|t| names.iter().position(|n| *n == t),
            &|k| Cow::Owned(names[k].to_string()),
            from,
            to,
            check,
        )
    }

    fn unchecked(_: &Part, _: &[&str]) -> Vec<ValueError> {
        panic!("a rename that takes no declared name checks no value")
    }

    #[test]
    fn each_refusal_comes_in_the_order_of_the_checks() {
        let def = table(vec![column("a", true, None)], Vec::new());
        let names = ["a", "b", "c"];
        let meta = TableMetadata::empty(3);
        let refused = |from: &[u32], to: &[Option<&str>]| {
            let r = renamed(&def, &meta, &names, from, to, unchecked).expect_err("a refusal");
            r.code()
        };
        assert_eq!(refused(&[1, 2], &[Some("$x")]), "rename_count");
        assert_eq!(
            refused(&[1, 2], &[Some("$x"), Some("c")]),
            "column_name_invalid"
        );
        assert_eq!(refused(&[1], &[None]), "column_name_invalid");
        assert_eq!(refused(&[0, 1], &[Some("z"), Some("c")]), "column_exists");
        assert_eq!(refused(&[1, 2], &[Some("z"), Some("z")]), "name_repeated");
        assert_eq!(refused(&[0], &[Some("z")]), "rename_declared");
        let r = renamed(&def, &meta, &names, &[0], &[Some("z")], unchecked).expect_err("a refusal");
        assert!(r.record(&crate::problem::RSyntax).is_some());
    }

    #[test]
    fn the_name_repeated_first_in_the_result_is_refused() {
        // `d` is taken at 1 and kept at 3; `x` is taken at 1 and 2.
        let def = table(Vec::new(), Vec::new());
        let names = ["a", "b", "c", "d"];
        let r = renamed(
            &def,
            &TableMetadata::empty(4),
            &names,
            &[0, 1, 2],
            &[Some("d"), Some("x"), Some("x")],
            unchecked,
        );
        assert!(matches!(
            r,
            Err(RenameRefusal::Relation(r)) if matches!(&*r, Relation::NameRepeated { name, .. } if name == "x")
        ));
    }

    /// A cleaning renames the columns whose names change, by position, and
    /// with `keep_names` gives each renamed column that the type does not
    /// declare its name as the fact `source_name`, in the result's order.
    #[test]
    fn a_cleaning_renames_the_changed_columns_and_keeps_their_names() {
        let q = QualifiedName::parse("pkg::T").expect("a name");
        let def = table(
            vec![column("a", true, None), column("b_c", false, None)],
            Vec::new(),
        );
        let names = ["z Z", "a", "B C"];
        let at = |t: &str| names.iter().position(|n| *n == t);
        let checked = |part: &Part, names: &[&str]| {
            assert_eq!((&part.columns[..], names), (&[2][..], &["b_c"][..]));
            Vec::new()
        };
        let options = (Style::Snake, true, true);
        let meta = TableMetadata::empty(3);
        let c =
            clean_names(&def, &q, &meta, &names, &at, options, None, checked).expect("a cleaning");
        assert_eq!(c.from, vec![0, 2]);
        assert_eq!(c.cleaning.names, vec!["z_z", "a", "b_c"]);
        let r = c.renamed.expect("a rename");
        assert_eq!(r.columns, Some(vec![1, 2, 0]));
        let source = |j: usize| r.meta.facts(j).and_then(|f| f.source_name.clone());
        assert_eq!(
            (0..3).map(source).collect::<Vec<_>>(),
            vec![None, None, Some("z Z".into())]
        );
        // A fact `source_name` that a column holds stays; clean names rename nothing.
        let raven = table(Vec::new(), Vec::new());
        let held = ColumnFacts {
            source_name: Some("first".into()),
            ..Default::default()
        };
        let meta =
            TableMetadata::empty(2).compose(vec![ColumnPart::new(None, held), ColumnPart::At(1)]);
        let names = ["X 1", "Y 2"];
        let c = clean_names(
            &raven,
            &q,
            &meta,
            &names,
            &|_| None,
            options,
            None,
            unchecked,
        )
        .expect("a cleaning");
        let r = c.renamed.expect("a rename");
        let source = |j: usize| r.meta.facts(j).and_then(|f| f.source_name.clone());
        assert_eq!(source(0).as_deref(), Some("first"));
        assert_eq!(source(1).as_deref(), Some("Y 2"));
        let clean = ["x_1", "y_2"];
        let c = clean_names(
            &raven,
            &q,
            &meta,
            &clean,
            &|_| None,
            options,
            None,
            unchecked,
        )
        .expect("a cleaning");
        assert!(c.from.is_empty() && c.renamed.is_none());
        // `like` gives a column its name by the fact `source_name` of an
        // undeclared column, and a declared column's facts are its type's.
        let like_def = table(vec![column("sex", false, None)], Vec::new());
        let held = ColumnFacts {
            source_name: Some("AGE (y)".into()),
            ..Default::default()
        };
        let like_meta =
            TableMetadata::empty(2).compose(vec![ColumnPart::At(0), ColumnPart::new(None, held)]);
        let like_names = ["sex", "age"];
        let like = Some((&like_def, &like_meta, &like_names[..]));
        let names = ["AGE (y)", "Sex"];
        let options = (Style::Snake, true, false);
        let c = clean_names(
            &raven,
            &q,
            &TableMetadata::empty(2),
            &names,
            &|_| None,
            options,
            like,
            unchecked,
        );
        assert_eq!(c.expect("a cleaning").cleaning.names, vec!["age", "sex"]);
    }

    /// A rename of every column of a table without declared columns, facts,
    /// and rules reads no name of `x`, and gives the result and the refusal
    /// that the rename of a table with a fact, which reads them, gives.
    #[test]
    fn a_rename_of_every_column_of_a_plain_table_reads_no_name() {
        let def = table(Vec::new(), Vec::new());
        let q = QualifiedName::parse("pkg::T").expect("a name");
        let plain = TableMetadata::empty(3);
        let unit = ColumnFacts {
            unit: Some("kg".into()),
            ..Default::default()
        };
        let held = plain.compose(vec![
            ColumnPart::At(0),
            ColumnPart::At(1),
            ColumnPart::new(None, unit),
        ]);
        let read = |_: usize| -> Cow<'static, str> { panic!("a name of `x` is read") };
        let names = ["a", "b", "c"];
        let to = [
            [Some("x"), Some("y"), Some("z")],
            [Some("x"), Some("y"), Some("x")],
            [Some("y"), Some("x"), Some("x")],
        ];
        for from in [[0, 1, 2], [2, 0, 1], [1, 2, 0]] {
            for to in &to {
                let fast = rename(&def, &q, &plain, &|_| None, &read, &from, to, unchecked);
                let full = renamed(&def, &held, &names, &from, to, unchecked);
                match (fast, full) {
                    (Ok(a), Ok(b)) => assert_eq!((a.columns, &a.meta), (b.columns, &plain)),
                    (Err(a), Err(b)) => assert_eq!(format!("{a:?}"), format!("{b:?}")),
                    (a, b) => panic!("{from:?} {to:?}: {a:?} against {b:?}"),
                }
            }
        }
    }

    #[test]
    fn an_exchange_of_names_keeps_the_places_and_moves_facts_and_rules() {
        let def = table(Vec::new(), Vec::new());
        let names = ["a", "b", "c"];
        let unit = ColumnFacts {
            unit: Some("kg".into()),
            ..Default::default()
        };
        let of = ColumnFacts {
            of: Some("a".into()),
            ..Default::default()
        };
        let meta = TableMetadata::empty(3)
            .compose(vec![
                ColumnPart::new(None, unit.clone()),
                ColumnPart::At(1),
                ColumnPart::new(None, of),
            ])
            .with_rules(vec![less("r", "a", "c")]);
        let out = renamed(
            &def,
            &meta,
            &names,
            &[0, 1],
            &[Some("b"), Some("a")],
            unchecked,
        )
        .expect("a rename");
        assert_eq!(out.columns, None);
        assert_eq!(out.meta.facts(0), Some(&unit));
        assert_eq!(out.meta.facts(2).and_then(|f| f.of.as_deref()), Some("b"));
        assert_eq!(rule_reads(&out.meta.rules()[0]), vec!["b", "c"]);
    }

    #[test]
    fn a_column_that_takes_a_declared_name_moves_to_its_place_and_is_checked() {
        let def = table(
            vec![column("a", true, None), column("b", false, Some("mg"))],
            vec![less("r", "a", "b")],
        );
        let names = ["z", "a", "y"];
        let held = ColumnFacts {
            unit: Some("kg".into()),
            ..Default::default()
        };
        let meta = TableMetadata::empty(3).compose(vec![
            ColumnPart::new(None, held),
            ColumnPart::At(1),
            ColumnPart::At(2),
        ]);
        let unit = renamed(&def, &meta, &names, &[0], &[Some("b")], unchecked);
        assert!(matches!(unit, Err(RenameRefusal::Unit(_))));
        let meta = TableMetadata::empty(3);
        let mut seen = Vec::new();
        let out = renamed(&def, &meta, &names, &[0], &[Some("b")], |part, names| {
            let names = names.iter().map(|n| n.to_string());
            seen = part.columns.iter().copied().zip(names).collect();
            assert_eq!((part.declared.len(), &part.places[..]), (2, &[0][..]));
            Vec::new()
        })
        .expect("a rename");
        assert_eq!(seen, vec![(0, "b".to_string()), (1, "a".to_string())]);
        assert_eq!(out.columns, Some(vec![1, 0, 2]));
        let problem = ValueError {
            code: "rule",
            ..Default::default()
        };
        let refused = renamed(&def, &meta, &names, &[0], &[Some("b")], |_, _| {
            vec![problem]
        });
        assert!(matches!(refused, Err(RenameRefusal::Values(e)) if e.len() == 1));
    }

    #[test]
    fn a_call_of_many_names_reads_the_names_once() {
        let def = table(Vec::new(), Vec::new());
        let names: Vec<String> = (0..12).map(|k| format!("c{k}")).collect();
        let refs: Vec<&str> = names.iter().map(String::as_str).collect();
        let to: Vec<String> = (0..9).map(|k| format!("d{k}")).collect();
        let mut to: Vec<Option<&str>> = to.iter().map(|t| Some(t.as_str())).collect();
        let from: Vec<u32> = (0..9).collect();
        let meta = TableMetadata::empty(12);
        let out = renamed(&def, &meta, &refs, &from, &to, unchecked).expect("a rename");
        assert_eq!(out.columns, None);
        to[8] = Some("c10");
        let r = renamed(&def, &meta, &refs, &from, &to, unchecked);
        assert!(matches!(
            r,
            Err(RenameRefusal::Relation(r)) if matches!(&*r, Relation::ColumnExists { name, .. } if name == "c10")
        ));
    }

    #[test]
    fn the_records_of_a_rename_are_entries_of_the_catalog() {
        let s = &crate::problem::RSyntax;
        for r in [
            RenameRefusal::Count { from: 2, to: 1 },
            RenameRefusal::Declared {
                column: "a".into(),
                to: "b".into(),
                type_name: "a::A".into(),
            },
        ] {
            let d = r.record(s).expect("a record");
            let e = crate::diagnostic::catalog::record_entry(&d.code);
            assert!(
                e.is_some_and(|e| e.kind == d.kind),
                "the record `{}`",
                d.code
            );
        }
    }
}
