//! The dry run of a join, `r8dry_run(r8join(...))` in R: the description of
//! the result that [`super::join()`] would give, from the same keys, matches,
//! and checks, without its rows.
//!
//! The dry run reads the key columns' cells and matches them, so that every
//! check of the call runs, those of `relationship` and `must_match` and the
//! size of the result included, and a call that the join refuses is refused
//! with the same code. It stops before it pairs the rows and before any
//! column is gathered. The description holds each column of both tables
//! before and after, the keys, the counts of the rows that match none and
//! that match several rows of the other table, the strictest relationship
//! that the matches satisfy, whether the result keeps the type of `x`, and
//! the rules of both tables that the result keeps and those that it leaves.
//! The dry run of an as-of or an overlap join also states its ordered match
//! and the rows that match no row for a missing ordered value
//! ([`OrderedChanges`]).
//!
//! spec: R8/joins#the-dry-run

use super::ordered::{MaxDistance, MissingEndpoints, Shape, ShapeKind, condition};
use super::{Matched, Ordered, Relationship, Side, Source, kernel};
use crate::access::{Access, typed_columns};
use crate::diagnostic::join_rules::JoinRules;
use crate::ir::notation::column_notation;
use crate::ir::{FieldType, TableDef};
use crate::name_index::NameIndex;
use crate::rules::key_cells::KeyColumn;
use crate::table::keys::MISSING_KEY;

/// What a join does to a column of one of its tables.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Change {
    /// The column is in the result under its name, of its type.
    Kept,
    /// The column is in the result under another name: a column of `y` with
    /// `suffix_y`.
    Renamed,
    /// The column is in the result under its name, of another type: the
    /// optional form of its type, or the union of two keys' types.
    Retyped,
    /// A key of `y`, whose cells the key of `x` takes.
    Merged,
    /// The column is not in the result: a column of `y` in a semi and an anti
    /// join.
    Dropped,
}

impl Change {
    /// The change's name, as `R8::ChangedColumns` writes it: `"kept"`,
    /// `"renamed"`, `"retyped"`, `"merged"`, or `"dropped"`.
    pub fn name(self) -> &'static str {
        match self {
            Change::Kept => "kept",
            Change::Renamed => "renamed",
            Change::Retyped => "retyped",
            Change::Merged => "merged",
            Change::Dropped => "dropped",
        }
    }
}

/// A column of one of the two tables and what the join does to it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ChangedColumn {
    /// The table that holds the column.
    pub table: Side,
    /// The column's name in its table.
    pub column: String,
    /// Its name in the result, `None` for a column that the result lacks.
    pub to: Option<String>,
    /// What the join does to it.
    pub change: Change,
    /// Its type in its table, as [`column_notation()`] writes it, with the
    /// number of the levels of a factor that a table's type marks `sensitive`;
    /// `None` where the type does not read.
    pub ty: Option<String>,
    /// Its type in the result, `None` for a column that the result lacks.
    pub ty_to: Option<String>,
}

/// A pair of key columns.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct JoinKey {
    /// The key of `x`, whose name the result's key takes.
    pub x: String,
    /// The key of `y`.
    pub y: String,
    /// The type of the key of `x`.
    pub type_x: String,
    /// The type of the key of `y`.
    pub type_y: String,
}

/// The description of a join's result, which [`super::dry_run()`] gives.
#[derive(Debug, Clone, PartialEq)]
pub struct JoinChanges {
    /// The rows of `x`.
    pub rows: u64,
    /// The rows of the result.
    pub rows_after: u64,
    /// The rows of `y`.
    pub rows_y: u64,
    /// Each column of `x`, in order, then each column of `y`, in order.
    pub columns: Vec<ChangedColumn>,
    /// The keys, in the order of `by`.
    pub keys: Vec<JoinKey>,
    /// Whether `by` took the names that both tables share.
    pub by_default: bool,
    /// The rows of `x` that match no row of `y`.
    pub x_unmatched: u64,
    /// The rows of `x` that match two rows of `y` or more.
    pub x_several: u64,
    /// The rows of `y` that no row of `x` matches, a row with a missing key
    /// included.
    pub y_unmatched: u64,
    /// The rows of `y` that two rows of `x` or more match.
    pub y_several: u64,
    /// The strictest relationship that the matches satisfy: `one_to_one`
    /// where no row of either table matches several rows of the other.
    pub relationship_found: Relationship,
    /// Whether the result is a value of the type of `x`; a raven otherwise.
    pub keeps_type: bool,
    /// The qualified name of the result's type: that of `x` where the result
    /// keeps it, `R8::Raven` otherwise.
    pub result_type: String,
    /// The rules of both tables, those that the result keeps and those that
    /// it leaves.
    pub rules: JoinRules,
    /// The ordered match of an as-of or an overlap join; `None` for a join by
    /// equal keys alone.
    pub ordered: Option<OrderedChanges>,
}

/// The ordered match of an as-of or an overlap join, which the dry run
/// states beside its keys: the columns, the match as the plan labels it, and
/// the rows of each table that match no row for a missing value.
/// spec: R8/joins#ordered-joins
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OrderedChanges {
    /// The ordered columns of `x`: the as-of column, the point, or the start
    /// and the end.
    pub x: Vec<String>,
    /// The ordered columns of `y`.
    pub y: Vec<String>,
    /// The match, as the plan labels it: `visit_date >= lab_date`, or
    /// `taken in [admitted, discharged)`.
    pub condition: String,
    /// The greatest distance of an as-of match, as the call gives it: a
    /// number, or a duration such as `30 days`; `None` for a call without one
    /// and for an overlap join.
    pub max_distance: Option<String>,
    /// The rows of `x` of a missing or `NaN` ordered value, or of an interval
    /// with a missing or `NaN` endpoint, which match no row.
    pub x_missing: u64,
    /// The rows of `y` of a missing or `NaN` ordered value, or of an interval
    /// with a missing or `NaN` endpoint, which no row matches.
    pub y_missing: u64,
}

/// The description of the result of the join `call` of `x`, of the type
/// `x_type`, a qualified name, and `y`, which `m` matched.
/// spec: R8/joins#the-dry-run
pub(super) fn describe<'a, A: Access<'a>>(
    m: Matched<'_, 'a, A>,
    (x, x_def, x_type): (A, &TableDef, &str),
    (y, y_def): (A, &TableDef),
    call: &super::Join<'_>,
    s: &dyn crate::problem::Syntax,
) -> Result<JoinChanges, super::JoinRefusal> {
    let Matched {
        xs,
        ys,
        m: matches,
        counts,
        hits,
        rows,
        columns,
        table,
        default_keys,
        endpoints_missing,
        shape,
        ordered_keys,
        ..
    } = m;
    let ordered =
        shape.map(|sh| ordered_changes(sh, &ordered_keys, endpoints_missing.as_ref(), call));
    // The type of each column of a table in its table, by name, with whether
    // its levels are withheld: the type of its table marks the column, or that
    // of either table marks the key.
    type Typed = (FieldType, bool);
    let types_of = |t: A, def: &TableDef, keys: &[KeyColumn]| -> Vec<(String, Typed)> {
        typed_columns(&def.columns, def.open, t)
            .into_iter()
            .map(|c| {
                let marked = c.sensitive || keys.iter().any(|k| k.sensitive && k.name == c.name);
                (c.name.into_owned(), (c.ty, marked))
            })
            .collect()
    };
    let (x_types, y_types) = (types_of(x, x_def, &xs.keys), types_of(y, y_def, &ys.keys));
    let text = |t: &Option<Typed>| {
        t.as_ref()
            .map(|(ty, marked)| column_notation(ty, *marked, s))
    };
    let (x_index, y_index) = (NameIndex::new(x_types.len()), NameIndex::new(y_types.len()));
    let type_in = |(types, index): (&[(String, Typed)], &NameIndex), name: &str| {
        let at = index.find(name, |i| &types[i].0).first()?;
        Some(types[at].1.clone())
    };
    let (x_types, y_types) = (
        (x_types.as_slice(), &x_index),
        (y_types.as_slice(), &y_index),
    );
    // The column of the result that holds each column of `y`.
    let mut y_to: Vec<Option<usize>> = vec![None; ys.names.len()];
    for (k, c) in columns.iter().enumerate() {
        if let Source::Y(j) = c.source {
            y_to[j].get_or_insert(k);
        }
    }
    // The type in the result of the column of the result `name` whose type
    // in its table is `before`.
    let type_after = |name: &str, before: &Option<Typed>| {
        table
            .types
            .changes
            .iter()
            .find(|c| c.name == name)
            .map(|c| (c.to.clone(), c.sensitive))
            .or_else(|| before.clone())
    };
    // The types are compared, and not their texts, which withhold levels.
    let same = |a: &Option<Typed>, b: &Option<Typed>| {
        a.as_ref().map(|(ty, _)| ty) == b.as_ref().map(|(ty, _)| ty)
    };
    let mut out = Vec::with_capacity(xs.names.len() + ys.names.len());
    for (i, name) in xs.names.iter().enumerate() {
        let ty = type_in(x_types, name);
        let ty_to = type_after(name, &ty);
        let change = if same(&ty_to, &ty) {
            Change::Kept
        } else {
            Change::Retyped
        };
        debug_assert!(matches!(
            columns[i].source,
            Source::X(a) | Source::Key { x: a, .. } if a == i
        ));
        out.push(ChangedColumn {
            table: Side::X,
            column: name.to_string(),
            to: Some(name.to_string()),
            change,
            ty: text(&ty),
            ty_to: text(&ty_to),
        });
    }
    for (j, name) in ys.names.iter().enumerate() {
        let ty = type_in(y_types, name);
        let key = ys.keys.iter().position(|k| k.at == j);
        let changed = if call.how.filters() {
            ChangedColumn {
                table: Side::Y,
                column: name.to_string(),
                to: None,
                change: Change::Dropped,
                ty: text(&ty),
                ty_to: None,
            }
        } else if let Some(k) = key {
            // The key of `x` that it pairs with holds its cells.
            let to = xs.keys[k].name.clone();
            let ty_to = type_after(&to, &type_in(x_types, &to));
            ChangedColumn {
                table: Side::Y,
                column: name.to_string(),
                to: Some(to),
                change: Change::Merged,
                ty: text(&ty),
                ty_to: text(&ty_to),
            }
        } else {
            let to = y_to[j].map_or_else(|| name.to_string(), |k| columns[k].name.clone());
            let ty_to = type_after(&to, &ty);
            let change = if to != *name {
                Change::Renamed
            } else if !same(&ty_to, &ty) {
                Change::Retyped
            } else {
                Change::Kept
            };
            ChangedColumn {
                table: Side::Y,
                column: name.to_string(),
                to: Some(to),
                change,
                ty: text(&ty),
                ty_to: text(&ty_to),
            }
        };
        out.push(changed);
    }
    // The rows of `y` that no row of `x` matches, and those that several do.
    let hits = match hits {
        Some(h) => h,
        None => {
            kernel::hits(matches, call.threads).map_err(|memory| super::JoinRefusal::Memory {
                memory,
                rows: None,
                x_rows: xs.rows as u64,
            })?
        }
    };
    let (mut y_unmatched, mut y_several) = (0u64, 0u64);
    for &g in &matches.first {
        y_unmatched += u64::from(!hits.has_match(g));
        y_several += u64::from(hits.several(g));
    }
    let relationship_found = match (counts.several == 0, y_several == 0) {
        (true, true) => Relationship::OneToOne,
        (true, false) => Relationship::ManyToOne,
        (false, true) => Relationship::OneToMany,
        (false, false) => Relationship::ManyToMany,
    };
    let keys = xs
        .keys
        .iter()
        .zip(&ys.keys)
        .map(|(a, b)| JoinKey {
            x: a.name.clone(),
            y: b.name.clone(),
            type_x: column_notation(&a.ty, a.sensitive, s),
            type_y: column_notation(&b.ty, b.sensitive, s),
        })
        .collect();
    Ok(JoinChanges {
        rows: xs.rows as u64,
        rows_after: rows as u64,
        rows_y: ys.rows as u64,
        columns: out,
        keys,
        by_default: default_keys.is_some(),
        x_unmatched: counts.unmatched,
        x_several: counts.several,
        y_unmatched,
        y_several,
        relationship_found,
        result_type: if table.keeps_type {
            x_type.to_string()
        } else {
            crate::ir::dispatch::RAVEN.to_string()
        },
        keeps_type: table.keeps_type,
        rules: table.rules,
        ordered,
    })
}

/// The ordered match of the call `call` of the shape `sh`, whose ordered keys
/// the match read, `keys`, in the order of the columns of `x` then of `y`:
/// the rows of a missing or `NaN` value of the as-of column or of the point,
/// each [`MISSING_KEY`], are counted here, and those of an interval with a
/// missing endpoint are those of `endpoints`. The count reads the keys in the
/// dry run alone, so that the join does no work for it.
fn ordered_changes(
    sh: &Shape<'_>,
    keys: &Option<Vec<Vec<u64>>>,
    endpoints: Option<&MissingEndpoints>,
    call: &super::Join<'_>,
) -> OrderedChanges {
    let missing = |k: usize| {
        keys.as_ref().and_then(|keys| keys.get(k)).map_or(0, |k| {
            k.iter().filter(|&&v| v == MISSING_KEY).count() as u64
        })
    };
    let ends = endpoints.map_or(0, |e| e.count);
    let (x_missing, y_missing) = match sh.kind {
        ShapeKind::AsOf { .. } => (missing(0), missing(1)),
        ShapeKind::PointInY(_) => (missing(0), ends),
        ShapeKind::IntervalInX(_) => (ends, missing(2)),
    };
    let names = |n: &[&str]| n.iter().map(|s| s.to_string()).collect();
    OrderedChanges {
        x: names(&sh.x),
        y: names(&sh.y),
        condition: condition(sh),
        max_distance: match &call.ordered {
            Some(Ordered::AsOf(a)) => a.max_distance.and_then(distance_text),
            _ => None,
        },
        x_missing,
        y_missing,
    }
}

/// The text of the greatest distance `d`: an integer in decimal, `5`, a number
/// as Rust writes the shortest decimal that reads back as it, `5` and `2.5`,
/// and a duration as its number and its unit, `30 days`, `1 day`, and
/// `0.1 hours`.
fn distance_text(d: &MaxDistance) -> Option<String> {
    match d {
        MaxDistance::Integer(v) => Some(format!("{v}")),
        MaxDistance::Number(v) => Some(format!("{v}")),
        MaxDistance::Duration { value, unit } => {
            let name = unit.name();
            let name = if *value == 1.0 {
                name.trim_end_matches('s')
            } else {
                name
            };
            Some(format!("{value} {name}"))
        }
        MaxDistance::Other(_) => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::duration::DurationUnit;

    /// An integer is written in decimal, a number as the shortest decimal that
    /// reads back as it, and a duration as its number and its unit, singular
    /// for one.
    #[test]
    fn a_greatest_distance_is_written_as_the_call_gives_it() {
        let duration = |value, unit| MaxDistance::Duration { value, unit };
        for (d, text) in [
            (MaxDistance::Number(2.5), "2.5"),
            (MaxDistance::Number(5.0), "5"),
            (MaxDistance::Integer(5), "5"),
            (duration(1.0, DurationUnit::Days), "1 day"),
            (duration(30.0, DurationUnit::Days), "30 days"),
            (duration(0.1, DurationUnit::Hours), "0.1 hours"),
        ] {
            assert_eq!(distance_text(&d).as_deref(), Some(text), "{d:?}");
        }
    }
}
