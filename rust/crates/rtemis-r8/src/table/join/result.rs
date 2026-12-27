//! The type, the metadata, and the rules of a join's result, which follow
//! from the call and the two tables' types and metadata, never from their
//! cells, so that every host stores the same result.
//!
//! - The result keeps the type of `x` where the call guarantees that each row
//!   is a row of `x`, at most once, and the type admits the columns of `y`
//!   that it adds: a semi and an anti join; a left and an inner join whose
//!   `relationship` lets a row of `x` match one row of `y` at most; a right
//!   and a full join that, beside that, require every row of `y` to match
//!   (`must_match` of `y`). Each column of `y` is then a column that the open
//!   type of `x` admits beyond its declared ones. Every other join gives a
//!   raven, whose columns store the declared types of the columns of a named
//!   type, with the unit and the description of their declarations.
//! - A table whose columns the call may leave without a row, `y` in a left
//!   join and `x` in a right join and both in a full join, unless `must_match`
//!   requires its rows to match, fills them with missing cells: each of its
//!   columns stores the optional form of its type, its constraints kept.
//! - The key of a right and a full join holds the cells of `y` at the rows
//!   that only `y` has, unless `must_match` requires every row of `y` to
//!   match: it stores the union of the two keys' types, and the facts of the
//!   key of `x`.
//! - A key is sensitive where it is sensitive in either table, and with it a
//!   column of `x` that holds the key's original texts. Where the type of `x`
//!   declares a column that gains the mark so, the result is a raven, since the
//!   type states no mark for it.
//! - A unique column of a table keeps its mark `unique` where the call lets each row of
//!   that table match one row of the other at most, so that the result holds each of its
//!   rows once: a column of `x` under `"many_to_one"` and `"one_to_one"`, and in a semi
//!   and an anti join; a column of `y` under `"one_to_many"` and `"one_to_one"`. A key
//!   holds cells of both tables, and [`unique_key()`] gives its mark.
//! - Each column whose stored type differs from its type in its table is
//!   listed for the message `join_types` ([`JoinTypes`]), with the rows of
//!   each table that match none.
//! - The result keeps the rules of each table whose rows it holds whole: `x`'s
//!   unless rows of `y` alone are possible, and `y`'s unless rows of `x` alone
//!   are possible, none in a semi and an anti join, which hold no column of
//!   `y`. The rules of `y` read the columns of `y` under their names in the
//!   result. A raven leaves a rule that reads an optional column that the
//!   rule's table lacks. A rule of `y` that equals a rule of `x` is held once,
//!   and one whose ID another rule has takes a number after its ID
//!   ([`crate::metadata::merge_rules`]). [`JoinRules`] names the rules kept,
//!   held once, and left.
//! - A column of each table keeps its facts; a column's fact `of` names the
//!   column under its name in the result, and that of a column of `y` whose
//!   column is a key of `y` is dropped.

use super::types::{JoinTypes, TypeChange};
use super::{Given, How, Join, JoinedColumn, Side, Source};
use crate::access::{ColumnFacts, is_sensitive};
use crate::diagnostic::join_rules::{EqualRule, JoinRule, JoinRules};
use crate::diagnostic::types::SensitiveKey;
use crate::ir::{Bound, CharacterType, DoubleType, FieldType, IntegerType, RuleDef, TableDef};
use crate::metadata::{ColumnKind, Merged, TableMetadata};
use crate::table::input::Input;

/// The type, the metadata, and the rules of a join's result.
#[derive(Debug, Clone, PartialEq)]
pub struct JoinedTable {
    /// Whether the result is a value of the type of `x`; a raven otherwise.
    pub keeps_type: bool,
    /// The metadata of the result's columns, in the order of
    /// [`super::Joined::columns`], with the result's own rules: for a value of
    /// the type of `x`, the declared columns store nothing.
    pub meta: TableMetadata,
    /// The rules of the two tables that the result keeps and leaves.
    pub rules: JoinRules,
    /// The columns whose stored types differ from their types in their
    /// tables.
    pub types: JoinTypes,
    /// The keys that are sensitive in `y` and not in `x`, where their mark alone makes
    /// the result a raven, for the message `type_changed`.
    pub remarked: Vec<SensitiveKey>,
}

/// The rules of `rules` whose table has every column that they read.
fn held_rules(rules: &[(RuleDef, bool)]) -> impl Iterator<Item = &RuleDef> {
    rules.iter().filter(|(_, held)| *held).map(|(r, _)| r)
}

/// Whether a row of the result may lack a row of `x`, and whether one may
/// lack a row of `y`: the rows of `y` alone of a right and a full join, and
/// the rows of `x` alone of a left and a full join, unless `must_match`
/// requires the other table's rows to match.
pub fn fills(call: &Join<'_>) -> (bool, bool) {
    let x = matches!(call.how, How::Right | How::Full) && !call.must_match.of(Side::Y);
    let y = matches!(call.how, How::Left | How::Full) && !call.must_match.of(Side::X);
    (x, y)
}

/// Whether the result of `call` keeps the type `x`, whose columns `columns`
/// gives it: each row a row of `x`, at most once, and each column of `y` one
/// that the type admits beyond its declared ones.
fn keeps_type(x: &TableDef, columns: &[JoinedColumn], call: &Join<'_>) -> bool {
    let once = call.relationship.once(Side::X);
    let rows = match call.how {
        How::Semi | How::Anti => true,
        How::Left | How::Inner => once,
        How::Right | How::Full => once && call.must_match.of(Side::Y),
    };
    let added: Vec<&str> = columns
        .iter()
        .filter(|c| matches!(c.source, Source::Y(_)))
        .map(|c| c.name.as_str())
        .collect();
    let declared = crate::name_index::NameIndex::new(x.columns.len());
    let admitted = added.is_empty()
        || (x.open
            && added.iter().all(|n| {
                declared.find(n, |i| x.columns[i].name.as_str()) == crate::name_index::Found::Absent
            }));
    rows && admitted
}

/// Whether a key of the result of `call` is unique, where `x` and `y` are whether it is
/// unique in each table and `alone` whether it is the one match of the call, by equal
/// values. The result shows the cells of `x` in each row that has one, and those of `y`
/// in the others:
///
/// - Where every row has a row of `x`, the key is unique as a column of `x` is.
/// - Where every row has a row of `y`, whose key equals the cell shown, it is unique as a
///   column of `y` is.
/// - Otherwise the rows of `y` alone hold values that no row of `x` has, and the key is
///   unique where it is unique in both tables. Of several keys, two rows that differ in
///   another key can share a value of this one.
fn unique_key(call: &Join<'_>, x: bool, y: bool, alone: bool) -> bool {
    let once = |side| call.how.filters() || call.relationship.once(side);
    let (lacks_x, lacks_y) = fills(call);
    let of_x = x && once(Side::X);
    let of_y = y && once(Side::Y) && !call.how.filters();
    of_x && (!lacks_x || (y && alone)) || of_y && !lacks_y
}

/// The rows of each table that match no row of the other, as a join counts
/// them for the message of the types it changes.
pub(super) struct Unmatched {
    /// The rows of `x` that match no row of `y`.
    pub x: u64,
    /// The rows of `y` that match no row of `x`, counted in a right and a
    /// full join and where `must_match` requires the rows of `y` to match.
    pub y: u64,
}

/// The result of the join `call` of `x` and `y`, whose columns `columns`
/// gives, and whose rows that match none `unmatched` counts.
pub(super) fn joined_table(
    x: &Input<'_>,
    y: &Input<'_>,
    columns: &[JoinedColumn],
    call: &Join<'_>,
    given: &Given,
    unmatched: Unmatched,
) -> JoinedTable {
    let marked = |t: &Input<'_>, i: usize| {
        is_sensitive(t.declared(&t.names[i]).map(|c| &c.field), t.meta, i)
    };
    // The keys of `x` that are sensitive in `y` alone, whose cells the result shows: a
    // key is sensitive where it is in either table, and with it the column that holds
    // the original texts of the key.
    let gained: Vec<usize> = (columns.iter())
        .filter_map(|c| match c.source {
            Source::Key { x: i, y: j } => (marked(y, j) && !marked(x, i)).then_some(i),
            _ => None,
        })
        .collect();
    let gains = |i: usize| {
        !gained.is_empty()
            && (gained.contains(&i)
                || (x.column(i).1.of).is_some_and(|of| gained.iter().any(|&k| x.names[k] == of)))
    };
    // The type of `x` states which of its columns are sensitive, so a result with
    // another mark is a raven.
    let mut keeps = keeps_type(x.def, columns, call);
    let mut remarked = Vec::new();
    if keeps && (0..x.names.len()).any(|i| gains(i) && x.declared(&x.names[i]).is_some()) {
        keeps = false;
        remarked.extend(gained.iter().map(|&i| SensitiveKey {
            name: x.names[i].to_string(),
            ty: x.declared(&x.names[i]).map(|c| c.ty.clone()),
        }));
    }
    let (x_filled, y_filled) = fills(call);
    let rows_of_y_alone = call.how.outer_y() && !call.must_match.of(Side::Y);
    // The name in the result of each column of `y`: its own, a suffixed one,
    // or the name of the key of `x` that it pairs with.
    let mut y_names: Vec<Option<&str>> = vec![None; y.names.len()];
    let mut y_keys = vec![false; y.names.len()];
    for c in columns {
        match c.source {
            Source::Y(j) => y_names[j] = Some(c.name.as_str()),
            Source::Key { y: j, .. } => {
                y_names[j] = Some(c.name.as_str());
                y_keys[j] = true;
            }
            Source::X(_) => {}
        }
    }
    let mut b = TableMetadata::builder(columns.len());
    let mut changes: Vec<TypeChange> = Vec::new();
    // Lists the column `c` of `table` where the type `to` that it stores
    // differs from its type `from`; `None` is the default of the kind, the
    // optional form of `from`'s kind.
    let mut changed = |c: &JoinedColumn,
                       table: Option<Side>,
                       sensitive: bool,
                       from: &Option<FieldType>,
                       to: &Option<FieldType>| {
        let Some(from) = from.as_ref().filter(|_| from != to) else {
            return;
        };
        let to = to
            .clone()
            .or_else(|| ColumnKind::of(from).and_then(ColumnKind::default_type));
        if let Some(to) = to {
            changes.push(TypeChange {
                name: c.name.clone(),
                table,
                from: from.clone(),
                to,
                sensitive,
            });
        }
    };
    for c in columns {
        let (ty, facts) = match c.source {
            Source::X(i) | Source::Key { x: i, .. }
                if keeps && x.declared(&x.names[i]).is_some() =>
            {
                (None, ColumnFacts::default())
            }
            Source::X(i) => {
                let (ty, mut facts) = x.column(i);
                facts.sensitive |= gains(i);
                let stored = if x_filled {
                    optional(ty.clone())
                } else {
                    ty.clone()
                };
                changed(c, Some(Side::X), facts.sensitive, &ty, &stored);
                (stored, facts)
            }
            Source::Key { x: i, y: j } => {
                let (ty, mut facts) = x.column(i);
                facts.sensitive |= gains(i);
                let stored = if rows_of_y_alone {
                    union(ty.clone(), y.column(j).0)
                } else {
                    ty.clone()
                };
                changed(c, None, facts.sensitive, &ty, &stored);
                (stored, facts)
            }
            Source::Y(j) => {
                let (ty, mut facts) = y.column(j);
                // A companion keeps the column it holds the texts of under that
                // column's name in the result, and none of a key of `y`.
                facts.of = facts.of.and_then(|of| {
                    let k = y.names.iter().position(|n| *n == of)?;
                    (!y_keys[k]).then(|| y_names[k].map(str::to_string))?
                });
                let stored = if y_filled {
                    optional(ty.clone())
                } else {
                    ty.clone()
                };
                changed(c, Some(Side::Y), marked(y, j), &ty, &stored);
                (stored, facts)
            }
        };
        b.push(ty, facts);
    }
    // The rules that the rows of each table satisfy, `y`'s under the names of
    // its columns in the result, each with whether its table has every column
    // that it reads. A rule over an optional column that the table lacks holds
    // by the table's type alone.
    let reads_held = |r: &RuleDef, names: &[std::borrow::Cow<'_, str>]| {
        crate::rules::rule_reads(r)
            .iter()
            .all(|n| names.iter().any(|m| m == n))
    };
    let x_rules: Vec<(RuleDef, bool)> = x
        .meta
        .rules_with_type(x.def)
        .into_iter()
        .map(|r| {
            let held = keeps || reads_held(&r, x.names);
            (r, held)
        })
        .collect();
    let to = |n: &str| {
        let j = y.names.iter().position(|m| m == n)?;
        y_names[j].filter(|r| *r != n).map(str::to_string)
    };
    let y_rules: Vec<(RuleDef, bool)> = y
        .meta
        .rules_with_type(y.def)
        .into_iter()
        .map(|r| {
            let held = reads_held(&r, y.names);
            (crate::rules::rename(&r, &to).unwrap_or(r), held)
        })
        .collect();
    let x_kept = !x_filled;
    let y_kept = !call.how.filters() && !y_filled;
    let named = |table: Side, r: &RuleDef, k: usize| JoinRule {
        table: table.name().to_string(),
        id: r.id.as_ref().map(|n| n.as_str().to_string()),
        position: k,
        id_to: None,
    };
    let (mut kept, mut equal, mut left) = (Vec::new(), Vec::new(), Vec::new());
    for (k, (r, held)) in x_rules.iter().enumerate() {
        let rule = named(Side::X, r, k);
        if x_kept && *held {
            kept.push(rule);
        } else {
            left.push(rule);
        }
    }
    // The rules of `x` that the result keeps are those of its type, where it
    // keeps the type, then its own, in the order of `kept`.
    let (declared, mut own): (&[RuleDef], Vec<RuleDef>) = if keeps {
        (&x.def.rules, x.meta.rules().to_vec())
    } else if x_kept {
        (&[], held_rules(&x_rules).cloned().collect())
    } else {
        (&[], Vec::new())
    };
    let (y_held, y_left): (Vec<_>, Vec<_>) = y_rules
        .into_iter()
        .enumerate()
        .partition(|(_, (_, held))| y_kept && *held);
    left.extend(y_left.iter().map(|(k, (r, _))| named(Side::Y, r, *k)));
    let of_y: Vec<JoinRule> = y_held
        .iter()
        .map(|(k, (r, _))| named(Side::Y, r, *k))
        .collect();
    let added = y_held.into_iter().map(|(_, (r, _))| r).collect();
    let merged = crate::metadata::merge_rules(declared, &mut own, added);
    let of_x = kept.clone();
    for (rule, m) in of_y.into_iter().zip(merged) {
        match m {
            Merged::Held => kept.push(rule),
            Merged::Renumbered(to) => kept.push(JoinRule {
                id_to: Some(to.as_str().to_string()),
                ..rule
            }),
            Merged::Equal(i) | Merged::SameCondition(i) => equal.push(EqualRule {
                rule,
                of: of_x[i].clone(),
                other_description: matches!(m, Merged::SameCondition(_)),
            }),
        }
    }
    let meta = b.finish().with_rules(own);
    let (x_unique, y_unique) = (x.unique(), y.unique());
    let meta = if x_unique.is_empty() && y_unique.is_empty() {
        meta
    } else {
        let has = |unique: &[usize], i: usize| unique.binary_search(&i).is_ok();
        let once = |side| call.how.filters() || call.relationship.once(side);
        let (x_once, y_once) = (once(Side::X), once(Side::Y));
        let keys = columns
            .iter()
            .filter(|c| matches!(c.source, Source::Key { .. }));
        let alone = call.ordered.is_none() && keys.count() == 1;
        meta.with_unique(|k| match columns[k].source {
            // The type states the mark of a column that it declares.
            Source::X(i) | Source::Key { x: i, .. }
                if keeps && x.declared(&x.names[i]).is_some() =>
            {
                false
            }
            Source::X(i) => x_once && has(&x_unique, i),
            Source::Y(j) => y_once && has(&y_unique, j),
            Source::Key { x: i, y: j } => {
                unique_key(call, has(&x_unique, i), has(&y_unique, j), alone)
            }
        })
    };
    JoinedTable {
        keeps_type: keeps,
        meta,
        rules: JoinRules {
            function: call.function().to_string(),
            kept,
            equal,
            left,
        },
        types: JoinTypes {
            function: call.function().to_string(),
            given: given.clone(),
            must_match: call.must_match,
            changes,
            x_unmatched: unmatched.x,
            y_unmatched: unmatched.y,
        },
        remarked,
    }
}

/// The optional form of the type `ty`, `None` for the default of its kind,
/// which is optional: the cells of `ty` and the missing cell.
pub fn optional(ty: Option<FieldType>) -> Option<FieldType> {
    ty.map(|t| crate::ir::build::with_na(t, true))
}

/// The least type of one kind that admits every cell of `a` and every cell of
/// `b`, two column types of that kind, `None` for the default of the kind,
/// which admits every cell of it: optional where either is; the bounds of
/// numbers the least bound below and the greatest above, a bound that one
/// lacks lacking; the values of a closed set their union, where both state
/// one; the infinities and `NaN` of doubles where either admits them; the
/// pattern of texts where both state it; and of date-times, the zone of `a`
/// and the rounding to the microsecond where both declare it. A factor's
/// levels are those of `a`, which a right and a full join require of `b`.
pub fn union(a: Option<FieldType>, b: Option<FieldType>) -> Option<FieldType> {
    // The default of a date-time has a zone, the unset one.
    let b = b.or_else(|| match ColumnKind::of(a.as_ref()?) {
        Some(kind @ ColumnKind::DateTime) => kind.default_type(),
        _ => None,
    });
    let (a, b) = (a?, b?);
    let ((a, p), (b, q)) = (a.split_missing(), b.split_missing());
    let (a, b, missing) = (a.into_owned(), b.into_owned(), p || q);
    let u = match (a, b) {
        (FieldType::Integer(p), FieldType::Integer(q)) => FieldType::Integer(IntegerType {
            min: p.min.zip(q.min).map(|(a, b)| a.min(b)),
            max: p.max.zip(q.max).map(|(a, b)| a.max(b)),
            values: values(p.values, q.values),
            whole_doubles: p.whole_doubles,
        }),
        (FieldType::Double(p), FieldType::Double(q)) => FieldType::Double(DoubleType {
            lower: below(p.lower, q.lower),
            upper: above(p.upper, q.upper),
            infinite: p.infinite || q.infinite,
            nan: p.nan || q.nan,
            values: values(p.values, q.values),
            integers: p.integers,
        }),
        (FieldType::Character(p), FieldType::Character(q)) => FieldType::Character(CharacterType {
            pattern: if p.pattern == q.pattern {
                p.pattern
            } else {
                None
            },
            values: values(p.values, q.values),
        }),
        (
            FieldType::Posixct {
                zone,
                round_to_microsecond: r,
            },
            FieldType::Posixct {
                round_to_microsecond: s,
                ..
            }
            | FieldType::PosixctOpen {
                round_to_microsecond: s,
            },
        ) => FieldType::Posixct {
            zone,
            round_to_microsecond: r && s,
        },
        (
            FieldType::PosixctOpen {
                round_to_microsecond: r,
            },
            FieldType::Posixct {
                round_to_microsecond: s,
                ..
            }
            | FieldType::PosixctOpen {
                round_to_microsecond: s,
            },
        ) => FieldType::PosixctOpen {
            round_to_microsecond: r && s,
        },
        (a, _) => a,
    };
    Some(crate::ir::build::with_na(u, missing))
}

/// The lower bound of a union: the lesser of two, exclusive where both are
/// at one value and exclude it; none where either is none.
fn below<T: PartialOrd + Copy>(a: Option<Bound<T>>, b: Option<Bound<T>>) -> Option<Bound<T>> {
    let (a, b) = (a?, b?);
    Some(if a.value < b.value {
        a
    } else if b.value < a.value {
        b
    } else {
        Bound {
            value: a.value,
            exclusive: a.exclusive && b.exclusive,
        }
    })
}

/// The upper bound of a union: the greater of two, as [`below`].
fn above<T: PartialOrd + Copy>(a: Option<Bound<T>>, b: Option<Bound<T>>) -> Option<Bound<T>> {
    let (a, b) = (a?, b?);
    Some(if a.value > b.value {
        a
    } else if b.value > a.value {
        b
    } else {
        Bound {
            value: a.value,
            exclusive: a.exclusive && b.exclusive,
        }
    })
}

/// The values of a union of two closed sets, those of `a` then those of `b`
/// that `a` lacks; none where either states none.
fn values<T: PartialEq>(a: Option<Box<[T]>>, b: Option<Box<[T]>>) -> Option<Box<[T]>> {
    let (a, b) = (a?, b?);
    let mut out: Vec<T> = a.into_vec();
    for v in b.into_vec() {
        if !out.contains(&v) {
            out.push(v);
        }
    }
    Some(out.into_boxed_slice())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn integer(min: Option<i32>, max: Option<i32>) -> FieldType {
        FieldType::Integer(IntegerType {
            min,
            max,
            ..Default::default()
        })
    }

    fn option(t: FieldType) -> FieldType {
        FieldType::Option { inner: Box::new(t) }
    }

    #[test]
    fn the_union_of_bounds_is_their_hull() {
        assert_eq!(
            union(
                Some(integer(Some(1), Some(10))),
                Some(integer(Some(0), Some(5)))
            ),
            Some(integer(Some(0), Some(10)))
        );
        // A bound that one lacks, the union lacks.
        assert_eq!(
            union(Some(integer(Some(1), None)), Some(integer(None, Some(5)))),
            Some(integer(None, None))
        );
        // Optional where either is.
        assert_eq!(
            union(
                Some(integer(Some(1), None)),
                Some(option(integer(Some(0), None)))
            ),
            Some(option(integer(Some(0), None)))
        );
        // The default of the kind admits every cell.
        assert_eq!(union(Some(integer(Some(1), None)), None), None);
    }

    #[test]
    fn doubles_unite_their_infinities_and_nan() {
        let d = |infinite, nan| {
            FieldType::Double(DoubleType {
                infinite,
                nan,
                ..Default::default()
            })
        };
        assert_eq!(
            union(Some(d(true, false)), Some(d(false, true))),
            Some(d(true, true))
        );
    }

    #[test]
    fn closed_sets_and_patterns_unite_where_both_state_them() {
        let t = |pattern: Option<&str>, values: Option<&[&str]>| {
            FieldType::Character(CharacterType {
                pattern: pattern.map(Into::into),
                values: values.map(|v| v.iter().map(|s| Box::<str>::from(*s)).collect()),
            })
        };
        assert_eq!(
            union(
                Some(t(None, Some(&["a", "b"]))),
                Some(t(None, Some(&["b", "c"])))
            ),
            Some(t(None, Some(&["a", "b", "c"])))
        );
        assert_eq!(
            union(Some(t(None, Some(&["a"]))), Some(t(None, None))),
            Some(t(None, None))
        );
        assert_eq!(
            union(Some(t(Some("^P"), None)), Some(t(Some("^P"), None))),
            Some(t(Some("^P"), None))
        );
        assert_eq!(
            union(Some(t(Some("^P"), None)), Some(t(Some("^Q"), None))),
            Some(t(None, None))
        );
    }

    #[test]
    fn date_times_keep_the_zone_of_x() {
        let p = |zone: &str, round| FieldType::Posixct {
            zone: Some(zone.into()),
            round_to_microsecond: round,
        };
        assert_eq!(
            union(Some(p("UTC", true)), Some(p("Europe/Athens", false))),
            Some(p("UTC", false))
        );
        // The default of the kind, which `y` stores as no type.
        assert_eq!(
            union(Some(p("UTC", true)), None),
            Some(option(p("UTC", false)))
        );
        assert_eq!(union(None, Some(p("UTC", true))), None);
    }

    #[test]
    fn the_optional_form_keeps_the_constraints() {
        assert_eq!(
            optional(Some(integer(Some(0), None))),
            Some(option(integer(Some(0), None)))
        );
        assert_eq!(
            optional(Some(option(integer(Some(0), None)))),
            Some(option(integer(Some(0), None)))
        );
        assert_eq!(optional(None), None);
    }
}
