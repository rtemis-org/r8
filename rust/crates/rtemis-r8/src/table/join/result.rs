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
//! - Each column whose stored type differs from its type in its table is
//!   listed for the message `join_types` ([`JoinTypes`]), with the rows of
//!   each table that match none.
//! - The result keeps the rules of each table whose rows it holds whole: `x`'s
//!   unless rows of `y` alone are possible, and `y`'s unless rows of `x` alone
//!   are possible, none in a semi and an anti join, which hold no column of
//!   `y`. The rules of `y` read the columns of `y` under their names in the
//!   result. The others are left, and [`JoinRules`] names both.
//! - A column of each table keeps its facts; a column's fact `of` names the
//!   column under its name in the result, and that of a column of `y` whose
//!   column is a key of `y` is dropped.
//!
//! spec: R8/joins#the-result

use super::types::{JoinTypes, TypeChange};
use super::{Given, How, Join, JoinedColumn, Side, Source};
use crate::access::ColumnFacts;
use crate::diagnostic::join_rules::{JoinRule, JoinRules};
use crate::ir::{Bound, CharacterType, DoubleType, FieldType, IntegerType, RuleDef, TableDef};
use crate::metadata::{TableMetadata, declared_facts};

/// One table of a join, as the result reads it: its type, its metadata, and
/// the names of its columns.
pub(super) struct Table<'t> {
    /// The table's type.
    pub def: &'t TableDef,
    /// The table's metadata.
    pub meta: &'t TableMetadata,
    /// The names of its columns, in order.
    pub names: &'t [String],
}

impl Table<'_> {
    /// The declaration of the column `name` in the table's type.
    fn declared(&self, name: &str) -> Option<&crate::ir::ColumnDef> {
        self.def.columns.iter().find(|c| c.name.as_str() == name)
    }

    /// The type that column `i` stores in a raven, `None` for the default of
    /// its kind, and its facts: the declared type and the unit and the
    /// description of a declared column, and the stored type and the facts of
    /// another.
    fn column(&self, i: usize) -> (Option<FieldType>, ColumnFacts) {
        match self.declared(&self.names[i]) {
            Some(c) => (Some(c.ty.clone()), declared_facts(c)),
            None => (
                self.meta.stored_type(i).cloned(),
                self.meta.facts(i).cloned().unwrap_or_default(),
            ),
        }
    }
}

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
}

/// Whether a row of the result may lack a row of `x`, and whether one may
/// lack a row of `y`: the rows of `y` alone of a right and a full join, and
/// the rows of `x` alone of a left and a full join, unless `must_match`
/// requires the other table's rows to match. spec: R8/joins#the-result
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
    let admitted = added.is_empty()
        || (x.open
            && added
                .iter()
                .all(|n| !x.columns.iter().any(|c| c.name.as_str() == *n)));
    rows && admitted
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
/// spec: R8/joins#the-result
pub(super) fn joined_table(
    x: &Table<'_>,
    y: &Table<'_>,
    columns: &[JoinedColumn],
    call: &Join<'_>,
    given: &Given,
    unmatched: Unmatched,
) -> JoinedTable {
    let keeps = keeps_type(x.def, columns, call);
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
                       from: &Option<FieldType>,
                       to: &Option<FieldType>| {
        let Some(from) = from.as_ref().filter(|_| from != to) else {
            return;
        };
        let to = to.clone().or_else(|| {
            crate::metadata::ColumnKind::of(from)
                .and_then(crate::metadata::ColumnKind::default_type)
        });
        if let Some(to) = to {
            changes.push(TypeChange {
                name: c.name.clone(),
                table,
                from: from.clone(),
                to,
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
                let (ty, facts) = x.column(i);
                let stored = if x_filled {
                    optional(ty.clone())
                } else {
                    ty.clone()
                };
                changed(c, Some(Side::X), &ty, &stored);
                (stored, facts)
            }
            Source::Key { x: i, y: j } => {
                let (ty, facts) = x.column(i);
                let stored = if rows_of_y_alone {
                    union(ty.clone(), y.column(j).0)
                } else {
                    ty.clone()
                };
                changed(c, None, &ty, &stored);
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
                changed(c, Some(Side::Y), &ty, &stored);
                (stored, facts)
            }
        };
        b.push(ty, facts);
    }
    // The rules that the rows of each table satisfy, `y`'s under the names of
    // its columns in the result.
    let x_rules = x.meta.rules_with_type(x.def);
    let to = |n: &str| {
        let j = y.names.iter().position(|m| m == n)?;
        y_names[j].filter(|r| *r != n).map(str::to_string)
    };
    let y_rules: Vec<RuleDef> = y
        .meta
        .rules_with_type(y.def)
        .iter()
        .map(|r| crate::rules::rename(r, &to).unwrap_or_else(|| r.clone()))
        .collect();
    let x_kept = !x_filled;
    let y_kept = !call.how.filters() && !y_filled;
    let mut own: Vec<RuleDef> = Vec::new();
    let mut add = |r: &RuleDef| {
        let held = own
            .iter()
            .any(|o| crate::hash::same_rules(std::slice::from_ref(o), std::slice::from_ref(r)));
        if !held {
            own.push(r.clone());
        }
    };
    if x_kept {
        // A value of the type of `x` holds the type's rules in its type.
        let rules = if keeps { x.meta.rules() } else { &x_rules[..] };
        rules.iter().for_each(&mut add);
    }
    if y_kept {
        y_rules.iter().for_each(&mut add);
    }
    let own = if keeps {
        own.into_iter()
            .filter(|r| {
                !x.def.rules.iter().any(|t| {
                    crate::hash::same_rules(std::slice::from_ref(t), std::slice::from_ref(r))
                })
            })
            .collect()
    } else {
        own
    };
    let listed = |table: &str, rules: &[RuleDef]| -> Vec<JoinRule> {
        rules
            .iter()
            .enumerate()
            .map(|(k, r)| JoinRule {
                table: table.to_string(),
                id: r.id.as_ref().map(|n| n.as_str().to_string()),
                position: k + 1,
            })
            .collect()
    };
    let (mut kept, mut left) = (Vec::new(), Vec::new());
    for (table, rules, is_kept) in [("x", &x_rules, x_kept), ("y", &y_rules, y_kept)] {
        let named = listed(table, rules);
        if is_kept {
            kept.extend(named);
        } else {
            left.extend(named);
        }
    }
    JoinedTable {
        keeps_type: keeps,
        meta: b.finish().with_rules(own),
        rules: JoinRules {
            function: "R8::join".to_string(),
            kept,
            left,
        },
        types: JoinTypes {
            function: "R8::join".to_string(),
            given: given.clone(),
            must_match: call.must_match,
            changes,
            x_unmatched: unmatched.x,
            y_unmatched: unmatched.y,
        },
    }
}

/// The optional form of the type `ty`, `None` for the default of its kind,
/// which is optional: the cells of `ty` and the missing cell.
pub fn optional(ty: Option<FieldType>) -> Option<FieldType> {
    ty.map(|t| match t {
        FieldType::Option { .. } => t,
        other => FieldType::Option {
            inner: Box::new(other),
        },
    })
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
/// spec: R8/joins#the-result
pub fn union(a: Option<FieldType>, b: Option<FieldType>) -> Option<FieldType> {
    let (a, b) = (a?, b?);
    let is_option = |t: &FieldType| matches!(t, FieldType::Option { .. });
    let opt = is_option(&a) || is_option(&b);
    let inner = |t: FieldType| match t {
        FieldType::Option { inner } => *inner,
        other => other,
    };
    let (a, b) = (inner(a), inner(b));
    let u = match (a, b) {
        (FieldType::Integer(p), FieldType::Integer(q)) => FieldType::Integer(IntegerType {
            lower: below(p.lower, q.lower),
            upper: above(p.upper, q.upper),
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
    Some(if opt {
        FieldType::Option { inner: Box::new(u) }
    } else {
        u
    })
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
            lower: min.map(Bound::inclusive),
            upper: max.map(Bound::inclusive),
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
