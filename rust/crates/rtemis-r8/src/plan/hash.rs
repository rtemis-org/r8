//! The plan hash of a call: the SHA-256 of a tagged binary form of the
//! call's arguments, written by the writer of the identity of declarations
//! ([`crate::identity::Form`]) with its conventions: integers little-endian,
//! a count a `u64`, a string its UTF-8 byte length as a `u64` and its bytes,
//! a flag a `u8`, an optional member a `u8` 0 where it is absent and 1
//! followed by the member where it is present, and a digest its 32 bytes.
//!
//! The preimage is the bytes `R8PH`, the plan format (`u32`,
//! [`super::FORMAT`]), the qualified name of the function called (a string,
//! such as `R8::map`), and the call's arguments as the call gives them, a tag
//! (`u8`) of the kind of call first. The columns that a join matches are the
//! one exception: they enter as the call resolves them, so that a call that
//! names the columns its defaults take and the call that omits them give one
//! hash.
//!
//! - 1, a map of a typed function over the items of a list: the typed
//!   function.
//! - 2, a call over a table: the declaration hash of the table's type, the
//!   key columns (a count, then each name), the flag `summary`, the computed
//!   columns (a count, then each name and its expression), and the typed
//!   functions.
//! - 3, a join: the declaration hashes of the types of `x` and of `y`, the
//!   keys of `x` and of `y` (each a count, then each name, `by` from the names
//!   that both tables share where the call gives none, and `by_y` from `by`),
//!   `how`,
//!   `relationship`, and `must_match` by their names (strings), and
//!   `suffix_y` (an optional string).
//! - 6, an as-of join: the members of a join, then the ordered column of `x`
//!   and that of `y` (strings, `asof_y` resolved to the name of `asof` where
//!   the call gives none), the flags `forward` and `exact`
//!   (`allow_exact_matches`), and `max_distance` as the call gives it
//!   (optional): a tag, 1 for an integer (an `i32`), 2 for a double (its
//!   bits, `-0` as `+0`), and 3 for a duration (its value's bits, then its
//!   unit's name).
//! - 7, an overlap join: the members of a join, then the flag `point_in_y`
//!   (the points of `x` in the intervals of `y`, else the intervals of `x`
//!   that hold the points of `y`), the ordered columns of `x` and of `y`
//!   (each a count, then each name: the point, or the start and the end),
//!   and `bounds` by its name.
//! - 4, a pivot: the declaration hash of the table's type, `names_from` (a
//!   string), `values_from` (optional: a count, then each name), the entries
//!   of `aggregates` (optional: a count, then each entry's name, its
//!   expression, and its column type, optional), `by` (optional: a count,
//!   then each name), `separator` (a string), and the typed functions.
//! - 5, an unpivot: the declaration hash of the table's type, the groups (a
//!   count, then each group's value column, an optional string, and its
//!   stacked columns, a count and each name), `names_to` (a string),
//!   `values_to` (an optional string), `labels` (optional: a count, then each
//!   label), the flag `drop_missing`, and `row_order` by its name.
//!
//! Every list is written in the call's order, which is the order of the
//! result's columns and rows: the keys, the computed columns, the value
//! columns, the entries of aggregates, the groups, their stacked columns, and
//! the labels. The typed functions are a set: a count, then each function
//! once, in the order of the UTF-8 bytes of the qualified names, as its
//! qualified name and its hash ([`crate::identity::function_hash`],
//! optional: absent where the lookup holds no declaration of it). An expression is written as the identity
//! form writes a rule's expression, a column type as it writes a field type,
//! and a declaration hash is that of [`crate::identity::declaration_hash`].
//!
//! spec: R8/raven#plans
//! spec: R8/joins#the-plan

use crate::identity::{Digest, Form, Strip, declaration_hash, function_hash};
use crate::ir::{FieldType, Logic};
use crate::name::QualifiedName;
use crate::rules::TypeLookup;

/// The magic bytes of a plan hash's preimage.
pub const MAGIC: &[u8; 4] = b"R8PH";

/// The arguments of a call as its plan hash reads them, one variant for each
/// kind of call.
#[derive(Debug, Clone)]
pub enum Arguments<'a> {
    /// A map of the typed function `typed` over the items of a list.
    List {
        /// The typed function mapped.
        typed: &'a QualifiedName,
    },
    /// A call over a table: a map, a summary, or computed columns.
    Table {
        /// The table's type.
        table: &'a QualifiedName,
        /// The key columns.
        by: &'a [&'a str],
        /// One value for each group.
        summary: bool,
        /// The computed columns, each its name and its expression, in the
        /// call's order.
        expressions: Vec<(&'a str, &'a Logic)>,
        /// The typed functions that the expressions call.
        functions: &'a [QualifiedName],
    },
    /// A join, with its ordered match where it has one.
    Join {
        /// The type of `x`.
        x: &'a QualifiedName,
        /// The type of `y`.
        y: &'a QualifiedName,
        /// The keys of `x`.
        by: &'a [String],
        /// The keys of `y`.
        by_y: &'a [String],
        /// `how`, by its name.
        how: &'a str,
        /// `relationship`, by its name.
        relationship: &'a str,
        /// `must_match`, by its name.
        must_match: &'a str,
        /// The suffix of the columns of `y` whose names `x` holds.
        suffix_y: Option<&'a str>,
        /// The ordered match of an as-of or an overlap join.
        ordered: Option<OrderedMatch<'a>>,
    },
    /// A pivot.
    Pivot {
        /// The table's type.
        x: &'a QualifiedName,
        /// The names column.
        names_from: &'a str,
        /// The value columns.
        values_from: Option<&'a [&'a str]>,
        /// The entries of aggregates, each its name, its expression, and its
        /// column type.
        aggregates: Option<Vec<(&'a str, &'a Logic, Option<&'a FieldType>)>>,
        /// The id columns.
        by: Option<&'a [&'a str]>,
        /// The separator of the new columns' names.
        separator: &'a str,
        /// The typed functions that the aggregates call.
        functions: &'a [QualifiedName],
    },
    /// An unpivot.
    Unpivot {
        /// The table's type.
        x: &'a QualifiedName,
        /// The groups, each its value column, `None` for the one group of a
        /// call without a list, and its stacked columns.
        groups: Vec<(Option<&'a str>, &'a [&'a str])>,
        /// The names column.
        names_to: &'a str,
        /// The value column of one group.
        values_to: Option<&'a str>,
        /// The levels of the names column.
        labels: Option<&'a [&'a str]>,
        /// Whether the rows whose value cells are all missing are dropped.
        drop_missing: bool,
        /// The order of the rows, by its name.
        row_order: &'a str,
    },
}

/// The ordered match of a join as its plan hash reads it: the ordered
/// columns that the call resolves, and the match, with `max_distance` as the
/// call gives it.
#[derive(Debug, Clone, Copy)]
pub enum OrderedMatch<'a> {
    /// An as-of match of the column `x` of `x` and the column `y` of `y`.
    AsOf {
        /// The ordered column of `x`.
        x: &'a str,
        /// The ordered column of `y`.
        y: &'a str,
        /// Whether a row matches the rows of `y` after it.
        forward: bool,
        /// Whether an equal value matches.
        exact: bool,
        /// The greatest distance of a match, as the call gives it.
        max_distance: Option<Distance<'a>>,
    },
    /// An overlap match of points and intervals.
    Overlap {
        /// Whether the points of `x` fall in the intervals of `y`; else the
        /// intervals of `x` hold the points of `y`.
        point_in_y: bool,
        /// The ordered columns of `x`: the point, or the start and the end.
        x: &'a [&'a str],
        /// The ordered columns of `y`.
        y: &'a [&'a str],
        /// `bounds`, by its name.
        bounds: &'a str,
    },
}

/// The greatest distance of an as-of match as the call gives it, with its
/// kind: `30L`, `30`, and 30 days are three plans, and so are 30 days and
/// 720 hours.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Distance<'a> {
    /// An integer.
    Integer(i32),
    /// A double.
    Double(f64),
    /// A duration of `value` units, by the unit's name.
    Duration {
        /// The number of units.
        value: f64,
        /// The unit's name, such as `days`.
        unit: &'a str,
    },
}

/// The preimage of the plan hash of a call of `function` with `args`, the
/// declarations read from `lookup`.
pub fn preimage(function: &str, args: &Arguments<'_>, lookup: &dyn TypeLookup) -> Vec<u8> {
    let mut w = Form::new(MAGIC, Strip::Declaration);
    w.u32(super::FORMAT);
    w.str(function);
    let digest = |w: &mut Form, q: &QualifiedName| w.put_digest(&declaration_hash(q, lookup));
    match args {
        Arguments::List { typed } => {
            w.u8(1);
            functions(&mut w, std::slice::from_ref(*typed), lookup);
        }
        Arguments::Table {
            table,
            by,
            summary,
            expressions,
            functions: fns,
        } => {
            w.u8(2);
            digest(&mut w, table);
            w.strs(by);
            w.flag(*summary);
            w.seq(expressions, |w, (name, expr)| {
                w.str(name);
                w.logic(expr);
            });
            functions(&mut w, fns, lookup);
        }
        Arguments::Join {
            x,
            y,
            by,
            by_y,
            how,
            relationship,
            must_match,
            suffix_y,
            ordered,
        } => {
            w.u8(match ordered {
                None => 3,
                Some(OrderedMatch::AsOf { .. }) => 6,
                Some(OrderedMatch::Overlap { .. }) => 7,
            });
            digest(&mut w, x);
            digest(&mut w, y);
            w.strs(by);
            w.strs(by_y);
            w.str(how);
            w.str(relationship);
            w.str(must_match);
            w.option(*suffix_y, Form::str);
            if let Some(o) = ordered {
                ordered_match(&mut w, o);
            }
        }
        Arguments::Pivot {
            x,
            names_from,
            values_from,
            aggregates,
            by,
            separator,
            functions: fns,
        } => {
            w.u8(4);
            digest(&mut w, x);
            w.str(names_from);
            w.option(*values_from, |w, v| w.strs(v));
            w.option(aggregates.as_deref(), |w, entries| {
                w.seq(entries, |w, (name, expr, ty)| {
                    w.str(name);
                    w.logic(expr);
                    w.option(*ty, Form::field_type);
                });
            });
            w.option(*by, |w, v| w.strs(v));
            w.str(separator);
            functions(&mut w, fns, lookup);
        }
        Arguments::Unpivot {
            x,
            groups,
            names_to,
            values_to,
            labels,
            drop_missing,
            row_order,
        } => {
            w.u8(5);
            digest(&mut w, x);
            w.seq(groups, |w, (name, columns)| {
                w.option(*name, Form::str);
                w.strs(columns);
            });
            w.str(names_to);
            w.option(*values_to, Form::str);
            w.option(*labels, |w, v| w.strs(v));
            w.flag(*drop_missing);
            w.str(row_order);
        }
    }
    w.into_bytes()
}

/// The plan hash of a call of `function` with `args`: `sha256:` and the
/// hexadecimal SHA-256 of its [`preimage`].
pub fn plan_hash(function: &str, args: &Arguments<'_>, lookup: &dyn TypeLookup) -> String {
    Digest::of(&preimage(function, args, lookup)).to_string()
}

/// The ordered part of a join's preimage, after the join's members.
fn ordered_match(w: &mut Form, o: &OrderedMatch<'_>) {
    match *o {
        OrderedMatch::AsOf {
            x,
            y,
            forward,
            exact,
            max_distance,
        } => {
            w.str(x);
            w.str(y);
            w.flag(forward);
            w.flag(exact);
            w.option(max_distance, |w, d| match d {
                Distance::Integer(v) => {
                    w.u8(1);
                    w.i32(v);
                }
                Distance::Double(v) => {
                    w.u8(2);
                    w.double(v);
                }
                Distance::Duration { value, unit } => {
                    w.u8(3);
                    w.double(value);
                    w.str(unit);
                }
            });
        }
        OrderedMatch::Overlap {
            point_in_y,
            x,
            y,
            bounds,
        } => {
            w.flag(point_in_y);
            w.strs(x);
            w.strs(y);
            w.str(bounds);
        }
    }
}

/// The typed functions `fns`, each once, in the order of the UTF-8 bytes of
/// their qualified names, each with its hash where the lookup declares it.
fn functions(w: &mut Form, fns: &[QualifiedName], lookup: &dyn TypeLookup) {
    let mut named: Vec<(String, &QualifiedName)> = fns.iter().map(|f| (f.to_string(), f)).collect();
    named.sort_by(|a, b| a.0.as_bytes().cmp(b.0.as_bytes()));
    named.dedup_by(|a, b| a.0 == b.0);
    w.count(named.len());
    for (name, f) in &named {
        w.str(name);
        let hash = lookup.function_of(f).map(|def| function_hash(def, lookup));
        w.option(hash.as_ref(), Form::put_digest);
    }
}
