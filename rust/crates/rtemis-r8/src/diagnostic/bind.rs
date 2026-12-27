//! What differs between a column of two tables that do not bind, held as facts
//! and worded in the syntax of the host that states the refusal.

use std::borrow::Cow;

use super::Suggestion;
use super::call::{CallExpr, call, field_type, logical, reference, variable};
use crate::ir::build::with_na;
use crate::ir::notation::{column_notation, notation};
use crate::ir::{FieldType, RuleDef};
use crate::message::group_digits;
use crate::metadata::ColumnKind;
use crate::problem::{Lit, Syntax, and_list, hides_content, listed_names};
use crate::rules::Shown;
use crate::rules::text::text_in;

/// The most levels that the refusal of differing levels lists of each value.
const LISTED_LEVELS: usize = 8;

/// What differs between the column of the first value and that of a later one.
#[derive(Debug, Clone, PartialEq)]
pub enum ColumnDiffers {
    /// The type of each, `None` where the core reads none from the host's column.
    Type(Option<FieldType>, Option<FieldType>),
    /// The levels, each a text or `None` for `NA`.
    Levels {
        /// The first value's.
        first: Vec<Option<String>>,
        /// The later value's.
        found: Vec<Option<String>>,
        /// The first value's type of the column.
        ty: Option<FieldType>,
        /// Whether a type that both values take admits missing cells.
        missing: bool,
    },
    /// The zone of each, `None` for an unset one.
    Zone(Option<String>, Option<String>),
}

/// `(columns, type, flag, syntax) -> call`: the call that gives each of `columns` of the
/// table `x` the type `ty`, with the argument `flag` as `TRUE`: `to_raven()`, or, in a
/// host without ravens, `set()`, of columns that the table's type does not declare. A
/// host whose types admit no missing value takes the type without it.
pub(crate) fn retyped(
    columns: &[String],
    ty: &FieldType,
    flag: Option<&str>,
    s: &dyn Syntax,
) -> Option<CallExpr> {
    let ty = match s.has("R8::double(na)") {
        true => Cow::Borrowed(ty),
        false => ty.split_missing().0,
    };
    let written = field_type(&ty)?;
    let types = CallExpr::record(columns.iter().map(|c| (c.clone(), written.clone())));
    let mut arguments = vec![("x", reference("x")), ("types", types)];
    arguments.extend(flag.map(|f| (f, logical(true))));
    let function = match s.has("R8::to_raven") {
        true => "R8::to_raven",
        false => "R8::set",
    };
    Some(call(function, &arguments))
}

/// `(what, table, flag, syntax) -> suggestion`: the way forward in a host that declares a
/// table's type by a class and has no raven: a class that gives `what`, such as
/// `` `n` the type `r8.type_double()` ``, to which `convert()` takes `table`, with the
/// argument `flag` as `TRUE`.
pub(crate) fn one_class(what: &str, table: &str, flag: Option<&str>, s: &dyn Syntax) -> Suggestion {
    let mut arguments = vec![("", reference("x")), ("", variable("T"))];
    arguments.extend(flag.map(|f| (f, logical(true))));
    Suggestion::words(format!(
        "declare a class `T` that gives {what}, and convert {table} to it with `{}`",
        s.call(&call("R8::convert", &arguments))
    ))
}

/// How two tables of two types come to one type, found where they do not bind.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Fit {
    /// The place, from 1, of the table that converts to the type of the other, and that
    /// type by its qualified name; `None` where neither converts.
    pub converts: Option<(u64, String)>,
    /// The columns that only one of the tables has, or that have two types.
    pub columns: Vec<String>,
}

impl Fit {
    /// The way forward in a host without ravens.
    pub(super) fn repair(&self, s: &dyn Syntax) -> Suggestion {
        if let Some((k, name)) = &self.converts {
            let to = CallExpr::Type(name.clone());
            return Suggestion::call(
                call("R8::convert", &[("", reference("x")), ("", to)]),
                match k {
                    1 => "gives `x`, the first value, the type of the other".to_string(),
                    k => format!("gives `x`, value {k}, the type of the first value"),
                },
            );
        }
        let what = match &self.columns[..] {
            [] => "the columns of both one type".to_string(),
            c => format!("{} one type", and_list(&listed_names(c, s))),
        };
        one_class(&what, "each value", None, s)
    }
}

impl ColumnDiffers {
    /// What differs, as a message names it.
    pub(crate) fn noun(&self) -> &'static str {
        match self {
            ColumnDiffers::Type(..) => "type",
            ColumnDiffers::Levels { .. } => "levels",
            ColumnDiffers::Zone(..) => "zone",
        }
    }

    /// `(difference, sensitive, syntax) -> (first, later)`: the type, the levels, or
    /// the zone of each value as text. Levels are listed up to the first eight, with
    /// the number of all where there are more; where the column is `sensitive`, or
    /// `s` hides values, their number alone is stated.
    pub(crate) fn texts(&self, sensitive: bool, s: &dyn Syntax) -> (String, String) {
        let hidden = sensitive || hides_content(s);
        match self {
            ColumnDiffers::Type(a, b) => {
                let text = |t: &Option<FieldType>| type_text(t.as_ref(), sensitive, s);
                (text(a), text(b))
            }
            ColumnDiffers::Levels { first, found, .. } => {
                (levels_text(first, hidden, s), levels_text(found, hidden, s))
            }
            ColumnDiffers::Zone(a, b) => {
                let text = |z: &Option<String>| match z {
                    Some(n) => s.lit(&Lit::Str(n.clone())),
                    None => "unset".to_string(),
                };
                (text(a), text(b))
            }
        }
    }

    /// The call that resolves the difference of `column`: for two types of one kind, or of
    /// integers and doubles, one type; for two zones, the first value's zone; and for
    /// differing levels, of an unordered
    /// column, the open factor, whose levels each value carries and a bind
    /// combines; for an ordered column whose levels are the first value's in
    /// another order, the first value's type, to which `reorder_levels` re-codes
    /// each value; none for other ordered levels, whose order no call decides, and
    /// for another difference.
    pub(super) fn repair(
        &self,
        column: &str,
        sensitive: bool,
        s: &dyn Syntax,
    ) -> Option<Suggestion> {
        let columns = [column.to_string()];
        let (first, found, ty, missing) = match self {
            ColumnDiffers::Levels {
                first,
                found,
                ty,
                missing,
            } => (first, found, ty, missing),
            ColumnDiffers::Type(a, b) => return one_type(&columns, a.as_ref()?, b.as_ref()?, s),
            ColumnDiffers::Zone(first, _) => {
                let zoned = FieldType::Posixct {
                    zone: Some(first.as_deref()?.into()),
                    round_to_microsecond: false,
                };
                return Some(Suggestion::call(
                    retyped(&columns, &with_na(zoned, true), Some("convert_zones"), s)?,
                    "gives each value's date-times the first value's zone, at the same instants",
                ));
            }
        };
        let (_, ordered) = ty.as_ref()?.factor_parts().unwrap_or_default();
        if !ordered {
            let open = FieldType::FactorOpen {
                ordered: false,
                missing: *missing,
            };
            return Some(Suggestion::call(
                retyped(&columns, &open, None, s)?,
                "declares the column's levels open in each value, which a bind combines",
            ));
        }
        let mut sorted = (first.clone(), found.clone());
        sorted.0.sort_unstable();
        sorted.1.sort_unstable();
        let hidden = sensitive || hides_content(s);
        if hidden || sorted.0 != sorted.1 || first.iter().any(Option::is_none) {
            return None;
        }
        let ty = FieldType::Factor {
            levels: first.iter().flatten().map(|l| Box::from(&**l)).collect(),
            ordered: true,
            missing: *missing,
        };
        Some(Suggestion::call(
            retyped(&columns, &ty, Some("reorder_levels"), s)?,
            "gives each value the first value's order of levels",
        ))
    }
}

/// `(columns, first, found, syntax) -> suggestion`: the call that gives the column of
/// each value one type, where its types are `first` and `found`: that of their kind, and
/// doubles for integers beside doubles; `None` for two other kinds, such as texts and
/// numbers.
fn one_type(
    columns: &[String],
    first: &FieldType,
    found: &FieldType,
    s: &dyn Syntax,
) -> Option<Suggestion> {
    use ColumnKind::{Double, Integer};
    let kind = match (ColumnKind::of(first)?, ColumnKind::of(found)?) {
        (Integer, Double) | (Double, Integer) => Double,
        (a, b) if a == b => a,
        _ => return None,
    };
    Some(Suggestion::call(
        retyped(columns, &kind.default_type()?, None, s)?,
        "gives the column of each value one type",
    ))
}

/// The type `ty` of a column as its call, or, for a factor whose levels are
/// withheld, as its notation with their number; "another type" for none.
fn type_text(ty: Option<&FieldType>, sensitive: bool, s: &dyn Syntax) -> String {
    let factor = |t: &FieldType| matches!(ColumnKind::of(t), Some(ColumnKind::Factor { .. }));
    match ty {
        Some(t) if factor(t) && (sensitive || hides_content(s)) => column_notation(t, sensitive, s),
        // A type of a host whose types admit no missing value has no call.
        Some(t) if !s.has("R8::double(na)") => notation(t, s),
        _ => (ty.and_then(field_type))
            .map_or_else(|| "another type".to_string(), |call| s.call(&call)),
    }
}

/// The levels `all`, or their number alone where they are `hidden`.
fn levels_text(all: &[Option<String>], hidden: bool, s: &dyn Syntax) -> String {
    let n = group_digits(all.len() as u64);
    if hidden {
        return format!("{n} in number");
    }
    let shown = all.iter().take(LISTED_LEVELS).map(|l| match l {
        Some(l) => s.lit(&Lit::Str(l.clone())),
        None => s.shown(&Shown::Missing),
    });
    let shown = shown.collect::<Vec<_>>().join(", ");
    match all.len() > LISTED_LEVELS {
        true => format!("{shown}, ... ({n} levels)"),
        false => shown,
    }
}

/// Each rule of `rules` as a refusal of a bind lists it: its ID, and its
/// condition as the text of the rule dialect in `s`, followed by the condition
/// under which it applies (`x > 0L, where y == 1L`).
pub(crate) fn rule_texts(rules: &[RuleDef], s: &dyn Syntax) -> Vec<(Option<String>, String)> {
    let one = |r: &RuleDef| {
        let text = text_in(&r.invariant, s);
        let text = match &r.when {
            Some(w) => format!("{text}, where {}", text_in(w, s)),
            None => text,
        };
        (r.id.as_ref().map(|n| n.as_str().to_string()), text)
    };
    rules.iter().map(one).collect()
}
