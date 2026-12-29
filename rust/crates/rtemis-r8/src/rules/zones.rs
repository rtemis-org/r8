//! The zone of the date-times that an expression over a table's rows gives,
//! fixed when the expression compiles, before any row is evaluated, so that
//! an empty group and a column of missing cells have it too.
//!
//! The zone is that of the operands that can supply the expression's value:
//! a date-time column, the values of `if` (not its conditions), the operands
//! of `min()`, `max()`, `first()`, and `last()`, and a call of a typed
//! function, by its declared return type; and `parse_instant()` and
//! `with_time_zone()` supply the zone that their second argument names, unset without one. A condition, a comparison, a literal, and a grouping key
//! supply none. A column of `type_posixct_open()` supplies the zone that its
//! value's host form holds. Operands of one zone give the expression that
//! zone, and an expression whose operands supply none is unset.
//!
//! Operands of two zones, and a call whose return type is
//! `type_posixct_open()`, whose calls each give a zone of their own, fix no
//! zone, and the expression is refused (`rule_zone`), naming each operand and
//! its zone, unless a declared type decides: the column type that
//! `calc(type = )` states is the result's, its zone included, unless the
//! operands supply one other zone, whose change is refused (`zone_mismatch`),
//! as the check of a vector against that type refuses it, unless the call
//! converts zones, which leaves the column the operands' zone for that check
//! to convert; and
//! `type_posixct_open()`, stated for the result or declared for a parameter
//! of `type_vec()`, takes the operands' one zone and leaves the zone unset
//! where they supply two.

use super::compile::{Cell, Expr, Op};
use super::eval::{Scalar, unwrap_option};
use super::fault::{Fault, Part, Phrase, Shape, name, phrase, typed};
use crate::diagnostic::call::{CallExpr, call, reference};
use crate::ir::{FieldType, Operator};
use crate::name::QualifiedName;

/// The zone of date-times: a name of the IANA database bundled in the crate,
/// or `None` where it is unset.
pub type Zone = Option<Box<str>>;

/// The zone that an operand gives the date-times of an expression.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Supply {
    /// One zone: a column's, or a typed function's declared return type's.
    One(Zone),
    /// The zone of each call: a typed function whose return type is
    /// `type_posixct_open()`.
    Each,
}

impl Supply {
    /// What a value of the declared type `ty` gives: the zone of
    /// `type_posixct()`, each call's zone for `type_posixct_open()`, and
    /// `None` for a type of another kind.
    pub fn from_declared_type(ty: &FieldType) -> Option<Supply> {
        match unwrap_option(ty) {
            FieldType::Posixct { zone, .. } => Some(Supply::One(zone.clone())),
            FieldType::PosixctOpen { .. } => Some(Supply::Each),
            _ => None,
        }
    }
}

/// What decides the zone of an expression's date-times beside its operands.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Decides<'t> {
    /// Nothing: the operands' one zone, refused where they supply two.
    Operands,
    /// The type that `calc(type = )` states for the result, whose zone the
    /// result takes. Where the operands supply one other zone, the result
    /// keeps it under the call's `convert_zones = TRUE`, and is refused
    /// otherwise; `None` where the call has no such argument.
    Stated(&'t Zone, Option<bool>),
    /// A declaration of any zone, `type_posixct_open()`: the operands' one
    /// zone, unset where they supply two.
    Any,
}

impl<'t> Decides<'t> {
    /// What the column type `ty` that `calc(type = )` states decides: its
    /// zone for `type_posixct()`, any zone for `type_posixct_open()`. A
    /// stated type of another kind decides nothing here; the host's check of
    /// the computed column against it refuses the column.
    pub(super) fn from_stated_type(
        ty: Option<&'t FieldType>,
        convert_zones: Option<bool>,
    ) -> Decides<'t> {
        match ty.map(unwrap_option) {
            Some(FieldType::Posixct { zone, .. }) => Decides::Stated(zone, convert_zones),
            Some(FieldType::PosixctOpen { .. }) => Decides::Any,
            _ => Decides::Operands,
        }
    }

    /// What the declared type `ty` of a parameter decides for the cells of
    /// an expression given to it: any zone for `type_vec()` of
    /// `type_posixct_open()`, and nothing for another type, whose zone the
    /// check of the argument compares with the cells'.
    pub(super) fn parameter(ty: &FieldType) -> Decides<'static> {
        match unwrap_option(ty) {
            FieldType::Vec { element, .. }
                if matches!(unwrap_option(element), FieldType::PosixctOpen { .. }) =>
            {
                Decides::Any
            }
            _ => Decides::Operands,
        }
    }
}

/// An operand that supplies a zone, as a refusal names it.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Source {
    /// A column, by its name.
    Column(Box<str>),
    /// A call of a typed function.
    Call(QualifiedName),
    /// `parse_instant()` or `with_time_zone()`.
    Function(Operator),
}

/// The zone of the date-times that `e` gives, from the column types of
/// `cells` and, for a column of `type_posixct_open()`, the zone of its value,
/// `held(k)`; the code and the fault where its operands fix no zone and
/// `decides` decides none (`rule_zone`), and where `decides` states another
/// zone than the one that they supply (`zone_mismatch`). `stateable` is whether
/// the place takes a stated type, which the fault's hint then suggests.
pub(super) fn zone_of(
    e: &Expr,
    cells: &[Cell],
    held: &dyn Fn(usize) -> Zone,
    decides: Decides<'_>,
    stateable: bool,
) -> Result<Zone, (&'static str, Box<Fault>)> {
    let mut found: Vec<(Supply, Source)> = Vec::new();
    collect_supplies(e, cells, held, &mut found);
    if let Decides::Stated(z, convert_zones) = decides {
        return match found.as_slice() {
            [(Supply::One(of), _)] if of != z && convert_zones == Some(true) => Ok(of.clone()),
            [(Supply::One(of), _)] if of != z => Err((
                "zone_mismatch",
                Box::new(other_zone(&found[0], z, convert_zones.is_some())),
            )),
            _ => Ok(z.clone()),
        };
    }
    match found.as_slice() {
        [] => Ok(None),
        [(Supply::One(z), _)] => Ok(z.clone()),
        _ if decides == Decides::Any => Ok(None),
        _ => Err(("rule_zone", Box::new(fault(&found, stateable)))),
    }
}

/// Adds each zone that the operands of `e` supply to `out`, once, with the
/// first operand that supplies it, in the order in which `e` reads them.
fn collect_supplies(
    e: &Expr,
    cells: &[Cell],
    held: &dyn Fn(usize) -> Zone,
    out: &mut Vec<(Supply, Source)>,
) {
    let mut add = |s: Supply, from: Source| {
        if !out.iter().any(|(x, _)| *x == s) {
            out.push((s, from));
        }
    };
    match e {
        Expr::Cell(k) => {
            let s = match Supply::from_declared_type(&cells[*k].ty) {
                Some(Supply::Each) => Some(Supply::One(held(*k))),
                s => s,
            };
            if let Some(s) = s {
                add(s, Source::Column(cells[*k].name.clone()));
            }
        }
        Expr::Call {
            function,
            returns: Some(s),
            ..
        } => add(s.clone(), Source::Call(function.clone())),
        Expr::Op(op @ (Op::ParseInstant | Op::WithTimeZone), xs) => {
            let zone = match xs.get(1) {
                Some(Expr::Lit(Scalar::Zone(zone))) => Some(zone.name().into()),
                _ => None,
            };
            add(Supply::One(zone), Source::Function(op.operator()));
        }
        // The values of `if` are at the odd places and the last; the
        // conditions, at the even places before the last, supply none.
        Expr::If(parts) => {
            for (i, p) in parts.iter().enumerate() {
                if i % 2 == 1 || i + 1 == parts.len() {
                    collect_supplies(p, cells, held, out);
                }
            }
        }
        Expr::Op(Op::Min | Op::Max, xs)
        | Expr::Aggregate {
            op: Op::Min | Op::Max | Op::First | Op::Last,
            operands: xs,
            ..
        } => {
            for x in xs {
                collect_supplies(x, cells, held, out);
            }
        }
        _ => {}
    }
}

/// An operand and the zone that it supplies, as a refusal names them.
fn operand((s, from): &(Supply, Source)) -> Part {
    let who = match from {
        Source::Column(n) => name(&**n),
        Source::Call(q) => typed(q),
        Source::Function(op) => (*op).into(),
    };
    Part::Group(match s {
        Supply::One(Some(z)) => vec![who, " in the zone ".into(), Part::Str(z.to_string())],
        Supply::One(None) => vec![who, " in an unset zone".into()],
        Supply::Each => vec![who, ", whose return type admits any zone".into()],
    })
}

/// The refusal of a stated type of the zone `stated` for an expression whose
/// one zone, `found`, is another. `converts` is whether the call, `R8::set`,
/// takes `convert_zones`, which the hint then names; otherwise the hint leaves
/// the type out, or gives a column the stated zone before the call.
fn other_zone(found: &(Supply, Source), stated: &Zone, converts: bool) -> Fault {
    let expected = match stated {
        Some(z) => phrase!["the zone of the stated type, ", Part::Str(z.to_string())],
        None => phrase!["the zone of the stated type, which is unset"],
    };
    let hint = if converts {
        phrase![
            "convert the date-times to the zone of the stated type, their instants kept, with ",
            Part::Argument("convert_zones", Box::new(CallExpr::from(true))),
            " in ",
            Part::Function("R8::set")
        ]
    } else {
        let mut parts: Vec<Part> = vec![
            "leave ".into(),
            name("type"),
            " out of ".into(),
            Part::Function("R8::calc"),
        ];
        parts.extend(match &found.0 {
            Supply::One(Some(z)) => {
                vec![", which keeps the zone ".into(), Part::Str(z.to_string())]
            }
            _ => vec![", which keeps the unset zone".into()],
        });
        if let Source::Column(column) = &found.1 {
            let (zone, given) = match stated {
                Some(z) => (
                    CallExpr::Text(z.to_string()),
                    vec![" the zone ".into(), Part::Str(z.to_string())],
                ),
                None => (CallExpr::Nothing, vec![" an unset zone".into()]),
            };
            let with = call("R8::with_zone", &[("x", reference(column)), ("zone", zone)]);
            parts.extend([", or give ".into(), name(&**column)]);
            parts.extend(given);
            parts.extend([
                " before the call with ".into(),
                Part::Call(Box::new(with)),
                ", which keeps the instants".into(),
            ]);
        }
        Phrase(parts)
    };
    Fault::wrong(
        Shape::Operand,
        "the date-times of a calculation",
        "must have",
        expected,
    )
    .found(operand(found))
    .hint(hint)
}

/// The refusal of an expression whose operands supply the zones `found`.
fn fault(found: &[(Supply, Source)], stateable: bool) -> Fault {
    let named: Vec<Part> = found.iter().map(operand).collect();
    let hint = if stateable {
        let zone = found
            .iter()
            .find_map(|(s, _)| match s {
                Supply::One(Some(z)) => Some(z.to_string()),
                _ => None,
            })
            .unwrap_or_else(|| "UTC".to_string());
        let stated = call("R8::posixct", &[("zone", CallExpr::Text(zone))]);
        let convert = "convert one operand to the zone of the other";
        let state = phrase![
            "state the zone of the result with ",
            Part::Argument("type", Box::new(stated)),
            " in ",
            Part::Function("R8::calc"),
            ", or ",
            convert,
        ];
        phrase![Part::Where("R8::calc", Box::new([state, phrase![convert]]))]
    } else {
        phrase!["convert one operand to the zone of the other"]
    };
    Fault::required(
        Shape::Operand,
        "the date-times of an expression",
        "must be",
        "in one zone",
    )
    .found(Part::Series(named, "and"))
    .hint(hint)
}
