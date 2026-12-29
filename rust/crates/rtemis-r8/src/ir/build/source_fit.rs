//! Whether the values of a workflow that a condition reads, `age >= @min_age`, can fit it, as
//! their types alone state it.
//!
//! The check of an expression reads the contents of its constants: a string compared with a
//! date must be one, and one compared with a factor a level. So the condition is checked with
//! samples of each type in the place of the values, and is refused where no sample fits. A run
//! checks it again with the values.

use super::produced::{Side, present};
use crate::ir::{Double, FieldPath, FieldType, Logic};
use crate::problem::pointer_token;
use crate::rules::RuleError;

/// The strings that stand for one of unknown contents: a word, and each form of a date.
const STRINGS: [&str; 4] = [
    "a",
    "2024-01-01",
    "2024-01-01T00:00:00Z",
    "2024-01-01 00:00:00",
];

/// `(type, levels of the columns read) -> samples`: constants of the type `ty`, as an
/// expression holds its values; `None` for a type whose values no expression holds.
pub(super) fn samples(ty: &FieldType, levels: &[Box<str>]) -> Option<Vec<Logic>> {
    let string = |s: &str| Logic::String(s.into());
    Some(match ty {
        FieldType::Option { inner } | FieldType::AllowMissing { inner } => {
            return samples(inner, levels);
        }
        FieldType::Logical => vec![Logic::Bool(true)],
        FieldType::Integer(_) => vec![Logic::Integer(1)],
        FieldType::Double(_) => [1.0, 0.5].map(|x| Logic::Double(Double::value(x))).into(),
        FieldType::Character(_) => (levels.iter().map(|l| &**l))
            .chain(STRINGS)
            .map(string)
            .collect(),
        FieldType::Date => vec![string(STRINGS[1])],
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => vec![string(STRINGS[2])],
        FieldType::CivilDatetime => vec![string(STRINGS[3])],
        FieldType::Vec { element, .. } if !matches!(**element, FieldType::Vec { .. }) => {
            let items = samples(element, levels)?.into_iter();
            items.map(|x| Logic::Array([x].into())).collect()
        }
        _ => return None,
    })
}

/// Why a value of a workflow is no operand of an expression that reads it.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum NoOperand {
    /// No expression holds a value of its type.
    Type,
    /// It is the value of a `sensitive` field, which a message of the run could show.
    Sensitive,
    /// It is the `skip_missing` of this aggregate, and no logical.
    NotLogical(Box<Logic>),
    /// This part of the expression takes no value of its type.
    Unfit(Box<Logic>),
}

/// Whether a value of `side` can be an operand, whatever expression reads it.
pub(super) fn no_operand(side: &Side<'_>) -> Option<NoOperand> {
    match &side.ty {
        _ if side.sensitive => Some(NoOperand::Sensitive),
        Some(ty) if samples(ty, &[]).is_none() => Some(NoOperand::Type),
        _ => None,
    }
}

/// Whether a value of `side` can be the `skip_missing` of the aggregate `of`, which takes a
/// logical.
pub(super) fn no_flag(side: &Side<'_>, of: &Logic) -> Option<NoOperand> {
    let is_logical = matches!(present(side.ty.as_ref()?), FieldType::Logical);
    (!is_logical).then(|| NoOperand::NotLogical(Box::new(of.clone())))
}

/// What a check with samples found.
pub(super) enum Unfit {
    /// The part `of` takes no value of the type of `source`.
    Source { source: FieldPath, of: Logic },
    /// A part without a value of the workflow is wrong.
    Expression(RuleError),
}

/// `(condition, samples of each value, check) -> refusal`: the first error of `check` where no
/// samples fit the condition. The values take their samples one after another, so that the
/// number of checks is the sum of the numbers of samples.
pub(super) fn unfit(
    condition: &Logic,
    samples: &[(&FieldPath, Vec<Logic>)],
    check: &dyn Fn(&Logic) -> Vec<RuleError>,
) -> Option<Unfit> {
    let errors = |chosen: &[usize]| {
        let sample = |p: &FieldPath| {
            let at = samples.iter().position(|(q, _)| *q == p);
            let at = at.expect("each value has samples");
            Ok::<_, std::convert::Infallible>(samples[at].1[chosen[at]].clone())
        };
        let Ok(tried) = condition.with_sources(&mut { sample });
        check(&tried)
    };
    let mut chosen = vec![0; samples.len()];
    let mut found = errors(&chosen);
    for at in 0..samples.len() {
        let mut best = chosen[at];
        for k in 1..samples[at].1.len() {
            if found.is_empty() {
                return None;
            }
            chosen[at] = k;
            let other = errors(&chosen);
            if other.len() < found.len() {
                (best, found) = (k, other);
            }
        }
        chosen[at] = best;
    }
    let error = found.into_iter().next()?;
    Some(match part_with_source(condition, &error.path) {
        Some((source, of)) => Unfit::Source { source, of },
        None => Unfit::Expression(error),
    })
}

/// The innermost call on the way to `path`, a path of an error below `/invariant`, with the
/// first value of a workflow that it reads; `None` where it reads none.
fn part_with_source(condition: &Logic, path: &str) -> Option<(FieldPath, Logic)> {
    let mut steps = path.strip_prefix("/invariant")?.split('/').skip(1);
    let position = |step: Option<&str>| step?.parse::<usize>().ok();
    let mut at = condition;
    let mut found = None;
    loop {
        if matches!(at, Logic::Call { .. }) {
            let source = at.sources().first().map(|source| (*source).clone());
            found = source.map(|source| (source, at.clone()));
        }
        at = match at {
            Logic::Array(items) => match position(steps.next()).and_then(|i| items.get(i)) {
                Some(x) => x,
                None => return found,
            },
            Logic::Call { op, args } => {
                let is_own = steps.next() == Some(&*pointer_token(op.as_str()));
                let operand = is_own.then(|| position(steps.next())).flatten();
                match operand.and_then(|i| args.get(i)) {
                    Some(x) => x,
                    None => return found,
                }
            }
            Logic::Closure(c) => {
                steps.nth(1);
                c.body()
            }
            _ => return found,
        };
    }
}
