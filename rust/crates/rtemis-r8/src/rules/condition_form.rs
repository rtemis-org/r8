//! The conditions that a filter panel sets: each one question about one column.

use super::reads;
use crate::ir::{Logic, Operator};

/// A condition on one column in the form of a filter panel, which borrows its constants.
#[derive(Debug, Clone, PartialEq)]
pub struct ConditionForm<'a> {
    /// The column.
    pub column: &'a str,
    /// What the condition asks of its cell.
    pub question: Question<'a>,
}

/// What a [`ConditionForm`] asks of a cell.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum Question<'a> {
    /// `age >= 40 && age <= 60`, with at least one of the two ends.
    Range {
        /// The least value.
        least: Option<RangeEnd<'a>>,
        /// The greatest value.
        greatest: Option<RangeEnd<'a>>,
    },
    /// `site == "A"`.
    Equals(&'a Logic),
    /// `site in ["A", "B"]`.
    In {
        /// The values listed, none for `is_missing(site)`.
        values: &'a [Logic],
        /// Whether the cell must be none of them.
        is_negated: bool,
        /// Whether a missing cell is kept.
        or_missing: bool,
    },
    /// `!is_missing(crp)`.
    Present,
    /// `contains(to_lowercase(site), "a.b")`, the characters as they are written.
    Contains {
        /// The string searched for.
        string: &'a str,
        /// Whether the case of letters counts for nothing, as in the lowercase of the cell. The
        /// string is in lowercase then.
        ignores_case: bool,
    },
    /// `matches(site, "^A")`.
    Matches {
        /// The text searched, where it is computed from the cell; `None` for the cell itself.
        text: Option<&'a Logic>,
        /// The regular expression.
        pattern: &'a str,
    },
}

/// An end of a range.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct RangeEnd<'a> {
    /// The constant.
    pub value: &'a Logic,
    /// Whether the end itself is outside the range, `age > 40`.
    pub is_exclusive: bool,
}

/// The name of the column that `l` is.
fn column(l: &Logic) -> Option<&str> {
    match l {
        Logic::Path(p) if p.names().len() == 1 => Some(p.first()),
        _ => None,
    }
}

/// The operator and its operands.
fn call(l: &Logic) -> Option<(Operator, &[Logic])> {
    match l {
        Logic::Call { op, args } => Some((*op, args)),
        _ => None,
    }
}

fn is_value(l: &Logic) -> bool {
    use Logic::{Bool, Double, Integer, String};
    matches!(l, Bool(_) | Integer(_) | Double(_) | String(_))
}

/// The column that `l` asks to be missing.
fn missing(l: &Logic) -> Option<&str> {
    match call(l)? {
        (Operator::IsNa, [cell]) => column(cell),
        _ => None,
    }
}

/// The question of a list.
fn listed(values: &[Logic], is_negated: bool, or_missing: bool) -> Question<'_> {
    Question::In {
        values,
        is_negated,
        or_missing,
    }
}

impl<'a> ConditionForm<'a> {
    /// `condition -> form`: the form of `condition`, `None` for one that asks another question,
    /// such as `crp > 2.0 * age`.
    pub fn of(condition: &'a Logic) -> Option<ConditionForm<'a>> {
        let (column, question) = match call(condition)? {
            (Operator::IsNa, _) => (missing(condition)?, listed(&[], false, true)),
            (Operator::StrictEq, [cell, value]) if is_value(value) => {
                (column(cell)?, Question::Equals(value))
            }
            (Operator::In, [cell, Logic::Array(values)]) if values.iter().all(is_value) => {
                (column(cell)?, listed(values, false, false))
            }
            (Operator::Not, [of]) => match (missing(of), ConditionForm::of(of)?) {
                (Some(column), _) => (column, Question::Present),
                (None, form) => match form.question {
                    Question::In {
                        values,
                        is_negated: false,
                        or_missing: false,
                    } => (form.column, listed(values, true, false)),
                    _ => return None,
                },
            },
            (Operator::Or, [first, Logic::Bool(false)]) => return ConditionForm::of(first),
            (Operator::Or, [first, second]) => {
                let (asked, second) = match missing(first) {
                    Some(asked) => (asked, second),
                    None => (missing(second)?, first),
                };
                let form = ConditionForm::of(second)?;
                match form.question {
                    Question::In {
                        values,
                        is_negated,
                        or_missing: false,
                    } if form.column == asked => (asked, listed(values, is_negated, true)),
                    _ => return None,
                }
            }
            (Operator::And, [first, second]) => {
                let (a, b) = (ConditionForm::of(first)?, ConditionForm::of(second)?);
                match (a.question, b.question) {
                    (
                        Question::Range {
                            least,
                            greatest: None,
                        },
                        Question::Range {
                            least: None,
                            greatest,
                        },
                    ) if a.column == b.column => (a.column, Question::Range { least, greatest }),
                    _ => return None,
                }
            }
            (Operator::Contains, [of, Logic::String(string)]) => {
                let (name, ignores_case) = match (column(of), call(of)) {
                    (Some(name), _) => (name, false),
                    // No lowercase of a cell holds a capital letter.
                    (None, Some((Operator::ToLowercase, [cell])))
                        if **string == *string.to_lowercase() =>
                    {
                        (column(cell)?, true)
                    }
                    _ => return None,
                };
                let question = Question::Contains {
                    string,
                    ignores_case,
                };
                (name, question)
            }
            (Operator::Matches, [of, Logic::String(pattern)]) => {
                let (name, text) = match column(of) {
                    Some(name) => (name, None),
                    None if reads(of).len() == 1 => (first_column(of)?, Some(of)),
                    None => return None,
                };
                (name, Question::Matches { text, pattern })
            }
            (op, [cell, value]) if is_value(value) => {
                let is_exclusive = matches!(op, Operator::Gt | Operator::Lt);
                let end = Some(RangeEnd {
                    value,
                    is_exclusive,
                });
                let (least, greatest) = match op {
                    Operator::Ge | Operator::Gt => (end, None),
                    Operator::Le | Operator::Lt => (None, end),
                    _ => return None,
                };
                (column(cell)?, Question::Range { least, greatest })
            }
            _ => return None,
        };
        Some(ConditionForm { column, question })
    }
}

/// The first column that `l` reads as a whole.
fn first_column(l: &Logic) -> Option<&str> {
    column(l).or_else(|| l.operands().iter().find_map(first_column))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rules::{ExprPlace, NoSession, parse};

    /// A strict end stays one, and a condition of another form has none.
    #[test]
    fn a_condition_has_the_form_of_one_question() {
        let read = |text: &str| parse(text, ExprPlace::Rule, &NoSession).expect(text);
        let l = read("age > 40 && age <= 60");
        let form = ConditionForm::of(&l).expect("a form");
        let end = |value, is_exclusive| {
            Some(RangeEnd {
                value,
                is_exclusive,
            })
        };
        assert_eq!(form.column, "age");
        assert_eq!(
            form.question,
            Question::Range {
                least: end(&Logic::Integer(40), true),
                greatest: end(&Logic::Integer(60), false),
            }
        );
        let l = read("is_missing(site) || !(site in [\"a\"])");
        let form = ConditionForm::of(&l).expect("a form");
        assert_eq!(
            form.question,
            listed(&[Logic::String("a".into())], true, true)
        );
        let l = read("!is_missing(site)");
        let form = ConditionForm::of(&l).expect("a form");
        assert_eq!(form.question, Question::Present);
        for text in [
            "age > 1 && crp < 2",
            "age <= 60 && age > 40",
            "age > crp",
            "is_missing(site) || is_missing(age)",
            "is_missing(site) || !is_missing(site)",
            "!(age > 1)",
            "!!(site in [\"a\"])",
            "visit.age > 1",
            "contains(to_lowercase(site), \"A\")",
            "contains(concat(site, arm), \"a\")",
        ] {
            assert_eq!(ConditionForm::of(&read(text)), None, "{text}");
        }
    }
}
