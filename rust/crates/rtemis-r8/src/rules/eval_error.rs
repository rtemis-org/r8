//! The error of a rule's evaluation ([`EvalError`]): a typed fact about the
//! value that a rule reads, worded in a host's syntax when a message is
//! written ([`EvalError::sentence`]), as a [`super::Fault`] is for a rule
//! that does not compile.
//!
//! An operator is named as rule text writes it ([`super::text::operator_in`]),
//! and a value found as a diagnosis shows it ([`Shown`]): bounded, written by
//! [`Syntax::shown`], and withheld where the rule reads a `sensitive` field
//! ([`EvalError::withhold`]).

use super::diagnose::Shown;
use super::text::operator_in;
use crate::access::Form;
use crate::diagnostic::messages::string_literal;
use crate::ir::{FieldPath, Logic, Operator};
use crate::message::{group_digits, in_backticks};
use crate::problem::{Segment, Syntax};

/// Why an expression has no value: the same cause in a rule of a value, in a
/// row of a table, and in a computed column.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Undefined {
    /// A division of 0 by 0.
    DivisionByZero,
    /// `sqrt` of a negative number.
    NegativeRoot,
    /// A logarithm of a negative number, and `log1p` of a number below -1.
    NegativeLog,
    /// A remainder of a division by 0.
    RemainderByZero,
    /// A floored division of an integer by 0, whose result has no integer.
    IntegerDivisionByZero,
    /// A negative number to a power that is not a whole number.
    NegativePower,
    /// A calculation with infinite values that has no result, such as `Inf - Inf`.
    InfiniteValues,
    /// A mean, a median, or a quantile of no numbers.
    NoNumbers,
    /// A standard deviation or a variance of fewer than two numbers.
    TooFewNumbers,
    /// A correlation of fewer than two rows, or of a column whose numbers are all equal.
    NoCorrelation,
    /// An integer outside `-2147483647..=2147483647`, from `as_integer` or
    /// from a sum, difference, or product of integers.
    IntegerOverflow,
    /// `as_integer` of a number that is not whole.
    NotWhole,
    /// `as_integer` of `NaN`.
    IntegerOfNan,
    /// `parse_double` of a text that is not a number.
    NotNumber,
    /// `parse_date` of a text that is not a date in the form that the call reads.
    NotDate,
    /// `parse_logical` of a text that is none of the strings that the call reads.
    NotLogical,
    /// `parse_instant` or `parse_civil_datetime` of a text that is no date-time.
    NotDateTime,
    /// `parse_instant` without a zone, of a date-time without an offset.
    LacksOffset,
    /// `parse_civil_datetime` of a date-time with an offset.
    HasOffset,
    /// `parse_instant` of a clock reading that the zone of the call skips.
    SkippedReading,
    /// `parse_instant` of a clock reading that the zone of the call has twice.
    RepeatedReading,
    /// A text to read that is empty or holds white space alone.
    EmptyText,
    /// `require_nonmissing` of a missing value.
    MissingValue,
}

impl Undefined {
    /// The cause's name, such as `division_by_zero`.
    pub fn name(self) -> &'static str {
        match self {
            Undefined::DivisionByZero => "division_by_zero",
            Undefined::NegativeRoot => "negative_root",
            Undefined::NegativeLog => "negative_log",
            Undefined::RemainderByZero => "remainder_by_zero",
            Undefined::IntegerDivisionByZero => "integer_division_by_zero",
            Undefined::NegativePower => "negative_power",
            Undefined::InfiniteValues => "infinite_values",
            Undefined::NoNumbers => "no_numbers",
            Undefined::TooFewNumbers => "too_few_numbers",
            Undefined::NoCorrelation => "no_correlation",
            Undefined::IntegerOverflow => "integer_overflow",
            Undefined::NotWhole => "not_whole",
            Undefined::IntegerOfNan => "integer_of_nan",
            Undefined::NotNumber => "not_number",
            Undefined::NotDate => "not_date",
            Undefined::NotLogical => "not_logical",
            Undefined::NotDateTime => "not_datetime",
            Undefined::LacksOffset => "lacks_offset",
            Undefined::HasOffset => "has_offset",
            Undefined::SkippedReading => "skipped_reading",
            Undefined::RepeatedReading => "repeated_reading",
            Undefined::EmptyText => "empty_text",
            Undefined::MissingValue => "missing_value",
        }
    }

    /// The cause of the name `name` ([`Undefined::name`]).
    pub fn from_name(name: &str) -> Option<Undefined> {
        [
            Undefined::DivisionByZero,
            Undefined::NegativeRoot,
            Undefined::NegativeLog,
            Undefined::RemainderByZero,
            Undefined::IntegerDivisionByZero,
            Undefined::NegativePower,
            Undefined::InfiniteValues,
            Undefined::NoNumbers,
            Undefined::TooFewNumbers,
            Undefined::NoCorrelation,
            Undefined::IntegerOverflow,
            Undefined::NotWhole,
            Undefined::IntegerOfNan,
            Undefined::NotNumber,
            Undefined::NotDate,
            Undefined::NotLogical,
            Undefined::NotDateTime,
            Undefined::LacksOffset,
            Undefined::HasOffset,
            Undefined::SkippedReading,
            Undefined::RepeatedReading,
            Undefined::EmptyText,
            Undefined::MissingValue,
        ]
        .into_iter()
        .find(|u| u.name() == name)
    }

    /// The cause in words, the same in every syntax, such as `division of 0
    /// by 0`.
    pub fn text(self) -> &'static str {
        match self {
            Undefined::DivisionByZero => "division of 0 by 0",
            Undefined::NegativeRoot => "the square root of a negative number",
            Undefined::NegativeLog => "the logarithm of a negative number",
            Undefined::RemainderByZero => "the remainder of a division by 0",
            Undefined::IntegerDivisionByZero => "the division of an integer by 0",
            Undefined::NegativePower => "a negative number to a fractional power",
            Undefined::InfiniteValues => "a calculation with an infinite value that has no result",
            Undefined::NoNumbers => "there are no numbers to summarize",
            Undefined::TooFewNumbers => "the spread of fewer than two numbers",
            Undefined::NoCorrelation => {
                "a correlation of fewer than two rows, or of a column whose numbers are all equal"
            }
            Undefined::IntegerOverflow => {
                "an integer outside the range from -2,147,483,647 to 2,147,483,647"
            }
            Undefined::NotWhole => "an integer made of a number that is not whole",
            Undefined::IntegerOfNan => "an integer made of NaN",
            Undefined::NotNumber => "a string that is not a number",
            Undefined::NotDate => "a string that does not read as a date",
            Undefined::NotLogical => "a string that does not read as true or false",
            Undefined::NotDateTime => "a string that does not read as a date and a time",
            Undefined::LacksOffset => "a date-time without an offset from UTC",
            Undefined::HasOffset => "a date-time with an offset from UTC",
            Undefined::SkippedReading => "a clock time that the time zone skips",
            Undefined::RepeatedReading => "a clock time that occurs twice in the time zone",
            Undefined::EmptyText => "an empty string",
            Undefined::MissingValue => "a missing value where one is required",
        }
    }

    /// What an expression of one value must have in place of a result with this error,
    /// after "must have"; `None` where the error itself says what is wrong.
    pub fn requirement(self) -> Option<&'static str> {
        match self {
            Undefined::NotNumber => Some("a string that holds a number, such as \"5.4\""),
            Undefined::NotDate => Some(
                "a string that holds a date, such as \"2026-01-31\", or a date in the form that its argument `date_format` states",
            ),
            Undefined::NotLogical => Some(
                "a string that is one of `true_strings` or `false_strings`, or `true` or `false` without them",
            ),
            Undefined::NotDateTime => {
                Some("a string that holds a date and a time, such as \"2026-01-31 10:00\"")
            }
            Undefined::LacksOffset => {
                Some("a date-time with its offset, such as \"2026-01-31 10:00Z\"")
            }
            Undefined::HasOffset => {
                Some("a date-time without an offset, such as \"2026-01-31 10:00\"")
            }
            Undefined::SkippedReading | Undefined::RepeatedReading => {
                Some("a clock time that occurs once in the time zone")
            }
            Undefined::EmptyText => Some("a string that is not empty"),
            _ => None,
        }
    }

    /// What to do about this error, in the same words for every expression: about `NaN`
    /// given to `as_integer()`, and about a missing value given to `require_nonmissing()`.
    pub fn remedy(self, s: &dyn Syntax) -> Option<String> {
        match self {
            Undefined::IntegerOfNan => {
                Some("make NaN missing first, with `nan_to_missing()`".to_string())
            }
            Undefined::MissingValue => Some(format!(
                "replace each missing value first, as in `x {} 0`",
                operator_in(Operator::Coalesce, s)
            )),
            _ => None,
        }
    }

    /// The operation that alone has this error and what it was given, where these say all.
    pub(crate) fn given(self) -> Option<(Operator, &'static str)> {
        match self {
            Undefined::IntegerOfNan => Some((Operator::AsInteger, "NaN")),
            Undefined::MissingValue => Some((Operator::RequireNonmissing, "a missing value")),
            _ => None,
        }
    }

    /// The sentence of this error where it says all without the operands: that of
    /// `as_integer()` of `NaN`, and of `require_nonmissing()` of a missing value.
    pub fn sentence(self, s: &dyn Syntax) -> Option<String> {
        let (op, given) = self.given()?;
        let function = in_backticks(&operator_in(op, s));
        Some(match op {
            Operator::AsInteger => {
                format!("{function} must be given a whole number, not {given}.")
            }
            _ => format!("{function} must be given a value, not a missing one."),
        })
    }

    /// `(operation, operands) -> sentence`: the sentence of this error of `op` over
    /// `operands`, constants all, which `written` writes; `None` where the operands say no
    /// more than the cause.
    pub(crate) fn over(
        self,
        op: Operator,
        operands: &[Logic],
        written: &str,
        s: &dyn Syntax,
    ) -> Option<String> {
        if self == Undefined::IntegerOverflow {
            let result = match (op, operands) {
                (Operator::AsInteger, [Logic::Double(x)]) => x.get() as i128,
                (_, [Logic::Integer(a), Logic::Integer(b)]) => {
                    let (a, b) = (i128::from(*a), i128::from(*b));
                    match op {
                        Operator::Add => a + b,
                        Operator::Sub => a - b,
                        Operator::Mul => a * b,
                        _ => return None,
                    }
                }
                _ => return None,
            };
            let digits = group_digits(u64::try_from(result.unsigned_abs()).ok()?);
            let written = in_backticks(written);
            return Some(match result > 0 {
                true => format!(
                    "{written} gave {digits}, which is too large for an integer. The largest is 2,147,483,647."
                ),
                false => format!(
                    "{written} gave -{digits}, which is too small for an integer. The smallest is -2,147,483,647."
                ),
            });
        }
        if self == Undefined::DivisionByZero {
            return None;
        }
        let [Logic::String(given), ..] = operands else {
            return None;
        };
        let takes = match (self, decimal_comma(given)) {
            (Undefined::NotNumber, Some(meant)) => format!(
                "a string that holds a number, such as {}",
                string_literal(s, &meant)
            ),
            _ => self.requirement()?.to_string(),
        };
        Some(format!(
            "{} must be given {takes}, not {}.",
            in_backticks(&operator_in(op, s)),
            string_literal(s, given)
        ))
    }
}

/// `text -> text`: a number written with a comma for its point, with the point: `39.1` for
/// `39,1`. `None` for another text, and for `1,234`, whose comma can group its digits.
fn decimal_comma(text: &str) -> Option<String> {
    let (whole, part) = text.trim().split_once(',')?;
    let is_number = |x: &str| !x.is_empty() && x.bytes().all(|b| b.is_ascii_digit());
    let is_whole = is_number(whole.strip_prefix(['-', '+']).unwrap_or(whole));
    (is_whole && is_number(part) && part.len() != 3).then(|| format!("{whole}.{part}"))
}

/// A position of an expression that takes a logical.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Condition {
    /// The condition of an `if`.
    If,
    /// The condition of `all()` or `any()`, for one element.
    Quantifier,
    /// An operand of `&&`.
    And,
    /// An operand of `||`.
    Or,
    /// The operand of `!`.
    Not,
    /// A rule's invariant.
    Invariant,
    /// A rule's `when` condition.
    When,
}

impl Condition {
    fn text(self, s: &dyn Syntax) -> String {
        match self {
            Condition::If => "an `if` condition".to_string(),
            Condition::Quantifier => "a quantifier's condition".to_string(),
            Condition::And => format!("an operand of `{}`", operator_in(Operator::And, s)),
            Condition::Or => format!("an operand of `{}`", operator_in(Operator::Or, s)),
            Condition::Not => format!("the operand of `{}`", operator_in(Operator::Not, s)),
            Condition::Invariant => "a rule's invariant".to_string(),
            Condition::When => "a rule's `when` condition".to_string(),
        }
    }
}

/// What an operator takes, as its error states it after the operator.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Takes {
    /// Numbers.
    Numbers,
    /// An array of numbers; the value found is the array.
    NumberArray,
    /// An array of numbers; the value found is an element of the array.
    NumberElements,
    /// An array.
    Array,
    /// Arrays.
    Arrays,
    /// A string.
    String,
    /// An instant, a date-time with a time zone.
    Instant,
    /// Two instants.
    Instants,
    /// Two dates or two instants, which `days_between()` and
    /// `years_between()` take.
    TwoTimes,
    /// A date-time that a clock reads: a civil date-time, or an instant in a stated zone.
    ClockTime,
    /// A factor.
    Factor,
    /// One value, as a factor of one cell.
    OneValue,
    /// A table or a matrix.
    TableOrMatrix,
    /// A matrix.
    Matrix,
    /// A table.
    Table,
    /// Strings, numbers, dates, and date-times, which `concat()` joins.
    Joinable,
    /// An array, which `%in%` searches.
    Searchable,
    /// An array, whose elements `length()` counts.
    Countable,
    /// An array whose elements are scalars or arrays of them, which
    /// `n_distinct()` compares; the value found is an element of the array.
    Elements,
}

impl Takes {
    fn text(self, s: &dyn Syntax) -> &'static str {
        match self {
            Takes::Numbers => "must take numbers",
            Takes::NumberArray | Takes::NumberElements => "must take an array of numbers",
            Takes::Array => "must take an array",
            Takes::Arrays => "must take arrays",
            Takes::String => "must take a string",
            Takes::Instant => "must take a date-time",
            Takes::Instants => "must take two date-times",
            Takes::TwoTimes => "must take two dates or two date-times",
            Takes::ClockTime => {
                "must take a civil date-time, or a date-time whose time zone is stated"
            }
            Takes::Factor if s.has_type_text() => "must take a categorical column",
            Takes::Factor => "must take a factor",
            Takes::OneValue => "must take one value",
            Takes::TableOrMatrix => "must take a table or a matrix",
            Takes::Matrix => "must take a matrix",
            Takes::Table => "must take a table",
            Takes::Joinable => "must join strings, numbers, dates, and date-times",
            Takes::Searchable => "must search a list or a vector",
            Takes::Countable => "must count the elements of an array",
            Takes::Elements => "must take an array whose elements are scalars or arrays",
        }
    }
}

/// An operation outside the place that reads it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Misplaced {
    /// `.x` outside `all()` and `any()`.
    Element,
    /// `.result` outside a guarantee.
    Result,
    /// A cell, which the rows of a table give.
    Cell,
    /// An aggregate of the rows of a table, such as `n()`.
    Aggregate(Operator),
}

/// The error of a rule's evaluation over a value: a failure that compilation
/// does not exclude, such as a division by zero or an operand of another
/// kind than its operator takes in a field of `type_semi_structured()`.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum EvalError {
    /// An operand that its operator does not take.
    Operand {
        /// The operator.
        op: Operator,
        /// What the operator takes.
        takes: Takes,
        /// The operand, or the element of it, found.
        found: Shown,
    },
    /// Two values without an order between them.
    Incomparable {
        /// The left operand.
        left: Shown,
        /// The right operand.
        right: Shown,
    },
    /// An array whose elements have no order, read by `non_increasing()` or
    /// `non_decreasing()`: a missing element, or elements of kinds without
    /// an order.
    Unordered,
    /// A condition whose value is not a logical.
    NotLogical {
        /// The condition.
        at: Condition,
        /// The value found.
        found: Shown,
    },
    /// A value that a quantifier reads as a collection and that is none.
    NotCollection(Shown),
    /// A value that `is_variant()` reads and that is no value of an enum.
    NotVariant(Shown),
    /// A map that holds no string in the member that names the variant.
    NoVariantMember(String),
    /// A value of an enum outside the lookup, as a map whose member that
    /// names the variant is unknown.
    UnknownEnum,
    /// The probability of `quantile()`: a number from 0 to 1.
    Probability(Shown),
    /// An aggregate without a value: of an empty array, or a spread (`sd()`,
    /// `var()`) of one number.
    NoValue {
        /// The aggregate.
        op: Operator,
        /// The array holds one number.
        one: bool,
    },
    /// An operation without a value ([`Undefined`]).
    Undefined(Undefined),
    /// An operation outside the place that reads it.
    Misplaced(Misplaced),
    /// A value whose host form does not read as its type: the problem of its
    /// form.
    Read(Form),
    /// A column that no type declares and the table does not have.
    NoColumn {
        /// The path of the table; empty where it is an element's.
        table: Vec<Segment>,
        /// The column.
        column: String,
    },
    /// The value of a computed field of another kind than a scalar or an
    /// array of scalars.
    Computed {
        /// The computed field.
        field: String,
        /// The type of the value found, described.
        found: Shown,
    },
}

/// `(rule's invariant, aggregate without a value) -> invariant`: the invariant that also
/// holds for an array too short for its aggregates, `length(x) == 0 || mean(x) > 0.0`;
/// `None` where they read other arrays than one that a path names, or the items of an array
/// that are not missing.
pub(crate) fn admitting_empty(invariant: &Logic) -> Option<Logic> {
    use Operator as O;
    fn aggregates<'l>(e: &'l Logic, out: &mut Vec<(Operator, &'l Logic)>) {
        if let Logic::Call { op, args } = e
            && let Some(of) = args.first()
            && (matches!(op, O::Mean | O::Median | O::Sd | O::Variance | O::Quantile)
                || matches!(op, O::First | O::Last)
                || (matches!(op, O::Min | O::Max) && args.len() == 1))
        {
            out.push((*op, of));
        }
        e.body().operands().iter().for_each(|x| aggregates(x, out));
    }
    let mut found = Vec::new();
    aggregates(invariant, &mut found);
    let (_, of) = *found.first()?;
    if !matches!(of, Logic::Path(_)) || found.iter().any(|(_, x)| *x != of) {
        return None;
    }
    let length = crate::ir::build::call(O::Length, vec![of.clone()]);
    let is_spread = |(op, _): &(Operator, &Logic)| matches!(op, O::Sd | O::Variance);
    let (op, n) = match found.iter().any(is_spread) {
        true => (O::Lt, 2),
        false => (O::StrictEq, 0),
    };
    let short = crate::ir::build::call(op, vec![length, Logic::Integer(n)]);
    Some(crate::ir::build::call(
        O::Or,
        vec![short, invariant.clone()],
    ))
}

/// A value found, as an error of evaluation writes it: an array by its number
/// of elements, and every other value by [`Syntax::shown`].
fn found_text(x: &Shown, s: &dyn Syntax) -> String {
    match x {
        Shown::Length(1) => "an array of 1 element".to_string(),
        Shown::Length(n) => format!("an array of {} elements", crate::message::group_digits(*n)),
        x => s.shown(x),
    }
}

impl EvalError {
    /// The sentence of the error in the syntax `s`, without a final period,
    /// as [`super::Fault::sentence`] writes a rule's fault.
    pub fn sentence(&self, s: &dyn Syntax) -> String {
        let op = |o: Operator| format!("`{}`", operator_in(o, s));
        match self {
            EvalError::Operand {
                op: o,
                takes,
                found,
            } => {
                let mut t = format!("{} {}, not ", op(*o), takes.text(s));
                if *takes == Takes::NumberElements {
                    t.push_str("the element ");
                }
                t.push_str(&found_text(found, s));
                if *o == Operator::Length && matches!(found, Shown::String { .. }) {
                    t.push_str("; ");
                    t.push_str(&op(Operator::Nchar));
                    t.push_str(" counts a string's characters");
                }
                t
            }
            EvalError::Incomparable { left, right } => format!(
                "cannot compare {} and {}",
                found_text(left, s),
                found_text(right, s)
            ),
            EvalError::Unordered => {
                "an ordered array holds numbers, dates, or date-times".to_string()
            }
            EvalError::NotLogical { at, found } => {
                format!(
                    "{} must be a logical, not {}",
                    at.text(s),
                    found_text(found, s)
                )
            }
            EvalError::NotCollection(found) => {
                format!("{} is not a collection", found_text(found, s))
            }
            EvalError::NotVariant(found) => {
                format!("{} is not a value of the enum", found_text(found, s))
            }
            EvalError::NoVariantMember(m) => format!(
                "a map without a string in {} is not a value of the enum",
                s.name(m)
            ),
            EvalError::UnknownEnum => {
                "the variant of an enum outside the lookup cannot be read".to_string()
            }
            EvalError::NoColumn { table, column } => {
                let name = s.name(column);
                // The expression that asks for the column, where the path of
                // the table is one that a rule writes.
                let names = table.iter().map(|x| match x {
                    Segment::Field(n) | Segment::Key(n, _) => Some(n.clone()),
                    _ => None,
                });
                match names.collect::<Option<Vec<String>>>() {
                    Some(mut path) if !path.is_empty() => {
                        let at = crate::diagnostic::problems::plain(&s.path(table)).to_string();
                        path.push(column.clone());
                        let read = FieldPath::new(&path).map_or(Logic::Null, Logic::Path);
                        let asked = Logic::Call {
                            op: Operator::IsNull,
                            args: vec![read].into(),
                        };
                        format!(
                            "`{at}` has no column {name}; a rule that begins with {} holds for a table without it",
                            crate::message::in_backticks(&format!(
                                "{} ||",
                                super::text::text_in(&asked, s)
                            ))
                        )
                    }
                    _ => format!("the table has no column {name}"),
                }
            }
            EvalError::Probability(found) => format!(
                "the probability of {} must be a number from 0 to 1, not {}",
                op(Operator::Quantile),
                found_text(found, s)
            ),
            EvalError::NoValue { op: o, one } => format!(
                "{} of {} has no value",
                op(*o),
                if *one { "one number" } else { "an empty array" }
            ),
            EvalError::Undefined(u) => u.text().to_string(),
            EvalError::Misplaced(Misplaced::Element) => {
                "`.x` is read inside `all()` or `any()`".to_string()
            }
            EvalError::Misplaced(Misplaced::Result) => "`.result` is read in `ensures`".to_string(),
            EvalError::Misplaced(Misplaced::Cell) => {
                "a cell is read by the rows of a table".to_string()
            }
            EvalError::Misplaced(Misplaced::Aggregate(o)) => {
                format!("{} reads the rows of a table", op(*o))
            }
            EvalError::Read(f) => f.sentence(s),
            EvalError::Computed { field, found } => format!(
                "computed field {} must take a scalar or an array of scalars, not {}",
                s.name(field),
                found_text(found, s)
            ),
        }
    }

    /// Withholds every value that the error found ([`Shown::Sensitive`]), for
    /// a rule that reads a `sensitive` field: the error states the operator
    /// and the kind it takes, and no value.
    pub fn withhold(&mut self) {
        match self {
            EvalError::Operand { found, .. }
            | EvalError::NotLogical { found, .. }
            | EvalError::NotCollection(found)
            | EvalError::NotVariant(found)
            | EvalError::Probability(found) => *found = Shown::Sensitive,
            EvalError::Incomparable { left, right } => {
                *left = Shown::Sensitive;
                *right = Shown::Sensitive;
            }
            EvalError::Read(f) => f.withhold(),
            EvalError::Unordered
            | EvalError::NoVariantMember(_)
            | EvalError::UnknownEnum
            | EvalError::NoColumn { .. }
            | EvalError::NoValue { .. }
            | EvalError::Undefined(_)
            | EvalError::Misplaced(_)
            | EvalError::Computed { .. } => {}
        }
    }
}

impl From<Form> for Box<EvalError> {
    fn from(f: Form) -> Box<EvalError> {
        Box::new(EvalError::Read(f))
    }
}

impl From<Undefined> for Box<EvalError> {
    fn from(u: Undefined) -> Box<EvalError> {
        Box::new(EvalError::Undefined(u))
    }
}

#[cfg(test)]
mod tests {
    use crate::rules::{ExprPlace, NoSession, admitting_empty, parse, text};

    /// The rule that a message suggests where an aggregate has no value for a short array.
    #[test]
    fn a_rule_over_a_short_array_is_suggested_with_a_test_of_its_length() {
        for (rule, expected) in [
            ("mean(x) > 0.0", Some("length(x) == 0 || mean(x) > 0.0")),
            (
                "max(x) - min(x) < 5",
                Some("length(x) == 0 || max(x) - min(x) < 5"),
            ),
            ("sd(x) < mean(x)", Some("length(x) < 2 || sd(x) < mean(x)")),
            // The test of one array leaves the other without a value.
            ("mean(x) < mean(y)", None),
            ("mean(x, skip_missing = true) > 0.0", None),
            ("all(folds, |f| mean(f) > 0.0)", None),
            ("sum(x) > 0.0", None),
        ] {
            let read = |t: &str| parse(t, ExprPlace::Rule, &NoSession).unwrap();
            let made = admitting_empty(&read(rule));
            assert_eq!(made.as_ref().map(text::text).as_deref(), expected, "{rule}");
            assert_eq!(made, expected.map(read), "{rule}");
        }
    }
}
