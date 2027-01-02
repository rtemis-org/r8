//! Compilation of a JSONLogic expression against the fields in scope.
//!
//! Compiling binds every path, `val`, to a field and its static type,
//! checks each operator's operands, checks units, and checks variant names,
//! so a rule's mistakes are declaration errors. The result is a typed tree
//! that `eval` runs.

mod elapsed;
mod names;

use std::sync::Arc;

use regex::Regex;

use super::NanMeaning;
use super::calc::{Kind, kind_of};
use super::correlation::Coefficient;
use super::date_format::{DateFormat, FormatFault};
use super::date_parts::{TimePart, TimeUnit};
use super::eval::Scalar;
use super::fault::{
    Among, Doc, Example, ExprPlace, Fault, Part, Phrase, Shape, count, expr, name, phrase, typed,
};
use super::guarantee::{KeptPart, reads_arguments_alone};
use super::read::{ClosureFault, ReadFault};
use super::read_text::LogicalStrings;
use super::rewrite::{ReferenceFault, Replacement, Rewrite, group_of, matches_empty};
use super::shapes::{ArrayShape, Reading, reading};
use super::ty::{Members, Ty, TypeLookup, VariantFields, members};
use super::zones::{Decides, Supply, Zone, zone_of};
use crate::access::{valid_date, valid_posixct};
use crate::canonical::{date_days, datetime_micros};
use crate::emit::number_text;
use crate::ir::logic::RESULT;
use crate::ir::{
    Double, Element, FieldDef, FieldPath, FieldType, Logic, Operator, ReturnType, Spelling, TypeDef,
};
use crate::name::QualifiedName;
use rtemis_r8_parser::{Form, r8_spelling};

/// A problem in a rule expression, located by a JSON Pointer into the
/// expression.
#[derive(Debug, Clone, PartialEq)]
pub struct RuleError {
    /// A stable code, such as `rule_field`.
    pub code: &'static str,
    /// A JSON Pointer into the expression.
    pub path: String,
    /// What the expression gets wrong, boxed so that a result of an error stays
    /// small.
    pub fault: Box<Fault>,
}

impl RuleError {
    /// The error of the code `code`, an entry of
    /// [`RULE_CODES`](crate::diagnostic::catalog::RULE_CODES), at `path`.
    pub fn new(code: &'static str, path: impl Into<String>, fault: Fault) -> RuleError {
        debug_assert!(
            crate::diagnostic::catalog::RULE_CODES.contains(&code),
            "the code `{code}` is not an entry of RULE_CODES"
        );
        RuleError {
            code,
            path: path.into(),
            fault: Box::new(fault),
        }
    }

    /// The sentence of the error's fault in the syntax `s`.
    pub fn message(&self, s: &dyn crate::problem::Syntax) -> String {
        self.fault.sentence(s)
    }
}

/// Where a path starts.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Root {
    /// The value the rule belongs to: a struct, a variant, or a table row.
    Data,
    /// The element of an enclosing `all()` or `any()`, by the count of the
    /// quantifiers between the path and its own: 0 is the nearest.
    Element(u8),
    /// The function's value, `.result` in a guarantee.
    Result,
}

/// One step of a bound path.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Step {
    /// A field of a struct or an enum value, or a member of a value of
    /// unknown type, with its position among the fields of the struct that
    /// the compile finds: the rule's scope at the root, or the struct type of
    /// a nested value; `None` through an enum or a value of unknown type.
    /// The evaluator reads the member at the position and confirms its name,
    /// and finds it by name otherwise.
    Field(String, Option<u32>),
    /// A key of a `btree_map()`.
    Key(String),
    /// A column of a table.
    Column(String),
    /// A key of an `index_map()`, whose JSON is an array of `{"name",
    /// "value"}` pairs.
    OrderedKey(String),
}

/// How a quantifier reads the elements of its collection.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Collection {
    /// A JSON array (`vec()`).
    Array,
    /// An array of `{"name", "value"}` pairs (`index_map()`); the element
    /// is the value.
    IndexMap,
    /// A JSON object (`btree_map()`); the element is each member's value.
    BtreeMap,
    /// Unknown until run time: an array's items or an object's values.
    Dynamic,
}

/// How a value names its enum variant.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum VariantTag {
    /// An enum of unit variants: the value is the variant name.
    UnitOnly,
    /// An enum with a struct or newtype variant: the value is an object whose
    /// tag member holds the variant name.
    Member(String),
    /// The enum is not in the lookup.
    Unknown,
}

/// Operators that take evaluated operands.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Op {
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
    Not,
    Add,
    Sub,
    Mul,
    Div,
    FloorMod,
    FloorDiv,
    /// `FloorMod` of integers, which have no `NaN`: a remainder by 0 is an error.
    IntegerMod,
    /// `FloorDiv` of integers, which have no `NaN`: a division by 0 is an error.
    IntegerDiv,
    Min,
    Max,
    In,
    Cat,
    Length,
    Subset,
    IsSubsequence,
    NonIncreasing,
    NonDecreasing,
    Floor,
    Ceiling,
    Round,
    Nrow,
    Ncol,
    Dim,
    Colnames,
    Rownames,
    ColumnTypes,
    Abs,
    Sum,
    Nchar,
    Mean,
    Sqrt,
    Log,
    Exp,
    Pow,
    Median,
    /// `n()`: the rows of a table or of a group.
    N,
    /// `count(cond)`: the rows where the condition is true.
    Count,
    /// `sd(x)`: the sample standard deviation, over n − 1.
    Sd,
    /// `var(x)`: the sample variance, over n − 1.
    Variance,
    /// `quantile(x, p)`: R's type 7.
    Quantile,
    /// `n_distinct(x)`: the distinct values, the missing cells one value.
    NDistinct,
    /// `na_count(x)`: the missing cells.
    NaCount,
    /// `n_nonmissing(x)`: the cells that are not missing.
    NNonmissing,
    /// `first(x)`: the cell of the first row.
    First,
    /// `last(x)`: the cell of the last row.
    Last,
    Log10,
    Log2,
    Log1p,
    Sign,
    Trunc,
    /// `nan_to_missing(x)`: the number `x`, and a missing value for `NaN`.
    NanToMissing,
    /// `omit_missing(x)` of an array: its items that are not missing. Over the cells of a
    /// column it is the `skip` of the aggregate that reads them.
    OmitMissing,
    /// The error of `require_nonmissing(x)`, in the place of a missing `x`. It takes no
    /// operand.
    Required,
    /// `in_bounds(p, n)` of one position: `p` from 0 names one of `n`
    /// elements, `0 <= p < n`.
    InBounds,
    /// `as_integer(x)`: `x`, a whole number within R's integers
    /// (`-2147483647..=2147483647`), as an integer; another number has no
    /// value. The compiler also wraps each sum, difference, and product of
    /// integers in it, so that a result outside R's integers is an error of
    /// its row, as R's missing integer is never computed.
    AsInteger,
    /// `as_double(x)`: `x` as a double; compiled as `x` itself, of the type
    /// of a double.
    AsDouble,
    /// `contains(x, part)`, `starts_with(x, prefix)`, `ends_with(x, suffix)`,
    /// and `matches(x, pattern)`: the second operand is a string of the row, or
    /// the constants, compiled ([`Scalar::Sought`]).
    Contains,
    StartsWith,
    EndsWith,
    Matches,
    /// `trim(x)`: `x` without the white space at both ends.
    Trim,
    /// `to_lowercase(x)` and `to_uppercase(x)`: `x` in one case.
    ToLowercase,
    ToUppercase,
    /// `replace(x, from, to)`, `replace_matches(x, pattern, to)`,
    /// `extract_match(x, pattern, group = )`, and
    /// `extract_part(x, separator, position)`: the second operand holds the constants,
    /// compiled ([`Scalar::Rewrite`]), and a third one is the string of the row that
    /// `replace()` writes.
    Replace,
    ReplaceMatches,
    ExtractMatch,
    ExtractPart,
    /// `parse_double(x)`: the number that the string `x` writes.
    ParseDouble,
    /// `parse_date(x, date_format = )`: the date that the string `x` writes, whose format
    /// is a compiled constant ([`Scalar::DateFormat`]).
    ParseDate,
    /// `parse_logical(x, true_strings = , false_strings = )`: the logical that the string `x`
    /// writes, whose strings are one compiled constant ([`Scalar::LogicalStrings`]).
    ParseLogical,
    /// `parse_instant(x, time_zone = )`: the instant that the string `x` writes, whose zone
    /// is a compiled constant ([`Scalar::Zone`]).
    ParseInstant,
    /// `parse_civil_datetime(x)`: the civil date-time that the string `x` writes.
    ParseCivilDatetime,
    /// `cor(x, y, coefficient = )`: the correlation of two columns over the rows of a
    /// group. Its third operand is the constant `"spearman"`, or absent for Pearson's.
    Cor,
    /// `rank(x)`: the place of each cell of a column in ascending order among the rows of
    /// a group, a value for each row.
    Rank,
    /// `row_number()`: the place of each row among the rows of a group, in their order.
    RowNumber,
    /// `with_time_zone(x, time_zone)`: the instant `x`, whose zone is a compiled constant
    /// ([`Scalar::Zone`]).
    WithTimeZone,
    /// `date(x)`, `hour(x)`, and the other parts of a time: of an instant, whose zone is a
    /// compiled constant ([`Scalar::Zone`]), of a civil date-time, without one, or of a date.
    Part(TimePart),
    /// `minutes_between(start, end)`, `hours_between()`, `days_between()`, and
    /// `years_between()`: the time from an instant or a date to another, in the unit. The
    /// years between two instants have the zone as a third operand ([`Scalar::Zone`]).
    Between(TimeUnit),
}

impl Op {
    /// Whether the operation can be an error for operands of the types that it takes
    /// ([`can_fail`]). The sum, the difference, and the product of integers stand in
    /// [`Op::AsInteger`], which can.
    pub(super) fn can_fail(self) -> bool {
        match self {
            Op::Eq | Op::Ne | Op::Lt | Op::Le | Op::Gt | Op::Ge | Op::Not | Op::In => false,
            Op::Add | Op::Sub | Op::Mul | Op::Abs | Op::Sign | Op::Exp | Op::AsDouble => false,
            Op::Floor | Op::Ceiling | Op::Round | Op::Trunc | Op::NanToMissing => false,
            Op::OmitMissing => false,
            Op::Required => true,
            Op::Length | Op::Subset | Op::IsSubsequence | Op::InBounds => false,
            Op::Nrow | Op::Ncol | Op::Dim | Op::Colnames | Op::Rownames => false,
            Op::Cat | Op::Nchar | Op::Trim | Op::ToLowercase | Op::ToUppercase => false,
            Op::Contains | Op::StartsWith | Op::EndsWith | Op::Matches => false,
            Op::Replace | Op::ReplaceMatches | Op::ExtractMatch | Op::ExtractPart => false,
            Op::Div | Op::FloorMod | Op::FloorDiv | Op::AsInteger => true,
            Op::IntegerMod | Op::IntegerDiv => true,
            Op::Sqrt | Op::Log | Op::Log10 | Op::Log2 | Op::Log1p | Op::Pow => true,
            Op::ParseDouble | Op::ParseDate | Op::ParseLogical => true,
            Op::ParseInstant | Op::ParseCivilDatetime => true,
            Op::WithTimeZone | Op::Part(_) | Op::Between(_) => false,
            // Of an empty array, or of one without an order.
            Op::Min | Op::Max | Op::Sum | Op::Mean | Op::Median | Op::Sd | Op::Variance => true,
            Op::Quantile | Op::NDistinct | Op::NaCount | Op::NNonmissing => true,
            Op::First | Op::Last => true,
            Op::N | Op::Count | Op::Cor | Op::Rank | Op::RowNumber => true,
            Op::NonIncreasing | Op::NonDecreasing => true,
            // Its columns can be of types that the core does not know.
            Op::ColumnTypes => true,
        }
    }

    /// The operator of the dialect that the operation evaluates, by which an
    /// error names it ([`super::text::operator_in`]): `min()` and `max()` for
    /// the extremes of an array and of operands alike.
    pub(super) fn operator(self) -> crate::ir::Operator {
        use crate::ir::Operator as O;
        match self {
            Op::Eq => O::StrictEq,
            Op::Ne => O::StrictNe,
            Op::Lt => O::Lt,
            Op::Le => O::Le,
            Op::Gt => O::Gt,
            Op::Ge => O::Ge,
            Op::Not => O::Not,
            Op::Add => O::Add,
            Op::Sub => O::Sub,
            Op::Mul => O::Mul,
            Op::Div => O::Div,
            Op::FloorMod | Op::IntegerMod => O::FloorMod,
            Op::FloorDiv | Op::IntegerDiv => O::FloorDiv,
            Op::Min => O::Min,
            Op::Max => O::Max,
            Op::In => O::In,
            Op::Cat => O::Cat,
            Op::Length => O::Length,
            Op::Subset => O::Subset,
            Op::IsSubsequence => O::IsSubsequence,
            Op::NonIncreasing => O::NonIncreasing,
            Op::NonDecreasing => O::NonDecreasing,
            Op::Floor => O::Floor,
            Op::Ceiling => O::Ceiling,
            Op::Round => O::Round,
            Op::Nrow => O::Nrow,
            Op::Ncol => O::Ncol,
            Op::Dim => O::Dim,
            Op::Colnames => O::Colnames,
            Op::Rownames => O::Rownames,
            Op::ColumnTypes => O::ColumnTypes,
            Op::Abs => O::Abs,
            Op::Sum => O::Sum,
            Op::Nchar => O::Nchar,
            Op::Mean => O::Mean,
            Op::Sqrt => O::Sqrt,
            Op::Log => O::Log,
            Op::Exp => O::Exp,
            Op::Pow => O::Pow,
            Op::Median => O::Median,
            Op::N => O::N,
            Op::Count => O::Count,
            Op::Sd => O::Sd,
            Op::Variance => O::Variance,
            Op::Quantile => O::Quantile,
            Op::NDistinct => O::NDistinct,
            Op::NaCount => O::NaCount,
            Op::NNonmissing => O::NNonmissing,
            Op::First => O::First,
            Op::Last => O::Last,
            Op::Log10 => O::Log10,
            Op::Log2 => O::Log2,
            Op::Log1p => O::Log1p,
            Op::Sign => O::Sign,
            Op::Trunc => O::Trunc,
            Op::NanToMissing => O::NanToMissing,
            Op::OmitMissing => O::OmitMissing,
            Op::Required => O::RequireNonmissing,
            Op::InBounds => O::InBounds,
            Op::AsInteger => O::AsInteger,
            Op::AsDouble => O::AsDouble,
            Op::Contains => O::Contains,
            Op::StartsWith => O::StartsWith,
            Op::EndsWith => O::EndsWith,
            Op::Matches => O::Matches,
            Op::Trim => O::Trim,
            Op::ToLowercase => O::ToLowercase,
            Op::ToUppercase => O::ToUppercase,
            Op::Replace => O::Replace,
            Op::ReplaceMatches => O::ReplaceMatches,
            Op::ExtractMatch => O::ExtractMatch,
            Op::ExtractPart => O::ExtractPart,
            Op::ParseDouble => O::ParseDouble,
            Op::ParseDate => O::ParseDate,
            Op::ParseLogical => O::ParseLogical,
            Op::ParseInstant => O::ParseInstant,
            Op::ParseCivilDatetime => O::ParseCivilDatetime,
            Op::Cor => O::Cor,
            Op::Rank => O::Rank,
            Op::RowNumber => O::RowNumber,
            Op::WithTimeZone => O::WithTimeZone,
            Op::Part(part) => part.operator(),
            Op::Between(unit) => unit.operator(),
        }
    }
}

/// The type of a number read from a string, which holds the double nearest to it.
const PARSED: Ty = Ty::Number {
    unit: None,
    exact: true,
    int: false,
};

/// `op` of the date-time `written` in a zone given as an example.
fn read_in_zone(op: Operator, written: &Logic) -> Logic {
    let zoned = vec![written.clone(), Logic::String("Europe/Oslo".into())];
    let zoned = crate::ir::build::call(Operator::WithTimeZone, zoned);
    crate::ir::build::call(op, vec![zoned])
}

/// Whether `op` reads a part of a date, such as `year()`, which a date holds as well as a
/// date-time.
fn of_date(op: Operator) -> bool {
    matches!(
        op,
        Operator::Year
            | Operator::Month
            | Operator::Day
            | Operator::Weekday
            | Operator::WeekdayName
            | Operator::MonthName
    )
}

/// The type of a whole number that a function reads, such as `hour()`.
const WHOLE: Ty = Ty::Number {
    unit: None,
    exact: true,
    int: true,
};

/// `percentage -> (percentage, part)`: the hundredth of `p`, whose decimal digits are
/// those of `p`: 0.975 for 97.5.
fn hundredth(p: f64) -> Option<(f64, Double)> {
    let part = format!("{p}e-2").parse().ok()?;
    Some((p, Double::constant(part).ok()?))
}

/// Whether an expression is the missing constant, or arithmetic of constants of
/// which one is missing, such as `-NA` and `NA + 1`.
fn missing_constant(e: &Expr) -> bool {
    match e {
        Expr::Lit(Scalar::Null) => true,
        Expr::Op(
            Op::Add
            | Op::Sub
            | Op::Mul
            | Op::Div
            | Op::FloorMod
            | Op::FloorDiv
            | Op::IntegerMod
            | Op::IntegerDiv,
            args,
        ) => {
            args.iter()
                .all(|a| matches!(a, Expr::Lit(_)) || missing_constant(a))
                && args.iter().any(missing_constant)
        }
        _ => false,
    }
}

/// Whether `e`, an operand of the comparison `op`, is the constant `NaN`, or the list of an
/// `in` that holds it.
fn compares_nan(op: Op, e: &Expr) -> bool {
    let is_nan = |x: &Scalar| matches!(x, Scalar::Num(x) if x.is_nan());
    match e {
        Expr::Lit(Scalar::Array(items)) => op == Op::In && items.iter().any(is_nan),
        Expr::Lit(x) => is_nan(x),
        _ => false,
    }
}

/// A column of the table whose rows an expression reads.
#[derive(Debug, Clone, PartialEq)]
pub struct Cell {
    /// The column's name.
    pub name: Box<str>,
    /// The column's type.
    pub ty: FieldType,
    /// The cells are not shown.
    pub sensitive: bool,
}

/// The count of the unknown names of a call whose nearest column was sought.
#[derive(Debug, Default)]
pub(crate) struct Nearest(std::cell::Cell<usize>);

impl Nearest {
    /// Whether the next unknown name is one of the first ten.
    pub(crate) fn seeks_next(&self) -> bool {
        self.0.set(self.0.get() + 1);
        self.0.get() <= 10
    }
}

/// The columns of the table whose rows an expression reads.
pub trait RowScope {
    /// The column `name` and its unit, `None` where there is none of the name,
    /// and an error where its cells do not read.
    fn column(
        &self,
        name: &str,
    ) -> Option<Result<(Cell, Option<String>), super::rows::TableNotRead>>;
    /// The names of the columns, in order.
    fn names(&self) -> Box<dyn Iterator<Item = &str> + '_>;
    /// Whether the error of a further name that is no column names the nearest
    /// column. Each search reads every name, so a scope of the columns of a wide
    /// table answers `true` for the first errors of a call alone.
    fn seeks_nearest(&self) -> bool {
        true
    }
    /// The zone of the date-times that the column `name` holds, for a column
    /// of `type_posixct_open()`: the zone that its value's host form states,
    /// `None` where it is unset or where the form states none, as a JSON
    /// document, written in UTC (`Access::datetime_zone()`).
    fn held_zone(&self, _name: &str) -> Zone {
        None
    }
    /// The levels of the factor that the column `name` holds, in their order, for a
    /// column of `type_factor_open()`: `None` where no value is read, and where the
    /// host form lists the levels in another order than theirs.
    fn held_levels(&self, _name: &str) -> Option<Vec<Box<str>>> {
        None
    }
    /// The meaning of a `NaN` in the expressions that read the columns.
    fn nan_meaning(&self) -> NanMeaning {
        NanMeaning::Core
    }
}

/// The cell of the declared column `f`, and its unit.
pub(crate) fn declared_cell(f: &crate::ir::FieldDef) -> (Cell, Option<String>) {
    let cell = Cell {
        name: f.name.as_str().into(),
        ty: f.ty.clone(),
        sensitive: f.sensitive,
    };
    (cell, f.unit.as_deref().map(str::to_string))
}

impl<C: crate::ir::Column> RowScope for &[C] {
    fn column(
        &self,
        name: &str,
    ) -> Option<Result<(Cell, Option<String>), super::rows::TableNotRead>> {
        let f = self
            .iter()
            .map(|c| c.field())
            .find(|f| f.name.as_str() == name)?;
        Some(Ok(declared_cell(f)))
    }

    fn names(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        Box::new(self.iter().map(|c| c.field().name.as_str()))
    }
}

impl Expr {
    /// `a ?? b`: `if (!is.na(a)) a else b`, which [`Expr::as_or_else`] reads back.
    fn or_else(a: Expr, b: Expr) -> Expr {
        let is_known = Expr::Op(Op::Not, vec![Expr::IsNa(Box::new(a.clone()))]);
        Expr::If(vec![is_known, a, b])
    }

    /// The operands of `a ?? b`, and `None` for another expression.
    pub(crate) fn as_or_else(&self) -> Option<(&Expr, &Expr)> {
        let Expr::If(xs) = self else { return None };
        let [Expr::Op(Op::Not, test), a, b] = &xs[..] else {
            return None;
        };
        matches!(&test[..], [Expr::IsNa(x)] if **x == *a).then_some((a, b))
    }
}

/// A compiled expression.
#[derive(Debug, Clone, PartialEq)]
pub enum Expr {
    Lit(Scalar),
    Var {
        root: Root,
        steps: Vec<Step>,
    },
    If(Vec<Expr>),
    And(Vec<Expr>),
    Or(Vec<Expr>),
    Op(Op, Vec<Expr>),
    /// A cell of the row: the column's place among those that the rule reads.
    Cell(usize),
    /// `mean`, `sum`, `median`, `min`, `max`, `n`, or `count` over all rows of
    /// every operand, or over the rows of each group, which is one value, or `rank` or
    /// `row_number`, which is one value for each row; `at` is its place among the rule's.
    /// `skip` leaves out the missing cells (`na.rm = TRUE`).
    Aggregate {
        op: Op,
        operands: Vec<Expr>,
        at: usize,
        skip: bool,
    },
    /// A call of a typed function over all rows, or over the rows of each
    /// group, of one value of `kind`; `at` is its place among the rule's
    /// aggregates and calls.
    Call {
        function: QualifiedName,
        args: Vec<CallArg>,
        kind: Kind,
        at: usize,
        /// For a return type of date-times, the zone that the calls give
        /// ([`super::zones`]).
        returns: Option<Supply>,
    },
    /// `is.null(x)`: a presence test, which does not count as a read.
    IsNull(Box<Expr>),
    /// `is.na(x)`: missing.
    IsNa(Box<Expr>),
    /// `is.nan(x)`: `NaN`, and false of a missing value.
    IsNan(Box<Expr>),
    IsVariant {
        value: Box<Expr>,
        variant: String,
        tag: VariantTag,
    },
    /// `levels(x)`; `declared` holds the levels a factor type declares.
    Levels {
        value: Box<Expr>,
        declared: Option<Box<[Box<str>]>>,
    },
    /// `all()`, or `any()`, of `condition` over the elements of `collection`.
    Quantifier {
        all: bool,
        collection: Box<Expr>,
        kind: Collection,
        condition: Box<Expr>,
        /// The condition can be an error for an element ([`can_fail`]), so that every
        /// element is read after the one that decides: the error then stands whatever the
        /// order of the elements.
        reads_every: bool,
    },
    /// A part of a guarantee that reads arguments alone, at its place among the
    /// kept parts of the function's guarantees: at the exit of a call, the value
    /// kept from its entry, and elsewhere the value of the part.
    Kept {
        at: usize,
        part: Arc<Expr>,
    },
}

/// Whether `e`, over operands of known types, can be an error for some values, as the
/// condition of a quantifier: a division by zero, an integer outside the range, a root, a
/// logarithm, or a power that is undefined, a summary of an empty array, and a value whose
/// type its host states, such as a column that no type declares. A comparison, a test, and
/// an operation on strings always give a value or a missing one. Every variant is listed,
/// so that a new one answers.
fn can_fail(e: &Expr) -> bool {
    match e {
        Expr::Lit(_) => false,
        Expr::Var { steps, .. } => steps.iter().any(|s| match s {
            Step::Field(_, _) | Step::Key(_) | Step::OrderedKey(_) => false,
            Step::Column(_) => true,
        }),
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) => xs.iter().any(can_fail),
        Expr::Op(op, xs) => op.can_fail() || xs.iter().any(can_fail),
        Expr::IsNull(x) | Expr::IsNa(x) | Expr::IsNan(x) => can_fail(x),
        Expr::Quantifier {
            collection,
            condition,
            ..
        } => can_fail(collection) || can_fail(condition),
        Expr::Kept { part, .. } => can_fail(part),
        Expr::IsVariant { .. } | Expr::Levels { .. } => true,
        Expr::Cell(_) | Expr::Aggregate { .. } | Expr::Call { .. } => true,
    }
}

/// Whether arithmetic computed the number `x`, so that a double among its
/// operands makes it inexact: an operation that rounds, a root, a logarithm,
/// and a power included, or one of the operations that give one of their
/// operands, such as `abs()`, `min()`, and `if`, over a number so computed.
fn rounds(x: &Expr) -> bool {
    match x {
        Expr::Op(op, operands) | Expr::Aggregate { op, operands, .. } => match op {
            Op::Add
            | Op::Sub
            | Op::Mul
            | Op::Div
            | Op::Pow
            | Op::Sum
            | Op::Mean
            | Op::Median
            | Op::Sd
            | Op::Variance
            | Op::Quantile
            | Op::Cor
            | Op::Sqrt
            | Op::Log
            | Op::Log10
            | Op::Log2
            | Op::Log1p
            | Op::Exp
            | Op::Between(_) => true,
            Op::Abs
            | Op::NanToMissing
            | Op::Min
            | Op::Max
            | Op::FloorMod
            | Op::IntegerMod
            | Op::First
            | Op::Last => operands.iter().any(rounds),
            _ => false,
        },
        // Conditions and values alternate, and the last operand is the value
        // of no condition.
        Expr::If(parts) => parts
            .iter()
            .enumerate()
            .any(|(i, p)| (i % 2 == 1 || i + 1 == parts.len()) && rounds(p)),
        Expr::Kept { part, .. } => rounds(part),
        _ => false,
    }
}

/// The argument of one parameter of a call of a typed function.
#[derive(Debug, Clone, PartialEq)]
pub struct CallArg {
    /// The parameter's name.
    pub name: Box<str>,
    /// What the call gives it.
    pub value: ArgValue,
}

/// What a call gives a parameter.
#[derive(Debug, Clone, PartialEq)]
pub enum ArgValue {
    /// For a parameter of `vec(T)` or a factor, the cells of an expression in
    /// the rows of the group, of `kind`.
    Cells {
        /// The expression of each row.
        expr: Expr,
        /// The kind of its cells.
        kind: Kind,
        /// For cells of date-times, their zone ([`super::zones`]); `None`
        /// where it is unset, and for cells of another kind.
        zone: Zone,
    },
    /// For a scalar parameter, a constant.
    Constant(Logic),
    /// The parameter's constant default, a literal of its type, which the
    /// call omits.
    Default(Box<crate::ir::Literal>),
}

/// What the names of an expression are.
#[derive(Clone, Copy)]
enum Names<'a> {
    /// The fields of a value.
    Fields(&'a [FieldDef]),
    /// The columns of a table, whose cells a row reads; `aggregates` admits
    /// the operators over all rows.
    Columns {
        columns: &'a dyn RowScope,
        aggregates: bool,
    },
}

/// How a field that a path of a rule names holds no value, as its type
/// states it.
#[derive(Clone, Copy, PartialEq, Eq)]
enum NoValue {
    /// The missing value: a field of an atomic type or of a factor type that
    /// admits it, and an element of one.
    Missing,
    /// An absent field: `optional()` of a type whose value is a whole object.
    Absent,
    /// A column of a table that a path reads as a vector of cells.
    Cells,
    /// The type admits both or neither, or states nothing.
    Unstated,
}

impl NoValue {
    fn of(ty: &FieldType) -> Self {
        match ty {
            t if t.admits_missing() => NoValue::Missing,
            FieldType::Option { inner } if !inner.admits_missing() => NoValue::Absent,
            _ => NoValue::Unstated,
        }
    }
}

struct Compiler<'a> {
    lookup: &'a dyn TypeLookup,
    names: Names<'a>,
    /// How the field of the latest path compiled holds no value.
    no_value: NoValue,
    /// The zone that the field of the latest path compiled gives its instants, `None` for a
    /// value of another type and for an element.
    supply: Option<Supply>,
    /// The types of the elements of the quantifiers around the expression, the
    /// nearest last.
    elements: Vec<Ty>,
    /// The expression reads a value whose type its host states, for which an operation
    /// can be an error.
    reads_open: bool,
    /// The type of the function's value, which `.result` names in a
    /// guarantee; `None` in every other expression.
    result: Option<&'a FieldType>,
    /// The parts of a function's guarantees that read arguments alone, each
    /// once; empty in every other expression.
    kept: Vec<KeptPart>,
    /// The expression being compiled lies in a part of `kept`.
    in_kept: bool,
    errors: Vec<RuleError>,
    /// The columns that the expression reads.
    cells: Vec<Cell>,
    /// The position of each column of `cells` by its name, once `cells` holds
    /// more than [`crate::name_index::SCAN_LEN`] columns; `cells` is scanned
    /// before.
    cell_index: Option<hashbrown::HashMap<Box<str>, usize>>,
    /// The number of aggregates and calls.
    aggregates: usize,
    /// Each aggregate that keeps its missing cells, by its place among the
    /// aggregates and calls, as the condition writes it.
    kept_missing: Vec<(usize, Logic)>,
    /// The aggregate being compiled, whose operand calls `omit_missing()` within a
    /// calculation, with that call around the whole operand.
    omitting_whole: Option<Logic>,
    /// The expression may call typed functions.
    calls: bool,
    /// The operands of doubles that a comparison, `is_missing()`, or an aggregate that
    /// leaves the missing values out reads ([`doubles_tested`]); `None` where nothing asks
    /// for them.
    doubles: Option<Vec<*const Logic>>,
    /// Whether these operands compile with `nan_to_missing()` around them
    /// ([`NanMeaning::R`]).
    nan_is_missing: bool,
    /// Where the expression stands, which words the suggestions of a fault.
    place: ExprPlace,
}

/// Whether an expression reads a cell.
fn reads_cell(e: &Expr) -> bool {
    match e {
        Expr::Cell(_) | Expr::Aggregate { .. } | Expr::Call { .. } => true,
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) | Expr::Op(_, xs) => xs.iter().any(reads_cell),
        Expr::IsNa(x) | Expr::IsNan(x) | Expr::IsNull(x) => reads_cell(x),
        _ => false,
    }
}

/// What gives an expression a value for each row.
#[derive(Clone, Copy)]
enum EachRow {
    /// A cell of the column at this place among the cells of the expression.
    Cell(usize),
    /// `row_number()`.
    Number,
}

/// Whether an expression has a value for each row: it reads a cell outside an aggregate,
/// or gives the numbers of the rows.
pub(crate) fn has_value_of_each_row(e: &Expr) -> bool {
    each_row(e).is_some()
}

/// The first part of an expression that gives it a value for each row.
fn each_row(e: &Expr) -> Option<EachRow> {
    match e {
        Expr::Cell(k) => Some(EachRow::Cell(*k)),
        Expr::Aggregate {
            op: Op::RowNumber, ..
        } => Some(EachRow::Number),
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) | Expr::Op(_, xs) => {
            xs.iter().find_map(each_row)
        }
        Expr::IsNa(x) | Expr::IsNan(x) | Expr::IsNull(x) => each_row(x),
        // `rank()` reads the cells of the group and gives a value for each row.
        Expr::Aggregate {
            op: Op::Rank,
            operands,
            ..
        } => operands.iter().find_map(each_row),
        _ => None,
    }
}

/// The levels that the type of a column declares.
fn levels(ty: &FieldType) -> Option<&[Box<str>]> {
    match ty.present() {
        FieldType::Factor { levels, .. } => Some(levels),
        _ => None,
    }
}

/// The words of the messages of a comparison by levels, and of `rank()`, for the types of
/// its operands.
const FACTOR: Part = Part::TypeWords(["a factor", "a categorical column"]);
const ORDERED_FACTOR: Part = Part::TypeWords(["an ordered factor", "an ordinal column"]);
const ORDERED_FACTORS: Part = Part::TypeWords(["ordered factors", "ordinal columns"]);
const UNORDERED_FACTOR: Part = Part::TypeWords([
    "a factor whose levels have no order",
    "a categorical column whose levels have no order",
]);
const DECLARE_ORDER: Part = Part::TypeWords([
    "declare the factor as ordered, if its levels have an order",
    "declare the column as ordinal, if its levels have an order",
]);

/// Whether `==` compares values of the types `a` and `b`, which `in`,
/// `subset()`, and `disjoint()` ask of their items too.
fn compatible(a: &Ty, b: &Ty) -> bool {
    match (a, b) {
        (Ty::ColumnTypes, x) | (x, Ty::ColumnTypes) => *x == Ty::ColumnTypes,
        (Ty::Any | Ty::SemiStructured, _) | (_, Ty::Any | Ty::SemiStructured) => true,
        (Ty::Dyn(_) | Ty::Subtype(_), Ty::Dyn(_) | Ty::Subtype(_) | Ty::Named(_))
        | (Ty::Named(_), Ty::Dyn(_) | Ty::Subtype(_)) => true,
        (Ty::Array(x), Ty::Array(y)) => compatible(x, y),
        (Ty::Factor { .. }, Ty::Array(x)) | (Ty::Array(x), Ty::Factor { .. }) => {
            compatible(x, &Ty::String)
        }
        (Ty::Number { .. }, Ty::Number { .. }) => true,
        (Ty::Map { value: x, .. }, Ty::Map { value: y, .. }) => compatible(x, y),
        (Ty::Matrix(x), Ty::Matrix(y)) => compatible(x, y),
        (Ty::Named(x), Ty::Named(y)) => x == y,
        // Two logicals, strings, dates, date-times, factors, or tables.
        _ => std::mem::discriminant(a) == std::mem::discriminant(b),
    }
}

/// The type of a constant, `Any` for the missing constant, which equals
/// nothing.
fn type_of_constant(x: &Scalar) -> Ty {
    match x {
        Scalar::Null => Ty::Any,
        Scalar::Bool(_) => Ty::Bool,
        Scalar::Num(x) => Ty::Number {
            unit: None,
            exact: is_exact_literal(*x),
            int: false,
        },
        Scalar::Str(_) => Ty::String,
        Scalar::Date(_) => Ty::Date,
        Scalar::DateTime(_) => Ty::Posixct,
        Scalar::Civil(_) => Ty::Civil,
        Scalar::Array(xs) => Ty::Array(Box::new(xs.first().map_or(Ty::Any, type_of_constant))),
        Scalar::Types(_) => Ty::ColumnTypes,
        Scalar::Other(t) => t.clone(),
        Scalar::Sought(_)
        | Scalar::Rewrite(_)
        | Scalar::DateFormat(_)
        | Scalar::LogicalStrings(_)
        | Scalar::Zone(_) => Ty::String,
    }
}

/// The first of the constants `items` of an array that has another type than the
/// first one, by its position, and its refusal: an array has one type. A missing
/// item has the type of the others.
pub fn mixed_items(items: &[Logic]) -> Option<(usize, Fault)> {
    let ty = |x: &Logic| match x {
        Logic::Bool(_) => Some(Ty::Bool),
        Logic::Integer(_) | Logic::Double(_) => Some(Ty::Number {
            unit: None,
            exact: true,
            int: false,
        }),
        Logic::String(_) => Some(Ty::String),
        _ => None,
    };
    let mut types = (items.iter().enumerate()).filter_map(|(i, x)| Some((i, ty(x)?)));
    let (_, first) = types.next()?;
    let (at, other) = types.find(|(_, t)| *t != first)?;
    let array = expr(&Logic::Array(items.into()));
    let fault = Fault::wrong(
        Shape::Operand,
        phrase!["the items of ", array],
        "must have",
        "one type",
    );
    Some((at, fault.found(phrase![&first, " and ", &other])))
}

/// The types of the items of the operand `e`, of the type `t`: of a list of
/// constants each type once, with the place of the first item of it, and of a
/// vector or a factor, whose items are its labels, the one type without a place.
/// `None` for a value that is no list, a vector, or a factor. A value whose type
/// is known when it is read has items of any type.
fn items_of(e: &Expr, t: &Ty) -> Option<Vec<(Option<usize>, Ty)>> {
    match (e, t) {
        (Expr::Lit(Scalar::Array(xs)), _) => {
            let mut types: Vec<(Option<usize>, Ty)> = Vec::new();
            for (i, x) in xs.iter().enumerate() {
                let of = type_of_constant(x);
                if types.iter().all(|(_, t)| *t != of) {
                    types.push((Some(i), of));
                }
            }
            Some(types)
        }
        (_, Ty::Array(of)) => Some(vec![(None, (**of).clone())]),
        (_, Ty::Factor { .. }) => Some(vec![(None, Ty::String)]),
        (_, Ty::Any | Ty::SemiStructured) => Some(vec![(None, Ty::Any)]),
        _ => None,
    }
}

/// The fault of the constant `text`, an item of a list where `is_list`, which
/// `subject` names, where no string of `of` holds it, since a case function gives
/// `of` and `text` is in another case; `None` elsewhere.
fn case_fault(of: &Expr, text: &str, is_list: bool, subject: Phrase) -> Option<Fault> {
    let (op, fixed) = super::changed::in_its_case(of, text)?;
    let expected = match op {
        Op::ToLowercase => "in lowercase, as ",
        _ => "in uppercase, as ",
    };
    let expected = phrase![expected, op.operator(), " gives it"];
    let text = Part::Str(text.to_string());
    let fault = Fault::wrong(Shape::Operand, subject, "must be", expected);
    let fault = fault.found(match is_list {
        true => phrase![text, " in the list"],
        false => phrase![text],
    });
    Some(fault.hint(phrase!["write ", Part::Str(fixed)]))
}

/// The hint of a comparison of an array: `all()` tests a condition on each
/// element, and a table's row rules compare paired columns.
fn elementwise_hint(a: &Ty, b: &Ty) -> Option<Phrase> {
    match (a, b) {
        (Ty::Position, Ty::Number { .. }) | (Ty::Number { .. }, Ty::Position) => {
            Some(position_hint())
        }
        (Ty::Array(e), Ty::Number { .. }) | (Ty::Number { .. }, Ty::Array(e))
            if **e == Ty::Position =>
        {
            Some(position_hint())
        }
        (Ty::Array(_), Ty::Array(_)) => Some(phrase![
            "to compare paired elements of two arrays, declare them as columns of a table and write a row rule"
        ]),
        (Ty::Array(_), _) | (_, Ty::Array(_)) => Some(phrase![
            "to test each element of an array, write the comparison as the condition of ",
            Operator::All,
            " over the array",
        ]),
        _ => None,
    }
}

/// The test `op`, `any()` or `all()`, of `test` over the items that `map()` and `filter()`
/// give in `of`, with their calculations in its condition: `any(x, .x ^ 2 > 4)` of
/// `any(map(x, .x ^ 2), .x > 4)`. `None` where `of` is no such call, or a function reads a
/// member of an item.
fn test_of_calculated(op: Operator, of: &Logic, test: &Logic) -> Option<Logic> {
    use Operator as O;
    let call = crate::ir::build::call;
    let (mut of, mut test, mut found) = (of, test.body().clone(), false);
    while let Logic::Call { op: by, args } = of
        && let (O::Map | O::Filter, [items, Logic::Closure(f)]) = (by, &**args)
    {
        test = match (by, op) {
            (O::Map, _) => test.with_element(f.body())?,
            (_, O::All) => call(O::Or, vec![call(O::Not, vec![f.body().clone()]), test]),
            _ => call(O::And, vec![f.body().clone(), test]),
        };
        (of, found) = (items, true);
    }
    found.then(|| Logic::quantifier(op, of.clone(), test))
}

/// The operand of `omit_missing()`, where `e` is its call.
fn omitted(e: &Logic) -> Option<&Logic> {
    match e {
        Logic::Call { op, args } if *op == Operator::OmitMissing => match &args[..] {
            [x] => Some(x),
            _ => None,
        },
        _ => None,
    }
}

/// The refusal of `omits`, a call of `omit_missing()` of a column where no aggregate takes
/// its value.
fn omission_fault(omits: &Logic) -> Fault {
    Fault::required(
        Shape::Place,
        expr(omits),
        "must be",
        phrase![
            "the argument of a function that gives one value, such as ",
            Operator::Mean,
            ", since it can have fewer values than the table has rows"
        ],
    )
}

/// Whether `op` reads every row of its operands in a rule of columns.
fn is_of_all_rows(op: Operator) -> bool {
    use Operator as O;
    matches!(
        op,
        O::Mean
            | O::Sum
            | O::Min
            | O::Max
            | O::Median
            | O::Sd
            | O::Variance
            | O::Quantile
            | O::NDistinct
            | O::NaCount
            | O::NNonmissing
            | O::First
            | O::Last
            | O::N
            | O::Count
            | O::Cor
            | O::Rank
            | O::RowNumber
    )
}

/// `calculation -> (calculation, whether it has one)`: `e` with the operand of each `omit_missing()` in
/// its place, outside the aggregates and the closures that it holds.
fn omitting_around(e: &Logic) -> (Logic, bool) {
    fn go(e: &Logic, has_one: &mut bool) -> Logic {
        match e {
            Logic::Closure(_) => e.clone(),
            Logic::Call { op, .. } if is_of_all_rows(*op) => e.clone(),
            _ => match omitted(e) {
                Some(x) => {
                    *has_one = true;
                    x.clone()
                }
                None => e.map_operands(&mut |x| go(x, has_one)),
            },
        }
    }
    let mut has_one = false;
    (go(e, &mut has_one), has_one)
}

/// The refusal of `args`, the two operands of `??`, of the types `first` and `second`.
fn replacement_refused(args: &[&Logic], first: &Ty, second: &Ty) -> Fault {
    let hint = match first_before_comparison(args[0], args[1]) {
        Some(e) if *second == Ty::Bool => Some(phrase!["write ", Part::Expr(Box::new(e))]),
        _ if *second == Ty::Bool && !matches!(args[1], Logic::Bool(_)) => None,
        _ => value_like(first),
    };
    let [of, by] = [args[0], args[1]].map(|e| Part::Expr(Box::new(e.clone())));
    let replacement = phrase![
        by,
        " after ",
        Operator::Coalesce,
        " takes the place of a missing ",
        of,
        ", so it"
    ];
    Fault::wrong(Shape::Operand, replacement, "must be", first)
        .found(second)
        .hint_of(hint)
}

/// The suggestion of a value of the type `first` after `??`, for a string and a number.
fn value_like(first: &Ty) -> Option<Phrase> {
    let (what, example) = match first {
        Ty::String => ("a string", Logic::String("unknown".into())),
        Ty::Number { .. } => ("a number", Logic::Integer(0)),
        _ => return None,
    };
    let example = Part::Expr(Box::new(example));
    Some(phrase!["give ", what, ", such as ", example])
}

/// `(age ?? 0) > 1` of `age` and `0 > 1`, the two operands of `age ?? 0 > 1`: the
/// comparison that begins the second takes the first value or its replacement. `None`
/// where the second begins with no comparison, or with arithmetic, which could take the
/// replacement as well.
fn first_before_comparison(first: &Logic, second: &Logic) -> Option<Logic> {
    use Operator as O;
    let Logic::Call { op, args } = second else {
        return None;
    };
    let begins = args.first()?;
    let begins = match op {
        O::Coalesce => {
            let rest = first_before_comparison(begins, args.get(1)?)?;
            return first_before_comparison(first, &rest);
        }
        O::And | O::Or => first_before_comparison(first, begins)?,
        _ if matches!(begins, Logic::Call { op, .. } if rtemis_r8_parser::is_arithmetic(*op)) => {
            return None;
        }
        O::StrictEq | O::StrictNe | O::Lt | O::Le | O::Gt | O::Ge | O::In => {
            crate::ir::build::call(O::Coalesce, vec![first.clone(), begins.clone()])
        }
        _ => return None,
    };
    let args = std::iter::once(begins).chain(args[1..].iter().cloned());
    Some(crate::ir::build::call(*op, args.collect()))
}

/// Whether `e`, the body of a function of an item, goes row by row over a column in the
/// place of the item: no summary of the column stands in it.
fn goes_by_row(e: &Logic) -> bool {
    let Logic::Call { op, args } = e else {
        return true;
    };
    let mut shapes = vec![ArrayShape::Single; args.len()];
    if let Some(first) = shapes.first_mut() {
        *first = ArrayShape::Array(None);
    }
    match reading(*op, &shapes) {
        Reading::Items | Reading::Test(_) => args.iter().all(goes_by_row),
        _ => !e.reads_element(0),
    }
}

/// The suggestion for a position compared with, or computed with, a number:
/// a position counts from each host's first index, so its bound is a count.
fn position_hint() -> Phrase {
    phrase![
        "a position counts from the host's first index, and ",
        Example::InBounds,
        " states that each position of ",
        name("p"),
        " names one of ",
        name("n"),
        " elements",
    ]
}

/// The units `x` and `y` that two operands hold.
fn units(x: &str, y: &str) -> Phrase {
    phrase![
        Part::Unit(x.to_string()),
        " and ",
        Part::Unit(y.to_string())
    ]
}

/// The calls that take a function at `place`, after `before`.
pub(crate) fn closure_calls(before: &'static str, place: ExprPlace) -> Phrase {
    use Operator as O;
    match place {
        ExprPlace::Arrays => {
            phrase![
                before,
                O::Map,
                ", ",
                O::Filter,
                ", ",
                O::Any,
                ", or ",
                O::All
            ]
        }
        _ => phrase![before, O::All, " or ", O::Any],
    }
}

/// The refusal of `.x` outside a closure at `place`.
pub(crate) fn element_misplaced(place: ExprPlace) -> Fault {
    let expected = closure_calls("the element of an enclosing ", place);
    let fault = Fault::wrong(Shape::Place, Part::Token(".x"), "must be", expected);
    if place != ExprPlace::Arrays {
        return fault;
    }
    let items = Logic::Array([1, 4].map(Logic::Integer).into());
    let sum = vec![Logic::element(), Logic::Integer(1)];
    let sum = crate::ir::build::call(Operator::Add, sum);
    let map = Logic::quantifier(Operator::Map, items, sum);
    fault.hint(phrase!["write it in such a function, as in ", expr(&map)])
}

/// The role of a rule's condition `when` in a message.
pub(crate) fn when_condition() -> Phrase {
    phrase!["a rule's ", name("when"), " condition"]
}

/// Whether `t` is the type of one value of an atomic type.
fn is_atomic(t: &Ty) -> bool {
    matches!(
        t,
        Ty::Bool | Ty::Number { .. } | Ty::String | Ty::Date | Ty::Posixct | Ty::Civil
    )
}

/// Whether a number holds an integer exactly; an operand of another or an
/// unknown type counts as exact, so that only a known double is flagged.
fn exact_of(t: &Ty) -> bool {
    match t {
        Ty::Number { exact, .. } => *exact,
        _ => true,
    }
}

/// Whether the literal `x` holds an integer exactly: a whole number of a
/// magnitude up to 2^53, as `1` in `n + 1 == 3` is. An infinity is exact too: no rounding
/// gives another number in its place.
fn is_exact_literal(x: f64) -> bool {
    x.is_infinite() || (x.fract() == 0.0 && x.abs() <= 9_007_199_254_740_992.0)
}

/// Whether the power of `parts`, its base and its exponent, holds its value
/// exactly: an exact base with a whole literal of 0 or more as the exponent,
/// or the literal 2 with an integer as the exponent.
fn is_exact_power(parts: &[(Expr, Ty)]) -> bool {
    let [(base, base_type), (exponent, exponent_type)] = parts else {
        return false;
    };
    let whole = matches!(exponent, Expr::Lit(Scalar::Num(k)) if *k >= 0.0 && k.is_finite() && is_exact_literal(*k));
    (whole && exact_of(base_type))
        || (matches!(base, Expr::Lit(Scalar::Num(b)) if *b == 2.0) && int_of(exponent_type))
}

/// `e`, an operation of type `t`, wrapped in [`Op::AsInteger`] where it is a
/// sum, difference, or product of integers, whose value may leave R's
/// integers. An absolute value, a negation, a smallest, and a largest of
/// integers stay within them, and so do a remainder and a floored quotient, whose
/// divisor of 0 is an error ([`Op::IntegerMod`], [`Op::IntegerDiv`]).
fn checked_integer(mut e: Expr, t: &Ty) -> Expr {
    if let Expr::Op(op, _) = &mut e
        && int_of(t)
    {
        *op = match *op {
            Op::FloorMod => Op::IntegerMod,
            Op::FloorDiv => Op::IntegerDiv,
            op => op,
        };
    }
    let wraps = match &e {
        Expr::Op(Op::Add | Op::Mul | Op::Sum, _) => true,
        Expr::Op(Op::Sub, args) => args.len() > 1,
        Expr::Aggregate { op: Op::Sum, .. } => true,
        _ => false,
    };
    if wraps && int_of(t) {
        Expr::Op(Op::AsInteger, vec![e])
    } else {
        e
    }
}

/// Whether a number is of R's integer kind ([`Ty::Number`]'s `int`); an
/// operand of another or an unknown type is not.
pub(super) fn int_of(t: &Ty) -> bool {
    matches!(t, Ty::Number { int: true, .. })
}

/// A type with every number's `exact` set, for comparing the types of a
/// field in two variants, where an integer and a double are both numbers.
fn erase_exact(t: &Ty) -> Ty {
    match t {
        Ty::Number { unit, .. } => Ty::Number {
            unit: unit.clone(),
            exact: true,
            int: true,
        },
        Ty::Array(e) => Ty::Array(Box::new(erase_exact(e))),
        Ty::Matrix(e) => Ty::Matrix(Box::new(erase_exact(e))),
        Ty::Map { value, ordered } => Ty::Map {
            value: Box::new(erase_exact(value)),
            ordered: *ordered,
        },
        other => other.clone(),
    }
}

fn unit_of(t: &Ty) -> Option<&str> {
    match t {
        Ty::Number { unit, .. } => unit.as_deref(),
        _ => None,
    }
}

/// The compiled operator and the number of operands of an operator whose
/// operands are evaluated; `None` for the operators that compile specially.
fn eager_operator(op: Operator) -> Option<(Op, std::ops::RangeInclusive<usize>)> {
    use Operator as O;
    Some(match op {
        O::StrictEq => (Op::Eq, 2..=2),
        O::StrictNe => (Op::Ne, 2..=2),
        O::Lt => (Op::Lt, 2..=2),
        O::Le => (Op::Le, 2..=2),
        O::Gt => (Op::Gt, 2..=2),
        O::Ge => (Op::Ge, 2..=2),
        O::Not => (Op::Not, 1..=1),
        O::Add => (Op::Add, 2..=usize::MAX),
        O::Sub => (Op::Sub, 1..=2),
        O::Mul => (Op::Mul, 2..=usize::MAX),
        O::Div => (Op::Div, 2..=2),
        O::FloorMod => (Op::FloorMod, 2..=2),
        O::FloorDiv => (Op::FloorDiv, 2..=2),
        O::Min => (Op::Min, 1..=usize::MAX),
        O::Max => (Op::Max, 1..=usize::MAX),
        O::In => (Op::In, 2..=2),
        O::Cat => (Op::Cat, 1..=usize::MAX),
        O::Length => (Op::Length, 1..=1),
        O::Subset => (Op::Subset, 2..=2),
        O::IsSubsequence => (Op::IsSubsequence, 2..=2),
        O::NonIncreasing => (Op::NonIncreasing, 1..=1),
        O::NonDecreasing => (Op::NonDecreasing, 1..=1),
        O::Floor => (Op::Floor, 1..=1),
        O::Ceiling => (Op::Ceiling, 1..=1),
        O::Round => (Op::Round, 1..=2),
        O::Nrow => (Op::Nrow, 1..=1),
        O::Ncol => (Op::Ncol, 1..=1),
        O::Dim => (Op::Dim, 1..=1),
        O::Colnames => (Op::Colnames, 1..=1),
        O::Rownames => (Op::Rownames, 1..=1),
        O::ColumnTypes => (Op::ColumnTypes, 1..=1),
        O::Abs => (Op::Abs, 1..=1),
        O::Sum => (Op::Sum, 1..=1),
        O::Nchar => (Op::Nchar, 1..=1),
        O::Mean => (Op::Mean, 1..=1),
        O::Pmin => (Op::Min, 2..=usize::MAX),
        O::Pmax => (Op::Max, 2..=usize::MAX),
        O::Sqrt => (Op::Sqrt, 1..=1),
        O::Log => (Op::Log, 1..=1),
        O::Exp => (Op::Exp, 1..=1),
        O::Pow => (Op::Pow, 2..=2),
        O::Median => (Op::Median, 1..=1),
        O::Sd => (Op::Sd, 1..=1),
        O::Variance => (Op::Variance, 1..=1),
        O::Quantile => (Op::Quantile, 2..=2),
        O::Log10 => (Op::Log10, 1..=1),
        O::Log2 => (Op::Log2, 1..=1),
        O::Log1p => (Op::Log1p, 1..=1),
        O::Sign => (Op::Sign, 1..=1),
        O::Trunc => (Op::Trunc, 1..=1),
        O::NanToMissing => (Op::NanToMissing, 1..=1),
        O::OmitMissing => (Op::OmitMissing, 1..=1),
        O::AsInteger => (Op::AsInteger, 1..=1),
        O::AsDouble => (Op::AsDouble, 1..=1),
        O::Contains => (Op::Contains, 2..=2),
        O::StartsWith => (Op::StartsWith, 2..=2),
        O::EndsWith => (Op::EndsWith, 2..=2),
        O::Matches => (Op::Matches, 2..=2),
        O::Trim => (Op::Trim, 1..=1),
        O::ToLowercase => (Op::ToLowercase, 1..=1),
        O::ToUppercase => (Op::ToUppercase, 1..=1),
        O::Replace => (Op::Replace, 3..=3),
        O::ReplaceMatches => (Op::ReplaceMatches, 3..=3),
        O::ExtractMatch => (Op::ExtractMatch, 2..=3),
        O::ExtractPart => (Op::ExtractPart, 3..=3),
        O::ParseDouble => (Op::ParseDouble, 1..=1),
        O::ParseDate => (Op::ParseDate, 1..=2),
        O::ParseLogical => (Op::ParseLogical, 1..=3),
        O::ParseInstant => (Op::ParseInstant, 1..=2),
        O::ParseCivilDatetime => (Op::ParseCivilDatetime, 1..=1),
        O::WithTimeZone => (Op::WithTimeZone, 2..=2),
        O::Date => (Op::Part(TimePart::Date), 1..=1),
        O::Year => (Op::Part(TimePart::Year), 1..=1),
        O::Month => (Op::Part(TimePart::Month), 1..=1),
        O::Day => (Op::Part(TimePart::Day), 1..=1),
        O::Weekday => (Op::Part(TimePart::Weekday), 1..=1),
        O::Hour => (Op::Part(TimePart::Hour), 1..=1),
        O::WeekdayName => (Op::Part(TimePart::WeekdayName), 1..=1),
        O::MonthName => (Op::Part(TimePart::MonthName), 1..=1),
        O::MinutesBetween => (Op::Between(TimeUnit::Minute), 2..=2),
        O::HoursBetween => (Op::Between(TimeUnit::Hour), 2..=2),
        O::DaysBetween => (Op::Between(TimeUnit::Day), 2..=2),
        O::YearsBetween => (Op::Between(TimeUnit::Year), 2..=2),
        O::IsNa
        | O::IsNan
        | O::LooseEq
        | O::LooseNe
        | O::IsNull
        | O::IsVariant
        | O::Levels
        | O::All
        | O::Any
        | O::If
        | O::And
        | O::Or
        | O::N
        | O::Count
        | O::Cor
        | O::Map
        | O::Filter
        | O::Rank
        | O::Range
        | O::RowNumber
        | O::NaRm
        | O::NaRmIf
        | O::Each
        | O::Call
        | O::IsFinite
        | O::RequireNonmissing
        | O::Coalesce
        | O::InBounds
        | O::Disjoint => return None,
        O::NDistinct => (Op::NDistinct, 1..=1),
        O::NaCount => (Op::NaCount, 1..=1),
        O::NNonmissing => (Op::NNonmissing, 1..=1),
        O::First => (Op::First, 1..=1),
        O::Last => (Op::Last, 1..=1),
    })
}

/// The least and the greatest number of operands that `op` takes, without the `na_rm` of
/// an aggregate: 1 to 1 for `mean`. `None` for an operator whose operands have a form of
/// their own, such as `if` and `each`.
pub fn operand_counts(op: Operator) -> Option<std::ops::RangeInclusive<usize>> {
    use Operator as O;
    if let Some((_, counts)) = eager_operator(op) {
        return Some(counts);
    }
    Some(match op {
        O::N | O::RowNumber => 0..=0,
        O::Count | O::Rank | O::IsNa | O::IsNan | O::IsFinite | O::IsNull | O::Levels => 1..=1,
        O::And | O::Or => 1..=usize::MAX,
        O::Cor => 2..=3,
        O::Coalesce | O::IsVariant | O::InBounds | O::Disjoint | O::All | O::Any => 2..=2,
        O::Map | O::Filter => 2..=2,
        O::Range | O::RequireNonmissing => 1..=1,
        _ => return None,
    })
}

impl Compiler<'_> {
    fn error(&mut self, code: &'static str, path: &str, fault: Fault) -> (Expr, Ty) {
        self.errors.push(RuleError::new(code, path, fault));
        (Expr::Lit(Scalar::Null), Ty::Any)
    }

    /// The whole expression `logic` at `path`, refused as `too_deep` where it
    /// nests deeper than [`super::MAX_EXPRESSION_DEPTH`], before its recursion.
    fn whole(&mut self, logic: &Logic, path: &str) -> (Expr, Ty) {
        if super::is_within_max_depth(logic) {
            self.compile(logic, path)
        } else {
            self.error("too_deep", path, super::too_deep_fault())
        }
    }

    /// The expression `logic` at `path`, which joins the kept parts where it is
    /// a largest part of a guarantee that reads arguments alone.
    fn compile(&mut self, logic: &Logic, path: &str) -> (Expr, Ty) {
        if self.result.is_none() || self.in_kept || !reads_arguments_alone(logic) {
            return self.node(logic, path);
        }
        self.in_kept = true;
        let (expr, ty) = self.node(logic, path);
        self.in_kept = false;
        // Every guarantee of a function has one scope, so an equal part has an
        // equal value.
        let part = match self.kept.iter().position(|k| k.expr == *logic) {
            Some(at) => Expr::Kept {
                at,
                part: Arc::clone(&self.kept[at].value),
            },
            None => {
                let value = Arc::new(expr);
                self.kept.push(KeptPart {
                    expr: logic.clone(),
                    path: path.to_string(),
                    ty: ty.clone(),
                    value: Arc::clone(&value),
                });
                Expr::Kept {
                    at: self.kept.len() - 1,
                    part: value,
                }
            }
        };
        (part, ty)
    }

    fn node(&mut self, logic: &Logic, path: &str) -> (Expr, Ty) {
        match logic {
            Logic::Bool(b) => (Expr::Lit(Scalar::Bool(*b)), Ty::Bool),
            Logic::Integer(i) => (
                Expr::Lit(Scalar::Num(f64::from(*i))),
                Ty::Number {
                    unit: None,
                    exact: true,
                    int: true,
                },
            ),
            Logic::Double(d) => (
                Expr::Lit(Scalar::Num(d.get())),
                Ty::Number {
                    unit: None,
                    exact: is_exact_literal(d.get()),
                    int: false,
                },
            ),
            Logic::String(t) => (Expr::Lit(Scalar::Str(t.to_string())), Ty::String),
            Logic::Null => (Expr::Lit(Scalar::Null), Ty::Any),
            Logic::Array(items) => {
                let mut elem = None;
                let mut out = Vec::new();
                for (i, item) in items.iter().enumerate() {
                    let (e, t) = self.compile(item, &format!("{path}/{i}"));
                    let Expr::Lit(v) = e else {
                        return self.error(
                            "rule_array_literal",
                            &format!("{path}/{i}"),
                            Fault::wrong(
                                Shape::Form,
                                "an element of an array literal",
                                "must be",
                                "a literal value",
                            ),
                        );
                    };
                    elem.get_or_insert(t);
                    out.push(v);
                }
                (
                    Expr::Lit(Scalar::Array(out)),
                    Ty::Array(Box::new(elem.unwrap_or(Ty::Any))),
                )
            }
            Logic::Path(p) => {
                let names: Vec<&str> = p.names().iter().map(|n| &**n).collect();
                let made = self.bind_path(&names, &format!("{path}/val"));
                self.reads_open |= is_open(&made.1);
                made
            }
            Logic::Element(x) => {
                let made = self.element(x, &format!("{path}/element"));
                self.reads_open |= is_open(&made.1);
                made
            }
            Logic::Source(_) => {
                let fault = Fault::wrong(
                    Shape::Place,
                    expr(logic),
                    "must be",
                    "in a step of a workflow",
                );
                self.error("rule_source", path, fault.hint("write the value itself"))
            }
            // `quantifier()` compiles the body of its closure.
            Logic::Closure(_) => {
                let fault = ReadFault::Closure(ClosureFault::Misplaced(self.place));
                self.error(fault.code(), path, fault.fault())
            }
            Logic::Call { op, args, .. } => {
                let args: Vec<&Logic> = args.iter().collect();
                let path = format!("{path}/{}", crate::problem::pointer_token(op.as_str()));
                let known = self.errors.len();
                let made = self.operation(*op, &args, &path);
                // An item that the operation refuses has the more exact message.
                if self.errors.len() == known {
                    for (i, arg) in args.iter().enumerate() {
                        if let Logic::Array(items) = arg
                            && let Some((at, fault)) = mixed_items(items)
                        {
                            return self.error("rule_type", &format!("{path}/{i}/{at}"), fault);
                        }
                    }
                }
                made
            }
        }
    }

    /// Whether `op` takes as many operands as `args`; an error where it does not.
    fn arity(&mut self, op: Operator, args: &[&Logic], path: &str) -> bool {
        let n = operand_counts(op).expect("an operator of a number of operands");
        if n.contains(&args.len()) {
            return true;
        }
        let (lo, hi) = (*n.start(), *n.end());
        // A function takes arguments, and an operator between its operands,
        // before one, or of a form of its own, such as `if`, operands.
        let function = op != Operator::If
            && r8_spelling(op, Form::Infix).is_none()
            && r8_spelling(op, Form::Prefix).is_none();
        let operands = |k: usize| match function {
            true => count(k, "argument", "arguments"),
            false => count(k, "operand", "operands"),
        };
        let want = if lo == hi {
            phrase![operands(lo)]
        } else if hi == usize::MAX {
            phrase!["at least ", operands(lo)]
        } else {
            phrase![Part::Integer(lo as i128), " to ", operands(hi)]
        };
        let hint = match (op, args) {
            (Operator::RowNumber, [x]) => {
                let rank = crate::ir::build::call(Operator::Rank, vec![(*x).clone()]);
                Some(phrase![
                    "write ",
                    Part::Expr(Box::new(rank)),
                    " for the places of the sorted values"
                ])
            }
            (Operator::Count, []) => {
                let rows = Logic::Call {
                    op: Operator::N,
                    args: [].into(),
                };
                Some(phrase![
                    "write ",
                    Part::Expr(Box::new(rows)),
                    " for the number of rows"
                ])
            }
            _ => None,
        };
        self.error(
            "rule_arity",
            path,
            Fault::wrong(Shape::Arity, op, "must take", want)
                .found(Part::Integer(args.len() as i128))
                .hint_of(hint),
        );
        false
    }

    fn operands(&mut self, args: &[&Logic], path: &str) -> Vec<(Expr, Ty)> {
        args.iter()
            .enumerate()
            .map(|(i, a)| self.compile(a, &format!("{path}/{i}")))
            .collect()
    }

    fn expect_bool(&mut self, t: &Ty, path: &str, what: impl Into<Phrase>) {
        if !matches!(t, Ty::Bool | Ty::Any | Ty::SemiStructured) {
            self.error(
                "rule_not_logical",
                path,
                Fault::wrong(Shape::Operand, what, "must be", "a logical condition").found(t),
            );
        }
    }

    /// Refuses `t`, the type of an operand at `path`, unless it is a number's.
    /// `subject` words the operand, only for a refusal.
    fn expect_number<P: Into<Phrase>>(&mut self, t: &Ty, path: &str, subject: impl FnOnce() -> P) {
        if !matches!(t, Ty::Number { .. } | Ty::Any | Ty::SemiStructured) {
            self.error(
                "rule_type",
                path,
                Fault::required(Shape::Operand, subject(), "must be", "a number")
                    .found(t)
                    .hint_of(matches!(t, Ty::Position).then(position_hint)),
            );
        }
    }

    /// Units of two operands that must agree; returns the unit of the result.
    fn same_unit(&mut self, a: &Ty, b: &Ty, path: &str, op: Operator) -> Option<String> {
        match (unit_of(a), unit_of(b)) {
            (Some(x), Some(y)) if x != y => {
                self.error(
                    "rule_unit",
                    path,
                    Fault::wrong(Shape::Operand, op, "must combine", "operands of one unit")
                        .found(units(x, y))
                        .hint("convert one operand, for example by multiplying it by a factor"),
                );
                None
            }
            (Some(x), _) | (_, Some(x)) => Some(x.to_string()),
            (None, None) => None,
        }
    }

    /// The type of the values of `op`, `if` or `??`, of the types `a`, the values before,
    /// and `b`: one type, a number of one unit, exact where both are, and a
    /// string of a factor's label and a string. Another pair is refused by `refused`,
    /// and has no type, so that what reads it is not refused as well.
    fn one_value_type(
        &mut self,
        op: Operator,
        (a, b): (&Ty, &Ty),
        path: &str,
        refused: impl FnOnce() -> Fault,
    ) -> Ty {
        match (a, b) {
            (Ty::SemiStructured, _) | (_, Ty::Any | Ty::SemiStructured) => a.clone(),
            // Two values of which one states its own type, such as a
            // `dyn()` and a struct.
            (Ty::Dyn(_) | Ty::Subtype(_), Ty::Dyn(_) | Ty::Subtype(_) | Ty::Named(_))
            | (Ty::Named(_), Ty::Dyn(_) | Ty::Subtype(_)) => Ty::Any,
            (Ty::Number { .. }, Ty::Number { .. }) => {
                let unit = self.same_unit(a, b, path, op);
                Ty::Number {
                    unit,
                    exact: exact_of(a) && exact_of(b),
                    int: int_of(a) && int_of(b),
                }
            }
            (Ty::String, Ty::Factor { .. }) | (Ty::Factor { .. }, Ty::String) => Ty::String,
            _ if std::mem::discriminant(a) == std::mem::discriminant(b) => a.clone(),
            _ => {
                self.error("rule_type", path, refused());
                Ty::Any
            }
        }
    }

    /// The zone of the date-times that `e` gives ([`zone_of`]), over the
    /// columns that the compiler has read.
    fn zone_of(
        &self,
        e: &Expr,
        decides: Decides<'_>,
        stateable: bool,
    ) -> Result<Zone, (&'static str, Box<Fault>)> {
        let held = |k: usize| match self.names {
            Names::Columns { columns, .. } => columns.held_zone(&self.cells[k].name),
            Names::Fields(_) => None,
        };
        zone_of(e, &self.cells, &held, decides, stateable)
    }

    /// Refuses the comparison `op` of `args`, of the types `a` and `b`, that
    /// orders no such pair. The refusal names the kinds that `op` orders, a
    /// position and a civil date-time where an operand is one.
    fn comparable(&mut self, a: &Ty, b: &Ty, path: &str, op: Operator, args: &[&Logic]) {
        let ok = matches!(
            (a, b),
            (Ty::Any | Ty::SemiStructured, _)
                | (_, Ty::Any | Ty::SemiStructured)
                | (Ty::Number { .. }, Ty::Number { .. })
                | (Ty::Position, Ty::Position)
                | (Ty::Date, Ty::Date)
                | (Ty::Posixct, Ty::Posixct)
                | (Ty::Civil, Ty::Civil)
        );
        if ok {
            self.same_unit(a, b, path, op);
        } else {
            let fault = if (a, b) == (&Ty::String, &Ty::String) {
                Fault::required(
                    Shape::Operand,
                    op,
                    "must compare",
                    "numbers, dates, or date-times",
                )
                .found("strings")
            } else {
                let mut kinds = vec!["two numbers", "two dates", "two date-times"];
                if matches!(a, Ty::Position) || matches!(b, Ty::Position) {
                    kinds.push("two positions");
                }
                if matches!(a, Ty::Civil) || matches!(b, Ty::Civil) {
                    kinds.push("two civil date-times");
                }
                let written =
                    crate::ir::build::call(op, args.iter().map(|x| (*x).clone()).collect());
                Fault::required(
                    Shape::Operand,
                    expr(&written),
                    "must compare",
                    Part::Series(kinds.into_iter().map(Part::Words).collect(), "or"),
                )
                .found(match args {
                    [x, y] => phrase![expr(x), " is ", a, ", and ", expr(y), " is ", b],
                    _ => phrase![a, " and ", b],
                })
            };
            self.error("rule_type", path, fault.hint_of(elementwise_hint(a, b)));
        }
    }

    fn equality(&mut self, a: &Ty, b: &Ty, path: &str, op: Operator) {
        if !compatible(a, b) {
            let hint = match (a, b) {
                (Ty::Named(q), Ty::String) | (Ty::String, Ty::Named(q)) => Some(phrase![
                    "to test an enum's variant, write ",
                    Example::IsVariant,
                    " for ",
                    Part::TypeName(q.to_string()),
                ]),
                _ => elementwise_hint(a, b),
            };
            self.error(
                "rule_type",
                path,
                Fault::wrong(Shape::Operand, op, "must compare", "two values of one type")
                    .found(phrase![a, " and ", b, ", which are never equal"])
                    .hint_of(hint),
            );
            return;
        }
        self.same_unit(a, b, path, op);
    }

    /// Checks `x in s`: `s` is a list of constants, a vector, or a factor, and
    /// `==` compares `x` with each of its items. An item that never equals `x`
    /// is refused, since a rule that negates the test would accept every value.
    /// `s` whose type is known when it is read is checked by the evaluation.
    fn membership(&mut self, parts: &[(Expr, Ty)], path: &str, args: &[&Logic]) {
        let [(x, xt), (s, st)] = parts else { return };
        let call = |op, args: Vec<Logic>| expr(&crate::ir::build::call(op, args));
        let Some(items) = items_of(s, st) else {
            // Two values that `==` compares: the test that was meant is `==`,
            // or a list of the one constant.
            let hint = (*st == Ty::String && compatible(xt, st)).then(|| {
                let constant = |e: &Expr| matches!(e, Expr::Lit(_));
                let (value, other) = match constant(x) && !constant(s) {
                    true => (args[1], args[0]),
                    false => (args[0], args[1]),
                };
                let mut hint = phrase![
                    "to compare two strings, write ",
                    call(Operator::StrictEq, vec![value.clone(), other.clone()]),
                ];
                if constant(x) || constant(s) {
                    let list = Logic::Array(vec![other.clone()].into());
                    let list = call(Operator::In, vec![value.clone(), list]);
                    hint.0.extend([Part::Words(" or "), list]);
                }
                hint
            });
            self.error(
                "rule_type",
                &format!("{path}/1"),
                Fault::wrong(
                    Shape::Operand,
                    Operator::In,
                    "must search",
                    "a list or a vector",
                )
                .found(st)
                .hint_of(hint),
            );
            return;
        };
        let many = matches!(xt, Ty::Array(_) | Ty::Factor { .. });
        if many && items.iter().any(|(_, t)| !compatible(xt, t)) {
            let hint = match xt {
                Ty::Array(_) => {
                    let each = |op| {
                        let test = vec![Logic::element(), args[1].clone().into_closure()];
                        let test = crate::ir::build::call(Operator::In, test);
                        expr(&Logic::quantifier(op, args[0].clone(), test))
                    };
                    phrase![
                        "to test each element of ",
                        expr(args[0]),
                        ", write ",
                        each(Operator::All),
                        " or ",
                        each(Operator::Any),
                        ", where ",
                        expr(&Logic::element()),
                        " is one element",
                    ]
                }
                _ => phrase![
                    "to test that the list holds every label of ",
                    expr(args[0]),
                    ", write ",
                    call(Operator::Subset, vec![args[0].clone(), args[1].clone()]),
                ],
            };
            self.error(
                "rule_type",
                &format!("{path}/0"),
                Fault::wrong(
                    Shape::Operand,
                    Operator::In,
                    "must take",
                    "one value on its left",
                )
                .found(phrase![expr(args[0]), ", ", xt])
                .hint(hint),
            );
            return;
        }
        self.one_type(Operator::In, &[(None, xt.clone())], &items, path);
    }

    /// Refuses a constant of `==`, `!=`, or `in` that no string of the other operand is,
    /// since a case function gives that operand and the constant is in another case.
    fn cases(&mut self, parts: &[(Expr, Ty)], path: &str, args: &[&Logic]) {
        let [(x, _), (y, _)] = parts else { return };
        for (i, of, sought) in [(1, x, y), (0, y, x)] {
            let (items, is_list) = match sought {
                Expr::Lit(text @ Scalar::Str(_)) => (std::slice::from_ref(text), false),
                Expr::Lit(Scalar::Array(items)) => (&items[..], true),
                _ => continue,
            };
            let texts = items.iter().enumerate().filter_map(|(k, x)| match x {
                Scalar::Str(text) => Some((k, text)),
                _ => None,
            });
            for (k, text) in texts {
                let subject = phrase!["a string compared with ", expr(args[1 - i])];
                if let Some(fault) = case_fault(of, text, is_list, subject) {
                    let at = match is_list {
                        true => format!("{path}/{i}/{k}"),
                        false => format!("{path}/{i}"),
                    };
                    self.error("rule_type", &at, fault);
                    return;
                }
            }
        }
    }

    /// Refuses the first pair of items of the two operands of `op`, `a` and `b`,
    /// that `==` does not compare, at the place of the item in a list of
    /// constants, or of two units.
    fn one_type(
        &mut self,
        op: Operator,
        a: &[(Option<usize>, Ty)],
        b: &[(Option<usize>, Ty)],
        path: &str,
    ) {
        let mut pairs = a.iter().flat_map(|x| b.iter().map(move |y| (x, y)));
        let first = pairs.clone().next();
        let apart = pairs.find(|((_, x), (_, y))| !compatible(x, y));
        if let Some(((i, x), (j, y))) = apart.or(first) {
            let at = match (i, j) {
                (_, Some(j)) => format!("{path}/1/{j}"),
                (Some(i), _) => format!("{path}/0/{i}"),
                _ => path.to_string(),
            };
            self.equality(x, y, &at, op);
        }
    }

    /// Binds the element of an enclosing closure, or a member of it, to its static
    /// type; `rule_element` outside its closure.
    fn element(&mut self, x: &Element, path: &str) -> (Expr, Ty) {
        let ty = self.elements.iter().rev().nth(usize::from(x.depth()));
        let Some(ty) = ty.cloned() else {
            return self.element_misplaced(path);
        };
        self.supply = None;
        // An element of an atomic type is missing, never absent.
        self.no_value = if is_atomic(&ty) {
            NoValue::Missing
        } else {
            NoValue::Unstated
        };
        let members: Vec<&str> = x.members().iter().map(|n| &**n).collect();
        // The element, or its member of the first `n` names.
        let read = |n: usize| {
            let read = Element::new(x.depth(), &members[..n], Spelling::of(x.name()));
            read.map_or(Logic::Null, |x| Logic::Element(Box::new(x)))
        };
        self.steps(
            Root::Element(x.depth()),
            Vec::new(),
            ty,
            &members,
            path,
            &read,
        )
    }

    /// Notes what the declared type `ty` states of the field that a path reads.
    fn reads(&mut self, ty: &FieldType) {
        self.no_value = NoValue::of(ty);
        self.supply = Supply::from_declared_type(ty);
    }

    /// The refusal of `.x` outside a closure.
    fn element_misplaced(&mut self, path: &str) -> (Expr, Ty) {
        self.error("rule_element", path, element_misplaced(self.place))
    }

    /// Binds the names of a path to a field and its static type. The first name `.x`
    /// is `rule_element` in the scope of fields, which has none of that name, and a
    /// column of that name in the scope of a table's columns. The
    /// first name `.result` is the function's value in a guarantee, a column of
    /// that name in the scope of columns, and `rule_result` elsewhere.
    fn bind_path(&mut self, names: &[&str], path: &str) -> (Expr, Ty) {
        let mut segments = names.to_vec();
        let mut steps = Vec::new();
        let first = segments.remove(0);
        let mut cell = None;
        let (root, ty) = if first == ".x" && matches!(self.names, Names::Fields(_)) {
            return self.element_misplaced(path);
        } else if first == RESULT && matches!(self.names, Names::Fields(_)) {
            let Some(t) = self.result else {
                return self.error(
                    "rule_result",
                    path,
                    Fault::wrong(
                        Shape::Place,
                        Part::Token(RESULT),
                        "must be",
                        phrase![
                            "the function's value, which ",
                            Part::Token("ensures"),
                            " reads and ",
                            Part::Token("rules"),
                            " does not",
                        ],
                    ),
                );
            };
            self.reads(t);
            (Root::Result, Ty::of(t, None))
        } else {
            match self.names {
                Names::Fields(fields) => match fields.iter().position(|f| f.name.as_str() == first)
                {
                    Some(at) => {
                        let f = &fields[at];
                        self.reads(&f.ty);
                        steps.push(Step::Field(first.to_string(), Some(at as u32)));
                        (Root::Data, Ty::of(&f.ty, f.unit.as_deref()))
                    }
                    None => {
                        return self.error(
                            "rule_field",
                            path,
                            Fault::unknown(
                                first,
                                Among::Fields,
                                fields.iter().map(|f| f.name.as_str()),
                            ),
                        );
                    }
                },
                Names::Columns { columns, .. } => match columns.column(first) {
                    Some(Err(unread)) => {
                        return self.error(
                            "column_type",
                            path,
                            Fault::wrong(
                                Shape::Form,
                                "a rule",
                                "must read",
                                "columns whose cells read",
                            )
                            .found(phrase![
                                "column ",
                                name(first),
                                ": ",
                                Part::Cause(unread.text(&crate::problem::Neutral))
                            ]),
                        );
                    }
                    Some(Ok((c, unit))) => {
                        // A factor's cell is its label.
                        let ty = match Ty::of(&c.ty, unit.as_deref()) {
                            Ty::Factor { .. } => Ty::String,
                            t => t,
                        };
                        cell = Some(self.cell(c));
                        (Root::Data, ty)
                    }
                    None => {
                        return self.error(
                            "rule_field",
                            path,
                            Fault::unknown_near(
                                first,
                                Among::Columns,
                                columns.names(),
                                columns.seeks_nearest(),
                            ),
                        );
                    }
                },
            }
        };
        // The path of the first name and `n` names after it.
        let read = |n: usize| {
            let read = FieldPath::new(&[&[first][..], &segments[..n]].concat());
            read.map_or(Logic::Null, Logic::Path)
        };
        let (e, ty) = self.steps(root, steps, ty, &segments, path, &read);
        match (cell, e) {
            (Some(at), Expr::Var { .. }) => (Expr::Cell(at), ty),
            (_, e) => (e, ty),
        }
    }

    /// Binds the names `segments` after the value of type `ty` at `steps` below
    /// `root`; `read(n)` is the expression of the first `n` of them, for a message.
    fn steps(
        &mut self,
        root: Root,
        mut steps: Vec<Step>,
        mut ty: Ty,
        segments: &[&str],
        path: &str,
        read: &dyn Fn(usize) -> Logic,
    ) -> (Expr, Ty) {
        for (i, seg) in segments.iter().enumerate() {
            // The path read so far, which a refusal of the step names.
            match self.step(&ty, seg, path, &|| read(i)) {
                Some((s, t)) => {
                    steps.push(s);
                    ty = t;
                }
                None => return (Expr::Lit(Scalar::Null), Ty::Any),
            }
        }
        if ty == Ty::HostOnly {
            return self.error(
                "rule_type",
                path,
                Fault::wrong(
                    Shape::Operand,
                    expr(&read(segments.len())),
                    "must be",
                    "a field that rules read",
                )
                .found(phrase!["a value that only ", Part::Host, " holds"]),
            );
        }
        (Expr::Var { root, steps }, ty)
    }

    /// Reads the string literals among the operands at the places that
    /// `read_at` admits as a date or a date-time where one of them is a date
    /// or a date-time: the operands of a comparison, and the values of `if`.
    /// A literal so read supplies no zone (`rules::zones`). `beside` names
    /// the operator whose values the literal is one of, in the refusal of a
    /// text that is no date or date-time; `None` for a comparison.
    fn read_dates(
        &mut self,
        parts: &mut [(Expr, Ty)],
        path: &str,
        read_at: &dyn Fn(usize) -> bool,
        beside: Option<Operator>,
    ) {
        let Some(of) = parts
            .iter()
            .enumerate()
            .filter(|(i, _)| read_at(*i))
            .map(|(_, (_, t))| t.clone())
            .find(|t| matches!(t, Ty::Date | Ty::Posixct | Ty::Civil))
        else {
            return;
        };
        self.read_dates_as(of, parts, path, read_at, beside);
    }

    /// Reads the string constants of a list, or the one constant, beside a
    /// vector of dates or of date-times as [`Compiler::read_dates`] reads them
    /// beside one.
    fn read_dates_of_items(&mut self, parts: &mut [(Expr, Ty)], path: &str) {
        let of = parts.iter().find_map(|(_, t)| match t {
            Ty::Array(e) if matches!(**e, Ty::Date | Ty::Posixct | Ty::Civil) => {
                Some((**e).clone())
            }
            _ => None,
        });
        if let Some(of) = of {
            self.read_dates_as(of, parts, path, &|_| true, None);
        }
    }

    /// Reads the string constants at the places that `read_at` admits as
    /// values of the type `of`, a date, a date-time, or a civil date-time.
    fn read_dates_as(
        &mut self,
        of: Ty,
        parts: &mut [(Expr, Ty)],
        path: &str,
        read_at: &dyn Fn(usize) -> bool,
        beside: Option<Operator>,
    ) {
        let read = |text: &str| match of {
            Ty::Date => valid_date(text).then(|| Scalar::Date(date_days(text))),
            Ty::Civil => crate::civil::parse(text).map(Scalar::Civil),
            _ => {
                // The fraction of a second may be left out.
                let whole = text
                    .strip_suffix('Z')
                    .filter(|t| t.len() == 19)
                    .map(|t| format!("{t}.000000Z"));
                let text = whole.as_deref().unwrap_or(text);
                valid_posixct(text).then(|| Scalar::DateTime(datetime_micros(text)))
            }
        };
        for (i, (e, t)) in parts.iter_mut().enumerate() {
            if !read_at(i) {
                continue;
            }
            let refused = match e {
                Expr::Lit(Scalar::Str(text)) => match read(text) {
                    Some(v) => {
                        *e = Expr::Lit(v);
                        *t = of.clone();
                        None
                    }
                    None => Some(text.clone()),
                },
                Expr::Lit(Scalar::Array(xs)) => {
                    let mut refused = None;
                    for x in xs.iter_mut() {
                        if let Scalar::Str(text) = x {
                            match read(text) {
                                Some(v) => *x = v,
                                None => refused = Some(text.clone()),
                            }
                        }
                    }
                    if matches!(t, Ty::Array(of) if **of == Ty::String) && refused.is_none() {
                        *t = Ty::Array(Box::new(of.clone()));
                    }
                    refused
                }
                _ => None,
            };
            if let Some(text) = refused {
                let (what, form) = if of == Ty::Date {
                    (" a date", "a date, YYYY-MM-DD")
                } else if of == Ty::Civil {
                    (
                        " a civil date-time",
                        "a civil date-time, YYYY-MM-DD HH:MM:SS",
                    )
                } else {
                    (" a date-time", "a date-time, YYYY-MM-DDTHH:MM:SSZ")
                };
                let subject = match beside {
                    Some(op) => phrase!["a string that ", op, " gives beside", what],
                    None => phrase!["a string compared with", what],
                };
                self.errors.push(RuleError::new(
                    "rule_date",
                    format!("{path}/{i}"),
                    Fault::wrong(Shape::Operand, subject, "must be", form).found(Part::Str(text)),
                ));
                *e = Expr::Lit(Scalar::Null);
                *t = Ty::Any;
            }
        }
    }

    /// A literal compared with a cell of a factor is one of the declared
    /// levels.
    fn labels(&mut self, parts: &[(Expr, Ty)], path: &str) {
        let Some((name, known, sensitive)) = parts.iter().find_map(|(e, _)| match e {
            Expr::Cell(k) => {
                let c = &self.cells[*k];
                Some((c.name.clone(), levels(&c.ty)?.to_vec(), c.sensitive))
            }
            _ => None,
        }) else {
            return;
        };
        for (i, (e, _)) in parts.iter().enumerate() {
            let given: &[Scalar] = match e {
                Expr::Lit(Scalar::Array(xs)) => xs,
                Expr::Lit(x @ Scalar::Str(_)) => std::slice::from_ref(x),
                _ => continue,
            };
            for x in given {
                let Scalar::Str(text) = x else { continue };
                if known.iter().any(|l| **l == **text) {
                    continue;
                }
                self.errors.push(RuleError::new(
                    "rule_level",
                    format!("{path}/{i}"),
                    Fault::unknown_level(text, &name, &known, sensitive),
                ));
                return;
            }
        }
    }

    /// The column that `e` names, where it is a factor, and whether its levels have an
    /// order.
    fn factor_cell(&self, e: &Expr) -> Option<(&Cell, bool)> {
        let Expr::Cell(k) = e else { return None };
        let c = &self.cells[*k];
        let (_, ordered) = c.ty.present().factor_parts()?;
        Some((c, ordered))
    }

    /// The levels of the factor `c` in their order: those that its type states, or those
    /// that the table holds.
    fn levels_of(&self, c: &Cell) -> Option<Vec<Box<str>>> {
        match (levels(&c.ty), &self.names) {
            (Some(stated), _) => Some(stated.to_vec()),
            (None, Names::Columns { columns, .. }) => columns.held_levels(&c.name),
            (None, Names::Fields(_)) => None,
        }
    }

    /// Whether the comparison `op` of `args`, compiled as `parts`, orders the cells of a
    /// factor, by the order of its levels. The factor is ordered, and is compared with one
    /// of its levels or with a factor of the same levels in the same order; another
    /// comparison of a factor is refused.
    fn by_levels(
        &mut self,
        op: Operator,
        parts: &[(Expr, Ty)],
        path: &str,
        args: &[&Logic],
    ) -> bool {
        let of = |e: &Expr| self.factor_cell(e).map(|(c, ordered)| (c.clone(), ordered));
        let factors = [of(&parts[0].0), of(&parts[1].0)];
        let Some(at) = factors.iter().position(Option::is_some) else {
            return false;
        };
        if let Some(i) = (0..2).find(|&i| matches!(factors[i], Some((_, false)))) {
            let fault = Fault::wrong(
                Shape::Operand,
                op,
                "must compare",
                phrase!["numbers, dates, date-times, or ", ORDERED_FACTORS],
            )
            .found(phrase![expr(args[i]), ", ", UNORDERED_FACTOR])
            .hint(phrase![DECLARE_ORDER]);
            self.error("rule_type", &format!("{path}/{i}"), fault);
            return true;
        }
        let of = |i: usize| factors[i].as_ref().map(|(c, _)| (c, self.levels_of(c)));
        let unstated = |i: usize| {
            Fault::wrong(
                Shape::Operand,
                op,
                "must compare",
                phrase![ORDERED_FACTORS, " whose levels are listed in their types"],
            )
            .found(phrase![expr(args[i]), ", whose type lists no levels"])
            .hint(phrase![
                "list the levels of ",
                expr(args[i]),
                " in its type, in their order"
            ])
        };
        let (other, operand) = (1 - at, &parts[1 - at]);
        let fault = match (of(at), of(other), &operand.0) {
            (Some((_, None)), _, _) => Some((at, "rule_type", unstated(at))),
            (_, Some((_, None)), _) => Some((other, "rule_type", unstated(other))),
            (Some((_, Some(a))), Some((_, Some(b))), _) => (a != b).then(|| {
                let fault = Fault::wrong(
                    Shape::Operand,
                    op,
                    "must compare",
                    phrase![ORDERED_FACTORS, " of the same levels, in the same order"],
                );
                let found = phrase![
                    expr(args[at]),
                    " and ",
                    expr(args[other]),
                    ", whose levels differ"
                ];
                (other, "rule_type", fault.found(found))
            }),
            (Some((c, Some(known))), None, Expr::Lit(Scalar::Str(text))) => {
                (!known.iter().any(|l| **l == **text)).then(|| {
                    let fault = Fault::unknown_level(text, &c.name, &known, c.sensitive);
                    (other, "rule_level", fault)
                })
            }
            // An operand with an error of its own has the type of any value.
            (_, _, Expr::Lit(Scalar::Null)) => None,
            _ => {
                let fault = Fault::required(
                    Shape::Operand,
                    expr(args[at]),
                    "must be compared with",
                    phrase![
                        "one of its levels, or ",
                        ORDERED_FACTOR,
                        " of the same levels"
                    ],
                );
                let found = phrase![expr(args[other]), ", which is ", &operand.1];
                Some((other, "rule_type", fault.found(found)))
            }
        };
        if let Some((i, code, fault)) = fault {
            self.error(code, &format!("{path}/{i}"), fault);
        }
        true
    }

    /// `mean`, `sum`, `median`, `min`, `max`, `n`, or `count` in a rule that
    /// reads rows: over all rows of every operand, or over the rows of each
    /// group. `na_rm` around the operands leaves out their missing cells, and so does
    /// `omit_missing()` of an operand, whose `NaN` stays in every host.
    fn aggregate(
        &mut self,
        code: Op,
        op: Operator,
        args: &[&Logic],
        admitted: bool,
        path: &str,
    ) -> (Expr, Ty) {
        let omits = |x: &Logic| omitted(x).is_some();
        if let [x] = args
            && !omits(x)
            && let (within, true) = omitting_around(x)
            && self.type_of(&within, path).is_some()
        {
            let whole = crate::ir::build::call(Operator::OmitMissing, vec![within]);
            let whole = crate::ir::build::call(op, vec![whole]);
            let around = self.omitting_whole.replace(whole);
            let made = self.aggregate_over(code, op, args, (admitted, false), path);
            self.omitting_whole = around;
            return made;
        }
        if !args.iter().any(|x| omits(x)) {
            return self.aggregate_over(code, op, args, (admitted, false), path);
        }
        let keeps = |x: &Logic| !omits(x) && (*x == Logic::Null || !x.is_constant());
        let whole = || crate::ir::build::call(op, args.iter().map(|x| (*x).clone()).collect());
        let ranked = || {
            expr(&crate::ir::build::call(
                op,
                args.iter().filter_map(|x| omitted(x)).cloned().collect(),
            ))
        };
        let refused = match code {
            Op::Cor => {
                let of = args
                    .iter()
                    .map(|x| omitted(x).unwrap_or(x).clone())
                    .collect();
                let pairs = crate::ir::build::call(Operator::NaRm, of);
                let pairs = crate::ir::build::call(op, vec![pairs]);
                let hint = phrase![
                    "to leave out the rows where either is missing, write ",
                    expr(&pairs)
                ];
                Some(("two columns of the same rows", hint))
            }
            Op::Rank => Some((
                "a column",
                phrase!["write ", ranked(), ", which gives a missing value no rank"],
            )),
            // The other operands of `max(omit_missing(x), y)` keep their missing cells.
            _ if args.iter().any(|x| keeps(x)) => {
                let all = args.iter().map(|x| match keeps(x) {
                    true => crate::ir::build::call(Operator::OmitMissing, vec![(*x).clone()]),
                    _ => (*x).clone(),
                });
                let all = crate::ir::build::call(op, all.collect());
                let hint = phrase!["to leave them out of each, write ", expr(&all)];
                Some(("the missing values of all its columns, or of none", hint))
            }
            _ => None,
        };
        if let Some((takes, hint)) = refused {
            let verb = if matches!(code, Op::Cor | Op::Rank) {
                "must take"
            } else {
                "must leave out"
            };
            let fault = Fault::wrong(Shape::Operand, expr(&whole()), verb, takes);
            return self.error("rule_type", path, fault.hint(hint));
        }
        let operands: Vec<&Logic> = args.iter().map(|x| omitted(x).unwrap_or(x)).collect();
        let before = self.errors.len();
        let made = self.aggregate_over(code, op, &operands, (admitted, true), path);
        // The path of an operand goes through the `omit_missing()` around it.
        for e in &mut self.errors[before..] {
            for (i, _) in args.iter().enumerate().filter(|(_, x)| omits(x)) {
                let at = format!("{path}/{i}");
                if let Some(rest) = e.path.strip_prefix(&at)
                    && (rest.is_empty() || rest.starts_with('/'))
                {
                    e.path = super::shapes::operand_path(&at, Operator::OmitMissing, 0) + rest;
                    break;
                }
            }
        }
        made
    }

    /// The refusal of `omit_missing()` of a column where no aggregate takes its value.
    fn omission_refused(&mut self, args: &[&Logic], path: &str) -> (Expr, Ty) {
        let op = Operator::OmitMissing;
        if !self.arity(op, args, path) {
            return (Expr::Lit(Scalar::Null), Ty::Any);
        }
        let call = crate::ir::build::call;
        let omits = call(op, vec![args[0].clone()]);
        let fault = omission_fault(&omits);
        if let Some(whole) = &self.omitting_whole {
            let hint = phrase![
                "leave out the missing values of the calculation with ",
                expr(whole)
            ];
            return self.error("rule_aggregate", path, fault.hint(hint));
        }
        let counted = expr(&call(Operator::NNonmissing, vec![args[0].clone()]));
        let mut hint = phrase![
            "for the number of the values that it keeps, write ",
            counted
        ];
        if let Some(Ty::Number { .. }) = self.type_of(args[0], path) {
            let mean = expr(&call(Operator::Mean, vec![omits]));
            hint = phrase!["for the mean of the values that it keeps, write ", mean];
        }
        self.error("rule_aggregate", path, fault.hint(hint))
    }

    /// [`Compiler::aggregate()`] of operands without `omit_missing()`, whose missing cells
    /// are left out where `omits`.
    fn aggregate_over(
        &mut self,
        code: Op,
        op: Operator,
        args: &[&Logic],
        (admitted, omits): (bool, bool),
        path: &str,
    ) -> (Expr, Ty) {
        let many = matches!(code, Op::Min | Op::Max);
        if !admitted {
            let filter = |mut lead: Phrase| {
                lead.0.extend([
                    Part::Words("use the rule in "),
                    Part::Function("R8::filter"),
                    Part::Words(", which accepts "),
                    Part::Op(op),
                ]);
                lead
            };
            let hint = match (many && args.len() > 1, code) {
                (true, Op::Min) => filter(phrase![
                    Operator::Pmin,
                    " is the least of the cells of a row; "
                ]),
                (true, _) => filter(phrase![
                    Operator::Pmax,
                    " is the greatest of the cells of a row; "
                ]),
                (false, _) => filter(phrase![]),
            };
            return self.error(
                "rule_aggregate",
                path,
                Fault::required(
                    Shape::Place,
                    "a rule of a table",
                    "must read",
                    phrase!["one row at a time, and ", op, " reads a whole column"],
                )
                .hint(hint),
            );
        }
        let written = args;
        if let [one] = args
            && let Some((flag, _)) = crate::ir::build::skip_missing_of(std::slice::from_ref(*one))
        {
            let fault = super::parse_fault::skip_missing_fault(op, expr(flag));
            return self.error("rule_na_rm", &format!("{path}/0/na_rm_if/0"), fault);
        }
        // `na.rm = TRUE`: the operands within `na_rm`.
        let (args, na_rm): (Vec<&Logic>, bool) = match args {
            [
                Logic::Call {
                    op: Operator::NaRm,
                    args: inner,
                    ..
                },
            ] => {
                if matches!(code, Op::N | Op::RowNumber) {
                    return self.error(
                        "rule_na_rm",
                        path,
                        Fault::wrong(Shape::Arity, op, "must take", "no argument")
                            .found(Part::Token("na.rm")),
                    );
                }
                if matches!(code, Op::NaCount | Op::NNonmissing) {
                    let counts = match code {
                        Op::NaCount => " counts the missing cells",
                        _ => " counts the cells that are not missing",
                    };
                    return self.error(
                        "rule_na_rm",
                        path,
                        Fault::wrong(Shape::Arity, op, "must take", "one argument")
                            .found(Part::Token("na.rm"))
                            .hint(phrase![op, counts]),
                    );
                }
                if code == Op::Rank {
                    return self.error(
                        "rule_na_rm",
                        path,
                        Fault::wrong(Shape::Arity, Operator::Rank, "must take", "one argument")
                            .found(Part::Token("na.rm"))
                            .hint(phrase!["a missing cell has no rank and is not counted"]),
                    );
                }
                (inner.iter().collect(), true)
            }
            _ => (args.to_vec(), false),
        };
        let skip = na_rm || omits;
        let path = &if na_rm {
            format!("{path}/0/na_rm")
        } else {
            path.to_string()
        };
        if code == Op::Quantile && args.len() == 1 {
            let mut takes = values_of(args[0]);
            takes.0.push(" and one probability".into());
            return self.error(
                "rule_arity",
                path,
                Fault::wrong(Shape::Arity, Operator::Quantile, "must take", takes)
                    .found("the values alone")
                    .hint(phrase![
                        "one entry for each probability, as in ",
                        Example::Quantile90
                    ]),
            );
        }
        if !self.arity(op, &args, path) {
            return (Expr::Lit(Scalar::Null), Ty::Any);
        }
        let mut parts = self.operands(&args, path);
        if !self.errors.is_empty() {
            return (Expr::Lit(Scalar::Null), Ty::Any);
        }
        if code == Op::RowNumber {
            let ty = Ty::Number {
                unit: None,
                exact: true,
                int: true,
            };
            // Every row has a number, so that the call keeps no missing cell.
            return (self.aggregate_of(code, Vec::new(), written, true), ty);
        }
        if code != Op::N && !parts.iter().any(|(e, _)| reads_cell(e)) {
            return self.error(
                "rule_aggregate",
                path,
                Fault::wrong(Shape::Operand, op, "must read", "the cells of a column")
                    .found("operands that read none"),
            );
        }
        // An operand of one value for each group, such as `mean(x)`, is that
        // value; `min()` and `max()` of several operands compare it with
        // others.
        if code == Op::Cor {
            if na_rm {
                for (x, of) in args.iter().zip(&mut parts).take(2) {
                    self.tested_double(x, of);
                }
            }
            return self.correlation(parts, &args, (written, skip), path);
        }
        if !many && code != Op::N && !has_value_of_each_row(&parts[0].0) {
            return self.error(
                "rule_aggregate",
                path,
                Fault::wrong(Shape::Operand, op, "must read", "the cells of a column")
                    .found(phrase![expr(args[0]), ", which gives one value"]),
            );
        }
        if code == Op::Rank {
            return self.ranks(parts, (args[0], written), path);
        }
        let dates = many
            && matches!(parts[0].1, Ty::Date | Ty::Posixct | Ty::Civil)
            && parts.iter().all(|(_, t)| *t == parts[0].1);
        let ty = if matches!(code, Op::NDistinct | Op::NaCount | Op::NNonmissing) {
            if !matches!(
                parts[0].1,
                Ty::Bool
                    | Ty::Number { .. }
                    | Ty::String
                    | Ty::Date
                    | Ty::Posixct
                    | Ty::Civil
                    | Ty::Factor { .. }
                    | Ty::Any
            ) {
                self.error(
                    "rule_type",
                    &format!("{path}/0"),
                    Fault::wrong(Shape::Operand, op, "must take", "a column's cells")
                        .found(&parts[0].1),
                );
            }
            Ty::Number {
                unit: None,
                exact: true,
                int: true,
            }
        } else if matches!(code, Op::First | Op::Last) {
            match &parts[0].1 {
                t @ (Ty::Bool
                | Ty::Number { .. }
                | Ty::String
                | Ty::Date
                | Ty::Posixct
                | Ty::Civil
                | Ty::Any) => t.clone(),
                other => {
                    self.error(
                        "rule_type",
                        &format!("{path}/0"),
                        Fault::wrong(Shape::Operand, op, "must take", "a column's cells")
                            .found(other),
                    );
                    Ty::Any
                }
            }
        } else if code == Op::Quantile {
            self.expect_number(&parts[0].1, &format!("{path}/0"), || expr(args[0]));
            let probability = matches!(
                &parts[1].0,
                Expr::Lit(Scalar::Num(p)) if (0.0..=1.0).contains(p)
            );
            if !probability {
                let found = match &parts[1].0 {
                    Expr::Lit(Scalar::Num(p)) => phrase![Part::Double(*p)],
                    e if reads_cell(e) => values_of(args[1]),
                    _ => phrase![&parts[1].1],
                };
                // A number above 1 and at most 100 is a percentage: 50 for 0.5.
                let part = match &parts[1].0 {
                    Expr::Lit(Scalar::Num(p)) if *p > 1.0 && *p <= 100.0 => hundredth(*p),
                    _ => None,
                };
                let hint = match part {
                    Some((percent, part)) => {
                        let mut of = vec![args[0].clone(), Logic::Double(part)];
                        if skip {
                            of = vec![crate::ir::build::call(Operator::NaRm, of)];
                        }
                        phrase![
                            "write ",
                            expr(&crate::ir::build::call(Operator::Quantile, of)),
                            " for ",
                            Part::Double(percent),
                            "%",
                        ]
                    }
                    None => phrase![
                        "one entry for each probability, as in ",
                        Example::Quantile90
                    ],
                };
                self.error(
                    "rule_probability",
                    &format!("{path}/1"),
                    Fault::wrong(
                        Shape::Operand,
                        phrase!["the probability of ", Operator::Quantile],
                        "must be",
                        phrase![
                            "one number from 0 to 1, a constant or ",
                            Example::SessionValue
                        ],
                    )
                    .found(found)
                    .hint(hint),
                );
            }
            Ty::Number {
                unit: unit_of(&parts[0].1).map(str::to_string),
                exact: false,
                int: false,
            }
        } else if matches!(code, Op::Sd | Op::Variance) {
            self.expect_number(&parts[0].1, &format!("{path}/0"), || expr(args[0]));
            // The unit of a square is not one of the field's.
            Ty::Number {
                unit: if code == Op::Sd {
                    unit_of(&parts[0].1).map(str::to_string)
                } else {
                    None
                },
                exact: false,
                int: false,
            }
        } else if matches!(code, Op::N | Op::Count) {
            if code == Op::Count {
                self.expect_bool(
                    &parts[0].1,
                    &format!("{path}/0"),
                    phrase!["the condition of ", Operator::Count],
                );
            }
            Ty::Number {
                unit: None,
                exact: true,
                int: true,
            }
        } else if dates {
            parts[0].1.clone()
        } else {
            let mut unit = unit_of(&parts[0].1).map(str::to_string);
            for (i, (_, t)) in parts.iter().enumerate() {
                let path_i = format!("{path}/{i}");
                if !many && matches!(t, Ty::Date | Ty::Posixct | Ty::Civil) {
                    self.error(
                        "rule_type",
                        &path_i,
                        Fault::required(Shape::Operand, expr(args[i]), "must be", "a number")
                            .found(t)
                            .hint(phrase![op, " takes numbers"]),
                    );
                } else {
                    self.expect_number(t, &path_i, || expr(args[i]));
                }
                let a = Ty::Number {
                    unit: unit.clone(),
                    exact: true,
                    int: false,
                };
                unit = self.same_unit(&a, t, path, op);
            }
            Ty::Number {
                unit,
                exact: !matches!(code, Op::Mean | Op::Median)
                    && parts.iter().all(|(_, t)| exact_of(t)),
                int: matches!(code, Op::Sum | Op::Min | Op::Max)
                    && parts.iter().all(|(_, t)| int_of(t)),
            }
        };
        if na_rm {
            for (x, of) in args.iter().zip(&mut parts) {
                self.tested_double(x, of);
            }
        }
        let operands = parts.into_iter().map(|(e, _)| e).collect();
        let e = self.aggregate_of(code, operands, written, skip);
        (checked_integer(e, &ty), ty)
    }

    /// The aggregate `code` of `operands`, the next of the expression, whose call has the
    /// arguments `written`. A call that keeps the missing cells is noted for the messages.
    fn aggregate_of(
        &mut self,
        code: Op,
        operands: Vec<Expr>,
        written: &[&Logic],
        skip: bool,
    ) -> Expr {
        let at = self.aggregates;
        self.aggregates += 1;
        // The rank of a missing cell is missing in its row alone.
        if !skip && code != Op::Rank {
            let args = written.iter().map(|a| (*a).clone()).collect();
            let op = code.operator();
            self.kept_missing.push((at, Logic::Call { op, args }));
        }
        Expr::Aggregate {
            op: code,
            operands,
            at,
            skip,
        }
    }

    /// `rank()` of its compiled argument, written as `arg`: a column whose cells have an
    /// order, which is numbers, dates, date-times, and an ordered factor by its levels.
    /// Its value has no unit, and is exact: a whole number or a half.
    fn ranks(
        &mut self,
        mut parts: Vec<(Expr, Ty)>,
        (arg, written): (&Logic, &[&Logic]),
        path: &str,
    ) -> (Expr, Ty) {
        let (x, t) = parts.remove(0);
        let factor = self.factor_cell(&x).map(|(_, ordered)| ordered);
        let is_ordered = match (factor, &t) {
            (Some(ordered), _) => ordered,
            (None, t) => matches!(
                t,
                Ty::Number { .. }
                    | Ty::Date
                    | Ty::Posixct
                    | Ty::Civil
                    | Ty::Any
                    | Ty::SemiStructured
            ),
        };
        if !is_ordered {
            let of_factor = factor.is_some();
            let fault = Fault::wrong(
                Shape::Operand,
                Operator::Rank,
                "must take",
                phrase!["numbers, dates, date-times, or ", ORDERED_FACTOR],
            );
            let fault = match of_factor {
                true => fault
                    .found(phrase![expr(arg), ", ", UNORDERED_FACTOR])
                    .hint(phrase![DECLARE_ORDER]),
                false => fault.found(&t),
            };
            return self.error("rule_type", &format!("{path}/0"), fault);
        }
        let ty = Ty::Number {
            unit: None,
            exact: true,
            int: false,
        };
        (self.aggregate_of(Op::Rank, vec![x], written, false), ty)
    }

    /// `cor()` of its compiled arguments `parts`, written as `args`: two columns of
    /// numbers, and the name of a coefficient other than Pearson's. Its value has no unit.
    fn correlation(
        &mut self,
        parts: Vec<(Expr, Ty)>,
        args: &[&Logic],
        (written, skip): (&[&Logic], bool),
        path: &str,
    ) -> (Expr, Ty) {
        let op = Operator::Cor;
        let before = self.errors.len();
        for (i, (x, t)) in parts.iter().take(2).enumerate() {
            let at = format!("{path}/{i}");
            if has_value_of_each_row(x) {
                self.expect_number(t, &at, || expr(args[i]));
                continue;
            }
            let fault = Fault::wrong(Shape::Operand, op, "must take", "two columns of numbers");
            self.error("rule_aggregate", &at, fault.found(expr(args[i])));
        }
        if let Some(third) = parts.get(2) {
            let at = format!("{path}/2");
            let of = (op, "coefficient", &*at);
            let is_named =
                matches!(&third.0, Expr::Lit(Scalar::Str(x)) if Coefficient::parse(x).is_ok());
            if !is_named {
                let [pearson, spearman] = ["pearson", "spearman"].map(|x| Part::Str((*x).into()));
                let expected = phrase![pearson, " or ", spearman];
                self.argument(of, expected, expr(args[2]), None);
            }
        }
        if self.errors.len() > before {
            return (Expr::Lit(Scalar::Null), Ty::Any);
        }
        let operands = parts.into_iter().map(|(e, _)| e).collect();
        let ty = Ty::Number {
            unit: None,
            exact: false,
            int: false,
        };
        (self.aggregate_of(Op::Cor, operands, written, skip), ty)
    }

    /// A call of a typed function: `["ns::f", name, argument, ...]`.
    fn call(&mut self, args: &[&Logic], path: &str) -> (Expr, Ty) {
        if !self.calls {
            return self.error(
                "rule_call",
                path,
                Fault::wrong(
                    Shape::Place,
                    "a typed function",
                    "must be called by",
                    phrase![
                        "an expression of ",
                        Part::Function("R8::calc"),
                        " in ",
                        Part::Series(
                            vec![
                                Part::Function("R8::set"),
                                Part::Function("R8::summarize"),
                                Part::Function("R8::map"),
                            ],
                            "or",
                        ),
                    ],
                )
                .found("a rule or a computed field"),
            );
        }
        let form = || {
            Fault::wrong(
                Shape::Form,
                Operator::Call,
                "must take",
                "a function's qualified name, then the name of each parameter given and its argument",
            )
        };
        let Some(function) = args.first().and_then(|a| a.as_str()) else {
            return self.error("rule_call", path, form());
        };
        if args.len() % 2 != 1 {
            return self.error("rule_call", path, form());
        }
        let q = match QualifiedName::parse(function) {
            Ok(q) => q,
            Err(_) => {
                return self.error(
                    "rule_call",
                    &format!("{path}/0"),
                    Fault::wrong(
                        Shape::Form,
                        phrase!["the function of ", Operator::Call],
                        "must be",
                        phrase!["a qualified name, such as ", Part::Token("ns::f")],
                    )
                    .found(Part::Str(function.to_string())),
                );
            }
        };
        let lookup = self.lookup;
        let Some(f) = lookup.function_of(&q) else {
            return self.error(
                "rule_call_unknown",
                &format!("{path}/0"),
                Fault::unknown(&q.to_string(), Among::Functions, []),
            );
        };
        // One value of a scalar type.
        let returned = match &f.return_type {
            Some(ReturnType::Type(t)) => Some(t.present()),
            _ => None,
        };
        let (ty, kind) = match returned {
            Some(FieldType::Logical) => (Ty::Bool, Kind::Logical),
            Some(FieldType::Integer(_)) => (
                Ty::Number {
                    unit: None,
                    exact: true,
                    int: true,
                },
                Kind::Integer,
            ),
            Some(FieldType::Double(_)) => (
                Ty::Number {
                    unit: None,
                    exact: false,
                    int: false,
                },
                Kind::Double,
            ),
            Some(FieldType::Character(_)) => (Ty::String, Kind::Character),
            Some(FieldType::Date) => (Ty::Date, Kind::Date),
            Some(FieldType::Posixct { .. } | FieldType::PosixctOpen { .. }) => {
                (Ty::Posixct, Kind::DateTime)
            }
            Some(FieldType::CivilDatetime) => (Ty::Civil, Kind::Civil),
            _ => {
                // The declared return type in notation and the hint, in the
                // words of the refusal of a map of the function
                // (`not_mappable_function`).
                let found = match &f.return_type {
                    Some(ReturnType::Type(t)) => {
                        phrase![Part::Declared(t.clone())]
                    }
                    Some(ReturnType::SelfType(_)) => phrase!["its own type"],
                    None => phrase!["no declared return type"],
                };
                let fault = Fault::wrong(
                    Shape::Operand,
                    typed(&q),
                    "must return",
                    phrase![
                        "one logical, integer, double, string, date, date-time, or civil date-time, with ",
                        Part::Argument("allow_missing", Box::new(crate::diagnostic::call::logical(true))),
                        " or without it",
                    ],
                )
                .found(found)
                .hint_of(
                    returned
                        .is_some()
                        .then(|| phrase![Part::Action(crate::problem::action::HostAction::MapOverGroups)]),
                );
                return self.error("rule_call_type", path, fault);
            }
        };
        // The arguments given, by parameter.
        let mut given: Vec<(&str, &Logic, usize)> = Vec::with_capacity(args.len() / 2);
        for (i, pair) in args[1..].chunks(2).enumerate() {
            let at = 1 + 2 * i;
            let Some(p) = pair[0].as_str() else {
                return self.error("rule_call", &format!("{path}/{at}"), form());
            };
            if !f.params.iter().any(|x| x.name() == p) {
                return self.error(
                    "rule_call_argument",
                    &format!("{path}/{at}"),
                    Fault::unknown(
                        p,
                        Among::Parameters(q.to_string()),
                        f.params.iter().map(|x| x.name()),
                    ),
                );
            }
            if given.iter().any(|(g, _, _)| *g == p) {
                return self.error(
                    "rule_call_argument",
                    &format!("{path}/{at}"),
                    Fault::wrong(
                        Shape::Form,
                        "each parameter of a call",
                        "must be",
                        "given once",
                    )
                    .found(phrase![name(p), " twice"]),
                );
            }
            given.push((p, pair[1], at + 1));
        }
        let mut out = Vec::with_capacity(f.params.len());
        for p in &f.params {
            let pname = p.name();
            if pname == "..." {
                return self.error(
                    "rule_call_argument",
                    path,
                    Fault::wrong(
                        Shape::Place,
                        "a function that an expression calls",
                        "must have",
                        "named parameters",
                    )
                    .found(phrase![Part::Token("..."), " in ", typed(&q)]),
                );
            }
            let arg = given.iter().find(|(g, _, _)| *g == pname);
            let full = match p {
                crate::ir::ParamDef::Full(x) if x.ty.is_some() => x,
                _ => {
                    return self.error(
                        "rule_call_argument",
                        path,
                        Fault::wrong(
                            Shape::Place,
                            "a parameter of a function that an expression calls",
                            "must have",
                            "a type",
                        )
                        .found(phrase![
                            name(pname),
                            " of ",
                            typed(&q),
                            ", without one"
                        ]),
                    );
                }
            };
            let Some(ty) = &full.ty else {
                unreachable!("matched above")
            };
            let Some((_, a, at)) = arg else {
                match (&full.default, &full.host_default) {
                    (Some(d), _) => out.push(CallArg {
                        name: pname.into(),
                        value: ArgValue::Default(d.clone()),
                    }),
                    (None, Some(_)) => {
                        return self.error(
                            "rule_call_argument",
                            path,
                            Fault::wrong(
                                Shape::Place,
                                "a default that an expression takes",
                                "must be",
                                "a constant",
                            )
                            .found(phrase![
                                "the default of ",
                                name(pname),
                                " of ",
                                typed(&q),
                                ", an expression in ",
                                Part::Host,
                            ])
                            .hint(phrase!["the call gives ", name(pname)]),
                        );
                    }
                    (None, None) => {
                        return self.error(
                            "rule_call_argument",
                            path,
                            Fault::wrong(
                                Shape::Arity,
                                phrase!["a call of ", typed(&q)],
                                "must give",
                                name(pname),
                            ),
                        );
                    }
                }
                continue;
            };
            let at = format!("{path}/{at}");
            let cells = matches!(
                ty.present(),
                FieldType::Vec { .. } | FieldType::Factor { .. } | FieldType::FactorOpen { .. }
            );
            let scalar = matches!(
                ty.present(),
                FieldType::Logical
                    | FieldType::Integer(_)
                    | FieldType::Double(_)
                    | FieldType::Character(_)
                    | FieldType::Date
                    | FieldType::Posixct { .. }
                    | FieldType::PosixctOpen { .. }
                    | FieldType::CivilDatetime
            );
            if cells {
                let before = self.errors.len();
                let (e, t) = self.compile(a, &at);
                if self.errors.len() > before {
                    return (Expr::Lit(Scalar::Null), Ty::Any);
                }
                if !has_value_of_each_row(&e) {
                    return self.error(
                        "rule_call_argument",
                        &at,
                        Fault::wrong(
                            Shape::Operand,
                            phrase![name(pname), " of ", typed(&q)],
                            "must take",
                            "the cells of a column in the rows of each group",
                        )
                        .found("one value for the rows"),
                    );
                }
                let kind = kind_of(&t);
                // The cells of date-times take the zone of the operands
                // that supply them, which the parameter's type of any zone
                // takes unset where they supply two.
                let zone = if kind == Kind::DateTime {
                    match self.zone_of(&e, Decides::parameter(ty), false) {
                        Ok(z) => z,
                        Err((code, fault)) => return self.error(code, &at, *fault),
                    }
                } else {
                    None
                };
                out.push(CallArg {
                    name: pname.into(),
                    value: ArgValue::Cells {
                        expr: e,
                        kind,
                        zone,
                    },
                });
            } else if scalar {
                if !matches!(
                    a,
                    Logic::Null
                        | Logic::Bool(_)
                        | Logic::Integer(_)
                        | Logic::Double(_)
                        | Logic::String(_)
                ) {
                    return self.error(
                        "rule_call_argument",
                        &at,
                        Fault::wrong(
                            Shape::Operand,
                            phrase![name(pname), " of ", typed(&q)],
                            "must take",
                            phrase![
                                "one constant, or ",
                                Part::Token("val()"),
                                " of a value of ",
                                Part::Host,
                            ],
                        ),
                    );
                }
                out.push(CallArg {
                    name: pname.into(),
                    value: ArgValue::Constant((*a).clone()),
                });
            } else {
                return self.error(
                    "rule_call_argument",
                    &at,
                    Fault::wrong(
                        Shape::Place,
                        "a parameter that an expression gives",
                        "must be",
                        phrase![
                            "of ",
                            Part::Function("R8::vec"),
                            ", of a factor, or of a scalar type",
                        ],
                    )
                    .found(phrase![
                        name(pname),
                        " of ",
                        typed(&q),
                        ", of ",
                        &Ty::of(ty, None),
                    ]),
                );
            }
        }
        let at = self.aggregates;
        self.aggregates += 1;
        (
            Expr::Call {
                function: q,
                args: out,
                kind,
                at,
                returns: returned.and_then(Supply::from_declared_type),
            },
            ty,
        )
    }

    fn step(
        &mut self,
        ty: &Ty,
        seg: &str,
        path: &str,
        of: &dyn Fn() -> Logic,
    ) -> Option<(Step, Ty)> {
        let member = |t: Ty| Some((Step::Field(seg.to_string(), None), t));
        let column = |t: Ty| Some((Step::Column(seg.to_string()), t));
        self.no_value = NoValue::Unstated;
        self.supply = None;
        match ty {
            // A member of a semi-structured value is a semi-structured value.
            Ty::SemiStructured => member(Ty::SemiStructured),
            // A child's field has the type of its parent's, so a guarantee
            // reads a field that the struct declares by that type, and its call
            // knows what it keeps. A rule reads the value's own type.
            Ty::Subtype(q) if self.result.is_some() => {
                let declared = match members(self.lookup, q) {
                    Some(Members::Struct(fields)) => fields.iter().find(|f| f.name.as_str() == seg),
                    _ => None,
                };
                member(declared.map_or(Ty::Any, |f| {
                    self.reads(&f.ty);
                    Ty::of(&f.ty, f.unit.as_deref())
                }))
            }
            Ty::Any | Ty::Dyn(_) | Ty::Subtype(_) => member(Ty::Any),
            Ty::Table { columns, open } => match columns.iter().find(|c| c.name.as_str() == seg) {
                // A column is a vector of its type; a factor is one already.
                Some(c) => {
                    self.no_value = NoValue::Cells;
                    column(match Ty::of(&c.ty, c.unit.as_deref()) {
                        f @ Ty::Factor { .. } => f,
                        t => Ty::Array(Box::new(t)),
                    })
                }
                None if *open => column(Ty::Array(Box::new(Ty::Any))),
                None => {
                    self.error(
                        "rule_field",
                        path,
                        Fault::unknown(
                            seg,
                            Among::FieldColumns,
                            columns.iter().map(|c| c.name.as_str()),
                        ),
                    );
                    None
                }
            },
            Ty::Map { value, ordered } => {
                let s = if *ordered {
                    Step::OrderedKey(seg.to_string())
                } else {
                    Step::Key(seg.to_string())
                };
                Some((s, (**value).clone()))
            }
            Ty::Named(q) => match members(self.lookup, q) {
                // A declared table type reads as a table of its columns.
                None => match self.lookup.find(q) {
                    Some(TypeDef::Table(t)) => {
                        let table = Ty::Table {
                            columns: t.columns.iter().map(|c| c.field.clone()).collect(),
                            open: t.open,
                        };
                        self.step(&table, seg, path, of)
                    }
                    _ => member(Ty::Any),
                },
                Some(Members::Struct(fields)) => {
                    match fields.iter().position(|f| f.name.as_str() == seg) {
                        Some(at) => {
                            let f = &fields[at];
                            self.reads(&f.ty);
                            Some((
                                Step::Field(seg.to_string(), Some(at as u32)),
                                Ty::of(&f.ty, f.unit.as_deref()),
                            ))
                        }
                        None => {
                            self.error(
                                "rule_field",
                                path,
                                Fault::unknown(
                                    seg,
                                    Among::StructFields(q.to_string()),
                                    fields.iter().map(|f| f.name.as_str()),
                                ),
                            );
                            None
                        }
                    }
                }
                Some(Members::Enum { variants, .. }) => {
                    // A value of a variant without the field holds none, whatever
                    // the field's type states.
                    self.no_value = NoValue::Unstated;
                    let mut found: Option<Ty> = None;
                    let mut unknown = false;
                    for (_, vf) in &variants {
                        let fields = match vf {
                            VariantFields::None => continue,
                            VariantFields::Fields(f) => *f,
                            VariantFields::Wrapped(Some(f)) => *f,
                            VariantFields::Wrapped(None) => {
                                unknown = true;
                                continue;
                            }
                        };
                        if let Some(f) = fields.iter().find(|f| f.name.as_str() == seg) {
                            let t = Ty::of(&f.ty, f.unit.as_deref());
                            match &found {
                                Some(prev) if erase_exact(prev) != erase_exact(&t) => {
                                    self.error(
                                        "rule_field_ambiguous",
                                        path,
                                        Fault::wrong(
                                            Shape::Form,
                                            name(seg),
                                            "must have",
                                            phrase![
                                                "one type in the variants of ",
                                                Part::TypeName(q.to_string()),
                                            ],
                                        )
                                        .found("different types"),
                                    );
                                    return None;
                                }
                                _ => found = Some(t),
                            }
                        }
                    }
                    match found {
                        Some(t) => member(t),
                        None if unknown => member(Ty::Any),
                        None => {
                            self.error(
                                "rule_field",
                                path,
                                Fault::unknown(seg, Among::VariantFields(q.to_string()), []),
                            );
                            None
                        }
                    }
                }
            },
            other => {
                let fault = Fault::NoFields {
                    of: phrase![expr(&of())],
                    held: phrase![other],
                    name: seg.to_string(),
                };
                self.error("rule_field", path, fault);
                None
            }
        }
    }

    fn operation(&mut self, operator: Operator, args: &[&Logic], path: &str) -> (Expr, Ty) {
        let op = operator;
        if operator == Operator::Call {
            return self.call(args, path);
        }
        if matches!(operator, Operator::Map | Operator::Filter) {
            return self.array_refused(op, args, path);
        }
        if operator == Operator::Range {
            return self.range_refused(args, path);
        }
        if let Names::Columns { aggregates, .. } = self.names {
            use Operator as O;
            match operator {
                O::Mean => return self.aggregate(Op::Mean, op, args, aggregates, path),
                O::Sum => return self.aggregate(Op::Sum, op, args, aggregates, path),
                O::Min => return self.aggregate(Op::Min, op, args, aggregates, path),
                O::Max => return self.aggregate(Op::Max, op, args, aggregates, path),
                O::Median => return self.aggregate(Op::Median, op, args, aggregates, path),
                O::Sd => return self.aggregate(Op::Sd, op, args, aggregates, path),
                O::Variance => return self.aggregate(Op::Variance, op, args, aggregates, path),
                O::Quantile => return self.aggregate(Op::Quantile, op, args, aggregates, path),
                O::NDistinct => return self.aggregate(Op::NDistinct, op, args, aggregates, path),
                O::NaCount => return self.aggregate(Op::NaCount, op, args, aggregates, path),
                O::NNonmissing => {
                    return self.aggregate(Op::NNonmissing, op, args, aggregates, path);
                }
                O::OmitMissing => return self.omission_refused(args, path),
                O::First => return self.aggregate(Op::First, op, args, aggregates, path),
                O::Last => return self.aggregate(Op::Last, op, args, aggregates, path),
                O::N => return self.aggregate(Op::N, op, args, aggregates, path),
                O::Count => return self.aggregate(Op::Count, op, args, aggregates, path),
                O::Cor => return self.aggregate(Op::Cor, op, args, aggregates, path),
                O::Rank => return self.aggregate(Op::Rank, op, args, aggregates, path),
                O::RowNumber => {
                    return self.aggregate(Op::RowNumber, op, args, aggregates, path);
                }
                O::IsNull => {
                    return self.error(
                        "rule_type",
                        path,
                        Fault::wrong(Shape::Place, Operator::IsNull, "must test", "a field")
                            .found("a cell of a row")
                            .hint(phrase![Operator::IsNa, " tests a cell"]),
                    );
                }
                O::Length
                | O::Subset
                | O::IsSubsequence
                | O::InBounds
                | O::Disjoint
                | O::NonIncreasing
                | O::NonDecreasing
                | O::Nrow
                | O::Ncol
                | O::Dim
                | O::Colnames
                | O::Rownames
                | O::ColumnTypes
                | O::Levels
                | O::All
                | O::Any
                | O::IsVariant => {
                    return self.error(
                        "rule_type",
                        path,
                        Fault::wrong(Shape::Place, op, "must read", "a whole field")
                            .found("a cell of a row"),
                    );
                }
                _ => {}
            }
        }
        match operator {
            Operator::N | Operator::Count | Operator::RowNumber => {
                return self.error(
                    "rule_aggregate",
                    path,
                    Fault::wrong(Shape::Place, op, "must count", "the rows of a table")
                        .found("a rule of a value, which has none"),
                );
            }
            Operator::Cor => {
                return self.error(
                    "rule_aggregate",
                    path,
                    Fault::wrong(Shape::Place, op, "must read", "two columns of a table")
                        .found("a field"),
                );
            }
            Operator::Rank => {
                return self.error(
                    "rule_aggregate",
                    path,
                    Fault::wrong(Shape::Place, op, "must read", "a column of a table")
                        .found("a field"),
                );
            }
            Operator::NaRm | Operator::NaRmIf => {
                return self.error(
                    "rule_na_rm",
                    path,
                    Fault::wrong(
                        Shape::Place,
                        Part::Token("na.rm = TRUE"),
                        "must leave out",
                        "the missing cells of the column that an aggregate reads",
                    )
                    .hint(phrase!["as in ", Example::MeanNaRm]),
                );
            }
            Operator::Each => {
                return self.error(
                    "rule_each",
                    path,
                    Fault::wrong(
                        Shape::Place,
                        Operator::Each,
                        "must select",
                        phrase![
                            "the columns of an expression of ",
                            Part::Series(
                                vec![
                                    Part::Function("R8::summarize"),
                                    Part::Function("R8::set"),
                                    Part::Function("R8::map"),
                                ],
                                "or",
                            ),
                        ],
                    )
                    .hint("a rule and a computed field read each column by its name"),
                );
            }
            Operator::IsNa => {
                if !self.arity(op, args, path) {
                    return (Expr::Lit(Scalar::Null), Ty::Bool);
                }
                let mut of = self.compile(args[0], &format!("{path}/0"));
                self.tested_double(args[0], &mut of);
                let (e, t) = of;
                if matches!(e, Expr::Var { .. }) && self.no_value == NoValue::Absent {
                    return self.error(
                        "rule_type",
                        path,
                        Fault::wrong(
                            Shape::Operand,
                            Operator::IsNa,
                            "must test",
                            "a missing value",
                        )
                        .found("a field that is absent where it holds no value")
                        .hint(phrase![Operator::IsNull, " tests an absent field"]),
                    );
                }
                // One factor, whose cell may be missing, is read as an atomic
                // value is; a table's factor column holds several cells.
                let factor = matches!(t, Ty::Factor { .. })
                    && matches!(e, Expr::Var { .. })
                    && self.no_value != NoValue::Cells;
                if !factor && !is_atomic(&t) && !matches!(t, Ty::Any | Ty::SemiStructured) {
                    return self.error(
                        "rule_type",
                        path,
                        Fault::wrong(Shape::Operand, Operator::IsNa, "must take", "one value")
                            .found(&t),
                    );
                }
                return (Expr::IsNa(Box::new(e)), Ty::Bool);
            }
            Operator::IsNan => {
                if !self.arity(op, args, path) {
                    return (Expr::Lit(Scalar::Null), Ty::Bool);
                }
                let (e, t) = self.compile(args[0], &format!("{path}/0"));
                self.expect_number(&t, &format!("{path}/0"), || expr(args[0]));
                return (Expr::IsNan(Box::new(e)), Ty::Bool);
            }
            Operator::IsFinite => {
                if !self.arity(op, args, path) {
                    return (Expr::Lit(Scalar::Null), Ty::Bool);
                }
                let (e, t) = self.compile(args[0], &format!("{path}/0"));
                self.expect_number(&t, &format!("{path}/0"), || expr(args[0]));
                // `is.finite(x)`: `FALSE` where `x` is missing or `NaN`, and
                // otherwise whether `|x|` is below infinity.
                return (
                    Expr::If(vec![
                        Expr::IsNa(Box::new(e.clone())),
                        Expr::Lit(Scalar::Bool(false)),
                        Expr::IsNan(Box::new(e.clone())),
                        Expr::Lit(Scalar::Bool(false)),
                        Expr::Op(
                            Op::Lt,
                            vec![
                                Expr::Op(Op::Abs, vec![e]),
                                Expr::Lit(Scalar::Num(f64::INFINITY)),
                            ],
                        ),
                    ]),
                    Ty::Bool,
                );
            }
            Operator::RequireNonmissing => {
                if !self.arity(op, args, path) {
                    return (Expr::Lit(Scalar::Null), Ty::Any);
                }
                let (e, t) = self.compile(args[0], &format!("{path}/0"));
                return (Expr::or_else(e, Expr::Op(Op::Required, Vec::new())), t);
            }
            Operator::Coalesce => {
                if !self.arity(op, args, path) {
                    return (Expr::Lit(Scalar::Null), Ty::Any);
                }
                let mut parts = self.operands(args, path);
                self.read_dates(&mut parts, path, &|_| true, Some(Operator::Coalesce));
                let mut result = Ty::Any;
                for (i, (_, t)) in parts.iter().enumerate() {
                    if result == Ty::Any {
                        result = t.clone();
                    } else if *t != Ty::Any {
                        let refused = || replacement_refused(args, &result, t);
                        let at = format!("{path}/{i}");
                        result =
                            self.one_value_type(Operator::Coalesce, (&result, t), &at, refused);
                    }
                }
                let mut parts = parts.into_iter().map(|(e, _)| e);
                let (a, b) = (parts.next(), parts.next());
                let (a, b) = a.zip(b).expect("two operands");
                return (Expr::or_else(a, b), result);
            }
            Operator::LooseEq | Operator::LooseNe => {
                let strict = if operator == Operator::LooseEq {
                    "==="
                } else {
                    "!=="
                };
                return self.error(
                    "rule_loose_equality",
                    path,
                    Fault::wrong(
                        Shape::Form,
                        "equality in R8 rules",
                        "must be",
                        phrase!["strict, ", Part::Doc(Doc::Key(strict.to_string()))],
                    )
                    .found(phrase![
                        Part::Doc(Doc::Key(op.as_str().to_string())),
                        ", JSONLogic's loose equality",
                    ]),
                );
            }
            Operator::IsNull => {
                if !self.arity(op, args, path) {
                    return (Expr::Lit(Scalar::Null), Ty::Bool);
                }
                let before = self.errors.len();
                let (e, _) = self.compile(args[0], &format!("{path}/0"));
                if self.errors.len() > before {
                    return (Expr::Lit(Scalar::Null), Ty::Bool);
                }
                // The names that a matrix may leave out are absent, as a field is.
                if !matches!(
                    e,
                    Expr::Var { .. } | Expr::Op(Op::Colnames | Op::Rownames, _)
                ) {
                    return self.error(
                        "rule_type",
                        path,
                        Fault::wrong(
                            Shape::Operand,
                            Operator::IsNull,
                            "must take",
                            phrase!["a field, ", Operator::Colnames, ", or ", Operator::Rownames],
                        ),
                    );
                }
                if self.no_value == NoValue::Missing {
                    return self.error(
                        "rule_type",
                        path,
                        Fault::wrong(
                            Shape::Operand,
                            Operator::IsNull,
                            "must test",
                            "an absent field",
                        )
                        .found(phrase![
                            "a field whose missing value is ",
                            expr(&Logic::Null)
                        ])
                        .hint(phrase![Operator::IsNa, " tests a missing value"]),
                    );
                }
                return (Expr::IsNull(Box::new(e)), Ty::Bool);
            }
            Operator::IsVariant => return self.is_variant(args, path),
            Operator::Levels => {
                if !self.arity(op, args, path) {
                    return (Expr::Lit(Scalar::Null), Ty::Any);
                }
                let (e, t) = self.compile(args[0], &format!("{path}/0"));
                // A semi-structured value is one of the seven kinds, never a
                // factor: refused here, as a value of unknown type is at
                // evaluation.
                let declared = match &t {
                    Ty::Factor { levels } => levels.clone(),
                    Ty::Any => None,
                    // A column that an open table does not declare, which
                    // its evaluation finds a factor or refuses.
                    Ty::Array(e) if **e == Ty::Any => None,
                    other => {
                        return self.error(
                            "rule_type",
                            path,
                            Fault::wrong(Shape::Operand, Operator::Levels, "must take", FACTOR)
                                .found(other),
                        );
                    }
                };
                return (
                    Expr::Levels {
                        value: Box::new(e),
                        declared,
                    },
                    Ty::Array(Box::new(Ty::String)),
                );
            }
            Operator::All | Operator::Any => {
                return self.quantifier(operator == Operator::All, args, path);
            }
            Operator::Contains | Operator::StartsWith | Operator::EndsWith | Operator::Matches => {
                return self.search(op, args, path);
            }
            Operator::Replace
            | Operator::ReplaceMatches
            | Operator::ExtractMatch
            | Operator::ExtractPart => {
                return self.rewrite(op, args, path);
            }
            Operator::ParseDouble
            | Operator::ParseDate
            | Operator::ParseLogical
            | Operator::ParseInstant
            | Operator::ParseCivilDatetime => {
                return self.parse_text(op, args, path);
            }
            Operator::WithTimeZone
            | Operator::Date
            | Operator::Year
            | Operator::Month
            | Operator::Day
            | Operator::Weekday
            | Operator::WeekdayName
            | Operator::MonthName
            | Operator::Hour => {
                return self.read_time(op, args, path);
            }
            Operator::MinutesBetween => {
                return self.time_between(TimeUnit::Minute, op, args, path);
            }
            Operator::HoursBetween => return self.time_between(TimeUnit::Hour, op, args, path),
            Operator::DaysBetween => return self.time_between(TimeUnit::Day, op, args, path),
            Operator::YearsBetween => return self.time_between(TimeUnit::Year, op, args, path),
            Operator::Round if args.len() == 2 => return self.round_to(op, args, path),
            Operator::InBounds => return self.in_bounds(args, path),
            Operator::Disjoint => return self.disjoint(args, path),
            Operator::If => {
                // An even count of operands has no final value; fewer than two
                // has no condition and value. Each raises one condition.
                if args.len() >= 2 && args.len().is_multiple_of(2) {
                    return self.error(
                        "rule_if_without_else",
                        path,
                        super::fault::if_without_else(args, self.place),
                    );
                }
                if args.len() < 2 {
                    return self.error(
                        "rule_arity",
                        path,
                        Fault::wrong(
                            Shape::Arity,
                            Operator::If,
                            "must take",
                            "condition and value pairs and a final value",
                        )
                        .found(count(args.len(), "operand", "operands")),
                    );
                }
                let mut parts = self.operands(args, path);
                let n = parts.len();
                // The values are at the odd places and the last.
                let value = |i: usize| i % 2 == 1 || i + 1 == n;
                self.read_dates(&mut parts, path, &value, Some(Operator::If));
                let mut result = Ty::Any;
                for (i, (_, t)) in parts.iter().enumerate() {
                    if !value(i) {
                        self.expect_bool(
                            t,
                            &format!("{path}/{i}"),
                            phrase!["an ", Operator::If, " condition"],
                        );
                    } else if result == Ty::Any {
                        result = t.clone();
                    } else if *t != Ty::Any {
                        let at = format!("{path}/{i}");
                        let refused = || {
                            Fault::wrong(
                                Shape::Operand,
                                Operator::If,
                                "must give",
                                "values of one type",
                            )
                            .found(phrase![&result, " and ", t])
                        };
                        result = self.one_value_type(Operator::If, (&result, t), &at, refused);
                    }
                }
                return (
                    Expr::If(parts.into_iter().map(|(e, _)| e).collect()),
                    result,
                );
            }
            Operator::And | Operator::Or => {
                if !self.arity(op, args, path) {
                    return (Expr::Lit(Scalar::Null), Ty::Bool);
                }
                let parts = self.operands(args, path);
                for (i, (_, t)) in parts.iter().enumerate() {
                    self.expect_bool(t, &format!("{path}/{i}"), phrase!["an operand of ", op]);
                }
                let es = parts.into_iter().map(|(e, _)| e).collect();
                return (
                    if operator == Operator::And {
                        Expr::And(es)
                    } else {
                        Expr::Or(es)
                    },
                    Ty::Bool,
                );
            }
            _ => {}
        }
        let (code, _) =
            eager_operator(operator).expect("every other operator takes evaluated operands");
        if !self.arity(op, args, path) {
            return (Expr::Lit(Scalar::Null), Ty::Any);
        }
        let before = self.errors.len();
        let mut parts = self.operands(args, path);
        // A comparison with the missing constant, or with arithmetic of
        // constants of which one is missing, is missing for every value; a
        // value's absent field has one test, `is_null`. An operand with an
        // error compiles as the constant too.
        if self.errors.len() == before
            && matches!(
                code,
                Op::Eq | Op::Ne | Op::Lt | Op::Le | Op::Gt | Op::Ge | Op::In
            )
            && let Some((i, is_nan)) = (parts.iter().position(|(e, _)| missing_constant(e)))
                .map(|i| (i, false))
                .or_else(|| Some((parts.iter().position(|(e, _)| compares_nan(code, e))?, true)))
        {
            let is_known = |x: &&&Logic| {
                !crate::ir::build::is_constant(x) && !crate::ir::build::is_missing_constant(x)
            };
            let other = args.get(1 - i.min(1)).filter(is_known);
            let fault = Fault::ComparesMissing {
                is_nan,
                op,
                other: Box::new(other.map_or_else(|| super::fault::var("x"), |x| (*x).clone())),
                place: self.place,
                is_of_rows: matches!(self.names, Names::Columns { .. })
                    && self.place != ExprPlace::Arrays,
            };
            let code = if is_nan {
                "rule_nan_constant"
            } else {
                "rule_missing_constant"
            };
            return self.error(code, path, fault);
        }
        if matches!(
            code,
            Op::Eq | Op::Ne | Op::Lt | Op::Le | Op::Gt | Op::Ge | Op::In
        ) {
            self.read_dates(&mut parts, path, &|_| true, None);
            if code != Op::In {
                for (x, of) in args.iter().zip(&mut parts) {
                    self.tested_double(x, of);
                }
            }
            if matches!(code, Op::Eq | Op::Ne | Op::In) {
                self.labels(&parts, path);
                self.names_of_part(&parts, path);
            } else if let Some(numbers) = self.by_names(&parts, path, args) {
                return (Expr::Op(code, numbers), Ty::Bool);
            } else if self.by_levels(op, &parts, path, args) {
                let operands = parts.into_iter().map(|(e, _)| e).collect();
                return (Expr::Op(code, operands), Ty::Bool);
            }
        }
        if matches!(code, Op::In | Op::Subset) {
            self.read_dates_of_items(&mut parts, path);
        }
        if code == Op::In {
            self.membership(&parts, path, args);
        }
        if matches!(code, Op::Eq | Op::Ne | Op::In) {
            self.cases(&parts, path, args);
        }
        if code == Op::Sub
            && self.errors.len() == before
            && self.is_difference_of_times(&parts, args, path)
        {
            return (Expr::Lit(Scalar::Null), Ty::Any);
        }
        if code == Op::Subset
            && let [(a, at), (b, bt)] = &parts[..]
            && let (Some(a), Some(b)) = (items_of(a, at), items_of(b, bt))
        {
            self.one_type(op, &a, &b, path);
        }
        let tys: Vec<Ty> = parts.iter().map(|(_, t)| t.clone()).collect();
        let mut result = self.type_op(code, op, &tys, path, args);
        if code == Op::Pow
            && is_exact_power(&parts)
            && let Ty::Number { exact, .. } = &mut result
        {
            *exact = true;
        }
        // Strict equality of a double that arithmetic computed fails on a
        // rounding difference: 0.1 + 0.2 is not 0.3.
        if matches!(code, Op::Eq | Op::Ne) {
            for (i, (e, t)) in parts.iter().enumerate() {
                if rounds(e) && matches!(t, Ty::Number { exact: false, .. }) {
                    self.error(
                        "rule_float_equality",
                        &format!("{path}/{i}"),
                        Fault::wrong(Shape::Operand, op, "must compare", "exact values")
                            .found("a double computed by arithmetic, which rounding makes inexact")
                            .hint(phrase![
                                "compare the difference with a tolerance, as in ",
                                Example::Tolerance,
                            ]),
                    );
                }
            }
        }
        let mut operands: Vec<Expr> = parts.into_iter().map(|(e, _)| e).collect();
        if code == Op::AsDouble {
            let x = operands.pop().expect("`as_double` takes one operand");
            return (x, result);
        }
        (checked_integer(Expr::Op(code, operands), &result), result)
    }

    fn type_op(&mut self, code: Op, op: Operator, t: &[Ty], path: &str, args: &[&Logic]) -> Ty {
        let num = Ty::Number {
            unit: None,
            exact: true,
            int: false,
        };
        match code {
            Op::Eq | Op::Ne => {
                self.equality(&t[0], &t[1], path, op);
                Ty::Bool
            }
            Op::Lt | Op::Le | Op::Gt | Op::Ge => {
                self.comparable(&t[0], &t[1], path, op, args);
                Ty::Bool
            }
            Op::Not => {
                self.expect_bool(
                    &t[0],
                    &format!("{path}/0"),
                    phrase!["the operand of ", Operator::Not],
                );
                Ty::Bool
            }
            // `min()` and `max()` of one array: its smallest or largest
            // element.
            Op::Min | Op::Max if t.len() == 1 && matches!(t[0], Ty::Array(_)) => {
                let Ty::Array(e) = &t[0] else { unreachable!() };
                if **e == Ty::Position {
                    return Ty::Position;
                }
                self.expect_number(e, &format!("{path}/0"), || {
                    phrase!["each element of ", expr(args[0])]
                });
                match &**e {
                    n @ Ty::Number { .. } => n.clone(),
                    _ => num,
                }
            }
            Op::Add | Op::Sub | Op::Min | Op::Max => {
                for (i, x) in t.iter().enumerate() {
                    self.expect_number(x, &format!("{path}/{i}"), || expr(args[i]));
                }
                let mut unit = unit_of(&t[0]).map(str::to_string);
                for x in &t[1..] {
                    let a = Ty::Number {
                        unit: unit.clone(),
                        exact: true,
                        int: false,
                    };
                    unit = self.same_unit(&a, x, path, op);
                }
                Ty::Number {
                    unit,
                    exact: t.iter().all(exact_of),
                    int: t.iter().all(int_of),
                }
            }
            Op::Mul | Op::Div | Op::FloorMod | Op::FloorDiv | Op::IntegerMod | Op::IntegerDiv => {
                for (i, x) in t.iter().enumerate() {
                    self.expect_number(x, &format!("{path}/{i}"), || expr(args[i]));
                }
                Ty::Number {
                    unit: None,
                    // A floored quotient is whole, or infinite.
                    exact: code == Op::FloorDiv || (code != Op::Div && t.iter().all(exact_of)),
                    int: code != Op::Div && t.iter().all(int_of),
                }
            }
            Op::Floor | Op::Ceiling | Op::Round | Op::Trunc => {
                self.expect_number(&t[0], &format!("{path}/0"), || expr(args[0]));
                Ty::Number {
                    unit: unit_of(&t[0]).map(str::to_string),
                    exact: true,
                    int: false,
                }
            }
            Op::Abs | Op::NanToMissing => {
                self.expect_number(&t[0], &format!("{path}/0"), || expr(args[0]));
                Ty::Number {
                    unit: unit_of(&t[0]).map(str::to_string),
                    exact: exact_of(&t[0]),
                    int: int_of(&t[0]),
                }
            }
            // The unit of a power is not one of the field's.
            Op::Pow => {
                for (i, x) in t.iter().enumerate() {
                    self.expect_number(x, &format!("{path}/{i}"), || expr(args[i]));
                }
                Ty::Number {
                    unit: None,
                    exact: false,
                    int: false,
                }
            }
            // The unit of a root or a logarithm is not one of the field's.
            Op::Sqrt | Op::Log | Op::Exp | Op::Log10 | Op::Log2 | Op::Log1p => {
                self.expect_number(&t[0], &format!("{path}/0"), || expr(args[0]));
                Ty::Number {
                    unit: None,
                    exact: false,
                    int: false,
                }
            }
            Op::Sign => {
                self.expect_number(&t[0], &format!("{path}/0"), || expr(args[0]));
                num
            }
            Op::AsInteger => {
                self.expect_number(&t[0], &format!("{path}/0"), || expr(args[0]));
                Ty::Number {
                    unit: unit_of(&t[0]).map(str::to_string),
                    exact: true,
                    int: true,
                }
            }
            Op::AsDouble => {
                self.expect_number(&t[0], &format!("{path}/0"), || expr(args[0]));
                Ty::Number {
                    unit: unit_of(&t[0]).map(str::to_string),
                    exact: exact_of(&t[0]),
                    int: false,
                }
            }
            Op::Sum | Op::Mean | Op::Median | Op::Sd | Op::Variance | Op::Quantile => match &t[0] {
                Ty::Array(e) => {
                    self.expect_number(e, &format!("{path}/0"), || {
                        phrase!["each element of ", expr(args[0])]
                    });
                    if code == Op::Quantile {
                        self.expect_number(&t[1], &format!("{path}/1"), || expr(args[1]));
                    }
                    match &**e {
                        Ty::Number { unit, exact, int } => Ty::Number {
                            unit: if code == Op::Variance {
                                None
                            } else {
                                unit.clone()
                            },
                            exact: *exact && code == Op::Sum,
                            int: *int && code == Op::Sum,
                        },
                        _ => num,
                    }
                }
                Ty::Any | Ty::SemiStructured => num,
                other => {
                    self.error(
                        "rule_type",
                        &format!("{path}/0"),
                        Fault::wrong(Shape::Operand, op, "must take", "an array of numbers")
                            .found(other),
                    );
                    num
                }
            },
            // The number of characters is an integer, as R's nchar() gives it.
            Op::Nchar | Op::Trim | Op::ToLowercase | Op::ToUppercase => {
                if !matches!(t[0], Ty::String | Ty::Any | Ty::SemiStructured) {
                    self.error(
                        "rule_type",
                        &format!("{path}/0"),
                        Fault::wrong(Shape::Operand, op, "must take", "a string").found(&t[0]),
                    );
                }
                match code {
                    Op::Nchar => Ty::Number {
                        unit: None,
                        exact: true,
                        int: true,
                    },
                    _ => Ty::String,
                }
            }
            // `membership()` and `search()` check the operands.
            Op::In | Op::Contains | Op::StartsWith | Op::EndsWith | Op::Matches => Ty::Bool,
            // `rewrite()` checks the operands.
            Op::Replace | Op::ReplaceMatches | Op::ExtractMatch | Op::ExtractPart => Ty::String,
            // `parse_text()` checks the operands.
            Op::ParseDouble => PARSED,
            Op::ParseDate => Ty::Date,
            Op::ParseLogical => Ty::Bool,
            Op::ParseInstant => Ty::Posixct,
            Op::ParseCivilDatetime => Ty::Civil,
            // `read_time()` checks the operands.
            Op::WithTimeZone => Ty::Posixct,
            Op::Part(TimePart::Date) => Ty::Date,
            Op::Part(part) if part.names().is_some() => Ty::String,
            Op::Part(_) => WHOLE,
            // `time_between()` checks the operands.
            Op::Between(_) => num,
            Op::Cat => {
                for (i, x) in t.iter().enumerate() {
                    if !matches!(
                        x,
                        Ty::String
                            | Ty::Number { .. }
                            | Ty::Date
                            | Ty::Posixct
                            | Ty::Civil
                            | Ty::Any
                            | Ty::SemiStructured
                    ) {
                        let fault = Fault::wrong(
                            Shape::Operand,
                            Operator::Cat,
                            "must join",
                            "strings, numbers, dates, and date-times",
                        )
                        .found(x);
                        let fault = match x {
                            Ty::Bool => {
                                let words = ["yes", "no"].map(|w| Logic::String(w.into()));
                                let [yes, no] = words;
                                let chosen = crate::ir::build::call(
                                    Operator::If,
                                    vec![args[i].clone(), yes, no],
                                );
                                fault.hint(phrase![
                                    "give the text of each case, as in ",
                                    expr(&chosen)
                                ])
                            }
                            _ => fault,
                        };
                        self.error("rule_type", &format!("{path}/{i}"), fault);
                    }
                }
                Ty::String
            }
            // R's length(): the number of elements of a vector or a factor.
            Op::Length => {
                match &t[0] {
                    Ty::Array(_) | Ty::Factor { .. } | Ty::Raw | Ty::Any | Ty::SemiStructured => {}
                    Ty::String => {
                        self.error(
                            "rule_type",
                            &format!("{path}/0"),
                            Fault::wrong(
                                Shape::Operand,
                                Operator::Length,
                                "must count",
                                "the elements of a vector or a factor",
                            )
                            .found("a string")
                            .hint(phrase![Operator::Nchar, " counts a string's characters"]),
                        );
                    }
                    Ty::Table { .. } => {
                        self.error(
                            "rule_type",
                            &format!("{path}/0"),
                            Fault::wrong(
                                Shape::Operand,
                                Operator::Length,
                                "must count",
                                "the elements of a vector or a factor",
                            )
                            .found("a table")
                            .hint(phrase![Operator::Nrow, " counts its rows"]),
                        );
                    }
                    other => {
                        self.error(
                            "rule_type",
                            &format!("{path}/0"),
                            Fault::wrong(
                                Shape::Operand,
                                Operator::Length,
                                "must count",
                                "the elements of a vector or a factor",
                            )
                            .found(other),
                        );
                    }
                }
                num
            }
            Op::InBounds => Ty::Bool,
            Op::Subset => {
                for (i, x) in t.iter().enumerate() {
                    if !matches!(
                        x,
                        Ty::Array(_) | Ty::Factor { .. } | Ty::Any | Ty::SemiStructured
                    ) {
                        self.error(
                            "rule_type",
                            &format!("{path}/{i}"),
                            Fault::wrong(Shape::Operand, Operator::Subset, "must take", "arrays")
                                .found(x),
                        );
                    }
                }
                Ty::Bool
            }
            Op::IsSubsequence => {
                let mut elements = Vec::with_capacity(2);
                for (i, x) in t.iter().enumerate() {
                    elements.push(match x {
                        Ty::Array(e) => (**e).clone(),
                        Ty::Factor { .. } => Ty::String,
                        Ty::Any | Ty::SemiStructured => Ty::Any,
                        _ => {
                            self.error(
                                "rule_type",
                                &format!("{path}/{i}"),
                                Fault::wrong(Shape::Operand, op, "must take", "two vectors")
                                    .found(x),
                            );
                            return Ty::Bool;
                        }
                    });
                }
                self.equality(&elements[0], &elements[1], path, op);
                Ty::Bool
            }
            Op::NonIncreasing | Op::NonDecreasing => {
                let ok = match &t[0] {
                    Ty::Array(e) => {
                        matches!(
                            **e,
                            Ty::Number { .. } | Ty::Date | Ty::Posixct | Ty::Civil | Ty::Any
                        )
                    }
                    Ty::Any | Ty::SemiStructured => true,
                    _ => false,
                };
                if !ok {
                    self.error(
                        "rule_type",
                        &format!("{path}/0"),
                        Fault::wrong(
                            Shape::Operand,
                            op,
                            "must take",
                            "an array of numbers, dates, or date-times",
                        )
                        .found(&t[0]),
                    );
                }
                Ty::Bool
            }
            Op::N | Op::Count | Op::Cor | Op::Rank | Op::RowNumber => num,
            Op::Required => Ty::Any,
            Op::OmitMissing => match &t[0] {
                Ty::Factor { .. } => Ty::Array(Box::new(Ty::String)),
                t @ (Ty::Array(_) | Ty::SemiStructured | Ty::Any) => t.clone(),
                other => {
                    let fault = Fault::wrong(Shape::Operand, op, "must take", "a vector");
                    self.error("rule_type", &format!("{path}/0"), fault.found(other));
                    Ty::Any
                }
            },
            // Of a vector in a rule of a value: its elements, or a factor's
            // labels.
            Op::NDistinct | Op::NaCount | Op::NNonmissing | Op::First | Op::Last => {
                let element = match &t[0] {
                    Ty::Array(e) => Some((**e).clone()),
                    Ty::Factor { .. } => Some(Ty::String),
                    Ty::SemiStructured => Some(Ty::SemiStructured),
                    Ty::Any => Some(Ty::Any),
                    _ => None,
                };
                // Values without a scalar reading, which are not counted as
                // distinct.
                let whole = |e: &Ty| match e {
                    Ty::Dyn(_)
                    | Ty::Subtype(_)
                    | Ty::Raw
                    | Ty::Matrix(_)
                    | Ty::Map { .. }
                    | Ty::Table { .. } => true,
                    Ty::Named(q) => {
                        matches!(members(self.lookup, q), Some(Members::Struct(_)))
                    }
                    _ => false,
                };
                let takes = match &t[0] {
                    Ty::Array(_) => "a vector of scalars",
                    _ => "a vector",
                };
                let element = element.filter(|e| code != Op::NDistinct || !whole(e));
                match element {
                    None => {
                        self.error(
                            "rule_type",
                            &format!("{path}/0"),
                            Fault::wrong(Shape::Operand, op, "must take", takes).found(&t[0]),
                        );
                        num
                    }
                    Some(e) if matches!(code, Op::First | Op::Last) => e,
                    Some(_) => num,
                }
            }
            Op::Nrow | Op::Ncol | Op::Colnames | Op::ColumnTypes => {
                let sized = match &t[0] {
                    Ty::Matrix(_) => code != Op::ColumnTypes,
                    Ty::Table { .. } | Ty::Dyn(_) | Ty::Any => true,
                    // A table type, or a type that the lookup does not hold.
                    Ty::Named(q) => members(self.lookup, q).is_none(),
                    _ => false,
                };
                if !sized {
                    let takes = match code {
                        Op::ColumnTypes => "a table",
                        _ => "a table or a matrix",
                    };
                    self.error(
                        "rule_type",
                        &format!("{path}/0"),
                        Fault::wrong(Shape::Operand, op, "must take", takes).found(&t[0]),
                    );
                }
                match code {
                    Op::Colnames => Ty::Array(Box::new(Ty::String)),
                    Op::ColumnTypes => Ty::ColumnTypes,
                    _ => num,
                }
            }
            Op::Rownames => {
                if !matches!(t[0], Ty::Matrix(_) | Ty::Any) {
                    self.error(
                        "rule_type",
                        &format!("{path}/0"),
                        Fault::wrong(Shape::Operand, op, "must take", "a matrix").found(&t[0]),
                    );
                }
                Ty::Array(Box::new(Ty::String))
            }
            Op::Dim => {
                if !matches!(t[0], Ty::Matrix(_) | Ty::Any) {
                    self.error(
                        "rule_type",
                        &format!("{path}/0"),
                        Fault::wrong(
                            Shape::Operand,
                            Operator::Dim,
                            "must take",
                            "a matrix or an array",
                        )
                        .found(&t[0]),
                    );
                }
                Ty::Array(Box::new(num))
            }
        }
    }

    /// `contains(x, part)`, `starts_with(x, prefix)`, `ends_with(x, suffix)`, and
    /// `matches(x, pattern)`: `x` is a string, and the second operand a string,
    /// a list of strings of which one is enough, or, but for `matches()`, a
    /// string of the row. The constants are compiled here, once. An empty one is
    /// refused, since every string holds it.
    fn search(&mut self, op: Operator, args: &[&Logic], path: &str) -> (Expr, Ty) {
        let refused = (Expr::Lit(Scalar::Null), Ty::Bool);
        if !self.arity(op, args, path) {
            return refused;
        }
        let before = self.errors.len();
        let mut parts = self.operands(args, path);
        let (Some((sought, sought_type)), Some((x, x_type))) = (parts.pop(), parts.pop()) else {
            return refused;
        };
        if self.errors.len() > before {
            return refused;
        }
        let written =
            |x: &Logic, y: &Logic| expr(&crate::ir::build::call(op, vec![x.clone(), y.clone()]));
        let is_string = |t: &Ty| matches!(t, Ty::String | Ty::Any | Ty::SemiStructured);
        let is_constant = |e: &Expr| matches!(e, Expr::Lit(_));
        if is_constant(&x) && !is_constant(&sought) {
            let fault = Fault::wrong(
                Shape::Operand,
                phrase!["the first argument of ", op],
                "must be",
                "the string that is searched",
            );
            let hint = phrase!["write ", written(args[1], args[0])];
            let fault = fault.found(expr(args[0])).hint(hint);
            self.error("rule_type", &format!("{path}/0"), fault);
            return refused;
        }
        if !is_string(&x_type) || missing_constant(&x) {
            let fault = Fault::wrong(Shape::Operand, op, "must take", "a string");
            let fault = match missing_constant(&x) {
                true => fault.found(expr(args[0])),
                false => fault.found(&x_type),
            };
            let hint = matches!(x_type, Ty::Array(_)).then(|| {
                let test = vec![Logic::element(), args[1].clone().into_closure()];
                let test = crate::ir::build::call(op, test);
                let test = Logic::quantifier(Operator::All, args[0].clone(), test);
                phrase!["to test each element, write ", expr(&test)]
            });
            self.error("rule_type", &format!("{path}/0"), fault.hint_of(hint));
            return refused;
        }
        let at = format!("{path}/1");
        let argument = super::sought::sought_name(op).expect("a function that searches");
        let subject = || phrase![name(argument), " of ", op];
        let items = match &sought {
            Expr::Lit(x @ Scalar::Str(_)) => std::slice::from_ref(x),
            Expr::Lit(Scalar::Array(xs)) => &xs[..],
            _ if is_constant(&sought) || !is_string(&sought_type) => {
                let fault = Fault::wrong(
                    Shape::Operand,
                    subject(),
                    "must be",
                    "a string or a list of strings",
                );
                let fault = match missing_constant(&sought) {
                    true => fault.found(expr(args[1])),
                    false => fault.found(&sought_type),
                };
                self.error("rule_type", &at, fault);
                return refused;
            }
            _ if op == Operator::Matches => {
                let fault = Fault::wrong(
                    Shape::Operand,
                    subject(),
                    "must be",
                    "the same string or list of strings for every row",
                );
                let other = crate::ir::build::call(
                    Operator::Contains,
                    vec![args[0].clone(), args[1].clone()],
                );
                let fault = fault.found(expr(args[1])).hint(phrase![
                    "to search for the text of ",
                    expr(args[1]),
                    " in each row, write ",
                    expr(&other),
                ]);
                self.error("rule_type", &at, fault);
                return refused;
            }
            _ => {
                let (code, _) = eager_operator(op).expect("a function that searches");
                return (Expr::Op(code, vec![x, sought]), Ty::Bool);
            }
        };
        let is_list = matches!(sought_type, Ty::Array(_));
        let place = |i: usize| match is_list {
            true => format!("{at}/{i}"),
            false => at.clone(),
        };
        let mut texts: Vec<Box<str>> = Vec::with_capacity(items.len());
        for (i, item) in items.iter().enumerate() {
            let Scalar::Str(text) = item else {
                let fault = Fault::wrong(Shape::Operand, subject(), "must hold", "strings alone")
                    .found(phrase![&type_of_constant(item), " in the list"]);
                self.error("rule_type", &place(i), fault);
                return refused;
            };
            if text.is_empty() {
                let empty = crate::ir::build::call(
                    Operator::StrictEq,
                    vec![args[0].clone(), Logic::String("".into())],
                );
                let fault = Fault::wrong(
                    Shape::Operand,
                    subject(),
                    "must hold",
                    "at least one character",
                )
                .found(match is_list {
                    true => phrase![Part::Str(String::new()), " in the list"],
                    false => phrase![Part::Str(String::new())],
                })
                .hint(phrase!["to test for an empty string, write ", expr(&empty)]);
                self.error("rule_type", &place(i), fault);
                return refused;
            }
            if op != Operator::Matches
                && let Some(fault) = case_fault(&x, text, is_list, subject())
            {
                self.error("rule_type", &place(i), fault);
                return refused;
            }
            texts.push(text.as_str().into());
        }
        if texts.is_empty() {
            let fault = Fault::wrong(
                Shape::Operand,
                subject(),
                "must hold",
                "at least one string",
            )
            .found("an empty list");
            self.error("rule_type", &at, fault);
            return refused;
        }
        match super::sought::Sought::new(op, texts) {
            Ok(sought) => {
                let (code, _) = eager_operator(op).expect("a function that searches");
                let sought = Expr::Lit(Scalar::Sought(Arc::new(sought)));
                (Expr::Op(code, vec![x, sought]), Ty::Bool)
            }
            Err(i) => {
                let wrong = match args[1] {
                    Logic::Array(xs) => &xs[i],
                    x => x,
                };
                let literal = crate::ir::build::call(
                    Operator::Contains,
                    vec![args[0].clone(), wrong.clone()],
                );
                let fault = Fault::wrong(
                    Shape::Operand,
                    subject(),
                    "must be",
                    "a valid regular expression",
                )
                .found(expr(wrong))
                .hint(phrase![
                    "to search for this text as it is written, write ",
                    expr(&literal)
                ]);
                self.error("rule_pattern", &place(i), fault);
                refused
            }
        }
    }

    /// The refusal of `op`, `map()` or `filter()` over an array, in a rule, a filter, or a
    /// calculation over a table. Its hint is the calculation or the condition that the
    /// function states, over the column that it reads, where that compiles; else one of
    /// the name that the function reads, with an example where its values are numbers.
    fn array_refused(&mut self, op: Operator, args: &[&Logic], path: &str) -> (Expr, Ty) {
        let of_columns = matches!(self.names, Names::Columns { .. });
        let calculates = matches!(self.place, ExprPlace::Calculation | ExprPlace::Arrays);
        if let [of @ Logic::Path(_), Logic::Closure(f)] = args
            && of_columns
            && goes_by_row(f.body())
            && let Some(e) = f.body().with_element(of)
            && let Some(t) = self.type_of(&e, path)
            && ((calculates && op == Operator::Map) || t == Ty::Bool)
        {
            let hint = match (calculates, op) {
                (false, _) => phrase!["to test each row, write ", expr(&e)],
                (true, Operator::Map) => phrase!["to calculate for each row, write ", expr(&e)],
                _ => phrase![
                    "to calculate over some of the rows, first filter the table by ",
                    expr(&e)
                ],
            };
            return self.unavailable(op, path, hint);
        }
        let mut of = args.first().copied();
        while let Some(Logic::Call {
            op: Operator::Map | Operator::Filter,
            args,
        }) = of
        {
            of = args.first();
        }
        let of = of.filter(|of| matches!(of, Logic::Path(_)));
        let ty = of.and_then(|of| self.type_of(of, path));
        let number = |t: &Ty, n| matches!(t, Ty::Number { .. }).then_some(Logic::Integer(n));
        let example = |op, x: &Logic, n| crate::ir::build::call(op, vec![x.clone(), n]);
        let mut hint = if of_columns && calculates {
            phrase!["write a calculation on the column itself"]
        } else if of_columns {
            phrase!["write a condition on the column itself"]
        } else {
            let items = match (of, &ty) {
                (Some(of), Some(Ty::Array(_))) => expr(of),
                _ => Part::Words("an array"),
            };
            let (any, all) = (Operator::Any, Operator::All);
            phrase!["test the items of ", items, " with ", any, " or ", all]
        };
        let such = match (of, &ty) {
            (Some(of), Some(Ty::Array(t))) if !of_columns => number(t, 1).map(|n| {
                let test = example(Operator::Lt, &Logic::element(), n);
                Logic::quantifier(Operator::All, of.clone(), test)
            }),
            (Some(of), Some(t)) if of_columns => number(t, 2).map(|n| {
                let by = if calculates {
                    Operator::Mul
                } else {
                    Operator::Gt
                };
                example(by, of, n)
            }),
            _ => None,
        };
        if let Some(e) = such {
            hint.0.extend([Part::Words(", such as "), expr(&e)]);
        }
        self.unavailable(op, path, hint)
    }

    /// The refusal of `range()`, whose hint is the smallest and the largest value, each a
    /// value of its own.
    fn range_refused(&mut self, args: &[&Logic], path: &str) -> (Expr, Ty) {
        let ends = [Operator::Min, Operator::Max].map(|op| {
            let end = crate::ir::build::call(op, args.iter().map(|x| (*x).clone()).collect());
            let compiles = args.len() == 1 && self.type_of(&end, path).is_some();
            if compiles { expr(&end) } else { Part::Op(op) }
        });
        let [low, high] = ends;
        let hint = phrase![
            low,
            " and ",
            high,
            " give the smallest and the largest value"
        ];
        self.unavailable(Operator::Range, path, hint)
    }

    /// The type of `e`, where it compiles without an error, which is not kept.
    fn type_of(&mut self, e: &Logic, path: &str) -> Option<Ty> {
        let before = self.errors.len();
        let (_, t) = self.compile(e, path);
        let compiles = self.errors.len() == before;
        self.errors.truncate(before);
        compiles.then_some(t)
    }

    /// The refusal of `op`, a function over an array, in the place of the expression.
    fn unavailable(&mut self, op: Operator, path: &str, hint: Phrase) -> (Expr, Ty) {
        let place = match self.place {
            ExprPlace::Rule => "in a rule",
            ExprPlace::Filter => "in the condition of a filter",
            ExprPlace::Calculation | ExprPlace::Arrays => "in a column of a table",
        };
        // A statement calls `map()` and `filter()` over a table too.
        let what = match (self.place, op) {
            (ExprPlace::Rule, _) | (_, Operator::Range) => phrase![op],
            _ => phrase![op, " over an array"],
        };
        self.error(
            "rule_operator",
            path,
            Fault::Unavailable { what, place, hint },
        )
    }

    /// Whether the expression is a rule of a type, which refuses `op`, a function that
    /// changes a string or reads a value from it: a missing result would satisfy the
    /// rule, and a changed one would hide what the value holds.
    fn is_in_rule_of_type(&mut self, op: Operator, path: &str) -> bool {
        if self.place != ExprPlace::Rule {
            return false;
        }
        let place = "in a filter or in a calculation";
        let fault = Fault::wrong(Shape::Place, op, "must stand", place);
        let fault = fault
            .found("in the rule of a type")
            .hint(phrase![Operator::Matches, " tests what a string holds"]);
        self.error("rule_operator", path, fault);
        true
    }

    /// Whether `x`, the first operand of `op`, written as `written`, is a string; a
    /// refusal where it is none. A number and a date need no reading by
    /// [`Compiler::parse_text()`].
    fn is_string(
        &mut self,
        (x, t): (&Expr, &Ty),
        op: Operator,
        written: &Logic,
        path: &str,
    ) -> bool {
        let is_missing = missing_constant(x);
        if matches!(t, Ty::String | Ty::Any | Ty::SemiStructured) && !is_missing {
            return true;
        }
        let fault = Fault::wrong(Shape::Operand, op, "must take", "a string");
        let fault = match is_missing {
            true => fault.found(expr(written)),
            false => fault.found(t),
        };
        let hint = match (op, t) {
            (Operator::ParseDouble, Ty::Number { .. }) => {
                let double = crate::ir::build::call(Operator::AsDouble, vec![written.clone()]);
                Some(phrase![expr(&double), " gives a number as a double"])
            }
            (Operator::ParseDate, Ty::Date) => {
                Some(phrase![expr(written), " is a date; use it without ", op])
            }
            (Operator::ParseDate, Ty::Posixct | Ty::Civil) => {
                let date = self.date_call((x, t), written);
                Some(phrase![
                    "to read the date of a date-time, write ",
                    expr(&date)
                ])
            }
            (Operator::ParseInstant, Ty::Posixct) => Some(phrase![
                expr(written),
                " is a date-time; use it without ",
                op
            ]),
            (Operator::ParseCivilDatetime, Ty::Civil) => Some(phrase![
                expr(written),
                " is a civil date-time; use it without ",
                op
            ]),
            (Operator::ParseLogical, Ty::Bool) => {
                Some(phrase![expr(written), " is a logical; use it without ", op])
            }
            (Operator::ParseLogical, Ty::Number { .. }) => {
                let one = vec![written.clone(), Logic::Integer(1)];
                let test = crate::ir::build::call(Operator::StrictEq, one);
                Some(phrase!["to read 1 as true, write ", expr(&test)])
            }
            _ => None,
        };
        self.error("rule_type", &format!("{path}/0"), fault.hint_of(hint));
        false
    }

    /// `parse_double()` and the other functions named `parse_*()`, whose string is read at
    /// each row, and whose format of a date, strings of a logical, and zone are compiled.
    fn parse_text(&mut self, op: Operator, args: &[&Logic], path: &str) -> (Expr, Ty) {
        let (code, _) = eager_operator(op).expect("a function of a string");
        let ty = match op {
            Operator::ParseDate => Ty::Date,
            Operator::ParseLogical => Ty::Bool,
            Operator::ParseInstant => Ty::Posixct,
            Operator::ParseCivilDatetime => Ty::Civil,
            _ => PARSED,
        };
        let refused = (Expr::Lit(Scalar::Null), ty.clone());
        if !self.arity(op, args, path) || self.is_in_rule_of_type(op, path) {
            return refused;
        }
        let before = self.errors.len();
        let (x, t) = self.compile(args[0], &format!("{path}/0"));
        if self.errors.len() > before || !self.is_string((&x, &t), op, args[0], path) {
            return refused;
        }
        let mut operands = vec![x];
        if args.len() > 1 {
            let constant = match op {
                Operator::ParseLogical => {
                    let strings = self.logical_strings(args, path);
                    strings.map(|x| Scalar::LogicalStrings(Arc::new(x)))
                }
                Operator::ParseInstant => {
                    let zone = self.zone_constant(op, args, path);
                    zone.map(|x| Scalar::Zone(Arc::new(x)))
                }
                _ => {
                    let format = self.date_format(args, path);
                    format.map(|x| Scalar::DateFormat(Arc::new(x)))
                }
            };
            let Some(constant) = constant else {
                return refused;
            };
            operands.push(Expr::Lit(constant));
        }
        (Expr::Op(code, operands), ty)
    }

    /// `with_time_zone(x, time_zone)`, `date(x)`, and the functions of a part, such as
    /// `hour(x)`. The first gives the instants of `x` the zone, their instants kept. The
    /// others read a clock: that of the zone that the operands of `x` give an instant, which
    /// is refused where they give none ([`Compiler::clock_zone()`]), and a civil date-time as
    /// it is written. The parts of a date are read from a date too, and a constant text
    /// stands for a date in each function but `hour()` and `with_time_zone()`.
    fn read_time(&mut self, op: Operator, args: &[&Logic], path: &str) -> (Expr, Ty) {
        let (code, _) = eager_operator(op).expect("a function of a date-time");
        let ty = match op {
            Operator::WithTimeZone => Ty::Posixct,
            Operator::Date => Ty::Date,
            Operator::WeekdayName | Operator::MonthName => Ty::String,
            _ => WHOLE,
        };
        let refused = (Expr::Lit(Scalar::Null), ty.clone());
        if !self.arity(op, args, path) {
            return refused;
        }
        let before = self.errors.len();
        let at = format!("{path}/0");
        let (mut x, mut t) = self.compile(args[0], &at);
        if self.errors.len() > before {
            return refused;
        }
        if op == Operator::Date || of_date(op) {
            let is_text = matches!(x, Expr::Lit(Scalar::Str(_)));
            if !self.reads_date(op, (&mut x, &mut t), &at) {
                return refused;
            }
            if is_text && op == Operator::Date {
                return (x, t);
            }
        }
        if !self.is_date_time((&x, &t), op, args, &at) {
            return refused;
        }
        let zone = match (op, &t) {
            (Operator::WithTimeZone, _) => match self.zone_constant(op, args, path) {
                Some(zone) => Some(zone),
                None => return refused,
            },
            (_, Ty::Posixct) => match self.clock_zone(&x, op, args[0], &at) {
                Some(zone) => Some(zone),
                None => return refused,
            },
            _ => None,
        };
        let zone = zone.map(|zone| Expr::Lit(Scalar::Zone(Arc::new(zone))));
        (Expr::Op(code, [x].into_iter().chain(zone).collect()), ty)
    }

    /// Whether `x`, the first of the operands `args` of `op`, is a date-time that
    /// [`Compiler::read_time()`] takes; a refusal where it is none.
    fn is_date_time(
        &mut self,
        (x, t): (&Expr, &Ty),
        op: Operator,
        args: &[&Logic],
        at: &str,
    ) -> bool {
        use crate::ir::build::call;
        let is_missing = missing_constant(x);
        let sets_zone = op == Operator::WithTimeZone;
        let is_taken = match t {
            Ty::Posixct | Ty::Any => true,
            Ty::Civil => !sets_zone,
            Ty::Date => of_date(op),
            _ => false,
        };
        if is_taken && !is_missing {
            return true;
        }
        let expected = match op {
            Operator::WithTimeZone => "a date-time",
            _ if of_date(op) => "a date, a date-time, or a civil date-time",
            _ => "a date-time or a civil date-time",
        };
        let written = || args[0].clone();
        let hint = match (op, t) {
            _ if is_missing => None,
            (Operator::Date, Ty::Date) => {
                Some(phrase![expr(args[0]), " is a date; use it without ", op])
            }
            (Operator::WithTimeZone, Ty::Date) => Some(phrase![
                "a date is the same in every time zone; use ",
                expr(args[0]),
                " without ",
                op
            ]),
            (_, Ty::Date) => Some(phrase!["a date holds no time of day"]),
            (_, Ty::Civil) => Some(phrase![
                Operator::Date,
                " and ",
                Operator::Hour,
                " read a civil date-time as it is written, without a time zone"
            ]),
            // A rule of a type reads no text.
            (_, Ty::String) if self.place != ExprPlace::Rule => {
                let read = match op {
                    Operator::WithTimeZone => {
                        call(Operator::ParseInstant, vec![written(), args[1].clone()])
                    }
                    Operator::Date => call(Operator::ParseDate, vec![written()]),
                    _ if of_date(op) => call(op, vec![call(Operator::ParseDate, vec![written()])]),
                    _ => {
                        let read = call(Operator::ParseCivilDatetime, vec![written()]);
                        call(op, vec![read])
                    }
                };
                Some(phrase!["to read a text, write ", expr(&read)])
            }
            _ => None,
        };
        let fault = Fault::wrong(Shape::Operand, op, "must take", expected);
        let fault = match is_missing {
            true => fault.found(expr(args[0])),
            false => fault.found(t),
        };
        self.error("rule_type", at, fault.hint_of(hint));
        false
    }

    /// The zone that a column, a field, or `with_time_zone()` gives the instants of `x`, or
    /// why none is stated: the end of the sentence that names `x`.
    fn stated_zone(&self, x: &Expr) -> Result<crate::civil::Zone, &'static str> {
        let is_open = |k: usize| {
            let supply = Supply::from_declared_type(&self.cells[k].ty);
            self.place == ExprPlace::Rule && supply == Some(Supply::Each)
        };
        let found = match (&self.names, x) {
            (_, Expr::Cell(k)) if is_open(*k) => Err(", whose type admits any time zone"),
            (Names::Fields(_), Expr::Var { .. }) => match &self.supply {
                Some(Supply::One(zone)) => Ok(zone.clone()),
                Some(Supply::Each) => Err(", whose type admits any time zone"),
                None => Err(", whose time zone is not known"),
            },
            (Names::Fields(_), e) if !matches!(e, Expr::Op(Op::WithTimeZone, _)) => {
                Err(", whose time zone is not known")
            }
            _ => self
                .zone_of(x, Decides::Operands, false)
                .map_err(|_| ", whose date-times can be in more than one time zone"),
        };
        let zone = found?.ok_or(", whose time zone is unset")?;
        let unknown = ", whose time zone is not in the IANA database";
        crate::civil::Zone::from_name(&zone).map_err(|_| unknown)
    }

    /// The zone whose clock `op` reads for the instants of `x`, written as `written`
    /// ([`Compiler::stated_zone()`]). Instants of an unset zone, of two zones, and of a type
    /// that admits any zone are refused, since their date and their hour would depend on a
    /// zone that nothing states.
    fn clock_zone(
        &mut self,
        x: &Expr,
        op: Operator,
        written: &Logic,
        at: &str,
    ) -> Option<crate::civil::Zone> {
        let zone = self.stated_zone(x);
        zone.map_err(|why| {
            let example = read_in_zone(op, written);
            let expected = "a date-time whose time zone is stated";
            let fault = Fault::wrong(Shape::Operand, op, "must read", expected);
            let fault = fault.found(phrase![expr(written), why]).hint(phrase![
                "state the time zone of the clock to read, as in ",
                expr(&example)
            ]);
            self.error("rule_zone", at, fault);
        })
        .ok()
    }

    /// `time_zone` of `parse_instant()` and of `with_time_zone()`, the second of their
    /// arguments: a name of the bundled IANA database.
    fn zone_constant(
        &mut self,
        op: Operator,
        args: &[&Logic],
        path: &str,
    ) -> Option<crate::civil::Zone> {
        let of = (op, "time_zone", &*format!("{path}/1"));
        let before = self.errors.len();
        let written = self.compile(args[1], of.2);
        if self.errors.len() > before {
            return None;
        }
        let text = self.text_constant(&written, args[1], of, true)?;
        crate::civil::Zone::from_name(text).ok().or_else(|| {
            let near = crate::zone::nearest(text);
            let hint = near.map(|z| phrase!["write ", expr(&Logic::String(z.into()))]);
            let expected = "the name of a time zone, such as \"Europe/Oslo\" or \"UTC\"";
            self.argument(of, expected, expr(args[1]), hint);
            None
        })
    }

    /// `true_strings` and `false_strings` of `parse_logical()`, the second and the third of
    /// its arguments: each one string or a list of them, and none in both.
    fn logical_strings(&mut self, args: &[&Logic], path: &str) -> Option<LogicalStrings> {
        let op = Operator::ParseLogical;
        let string = |text: &str| Logic::String(text.into());
        let mut lists: Vec<Vec<String>> = Vec::with_capacity(2);
        for (i, argument) in ["true_strings", "false_strings"].into_iter().enumerate() {
            let at = format!("{path}/{}", i + 1);
            let written = args.get(i + 1).copied().unwrap_or(&Logic::Null);
            if *written == Logic::Null {
                let given = |x: Option<&&Logic>, other: &str| match x {
                    Some(x) if **x != Logic::Null => (**x).clone(),
                    _ => Logic::Array([string(other)].into()),
                };
                let whole = vec![
                    args[0].clone(),
                    given(args.get(1), "yes"),
                    given(args.get(2), "no"),
                ];
                let whole = expr(&crate::ir::build::call(op, whole));
                let subject = phrase![name(argument), " of ", op];
                let other = ["false_strings", "true_strings"][i];
                let expected = phrase!["given together with ", name(other)];
                let fault = Fault::wrong(Shape::Operand, subject, "must be", expected);
                self.error("rule_type", &at, fault.hint(phrase!["write ", whole]));
                return None;
            }
            let before = self.errors.len();
            let (x, t) = self.compile(written, &at);
            if self.errors.len() > before {
                return None;
            }
            let texts: Option<Vec<String>> = match &x {
                Expr::Lit(Scalar::Str(x)) => Some(vec![x.to_string()]),
                Expr::Lit(Scalar::Array(xs)) if !xs.is_empty() => {
                    let text = |x: &Scalar| match x {
                        Scalar::Str(x) => Some(x.to_string()),
                        _ => None,
                    };
                    xs.iter().map(text).collect()
                }
                _ => None,
            };
            let Some(texts) = texts else {
                let found = match written {
                    Logic::Array(_) => phrase![expr(written)],
                    _ => phrase![&t],
                };
                let expected = "a string, or a list of one string or more";
                self.argument((op, argument, &at), expected, found, None);
                return None;
            };
            lists.push(texts);
        }
        match LogicalStrings::new(&lists[0], &lists[1]) {
            Ok(x) => Some(x),
            Err(both) => {
                let of = (op, "false_strings", &*format!("{path}/2"));
                let expected = phrase!["strings that are not in ", name("true_strings")];
                self.argument(of, expected, expr(&string(&both)), None);
                None
            }
        }
    }

    /// `date_format` of `parse_date()`, the second of its arguments.
    fn date_format(&mut self, args: &[&Logic], path: &str) -> Option<DateFormat> {
        let op = Operator::ParseDate;
        let at = format!("{path}/1");
        let before = self.errors.len();
        let written = self.compile(args[1], &at);
        if self.errors.len() > before {
            return None;
        }
        let text = self.text_constant(&written, args[1], (op, "date_format", &at), true)?;
        let fault = match DateFormat::new(text) {
            Ok(format) => return Some(format),
            Err(fault) => fault,
        };
        let token = Part::Token;
        let first = |op, with: [Logic; 2]| {
            let mut operands = vec![args[0].clone()];
            operands.extend(with);
            expr(&crate::ir::build::call(op, operands))
        };
        let string = |text: &str| Logic::String(text.into());
        let (expected, hint) = match fault {
            FormatFault::Century => {
                let year = match text.starts_with("%y") {
                    true => "^([0-9]{2})",
                    false => "([0-9]{2})$",
                };
                let call = first(Operator::ReplaceMatches, [string(year), string("20$1")]);
                (
                    phrase!["a format with a year of four digits, ", token("%Y")],
                    phrase![
                        "to read years of two digits, write their century first, as in ",
                        call
                    ],
                )
            }
            FormatFault::Time => {
                let call = first(Operator::ExtractPart, [string(" "), Logic::Integer(1)]);
                (
                    phrase!["the format of a date, without a time of day"],
                    phrase!["to read the date before a time, write ", call],
                )
            }
            FormatFault::NotOnce | FormatFault::Unknown => (
                phrase![
                    "a format with the year, the month, and the day, once each, such as ",
                    expr(&string("%d/%m/%Y"))
                ],
                phrase![
                    token("%Y"),
                    " is the year, ",
                    token("%m"),
                    " the number of the month, ",
                    token("%b"),
                    " its short name, ",
                    token("%B"),
                    " its whole name, ",
                    token("%d"),
                    " the day, and ",
                    token("%%"),
                    " a percent sign"
                ],
            ),
        };
        let subject = phrase![name("date_format"), " of ", op];
        let fault = Fault::wrong(Shape::Operand, subject, "must be", expected);
        self.error("rule_date", &at, fault.found(expr(args[1])).hint(hint));
        None
    }

    /// `replace()`, `replace_matches()`, `extract_match()`, and `extract_part()`, whose
    /// constants are checked and compiled ([`Rewrite`]).
    fn rewrite(&mut self, op: Operator, args: &[&Logic], path: &str) -> (Expr, Ty) {
        let refused = (Expr::Lit(Scalar::Null), Ty::String);
        if !self.arity(op, args, path) || self.is_in_rule_of_type(op, path) {
            return refused;
        }
        let before = self.errors.len();
        let mut parts = self.operands(args, path);
        if self.errors.len() > before {
            return refused;
        }
        let last = parts.split_off(1);
        let Some((x, x_type)) = parts.pop() else {
            return refused;
        };
        if !self.is_string((&x, &x_type), op, args[0], path) {
            return refused;
        }
        let compiled = match op {
            Operator::Replace => self.replace(&last, args, path),
            Operator::ReplaceMatches => self.replace_matches(&last, args, path),
            Operator::ExtractMatch => self.extract_match(&last, args, path),
            _ => self.extract_part(&last, args, path),
        };
        let Some(rewrite) = compiled else {
            return refused;
        };
        let is_of_row = matches!(rewrite, Rewrite::Replace { to: None, .. });
        let (code, _) = eager_operator(op).expect("a function of a string");
        let mut operands = vec![x, Expr::Lit(Scalar::Rewrite(Arc::new(rewrite)))];
        if is_of_row {
            operands.extend(last.into_iter().nth(1).map(|(to, _)| to));
        }
        (Expr::Op(code, operands), Ty::String)
    }

    /// `round(x, digits)`, whose `digits` is a constant: a whole number of decimal
    /// places, or for a negative one the power of ten that the result is a multiple of.
    /// Without decimal places the call is `round(x)`.
    fn round_to(&mut self, op: Operator, args: &[&Logic], path: &str) -> (Expr, Ty) {
        let refused = (Expr::Lit(Scalar::Null), Ty::Any);
        let before = self.errors.len();
        let mut parts = self.operands(args, path);
        if self.errors.len() > before {
            return refused;
        }
        let digits = parts.pop().map(|(digits, _)| digits);
        let (Some((x, t)), Some(digits)) = (parts.pop(), digits) else {
            return refused;
        };
        self.expect_number(&t, &format!("{path}/0"), || expr(args[0]));
        let places = match digits {
            Expr::Lit(Scalar::Num(k)) if k.fract() == 0.0 && k.abs() <= f64::from(i32::MAX) => k,
            ref digits => {
                let expected = match digits {
                    Expr::Lit(_) => "a whole number",
                    _ => "a whole number, the same for every row",
                };
                let at = format!("{path}/1");
                self.argument((op, "digits", &at), expected, expr(args[1]), None);
                return refused;
            }
        };
        let ty = Ty::Number {
            unit: unit_of(&t).map(str::to_string),
            exact: places <= 0.0 || exact_of(&t),
            int: false,
        };
        let mut operands = vec![x];
        if places != 0.0 {
            operands.push(digits);
        }
        (Expr::Op(Op::Round, operands), ty)
    }

    /// The refusal of the argument `argument` of `op`, at `at`, which must be
    /// `expected`.
    fn argument(
        &mut self,
        (op, argument, at): (Operator, &'static str, &str),
        expected: impl Into<Phrase>,
        found: impl Into<Phrase>,
        hint: Option<Phrase>,
    ) {
        let subject = phrase![name(argument), " of ", op];
        let fault = Fault::wrong(Shape::Operand, subject, "must be", expected);
        self.error("rule_type", at, fault.found(found).hint_of(hint));
    }

    /// The constant text of `argument` of `op`, which is no empty one unless `empty`.
    fn text_constant<'x>(
        &mut self,
        (x, t): &'x (Expr, Ty),
        written: &Logic,
        of: (Operator, &'static str, &str),
        empty: bool,
    ) -> Option<&'x str> {
        match x {
            Expr::Lit(Scalar::Str(text)) if empty || !text.is_empty() => Some(text),
            Expr::Lit(Scalar::Str(text)) => {
                let expected = "a string of at least one character";
                self.argument(of, expected, Part::Str(text.clone()), None);
                None
            }
            _ if *t == Ty::String && !missing_constant(x) => {
                let expected = "the same string for every row";
                self.argument(of, expected, expr(written), None);
                None
            }
            _ => {
                let found = match missing_constant(x) {
                    true => phrase![expr(written)],
                    false => phrase![t],
                };
                self.argument(of, "a string", found, None);
                None
            }
        }
    }

    /// The regular expression of `pattern` of `op`, which matches at least one
    /// character.
    fn pattern_constant(
        &mut self,
        x: &(Expr, Ty),
        op: Operator,
        args: &[&Logic],
        path: &str,
    ) -> Option<Regex> {
        let at = format!("{path}/1");
        let text = self.text_constant(x, args[1], (op, "pattern", &at), false)?;
        let subject = phrase![name("pattern"), " of ", op];
        let (expected, hint) = match Regex::new(text) {
            Ok(pattern) if !matches_empty(&pattern) => return Some(pattern),
            Ok(_) => {
                // `*` admits no character, and `+` needs one.
                let more = text.replace('*', "+");
                let is_better = Regex::new(&more).is_ok_and(|p| !matches_empty(&p));
                let more = Logic::String(more.into());
                let hint = is_better.then(|| phrase!["write ", expr(&more)]);
                (
                    "a regular expression that matches at least one character",
                    hint,
                )
            }
            Err(_) => {
                let hint = match (op, args) {
                    (Operator::ReplaceMatches, [x, from, to]) => {
                        let args = vec![(*x).clone(), (*from).clone(), (*to).clone()];
                        let call = crate::ir::build::call(Operator::Replace, args);
                        phrase!["to replace this text as it is written, write ", expr(&call)]
                    }
                    _ => {
                        let escaped = Logic::String(regex::escape(text).into());
                        phrase!["to find this text as it is written, write ", expr(&escaped)]
                    }
                };
                ("a valid regular expression", Some(hint))
            }
        };
        let fault = Fault::wrong(Shape::Operand, subject, "must be", expected);
        let fault = fault.found(expr(args[1])).hint_of(hint);
        self.error("rule_pattern", &at, fault);
        None
    }

    fn replace(&mut self, last: &[(Expr, Ty)], args: &[&Logic], path: &str) -> Option<Rewrite> {
        let op = Operator::Replace;
        let at = format!("{path}/1");
        let from = self.text_constant(&last[0], args[1], (op, "from", &at), false)?;
        let (to, to_type) = &last[1];
        let to = match to {
            Expr::Lit(Scalar::Str(to)) => Some(to.as_str().into()),
            _ if matches!(to_type, Ty::String | Ty::Any | Ty::SemiStructured)
                && !missing_constant(to) =>
            {
                None
            }
            _ => {
                let found = match missing_constant(to) {
                    true => phrase![expr(args[2])],
                    false => phrase![to_type],
                };
                let at = format!("{path}/2");
                self.argument(
                    (op, "to", &at),
                    "a string or a column of strings",
                    found,
                    None,
                );
                return None;
            }
        };
        let from = from.into();
        Some(Rewrite::Replace { from, to })
    }

    fn replace_matches(
        &mut self,
        last: &[(Expr, Ty)],
        args: &[&Logic],
        path: &str,
    ) -> Option<Rewrite> {
        let op = Operator::ReplaceMatches;
        let pattern = self.pattern_constant(&last[0], op, args, path)?;
        let at = format!("{path}/2");
        let to = self.text_constant(&last[1], args[2], (op, "to", &at), true)?;
        let fault = match Replacement::new(to, &pattern) {
            Ok(to) => return Some(Rewrite::ReplaceMatches { pattern, to }),
            Err(fault) => fault,
        };
        let (expected, hint) = match fault {
            ReferenceFault::Alone => (
                phrase![
                    "a string whose ",
                    Part::Token("$"),
                    " begins a reference, such as ",
                    Part::Token("$1")
                ],
                phrase![
                    "write ",
                    expr(&Logic::String("$$".into())),
                    " for a dollar sign"
                ],
            ),
            ReferenceFault::Unbraced(group) => (
                phrase!["a string with braces around its group"],
                phrase!["write ", expr(&braced(to, &group))],
            ),
            ReferenceFault::Unknown => {
                let groups = pattern.captures_len() - 1;
                let has = match groups {
                    0 => {
                        phrase!["the pattern has no group; put parentheses around the part to keep"]
                    }
                    n => phrase!["the pattern has ", Part::Count(n, "group", "groups")],
                };
                (
                    phrase!["a string that refers to groups of the pattern"],
                    has,
                )
            }
        };
        let subject = phrase![name("to"), " of ", op];
        let fault = Fault::wrong(Shape::Operand, subject, "must be", expected);
        let fault = fault.found(expr(args[2])).hint(hint);
        self.error("rule_pattern", &at, fault);
        None
    }

    fn extract_match(
        &mut self,
        last: &[(Expr, Ty)],
        args: &[&Logic],
        path: &str,
    ) -> Option<Rewrite> {
        let op = Operator::ExtractMatch;
        let pattern = self.pattern_constant(&last[0], op, args, path)?;
        let groups = pattern.captures_len() - 1;
        let Some((group, _)) = last.get(1) else {
            if groups == 0 {
                return Some(Rewrite::ExtractMatch { pattern, group: 0 });
            }
            let first = crate::ir::build::call(
                op,
                vec![args[0].clone(), args[1].clone(), Logic::Integer(1)],
            );
            let whole = crate::ir::build::call(
                op,
                vec![args[0].clone(), args[1].clone(), Logic::Integer(0)],
            );
            let subject = phrase![name("group"), " of ", op];
            let expected = "given where the pattern has a group, a part in parentheses";
            let fault = Fault::wrong(Shape::Operand, subject, "must be", expected);
            let fault = fault.hint(phrase![
                "write ",
                expr(&first),
                " for the first group, or ",
                expr(&whole),
                " for the whole match"
            ]);
            self.error("rule_pattern", path, fault);
            return None;
        };
        let at = format!("{path}/2");
        let chosen = match group {
            Expr::Lit(Scalar::Num(k)) => Some(number_text(*k)),
            Expr::Lit(Scalar::Str(name)) => Some(name.clone()),
            _ => None,
        };
        if let Some(group) = chosen.as_deref().and_then(|k| group_of(&pattern, k)) {
            return Some(Rewrite::ExtractMatch { pattern, group });
        }
        let expected = match chosen {
            Some(_) => "the number or the name of a group of the pattern",
            None => "the number or the name of a group of the pattern, the same for every row",
        };
        let hint = phrase!["the pattern has ", Part::Count(groups, "group", "groups")];
        self.argument((op, "group", &at), expected, expr(args[2]), Some(hint));
        None
    }

    fn extract_part(
        &mut self,
        last: &[(Expr, Ty)],
        args: &[&Logic],
        path: &str,
    ) -> Option<Rewrite> {
        let op = Operator::ExtractPart;
        let at = format!("{path}/1");
        let separator = self.text_constant(&last[0], args[1], (op, "separator", &at), false)?;
        let separator = separator.into();
        match last[1].0 {
            Expr::Lit(Scalar::Num(k)) if k >= 1.0 && k.fract() == 0.0 && k < 4e15 => {
                let at = k as usize - 1;
                Some(Rewrite::ExtractPart { separator, at })
            }
            ref position => {
                let at = format!("{path}/2");
                let expected = match position {
                    Expr::Lit(_) => "a whole number of at least 1",
                    _ => "a whole number of at least 1, the same for every row",
                };
                self.argument((op, "position", &at), expected, expr(args[2]), None);
                None
            }
        }
    }

    fn is_variant(&mut self, args: &[&Logic], path: &str) -> (Expr, Ty) {
        if !self.arity(Operator::IsVariant, args, path) {
            return (Expr::Lit(Scalar::Null), Ty::Bool);
        }
        let (e, t) = self.compile(args[0], &format!("{path}/0"));
        let Some(variant) = args[1].as_str() else {
            return self.error(
                "rule_type",
                &format!("{path}/1"),
                Fault::wrong(
                    Shape::Operand,
                    phrase!["the second operand of ", Operator::IsVariant],
                    "must be",
                    "the variant's name as a string",
                ),
            );
        };
        let tag = match &t {
            Ty::Named(q) => match members(self.lookup, q) {
                Some(Members::Enum { tag, variants }) => {
                    if !variants.iter().any(|(n, _)| *n == variant) {
                        return self.error(
                            "rule_variant",
                            &format!("{path}/1"),
                            Fault::unknown(
                                variant,
                                Among::Variants(q.to_string()),
                                variants.iter().map(|(n, _)| &**n),
                            ),
                        );
                    }
                    match tag {
                        Some(m) => VariantTag::Member(m.to_string()),
                        None => VariantTag::UnitOnly,
                    }
                }
                Some(Members::Struct(_)) => {
                    return self.error(
                        "rule_type",
                        &format!("{path}/0"),
                        Fault::wrong(Shape::Operand, Operator::IsVariant, "must take", "an enum")
                            .found(phrase!["the struct ", Part::TypeName(q.to_string())]),
                    );
                }
                None => VariantTag::Unknown,
            },
            Ty::Any | Ty::Dyn(_) | Ty::SemiStructured => VariantTag::Unknown,
            other => {
                return self.error(
                    "rule_type",
                    &format!("{path}/0"),
                    Fault::wrong(Shape::Operand, Operator::IsVariant, "must take", "an enum")
                        .found(other),
                );
            }
        };
        (
            Expr::IsVariant {
                value: Box::new(e),
                variant: variant.to_string(),
                tag,
            },
            Ty::Bool,
        )
    }

    /// `in_bounds(p, n)`: every position of `p`, one position or a vector of
    /// positions, names one of `n` elements, `0 <= p < n` from 0. A vector
    /// compiles to `all()` over its positions, so a violation names the
    /// first position outside the bound.
    fn in_bounds(&mut self, args: &[&Logic], path: &str) -> (Expr, Ty) {
        if !self.arity(Operator::InBounds, args, path) {
            return (Expr::Lit(Scalar::Null), Ty::Bool);
        }
        let (p, pt) = self.compile(args[0], &format!("{path}/0"));
        let (n, nt) = self.compile(args[1], &format!("{path}/1"));
        if !matches!(nt, Ty::Number { .. } | Ty::Any | Ty::SemiStructured) {
            self.error(
                "rule_type",
                &format!("{path}/1"),
                Fault::wrong(
                    Shape::Operand,
                    Operator::InBounds,
                    "must bound positions by",
                    "a count",
                )
                .found(&nt),
            );
        }
        let check = |e: Expr, n: Expr| Expr::Op(Op::InBounds, vec![e, n]);
        let kind = match &pt {
            Ty::Position => return (check(p, n), Ty::Bool),
            Ty::Array(e) if **e == Ty::Position => Collection::Array,
            Ty::Any | Ty::SemiStructured => Collection::Dynamic,
            other => {
                return self.error(
                    "rule_type",
                    &format!("{path}/0"),
                    Fault::wrong(
                        Shape::Operand,
                        Operator::InBounds,
                        "must bound",
                        "a position or a vec of positions",
                    )
                    .found(other)
                    .hint(phrase![
                        Part::Function("R8::position"),
                        " declares a field of positions"
                    ]),
                );
            }
        };
        (each_element(p, kind, n, check), Ty::Bool)
    }

    /// `disjoint(a, b)`: no element of the vector `a` is in the vector `b`,
    /// two vectors of one element type. It compiles to `all()` over `a`, so
    /// a violation names the first element of `a` that `b` holds.
    fn disjoint(&mut self, args: &[&Logic], path: &str) -> (Expr, Ty) {
        if !self.arity(Operator::Disjoint, args, path) {
            return (Expr::Lit(Scalar::Null), Ty::Bool);
        }
        let mut parts = self.operands(args, path);
        self.read_dates_of_items(&mut parts, path);
        for (i, (_, t)) in parts.iter().enumerate() {
            if !matches!(t, Ty::Array(_) | Ty::SemiStructured | Ty::Any) {
                return self.error(
                    "rule_type",
                    &format!("{path}/{i}"),
                    Fault::wrong(Shape::Operand, Operator::Disjoint, "must take", "two vecs")
                        .found(t),
                );
            }
        }
        let [(a, at), (b, bt)] = <[_; 2]>::try_from(parts).expect("`disjoint` takes two operands");
        if let (Some(x), Some(y)) = (items_of(&a, &at), items_of(&b, &bt)) {
            self.one_type(Operator::Disjoint, &x, &y, path);
        }
        let kind = match at {
            Ty::Array(_) => Collection::Array,
            _ => Collection::Dynamic,
        };
        let apart = |x, b| Expr::Op(Op::Not, vec![Expr::Op(Op::In, vec![x, b])]);
        (each_element(a, kind, b, apart), Ty::Bool)
    }

    fn quantifier(&mut self, all: bool, args: &[&Logic], path: &str) -> (Expr, Ty) {
        let op = if all { Operator::All } else { Operator::Any };
        if !self.arity(op, args, path) {
            return (Expr::Lit(Scalar::Null), Ty::Bool);
        }
        if let Some(test) = test_of_calculated(op, args[0], args[1]) {
            let Logic::Call { op: of, .. } = args[0] else {
                unreachable!("a call of `map()` or `filter()`")
            };
            let hint = phrase!["to test the items, write ", expr(&test)];
            return self.unavailable(*of, &format!("{path}/0/{}", of.as_str()), hint);
        }
        let (coll, t) = self.compile(args[0], &format!("{path}/0"));
        let (kind, elem) = match &t {
            Ty::Array(e) => (Collection::Array, (**e).clone()),
            Ty::Map {
                value,
                ordered: true,
            } => (Collection::IndexMap, (**value).clone()),
            Ty::Map {
                value,
                ordered: false,
            } => (Collection::BtreeMap, (**value).clone()),
            Ty::SemiStructured => (Collection::Dynamic, Ty::SemiStructured),
            Ty::Any => (Collection::Dynamic, Ty::Any),
            other => {
                return self.error(
                    "rule_type",
                    &format!("{path}/0"),
                    Fault::wrong(
                        Shape::Operand,
                        op,
                        "must run over",
                        "a vec, an index map, or a btree map",
                    )
                    .found(other),
                );
            }
        };
        let Logic::Closure(closure) = args[1] else {
            let fault = ReadFault::Closure(ClosureFault::Expected { op });
            return self.error(fault.code(), &format!("{path}/1"), fault.fault());
        };
        let at = format!("{path}/1{}", crate::ir::CLOSURE_BODY);
        self.elements.push(elem);
        let around = std::mem::take(&mut self.reads_open);
        let (cond, ct) = self.compile(closure.body(), &at);
        self.elements.pop();
        let reads_every = self.reads_open || can_fail(&cond);
        self.reads_open |= around;
        self.expect_bool(&ct, &at, phrase!["the condition of ", op]);
        (
            Expr::Quantifier {
                all,
                collection: Box::new(coll),
                kind,
                condition: Box::new(cond),
                reads_every,
            },
            Ty::Bool,
        )
    }
}

/// The quantifier to which a test of each element of `of` against the operand
/// `with` compiles: `all()` over `of`, whose condition is `test` of the element
/// and of `with`, which reads the elements of the quantifiers around the call.
fn each_element(
    of: Expr,
    kind: Collection,
    mut with: Expr,
    test: impl Fn(Expr, Expr) -> Expr,
) -> Expr {
    let element = Expr::Var {
        root: Root::Element(0),
        steps: Vec::new(),
    };
    into_quantifier(&mut with, 0);
    let condition = test(element, with);
    Expr::Quantifier {
        all: true,
        collection: Box::new(of),
        kind,
        reads_every: can_fail(&condition),
        condition: Box::new(condition),
    }
}

/// Whether the host states the type of a value of `t`, or of an item in it.
fn is_open(t: &Ty) -> bool {
    match t {
        Ty::Any | Ty::SemiStructured => true,
        Ty::Array(item) => is_open(item),
        Ty::Map { value, .. } => is_open(value),
        _ => false,
    }
}

/// Moves `e` into the condition of a further quantifier: each element that `e` reads
/// of a quantifier around it, those beyond the `within` quantifiers of `e` itself, is
/// one quantifier farther away. Every variant is listed, so that a new one is moved.
fn into_quantifier(e: &mut Expr, within: u8) {
    let each = |xs: &mut [Expr]| xs.iter_mut().for_each(|x| into_quantifier(x, within));
    match e {
        Expr::Var { root, .. } => {
            if let Root::Element(depth) = root
                && *depth >= within
            {
                *depth += 1;
            }
        }
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) | Expr::Op(_, xs) => each(xs),
        Expr::Aggregate { operands, .. } => each(operands),
        Expr::Call { args, .. } => {
            for a in args {
                if let ArgValue::Cells { expr, .. } = &mut a.value {
                    into_quantifier(expr, within);
                }
            }
        }
        Expr::IsNull(x) | Expr::IsNa(x) | Expr::IsNan(x) => into_quantifier(x, within),
        Expr::IsVariant { value, .. } | Expr::Levels { value, .. } => {
            into_quantifier(value, within);
        }
        Expr::Quantifier {
            collection,
            condition,
            ..
        } => {
            into_quantifier(collection, within);
            into_quantifier(condition, within + 1);
        }
        // A kept part reads arguments alone.
        Expr::Lit(_) | Expr::Cell(_) | Expr::Kept { .. } => {}
    }
}

fn compiler<'a>(names: Names<'a>, lookup: &'a dyn TypeLookup, place: ExprPlace) -> Compiler<'a> {
    let nan_is_missing = match &names {
        Names::Columns { columns, .. } => columns.nan_meaning() == NanMeaning::R,
        _ => false,
    };
    Compiler {
        lookup,
        names,
        no_value: NoValue::Unstated,
        supply: None,
        elements: Vec::new(),
        reads_open: false,
        result: None,
        kept: Vec::new(),
        in_kept: false,
        errors: Vec::new(),
        cells: Vec::new(),
        cell_index: None,
        aggregates: 0,
        kept_missing: Vec::new(),
        omitting_whole: None,
        calls: false,
        doubles: None,
        nan_is_missing,
        place,
    }
}

/// The operands of `logic`, by their address in it, that hold doubles and that a comparison,
/// `is_missing()`, or an aggregate that leaves the missing values out reads: those where R
/// takes a `NaN` as a missing value. A constant, which is no `NaN`, is left out. `None` for
/// an expression that does not compile.
pub(super) fn doubles_tested(
    logic: &Logic,
    columns: &dyn RowScope,
    lookup: &dyn TypeLookup,
    place: ExprPlace,
) -> Option<Vec<*const Logic>> {
    let names = Names::Columns {
        columns,
        aggregates: true,
    };
    let mut c = compiler(names, lookup, place);
    c.calls = place == ExprPlace::Calculation;
    c.doubles = Some(Vec::new());
    c.whole(logic, "");
    c.doubles.filter(|_| c.errors.is_empty())
}

impl Compiler<'_> {
    /// Takes the operand `logic`, whose compiled form is `of`, as one whose `NaN` R reads as
    /// a missing value, where it holds doubles: notes it for [`doubles_tested`], and in an
    /// expression of R puts `nan_to_missing()` around it.
    fn tested_double(&mut self, logic: &Logic, of: &mut (Expr, Ty)) {
        let is_double = matches!(of.1, Ty::Number { int: false, .. });
        if !is_double || matches!(of.0, Expr::Lit(_) | Expr::Op(Op::NanToMissing, _)) {
            return;
        }
        if let Some(doubles) = &mut self.doubles {
            doubles.push(std::ptr::from_ref(logic));
        } else if self.nan_is_missing {
            let x = std::mem::replace(&mut of.0, Expr::Lit(Scalar::Null));
            of.0 = Expr::Op(Op::NanToMissing, vec![x]);
        }
    }

    /// The position of the column `c` among the columns that the expression
    /// reads, which holds it once.
    fn cell(&mut self, c: Cell) -> usize {
        let found = match &self.cell_index {
            Some(index) => index.get(&c.name).copied(),
            None => self.cells.iter().position(|x| x.name == c.name),
        };
        if let Some(at) = found {
            return at;
        }
        let at = self.cells.len();
        match &mut self.cell_index {
            Some(index) => {
                index.insert(c.name.clone(), at);
            }
            None if at >= crate::name_index::SCAN_LEN => {
                let index = self
                    .cells
                    .iter()
                    .enumerate()
                    .map(|(i, x)| (x.name.clone(), i))
                    .chain(std::iter::once((c.name.clone(), at)))
                    .collect();
                self.cell_index = Some(index);
            }
            None => {}
        }
        self.cells.push(c);
        at
    }
}

/// Compiles one expression in the scope of `fields`, standing at `place`.
/// `guarantee` holds, where the expression is of a guarantee, the type of the
/// function's value, which it reads as `.result`, and the kept parts of the
/// function's guarantees, which its own parts join.
/// `logical` requires a logical result and names the expression's role in a
/// message, such as "the rule".
pub fn compile(
    logic: &Logic,
    fields: &[FieldDef],
    mut guarantee: Option<(&FieldType, &mut Vec<KeptPart>)>,
    lookup: &dyn TypeLookup,
    logical: Option<Phrase>,
    place: ExprPlace,
) -> Result<Expr, Vec<RuleError>> {
    let mut c = compiler(Names::Fields(fields), lookup, place);
    if let Some((result, kept)) = &mut guarantee {
        c.result = Some(result);
        c.kept = std::mem::take(kept);
    }
    let (expr, ty) = c.whole(logic, "");
    if let Some(what) = logical {
        c.expect_bool(&ty, "", what);
    }
    if let Some((_, kept)) = guarantee {
        *kept = c.kept;
    }
    if c.errors.is_empty() {
        Ok(expr)
    } else {
        Err(c.errors)
    }
}

/// The compiled conditions of a rule that reads rows.
pub struct Rows {
    pub invariant: Expr,
    pub when: Option<Expr>,
    /// The columns they read, by `Expr::Cell`.
    pub cells: Vec<Cell>,
    /// The number of aggregates and calls in them.
    pub aggregates: usize,
    /// Each aggregate that keeps its missing cells (no `na.rm`), by its
    /// place `at`, as the conditions write it, for the message
    /// `rule_aggregate_na` ([`super::AggregateNa`]).
    pub kept_missing: Vec<(usize, Logic)>,
    /// Whether an operation that gives `NaN` is an error: in a rule, which a
    /// `NaN` would leave without an answer. A calculation and a filter take
    /// the `NaN`.
    pub refuses_nan: bool,
}

/// The values that `e`, an operand of an aggregate, reads: "the values of
/// `crp`" for a column, and "the values" for a calculation.
fn values_of(e: &Logic) -> Phrase {
    match e {
        Logic::Path(_) => phrase!["the values of ", expr(e)],
        _ => phrase!["the values"],
    }
}

/// Compiles the conditions of a rule, or of a filter, over the rows of a
/// table, standing at `place`. Error paths are relative to the rule.
pub fn compile_rows(
    invariant: &Logic,
    when: Option<&Logic>,
    columns: &dyn RowScope,
    lookup: &dyn TypeLookup,
    aggregates: bool,
    place: ExprPlace,
) -> Result<Rows, Vec<RuleError>> {
    let mut c = compiler(
        Names::Columns {
            columns,
            aggregates,
        },
        lookup,
        place,
    );
    let (expr, ty) = c.whole(invariant, "/invariant");
    c.expect_bool(
        &ty,
        "/invariant",
        phrase!["the rule ", super::fault::expr(invariant)],
    );
    let when = when.map(|w| {
        let (e, ty) = c.whole(w, "/when");
        c.expect_bool(&ty, "/when", when_condition());
        e
    });
    if c.errors.is_empty() {
        Ok(Rows {
            invariant: expr,
            when,
            cells: c.cells,
            aggregates: c.aggregates,
            kept_missing: c.kept_missing,
            refuses_nan: matches!(place, ExprPlace::Rule),
        })
    } else {
        Err(c.errors)
    }
}

/// An expression compiled against the columns of a table: a column of its
/// rows, or of the groups of its rows where `summary`.
pub struct Calc {
    /// The expression, as `invariant`.
    pub rows: Rows,
    /// Its static type.
    pub ty: Ty,
    /// For a column of date-times, their zone, fixed before any row is
    /// evaluated ([`super::zones`]); `None` where it is unset, and for a
    /// column of another kind.
    pub zone: Zone,
    /// For a column of the names of a part of a date, as `weekday_name()` gives them, all
    /// the names in their order, the levels of an ordered factor; `None` where a function
    /// or `if` takes the names as strings.
    pub levels: Option<&'static [&'static str]>,
}

/// An aggregate that takes the column `cell` as a summary's whole expression,
/// for the message about a column outside an aggregate: `mean(x)`, or
/// `first(x)` for a column that has no mean, such as one of strings. `None`
/// where neither takes the column, and for a semi-structured column, whose
/// cells alone decide it.
fn aggregate_of(cell: &Cell, columns: &dyn RowScope, lookup: &dyn TypeLookup) -> Option<Logic> {
    if matches!(cell.ty.present(), FieldType::SemiStructured) {
        return None;
    }
    let path = FieldPath::new(&[&cell.name]).ok()?;
    [Operator::Mean, Operator::First]
        .into_iter()
        .map(|op| crate::ir::build::call(op, vec![Logic::Path(path.clone())]))
        .find(|e| compile_calc(e, columns, lookup, true, None, None).is_ok())
}

/// Compiles an expression that computes a column of a table. A summary reads
/// cells within aggregates only. `stated` is the column type that the call
/// states for the column, `calc(type = )`, which decides the zone of a
/// column of date-times and is refused where they have one other zone, or,
/// where `convert_zones`, leaves them that zone
/// ([`super::calc::StatedTypes::convert_zones`]). The paths of errors are into
/// the expression.
pub fn compile_calc(
    logic: &Logic,
    columns: &dyn RowScope,
    lookup: &dyn TypeLookup,
    summary: bool,
    stated: Option<&FieldType>,
    convert_zones: Option<bool>,
) -> Result<Calc, Vec<RuleError>> {
    let mut c = compiler(
        Names::Columns {
            columns,
            aggregates: true,
        },
        lookup,
        ExprPlace::Calculation,
    );
    c.calls = true;
    let (expr, ty) = c.whole(logic, "");
    if c.errors.is_empty() {
        if summary && let Some(of) = each_row(&expr) {
            // `row_number()`, the calculation where it is `rank()`, which reads a column
            // whole and gives a value for each row, and otherwise the column.
            let ranks = matches!(
                logic,
                Logic::Call {
                    op: Operator::Rank,
                    ..
                }
            );
            let every_row = phrase![
                Part::Function("R8::set"),
                " computes a column with a value for every row"
            ];
            let (subject, example, hint) = match of {
                EachRow::Number => {
                    let call = |op| Part::Expr(Box::new(crate::ir::build::call(op, Vec::new())));
                    let mut hint = every_row;
                    hint.0.extend([
                        Part::Words(", and "),
                        call(Operator::N),
                        Part::Words(" gives the number of rows"),
                    ]);
                    (call(Operator::RowNumber), None, hint)
                }
                EachRow::Cell(_) if ranks => {
                    let example = crate::ir::build::call(Operator::Max, vec![logic.clone()]);
                    let subject = Part::Expr(Box::new(logic.clone()));
                    (subject, Some(example), every_row)
                }
                EachRow::Cell(k) => {
                    let column = c.cells[k].name.to_string();
                    let example = aggregate_of(&c.cells[k], columns, lookup);
                    (Part::Name(column), example, every_row)
                }
            };
            let expected = match example {
                Some(example) => phrase![
                    "inside an aggregate, such as ",
                    Part::Expr(Box::new(example))
                ],
                None => "inside an aggregate".into(),
            };
            c.error(
                "calc_summary",
                "",
                Fault::required(Shape::Place, subject, "must be", expected).hint(hint),
            );
        }
        if !matches!(
            ty,
            Ty::Bool
                | Ty::Number { .. }
                | Ty::String
                | Ty::Date
                | Ty::Posixct
                | Ty::Civil
                | Ty::Any
        ) {
            c.error(
                "calc_type",
                "",
                Fault::wrong(
                    Shape::Operand,
                    "a computed column",
                    "must hold",
                    "logicals, numbers, strings, dates, date-times, or civil date-times",
                )
                .found(&ty),
            );
        }
    }
    let mut zone = None;
    if c.errors.is_empty() && ty == Ty::Posixct {
        match c.zone_of(
            &expr,
            Decides::from_stated_type(stated, convert_zones),
            true,
        ) {
            Ok(z) => zone = z,
            Err((code, fault)) => {
                c.error(code, "", *fault);
            }
        }
    }
    if c.errors.is_empty() {
        let levels = match &expr {
            Expr::Op(Op::Part(part), _) => part.names(),
            _ => None,
        };
        Ok(Calc {
            levels,
            rows: Rows {
                invariant: expr,
                when: None,
                cells: c.cells,
                aggregates: c.aggregates,
                kept_missing: c.kept_missing,
                refuses_nan: false,
            },
            ty,
            zone,
        })
    } else {
        Err(c.errors)
    }
}

/// Compiles a computed field's expression and checks its result against the
/// target field: a number for a numeric target, in the target's unit when
/// both carry one.
pub fn compile_computed(
    logic: &Logic,
    fields: &[FieldDef],
    lookup: &dyn TypeLookup,
    target: &Ty,
) -> Result<Expr, Vec<RuleError>> {
    let mut c = compiler(Names::Fields(fields), lookup, ExprPlace::Calculation);
    let (expr, ty) = c.whole(logic, "");
    if let Ty::Number { .. } = target {
        c.expect_number(&ty, "", || "the value of a computed numeric field");
        if let (Some(x), Some(y)) = (unit_of(target), unit_of(&ty))
            && x != y
        {
            c.error(
                "rule_unit",
                "",
                Fault::wrong(
                    Shape::Operand,
                    "the computed field's value and its target",
                    "must have",
                    "one unit",
                )
                .found(units(x, y))
                .hint("convert the value, for example by multiplying it by a factor"),
            );
        }
    }
    if c.errors.is_empty() {
        Ok(expr)
    } else {
        Err(c.errors)
    }
}

/// `(the text of a replacement, the group of its first reference without braces) ->
/// the text with braces around that group`: `$dose` gives `${dose}`.
fn braced(to: &str, group: &str) -> Logic {
    let written = format!("${group}");
    Logic::String(to.replacen(&written, &format!("${{{group}}}"), 1).into())
}
