//! The records of the operations on a table: an index that asks for what the
//! table does not hold ([`IndexRefusal`]); an expression over its rows that
//! does not fit its columns ([`expression_problems`]) or that has no value in
//! some rows ([`ExpressionNoValue`]), and the refusal of a computation that
//! computes no column ([`calc_refusal`]); tables that do not bind, a rename, a
//! sort, and the facts of a column that do not hold ([`TableRefusal`]); an
//! object that R8 built and that reads otherwise than R8 built it
//! ([`ObjectAltered`]), a serialized value among them
//! ([`serialized_refusal`], [`serialized_from_facts`]); and a failure inside one
//! of R8's own checks ([`Internal`]).

use super::bind::{ColumnDiffers, Fit, rule_texts};
use super::call::{CallExpr, call, field_type, hole, reference};
use super::messages::{FactError, FactProblem, FactSource};
use super::problems::{Item, detail, group};
use super::{
    Condition, Diagnostic, Kind, Object, PairKind, ProblemRow, Received, Refusal, Severity,
    StateKind, Suggestion,
};
use crate::index::IndexFault;
use crate::ir::notation::notation;
use crate::ir::{FieldPath, FieldType, Logic, RuleDef};
use crate::message::{group_digits, in_backticks, pluralize};
use crate::name::QualifiedName;
use crate::problem::{Lit, Neutral, Segment, Syntax};
use crate::rules::each::{SelectItem, SelectItemsFault};
use crate::rules::text::operator_in;
use crate::rules::{Fault, OperandFault, RowsNotEvaluated, RuleError, TableNotRead, Undefined};

/// The parts of a table, or of a vector, that an index asks for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Part {
    /// Rows.
    Row,
    /// Columns.
    Column,
    /// The items of a vector, which no table holds.
    Item,
}

impl Part {
    fn one(self) -> &'static str {
        match self {
            Part::Row => "row",
            Part::Column => "column",
            Part::Item => "item",
        }
    }

    fn many(self) -> &'static str {
        match self {
            Part::Row => "rows",
            Part::Column => "columns",
            Part::Item => "items",
        }
    }

    /// What holds the parts.
    fn whole(self) -> &'static str {
        match self {
            Part::Item => "vector",
            Part::Row | Part::Column => "table",
        }
    }
}

/// A number as the host writes a position.
fn number(x: f64) -> String {
    match crate::rules::Shown::number(x) {
        crate::rules::Shown::Number(t) => t,
        _ => x.to_string(),
    }
}

/// An index that asks for what the table does not hold.
#[derive(Debug, Clone, PartialEq)]
pub struct IndexRefusal {
    /// The argument that holds the index, as the user's call writes it.
    pub argument: String,
    /// The parts it asks for.
    pub part: Part,
    /// The number of those parts that the table has.
    pub count: u64,
    /// What it asks for.
    pub fault: IndexFault,
    /// The index, as the host describes it, which a fault of the whole index
    /// shows, and whose length tells whether a message states an element's
    /// position.
    pub index: Received,
    /// The names of the columns, which the record of an unknown name lists;
    /// empty for rows.
    pub names: Vec<String>,
    /// Whether the index asks for one part, as `x[[i]]` asks for one column
    /// ([`crate::index::position()`]), whose position is positive.
    pub one: bool,
}

impl IndexRefusal {
    /// The record: of an unknown name, the record of an unknown column
    /// ([`super::facts::UnknownColumn`]); of a logical index with missing
    /// elements, the record of a condition missing in rows
    /// ([`super::relations::Relation::ConditionMissing`]), which names the
    /// argument as the condition; of another fault, this refusal's.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let record = match &self.fault {
            IndexFault::Unknown { name, at } => Diagnostic::refusal(
                &super::facts::UnknownColumn {
                    name: name.clone(),
                    columns: self.names.clone(),
                    received: self.element(Object::Text, name.clone(), *at),
                },
                s,
            ),
            IndexFault::ConditionMissing { rows } => {
                Diagnostic::refusal(&self.condition_missing(*rows), s)
            }
            _ => Diagnostic::refusal(self, s),
        };
        Diagnostic {
            argument: Some(self.argument.clone()),
            ..record
        }
    }

    /// Whether the index holds one element, whose position no message states.
    fn is_single(&self) -> bool {
        self.one || self.index.length == Some(1)
    }

    /// The element `literal` of the index at `at`, from 0.
    fn element(&self, object: Object, literal: impl Into<String>, at: u64) -> Received {
        Received {
            at: (!self.is_single()).then_some(at),
            ..Received::element(object, literal, at)
        }
    }

    /// The relation `condition_missing` of `rows` rows, which names the
    /// argument as the condition. A host that holds the condition as the call
    /// writes it names that in the relation itself.
    fn condition_missing(&self, rows: u64) -> super::relations::Relation {
        super::relations::Relation::ConditionMissing {
            rows,
            condition: self.argument.clone(),
            received: self.index.clone(),
        }
    }

    /// The admissible positions of a call of the core, from 0 in every host.
    fn positions_from_zero(&self) -> String {
        match self.count {
            0 => "no position".to_string(),
            1 => "the position 0 alone".to_string(),
            n => format!("positions from 0 to {}", group_digits(n - 1)),
        }
    }

    /// The admissible positions, in the host's convention.
    fn positions(&self, s: &dyn Syntax) -> String {
        match self.count {
            0 => format!(
                "no position: the {} has no {}",
                self.part.whole(),
                self.part.many()
            ),
            n if self.one => format!(
                "the name of a {} or its whole position from {} to {}",
                self.part.one(),
                s.base(),
                n - 1 + s.base()
            ),
            n => format!("whole positions {}", crate::problem::position_range(n, s)),
        }
    }
}

impl Refusal for IndexRefusal {
    fn code(&self) -> String {
        self.fault.code().to_string()
    }
    fn kind(&self) -> PairKind {
        match self.fault {
            IndexFault::Unknown { .. } | IndexFault::ConditionMissing { .. } => PairKind::Value,
            _ => PairKind::Argument,
        }
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        let a = s.name(&self.argument);
        let part = self.part.one();
        match &self.fault {
            IndexFault::Na { .. } if self.is_single() => format!("{a} holds NA."),
            IndexFault::Na { at } => format!(
                "{a} holds NA at element {}.",
                crate::problem::Position(*at).text(s)
            ),
            IndexFault::NotWhole { value, .. } => format!(
                "{a} asks for {part} {}, which is not a whole number.",
                number(*value)
            ),
            IndexFault::OutOfRange { value, .. } => format!(
                "{a} asks for {part} {}; the {} has {}.",
                number(*value),
                self.part.whole(),
                pluralize(self.count, part, self.part.many())
            ),
            IndexFault::Absent { .. } if self.count == 0 => format!(
                "{a} must be empty, since the {} has no {}.",
                self.part.whole(),
                self.part.many()
            ),
            IndexFault::Absent { position } => format!(
                "{a} must hold {}, not {}, since the {} has {}.",
                self.positions_from_zero(),
                group_digits(*position),
                self.part.whole(),
                pluralize(self.count, part, self.part.many())
            ),
            IndexFault::MixedSigns { .. } => {
                format!("{a} holds positive and negative positions.")
            }
            IndexFault::Length { length } => format!(
                "{a} holds {} for {}.",
                pluralize(*length, "logical value", "logical values"),
                pluralize(self.count, part, self.part.many())
            ),
            IndexFault::Repeated { name, .. } => {
                format!("{a} asks for {part} {} twice.", s.name(name))
            }
            IndexFault::Ambiguous { name, .. } => {
                let name = s.name(name);
                format!(
                    "{a} must name one {part}, and two {} of the table are named {name}.",
                    self.part.many()
                )
            }
            IndexFault::Unknown { name, .. } => {
                format!("{} is not a {part} of the table.", s.name(name))
            }
            IndexFault::ConditionMissing { rows } => self.condition_missing(*rows).headline(s),
        }
    }
    fn expected(&self, s: &dyn Syntax) -> String {
        match (&self.fault, self.part) {
            (IndexFault::Na { .. }, Part::Row | Part::Item) => {
                "positions or logical values, without NA".to_string()
            }
            (IndexFault::Na { .. }, Part::Column) if self.one => {
                "the name of a column or its position, not NA".to_string()
            }
            (IndexFault::Na { .. }, Part::Column) => {
                "names or positions of columns, without NA".to_string()
            }
            (IndexFault::NotWhole { .. } | IndexFault::OutOfRange { .. }, _) => self.positions(s),
            (IndexFault::Absent { .. }, _) => self.positions_from_zero(),
            (IndexFault::MixedSigns { .. }, _) => format!(
                "positions all positive, which keep their {}, or all negative, which drop them",
                self.part.many()
            ),
            (IndexFault::Length { .. }, _) => format!(
                "a logical vector of {} values, one for each {}",
                group_digits(self.count),
                self.part.one()
            ),
            (IndexFault::Repeated { .. }, _) => format!("each {} once", self.part.one()),
            (IndexFault::Ambiguous { .. }, _) => {
                format!("a name that one {} of the table has", self.part.one())
            }
            (IndexFault::Unknown { .. }, _) => format!("a {} of the table", self.part.one()),
            (IndexFault::ConditionMissing { rows }, _) => self.condition_missing(*rows).expected(s),
        }
    }
    fn received(&self, _s: &dyn Syntax) -> Received {
        match &self.fault {
            IndexFault::Na { at } => self.element(Object::Logical, "NA", *at),
            IndexFault::NotWhole { value, at } | IndexFault::OutOfRange { value, at } => {
                self.element(Object::Number, number(*value), *at)
            }
            // Without its place, which a host that counts from 1 would write from 1
            // beside a position from 0.
            IndexFault::Absent { position } => Received {
                at: None,
                ..Received::element(Object::Number, position.to_string(), 0)
            },
            IndexFault::MixedSigns { negative, .. } => {
                self.element(Object::Number, number(negative.0), negative.1)
            }
            IndexFault::Length { .. } => self.index.clone(),
            IndexFault::Repeated { name, at }
            | IndexFault::Ambiguous { name, at }
            | IndexFault::Unknown { name, at } => self.element(Object::Text, name.clone(), *at),
            IndexFault::ConditionMissing { .. } => self.index.clone(),
        }
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        match self.fault {
            IndexFault::Ambiguous { .. } => vec![Suggestion::call(
                call("R8::clean_names", &[("x", reference("x"))]),
                "gives each column a name of its own, in snake case",
            )],
            _ => Vec::new(),
        }
    }
    fn argument(&self) -> Option<&str> {
        Some(&self.argument)
    }
}

/// An expression over a table's rows that fits its columns and has no value in
/// some rows, or, for a summary, some groups, or over no rows: the aggregate of
/// no rows that the cells of a pivot without a row take, whose fix is `fill`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExpressionNoValue {
    /// The expression: the column it computes, or `None` for the condition that
    /// chooses rows.
    pub name: Option<String>,
    /// Whether the places are groups of rows.
    pub groups: bool,
    /// The first place without a value: its row from 1, or its group's keys as
    /// the host writes them; not read where `no_rows` is set.
    pub first: String,
    /// The number of places without a value; not read where `no_rows` is set.
    pub count: u64,
    /// Why the first has none.
    pub cause: Undefined,
    /// Whether the expression has no value over no rows.
    pub no_rows: bool,
    /// The expression that gives a missing value in those places, as the host writes it,
    /// where one comparison states the fault.
    pub guarded: Option<String>,
}

impl ExpressionNoValue {
    fn place(&self) -> (&'static str, &'static str) {
        if self.groups {
            ("group", "groups")
        } else {
            ("row", "rows")
        }
    }

    /// The first place without a value, as a sentence names it.
    fn first_place(&self) -> String {
        match self.groups {
            true => format!("the group {}", self.first),
            false => format!("row {}", self.first),
        }
    }

    /// What the headline states of the cause, which the lines after it then leave out: that
    /// `as_integer()` was given `NaN` in the first place, or `require_nonmissing()` a missing
    /// value. Another place can have another cause.
    fn leading_cause(&self) -> Option<(crate::ir::Operator, &'static str)> {
        self.cause.given().filter(|_| !self.no_rows)
    }
}

/// How the suggestion of a template string begins, which a field of a viewer leaves out.
pub(crate) const BY_TEMPLATE: &str = "write a template string";

/// The suggestions for a text that does not read for the reason `cause`: a calculation
/// that gives a missing value for the texts that the user names, and one for every text
/// that holds another character than those of a number, or has another form than a date
/// without a format; and before them, a date's format. For a text that is no logical, the
/// strings of the call and the first calculation. For a date-time, the call that reads it.
fn missing_for_unread(cause: Undefined, s: &dyn Syntax) -> Vec<Suggestion> {
    use crate::ir::Operator as O;
    use crate::ir::build::call;
    let text = |t: &str| Logic::String(t.into());
    let x = || Logic::Path(FieldPath::new(&["x"]).expect("a name"));
    let written = |e: &Logic| crate::rules::text::text_in(e, s);
    let suggestion = |texts: &str, choice: Vec<Logic>, end: &str| {
        let choice = written(&call(O::If, choice));
        let missing = "to give a missing value for";
        Suggestion::words(format!("{missing} {texts}, write `{choice}`{end}"))
    };
    if cause == Undefined::EmptyText {
        let is_empty = call(O::StrictEq, vec![call(O::Trim, vec![x()]), text("")]);
        let choice = vec![is_empty, Logic::Null, x()];
        return vec![suggestion("an empty string", choice, " in place of `x`")];
    }
    if cause == Undefined::NotLogical {
        let named = vec![x(), text("yes"), text("no")];
        let named = written(&call(O::ParseLogical, named));
        let of = Logic::Array(["NA", "unknown"].map(text).into());
        let choice = vec![
            call(O::In, vec![x(), of]),
            Logic::Null,
            call(O::ParseLogical, vec![x()]),
        ];
        return vec![
            Suggestion::words(format!(
                "to read other strings than `true` and `false`, state them, as in `{named}`"
            )),
            suggestion("strings that you name", choice, ""),
        ];
    }
    let read = |op: O| written(&call(op, vec![x()]));
    let civil = || {
        let civil = read(O::ParseCivilDatetime);
        Suggestion::words(format!(
            "to read clock times without a zone, write `{civil}`"
        ))
    };
    match cause {
        Undefined::NotDateTime => {
            let of = Logic::Array(["NA", "unknown"].map(text).into());
            let choice = vec![call(O::In, vec![x(), of]), Logic::Null, x()];
            let date = read(O::ParseDate);
            return vec![
                Suggestion::words(format!("to read dates without a time, write `{date}`")),
                suggestion("strings that you name", choice, " in place of `x`"),
            ];
        }
        Undefined::LacksOffset => {
            let zoned = written(&call(O::ParseInstant, vec![x(), text("Europe/Oslo")]));
            return vec![
                Suggestion::words(format!(
                    "state the time zone of the clock times, as in `{zoned}`"
                )),
                civil(),
            ];
        }
        Undefined::HasOffset => {
            let instant = read(O::ParseInstant);
            return vec![Suggestion::words(format!(
                "to read the instant that the offset gives, write `{instant}`"
            ))];
        }
        Undefined::SkippedReading => return vec![civil()],
        Undefined::RepeatedReading => {
            return vec![
                Suggestion::words("write the offset in the text, as in \"2026-10-25 02:30+02:00\""),
                civil(),
            ];
        }
        _ => {}
    }
    let is_date = cause == Undefined::NotDate;
    let (read, named, form, others) = match is_date {
        true => (
            O::ParseDate,
            ["NA", "unknown"],
            "^[0-9]{4}-[0-9]{2}-[0-9]{2}$",
            "every string of another form than 2026-01-31",
        ),
        false => (
            O::ParseDouble,
            ["NA", "<0.3"],
            "^[-+0-9.eE ]+$",
            "every string with other characters than a number",
        ),
    };
    let of_x = || call(read, vec![x()]);
    let is_named = call(O::In, vec![x(), Logic::Array(named.map(text).into())]);
    let has_form = call(O::Matches, vec![x(), text(form)]);
    let format = is_date.then(|| {
        let call = written(&call(read, vec![x(), text("%d/%m/%Y")]));
        Suggestion::words(format!(
            "to read dates of another form than 2026-01-31, state the form, as in `{call}`"
        ))
    });
    let named = suggestion(
        "strings that you name",
        vec![is_named, Logic::Null, of_x()],
        "",
    );
    let others = suggestion(others, vec![has_form, of_x(), Logic::Null], "");
    format.into_iter().chain([named, others]).collect()
}

impl Refusal for ExpressionNoValue {
    fn code(&self) -> String {
        "expression_no_value".to_string()
    }
    fn kind(&self) -> PairKind {
        PairKind::Value
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        let (one, many) = self.place();
        let subject = match &self.name {
            Some(n) => s.name(n),
            None => "The condition".to_string(),
        };
        if self.no_rows {
            return format!("{subject} has no value over no rows.");
        }
        if let Some((op, given)) = self.leading_cause() {
            let (first, function) = (self.first_place(), operator_in(op, s));
            let given = format!("{} was given {given}", in_backticks(&function));
            return match self.count {
                0 | 1 => format!("{subject} has no value in {first}, where {given}."),
                n => format!(
                    "{subject} has no value in {}: {given} in {first}, the first of them.",
                    pluralize(n, one, many)
                ),
            };
        }
        format!(
            "{subject} has no value in {}.",
            pluralize(self.count, one, many)
        )
    }
    fn expected(&self, _s: &dyn Syntax) -> String {
        if self.no_rows {
            return "a value over no rows, for the cells that no row gives".to_string();
        }
        format!("a value in every {}", self.place().0)
    }
    fn detail(&self, _s: &dyn Syntax) -> Option<String> {
        self.leading_cause().map(|_| String::new())
    }
    fn received(&self, _s: &dyn Syntax) -> Received {
        if self.no_rows {
            return Received {
                text: Some(format!("{} over no rows", self.cause.text())),
                ..Received::of(Object::Other)
            };
        }
        let (one, many) = self.place();
        let at = format!("in {}", self.first_place());
        let others = match self.count {
            0 | 1 => String::new(),
            n => format!(
                ", and in {}",
                pluralize(n - 1, &format!("other {one}"), &format!("other {many}"))
            ),
        };
        Received {
            text: Some(format!("{} {at}{others}", self.cause.text())),
            ..Received::of(Object::Other)
        }
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        let mut out = Vec::new();
        if self.no_rows {
            out.push(Suggestion::words(format!(
                "give {}, the value of the cells that no row gives, in place of the computation over no rows",
                s.name("fill")
            )));
        }
        match self.cause {
            Undefined::IntegerOverflow => out.push(Suggestion::words(
                "compute in doubles with `as_double()` of an operand, as in `as_double(a) * b`",
            )),
            Undefined::NotWhole => out.push(Suggestion::words(
                "round the number first, as in `as_integer(round(x))`",
            )),
            Undefined::IntegerOfNan | Undefined::MissingValue => {
                out.extend(self.cause.remedy(s).map(Suggestion::words));
            }
            Undefined::NotNumber
            | Undefined::NotDate
            | Undefined::NotLogical
            | Undefined::NotDateTime
            | Undefined::LacksOffset
            | Undefined::HasOffset
            | Undefined::SkippedReading
            | Undefined::RepeatedReading
            | Undefined::EmptyText => {
                out.extend(missing_for_unread(self.cause, s));
            }
            _ => {}
        }
        if let Some(guarded) = self.guarded.as_ref().filter(|_| !self.no_rows) {
            out.push(Suggestion::words(format!(
                "to give a missing value in place of {}, write `{guarded}`",
                self.cause.text()
            )));
        }
        out
    }
}

/// The refusal of a computation over a table's columns that computes no
/// column, as [`calc_refusal`] gives it.
#[derive(Debug, Clone, PartialEq)]
pub enum CalcRefusal {
    /// The record of the refusal.
    Record(Box<Diagnostic>),
    /// An expression without a value in some rows or groups, whose record,
    /// [`ExpressionNoValue`], names the group by the cells of its keys at
    /// `row`, which the host reads from the table.
    NoValue {
        /// The column that the expression computes.
        column: String,
        /// The first row without a value, or the first row of the first group
        /// without one, from 0.
        row: usize,
        /// The number of rows, or groups, without a value.
        count: u64,
        /// Why the first has none.
        cause: Undefined,
        /// [`ExpressionNoValue::guarded`].
        guarded: Option<String>,
    },
}

/// The refusal of `e`, the error of a computation whose expressions compute
/// the columns `names`, in order: expressions that do not fit the columns and
/// an entry that the expansion refuses, [`expression_problems`]; a key named
/// twice, `index_repeated` of the argument `by` ([`IndexRefusal`]); a key
/// that is no column, `unknown_column`; a key whose cells do not read,
/// [`TableRefusal::KeyUnread`]; the memory of the grouping, the refusal of
/// the call's function ([`crate::rules::calc::GroupingMemory`]); an
/// expression without a value, [`CalcRefusal::NoValue`]; and a call of a
/// typed function that fails, or a table that does not read, `internal`
/// ([`Internal`]), whose cause is the core's message.
pub fn calc_refusal(
    e: crate::rules::calc::NotComputed,
    names: &[String],
    s: &dyn Syntax,
) -> CalcRefusal {
    use crate::rules::calc::{KeyError, NotComputed as N};
    let record = match e {
        N::Rule { at, errors } => expression_problems(&[(Some(names[at].clone()), errors)], s),
        N::Entry { at, errors } => expression_problems(&[(names.get(at).cloned(), errors)], s),
        N::Row {
            at,
            error,
            first_row,
            guarded,
        } => {
            return CalcRefusal::NoValue {
                guarded: guarded.map(|e| {
                    crate::rules::text::as_code(&crate::rules::text::call_text_in(&e, s), s)
                }),
                column: names[at].clone(),
                row: first_row.unwrap_or(error.row),
                count: error.count as u64,
                cause: error.cause,
            };
        }
        N::Key(KeyError::Repeated { name, at }) => IndexRefusal {
            argument: "by".to_string(),
            part: Part::Column,
            count: 0,
            fault: IndexFault::Repeated {
                name,
                at: at as u64,
            },
            index: Received::of(Object::Text),
            names: Vec::new(),
            one: false,
        }
        .record(s),
        N::Key(KeyError::Unknown { name, columns }) => Diagnostic {
            argument: Some("by".to_string()),
            ..Diagnostic::refusal(
                &super::facts::UnknownColumn {
                    received: Received {
                        text: Some(name.clone()),
                        ..Received::of(Object::Text)
                    },
                    name,
                    columns,
                },
                s,
            )
        },
        N::Key(KeyError::Unread { name, why }) => {
            Diagnostic::refusal(&TableRefusal::KeyUnread { name, why }, s)
        }
        N::Memory(m) => Diagnostic::refusal(&*m, s),
        N::Call {
            at,
            function,
            message,
            ..
        } => Internal {
            check: format!("the call of `{function}()` that computes `{}`", names[at]),
        }
        .record(&message, s),
        N::Table(t) => Internal::record_of(&Check::from(t), s),
        N::Internal(check) => Internal::record_of(&check, s),
    };
    CalcRefusal::Record(Box::new(record))
}

/// The record of an entry of a call over a table's columns that the expansion
/// refuses (`rules::calc::expanded`): a selection of its `each()`, the names of
/// its columns, or a name that another column or a key takes. The entry is
/// named `the entry `name``, or by its expression where it has no name; each
/// problem is the core's code with its Expected and Received, and its hint.
pub fn entry_problems(
    name: Option<&str>,
    expr: &crate::ir::Logic,
    errors: &[RuleError],
    s: &dyn Syntax,
) -> Diagnostic {
    let subject = match name {
        Some(n) => format!("the entry {}", s.name(n)),
        None => crate::message::in_backticks(&crate::rules::text::text_in(expr, s)),
    };
    let mut items = Vec::new();
    let mut suggestions: Vec<Suggestion> = Vec::new();
    for e in errors {
        items.push(Item {
            problems_total: None,
            problems_listed: None,
            subject: subject.clone(),
            place: None,
            row: false,
            element: false,
            column: false,
            code: e.code.to_string(),
            expected: e.fault.expected(s),
            received: Some(e.fault.received(s)),
            nearest: None,
            fix: None,
            rename: false,
            missing: None,
            note: e.fault.hint_text(s),
            reads: Vec::new(),
            rule: false,
        });
        if let Some((given, n)) = e.fault.nearest() {
            let t = Suggestion::words(format!(
                "use {}, {}",
                s.name(n),
                crate::name::nearest_clause(given, n)
            ));
            if !suggestions.contains(&t) {
                suggestions.push(t);
            }
        }
    }
    // The code of an entry without a name keeps its letters.
    let start = match name {
        Some(_) => crate::message::capitalized(&subject),
        None => subject.clone(),
    };
    let headline = match errors.first().map(|e| e.code) {
        Some("calc_name") => format!("{start} names none of its columns."),
        Some("calc_names") => format!("`names` does not fit the columns of {subject}."),
        Some("calc_name_repeated") => {
            format!("A column of {subject} takes the name of another column.")
        }
        Some("calc_name_key") => format!("A column of {subject} takes the name of a key."),
        Some("map_each") => format!("{start} maps no column."),
        _ => format!("{start} does not fit the table's columns."),
    };
    let groups = group(&items);
    Diagnostic {
        detail: Some(detail(&groups)).filter(|d| !d.is_empty()),
        suggestions,
        ..Diagnostic::new("entry_problems", Kind::Argument, Severity::Error, headline)
    }
}

/// The record of a selection that `r8select()` or `r8drop()` takes and that
/// does not fit the table's columns (`rules::calc::selection`): the `each()`
/// call, named by its text, and each of its problems, as [`entry_problems`]
/// words them.
pub fn selection_problems(
    each: &crate::ir::Logic,
    errors: &[RuleError],
    s: &dyn Syntax,
) -> Diagnostic {
    Diagnostic {
        code: "selection_problems".to_string(),
        ..entry_problems(None, each, errors, s)
    }
}

/// The record of the items `items` of the argument `columns` of `r8select()` or
/// `r8drop()` that do not fit a table of the columns `names`
/// (`rules::each::select_items`): a name that is no column, or that is written
/// twice, as [`IndexRefusal`] words it, and an `each()` as
/// [`selection_problems`] does.
pub fn select_items_problem(
    fault: &SelectItemsFault,
    items: &[SelectItem<'_>],
    names: &[String],
    s: &dyn Syntax,
) -> Diagnostic {
    match fault {
        SelectItemsFault::Name(fault) => IndexRefusal {
            argument: "columns".to_string(),
            part: Part::Column,
            count: names.len() as u64,
            fault: fault.clone(),
            index: Received::elements(Object::List, items.len() as u64),
            names: names.to_vec(),
            one: false,
        }
        .record(s),
        SelectItemsFault::Each { at, errors } => match items.get(*at) {
            Some(SelectItem::Each(call)) => selection_problems(call, errors, s),
            _ => unreachable!("the fault of an each() is at its item"),
        },
    }
}

/// How the argument `columns` of `r8select()` or `r8drop()`, a list, is not a
/// list of names and `each()` values.
#[derive(Debug, Clone, PartialEq)]
pub enum SelectListFault {
    /// The item at `at`, from 0, is neither one name nor an `each()`.
    Item {
        /// The item's position.
        at: usize,
        /// The item, as the host describes it.
        received: Received,
    },
    /// The list has the parts of an `each()` as its items: the host's function
    /// that joins values took it apart.
    TakenApart,
    /// The item at `at`, from 0, has the name `name`.
    Named {
        /// The item's position.
        at: usize,
        /// Its name.
        name: String,
        /// The column that the item names; `None` for an `each()`.
        column: Option<String>,
    },
}

/// The most items of a list that a suggestion writes.
const ITEMS: usize = 8;

/// The record of `fault`, with the code `not_select_item`. `instead` holds the
/// items that the list was written to hold, where the host reads them, which
/// the suggestion writes as one list, up to 8 of them.
pub fn select_list_refusal(
    fault: &SelectListFault,
    instead: Option<&[SelectItem<'_>]>,
    s: &dyn Syntax,
) -> Diagnostic {
    use crate::problem::Held;
    let refused = |argument: String, received: Received| {
        super::facts::WrongKind {
            argument,
            takes: super::facts::Takes::SelectItem,
            received,
        }
        .record(s)
    };
    let mut d = match fault {
        SelectListFault::Item { at, received } => {
            let path = s.path(&[
                Segment::Field("columns".to_string()),
                Segment::Element(*at as u64, Held::Boxed),
            ]);
            let argument = path.trim_matches('`').to_string();
            Diagnostic {
                headline: format!(
                    "{path} must be {}, not {}.",
                    super::facts::Takes::SelectItem.noun(s),
                    received.words(s)
                ),
                ..refused(argument, received.clone())
            }
        }
        SelectListFault::TakenApart => Diagnostic {
            headline: "`columns` must join names and each() with `list()`, not with `c()`."
                .to_string(),
            expected: Some("a list() of names and each()".to_string()),
            ..refused(
                "columns".to_string(),
                Received {
                    text: Some("the parts of an each(), which `c()` takes apart".to_string()),
                    ..Received::of(Object::Other)
                },
            )
        },
        SelectListFault::Named { at, name, column } => Diagnostic {
            headline: format!(
                "`columns` must be a list without names, not a list with the name {}.",
                s.name(name)
            ),
            expected: Some("a list of names and each(), its items without names".to_string()),
            suggestions: vec![
                Suggestion::words(format!("leave the name {} out of `columns`", s.name(name))),
                match column {
                    Some(column) => Suggestion::call(
                        call(
                            "R8::rename",
                            &[
                                ("", super::call::reference("x")),
                                ("from", CallExpr::Text(column.clone())),
                                ("to", CallExpr::Text(name.clone())),
                            ],
                        ),
                        format!(
                            "gives the column {} the name {}",
                            s.name(column),
                            s.name(name)
                        ),
                    ),
                    None => {
                        Suggestion::call(call("R8::rename", &[]), "gives a column another name")
                    }
                },
            ],
            ..refused(
                "columns".to_string(),
                Received::element(Object::Text, name.clone(), *at as u64),
            )
        },
    };
    d.argument = Some("columns".to_string());
    if let Some(items) = instead.filter(|i| i.len() <= ITEMS) {
        // A list with an `each()` is `list("id", each())` in R and
        // `[id, each()]` in r8's text.
        let items = (items.iter())
            .map(|item| match item {
                SelectItem::Name(name) => CallExpr::Text(name.to_string()),
                SelectItem::Each(e) => super::call::expression(e),
            })
            .collect();
        let code = super::messages::named_argument(s, "columns", &CallExpr::Vector(items));
        d.suggestions
            .push(Suggestion::words(format!("{code} selects these columns")));
    }
    d
}

/// The record of the compile errors of expressions over a table's rows: a group
/// for each expression and code, each problem the core's code with its
/// Expected and Received. `errors` holds each expression's name, `None` for the
/// rule that chooses rows, and its errors.
///
/// Each error is a row of the record's `problems`, with its code, its place in
/// the expression, and the column that the expression computes. One error alone
/// is the message's first sentence, which names its code in that row and not in
/// the text.
pub fn expression_problems(
    errors: &[(Option<String>, Vec<RuleError>)],
    s: &dyn Syntax,
) -> Diagnostic {
    let subject = |n: &Option<String>| match n {
        Some(n) => s.name(n),
        None => "the rule".to_string(),
    };
    let all = || {
        errors
            .iter()
            .flat_map(|(n, es)| es.iter().map(move |e| (n, e)))
    };
    let one = all().next().filter(|_| all().count() == 1);
    let alone = one.is_some();
    let mut items = Vec::new();
    let mut problems = Vec::new();
    let mut suggestions: Vec<Suggestion> = Vec::new();
    for (name, es) in errors {
        for e in es {
            let must = e.fault.requirement(s).map(|t| e.fault.capitalized(&t));
            let hint = e.fault.hint_text(s);
            // The hint of a requirement is a suggestion of the message.
            if let (true, Some(h)) = (must.is_some() || alone, &hint) {
                let t = Suggestion::words(h.clone());
                if !suggestions.contains(&t) {
                    suggestions.push(t);
                }
            }
            items.push(Item {
                problems_total: None,
                problems_listed: None,
                subject: subject(name),
                place: None,
                row: false,
                element: false,
                column: false,
                code: e.code.to_string(),
                expected: must
                    .as_ref()
                    .map_or_else(|| e.fault.expected(s), |_| String::new()),
                received: must.is_none().then(|| e.fault.received(s)),
                nearest: None,
                fix: None,
                rename: false,
                missing: None,
                note: must.map(|t| super::problems::ended(&t)).or(hint.clone()),
                reads: Vec::new(),
                rule: false,
            });
            problems.push(ProblemRow {
                code: e.code.to_string(),
                path: e.path.clone(),
                rule: None,
                rule_index: None,
                message: e.fault.sentence(s),
                neutral_message: e.fault.sentence(&Neutral),
                expected: e.fault.expected(s),
                place: name.iter().map(|n| Segment::Field(n.clone())).collect(),
                suggestion: e.fault.nearest().map(|(_, n)| n.to_string()),
                hint,
                diagnosis: None,
                hidden: false,
            });
            if let Some((given, n)) = e.fault.nearest() {
                let t = Suggestion::words(format!(
                    "use {}, {}",
                    s.name(n),
                    crate::name::nearest_clause(given, n)
                ));
                if !suggestions.contains(&t) {
                    suggestions.push(t);
                }
            }
            if let Some(v) = e.fault.is_unknown_column() {
                // `{limit}` where the host has template strings, for a variable's name.
                let is_name = v.chars().all(|c| c.is_alphanumeric() || c == '_');
                let template = s.template(&["... ".into(), " ...".into()], &[v.to_string()]);
                let t = match template.filter(|_| is_name) {
                    Some(code) => Suggestion::words(format!(
                        "{BY_TEMPLATE}, `{code}`, for the value of a variable named {}",
                        s.name(v)
                    )),
                    None => Suggestion::call(
                        call("R8::val", &[("x", reference(v))]),
                        format!("reads a variable of the caller named {}", s.name(v)),
                    ),
                };
                if !suggestions.contains(&t) {
                    suggestions.push(t);
                }
            }
        }
    }
    if let Some((name, e)) = one {
        let first = e.fault.first_sentence(s);
        // A requirement states what the lines Expected and Received do.
        let listed = matches!(*e.fault, Fault::Unknown { .. });
        return Diagnostic {
            expected: listed.then(|| e.fault.expected(s)),
            received: listed.then(|| Received {
                text: Some(e.fault.received(s)),
                ..Received::of(Object::Other)
            }),
            suggestions,
            problems,
            ..Diagnostic::new(
                "expression_problems",
                Kind::Argument,
                Severity::Error,
                match name {
                    Some(n) => format!("{} cannot be computed: {first}.", s.name(n)),
                    None => format!("{}.", e.fault.capitalized(&first)),
                },
            )
        };
    }
    let named = errors.iter().filter(|(_, es)| !es.is_empty()).count();
    let headline = match errors.iter().find(|(_, es)| !es.is_empty()) {
        Some((n, _)) if named == 1 => {
            let h = crate::message::capitalized(&subject(n));
            match n {
                Some(_) => format!("{h} cannot be computed."),
                None => format!("{h} does not fit the table's columns."),
            }
        }
        _ if errors.iter().all(|(n, _)| n.is_some()) => format!(
            "{} cannot be computed.",
            pluralize(named as u64, "column", "columns")
        ),
        _ => format!(
            "{} do not fit the table's columns.",
            pluralize(named as u64, "expression", "expressions")
        ),
    };
    let groups = group(&items);
    Diagnostic {
        detail: Some(detail(&groups)).filter(|d| !d.is_empty()),
        suggestions,
        problems,
        ..Diagnostic::new(
            "expression_problems",
            Kind::Argument,
            Severity::Error,
            headline,
        )
    }
}

/// What a fact of a column given to a function that sets facts gets wrong.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum FactFault {
    /// A unit that is empty or has surrounding spaces.
    UnitBlank,
    /// An empty description.
    DescriptionBlank,
    /// An empty source name.
    SourceNameBlank,
    /// `of` that names no column of the table.
    OfUnknown(String),
    /// `of` that names the column itself.
    OfItself,
    /// `of` of a column that holds no texts.
    OfNotText,
    /// `of` that names a column with an `of` of its own.
    OfChained {
        /// The column named.
        of: String,
        /// Its own `of`.
        its: String,
    },
}

impl FactFault {
    /// The fault's code.
    pub fn code(&self) -> &'static str {
        match self {
            FactFault::UnitBlank => "unit_blank",
            FactFault::DescriptionBlank => "description_blank",
            FactFault::SourceNameBlank => "source_name_blank",
            _ => "column_of",
        }
    }

    /// The fault of the column `name` in words.
    pub fn message(&self, name: &str) -> String {
        match self {
            FactFault::UnitBlank => {
                "a unit must not be empty or have surrounding spaces".to_string()
            }
            FactFault::DescriptionBlank => "a description must not be empty".to_string(),
            FactFault::SourceNameBlank => "a source name must not be empty".to_string(),
            FactFault::OfUnknown(of) => {
                format!("`of` must name another column of the table, and `{of}` is not a column")
            }
            FactFault::OfItself => {
                format!("`of` must name another column of the table, not `{name}` itself")
            }
            FactFault::OfNotText => {
                format!("`of` must be given to a column of text, and `{name}` holds no text")
            }
            FactFault::OfChained { of, its } => {
                format!(
                    "`of` must name a column without an `of` of its own, and `{of}` is `of` `{its}`"
                )
            }
        }
    }

    /// The headline of the refusal of the fact that a call states of the column `name`.
    fn headline(&self, name: &str, s: &dyn Syntax) -> String {
        let name = s.name(name);
        match self {
            FactFault::UnitBlank => {
                format!("The unit of {name} must not be empty or have surrounding spaces.")
            }
            FactFault::DescriptionBlank => {
                format!("The description of {name} must not be empty.")
            }
            FactFault::SourceNameBlank => {
                format!("The source name of {name} must not be empty.")
            }
            FactFault::OfUnknown(of) => {
                let of = s.name(of);
                format!("`of` must name another column of the table, not {of}.")
            }
            FactFault::OfItself => {
                format!("`of` must name another column of the table, not {name} itself.")
            }
            FactFault::OfNotText => {
                format!("`of` must be given for a column of text, not for {name}.")
            }
            FactFault::OfChained { of, .. } => {
                let of = s.name(of);
                format!("`of` must name a column without an `of` of its own, not {of}.")
            }
        }
    }

    /// What the call gave the column `name`.
    fn received(&self, name: &str, s: &dyn Syntax) -> String {
        let name = s.name(name);
        match self {
            FactFault::UnitBlank => "an empty unit, or one with surrounding spaces".to_string(),
            FactFault::DescriptionBlank => "an empty description".to_string(),
            FactFault::SourceNameBlank => "an empty source name".to_string(),
            FactFault::OfUnknown(of) => format!("{}, which is not a column", s.name(of)),
            FactFault::OfItself => format!("the column {name} itself"),
            FactFault::OfNotText => format!("the column {name}, which holds no text"),
            FactFault::OfChained { of, its } => {
                let (of, its) = (s.name(of), s.name(its));
                format!("the column {of}, whose own `of` is {its}")
            }
        }
    }

    /// What the fact takes.
    fn expected(&self) -> String {
        match self {
            FactFault::UnitBlank => "a unit, not empty, without surrounding spaces".to_string(),
            FactFault::DescriptionBlank => "a description, not empty".to_string(),
            FactFault::SourceNameBlank => "a source name, not empty".to_string(),
            FactFault::OfUnknown(_) | FactFault::OfItself => {
                "another column of the table".to_string()
            }
            FactFault::OfNotText => "a column of text".to_string(),
            FactFault::OfChained { .. } => "a column without an `of` of its own".to_string(),
        }
    }
}

/// Tables that do not bind, a rename, a sort, the facts of a column, or a key
/// of a summary that the table refuses.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum TableRefusal {
    /// A value to bind of another type than the first.
    BindType {
        /// The value's place, from 1.
        k: u64,
        /// Its type, by its qualified name.
        type_name: String,
        /// The first value's type.
        first: String,
        /// How the two come to one type, for a host without ravens.
        fit: Option<Fit>,
        /// The value, as the host describes it.
        received: Received,
    },
    /// A value to bind with other columns than the first.
    BindColumns {
        /// The value's place, from 1.
        k: u64,
        /// The first value's columns.
        first: Vec<String>,
        /// The value, as the host describes it.
        received: Received,
    },
    /// A column to bind whose type, levels, or zone differ from the first
    /// value's.
    BindColumn {
        /// The value's place, from 1.
        k: u64,
        /// The column.
        column: String,
        /// What differs, with each value's.
        differs: Box<ColumnDiffers>,
        /// Whether the type of the values marks the column `sensitive`.
        sensitive: bool,
        /// Whether the type of the values declares the column.
        declared: bool,
    },
    /// A column to bind with another fact than the first value's column.
    BindFact {
        /// The value's place, from 1.
        k: u64,
        /// The column.
        column: String,
        /// The fact: `unit`, `description`, `of`, `source_name`, or `sensitive`.
        fact: String,
        /// The fact in the first value.
        first: Option<String>,
        /// The fact in the value.
        found: Option<String>,
    },
    /// A value to bind whose own rules differ from the first value's.
    BindRules {
        /// The value's place, from 1.
        k: u64,
        /// The first value's rules.
        first: Vec<RuleDef>,
        /// The value's rules.
        found: Vec<RuleDef>,
    },
    /// Tables to bind whose rows together pass the most rows of a table.
    BindRows {
        /// The rows together.
        rows: u64,
        /// The most rows of a table of the host.
        limit: u64,
    },
    /// A name of `to` that is no name of a column.
    ColumnNameInvalid {
        /// The argument that holds it.
        argument: String,
        /// The name.
        name: String,
        /// Its place, from 0, which the host writes in its convention; `None` where
        /// the argument holds one name.
        at: Option<u64>,
    },
    /// A column of `descending` that `by` does not hold.
    DescendingNotInBy {
        /// The column.
        name: String,
        /// The columns of `by`.
        by: Vec<String>,
        /// Its place in `descending`, from 0, which the host writes in its
        /// convention; `None` where the argument holds one name.
        at: Option<u64>,
    },
    /// Facts given for a column that the table's type declares.
    FactsOfDeclared {
        /// The column.
        column: String,
        /// The type, by its qualified name.
        type_name: String,
    },
    /// A fact of a column that does not hold.
    Fact {
        /// The column.
        column: String,
        /// The fault.
        fault: FactFault,
    },
    /// A key column whose cells do not read.
    KeyUnread {
        /// The column.
        name: String,
        /// Why its cells do not read.
        why: TableNotRead,
    },
    /// A column that takes a column that a table type declares in another unit.
    UnitDiffers {
        /// The declared column.
        column: String,
        /// The column that takes it.
        taking: Taking,
        /// The unit of the column that takes it.
        unit: String,
        /// The declared unit.
        declared: String,
        /// The table type, by its qualified name.
        type_name: String,
    },
    /// A sensitive column that takes a column that a table type declares without
    /// `sensitive`, whose cells the table would show.
    SensitiveUndeclared {
        /// The declared column.
        column: String,
        /// Its declared type.
        ty: Box<FieldType>,
        /// The column that takes it.
        taking: Taking,
        /// The table type, by its qualified name.
        type_name: String,
    },
    /// A unit that a call states for a column that the same call computes, whose
    /// expression has another unit.
    UnitStated {
        /// The column.
        column: String,
        /// The unit of the expression.
        unit: String,
        /// The unit that the call states.
        stated: String,
    },
}

/// The column that takes a declared column ([`TableRefusal::UnitDiffers`],
/// [`TableRefusal::SensitiveUndeclared`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Taking {
    /// A column of the table under another name, which a rename gives the
    /// declared name.
    Renamed {
        /// The column's name in the table.
        from: String,
        /// Whether the table's type declares the column, with its unit.
        declared: bool,
    },
    /// A column of the declared name, of a table that a call converts to the
    /// type.
    Converted {
        /// Whether the type of the table converted declares the column, with
        /// its unit, which a raven of the table can change.
        declared: bool,
    },
    /// A column that an expression computes.
    Computed,
}

impl Taking {
    /// What takes the declared column, as a noun phrase.
    fn noun(&self) -> &'static str {
        match self {
            Taking::Renamed { .. } | Taking::Converted { .. } => "a column",
            Taking::Computed => "an expression",
        }
    }
}

/// The rules of a value to bind as a message lists them: each by its ID, or by
/// its place, counted from 1, with its condition, the first
/// three and the number of the others.
fn rules_text(rules: &[(Option<String>, String)], s: &dyn Syntax) -> String {
    const SHOWN: usize = 3;
    let mut items: Vec<String> = rules
        .iter()
        .take(SHOWN)
        .enumerate()
        .map(|(i, (id, text))| {
            let label = match id {
                Some(id) => s.name(id),
                None => format!("rule {}", crate::problem::Ordinal(i as u64 + 1)),
            };
            format!("{label}: {text}")
        })
        .collect();
    if rules.len() > SHOWN {
        items.push(format!(
            "{} more",
            group_digits((rules.len() - SHOWN) as u64)
        ));
    }
    items.join("; ")
}

/// The fact `fact` as a message names it.
fn fact_noun(fact: &str) -> &str {
    match fact {
        "of" => "`of`",
        "source_name" => "source name",
        other => other,
    }
}

/// Whether the fact `fact` is a mark, which a column has or lacks and which holds no
/// text.
pub(crate) fn is_mark(fact: &str) -> bool {
    matches!(fact, "sensitive" | "unique")
}

/// A column that has the mark `fact`, or lacks it, in words.
fn marked_words(fact: &str, mark: &Option<String>) -> String {
    match mark {
        Some(_) => format!("a {fact} column"),
        None => format!("a column that is not {fact}"),
    }
}

/// The way forward of a value `k` to bind whose column `column` has the fact
/// `found` where the first value's has `first`: for two units, the conversion of
/// the numbers; otherwise, the fact stated in the value that lacks it, or that
/// of the first value stated in value `k`. No call states a source name.
/// A mark is stated in the value that lacks it, so that no call shows a cell or drops
/// a check.
fn bind_fact_repair(
    k: u64,
    column: &str,
    fact: &str,
    first: Option<&str>,
    found: Option<&str>,
    s: &dyn Syntax,
) -> Option<Suggestion> {
    if fact == "source_name" {
        return None;
    }
    if is_mark(fact) {
        let value = match first {
            Some(_) => format!("value {k}"),
            None => "the first value".to_string(),
        };
        let marks = CallExpr::record([(column, CallExpr::from(true))]);
        return Some(Suggestion::call(
            call("R8::set", &[("x", reference("x")), (fact, marks)]),
            format!("marks the column, where `x` is {value}"),
        ));
    }
    let (text, value) = match (first, found) {
        (Some(wanted), Some(unit)) if fact == "unit" => {
            return Some(Suggestion::call(
                call(
                    "R8::set",
                    &conversion(reference("x"), column, column, Some(wanted))?,
                ),
                format!(
                    "gives {} of value {k} in {}, where `factor` is {}",
                    s.name(column),
                    string_lit(wanted, s),
                    unit_factor(unit, wanted, s)
                ),
            ));
        }
        (Some(f), _) => (f, format!("value {k}")),
        (None, f) => (f?, "the first value".to_string()),
    };
    Some(Suggestion::call(
        call(
            "R8::set",
            &[
                ("x", reference("x")),
                (fact, CallExpr::record([(column, CallExpr::from(text))])),
            ],
        ),
        format!("states the {} in {value}", fact_noun(fact)),
    ))
}

/// The arguments of the call of `set()` over `table` that gives the column
/// `column` the numbers of the column `from` multiplied by `factor`, and states
/// its unit `unit`; `None` where `from` is no column name that a rule's path
/// reads, such as `""` from a file.
fn conversion(
    table: CallExpr,
    column: &str,
    from: &str,
    unit: Option<&str>,
) -> Option<Vec<(&'static str, CallExpr)>> {
    let product = crate::ir::build::call(
        crate::ir::Operator::Mul,
        vec![
            crate::ir::build::path(&[from]).ok()?,
            crate::ir::build::path(&["factor"]).ok()?,
        ],
    );
    let mut arguments = vec![
        ("x", table),
        (
            "values",
            call("calcs", &[(column, super::call::expression(&product))]),
        ),
    ];
    if let Some(u) = unit {
        arguments.push(("unit", CallExpr::record([(column, CallExpr::from(u))])));
    }
    Some(arguments)
}

/// The text `t`, a unit or another fact of a column, as a message writes it:
/// a string literal in the syntax `s`.
fn string_lit(t: &str, s: &dyn Syntax) -> String {
    s.lit(&crate::problem::Lit::Str(t.to_string()))
}

/// The factor that converts numbers in `unit` to numbers in `wanted`, in words.
fn unit_factor(unit: &str, wanted: &str, s: &dyn Syntax) -> String {
    format!(
        "the number of {} in one {}",
        string_lit(wanted, s),
        string_lit(unit, s)
    )
}

/// The way forward of an expression in `unit` where `wanted` is the unit of its
/// column.
fn expression_repair(unit: &str, wanted: &str, s: &dyn Syntax) -> Suggestion {
    Suggestion::words(format!(
        "multiply the expression by {}",
        unit_factor(unit, wanted, s)
    ))
}

/// The ways forward of a column `taking` in `unit` that takes the column
/// `column`, declared in `declared`: the numbers converted by a factor, and the
/// unit corrected, where a call can set it.
fn unit_repairs(
    column: &str,
    taking: &Taking,
    unit: &str,
    declared: &str,
    s: &dyn Syntax,
) -> Vec<Suggestion> {
    let wanted = string_lit(declared, s);
    let factor = unit_factor(unit, declared, s);
    let from = match taking {
        Taking::Renamed { from, .. } => from.as_str(),
        Taking::Converted { .. } => column,
        Taking::Computed => return vec![expression_repair(unit, declared, s)],
    };
    // The type of `x` states the unit of the column, which only a raven leaves behind.
    if matches!(taking, Taking::Converted { declared: true }) && !s.has("R8::to_raven") {
        return vec![Suggestion::words(format!(
            "declare {} in {}, or make the table anew with the numbers of {} multiplied by {factor}",
            s.name(column),
            string_lit(unit, s),
            s.name(column)
        ))];
    }
    let table = match taking {
        Taking::Converted { declared: true } => call("R8::to_raven", &[("x", reference("x"))]),
        _ => reference("x"),
    };
    // The type of a table whose column a rename gives a declared name declares
    // the unit of that name.
    let stated = matches!(taking, Taking::Converted { .. }).then_some(declared);
    let mut out: Vec<Suggestion> = conversion(table.clone(), column, from, stated)
        .map(|arguments| {
            Suggestion::call(
                call("R8::set", &arguments),
                format!(
                    "gives {} in {wanted}, where `factor` is {factor}",
                    s.name(column)
                ),
            )
        })
        .into_iter()
        .collect();
    if !matches!(taking, Taking::Renamed { declared: true, .. }) {
        out.push(Suggestion::call(
            call(
                "R8::set",
                &[
                    ("x", table),
                    ("unit", CallExpr::record([(from, CallExpr::from(declared))])),
                ],
            ),
            format!(
                "corrects the unit of {}, where its numbers are in {wanted}",
                s.name(from)
            ),
        ));
    }
    out
}

/// `(column, taking, type) -> suggestion`: the call that removes the mark `sensitive`
/// of the column that `taking` gives the declared name `column` of the table type
/// `type_name`, and that converts the table to it where the refused call gives a value
/// of the type. A column that a type declares loses its mark in a raven of its table.
/// The cells of a computed column are those that the refused call gives in a raven of
/// `x`.
fn unmarked(column: &str, taking: &Taking, type_name: &str, s: &dyn Syntax) -> Suggestion {
    let raven = || call("R8::to_raven", &[("x", reference("x"))]);
    let (from, table) = match taking {
        Taking::Renamed { from, declared } => (from.as_str(), declared.then(raven)),
        Taking::Converted { declared } => (column, declared.then(raven)),
        Taking::Computed => (column, Some(reference("y"))),
    };
    let marks = CallExpr::record([(from, CallExpr::from(false))]);
    let table = table.unwrap_or_else(|| reference("x"));
    let set = call("R8::set", &[("x", table), ("sensitive", marks)]);
    if matches!(taking, Taking::Renamed { .. }) {
        let from = s.name(from);
        return Suggestion::call(
            set,
            format!("removes the mark, and a print then shows the values of {from}"),
        );
    }
    let of = CallExpr::Type(type_name.to_string());
    let made = call("R8::convert", &[("x", set), ("type", of)]);
    if matches!(taking, Taking::Converted { .. }) {
        let column = s.name(column);
        return Suggestion::call(
            made,
            format!("gives a `{type_name}` that shows the values of {column}"),
        );
    }
    Suggestion::call(
        made,
        format!(
            "gives a `{type_name}` that shows the values of {}, where `y` is what this call gives for `{}` in place of `x`",
            s.name(column),
            s.call(&raven())
        ),
    )
}

impl Refusal for TableRefusal {
    fn code(&self) -> String {
        match self {
            TableRefusal::BindType { .. } => "bind_type",
            TableRefusal::BindColumns { .. } => "bind_columns",
            TableRefusal::BindColumn { .. } | TableRefusal::BindFact { .. } => "bind_column",
            TableRefusal::BindRules { .. } => "bind_rules",
            TableRefusal::BindRows { .. } => "row_limit",
            TableRefusal::ColumnNameInvalid { .. } => "column_name_invalid",
            TableRefusal::DescendingNotInBy { .. } => "descending_not_in_by",
            TableRefusal::FactsOfDeclared { .. } => "facts_of_declared",
            TableRefusal::Fact { fault, .. } => fault.code(),
            TableRefusal::KeyUnread { .. } => "key_unread",
            TableRefusal::UnitDiffers { .. } | TableRefusal::UnitStated { .. } => "unit_differs",
            TableRefusal::SensitiveUndeclared { .. } => "sensitive_undeclared",
        }
        .to_string()
    }
    fn kind(&self) -> PairKind {
        match self {
            TableRefusal::BindType { .. }
            | TableRefusal::BindColumns { .. }
            | TableRefusal::BindColumn { .. }
            | TableRefusal::BindFact { .. }
            | TableRefusal::BindRules { .. }
            | TableRefusal::BindRows { .. }
            | TableRefusal::UnitDiffers { .. }
            | TableRefusal::SensitiveUndeclared { .. }
            | TableRefusal::UnitStated { .. } => PairKind::Value,
            _ => PairKind::Argument,
        }
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        match self {
            TableRefusal::BindType {
                k,
                type_name,
                first,
                ..
            } => format!("Value {k} is a `{type_name}`, and the first a `{first}`."),
            TableRefusal::BindColumns { k, .. } => {
                format!("Value {k} has other columns than the first.")
            }
            TableRefusal::BindColumn {
                k, column, differs, ..
            } => {
                let differs = differs.noun();
                let verb = match differs {
                    "levels" => "differ",
                    _ => "differs",
                };
                format!(
                    "The {differs} of column {} of value {k} {verb} from the first value's.",
                    s.name(column)
                )
            }
            TableRefusal::BindFact {
                k,
                column,
                fact,
                found,
                ..
            } if is_mark(fact) => {
                let (own, first) = match found {
                    Some(_) => ("", "not "),
                    None => ("not ", ""),
                };
                format!(
                    "Column {} is {own}{fact} in value {k}, and {first}{fact} in the first value.",
                    s.name(column)
                )
            }
            TableRefusal::BindFact {
                k, column, fact, ..
            } => format!(
                "The {} of column {} of value {k} differs from the first value's.",
                fact_noun(fact),
                s.name(column)
            ),
            TableRefusal::BindRules { k, .. } => {
                format!("Value {k} has other rules than the first.")
            }
            TableRefusal::BindRows { rows, limit } => format!(
                "The tables must hold at most {} rows together, not {}.",
                group_digits(*limit),
                group_digits(*rows)
            ),
            TableRefusal::ColumnNameInvalid { argument, name, .. } => format!(
                "{} holds {}, which is not a name of a column.",
                s.name(argument),
                s.lit(&crate::problem::Lit::Str(name.clone()))
            ),
            TableRefusal::DescendingNotInBy { name, .. } => format!(
                "{} names {}, which {} does not.",
                s.name("descending"),
                s.name(name),
                s.name("by")
            ),
            TableRefusal::FactsOfDeclared { column, type_name } => format!(
                "Column {} is declared by `{type_name}`, with its facts.",
                s.name(column)
            ),
            TableRefusal::Fact { column, fault } => fault.headline(column, s),
            TableRefusal::KeyUnread { name, .. } => format!(
                "{} names {}, a column whose cells do not group rows.",
                s.name("by"),
                s.name(name)
            ),
            TableRefusal::UnitDiffers {
                column,
                taking,
                unit,
                declared,
                type_name,
            } => {
                let (unit, declared) = (string_lit(unit, s), string_lit(declared, s));
                let name = s.name(column);
                match taking {
                    Taking::Renamed { from, .. } => format!(
                        "{} is in {unit}, and `{type_name}` declares {name} in {declared}.",
                        s.name(from)
                    ),
                    Taking::Converted { .. } => {
                        format!("{name} is in {unit}, and `{type_name}` declares it in {declared}.")
                    }
                    Taking::Computed => format!(
                        "The expression of {name} is in {unit}, and `{type_name}` declares {name} in {declared}."
                    ),
                }
            }
            TableRefusal::SensitiveUndeclared {
                column,
                taking,
                type_name,
                ..
            } => {
                let name = s.name(column);
                match taking {
                    Taking::Renamed { from, .. } => format!(
                        "{} is sensitive and cannot be renamed to {name}, which `{type_name}` does not declare as sensitive.",
                        s.name(from)
                    ),
                    Taking::Converted { .. } => {
                        format!(
                            "{name} is sensitive, and `{type_name}` does not declare it as sensitive."
                        )
                    }
                    Taking::Computed => format!(
                        "The expression of {name} reads a sensitive column, and `{type_name}` does not declare {name} as sensitive."
                    ),
                }
            }
            TableRefusal::UnitStated {
                column,
                unit,
                stated,
            } => format!(
                "The expression of {} is in {}, and {} states {}.",
                s.name(column),
                string_lit(unit, s),
                s.name("unit"),
                string_lit(stated, s)
            ),
        }
    }
    fn expected(&self, s: &dyn Syntax) -> String {
        match self {
            TableRefusal::BindType { first, .. } => format!("values of one type, `{first}`"),
            TableRefusal::BindColumns { first, .. } => {
                let names: Vec<String> = first.iter().map(|c| s.name(c)).collect();
                format!("the columns {}, in order", names.join(", "))
            }
            TableRefusal::BindColumn {
                differs, sensitive, ..
            } => format!(
                "the first value's {}, {}",
                differs.noun(),
                differs.texts(*sensitive, s).0
            ),
            TableRefusal::BindFact { fact, first, .. } if is_mark(fact) => {
                format!("{}, as in the first value", marked_words(fact, first))
            }
            TableRefusal::BindFact { fact, first, .. } => match first {
                Some(f) => format!(
                    "the first value's {}, {}",
                    fact_noun(fact),
                    string_lit(f, s)
                ),
                None => format!("no {}, as in the first value", fact_noun(fact)),
            },
            TableRefusal::BindRules { first, .. } if first.is_empty() => {
                "no rules, as in the first value".to_string()
            }
            TableRefusal::BindRules { first, .. } => format!(
                "the first value's {}, {}",
                if first.len() == 1 { "rule" } else { "rules" },
                rules_text(&rule_texts(first, s), s)
            ),
            TableRefusal::BindRows { limit, .. } => {
                format!("at most {} rows", group_digits(*limit))
            }
            TableRefusal::ColumnNameInvalid { .. } => {
                "a name that is not empty, does not begin with `$`, and holds no control character"
                    .to_string()
            }
            TableRefusal::DescendingNotInBy { by, .. } => {
                let names: Vec<String> = by.iter().map(|c| s.name(c)).collect();
                format!("columns of {}: {}", s.name("by"), names.join(", "))
            }
            TableRefusal::FactsOfDeclared { .. } => {
                "a column that the table's type does not declare".to_string()
            }
            TableRefusal::Fact { fault, .. } => fault.expected(),
            TableRefusal::KeyUnread { .. } => "a column whose cells group rows".to_string(),
            TableRefusal::UnitDiffers {
                taking, declared, ..
            } => {
                let noun = taking.noun();
                format!(
                    "{noun} in {}, or {noun} without a unit",
                    string_lit(declared, s)
                )
            }
            TableRefusal::SensitiveUndeclared { taking, .. } => match taking {
                Taking::Computed => "an expression that reads no sensitive column",
                _ => "a column that is not sensitive",
            }
            .to_string(),
            TableRefusal::UnitStated { unit, .. } => {
                format!("the unit of the expression, {}", string_lit(unit, s))
            }
        }
    }
    fn received(&self, s: &dyn Syntax) -> Received {
        match self {
            TableRefusal::BindColumn {
                differs, sensitive, ..
            } => Received {
                text: Some(format!(
                    "the {} {}",
                    differs.noun(),
                    differs.texts(*sensitive, s).1
                )),
                ..Received::of(Object::Other)
            },
            TableRefusal::BindRules { found, .. } => Received {
                text: Some(if found.is_empty() {
                    "no rules".to_string()
                } else {
                    format!(
                        "the {} {}",
                        if found.len() == 1 { "rule" } else { "rules" },
                        rules_text(&rule_texts(found, s), s)
                    )
                }),
                ..Received::of(Object::Other)
            },
            TableRefusal::BindType { received, .. }
            | TableRefusal::BindColumns { received, .. } => received.clone(),
            TableRefusal::BindFact { fact, found, .. } if is_mark(fact) => Received {
                text: Some(marked_words(fact, found)),
                ..Received::of(Object::Other)
            },
            TableRefusal::BindFact { fact, found, .. } => Received {
                text: Some(match found {
                    Some(f) => format!("the {} {}", fact_noun(fact), string_lit(f, s)),
                    None => format!("no {}", fact_noun(fact)),
                }),
                ..Received::of(Object::Other)
            },
            TableRefusal::BindRows { rows, .. } => Received {
                text: Some(format!("{} rows", group_digits(*rows))),
                ..Received::of(Object::Other)
            },
            TableRefusal::ColumnNameInvalid { name, at, .. }
            | TableRefusal::DescendingNotInBy { name, at, .. } => Received {
                text: Some(name.clone()),
                at: *at,
                ..Received::of(Object::Text)
            },
            TableRefusal::FactsOfDeclared { column, .. } => Received {
                text: Some(column.clone()),
                ..Received::of(Object::Text)
            },
            TableRefusal::Fact { column, fault } => Received {
                text: Some(fault.received(column, s)),
                ..Received::of(Object::Other)
            },
            TableRefusal::KeyUnread { why, .. } => Received {
                text: Some(why.text(s)),
                ..Received::of(Object::Other)
            },
            TableRefusal::UnitDiffers { taking, unit, .. } => Received {
                text: Some(format!("{} in {}", taking.noun(), string_lit(unit, s))),
                ..Received::of(Object::Other)
            },
            TableRefusal::SensitiveUndeclared { taking, .. } => Received {
                text: Some(
                    match taking {
                        Taking::Computed => "an expression that reads a sensitive column",
                        _ => "a sensitive column",
                    }
                    .to_string(),
                ),
                ..Received::of(Object::Other)
            },
            TableRefusal::UnitStated { stated, .. } => Received {
                text: Some(format!("the unit {}", string_lit(stated, s))),
                ..Received::of(Object::Other)
            },
        }
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        match self {
            TableRefusal::BindRows { .. } => vec![Suggestion::words(format!(
                "keep fewer rows of the tables with {} before they are bound",
                s.call(&call("R8::filter", &[]))
            ))],
            TableRefusal::UnitDiffers {
                column,
                taking,
                unit,
                declared,
                ..
            } => unit_repairs(column, taking, unit, declared, s),
            TableRefusal::SensitiveUndeclared {
                column,
                ty,
                type_name,
                taking,
            } => {
                let ty = field_type(ty).unwrap_or_else(|| hole("the type"));
                let field = call(
                    "R8::field",
                    &[("", ty), ("sensitive", CallExpr::from(true))],
                );
                let declare = Suggestion::words(format!(
                    "declare {} in `{type_name}` as `{}`",
                    s.name(column),
                    s.call(&field)
                ));
                vec![declare, unmarked(column, taking, type_name, s)]
            }
            TableRefusal::UnitStated { unit, stated, .. } => {
                vec![expression_repair(unit, stated, s)]
            }
            TableRefusal::BindType { fit, .. } if !s.has("R8::to_raven") => {
                fit.iter().map(|f| f.repair(s)).collect()
            }
            TableRefusal::FactsOfDeclared { column, type_name } if !s.has("R8::to_raven") => {
                vec![Suggestion::words(format!(
                    "state the facts of {} in the declaration of `{type_name}`",
                    s.name(column)
                ))]
            }
            TableRefusal::BindRules { .. } if !s.has("R8::to_raven") => {
                vec![Suggestion::words(
                    "declare the rules in the class, and make each value anew by a call of the class with its columns, which leaves out its own rules",
                )]
            }
            TableRefusal::BindType { .. } => vec![Suggestion::call(
                call("R8::to_raven", &[("x", reference("x"))]),
                "gives a raven of each value, which keeps its column types and its rules",
            )],
            // A host without ravens gives a declared column no other type.
            TableRefusal::BindColumn { declared: true, .. } if !s.has("R8::to_raven") => Vec::new(),
            TableRefusal::BindColumn {
                column,
                differs,
                sensitive,
                ..
            } => differs.repair(column, *sensitive, s).into_iter().collect(),
            TableRefusal::BindFact {
                k,
                column,
                fact,
                first,
                found,
            } => bind_fact_repair(*k, column, fact, first.as_deref(), found.as_deref(), s)
                .into_iter()
                .collect(),
            TableRefusal::FactsOfDeclared { .. } => vec![Suggestion::call(
                call("R8::to_raven", &[("x", reference("x"))]),
                "gives a raven, which keeps the column types and the rules and takes the facts of its columns",
            )],
            TableRefusal::BindRules { .. } => vec![Suggestion::call(
                call(
                    "R8::to_raven",
                    &[("x", reference("x")), ("rules", hole("the rules"))],
                ),
                "gives a raven the rules of the first",
            )],
            _ => Vec::new(),
        }
    }
    fn argument(&self) -> Option<&str> {
        match self {
            TableRefusal::ColumnNameInvalid { argument, .. } => Some(argument),
            TableRefusal::DescendingNotInBy { .. } => Some("descending"),
            TableRefusal::KeyUnread { .. } => Some("by"),
            _ => None,
        }
    }
}

/// The objects that R8 builds, which a change after R8 built them can leave
/// unreadable.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Altered {
    /// The stored form of a `calc()` expression, of the column it computes
    /// where it has one.
    Calc(Option<String>),
    /// The stored form of a `rule()`.
    Rule,
    /// A value of a type, by its qualified name.
    Value(String),
    /// A value read from a serialized stream (`readRDS()`, `unserialize()`),
    /// by the qualified name of its type where the stream gives one.
    Serialized(Option<String>),
}

/// An object that R8 built, which does not read as R8 built it: the user, a
/// tool, or a damaged stream changed it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ObjectAltered {
    /// The object.
    pub object: Altered,
    /// Why it does not read.
    pub why: String,
    /// The object, as the host describes it.
    pub received: Received,
}

impl Refusal for ObjectAltered {
    fn code(&self) -> String {
        "object_altered".to_string()
    }
    fn kind(&self) -> PairKind {
        PairKind::Value
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        match &self.object {
            Altered::Calc(Some(c)) => format!("The expression of {} does not read.", s.name(c)),
            Altered::Calc(None) => "The expression does not read.".to_string(),
            Altered::Rule => "The rule does not read.".to_string(),
            Altered::Value(t) => format!("The value of `{t}` does not read."),
            Altered::Serialized(Some(t)) => format!("The serialized value of `{t}` does not read."),
            Altered::Serialized(None) => "The serialized value does not read.".to_string(),
        }
    }
    fn expected(&self, _s: &dyn Syntax) -> String {
        match &self.object {
            Altered::Calc(_) => "a calc() expression as calc() builds it".to_string(),
            Altered::Rule => "a rule() as rule() builds it".to_string(),
            Altered::Value(t) => format!("a value of `{t}` as its constructor builds it"),
            Altered::Serialized(_) => "a value as R8 serializes it".to_string(),
        }
    }
    fn received(&self, _s: &dyn Syntax) -> Received {
        self.received.clone()
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        match &self.object {
            Altered::Calc(_) => vec![Suggestion::words("build the expression again with calc()")],
            Altered::Rule => vec![Suggestion::words("build the rule again with rule()")],
            Altered::Value(t) => vec![Suggestion::words(format!(
                "build the value again with the constructor of `{t}`"
            ))],
            Altered::Serialized(_) => vec![Suggestion::words(
                "read the value from another copy of its file, or build it again",
            )],
        }
    }
}

impl ObjectAltered {
    /// The record of the refusal, with [`ObjectAltered::why`] as its cause
    /// where it states one.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let mut d = Diagnostic::refusal(self, s);
        if !self.why.is_empty() {
            d.cause = Some(super::Cause {
                code: None,
                headline: self.why.clone(),
            });
        }
        d
    }
}

/// A part of a serialized value whose form is another than R8 writes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SerializedPart {
    /// Its attributes, which are no pairlist of named attributes.
    Attributes,
    /// Its state, `list(identity, fields)`'s identity.
    State,
    /// Its row names, which are no compact row names of a table without
    /// columns.
    RowNames,
    /// The state of its table, the declared columns and the record of the
    /// metadata.
    Table,
    /// Its names, other than those of the fields of its type.
    Names,
    /// A name of its columns that is missing or is no UTF-8 text.
    NameText,
    /// Its fields, which are no list.
    Fields,
    /// The record of its declarations, which R8 failed to read.
    Declarations,
    /// The record of its table's metadata, which R8 failed to decode.
    Metadata,
}

impl SerializedPart {
    const ALL: [SerializedPart; 9] = [
        SerializedPart::Attributes,
        SerializedPart::State,
        SerializedPart::RowNames,
        SerializedPart::Table,
        SerializedPart::Names,
        SerializedPart::NameText,
        SerializedPart::Fields,
        SerializedPart::Declarations,
        SerializedPart::Metadata,
    ];

    /// The name of the part, as a host gives it in the fact `part` of the
    /// key `object_altered_serialized` (`r/src/value.c`).
    pub fn name(self) -> &'static str {
        match self {
            SerializedPart::Attributes => "attributes",
            SerializedPart::State => "state",
            SerializedPart::RowNames => "row_names",
            SerializedPart::Table => "table",
            SerializedPart::Names => "names",
            SerializedPart::NameText => "name_text",
            SerializedPart::Fields => "fields",
            SerializedPart::Declarations => "declarations",
            SerializedPart::Metadata => "metadata",
        }
    }

    /// The part named `name` ([`SerializedPart::name`]), or `None`.
    pub fn from_name(name: &str) -> Option<SerializedPart> {
        SerializedPart::ALL.into_iter().find(|p| p.name() == name)
    }

    /// The cause of the refusal.
    fn why(self) -> &'static str {
        match self {
            SerializedPart::Attributes => "its attributes are not a pairlist of named attributes",
            SerializedPart::State => "its state is not the one that R8 writes",
            SerializedPart::RowNames => {
                "its row names are not the compact row names of a table without columns"
            }
            SerializedPart::Table => "the state of its table is not the one that R8 writes",
            SerializedPart::Names => "its names are not those of the fields of its type",
            SerializedPart::NameText => "a name of its columns is missing or is not UTF-8 text",
            SerializedPart::Fields => "its fields are not a list",
            SerializedPart::Declarations => "the record of its declarations does not read",
            SerializedPart::Metadata => "the record of its table's metadata does not decode",
        }
    }
}

/// Why a serialized value does not read.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum SerializedFault {
    /// A part of another form than R8 writes.
    Part(SerializedPart),
    /// The record of the declarations of the value's type.
    Declarations(crate::update::DeclarationRecordError),
    /// The record of the table's metadata.
    Metadata(crate::record::RecordError),
    /// A column whose vector states another kind, other levels, or another
    /// zone than its type (`metadata::saved_column_difference()`), of the
    /// value that the host describes as `received`.
    Column {
        /// The column's difference.
        difference: String,
        /// The value read.
        received: Received,
    },
}

/// The record of the refusal of a serialized value of the type `type_name`
/// for `fault`: `record_version_differs` for a record of another format or of
/// another major or minor version of `rtemis-r8`, and otherwise
/// `object_altered`, whose cause states the fault.
pub fn serialized_refusal(
    type_name: Option<&str>,
    fault: SerializedFault,
    s: &dyn Syntax,
) -> Diagnostic {
    use crate::record::RecordError;
    use crate::update::DeclarationRecordError;
    let record = match &fault {
        SerializedFault::Declarations(DeclarationRecordError::Record(e)) => Some((e, false)),
        SerializedFault::Metadata(e) => Some((e, true)),
        _ => None,
    };
    let version = match record {
        Some((RecordError::Newer { format, writer }, metadata)) => {
            Some((i64::from(*format), writer.clone(), metadata))
        }
        Some((RecordError::Writer(writer), metadata)) => {
            Some((i64::from(crate::record::FORMAT), writer.clone(), metadata))
        }
        _ => None,
    };
    if let Some((format, writer, metadata)) = version {
        return Diagnostic::message(
            &super::messages::file::RecordVersionDiffers {
                type_name: type_name.map(str::to_string),
                metadata,
                format,
                writer,
            },
            s,
        );
    }
    if let SerializedFault::Column {
        difference,
        received,
    } = fault
    {
        let difference = crate::metadata::ColumnDifference {
            text: difference,
            expected: None,
            received,
        };
        return columns_changed(type_name, difference, s);
    }
    let type_name = type_name.map(str::to_string);
    let (why, received) = match fault {
        SerializedFault::Part(part) => (part.why().to_string(), None),
        SerializedFault::Declarations(e) => {
            (format!("{}: {e}", SerializedPart::Declarations.why()), None)
        }
        SerializedFault::Metadata(e) => (format!("{}: {e}", SerializedPart::Metadata.why()), None),
        // Refused above by `columns_changed()`.
        SerializedFault::Column { difference, .. } => (difference, None),
    };
    ObjectAltered {
        object: Altered::Serialized(type_name.clone()),
        why,
        received: received.unwrap_or_else(|| Received {
            class: type_name,
            ..Received::of(Object::Value)
        }),
    }
    .record(s)
}

/// The record of a table value of the type `type_name` whose column differs
/// from its stored type by `difference`: `object_altered`, which states the
/// difference and what leads to it. Its fields `expected` and `received` hold
/// what the type has and what the column holds, for a handler; its text states
/// both in one sentence.
///
/// ```text
/// The columns of `demo::T` do not match the types stored with it. [object_altered]
///   Column `f` has the level "c" at position 2, where its type has "b".
///   This happens when other code changes a table in place, such as data.table's `set()`.
///   Suggestion: make the table again with r8to_raven(), or restore it from a copy
/// ```
pub fn columns_changed(
    type_name: Option<&str>,
    difference: crate::metadata::ColumnDifference,
    s: &dyn Syntax,
) -> Diagnostic {
    let of = type_name.map_or_else(|| "the table".to_string(), |t| format!("`{t}`"));
    let such = match s.notation() {
        crate::problem::Notation::R => ", such as data.table's `set()`",
        _ => "",
    };
    Diagnostic {
        detail: Some(
            super::one_line(format!("  {}", super::problems::sentence(&difference.text)))
                + &format!("\n  This happens when other code changes a table in place{such}."),
        ),
        expected: difference.expected,
        received: Some(difference.received),
        suggestions: vec![Suggestion::words(format!(
            "make the table again with {}, or restore it from a copy",
            s.function("R8::to_raven")
        ))],
        ..Diagnostic::new(
            "object_altered",
            super::Kind::Value,
            Severity::Error,
            format!("The columns of {of} do not match the types stored with it."),
        )
    }
    .checked()
}

/// The keys of [`serialized_from_facts`].
pub const SERIALIZED_KEYS: [&str; 2] = ["object_altered_serialized", "too_deep"];

/// The record of a serialized value that does not read, from the facts that a
/// host gives under a key of [`SERIALIZED_KEYS`]; `None` for another key. The
/// facts are `part`, the name of the part of the value whose form is another
/// than R8 writes ([`SerializedPart::name`]), and the optional `type_name`
/// (`object_altered_serialized`); and none for a value whose fields nest
/// deeper than [`crate::validate::MAX_NESTING`] levels (`too_deep`).
pub fn serialized_from_facts(
    key: &str,
    src: &dyn FactSource,
    s: &dyn Syntax,
) -> Option<Result<Diagnostic, FactError>> {
    match key {
        "object_altered_serialized" => Some((|| {
            let part = SerializedPart::from_name(&src.string("part")?)
                .ok_or_else(|| FactError::new(key, "part", FactProblem::Unknown))?;
            let type_name = src.optional_string("type_name")?;
            Ok(serialized_refusal(
                type_name.as_deref(),
                SerializedFault::Part(part),
                s,
            ))
        })()),
        "too_deep" => Some(Ok(Diagnostic::refusal(
            &TooDeep {
                levels: crate::validate::MAX_NESTING,
                received: Received::of(Object::List),
            },
            s,
        ))),
        _ => None,
    }
}

/// The record of R8's failure to build the value of a supertype from the
/// fields of a value (`r8upcast()`) other than the refusal of the type's
/// codec: `internal` of the arguments of its C function `r8_upcast()`.
pub fn upcast_refusal(s: &dyn Syntax) -> Diagnostic {
    Internal::record_of(
        &Check::CArguments {
            function: "r8_upcast".to_string(),
        },
        s,
    )
}

/// A list that nests deeper than R8 reads.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TooDeep {
    /// The most levels that R8 reads.
    pub levels: u32,
    /// The list, as the host describes it.
    pub received: Received,
}

impl Refusal for TooDeep {
    fn code(&self) -> String {
        "too_deep".to_string()
    }
    fn kind(&self) -> PairKind {
        PairKind::Value
    }
    fn headline(&self, _s: &dyn Syntax) -> String {
        format!("The list nests deeper than {} levels.", self.levels)
    }
    fn expected(&self, _s: &dyn Syntax) -> String {
        format!("a list of at most {} levels", self.levels)
    }
    fn received(&self, _s: &dyn Syntax) -> Received {
        self.received.clone()
    }
}

/// A failure inside one of R8's own checks.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Internal {
    /// What R8 checked, such as `the result of `demo::clip()``.
    pub check: String,
}

impl Condition for Internal {
    fn code(&self) -> String {
        "internal".to_string()
    }
    fn kind(&self) -> StateKind {
        StateKind::Internal
    }
    fn severity(&self) -> Severity {
        Severity::Error
    }
    fn headline(&self, _s: &dyn Syntax) -> String {
        format!("R8 failed while checking {}.", self.check)
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        vec![Suggestion::words(
            "report the error to R8's maintainers, with its code and its cause",
        )]
    }
}

/// What R8 checked when one of its own checks failed, which the core words
/// ([`Internal::of`]).
#[derive(Debug, Clone, PartialEq)]
pub enum Check {
    /// The stored form of the cells written to the column `column`, which
    /// construction gives in the column's storage.
    CellsStored {
        /// The column's name.
        column: String,
    },
    /// A host's request for the message `key` with its facts
    /// ([`super::messages::MessageRefusal`]).
    Message {
        /// The key of the message.
        key: String,
    },
    /// The result of the typed function `function`, by its qualified name,
    /// whose check failed.
    Result {
        /// The function's qualified name.
        function: String,
    },
    /// The arguments that R8's own code gives its C function `function`,
    /// each of the type and length that the function reads.
    CArguments {
        /// The C function's name.
        function: String,
    },
    /// The status that a package's compiled code returned, `status`, none of
    /// `R8Status`'s.
    Status {
        /// The status.
        status: i32,
    },
    /// The status `R8_UNWIND` that a package's compiled code returned, which
    /// states that `R8Api.protect` caught a jump of R, where it caught none.
    Unwound,
    /// The state in Rust of a value of the type `type_name`, stored in Rust,
    /// whose fields R8 reads.
    State {
        /// The type's qualified name.
        type_name: String,
    },
    /// The body in Rust of the plan or the dry run of the native function
    /// `function`, which R8 calls for `r8explain()` or `r8dry_run()`.
    Companion {
        /// The function's qualified name.
        function: String,
        /// Whether the body is the plan's, `r8explain()`'s; otherwise the
        /// dry run's.
        plan: bool,
    },
    /// The call of the companion of the function `function` for
    /// `r8explain()` or `r8dry_run()`, which ends by the condition that holds
    /// the plan or the changes, and which returned.
    CompanionReturned {
        /// The function's qualified name.
        function: String,
        /// Whether the companion is the plan's, `r8explain()`'s; otherwise
        /// the dry run's.
        plan: bool,
    },
    /// The body of a companion of the function `function`, declared in R for
    /// a function whose body is in Rust, or in Rust for one whose body is in
    /// R.
    CompanionLanguage {
        /// The function's qualified name.
        function: String,
    },
    /// The problems of a value that a host's binding holds between the call
    /// that finds them and the record that words them, read from an object
    /// that holds none, such as R's object of another class than
    /// `r8_value_errors`.
    ValueErrors,
    /// The order of the registry's saved states, which a host restores or
    /// releases in the reverse order of their saves
    /// ([`crate::registry::RegistryError::Unbalanced`]).
    RegistryOrder,
    /// The check of a declaration that the registry runs before it registers
    /// the declaration, which panicked; the registry is unchanged
    /// ([`crate::registry::RegistryError::CheckPanicked`]).
    DeclarationCheck,
    /// The declaration `name` of R8's own namespace, which differs from the
    /// core's or which the core lacks
    /// ([`crate::registry::RegistryError::OwnDeclaration`]).
    OwnDeclaration {
        /// The declaration's qualified name.
        name: String,
    },
    /// The named type `type_name` of a document or a literal whose types the
    /// same call has checked against the registry, which a decoder finds the
    /// registry lacks.
    DocumentType {
        /// The type's qualified name.
        type_name: String,
    },
    /// The Parquet file that R's `parquet_open()` opened for one read,
    /// which the read takes: `taken` where a read or `parquet_close()` has
    /// taken it, otherwise the object given holds no such file.
    ParquetFile {
        /// Whether a read or `parquet_close()` has taken the file.
        taken: bool,
    },
    /// The protection of a long walk against R's jumps, which holds the jump
    /// of the user's interrupt or of a time limit of R under the scope of the
    /// walk's frame; it ran nothing, or a jump ended the walk where none is
    /// held.
    JumpProtection,
    /// The arguments that R8's routine gives the body in Rust of the function
    /// `function`, which takes `expected` of them.
    BodyArguments {
        /// The function's qualified name.
        function: String,
        /// The arguments that the body takes.
        expected: usize,
        /// The arguments that it received.
        received: usize,
    },
    /// The call that an `each()` value holds in its member `expr`, which the
    /// value lacks.
    EachCall,
    /// The reading of the table of a computation or of a choice of rows,
    /// whose value R8 has checked as a table ([`TableNotRead`]).
    TableRead(TableNotRead),
    /// The operands of the evaluator of a table's rows, of the kinds and
    /// shapes that the compilation of the rule or the expression gives
    /// ([`OperandFault`]).
    Rows(OperandFault),
    /// The groups of the cells of a pivot whose aggregates a host computes,
    /// which a pivot of `aggregates` holds and a pivot of `values_from` does
    /// not.
    PivotCells,
    /// The registration of R8's own type `type_name`, such as `R8::Columns`,
    /// which R8 declares as it loads.
    OwnType {
        /// The type's qualified name.
        type_name: String,
    },
    /// The library of R8's expressions that a host sets, `given`, which the
    /// host's check of its option or argument takes ([`crate::arguments`],
    /// the key `"math"`).
    MathLibrary {
        /// The name given.
        given: String,
    },
    /// A service of R8's C interface, a function of `R8Api` that a package's
    /// compiled code calls, which panicked.
    Service {
        /// What the service was doing, as "R8 panicked while wrapping the
        /// state" states it.
        what: String,
    },
    /// The body in Rust of R8's own typed function `function`, such as
    /// `R8::select_names`, which panicked with the message `message`.
    Body {
        /// The function's qualified name.
        function: String,
        /// The panic's message.
        message: String,
    },
    /// The member `member` of R8's C interface, `R8Api`, which R8's table of
    /// the ABI version of `rtemis-r8-api` holds.
    #[doc(hidden)]
    ApiMember {
        /// The member's name.
        member: String,
    },
    /// The member `member` of the reader of a document that R8 lends
    /// `rtemis-r8-api`, which holds every member.
    #[doc(hidden)]
    ReaderMember {
        /// The member's name.
        member: String,
    },
    /// A text or a number that R8 gives `rtemis-r8-api`: a text written from
    /// a Rust string, UTF-8, and, for a qualified name, without a NUL byte;
    /// an integer of a document that R8 validated, a whole number in the
    /// range of an R integer.
    #[doc(hidden)]
    Lent(Lent),
    /// A value of a document or a literal that the same call has checked,
    /// which a decoder reads in another form than the check accepts
    /// ([`DecodeFault`]).
    Decoded(DecodeFault),
    /// The fields that R8 passes the codec of the Rust-stored type
    /// `type_name`, one for each field that the type declares.
    #[doc(hidden)]
    FieldsPassed {
        /// The type's qualified name, and its variant after `@`.
        type_name: String,
        /// The fields that the type declares.
        declared: usize,
        /// The fields that R8 passed.
        given: usize,
    },
}

/// A text or a number that R8 gives `rtemis-r8-api` ([`Check::Lent`]).
#[doc(hidden)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Lent {
    /// The name of a field, UTF-8.
    FieldName,
    /// The name of a variant, UTF-8.
    VariantName,
    /// A qualified type name, without a NUL byte.
    TypeName,
    /// A string of the reader of a document, UTF-8.
    String,
    /// An integer of the reader of a document: a whole number in the range of
    /// an R integer.
    Integer,
}

impl Lent {
    /// The text or the number, as the headline of [`Internal`] names it.
    fn noun(self) -> &'static str {
        match self {
            Lent::FieldName => "the name of a field",
            Lent::VariantName => "the name of a variant",
            Lent::TypeName => "a qualified type name",
            Lent::String => "a string of the reader of a document",
            Lent::Integer => "an integer of the reader of a document",
        }
    }
}

/// The form of a checked value that a decoder does not read
/// ([`Check::Decoded`]).
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum DecodeFault {
    /// A value of `type_subtype(of)` that holds no text in `$type`.
    SubtypeTypeAbsent {
        /// The type whose subtypes the field holds.
        of: QualifiedName,
    },
    /// A value of `type_subtype(of)` whose `$type`, `given`, is no
    /// qualified type name.
    SubtypeTypeInvalid {
        /// The type whose subtypes the field holds.
        of: QualifiedName,
        /// The text of `$type`.
        given: String,
    },
    /// A factor's object that holds no member `levels`.
    FactorLevelsAbsent,
    /// A factor's object that holds no member `codes`.
    FactorCodesAbsent,
    /// A factor that is neither an object of `levels` and `codes` nor, for a
    /// factor of declared levels, an array of its labels.
    FactorForm,
    /// An array that a decoder reads as an atomic vector of the element type
    /// that it holds, which no atomic vector stores.
    NotAtomic(FieldType),
    /// An item of the kind `kind` that a decoder reads into an atomic vector of `element`,
    /// which stores no such item.
    Item {
        /// The element type of the vector.
        element: FieldType,
        /// The kind of the item, "an object".
        kind: &'static str,
    },
    /// A node of the kind `kind`, "an object", whose items a decoder reads.
    Items {
        /// The kind of the node.
        kind: &'static str,
    },
    /// A column that holds other cells than one for each row of its table.
    ColumnCells {
        /// The name of the column.
        column: String,
        /// The number of its cells.
        cells: usize,
        /// The number of rows that the document states.
        rows: usize,
    },
}

impl DecodeFault {
    /// `of`, `given` -> the fault of a value of `type_subtype(of)` whose
    /// `$type` is `given`: [`DecodeFault::SubtypeTypeAbsent`] where it holds no
    /// text, [`DecodeFault::SubtypeTypeInvalid`] otherwise.
    pub fn subtype(of: &QualifiedName, given: Option<&str>) -> DecodeFault {
        match given {
            None => DecodeFault::SubtypeTypeAbsent { of: of.clone() },
            Some(given) => DecodeFault::SubtypeTypeInvalid {
                of: of.clone(),
                given: given.to_string(),
            },
        }
    }

    /// `fault -> String`: the cause of [`Check::Decoded`], in the syntax `s`.
    pub fn text(&self, s: &dyn Syntax) -> String {
        match self {
            DecodeFault::SubtypeTypeAbsent { of } => {
                format!("the value of a subtype of `{of}` holds no text in `$type`")
            }
            DecodeFault::SubtypeTypeInvalid { of, given } => format!(
                "the value of a subtype of `{of}` holds {} in `$type`, which is not a qualified type name",
                s.lit(&Lit::Str(given.clone()))
            ),
            DecodeFault::FactorLevelsAbsent => "the factor holds no member `levels`".to_string(),
            DecodeFault::FactorCodesAbsent => "the factor holds no member `codes`".to_string(),
            DecodeFault::FactorForm => "the factor is neither an object of `levels` and `codes` \
                 nor, for a factor of declared levels, an array of its labels"
                .to_string(),
            DecodeFault::NotAtomic(element) => format!(
                "the decoder reads an array of {} as an atomic vector, which stores no such element",
                notation(element, s)
            ),
            DecodeFault::Item { element, kind } => format!(
                "the decoder reads {kind} into an atomic vector of {}, which stores no such item",
                notation(element, s)
            ),
            DecodeFault::Items { kind } => {
                format!("the decoder reads the items of an array, and the value holds {kind}")
            }
            DecodeFault::ColumnCells {
                column,
                cells,
                rows,
            } => format!(
                "the column {} holds {cells} cells, and its table states {rows} rows",
                s.name(column)
            ),
        }
    }
}

impl Check {
    /// What R8 checked, as the headline of [`Internal`] names it.
    pub fn text(&self, s: &dyn Syntax) -> String {
        match self {
            Check::CellsStored { column } => format!(
                "the stored form of the cells written to the column {}",
                s.name(column)
            ),
            Check::Message { key } => format!("the message `{key}`"),
            Check::Result { function } => format!("the result of `{}`", s.function(function)),
            Check::CArguments { function } => {
                format!("the arguments of its C function `{function}()`")
            }
            Check::Status { .. } | Check::Unwound => {
                "the status that a package's compiled code returned".to_string()
            }
            Check::State { type_name } => {
                format!("the state in Rust of a value of `{type_name}`")
            }
            Check::Companion { function, plan } => format!(
                "the body in Rust of the {} of `{}`",
                companion_name(*plan),
                s.function(function)
            ),
            Check::CompanionReturned { function, plan } => {
                format!(
                    "the {} of `{}`",
                    companion_name(*plan),
                    s.function(function)
                )
            }
            Check::CompanionLanguage { function } => {
                format!("the companion of `{}`", s.function(function))
            }
            Check::ValueErrors => "the problems of a value that its binding holds".to_string(),
            Check::RegistryOrder => "the order of the registry's saved states".to_string(),
            Check::DeclarationCheck => "a declaration before the registry holds it".to_string(),
            Check::OwnDeclaration { name } => format!("the declaration of `{name}`"),
            Check::DocumentType { type_name } => {
                format!("the type `{type_name}` of a value that the call decodes")
            }
            Check::ParquetFile { .. } => {
                "the Parquet file that `parquet_open()` opened for the read".to_string()
            }
            Check::JumpProtection => "the protection of a long walk against R's jumps".to_string(),
            Check::BodyArguments { function, .. } => format!(
                "the arguments of the body in Rust of `{}`",
                s.function(function)
            ),
            Check::EachCall => "the call that an `each()` value holds".to_string(),
            Check::TableRead(_) => "the columns of the table".to_string(),
            Check::Rows(_) => "the rows of the table".to_string(),
            Check::PivotCells => "the groups of the cells of the pivot".to_string(),
            Check::OwnType { type_name } => format!("R8's own type `{type_name}`"),
            Check::MathLibrary { .. } => "the math library that the session sets".to_string(),
            Check::Service { .. } => "a service of its C interface".to_string(),
            Check::Body { function, .. } => {
                format!("the body in Rust of `{}`", s.function(function))
            }
            Check::ApiMember { .. } => "its C interface, `R8Api`".to_string(),
            Check::ReaderMember { .. } => "the reader of a document that it lends".to_string(),
            Check::Lent(lent) => {
                format!("{} that it gives a package's compiled code", lent.noun())
            }
            Check::FieldsPassed { type_name, .. } => {
                format!("the fields that it passes the codec of `{type_name}`")
            }
            Check::Decoded(_) => "a value that the call decodes after its check".to_string(),
        }
    }

    /// Why the check failed, where the check states it; a host gives the
    /// cause of the others, such as the error of a result's check.
    pub fn cause(&self, s: &dyn Syntax) -> Option<String> {
        match self {
            Check::Status { status } => Some(format!(
                "the status {status} is none of R8_OK, R8_ERROR, and R8_UNWIND"
            )),
            Check::Unwound => Some(
                "the code returned R8_UNWIND, and R8Api.protect caught no jump of R".to_string(),
            ),
            Check::State { .. } => Some("the value holds no state".to_string()),
            Check::ValueErrors => Some("the object read holds no problems of a value".to_string()),
            Check::RegistryOrder => Some(crate::registry::RegistryError::Unbalanced.to_string()),
            Check::DeclarationCheck => {
                Some(crate::registry::RegistryError::CheckPanicked.to_string())
            }
            Check::OwnDeclaration { name } => {
                let name = name.clone();
                Some(crate::registry::RegistryError::OwnDeclaration { name }.to_string())
            }
            Check::DocumentType { type_name } => Some(format!(
                "the registry does not hold `{type_name}`, which the call checked before it decoded the value"
            )),
            Check::ParquetFile { taken: true } => {
                Some("a read or `parquet_close()` has taken the file".to_string())
            }
            Check::ParquetFile { taken: false } => {
                Some("the object given holds no file of `parquet_open()`".to_string())
            }
            Check::JumpProtection => Some(
                "the protection ran nothing, or a jump of R ended the walk and is not held"
                    .to_string(),
            ),
            Check::BodyArguments {
                expected, received, ..
            } => Some(format!(
                "the body takes {}, and received {received}",
                pluralize(*expected as u64, "argument", "arguments")
            )),
            Check::EachCall => Some("the value holds no member `expr`".to_string()),
            Check::TableRead(why) => Some(why.text(s)),
            Check::Rows(fault) => Some(fault.text(s)),
            Check::PivotCells => Some("the pivot holds no aggregates".to_string()),
            Check::OwnType { .. } => Some("the registry does not hold it".to_string()),
            Check::MathLibrary { given } => Some(format!(
                "the name given, {}, is neither \"platform\" nor \"portable\"",
                s.lit(&crate::problem::Lit::Str(given.clone()))
            )),
            Check::Companion { function, plan } => Some(format!(
                "`{}` has no body in Rust of its {}",
                s.function(function),
                companion_name(*plan)
            )),
            Check::CompanionReturned { .. } => {
                Some("the companion returned no condition".to_string())
            }
            Check::CompanionLanguage { .. } => Some(
                "a companion's body is in Rust where its function's body is, and only there"
                    .to_string(),
            ),
            Check::Service { what } => Some(what.clone()),
            Check::Body { message, .. } => Some(message.clone()),
            Check::Decoded(fault) => Some(fault.text(s)),
            Check::ApiMember { member } => Some(format!(
                "the table of the ABI version {} has no member `{member}`",
                crate::abi::ABI_VERSION
            )),
            Check::ReaderMember { member } => Some(format!("the reader has no member `{member}`")),
            Check::Lent(Lent::TypeName) => Some("the name holds a NUL byte".to_string()),
            Check::Lent(Lent::Integer) => {
                Some("the number is not a whole number in the range of an R integer".to_string())
            }
            Check::Lent(_) => Some("the text is not UTF-8".to_string()),
            Check::FieldsPassed {
                declared, given, ..
            } => Some(format!(
                "the codec takes {}, and received {given}",
                pluralize(*declared as u64, "field", "fields")
            )),
            _ => None,
        }
    }
}

impl From<TableNotRead> for Check {
    /// `why`, a table that does not read -> the check that failed: the
    /// operands of the evaluator of rows for [`RowsNotEvaluated::Internal`],
    /// the reading of the table otherwise.
    fn from(why: TableNotRead) -> Check {
        match why {
            TableNotRead::Rows(RowsNotEvaluated::Internal(fault)) => Check::Rows(fault),
            why => Check::TableRead(why),
        }
    }
}

/// The name of a native function's body other than its call: its plan,
/// `r8explain()`'s, or its dry run, `r8dry_run()`'s.
fn companion_name(plan: bool) -> &'static str {
    if plan { "plan" } else { "dry run" }
}

/// The keys of the failures of R8's own checks that a host reports with
/// facts, each a record of the code `internal` ([`internal_from_facts()`]).
pub const INTERNAL_KEYS: [&str; 8] = [
    "internal_result",
    "internal_c_arguments",
    "internal_status",
    "internal_unwound",
    "internal_state",
    "internal_companion",
    "internal_companion_returned",
    "internal_companion_language",
];

/// The record of the failure of the key `key`, one of [`INTERNAL_KEYS`],
/// from the facts that `src` gives, in the syntax `s`; `None` for another
/// key. The facts: `qname`, the typed function, and `cause`, the error of
/// its result's check, as the host words it (`internal_result`);
/// `c_function`, the name of the C function (`internal_c_arguments`);
/// `status`, a whole number (`internal_status`); none (`internal_unwound`);
/// `type_name`, the type's qualified name (`internal_state`); `qname` and the
/// flag `plan` (`internal_companion`, `internal_companion_returned`); and
/// `qname` (`internal_companion_language`).
pub fn internal_from_facts(
    key: &str,
    src: &dyn FactSource,
    s: &dyn Syntax,
) -> Option<Result<Diagnostic, FactError>> {
    let check = |key: &str| -> Result<Check, FactError> {
        Ok(match key {
            "internal_result" => Check::Result {
                function: src.string("qname")?,
            },
            "internal_c_arguments" => Check::CArguments {
                function: src.string("c_function")?,
            },
            "internal_status" => Check::Status {
                status: i32::try_from(src.count("status")?)
                    .map_err(|_| FactError::new(key, "status", FactProblem::NotNumber))?,
            },
            "internal_unwound" => Check::Unwound,
            "internal_state" => Check::State {
                type_name: src.string("type_name")?,
            },
            "internal_companion_returned" => Check::CompanionReturned {
                function: src.string("qname")?,
                plan: src.flag("plan")?,
            },
            "internal_companion_language" => Check::CompanionLanguage {
                function: src.string("qname")?,
            },
            _ => Check::Companion {
                function: src.string("qname")?,
                plan: src.flag("plan")?,
            },
        })
    };
    INTERNAL_KEYS.contains(&key).then(|| {
        let c = check(key)?;
        Ok(match key {
            "internal_result" => Internal::of(&c, s).record(&src.string("cause")?, s),
            _ => Internal::record_of(&c, s),
        })
    })
}

impl Internal {
    /// The failure of the check `check`, worded in the syntax `s`.
    pub fn of(check: &Check, s: &dyn Syntax) -> Internal {
        Internal {
            check: check.text(s),
        }
    }

    /// The record of the failure of `check`, with the cause that the check
    /// states ([`Check::cause()`]), where it states one.
    pub fn record_of(check: &Check, s: &dyn Syntax) -> Diagnostic {
        let i = Internal::of(check, s);
        match check.cause(s) {
            Some(cause) => i.record(&cause, s),
            None => Diagnostic::condition(&i, s),
        }
    }

    /// `check -> String`: the headline of [`Internal::record_of()`] with
    /// its cause in one line, for a report that carries one line, such as the
    /// error of `rtemis-r8-api` that a package's compiled code returns.
    #[doc(hidden)]
    pub fn line_of(check: &Check, s: &dyn Syntax) -> String {
        let headline = Internal::of(check, s).headline(s);
        match check.cause(s) {
            Some(cause) => format!("{}: {cause}.", headline.trim_end_matches('.')),
            None => headline,
        }
    }

    /// The text of [`Internal::record_of()`], for a host whose path carries
    /// only text.
    pub fn text_of(check: &Check, s: &dyn Syntax) -> String {
        Internal::record_of(check, s).render(s)
    }

    /// The text of [`Check::DocumentType`] for the named type `type_name`,
    /// which a decoder finds missing from a document that the same call
    /// checked.
    pub fn document_type_text(type_name: &impl std::fmt::Display, s: &dyn Syntax) -> String {
        let check = Check::DocumentType {
            type_name: type_name.to_string(),
        };
        Internal::text_of(&check, s)
    }

    /// The record of the failure, with the inner text as its cause.
    pub fn record(&self, cause: &str, s: &dyn Syntax) -> Diagnostic {
        let mut d = Diagnostic::condition(self, s);
        d.cause = Some(super::Cause {
            code: None,
            headline: cause.lines().next().unwrap_or_default().to_string(),
        });
        d
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::{R8Syntax, RSyntax};

    /// The checks of `rtemis-r8-api` give one line: the headline and the
    /// cause.
    #[test]
    fn the_checks_of_the_crate_give_one_line() {
        let s = &RSyntax;
        let line = |c: Check| Internal::line_of(&c, s);
        assert_eq!(
            line(Check::ApiMember {
                member: "pin".into()
            }),
            "R8 failed while checking its C interface, `R8Api`: the table of the ABI version 1 has no member `pin`."
        );
        assert_eq!(
            line(Check::ReaderMember {
                member: "string".into()
            }),
            "R8 failed while checking the reader of a document that it lends: the reader has no member `string`."
        );
        assert_eq!(
            line(Check::Lent(Lent::FieldName)),
            "R8 failed while checking the name of a field that it gives a package's compiled code: the text is not UTF-8."
        );
        assert_eq!(
            line(Check::Lent(Lent::TypeName)),
            "R8 failed while checking a qualified type name that it gives a package's compiled code: the name holds a NUL byte."
        );
        assert_eq!(
            line(Check::FieldsPassed {
                type_name: "pkgr::Shape@Square".into(),
                declared: 1,
                given: 2
            }),
            "R8 failed while checking the fields that it passes the codec of `pkgr::Shape@Square`: the codec takes 1 field, and received 2."
        );
        assert_eq!(
            line(Check::EachCall),
            "R8 failed while checking the call that an `each()` value holds: the value holds no member `expr`."
        );
    }

    /// Each form of a checked value that a decoder does not read gives its
    /// cause under one headline.
    #[test]
    fn each_decode_fault_gives_its_cause() {
        let s = &RSyntax;
        let shape = QualifiedName::parse("geo::Shape").unwrap();
        let d = Internal::record_of(&Check::Decoded(DecodeFault::FactorForm), s);
        assert_eq!(
            d.headline,
            "R8 failed while checking a value that the call decodes after its check."
        );
        assert_eq!(d.code, "internal");
        let line = |f: DecodeFault| Internal::line_of(&Check::Decoded(f), s);
        let head = "R8 failed while checking a value that the call decodes after its check: ";
        let cases = [
            (
                DecodeFault::subtype(&shape, None),
                "the value of a subtype of `geo::Shape` holds no text in `$type`.",
            ),
            (
                DecodeFault::subtype(&shape, Some("geo:")),
                "the value of a subtype of `geo::Shape` holds \"geo:\" in `$type`, which is not a qualified type name.",
            ),
            (
                DecodeFault::FactorLevelsAbsent,
                "the factor holds no member `levels`.",
            ),
            (
                DecodeFault::FactorCodesAbsent,
                "the factor holds no member `codes`.",
            ),
            (
                DecodeFault::FactorForm,
                "the factor is neither an object of `levels` and `codes` nor, for a factor of declared levels, an array of its labels.",
            ),
            (
                DecodeFault::NotAtomic(FieldType::Named {
                    name: QualifiedName::parse("geo::Point").unwrap(),
                }),
                "the decoder reads an array of `geo::Point` as an atomic vector, which stores no such element.",
            ),
            (
                DecodeFault::Item {
                    element: FieldType::Date,
                    kind: "an object",
                },
                "the decoder reads an object into an atomic vector of date, which stores no such item.",
            ),
            (
                DecodeFault::Items { kind: "an object" },
                "the decoder reads the items of an array, and the value holds an object.",
            ),
            (
                DecodeFault::ColumnCells {
                    column: "seen".to_string(),
                    cells: 0,
                    rows: 2,
                },
                "the column `seen` holds 0 cells, and its table states 2 rows.",
            ),
        ];
        for (fault, cause) in cases {
            assert_eq!(line(fault), format!("{head}{cause}"));
        }
    }

    /// A list of `columns` that holds something else names the item; where the
    /// items can be read, the suggestion writes the list as one, up to 8 items.
    #[test]
    fn a_list_that_selects_columns_names_the_item_that_is_no_selection() {
        let each: crate::ir::Logic =
            crate::ir::Logic::from_value(&serde_json::json!({"each": ["base_type", ["double"]]}))
                .unwrap();
        let text = |fault: SelectListFault, instead: Option<&[SelectItem<'_>]>| {
            select_list_refusal(&fault, instead, &RSyntax).render(&RSyntax)
        };
        let number = SelectListFault::Item {
            at: 1,
            received: Received {
                length: Some(1),
                ..Received::of(Object::Number)
            },
        };
        assert_eq!(
            text(number, None),
            "`columns[[2]]` must be the name of one column or an each(), not a number. [not_select_item]\n    \
             Expected: the name of one column, or an each(), such as each(base_type = \"double\")\n    \
             Received: a number"
        );
        let two = SelectListFault::Item {
            at: 0,
            received: Received {
                length: Some(2),
                ..Received::of(Object::Text)
            },
        };
        assert!(text(two, None).starts_with(
            "`columns[[1]]` must be the name of one column or an each(), \
             not a character vector of length 2. [not_select_item]"
        ));
        let items = [SelectItem::Name("id"), SelectItem::Each(&each)];
        let apart = text(SelectListFault::TakenApart, Some(&items));
        assert!(
            apart.ends_with(
                "Suggestion: columns = list(\"id\", each(base_type = \"double\")) selects these columns"
            ),
            "{apart}"
        );
        let many = vec![SelectItem::Name("id"); 9];
        assert!(!text(SelectListFault::TakenApart, Some(&many)).contains("Suggestion"));
        let named = SelectListFault::Named {
            at: 0,
            name: "pid".into(),
            column: Some("id".into()),
        };
        let named = text(named, None);
        assert!(named.starts_with(
            "`columns` must be a list without names, not a list with the name `pid`."
        ));
        assert!(named.ends_with(
            "Suggestion: leave the name `pid` out of `columns`;\n              \
             r8rename(x, from = \"id\", to = \"pid\") gives the column `id` the name `pid`"
        ));
        // In r8's text, a list of several items stands in brackets.
        let r8 = |fault: &SelectListFault, instead: Option<&[SelectItem<'_>]>| {
            select_list_refusal(fault, instead, &R8Syntax).render(&R8Syntax)
        };
        let number = SelectListFault::Item {
            at: 1,
            received: Received {
                length: Some(1),
                ..Received::of(Object::Number)
            },
        };
        let item = r8(&number, Some(&items));
        assert!(
            item.starts_with("`columns` at position 2 must be the name of one column"),
            "{item}"
        );
        assert!(
            item.contains("or an each(), such as each(base_type = \"double\")"),
            "{item}"
        );
        assert!(
            item.ends_with(
                "Suggestion: columns = [id, each(base_type = \"double\")] selects these columns"
            ),
            "{item}"
        );
        let named = SelectListFault::Named {
            at: 0,
            name: "pid".into(),
            column: Some("id".into()),
        };
        let named = r8(&named, None);
        assert!(
            named.contains("rename(x, from = \"id\", to = \"pid\")"),
            "{named}"
        );
    }

    /// Each record of this module is an entry of the catalog of its kind.
    #[test]
    fn the_records_are_entries_of_the_catalog() {
        let s = &RSyntax;
        let r = || Received::of(Object::Other);
        let faults = [
            IndexFault::Na { at: 1 },
            IndexFault::NotWhole { value: 1.5, at: 1 },
            IndexFault::OutOfRange { value: 9.0, at: 1 },
            IndexFault::Absent { position: 9 },
            IndexFault::MixedSigns {
                positive: (1.0, 1),
                negative: (-1.0, 2),
            },
            IndexFault::Length { length: 2 },
            IndexFault::Repeated {
                name: "a".into(),
                at: 2,
            },
            IndexFault::Ambiguous {
                name: "a".into(),
                at: 1,
            },
            IndexFault::Unknown {
                name: "b".into(),
                at: 1,
            },
        ];
        let mut records: Vec<Diagnostic> = faults
            .into_iter()
            .map(|fault| {
                IndexRefusal {
                    argument: "i".into(),
                    part: Part::Row,
                    count: 3,
                    fault,
                    index: r(),
                    names: Vec::new(),
                    one: false,
                }
                .record(s)
            })
            .collect();
        let tables = [
            TableRefusal::BindType {
                k: 2,
                type_name: "a::B".into(),
                first: "a::A".into(),
                fit: None,
                received: r(),
            },
            TableRefusal::BindColumns {
                k: 2,
                first: vec!["a".into()],
                received: r(),
            },
            TableRefusal::BindColumn {
                k: 2,
                column: "a".into(),
                differs: Box::new(ColumnDiffers::Type(None, None)),
                sensitive: false,
                declared: false,
            },
            TableRefusal::BindFact {
                k: 2,
                column: "a".into(),
                fact: "unit".into(),
                first: None,
                found: Some("kg".into()),
            },
            TableRefusal::BindColumn {
                k: 2,
                column: "g".into(),
                differs: Box::new(ColumnDiffers::Levels {
                    first: ["low", "high"].map(|l| Some(l.into())).into(),
                    found: ["high", "low"].map(|l| Some(l.into())).into(),
                    ty: Some(FieldType::FactorOpen { ordered: true }),
                    missing: false,
                }),
                sensitive: false,
                declared: false,
            },
            TableRefusal::BindRows { rows: 9, limit: 3 },
            TableRefusal::ColumnNameInvalid {
                argument: "to".into(),
                name: String::new(),
                at: Some(1),
            },
            TableRefusal::DescendingNotInBy {
                name: "a".into(),
                by: vec!["b".into()],
                at: Some(1),
            },
            TableRefusal::FactsOfDeclared {
                column: "a".into(),
                type_name: "a::A".into(),
            },
            TableRefusal::KeyUnread {
                name: "a".into(),
                why: crate::rules::TableNotRead::RepeatedName("a".into()),
            },
            TableRefusal::UnitDiffers {
                column: "dose".into(),
                taking: Taking::Converted { declared: false },
                unit: "kg".into(),
                declared: "mg".into(),
                type_name: "a::A".into(),
            },
            TableRefusal::SensitiveUndeclared {
                column: "log_crp".into(),
                ty: Box::new(FieldType::Double(Default::default())),
                taking: Taking::Computed,
                type_name: "a::A".into(),
            },
            TableRefusal::UnitStated {
                column: "total".into(),
                unit: "kg".into(),
                stated: "g".into(),
            },
        ];
        records.extend(tables.iter().map(|t| Diagnostic::refusal(t, s)));
        for fault in [
            FactFault::UnitBlank,
            FactFault::DescriptionBlank,
            FactFault::SourceNameBlank,
            FactFault::OfItself,
        ] {
            records.push(Diagnostic::refusal(
                &TableRefusal::Fact {
                    column: "a".into(),
                    fault,
                },
                s,
            ));
        }
        records.push(Diagnostic::refusal(
            &ExpressionNoValue {
                name: None,
                groups: true,
                first: "1".into(),
                count: 1,
                cause: Undefined::NegativeRoot,
                no_rows: false,
                guarded: None,
            },
            s,
        ));
        records.push(expression_problems(&[(None, Vec::new())], s));
        records.push(Diagnostic::refusal(
            &ObjectAltered {
                object: Altered::Calc(None),
                why: String::new(),
                received: r(),
            },
            s,
        ));
        records.push(Diagnostic::refusal(
            &TooDeep {
                levels: 4,
                received: r(),
            },
            s,
        ));
        records.push(Internal { check: "x".into() }.record("y", s));
        let check = Check::CellsStored { column: "a".into() };
        records.push(Diagnostic::condition(&Internal::of(&check, s), s));
        for d in records {
            let e = super::super::catalog::record_entry(&d.code);
            assert!(
                e.is_some_and(|e| e.kind == d.kind),
                "the record `{}` of kind `{}`",
                d.code,
                d.kind.name()
            );
        }
    }

    #[test]
    fn an_index_past_the_rows_names_the_element() {
        let r = IndexRefusal {
            argument: "i".into(),
            part: Part::Row,
            count: 150,
            fault: IndexFault::OutOfRange {
                value: 151.0,
                at: 0,
            },
            index: Received::of(Object::Number),
            names: Vec::new(),
            one: false,
        };
        let d = Diagnostic::refusal(&r, &RSyntax);
        assert_eq!(
            d.render(&RSyntax),
            "`i` asks for row 151; the table has 150 rows. [index_out_of_range]\n    \
             Expected: whole positions from 1 to 150, or from -150 to -1\n    \
             Received: 151, at element 1"
        );
        // A host that counts from 0 writes the range and the element's
        // position from 0.
        let r = IndexRefusal {
            fault: IndexFault::OutOfRange {
                value: 150.0,
                at: 0,
            },
            ..r
        };
        let d = Diagnostic::refusal(&r, &crate::problem::Neutral);
        assert_eq!(
            d.render(&crate::problem::Neutral),
            "`i` asks for row 150; the table has 150 rows. [index_out_of_range]\n    \
             Expected: whole positions from 0 to 149, or from -150 to -1\n    \
             Received: 150, at element 0"
        );
        // One element has no position to state.
        let r = IndexRefusal {
            index: Received::elements(Object::Number, 1),
            ..r
        };
        let d = Diagnostic::refusal(&r, &crate::problem::Neutral);
        assert_eq!(d.received.and_then(|x| x.at), None);
    }

    /// A call of the core counts from 0 also in a host that counts from 1.
    #[test]
    fn a_position_of_a_call_of_the_core_counts_from_zero() {
        let render = |count, position, s: &dyn Syntax| {
            let r = IndexRefusal {
                argument: "rows".into(),
                part: Part::Row,
                count,
                fault: IndexFault::Absent { position },
                index: Received::of(Object::Number),
                names: Vec::new(),
                one: false,
            };
            Diagnostic::refusal(&r, s).render(s)
        };
        for s in [&RSyntax as &dyn Syntax, &crate::problem::Neutral] {
            assert_eq!(
                render(1500, 1500, s),
                "`rows` must hold positions from 0 to 1,499, not 1,500, since the table has \
                 1,500 rows. [index_out_of_range]\n    \
                 Expected: positions from 0 to 1,499\n    Received: 1500"
            );
            assert_eq!(
                render(1, 1, s),
                "`rows` must hold the position 0 alone, not 1, since the table has 1 row. \
                 [index_out_of_range]\n    Expected: the position 0 alone\n    Received: 1"
            );
            assert_eq!(
                render(0, 0, s),
                "`rows` must be empty, since the table has no rows. [index_out_of_range]\n    \
                 Expected: no position\n    Received: 0"
            );
        }
    }

    #[test]
    fn one_column_by_position_names_its_range() {
        let r = IndexRefusal {
            argument: "i".into(),
            part: Part::Column,
            count: 5,
            fault: IndexFault::OutOfRange { value: 6.0, at: 0 },
            index: Received::of(Object::Number),
            names: Vec::new(),
            one: true,
        };
        let d = Diagnostic::refusal(&r, &RSyntax);
        assert_eq!(
            d.render(&RSyntax),
            "`i` asks for column 6; the table has 5 columns. [index_out_of_range]\n    \
             Expected: the name of a column or its whole position from 1 to 5\n    \
             Received: 6"
        );
    }

    #[test]
    fn a_logical_index_with_missing_elements_is_a_condition_missing_in_rows() {
        let r = IndexRefusal {
            argument: "i".into(),
            part: Part::Row,
            count: 4,
            fault: IndexFault::ConditionMissing { rows: 2 },
            index: Received::of(Object::Logical),
            names: Vec::new(),
            one: false,
        };
        let d = r.record(&RSyntax);
        assert_eq!(
            d.render(&RSyntax),
            "The condition `i` is missing in 2 rows. [condition_missing]\n    \
             Expected: TRUE or FALSE in each row\n    \
             Received: a logical value\n  \
             Suggestion: index by which(i), which leaves out the rows where it is missing"
        );
        // The refusal itself words the relation's headline.
        let own = Diagnostic::refusal(&r, &RSyntax);
        assert_eq!(
            (own.code.as_str(), own.headline.as_str()),
            (d.code.as_str(), d.headline.as_str())
        );
    }

    #[test]
    fn a_column_asked_for_twice() {
        let r = IndexRefusal {
            argument: "columns".into(),
            part: Part::Column,
            count: 3,
            fault: IndexFault::Repeated {
                name: "age".into(),
                at: 2,
            },
            index: Received::of(Object::Text),
            names: Vec::new(),
            one: false,
        };
        let d = Diagnostic::refusal(&r, &RSyntax);
        assert_eq!(
            d.render(&RSyntax),
            "`columns` asks for column `age` twice. [index_repeated]\n    \
             Expected: each column once\n    \
             Received: the text \"age\", at element 3"
        );
    }

    #[test]
    fn a_column_whose_name_another_column_has() {
        let r = IndexRefusal {
            argument: "columns".into(),
            part: Part::Column,
            count: 3,
            fault: IndexFault::Ambiguous {
                name: "age".into(),
                at: 1,
            },
            index: Received::of(Object::Text),
            names: Vec::new(),
            one: false,
        };
        assert_eq!(
            Diagnostic::refusal(&r, &RSyntax).render(&RSyntax),
            "`columns` must name one column, and two columns of the table are named `age`. \
             [index_ambiguous]\n    \
             Expected: a name that one column of the table has\n    \
             Received: the text \"age\", at element 2\n  \
             Suggestion: r8clean_names(x) gives each column a name of its own, in snake case"
        );
    }

    #[test]
    fn an_expression_without_a_value_in_rows() {
        let r = ExpressionNoValue {
            name: Some("ratio".into()),
            groups: false,
            first: "3".into(),
            count: 5,
            cause: Undefined::DivisionByZero,
            no_rows: false,
            guarded: Some("if (n == 0L) NA else x / n".into()),
        };
        let d = Diagnostic::refusal(&r, &RSyntax);
        assert_eq!(
            d.render(&RSyntax),
            "`ratio` has no value in 5 rows. [expression_no_value]\n    \
             Expected: a value in every row\n    \
             Received: division of 0 by 0 in row 3, and in 4 other rows\n  \
             Suggestion: to give a missing value in place of division of 0 by 0, write `if (n == 0L) NA else x / n`"
        );
    }

    /// The first sentence names the function that was given `NaN` and where, and claims no
    /// cause of the other places.
    #[test]
    fn an_integer_of_nan_leads_with_its_cause() {
        let record = |name: Option<&str>, groups: bool, first: &str, count| {
            let r = ExpressionNoValue {
                name: name.map(String::from),
                groups,
                first: first.into(),
                count,
                cause: Undefined::IntegerOfNan,
                no_rows: false,
                guarded: None,
            };
            Diagnostic::refusal(&r, &R8Syntax).render(&R8Syntax)
        };
        assert_eq!(
            record(Some("whole"), false, "1", 7),
            "`whole` has no value in 7 rows: `as_integer()` was given NaN in row 1, the first of them. [expression_no_value]\n  \
             Suggestion: make NaN missing first, with `nan_to_missing()`"
        );
        for (name, groups, first, expected) in [
            (
                Some("m"),
                true,
                "sex = \"f\"",
                "`m` has no value in the group sex = \"f\", where",
            ),
            (
                None,
                false,
                "2",
                "The condition has no value in row 2, where",
            ),
        ] {
            let said = record(name, groups, first, 1);
            assert!(said.starts_with(expected), "{said}");
        }
    }

    /// The suggestions of a text that is no number, in the syntax of R and of r8, state
    /// calculations that compile.
    #[test]
    fn a_text_that_does_not_read_suggests_a_missing_value() {
        let record = |cause, s: &dyn Syntax| {
            let r = ExpressionNoValue {
                name: Some("crp".into()),
                groups: false,
                first: "3".into(),
                count: 5,
                cause,
                no_rows: false,
                guarded: None,
            };
            Diagnostic::refusal(&r, s).render(s)
        };
        assert_eq!(
            record(Undefined::NotNumber, &RSyntax),
            "`crp` has no value in 5 rows. [expression_no_value]\n    \
             Expected: a value in every row\n    \
             Received: a string that is not a number in row 3, and in 4 other rows\n  \
             Suggestion: to give a missing value for strings that you name, write `if (x %in% c(\"NA\", \"<0.3\")) NA else parse_double(x)`;\n              \
             to give a missing value for every string with other characters than a number, write `if (matches(x, \"^[-+0-9.eE ]+$\")) parse_double(x) else NA`"
        );
        assert_eq!(
            record(Undefined::NotDate, &RSyntax),
            "`crp` has no value in 5 rows. [expression_no_value]\n    \
             Expected: a value in every row\n    \
             Received: a string that does not read as a date in row 3, and in 4 other rows\n  \
             Suggestion: to read dates of another form than 2026-01-31, state the form, as in `parse_date(x, date_format = \"%d/%m/%Y\")`;\n              \
             to give a missing value for strings that you name, write `if (x %in% c(\"NA\", \"unknown\")) NA else parse_date(x)`;\n              \
             to give a missing value for every string of another form than 2026-01-31, write `if (matches(x, \"^[0-9]{4}-[0-9]{2}-[0-9]{2}$\")) parse_date(x) else NA`"
        );
        assert_eq!(
            record(Undefined::NotLogical, &RSyntax),
            "`crp` has no value in 5 rows. [expression_no_value]\n    \
             Expected: a value in every row\n    \
             Received: a string that does not read as true or false in row 3, and in 4 other rows\n  \
             Suggestion: to read other strings than `true` and `false`, state them, as in `parse_logical(x, true_strings = \"yes\", false_strings = \"no\")`;\n              \
             to give a missing value for strings that you name, write `if (x %in% c(\"NA\", \"unknown\")) NA else parse_logical(x)`"
        );
        for (cause, received, suggestion) in [
            (
                Undefined::NotDateTime,
                "a string that does not read as a date and a time",
                "to read dates without a time, write `parse_date(x)`;\n              \
                 to give a missing value for strings that you name, write `if x in [\"NA\", \"unknown\"] { missing } else { x }` in place of `x`",
            ),
            (
                Undefined::LacksOffset,
                "a date-time without an offset from UTC",
                "state the time zone of the clock times, as in `parse_instant(x, time_zone = \"Europe/Oslo\")`;\n              \
                 to read clock times without a zone, write `parse_civil_datetime(x)`",
            ),
            (
                Undefined::HasOffset,
                "a date-time with an offset from UTC",
                "to read the instant that the offset gives, write `parse_instant(x)`",
            ),
            (
                Undefined::RepeatedReading,
                "a clock time that occurs twice in the time zone",
                "write the offset in the text, as in \"2026-10-25 02:30+02:00\";\n              \
                 to read clock times without a zone, write `parse_civil_datetime(x)`",
            ),
        ] {
            assert_eq!(
                record(cause, &R8Syntax),
                format!(
                    "`crp` has no value in 5 rows. [expression_no_value]\n    \
                     Expected: a value in every row\n    \
                     Received: {received} in row 3, and in 4 other rows\n  \
                     Suggestion: {suggestion}"
                )
            );
        }
        assert_eq!(
            record(Undefined::EmptyText, &R8Syntax),
            "`crp` has no value in 5 rows. [expression_no_value]\n    \
             Expected: a value in every row\n    \
             Received: an empty string in row 3, and in 4 other rows\n  \
             Suggestion: to give a missing value for an empty string, write `if trim(x) == \"\" { missing } else { x }` in place of `x`"
        );
    }

    #[test]
    fn an_expression_without_a_value_over_no_rows_suggests_fill() {
        let r = ExpressionNoValue {
            name: Some("r".into()),
            groups: true,
            first: "id = 1".into(),
            count: 1,
            cause: Undefined::DivisionByZero,
            no_rows: true,
            guarded: None,
        };
        let d = Diagnostic::refusal(&r, &RSyntax);
        assert_eq!(
            d.render(&RSyntax),
            "`r` has no value over no rows. [expression_no_value]\n    \
             Expected: a value over no rows, for the cells that no row gives\n    \
             Received: division of 0 by 0 over no rows\n  \
             Suggestion: give `fill`, the value of the cells that no row gives, in place of the computation over no rows"
        );
    }

    /// One error is the first sentence, as a requirement, and its code is in the
    /// row of the record alone; of several, each is an item with its code.
    #[test]
    fn one_error_of_an_expression_is_the_first_sentence() {
        use crate::rules::{Among, Shape};
        let logical = || {
            let fault = Fault::wrong(Shape::Operand, "the rule", "must be", "a logical condition");
            RuleError::new("rule_not_logical", "", fault.found("a number"))
        };
        let unknown = || {
            let fault = Fault::unknown("agee", Among::Columns, ["sex"]);
            RuleError::new("rule_field", "/>/0/val", fault)
        };
        let d = expression_problems(&[(None, vec![logical()])], &RSyntax);
        assert_eq!(
            d.render(&RSyntax),
            "The rule must be a logical condition, not a number. [expression_problems]"
        );
        let d = expression_problems(&[(None, vec![unknown()])], &RSyntax);
        assert_eq!(d.headline, "The table has no column `agee`.");
        let row = &d.problems[0];
        assert_eq!((&*row.code, &*row.path), ("rule_field", "/>/0/val"));
        assert!(row.place.is_empty());
        let both = [("a", unknown()), ("b", logical())];
        let both = both.map(|(n, e)| (Some(n.to_string()), vec![e]));
        let d = expression_problems(&both, &RSyntax);
        assert_eq!(d.headline, "2 columns cannot be computed.");
        let codes: Vec<_> = d.problems.iter().map(|r| &*r.code).collect();
        assert_eq!(codes, ["rule_field", "rule_not_logical"]);
        assert_eq!(d.problems[1].place, [Segment::Field("b".into())]);
        assert!(d.detail.expect("items").contains("`a` [rule_field]"));
    }

    #[test]
    fn an_unknown_column_of_an_expression_suggests_the_nearest_and_val() {
        let fault = crate::rules::Fault::unknown(
            "wieght",
            crate::rules::Among::Columns,
            ["weight", "height"],
        );
        let e = RuleError::new("rule_field", "/var", fault);
        let d = expression_problems(&[(Some("bmi".into()), vec![e])], &RSyntax);
        assert_eq!(
            d.render(&RSyntax),
            "`bmi` cannot be computed: the table has no column `wieght`. [expression_problems]\n    \
             Expected: a column of the table: `weight`, `height`\n    \
             Received: `wieght`\n  \
             Suggestion: use `weight`, whose name is nearest;\n  \
             \x20           val(wieght) reads a variable of the caller named `wieght`"
        );
    }

    /// Each error of a computation is refused with its record, and an
    /// expression without a value gives the facts of its record.
    #[test]
    fn a_computation_that_computes_no_column_is_refused_by_its_error() {
        use crate::rules::RowError;
        use crate::rules::calc::{KeyError, NotComputed as N};
        let names = ["bmi".to_string(), "m".to_string()];
        let code = |e: N| match calc_refusal(e, &names, &RSyntax) {
            CalcRefusal::Record(d) => d.code,
            CalcRefusal::NoValue { .. } => "no_value".to_string(),
        };
        let fault = crate::rules::Fault::unknown("wt", crate::rules::Among::Columns, ["w"]);
        let errors = || vec![RuleError::new("rule_field", "/var", fault.clone())];
        assert_eq!(
            code(N::Rule {
                at: 0,
                errors: errors()
            }),
            "expression_problems"
        );
        assert_eq!(
            code(N::Entry {
                at: 2,
                errors: errors()
            }),
            "expression_problems"
        );
        let repeated = N::Key(KeyError::Repeated {
            name: "g".into(),
            at: 1,
        });
        assert_eq!(code(repeated), "index_repeated");
        let unknown = N::Key(KeyError::Unknown {
            name: "gg".into(),
            columns: vec!["g".into()],
        });
        assert_eq!(code(unknown), "unknown_column");
        let unread = N::Key(KeyError::Unread {
            name: "g".into(),
            why: crate::rules::TableNotRead::RepeatedName("g".into()),
        });
        assert_eq!(code(unread), "key_unread");
        let call = N::Call {
            at: 1,
            function: "demo::f".into(),
            group: 0,
            first_row: None,
            message: "failed".into(),
        };
        let CalcRefusal::Record(d) = calc_refusal(call, &names, &RSyntax) else {
            panic!("a failed call is a record");
        };
        assert_eq!(d.code, "internal");
        assert!(
            d.headline
                .contains("the call of `demo::f()` that computes `m`")
        );
        assert_eq!(
            code(N::Table(TableNotRead::RepeatedName("id".into()))),
            "internal"
        );
        let row = N::Row {
            at: 1,
            error: RowError {
                row: 7,
                count: 3,
                cause: Undefined::DivisionByZero,
            },
            first_row: Some(4),
            guarded: None,
        };
        assert_eq!(
            calc_refusal(row, &names, &RSyntax),
            CalcRefusal::NoValue {
                column: "m".into(),
                row: 4,
                count: 3,
                cause: Undefined::DivisionByZero,
                guarded: None,
            }
        );
    }

    #[test]
    fn an_internal_failure_names_its_check_in_the_hosts_syntax() {
        let d = Diagnostic::condition(
            &Internal::of(
                &Check::CellsStored {
                    column: "a b".into(),
                },
                &RSyntax,
            ),
            &RSyntax,
        );
        assert_eq!(
            d.render(&RSyntax),
            "R8 failed while checking the stored form of the cells written to the column \
             `a b`. [internal]\n  \
             Suggestion: report the error to R8's maintainers, with its code and its cause"
        );
        let d = Internal::record_of(&Check::ValueErrors, &RSyntax);
        assert_eq!(
            d.headline,
            "R8 failed while checking the problems of a value that its binding holds."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("the object read holds no problems of a value")
        );
        let d = Internal::record_of(&Check::RegistryOrder, &RSyntax);
        assert_eq!(
            d.headline,
            "R8 failed while checking the order of the registry's saved states."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some(
                "the registry's saved states are restored or released in the reverse order of \
                 their saves"
            )
        );
        let d = Internal::record_of(&Check::DeclarationCheck, &RSyntax);
        assert_eq!(
            d.headline,
            "R8 failed while checking a declaration before the registry holds it."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("the declaration's check failed; the registry is unchanged")
        );
        let name = "R8::Raven".to_string();
        let d = Internal::record_of(&Check::OwnDeclaration { name }, &RSyntax);
        assert_eq!(
            d.headline,
            "R8 failed while checking the declaration of `R8::Raven`."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some(
                "the core declares the types, the traits, and the functions of its namespace, and \
                 holds no such declaration of `R8::Raven`"
            )
        );
        let d = Internal::record_of(
            &Check::DocumentType {
                type_name: "geo::Point".into(),
            },
            &RSyntax,
        );
        assert_eq!(
            d.headline,
            "R8 failed while checking the type `geo::Point` of a value that the call decodes."
        );
        let d = Internal::record_of(&Check::ParquetFile { taken: true }, &RSyntax);
        assert_eq!(
            d.headline,
            "R8 failed while checking the Parquet file that `parquet_open()` opened for the read."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("a read or `parquet_close()` has taken the file")
        );
        let d = Internal::record_of(&Check::ParquetFile { taken: false }, &RSyntax);
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("the object given holds no file of `parquet_open()`")
        );
        assert_eq!(
            Internal::text_of(&Check::JumpProtection, &RSyntax),
            "R8 failed while checking the protection of a long walk against R's jumps. [internal]\n       Cause: the protection ran nothing, or a jump of R ended the walk and is not held\n  Suggestion: report the error to R8's maintainers, with its code and its cause"
        );
        let d = Internal::record_of(
            &Check::BodyArguments {
                function: "R8::select".into(),
                expected: 3,
                received: 2,
            },
            &RSyntax,
        );
        assert_eq!(
            d.headline,
            "R8 failed while checking the arguments of the body in Rust of `r8select()`."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("the body takes 3 arguments, and received 2")
        );
        let d = Internal::record_of(&Check::EachCall, &RSyntax);
        assert_eq!(
            d.headline,
            "R8 failed while checking the call that an `each()` value holds."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("the value holds no member `expr`")
        );
    }

    /// A table that does not read is the record `internal` of the check that
    /// failed, whose cause is the reason in the host's syntax: the reading of
    /// the table, or the operands of the evaluator of rows.
    #[test]
    fn a_table_that_does_not_read_is_the_record_of_its_check() {
        use crate::problem::Neutral;
        let repeated = TableNotRead::RepeatedName("id".into());
        assert_eq!(repeated.text(&RSyntax), "two columns are named `id`");
        assert_eq!(repeated.text(&Neutral), "two columns are named `id`");
        // A count above `u32::MAX`, which a `usize` of 64 bits holds.
        #[cfg(target_pointer_width = "64")]
        assert_eq!(
            TableNotRead::TooManyRowsToGroup(5_000_000_000).text(&Neutral),
            "rows are grouped in a table of at most 4,294,967,295; this one has 5,000,000,000"
        );
        let d = Internal::record_of(&Check::from(repeated), &RSyntax);
        assert_eq!(d.code, "internal");
        assert_eq!(
            d.headline,
            "R8 failed while checking the columns of the table."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("two columns are named `id`")
        );
        let fault = TableNotRead::Rows(RowsNotEvaluated::Internal(OperandFault::LogicalKind));
        assert_eq!(Check::from(fault), Check::Rows(OperandFault::LogicalKind));
        let d = Internal::record_of(&Check::Rows(OperandFault::LogicalKind), &RSyntax);
        assert_eq!(
            d.headline,
            "R8 failed while checking the rows of the table."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some(OperandFault::LogicalKind.text(&RSyntax).as_str())
        );
        // An operator in the fault is the syntax's spelling.
        assert_eq!(
            OperandFault::MemberOperand.text(&RSyntax),
            "the operand of `%in%` gives no cells"
        );
        assert_eq!(
            OperandFault::MemberOperand.text(&crate::problem::Neutral),
            "the operand of `in` gives no cells"
        );
        let d = Internal::record_of(&Check::PivotCells, &RSyntax);
        assert_eq!(
            d.headline,
            "R8 failed while checking the groups of the cells of the pivot."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("the pivot holds no aggregates")
        );
        let given = "fast".to_string();
        let d = Internal::record_of(&Check::MathLibrary { given }, &RSyntax);
        assert_eq!(
            d.headline,
            "R8 failed while checking the math library that the session sets."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("the name given, \"fast\", is neither \"platform\" nor \"portable\"")
        );
        let what = "R8 panicked while wrapping the state".to_string();
        let d = Internal::record_of(&Check::Service { what }, &RSyntax);
        assert_eq!(
            d.headline,
            "R8 failed while checking a service of its C interface."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("R8 panicked while wrapping the state")
        );
        let check = Check::Body {
            function: "R8::select".into(),
            message: "index out of bounds".into(),
        };
        let d = Internal::record_of(&check, &RSyntax);
        assert_eq!(
            d.headline,
            "R8 failed while checking the body in Rust of `r8select()`."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("index out of bounds")
        );
    }

    /// The fact, the unit, and the stated unit that a refusal received are
    /// string literals of the syntax that prints it, as its expected value's
    /// are.
    #[test]
    fn a_received_unit_or_fact_is_a_literal_of_each_syntax() {
        let unit = "c\u{7}m";
        let refusals = [
            TableRefusal::BindFact {
                k: 2,
                column: "a".into(),
                fact: "description".into(),
                first: None,
                found: Some(unit.into()),
            },
            TableRefusal::UnitDiffers {
                column: "dose".into(),
                taking: Taking::Converted { declared: false },
                unit: unit.into(),
                declared: "mg".into(),
                type_name: "a::A".into(),
            },
            TableRefusal::UnitStated {
                column: "total".into(),
                unit: "kg".into(),
                stated: unit.into(),
            },
        ];
        let text = |t: &TableRefusal, s: &dyn Syntax| t.received(s).text.unwrap();
        let r: Vec<String> = refusals.iter().map(|t| text(t, &RSyntax)).collect();
        let n: Vec<String> = refusals
            .iter()
            .map(|t| text(t, &crate::problem::Neutral))
            .collect();
        assert_eq!(
            r,
            [
                "the description \"c\\am\"",
                "a column in \"c\\am\"",
                "the unit \"c\\am\""
            ]
        );
        assert_eq!(
            n,
            [
                "the description \"c\\u0007m\"",
                "a column in \"c\\u0007m\"",
                "the unit \"c\\u0007m\""
            ]
        );
    }
}
