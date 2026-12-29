//! The values a failed rule reads, for its violation's message: the rule is
//! evaluated again, only after it failed, so a value that passes costs
//! nothing. Values are bounded: a vector, a matrix, or a table shows its
//! length or its dimensions, a string is cut, and a field declared
//! `sensitive` is withheld.

use super::compile::{ArgValue, Expr, Op, Root, Step};
use super::eval::{ColumnType, Env, Scalar, Val, scalar_eq, sequence};
use super::ty::{Members, VariantFields, members};
use super::{CompiledRule, TypeLookup};
use crate::access::{Access, absent_at};
use crate::ir::logic::RESULT;
use crate::ir::{ColumnDef, FieldDef, FieldType, Logic, Operator, RuleDef, TypeDef};
use crate::message::{group_digits, pluralize};
use crate::metadata::ColumnKind;
use crate::problem::{Position, Syntax};

/// The number of characters of a string that a diagnosis shows.
pub const SHOWN_CHARS: usize = 40;

/// A value a failed rule read, as a diagnosis shows it.
#[derive(Debug, Clone, PartialEq)]
pub enum Shown {
    /// A number, in its shortest decimal form that reads back exactly.
    Number(String),
    /// A position, from 0, which each host writes in its convention
    /// (`Syntax::base()`).
    Position(i64),
    /// A logical.
    Bool(bool),
    /// A string, cut at [`SHOWN_CHARS`] characters; `cut` marks a cut
    /// string.
    String {
        /// The characters shown.
        text: String,
        /// The string has more characters.
        cut: bool,
    },
    /// A date, `YYYY-MM-DD`.
    Date(String),
    /// A date-time, RFC 3339 in UTC.
    DateTime(String),
    /// A date-time, by its zone: a name of the IANA database, or `None` for
    /// an unset zone. The zone required is [`crate::problem::Problem::Zone`].
    Zone(Option<String>),
    /// Date-times in two zones, each a name or `None` for an unset zone, in
    /// the order found. The requirement is [`crate::problem::Problem::OneZone`].
    /// Boxed, so that a `Shown` stays the size of a string and a flag.
    Zones(Box<[Option<String>; 2]>),
    /// A column in the unit given. The unit required is
    /// [`crate::problem::Problem::Unit`].
    Unit(String),
    /// A vector or a factor: its length.
    Length(u64),
    /// A matrix, an array, or a table: its dimensions (a table's rows and
    /// columns).
    Dim(Vec<u64>),
    /// A field declared `sensitive`.
    Sensitive,
    /// An absent field.
    Absent,
    /// A missing element, such as R's `NA`.
    Missing,
    /// A value of another kind than required, described: "a string".
    Kind(String),
    /// Values of one kind of column where another is required, such as a vector:
    /// the kind, and its words as the host names it, "a numeric vector". Boxed,
    /// as [`Shown::Zones`] is.
    Values(Box<(ColumnKind, String)>),
    /// A value described by a text that quotes its content, such as the one-line
    /// text of an R8 value, and the description without the content, which stands
    /// in its place where values are hidden: "a value of `demo::P`". Boxed, as
    /// [`Shown::Zones`] is.
    Content(Box<[String; 2]>),
    /// The type of a table's column, and whether the column is `sensitive`:
    /// each syntax writes it by [`crate::ir::notation::column_notation()`],
    /// with a factor's levels by their number where the column is `sensitive`
    /// or values are hidden.
    ColumnType(Box<(FieldType, bool)>),
    /// A list whose name at this position, from 0, is missing, such as R's
    /// `NA`, which no name of a map can be.
    MissingName(i64),
    /// An integer too large for a message to write its digits, by the number
    /// of bits of its magnitude, as Python's `int.bit_length()` gives it.
    BitLength(u64),
    /// A host's object by the name of its class, such as Python's `int`,
    /// which every syntax writes with its article: "an `int`".
    Class(String),
    /// An array of cells that R8 does not hold, by the name of its class and that of its
    /// cells' type, such as Python's `ndarray` of `datetime64[ns]`. Boxed, as
    /// [`Shown::Zones`] is.
    Cells(Box<[String; 2]>),
    /// A struct, an enum, a map, or another value a diagnosis does not show.
    Other,
}

impl Shown {
    /// `(kind, words) -> Shown`: values of the kind `kind`, which the host names
    /// `words` ([`Shown::Values`]).
    pub fn values(kind: ColumnKind, words: impl Into<String>) -> Shown {
        Shown::Values(Box::new((kind, words.into())))
    }

    /// `(text, kind) -> Shown`: a value described by `text`, which quotes its
    /// content, and by `kind`, which does not ([`Shown::Content`]).
    pub fn content(text: String, kind: impl Into<String>) -> Shown {
        Shown::Content(Box::new([text, kind.into()]))
    }

    /// Whether the value found describes a value as a whole, by its kind,
    /// its length or dimensions, its zones, its unit, or a missing name,
    /// which a report of a column writes after "found"; `false` for an element
    /// shown by its value and for an absent, missing, or withheld value. Every
    /// variant is listed, so that a new one states its answer.
    pub fn is_description(&self) -> bool {
        match self {
            Shown::Kind(_)
            | Shown::Values(_)
            | Shown::Content(_)
            | Shown::ColumnType(_)
            | Shown::Length(_)
            | Shown::Dim(_)
            | Shown::Zone(_)
            | Shown::Zones(_)
            | Shown::Unit(_)
            | Shown::MissingName(_)
            | Shown::BitLength(_)
            | Shown::Class(_)
            | Shown::Cells(_) => true,
            Shown::Number(_)
            | Shown::Position(_)
            | Shown::Bool(_)
            | Shown::String { .. }
            | Shown::Date(_)
            | Shown::DateTime(_)
            | Shown::Sensitive
            | Shown::Absent
            | Shown::Missing
            | Shown::Other => false,
        }
    }

    /// `Shown -> noun`: the kind of a value that a message shows by its
    /// content, such as "a number"; `None` for another description, an absence, and a
    /// withheld value, which a message states where values are hidden
    /// ([`crate::problem::ValuesHidden`]). Every variant is listed, so that a
    /// new one states its answer.
    pub fn content_noun(&self) -> Option<&str> {
        match self {
            Shown::Number(_) => Some("a number"),
            Shown::Position(_) => Some("a position"),
            Shown::Bool(_) => Some("a logical"),
            Shown::String { .. } => Some("a string"),
            Shown::Date(_) => Some("a date"),
            Shown::DateTime(_) => Some("a date-time"),
            Shown::Content(x) => Some(&x[1]),
            Shown::Zone(_)
            | Shown::Zones(_)
            | Shown::Unit(_)
            | Shown::ColumnType(_)
            | Shown::Length(_)
            | Shown::Dim(_)
            | Shown::Sensitive
            | Shown::Absent
            | Shown::Missing
            | Shown::Kind(_)
            | Shown::Values(_)
            | Shown::MissingName(_)
            | Shown::BitLength(_)
            | Shown::Class(_)
            | Shown::Cells(_)
            | Shown::Other => None,
        }
    }

    /// `Shown -> text`: the phrase of a value that the neutral syntax and
    /// every other syntax write alike: the integer of `bits` bits, "an
    /// integer of 16,610 bits", its digits grouped, and a host's class with
    /// its article, "an `int`", alone or with the type of its cells; `None` for another
    /// value.
    pub fn neutral_phrase(&self) -> Option<String> {
        match self {
            Shown::BitLength(bits) => Some(format!(
                "an integer of {} bits",
                crate::message::group_digits(*bits)
            )),
            Shown::Class(name) => Some(format!(
                "{} `{name}`",
                crate::diagnostic::conversions::indefinite_article(name)
            )),
            Shown::Cells(x) => Some(format!(
                "{} `{}` of `{}`",
                crate::diagnostic::conversions::indefinite_article(&x[0]),
                x[0],
                x[1]
            )),
            _ => None,
        }
    }

    /// A number, in its shortest decimal form that reads back exactly, and
    /// `NaN`, `Inf`, and `-Inf` for the values that are not finite.
    pub fn number(x: f64) -> Shown {
        Shown::Number(if x.is_nan() {
            "NaN".to_string()
        } else if x.is_infinite() {
            (if x > 0.0 { "Inf" } else { "-Inf" }).to_string()
        } else {
            crate::emit::number_text(x)
        })
    }

    /// A string, cut at [`SHOWN_CHARS`] characters.
    pub fn string(t: &str) -> Shown {
        let mut chars = t.chars();
        let text: String = chars.by_ref().take(SHOWN_CHARS).collect();
        Shown::String {
            text,
            cut: chars.next().is_some(),
        }
    }
}

/// Where two vectors that a rule compares by `==` first differ.
#[derive(Debug, Clone, PartialEq)]
pub struct Difference {
    /// The position of the element, from 0.
    pub at: u64,
    /// The name of the column there, of the first table that has one, where the
    /// vectors are the types of two tables' columns.
    pub column: Option<Box<str>>,
    /// The element of each vector there, in the order of the comparison; `None`
    /// for a vector that ends before it.
    pub elements: [Option<Shown>; 2],
    /// The number of elements of each vector.
    pub lengths: [u64; 2],
}

impl Difference {
    /// `(self, invariant, syntax) -> phrase`: `` "r2" at position 1, where `b`
    /// has "r1" ``, the element of the first vector, then the one of the second,
    /// which is named by the field that it reads; `` factor {"u"} at column 2,
    /// `arm`, where `y` has factor {"v"} `` for the types of two tables' columns;
    /// and the two sizes, `` 3 elements, where `b` has 2 ``, where one vector ends
    /// before the first difference, so that a position names an element of both.
    ///
    /// Where one of the two elements is `sensitive` or the syntax hides it, the
    /// phrase holds neither, since each tells of the other: `` position 1
    /// differs from `b` ``. The size of a `sensitive` vector is withheld with
    /// its elements: `` the length differs from `b` ``.
    pub fn text(&self, invariant: Option<&Logic>, s: &dyn Syntax) -> String {
        let of = |i| Some(super::text::text_in(side(invariant?, i)?, s));
        let other = of(1).map_or_else(
            || "the other".to_string(),
            |x| crate::message::in_backticks(&x),
        );
        let sensitive = (self.elements.iter().flatten()).any(|x| *x == Shown::Sensitive);
        let [Some(a), Some(b)] = &self.elements else {
            if sensitive {
                return format!("the length differs from {other}");
            }
            let [n, m] = self.lengths;
            let n = match self.column {
                Some(_) => pluralize(n, "column", "columns"),
                None => pluralize(n, "element", "elements"),
            };
            return format!("{n}, where {other} has {}", group_digits(m));
        };
        let n = Position(self.at).text(s);
        let hidden = sensitive || s.hides(a) || s.hides(b);
        let at = match &self.column {
            Some(name) => format!("column {n}, {},", s.name(name)),
            None if hidden => format!("position {n}"),
            None => format!("position {n},"),
        };
        if hidden {
            return format!("{at} differs from {other}");
        }
        format!("{} at {at} where {other} has {}", s.shown(a), s.shown(b))
    }
}

/// `(invariant, operand) -> expression`: what names the operand `i` of the
/// comparison `invariant` in a message: the field that it reads, `counts` for
/// `rownames(counts)`, where the other operand reads another field, and the
/// operand as the rule writes it otherwise, `sort(x)`, or `colnames(m)` in
/// `rownames(m) == colnames(m)`.
fn side(invariant: &Logic, i: usize) -> Option<&Logic> {
    fn field(x: &Logic) -> &Logic {
        match x {
            Logic::Call { op, args }
                if matches!(
                    op,
                    Operator::Rownames
                        | Operator::Colnames
                        | Operator::ColumnTypes
                        | Operator::Levels
                ) && matches!(&args[..], [Logic::Path(_)]) =>
            {
                &args[0]
            }
            _ => x,
        }
    }
    let (x, other) = (invariant.at(&[i])?, invariant.at(&[1 - i])?);
    Some(match field(x) {
        f if f == field(other) => x,
        f => f,
    })
}

/// The values a failed rule read, with the rule's expressions.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct Diagnosis {
    /// The rule's invariant, as declared, for a host to render.
    pub invariant: Option<crate::ir::Logic>,
    /// The rule's `when` condition, as declared.
    pub when: Option<crate::ir::Logic>,
    /// Each field the rule reads, as its path of field names, with its
    /// value, in the order the rule first reads them.
    pub fields: Vec<(Vec<crate::problem::Segment>, Shown)>,
    /// Each computed operand of the comparison the rule tests, such as
    /// `sum(p)` in `sum(p) <= 1`, as its positions in the rule's invariant
    /// ([`crate::ir::Logic::at`], `[0]`), with its value.
    pub operands: Vec<(Vec<usize>, Shown)>,
    /// The first difference of the two vectors that the rule compares by `==`.
    pub difference: Option<Difference>,
    /// The element `.x` of an `all()` that fails, for a violation at an
    /// element.
    pub element: Option<Shown>,
    /// The element that fails within that one, where the condition of the `all()`
    /// is itself a test of each element of a vector.
    pub inner: Option<Box<Inner>>,
    /// Each part of a guarantee that reads arguments alone, with the value kept
    /// from the call's entry; empty for a rule of a value.
    pub kept: Vec<(crate::ir::Logic, Shown)>,
    /// The part of a guarantee without an answer that has no value, and what it
    /// is: a missing value or a null.
    pub missing: Option<Box<(crate::ir::Logic, Shown)>>,
    /// The rule reads a `sensitive` field or column, or a value within one, so
    /// that an error of its evaluation withholds the values that it found.
    pub reads_sensitive: bool,
}

impl Diagnosis {
    /// Withholds every value that the rule read ([`Shown::Sensitive`]), for a
    /// rule of a value within a `sensitive` field; the rule's expressions stay.
    pub fn withhold(&mut self) {
        let fields = self.fields.iter_mut().map(|(_, x)| x);
        let operands = self.operands.iter_mut().map(|(_, x)| x);
        let compared = (self.difference.iter_mut()).flat_map(|d| d.elements.iter_mut().flatten());
        let kept = self.kept.iter_mut().map(|(_, x)| x);
        for x in (fields.chain(operands).chain(compared).chain(kept)).chain(&mut self.element) {
            *x = Shown::Sensitive;
        }
        if let Some(x) = &mut self.inner {
            x.withhold();
        }
        self.reads_sensitive = true;
    }
}

impl Diagnosis {
    /// `(self, syntax) -> line`: the failing element by its name in the rule,
    /// `.x = -1`; `None` where the syntax hides it, and where no quantifier fails.
    pub fn element_text(&self, s: &dyn Syntax) -> Option<String> {
        let names = self
            .invariant
            .as_ref()
            .map(|x| super::text::element_names(x, s));
        let name = names
            .as_ref()
            .and_then(|n| n.first())
            .map_or(".x", String::as_str);
        crate::report::field_text(name, self.element.as_ref()?, s)
    }
}

/// The place of an element of a vector that a rule reads.
#[derive(Debug, Clone, PartialEq)]
pub struct Place {
    /// For a vector below the element of a quantifier around its test, the count of
    /// the quantifiers between the two.
    pub element: Option<u8>,
    /// The path below that element, or from the value that the rule belongs to.
    pub path: Vec<crate::problem::Segment>,
}

/// The first element that fails the test of each element of a vector, within the
/// failing element `.x` of an `all()`: `train[2]` of
/// `all(folds, disjoint(.x$train, .x$test))`.
#[derive(Debug, Clone, PartialEq)]
pub struct Inner {
    /// The place of the element in the rule's terms, `.x$train[2]`; where the
    /// tests are more than two deep, one place for each, from the outermost.
    pub places: Vec<Place>,
    /// The element.
    pub value: Shown,
    /// The test, as its positions in the rule's invariant ([`Logic::at`]).
    pub test: Vec<usize>,
    /// The bound of an `in_bounds()`.
    pub bound: Option<Shown>,
}

impl Inner {
    fn withhold(&mut self) {
        self.value = Shown::Sensitive;
        if let Some(x) = &mut self.bound {
            *x = Shown::Sensitive;
        }
    }

    /// `(self, invariant, syntax) -> phrase`: `` "a" at `.x$train[2]`, which is also in
    /// `.x$test` ``, `` 3 at `.x$rows[2]`, where `.x$size` is 2 ``, or the value and
    /// its place alone; `None` where the syntax hides the values.
    pub fn text(&self, invariant: Option<&Logic>, s: &dyn Syntax) -> Option<String> {
        // The element of the condition that each vector's test stands in, or of one
        // around it, by the name that the rule gives it.
        let names = invariant
            .map(|x| super::text::element_names(x, s))
            .unwrap_or_default();
        let shown = |(i, p): (usize, &Place)| {
            let mut path = p.path.clone();
            if let Some(depth) = p.element {
                let name = i.checked_sub(usize::from(depth)).and_then(|i| names.get(i));
                let name = name.map_or(".x", String::as_str).to_string();
                path.insert(0, crate::problem::Segment::Field(name));
            }
            format!("`{}`", s.path(&path).trim_matches('`'))
        };
        let places: Vec<String> = self.places.iter().enumerate().rev().map(shown).collect();
        self.described(&format!(" at {}", places.join(" of ")), invariant, s)
    }

    /// `(self, element) -> path`: the place of the element in the value that holds
    /// `element`, the failing element `.x` of the `all()`: `folds[[2]]$train[1]`.
    /// `None` where a test reads a vector outside the elements.
    pub(crate) fn path_in(
        &self,
        element: &[crate::problem::Segment],
    ) -> Option<Vec<crate::problem::Segment>> {
        // The place of the element of each quantifier, the outermost first.
        let mut elements = vec![element.to_vec()];
        for place in &self.places {
            let of = elements.iter().rev().nth(usize::from(place.element?))?;
            elements.push([of, &place.path[..]].concat());
        }
        elements.pop()
    }

    /// [`Inner::text`] with `at` after the value, empty where a message names
    /// the place elsewhere.
    pub(crate) fn described(
        &self,
        at: &str,
        invariant: Option<&Logic>,
        s: &dyn Syntax,
    ) -> Option<String> {
        let hidden = |x: &Shown| *x == Shown::Sensitive || s.hides(x);
        if hidden(&self.value) {
            return None;
        }
        let mut out = format!("{}{at}", s.shown(&self.value));
        if let Some(Logic::Call { op, args }) = invariant.and_then(|x| x.at(&self.test))
            && let [_, with] = &**args
        {
            let with = crate::message::in_backticks(&super::text::text_in(with, s));
            match (op, &self.bound) {
                (Operator::Disjoint, _) => out.push_str(&format!(", which is also in {with}")),
                (Operator::InBounds, Some(n)) if !hidden(n) => {
                    out.push_str(&format!(", where {with} is {}", s.shown(n)));
                }
                _ => {}
            }
        }
        Some(out)
    }
}

/// The first element that fails the condition `e`, at the positions `test` of the
/// rule's invariant, of an `all()` in `env`, the environment of its failing element: where the condition
/// is itself an `all()`, `disjoint()`, or `in_bounds()` over a vector that a path
/// reads; `None` for another condition.
fn inner_of<'a, A: Access<'a>>(env: &Env<'_, A>, e: &Expr, test: &[usize]) -> Option<Inner> {
    let Expr::Quantifier {
        all: true,
        collection,
        kind,
        condition,
        ..
    } = e
    else {
        return None;
    };
    let (element, base) = match path_of(collection)? {
        (Root::Element(depth), steps) => (Some(depth), steps.to_vec()),
        (root, steps) => (None, rooted(root, steps, &[])?),
    };
    let base = super::var_segments(&base)?;
    let mut found = None;
    let items = env.eval(collection).ok()?.ok()?;
    let _ = env.each_element(items, *kind, &mut |suffix, el| {
        let env = env.at(el.clone());
        let holds = env.eval(condition)?.map(|v| env.scalar(v));
        if !matches!(holds, Ok(Ok(Scalar::Bool(false)))) {
            return Ok(true);
        }
        let mut inner =
            inner_of(&env, condition, &[test, &[1]].concat()).unwrap_or_else(|| Inner {
                places: Vec::new(),
                value: shown_val(&env, el.into()),
                test: test.to_vec(),
                bound: match &**condition {
                    Expr::Op(Op::InBounds, xs) => Some(shown_part(&env, &xs[1])),
                    _ => None,
                },
            });
        let mut place = base.clone();
        place.extend(suffix.segments());
        inner.places.insert(
            0,
            Place {
                element,
                path: place,
            },
        );
        found = Some(inner);
        Ok(false)
    });
    found
}

// A rule's numbers are finite, so equality of diagnoses is reflexive.
impl Eq for Diagnosis {}

/// Whether `op` is a comparison, whose computed operands a diagnosis shows.
pub(super) fn is_comparison(op: Op) -> bool {
    matches!(op, Op::Eq | Op::Ne | Op::Lt | Op::Le | Op::Gt | Op::Ge)
}

/// What an expression reads: a path from the root of the rule's value, a cell of
/// the row by its place among those that the rule reads, or a value whose
/// path from that root is not known, which every test takes for a sensitive one.
pub(super) enum ValueRead<'e> {
    Path(&'e [Step]),
    Cell(usize),
    Unknown,
    /// An element of a quantifier around the expression whose collection is not
    /// given, by the count of the quantifiers between the two.
    Element(u8),
}

/// The path of the collection of a quantifier, `None` for a computed one.
pub(super) type Collected = Option<Vec<Step>>;

/// `(root, steps, element) -> path`: the path from the root of the rule's value,
/// where `elements` holds the path of the collection of each quantifier around the
/// expression, the nearest last, `None` where it is not known. The function's value is the member `.result`, a field of the scope
/// of a function's guarantees.
pub(super) fn rooted(root: Root, steps: &[Step], elements: &[Collected]) -> Option<Vec<Step>> {
    match root {
        Root::Data => Some(steps.to_vec()),
        Root::Element(depth) => {
            let at = elements.iter().rev().nth(usize::from(depth))?.as_ref()?;
            Some([at, steps].concat())
        }
        Root::Result => Some([&[Step::Field(RESULT.to_string(), None)], steps].concat()),
    }
}

/// The root and the steps of a path, an argument's kept from a call's entry
/// included; `None` for a computed expression.
fn path_of(e: &Expr) -> Option<(Root, &[Step])> {
    match e {
        Expr::Var { root, steps } => Some((*root, steps)),
        Expr::Kept { part, .. } => path_of(part),
        _ => None,
    }
}

/// `(expression, elements, test) -> bool`: whether `test` holds of any value that
/// the expression reads, within its aggregates, calls, and quantifiers too,
/// whose element is read at the path of its collection; `elements` holds those of
/// the quantifiers around the expression, the nearest last. Every variant is
/// listed, so that a new one states what it reads.
pub(super) fn reads_any(
    e: &Expr,
    elements: &[Collected],
    test: &dyn Fn(ValueRead) -> bool,
) -> bool {
    let of = |x: &Expr| reads_any(x, elements, test);
    let any = |xs: &[Expr]| xs.iter().any(of);
    match e {
        Expr::Lit(_) => false,
        Expr::Var { root, steps } => match (rooted(*root, steps, elements), root) {
            (Some(path), _) => test(ValueRead::Path(&path)),
            (None, Root::Element(depth)) if usize::from(*depth) >= elements.len() => {
                test(ValueRead::Element(depth - elements.len() as u8))
            }
            (None, _) => test(ValueRead::Unknown),
        },
        Expr::Cell(k) => test(ValueRead::Cell(*k)),
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) | Expr::Op(_, xs) => any(xs),
        Expr::Aggregate { operands, .. } => any(operands),
        Expr::Call { args, .. } => args.iter().any(|a| match &a.value {
            ArgValue::Cells { expr, .. } => of(expr),
            ArgValue::Constant(_) | ArgValue::Default(_) | ArgValue::Decided => false,
        }),
        Expr::IsNull(x) | Expr::IsNa(x) | Expr::IsNan(x) => of(x),
        Expr::IsVariant { value, .. } | Expr::Levels { value, .. } => of(value),
        Expr::Kept { part, .. } => of(part),
        Expr::Quantifier {
            collection,
            condition,
            ..
        } => {
            let items = path_of(collection).and_then(|(root, steps)| rooted(root, steps, elements));
            of(collection) || reads_any(condition, &[elements, &[items]].concat(), test)
        }
    }
}

/// The nearest quantifier around `e` whose element `e` reads, by the count of the
/// quantifiers between the two; `None` where `e` reads the elements of its own alone.
pub(super) fn nearest_element(e: &Expr) -> Option<u8> {
    let nearest = std::cell::Cell::new(None::<u8>);
    reads_any(e, &[], &|r| {
        if let ValueRead::Element(depth) = r {
            nearest.set(Some(nearest.get().map_or(depth, |n| n.min(depth))));
        }
        nearest.get() == Some(0)
    });
    nearest.get()
}

/// Whether an expression over a value whose fields are `scope` reads a value
/// that is, or that may be, [`sensitive`]; `elements` as [`reads_any`] takes them.
pub(super) fn reads_sensitive(
    e: &Expr,
    elements: &[Collected],
    scope: &[FieldDef],
    lookup: &dyn TypeLookup,
) -> bool {
    reads_any(e, elements, &|r| match r {
        ValueRead::Path(p) => sensitive(scope, lookup, p),
        ValueRead::Cell(_) | ValueRead::Unknown | ValueRead::Element(_) => true,
    })
}

/// The paths of the fields an expression reads, in order, each once, with the
/// paths of the function's value that a guarantee reads; the element `.x` of a
/// quantifier, a key of an ordered map, and the kept parts of a guarantee are
/// skipped.
fn field_paths(e: &Expr, out: &mut Vec<(Root, Vec<Step>)>) {
    match e {
        Expr::Var {
            root: root @ (Root::Data | Root::Result),
            steps,
        } => {
            if (*root == Root::Data && steps.is_empty())
                || steps.iter().any(|s| matches!(s, Step::OrderedKey(_)))
            {
                return;
            }
            if !out.iter().any(|(r, s)| r == root && s == steps) {
                out.push((*root, steps.clone()));
            }
        }
        Expr::Var { .. }
        | Expr::Kept { .. }
        | Expr::Lit(_)
        | Expr::Cell(_)
        | Expr::Aggregate { .. }
        | Expr::Call { .. } => {}
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) | Expr::Op(_, xs) => {
            xs.iter().for_each(|x| field_paths(x, out));
        }
        Expr::IsNull(x) | Expr::IsNa(x) | Expr::IsNan(x) => field_paths(x, out),
        Expr::IsVariant { value, .. } | Expr::Levels { value, .. } => field_paths(value, out),
        Expr::Quantifier {
            collection,
            condition,
            ..
        } => {
            field_paths(collection, out);
            field_paths(condition, out);
        }
    }
}

/// Whether the field at `path` is declared `sensitive`, or lies within one; an
/// element of a vector or a map is read at the path of its collection. A path
/// through a value whose declaration does not tell its fields is sensitive.
fn sensitive(scope: &[FieldDef], lookup: &dyn TypeLookup, path: &[Step]) -> bool {
    let mut at: Option<Vec<&FieldDef>> = None;
    for step in path {
        let seg = match step {
            Step::Field(k, _) | Step::Column(k) => k.as_str(),
            // A map's value is the map's field's own.
            Step::Key(_) | Step::OrderedKey(_) => continue,
        };
        let next = match &at {
            None => named(scope, seg),
            Some(fields) => fields
                .iter()
                .map(|f| fields_within(&f.ty, lookup, seg))
                .collect::<Option<Vec<_>>>()
                .map(|found| found.concat()),
        };
        match next {
            Some(fields) if !fields.iter().any(|f| f.sensitive) => at = Some(fields),
            _ => return true,
        }
    }
    false
}

/// The field of `fields` of the name `seg`; `None` where there is none.
fn named<'a>(
    fields: impl IntoIterator<Item = &'a FieldDef>,
    seg: &str,
) -> Option<Vec<&'a FieldDef>> {
    let f = fields.into_iter().find(|f| f.name.as_str() == seg)?;
    Some(vec![f])
}

/// `(type, lookup, name) -> fields`: the declarations of the member `seg` of a
/// value of the type, one for each variant of an enum that has it, and none
/// where nothing declares it, as in a semi-structured value and in an extra
/// column of a table. `None` where the type does not tell: a `dyn()`, a
/// `subtype()`, whose child may mark a field that it inherits, a value of a class
/// of the host, and a type that the lookup does not hold.
fn fields_within<'a>(
    ty: &'a FieldType,
    lookup: &'a dyn TypeLookup,
    seg: &str,
) -> Option<Vec<&'a FieldDef>> {
    let column =
        |columns: &'a [ColumnDef]| named(columns.iter().map(|c| &c.field), seg).unwrap_or_default();
    match ty {
        FieldType::Option { inner: x }
        | FieldType::Vec { element: x, .. }
        | FieldType::BtreeMap { value: x, .. }
        | FieldType::IndexMap { value: x, .. } => fields_within(x, lookup, seg),
        FieldType::Table { columns, .. } => Some(column(columns)),
        FieldType::TableOf { of } => match members(lookup, of)? {
            Members::Struct(fields) => Some(named(fields, seg).unwrap_or_default()),
            Members::Enum { .. } => None,
        },
        FieldType::Named { name } => {
            if let TypeDef::Table(t) = lookup.find(name)? {
                return Some(column(&t.columns));
            }
            match members(lookup, name)? {
                Members::Struct(fields) => named(fields, seg),
                Members::Enum { variants, .. } => {
                    let mut found = Vec::new();
                    for (_, v) in variants {
                        match v {
                            VariantFields::None => {}
                            VariantFields::Fields(x) | VariantFields::Wrapped(Some(x)) => {
                                found.extend(named(x, seg).unwrap_or_default());
                            }
                            VariantFields::Wrapped(None) => return None,
                        }
                    }
                    Some(found)
                }
            }
        }
        FieldType::Dyn { .. } | FieldType::Subtype { .. } | FieldType::HostClass { .. } => None,
        _ => Some(Vec::new()),
    }
}

pub(super) fn shown_scalar(s: Scalar) -> Shown {
    match s {
        Scalar::Null => Shown::Absent,
        Scalar::Bool(b) => Shown::Bool(b),
        Scalar::Num(x) => Shown::number(x),
        Scalar::Str(t) => Shown::string(&t),
        Scalar::Date(d) => Shown::Date(crate::canonical::date_text(d)),
        Scalar::DateTime(m) => Shown::DateTime(crate::canonical::datetime_text(m)),
        Scalar::Civil(m) => Shown::DateTime(crate::canonical::civil_datetime_text(m)),
        Scalar::Array(xs) => Shown::Length(xs.len() as u64),
        Scalar::Types(xs) => Shown::Length(xs.len() as u64),
        Scalar::Other(t) => Shown::Kind(t.describe()),
        Scalar::Sought(_)
        | Scalar::Rewrite(_)
        | Scalar::DateFormat(_)
        | Scalar::LogicalStrings(_)
        | Scalar::Zone(_) => Shown::Other,
    }
}

/// A value as a diagnosis shows it, read in place: a vector, a matrix, or
/// a table by its size alone.
fn shown_val<'l, 'a, A: Access<'a>>(env: &Env<'l, A>, v: Val<'l, A>) -> Shown {
    let Val::R(a, Some(ft)) = v else {
        return env.scalar(v).map_or(Shown::Other, shown_scalar);
    };
    let ft = ft.present();
    match ft {
        FieldType::Vec { element, .. } => a
            .vec(element)
            .map_or(Shown::Other, |n| Shown::Length(n as u64)),
        FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
            let (levels, ordered) = ft.factor_parts().unwrap_or((None, false));
            a.factor(levels, ordered)
                .map_or(Shown::Other, |f| Shown::Length(f.codes.len() as u64))
        }
        FieldType::Position => a.position().map_or(Shown::Other, Shown::Position),
        FieldType::Logical
        | FieldType::Integer(_)
        | FieldType::Double(_)
        | FieldType::Character(_)
        | FieldType::Date
        | FieldType::Posixct { .. }
        | FieldType::PosixctOpen { .. } => env
            .scalar(Val::R(a, Some(ft)))
            .map_or(Shown::Other, shown_scalar),
        _ => match env.shape(a, ft) {
            Some(Ok((shape, _))) => Shown::Dim(shape),
            _ => shown_named(env, a, ft).unwrap_or(Shown::Other),
        },
    }
}

/// The value `a` of a type with a name: an enum's by its variant, which a
/// message withholds with every other content, and a struct's by its type.
fn shown_named<'a, A: Access<'a>>(env: &Env<'_, A>, a: A, ft: &FieldType) -> Option<Shown> {
    let name = env.type_name(a, ft)?;
    let kind = format!("a value of `{}`", *name);
    match env.lookup.find(&name)? {
        TypeDef::Enum(def) => {
            let variant = a.variant(&name, def).ok()?;
            Some(Shown::content(variant.into_owned(), kind))
        }
        _ => Some(Shown::Kind(kind)),
    }
}

/// The value of the expression `x`, as a diagnosis shows it: a missing value of
/// the host and its null apart; a column that a table does not have is absent.
pub(super) fn shown_part<'a, A: Access<'a>>(env: &Env<'_, A>, x: &Expr) -> Shown {
    match env.eval(x) {
        Ok(Ok(v)) => shown_val(env, v),
        Ok(Err(_)) if env.is_missing(x) => Shown::Missing,
        Ok(Err(_)) => Shown::Absent,
        Err(e) if matches!(*e, super::EvalError::NoColumn { .. }) => Shown::Absent,
        Err(_) => Shown::Other,
    }
}

impl CompiledRule {
    /// The values the rule reads in `value`, whose fields are `scope`, for
    /// a violation at `path`: empty for the value, or the path of a failing
    /// element of an invariant that is an `all()`, relative to the value.
    pub fn diagnose_access<'a, A: Access<'a>>(
        &self,
        value: A,
        scope: &[FieldDef],
        lookup: &dyn TypeLookup,
        path: &[crate::problem::Segment],
    ) -> Diagnosis {
        let env = Env {
            data: value,
            scope,
            lookup,
            sets: &Default::default(),
            element: None,
            outer: None,
            exit: None,
            of_guarantee: false,
            refuses_nan: true,
        };
        self.diagnose(&env, path)
    }

    /// Whether the guarantee, which does not hold in `env`, has no answer there: its
    /// condition `when` has none, or its invariant has none. An `all()` with a false
    /// element has one, whatever its other elements.
    pub(super) fn has_no_answer<'a, A: Access<'a>>(&self, env: &Env<'_, A>) -> bool {
        (self.when.iter().chain([&self.invariant])).any(|e| has_no_value(env, e))
    }

    /// The part without a value by which the guarantee `def`, whose compiled form
    /// this is, has no answer in `env` at `path`, as [`CompiledRule::diagnose`]
    /// takes it, and what the part is; `None` where it has an answer there.
    pub(super) fn unanswered<'a, A: Access<'a>>(
        &self,
        env: &Env<'_, A>,
        def: &RuleDef,
        path: &[crate::problem::Segment],
    ) -> Option<(Logic, Shown)> {
        if let (Some(w), Some(logic)) = (&self.when, &def.when)
            && has_no_value(env, w)
        {
            return Some(missing(env, w, logic));
        }
        if path.is_empty() {
            return has_no_value(env, &self.invariant)
                .then(|| missing(env, &self.invariant, &def.invariant));
        }
        let Expr::Quantifier { collection, .. } = &self.invariant else {
            return None;
        };
        let (_, base) = super::collection_path(collection)?;
        let element = path.strip_prefix(base.as_slice())?;
        missing_at_element(env, &self.invariant, &def.invariant, Some(element))
    }

    /// The values the rule reads in `env`, as [`CompiledRule::diagnose_access`]
    /// gives them.
    pub(super) fn diagnose<'a, A: Access<'a>>(
        &self,
        env: &Env<'_, A>,
        path: &[crate::problem::Segment],
    ) -> Diagnosis {
        let (scope, lookup) = (env.scope, env.lookup);
        let mut paths = Vec::new();
        field_paths(&self.invariant, &mut paths);
        if let Some(w) = &self.when {
            field_paths(w, &mut paths);
        }
        let withheld = |e: &Expr| reads_sensitive(e, &[], scope, lookup);
        let mut out = Diagnosis {
            reads_sensitive: withheld(&self.invariant) || self.when.as_ref().is_some_and(withheld),
            ..Default::default()
        };
        for (root, steps) in paths {
            let p = rooted(root, &steps, &[]).unwrap_or_default();
            let s = if sensitive(scope, lookup, &p) {
                Shown::Sensitive
            } else {
                shown_part(env, &Expr::Var { root, steps })
            };
            let segments = super::var_segments(&p).unwrap_or_default();
            out.fields.push((segments, s));
        }
        if path.is_empty() {
            out.operands = operands(env, &self.invariant, &[], &[]);
            out.difference = difference(env, &self.invariant, withheld(&self.invariant));
            return out;
        }
        // A failing element of an `all()`: its value and the computed
        // operands of the condition at that element.
        let Expr::Quantifier {
            collection,
            kind,
            condition,
            ..
        } = &self.invariant
        else {
            return out;
        };
        let Some((steps, base)) = super::collection_path(collection) else {
            return out;
        };
        // Only an element below the collection is matched.
        let Some(rel) = path.strip_prefix(base.as_slice()) else {
            return out;
        };
        let element_sensitive = sensitive(scope, lookup, &steps);
        let Ok(Ok(c)) = env.eval(collection) else {
            return out;
        };
        let _ = env.each_element(c, *kind, &mut |suffix, el| {
            if suffix.segments() != rel {
                return Ok(true);
            }
            let e = env.at(el.clone());
            if element_sensitive {
                out.element = Some(Shown::Sensitive);
            } else {
                let x = Expr::Var {
                    root: Root::Element(0),
                    steps: Vec::new(),
                };
                out.element = Some(shown_part(&e, &x));
                out.operands = operands(&e, condition, &[1], &[Some(steps.clone())]);
            }
            out.inner = inner_of(&e, condition, &[1]).map(Box::new);
            if let Some(x) = &mut out.inner
                && reads_sensitive(condition, &[Some(steps.clone())], scope, lookup)
            {
                x.withhold();
            }
            Ok(false)
        });
        out
    }
}

/// Whether the evaluation of `e` in `env` gives no value and no error.
fn has_no_value<'a, A: Access<'a>>(env: &Env<'_, A>, e: &Expr) -> bool {
    matches!(env.eval(e), Ok(Err(_)))
}

/// The part of `logic`, whose compiled form `e` has no value in `env`, that has
/// none, and what it is ([`shown_part`]): the first operand without a value,
/// within an operation whose operands are those of `logic`, and within the
/// condition of a quantifier, at its first element without an answer.
pub(super) fn missing<'a, 'l, A: Access<'a>>(
    env: &Env<'l, A>,
    e: &Expr,
    logic: &Logic,
) -> (Logic, Shown) {
    if let Expr::Op(_, xs) | Expr::And(xs) | Expr::Or(xs) = e
        && let Logic::Call { args, .. } = logic
        && args.len() == xs.len()
        && let Some((x, part)) = (xs.iter().zip(args)).find(|(x, _)| has_no_value(env, x))
    {
        return missing(env, x, part);
    }
    missing_at_element(env, e, logic, None).unwrap_or_else(|| (logic.clone(), shown_part(env, e)))
}

/// [`missing`] of the condition of the quantifier `e`, written `logic`, at the
/// element at `path` below its collection, or at the first without an answer;
/// `None` for another expression, and where the element has an answer.
/// `in_bounds(p, n)` and `disjoint(a, b)` compile to a quantifier over their first
/// operand, whose condition is an operation of `.x` and their second.
fn missing_at_element<'a, 'l, A: Access<'a>>(
    env: &Env<'l, A>,
    e: &Expr,
    logic: &Logic,
    path: Option<&[crate::problem::Segment]>,
) -> Option<(Logic, Shown)> {
    let Expr::Quantifier {
        collection,
        kind,
        condition,
        ..
    } = e
    else {
        return None;
    };
    let Logic::Call { op, args } = logic else {
        return None;
    };
    let [of, test] = &**args else {
        return None;
    };
    let Ok(Ok(items)) = env.eval(collection) else {
        return has_no_value(env, collection).then(|| missing(env, collection, of));
    };
    let mut found = None;
    let _ = env.each_element(items, *kind, &mut |suffix, el| {
        if path.is_some_and(|p| suffix.segments() != p) {
            return Ok(true);
        }
        let env = env.at(el);
        if has_no_value(&env, condition) {
            found = Some(match (op, &**condition) {
                (Operator::All | Operator::Any, x) => missing(&env, x, test.body()),
                (_, x) => {
                    let x = match x {
                        Expr::Op(Op::Not, xs) => &xs[0],
                        x => x,
                    };
                    // An element of `p` is the first operand, and `test` the second.
                    let element = Logic::element();
                    let of = Logic::Call {
                        op: Operator::In,
                        args: Box::new([element, test.clone().into_closure()]),
                    };
                    missing(&env, x, &of)
                }
            });
        }
        Ok(path.is_none() && found.is_none())
    });
    found
}

/// The computed operands of a comparison at the top of `e`, whose positions
/// in the invariant are `at`: each operand that is neither a field nor a
/// literal, with its positions and its value, withheld where the operand reads a
/// `sensitive` field; `elements` as [`reads_any`] takes them.
fn operands<'l, 'a, A: Access<'a>>(
    env: &Env<'l, A>,
    e: &Expr,
    at: &[usize],
    elements: &[Collected],
) -> Vec<(Vec<usize>, Shown)> {
    let Expr::Op(op, args) = e else {
        return Vec::new();
    };
    if !is_comparison(*op) {
        return Vec::new();
    }
    let mut out = Vec::new();
    for (i, x) in args.iter().enumerate() {
        if matches!(x, Expr::Var { .. } | Expr::Lit(_)) {
            continue;
        }
        let s = match env.eval(x) {
            _ if reads_sensitive(x, elements, env.scope, env.lookup) => Shown::Sensitive,
            Ok(Ok(v)) => shown_val(env, v),
            Ok(Err(_)) if env.is_missing(x) => Shown::Missing,
            Ok(Err(_)) => Shown::Absent,
            Err(_) => Shown::Other,
        };
        out.push(([at, &[i]].concat(), s));
    }
    out
}

/// The first difference of the two vectors that the comparison `==` at the top
/// of `e` reads, a constant such as `c("id", "dose")` among them, each element
/// read in place up to it;
/// `None` for another expression and for elements that are not scalars. The
/// elements are withheld where `withheld` holds.
fn difference<'l, 'a, A: Access<'a>>(
    env: &Env<'l, A>,
    e: &Expr,
    withheld: bool,
) -> Option<Difference> {
    let Expr::Op(Op::Eq, args) = e else {
        return None;
    };
    let [a, b] = args.as_slice() else {
        return None;
    };
    let (a, b) = (env.eval(a).ok()?.ok()?, env.eval(b).ok()?.ok()?);
    let (n, m) = (length(&a)?, length(&b)?);
    let shown = |x: Scalar, sensitive: bool| match x {
        _ if withheld => Shown::Sensitive,
        Scalar::Null => Shown::Missing,
        Scalar::Types(t) => Shown::ColumnType(Box::new((t[0].ty.clone(), sensitive))),
        x => shown_scalar(x),
    };
    for at in 0..n.max(m) {
        let of = |v, n| {
            if at < n {
                item(env, v, at).map(Some)
            } else {
                Some(None)
            }
        };
        let (x, y) = (of(&a, n)?, of(&b, m)?);
        if !matches!((&x, &y), (Some(x), Some(y)) if scalar_eq(x, y)) {
            let types: Vec<ColumnType> = ([&x, &y].into_iter().flatten())
                .filter_map(|x| match x {
                    Scalar::Types(t) => Some(t[0].clone()),
                    _ => None,
                })
                .collect();
            let column = types.first().map(|t| t.name.clone());
            let sensitive = types.iter().any(|t| t.sensitive);
            return Some(Difference {
                at: at as u64,
                column,
                elements: [x, y].map(|x| x.map(|x| shown(x, sensitive))),
                lengths: [n as u64, m as u64],
            });
        }
    }
    None
}

/// The number of elements of a vector, read in place or computed; `None` for
/// another value.
fn length<'a, A: Access<'a>>(v: &Val<'_, A>) -> Option<usize> {
    match v {
        Val::V(Scalar::Array(xs)) => Some(xs.len()),
        Val::V(Scalar::Types(xs)) => Some(xs.len()),
        v => sequence(v).and_then(|(a, element)| a.vec(element).ok()),
    }
}

/// The element at `at` of a vector that [`length`] counts; `None` for one that
/// is no scalar.
fn item<'l, 'a, A: Access<'a>>(env: &Env<'l, A>, v: &Val<'l, A>, at: usize) -> Option<Scalar> {
    let x = match v {
        Val::V(Scalar::Array(xs)) => xs[at].clone(),
        Val::V(Scalar::Types(xs)) => Scalar::Types([xs[at].clone()].into()),
        v => {
            let (a, element) = sequence(v)?;
            let x = a.item(at);
            if absent_at(x, element) {
                Scalar::Null
            } else {
                env.scalar(Val::R(x, Some(element))).ok()?
            }
        }
    };
    (!matches!(x, Scalar::Other(_) | Scalar::Array(_))).then_some(x)
}
