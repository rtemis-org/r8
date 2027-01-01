//! The tree that r8's parser builds from rule text: the IR's tree position
//! for position, each node with its place in the text.
//!
//! A [`ParsedExpr`] mirrors the IR's `Logic`: for every list of operand
//! positions, [`ParsedExpr::at`] and `Logic::at` name the same node. The
//! parser lowers the text's forms as the IR holds them: `sum(x,
//! skip_missing = true)` is the call `sum` of the call `na_rm`, the arguments of `each()`
//! are its key strings and their arrays, and a typed function's call is the
//! string `"pkg::f"` and its pairs of parameter names and values. A node that
//! the text implies without writing it, such as the `na_rm` call or a key
//! string, takes the place of the text that implies it.
//!
//! Only the parser builds a tree, so every tree holds its invariants: an
//! integer from `INTEGER_MIN` to `i32::MAX`, a double other than
//! `-0.0`, a path of column names, and at most `MAX_EXPRESSION_DEPTH` levels.

use crate::Operator;
use crate::lex::SourceSpan;

/// A node of the tree of a rule text and its place in the text.
#[derive(Debug, Clone, PartialEq)]
pub struct ParsedExpr {
    kind: ParsedExprKind,
    span: SourceSpan,
}

/// The variant of a node of a [`ParsedExpr`]: one for each variant of the
/// IR's `Logic`, and a session's value. A reader of the tree handles every
/// variant, so a further one is a breaking change.
#[derive(Debug, Clone, PartialEq)]
pub enum ParsedExprKind {
    /// `missing`, the missing value.
    Missing,
    /// `true` or `false`.
    Bool(bool),
    /// An integer.
    Integer(i32),
    /// A double: a number, or `Inf`, `-Inf`, or `NaN`, which the text writes by its name.
    Double(f64),
    /// A string, its escapes read.
    String(Box<str>),
    /// An array literal.
    Array(Box<[ParsedExpr]>),
    /// A path of names, each with its place in the text.
    Path(Box<[(Box<str>, SourceSpan)]>),
    /// The element of a closure around the node, or a member of it: `.x`, or the
    /// parameter of the nearest closure of that name, then the names of the member,
    /// each with its place in the text.
    Element(Box<[(Box<str>, SourceSpan)]>),
    /// `|dose| dose > 0`, a function of one element. The condition of `all()` and
    /// `any()` without a parameter is the body alone, whose element is `.x`.
    Closure {
        /// The name of the element, with its place in the text.
        parameter: (Box<str>, SourceSpan),
        /// The expression of the element.
        body: Box<ParsedExpr>,
    },
    /// `@name` or `@name.member`, a value that the session holds: the names
    /// after the mark, each with its place in the text. The IR holds the value
    /// itself, which the reader of the text puts in the node's place.
    SessionValue(Box<[(Box<str>, SourceSpan)]>),
    /// `x[i]`, one element of the value `x`: the item of an array at the place `i`, or the
    /// column `i` of a table. The IR holds no element, so that the reader of the text
    /// refuses one where it has no value for it.
    Item {
        /// The value before the brackets: a name, or an element itself.
        of: Box<ParsedExpr>,
        /// What the brackets hold.
        index: Box<ParsedExpr>,
    },
    /// A call of `op` on its operands.
    Call {
        /// The operator.
        op: Operator,
        /// The operands.
        args: Box<[ParsedExpr]>,
    },
    /// The sole operand of an aggregate whose `skip_missing` a name gives, as in
    /// `mean(x, skip_missing = @flag)`: the operands of the aggregate, then the name.
    /// The IR holds the call with `true` or the call without `skip_missing`, which the
    /// reader of the text chooses by the value.
    SkipMissing(Box<[ParsedExpr]>),
}

impl ParsedExpr {
    /// The node of `kind` at `span`.
    pub(crate) fn new(kind: ParsedExprKind, span: SourceSpan) -> ParsedExpr {
        ParsedExpr { kind, span }
    }

    /// The node's variant.
    pub fn kind(&self) -> &ParsedExprKind {
        &self.kind
    }

    /// The node's place in the text.
    pub fn span(&self) -> SourceSpan {
        self.span
    }

    /// Whether `other` is the same expression, wherever the two stand: `==` compares the
    /// places too. A constant's kind counts, so that `10` and `10.0` are two expressions.
    pub fn is_same(&self, other: &ParsedExpr) -> bool {
        use ParsedExprKind as K;
        let all = |a: &[ParsedExpr], b: &[ParsedExpr]| {
            a.len() == b.len() && a.iter().zip(b).all(|(a, b)| a.is_same(b))
        };
        match (&self.kind, &other.kind) {
            (K::Array(a), K::Array(b)) | (K::SkipMissing(a), K::SkipMissing(b)) => all(a, b),
            (K::Path(a), K::Path(b))
            | (K::Element(a), K::Element(b))
            | (K::SessionValue(a), K::SessionValue(b)) => {
                a.iter().map(|(n, _)| n).eq(b.iter().map(|(n, _)| n))
            }
            (
                K::Closure { parameter, body },
                K::Closure {
                    parameter: other,
                    body: of,
                },
            ) => parameter.0 == other.0 && body.is_same(of),
            (K::Item { of: a, index: i }, K::Item { of: b, index: j }) => {
                a.is_same(b) && i.is_same(j)
            }
            (K::Call { op: f, args: a }, K::Call { op: g, args: b }) => f == g && all(a, b),
            (K::Double(a), K::Double(b)) => a == b || (a.is_nan() && b.is_nan()),
            // The other variants hold no place.
            (a, b) => a == b,
        }
    }

    /// The first node in the text that reads a session's value, `@name`; `None`
    /// where the text stands without a session.
    pub fn session_value(&self) -> Option<&ParsedExpr> {
        match &self.kind {
            ParsedExprKind::SessionValue(_) => Some(self),
            _ => self.operands().iter().find_map(ParsedExpr::session_value),
        }
    }

    /// The nodes below this one: the operands of a call, the items of an array, the
    /// body of a closure, the operands and the name of a `skip_missing`, and the value
    /// `x` of `x[i]`, whose `i` can name a column of `x`.
    pub fn operands(&self) -> &[ParsedExpr] {
        match &self.kind {
            ParsedExprKind::Array(items)
            | ParsedExprKind::Call { args: items, .. }
            | ParsedExprKind::SkipMissing(items) => items,
            ParsedExprKind::Closure { body, .. } => std::slice::from_ref(body),
            ParsedExprKind::Item { of, .. } => std::slice::from_ref(of),
            _ => &[],
        }
    }

    /// The node at `positions`, each the position of an operand from 0, from
    /// this node down, as `Logic::at` gives the node of the IR: the body of a closure
    /// stands for it, and a `skip_missing` that a name gives counts as `true`; `None`
    /// where a position is past the operands or below a node other than a call.
    pub fn at(&self, positions: &[usize]) -> Option<&ParsedExpr> {
        positions.iter().try_fold(self, |e, &i| {
            let (ParsedExprKind::Call { args, .. } | ParsedExprKind::SkipMissing(args)) = &e.kind
            else {
                return None;
            };
            Some(match args.get(i)? {
                ParsedExpr {
                    kind: ParsedExprKind::Closure { body, .. },
                    ..
                } => body,
                e => e,
            })
        })
    }
}
