//! The tree that r8's parser builds from rule text: the IR's tree position
//! for position, each node with its place in the text.
//!
//! A [`ParsedExpr`] mirrors the IR's `Logic`: for every list of operand
//! positions, [`ParsedExpr::at`] and `Logic::at` name the same node. The
//! parser lowers the text's forms as the IR holds them: `sum(x, na_rm =
//! true)` is the call `sum` of the call `na_rm`, the arguments of `each()`
//! are its key strings and their arrays, and a typed function's call is the
//! string `"pkg::f"` and its pairs of parameter names and values. A node that
//! the text implies without writing it, such as the `na_rm` call or a key
//! string, takes the place of the text that implies it.
//!
//! Only the parser builds a tree, so every tree holds its invariants: an
//! integer from `INTEGER_MIN` to `i32::MAX`, a finite double other than
//! `-0.0`, a path of column names, and at most `MAX_EXPRESSION_DEPTH` levels.
//! spec: R8/cleanup#aggregates-if-val-and--in-r8s-rule-text

use crate::ir::Operator;
use crate::rules::lex::SourceSpan;

/// A node of the tree of a rule text and its place in the text.
#[derive(Debug, Clone, PartialEq)]
pub struct ParsedExpr {
    kind: ParsedExprKind,
    span: SourceSpan,
}

/// The variant of a node of a [`ParsedExpr`], one for each variant of the
/// IR's `Logic`.
#[derive(Debug, Clone, PartialEq)]
pub enum ParsedExprKind {
    /// `null`.
    Null,
    /// `true` or `false`.
    Bool(bool),
    /// An integer.
    Integer(i32),
    /// A double, finite.
    Double(f64),
    /// A string, its escapes read.
    String(Box<str>),
    /// An array literal.
    Array(Box<[ParsedExpr]>),
    /// A path of names, `.x` first where it starts at the element of an
    /// enclosing `all()` or `any()`, each name with its place in the text.
    Path(Box<[(Box<str>, SourceSpan)]>),
    /// A call of `op` on its operands.
    Call {
        /// The operator.
        op: Operator,
        /// The operands.
        args: Box<[ParsedExpr]>,
    },
}

impl ParsedExpr {
    /// The node of `kind` at `span`.
    pub(super) fn new(kind: ParsedExprKind, span: SourceSpan) -> ParsedExpr {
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

    /// The node at `positions`, each the position of an operand from 0, from
    /// this node down, as `Logic::at` gives the node of the IR; `None` where a
    /// position is past the operands or below a node other than a call.
    pub fn at(&self, positions: &[usize]) -> Option<&ParsedExpr> {
        positions.iter().try_fold(self, |e, &i| match &e.kind {
            ParsedExprKind::Call { args, .. } => args.get(i),
            _ => None,
        })
    }
}
