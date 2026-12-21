//! r8's spelling of each operator: its binary operators with their
//! precedences, its prefix operators, the names of its functions, and the
//! aggregates that take `na_rm`.
//!
//! [`r8_spelling`] gives each operator's spelling in a [`Form`], and r8's
//! parser reads the same tables, so that an operator has one spelling in r8's
//! text. `rtemis-r8` pins the functions against its table of R's spellings.
//! spec: R8/cleanup#aggregates-if-val-and--in-r8s-rule-text

use crate::Operator;

/// How a notation writes an operator.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Form {
    /// Between its two operands: `a <= b`.
    Infix,
    /// Before its one operand: `!a`.
    Prefix,
    /// A call of its operands: `nchar(s)`.
    Function,
    /// A second spelling that R's reader reads and the writer does not write:
    /// `&` and `|`.
    Alias,
}

/// r8's spelling of `op` in the form `form`: `r8_spelling(Operator::StrictEq,
/// Form::Infix)` is `==`, and `r8_spelling(Operator::And, Form::Function)` is
/// `and`; `None` where r8's text does not write `op` so. r8's text has no
/// alias.
pub fn r8_spelling(op: Operator, form: Form) -> Option<&'static str> {
    match form {
        Form::Infix => R8_INFIX.iter().find(|x| x.1 == op).map(|x| x.0),
        Form::Prefix => match op {
            Operator::Sub => Some("-"),
            Operator::Not => Some("!"),
            _ => None,
        },
        Form::Function => VARIADIC
            .iter()
            .find(|v| v.0 == op)
            .map(|v| v.1)
            .or_else(|| is_function(op).then(|| op.as_str())),
        Form::Alias => None,
    }
}

/// Whether the aggregate `op` takes `na_rm`, which leaves out the missing
/// cells of its operands: `sum`, `mean`, `median`, `min`, `max`, `count`,
/// `sd`, `variance`, `quantile`, `n_unique`, `first`, and `last`.
pub fn is_na_rm_allowed(op: Operator) -> bool {
    matches!(
        op,
        Operator::Sum
            | Operator::Mean
            | Operator::Median
            | Operator::Min
            | Operator::Max
            | Operator::Count
            | Operator::Sd
            | Operator::Variance
            | Operator::Quantile
            | Operator::NUnique
            | Operator::First
            | Operator::Last
    )
}

/// The operators that rule text writes as a function where they have another
/// count of operands than two, each with its name in r8's text: `and(a, b,
/// c)`, `or(a)`, and `add()` and `mul()` (after Rust's `Add::add` and
/// `Mul::mul`). Two operands are infix, and r8's parser refuses `and(a, b)`
/// and the like as second spellings.
const VARIADIC: &[(Operator, &str)] = &[
    (Operator::And, "and"),
    (Operator::Or, "or"),
    (Operator::Add, "add"),
    (Operator::Mul, "mul"),
];

/// Whether `op` is one of [`VARIADIC`]: `and`, `or`, `+`, or `*`.
pub(crate) fn is_variadic(op: Operator) -> bool {
    VARIADIC.iter().any(|v| v.0 == op)
}

/// Whether r8's text calls `op` as a function by its key in the IR (`cat`,
/// `is_null`, `variance`): each operator that R writes as a function, and
/// `floor_div`. Every operator takes a side, so that a new operator is
/// classified where it is added.
fn is_function(op: Operator) -> bool {
    use Operator as O;
    match op {
        O::FloorDiv
        | O::Min
        | O::Max
        | O::Cat
        | O::Length
        | O::Subset
        | O::NonIncreasing
        | O::NonDecreasing
        | O::Floor
        | O::Ceiling
        | O::Round
        | O::Nrow
        | O::Ncol
        | O::Dim
        | O::IsNull
        | O::IsVariant
        | O::Levels
        | O::All
        | O::Any
        | O::Abs
        | O::Sum
        | O::Nchar
        | O::Mean
        | O::Pmin
        | O::Pmax
        | O::Sqrt
        | O::Log
        | O::Exp
        | O::IsNa
        | O::N
        | O::Count
        | O::Median
        | O::Sd
        | O::Variance
        | O::Quantile
        | O::NUnique
        | O::NaCount
        | O::First
        | O::Last
        | O::Log10
        | O::Log2
        | O::Log1p
        | O::Sign
        | O::Trunc
        | O::IsFinite
        | O::Coalesce
        | O::InBounds
        | O::Disjoint
        | O::AsInteger
        | O::AsDouble => true,
        O::StrictEq
        | O::StrictNe
        | O::LooseEq
        | O::LooseNe
        | O::Lt
        | O::Le
        | O::Gt
        | O::Ge
        | O::Not
        | O::Add
        | O::Sub
        | O::Mul
        | O::Div
        | O::FloorMod
        | O::In
        | O::If
        | O::And
        | O::Or
        | O::Pow
        | O::NaRm
        | O::Each
        | O::Call => false,
    }
}

/// The operator that r8's text calls by the function `name`
/// ([`r8_spelling`] of [`Form::Function`]).
pub(crate) fn r8_function(name: &str) -> Option<Operator> {
    if let Some(v) = VARIADIC.iter().find(|v| v.1 == name) {
        return Some(v.0);
    }
    Operator::parse(name).filter(|op| is_function(*op))
}

/// r8's binary operators, each with its precedence, from `||`, the loosest,
/// at 1 to `^`, the tightest, at 7; the prefix operators `-` and `!` take
/// [`R8_PREFIX`]. `^` groups from the right, the comparisons and `in` do not
/// group, and the others group from the left.
pub(crate) const R8_INFIX: &[(&str, Operator, u8)] = &[
    ("||", Operator::Or, 1),
    ("&&", Operator::And, 2),
    ("==", Operator::StrictEq, 3),
    ("!=", Operator::StrictNe, 3),
    ("<", Operator::Lt, 3),
    ("<=", Operator::Le, 3),
    (">", Operator::Gt, 3),
    (">=", Operator::Ge, 3),
    ("in", Operator::In, 3),
    ("+", Operator::Add, 4),
    ("-", Operator::Sub, 4),
    ("*", Operator::Mul, 5),
    ("/", Operator::Div, 5),
    ("%", Operator::FloorMod, 5),
    ("^", Operator::Pow, 7),
];

/// The precedence of r8's prefix operators, `-` and `!`: tighter than every
/// binary operator but `^`, so that `-a^2` is `-(a^2)` and `!a ^ 2` is
/// `!(a ^ 2)`.
pub(crate) const R8_PREFIX: u8 = 6;

/// The precedence of r8's comparisons and `in`, which take no comparison as an
/// operand without parentheses.
pub(crate) const R8_COMPARISON: u8 = 3;

#[cfg(test)]
mod tests {
    use super::*;

    /// Each name of a function reads back to its operator, and each infix
    /// symbol names one operator.
    #[test]
    fn each_spelling_reads_back_to_its_operator() {
        for &op in Operator::ALL {
            if let Some(name) = r8_spelling(op, Form::Function) {
                assert_eq!(r8_function(name), Some(op), "{name}");
            }
            assert_eq!(r8_spelling(op, Form::Alias), None);
        }
        for (i, x) in R8_INFIX.iter().enumerate() {
            assert!(R8_INFIX[i + 1..].iter().all(|y| y.0 != x.0 && y.1 != x.1));
        }
        assert_eq!(r8_spelling(Operator::And, Form::Function), Some("and"));
        assert_eq!(r8_spelling(Operator::And, Form::Infix), Some("&&"));
        assert_eq!(
            r8_spelling(Operator::Variance, Form::Function),
            Some("variance")
        );
        assert_eq!(r8_spelling(Operator::Not, Form::Prefix), Some("!"));
        assert_eq!(r8_spelling(Operator::Not, Form::Infix), None);
        assert!(is_na_rm_allowed(Operator::Quantile));
        assert!(!is_na_rm_allowed(Operator::N));
        assert!(!is_na_rm_allowed(Operator::NaCount));
    }
}
