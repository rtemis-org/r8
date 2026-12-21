//! The table of the rule dialect's spellings: each operator as R writes it,
//! its form, and whether it takes `na_rm`.
//!
//! One table, [`SPELLINGS`], which the writer of rule text
//! ([`crate::rules::text`]) and R's reader of rules (the binding's
//! `fieldtype.rs`) read, so that an operator has one R spelling in every print,
//! message, and reading. `&` and `|` are R's elementwise spellings of `and`
//! and `or`, which R's reader reads and the writer does not write. The
//! aggregates that take `na_rm` are [`takes_na_rm`]'s.
//! r8's text spells a function by its key in the IR (`r8_function()`) and
//! its binary operators by `R8_INFIX`, which r8's parser (`rules::parse`)
//! reads.
//! spec: R8/cleanup#aggregates-if-val-and--in-r8s-rule-text

use crate::ir::Operator;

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

/// One operator as R writes it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Spelling {
    /// The operator.
    pub op: Operator,
    /// R's spelling: `%in%`, `is.null`, `paste0`.
    pub r: &'static str,
    /// Its form.
    pub form: Form,
}

const fn s(op: Operator, r: &'static str, form: Form) -> Spelling {
    Spelling { op, r, form }
}

use Form::{Alias, Function, Infix, Prefix};

/// Every operator that R writes or reads by a name: the operators, then the
/// functions in the order that the message of an unknown function lists them
/// ([`crate::ir::build::BuildError::UnknownFunction`]). The operators without
/// a row take a form of their own: `if`, `na_rm` (R's argument `na.rm`), `each`, a typed function's
/// `call`, and JSONLogic's loose `==` and `!=`, which the dialect refuses.
pub const SPELLINGS: &[Spelling] = &[
    s(Operator::StrictEq, "==", Infix),
    s(Operator::StrictNe, "!=", Infix),
    s(Operator::Lt, "<", Infix),
    s(Operator::Le, "<=", Infix),
    s(Operator::Gt, ">", Infix),
    s(Operator::Ge, ">=", Infix),
    s(Operator::Add, "+", Infix),
    s(Operator::Sub, "-", Infix),
    s(Operator::Mul, "*", Infix),
    s(Operator::Div, "/", Infix),
    s(Operator::FloorMod, "%%", Infix),
    s(Operator::FloorDiv, "%/%", Infix),
    s(Operator::Pow, "^", Infix),
    s(Operator::And, "&&", Infix),
    s(Operator::And, "&", Alias),
    s(Operator::Or, "||", Infix),
    s(Operator::Or, "|", Alias),
    s(Operator::Not, "!", Prefix),
    s(Operator::In, "%in%", Infix),
    s(Operator::IsNa, "is.na", Function),
    s(Operator::IsNull, "is.null", Function),
    s(Operator::IsVariant, "is_variant", Function),
    s(Operator::Length, "length", Function),
    s(Operator::Nchar, "nchar", Function),
    s(Operator::Cat, "paste0", Function),
    s(Operator::Nrow, "nrow", Function),
    s(Operator::Ncol, "ncol", Function),
    s(Operator::Dim, "dim", Function),
    s(Operator::Levels, "levels", Function),
    s(Operator::Abs, "abs", Function),
    s(Operator::Sqrt, "sqrt", Function),
    s(Operator::Log, "log", Function),
    s(Operator::Exp, "exp", Function),
    s(Operator::Log10, "log10", Function),
    s(Operator::Log2, "log2", Function),
    s(Operator::Log1p, "log1p", Function),
    s(Operator::Sign, "sign", Function),
    s(Operator::Trunc, "trunc", Function),
    s(Operator::IsFinite, "is.finite", Function),
    s(Operator::Coalesce, "coalesce", Function),
    s(Operator::AsInteger, "as_integer", Function),
    s(Operator::AsDouble, "as_double", Function),
    s(Operator::Floor, "floor", Function),
    s(Operator::Ceiling, "ceiling", Function),
    s(Operator::Round, "round", Function),
    s(Operator::Min, "min", Function),
    s(Operator::Max, "max", Function),
    s(Operator::Pmin, "pmin", Function),
    s(Operator::Pmax, "pmax", Function),
    s(Operator::Sum, "sum", Function),
    s(Operator::Mean, "mean", Function),
    s(Operator::Median, "median", Function),
    s(Operator::Sd, "sd", Function),
    s(Operator::Variance, "var", Function),
    s(Operator::Quantile, "quantile", Function),
    s(Operator::NUnique, "n_unique", Function),
    s(Operator::NaCount, "na_count", Function),
    s(Operator::First, "first", Function),
    s(Operator::Last, "last", Function),
    s(Operator::N, "n", Function),
    s(Operator::Count, "count", Function),
    s(Operator::All, "all", Function),
    s(Operator::Any, "any", Function),
    s(Operator::Subset, "subset", Function),
    s(Operator::NonIncreasing, "non_increasing", Function),
    s(Operator::NonDecreasing, "non_decreasing", Function),
    s(Operator::InBounds, "in_bounds", Function),
    s(Operator::Disjoint, "disjoint", Function),
];

/// The operator that R's `name` spells, an alias included: `%in%` is `in`,
/// and `&` is `and`.
pub fn r_operator(name: &str) -> Option<Operator> {
    SPELLINGS.iter().find(|x| x.r == name).map(|x| x.op)
}

/// R's spelling of `op` in the form `form`: `r_spelling(Operator::In,
/// Form::Infix)` is `%in%`; `None` where R does not write `op` so.
pub fn r_spelling(op: Operator, form: Form) -> Option<&'static str> {
    SPELLINGS
        .iter()
        .find(|x| x.op == op && x.form == form)
        .map(|x| x.r)
}

/// The operators that rule text writes as a function where they have another
/// count of operands than two, each with its name in r8's text and in R's:
/// `and(a, b, c)` and `` `&&`(a, b, c) ``, `or(a)` and `` `||`(a) ``, and
/// `add()` and `mul()` (after Rust's `Add::add` and `Mul::mul`) and R's
/// `` `+` `` and `` `*` ``. Two operands are infix in both notations, and r8's
/// parser refuses `and(a, b)` and the like as second spellings.
/// spec: R8/cleanup#aggregates-if-val-and--in-r8s-rule-text
pub(crate) const VARIADIC: &[(Operator, &str, &str)] = &[
    (Operator::And, "and", "`&&`"),
    (Operator::Or, "or", "`||`"),
    (Operator::Add, "add", "`+`"),
    (Operator::Mul, "mul", "`*`"),
];

/// Whether `op` is one of [`VARIADIC`]: `and`, `or`, `+`, or `*`.
pub(crate) fn is_variadic(op: Operator) -> bool {
    VARIADIC.iter().any(|v| v.0 == op)
}

/// Whether rule text writes `op` of `n` operands as a function of
/// [`VARIADIC`]: `and`, `or`, `+`, or `*` of another count than two.
pub(crate) fn is_variadic_call(op: Operator, n: usize) -> bool {
    n != 2 && is_variadic(op)
}

/// The operator that r8's text calls by the function `name`: each operator
/// that R writes as a function, and `floor_div`, by its key in the IR (`cat`,
/// `is_null`, `variance`), and the operators of [`VARIADIC`] by their names in
/// r8's text.
#[cfg_attr(not(test), allow(dead_code))]
pub(crate) fn r8_function(name: &str) -> Option<Operator> {
    if let Some(v) = VARIADIC.iter().find(|v| v.1 == name) {
        return Some(v.0);
    }
    let op = Operator::parse(name)?;
    (op == Operator::FloorDiv || SPELLINGS.iter().any(|x| x.op == op && x.form == Function))
        .then_some(op)
}

/// The name of the function by which r8's text calls `op`, where it calls it
/// by one ([`r8_function`]).
#[cfg_attr(not(test), allow(dead_code))]
pub(crate) fn r8_function_name(op: Operator) -> Option<&'static str> {
    if let Some(v) = VARIADIC.iter().find(|v| v.0 == op) {
        return Some(v.1);
    }
    let name = op.as_str();
    r8_function(name).is_some().then_some(name)
}

/// r8's binary operators, each with its precedence, from `||`, the loosest,
/// at 1 to `^`, the tightest, at 7; the prefix operators `-` and `!` take
/// [`R8_PREFIX`]. `^` groups from the right, the comparisons and `in` do not
/// group, and the others group from the left.
#[cfg_attr(not(test), allow(dead_code))]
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
#[cfg_attr(not(test), allow(dead_code))]
pub(crate) const R8_PREFIX: u8 = 6;

/// The precedence of r8's comparisons and `in`, which take no comparison as an
/// operand without parentheses.
#[cfg_attr(not(test), allow(dead_code))]
pub(crate) const R8_COMPARISON: u8 = 3;

/// Whether the aggregate `op` takes `na_rm`, which leaves out the missing
/// cells of its operands: `sum`, `mean`, `median`, `min`, `max`, `count`,
/// `sd`, `variance`, `quantile`, `n_unique`, `first`, and `last`.
pub fn takes_na_rm(op: Operator) -> bool {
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

#[cfg(test)]
mod tests {
    use super::*;

    /// Every operator has one written spelling, but those of a form of their
    /// own, and every R spelling names one operator.
    #[test]
    fn each_operator_has_one_spelling_and_each_spelling_one_operator() {
        let own = [
            Operator::If,
            Operator::NaRm,
            Operator::Each,
            Operator::Call,
            Operator::LooseEq,
            Operator::LooseNe,
        ];
        for &op in Operator::ALL {
            let written = SPELLINGS
                .iter()
                .filter(|x| x.op == op && x.form != Form::Alias)
                .count();
            let want = usize::from(!own.contains(&op));
            assert_eq!(written, want, "{op:?}");
        }
        for (i, x) in SPELLINGS.iter().enumerate() {
            assert!(
                SPELLINGS[i + 1..].iter().all(|y| y.r != x.r),
                "{} is spelled twice",
                x.r
            );
        }
    }

    #[test]
    fn reads_and_writes_r_s_spellings() {
        assert_eq!(r_operator("%in%"), Some(Operator::In));
        assert_eq!(r_operator("&"), Some(Operator::And));
        assert_eq!(r_operator("var"), Some(Operator::Variance));
        assert_eq!(r_operator("variance"), None);
        assert_eq!(r_spelling(Operator::And, Form::Infix), Some("&&"));
        assert_eq!(
            r_spelling(Operator::IsNull, Form::Function),
            Some("is.null")
        );
        assert_eq!(r_spelling(Operator::IsNull, Form::Infix), None);
        assert!(takes_na_rm(Operator::Quantile));
        assert!(!takes_na_rm(Operator::N));
        assert!(!takes_na_rm(Operator::NaCount));
    }
}
