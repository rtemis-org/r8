//! r8's spelling of each operator: its binary operators with their
//! precedences, its prefix operators, the names of its functions, and the
//! aggregates that take `na_rm`.
//!
//! [`r8_spelling`] gives each operator's spelling in a [`Form`], and r8's
//! parser reads the same tables, so that an operator has one spelling in r8's
//! text. `rtemis-r8` pins the functions against its table of R's spellings.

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
    /// `&`, `|`, and `n_chars`.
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
            .or_else(|| R8_NAMES.iter().find(|v| v.0 == op).map(|v| v.1))
            .or_else(|| is_function(op).then(|| op.as_str())),
        Form::Alias => None,
    }
}

/// Whether r8's text writes the operand `inner`, an operator of the form
/// `inner_form`, in parentheses as an operand of `outer`, of the form
/// `outer_form`, on the right where `right`: whether r8's parser reads the
/// operand back as written only in parentheses. A function's operands and a
/// function as an operand take none, and a prefix operator's one operand
/// stands on its right whatever `right` is. `??` and `^` group from the right,
/// arithmetic beside `??` takes parentheses, `(a + b) ?? c`, the comparisons and `in` do not group, and the other binary operators group
/// from the left; a prefix `-` or `!` binds tighter than every binary
/// operator but `^`, so `(-a)^b` and `-(a + b)` take parentheses, and `!x`
/// as the left operand of arithmetic, a comparison, or `in` takes them,
/// `(!a) == b`, since R reads `!a == b` as `!(a == b)`.
pub fn is_r8_parentheses_required(
    outer: Operator,
    outer_form: Form,
    inner: Operator,
    inner_form: Form,
    right: bool,
) -> bool {
    let infix = |op: Operator| R8_INFIX.iter().find(|x| x.1 == op).map(|x| x.2);
    let prefix = |op: Operator| r8_spelling(op, Form::Prefix).is_some();
    let from_right = matches!(outer, Operator::Pow | Operator::Coalesce);
    match (outer_form, inner_form) {
        (Form::Infix, Form::Infix) if outer == Operator::Coalesce && is_arithmetic(inner) => true,
        (Form::Infix, Form::Infix) => match (infix(outer), infix(inner)) {
            (Some(p), Some(q)) if right => q < p || (q == p && !from_right),
            (Some(p), Some(q)) => q < p || (q == p && (from_right || p == R8_COMPARISON)),
            _ => false,
        },
        (Form::Infix, Form::Prefix) if !right && prefix(inner) => match infix(outer) {
            Some(p) => {
                outer == Operator::Pow
                    || (inner == Operator::Not && (R8_COMPARISON..R8_PREFIX).contains(&p))
            }
            None => false,
        },
        (Form::Prefix, Form::Infix) if prefix(outer) => {
            infix(inner).is_some_and(|q| q <= R8_PREFIX)
        }
        _ => false,
    }
}

/// Whether the aggregate `op` takes `na_rm`, which leaves out the missing
/// cells of its operands: `sum`, `mean`, `median`, `min`, `max`, `count`,
/// `sd`, `variance`, `quantile`, `n_distinct`, `first`, `last`, `cor`, and `range`.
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
            | Operator::NDistinct
            | Operator::First
            | Operator::Last
            | Operator::Cor
            | Operator::Range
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

/// The functions that r8's text names by other words than their keys in the
/// IR, each with its name: the tests of a `missing` and of a `nothing` value,
/// the count of the missing cells, the count of the characters, and the join of
/// strings.
const R8_NAMES: &[(Operator, &str)] = &[
    (Operator::IsNa, "is_missing"),
    (Operator::IsNull, "is_nothing"),
    (Operator::NaCount, "n_missing"),
    (Operator::Nchar, "n_chars"),
    (Operator::Cat, "concat"),
];

/// The function of [`R8_NAMES`] whose key in the IR is `name`, which r8's text
/// refuses under that name: `is_na`, `is_null`, `na_count`, `nchar`, and
/// `cat`.
pub(crate) fn renamed_function(name: &str) -> Option<Operator> {
    (R8_NAMES.iter().map(|v| v.0)).find(|op| op.as_str() == name)
}

/// The order of the arguments of a function of another language beside those of r8's
/// function of the same task.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArgumentOrder {
    /// The same order.
    Same,
    /// The string comes last, as in R's `grepl(pattern, x)` and
    /// `gsub(pattern, replacement, x)`.
    StringLast,
    /// The arguments mean something else, as in `sub()`, which replaces the first
    /// match alone, and `paste()`, which adds spaces.
    Other,
}

/// The functions of R, its packages, Python, and SQL that search, trim, replace, extract,
/// read, or join strings, count their characters, or change their case, those that count
/// distinct values, summarize a column, or correlate two, those of R that choose one of
/// two values, and those of SQL that calculate with numbers, in code-point order, each
/// with r8's function of the same task and the order of its arguments.
const FOREIGN: &[(&str, Operator, ArgumentOrder)] = {
    use ArgumentOrder::{Other, Same, StringLast};
    use Operator as O;
    &[
        ("as.Date", O::ParseDate, Same),
        ("as.POSIXct", O::ParseInstant, Same),
        ("as.double", O::ParseDouble, Same),
        ("as.logical", O::ParseLogical, Same),
        ("as.numeric", O::ParseDouble, Same),
        ("as_date", O::ParseDate, Same),
        ("as_datetime", O::ParseInstant, Same),
        ("as_logical", O::ParseLogical, Same),
        ("average", O::Mean, Same),
        ("avg", O::Mean, Same),
        ("ceil", O::Ceiling, Same),
        ("coalesce", O::Coalesce, Same),
        ("concat_ws", O::Cat, Other),
        ("convert_time_zone", O::WithTimeZone, Same),
        ("corr", O::Cor, Same),
        ("correlation", O::Cor, Same),
        ("date_diff", O::DaysBetween, Other),
        ("datediff", O::DaysBetween, Other),
        ("dayname", O::WeekdayName, Same),
        ("dayofmonth", O::Day, Same),
        ("dayofweek", O::Weekday, Other),
        ("difftime", O::DaysBetween, Other),
        ("dmy", O::ParseDate, Other),
        ("endsWith", O::EndsWith, Same),
        ("endswith", O::EndsWith, Same),
        ("fifelse", O::If, Same),
        ("float", O::ParseDouble, Same),
        ("greatest", O::Pmax, Same),
        ("grepl", O::Matches, StringLast),
        ("gsub", O::ReplaceMatches, StringLast),
        ("if_else", O::If, Same),
        ("ifelse", O::If, Same),
        ("ifnull", O::Coalesce, Same),
        ("least", O::Pmin, Same),
        ("len_chars", O::Nchar, Same),
        ("ln", O::Log, Same),
        ("lower", O::ToLowercase, Same),
        ("mdy", O::ParseDate, Other),
        ("monthname", O::MonthName, Same),
        ("months", O::MonthName, Same),
        ("n_unique", O::NDistinct, Same),
        ("nunique", O::NDistinct, Same),
        ("nvl", O::Coalesce, Same),
        ("paste", O::Cat, Other),
        ("paste0", O::Cat, Same),
        ("pow", O::Pow, Same),
        ("power", O::Pow, Same),
        ("regexp_extract", O::ExtractMatch, Other),
        ("regexp_matches", O::Matches, Same),
        ("regexp_replace", O::ReplaceMatches, Other),
        ("replace_all", O::ReplaceMatches, Same),
        ("split_part", O::ExtractPart, Same),
        ("startsWith", O::StartsWith, Same),
        ("startswith", O::StartsWith, Same),
        ("std", O::Sd, Same),
        ("stddev", O::Sd, Same),
        ("stddev_samp", O::Sd, Same),
        ("stdev", O::Sd, Same),
        ("str_c", O::Cat, Same),
        ("str_contains", O::Contains, Same),
        ("str_detect", O::Matches, Same),
        ("str_extract", O::ExtractMatch, Same),
        ("str_length", O::Nchar, Same),
        ("str_replace", O::ReplaceMatches, Other),
        ("str_replace_all", O::ReplaceMatches, Same),
        ("str_sub", O::ExtractMatch, Other),
        ("str_to_lower", O::ToLowercase, Same),
        ("str_to_upper", O::ToUppercase, Same),
        ("str_trim", O::Trim, Same),
        ("strip", O::Trim, Same),
        ("strptime", O::ParseDate, Same),
        ("sub", O::ReplaceMatches, Other),
        ("substr", O::ExtractMatch, Other),
        ("substring", O::ExtractMatch, Other),
        ("to_date", O::ParseDate, Same),
        ("to_datetime", O::ParseCivilDatetime, Same),
        ("to_lower", O::ToLowercase, Same),
        ("to_numeric", O::ParseDouble, Same),
        ("to_upper", O::ToUppercase, Same),
        ("tolower", O::ToLowercase, Same),
        ("toupper", O::ToUppercase, Same),
        ("trimws", O::Trim, Same),
        ("upper", O::ToUppercase, Same),
        ("var", O::Variance, Same),
        ("var_samp", O::Variance, Same),
        ("wday", O::Weekday, Other),
        ("weekdays", O::WeekdayName, Same),
        ("with_tz", O::WithTimeZone, Same),
        ("ymd", O::ParseDate, Other),
        ("ymd_hm", O::ParseInstant, Same),
        ("ymd_hms", O::ParseInstant, Same),
    ]
};

/// Whether `name` is a function of another language for whose task r8 has none, so that
/// a function of r8 with a near name does another: `cov`, near `cor`.
pub fn is_without_counterpart(name: &str) -> bool {
    name == "cov"
}

/// `the name of a function of another language -> the operator that does its
/// task, and the order of its arguments`: `grepl` gives `matches` and
/// [`ArgumentOrder::StringLast`]. A name in capital letters alone, as SQL writes `LN`, is
/// that of the same name in small letters.
pub fn foreign_function(name: &str) -> Option<(Operator, ArgumentOrder)> {
    let is_capitals = !name.bytes().any(|b| b.is_ascii_lowercase());
    let small = is_capitals.then(|| name.to_ascii_lowercase());
    let name = small.as_deref().unwrap_or(name);
    let at = FOREIGN.binary_search_by_key(&name, |f| f.0).ok()?;
    Some((FOREIGN[at].1, FOREIGN[at].2))
}

/// `(the name of a function of another language, the replacement of its call) -> the
/// replacement of the same meaning in r8's replace_matches()`: `\\1` of R's `gsub()`
/// and of `str_replace_all()` is `$1`, and their `$` is `$$`. `None` for another
/// backslash.
pub fn foreign_replacement(name: &str, to: &str) -> Option<String> {
    if !matches!(name, "gsub" | "str_replace_all") {
        return Some(to.to_string());
    }
    let mut out = String::with_capacity(to.len());
    let mut chars = to.chars().peekable();
    while let Some(c) = chars.next() {
        match c {
            '$' => out.push_str("$$"),
            '\\' => {
                let group = chars.next().filter(char::is_ascii_digit)?;
                let joined = |c: &char| c.is_alphanumeric() || *c == '_';
                match chars.peek().is_some_and(joined) {
                    true => out.extend(['$', '{', group, '}']),
                    false => out.extend(['$', group]),
                }
            }
            c => out.push(c),
        }
    }
    Some(out)
}

/// The arguments of `op` that every call writes by their names, in the order of their
/// operands, and the count of the operands before them, which have none: `group` of
/// `extract_match()` and `coefficient` of `cor()`, after 2 operands, and `date_format` of
/// `parse_date()`, `true_strings` and `false_strings` of `parse_logical()`, and `time_zone`
/// of `parse_instant()`, after 1.
pub fn named_arguments(op: Operator) -> Option<(&'static [&'static str], usize)> {
    match op {
        Operator::ExtractMatch => Some((&["group"], 2)),
        Operator::ParseDate => Some((&["date_format"], 1)),
        Operator::ParseLogical => Some((&["true_strings", "false_strings"], 1)),
        Operator::ParseInstant => Some((&["time_zone"], 1)),
        Operator::Cor => Some((&["coefficient"], 2)),
        _ => None,
    }
}

/// The names of the operands of `op`, in their order, by which a call can give them too:
/// `quantile(crp, p = 0.9)` is `quantile(crp, 0.9)`. The arguments of [`named_arguments`]
/// follow them. It is empty for a function that takes any number of values, such as
/// `pmin()`, and for one that no calculation over a table reads, such as `length()`.
pub fn operand_names(op: Operator) -> &'static [&'static str] {
    use Operator as O;
    match op {
        O::Count
        | O::NaCount
        | O::NNonmissing
        | O::NDistinct
        | O::Sum
        | O::Mean
        | O::Median
        | O::Sd
        | O::Variance
        | O::Rank
        | O::Min
        | O::Max
        | O::First
        | O::Last
        | O::IsNa
        | O::IsNan
        | O::IsFinite
        | O::Floor
        | O::Ceiling
        | O::Trunc
        | O::NanToMissing
        | O::OmitMissing
        | O::RequireNonmissing
        | O::Abs
        | O::Sign
        | O::Sqrt
        | O::Exp
        | O::Log
        | O::Log10
        | O::Log2
        | O::Log1p
        | O::Nchar
        | O::Trim
        | O::ToLowercase
        | O::ToUppercase
        | O::ParseDouble
        | O::ParseDate
        | O::ParseLogical
        | O::ParseInstant
        | O::ParseCivilDatetime
        | O::Date
        | O::Hour
        | O::Year
        | O::Month
        | O::Day
        | O::Weekday
        | O::WeekdayName
        | O::MonthName
        | O::AsInteger
        | O::AsDouble => &["x"],
        O::Quantile => &["x", "p"],
        O::Cor => &["x", "y"],
        O::Round => &["x", "digits"],
        O::FloorDiv => &["a", "b"],
        O::Contains => &["x", "part"],
        O::StartsWith => &["x", "prefix"],
        O::EndsWith => &["x", "suffix"],
        O::Matches | O::ExtractMatch => &["x", "pattern"],
        O::Replace => &["x", "from", "to"],
        O::ReplaceMatches => &["x", "pattern", "to"],
        O::ExtractPart => &["x", "separator", "position"],
        O::WithTimeZone => &["x", "time_zone"],
        O::MinutesBetween | O::HoursBetween | O::DaysBetween | O::YearsBetween => &["start", "end"],
        _ => &[],
    }
}

/// Whether `op` is one of [`VARIADIC`]: `and`, `or`, `+`, or `*`.
pub(crate) fn is_variadic(op: Operator) -> bool {
    VARIADIC.iter().any(|v| v.0 == op)
}

/// Whether r8's text calls `op` as a function, by its key in the IR (`cat`,
/// `variance`) or by its name in [`R8_NAMES`]: each operator that R writes as a
/// function, and `floor_div`. Every operator takes a side, so that a new operator is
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
        | O::IsNan
        | O::N
        | O::Count
        | O::Median
        | O::Sd
        | O::Variance
        | O::Quantile
        | O::NDistinct
        | O::NaCount
        | O::NNonmissing
        | O::First
        | O::Last
        | O::Log10
        | O::Log2
        | O::Log1p
        | O::Sign
        | O::Trunc
        | O::NanToMissing
        | O::OmitMissing
        | O::RequireNonmissing
        | O::IsFinite
        | O::InBounds
        | O::Disjoint
        | O::AsInteger
        | O::AsDouble
        | O::Colnames
        | O::Rownames
        | O::ColumnTypes
        | O::IsSubsequence
        | O::Contains
        | O::StartsWith
        | O::EndsWith
        | O::Matches
        | O::Trim
        | O::ToLowercase
        | O::ToUppercase
        | O::Replace
        | O::ReplaceMatches
        | O::ExtractMatch
        | O::ExtractPart
        | O::ParseDouble
        | O::ParseDate
        | O::ParseLogical
        | O::ParseInstant
        | O::ParseCivilDatetime
        | O::Cor
        | O::Map
        | O::Filter
        | O::Rank
        | O::RowNumber
        | O::Range
        | O::WithTimeZone
        | O::Date
        | O::Hour
        | O::Year
        | O::Month
        | O::Day
        | O::Weekday
        | O::WeekdayName
        | O::MonthName
        | O::MinutesBetween
        | O::HoursBetween
        | O::DaysBetween
        | O::YearsBetween => true,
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
        | O::NaRmIf
        | O::Each
        | O::Coalesce
        | O::Call => false,
    }
}

/// The operator that r8's text calls by the function `name`
/// ([`r8_spelling`] of [`Form::Function`]).
pub fn r8_function(name: &str) -> Option<Operator> {
    if let Some(v) = VARIADIC.iter().find(|v| v.1 == name) {
        return Some(v.0);
    }
    if let Some(v) = R8_NAMES.iter().find(|v| v.1 == name) {
        return Some(v.0);
    }
    Operator::parse(name).filter(|op| is_function(*op) && renamed_function(name).is_none())
}

/// r8's binary operators, each with its precedence, from `??`, the loosest,
/// at 1 to `^`, the tightest, at 8; the prefix operators `-` and `!` take
/// [`R8_PREFIX`]. `??` and `^` group from the right, the comparisons and `in` do
/// not group, and the others group from the left. Arithmetic beside `??` takes
/// parentheses ([`is_arithmetic`]).
pub(crate) const R8_INFIX: &[(&str, Operator, u8)] = &[
    ("??", Operator::Coalesce, R8_COALESCE),
    ("||", Operator::Or, 2),
    ("&&", Operator::And, 3),
    ("==", Operator::StrictEq, 4),
    ("!=", Operator::StrictNe, 4),
    ("<", Operator::Lt, 4),
    ("<=", Operator::Le, 4),
    (">", Operator::Gt, 4),
    (">=", Operator::Ge, 4),
    ("in", Operator::In, 4),
    ("+", Operator::Add, 5),
    ("-", Operator::Sub, 5),
    ("*", Operator::Mul, 6),
    ("/", Operator::Div, 6),
    ("%", Operator::FloorMod, 6),
    ("^", Operator::Pow, 8),
];

/// The precedence of `??`, the loosest.
pub(crate) const R8_COALESCE: u8 = 1;

/// The precedence of r8's prefix operators, `-` and `!`: tighter than every
/// binary operator but `^`, so that `-a^2` is `-(a^2)` and `!a ^ 2` is
/// `!(a ^ 2)`.
pub(crate) const R8_PREFIX: u8 = 7;

/// The precedence of r8's comparisons and `in`, which take no comparison as an
/// operand without parentheses.
pub(crate) const R8_COMPARISON: u8 = 4;

/// Whether `op` between two operands is arithmetic, which takes parentheses as an
/// operand of `??` in r8's text and in R's: `dose ?? 0.0 + 1.0` is refused, since a
/// reader can take it as `(dose ?? 0.0) + 1.0`.
pub fn is_arithmetic(op: Operator) -> bool {
    R8_INFIX.iter().any(|x| x.1 == op && x.2 > R8_COMPARISON)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_replacement_of_r_takes_the_references_of_r8() {
        let of = |to| foreign_replacement("gsub", to);
        assert_eq!(of(r"\1 mg").as_deref(), Some("$1 mg"));
        assert_eq!(of(r"\2x\1").as_deref(), Some("${2}x$1"));
        assert_eq!(of("$5").as_deref(), Some("$$5"));
        assert_eq!(of(r"\U").as_deref(), None);
        assert_eq!(of(r"\").as_deref(), None);
        assert_eq!(
            foreign_replacement("replace_all", "$1").as_deref(),
            Some("$1")
        );
    }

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
        for (op, name, key) in [
            (Operator::IsNa, "is_missing", "is_na"),
            (Operator::IsNull, "is_nothing", "is_null"),
            (Operator::NaCount, "n_missing", "na_count"),
            (Operator::Nchar, "n_chars", "nchar"),
            (Operator::Cat, "concat", "cat"),
        ] {
            assert_eq!(r8_spelling(op, Form::Function), Some(name));
            assert_eq!((r8_function(key), renamed_function(key)), (None, Some(op)));
            assert_eq!(renamed_function(name), None);
        }
        assert_eq!(r8_spelling(Operator::Not, Form::Prefix), Some("!"));
        assert_eq!(r8_spelling(Operator::Not, Form::Infix), None);
        assert!(is_na_rm_allowed(Operator::Quantile));
        assert!(!is_na_rm_allowed(Operator::N));
        assert!(!is_na_rm_allowed(Operator::NaCount));
    }

    /// A name of another language is in order, is none of r8's, and gives a
    /// function that r8's text writes, or `if`.
    #[test]
    fn each_foreign_function_has_its_counterpart() {
        assert!(FOREIGN.is_sorted_by(|a, b| a.0 < b.0));
        for (name, op, order) in FOREIGN {
            assert_eq!(foreign_function(name), Some((*op, *order)));
            assert_eq!((r8_function(name), renamed_function(name)), (None, None));
            // `if` is written with braces, as no function is.
            let is_infix = r8_spelling(*op, Form::Infix).is_some();
            let written = r8_spelling(*op, Form::Function).is_some() || *op == Operator::If;
            let written = written || is_infix;
            assert!(written, "{name}");
        }
        assert_eq!(foreign_function("matches"), None);
        assert_eq!(foreign_function("LN"), foreign_function("ln"));
        assert_eq!(foreign_function("Ln"), None);
    }

    /// An operator in r8's text: its operator, its form, and its spelling.
    fn written() -> Vec<(Operator, Form, &'static str)> {
        let mut out: Vec<_> = R8_INFIX.iter().map(|x| (x.1, Form::Infix, x.0)).collect();
        out.extend([
            (Operator::Sub, Form::Prefix, "-"),
            (Operator::Not, Form::Prefix, "!"),
        ]);
        out
    }

    /// The text of the operator `op` of the form `form` over the operands
    /// `a`, and `b` where it is infix.
    fn apply(op: &'static str, form: Form, a: &str, b: &str) -> String {
        match form {
            Form::Prefix => format!("{op}{a}"),
            _ => format!("{a} {op} {b}"),
        }
    }

    /// A tree's shape, `(op a b)`, without places.
    fn shape(e: &crate::ParsedExpr) -> String {
        match e.kind() {
            crate::ParsedExprKind::Path(names) => names[0].0.to_string(),
            crate::ParsedExprKind::Call { op, args } => {
                let args: Vec<String> = args.iter().map(shape).collect();
                format!("({} {})", op.as_str(), args.join(" "))
            }
            other => format!("{other:?}"),
        }
    }

    /// The shape of the operator `op` of the form `form` over `a`, and `b`
    /// where it is infix.
    fn node(op: Operator, form: Form, a: &str, b: &str) -> String {
        match form {
            Form::Prefix => format!("({} {a})", op.as_str()),
            _ => format!("({} {a} {b})", op.as_str()),
        }
    }

    /// For every pair of r8's operators, on each side, the operand in
    /// parentheses reads back to the tree, and the operand without them reads
    /// back exactly where `is_r8_parentheses_required` is false.
    #[test]
    fn every_pair_of_operators_reads_back_as_the_predicate_states() {
        let mut checked = 0;
        for (outer, outer_form, o) in written() {
            for (inner, inner_form, i) in written() {
                let sides: &[bool] = match outer_form {
                    Form::Prefix => &[false],
                    _ => &[false, true],
                };
                for &right in sides {
                    let inner_text = apply(i, inner_form, "a", "b");
                    let inner_tree = node(inner, inner_form, "a", "b");
                    let (bare, grouped, tree) = match (outer_form, right) {
                        (Form::Prefix, _) => (
                            format!("{o}{inner_text}"),
                            format!("{o}({inner_text})"),
                            node(outer, outer_form, &inner_tree, ""),
                        ),
                        (_, false) => (
                            format!("{inner_text} {o} c"),
                            format!("({inner_text}) {o} c"),
                            node(outer, outer_form, &inner_tree, "c"),
                        ),
                        (_, true) => (
                            format!("c {o} {inner_text}"),
                            format!("c {o} ({inner_text})"),
                            node(outer, outer_form, "c", &inner_tree),
                        ),
                    };
                    let read = |t: &str| crate::parse(t).ok().map(|e| shape(&e));
                    assert_eq!(read(&grouped).as_deref(), Some(tree.as_str()), "{grouped}");
                    let required =
                        is_r8_parentheses_required(outer, outer_form, inner, inner_form, right);
                    assert_eq!(
                        read(&bare).as_deref() == Some(tree.as_str()),
                        !required,
                        "{bare}: required {required}"
                    );
                    checked += 1;
                }
            }
        }
        assert_eq!(checked, 16 * 18 * 2 + 2 * 18);
        let f = Form::Function;
        assert!(!is_r8_parentheses_required(
            Operator::Sum,
            f,
            Operator::Add,
            Form::Infix,
            false
        ));
        assert!(!is_r8_parentheses_required(
            Operator::Add,
            Form::Infix,
            Operator::Sum,
            f,
            false
        ));
    }
}
