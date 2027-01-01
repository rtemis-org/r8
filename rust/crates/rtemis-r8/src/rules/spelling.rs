//! The table of the rule dialect's spellings: each operator as R writes it,
//! its form, and whether it takes `na_rm`.
//!
//! One table, [`SPELLINGS`], which the writer of rule text
//! ([`crate::rules::text`]) and R's reader of rules (the binding's
//! `fieldtype.rs`) read, so that an operator has one R spelling in every print,
//! message, and reading. `&` and `|`, R's elementwise spellings of `and` and
//! `or`, and `n_chars` and `concat`, second names of `nchar` and `paste0`, are read and not written. The
//! aggregates that take `na_rm` are [`is_na_rm_allowed`]'s. r8's spellings
//! are `rtemis_r8_parser::r8_spelling`'s, which r8's parser reads.

use crate::ir::Operator;

pub use rtemis_r8_parser::{Form, is_na_rm_allowed};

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
    s(Operator::Coalesce, "%??%", Infix),
    s(Operator::Not, "!", Prefix),
    s(Operator::In, "%in%", Infix),
    s(Operator::IsNa, "is.na", Function),
    s(Operator::IsNan, "is.nan", Function),
    s(Operator::IsNull, "is.null", Function),
    s(Operator::IsVariant, "is_variant", Function),
    s(Operator::Length, "length", Function),
    s(Operator::Nchar, "nchar", Function),
    s(Operator::Nchar, "n_chars", Alias),
    s(Operator::Contains, "contains", Function),
    s(Operator::StartsWith, "starts_with", Function),
    s(Operator::EndsWith, "ends_with", Function),
    s(Operator::Matches, "matches", Function),
    s(Operator::Trim, "trim", Function),
    s(Operator::ToLowercase, "to_lowercase", Function),
    s(Operator::ToUppercase, "to_uppercase", Function),
    s(Operator::Cat, "paste0", Function),
    s(Operator::Cat, "concat", Alias),
    s(Operator::Replace, "replace", Function),
    s(Operator::ReplaceMatches, "replace_matches", Function),
    s(Operator::ExtractMatch, "extract_match", Function),
    s(Operator::ExtractPart, "extract_part", Function),
    s(Operator::ParseDouble, "parse_double", Function),
    s(Operator::ParseDate, "parse_date", Function),
    s(Operator::ParseLogical, "parse_logical", Function),
    s(Operator::ParseInstant, "parse_instant", Function),
    s(
        Operator::ParseCivilDatetime,
        "parse_civil_datetime",
        Function,
    ),
    s(Operator::WithTimeZone, "with_time_zone", Function),
    s(Operator::Date, "date", Function),
    s(Operator::Hour, "hour", Function),
    s(Operator::Year, "year", Function),
    s(Operator::Month, "month", Function),
    s(Operator::Day, "day", Function),
    s(Operator::Weekday, "weekday", Function),
    s(Operator::WeekdayName, "weekday_name", Function),
    s(Operator::MonthName, "month_name", Function),
    s(Operator::MinutesBetween, "minutes_between", Function),
    s(Operator::HoursBetween, "hours_between", Function),
    s(Operator::DaysBetween, "days_between", Function),
    s(Operator::YearsBetween, "years_between", Function),
    s(Operator::Nrow, "nrow", Function),
    s(Operator::Ncol, "ncol", Function),
    s(Operator::Dim, "dim", Function),
    s(Operator::Colnames, "colnames", Function),
    s(Operator::Rownames, "rownames", Function),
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
    s(Operator::NanToMissing, "nan_to_missing", Function),
    s(Operator::OmitMissing, "omit_missing", Function),
    s(Operator::RequireNonmissing, "require_nonmissing", Function),
    s(Operator::IsFinite, "is.finite", Function),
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
    s(Operator::Cor, "cor", Function),
    s(Operator::Rank, "rank", Function),
    s(Operator::RowNumber, "row_number", Function),
    s(Operator::NDistinct, "n_distinct", Function),
    s(Operator::NaCount, "na_count", Function),
    s(Operator::NNonmissing, "n_nonmissing", Function),
    s(Operator::First, "first", Function),
    s(Operator::Last, "last", Function),
    s(Operator::N, "n", Function),
    s(Operator::Count, "count", Function),
    s(Operator::All, "all", Function),
    s(Operator::Any, "any", Function),
    s(Operator::Subset, "subset", Function),
    s(Operator::ColumnTypes, "column_types", Function),
    s(Operator::IsSubsequence, "is_subsequence", Function),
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
/// count of operands than two, each with its name in R's text: `` `&&` ``,
/// `` `||` ``, `` `+` ``, and `` `*` ``, as in `` `&&`(a, b, c) ``; r8's text
/// names them `and`, `or`, `add`, and `mul`
/// ([`rtemis_r8_parser::r8_spelling`]). Two operands are infix in both
/// notations, and r8's parser refuses `and(a, b)` and the like as second
/// spellings.
pub(crate) const VARIADIC: &[(Operator, &str)] = &[
    (Operator::And, "`&&`"),
    (Operator::Or, "`||`"),
    (Operator::Add, "`+`"),
    (Operator::Mul, "`*`"),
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
            Operator::NaRmIf,
            Operator::Each,
            Operator::Call,
            Operator::LooseEq,
            Operator::LooseNe,
            Operator::Map,
            Operator::Filter,
            Operator::Range,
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
    }

    /// r8's text calls as a function each operator that R writes as one,
    /// `floor_div`, and the operators of [`VARIADIC`] by their names in r8's
    /// text, `and`, `or`, `add`, and `mul`; the crate's table of r8's
    /// spellings and this table agree.
    #[test]
    fn r8_s_functions_are_r_s_functions_and_floor_div() {
        use rtemis_r8_parser::r8_spelling;
        for &op in Operator::ALL {
            let variadic = [
                (Operator::And, "and"),
                (Operator::Or, "or"),
                (Operator::Add, "add"),
                (Operator::Mul, "mul"),
            ]
            .into_iter()
            .find(|v| v.0 == op)
            .map(|v| v.1);
            assert_eq!(variadic.is_some(), is_variadic(op), "{op:?}");
            let named = op == Operator::FloorDiv
                || SPELLINGS
                    .iter()
                    .any(|x| x.op == op && x.form == Form::Function);
            // The tests of a missing and of an absent value and the counts of the
            // missing cells and of the characters take r8's words.
            let own = match op {
                Operator::IsNa => Some("is_missing"),
                Operator::IsNull => Some("is_nothing"),
                Operator::NaCount => Some("n_missing"),
                Operator::Nchar => Some("n_chars"),
                Operator::Cat => Some("concat"),
                Operator::Map | Operator::Filter | Operator::Range => Some(op.as_str()),
                _ => None,
            };
            let want = variadic.or(own).or(named.then(|| op.as_str()));
            assert_eq!(r8_spelling(op, Form::Function), want, "{op:?}");
        }
    }
}
