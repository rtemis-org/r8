//! The operators of the rule dialect, each named in the IR's JSONLogic form
//! by its key.

macro_rules! operators {
    ($($(#[$doc:meta])* $v:ident = $s:literal),* $(,)?) => {
        /// An operator of the rule dialect, named in JSONLogic by its text.
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        #[repr(u8)]
        pub enum Operator {
            $($(#[$doc])* $v),*
        }

        impl Operator {
            /// Every operator of the dialect, in the order of its declaration.
            pub const ALL: &'static [Operator] = &[$(Operator::$v),*];

            /// The operator named `s`, if the dialect has one.
            pub fn parse(s: &str) -> Option<Operator> {
                match s {
                    $($s => Some(Operator::$v),)*
                    _ => None,
                }
            }

            /// The operator's JSONLogic name.
            pub fn as_str(self) -> &'static str {
                match self {
                    $(Operator::$v => $s),*
                }
            }
        }
    };
}

operators! {
    /// `===`: strict equality.
    StrictEq = "===",
    /// `!==`: strict inequality.
    StrictNe = "!==",
    /// `==`: JSONLogic's loose equality, which R8 rules reject.
    LooseEq = "==",
    /// `!=`: JSONLogic's loose inequality, which R8 rules reject.
    LooseNe = "!=",
    /// `<`.
    Lt = "<",
    /// `<=`.
    Le = "<=",
    /// `>`.
    Gt = ">",
    /// `>=`.
    Ge = ">=",
    /// `!`: negation.
    Not = "!",
    /// `+`.
    Add = "+",
    /// `-`: subtraction or negation.
    Sub = "-",
    /// `*`.
    Mul = "*",
    /// `/`.
    Div = "/",
    /// `floor_mod`: the remainder of floored division, of the sign of the
    /// divisor, as R's `%%` and Python's `%`: `floor_mod(-5, 3)` is 1.
    /// JSONLogic's `%` is the truncated remainder of JavaScript, of the sign of
    /// the dividend (`-5 % 3` is -2), and a rule that holds `%` is refused
    /// with `rule_truncated_remainder` (`rules::compile`).
    FloorMod = "floor_mod",
    /// `floor_div`: floored division, the greatest whole number at most the
    /// quotient, as R's `%/%` and Python's `//`: `floor_div(-5, 3)` is -2. With
    /// `floor_mod`, `x == floor_div(x, y) * y + floor_mod(x, y)`.
    FloorDiv = "floor_div",
    /// `min`.
    Min = "min",
    /// `max`.
    Max = "max",
    /// `in`: membership in an array.
    In = "in",
    /// `cat`: string concatenation.
    Cat = "cat",
    /// `length`.
    Length = "length",
    /// `subset`.
    Subset = "subset",
    /// `non_increasing`.
    NonIncreasing = "non_increasing",
    /// `non_decreasing`.
    NonDecreasing = "non_decreasing",
    /// `floor`.
    Floor = "floor",
    /// `ceiling`.
    Ceiling = "ceiling",
    /// `round`: a number rounded to a whole one, or to the decimal places that the
    /// second operand, a whole constant, states. The number that the double holds
    /// decides, and an exact half goes to the even digit.
    Round = "round",
    /// `nrow`.
    Nrow = "nrow",
    /// `ncol`.
    Ncol = "ncol",
    /// `dim`.
    Dim = "dim",
    /// `is_null`: a presence test.
    IsNull = "is_null",
    /// `is_variant`.
    IsVariant = "is_variant",
    /// `levels`.
    Levels = "levels",
    /// `all`.
    All = "all",
    /// `any`.
    Any = "any",
    /// `if`.
    If = "if",
    /// `and`.
    And = "and",
    /// `or`.
    Or = "or",
    /// `abs`: the absolute value of a number.
    Abs = "abs",
    /// `sum`: the double nearest the exact sum of numbers, ties to even; the
    /// empty sum is 0.
    Sum = "sum",
    /// `nchar`: the number of Unicode code points of a string.
    Nchar = "nchar",
    /// `mean`: the exact sum of numbers, rounded, over their count.
    Mean = "mean",
    /// `pmin`: the least of the operands.
    Pmin = "pmin",
    /// `pmax`: the greatest of the operands.
    Pmax = "pmax",
    /// `sqrt`.
    Sqrt = "sqrt",
    /// `log`: the natural logarithm.
    Log = "log",
    /// `exp`.
    Exp = "exp",
    /// `is_na`: the value is missing; false of `NaN`.
    IsNa = "is_na",
    /// `is_nan`: the number is `NaN`; false of a missing value.
    IsNan = "is_nan",
    /// `^`: a power of a number.
    Pow = "^",
    /// `n`: the number of rows of a table, or of a group of its rows.
    N = "n",
    /// `count`: the number of rows of a table, or of a group, where a condition
    /// is true.
    Count = "count",
    /// `median`: the middle number of a column, or the mean of the two middle
    /// ones.
    Median = "median",
    /// `na_rm`: the cells of the operand of an aggregate that are not
    /// missing, which R writes as the argument `na.rm = TRUE`.
    NaRm = "na_rm",
    /// `na_rm_if`: the operands of an aggregate after the first, without their missing cells
    /// where the first, a logical that a workflow gives at the run, is true.
    NaRmIf = "na_rm_if",
    /// `each`: a column of a selection of a table's columns, which a call over
    /// a table expands into one expression for each selected column
    /// (`rules::calc::expanded`); its operands are pairs of an argument's
    /// name and its strings, `["names", ["alpha", "beta"], "base_type",
    /// ["double"]]`, and none select every column.
    Each = "each",
    /// `call`: a call of a typed function, `["ns::f", "x", operand, "trim",
    /// 0.2]`: the function's qualified name, then each argument given, by
    /// its parameter's name. Only the expressions of table functions call one.
    Call = "call",
    /// `sd`: the sample standard deviation of the cells of a column, over
    /// n − 1.
    Sd = "sd",
    /// `variance`: the sample variance of the cells of a column, over n − 1,
    /// which R writes `var()`.
    Variance = "variance",
    /// `quantile`: the quantile of the cells of a column at a probability, by
    /// the linear interpolation of the order statistics (R's type 7).
    Quantile = "quantile",
    /// `n_distinct`: the number of distinct values of a column, its missing
    /// cells one value.
    NDistinct = "n_distinct",
    /// `na_count`: the number of missing cells of a column.
    NaCount = "na_count",
    /// `n_nonmissing`: the number of cells of a column that are not missing, `NaN` among them.
    NNonmissing = "n_nonmissing",
    /// `first`: the cell of the first row of a table, or of a group of its
    /// rows.
    First = "first",
    /// `last`: the cell of the last row of a table, or of a group of its rows.
    Last = "last",
    /// `log10`: the logarithm to base 10.
    Log10 = "log10",
    /// `log2`: the logarithm to base 2.
    Log2 = "log2",
    /// `log1p`: the natural logarithm of 1 plus a number.
    Log1p = "log1p",
    /// `sign`: -1, 0, or 1, as a number is negative, zero, or positive.
    Sign = "sign",
    /// `trunc`: a number rounded toward zero.
    Trunc = "trunc",
    /// `nan_to_missing`: a number, and a missing value for `NaN`.
    NanToMissing = "nan_to_missing",
    /// `omit_missing`: the items of an array, or the cells that an aggregate reads, without
    /// those that are missing. `NaN` stays.
    OmitMissing = "omit_missing",
    /// `require_nonmissing`: the value, and an error where it is missing. `NaN` stays.
    RequireNonmissing = "require_nonmissing",
    /// `is_finite`: a number that is neither missing, `NaN`, nor infinite.
    IsFinite = "is_finite",
    /// `??`: its left operand, and its right one where the left one is missing.
    Coalesce = "??",
    /// `in_bounds`: every position of a position or a vector of positions
    /// names one of a count of elements.
    InBounds = "in_bounds",
    /// `disjoint`: no element of the first vector is in the second.
    Disjoint = "disjoint",
    /// `as_integer`: a whole number within R's integers, as an integer.
    AsInteger = "as_integer",
    /// `as_double`: a number as a double.
    AsDouble = "as_double",
    /// `colnames`: the names of the columns of a table or of a matrix, in
    /// order; missing where a matrix has none.
    Colnames = "colnames",
    /// `rownames`: the names of the rows of a matrix, in order; missing where it
    /// has none.
    Rownames = "rownames",
    /// `column_types`: the types of the columns of a table, in order, compared by
    /// `==`.
    ColumnTypes = "column_types",
    /// `is_subsequence`: the first vector is the second with elements left out
    /// and the order kept.
    IsSubsequence = "is_subsequence",
    /// `contains`: a string holds a text, or one of a list of texts.
    Contains = "contains",
    /// `starts_with`: a string begins with a text, or with one of a list.
    StartsWith = "starts_with",
    /// `ends_with`: a string ends with a text, or with one of a list.
    EndsWith = "ends_with",
    /// `matches`: a regular expression, or one of a list, matches anywhere in a
    /// string.
    Matches = "matches",
    /// `trim`: a string without the white space at both ends.
    Trim = "trim",
    /// `to_lowercase`: a string in lowercase, by Unicode's full case mapping.
    ToLowercase = "to_lowercase",
    /// `to_uppercase`: a string in uppercase, by Unicode's full case mapping.
    ToUppercase = "to_uppercase",
    /// `replace`: a string with each occurrence of a text replaced by another.
    Replace = "replace",
    /// `replace_matches`: a string with each match of a regular expression replaced.
    ReplaceMatches = "replace_matches",
    /// `extract_match`: the first match of a regular expression in a string, or one
    /// group of it, the third operand; missing where there is none.
    ExtractMatch = "extract_match",
    /// `extract_part`: the part of a string at a position, counted from 1, between
    /// separators; missing past the last one.
    ExtractPart = "extract_part",
    /// `parse_double`: the number that a string writes, a double.
    ParseDouble = "parse_double",
    /// `parse_date`: the date that a string writes, as `2026-01-31` or by a format, the
    /// second operand.
    ParseDate = "parse_date",
    /// `parse_logical`: the logical that a string writes, `true` or `false`, or one of the
    /// strings that the second operand holds for true and the third for false.
    ParseLogical = "parse_logical",
    /// `parse_instant`: the date-time that a string writes, an instant, by its offset or in
    /// the zone that the second operand names.
    ParseInstant = "parse_instant",
    /// `parse_civil_datetime`: the civil date-time that a string writes, without an offset.
    ParseCivilDatetime = "parse_civil_datetime",
    /// `cor`: the correlation of two columns over the rows of a group. A third operand
    /// names a coefficient other than Pearson's: `"spearman"`.
    Cor = "cor",
    /// `map`: a value for each item of an array, by a function of the item, the second
    /// operand; it stands in a calculation over an array.
    Map = "map",
    /// `filter`: the items of an array for which a condition of the item, the second
    /// operand, is true; it stands in a calculation over an array.
    Filter = "filter",
    /// `rank`: the place of each cell of a column in ascending order among the rows of a
    /// group, from 1. Equal cells have the mean of their places.
    Rank = "rank",
    /// `range`: the smallest and the largest value of an array, an array of two; it stands
    /// in a calculation over an array.
    Range = "range",
    /// `row_number`: the place of each row among the rows of a group, in their order, from
    /// 1. It takes no operand.
    RowNumber = "row_number",
    /// `with_time_zone`: an instant, whose clock is that of the zone that the second operand
    /// names.
    WithTimeZone = "with_time_zone",
    /// `date`: the date of a date-time, of an instant as a clock of its zone reads it.
    Date = "date",
    /// `hour`: the hour of a date-time, 0 to 23, of an instant as a clock of its zone reads it.
    Hour = "hour",
    /// `year`: the year of a date, or of a date-time as [`Operator::Date`] reads it.
    Year = "year",
    /// `month`: the month of a date or of a date-time, 1 to 12.
    Month = "month",
    /// `day`: the day of the month of a date or of a date-time, 1 to 31.
    Day = "day",
    /// `weekday`: the day of the week of a date or of a date-time, from 1, Monday, to 7.
    Weekday = "weekday",
    /// `weekday_name`: the English name of the day of the week, from Monday to Sunday.
    WeekdayName = "weekday_name",
    /// `month_name`: the English name of the month, from January to December.
    MonthName = "month_name",
    /// `minutes_between`: the minutes from an instant to another, negative where the second is
    /// earlier.
    MinutesBetween = "minutes_between",
    /// `hours_between`: the hours from an instant to another.
    HoursBetween = "hours_between",
    /// `days_between`: the days from a date to another, or from an instant to another, each
    /// of 24 hours.
    DaysBetween = "days_between",
    /// `years_between`: the birthdays passed from a date, or an instant as a clock of its zone
    /// reads it, to another, and the share of the current year.
    YearsBetween = "years_between",
}
