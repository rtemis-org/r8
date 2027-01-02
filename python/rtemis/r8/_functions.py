"""The functions of r8 in an expression of columns: `r8.mean(col.age)`.

Each has the name of r8's function, its arguments in r8's order, and gives an expression,
which a table or a rule computes. One argument at least is an expression, since a program
computes with the values that it holds by Python's functions. `n()` and `row_number()` take
none.

Six have the names of Python's builtins: `r8.abs()`, `r8.max()`, `r8.min()`,
`r8.range()`, `r8.round()`, and `r8.sum()`.

r8's text in a template string writes the rest: a function of each item of an array,
`t"all(dose, .x > 0)"`, `is_missing()`, and the argument `skip_missing`, as in
`t"mean(crp, skip_missing = true)"`.
"""

from collections.abc import Sequence
from typing import Literal

from rtemis.r8 import _core
from rtemis.r8._core import Expr, Rule
from rtemis.r8._expr import Operand

_call = _core.call_function


def is_in(x: Operand, values: Operand) -> Expr:
    """Whether the value is one of `values`, r8's `x in values`.

    `values` is a list of constants, or a column that holds lists. One value for
    each row, missing where the row's value is.

    Example::

        labs.filter(r8.is_in(col.site, ["north", "east"]))
    """
    return _call("is_in", x, values)


def if_else(
    condition: Expr | Rule, yes: Operand, no: Operand | Rule, *more: Operand | Rule
) -> Expr:
    """`yes` where the condition is true, and `no` where it is false, r8's
    `if condition { yes } else { no }`.

    More conditions follow as pairs, each before its value, and the last argument is
    the value of the other rows: `r8.if_else(a, x, b, y, z)` is
    `if a { x } else if b { y } else { z }`. A missing condition gives a missing
    value.

    Example::

        labs.set({"result": r8.if_else(col.age > 60, "old", "young")})
    """
    return _call("if_else", condition, yes, no, *more)


def fill_missing(x: Operand, value: Operand) -> Expr:
    """`x`, with `value` in place of each missing value, r8's `x ?? value`.

    A condition that is missing in a row takes `False` or `True` so.

    Example::

        labs.filter(r8.fill_missing(col.crp > 8, False))
    """
    return _call("fill_missing", x, value)


def n() -> Expr:
    """The number of rows.

    One value of all rows, or of those of each group of `by`.

    Example::

        labs.summarize({"result": r8.n()}, by="site")
    """
    return _call("n")


def count(x: Expr | Rule) -> Expr:
    """The number of rows where the condition is true.

    One value of all rows, or of those of each group of `by`. If a value is missing,
    so is the result.

    Example::

        labs.summarize({"result": r8.count(col.crp > 10)}, by="site")
    """
    return _call("count", x)


def n_missing(x: Expr) -> Expr:
    """The number of missing values.

    One value of all rows, or of those of each group of `by`.

    Example::

        labs.summarize({"result": r8.n_missing(col.crp)}, by="site")
    """
    return _call("n_missing", x)


def n_nonmissing(x: Expr) -> Expr:
    """The number of values that are not missing; `nan` is a number, and is counted.

    One value of all rows, or of those of each group of `by`.

    Example::

        labs.summarize({"result": r8.n_nonmissing(col.crp)}, by="site")
    """
    return _call("n_nonmissing", x)


def n_distinct(x: Expr) -> Expr:
    """The number of different values.

    One value of all rows, or of those of each group of `by`. All missing values
    together count as one.

    Example::

        labs.summarize({"sites": r8.n_distinct(col.site)})
    """
    return _call("n_distinct", x)


def sum(x: Expr) -> Expr:
    """The sum of the numbers.

    One value of all rows, or of those of each group of `by`. If a value is missing,
    so is the result.

    Example::

        labs.summarize({"result": r8.sum(col.crp)}, by="site")
    """
    return _call("sum", x)


def mean(x: Expr) -> Expr:
    """The mean of the numbers.

    One value of all rows, or of those of each group of `by`. If a value is missing,
    so is the result.

    Example::

        labs.summarize({"result": r8.mean(col.crp)}, by="site")
    """
    return _call("mean", x)


def median(x: Expr) -> Expr:
    """The number in the middle, when they are sorted.

    One value of all rows, or of those of each group of `by`. If a value is missing,
    so is the result. Of an even count, it is the mean of the two in the middle.

    Example::

        labs.summarize({"result": r8.median(col.crp)}, by="site")
    """
    return _call("median", x)


def quantile(x: Operand, p: Operand) -> Expr:
    """The number below which the part `p` of the numbers lies, 0.9 for 90%.

    One value of all rows, or of those of each group of `by`. If a value is missing,
    so is the result. Where the quantile falls between two numbers, it is computed
    from both, as NumPy does by default.

    Example::

        labs.summarize({"result": r8.quantile(col.crp, 0.9)}, by="site")
    """
    return _call("quantile", x, p)


def sd(x: Expr) -> Expr:
    """The standard deviation of the numbers.

    One value of all rows, or of those of each group of `by`. If a value is missing,
    so is the result. It divides by the count minus 1, so one number alone gives a
    missing value.

    Example::

        labs.summarize({"result": r8.sd(col.crp)}, by="site")
    """
    return _call("sd", x)


def variance(x: Expr) -> Expr:
    """The variance of the numbers.

    One value of all rows, or of those of each group of `by`. If a value is missing,
    so is the result. It divides by the count minus 1, so one number alone gives a
    missing value.

    Example::

        labs.summarize({"result": r8.variance(col.crp)}, by="site")
    """
    return _call("variance", x)


def cor(
    x: Operand, y: Operand, *, coefficient: Literal["pearson", "spearman"] | None = None
) -> Expr:
    """The correlation of two columns of numbers, from -1 to 1.

    One value of all rows, or of those of each group of `by`. If a value is missing,
    so is the result. `"pearson"`, the default, correlates the values, and
    `"spearman"` their ranks. If all numbers of a column are equal, the result is
    missing.

    Example::

        labs.summarize({"r": r8.cor(col.age, col.crp, coefficient="spearman")})
    """
    return _call("cor", x, y, coefficient=coefficient)


def rank(x: Expr) -> Expr:
    """The place of each value when they are sorted, from 1.

    One value for each row, among all rows or those of its group of `by`. Equal
    values share the mean of their places, `r8.rank(-x)` gives 1 to the largest
    number, and a missing value has no rank.

    Example::

        labs.set({"place": r8.rank(col.crp)}, by="site")
    """
    return _call("rank", x)


def row_number() -> Expr:
    """The number of each row in the order of the table, from 1.

    The rows are numbered within each group of `by`.

    Example::

        labs.set({"nth": r8.row_number()}, by="site")
    """
    return _call("row_number")


def min(x: Operand, *more: Operand) -> Expr:
    """The smallest number, or the earliest date.

    One value of all rows, or of those of each group of `by`. If a value is missing,
    so is the result. Of several columns, it is the smallest of all their values.
    `r8.pmin()` compares the values of each row.

    Example::

        labs.summarize({"result": r8.min(col.visit)}, by="site")
    """
    return _call("min", x, *more)


def max(x: Operand, *more: Operand) -> Expr:
    """The largest number, or the latest date.

    One value of all rows, or of those of each group of `by`. If a value is missing,
    so is the result. Of several columns, it is the largest of all their values.
    `r8.pmax()` compares the values of each row.

    Example::

        labs.summarize({"result": r8.max(col.visit)}, by="site")
    """
    return _call("max", x, *more)


def first(x: Expr) -> Expr:
    """The value in the first row.

    One value of all rows, or of those of each group of `by`. If that value is
    missing, so is the result.

    Example::

        labs.summarize({"result": r8.first(col.crp)}, by="site")
    """
    return _call("first", x)


def last(x: Expr) -> Expr:
    """The value in the last row.

    One value of all rows, or of those of each group of `by`. If that value is
    missing, so is the result.

    Example::

        labs.summarize({"result": r8.last(col.crp)}, by="site")
    """
    return _call("last", x)


def pmin(*values: Operand) -> Expr:
    """The smallest of two or more numbers in each row.

    Missing where one of them is missing.

    Example::

        labs.set({"result": r8.pmin(col.crp, 20.0)})
    """
    return _call("pmin", *values)


def pmax(*values: Operand) -> Expr:
    """The largest of two or more numbers in each row.

    Missing where one of them is missing.

    Example::

        labs.set({"result": r8.pmax(col.crp, 20.0)})
    """
    return _call("pmax", *values)


def round(x: Expr, digits: int | None = None) -> Expr:
    """The number rounded to a whole one, or to `digits` decimal places.

    One value for each row, missing where the row's value is. -2 digits round to
    hundreds. A half goes to the even digit: 2.5 to 2. The double held decides:
    2.675 rounds to 2.67.

    Example::

        labs.set({"result": r8.round(col.crp / col.age, 2)})
    """
    return _call("round", x, digits=digits)


def floor(x: Expr) -> Expr:
    """The number rounded down to a whole number.

    One value for each row, missing where the row's value is.

    Example::

        labs.set({"result": r8.floor(col.age / 10)})
    """
    return _call("floor", x)


def ceiling(x: Expr) -> Expr:
    """The number rounded up to a whole number.

    One value for each row, missing where the row's value is.

    Example::

        labs.set({"result": r8.ceiling(col.crp)})
    """
    return _call("ceiling", x)


def trunc(x: Expr) -> Expr:
    """The number without its decimal places.

    One value for each row, missing where the row's value is. It rounds toward 0:
    -1.7 gives -1, where `r8.floor()` gives -2.

    Example::

        labs.set({"result": r8.trunc(col.crp - 20)})
    """
    return _call("trunc", x)


def floor_div(a: Operand, b: Operand) -> Expr:
    """How many whole times `b` goes into `a`, r8's function for `a // b`.

    One value for each row, missing where the row's value is. It rounds down, so -1
    by 7 gives -1. An integer divided by 0 raises an error.

    Example::

        labs.set({"result": r8.floor_div(col.age, 10)})
    """
    return _call("floor_div", a, b)


def abs(x: Expr) -> Expr:
    """The number without its sign.

    One value for each row, missing where the row's value is.

    Example::

        labs.set({"result": r8.abs(col.crp - 10)})
    """
    return _call("abs", x)


def sign(x: Expr) -> Expr:
    """1 for a number above 0, -1 for one below it, and 0 for 0.

    One value for each row, missing where the row's value is.

    Example::

        labs.set({"result": r8.sign(col.crp - 10)})
    """
    return _call("sign", x)


def sqrt(x: Expr) -> Expr:
    """The square root of the number.

    One value for each row, missing where the row's value is. A negative number
    gives `nan`.

    Example::

        labs.set({"result": r8.sqrt(col.crp)})
    """
    return _call("sqrt", x)


def log(x: Expr) -> Expr:
    """The natural logarithm of the number.

    One value for each row, missing where the row's value is. 0 gives `-inf`, and a
    negative number gives `nan`.

    Example::

        labs.set({"result": r8.log(col.crp)})
    """
    return _call("log", x)


def log10(x: Expr) -> Expr:
    """The logarithm to base 10 of the number.

    One value for each row, missing where the row's value is. 0 gives `-inf`, and a
    negative number gives `nan`.

    Example::

        labs.set({"result": r8.log10(col.crp)})
    """
    return _call("log10", x)


def log2(x: Expr) -> Expr:
    """The logarithm to base 2 of the number.

    One value for each row, missing where the row's value is. 0 gives `-inf`, and a
    negative number gives `nan`.

    Example::

        labs.set({"result": r8.log2(col.crp)})
    """
    return _call("log2", x)


def log1p(x: Expr) -> Expr:
    """The natural logarithm of 1 plus the number.

    One value for each row, missing where the row's value is. It takes 0, which
    `r8.log()` turns into `-inf`.

    Example::

        labs.set({"result": r8.log1p(col.crp)})
    """
    return _call("log1p", x)


def exp(x: Expr) -> Expr:
    """e to the power of the number, the inverse of `r8.log()`.

    One value for each row, missing where the row's value is.

    Example::

        labs.set({"result": r8.exp(col.crp / 10)})
    """
    return _call("exp", x)


def contains(x: Operand, part: Operand) -> Expr:
    """Whether the string contains `part`, or one of a list of strings.

    One value for each row, missing where the row's value is. Upper and lower case
    differ.

    Example::

        labs.filter(r8.contains(col.site, "or"))
    """
    return _call("contains", x, part)


def starts_with(x: Operand, prefix: Operand) -> Expr:
    """Whether the string begins with `prefix`, or with one of a list of strings.

    One value for each row, missing where the row's value is. Upper and lower case
    differ.

    Example::

        labs.filter(r8.starts_with(col.site, ["n", "s"]))
    """
    return _call("starts_with", x, prefix)


def ends_with(x: Operand, suffix: Operand) -> Expr:
    """Whether the string ends with `suffix`, or with one of a list of strings.

    One value for each row, missing where the row's value is. Upper and lower case
    differ.

    Example::

        labs.filter(r8.ends_with(col.site, "th"))
    """
    return _call("ends_with", x, suffix)


def matches(x: Operand, pattern: Operand) -> Expr:
    """Whether the regular expression `pattern`, or one of a list, matches anywhere in the
    string.

    One value for each row, missing where the row's value is. `^` stands for the
    beginning of the string and `$` for its end.

    Example::

        labs.filter(r8.matches(col.id, "^p0[1-3]$"))
    """
    return _call("matches", x, pattern)


def n_chars(x: Expr) -> Expr:
    """The number of characters of the string.

    One value for each row, missing where the row's value is. It counts code points
    of Unicode, as `len()` does.

    Example::

        labs.set({"result": r8.n_chars(col.site)})
    """
    return _call("n_chars", x)


def trim(x: Expr) -> Expr:
    """The string without the white space at both ends.

    One value for each row, missing where the row's value is.

    Example::

        labs.set({"result": r8.trim(col.site)})
    """
    return _call("trim", x)


def to_lowercase(x: Expr) -> Expr:
    """The string in lowercase.

    One value for each row, missing where the row's value is. The mapping is
    Unicode's, the same in every language.

    Example::

        labs.set({"result": r8.to_lowercase(col.site)})
    """
    return _call("to_lowercase", x)


def to_uppercase(x: Expr) -> Expr:
    """The string in uppercase.

    One value for each row, missing where the row's value is. The mapping is
    Unicode's: `ß` becomes `SS`.

    Example::

        labs.set({"result": r8.to_uppercase(col.site)})
    """
    return _call("to_uppercase", x)


def replace(x: Operand, from_: str, to: Operand) -> Expr:
    """The string with every occurrence of `from_` replaced by `to`.

    One value for each row, missing where the row's value is. It reads `from_` as it
    is written, and upper and lower case differ.

    Example::

        labs.set({"result": r8.replace(col.site, "th", "")})
    """
    return _call("replace", x, from_, to)


def replace_matches(x: Operand, pattern: str, to: str) -> Expr:
    """The string with every match of the regular expression `pattern` replaced by `to`.

    One value for each row, missing where the row's value is. In `to`, `$1` is the
    first group of the match, `${name}` a named one, and `$$` a dollar sign.

    Example::

        labs.set({"result": r8.replace_matches(col.id, "^p0*([0-9]+)$", "$1")})
    """
    return _call("replace_matches", x, pattern, to)


def extract_match(x: Expr, pattern: str, *, group: int | str | None = None) -> Expr:
    """The first match of the regular expression `pattern` in the string.

    One value for each row, missing where the string is or has no match. `group` is
    the group to take, by its number or its name, and 0 is the whole match. A
    pattern with parentheses needs it.

    Example::

        labs.set({"result": r8.extract_match(col.id, "p([0-9]+)", group=1)})
    """
    return _call("extract_match", x, pattern, group=group)


def extract_part(x: Operand, separator: str, position: int) -> Expr:
    """The part of the string at `position`, 1 for the first, between separators.

    One value for each row, missing where the string is or has fewer parts. It reads
    `separator` as it is written.

    Example::

        labs.set({"result": r8.extract_part(col.site, "o", 2)})
    """
    return _call("extract_part", x, separator, position)


def parse_double(x: Expr) -> Expr:
    """The number that the string writes, as a double.

    One value for each row, missing where the row's value is. A string that is not a
    number, such as `<0.3`, raises an error.

    Example::

        labs.set({"result": r8.parse_double(r8.extract_match(col.id, "[0-9]+"))})
    """
    return _call("parse_double", x)


def parse_date(x: Expr, *, date_format: str | None = None) -> Expr:
    """The date that the string writes.

    One value for each row, missing where the row's value is. `"%d/%m/%Y"` reads
    31/1/2026, and no format 2026-01-31. Another string raises an error.

    Example::

        labs.set({"result": r8.parse_date(r8.concat(col.visit))})
    """
    return _call("parse_date", x, date_format=date_format)


def parse_logical(
    x: Expr,
    *,
    true_strings: str | Sequence[str] | None = None,
    false_strings: str | Sequence[str] | None = None,
) -> Expr:
    """True or false, as the string writes it.

    One value for each row, missing where the row's value is. Without the lists, it
    reads `true` and `false` in any case, and a call gives both lists or none.
    Another string raises an error.

    Example::

        labs.set({"result": r8.parse_logical(col.site, true_strings="north", false_strings=["east", "south"])})
    """
    return _call(
        "parse_logical", x, true_strings=true_strings, false_strings=false_strings
    )


def parse_instant(x: Expr, *, time_zone: str | None = None) -> Expr:
    """The date-time that the string writes.

    One value for each row, missing where the row's value is. It reads
    `2026-01-31 10:00Z` and `2026-01-31T10:00:00+02:00`. `time_zone` is the zone of
    a time without an offset, `"Europe/Oslo"`, which otherwise raises an error.

    Example::

        labs.set({"result": r8.parse_instant(r8.concat(col.visit, "T08:30Z"))})
    """
    return _call("parse_instant", x, time_zone=time_zone)


def parse_civil_datetime(x: Expr) -> Expr:
    """The date and clock time that the string writes, without a time zone.

    One value for each row, missing where the row's value is. It reads
    `2026-01-31 10:00`, and seconds. Another string, one with an offset included,
    raises an error.

    Example::

        labs.set({"result": r8.parse_civil_datetime(r8.concat(col.visit, " 08:30"))})
    """
    return _call("parse_civil_datetime", x)


def with_time_zone(x: Operand, time_zone: str) -> Expr:
    """The same instant, by the clocks of another time zone.

    One value for each row, missing where the row's value is. `r8.date()` and
    `r8.hour()` of the result read those clocks.

    Example::

        labs.set({"seen": r8.parse_instant(r8.concat(col.visit, "T08:30Z"))}).set(
            {"tokyo": r8.with_time_zone(col.seen, "Asia/Tokyo")}
        )
    """
    return _call("with_time_zone", x, time_zone)


def date(x: Expr) -> Expr:
    """The date of a date-time, by the clocks of its time zone.

    One value for each row, missing where the row's value is. A column that states
    no time zone takes one: `r8.date(r8.with_time_zone(x, "Europe/Oslo"))`.

    Example::

        labs.set({"result": r8.date(r8.parse_civil_datetime(r8.concat(col.visit, " 08:30")))})
    """
    return _call("date", x)


def year(x: Expr) -> Expr:
    """The year of a date or of a date-time.

    One value for each row, missing where the row's value is.

    Example::

        labs.set({"result": r8.year(col.visit)})
    """
    return _call("year", x)


def month(x: Expr) -> Expr:
    """The month of a date or of a date-time, 1 to 12.

    One value for each row, missing where the row's value is.

    Example::

        labs.set({"result": r8.month(col.visit)})
    """
    return _call("month", x)


def day(x: Expr) -> Expr:
    """The day of the month of a date or of a date-time, 1 to 31.

    One value for each row, missing where the row's value is.

    Example::

        labs.set({"result": r8.day(col.visit)})
    """
    return _call("day", x)


def weekday(x: Expr) -> Expr:
    """The day of the week, from 1, Monday, to 7, Sunday.

    One value for each row, missing where the row's value is.

    Example::

        labs.set({"result": r8.weekday(col.visit)})
    """
    return _call("weekday", x)


def weekday_name(x: Expr) -> Expr:
    """The English name of the day of the week.

    One value for each row, missing where the row's value is. A column of them is
    ordinal, so `r8.weekday_name(x) < "Saturday"` reads its order.

    Example::

        labs.set({"result": r8.weekday_name(col.visit)})
    """
    return _call("weekday_name", x)


def month_name(x: Expr) -> Expr:
    """The English name of the month.

    One value for each row, missing where the row's value is. A column of them is
    ordinal, from January to December.

    Example::

        labs.set({"result": r8.month_name(col.visit)})
    """
    return _call("month_name", x)


def hour(x: Expr) -> Expr:
    """The hour of a date-time, 0 to 23, by the clocks of its time zone.

    One value for each row, missing where the row's value is. A column that states
    no time zone takes one: `r8.hour(r8.with_time_zone(x, "Europe/Oslo"))`.

    Example::

        labs.set({"result": r8.hour(r8.parse_civil_datetime(r8.concat(col.visit, " 08:30")))})
    """
    return _call("hour", x)


def minutes_between(start: Operand, end: Operand) -> Expr:
    """The minutes from one date-time to another, as a double.

    One value for each row, missing where the row's value is. It is negative where
    `end` is earlier than `start`.

    Example::

        labs.set({"seen": r8.parse_instant(r8.concat(col.visit, "T08:30Z"))}).set(
            {"since": r8.minutes_between(r8.min(col.seen), col.seen)}
        )
    """
    return _call("minutes_between", start, end)


def hours_between(start: Operand, end: Operand) -> Expr:
    """The hours from one date-time to another, as a double.

    One value for each row, missing where the row's value is. Seven and a half hours
    are 7.5. It is negative where `end` is earlier than `start`.

    Example::

        labs.set({"seen": r8.parse_instant(r8.concat(col.visit, "T08:30Z"))}).set(
            {"since": r8.hours_between(r8.min(col.seen), col.seen)}
        )
    """
    return _call("hours_between", start, end)


def days_between(start: Operand, end: Operand) -> Expr:
    """The days from one date or date-time to another, as a double.

    One value for each row, missing where the row's value is. A day between two
    date-times is 24 hours. It is negative where `end` is earlier than `start`.

    Example::

        labs.set({"result": r8.days_between("2026-01-01", col.visit)})
    """
    return _call("days_between", start, end)


def years_between(start: Operand, end: Operand) -> Expr:
    """The years from one date to another, such as an age, as a double.

    One value for each row, missing where the row's value is. It is 18 on the 18th
    birthday. A birthday on 29 February is 1 March in other years.

    Example::

        labs.set({"result": r8.years_between("1980-05-05", col.visit)})
    """
    return _call("years_between", start, end)


def concat(*parts: Operand) -> Expr:
    """One string, made of strings, numbers, and dates.

    Missing where a part is missing. It puts nothing between the parts, and a date
    reads as 2026-01-15.

    Example::

        labs.set({"result": r8.concat(col.site, "-", col.id)})
    """
    return _call("concat", *parts)


def as_integer(x: Expr) -> Expr:
    """The whole number as an integer.

    One value for each row, missing where the row's value is. A number with decimal
    places raises an error, so round it first.

    Example::

        labs.set({"result": r8.as_integer(r8.round(col.crp))})
    """
    return _call("as_integer", x)


def as_double(x: Expr) -> Expr:
    """The number as a double.

    One value for each row, missing where the row's value is. Two integers whose
    product is above 2,147,483,647 raise an error, which doubles do not.

    Example::

        labs.set({"result": r8.as_double(col.age)})
    """
    return _call("as_double", x)


def is_finite(x: Expr) -> Expr:
    """Whether the number is not infinite, `nan`, or missing.

    `True` or `False` for each row.

    Example::

        labs.filter(r8.is_finite(col.crp))
    """
    return _call("is_finite", x)


def is_nan(x: Expr) -> Expr:
    """Whether the number is `nan`, such as infinity minus infinity.

    `True` or `False` for each row; `False` for a missing value.

    Example::

        labs.filter(~r8.is_nan(col.crp))
    """
    return _call("is_nan", x)


def nan_to_missing(x: Expr) -> Expr:
    """The number, and a missing value in place of `nan`.

    One value for each row, missing where the row's value is.

    Example::

        labs.set({"result": r8.nan_to_missing(col.crp)})
    """
    return _call("nan_to_missing", x)


def omit_missing(x: Expr) -> Expr:
    """The values that are not missing, for the function around it; `nan` stays.

    It stands directly in a function that gives one value of many rows, such as
    `r8.mean()`.

    Example::

        labs.summarize({"result": r8.mean(r8.omit_missing(col.crp))}, by="site")
    """
    return _call("omit_missing", x)


def require_nonmissing(x: Expr) -> Expr:
    """The value, which must not be missing: a missing one is refused with its row.

    One value for each row.

    Example::

        labs.set({"result": r8.require_nonmissing(col.site)})
    """
    return _call("require_nonmissing", x)


def length(x: Expr, /) -> Expr:
    """The number of items.

    It reads a field that holds several values, in a rule of a type.

    Example::

        r8.rule(r8.length(col.dose) == r8.length(col.day))
    """
    return _call("length", x)


def range(x: Expr, /) -> Expr:
    """The smallest and the largest value, two items.

    It reads a field that holds several values, in a rule of a type.

    Example::

        r8.rule(r8.subset(r8.range(col.dose), col.allowed))
    """
    return _call("range", x)


def subset(x: Operand, values: Operand, /) -> Expr:
    """Whether each item of `x` is in `values`.

    It reads a field that holds several values, in a rule of a type.

    Example::

        r8.rule(r8.subset(col.sites, ["north", "south"]))
    """
    return _call("subset", x, values)


def disjoint(x: Operand, values: Operand, /) -> Expr:
    """Whether no item of `x` is in `values`.

    It reads a field that holds several values, in a rule of a type.

    Example::

        r8.rule(r8.disjoint(col.train, col.test))
    """
    return _call("disjoint", x, values)


def is_subsequence(x: Operand, values: Operand, /) -> Expr:
    """Whether `x` is `values` with items left out and the order kept.

    It reads a field that holds several values, in a rule of a type.

    Example::

        r8.rule(r8.is_subsequence(col.chosen, col.columns))
    """
    return _call("is_subsequence", x, values)


def non_decreasing(x: Expr, /) -> Expr:
    """Whether no item is smaller than the one before it.

    It reads a field that holds several values, in a rule of a type.

    Example::

        r8.rule(r8.non_decreasing(col.day))
    """
    return _call("non_decreasing", x)


def non_increasing(x: Expr, /) -> Expr:
    """Whether no item is larger than the one before it.

    It reads a field that holds several values, in a rule of a type.

    Example::

        r8.rule(r8.non_increasing(col.survival))
    """
    return _call("non_increasing", x)


def in_bounds(positions: Operand, count: Operand, /) -> Expr:
    """Whether each position is that of one of `count` items.

    It reads a field of the type `type_position()`, in a rule of a type.

    Example::

        r8.rule(r8.in_bounds(col.fold, r8.nrow(col.data)))
    """
    return _call("in_bounds", positions, count)


def is_variant(x: Expr, name: str, /) -> Expr:
    """Whether the value of an enum is of the variant `name`.

    It reads a field that holds an enum, in a rule of a type.

    Example::

        r8.rule(r8.is_variant(col.outcome, "Failed"))
    """
    return _call("is_variant", x, name)


def levels(x: Expr, /) -> Expr:
    """The levels of labels, in their order.

    It reads a field that holds labels, in a rule of a type.

    Example::

        r8.rule(r8.levels(col.arm) == ["control", "treated"])
    """
    return _call("levels", x)


def nrow(x: Expr, /) -> Expr:
    """The number of rows.

    It reads a field that holds a table or a matrix, in a rule of a type.

    Example::

        r8.rule(r8.nrow(col.data) > 10)
    """
    return _call("nrow", x)


def ncol(x: Expr, /) -> Expr:
    """The number of columns.

    It reads a field that holds a table or a matrix, in a rule of a type.

    Example::

        r8.rule(r8.ncol(col.data) == 3)
    """
    return _call("ncol", x)


def dim(x: Expr, /) -> Expr:
    """The number of rows and the number of columns, two items.

    It reads a field that holds a table or a matrix, in a rule of a type.

    Example::

        r8.rule(r8.dim(col.counts) == [3, 2])
    """
    return _call("dim", x)


def colnames(x: Expr, /) -> Expr:
    """The names of the columns, in order.

    It reads a field that holds a table or a matrix, in a rule of a type. Missing
    for a matrix without them.

    Example::

        r8.rule(r8.subset(col.predictors, r8.colnames(col.data)))
    """
    return _call("colnames", x)


def rownames(x: Expr, /) -> Expr:
    """The names of the rows of a matrix, in order.

    It reads a field that holds a matrix, in a rule of a type. Missing for one
    without them.

    Example::

        r8.rule(r8.rownames(col.counts) == col.genes)
    """
    return _call("rownames", x)


def column_types(x: Expr, /) -> Expr:
    """The types of the columns of a table, in order.

    It reads a field that holds a table, in a rule of a type, and `==` compares
    them.

    Example::

        r8.rule(r8.column_types(col.train) == r8.column_types(col.test))
    """
    return _call("column_types", x)
