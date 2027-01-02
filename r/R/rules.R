# rules.R
# ::R8::
# 2026- EDG rtemis.org

# rule() captures its expressions unevaluated; `fieldtype.rs` translates an
# R expression to the dialect's JSONLogic, as a list: an operation is a named
# list with one member whose value is the list of operands, and a field or a
# path into one, `kernel$gamma`, is `list(val = list("kernel", "gamma"))`, its
# names in order. `rtemis-r8` checks the result against the type when the type
# is declared.

# %% rule ----
#' Declare a rule
#'
#' A rule states what must hold for a value of a struct, an enum variant, or
#' a table row: an R expression over its fields, captured unevaluated,
#' compiled when the type is declared, and evaluated in Rust each time a
#' value is built or a field it reads is replaced. `rule(lo < hi)` is a
#' complete rule; `description` states the requirement for the user, and `id`
#' gives the rule a stable name by which code and tests refer to it.
#'
#' @section One field:
#' A bound, a set of allowed values, a pattern, or a length on one field is
#' an argument of the field's type, checked before any rule:
#' `type_double(min = 0)`, `type_integer(values = 1:3)`,
#' `type_character(pattern = "^[A-Z]")`, `type_vec(type_double(), min_length = 1)`.
#' A rule on one field states what those arguments do not: `k %% 2 == 0`,
#' `abs(x) <= 1`, `nchar(name) <= 20`.
#'
#' @section Several fields:
#' A rule reads any fields by name, and nested fields with `$`:
#' `lo < hi`, `lo + hi <= 1`, `kernel$gamma <= 10`.
#' `when` limits a rule to the values for which a condition holds:
#' `when = is_variant(kernel, "Rbf")`.
#'
#' @section Optional fields:
#' A rule holds when a field it reads is absent, so a rule over a field that
#' admits an absent value applies once the field is present. `is.null(x)` tests
#' an absent field, of a type `optional(T)`, and is not a read:
#' `is.null(a) || !is.null(b)` requires `b` whenever `a` is present. `is.na(x)`
#' tests a missing value, of an atomic type with `allow_missing = TRUE`, and `is.nan(x)`
#' tests `NaN`. `is.null()` of a field whose missing value is `NA`, and
#' `is.na()` of a field of `optional(T)`, are errors that name the other test.
#'
#' @section Rows:
#' A rule of a [new_table_type()] or a [type_table()] reads the cells of one row by the
#' names of the columns; the cell of a factor is its label. The cells of an ordered
#' factor compare by the order of its levels, with a level, as in `stage > "II"`, or with
#' another factor of the same levels. A rule also chooses the
#' rows of a table ([r8filter()]), and then the aggregates of [calc()] read whole
#' columns. `pmin()` and `pmax()` are of the cells of a row.
#'
#' @section Missing values:
#' A comparison with a missing cell is missing. An operation on numbers is missing where an
#' operand is missing, and `NaN` where an operand is `NaN` and none is missing, or
#' where it has no real value, such as `Inf - Inf`. `FALSE && NA` is false and `TRUE || NA`
#' is true, as in R. `x %in% c(1, 2)` is missing where `x` is, where R gives `FALSE`.
#' One value on the right of `%in%` is a set of one: `x %in% "a"` is `x %in% c("a")`.
#' The right side is a list of constants, a vector, or a factor, and never one text: `==`
#' compares two texts. `%in%` finds a value where `==` is true, so both sides are of one type.
#' A check fails where the rule is false, and a filter keeps the rows where it is true.
#'
#' @section `NaN`:
#' R8 stores `NaN`, the result of a calculation such as `0 / 0`, apart from `NA`. An expression
#' over a table, in [r8filter()] and in [calc()], takes it as R does: `x > 0` is missing for
#' `NaN`, `is.na(x)` is `TRUE` for `NA` and `NaN`, `is.nan(x)` for `NaN` alone, and
#' `na.rm = TRUE` leaves out both. `nan_to_missing(x)` gives `NA` for `NaN`.
#'
#' The rule of a type is one check in every language, where `NaN` is a number: a comparison
#' with it is false, and `NaN != 1` is true, so `rule(x > 0)` refuses `NaN` and holds for
#' `NA`. `is.na(x)` of such a rule is `TRUE` for `NA` alone.
#'
#' @section Vectors:
#' `all(x, <condition>)` and `any(x, <condition>)` test a condition on each
#' element of the vector `x`, with `.x` the element: `all(values, .x > 0)`.
#' A function of one argument names the element, `all(values, \(v) v > 0)`, and a
#' condition inside another one reads both elements by it: of nested conditions, one at
#' most reads `.x`, as in `all(folds, \(fold) all(fold, .x <= length(fold)))`. The
#' name of a function of the dialect stands for it: `any(values, is.na)`.
#' A violation of an invariant that is an `all()` reports each failing
#' element's path. `length()`, `sum()`, `mean()`, `median()`, `min()`, `max()`,
#' `sd()`, `var()`, `quantile(x, p)`, `non_decreasing()`, and `non_increasing()`
#' read a whole vector, without copying it; `n_distinct()`, `na_count()`, `n_nonmissing()`,
#' `first()`, and `last()` read its elements, and `omit_missing()` gives those that are not
#' missing. Paired elements of two vectors are columns of a
#' `type_table()`, whose `rules` apply to each row.
#'
#' @section Constants:
#' A bare name in a rule is always a field. `val(expr)` is the value of the
#' R expression `expr`, evaluated once when `rule()` runs: `cost <= val(max_cost)`.
#' The argument of `val()` is R; every other bare name is a field or a column. `NA` is the missing
#' constant, as a value of `if`; a comparison with `NA` is an error that names
#' `is.na()`. `Inf`, `-Inf`, and `NaN` are constants too; a comparison with `NaN` is an
#' error that names `is.nan()`.
#'
#' @section Operators and functions:
#' Comparisons (`==`, `!=`, `<`, `<=`, `>`, `>=`), arithmetic (`+`, `-`,
#' `*`, `/`, `%/%`, `%%`, `^`), logical operators (`&&`, `||`, `!`; `&` and `|` are the
#' same as `&&` and `||`), `%in%`, `%??%`, `if`, `is.na()`, `is.nan()`, `is.null()`,
#' `is_variant()`, `is.finite()`, `length()`, `nchar()` or `n_chars()`,
#' `contains()`, `starts_with()`, `ends_with()`, `matches()`,
#' `trim()`, `to_lowercase()`, `to_uppercase()`, `replace()`, `replace_matches()`,
#' `extract_match()`, `extract_part()`, `parse_double()`, `parse_date()`, `parse_logical()`,
#' `parse_instant()`, `parse_civil_datetime()`, `with_time_zone()`, `date()`, `hour()`,
#' `year()`, `month()`, `day()`, `weekday()`, `weekday_name()`, `month_name()`,
#' `minutes_between()`, `hours_between()`, `days_between()`, `years_between()`,
#' `nrow()`, `ncol()`,
#' `dim()`, `colnames()`, `rownames()`, `column_types()`, `levels()`,
#' `nan_to_missing()`, `omit_missing()`, `require_nonmissing()`, `abs()`, `sign()`, `sqrt()`, `log()`, `log10()`,
#' `log2()`, `log1p()`, `exp()`, `floor()`, `ceiling()`, `trunc()`, `round()`,
#' `as_integer()`, `as_double()`,
#' `min()`, `max()`, `pmin()`, `pmax()`, `sum()`, `mean()`, `median()`,
#' `quantile()`, `sd()`, `var()`, `cor()`, `rank()`, `row_number()`, `n()`, `count()`,
#' `na_count()`, `n_nonmissing()`, `n_distinct()`,
#' `first()`, `last()`, `all()`, `any()`, `subset()`, `is_subsequence()`,
#' `disjoint()`, `in_bounds()`, `non_decreasing()`, `non_increasing()`,
#' `paste0()` or `concat()`, `c()` of constants, `NA`, and `val()`; in an
#' expression of [calc()], [each()]. `na.rm = TRUE` in an aggregate other than `n()`,
#' `na_count()`, `n_nonmissing()`, `rank()`, and `row_number()`
#' leaves out the missing cells of a table's column.
#'
#' `contains(x, part)`, `starts_with(x, prefix)`, and `ends_with(x, suffix)` search the strings
#' of `x` for a text as it is written, and `matches(x, pattern)` for a regular
#' expression, in the syntax of the Rust crate `regex`, which matches anywhere in the string
#' unless `^` and `$` hold it to the whole. The second argument is one string or `c()` of
#' several, of which one is enough, or, but for `matches()`, a column, whose empty cell is in
#' every string. Upper and lower case differ, and a missing string gives a missing answer.
#' `nchar()`, or `n_chars()`, counts the Unicode code points of a string.
#'
#' `trim(x)` gives the strings of `x` without the white space at both ends, the no-break space
#' included, and `to_lowercase(x)` and `to_uppercase(x)` give them in one case, by Unicode's
#' mapping without a locale. Each gives a text also for a factor. A constant that such a text can
#' never hold, as in `contains(to_lowercase(x), "Aspirin")`, is refused.
#'
#' `round(x, digits)` rounds to `digits` decimal places, a constant whole number, or for a
#' negative one to a multiple of a power of ten: `round(250, -2)` is 200. An exact half goes to
#' the even digit, so `round(2.5)` is 2, and the number that the double holds decides:
#' `round(2.675, 2)` is 2.67, since the double for 2.675 is below it. R's own `round()` with
#' `digits` can give the other neighbor for a number next to a half, such as 2322.455.
#'
#' `replace(x, from, to)` replaces every occurrence of the text `from` as it is written; `to` is
#' a string or a column. `replace_matches(x, pattern, to)` replaces every match of a regular
#' expression, and its `to` takes the groups of the match: `$1` or `${1}` by number, `${name}`
#' by name, and `$$` for a dollar sign. `extract_match(x, pattern)` gives the first match, or
#' with `group = 1` a group of it, by its number or its name; a pattern with a group needs
#' `group`, and 0 is the whole match. `extract_part(x, separator, position)` gives one of the
#' parts between the separators, counted from 1. A string without a match, or with fewer parts,
#' gives `NA`. `parse_double(x)` reads the number that each string writes, as a declared column of
#' [r8read_table()] does: `"5.4"`, `"+5"`, `"007"`, and `"1e3"`, with or without spaces around it. A
#' string that is not a number, such as `"<0.3"`, `"NA"`, `"1,5"`, or an empty one, is an error of
#' its row, which counts the rows and shows no string; `if` gives such a string `NA`, as in
#' `calc(if (crp == "NA") NA else parse_double(crp))`. `parse_date(x)` reads dates written as
#' `"2026-01-31"`, and `parse_date(x, date_format = "%d/%m/%Y")` those of another form: `%Y` is
#' the year in four digits, `%m` the month in one or two, `%b` its short English name (`Jan`),
#' `%B` its whole one, `%d` the day in one or two digits, and `%%` a percent sign. A format gives
#' the year, the month, and the day once each. In `"%Y%m%d"`, without a text between them, the
#' month and the day take two digits. A string that is not such a date is an error of its row.
#' `parse_logical(x)` reads `"TRUE"`, `"True"`, `"true"`, `"FALSE"`, `"False"`, and `"false"`,
#' also with spaces around them.
#' `parse_logical(x, true_strings = "yes", false_strings = c("no", "none"))` reads the strings of
#' the call in their place, exactly in their case, and a call gives both lists or none. Every other
#' string is an error of its row, where `x == "yes"` gives `FALSE`.
#' These seven stand in a filter and in [calc()], and a rule of a type refuses them.
#'
#' `date(x)` and `hour(x)` give the date and the hour, 0 to 23, of a date-time as the clocks of
#' its time zone read it, and of a civil date-time as it is written. A column whose time zone is
#' unset is refused: `hour(with_time_zone(x, "Europe/Oslo"))` states the zone, and
#' `with_time_zone(x, time_zone)` keeps the instants. `date("2026-01-31")` is that date. In a rule
#' of a type, the type of the column states the zone.
#'
#' `year(x)`, `month(x)`, `day(x)`, and `weekday(x)` read a date too: the month from 1 to 12, the
#' day of the month from 1 to 31, and the day of the week from 1, Monday, to 7, as ISO 8601
#' counts. `as.POSIXlt(x)$wday` counts from 0, Sunday, to 6. `weekday_name(x)` and
#' `month_name(x)` give the English names in every locale. A column of them is an ordered factor
#' with all seven or twelve levels, and `weekday_name(x) < "Saturday"` compares by their order.
#' Within `if` and `paste0()` a name is a string.
#'
#' `minutes_between(start, end)` and `hours_between(start, end)` give the time from a date-time to
#' another as a number, and `days_between(start, end)` from a date to another too, all negative
#' where `end` is earlier. A day between two date-times is 24 hours, and
#' `days_between(date(x), date(y))` counts calendar days. A text constant stands for a date, as in
#' `days_between("2026-01-15", visit)`. `end - start` of two times is refused with the call.
#'
#' `years_between(birth, visit)` counts the birthdays passed and the share of the current year,
#' so that it is 18 on the 18th birthday; the birthday of 29 February is 1 March in a year
#' without it. Two date-times must state one time zone, whose calendar it reads.
#'
#' `paste0()`, or `concat()`, joins strings, numbers, and dates, without anything between them.
#'
#' Rules follow the strict semantics of R8's rule language, which is the
#' same in every host: `==` is strict equality, so an integer never equals a
#' string; strings do not order; a string compared with a date or a date-time is
#' one, `"2020-01-31"` or `"2020-01-31T12:00:00Z"`; a calculation
#' without a value is an error: a division of 0 by 0, `sqrt()`, `log()`, `log10()`,
#' and `log2()` of a negative number, `log1p()` of a number below -1, and a negative
#' number to a power that is not a whole number, each of which gives `NaN` in a
#' [calc()]; a division of another number by 0 is infinite and compares as in R, so
#' that a divisor that must not be 0 has a rule of its own, `n != 0`; numbers follow R's arithmetic: `%/%`
#' is floored division and `%%` its remainder, of the sign of the divisor, so
#' that `-1 %/% 7` is -1 and `-1 %% 7` is 6; a sum, difference, product,
#' floored quotient, or remainder of integers is an integer, a result
#' outside R's integers (-2147483647 to 2147483647) is an error, and
#' `as_double()` of an operand computes in doubles; `1L` is an integer and
#' `1` a double; `as_integer()` of a number that is not whole is an error;
#' `sum()` is the exact
#' sum, rounded once, and `mean()` that sum over the count; and
#' `==` on a double computed by arithmetic, `sum()`, or `mean()` is a declaration
#' error, since rounding makes it inexact: `abs(sum(p) - 1) <= 1e-9` states the
#' tolerance.
#'
#' A power, `exp()`, and `log()` take the platform's math library, as R does,
#' so a result equals R's on the same machine and may differ in its last bit
#' between platforms. `x^2` is `x * x`, as in R. `x^3` and `x^4` are the doubles
#' nearest to the exact powers, on every platform, where the magnitude of `x` is
#' from about 1e-68 to 1e76; the library gives the others. R 4.6 and later round
#' each product of these two, so R's result may differ in the last bits.
#' `options(r8.math = "portable")` takes a library of Rust, the crate `libm`,
#' whose results are the same bits on every platform and in every host. R8 reads
#' the option when it loads and when a function of tables or a check runs.
#'
#' @section Rules of rules:
#' A rule is a value. `!`, `&`, `|`, and `%??%` make a rule of others, `!adult & woman`,
#' without an ID and a description.
#'
#' @section Package code:
#' `R CMD check` takes a bare name in a function for a variable that nothing binds.
#' A function of a package quotes the condition, `rule(quote(age >= val(cutoff)))`,
#' which is the same rule.
#'
#' @section Words that differ from R:
#' The dialect is R syntax with its own meanings; these words differ from
#' the R functions of the same name, or exist in rules only:
#'
#' | Word | In a rule |
#' |:--|:--|
#' | `is_variant(x, "V")` | The variant of the enum field `x` is `V`; R tests a value with `r8is_variant()`. |
#' | `all(x, cond)`, `any(x, cond)` | `cond` holds for every or some element of `x`, `.x` or the argument of a function: `all(x, \(v) v > 0)`. |
#' | `subset(x, y)` | Every element of the vector `x` is an element of `y`. |
#' | `is_subsequence(x, y)` | The vector `x` is `y` with elements left out and the order kept: `is_subsequence(colnames(x), colnames(y))`. |
#' | `colnames(x)`, `rownames(x)` | The column names of a table or a matrix, and the row names of a matrix. A matrix without them has a missing value there, as an absent field is, so that a comparison of them holds; `!is.null(rownames(x))` requires them. |
#' | `column_types(x)` | The R8 type of each column of a table, in order, which `==` and `!=` alone compare: `column_types(x) == column_types(y)`. A type is the one that the table states, or else the one of the column's vector: its kind, a factor's levels, and a date-time's zone. The cells do not change it, so that rows of `x` have the types of `x`. |
#' | `nrow(x)`, `ncol(x)`, `colnames(x)`, `column_types(x)` | A parameter of `type_dyn(Tabular)` reads its data frame, tibble, or R8 table alike. |
#' | `disjoint(x, y)` | No element of the vector `x` is an element of `y`, a vector of the same element type. |
#' | `in_bounds(p, n)` | Each position of `p`, a [type_position()] or a vector of them, names one of `n` elements: from 1 to `n` in R. |
#' | `non_decreasing(x)`, `non_increasing(x)` | The vector `x` is in order. |
#' | `x %??% y` | `x`, and `y` where `x` is missing: `(crp > 8) %??% FALSE`. R reads it before arithmetic and comparisons, so a condition takes parentheses. `NaN` is not missing. |
#' | `&`, `\|` | The same as `&&` and `\|\|`. |
#' | `==` | Strict equality: values of different types are never equal. |
#' | `{ expr }` | The same as `expr`: braces hold one expression, and `{}` or braces of two or more expressions are refused. |
#' | `val(expr)` | The value of the R expression `expr`, a constant. |
#' | `each(...)` | The columns that a selection gives, in an expression of [calc()]: one result column for each. |
#' | `n()`, `count(cond)` | The rows of a table or of a group, and those where `cond` is true. |
#'
#' @section Violations:
#' A violation is an `r8_value_error` that shows the rule's ID and description,
#' when it has them, the path, the rule in R, and the values it read: the scalar fields, the
#' length or dimensions of larger fields, computed operands such as
#' `sum(p)`, the first element where two vectors compared by `==` differ, and
#' the failing elements `.x` of an `all()`. A field declared
#' `field(..., sensitive = TRUE)` shows as `<sensitive>`, and
#' `options(r8.show_values = FALSE)` hides the content of every value found in a
#' refusal of a value, and leaves its length, dimensions, or kind. A suggestion
#' repeats the code of the user's call, including the values written in it, and
#' none of the data that its variables hold. R itself keeps and prints the
#' condition's `call`, which holds the data where
#' `do.call()` builds the call; `conditionMessage()` gives R8's text alone. The
#' condition's field
#' `problems` is a data frame of the problems: `code`, `path`, `rule`,
#' `message`, `rule_index` (the rule's position among its type's rules, from
#' 1, at which `r8rules()` gives it), and
#' the list column `diagnosis`.
#'
#' @param invariant Expression: What must hold.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param when Optional expression: The condition under which the rule
#'   applies.
#' @param description Optional character: What holds, stated for the user, such
#'   as `"lo is below hi."`; without it, a violation shows the invariant.
#' @param id Optional character: The rule's ID, an R8 name such as
#'   `"LO_HI"`, unique among its type's rules, which a violation and
#'   `problems$rule` report. In a list of rules, the name of a rule is its ID:
#'   `list(order = rule(lo <= hi))`.
#'
#' @return An `r8_rule`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' max_cost <- 100
#' Kernel <- new_enum(
#'   "Kernel",
#'   variants = list(
#'     Linear = variant(),
#'     Rbf = variant(fields = list(gamma = type_double(exclusive_min = 0)))
#'   )
#' )
#' Model <- new_struct(
#'   "Model",
#'   fields = list(
#'     cost = type_double(min = 0),
#'     kernel = Kernel,
#'     lo = type_double(),
#'     hi = type_double(),
#'     weights = type_vec(type_double(min = 0))
#'   ),
#'   rules = list(
#'     rule(lo < hi),
#'     rule(cost <= val(max_cost), description = "cost is at most max_cost."),
#'     rule(abs(sum(weights) - 1) <= 1e-9, description = "weights sum to 1.", id = "WEIGHTS"),
#'     rule(kernel$gamma <= 10, when = is_variant(kernel, "Rbf"), description = "gamma is at most 10.")
#'   )
#' )
#' Model(cost = 1, kernel = Kernel@Linear, lo = 0, hi = 1, weights = c(0.5, 0.5))
#' try(Model(cost = 1, kernel = Kernel@Linear, lo = 2, hi = 1, weights = 1))
#' options(op)
#'
#' @export
rule <- function(invariant, ..., when = NULL, description = NULL, id = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  env <- parent.frame()
  inv <- substitute(invariant)
  if (is.character(inv)) {
    r8_fail("rule_invariant_string")
  }
  if (is.call(inv) && identical(inv[[1L]], as.name("quote"))) {
    inv <- inv[[2L]]
  }
  w <- substitute(when)
  if (is.call(w) && identical(w[[1L]], as.name("quote"))) {
    w <- w[[2L]]
  }
  inv <- rule_expr(inv, env)
  w <- rule_expr(w, env)
  out <- unwrap(r8_rule(inv, w, description, id))
  out
} # /R8::rule


# %% Ops.r8_rule ----
#' Rules of other rules
#'
#' @param e1,e2 Rules.
#'
#' @return For `!`, `&`, and `|`, the rule of the conditions, without an ID and a
#'   description.
#'
#' @noRd
#' @export
Ops.r8_rule <- function(e1, e2) {
  fn <- .Generic
  if (!fn %in% c("!", "&", "|")) {
    r8_fail("operator_of_rule", what = fn)
  }
  given <- if (missing(e2)) list(e1 = e1) else list(e1 = e1, e2 = e2)
  for (arg in names(given)) {
    r <- given[[arg]]
    if (!inherits(r, "r8_rule")) {
      refuse_argument(arg, r, "rule")
    }
  }
  is_after <- seq_along(given) == length(given)
  parts <- unname(Map(condition_of_rule, given, fn, is_after))
  op <- c(`!` = "!", `&` = "and", `|` = "or")[[fn]]
  structure(
    list(invariant = stats::setNames(list(parts), op)),
    class = "r8_rule"
  )
} # /R8::Ops.r8_rule


# %% condition_of_rule ----
#' The condition of a rule that an operator takes
#'
#' @param r An `r8_rule`. One with `when` is refused.
#' @param operator Character: The operator, as its user wrote it.
#' @param is_after Logical: Whether `r` stands after the operator.
#'
#' @return List: The expression of the condition.
#'
#' @noRd
condition_of_rule <- function(r, operator, is_after) {
  if (!is.null(r[["when"]])) {
    r8_fail(
      "rule_with_when",
      operator = operator,
      is_after = is_after,
      received = r
    )
  }
  r[["invariant"]]
} # /R8::condition_of_rule


# %% %??% ----
#' Replace a missing value
#'
#' In [rule()] and [calc()], `x %??% y` is `x`, and `y` where `x` is missing:
#' `calc(crp %??% 0)`. `NaN` is not missing and stays, and [r8nan_to_missing()] and
#' `nan_to_missing(x)` make it so. A comparison with `NaN` is missing, as in R, so that
#' `(crp > 8) %??% FALSE` is `FALSE` for it.
#'
#' Between rules, it gives a rule: `adult %??% FALSE` is the rule `adult` with the answer
#' `FALSE` where `adult` is missing, without an ID and a description. [r8filter()],
#' `x[rule, ]`, and the argument `filter` of [r8read_table()] take it, as they take every rule.
#'
#' @section Parentheses:
#' R reads `%??%`, as every operator between `%`, before arithmetic, comparisons, and logical
#' operators. `dose %??% 0 + 1` is `(dose %??% 0) + 1`, and a condition takes parentheses:
#' `(crp > 8) %??% FALSE`. `crp > 8 %??% FALSE` is `crp > (8 %??% FALSE)` in R, and it is
#' refused, since `8` is never missing.
#'
#' @param x A rule without `when`, or, in an expression of a rule or a
#'   calculation, the value that can be missing.
#' @param y `TRUE`, `FALSE`, or a rule without `when`, or, in an expression, a value of
#'   the type of `x`.
#'
#' @return An `r8_rule`.
#'
#' @examples
#' x <- Raven(age = c(30, NA, 12), crp = c(9, 2, NA))
#' r8filter(x, rule((crp > 8) %??% FALSE))
#' adult <- rule(age >= 18)
#' r8filter(x, adult %??% FALSE)
#' x[adult %??% TRUE, ]
#' r8set(x, list(crp = calc(crp %??% 0)))
#'
#' @export
`%??%` <- function(x, y) {
  is_rule <- inherits(x, "r8_rule")
  if (!is_rule || !(inherits(y, "r8_rule") || isTRUE(y) || isFALSE(y))) {
    r8_fail(
      "coalesce_outside_rule",
      is_replacement = is_rule,
      received = if (is_rule) y else x
    )
  }
  parts <- list(
    condition_of_rule(x, "%??%", is_after = FALSE),
    if (is.logical(y)) y else condition_of_rule(y, "%??%", is_after = TRUE)
  )
  structure(list(invariant = list(`??` = parts)), class = "r8_rule")
} # /R8::%??%


# %% val ----
#' A constant from R in a rule
#'
#' Declaration vocabulary of the rule dialect, without the `r8_` prefix of
#' operations on values. In a rule, `val(expr)` is the value of the R
#' expression `expr`, evaluated once, when `rule()` runs, in the environment
#' that calls `rule()`; a bare name in a rule is a field or a column. The value is
#' stored in the rule as a literal: one non-`NA` logical, integer, double, string,
#' `Date`, `POSIXct`, or `r8_civil_datetime`, or a vector of them as the right
#' operand of `%in%`. In a
#' declaration of a package, the value is the one the expression has when the
#' package is installed.
#'
#' Outside a rule, `val(x)` returns `x`.
#'
#' @param x The value.
#'
#' @return `x`.
#'
#' @examples
#' max_cost <- 100
#' rule(cost <= val(max_cost), description = "cost is at most max_cost.")
#' allowed <- c("linear", "rbf")
#' rule(kernel %in% val(allowed), description = "kernel is linear or rbf.")
#'
#' @export
val <- function(x) x


# %% rule_expr ----
#' Prepare a rule's R expression for translation
#'
#' Replaces each `val()` call with its value, evaluated in `env`, and signals
#' an error for a one-argument `all()` or `any()`, which writes the
#' two-argument form. With `calls`, a call of a name that is no word of the
#' dialect is a typed function, found in `env` and recorded in `calls` by its
#' qualified name, whose arguments `match.call()` matches to its parameters:
#' `.r8_call("ns::f", x = expr, trim = 0.2)`.
#'
#' @param e The unevaluated expression.
#' @param env Environment: Where `rule()` or `calc()` is called.
#' @param calls Optional environment: The typed functions that the expression
#'   calls, for `calc()`; `NULL` refuses them.
#'
#' @return The expression with each `val()` call replaced by a constant, or a
#'   call to `c()` of constants for a vector.
#'
#' @keywords internal
#' @noRd
rule_expr <- function(e, env, calls = NULL) {
  if (!is.call(e)) {
    return(e)
  }
  head <- e[[1L]]
  # The callee's name, written `name` or `R8::name`, as is_rule_fn() reads it.
  own <- if (is.name(head)) {
    as.character(head)
  } else if (
    is.call(head) &&
      identical(head[[1L]], as.name("::")) &&
      identical(head[[2L]], as.name("R8")) &&
      is.name(head[[3L]])
  ) {
    as.character(head[[3L]])
  } else {
    ""
  }
  if (own == "val") {
    return(val_value(e, env))
  }
  if (own == "each") {
    return(each_call(each_value(e, env)))
  }
  # The body of `\(v) v > 0` is an expression of the rule; its arguments are not.
  if (own == "function") {
    if (is.call(e[[3L]])) {
      e[[3L]] <- rule_expr(e[[3L]], env, calls)
    }
    return(e)
  }
  word <- if (is.name(head)) {
    !is.null(.r8_rule_words[[as.character(head)]])
  } else {
    # `R8::` or the namespace of R's function of the word, as `stats::median`.
    !(is.call(head) &&
      length(head) == 3L &&
      identical(head[[1L]], as.name("::")) &&
      !as.character(head[[2L]]) %in%
        c("R8", r8_word_namespace(as.character(head[[3L]]))))
  }
  if (!word) {
    f <- callee_function(head, env)
    if (inherits(f, "r8_function")) {
      return(typed_call(e, f, env, calls))
    }
    # The translation refuses R's `gsub()` with the call of `replace_matches()`. A
    # user's function under such a name is refused here, as any other.
    if (
      !is.null(calls) &&
        is.function(f) &&
        !(is.name(head) &&
          (is.primitive(f) || isNamespace(environment(f))) &&
          r8_has_counterpart(own))
    ) {
      refuse_untyped_call(e, f, env)
    }
  }
  # An argument that is no call is as it is.
  for (i in seq_along(e)[-1L]) {
    if (is.call(e[[i]])) {
      e[[i]] <- rule_expr(e[[i]], env, calls)
    }
  }
  e
} # /R8::rule_expr


# %% rule_word_names ----
#' The functions of the rule dialect, as R writes them
#'
#' A callee of one of these names, `R8::name`, the name in the namespace of
#' R's function of the word (`base::sum`, `stats::median`), or a callee that is
#' no name, is read or refused by the translation of a rule; another name, and
#' `pkg::name` of another package, may name a typed function.
#'
#' @return Character: The names.
#'
#' @keywords internal
#' @noRd
rule_word_names <- function() {
  r8_rule_words()
} # /R8::rule_word_names


# %% callee_function ----
#' The function that a callee names
#'
#' @param head The callee: a name, or `pkg::name`.
#' @param env Environment: Where `rule()` or `calc()` is called.
#'
#' @return The function, or `NULL` where the callee names none.
#'
#' @keywords internal
#' @noRd
callee_function <- function(head, env) {
  if (is.name(head)) {
    return(get0(as.character(head), envir = env, mode = "function"))
  }
  f <- tryCatch(eval(head, env), error = function(cnd) NULL)
  if (is.function(f)) f else NULL
} # /R8::callee_function


# %% refuse_untyped_call ----
#' Refuse a call of an R function in an expression of calc()
#'
#' The refusal suggests the declaration of a typed function of the same name,
#' which the core words (`diagnostic::typed_function`) from the facts that R
#' gives: the parameters, what each takes in the call, and the body. A
#' function of a package's namespace, or a primitive function, is called by its
#' qualified name in the body, with one parameter for each argument of the
#' call; any other function keeps its own body and each of its parameters but
#' `...`. The table at hand, whose columns give the parameters' types, is the
#' table of the call of `r8set()`, `r8summarize()`, or `r8map()` that
#' evaluates `calc()` (`table_at_hand()`).
#'
#' @param e The call, whose callee is no word of the dialect and an R
#'   function that is not a typed function.
#' @param f Function: The function that the callee names.
#' @param env Environment: Where `calc()` is called.
#'
#' @return Does not return.
#'
#' @keywords internal
#' @noRd
refuse_untyped_call <- function(e, f, env) {
  head <- e[[1L]]
  name <- if (is.name(head)) {
    as.character(head)
  } else if (
    is.call(head) &&
      length(head) == 3L &&
      as.character(head[[1L]]) %in% c("::", ":::")
  ) {
    as.character(head[[3L]])
  } else {
    "f"
  }
  args <- as.list(e)[-1L]
  given <- if (is.null(names(args))) rep("", length(args)) else names(args)
  matched <- matched_formals(e, f)
  ns <- if (is.primitive(f)) {
    "base"
  } else if (isNamespace(environment(f))) {
    unname(getNamespaceName(environment(f)))
  } else {
    ""
  }
  if (nzchar(ns)) {
    # One parameter for each argument, named by the formal it matches, by its
    # own name, or by its position among the arguments of `...`.
    dots <- cumsum(matched == "..." | matched == "")
    params <- ifelse(
      matched != "..." & matched != "",
      matched,
      ifelse(nzchar(given), given, paste0("x", dots))
    )
    takes <- args
    defaults <- rep(NA_character_, length(params))
    callee <- call("::", as.name(ns), as.name(name))
    body_call <- as.call(c(list(callee), lapply(params, as.name)))
    names(body_call) <- c("", given)
    body <- paste(deparse(body_call), collapse = "\n")
  } else {
    formal <- formals(f)
    params <- setdiff(names(formal), "...")
    takes <- lapply(params, function(p) {
      at <- match(p, matched)
      if (!is.na(at)) {
        args[[at]]
      } else if (!identical(formal[[p]], quote(expr = ))) {
        formal[[p]]
      }
    })
    defaults <- vapply(
      params,
      function(p) {
        if (identical(formal[[p]], quote(expr = ))) {
          NA_character_
        } else {
          paste(deparse(formal[[p]]), collapse = " ")
        }
      },
      ""
    )
    body <- paste(deparse(body(f)), collapse = "\n")
  }
  kinds <- vapply(takes, argument_form, "")
  r8_fail(
    "calc_host_function",
    expr = paste(deparse(e), collapse = " "),
    callee = paste(deparse(head), collapse = ""),
    name = name,
    params = as.character(params),
    takes = unname(kinds),
    names = vapply(
      seq_along(takes),
      function(i) if (kinds[[i]] == "name") as.character(takes[[i]]) else "",
      ""
    ),
    each = lapply(seq_along(takes), function(i) {
      if (kinds[[i]] == "each") {
        unclass(each_value(takes[[i]], env))[["expr"]]
      }
    }),
    defaults = unname(defaults),
    body = body,
    table = table_at_hand()
  )
} # /R8::refuse_untyped_call


# %% matched_formals ----
#' The formal that each argument of a call matches
#'
#' @param e The call.
#' @param f Function: The function that it calls.
#'
#' @return Character: For each argument of `e`, in order, the name of the
#'   formal of `f` that it matches, `"..."` for an argument of `...`, or `""`
#'   where the arguments do not match the formals.
#'
#' @keywords internal
#' @noRd
matched_formals <- function(e, f) {
  n <- length(e) - 1L
  def <- if (is.primitive(f)) args(f) else f
  if (n == 0L || !is.function(def)) {
    return(rep("", n))
  }
  # A call of markers in place of the arguments, whose match places each.
  markers <- paste0(".r8_argument_", seq_len(n))
  marked <- e
  for (i in seq_len(n)) {
    marked[[i + 1L]] <- as.name(markers[[i]])
  }
  m <- tryCatch(
    as.list(match.call(def, marked, expand.dots = TRUE))[-1L],
    error = function(cnd) NULL
  )
  if (is.null(m)) {
    return(rep("", n))
  }
  formal <- names(formals(def))
  out <- rep("", n)
  for (k in seq_along(m)) {
    at <- match(as.character(m[[k]]), markers)
    nm <- names(m)[[k]]
    out[[at]] <- if (!is.null(nm) && nm %in% formal) nm else "..."
  }
  out
} # /R8::matched_formals


# %% argument_form ----
#' The form of an argument of a call, as the declaration of a typed function
#' reads it
#'
#' @param a The argument, a language object or a constant; `NULL` for none.
#'
#' @return Character \{"name", "each", "logical", "integer", "double",
#'   "character", "other"\}.
#'
#' @keywords internal
#' @noRd
argument_form <- function(a) {
  if (is.name(a)) {
    return("name")
  }
  if (
    is.call(a) &&
      length(a) == 2L &&
      identical(a[[1L]], as.name("-")) &&
      is.numeric(a[[2L]])
  ) {
    a <- a[[2L]]
  }
  if (is.call(a)) {
    head <- a[[1L]]
    each_head <- identical(head, as.name("each")) ||
      identical(head, quote(R8::each))
    return(if (each_head) "each" else "other")
  }
  if (!is.atomic(a) || length(a) != 1L) {
    return("other")
  }
  switch(
    typeof(a),
    logical = "logical",
    integer = "integer",
    double = "double",
    character = "character",
    "other"
  )
} # /R8::argument_form


# %% table_at_hand ----
#' The table of the call that evaluates calc()
#'
#' @return The argument `x` of the innermost call of `r8set()`,
#'   `r8summarize()`, or `r8map()` on the stack where it is a table value, or
#'   `NULL`.
#'
#' @keywords internal
#' @noRd
table_at_hand <- function() {
  owners <- list(r8set, r8summarize, r8map)
  for (i in rev(seq_len(sys.nframe()))) {
    fn <- sys.function(i)
    if (any(vapply(owners, identical, NA, fn))) {
      x <- get0("x", envir = sys.frame(i), inherits = FALSE)
      if (is_value(x) && inherits(x, "r8_table")) {
        return(x)
      }
    }
  }
  NULL
} # /R8::table_at_hand


# %% typed_call ----
#' The call of a typed function in an expression of calc()
#'
#' @param e The call.
#' @param f Function: The typed function that it calls.
#' @param env Environment: Where `calc()` is called.
#' @param calls Optional environment: The typed functions of the expression;
#'   `NULL` refuses the call, as `rule()` does.
#'
#' @return `.r8_call(qname, ...)`, with the arguments that `match.call()`
#'   matches to the parameters of `f`, each prepared by `rule_expr()`.
#'
#' @keywords internal
#' @noRd
typed_call <- function(e, f, env, calls) {
  qname <- attr(f, "r8_function", exact = TRUE)
  text <- paste(deparse(e), collapse = " ")
  if (is.null(calls)) {
    r8_fail(
      "rule_calls_typed_function",
      text = text,
      qname = qname
    )
  }
  matched <- tryCatch(
    match.call(f, e, expand.dots = FALSE),
    error = function(cnd) {
      r8_fail(
        "rule_expression_failed",
        text = text,
        condition = conditionMessage(cnd)
      )
    }
  )
  args <- as.list(matched)[-1L]
  if ("..." %in% names(args)) {
    r8_fail(
      "calc_calls_dots_function",
      text = text,
      qname = qname
    )
  }
  args <- lapply(args, rule_expr, env = env, calls = calls)
  if (is.null(r8_function_ir(qname)) && !is.null(attr(f, "r8_record"))) {
    register_records(list(attr(f, "r8_record")))
  }
  assign(qname, f, envir = calls)
  as.call(c(list(as.name(".r8_call"), qname), args))
} # /R8::typed_call


# %% each ----
#' Select columns of a table
#'
#' `each()` is a column of a selection of a table's columns in an expression of
#' [calc()]: a call over a table, [r8summarize()], [r8set()], or [r8map()],
#' computes the expression once for each selected column, in which `each()` is
#' that column. The selection is resolved in Rust against the columns of the
#' table and their base types when the call runs. A selector held in a variable,
#' `s <- each(base_type = "double")`, enters an expression as `val(s)`, since a
#' bare name in an expression is a column.
#'
#' @section Selection:
#' Without arguments, `each()` selects every column of the table; in a call
#' with `by`, the keys are left out. The arguments combine by AND, and the
#' values of one argument by OR: `each(base_type = "double", starts_with =
#' c("sbp", "dbp"))` selects the columns of doubles whose names start with
#' `sbp` or `dbp`. A column given by name exists, is no key of a grouped call,
#' and satisfies every other argument, or the call is refused. The columns
#' given by name keep the order given, and the others the table's order. A
#' selection of no column is refused, naming the base types of the columns
#' present.
#'
#' @section Base types:
#' A column's base type is its R8 type without `allow_missing = TRUE` and without its
#' constraints, named by its constructor without `type_` and `_open`:
#' `"logical"`, `"integer"`, `"double"`, `"character"`, `"factor"`, `"date"`,
#' `"posixct"`, or `"civil_datetime"`. A factor of either order is
#' `"factor"`, and a date-time of any zone `"posixct"`. [r8columns()] gives each
#' column's base type. R's `typeof()` gives the storage of a vector, which
#' differs: a factor is `"integer"`, and a `Date` is `"double"`. The guide's
#' figure lists each base type with R's `typeof()` and `class()`:
#' <https://docs.rtemis.org/r/r8/table-types.html#base-types>.
#'
#' @section Expansion and names:
#' Identical `each()` calls in one expression are the same column:
#' `calc(sd(each(xs)) / mean(each(xs)))`. An expression expands over the
#' `each()` that selects several columns; two different selections of several
#' columns in one expression are refused, as are two different selections of one
#' column each unless `calc(names = )` names the result. An unnamed entry is
#' named `<column>_<function>` after its outermost function, `alpha_mean` for
#' `calc(mean(each(xs)))`, where it reads the selected column alone; one that
#' reads another column too, such as `mean(each(xs) - baseline)`, is refused. A
#' named entry is `<column>_<name>`, and `calc(names = )` gives the exact names.
#' [r8map()] keeps each column's name.
#'
#' @param ... Character: The names of columns, each a column of the table, in
#'   the order of the result.
#' @param base_type Optional Character \{"logical", "integer", "double",
#'   "character", "factor", "date", "posixct", "civil_datetime"\}: The base
#'   types of the columns.
#' @param starts_with Optional Character: Prefixes of the columns' names.
#' @param ends_with Optional Character: Suffixes of the columns' names.
#' @param matches Optional Character: Regular expressions, of the syntax of
#'   Rust's crate `regex`, that the columns' names match.
#' @param exclude Optional Character: Columns left out, by name.
#'
#' @return An `r8_each`, which an expression of [calc()] reads by `val()`.
#'
#' @examples
#' r <- Raven(
#'   ward = c("ICU", "ICU", "Cardiology"),
#'   alpha = c(1, 2, 3),
#'   beta = c(10, 20, 40)
#' )
#' r8summarize(r, calcs(n = n(), mean(each(base_type = "double"))), by = "ward")
#' xs <- c("alpha", "beta")
#' r8summarize(r, calcs(cv = sd(each(xs)) / mean(each(xs))))
#' s <- each(starts_with = "a")
#' r8set(r, list(calc(log(val(s)))))
#'
#' @export
each <- function(
  ...,
  base_type = NULL,
  starts_with = NULL,
  ends_with = NULL,
  matches = NULL,
  exclude = NULL
) {
  dots <- list(...)
  tags <- names(dots)
  if (!is.null(tags) && any(nzchar(tags))) {
    r8_fail("unknown_each_argument", name = tags[nzchar(tags)][[1L]])
  }
  given <- NULL
  if (length(dots) > 0L) {
    for (v in dots) {
      if (!is.character(v) || anyNA(v) || is.object(v)) {
        argument_value(v, "...", "strings")
      }
    }
    given <- unlist(dots, use.names = FALSE)
  }
  out <- list(
    names = given,
    base_type = base_type,
    starts_with = starts_with,
    ends_with = ends_with,
    matches = matches,
    exclude = exclude
  )
  for (arg in names(out)[-1L]) {
    v <- out[[arg]]
    if (!is.null(v) && (!is.character(v) || anyNA(v) || is.object(v))) {
      out[arg] <- list(argument_value(v, arg, "strings"))
    }
  }
  ir <- unwrap(r8_rule(each_call(out), NULL, NULL, NULL))
  out[["expr"]] <- ir[["invariant"]]
  class(out) <- "r8_each"
  out
} # /R8::each


# %% each_value ----
#' The selection of an each() call in an expression
#'
#' @param e The `each(...)` call.
#' @param env Environment: Where `calc()` is called, in which the arguments are
#'   evaluated.
#'
#' @return An `r8_each`.
#'
#' @keywords internal
#' @noRd
each_value <- function(e, env) {
  e[[1L]] <- each
  eval(e, env)
} # /R8::each_value


# %% each_call ----
#' The call that the binding reads as the IR of a selection
#'
#' @param s An `r8_each`, or its members.
#'
#' @return A call of `.r8_each()`, with each argument given as a character
#'   vector, in the order of `each()`'s arguments.
#'
#' @keywords internal
#' @noRd
each_call <- function(s) {
  s <- unclass(s)
  args <- s[c(
    "names",
    "base_type",
    "starts_with",
    "ends_with",
    "matches",
    "exclude"
  )]
  args <- args[!vapply(args, is.null, NA)]
  as.call(c(list(as.name(".r8_each")), args))
} # /R8::each_call


# %% calc ----
#' Declare an expression
#'
#' An expression of the rule dialect as a value, as [rule()] is a condition:
#' captured unevaluated, compiled against the columns of the table it is given
#' with, and evaluated in Rust. A bare name is a column, `val(expr)` is the
#' value of an R expression, and [each()] is a column of a selection, over
#' which a call computes the expression once for each selected column.
#' [r8set()] stores the column that an expression computes for every row,
#' [r8summarize()] the value of an expression of aggregates for each group, and
#' [r8map()] one expression over many columns under their own names.
#' `field(type, compute = calc(expr))` declares a field that
#' [r8resolve()] computes from the others. [calcs()] gives a list of `calc()`
#' values of several expressions.
#'
#' @section Names:
#' An entry of a list of `calc()` values is named in Rust when a call runs:
#'
#' * A named entry takes its name, and with [each()] `<column>_<name>` for each
#'   selected column.
#' * An unnamed entry is named after its outermost function: `<column>_<function>`
#'   for each column of its [each()], or for the one column that it reads, such as
#'   `sbp_mean` for `calc(mean(sbp))`, and `<function>` for an expression that
#'   reads no column, `n` for `calc(n())`. A typed function is named without its
#'   namespace. The name of a column is the same in every language that runs R8,
#'   so six functions give another word than their own: `na_count()` gives
#'   `n_missing`, `nchar()` gives `n_chars`, `var()` gives `variance`, `is.na()`
#'   gives `is_missing`, `paste0()` gives `concat`, and `%/%` gives `floor_div`, as
#'   in `sbp_n_missing` for `calc(na_count(sbp))`.
#' * `names` gives the exact names of an unnamed entry's columns, one for each
#'   selected column in selection order:
#'   `calc(mean(each(xs)), names = paste0("avg_", xs))`.
#' * An unnamed entry whose outermost operation is another operator, or that reads
#'   several columns without [each()], is refused: name it.
#' * A name that repeats, or that is a key's, is refused.
#'
#' @section Results:
#' A number's kind follows R's arithmetic and is known before the expression runs:
#'
#' * Integer: an integer column, an integer constant (`1L`), `n()`, `count()`,
#'   `n_distinct()`, `na_count()`, `n_nonmissing()`, `nchar()`, and `as_integer()`; and, of integers,
#'   `+`, `-`, `*`, `%%`, `abs()`, `sum()`, and a choice (`min()`, `max()`, `first()`,
#'   `last()`, `pmin()`, `pmax()`, `if`, and `%??%`).
#' * Double: a double operand, a double constant (`1`), `/`, `^`, a root, a
#'   logarithm, `exp()`, the roundings, `mean()`, `median()`, `quantile()`,
#'   `sd()`, `var()`, `cor()`, `rank()`, `as_double()`, and `parse_double()`.
#' * An integer outside R's integers is an error of its row; `as_double(x) * y`
#'   computes in doubles.
#'
#' Other cells, missing cells, and errors:
#'
#' * A logical, a string, a date, and a date-time keep their kinds, and the cell
#'   of a factor is its label.
#' * A missing operand gives a missing cell, and `NA` is a missing constant:
#'   `if (d == 0) NA else n / d`.
#' * A calculation without a value, such as a division of 0 by 0 or `log(-1)`, gives
#'   `NaN`, and a division of another number by 0 gives `Inf` or `-Inf`, as in R. One
#'   message for each column counts the rows that are `NaN` and names the cause in the
#'   first (`calculation_nan`, of the condition class `r8_cost`). A column whose type
#'   has a bound refuses the `NaN`.
#' * An error in a row, such as an integer divided by `0L` with `%/%`, or a result
#'   outside R's integers, is an `r8_value_error` that counts the rows.
#'
#' The unit of a result is the one the compiler infers:
#'
#' * The common unit of the operands: `sum()`, `mean()`, `median()`,
#'   `quantile()`, `sd()`, `min()`, `max()`, `first()`, `last()`, `+`, `-`,
#'   `abs()`, `floor()`, `ceiling()`, `trunc()`, `round()`, `pmin()`, `pmax()`,
#'   `if`, and `%??%`.
#' * No unit: `*`, `/`, `^`, `sqrt()`, the logarithms, `exp()`, `sign()`,
#'   `var()`, `cor()`, `rank()`, `row_number()`, and the counts.
#'
#' @section Aggregates:
#' An aggregate reads whole columns: over all rows, or over the rows of each group
#' with `by`.
#'
#' * `n()`: the number of rows.
#' * `count(cond)`: the rows where `cond` is true.
#' * `na_count(x)`: the missing cells of `x`, without `NaN`.
#' * `n_nonmissing(x)`: the cells of `x` that are not missing, `NaN` among them.
#' * `n_distinct(x)`: the distinct values of `x`, the missing cells counted as one, and
#'   every `NaN` as another.
#' * `sum()`: of integers an integer, and of doubles the exact sum, rounded once.
#' * `mean()`: that sum over the count.
#' * `median()`: the middle value, or the mean of the two middle ones.
#' * `quantile(x, p)`: the quantile at one probability `p` from 0 to 1, by R's
#'   type 7 (also written `probs = p`).
#' * `sd()` and `var()`: the standard deviation and the variance over `n - 1`.
#' * `cor(x, y)`: the correlation of two columns of numbers, one value from -1 to 1. It is
#'   Pearson's, or Spearman's, of the ranks, with `coefficient = "spearman"`. R's `method`
#'   and `use` are refused, with `coefficient` and `na.rm` in their place.
#'   [r8pairwise_cor()] gives a table with one row for each pair of columns.
#' * `rank(x)`: the place of each cell of `x` in ascending order, from 1, as a double, one
#'   value for each row: `calc(rank(crp))` in [r8set()], and `rule(rank(-crp) <= 3)` in
#'   [r8filter()] for the three largest. Equal cells have the mean of their places. `x` holds
#'   numbers, dates, or date-times, or is an ordered factor.
#' * `row_number()`: the number of each row in the order of the table, from 1, as an integer,
#'   one value for each row: `r8set(x, calcs(nth = row_number()), by = "id")` numbers the rows
#'   of each `id`. It takes no argument, and numbers the rows with missing cells too.
#' * `min()` and `max()`: the least and the greatest value of one column. `pmin()`
#'   and `pmax()` compare the cells of each row, over several columns.
#' * `first()` and `last()`: the cell of the first and the last row, of the
#'   column's kind.
#'
#' Missing cells:
#'
#' * An aggregate over a missing cell is missing, and so are `first()` and
#'   `last()` of a missing first or last cell. An aggregate over a `NaN` and no missing cell
#'   is `NaN`.
#' * `na.rm = TRUE` leaves out the missing cells and every `NaN`. `na_count()` and
#'   `n_nonmissing()` take none.
#'   `cor()` leaves out the rows where one of its two columns has either.
#' * `omit_missing(x)` as the operand of an aggregate, `calc(mean(omit_missing(crp)))`, leaves
#'   out the missing cells and keeps every `NaN`. It stands nowhere else in `calc()`, since it
#'   gives fewer values than the table has rows.
#' * `require_nonmissing(x)` is `x`, and an error of its row where `x` is missing. A `NaN`
#'   stays.
#' * `rank()` of a missing cell is missing, and that of `NaN` is `NaN`. Neither counts among
#'   the places of the others, as with `na.last = "keep"` of R's `rank()`, so `rank()` takes
#'   no `na.rm`.
#' * With no cell left, `sum()`, `n_distinct()`, `na_count()`, and `n_nonmissing()` are 0. `mean()`,
#'   `median()`, `quantile()`, `sd()`, and `var()` are `NaN`, with the message
#'   `calculation_nan`, and so are `sd()` and `var()` of one cell, and `cor()` of fewer than
#'   two rows or of a column whose numbers are all equal. `min()`, `max()`, `first()`,
#'   and `last()` are missing.
#'
#' @section Typed functions:
#' A call of a name that is no function of the dialect calls a typed function of
#' [new_function()], found where `calc()` is called and matched to its parameters
#' as R matches a call: `calc(trimmed_mean(sbp, trim = 0.2))`.
#'
#' * The functions of the dialect come first, so a typed function named `mean` is
#'   not called by `mean()`.
#' * A parameter of `type_vec(T)` or of a factor takes the cells of its argument
#'   in the rows of each group, or of the table without `by`; a scalar parameter
#'   takes a constant or `val()`; an omitted parameter takes its constant default,
#'   and a default written in R is an error.
#' * The function returns one logical, integer, double, string, date, date-time,
#'   or civil date-time, of a type with `allow_missing = TRUE` or without it, and its value
#'   has no unit.
#' * Each call is checked as a direct call: a missing cell for a parameter of
#'   `type_vec(type_double())` is the call's error, with the group's keys, and a
#'   parameter of `type_vec(type_double(allow_missing = TRUE))` receives the missing cells.
#' * A function whose body is [rust()] is called from R8's Rust code through the
#'   body that its package registers, with the cells of each group as an R vector,
#'   and its body runs at most once for each call: a call whose arguments the
#'   checks refuse runs through the function's closure, which raises the error of
#'   a direct call, and an error or a refused result of the body is the error that
#'   a direct call raises.
#' * An R error or an interrupt inside the body continues as itself.
#' * A rule and a computed field call no function.
#'
#' @section Types:
#' A computed column takes the type of its kind that admits every value of the
#' kind, each with `allow_missing = TRUE`:
#'
#' * `type_logical()`, `type_integer()`, `type_character()`, `type_date()`, or
#'   `type_posixct()`.
#' * `type_double()`.
#'
#' `type` states another:
#'
#' * `type` gives the column another column type, against which its cells are
#'   checked as a column written to a table is, and which the table stores:
#'   `calc(weight / height^2, type = type_double(min = 0))`.
#' * A column that the table's type declares takes its declaration, and a `type`
#'   other than the declaration's is refused (`calc_type_declared`).
#'
#' @param expr Expression: The expression, over the columns of a table.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param type Optional `r8_field_type`: The column type of the computed column,
#'   as [r8columns()] lists column types: an atomic type or a factor
#'   type, with `allow_missing = TRUE` where its cells may be missing. A date-time type of
#'   another zone than the one zone of the date-times that the expression reads
#'   is refused (`zone_mismatch`).
#' @param names Optional Character: The exact names of the computed columns,
#'   one for each column that the expression's [each()] selects, in selection
#'   order, or one for an expression without [each()]; for an unnamed entry.
#'
#' @return An `r8_calc`.
#'
#' @examples
#' calc(weight_kg / height_m^2)
#' calc(mean(sbp, na.rm = TRUE))
#' m <- "auc"
#' calc(median(each(m)))
#' calc(median(each(base_type = "double")), names = c("med_auc", "med_brier"))
#' trimmed_mean <- new_function(
#'   "trimmed_mean",
#'   function(x = arg(type_vec(type_double())), trim = arg(type_double(), 0)) {
#'     mean(x, trim = trim)
#'   },
#'   return_type = type_double()
#' )
#' d <- Raven(g = c("a", "b", "a", "b"), x = c(1, 2, 3, 40))
#' r8summarize(d, list(x = calc(trimmed_mean(x, trim = 0.25))), by = "g")
#'
#' @export
calc <- function(expr, ..., type = NULL, names = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  e <- substitute(expr)
  # An expression of the dialect alone is read in Rust; one with `val()`,
  # `each()`, or a call of another function is read by `calc_value()`.
  if (is.null(type) && is.null(names)) {
    fast <- r8_calc_fast(e)
    if (!is.null(fast)) {
      return(fast)
    }
  }
  env <- parent.frame()
  if (is.call(e) && identical(e[[1L]], as.name("quote"))) {
    e <- e[[2L]]
  }
  calc_value(e, env, type = type, names = names)
} # /R8::calc


# %% calc_value ----
#' The calc() value of an expression
#'
#' @param e The unevaluated expression.
#' @param env Environment: Where `calc()` or `calcs()` is called.
#' @param given Logical: Whether `e` is a call of `val()` given to `calcs()`.
#' @param type Optional `r8_field_type`: The column type, `calc(type = )`.
#' @param names Optional Character: The names, `calc(names = )`.
#'
#' @return An `r8_calc`.
#'
#' @keywords internal
#' @noRd
calc_value <- function(e, env, given = FALSE, type = NULL, names = NULL) {
  if (!is.null(type) && !r8_is_column_type(type)) {
    refuse_argument("type", type, "column_type")
  }
  if (
    !is.null(names) &&
      (!is.character(names) || anyNA(names) || is.object(names))
  ) {
    names <- argument_value(names, "names", "strings")
  }
  calls <- new.env(parent = emptyenv())
  e <- if (given) val_value(e, env, TRUE) else rule_expr(e, env, calls)
  out <- unwrap(r8_rule(e, NULL, NULL, NULL))
  out <- list(
    expr = out[["invariant"]],
    call = e,
    functions = as.list(calls),
    type = type,
    names = names
  )
  class(out) <- "r8_calc"
  out
} # /R8::calc_value


# %% calcs ----
#' Declare several expressions
#'
#' `calcs(...)` captures each argument as [calc()] captures its expression, in
#' the caller's environment, and gives the list of the `calc()` values, named by
#' the arguments' names, `NULL` where no argument is named:
#' `identical(calcs(n = n(), mean(sbp)), list(n = calc(n()), calc(mean(sbp))))`
#' is `TRUE`. It takes the list of every function that takes `calc()` values:
#' [r8summarize()] and [r8set()].
#'
#' An entry with `type` or `names`, a stored `calc()` value, and one built in a
#' loop join the list with `c()`: `c(calcs(n = n()), list(calc(mean(each(xs)),
#' names = paste0("avg_", xs))))`. An argument that is a `calc()` call, an
#' empty argument, `!!!`, `val()` of a `calc()` value, a repeated name, and an
#' entry named `type` or `names` that is a constant, such as `names = "avg"`,
#' are refused; `list(names = calc("avg"))` computes a column of that name.
#'
#' @param ... Expressions of the rule dialect, as [calc()] takes them, each
#'   named by its entry's name or unnamed.
#'
#' @return A list of `r8_calc` values.
#'
#' @examples
#' r <- Raven(ward = c("ICU", "ICU", "Cardiology"), sbp = c(142, 135, 128))
#' r8summarize(r, calcs(n = n(), mean(sbp), sd(sbp)), by = "ward")
#' identical(calcs(n = n(), mean(sbp)), list(n = calc(n()), calc(mean(sbp))))
#'
#' @export
calcs <- function(...) {
  call <- substitute(list(...))
  # Expressions of the dialect alone are read in Rust; the others, and every
  # refusal, by the loop below.
  fast <- r8_calcs_fast(call)
  if (!is.null(fast)) {
    return(fast)
  }
  env <- parent.frame()
  args <- as.list(call)[-1L]
  if (length(args) == 0L) {
    r8_fail("calcs_none")
  }
  tags <- names(args) %||% rep("", length(args))
  repeated <- tags[nzchar(tags) & duplicated(tags)]
  if (length(repeated) > 0L) {
    r8_fail(
      "name_repeated",
      argument = "...",
      name = repeated[[1L]],
      received = repeated[[1L]]
    )
  }
  out <- vector("list", length(args))
  for (i in seq_along(args)) {
    if (identical(args[[i]], quote(expr = ))) {
      r8_fail("calcs_empty", i = i)
    }
    e <- args[[i]]
    if (is.call(e) && is_rule_fn(e[[1L]], "calc")) {
      inner <- if (length(e) >= 2L) deparsed(e[[2L]])
      r8_fail("calcs_calc", i = i, text = deparsed(e), inner = inner)
    }
    if (
      is.call(e) &&
        identical(e[[1L]], as.name("!")) &&
        is.call(e[[2L]]) &&
        identical(e[[2L]][[1L]], as.name("!"))
    ) {
      r8_fail("calcs_splice", text = deparsed(e))
    }
    given <- is.call(e) && is_rule_fn(e[[1L]], "val")
    if (is.name(e) && inherits(get0(as.character(e), envir = env), "r8_calc")) {
      r8_fail("calcs_stored", text = deparsed(e), name = deparsed(e))
    }
    if (tags[[i]] == "type" || tags[[i]] == "names") {
      # A value that fails to read, and a constant, are refused as an option of
      # calcs(), and a stored calculation as itself.
      option <- function(cnd) {
        if (!inherits(cnd, "r8_error_calcs_stored")) {
          r8_fail("calcs_option", name = tags[[i]], text = deparsed(e))
        }
      }
      out[[i]] <- withCallingHandlers(calc_value(e, env, given), error = option)
      if (r8_calc_is_constant(out[[i]][["expr"]])) {
        option(NULL)
      }
    } else {
      out[[i]] <- calc_value(e, env, given)
    }
  }
  if (any(nzchar(tags))) {
    names(out) <- tags
  }
  out
} # /R8::calcs


# %% deparsed ----
#' An expression as one line of text
#'
#' @param e The expression.
#'
#' @return Character: One string, the lines of `deparse()` joined by spaces.
#'
#' @keywords internal
#' @noRd
deparsed <- function(e) {
  paste(deparse(e), collapse = " ")
} # /R8::deparsed


# %% deparse_one_line ----
#' The text of an argument of a call, as R writes it, on one line
#'
#' A data object that the call holds, as `do.call()` builds one, is written by
#' its class: `<data.frame>` (`r8_written_argument()`).
#'
#' @param x The argument's expression.
#'
#' @return Character: One string.
#'
#' @keywords internal
#' @noRd
deparse_one_line <- function(x) {
  text <- deparse(r8_written_argument(x), width.cutoff = 60L, nlines = 2L)
  gsub("`(<[^`<>]+>)`", "\\1", paste(text, collapse = " "))
} # /R8::deparse_one_line


# %% is_rule_fn ----
#' Whether a callee is a function of rules
#'
#' @param head The callee of a call.
#' @param name Character: The function's name, which matches the bare name
#'   and `R8::name`.
#'
#' @return Logical: One value.
#'
#' @keywords internal
#' @noRd
is_rule_fn <- function(head, name) {
  identical(head, as.name(name)) ||
    (is.call(head) &&
      identical(head[[1L]], as.name("::")) &&
      identical(head[[2L]], as.name("R8")) &&
      identical(head[[3L]], as.name(name)))
} # /R8::is_rule_fn


# %% val_value ----
#' The constant a val() call gives
#'
#' @param e The `val()` call.
#' @param env Environment: Where `rule()` is called.
#' @param calcs Logical: Whether `e` is given to `calcs()`, which refuses a
#'   stored calculation.
#'
#' @return One constant, or a call to `c()` of constants.
#'
#' @keywords internal
#' @noRd
val_value <- function(e, env, calcs = FALSE) {
  text <- paste(deparse(e), collapse = " ")
  if (length(e) != 2L || (!is.null(names(e)) && nzchar(names(e)[[2L]]))) {
    r8_fail("val_arguments", text = text)
  }
  if (contains_val(e[[2L]])) {
    r8_fail("val_nested", text = text)
  }
  v <- eval(e[[2L]], env)
  if (calcs && inherits(v, "r8_calc")) {
    r8_fail("calcs_stored", text = deparsed(e), name = deparsed(e[[2L]]))
  }
  if (inherits(v, "r8_each")) {
    return(each_call(v))
  }
  if (inherits(v, c("Date", "POSIXct")) && !anyNA(v)) {
    days <- as.double(v)
    if (
      all(is.finite(days)) && (!inherits(v, "Date") || all(days == round(days)))
    ) {
      v <- r8_date_literals(days, inherits(v, "POSIXct"))
    }
  }
  # A civil date-time is the text of its reading, which a rule reads against
  # a column of civil date-times.
  if (inherits(v, "r8_civil_datetime") && !anyNA(v)) {
    v <- as.character(v)
  }
  ok <- (is.logical(v) || is.integer(v) || is.double(v) || is.character(v)) &&
    is.null(attr(v, "class", exact = TRUE)) &&
    length(v) >= 1L &&
    # `NaN` and an infinity are numbers, of which is.na() takes `NaN` as missing.
    !any(is.na(v) & !is.nan(v))
  if (!ok) {
    r8_fail("val_not_constant", text = text)
  }
  v <- as.vector(v)
  if (length(v) == 1L) {
    return(v)
  }
  as.call(c(as.name("c"), as.list(v)))
} # /R8::val_value


# %% contains_val ----
#' Whether an expression calls val()
#'
#' @param e An expression.
#'
#' @return Logical: One value.
#'
#' @keywords internal
#' @noRd
contains_val <- function(e) {
  if (!is.call(e)) {
    return(FALSE)
  }
  if (is_rule_fn(e[[1L]], "val")) {
    return(TRUE)
  }
  any(vapply(as.list(e)[-1L], contains_val, logical(1)))
} # /R8::contains_val


# %% as_rules ----
#' A rules argument as a list of rules
#'
#' A name in the list is the ID of its rule, in a declaration and in a check alike.
#'
#' @param rules A list of `rule()` calls.
#' @param arg Character: The argument's name, for messages.
#'
#' @return List: The rules, without names.
#'
#' @keywords internal
#' @noRd
as_rules <- function(rules, arg = "rules") {
  unwrap(r8_named_rules(rules, arg))
} # /R8::as_rules
