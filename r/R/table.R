# table.R
# ::R8::
# 2026- EDG rtemis.org

# Tables: the declaration of a table type, the construction of its values, and the
# operations on their columns and rows.
#
# spec: R8/raven

# %% new_table_type ----
#' Declare a table type
#'
#' A table type declares the columns of its values, which are tables: each holds
#' columns, vectors of one length, each with a name. A value reads as a list of its columns, with `$`, `[[`, `names()`, and
#' `lapply()`, and as a data frame with `[i, j]`, `dim()`, `head()`, and
#' `as.data.frame()`; `lm()` and the other functions that call
#' `as.data.frame()` take one ([Raven]).
#'
#' `columns` declares the columns that every value has. With `open = TRUE`, a value
#' has other columns too, after the declared ones, of any name and of any of the
#' column types. [Raven] is the open table type without declared columns.
#' [type_table()] declares a table type without a name, for a field.
#'
#' @param name Character: The type name, an R8 name.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param columns Named list, or a table type: The columns, each a field type,
#'   such as `type_double(min = 0)`, or a [column()], which takes a unit, a
#'   description, and whether the values are distinct; or a table type object,
#'   such as [r8schema()] gives of a table, or a declared table type, whose
#'   columns these are. A table type that holds rules, or that is open, needs
#'   `rules` and `open` stated in the call. The cells of a column may be missing
#'   where its type is `type_option()`. A column's name is not empty, does not begin
#'   with `$`, and holds no control character.
#' @param open Logical: If TRUE, values have other columns too.
#' @param description Character: The description.
#' @param version Integer: The version, which a migration increments.
#' @param rules List of [rule()]: The rules that every row satisfies. A rule reads
#'   the cells of its row by the names of the columns.
#'
#' @return The type object, a function that constructs values of the columns
#'   given by name, `Vitals(age = c(40, 52))`. `r8convert(x, Vitals)` converts a
#'   data frame or a value of another table ([Tabular]), with every problem of
#'   its columns in one error, and `do.call(Vitals, cols)` takes a named list of
#'   columns.
#'
#' @section Copies:
#' The columns given by name and those of a data frame that [r8convert()] or
#' [r8to_raven()] converts are not copied. The columns of a data.table are, since
#' data.table changes a column in place. An operation on the columns shares them;
#' one on the rows makes new columns. `r8validate()` checks a value again.
#'
#' @section Operations:
#' `x[i, j]` gives the rows `i` and the columns `j`, always as a table, and `x[j]`
#' gives columns. `i` is a [rule()], whose names are columns, `x[rule(age > 40), ]`, or
#' holds positions, all positive or all negative, or is a logical vector with one value
#' per row; `j` holds names or positions. [r8filter()] and [r8select()] are functions
#' for the two; [r8sort()] orders rows, [r8join()] pairs the rows of two tables by
#' the values of key columns, and [r8set()] and the functions with it change
#' columns. `x$a <- value`
#' replaces a column, adds one to an open table, and, with `NULL`, removes one;
#' the new column is checked, with the rules that read it. A result without a column
#' that its type requires is a [Raven]. `rbind()` binds the rows of values of one
#' type with the same columns and units.
#'
#' `as.matrix()`, `t()`, `is.na()`, `summary()`, `duplicated()`, and other functions of
#' R read a table as a data frame; `unique()`, `split()`, and `na.omit()` give tables.
#' `cbind()`, `transform()`, `within()`, `subset()`, `sort()`, `aggregate()`, and
#' `merge()` are errors that name the function of R8.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Vitals <- new_table_type("Vitals", columns = list(
#'   age = column(type_double(min = 0), unit = "a"),
#'   sbp = type_double(min = 0, max = 400)
#' ), open = TRUE)
#' v <- Vitals(age = c(40, 52), sbp = c(120, 140), sex = c("f", "m"))
#' v
#' v$age
#' v[rule(age > 45), c("age", "sex")]
#' try(v$sbp <- c(120, -1))
#' r8convert(data.frame(age = 61, sbp = 118), Vitals)
#' options(op)
#'
#' @export
new_table_type <- function(
  name,
  ...,
  columns = list(),
  open = FALSE,
  description = "",
  version = 1L,
  rules = list()
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (is.list(name)) {
    r8_fail("table_type_name_missing")
  }
  if (!is_name(name)) {
    r8_fail("type_name_invalid", name = name, example = "Vitals")
  }
  if (inherits(columns, "r8_field_type") || inherits(columns, "r8_type")) {
    check_copied_parts(columns, "table", missing(rules), missing(open), name)
  } else if (length(columns) > 0L) {
    check_members(columns, "columns", paste0("`", name, "`"))
  }
  check_flag(open, "open")
  declare(
    if (open) "open_table" else "table",
    name,
    description,
    version,
    "type",
    columns,
    as_rules(rules),
    parent.frame(),
    "r8_table_type"
  )
} # /R8::new_table_type


# %% Raven ----
#' A table of any columns
#'
#' `Raven` is a table type ([new_table_type()]) that declares no column and takes any,
#' by name: `Raven(age = c(40, 52), sex = c("f", "m"))`. [r8to_raven()] converts a
#' data frame, a data.table, a tibble, or a value of another table ([Tabular]), and
#' `do.call(Raven, cols)` takes a named list of columns.
#'
#' A column is a logical, an integer, a double, a character vector, a factor, a
#' `Date`, a `POSIXct`, or an `r8_civil_datetime` ([r8as_civil()]). Cells may be missing, and a double column is finite
#' unless [r8to_raven()] admits more. The name of a column is any text that does
#' not begin with `$`.
#'
#' @param ... The columns, by name.
#' @return A value of `R8::Raven`.
#'
#' @examples
#' Raven(age = c(40, 52), sex = c("f", "m"))
#' r <- r8to_raven(iris)
#' dim(r)
#' r[rule(Petal.Width > mean(Petal.Width)), c("Species", "Petal.Width")]
#' coef(lm(Sepal.Length ~ Petal.Length, data = r))
#'
#' @name Raven
#' @export
Raven <- NULL


# %% table_value ----
#' Construct a value of a table
#'
#' @param qname Character: The qualified type name.
#' @param args List: The constructor's arguments.
#' @param type Function: The constructor.
#'
#' @return The value; signals `r8_value_error`.
#'
#' @keywords internal
#' @noRd
table_value <- function(qname, args, type) {
  table_new(qname, table_columns(args, qname), type)
} # /R8::table_value


# %% table_new ----
#' A value of a table of the columns given
#'
#' @param qname Character: The qualified type name.
#' @param given List: As `table_columns()` gives it.
#' @param type Function: The constructor.
#'
#' @return The value; signals `r8_value_error` with every problem of the
#'   columns, whose function is the table type's constructor.
#'
#' @keywords internal
#' @noRd
table_new <- function(qname, given, type, verbosity = 1L) {
  res <- r8_table_new(
    given[["columns"]],
    qname,
    given[["own"]],
    given[["facts"]],
    NULL,
    NULL
  )
  if (
    inherits(res, "r8_problems") &&
      identical(res[["errors"]][["code"]][1L], "type_unregistered") &&
      ensure_registered(type)
  ) {
    res <- r8_table_new(
      given[["columns"]],
      qname,
      given[["own"]],
      given[["facts"]],
      NULL,
      NULL
    )
  }
  if (inherits(res, "r8_problems")) {
    construct_error(
      res,
      qname,
      "",
      inputs = given[["columns"]],
      table = TRUE,
      fun = qname
    )
  }
  .Call(.r8_c_inform, verbosity)
  res
} # /R8::table_new


# %% raven_of ----
#' A raven of computed columns with their facts
#'
#' @param columns Named list: The columns.
#' @param facts Named list or `NULL`: The facts of the columns, by name.
#' @param types Named list or `NULL`: The column types of `calc(type = )`, by
#'   name.
#'
#' @return A [Raven]; an error of a non-finite value names the flag of
#'   `calc(type = )` that admits it.
#'
#' @keywords internal
#' @noRd
raven_of <- function(columns, facts, types = NULL) {
  res <- r8_table_new(columns, "R8::Raven", FALSE, facts, types, NULL)
  if (inherits(res, "r8_problems")) {
    construct_error(
      res,
      "R8::Raven",
      "",
      inputs = columns,
      table = TRUE,
      flags = "calc"
    )
  }
  .Call(.r8_c_inform, 1L)
  res
} # /R8::raven_of


# %% table_columns ----
#' The columns that a constructor's arguments give
#'
#' @param args List: The arguments, the columns by name.
#' @param qname Character: The qualified type name, for messages.
#'
#' @return List with `columns`, a named list; `own`, `FALSE`; and `facts`,
#'   `NULL`.
#'
#' @keywords internal
#' @noRd
table_columns <- function(args, qname) {
  keys <- names(args)
  if (length(args) == 1L && (is.null(keys) || !nzchar(keys))) {
    x <- args[[1L]]
    r8_fail(
      "raven_input",
      qname = qname,
      x = x,
      tabular = is_tabular(x),
      list = is.list(x) && !is.object(x),
      matrix = is.matrix(x)
    )
  }
  if (
    length(args) > 0L && (is.null(keys) || anyNA(keys) || !all(nzchar(keys)))
  ) {
    r8_fail(
      "column_without_name",
      constructor = qname,
      `function` = qname,
      received = args
    )
  }
  attributes(args) <- list(names = keys)
  list(columns = args, own = FALSE, facts = NULL)
} # /R8::table_columns


# %% is_tabular ----
#' Whether a value gives named columns
#'
#' @param x Object.
#'
#' @return Logical: `TRUE` for a value of a table and for an object of a type or
#'   class with an impl of `Tabular`.
#'
#' @keywords internal
#' @noRd
is_tabular <- function(x) {
  (is_value(x) && inherits(x, "r8_table")) ||
    !is.null(tabular_impl(x))
} # /R8::is_tabular


# %% tabular_impl ----
#' The impl of `Tabular@columns` for a value
#'
#' @param x Object.
#'
#' @return The impl function, or `NULL` for a value without one.
#'
#' @keywords internal
#' @noRd
tabular_impl <- function(x) {
  if (inherits(x, "r8_value") && !is_value(x)) {
    return(NULL)
  }
  select_tuple("R8::Tabular", "columns", list(x))
} # /R8::tabular_impl


# %% .tabular_columns ----
#' The columns of a value that gives named columns
#'
#' For packages built on R8: the named list of the columns of a value of
#' `type_dyn(Tabular)`, a data frame, an R8 table, or an object of another class that
#' implements [Tabular], as [r8to_raven()] reads them. An object without an impl of
#' `Tabular` raises `r8_argument_error`, whose message suggests `do.call(Raven, x)`
#' for a named list of columns.
#'
#' @param x A value of `type_dyn(Tabular)`.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param arg Character: The argument, for messages.
#'
#' @return Named list: The columns, each a vector with one element for each row.
#'
#' @examples
#' names(.tabular_columns(iris))
#' tryCatch(.tabular_columns(list(a = 1)), error = conditionMessage)
#'
#' @keywords internal
#' @export
.tabular_columns <- function(x, ..., arg = "x") {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  tabular_value(x, arg)[["columns"]]
} # /R8::.tabular_columns


# %% .tabular_facts ----
#' The facts of the columns of a value that gives named columns
#'
#' For packages built on R8 that make a table of the columns of another, such as
#' R8.io's `r8set_types()`: the facts of each column of an R8 table that has
#' facts, its unit, description, `of`, and `source_name` ([r8columns()]), declared
#' or its own; a value of another class has none.
#'
#' @param x A value of `type_dyn(Tabular)`.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param arg Character: The argument, for messages.
#'
#' @return Named list: For each column that has facts, by name, a named list of
#'   its facts, as [.set_facts()] takes them.
#'
#' @examples
#' r <- r8annotate(Raven(age = c(40L, 52L), id = 1:2), unit = c(age = "year"))
#' .tabular_facts(r)
#'
#' @keywords internal
#' @export
.tabular_facts <- function(x, ..., arg = "x") {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  tabular_value(x, arg)[["facts"]] %||% list()
} # /R8::.tabular_facts


# %% .set_facts ----
#' A table with the facts of its columns
#'
#' For packages built on R8 that make a table of data of another form, such as
#' R8.io's readers: the table `x` in which each column that `facts` names has
#' those facts in place of its own, and every other column keeps its own.
#'
#' @param x A value of a table.
#' @param facts Named list: For each column, by name, a named list of its facts,
#'   `unit`, `description`, `of`, and `source_name`, each one string, as
#'   [.tabular_facts()] and [.table_type()] give them.
#'
#' @return A value of the type of `x`; a column that `x` lacks, or a fact of a
#'   column that its type declares, raises the error of [r8annotate()].
#'
#' @examples
#' r <- Raven(age = c(40L, 52L), id = 1:2)
#' r8columns(.set_facts(r, list(age = list(unit = "year"))))
#'
#' @keywords internal
#' @export
.set_facts <- function(x, facts) {
  check_table(x)
  held <- r8_table_facts(x) %||% list()
  held[names(facts)] <- facts
  held <- lapply(held[lengths(held) > 0L], facts_in_order)
  # The columns in the table's order, as r8annotate() sets them.
  held <- held[order(match(names(held), names(x)))]
  table_result(r8_table_set_facts(x, if (length(held) > 0L) held), x)
} # /R8::.set_facts


# %% tabular_value ----
#' The columns of a value that gives named columns
#'
#' A value of a table gives its columns with their facts: units, descriptions,
#' `of`, and `source_name`, and its own rules. Any other value gives the
#' columns of its impl of `Tabular`.
#'
#' @param x Object: A value of `type_dyn(Tabular)`.
#' @param arg Character: The argument, for messages.
#'
#' @return List with `columns`, a named list; `own`, whether a value made of
#'   them copies them; `facts`, those of a table's value, or `NULL`; and
#'   `rules`, a table's own rules, or `NULL`. An object without an impl of
#'   `Tabular` raises `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
tabular_value <- function(x, arg = "x") {
  if (is_value(x) && inherits(x, "r8_table")) {
    require_current(x)
    about <- r8_table_columns(x)
    facts <- lapply(seq_along(about[["name"]]), function(k) {
      f <- list(
        unit = about[["unit"]][[k]],
        description = about[["description"]][[k]],
        of = about[["of"]][[k]],
        source_name = about[["source_name"]][[k]]
      )
      f[!vapply(f, is.na, NA)]
    })
    names(facts) <- about[["name"]]
    columns <- as.list(x)
    # A table of no columns gives its row count.
    if (length(columns) == 0L) {
      attr(columns, "row.names") <- .set_row_names(nrow(x))
    }
    return(list(
      columns = columns,
      own = FALSE,
      facts = facts[lengths(facts) > 0L],
      rules = r8_table_own_rules(x)
    ))
  }
  # A data frame of no other class takes R8's impl, the one impl of Tabular for
  # data.frame.
  if (identical(oldClass(x), "data.frame")) {
    return(list(columns = data_frame_columns(x), own = FALSE, facts = NULL))
  }
  impl <- tabular_impl(x)
  if (is.null(impl)) {
    refuse_argument(arg, x, "tabular")
  }
  columns <- impl(x)
  # The construction of a table checks each name.
  if (
    !is.list(columns) ||
      is.object(columns) ||
      (length(columns) > 0L && is.null(names(columns)))
  ) {
    r8_fail(
      "tabular_columns_result",
      classes = class(x),
      received = columns
    )
  }
  # data.table changes its columns in place.
  list(columns = columns, own = inherits(x, "data.table"), facts = NULL)
} # /R8::tabular_value


# %% data_frame_columns ----
#' The columns of a data frame, its impl of `Tabular@columns`
#'
#' @param x A data frame.
#'
#' @return Named list: The columns; a data frame of no columns gives its row
#'   count as the attribute `row.names`.
#'
#' @keywords internal
#' @noRd
data_frame_columns <- function(x) {
  columns <- unclass(x)
  attributes(columns) <- list(names = names(x))
  if (length(columns) == 0L) {
    attr(columns, "row.names") <- .set_row_names(nrow(x))
  }
  columns
} # /R8::data_frame_columns


# %% declare_tabular ----
#' Implement `Tabular` for R8's tables and for data frames, and `Table` for
#' R8's tables
#'
#' The impls for [Raven] apply to a value of every table type, which
#' dispatches as a raven after its own type; the impl for `data.frame` applies
#' to tibbles and data.tables, whose class vectors hold it.
#'
#' @param ns Environment: R8's namespace.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
declare_tabular <- function(ns) {
  impl_declare(
    Tabular,
    Raven,
    list(columns = function(x) as.list(x)),
    NULL,
    ns
  )
  impl_declare(
    Tabular,
    host_class("data.frame"),
    list(columns = data_frame_columns),
    NULL,
    ns
  )
  impl_declare(Table, Raven, list(), NULL, ns)
  invisible(NULL)
} # /R8::declare_tabular


# %% default_rownames ----
#' Whether a data frame has the default row names
#'
#' @param x A data frame.
#'
#' @return Logical: `TRUE` for the compact form `c(NA, -n)` or the integers
#'   `1:n`, which subsetting leaves; `FALSE` for other integers and for
#'   characters.
#'
#' @keywords internal
#' @noRd
default_rownames <- function(x) {
  if (.row_names_info(x) <= 0L) {
    return(TRUE)
  }
  rn <- attr(x, "row.names", exact = TRUE)
  is.integer(rn) && identical(rn, seq_along(rn))
} # /R8::default_rownames


# %% r8to_raven ----
#' A data frame or a table as a raven
#'
#' Converts a value that gives named columns ([Tabular]) to a raven: a data frame,
#' a tibble, a data.table, an R8 table, or an object of another class with an impl
#' of `Tabular`. An R8 table keeps the units and the descriptions of its columns.
#' Each column of a raven has the type of its R vector: optional; a factor of
#' its levels, in their order, and its ordered flag; a date-time of its zone,
#' or of an unset zone; and, for doubles, admitting `Inf` and `NaN`. `types`
#' gives a column another column type, such as `type_option(type_double())`,
#' which refuses `Inf` and `NaN`, or `type_factor_open()`, a factor of any
#' levels; the column's cells are checked against it, and the raven keeps it
#' through operations, documents, and saved values. A type equal to that of the
#' vector's kind, such as `type_r_double()`, is the type the column has without
#' it. `rules` gives the raven rules of its own, each over one row by the names
#' of the columns, which every row satisfies at conversion and after each
#' write; [r8set_rules()] replaces them. A table holds no row names:
#' `r8to_raven()` takes a data frame whose row names are the default integers,
#' the compact form or `1:n`, refuses any other, and keeps them in a new first
#' column, or drops them. `do.call(Raven, cols)` takes a named list of columns.
#'
#' @param x A value of `type_dyn(Tabular)`: a data frame or an R8 table.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param rownames_to Optional Character: The name of a new first column that
#'   holds the row names, as R stores them; `NULL` for no such column.
#' @param drop_rownames Logical: Drop row names other than the default integers.
#' @param types Optional named list: A column type for each column by name: a
#'   scalar, a factor, or `type_option()` of one. The changes of storage that
#'   these types determine are made without a message.
#' @param rules Optional list of [rule()]: The raven's rules, each over one row,
#'   such as `list(rule(lo <= hi))`; a name in the list is the rule's ID. A
#'   rule that reads whole columns, such as `mean(x)`, is refused
#'   (`rule_aggregate`). `x` has no rules: an R8 table with rules is refused
#'   (`table_has_rules`), and [r8set_rules()] replaces a raven's rules. Without
#'   `rules`, a raven keeps its own.
#' @param reorder_levels Logical: If TRUE, a factor whose levels are its
#'   type's levels in another order is re-coded to the declared order, which a
#'   message states (`levels_reordered`); otherwise it is refused
#'   (`levels_order`).
#' @param round_to_microsecond Logical: If TRUE, a date-time below the
#'   microsecond is rounded to the nearest microsecond, a tie to the even
#'   count, which a message states (`datetime_rounded`); otherwise it is
#'   refused (`not_microsecond`).
#' @param verbosity Integer [0, Inf): 0 writes no message and signals none, 1
#'   the summary of the changes that the call makes to the values given,
#'   grouped by kind, and 2 and above a line for each change.
#'
#' @return A value of `R8::Raven`.
#'
#' @examples
#' r8to_raven(iris)
#' r8to_raven(mtcars, rownames_to = "model")
#' r8to_raven(iris[51:53, ], drop_rownames = TRUE)
#' r8to_raven(data.frame(ratio = c(1, Inf, NaN)))
#' r8columns(
#'   r8to_raven(
#'     data.frame(ratio = c(0.5, NA), grade = factor(c("b", "a"))),
#'     types = list(ratio = type_option(type_double()), grade = type_factor_open())
#'   )
#' )
#' bp <- r8to_raven(
#'   data.frame(sbp = c(120, 135), dbp = c(80, 85)),
#'   rules = list(PRESSURES = rule(dbp < sbp, message = "dbp is below sbp."))
#' )
#' try(bp$dbp <- c(80, 140))
#'
#' @export
r8to_raven <- function(
  x,
  ...,
  rownames_to = NULL,
  drop_rownames = FALSE,
  types = NULL,
  rules = NULL,
  reorder_levels = FALSE,
  round_to_microsecond = FALSE,
  verbosity = 1L
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_flag(drop_rownames, "drop_rownames")
  types <- check_types(types)
  if (!is.null(rules)) {
    rules <- as_rules(rules)
    table_result(r8_table_rules_refusal(x), x)
  }
  mode <- .Call(
    .r8_c_enter,
    verbosity,
    !is.null(types), # explicit
    reorder_levels,
    round_to_microsecond,
    FALSE, # remove_attributes
    FALSE, # drop_members
    FALSE # sort_names
  )
  on.exit(.Call(.r8_c_leave, mode), add = TRUE)
  if (
    !is.null(rownames_to) &&
      (!is.character(rownames_to) ||
        length(rownames_to) != 1L ||
        is.na(rownames_to) ||
        is.object(rownames_to))
  ) {
    rownames_to <- argument_value(rownames_to, "rownames_to", "string")
  }
  if (!is.null(rownames_to) && drop_rownames) {
    argument_rules(
      "R8::to_raven",
      list(rownames_to = rownames_to, drop_rownames = drop_rownames)
    )
  }
  if (
    is.null(types) && is.null(rules) && is_value(x) && inherits(x, "r8_table")
  ) {
    res <- r8_table_to_raven(x)
    if (!is.null(res)) {
      return(res)
    }
  }
  given <- tabular_value(x)
  if (is.data.frame(x) && !is.null(rownames_to)) {
    if (rownames_to %in% names(x)) {
      r8_fail(
        "column_exists",
        argument = "rownames_to",
        name = rownames_to,
        of = "table",
        received = rownames_to
      )
    }
    rn <- if (.row_names_info(x) <= 0L) {
      seq_len(nrow(x))
    } else {
      attr(x, "row.names", exact = TRUE)
    }
    given[["columns"]] <- c(
      stats::setNames(list(rn), rownames_to),
      given[["columns"]]
    )
  } else if (is.data.frame(x) && !drop_rownames) {
    check_rownames(x)
  }
  if (!is.null(rules)) {
    given[["rules"]] <- rules
  }
  raven_from(given, types, verbosity)
} # /R8::r8to_raven


# %% check_rownames ----
#' Refuse a data frame whose row names are not the default integers
#'
#' @param x Object.
#'
#' @return `NULL`, invisibly; signals `r8_value_error`.
#'
#' @keywords internal
#' @noRd
check_rownames <- function(x) {
  if (is.data.frame(x) && !default_rownames(x)) {
    r8_fail("rownames_refused", received = x)
  }
  invisible(NULL)
} # /R8::check_rownames


# %% check_types ----
#' Refuse an argument `types` of r8to_raven() that is not a named list of
#' column types
#'
#' @param types Optional named list: A column type for each column by name.
#'
#' @return `types`.
#'
#' @keywords internal
#' @noRd
check_types <- function(types) {
  if (is.null(types)) {
    return(NULL)
  }
  keys <- names(types)
  if (
    !is.list(types) ||
      is.object(types) ||
      length(types) == 0L ||
      is.null(keys) ||
      anyNA(keys) ||
      !all(nzchar(keys)) ||
      anyDuplicated(keys) > 0L
  ) {
    refuse_argument("types", types, "column_types")
  }
  for (k in keys) {
    if (!r8_is_column_type(types[[k]])) {
      refuse_argument(paste0("types$", backtick(k)), types[[k]], "column_type")
    }
  }
  types
} # /R8::check_types


# %% raven_from ----
#' A raven of the columns of a tabular value
#'
#' @param given List: As `tabular_value()` gives it, with `rules`, the raven's
#'   own rules, or `NULL`.
#' @param types Optional named list: A column type for each column by name,
#'   from `check_types()`, which the raven stores where it differs from the
#'   default of the column's kind.
#' @param verbosity Integer [0, Inf): As [r8to_raven()] takes it.
#'
#' @return A value of `R8::Raven`.
#'
#' @keywords internal
#' @noRd
raven_from <- function(given, types, verbosity = 1L) {
  if (!is.null(types)) {
    for (k in setdiff(names(types), names(given[["columns"]]))) {
      r8_fail("unknown_column", name = k, fields = names(given[["columns"]]))
    }
  }
  res <- r8_table_new(
    given[["columns"]],
    "R8::Raven",
    given[["own"]],
    given[["facts"]],
    types,
    given[["rules"]]
  )
  if (inherits(res, "r8_problems")) {
    construct_error(
      res,
      "R8::Raven",
      "",
      inputs = given[["columns"]],
      table = TRUE,
      flags = "raven"
    )
  }
  .Call(.r8_c_inform, verbosity)
  res
} # /R8::raven_from


# %% table_result ----
#' The result of an operation on a table
#'
#' @param res The value, or what refuses it: an `r8_refused` holds the record
#'   that the binding words, or, in `refused`, the value of a source of a
#'   setting that is not of the setting's type (`refuse_source()`); an
#'   `r8_problems` with `argument` holds the problems of an argument that is not
#'   of its type, and another `r8_problems` those of the result's value.
#' @param x The table.
#'
#' @return `res`; signals the condition of the refusal.
#'
#' @keywords internal
#' @noRd
table_result <- function(res, x) {
  if (inherits(res, "r8_refused")) {
    refuse_source(res)
    require_current(x)
    r8_raise(res[["record"]])
  }
  if (inherits(res, "r8_problems")) {
    if (!is.null(res[["argument"]])) {
      refuse_argument_problems(res[["argument"]], res)
    }
    construct_error(res, value_type(x), "")
  }
  res
} # /R8::table_result


# %% calc_entries ----
#' The entries of calc() values, as the binding takes them
#'
#' @param entries List: The `calc()` values, named by the entries' names, or
#'   unnamed.
#'
#' @return A list of `exprs`, the expressions, named by the entries' names, `""`
#'   for an unnamed entry; `names`, `NULL`, or a list of `NULL` or the names of
#'   each entry's `calc(names = )`; `types`, `NULL`, or a list of `NULL` or the
#'   column type of each entry's `calc(type = )`; and `functions`, the typed
#'   functions that the expressions call, by their qualified names.
#'
#' @keywords internal
#' @noRd
calc_entries <- function(entries) {
  n <- length(entries)
  exprs <- vector("list", n)
  given <- vector("list", n)
  stated <- vector("list", n)
  functions <- list()
  for (i in seq_len(n)) {
    e <- unclass(entries[[i]])
    exprs[i] <- list(e[["expr"]])
    given[i] <- list(e[["names"]])
    stated[i] <- list(e[["type"]])
    if (length(e[["functions"]]) > 0L) {
      functions <- c(functions, e[["functions"]])
    }
  }
  names(exprs) <- names(entries) %||% rep("", n)
  list(
    exprs = exprs,
    names = if (!all(vapply(given, is.null, NA))) given,
    types = if (!all(vapply(stated, is.null, NA))) stated,
    functions = functions
  )
} # /R8::calc_entries


# %% table_calc ----
#' The columns that calc() values compute over a table
#'
#' The binding expands the entries in the core: each `each()` resolved against
#' the table's columns, each expression expanded for each selected column, and
#' each column named. It calls each typed function that the values call
#' through `call_typed_function()`; the error of a call that fails is raised with the
#' column, the function, the keys of the group, and the call's condition as
#' `parent`.
#'
#' @param x The table.
#' @param entries List: The `calc()` values, named by the entries' names, or
#'   unnamed.
#' @param by Character: The key columns.
#' @param summary Logical: One value for each group.
#' @param n_threads Optional Integer: The argument `n_threads`.
#' @param fn Character: The table function, for a message.
#' @param report Optional function: Of the calls done and their total, which
#'   reports them to the progress hook (`map_progress()`).
#' @param map Logical: Each column is named after the column it reads, as
#'   `r8map()` names them.
#' @param verbosity Integer [0, Inf): The verbosity of the table function, at
#'   which the call's messages are raised (`r8_inform()`); 0 drops them.
#'
#' @return The list that `r8_table_calc()` gives: the computed `columns`, with
#'   their `names`, `entry`, the entry of each, and `selections`, the columns
#'   that each `each()` considers, or `NULL` where no entry holds one; with
#'   `types`, the column type of each column's `calc(type = )` by position and
#'   `NULL` for the others, where an entry names one. The core takes the types
#'   with the expressions, and a stated type decides the zone of a column of
#'   date-times (spec: R8/raven#summaries).
#'
#' @keywords internal
#' @noRd
table_calc <- function(
  x,
  entries,
  by,
  summary,
  n_threads,
  fn,
  report = NULL,
  map = FALSE,
  verbosity = 1L
) {
  run <- calc_entries(entries)
  called <- calc_callers(run[["functions"]], report)
  functions <- called[["functions"]]
  caller <- called[["caller"]]
  if (explaining()) {
    signal_explained(
      r8_table_plan(
        x,
        run[["exprs"]],
        by,
        list(
          name = fn,
          label = .r8_watch[["label"]],
          summary = summary,
          threads = threads_of(n_threads),
          names = run[["names"]],
          types = run[["types"]],
          map = map
        )
      ),
      x,
      functions
    )
  }
  # A run whose plan a collector takes traces its stages.
  trace <- watch_trace(fn)
  calc <- function() {
    r8_table_calc(
      x,
      run[["exprs"]],
      by,
      list(
        summary = summary,
        threads = threads_of(n_threads),
        names = run[["names"]],
        types = run[["types"]],
        map = map,
        trace = trace,
        qname = fn
      ),
      functions,
      caller
    )
  }
  res <- if (is.null(functions)) {
    calc()
  } else {
    calc_with_sites(calc(), x, by)
  }
  if (!is.null(trace)) {
    watch_pending(res, functions, trace)
  }
  calc_refused(res, x, by)
  out <- table_result(res, x)
  if (!is.null(run[["types"]])) {
    out[["types"]] <- run[["types"]][out[["entry"]]]
  }
  .Call(.r8_c_inform, verbosity)
  out
} # /R8::table_calc


# %% calc_callers ----
#' The typed functions that calc() values call, and their callers
#'
#' Registers the record that a function from another session carries, where
#' the session lacks its declaration.
#'
#' @param functions List: The typed functions that the expressions call, by
#'   their qualified names, each possibly more than once (`calc_entries()`).
#' @param report Optional function: Of the calls done and their total, which
#'   reports them to the progress hook (`map_progress()`).
#'
#' @return A list of `functions`, each function once, or `NULL` where the
#'   expressions call none; and `caller`, the list of `call`, `settle`, and
#'   `report` that the binding calls them through, or `NULL`.
#'
#' @keywords internal
#' @noRd
calc_callers <- function(functions, report = NULL) {
  if (length(functions) == 0L) {
    return(list(functions = NULL, caller = NULL))
  }
  functions <- functions[!duplicated(names(functions))]
  # A value from another session carries the records of its functions.
  for (qname in names(functions)) {
    record <- attr(functions[[qname]], "r8_record")
    if (is.null(r8_function_ir(qname)) && !is.null(record)) {
      register_records(list(record))
    }
  }
  list(
    functions = functions,
    caller = list(
      call = call_typed_function,
      settle = call_failure,
      report = report
    )
  )
} # /R8::calc_callers


# %% calc_with_sites ----
#' Evaluate a computation whose expressions call typed functions
#'
#' An error of R code that a compiled body calls names the column and the
#' group of its call; the binding holds the jump and continues it.
#'
#' @param expr The call of the binding, evaluated here.
#' @param x The table.
#' @param by Character: The columns whose cells identify a group.
#'
#' @return The value of `expr`; signals `calc_call_failed` for an error of a
#'   call of a typed function.
#'
#' @keywords internal
#' @noRd
calc_with_sites <- function(expr, x, by) {
  withCallingHandlers(
    expr,
    error = function(cnd) {
      site <- r8_call_site()
      if (!is.null(site)) {
        r8_fail(
          "calc_call_failed",
          column = site[["column"]],
          called = site[["function"]],
          table = x,
          by = by,
          row = site[["first_row"]],
          no_rows = FALSE,
          cause_code = cnd[["code"]],
          cause = cnd[["headline"]] %||% conditionMessage(cnd),
          cause_hint = cause_hint(cnd),
          data = list(parent = cnd)
        )
      }
    }
  )
} # /R8::calc_with_sites


# %% calc_refused ----
#' Raise the refusal of a computation over the columns of a table
#'
#' Raises the failure of the progress hook, of an expression without a value
#' in some rows (`expression_no_value`), and of a call of a typed function
#' (`calc_call_failed`), each with the cells of `by` at the row of its group,
#' or over no rows; leaves any other result to `table_result()`.
#'
#' @param res The result of the binding.
#' @param x The table.
#' @param by Character: The columns whose cells identify a group.
#'
#' @return `NULL`, invisibly, where `res` holds none of these refusals.
#'
#' @keywords internal
#' @noRd
calc_refused <- function(res, x, by) {
  if (!inherits(res, "r8_refused")) {
    return(invisible(NULL))
  }
  if (!is.null(res[["hook"]])) {
    hook <- res[["hook"]]
    if (inherits(hook, "condition")) {
      stop(hook)
    }
    r8_fail("progress_hook_failed", cause = hook)
  }
  no_value <- res[["no_value"]]
  if (!is.null(no_value)) {
    r8_fail(
      "expression_no_value",
      column = no_value[["column"]],
      groups = no_value[["groups"]] && length(by) > 0L,
      table = x,
      by = by,
      row = no_value[["first_row"]],
      count = no_value[["count"]],
      cause = no_value[["cause"]]
    )
  }
  if (!is.null(res[["call"]])) {
    call <- res[["call"]]
    failed <- res[["failed"]]
    cnd <- if (inherits(failed, "r8_call_failed")) failed[["condition"]]
    r8_fail(
      "calc_call_failed",
      column = call[["column"]],
      called = call[["function"]],
      table = x,
      by = by,
      row = call[["first_row"]],
      no_rows = isTRUE(call[["no_rows"]]),
      cause_code = cnd[["code"]],
      cause = if (is.null(cnd)) {
        res[["message"]]
      } else {
        cnd[["headline"]] %||% conditionMessage(cnd)
      },
      cause_hint = cause_hint(cnd),
      data = if (!is.null(cnd)) list(parent = cnd)
    )
  }
  invisible(NULL)
} # /R8::calc_refused


# %% cause_hint ----
#' The first suggestion of the condition of a failed call
#'
#' @param cnd A condition, or `NULL`.
#'
#' @return Character or `NULL`: The text of the first suggestion of an R8
#'   condition, such as the member of a parameter's type that admits a missing
#'   code; `NULL` for another condition.
#'
#' @keywords internal
#' @noRd
cause_hint <- function(cnd) {
  s <- if (is.list(cnd[["suggestions"]])) cnd[["suggestions"]]
  text <- if (length(s) > 0L) s[[1L]][["text"]]
  if (is.character(text) && length(text) == 1L && !is.na(text)) text
} # /R8::cause_hint


# %% call_typed_function ----
#' The calls of a typed function for the evaluator of expressions
#'
#' @param f Function: The typed function.
#' @param calls List: The arguments of each call, by parameter name.
#'
#' @return A list of the value of each call, or, at the first call that is an
#'   error, an `r8_call_failed` of its condition, its message, and `at`, its
#'   place.
#'
#' @keywords internal
#' @noRd
call_typed_function <- function(f, calls) {
  out <- vector("list", length(calls))
  i <- 0L
  tryCatch(
    {
      for (i in seq_along(calls)) {
        out[i] <- list(do.call(f, calls[[i]]))
      }
      out
    },
    error = function(cnd) {
      structure(
        list(condition = cnd, message = conditionMessage(cnd), at = i),
        class = "r8_call_failed"
      )
    }
  )
} # /R8::call_typed_function


# %% call_failure ----
#' The condition of a call of a typed function whose compiled body failed
#'
#' The condition that a direct call raises: for an error or a panic of the body,
#' `compiled_abort()`'s; for a result that the return type refuses,
#' `result_abort()`'s; for `R8_UNWIND` without a caught jump, the error of
#' `r8_compiled_returned()`. The body does not run again.
#'
#' @param f Function: The typed function.
#' @param qname Character: Its qualified name.
#' @param kind Character \{"compiled", "result", "unwound"\}: What the body
#'   returned.
#' @param payload For `"compiled"`, a list of the body's `code` and `message`;
#'   for `"result"`, the problems, of class `r8_problems`, or the text of an
#'   error of the check; for `"unwound"`, the error's text.
#'
#' @return An `r8_call_failed` of the condition and its message.
#'
#' @keywords internal
#' @noRd
call_failure <- function(f, qname, kind, payload) {
  cnd <- tryCatch(
    switch(
      kind,
      compiled = compiled_abort(payload[["code"]], payload[["message"]]),
      result = if (is.character(payload)) {
        r8_fail("internal_result", qname = qname, cause = payload)
      } else {
        result_abort(qname, "", payload)
      },
      stop(simpleError(
        payload,
        as.call(c(list(str2lang(qname)), lapply(names(formals(f)), as.name)))
      ))
    ),
    error = identity
  )
  structure(
    list(condition = cnd, message = conditionMessage(cnd)),
    class = "r8_call_failed"
  )
} # /R8::call_failure


# %% table_of ----
#' Check that an object is a value of a table
#'
#' @param x Object.
#' @param arg Character: Its name, for the message.
#'
#' @return `x`, invisibly; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
check_table <- function(x, arg = "x") {
  if (!is_value(x) || !inherits(x, "r8_table")) {
    refuse_argument(arg, x, "r8_table")
  }
  invisible(x)
} # /R8::check_table


# %% [.r8_table ----
#' @export
`[.r8_table` <- function(x, i, j, ..., drop = FALSE) {
  if (!is_value(x)) {
    r8_fail("value_without_identity", received = x)
  }
  if (!isFALSE(drop) || ...length() > 0L) {
    r8_fail("drop_of_table")
  }
  env <- parent.frame()
  n <- nargs() - !missing(drop)
  if (n <= 2L) {
    if (missing(i)) {
      return(x)
    }
    cols <- index_value(i, x, substitute(i), env, "x[c(%s)]")
    if (inherits(cols, "r8_rule")) {
      r8_fail(
        "rule_after_comma",
        received = cols
      )
    }
    # A selection of columns gathers no rows; the message names the rules that
    # the result leaves.
    out <- table_result(r8_table_get(x, NULL, cols, 1L, c(NA, "i")), x)
    .Call(.r8_c_inform, 1L)
    return(out)
  }
  rows <- if (!missing(i)) {
    row_index(x, index_value(i, x, substitute(i), env, "rule"), substitute(i))
  }
  cols <- if (!missing(j)) {
    index_value(j, x, substitute(j), env, "x[, c(%s)]")
  }
  out <- table_result(
    r8_table_get(x, rows, cols, threads_of(NULL), c("i", "j")),
    x
  )
  .Call(.r8_c_inform, 1L)
  out
} # /R8::[.r8_table


# %% index_value ----
#' The value of an index
#'
#' An index is R's: a name in it is a variable. Where R has none of a name that is
#' a column, the error gives the form that reads the column. A name in a `rule()` is
#' no variable.
#'
#' @param value The index, not yet evaluated.
#' @param x The table.
#' @param e Language object: The index as written.
#' @param env Environment: The caller's.
#' @param form Character: `"rule"` for an index of rows; otherwise the form of an
#'   index of columns, with `%s` for their names.
#'
#' @return The value.
#'
#' @keywords internal
#' @noRd
index_value <- function(value, x, e, env, form) {
  # The handler words an error only for a variable of `e` that is a column of
  # `x`, outside a rule(); an index without one is evaluated as it is.
  if (is.call(e) && is_rule_fn(e[[1L]], "rule")) {
    return(value)
  }
  vars <- all.vars(e)
  if (length(vars) == 0L || !any(vars %in% base::names(x))) {
    return(value)
  }
  tryCatch(
    value,
    error = function(cond) {
      if (inherits(cond, "r8_error")) {
        stop(cond)
      }
      names <- index_names(e)
      names <- names[names %in% base::names(x)]
      lost <- names[!vapply(names, exists, NA, envir = env)]
      if (length(lost) == 0L) {
        stop(cond)
      }
      text <- paste(deparse(e, width.cutoff = 60L), collapse = " ")
      r8_fail(
        "index_reads_column",
        name = lost[[1L]],
        rule = if (identical(form, "rule")) paste0("rule(", text, ")"),
        by_name = if (!identical(form, "rule")) {
          sprintf(form, paste0("\"", lost, "\"", collapse = ", "))
        },
        received = e
      )
    }
  )
} # /R8::index_value


# %% columns_hint ----
#' Raise the error of a name that is a column, in the argument of a parameter
#' that names columns
#'
#' Called by R8's C routines from a calling handler of an error raised while they
#' force the argument of a parameter declared with `columns_of`, whose expression
#' holds a name that is a column of the table (`naming_value()` in
#' `r/src/view.c`): where that name is no variable where the argument is
#' evaluated, raises `index_reads_column` with the names as strings; otherwise
#' returns, and R raises its own error.
#'
#' @param cond The condition raised.
#' @param e Language object: The argument as written.
#' @param x The table whose columns the argument names.
#' @param env Environment: Where the argument is evaluated.
#' @param arg Character: The parameter.
#'
#' @return `NULL`, invisibly, where the error is R's; otherwise does not return.
#'
#' @keywords internal
#' @noRd
columns_hint <- function(cond, e, x, env, arg) {
  if (inherits(cond, "r8_error")) {
    return(invisible(NULL))
  }
  names <- index_names(e)
  names <- names[names %in% base::names(x)]
  lost <- names[!vapply(names, exists, NA, envir = env)]
  if (length(lost) == 0L) {
    return(invisible(NULL))
  }
  r8_fail(
    "index_reads_column",
    name = lost[[1L]],
    by_name = sprintf("c(%s)", paste0("\"", lost, "\"", collapse = ", ")),
    received = e
  )
} # /R8::columns_hint


# %% index_names ----
#' The variables of an index, without the names in its rules
#'
#' @param e Language object.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
index_names <- function(e) {
  if (!is.call(e)) {
    return(all.vars(e))
  }
  if (is_rule_fn(e[[1L]], "rule")) {
    return(character())
  }
  unique(unlist(lapply(as.list(e), index_names)))
} # /R8::index_names


# %% row_index ----
#' The rows that an index asks for
#'
#' @param x The table.
#' @param i The index's value.
#' @param e Language object: The index as written.
#'
#' @return Positions, a logical vector, or a list of one rule.
#'
#' @keywords internal
#' @noRd
row_index <- function(x, i, e) {
  if (inherits(i, "r8_rule")) {
    return(list(i))
  }
  if (is.logical(i) && length(i) == nrow(x) && anyNA(i)) {
    k <- sum(is.na(i))
    r8_fail(
      "condition_missing",
      rows = k,
      condition = paste(deparse(e, width.cutoff = 60L), collapse = " "),
      received = i
    )
  }
  i
} # /R8::row_index


# %% r8filter ----
#' Choose rows and columns of a table
#'
#' `r8filter()` gives the rows of a table, a value of a [new_table_type()], where a [rule()] is true,
#' and `r8select()` gives columns. Neither changes `x`, and `r8select()` copies no
#' column. `x[rule, ]` and `x[rule, columns]` are the same.
#'
#' A rule is a value: one rule filters every table that has the columns it names.
#' `!`, `&`, and `|` make a rule of others.
#'
#' A bare name in a rule is a column, and `val()` is the value of an R expression
#' ([val()]). The rule is checked against the columns and their types before a row is
#' read.
#'
#' @section Methods of r8select():
#' `r8select()` is a generic of R8 that dispatches on `x` and `columns`, with a
#' method for [Raven], which applies to every table: `r8select(<table>,
#' <character>)` gives the columns named, in that order, and `r8select(<table>,
#' <each>)` the columns that the [each()] selects, in selection order, which
#' `r8dry_run()` states without a value built. A selection outside a grouped
#' call leaves no key out.
#'
#' @section Missing cells:
#' A row is kept where the rule is true. Where a cell is missing or `NaN`, a
#' comparison is missing, and the row is left out, by the rule and by its negation;
#' `is.na()` tests for such a cell. `FALSE && NA` is false and `TRUE || NA` true, as in
#' R.
#'
#' @section Whole columns:
#' `mean(x)`, `sum(x)`, `min(x)`, and `max(x)` read the whole column `x`, and are
#' missing where one of its cells is. `pmin(a, b)` and `pmax(a, b)` are the least and
#' the greatest cell of the row.
#'
#' @section Errors:
#' A division by zero, `sqrt()` of a negative number, and `log()` of a number that is
#' not positive are errors, unless another part decides the row: `x > 0 && log(x) > 1`
#' is false where `x` is 0.
#'
#' @param x A value of a table.
#' @param rule A [rule()] without `when`. Its `id` and `message` are not read.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param n_threads Optional Integer [1, Inf): The threads that the work in Rust may
#'   use; `NULL` takes the setting `n_threads` ([r8setting()]), the option
#'   `r8.n_threads` or the built-in count. A result is the same for any number
#'   of threads.
#' @param columns Character, or an [each()]: The columns, by name, each once,
#'   or the columns that an `each()` selects; `x[, j]` takes positions.
#' @param verbosity Integer [0, Inf): 0 writes no message and signals none, and 1
#'   the message of the rules of `x` that the result leaves (`rules_dropped`).
#'
#' @return A value of the type of `x`. `r8select()` without a column that the type
#'   requires gives a [Raven], which keeps the declared types of the columns it
#'   keeps and the rules of the type whose columns remain.
#'
#' @section Rules:
#' The result keeps the rules of `x` whose columns it keeps. A rule that reads a
#' column that the result lacks is dropped, and one message names each such rule
#' and the columns it reads (`rules_dropped`, of the condition class `r8_rules`);
#' `x[, j]` and `x[j]` write the same message. A filter and a sort keep every
#' rule, since each row they keep satisfies it.
#'
#' @examples
#' r <- r8to_raven(iris)
#' wide <- rule(Petal.Width > mean(Petal.Width))
#' r8filter(r, wide)
#' r8filter(r, wide & rule(Species == "versicolor"))
#' r8select(r, c("Species", "Petal.Width"))
#' r8select(r, each(starts_with = "Petal"))
#' r[!wide, c("Species", "Petal.Width")]
#'
#' @export
r8filter <- function(x, rule, ..., n_threads = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_table(x)
  rule <- index_value(rule, x, substitute(rule), parent.frame(), "rule")
  if (!inherits(rule, "r8_rule")) {
    refuse_argument("rule", rule, "rule")
  }
  if (dry_running()) {
    # The rule is compiled against the columns; its rows need the cells.
    dry_run_types(
      x,
      list(rule = list(expr = unclass(rule)[["invariant"]])),
      character(),
      FALSE
    )
    dry_run_stop(
      dry_run_columns(names(x), type = r8_table_columns(x)[["type"]]),
      NULL
    )
  }
  table_result(
    r8_table_get(x, list(rule), NULL, threads_of(n_threads), c("rule", NA)),
    x
  )
} # /R8::r8filter


# %% r8select ----
# R8 declares the generic when it loads (`declare_selections()`).

#' @rdname r8filter
#' @export
r8select <- NULL


# %% select_names ----
#' The columns of a table, by name
#'
#' The method of `r8select()` for a table and a character vector, a typed
#' function of R8 whose body is in Rust (`OWN_FUNCTIONS`).
#'
#' @keywords internal
#' @noRd
select_names <- function(
  x = arg(type_dyn(Table), description = "An R8 table."),
  columns = arg(
    type_vec(type_character(), unique = TRUE),
    description = "The columns, by name, each once.",
    columns_of = "x"
  ),
  verbosity = arg(
    type_integer(min = 0L, whole_doubles = TRUE),
    1L,
    description = "0 writes no message; 1 the rules that the result leaves."
  )
) {
  rust()
} # /R8::select_names


# %% OWN_FUNCTIONS ----
# R8's own typed functions, which `.onLoad` declares from their functions in
# R8's namespace (`declare_own()`): by the function's name in R8's namespace,
# its name in the IR, its description, and its return type, an expression
# evaluated at load. A function whose body is `rust()` has its body in Rust.
# `dry_run` and `explain` are the bodies of its companions (`companion()`),
# which r8dry_run() and r8explain() call in place of the function; `rust()`
# names the body of its row in Rust (`Own` in `r/src/rust/src/exports.rs`).
OWN_FUNCTIONS <- list(
  select_names = list(
    name = "select_names",
    description = "The columns of a table, by name.",
    return_type = quote(type_dyn(Table))
  ),
  drop_names = list(
    name = "drop_names",
    description = "A table without the columns named.",
    return_type = quote(type_dyn(Table))
  ),
  r8join = list(
    name = "join",
    description = "The rows of two tables whose keys are equal, paired.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(dry_run_join(table_result(
      r8_table_join_dry_run(
        x,
        y,
        by,
        by_y,
        how,
        relationship,
        must_match,
        suffix_y,
        threads_of(n_threads)
      ),
      x
    ))),
    explain = quote(signal_explained(
      r8_table_join_plan(
        x,
        y,
        by,
        by_y,
        how,
        relationship,
        must_match,
        suffix_y,
        threads_of(n_threads)
      ),
      x
    ))
  ),
  r8unpivot = list(
    name = "unpivot",
    description = "The columns of a table stacked into one column, beside a column of their names.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(rust()),
    explain = quote(rust())
  ),
  r8pivot = list(
    name = "pivot",
    description = "The values of a column spread across new columns, one row for each group of the id columns.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(dry_run_pivot(table_result(
      r8_table_pivot_dry_run(
        x,
        pivot_call(
          names_from,
          values_from,
          aggregates,
          by,
          fill,
          separator,
          n_threads
        )
      ),
      x
    ))),
    explain = quote(signal_explained(
      r8_table_pivot_plan(
        x,
        pivot_call(
          names_from,
          values_from,
          aggregates,
          by,
          fill,
          separator,
          n_threads
        )
      ),
      x
    ))
  )
)


# %% .r8_companions ----
# The companions of R8's typed functions, by the function's name in R8's
# namespace: `fn`, the function; `dry_run` and `explain`, its companions, or
# `NULL`. `declare_own()` fills it at load.
.r8_companions <- new.env(parent = emptyenv())


# %% declare_own ----
#' Declare R8's own typed functions
#'
#' Replaces each function of `OWN_FUNCTIONS` in R8's namespace with the typed
#' function that [new_function()] declares of it, registers the bodies in Rust
#' of those whose body is `rust()` (`r8_register_own()`), which refuses a body
#' whose parameters differ from its function's, and keeps the companions of
#' each in `.r8_companions`.
#'
#' @param ns Environment: R8's namespace, before it is locked.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
declare_own <- function(ns) {
  declared <- character()
  for (export in names(OWN_FUNCTIONS)) {
    row <- OWN_FUNCTIONS[[export]]
    f <- new_function(
      row[["name"]],
      get(export, envir = ns),
      return_type = eval(row[["return_type"]], ns),
      description = row[["description"]]
    )
    assign(export, f, envir = ns)
    if (!is.null(row[["dry_run"]]) || !is.null(row[["explain"]])) {
      .r8_companions[[export]] <- list(
        fn = f,
        dry_run = if (!is.null(row[["dry_run"]])) {
          companion(f, row[["dry_run"]], "dry_run")
        },
        explain = if (!is.null(row[["explain"]])) {
          companion(f, row[["explain"]], "explain")
        }
      )
    }
    if (identical(attr(f, "r8_body"), "rust")) {
      declared <- c(declared, attr(f, "r8_function"))
    }
  }
  r8_register_own(declared)
  invisible(NULL)
} # /R8::declare_own


# %% companion ----
#' The companion of a typed function
#'
#' The closure of the formals of `f`, its refusal of the entries of `...`, its
#' check of the arguments, and `body` in place of the body of `f`. r8dry_run()
#' and r8explain() call a function's companion in place of the function, so
#' that the call's checks run and the function's body holds no test of a dry
#' run, an explanation, or a benchmark. For a function whose body is in Rust,
#' the companion calls the C routine `companion` in place of `native`: it
#' checks the arguments as `native` does and calls the body of the function's
#' row in Rust that `which` names.
#'
#' @param f An `r8_function` whose body is R code with a check of its
#'   arguments, or in Rust.
#' @param body Call: The companion's body, over the parameters of `f`; `rust()`
#'   for a function whose body is in Rust.
#' @param which Character \{"dry_run", "explain"\}: The companion.
#'
#' @return Function.
#'
#' @keywords internal
#' @noRd
companion <- function(f, body, which) {
  in_rust <- identical(attr(f, "r8_body"), "rust")
  if (in_rust != identical(body, quote(rust()))) {
    stop("a companion's body is rust() where its function's body is in Rust")
  }
  is_routine <- function(e, routine) {
    is.call(e) &&
      identical(e[[1L]], quote(.Call)) &&
      is.call(e[[2L]]) &&
      identical(e[[2L]][[3L]], as.name(routine))
  }
  # The body of `f` is `{ check; body }`, or the call of the routine `native`,
  # under the refusal of `...` where `f` has one (`make_function()`).
  replaced <- function(e) {
    if (in_rust && is_routine(e, ".r8_c_native")) {
      e[[2L]][[3L]] <- as.name(".r8_c_companion")
      e[[5L]] <- which
      return(e)
    }
    if (!in_rust && is_routine(e[[2L]], ".r8_c_check")) {
      e[[3L]] <- body
      return(e)
    }
    e[[length(e)]] <- replaced(e[[length(e)]])
    e
  }
  as.function(
    c(formals(f), replaced(base::body(f))),
    envir = environment(f)
  )
} # /R8::companion


# %% companion_of ----
#' The companion of a function, for r8dry_run() and r8explain()
#'
#' @param fn Function: The function called.
#' @param which Character \{"dry_run", "explain"\}: The companion.
#'
#' @return The companion, or `NULL` for a function without one.
#'
#' @keywords internal
#' @noRd
companion_of <- function(fn, which) {
  for (name in names(.r8_companions)) {
    entry <- .r8_companions[[name]]
    if (identical(entry[["fn"]], fn)) {
      return(entry[[which]])
    }
  }
  NULL
} # /R8::companion_of


# %% [<-.r8_table ----
#' @export
`[<-.r8_table` <- function(x, i, j, ..., value) {
  if (nargs() > 3L) {
    r8_fail("cells_set_of_table")
  }
  NextMethod()
} # /R8::[<-.r8_table


# %% dim.r8_table ----
#' @export
dim.r8_table <- function(x) {
  # A plain integer vector, as ggplot2 requires. A table of no columns holds its
  # rows in compact row names.
  n <- length(x)
  c(if (n == 0L) .row_names_info(x, 2L) else length(.subset2(x, 1L)), n)
} # /R8::dim.r8_table


# %% dimnames.r8_table ----
#' @export
dimnames.r8_table <- function(x) {
  list(NULL, names(x))
} # /R8::dimnames.r8_table


# %% as.data.frame.r8_table ----
#' @export
as.data.frame.r8_table <- function(x, row.names = NULL, optional = FALSE, ...) {
  out <- as.list(x)
  attributes(out) <- list(
    names = names(out),
    class = "data.frame",
    row.names = .set_row_names(nrow(x))
  )
  if (!is.null(row.names)) {
    attr(out, "row.names") <- row.names
  }
  out
} # /R8::as.data.frame.r8_table


# %% r8to_data_frame ----
#' A table as a data frame
#'
#' The columns of a table, a value of a [new_table_type()], as a data frame. By
#' default the data frame shares the table's vectors: each column is a view of the
#' table's, an ALTREP vector over the same memory, which data.table's `setDT()`
#' copies before it changes a column. `as.data.frame()` of a table, which
#' `lm()` and other functions of R call, is the same.
#'
#' With `copy = TRUE`, each column is a vector of its own, copied from the table's.
#' Base R's loops over elements, such as those of `is.na()` and of comparisons in
#' `model.frame()`, read a view one element at a time and a vector of its own
#' directly: `lm()` of 10^6 rows on a copy of its columns takes about a sixth less
#' time, the copy included. A copy takes the memory of the columns it holds, so a
#' fit selects its columns first.
#'
#' @param x A value of a table.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param copy Logical: Whether each column is a copy of the table's vector rather
#'   than a view of it.
#'
#' @return A data frame.
#'
#' @examples
#' r8to_data_frame(Raven(a = 1:3))
#' r <- Raven(y = c(1.2, 2.3, 2.9, 4.1), x = c(1, 2, 3, 4), z = c("a", "b", "a", "b"))
#' lm(y ~ x, data = r8to_data_frame(r8select(r, c("y", "x")), copy = TRUE))
#'
#' @export
r8to_data_frame <- function(x, ..., copy = FALSE) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_table(x)
  check_flag(copy, "copy")
  if (!copy) {
    return(as.data.frame(x))
  }
  out <- table_result(r8_table_copy(x), x)
  attributes(out) <- list(
    names = names(x),
    class = "data.frame",
    row.names = .set_row_names(nrow(x))
  )
  out
} # /R8::r8to_data_frame


# %% head.r8_table ----
#' @exportS3Method utils::head
head.r8_table <- function(x, n = 6L, ...) {
  rows <- nrow(x)
  k <- if (n < 0L) max(rows + n, 0L) else min(n, rows)
  x[seq_len(k), ]
} # /R8::head.r8_table


# %% tail.r8_table ----
#' @exportS3Method utils::tail
tail.r8_table <- function(x, n = 6L, ...) {
  rows <- nrow(x)
  k <- if (n < 0L) max(rows + n, 0L) else min(n, rows)
  x[seq.int(to = rows, length.out = k), ]
} # /R8::tail.r8_table


# %% rbind.r8_table ----
#' @export
rbind.r8_table <- function(..., deparse.level = 1) {
  xs <- unname(list(...))
  xs <- xs[!vapply(xs, is.null, NA)]
  for (x in xs) {
    if (!is_value(x) || !inherits(x, "r8_table")) {
      r8_fail("rbind_of_table")
    }
  }
  if (length(xs) == 1L) {
    return(xs[[1L]])
  }
  table_result(r8_table_bind(xs), xs[[1L]])
} # /R8::rbind.r8_table


# %% base functions ----
# The functions of R that read a data frame read the columns of a table as one.

#' @export
as.matrix.r8_table <- function(x, ...) as.matrix(as.data.frame(x), ...)

#' @export
t.r8_table <- function(x) t(as.matrix(x))

#' @export
is.na.r8_table <- function(x) is.na(as.data.frame(x))

#' @export
summary.r8_table <- function(object, ...) summary(as.data.frame(object), ...)

#' @export
duplicated.r8_table <- function(x, incomparables = FALSE, ...) {
  duplicated(as.data.frame(x), incomparables = incomparables, ...)
}

#' @export
anyDuplicated.r8_table <- function(x, incomparables = FALSE, ...) {
  anyDuplicated(as.data.frame(x), incomparables = incomparables, ...)
}

#' @exportS3Method stats::model.frame
model.frame.r8_table <- function(formula, ...) {
  stats::model.frame(as.data.frame(formula), ...)
}

# Those that give rows give rows of a table.

#' @export
unique.r8_table <- function(x, incomparables = FALSE, ...) {
  x[!duplicated(x, incomparables = incomparables, ...), ]
}

#' @export
split.r8_table <- function(x, f, drop = FALSE, ...) {
  split.data.frame(x, f, drop = drop, ...)
}

#' @exportS3Method stats::na.omit
na.omit.r8_table <- function(object, ...) {
  x <- as.data.frame(object)
  object[if (length(x) > 0L) stats::complete.cases(x) else logical(), ]
}

# Those that change columns have a function of R8.

#' @export
cbind.r8_table <- function(..., deparse.level = 1) {
  r8_fail("cbind_of_table")
}

#' @export
transform.r8_table <- function(`_data`, ...) {
  r8_fail("transform_of_table")
}

#' @export
within.r8_table <- function(data, expr, ...) {
  r8_fail("transform_of_table")
}

#' @export
sort.r8_table <- function(x, decreasing = FALSE, ...) {
  r8_fail("sort_of_table")
}

#' @export
xtfrm.r8_table <- function(x) {
  r8_fail("sort_of_table")
}

#' @exportS3Method stats::aggregate
aggregate.r8_table <- function(x, ...) {
  r8_fail("aggregate_of_table")
}

#' @export
subset.r8_table <- function(x, ...) {
  r8_fail("subset_of_table")
}


# %% r8set ----
#' Change the columns of a table
#'
#' `r8set()` gives a table, a value of a [new_table_type()], with columns added or replaced,
#' `r8drop()` without columns, and `r8rename()` with columns under other names. Each
#' gives a new value, which shares the columns it keeps, and leaves `x` as it is.
#'
#' @section Methods of r8drop():
#' `r8drop()` is a generic of R8 that dispatches on `x` and `columns`, with a
#' method for [Raven], which applies to every table: `r8drop(<table>,
#' <character>)` leaves out the columns named, and `r8drop(<table>, <each>)` the
#' columns that the [each()] selects, which `r8dry_run()` states. A selection
#' outside a grouped call leaves no key out.
#'
#' @section Types of the columns:
#' A column that `r8set()` adds or replaces takes the type of its vector, as
#' `r8to_raven()` gives it, and a computed column the type of its [calc()]:
#' `r8set()` changes a column's type, which a write `x$a <- value` keeps. A
#' column of `type_factor_open()` or `type_posixct_open()` that `r8set()`
#' replaces takes the factor of its levels, or the date-time of its zone. A
#' declared column that is replaced, and a column that takes its name, is
#' checked against its declaration, with the rules that read it. A table
#' without a column that its type requires is a [Raven], with the units and
#' descriptions of the declaration.
#'
#' @section Computed columns:
#' An entry of `values` that is a [calc()] is computed in Rust over the rows of
#' `x` as given, before any column changes. An aggregate in it is over all rows,
#' or, with `by`, over the rows of each row's group: `r8set(x, calcs(n_ward =
#' n()), by = "ward")` writes the size of each row's ward into the row. An entry
#' with [each()] gives one column for each selected column, named as the
#' section Names of [calc()] states: `r8set(x, calcs(log(each(xs))))` adds
#' `alpha_log` and `beta_log`, and `r8set(x, list(calc(log(each(xs)), names =
#' xs)))` replaces `alpha` and `beta`.
#'
#' @section Units and descriptions:
#' A column that is added or replaced from a vector has none; one computed by
#' [calc()] has the unit that the expression infers, and no description. A renamed
#' column keeps its own.
#'
#' @section Rules:
#' A column that `r8set()` adds or replaces is checked with the rules that read
#' it: its type's and the table's own ([r8set_rules()]), against the columns of
#' their new types. `r8drop()` and `r8rename()` keep the table's own rules that
#' read only the columns that the result holds under their names.
#'
#' @param x A value of a table.
#' @param values List: The values of the columns, each a vector with one element
#'   for each row, named by its column, or a [calc()], named as the section Names
#'   of [calc()] states; [calcs()] gives a list of `calc()` values, and
#'   `as.list(y)` the columns of another table `y`.
#' @param columns Character, or an [each()]: The columns to leave out, by name,
#'   each once, or the columns that an `each()` selects.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param by Optional Character: The key columns whose groups the aggregates of
#'   [calc()] entries are over, by name.
#' @param n_threads Optional Integer [1, Inf): The threads that the work in Rust may
#'   use; `NULL` takes the setting `n_threads` ([r8setting()]), the option
#'   `r8.n_threads` or the built-in count. A result is the same for any number
#'   of threads.
#' @param reorder_levels Logical: If TRUE, a factor whose levels are its
#'   type's levels in another order is re-coded to the declared order, which a
#'   message states (`levels_reordered`); otherwise it is refused
#'   (`levels_order`).
#' @param round_to_microsecond Logical: If TRUE, a date-time below the
#'   microsecond is rounded to the nearest microsecond, a tie to the even
#'   count, which a message states (`datetime_rounded`); otherwise it is
#'   refused (`not_microsecond`).
#' @param verbosity Integer [0, Inf): 0 writes no message and signals none, 1
#'   the summary of the changes that the call makes to the values given,
#'   grouped by kind, the rules that the result of `r8drop()` leaves
#'   (`rules_dropped`), and the calls of typed functions whose body is R code
#'   (`calls_in_host`), and 2 and above a line for each change.
#' @param from Character: The columns, by name, each once.
#' @param to Character: The new names, one for each column of `from`.
#'
#' @return A value of the type of `x`, or a [Raven].
#'
#' @examples
#' r <- Raven(weight = c(60, 82), height = c(1.62, 1.80))
#' r <- r8set(r, list(bmi = r$weight / r$height^2))
#' r <- r8set(r, calcs(bmi2 = weight / height^2))
#' r <- r8rename(r, "weight", "mass")
#' r8drop(r, "height")
#'
#' @export
r8set <- function(
  x,
  values,
  ...,
  by = NULL,
  n_threads = NULL,
  reorder_levels = FALSE,
  round_to_microsecond = FALSE,
  verbosity = 1L
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (watch_enter()) {
    on.exit(watch_leave(), add = TRUE)
  }
  check_table(x)
  mode <- .Call(
    .r8_c_enter,
    verbosity,
    FALSE, # explicit
    reorder_levels,
    round_to_microsecond,
    FALSE, # remove_attributes
    FALSE, # drop_members
    FALSE # sort_names
  )
  on.exit(.Call(.r8_c_leave, mode), add = TRUE)
  tags <- names(values) %||% rep("", length(values))
  if (
    !is.list(values) ||
      is.object(values) ||
      length(tags) != length(values) ||
      anyNA(tags)
  ) {
    refuse_argument("values", values, "values")
  }
  attributes(values) <- list(names = tags)
  forms <- r8_value_forms(values)
  absent <- forms == 2L
  if (any(absent)) {
    i <- which(absent)[[1L]]
    r8_fail(
      "column_null",
      name = if (nzchar(tags[[i]])) tags[[i]] else as.character(i),
      received = NULL
    )
  }
  computed <- forms == 1L
  unnamed <- which(!computed & !nzchar(tags))
  if (length(unnamed) > 0L) {
    r8_fail("values_unnamed", i = unnamed[[1L]])
  }
  # The names of the vectors, before a run; with the computed columns', after.
  check_values_distinct(tags[!computed])
  if (length(values) == 0L) {
    if (explaining()) {
      table_calc(x, list(), character(), FALSE, n_threads, "R8::set")
    }
    if (dry_running()) {
      dry_run_table(x, names(x), nrow(x))
    }
    return(x)
  }
  by <- if (is.null(by)) {
    character()
  } else {
    key_columns(
      x,
      by,
      substitute(by),
      parent.frame(),
      "by",
      substitute(x)
    )
  }
  if (length(by) > 0L && !any(computed)) {
    r8_fail("by_without_aggregate", received = by)
  }
  if (dry_running()) {
    dry_run_set(x, values, computed, by)
  }
  if (explaining() && !any(computed)) {
    # A table of R's vectors alone: the plan of its checks and its assembly.
    table_calc(x, list(), by, FALSE, n_threads, "R8::set")
  }
  keys <- tags
  columns <- values
  units <- NULL
  finite <- NULL
  types <- NULL
  if (any(computed)) {
    res <- table_calc(
      x,
      values[computed],
      by,
      FALSE,
      n_threads,
      "R8::set",
      verbosity = verbosity
    )
    # Each entry's columns, in the order of the entries: a vector gives one,
    # and a calc() the columns of its expansion.
    size <- rep(1L, length(values))
    size[computed] <- tabulate(res[["entry"]], nbins = sum(computed))
    is_calc <- rep(computed, size)
    keys <- character(length(is_calc))
    keys[!is_calc] <- tags[!computed]
    keys[is_calc] <- res[["names"]]
    columns <- vector("list", length(is_calc))
    columns[!is_calc] <- values[!computed]
    columns[is_calc] <- res[["columns"]]
    names(columns) <- keys
    units <- stats::setNames(res[["units"]], res[["names"]])
    finite <- logical(length(keys))
    finite[is_calc] <- res[["finite"]]
    if (!is.null(res[["types"]])) {
      types <- vector("list", length(keys))
      types[is_calc] <- res[["types"]]
    }
  }
  if (any(computed)) {
    check_values_distinct(keys)
  }
  res <- r8_table_set(x, keys, unname(columns), finite, types)
  if (!is_value(res)) {
    if (inherits(res, "r8_problems")) {
      construct_error(
        res,
        value_type(x),
        "",
        inputs = columns,
        assign_op = "r8set",
        flags = if (any(computed)) "calc",
        column = if (length(keys) == 1L) keys,
        column_of = value_type(x)
      )
    }
    refuse_fields(x, keys, columns, res)
  }
  .Call(.r8_c_inform, verbosity)
  if (!is.null(units)) {
    res <- with_units(res, units)
  }
  watch_finish("completed")
  res
} # /R8::r8set


# %% check_values_distinct ----
#' Refuse a name that two columns of r8set() take
#'
#' @param keys Character: The names.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
check_values_distinct <- function(keys) {
  at <- anyDuplicated(keys)
  if (at > 0L) {
    r8_fail(
      "name_repeated",
      argument = "values",
      name = keys[[at]],
      received = keys[[at]]
    )
  }
  invisible(NULL)
} # /R8::check_values_distinct


# %% r8set_rules ----
#' Set the rules of a raven
#'
#' Gives the raven `x` with exactly the rules `rules` as its own, in place of
#' those it has: `list()` gives a raven without rules. Each rule is over one row
#' and reads the columns by name, as their types hold them; every row of `x` is
#' checked against every rule before the value is made. The result shares the
#' columns of `x`, with their types and facts, and checks each later write
#' (`x$a <- value`, [r8set()]) against the rules that read the column. A rule
#' that reads whole columns, such as `mean(x)`, is refused (`rule_aggregate`),
#' and so is a rule that reads a column that `x` lacks.
#'
#' @param x A [Raven]; `r8to_raven()` gives one of a data frame or of a value
#'   of a table type.
#' @param rules List of [rule()]: The rules, such as `list(rule(lo <= hi))`; a
#'   name in the list is the rule's ID.
#'
#' @return A [Raven].
#'
#' @examples
#' bp <- r8to_raven(data.frame(sbp = c(120, 135), dbp = c(80, 85)))
#' bp <- r8set_rules(bp, list(PRESSURES = rule(dbp < sbp)))
#' try(bp$dbp <- c(80, 140))
#' try(r8set_rules(bp, list(rule(sbp > mean(sbp)))))
#' bp <- r8set_rules(bp, list())
#' bp$dbp <- c(80, 140)
#'
#' @export
r8set_rules <- function(x, rules) {
  if (!is_value(x) || !inherits(x, "r8_table")) {
    refuse_argument("x", x, "raven")
  }
  rules <- as_rules(rules)
  table_result(r8_table_set_rules(x, rules), x)
} # /R8::r8set_rules


# %% r8rules ----
#' The rules of a table
#'
#' Gives the rules that every row of the table `x` satisfies, in order: for a
#' value of a table type ([new_table_type()]), the rules of its type; for a
#' [Raven], its own rules. A raven made from `x` with [r8to_raven()] holds the
#' same rules in the same order, so `r8rules(r8to_raven(x))` is `r8rules(x)`.
#'
#' @param x A value of a table.
#'
#' @return List of [rule()]: The rules, named by their IDs, `""` for a rule
#'   without one, and unnamed where no rule has an ID; `list()` for a table
#'   without rules. [r8set_rules()] takes the list.
#'
#' @examples
#' bp <- r8to_raven(
#'   data.frame(sbp = c(120, 135), dbp = c(80, 85)),
#'   rules = list(PRESSURES = rule(dbp < sbp))
#' )
#' r8rules(bp)
#' bp <- r8set_rules(bp, c(r8rules(bp), list(rule(sbp < 300))))
#' names(r8rules(bp))
#'
#' @export
r8rules <- function(x) {
  check_table(x)
  table_result(r8_table_rules(x), x)
} # /R8::r8rules


# %% sync_math ----
#' Set the math library of the session from the option `r8.math`
#'
#' R8 reads the option when it loads and when a function of tables or a check
#' runs; the binding refuses another library than `"platform"` and `"portable"`.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
sync_math <- function() {
  library <- getOption("r8.math")
  if (
    !is.null(library) &&
      !identical(library, "platform") &&
      !identical(library, "portable")
  ) {
    library <- math_option()
  }
  invisible(r8_set_math(library %||% "platform"))
} # /R8::sync_math


# %% math_option ----
#' The option `r8.math`, checked against its declared type
#'
#' @return Character: The option's value; another value is refused as an
#'   option (`option_value()`).
#'
#' @keywords internal
#' @noRd
math_option <- function() {
  option_value("r8.math", "math")
} # /R8::math_option


# %% threads_of ----
#' The threads of a call
#'
#' @param n_threads Optional Integer: The argument `n_threads`.
#'
#' @return Integer: The threads, from the argument, or the setting `n_threads`,
#'   the option `r8.n_threads` or the built-in count, after the library of R8's
#'   expressions is set from the option `r8.math` (`r8_threads()`); signals the
#'   refusal of an option or of the argument outside its type.
#'
#' @keywords internal
#' @noRd
threads_of <- function(n_threads) {
  n <- r8_threads(n_threads)
  if (is.object(n)) {
    table_result(n, NULL)
  }
  n
} # /R8::threads_of


# %% with_units ----
#' A table with the units of computed columns
#'
#' @param x A value of a table.
#' @param units Named character: The unit of each computed column, `NA` for
#'   none.
#'
#' @return `x`, with the units of its extra columns that `units` names.
#'
#' @keywords internal
#' @noRd
with_units <- function(x, units) {
  units <- units[!is.na(units)]
  if (length(units) == 0L) {
    return(x)
  }
  about <- r8_table_columns(x)
  extra <- about[["name"]][!about[["declared"]]]
  units <- units[names(units) %in% extra]
  if (length(units) == 0L) {
    return(x)
  }
  r8annotate(x, unit = units)
} # /R8::with_units


# %% key_columns ----
#' The names of the key columns of a table
#'
#' @param x A value of a table.
#' @param by Character: The keys, by name.
#' @param e The unevaluated argument.
#' @param env Environment: Where the function is called.
#' @param arg,of As `table_columns_arg()` takes them.
#'
#' @return Character: The names, each once.
#'
#' @keywords internal
#' @noRd
key_columns <- function(
  x,
  by,
  e,
  env,
  arg = "by",
  of = quote(x)
) {
  by <- table_columns_arg(x, by, e, env, arg, of)
  if (anyNA(by) || anyDuplicated(by) > 0L) {
    by <- argument_value(by, arg, "distinct_strings")
  }
  by
} # /R8::key_columns


# %% r8summarize ----
#' Summarize the groups of a table's rows
#'
#' `r8summarize()` gives one row for each group of the rows of `x` by the key
#' columns `by`, or one row for the table without them: the keys, then the
#' columns of each entry of `aggregates` for the group. Each entry is a [calc()]
#' that reads the cells of its columns within aggregates, evaluated in Rust (see
#' the section Aggregates of [calc()]), alone or in an expression, such as
#' `sum(w * x) / sum(w)`; [calcs()] gives the list. An entry with [each()] gives
#' one column for each selected column, and the entries are named as the section
#' Names of [calc()] states: `calcs(n = n(), mean(each(xs)))` gives `n`,
#' `alpha_mean`, and `beta_mean`.
#'
#' @section Groups:
#' A group is one combination of the values of the keys that a row has. Groups are
#' in the order of [r8sort()] of the keys: ascending, missing last, strings by code
#' point, and factors by level. A missing key is one group; a level of a factor
#' without a row has no group. The key columns keep their kinds, levels, units, and
#' descriptions, and a key keeps the column it is `of` (see [r8annotate()]) when
#' that column is a key too.
#'
#' @section Missing cells:
#' An aggregate over a missing cell is missing, as in R; `na.rm = TRUE` in the
#' aggregate leaves the missing cells out: `mean(sbp, na.rm = TRUE)`.
#'
#' @section Typed functions:
#' An entry may call a typed function of [new_function()], once for each group.
#' A function whose body is R code runs in R, on R's one thread, and the call
#' states its calls, groups, and columns in a message of the class `r8_cost`
#' (`calls_in_host`); a word of the dialect and a typed function whose body is in
#' Rust run without R.
#'
#' @section Arguments by name:
#' `...` is empty: `by`, `n_threads`, and `verbosity` are given by their full
#' names. A `calc()` given as `aggregates` alone, a `calc()` after the list, a
#' value given in place of `by = `, `by` inside the list, a `calc()` given as
#' `by`, and an entry that is no `calc()` are each refused with the call to
#' write; an entry after the list is refused before any argument is
#' evaluated.
#'
#' @param x A value of a table.
#' @param aggregates List of [calc()] values: The entries, each named by the name
#'   of its column or unnamed; [calcs()] gives one.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param by Optional Character: The key columns, by name.
#' @param n_threads Optional Integer [1, Inf): The threads that the work in Rust may
#'   use; `NULL` takes the setting `n_threads` ([r8setting()]), the option
#'   `r8.n_threads` or the built-in count. A result is the same for any number
#'   of threads.
#' @param verbosity Integer [0, Inf): 0 writes no message and signals none, and 1
#'   the message of the calls of typed functions whose body is R code
#'   (`calls_in_host`) and of the changes that typed functions make to the
#'   values given.
#'
#' @return A [Raven] of the key columns and the columns of the entries, with the
#'   units that the expressions infer.
#'
#' @examples
#' v <- Raven(
#'   ward = c("ICU", "ICU", "Cardiology"),
#'   sbp = c(142, NA, 128),
#'   dbp = c(90, 85, NA)
#' )
#' r8summarize(v, calcs(n = n(), mean(sbp, na.rm = TRUE)), by = "ward")
#' r8summarize(v, calcs(max(each(base_type = "double"), na.rm = TRUE)))
#'
#' @export
r8summarize <- function(
  x,
  aggregates,
  ...,
  by = NULL,
  n_threads = NULL,
  verbosity = 1L
) {
  if (...length() > 0L) {
    check_calc_after(substitute(list(...)))
    .refuse_dots(...)
  }
  if (watch_enter()) {
    on.exit(watch_leave(), add = TRUE)
  }
  check_table(x)
  mode <- .Call(
    .r8_c_enter,
    verbosity,
    FALSE, # explicit
    FALSE, # reorder_levels
    FALSE, # round_to_microsecond
    FALSE, # remove_attributes
    FALSE, # drop_members
    FALSE # sort_names
  )
  on.exit(.Call(.r8_c_leave, mode), add = TRUE)
  check_aggregates(aggregates)
  if (inherits(by, "r8_calc")) {
    r8_fail("by_calc")
  }
  by <- if (is.null(by)) {
    character()
  } else {
    key_columns(
      x,
      by,
      substitute(by),
      parent.frame(),
      "by",
      substitute(x)
    )
  }
  if (dry_running()) {
    dry_run_summary(x, aggregates, by)
  }
  res <- table_calc(
    x,
    aggregates,
    by,
    TRUE,
    n_threads,
    "R8::summarize",
    verbosity = verbosity
  )
  out <- summary_table(
    x,
    by,
    res[["first"]],
    res[["columns"]],
    res[["units"]],
    res[["names"]],
    res[["types"]]
  )
  watch_finish("completed")
  out
} # /R8::r8summarize


# %% summary_table ----
#' The raven of a summary
#'
#' @param x A value of a table.
#' @param by Character: The key columns.
#' @param first Integer: The first row of each group, or `NULL` without keys.
#' @param columns List: The computed vectors.
#' @param units Character: Their units, `NA` for none.
#' @param names Character: Their names.
#' @param types Optional list: For each computed vector, `NULL` or the column
#'   type of its `calc(type = )`, against which it is checked and which the
#'   raven stores, without a message of a change of storage.
#'
#' @return A [Raven].
#'
#' @keywords internal
#' @noRd
summary_table <- function(x, by, first, columns, units, names, types = NULL) {
  names(columns) <- names
  keys <- if (length(by) > 0L) {
    as.list(table_result(r8_table_get(x, first, by, 1L, c(NA, "by")), x))
  }
  # The facts of the keys, and the units of the summaries. A key keeps `of` when
  # its column is a key too.
  facts <- if (length(by) > 0L) r8_key_facts(x, by) else list()
  for (k in which(!is.na(units))) {
    facts[[names[[k]]]] <- list(unit = units[[k]])
  }
  # The result is a new table, checked as one: its summaries are new values,
  # and its keys, one row for each group, are checked with them. A summary
  # whose calc() names its type is converted to it as r8to_raven(types = )
  # converts. spec: R8/class-system#writes
  given <- NULL
  if (!is.null(types)) {
    named <- !vapply(types, is.null, TRUE)
    if (any(named)) {
      given <- stats::setNames(types[named], names[named])
      state <- .Call(.r8_c_enter, 1L, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE)
      on.exit(.Call(.r8_c_leave, state), add = TRUE)
    }
  }
  raven_of(c(keys, columns), if (length(facts) > 0L) facts, given)
} # /R8::summary_table


# %% r8map ----
# R8 declares the generic when it loads (`declare_map()`).

#' Map an expression or a typed function over columns
#'
#' `r8map(x, f)` calls `f` once for each item of `x`, in order, and collects the
#' results in the container that `f`'s return type declares. `r8map()` is a generic
#' of R8 that dispatches on `x` and on what `f` is: a method for [Raven] applies to
#' every table.
#'
#' @section Lists and vectors:
#' The items of a list or an atomic vector are its elements, given to the first
#' parameter of a typed function ([new_function()]); `args` holds the constant
#' arguments of every call, by the names of `f`'s other parameters:
#' `r8map(folds, train_glm, args = list(data = d, outcome = "y"))`. A scalar return
#' type gives an atomic vector, and another type a list of the values, checked by
#' `f`, with the names of `x`. An error of a call names its item, and the map gives
#' nothing.
#'
#' @section Progress:
#' A map of a typed function reports its progress to a host that sets the option
#' `r8.progress` to a list of three functions: `begin(total, label, kind)`, which
#' gives a handle, `update(handle, current)`, and `end(handle, status)`, with the
#' status `"completed"`, `"failed"`, or `"aborted"`. The total is the calls of `f`, the
#' label its name, and the kind `"R8::map"`, the function's qualified name; on a
#' table, the total is the groups times the columns. `begin` is called once the
#' map has run for 0.2 s, so that a shorter map reports nothing, and `update`
#' about every 0.05 to 0.2 s. Without the
#' option, its default, a map reports nothing. A hook with the function
#' `stages(handle, plan)` receives, before `end`, the plan of the map's run, the
#' `r8_plan` of [r8explain()] with each stage's status and times, as [r8bench()]
#' collects it.
#'
#' @section Messages:
#' At `verbosity` 1 or more, a map that takes longer than 0.2 s writes a start
#' line once it has run for 0.2 s and an end line when it completes, each with
#' the time and where the map runs, in Rust, in R, or both, by the bodies of its
#' typed functions; the end line states the wall time, the CPU time of the
#' process, and the threads that the map may use:
#' `2026-11-27 10:04:15 r8map(): completed in 3.3 s, CPU 3.2 s of 1 thread, in Rust [r8map]`.
#' The lines are messages, which `suppressMessages()` silences. A hook in
#' `r8.progress` with a fourth function, `message(event)`, receives each as a
#' list of `level`, `phase` (`"start"` or `"end"`), `text`, `caller`, the
#' qualified name `"R8::map"`, and `time`; a hook without one receives `begin`
#' and `end` in their place.
#'
#' @section Tables:
#' `r8map(x, f, by = )` gives one row for each group of the rows of `x` by the key
#' columns `by`, or one row for the table: the keys, then `f` of each column that
#' the [each()] of `f` selects, under the column's own name. `r8summarize()`
#' names the same summaries `<column>_<function>`; `r8map()` keeps the names, as
#' data.table's `lapply(.SD, f)` does. `r8map(split(x, x[["g"]]), f)` maps `f`
#' over the tables of the groups.
#'
#' @section Typed functions:
#' A typed function of R8 ([new_function()]), with a body in R or in Rust, is
#' called on the cells of each column in each group, as a direct call is, and
#' returns one value of its declared return type: `r8map(metrics, trimmed_mean,
#' by = "param_combo_id")` is exactly `r8map(metrics, calc(trimmed_mean(each())),
#' by = "param_combo_id")`, which maps every column that is not a key. A
#' selection or another argument is written in [calc()]:
#' `r8map(metrics, calc(trimmed_mean(each(metric_names), trim = 0.2)))`. A body in
#' Rust is called from R8's Rust code, and a body in R in one loop of R for each
#' column. Its arguments are checked as those of a direct call: a group with a
#' missing cell is an error unless the parameter's type is `type_option()`.
#' Moving its body from R to Rust changes no call.
#'
#' @section Expressions:
#' A [calc()] whose [each()] selects the columns mapped is evaluated in Rust, as
#' the summaries of [r8summarize()] are: `r8map(metrics, calc(median(each(base_type
#' = "double"))), by = "param_combo_id")`. Its results have the units that the
#' expression infers. An expression without `each()` is refused, naming
#' `r8summarize()`.
#'
#' A plain R function is an error that names `new_function()`: `lapply(x[columns],
#' f)` applies one to whole columns, and `split()` gives the groups' tables.
#'
#' @param x A value of a table.
#' @param f A typed function, whose first parameter takes each item, or, for a
#'   table, a [calc()] whose [each()] selects the columns mapped.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param by Optional Character: The key columns of a table, by name.
#' @param n_threads Optional Integer [1, Inf): The threads that the work in Rust may
#'   use; `NULL` takes the setting `n_threads` ([r8setting()]), the option
#'   `r8.n_threads` or the built-in count. A result is the same for any number
#'   of threads. A typed function
#'   with its body in R runs on R's thread.
#'
#' @param args Optional named list: The constant arguments of every call of a typed
#'   function over a list or a vector, by the names of its parameters other than
#'   the first; a map over a table writes them in [calc()].
#' @param verbosity Integer [0, Inf): 0 writes no message, and 1 the start and
#'   the end of a map that takes longer than 0.2 s and, for a table, the
#'   message of the calls of typed functions whose body is R code
#'   (`calls_in_host`).
#'
#' @return Of a table, a [Raven] of the key columns and one column for each column
#'   mapped, under its name; of a list or a vector, an atomic vector or a list,
#'   with the names of `x`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' m <- Raven(
#'   combo = c(1L, 1L, 2L, 2L),
#'   auc = c(0.81, 0.79, 0.85, 0.88),
#'   brier = c(0.16, 0.18, 0.14, 0.12)
#' )
#' r8map(m, calc(median(each())), by = "combo")
#' spread <- new_function(
#'   "spread",
#'   function(x = arg(type_vec(type_double()))) max(x) - min(x),
#'   return_type = type_double()
#' )
#' r8map(m, spread, by = "combo")
#' r8map(m, calc(spread(each("auc"))), by = "combo")
#' # A resample is the indices of its training rows; the data is a constant.
#' Fold <- new_struct("Fold", fields = list(train = type_vec(type_integer())))
#' folds <- list(a = Fold(train = 1:2), b = Fold(train = 3:4))
#' fold_auc <- new_function(
#'   "fold_auc",
#'   function(fold = arg(Fold), data = arg(Raven)) mean(data[fold$train, ]$auc),
#'   return_type = type_double()
#' )
#' r8map(folds, fold_auc, args = list(data = m))
#' options(op)
#'
#' @name r8map
#' @export
r8map <- NULL


# %% declare_map ----
#' Declare the generic r8map() and its methods for tables
#'
#' @param ns Environment: R8's namespace.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
declare_map <- function(ns) {
  # The arguments of `params()` as a quoted call, which R CMD check does not
  # read as variables.
  declared <- quote(
    params(
      x,
      f,
      "*",
      by = arg(type_option(type_vec(type_character())), default = NULL),
      args = arg(type_option(host_class("list")), default = NULL),
      n_threads = arg(
        type_integer(min = 1L),
        default = NULL,
        description = paste(
          "The threads that the work in Rust may use; `NULL` takes the setting",
          "`n_threads` (`r8setting()`), the option `r8.n_threads` or the",
          "built-in count."
        )
      ),
      verbosity = arg(
        type_integer(min = 0L, whole_doubles = TRUE),
        default = 1L
      )
    )
  )
  # Declared as `map` in the namespace `R8`, as records and plans name it, and
  # bound in R as `r8map`.
  r8map <- generic(
    "map",
    read_params(as.list(declared)[-1L], environment()),
    description = "`f` of each item of `x`, in the container of its return type.",
    dispatch = c("x", "f")
  )
  implement(r8map, Raven, host_class("r8_calc")) <- map_calc
  implement(r8map, Raven, host_class("r8_function")) <- map_typed_function
  kinds <- list(
    "list",
    type_vec(type_logical()),
    type_vec(type_integer()),
    type_vec(type_double()),
    type_vec(type_character())
  )
  for (kind in kinds) {
    implement(r8map, kind, host_class("r8_function")) <- map_items
  }
  assign("r8map", r8map, envir = ns)
  invisible(NULL)
} # /R8::declare_map


# %% map_calc ----
#' The method of r8map() for a table and a calc()
#'
#' @keywords internal
#' @noRd
map_calc <- function(x, f, by, args, n_threads, verbosity) {
  if (watch_enter()) {
    on.exit(watch_leave(), add = TRUE)
  }
  verbosity <- verbosity_of(verbosity)
  if (!is.null(args)) {
    r8_fail("args_of_table", received = args)
  }
  by <- map_by(x, by)
  if (dry_running()) {
    dry_run_summary(x, list(f), by, map = TRUE)
  }
  map_progress(
    NULL,
    paste0("calc(", calc_text(f), ")"),
    function(step, report) {
      map_calc_run(x, f, by, n_threads, report = report, verbosity = verbosity)
    },
    verbosity = verbosity,
    place = map_place(
      "rust",
      names(unclass(f)[["functions"]]) %||% character()
    ),
    threads = threads_of(n_threads),
    hooked = FALSE
  )
} # /R8::map_calc


# %% map_by ----
#' The key columns of a map
#'
#' @param x A value of a table.
#' @param by Optional Character: The keys.
#'
#' @return Character: The names, of length 0 without keys.
#'
#' @keywords internal
#' @noRd
map_by <- function(x, by) {
  if (is.null(by)) {
    return(character())
  }
  key_columns(x, by, quote(by), environment(), "by")
} # /R8::map_by


# %% map_place ----
#' Where the work of a map runs, for its messages
#'
#' @param path Character \{"rust", "host"\}: The code that makes the calls of
#'   its typed functions: R8's Rust, for a table, or a loop of R, for a list.
#' @param functions Character: The qualified names of the functions called.
#'
#' @return A list of `path`, `functions`, and `in_rust`, whether a package
#'   registered each body in compiled code.
#'
#' @keywords internal
#' @noRd
map_place <- function(path, functions) {
  list(
    path = path,
    functions = functions,
    in_rust = r8_body_in_rust(functions)
  )
} # /R8::map_place


# %% verbosity_of ----
#' The verbosity of a call
#'
#' @param verbosity The argument `verbosity`.
#'
#' @return Integer: The verbosity, at least 0.
#'
#' @keywords internal
#' @noRd
verbosity_of <- function(verbosity) {
  if (
    !is.numeric(verbosity) ||
      length(verbosity) != 1L ||
      is.na(verbosity) ||
      verbosity < 0 ||
      verbosity != trunc(verbosity)
  ) {
    return(argument_value(verbosity, "verbosity", "count"))
  }
  as.integer(verbosity)
} # /R8::verbosity_of


# %% map_calc_run ----
#' The map of a calc() over the columns of a table
#'
#' @param x The table.
#' @param f A calc(), whose `each()` selects the columns mapped.
#' @param by Character: The key columns (`map_by()`).
#' @param n_threads The argument of r8map().
#' @param report Optional function: Of the calls done, their total, and the
#'   columns computed, which reports them to the progress hook
#'   (`map_progress()`).
#' @param verbosity Integer [0, Inf): The argument of r8map().
#'
#' @return The table of the summaries, each named after the column it reads.
#'
#' @keywords internal
#' @noRd
map_calc_run <- function(x, f, by, n_threads, report = NULL, verbosity = 1L) {
  res <- table_calc(
    x,
    list(f),
    by,
    TRUE,
    n_threads,
    "R8::map",
    report = report,
    map = TRUE,
    verbosity = verbosity
  )
  summary_table(
    x,
    by,
    res[["first"]],
    res[["columns"]],
    res[["units"]],
    res[["names"]],
    res[["types"]]
  )
} # /R8::map_calc_run


# %% map_typed_function ----
#' The method of r8map() for a table and a typed function
#'
#' The map of `calc(f(each()))`: each column that is not a key takes the first
#' parameter.
#'
#' @keywords internal
#' @noRd
map_typed_function <- function(x, f, by, args, n_threads, verbosity) {
  if (watch_enter()) {
    on.exit(watch_leave(), add = TRUE)
  }
  verbosity <- verbosity_of(verbosity)
  if (!is.null(args)) {
    r8_fail("args_of_table", received = args)
  }
  sig <- map_signature(f, NULL)
  returns <- sig[["returns"]]
  if (identical(returns[["kind"]], "option")) {
    returns <- returns[["inner"]]
  }
  if (
    !returns[["kind"]] %in%
      c(
        "logical",
        "integer",
        "double",
        "character",
        "date",
        "posixct",
        "civil_datetime"
      )
  ) {
    r8_fail(
      "not_mappable_function",
      typed = sig[["name"]],
      need = "scalar_return",
      received = f
    )
  }
  env <- new.env(parent = emptyenv())
  assign(".r8_f", f, envir = env)
  given <- list(quote(each()))
  names(given) <- sig[["item"]]
  e <- as.call(c(list(as.name(".r8_f")), given))
  value <- do.call(calc, list(call("quote", e)), envir = env)
  by <- map_by(x, by)
  if (dry_running()) {
    dry_run_summary(x, list(value), by, map = TRUE)
  }
  map_progress(
    NULL,
    sig[["name"]],
    function(step, report) {
      map_calc_run(
        x,
        value,
        by,
        n_threads,
        report = report,
        verbosity = verbosity
      )
    },
    verbosity = verbosity,
    place = map_place("rust", sig[["name"]]),
    threads = threads_of(n_threads)
  )
} # /R8::map_typed_function


# %% map_hook ----
#' The hook of the progress of maps, which a host draws
#'
#' @return The option `r8.progress`: `NULL`, its default, or a list of the
#'   functions `begin(total, label, kind)`, which gives a handle,
#'   `update(handle, current)`, and `end(handle, status)`, and, optionally,
#'   `message(event)`, which takes R8's messages, and `stages(handle, plan)`,
#'   which takes the plan of the map's run.
#'
#' @keywords internal
#' @noRd
map_hook <- function() {
  hook <- getOption("r8.progress")
  if (
    !is.null(hook) &&
      (!is.list(hook) ||
        !all(c("begin", "update", "end") %in% names(hook)) ||
        !all(vapply(hook[c("begin", "update", "end")], is.function, NA)) ||
        (!is.null(hook[["message"]]) && !is.function(hook[["message"]])) ||
        (!is.null(hook[["stages"]]) && !is.function(hook[["stages"]])))
  ) {
    refuse_argument("r8.progress", hook, "progress_hook")
  }
  hook
} # /R8::map_hook


# %% map_progress ----
#' The steps of a map, with its progress and its messages
#'
#' Reads the option `r8.progress` once (`map_hook()`). A map reports its steps at
#' a stride that doubles while reports come within 0.05 s and halves when they
#' come after 0.2 s, and calls `begin` at the first report after 0.2 s, so that a
#' shorter map reports nothing; `end` follows with `"completed"`, `"failed"`, or
#' `"aborted"`.
#'
#' A map whose calls Rust makes counts them in Rust, at the report points of
#' `rtemis_r8::progress::Stride`, and calls `report(current, total, columns)`,
#' with the columns that it computes, which calls `begin` after 0.2 s and
#' `update`, and gives the condition of an error of the hook, or `NULL`.
#'
#' At `verbosity` 1 or more, a map writes a start line at its first report after
#' 0.2 s and an end line when it completes after 0.2 s, in the words of
#' `rtemis_r8::message`, each stating where the map runs, the end line with
#' the wall time, the CPU time of the process, and the threads: to the hook's
#' `message(event)` where it has one, by base `message()` without a hook, and
#' to neither where a hook has no `message`, whose `begin` and `end` take their
#' place.
#'
#' @param total Optional integer: The steps, or `NULL` where `report` gives them.
#' @param label Character: The name of the function mapped.
#' @param run Function: Of two arguments, a function of no arguments that counts
#'   a step of a map in R, and `report`, or `NULL` without a hook or a message;
#'   gives the map's result.
#' @param verbosity Integer: The call's verbosity.
#' @param place List: Where the map runs (`map_place()`), evaluated for a
#'   message alone.
#' @param size List: `items`, of a list, or an empty list, of a table, whose
#'   columns `report` gives.
#' @param threads Integer: The threads that the map's work may use.
#' @param hooked Logical: Whether the hook receives the map's progress.
#'
#' @return The result of `run`.
#'
#' @keywords internal
#' @noRd
map_progress <- function(
  total,
  label,
  run,
  verbosity = 0L,
  place = list(),
  size = list(),
  threads = 1L,
  hooked = TRUE
) {
  if (explaining()) {
    # r8explain() runs the map to its plan, which reports and says nothing.
    .r8_watch[["label"]] <- label
    return(run(function() NULL, NULL))
  }
  hook <- map_hook()
  progress <- hooked && !is.null(hook)
  # `label` and `place` are evaluated only for a message or a hook.
  talk <- verbosity >= 1L && (is.null(hook) || is.function(hook[["message"]]))
  if (watching() && identical(.r8_watch[["depth"]], 1L)) {
    .r8_watch[["label"]] <- label
  }
  if (!progress && !talk) {
    out <- run(function() NULL, NULL)
    watch_finish("completed")
    return(out)
  }
  # A hook with `stages()` takes the plan of a run that it reports, which the
  # map watches where no other call is watched.
  if (progress && is.function(hook[["stages"]]) && !watching()) {
    .r8_watch[["hooked"]] <- TRUE
    .r8_watch[["depth"]] <- 1L
    .r8_watch[["start"]] <- r8_clock()
    .r8_watch[["call"]] <- table_call()
    .r8_watch[["label"]] <- label
    on.exit(
      {
        .r8_watch[["hooked"]] <- NULL
        .r8_watch[["depth"]] <- NULL
        .r8_watch[["pending"]] <- NULL
        .r8_watch[["label"]] <- NULL
      },
      add = TRUE
    )
  }
  plan <- NULL
  started <- proc.time()
  start <- started[["elapsed"]]
  last <- start
  done <- 0L
  stride <- 1L
  next_at <- 1L
  handle <- NULL
  begun <- FALSE
  said <- FALSE
  say <- function(phase, fields) {
    text <- r8_map_message(phase, c(list(label = label), place, fields))[[
      "text"
    ]]
    .message(text, "R8::map", phase = phase)
  }
  # The size at a report, when the total of the calls is known.
  size_now <- function() {
    if (
      !is.null(size[["columns"]]) && !is.null(total) && size[["columns"]] > 0L
    ) {
      return(list(
        columns = size[["columns"]],
        groups = total %/% size[["columns"]],
        calls = total
      ))
    }
    if (!is.null(size[["columns"]])) {
      return(list(columns = size[["columns"]]))
    }
    list(items = total, calls = total)
  }
  # At the first report after 0.2 s.
  gate <- function() {
    if (progress && !begun) {
      handle <<- hook[["begin"]](total, label, "R8::map")
      begun <<- TRUE
    }
    if (talk && !said) {
      said <<- TRUE
      say("start", size_now())
    }
  }
  report <- function() {
    now <- proc.time()[["elapsed"]]
    gap <- now - last
    if (gap < 0.05) {
      stride <<- stride * 2L
    } else if (gap > 0.2) {
      stride <<- max(1L, stride %/% 2L)
    }
    next_at <<- done + stride
    if (!begun && !said && now - start < 0.2) {
      return(invisible(NULL))
    }
    gate()
    last <<- now
    if (begun) {
      hook[["update"]](handle, done)
    }
    invisible(NULL)
  }
  step <- function() {
    done <<- done + 1L
    if (done >= next_at) report()
  }
  # The report of a map whose calls Rust counts at its own report points, with
  # the columns that it computes; it runs under the frames of Rust, so it gives
  # an error's condition.
  reported <- function(current, of, columns) {
    tryCatch(
      {
        done <<- as.integer(current)
        total <<- as.integer(of)
        size[["columns"]] <<- as.integer(columns)
        if (!begun && !said && proc.time()[["elapsed"]] - start < 0.2) {
          return(NULL)
        }
        gate()
        if (begun) {
          hook[["update"]](handle, done)
        }
        NULL
      },
      error = identity
    )
  }
  status <- "failed"
  # Runs before the end of a watch that the map started, which clears the
  # plan that its run left.
  on.exit(
    {
      if (is.null(plan)) {
        plan <- watch_finish(status)
      }
      if (begun) {
        # A map that completes reports its last steps.
        if (identical(status, "completed")) {
          hook[["update"]](handle, done)
        }
        if (!is.null(plan) && is.function(hook[["stages"]])) {
          hook[["stages"]](handle, plan)
        }
        hook[["end"]](handle, status)
      }
      took <- proc.time() - started
      if (talk && identical(status, "completed") && took[["elapsed"]] >= 0.2) {
        say(
          "end",
          list(
            wall = took[["elapsed"]],
            cpu = took[["user.self"]] + took[["sys.self"]],
            threads = threads
          )
        )
      }
    },
    add = TRUE,
    after = FALSE
  )
  out <- if (progress) {
    withCallingHandlers(
      run(step, reported),
      interrupt = function(cnd) status <<- "aborted"
    )
  } else {
    run(step, reported)
  }
  status <- "completed"
  plan <- watch_finish("completed")
  if (!is.null(total)) {
    done <- total
  }
  out
} # /R8::map_progress


# %% map_signature ----
#' The checked signature of a typed function that a map calls
#'
#' @param f A typed function.
#' @param args Optional named list: The constant arguments of every call.
#'
#' @return A list of `name`, the function's name, `item`, the name of the
#'   parameter that takes each item, `returns`, the declared return type, and
#'   `args`.
#'
#' @keywords internal
#' @noRd
map_signature <- function(f, args) {
  name <- attr(f, "r8_function", exact = TRUE) %||% "f"
  ir <- r8_function_ir(name)
  params <- ir[["params"]]
  if (length(params) == 0L || is.null(params[[1L]][["type"]])) {
    r8_fail(
      "not_mappable_function",
      typed = name,
      need = "item_type",
      received = f
    )
  }
  if (is.null(ir[["return_type"]])) {
    r8_fail(
      "not_mappable_function",
      typed = name,
      need = "return_type",
      received = f
    )
  }
  item <- params[[1L]][["name"]]
  others <- vapply(params[-1L], `[[`, "", "name")
  args <- args %||% list()
  keys <- names(args) %||% character()
  if (
    !is.list(args) ||
      is.object(args) ||
      length(keys) != length(args) ||
      anyNA(keys) ||
      !all(nzchar(keys))
  ) {
    refuse_argument("args", args, "args")
  }
  if (anyDuplicated(keys) > 0L) {
    r8_fail(
      "name_repeated",
      argument = "args",
      name = keys[[anyDuplicated(keys)]],
      received = keys[[anyDuplicated(keys)]]
    )
  }
  if (item %in% keys) {
    r8_fail(
      "not_mappable_function",
      typed = name,
      need = "item_not_in_args",
      item = item,
      received = f
    )
  }
  unknown <- keys[!keys %in% others]
  if (length(unknown) > 0L) {
    r8_fail(
      "unknown_parameter",
      typed = name,
      name = unknown[[1L]],
      parameters = others,
      received = unknown[[1L]]
    )
  }
  # Each constant passes the type of its parameter before the first call, so
  # that an input without items checks them too.
  res <- r8_check_constants(as.name(name), args)
  if (inherits(res, "r8_problems")) {
    value_abort(
      "Invalid",
      name,
      res[["errors"]],
      key = "value_problems_argument",
      fun = name
    )
  }
  list(name = name, item = item, returns = ir[["return_type"]], args = args)
} # /R8::map_signature


# %% map_items ----
#' The method of r8map() for a list or an atomic vector and a typed function
#'
#' @keywords internal
#' @noRd
map_items <- function(x, f, by, args, n_threads, verbosity) {
  if (watch_enter()) {
    on.exit(watch_leave(), add = TRUE)
  }
  verbosity <- verbosity_of(verbosity)
  if (!is.null(by)) {
    r8_fail("by_of_items", received = x)
  }
  # A body in R runs on R's thread.
  threads_of(n_threads)
  sig <- map_signature(f, args)
  if (explaining()) {
    signal_explained(
      r8_list_plan("R8::map", sig[["name"]], length(x)),
      functions = stats::setNames(list(f), sig[["name"]])
    )
  }
  constants <- sig[["args"]]
  call_f <- if (length(constants) == 0L) {
    f
  } else {
    function(item) do.call(f, c(list(item), constants))
  }
  returns <- sig[["returns"]]
  if (identical(returns[["kind"]], "option")) {
    returns <- returns[["inner"]]
  }
  kind <- returns[["kind"]]
  scalar <- list(
    logical = NA,
    integer = NA_integer_,
    double = NA_real_,
    character = NA_character_
  )
  # The item whose call runs, for the message of its error; 0 outside a call.
  at <- 0L
  # Stamps the calls of a run whose plan a collector takes.
  ended <- NULL
  failed <- function(cnd) {
    if (at == 0L) {
      return(invisible(NULL))
    }
    if (!is.null(ended)) {
      ended(at, conditionMessage(cnd))
    }
    name <- names(x)[at]
    i <- at
    at <<- 0L
    r8_fail(
      "map_item_failed",
      called = sig[["name"]],
      item = i,
      item_name = name,
      cause_code = cnd[["code"]],
      cause = cnd[["headline"]] %||% conditionMessage(cnd),
      data = list(parent = cnd)
    )
  }
  out <- withCallingHandlers(
    map_progress(
      length(x),
      sig[["name"]],
      function(step, report) {
        ended <<- watch_items(
          sig[["name"]],
          length(x),
          stats::setNames(list(f), sig[["name"]])
        )
        each <- function(i) {
          at <<- i
          v <- call_f(x[[i]])
          at <<- 0L
          step()
          v
        }
        out <- if (kind %in% names(scalar)) {
          vapply(seq_along(x), each, scalar[[kind]], USE.NAMES = FALSE)
        } else if (kind %in% c("date", "posixct", "civil_datetime")) {
          values <- lapply(seq_along(x), each)
          if (length(values) == 0L) {
            if (kind == "date") {
              as.Date(character())
            } else if (kind == "civil_datetime") {
              new_civil(double())
            } else {
              as.POSIXct(character(), tz = "UTC")
            }
          } else {
            do.call(c, values)
          }
        } else {
          lapply(seq_along(x), each)
        }
        if (!is.null(ended)) {
          ended()
        }
        out
      },
      verbosity = verbosity,
      place = map_place("host", sig[["name"]]),
      size = list(items = length(x))
    ),
    error = failed
  )
  names(out) <- names(x)
  out
} # /R8::map_items


# %% r8drop ----
# R8 declares the generic when it loads (`declare_selections()`).

#' @rdname r8set
#' @export
r8drop <- NULL


# %% drop_names ----
#' A table without the columns named
#'
#' The method of `r8drop()` for a table and a character vector, a typed
#' function of R8 whose body is in Rust (`OWN_FUNCTIONS`).
#'
#' @keywords internal
#' @noRd
drop_names <- function(
  x = arg(type_dyn(Table), description = "An R8 table."),
  columns = arg(
    type_vec(type_character(), unique = TRUE),
    description = "The columns to leave out, by name, each once.",
    columns_of = "x"
  ),
  verbosity = arg(
    type_integer(min = 0L, whole_doubles = TRUE),
    1L,
    description = "0 writes no message; 1 the rules that the result leaves."
  )
) {
  rust()
} # /R8::drop_names


# %% declare_selections ----
#' Declare the generics r8select() and r8drop() and their methods
#'
#' Each dispatches on `x` and `columns`: a character vector names the columns,
#' and an `each()` value selects them (`select_each()`, `drop_each()`).
#'
#' @param ns Environment: R8's namespace, after `declare_own()`.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
declare_selections <- function(ns) {
  # The arguments of `params()` as a quoted call, which R CMD check does not
  # read as variables.
  declared <- quote(
    params(
      x = arg(type_dyn(Table)),
      columns = arg(columns_of = "x"),
      "*",
      verbosity = arg(
        type_integer(min = 0L, whole_doubles = TRUE),
        default = 1L
      )
    )
  )
  params_of <- function() read_params(as.list(declared)[-1L], environment())
  r8select <- generic(
    "select",
    params_of(),
    description = "The columns of a table, by name or by each().",
    dispatch = c("x", "columns")
  )
  implement(r8select, Raven, type_vec(type_character())) <- function(
    x,
    columns,
    verbosity
  ) {
    select_names(x, columns, verbosity)
  }
  implement(r8select, Raven, host_class("r8_each")) <- select_each
  r8drop <- generic(
    "drop",
    params_of(),
    description = "A table without the columns named, or selected by each().",
    dispatch = c("x", "columns")
  )
  implement(r8drop, Raven, type_vec(type_character())) <- function(
    x,
    columns,
    verbosity
  ) {
    drop_names(x, columns, verbosity)
  }
  implement(r8drop, Raven, host_class("r8_each")) <- drop_each
  assign("r8select", r8select, envir = ns)
  assign("r8drop", r8drop, envir = ns)
  invisible(NULL)
} # /R8::declare_selections


# %% select_each ----
#' The method of r8select() for a table and an each()
#'
#' @param x A value of a table.
#' @param columns An `r8_each`.
#' @param verbosity Integer: As `r8select()` takes it.
#'
#' @return The columns of `x` that `columns` selects, as `select_names()`
#'   gives them; under `r8dry_run()`, signals the changes with the selection.
#'
#' @keywords internal
#' @noRd
select_each <- function(x, columns, verbosity) {
  s <- each_selection(x, columns)
  if (dry_running()) {
    dry_run_selection(select_names, x, s, verbosity)
  }
  select_names(x, s[["selected"]], verbosity)
} # /R8::select_each


# %% drop_each ----
#' The method of r8drop() for a table and an each()
#'
#' @param x A value of a table.
#' @param columns An `r8_each`.
#' @param verbosity Integer: As `r8drop()` takes it.
#'
#' @return `x` without the columns that `columns` selects, as `drop_names()`
#'   gives it; under `r8dry_run()`, signals the changes with the selection.
#'
#' @keywords internal
#' @noRd
drop_each <- function(x, columns, verbosity) {
  s <- each_selection(x, columns)
  if (dry_running()) {
    dry_run_selection(drop_names, x, s, verbosity)
  }
  drop_names(x, s[["selected"]], verbosity)
} # /R8::drop_each


# %% each_selection ----
#' The columns of a table that an each() selects
#'
#' @param x A value of a table.
#' @param s An `r8_each`.
#'
#' @return The list that `r8_table_each()` gives: `selected` and `selections`;
#'   signals the error of a selection that does not fit the table.
#'
#' @keywords internal
#' @noRd
each_selection <- function(x, s) {
  table_result(r8_table_each(x, unclass(s)[["expr"]]), x)
} # /R8::each_selection


# %% r8rename ----
#' @rdname r8set
#' @export
r8rename <- function(x, from, to) {
  check_table(x)
  from <- table_columns_arg(
    x,
    from,
    substitute(from),
    parent.frame(),
    "from",
    substitute(x)
  )
  if (!is.character(to) || is.object(to) || anyNA(to)) {
    to <- argument_value(to, "to", "strings")
  }
  res <- table_result(r8_table_rename(x, from, to), x)
  if (dry_running()) {
    renamed <- match(names(res), to)
    dry_run_table(
      res,
      ifelse(is.na(renamed), names(res), from[renamed]),
      nrow(x)
    )
  }
  res
} # /R8::r8rename


# %% r8clean_names ----
#' Clean the names of a table's columns
#'
#' The columns of `x` under names that are identifiers in every host language, in
#' one of six styles; every column is shared, as [r8rename()] shares it, and its
#' facts go with it. Each name is split into words and joined again in the style:
#' letters of the Latin script are written in ASCII by one table in every locale,
#' after ICAO Doc 9303, where a German umlaut is its vowel and `e` and another
#' diacritic is dropped, and letters of other scripts are dropped; `%`, `#`, `&`, and `+` are the words `percent`, `number`, `and`, and
#' `plus`; words split at any other character, at a change from a lowercase letter
#' to an uppercase one, and before the last capital of an acronym that a word
#' follows (`"HTTPCode"` is `http_code`). A name whose first word begins with a
#' digit takes `x` before it, a name without words is `x` and the column's
#' position, and a reserved word of R, Rust, Python, or JavaScript takes `_` after
#' it. A name that is already clean in the style stays, and a clean name that would
#' repeat another takes `_2`, `_3`, in column order, so that a second cleaning
#' changes nothing.
#'
#' @param x A value of a table.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param style Character \{"snake", "camel", "pascal", "upper_snake", "sentence",
#'   "title"\}: The style: `age_years`, `ageYears`, `AgeYears`, `AGE_YEARS`,
#'   `Age_years`, or `Age_Years`.
#' @param keep_names Logical: Whether each renamed column keeps its name before
#'   the cleaning, as its fact `source_name` ([r8columns()]); a column that holds
#'   one keeps it.
#' @param like Optional table: A table whose names the cleaning takes. A column
#'   whose name equals a name or a `source_name` of `like` takes that name, and the
#'   other names are cleaned and numbered after the names of `like`, so that the
#'   columns of a new version of a data set take the names of the first.
#'
#' @return A value of the type of `x`, or a raven where a declared column takes
#'   another name.
#'
#' @examples
#' cols <- list(c(40, 52), c(21, 30), c(1.7, 1.8))
#' names(cols) <- c("Age (years)", "% fat", "Gr\u00f6\u00dfe")
#' r <- do.call(Raven, cols)
#' r8clean_names(r)
#' r8clean_names(r, style = "camel")
#' clean <- r8clean_names(r, keep_names = TRUE)
#' r8columns(clean)[c("name", "source_name")]
#' # A second version of the data takes the names of the first.
#' v2 <- Raven(`% fat` = 25, `Age (years)` = 61, BMI = 24)
#' r8clean_names(v2, like = clean)
#'
#' @export
r8clean_names <- function(
  x,
  ...,
  style = "snake",
  keep_names = FALSE,
  like = NULL
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_table(x)
  check_flag(keep_names, "keep_names")
  like_names <- like_sources <- character()
  if (!is.null(like)) {
    check_table(like, "like")
    like_names <- names(like)
    held <- r8_table_facts(like)
    like_sources <- vapply(
      like_names,
      function(n) held[[n]][["source_name"]] %||% NA_character_,
      "",
      USE.NAMES = FALSE
    )
  }
  from <- names(x)
  to <- r8_clean_names(from, style, like_names, like_sources)
  if (is.null(to)) {
    argument_value(style, "style", "clean_style")
  }
  changed <- to != from
  if (!any(changed)) {
    if (dry_running()) {
      dry_run_table(x, from, nrow(x))
    }
    return(x)
  }
  out <- table_result(r8_table_rename(x, from[changed], to[changed]), x)
  if (dry_running()) {
    dry_run_table(out, from[match(names(out), to)], nrow(x))
  }
  if (!keep_names) {
    return(out)
  }
  # Each renamed column keeps its first name.
  facts <- r8_table_facts(out) %||% list()
  extra <- !r8_table_columns(out)[["declared"]]
  for (k in which(changed)) {
    n <- to[[k]]
    if (extra[match(n, names(out))] && is.null(facts[[n]][["source_name"]])) {
      facts[[n]] <- c(facts[[n]], list(source_name = from[[k]]))
    }
  }
  facts <- lapply(facts, facts_in_order)
  table_result(r8_table_set_facts(out, if (length(facts) > 0L) facts), out)
} # /R8::r8clean_names


# %% r8sort ----
#' Order the rows of a table
#'
#' Rows in the order of one or more columns: numbers, dates, date-times, and
#' civil date-times by value, logicals from `FALSE`, strings by the code points of their characters, as in
#' every host and locale, and factors by their levels. Missing cells and `NaN` come
#' last, also in a column that descends. Rows that are equal in every column of `by`
#' stay in the order they are in.
#'
#' @param x A value of a table.
#' @param by Character: The columns, the first foremost, by name.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param descending Optional Character: The columns of `by` that descend.
#' @param n_threads Optional Integer [1, Inf): The threads that the work in Rust may
#'   use; `NULL` takes the setting `n_threads` ([r8setting()]), the option
#'   `r8.n_threads` or the built-in count. A result is the same for any number
#'   of threads.
#'
#' @return A value of the type of `x`.
#'
#' @examples
#' r <- Raven(site = c("b", "a", "b"), age = c(40, 52, 61))
#' r8sort(r, c("site", "age"), descending = "age")
#'
#' @export
r8sort <- function(x, by, ..., descending = NULL, n_threads = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_table(x)
  by <- table_columns_arg(
    x,
    by,
    substitute(by),
    parent.frame(),
    "by",
    substitute(x)
  )
  if (!is.null(descending)) {
    descending <- table_columns_arg(
      x,
      descending,
      substitute(descending),
      parent.frame(),
      "descending",
      substitute(x)
    )
  }
  table_result(
    r8_table_sort(x, by, descending %||% character(), threads_of(n_threads)),
    x
  )
} # /R8::r8sort


# %% table_columns_arg ----
#' The columns that an argument asks for
#'
#' A table function takes the names of columns; positions are for `x[i, j]`.
#'
#' @param x The table.
#' @param value The argument, not yet evaluated.
#' @param e Language object: The argument as written.
#' @param env Environment: The caller's.
#' @param arg Character: The argument's name.
#' @param of Language object: The table as written, for messages.
#'
#' @return Character: The names; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
table_columns_arg <- function(
  x,
  value,
  e,
  env,
  arg = "columns",
  of = quote(x)
) {
  value <- index_value(value, x, e, env, "c(%s)")
  if (is.character(value) && !is.object(value)) {
    return(value)
  }
  facts <- if (is.symbol(of)) list(of = as.character(of))
  argument_value(value, arg, "column_names", facts)
} # /R8::table_columns_arg


# %% r8columns ----
#' Describe and annotate the columns of a table
#'
#' `r8columns()` describes the columns of a value of a table type ([new_table_type()]), and
#' `r8annotate()` sets the facts of the columns that the type does not declare: a
#' unit, a description, and `of`, the column whose original texts a column holds.
#' The facts of a declared column are its type's. A column that is replaced has none.
#' [r8clean_names()] with `keep_names = TRUE` gives a renamed column the fact
#' `source_name`, its name before the cleaning.
#'
#' A column `of` another holds the original texts of the cells of that column that a
#' read replaced: `R8.io::r8read_table(keep_text_in = "crp")` writes `crp.text` of
#' `crp`. `r8rename()` renames the column that `of` names; a column whose column `of`
#' is left out, by `r8select()`, `r8drop()`, or `x[i, j]`, or replaced, by `r8set()`
#' or `x$crp <- value`, loses `of`. `of` is outside equality and the content hash,
#' as a description is.
#'
#' @param x A value of a table.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param unit,description Optional named character: The units, UCUM codes by
#'   convention, and the descriptions, by the names of columns; `NA` removes one,
#'   and `NULL` changes none.
#' @param of Optional named character: The column whose original texts each column
#'   holds, by the names of columns; `NA` removes one.
#'
#' @section Base types:
#' A column's base type is its R8 type without [type_option()] and without its
#' constraints, such as bounds, levels, and a zone, named by its constructor
#' without `type_` and `_open`: `"logical"`, `"integer"`, `"double"`,
#' `"character"`, `"factor"`, `"date"`, `"posixct"`, or `"civil_datetime"`.
#' [each()] selects columns by it. R's `typeof()` gives a vector's storage, which
#' differs: a factor is `"integer"`, and a `Date` is `"double"`. The guide's
#' figure lists each base type with R's `typeof()` and `class()`:
#' <https://docs.rtemis.org/r/r8/table-types.html#base-types>.
#'
#' @return `r8columns()`, a value of the table type `R8::Columns`, one row for each
#'   column of `x`, with the columns `name`, `base_type`, `type`, the type's text,
#'   `unit`, `description`, `of`, `source_name`, and `declared`, whether the type
#'   of `x` declares the column. `r8annotate()`, the new value.
#'
#' @examples
#' r <- Raven(age = c(40, 52), sex = c("f", "m"))
#' r <- r8annotate(
#'   r,
#'   unit = c(age = "a"),
#'   description = c(age = "Age at admission")
#' )
#' r
#' r8columns(r)
#'
#' lab <- Raven(crp = c(1.2, NA), crp.text = c(NA, "<0.3"))
#' r8columns(r8annotate(lab, of = c(crp.text = "crp")))
#'
#' @export
r8columns <- function(x) {
  check_table(x)
  r8_columns_value(x)
} # /R8::r8columns


# %% declare_columns ----
#' Declare R8's table type of the columns of a table
#'
#' `R8::Columns`, the type of the value that [r8columns()] gives, which the
#' binding builds (`r8_columns_value()`).
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
declare_columns <- function() {
  text <- type_option(type_character())
  new_table_type(
    "Columns",
    columns = list(
      name = column(type_character(), description = "The column's name."),
      base_type = column(
        type_character(values = r8_base_types()),
        description = paste(
          "The column's base type: its type without type_option() and without",
          "its constraints."
        )
      ),
      type = column(
        type_character(),
        description = "The text of the column's type."
      ),
      unit = column(text, description = "The column's unit."),
      description = column(text, description = "The column's description."),
      of = column(
        text,
        description = "The column whose original texts the column holds."
      ),
      source_name = column(
        text,
        description = "The column's name before a cleaning of names."
      ),
      declared = column(
        type_logical(),
        description = "Whether the table's type declares the column."
      )
    ),
    description = "The columns of a table, one row for each."
  )
  invisible(NULL)
} # /R8::declare_columns


# %% facts_in_order ----
#' The facts of a column in one order
#'
#' Two values whose columns hold one set of facts are equal and bind only where
#' each column's facts are in one order: `unit`, `description`, `of`, then
#' `source_name`.
#'
#' @param f Named list: The facts of a column.
#'
#' @return `f`, in that order, without another fact.
#'
#' @keywords internal
#' @noRd
facts_in_order <- function(f) {
  known <- c("unit", "description", "of", "source_name")
  f[known[known %in% names(f)]]
} # /R8::facts_in_order


# %% r8annotate ----
#' @rdname r8columns
#' @export
r8annotate <- function(x, ..., unit = NULL, description = NULL, of = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_table(x)
  # The facts of the extra columns, each in one order of its facts, as
  # tabular_value() gives them.
  facts <- lapply(r8_table_facts(x) %||% list(), facts_in_order)
  given <- list(unit = unit, description = description, of = of)
  for (fact in names(given)) {
    facts <- column_facts(facts, fact, given[[fact]])
  }
  facts <- lapply(facts[lengths(facts) > 0L], facts_in_order)
  # The columns in the table's order, so that two calls that set one set of
  # facts give one value.
  facts <- facts[order(match(names(facts), names(x)))]
  res <- r8_table_set_facts(x, if (length(facts) > 0L) facts)
  if (inherits(res, "r8_refused")) {
    r8_raise(res[["record"]])
  }
  res
} # /R8::r8annotate


# %% column_facts ----
#' The facts of columns after a change
#'
#' @param held List: The facts by the names of columns.
#' @param fact Character: The fact.
#' @param given Named character, or `NULL`: The fact by the names of columns.
#'
#' @return List; signals `r8_argument_error` for a `given` of another shape.
#'
#' @keywords internal
#' @noRd
column_facts <- function(held, fact, given) {
  if (is.null(given)) {
    return(held)
  }
  keys <- names(given)
  if (
    (!is.character(given) && !(is.logical(given) && all(is.na(given)))) ||
      is.object(given) ||
      is.null(keys) ||
      anyNA(keys) ||
      !all(nzchar(keys)) ||
      anyDuplicated(keys) > 0L
  ) {
    refuse_argument(fact, given, "column_facts")
  }
  # The binding checks each fact against the columns of `x`.
  for (key in keys) {
    v <- as.character(given[[key]])
    if (is.na(v)) {
      held[[key]][[fact]] <- NULL
      next
    }
    of <- as.list(held[[key]])
    of[[fact]] <- v
    held[[key]] <- of
  }
  held
} # /R8::column_facts
