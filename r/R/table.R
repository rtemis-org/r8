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
#' `columns` declares the columns that every value has, after those of `like`.
#' With `open = TRUE`, a value has other columns too, after the declared ones, of
#' any name and of any of the column types. [Raven] is the open table type
#' without declared columns. [type_table()] declares a table type without a
#' name, for a field.
#'
#' @param name Character: The type name, an R8 name.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param like Optional table type: A table type object, such as [r8schema()]
#'   gives of a table, or a declared table type, whose columns the new type
#'   takes first, before those of `columns`. The new type takes no rule and no
#'   openness of it: a table type that holds rules, or that is open, needs
#'   `rules` and `open` stated in the call. A name that both `like` and
#'   `columns` declare is an error (`column_declared_twice`).
#' @param columns Named list: The columns, each a field type, such as
#'   `type_double(min = 0)`, or a [column()], which takes a unit, a description,
#'   and whether the values are distinct. The cells of a column may be missing
#'   where its type is `type_option()`. A column's name is not empty, does not
#'   begin with `$`, and holds no control character.
#' @param open Logical: If `TRUE`, a value of the type may hold columns besides
#'   the declared ones.
#' @param description Character: The description.
#' @param version Integer: The type's version, from 1.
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
#' per row; `j` holds names or positions. `NULL` is the empty index, as `integer(0)`
#' is: `x[NULL]` has no columns and `x[NULL, ]` no rows. [r8filter()] and
#' [r8select()] are functions for the two; [r8sort()] orders rows, [r8join()] pairs
#' the rows of two tables by the values of key columns, and [r8set()] and the
#' functions with it change columns. `x$a <- value`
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
#' Visits <- new_table_type("Visits", like = Vitals, columns = list(
#'   site = type_character()
#' ), open = FALSE)
#' Visits
#' options(op)
#'
#' @export
new_table_type <- function(
  name,
  ...,
  like = NULL,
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
    check_copied_parts(columns, "columns", missing(rules), missing(open), name)
  } else if (length(columns) > 0L) {
    check_members(columns, "columns", name)
  }
  members <- columns
  if (!is.null(like)) {
    if (!inherits(like, "r8_field_type") && !inherits(like, "r8_type")) {
      refuse_argument("like", like, "table_type")
    }
    check_copied_parts(
      like,
      "like",
      missing(rules),
      missing(open),
      name,
      as.character(names(columns))
    )
    # The binding's reader takes the columns of `like`, then those of
    # `columns` (`reader::columns()`). spec: R8/class-system#declaring-types
    members <- structure(
      list(like = like, columns = columns),
      class = "r8_like_columns"
    )
  }
  check_flag(open, "open")
  declare(
    if (open) "open_table" else "table",
    name,
    description,
    version,
    "type",
    members,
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
#' data frame, a data.table, a tibble, a value of another table ([Tabular]), or a
#' named list of columns, as does `do.call(Raven, cols)`.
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
#' Construct an R8 table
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
#' An R8 table of the columns given, or of a table converted to its type
#'
#' @param qname Character: The qualified type name.
#' @param given List or `NULL`: The columns, as `table_columns()` gives them;
#'   `NULL` with `from`.
#' @param type Function: The constructor.
#' @param verbosity Integer [0, Inf): As [r8convert()] takes it.
#' @param from An R8 table, converted to the type, or `NULL`.
#'
#' @return The value; signals `r8_value_error` with every problem of the
#'   columns, whose function is the table type's constructor, or with the
#'   refusal of a column's unit.
#'
#' @keywords internal
#' @noRd
table_new <- function(qname, given, type, verbosity = 1L, from = NULL) {
  make <- function() {
    if (!is.null(from)) {
      return(r8_table_convert(from, qname))
    }
    r8_table_new(
      given[["columns"]],
      qname,
      given[["own"]],
      given[["facts"]],
      NULL, # types
      NULL # rules
    )
  }
  res <- make()
  if (
    inherits(res, "r8_problems") &&
      identical(
        r8_value_error_codes(res[["errors"]])[1L],
        "type_unregistered"
      ) &&
      ensure_registered(type)
  ) {
    res <- make()
  }
  unwrap(res)
  if (inherits(res, "r8_problems")) {
    construct_error(
      res,
      qname,
      "",
      inputs = if (is.null(from)) given[["columns"]] else as.list(from),
      table = TRUE,
      fun = qname
    )
  }
  .Call(.r8_c_inform, verbosity)
  res
} # /R8::table_new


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
#' @return Logical: `TRUE` for an R8 table and for an object of a type or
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
#' `Tabular` raises `r8_argument_error`, whose message suggests
#' `r8to_raven(x)` for a named list of columns.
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
#' r <- r8set(Raven(age = c(40L, 52L), id = 1:2), unit = c(age = "year"))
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
#' @param x An R8 table.
#' @param facts Named list: For each column, by name, a named list of its facts,
#'   `unit`, `description`, `of`, and `source_name`, each one string, as
#'   [.tabular_facts()] and [.table_type()] give them.
#'
#' @return A value of the type of `x`; a column that `x` lacks, or a fact of a
#'   column that its type declares, raises the error of [r8set()].
#'
#' @examples
#' r <- Raven(age = c(40L, 52L), id = 1:2)
#' r8columns(.set_facts(r, list(age = list(unit = "year"))))
#'
#' @keywords internal
#' @export
.set_facts <- function(x, facts) {
  check_table(x)
  table_result(r8_table_set_facts(x, facts), x)
} # /R8::.set_facts


# %% tabular_value ----
#' The columns of a value that gives named columns
#'
#' An R8 table gives its columns with their facts: units, descriptions,
#' `of`, and `source_name`. Any other value gives the
#' columns of its impl of `Tabular`.
#'
#' @param x Object: A value of `type_dyn(Tabular)`.
#' @param arg Character: The argument, for messages.
#'
#' @return List with `columns`, a named list; `own`, whether a value made of
#'   them copies them; and `facts`, those of a table's value, or `NULL`. An
#'   object without an impl of `Tabular` raises `r8_argument_error`.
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
      facts = facts[lengths(facts) > 0L]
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
  # Each impl defines its own `to_raven`, the provided method of `Tabular`.
  to_raven_of <- function(kind) {
    force(kind)
    function(
      x,
      rownames_to,
      drop_rownames,
      types,
      rules,
      reorder_levels,
      round_to_microsecond,
      verbosity
    ) {
      raven_from(
        x,
        kind,
        rownames_to,
        drop_rownames,
        types,
        rules,
        reorder_levels,
        round_to_microsecond,
        verbosity
      )
    }
  }
  impl_declare(
    Tabular,
    Raven,
    list(columns = function(x) as.list(x), to_raven = to_raven_of("table")),
    NULL,
    ns
  )
  impl_declare(
    Tabular,
    host_class("data.frame"),
    list(columns = data_frame_columns, to_raven = to_raven_of("data_frame")),
    NULL,
    ns
  )
  impl_declare(Table, Raven, list(), NULL, ns)
  # A named list of columns converts by `r8convert(x, Raven)`.
  impl_declare(From("list"), Raven, list(from = raven_of_list), NULL, ns)
  assign("R8::Tabular|to_raven", "R8::Raven", envir = .r8_via_from)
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


# %% raven_from ----
#' The methods of `r8to_raven()`
#'
#' The body of the method `to_raven` of `Tabular` for each kind of
#' implementor: an R8 table (`"table"`), which keeps the types, the facts, and
#' the rules of its columns; a data frame (`"data_frame"`), whose row names are
#' refused, kept, or dropped; and the default of another class (`"columns"`),
#' the raven of the columns of its impl of `columns`, whose rows are numbered
#' `1:n` for `rownames_to`.
#'
#' @param x A value of `type_dyn(Tabular)`.
#' @param kind Character: `"table"`, `"data_frame"`, or `"columns"`.
#' @param rownames_to,drop_rownames,types,rules,reorder_levels,round_to_microsecond,verbosity
#'   As [r8to_raven()] takes them.
#'
#' @return A value of `R8::Raven`.
#'
#' @keywords internal
#' @noRd
raven_from <- function(
  x,
  kind,
  rownames_to,
  drop_rownames,
  types,
  rules,
  reorder_levels,
  round_to_microsecond,
  verbosity
) {
  types <- check_types(types)
  if (!is.null(rules)) {
    rules <- as_rules(rules)
  }
  mode <- .Call(
    .r8_c_enter,
    verbosity,
    !is.null(types), # explicit
    reorder_levels,
    round_to_microsecond,
    FALSE, # remove_attributes
    FALSE # drop_members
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
  if (kind == "table") {
    if (!is.null(types)) {
      check_typed_columns(types, names(x))
    }
    if (!is.null(rownames_to) && rownames_to %in% names(x)) {
      r8_fail(
        "column_exists",
        argument = "rownames_to",
        name = rownames_to,
        of = "table",
        received = rownames_to
      )
    }
    res <- r8_table_to_raven(x, types, rules)
    if (!is.null(res)) {
      # A conversion without types and rules checks no cell and has no problem.
      if (
        (!is.null(types) || !is.null(rules)) && inherits(res, "r8_problems")
      ) {
        raven_error(res, as.list(x))
      }
      if (!is.null(rownames_to)) {
        # A table numbers its rows as a data frame's default row names.
        cols <- names(res)
        res <- r8set(
          res,
          stats::setNames(list(seq_len(nrow(res))), rownames_to),
          verbosity = 0L
        )
        res <- r8select(res, c(rownames_to, cols), verbosity = 0L)
      }
      .Call(.r8_c_inform, verbosity)
      return(res)
    }
  }
  given <- tabular_value(x)
  frame <- kind == "data_frame"
  if (!is.null(rownames_to)) {
    if (rownames_to %in% names(given[["columns"]])) {
      r8_fail(
        "column_exists",
        argument = "rownames_to",
        name = rownames_to,
        of = "table",
        received = rownames_to
      )
    }
    # A value without row names numbers its rows as a data frame's default
    # row names; the check of the columns refuses vectors of several lengths.
    cols <- given[["columns"]]
    rn <- if (frame && .row_names_info(x) > 0L) {
      attr(x, "row.names", exact = TRUE)
    } else if (frame) {
      seq_len(nrow(x))
    } else {
      seq_len(if (length(cols) == 0L) 0L else NROW(cols[[1L]]))
    }
    given[["columns"]] <- c(stats::setNames(list(rn), rownames_to), cols)
  } else if (frame && !drop_rownames) {
    check_rownames(x)
  }
  if (!is.null(types)) {
    check_typed_columns(types, names(given[["columns"]]))
  }
  res <- r8_table_new(
    given[["columns"]],
    "R8::Raven",
    given[["own"]],
    given[["facts"]],
    types,
    rules
  )
  if (inherits(res, "r8_problems")) {
    raven_error(res, given[["columns"]])
  }
  .Call(.r8_c_inform, verbosity)
  res
} # /R8::raven_from


# %% raven_of_list ----
#' A raven of a named list of columns, R8's impl of `From("list")` for Raven
#'
#' The core decides whether the list holds columns, each named once
#' (`r8_list_columns()`): a list of lists is refused (`list_of_records`), and a
#' list with an element without a name (`list_without_names`). The check of the
#' columns then refuses vectors of several lengths (`column_length`), a name
#' repeated (`duplicate_column`), and a column of another kind (`column_type`).
#' `r8convert(x, Raven)` calls it.
#'
#' @param x A list without a class.
#'
#' @return A value of `R8::Raven`; signals `r8_argument_error` for the shape of
#'   the list and `r8_value_error` for its columns.
#'
#' @keywords internal
#' @noRd
raven_of_list <- function(x) {
  shape <- unwrap(.Call(wrap__r8_list_columns, x, "x"))
  res <- r8_table_new(x, "R8::Raven", FALSE, NULL, NULL, NULL)
  if (inherits(res, "r8_problems")) {
    raven_error(res, x)
  }
  res
} # /R8::raven_of_list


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


# %% check_typed_columns ----
#' Refuse an argument `types` of r8to_raven() that names no column of its table
#'
#' @param types Named list: From `check_types()`.
#' @param columns Character: The names of the table's columns.
#'
#' @return `NULL`, invisibly; signals `r8_value_error` (`unknown_column`).
#'
#' @keywords internal
#' @noRd
check_typed_columns <- function(types, columns) {
  for (k in setdiff(names(types), columns)) {
    r8_fail("unknown_column", name = k, fields = columns)
  }
  invisible(NULL)
} # /R8::check_typed_columns


# %% raven_error ----
#' The error of r8to_raven() for the problems of the columns given
#'
#' @param res Object of class `r8_problems`: The problems.
#' @param columns Named list: The columns given.
#'
#' @return Signals `r8_value_error`.
#'
#' @keywords internal
#' @noRd
raven_error <- function(res, columns) {
  construct_error(
    res,
    "R8::Raven",
    "",
    inputs = columns,
    table = TRUE,
    flags = "raven"
  )
} # /R8::raven_error


# %% table_result ----
#' The result of an operation on a table
#'
#' @param res The value, or what refuses it: an `r8_refused` holds the record
#'   that the binding words, the refusal of a computation over the columns of
#'   `x` with its key columns in `by` (`calc_refused()`), or, in `refused`, the
#'   value of a source of a setting that is not of the setting's type
#'   (`refuse_source()`); an `r8_problems` with `argument` holds the problems of
#'   an argument that is not of its type, and another `r8_problems` those of
#'   the result's value, with `context`, the facts of their message of a body
#'   in Rust: `inputs`, `assign_op`, `flags`, `column`, and `table`, as
#'   `construct_error()` takes them, and `type_name`, the type of the result,
#'   a new table of these columns; without `type_name`, the columns of the
#'   type of `x`.
#' @param x The table.
#'
#' @return `res`; signals the condition of the refusal.
#'
#' @keywords internal
#' @noRd
table_result <- function(res, x) {
  if (inherits(res, "r8_refused")) {
    calc_refused(res, x, res[["by"]])
    refuse_source(res)
    require_current(x)
    r8_raise(res[["record"]])
  }
  if (inherits(res, "r8_problems")) {
    if (!is.null(res[["argument"]])) {
      refuse_argument_problems(res[["argument"]], res)
    }
    context <- res[["context"]]
    type_name <- context[["type_name"]]
    construct_error(
      res,
      type_name %||% value_type(x),
      "",
      inputs = context[["inputs"]],
      assign_op = context[["assign_op"]],
      flags = context[["flags"]],
      column = context[["column"]],
      column_of = if (!is.null(context) && is.null(type_name)) value_type(x),
      table = isTRUE(context[["table"]])
    )
  }
  res
} # /R8::table_result


# %% calc_site_failed ----
#' Raise the error of a call of a compiled body in a computed column
#'
#' Called by the calling handler of R's errors of a batch of calls of compiled
#' bodies that a computed column makes, which R8's C code establishes once
#' around the batch (`r8_with_sites_named()` in `view.c`), for an error inside a
#' call's `R8Api.protect`: the error names the column, the function, and the
#' group of the call; the binding holds the jump and continues it.
#'
#' @param cnd The condition of the error.
#' @param site Integer: The place of the call among the binding's calls of
#'   compiled bodies (`r8_call_site()`).
#'
#' @return `NULL`, invisibly, where no call runs at `site`; otherwise signals
#'   `calc_call_failed`, whose parent is `cnd`.
#'
#' @keywords internal
#' @noRd
calc_site_failed <- function(cnd, site) {
  site <- r8_call_site(site)
  if (is.null(site)) {
    return(invisible(NULL))
  }
  r8_fail(
    "calc_call_failed",
    column = site[["column"]],
    called = site[["function"]],
    table = site[["table"]],
    by = site[["by"]],
    row = site[["first_row"]],
    no_rows = FALSE,
    cause_code = cnd[["code"]],
    cause = cnd[["headline"]] %||% conditionMessage(cnd),
    cause_hint = cause_hint(cnd),
    data = list(parent = cnd)
  )
} # /R8::calc_site_failed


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
      cause = no_value[["cause"]],
      no_rows = isTRUE(no_value[["no_rows"]])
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
#' Runs the calls in order through the loop of the parameters that they give
#' (`calls_loop()`). A call whose arguments R8 checked runs the function's
#' closure that receives checked arguments, its attribute `r8_prechecked`,
#' which checks the result; another runs `f`, which checks its arguments and
#' its result. The binding calls it with the handlers of R's conditions and
#' R's restarts around the table function visible (`call_in_r()` in
#' `r/src/rust/src/typed_calls.rs`): the error of a call raises
#' `calc_call_failed` where it occurs (`calls_failed()`), and the binding
#' holds its jump, and any other jump out of the calls, such as the user's
#' interrupt, until its Rust frames have returned, then continues it.
#'
#' @param f Function: The typed function.
#' @param args List: For each parameter that the calls give, by name, the list
#'   of its argument in each call.
#' @param checked Logical: For each call, whether R8 checked its arguments.
#' @param site List: The facts of the calls for the error of one
#'   (`calls_failed()`).
#'
#' @return A list of the value of each call.
#'
#' @keywords internal
#' @noRd
call_typed_function <- function(f, args, checked, site) {
  calls_loop(names(args))(f, attr(f, "r8_prechecked"), args, checked, site)
} # /R8::call_typed_function


# %% calls_loop ----
# The loops of `calls_loop()`, by the parameters that their calls give.
.r8_calls_loops <- new.env(parent = emptyenv())

#' The loop of the calls of a typed function that give the parameters `params`
#'
#' A function of `f`, the typed function; `u`, its closure that receives
#' checked arguments; `args`; `checked`; and `site`, as `call_typed_function()`
#' takes them. Its loop calls `u` or `f` with the argument of each parameter at
#' the call's place, by name, inside one `withCallingHandlers()`: the error of
#' a call raises `calc_call_failed` from the handler, while the call's frames
#' are on the stack (`calls_failed()`), and a message of a call clears the
#' progress line before R writes it. The function is made once for each list
#' of parameters and kept in `.r8_calls_loops`, so that R compiles it once.
#'
#' @param params Character: The names of the parameters, in order.
#'
#' @return Function.
#'
#' @keywords internal
#' @noRd
calls_loop <- function(params) {
  id <- paste0("calls", paste0("/", nchar(params), ":", params, collapse = ""))
  loop <- .r8_calls_loops[[id]]
  if (!is.null(loop)) {
    return(loop)
  }
  given <- lapply(seq_along(params), function(j) {
    call("[[", call("[[", quote(args), j), quote(i))
  })
  names(given) <- params
  body <- bquote({
    out <- vector("list", length(checked))
    i <- 0L
    frame <- sys.nframe()
    withCallingHandlers(
      {
        for (i in seq_along(checked)) {
          value <- if (checked[[i]]) {
            .(as.call(c(quote(u), given)))
          } else {
            .(as.call(c(quote(f), given)))
          }
          # `out` holds NULL where no value is assigned.
          if (!is.null(value)) {
            out[[i]] <- value
          }
        }
        out
      },
      error = function(cnd) calls_failed(cnd, site, i, frame),
      message = function(cnd) r8_progress_clear()
    )
  })
  loop <- as.function(
    c(alist(f = , u = , args = , checked = , site = ), body),
    envir = topenv(environment())
  )
  assign(id, loop, envir = .r8_calls_loops)
  loop
} # /R8::calls_loop


# %% calls_failed ----
#' Raise the error of a call of a typed function whose body is R code
#'
#' The calling handler of R's errors of the loop of the calls
#' (`calls_loop()`): clears the progress line, reports the call's place and
#' message to the binding, which records the call as the failure of the
#' computation (`r8_calls_raised()`), and raises `calc_call_failed`, which
#' names the column, the function, and the group of the call, with `cnd` as
#' its parent. The error is raised while the frames of the call are on R's
#' stack, so that `traceback()`, `options(error = )`, and the calling handlers
#' around the table function see the failing line of the body; its call is
#' the user's call of the table function, from the loop's frame
#' (`user_frame()`).
#'
#' @param cnd The condition of the error.
#' @param site List: The facts of the calls, as the binding passes them:
#'   `id`, the loop's slot; `column`; `function`, the qualified name; `table`;
#'   `by`, the key columns; `rows`, the first row of each call's group from 1;
#'   and `no_rows`, whether the calls are over no rows.
#' @param i Integer: The place of the call among the calls.
#' @param frame Integer: The frame of the loop.
#'
#' @return Does not return.
#'
#' @keywords internal
#' @noRd
calls_failed <- function(cnd, site, i, frame) {
  r8_progress_clear()
  r8_calls_raised(site[["id"]], i, conditionMessage(cnd))
  record <- r8_message(
    "calc_call_failed",
    list(
      column = site[["column"]],
      called = site[["function"]],
      table = site[["table"]],
      by = site[["by"]],
      row = site[["rows"]][[i]],
      no_rows = isTRUE(site[["no_rows"]]),
      cause_code = cnd[["code"]],
      cause = cnd[["headline"]] %||% conditionMessage(cnd),
      cause_hint = cause_hint(cnd)
    ),
    "error"
  )
  r8_raise(record, data = list(parent = cnd), frame = frame)
} # /R8::calls_failed


# %% call_failure ----
#' The condition of a call of a typed function whose compiled body failed
#'
#' The condition that a direct call raises: for an error or a panic of the body,
#' `compiled_abort()`'s; for a result that the return type refuses,
#' `result_abort()`'s; for `R8_UNWIND` without a caught jump, the core's record
#' of the code `internal`, as `r8_compiled_returned()` raises it. The body does
#' not run again.
#'
#' @param qname Character: The typed function's qualified name.
#' @param kind Character \{"compiled", "result", "unwound"\}: What the body
#'   returned.
#' @param payload For `"compiled"`, a list of the body's `code` and `message`;
#'   for `"result"`, the problems, of class `r8_problems`, or the text of an
#'   error of the check; for `"unwound"`, the record of the error, the code
#'   `internal`.
#'
#' @return An `r8_call_failed` of the condition and its message.
#'
#' @keywords internal
#' @noRd
call_failure <- function(qname, kind, payload) {
  cnd <- tryCatch(
    switch(
      kind,
      compiled = compiled_abort(payload[["code"]], payload[["message"]]),
      result = if (is.character(payload)) {
        r8_fail("internal_result", qname = qname, cause = payload)
      } else {
        result_abort(qname, "", payload)
      },
      unwound = r8_raise(payload)
    ),
    error = identity
  )
  structure(
    list(condition = cnd, message = conditionMessage(cnd)),
    class = "r8_call_failed"
  )
} # /R8::call_failure


# %% table_of ----
#' Check that an object is an R8 table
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
  # R8's C routine reads `i` and `j` from this frame, and checks `x`, then
  # `drop` and `...`, then the indexes (`refuse_read()`). A missing index
  # passes R's missing argument, so that `NULL` is the empty index.
  .Call(
    .r8_c_get_cells,
    x,
    !isFALSE(drop) || ...length() > 0L,
    nargs() - !missing(drop),
    if (missing(i)) quote(expr = ) else substitute(i),
    if (missing(j)) quote(expr = ) else substitute(j),
    environment()
  )
} # /R8::[.r8_table


# %% refuse_read ----
#' Signal why a read of a table is refused
#'
#' Evaluated by R8's C routine `get_cells` in the frame of `[.r8_table`, in the
#' order of its checks: an `x` that is no R8 value, then `drop` or `...`, then
#' a `rule()` as the one index of `x[i]`.
#'
#' @param dropped Logical: Whether the read gives `drop` other than `FALSE` or
#'   an argument of `...`.
#' @param x The object read.
#' @param cols The index of `x[i]`, a `rule()`; `NULL` for the other refusals.
#'
#' @return Does not return; signals the refusal.
#'
#' @keywords internal
#' @noRd
refuse_read <- function(dropped, x, cols = NULL) {
  if (!is.null(cols)) {
    r8_fail("rule_after_comma", received = cols)
  }
  if (!is_value(x)) {
    r8_fail("value_without_identity", received = x)
  }
  r8_fail("drop_of_table")
} # /R8::refuse_read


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
#' @param form Character: The form of the index that the error gives: `"rule"`
#'   for an index of rows, and for an index of columns `"list"` (`x[i]`),
#'   `"matrix"` (`x[, j]`), or `"names"` (the names alone), which the core
#'   writes (`IndexForm`).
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
      r8_fail(
        "index_reads_column",
        names = lost,
        form = form,
        code = if (identical(form, "rule")) {
          paste(deparse(e, width.cutoff = 60L), collapse = " ")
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
#' force the argument of a parameter declared with `columns_of`, or an index of
#' a table's read or write, whose expression holds a name that is a column of
#' the table (`naming_value()` and `index_forced()` in `r/src/view.c`): where
#' that name is no variable where the argument is evaluated, raises
#' `index_reads_column`, whose form is the names alone, or, for the parameter
#' `rule`, which takes a `rule()` in every function of R8, and for the rows of
#' an index, a rule of the argument's code, or, for the columns of a read's
#' index, `index`; otherwise returns, and R raises its own error.
#'
#' @param cond The condition raised.
#' @param e Language object: The argument as written.
#' @param x The table whose columns the argument names.
#' @param env Environment: Where the argument is evaluated.
#' @param arg Character: The parameter, or "rule" for the rows of an index.
#' @param index Character or `NULL`: The form of the columns of a read's index,
#'   "list" for `x[i]` and "matrix" for `x[, j]`, which the core writes
#'   (`IndexForm`).
#'
#' @return `NULL`, invisibly, where the error is R's; otherwise does not return.
#'
#' @keywords internal
#' @noRd
columns_hint <- function(cond, e, x, env, arg, index = NULL) {
  if (inherits(cond, "r8_error")) {
    return(invisible(NULL))
  }
  names <- index_names(e)
  names <- names[names %in% base::names(x)]
  lost <- names[!vapply(names, exists, NA, envir = env)]
  if (length(lost) == 0L) {
    return(invisible(NULL))
  }
  rule <- identical(arg, "rule")
  r8_fail(
    "index_reads_column",
    names = lost,
    form = index %||% if (rule) "rule" else "names",
    code = if (rule) paste(deparse(e, width.cutoff = 60L), collapse = " "),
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
#' @param x An R8 table.
#' @param rule A [rule()] without `when`. Its `id` and `description` are not read.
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
#'   the message of the rules of `x` that the result leaves (`rules_dropped`)
#'   and, for `r8filter()`, of the aggregates of `rule` whose value is missing
#'   (`rule_aggregate_na`).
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
#' @section Missing aggregates:
#' An aggregate of `rule` without `na.rm = TRUE`, such as `mean(age)`, is
#' missing where its column holds a missing cell, and a comparison with it is
#' missing in every row. `r8filter()` and `x[rule, ]` then state each such
#' aggregate outside `is.na()`, its columns, and the rows that the rule keeps
#' in one message (`rule_aggregate_na`, of the condition class `r8_cost`),
#' with the aggregate with `na.rm = TRUE` as the suggestion.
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
r8filter <- function(
  x = arg(type_dyn(Table), description = "An R8 table."),
  rule = arg(
    description = "A `rule()` without `when`, true for the rows that the result keeps.",
    columns_of = "x"
  ),
  ...,
  n_threads = arg(
    type_integer(min = 1L),
    NULL,
    description = TABLE_DESCRIPTIONS[["n_threads"]]
  ),
  verbosity = arg(
    type_integer(min = 0L, whole_doubles = TRUE),
    1L,
    description = TABLE_DESCRIPTIONS[["verbosity_filter"]]
  )
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  rust()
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
    description = TABLE_DESCRIPTIONS[["verbosity_rules"]]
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
    return_type = quote(type_dyn(Table)),
    dry_run = quote(rust())
  ),
  drop_names = list(
    name = "drop_names",
    description = "A table without the columns named.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(rust())
  ),
  select_each = list(
    name = "select_each",
    description = "The columns of a table that an each() value selects.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(rust())
  ),
  drop_each = list(
    name = "drop_each",
    description = "A table without the columns that an each() value selects.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(rust())
  ),
  r8join = list(
    name = "join",
    description = "The rows of two tables whose keys are equal, paired.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(rust()),
    explain = quote(rust())
  ),
  r8join_asof = list(
    name = "join_asof",
    description = "Each row of a table paired with the rows of another of the same keys whose ordered value is the nearest before or after its own.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(rust()),
    explain = quote(rust())
  ),
  r8join_overlap = list(
    name = "join_overlap",
    description = "Each point of one table paired with the intervals of another of the same keys that hold it.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(rust()),
    explain = quote(rust())
  ),
  r8filter = list(
    name = "filter",
    description = "The rows of a table where a rule is true.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(rust())
  ),
  r8summarize = list(
    name = "summarize",
    description = "One row for each group of a table's rows by its keys, of the keys and the entries' summaries.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(rust()),
    explain = quote(rust())
  ),
  r8set = list(
    name = "set",
    description = "A table with columns added or replaced, each a vector or computed by a calc() value.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(rust()),
    explain = quote(rust())
  ),
  r8rename = list(
    name = "rename",
    description = "A table with columns under new names.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(rust())
  ),
  r8clean_names = list(
    name = "clean_names",
    description = "A table with the names of its columns cleaned in a style.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(rust())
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
    dry_run = quote(rust()),
    explain = quote(rust())
  ),
  map_columns = list(
    name = "map_columns",
    description = "One row for each group of a table's rows by its keys, of the keys and a calc() value or a typed function of each other column.",
    return_type = quote(type_dyn(Table)),
    dry_run = quote(rust()),
    explain = quote(rust())
  )
)


# %% .r8_companions ----
# The companions of R8's typed functions and generics, by the function's name
# in R8's namespace: `fn`, the function; `dry_run` and `explain`, its
# companions, or `NULL`. `declare_map()`, `declare_own()`, and
# `declare_selections()` fill it at load.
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
  # The functions through which a body in Rust calls the typed functions of an
  # expression, the progress hook, R8's lines, the facts of the console that
  # draws the progress line, and R8's plan of a run.
  r8_register_callers(list(
    call = call_typed_function,
    settle = call_failure,
    register = register_records,
    hook = hook_call,
    say = map_line,
    inform = r8_inform,
    unwound = progress_unwound,
    console = progress_console,
    plan = plan_of
  ))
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
  # The body of `f` is `{ check; body }`, or the call of the routine `native`,
  # under the refusal of `...` where `f` has one (`make_function()`).
  replaced <- function(e) {
    if (in_rust && routine_called(e) == ".r8_c_native") {
      e[[2L]] <- quote(.r8_c_companion)
      e[[5L]] <- which
      return(e)
    }
    if (!in_rust && routine_called(e[[2L]]) == ".r8_c_check") {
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


# %% companion_run ----
#' Run a call with its function's companion in place of the function
#'
#' Evaluates the call `e` as written, in a frame whose parent is `env` and in
#' which the call's function name is an active binding: its first lookup, the
#' call's own, gives the companion `which` of the function (`companion_of()`),
#' and each later lookup gives the function, so that a call of the same
#' function in an argument runs as written. A call of `pkg::name` runs as a
#' call of `name`. The companion evaluates the arguments, so that a table
#' function in an argument runs, and signals what the call would change or the
#' call's plan. The binding's collector of plans pauses while the call runs, so
#' that a benchmark records no plan of it or of its arguments.
#'
#' @param e Call: The call, unevaluated.
#' @param env Environment: The caller's frame, where the call's names are
#'   found.
#' @param which Character \{"dry_run", "explain"\}: The companion.
#'
#' @return The condition that the companion signals: of class `r8_dry_run` or
#'   `r8_explained`; refuses a call of a function without the companion
#'   (`refuse_companion()`).
#'
#' @keywords internal
#' @noRd
companion_run <- function(e, env, which) {
  head <- if (is.call(e)) e[[1L]]
  if (
    is.call(head) &&
      (identical(head[[1L]], as.name("::")) ||
        identical(head[[1L]], as.name(":::")))
  ) {
    head <- head[[3L]]
  }
  if (!is.name(head)) {
    refuse_companion(which, e)
  }
  fn <- eval(e[[1L]], env)
  run <- companion_of(fn, which)
  if (is.null(run)) {
    refuse_companion(which, e)
  }
  frame <- new.env(parent = env)
  first <- TRUE
  makeActiveBinding(
    head,
    function() {
      if (first) {
        first <<- FALSE
        return(run)
      }
      fn
    },
    frame
  )
  e[[1L]] <- head
  collected <- r8_bench_collect(FALSE)
  on.exit(r8_bench_collect(collected), add = TRUE)
  ended <- tryCatch(
    {
      eval(e, frame)
      NULL
    },
    r8_dry_run = identity,
    r8_explained = identity
  )
  if (is.null(ended)) {
    stop("the companion of `", as.character(head), "()` returned no condition")
  }
  ended
} # /R8::companion_run


# %% refuse_companion ----
#' Refuse a call that r8dry_run() or r8explain() takes and cannot run
#'
#' @param which Character \{"dry_run", "explain"\}: The companion.
#' @param e The call, as written.
#'
#' @return No return: raises `r8dry_run_call` or `explain_call`.
#'
#' @keywords internal
#' @noRd
refuse_companion <- function(which, e) {
  if (identical(which, "dry_run")) {
    r8_fail("r8dry_run_call", call = e)
  }
  r8_fail("explain_call", received = e)
} # /R8::refuse_companion


# %% with_companions ----
#' A method of a generic of R8 with its companions
#'
#' @param method Function: The method.
#' @param dry_run,explain Optional functions: Its companions, of the method's
#'   parameters, which `generic_companion()` calls in its place.
#'
#' @return `method`, with the companions as the attribute `r8_companions`.
#'
#' @keywords internal
#' @noRd
with_companions <- function(method, dry_run = NULL, explain = NULL) {
  attr(method, "r8_companions") <- list(dry_run = dry_run, explain = explain)
  method
} # /R8::with_companions


# %% method_companion ----
#' The companion of the method that a generic found
#'
#' @param m Function: The method, as the generic finds it.
#' @param which Character \{"dry_run", "explain"\}: The companion.
#'
#' @return The companion (`with_companions()`); refuses the call of the
#'   generic, the caller's, where the method has none.
#'
#' @keywords internal
#' @noRd
method_companion <- function(m, which) {
  companion <- attr(m, "r8_companions", exact = TRUE)[[which]]
  if (is.null(companion)) {
    refuse_companion(which, sys.call(-1L))
  }
  companion
} # /R8::method_companion


# %% generic_companion ----
#' The companion of a generic of R8
#'
#' The closure of the formals and the body of the generic `g`, in which the
#' method that the generic finds gives way to its companion `which`
#' (`method_companion()`), called with the generic's arguments: the generic's
#' checks run, and the companion signals in place of the method's result.
#'
#' @param g An `r8_generic`.
#' @param which Character \{"dry_run", "explain"\}: The companion.
#'
#' @return Function.
#'
#' @keywords internal
#' @noRd
generic_companion <- function(g, which) {
  ns <- asNamespace("R8")
  routines <- c(".r8_c_call", ".r8_c_find", ".r8_c_find2", ".r8_c_find3")
  # The call of the routine that finds the method (`make_generic()`).
  finds <- function(e) routine_called(e) %in% routines
  replaced <- function(e) {
    if (finds(e)) {
      return(as.call(list(
        call("$", ns, as.name("method_companion")),
        e,
        which
      )))
    }
    for (i in seq_along(e)) {
      if (is.call(e[[i]])) {
        e[[i]] <- replaced(e[[i]])
      }
    }
    e
  }
  as.function(c(formals(g), replaced(base::body(g))), envir = environment(g))
} # /R8::generic_companion


# %% [<-.r8_table ----
#' Replace cells of a table
#'
#' `x[i, j] <- value` writes `value` to the rows `i` of each column that `j`
#' names, as `x$a[i] <- value` writes it for each column `a`. Each column keeps
#' its type, and the new columns are checked against their types and the rules
#' that read them, once. `i` is missing for every row, row positions, a logical
#' vector of the rows, or a [rule()]; `j` names columns that the table has, or
#' gives their positions; `value` has one element, or one for each row of `i`.
#' Whole doubles for an integer column are stored as integers, integers for a
#' double column as doubles, and texts that name levels of a factor column as
#' those levels, each with a message; a text that names no level is refused
#' with the levels and the nearest one. A logical `NA` is a missing cell of any
#' column. `NULL` in `i` or `j` is the empty index, as `integer(0)` is:
#' `x[NULL, j] <- value` and `x[i, NULL] <- value` write no cell and give `x`.
#' `x[names] <- list(...)` replaces whole columns.
#'
#' `x$a[i] <- value` first runs R's replacement of the column's class, such as
#' `[<-.factor`, and then writes the whole column: `z$ward[1] <- "Nowhere"`
#' stores `NA` with R's warning "invalid factor level, NA generated", which a
#' required column then refuses as a missing value, where
#' `z[1, "ward"] <- "Nowhere"` is refused as a text that names no level.
#'
#' A column that the table lacks, `x[i, ] <- value` without `j`, and a matrix
#' index, `x[m] <- value`, are refused, as is a value of another length.
#'
#' @param x An R8 table.
#' @param i The rows.
#' @param j The columns.
#' @param ... Not used.
#' @param value The new cells.
#'
#' @return The table, with the cells replaced.
#'
#' @examples
#' r <- Raven(n = c(1L, 2L, 3L), w = c(60, 72, 81))
#' r[2, "n"] <- 20L
#' r[c(1, 3), c("n", "w")] <- NA
#' r[rule(w > 70), "w"] <- 70
#' r
#' @rdname table_cells
#' @export
`[<-.r8_table` <- function(x, i, j, ..., value) {
  if (nargs() == 4L && !missing(j)) {
    # R8's C routine reads `x`, `i`, `j`, and `value` from this frame.
    return(.Call(
      .r8_c_set_cells,
      if (missing(i)) quote(expr = ) else substitute(i),
      environment()
    ))
  }
  if (nargs() > 3L || (!missing(i) && is.matrix(i))) {
    r8_fail("cells_set_of_table")
  }
  NextMethod()
} # /R8::[<-.r8_table


# %% refuse_cells ----
#' Signal why a write of cells of a table is refused
#'
#' Evaluated by R8's C routine `set_cells` in the frame of `[<-.r8_table`.
#'
#' @param x The object of `x[i, j] <- value`.
#' @param j The columns.
#' @param value The new cells.
#' @param res The result of `r8_set_cells()` for `x`, other than a value: an
#'   `r8_refused`, or the `r8_problems` of the new columns; unread where `x` is
#'   not an R8 value.
#'
#' @return Does not return; signals `r8_value_error`.
#'
#' @keywords internal
#' @noRd
refuse_cells <- function(x, j, value, res) {
  if (!is_value(x)) {
    r8_fail("value_without_identity", received = x)
  }
  unwrap(res)
  cols <- if (is.character(j)) j else names(x)[j]
  construct_error(
    res,
    value_type(x),
    "",
    inputs = structure(rep(list(value), length(cols)), names = cols),
    assign_op = "[,",
    assign_names = cols,
    column = if (length(cols) == 1L) cols,
    column_of = value_type(x)
  )
} # /R8::refuse_cells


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
#' @param x An R8 table.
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
#' Set the values, units, and descriptions of columns
#'
#' `r8set()` changes columns of a table and gives the changed table; `x` stays as
#' it is. A call sets the values of columns, what the table states of them, or
#' both:
#'
#' - `r8set(x, values)` sets values. A name in `values` that `x` has replaces that
#'   column, in its place; any other name adds a column after the others.
#' - `r8set(x, unit = , description = )` states the unit and the description of
#'   columns, and leaves their values as they are.
#'
#' @details
#' `values` is a list with one entry for each column, named by the column. An
#' entry is one of two kinds:
#'
#' - A vector with one element for each row: `r8set(x, list(smoker = c(TRUE,
#'   FALSE)))`. A vector of another length is refused, a single value included.
#' - An expression over the columns of `x`, [calc()]: `r8set(x, list(bmi =
#'   calc(weight / height^2)))`. Where every entry is an expression, [calcs()]
#'   writes the list: `r8set(x, calcs(bmi = weight / height^2))`.
#'
#' Every expression reads the columns of `x` as given. An expression that reads a
#' column made by another entry goes in a second call of `r8set()`.
#'
#' [r8drop()] removes columns, [r8rename()] renames them, and `as.list(y)` gives
#' the columns of another table `y` as `values`.
#'
#' @section Units and descriptions:
#' `unit` and `description` are character vectors named by columns: `r8set(x,
#' unit = c(weight = "kg", height = "m"))`. `NA` removes what the table states of
#' a column, and a column that the vector does not name keeps it. [r8columns()]
#' lists the units and the descriptions of a table.
#'
#' A column that receives new values loses its unit and its description, which
#' described the earlier values. An expression gives its column a unit where the
#' units of the columns that it reads determine one: a sum of columns in kg is in
#' kg, and a product or a quotient has no unit.
#'
#' The values are set first, then the units and the descriptions. One call
#' therefore converts a column and states its new unit:
#' `r8set(x, calcs(weight = weight * 1000), unit = c(weight = "g"))`. A unit that
#' differs from the one that the expression gives is refused (`unit_differs`).
#'
#' `of` names, for a column of texts, the column whose original texts it holds.
#' `R8.io::r8read_table(keep_text_in = "crp")` gives such a column: `crp.text`
#' holds the texts, such as `"<0.3"`, that `crp` cannot hold as numbers.
#'
#' @section Values of a group:
#' An aggregate, such as `mean(weight)` or `n()`, is computed over all rows, and
#' each row receives the result. With `by`, it is computed over the rows that
#' have the same values in the columns `by`: `r8set(x, calcs(change = weight -
#' mean(weight)), by = "patient")` gives the difference of each weight from the
#' mean of its patient. [r8summarize()] gives one row for each group instead.
#'
#' @section One expression for several columns:
#' An expression with [each()] gives one column for each column selected:
#' `r8set(x, calcs(log(each(c("a", "b")))))` adds `a_log` and `b_log`. With
#' `names`, the results take other names, or replace the columns that they are
#' computed from: `r8set(x, list(calc(log(each(c("a", "b"))), names = c("a",
#' "b"))))`. The section Names of [calc()] states how the results are named.
#'
#' @section The type of a column:
#' A column that `r8set()` replaces keeps its type, as an assignment `x$a <-
#' value` keeps it: a vector is checked against the column's type, whole
#' doubles for an integer column are stored as integers with a message, and a
#' vector of another type is refused. `types` states a new type, `r8set(x,
#' list(age = c(40.5, 52)), types = list(age = type_double()))`, and
#' `calc(type = )` the new type of an expression. A name of `types` that no
#' entry of `values` sets converts that column of `x` to the type:
#' `r8set(x, types = list(age = type_option(type_double())))` is
#' `r8set(x, list(age = x$age), types = list(age = type_option(type_double())))`,
#' with the same checks and messages. A column with missing values converts to
#' a type in [type_option()] alone. A column of texts converted to another kind
#' is refused; `R8.io::r8set_types()` reads texts as the values of their types.
#' A name of `types` that is neither a vector of `values` nor such a column is
#' refused (`types_without_vector`). A [calc()] of another kind
#' than the column it replaces, such as `age + 1` for an integer `age`, is
#' refused (`column_type_changed`): `age + 1L` keeps the integer, and
#' `calc(age + 1, type = type_double())` states the double. A column that the
#' call adds takes the type of its values.
#'
#' @section Tables of a declared type:
#' Where `x` is a value of a type of [new_table_type()], the result is a value of
#' the same type. The values of a column that the type declares are checked
#' against the declaration, which also states the column's unit and description:
#' a call that states them is refused (`facts_of_declared`), and so is an
#' expression in another unit than the declared one (`unit_differs`). A column
#' that the type does not declare is admitted where the type is `open`.
#' [r8to_raven()] gives a table whose columns take other types, units, and
#' descriptions: `r8set(r8to_raven(x), unit = c(dose = "mg"))`.
#'
#' @section Rules:
#' The new table satisfies the rules of its type and its own rules
#' (`r8to_raven(x, rules = )`): `r8set()` checks every rule that reads a column in
#' `values`, and refuses the call where a row violates one.
#'
#' @param x An R8 table.
#' @param values Optional List: The new values, named by columns, each a vector
#'   with one element for each row or a [calc()].
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param by Optional Character: The columns whose equal values form the groups
#'   over which aggregates are computed.
#' @param unit Optional named Character: The units of columns, by the names of the
#'   columns, UCUM codes by convention. `NA` removes a unit.
#' @param description Optional named Character: The descriptions of columns, by the
#'   names of the columns. `NA` removes a description.
#' @param of Optional named Character: The column whose original texts a column
#'   holds, by the names of the columns that hold the texts. `NA` removes it.
#' @param types Optional List: The new types of columns, field types named by
#'   the columns, such as `list(age = type_double())`: of a column that a
#'   vector of `values` adds or replaces, or of a column of `x` that no entry
#'   of `values` sets, whose values are converted to the type. A replaced
#'   column keeps its type otherwise.
#' @param n_threads Optional Integer [1, Inf): The threads that the work in Rust may
#'   use; `NULL` takes the setting `n_threads` ([r8setting()]), the option
#'   `r8.n_threads` or the built-in count. A result is the same for any number
#'   of threads.
#' @param reorder_levels Logical: If TRUE, a factor that has the levels of its
#'   declared type in another order is re-coded to the declared order, with a
#'   message (`levels_reordered`). If FALSE, it is refused (`levels_order`).
#' @param round_to_microsecond Logical: If TRUE, a date-time with a fraction of a
#'   microsecond is rounded to the nearest microsecond, a tie to the even count,
#'   with a message (`datetime_rounded`). If FALSE, it is refused
#'   (`not_microsecond`).
#' @param verbosity Integer [0, Inf): 0 writes no message. 1 writes one message
#'   that summarizes the conversions made to the values given, and one that
#'   names the typed functions with a body in R that an expression called
#'   (`calls_in_host`). 2 and above write a line for each conversion.
#'
#' @return A table of the type of `x`; `x` itself for a call that sets nothing.
#'
#' @seealso [r8columns()], [r8drop()], [r8rename()], and [r8summarize()].
#'
#' @examples
#' visits <- Raven(
#'   patient = c(1L, 1L, 2L),
#'   weight = c(60, 62, 82),
#'   height = c(1.62, 1.62, 1.80)
#' )
#'
#' # A vector adds a column, or replaces the column of that name.
#' r8set(visits, list(smoker = c(FALSE, FALSE, TRUE)))
#' r8set(visits, list(weight = c(60.5, 62, 82)))
#'
#' # A replaced column keeps its type; `types` states a new one.
#' r8set(visits, list(patient = c(1, 1, 2)))
#' r8set(visits, list(patient = c("a", "a", "b")), types = list(patient = type_character()))
#'
#' # `types` alone converts a column of `x` to the type.
#' r8set(visits, types = list(patient = type_double()))
#'
#' # An expression over the columns.
#' r8set(visits, calcs(bmi = weight / height^2))
#'
#' # The units of columns, without a change of their values.
#' visits <- r8set(visits, unit = c(weight = "kg", height = "m"))
#' r8columns(visits)
#'
#' # New values and their unit in one call.
#' r8set(visits, calcs(weight = weight * 1000), unit = c(weight = "g"))
#' r8set(
#'   visits,
#'   calcs(bmi = weight / height^2),
#'   unit = c(bmi = "kg/m2"),
#'   description = c(bmi = "Body mass index")
#' )
#'
#' # The difference of each weight from the mean of its patient.
#' r8set(visits, calcs(change = weight - mean(weight)), by = "patient")
#'
#' # One expression for two columns.
#' r8set(visits, calcs(log(each(c("weight", "height")))))
#'
#' @export
r8set <- function(
  x = arg(type_dyn(Table), description = "An R8 table."),
  values = arg(
    default = NULL,
    description = "The values of the columns: a list of vectors, each named by its column, and `calc()` values."
  ),
  ...,
  by = arg(
    type_vec(type_character(), unique = TRUE),
    NULL,
    description = "The key columns whose groups the aggregates of `calc()` entries are over.",
    columns_of = "x"
  ),
  unit = arg(
    default = NULL,
    description = "The units of columns, by the names of the columns; a missing one removes a unit."
  ),
  description = arg(
    default = NULL,
    description = "The descriptions of columns, by the names of the columns; a missing one removes a description."
  ),
  of = arg(
    default = NULL,
    description = "The column whose original texts each column holds, by the names of the columns that hold them; a missing one removes it."
  ),
  types = arg(
    default = NULL,
    description = "The new types of columns, a list of field types named by the columns, such as `list(age = type_double())`: of a column that a vector of `values` adds or replaces, or of a column of `x` that no entry of `values` sets, whose values are converted to the type; a replaced column keeps its type otherwise."
  ),
  n_threads = arg(
    type_integer(min = 1L),
    NULL,
    description = TABLE_DESCRIPTIONS[["n_threads"]]
  ),
  reorder_levels = arg(
    type_logical(),
    FALSE,
    description = "Re-codes a factor whose levels are its type's levels in another order to the declared order."
  ),
  round_to_microsecond = arg(
    type_logical(),
    FALSE,
    description = "Rounds a date-time below the microsecond to the nearest microsecond."
  ),
  verbosity = arg(
    type_integer(min = 0L, whole_doubles = TRUE),
    1L,
    description = "0 writes no message; 1 the summary of the changes of the values given and the calls of typed functions whose body is R code; 2 and above a line for each change."
  )
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  rust()
} # /R8::r8set


# %% r8rules ----
#' The rules of a declaration or of a value
#'
#' Gives the rules that `x` declares, or that the value `x` satisfies, in order,
#' as [rule()] values. The rules of a child of `extends` include those that it
#' inherits.
#'
#' The rules of an enum belong to its variants: `r8rules(Kernel@Rbf)` gives those
#' of one variant, and `r8rules(Kernel)` is refused (`rules_of_enum`) with the
#' variants to name. The rules of a variant that holds a struct,
#' `variant(of = S)`, are those of the struct.
#'
#' The rules of a table value are those that every row satisfies: the rules of
#' its type ([new_table_type()]), then its own. A raven made from `x` with
#' [r8to_raven()] holds the same rules in the same order, so
#' `r8rules(r8to_raven(x))` is `r8rules(x)` where `x` has every column that its
#' rules read.
#'
#' @param x A struct type, a table type, [type_table()], a variant of an enum, a
#'   typed function of [new_function()], a generic of [generic()], or a value of
#'   a struct, of an enum, or of a table.
#'
#' @return List of [rule()]: The rules, named by their IDs, `""` for a rule
#'   without one, and unnamed where no rule has an ID; `list()` where `x` has no
#'   rules. A declaration takes the list as its `rules`, and
#'   `r8to_raven(x, rules = )` sets it on a raven.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Interval <- new_struct(
#'   "Interval",
#'   fields = list(lo = type_double(), hi = type_double()),
#'   rules = list(ORDER = rule(lo <= hi, description = "lo is at most hi."))
#' )
#' r8rules(Interval)
#' Kernel <- new_enum("Kernel", variants = list(
#'   Linear = variant(),
#'   Rbf = variant(
#'     fields = list(gamma = type_double()),
#'     rules = list(POSITIVE = rule(gamma > 0))
#'   )
#' ))
#' r8rules(Kernel@Rbf)
#' bp <- r8to_raven(
#'   data.frame(sbp = c(120, 135), dbp = c(80, 85)),
#'   rules = list(PRESSURES = rule(dbp < sbp))
#' )
#' bp <- r8to_raven(bp, rules = c(r8rules(bp), list(rule(sbp < 300))))
#' names(r8rules(bp))
#' options(op)
#'
#' @export
r8rules <- function(x) {
  if (is_value(x)) {
    if (inherits(x, "r8_table")) {
      return(table_result(r8_table_rules(x), x))
    }
    require_current(x)
    return(type_rules(value_type(x), value_variant(x)))
  }
  if (inherits(x, "r8_enum_type")) {
    r8_fail(
      "rules_of_enum",
      type_name = attr(x, "r8_name"),
      variants = vapply(type_ir(x)[["variants"]], `[[`, "", "name"),
      received = x
    )
  }
  if (inherits(x, "r8_type")) {
    ensure_registered(x)
    return(type_rules(attr(x, "r8_name")))
  }
  if (inherits(x, "r8_variant_constructor")) {
    return(type_rules(attr(x, "r8_enum"), attr(x, "r8_variant")))
  }
  if (inherits(x, "r8_function")) {
    return(function_rules(x))
  }
  if (inherits(x, "r8_generic")) {
    trait <- attr(x, "r8_trait")
    return(
      r8_rules_of("method", trait, attr(x, "r8_method")) %||%
        r8_fail(
          "trait_unregistered",
          trait_name = trait,
          method = attr(x, "r8_method")
        )
    )
  }
  rules <- if (inherits(x, "r8_field_type")) r8_field_type_rules(x)
  if (is.null(rules)) {
    if (inherits(x, "r8_value")) {
      r8_fail("value_without_identity", received = x)
    }
    refuse_argument("x", x, "rules_holder")
  }
  rules
} # /R8::r8rules


# %% type_rules ----
#' The rules of a type
#'
#' @param qname Character: The qualified name of the type.
#' @param variant Optional character: The variant of an enum.
#'
#' @return List of `rule()` values; signals `type_object_not_loaded` for a type
#'   that neither the registry nor a loaded namespace holds.
#'
#' @keywords internal
#' @noRd
type_rules <- function(qname, variant = NULL) {
  rules <- r8_rules_of("type", qname, variant)
  if (is.null(rules)) {
    ensure_registered(type_object(qname))
    rules <- r8_rules_of("type", qname, variant)
  }
  rules
} # /R8::type_rules


# %% function_rules ----
#' The rules of a typed function
#'
#' @param f A typed function.
#'
#' @return List of `rule()` values; signals `function_unregistered` for a
#'   function that the registry does not hold and that has no record.
#'
#' @keywords internal
#' @noRd
function_rules <- function(f) {
  qname <- attr(f, "r8_function")
  rules <- r8_rules_of("function", qname, NULL)
  if (is.null(rules)) {
    record <- attr(f, "r8_record")
    if (is.null(record)) {
      unregistered_function_abort(qname)
    }
    register_records(list(record))
    rules <- r8_rules_of("function", qname, NULL)
  }
  rules
} # /R8::function_rules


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


# %% key_columns ----
#' The names of the key columns of a table
#'
#' @param x An R8 table.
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
#' descriptions, and a key keeps the column it is `of` (see [r8set()]) when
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
#' @param x An R8 table.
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
  x = arg(type_dyn(Table), description = "An R8 table."),
  aggregates = arg(
    description = "The entries, a list of calc() values, each named by the name of its column or unnamed."
  ),
  ...,
  by = arg(
    type_vec(type_character(), unique = TRUE),
    NULL,
    description = "The key columns whose groups the summaries are over.",
    columns_of = "x"
  ),
  n_threads = arg(
    type_integer(min = 1L),
    NULL,
    description = TABLE_DESCRIPTIONS[["n_threads"]]
  ),
  verbosity = arg(
    type_integer(min = 0L, whole_doubles = TRUE),
    1L,
    description = "0 writes no message; 1 the changes of the values given and the calls of typed functions whose body is R code; 2 and above a line for each change."
  )
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  rust()
} # /R8::r8summarize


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
#' In an interactive session, outside knitting, a map of a typed function at
#' `verbosity` 1 or more draws a progress line once it has run for 0.2 s: one
#' line on standard error, written over itself about every 0.05 to 0.2 s, with a
#' spinner, the calls done of their total of each open map, the elapsed time of
#' the outermost map, and the time left:
#' `| pkgr::cv_fold 2/5 > pkgr::fit 37/100 (0:12 elapsed, 0:41 left)`, in
#' ASCII; a UTF-8 session draws a spinner of braille dots and separates the maps
#' by U+203A, the single right-pointing angle quotation mark. A map called by
#' the typed function of another map adds its level after the outer map's. The
#' time left is the elapsed time times `(1 - p) / p`, where `p` is the fraction
#' done of the outermost map, each call in flight counted by the fraction done
#' of the map inside it. A line wider than the console shows the
#' time left alone, then leaves out the labels and then the levels of the outer
#' maps. The map's end, an error, and the user's interrupt clear the line, and
#' so does each message of R8; a map of a table that the user interrupts leaves
#' its last line above R's prompt. `verbosity = 0L` draws nothing, and
#' `options(r8.progress = FALSE)` turns the line off for the session. A session
#' that is not interactive, such as `Rscript`, a test, or a rendered document,
#' draws no line and writes the start and end lines of the section Messages.
#'
#' A host that sets the option `r8.progress` to a list of three functions
#' receives the progress of a map of a typed function in place of the line:
#' `begin(total, label, kind)`, which gives a handle, `update(handle, current)`,
#' and `end(handle, status)`, with the status `"completed"`, `"failed"`, or
#' `"aborted"`. The total is the calls of `f`, the label its name, and the kind
#' `"R8::map"`, the function's qualified name; on a table, the total is the
#' groups times the columns. `begin` is called once the map has run for 0.2 s,
#' so that a shorter map reports nothing, and `update` about every 0.05 to 0.2
#' s. A hook with the function `stages(handle, plan)` receives, before `end`,
#' the plan of the map's run, the `r8_plan` of [r8explain()] with each stage's
#' status and times, as [r8bench()] collects it.
#'
#' @section Messages:
#' At `verbosity` 1 or more, a map that takes longer than 0.2 s writes a start
#' line once it has run for 0.2 s and an end line when it completes, each with
#' the time and where the map runs, in Rust, in R, or both, by the bodies of its
#' typed functions; the end line states the wall time, the CPU time of the
#' process, and the threads that the map may use:
#' `2026-11-27 10:04:15 r8map(): completed in 3.3 s, CPU 3.2 s of 1 thread, in Rust [r8map]`.
#' A map that draws the progress line writes the end line alone. A map is
#' outer where no other map is open at its start, such as the map that the user
#' calls, and nested otherwise, such as a map that a typed function of another
#' map calls; a nested map writes its lines at no more than the verbosity of
#' the map that encloses it, so that `verbosity = 0L` silences the maps inside
#' the call. Each line is a message of the class `r8_progress`, of the code
#' `map_started` or `map_completed` (class `r8_info_map_started` or
#' `r8_info_map_completed`), which every handler sees and `suppressMessages()`
#' silences. The first start line and the
#' first end line of each kind (outer and nested) print in a top-level
#' command; the others are counted, and when the command ends, one line of
#' each kind states the end lines counted, with their wall time and CPU time:
#' `999 more nested maps of r8map() completed: 298 s, CPU 297 s [r8map]`, of
#' the code `map_completed_repeated`. The
#' progress line is written to standard error directly, and `verbosity = 0L`
#' or `options(r8.progress = FALSE)` turns it off. A hook in `r8.progress` with
#' a fourth function, `message(event)`, receives every line, as a list of
#' `level`, `phase` (`"start"` or `"end"`), `text`, `caller`, the qualified
#' name `"R8::map"`, and `time`; a hook without one receives `begin` and `end`
#' in their place.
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
#' @param x An R8 table.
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
#' Declare the generic r8map() and its methods
#'
#' The methods for a table call `map_columns()`, a typed function of R8 whose
#' body is in Rust, and the methods for a list or a vector `map_items()`. Each
#' method carries its companions (`with_companions()`), and `.r8_companions`
#' holds the generic's (`generic_companion()`).
#'
#' @param ns Environment: R8's namespace, after `declare_own()`.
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
        description = TABLE_DESCRIPTIONS[["n_threads"]]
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
  # A table's methods call `map_columns()`, whose body is in Rust.
  of_table <- function(x, f, by, args, n_threads, verbosity) {
    map_columns(x, f, by, args, n_threads, verbosity)
  }
  for (kind in list(host_class("r8_calc"), host_class("r8_function"))) {
    implement(r8map, Raven, kind) <- with_companions(
      of_table,
      dry_run = companion_of(map_columns, "dry_run"),
      explain = companion_of(map_columns, "explain")
    )
  }
  kinds <- list(
    "list",
    type_vec(type_logical()),
    type_vec(type_integer()),
    type_vec(type_double()),
    type_vec(type_character())
  )
  for (kind in kinds) {
    implement(r8map, kind, host_class("r8_function")) <- with_companions(
      map_items,
      dry_run = map_items_dry_run,
      explain = map_items_explain
    )
  }
  assign("r8map", r8map, envir = ns)
  .r8_companions[["r8map"]] <- list(
    fn = r8map,
    dry_run = generic_companion(r8map, "dry_run"),
    explain = generic_companion(r8map, "explain")
  )
  invisible(NULL)
} # /R8::declare_map


# %% map_columns ----
#' The map of a calc() value or a typed function over the columns of a table
#'
#' The method of `r8map()` for a table and a `calc()` value or a typed
#' function, a typed function of R8 whose body is in Rust (`OWN_FUNCTIONS`,
#' `MAP_COLUMNS` in `r/src/rust/src/table/map.rs`). A typed function `f` is
#' mapped as `calc(f(each()))`.
#'
#' @keywords internal
#' @noRd
map_columns <- function(
  x = arg(type_dyn(Table), description = "An R8 table."),
  f = arg(
    description = "A calc() value whose each() selects the columns mapped, or a typed function whose first parameter takes each column."
  ),
  by = arg(
    type_vec(type_character(), unique = TRUE),
    NULL,
    description = "The key columns whose groups the map is over.",
    columns_of = "x"
  ),
  args = arg(
    default = NULL,
    description = "`NULL`: the columns give every argument, and calc() writes the others."
  ),
  n_threads = arg(
    type_integer(min = 1L),
    NULL,
    description = TABLE_DESCRIPTIONS[["n_threads"]]
  ),
  verbosity = arg(
    type_integer(min = 0L, whole_doubles = TRUE),
    1L,
    description = "0 writes no message; 1 the start and the end of a map longer than 0.2 s, and the calls of typed functions whose body is R code."
  )
) {
  rust()
} # /R8::map_columns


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


# %% map_hook ----
#' The hook of the progress of maps, which a host draws
#'
#' @return The option `r8.progress` where it holds a hook, a list of the
#'   functions `begin(total, label, kind)`, which gives a handle,
#'   `update(handle, current)`, and `end(handle, status)`, and, optionally,
#'   `message(event)`, which takes R8's messages, and `stages(handle, plan)`,
#'   which takes the plan of the map's run; `NULL` where the option is `NULL`,
#'   its default, or `FALSE`, which turns the progress line off.
#'
#' @keywords internal
#' @noRd
map_hook <- function() {
  hook <- getOption("r8.progress")
  if (isFALSE(hook)) {
    return(NULL)
  }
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


# %% hook_call ----
#' A call of a function of the progress hook or of R8's messages
#'
#' The binding calls the hook of the option `r8.progress` and `.message()`
#' through it, as R code runs (`r/src/rust/src/progress.rs`).
#'
#' @param f Function: The function called.
#' @param ... Its arguments.
#'
#' @return A list of the value of `f`, or the condition of its error.
#'
#' @keywords internal
#' @noRd
hook_call <- function(f, ...) {
  tryCatch(list(f(...)), error = identity)
} # /R8::hook_call


# %% progress_unwound ----
#' End the progress of a map whose frame R leaves by a jump
#'
#' A map whose body is in Rust registers it on the exit of its frame once the
#' hook takes its progress. Where the map began the hook and did not end it
#' (`r8_progress_unwound()`), it calls the hook's `end` with `"failed"` where a
#' call failed by an error that R raised in place, after `stages` with the
#' plan of the run where the hook takes it, and with `"aborted"` for another
#' jump.
#'
#' @param frame Environment: The frame of the map's call.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
progress_unwound <- function(frame) {
  begun <- r8_progress_unwound(frame)
  if (is.null(begun)) {
    return(invisible(NULL))
  }
  if (!is.null(begun[["nodes"]])) {
    begun[["stages"]](
      begun[["handle"]],
      plan_of(begun[["nodes"]], begun[["call"]], begun[["functions"]])
    )
  }
  begun[["end"]](begun[["handle"]], begun[["status"]])
  invisible(NULL)
} # /R8::progress_unwound


# %% map_progress ----
#' The calls of a map over items, with its progress and its messages
#'
#' A map over items reports its calls at a stride that doubles while reports
#' come within 0.05 s and halves when they come after 0.2 s, and calls the
#' hook's `begin` at the first report after 0.2 s, so that a shorter map reports
#' nothing; `end` follows with `"completed"`, `"failed"` for an error, or
#' `"aborted"` for any other jump out of the map, such as the user's interrupt,
#' after `stages` with the plan of the run where the hook has `stages`.
#'
#' The map is open from its start to its end, at every verbosity
#' (`r8_map_open()`, `r8_map_close()`): outer where no other map is open at its
#' start and nested otherwise, and it writes its lines at its `verbosity`
#' capped by the verbosity of the map that encloses it, so that `verbosity = 0L`
#' silences the maps inside the call.
#'
#' At that verbosity 1 or more, a map writes a start line at its first report
#' after 0.2 s and an end line when it completes after 0.2 s, in the words of
#' `rtemis_r8::message`, each stating where the map runs, the end line with
#' the wall time, the CPU time of the process, and the threads. Each line is
#' a condition of R8 that every handler sees (`map_line()`): the hook's
#' `message(event)` takes it where the hook has one, and without a hook the
#' command's throttle prints the first line of each phase and kind (outer or
#' nested) and counts the other end lines into one line of each kind when the
#' command ends. A hook without `message` takes neither line; its `begin` and
#' `end` take their place. Without a hook, where the session draws
#' (`r8_progress_draw()`), the
#' progress line takes the place of the start line: each report after 0.2 s
#' draws it, and the map's exit, an error, a message, or the user's interrupt
#' clears it, before R writes the error, the message, or the interrupt; the
#' next report draws it again. Output of `cat()` to standard output is written
#' after the line.
#'
#' @param total Integer: The calls.
#' @param label Character: The name of the function mapped.
#' @param run Function: Of one argument, a function of no arguments that counts
#'   a call; gives the map's result.
#' @param verbosity Integer: The call's verbosity.
#' @param place List: Where the map runs (`map_place()`), evaluated for a
#'   message alone.
#' @param hook The hook (`map_hook()`).
#' @param plan_end Function: Of the map's status, which ends the plan of its
#'   run and gives it, a list of `nodes`, `call`, and `functions`, or `NULL`.
#'
#' @return The result of `run`.
#'
#' @keywords internal
#' @noRd
map_progress <- function(total, label, run, verbosity, place, hook, plan_end) {
  open <- r8_map_open(verbosity)
  on.exit(r8_map_close(open[["id"]]), add = TRUE)
  verbosity <- open[["verbosity"]]
  nested <- open[["nested"]]
  progress <- !is.null(hook)
  # `label` and `place` are evaluated only for a message or a hook.
  talk <- verbosity >= 1L && (is.null(hook) || is.function(hook[["message"]]))
  if (!progress && !talk) {
    return(run(function() NULL))
  }
  started <- proc.time()
  start <- started[["elapsed"]]
  last <- start
  done <- 0L
  stride <- 1L
  next_at <- 1L
  handle <- NULL
  begun <- FALSE
  said <- FALSE
  # Whether the map draws the progress line, keyed by its frame.
  frame <- environment()
  drawn <- FALSE
  say <- function(phase, fields, wall = 0, cpu = 0) {
    record <- r8_map_message(phase, c(list(label = label), place, fields))[[
      "record"
    ]]
    map_line(record, phase, nested, wall, cpu)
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
    if (progress && !begun) {
      handle <<- hook[["begin"]](total, label, "R8::map")
      begun <<- TRUE
    }
    if (talk && !said) {
      said <<- TRUE
      drawn <<- !progress &&
        r8_progress_draw(
          frame,
          label,
          total,
          done,
          now - start,
          progress_console()
        )
      if (!drawn) {
        say("start", list(items = total, calls = total))
      }
    } else if (drawn) {
      r8_progress_draw(frame, label, total, done, now - start, NULL)
    }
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
  # An error fails the map; any other jump out of it, as the user's interrupt
  # or an exiting handler, aborts it.
  status <- "aborted"
  on.exit(
    {
      if (drawn) {
        r8_progress_end(frame)
      }
      plan <- plan_end(status)
      if (begun) {
        # A map that completes reports its last calls.
        if (identical(status, "completed")) {
          hook[["update"]](handle, total)
        }
        if (!is.null(plan) && is.function(hook[["stages"]])) {
          hook[["stages"]](
            handle,
            plan_of(plan[["nodes"]], plan[["call"]], plan[["functions"]])
          )
        }
        hook[["end"]](handle, status)
      }
      took <- proc.time() - started
      if (talk && identical(status, "completed") && took[["elapsed"]] >= 0.2) {
        wall <- took[["elapsed"]]
        cpu <- took[["user.self"]] + took[["sys.self"]]
        say("end", list(wall = wall, cpu = cpu, threads = 1L), wall, cpu)
      }
    },
    add = TRUE
  )
  # The line is cleared before R writes an error, a message, or the
  # interrupt.
  out <- withCallingHandlers(
    run(step),
    error = function(cnd) {
      status <<- "failed"
      if (drawn) {
        r8_progress_clear()
      }
    },
    message = function(cnd) {
      if (drawn) {
        r8_progress_clear()
      }
    },
    interrupt = function(cnd) {
      if (drawn) {
        r8_progress_clear()
      }
    }
  )
  status <- "completed"
  out
} # /R8::map_progress


# %% progress_console ----
#' The facts of the session from which the binding decides whether it draws
#' the progress line
#'
#' The binding draws where the session is interactive and outside knitting
#' (`r/src/rust/src/progress.rs`), with the characters and the style of R8's
#' messages.
#'
#' @return List: `interactive`, `knitting`, `unicode` (`shows_unicode()`), and
#'   `style` (`message_style()`).
#'
#' @keywords internal
#' @noRd
progress_console <- function() {
  list(
    interactive = interactive(),
    knitting = isTRUE(getOption("knitr.in.progress")),
    unicode = shows_unicode(),
    style = message_style()
  )
} # /R8::progress_console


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
#' The calls are made in R. While `r8bench()` collects plans, or where the
#' progress hook takes the plan of the run, the binding times the call: the
#' plan of `rtemis_r8::plan::list_plan()`, whose `check` ends at the first
#' call and whose `call` stage ends with the last (`r8_items_plan()`).
#'
#' @keywords internal
#' @noRd
map_items <- function(x, f, by, args, n_threads, verbosity) {
  if (!is.null(by)) {
    r8_fail("by_of_items", received = x)
  }
  # A body in R runs on R's thread.
  threads_of(n_threads)
  sig <- map_signature(f, args)
  hook <- map_hook()
  run <- r8_items_plan(
    sig[["name"]],
    length(x),
    f,
    is.function(hook[["stages"]]),
    environment()
  )
  # The plan of the run, once ended; each end after the first gives `NULL`.
  ended <- NULL
  plan_end <- function(status, item = NULL, message = NULL) {
    if (!is.null(run)) {
      plan <- r8_items_plan_end(run, status, item, message)
      if (!is.null(plan)) {
        ended <<- plan
      }
    }
    ended
  }
  if (!is.null(run)) {
    on.exit(plan_end("aborted"), add = TRUE)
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
  failed <- function(cnd) {
    if (at == 0L) {
      return(invisible(NULL))
    }
    plan_end("failed", at, conditionMessage(cnd))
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
      function(step) {
        if (!is.null(run)) {
          r8_items_calls(run)
        }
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
        plan_end("completed")
        out
      },
      verbosity = verbosity,
      place = map_place("host", sig[["name"]]),
      hook = hook,
      plan_end = plan_end
    ),
    error = failed
  )
  names(out) <- names(x)
  out
} # /R8::map_items


# %% map_items_dry_run ----
#' The dry-run companion of map_items(), for r8dry_run()
#'
#' r8dry_run() describes the changes of a table, and refuses a map over a list
#' or a vector.
#'
#' @return No return: refuses `x`, which is not a table (`check_table()`).
#'
#' @keywords internal
#' @noRd
map_items_dry_run <- function(x, f, by, args, n_threads, verbosity) {
  check_table(x)
} # /R8::map_items_dry_run


# %% map_items_explain ----
#' The plan companion of map_items(), for r8explain()
#'
#' @return No return: signals the map's plan, with its checks.
#'
#' @keywords internal
#' @noRd
map_items_explain <- function(x, f, by, args, n_threads, verbosity) {
  if (!is.null(by)) {
    r8_fail("by_of_items", received = x)
  }
  threads_of(n_threads)
  sig <- map_signature(f, args)
  signal_explained(
    r8_list_plan("R8::map", sig[["name"]], length(x)),
    functions = stats::setNames(list(f), sig[["name"]])
  )
} # /R8::map_items_explain


# %% r8drop ----
# R8 declares the generic when it loads (`declare_selections()`).

#' Remove columns of a table
#'
#' `r8drop(x, columns)` gives a new table: `x` without the columns that `columns`
#' names. `x` is unchanged. [r8select()] names the columns to keep instead.
#'
#' `columns` is a character vector of names, or an [each()], which selects columns
#' by name, pattern, or type: `r8drop(x, each(base_type = "character"))`.
#'
#' @section The type of the result:
#' The result has the type of `x` where it holds every column that the type
#' requires, whatever the order of the columns; a rule of the type that reads an
#' optional column holds for a value without it. Otherwise it is a [Raven], whose
#' columns keep their types, units, and descriptions.
#'
#' A raven keeps the rules that read only columns that it holds. A message names
#' each rule that is left out (`rules_dropped`).
#'
#' @param x An R8 table.
#' @param columns Character, or an [each()]: The columns to remove, each named
#'   once.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param verbosity Integer [0, Inf): 0 writes no message, and 1 and above name
#'   the rules that the result leaves out.
#'
#' @return A table of the type of `x`, or a [Raven].
#'
#' @seealso [r8select()], [r8set()], and [r8rename()].
#'
#' @examples
#' visits <- Raven(patient = 1:2, weight = c(60, 82), note = c("a", "b"))
#' r8drop(visits, "note")
#' r8drop(visits, each(base_type = "double"))
#'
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
    description = TABLE_DESCRIPTIONS[["verbosity_rules"]]
  )
) {
  rust()
} # /R8::drop_names


# %% declare_selections ----
#' Declare the generics r8select() and r8drop() and their methods
#'
#' Each dispatches on `x` and `columns`: a character vector names the columns,
#' and an `each()` value selects them (`select_each()`, `drop_each()`). Each
#' method carries the dry-run companion of the typed function that it calls
#' (`with_companions()`), and `.r8_companions` holds each generic's
#' (`generic_companion()`).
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
  implement(r8select, Raven, type_vec(type_character())) <- with_companions(
    function(x, columns, verbosity) select_names(x, columns, verbosity),
    dry_run = companion_of(select_names, "dry_run")
  )
  implement(r8select, Raven, host_class("r8_each")) <- with_companions(
    function(x, columns, verbosity) select_each(x, columns, verbosity),
    dry_run = companion_of(select_each, "dry_run")
  )
  r8drop <- generic(
    "drop",
    params_of(),
    description = "A table without the columns named, or selected by each().",
    dispatch = c("x", "columns")
  )
  implement(r8drop, Raven, type_vec(type_character())) <- with_companions(
    function(x, columns, verbosity) drop_names(x, columns, verbosity),
    dry_run = companion_of(drop_names, "dry_run")
  )
  implement(r8drop, Raven, host_class("r8_each")) <- with_companions(
    function(x, columns, verbosity) drop_each(x, columns, verbosity),
    dry_run = companion_of(drop_each, "dry_run")
  )
  assign("r8select", r8select, envir = ns)
  assign("r8drop", r8drop, envir = ns)
  .r8_companions[["r8select"]] <- list(
    fn = r8select,
    dry_run = generic_companion(r8select, "dry_run")
  )
  .r8_companions[["r8drop"]] <- list(
    fn = r8drop,
    dry_run = generic_companion(r8drop, "dry_run")
  )
  invisible(NULL)
} # /R8::declare_selections


# %% select_each ----
#' The columns of a table that an each() selects
#'
#' The method of `r8select()` for a table and an `each()` value, a typed
#' function of R8 whose body is in Rust (`OWN_FUNCTIONS`).
#'
#' @keywords internal
#' @noRd
select_each <- function(
  x = arg(type_dyn(Table), description = "An R8 table."),
  columns = arg(description = "An each() value, which selects the columns."),
  verbosity = arg(
    type_integer(min = 0L, whole_doubles = TRUE),
    1L,
    description = TABLE_DESCRIPTIONS[["verbosity_rules"]]
  )
) {
  rust()
} # /R8::select_each


# %% drop_each ----
#' A table without the columns that an each() selects
#'
#' The method of `r8drop()` for a table and an `each()` value, a typed function
#' of R8 whose body is in Rust (`OWN_FUNCTIONS`).
#'
#' @keywords internal
#' @noRd
drop_each <- function(
  x = arg(type_dyn(Table), description = "An R8 table."),
  columns = arg(
    description = "An each() value, which selects the columns to leave out."
  ),
  verbosity = arg(
    type_integer(min = 0L, whole_doubles = TRUE),
    1L,
    description = TABLE_DESCRIPTIONS[["verbosity_rules"]]
  )
) {
  rust()
} # /R8::drop_each


# %% r8rename ----
#' Rename columns of a table
#'
#' `r8rename(x, from, to)` gives a new table: `x` with each column named in `from`
#' under the name at the same position of `to`. `x` is unchanged.
#'
#' All columns are renamed at once, so two columns can exchange their names:
#' `r8rename(x, c("a", "b"), c("b", "a"))`. A new name that another column of the
#' result has is refused. A column keeps its values, type, unit, and description,
#' and each rule of a raven reads it under its new name.
#'
#' @section Tables of a declared type:
#' The result has the type of `x`. A column that the type declares keeps its name,
#' which is part of the type: its rename is refused (`rename_declared`), and
#' `r8rename(r8to_raven(x), from, to)` renames it in a [Raven], whose rules read
#' it under its new name. A column that the type does not declare renames freely.
#'
#' A column that takes the name of a column that the type declares, and that `x`
#' lacks, is checked against that declaration and the rules that read it. It
#' takes the declared unit where it has none, and is refused where its unit
#' differs (`unit_differs`).
#'
#' @param x An R8 table.
#' @param from Character: The columns to rename, each named once.
#' @param to Character: The new names, one for each column of `from`, in the same
#'   order.
#'
#' @return A table of the type of `x`.
#'
#' @seealso [r8clean_names()], which makes every name an identifier.
#'
#' @examples
#' visits <- Raven(patient = 1:2, wt = c(60, 82), ht = c(1.62, 1.80))
#' r8rename(visits, c("wt", "ht"), c("weight", "height"))
#'
#' @export
r8rename <- function(
  x = arg(type_dyn(Table), description = "An R8 table."),
  from = arg(
    type_vec(type_character()),
    description = "The columns to rename, by name, each once.",
    columns_of = "x"
  ),
  to = arg(
    type_vec(type_character()),
    description = "The new names, one for each column of `from`."
  )
) {
  rust()
} # /R8::r8rename


# %% r8clean_names ----
#' Clean the names of a table's columns
#'
#' The columns of `x` under names that are identifiers in every host language, in
#' one of six styles; every column is shared, as [r8rename()] shares it, and its
#' facts go with it. Each name is split into words and joined again in the style.
#'
#' With `ascii = TRUE`, the default, a clean name is ASCII, written by the same
#' tables in every locale. Latin letters follow ICAO Doc 9303, where a German
#' umlaut is its vowel and `e` and another diacritic is dropped. Greek letters are
#' written by their sound, after ELOT 743 (ISO 843, its transcription). Upsilon
#' after alpha or epsilon is `v` or `f` by the letter that follows, and mu and pi
#' together are `b` at the start of a word: the Greek words for "car" and
#' "Evangelos" are `aftokinito` and `evangelos`. Cyrillic letters take the values
#' of ICAO Doc 9303, one for each letter in every language. Hangul follows the
#' Revised Romanization of Korean, with the changes of sound that the letters
#' decide. The letters of another script, such as Han or Devanagari, are dropped.
#' A Greek word is three Greek letters side by side, or two in a name without a
#' Latin letter. In a name without a Greek word, a Greek letter is a symbol: the
#' micro sign or mu before a Latin letter is the prefix `u` (`Dose (ug)`, written
#' with the micro sign, is `dose_ug`), a capital omega is `ohm`, and another
#' letter is its English name (`TNF-alpha` and `alpha-beta T cells`, written with
#' the Greek letters, are `tnf_alpha` and `alpha_beta_t_cells`).
#'
#' With `ascii = FALSE`, a clean name keeps the letters of every script: the name
#' in Unicode normalization form NFKC, each character that may continue an
#' identifier (Unicode Standard Annex #31) kept, and its case changed by the case
#' mappings of Unicode. Such a name is an identifier of Python, Rust, and
#' JavaScript; R reads it as a syntactic name in a UTF-8 locale, and the code of
#' a package on CRAN, which holds ASCII alone, writes it with `\u` escapes.
#'
#' Words split at any other character, at a change from a lowercase letter to an
#' uppercase one, and before the last capital of an acronym that a word follows
#' (`"HTTPCode"` is `http_code`). A part of a name that begins with one lowercase
#' letter before a capital that a capital, a digit, or the part's end follows is
#' one word (`eGFR`, `pH`, `pCO2`), and so is a unit symbol of R8's list (`mmHg`,
#' `cmH2O`, `kPa`, `mEq`). `%`, `#`, `&`, and `+` are the words `percent`,
#' `number`, `and`, and `plus`. A name whose first character cannot begin an
#' identifier, such as a digit, takes `x` before it, a name without words is `x`
#' and the column's position, and a reserved word of R, Rust, Python, or
#' JavaScript takes `_` after it. A name that is already clean in the style
#' stays, and a clean name that would repeat another takes `_2`, `_3`, in column
#' order, so that a second cleaning changes nothing.
#'
#' The call signals one information message (class `r8_info_names_cleaned`,
#' `r8_conversion`) that lists each name that loses a letter or a digit of a
#' script without a table, or a symbol for which the cleaning holds no word (`<`,
#' `$`, the degree sign, the euro sign), or that holds no word and becomes `x` and
#' its position, each as given and as cleaned. It suggests `ascii = FALSE`, which
#' keeps the letters of every script, where a name loses letters, and
#' `keep_names = TRUE`, which keeps each name as given. With `like`, the message
#' also states each column that takes a name of `like` by its clean name where
#' `like` records another header, and each column numbered because `like` holds
#' its clean name, with the reason. `r8dry_run()` shows every name before and
#' after.
#'
#' @param x An R8 table.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param style Character \{"snake", "camel", "pascal", "upper_snake", "sentence",
#'   "title"\}: The style: `age_years`, `ageYears`, `AgeYears`, `AGE_YEARS`,
#'   `Age_years`, or `Age_Years`.
#' @param ascii Logical: Whether the clean names are ASCII, with the letters of
#'   the Latin, Greek, Cyrillic, and Hangul scripts transliterated and those of
#'   other scripts dropped; `FALSE` keeps the letters of every script.
#' @param keep_names Logical: Whether each renamed column keeps its name before
#'   the cleaning, as its fact `source_name` ([r8columns()]); a column that holds
#'   one keeps it.
#' @param like Optional table: A table whose names the cleaning takes, so that the
#'   columns of a new version of a data set take the names of the first. A column
#'   takes a name of `like` in three steps: a column whose name equals a name of
#'   `like`; then one whose name equals a `source_name` of `like`; then one whose
#'   clean name equals a name of `like` that no column took, where exactly one
#'   remaining column has that clean name and `like` holds no other name numbered
#'   from it (`sex_2` beside `sex`) that no column took. The other names are
#'   cleaned and numbered after the names of `like`. A name taken from `like` keeps
#'   the style of `like`, so `style` given with `like` yields names of mixed styles.
#' @param verbosity Integer [0, Inf): 0 signals no message; 1 signals the message
#'   of the names that lose characters or differ from `like`.
#'
#' @return A value of the type of `x`. A column that the type of `x` declares
#'   keeps its name, as in [r8rename()]: a style that would change it is refused
#'   (`rename_declared`), and `r8clean_names(r8to_raven(x))` cleans it in a raven.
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
#' # Greek, Cyrillic, and Hangul names, and a Greek letter as a symbol.
#' cols <- list(65, 1, 0.5, 120)
#' names(cols) <- c(
#'   "\u0397\u03bb\u03b9\u03ba\u03af\u03b1", "\u043f\u043e\u043b",
#'   "\ub098\uc774", "Dose (\u00b5g)"
#' )
#' g <- do.call(Raven, cols)
#' r8clean_names(g)
#' r8clean_names(g, ascii = FALSE)
#'
#' @export
r8clean_names <- function(
  x = arg(type_dyn(Table), description = "An R8 table."),
  ...,
  style = arg(
    type_character(
      values = c("snake", "camel", "pascal", "upper_snake", "sentence", "title")
    ),
    "snake",
    description = "The style of the names."
  ),
  ascii = arg(
    type_logical(),
    TRUE,
    description = "Whether the clean names are ASCII, with the letters of other scripts transliterated or dropped; `FALSE` keeps the letters of every script."
  ),
  keep_names = arg(
    type_logical(),
    FALSE,
    description = "Whether each renamed column keeps its name before the cleaning, as its fact `source_name`."
  ),
  like = arg(
    type_option(type_dyn(Table)),
    NULL,
    description = "A table whose names the cleaning takes."
  ),
  verbosity = arg(
    type_integer(min = 0L, whole_doubles = TRUE),
    1L,
    description = "0 signals no message; 1 the message of the names that lose characters or differ from `like`."
  )
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  rust()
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
#' @param x An R8 table.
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
  value <- index_value(value, x, e, env, "names")
  if (is.character(value) && !is.object(value)) {
    return(value)
  }
  facts <- if (is.symbol(of)) list(of = as.character(of))
  argument_value(value, arg, "column_names", facts)
} # /R8::table_columns_arg


# %% r8columns ----
#' Describe the columns of a table
#'
#' `r8columns()` gives a table that describes the columns of `x`, one row for each:
#' its name, its type, and what `x` states of it.
#'
#' A table states up to four facts of a column:
#'
#' - `unit`, the unit of its values, and `description`, a text. [r8set()] sets both.
#' - `of`, for a column of texts, the column whose original texts it holds.
#'   `R8.io::r8read_table(keep_text_in = "crp")` gives `crp.text` the fact `of =
#'   "crp"`, and [r8set()] sets it. A column loses `of` where the column that it
#'   names is removed or receives new values, and follows that column under another
#'   name.
#' - `source_name`, the name that the column had before [r8clean_names()] with
#'   `keep_names = TRUE` renamed it.
#'
#' A column that the type of `x` declares has the unit and the description of its
#' declaration. Two tables that differ only in `description`, `of`, or
#' `source_name` are equal ([r8equal()]) and have one hash ([r8hash()]); a
#' different unit makes them differ.
#'
#' @param x An R8 table.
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
#' @return A value of the table type `R8::Columns`, one row for each column of `x`,
#'   with the columns `name`, `base_type`, `type`, the type's text, `unit`,
#'   `description`, `of`, `source_name`, and `declared`, whether the type of `x`
#'   declares the column.
#'
#' @seealso [r8set()], which sets `unit`, `description`, and `of`, and [r8schema()].
#'
#' @examples
#' r <- Raven(age = c(40, 52), sex = c("f", "m"))
#' r <- r8set(
#'   r,
#'   unit = c(age = "a"),
#'   description = c(age = "Age at admission")
#' )
#' r8columns(r)
#'
#' lab <- Raven(crp = c(1.2, NA), crp.text = c(NA, "<0.3"))
#' r8columns(r8set(lab, of = c(crp.text = "crp")))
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
    columns = result_columns(list(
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
    )),
    description = "The columns of a table, one row for each."
  )
  invisible(NULL)
} # /R8::declare_columns
