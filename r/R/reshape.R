# reshape.R
# ::R8::
# 2026- EDG rtemis.org

# %% r8unpivot ----
#' Stack columns of a table into one column
#'
#' `r8unpivot()` gives the long form of a table: the columns `columns`
#' stacked into one value column, beside a names column that names the
#' stacked column of each row, with every other column repeated. By default,
#' each row of `x` gives adjacent rows, one for each stacked column, in the
#' order of `columns`.
#'
#' @section Columns:
#' `columns` names the stacked columns, by name or by an [each()], as in
#' [r8select()]; every other column is repeated, in the order of `x`. A named
#' list of such selections, each of the same length, stacks several groups:
#' one value column for each entry, named by the entry, with the i-th column
#' of each entry in one row, as `list(sbp = c("sbp_v1", "sbp_v2"), dbp =
#' c("dbp_v1", "dbp_v2"))` gives the columns `sbp` and `dbp` with one row for
#' each visit. A list requires `labels`, and refuses `values_to`.
#'
#' @section Names column:
#' The names column, `names_to`, is a factor that admits no missing code,
#' whose levels are `labels`, distinct texts, one for each stacked column of a
#' group, in the order of `columns`; without `labels`, the names of the
#' stacked columns.
#'
#' @section Value columns:
#' The stacked columns of a group have one kind, one unit, one zone, and, for
#' factors, one set of levels in one order; a call that stacks others is an
#' error that names the columns of each and the conversion to write. An
#' integer among doubles is an error. Factors of [type_factor_open()] whose
#' levels differ take their levels combined, those of each column in turn,
#' each once, in order of appearance. Columns of one kind whose constraints
#' differ give the least type that admits the cells of each, as
#' `type_double(min = 50, max = 250)` and `type_double(min = 0, max = 300)`
#' give `type_double(min = 0, max = 300)`, and one message lists each such
#' column with its two types (`unpivot_types`, of the condition class
#' `r8_types`). A value column takes the unit of its stacked columns, and
#' the description where every stacked column has the same one.
#'
#' `drop_missing = TRUE` drops the rows whose value cells are all missing.
#' The value column of one group then stores the form of its type that
#' admits no missing cell; the value columns of several groups keep their
#' optional types. `NaN` is a value.
#'
#' @section Order of rows:
#' The long form holds one row for each row of `x` and each stacked column, the
#' cells of a block of `nrow(x)` rows by the stacked columns of a group.
#' `row_order` sets the order in which the result lists them: `"row_major"`,
#' row by row, gives the rows of each row of `x` together, in the order of
#' `columns`; `"column_major"`, column by column, gives the rows of each
#' stacked column together, for every row of `x` in order, as `as.vector()` of
#' a matrix lists its cells. The two orders hold the same rows and give the
#' same type: the result of `"column_major"` is the result of `"row_major"`
#' sorted stably by the names column. With a list of groups, the i-th column of
#' every group shares a block. With `"column_major"`, the cells of each stacked
#' column form one contiguous range of its value column, written as one copy.
#'
#' @section Result:
#' The result is a [Raven] of the repeated columns, the names column, and the
#' value columns, in this order. The repeated columns keep their types,
#' units, and descriptions; a raven's column holds no `unique`. The result
#' keeps the rules of `x` that read the repeated columns alone, and one
#' message names the rules that it leaves (`rules_dropped`, of the condition
#' class `r8_rules`). The rows of the result are the same for any number of
#' threads. [r8dry_run()] describes the result of a call and [r8explain()] gives
#' its plan, each without writing a cell, and [r8bench()] records the plan of a
#' call with the times of its stages.
#'
#' @param x A value of a table.
#' @param columns Character, `r8_each`, or List: The stacked columns: their
#'   names, an [each()], or a named list of either, one value column for each
#'   entry.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param names_to Character: The name of the names column.
#' @param values_to Optional Character: The name of the value column of one
#'   group; `NULL` gives `value`. A list of groups names its value columns by
#'   its entries.
#' @param labels Optional Character: The levels of the names column, one for
#'   each stacked column of a group, in order, each once; `NULL` takes the
#'   names of the stacked columns of one group.
#' @param drop_missing Logical: Drops the rows whose value cells are all
#'   missing.
#' @param row_order Character \{"row_major", "column_major"\}: The order of
#'   the rows of the result: the rows of each row of `x` together, or the rows
#'   of each stacked column together.
#' @param n_threads Optional Integer [1, Inf): The threads that the work in
#'   Rust may use; `NULL` takes the setting `n_threads` ([r8setting()]), the
#'   option `r8.n_threads` or the built-in count. A result is the same for any
#'   number of threads.
#' @param verbosity Integer [0, Inf): 0 writes no message and signals none,
#'   and 1 the messages of the rules that the result leaves
#'   (`rules_dropped`) and of the column types that the value columns widen
#'   (`unpivot_types`).
#'
#' @return A [Raven].
#'
#' @examples
#' visits <- Raven(
#'   patient_id = 1:3,
#'   sbp_v1 = c(120, 135, 118),
#'   sbp_v2 = c(118, NA, 121),
#'   dbp_v1 = c(80, 85, 78),
#'   dbp_v2 = c(79, NA, 80)
#' )
#' # One group: the systolic pressures in one column.
#' r8unpivot(visits, c("sbp_v1", "sbp_v2"), names_to = "visit", values_to = "sbp")
#' # Two groups: one row for each visit.
#' r8unpivot(
#'   visits,
#'   list(sbp = c("sbp_v1", "sbp_v2"), dbp = c("dbp_v1", "dbp_v2")),
#'   names_to = "visit",
#'   labels = c("v1", "v2"),
#'   drop_missing = TRUE
#' )
#' # By each(): the columns whose names start with `dbp_`.
#' r8unpivot(visits, each(starts_with = "dbp_"))
#' # Column by column: the rows of each visit together.
#' r8unpivot(visits, c("sbp_v1", "sbp_v2"), row_order = "column_major")
#' # Columns of two kinds in one group are an error.
#' try(r8unpivot(Raven(a = 1, b = factor("x")), c("a", "b")))
#'
#' @export
r8unpivot <- function(
  x = arg(type_dyn(Table), description = "An R8 table."),
  columns = arg(
    description = "The stacked columns: a character vector of names, an `each()`, or a named list of either, one value column for each entry.",
    columns_of = "x"
  ),
  ...,
  names_to = arg(
    type_character(),
    "name",
    description = "The name of the names column."
  ),
  values_to = arg(
    type_character(),
    NULL,
    description = "The name of the value column of one group; `NULL` gives `value`."
  ),
  labels = arg(
    type_vec(type_character()),
    NULL,
    description = "The levels of the names column, one for each stacked column of a group, in order; `NULL` takes the names of the stacked columns of one group."
  ),
  drop_missing = arg(
    type_logical(),
    FALSE,
    description = "Drops the rows whose value cells are all missing."
  ),
  row_order = arg(
    type_character(values = c("row_major", "column_major")),
    "row_major",
    description = "The order of the rows of the result: the rows of each row of `x` together, or the rows of each stacked column together."
  ),
  n_threads = arg(
    type_integer(min = 1L),
    NULL,
    description = paste(
      "The threads that the work in Rust may use; `NULL` takes the setting",
      "`n_threads` (`r8setting()`), the option `r8.n_threads` or the",
      "built-in count."
    )
  ),
  verbosity = arg(
    type_integer(min = 0L, whole_doubles = TRUE),
    1L,
    description = "0 writes no message; 1 the rules that the result leaves and the column types that the value columns widen."
  )
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  res <- table_result(
    r8_table_unpivot(
      x,
      unpivot_columns(x, columns),
      names_to,
      values_to,
      labels,
      drop_missing,
      row_order,
      threads_of(n_threads)
    ),
    x
  )
  .Call(.r8_c_inform, verbosity)
  res
} # /R8::r8unpivot


# %% unpivot_columns ----
#' The stacked columns of a call of r8unpivot(), by name
#'
#' Resolves each `each()` against the columns of `x`, and checks the names
#' against their types: a character vector, or, for a list, a map of
#' character vectors by the names of its entries.
#'
#' @param x A value of a table.
#' @param columns Character, `r8_each`, or List: The argument `columns` of
#'   `r8unpivot()`.
#'
#' @return Character, or a named list of character vectors; signals the
#'   error of a selection that does not fit the table and of a value of
#'   another type.
#'
#' @keywords internal
#' @noRd
unpivot_columns <- function(x, columns) {
  by_name <- function(s) {
    if (inherits(s, "r8_each")) each_selection(x, s)[["selected"]] else s
  }
  if (is.list(columns) && !is.object(columns)) {
    return(argument_value(
      lapply(columns, by_name),
      "columns",
      type_index_map(type_vec(type_character()))
    ))
  }
  columns <- by_name(columns)
  if (is.character(columns) && !is.object(columns) && !anyNA(columns)) {
    return(columns)
  }
  facts <- if (is.numeric(columns) && !is.object(columns)) {
    list(
      of = "x",
      index = paste(deparse(columns, width.cutoff = 500L), collapse = "")
    )
  }
  argument_value(columns, "columns", "column_names", facts)
} # /R8::unpivot_columns


# %% unpivot_selections ----
#' The columns that each each() of a call of r8unpivot() considers
#'
#' @param x A value of a table.
#' @param columns Character, `r8_each`, or List: The argument `columns` of
#'   `r8unpivot()`.
#'
#' @return The selections of each `each()` of `columns`, as `r8_table_each()`
#'   gives them, with `entry`, the position of its entry in a list, missing for
#'   one group; `NULL` for `columns` without `each()`.
#'
#' @keywords internal
#' @noRd
unpivot_selections <- function(x, columns) {
  listed <- is.list(columns) && !is.object(columns)
  entries <- if (listed) columns else list(columns)
  parts <- list()
  for (i in seq_along(entries)) {
    if (inherits(entries[[i]], "r8_each")) {
      s <- each_selection(x, entries[[i]])[["selections"]]
      s[["entry"]] <- rep(if (listed) i else NA_integer_, length(s[["column"]]))
      parts[[length(parts) + 1L]] <- s
    }
  }
  if (length(parts) == 0L) {
    return(NULL)
  }
  fields <- names(parts[[1L]])
  stats::setNames(
    lapply(fields, function(f) {
      unlist(lapply(parts, `[[`, f), use.names = FALSE)
    }),
    fields
  )
} # /R8::unpivot_selections
