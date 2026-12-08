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
  rust()
} # /R8::r8unpivot


# %% r8pivot ----
#' Spread the values of a column across new columns
#'
#' `r8pivot()` gives the wide form of a table: one row for each group of the
#' rows by the id columns `by`, and one new column for each name, a value of the
#' names column `names_from`, and each value column of `values_from` or entry
#' of `aggregates`. The pair of a group and a name is a cell of the wide form.
#'
#' @section Names:
#' The names column is a factor, a text, an integer, or a date. A closed factor
#' gives one new column for each level, every level, in the order of its levels,
#' so that the columns follow from its type; a text, an integer, an open factor,
#' and a date give the values present, in the order of [r8sort()]. A double, a
#' logical, and a date-time are refused, as is a missing name, with its count.
#' A pivot whose new columns pass the setting `pivot_max_columns`
#' ([r8setting()]), 100,000 by default, is refused.
#'
#' One value column or entry names each new column by its name alone; several
#' name it `<value><separator><name>`, as `sbp_v1`, which [r8unpivot()] with a
#' list of groups reads back. A new name that is not a column name, that a
#' column of `by` holds, or that repeats is refused.
#'
#' @section Values:
#' With `values_from`, the new column of a value column and a name holds, in
#' the row of each group, the cell of the one row of the cell. A cell that two
#' rows give is refused (`pivot_cells_repeated`), with `aggregates` as the fix.
#' A cell that no row gives is missing, and its column stores the optional form
#' of the value column's type, which one message lists (`pivot_types`, of the
#' condition class `r8_types`); `fill`, a value that each new column's type
#' admits, gives those cells its value, and the columns keep their types. A
#' factor's `fill` is a factor; a level outside the column's levels, which an
#' open factor admits, comes after them.
#'
#' @section Aggregates:
#' With `aggregates`, a list of [calc()] values as [r8summarize()] takes it,
#' the new column of an entry and a name holds the entry's aggregate over the
#' rows of each cell, computed as [r8summarize()] computes it, and each entry
#' takes the name and the type that [r8summarize()] gives it. A cell that no
#' row gives takes `fill`, or the entry's aggregate of no rows: 0 for `n()`,
#' `count()`, `sum()`, `n_unique()`, and `na_count()`, and a missing value for
#' the others. A column that holds such a cell without `fill` stores the
#' optional form of its type. A typed function that an entry calls is called
#' over the rows of each cell, and over no rows where such a cell takes its
#' aggregate; the error of a call names the cell by its id columns and its
#' name, or the call over no rows.
#'
#' @section Id columns:
#' The rows of the result are the groups of `by` present, in the order of
#' [r8summarize()]'s groups; `character(0)` gives one row. `by = NULL` takes
#' every column outside `names_from`, `values_from`, and the columns that
#' `aggregates` reads, in the order of `x`, and one message names them
#' (`pivot_by_default`, of the condition class `r8_default`).
#'
#' @section Result:
#' The result is a [Raven] of the id columns, then, for each value column or
#' entry in order, its new columns in the order of the names. The id columns
#' keep their types, units, and descriptions. A new column takes the unit of
#' its value column or entry, and the description of its value column followed
#' by the clause "where `<names_from>` is `<name>`". The result keeps the rules
#' of `x` that read the id columns alone, and one message names the rules that
#' it leaves (`rules_dropped`, of the condition class `r8_rules`). The result
#' is the same for any number of threads. [r8dry_run()] describes the result of
#' a call and [r8explain()] gives its plan, each from the same checks, which
#' read the id columns and the names column, without writing a cell; [r8bench()]
#' records the plan of a call with the times of its stages.
#'
#' @param x A value of a table.
#' @param names_from Character: The names column, whose values name the new
#'   columns.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param values_from Optional Character: The value columns, whose cells the new
#'   columns hold; `NULL` with `aggregates`.
#' @param aggregates Optional List of [calc()] values: The entries, each
#'   reduced over the rows of each cell, as in [r8summarize()]; [calcs()] gives
#'   one. `NULL` with `values_from`.
#' @param by Optional Character: The id columns, whose groups give the rows of
#'   the result; `NULL` takes every column outside `names_from`, `values_from`,
#'   and the columns that `aggregates` reads.
#' @param fill Optional: The value of the cells that no row gives, which each
#'   new column's type admits; `NULL` gives a missing value, or the aggregate
#'   of no rows.
#' @param separator Character: The text between the name of a value column or
#'   an entry and a name, in the names of the new columns of several value
#'   columns or entries.
#' @param n_threads Optional Integer [1, Inf): The threads that the work in
#'   Rust may use; `NULL` takes the setting `n_threads` ([r8setting()]), the
#'   option `r8.n_threads` or the built-in count. A result is the same for any
#'   number of threads.
#' @param verbosity Integer [0, Inf): 0 writes no message and signals none,
#'   and 1 the messages of the id columns taken by default
#'   (`pivot_by_default`), of the rules that the result leaves
#'   (`rules_dropped`), and of the new columns that store the optional form of
#'   their types (`pivot_types`).
#'
#' @return A [Raven].
#'
#' @examples
#' labs <- Raven(
#'   patient_id = c(1L, 1L, 2L, 2L, 3L),
#'   test = c("hba1c", "ldl", "hba1c", "ldl", "hba1c"),
#'   value = c(6.1, 130, 7.4, 98, 5.8)
#' )
#' # One column for each test; patient 3 has no ldl.
#' r8pivot(labs, "test", values_from = "value", by = "patient_id")
#' # `fill` for the cells that no row gives.
#' r8pivot(labs, "test", values_from = "value", by = "patient_id", fill = 0)
#' # The count and the mean of each test for each patient.
#' r8pivot(labs, "test", by = "patient_id", aggregates = calcs(n = n(), mean(value)))
#' # Two values for one cell are an error that suggests `aggregates`.
#' try(r8pivot(Raven(id = c(1L, 1L), k = c("a", "a"), v = 1:2), "k", values_from = "v", by = "id"))
#'
#' @export
r8pivot <- function(
  x = arg(type_dyn(Table), description = "An R8 table."),
  names_from = arg(
    type_character(),
    description = "The names column, whose values name the new columns.",
    columns_of = "x"
  ),
  ...,
  values_from = arg(
    type_vec(type_character()),
    NULL,
    description = "The value columns, whose cells the new columns hold; `NULL` with `aggregates`.",
    columns_of = "x"
  ),
  aggregates = arg(
    default = NULL,
    description = "A list of `calc()` values, as `calcs()` gives, each reduced over the rows of each cell; `NULL` with `values_from`."
  ),
  by = arg(
    type_vec(type_character()),
    NULL,
    description = "The id columns, whose groups give the rows of the result; `NULL` takes every column outside `names_from`, `values_from`, and the columns that `aggregates` reads.",
    columns_of = "x"
  ),
  fill = arg(
    default = NULL,
    description = "The value of the cells that no row gives, which each new column's type admits; `NULL` gives a missing value, or the aggregate of no rows."
  ),
  separator = arg(
    type_character(),
    "_",
    description = "The text between the name of a value column or an entry and a name, in the names of the new columns of several value columns or entries."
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
    description = "0 writes no message; 1 the id columns taken by default, the rules that the result leaves, and the new columns that store the optional form of their types."
  )
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  call <- pivot_call(
    names_from,
    values_from,
    aggregates,
    by,
    fill,
    separator,
    n_threads
  )
  called <- calc_callers(call[["functions"]])
  # The columns whose cells identify a cell of the wide form, for the message
  # of a failed aggregate.
  keys <- c(by, names_from)
  res <- if (is.null(called[["functions"]])) {
    r8_table_pivot(x, call, NULL, NULL)
  } else {
    calc_with_sites(
      r8_table_pivot(x, call, called[["functions"]], called[["caller"]]),
      x,
      keys
    )
  }
  calc_refused(res, x, keys)
  res <- table_result(res, x)
  .Call(.r8_c_inform, verbosity)
  res
} # /R8::r8pivot


# %% pivot_call ----
#' The call of a pivot, as the binding takes it
#'
#' @param names_from,values_from,aggregates,by,fill,separator,n_threads The
#'   arguments of `r8pivot()`.
#'
#' @return A list of `names_from`, `values_from`, `by`, `fill`, and
#'   `separator`, as given; `exprs`, `names`, `types`, and `functions` of
#'   `aggregates` (`calc_entries()`), `NULL` without it; and `threads`, the
#'   call's threads.
#'
#' @keywords internal
#' @noRd
pivot_call <- function(
  names_from,
  values_from,
  aggregates,
  by,
  fill,
  separator,
  n_threads
) {
  run <- NULL
  if (!is.null(aggregates)) {
    check_aggregates(aggregates, "r8pivot")
    run <- calc_entries(aggregates)
  }
  list(
    names_from = names_from,
    values_from = values_from,
    exprs = run[["exprs"]],
    names = run[["names"]],
    types = run[["types"]],
    functions = run[["functions"]],
    by = by,
    fill = fill,
    separator = separator,
    threads = threads_of(n_threads)
  )
} # /R8::pivot_call


# %% stack.r8_table ----
#' @exportS3Method utils::stack
stack.r8_table <- function(x, ...) {
  r8_fail("stack_of_table")
}


# %% unstack.r8_table ----
#' @exportS3Method utils::unstack
unstack.r8_table <- function(x, ...) {
  r8_fail("unstack_of_table")
}
