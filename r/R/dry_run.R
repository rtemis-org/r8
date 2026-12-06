# dry_run.R
# ::R8::
# 2026- EDG rtemis.org

# What a call of a table function would change, before it runs.
# spec: R8/io#a-dry-run-of-a-call

# %% dry_running ----
#' Whether a table function runs for r8dry_run()
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
dry_running <- function() {
  isTRUE(.r8_watch[["dry_running"]])
} # /R8::dry_running


# %% dry_run_stop ----
#' Stop a call with what it would change
#'
#' @param result List: The columns of the result, in its order: `name`; `from`,
#'   the column of `x` that each comes from, `NA` for a new one; `type`, as
#'   `r8columns()` writes it; and `replaced`, whether its values are new.
#' @param rows_after Optional Integer: The rows of the result, `NULL` where the
#'   call would read cells to know them.
#' @param selections Optional List: The columns that each `each()` of the call
#'   considers, as `r8_table_kinds()` gives them: `entry`, `each`, `column`,
#'   `selected`, and `left_out`; `NULL` for a call without `each()`.
#'
#' @return No return; signals a condition of class `r8_dry_run`.
#'
#' @keywords internal
#' @noRd
dry_run_stop <- function(result, rows_after, selections = NULL) {
  stop(structure(
    class = c("r8_dry_run", "condition"),
    list(
      message = "r8dry_run(): the changes of the call.",
      call = NULL,
      result = result,
      rows_after = rows_after,
      selections = selections
    )
  ))
} # /R8::dry_run_stop


# %% dry_run_stop_from ----
#' Stop a call with the description of a dry-run body
#'
#' The routine `native` calls it with what the dry-run body of a function of R8
#' whose body is in Rust gives.
#'
#' @param description List: `result`, `rows_after`, and `selections`, as
#'   `dry_run_stop()` takes them.
#'
#' @return No return; signals a condition of class `r8_dry_run`.
#'
#' @keywords internal
#' @noRd
dry_run_stop_from <- function(description) {
  dry_run_stop(
    description[["result"]],
    description[["rows_after"]],
    description[["selections"]]
  )
} # /R8::dry_run_stop_from


# %% dry_run_selection ----
#' Stop a call of r8select() or r8drop() of an each() with what it would give
#'
#' @param f Function: `select_names()` or `drop_names()`.
#' @param x A value of a table.
#' @param s List: The selection, as `r8_table_each()` gives it.
#' @param verbosity Integer: The call's verbosity.
#'
#' @return No return; signals a condition of class `r8_dry_run` with the
#'   selection.
#'
#' @keywords internal
#' @noRd
dry_run_selection <- function(f, x, s, verbosity) {
  ended <- tryCatch(f(x, s[["selected"]], verbosity), r8_dry_run = identity)
  dry_run_stop(ended[["result"]], ended[["rows_after"]], s[["selections"]])
} # /R8::dry_run_selection


# %% dry_run_columns ----
#' The columns of a result, for dry_run_stop()
#'
#' @param name Character: The names.
#' @param from Character: The column of `x` that each comes from, `NA` for a new
#'   one.
#' @param type Character: The types, as `r8columns()` writes them.
#' @param replaced Logical: Whether the values of each are new.
#'
#' @return List.
#'
#' @keywords internal
#' @noRd
dry_run_columns <- function(name, from = name, type, replaced = FALSE) {
  list(
    name = name,
    from = from,
    type = type,
    replaced = rep_len(replaced, length(name))
  )
} # /R8::dry_run_columns


# %% dry_run_table ----
#' Stop a call of a function that gives a table of the columns of `x`
#'
#' @param res A value of a table: the result.
#' @param from Character: The column of `x` that each column of `res` comes from.
#' @param rows Integer: The rows of `res`.
#'
#' @return No return.
#'
#' @keywords internal
#' @noRd
dry_run_table <- function(res, from, rows) {
  dry_run_stop(
    dry_run_columns(
      names(res),
      from = from,
      type = r8_table_columns(res)[["type"]]
    ),
    rows
  )
} # /R8::dry_run_table


# %% dry_run_types ----
#' The types of the columns that calc() values compute, for r8dry_run()
#'
#' @param x A value of a table.
#' @param entries List: The `calc()` values, named by the entries' names, or
#'   unnamed.
#' @param by Character: The key columns.
#' @param summary Logical: One value for each group.
#' @param map Logical: Each column is named after the column it reads, as
#'   `r8map()` names them.
#'
#' @return The list that `r8_table_kinds()` gives: `type`, `unit`, `names`,
#'   `entry`, `selections`, and `from`; signals the error of an entry that does
#'   not fit the table.
#'
#' @keywords internal
#' @noRd
dry_run_types <- function(x, entries, by, summary, map = FALSE) {
  run <- calc_entries(entries)
  table_result(
    r8_table_kinds(
      x,
      run[["exprs"]],
      by,
      list(
        summary = summary,
        names = run[["names"]],
        types = run[["types"]],
        map = map
      )
    ),
    x
  )
} # /R8::dry_run_types


# %% dry_run_summary ----
#' Stop a call of a summary with what it would give
#'
#' @param x A value of a table.
#' @param aggregates List: The `calc()` values.
#' @param by Character: The key columns.
#' @param map Logical: A map, whose columns keep the names of the columns they
#'   read and come from them.
#'
#' @return No return.
#'
#' @keywords internal
#' @noRd
dry_run_summary <- function(x, aggregates, by, map = FALSE) {
  kinds <- dry_run_types(x, aggregates, by, TRUE, map)
  names <- kinds[["names"]]
  keys <- r8_column_types(lapply(by, function(k) .subset2(x, k)))
  dry_run_stop(
    dry_run_columns(
      c(by, names),
      from = c(
        by,
        if (map) kinds[["from"]] else rep(NA_character_, length(names))
      ),
      type = c(keys, kinds[["type"]]),
      replaced = c(rep(FALSE, length(by)), rep(TRUE, length(names)))
    ),
    if (length(by) == 0L) 1L,
    kinds[["selections"]]
  )
} # /R8::dry_run_summary


# %% dry_run_set ----
#' Stop a call of r8set() with what it would give
#'
#' @param x A value of a table.
#' @param values List: The entries of `r8set()`.
#' @param computed Logical: Whether each entry is a `calc()` value.
#' @param by Character: The key columns.
#'
#' @return No return.
#'
#' @keywords internal
#' @noRd
dry_run_set <- function(x, values, computed, by) {
  about <- r8_table_columns(x)
  tags <- names(values) %||% rep("", length(values))
  keys <- as.list(tags)
  types <- as.list(rep(NA_character_, length(values)))
  selections <- NULL
  if (any(computed)) {
    kinds <- dry_run_types(x, values[computed], by, FALSE)
    selections <- kinds[["selections"]]
    if (!is.null(selections)) {
      # The entries of the selections count among every entry of the call.
      selections[["entry"]] <- which(computed)[selections[["entry"]]]
    }
    at <- which(computed)
    for (j in seq_along(at)) {
      own <- kinds[["entry"]] == j
      keys[[at[[j]]]] <- kinds[["names"]][own]
      types[[at[[j]]]] <- kinds[["type"]][own]
    }
  }
  if (any(!computed)) {
    types[!computed] <- as.list(r8_column_types(unname(values[!computed])))
  }
  keys <- unlist(keys, use.names = FALSE)
  types <- unlist(types, use.names = FALSE)
  # A declared column keeps its type, against which its values are checked.
  at <- match(keys, about[["name"]])
  declared <- !is.na(at) & about[["declared"]][at]
  types[declared] <- about[["type"]][at[declared]]
  held <- about[["name"]] %in% keys
  type <- about[["type"]]
  type[held] <- types[match(about[["name"]][held], keys)]
  new <- is.na(at)
  dry_run_stop(
    dry_run_columns(
      c(about[["name"]], keys[new]),
      from = c(about[["name"]], rep(NA_character_, sum(new))),
      type = c(type, types[new]),
      replaced = c(held, rep(TRUE, sum(new)))
    ),
    nrow(x),
    selections
  )
} # /R8::dry_run_set


# %% declare_changes ----
#' Declare R8's type of the changes of a call
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
declare_changes <- function() {
  ns <- topenv()
  assign(
    "changes_columns_type",
    new_table_type(
      "ChangedColumns",
      columns = list(
        column = type_option(type_character()),
        to = type_option(type_character()),
        change = type_character(
          values = c(
            "kept",
            "renamed",
            "added",
            "replaced",
            "dropped",
            "retyped"
          )
        ),
        type = type_option(type_character()),
        type_to = type_option(type_character())
      ),
      description = "The columns of a table before and after a call."
    ),
    envir = ns
  )
  assign(
    "changes_selections_type",
    new_table_type(
      "Selections",
      columns = list(
        entry = type_option(type_integer(min = 1L)),
        each = type_character(),
        column = type_character(),
        selected = type_logical(),
        left_out = type_option(type_character())
      ),
      description = paste(
        "The columns that each each() of a call considers, whether it selects",
        "each, and the argument of each() that leaves a column out, or \"key\"."
      )
    ),
    envir = ns
  )
  assign(
    "type_changes",
    new_struct(
      "Changes",
      fields = list(
        call = type_character(),
        rows = type_integer(min = 0L),
        rows_after = type_option(type_integer(min = 0L)),
        columns = changes_columns_type,
        selections = type_option(changes_selections_type)
      ),
      description = "What a call of a table function would change."
    ),
    envir = ns
  )
  invisible(NULL)
} # /R8::declare_changes


# %% r8dry_run ----
#' The dry run of a call of a table function: what it would change
#'
#' `r8dry_run(call)` takes a call of a table function, unevaluated, runs its checks,
#' and returns what the call would change, without running it: the rows before and
#' after, each column of the table before and after, with its name and its type,
#' and the columns that each [each()] of the call selects. It evaluates the call's
#' arguments in the caller's frame and runs the function's checks, then stops where
#' the function would read cells. [r8explain()] gives the plan of how a call runs,
#' which numbers the groups of the rows by reading the keys' cells.
#'
#' The changes are complete for [r8rename()], [r8clean_names()], [r8select()], and
#' [r8drop()], whose results read no cell. For [r8set()], [r8map()], and
#' [r8summarize()], the columns and their types come from the expressions, compiled
#' against the types of the table's columns; the rows of a summary by keys need
#' its keys' cells, and are `NULL`. For [r8filter()], the columns are those of the
#' table, and the rows after are `NULL`. A vector that `r8set()` takes is checked
#' when the call runs.
#'
#' @param call Call: A call of `r8rename()`, `r8clean_names()`, `r8select()`,
#'   `r8drop()`, `r8set()`, `r8map()`, `r8summarize()`, or `r8filter()`.
#'
#' @return A value of `R8::Changes`: `call`, the call's text; `rows`, the table's
#'   rows; `rows_after`, the result's rows, or `NULL`; and `columns`, a table of
#'   `column`, the name of a column before, `to`, its name after, `change`, one of
#'   `"kept"`, `"renamed"`, `"added"`, `"replaced"`, `"dropped"`, and `"retyped"`,
#'   and `type` and `type_to`, its types before and after, as [r8columns()] writes
#'   them; a column added has no `column` and no `type`, and one dropped no `to`
#'   and no `type_to`; and `selections`, a table of one row for each `each()` of
#'   the call and each column it considers: `entry`, the position of its entry
#'   among the call's values or aggregates, missing for `r8select()` and
#'   `r8drop()`; `each`, the `each()` as written; `column`; `selected`; and
#'   `left_out`, the argument of `each()` that leaves the column out, or `"key"`
#'   for a key of a grouped call, missing for a column selected; `NULL` for a
#'   call without `each()`.
#'
#' @examples
#' r <- Raven(`Age (years)` = c(40, 52), sex = c("f", "m"), sbp = c(120, 135))
#' r8dry_run(r8clean_names(r))
#' r8dry_run(r8set(r, calcs(high = sbp > 130, sbp = sbp / 10)))
#' r8dry_run(r8summarize(r, calcs(n = n(), mean(each(base_type = "double"))), by = "sex"))
#'
#' @export
r8dry_run <- function(call) {
  e <- substitute(call)
  env <- parent.frame()
  if (!is.call(e)) {
    r8_fail("r8dry_run_call", call = e)
  }
  fn <- eval(e[[1L]], env)
  known <- list(
    r8rename = r8rename,
    r8clean_names = r8clean_names,
    r8select = r8select,
    r8drop = r8drop,
    r8set = r8set,
    r8map = r8map,
    r8summarize = r8summarize,
    r8filter = r8filter
  )
  if (!any(vapply(known, identical, NA, fn))) {
    r8_fail("r8dry_run_call", call = e)
  }
  # The arguments evaluate before the call, as r8explain() evaluates them, so
  # that a table function in an argument runs and the outer call is dry run.
  args <- as.list(e)[-1L]
  frame <- new.env(parent = env)
  held <- paste0(".r8_arg", seq_along(args))
  for (i in seq_along(args)) {
    assign(held[[i]], eval(args[[i]], env), envir = frame)
  }
  assign(".r8_fn", fn, envir = frame)
  run <- as.call(c(
    list(as.name(".r8_fn")),
    stats::setNames(lapply(held, as.name), names(args))
  ))
  x <- eval(match.call(fn, run)[["x"]], frame)
  check_table(x)
  before <- .r8_watch[["dry_running"]]
  .r8_watch[["dry_running"]] <- TRUE
  # The flag of R8's C code, which a function of R8 whose body is in Rust reads.
  before_c <- .Call(.r8_c_dry_running, TRUE)
  on.exit(
    {
      .r8_watch[["dry_running"]] <- before
      .Call(.r8_c_dry_running, before_c)
    },
    add = TRUE
  )
  ended <- tryCatch(
    {
      eval(run, frame)
      NULL
    },
    r8_dry_run = identity
  )
  .r8_watch[["dry_running"]] <- before
  .Call(.r8_c_dry_running, before_c)
  changes_of(
    x,
    ended[["result"]],
    ended[["rows_after"]],
    ended[["selections"]],
    paste(deparse(e, width.cutoff = 500L), collapse = " ")
  )
} # /R8::r8dry_run


# %% changes_of ----
#' The value of R8::Changes of a call
#'
#' @param x A value of a table: the call's table.
#' @param result List: The columns of the result (`dry_run_columns()`).
#' @param rows_after Optional Integer: The result's rows.
#' @param selections Optional List: The columns that each `each()` of the call
#'   considers (`dry_run_stop()`).
#' @param text Character: The call's text.
#'
#' @return A value of `R8::Changes`.
#'
#' @keywords internal
#' @noRd
changes_of <- function(x, result, rows_after, selections, text) {
  about <- r8_table_columns(x)
  n <- length(about[["name"]])
  to <- type_to <- rep(NA_character_, n)
  change <- rep("dropped", n)
  for (i in seq_len(n)) {
    j <- match(about[["name"]][[i]], result[["from"]])
    if (is.na(j)) {
      next
    }
    to[[i]] <- result[["name"]][[j]]
    type_to[[i]] <- result[["type"]][[j]]
    same_type <- identical(type_to[[i]], about[["type"]][[i]])
    change[[i]] <- if (result[["replaced"]][[j]]) {
      if (same_type) "replaced" else "retyped"
    } else if (!identical(to[[i]], about[["name"]][[i]])) {
      "renamed"
    } else if (!same_type) {
      "retyped"
    } else {
      "kept"
    }
  }
  added <- is.na(result[["from"]])
  k <- sum(added)
  type_changes(
    call = text,
    rows = nrow(x),
    rows_after = if (!is.null(rows_after)) as.integer(rows_after),
    columns = changes_columns_type(
      column = c(about[["name"]], rep(NA_character_, k)),
      to = c(to, result[["name"]][added]),
      change = c(change, rep("added", k)),
      type = c(about[["type"]], rep(NA_character_, k)),
      type_to = c(type_to, result[["type"]][added])
    ),
    selections = if (!is.null(selections)) {
      changes_selections_type(
        entry = as.integer(selections[["entry"]]),
        each = selections[["each"]],
        column = selections[["column"]],
        selected = selections[["selected"]],
        left_out = selections[["left_out"]]
      )
    }
  )
} # /R8::changes_of
