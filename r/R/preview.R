# preview.R
# ::R8::
# 2026- EDG rtemis.org

# What a call of a table function would change, before it runs.
# spec: R8/io#a-preview-of-changes

# %% previewing ----
#' Whether a table function runs for r8preview()
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
previewing <- function() {
  isTRUE(.r8_watch[["previewing"]])
} # /R8::previewing


# %% previewed ----
#' Stop a call with what it would change
#'
#' @param result List: The columns of the result, in its order: `name`; `from`,
#'   the column of `x` that each comes from, `NA` for a new one; `type`, as
#'   `r8columns()` writes it; and `replaced`, whether its values are new.
#' @param rows_after Optional Integer: The rows of the result, `NULL` where the
#'   call would read cells to know them.
#'
#' @return No return; signals a condition of class `r8_previewed`.
#'
#' @keywords internal
#' @noRd
previewed <- function(result, rows_after) {
  stop(structure(
    class = c("r8_previewed", "condition"),
    list(
      message = "r8preview(): the changes of the call.",
      call = NULL,
      result = result,
      rows_after = rows_after
    )
  ))
} # /R8::previewed


# %% previewed_from ----
#' Stop a call with the description of a preview body
#'
#' The routine `native` calls it with what the preview body of a function of R8
#' whose body is in Rust gives.
#'
#' @param description List: `result` and `rows_after`, as `previewed()` takes
#'   them.
#'
#' @return No return; signals a condition of class `r8_previewed`.
#'
#' @keywords internal
#' @noRd
previewed_from <- function(description) {
  previewed(description[["result"]], description[["rows_after"]])
} # /R8::previewed_from


# %% preview_result ----
#' The columns of a result, for previewed()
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
preview_result <- function(name, from = name, type, replaced = FALSE) {
  list(
    name = name,
    from = from,
    type = type,
    replaced = rep_len(replaced, length(name))
  )
} # /R8::preview_result


# %% preview_table ----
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
preview_table <- function(res, from, rows) {
  previewed(
    preview_result(
      names(res),
      from = from,
      type = r8_table_columns(res)[["type"]]
    ),
    rows
  )
} # /R8::preview_table


# %% preview_kinds ----
#' The types of the columns that expressions compute, for r8preview()
#'
#' @param x A value of a table.
#' @param exprs List: The expressions, by the names of the columns.
#' @param summary Logical: One value for each group.
#' @param types Optional list: For each expression, `NULL` or the column type
#'   of its `calc(type = )`.
#'
#' @return Character: The types; signals the error of an expression that does not
#'   fit the table.
#'
#' @keywords internal
#' @noRd
preview_kinds <- function(x, exprs, summary, types = NULL) {
  table_result(r8_table_kinds(x, exprs, summary, types), x)[["type"]]
} # /R8::preview_kinds


# %% preview_summary ----
#' Stop a call of a summary with what it would give
#'
#' @param x A value of a table.
#' @param exprs List: The expressions, by the names of the columns.
#' @param by Character: The key columns.
#' @param from Character: The column of `x` that each expression replaces, `NA`
#'   for a new one.
#' @param types Optional list: For each expression, `NULL` or the column type
#'   of its `calc(type = )`.
#'
#' @return No return.
#'
#' @keywords internal
#' @noRd
preview_summary <- function(x, exprs, by, from, types = NULL) {
  kinds <- preview_kinds(x, exprs, TRUE, types)
  keys <- r8_column_types(lapply(by, function(k) .subset2(x, k)))
  previewed(
    preview_result(
      c(by, names(exprs)),
      from = c(by, from),
      type = c(keys, kinds),
      replaced = c(rep(FALSE, length(by)), rep(TRUE, length(exprs)))
    ),
    if (length(by) == 0L) 1L
  )
} # /R8::preview_summary


# %% preview_set ----
#' Stop a call of r8set() with what it would give
#'
#' @param x A value of a table.
#' @param columns List: The entries of `r8set()`, by name.
#' @param computed Logical: Whether each entry is a `calc()` value.
#'
#' @return No return.
#'
#' @keywords internal
#' @noRd
preview_set <- function(x, columns, computed) {
  about <- r8_table_columns(x)
  keys <- names(columns)
  types <- rep(NA_character_, length(keys))
  if (any(computed)) {
    types[computed] <- preview_kinds(
      x,
      lapply(columns[computed], function(cl) unclass(cl)[["expr"]]),
      FALSE,
      lapply(columns[computed], function(cl) unclass(cl)[["type"]])
    )
  }
  if (any(!computed)) {
    types[!computed] <- r8_column_types(unname(columns[!computed]))
  }
  # A declared column keeps its type, against which its values are checked.
  at <- match(keys, about[["name"]])
  declared <- !is.na(at) & about[["declared"]][at]
  types[declared] <- about[["type"]][at[declared]]
  held <- about[["name"]] %in% keys
  type <- about[["type"]]
  type[held] <- types[match(about[["name"]][held], keys)]
  new <- is.na(at)
  previewed(
    preview_result(
      c(about[["name"]], keys[new]),
      from = c(about[["name"]], rep(NA_character_, sum(new))),
      type = c(type, types[new]),
      replaced = c(held, rep(TRUE, sum(new)))
    ),
    nrow(x)
  )
} # /R8::preview_set


# %% preview_map ----
#' Stop a call of r8map() over the columns of a table with what it would give
#'
#' @param x A value of a table.
#' @param f A `calc()` value, in which `col()` is each column.
#' @param columns Character: The columns mapped.
#' @param by Character: The key columns.
#'
#' @return No return.
#'
#' @keywords internal
#' @noRd
preview_map <- function(x, f, columns, by) {
  exprs <- r8_calc_mapped(unclass(f)[["expr"]], columns)
  if (inherits(exprs, "r8_refused")) {
    r8_raise(exprs[["record"]])
  }
  type <- unclass(f)[["type"]]
  preview_summary(
    x,
    exprs,
    by,
    from = columns,
    types = if (!is.null(type)) rep(list(type), length(columns))
  )
} # /R8::preview_map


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
    "type_changes",
    new_struct(
      "Changes",
      fields = list(
        call = type_character(),
        rows = type_integer(min = 0L),
        rows_after = type_option(type_integer(min = 0L)),
        columns = changes_columns_type
      ),
      description = "What a call of a table function would change."
    ),
    envir = ns
  )
  invisible(NULL)
} # /R8::declare_changes


# %% r8preview ----
#' What a call of a table function would change
#'
#' `r8preview(call)` takes a call of a table function, unevaluated, and returns what
#' it would change, without its result: the rows before and after, and each column
#' of the table before and after, with its name and its type. It evaluates the
#' call's arguments in the caller's frame and runs the function's checks, then
#' stops where the function would read cells. [r8explain()] gives how a call runs.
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
#'   and no `type_to`.
#'
#' @examples
#' r <- Raven(`Age (years)` = c(40, 52), sex = c("f", "m"), sbp = c(120, 135))
#' r8preview(r8clean_names(r))
#' r8preview(r8set(r, list(high = calc(sbp > 130), sbp = calc(sbp / 10))))
#' r8preview(r8summarize(r, list(n = calc(n())), by = "sex"))
#'
#' @export
r8preview <- function(call) {
  e <- substitute(call)
  env <- parent.frame()
  if (!is.call(e)) {
    r8_fail("r8preview_call", call = e)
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
    r8_fail("r8preview_call", call = e)
  }
  # The arguments evaluate before the call, as r8explain() evaluates them, so
  # that a table function in an argument runs and the outer call is previewed.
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
  before <- .r8_watch[["previewing"]]
  .r8_watch[["previewing"]] <- TRUE
  # The flag of R8's C code, which a function of R8 whose body is in Rust reads.
  before_c <- .Call(.r8_c_previewing, TRUE)
  on.exit(
    {
      .r8_watch[["previewing"]] <- before
      .Call(.r8_c_previewing, before_c)
    },
    add = TRUE
  )
  ended <- tryCatch(
    {
      eval(run, frame)
      NULL
    },
    r8_previewed = identity
  )
  .r8_watch[["previewing"]] <- before
  .Call(.r8_c_previewing, before_c)
  changes_of(
    x,
    ended[["result"]],
    ended[["rows_after"]],
    paste(deparse(e, width.cutoff = 500L), collapse = " ")
  )
} # /R8::r8preview


# %% changes_of ----
#' The value of R8::Changes of a call
#'
#' @param x A value of a table: the call's table.
#' @param result List: The columns of the result (`preview_result()`).
#' @param rows_after Optional Integer: The result's rows.
#' @param text Character: The call's text.
#'
#' @return A value of `R8::Changes`.
#'
#' @keywords internal
#' @noRd
changes_of <- function(x, result, rows_after, text) {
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
    )
  )
} # /R8::changes_of
