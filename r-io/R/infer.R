# infer.R
# ::R8.io::
# 2026- EDG rtemis.org

# The types of a table in memory: their inference, and the conversion of columns to
# them.
#
# spec: R8/io

# %% limits ----
#' The factors of limits
#'
#' A limit is a text of `<`, `<=`, `>`, `>=`, or the less-than-or-equal and
#' greater-than-or-equal signs, then optional spaces and a number, such as `<0.3`: a
#' value below or above the number, as a laboratory reports one outside its range of
#' measurement. `limits()` gives the factor of each side, by which a column of numbers
#' reads a limit: `limits(below = 0.5)` reads `<0.3` as 0.15. A side without a factor
#' reads no limit, and its texts do not read.
#'
#' The factors keep a value on its side of the limit: `below` is from 0 to 1, which
#' reads `<5` as a value from 0 to 5, and `above` is finite and 1 or more, which
#' reads `>1000` as 1000 or more. A limit of a negative number, such as `<-5`, does
#' not read under any factor, since a factor other than 1 moves its value across the
#' limit; the read lists it among the texts that do not read, with that reason.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param below Optional numeric \[0, 1\]: The factor of a limit below its number.
#' @param above Optional numeric \[1, Inf): The factor of a limit above its number.
#'
#' @return A value of the struct `R8io::Limits`, for the arguments `limits` and
#'   `limits_in` of [r8read_table()], [r8check_file()], [r8infer()], and
#'   [r8set_types()]; a factor outside its bounds is refused, of class
#'   `r8_value_error`.
#'
#' @examples
#' limits(below = 0.5)
#' limits(below = 0.5, above = 1)
#'
#' @export
limits <- function(..., below = NULL, above = NULL) {
  if (...length() > 0L) {
    R8::.refuse_dots(...)
  }
  type_limits(below = below, above = above)
} # /R8.io::limits


# %% r8infer ----
#' The types of a table in memory
#'
#' `r8infer()` decides the type of each column of text of a table, as
#' [r8read_table()] decides those of a file, on every cell, and leaves the table as
#' it is. A column of another type keeps its type: a factor its levels and its ordered
#' flag, a date-time its zone, and a civil date-time its type, whatever `time_zone`
#' is; a factor of no levels, which admits no value, is an
#' error. The report holds the types, as the
#' named list that `columns` of [R8::new_table_type()] and `types` of [r8set_types()]
#' take, with what each rests on.
#'
#' A text with a digit that does not fit is listed in `unread`, where
#' [r8set_types()] stops until `recode_in`, `na_strings_in`, or `limits` names it.
#'
#' @param x A value of `type_dyn(R8::Tabular)`: a data frame, an R8 table, or an object
#'   of another class that implements [R8::Tabular]. [R8::r8to_raven()]
#'   makes a table of a named list of columns.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param infer_types Character \{"smart", "strict"\}: How the columns of text are
#'   read, as [r8read_table()] reads them.
#' @param na_strings,na_strings_in,recode_in,limits,limits_in,categorical_text_max_levels,categorical_integer_max_levels,time_zone
#'   As [r8read_table()] takes them.
#' @param verbosity Integer \[0, Inf): 0 writes no message; 1 writes the message
#'   of the memory of the read where it needs more than half the setting
#'   `memory_limit` (section "Memory" of [r8read_table()]).
#'
#' @return A value of the struct `R8io::InferenceReport`: `rows`; `types`, the named
#'   list of the type of each column, the narrowest type that holds every cell: a
#'   double that admits `Inf` or `NaN` where a cell holds one, a factor of its levels
#'   with its ordered flag, a date-time of its zone (section "Time zones" of
#'   [r8read_table()]), and `type_option()` of it where
#'   the column has a missing cell; `columns`, a table of each column's type, the
#'   basis of the type, `type_basis` (`inferred`, `kept`, `few cells`, `text again`,
#'   `identifiers`, or `few values`), its cells, its missing cells, the share of its
#'   cells that fit, and its distinct values;
#'   `replaced`, a table of the texts read as missing cells or as other values;
#'   `unread`, a table of the texts that do not read; and `na_strings_in`, by column,
#'   the texts that `"smart"` made missing.
#'
#' @examples
#' raw <- data.frame(
#'   id = sprintf("%03d", 1:12),
#'   glucose = c(rep("5.4", 10), "pending", "6.1"),
#'   site = rep(c("A", "B"), 6)
#' )
#' rep <- r8infer(raw, categorical_text_max_levels = 4L)
#' rep
#' rep$types
#'
#' @export
r8infer <- function(
  x,
  ...,
  infer_types = "smart",
  na_strings = c("", "NA"),
  na_strings_in = NULL,
  recode_in = NULL,
  limits = NULL,
  limits_in = NULL,
  categorical_text_max_levels = NULL,
  categorical_integer_max_levels = NULL,
  time_zone = NULL,
  verbosity = 1L
) {
  if (...length() > 0L) {
    R8::.refuse_dots(...)
  }
  verbosity <- check_verbosity(verbosity)
  check_string(infer_types, "infer_types", c("smart", "strict"))
  columns <- table_columns(x)
  read <- read_columns(
    columns,
    NULL,
    infer_types,
    na_strings,
    na_strings_in,
    recode_in,
    limits,
    limits_in,
    categorical_text_max_levels,
    categorical_integer_max_levels,
    time_zone,
    "x",
    profile = TRUE,
    caller = "R8io::infer",
    verbosity = verbosity
  )
  unread <- read[["unread"]]
  types <- R8::.column_types(read[["types"]])
  type_inference_report(
    rows = length(columns[[1L]]),
    types = types,
    columns = columns_table(read, types),
    replaced = replaced_table(read),
    unread = file_unread_type(
      column = unread[["column"]],
      text = unread[["text"]],
      cells = as.integer(unread[["cells"]]),
      first_row = vapply(unread[["rows"]], `[[`, 0L, 1L)
    ),
    na_strings_in = read[["na_strings_in"]]
  )
} # /R8.io::r8infer


# %% r8set_types ----
#' Set the types of the columns of a table
#'
#' `r8set_types()` gives the table with each column that `types` names converted to
#' its type: a column of text read as a file's column of that declared type is read,
#' a column of the type kept, and a column of another type converted where its values
#' are of the type exactly (a whole double as an integer, an integer that a double
#' holds exactly as a double, a date-time at midnight as a date, and any value as
#' text). With
#' `infer_types` of `"smart"` or `"strict"`, the other columns of text are inferred,
#' as [r8read_table()] infers them, so that `r8set_types(x, infer_types = "smart")`
#' decides and converts in one call. The other columns stay as they are. A text that
#' does not read is an error that lists each text, with the call that completes it.
#' `keep_text_in` keeps the original texts of the columns it names, each in a column
#' `<name>.text` after it, as [r8read_table()] keeps them.
#'
#' A table holds no row names: a data frame whose row names are other than 1 to n
#' is refused (`rownames_refused`), as [R8::r8to_raven()] refuses it, and
#' `R8::r8to_raven(x, rownames_to = "rowname")` keeps them in a column of the
#' table that `r8set_types()` then takes.
#'
#' @param x A value of `type_dyn(R8::Tabular)`: a data frame, an R8 table, or an object
#'   of another class that implements [R8::Tabular]. [R8::r8to_raven()]
#'   makes a table of a named list of columns.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param types Optional named list: The types of columns, by name, as
#'   `columns` of [R8::new_table_type()] takes them, or `$types` of [r8infer()]:
#'   `list(id = type_integer(), glucose = type_option(type_double(min = 0)))`.
#' @param infer_types Character \{"none", "strict", "smart"\}: How the other columns
#'   of text are read.
#' @param na_strings,na_strings_in,recode_in,limits,limits_in,categorical_text_max_levels,categorical_integer_max_levels,keep_text_in,time_zone
#'   As [r8read_table()] takes them.
#' @param verbosity Integer \[0, Inf): 0 writes no message; 1 writes, where
#'   `infer_types` infers a column of text, the types of the columns and the texts
#'   it decided, and the message of the memory of the read where it needs more
#'   than half the setting `memory_limit` (section "Memory" of
#'   [r8read_table()]).
#'
#' @return An [R8::Raven], whose columns of `types` store their types and the unit
#'   and the description that a `column()` of `types` states, and whose other
#'   columns keep their facts ([R8::r8columns()]); raises
#'   `r8_value_error` where a text does not read, a column does not satisfy its type,
#'   or a data frame has row names, and `r8_argument_error` for a factor of no
#'   levels.
#'
#' @examples
#' raw <- data.frame(id = c("1", "2", "3"), glucose = c("5.4", "pending", "6.1"))
#' r8set_types(
#'   raw,
#'   types = list(id = R8::type_integer(), glucose = R8::type_option(R8::type_double())),
#'   na_strings_in = list(glucose = "pending")
#' )
#'
#' @export
r8set_types <- function(
  x,
  ...,
  types = NULL,
  infer_types = "none",
  na_strings = c("", "NA"),
  na_strings_in = NULL,
  recode_in = NULL,
  limits = NULL,
  limits_in = NULL,
  categorical_text_max_levels = NULL,
  categorical_integer_max_levels = NULL,
  keep_text_in = NULL,
  time_zone = NULL,
  verbosity = 1L
) {
  if (...length() > 0L) {
    R8::.refuse_dots(...)
  }
  verbosity <- check_verbosity(verbosity)
  check_string(infer_types, "infer_types", c("none", "strict", "smart"))
  if (is.data.frame(x) && !default_rownames(x)) {
    R8::.fail("rownames_refused", received = x)
  }
  columns <- table_columns(x)
  taken <- intersect(
    paste0(check_column_names(keep_text_in, "keep_text_in"), ".text"),
    names(columns)
  )
  if (length(taken) > 0L) {
    R8::.fail(
      "column_exists",
      argument = "keep_text_in",
      name = taken[[1L]],
      of = "table",
      received = taken[[1L]]
    )
  }
  types <- check_types(types, names(columns))
  declared <- if (length(types) > 0L) {
    declared_columns(R8::type_table(columns = types, open = TRUE))
  }
  read_here <- names(columns) %in%
    names(types) |
    (!identical(infer_types, "none") & vapply(columns, is.character, NA))
  label <- deparse_or(substitute(x), "x")
  read <- read_columns(
    columns[read_here],
    declared,
    if (identical(infer_types, "none")) "strict" else infer_types,
    na_strings,
    na_strings_in,
    recode_in,
    limits,
    limits_in,
    categorical_text_max_levels,
    categorical_integer_max_levels,
    time_zone,
    label,
    infer = !identical(infer_types, "none"),
    keep_text_in = keep_text_in,
    caller = "R8io::set_types",
    verbosity = verbosity
  )
  if (nrow(read[["unread"]]) > 0L) {
    R8::.raise(read_failure_record(
      label,
      read,
      NULL,
      paste0("r8infer(", label, ") gives a report"),
      R8::.received_json(x),
      limits = limits
    ))
  }
  if (verbosity >= 1L && length(read[["inference"]]) > 0L) {
    R8::.message(
      types_set_message(label, read[["rows"]], read[["inference"]]),
      "R8io::set_types"
    )
  }
  columns[read_here] <- read[["columns"]][names(columns)[read_here]]
  # Each column of original texts follows its column.
  of <- read[["of"]]
  for (k in rev(seq_along(of))) {
    at <- match(of[[k]], names(columns))
    columns <- append(columns, read[["columns"]][names(of)[[k]]], after = at)
  }
  # Each column keeps the facts that it has in `x`, and a column of `types`
  # takes those that its `column()` states.
  facts <- R8::.tabular_facts(x)
  facts[names(declared[["facts"]])] <- declared[["facts"]]
  out <- raven_of_read(columns, declared[["types"]], verbosity, facts)
  if (is.null(of)) out else R8::r8set(out, of = of)
} # /R8.io::r8set_types


# %% default_rownames ----
#' Whether the row names of a data frame are 1 to n
#'
#' The rule of [R8::r8to_raven()]: row names that R keeps in its compact form,
#' and the integers 1 to n, are a table's rows; any others are row names.
#'
#' @param x A data frame.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
default_rownames <- function(x) {
  if (.row_names_info(x) <= 0L) {
    return(TRUE)
  }
  rn <- attr(x, "row.names", exact = TRUE)
  is.integer(rn) && identical(rn, seq_along(rn))
} # /R8.io::default_rownames


# %% table_columns ----
#' The columns of a table
#'
#' @param x A value of `type_dyn(R8::Tabular)`.
#'
#' @return Named list of vectors; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
table_columns <- function(x) {
  columns <- R8::.tabular_columns(x)
  keys <- names(columns)
  vectors <- vapply(columns, function(v) is.atomic(v) && is.null(dim(v)), NA)
  if (length(columns) == 0L) {
    io_fail("no_columns", received = x)
  }
  if (anyDuplicated(keys) > 0L) {
    R8::.fail(
      "name_repeated",
      argument = "x",
      name = keys[[anyDuplicated(keys)]],
      received = keys[[anyDuplicated(keys)]]
    )
  }
  if (!all(vectors) || length(unique(lengths(columns))) != 1L) {
    at <- which(!vectors | lengths(columns) != length(columns[[1L]]))[[1L]]
    io_fail("column_not_vector", column = keys[[at]], received = columns[[at]])
  }
  columns
} # /R8.io::table_columns


# %% check_types ----
#' Check the types of columns
#'
#' @param types Named list of R8 field types, or `NULL`.
#' @param columns Character: The names of the table's columns.
#'
#' @return Named list; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
check_types <- function(types, columns) {
  if (is.null(types)) {
    return(list())
  }
  if (inherits(types, "R8io::InferenceReport")) {
    R8::.refuse_argument("types", types, "types")
  }
  types <- check_by_column(types, "types", "list(id = type_integer())")
  missing <- setdiff(names(types), columns)
  if (length(missing) > 0L) {
    R8::.fail("unknown_column", name = missing[[1L]], fields = columns)
  }
  types
} # /R8.io::check_types


# %% read_columns ----
#' Read columns of a table in memory as the columns of a file
#'
#' @param columns Named list of vectors.
#' @param declared What `declared_columns()` gives, or `NULL`.
#' @param infer_types Character: How the columns without a declared type are read.
#' @param na_strings,na_strings_in,recode_in,limits,limits_in,categorical_text_max_levels,categorical_integer_max_levels,time_zone
#'   As [r8read_table()] takes them.
#' @param label Character: The name of the table in messages.
#' @param infer Logical: Whether the columns without a declared type are inferred;
#'   otherwise they are not among `columns`.
#' @param profile Logical: Whether the read describes each column for a report.
#' @param keep_text_in Optional character: The columns whose original texts are kept.
#' @param caller Character: The qualified name of the function that reads, which
#'   the messages of its memory name.
#' @param verbosity Integer: 0 writes no message; 1 the message of the memory of
#'   the read.
#'
#' @return What `read_outcome()` gives.
#'
#' @keywords internal
#' @noRd
read_columns <- function(
  columns,
  declared,
  infer_types,
  na_strings,
  na_strings_in,
  recode_in,
  limits,
  limits_in,
  categorical_text_max_levels,
  categorical_integer_max_levels,
  time_zone,
  label,
  infer = TRUE,
  profile = FALSE,
  keep_text_in = NULL,
  caller = "R8io::infer",
  verbosity = 1L
) {
  keep_text_in <- check_column_names(keep_text_in, "keep_text_in")
  cell <- cell_arguments(
    infer_types,
    na_strings,
    na_strings_in,
    recode_in,
    limits,
    limits_in,
    categorical_text_max_levels,
    categorical_integer_max_levels,
    time_zone
  )
  for (arg in c("na_strings_in", "recode_in", "limits_in", "keep_text_in")) {
    named <- if (identical(arg, "keep_text_in")) {
      keep_text_in
    } else {
      names(cell[[arg]])
    }
    if (length(setdiff(named, names(columns))) > 0L) {
      io_fail(
        "column_not_read",
        argument = arg,
        name = setdiff(named, names(columns))[[1L]],
        read = names(columns),
        received = setdiff(named, names(columns))[[1L]]
      )
    }
  }
  res <- read_vectors(
    columns,
    declared[["columns"]],
    if (infer) cell[["other"]] else "character",
    cell[["na_strings"]],
    cell[["na_strings_in"]],
    cell[["recode_in"]],
    cell[["limits"]],
    cell[["limits_in"]],
    keep_text_in,
    TRUE,
    cell[["categoricals"]],
    1000L,
    cell[["time_zone"]],
    label,
    profile,
    R8::.memory_limit(),
    caller
  )
  read_outcome(res, label, declared, cell[["recode_in"]], verbosity)
} # /R8.io::read_columns
