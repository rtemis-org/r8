# file_infer.R
# ::R8::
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
#' @return A value of the struct `R8::Limits`, for the arguments `limits` and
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
    .refuse_dots(...)
  }
  type_limits(below = below, above = above)
} # /limits


# %% r8infer ----
#' The types of a table in memory
#'
#' `r8infer()` decides the type of each column of text of a table, as
#' [r8read_table()] decides those of a file, on every cell, and leaves the table as
#' it is. A column of another type keeps its type: a factor its levels and its ordered
#' flag, a date-time its zone, and a civil date-time its type, whatever `time_zone`
#' is; a factor of no levels, which admits no value, is an
#' error. The report holds the types, as the
#' named list that `columns` of [new_table_type()] and `types` of [r8set_types()]
#' take, with what each rests on.
#'
#' A text with a digit that does not fit is listed in `unread`, where
#' [r8set_types()] stops until `recode_in`, `na_strings_in`, or `limits` names it.
#'
#' `r8infer()` stores no value: the type of a column of date-times states its zone,
#' also where a value holds a fraction of a microsecond, such as that of
#' `Sys.time()`. [r8to_raven()] and [r8set_types()] refuse such a value
#' (`not_microsecond`) unless the type has `round_to_microsecond = TRUE`.
#'
#' @param x A value of `type_dyn(Tabular)`: a data frame, an R8 table, or an object
#'   of another class that implements [Tabular]. [r8to_raven()]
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
#' @return A value of the struct `R8::InferenceReport`: `rows`; `types`, the named
#'   list of the type of each column, the narrowest type that holds every cell: a
#'   double that admits `Inf` or `NaN` where a cell holds one, a factor of its levels
#'   with its ordered flag, a date-time of its zone (section "Time zones" of
#'   [r8read_table()]), with `na = TRUE` where
#'   the column has a missing cell; `columns`, a table of each column's type, the
#'   basis of the type, `type_basis` (`inferred`, `kept`, `few cells`, `text again`,
#'   `identifiers`, or `few values`), its cells, its missing cells, the share of its
#'   cells that fit, and its distinct values;
#'   `replaced`, a table of the texts read as missing cells or as other values;
#'   `unread`, a table of the texts that do not read; and `na_strings_in`, by column,
#'   the texts that `"smart"` made missing. `types` and `na_strings_in`, which the
#'   next call takes as its arguments, hold levels and texts of the data also where
#'   the option `r8.show_values` withholds them from the report's print (section
#'   "Values withheld" of [r8read_table()]).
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
    .refuse_dots(...)
  }
  verbosity <- check_verbosity(verbosity)
  check_string(infer_types, "infer_types", c("smart", "strict"))
  columns <- file_input_columns(x)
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
    caller = "R8::infer",
    verbosity = verbosity
  )
  unread <- read[["unread"]]
  types <- .column_types(read[["types"]])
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
} # /r8infer


# %% r8set_types ----
#' Set the types of the columns of a table
#'
#' `r8set_types()` gives the table with each column that `types` names converted to
#' its type: a column of text read as a file's column of that declared type is read,
#' a column of the type kept, and a column of another type converted where its values
#' are of the type exactly (a whole double as an integer, an integer that a double
#' holds exactly as a double, a date-time at midnight in its own zone as a date, and
#' any value as text). A column of date-times keeps its instants and its zone, as
#' [r8to_raven()] keeps them: a type of another zone refuses it (`zone_mismatch`),
#' and [type_posixct_open()] takes its zone. A date-time whose zone is unset reads
#' as no date, since its midnight depends on the session. A factor is converted to a
#' factor type as [r8to_raven()] converts it, which refuses levels in another order
#' (`levels_order`), absent levels (`levels_absent`), and another ordered flag; one of
#' which `recode_in` or a missing code names a level is read by the texts of its
#' labels. With
#' `infer_types` of `"smart"` or `"strict"`, the other columns of text are inferred,
#' as [r8read_table()] infers them, so that `r8set_types(x, infer_types = "smart")`
#' decides and converts in one call. The other columns stay as they are: those of an
#' R8 table keep their types, their constraints included, and the result keeps the
#' table's rules, which its new columns satisfy too ([r8rules()]). A text that
#' does not read is an error that lists each text, with the call that completes it.
#' `keep_text_in` keeps the original texts of the columns it names, each in a column
#' `<name>.text` after it, as [r8read_table()] keeps them.
#'
#' A table holds no row names: a data frame whose row names are other than 1 to n
#' is refused (`rownames_refused`), as [r8to_raven()] refuses it, and
#' `r8to_raven(x, rownames_to = "rowname")` keeps them in a column of the
#' table that `r8set_types()` then takes.
#'
#' @param x A value of `type_dyn(Tabular)`: a data frame, an R8 table, or an object
#'   of another class that implements [Tabular]. [r8to_raven()]
#'   makes a table of a named list of columns.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param types Optional named list: The types of columns, by name, as
#'   `columns` of [new_table_type()] takes them, or `$types` of [r8infer()]:
#'   `list(id = type_integer(), glucose = type_double(min = 0, na = TRUE))`.
#' @param infer_types Character \{"none", "strict", "smart"\}: How the other columns
#'   of text are read.
#' @param na_strings,na_strings_in,recode_in,limits,limits_in,categorical_text_max_levels,categorical_integer_max_levels,keep_text_in,time_zone
#'   As [r8read_table()] takes them.
#' @param verbosity Integer \[0, Inf): 0 writes no message; 1 writes, where
#'   `infer_types` infers a column of text, the types of the columns and the texts
#'   it decided, a condition of the classes `r8_info_types_set` and
#'   `r8_progress`, and the message of the memory of the read where it needs more
#'   than half the setting `memory_limit` (section "Memory" of
#'   [r8read_table()]).
#'
#' @return A [Raven], whose columns of `types` store their types and the unit
#'   and the description that a `column()` of `types` states, and whose other
#'   columns keep their types and their facts ([r8columns()]), with the rules of an
#'   R8 table; raises `r8_value_error` where a text does not read, a column does
#'   not satisfy its type, a row violates a rule, or a data frame has row names, and `r8_argument_error` for a factor of no
#'   levels.
#'
#' @examples
#' raw <- data.frame(id = c("1", "2", "3"), glucose = c("5.4", "pending", "6.1"))
#' r8set_types(
#'   raw,
#'   types = list(id = type_integer(), glucose = type_double(na = TRUE)),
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
    .refuse_dots(...)
  }
  verbosity <- check_verbosity(verbosity)
  check_string(infer_types, "infer_types", c("none", "strict", "smart"))
  if (is.data.frame(x) && !default_rownames(x)) {
    .fail("rownames_refused", received = x)
  }
  columns <- file_input_columns(x)
  taken <- intersect(
    paste0(check_column_names(keep_text_in, "keep_text_in"), ".text"),
    names(columns)
  )
  if (length(taken) > 0L) {
    .fail(
      "column_exists",
      argument = "keep_text_in",
      name = taken[[1L]],
      of = "table",
      received = taken[[1L]]
    )
  }
  types <- check_file_types(types, names(columns))
  declared <- if (length(types) > 0L) {
    declared_columns(type_table(columns = types, open = TRUE))
  }
  coded <- c(
    names(na_strings_in),
    names(recode_in),
    names(limits_in),
    keep_text_in
  )
  as_given <- factors_as_given(columns[names(types)], types, coded, na_strings)
  read_here <- names(columns) %in%
    names(types)[!as_given] |
    (!identical(infer_types, "none") & vapply(columns, is.character, NA))
  label <- deparse_or(substitute(x), "x")
  columns[read_here] <- whole_instants(
    columns[read_here],
    declared[["types"]]
  )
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
    caller = "R8::set_types",
    verbosity = verbosity
  )
  if (nrow(read[["unread"]]) > 0L) {
    r8_raise(read_failure_record(
      label,
      read,
      NULL,
      paste0("r8infer(", label, ") gives a report"),
      received = x,
      limits = limits
    ))
  }
  if (verbosity >= 1L && length(read[["inference"]]) > 0L) {
    .message(
      types_set_message(label, read[["rows"]], read[["inference"]]),
      "R8::set_types"
    )
  }
  read_names <- names(columns)[read_here]
  columns[read_here] <- read[["columns"]][read_names]
  # Each column of original texts follows its column.
  of <- read[["of"]]
  for (k in rev(seq_along(of))) {
    at <- match(of[[k]], names(columns))
    columns <- append(columns, read[["columns"]][names(of)[[k]]], after = at)
  }
  # Each column keeps the facts that it has in `x`, and a column of `types`
  # takes those that its `column()` states.
  facts <- .tabular_facts(x)
  facts[names(declared[["facts"]])] <- declared[["facts"]]
  out <- if (inherits(x, "r8_table")) {
    .set_facts(
      retyped_table(
        x,
        columns,
        c(read_names, names(of)),
        declared[["types"]],
        verbosity
      ),
      facts
    )
  } else {
    raven_of_read(columns, declared[["types"]], verbosity, facts)
  }
  if (is.null(of)) out else r8set(out, of = of)
} # /r8set_types


# %% retyped_table ----
#' An R8 table as a raven in which some columns are read again
#'
#' The columns that the call leaves as they are keep their types, with their
#' constraints, and the raven keeps the rules of `x`; a rule that reads an
#' optional column that `x` lacks is left, with [r8to_raven()]'s message
#' (`rules_dropped`). [r8set()] sets the other columns and checks their cells and
#' the rules that read them, and no other cell. spec: R8/io#the-package
#'
#' @param x An R8 table.
#' @param columns Named list: The columns of the result, in order: those of `x`,
#'   read or as they are, and those of original texts.
#' @param read Character: The names of the columns that the call read, and of
#'   those of original texts; every other column is that of `x`.
#' @param types Named list: The declared types of columns, or `NULL`.
#' @param verbosity Integer: As [r8to_raven()] takes it.
#'
#' @return A [Raven]; signals `r8_value_error`.
#'
#' @keywords internal
#' @noRd
retyped_table <- function(x, columns, read, types, verbosity) {
  out <- r8to_raven(x, verbosity = verbosity)
  # Only a column read can differ from that of `x`.
  held <- as.list(out)[match(read, names(out))]
  same <- unlist(Map(identical, unname(columns[read]), unname(held)))
  set <- names(columns) %in% c(read[!same], names(types))
  if (!any(set)) {
    return(out)
  }
  # A column without a declared type takes the type of its vector.
  inferred <- set & !(names(columns) %in% names(types))
  if (any(inferred)) {
    of_vectors <- .table_type(r8schema(do.call(Raven, columns[inferred])))
    types <- c(types, of_vectors[["types"]])
  }
  out <- r8set(out, columns[set], types = types, verbosity = verbosity)
  if (!identical(names(out), names(columns))) {
    out <- r8select(out, names(columns), verbosity = 0L)
  }
  out
} # /retyped_table


# %% file_input_columns ----
#' The columns of a table
#'
#' @param x A value of `type_dyn(Tabular)`.
#'
#' @return Named list of vectors; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
file_input_columns <- function(x) {
  columns <- .tabular_columns(x)
  keys <- names(columns)
  vectors <- vapply(columns, function(v) is.atomic(v) && is.null(dim(v)), NA)
  if (length(columns) == 0L) {
    io_fail("no_columns", received = x)
  }
  if (anyDuplicated(keys) > 0L) {
    .fail(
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
} # /file_input_columns


# %% check_file_types ----
#' Check the types of columns
#'
#' @param types Named list of R8 field types, or `NULL`.
#' @param columns Character: The names of the table's columns.
#'
#' @return Named list; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
check_file_types <- function(types, columns) {
  if (is.null(types)) {
    return(list())
  }
  if (inherits(types, "R8::InferenceReport")) {
    .refuse_argument("types", types, "types")
  }
  types <- check_by_column(types, "types", "list(id = type_integer())")
  missing <- setdiff(names(types), columns)
  if (length(missing) > 0L) {
    .fail("unknown_column", name = missing[[1L]], fields = columns)
  }
  types
} # /check_file_types


# %% whole_instants ----
#' The columns of a table with whole dates and date-times
#'
#' A read holds a date as whole days and a date-time as whole microseconds. A
#' date between two days (`not_integer`) and a date-time below the microsecond
#' (`not_microsecond`) that [r8set_types()] reads are refused as [r8to_raven()] refuses them, and a
#' date-time of a type with `round_to_microsecond = TRUE` is rounded as
#' [r8to_raven()] rounds it. A date-time beyond the range of [type_posixct()]
#' passes as given, since a missing code may name it. spec: R8/io#the-package
#'
#' @param columns Named list of vectors.
#' @param types Named list: The declared types of columns, or `NULL`.
#'
#' @return `columns`; signals `r8_value_error`.
#'
#' @keywords internal
#' @noRd
whole_instants <- function(columns, types) {
  at <- names(columns)[
    vapply(columns, inherits, NA, what = c("Date", "POSIXct"))
  ]
  if (length(at) == 0L) {
    return(columns)
  }
  # The largest magnitude of a date-time in seconds
  # (`rtemis_r8::access::POSIXCT_MICROS`).
  beyond <- lapply(columns[at], function(v) {
    if (inherits(v, "POSIXct")) which(abs(as.numeric(v)) > (2^52 - 1) / 1e6)
  })
  given <- Map(
    function(v, far) replace(unname(v), far, NA),
    columns[at],
    beyond
  )
  rounds <- at[vapply(at, function(k) rounds_to_microsecond(types[[k]]), NA)]
  out <- r8to_raven(
    list_frame(given),
    types = if (length(rounds) > 0L) {
      stats::setNames(
        rep(
          list(type_posixct_open(round_to_microsecond = TRUE, na = TRUE)),
          length(rounds)
        ),
        rounds
      )
    },
    verbosity = 0L
  )
  for (k in rounds) {
    columns[[k]] <- replace(out[[k]], beyond[[k]], columns[[k]][beyond[[k]]])
  }
  columns
} # /whole_instants


# %% factors_as_given ----
#' The factors that a factor type takes as they are
#'
#' A factor whose type is a factor type, and of which the call names no cell, is
#' converted as [r8to_raven()] converts it, which refuses levels in another order
#' (`levels_order`), absent levels (`levels_absent`), and another ordered flag
#' (`type_mismatch`). A factor of which a code of the call names a level is read by
#' the texts of its labels, as a column of text is, and one of no levels is refused
#' by the read (`factor_no_levels`). spec: R8/io#the-package
#'
#' @param columns Named list of vectors: The columns of `types`, in its order.
#' @param types Named list: The declared types of columns.
#' @param coded Character: The columns that `na_strings_in`, `recode_in`,
#'   `limits_in`, or `keep_text_in` names.
#' @param na_strings Character: The texts of missing cells.
#'
#' @return Logical: For each column, whether it is not read.
#'
#' @keywords internal
#' @noRd
factors_as_given <- function(columns, types, coded, na_strings) {
  vapply(
    names(columns),
    function(k) {
      v <- columns[[k]]
      is.factor(v) &&
        nlevels(v) > 0L &&
        !(k %in% coded) &&
        !any(levels(v) %in% na_strings) &&
        column_kind(types[[k]]) %in% c("factor", "factor_open")
    },
    NA
  )
} # /factors_as_given


# %% rounds_to_microsecond ----
#' Whether a type rounds a date-time below the microsecond
#'
#' @param type An R8 field type, or `NULL`.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
rounds_to_microsecond <- function(type) {
  if (identical(type[["kind"]], "option")) {
    type <- type[["inner"]]
  }
  isTRUE(type[["round_to_microsecond"]])
} # /rounds_to_microsecond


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
  caller = "R8::infer",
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
    .memory_limit(),
    caller
  )
  read_outcome(res, label, declared, cell[["recode_in"]], verbosity)
} # /read_columns
