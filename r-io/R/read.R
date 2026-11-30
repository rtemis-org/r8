# read.R
# ::R8.io::
# 2026- EDG rtemis.org

# Files of tables: what is read, what does not read, and the report of it.
#
# spec: R8/io

# %% r8read_table ----
#' Read a table from a file
#'
#' `r8read_table()` reads a CSV, TSV, or Parquet file as a value of a table type, and
#' `r8check_file()` reports what in the file does not read as the type or does not
#' satisfy its rules. Reading requires: it gives a value of the type, or an error that
#' lists what does not read. Checking looks: it raises no error for what it finds.
#'
#' @section With a type:
#' A column is read as it is declared. A cell whose text is not of its type is
#' collected with the other cells of the same text: 40 cells of `<0.1` in a column of
#' numbers are one decision. `recode_in` gives what such a text reads as, and
#' `na_strings_in` the texts that are missing. Both are lists by column, which a script
#' keeps beside the type and uses for the next file, where a new text is an error again.
#' The value of a recoded text is of the column's type; a text that reads as it is
#' cannot be recoded. A declared double reads a whole number where a double holds it
#' exactly: `9007199254740993` (2^53 + 1) does not read, and a number with a fraction
#' reads as the nearest double.
#'
#' A column of the file that the type does not declare is read, with
#' `infer_types`, where the type is open, and is an error where it is not.
#'
#' @section Without a type:
#' With `infer_types = "strict"`, a column has the first of these types that every
#' cell has: logical, integer, double, date, and date-time. Otherwise it is text, with
#' the cells as they are in the file. Every cell is read, and none is changed to fit:
#' a column with a number that has zeros before it, such as `00123`, is text. With
#' `infer_types = "none"`, every column is text.
#'
#' With `infer_types = "smart"`, a column has the first of logical, number, date, and
#' date-time that 90% of its sampled cells fit, leaving out missing codes, and is text
#' otherwise. The sample of a CSV file is 100 rows at each of 100 places spaced evenly
#' through it, the first and the last rows included, and the whole file where it has
#' 10,000 rows or fewer; that of a Parquet file is the same places by row. A number
#' is an integer where every one is whole and none is a limit. A number with a zero
#' before its digits, a sign `+`, or beyond 2^53 marks a column of identifiers, which
#' is text. Then every cell is read: a text without a digit that does not fit is
#' missing, and counted by its text; a text with a digit that does not fit, and a
#' limit whose side has no factor, are errors that list each text; and a column of
#' which fewer than 90% of the cells fit, or one with a cell that marks identifiers,
#' is read again as text. A column of fewer than 10 sampled cells is read as
#' `"strict"` reads it. `recode_in` and `limits_in` of such a column are checked
#' against the type that the samples decide, and one that does not apply, such as a
#' text that reads as it is, is an error. At `verbosity` 1, the read writes a message
#' of the types and the texts it decided.
#'
#' @section Limits:
#' A limit is a text of `<`, `<=`, `>`, `>=`, or their signs of one character, then
#' optional spaces and a number, such as `<0.3`. In a column of numbers, declared or
#' decided by `"smart"`, `limits` reads it as its number times the factor of its side:
#' `limits = limits(below = 0.5)` reads `<0.3` as 0.15. `limits_in` gives the factors
#' of single columns, `limits_in = list(ferritin = limits(above = 1))`, and a side it
#' does not give keeps that of `limits`. A text of `recode_in` takes precedence.
#' `limits` is an error where no column holds numbers, as a declared column or one
#' that `"smart"` decides, and so is `limits_in` of a column that holds none.
#'
#' @section Original texts:
#' `keep_text_in` names columns whose original texts the read keeps. For each column
#' `crp` it names, the table holds a column of text `crp.text`, after `crp` where no
#' type declares `crp` and after the declared columns otherwise. It holds the text of
#' each cell that did not read as written: a text of `recode_in`, a missing code
#' other than the empty cell, a limit, and a text that `"smart"` makes missing. It is
#' missing where the cell read as written. [R8::r8columns()] states that `crp.text`
#' is `of` `crp`, and [R8::r8filter()] finds the cells by their texts:
#' `r8filter(x, rule(crp.text == "<0.3"))`. A column `crp.text` of the file is an
#' error, as is a closed type, which holds no column that it does not declare.
#'
#' @section Categorical columns:
#' `categorical_text_max_levels` reads an inferred column of text, other than one of
#' identifiers, as a factor where its distinct texts number at most that many;
#' `categorical_integer_max_levels` reads an inferred column of integers as a factor
#' where its values are exactly `0..k` or `1..k` and number at most that many. Each
#' level has at least 5 cells on average, over every cell of the column. The levels of
#' text are its texts in code-point order, and those of integers their values in
#' numeric order. A declared column is never changed.
#'
#' @section Texts of each type:
#' A logical is `TRUE`, `True`, or `true`, or their opposites. A number has a decimal
#' point. A date is `2024-01-31`. A date-time is `2024-01-31T10:00:00Z` or
#' `2024-01-31 10:00:00+01:00`, with an offset, or `2024-01-31 10:00:00`, without
#' one, which is the clock reading of `time_zone`; the seconds may be left out,
#' `2024-01-31 10:00`, and an offset is `Z`, `+01:00`, `+0100`, or `+01`. Spaces
#' around one of these are not part of it.
#'
#' @section Parquet:
#' A column has the type that the file stores: BOOLEAN is logical; INT32, INT64, and
#' the other integers are integer where every value is one of R8's integers, double
#' where every value is within 2^53, and text otherwise; FLOAT and DOUBLE are double;
#' STRING is text, as are ENUM, JSON, and UUID; DATE is a date; TIMESTAMP is a
#' date-time, and one without a time zone is the clock reading of `time_zone`; DECIMAL
#' is integer at scale 0, and double otherwise. A string is not read as a number
#' unless the type declares its column so. A raw BYTE_ARRAY, INT96, TIME, and a nested
#' or repeated column are an error that names the column.
#'
#' With a type, a stored value is read where it is of the declared type exactly: a
#' whole double as an integer, an integer within 2^53 as a double, a date-time at
#' midnight as a date, and any value as text. Another value does not read, and is
#' reported by its text as a CSV holds it, which `recode_in` and `na_strings` name:
#' `recode_in = list(n = c("2.5" = 2L))`. A string is a quoted text of a CSV.
#'
#' @section Time zones:
#' A date-time without an offset, a CSV text such as `2024-03-10 08:15:00` or a
#' Parquet TIMESTAMP that is not adjusted to UTC, is the instant at which a clock in
#' `time_zone` shows it. A clock reading that the zone skips or shows twice, at a
#' change of daylight saving time, does not read. The database of zones is that of the
#' package, the same on every platform.
#'
#' @section Missing cells:
#' A cell is missing where its text is exactly one of `na_strings` or of the column's
#' `na_strings_in`, and a quoted cell as an unquoted one, as `read.csv()` and readr
#' read it: a quoted `""` is missing under the default codes, and is counted among the replaced
#' texts. `na_strings = ""` keeps the text `"NA"`. With `na_quoted = FALSE`, a quoted
#' `""` or `"NA"` is a text in a column of text, unless `na_strings_in` names it, as
#' `data.table::fread()` reads it: the files of `write.csv()`, of PostgreSQL, and of
#' [r8write_table()] quote a text and leave a missing cell unquoted. A string `""` or
#' `"NA"` of a Parquet file is a text, and the file's nulls are its missing cells.
#'
#' @section Malformed files:
#' A quote that is not closed, characters after a closing quote, a line with another
#' number of cells than the header, a name that repeats in the header or is missing,
#' and bytes that are no text in `encoding` are errors with the line.
#'
#' @param file Character: The file. A CSV or TSV file whose name ends in `.gz` is
#'   decompressed.
#' @param type Optional table type: An R8 table type ([R8::new_table_type()]), or an
#'   [R8::type_table()], of which the result is a [R8::Raven].
#' @param infer_types Character \{"strict", "smart", "none"\}: How the columns without
#'   a declared type are read.
#' @param na_strings Character: The texts of missing cells.
#' @param na_strings_in Optional named list: Further texts of missing cells, by column:
#'   `list(age = "-99")`.
#' @param na_quoted Logical: Whether a missing code makes a quoted cell of a CSV or TSV
#'   file missing, as it does an unquoted one.
#' @param recode_in Optional named list: The values that texts read as, by column:
#'   `list(lab = c("<0.1" = 0.1))`.
#' @param limits Optional [limits()]: The factors of the limits of every column of
#'   numbers.
#' @param limits_in Optional named list of [limits()]: The factors of the limits of
#'   columns, by name.
#' @param categorical_text_max_levels Optional integer \[1, Inf): The most levels of
#'   an inferred column of text that is read as a factor.
#' @param categorical_integer_max_levels Optional integer \[1, Inf): The most levels
#'   of an inferred column of integer codes that is read as a factor.
#' @param keep_text_in Optional character: The columns whose original texts are kept,
#'   each in a column `<name>.text`.
#' @param format Optional character \{"csv", "tsv", "parquet"\}: The format; `NULL`
#'   takes it from the name of the file.
#' @param delimiter Optional character: The character between two cells of a CSV or
#'   TSV file; `NULL` takes it from the format.
#' @param encoding Optional character \{"UTF-8", "latin1", "windows-1252"\}: The
#'   encoding of a CSV or TSV file; `NULL` is UTF-8. A file that begins with the mark
#'   of UTF-16 is read as such.
#' @param time_zone Character: The IANA name of the time zone of the date-times without
#'   an offset, such as `"America/New_York"`.
#' @param verbosity Integer \[0, Inf): 0 writes no message; 1 writes, after a read
#'   with `infer_types = "smart"`, the types and the texts it decided.
#'
#' @return `r8read_table()`: A value of `type`, or a [R8::Raven]; raises
#'   `r8_value_error` with the report, in the field `report`, where a cell does not
#'   read, and `r8_file_error` for a malformed file.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' file <- tempfile(fileext = ".csv")
#' writeLines(c("id,lab", "1,0.4", "2,<0.1", "3,12"), file)
#' r8read_table(file)
#'
#' Labs <- R8::new_table_type("Labs", columns = list(
#'   id = R8::type_integer(),
#'   lab = R8::type_double(min = 0)
#' ))
#' try(r8read_table(file, Labs))
#' r8check_file(file, Labs)$unread
#' r8read_table(file, Labs, recode_in = list(lab = c("<0.1" = 0.1)))
#' unlink(file)
#' options(op)
#'
#' @export
r8read_table <- function(
  file,
  type = NULL,
  infer_types = "strict",
  na_strings = c("", "NA"),
  na_strings_in = NULL,
  na_quoted = TRUE,
  recode_in = NULL,
  limits = NULL,
  limits_in = NULL,
  categorical_text_max_levels = NULL,
  categorical_integer_max_levels = NULL,
  keep_text_in = NULL,
  format = NULL,
  delimiter = NULL,
  encoding = NULL,
  time_zone = "UTC",
  verbosity = 1L
) {
  verbosity <- check_verbosity(verbosity)
  columns <- declared_columns(type)
  read <- read_file(
    file,
    columns,
    infer_types,
    na_strings,
    na_strings_in,
    recode_in,
    limits,
    limits_in,
    categorical_text_max_levels,
    categorical_integer_max_levels,
    format,
    delimiter,
    encoding,
    time_zone,
    limit = 1000L,
    profile = !is.null(type),
    keep_text_in = keep_text_in,
    na_quoted = na_quoted
  )
  if (nrow(read[["unread"]]) > 0L || read[["lines"]][["all"]] > 0) {
    report <- if (is.null(type)) {
      NULL
    } else {
      file_report(file, read, type, columns, 1000L)
    }
    file_expr <- written_as(substitute(file), "file")
    io_abort(
      unread_message(
        basename(file),
        read,
        type,
        if (is.null(type)) {
          paste0(
            "r8infer(r8read_table(",
            file_expr,
            ", infer_types = \"none\")) gives a report."
          )
        } else {
          paste0(
            "r8check_file(",
            file_expr,
            ", ",
            written_as(substitute(type), "type"),
            ") gives a report."
          )
        }
      ),
      class = "r8_value_error",
      data = list(report = report)
    )
  }
  if (verbosity >= 1L && !is.null(read[["message"]])) {
    R8::.message(read[["message"]], "r8read_table")
  }
  out <- if (is.null(type) || !inherits(type, "r8_type")) {
    raven_of_read(read[["columns"]], columns)
  } else {
    do.call(type, read[["columns"]])
  }
  if (!is.null(type) && !inherits(type, "r8_type")) {
    R8::r8validate(out, type)
  }
  if (is.null(read[["of"]])) out else R8::r8annotate(out, of = read[["of"]])
} # /R8.io::r8read_table


# %% raven_of_read ----
#' A raven of the columns that a read gives
#'
#' A raven's column of doubles is finite; a declared column whose type admits
#' infinite values or NaN admits them in the raven too.
#'
#' @param columns Named list: The columns.
#' @param declared What `declared_columns()` gives, or `NULL`.
#'
#' @return A [R8::Raven].
#'
#' @keywords internal
#' @noRd
raven_of_read <- function(columns, declared) {
  types <- declared[["types"]]
  flags <- list()
  for (k in intersect(names(types), names(columns))) {
    t <- unclass(types[[k]])
    if (identical(t[["kind"]], "option")) {
      t <- unclass(t[["inner"]])
    }
    if (
      identical(t[["kind"]], "double") &&
        (isTRUE(t[["infinite"]]) || isTRUE(t[["nan"]]))
    ) {
      flags[[k]] <- R8::type_double(
        infinite = isTRUE(t[["infinite"]]),
        nan = isTRUE(t[["nan"]])
      )
    }
  }
  if (length(flags) == 0L) {
    return(do.call(R8::Raven, columns))
  }
  R8::r8to_raven(frame_of(columns), types = flags)
} # /R8.io::raven_of_read


# %% frame_of ----
#' A data frame of columns of one length, without a copy
#'
#' @param columns Named list: The columns, at least one.
#'
#' @return A data frame.
#'
#' @keywords internal
#' @noRd
frame_of <- function(columns) {
  attr(columns, "row.names") <- .set_row_names(length(columns[[1L]]))
  class(columns) <- "data.frame"
  columns
} # /R8.io::frame_of


# %% r8check_file ----
#' @rdname r8read_table
#'
#' @param against A table type: an R8 table type, or an [R8::type_table()].
#' @param limit Integer: The problems listed for each column and rule.
#'
#' @return `r8check_file()`: A value of the struct `R8io::FileReport`, which extends
#'   `R8::Report` ([R8::r8check()]) with `file`; `unread`, a table of the texts that do
#'   not read, with the number of their cells and the first row; `recoded`, a table of
#'   the texts that `recode_in` names, with their values and the number of their cells;
#'   `lines`, the lines that have another number of cells than the header; `columns`,
#'   a table of each column's type, the basis of the type, `type_basis` (`declared`,
#'   `inferred`, `kept`, `few cells`, `text again`, `identifiers`, or `few values`),
#'   its cells, its missing cells, the share of its cells that fit where samples
#'   decided it, and its distinct values; and `replaced`, a table of the texts read as missing cells or as other
#'   values, with their values, cells, first rows, and why. The
#'   cells that do not read are among `problems` with the code `unread`, and a rule has
#'   no answer in their rows.
#'
#' @export
r8check_file <- function(
  file,
  against,
  limit = 1000L,
  infer_types = "strict",
  na_strings = c("", "NA"),
  na_strings_in = NULL,
  na_quoted = TRUE,
  recode_in = NULL,
  limits = NULL,
  limits_in = NULL,
  categorical_text_max_levels = NULL,
  categorical_integer_max_levels = NULL,
  format = NULL,
  delimiter = NULL,
  encoding = NULL,
  time_zone = "UTC"
) {
  if (
    !is.numeric(limit) ||
      length(limit) != 1L ||
      is.na(limit) ||
      limit < 0 ||
      limit != round(limit) ||
      limit > .Machine[["integer.max"]]
  ) {
    io_abort(
      "`limit` is a number of rows, such as 1000.",
      class = "r8_argument_error"
    )
  }
  columns <- declared_columns(against, "against")
  if (is.null(columns)) {
    type_refused("against")
  }
  read <- read_file(
    file,
    columns,
    infer_types,
    na_strings,
    na_strings_in,
    recode_in,
    limits,
    limits_in,
    categorical_text_max_levels,
    categorical_integer_max_levels,
    format,
    delimiter,
    encoding,
    time_zone,
    limit = as.integer(limit),
    profile = TRUE,
    na_quoted = na_quoted
  )
  file_report(file, read, against, columns, as.integer(limit))
} # /R8.io::r8check_file


# %% declared_columns ----
#' The columns of the type that a file is read as
#'
#' @param type The type, or `NULL`.
#' @param arg Character: The argument.
#'
#' @return What `R8::.table_type()` gives, or `NULL` without a type; signals
#'   `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
declared_columns <- function(type, arg = "type") {
  if (is.null(type)) {
    return(NULL)
  }
  columns <- R8::.table_type(type)
  if (is.null(columns)) {
    type_refused(arg)
  }
  columns
} # /R8.io::declared_columns

type_refused <- function(arg) {
  io_abort(
    "`",
    arg,
    "` is a table type, of new_table_type() or of type_table().",
    class = "r8_argument_error"
  )
} # /R8.io::type_refused


# %% check_string ----
#' Check that an argument is one string of a set
#'
#' @param x The argument.
#' @param arg Character: Its name.
#' @param values Character: The set.
#'
#' @return `x`; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
check_string <- function(x, arg, values) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !x %in% values) {
    said <- paste0("\"", values, "\"")
    n <- length(said)
    io_abort(
      "`",
      arg,
      "` is ",
      if (n == 2L) {
        paste(said, collapse = " or ")
      } else {
        paste0(paste(said[-n], collapse = ", "), ", or ", said[[n]])
      },
      ".",
      class = "r8_argument_error"
    )
  }
  x
} # /R8.io::check_string


# %% check_texts ----
#' Check that an argument holds texts
#'
#' @param x The argument.
#' @param arg Character: Its name.
#'
#' @return Character, in UTF-8; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
check_texts <- function(x, arg) {
  if (!is.character(x) || is.object(x) || anyNA(x)) {
    io_abort(
      "`",
      arg,
      "` holds texts of missing cells, such as c(\"\", \"NA\").",
      class = "r8_argument_error"
    )
  }
  enc2utf8(x)
} # /R8.io::check_texts


# %% check_column_names ----
#' Check that an argument names columns
#'
#' @param x The argument, or `NULL`.
#' @param arg Character: Its name.
#'
#' @return Character, in UTF-8; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
check_column_names <- function(x, arg) {
  if (is.null(x)) {
    return(character())
  }
  if (!is.character(x) || is.object(x) || anyNA(x) || !is.null(names(x))) {
    io_abort(
      "`",
      arg,
      "` holds names of columns, such as c(\"crp\", \"ferritin\").",
      class = "r8_argument_error"
    )
  }
  enc2utf8(x)
} # /R8.io::check_column_names


# %% check_by_column ----
#' Check that an argument is a named list by column
#'
#' @param x The argument, or `NULL`.
#' @param arg Character: Its name.
#' @param form Character: The form, for the message.
#'
#' @return Named list; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
check_by_column <- function(x, arg, form) {
  if (is.null(x)) {
    return(list())
  }
  keys <- names(x)
  if (
    !is.list(x) ||
      is.object(x) ||
      length(keys) != length(x) ||
      anyNA(keys) ||
      !all(nzchar(keys)) ||
      anyDuplicated(keys) > 0L
  ) {
    io_abort(
      "`",
      arg,
      "` is a list by the names of columns: ",
      arg,
      " = ",
      form,
      ".",
      class = "r8_argument_error"
    )
  }
  names(x) <- enc2utf8(keys)
  x
} # /R8.io::check_by_column


# %% check_recode ----
#' Check the values that texts read as
#'
#' @param x Named list, or `NULL`.
#'
#' @return Named list of named vectors; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
check_recode <- function(x) {
  form <- "list(lab = c(\"<0.1\" = 0.1))"
  x <- check_by_column(x, "recode_in", form)
  for (key in names(x)) {
    v <- x[[key]]
    if (
      !is.atomic(v) ||
        is.factor(v) ||
        length(v) == 0L ||
        is.null(names(v)) ||
        anyNA(names(v))
    ) {
      io_abort(
        "`recode_in` gives, for each column, values named by their texts: recode_in = ",
        form,
        ".",
        class = "r8_argument_error"
      )
    }
    if (anyNA(v)) {
      io_abort(
        "`recode_in` gives NA for ",
        quoted(names(v)[is.na(v)][[1L]]),
        " of `",
        key,
        "`; na_strings_in = list(",
        key,
        " = ",
        quoted(names(v)[is.na(v)][[1L]]),
        ") makes the cells missing.",
        class = "r8_argument_error"
      )
    }
    if (is.character(v)) {
      x[[key]] <- stats::setNames(enc2utf8(v), names(v))
    }
    names(x[[key]]) <- enc2utf8(names(v))
  }
  x
} # /R8.io::check_recode


# %% file_format ----
#' The format of a file
#'
#' @param file Character: The file.
#' @param format,delimiter,encoding The arguments.
#'
#' @return List: `format`, `delimiter`, an integer, `encoding`, and `compressed`;
#'   signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
file_format <- function(file, format, delimiter, encoding = NULL) {
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    io_abort("`file` is one path.", class = "r8_argument_error")
  }
  formats <- c("csv", "tsv", "parquet")
  compressed <- grepl("\\.gz$", file, ignore.case = TRUE)
  if (is.null(format)) {
    name <- tolower(sub("\\.gz$", "", file, ignore.case = TRUE))
    format <- sub("^.*\\.", "", basename(name))
    if (!format %in% formats) {
      io_abort(
        "The name of `",
        basename(file),
        "` does not end in .csv, .tsv, or .parquet; `format` gives the format: ",
        "format = \"csv\".",
        class = "r8_argument_error"
      )
    }
  } else {
    check_string(format, "format", formats)
  }
  if (identical(format, "parquet")) {
    for (arg in c("delimiter", "encoding")) {
      if (!is.null(get(arg))) {
        io_abort(
          "`",
          arg,
          "` is an argument of a CSV or TSV file; a Parquet file has none.",
          class = "r8_argument_error"
        )
      }
    }
    if (compressed) {
      io_abort(
        "A Parquet file compresses its own pages; its name does not end in .gz.",
        class = "r8_argument_error"
      )
    }
    return(list(format = format, compressed = FALSE))
  }
  if (is.null(delimiter)) {
    delimiter <- if (identical(format, "tsv")) "\t" else ","
  }
  code <- if (
    is.character(delimiter) && length(delimiter) == 1L && !is.na(delimiter)
  ) {
    utf8ToInt(enc2utf8(delimiter))
  }
  if (length(code) != 1L || code > 127L || code %in% c(0L, 10L, 13L, 34L)) {
    io_abort(
      "`delimiter` is one ASCII character other than a quote and the end of a line, ",
      "such as \";\".",
      class = "r8_argument_error"
    )
  }
  if (is.null(encoding)) {
    encoding <- "UTF-8"
  }
  check_string(encoding, "encoding", c("UTF-8", "latin1", "windows-1252"))
  list(
    format = format,
    delimiter = code,
    encoding = encoding,
    compressed = compressed
  )
} # /R8.io::file_format


# %% read_file ----
#' Read the columns of a file
#'
#' @param file,infer_types,na_strings,na_strings_in,recode_in,limits,limits_in,categorical_text_max_levels,categorical_integer_max_levels,format,delimiter,encoding,time_zone
#'   As [r8read_table()] takes them.
#' @param declared What `declared_columns()` gives.
#' @param limit Integer: The cells that do not read that each column lists.
#' @param profile Logical: Whether the read describes each column for a report.
#' @param keep_text_in,na_quoted As [r8read_table()] takes them.
#'
#' @return What `read_delimited()` or `read_parquet()` gives, with data frames; signals
#'   `r8_argument_error` and `r8_file_error`.
#'
#' @keywords internal
#' @noRd
read_file <- function(
  file,
  declared,
  infer_types,
  na_strings,
  na_strings_in,
  recode_in,
  limits,
  limits_in,
  categorical_text_max_levels,
  categorical_integer_max_levels,
  format,
  delimiter,
  encoding,
  time_zone,
  limit,
  profile = FALSE,
  keep_text_in = NULL,
  na_quoted = TRUE
) {
  form <- file_format(file, format, delimiter, encoding)
  keep_text_in <- check_column_names(keep_text_in, "keep_text_in")
  if (!is.logical(na_quoted) || length(na_quoted) != 1L || is.na(na_quoted)) {
    io_abort(
      "`na_quoted` is TRUE or FALSE: whether a missing code makes a quoted cell missing.",
      class = "r8_argument_error"
    )
  }
  if (identical(form[["format"]], "parquet") && !na_quoted) {
    io_abort(
      "`na_quoted` is an argument of a CSV or TSV file; the nulls of a Parquet file ",
      "are its missing cells.",
      class = "r8_argument_error"
    )
  }
  open <- is.null(declared) || isTRUE(declared[["open"]])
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
  path <- path.expand(file)
  if (!file.exists(path) || dir.exists(path)) {
    io_abort("`", file, "` is not a file.", class = "r8_file_error")
  }
  columns <- declared[["columns"]]
  res <- if (identical(form[["format"]], "parquet")) {
    read_parquet(
      path,
      as.character(columns[["name"]]),
      as.character(columns[["kind"]]),
      as.list(columns[["levels"]]),
      cell[["other"]],
      cell[["na_strings"]],
      cell[["na_strings_in"]],
      cell[["recode_in"]],
      cell[["limits"]],
      cell[["limits_in"]],
      keep_text_in,
      open,
      cell[["categoricals"]],
      limit,
      cell[["time_zone"]],
      basename(file),
      profile
    )
  } else {
    read_delimited(
      if (form[["compressed"]]) unpacked(path),
      path,
      form[["delimiter"]],
      form[["encoding"]],
      as.character(columns[["name"]]),
      as.character(columns[["kind"]]),
      as.list(columns[["levels"]]),
      cell[["other"]],
      cell[["na_strings"]],
      cell[["na_strings_in"]],
      cell[["recode_in"]],
      cell[["limits"]],
      cell[["limits_in"]],
      keep_text_in,
      open,
      cell[["categoricals"]],
      limit,
      cell[["time_zone"]],
      basename(file),
      profile,
      na_quoted
    )
  }
  read_outcome(res, basename(file), declared, cell[["recode_in"]])
} # /R8.io::read_file


# %% cell_arguments ----
#' Check the arguments that read the cells of columns
#'
#' @param infer_types,na_strings,na_strings_in,recode_in,limits,limits_in,categorical_text_max_levels,categorical_integer_max_levels,time_zone
#'   As [r8read_table()] takes them.
#'
#' @return List: `other`, the kind of the columns without a declared type, and the
#'   arguments as the binding takes them; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
cell_arguments <- function(
  infer_types,
  na_strings,
  na_strings_in,
  recode_in,
  limits,
  limits_in,
  categorical_text_max_levels,
  categorical_integer_max_levels,
  time_zone
) {
  check_string(infer_types, "infer_types", c("strict", "smart", "none"))
  if (!is.character(time_zone) || length(time_zone) != 1L || is.na(time_zone)) {
    io_abort(
      "`time_zone` is the IANA name of a time zone, such as \"America/New_York\".",
      class = "r8_argument_error"
    )
  }
  categoricals <- c(
    check_levels(categorical_text_max_levels, "categorical_text_max_levels"),
    check_levels(
      categorical_integer_max_levels,
      "categorical_integer_max_levels"
    )
  )
  if (identical(infer_types, "none") && any(categoricals > 0L)) {
    io_abort(
      "`infer_types = \"none\"` reads every column as text; categorical columns are ",
      "inferred with `infer_types = \"strict\"` or `\"smart\"`.",
      class = "r8_argument_error"
    )
  }
  na_strings_in <- check_by_column(
    na_strings_in,
    "na_strings_in",
    "list(age = \"-99\")"
  )
  limits_in <- check_by_column(
    limits_in,
    "limits_in",
    "list(ferritin = limits(above = 1))"
  )
  list(
    other = switch(
      infer_types,
      strict = "infer",
      smart = "smart",
      none = "character"
    ),
    na_strings = check_texts(na_strings, "na_strings"),
    na_strings_in = lapply(na_strings_in, check_texts, "na_strings_in"),
    recode_in = check_recode(recode_in),
    limits = limits_factors(limits, "limits"),
    limits_in = lapply(limits_in, limits_factors, "limits_in"),
    categoricals = categoricals,
    time_zone = enc2utf8(time_zone)
  )
} # /R8.io::cell_arguments


# %% check_levels ----
#' Check a number of levels
#'
#' @param x The argument, or `NULL`.
#' @param arg Character: Its name.
#'
#' @return Integer: The number, 0 for `NULL`; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
check_levels <- function(x, arg) {
  if (is.null(x)) {
    return(0L)
  }
  if (
    !is.numeric(x) ||
      length(x) != 1L ||
      is.na(x) ||
      x < 1 ||
      x != round(x) ||
      x > .Machine[["integer.max"]]
  ) {
    io_abort(
      "`",
      arg,
      "` is a whole number of at least 1, such as 10, or NULL.",
      class = "r8_argument_error"
    )
  }
  as.integer(x)
} # /R8.io::check_levels


# %% check_verbosity ----
#' Check a verbosity
#'
#' @param x The argument.
#'
#' @return Integer; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
check_verbosity <- function(x) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < 0 || x != round(x)) {
    io_abort(
      "`verbosity` is a whole number of at least 0: 0 writes no message.",
      class = "r8_argument_error"
    )
  }
  as.integer(x)
} # /R8.io::check_verbosity


# %% read_outcome ----
#' What the binding read, or the error of what it refused
#'
#' @param res What `read_delimited()`, `read_parquet()`, or `read_vectors()` gives.
#' @param label Character: The name of the file or the table.
#' @param declared What `declared_columns()` gives.
#' @param recode_in Named list: The values of texts, checked.
#'
#' @return `res`, with data frames; signals `r8_argument_error` and `r8_file_error`.
#'
#' @keywords internal
#' @noRd
read_outcome <- function(res, label, declared, recode_in) {
  columns <- declared[["columns"]]
  if (!is.null(res[["refused"]])) {
    if (identical(res[["refused"]], "argument")) {
      io_abort(res[["message"]], ".", class = "r8_argument_error")
    }
    io_abort(
      "`",
      label,
      "` does not read: ",
      res[["message"]],
      if (identical(res[["refused"]], "encoding")) {
        "; `encoding` gives the encoding of the file, such as \"latin1\""
      },
      ".",
      class = "r8_file_error"
    )
  }
  # A factor whose levels are not declared has those of its cells.
  for (k in which(columns[["kind"]] == "factor")) {
    name <- columns[["name"]][[k]]
    x <- res[["columns"]][[name]]
    if (is.character(x)) {
      res[["columns"]][[name]] <- factor(x, sort(unique(x), method = "radix"))
    }
  }
  for (part in c(
    "unread",
    "cells",
    "recoded",
    "replaced",
    "decided",
    "profiles"
  )) {
    res[[part]] <- list_frame(res[[part]])
  }
  if (length(recode_in) > 0L) {
    check_recoded_values(res[["recoded"]], recode_in, declared)
  }
  res
} # /R8.io::read_outcome


# %% limits_factors ----
#' The factors of limits as the binding takes them
#'
#' @param x A value of `R8io::Limits`, or `NULL`.
#' @param arg Character: The argument.
#'
#' @return Double: `c(below, above)`, `NA` for a side without a factor; signals
#'   `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
limits_factors <- function(x, arg) {
  if (is.null(x)) {
    return(c(NA_real_, NA_real_))
  }
  if (!inherits(x, "R8io::Limits")) {
    io_abort(
      "`",
      arg,
      "` takes limits(), such as limits(below = 0.5).",
      class = "r8_argument_error"
    )
  }
  side <- function(v) if (is.null(v)) NA_real_ else as.double(v)
  c(side(x[["below"]]), side(x[["above"]]))
} # /R8.io::limits_factors


# %% list_frame ----
#' A list of vectors of one length as a data frame
#'
#' @param x Named list.
#'
#' @return Data frame.
#'
#' @keywords internal
#' @noRd
list_frame <- function(x) {
  attr(x, "row.names") <- .set_row_names(length(x[[1L]]))
  class(x) <- "data.frame"
  x
} # /R8.io::list_frame


# %% unpacked ----
#' The bytes of a compressed file
#'
#' @param path Character.
#'
#' @return Raw; signals `r8_file_error`.
#'
#' @keywords internal
#' @noRd
unpacked <- function(path) {
  con <- gzfile(path, "rb")
  on.exit(close(con))
  parts <- list()
  repeat {
    part <- tryCatch(
      readBin(con, "raw", 2^24),
      error = function(e) {
        io_abort(
          "`",
          basename(path),
          "` does not decompress: ",
          conditionMessage(e),
          class = "r8_file_error"
        )
      }
    )
    if (length(part) == 0L) {
      break
    }
    parts[[length(parts) + 1L]] <- part
  }
  if (length(parts) == 0L) raw() else do.call(c, parts)
} # /R8.io::unpacked


# %% check_recoded_values ----
#' Check that the values of texts satisfy the types of their columns
#'
#' @param recoded Data frame: What was recoded.
#' @param recode_in Named list.
#' @param declared What `declared_columns()` gives.
#'
#' @return `NULL`, invisibly; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
check_recoded_values <- function(recoded, recode_in, declared) {
  types <- declared[["types"]]
  for (key in names(recode_in)) {
    type <- types[[key]]
    # The levels of a factor are checked as the file is read.
    if (is.null(type) || identical(type_kind(type), "factor")) {
      next
    }
    for (text in names(recode_in[[key]])) {
      value <- unname(recode_in[[key]][text])
      ok <- tryCatch(
        {
          R8::r8validate(value, type)
          NULL
        },
        # The first problem's sentence, from the condition's data.
        r8_value_error = function(e) {
          sub("^`value` ", "", e[["problems"]][["message"]][[1L]])
        }
      )
      if (!is.null(ok)) {
        io_abort(
          "`recode_in` gives a value that `",
          key,
          "` does not admit for ",
          quoted(text),
          ": ",
          ok,
          class = "r8_argument_error"
        )
      }
    }
  }
  invisible(NULL)
} # /R8.io::check_recoded_values


# %% unread_message ----
#' The message of a file that does not read
#'
#' @param label Character: The name of the file or the table.
#' @param read What `read_file()` gives.
#' @param type The type, or `NULL`.
#' @param report Character: The line that names the call that gives a report.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
unread_message <- function(label, read, type, report) {
  lines <- read[["lines"]]
  if (lines[["all"]] > 0) {
    return(lines_text(label, lines[["width"]], lines))
  }
  unread <- read[["unread"]]
  paste(
    c(
      unread_text(
        label,
        if (is.null(type)) NA_character_ else type_name(type),
        read[["rows"]],
        list(
          column = unread[["column"]],
          text = unread[["text"]],
          cells = unread[["cells"]],
          first_row = vapply(unread[["rows"]], `[[`, 0L, 1L),
          form = unread[["form"]]
        )
      ),
      report
    ),
    collapse = "\n"
  )
} # /R8.io::unread_message

written_as <- function(e, other) {
  text <- deparse(e, width.cutoff = 60L)
  if (length(text) == 1L) text else other
} # /R8.io::written_as

type_kind <- function(type) {
  kind <- type[["kind"]]
  if (identical(kind, "option")) type[["inner"]][["kind"]] else kind
} # /R8.io::type_kind

type_name <- function(type) {
  name <- attr(type, "r8_name")
  if (is.null(name)) "type_table()" else name
} # /R8.io::type_name
