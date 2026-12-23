# file_read.R
# ::R8::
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
#' A declared factor has the levels and the ordered flag of its type. A column of
#' [type_factor_open()] has the levels of its cells, in code-point order, and the
#' ordered flag of its type; one whose cells are all missing reads as a factor of no
#' levels, which admits no value, and is an error that names the column. A declared
#' date-time column has the zone of its type, and `""` for an unset or an open zone,
#' whatever `time_zone` is.
#' A raven read with a [type_table()] stores the type of each declared column,
#' and each column has the unit and the description that its `column()` states. It
#' keeps the rules of the type as its own ([r8rules()]), so that each later write
#' satisfies them; a rule that reads an optional column that the file lacks is left,
#' which a message states (`rules_dropped`).
#'
#' @section Without a type:
#' With `infer_types = "strict"`, a column has the first of these types that every
#' cell has: logical, integer, double, date, date-time, and civil date-time.
#' Otherwise it is text, with the cells as they are in the file. A double reads
#' `NaN`, `Inf`, `-Inf`, `Infinity`, and `-Infinity` as values, which the type of a
#' raven's column of doubles admits. A date-time column has the zone of section "Time
#' zones". Every cell is read, and
#' none is changed to fit: a column with a number that has zeros before it, such as
#' `00123`, is text. With `infer_types = "none"`, every column is text.
#'
#' With `infer_types = "smart"`, a column has the first of logical, number, date,
#' date-time, and civil date-time that 90% of its sampled cells fit, leaving out
#' missing codes, and is text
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
#' text that reads as it is, is an error. At `verbosity` 1, the message of the read
#' states the types and the texts it decided.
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
#' missing where the cell read as written. [r8columns()] states that `crp.text`
#' is `of` `crp`, and [r8filter()] finds the cells by their texts:
#' `r8filter(x, rule(crp.text == "<0.3"))`. A column `crp.text` of the file is an
#' error, as is a closed type, which holds no column that it does not declare.
#' `crp.text` is no column of the type, and holds no mark `sensitive`: a print shows
#' the original texts of a column that the type marks.
#'
#' @section Values withheld:
#' A column that the type marks `sensitive` ([column()]), and every column under
#' `options(r8.show_values = FALSE)`, states none of its texts in a message, in the
#' error of a read, and in the reports of [r8check_file()] and [r8infer()]. The texts
#' of such a column that do not read are one row of `unread`, whose `text` is missing,
#' with the number of their cells and the first row; those that `"smart"` read as
#' missing, or as limits, are one row of `replaced` for each reason; the type of a
#' factor states the number of its levels; and the error suggests no `recode_in`,
#' which would write the texts. The texts that the call gives, such as those of
#' `recode_in`, are stated. What the next call takes as its argument is kept in full:
#' `types` and `na_strings_in` of [r8infer()], which the report does not print.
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
#' one, which section "Time zones" reads; the seconds may be left out,
#' `2024-01-31 10:00`, and an offset is `Z`, `+01:00`, `+0100`, or `+01`. Spaces
#' around one of these are not part of it.
#'
#' @section Parquet:
#' A column has the type that the file stores: BOOLEAN is logical; INT32, INT64, and
#' the other integers are integer where every value is one of R8's integers, double
#' where every value is within 2^53, and text otherwise; FLOAT and DOUBLE are double;
#' STRING is text, as are ENUM, JSON, and UUID; DATE is a date; TIMESTAMP adjusted to
#' UTC is a date-time, and one that is not is read as section "Time zones" states; DECIMAL
#' is integer at scale 0, and double otherwise. With `infer_types = "strict"`, a
#' STRING column is text; with `"smart"`, it has the type that its sampled texts
#' decide, as a CSV column does, and one of fewer than 10 sampled cells the first
#' type that every one of its texts has. A raw BYTE_ARRAY, INT96, TIME, and a nested
#' or repeated column are an error that names the column.
#'
#' With a type, a stored value is read where it is of the declared type exactly: a
#' whole double as an integer, an integer within 2^53 as a double, a date-time at
#' midnight in UTC as a date, and any value as text. Another value does not read, and is
#' reported by its text as a CSV holds it, which `recode_in` and `na_strings` name:
#' `recode_in = list(n = c("2.5" = 2L))`. A string is a quoted text of a CSV.
#'
#' @section Time zones:
#' A date-time without an offset, a CSV text such as `2024-03-10 08:15:00` or a
#' Parquet TIMESTAMP that is not adjusted to UTC, is a civil date-time
#' ([type_civil_datetime()]) where `time_zone` is `NULL`, and otherwise the
#' instant at which a clock in `time_zone` shows it. A clock reading that the zone
#' skips or shows twice, at a change of daylight saving time, does not read. A
#' date-time with an offset or `Z`, and a Parquet TIMESTAMP adjusted to UTC, is an
#' instant whose zone is unset. A column that mixes date-times with and without an
#' offset is text unless a type declares it. A column of instants that no type
#' declares has the zone `time_zone` where it read a date-time without an offset, and
#' is unset otherwise; a declared column has the zone of its type: a text read with
#' `time_zone = "America/New_York"` into a column of `type_posixct(zone = "UTC")` is
#' read in New York and belongs to UTC. The database of zones is that of the package,
#' the same on every platform.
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
#' @section Message:
#' At `verbosity` 1, a read writes one message when it ends: the name of the file,
#' the type of the value, its rows and columns, and the time of the read where it
#' is 0.2 s or more, such as `Read labs.csv as a raven: 200 rows x 4 columns.` With
#' `infer_types = "smart"`, further lines state the types and the texts it decided.
#' The message goes to the function `message` of the option `r8.progress` where it
#' has one, and otherwise to [message()], as a line that begins with the time and
#' ends with `[r8read_table]`. It is a condition of the classes
#' `r8_info_file_read` and `r8_progress`.
#'
#' @section Memory:
#' A read checks the memory it needs against the setting `memory_limit` of R8
#' ([r8setting()]), as [r8pivot()] does, before each allocation that
#' grows with the file. A CSV or TSV file's text is checked from the file's size
#' before it is loaded; the columns, from a bound of the rows, the count of the
#' line ends of the text, before they are built, each column at the width of its
#' type, an inferred column at the widest, and the texts of the cells at most the
#' text; and R's vectors before they are built, with the text freed, a string of R
#' with its header for each cell of text. A Parquet file's stored cells are
#' checked from its metadata before they are read. Each column is allocated once,
#' for the bound of the rows. A need above the limit is refused, of class
#' `r8_value_error` (`read_memory`), naming the file, the need by part, the memory
#' available, and the setting that admits the read; a need above half the limit
#' runs with the message `memory_share`, of class `r8_cost`, which `verbosity = 0`
#' silences.
#'
#' @section Malformed files:
#' A quote that is not closed, characters after a closing quote, a line with another
#' number of cells than the header, a name that repeats in the header or is missing,
#' and bytes that are no text in `encoding` are errors with the line.
#'
#' @section Descriptor:
#' A file that [r8write_table()] writes with `descriptor = TRUE` has the table's
#' descriptor: under the key `r8` of a Parquet file, and beside a CSV or TSV file, in
#' the file of its name and `.r8h`. With `descriptor = TRUE`, a read takes the
#' descriptor where the file has one, and reads the value that it describes: its type,
#' facts, and rules, the levels of each column of [type_factor_open()], and the
#' zone of each column of [type_posixct_open()]. The value is `identical()` to the
#' value written. The message of the read names the descriptor: `Read visits.csv as
#' labkit::Visits by its descriptor visits.csv.r8h: 3 rows x 4 columns.` `descriptor`
#' may also be the path of a `.r8h` file elsewhere, which the read takes for a file of
#' any format.
#'
#' A read by a descriptor takes the descriptor's reading of the cells: an option of a
#' read of the cells (`infer_types`, `na_strings`, `na_strings_in`, `na_quoted`,
#' `recode_in`, `limits`, `limits_in`, `categorical_text_max_levels`,
#' `categorical_integer_max_levels`, `keep_text_in`, `delimiter`, `encoding`, and
#' `time_zone`) is an error, and so is a `type` other than the descriptor's type. The
#' descriptor holds the rows, the names of the columns, in order, and a digest of each
#' column's cells. Cells other than those it describes, after an edit of the file, are
#' an error that names each column that differs, of class `r8_file_error`.
#' `descriptor = FALSE` reads the cells alone, with the options of a read.
#'
#' @param file Character: The file. A CSV or TSV file whose name ends in `.gz` is
#'   decompressed.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param type Optional table type: An R8 table type ([new_table_type()]), or an
#'   [type_table()], of which the result is a [Raven].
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
#' @param time_zone Optional character: The IANA name of the time zone in which the
#'   date-times without an offset are read as instants, such as
#'   `"America/New_York"`; `NULL` reads them as civil date-times.
#' @param descriptor Logical, or character: `TRUE` takes the file's descriptor where
#'   it has one, `FALSE` reads the cells alone, and a path takes that `.r8h` file
#'   (section "Descriptor").
#' @param verbosity Integer \[0, Inf): 0 writes no message; 1 writes the message of
#'   the read (section "Message") and the message of its memory (section
#'   "Memory").
#'
#' @return `r8read_table()`: A value of `type`, or a [Raven], or the value that
#'   the file's descriptor describes; raises `r8_value_error` with the report, in the
#'   field `report`, where a cell does not read, and `r8_file_error` for a malformed
#'   file and for cells other than those that the descriptor describes.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' file <- tempfile(fileext = ".csv")
#' writeLines(c("id,lab", "1,0.4", "2,<0.1", "3,12"), file)
#' r8read_table(file)
#'
#' Labs <- new_table_type("Labs", columns = list(
#'   id = type_integer(),
#'   lab = type_double(min = 0)
#' ))
#' try(r8read_table(file, type = Labs))
#' r8check_file(file, Labs)$unread
#' r8read_table(file, type = Labs, recode_in = list(lab = c("<0.1" = 0.1)))
#' unlink(file)
#' options(op)
#'
#' @export
r8read_table <- function(
  file,
  ...,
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
  time_zone = NULL,
  descriptor = TRUE,
  verbosity = 1L
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  start <- proc.time()[["elapsed"]]
  verbosity <- check_verbosity(verbosity)
  form <- file_format(file, format, delimiter, encoding)
  check_descriptor(descriptor)
  opened <- open_parquet(file, form)
  if (!is.null(opened)) {
    on.exit(parquet_close(opened[["file"]]), add = TRUE)
  }
  found <- find_descriptor(file, form, descriptor, opened)
  if (!is.null(found)) {
    supplied <- !c(
      infer_types = missing(infer_types),
      na_strings = missing(na_strings),
      na_strings_in = missing(na_strings_in),
      na_quoted = missing(na_quoted),
      recode_in = missing(recode_in),
      limits = missing(limits),
      limits_in = missing(limits_in),
      categorical_text_max_levels = missing(categorical_text_max_levels),
      categorical_integer_max_levels = missing(categorical_integer_max_levels),
      keep_text_in = missing(keep_text_in),
      delimiter = missing(delimiter),
      encoding = missing(encoding),
      time_zone = missing(time_zone)
    )
    if (any(supplied)) {
      arg <- names(supplied)[supplied][[1L]]
      io_fail(
        "descriptor_option",
        argument = arg,
        file = file,
        descriptor = if (is.null(found[["named"]])) "" else found[["named"]],
        received = get(arg)
      )
    }
    return(read_by_descriptor(
      file,
      type,
      form,
      found,
      opened[["file"]],
      start,
      verbosity
    ))
  }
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
    na_quoted = na_quoted,
    opened = opened[["file"]],
    caller = "R8::read_table",
    verbosity = verbosity
  )
  if (nrow(read[["unread"]]) > 0L || read[["lines"]][["all"]] > 0) {
    report <- if (is.null(type)) {
      NULL
    } else {
      file_report(file, read, type, columns, 1000L)
    }
    file_expr <- deparse_or(substitute(file), "file")
    r8_raise(
      read_failure_record(
        file,
        read,
        type,
        if (is.null(type)) {
          paste0(
            "r8infer(r8read_table(",
            file_expr,
            ", infer_types = \"none\")) gives a report"
          )
        } else {
          paste0(
            "r8check_file(",
            file_expr,
            ", ",
            deparse_or(substitute(type), "type"),
            ") gives a report"
          )
        },
        limits = limits
      ),
      data = list(report = report)
    )
  }
  nominal <- inherits(type, "r8_type")
  out <- if (nominal) {
    do.call(type, read[["columns"]])
  } else {
    raven_of_read(
      read[["columns"]],
      columns[["types"]],
      verbosity,
      columns[["facts"]]
    )
  }
  if (!is.null(type) && !nominal) {
    r8validate(out, type = type)
    out <- keep_type_rules(out, r8rules(type), verbosity)
  }
  if (!is.null(read[["of"]])) {
    out <- r8set(out, of = read[["of"]])
  }
  if (verbosity >= 1L) {
    .message(
      table_read_message(
        file,
        if (nominal) attr(type, "r8_name"),
        read[["rows"]],
        length(read[["columns"]]),
        proc.time()[["elapsed"]] - start,
        read[["inference"]]
      ),
      "R8::read_table"
    )
  }
  out
} # /r8read_table


# %% check_descriptor ----
#' Check the argument `descriptor` of a read
#'
#' @param descriptor As [r8read_table()] takes it.
#'
#' @return `NULL`, invisibly; signals `r8_argument_error` for a value other than
#'   `TRUE`, `FALSE`, and one path.
#'
#' @keywords internal
#' @noRd
check_descriptor <- function(descriptor) {
  if (
    !isTRUE(descriptor) &&
      !isFALSE(descriptor) &&
      (!is.character(descriptor) ||
        length(descriptor) != 1L ||
        is.na(descriptor))
  ) {
    io_fail("descriptor_invalid", received = descriptor)
  }
  invisible(NULL)
} # /check_descriptor


# %% open_parquet ----
#' Open a Parquet file for one read
#'
#' Parses the file's footer once: the read of the cells takes the open file, and
#' the key `r8` gives the descriptor. The caller closes the file on exit with
#' `parquet_close()`, which closes a file that a refusal leaves open.
#'
#' @param file Character: The file.
#' @param form What `file_format()` gives.
#'
#' @return `NULL` for a file of another format or a file that does not exist,
#'   which the read refuses after the other arguments; otherwise a list: `file`,
#'   the open file; and `key`, the text of the key `r8`, or `NULL`; signals
#'   `r8_file_error` for a file that does not open.
#'
#' @keywords internal
#' @noRd
open_parquet <- function(file, form) {
  path <- path.expand(file)
  if (
    !identical(form[["format"]], "parquet") ||
      !file.exists(path) ||
      dir.exists(path)
  ) {
    return(NULL)
  }
  opened <- parquet_open(path)
  if (!is.null(opened[["refused"]])) {
    read_outcome(opened, file, NULL, NULL)
  }
  opened
} # /open_parquet


# %% find_descriptor ----
#' The descriptor that a read takes
#'
#' @param file Character: The file.
#' @param form What `file_format()` gives.
#' @param descriptor As [r8read_table()] takes it, which `check_descriptor()`
#'   checks.
#' @param opened What `open_parquet()` gives.
#'
#' @return `NULL` for a read of the cells alone, or a list: `bytes`, the raw
#'   bytes or the base64 text of the descriptor; and `named`, the name of its
#'   `.r8h` file, or `NULL` for the key `r8` of a Parquet file; signals
#'   `r8_file_error` for a path given that is no file. A file that does not exist
#'   has no descriptor, and its read refuses it after the other arguments.
#'
#' @keywords internal
#' @noRd
find_descriptor <- function(file, form, descriptor, opened) {
  given <- !isTRUE(descriptor) && !isFALSE(descriptor)
  path <- path.expand(file)
  if (isFALSE(descriptor) || !file.exists(path) || dir.exists(path)) {
    return(NULL)
  }
  r8h <- if (given) {
    path.expand(descriptor)
  } else {
    if (identical(form[["format"]], "parquet")) {
      key <- opened[["key"]]
      return(if (!is.null(key)) list(bytes = key, named = NULL))
    }
    paste0(path, ".r8h")
  }
  if (!file.exists(r8h) || dir.exists(r8h)) {
    if (given) {
      io_fail("file_missing", file = descriptor)
    }
    return(NULL)
  }
  list(bytes = readBin(r8h, "raw", file.size(r8h)), named = basename(r8h))
} # /find_descriptor


# %% read_by_descriptor ----
#' Read a file by its descriptor
#'
#' Reads each column of the file as the descriptor declares it, with the texts
#' `""` and `"NA"` of an unquoted cell of a CSV or TSV file and the nulls of a
#' Parquet file as its missing cells, as [r8write_table()] writes them; then
#' builds the value that the descriptor describes and checks its cells against
#' the descriptor's digests (`.descriptor_value()`).
#'
#' @param file,type,verbosity As [r8read_table()] takes them.
#' @param form What `file_format()` gives.
#' @param found What `find_descriptor()` gives.
#' @param opened Optional external pointer: The open Parquet file of
#'   `open_parquet()`, which the read takes.
#' @param start Numeric: The time at which the read starts, of `proc.time()`.
#'
#' @return The value; signals `r8_argument_error` and `r8_file_error`.
#'
#' @keywords internal
#' @noRd
read_by_descriptor <- function(
  file,
  type,
  form,
  found,
  opened,
  start,
  verbosity
) {
  label <- file
  declared <- .descriptor_type(
    found[["bytes"]],
    label,
    found = found[["named"]],
    type = type
  )
  read <- read_file(
    file,
    declared,
    infer_types = "none",
    na_strings = c("", "NA"),
    na_strings_in = NULL,
    recode_in = NULL,
    limits = NULL,
    limits_in = NULL,
    categorical_text_max_levels = NULL,
    categorical_integer_max_levels = NULL,
    format = form[["format"]],
    delimiter = NULL,
    encoding = NULL,
    time_zone = NULL,
    limit = 1L,
    na_quoted = identical(form[["format"]], "parquet"),
    opened = opened,
    caller = "R8::read_table",
    verbosity = verbosity
  )
  if (read[["lines"]][["all"]] > 0) {
    r8_raise(
      read_failure_record(
        label,
        read,
        NULL,
        ""
      )
    )
  }
  res <- .descriptor_value(
    declared[["descriptor"]],
    read[["columns"]],
    read[["rows"]],
    label,
    found = found[["named"]],
    unread = unique(read[["unread"]][["column"]]),
    seconds = proc.time()[["elapsed"]] - start
  )
  if (verbosity >= 1L) {
    .message(res[["message"]], "R8::read_table")
  }
  res[["value"]]
} # /read_by_descriptor


# %% raven_of_read ----
#' A raven of the columns that a read gives
#'
#' A column that `types` names stores its type, which `r8to_raven()` checks;
#' another column has the type of its R vector, which for doubles admits `Inf` and
#' `NaN`. A column that `facts` names has those facts: the unit and the
#' description that a declared table type states, or the facts of the column of a
#' table that `r8set_types()` reads.
#'
#' @param columns Named list: The columns.
#' @param types Optional named list: The declared types of columns.
#' @param verbosity Integer: As `r8to_raven()` takes it.
#' @param facts Optional named list: The facts of columns, as `.set_facts()`
#'   takes them.
#'
#' @return A [Raven].
#'
#' @keywords internal
#' @noRd
raven_of_read <- function(columns, types = NULL, verbosity = 1L, facts = NULL) {
  out <- if (length(types) == 0L) {
    do.call(Raven, columns)
  } else {
    types <- types[intersect(names(types), names(columns))]
    r8to_raven(list_frame(columns), types = types, verbosity = verbosity)
  }
  facts <- facts[intersect(names(facts), names(columns))]
  if (length(facts) > 0L) {
    out <- .set_facts(out, facts)
  }
  out
} # /raven_of_read


# %% keep_type_rules ----
#' A raven of a read with the rules of its type
#'
#' [r8validate()] checks the rules before; none is evaluated here. A rule that
#' reads an optional column that the file lacks is left, with [r8to_raven()]'s
#' message (`rules_dropped`). spec: R8/io#the-package
#'
#' @param x A [Raven] that satisfies `rules`.
#' @param rules List of [rule()]: The rules of the type.
#' @param verbosity Integer: 0 writes no message.
#'
#' @return A [Raven].
#'
#' @keywords internal
#' @noRd
keep_type_rules <- function(x, rules, verbosity) {
  if (length(rules) == 0L) {
    return(x)
  }
  mode <- .Call(
    .r8_c_enter,
    verbosity,
    FALSE, # explicit
    FALSE, # reorder_levels
    FALSE, # round_to_microsecond
    FALSE, # remove_attributes
    FALSE # drop_members
  )
  on.exit(.Call(.r8_c_leave, mode), add = TRUE)
  out <- r8_raven_with_rules(x, as_rules(rules), "R8::read_table")
  .Call(.r8_c_inform, verbosity)
  out
} # /keep_type_rules


# %% r8check_file ----
#' @rdname r8read_table
#'
#' @param against A table type: an R8 table type, or an [type_table()].
#' @param limit Integer: The problems listed for each column and rule.
#'
#' @return `r8check_file()`: A value of the struct `R8::FileReport`, which extends
#'   `R8::Report` ([r8check()]) with `file`; `unread`, a table of the texts that do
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
  ...,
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
  time_zone = NULL,
  verbosity = 1L
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  verbosity <- check_verbosity(verbosity)
  if (
    !is.numeric(limit) ||
      length(limit) != 1L ||
      is.na(limit) ||
      limit < 0 ||
      limit != round(limit) ||
      limit > .Machine[["integer.max"]]
  ) {
    limit <- .argument_value(limit, "limit", type_integer(min = 0L))
  }
  columns <- declared_columns(against, "against")
  if (is.null(columns)) {
    refuse_type("against", against)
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
    na_quoted = na_quoted,
    caller = "R8::check_file",
    verbosity = verbosity
  )
  file_report(file, read, against, columns, as.integer(limit))
} # /r8check_file


# %% declared_columns ----
#' The columns of the type that a file is read as
#'
#' @param type The type, or `NULL`.
#' @param arg Character: The argument.
#'
#' @return What `.table_type()` gives, or `NULL` without a type; signals
#'   `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
declared_columns <- function(type, arg = "type") {
  if (is.null(type)) {
    return(NULL)
  }
  columns <- .table_type(type)
  if (is.null(columns)) {
    refuse_type(arg, type)
  }
  columns
} # /declared_columns

refuse_type <- function(arg, type) {
  .refuse_argument(arg, type, "table_type")
} # /refuse_type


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
    x <- .argument_value(x, arg, type_character(values = values))
  }
  x
} # /check_string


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
    x <- .argument_value(x, arg, type_vec(type_character()))
  }
  enc2utf8(x)
} # /check_texts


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
    x <- .argument_value(x, arg, type_vec(type_character()))
  }
  enc2utf8(x)
} # /check_column_names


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
    .refuse_argument(arg, x, "by_column")
  }
  names(x) <- enc2utf8(keys)
  x
} # /check_by_column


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
      .refuse_argument(paste0("recode_in$", key), v, "recodes")
    }
    if (anyNA(v)) {
      io_fail(
        "recode_missing",
        column = key,
        text = names(v)[is.na(v)][[1L]],
        received = v[is.na(v)][1L]
      )
    }
    if (is.character(v)) {
      x[[key]] <- stats::setNames(enc2utf8(v), names(v))
    }
    names(x[[key]]) <- enc2utf8(names(v))
  }
  x
} # /check_recode


# %% file_format ----
#' The format of a file
#'
#' @param file Character: The file.
#' @param format,delimiter,encoding The arguments.
#' @param call Character \{"read", "write"\}: What the call does with the
#'   file, which the refusal of an unknown format suggests for.
#'
#' @return List: `format`, `delimiter`, an integer, `encoding`, and `compressed`;
#'   signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
file_format <- function(
  file,
  format,
  delimiter,
  encoding = NULL,
  call = "read"
) {
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    file <- .argument_value(file, "file", type_character())
  }
  formats <- c("csv", "tsv", "parquet")
  compressed <- grepl("\\.gz$", file, ignore.case = TRUE)
  if (is.null(format)) {
    name <- tolower(sub("\\.gz$", "", file, ignore.case = TRUE))
    format <- sub("^.*\\.", "", basename(name))
    if (!format %in% formats) {
      io_fail(
        "format_unknown",
        file = file,
        call = call,
        received = file
      )
    }
  } else {
    check_string(format, "format", formats)
  }
  if (identical(format, "parquet")) {
    for (arg in c("delimiter", "encoding")) {
      if (!is.null(get(arg))) {
        io_fail("argument_of_delimited", argument = arg, received = get(arg))
      }
    }
    if (compressed) {
      io_fail("parquet_compressed", received = file)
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
    io_fail("delimiter_invalid", received = delimiter)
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
} # /file_format


# %% read_file ----
#' Read the columns of a file
#'
#' @param file,infer_types,na_strings,na_strings_in,recode_in,limits,limits_in,categorical_text_max_levels,categorical_integer_max_levels,format,delimiter,encoding,time_zone
#'   As [r8read_table()] takes them.
#' @param declared What `declared_columns()` gives.
#' @param limit Integer: The cells that do not read that each column lists.
#' @param profile Logical: Whether the read describes each column for a report.
#' @param keep_text_in,na_quoted,verbosity As [r8read_table()] takes them.
#' @param caller Character: The qualified name of the function that reads, such
#'   as `"R8::read_table"`, which the messages of its memory name.
#' @param opened Optional external pointer: The open Parquet file of
#'   `open_parquet()`, which the read takes in place of opening `file`.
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
  na_quoted = TRUE,
  opened = NULL,
  caller = "R8::read_table",
  verbosity = 1L
) {
  form <- file_format(file, format, delimiter, encoding)
  keep_text_in <- check_column_names(keep_text_in, "keep_text_in")
  if (!isTRUE(na_quoted) && !isFALSE(na_quoted)) {
    na_quoted <- .argument_value(na_quoted, "na_quoted", type_logical())
  }
  if (identical(form[["format"]], "parquet") && !na_quoted) {
    io_fail(
      "argument_of_delimited",
      argument = "na_quoted",
      received = na_quoted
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
    io_fail("file_missing", file = file)
  }
  columns <- declared[["columns"]]
  res <- if (identical(form[["format"]], "parquet")) {
    read_parquet(
      if (is.null(opened)) path else opened,
      columns,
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
      file,
      profile,
      .memory_limit(),
      caller
    )
  } else {
    read_delimited(
      if (form[["compressed"]]) unpack_file(path, file),
      path,
      form[["delimiter"]],
      form[["encoding"]],
      columns,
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
      file,
      profile,
      na_quoted,
      .memory_limit(),
      caller
    )
  }
  read_outcome(
    res,
    file,
    declared,
    cell[["recode_in"]],
    verbosity
  )
} # /read_file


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
  if (
    !is.null(time_zone) &&
      (!is.character(time_zone) || length(time_zone) != 1L || is.na(time_zone))
  ) {
    time_zone <- .argument_value(
      time_zone,
      "time_zone",
      type_character(na = TRUE)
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
    io_fail("categorical_without_inference", received = infer_types)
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
    time_zone = if (!is.null(time_zone)) enc2utf8(time_zone)
  )
} # /cell_arguments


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
    x <- .argument_value(x, arg, type_integer(min = 1L))
  }
  as.integer(x)
} # /check_levels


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
    x <- .argument_value(
      x,
      "verbosity",
      type_integer(min = 0L, whole_doubles = TRUE)
    )
  }
  as.integer(x)
} # /check_verbosity


# %% read_outcome ----
#' What the binding read, or the error of what it refused
#'
#' @param res What `read_delimited()`, `read_parquet()`, or `read_vectors()` gives.
#' @param label Character: The name of the file or the table.
#' @param declared What `declared_columns()` gives.
#' @param recode_in Named list: The values of texts, checked.
#' @param verbosity Integer: 0 writes no message; 1 signals the message of the
#'   read's memory, `memory_share`, where the binding gives its record.
#'
#' @return `res`, with data frames; signals `r8_argument_error`,
#'   `r8_value_error` (`read_memory`), and `r8_file_error`.
#'
#' @keywords internal
#' @noRd
read_outcome <- function(res, label, declared, recode_in, verbosity = 1L) {
  if (!is.null(res[["refused"]])) {
    if (!is.null(res[["record"]])) {
      r8_raise(res[["record"]])
    }
    io_fail(
      "file_unreadable",
      file = label,
      why = res[["message"]],
      encoding = identical(res[["refused"]], "encoding")
    )
  }
  if (!is.null(res[["memory"]]) && verbosity >= 1L) {
    r8_raise(res[["memory"]])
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
} # /read_outcome


# %% limits_factors ----
#' The factors of limits as the binding takes them
#'
#' @param x A value of `R8::Limits`, or `NULL`.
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
  if (!inherits(x, "R8::Limits")) {
    .refuse_argument(arg, x, "limits")
  }
  side <- function(v) if (is.null(v)) NA_real_ else as.double(v)
  c(side(x[["below"]]), side(x[["above"]]))
} # /limits_factors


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
} # /list_frame


# %% unpack_file ----
#' The bytes of a compressed file
#'
#' @param path Character: The expanded path of the file.
#' @param file Character: The file as the call gave it, which its refusal names.
#'
#' @return Raw; signals `r8_file_error`.
#'
#' @keywords internal
#' @noRd
unpack_file <- function(path, file) {
  con <- gzfile(path, "rb")
  on.exit(close(con))
  parts <- list()
  repeat {
    part <- tryCatch(
      readBin(con, "raw", 2^24),
      error = function(e) {
        io_fail(
          "file_not_decompressed",
          file = file,
          why = conditionMessage(e)
        )
      }
    )
    if (length(part) == 0L) {
      break
    }
    parts[[length(parts) + 1L]] <- part
  }
  if (length(parts) == 0L) raw() else do.call(c, parts)
} # /unpack_file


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
    # A column without a declared type takes a whole date or date-time.
    if (is.null(type) && inherits(recode_in[[key]], "POSIXct")) {
      type <- type_posixct_open()
    } else if (is.null(type) && inherits(recode_in[[key]], "Date")) {
      type <- type_date()
    }
    # The levels of a factor are checked as the file is read.
    if (is.null(type) || identical(column_kind(type), "factor")) {
      next
    }
    for (text in names(recode_in[[key]])) {
      value <- unname(recode_in[[key]][text])
      ok <- tryCatch(
        {
          r8validate(value, type = type)
          NULL
        },
        # What the type takes, from the condition's data.
        r8_value_error = function(e) e[["problems"]][["expected"]][[1L]]
      )
      if (!is.null(ok)) {
        io_fail(
          "recode_not_admitted",
          column = key,
          text = text,
          expected = ok,
          received = value
        )
      }
    }
  }
  invisible(NULL)
} # /check_recoded_values


# %% read_failure_record ----
#' The record of a file or a table that does not read
#'
#' @param label Character: The name of the file or the table.
#' @param read What `read_file()` gives.
#' @param type The type, or `NULL`.
#' @param report Character: The call that gives a report, with its gloss.
#' @param received The table that the line Received describes, or `NULL` for
#'   the file.
#' @param limits A value of `R8::Limits`, or `NULL`: `limits` of the call,
#'   whose factors the suggested `limits()` keeps.
#'
#' @return List: The record `lines_unequal` or `cells_unread`, which
#'   `r8_raise()` raises.
#'
#' @keywords internal
#' @noRd
read_failure_record <- function(
  label,
  read,
  type,
  report,
  received = NULL,
  limits = NULL
) {
  lines <- read[["lines"]]
  if (lines[["all"]] > 0) {
    return(lines_record(label, lines[["width"]], lines))
  }
  unread <- read[["unread"]]
  unread_record(
    label,
    if (is.null(type)) NA_character_ else type_name(type),
    read[["rows"]],
    length(read[["columns"]]),
    list(
      column = unread[["column"]],
      text = unread[["text"]],
      cells = unread[["cells"]],
      first_row = vapply(unread[["rows"]], `[[`, 0L, 1L),
      form = unread[["form"]]
    ),
    limits_factors(limits, "limits"),
    received,
    report
  )
} # /read_failure_record

deparse_or <- function(e, other) {
  text <- deparse(e, width.cutoff = 60L)
  if (length(text) == 1L) text else other
} # /deparse_or

column_kind <- function(type) {
  kind <- type[["kind"]]
  if (identical(kind, "option")) type[["inner"]][["kind"]] else kind
} # /column_kind

type_name <- function(type) {
  name <- attr(type, "r8_name")
  if (is.null(name)) "type_table()" else name
} # /type_name
