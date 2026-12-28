# file_read.R
# ::R8::
# 2026- EDG rtemis.org

# Files of tables: what is read, what does not read, and the report of it.

# %% r8read_table ----
#' Read a table from a file
#'
#' `r8read_table()` reads a CSV, TSV, or Parquet file as a value of a table type, and
#' `r8check_file()` reports what in the file does not read as the type or does not
#' satisfy its rules. Reading requires: it gives a value of the type, or an error that
#' lists what does not read. Checking looks: it raises no error for what it finds.
#'
#' @section Some columns:
#' With `columns`, a read takes the columns that it names and leaves the others: a cell
#' that does not read, a column of Parquet without a type of R8, and a header without a
#' name or with a repeated one are no error where `columns` does not name the column. The
#' columns are in the order of `columns`; a type of [new_table_type()] puts those that it
#' declares first, in its order.
#' A column that `type` requires and `columns` leaves out is missing, as one that the
#' file lacks is, and the other arguments name columns of `columns`.
#'
#' @section Some rows:
#' With `filter`, a [rule()] over the columns of the file, a read gives the rows where it is
#' true, as [r8filter()] gives them of the whole table: `filter = rule(age > 65)`. The rule
#' may read a column that `columns` leaves out. Every column has the type that all its cells
#' give it. A row where a cell that the rule reads is missing is left out, and a message
#' states the number of these rows.
#'
#' A cell of a row left out is not checked, unless the rule reads it: a cell there that does
#' not read, or that `type` refuses, is no error, and the read's message states so. A message
#' and an error count the rows of the file. Of a Parquet file, the parts whose stored
#' lowest and highest values show that no row meets the rule are not read.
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
#' [type_factor_open()] has the levels of its cells, in code-point order, or those that
#' a Parquet file lists, in their order, and the ordered flag of its type; one whose
#' cells are all missing reads as a factor of no levels, which admits no value, and is
#' an error that names the column. A declared date-time column has the zone of its type, and `""` for an unset or an open zone,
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
#' `crp.text` is no column of the type. It is sensitive where the type marks `crp`
#' `sensitive`, so that a print withholds the original texts too.
#'
#' @section Values withheld:
#' A column that the type marks `sensitive` ([column()]), one that the R8 table
#' given to [r8infer()] or [r8set_types()] marks so, and every column under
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
#' where every value is within 2^53, and text otherwise; FLOAT16, FLOAT, and DOUBLE are
#' double; a column of the type UNKNOWN, which holds nulls alone, is logical;
#' STRING is text, as are ENUM, JSON, and UUID; DATE is a date; TIMESTAMP adjusted to
#' UTC is a date-time, and one that is not is read as section "Time zones" states; DECIMAL
#' is integer at scale 0, and double otherwise. With `infer_types = "strict"`, a
#' STRING column is text; with `"smart"`, it has the type that its sampled texts
#' decide, as a CSV column does, and one of fewer than 10 sampled cells the first
#' type that every one of its texts has. Binary data (a raw BYTE_ARRAY), times of day
#' (TIME), date-times in the old INT96 form, lists, and records
#' are an error that names the column, and `columns` reads the others.
#'
#' A STRING column that arrow, pandas, or Polars wrote from a factor is a factor of the
#' levels that the file lists, in their order and with those that no cell has. A message
#' states the order of an ordered factor (`levels_of_file`). The column is text, which a
#' message states (`read_as_text`), where the file does not list its levels, and where
#' parts of the file list those of an ordered factor differently. With
#' `infer_types = "none"` it is text. A type that declares the column decides its levels;
#' one that turns the order of the levels of an ordered factor of the file is an error
#' (`levels_reversed`). A text of `recode_in` renames its level, and joins it to a level
#' that has the new name.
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
#' read it: a quoted `""` is missing under the default codes. A report counts the texts of
#' missing cells other than the empty one, such as `NA`, among the replaced texts.
#' `na_strings = ""` keeps the text `"NA"`. With `na_quoted = FALSE`, a quoted
#' `""` or `"NA"` is a text in a column of text, unless `na_strings_in` names it, as
#' `data.table::fread()` reads it: the files of `write.csv()`, of PostgreSQL, and of
#' [r8write_table()] quote a text and leave a missing cell unquoted. A string `""` or
#' `"NA"` of a Parquet file is a text, and the file's nulls are its missing cells.
#'
#' @section Message:
#' At `verbosity` 1, a read writes one message when it ends: the name of the file,
#' the type of the value, its rows and columns, and the time of the read where it
#' is 0.2 s or more, such as `Read labs.csv as a raven: 200 rows × 4 columns.` With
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
#' labkit::Visits with the column types of visits.csv.r8h: 3 rows × 4 columns.`
#' Where the session declares the type otherwise than the descriptor, the value is of the
#' descriptor's declaration, as [r8read()] gives that of a `.r8d` file: the message states
#' what differs, and [r8update()] converts the value. A damaged descriptor is refused.
#' `descriptor` may also be the path of a `.r8h` file elsewhere, which the read takes for a file of
#' any format.
#'
#' A read by a descriptor takes the descriptor's reading of the cells: an option of a
#' read of the cells (`infer_types`, `na_strings`, `na_strings_in`, `na_quoted`,
#' `recode_in`, `limits`, `limits_in`, `categorical_text_max_levels`,
#' `categorical_integer_max_levels`, `keep_text_in`, `header`, `delimiter`, `encoding`,
#' and `time_zone`) is an error, also with its default value, unless that is `NULL`, which
#' leaves the option out. A `type` other than the descriptor's type is an error too. The
#' descriptor holds the rows, the names of the columns, in order, and a digest of each
#' column's cells. Cells other than those it describes, after an edit of the file, are
#' an error that names each column that differs, of class `r8_file_error`.
#' With `columns`, the read gives what [r8select()] gives of the value that the descriptor
#' describes, a raven where a required column of its type is left out, and checks the names
#' of every column and the cells of those it reads.
#' `descriptor = FALSE` reads the cells alone, with the options of a read.
#'
#' @section First line:
#' Where the call does not state `header`, the first line is compared with up to 100 lines
#' below it. It holds the names of the columns where the call names one of them, by `type`,
#' `columns`, or an argument by column; where a cell stands over numbers alone or dates
#' alone and is none; and where it has three numbers or more, all whole and in equal
#' steps, such as years. Otherwise the line looks like a row, and is refused, where at
#' least half of the cells that can tell fit their columns: a date over dates, a number
#' near the numbers below it, and a text that occurs again below. A line of texts of which
#' none occurs again is read as the names, and so is the only line of a file, which the
#' message of the read states.
#'
#' @param file Character: The file. A CSV or TSV file that is a gzip stream is
#'   decompressed, whatever its name: its first two bytes state it.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param columns Optional character: The columns to read, by name, each once, in the
#'   order of the result; `NULL` reads every column (section "Some columns").
#' @param filter Optional [rule()]: The condition of the rows to read, over any column of
#'   the file; `NULL` reads every row (section "Some rows").
#'   `r words_help("filter")`
#' @param type Optional table type: An R8 table type ([new_table_type()]), or an
#'   [type_table()], of which the result is a [Raven].
#'   `r words_help("type")`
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
#' @param header Optional logical: Whether the first line of a CSV or TSV file holds the
#'   names of the columns. `FALSE` reads it as a row, and names the columns `x_1`,
#'   `x_2`, and so on. `NULL` takes it for the names, and refuses a line that looks like
#'   a row, with the call for each (section "First line").
#' @param delimiter Optional character: The character between two cells of a CSV or
#'   TSV file. `NULL` is a tab for a TSV file, and finds that of a CSV file from its
#'   first 100 lines: of a comma, a semicolon, a tab, and a vertical bar, the one that
#'   gives every line the same number of cells. The message of the read states it where
#'   it is not a comma, and a file that two of them fit is refused.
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
#' r8read_table(file, columns = "lab", filter = rule(id > 2))
#' unlink(file)
#' options(op)
#'
#' @export
r8read_table <- function(
  file,
  ...,
  type = NULL,
  columns = NULL,
  filter = NULL,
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
  header = NULL,
  delimiter = NULL,
  encoding = NULL,
  time_zone = NULL,
  descriptor = TRUE,
  verbosity = 1L
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  .Call(.r8_c_own_words, environment(), c("type", "filter"))
  # What the call states of the cells, which a read by a descriptor refuses.
  is_default <- c(
    infer_types = missing(infer_types),
    na_strings = missing(na_strings),
    na_quoted = missing(na_quoted)
  )
  columns <- check_choice(columns)
  if (!isTRUE(na_quoted) && !isFALSE(na_quoted)) {
    na_quoted <- .argument_value(na_quoted, "na_quoted", type_logical())
  }
  form <- file_format(file, format, delimiter, encoding, header, na_quoted)
  declared_columns(type)
  given <- c(
    cell_arguments(
      infer_types,
      na_strings,
      na_strings_in,
      recode_in,
      limits,
      limits_in,
      categorical_text_max_levels,
      categorical_integer_max_levels,
      time_zone
    ),
    list(
      columns = columns,
      na_quoted = na_quoted,
      keep_text_in = check_column_names(keep_text_in, "keep_text_in"),
      format = form[["format"]],
      header = header,
      delimiter = delimiter,
      encoding = if (!is.null(encoding)) form[["encoding"]],
      descriptor = if (is.character(descriptor)) {
        path.expand(descriptor)
      } else {
        descriptor
      }
    )
  )
  read <- read_table_value(
    path.expand(file),
    file,
    type,
    given[!names(given) %in% names(is_default)[is_default]],
    filter,
    1000L,
    c(
      deparse_or(substitute(file), "file"),
      if (!is.null(type)) deparse_or(substitute(type), "type")
    ),
    .memory_limit()
  )
  if (inherits(read, "r8_problems")) {
    nominal <- inherits(type, "r8_type")
    construct_error(
      read,
      if (nominal) type_name(type) else "R8::Raven",
      "",
      table = TRUE,
      flags = if (!nominal) "raven",
      label = file,
      attempt = "read"
    )
  }
  if (!is.null(read[["refused"]])) {
    # A report states what every cell of the file is.
    report <- if (!is.null(read[["read"]])) {
      cells <- read_outcome(read[["read"]], 0L)
      file_report(file, cells, type, declared_columns(type), 1000L)
    }
    r8_raise(read[["record"]], data = list(report = report))
  }
  if (verbosity >= 1L) {
    lapply(read[["notes"]], r8_raise)
    .message(read[["message"]], "R8::read_table")
  }
  read[["value"]]
} # /r8read_table


# %% raven_of_read ----
#' A raven of the columns that a read gives
#'
#' A column that `types` names stores its type, which `raven_from()` checks;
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
#' @param file Optional character: The file read, which the headline of a refused
#'   column names.
#'
#' @return A [Raven].
#'
#' @keywords internal
#' @noRd
raven_of_read <- function(
  columns,
  types = NULL,
  verbosity = 1L,
  facts = NULL,
  file = NULL
) {
  out <- if (length(types) == 0L) {
    do.call(Raven, columns)
  } else {
    types <- types[intersect(names(types), names(columns))]
    raven_from(
      list_frame(columns),
      "data_frame",
      rownames_to = NULL,
      drop_rownames = FALSE,
      types = types,
      rules = NULL,
      reorder_levels = FALSE,
      round_to_microsecond = FALSE,
      convert_zones = FALSE,
      verbosity = verbosity,
      file = file
    )
  }
  facts <- facts[intersect(names(facts), names(columns))]
  if (length(facts) > 0L) {
    out <- .set_facts(out, facts)
  }
  out
} # /raven_of_read


# %% r8check_file ----
#' @rdname r8read_table
#'
#' @param against A table type: an R8 table type, or an [type_table()].
#'   `r words_help("against")`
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
  columns = NULL,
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
  header = NULL,
  delimiter = NULL,
  encoding = NULL,
  time_zone = NULL,
  verbosity = 1L
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  .Call(.r8_c_own_words, environment(), "against")
  verbosity <- verbosity_of(verbosity)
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
  columns <- check_choice(columns)
  declared <- declared_columns(against, "against")
  if (is.null(declared)) {
    refuse_type("against", against)
  }
  read <- read_file(
    file,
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
    format,
    header,
    delimiter,
    encoding,
    time_zone,
    limit = as.integer(limit),
    profile = TRUE,
    na_quoted = na_quoted,
    caller = "R8::check_file",
    verbosity = verbosity
  )
  file_report(file, read, against, declared, as.integer(limit))
} # /r8check_file


# %% declared_columns ----
#' The columns of the type that a file is read as
#'
#' @param type The type, or `NULL`.
#' @param arg Character: The argument.
#'
#' @return What `.table_type()` gives, with `type`, from which the binding
#'   reads the columns; or `NULL` without a type; signals `r8_argument_error`.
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
  c(columns, list(type = type))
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
    x <- argument_value(x, arg, "missing_codes")
  }
  enc2utf8(x)
} # /check_texts


# %% check_choice ----
#' Check the choice of the columns of a read
#'
#' @param columns The argument `columns`, or `NULL`.
#'
#' @return Character, in UTF-8, each name once, or `NULL` for every column; signals
#'   `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
check_choice <- function(columns) {
  if (is.null(columns)) {
    return(NULL)
  }
  enc2utf8(argument_value(columns, "columns", "distinct_strings"))
} # /check_choice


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
#'
#' @return Named list; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
check_by_column <- function(x, arg) {
  if (is.null(x)) {
    return(list())
  }
  if (!is.list(x) || is.object(x)) {
    refuse_argument(arg, x, "by_column")
  }
  check_columns_named(x, arg)
  if (length(x) > 0L) {
    names(x) <- enc2utf8(names(x))
  }
  x
} # /check_by_column


# %% check_texts_by_column ----
#' Check that an argument gives texts by column
#'
#' @param x The argument, or `NULL`.
#' @param arg Character: Its name.
#'
#' @return Named list of character vectors, in UTF-8; signals
#'   `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
check_texts_by_column <- function(x, arg) {
  x <- check_by_column(x, arg)
  if (length(x) == 0L) {
    return(x)
  }
  texts <- vapply(
    x,
    function(v) is.character(v) && !is.object(v) && !anyNA(v),
    NA
  )
  if (!all(texts)) {
    x <- argument_value(x, arg, "texts_by_column")
  }
  lapply(x, enc2utf8)
} # /check_texts_by_column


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
  x <- check_by_column(x, "recode_in")
  for (key in names(x)) {
    v <- x[[key]]
    if (
      !is.atomic(v) ||
        is.factor(v) ||
        length(v) == 0L ||
        is.null(names(v)) ||
        anyNA(names(v))
    ) {
      refuse_argument("recode_in", v, "recodes", column = key)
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
#' The core decides it from the file's name and the arguments
#' (`table_file_form()`).
#'
#' @param file Character: The file.
#' @param format,delimiter,encoding The arguments.
#' @param header,na_quoted As [r8read_table()] takes them.
#' @param write Logical: Whether the call writes the file.
#' @param descriptor Logical: Whether a write writes a descriptor.
#'
#' @return List: `format`, and, of a CSV or TSV file, `delimiter`, an integer,
#'   or `NULL` where the read finds it, and `encoding`; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
file_format <- function(
  file,
  format,
  delimiter,
  encoding = NULL,
  header = NULL,
  na_quoted = TRUE,
  write = FALSE,
  descriptor = FALSE
) {
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    file <- .argument_value(file, "file", type_character())
  }
  if (!is.null(header) && !isTRUE(header) && !isFALSE(header)) {
    header <- .argument_value(header, "header", type_logical())
  }
  given <- list(format = format, encoding = encoding)
  # The core states the names of an argument that is none of them, which R's
  # type of the argument takes or refuses.
  repeat {
    form <- table_file_form(
      file,
      write,
      given[["format"]],
      delimiter,
      given[["encoding"]],
      header,
      na_quoted,
      descriptor
    )
    arg <- form[["argument"]]
    if (is.null(arg)) {
      break
    }
    type <- type_character(values = form[["values"]])
    given[[arg]] <- .argument_value(given[[arg]], arg, type)
  }
  if (!is.null(form[["record"]])) {
    r8_raise(form[["record"]])
  }
  form
} # /file_format


# %% read_file ----
#' Read the columns of a file
#'
#' @param file,infer_types,na_strings,na_strings_in,recode_in,limits,limits_in,categorical_text_max_levels,categorical_integer_max_levels,format,header,delimiter,encoding,time_zone
#'   As [r8read_table()] takes them.
#' @param columns Optional character: The columns to read, as `check_choice()` gives
#'   them.
#' @param declared What `declared_columns()` gives.
#' @param limit Integer: The cells that do not read that each column lists.
#' @param profile Logical: Whether the read describes each column for a report.
#' @param keep_text_in,na_quoted,verbosity As [r8read_table()] takes them.
#' @param filter Optional [rule()]: The condition of the rows to read.
#' @param caller Character: The qualified name of the function that reads, such
#'   as `"R8::read_table"`, which the messages of its memory name.
#'
#' @return What `read_delimited()` or `read_parquet()` gives, with data frames; signals
#'   `r8_argument_error` and `r8_file_error`.
#'
#' @keywords internal
#' @noRd
read_file <- function(
  file,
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
  format,
  header,
  delimiter,
  encoding,
  time_zone,
  limit,
  profile = FALSE,
  keep_text_in = NULL,
  na_quoted = TRUE,
  filter = NULL,
  caller = "R8::read_table",
  verbosity = 1L
) {
  keep_text_in <- check_column_names(keep_text_in, "keep_text_in")
  if (!isTRUE(na_quoted) && !isFALSE(na_quoted)) {
    na_quoted <- .argument_value(na_quoted, "na_quoted", type_logical())
  }
  form <- file_format(file, format, delimiter, encoding, header, na_quoted)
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
    io_fail("file_missing", file = file, directory = dir.exists(path))
  }
  res <- if (identical(form[["format"]], "parquet")) {
    read_parquet(
      path,
      columns,
      filter,
      declared,
      cell[["infer_types"]],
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
      path,
      columns,
      filter,
      form[["delimiter"]],
      header,
      form[["encoding"]],
      declared,
      cell[["infer_types"]],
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
  read_outcome(res, verbosity)
} # /read_file


# %% cell_arguments ----
#' Check the arguments that read the cells of columns
#'
#' @param infer_types,na_strings,na_strings_in,recode_in,limits,limits_in,categorical_text_max_levels,categorical_integer_max_levels,time_zone
#'   As [r8read_table()] takes them.
#'
#' @return List: The arguments as the binding takes them, `categoricals` the two
#'   numbers of levels; signals `r8_argument_error`.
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
  limits_in <- check_by_column(limits_in, "limits_in")
  list(
    infer_types = infer_types,
    na_strings = check_texts(na_strings, "na_strings"),
    na_strings_in = check_texts_by_column(na_strings_in, "na_strings_in"),
    recode_in = check_recode(recode_in),
    limits = limits_factors(limits, "limits"),
    limits_in = Map(limits_factors, limits_in, "limits_in", names(limits_in)),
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


# %% read_outcome ----
#' What the binding read, or the error of what it refused
#'
#' @param res What `read_delimited()`, `read_parquet()`, or `read_vectors()` gives.
#' @param verbosity Integer: 0 writes no message; 1 signals the message of the
#'   read's memory, `memory_share`, where the binding gives its record.
#'
#' @return `res`, with data frames; signals `r8_argument_error`,
#'   `r8_value_error` (`read_memory`), and `r8_file_error`.
#'
#' @keywords internal
#' @noRd
read_outcome <- function(res, verbosity = 1L) {
  if (!is.null(res[["refused"]])) {
    r8_raise(res[["record"]])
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
  res
} # /read_outcome


# %% limits_factors ----
#' The factors of limits as the binding takes them
#'
#' @param x A value of `R8::Limits`, or `NULL`.
#' @param arg Character: The argument.
#' @param column Optional character: The column whose entry of `arg` `x` is.
#'
#' @return Double: `c(below, above)`, `NA` for a side without a factor; signals
#'   `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
limits_factors <- function(x, arg, column = NULL) {
  if (is.null(x)) {
    return(c(NA_real_, NA_real_))
  }
  if (!inherits(x, "R8::Limits")) {
    refuse_argument(arg, x, "limits", column = column)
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


deparse_or <- function(e, other) {
  text <- deparse(e, width.cutoff = 60L)
  if (length(text) == 1L) text else other
} # /deparse_or

type_name <- function(type) {
  name <- attr(type, "r8_name")
  if (is.null(name)) "type_table()" else name
} # /type_name
