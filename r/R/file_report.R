# file_report.R
# ::R8::
# 2026- EDG rtemis.org

# The report of a file: what R8 reports of its columns and rows, and what does not
# read.
#
# spec: R8/io

# %% declare_file_report ----
# The types of a report of a file, which .onLoad() declares.
type_file_report <- NULL
type_inference_report <- NULL
type_limits <- NULL
file_unread_type <- NULL
file_recoded_type <- NULL
file_lines_type <- NULL
file_replaced_type <- NULL
file_columns_type <- NULL

declare_file_report <- function() {
  ns <- topenv()
  of <- .report_types()
  count <- type_integer(min = 0L)
  row <- type_integer(min = 1L)
  text <- type_character()
  set <- function(name, value) assign(name, value, envir = ns)
  set(
    "file_unread_type",
    new_table_type(
      "Unread",
      columns = list(
        column = text,
        text = type_character(na = TRUE),
        cells = count,
        first_row = row
      ),
      description = "The texts of a file that do not read; a missing text stands for the others of its column, or for all of them where they are withheld."
    )
  )
  set(
    "file_recoded_type",
    new_table_type(
      "Recoded",
      columns = list(column = text, text = text, value = text, cells = count),
      description = "The texts of a file that read as given values."
    )
  )
  set(
    "file_replaced_type",
    new_table_type(
      "Replaced",
      columns = list(
        column = text,
        text = type_character(na = TRUE),
        value = type_character(na = TRUE),
        cells = count,
        first_row = row,
        why = type_character(
          values = c("missing code", "missing by smart", "limit", "recoded")
        )
      ),
      description = "The texts that were read as missing cells or as other values: a missing value is a missing cell, and a missing text stands for those of its reason, which are withheld."
    )
  )
  set(
    "file_columns_type",
    new_table_type(
      "FileColumns",
      columns = list(
        column = text,
        type = text,
        type_basis = type_character(
          values = c(
            "declared",
            "inferred",
            "kept",
            "few cells",
            "text again",
            "identifiers",
            "few values"
          )
        ),
        cells = count,
        missing = count,
        fits = type_double(min = 0, max = 1, na = TRUE),
        distinct = count
      ),
      description = "The type of each column, the basis of the type, its cells that are not missing, its missing cells, the share of its cells that fit the type where samples decided it, and its distinct values that are not missing."
    )
  )
  # The bounds of the factors are those that the crate's `Limits::new()`
  # checks, `below` in [0, 1] and `above` in [1, Inf), so that a limit reads
  # as a value on its side. The corpus's cases of limits at and outside their
  # bounds (`conformance/read/`) run in R and in the crate, so that the two
  # agree at each bound. spec: R8/io#the-package
  set(
    "type_limits",
    new_struct(
      "Limits",
      fields = list(
        below = field(type_double(min = 0, max = 1, na = TRUE), default = NA),
        above = field(type_double(min = 1, na = TRUE), default = NA)
      ),
      description = "The factors of the limits of a column of numbers: `<0.3` reads as 0.3 times `below`, from 0 to 1, and `>1000` as 1000 times `above`, finite and 1 or more, so that a limit reads as a value on its side."
    )
  )
  set(
    "file_lines_type",
    new_table_type(
      "Lines",
      columns = list(line = type_double(min = 1), cells = count),
      description = "The lines of a file that have another number of cells than the header."
    )
  )
  set(
    "type_file_report",
    new_struct(
      "FileReport",
      extends = of[["report"]],
      fields = list(
        file = text,
        unread = file_unread_type,
        recoded = file_recoded_type,
        lines = file_lines_type,
        other_lines = type_double(min = 0),
        columns = file_columns_type,
        replaced = file_replaced_type
      ),
      description = "What a check of a file found."
    )
  )
  set(
    "type_inference_report",
    new_struct(
      "InferenceReport",
      fields = list(
        rows = count,
        types = optional(host_class("list")),
        columns = file_columns_type,
        replaced = file_replaced_type,
        unread = file_unread_type,
        na_strings_in = optional(host_class("list"))
      ),
      description = "The types of a table decided by `r8infer()`: the named list of column types, the basis of each, the texts read as missing or as other values, the texts with a digit that do not read, and the texts that `\"smart\"` made missing, by column."
    )
  )
  impl(
    Display,
    target = type_file_report,
    methods = list(format = function(x, ...) file_report_text(x))
  )
  impl(
    Display,
    target = type_inference_report,
    methods = list(format = function(x, ...) inference_report_text(x))
  )
} # /declare_file_report


# %% file_report ----
#' The report of a file
#'
#' @param file Character: The file.
#' @param read What `read_file()` gives.
#' @param type The type.
#' @param declared What `declared_columns()` gives.
#' @param limit Integer: The problems listed for each column and rule.
#'
#' @return A value of `R8::FileReport`.
#'
#' @keywords internal
#' @noRd
file_report <- function(file, read, type, declared, limit) {
  of <- .report_types()
  checked <- r8check(list_frame_of(read), type = type, limit = limit)
  unread <- read[["unread"]]
  lines <- read[["lines"]]
  rules <- as.list(checked[["rules"]])
  problems <- as.list(checked[["problems"]])
  if (nrow(unread) > 0L) {
    cells <- read[["cells"]]
    columns <- declared[["columns"]]
    # A cell that does not read is missing in the column that was checked.
    total <- tapply(
      unread[["cells"]],
      factor(unread[["column"]], unique(unread[["column"]])),
      sum
    )
    for (name in names(total)) {
      at <- match(name, rules[["rule"]])
      if (isTRUE(columns[["optional"]][match(name, columns[["name"]])])) {
        rules[["failed"]][[at]] <- as.integer(
          rules[["failed"]][[at]] + total[[name]]
        )
      }
      rows <- cells[["row"]][cells[["column"]] == name]
      # Its problems in the check are those of a missing cell.
      drop <- problems[["columns"]] == name &
        problems[["rule"]] == name &
        problems[["row"]] %in% rows
      problems <- lapply(problems, `[`, !drop)
    }
    said <- c(
      logical = "a logical",
      integer = "an integer",
      double = "a number",
      date = "a date, such as 2024-01-31",
      posixct = "a date-time, such as 2024-01-31T10:00:00Z",
      posixct_open = "a date-time, such as 2024-01-31T10:00:00Z",
      civil_datetime = "a civil date-time, such as 2024-01-31 10:00:00",
      factor = "one of the levels"
    )
    kind <- columns[["kind"]][match(cells[["column"]], columns[["name"]])]
    problems <- Map(
      c,
      problems,
      list(
        rule = cells[["column"]],
        row = cells[["row"]],
        columns = cells[["column"]],
        found = cells[["found"]],
        code = rep("unread", nrow(cells)),
        message = paste0("must be ", unname(said[kind]))
      )[names(problems)]
    )
    by <- order(match(problems[["rule"]], rules[["rule"]]), problems[["row"]])
    by <- unlist(lapply(
      split(by, match(problems[["rule"]][by], rules[["rule"]])),
      utils::head,
      limit
    ))
    problems <- lapply(problems, `[`, as.integer(by))
  }
  type_file_report(
    type = checked[["type"]],
    rows = checked[["rows"]],
    rules = do.call(of[["rules"]], rules),
    problems = do.call(of[["problems"]], problems),
    file = file,
    unread = file_unread_type(
      column = unread[["column"]],
      text = unread[["text"]],
      cells = as.integer(unread[["cells"]]),
      first_row = vapply(unread[["rows"]], `[[`, 0L, 1L)
    ),
    recoded = file_recoded_type(
      column = read[["recoded"]][["column"]],
      text = read[["recoded"]][["text"]],
      value = read[["recoded"]][["value"]],
      cells = as.integer(read[["recoded"]][["cells"]])
    ),
    lines = file_lines_type(line = lines[["line"]], cells = lines[["cells"]]),
    other_lines = lines[["all"]],
    columns = columns_table(read),
    replaced = replaced_table(read)
  )
} # /file_report


# %% list_frame_of ----
#' The columns that were read as a data frame
#'
#' @param read What `read_file()` gives.
#'
#' @return Data frame.
#'
#' @keywords internal
#' @noRd
list_frame_of <- function(read) {
  out <- read[["columns"]]
  attr(out, "row.names") <- .set_row_names(read[["rows"]])
  class(out) <- "data.frame"
  out
} # /list_frame_of


# %% file_report_text ----
#' The text of a report of a file
#'
#' @param x A value of `R8::FileReport`.
#'
#' @return Character: Lines.
#'
#' @keywords internal
#' @noRd
file_report_text <- function(x) {
  c(
    format(r8upcast(x, .report_types()[["report"]])),
    file_report_lines(
      x[["other_lines"]],
      as.list(x[["unread"]]),
      as.list(x[["columns"]]),
      as.list(x[["replaced"]]),
      as.list(x[["recoded"]])
    )
  )
} # /file_report_text


# %% type_text ----
#' The text of a field type
#'
#' @param type An R8 field type.
#'
#' @return Character: The type as R8 writes it, such as `type_integer()`.
#'
#' @keywords internal
#' @noRd
type_text <- function(type) {
  sub("^<r8 field type> ", "", format(type)[[1L]])
} # /type_text


# %% columns_table ----
#' The table of the columns that were read
#'
#' @param read What `read_file()` gives, with the profiles of its columns and the
#'   record of their types.
#' @param types Named list: The types of the columns, which the crate decides
#'   (`Read::column_type()`).
#'
#' @return A value of the table `FileColumns`: the profiles that the crate gives, with
#'   each column's type as R8 writes it, or, where values are withheld, a factor's
#'   by the number of its levels, which `types` keeps.
#'
#' @keywords internal
#' @noRd
columns_table <- function(read, types = .column_types(read[["types"]])) {
  p <- read[["profiles"]]
  type <- p[["withheld_type"]]
  full <- is.na(type)
  type[full] <- vapply(
    types[p[["column"]][full]],
    type_text,
    "",
    USE.NAMES = FALSE
  )
  file_columns_type(
    column = p[["column"]],
    type = type,
    type_basis = p[["type_basis"]],
    cells = as.integer(
      lengths(read[["columns"]][p[["column"]]]) - p[["missing"]]
    ),
    missing = as.integer(p[["missing"]]),
    fits = ifelse(is.nan(p[["fits"]]), NA_real_, p[["fits"]]),
    distinct = as.integer(p[["distinct"]])
  )
} # /columns_table


# %% replaced_table ----
#' The table of the replaced texts
#'
#' @param read What `read_file()` gives.
#'
#' @return A value of the table `Replaced`.
#'
#' @keywords internal
#' @noRd
replaced_table <- function(read) {
  r <- read[["replaced"]]
  file_replaced_type(
    column = r[["column"]],
    text = r[["text"]],
    value = r[["value"]],
    cells = as.integer(r[["cells"]]),
    first_row = r[["first_row"]],
    why = r[["why"]]
  )
} # /replaced_table


# %% inference_report_text ----
#' The text of an inference
#'
#' @param x A value of `R8::InferenceReport`.
#'
#' @return Character: Lines.
#'
#' @keywords internal
#' @noRd
inference_report_text <- function(x) {
  inference_report_lines(
    x[["rows"]],
    as.list(x[["columns"]]),
    as.list(x[["replaced"]]),
    as.list(x[["unread"]])
  )
} # /inference_report_text
