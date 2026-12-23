# file_report.R
# ::R8::
# 2026- EDG rtemis.org

# The report of a file: what R8 reports of its columns and rows, and what does not
# read.
#
# spec: R8/io

# %% the types of a report of a file ----
# `.onLoad()` binds them (`bind_own_types()`).
type_file_report <- NULL
type_inference_report <- NULL
type_limits <- NULL
file_unread_type <- NULL
file_recoded_type <- NULL
file_lines_type <- NULL
file_replaced_type <- NULL
column_profiles_type <- NULL


# %% display_file_reports ----
#' Implement `Display` for the reports of a file
#'
#' @return The last impl's object, invisibly.
#'
#' @keywords internal
#' @noRd
display_file_reports <- function() {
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
} # /R8::display_file_reports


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
#' @return A value of the table `ColumnProfiles`: the profiles that the crate gives, with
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
  column_profiles_type(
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
