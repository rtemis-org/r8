# report.R
# ::R8.io::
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
  of <- R8::.report_types()
  count <- R8::type_integer(min = 0L)
  row <- R8::type_integer(min = 1L)
  text <- R8::type_character()
  set <- function(name, value) assign(name, value, envir = ns)
  set(
    "file_unread_type",
    R8::new_table_type(
      "Unread",
      columns = list(
        column = text,
        text = R8::option(text),
        cells = count,
        first_row = row
      ),
      description = "The texts of a file that do not read; a missing text stands for the others of its column."
    )
  )
  set(
    "file_recoded_type",
    R8::new_table_type(
      "Recoded",
      columns = list(column = text, text = text, value = text, cells = count),
      description = "The texts of a file that read as given values."
    )
  )
  set(
    "file_replaced_type",
    R8::new_table_type(
      "Replaced",
      columns = list(
        column = text,
        text = text,
        value = R8::option(text),
        cells = count,
        first_row = row,
        why = R8::type_character(
          values = c("missing code", "missing by smart", "limit", "recoded")
        )
      ),
      description = "The texts that were read as missing cells or as other values: a missing value is a missing cell."
    )
  )
  set(
    "file_columns_type",
    R8::new_table_type(
      "Columns",
      columns = list(
        column = text,
        type = text,
        decided = R8::type_character(
          values = c(
            "declared",
            "inferred",
            "kept",
            "few cells",
            "text again",
            "identifiers",
            "factor"
          )
        ),
        cells = count,
        missing = count,
        fits = R8::option(R8::type_double(min = 0, max = 1)),
        distinct = count
      ),
      description = "The type of each column, how it was reached, its cells that are not missing, its missing cells, the share of its cells that fit the type where samples decided it, and its distinct values that are not missing."
    )
  )
  set(
    "type_limits",
    R8::new_struct(
      "Limits",
      fields = list(
        below = R8::option(R8::type_double(min = 0)),
        above = R8::option(R8::type_double(min = 0))
      ),
      description = "The factors of the limits of a column of numbers: `<0.3` reads as 0.3 times `below`, and `>1000` as 1000 times `above`."
    )
  )
  set(
    "file_lines_type",
    R8::new_table_type(
      "Lines",
      columns = list(line = R8::type_double(min = 1), cells = count),
      description = "The lines of a file that have another number of cells than the header."
    )
  )
  set(
    "type_file_report",
    R8::new_struct(
      "FileReport",
      extends = of[["report"]],
      fields = list(
        file = text,
        unread = file_unread_type,
        recoded = file_recoded_type,
        lines = file_lines_type,
        other_lines = R8::type_double(min = 0),
        columns = file_columns_type,
        replaced = file_replaced_type
      ),
      description = "What a check of a file found."
    )
  )
  set(
    "type_inference_report",
    R8::new_struct(
      "InferenceReport",
      fields = list(
        rows = count,
        types = R8::option(R8::host_class("list")),
        columns = file_columns_type,
        replaced = file_replaced_type,
        unread = file_unread_type,
        na_strings_in = R8::option(R8::host_class("list"))
      ),
      description = "The types of a table decided by `r8infer()`: the named list of column types, how each was reached, the texts read as missing or as other values, the texts with a digit that do not read, and the texts that `\"smart\"` made missing, by column."
    )
  )
  R8::impl(
    R8::Display,
    type_file_report,
    methods = list(format = function(x, ...) file_report_text(x))
  )
  R8::impl(
    R8::Display,
    type_inference_report,
    methods = list(format = function(x, ...) inference_report_text(x))
  )
} # /R8.io::declare_file_report


# %% file_report ----
#' The report of a file
#'
#' @param file Character: The file.
#' @param read What `read_file()` gives.
#' @param type The type.
#' @param declared What `declared_columns()` gives.
#' @param limit Integer: The problems listed for each column and rule.
#'
#' @return A value of `R8io::FileReport`.
#'
#' @keywords internal
#' @noRd
file_report <- function(file, read, type, declared, limit) {
  of <- R8::.report_types()
  checked <- R8::r8check(list_frame_of(read), type, limit = limit)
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
        found = paste0(cells[["column"]], " = ", quoted(cells[["text"]])),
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
    rules = of[["rules"]](rules),
    problems = of[["problems"]](problems),
    file = basename(file),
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
    columns = columns_table(read, declared),
    replaced = replaced_table(read)
  )
} # /R8.io::file_report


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
} # /R8.io::list_frame_of


# %% file_report_text ----
#' The text of a report of a file
#'
#' @param x A value of `R8io::FileReport`.
#'
#' @return Character: Lines.
#'
#' @keywords internal
#' @noRd
file_report_text <- function(x) {
  base <- format(R8::r8upcast(x, R8::.report_types()[["report"]]))
  unread <- as.list(x[["unread"]])
  recoded <- as.list(x[["recoded"]])
  n <- length(unread[["column"]])
  most <- 10L
  i <- seq_len(min(n, most))
  text <- ifelse(
    is.na(unread[["text"]][i]),
    "other texts",
    quoted(unread[["text"]][i])
  )
  j <- seq_along(recoded[["column"]])
  c(
    base,
    if (x[["other_lines"]] > 0) {
      paste0(
        counted(x[["other_lines"]], "line"),
        " with another number of cells than the header ",
        if (x[["other_lines"]] == 1) "is" else "are",
        " left out ($lines)"
      )
    },
    if (n > 0L) "Texts that do not read ($unread)",
    if (n > 0L) {
      paste0(
        "  ",
        base::format(unread[["column"]][i]),
        "  ",
        base::format(text),
        "  ",
        counted(unread[["cells"]][i], "cell"),
        ", first in row ",
        big(unread[["first_row"]][i])
      )
    },
    if (n > most) paste0("  and ", counted(n - most, "other text")),
    if (
      any(
        as.list(x[["columns"]])[["decided"]] %in%
          c("inferred", "few cells", "text again", "identifiers", "factor")
      )
    ) {
      inferred_text(x)
    },
    if (length(j) > 0L) "Texts that read as given values ($recoded)",
    if (length(j) > 0L) {
      paste0(
        "  ",
        base::format(recoded[["column"]]),
        "  ",
        base::format(paste0(
          quoted(recoded[["text"]]),
          " as ",
          recoded[["value"]]
        )),
        "  ",
        counted(recoded[["cells"]], "cell")
      )
    }
  )
} # /R8.io::file_report_text


# %% type_of ----
#' The R8 column type of a vector
#'
#' @param x A column: a logical, integer, double, character, factor, Date, or POSIXct
#'   vector.
#'
#' @return An R8 field type, `option()` of it where `x` has a missing cell.
#'
#' @keywords internal
#' @noRd
type_of <- function(x) {
  type <- if (is.factor(x)) {
    R8::type_factor(levels(x))
  } else if (inherits(x, "Date")) {
    R8::type_date()
  } else if (inherits(x, "POSIXct")) {
    R8::type_posixct()
  } else if (is.logical(x)) {
    R8::type_logical()
  } else if (is.integer(x)) {
    R8::type_integer()
  } else if (is.double(x)) {
    R8::type_double()
  } else {
    R8::type_character()
  }
  if (anyNA(x)) R8::option(type) else type
} # /R8.io::type_of

type_text <- function(type) {
  sub("^<r8 field type> ", "", format(type)[[1L]])
} # /R8.io::type_text


# %% columns_table ----
#' The table of the columns that were read
#'
#' @param read What `read_file()` gives.
#' @param declared What `declared_columns()` gives, or `NULL`.
#' @param kept Optional named list: Columns that were not read, by name.
#' @param order Optional character: The names of the columns in the order of the
#'   table.
#'
#' @return A value of the table `Columns`.
#'
#' @keywords internal
#' @noRd
columns_table <- function(read, declared, kept = NULL, order = NULL) {
  columns <- c(read[["columns"]], kept)
  if (!is.null(order)) {
    columns <- columns[order]
  }
  names <- names(columns)
  columns <- unname(columns)
  decided <- read[["decided"]]
  at <- match(names, decided[["column"]])
  declared_names <- as.character(declared[["columns"]][["name"]])
  how <- ifelse(names %in% names(kept), "kept", "inferred")
  how[names %in% declared_names] <- "declared"
  sampled <- decided[["sampled"]][at]
  how[!is.na(at) & sampled < 10] <- "few cells"
  how[!is.na(at) & decided[["identifiers"]][at]] <- "identifiers"
  how[!is.na(at) & decided[["again"]][at]] <- "text again"
  how[
    how %in% c("inferred", "few cells") & vapply(columns, is.factor, NA)
  ] <- "factor"
  fits <- ifelse(
    !is.na(at) & decided[["cells"]][at] > 0,
    decided[["fits"]][at] / decided[["cells"]][at],
    NA_real_
  )
  file_columns_type(
    column = names,
    type = vapply(columns, function(x) type_text(type_of(x)), ""),
    decided = how,
    cells = vapply(columns, function(x) sum(!is.na(x)), 0L),
    missing = vapply(columns, function(x) sum(is.na(x)), 0L),
    fits = fits,
    distinct = vapply(columns, function(x) length(unique(x[!is.na(x)])), 0L)
  )
} # /R8.io::columns_table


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
} # /R8.io::replaced_table


# %% replaced_text ----
#' The lines of the replaced texts
#'
#' @param replaced List: The columns of a table `Replaced`.
#' @param most Integer: The most lines.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
replaced_text <- function(replaced, most = 10L) {
  n <- length(replaced[["column"]])
  if (n == 0L) {
    return(character())
  }
  i <- seq_len(min(n, most))
  value <- ifelse(
    is.na(replaced[["value"]][i]),
    "missing",
    replaced[["value"]][i]
  )
  c(
    paste0(
      "  ",
      base::format(replaced[["column"]][i]),
      "  ",
      base::format(paste0(quoted(replaced[["text"]][i]), " as ", value)),
      "  ",
      base::format(counted(replaced[["cells"]][i], "cell")),
      "  ",
      replaced[["why"]][i]
    ),
    if (n > most) paste0("  and ", counted(n - most, "other text"))
  )
} # /R8.io::replaced_text


# %% inference_report_text ----
#' The text of an inference
#'
#' @param x A value of `R8io::InferenceReport`.
#'
#' @return Character: Lines.
#'
#' @keywords internal
#' @noRd
inference_report_text <- function(x) {
  columns <- as.list(x[["columns"]])
  unread <- as.list(x[["unread"]])
  fits <- ifelse(
    is.na(columns[["fits"]]),
    "-",
    sprintf("%.2f", columns[["fits"]])
  )
  table <- rbind(
    c("column", "type", "decided", "missing", "fits", "distinct"),
    cbind(
      columns[["column"]],
      columns[["type"]],
      columns[["decided"]],
      big(columns[["missing"]]),
      fits,
      big(columns[["distinct"]])
    )
  )
  left <- c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)
  for (j in seq_len(ncol(table))) {
    table[, j] <- formatC(
      table[, j],
      width = max(nchar(table[, j])),
      flag = if (left[[j]]) "-" else " "
    )
  }
  lines <- paste0("  ", apply(table, 1L, paste, collapse = "  "))
  n_unread <- length(unread[["column"]])
  replaced <- as.list(x[["replaced"]])
  shown <- replaced[["why"]] != "missing code"
  replaced <- lapply(replaced, `[`, shown)
  c(
    paste0(
      "<R8io::InferenceReport> ",
      counted(x[["rows"]], "row"),
      ", ",
      counted(length(columns[["column"]]), "column")
    ),
    lines,
    if (length(replaced[["column"]]) > 0L) {
      "Texts read as missing or as values ($replaced)"
    },
    replaced_text(replaced),
    if (n_unread > 0L) {
      "Texts that do not read, which stop r8set_types() ($unread)"
    },
    if (n_unread > 0L) {
      paste0(
        "  ",
        base::format(unread[["column"]]),
        "  ",
        base::format(quoted(unread[["text"]])),
        "  ",
        counted(unread[["cells"]], "cell"),
        ", first in row ",
        big(unread[["first_row"]])
      )
    }
  )
} # /R8.io::inference_report_text


# %% inferred_text ----
#' The lines of the columns that a check of a file inferred
#'
#' @param x A value of `R8io::FileReport`.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
inferred_text <- function(x) {
  columns <- as.list(x[["columns"]])
  inferred <- columns[["decided"]] != "declared"
  replaced <- as.list(x[["replaced"]])
  shown <- replaced[["why"]] %in% c("missing by smart", "limit")
  replaced <- lapply(replaced, `[`, shown)
  c(
    "Inferred columns ($columns)",
    paste0(
      "  ",
      base::format(columns[["column"]][inferred]),
      "  ",
      base::format(columns[["type"]][inferred]),
      "  ",
      columns[["decided"]][inferred]
    ),
    if (length(replaced[["column"]]) > 0L) {
      "Texts read as missing or as limits ($replaced)"
    },
    replaced_text(replaced)
  )
} # /R8.io::inferred_text
