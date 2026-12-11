# write.R
# ::R8.io::
# 2026- EDG rtemis.org

# %% r8write_table ----
#' Write a table to a file
#'
#' Writes the columns of a table as a CSV, TSV, or Parquet file, so that
#' [r8read_table()] with the type of the table reads the same values, a CSV or TSV
#' file with `na_quoted = FALSE`. Units and descriptions are not written.
#'
#' A CSV or TSV file is UTF-8. A missing cell is empty and unquoted. A text is quoted
#' where it needs to be, and where it is empty or `NA`, which `na_quoted = FALSE` reads
#' back as texts. A number has the shortest form that reads back
#' exactly. A date and a date-time are in ISO 8601, a date-time in UTC, and a civil
#' date-time is `2024-01-31 10:00:00`, with the fraction of a second where it has one.
#' The cell of a factor is its label.
#'
#' A Parquet file holds a logical as BOOLEAN, an integer as INT32, a double as DOUBLE,
#' a text and a factor as STRING, the factor by its labels, a date as DATE, a
#' date-time as TIMESTAMP of microseconds adjusted to UTC, and a civil date-time as
#' TIMESTAMP of microseconds not adjusted to UTC. A missing cell is a null,
#' and `NaN` a value. Every column is optional, and the pages are compressed with
#' snappy.
#'
#' @section Descriptor:
#' With `descriptor = TRUE`, the write writes the table's descriptor: its type and
#' the declarations of the types it holds, its column types, facts, and rules, the
#' levels of each column of [R8::type_factor_open()], the zone of each column of
#' [R8::type_posixct_open()], and a digest of each column's cells. A Parquet file
#' holds it under the key `r8` of its key-value metadata, and a CSV or TSV file has
#' it beside it, in the file of its name and `.r8h`: `visits.csv.r8h`. A write with
#' a descriptor writes a CSV file with commas and a TSV file with tabs, and refuses
#' `delimiter`.
#' [r8read_table()] reads the file by its descriptor into the value written,
#' `identical()` to `x`. A key of 1 MB or more is stated in a message, with the
#' columns whose levels make it large: every reader of a Parquet file reads its
#' key-value metadata when it opens the file, in a time that grows with its size,
#' and arrow, at its default limit, refuses a key of more than 100 MB.
#'
#' A write without a descriptor beside which a `.r8h` file stays states it in a
#' message: a read of the file takes the descriptor, and refuses cells other than
#' those it describes.
#'
#' @param x An R8 table, or a data frame with columns that a table takes.
#' @param file Character: The file, which is replaced where it exists.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param format Optional character \{"csv", "tsv", "parquet"\}: The format; `NULL`
#'   takes it from the name of the file.
#' @param delimiter Optional character: The character between two cells of a CSV or
#'   TSV file; `NULL` takes it from the format.
#' @param descriptor Logical: Whether the write writes the table's descriptor
#'   (section "Descriptor").
#' @param verbosity Integer \[0, Inf): 0 writes no message; 1 the messages of a
#'   large descriptor and of a `.r8h` file that stays beside the file.
#'
#' @return `file`, invisibly.
#'
#' @examples
#' file <- tempfile(fileext = ".csv")
#' r8write_table(R8::Raven(a = c(1.5, NA), b = c("x", "NA")), file)
#' readLines(file)
#' r8read_table(file)
#' unlink(file)
#'
#' file <- tempfile(fileext = ".parquet")
#' r8write_table(R8::Raven(a = c(1.5, NA), b = c("x", "NA")), file)
#' r8read_table(file)
#' unlink(file)
#'
#' file <- tempfile(fileext = ".csv")
#' x <- R8::Raven(site = factor(c("north", "south"), levels = c("north", "south", "east")))
#' r8write_table(x, file, descriptor = TRUE)
#' y <- r8read_table(file)
#' identical(y, x)
#' unlink(c(file, paste0(file, ".r8h")))
#'
#' @export
r8write_table <- function(
  x,
  file,
  ...,
  format = NULL,
  delimiter = NULL,
  descriptor = FALSE,
  verbosity = 1L
) {
  if (...length() > 0L) {
    R8::.refuse_dots(...)
  }
  verbosity <- check_verbosity(verbosity)
  if (!isTRUE(descriptor) && !isFALSE(descriptor)) {
    descriptor <- R8::.argument_value(
      descriptor,
      "descriptor",
      R8::type_logical()
    )
  }
  if (is.data.frame(x)) {
    x <- R8::r8to_raven(x)
  }
  if (!inherits(x, "r8_table")) {
    R8::.refuse_argument("x", x, "tabular")
  }
  form <- file_format(file, format, delimiter, call = "write")
  if (form[["compressed"]]) {
    io_fail("delimited_compressed", received = file)
  }
  if (descriptor && !is.null(delimiter)) {
    io_fail("descriptor_delimiter", received = delimiter)
  }
  parquet <- identical(form[["format"]], "parquet")
  columns <- as.list(R8::r8to_data_frame(x))
  columns <- lapply(columns, function(v) {
    if (is.character(v)) {
      return(enc2utf8(v))
    }
    if (is.factor(v)) {
      levels(v) <- enc2utf8(levels(v))
    }
    v
  })
  names(columns) <- enc2utf8(names(columns))
  if (length(columns) == 0L) {
    io_fail("no_columns", received = x)
  }
  path <- path.expand(file)
  described <- if (descriptor) {
    R8::.descriptor(x, basename(file), key = parquet)
  }
  res <- if (parquet) {
    write_parquet_file(columns, path, described[["key"]])
  } else {
    write_delimited(columns, path, form[["delimiter"]])
  }
  if (!is.null(res)) {
    io_fail("file_not_written", file = file, why = res)
  }
  r8h <- paste0(path, ".r8h")
  if (descriptor && !parquet) {
    write_descriptor(described[["bytes"]], r8h)
  }
  if (verbosity >= 1L) {
    if (!is.null(described[["message"]])) {
      R8::.message(described[["message"]], "R8io::write_table")
    }
    if (!descriptor && !parquet && file.exists(r8h)) {
      R8::.message(
        descriptor_stays_message(basename(file), basename(r8h)),
        "R8io::write_table"
      )
    }
  }
  invisible(file)
} # /R8.io::r8write_table


# %% write_descriptor ----
#' Write a table's descriptor beside its file
#'
#' Writes the bytes to a new file in the directory of `path`, which then
#' replaces `path`, so that a failed write leaves `path` as it was.
#'
#' @param bytes Raw: The descriptor.
#' @param path Character: The `.r8h` file.
#'
#' @return `NULL`, invisibly; signals `r8_file_error`.
#'
#' @keywords internal
#' @noRd
write_descriptor <- function(bytes, path) {
  part <- tempfile(".r8h-", tmpdir = dirname(path))
  on.exit(unlink(part), add = TRUE)
  writeBin(bytes, part)
  if (!suppressWarnings(file.rename(part, path))) {
    io_fail(
      "file_not_written",
      file = basename(path),
      why = "the new file in its directory does not replace it"
    )
  }
  invisible(NULL)
} # /R8.io::write_descriptor
