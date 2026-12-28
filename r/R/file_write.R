# file_write.R
# ::R8::
# 2026- EDG rtemis.org

# %% r8write_table ----
#' Write a table to a file
#'
#' Writes the columns of a table as a CSV, TSV, or Parquet file, so that
#' [r8read_table()] with the type of the table reads the same values, a CSV or TSV
#' file with `missing_if_quoted = FALSE`. Units and descriptions are not written.
#'
#' A CSV or TSV file is UTF-8. A missing cell is empty and unquoted. A text is quoted
#' where it needs to be, and where it is empty or `NA`, which `missing_if_quoted = FALSE` reads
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
#' levels of each column of [type_factor_open()], the zone of each column of
#' [type_posixct_open()], and a digest of each column's cells. A Parquet file
#' holds it under the key `r8` of its key-value metadata, and a CSV or TSV file has
#' it beside it, in the file of its name and `.r8h`: `visits.csv.r8h`. A write with
#' a descriptor writes a CSV file with commas and a TSV file with tabs, and refuses
#' `delimiter`.
#' [r8read_table()] reads the file by its descriptor into the value written,
#' `identical()` to `x`. A key of 1 MB or more is stated in the message
#' `descriptor_large`, of class `r8_cost`, with the columns whose levels make it
#' large and what to do: every reader of a Parquet file reads its key-value
#' metadata when it opens the file, in a time that grows with its size, and arrow,
#' at its default limit, refuses a key of more than 100 MB. The message prints at
#' the first such write of a top-level command; the others are counted into one
#' message, `descriptor_large_repeated`, when the command ends.
#'
#' A write without a descriptor keeps a `.r8h` file that is beside the file, and
#' states it in the message `descriptor_kept`, of class `r8_cost`, with what to do:
#' a read of the file takes the descriptor, and refuses cells other than those it
#' describes. It prints at the first such write of a top-level command, and the
#' others are counted into `descriptor_kept_repeated`.
#'
#' @section Sensitive columns:
#' A table with a sensitive column ([column()]) is refused with
#' `columns_sensitive`, before any file is touched: another program that reads the
#' file would show the cells. The error names the columns, and [r8drop()] gives the
#' table without them. [r8write()] writes them, since its file keeps the mark.
#'
#' @section Files that exist:
#' A write without `overwrite` refuses a file that exists with `file_exists`,
#' after the checks of the arguments and before it converts the table or
#' describes it: `file`, and, with `descriptor = TRUE`, the `.r8h` file beside a
#' CSV or TSV file; the error names each file that exists. With
#' `overwrite = TRUE`, the new files replace them, each after the write forces
#' its data to the drive, and then the directory's entry, so that a crash of the
#' system after a replacement leaves the whole new file or the whole earlier
#' one. The write calls `fsync()` on Linux, `F_FULLFSYNC` on macOS, which also
#' flushes the drive's own cache, and `FlushFileBuffers()` on Windows, where the
#' directory's entry is left to the system. On macOS, a file system that does
#' not support `F_FULLFSYNC` gets `fsync()`. A write without `overwrite`
#' replaces no file and flushes nothing. A write writes each file to a
#' new file in its directory, then places the new files, the cells first: a
#' write that fails before the places leaves every file as it was and removes
#' the new files, and a place of the descriptor that fails after the place of
#' the cells leaves the new cells beside the earlier `.r8h` file, which a read
#' refuses unless it describes those cells; its error states that `file` is
#' written without its descriptor. A write that the file system refuses is
#' `file_not_written`, with the file system's reason. A write without a
#' descriptor keeps a `.r8h` file beside the file as it is.
#'
#' The write states the file as the call gave it, the rows and the columns of
#' the table, the format, and the size, and the descriptor that it writes, such
#' as `Wrote 150 rows × 5 columns to data/visits.csv (csv, 7.07 KiB).` The
#' message is a condition of the classes `r8_info_file_written` and
#' `r8_progress`.
#'
#' @param x A value of `type_dyn(Tabular)`: an R8 table, a data frame, or an object
#'   of another class that implements [Tabular], which the write converts to a
#'   raven as [r8to_raven()] does, with its messages.
#' @param file Character: The file.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param format Optional character \{"csv", "tsv", "parquet"\}: The format; `NULL`
#'   takes it from the name of the file.
#' @param delimiter Optional character: The character between two cells of a CSV or
#'   TSV file; `NULL` takes it from the format.
#' @param descriptor Logical: Whether the write writes the table's descriptor
#'   (section "Descriptor").
#' @param overwrite Logical: Whether the write replaces the files that exist
#'   (section "Files that exist").
#' @param verbosity Integer \[0, Inf): 0 writes no message; 1 the message of the
#'   write, and those of a large descriptor and of a `.r8h` file that is kept
#'   beside the file.
#'
#' @return Character: `file`, without names or a class, invisibly.
#'
#' @examples
#' file <- tempfile(fileext = ".csv")
#' r8write_table(Raven(a = c(1.5, NA), b = c("x", "NA")), file)
#' readLines(file)
#' r8read_table(file)
#' r8write_table(Raven(a = 1:3), file, overwrite = TRUE)
#' unlink(file)
#'
#' file <- tempfile(fileext = ".parquet")
#' r8write_table(Raven(a = c(1.5, NA), b = c("x", "NA")), file)
#' r8read_table(file)
#' unlink(file)
#'
#' file <- tempfile(fileext = ".csv")
#' x <- Raven(site = factor(c("north", "south"), levels = c("north", "south", "east")))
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
  overwrite = FALSE,
  verbosity = 1L
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  # A table of another class is written as the raven of its columns.
  if (!inherits(x, "r8_table")) {
    x <- r8to_raven(x, verbosity = verbosity)
  }
  form <- file_format(
    file,
    format,
    delimiter,
    write = TRUE,
    descriptor = descriptor
  )
  parquet <- identical(form[["format"]], "parquet")
  path <- enc2utf8(path.expand(file))
  label <- enc2utf8(file)
  refused <- write_table_check(
    x,
    length(names(x)),
    path,
    label,
    descriptor && !parquet,
    overwrite
  )
  if (!is.null(refused)) {
    r8_raise(refused)
  }
  columns <- as.list(r8to_data_frame(x))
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
  described <- if (descriptor) {
    .descriptor(x, label, key = parquet, caller = "R8::write_table")
  }
  res <- write_table_file(
    columns,
    path,
    label,
    form[["format"]],
    if (parquet) 0L else form[["delimiter"]],
    if (descriptor) {
      if (parquet) described[["key"]] else described[["bytes"]]
    },
    overwrite
  )
  if (!is.null(res[["record"]])) {
    r8_raise(res[["record"]])
  }
  if (verbosity >= 1L) {
    .message(res[["message"]], "R8::write_table")
    if (!is.null(described[["message"]])) {
      r8_raise(described[["message"]])
    }
    if (!is.null(res[["kept"]])) {
      r8_raise(res[["kept"]])
    }
  }
  # A path with names or of a class, as the string that it holds.
  invisible(as.character(file))
} # /r8write_table
