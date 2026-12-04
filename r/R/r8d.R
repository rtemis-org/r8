# r8d.R
# ::R8::
# 2026- EDG rtemis.org

# %% r8write ----
#' Write and read a table as an R8 data file
#'
#' `r8write()` writes an R8 table as an R8 data file, `.r8d`, and `r8read()`
#' reads it back: the value's type, the declarations it was made under, its
#' metadata, and its cells. Each column reads back `identical()` to the column
#' written, and the value has the type, the column types, the facts, and the
#' rules of the value written.
#'
#' A file holds the declarations of the value's type. `r8read()` gives a value
#' of the registered declaration where the file's declaration is the same, and
#' otherwise a value made under the file's declaration, as `readRDS()` gives a
#' saved value; [r8update()] converts it to the registered declaration, and the
#' message of the read names it. A read of some columns, `columns`, gives the
#' value that [r8select()] gives of the whole value, and reads the cells of
#' those columns alone.
#'
#' A file holds a checksum of each column's cells and of its footer, which a
#' read checks. A write writes a new file in the directory of `file`, which
#' then replaces any file of that name, so that a failed write leaves `file`
#' as it was.
#'
#' @param x An R8 table: a raven or a value of a table type.
#' @param file Character: The path of the file.
#'
#' @return `r8write()`: `file`, invisibly. `r8read()`: The table. A file that is
#'   damaged, of another format, or of a value that its declarations refuse
#'   raises `r8_file_error`.
#'
#' @examples
#' x <- r8to_raven(data.frame(id = 1:3, dose = c(2.5, NA, 4)))
#' file <- tempfile(fileext = ".r8d")
#' r8write(x, file)
#' y <- r8read(file)
#' r8equal(x, y)
#' r8read(file, columns = "dose")
#' unlink(file)
#'
#' @export
r8write <- function(x, file) {
  check_path(file)
  res <- r8_write_r8d(x, enc2utf8(path.expand(file)), basename(file))
  if (inherits(res, "r8_refused")) {
    r8_raise(res[["record"]])
  }
  invisible(file)
} # /R8::r8write


# %% r8read ----
#' @rdname r8write
#'
#' @param columns Optional Character: The columns to read, by name, each once;
#'   `NULL` reads every column.
#' @param verbosity Integer [0, Inf): 0 writes no message; 1 the message of the
#'   read, and the rules that a read of some columns leaves.
#'
#' @export
r8read <- function(file, columns = NULL, verbosity = 1L) {
  check_path(file)
  verbosity <- verbosity_of(verbosity)
  if (!is.null(columns)) {
    columns <- argument_value(columns, "columns", "distinct_strings")
  }
  mode <- .Call(
    .r8_c_enter,
    verbosity,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE
  )
  on.exit(.Call(.r8_c_leave, mode), add = TRUE)
  res <- r8_read_r8d(enc2utf8(path.expand(file)), basename(file), columns)
  if (inherits(res, "r8_refused")) {
    r8_raise(res[["record"]])
  }
  if (inherits(res, "r8_problems")) {
    value_abort(
      "Cannot read",
      basename(file),
      res[["errors"]],
      key = "value_problems_file",
      input_hints = FALSE
    )
  }
  if (verbosity >= 1L) {
    .message(res[["message"]], "R8::read")
  }
  .Call(.r8_c_inform, verbosity)
  res[["value"]]
} # /R8::r8read
