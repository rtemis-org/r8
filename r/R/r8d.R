# r8d.R
# ::R8::
# 2026- EDG rtemis.org

# %% r8write ----
#' Write and read an R8 value as an R8 data file
#'
#' `r8write()` writes an R8 value as an R8 data file, `.r8d`, and `r8read()`
#' reads it back: the value's type, the declarations it was made under, and its
#' fields. A value of a struct, an enum, or a table type reads back with the
#' type and the fields of the value written, and a table with its column types,
#' its facts, and its rules. Each vector, matrix, array, map, and column reads
#' back `identical()` to the one written; a `type_semi_structured()` value reads
#' back equal under [r8equal()].
#'
#' A file holds the declarations of the value's type and of the type of each
#' `type_dyn()` and `type_subtype()` value that it holds, and the ancestors of
#' each struct as its values have them. `r8read()` gives a value of the
#' registered declarations where the file's declarations of those types and the
#' ancestors are the same, and otherwise a value made under the file's
#' declarations, as `readRDS()` gives a saved value; [r8update()] converts it
#' to the registered declarations, and the message of the read names each type
#' whose declaration or ancestors differ. A read of some columns of a table, `columns`,
#' gives the value that [r8select()] gives of the whole value, and reads the
#' cells of those columns alone.
#'
#' A file holds no value of a host-only field: `r8write()` refuses a value
#' that holds one, and [r8write_rds()] writes it. A file holds a checksum of
#' each buffer of cells and of its footer, which a read checks.
#'
#' A write writes a new file in the directory of `file`, which then takes its
#' place, so that a failed write leaves `file` as it was and removes the new
#' file. A file at `file` is refused with `file_exists` and stays as it is;
#' with `overwrite = TRUE`, the new file replaces it, after the write forces the
#' new file's data to the drive, and then the directory's entry, so that a crash
#' of the system after the replacement leaves the whole new file or the whole
#' earlier one. The write calls `fsync()` on Linux, `F_FULLFSYNC` on macOS,
#' which also flushes the drive's own cache, and `FlushFileBuffers()` on
#' Windows, where the directory's entry is left to the system. On macOS, a file
#' system that does not support `F_FULLFSYNC` gets `fsync()`. A write without
#' `overwrite` replaces no file and flushes nothing. A write that the file
#' system refuses, such as one into a directory that does not exist, is
#' refused with `file_not_written` and the file system's reason. A `file` whose
#' name ends in `.csv`, `.tsv`, or `.parquet`, also before `.gz`, is refused with
#' `r8d_table_file`: [r8write_table()] writes these. A name that ends in `.html`,
#' that of a page, is refused with `r8d_page`. The write
#' states the file as the call gave it, the rows and the columns of a table or
#' the type of another value, the format, and the size, such as `Wrote 150 rows
#' × 5 columns to data/visits.r8d (r8d, 7.07 KiB).`
#'
#' @param x An R8 value: a raven, or a value of a struct, an enum, or a table
#'   type.
#' @param file Character: The path of the file.
#' @param overwrite Logical: Whether the write replaces a file at `file`.
#'
#' @return `r8write()`: `file`, invisibly. `r8read()`: The value. A file that
#'   is damaged, of another format, or of a value that its declarations refuse
#'   raises `r8_file_error`.
#'
#' @examples
#' x <- r8to_raven(data.frame(id = 1:3, dose = c(2.5, NA, 4)))
#' file <- tempfile(fileext = ".r8d")
#' r8write(x, file)
#' y <- r8read(file)
#' r8equal(x, y)
#' r8read(file, columns = "dose")
#' r8write(r8select(x, "dose"), file, overwrite = TRUE)
#' unlink(file)
#'
#' @export
r8write <- function(x, file, ..., overwrite = FALSE, verbosity = 1L) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_path(file)
  overwrite <- check_flag(overwrite, "overwrite")
  verbosity <- verbosity_of(verbosity)
  res <- unwrap(r8_write_r8d(
    x,
    enc2utf8(path.expand(file)),
    enc2utf8(file),
    overwrite
  ))
  if (verbosity >= 1L) {
    .message(res[["message"]], "R8::write")
  }
  invisible(file)
} # /R8::r8write


# %% r8read ----
#' @rdname r8write
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param columns Optional Character: The columns of a table to read, by name,
#'   each once; `NULL` reads every column. A file of a value of another type
#'   refuses `columns`.
#' @param verbosity Integer [0, Inf): 0 writes no message; 1 the message of the
#'   write or of the read, a condition of the class `r8_progress` and the code
#'   `file_written` or `file_read`, and the rules that a read of some columns
#'   leaves.
#'
#' @export
r8read <- function(file, ..., columns = NULL, verbosity = 1L) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_path(file)
  verbosity <- verbosity_of(verbosity)
  if (!is.null(columns)) {
    columns <- argument_value(columns, "columns", "distinct_strings")
  }
  mode <- .Call(
    .r8_c_enter,
    verbosity,
    FALSE, # explicit
    FALSE, # reorder_levels
    FALSE, # round_to_microsecond
    FALSE, # convert_zones
    FALSE, # remove_attributes
    FALSE # drop_members
  )
  on.exit(.Call(.r8_c_leave, mode), add = TRUE)
  res <- unwrap(r8_read_r8d(
    enc2utf8(path.expand(file)),
    enc2utf8(file),
    columns
  ))
  if (inherits(res, "r8_problems")) {
    value_abort(
      res[["errors"]],
      file,
      attempt = "read",
      key = "value_problems_file",
      input_hints = FALSE
    )
  }
  # The changes first: R code that hears a message may call R8.
  .Call(.r8_c_inform, verbosity)
  if (verbosity >= 1L) {
    .message(res[["message"]], "R8::read")
  }
  res[["value"]]
} # /R8::r8read


# %% .descriptor ----
#' The descriptor of a table value
#'
#' For [r8write_table()]: the table's descriptor, the
#' bytes that a `.r8h` file beside a CSV or TSV file holds, and a Parquet file
#' under its key `r8` in base64. It holds the value's type, the declarations it
#' was made under, the rows, each column's name and form, the table's metadata,
#' the levels of each column of `type_factor_open()`, the zone of each column of
#' `type_posixct_open()`, and the digest of each column's cells, so that a read
#' of the cells by it ([r8read_table()]) gives the value written.
#'
#' @param x An R8 value of a table type.
#' @param file Character: The file of the cells, as a refusal and the message
#'   name it.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param key Logical: Whether the descriptor is the key `r8` of the Parquet file
#'   `file`.
#' @param caller Character: The qualified name of the function that writes the
#'   file, which the message of a large key names and suggests.
#'
#' @return List: `bytes`, the descriptor as a raw vector; or with `key`, `key`,
#'   the descriptor in base64, and `message`, the record of the message
#'   `descriptor_large` of a key of 1 MB or more, which every reader of the file
#'   reads when it opens it, for the writer to raise with `r8_raise()` once
#'   the file is written, or `NULL`. A value that a `.r8d` file does not hold
#'   raises `r8_file_error`.
#'
#' @keywords internal
#' @noRd
.descriptor <- function(
  x,
  file,
  ...,
  key = FALSE,
  caller = "R8::write_table"
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  res <- unwrap(r8_descriptor(x, file, isTRUE(key), caller, threads_of(NULL)))
  res
} # /R8::.descriptor
