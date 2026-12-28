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
#' For a package that writes the cells of a table to a file of another form,
#' such as a CSV or Parquet file: the table's descriptor, the
#' bytes that a `.r8h` file beside a CSV or TSV file holds, and a Parquet file
#' under its key `r8` in base64. It holds the value's type, the declarations it
#' was made under, the rows, each column's name and form, the table's metadata,
#' the levels of each column of `type_factor_open()`, the zone of each column of
#' `type_posixct_open()`, and the digest of each column's cells, so that a read
#' of the cells by it ([.descriptor_value()]) gives the value written.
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
#'   reads when it opens it, for the writer to raise with [.raise_record()] once
#'   the file is written, or `NULL`. A value that a `.r8d` file does not hold
#'   raises `r8_file_error`.
#'
#' @examples
#' x <- R8::Raven(id = 1:3, dose = c(2.5, NA, 4))
#' d <- .descriptor(x, "x.csv")
#' length(d[["bytes"]])
#'
#' @keywords internal
#' @export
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


# %% .descriptor_type ----
#' The columns that a table's descriptor describes
#'
#' For a package that reads the cells of a table from a file by its descriptor
#' ([.descriptor()]): the columns as [.table_type()] gives those of a type, each
#' of the kind of its form. A factor has its type's levels, or the descriptor's
#' of an open one, and a date-time its type's zone, or the descriptor's of an
#' open one. Every column is optional and not required, and the table is open,
#' so that a read gives every column of the file, which [.descriptor_value()]
#' checks against the descriptor.
#'
#' @param descriptor Raw, or character: The descriptor, or the text of the key
#'   `r8` of a Parquet file, in base64.
#' @param file Character: The file of the cells, as a refusal names it.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param found Optional character: The `.r8h` file, as a refusal names it;
#'   `NULL` for the key `r8` of the Parquet file `file`.
#' @param type Optional table type: The type that the read names, which is the
#'   descriptor's type, under the declaration that the descriptor holds.
#'
#' @return List: as [.table_type()] gives it, with `types` and `facts` empty;
#'   `type_name`, the qualified name of the descriptor's type; and `descriptor`,
#'   the descriptor decoded, which [.descriptor_value()] takes. A descriptor that
#'   does not decode raises `r8_file_error`, and a `type` of another type or
#'   declaration `r8_argument_error`.
#'
#' @examples
#' x <- R8::Raven(id = 1:3, site = factor(c("a", "b", "a")))
#' d <- .descriptor(x, "x.csv")
#' .descriptor_type(d[["bytes"]], "x.csv", found = "x.csv.r8h")[["columns"]]
#'
#' @keywords internal
#' @export
.descriptor_type <- function(descriptor, file, ..., found = NULL, type = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_name <- NULL
  if (!is.null(type)) {
    if (!is_table_type(type)) {
      refuse_argument("type", type, "table_type")
    }
    type_name <- if (inherits(type, "r8_type")) attr(type, "r8_name") else ""
  }
  res <- unwrap(r8_descriptor_type(descriptor, file, found, type_name))
  list(
    columns = list_frame(res[["columns"]]),
    types = list(),
    facts = list(),
    open = TRUE,
    type_name = res[["type_name"]],
    descriptor = res[["descriptor"]]
  )
} # /R8::.descriptor_type


# %% .descriptor_value ----
#' The value of a table's cells read by its descriptor
#'
#' For a package that reads the cells of a table from a file by its descriptor
#' ([.descriptor()]), as [.descriptor_type()] declares them: the value that the
#' descriptor describes. The columns read have the descriptor's names, in its
#' order, and its rows; each column's vector is read in the stored form of the
#' descriptor's type, a column of `type_factor_open()` with the descriptor's
#' levels and one of `type_posixct_open()` in its zone; and the digest of each
#' column of the value is the descriptor's. The value is of the registered
#' declarations where they are the descriptor's, and of the descriptor's
#' otherwise, as [r8read()] gives the value of a file.
#'
#' @param descriptor Raw, character, or the `descriptor` that
#'   [.descriptor_type()] gives: As [.descriptor_type()] takes it, or the
#'   descriptor that it decodes.
#' @param columns Named list: The columns read, in the order of the file.
#' @param rows Integer \[0, Inf): The rows read.
#' @param file Character: The file of the cells, as the message and a refusal
#'   name it.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param found Optional character: As [.descriptor_type()] takes it.
#' @param of_file Optional character: Every column of the file, in its order, where
#'   `columns` holds some of them. The value is then what [r8select()] gives of the
#'   table that the descriptor describes.
#' @param rows_of Optional numeric: The rows of the file, where `columns` holds some of
#'   them. The digests, which are of every cell, are then not compared.
#' @param unread Character: The columns with cells that do not read as the
#'   descriptor's types, which differ from those that it describes.
#' @param seconds Numeric \[0, Inf): The time of the read of the cells, which
#'   the time of the message adds.
#'
#' @return List: `value`, the value, and `message`, the record of the
#'   progress line of the read, of the code `file_read`, which [.message()]
#'   writes. Cells that differ from those that the descriptor describes, by
#'   their rows, their columns, or a column's digest, raise `r8_file_error`,
#'   which names each column that differs.
#'
#' @examples
#' x <- R8::Raven(id = 1:3, site = factor(c("a", "b", "a")))
#' d <- .descriptor(x, "x.csv")
#' columns <- list(id = 1:3, site = factor(c("a", "b", "a")))
#' read <- .descriptor_value(d[["bytes"]], columns, 3L, "x.csv", found = "x.csv.r8h")
#' read[["message"]][["headline"]]
#'
#' @keywords internal
#' @export
.descriptor_value <- function(
  descriptor,
  columns,
  rows,
  file,
  ...,
  found = NULL,
  of_file = NULL,
  rows_of = NULL,
  unread = character(),
  seconds = 0
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  res <- r8_descriptor_value(
    descriptor,
    columns,
    as.double(rows),
    file,
    found,
    of_file,
    rows_of,
    as.character(unread),
    as.double(seconds),
    threads_of(NULL)
  )
  unwrap(res)
  if (inherits(res, "r8_problems")) {
    value_abort(
      res[["errors"]],
      file,
      attempt = "read",
      key = "value_problems_file",
      input_hints = FALSE
    )
  }
  res
} # /R8::.descriptor_value
