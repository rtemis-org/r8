# rds.R
# ::R8::
# 2026- EDG rtemis.org

# R's reader of serialized objects checks no sum, and a damaged file may end the
# session (R 4.6.2): five of the 291 bytes of a list of two numbers, 29 of the 405
# of an integer sequence, and 31 of the 776 of two R8 values do, each changed
# alone. The checksum is read before R's reader is called.

# The bytes between the serialized object and its SHA-256.
RDS_MAGIC <- as.raw(c(0x52, 0x38, 0x53, 0x00)) # "R8S\0"

# %% r8write_rds ----
#' Write and read an object with a checksum
#'
#' `r8write_rds()` writes an RDS file that ends in the SHA-256 of its content, and
#' `r8read_rds()` compares the two before R reads the object. `readRDS()` reads
#' the file too.
#'
#' R reads a serialized object without a check: a file that a disk or a transfer
#' damaged gives another object, an error of R's own, or a crash of the session.
#' `r8read_rds()` raises an error that names the file.
#'
#' A write writes a new file in the directory of `file`, which then takes its
#' place, so that a failed write leaves `file` as it was and removes the new
#' file. A file at `file` is refused with `file_exists` and stays as it is; with
#' `overwrite = TRUE`, the new file replaces it, after the write forces the new
#' file's data to the drive, and then the directory's entry, so that a crash of
#' the system after the replacement leaves the whole new file or the whole
#' earlier one. The write calls `fsync()` on Linux, `F_FULLFSYNC` on macOS,
#' which also flushes the drive's own cache, and `FlushFileBuffers()` on
#' Windows, where the directory's entry is left to the system. On macOS, a file
#' system that does not support `F_FULLFSYNC` gets `fsync()`. A write without
#' `overwrite` replaces no file and flushes nothing. A write that the file system
#' refuses is refused with `file_not_written` and the file system's reason. The
#' write states the file as the call gave it, the rows and the columns of a
#' table or the type of another object, the format, and the size, such as
#' `Wrote 150 rows × 5 columns to data/visits.rds (rds, 7.07 KiB).`
#'
#' @param x An object: an R8 value, or any other.
#' @param file Character: The path of the file.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param compression Character \{"gzip", "none", "bzip2", "xz"\}: The
#'   compression of the file.
#' @param overwrite Logical: Whether the write replaces a file at `file`.
#' @param verbosity Integer [0, Inf): 0 writes no message; 1 the message of the
#'   write, a condition of the class `r8_progress` and the code `file_written`.
#'
#' @return `r8write_rds()`: `file`, invisibly. `r8read_rds()`: The object. A file
#'   that is damaged, or that `r8write_rds()` did not write, raises `r8_file_error`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Point <- new_struct("Point", fields = list(x = type_double(), y = type_double()))
#' file <- tempfile(fileext = ".rds")
#' r8write_rds(Point(x = 1, y = 2), file)
#' r8read_rds(file)
#' r8write_rds(Point(x = 3, y = 4), file, overwrite = TRUE)
#' unlink(file)
#' options(op)
#'
#' @export
r8write_rds <- function(
  x,
  file,
  ...,
  compression = "gzip",
  overwrite = FALSE,
  verbosity = 1L
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_path(file)
  opens <- list(gzip = gzfile, none = base::file, bzip2 = bzfile, xz = xzfile)
  if (
    !is.character(compression) ||
      is.object(compression) ||
      length(compression) != 1L ||
      !compression %in% names(opens)
  ) {
    argument_value(compression, "compression", "compression")
  }
  overwrite <- check_flag(overwrite, "overwrite")
  verbosity <- verbosity_of(verbosity)
  path <- enc2utf8(path.expand(file))
  new <- unwrap(r8_file_new(path, enc2utf8(file), overwrite))
  # Removes the new file where the write ends before its place.
  on.exit(unlink(new), add = TRUE)
  bytes <- serialize(x, NULL)
  write_parts(
    opens[[compression]],
    new,
    list(bytes, RDS_MAGIC, r8_sha256(bytes, length(bytes)))
  )
  res <- unwrap(r8_file_place(x, new, path, enc2utf8(file), overwrite, "rds"))
  if (verbosity >= 1L) {
    .message(res[["message"]], "R8::write_rds")
  }
  invisible(file)
} # /R8::r8write_rds


# %% write_parts ----
#' Write raw vectors to a file through a connection
#'
#' @param open Function: The constructor of the connection, such as [gzfile()].
#' @param file Character: The path.
#' @param parts List: The raw vectors, written in order.
#'
#' @return `NULL`, invisibly; the connection is closed on exit.
#'
#' @keywords internal
#' @noRd
write_parts <- function(open, file, parts) {
  con <- open(file, "wb")
  on.exit(close(con))
  for (part in parts) {
    writeBin(part, con)
  }
  invisible(NULL)
} # /R8::write_parts


# %% r8read_rds ----
#' @rdname r8write_rds
#' @export
r8read_rds <- function(file) {
  check_path(file)
  if (!file.exists(file) || dir.exists(file)) {
    r8_fail("path_not_file", file = file, directory = dir.exists(file))
  }
  bytes <- read_bytes(file)
  n <- length(bytes)
  tail <- length(RDS_MAGIC) + 32L
  at <- seq.int(n - tail + 1L, length.out = length(RDS_MAGIC))
  if (n <= tail || !identical(bytes[at], RDS_MAGIC)) {
    r8_fail("checksum_missing", file = file)
  }
  # The content is hashed and read in place: unserialize() reads the object
  # from the start of the vector and leaves the magic and the checksum after it.
  if (!identical(r8_sha256(bytes, n - tail), bytes[seq.int(n - 31L, n)])) {
    r8_fail(
      "checksum_differs",
      file = file
    )
  }
  unserialize(bytes)
} # /R8::r8read_rds


# %% check_path ----
#' Check the path of a file or of a directory
#'
#' @param file The path.
#' @param arg Character: The argument that takes it.
#' @param kind Character \{"file", "directory"\}: What the path names.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
check_path <- function(file, arg = "file", kind = "file") {
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    argument_value(file, arg, "string")
  }
  if (!nzchar(file)) {
    r8_fail("path_empty", file = file, argument = arg, kind = kind)
  }
  invisible(NULL)
} # /R8::check_path


# %% read_bytes ----
#' The bytes of a file, decompressed
#'
#' A file without a compression is read in one vector of its size; a
#' compressed file in parts of 10 MB, which one vector then joins.
#'
#' @param file Character: The path.
#'
#' @return Raw: The bytes that a damaged compression gives before its end.
#'
#' @keywords internal
#' @noRd
read_bytes <- function(file) {
  head <- readBin(file, "raw", 6L)
  # The magic bytes of gzip, bzip2, and xz.
  compressed <- (length(head) >= 2L &&
    identical(head[1:2], as.raw(c(0x1f, 0x8b)))) ||
    (length(head) >= 3L && identical(head[1:3], charToRaw("BZh"))) ||
    identical(head, as.raw(c(0xfd, 0x37, 0x7a, 0x58, 0x5a, 0x00)))
  if (!compressed) {
    return(readBin(file, "raw", file.size(file)))
  }
  parts <- list()
  tryCatch(
    {
      # gzfile() reads each compression, and a file without one.
      con <- gzfile(file, "rb")
      on.exit(close(con))
      repeat {
        part <- suppressWarnings(readBin(con, "raw", 1e7))
        if (length(part) == 0L) {
          break
        }
        parts[[length(parts) + 1L]] <- part
      }
    },
    error = function(e) NULL
  )
  do.call(c, c(list(raw()), parts))
} # /R8::read_bytes
