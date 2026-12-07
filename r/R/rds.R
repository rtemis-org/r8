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
#' @param x An object: an R8 value, or any other.
#' @param file Character: The path of the file.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param compression Character \{"gzip", "none", "bzip2", "xz"\}: The
#'   compression of the file.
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
#' unlink(file)
#' options(op)
#'
#' @export
r8write_rds <- function(x, file, ..., compression = "gzip") {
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
  open <- opens[[compression]]
  bytes <- serialize(x, NULL)
  con <- open(file, "wb")
  on.exit(close(con))
  for (part in list(bytes, RDS_MAGIC, r8_sha256(bytes, length(bytes)))) {
    writeBin(part, con)
  }
  invisible(file)
} # /R8::r8write_rds


# %% r8read_rds ----
#' @rdname r8write_rds
#' @export
r8read_rds <- function(file) {
  check_path(file)
  if (!file.exists(file) || dir.exists(file)) {
    r8_fail("r8read_rds_not_file", file = file)
  }
  bytes <- read_bytes(file)
  n <- length(bytes)
  tail <- length(RDS_MAGIC) + 32L
  at <- seq.int(n - tail + 1L, length.out = length(RDS_MAGIC))
  if (n <= tail || !identical(bytes[at], RDS_MAGIC)) {
    r8_fail("r8read_rds_has_no_checksum", file = file)
  }
  # The content is hashed and read in place: unserialize() reads the object
  # from the start of the vector and leaves the magic and the checksum after it.
  if (!identical(r8_sha256(bytes, n - tail), bytes[seq.int(n - 31L, n)])) {
    r8_fail(
      "r8read_rds_damaged_its_content",
      file = file
    )
  }
  unserialize(bytes)
} # /R8::r8read_rds


# %% check_path ----
#' Check the path of a file
#'
#' @param file The path.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
check_path <- function(file) {
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    argument_value(file, "file", "string")
  }
  if (!nzchar(file)) {
    r8_fail("path_empty", file = file)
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
