# helper-r8d.R
# ::R8::
# 2026- EDG rtemis.org

# A raven of every column kind, with missing cells.
every_kind <- function() {
  ny <- "2024-01-01 10:00:00"
  r8to_raven(
    data.frame(
      int = c(1L, NA, -3L),
      dbl = c(1.5, NA, NaN),
      edge = c(-0, Inf, -Inf),
      txt = c("b", NA, "été"),
      empty = c("", "", NA),
      lgl = c(TRUE, NA, FALSE),
      fct = factor(c("x", NA, "y"), levels = c("y", "x", "z")),
      ord = factor(c("lo", "hi", NA), levels = c("lo", "hi"), ordered = TRUE),
      day = as.Date(c("2024-01-01", NA, "1969-12-31")),
      utc = as.POSIXct(c(ny, NA, "2020-06-01 00:00:01"), tz = "UTC"),
      blank = .POSIXct(c(1, NA, 3.5), tz = ""),
      bare = .POSIXct(c(1, NA, 3.5)),
      tokyo = as.POSIXct(c(ny, NA, ny), tz = "Asia/Tokyo"),
      odd = .POSIXct(c(0, 60, NA), tz = "Pacific/Chatham"),
      civil = r8as_civil(c(ny, NA, "1900-02-28 23:59:59.25")),
      open = factor(c("chr2", "chr1", NA), levels = c("chr1", "chr2", "chrX")),
      stringsAsFactors = FALSE
    ),
    types = list(
      tokyo = type_posixct_open(allow_missing = TRUE),
      odd = type_posixct_open(allow_missing = TRUE),
      open = type_factor_open(allow_missing = TRUE)
    )
  )
}

# The CRC-32C of `bytes` (RFC 3720, appendix B.4), as its 4 bytes in
# little-endian order: the checksum of a buffer and of the footer of `.r8d`.
crc32c <- function(bytes) {
  poly <- as.logical(c(intToBits(0x3B78L)[1:16], intToBits(0x82F6L)[1:16]))
  crc <- rep(TRUE, 32L)
  for (b in as.integer(bytes)) {
    crc[1:8] <- xor(crc[1:8], as.logical(intToBits(b)[1:8]))
    for (k in 1:8) {
      low <- crc[[1L]]
      crc <- c(crc[-1L], FALSE)
      if (low) {
        crc <- xor(crc, poly)
      }
    }
  }
  packBits(as.integer(!crc), "raw")
}

# The bytes of the file `b` with the cells `cells` changed to `new`: the
# checksum of the buffer in the footer's directory and the checksum of the
# footer in the trailer of 20 bytes match them. The footer holds the
# buffer's checksum once.
with_cells <- function(b, cells, new) {
  n <- length(b)
  length_at <- (n - 19L):(n - 12L)
  footer <- (n - 19L - readBin(b[length_at], "integer", endian = "little")):(n -
    20L)
  old <- crc32c(b[cells])
  starts <- which(vapply(
    seq_len(length(footer) - 3L),
    function(i) identical(b[footer[i:(i + 3L)]], old),
    TRUE
  ))
  stopifnot(length(starts) == 1L)
  at <- footer[starts:(starts + 3L)]
  b[cells] <- new
  b[at] <- crc32c(b[cells])
  b[(n - 11L):(n - 8L)] <- crc32c(b[footer])
  b
}
