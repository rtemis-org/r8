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
      tokyo = type_option(type_posixct_open()),
      odd = type_option(type_posixct_open()),
      open = type_option(type_factor_open())
    )
  )
}
