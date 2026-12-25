# read-back.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Writes a table of each kind of column as a Parquet file with R8, reads it
# with nanoparquet, and stops where a cell differs. R8's tests read each file
# with R8's own reader, so this script is the check by another one. Run against
# an installed R8: Rscript --vanilla bench/files/read-back.R [library=<path>].

library <- sub("^library=", "", grep("^library=", commandArgs(TRUE), value = TRUE))
if (length(library)) {
  .libPaths(c(library, .libPaths()))
}
library(R8)

same <- function(x, y) stopifnot(identical(x, y))

x <- r8to_raven(
  data.frame(
    l = c(TRUE, NA),
    i = c(1L, NA),
    d = c(NaN, NA),
    s = c("", NA),
    f = factor(c("b", NA), c("a", "b")),
    u = as.Date(c("2020-01-31", NA)),
    t = as.POSIXct(c("2020-01-31 10:00:00.25", NA), tz = "UTC")
  )
)
f <- tempfile(fileext = ".parquet")
r8write_table(x, f, verbosity = 0L)
y <- as.data.frame(nanoparquet::read_parquet(f))
same(y$l, c(TRUE, NA))
same(y$i, c(1L, NA))
same(y$d, c(NaN, NA))
same(y$s, c("", NA))
same(y$f, c("b", NA))
same(as.numeric(y$u), as.numeric(x$u))
same(as.numeric(y$t), as.numeric(x$t))
unlink(f)
cat("nanoparquet reads what R8 writes\n")
