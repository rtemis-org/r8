# load-time.R
# ::R8::
# 2026- EDG rtemis.org

# The time of library(R8) of the installed R8: the median of 20 fresh
# processes, in milliseconds, against the budget, 20 ms or the first argument;
# the status is 1 above it.
# spec: R8/class-system#typed-functions

args <- commandArgs(trailingOnly = TRUE)
budget <- if (length(args) > 0L) as.numeric(args[[1L]]) else 20
rscript <- file.path(R.home("bin"), "Rscript")
code <- paste0(
  "t0 <- proc.time()[[3L]]; ",
  "suppressPackageStartupMessages(library(R8)); ",
  "cat((proc.time()[[3L]] - t0) * 1000)"
)
times <- vapply(
  seq_len(20L),
  function(i) {
    out <- system2(rscript, c("-e", shQuote(code)), stdout = TRUE)
    as.numeric(out[[length(out)]])
  },
  0
)
cat(sprintf(
  "library(R8): median %.1f ms of 20 fresh processes, from %.1f to %.1f; budget %.0f ms\n",
  stats::median(times),
  min(times),
  max(times),
  budget
))
if (stats::median(times) > budget) {
  quit(status = 1L)
}
