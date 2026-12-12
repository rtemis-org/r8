# memory.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The memory need that a call states against the growth of the resident memory
# that the call causes. The script raises `r8.memory_limit` from 1 byte until
# the call runs, recording the need that each refusal states, then runs the
# call `reps` times, each after `gc()`, and samples the resident memory every
# 1 ms (`r8_sampler_start()`); the growth of a call is its peak less the
# resident memory before it. Two calls:
#
# - `pivot values` and `pivot aggregates`: `r8pivot()` of the table
#   benchmark's long table, 10^6 rows of 250,000 patients and 4 tests in random
#   order, by `patient`, with `values_from = "value"` or
#   `aggregates = calcs(mean(value))`;
# - `read <file>`: `r8read_table(file)` of R8.io, for a CSV or a Parquet file.
#
# Run in a fresh process with the allocator's cache of large blocks off, against
# an installed release build: `MallocLargeCache=0 R_LIBS=<library> Rscript
# bench/memory.R pivot values 15`, or `... Rscript bench/memory.R read
# <file> 7`. Each run prints the needs, the median growth, and its range.
# spec: R8/reshape#memory

args <- commandArgs(trailingOnly = TRUE)
op <- args[[1L]]
what <- args[[2L]]
reps <- if (length(args) >= 3L) as.integer(args[[3L]]) else 7L

suppressMessages(library(R8))

if (op == "pivot") {
  set.seed(1L)
  p <- 250000L
  o <- sample.int(4L * p)
  long <- R8::Raven(
    patient = rep(seq_len(p), each = 4L)[o],
    test = rep(c("crp", "hba1c", "ldl", "tsh"), p)[o],
    value = stats::rnorm(4L * p)
  )
  run <- switch(
    what,
    values = function() {
      R8::r8pivot(
        long,
        "test",
        values_from = "value",
        by = "patient",
        verbosity = 0L
      )
    },
    aggregates = function() {
      R8::r8pivot(
        long,
        "test",
        by = "patient",
        aggregates = R8::calcs(mean(value)),
        verbosity = 0L
      )
    },
    stop("the pivot is `values` or `aggregates`")
  )
} else if (op == "read") {
  suppressMessages(library(R8.io))
  run <- function() R8.io::r8read_table(what, verbosity = 0L)
} else {
  stop("the call is `pivot` or `read`")
}

units <- c(B = 1, KiB = 1024, MiB = 1024^2, GiB = 1024^3)

# The need that the refusal under `limit` states, or NULL where the call runs.
refusal_need <- function(limit) {
  options(r8.memory_limit = limit)
  on.exit(options(r8.memory_limit = NULL))
  e <- tryCatch(
    {
      run()
      NULL
    },
    error = identity
  )
  if (is.null(e)) {
    return(NULL)
  }
  m <- conditionMessage(e)
  hit <- regmatches(m, regexec("needs about ([0-9.]+) (B|KiB|MiB|GiB)", m))[[
    1L
  ]]
  if (length(hit) < 3L) {
    stop(m)
  }
  list(
    bytes = as.numeric(hit[[2L]]) * units[[hit[[3L]]]],
    text = sub("\n.*$", "", sub("^.*Received: ", "", m))
  )
}

limit <- 1
repeat {
  r <- refusal_need(limit)
  if (is.null(r)) {
    break
  }
  cat("NEED", r[["text"]], "\n")
  limit <- ceiling(r[["bytes"]] * 1.01)
}

invisible(run())
growth <- numeric(reps)
for (i in seq_len(reps)) {
  gc()
  start <- R8:::r8_usage()[["rss"]]
  s <- R8:::r8_sampler_start(1L)
  y <- run()
  peak <- R8:::r8_sampler_stop(s)
  rm(y)
  growth[[i]] <- (peak - start) / 2^20
}
cat(sprintf(
  "GROWTH median %.1f MiB (%.1f to %.1f) over %d calls\n",
  stats::median(growth),
  min(growth),
  max(growth),
  reps
))
