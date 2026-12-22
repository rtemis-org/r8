# calls.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Calls of typed functions in the expressions of calc(): `spread()` of the
# test package r8pkgR, whose body is in Rust, against the same function with
# its body in R and against the dialect's `max(each()) - min(each())`, each as
# `r8map(v, calc(...), by = "g")` over 10 columns of 10^6 rows at 100, 10^4,
# and 10^5 groups, so that 10^3, 10^5, and 10^6 calls of the function run;
# `r8map(v, spread, by = "g")`, the plain form of the map ("plain"), and the
# same with a progress hook that does nothing ("hooked"). The map over items
# (`items()`) times the check of a call and its calls of a typed function
# over a list and a vector: `spread()` and `spread_r()` over a list of 20
# vectors, `scaled()` with a constant over 200 doubles, and over none, which
# times the check alone. `reported()` times the calls of a map over 200 and
# 5,000 items at `verbosity` 0 and 1, without a hook and with one that does
# nothing.
# Times are medians of `reps` runs, in ms, one run for the body in R, and
# medians of bench::mark() in microseconds at the size of rtemis's tuner. Run
# against installed release builds of R8 and r8pkgR:
# `R_LIBS=<library of R8>:<library of r8pkgR> Rscript bench/calls.R`.
# spec: R8/raven#summaries

suppressPackageStartupMessages({
  library(R8)
  library(r8pkgR)
})

ms <- function(f, reps = 3L) {
  f()
  stats::median(replicate(reps, system.time(f())[["elapsed"]])) * 1000
}

op <- options(r8.namespace = "bench")
spread_r <- new_function(
  "spread_r",
  function(x = arg(type_vec(type_double()))) max(x) - min(x),
  return_type = type_double()
)
scaled <- new_function(
  "scaled",
  function(x = arg(type_double()), by = arg(type_double())) x * by,
  return_type = type_double()
)
options(op)

# 10 columns of n rows in g groups.
columns <- function(n, g) {
  set.seed(1L)
  d <- as.data.frame(matrix(rnorm(n * 10L), n, 10L, dimnames = list(NULL, paste0("x", 1:10))))
  d$g <- sample.int(g, n, TRUE)
  r8to_raven(d)
}

by_groups <- function(n, g) {
  v <- columns(n, g)
  rust <- calc(spread(each()))
  in_r <- calc(spread_r(each()))
  dialect <- calc(max(each()) - min(each()))
  hook <- list(begin = function(total, label, kind) 1L, update = function(h, n) NULL, end = function(h, s) NULL)
  times <- c(
    rust = ms(\() r8map(v, rust, by = "g", n_threads = 1L)),
    plain = ms(\() r8map(v, spread, by = "g", n_threads = 1L)),
    hooked = {
      op <- options(r8.progress = hook)
      on.exit(options(op))
      ms(\() r8map(v, spread, by = "g", n_threads = 1L))
    },
    r = ms(\() r8map(v, in_r, by = "g", n_threads = 1L), 1L),
    dialect = ms(\() r8map(v, dialect, by = "g", n_threads = 1L))
  )
  data.frame(rows = n, groups = g, calls = 10L * g, as.list(round(times, 1)))
}

# rtemis's tuner: 20 combinations of 10 resamples, 3 metrics.
tuner <- function() {
  set.seed(4L)
  v <- Raven(
    combo = rep(1:20, each = 10L),
    auc = runif(200L),
    balanced_accuracy = runif(200L),
    brier = runif(200L)
  )
  b <- bench::mark(
    rust = r8map(v, calc(spread(each())), by = "combo"),
    plain = r8map(v, spread, by = "combo"),
    r = r8map(v, calc(spread_r(each())), by = "combo"),
    dialect = r8map(v, calc(max(each()) - min(each())), by = "combo"),
    check = FALSE,
    min_iterations = 200L
  )
  data.frame(expression = as.character(b$expression), median_us = round(as.numeric(b$median) * 1e6, 1))
}

# A map over items: 20 vectors of 10 doubles, and 200 doubles.
items <- function() {
  set.seed(5L)
  vectors <- split(runif(200L), rep(1:20, each = 10L))
  x <- runif(200L)
  b <- bench::mark(
    items_rust = r8map(vectors, spread),
    items_r = r8map(vectors, spread_r),
    items_args = r8map(x, scaled, args = list(by = 2)),
    items_none = r8map(double(), scaled, args = list(by = 2)),
    check = FALSE,
    min_iterations = 200L
  )
  data.frame(expression = as.character(b$expression), median_us = round(as.numeric(b$median) * 1e6, 1))
}

# A map over items of a function whose body is R code, by its verbosity and
# its hook.
reported <- function() {
  set.seed(6L)
  hook <- list(begin = function(total, label, kind) 1L, update = function(h, n) NULL, end = function(h, s) NULL)
  times <- function(n) {
    x <- runif(n)
    at <- function(verbosity) r8map(x, scaled, args = list(by = 2), verbosity = verbosity)
    timed <- function(hook) {
      op <- options(r8.progress = hook)
      on.exit(options(op))
      b <- bench::mark(v0 = at(0L), v1 = at(1L), check = FALSE, min_iterations = 100L)
      as.numeric(b$median) * 1e6
    }
    data.frame(
      items = n,
      hook = rep(c("none", "empty"), each = 2L),
      verbosity = c(0L, 1L, 0L, 1L),
      median_us = round(c(timed(NULL), timed(hook)), 1)
    )
  }
  rbind(times(200L), times(5000L))
}

main <- function() {
  cat("R8", as.character(packageVersion("R8")), "\n\n")
  print(do.call(rbind, lapply(c(1e2L, 1e4L, 1e5L), \(g) by_groups(1e6L, g))), row.names = FALSE)
  cat("\n")
  print(tuner(), row.names = FALSE)
  cat("\n")
  print(items(), row.names = FALSE)
  cat("\n")
  print(reported(), row.names = FALSE)
}

if (sys.nframe() == 0L) main()
