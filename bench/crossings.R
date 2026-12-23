# crossings.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The time of calls that cross from R into R8's Rust code, each beside a case
# without the part that it measures:
# - `params_typed`: `params()` with a typed argument, beside `params_bare` and
#   its type alone, `type_alone`;
# - `construct` and `write`: a struct of two doubles, and a write of one field;
# - `set_units_<n>`: `r8set()` of every column of a table of 3 rows and `n`
#   columns, each with a unit, which the write drops, at `verbosity` 0 and, as
#   `set_units_<n>_told`, at 1; beside `set_plain_<n>`, without units;
# - `disjoint_<n>` and `subset_<n>`: the construction of a struct of two vectors
#   of `n` texts with that rule; beside `unruled_<n>`;
# - `map_<n>`: `r8map()` of the mean of `n` columns by a key, over 10 rows.
# Each row gives the least and the median time of `rounds` rounds of a
# byte-compiled loop, in microseconds a call, on one thread. With
# `profile=<case>`, the script calls that case for `seconds` seconds under
# macOS's `sample` (sample.R) and prints the 40 functions with the most samples
# in their own code, and the 40 with the most in all.
# Usage, from the repository root, with a release build of R8 in the library
# `lib`: Rscript bench/crossings.R lib [rounds=9] [cases=<case>,...]
# [profile=<case>] [seconds=10]. Two builds are compared by alternating runs
# against their libraries.
# spec: R8/class-system#checks-at-a-call

args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 0L) {
  stop("Usage: Rscript bench/crossings.R lib [rounds=9] [cases=<case>,...] [profile=<case>] [seconds=10]")
}
argument <- function(key, default = NULL) {
  given <- grep(paste0("^", key, "="), args[-1L], value = TRUE)
  if (length(given)) sub(paste0("^", key, "="), "", given[[1L]]) else default
}
.libPaths(c(args[[1L]], .libPaths()))
rounds <- as.integer(argument("rounds", "9"))
profile <- argument("profile")
suppressPackageStartupMessages(library(R8))
options(r8.namespace = "benchcrossings", r8.n_threads = 1L)

Pair <- new_struct("Pair", fields = list(a = type_double(), b = type_double()))
pair <- Pair(a = 1, b = 2)

# The expression of `r8set()` of every column of a table of `n` columns.
set_every <- function(n, units, verbosity) {
  names <- paste0("v", seq_len(n))
  columns <- function(by) stats::setNames(lapply(seq_len(n), function(j) c(1, 2, 3) + by), names)
  table <- do.call(Raven, columns(0))
  if (units) {
    table <- r8set(table, unit = stats::setNames(rep("kg", n), names), verbosity = 0L)
  }
  set <- bquote(r8set(.(table), .(columns(1)), verbosity = .(verbosity)))
  if (verbosity > 0L) bquote(suppressMessages(.(set))) else set
}

# The expression of the construction of two vectors of `n` texts under `rule`,
# `"disjoint"`, `"subset"`, or `"none"`.
two_vectors <- function(n, rule) {
  Two <- new_struct(
    paste0("Two_", rule, "_", format(n, scientific = FALSE)),
    fields = list(x = type_vec(type_character()), y = type_vec(type_character())),
    rules = switch(
      rule,
      disjoint = list(APART = rule(disjoint(x, y))),
      subset = list(WITHIN = rule(subset(x, y))),
      none = list()
    )
  )
  x <- paste0("x", seq_len(n))
  y <- if (rule == "disjoint") paste0("y", seq_len(n)) else rev(x)
  bquote(.(Two)(x = .(x), y = .(y)))
}

map_of <- function(n) {
  columns <- stats::setNames(lapply(seq_len(n), function(j) as.double(1:10) + j), paste0("v", seq_len(n)))
  table <- do.call(Raven, c(list(k = rep(1:2, each = 5L)), columns))
  bquote(r8map(.(table), calc(mean(each())), by = "k", verbosity = 0L))
}

# Each case: the function that builds its expression, and the calls of a round.
cases <- list(
  type_alone = list(function() quote(R8::type_double(min = 0)), 2e3),
  params_bare = list(function() quote(params(x, tol)), 2e3),
  params_typed = list(function() quote(params(x, tol = R8::arg(R8::type_double(min = 0)))), 2e3),
  construct = list(function() quote(Pair(a = 1, b = 2)), 5e4),
  write = list(function() quote(pair[["a"]] <- 3), 5e4),
  set_plain_10 = list(function() set_every(10L, FALSE, 0L), 2e3),
  set_units_10 = list(function() set_every(10L, TRUE, 0L), 2e3),
  set_plain_10_told = list(function() set_every(10L, FALSE, 1L), 1e3),
  set_units_10_told = list(function() set_every(10L, TRUE, 1L), 1e3),
  set_plain_5000 = list(function() set_every(5000L, FALSE, 0L), 5),
  set_units_5000 = list(function() set_every(5000L, TRUE, 0L), 5),
  unruled_100 = list(function() two_vectors(100L, "none"), 2e3),
  subset_100 = list(function() two_vectors(100L, "subset"), 2e3),
  disjoint_100 = list(function() two_vectors(100L, "disjoint"), 1e3),
  unruled_100000 = list(function() two_vectors(100000L, "none"), 5),
  subset_100000 = list(function() two_vectors(100000L, "subset"), 2),
  disjoint_100000 = list(function() two_vectors(100000L, "disjoint"), 2),
  map_10 = list(function() map_of(10L), 1e3),
  map_5000 = list(function() map_of(5000L), 5)
)
wanted <- profile %||% strsplit(argument("cases", paste(names(cases), collapse = ",")), ",", fixed = TRUE)[[1L]]
unknown <- setdiff(wanted, names(cases))
if (length(unknown)) {
  stop("No case is named ", toString(unknown), "; the cases are ", toString(names(cases)))
}

looped <- function(expr) {
  compiler::cmpfun(eval(bquote(function(k) for (i in seq_len(k)) .(expr))))
}
empty <- looped(quote(NULL))
time <- function(f, k) {
  t0 <- Sys.time()
  f(k)
  as.numeric(Sys.time() - t0, units = "secs") / k * 1e6
}

if (!is.null(profile)) {
  source(file.path("bench", "sample.R"))
  options(width = 160L)
  f <- looped(cases[[profile]][[1L]]())
  k <- cases[[profile]][[2L]]
  f(k)
  graph <- sample_run(function() f(k), as.numeric(argument("seconds", "10")), profile)
  show <- function(title, n) {
    n <- utils::head(n, 40L)
    cat("\n", title, "\n", sep = "")
    print(
      data.frame(samples = unname(n), share = round(100 * unname(n) / graph$total, 1), `function` = substr(names(n), 1L, 120L), check.names = FALSE),
      row.names = FALSE, right = FALSE
    )
  }
  show("In the function's own code", self_samples(graph))
  show("In the function and those it calls", inclusive_samples(graph))
  cat(sprintf("\n%d samples; the output of sample: %s\n", graph$total, graph$file))
  quit(save = "no")
}

out <- lapply(wanted, function(name) {
  f <- looped(cases[[name]][[1L]]())
  k <- cases[[name]][[2L]]
  time(f, k)
  invisible(gc())
  t <- replicate(rounds, time(f, k))
  none <- min(replicate(rounds, time(empty, k)))
  data.frame(case = name, us = signif(min(t) - none, 4L), median = signif(stats::median(t) - none, 4L))
})
cat("R8", as.character(utils::packageVersion("R8")), "from", dirname(find.package("R8")), "\n")
print(do.call(rbind, out), row.names = FALSE, right = FALSE)
