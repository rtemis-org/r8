# convert.R
# ::r8 bench::
# 2026- EDG rtemis.org

# `r8convert()` through an impl of `R8::From`, whose route the core gives and
# the dispatch cache holds, beside `r8upcast()`, which the core checks at each
# call:
# - `same`: a value of the type itself;
# - `hit`: the impl of an object's class, held by the cache;
# - `first`: the same call from an empty cache, among 10 and 500 impls of
#   `From` for other types;
# - `upcast`: a value to its type's ancestor by `r8upcast()`.
# Each line gives the case, the median, and the minimum, in microseconds for
# one call. Run against an installed release build of R8, in a few seconds:
# `Rscript bench/convert.R <library of R8>`; without an argument, R's library
# path gives R8.
# `SCALE=0.01` runs every case at a hundredth of its size.
# spec: R8/class-system#resolution-and-standard-traits-in-r

at <- commandArgs(TRUE)
suppressPackageStartupMessages(
  library(R8, lib.loc = if (length(at) > 0L) at[[1L]])
)

op <- options(r8.namespace = "benchconvert")
scale <- as.numeric(Sys.getenv("SCALE", "1"))
sized <- function(n) max(2L, as.integer(n * scale))

# The time of `f()`, called `n` times, each after `before()`, whose own time is
# not counted.
report <- function(name, f, n, before = NULL, reps = 7L) {
  times <- vapply(
    seq_len(reps),
    function(r) {
      gc(FALSE)
      if (is.null(before)) {
        start <- Sys.time()
        for (i in seq_len(n)) {
          f()
        }
        return(as.numeric(Sys.time() - start, units = "secs") * 1e6 / n)
      }
      spent <- 0
      for (i in seq_len(n)) {
        before()
        start <- Sys.time()
        f()
        spent <- spent + as.numeric(Sys.time() - start, units = "secs")
      }
      spent * 1e6 / n
    },
    0
  )
  cat(sprintf("%s\t%.3f\t%.3f\n", name, stats::median(times), min(times)))
}

Base <- new_struct("Base", fields = list(a = type_double()))
Child <- new_struct("Child", fields = list(b = type_double()), extends = Base)
source <- structure(list(), class = "bench_source")
made <- Base(a = 1)
impl(
  From(host_class("bench_source")),
  target = Base,
  methods = list(from = function(x) made)
)

report("same", function() r8convert(made, Base), sized(20000))
convert <- function() r8convert(source, Base)
report("hit", convert, sized(20000))

declared <- 0L
for (impls in c(10L, 500L)) {
  while (declared < sized(impls)) {
    declared <- declared + 1L
    Other <- new_struct(
      paste0("Other", declared),
      fields = list(a = type_double())
    )
    impl(
      From(host_class("bench_source")),
      target = Other,
      methods = list(from = function(x) x)
    )
  }
  report(
    paste("first", impls),
    convert,
    sized(200),
    before = r8clear_dispatch
  )
}

child <- Child(a = 1, b = 2)
report("upcast", function() r8upcast(child, Base), sized(20000))

options(op)
