# dispatch.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Dispatch of generics, whose impls R's environments hold by method and by the
# key of each argument at one generation of the declarations (`open_caches()`
# in `r/R/traits.R`):
# - `hit`: a call whose impl the cache holds, for one to three dispatched
#   arguments that are an R8 value, a double, a data.frame, or an object of a
#   tibble's classes, and `direct`, the impl called without dispatch;
# - `typed`: such a call of a generic with a typed parameter;
# - `columns`: a call on each column of a list, 10 to 5,000 columns of 1 to 100
#   classes, from an empty cache; 500,000 columns are 100 times the last;
# - `first` and `next`: a first call, and a call of an impl that continues with
#   `r8next_impl()`, among 10 to 5,000 impls of the generic;
# - `declare`: 1,000 declarations of an impl, a type, or a typed function, each
#   followed by a call of its own method (`own`), or by a call of each of ten
#   other methods (`warm`), beside the same calls without a declaration
#   (`calls`) and the declarations without a call (`alone`);
# - `load`: r8pkgR loaded again, whose registration copies R's tables, and
#   `restore`: two nested saves and restores of the registry.
# Each line gives the case, the median, and the minimum, in microseconds for
# one call, column, declaration, or load. Run against installed release builds
# of R8 and r8pkgR, in about a minute:
# `R_LIBS=<library of R8>:<library of r8pkgR> Rscript bench/dispatch.R`.
# `SCALE=0.01` runs every case at a hundredth of its size.
# spec: R8/class-system#multiple-dispatch

suppressPackageStartupMessages(library(R8))

op <- options(r8.namespace = "benchdispatch")
scale <- as.numeric(Sys.getenv("SCALE", "1"))
sized <- function(n) max(2L, as.integer(n * scale))

# The time of `f()`, which does `n` units of work, after `before()`.
report <- function(name, f, n, reps = 7L, before = function() NULL) {
  times <- vapply(
    seq_len(reps),
    function(i) {
      before()
      gc(FALSE)
      start <- Sys.time()
      f()
      as.numeric(Sys.time() - start, units = "secs") * 1e6 / n
    },
    0
  )
  cat(sprintf("%s\t%.3f\t%.3f\n", name, stats::median(times), min(times)))
}

# %% Hits ----
Base <- new_struct("Base", fields = list(a = type_double()))
Child <- new_struct("Child", fields = list(b = type_double()), extends = Base)
frame <- data.frame(a = 1)
values <- list(
  value = Child(a = 1, b = 2),
  double = 1,
  data.frame = frame,
  tibble = structure(frame, class = c("tbl_df", "tbl", "data.frame"))
)
targets <- list(Base, type_vec(type_double()), host_class("data.frame"))
one <- generic("one", params(x))
two <- generic("two", params(x, y), dispatch = c("x", "y"))
three <- generic("three", params(x, y, z), dispatch = c("x", "y", "z"))
for (t in targets) {
  implement(one, t) <- function(x) 1
  implement(two, t, t) <- function(x, y) 1
  implement(three, t, t, t) <- function(x, y, z) 1
}
n <- sized(50000)
for (v in names(values)) {
  x <- values[[v]]
  report(
    paste0("hit 1 ", v),
    function() {
      for (i in seq_len(n)) {
        one(x)
      }
    },
    n
  )
  report(
    paste0("hit 2 ", v),
    function() {
      for (i in seq_len(n)) {
        two(x, x)
      }
    },
    n
  )
  report(
    paste0("hit 3 ", v),
    function() {
      for (i in seq_len(n)) {
        three(x, x, x)
      }
    },
    n
  )
}
direct <- r8method(one, Base)
x <- values[["value"]]
report(
  "direct 1 value",
  function() {
    for (i in seq_len(n)) {
      direct(x)
    }
  },
  n
)
typed <- generic("typed", params(x, by = arg(type_double())))
implement(typed, Base) <- function(x, by) 1
report(
  "typed 1 value",
  function() {
    for (i in seq_len(n)) {
      typed(x, 2)
    }
  },
  n
)

# %% Columns ----
label <- generic("label", params(x))
classes <- paste0("column", seq_len(100L))
for (class in classes) {
  implement(label, host_class(class)) <- function(x) 1
}
for (k in c(1L, 10L, 100L)) {
  for (m in c(10L, 500L, 5000L)) {
    columns <- lapply(seq_len(m), function(i) {
      structure(1, class = classes[[(i - 1L) %% k + 1L]])
    })
    report(
      sprintf("columns %d classes %d", m, k),
      function() {
        for (x in columns) {
          label(x)
        }
      },
      m,
      before = r8clear_dispatch
    )
  }
}

# %% First calls and continuations ----
for (m in c(10, 1000, 5000)) {
  size <- sized(m)
  many <- generic(paste0("many", m), params(x))
  implement(many, Base) <- function(x) 1
  implement(many, Child) <- function(x) r8next_impl()
  start <- Sys.time()
  for (i in seq_len(size)) {
    implement(many, host_class(paste0("other", i))) <- function(x) 1
  }
  each <- as.numeric(Sys.time() - start, units = "secs") * 1e6 / size
  cat(sprintf("declared among %d\t%.3f\t%.3f\n", size, each, each))
  own <- Base(a = 1)
  child <- values[["value"]]
  calls <- sized(200)
  report(
    sprintf("first among %d", size),
    function() {
      for (i in seq_len(calls)) {
        r8clear_dispatch()
        many(own)
      }
    },
    calls
  )
  report(
    sprintf("next among %d", size),
    function() {
      for (i in seq_len(calls)) {
        many(child)
      }
    },
    calls
  )
}

# %% Declarations beside calls ----
warm <- lapply(1:10, function(i) {
  f <- generic(paste0("warm", i), params(x))
  implement(f, Base) <- function(x) 1
  f
})
call_warm <- function() {
  for (f in warm) {
    f(x)
  }
}
# Each repetition declares under names of its own.
run <- 0L
declare <- list(
  impl = function(i) {
    implement(one, host_class(paste0("impl", run, "_", i))) <- function(x) 1
  },
  type = function(i) {
    new_struct(paste0("T", run, "x", i), fields = list(a = type_double()))
  },
  "function" = function(i) {
    new_function(paste0("f", run, "x", i), function(a = arg(type_double())) a)
  }
)
m <- sized(1000)
next_run <- function() run <<- run + 1L
report(
  "declare calls",
  function() {
    for (i in seq_len(m)) {
      call_warm()
    }
  },
  m
)
for (kind in names(declare)) {
  d <- declare[[kind]]
  after <- list(
    alone = function() NULL,
    own = function() one(x),
    warm = call_warm
  )
  for (what in names(after)) {
    a <- after[[what]]
    report(
      sprintf("declare %s %s", kind, what),
      function() {
        for (i in seq_len(m)) {
          d(i)
          a()
        }
      },
      m,
      reps = 1L,
      before = next_run
    )
  }
}

# %% Loads and restores ----
report(
  "restore nested",
  function() {
    outer <- R8:::r8_registry_save()
    declare[["impl"]](1L)
    inner <- R8:::r8_registry_save()
    declare[["impl"]](2L)
    R8:::r8_registry_restore(inner)
    R8:::r8_registry_restore(outer)
  },
  1,
  before = next_run
)
if (requireNamespace("r8pkgR", quietly = TRUE)) {
  report(
    "load r8pkgR",
    function() loadNamespace("r8pkgR"),
    1,
    before = function() unloadNamespace("r8pkgR")
  )
}
options(op)
