# free-form.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Times the paths that read the walk of `R8V2` beside the content hash:
# `r8hash()` and `r8equal()` of a struct that holds a large
# `type_semi_structured()` value, 1,000,000 maps of an integer, a double, and a
# text, the second built apart so that no item is shared; the construction of a
# `type_vec()` of 1,000,000 such maps with `unique = TRUE`, whose check keys
# each item by its digest; and, beside them, the construction of a table with a
# column of 1,000,000 integers with `unique = TRUE`, whose check reads the
# integers alone. Each measure is the median of reps repetitions. Runs against
# the installed R8: Rscript bench/free-form.R [reps]. spec:
# R8/cleanup#the-free-form-field-type

suppressPackageStartupMessages(library(R8))

args <- commandArgs(trailingOnly = TRUE)
reps <- if (length(args)) as.integer(args[[1]]) else 5L
n_items <- 1000000L
n_rows <- 1000000L

elapsed <- function(expr) {
  t0 <- proc.time()[["elapsed"]]
  force(expr)
  proc.time()[["elapsed"]] - t0
}

median_of <- function(f) {
  median(vapply(seq_len(reps), function(k) elapsed(f()), numeric(1)))
}

rows <- list()
add <- function(measure, n, seconds) {
  rows[[length(rows) + 1L]] <<- data.frame(
    measure = measure,
    n = n,
    ms = round(1e3 * seconds, 2),
    us_each = round(1e6 * seconds / n, 3)
  )
}

Doc <- new_struct("BenchDoc", fields = list(j = type_semi_structured()))
Items <- new_struct(
  "BenchItems",
  fields = list(v = type_vec(type_semi_structured(), unique = TRUE))
)
Ids <- new_table_type(
  "BenchIds",
  columns = list(id = column(type_integer(), unique = TRUE))
)

make_items <- function() {
  lapply(seq_len(n_items), function(i) {
    list(a = i, b = i + 0.5, c = as.character(i))
  })
}
items <- make_items()
a <- Doc(j = items)
b <- Doc(j = make_items())

add("r8hash() of a type_semi_structured() value", n_items, median_of(function() r8hash(a)))
add(
  "r8equal() of two equal type_semi_structured() values",
  n_items,
  median_of(function() r8equal(a, b))
)
add(
  "construct a unique type_vec() of type_semi_structured()",
  n_items,
  median_of(function() Items(v = items))
)
ids <- seq_len(n_rows)
add(
  "construct a table, a unique column of integers",
  n_rows,
  median_of(function() Ids(id = ids))
)

out <- do.call(rbind, rows)
cat(sprintf(
  "R8 %s; load average %s\n\n",
  utils::packageVersion("R8"),
  paste(system("sysctl -n vm.loadavg", intern = TRUE), collapse = " ")
))
print(out, row.names = FALSE)
