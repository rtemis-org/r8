# exports.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The time of a call of `r8select()` of a table of `rows` rows and 4 columns, two
# columns selected, in the forms that an export of R8 can take: R8's generic
# `r8select()`, which dispatches on `x` and `columns`; its method for names,
# R8's typed function `select_names()`, whose body is in Rust; the selection's
# body in R without checks; a typed function (`new_function()`) of that body in
# R, whose parameters `x` and
# `columns` carry types, `x` as `host_class("r8_table")` and, where the build
# has the trait, as `type_dyn(Table)`, and `columns` as distinct strings that
# name columns of `x` (`columns_of`) where the build has it; the same typed
# function with its body in Rust, which
# R8's routine `native` calls, where the installed build has a routine
# `r8_bench_select_body()` that registers a compiled body of the selection under
# the function's key; and the binding's routine alone, through `.Call()`. Each row is the minimum of `rounds` rounds of a byte-compiled loop,
# all in one process.
# Usage: Rscript bench/exports.R lib [rounds] [rows], with the release build of R8
# installed in the library `lib`; `rows`, 10 by default, the rows of the table.
# spec: R8/class-system#typed-functions

arg <- commandArgs(trailingOnly = TRUE)
if (length(arg) == 0L) {
  stop("Usage: Rscript bench/exports.R lib [rounds]")
}
.libPaths(c(arg[[1L]], .libPaths()))
rounds <- if (length(arg) > 1L) as.integer(arg[[2L]]) else 11L
n_rows <- if (length(arg) > 2L) as.integer(arg[[3L]]) else 10L
suppressPackageStartupMessages(library(R8))
options(r8.namespace = "benchexports")
cf <- compiler::cmpfun
ns <- asNamespace("R8")

r <- Raven(
  a = as.double(seq_len(n_rows)),
  b = seq_len(n_rows),
  c = rep_len(letters, n_rows),
  d = rep_len(c(TRUE, FALSE), n_rows)
)
cols <- c("a", "c")

# The selection of columns by name after its checks, in R8's namespace, as R8's
# functions are.
body <- quote({
  res <- table_result(r8_table_get(x, NULL, columns, 1L, c(NA, "columns")), x)
  if (dry_running()) {
    dry_run_table(res, names(res), nrow(x))
  }
  res
})
plain <- cf(as.function(c(alist(x = , columns = ), body), envir = ns))
typed_r <- cf(new_function(
  "select_r",
  as.function(
    c(alist(x = arg(host_class("r8_table")), columns = arg(type_vec(type_character()))), body),
    envir = ns
  )
))
direct <- cf(as.function(
  c(
    alist(x = , columns = ),
    quote(.Call(wrap__r8_table_get, x, NULL, columns, 1L, c(NA, "columns")))
  ),
  envir = ns
))
rows <- list(
  list("R8's generic r8select()", cf(r8select)),
  list("its method for names, select_names()", cf(ns[["select_names"]])),
  list("the body without checks", plain),
  list("a typed function, its body in R", typed_r)
)
# `x` of the trait that every table type implements, where the build has it.
if (exists("Table", envir = ns)) {
  typed_table <- cf(new_function(
    "select_table",
    as.function(
      c(alist(x = arg(type_dyn(Table)), columns = arg(type_vec(type_character()))), body),
      envir = ns
    )
  ))
  rows <- c(rows, list(list("the same, `x` of type_dyn(Table)", typed_table)))
}
# `columns` that names columns of `x`, each once, where the build has
# `columns_of`.
if ("columns_of" %in% names(formals(R8::arg))) {
  typed_columns <- cf(new_function(
    "select_columns",
    as.function(
      c(
        alist(
          x = arg(type_dyn(Table)),
          columns = arg(type_vec(type_character(), unique = TRUE), columns_of = "x")
        ),
        body
      ),
      envir = ns
    )
  ))
  rows <- c(
    rows,
    list(list("the same, `columns` unique and of columns_of", typed_columns))
  )
}
if (exists("wrap__r8_bench_select_body", envir = ns)) {
  declared <- new_function(
    "select_rust",
    function(x = arg(host_class("r8_table")), columns = arg(type_vec(type_character()))) NULL
  )
  .Call(ns[["wrap__r8_bench_select_body"]], "benchexports::select_rust")
  # The closure that new_function() writes for a body in Rust, from the
  # installed R8's own writer.
  fn <- function(x = arg(host_class("r8_table")), columns = arg(type_vec(type_character()))) {
    rust()
  }
  typed_rust <- cf(ns[["make_function"]](
    "benchexports::select_rust",
    fn,
    ns[["stored_defaults"]](ns[["function_params"]](fn)),
    list(),
    rust = TRUE
  ))
  stopifnot(identical(as.list(typed_rust(r, cols)), as.list(r8select(r, cols))))
  rows <- c(rows, list(list("a typed function, its body in Rust", typed_rust)))
}
rows <- c(rows, list(list("the binding's routine alone, through .Call()", direct)))
stopifnot(identical(as.list(typed_r(r, cols)), as.list(r8select(r, cols))))

loop <- cf(function(f, x, columns, k) {
  for (i in seq_len(k)) {
    f(x, columns)
  }
})
time <- function(expr, k) {
  t0 <- Sys.time()
  expr
  as.numeric(Sys.time() - t0, units = "secs") / k * 1e9
}
k <- 2e4
for (row in rows) {
  time(loop(row[[2L]], r, cols, k), k)
}
m <- replicate(rounds, vapply(rows, function(row) time(loop(row[[2L]], r, cols, k), k), 0))
best <- apply(m, 1L, min)
print(
  data.frame(
    form = vapply(rows, `[[`, "", 1L),
    call_ns = round(best),
    beyond_routine_ns = round(best - best[[length(best)]])
  ),
  row.names = FALSE
)
