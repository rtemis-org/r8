# wide.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The time of R8's table functions on tables of many columns, which grows with
# the columns: each call runs on a table of 3 rows and 1,000, 4,000, and
# 16,000 columns of doubles, `m1`, `m2`, ..., beside an integer `id` and a text
# `g`, on one thread, and its time at each width is the median of 5 calls. The
# script prints each call's times and the ratio of each time to the time at the
# width before it, which is the ratio of the widths (4 by default) where the
# time grows with the columns and its square where it grows with their square,
# and stops with an error where a ratio at the widest width exceeds `limit` (6)
# times the ratio of the two widest widths over 4. Run from the repository root
# against an installed release build of R8: `R_LIBS=<library> Rscript
# bench/wide.R [limit=6] [widths=<w1>,<w2>,...] [calls=<pattern>]`, or the
# recipe `bench-wide` of the root justfile. `widths=` sets the widths, in
# increasing order, and `calls=` runs the calls whose names match the regular
# expression `<pattern>`: `widths=16000,64000,500000 "calls=declared type"`
# runs the two calls of a declared type at those widths; one width gives its
# times alone, without ratios or the check. The call on factors binds two tables
# whose factor columns each hold a level that the other table's lack, so that
# every column of the result takes combined levels. Each call's table is built at its
# first use, outside the timed calls.

# The value of the argument `key=` of the command line, or `default`.
argument <- function(key, default) {
  given <- grep(paste0("^", key, "="), commandArgs(trailingOnly = TRUE), value = TRUE)
  if (length(given)) sub(paste0("^", key, "="), "", given[[1L]]) else default
}
limit <- as.numeric(argument("limit", "6"))
widths <- as.integer(strsplit(argument("widths", "1000,4000,16000"), ",", fixed = TRUE)[[1L]])
stopifnot(length(widths) >= 1L, !anyNA(widths), !is.unsorted(widths, strictly = TRUE))
suppressMessages(library(R8))
options(r8.n_threads = 1L)

wide <- function(k, prefix = "m") {
  cols <- stats::setNames(replicate(k, c(1, 2, 3), simplify = FALSE), paste0(prefix, seq_len(k)))
  do.call(Raven, c(list(id = 1:3, g = c("a", "b", "a")), cols))
}

# The declared type `name` of a table of `k` columns of the type `of`, `m1`,
# `m2`, ..., beside `id`.
declared <- function(k, name = "Wide", of = type_double()) {
  new_table_type(
    paste0(name, k),
    columns = c(
      list(id = type_integer()),
      stats::setNames(replicate(k, of, simplify = FALSE), paste0("m", seq_len(k)))
    )
  )
}

# A value of the declared type `type` whose `k` columns beside `id` are `x`.
filled <- function(type, k, x) {
  cols <- stats::setNames(replicate(k, x, simplify = FALSE), paste0("m", seq_len(k)))
  do.call(type, c(list(id = 1:3), cols))
}

calls <- list(
  `r8select() of every column` = function(D) r8select(D$v, names(D$v)),
  `r8select() of each()` = function(D) r8select(D$v, each(starts_with = "m")),
  `r8drop() of one column` = function(D) r8drop(D$v, "m1"),
  `r8set() of one column` = function(D) r8set(D$v, list(z = calc(m1 + 1))),
  `r8filter()` = function(D) r8filter(D$v, rule(m1 > 1)),
  `r8summarize() of each()` = function(D) r8summarize(D$v, calcs(mean(each(starts_with = "m")))),
  `r8map() of each() by a key` = function(D) r8map(D$v, calc(mean(each(starts_with = "m"))), by = "g"),
  `r8join() of two wide tables` = function(D) r8join(D$v, D$y, by = "id", verbosity = 0L),
  `r8unpivot() of every column` = function(D) r8unpivot(D$v, D$m, verbosity = 0L),
  `r8unpivot() of two columns` = function(D) r8unpivot(D$v, c("m1", "m2"), verbosity = 0L),
  `r8dry_run() of r8drop()` = function(D) r8dry_run(r8drop(D$v, "m1")),
  `r8dry_run() of r8unpivot()` = function(D) r8dry_run(r8unpivot(D$v, D$m, verbosity = 0L)),
  `A value of a declared type` = function(D) do.call(D$W, D$cols),
  `rbind() of a declared type` = function(D) rbind(D$w, D$w),
  `rbind() of factors whose levels differ` = function(D) rbind(D$f, D$h),
  `r8hash()` = function(D) r8hash(D$v),
  `r8equal()` = function(D) r8equal(D$v, D$v)
)
calls <- calls[grepl(argument("calls", ""), names(calls))]
stopifnot(length(calls) > 0L)

time_of <- function(f) {
  f()
  t <- vapply(1:5, function(i) {
    t0 <- bench::hires_time()
    f()
    bench::hires_time() - t0
  }, 0)
  stats::median(t)
}

ms <- matrix(NA_real_, length(calls), length(widths), dimnames = list(names(calls), widths))
for (j in seq_along(widths)) {
  k <- widths[[j]]
  # Each object is made at its first use: the first, untimed call of
  # `time_of()`.
  D <- new.env()
  delayedAssign("v", wide(k), assign.env = D)
  delayedAssign("m", paste0("m", seq_len(k)), assign.env = D)
  delayedAssign("y", wide(k, "y")[, c("id", paste0("y", seq_len(k)))], assign.env = D)
  delayedAssign("W", declared(k), assign.env = D)
  delayedAssign(
    "cols",
    c(list(id = 1:3), stats::setNames(replicate(k, c(1, 2, 3), simplify = FALSE), D$m)),
    assign.env = D
  )
  delayedAssign("w", do.call(D$W, D$cols), assign.env = D)
  delayedAssign("Fs", declared(k, "Factors", type_factor_open()), assign.env = D)
  delayedAssign("f", filled(D$Fs, k, factor(c("a", "b", "a"))), assign.env = D)
  delayedAssign("h", filled(D$Fs, k, factor(c("a", "c", "c"))), assign.env = D)
  for (n in names(calls)) {
    ms[n, j] <- suppressMessages(time_of(function() calls[[n]](D))) * 1e3
  }
}
ratio <- ms[, -1L, drop = FALSE] / ms[, -ncol(ms), drop = FALSE]
out <- data.frame(
  call = rownames(ms),
  round(ms, 2),
  round(ratio, 1),
  check.names = FALSE
)
names(out) <- c("call", paste0("ms_", widths), paste0("ratio_", widths[-1L], recycle0 = TRUE))
cat("R8", as.character(utils::packageVersion("R8")), "from", dirname(find.package("R8")), "\n")
print(out, row.names = FALSE)
if (length(widths) < 2L) {
  quit(save = "no")
}
# The ratio allowed at the widest width: `limit` for a width 4 times the one
# before it, and in proportion for another.
allowed <- limit * widths[[length(widths)]] / widths[[length(widths) - 1L]] / 4
over <- out$call[ratio[, ncol(ratio)] > allowed]
if (length(over)) {
  stop(
    "the time of these calls at ", widths[[length(widths)]], " columns exceeds ",
    signif(allowed, 3), " times their time at ", widths[[length(widths) - 1L]], ": ",
    paste(over, collapse = ", "),
    call. = FALSE
  )
}
