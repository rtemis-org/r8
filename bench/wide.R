# wide.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The time of R8's table functions on tables of many columns, which grows with
# the columns: each call runs on a table of 3 rows and 1,000, 4,000, and
# 16,000 columns of doubles, `m1`, `m2`, ..., beside an integer `id` and a text
# `g`, on one thread, and its time at each width is the median of 5 calls. The
# script prints each call's times and the ratio of each time to the time at a
# quarter of the columns, which is 4 where the time grows with the columns and
# 16 where it grows with their square, and stops with an error where a ratio at
# 16,000 columns exceeds `limit` (6). Run from the repository root against an
# installed release build of R8: `R_LIBS=<library> Rscript bench/wide.R
# [limit=6]`, or the recipe `bench-wide` of the root justfile.
# spec: R8/raven#tables-of-many-columns

limit <- sub("^limit=", "", grep("^limit=", commandArgs(trailingOnly = TRUE), value = TRUE))
limit <- if (length(limit)) as.numeric(limit[[1L]]) else 6
suppressMessages(library(R8))
options(r8.n_threads = 1L)
widths <- c(1000L, 4000L, 16000L)

wide <- function(k, prefix = "m") {
  cols <- stats::setNames(replicate(k, c(1, 2, 3), simplify = FALSE), paste0(prefix, seq_len(k)))
  do.call(Raven, c(list(id = 1:3, g = c("a", "b", "a")), cols))
}

# The declared type of a table of `k` columns of doubles beside `id`.
declared <- function(k) {
  new_table_type(
    paste0("Wide", k),
    columns = c(
      list(id = type_integer()),
      stats::setNames(replicate(k, type_double(), simplify = FALSE), paste0("m", seq_len(k)))
    )
  )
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
  `r8hash()` = function(D) r8hash(D$v),
  `r8equal()` = function(D) r8equal(D$v, D$v)
)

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
  D <- new.env()
  D$v <- wide(k)
  D$m <- paste0("m", seq_len(k))
  D$y <- wide(k, "y")[, c("id", paste0("y", seq_len(k)))]
  D$W <- declared(k)
  D$cols <- c(list(id = 1:3), stats::setNames(replicate(k, c(1, 2, 3), simplify = FALSE), D$m))
  D$w <- do.call(D$W, D$cols)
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
names(out) <- c("call", paste0("ms_", widths), paste0("ratio_", widths[-1L]))
cat("R8", as.character(utils::packageVersion("R8")), "from", dirname(find.package("R8")), "\n")
print(out, row.names = FALSE)
over <- out$call[ratio[, ncol(ratio)] > limit]
if (length(over)) {
  stop(
    "the time of these calls at ", widths[[length(widths)]], " columns exceeds ", limit,
    " times their time at ", widths[[length(widths) - 1L]], ": ",
    paste(over, collapse = ", "),
    call. = FALSE
  )
}
