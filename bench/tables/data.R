# data.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The data of the benchmark of table operations. `table_frame()` gives a data
# frame of `n` rows and `width` columns whose kinds cycle through double,
# character, integer, logical, and factor: d1, s1, i1, l1, f1, d2, s2, ...,
# so the 2 columns are d1 and s1, and the 50 columns hold ten of each kind.
# Doubles are standard normal; characters are drawn from 10,000 strings of 8
# random lowercase letters; integers from 1 to 1,000; logicals are TRUE or
# FALSE with equal probability; factors have 20 levels. With `missing`, 5% of
# the cells of each column, drawn at random, are missing. `altrep_columns()`
# gives the columns of the ALTREP rows: `id`, the compact sequence `1:n`;
# `label`, `as.character(id)`, a deferred string conversion; and `x`,
# standard normal; or the same values in ordinary vectors.
# spec: R8/raven#table-benchmarks

KINDS <- c("d", "s", "i", "l", "f")

table_frame <- function(n, width, missing = FALSE, seed = 2026L) {
  set.seed(seed)
  pool <- vapply(
    seq_len(1e4),
    function(i) paste(sample(letters, 8L, TRUE), collapse = ""),
    ""
  )
  levels <- sprintf("level%02d", 1:20)
  cols <- vector("list", width)
  for (j in seq_len(width)) {
    kind <- KINDS[[(j - 1L) %% 5L + 1L]]
    x <- switch(
      kind,
      d = stats::rnorm(n),
      s = pool[sample.int(length(pool), n, TRUE)],
      i = sample.int(1000L, n, TRUE),
      l = sample(c(TRUE, FALSE), n, TRUE),
      f = structure(
        sample.int(length(levels), n, TRUE),
        levels = levels,
        class = "factor"
      )
    )
    if (missing) {
      x[sample.int(n, n %/% 20L)] <- NA
    }
    cols[[j]] <- x
  }
  names(cols) <- column_names(width)
  structure(cols, class = "data.frame", row.names = .set_row_names(n))
}

column_names <- function(width) {
  paste0(rep_len(KINDS, width), (seq_len(width) - 1L) %/% 5L + 1L)
}

# A data.table over the columns of a data frame, without a copy of them.
shared_data_table <- function(d) {
  dt <- as.list(d)
  data.table::setDT(dt)
  dt
}

altrep_columns <- function(n, altrep = TRUE, seed = 2026L) {
  set.seed(seed)
  x <- stats::rnorm(n)
  id <- seq_len(n)
  label <- as.character(id)
  if (!altrep) {
    id <- id + 0L
    label <- paste0(label)
  }
  list(id = id, label = label, x = x)
}
