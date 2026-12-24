# owned-chain.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Writes the tables of the chain of bench/owned-tables/src/bin/chain.rs into a
# directory: `x.r8d`, of an identifier of which 2% of the rows repeat another
# row's, a category of 100 texts, and a double; `y.r8d`, each identifier once
# with a double; and `batch.r8d`, a second batch in the columns of their join, a
# quarter of the rows of `x`. A text has 4 to 28 characters.
# Usage: Rscript bench/owned-chain.R <directory> <rows>

library(R8)
args <- commandArgs(TRUE)
dir <- args[[1L]]
rows <- as.integer(args[[2L]])
set.seed(2026L)

#' `n` distinct texts, each a number and a tail of 0 to 20 letters.
texts <- function(n, start) {
  tail <- strrep("abcd", sample.int(6L, n, replace = TRUE) - 1L)
  paste0(start, sprintf("%07d", sample.int(n)), tail)
}
ids <- texts(rows, "p")
groups <- texts(100L, "g")
id <- ids
again <- sample.int(rows, rows %/% 50L)
id[again] <- ids[sample.int(rows, length(again))]
n <- rows %/% 4L
group <- function(n) groups[sample.int(100L, n, replace = TRUE)]
tables <- list(
  x = Raven(id = id, group = group(rows), v = runif(rows)),
  y = Raven(id = sample(ids), w = runif(rows)),
  batch = Raven(id = texts(n, "q"), group = group(n), v = runif(n), w = runif(n))
)
for (name in names(tables)) {
  r8write(tables[[name]], file.path(dir, paste0(name, ".r8d")), verbosity = 0L)
}
