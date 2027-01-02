# owned-tables.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The part of R in the benchmark of the table that the core owns
# (bench/owned-tables.sh). Arguments: a directory, the rows, the columns,
# whether 5% of the cells are missing (0 or 1), the rounds, and the texts,
# "repeated" as data.R draws them or "distinct" in every row. For the data of
# tables/data.R and the scenarios of tables/scenarios.R that
# bench/owned-tables/src/main.rs runs, writes into the directory the inputs as
# `.r8d` files and `hashes.tsv`: a line for the table `x` and for each scenario,
# with the content hash of its value in R and, for a filter, the bound of its
# rule, or, for the write of a cell, its value. Then times R8 in R, one call of
# each scenario in a round after an untimed `gc()`, and prints each scenario
# and its milliseconds, separated by tabs.

args <- commandArgs(trailingOnly = TRUE)
dir <- args[[1L]]
rows <- as.numeric(args[[2L]])
width <- as.integer(args[[3L]])
missing <- identical(args[[4L]], "1")
rounds <- as.integer(args[[5L]])
distinct <- identical(args[[6L]], "distinct")

suppressPackageStartupMessages(library(R8))
# The data and the scenarios of the benchmark in R, of which R8 alone runs here.
shared <- file.path("bench", "tables")
source(file.path(shared, "data.R"))
source(file.path(shared, "scenarios.R"))
shared_data_table <- function(d) NULL # An input of data.table alone.

SCENARIOS <- c(
  "filter_rule_01", "filter_rule_50", "filter_rule_99", "filter_index",
  "select_columns", "sort_number_1", "sort_text_1", "sort_number_3",
  "sort_text_3", "bind_2", "bind_100", "calc_element", "summarize_grouped",
  "calc_grouped", "write_column", "write_column_rule", "write_cells", "rename",
  "filter_text", "read_file"
)
FILTER_TEXT <- scenario(
  "filter_text",
  "filter",
  "The rows whose s1 is the first text of s1",
  setup = function(D, S) {
    q <- D$d$s1[!is.na(D$d$s1)][[1L]]
    S$rule <- eval(bquote(rule((s1 == .(q)) %??% FALSE)))
  },
  systems = list(R8 = sys(function(D, S) r8filter(D$v, S$rule)))
)
READ_FILE <- scenario(
  "read_file",
  "read",
  "The table read from its .r8d file",
  systems = list(R8 = sys(function(D, S) r8read(D$file, verbosity = 0L)))
)
CALC_GROUPED <- scenario(
  "calc_grouped",
  "compute",
  "A column less its mean by s1, d1 - mean(d1)",
  systems = list(
    R8 = sys(function(D, S) {
      r8set(D$v, calcs(z = d1 - mean(d1, na.rm = TRUE)), by = "s1")
    })
  )
)

D <- new.env()
D$file <- file.path(dir, "x.r8d")
D$d <- table_frame(rows, width, missing)
if (distinct) {
  # 8 characters, as the texts of data.R, in random order.
  for (s in grep("^s", names(D$d), value = TRUE)) {
    texts <- sprintf("t%07d", sample.int(rows))
    texts[is.na(D$d[[s]])] <- NA
    D$d[[s]] <- texts
  }
}
D$v <- r8to_raven(D$d)
all <- table_kind(list(kind = "table", rows = rows, columns = width, missing = missing))
# A table of one column holds doubles alone, without the texts `s1`.
of_texts <- if (width < 2L) {
  c("sort_text_1", "summarize_grouped", "calc_grouped", "filter_text")
}
all <- Filter(
  function(s) s$id %in% setdiff(SCENARIOS, of_texts),
  c(all, list(CALC_GROUPED, FILTER_TEXT, READ_FILE))
)
runs <- lapply(all, function(s) {
  S <- new.env()
  # The copy of the data.table that a write of a cell takes is no input of R8.
  if (identical(s$id, "write_cells")) {
    set.seed(10L)
    S$z1 <- stats::runif(1L)
  } else if (!is.null(s$setup)) {
    s$setup(D, S)
  }
  list(id = s$id, S = S, run = s$systems$R8$run)
})
names(runs) <- vapply(runs, `[[`, "", "id")

save <- function(x, file) r8write(x, file.path(dir, file), overwrite = TRUE, verbosity = 0L)
save(D$v, "x.r8d")
save(Raven(z = runs$write_column$S$z), "z.r8d")
save(runs$write_column_rule$S$v, "ruled.r8d")
save(Raven(p = runs$filter_index$S$p), "rows.r8d")

line <- function(id, x, value = NULL) {
  paste(c(id, r8hash(x), if (!is.null(value)) sprintf("%.17g", value)), collapse = "\t")
}
hashes <- vapply(runs, function(r) line(r$id, r$run(D, r$S), r$S$q %||% r$S$z1), "")
writeLines(c(line("x", D$v), hashes), file.path(dir, "hashes.tsv"))

ms <- matrix(0, rounds, length(runs), dimnames = list(NULL, names(runs)))
for (i in seq_len(rounds)) {
  for (r in runs) {
    invisible(gc())
    start <- bench::hires_time()
    y <- r$run(D, r$S)
    ms[i, r$id] <- (bench::hires_time() - start) * 1e3
    rm(y)
  }
}
for (id in if (rounds > 0L) names(runs)) {
  cat(id, sprintf("%.6f", ms[, id]), sep = "\t")
  cat("\n")
}
