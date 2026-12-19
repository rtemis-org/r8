# summarize.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Grouped summaries, columns computed by calc(), and maps over columns in R8,
# against data.table, collapse, dplyr, base R, and DuckDB, each on one thread
# and on its default threads: the kind "summaries" of the benchmark of table
# operations, whose data and calls bench/tables/summaries.R holds. Runs each
# configuration's time pass (bench/tables/worker.R) against the library that
# holds R8 and prints the median time of each scenario and system
# (bench/tables/report.R). Run from the repository root against an installed
# release build of R8: `R_LIBS=<library> Rscript bench/summarize.R
# [rounds=10]`.
# spec: R8/raven#summaries

rounds <- sub("^rounds=", "", grep("^rounds=", commandArgs(trailingOnly = TRUE), value = TRUE))
rounds <- if (length(rounds)) rounds[[1L]] else "10"
lib <- dirname(find.package("R8"))
bench_dir <- normalizePath(file.path("bench", "tables"))
source(file.path(bench_dir, "matrix.R"))
stem <- file.path(tempfile("summarize"), "summarize")
dir.create(dirname(stem))
out <- paste0(stem, ".tables.jsonl")
for (cfg in bench_configs(kinds = "summaries")) {
  run_worker(lib, cfg, pass = "time", rounds = rounds, label = "summarize", out = out, bench_dir = bench_dir)
}
cat("R8", as.character(utils::packageVersion("R8", lib.loc = lib)), "from", lib, "\n")
system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(file.path(bench_dir, "report.R")), shQuote(stem)))
unlink(dirname(stem), recursive = TRUE)
