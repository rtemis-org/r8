# run.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Runs the benchmark of files against one library: each table of `data`
# (doubles, rounded, mixed, typed) in its own `Rscript --vanilla` of
# worker.R, and writes <out>.files.jsonl and <out>.files.meta.json, then prints
# the table of report.R. Arguments are `key=value` pairs: `library`, `out`,
# `label`, `data` (comma-separated), `rows` (10000), `columns` (3000), `rounds`
# (10), and `gzip_rounds` (3). The argument `quick` runs the tier `quick`: 3
# rounds, and 1 of gzip. The tables:
# - doubles: random normal doubles;
# - rounded: the same, rounded to 2 decimals;
# - mixed: the 8 column kinds in turn (integer, double, text of 100 distinct
#   values, logical, factor of 5 levels, Date, POSIXct in UTC, civil
#   date-time), 1 cell in 100 missing;
# - typed: the mixed table with a stored type for each column and a unit for
#   each column of numbers.
# bench.sh runs this script from the repository root. spec: R8/r8d#benchmark

ARGS <- local({
  a <- commandArgs(trailingOnly = TRUE)
  kv <- strsplit(a, "=", fixed = TRUE)
  stats::setNames(
    lapply(kv, function(x) paste(x[-1L], collapse = "=")),
    vapply(kv, `[[`, "", 1L)
  )
})
arg <- function(name, default = NULL) {
  v <- ARGS[[name]]
  if (is.null(v) || !nzchar(v)) default else v
}

lib <- normalizePath(arg("library"))
stem <- arg("out")
label <- arg("label", basename(stem))
quick <- "quick" %in% names(ARGS)
out <- paste0(stem, ".files.jsonl")
dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
if (file.exists(out)) {
  file.remove(out)
}
data <- strsplit(arg("data", "doubles,rounded,mixed,typed"), ",", fixed = TRUE)[[1L]]
rows <- arg("rows", "10000")
columns <- arg("columns", "3000")
rounds <- arg("rounds", if (quick) "3" else "10")
gzip_rounds <- arg("gzip_rounds", if (quick) "1" else "3")

started <- Sys.time()
for (d in data) {
  status <- system2(
    file.path(R.home("bin"), "Rscript"),
    c(
      "--vanilla",
      "bench/files/worker.R",
      paste0("library=", lib),
      paste0("data=", d),
      paste0("rows=", rows),
      paste0("columns=", columns),
      paste0("rounds=", rounds),
      paste0("gzip_rounds=", gzip_rounds),
      paste0("out=", out),
      paste0("label=", label)
    ),
    # macOS returns the blocks that a run frees, so that the memory of the
    # process at a run's start excludes the blocks of earlier runs.
    env = "MallocLargeCache=0"
  )
  if (!identical(status, 0L)) {
    stop("the worker of `", d, "` ended with status ", status)
  }
}
build <- file.path(lib, "r8-build.json")
meta <- list(
  label = label,
  tier = if (quick) "quick" else "full",
  started = format(started, "%Y-%m-%dT%H:%M:%S%z"),
  ended = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
  rows = as.integer(rows),
  columns = as.integer(columns),
  rounds = as.integer(rounds),
  gzip_rounds = as.integer(gzip_rounds),
  r = R.version.string,
  platform = R.version[["platform"]],
  cpu = tryCatch(
    system("sysctl -n machdep.cpu.brand_string", intern = TRUE),
    error = function(e) NA_character_,
    warning = function(w) NA_character_
  ),
  build = if (file.exists(build)) jsonlite::fromJSON(build) else NULL,
  packages = list(
    R8 = as.character(utils::packageVersion("R8", lib.loc = lib)),
    R8.io = as.character(utils::packageVersion("R8.io", lib.loc = lib))
  )
)
writeLines(
  jsonlite::toJSON(meta, auto_unbox = TRUE, pretty = TRUE, na = "null"),
  paste0(stem, ".files.meta.json")
)
message("results: ", out)
