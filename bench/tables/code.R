# code.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Adds `code` to <stem>.tables.meta.json: for each scenario of the benchmark
# of table operations, its family, its label, the code of its setup, and the
# code that each system runs, as R prints the bodies of the functions in
# scenarios.R, summaries.R, joins.R, and reshape.R. `D$v` is the raven, `D$d`
# the data frame, `D$dt` the data.table, `D$con` the DuckDB connection, and
# `D$spread` and `D$spread_rust` the typed function `spread()` with its body
# in R and in Rust; `S` holds what the setup and `before` build. A scenario of
# more than one configuration, such as `summary_by_key` of the summaries and
# of the sweep, takes the code of the last configuration that lists it.
# bench.sh runs it after run.R. Usage, from the repository root:
# Rscript --vanilla bench/tables/code.R <stem>.
# spec: R8/raven#table-benchmarks

stem <- commandArgs(trailingOnly = TRUE)[[1L]]
bench_dir <- file.path("bench", "tables")
for (f in c("data.R", "scenarios.R", "summaries.R", "joins.R", "reshape.R")) source(file.path(bench_dir, f))

text_of <- function(f) {
  if (is.null(f)) return(NULL)
  b <- body(f)
  lines <- if (is.call(b) && identical(b[[1L]], as.name("{"))) {
    unlist(lapply(as.list(b)[-1L], function(e) deparse(e, width.cutoff = 80L)))
  } else {
    deparse(b, width.cutoff = 80L)
  }
  paste(lines, collapse = "\n")
}

configs <- list(
  list(kind = "table", rows = 1e6, columns = 50L, missing = FALSE),
  list(kind = "altrep", rows = 1e6, columns = 3L, missing = FALSE),
  list(kind = "sweep", rows = 1e6, groups = 5, key = "integer"),
  list(kind = "summary", rows = 1e6, groups = 1e3, key = "integer"),
  list(kind = "map", rows = 1e6, columns = 3L, groups = 1e3, key = "integer"),
  list(kind = "summary_missing", rows = 1e6, groups = 1e3),
  list(kind = "summary_rows", rows = 1e6, groups = 1e3),
  list(kind = "tuner", rows = 200, groups = 20),
  list(kind = "join", rows = 1e6, key = "match100"),
  list(kind = "join", rows = 1e6, key = "asof"),
  list(kind = "join", rows = 1e6, key = "overlap"),
  list(kind = "reshape", rows = 1e6, key = "doubles3"),
  list(kind = "reshape", rows = 1e6, key = "missing"),
  list(kind = "reshape", rows = 1e6, key = "groups")
)
code <- list()
for (cfg in configs) {
  for (sc in table_scenarios(cfg)) {
    code[[sc$id]] <- list(
      family = sc$family,
      label = sc$label,
      setup = text_of(sc$setup),
      systems = lapply(sc$systems, function(s) {
        list(run = text_of(s$run), before = text_of(s$before), after = text_of(s$after))
      })
    )
  }
}
path <- paste0(stem, ".tables.meta.json")
meta <- jsonlite::fromJSON(path, simplifyVector = FALSE)
meta$code <- code
writeLines(jsonlite::toJSON(meta, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null"), path)
message("code: ", path)
