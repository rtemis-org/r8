# run.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Runs the benchmark of table operations against one library: for each
# configuration of the data, a time pass and a memory pass of worker.R, each in
# a fresh `Rscript --vanilla`, and writes <out>.tables.jsonl and
# <out>.tables.meta.json. Arguments are `key=value` pairs: `library`, `out`,
# `label`, and, each comma-separated, `sizes` (1e4,1e6), `columns` (2,50),
# `missing` (0,1), `threads` (1,default), `kinds` (table, small, wide, altrep,
# summaries, maps, joins, reshape), `shapes` (the shapes of joins, all of
# `JOIN_SHAPES` and `ORDERED_JOIN_SHAPES` in matrix.R), and `string_writes`
# (api,direct: the forms of R8's setting in which R8 runs on the data with
# texts, each a run of its own in the same process as the other systems,
# `with_string_writes()` in matrix.R); `rounds` (10) and `memory_rounds` (3).
# "small" is the call on a table of 10 rows, 10,000 calls of R8 a run, at each
# width and thread setting, without missing cells. "wide" is the write of a
# column of a table of 10 rows and 5,000 columns. "altrep" runs the scenarios
# of the ALTREP inputs on ALTREP vectors and on ordinary vectors of the same
# values. "summaries" runs the grid of bench/summarize.R (summaries.R) at 10^6
# rows, and at 10^7 where `sizes` names it. "maps" runs the maps of each value
# column by a key at 10^6 rows, and the sweep, the summary and the map of the
# mean by a key of 5 groups from 10 to 10^6 rows, and 10^7 where `sizes` names
# it. "joins" runs the joins of joins.R, of each shape at each size, and the
# call on a table of 10 rows. "reshape" runs the long forms of reshape.R, of
# each shape at each size, and the call on a table of 10 rows. The argument
# `peers` runs the tier `peers` of matrix.R (`peers_configs()`), followed, where
# `kinds` is given, by the configurations of those kinds of the matrix at
# `sizes` (1e6), `threads`, and `string_writes` (api). The argument `quick` runs
# the tier `quick` of matrix.R (`quick_configs()`) in place of the matrix. Base
# R, dplyr, tidyr, and collapse run in the processes of one thread alone: their
# code runs on one thread in both settings (collapse's default `nthreads` is 1).
# bench.sh runs this script from the repository root.
# spec: R8/raven#table-benchmarks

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
list_arg <- function(name, default) strsplit(arg(name, default), ",", fixed = TRUE)[[1L]]

lib <- normalizePath(arg("library"))
stem <- arg("out")
label <- arg("label", basename(stem))
bench_dir <- normalizePath(file.path("bench", "tables"))
out <- paste0(stem, ".tables.jsonl")
dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
if (file.exists(out)) file.remove(out)

source(file.path(bench_dir, "matrix.R"))
quick <- "quick" %in% names(ARGS)
peers <- "peers" %in% names(ARGS)
configs <- if (quick) {
  quick_configs()
} else if (peers) {
  c(
    peers_configs(),
    if (!is.null(arg("kinds"))) {
      bench_configs(
        sizes = as.numeric(list_arg("sizes", "1e6")),
        threads = list_arg("threads", "1,default"),
        kinds = list_arg("kinds", ""),
        shapes = list_arg("shapes", paste(c(JOIN_SHAPES, ORDERED_JOIN_SHAPES), collapse = ",")),
        string_writes = list_arg("string_writes", "api")
      )
    }
  )
} else {
  bench_configs(
    sizes = as.numeric(list_arg("sizes", "1e4,1e6")),
    columns = as.integer(list_arg("columns", "2,50")),
    missing = list_arg("missing", "0,1"),
    threads = list_arg("threads", "1,default"),
    kinds = list_arg("kinds", "table,small,wide,altrep,summaries,maps,joins,reshape"),
    shapes = list_arg("shapes", paste(c(JOIN_SHAPES, ORDERED_JOIN_SHAPES), collapse = ",")),
    string_writes = list_arg("string_writes", "api,direct")
  )
}
# An argument `rounds` replaces the rounds of every configuration.
rounds <- arg("rounds")
memory_rounds <- arg("memory_rounds", if (quick || peers) QUICK_MEMORY_ROUNDS else "3")
started <- Sys.time()
for (cfg in configs) {
  for (pass in cfg$passes) {
    t0 <- Sys.time()
    run_worker(
      lib,
      cfg,
      pass = pass,
      rounds = if (pass == "time") rounds %||% cfg$rounds %||% 10L else memory_rounds,
      label = label,
      out = out,
      bench_dir = bench_dir
    )
    message(sprintf(
      "%s: %.0f s",
      config_name(cfg, pass),
      as.numeric(difftime(Sys.time(), t0, units = "secs"))
    ))
  }
}
meta <- tables_meta(lib, label, started, Sys.time(), ARGS)
writeLines(
  jsonlite::toJSON(meta, auto_unbox = TRUE, pretty = TRUE, na = "null"),
  paste0(stem, ".tables.meta.json")
)
message("results: ", out)
