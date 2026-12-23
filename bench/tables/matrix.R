# matrix.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The configurations of the benchmark of table operations, the start of a
# worker process for one of them, and the provenance of a run. run.R and
# compare.R source it.
# spec: R8/raven#table-benchmarks

# The systems whose code runs on more than one thread; the processes of the
# default threads run these alone. "R8 column-major" is R8's long form with
# `row_order = "column_major"` (reshape.R), and "R8 R body" and "R8 Rust body"
# R8's maps of a typed function (summaries.R).
THREADED <- c("R8", "R8 column-major", "R8 R body", "R8 Rust body", "data.table", "DuckDB")

# The columns of the table of the kind "wide", of 10 rows: the width of a table
# of the user's scale, on which a call reads each column's name or pointer.
WIDE_COLUMNS <- 100000L
# The scenarios of the kind "wide" in the tiers: the write of a column and the
# rename of one column. The cleaning of every name, `clean_names`, runs in the
# windows of step 5.2 of rust-tables alone.
WIDE_SCENARIOS <- c("write_column", "rename")

# The shapes of the keys of a join (joins.R).
JOIN_SHAPES <- c("match100", "match50", "match0", "sorted", "repeat10", "skew", "ylarge", "text", "text_native")

# The shapes of an ordered join (joins.R): an as-of join and an overlap join,
# which R8, data.table, dplyr, and DuckDB run.
ORDERED_JOIN_SHAPES <- c("asof", "overlap")

# The rows of a left join of `n` rows in a shape: 10 n where the keys of `y`
# repeat, and n otherwise.
join_result_rows <- function(n, shape) if (shape %in% c("repeat10", "skew")) 10 * n else n

# The shapes of the stacked columns of an unpivot (reshape.R).
RESHAPE_SHAPES <- c("doubles3", "doubles10", "missing", "groups", "text")

# The tables of many columns, the shape "wide" of joins.R and of reshape.R:
# the rows of `x`, and the columns beside the key, or the stacked columns,
# which the configuration records as its `columns`.
WIDE_JOIN <- list(rows = 1e4, columns = 500L)
WIDE_RESHAPE <- list(rows = 1e3, columns = 1000L)

# Whether the data of the configuration `cfg` hold columns of texts, which
# R8 writes in the form of the setting `string_writes`: the tables of data.R,
# whose second column of each five is a text; the joins of the shapes `text`
# and `text_native`; the summaries by a key of texts, whose result holds the
# key; and the long forms, whose repeated column `site` is a text.
has_texts <- function(cfg) {
  (cfg$kind == "table" && !is.na(cfg$columns) && cfg$columns >= 2L) ||
    (cfg$kind == "join" && cfg$key %in% c("text", "text_native")) ||
    (cfg$kind == "summary" && identical(cfg$key, "string")) ||
    cfg$kind == "reshape"
}

# The configurations `configs`, each with the forms of R8's writes of strings
# that its worker runs, `cfg$string_writes`, of `string_writes` (R8's setting,
# `r8setting()`): each of them where the data hold texts (`has_texts()`) and
# a system of R8, whose name starts with "R8", runs, and "api" alone elsewhere; a configuration
# left without a form is dropped. The worker runs each system of R8 once in
# each form, beside the other systems in the same process, so that the runs of
# every system meet the same heap.
with_string_writes <- function(configs, string_writes) {
  out <- lapply(configs, function(cfg) {
    cfg$string_writes <- if (has_texts(cfg) && any(startsWith(cfg$systems, "R8"))) {
      string_writes
    } else {
      intersect(string_writes, "api")
    }
    cfg
  })
  Filter(function(cfg) length(cfg$string_writes) > 0L, out)
}

# The configurations of the full tier: the kinds `table`, `altrep`, and
# `materialized` at `sizes` rows, 10^4 and 10^6 by default, and 10^7 where
# `sizes` names it; the call on a table of 10 rows; the summaries, whose grid
# runs 10^7 rows, where `sizes` names 10^7, for an integer key of 10^5 and 10^6
# groups alone, so that each group holds several rows, and 10^6 rows for the
# rest; the maps (`MAP_GRID`) at 10^6 rows, and the sweep (`SWEEP_ROWS`) by a
# key of 5 groups, to 10^7 rows where `sizes` names 10^7, on the default
# threads from 10^5 rows; and the joins (kind `join`), of each of `shapes` at
# `sizes` rows, the shapes of an ordered join among them, and the call on a
# table of 10 rows. `string_writes` gives the
# forms of R8's writes of strings (`with_string_writes()`). Base R's merge()
# runs where the result has fewer than 10^7 rows: one call of a left join of
# 10^6 rows whose keys repeat 10 times took 9.9 s (r8 bacc57e, 2026-12-07). The
# kind `reshape` gives the long form of a table of `sizes` rows in each of
# `RESHAPE_SHAPES`, by R8 in both orders of rows ("R8" and "R8 column-major")
# beside data.table, tidyr, collapse, and DuckDB, and the call on a table of 10
# rows of 3 stacked columns. The shape "wide" of the joins and of the reshapes
# runs once, at the rows of `WIDE_JOIN` and of `WIDE_RESHAPE`, whatever
# `sizes`.
bench_configs <- function(
  sizes = c(1e4, 1e6),
  columns = c(2L, 50L),
  missing = c("0", "1"),
  threads = c("1", "default"),
  kinds = c("table", "small", "wide", "altrep", "summaries", "maps", "joins", "reshape"),
  shapes = c(JOIN_SHAPES, ORDERED_JOIN_SHAPES),
  string_writes = "api"
) {
  out <- list()
  add <- function(...) out[[length(out) + 1L]] <<- list(...)
  systems_of <- function(t, all) if (t == "1") all else intersect(all, THREADED)
  if ("small" %in% kinds) {
    for (w in columns) for (t in threads) {
      add(
        kind = "table", rows = 10, columns = w, missing = "0", threads = t,
        calls = 10000L, passes = "time",
        systems = systems_of(t, c("R8", "base R", "data.table", "data.table set()", "collapse"))
      )
    }
  }
  if ("wide" %in% kinds) {
    for (t in threads) {
      add(
        kind = "wide", rows = 10, columns = WIDE_COLUMNS, missing = "0", threads = t,
        calls = 0L, passes = "time", systems = systems_of(t, c("R8", "base R", "data.table")),
        scenarios = WIDE_SCENARIOS
      )
    }
  }
  for (n in sort(sizes)) {
    if ("table" %in% kinds) {
      for (w in columns) for (m in missing) for (t in threads) {
        add(
          kind = "table", rows = n, columns = w, missing = m, threads = t,
          calls = 0L, passes = c("time", "memory"),
          systems = systems_of(t, c("R8", "base R", "data.table", "data.table set()", "collapse", "dplyr", "DuckDB"))
        )
      }
    }
    if ("altrep" %in% kinds) {
      for (k in c("altrep", "materialized")) for (t in threads) {
        add(
          kind = k, rows = n, columns = 3L, missing = "0", threads = t,
          calls = 0L, passes = c("time", "memory"),
          systems = systems_of(t, c("R8", "base R", "data.table"))
        )
      }
    }
  }
  if ("joins" %in% kinds) {
    all <- c("R8", "base R", "data.table", "collapse", "dplyr", "DuckDB")
    for (t in threads) {
      add(
        kind = "join", rows = 10, columns = NA, missing = "0", key = "match100", threads = t,
        calls = 10000L, passes = "time",
        systems = systems_of(t, c("R8", "base R", "data.table", "collapse"))
      )
    }
    for (n in sort(sizes)) for (shape in shapes) for (t in threads) {
      add(
        kind = "join", rows = n, columns = NA, missing = "0", key = shape, threads = t,
        calls = 0L, passes = c("time", "memory"),
        systems = systems_of(t, if (shape %in% ORDERED_JOIN_SHAPES) {
          c("R8", "data.table", "dplyr", "DuckDB")
        } else if (join_result_rows(n, shape) >= 1e7) {
          setdiff(all, "base R")
        } else {
          all
        })
      )
    }
    for (t in threads) {
      add(
        kind = "join", rows = WIDE_JOIN$rows, columns = WIDE_JOIN$columns, missing = "0", key = "wide", threads = t,
        calls = 0L, passes = c("time", "memory"), systems = systems_of(t, all)
      )
    }
  }
  if ("reshape" %in% kinds) {
    all <- c("R8", "R8 column-major", "data.table", "tidyr", "collapse", "DuckDB")
    for (t in threads) {
      add(
        kind = "reshape", rows = 10, columns = NA, missing = "0", key = "doubles3", threads = t,
        calls = 10000L, passes = "time",
        systems = systems_of(t, c("R8", "R8 column-major", "data.table", "tidyr", "collapse"))
      )
    }
    for (n in sort(sizes)) for (shape in RESHAPE_SHAPES) for (t in threads) {
      add(
        kind = "reshape", rows = n, columns = NA, missing = "0", key = shape, threads = t,
        calls = 0L, passes = c("time", "memory"), systems = systems_of(t, all)
      )
    }
    for (t in threads) {
      add(
        kind = "reshape", rows = WIDE_RESHAPE$rows, columns = WIDE_RESHAPE$columns, missing = "0", key = "wide", threads = t,
        calls = 0L, passes = c("time", "memory"), systems = systems_of(t, all)
      )
    }
  }
  if ("summaries" %in% kinds) {
    # Rows, groups, and the index of the key in `keys`.
    grid <- list(
      c(1e6, 10, 1), c(1e6, 1e3, 1), c(1e6, 1e5, 1), c(1e7, 1e5, 1), c(1e7, 1e6, 1),
      c(1e6, 1e3, 2), c(1e6, 1e3, 3), c(1e6, 1e3, 4), c(1e6, 1e3, 5), c(1e6, 1e5, 3)
    )
    keys <- c("integer", "factor", "string", "sparse", "two")
    all <- c("R8", "base R", "data.table", "collapse", "dplyr", "DuckDB")
    grid <- Filter(function(x) x[[1L]] < 1e7 || 1e7 %in% sizes, grid)
    for (x in grid) for (t in threads) {
      add(
        kind = "summary", rows = x[[1L]], columns = NA, missing = "0", groups = x[[2L]],
        key = keys[[x[[3L]]]], threads = t, calls = 0L, passes = c("time", "memory"),
        systems = systems_of(t, all)
      )
    }
    for (k in c("summary_missing", "summary_rows")) for (t in threads) {
      add(
        kind = k, rows = 1e6, columns = NA, missing = "0", groups = 1e3, threads = t,
        calls = 0L, passes = c("time", "memory"), systems = systems_of(t, all)
      )
    }
    for (t in threads) {
      add(
        kind = "tuner", rows = 200, columns = 4L, missing = "0", groups = 20, threads = t,
        calls = 0L, passes = "time", systems = systems_of(t, c(all, "R8 R body", "R8 Rust body"))
      )
    }
  }
  if ("maps" %in% kinds) {
    all <- c("R8", "R8 R body", "R8 Rust body", "base R", "data.table", "collapse", "dplyr", "DuckDB")
    for (x in MAP_GRID) for (t in threads) {
      add(
        kind = "map", rows = 1e6, columns = x[["columns"]], missing = "0", groups = x[["groups"]],
        key = "integer", threads = t, calls = 0L, passes = c("time", "memory"),
        systems = systems_of(t, all)
      )
    }
    rows <- c(SWEEP_ROWS, if (1e7 %in% sizes) 1e7)
    for (n in rows) for (t in threads) {
      if (t == "1" || n >= 1e5) {
        add(
          kind = "sweep", rows = n, columns = NA, missing = "0", groups = 5, key = "integer", threads = t,
          calls = 0L, passes = "time",
          systems = systems_of(t, c("R8", "base R", "data.table", "collapse", "dplyr", "DuckDB"))
        )
      }
    }
  }
  with_string_writes(out, string_writes)
}

# The maps of each value column by an integer key at 10^6 rows: the value
# columns and the groups of each configuration.
MAP_GRID <- list(
  c(columns = 3L, groups = 1e3),
  c(columns = 3L, groups = 1e5),
  c(columns = 50L, groups = 1e3)
)

# The rows of the sweep, the summary and the map of the mean by a key of 5
# groups at each number of rows.
SWEEP_ROWS <- c(10, 1e2, 1e3, 1e4, 1e5, 1e6)

# The tier `quick`: R8 alone, on its default threads, at 10^6 rows of 2
# columns and of 15 (three of each kind, so that every scenario of a table
# applies), without and with missing cells, with `QUICK_MEMORY_ROUNDS` rounds
# of the memory pass; and the call on a table of 10 rows of 2 and of 15
# columns, 10,000 calls a run; and the write of a column of the table of the
# kind "wide". Its time pass runs `QUICK_ROUNDS` rounds at 10^6 rows and
# `QUICK_SMALL_ROUNDS` on 10 rows: in comparisons of one build against itself,
# 10 rounds at 10^6 rows gave every ratio of medians within 5%, and 7 did not; 4 rounds on 10 rows gave every ratio within 6%; one
# round of the memory pass gave peaks 24% apart for a call whose transient
# peak the sampler of 10 ms reads in one process and misses in another
# (raven's notes, "The benchmark of table operations: the baseline,
# 2026-11-29").
QUICK_ROUNDS <- 10L
QUICK_SMALL_ROUNDS <- 4L
QUICK_MEMORY_ROUNDS <- 3L

# The tier `peers`: R8 beside base R and data.table, with data.table's `set()`,
# at 10^6 rows of 2 and of 15 columns; with missing cells and without; on one
# thread and on the default threads (R8 and data.table, which take threads);
# the call on a table of 10 rows; the write of a column of the table of the
# kind "wide"; and the ALTREP inputs at 10^6 rows; with the rounds of the tier
# `quick`. The report renders from a run of it in place of the full matrix.
peers_configs <- function() {
  out <- list()
  add <- function(...) out[[length(out) + 1L]] <<- list(...)
  peers <- c("R8", "base R", "data.table", "data.table set()")
  of <- function(t) if (t == "1") peers else intersect(peers, THREADED)
  for (w in c(2L, 15L)) for (t in c("1", "default")) {
    add(
      kind = "table", rows = 10, columns = w, missing = "0", threads = t,
      calls = 10000L, passes = "time", systems = of(t), rounds = QUICK_SMALL_ROUNDS
    )
  }
  for (w in c(2L, 15L)) for (m in c("0", "1")) for (t in c("1", "default")) {
    add(
      kind = "table", rows = 1e6, columns = w, missing = m, threads = t,
      calls = 0L, passes = c("time", "memory"), systems = of(t), rounds = QUICK_ROUNDS
    )
  }
  for (t in c("1", "default")) {
    add(
      kind = "wide", rows = 10, columns = WIDE_COLUMNS, missing = "0", threads = t,
      calls = 0L, passes = "time", systems = of(t), rounds = QUICK_SMALL_ROUNDS,
      scenarios = WIDE_SCENARIOS
    )
  }
  for (k in c("altrep", "materialized")) for (t in c("1", "default")) {
    add(
      kind = k, rows = 1e6, columns = 3L, missing = "0", threads = t,
      calls = 0L, passes = c("time", "memory"), systems = of(t), rounds = QUICK_ROUNDS
    )
  }
  out
}

quick_configs <- function() {
  out <- list()
  add <- function(...) out[[length(out) + 1L]] <<- list(...)
  for (w in c(2L, 15L)) {
    add(
      kind = "table", rows = 10, columns = w, missing = "0", threads = "default",
      calls = 10000L, passes = "time", systems = "R8", rounds = QUICK_SMALL_ROUNDS
    )
  }
  for (w in c(2L, 15L)) for (m in c("0", "1")) {
    add(
      kind = "table", rows = 1e6, columns = w, missing = m, threads = "default",
      calls = 0L, passes = c("time", "memory"), systems = "R8", rounds = QUICK_ROUNDS
    )
  }
  add(
    kind = "wide", rows = 10, columns = WIDE_COLUMNS, missing = "0", threads = "default",
    calls = 0L, passes = "time", systems = "R8", rounds = QUICK_SMALL_ROUNDS,
    scenarios = WIDE_SCENARIOS
  )
  out
}

# The tier `maps`: the maps that `each()` writes and the summary by a key, in R8
# and in collapse, on one thread: the tuner's table of 200 rows in 20 groups;
# the sweep at 10, 100, and 1,000 rows of 5 groups; and, with `wide`, the map
# over 50 columns at 10^6 rows alone. compare.R runs `MAPS_RUNS` rounds in each
# process, whose start takes longer than its calls.
MAPS_SCENARIOS <- c("tuner_mean", "tuner_median", "map_mean", "summary_by_key")
MAPS_SYSTEMS <- c("R8", "collapse")
MAPS_ROUNDS <- 6L
MAPS_RUNS <- 3L
maps_configs <- function(wide = FALSE) {
  cfg <- function(kind, rows, columns, groups, key = NULL) {
    list(
      kind = kind, rows = rows, columns = columns, missing = "0", groups = groups, key = key,
      threads = "1", calls = 0L, passes = "time", systems = MAPS_SYSTEMS, rounds = MAPS_ROUNDS
    )
  }
  if (wide) return(list(cfg("map", 1e6, 50L, 1e3, "integer")))
  c(
    list(cfg("tuner", 200, 4L, 20)),
    lapply(c(10, 100, 1000), function(n) cfg("sweep", n, NA, 5, "integer"))
  )
}

# The tier `gate`, which a move of a table function into the core is compared
# on: the tier `quick`; the kind `functions` (functions.R), at 10^6 rows and at
# 10, with 15 columns of data.R; and the ALTREP inputs at 10^6 rows; with the
# rounds of the tier `quick`.
gate_configs <- function() {
  out <- quick_configs()
  add <- function(...) out[[length(out) + 1L]] <<- list(...)
  add(
    kind = "functions", rows = 10, columns = 15L, missing = "0", threads = "default",
    calls = 10000L, passes = "time", systems = "R8", rounds = QUICK_SMALL_ROUNDS
  )
  add(
    kind = "functions", rows = 1e6, columns = 15L, missing = "0", threads = "default",
    calls = 0L, passes = c("time", "memory"), systems = "R8", rounds = QUICK_ROUNDS
  )
  add(
    kind = "altrep", rows = 1e6, columns = 3L, missing = "0", threads = "default",
    calls = 0L, passes = c("time", "memory"), systems = "R8", rounds = QUICK_ROUNDS
  )
  out
}

config_name <- function(cfg, pass = NULL) {
  paste(
    c(
      cfg$kind,
      format(cfg$rows, scientific = TRUE),
      if (!is.na(cfg$columns)) paste0(cfg$columns, " columns"),
      if (!is.null(cfg$groups)) paste0(format(cfg$groups, scientific = TRUE), " groups"),
      cfg$key,
      if (cfg$missing == "1") "missing",
      paste0("threads ", cfg$threads),
      pass
    ),
    collapse = ", "
  )
}

# The floors of R's collection triggers in the worker of a time pass: the
# vector heap (`R_VSIZE`, bytes) and the cons cells (`R_NSIZE`). R keeps each
# trigger at or above its floor, so that an allocation within a timed call
# starts no collection; the `gc()` before each timed call collects the
# garbage of the calls before it. The memory pass runs with R's defaults.
# `R_NSIZE` takes at most 50,000,000 cells, R's maximum; R ignores a larger
# value with a warning, which the worker refuses (`check_floors()`, worker.R).
TIME_VSIZE <- "8G"
TIME_NSIZE <- "50000000"

# Runs worker.R for one configuration and pass in a fresh process, with
# `lib` first on the library path; `systems` replaces the configuration's, and
# `scenarios` takes the configuration's `scenarios` where it names them.
run_worker <- function(
  lib,
  cfg,
  pass,
  rounds,
  label,
  out,
  bench_dir,
  systems = cfg$systems,
  scenarios = cfg$scenarios %||% "all"
) {
  rscript <- file.path(R.home("bin"), "Rscript")
  args <- c(
    "--vanilla",
    shQuote(file.path(bench_dir, "worker.R")),
    shQuote(c(
      paste0("kind=", cfg$kind),
      paste0("rows=", format(cfg$rows, scientific = FALSE)),
      paste0("columns=", cfg$columns),
      paste0("missing=", cfg$missing),
      paste0("groups=", if (is.null(cfg$groups)) "" else format(cfg$groups, scientific = FALSE)),
      paste0("key=", cfg$key %||% ""),
      paste0("threads=", cfg$threads),
      paste0("string_writes=", paste(cfg$string_writes %||% "api", collapse = ",")),
      paste0("pass=", pass),
      paste0("rounds=", rounds),
      paste0("calls=", cfg$calls),
      paste0("systems=", paste(systems, collapse = ",")),
      paste0("scenarios=", paste(scenarios, collapse = ",")),
      paste0("label=", label),
      paste0("out=", out)
    ))
  )
  env <- c(
    paste0("R_LIBS=", paste(c(lib, .libPaths()), collapse = .Platform$path.sep)),
    paste0("R8_BENCH_DIR=", bench_dir),
    if (pass == "memory") "MallocLargeCache=0",
    if (pass == "time") paste0(c("R_VSIZE=", "R_NSIZE="), c(TIME_VSIZE, TIME_NSIZE))
  )
  err <- tempfile()
  status <- system2(rscript, args, stdout = "", stderr = err, env = env)
  lines <- readLines(err, warn = FALSE)
  unlink(err)
  if (!identical(status, 0L)) {
    stop(sprintf("%s failed:\n%s", config_name(cfg, pass), paste(utils::tail(lines, 30L), collapse = "\n")))
  }
  invisible(lines)
}

# The provenance of a run: the build of R8 in `lib` (its r8-build.json), the
# commit and the state of the tree that ran the scenarios, the machine, R,
# the packages, the threads, and the matrix.
tables_meta <- function(lib, label, started, ended, args) {
  source(file.path("bench", "meta.R"), local = TRUE)
  build_file <- file.path(lib, "r8-build.json")
  build <- if (file.exists(build_file)) jsonlite::fromJSON(build_file) else NULL
  head <- system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE)
  tree <- system2("git", c("status", "--porcelain"), stdout = TRUE)
  meta <- bench_meta(if (is.null(build)) head else build$commit, lib)
  pkgs <- c("R8", "data.table", "collapse", "dplyr", "tidyr", "duckdb", "bench", "jsonlite")
  meta$packages <- as.list(vapply(pkgs, function(p) {
    tryCatch(as.character(utils::packageVersion(p, lib.loc = c(lib, .libPaths()))), error = function(e) NA_character_)
  }, ""))
  rscript <- file.path(R.home("bin"), "Rscript")
  threads <- system2(
    rscript,
    c("--vanilla", "-e", shQuote(paste(
      "duck <- if (requireNamespace('duckdb', quietly = TRUE)) {",
      "con <- DBI::dbConnect(duckdb::duckdb());",
      "n <- DBI::dbGetQuery(con, \"SELECT current_setting('threads') AS t\")$t;",
      "DBI::dbDisconnect(con, shutdown = TRUE); n } else NA;",
      "cat(R8:::r8_builtin_threads(), data.table::getDTthreads(), duck)"
    ))),
    stdout = TRUE,
    env = paste0("R_LIBS=", paste(c(lib, .libPaths()), collapse = .Platform$path.sep))
  )
  threads <- as.integer(strsplit(threads, " ", fixed = TRUE)[[1L]])
  sysctl <- function(key) {
    tryCatch(as.integer(system2("sysctl", c("-n", key), stdout = TRUE, stderr = FALSE)), error = function(e) NA_integer_, warning = function(w) NA_integer_)
  }
  c(
    list(label = label),
    meta,
    list(
      build = build,
      bench_commit = head,
      tree = if (length(tree)) tree else list(),
      cores = list(
        logical = sysctl("hw.ncpu"),
        performance = sysctl("hw.perflevel0.physicalcpu"),
        efficiency = sysctl("hw.perflevel1.physicalcpu")
      ),
      threads = list(r8_default = threads[[1L]], data_table_default = threads[[2L]], duckdb_default = threads[[3L]]),
      collection_floors = list(vsize = TIME_VSIZE, nsize = TIME_NSIZE),
      started = format(started, "%Y-%m-%dT%H:%M:%S%z"),
      ended = format(ended, "%Y-%m-%dT%H:%M:%S%z"),
      arguments = args[setdiff(names(args), c("library", "out"))]
    )
  )
}
