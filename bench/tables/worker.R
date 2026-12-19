# worker.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Runs the scenarios of one configuration in this process and appends one JSON
# line per measurement to a file. Arguments are `key=value` pairs: `kind`
# ("table", "wide", "altrep", "materialized", "join", "reshape", "functions", or a
# kind of summaries.R), `rows`, `columns`, `missing` (0 or 1), `groups` and `key`
# (summaries.R; for "join", the shape of joins.R, and for "reshape", the shape
# of reshape.R), `threads`
# ("1" or "default"), `string_writes` (comma-separated: "api", "direct", or both, the
# forms of R8's setting in which R8 runs), `pass` ("time", "memory", or "allocations"), `rounds`, `calls`, `systems`
# and `scenarios` (comma-separated, or "all"), `label` (written into each line),
# and `out`. The calibration is the shorter time of two untimed runs, since the
# first call of a function in a process also carries one-time costs, such as the
# load of its R code from the lazy-load database. A run of the ALTREP inputs
# makes one call, and so does a run on a table of 10^5 rows or more whose
# calibration took 100 microseconds or more. Otherwise a run of R8 makes `calls`
# calls where `calls` is above 0, and every other run makes as many calls as
# took 20 ms in its calibration, from 1 to 1,000, and at most `calls`. One call
# per run on a large table keeps the results of a loop's earlier calls, each of
# megabytes, out of R's heap during the timed call. An operation of microseconds on a large table
# allocates little, and a loop times it within the clock's resolution. With
# `threads=1`, R8, data.table, and DuckDB run on one thread; otherwise each
# takes its default.
#
# The time pass of a scenario whose `agree` is TRUE first runs each run once,
# untimed, and checks its result against the first run's (`check_agreement()`):
# the same columns in the same order, the same keys in the same order, and each
# value within 10^-9 of the larger of 1 and its magnitude; a disagreement
# stops the worker.
#
# Each scenario has one run for each system, and each system of R8 one for
# each form of `string_writes`, whose `before` sets the option
# `r8.string_writes` outside the timed calls (`runs_of()`); a record names the
# form of its run, "api" for a system other than R8. The time pass runs each run twice for the
# calibration, then `rounds` rounds of each run, in an order that rotates each
# round. A run calls `gc()`, untimed, and then the scenario's function `calls` times,
# timed by bench::hires_time(); its time is per call, and `collection` the
# seconds of R's collections within the timed calls (`gc.time()`), per call. The
# worker of a time pass runs with floors of R's collection triggers
# (`TIME_VSIZE`, `TIME_NSIZE`, matrix.R), so that `collection` is 0 where the
# calls of a run allocate less than the floor. The memory pass runs each
# of a scenario's runs `rounds` times, each run once, between `gc(reset = TRUE)`
# and `gc()`, inside `R8::r8bench()`: `rss_peak` is the most resident memory
# beyond the resident memory at the start, read every 10 ms, and `r_heap_peak`
# the most memory of R's heap beyond its use at the start, Ncells at 56 B and
# Vcells at 8 B. run.R starts the memory pass with MallocLargeCache=0, so that
# macOS returns a large block to the system when it is freed and the resident
# memory at a run's start excludes the blocks of earlier runs.
#
# The allocations pass runs on a build of R8 with the feature `alloc-stats`
# (install.sh, "counted"). It runs each scenario twice, uncounted, and then
# `ALLOCATION_CALLS` times on a table of less than 10^5 rows, and once on a larger
# one, and records the allocations that R8 makes in Rust (`rust_allocations`)
# and their bytes (`rust_allocated`), per call.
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
BENCH_DIR <- Sys.getenv("R8_BENCH_DIR", file.path("bench", "tables"))
source(file.path(BENCH_DIR, "data.R"))
source(file.path(BENCH_DIR, "scenarios.R"))
source(file.path(BENCH_DIR, "summaries.R"))
source(file.path(BENCH_DIR, "joins.R"))
source(file.path(BENCH_DIR, "reshape.R"))
source(file.path(BENCH_DIR, "functions.R"))

cfg <- list(
  kind = arg("kind", "table"),
  rows = as.integer(as.numeric(arg("rows", "1e4"))),
  columns = suppressWarnings(as.integer(arg("columns", "2"))),
  missing = identical(arg("missing", "0"), "1"),
  groups = suppressWarnings(as.numeric(arg("groups", "NA"))),
  key = arg("key", NA_character_),
  threads = arg("threads", "default"),
  string_writes = strsplit(arg("string_writes", "api"), ",", fixed = TRUE)[[1L]]
)
pass <- arg("pass", "time")
rounds <- as.integer(arg("rounds", "10"))
calls <- as.integer(arg("calls", "0"))
label <- arg("label", "")
out <- arg("out")
# Refuses a floor of R's collection triggers (`R_VSIZE`, `R_NSIZE`) that R
# ignored: each trigger after `gc()` is at or above its floor.
check_floors <- function() {
  bytes <- function(v) {
    k <- match(toupper(sub("^[0-9.]+", "", v)), c("", "K", "M", "G"))
    as.numeric(sub("[A-Za-z]+$", "", v)) * 1024^(k - 1L)
  }
  trigger <- gc()[, "gc trigger"]
  v <- Sys.getenv("R_VSIZE")
  n <- Sys.getenv("R_NSIZE")
  if (nzchar(v) && trigger[["Vcells"]] * 8 < bytes(v)) stop("R ignored R_VSIZE=", v)
  if (nzchar(n) && trigger[["Ncells"]] < bytes(n)) stop("R ignored R_NSIZE=", n)
}
check_floors()
wanted <- function(name, all) {
  v <- arg(name, "all")
  if (identical(v, "all")) all else intersect(strsplit(v, ",", fixed = TRUE)[[1L]], all)
}

suppressPackageStartupMessages({
  library(R8)
  library(data.table)
  has_collapse <- requireNamespace("collapse", quietly = TRUE)
  # collapse's fsummarise() reads its statistical functions by name.
  if (has_collapse) library(collapse)
})
has <- c(
  R8 = TRUE,
  `R8 column-major` = TRUE,
  `R8 R body` = TRUE,
  `R8 Rust body` = requireNamespace("r8benchR", quietly = TRUE),
  `base R` = TRUE,
  data.table = TRUE,
  `data.table set()` = TRUE,
  collapse = has_collapse,
  dplyr = requireNamespace("dplyr", quietly = TRUE),
  tidyr = requireNamespace("tidyr", quietly = TRUE),
  DuckDB = requireNamespace("duckdb", quietly = TRUE) && requireNamespace("DBI", quietly = TRUE),
  janitor = requireNamespace("janitor", quietly = TRUE)
)
systems <- wanted("systems", SYSTEMS[has[SYSTEMS]])
if (identical(cfg$threads, "1")) {
  options(r8.n_threads = 1L)
  setDTthreads(1L)
}

D <- new.env()
if (cfg$kind %in% c("table", "wide")) {
  D$d <- table_frame(cfg$rows, cfg$columns, cfg$missing)
  D$v <- r8to_raven(D$d)
  D$dt <- shared_data_table(D$d)
  if ("DuckDB" %in% systems) {
    # A temporary home: DuckDB writes nothing under ~/.duckdb.
    D$con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
    duckdb::duckdb_register(D$con, "d", D$d)
    if (identical(cfg$threads, "1")) invisible(DBI::dbExecute(D$con, "SET threads TO 1"))
  }
} else if (cfg$kind %in% c("altrep", "materialized")) {
  D$n <- cfg$rows
  D$cols <- altrep_columns(cfg$rows, altrep = identical(cfg$kind, "altrep"))
  D$x <- D$cols$x
} else if (identical(cfg$kind, "join")) {
  D <- join_data(cfg, with_duckdb = "DuckDB" %in% systems)
} else if (identical(cfg$kind, "reshape")) {
  D <- reshape_data(cfg, with_duckdb = "DuckDB" %in% systems)
} else if (identical(cfg$kind, "functions")) {
  D <- function_data(cfg)
} else {
  D <- summary_data(cfg, with_duckdb = "DuckDB" %in% systems)
}
scenarios <- table_scenarios(cfg)
ids <- wanted("scenarios", vapply(scenarios, `[[`, "", "id"))
scenarios <- Filter(function(s) s$id %in% ids, scenarios)

meta_of <- list(
  label = label,
  kind = cfg$kind,
  rows = cfg$rows,
  columns = cfg$columns,
  missing = cfg$missing,
  groups = cfg$groups,
  key = cfg$key,
  threads = cfg$threads,
  r8_threads = getOption("r8.n_threads") %||%
    tryCatch(R8:::r8_builtin_threads(), error = function(e) NA_integer_),
  dt_threads = getDTthreads(),
  duckdb_threads = if (!is.null(D$con)) {
    as.integer(DBI::dbGetQuery(D$con, "SELECT current_setting('threads') AS t")$t)
  } else {
    NA_integer_
  },
  collapse_threads = if ("collapse" %in% systems) {
    as.integer(collapse::get_collapse("nthreads"))
  } else {
    NA_integer_
  }
)
# A record of the run `run` of `runs_of()`, with the form of its writes of
# strings after the threads.
emit <- function(sc, run, metric, value, unit, round, k = NA_integer_) {
  rec <- c(
    append(meta_of, list(string_writes = run$form), after = match("threads", names(meta_of))),
    list(
      family = sc$family,
      scenario = sc$id,
      system = run$system,
      pass = pass,
      round = round,
      calls = k,
      metric = metric,
      value = value,
      unit = unit
    )
  )
  cat(
    jsonlite::toJSON(rec, auto_unbox = TRUE, digits = NA, na = "null"),
    "\n",
    file = out,
    sep = "",
    append = TRUE
  )
}

time_once <- function(entry, S, k) {
  if (!is.null(entry$before)) entry$before(D, S)
  invisible(gc())
  run <- entry$run
  g0 <- gc.time()[[1L]]
  t0 <- bench::hires_time()
  for (j in seq_len(k)) y <- run(D, S)
  t1 <- bench::hires_time()
  g1 <- gc.time()[[1L]]
  rows <- if (inherits(y, c("data.frame", "r8_table"))) nrow(y) else NA_integer_
  rm(y)
  if (!is.null(entry$after)) entry$after(D, S)
  c(time = (t1 - t0) / k, collection = (g1 - g0) / k, rows = rows)
}

memory_once <- function(entry, S) {
  if (!is.null(entry$before)) entry$before(D, S)
  invisible(gc())
  g0 <- gc(reset = TRUE)
  b <- R8::r8bench(y <- entry$run(D, S))
  g1 <- gc()
  rm(y)
  if (!is.null(entry$after)) entry$after(D, S)
  c(
    rss = b$rss_peak - b$rss_start,
    heap = sum((g1[, "max used"] - g0[, "used"]) * c(56, 8))
  )
}

# The calls of a run of the allocations pass on a table of less than 10^5 rows.
ALLOCATION_CALLS <- 100L

# The allocations that `k` calls of `entry` make in Rust, and their bytes, per
# call.
allocations_once <- function(entry, S, k) {
  if (!is.null(entry$before)) entry$before(D, S)
  run <- entry$run
  # A collection within the calls would run R8's finalizers.
  invisible(gc())
  a <- R8:::r8_alloc_stats()
  if (is.null(a)) stop("the allocations pass runs on a build of R8 with the feature `alloc-stats`")
  for (j in seq_len(k)) y <- run(D, S)
  b <- R8:::r8_alloc_stats()
  rm(y)
  if (!is.null(entry$after)) entry$after(D, S)
  (b - a)[3:4] / k
}

# The result of one untimed run of `entry`.
result_once <- function(entry, S) {
  if (!is.null(entry$before)) entry$before(D, S)
  y <- entry$run(D, S)
  if (!is.null(entry$after)) entry$after(D, S)
  y
}

# Why the results `a` and `b` disagree, or NULL where they agree: each as a
# data frame, the same number of columns and rows; a column of texts or of a
# factor equal as texts; a column of numbers equal, missing where the other is
# missing, and elsewhere within 10^-9 of the larger of 1 and its magnitude.
disagreement <- function(a, b) {
  a <- as.list(as.data.frame(a))
  b <- as.list(as.data.frame(b))
  if (length(a) != length(b)) return(sprintf("%d columns against %d", length(b), length(a)))
  if (length(a[[1L]]) != length(b[[1L]])) return(sprintf("%d rows against %d", length(b[[1L]]), length(a[[1L]])))
  for (j in seq_along(a)) {
    x <- a[[j]]
    y <- b[[j]]
    texts <- is.character(x) || is.factor(x) || is.character(y) || is.factor(y)
    same <- if (texts) {
      identical(as.character(x), as.character(y))
    } else {
      x <- as.numeric(x)
      y <- as.numeric(y)
      identical(is.na(x), is.na(y)) && all(abs(x - y) <= 1e-9 * pmax(1, abs(x)), na.rm = TRUE)
    }
    if (!same) return(sprintf("column %d differs", j))
  }
  NULL
}

# Stops where the result of a run of `runs` disagrees with the first run's.
check_agreement <- function(sc, runs, S) {
  first <- result_once(runs[[1L]]$entry, S)
  for (u in runs[-1L]) {
    why <- disagreement(first, result_once(u$entry, S))
    if (!is.null(why)) {
      stop(sprintf("%s: %s disagrees with %s: %s", sc$id, u$system, runs[[1L]]$system, why), call. = FALSE)
    }
  }
}

# The function `before` of a run of R8 in the form `form` of its writes of
# strings: sets the option, then runs the scenario's own `before`.
with_form <- function(before, form) {
  force(before)
  force(form)
  function(D, S) {
    options(r8.string_writes = form)
    if (!is.null(before)) before(D, S)
  }
}

# The runs of the scenario `sc`: `system`, `form`, and `entry`, the system's
# entry, one for each system of the configuration, and for each system of R8
# (`is_r8()`) one for each form of `cfg$string_writes`.
runs_of <- function(sc) {
  out <- list()
  for (s in intersect(systems, names(sc$systems))) {
    for (form in if (is_r8(s)) cfg$string_writes else "api") {
      entry <- sc$systems[[s]]
      if (is_r8(s)) entry$before <- with_form(entry$before, form)
      out[[length(out) + 1L]] <- list(system = s, form = form, entry = entry)
    }
  }
  out
}

for (sc in scenarios) {
  S <- new.env()
  if (!is.null(sc$setup)) sc$setup(D, S)
  runs <- runs_of(sc)
  if (pass == "time") {
    if (isTRUE(sc$agree)) check_agreement(sc, runs, S)
    k <- integer(length(runs))
    for (i in seq_along(runs)) {
      u <- runs[[i]]
      w <- time_once(u$entry, S, 1L)
      w[["time"]] <- min(w[["time"]], time_once(u$entry, S, 1L)[["time"]])
      emit(sc, u, "result_rows", unname(w[["rows"]]), "rows", 0L)
      k[[i]] <- if (cfg$kind %in% c("altrep", "materialized") || (cfg$rows >= 1e5 && w[["time"]] >= 1e-4)) {
        1L
      } else if (is_r8(u$system) && calls > 0L) {
        calls
      } else {
        fit <- as.integer(max(1, min(1000, ceiling(0.02 / max(w[["time"]], 1e-9)))))
        if (calls > 0L) min(fit, calls) else fit
      }
    }
    for (r in seq_len(rounds)) {
      at <- (seq_along(runs) + r - 2L) %% length(runs) + 1L
      for (i in at) {
        t <- time_once(runs[[i]]$entry, S, k[[i]])
        emit(sc, runs[[i]], "time", unname(t[["time"]]), "s", r, k[[i]])
        emit(sc, runs[[i]], "collection", unname(t[["collection"]]), "s", r, k[[i]])
      }
    }
  } else if (pass == "allocations") {
    k <- if (cfg$rows < 1e5) ALLOCATION_CALLS else 1L
    for (u in runs) {
      for (j in 1:2) result_once(u$entry, S)
      for (r in seq_len(rounds)) {
        a <- allocations_once(u$entry, S, k)
        emit(sc, u, "rust_allocations", a[[1L]], "allocations", r, k)
        emit(sc, u, "rust_allocated", a[[2L]], "B", r, k)
      }
    }
  } else {
    for (r in seq_len(rounds)) {
      at <- (seq_along(runs) + r - 2L) %% length(runs) + 1L
      for (i in at) {
        m <- memory_once(runs[[i]]$entry, S)
        emit(sc, runs[[i]], "rss_peak", unname(m[["rss"]]), "B", r)
        emit(sc, runs[[i]], "r_heap_peak", unname(m[["heap"]]), "B", r)
      }
    }
  }
  rm(S)
  invisible(gc())
  message(sprintf(
    "%-12s %-5s %-4s %-7s %-6s %-10s %-6s %-20s done",
    cfg$kind, format(cfg$rows, scientific = TRUE), cfg$columns,
    if (cfg$missing) "missing" else "", cfg$threads, paste(cfg$string_writes, collapse = ","), pass, sc$id
  ))
}
if (!is.null(D$con)) DBI::dbDisconnect(D$con, shutdown = TRUE)
