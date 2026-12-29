# worker.R
# ::r8 bench::
# 2026- EDG rtemis.org

# One table of the benchmark of files, in one process: the table `data` of
# `rows` rows and `columns` columns, which each system writes and reads
# `rounds` times, each run measured by `R8::r8bench()` between `gc(reset = TRUE)` and
# `gc()`: the wall time, the most memory of the process beyond its memory at
# the run's start (`rss_peak`), and the most memory of R's heap beyond its use
# at the start (`r_heap_peak`), Ncells at 56 B and Vcells at 8 B; then the
# file's size. A system
# writes, reads the whole file, and reads 30 columns: `r8read(columns = )`
# reads them alone, and every other system reads the file whole and selects
# them with `r8select()`. `gzip_rounds` runs of `saveRDS()` with gzip follow.
# Each record is one line of JSON appended to `out`. run.R starts this script
# with `Rscript --vanilla`.

ARGS <- local({
  a <- commandArgs(trailingOnly = TRUE)
  kv <- strsplit(a, "=", fixed = TRUE)
  stats::setNames(
    lapply(kv, function(x) paste(x[-1L], collapse = "=")),
    vapply(kv, `[[`, "", 1L)
  )
})
.libPaths(c(ARGS[["library"]], .libPaths()))
suppressPackageStartupMessages(library(R8))
data <- ARGS[["data"]]
rows <- as.integer(ARGS[["rows"]])
columns <- as.integer(ARGS[["columns"]])
rounds <- as.integer(ARGS[["rounds"]])
gzip_rounds <- as.integer(ARGS[["gzip_rounds"]])
out <- ARGS[["out"]]
label <- ARGS[["label"]]
dir <- tempfile("r8-bench-files")
dir.create(dir)

# The kinds of the mixed tables, one column of each in turn.
KINDS <- c(
  "integer",
  "double",
  "text",
  "logical",
  "factor",
  "date",
  "datetime",
  "civil"
)

# A vector of `n` cells of `kind`, 1 in 100 missing.
column_of <- function(kind, n) {
  na <- sample.int(100L, n, replace = TRUE) == 1L
  x <- switch(
    kind,
    integer = sample.int(1000L, n, replace = TRUE),
    double = stats::rnorm(n),
    text = sample(sprintf("site-%03d", 1:100), n, replace = TRUE),
    logical = sample(c(TRUE, FALSE), n, replace = TRUE),
    factor = factor(sample(letters[1:5], n, replace = TRUE), levels = letters[1:5]),
    date = as.Date(sample(18000:20000, n, replace = TRUE)),
    datetime = .POSIXct(round(stats::runif(n, 1.5e9, 1.8e9)), tz = "UTC"),
    civil = r8as_civil(
      .POSIXct(round(stats::runif(n, 1.5e9, 1.8e9)), tz = "UTC"),
      zone = "UTC"
    )
  )
  x[na] <- NA
  x
}

# The stored type of a column of `kind`, for the table `typed`.
type_of <- function(kind) {
  switch(
    kind,
    integer = type_integer(min = 1L, allow_missing = TRUE),
    double = type_double(allow_missing = TRUE),
    text = type_character(allow_missing = TRUE),
    logical = type_logical(allow_missing = TRUE),
    factor = type_factor(letters[1:5], allow_missing = TRUE),
    date = type_date(allow_missing = TRUE),
    datetime = type_posixct(zone = "UTC", allow_missing = TRUE),
    civil = type_civil_datetime(allow_missing = TRUE)
  )
}

set.seed(2026L)
x <- local({
  names <- sprintf("c%04d", seq_len(columns))
  if (data %in% c("doubles", "rounded")) {
    m <- matrix(stats::rnorm(rows * columns), rows, columns)
    if (data == "rounded") {
      m <- round(m, 2L)
    }
    df <- as.data.frame(m)
    rm(m)
    names(df) <- names
    r8to_raven(df)
  } else {
    kinds <- rep_len(KINDS, columns)
    df <- as.data.frame(
      stats::setNames(lapply(kinds, column_of, n = rows), names),
      stringsAsFactors = FALSE
    )
    if (data == "mixed") {
      r8to_raven(df)
    } else {
      y <- r8to_raven(
        df,
        types = stats::setNames(lapply(kinds, type_of), names)
      )
      units <- names[kinds %in% c("integer", "double")]
      r8set(y, unit = stats::setNames(rep("mg", length(units)), units))
    }
  }
})
invisible(gc())
selected <- names(x)[unique(round(seq(1L, ncol(x), length.out = min(30L, ncol(x)))))]

file_of <- function(system) {
  file.path(dir, paste0(system, switch(system, parquet = ".parquet", r8d = ".r8d", ".rds")))
}

SYSTEMS <- list(
  r8d = list(
    write = function(f) suppressMessages(r8write(x, f, overwrite = TRUE)),
    read = function(f) suppressMessages(r8read(f)),
    read30 = function(f) suppressMessages(r8read(f, columns = selected))
  ),
  rds = list(
    write = function(f) saveRDS(x, f, compress = FALSE),
    read = function(f) readRDS(f),
    read30 = function(f) suppressMessages(r8select(readRDS(f), selected))
  ),
  r8_rds = list(
    write = function(f) {
      suppressMessages(r8write_rds(x, f, compression = "none", overwrite = TRUE))
    },
    read = function(f) r8read_rds(f),
    read30 = function(f) suppressMessages(r8select(r8read_rds(f), selected))
  ),
  parquet = list(
    write = function(f) {
      suppressMessages(r8write_table(x, f, overwrite = TRUE))
    },
    read = function(f) suppressMessages(r8read_table(f)),
    read30 = function(f) {
      suppressMessages(r8select(r8read_table(f), selected))
    }
  ),
  rds_gzip = list(
    write = function(f) saveRDS(x, f),
    read = function(f) readRDS(f)
  )
)

emit <- function(system, operation, round, metric, value, unit) {
  rec <- list(
    label = label,
    data = data,
    rows = rows,
    columns = columns,
    system = system,
    operation = operation,
    round = round,
    metric = metric,
    value = value,
    unit = unit
  )
  cat(
    jsonlite::toJSON(rec, auto_unbox = TRUE, digits = NA, na = "null"),
    "\n",
    file = out,
    sep = "",
    append = TRUE
  )
}

# One run of `fun` on the file of `system`, its measures emitted; `FALSE` where
# it fails, with the error emitted.
measure <- function(system, operation, round, fun) {
  f <- file_of(system)
  invisible(gc())
  g0 <- gc(reset = TRUE)
  b <- tryCatch(
    R8::r8bench(y <- fun(f)),
    error = function(e) e
  )
  g1 <- gc()
  if (inherits(b, "error")) {
    emit(system, operation, round, "error", conditionMessage(b), "text")
    return(FALSE)
  }
  rm(y)
  emit(system, operation, round, "wall", b[["wall"]], "s")
  emit(system, operation, round, "rss_peak", b[["rss_peak"]] - b[["rss_start"]], "B")
  emit(
    system,
    operation,
    round,
    "r_heap_peak",
    sum((g1[, "max used"] - g0[, "used"]) * c(56, 8)),
    "B"
  )
  if (operation == "write") {
    emit(system, operation, round, "size", file.size(f), "B")
  }
  invisible(gc())
  TRUE
}

for (system in names(SYSTEMS)) {
  ops <- SYSTEMS[[system]]
  n <- if (system == "rds_gzip") gzip_rounds else rounds
  t0 <- Sys.time()
  for (r in seq_len(n)) {
    for (operation in names(ops)) {
      if (!measure(system, operation, r, ops[[operation]])) {
        break
      }
    }
  }
  unlink(file_of(system))
  message(sprintf(
    "%s, %s: %.0f s",
    data,
    system,
    as.numeric(difftime(Sys.time(), t0, units = "secs"))
  ))
}
unlink(dir, recursive = TRUE)
