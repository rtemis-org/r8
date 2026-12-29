# reads.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Times `r8read_table()` of whole files by two installed builds of R8, and
# measures the most memory of the process beyond its memory at the read's start.
# The files are CSV and Parquet, of tables of numbers, of texts, and of both,
# each read without a type (`plain`), with one (`typed`), and by its descriptor
# (`described`). Each read is the first of a process of its own. A round reads
# every file by both builds, and the next round runs the same reads in reverse
# order; one round before them fills the system's cache of files and is not
# counted. A read during which the machine sleeps ends the run. Run it against
# two release builds of R8:
# Rscript --vanilla bench/files/reads.R base=<library> new=<library>
#   [dir=<directory of the files>] [rows=1000000] [columns=20] [rounds=8]
#   [forms=plain,typed,described] [reader=public]
# `reader=value` reads by the binding's `read_table_value()` in the build `new`, which may
# be the build `base`.
# The files are written by the build `new` where `dir` holds none.

args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default) {
  hit <- grep(paste0("^", name, "="), args, value = TRUE)
  if (length(hit) == 0L) default else sub("^[^=]*=", "", hit[[1L]])
}
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
base <- arg("base", "")
new <- arg("new", "")
dir <- arg("dir", tempfile("reads-"))
rows <- as.integer(arg("rows", "1000000"))
columns <- as.integer(arg("columns", "20"))
rounds <- as.integer(arg("rounds", "8"))
forms <- strsplit(arg("forms", "plain,typed,described"), ",", fixed = TRUE)[[
  1L
]]
task <- arg("task", "")
reader <- arg("reader", "public")

TABLES <- list(
  numbers = "double",
  texts = "text",
  mixed = c("double", "integer", "text", "double_missing")
)
kinds_of <- function(table) rep_len(TABLES[[table]], columns)
file_of <- function(table, format) file.path(dir, paste0(table, ".", format))

if (nzchar(task)) {
  .libPaths(c(arg("library", ""), .libPaths()))
  suppressPackageStartupMessages(library(R8))
}

if (task == "write") {
  set.seed(2026L)
  cells <- list(
    double = function() stats::rnorm(rows),
    integer = function() sample.int(1000000L, rows, replace = TRUE),
    text = function() paste0("p", sample.int(1000000L, rows, replace = TRUE)),
    double_missing = function() {
      replace(stats::rnorm(rows), stats::runif(rows) < 0.02, NA)
    }
  )
  for (table in names(TABLES)) {
    x <- lapply(kinds_of(table), function(kind) cells[[kind]]())
    names(x) <- sprintf("x%d", seq_along(x))
    x <- do.call(Raven, x)
    for (format in c("csv", "parquet")) {
      r8write_table(
        x,
        file_of(table, format),
        descriptor = TRUE,
        verbosity = 0L
      )
    }
  }
}

if (task == "read") {
  table <- arg("table", "")
  form <- arg("form", "")
  types <- list(
    double = type_double(),
    integer = type_integer(),
    text = type_character(),
    double_missing = type_double(allow_missing = TRUE)
  )
  type <- if (form == "typed") {
    of <- types[kinds_of(table)]
    names(of) <- sprintf("x%d", seq_along(of))
    type_table(columns = of)
  }
  file <- file_of(table, arg("format", ""))
  described <- form == "described"
  invisible(gc())
  start <- Sys.time()
  b <- r8bench(
    x <- if (reader == "value") {
      R8:::read_table_value(
        file,
        file,
        type,
        list(descriptor = described),
        NULL,
        1000L,
        c("file", if (!is.null(type)) "type"),
        R8:::.memory_limit()
      )[["value"]]
    } else {
      r8read_table(
        file,
        type = type,
        descriptor = described,
        verbosity = 0L
      )
    }
  )
  slept <- as.numeric(Sys.time() - start, units = "secs") - b[["wall"]] > 1
  stopifnot(!slept, identical(dim(x), c(rows, columns)))
  cat(b[["wall"]], b[["rss_peak"]] - b[["rss_start"]], "\n")
}

if (!nzchar(task)) {
  stopifnot(dir.exists(base), dir.exists(new))
  run <- function(...) {
    own <- c(
      paste0("dir=", dir),
      paste0("rows=", rows),
      paste0("columns=", columns)
    )
    out <- system2(
      file.path(R.home("bin"), "Rscript"),
      shQuote(c("--vanilla", script, own, ...)),
      stdout = TRUE
    )
    if (!is.null(attr(out, "status"))) {
      stop("A process of the benchmark failed.", call. = FALSE)
    }
    out
  }
  if (!all(file.exists(file_of("mixed", c("csv", "parquet"))))) {
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    run("task=write", paste0("library=", new))
  }
  cases <- expand.grid(
    build = c("base", "new"),
    format = c("csv", "parquet"),
    table = names(TABLES),
    form = forms,
    stringsAsFactors = FALSE
  )
  libraries <- c(base = base, new = new)
  wall <- peak <- matrix(NA_real_, nrow(cases), rounds)
  for (round in 0:rounds) {
    start <- proc.time()[["elapsed"]]
    order <- seq_len(nrow(cases))
    for (i in if (round %% 2L == 0L) order else rev(order)) {
      case <- cases[i, ]
      out <- run(
        "task=read",
        paste0("library=", libraries[[case$build]]),
        if (case$build == "new") paste0("reader=", reader),
        paste0(
          c("table=", "format=", "form="),
          case[c("table", "format", "form")]
        )
      )
      values <- scan(text = out[[length(out)]], quiet = TRUE)
      if (round > 0L) {
        wall[i, round] <- values[[1L]]
        peak[i, round] <- values[[2L]]
      }
    }
    message(
      "round ",
      round,
      ": ",
      round(proc.time()[["elapsed"]] - start, 1L),
      " s"
    )
  }
  options(width = 120L)
  median_of <- function(x) apply(x, 1L, stats::median)
  is_base <- cases$build == "base"
  ratios <- wall[!is_base, , drop = FALSE] / wall[is_base, , drop = FALSE]
  print(
    data.frame(
      cases[is_base, c("form", "table", "format")],
      base_ms = round(1000 * median_of(wall)[is_base]),
      new_ms = round(1000 * median_of(wall)[!is_base]),
      ratio = round(median_of(wall)[!is_base] / median_of(wall)[is_base], 3L),
      ratio_low = round(apply(ratios, 1L, min), 3L),
      ratio_high = round(apply(ratios, 1L, max), 3L),
      base_mb = round(median_of(peak)[is_base] / 1e6),
      new_mb = round(median_of(peak)[!is_base] / 1e6)
    ),
    row.names = FALSE
  )
}
