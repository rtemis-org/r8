# key.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Times the open of a Parquet file by the size of its key `r8`, a table's
# descriptor in base64, for each reader of the file: arrow, DuckDB,
# nanoparquet, and R8, by its descriptor and without it. Each file holds
# 1,000 rows of an integer column and a factor of `type_factor_open()` whose
# levels make the key: unused levels of 12 characters, about 17 bytes of the
# key each. A read is timed `reps` times in this process, after one read
# that is not timed; the median is printed, with the size of the file. A
# reader that refuses a file prints its error. Run against a release build of
# R8: Rscript --vanilla bench/files/key.R [library=<path>]
# [reps=5] [sizes=0,1e4,...].

args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default) {
  hit <- grep(paste0("^", name, "="), args, value = TRUE)
  if (length(hit) == 0L) default else sub("^[^=]*=", "", hit[[1L]])
}
library <- arg("library", "")
if (nzchar(library)) {
  .libPaths(c(library, .libPaths()))
}
reps <- as.integer(arg("reps", "5"))
sizes <- as.numeric(strsplit(
  arg("sizes", "0,1e4,1e5,1e6,4e6,16e6,64e6,128e6"),
  ","
)[[1L]])

suppressPackageStartupMessages({
  library(R8)
  library(DBI)
})
options(r8.progress = list(message = function(event) NULL))

rows <- 1000L
dir <- tempfile("key-")
dir.create(dir)
con <- dbConnect(duckdb::duckdb())

timed <- function(f) {
  out <- tryCatch(
    {
      f()
      t <- vapply(
        seq_len(reps),
        function(i) {
          start <- proc.time()[["elapsed"]]
          f()
          proc.time()[["elapsed"]] - start
        },
        0
      )
      sprintf("%.4f", stats::median(t))
    },
    error = function(e) paste("refused:", conditionMessage(e))
  )
  out
}

results <- list()
for (size in sizes) {
  levels <- if (size > 0) sprintf("level-%06d", seq_len(ceiling(size / 17))) else "a"
  site <- factor(rep(levels[[1L]], rows), levels = levels)
  x <- R8::r8to_raven(
    data.frame(id = seq_len(rows), site = site),
    types = list(site = R8::type_factor_open())
  )
  file <- file.path(dir, sprintf("key-%g.parquet", size))
  write <- proc.time()[["elapsed"]]
  r8write_table(x, file, descriptor = size > 0)
  write <- proc.time()[["elapsed"]] - write
  key <- if (size > 0) {
    keys <- nanoparquet::read_parquet_metadata(file)[["file_meta_data"]]
    keys <- keys[["key_value_metadata"]][[1L]]
    nchar(keys[["value"]][keys[["key"]] == "r8"])
  } else {
    0
  }
  path <- normalizePath(file)
  row <- data.frame(
    key_mb = key / 1e6,
    file_mb = file.size(file) / 1e6,
    write = sprintf("%.4f", write),
    arrow = timed(function() arrow::read_parquet(path)),
    duckdb = timed(function() {
      dbGetQuery(con, sprintf("SELECT count(*) FROM read_parquet('%s')", path))
    }),
    nanoparquet = timed(function() nanoparquet::read_parquet(path)),
    r8_cells = timed(function() r8read_table(path, descriptor = FALSE)),
    r8_column = timed(function() {
      r8read_table(path, columns = "id", descriptor = FALSE)
    }),
    r8_descriptor = if (size > 0) timed(function() r8read_table(path)) else "",
    stringsAsFactors = FALSE
  )
  print(row, row.names = FALSE)
  results[[length(results) + 1L]] <- row
  unlink(file)
}
dbDisconnect(con, shutdown = TRUE)
unlink(dir, recursive = TRUE)
cat("\n")
print(do.call(rbind, results), row.names = FALSE)
