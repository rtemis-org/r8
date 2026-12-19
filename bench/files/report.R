# report.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Prints the tables of a run of the benchmark of files, from <stem>.files.jsonl:
# for each table and system, the median wall time of a write, a read, and a
# read of 30 columns, the file's size, and the medians of the most memory of
# R's heap and of the process beyond their start during a read. A failed run
# prints its error.
# Run as `Rscript --vanilla bench/files/report.R <stem>`.
# spec: R8/r8d#benchmark

stem <- commandArgs(trailingOnly = TRUE)[[1L]]
lines <- readLines(paste0(stem, ".files.jsonl"), warn = FALSE)
recs <- lapply(lines, jsonlite::fromJSON)
d <- data.frame(
  data = vapply(recs, `[[`, "", "data"),
  system = vapply(recs, `[[`, "", "system"),
  operation = vapply(recs, `[[`, "", "operation"),
  metric = vapply(recs, `[[`, "", "metric"),
  value = vapply(recs, function(r) as.character(r[["value"]]), ""),
  stringsAsFactors = FALSE
)

median_of <- function(data, system, operation, metric) {
  v <- d[["value"]][
    d[["data"]] == data &
      d[["system"]] == system &
      d[["operation"]] == operation &
      d[["metric"]] == metric
  ]
  if (length(v) == 0L) NA_real_ else stats::median(as.numeric(v))
}

seconds <- function(s) {
  ifelse(is.na(s), "-", ifelse(s < 1, sprintf("%.0f ms", s * 1e3), sprintf("%.2f s", s)))
}
megabytes <- function(b) {
  ifelse(is.na(b), "-", sprintf("%.0f MB", b / 1e6))
}

for (data in unique(d[["data"]])) {
  systems <- unique(d[["system"]][d[["data"]] == data])
  table <- data.frame(
    system = systems,
    write = seconds(vapply(systems, median_of, 0, data = data, operation = "write", metric = "wall")),
    read = seconds(vapply(systems, median_of, 0, data = data, operation = "read", metric = "wall")),
    read30 = seconds(vapply(systems, median_of, 0, data = data, operation = "read30", metric = "wall")),
    size = megabytes(vapply(systems, median_of, 0, data = data, operation = "write", metric = "size")),
    read_heap = megabytes(vapply(systems, median_of, 0, data = data, operation = "read", metric = "r_heap_peak")),
    read_rss = megabytes(vapply(systems, median_of, 0, data = data, operation = "read", metric = "rss_peak")),
    stringsAsFactors = FALSE
  )
  cat("\n", data, "\n", sep = "")
  print(table, row.names = FALSE, right = FALSE)
  errors <- d[d[["data"]] == data & d[["metric"]] == "error", ]
  for (i in seq_len(nrow(errors))) {
    cat(
      "  ", errors[["system"]][[i]], " ", errors[["operation"]][[i]], ": ",
      errors[["value"]][[i]], "\n",
      sep = ""
    )
  }
}
