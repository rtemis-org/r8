# report.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Prints the tables of one run of the benchmark of table operations from
# <stem>.tables.jsonl: for each configuration, the median time of each
# scenario and system, and the median peak resident memory beyond the input.
# Usage: Rscript bench/tables/report.R <stem>.
# spec: R8/raven#table-benchmarks

stem <- commandArgs(trailingOnly = TRUE)[[1L]]
x <- jsonlite::stream_in(file(paste0(stem, ".tables.jsonl")), verbose = FALSE)
# The runs of each system of R8 with `string_writes` "direct" (matrix.R) as a
# system of their own, named after it.
direct <- function(s) paste0(s, ", direct string writes")
systems <- c("R8", direct("R8"), "R8 column-major", direct("R8 column-major"), "base R", "data.table", "data.table set()", "collapse", "dplyr", "tidyr", "DuckDB", "janitor")
x$string_writes <- x$string_writes %||% "api"
x$string_writes[is.na(x$string_writes)] <- "api"
x$system[x$string_writes == "direct"] <- direct(x$system[x$string_writes == "direct"])
x$config <- paste0(
  x$kind, " ", vapply(x$rows, format, "", scientific = TRUE),
  ifelse(is.na(x$columns), "", paste0(" x ", x$columns)),
  ifelse(x$missing, ", missing", ""),
  ifelse(is.na(x$groups), "", paste0(", ", format(x$groups, scientific = TRUE), " groups")),
  ifelse(is.na(x$key), "", paste0(", ", x$key))
)
fmt_time <- function(s) {
  ifelse(
    is.na(s), "",
    ifelse(s < 1e-3, sprintf("%.1f us", s * 1e6), ifelse(s < 1, sprintf("%.3g ms", s * 1e3), sprintf("%.3g s", s)))
  )
}
cell <- function(d, metric, f) {
  v <- d$value[d$metric == metric]
  if (length(v)) f(stats::median(v)) else ""
}
for (cf in unique(x$config)) {
  cat("\n### ", cf, "\n\n", sep = "")
  d <- x[x$config == cf, ]
  cols <- unlist(lapply(c("1", "default"), function(t) {
    s <- intersect(systems, unique(d$system[d$threads == t]))
    if (length(s)) paste0(s, if (t == "1") " (1)" else " (default)")
  }))
  cat("| Scenario | ", paste(cols, collapse = " | "), " | R8 peak, MiB (1) |\n", sep = "")
  cat("|---|", paste(rep("---:", length(cols) + 1L), collapse = "|"), "|\n", sep = "")
  for (sc in unique(d$scenario)) {
    cells <- vapply(cols, function(cn) {
      t <- if (grepl("\\(1\\)$", cn)) "1" else "default"
      s <- sub(" \\((1|default)\\)$", "", cn)
      cell(d[d$scenario == sc & d$system == s & d$threads == t, ], "time", fmt_time)
    }, "")
    peak <- cell(d[d$scenario == sc & d$system == "R8" & d$threads == "1", ], "rss_peak", function(b) sprintf("%.1f", b / 2^20))
    cat("| ", sc, " | ", paste(cells, collapse = " | "), " | ", peak, " |\n", sep = "")
  }
}
