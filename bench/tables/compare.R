# compare.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Compares R8 in two installed libraries, a baseline and a candidate, on the
# scenarios of the benchmark of table operations, against the thresholds of the
# decision "M1 is measured, and the release of 0.7.0 does not wait for it" (R8's
# decisions, 2026-11-29). For each configuration, `rounds` rounds alternate the
# two libraries, each round one time pass of worker.R per library in a fresh
# process, the baseline first in odd rounds and the candidate first in even
# rounds; then `memory_rounds` rounds of the memory pass alternate the same way.
# Each process runs R8 alone, one run of each scenario after two untimed runs,
# which calibrate its calls. The report gives, for each scenario, the median
# time of each library, their ratio, the range of the ratios of the rounds'
# pairs, the median peak resident memory beyond the input of each library and
# their ratio, and a verdict: a table of 10^6 rows or more passes at most 5%
# slower and with at most 5% more peak memory, by the median or by the largest
# of the rounds' peaks (`memory_verdict()`); a call on a table of 10 rows at
# most 10% or 1 microsecond slower; a table of 10^4 rows has no threshold. A
# time within 1 microsecond and a peak within 1 MiB of the baseline pass at
# every size, since the clock and the sampler do not resolve less. The report
# also gives the size of R8's shared object in each library and the seconds of
# its installation from r8-build.json (install.sh), each with a threshold of 10%
# growth; the seconds compare only when both builds started from an empty target
# directory.
#
# Arguments are `key=value` pairs: `baseline`, `candidate` (libraries),
# `out` (the stem of <out>.compare.jsonl and <out>.compare.md), `rounds`
# (10), `memory_rounds` (3), `scenarios` (comma-separated, or "all"), and
# the matrix's keys of run.R, `string_writes` "api" by default; the argument `quick` compares on the tier
# `quick` of matrix.R, with its rounds. Run from the repository root:
# Rscript --vanilla bench/tables/compare.R baseline=<lib> candidate=<lib> out=<stem>.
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

bench_dir <- normalizePath(file.path("bench", "tables"))
source(file.path(bench_dir, "matrix.R"))
libs <- c(baseline = normalizePath(arg("baseline")), candidate = normalizePath(arg("candidate")))
stem <- arg("out")
quick <- "quick" %in% names(ARGS)
# An argument `rounds` replaces the rounds of every configuration.
rounds <- if (is.null(arg("rounds"))) NULL else as.integer(arg("rounds"))
memory_rounds <- as.integer(arg("memory_rounds", if (quick) QUICK_MEMORY_ROUNDS else "3"))
scenarios <- list_arg("scenarios", "all")
out <- paste0(stem, ".compare.jsonl")
dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
if (file.exists(out)) file.remove(out)

configs <- if (quick) {
  quick_configs()
} else {
  bench_configs(
    sizes = as.numeric(list_arg("sizes", "1e4,1e6")),
    columns = as.integer(list_arg("columns", "2,50")),
    missing = list_arg("missing", "0,1"),
    threads = list_arg("threads", "1,default"),
    kinds = list_arg("kinds", "table,small,altrep,summaries,joins,reshape"),
    shapes = list_arg("shapes", paste(JOIN_SHAPES, collapse = ",")),
    string_writes = list_arg("string_writes", "api")
  )
}

alternate <- function(cfg, pass, n) {
  for (r in seq_len(n)) {
    order <- if (r %% 2L == 1L) names(libs) else rev(names(libs))
    for (who in order) {
      run_worker(
        libs[[who]], cfg,
        pass = pass, rounds = 1L, label = who, out = out,
        bench_dir = bench_dir, systems = "R8", scenarios = scenarios
      )
    }
  }
}
for (cfg in configs) {
  t0 <- Sys.time()
  alternate(cfg, "time", rounds %||% cfg$rounds %||% 10L)
  if ("memory" %in% cfg$passes) alternate(cfg, "memory", memory_rounds)
  message(sprintf("%s: %.0f s", config_name(cfg), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}

# The report.
x <- jsonlite::stream_in(file(out), verbose = FALSE)
x$string_writes <- x$string_writes %||% "api"
key <- c("kind", "rows", "columns", "missing", "groups", "key", "threads", "string_writes", "scenario")
x$config <- do.call(paste, c(x[key], sep = "|"))
values_of <- function(metric, who, config) {
  x$value[x$metric == metric & x$label == who & x$config == config]
}
gate_of <- function(rows) if (rows < 1e3) "small" else if (rows >= 1e6) "large" else "none"
time_verdict <- function(a, b, gate) {
  if (gate == "none" || is.na(a) || is.na(b)) return("")
  limit <- if (gate == "small") 1.10 else 1.05
  if (b <= a * limit || b - a <= 1e-6) "pass" else "FAIL"
}
# A peak fails when both the median and the largest of the rounds' readings
# exceed the thresholds. The sampler reads resident memory about every 10 ms,
# so it reads a peak shorter than that in some rounds and not in others, which
# moves the median of a few rounds alone; a high reading of one round moves
# the largest alone.
memory_verdict <- function(a, b, a_max, b_max, gate) {
  if (gate != "large" || is.na(a) || is.na(b)) return("")
  over <- function(a, b) b > a * 1.05 && b - a > 2^20
  if (over(a, b) && over(a_max, b_max)) "FAIL" else "pass"
}
fmt_time <- function(s) {
  if (is.na(s)) return("")
  if (s < 1e-3) sprintf("%.2f us", s * 1e6) else if (s < 1) sprintf("%.3g ms", s * 1e3) else sprintf("%.3g s", s)
}
fmt_mb <- function(b) if (is.na(b)) "" else sprintf("%.1f", b / 2^20)
med <- function(v) if (length(v)) stats::median(v) else NA_real_
top <- function(v) if (length(v)) max(v) else NA_real_
rows <- lapply(unique(x$config), function(cf) {
  first <- x[x$config == cf, ][1L, ]
  ta <- values_of("time", "baseline", cf)
  tb <- values_of("time", "candidate", cf)
  n <- min(length(ta), length(tb))
  paired <- if (n) tb[seq_len(n)] / ta[seq_len(n)] else NA_real_
  pa <- values_of("rss_peak", "baseline", cf)
  pb <- values_of("rss_peak", "candidate", cf)
  ma <- med(pa)
  mb <- med(pb)
  gate <- gate_of(first$rows)
  data.frame(
    configuration = paste0(
      first$kind, " ", format(first$rows, scientific = TRUE),
      if (!is.na(first$columns)) paste0(" x ", first$columns) else "",
      if (isTRUE(first$missing)) ", missing" else "",
      if (!is.na(first$groups)) paste0(", ", format(first$groups, scientific = TRUE), " groups") else "",
      if (!is.na(first$key)) paste0(", ", first$key) else "",
      ", threads ", first$threads,
      if (identical(first$string_writes, "direct")) ", direct string writes" else ""
    ),
    scenario = first$scenario,
    baseline = fmt_time(med(ta)),
    candidate = fmt_time(med(tb)),
    ratio = sprintf("%.3f", med(tb) / med(ta)),
    paired = sprintf("%.2f to %.2f", min(paired), max(paired)),
    time = time_verdict(med(ta), med(tb), gate),
    peak_baseline = fmt_mb(ma),
    peak_candidate = fmt_mb(mb),
    peak_ratio = if (is.na(ma) || is.na(mb) || ma <= 0) "" else sprintf("%.3f", mb / ma),
    memory = memory_verdict(ma, mb, top(pa), top(pb), gate)
  )
})
tab <- do.call(rbind, rows)
build_of <- function(lib) {
  f <- file.path(lib, "r8-build.json")
  b <- if (file.exists(f)) jsonlite::fromJSON(f) else list()
  so <- list.files(file.path(lib, "R8", "libs"), pattern = "^R8\\.(so|dll)$", full.names = TRUE)
  b$shared_object_bytes <- if (length(so)) file.size(so[[1L]]) else NA_real_
  b
}
ba <- build_of(libs[["baseline"]])
bb <- build_of(libs[["candidate"]])
size_ratio <- bb$shared_object_bytes / ba$shared_object_bytes
cold <- identical(ba$target, "cold") && identical(bb$target, "cold")
install_ratio <- if (cold) bb$install_seconds / ba$install_seconds else NA_real_

md <- c(
  "# R8: candidate against baseline",
  "",
  sprintf("- Baseline: `%s` (commit %s).", libs[["baseline"]], ba$commit %||% "unknown"),
  sprintf("- Candidate: `%s` (commit %s).", libs[["candidate"]], bb$commit %||% "unknown"),
  sprintf(
    "- Time: median of %s alternated runs, each in its own process, one run of each scenario after two untimed runs; peak memory: median of %d, which fails where the median and the largest reading both exceed the threshold.",
    paste(unique(vapply(configs, function(cfg) as.integer(rounds %||% cfg$rounds %||% 10L), 0L)), collapse = " or "), memory_rounds
  ),
  sprintf(
    "- Shared object: %s B against %s B, ratio %.3f: %s.",
    format(bb$shared_object_bytes, big.mark = ","), format(ba$shared_object_bytes, big.mark = ","),
    size_ratio, if (size_ratio <= 1.10) "pass" else "FAIL"
  ),
  if (cold) {
    sprintf(
      "- Installation from an empty target directory: %s s against %s s, ratio %.3f: %s.",
      bb$install_seconds, ba$install_seconds, install_ratio, if (install_ratio <= 1.10) "pass" else "FAIL"
    )
  } else {
    "- Installation time: not compared; one build or both reused a target directory."
  },
  sprintf(
    "- Verdicts: %d pass and %d fail of time; %d pass and %d fail of memory.",
    sum(tab$time == "pass"), sum(tab$time == "FAIL"), sum(tab$memory == "pass"), sum(tab$memory == "FAIL")
  ),
  "",
  paste0("| ", paste(c(
    "Configuration", "Scenario", "Baseline", "Candidate", "Ratio", "Paired ratios", "Time",
    "Peak, MiB (baseline)", "Peak, MiB (candidate)", "Peak ratio", "Memory"
  ), collapse = " | "), " |"),
  paste0("|", paste(c("---", "---", rep("---:", 5L), rep("---:", 3L), "---"), collapse = "|"), "|"),
  apply(tab, 1L, function(r) paste0("| ", paste(r, collapse = " | "), " |"))
)
writeLines(md, paste0(stem, ".compare.md"))
writeLines(md)
