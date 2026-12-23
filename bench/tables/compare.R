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
# Each process runs R8 alone, but in the tier `maps`, one run of each scenario after two untimed runs,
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
# The tier `gate` has the limits of the decision "The limits of a move into the
# core" (R8's decisions, 2026-12-09). With `noise`, the <out>.compare.jsonl of the
# baseline compared with itself, a time passes within the baseline's noise
# (`noise_band()`): the comparison with the build where the work starts. Without
# it, a time passes at most 3% slower, and a call of less than 100 microseconds
# or on a table of 10 rows at most 5% or 0.3 microseconds slower: the comparison
# with the step before. A time beyond its limit runs again alone, in
# `RERUN_ROUNDS` rounds written to <out>.rerun.jsonl, whose medians decide; a
# library compared with itself, which gives `noise`, runs nothing again. A peak of
# resident memory or of R's heap passes at most 1 MiB above the baseline's. With
# `baseline_counted` and `candidate_counted`, libraries of the same two trees
# built with "counted" (install.sh), the allocations pass runs in each, and a
# scenario passes where the candidate makes no more allocations in Rust. A
# scenario that fails gives the exit status 2, and an error of a run 1.
#
# The tier `maps` (`maps_configs()` in matrix.R) times small maps and summaries
# in both libraries beside collapse, `MAPS_RUNS` runs of each scenario in a
# process, and adds collapse's median time and the ratio of the candidate's to
# it. `maps` runs the tables of 10 to 1,000 rows, and `maps=wide` the map over 50
# columns at 10^6 rows. It runs no memory pass.
#
# Arguments are `key=value` pairs: `baseline`, `candidate` (libraries),
# `out` (the stem of <out>.compare.jsonl and <out>.compare.md), `rounds`
# (10), `memory_rounds` (3), `noise`, `baseline_counted`, and
# `candidate_counted` (the tier `gate`), `scenarios` (comma-separated, or "all"), and
# the matrix's keys of run.R, `string_writes` "api" by default; the argument `quick` compares on the tier
# `quick` of matrix.R, the argument `gate` on the tier `gate`, and `maps` on the tier `maps`, with their rounds. Run from the repository root:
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
gate_tier <- "gate" %in% names(ARGS)
maps_tier <- "maps" %in% names(ARGS)
# The systems that a process runs, and the runs of a scenario in it.
systems <- if (maps_tier) MAPS_SYSTEMS else "R8"
runs <- if (maps_tier) MAPS_RUNS else 1L
# An argument `rounds` replaces the rounds of every configuration.
rounds <- if (is.null(arg("rounds"))) NULL else as.integer(arg("rounds"))
memory_rounds <- as.integer(arg("memory_rounds", if (quick || gate_tier) QUICK_MEMORY_ROUNDS else "3"))
scenarios <- list_arg("scenarios", if (maps_tier) paste(MAPS_SCENARIOS, collapse = ",") else "all")
out <- paste0(stem, ".compare.jsonl")
rerun_out <- paste0(stem, ".rerun.jsonl")
dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
noise_file <- arg("noise")
if (!is.null(noise_file)) {
  if (!gate_tier) stop("`noise` is an argument of the tier `gate`")
  noise_file <- normalizePath(noise_file, mustWork = TRUE)
  if (noise_file == normalizePath(out, mustWork = FALSE)) stop("`noise` is the output of this comparison")
}
for (f in c(out, rerun_out)) if (file.exists(f)) file.remove(f)
counted <- c(baseline = arg("baseline_counted"), candidate = arg("candidate_counted"))
if (length(counted)) {
  if (!gate_tier) stop("`baseline_counted` and `candidate_counted` are arguments of the tier `gate`")
  if (length(counted) != 2L) stop("`baseline_counted` and `candidate_counted` are given together")
  counted <- vapply(counted, normalizePath, "", mustWork = TRUE)
}

configs <- if (gate_tier) {
  gate_configs()
} else if (quick) {
  quick_configs()
} else if (maps_tier) {
  maps_configs(wide = identical(arg("maps"), "wide"))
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

alternate <- function(cfg, pass, n, ids = scenarios, to = out) {
  for (r in seq_len(n)) {
    order <- if (r %% 2L == 1L) names(libs) else rev(names(libs))
    for (who in order) {
      run_worker(
        libs[[who]], cfg,
        pass = pass, rounds = runs, label = who, out = to,
        bench_dir = bench_dir, systems = systems, scenarios = ids
      )
    }
  }
}
for (cfg in configs) {
  t0 <- Sys.time()
  alternate(cfg, "time", rounds %||% cfg$rounds %||% 10L)
  if ("memory" %in% cfg$passes) alternate(cfg, "memory", memory_rounds)
  for (who in names(counted)) {
    run_worker(
      counted[[who]], cfg,
      pass = "allocations", rounds = 1L, label = who, out = out,
      bench_dir = bench_dir, systems = "R8", scenarios = scenarios
    )
  }
  message(sprintf("%s: %.0f s", config_name(cfg), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}

# The report.
read_records <- function(path) {
  x <- jsonlite::stream_in(file(path), verbose = FALSE)
  x$string_writes <- x$string_writes %||% "api"
  key <- c("kind", "rows", "columns", "missing", "groups", "key", "threads", "string_writes", "scenario")
  # A member that is null in every record has no column.
  for (k in setdiff(key, names(x))) x[[k]] <- NA
  x$config <- do.call(paste, c(x[key], sep = "|"))
  x
}
values_of <- function(metric, who, config, of = x) {
  of$value[of$metric == metric & of$label == who & of$config == config]
}
records <- read_records(out)
x <- records[records$system == "R8", ]
peer <- records[records$system != "R8", ]
noise <- if (!is.null(noise_file)) read_records(noise_file)
gate_of <- function(rows) if (rows < 1e3) "small" else if (rows >= 1e6) "large" else "none"
time_verdict <- function(a, b, gate) {
  if (gate == "none" || is.na(a) || is.na(b)) return("")
  limit <- if (gate == "small") 1.10 else 1.05
  if (b <= a * limit || b - a <= 1e-6) "pass" else "FAIL"
}
# The rounds of a time that runs again, and the comparisons of a build with
# itself that `noise_band()` draws.
RERUN_ROUNDS <- 30L
NOISE_DRAWS <- 4000L
# The noise of a scenario in `n` rounds: of `NOISE_DRAWS` comparisons of the
# baseline with itself, the ratio of medians that 99% do not exceed. Each
# comparison draws two sets of `n` times, with replacement, from all times of
# the scenario in `noise`.
noise_band <- function(config, n) {
  v <- noise$value[noise$metric == "time" & noise$config == config]
  if (length(v) < 8L) stop("`noise` holds ", length(v), " times of ", config, ", and at least 8 are needed")
  set.seed(1L)
  medians <- function() {
    apply(matrix(sample(v, n * NOISE_DRAWS, TRUE), n), 2L, stats::median)
  }
  unname(stats::quantile(medians() / medians(), 0.99))
}
# The largest ratio of medians that passes in the tier `gate`, of a scenario
# whose baseline's median is `a`, in `n` rounds.
gate_limit <- function(config, a, rows, n) {
  if (!is.null(noise)) return(max(1, noise_band(config, n)))
  if (rows < 1e3 || a < 1e-4) max(1.05, 1 + 3e-7 / a) else 1.03
}
# The comparison of the times of `config` in the records `of`: each median,
# their ratio, the rounds, and the limit of the tier `gate`.
gate_time <- function(config, rows, of) {
  a <- values_of("time", "baseline", config, of)
  b <- values_of("time", "candidate", config, of)
  ma <- stats::median(a)
  mb <- stats::median(b)
  n <- min(length(a), length(b))
  list(baseline = ma, candidate = mb, ratio = mb / ma, rounds = n, limit = gate_limit(config, ma, rows, n))
}
# Whether a peak of the candidate, `b`, is within 1 MiB of the baseline's, `a`,
# by the medians or by the largest readings of the rounds.
gate_peak <- function(a, b) {
  !length(a) || !length(b) ||
    stats::median(b) - stats::median(a) <= 2^20 || max(b) - max(a) <= 2^20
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
rerun <- NULL
if (gate_tier && libs[["baseline"]] != libs[["candidate"]]) {
  first <- x[x$metric == "time" & !duplicated(paste(x$metric, x$config)), ]
  over <- vapply(seq_len(nrow(first)), function(i) {
    t <- gate_time(first$config[[i]], first$rows[[i]], x)
    t$ratio > t$limit
  }, TRUE)
  first <- first[over, ]
  for (cfg in configs) {
    ids <- first$scenario[
      first$kind == cfg$kind & first$rows == cfg$rows & first$columns == cfg$columns &
        first$missing == (cfg$missing == "1") & first$threads == cfg$threads
    ]
    if (!length(ids)) next
    message(sprintf("%s: %s again, in %d rounds", config_name(cfg), toString(ids), RERUN_ROUNDS))
    alternate(cfg, "time", RERUN_ROUNDS, ids, rerun_out)
  }
  if (file.exists(rerun_out)) rerun <- read_records(rerun_out)
}
med <- function(v) if (length(v)) stats::median(v) else NA_real_
top <- function(v) if (length(v)) max(v) else NA_real_
# The allocations that a call of `cf` makes in Rust, in the baseline and in the
# candidate, with the verdict of the tier `gate`; empty where none are counted.
allocations_of <- function(cf) {
  a <- values_of("rust_allocations", "baseline", cf)
  b <- values_of("rust_allocations", "candidate", cf)
  if (!length(a) || !length(b)) return("")
  sprintf("%s (%s, %s)", if (max(b) <= max(a)) "pass" else "FAIL", format(max(a)), format(max(b)))
}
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
  if (gate_tier) {
    of <- if (cf %in% rerun$config) rerun else x
    t <- gate_time(cf, first$rows, of)
    ta <- values_of("time", "baseline", cf, of)
    tb <- values_of("time", "candidate", cf, of)
    paired <- tb[seq_len(t$rounds)] / ta[seq_len(t$rounds)]
    time <- sprintf("%s (limit %.3f, %d rounds)", if (t$ratio <= t$limit) "pass" else "FAIL", t$limit, t$rounds)
    heap <- gate_peak(values_of("r_heap_peak", "baseline", cf), values_of("r_heap_peak", "candidate", cf))
    memory <- if (!length(pa)) "" else if (!gate_peak(pa, pb)) "FAIL" else if (!heap) "FAIL (R's heap)" else "pass"
  } else {
    time <- time_verdict(med(ta), med(tb), gate)
    memory <- memory_verdict(ma, mb, top(pa), top(pb), gate)
  }
  row <- data.frame(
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
    time = time,
    peak_baseline = fmt_mb(ma),
    peak_candidate = fmt_mb(mb),
    peak_ratio = if (is.na(ma) || is.na(mb) || ma <= 0) "" else sprintf("%.3f", mb / ma),
    memory = memory,
    allocations = if (gate_tier) allocations_of(cf) else ""
  )
  if (maps_tier) {
    tc <- med(peer$value[peer$metric == "time" & peer$config == cf])
    row$collapse <- fmt_time(tc)
    row$to_collapse <- sprintf("%.3f", med(tb) / tc)
  }
  row
})
tab <- do.call(rbind, rows)
if (!length(counted)) tab$allocations <- NULL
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
    "- Time: median of %s alternated processes of each library, %d run%s of each scenario in each after two untimed runs; peak memory: median of %d, which fails where the median and the largest reading both exceed the threshold.",
    paste(unique(vapply(configs, function(cfg) as.integer(rounds %||% cfg$rounds %||% 10L), 0L)), collapse = " or "),
    runs, if (runs == 1L) "" else "s", memory_rounds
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
    sum(startsWith(tab$time, "pass")), sum(startsWith(tab$time, "FAIL")),
    sum(startsWith(tab$memory, "pass")), sum(startsWith(tab$memory, "FAIL"))
  ),
  if (length(counted)) {
    sprintf(
      "- Allocations in Rust: %d pass and %d fail.",
      sum(startsWith(tab$allocations, "pass")), sum(startsWith(tab$allocations, "FAIL"))
    )
  },
  if (gate_tier) {
    sprintf(
      "- Limits of time: %s. Scenarios that ran again: %d, in %d rounds.",
      if (is.null(noise)) {
        "3% at 10^6 rows, and 5% or 0.3 us for a call of less than 100 us or on 10 rows"
      } else {
        sprintf("the noise of the baseline in `%s`", noise_file)
      },
      length(unique(rerun$config)), RERUN_ROUNDS
    )
  },
  "",
  paste0("| ", paste(c(
    "Configuration", "Scenario", "Baseline", "Candidate", "Ratio", "Paired ratios", "Time",
    "Peak, MiB (baseline)", "Peak, MiB (candidate)", "Peak ratio", "Memory",
    if (length(counted)) "Allocations in Rust (baseline, candidate)",
    if (maps_tier) c("collapse", "Candidate / collapse")
  ), collapse = " | "), " |"),
  paste0("|", paste(c("---", "---", rep("---:", 5L), rep("---:", 3L), "---", if (length(counted)) "---", if (maps_tier) rep("---:", 2L)), collapse = "|"), "|"),
  apply(tab, 1L, function(r) paste0("| ", paste(r, collapse = " | "), " |"))
)
writeLines(md, paste0(stem, ".compare.md"))
writeLines(md)
if (gate_tier && any(startsWith(c(tab$time, tab$memory, tab$allocations), "FAIL"), size_ratio > 1.10, na.rm = TRUE)) {
  quit(save = "no", status = 2L)
}
