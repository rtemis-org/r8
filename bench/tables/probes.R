# probes.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Probes of the work that each system of the grouped summaries and maps does,
# with the calls of summaries.R, on data whose exact results are known: the
# accumulation of sums and means, whether a result is the same on one thread
# and on several, and the value of a group with a missing cell or a `NaN`.
# The report's notes on each system's work cite the output. Run from the
# repository root: Rscript bench/tables/probes.R [library]; the library, such
# as the one of install.sh, holds R8 and r8benchR.
# spec: R8/raven#table-benchmarks

args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 1L) .libPaths(c(args[[1L]], .libPaths()))
BENCH_DIR <- file.path("bench", "tables")
source(file.path(BENCH_DIR, "data.R"))
source(file.path(BENCH_DIR, "scenarios.R"))
source(file.path(BENCH_DIR, "summaries.R"))
suppressPackageStartupMessages({
  library(R8)
  library(collapse)
})

# The data `D` of the data frame `d`, keyed by `k`, as summary_data() builds
# it, with DuckDB on `threads` threads.
probe_data <- function(d, threads = "1") {
  D <- new.env()
  D$by <- "k"
  D$d <- d
  D$v <- R8::r8to_raven(d)
  D$dt <- shared_data_table(d)
  D$con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  duckdb::duckdb_register(D$con, "d", d)
  if (identical(threads, "1")) invisible(DBI::dbExecute(D$con, "SET threads TO 1"))
  D
}

# The result of a system's entry: its run between its `before` and `after`.
run_entry <- function(e, D) {
  S <- new.env()
  if (!is.null(e$before)) e$before(D, S)
  r <- as.data.frame(e$run(D, S))
  if (!is.null(e$after)) e$after(D, S)
  r
}

# A value as text, with R's missing value and NaN apart.
cell_text <- function(v) {
  if (is.nan(v)) "NaN" else if (is.na(v)) "NA" else sprintf("%.17g", v)
}

# Each system's value of the column `col` of the result of `systems` on `D`,
# one row per group, beside `want`.
probe_table <- function(systems, D, col, want) {
  out <- lapply(names(systems), function(s) {
    r <- run_entry(systems[[s]], D)
    v <- r[[if (col %in% names(r)) col else 2L]]
    vapply(v, cell_text, "")
  })
  m <- do.call(cbind, out)
  colnames(m) <- names(systems)
  cbind(want = vapply(want, cell_text, ""), m)
}

set_threads <- function(n, D) {
  options(r8.n_threads = n)
  data.table::setDTthreads(n)
  invisible(DBI::dbExecute(D$con, sprintf("SET threads TO %d", n)))
}

cat("R ", R.version$major, ".", R.version$minor, ", ", R.version$platform, "; long double of ", .Machine$sizeof.longdouble, " bytes\n", sep = "")
for (p in c("R8", "data.table", "collapse", "dplyr", "duckdb")) {
  cat(p, as.character(utils::packageVersion(p)), "\n")
}

# 1. Sums and means. Group 1: 1e16, 1, -1e16, 1, whose sum is 2 and mean 0.5.
# Group 2: 1, then 1000 times 2^-53, whose sum is 1 + 500 * 2^-52; a double
# accumulation rounds each addition of 2^-53 to 1 back to 1. Group 3: the
# cells of group 1 in another order, 1, 1, 1e16, -1e16.
g1 <- c(1e16, 1, -1e16, 1)
g2 <- c(1, rep(2^-53, 1000L))
g3 <- c(1, 1, 1e16, -1e16)
d <- data.frame(k = rep(1:3, c(length(g1), length(g2), length(g3))), x = c(g1, g2, g3), y = c(g1, g2, g3))
D <- probe_data(d)
sums <- c(2, 1 + 500 * 2^-52, 2)
means <- c(0.5, (1 + 500 * 2^-52) / length(g2), 0.5)
cat("\n1. sum(y) by k, the exact sums in `want`\n")
print(noquote(probe_table(by_key_systems(3, "integer"), D, "sy", sums)))
cat("\n1. mean(x) by k, the exact means in `want`\n")
print(noquote(probe_table(by_key_systems(3, "integer"), D, "mx", means)))
cat("\n1. r8map() of the mean, and the others' maps of it\n")
print(noquote(probe_table(map_mean(3)$systems, D, "x", means)))

# 2. The same sums on one thread and on several: 10^7 cells of magnitudes from
# 10^-8 to 10^8 in 1,000 groups, each system's sum on 1 thread, 3 times on 4
# threads, and twice on every core.
set.seed(8L)
n <- 1e7
d <- data.frame(k = sample.int(1000L, n, TRUE), x = stats::rnorm(n), y = stats::rnorm(n) * 10^sample(-8:8, n, TRUE))
D <- probe_data(d, threads = "default")
threaded <- by_key_systems(1000, "integer")[c("R8", "data.table", "DuckDB")]
cores <- parallel::detectCores()
cat("\n2. sum(y) by k of 10^7 cells: the distinct results of 6 runs, on 1, 4, 4, 4,", cores, "and", cores, "threads\n")
for (s in names(threaded)) {
  results <- lapply(c(1L, 4L, 4L, 4L, cores, cores), function(t) {
    set_threads(t, D)
    run_entry(threaded[[s]], D)$sy
  })
  cat(sprintf("%-10s %d distinct\n", s, length(unique(results))))
}
set_threads(1L, D)

# 3. Missing cells and NaN without na.rm: a group of 1 and NaN, of 1 and NA,
# of NA then NaN, and of NaN then NA.
d <- data.frame(k = rep(1:4, each = 2L), x = c(1, NaN, 1, NA, NA, NaN, NaN, NA), y = c(1, NaN, 1, NA, NA, NaN, NaN, NA))
D <- probe_data(d)
cat("\n3. mean(x) by k: groups (1, NaN), (1, NA), (NA, NaN), (NaN, NA)\n")
print(noquote(probe_table(by_key_systems(4, "integer"), D, "mx", c(NaN, NA, NA, NA))))
cat("\n3. sum(y) by k\n")
print(noquote(probe_table(by_key_systems(4, "integer"), D, "sy", c(NaN, NA, NA, NA))))
med <- summary_scenarios(list(kind = "map", groups = 4, rows = 8, columns = 2L))
med <- med[[which(vapply(med, function(s) s$id, "") == "map_median")]]$systems
cat("\n3. the median of x by k\n")
print(noquote(probe_table(med, D, "x", c(NaN, NA, NA, NA))))

# 4. Joins: the order of the rows of a left join of x, whose keys are 3, 1,
# and 2, and whether a missing key of x matches a missing key of y.
source(file.path(BENCH_DIR, "joins.R"))
x <- data.frame(k = c(3L, 1L, 2L, NA), a = c(30, 10, 20, 0))
y <- data.frame(k = c(1L, 2L, 3L, NA), c = c(1, 2, 3, -1))
J <- new.env()
J$x <- x
J$y <- y
J$vx <- R8::r8to_raven(x)
J$vy <- R8::r8to_raven(y)
J$dtx <- shared_data_table(x)
J$dty <- shared_data_table(y)
J$relationship <- "many_to_one"
J$dplyr_relationship <- "many-to-one"
J$validate <- "m:1"
J$multiple <- FALSE
J$con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
duckdb::duckdb_register(J$con, "x", x)
duckdb::duckdb_register(J$con, "y", y)
left <- join_scenarios(list(kind = "join", rows = 4, columns = 0L, key = "match100"))
left <- left[[which(vapply(left, function(s) s$id, "") == "join_left")]]$systems
cat("\n4. left join of x (keys 3, 1, 2, NA) to y (keys 1, 2, 3, NA): the keys of the result in order, and the y column of the row of the missing key\n")
for (s in names(left)) {
  r <- as.data.frame(run_entry(left[[s]], J))
  na_row <- which(is.na(r$k))
  cat(sprintf("%-10s keys %-14s y of NA key: %s\n", s, paste(r$k, collapse = " "), paste(vapply(r$c[na_row], cell_text, ""), collapse = " ")))
}
