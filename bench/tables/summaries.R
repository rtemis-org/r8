# summaries.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The summaries of the benchmark of table operations, with the data and the
# calls of bench/summarize.R: grouped summaries of n, mean(x), and sum(y) by
# a key of `groups` groups, of kind "integer", "factor", "string" (a string
# of 8 characters per group), "sparse" (integers spread over a range), or
# "two" (two integer keys); the median and the mean and sum of a column with
# 5% of its cells missing; the size of each row's group and a column of
# arithmetic; and the maps of rtemis's tuner, 20 combinations of 10
# resamples and 3 metrics. `summary_data(cfg)` gives the data `D` of a
# configuration of kind "summary" (by key), "summary_missing",
# "summary_rows", or "tuner", and `summary_scenarios(cfg)` its scenarios,
# with the systems that summarize.R runs at its size: dplyr up to 10^4
# groups, and base R for an integer key up to 10^5 groups.
# spec: R8/raven#table-benchmarks

summary_data <- function(cfg, with_duckdb = FALSE) {
  D <- new.env()
  n <- cfg$rows
  g <- cfg$groups
  if (cfg$kind == "summary") {
    set.seed(1L)
    k <- sample.int(g, n, TRUE)
    d <- data.frame(x = stats::rnorm(n), y = stats::runif(n))
    D$by <- "k"
    switch(
      cfg$key,
      integer = d$k <- k,
      factor = d$k <- factor(k),
      string = d$k <- sprintf("g%07d", k),
      sparse = d$k <- k * 104729L,
      two = {
        d$k <- k %% 100L
        d$j <- k %/% 100L
        D$by <- c("k", "j")
      }
    )
  } else if (cfg$kind == "summary_missing") {
    set.seed(2L)
    d <- data.frame(k = sample.int(g, n, TRUE), x = stats::rnorm(n))
    d$x[sample.int(n, n %/% 20L)] <- NA
  } else if (cfg$kind == "summary_rows") {
    set.seed(3L)
    d <- data.frame(k = sample.int(g, n, TRUE), w = stats::runif(n, 40, 120), h = stats::runif(n, 1.4, 2))
  } else {
    set.seed(4L)
    d <- data.frame(
      combo = rep(1:20, each = 10L),
      auc = stats::runif(200L),
      balanced_accuracy = stats::runif(200L),
      brier = stats::runif(200L)
    )
    op <- options(r8.namespace = "bench")
    D$spread <- R8::new_function(
      "spread",
      function(x = R8::arg(R8::type_vec(R8::type_double()))) max(x) - min(x),
      return_type = R8::type_double()
    )
    options(op)
  }
  D$d <- d
  D$v <- R8::r8to_raven(d)
  D$dt <- shared_data_table(d)
  if (with_duckdb) {
    # A temporary home: DuckDB writes nothing under ~/.duckdb.
    D$con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
    duckdb::duckdb_register(D$con, "d", d)
    if (identical(cfg$threads, "1")) invisible(DBI::dbExecute(D$con, "SET threads TO 1"))
  }
  D
}

summary_scenarios <- function(cfg) {
  g <- cfg$groups
  if (cfg$kind == "summary") {
    s <- list(
      R8 = sys(function(D, S) {
        R8::r8summarize(
          D$v,
          list(n = R8::calc(n()), mx = R8::calc(mean(x)), sy = R8::calc(sum(y))),
          by = D$by
        )
      }),
      data.table = sys(function(D, S) {
        by <- D$by
        D$dt[, list(n = .N, mx = mean(x), sy = sum(y)), keyby = by]
      }),
      collapse = sys(function(D, S) {
        by <- D$by
        fsummarise(fgroup_by(D$d, by), n = fnobs(x), mx = fmean(x), sy = fsum(y))
      })
    )
    if (g <= 1e4) {
      s$dplyr <- sys(function(D, S) {
        dplyr::summarise(D$d, n = dplyr::n(), mx = mean(x), sy = sum(y), .by = dplyr::all_of(D$by))
      })
    }
    if (cfg$key == "integer" && g <= 1e5) {
      s$`base R` <- sys(function(D, S) {
        list(tapply(D$d$x, D$d$k, mean), tapply(D$d$y, D$d$k, sum), tabulate(D$d$k))
      })
    }
    s$DuckDB <- sys(function(D, S) {
      keys <- paste(D$by, collapse = ", ")
      DBI::dbGetQuery(D$con, sprintf(
        "select %s, count(*) n, avg(x) mx, sum(y) sy from d group by %s order by %s",
        keys, keys, keys
      ))
    })
    return(list(scenario(
      "summary_by_key",
      "summaries",
      sprintf("n, mean, and sum by a key: %s, %s groups", cfg$key, format(g, big.mark = ",", scientific = FALSE)),
      systems = s
    )))
  }
  if (cfg$kind == "summary_missing") {
    return(list(
      scenario(
        "summary_median_missing",
        "summaries",
        "Median by a key, 5% missing, na.rm",
        systems = list(
          R8 = sys(function(D, S) {
            R8::r8summarize(D$v, list(m = R8::calc(median(x, na.rm = TRUE))), by = "k")
          }),
          data.table = sys(function(D, S) D$dt[, list(m = median(x, na.rm = TRUE)), keyby = k]),
          collapse = sys(function(D, S) fmedian(D$d$x, D$d$k))
        )
      ),
      scenario(
        "summary_mean_sum_strict",
        "summaries",
        "Mean and sum by a key, 5% missing, missing propagates",
        systems = list(
          R8 = sys(function(D, S) {
            R8::r8summarize(D$v, list(m = R8::calc(mean(x)), s = R8::calc(sum(x))), by = "k")
          }),
          data.table = sys(function(D, S) D$dt[, list(m = mean(x), s = sum(x)), keyby = k]),
          collapse = sys(function(D, S) {
            fsummarise(fgroup_by(D$d, k), m = fmean(x, na.rm = FALSE), s = fsum(x, na.rm = FALSE))
          })
        )
      ),
      scenario(
        "summary_mean_sum_na_rm",
        "summaries",
        "Mean and sum by a key, 5% missing, na.rm",
        systems = list(
          R8 = sys(function(D, S) {
            R8::r8summarize(
              D$v,
              list(m = R8::calc(mean(x, na.rm = TRUE)), s = R8::calc(sum(x, na.rm = TRUE))),
              by = "k"
            )
          }),
          data.table = sys(function(D, S) {
            D$dt[, list(m = mean(x, na.rm = TRUE), s = sum(x, na.rm = TRUE)), keyby = k]
          }),
          collapse = sys(function(D, S) fsummarise(fgroup_by(D$d, k), m = fmean(x), s = fsum(x)))
        )
      )
    ))
  }
  if (cfg$kind == "summary_rows") {
    return(list(
      scenario(
        "rows_group_size",
        "summaries",
        "The size of each row's group",
        systems = list(
          R8 = sys(function(D, S) R8::r8set(D$v, list(nk = R8::calc(n())), by = "k")),
          data.table = sys(
            function(D, S) D$dt[, nk := .N, by = k],
            after = function(D, S) D$dt[, nk := NULL]
          ),
          dplyr = sys(function(D, S) dplyr::mutate(D$d, nk = dplyr::n(), .by = "k")),
          `base R` = sys(function(D, S) stats::ave(seq_len(nrow(D$d)), D$d$k, FUN = length))
        )
      ),
      scenario(
        "rows_bmi",
        "summaries",
        "A column of arithmetic, w / h^2",
        systems = list(
          R8 = sys(function(D, S) R8::r8set(D$v, list(bmi = R8::calc(w / h^2)))),
          `base R` = sys(function(D, S) D$d$w / D$d$h^2),
          data.table = sys(
            function(D, S) D$dt[, bmi := w / h^2],
            after = function(D, S) D$dt[, bmi := NULL]
          )
        )
      )
    ))
  }
  list(
    scenario(
      "tuner_mean",
      "summaries",
      "The tuner: the mean of each metric by combination",
      systems = list(
        R8 = sys(function(D, S) R8::r8map(D$v, R8::calc(mean(col())), by = "combo")),
        data.table = sys(function(D, S) D$dt[, lapply(.SD, mean), keyby = combo]),
        collapse = sys(function(D, S) fmean(D$d[-1L], D$d$combo)),
        `base R` = sys(function(D, S) stats::aggregate(D$d[-1L], D$d["combo"], FUN = mean))
      )
    ),
    scenario(
      "tuner_median",
      "summaries",
      "The tuner: the median of each metric by combination",
      systems = list(
        R8 = sys(function(D, S) R8::r8map(D$v, R8::calc(median(col())), by = "combo")),
        data.table = sys(function(D, S) D$dt[, lapply(.SD, median), keyby = combo]),
        collapse = sys(function(D, S) fmedian(D$d[-1L], D$d$combo))
      )
    ),
    scenario(
      "tuner_typed",
      "summaries",
      "The tuner: a typed function of R, max(x) - min(x), by combination",
      systems = list(
        R8 = sys(function(D, S) R8::r8map(D$v, D$spread, by = "combo")),
        data.table = sys(function(D, S) D$dt[, lapply(.SD, function(x) max(x) - min(x)), keyby = combo])
      )
    ),
    scenario(
      "tuner_call",
      "summaries",
      "The tuner: the typed function as a word of calc(), by combination",
      systems = list(
        R8 = sys(function(D, S) {
          spread <- D$spread
          R8::r8map(D$v, R8::calc(spread(col())), by = "combo")
        })
      )
    )
  )
}
