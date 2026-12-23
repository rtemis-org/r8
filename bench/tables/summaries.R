# summaries.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The summaries of the benchmark of table operations, with the data and the
# calls of bench/summarize.R: grouped summaries of n, mean(x), and sum(y) by
# a key of `groups` groups, of kind "integer", "factor", "string" (a string
# of 8 characters per group), "sparse" (integers spread over a range), or
# "two" (two integer keys); the median and the mean and sum of a column with
# 5% of its cells missing; the size of each row's group and a column of
# arithmetic; the maps of rtemis's tuner, 20 combinations of 10 resamples and
# 3 metrics; the maps of each of `columns` value columns by an integer key
# (kind "map"); and the sweep (kind "sweep"), the summary and the map of the
# mean by a key of 5 groups at each number of rows. `summary_data(cfg)` gives
# the data `D` of a configuration of kind "summary" (by key),
# "summary_missing", "summary_rows", "tuner", "map", or "sweep", and
# `summary_scenarios(cfg)` its scenarios, with the systems that summarize.R
# runs at its size: dplyr up to 10^4 groups, and base R for an integer key up
# to 10^5 groups.
#
# Every scenario of a grouped result returns one row per group, ordered by the
# key, with the key's columns first: a data frame, a data.table, a tibble, or
# a raven. Missing values propagate unless the call states `na.rm = TRUE`, so
# collapse, whose default is `na.rm = TRUE`, states `na.rm` in each call. The
# worker checks that the systems agree (`agree`, scenarios.R) before it times
# them. "R8 R body" and "R8 Rust body" map a typed function whose body is R
# code and one whose body is in Rust, the function `spread()` of the package
# r8benchR (bench/r8bench/), which install.sh installs beside R8; the maps of
# the body in R take `verbosity = 0L`, which silences the note that the body
# runs in R.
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
  } else if (cfg$kind == "tuner") {
    set.seed(4L)
    d <- data.frame(
      combo = rep(1:20, each = 10L),
      auc = stats::runif(200L),
      balanced_accuracy = stats::runif(200L),
      brier = stats::runif(200L)
    )
  } else if (cfg$kind == "map") {
    set.seed(5L)
    d <- data.frame(k = sample.int(g, n, TRUE))
    for (j in seq_len(cfg$columns)) d[[paste0("v", j)]] <- stats::rnorm(n)
  } else {
    set.seed(6L)
    d <- data.frame(k = sample.int(g, n, TRUE), x = stats::rnorm(n), y = stats::runif(n))
    D$by <- "k"
  }
  if (cfg$kind %in% c("tuner", "map")) {
    op <- options(r8.namespace = "benchtables")
    D$spread <- R8::new_function(
      "spread",
      function(x = R8::arg(R8::type_vec(R8::type_double()))) max(x) - min(x),
      return_type = R8::type_double()
    )
    options(op)
    if (requireNamespace("r8benchR", quietly = TRUE)) {
      D$spread_rust <- getExportedValue("r8benchR", "spread")
    }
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

# The systems of n, mean(x), and sum(y) by the key `D$by`, at `g` groups and
# a key of kind `key`.
by_key_systems <- function(g, key) {
  s <- list(
    R8 = sys(function(D, S) {
      R8::r8summarize(
        D$v,
        R8::calcs(n = n(), mx = mean(x), sy = sum(y)),
        by = D$by
      )
    }),
    data.table = sys(function(D, S) {
      by <- D$by
      D$dt[, list(n = .N, mx = mean(x), sy = sum(y)), keyby = by]
    }),
    collapse = sys(function(D, S) {
      by <- D$by
      fsummarise(fgroup_by(D$d, by), n = GRPN(), mx = fmean(x, na.rm = FALSE), sy = fsum(y, na.rm = FALSE))
    })
  )
  if (g <= 1e4) {
    s$dplyr <- sys(function(D, S) {
      dplyr::summarise(
        dplyr::group_by(D$d, dplyr::pick(dplyr::all_of(D$by))),
        n = dplyr::n(), mx = mean(x), sy = sum(y), .groups = "drop"
      )
    })
  }
  if (key == "integer" && g <= 1e5) {
    s$`base R` <- sys(function(D, S) {
      n <- tabulate(D$d$k)
      present <- n > 0L
      data.frame(
        k = which(present),
        n = n[present],
        mx = as.vector(tapply(D$d$x, D$d$k, mean)),
        sy = as.vector(tapply(D$d$y, D$d$k, sum))
      )
    })
  }
  s$DuckDB <- sys(function(D, S) {
    keys <- paste(D$by, collapse = ", ")
    DBI::dbGetQuery(D$con, sprintf(
      "select %s, count(*) n, avg(x) mx, sum(y) sy from d group by %s order by %s",
      keys, keys, keys
    ))
  })
  s
}

# The query of DuckDB that applies `fn`, a format of one column's name, to each
# value column of `D$d` by its key `k`, each result named by its column.
map_query <- function(D, fn) {
  v <- names(D$d)[-1L]
  paste0(
    "select k, ", paste(sprintf(fn, v), v, collapse = ", "),
    " from d group by k order by k"
  )
}

# The scenario of the mean of each value column of `D$d` by its key `k`, at
# `g` groups.
map_mean <- function(g) {
  s <- list(
    R8 = sys(function(D, S) R8::r8map(D$v, R8::calc(mean(R8::each())), by = "k")),
    data.table = sys(function(D, S) D$dt[, lapply(.SD, mean), keyby = k]),
    collapse = sys(function(D, S) fmean(fgroup_by(D$d, k), na.rm = FALSE)),
    `base R` = sys(function(D, S) {
      s <- rowsum(D$d[-1L], D$d$k)
      n <- tabulate(D$d$k)
      data.frame(k = as.integer(rownames(s)), s / n[n > 0L], row.names = NULL)
    }),
    DuckDB = sys(function(D, S) DBI::dbGetQuery(D$con, S$sql), before = function(D, S) S$sql <- map_query(D, "avg(%s)"))
  )
  if (g <= 1e4) {
    s$dplyr <- sys(function(D, S) {
      dplyr::summarise(dplyr::group_by(D$d, k), dplyr::across(dplyr::everything(), mean))
    })
  }
  scenario("map_mean", "summaries", "The mean of each value column by a key", systems = s, agree = TRUE)
}

summary_scenarios <- function(cfg) {
  g <- cfg$groups
  if (cfg$kind == "summary") {
    return(list(scenario(
      "summary_by_key",
      "summaries",
      sprintf("n, mean, and sum by a key: %s, %s groups", cfg$key, format(g, big.mark = ",", scientific = FALSE)),
      systems = by_key_systems(g, cfg$key),
      agree = TRUE
    )))
  }
  if (cfg$kind == "sweep") {
    return(list(
      scenario(
        "summary_by_key",
        "summaries",
        "n, mean, and sum by a key of 5 groups",
        systems = by_key_systems(g, "integer"),
        agree = TRUE
      ),
      map_mean(g)
    ))
  }
  if (cfg$kind == "map") {
    median_systems <- list(
      R8 = sys(function(D, S) R8::r8map(D$v, R8::calc(median(R8::each())), by = "k")),
      data.table = sys(function(D, S) D$dt[, lapply(.SD, median), keyby = k]),
      collapse = sys(function(D, S) fmedian(fgroup_by(D$d, k), na.rm = FALSE)),
      `base R` = sys(function(D, S) stats::aggregate(D$d[-1L], D$d["k"], FUN = stats::median)),
      DuckDB = sys(function(D, S) DBI::dbGetQuery(D$con, S$sql), before = function(D, S) S$sql <- map_query(D, "median(%s)"))
    )
    spread_systems <- list(
      R8 = sys(function(D, S) {
        R8::r8map(D$v, R8::calc(max(R8::each()) - min(R8::each())), by = "k")
      }),
      `R8 R body` = sys(function(D, S) R8::r8map(D$v, D$spread, by = "k", verbosity = 0L)),
      `R8 Rust body` = sys(function(D, S) R8::r8map(D$v, D$spread_rust, by = "k")),
      data.table = sys(function(D, S) D$dt[, lapply(.SD, function(x) max(x) - min(x)), keyby = k]),
      collapse = sys(function(D, S) {
        g <- GRP(D$d$k)
        v <- D$d[-1L]
        data.frame(
          k = g$groups[[1L]],
          fmax(v, g, na.rm = FALSE, use.g.names = FALSE) - fmin(v, g, na.rm = FALSE, use.g.names = FALSE)
        )
      }),
      `base R` = sys(function(D, S) {
        stats::aggregate(D$d[-1L], D$d["k"], FUN = function(x) max(x) - min(x))
      }),
      DuckDB = sys(function(D, S) DBI::dbGetQuery(D$con, S$sql), before = function(D, S) S$sql <- map_query(D, "max(%1$s) - min(%1$s)"))
    )
    if (g <= 1e4) {
      median_systems$dplyr <- sys(function(D, S) {
        dplyr::summarise(dplyr::group_by(D$d, k), dplyr::across(dplyr::everything(), stats::median))
      })
      spread_systems$dplyr <- sys(function(D, S) {
        dplyr::summarise(dplyr::group_by(D$d, k), dplyr::across(dplyr::everything(), function(x) max(x) - min(x)))
      })
    }
    return(list(
      map_mean(g),
      scenario("map_median", "summaries", "The median of each value column by a key", systems = median_systems, agree = TRUE),
      scenario(
        "map_spread",
        "summaries",
        "A function of the user's, max(x) - min(x), of each value column by a key",
        systems = spread_systems,
        agree = TRUE
      )
    ))
  }
  if (cfg$kind == "summary_missing") {
    return(list(
      scenario(
        "summary_median_missing",
        "summaries",
        "Median by a key, 5% missing, na.rm",
        systems = list(
          R8 = sys(function(D, S) {
            R8::r8summarize(D$v, R8::calcs(m = median(x, na.rm = TRUE)), by = "k")
          }),
          data.table = sys(function(D, S) D$dt[, list(m = median(x, na.rm = TRUE)), keyby = k]),
          collapse = sys(function(D, S) fsummarise(fgroup_by(D$d, k), m = fmedian(x, na.rm = TRUE)))
        ),
        agree = TRUE
      ),
      scenario(
        "summary_mean_sum_strict",
        "summaries",
        "Mean and sum by a key, 5% missing, missing propagates",
        systems = list(
          R8 = sys(function(D, S) {
            R8::r8summarize(D$v, R8::calcs(m = mean(x), s = sum(x)), by = "k")
          }),
          data.table = sys(function(D, S) D$dt[, list(m = mean(x), s = sum(x)), keyby = k]),
          collapse = sys(function(D, S) {
            fsummarise(fgroup_by(D$d, k), m = fmean(x, na.rm = FALSE), s = fsum(x, na.rm = FALSE))
          })
        ),
        agree = TRUE
      ),
      scenario(
        "summary_mean_sum_na_rm",
        "summaries",
        "Mean and sum by a key, 5% missing, na.rm",
        systems = list(
          R8 = sys(function(D, S) {
            R8::r8summarize(
              D$v,
              R8::calcs(m = mean(x, na.rm = TRUE), s = sum(x, na.rm = TRUE)),
              by = "k"
            )
          }),
          data.table = sys(function(D, S) {
            D$dt[, list(m = mean(x, na.rm = TRUE), s = sum(x, na.rm = TRUE)), keyby = k]
          }),
          collapse = sys(function(D, S) {
            fsummarise(fgroup_by(D$d, k), m = fmean(x, na.rm = TRUE), s = fsum(x, na.rm = TRUE))
          })
        ),
        agree = TRUE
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
          R8 = sys(function(D, S) R8::r8set(D$v, R8::calcs(nk = n()), by = "k")),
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
          R8 = sys(function(D, S) R8::r8set(D$v, R8::calcs(bmi = w / h^2))),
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
        R8 = sys(function(D, S) R8::r8map(D$v, R8::calc(mean(R8::each())), by = "combo")),
        data.table = sys(function(D, S) D$dt[, lapply(.SD, mean), keyby = combo]),
        collapse = sys(function(D, S) fmean(fgroup_by(D$d, combo), na.rm = FALSE)),
        `base R` = sys(function(D, S) stats::aggregate(D$d[-1L], D$d["combo"], FUN = mean))
      ),
      agree = TRUE
    ),
    scenario(
      "tuner_median",
      "summaries",
      "The tuner: the median of each metric by combination",
      systems = list(
        R8 = sys(function(D, S) R8::r8map(D$v, R8::calc(median(R8::each())), by = "combo")),
        data.table = sys(function(D, S) D$dt[, lapply(.SD, median), keyby = combo]),
        collapse = sys(function(D, S) fmedian(fgroup_by(D$d, combo), na.rm = FALSE))
      ),
      agree = TRUE
    ),
    scenario(
      "tuner_typed",
      "summaries",
      "The tuner: a typed function, max(x) - min(x), by combination",
      systems = list(
        `R8 R body` = sys(function(D, S) R8::r8map(D$v, D$spread, by = "combo", verbosity = 0L)),
        `R8 Rust body` = sys(function(D, S) R8::r8map(D$v, D$spread_rust, by = "combo")),
        data.table = sys(function(D, S) D$dt[, lapply(.SD, function(x) max(x) - min(x)), keyby = combo])
      ),
      agree = TRUE
    ),
    scenario(
      "tuner_call",
      "summaries",
      "The tuner: the typed function as a word of calc(), by combination",
      systems = list(
        `R8 R body` = sys(function(D, S) {
          spread <- D$spread
          R8::r8map(D$v, R8::calc(spread(R8::each())), by = "combo", verbosity = 0L)
        }),
        `R8 Rust body` = sys(function(D, S) {
          spread <- D$spread_rust
          R8::r8map(D$v, R8::calc(spread(R8::each())), by = "combo")
        })
      ),
      agree = TRUE
    )
  )
}
