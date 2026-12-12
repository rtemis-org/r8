# joins.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The joins of the benchmark of table operations: a table `x` of `cfg$rows`
# rows, visits with a key `k`, a double `a`, and an integer `b`, joined by
# `k` to a table `y` of patients with the key `k`, a double `c`, and an
# integer `e`. The shape, `cfg$key`, one of `JOIN_SHAPES` (matrix.R), sets
# the keys:
#
# - "match100": `y` of n / 10 rows, each key once, and the keys of `x` drawn
#   from them at random, so every row of `x` matches one row.
# - "match50" and "match0": half of the rows of `x`, and none, match.
# - "sorted": "match100" with the keys of `x` in increasing order.
# - "repeat10": each key of `y` 10 times, so each row of `x` matches 10 rows
#   and the result has 10 n rows.
# - "skew": the keys of `y` drawn with a probability proportional to 1 / k,
#   10 rows a key on average, so a few keys repeat thousands of times; the
#   result has 10 n rows.
# - "ylarge": `y` of 10 n rows, each key once.
# - "text": "match100" with keys of texts of 8 characters, and a column of
#   texts in `y`.
# - "text_native": "text" with keys that begin with a character outside
#   ASCII, in the native encoding, as `readLines()` and `read.csv()` give them
#   in a UTF-8 session, and the first key of `x` in Latin-1.
# - "wide": "match100" with `cfg$columns` doubles in each table beside the
#   key, `a1`, `a2`, ... in `x` and `c1`, `c2`, ... in `y`; the left join
#   alone runs.
#
# A table of 10 rows joins one of 5, by the shape "match100".
# `join_data(cfg)` gives the data `D`: the data frames `x` and `y`, the
# ravens `vx` and `vy`, the data.tables `dtx` and `dty`, the relationship of
# the shape in the vocabulary of each system that checks it, and, with
# DuckDB, a connection with `x` and `y` registered. `join_scenarios(cfg)`
# gives the scenarios: a left join, an inner join, and the left join by
# data.table's merge(). Each system writes the join as its users write it,
# with the check of the relationship where it has one.
# spec: R8/raven#table-benchmarks

join_data <- function(cfg, with_duckdb = FALSE) {
  D <- new.env()
  n <- cfg$rows
  shape <- cfg$key
  set.seed(11L)
  m <- if (n < 1e3) 5L else if (shape == "ylarge") 10L * n else n %/% 10L
  # The keys of `y`, and `u`, the range of the keys of `x` that match.
  if (shape == "repeat10") {
    u <- m %/% 10L
    yk <- sample(rep(seq_len(u), each = 10L))
  } else if (shape == "skew") {
    u <- m %/% 10L
    yk <- sample.int(u, m, TRUE, prob = 1 / seq_len(u))
  } else {
    u <- m
    yk <- sample.int(m)
  }
  xk <- sample.int(u, n, TRUE)
  if (shape == "match50") {
    half <- sample.int(n, n %/% 2L)
    xk[half] <- xk[half] + u
  } else if (shape == "match0") {
    xk <- xk + u
  } else if (shape == "sorted") {
    xk <- sort(xk)
  }
  if (shape == "wide") {
    w <- cfg$columns
    x <- data.frame(k = xk, stats::setNames(as.data.frame(matrix(stats::rnorm(n * w), n, w)), paste0("a", seq_len(w))))
    y <- data.frame(k = yk, stats::setNames(as.data.frame(matrix(stats::rnorm(m * w), m, w)), paste0("c", seq_len(w))))
  } else {
    x <- data.frame(k = xk, a = stats::rnorm(n), b = sample.int(1000L, n, TRUE))
    y <- data.frame(k = yk, c = stats::rnorm(length(yk)), e = sample.int(1000L, length(yk), TRUE))
  }
  if (shape %in% c("text", "text_native")) {
    x$k <- sprintf("p%07d", x$k)
    y$k <- sprintf("p%07d", y$k)
    y$s <- sprintf("ward%03d", sample.int(100L, nrow(y), TRUE))
  }
  if (shape == "text_native") {
    native <- function(k) {
      k <- paste0("\u00e9", substring(k, 2L))
      Encoding(k) <- "unknown"
      k
    }
    x$k <- native(x$k)
    y$k <- native(y$k)
    x$k[1L] <- iconv(x$k[1L], "UTF-8", "latin1")
  }
  D$x <- x
  D$y <- y
  D$vx <- R8::r8to_raven(x)
  D$vy <- R8::r8to_raven(y)
  D$dtx <- shared_data_table(x)
  D$dty <- shared_data_table(y)
  many <- shape %in% c("repeat10", "skew")
  D$relationship <- if (many) "many_to_many" else "many_to_one"
  D$dplyr_relationship <- if (many) "many-to-many" else "many-to-one"
  D$validate <- if (many) "m:m" else "m:1"
  D$multiple <- many
  if (with_duckdb) {
    # A temporary home: DuckDB writes nothing under ~/.duckdb.
    D$con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
    duckdb::duckdb_register(D$con, "x", x)
    duckdb::duckdb_register(D$con, "y", y)
    if (identical(cfg$threads, "1")) invisible(DBI::dbExecute(D$con, "SET threads TO 1"))
  }
  D
}

join_scenarios <- function(cfg) {
  out <- list(
    scenario(
      "join_left",
      "join",
      "Left join by one key",
      systems = list(
        R8 = sys(function(D, S) {
          R8::r8join(D$vx, D$vy, by = "k", relationship = D$relationship, verbosity = 0L)
        }),
        `base R` = sys(function(D, S) merge(D$x, D$y, by = "k", all.x = TRUE, sort = FALSE)),
        data.table = sys(function(D, S) D$dty[D$dtx, on = "k", allow.cartesian = TRUE]),
        collapse = sys(function(D, S) {
          collapse::join(
            D$x,
            D$y,
            on = "k",
            how = "left",
            validate = D$validate,
            multiple = D$multiple,
            verbose = 0L
          )
        }),
        dplyr = sys(function(D, S) {
          dplyr::left_join(D$x, D$y, by = "k", relationship = D$dplyr_relationship)
        }),
        DuckDB = sys(function(D, S) DBI::dbGetQuery(D$con, "select * from x left join y using (k)"))
      )
    ),
    scenario(
      "join_inner",
      "join",
      "Inner join by one key",
      systems = list(
        R8 = sys(function(D, S) {
          R8::r8join(D$vx, D$vy, by = "k", how = "inner", relationship = D$relationship, verbosity = 0L)
        }),
        `base R` = sys(function(D, S) merge(D$x, D$y, by = "k", sort = FALSE)),
        data.table = sys(function(D, S) {
          D$dty[D$dtx, on = "k", nomatch = NULL, allow.cartesian = TRUE]
        }),
        collapse = sys(function(D, S) {
          collapse::join(
            D$x,
            D$y,
            on = "k",
            how = "inner",
            validate = D$validate,
            multiple = D$multiple,
            verbose = 0L
          )
        }),
        dplyr = sys(function(D, S) {
          dplyr::inner_join(D$x, D$y, by = "k", relationship = D$dplyr_relationship)
        }),
        DuckDB = sys(function(D, S) DBI::dbGetQuery(D$con, "select * from x inner join y using (k)"))
      )
    ),
    scenario(
      "join_left_merge",
      "join",
      "Left join by data.table's merge()",
      systems = list(
        R8 = sys(function(D, S) {
          R8::r8join(D$vx, D$vy, by = "k", relationship = D$relationship, verbosity = 0L)
        }),
        data.table = sys(function(D, S) {
          merge(D$dtx, D$dty, by = "k", all.x = TRUE, sort = FALSE, allow.cartesian = TRUE)
        })
      )
    )
  )
  if (identical(cfg$key, "wide")) out[1L] else out
}
