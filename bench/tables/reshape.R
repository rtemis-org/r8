# reshape.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The long form of a table in the benchmark of table operations: a table `x`
# of `cfg$rows` rows of patients, with an integer `id`, a text `site` of 100
# values, and a factor `sex` of 2 levels, which the long form repeats, beside
# the stacked columns that the shape, `cfg$key`, one of `RESHAPE_SHAPES`
# (matrix.R), sets:
#
# - "doubles3" and "doubles10": `m1` to `m3`, or to `m10`, standard normal,
#   stacked into one column, so that the result has 3 n, or 10 n, rows.
# - "missing": "doubles3" with 20% of the cells of each stacked column
#   missing, at random positions, and the rows of a missing cell dropped.
# - "groups": the blood pressures of three visits, `sbp_1` to `sbp_3` and
#   `dbp_1` to `dbp_3`, stacked into the columns `sbp` and `dbp`, one row for
#   each visit.
# - "text": `dx1` to `dx3`, codes of diagnoses drawn from 1,000 texts of 5
#   characters, stacked into one column.
# - "wide": `m1` to `m<cfg$columns>`, standard normal, stacked into one
#   column.
#
# `reshape_data(cfg)` gives the data `D`: the data frame `x`, the raven `v`,
# the data.table `dt`, the names of the repeated columns `ids` and of the
# stacked columns (`columns`, or `sbp` and `dbp`), and, with DuckDB, a
# connection with `x` registered. `reshape_scenarios(cfg)` gives the
# scenario of the shape: `unpivot` of one group of columns, which keeps a
# missing cell; `unpivot_drop_missing`; or `unpivot_groups`, two groups of
# columns. Each system writes the long form as its users write it, with the
# names column `measure` and the value column `value`, or `visit` and the
# groups' names. "R8" gives the rows of each row of `x` together, its default
# order, and "R8 column-major" the rows of each stacked column together
# (`row_order = "column_major"`), the order of data.table and collapse.
# collapse's pivot() stacks one group of columns alone.
# spec: R8/raven#table-benchmarks

reshape_data <- function(cfg, with_duckdb = FALSE) {
  D <- new.env()
  n <- cfg$rows
  shape <- cfg$key
  set.seed(13L)
  x <- data.frame(
    id = seq_len(n),
    site = sprintf("site%03d", sample.int(100L, n, TRUE)),
    sex = factor(sample(c("female", "male"), n, TRUE))
  )
  D$ids <- names(x)
  if (shape == "groups") {
    D$sbp <- paste0("sbp_", 1:3)
    D$dbp <- paste0("dbp_", 1:3)
    for (col in D$sbp) x[[col]] <- stats::rnorm(n, 120, 15)
    for (col in D$dbp) x[[col]] <- stats::rnorm(n, 80, 10)
  } else {
    k <- switch(shape, doubles10 = 10L, wide = cfg$columns, 3L)
    codes <- sprintf("%s%02d.%d", sample(LETTERS, 1000L, TRUE), sample.int(99L, 1000L, TRUE), sample(0:9, 1000L, TRUE))
    D$columns <- paste0(if (shape == "text") "dx" else "m", seq_len(k))
    for (col in D$columns) {
      x[[col]] <- if (shape == "text") codes[sample.int(1000L, n, TRUE)] else stats::rnorm(n)
      if (shape == "missing") x[[col]][sample.int(n, n %/% 5L)] <- NA
    }
  }
  D$x <- x
  D$v <- R8::r8to_raven(x)
  D$dt <- shared_data_table(x)
  if (with_duckdb) {
    # A temporary home: DuckDB writes nothing under ~/.duckdb.
    D$con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
    duckdb::duckdb_register(D$con, "x", x)
    if (identical(cfg$threads, "1")) invisible(DBI::dbExecute(D$con, "SET threads TO 1"))
  }
  D
}

reshape_scenarios <- function(cfg) {
  switch(
    cfg$key,
    missing = list(scenario(
      "unpivot_drop_missing",
      "reshape",
      "Unpivot of a group of columns, the missing cells dropped",
      systems = list(
        R8 = sys(function(D, S) {
          R8::r8unpivot(D$v, D$columns, names_to = "measure", values_to = "value", drop_missing = TRUE, verbosity = 0L)
        }),
        `R8 column-major` = sys(function(D, S) {
          R8::r8unpivot(D$v, D$columns, names_to = "measure", values_to = "value", drop_missing = TRUE, row_order = "column_major", verbosity = 0L)
        }),
        data.table = sys(function(D, S) {
          data.table::melt(
            D$dt,
            id.vars = D$ids,
            measure.vars = D$columns,
            variable.name = "measure",
            value.name = "value",
            na.rm = TRUE
          )
        }),
        tidyr = sys(function(D, S) {
          tidyr::pivot_longer(
            D$x,
            cols = tidyselect::all_of(D$columns),
            names_to = "measure",
            values_to = "value",
            values_drop_na = TRUE
          )
        }),
        collapse = sys(function(D, S) {
          collapse::pivot(D$x, ids = D$ids, values = D$columns, names = list("measure", "value"), how = "longer", na.rm = TRUE)
        }),
        DuckDB = sys(function(D, S) {
          DBI::dbGetQuery(D$con, sprintf("FROM x UNPIVOT (value FOR measure IN (%s))", toString(D$columns)))
        })
      )
    )),
    groups = list(scenario(
      "unpivot_groups",
      "reshape",
      "Unpivot of two groups of columns",
      systems = list(
        R8 = sys(function(D, S) {
          R8::r8unpivot(D$v, list(sbp = D$sbp, dbp = D$dbp), names_to = "visit", labels = c("1", "2", "3"), verbosity = 0L)
        }),
        `R8 column-major` = sys(function(D, S) {
          R8::r8unpivot(D$v, list(sbp = D$sbp, dbp = D$dbp), names_to = "visit", labels = c("1", "2", "3"), row_order = "column_major", verbosity = 0L)
        }),
        data.table = sys(function(D, S) {
          data.table::melt(D$dt, id.vars = D$ids, measure.vars = list(sbp = D$sbp, dbp = D$dbp), variable.name = "visit")
        }),
        tidyr = sys(function(D, S) {
          tidyr::pivot_longer(
            D$x,
            cols = tidyselect::all_of(c(D$sbp, D$dbp)),
            names_to = c(".value", "visit"),
            names_sep = "_"
          )
        }),
        DuckDB = sys(function(D, S) {
          DBI::dbGetQuery(
            D$con,
            paste(
              "FROM x UNPIVOT INCLUDE NULLS ((sbp, dbp) FOR visit IN",
              "((sbp_1, dbp_1) AS '1', (sbp_2, dbp_2) AS '2', (sbp_3, dbp_3) AS '3'))"
            )
          )
        })
      )
    )),
    list(scenario(
      "unpivot",
      "reshape",
      "Unpivot of a group of columns",
      systems = list(
        R8 = sys(function(D, S) {
          R8::r8unpivot(D$v, D$columns, names_to = "measure", values_to = "value", verbosity = 0L)
        }),
        `R8 column-major` = sys(function(D, S) {
          R8::r8unpivot(D$v, D$columns, names_to = "measure", values_to = "value", row_order = "column_major", verbosity = 0L)
        }),
        data.table = sys(function(D, S) {
          data.table::melt(D$dt, id.vars = D$ids, measure.vars = D$columns, variable.name = "measure", value.name = "value")
        }),
        tidyr = sys(function(D, S) {
          tidyr::pivot_longer(D$x, cols = tidyselect::all_of(D$columns), names_to = "measure", values_to = "value")
        }),
        collapse = sys(function(D, S) {
          collapse::pivot(D$x, ids = D$ids, values = D$columns, names = list("measure", "value"), how = "longer")
        }),
        DuckDB = sys(function(D, S) {
          DBI::dbGetQuery(D$con, sprintf("FROM x UNPIVOT INCLUDE NULLS (value FOR measure IN (%s))", toString(D$columns)))
        })
      )
    ))
  )
}
