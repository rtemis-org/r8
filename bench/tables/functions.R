# functions.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The table functions of R8 that the other kinds of the benchmark leave out,
# R8 alone, for the comparison of two builds (compare.R, the tier `gate`). The
# kind `functions` has `cfg$rows` rows. `function_data(cfg)` gives the data `D`:
#
# - `v`, a raven of the `cfg$columns` columns of data.R, with `id`, the integers
#   1 to n in random order, and `day`, dates of 1,000 days.
# - `typed`, the same columns as a value of a declared type, open, whose column
#   `id` is unique, whose column `d1` has bounds and a unit, and whose rule reads
#   `d1`; and `halves`, its rows in two values of the type.
# - `levels`, two ravens of n / 2 rows whose columns `f1`, factors of open
#   levels, share 10 of their 20 levels.
# - `spaced`, the raven of `v` with names that `r8clean_names()` changes.
# - `long`, a raven of n rows: 4 tests of n / 4 patients, in random order.
# - `vx` and `vy`, the first half of the rows of `x` and all rows of `y` of a
#   join in the shape "match50" of joins.R: half of the rows of `vx` match, and a
#   right join and a full join add the rows of `vy` that no row of `vx` matches;
#   and `tx` and `ty`, the same in the shape "text".
# - `wide`, the table of the shape "groups" of reshape.R, with the names of its
#   stacked columns, `sbp` and `dbp`.
#
# A table of 10 rows has 2 patients of 4 tests in `long`.
# spec: R8/raven#table-benchmarks

function_data <- function(cfg) {
  D <- new.env()
  n <- cfg$rows
  d <- table_frame(n, cfg$columns)
  set.seed(17L)
  d$id <- sample.int(n)
  d$day <- as.Date("2020-01-01") + sample.int(1000L, n, TRUE)
  D$v <- R8::r8to_raven(d)
  D$n <- n
  # The namespace `bench` is that of r8benchR, which the library holds.
  options(r8.namespace = "benchtables")
  Visits <- R8::new_table_type(
    "Visits",
    columns = list(
      id = R8::column(R8::type_integer(), unique = TRUE),
      d1 = R8::column(R8::type_double(min = -100, max = 100), unit = "mg")
    ),
    open = TRUE,
    rules = list(R8::rule(d1 < 100))
  )
  D$typed <- do.call(Visits, as.list(d))
  h <- n %/% 2L
  D$halves <- list(D$typed[seq_len(h), ], D$typed[(h + 1L):n, ])
  D$levels <- lapply(1:2, function(k) {
    p <- d[if (k == 1L) seq_len(h) else (h + 1L):n, , drop = FALSE]
    attr(p, "row.names") <- .set_row_names(nrow(p))
    levels(p$f1) <- sprintf("level%02d", seq_len(20L) + 10L * (k - 1L))
    R8::r8to_raven(p, types = list(f1 = R8::type_factor_open()))
  })
  D$spaced <- R8::r8to_raven(stats::setNames(d, paste0("Value ", names(d), " (mg)")))
  p <- max(2L, n %/% 4L)
  o <- sample.int(4L * p)
  D$long <- R8::Raven(
    patient = rep(seq_len(p), each = 4L)[o],
    test = rep(c("crp", "hba1c", "ldl", "tsh"), p)[o],
    value = stats::rnorm(4L * p)
  )
  J <- join_data(list(rows = n, key = "match50"))
  D$vx <- J$vx[seq_len(h), ]
  D$vy <- J$vy
  J <- join_data(list(rows = n, key = "text"))
  D$tx <- J$vx[seq_len(h), ]
  D$ty <- J$vy
  W <- reshape_data(list(rows = n, key = "groups"))
  D$wide <- W$v
  D$sbp <- W$sbp
  D$dbp <- W$dbp
  D
}

# A scenario of R8 alone.
r8_scenario <- function(id, family, label, run, setup = NULL) {
  scenario(id, family, label, setup = setup, systems = list(R8 = sys(run)))
}

function_scenarios <- function(cfg) {
  half <- function(D, S) {
    set.seed(7L)
    S$p <- sample.int(D$n, D$n %/% 2L)
    S$cols <- names(D$v)[seq(1L, ncol(D$v), by = 2L)]
    S$rule <- R8::rule(d1 < 0)
  }
  join_of <- function(how, label) {
    force(how)
    r8_scenario(paste0("join_", how), "join", label, function(D, S) {
      R8::r8join(D$vx, D$vy, by = "k", how = how, verbosity = 0L)
    })
  }
  list(
    r8_scenario("drop_columns", "filter", "Drop every second column", setup = half, function(D, S) {
      R8::r8drop(D$v, S$cols)
    }),
    r8_scenario("rows_columns", "filter", "Half the rows by an index, every second column", setup = half, function(D, S) {
      D$v[S$p, S$cols]
    }),
    r8_scenario("rows_first", "filter", "The first half of the rows", setup = half, function(D, S) {
      D$v[seq_len(D$n %/% 2L), ]
    }),
    r8_scenario("typed_filter", "filter", "Filter a declared type by a rule, half the rows", setup = half, function(D, S) {
      R8::r8filter(D$typed, S$rule)
    }),
    r8_scenario("typed_rows", "filter", "Rows of a declared type by an index", setup = half, function(D, S) {
      D$typed[S$p, ]
    }),
    r8_scenario("typed_select", "filter", "Select columns of a declared type", setup = half, function(D, S) {
      R8::r8select(D$typed, c("id", "d1"))
    }),
    r8_scenario("sort_up", "sort", "Sort by one key of numbers, ascending", function(D, S) {
      R8::r8sort(D$v, "d1")
    }),
    r8_scenario("sort_mixed", "sort", "Sort by an integer, ascending, and a double, descending", function(D, S) {
      R8::r8sort(D$v, c("i1", "d1"), descending = "d1")
    }),
    r8_scenario("sort_factor", "sort", "Sort by a factor", function(D, S) R8::r8sort(D$v, "f1")),
    r8_scenario("sort_date", "sort", "Sort by a date", function(D, S) R8::r8sort(D$v, "day")),
    r8_scenario("bind_levels", "bind", "Bind 2 tables whose factors differ in levels", function(D, S) {
      rbind(D$levels[[1L]], D$levels[[2L]])
    }),
    r8_scenario("bind_typed", "bind", "Bind 2 tables of a declared type with a unique column", function(D, S) {
      rbind(D$halves[[1L]], D$halves[[2L]])
    }),
    r8_scenario("typed_set", "change", "Set a column that a declared type's rule reads", function(D, S) {
      R8::r8set(D$typed, list(d1 = S$z))
    }, setup = function(D, S) {
      set.seed(9L)
      S$z <- stats::runif(D$n)
    }),
    r8_scenario("typed_rename", "change", "Rename a column of a declared type", function(D, S) {
      R8::r8rename(D$typed, "s1", "s1_new")
    }),
    r8_scenario("clean_names", "change", "Clean the names of the columns", function(D, S) {
      R8::r8clean_names(D$spaced)
    }),
    r8_scenario("annotate", "change", "Set a unit and a description", function(D, S) {
      S$state(D$v, unit = c(d1 = "mg"), description = c(d1 = "Dose at admission"))
    }, setup = function(D, S) {
      # The baseline c97d260 states facts in a function of its own.
      own <- "r8annotate" %in% getNamespaceExports("R8")
      S$state <- getExportedValue("R8", if (own) "r8annotate" else "r8set")
    }),
    r8_scenario("set_rules", "change", "Set a rule", function(D, S) {
      R8::r8to_raven(D$v, rules = S$rules)
    }, setup = function(D, S) S$rules <- list(R8::rule(d1 < 100))),
    r8_scenario("columns", "change", "The facts of the columns", function(D, S) R8::r8columns(D$typed)),
    r8_scenario("schema", "change", "The schema of the columns", function(D, S) R8::r8schema(D$typed)),
    r8_scenario("map_columns", "compute", "The mean of 3 columns by a factor", function(D, S) {
      R8::r8map(S$v, R8::calc(mean(R8::each())), by = "f1")
    }, setup = function(D, S) S$v <- R8::r8select(D$v, c("f1", "d1", "d2", "d3"))),
    join_of("left", "Left join by one key"),
    join_of("right", "Right join by one key"),
    join_of("full", "Full join by one key"),
    join_of("semi", "Semi join by one key"),
    join_of("anti", "Anti join by one key"),
    r8_scenario("join_text", "join", "Left join by one key of texts", function(D, S) {
      R8::r8join(D$tx, D$ty, by = "k", verbosity = 0L)
    }),
    r8_scenario("unpivot", "reshape", "Unpivot of a group of columns", function(D, S) {
      R8::r8unpivot(D$wide, D$sbp, names_to = "visit", values_to = "sbp", verbosity = 0L)
    }),
    r8_scenario("unpivot_groups", "reshape", "Unpivot of two groups of columns", function(D, S) {
      R8::r8unpivot(D$wide, list(sbp = D$sbp, dbp = D$dbp), names_to = "visit", labels = c("1", "2", "3"), verbosity = 0L)
    }),
    r8_scenario("pivot", "reshape", "Pivot of 4 tests", function(D, S) {
      R8::r8pivot(D$long, "test", values_from = "value", by = "patient", verbosity = 0L)
    }),
    r8_scenario("pivot_aggregates", "reshape", "Pivot of 4 tests, the mean of each cell", function(D, S) {
      R8::r8pivot(D$long, "test", by = "patient", aggregates = R8::calcs(mean(value)), verbosity = 0L)
    })
  )
}
