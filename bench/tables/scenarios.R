# scenarios.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The scenarios of the benchmark of table operations. `table_scenarios(cfg)`
# gives the scenarios that apply to a configuration of the data: `cfg$kind`
# ("table", "wide", "altrep", "materialized", "join" of joins.R, "reshape" of
# reshape.R, "functions" of functions.R, or a kind of summaries.R), `cfg$rows`, `cfg$columns`, and
# `cfg$missing`. Each scenario is a list of `id`, `family`, `label`, `setup`,
# a function of the data `D` and of the scenario's environment `S` that runs
# once before the scenario's runs, `agree`, whether the worker checks that the
# systems' results agree before it times them (worker.R), and `systems`: for
# each system, `run`, the timed function of `D` and `S`, and optional `before`
# and `after`, untimed functions that run around each run. `D` holds `d`, the
# data frame; `v`, the raven of the same columns; `dt`, a data.table of the
# same columns; and `con`, a DuckDB connection with `d` registered, where
# DuckDB is installed. The data.table code changes `dt` in place where its
# idiom does (`:=`, `setnames()`), and `after` restores it. Each R8 call is
# written as a user writes it, with its rule a value built once and its
# `calc()` in the call.

# The systems, each by its name in the records. "R8 column-major" is R8's long
# form with `row_order = "column_major"` (reshape.R); "R8 R body" and "R8 Rust
# body" map a typed function whose body is R code and one whose body is in
# Rust (summaries.R); "data.table set()" is data.table's `set()`, the form of
# `:=` for a loop; "janitor" is janitor's `clean_names()`, a reference beside
# R8's cleaning of names and no peer of the comparison.
SYSTEMS <- c("R8", "R8 column-major", "R8 R body", "R8 Rust body", "base R", "data.table", "data.table set()", "collapse", "dplyr", "tidyr", "DuckDB", "janitor")

# Whether the system `s` is R8, in any of its forms of call.
is_r8 <- function(s) startsWith(s, "R8")

FAMILIES <- c(
  filter = "Filter and select",
  sort = "Sort",
  bind = "Bind",
  compute = "Computed columns and summaries",
  change = "Set and rename",
  interop = "Interoperation with R",
  altrep = "ALTREP inputs",
  summaries = "Summaries",
  join = "Joins",
  ordered_join = "Ordered joins",
  reshape = "Reshape"
)

scenario <- function(id, family, label, systems, setup = NULL, agree = FALSE) {
  list(id = id, family = family, label = label, setup = setup, agree = agree, systems = systems)
}

# A system's entry: the timed function and the untimed functions around it.
sys <- function(run, before = NULL, after = NULL) {
  list(run = run, before = before, after = after)
}

# A rule `d1 < q` with `q` the quantile of the standard normal at `p`, which
# keeps a fraction `p` of the rows where d1 is present. R8 refuses a condition
# that is missing in a row, so its rule states that these rows are left out, as
# `which()` and data.table do.
filter_rule <- function(p) {
  pct <- formatC(100 * p, width = 2L, flag = "0")
  scenario(
    paste0("filter_rule_", pct),
    "filter",
    sprintf("Filter by a rule, %s%% of rows", 100 * p),
    setup = function(D, S) {
      S$q <- stats::qnorm(p)
      S$rule <- eval(bquote(R8::rule((d1 < .(S$q)) %??% FALSE)))
    },
    systems = list(
      R8 = sys(function(D, S) R8::r8filter(D$v, S$rule)),
      `base R` = sys(function(D, S) D$d[which(D$d$d1 < S$q), , drop = FALSE]),
      data.table = sys(function(D, S) {
        q <- S$q
        D$dt[d1 < q]
      })
    )
  )
}

# A descending sort by `keys`.
sort_by <- function(id, label, keys) {
  scenario(
    id,
    "sort",
    label,
    setup = function(D, S) {
      S$keys <- keys
      S$dt_order <- str2lang(paste0(
        "order(",
        paste0("-", keys, collapse = ", "),
        ")"
      ))
    },
    systems = list(
      R8 = sys(function(D, S) R8::r8sort(D$v, S$keys, descending = S$keys)),
      `base R` = sys(function(D, S) {
        o <- do.call(
          order,
          c(unname(as.list(D$d)[S$keys]), decreasing = TRUE, method = "radix")
        )
        D$d[o, , drop = FALSE]
      }),
      data.table = sys(function(D, S) eval(bquote(D$dt[.(S$dt_order)])))
    )
  )
}

# A bind of `k` tables whose rows, in order, are the rows of the data.
bind_of <- function(k) {
  scenario(
    paste0("bind_", k),
    "bind",
    sprintf("Bind %d tables", k),
    setup = function(D, S) {
      n <- nrow(D$d)
      part <- rep(seq_len(k), each = ceiling(n / k), length.out = n)
      S$ds <- lapply(split(seq_len(n), part), function(i) {
        p <- D$d[i, , drop = FALSE]
        attr(p, "row.names") <- .set_row_names(length(i))
        p
      })
      names(S$ds) <- NULL
      S$vs <- lapply(S$ds, R8::r8to_raven)
      S$dts <- lapply(S$ds, shared_data_table)
    },
    systems = list(
      R8 = sys(function(D, S) do.call(rbind, S$vs)),
      `base R` = sys(function(D, S) do.call(rbind, S$ds)),
      data.table = sys(function(D, S) data.table::rbindlist(S$dts))
    )
  )
}

summary_systems <- function(small) {
  s <- list(
    R8 = sys(function(D, S) {
      R8::r8summarize(
        D$v,
        R8::calcs(n = n(), m = mean(d1, na.rm = TRUE)),
        by = "s1"
      )
    }),
    `base R` = sys(function(D, S) {
      list(
        n = table(D$d$s1, useNA = "ifany"),
        m = tapply(D$d$d1, D$d$s1, mean, na.rm = TRUE)
      )
    }),
    data.table = sys(function(D, S) {
      D$dt[, list(n = .N, m = mean(d1, na.rm = TRUE)), keyby = s1]
    }),
    collapse = sys(function(D, S) {
      collapse::fsummarise(collapse::fgroup_by(D$d, s1), n = GRPN(), m = fmean(d1))
    })
  )
  if (!small) {
    s$dplyr <- sys(function(D, S) {
      dplyr::summarise(
        D$d,
        n = dplyr::n(),
        m = mean(d1, na.rm = TRUE),
        .by = "s1"
      )
    })
    s$DuckDB <- sys(function(D, S) {
      DBI::dbGetQuery(
        D$con,
        "select s1, count(*) as n, avg(d1) as m from d group by s1 order by s1"
      )
    })
  }
  s
}

# The write of a column of doubles `d1` from a vector, on a table of the kinds
# of data.R and on the wide table of the kind "wide".
write_column <- function() {
  scenario(
    "write_column",
    "change",
    "Write a column of doubles from a vector",
    setup = function(D, S) {
      set.seed(9L)
      S$z <- stats::runif(nrow(D$d))
    },
    systems = list(
      R8 = sys(function(D, S) {
        v <- D$v
        v$d1 <- S$z
        v
      }),
      `base R` = sys(function(D, S) {
        d <- D$d
        d$d1 <- S$z
        d
      }),
      data.table = sys(
        function(D, S) D$dt[, d1 := S$z],
        after = function(D, S) D$dt[, d1 := D$d$d1]
      )
    )
  )
}

# The write of one cell of the column of doubles `d1`, `write_cells`, and the
# same write into a column that the row rule `d1 < 100` of the raven reads,
# `write_cells_rule`, which base R and data.table check of the written value.
# R8 and base R copy the column and leave the table as it was; data.table's
# `:=` and `set()` write the cell of their table in place, a copy of `D$dt`
# whose cell `after` restores.
write_cells <- function() {
  setup <- function(D, S) {
    set.seed(10L)
    S$z1 <- stats::runif(1L)
    S$v <- R8::r8to_raven(D$d, rules = list(R8::rule(d1 < 100)))
    S$dt <- data.table::copy(D$dt)
  }
  restore <- function(D, S) data.table::set(S$dt, 1L, "d1", D$d$d1[[1L]])
  list(
    scenario(
      "write_cells",
      "change",
      "Write one cell of a column of doubles",
      setup = setup,
      systems = list(
        R8 = sys(function(D, S) {
          v <- D$v
          v[1L, "d1"] <- S$z1
          v
        }),
        `base R` = sys(function(D, S) {
          d <- D$d
          d[1L, "d1"] <- S$z1
          d
        }),
        data.table = sys(function(D, S) S$dt[1L, d1 := S$z1], after = restore),
        `data.table set()` = sys(
          function(D, S) data.table::set(S$dt, 1L, "d1", S$z1),
          after = restore
        )
      )
    ),
    scenario(
      "write_cells_rule",
      "change",
      "Write one cell of a column of doubles that a rule of the raven reads",
      setup = setup,
      systems = list(
        R8 = sys(function(D, S) {
          v <- S$v
          v[1L, "d1"] <- S$z1
          v
        }),
        `base R` = sys(function(D, S) {
          stopifnot(S$z1 < 100)
          d <- D$d
          d[1L, "d1"] <- S$z1
          d
        }),
        data.table = sys(
          function(D, S) {
            stopifnot(S$z1 < 100)
            S$dt[1L, d1 := S$z1]
          },
          after = restore
        ),
        `data.table set()` = sys(
          function(D, S) {
            stopifnot(S$z1 < 100)
            data.table::set(S$dt, 1L, "d1", S$z1)
          },
          after = restore
        )
      )
    )
  )
}

# The rename of the column `d1`, on a table of the kinds of data.R and on the
# wide table of the kind "wide".
rename_column <- function() {
  scenario(
    "rename",
    "change",
    "Rename one column",
    systems = list(
      R8 = sys(function(D, S) R8::r8rename(D$v, "d1", "d1_new")),
      `base R` = sys(function(D, S) {
        d <- D$d
        names(d)[1L] <- "d1_new"
        d
      }),
      data.table = sys(
        function(D, S) data.table::setnames(D$dt, 1L, "d1_new"),
        after = function(D, S) data.table::setnames(D$dt, 1L, "d1")
      )
    )
  )
}

# The cleaning of every name of the wide table, each name written as a header
# with a unit (`Value d1 (mg)`, cleaned to `value_d1_mg`), in R8 and in
# janitor's `clean_names()` of a data frame of the same columns and names.
clean_names_wide <- function() {
  scenario(
    "clean_names",
    "change",
    "Clean the names of the columns",
    setup = function(D, S) {
      S$spaced_d <- D$d
      names(S$spaced_d) <- paste0("Value ", names(D$d), " (mg)")
      S$spaced <- R8::r8to_raven(S$spaced_d)
    },
    systems = list(
      R8 = sys(function(D, S) R8::r8clean_names(S$spaced)),
      janitor = sys(function(D, S) janitor::clean_names(S$spaced_d))
    )
  )
}

# The scenarios of the wide table of the kind "wide": a write of a column, a
# rename of one column, and the cleaning of every name.
wide_kind <- function(cfg) {
  list(write_column(), rename_column(), clean_names_wide())
}

# The scenarios of a table of the kinds of data.R.
table_kind <- function(cfg) {
  small <- cfg$rows < 1e3
  has <- function(...) all(c(...) %in% column_names(cfg$columns))
  out <- list()
  add <- function(x) out[[length(out) + 1L]] <<- x
  for (p in if (small) 0.5 else c(0.01, 0.5, 0.99)) add(filter_rule(p))
  add(scenario(
    "filter_index",
    "filter",
    "Rows by an index, half the rows in random order",
    setup = function(D, S) {
      set.seed(7L)
      n <- nrow(D$d)
      S$p <- sample.int(n, max(1L, n %/% 2L))
    },
    systems = list(
      R8 = sys(function(D, S) D$v[S$p, ]),
      `base R` = sys(function(D, S) D$d[S$p, , drop = FALSE]),
      data.table = sys(function(D, S) D$dt[S$p])
    )
  ))
  add(scenario(
    "select_columns",
    "filter",
    "Select every second column",
    setup = function(D, S) S$cols <- names(D$d)[seq(1L, ncol(D$d), by = 2L)],
    systems = list(
      R8 = sys(function(D, S) R8::r8select(D$v, S$cols)),
      `base R` = sys(function(D, S) D$d[S$cols]),
      data.table = sys(function(D, S) D$dt[, S$cols, with = FALSE])
    )
  ))
  add(sort_by("sort_number_1", "Sort by one key of numbers, descending", "d1"))
  add(sort_by("sort_text_1", "Sort by one key of texts, descending", "s1"))
  if (has("i1", "i2", "s2", "s3")) {
    add(sort_by(
      "sort_number_3",
      "Sort by three keys of numbers, descending",
      c("i1", "i2", "d1")
    ))
    add(sort_by(
      "sort_text_3",
      "Sort by three keys of texts, descending",
      c("s1", "s2", "s3")
    ))
  }
  add(bind_of(2L))
  if (!small) {
    add(bind_of(100L))
  }
  add(scenario(
    "calc_element",
    "compute",
    "A column computed by element, d1 * d1 + 1",
    systems = list(
      R8 = sys(function(D, S) R8::r8set(D$v, R8::calcs(z = d1 * d1 + 1))),
      `base R` = sys(function(D, S) {
        d <- D$d
        d$z <- d$d1 * d$d1 + 1
        d
      }),
      data.table = sys(
        function(D, S) D$dt[, z := d1 * d1 + 1],
        after = function(D, S) D$dt[, z := NULL]
      )
    )
  ))
  add(scenario(
    "summarize_grouped",
    "compute",
    "Rows and mean of d1 by s1",
    systems = summary_systems(small)
  ))
  add(scenario(
    "set_column",
    "change",
    "Set a column from a vector",
    setup = function(D, S) {
      set.seed(8L)
      S$z <- stats::runif(nrow(D$d))
    },
    systems = list(
      R8 = sys(function(D, S) R8::r8set(D$v, list(z = S$z))),
      `base R` = sys(function(D, S) {
        d <- D$d
        d$z <- S$z
        d
      }),
      data.table = sys(
        function(D, S) D$dt[, z := S$z],
        after = function(D, S) D$dt[, z := NULL]
      )
    )
  ))
  add(write_column())
  add(scenario(
    "write_column_rule",
    "change",
    "Write a column of doubles that a rule of the raven reads",
    setup = function(D, S) {
      set.seed(9L)
      S$z <- stats::runif(nrow(D$d))
      S$v <- R8::r8to_raven(D$d, rules = list(R8::rule(d1 < 100)))
    },
    systems = list(
      R8 = sys(function(D, S) {
        v <- S$v
        v$d1 <- S$z
        v
      }),
      `base R` = sys(function(D, S) {
        d <- D$d
        d$d1 <- S$z
        stopifnot(all(d$d1 < 100, na.rm = TRUE))
        d
      })
    )
  ))
  for (x in write_cells()) add(x)
  add(rename_column())
  add(scenario(
    "from_data_frame",
    "interop",
    "A table from a data frame",
    systems = list(
      R8 = sys(function(D, S) R8::r8to_raven(D$d)),
      data.table = sys(function(D, S) data.table::as.data.table(D$d))
    )
  ))
  add(scenario(
    "as_data_frame",
    "interop",
    "as.data.frame()",
    systems = list(
      R8 = sys(function(D, S) as.data.frame(D$v)),
      `base R` = sys(function(D, S) as.data.frame(D$d)),
      data.table = sys(function(D, S) as.data.frame(D$dt))
    )
  ))
  out
}

# The scenarios of the ALTREP inputs: the same calls on `id` and `label` as
# ALTREP vectors ("altrep") and as ordinary vectors ("materialized"). An R
# function that reads every element of a deferred string conversion expands it
# in place, so for "altrep" each run builds its tables from new ALTREP
# vectors, untimed.
altrep_kind <- function(cfg) {
  altrep <- identical(cfg$kind, "altrep")
  # The inputs of one run: the columns, and a raven, a data frame, and a
  # data.table of them.
  inputs <- function(D, S) {
    if (altrep) {
      id <- seq_len(D$n)
      S$cols <- list(id = id, label = as.character(id), x = D$x)
    } else {
      S$cols <- D$cols
    }
    S$v <- do.call(R8::Raven, S$cols)
    S$d <- structure(S$cols, class = "data.frame", row.names = .set_row_names(D$n))
    S$dt <- shared_data_table(S$d)
    S$z <- if (altrep) seq_len(D$n) else D$cols$id
  }
  on_inputs <- function(run) sys(run, before = if (altrep) inputs)
  once <- if (altrep) NULL else inputs
  # The columns alone, for the construction.
  fresh <- if (altrep) {
    function(D, S) {
      id <- seq_len(D$n)
      S$cols <- list(id = id, label = as.character(id), x = D$x)
    }
  }
  list(
    scenario(
      "altrep_construct",
      "altrep",
      "A table of the columns",
      setup = function(D, S) {
        S$cols <- D$cols
      },
      systems = list(
        R8 = sys(
          function(D, S) do.call(R8::Raven, S$cols),
          before = fresh
        ),
        `base R` = sys(
          function(D, S) {
            data.frame(id = S$cols$id, label = S$cols$label, x = S$cols$x)
          },
          before = fresh
        ),
        data.table = sys(
          function(D, S) {
            data.table::data.table(id = S$cols$id, label = S$cols$label, x = S$cols$x)
          },
          before = fresh
        )
      )
    ),
    scenario(
      "altrep_filter",
      "altrep",
      "Filter by a rule on id, half the rows",
      setup = function(D, S) {
        if (!is.null(once)) once(D, S)
        S$h <- D$n %/% 2L
        S$rule <- eval(bquote(R8::rule(id > .(S$h))))
      },
      systems = list(
        R8 = on_inputs(function(D, S) R8::r8filter(S$v, S$rule)),
        `base R` = on_inputs(function(D, S) S$d[which(S$d$id > S$h), , drop = FALSE]),
        data.table = on_inputs(function(D, S) {
          h <- S$h
          S$dt[id > h]
        })
      )
    ),
    scenario(
      "altrep_sort_number",
      "altrep",
      "Sort by id, descending",
      setup = function(D, S) if (!is.null(once)) once(D, S),
      systems = list(
        R8 = on_inputs(function(D, S) R8::r8sort(S$v, "id", descending = "id")),
        `base R` = on_inputs(function(D, S) {
          S$d[order(S$d$id, decreasing = TRUE, method = "radix"), , drop = FALSE]
        }),
        data.table = on_inputs(function(D, S) S$dt[order(-id)])
      )
    ),
    scenario(
      "altrep_sort_text",
      "altrep",
      "Sort by label, descending",
      setup = function(D, S) if (!is.null(once)) once(D, S),
      systems = list(
        R8 = on_inputs(function(D, S) R8::r8sort(S$v, "label", descending = "label")),
        `base R` = on_inputs(function(D, S) {
          S$d[order(S$d$label, decreasing = TRUE, method = "radix"), , drop = FALSE]
        }),
        data.table = on_inputs(function(D, S) S$dt[order(-label)])
      )
    ),
    scenario(
      "altrep_set_column",
      "altrep",
      "Set a column to a sequence",
      setup = function(D, S) if (!is.null(once)) once(D, S),
      systems = list(
        R8 = on_inputs(function(D, S) R8::r8set(S$v, list(seq = S$z))),
        `base R` = on_inputs(function(D, S) {
          d <- S$d
          d$seq <- S$z
          d
        }),
        data.table = sys(
          function(D, S) S$dt[, seq := S$z],
          before = if (altrep) inputs,
          after = function(D, S) S$dt[, seq := NULL]
        )
      )
    )
  )
}

table_scenarios <- function(cfg) {
  switch(
    cfg$kind,
    table = table_kind(cfg),
    wide = wide_kind(cfg),
    altrep = ,
    materialized = altrep_kind(cfg),
    join = join_scenarios(cfg),
    reshape = reshape_scenarios(cfg),
    functions = function_scenarios(cfg),
    summary_scenarios(cfg)
  )
}
