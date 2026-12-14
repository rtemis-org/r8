# test-199-ordered-joins.R
# ::R8::
# 2026- EDG rtemis.org

# r8join_asof() and r8join_overlap(): the rows of two tables paired by their
# keys and an ordered match. The core decides the matches, the refusals, and
# the messages (`rtemis_r8::table::join`); the conformance corpus
# (`conformance/join/ordered.json`), which `test-181-join.R` runs, has the
# semantics of each match. These tests hold what R adds: dates, date-times,
# and `difftime` values as R gives them, the messages and their condition
# classes, the dry run, and the plan.
# spec: R8/joins#ordered-joins

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

visits <- function() {
  Raven(
    patient_id = c(1L, 1L, 2L),
    visit_date = as.Date(c("2026-01-10", "2026-03-02", "2026-02-15"))
  )
}

labs <- function() {
  Raven(
    patient_id = c(1L, 1L, 2L, 2L),
    lab_date = as.Date(c(
      "2026-01-05",
      "2026-01-20",
      "2026-02-01",
      "2026-02-20"
    )),
    hba1c = c(6.1, 6.4, 7.2, 7.0)
  )
}

stays <- function() {
  Raven(
    patient_id = c(1L, 1L, 2L),
    admitted = as.Date(c("2026-01-01", "2026-02-10", "2026-01-15")),
    discharged = as.Date(c("2026-01-08", "2026-02-14", "2026-01-20"))
  )
}

events <- function() {
  Raven(
    patient_id = c(1L, 1L, 2L),
    event_date = as.Date(c("2026-01-08", "2026-01-09", "2026-01-15"))
  )
}

asof <- function(...) {
  r8join_asof(
    visits(),
    labs(),
    by = "patient_id",
    asof = "visit_date",
    asof_y = "lab_date",
    ...
  )
}

test_that("an as-of join pairs each visit with the last lab on or before it", {
  j <- asof()
  expect_s3_class(j, "R8::Raven")
  expect_identical(names(j), c("patient_id", "visit_date", "lab_date", "hba1c"))
  expect_identical(j[["hba1c"]], c(6.1, 6.4, 7.2))
  expect_identical(
    j[["lab_date"]],
    as.Date(c("2026-01-05", "2026-01-20", "2026-02-01"))
  )
  # Forward, and an equal date left out.
  expect_identical(
    asof(search_direction = "forward", allow_exact_matches = FALSE)[["hba1c"]],
    c(6.4, NA, 7.0)
  )
})

test_that("max_distance takes a difftime for dates and date-times, converted exactly by its decimal", {
  within30 <- asof(max_distance = as.difftime(30, units = "days"))
  expect_identical(within30[["hba1c"]], c(6.1, NA, 7.2))
  expect_identical(
    asof(max_distance = as.difftime(4, units = "weeks"))[["hba1c"]],
    c(6.1, NA, 7.2)
  )
  refuses(asof(max_distance = 30), "join_max_distance")
  refuses(
    asof(max_distance = as.difftime(1.5, units = "days")),
    "join_max_distance"
  )
  refuses(
    asof(max_distance = as.difftime(-1, units = "days")),
    "join_max_distance"
  )
  refuses(asof(max_distance = "30 days"), "join_max_distance")
  # Date-times take microseconds; a number serves columns of numbers.
  at <- as.POSIXct("2026-01-01 08:00:00", tz = "UTC")
  x <- Raven(id = 1:2, t = at + c(0, 3600))
  y <- Raven(id = 1:2, ty = at - c(600, 600))
  near <- r8join_asof(
    x,
    y,
    by = "id",
    asof = "t",
    asof_y = "ty",
    max_distance = as.difftime(15, units = "mins")
  )
  expect_identical(is.na(near[["ty"]]), c(FALSE, TRUE))
  # A decimal duration is the whole microseconds that it names: 0.1 hours is
  # 6 minutes, which holds a row 360 seconds away and not one 361 seconds away.
  y_six <- Raven(id = 1:2, ty = at + c(-360, 3600 - 361))
  tenth <- r8join_asof(
    x,
    y_six,
    by = "id",
    asof = "t",
    asof_y = "ty",
    max_distance = as.difftime(0.1, units = "hours")
  )
  expect_identical(is.na(tenth[["ty"]]), c(FALSE, TRUE))
  refuses(
    r8join_asof(
      x,
      y,
      by = "id",
      asof = "t",
      asof_y = "ty",
      max_distance = as.difftime(1e-7, units = "secs")
    ),
    "join_max_distance"
  )
  n <- r8join_asof(
    Raven(id = 1:2, t = c(10, 20)),
    Raven(id = 1:2, u = c(8L, 8L)),
    by = "id",
    asof = "t",
    asof_y = "u",
    max_distance = 2
  )
  expect_identical(n[["u"]], c(8L, NA))
})

test_that("a suggested call writes max_distance as the call gives it, a difftime in R", {
  at <- as.POSIXct("2026-01-01 08:00:00", tz = "UTC")
  tied <- Raven(id = c(1L, 1L), ty = at - c(600, 600))
  e <- tryCatch(
    r8join_asof(
      Raven(id = 1L, t = at),
      tied,
      by = "id",
      asof = "t",
      asof_y = "ty",
      max_distance = as.difftime(0.5, units = "hours")
    ),
    error = identity
  )
  expect_s3_class(e, "r8_error_join_relationship")
  s <- e[["suggestions"]][[1L]]
  expect_match(
    s[["text"]],
    "max_distance = as.difftime(0.5, units = \"hours\")",
    fixed = TRUE
  )
  # The call is R's line, which holds the duration as R writes it.
  call <- str2lang(r8diagnostic(e)[["suggestions"]][[1L]][["call"]])
  expect_identical(
    call[["max_distance"]],
    quote(as.difftime(0.5, units = "hours"))
  )
})

test_that("an integer max_distance matches as its double, in a plan of its own, written 2L in a suggested call", {
  x <- Raven(id = 1:2, t = c(10L, 20L))
  y <- Raven(id = 1:2, u = c(8L, 8L))
  near <- function(d) {
    r8join_asof(x, y, by = "id", asof = "t", asof_y = "u", max_distance = d)
  }
  expect_identical(near(2L), near(2))
  hash <- function(d) {
    plan <- r8explain(
      r8join_asof(x, y, by = "id", asof = "t", asof_y = "u", max_distance = d)
    )
    plan$nodes[[1L]]$meta$plan_hash
  }
  expect_false(identical(hash(2L), hash(2)))
  e <- tryCatch(
    r8join_asof(
      Raven(id = 1L, t = 10L),
      Raven(id = c(1L, 1L), u = c(8L, 8L)),
      by = "id",
      asof = "t",
      asof_y = "u",
      max_distance = 2L
    ),
    error = identity
  )
  expect_s3_class(e, "r8_error_join_relationship")
  expect_match(
    e[["suggestions"]][[1L]][["text"]],
    "max_distance = 2L",
    fixed = TRUE
  )
})

test_that("an as-of join takes its keys by default and refuses columns that do not order", {
  v <- visits()
  l <- labs()
  m <- expect_message(
    j <- r8join_asof(v, l, asof = "visit_date", asof_y = "lab_date"),
    class = "r8_default"
  )
  expect_s3_class(m, "r8_info_join_by_default")
  expect_identical(m[["function_name"]], "R8::join_asof")
  expect_identical(j[["hba1c"]], c(6.1, 6.4, 7.2))
  refuses(
    r8join_asof(v, l, by = "patient_id", asof = "visit_date", asof_y = "hba1c"),
    "join_ordered_kinds"
  )
  refuses(
    r8join_asof(
      Raven(id = 1L, t = "a"),
      l,
      by = character(),
      asof = "t",
      asof_y = "lab_date"
    ),
    "join_ordered_type"
  )
  refuses(
    r8join_asof(
      v,
      Raven(visit_date = as.Date("2026-01-01")),
      asof = "visit_date"
    ),
    "join_by_none"
  )
  # Ties at the matched date all match, under `relationship`.
  tied <- Raven(
    patient_id = c(1L, 1L),
    lab_date = as.Date(c("2026-01-05", "2026-01-05")),
    hba1c = c(6.1, 6.2)
  )
  refuses(
    r8join_asof(
      v,
      tied,
      by = "patient_id",
      asof = "visit_date",
      asof_y = "lab_date"
    ),
    "join_relationship"
  )
  expect_identical(
    r8join_asof(
      v,
      tied,
      by = "patient_id",
      asof = "visit_date",
      asof_y = "lab_date",
      relationship = "many_to_many"
    )[["hba1c"]],
    c(6.1, 6.2, 6.1, 6.2, NA)
  )
})

test_that("an overlap join pairs each point with the intervals that hold it, by its bounds", {
  e <- events()
  s <- stays()
  j <- r8join_overlap(
    e,
    s,
    by = "patient_id",
    point = "event_date",
    endpoints_y = c("admitted", "discharged"),
    bounds = "[]"
  )
  expect_identical(
    j[["admitted"]],
    as.Date(c("2026-01-01", NA, "2026-01-15"))
  )
  open_end <- r8join_overlap(
    e,
    s,
    by = "patient_id",
    point = "event_date",
    endpoints_y = c("admitted", "discharged"),
    bounds = "[)"
  )
  expect_identical(is.na(open_end[["admitted"]]), c(TRUE, TRUE, FALSE))
  # The interval in `x` and the point in `y`.
  k <- r8join_overlap(
    s,
    e,
    by = "patient_id",
    endpoints = c("admitted", "discharged"),
    point_y = "event_date",
    bounds = "(]",
    relationship = "one_to_many"
  )
  expect_identical(
    k[["event_date"]],
    as.Date(c("2026-01-08", NA, NA))
  )
})

test_that("an overlap join states bounds and a point with an interval, and refuses an inverted interval", {
  e <- events()
  s <- stays()
  # spec: R8/joins#ordered-joins
  refuses(
    r8join_overlap(
      e,
      s,
      by = "patient_id",
      point = "event_date",
      endpoints_y = c("admitted", "discharged")
    ),
    "join_bounds_missing"
  )
  refuses(
    r8join_overlap(
      e,
      s,
      bounds = ,
      by = "patient_id",
      point = "event_date",
      endpoints_y = c("admitted", "discharged")
    ),
    "join_bounds_missing"
  )
  # `bounds` is the third positional parameter.
  expect_identical(
    r8join_overlap(
      e,
      s,
      "[]",
      by = "patient_id",
      point = "event_date",
      endpoints_y = c("admitted", "discharged")
    ),
    r8join_overlap(
      e,
      s,
      by = "patient_id",
      point = "event_date",
      endpoints_y = c("admitted", "discharged"),
      bounds = "[]"
    )
  )
  refuses(
    r8join_overlap(
      e,
      s,
      by = "patient_id",
      point = "event_date",
      bounds = "[]"
    ),
    "join_overlap_sides"
  )
  refuses(
    r8join_overlap(
      e,
      s,
      by = "patient_id",
      point = "event_date",
      endpoints_y = "admitted",
      bounds = "[]"
    ),
    "join_endpoints_count"
  )
  inverted <- Raven(
    patient_id = 1L,
    admitted = as.Date("2026-02-01"),
    discharged = as.Date("2026-01-01")
  )
  err <- refuses(
    r8join_overlap(
      e,
      inverted,
      by = "patient_id",
      point = "event_date",
      endpoints_y = c("admitted", "discharged"),
      bounds = "[]"
    ),
    "join_endpoints_inverted"
  )
  expect_match(
    conditionMessage(err),
    "1 row of `y` has its `admitted` after its `discharged`.",
    fixed = TRUE
  )
})

test_that("an interval of a missing endpoint matches no row, with a message that verbosity 0 silences", {
  e <- events()
  s <- Raven(
    patient_id = c(1L, 2L),
    admitted = as.Date(c(NA, "2026-01-15")),
    discharged = as.Date(c("2026-01-08", "2026-01-20"))
  )
  call <- function(verbosity = 1L) {
    r8join_overlap(
      e,
      s,
      by = "patient_id",
      point = "event_date",
      endpoints_y = c("admitted", "discharged"),
      bounds = "[]",
      verbosity = verbosity
    )
  }
  command_end()
  m <- expect_message(j <- call(), class = "r8_cost")
  expect_s3_class(m, "r8_info_join_endpoints_missing")
  expect_identical(m[["function_name"]], "R8::join_overlap")
  expect_match(
    conditionMessage(m),
    "1 row of `y` holds a missing `admitted` or `discharged`, and matches no row.",
    fixed = TRUE
  )
  expect_identical(is.na(j[["admitted"]]), c(TRUE, TRUE, FALSE))
  expect_silent(call(0L))
  expect_null(command_end())
  # The dry run counts the rows of a missing endpoint.
  d <- expect_silent(r8dry_run(r8join_overlap(
    e,
    s,
    by = "patient_id",
    point = "event_date",
    endpoints_y = c("admitted", "discharged"),
    bounds = "[]"
  )))
  o <- d$join$ordered
  expect_identical(o$condition, "event_date in [admitted, discharged]")
  expect_identical(c(o$x_missing, o$y_missing), c(0L, 1L))
  op <- options(width = 80L)
  shown <- unclass(format(d))
  options(op)
  expect_match(
    shown,
    "missing: 0 rows of x and 1 row of y hold a missing ordered value",
    fixed = TRUE,
    all = FALSE
  )
})

test_that("an as-of join whose sort of x the memory limit refuses searches, says so, and verbosity 0 silences it", {
  # 2^21 rows of `y` in order and 2^20 rows of `x` in random order, without
  # `by`: sizes that call for the sorted merge, whose sort of `x` the match
  # admits beside the rest of its need. Every 1,024th row of `x` follows
  # every row of `y` and matches; the others precede them.
  y <- Raven(ty = seq_len(2^21) + 1000000L)
  i <- seq_len(2^20)
  x <- Raven(
    t = as.integer(ifelse(i %% 1024L == 0L, 4e6, (i * 104729) %% 1e6))
  )
  call <- function(verbosity = 1L) {
    r8join_asof(
      x,
      y,
      "t",
      by = character(),
      asof_y = "ty",
      how = "inner",
      verbosity = verbosity
    )
  }
  merged <- call()
  expect_identical(nrow(merged), 1024L)
  # The least limit under which the call runs admits the match and refuses
  # the sort of `x`; `y`, in order, takes no sort.
  limit <- suppressMessages(largest_need(call))
  command_end()
  with_opts(list(r8.memory_limit = limit), {
    seen <- list()
    searched <- withCallingHandlers(
      call(),
      r8_cost = function(m) {
        seen[[length(seen) + 1L]] <<- m
        invokeRestart("muffleMessage")
      }
    )
    expect_identical(
      vapply(seen, function(m) class(m)[[1L]], ""),
      c("r8_info_join_sort_memory", "r8_info_memory_share")
    )
    expect_identical(seen[[1L]][["function_name"]], "R8::join_asof")
    expect_match(
      conditionMessage(seen[[1L]]),
      "order `x` by `t` before the join: the join reads an `x` in that order without a sort",
      fixed = TRUE
    )
    expect_identical(searched, merged)
    expect_silent(call(0L))
  })
  expect_null(command_end())
})

test_that("an as-of join whose sort of a large group of y the memory limit refuses sorts it in place and says so", {
  # 2^17 rows of `y` out of order, one group without `by`, of both signs:
  # R8's radix sort copies the group and its pairs of key and row, and the
  # least limit under which the call runs admits the match and refuses those
  # copies.
  y <- Raven(ty = as.integer((seq_len(2^17) * 7919) %% 1000003) - 500000L)
  x <- Raven(t = as.integer(seq(-5e5, 5e5, length.out = 1000)))
  call <- function(verbosity = 1L) {
    r8join_asof(
      x,
      y,
      "t",
      by = character(),
      asof_y = "ty",
      verbosity = verbosity
    )
  }
  sorted <- call()
  limit <- suppressMessages(largest_need(call))
  command_end()
  with_opts(list(r8.memory_limit = limit), {
    seen <- list()
    placed <- withCallingHandlers(
      call(),
      r8_cost = function(m) {
        seen[[length(seen) + 1L]] <<- m
        invokeRestart("muffleMessage")
      }
    )
    expect_identical(class(seen[[1L]])[[1L]], "r8_info_join_sort_memory")
    expect_identical(seen[[1L]][["function_name"]], "R8::join_asof")
    expect_match(
      conditionMessage(seen[[1L]]),
      "The as-of join sorted 1 large group of `y` in place (131,072 rows) in ",
      fixed = TRUE
    )
    # The time of the sort in place, as the core writes a duration.
    expect_match(
      conditionMessage(seen[[1L]]),
      "\\(131,072 rows\\) in [0-9.]+ (ms|s), which takes about 1 to 6 times as long as the radix sort that its size calls for"
    )
    expect_match(
      conditionMessage(seen[[1L]]),
      "order `y` by `ty` before the join: the join reads a `y` in that order without a sort",
      fixed = TRUE
    )
    expect_identical(placed, sorted)
    expect_silent(call(0L))
  })
  expect_null(command_end())
})

test_that("an overlap join whose sort of a large group of y the memory limit refuses sorts it in place and says so", {
  # 2^17 intervals of `y` out of order by start, one group without `by`, of
  # both signs.
  start <- as.integer((seq_len(2^17) * 7919) %% 1000003) - 500000L
  y <- Raven(start = start, end = start + 10L)
  x <- Raven(t = as.integer(seq(-5e5, 5e5, length.out = 1000)))
  call <- function(verbosity = 1L) {
    r8join_overlap(
      x,
      y,
      "[]",
      by = character(),
      point = "t",
      endpoints_y = c("start", "end"),
      relationship = "many_to_many",
      verbosity = verbosity
    )
  }
  sorted <- call()
  limit <- suppressMessages(largest_need(call))
  command_end()
  with_opts(list(r8.memory_limit = limit), {
    seen <- list()
    placed <- withCallingHandlers(
      call(),
      r8_cost = function(m) {
        seen[[length(seen) + 1L]] <<- m
        invokeRestart("muffleMessage")
      }
    )
    expect_identical(class(seen[[1L]])[[1L]], "r8_info_join_sort_memory")
    expect_identical(seen[[1L]][["function_name"]], "R8::join_overlap")
    expect_match(
      conditionMessage(seen[[1L]]),
      "The overlap join sorted 1 large group of `y` in place (131,072 rows) in ",
      fixed = TRUE
    )
    # The time of the sort in place, as the core writes a duration.
    expect_match(
      conditionMessage(seen[[1L]]),
      "\\(131,072 rows\\) in [0-9.]+ (ms|s), which takes about 1 to 6 times as long as the radix sort that its size calls for"
    )
    expect_match(
      conditionMessage(seen[[1L]]),
      "order `y` by `start` before the join: the join reads a `y` in that order without a sort",
      fixed = TRUE
    )
    expect_identical(placed, sorted)
    expect_silent(call(0L))
  })
  expect_null(command_end())
})

test_that("the dry run and the plan of an ordered join state its match", {
  v <- visits()
  l <- labs()
  d <- r8dry_run(r8join_asof(
    v,
    l,
    by = "patient_id",
    asof = "visit_date",
    asof_y = "lab_date"
  ))
  expect_identical(d[["rows_after"]], 3L)
  o <- d$join$ordered
  expect_s3_class(o, "R8::OrderedJoinChanges")
  expect_identical(o$x, "visit_date")
  expect_identical(o$y, "lab_date")
  expect_identical(o$condition, "visit_date >= lab_date")
  expect_identical(c(o$x_missing, o$y_missing), c(0L, 0L))
  expect_identical(o$max_distance, NA_character_)
  op <- options(width = 80L)
  shown <- unclass(format(d))
  options(op)
  expect_match(
    shown,
    "match: visit_date >= lab_date",
    fixed = TRUE,
    all = FALSE
  )
  # The greatest distance as the call gives it.
  near <- r8dry_run(r8join_asof(
    v,
    l,
    by = "patient_id",
    asof = "visit_date",
    asof_y = "lab_date",
    max_distance = as.difftime(30, units = "days")
  ))
  expect_identical(near$join$ordered$max_distance, "30 days")
  op <- options(width = 80L)
  shown <- unclass(format(near))
  options(op)
  expect_match(
    shown,
    "match: visit_date >= lab_date, within 30 days",
    fixed = TRUE,
    all = FALSE
  )
  expect_null(
    r8dry_run(r8join(
      v,
      l,
      by = "patient_id",
      relationship = "many_to_many"
    ))$join$ordered
  )
  plan <- r8explain(r8join_asof(
    v,
    l,
    by = "patient_id",
    asof = "visit_date",
    asof_y = "lab_date"
  ))
  st <- as.data.frame(plan)
  expect_identical(
    st$label[st$stage == "match"],
    "left, visit_date >= lab_date"
  )
  expect_identical(plan$nodes[[1L]]$meta$index, "search")
  expect_match(
    plan$headline,
    "r8join_asof(): left as-of join by patient_id",
    fixed = TRUE
  )
  hash <- function(p) p$nodes[[1L]]$meta$plan_hash
  forward <- r8explain(r8join_asof(
    v,
    l,
    by = "patient_id",
    asof = "visit_date",
    asof_y = "lab_date",
    search_direction = "forward"
  ))
  expect_false(identical(hash(plan), hash(forward)))
  o <- r8explain(r8join_overlap(
    events(),
    stays(),
    by = "patient_id",
    point = "event_date",
    endpoints_y = c("admitted", "discharged"),
    bounds = "[)"
  ))
  so <- as.data.frame(o)
  expect_identical(
    so$label[so$stage == "match"],
    "left, event_date in [admitted, discharged)"
  )
  expect_identical(o$nodes[[1L]]$meta$index, "interval tree")
})
