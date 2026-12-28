# test-147-map.R
# ::R8::
# 2026- EDG rtemis.org

# Maps of a typed function over the items of a list or a vector, with constant
# arguments, in the container of the function's return type.

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

declared <- function(expr) {
  op <- options(r8.namespace = "maps")
  on.exit(options(op))
  expr
}

Fold <- declared(new_struct(
  "Fold",
  fields = list(rows = type_vec(type_integer()))
))
Model <- declared(new_struct(
  "Model",
  fields = list(n = type_integer(), m = type_double())
))
scores <- Raven(site = c("a", "a", "b", "b"), auc = c(0.81, 0.79, 0.85, 0.88))
folds <- list(one = Fold(rows = 1:2), two = Fold(rows = 3:4))
fold_auc <- declared(new_function(
  "fold_auc",
  function(fold = arg(Fold), data = arg(Raven)) mean(data$auc[fold$rows]),
  return_type = type_double()
))
fit <- declared(new_function(
  "fit",
  function(fold = arg(Fold), data = arg(Raven)) {
    Model(n = length(fold$rows), m = mean(data$auc[fold$rows]))
  },
  return_type = Model
))

test_that("a map of a list gives the container of the return type, with its names", {
  aucs <- r8map(folds, fold_auc, args = list(data = scores))
  expect_identical(aucs, c(one = 0.8, two = 0.865))
  models <- r8map(folds, fit, args = list(data = scores))
  expect_type(models, "list")
  expect_identical(names(models), c("one", "two"))
  expect_true(r8equal(models$two, Model(n = 2L, m = 0.865)))
  # An empty list gives an empty container of the type.
  expect_identical(
    r8map(list(), fold_auc, args = list(data = scores)),
    double()
  )
  expect_identical(r8map(list(), fit, args = list(data = scores)), list())
})

test_that("a map of a vector calls the function on each element", {
  sq <- declared(new_function(
    "sq",
    function(v = arg(type_double()), by = arg(type_double(), 1)) v^2 * by,
    return_type = type_double()
  ))
  expect_identical(r8map(c(a = 1, b = 2, c = 3), sq), c(a = 1, b = 4, c = 9))
  expect_identical(r8map(1:3 + 0, sq, args = list(by = 2)), c(2, 8, 18))
  is_long <- declared(new_function(
    "is_long",
    function(s = arg(type_character())) nchar(s) > 3L,
    return_type = type_logical()
  ))
  expect_identical(r8map(c("ab", "abcd"), is_long), c(FALSE, TRUE))
})

test_that("the tables of groups are items of a list", {
  site_fit <- declared(new_function(
    "site_fit",
    function(d = arg(Raven)) Model(n = nrow(d), m = mean(d$auc)),
    return_type = Model
  ))
  models <- r8map(split(scores, scores$site), site_fit)
  expect_identical(names(models), c("a", "b"))
  expect_identical(models$b$m, 0.865)
  # A table's columns take a function of one value per column.
  refuses(
    r8map(scores, site_fit, by = "site"),
    "not_mappable_function"
  )
})

twice <- declared(new_function(
  "twice",
  function(v = arg(type_vec(type_double())), by = arg(type_double(), 2)) v * by,
  return_type = type_vec(type_double())
))

test_that("a function that returns a vector gives a column of the rows over a table", {
  x <- Raven(v = c(1, 2, 3), w = c(4, 5, 7))
  m <- r8map(x, twice)
  expect_true(r8equal(m, Raven(v = c(2, 4, 6), w = c(8, 10, 14))))
  # `args` holds the function's other arguments.
  expect_identical(r8map(x, twice, args = list(by = 3))$w, c(12, 15, 21))
  refuses(r8map(x, twice, args = list(times = 3)), "unknown_parameter")
  # The rows are those of the values, the same number for each column.
  ends <- declared(new_function(
    "ends",
    function(v = arg(type_vec(type_double()))) c(min(v), max(v)),
    return_type = type_vec(type_double())
  ))
  expect_true(r8equal(r8map(x, ends), Raven(v = c(1, 3), w = c(4, 7))))
  # The declared type decides, and the length of one value does not.
  total <- declared(new_function(
    "total",
    function(v = arg(type_vec(type_double()))) sum(v),
    return_type = type_vec(type_double())
  ))
  expect_true(r8equal(r8map(x, total), Raven(v = 6, w = 16)))
  above <- declared(new_function(
    "above",
    function(v = arg(type_vec(type_double()))) v[v > 3],
    return_type = type_vec(type_double())
  ))
  e <- refuses(r8map(x, above), "map_lengths")
  expect_match(
    conditionMessage(e),
    "must return as many values for each column, not 0 for `v` and 3 for `w`.",
    fixed = TRUE
  )
  # A column that the function does not take is the error of its call.
  e <- refuses(
    r8map(Raven(v = c(1, 2), g = c("a", "b")), twice),
    "map_item_failed"
  )
  expect_match(conditionMessage(e), "item 2 (`g`)", fixed = TRUE)
  # Of no row, and of other kinds of cells.
  expect_identical(r8map(r8filter(x, rule(v > 100)), twice)$v, double())
  is_big <- declared(new_function(
    "is_big",
    function(v = arg(type_vec(type_double()))) v > 2,
    return_type = type_vec(type_logical())
  ))
  expect_identical(r8map(x, is_big)$v, c(FALSE, FALSE, TRUE))
})

test_that("a map of a value for each row keeps the mark of a sensitive column", {
  x <- r8set(
    Raven(crp = c(1, 3), age = c(40, 60)),
    unit = c(crp = "mg/L"),
    sensitive = c(age = TRUE)
  )
  facts <- function(m) {
    about <- r8columns(m)
    about[["sensitive"]][match(c("crp", "age"), about[["name"]])]
  }
  typed <- r8map(x, twice)
  computed <- r8map(x, calc(each() * 2))
  for (m in list(typed, computed)) {
    expect_identical(m$crp, c(2, 6))
    expect_identical(facts(m), c(FALSE, TRUE))
    expect_no_match(paste(format(m), collapse = "\n"), "120", fixed = TRUE)
  }
  # A function's vector has no unit of the column that it was computed from.
  expect_true(all(is.na(r8columns(typed)[["unit"]])))
})

test_that("every map over columns keeps the mark of a sensitive column", {
  x <- r8set(
    Raven(crp = c(1, 3, 5), age = c(40, 60, 81), g = c("a", "a", "b")),
    sensitive = c(age = TRUE)
  )
  two <- r8drop(x, "g")
  ends <- declared(new_function(
    "ends",
    function(v = arg(type_vec(type_double()))) c(min(v), max(v)),
    return_type = type_vec(type_double())
  ))
  total <- declared(new_function(
    "total",
    function(v = arg(type_vec(type_double()))) sum(v),
    return_type = type_double()
  ))
  maps <- list(
    # A function that returns a value for each row, another number of values, no
    # value, or one value.
    each_row = r8map(two, twice),
    with_args = r8map(two, twice, args = list(by = 3)),
    other_length = r8map(two, ends),
    no_row = r8map(r8filter(two, rule(crp > 100)), twice),
    one_value = r8map(two, total, verbosity = 0),
    one_value_by = r8map(x, total, by = "g", verbosity = 0),
    # An expression of a value for each row and of one value, and one that calls a
    # function.
    row_expression = r8map(two, calc(each() / max(each()))),
    summary = r8map(two, calc(max(each()))),
    summary_by = r8map(x, calc(max(each())), by = "g"),
    call = r8map(two, calc(total(each())), verbosity = 0)
  )
  for (i in names(maps)) {
    about <- r8columns(maps[[i]])
    marks <- about[["sensitive"]][match(c("crp", "age"), about[["name"]])]
    expect_identical(marks, c(FALSE, TRUE), info = i)
  }
  # A column that is computed from a sensitive one by its expression is sensitive.
  mixed <- r8columns(r8map(two, calc(each("crp") * age)))
  expect_true(mixed[["sensitive"]][match("crp", mixed[["name"]])])
})

test_that("an expression of calc() with a value for each row keeps the rows", {
  x <- Raven(g = c("a", "a", "b"), v = c(1, 2, 4), w = c(5, 10, 2))
  scaled <- r8map(x, calc(each("v", "w") / max(each("v", "w"))))
  expect_true(r8equal(
    scaled,
    Raven(v = c(0.25, 0.5, 1), w = c(0.5, 1, 0.2))
  ))
  expect_identical(
    names(r8map(x, calc(each("v") * 2, names = "twice"))),
    "twice"
  )
  # One value for each column stays one row, and `by` one row for each group.
  expect_identical(nrow(r8map(x, calc(max(each("v", "w"))))), 1L)
  expect_identical(nrow(r8map(x, calc(max(each())), by = "g")), 2L)
  # A value for each row has no group.
  e <- refuses(
    r8map(x, calc(each("v") * 2), by = "g"),
    "expression_problems"
  )
  expect_identical(e$problems$code, "calc_summary")
})

test_that("a dry run and a plan of a map of a value for each row are those of its call", {
  x <- Raven(v = c(1, 2, 3), w = c(4, 5, 7))
  d <- r8dry_run(r8map(x, twice))
  expect_match(paste(format(d), collapse = "\n"), "\\bw +\\S+ retyped")
  d <- r8dry_run(r8map(x, calc(each() * 2)))
  expect_identical(d$rows_after, 3L)
  expect_s3_class(r8explain(r8map(x, twice)), "r8_plan")
  expect_s3_class(r8explain(r8map(x, calc(each() * 2))), "r8_plan")
  refuses(r8dry_run(r8map(x, twice, by = "v")), "by_of_columns")
})

test_that("by is refused for a function that returns a vector, naming the map over groups", {
  x <- Raven(g = c("a", "a", "b"), v = c(1, 2, 3))
  e <- refuses(r8map(x, twice, by = "g"), "by_of_columns")
  suggested <- "lapply(split(r8drop(x, \"g\"), x[[\"g\"]]), r8map, f)"
  expect_match(conditionMessage(e), suggested, fixed = TRUE)
  # The call suggested runs as written.
  made <- eval(str2lang(suggested), list(x = x, f = twice))
  expect_identical(names(made[["a"]]), "v")
  expect_identical(made[["a"]]$v, c(2, 4))
  expect_identical(made[["b"]]$v, 6)
  # Several keys, and a `by` that is no text.
  x <- Raven(g = c("a", "b"), h = c("c", "d"), v = c(1, 2))
  e <- refuses(r8map(x, twice, by = c("g", "h")), "by_of_columns")
  expect_match(conditionMessage(e), "which `split()` gives", fixed = TRUE)
  expect_error(r8map(x, twice, by = 1), class = "r8_error")
})

test_that("calc() refuses a function that returns several values, naming its return type and the map over groups", {
  x <- Raven(g = c("a", "a", "b"), v = c(1, 2, 3))
  for (call in list(
    quote(r8map(x, calc(twice(each("v"))))),
    quote(r8summarize(x, list(m = calc(twice(v))))),
    quote(r8set(x, list(m = calc(twice(v)))))
  )) {
    e <- refuses(eval(call), "expression_problems")
    m <- conditionMessage(e)
    expect_identical(e$problems$code, "rule_call_type")
    expect_match(m, "vector of double", fixed = TRUE)
    expect_false(grepl("an array of", m, fixed = TRUE))
    expect_match(m, "r8map(split(x, x[[key]]), f)", fixed = TRUE)
  }
})

test_that("the arguments of a map are checked before its calls", {
  refuses(
    r8map(folds, fold_auc, args = list(dat = scores)),
    "unknown_parameter"
  )
  refuses(
    r8map(folds, fold_auc, args = list(fold = 1)),
    "not_mappable_function"
  )
  refuses(
    r8map(folds, fold_auc, args = list(scores)),
    "not_args"
  )
  refuses(
    r8map(folds, fold_auc, by = "auc"),
    "by_of_items"
  )
  untyped <- declared(new_function("untyped", function(v = arg(type_double())) {
    v
  }))
  refuses(r8map(1:2 + 0, untyped), "not_mappable_function")
  # The function is refused before its arguments.
  refuses(r8map(1:2 + 0, untyped, args = list(1)), "not_mappable_function")
  refuses(
    r8map(folds, fold_auc, args = list(data = scores, data = scores)),
    "name_repeated"
  )
  refuses(r8map(folds, function(f) 1), "method_missing")
  refuses(r8map(folds, calc(mean(each()))), "method_missing")
})

test_that("an error of a call names its item, and the map gives nothing", {
  e <- expect_error(
    r8map(list(one = folds$one, two = 1), fold_auc, args = list(data = scores)),
    class = "r8_error_map_item_failed"
  )
  expect_match(conditionMessage(e), "failed on item 2 (`two`).", fixed = TRUE)
  expect_s3_class(e$parent, "r8_value_error")
})

# `expr` with the option `r8.progress` set to `hook`.
with_hook <- function(hook, expr) {
  op <- options(r8.progress = hook)
  on.exit(options(op))
  expr
}

# A hook that records the events of a map's progress.
recorder <- function() {
  log <- new.env(parent = emptyenv())
  log[["events"]] <- list()
  add <- function(...) {
    log[["events"]][[length(log[["events"]]) + 1L]] <- list(...)
  }
  log[["hook"]] <- list(
    begin = function(total, label, kind) {
      add(event = "begin", total = total, label = label, kind = kind)
      "handle"
    },
    update = function(handle, current) {
      add(event = "update", handle = handle, current = current)
    },
    end = function(handle, status) add(event = "end", status = status)
  )
  log
}

slow <- declared(new_function(
  "slow",
  function(v = arg(type_double())) {
    Sys.sleep(0.02)
    v
  },
  return_type = type_double()
))
# A short map calls a function that does not sleep: on r-universe's machines
# of macOS, three calls of `slow` ran past 0.2 s.
fast <- declared(new_function(
  "fast",
  function(v = arg(type_double())) v,
  return_type = type_double()
))

test_that("a long map reports its progress to the hook, a short one nothing", {
  log <- recorder()
  expect_identical(
    with_hook(log[["hook"]], r8map(as.double(1:20), slow)),
    as.double(1:20)
  )
  kinds <- vapply(log[["events"]], `[[`, "", "event")
  expect_identical(kinds[[1L]], "begin")
  expect_identical(kinds[[length(kinds)]], "end")
  expect_true("update" %in% kinds)
  begin <- log[["events"]][[1L]]
  expect_identical(
    begin[c("total", "label", "kind")],
    list(total = 20L, label = attr(slow, "r8_function"), kind = "R8::map")
  )
  expect_identical(log[["events"]][[length(kinds)]][["status"]], "completed")
  current <- unlist(lapply(
    Filter(function(e) e[["event"]] == "update", log[["events"]]),
    `[[`,
    "current"
  ))
  expect_true(all(diff(current) >= 0))
  expect_identical(current[[length(current)]], 20L)
  # A map that ends within 0.2 s calls no hook.
  quick <- recorder()
  with_hook(quick[["hook"]], r8map(c(1, 2, 3), fast))
  expect_length(quick[["events"]], 0L)
})

test_that("a map that fails ends its progress with the error", {
  log <- recorder()
  failing <- declared(new_function(
    "failing",
    function(v = arg(type_double())) {
      Sys.sleep(0.03)
      if (v > 10) {
        stop("too large")
      }
      v
    },
    return_type = type_double()
  ))
  expect_error(
    with_hook(log[["hook"]], r8map(as.double(1:12), failing)),
    class = "r8_error_map_item_failed"
  )
  last <- log[["events"]][[length(log[["events"]])]]
  expect_identical(
    last[c("event", "status")],
    list(event = "end", status = "failed")
  )
})

test_that("a map that R leaves by a jump ends its progress aborted", {
  # A condition that is not an error, caught by an exiting handler around the
  # map, leaves it once the hook has begun: from the call of an item, from the
  # hook's `update` of a map over a table's columns, and from the body in R of
  # the typed function that such a map calls.
  stop_map <- function() {
    signalCondition(structure(
      class = c("stop_map", "condition"),
      list(message = "stop", call = NULL)
    ))
  }
  items <- declared(new_function(
    "stop_items",
    function(v = arg(type_double())) {
      Sys.sleep(0.05)
      if (v >= 8) {
        stop_map()
      }
      v
    },
    return_type = type_double()
  ))
  log <- recorder()
  left <- tryCatch(
    with_hook(log[["hook"]], r8map(as.double(1:12), items)),
    stop_map = function(cnd) "left"
  )
  expect_identical(left, "left")
  last <- log[["events"]][[length(log[["events"]])]]
  expect_identical(
    last[c("event", "status")],
    list(event = "end", status = "aborted")
  )
  log <- recorder()
  update <- log[["hook"]][["update"]]
  log[["hook"]][["update"]] <- function(handle, current) {
    update(handle, current)
    stop_map()
  }
  slow_first <- declared(new_function(
    "slow_first",
    function(v = arg(type_vec(type_double()))) {
      Sys.sleep(0.05)
      v[[1L]]
    },
    return_type = type_double()
  ))
  left <- tryCatch(
    with_hook(
      log[["hook"]],
      r8map(
        Raven(g = 1:12, a = as.double(1:12)),
        slow_first,
        by = "g",
        verbosity = 0L
      )
    ),
    stop_map = function(cnd) "left"
  )
  expect_identical(left, "left")
  events <- vapply(log[["events"]], `[[`, "", "event")
  expect_identical(events, c("begin", "update", "end"))
  expect_identical(log[["events"]][[3L]][["status"]], "aborted")
  # The jump restores the mode of the messages that the map at verbosity 0
  # set: the next map raises its note. Its calls do not sleep, so that it ends
  # within 0.2 s and writes no line.
  first <- declared(new_function(
    "first",
    function(v = arg(type_vec(type_double()))) v[[1L]],
    return_type = type_double()
  ))
  ran_in_r(r8map(Raven(g = 1:2, a = c(1, 2)), first, by = "g"))
  stop_late <- declared(new_function(
    "stop_late",
    function(v = arg(type_vec(type_double()))) {
      Sys.sleep(0.05)
      if (v[[1L]] >= 8) {
        stop_map()
      }
      v[[1L]]
    },
    return_type = type_double()
  ))
  log <- recorder()
  left <- tryCatch(
    with_hook(
      log[["hook"]],
      r8map(
        Raven(g = 1:12, a = as.double(1:12)),
        stop_late,
        by = "g",
        verbosity = 0L
      )
    ),
    stop_map = function(cnd) "left"
  )
  expect_identical(left, "left")
  last <- log[["events"]][[length(log[["events"]])]]
  expect_identical(
    last[c("event", "status")],
    list(event = "end", status = "aborted")
  )
})

# A table whose groups of `g` each hold two rows of `a`, one row of each key
# `k` of a pivot.
jumps_table <- Raven(
  g = rep(1:3, each = 2L),
  k = rep(c("a", "b"), 3L),
  a = as.double(1:6)
)

# The table functions whose calls of the typed function `f` R8's Rust makes,
# each over the column `a` of `jumps_table` by the groups of `g`, at
# verbosity 0: a map, a summary, a computed column, and a pivot's aggregate.
table_calls <- function(f) {
  x <- jumps_table
  list(
    map = function() r8map(x, calc(f(each("a"))), by = "g", verbosity = 0L),
    summarize = function() {
      r8summarize(x, list(m = calc(f(a))), by = "g", verbosity = 0L)
    },
    set = function() r8set(x, list(m = calc(f(a))), by = "g", verbosity = 0L),
    pivot = function() {
      r8pivot(
        x,
        "k",
        by = "g",
        aggregates = list(m = calc(f(a))),
        verbosity = 0L
      )
    }
  )
}

# A typed function whose body is R code: the mean of its cells, or `jump()`
# where the first cell is above 2, from the second group of `jumps_table` on.
jumping <- function(name, jump) {
  declared(new_function(
    name,
    function(v = arg(type_vec(type_double()))) {
      if (v[[1L]] > 2) {
        jump()
      }
      mean(v)
    },
    return_type = type_double()
  ))
}

mean_in_r <- declared(new_function(
  "mean_in_r",
  function(v = arg(type_vec(type_double()))) mean(v),
  return_type = type_double()
))

# A map runs after a jump out of another: R8 holds no jump and keeps no scope
# of a held jump, and the call's state is restored.
expect_map_runs <- function() {
  expect_identical(
    r8map(jumps_table, calc(mean_in_r(each("a"))), by = "g", verbosity = 0L)$a,
    c(1.5, 3.5, 5.5)
  )
}

scenario(
  "F64",
  "an interrupt during the calls of a typed function on a table stays an interrupt",
  situation = "A user presses Ctrl-C while r8map(), r8summarize(), r8set(), or r8pivot() calls a typed function whose body is R code on each group of a table, or while r8map() calls it on each item of a list.",
  risk = "The code between the user's session and the body ends the interrupt as an error of the call, whose cause is a long printed call, and a handler of the interrupt around the call never runs.",
  result = "The interrupt reaches the user's code as R's interrupt, as it does from a plain R loop, and the next call of R8 runs.",
  code = {
    skip_on_os("windows")
    # R takes an interrupt raised in the session at its next check of the
    # user's interrupt, here inside `Sys.sleep()`.
    # A shell script's `&` starts a job that ignores SIGINT, in which these
    # expectations fail: a script runs this file in its foreground.
    # The first use of `Sys.sleep()` loads it, and an interrupt during the load
    # makes the next use warn.
    Sys.sleep(0)
    interrupt_now <- function() {
      tools::pskill(Sys.getpid(), tools::SIGINT)
      for (i in seq_len(200L)) {
        Sys.sleep(0.01)
      }
    }
    interrupting <- jumping("interrupting", interrupt_now)
    for (call in table_calls(interrupting)) {
      out <- tryCatch(call(), interrupt = function(cnd) "interrupted")
      expect_identical(out, "interrupted")
      expect_map_runs()
    }
    # A map of a list calls the function from R.
    interrupting_item <- declared(new_function(
      "interrupting_item",
      function(v = arg(type_double())) {
        if (v > 2) {
          interrupt_now()
        }
        v
      },
      return_type = type_double()
    ))
    out <- tryCatch(
      r8map(as.double(1:4), interrupting_item, verbosity = 0L),
      interrupt = function(cnd) "interrupted"
    )
    expect_identical(out, "interrupted")
    expect_map_runs()
  }
)

test_that("invokeRestart() in a body in R reaches a restart around a table function", {
  restarting <- jumping("restarting", function() {
    invokeRestart("leave_call", "restarted")
  })
  for (call in table_calls(restarting)) {
    out <- withRestarts(call(), leave_call = function(v) v)
    expect_identical(out, "restarted")
    expect_map_runs()
  }
})

test_that("an exiting handler around a table function takes a condition of a body in R", {
  leaving <- jumping("leaving", function() {
    signalCondition(structure(
      class = c("leave_call", "condition"),
      list(message = "leave", call = NULL)
    ))
  })
  for (call in table_calls(leaving)) {
    out <- tryCatch(call(), leave_call = function(cnd) "left")
    expect_identical(out, "left")
    expect_map_runs()
  }
})

test_that("a return() through a body in R leaves a table function", {
  # `callCC()` returns from its frame when `exit$k()` is called.
  exit <- new.env(parent = emptyenv())
  returning <- jumping("returning", function() exit[["k"]]("returned"))
  for (call in table_calls(returning)) {
    out <- callCC(function(k) {
      exit[["k"]] <- k
      call()
    })
    expect_identical(out, "returned")
    expect_map_runs()
  }
})

test_that("an error of R in a body in R is the error of the call that names its group", {
  failing <- jumping("failing_in_r", function() stop("too large"))
  for (call in table_calls(failing)) {
    e <- expect_error(call(), class = "r8_error_calc_call_failed")
    expect_s3_class(e$parent, "simpleError")
    expect_identical(conditionMessage(e$parent), "too large")
    expect_map_runs()
  }
})

test_that("the error of a body in R reaches the handlers around a table function with the body's frames", {
  failing <- jumping("failing_frames", function() stop("too large"))
  for (name in names(table_calls(failing))) {
    call <- table_calls(failing)[[name]]
    seen <- NULL
    e <- tryCatch(
      withCallingHandlers(call(), error = function(cnd) {
        if (is.null(seen)) {
          seen <<- list(
            class = class(cnd)[[1L]],
            body = any(vapply(
              sys.calls(),
              function(c) identical(c[[1L]], quote(jump)),
              NA
            ))
          )
        }
      }),
      error = identity
    )
    expect_identical(seen$class, "r8_error_calc_call_failed", info = name)
    expect_true(seen$body, info = name)
    expect_s3_class(e$parent, "simpleError")
    # The condition's call is the user's call of the table function.
    expect_identical(
      conditionCall(e)[[1L]],
      as.name(paste0("r8", name)),
      info = name
    )
    expect_map_runs()
  }
})

test_that("a map of a table's columns counts groups times columns", {
  log <- recorder()
  # 12 calls of 0.05 s: the map runs past the 0.2 s at which the hook begins
  # by several of the report points that Rust counts.
  slow_mean <- declared(new_function(
    "slow_mean",
    function(v = arg(type_vec(type_double()))) {
      Sys.sleep(0.05)
      mean(v)
    },
    return_type = type_double()
  ))
  x <- Raven(g = rep(1:6, each = 2L), a = runif(12L), b = runif(12L))
  with_hook(log[["hook"]], ran_in_r(r8map(x, slow_mean, by = "g")))
  expect_identical(log[["events"]][[1L]][["total"]], 12L)
  refuses(
    with_hook(list(begin = 1), r8map(c(1, 2), slow)),
    "not_progress_hook"
  )
})

# A hook of `log` (`recorder()`) that also takes the plan of the run, and whose
# `update` runs `at_update` after it records its event.
planned <- function(log, at_update = function() NULL) {
  hook <- log[["hook"]]
  update <- hook[["update"]]
  hook[["update"]] <- function(handle, current) {
    update(handle, current)
    at_update()
  }
  hook[["stages"]] <- function(handle, plan) {
    status <- plan$nodes[[1L]]$status
    log[["events"]][[length(log[["events"]]) + 1L]] <-
      list(event = "stages", status = status)
  }
  hook
}
events_of <- function(log) vapply(log[["events"]], `[[`, "", "event")
statuses_of <- function(log) unlist(lapply(log[["events"]], `[[`, "status"))

test_that("an error of the hook is the error of a map over items, with its own condition", {
  # The hook begins at the first report after 0.2 s, and its first `update`
  # fails.
  log <- recorder()
  hook <- planned(log, function() {
    stop(errorCondition("no console", class = "hook_error"))
  })
  seen <- 0L
  e <- expect_error(
    withCallingHandlers(
      with_hook(hook, r8map(as.double(1:20), slow)),
      hook_error = function(cnd) seen <<- seen + 1L
    ),
    class = "hook_error"
  )
  expect_identical(conditionMessage(e), "no console")
  expect_false(inherits(e, "r8_error_map_item_failed"))
  expect_identical(seen, 1L)
  expect_identical(events_of(log), c("begin", "update", "stages", "end"))
  expect_identical(statuses_of(log), c("failed", "failed"))
  # An error of `end` is the map's error too.
  log <- recorder()
  hook <- log[["hook"]]
  hook[["end"]] <- function(handle, status) stop("no end")
  expect_error(with_hook(hook, r8map(as.double(1:20), slow)), "no end")
  expect_length(R8:::r8_bench_take(), 0L)
})

test_that("a jump out of the hook or of a call ends a map over items aborted, with its plan", {
  leave <- function() {
    signalCondition(structure(
      class = c("leave_map", "condition"),
      list(message = "leave", call = NULL)
    ))
  }
  left <- function(expr) tryCatch(expr, leave_map = function(cnd) "left")
  log <- recorder()
  hook <- planned(log, leave)
  expect_identical(
    left(with_hook(hook, r8map(as.double(1:20), slow))),
    "left"
  )
  expect_identical(events_of(log), c("begin", "update", "stages", "end"))
  expect_identical(statuses_of(log), c("aborted", "aborted"))
  # From the call of an item, once the hook has begun.
  leaving <- declared(new_function(
    "leaving",
    function(v = arg(type_double())) {
      Sys.sleep(0.03)
      if (v >= 12) {
        leave()
      }
      v
    },
    return_type = type_double()
  ))
  log <- recorder()
  expect_identical(
    left(with_hook(planned(log), r8map(as.double(1:12), leaving))),
    "left"
  )
  events <- events_of(log)
  expect_identical(events[[1L]], "begin")
  expect_identical(utils::tail(events, 2L), c("stages", "end"))
  expect_identical(statuses_of(log), c("aborted", "aborted"))
  # A map over items inside the call of a map of a table, whose calls Rust
  # makes: the jump out of the hook leaves both maps, each ended once.
  inner <- declared(new_function(
    "inner",
    function(v = arg(type_vec(type_double()))) sum(r8map(v, slow)),
    return_type = type_double()
  ))
  log <- recorder()
  x <- Raven(g = c(1L, 1L), a = as.double(1:2))
  long <- Raven(g = rep(1L, 20L), a = as.double(1:20))
  expect_identical(
    left(with_hook(planned(log, leave), r8map(long, inner, by = "g"))),
    "left"
  )
  expect_identical(events_of(log), c("begin", "update", "stages", "end"))
  # The next maps are outer maps, which run, and end within 0.2 s.
  expect_identical(r8map(c(1, 2), fast), c(1, 2))
  short <- declared(new_function(
    "short",
    function(v = arg(type_vec(type_double()))) sum(r8map(v, fast)),
    return_type = type_double()
  ))
  ran_in_r(expect_identical(r8map(x, short, by = "g")[["a"]], 3))
})

test_that("a map reads the option r8.progress once", {
  # A hook that removes itself as the map begins takes the map's end, its
  # plan, and its end line.
  for (of_table in c(FALSE, TRUE)) {
    log <- recorder()
    hook <- planned(log)
    begin <- hook[["begin"]]
    hook[["begin"]] <- function(total, label, kind) {
      options(r8.progress = NULL)
      begin(total, label, kind)
    }
    phases <- character()
    hook[["message"]] <- function(event) phases <<- c(phases, event[["phase"]])
    slow_first <- declared(new_function(
      "slow_only",
      function(v = arg(type_vec(type_double()))) {
        Sys.sleep(0.02)
        v[[1L]]
      },
      return_type = type_double()
    ))
    said <- capture.output(
      type = "message",
      with_hook(
        hook,
        if (of_table) {
          x <- Raven(g = 1:20, a = as.double(1:20))
          ran_in_r(r8map(x, slow_first, by = "g"))
        } else {
          r8map(as.double(1:20), slow)
        }
      )
    )
    expect_identical(said, character())
    expect_identical(phases, c("start", "end"))
    expect_identical(statuses_of(log), c("completed", "completed"))
  }
})

test_that("rtemis.core draws the progress of a map under its own", {
  skip_if_not_installed("rtemis.core")
  begin <- getExportedValue("rtemis.core", "progress_begin")
  update <- getExportedValue("rtemis.core", "progress_update")
  end <- getExportedValue("rtemis.core", "progress_end")
  hook <- list(
    begin = function(total, label, kind) {
      begin(total, label = label, kind = kind, output_type = "plain")
    },
    update = function(handle, current) update(handle, current = current),
    end = function(handle, status) end(handle, status = status)
  )
  drawn <- capture.output(type = "message", {
    outer <- begin(2L, label = "Outer", output_type = "plain")
    out <- with_hook(hook, r8map(as.double(1:15), slow))
    update(outer)
    end(outer)
  })
  expect_identical(out, as.double(1:15))
  expect_true(any(grepl(
    paste(attr(slow, "r8_function"), "15/15 completed"),
    drawn,
    fixed = TRUE
  )))
})

test_that("a long map writes where it runs at verbosity 1, and nothing at 0", {
  x <- Raven(g = rep(1:6, each = 2L), a = runif(12L), b = runif(12L))
  slow_sum <- declared(new_function(
    "slow_sum",
    function(v = arg(type_vec(type_double()))) {
      Sys.sleep(0.03)
      sum(v)
    },
    return_type = type_double()
  ))
  q <- attr(slow_sum, "r8_function")
  lines <- character()
  m <- withCallingHandlers(
    ran_in_r(r8map(x, slow_sum, by = "g")),
    message = function(cnd) {
      lines <<- c(lines, conditionMessage(cnd))
      invokeRestart("muffleMessage")
    }
  )
  expect_length(lines, 2L)
  expect_match(
    lines[[1L]],
    paste0(
      "^[0-9-]+ [0-9:]+ r8map\\(\\): ",
      q,
      " over 2 columns and 6 groups, 12 calls, in Rust, with the body of `",
      q,
      "` in R \\[r8map\\]\n$"
    )
  )
  expect_match(
    lines[[2L]],
    "r8map\\(\\): completed in [0-9.]+ s, CPU [0-9.]+ s of [0-9]+ threads?, in Rust,"
  )
  # A list's map runs in R. Its 20 calls of `slow` run about 0.4 s, so that it
  # reports after 0.2 s, which writes its start line, whatever the precision of
  # `Sys.sleep()`.
  lines <- character()
  withCallingHandlers(
    r8map(as.double(1:20), slow),
    message = function(cnd) {
      lines <<- c(lines, conditionMessage(cnd))
      invokeRestart("muffleMessage")
    }
  )
  expect_match(
    lines[[1L]],
    "over 20 items, 20 calls, in R [r8map]",
    fixed = TRUE
  )
  # The messages are R's: suppressMessages() silences them; verbosity 0 and a
  # short map write none.
  expect_silent(suppressMessages(r8map(x, slow_sum, by = "g")))
  # An exiting handler of the start line, which R8's Rust writes during the
  # map, ends the map there, and the next map runs.
  expect_identical(
    tryCatch(r8map(x, slow_sum, by = "g"), message = function(cnd) "caught"),
    "caught"
  )
  expect_silent(m2 <- suppressMessages(r8map(x, slow_sum, by = "g")))
  expect_true(r8equal(m2, m))
  expect_silent(r8map(x, slow_sum, by = "g", verbosity = 0L))
  expect_silent(r8map(c(1, 2), fast))
  refuses(
    r8map(c(1, 2), slow, verbosity = -1),
    "value_problems_argument"
  )
  # A hook with `message` receives the events; one without receives begin and
  # end in their place.
  log <- recorder()
  events <- list()
  hook <- c(
    log[["hook"]],
    list(message = function(event) {
      events[[length(events) + 1L]] <<- event
    })
  )
  # The map's lines are signaled for every handler, and the hook takes their
  # printing: nothing is written.
  expect_identical(
    capture.output(
      type = "message",
      invisible(with_hook(hook, ran_in_r(r8map(x, slow_sum, by = "g"))))
    ),
    character()
  )
  expect_identical(vapply(events, `[[`, "", "phase"), c("start", "end"))
  expect_identical(events[[1L]][["caller"]], "R8::map")
  expect_s3_class(events[[1L]][["time"]], "POSIXct")
  quiet <- recorder()
  expect_silent(
    with_hook(quiet[["hook"]], ran_in_r(r8map(x, slow_sum, by = "g")))
  )
  expect_identical(quiet[["events"]][[1L]][["event"]], "begin")
})

test_that("every message of R8 reaches one channel in one layout", {
  # `.message()` is the writer of r8map() and of the packages built on R8.
  lines <- character()
  withCallingHandlers(
    .message("labs.csv: 40 rows.", "R8::read_table"),
    message = function(cnd) {
      lines <<- c(lines, conditionMessage(cnd))
      invokeRestart("muffleMessage")
    }
  )
  expect_match(
    lines,
    "^[0-9-]+ [0-9:]+ labs.csv: 40 rows. \\[r8read_table\\]\n$"
  )
  seen <- NULL
  op <- options(r8.progress = list(message = function(event) seen <<- event))
  on.exit(options(op))
  expect_silent(.message("labs.csv: 40 rows.", "R8::read_table"))
  expect_identical(
    seen[c("level", "phase", "text", "caller")],
    list(
      level = "info",
      phase = "end",
      text = "labs.csv: 40 rows.",
      caller = "R8::read_table"
    )
  )
  expect_s3_class(seen[["time"]], "POSIXct")
})

test_that("a message of two lines writes two, and escapes a line break within one", {
  lines <- c("Read labs.csv.", "  text: `a\nb`.")
  text_of <- function(type) {
    m <- expect_message(with_opts(
      list(r8.output_type = type),
      .message(lines, "R8::read_table")
    ))
    conditionMessage(m)
  }
  expected <- "^[0-9-]+ [0-9:]+ Read labs.csv.\n  text: `a\\\\nb`. \\[r8read_table\\]\n$"
  expect_match(text_of("plain"), expected)
  ansi <- text_of("ansi")
  expect_match(ansi, "\033[", fixed = TRUE)
  expect_match(signal_plain(ansi), expected)
  # The hook takes the lines as one text, a name as the caller gives it.
  seen <- NULL
  hook <- list(message = function(event) seen <<- event)
  with_opts(list(r8.progress = hook), .message(lines, "R8::read_table"))
  expect_identical(seen[["text"]], "Read labs.csv.\n  text: `a\nb`.")
})

test_that("a map of no item to date-times has the zone of the return type", {
  for (zone in list("Asia/Tokyo", "UTC", NULL)) {
    at <- declared(new_function(
      "at",
      function(v = arg(type_double())) .POSIXct(v, tz = zone %||% ""),
      return_type = type_posixct(zone = zone, allow_missing = TRUE)
    ))
    some <- r8map(c(0, 1), at)
    expect_identical(some, .POSIXct(c(0, 1), tz = zone %||% ""))
    expect_identical(r8map(double(), at), some[0L])
  }
})

test_that("r8map() checks the constants of args first, and refuses arrays and classed vectors", {
  scaled_by <- new_function(
    "scaled_by",
    function(x = arg(type_double()), by = arg(type_double(min = 0))) x * by,
    return_type = type_double()
  )
  bad <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  # An input without items checks the constants too.
  bad(
    r8map(double(), scaled_by, args = list(by = "a")),
    "value_problems_argument"
  )
  bad(
    r8map(c(1, 2), scaled_by, args = list(by = -1)),
    "value_problems_argument"
  )
  expect_identical(r8map(c(1, 2), scaled_by, args = list(by = 2)), c(2, 4))
  bad(r8map(matrix(c(1, 2, 3, 4), 2), scaled_by), "method_missing")
  bad(r8map(factor("a"), scaled_by), "method_missing")
  bad(r8map(Sys.Date(), scaled_by), "method_missing")
  # A table of any type upcasts to a raven.
  V <- new_table_type("UpV", columns = list(a = type_double()))
  expect_s3_class(r8upcast(V(a = 1), Raven), "R8::Raven")
  rows_of <- new_function("rows_of", function(d = arg(Raven)) nrow(d))
  expect_error(rows_of(V(a = 1)), class = "r8_error_value_problems_argument")
})
