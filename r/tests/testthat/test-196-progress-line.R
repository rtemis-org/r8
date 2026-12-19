# test-196-progress-line.R
# ::R8::
# 2026- EDG rtemis.org

# The progress line that a long map draws in an interactive session: the
# stack of the open maps on one line, written over itself to standard error.
# Tests run in a session that is not interactive, so each test of the line
# sets the console of R8's tests (`r8_progress_force()`), in which the session
# draws in ASCII, and reads what the line writes to standard error.
# spec: R8/raven#summaries

declared <- function(expr) {
  op <- options(r8.namespace = "lines")
  on.exit(options(op))
  expr
}

# Ends the current command, as R8's task callback does when a top-level
# command completes, which a test run reaches only when it ends: the messages
# that the callback writes, taken, among them the line of the end lines of
# maps that the command counted of each kind, with their codes in the
# attribute `codes`, or `NULL` without one. The callback is removed.
command_ended <- function() {
  said <- NULL
  codes <- NULL
  withCallingHandlers(
    R8:::r8_command_end(),
    message = function(m) {
      said <<- c(said, conditionMessage(m))
      codes <<- c(codes, m[["code"]])
      invokeRestart("muffleMessage")
    }
  )
  removeTaskCallback(R8:::R8_COMMAND_END)
  if (!is.null(said)) {
    attr(said, "codes") <- codes
  }
  said
}

# What `expr`, run as one top-level command, writes to standard error: a list
# of `value`, the value of `expr`; `text`, the text written; and `ended`, what
# the command's end writes (`command_ended()`).
printed <- function(expr) {
  command_ended()
  value <- NULL
  text <- capture.output(type = "message", value <- expr)
  list(
    value = value,
    text = paste(text, collapse = "\n"),
    ended = command_ended()
  )
}

# What `expr` writes where the session draws the progress line, `width`
# columns wide, in ASCII, as `printed()` gives it.
drawn <- function(expr, width = 80L) {
  r8_progress_force(width, FALSE)
  on.exit(r8_progress_force(NULL, FALSE))
  printed(expr)
}

# The lines drawn in `text`: each piece that a carriage return starts and
# that begins with the spinner.
frames <- function(text) {
  pieces <- strsplit(text, "\r", fixed = TRUE)[[1L]]
  grep("^[|/\\\\-] ", pieces, value = TRUE)
}

# A carriage return, spaces, and a carriage return: the line cleared.
CLEARED <- "\r +\r"

slow <- declared(new_function(
  "slow",
  function(v = arg(type_double())) {
    Sys.sleep(0.02)
    v
  },
  return_type = type_double()
))
fast <- declared(new_function(
  "fast",
  function(v = arg(type_double())) v,
  return_type = type_double()
))
slow_mean <- declared(new_function(
  "slow_mean",
  function(v = arg(type_vec(type_double()))) {
    Sys.sleep(0.03)
    mean(v)
  },
  return_type = type_double()
))
# A map of 3 items, each a map of 20 calls of `slow`. An inner map runs about
# 0.4 s, so that it reports after 0.2 s, which opens its level, and ends after
# 0.2 s, which writes its end line, whatever the precision of `Sys.sleep()`.
nested <- declared(new_function(
  "nested",
  function(v = arg(type_double())) sum(r8map(as.double(1:20), slow)) + v,
  return_type = type_double()
))
q_slow <- attr(slow, "r8_function")
q_nested <- attr(nested, "r8_function")
q_slow_mean <- attr(slow_mean, "r8_function")
table <- Raven(
  g = rep(1:6, each = 2L),
  a = as.double(1:12),
  b = as.double(12:1)
)

test_that("a long map draws the progress line in place of its start line", {
  out <- drawn(r8map(as.double(1:20), slow))
  expect_identical(out$value, as.double(1:20))
  lines <- frames(out$text)
  expect_gt(length(lines), 0L)
  expect_match(
    lines,
    paste0(
      "^[|/\\\\-] ",
      q_slow,
      " [0-9]+/20 \\([0-9]+:[0-9]{2} elapsed(, [0-9]+:[0-9]{2} left)?\\) *$"
    )
  )
  # The spinner turns at each draw.
  if (length(lines) > 1L) {
    expect_false(identical(
      substr(lines[[1L]], 1L, 1L),
      substr(lines[[2L]], 1L, 1L)
    ))
  }
  # No start line; the line is cleared before the end line.
  expect_no_match(out$text, "over 20 items", fixed = TRUE)
  expect_match(
    out$text,
    paste0(CLEARED, "[0-9-]+ [0-9:]+ r8map\\(\\): completed in ")
  )
  # A map of a table's columns, whose calls Rust makes, draws the same line,
  # with the groups times the columns.
  out <- ran_in_r(drawn(r8map(table, slow_mean, by = "g")))
  expect_match(frames(out$text), paste0(q_slow_mean, " [0-9]+/12 \\("))
  expect_no_match(out$text, "over 2 columns", fixed = TRUE)
  expect_match(out$text, paste0(CLEARED, ".*r8map\\(\\): completed in "))
  # A map that ends within 0.2 s draws nothing.
  expect_identical(drawn(r8map(c(1, 2, 3), fast))$text, "")
})

test_that("a map inside another adds its level to the line", {
  out <- drawn(r8map(c(1, 2, 3), nested))
  expect_identical(out$value, 210 + c(1, 2, 3))
  lines <- frames(out$text)
  both <- grep(" > ", lines, fixed = TRUE, value = TRUE)
  expect_gt(length(both), 0L)
  expect_match(
    both,
    paste0(
      "^[|/\\\\-] ",
      q_nested,
      " [0-9]/3 > ",
      q_slow,
      " [0-9]+/20 \\([0-9:]+ elapsed(, [0-9:]+ left)?\\) *$"
    )
  )
  # The outer map's level alone, between the inner maps.
  expect_true(any(grepl(
    paste0("^[|/\\\\-] ", q_nested, " [0-9]/3 \\("),
    lines
  )))
  # The first inner map that runs past 0.2 s writes its end line, and the
  # others are counted into one line when the command ends; the outer map
  # writes its own last, after the line is cleared.
  expect_length(gregexpr("completed in", out$text)[[1L]], 2L)
  expect_match(
    out$text,
    paste0(
      CLEARED,
      "[0-9-]+ [0-9:]+ r8map\\(\\): completed in [0-9.]+ s, CPU [0-9.]+ s of 1 thread, in R \\[r8map\\]$"
    )
  )
  expect_match(
    out$ended,
    "^[0-9-]+ [0-9:]+ 2 more nested maps of r8map\\(\\) completed: [0-9.]+ m?s, CPU [0-9.]+ m?s \\[r8map\\]\n$"
  )
  expect_identical(attr(out$ended, "codes"), "map_completed_repeated")
  # A map of a table's columns inside a map of a list.
  over_groups <- declared(new_function(
    "over_groups",
    function(v = arg(type_double())) {
      sum(suppressMessages(r8map(table, slow_mean, by = "g"))$a) + v
    },
    return_type = type_double()
  ))
  out <- drawn(r8map(c(1, 2), over_groups))
  expect_match(
    frames(out$text),
    paste0(
      attr(over_groups, "r8_function"),
      " [0-9]/2 > ",
      q_slow_mean,
      " [0-9]+/12"
    ),
    all = FALSE
  )
})

test_that("a line wider than the console leaves out the outer labels first", {
  out <- drawn(r8map(c(1, 2), nested), width = 40L)
  lines <- frames(out$text)
  expect_true(all(nchar(sub(" +$", "", lines)) <= 40L))
  # The deepest level keeps its label and its calls.
  expect_match(
    grep(" > ", lines, fixed = TRUE, value = TRUE),
    paste0(" > ", q_slow, " [0-9]+/20")
  )
})

test_that("verbosity 0 and the option r8.progress = FALSE draw nothing", {
  expect_identical(drawn(r8map(as.double(1:20), slow, verbosity = 0L))$text, "")
  expect_identical(
    drawn(r8map(table, slow_mean, by = "g", verbosity = 0L))$text,
    ""
  )
  op <- options(r8.progress = FALSE)
  on.exit(options(op))
  # The start and end lines, as in a session that does not draw.
  out <- drawn(r8map(as.double(1:20), slow))
  expect_identical(out$value, as.double(1:20))
  expect_no_match(out$text, "\r", fixed = TRUE)
  expect_match(out$text, "over 20 items, 20 calls, in R [r8map]", fixed = TRUE)
  expect_match(out$text, "r8map(): completed in ", fixed = TRUE)
  out <- ran_in_r(drawn(r8map(table, slow_mean, by = "g", n_threads = 2L)))
  expect_no_match(out$text, "\r", fixed = TRUE)
  expect_match(out$text, "over 2 columns and 6 groups", fixed = TRUE)
  # A body in R runs its calls on R's one thread.
  expect_match(out$text, "of 1 thread, in Rust, with the body", fixed = TRUE)
  # The option holds NULL, FALSE, or a hook.
  options(r8.progress = TRUE)
  e <- expect_error(
    r8map(c(1, 2), slow),
    class = "r8_error_not_progress_hook"
  )
  expect_match(
    conditionMessage(e),
    "options(r8.progress = NULL) removes the hook",
    fixed = TRUE
  )
  expect_error(
    r8map(table, slow_mean, by = "g"),
    class = "r8_error_not_progress_hook"
  )
})

test_that("a hook in r8.progress replaces the line", {
  events <- character()
  hook <- list(
    begin = function(total, label, kind) {
      events <<- c(events, "begin")
      "handle"
    },
    update = function(handle, current) events <<- c(events, "update"),
    end = function(handle, status) events <<- c(events, "end")
  )
  op <- options(r8.progress = hook)
  on.exit(options(op))
  out <- drawn(r8map(as.double(1:20), slow))
  expect_no_match(out$text, "\r", fixed = TRUE)
  expect_identical(events[[1L]], "begin")
  expect_identical(events[[length(events)]], "end")
  # A hook without `message` receives begin and end in place of the lines.
  expect_identical(out$text, "")
})

test_that("an error or a jump out of a nested map clears the line and leaves no level open", {
  # The inner maps run whole on the outer map's first item, so that the outer
  # map draws its level, and stop on its second.
  limit <- new.env(parent = emptyenv())
  failing <- declared(new_function(
    "failing",
    function(v = arg(type_double())) {
      Sys.sleep(0.03)
      if (v > limit[["at"]]) {
        stop("too large")
      }
      v
    },
    return_type = type_double()
  ))
  outer <- declared(new_function(
    "outer",
    function(v = arg(type_double())) {
      limit[["at"]] <- if (v > 1) 9 else 100
      sum(r8map(as.double(1:12), failing)) + v
    },
    return_type = type_double()
  ))
  out <- drawn(expect_error(
    suppressMessages(r8map(c(1, 2), outer)),
    class = "r8_error_map_item_failed"
  ))
  expect_match(frames(out$text), " > ", fixed = TRUE, all = FALSE)
  expect_match(out$text, paste0(CLEARED, "$"))
  # The next map draws its own level alone.
  expect_no_match(
    frames(drawn(r8map(as.double(1:20), slow))$text),
    " > ",
    fixed = TRUE
  )
  # A failing call of a table's map, whose calls Rust makes, inside a map of a
  # list.
  failing_mean <- declared(new_function(
    "failing_mean",
    function(v = arg(type_vec(type_double()))) {
      Sys.sleep(0.05)
      if (v[[1L]] > limit[["at"]]) {
        stop("too large")
      }
      mean(v)
    },
    return_type = type_double()
  ))
  outer_table <- declared(new_function(
    "outer_table",
    function(v = arg(type_double())) {
      limit[["at"]] <- if (v > 1) 9 else 100
      sum(r8map(table, failing_mean, by = "g")$a) + v
    },
    return_type = type_double()
  ))
  out <- drawn(expect_error(
    suppressMessages(r8map(c(1, 2), outer_table)),
    class = "r8_error_map_item_failed"
  ))
  expect_match(
    frames(out$text),
    paste0(" > ", attr(failing_mean, "r8_function"), " "),
    all = FALSE
  )
  expect_match(out$text, paste0(CLEARED, "$"))
  expect_no_match(
    frames(drawn(r8map(as.double(1:20), slow))$text),
    " > ",
    fixed = TRUE
  )
  # A condition caught by an exiting handler around the maps leaves them by a
  # jump of R.
  leaving <- declared(new_function(
    "leaving",
    function(v = arg(type_double())) {
      Sys.sleep(0.03)
      if (v > limit[["at"]]) {
        signalCondition(structure(
          class = c("stop_maps", "condition"),
          list(message = "stop", call = NULL)
        ))
      }
      v
    },
    return_type = type_double()
  ))
  outer_leaving <- declared(new_function(
    "outer_leaving",
    function(v = arg(type_double())) {
      limit[["at"]] <- if (v > 1) 9 else 100
      sum(r8map(as.double(1:12), leaving)) + v
    },
    return_type = type_double()
  ))
  out <- drawn(tryCatch(
    suppressMessages(r8map(c(1, 2), outer_leaving)),
    stop_maps = function(cnd) "left"
  ))
  expect_identical(out$value, "left")
  expect_match(frames(out$text), " > ", fixed = TRUE, all = FALSE)
  expect_match(out$text, paste0(CLEARED, "$"))
  expect_no_match(
    frames(drawn(r8map(as.double(1:20), slow))$text),
    " > ",
    fixed = TRUE
  )
  # The same condition from the body in R of the typed function of a map of a
  # table's columns, inside a map of a list: R8's Rust holds the jump, closes
  # the inner map's level, and continues the jump to the handler.
  leaving_mean <- declared(new_function(
    "leaving_mean",
    function(v = arg(type_vec(type_double()))) {
      Sys.sleep(0.05)
      if (v[[1L]] > limit[["at"]]) {
        signalCondition(structure(
          class = c("stop_maps", "condition"),
          list(message = "stop", call = NULL)
        ))
      }
      mean(v)
    },
    return_type = type_double()
  ))
  outer_leaving_table <- declared(new_function(
    "outer_leaving_table",
    function(v = arg(type_double())) {
      limit[["at"]] <- if (v > 1) 9 else 100
      sum(r8map(table, leaving_mean, by = "g")$a) + v
    },
    return_type = type_double()
  ))
  out <- drawn(tryCatch(
    suppressMessages(r8map(c(1, 2), outer_leaving_table)),
    stop_maps = function(cnd) "left"
  ))
  expect_identical(out$value, "left")
  expect_match(
    frames(out$text),
    paste0(" > ", attr(leaving_mean, "r8_function"), " "),
    all = FALSE
  )
  expect_match(out$text, paste0(CLEARED, "$"))
  expect_no_match(
    frames(drawn(r8map(as.double(1:20), slow))$text),
    " > ",
    fixed = TRUE
  )
})


test_that("a message of R8 during a map starts a line of its own", {
  noting <- declared(new_function(
    "noting",
    function(v = arg(type_double())) {
      Sys.sleep(0.02)
      if (v == 15) {
        .message("item 15 noted", "R8::map")
      }
      v
    },
    return_type = type_double()
  ))
  out <- drawn(r8map(as.double(1:20), noting))
  expect_match(
    out$text,
    paste0(CLEARED, "[0-9-]+ [0-9:]+ item 15 noted \\[r8map\\]\n")
  )
})

test_that("a message of a body in R during a map clears the line before it is written", {
  # A message of a list's item and of a table's group, each after the line is
  # drawn; the next report draws the line again.
  told <- declared(new_function(
    "told",
    function(v = arg(type_double())) {
      Sys.sleep(0.02)
      if (v == 15) {
        message("item 15 told")
      }
      v
    },
    return_type = type_double()
  ))
  out <- drawn(r8map(as.double(1:20), told))
  expect_match(out$text, paste0(CLEARED, "item 15 told\n"))
  told_mean <- declared(new_function(
    "told_mean",
    function(v = arg(type_vec(type_double()))) {
      Sys.sleep(0.05)
      if (v[[1L]] == 19) {
        message("group 10 told")
      }
      mean(v)
    },
    return_type = type_double()
  ))
  groups <- Raven(g = rep(1:12, each = 2L), a = as.double(1:24))
  out <- ran_in_r(drawn(r8map(groups, told_mean, by = "g")))
  expect_match(out$text, paste0(CLEARED, "group 10 told\n"))
  expect_gt(length(frames(sub(".*group 10 told\n", "", out$text))), 0L)
})

test_that("a session that is not interactive writes the start and end lines", {
  # The default of a test, which runs in a session that is not interactive.
  expect_false(interactive())
  lines <- character()
  out <- withCallingHandlers(
    r8map(as.double(1:20), slow),
    message = function(cnd) {
      lines <<- c(lines, conditionMessage(cnd))
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(out, as.double(1:20))
  expect_length(lines, 2L)
  expect_match(
    lines[[1L]],
    "over 20 items, 20 calls, in R [r8map]",
    fixed = TRUE
  )
  expect_match(lines[[2L]], "r8map(): completed in ", fixed = TRUE)
  expect_no_match(paste(lines, collapse = ""), "\r", fixed = TRUE)
})

test_that("the lines of maps pass the command's throttle, outer and nested apart", {
  # In a session that does not draw, each line is a condition of the class
  # r8_progress, which every handler sees, an inner map's included.
  seen <- list()
  out <- printed(withCallingHandlers(
    r8map(c(1, 2, 3), nested),
    r8_progress = function(m) seen[[length(seen) + 1L]] <<- m
  ))
  expect_identical(out$value, 210 + c(1, 2, 3))
  ends <- Filter(function(m) inherits(m, "r8_info_map_completed"), seen)
  expect_identical(unique(vapply(ends, `[[`, "", "code")), "map_completed")
  expect_identical(
    vapply(ends, `[[`, logical(1L), "nested"),
    c(TRUE, TRUE, TRUE, FALSE)
  )
  # The first end line of each kind prints, the outer map's last; the other
  # nested end lines are counted into one line when the command ends.
  expect_length(gregexpr("completed in", out$text)[[1L]], 2L)
  expect_match(
    out$ended,
    "^[0-9-]+ [0-9:]+ 2 more nested maps of r8map\\(\\) completed: [0-9.]+ m?s, CPU [0-9.]+ m?s \\[r8map\\]\n$"
  )
  # Maps one after another in a command follow the same throttle.
  out <- printed({
    r8map(as.double(1:20), slow)
    r8map(as.double(1:20), slow)
  })
  expect_length(gregexpr("over 20 items", out$text)[[1L]], 1L)
  expect_length(gregexpr("completed in", out$text)[[1L]], 1L)
  expect_match(
    out$ended,
    "^[0-9-]+ [0-9:]+ 1 more outer map of r8map\\(\\) completed: [0-9.]+ m?s, CPU [0-9.]+ m?s \\[r8map\\]\n$"
  )
  # A line that a handler muffles neither prints nor counts.
  out <- printed(suppressMessages(r8map(as.double(1:20), slow)))
  expect_identical(out$text, "")
  expect_null(out$ended)
})

test_that("verbosity 0 of an outer map silences the maps inside the call", {
  seen <- 0L
  out <- printed(withCallingHandlers(
    r8map(c(1, 2, 3), nested, verbosity = 0L),
    r8_progress = function(m) seen <<- seen + 1L
  ))
  expect_identical(out$value, 210 + c(1, 2, 3))
  expect_identical(seen, 0L)
  expect_identical(out$text, "")
  expect_null(out$ended)
  # A map of a table's columns inside it is silenced too.
  over_groups <- declared(new_function(
    "quiet_groups",
    function(v = arg(type_double())) {
      sum(r8map(table, slow_mean, by = "g")$a) + v
    },
    return_type = type_double()
  ))
  out <- printed(withCallingHandlers(
    r8map(c(1, 2), over_groups, verbosity = 0L),
    r8_progress = function(m) seen <<- seen + 1L,
    r8_cost = function(m) invokeRestart("muffleMessage")
  ))
  expect_identical(seen, 0L)
  expect_identical(out$text, "")
})

test_that("a hook's message receives every line of every map", {
  events <- list()
  hook <- list(
    begin = function(total, label, kind) "handle",
    update = function(handle, current) NULL,
    end = function(handle, status) NULL,
    message = function(event) events[[length(events) + 1L]] <<- event
  )
  op <- options(r8.progress = hook)
  on.exit(options(op))
  seen <- 0L
  out <- printed(withCallingHandlers(
    r8map(c(1, 2, 3), nested),
    r8_progress = function(m) seen <<- seen + 1L
  ))
  phases <- vapply(events, `[[`, character(1L), "phase")
  expect_identical(sum(phases == "end"), 4L)
  expect_identical(seen, length(events))
  expect_identical(out$text, "")
  expect_null(out$ended)
})
