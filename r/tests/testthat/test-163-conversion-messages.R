# test-163-conversion-messages.R
# ::R8::
# 2026- EDG rtemis.org

# The message of the changes that a call makes to the values given to it. Each
# call signals its message, so that every handler sees every change. A message
# that no handler takes prints when one of its changes is new to R's top-level
# command; a call whose changes have all printed in the command is counted, and
# one message states the counted calls when the command ends, as R's top level
# states the warnings of a command. A message groups a call's changes by kind,
# lists each at a verbosity of 2, and carries them as data; `verbosity = 0` on
# R8's functions and on a typed function's parameter `verbosity` signals
# nothing. A call that converts to a type it names makes the changes that the
# type determines without a message, and states those of `reorder_levels` and
# `round_to_microsecond`, which the refusals they lift suggest. Each function
# of conversion refuses a `verbosity` or a permission of another kind, by its
# name.

cm_types <- function(ns) {
  declare_in(ns, {
    list(
      P = new_struct("P", fields = list(x = type_double())),
      Q = new_struct(
        "Q",
        fields = list(x = type_double(), n = type_integer())
      ),
      V = new_struct("V", fields = list(d = type_vec(type_double())))
    )
  })
}

test_that("a loop prints its first message, and the command's end the count", {
  t <- cm_types("cm1")
  P <- t[["P"]]
  command_end()
  out <- printed(
    for (i in 1:5) {
      P(x = i)
    }
  )
  expect_identical(
    out,
    c(
      "Converted 1 value given to `cm1::P`. [converted]",
      "  `x`: an integer stored as a double [stored_as_double]"
    )
  )
  expect_identical(
    command_end(),
    paste0(
      "Converted values given to `cm1::P` in 4 further calls. [converted_repeated]\n",
      "  `x`: 4 integers stored as doubles [stored_as_double]\n"
    )
  )
  # The next command prints its first message again.
  expect_null(command_end())
  expect_length(printed(P(x = 1L)), 2L)
  expect_null(command_end())
})

test_that("the count adds the values of the counted calls", {
  t <- cm_types("cm2")
  V <- t[["V"]]
  command_end()
  out <- printed(
    for (n in 1:3) {
      V(d = seq_len(n))
    }
  )
  expect_length(out, 2L)
  expect_identical(
    command_end(),
    paste0(
      "Converted values given to `cm2::V` in 2 further calls. [converted_repeated]\n",
      "  `d`: 5 integers stored as doubles [stored_as_double]\n"
    )
  )
})

test_that("a call with a change new to the command prints in full", {
  t <- cm_types("cm3")
  P <- t[["P"]]
  Q <- t[["Q"]]
  command_end()
  expect_length(printed(Q(x = 1L, n = 1)), 3L)
  expect_length(printed(Q(x = 2L, n = 2)), 0L)
  expect_length(printed(Q(x = 3L, n = 3L)), 0L)
  # Another type is another subject.
  expect_length(printed(P(x = 1L)), 2L)
  said <- command_end()
  expect_match(said, "in 2 further calls", fixed = TRUE)
})

test_that("every handler sees every call's message", {
  t <- cm_types("cm4")
  P <- t[["P"]]
  command_end()
  # A handler that muffles each message: nothing prints, nothing is counted.
  n <- 0L
  out <- printed(withCallingHandlers(
    for (i in 1:5) {
      P(x = i)
    },
    r8_conversion = function(m) {
      n <<- n + 1L
      invokeRestart("muffleMessage")
    }
  ))
  expect_identical(n, 5L)
  expect_identical(out, character())
  expect_null(command_end())
  # A handler that does not muffle: R8 prints the first and counts the rest.
  n <- 0L
  out <- printed(withCallingHandlers(
    for (i in 1:3) {
      P(x = i)
    },
    r8_conversion = function(m) n <<- n + 1L
  ))
  expect_identical(n, 3L)
  expect_length(out, 2L)
  said <- command_end()
  expect_match(said, "in 2 further calls", fixed = TRUE)
  # suppressMessages() around a loop leaves nothing to print or count.
  expect_identical(
    printed(suppressMessages(
      for (i in 1:5) {
        P(x = i)
      }
    )),
    character()
  )
  expect_identical(
    printed(suppressMessages(
      for (i in 1:5) {
        P(x = i)
      },
      classes = "r8_conversion"
    )),
    character()
  )
  expect_null(command_end())
})

test_that("a change that printed earlier in the command still reaches a handler", {
  t <- cm_types("cm5")
  P <- t[["P"]]
  command_end()
  expect_length(printed(P(x = 1L)), 2L)
  expect_error(
    withCallingHandlers(
      P(x = 2L),
      r8_conversion = function(m) stop("a conversion")
    ),
    "a conversion"
  )
  for (i in 1:2) {
    expect_message(P(x = i), "stored_as_double", class = "r8_conversion")
  }
  expect_null(command_end())
})

test_that("a typed call signals its message at each call", {
  f <- declare_in("cm6", new_function("f", function(x = arg(type_double())) x))
  command_end()
  n <- 0L
  withCallingHandlers(
    for (i in 1:3) {
      f(i)
    },
    r8_conversion = function(m) {
      n <<- n + 1L
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(n, 3L)
  expect_length(
    printed(
      for (i in 1:3) {
        f(i)
      }
    ),
    2L
  )
  said <- command_end()
  expect_match(
    said,
    "given to `f()` in 2 further calls",
    fixed = TRUE
  )
})

test_that("a conversion of an argument of R8's own function names the function as R calls it", {
  r <- Raven(g = c("a", "b"), v = c(1, 2))
  said <- character()
  converted(withCallingHandlers(
    r8summarize(r, calcs(n = n()), n_threads = 2),
    r8_conversion = function(m) said <<- c(said, conditionMessage(m))
  ))
  expect_match(said, "given to `r8summarize()`", fixed = TRUE, all = FALSE)
})

test_that("R8 finds the handlers of a message in the running R", {
  # Base R establishes handlers in withCallingHandlers(), tryCatch(), and
  # globalCallingHandlers() alone, and R8 finds those of each frame: a call
  # that no handler hears goes unsignaled (scenario A12).
  expect_true(R8:::r8_hearing_check())
  heard <- function() .Call(R8:::.r8_c_heard, environment())
  # testthat's own handler of messages surrounds the test.
  expect_true(heard())
})

# The summary of a call, its verbosity, and the functions of conversion.

vb_types <- function(ns) {
  declare_in(ns, {
    list(
      W = new_struct(
        "W",
        fields = list(
          a = type_integer(),
          b = type_integer(),
          c = type_integer(),
          d = type_double()
        )
      ),
      Tb = new_table_type(
        "Tb",
        columns = list(
          k = column(type_integer()),
          x = column(type_double()),
          g = column(type_factor(levels = c("lo", "hi"))),
          t = column(type_posixct(zone = "UTC"))
        )
      ),
      D = new_struct(
        "D",
        fields = list(
          n = field(type_integer(allow_missing = TRUE), context = TRUE)
        )
      )
    )
  })
}

vb_frame <- function(levels = c("lo", "hi"), t = 1) {
  data.frame(
    k = c(1, 2),
    x = 1:2,
    g = factor(c("lo", "hi"), levels = levels),
    t = .POSIXct(c(t, 2), tz = "UTC")
  )
}

test_that("a call's message groups its changes by kind, and verbosity 2 lists each", {
  t <- vb_types("vb1")
  got <- conversion_lines(t[["W"]](a = 1, b = 2, c = 3, d = 1L))
  expect_identical(
    got[["lines"]],
    c(
      "  `a`, `b`, and `c`: whole doubles stored as integers [stored_as_integer]",
      "  `d`: an integer stored as a double [stored_as_double]"
    )
  )
  tb <- r8convert(vb_frame(), t[["Tb"]])
  grouped <- conversion_lines(r8set(tb, list(k = c(3, 4), x = 3:4)))
  each <- conversion_lines(r8set(tb, list(k = c(3, 4), x = 3:4), verbosity = 2))
  expect_identical(grouped[["lines"]], each[["lines"]])
  expect_identical(
    each[["lines"]],
    c(
      "  `k`: 2 whole doubles stored as integers [stored_as_integer]",
      "  `x`: 2 integers stored as doubles [stored_as_double]"
    )
  )
})

test_that("the condition of a call's message carries its changes as data", {
  t <- vb_types("vb2")
  conds <- signaled(t[["W"]](a = 1, b = 2, c = 3L, d = 1L))
  expect_length(conds, 1L)
  ch <- conds[[1L]][["changes"]]
  expect_s3_class(ch, "data.frame")
  expect_identical(
    names(ch),
    c("subject", "returned", "path", "where", "code", "count", "from", "to")
  )
  expect_identical(ch[["path"]], c("/a", "/b", "/d"))
  expect_identical(ch[["where"]], c("a", "b", "d"))
  expect_identical(
    ch[["code"]],
    c("stored_as_integer", "stored_as_integer", "stored_as_double")
  )
  expect_identical(ch[["from"]], c("double", "double", "integer"))
  expect_identical(ch[["count"]], c(1, 1, 1))
})

test_that("a loop that converts another column at each call prints once", {
  t <- vb_types("vb3")
  tb <- r8convert(vb_frame(), t[["Tb"]])
  command_end()
  out <- printed(
    for (col in c("k", "k", "k")) {
      tb <- r8set(tb, stats::setNames(list(c(5, 6)), col))
      tb <- r8set(tb, list(x = 7:8))
    }
  )
  expect_identical(
    out,
    c(
      "Converted 1 value given to `vb3::Tb`. [converted]",
      "  `k`: 2 whole doubles stored as integers [stored_as_integer]",
      "Converted 1 value given to `vb3::Tb`. [converted]",
      "  `x`: 2 integers stored as doubles [stored_as_double]"
    )
  )
  expect_identical(
    command_end(),
    paste0(
      "Converted values given to `vb3::Tb` in 4 further calls. [converted_repeated]\n",
      "  `k`: 4 whole doubles stored as integers [stored_as_integer]\n",
      "  `x`: 4 integers stored as doubles [stored_as_double]\n"
    )
  )
})

test_that("verbosity = 0 signals nothing and counts nothing", {
  t <- vb_types("vb4")
  tb <- r8convert(vb_frame(), t[["Tb"]])
  command_end()
  expect_length(signaled(r8set(tb, list(k = c(3, 4)), verbosity = 0L)), 0L)
  expect_length(signaled(r8set(tb, list(k = c(3, 4)), verbosity = 0)), 0L)
  expect_identical(r8set(tb, list(k = c(3, 4)), verbosity = 0L)$k, 3:4)
  expect_length(
    signaled(r8resolve(t[["D"]](), context = list(n = 3), verbosity = 0L)),
    0L
  )
  expect_identical(
    r8resolve(t[["D"]](), context = list(n = 3), verbosity = 0L)$n,
    3L
  )
  expect_length(
    signaled(r8to_raven(
      data.frame(d = as.Date("2024-01-01") + 0:1),
      verbosity = 0L
    )),
    0L
  )
  expect_null(command_end())
  # At 1, the same calls print.
  expect_length(signaled(r8resolve(t[["D"]](), context = list(n = 3))), 1L)
})

test_that("verbosity is a count", {
  t <- vb_types("vb5")
  tb <- r8convert(vb_frame(), t[["Tb"]])
  for (bad in list(-1, 1.5, "1", NA, c(1L, 2L))) {
    expect_error(
      r8set(tb, list(k = 3:4), verbosity = bad),
      class = "r8_error",
      info = format(bad)
    )
  }
})

test_that("each function of conversion refuses a verbosity or a permission of another kind, by its name", {
  t <- vb_types("vb5f")
  tb <- r8convert(vb_frame(), t[["Tb"]])
  w <- list(a = 1L, b = 2L, c = 3L, d = 1)
  calls <- list(
    r8set = function(...) r8set(tb, list(k = 3:4), ...),
    r8to_raven = function(...) r8to_raven(vb_frame(), ...),
    r8convert = function(...) r8convert(vb_frame(), t[["Tb"]], ...),
    r8conform = function(...) r8conform(w, t[["W"]], ...),
    r8update = function(...) r8update(do.call(t[["W"]], w), ...),
    r8resolve = function(...) r8resolve(t[["D"]](), context = list(n = 3L), ...)
  )
  checked <- c(
    "verbosity",
    "reorder_levels",
    "round_to_microsecond",
    "convert_zones",
    "remove_attributes",
    "drop_members"
  )
  n <- 0L
  for (f in names(calls)) {
    for (a in intersect(checked, names(formals(get(f))))) {
      bad <- if (a == "verbosity") {
        list(-1, NA)
      } else {
        list(NA, "yes", c(TRUE, FALSE))
      }
      for (b in bad) {
        err <- expect_error(
          do.call(calls[[f]], stats::setNames(list(b), a)),
          class = "r8_error",
          info = paste(f, a, format(b))
        )
        expect_match(conditionMessage(err), a, fixed = TRUE, info = paste(f, a))
        n <- n + 1L
      }
    }
  }
  # verbosity on six functions, the two permissions on four, and the two of
  # r8conform() alone.
  expect_identical(n, 6L * 2L + 12L * 3L + 2L * 3L)
})

test_that("a conversion to a type that the call names makes the changes the type determines silently", {
  t <- vb_types("vb6")
  expect_length(signaled(r8convert(vb_frame(), t[["Tb"]])), 0L)
  v <- r8convert(vb_frame(), t[["Tb"]])
  expect_identical(v$k, 1:2)
  expect_identical(v$x, c(1, 2))
  expect_length(
    signaled(r8conform(list(a = 1, b = 2, c = 3, d = 1L), t[["W"]])),
    0L
  )
  expect_identical(r8conform(list(a = 1, b = 2, c = 3, d = 1L), t[["W"]])$a, 1L)
  # The types given to r8to_raven() for columns it does not declare.
  d <- data.frame(k = c(1, 2), x = 1:2)
  types <- list(k = type_integer(), x = type_double())
  expect_length(signaled(r8to_raven(d, types = types)), 0L)
  r <- r8to_raven(d, types = types)
  expect_identical(r$k, 1:2)
  expect_identical(r$x, c(1, 2))
  expect_identical(format(r8schema(r))[-1L], c("  k: integer", "  x: double"))
  expect_error(
    r8to_raven(data.frame(k = c(1.5, 2)), types = list(k = type_integer())),
    class = "r8_error"
  )
  expect_error(
    r8to_raven(
      data.frame(k = c(TRUE, FALSE)),
      types = list(k = type_integer())
    ),
    "The type given for `k` must hold logicals, as the column does, not integers.",
    class = "r8_error"
  )
})

test_that("a permission argument's change is stated, and refused without it", {
  t <- vb_types("vb7")
  Tb <- t[["Tb"]]
  swapped <- vb_frame(levels = c("hi", "lo"))
  expect_error(r8convert(swapped, Tb), "levels_order", class = "r8_error")
  got <- conversion_lines(r8convert(swapped, Tb, reorder_levels = TRUE))
  expect_identical(
    got[["lines"]],
    "  `g`: levels \"hi\", \"lo\" reordered to \"lo\", \"hi\" [levels_reordered]"
  )
  expect_identical(levels(got[["value"]]$g), c("lo", "hi"))
  expect_identical(as.character(got[["value"]]$g), c("lo", "hi"))
  expect_length(
    signaled(r8convert(swapped, Tb, reorder_levels = TRUE, verbosity = 0L)),
    0L
  )
  fine <- vb_frame(t = 1 + 2.5e-6)
  expect_error(r8convert(fine, Tb), "not_microsecond", class = "r8_error")
  got <- conversion_lines(r8convert(fine, Tb, round_to_microsecond = TRUE))
  expect_identical(
    got[["lines"]],
    "  `t`: a date-time rounded to the nearest microsecond [datetime_rounded]"
  )
  expect_identical(as.numeric(got[["value"]]$t), c(1.000002, 2))
  tb <- r8convert(vb_frame(), Tb)
  got <- conversion_lines(
    r8set(
      tb,
      list(t = .POSIXct(c(1 + 2.5e-6, 2), tz = "UTC"), k = c(1, 2)),
      round_to_microsecond = TRUE
    )
  )
  expect_identical(
    got[["lines"]],
    c(
      "  `t`: a date-time rounded to the nearest microsecond [datetime_rounded]",
      "  `k`: 2 whole doubles stored as integers [stored_as_integer]"
    )
  )
  got <- conversion_lines(
    r8to_raven(
      data.frame(t = .POSIXct(1 + 2.5e-6, tz = "UTC")),
      round_to_microsecond = TRUE
    )
  )
  expect_identical(
    got[["lines"]],
    "  `t`: a date-time rounded to the nearest microsecond [datetime_rounded]"
  )
  for (f in list(r8convert, r8conform, r8set, r8to_raven)) {
    expect_true(all(
      c(
        "reorder_levels",
        "round_to_microsecond",
        "convert_zones",
        "verbosity"
      ) %in%
        names(formals(f))
    ))
  }
  expect_true(all(
    c("remove_attributes", "drop_members") %in% names(formals(r8conform))
  ))
})

test_that("a typed function's parameter verbosity governs the messages of its call", {
  f <- declare_in("vb8", {
    new_function(
      function(
        n = arg(type_integer()),
        verbosity = arg(type_integer(min = 0L, whole_doubles = TRUE), 1L)
      ) {
        n
      },
      name = "f",
      return_type = type_double()
    )
  })
  # The arguments' message precedes the body, and the result's follows it.
  expect_length(signaled(f(n = 2)), 2L)
  expect_length(signaled(f(n = 2L)), 1L)
  expect_length(signaled(f(n = 2, verbosity = 0)), 0L)
  expect_identical(f(n = 2, verbosity = 0), 2)
  command_end()
  out <- printed(
    for (i in 1:3) {
      f(n = i, verbosity = 0)
    }
  )
  expect_length(out, 0L)
  expect_null(command_end())
  # A check that fails raises its error whatever verbosity holds.
  expect_error(
    f(n = 2.5, verbosity = 0),
    class = "r8_error_value_problems_argument"
  )
  # The scope is the call's own checks: a constructor in the body prints.
  g <- declare_in("vb8", {
    P <- new_struct("P", fields = list(x = type_double()))
    new_function(
      function(
        verbosity = arg(type_integer(min = 0L, whole_doubles = TRUE), 1L)
      ) {
        P(x = 1L)
      },
      name = "g"
    )
  })
  expect_length(signaled(g(verbosity = 0)), 1L)
})

test_that("a parameter verbosity is a count that admits whole doubles", {
  for (type in list(
    quote(type_integer(min = 0L)),
    quote(type_integer(whole_doubles = TRUE)),
    quote(type_integer(min = -1L, whole_doubles = TRUE)),
    quote(type_double(min = 0)),
    quote(type_integer(min = 0L, whole_doubles = TRUE, allow_missing = TRUE))
  )) {
    default <- if (identical(type[[1L]], quote(optional))) NA else 1L
    fn <- eval(bquote(function(verbosity = arg(.(type), .(default))) 1))
    expect_error(
      declare_in("vb9", new_function(fn, name = "h")),
      "param_verbosity",
      class = "r8_error_declaration_failed",
      info = deparse(type)
    )
  }
  expect_error(
    declare_in(
      "vb9",
      new_function(
        function(x = arg(type_double()), verbosity = 1L) x,
        name = "h"
      )
    ),
    "param_verbosity",
    class = "r8_error_declaration_failed"
  )
  expect_error(
    declare_in("vb9", generic("fit", params(x, verbosity))),
    "param_verbosity",
    class = "r8_error_declaration_failed"
  )
  expect_no_error(declare_in("vb9", {
    generic(
      "fit",
      params(
        x,
        verbosity = arg(type_integer(min = 0L, whole_doubles = TRUE), 1L)
      )
    )
  }))
})

test_that("a method does not add a parameter verbosity", {
  declare_in("vb10", {
    A <- new_struct("A")
    describe <- generic("describe", params(x, "..."))
    expect_error(
      implement(describe, A) <- function(x, ..., verbosity) 1,
      class = "r8_error_method_verbosity"
    )
  })
})

test_that("a refusal that a permission argument lifts suggests it", {
  t <- vb_types("vb11")
  Tb <- t[["Tb"]]
  g <- factor(c("lo", "hi"), levels = c("lo", "hi"))
  x <- .POSIXct(c(1 + 2.5e-6, 1700000000.0000025), tz = "UTC")
  err <- tryCatch(Tb(k = 1:2, x = c(1, 2), g = g, t = x), error = identity)
  expect_s3_class(err, "r8_error_value_problems")
  expect_match(
    conditionMessage(err),
    paste0(
      "round to the nearest microsecond with ",
      "`.POSIXct(round(unclass(x) * 1e6) / 1e6, tz = attr(x, \"tzone\"))`, ",
      "with `round_to_microsecond = TRUE` in `r8convert()`, `r8conform()`, ",
      "`r8to_raven()`, `r8set()`, or `r8as_civil()`, or with ",
      "`round_to_microsecond = TRUE` ",
      "in the type"
    ),
    fixed = TRUE
  )
  # R's round() rounds half to even, as the permission does.
  rounded <- .POSIXct(round(unclass(x) * 1e6) / 1e6, tz = attr(x, "tzone"))
  a <- Tb(k = 1:2, x = c(1, 2), g = g, t = rounded)
  b <- converted(r8convert(
    data.frame(k = 1:2, x = c(1, 2), g = g, t = x),
    Tb,
    round_to_microsecond = TRUE
  ))
  expect_identical(a$t, b$t)
  expect_identical(as.numeric(a$t), c(1.000002, 1700000000.000002))
  err <- tryCatch(
    Tb(
      k = 1:2,
      x = c(1, 2),
      g = factor(g, levels = c("hi", "lo")),
      t = rounded
    ),
    error = identity
  )
  expect_match(
    conditionMessage(err),
    paste0(
      "reorder the levels to the declared order with ",
      "`factor(x, levels = c(\"lo\", \"hi\"))`, or with `reorder_levels = TRUE` ",
      "in `r8convert()`, `r8conform()`, `r8to_raven()`, or `r8set()`"
    ),
    fixed = TRUE
  )
})

test_that("r8validate() refuses what construction refuses, and states no change", {
  lv <- c("a", "b")
  expect_error(
    r8validate(
      factor(c("a", "b"), levels = c("b", "a")),
      type = type_factor(levels = lv)
    ),
    "levels_order",
    class = "r8_error_value_problems"
  )
  expect_error(
    r8validate(
      .POSIXct(1 + 2.5e-6, tz = "UTC"),
      type = type_posixct(zone = "UTC")
    ),
    "not_microsecond",
    class = "r8_error_value_problems"
  )
  expect_error(
    r8validate(
      data.frame(g = factor(c("a", "b"), levels = c("b", "a"))),
      type = type_table(columns = list(g = column(type_factor(levels = lv))))
    ),
    "levels_order",
    class = "r8_error_value_problems"
  )
  # What construction stores in another form is valid, and r8validate()
  # returns `x` as given, without a message.
  x <- c(1, 2)
  expect_identical(
    unconverted(r8validate(x, type = type_vec(type_integer()))),
    x
  )
  m <- list(b = 1, a = 2)
  expect_identical(
    unconverted(r8validate(m, type = type_btree_map(type_double()))),
    m
  )
  expect_identical(
    unconverted(r8validate(1:2, type = type_vec(type_double()))),
    1:2
  )
  rounded <- type_posixct(zone = "UTC", round_to_microsecond = TRUE)
  expect_no_error(unconverted(r8validate(
    .POSIXct(1 + 2.5e-6, tz = "UTC"),
    type = rounded
  )))
})

# A call's messages belong to it: another call that runs inside it, or that
# ends by an error, neither takes nor clears them.

# A typed function of a column of doubles that it takes as integers, whose body
# runs `inner`.
cm_map <- function(ns, inner) {
  declare_in(ns, {
    new_function(
      "m",
      function(w = arg(type_vec(type_integer()))) {
        inner()
        sum(w)
      },
      return_type = type_integer()
    )
  })
}

cm_table <- function() {
  Raven(g = c(1L, 1L, 2L, 2L), v = c(1, 2, 3, 4))
}

# The texts of the messages of conversions that a map of cm_table() by `f`
# signals. A hook takes a map's progress once it has run for 0.2 s.
cm_said <- function(f, x = cm_table()) {
  conds <- signaled(suppressMessages(
    r8map(x, f, by = "g"),
    classes = c("r8_cost", "r8_progress")
  ))
  vapply(conds, conditionMessage, "")
}

test_that("a map keeps its message where its function catches a refusal, makes a dry run, or maps", {
  t <- cm_types("cm20")
  P <- t[["P"]]
  x <- cm_table()
  plain <- cm_said(cm_map("cm20", function() NULL))
  expect_length(plain, 1L)
  inner <- cm_map("cm21", function() NULL)
  bodies <- list(
    refusal = function() tryCatch(P(x = "a"), error = identity),
    table_refusal = function() tryCatch(r8select(x, "nope"), error = identity),
    map_refusal = function() {
      tryCatch(r8map(x, inner, by = "nope"), error = identity)
    },
    dry_run = function() {
      tryCatch(r8dry_run(r8select(x, "g")), condition = identity)
    }
  )
  for (b in names(bodies)) {
    expect_identical(cm_said(cm_map("cm20", bodies[[b]])), plain, info = b)
  }
  # The messages of a map, and of a constructor, inside the map join its own.
  nested <- cm_said(cm_map("cm20", function() r8map(x, inner, by = "g")))
  expect_length(nested, 1L)
  expect_match(nested, "4 whole doubles")
  expect_match(nested, "8 whole doubles")
  joined <- cm_said(cm_map("cm20", function() {
    P(x = 1L)
    tryCatch(P(x = "a"), error = identity)
  }))
  expect_length(joined, 1L)
  expect_match(joined, "2 integers stored as doubles")
})

test_that("a typed function at verbosity 0 inside a map adds nothing to its message", {
  loud <- declare_in("cm22", {
    new_function(
      "loud",
      function(
        n = arg(type_integer()),
        verbosity = arg(
          type_integer(min = 0L, whole_doubles = TRUE),
          default = 1L
        )
      ) {
        n
      },
      return_type = type_integer()
    )
  })
  said <- function(v) {
    cm_said(cm_map("cm22", function() loud(5, verbosity = v)))
  }
  expect_match(said(1L), "`n`")
  expect_no_match(said(0L), "`n`")
})

test_that("an error, a jump, or a failed allocation leaves no message for the next call", {
  t <- cm_types("cm23")
  P <- t[["P"]]
  x <- cm_table()
  r <- tryCatch(
    r8map(x, cm_map("cm23", function() stop("held")), by = "g"),
    error = identity
  )
  expect_s3_class(r, "r8_error_calc_call_failed")
  unconverted(P(x = 1))
  r <- withRestarts(
    r8map(x, cm_map("cm23", function() invokeRestart("away")), by = "g"),
    away = function() "away"
  )
  expect_identical(r, "away")
  unconverted(P(x = 1))
  expect_length(signaled(P(x = 1L)), 1L)
  # A hook whose end fails after the map computed.
  op <- options(
    r8.progress = list(
      begin = function(total, label, kind) "handle",
      update = function(handle, current) NULL,
      end = function(handle, status) stop("the hook's end")
    )
  )
  on.exit(options(op))
  slow <- cm_map("cm23", function() Sys.sleep(0.15))
  expect_error(cm_said(slow), "the hook's end")
  unconverted(P(x = 1))
  options(op)
  # An allocation that fails in R8's own frames: R takes a limit above its
  # trigger alone, and the computed column is larger.
  trigger <- unname(gc()["Vcells", 4L])
  big <- Raven(v = as.numeric(seq_len((trigger + 40) * 2^20 / 8)))
  limit <- mem.maxVSize()
  on.exit(mem.maxVSize(limit), add = TRUE)
  mem.maxVSize(trigger + 8)
  r <- tryCatch(r8set(big, calcs(z = v * 2)), error = identity)
  mem.maxVSize(limit)
  expect_s3_class(r, "error")
  expect_length(signaled(P(x = 1L)), 1L)
})

test_that("an interrupt of a map leaves no message for the next call", {
  skip_on_os("windows")
  t <- cm_types("cm29")
  P <- t[["P"]]
  # R takes the interrupt at its next check, inside `Sys.sleep()`. A shell's
  # job in the background ignores SIGINT.
  # The first use of `Sys.sleep()` loads it, and an interrupt during the load
  # makes the next use warn.
  Sys.sleep(0)
  interrupt_now <- function() {
    tools::pskill(Sys.getpid(), tools::SIGINT)
    for (i in seq_len(200L)) {
      Sys.sleep(0.01)
    }
  }
  r <- tryCatch(
    r8map(cm_table(), cm_map("cm29", interrupt_now), by = "g"),
    interrupt = function(cnd) "interrupted"
  )
  expect_identical(r, "interrupted")
  unconverted(P(x = 1))
  expect_length(signaled(P(x = 1L)), 1L)
})

test_that("a hook that calls R8 neither raises nor clears the map's message", {
  t <- cm_types("cm25")
  P <- t[["P"]]
  slow <- cm_map("cm25", function() Sys.sleep(0.15))
  plain <- cm_said(slow)
  heard <- 0L
  op <- options(
    r8.progress = list(
      begin = function(total, label, kind) "handle",
      update = function(handle, current) NULL,
      end = function(handle, status) {
        tryCatch(P(x = "a"), error = identity)
        heard <<- length(signaled(P(x = 1L)))
      }
    )
  )
  on.exit(options(op))
  expect_identical(cm_said(slow), plain)
  expect_identical(heard, 1L)
})

test_that("a handler that leaves from a call's first message leaves none for the next call", {
  t <- cm_types("cm24")
  P <- t[["P"]]
  x <- cm_table()
  # The map has two messages: its changes, and the calls of a body in R.
  r <- tryCatch(
    r8map(x, cm_map("cm24", function() NULL), by = "g"),
    r8_conversion = function(m) "left"
  )
  expect_identical(r, "left")
  expect_silent(P(x = 1))
})

test_that("r8to_raven() states its changes beside a column of row names", {
  x <- data.frame(
    s = factor(c("b", "a"), levels = c("b", "a"))
  )
  y <- Raven(s = x[["s"]])
  types <- list(s = type_factor(c("a", "b")))
  for (v in list(x, y)) {
    without <- signaled(r8to_raven(v, types = types, reorder_levels = TRUE))
    with <- signaled(
      r8to_raven(v, types = types, reorder_levels = TRUE, rownames_to = "id")
    )
    expect_length(without, 1L)
    expect_identical(
      lapply(with, conditionMessage),
      lapply(without, conditionMessage)
    )
  }
})

test_that("a map given as a list states the changes of its items beside its storage", {
  S <- declare_in("cm26", {
    new_struct("S", fields = list(seen = type_btree_map(type_posixct_open())))
  })
  given <- list(seen = list(a = .POSIXct(1 + 2.5e-7, tz = "UTC")))
  expect_error(r8conform(given, S), class = "r8_error")
  said <- signaled(r8conform(given, S, round_to_microsecond = TRUE))
  expect_length(said, 1L)
  expect_match(conditionMessage(said[[1L]]), "datetime_rounded")
  # The change of the map covers its items' change of storage.
  D <- declare_in("cm26", {
    new_struct("D", fields = list(n = type_btree_map(type_double())))
  })
  said <- signaled(D(n = list(a = 1L, b = 2L)))
  expect_length(said, 1L)
  expect_match(conditionMessage(said[[1L]]), "stored_as_map")
  expect_no_match(conditionMessage(said[[1L]]), "stored_as_double")
})

test_that("the count of a command adds the strings stored as levels", {
  V <- declare_in("cm27", {
    new_struct("V", fields = list(sex = type_factor(c("female", "male"))))
  })
  command_end()
  printed(
    for (i in 1:5) {
      V(sex = "female")
    }
  )
  # `expect_match()` evaluates its argument twice.
  said <- command_end()
  expect_match(said, "4 strings", all = FALSE)
})

test_that("options(r8.show_values = FALSE) counts repeated calls, and hides a map's names in the summary", {
  M <- declare_in("cm30", {
    new_struct(
      "M",
      fields = list(m = type_btree_map(type_vec(type_double())))
    )
  })
  loop <- function() {
    printed(
      for (i in 1:3) {
        M(m = list(zq1 = 1:2))
      }
    )
  }
  op <- options(r8.show_values = NULL)
  on.exit(options(op))
  command_end()
  out <- loop()
  expect_match(out, "zq1", all = FALSE)
  said <- command_end()
  expect_match(said, "zq1", all = FALSE)
  expect_match(said, "2 further calls", all = FALSE)
  options(r8.show_values = FALSE)
  out <- loop()
  expect_length(out, 2L)
  expect_no_match(out, "zq1")
  # The option holds for the calls that ran under it.
  options(r8.show_values = NULL)
  said <- command_end()
  expect_match(said, "2 further calls", all = FALSE)
  expect_no_match(said, "zq1")
  # A condition kept without the names serves no call that shows them.
  out <- loop()
  expect_match(out, "zq1", all = FALSE)
  command_end()
})

test_that("a method of a package and a body in R run without the permissions of the call", {
  lv <- c("lo", "hi")
  types <- declare_in("cm28", {
    list(
      F = new_struct("F", fields = list(f = type_factor(lv))),
      Own = new_struct("Own", fields = list(n = type_integer()))
    )
  })
  other <- factor("lo", levels = rev(lv))
  tried <- NULL
  try_other <- function() {
    tried <<- tryCatch(types[["F"]](f = other), error = identity)
  }
  declare_in(
    "cm28",
    impl(
      Tabular,
      target = types[["Own"]],
      methods = list(columns = function(x) {
        try_other()
        types[["Own"]](n = 5)
        list(n = x$n)
      })
    )
  )
  x <- types[["Own"]](n = 1L)
  said <- signaled(r8to_raven(x, reorder_levels = TRUE))
  expect_s3_class(tried, "r8_error")
  expect_length(said, 1L)
  tried <- NULL
  f <- cm_map("cm28", try_other)
  suppressMessages(
    r8set(cm_table(), calcs(z = f(v)), by = "g", reorder_levels = TRUE)
  )
  expect_s3_class(tried, "r8_error")
})

test_that("convert_zones states one change for each column, and none at verbosity 0", {
  utc <- type_posixct(zone = "UTC", allow_missing = TRUE)
  x <- data.frame(
    a = .POSIXct(c(0, NA), tz = "Asia/Tokyo"),
    b = .POSIXct(c(0, 1), tz = "")
  )
  types <- list(a = utc, b = utc)
  got <- conversion_lines(r8to_raven(x, types = types, convert_zones = TRUE))
  expect_identical(
    got[["lines"]],
    "  `a` and `b`: date-times converted to the zone of their type [zone_converted]"
  )
  got <- conversion_lines(
    r8to_raven(x, types = types, convert_zones = TRUE, verbosity = 2L)
  )
  expect_identical(
    got[["lines"]],
    c(
      "  `a`: date-times in the zone \"Asia/Tokyo\" converted to the zone \"UTC\", their instants kept [zone_converted]",
      "  `b`: date-times in an unset zone converted to the zone \"UTC\", their instants kept [zone_converted]"
    )
  )
  expect_length(
    signaled(r8to_raven(
      x,
      types = types,
      convert_zones = TRUE,
      verbosity = 0L
    )),
    0L
  )
})

test_that("a refusal of a zone suggests convert_zones only in a function that takes it", {
  utc <- type_posixct(zone = "UTC", allow_missing = TRUE)
  types <- declare_in("cm31", {
    list(
      Tb = new_table_type("Tb", columns = list(t = utc)),
      S = new_struct("S", fields = list(t = utc))
    )
  })
  tokyo <- .POSIXct(0, tz = "Asia/Tokyo")
  frame <- data.frame(t = tokyo)
  raven <- r8to_raven(frame)
  said <- function(call, text = "zone_mismatch") {
    conditionMessage(expect_error(call, text, class = "r8_error"))
  }
  # One problem of a calculation is a sentence, without its code.
  zone <- "must have the zone of the stated type"
  takes <- list(
    r8convert = said(r8convert(frame, types[["Tb"]])),
    r8conform = said(r8conform(list(t = tokyo), types[["S"]])),
    r8to_raven = said(r8to_raven(frame, types = list(t = utc))),
    r8set = said(r8set(raven, types = list(t = utc))),
    r8set = said(r8set(raven, list(v = calc(t, type = utc))), zone)
  )
  for (i in seq_along(takes)) {
    expect_match(
      takes[[i]],
      sprintf("`convert_zones = TRUE` in `%s()`", names(takes)[[i]]),
      fixed = TRUE
    )
  }
  lacks <- list(
    said(types[["Tb"]](t = tokyo)),
    said(types[["S"]](t = tokyo)),
    said(r8set_types(raven, types = list(t = utc))),
    said(r8summarize(raven, list(v = calc(max(t), type = utc))), zone)
  )
  for (m in lacks) {
    expect_no_match(m, "convert_zones", fixed = TRUE)
    expect_match(m, "r8with_zone(", fixed = TRUE)
  }
})

test_that("a construction inside a call with convert_zones is without it", {
  types <- declare_in("cm32", {
    list(
      S = new_struct("S", fields = list(t = type_posixct(zone = "UTC"))),
      Own = new_struct("Own", fields = list(n = type_integer()))
    )
  })
  tried <- NULL
  try_tokyo <- function() {
    tried <<- tryCatch(
      types[["S"]](t = .POSIXct(0, tz = "Asia/Tokyo")),
      error = identity
    )
  }
  declare_in(
    "cm32",
    impl(
      Tabular,
      target = types[["Own"]],
      methods = list(columns = function(x) {
        try_tokyo()
        list(n = x$n)
      })
    )
  )
  x <- types[["Own"]](n = 1L)
  r8to_raven(x, convert_zones = TRUE)
  expect_s3_class(tried, "r8_error")
  expect_identical(tried$problems$code, "zone_mismatch")
})

test_that("a column converted to an unset zone is that of a vector whose zone is unset", {
  open <- list(t = type_posixct(allow_missing = TRUE))
  cells <- c(0, NA, 60)
  given <- data.frame(t = .POSIXct(cells, tz = "UTC"))
  unset <- r8to_raven(data.frame(t = .POSIXct(cells, tz = "")))
  for (x in list(given, r8to_raven(given))) {
    got <- converted(r8to_raven(x, types = open, convert_zones = TRUE))
    expect_identical(attr(got$t, "tzone"), "")
    expect_true(got == unset)
    expect_identical(r8hash(got), r8hash(unset))
  }
})
