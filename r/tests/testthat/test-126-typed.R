# test-126-typed.R
# ::R8::
# 2026- EDG rtemis.org

# Generics whose arguments and results have types, which each call checks.

# The message of the error that `expr` raises.
message_of <- function(expr) {
  conditionMessage(tryCatch(expr, error = identity))
}

test_that("a typed argument is checked and converted as in construction", {
  f <- declare_in("ty1", {
    A <- new_struct("A")
    f <- generic(
      "f",
      params(
        x,
        n = arg(type_integer(min = 0L), 1L),
        tol = arg(type_double(exclusive_min = 0), 1e-3),
        flag = arg(type_logical(), FALSE),
        loss = arg(type_character(values = c("sq", "log")), "sq"),
        id = arg(type_character(pattern = "^[a-z]+$"), "a")
      )
    )
    implement(f, A) <- function(x, n, tol, flag, loss, id) {
      list(n = n, tol = tol, flag = flag, loss = loss, id = id)
    }
    list(f = f, a = A())
  })
  a <- f[["a"]]
  f <- f[["f"]]
  expect_identical(
    f(a),
    list(n = 1L, tol = 1e-3, flag = FALSE, loss = "sq", id = "a")
  )
  # A whole double for an integer, an integer for a double, in either order.
  r <- converted(f(a, tol = 2L, n = 10))
  expect_identical(r[["n"]], 10L)
  expect_identical(r[["tol"]], 2)
  expect_identical(
    f(a, n = 0L, flag = TRUE, loss = "log", id = "bc")[["loss"]],
    "log"
  )
  # Through the validator: a compact sequence of length one, a non-ASCII string.
  expect_identical(f(a, n = seq_len(1))[["n"]], 1L)

  refused <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  refused(f(a, n = -1L), "value_problems_argument")
  refused(f(a, n = -1), "value_problems_argument")
  refused(f(a, n = 1.5), "value_problems_argument")
  refused(f(a, n = NA), "value_problems_argument")
  refused(f(a, n = 1:2), "value_problems_argument")
  refused(f(a, n = c(a = 1L)), "value_problems_argument")
  refused(f(a, n = "1"), "value_problems_argument")
  refused(f(a, tol = 0), "value_problems_argument")
  refused(f(a, tol = NA_real_), "value_problems_argument")
  refused(f(a, tol = Sys.Date()), "value_problems_argument")
  refused(f(a, flag = NA), "value_problems_argument")
  refused(f(a, flag = 1), "value_problems_argument")
  refused(f(a, loss = "hinge"), "value_problems_argument")
  refused(f(a, id = "A1"), "value_problems_argument")
})

test_that("every problem of every argument is in one condition", {
  f <- declare_in("ty2", {
    A <- new_struct("A")
    f <- generic(
      "f",
      params(
        x,
        n = arg(type_integer(min = 0L)),
        tol = arg(type_double(min = 0))
      )
    )
    implement(f, A) <- function(x, n, tol) NULL
    list(f = f, a = A())
  })
  a <- f[["a"]]
  f <- f[["f"]]
  e <- tryCatch(f(a, n = -1L, tol = "a"), error = identity)
  expect_s3_class(
    e,
    c("r8_argument_error", "r8_value_error", "r8_error"),
    exact = FALSE
  )
  expect_identical(
    class(e)[1:4],
    c(
      "r8_error_value_problems_argument",
      "r8_argument_error",
      "r8_value_error",
      "r8_error"
    )
  )
  lines <- strsplit(conditionMessage(e), "\n")[[1L]]
  expect_identical(
    lines[[1L]],
    "The call has 2 invalid values. [value_problems_argument]"
  )
  expect_identical(lines[[2L]], "  `n` [below_min]")
  expect_identical(lines[[3L]], "    Expected: an integer at least 0")
  expect_identical(lines[[4L]], "    Received: -1")
  expect_match(lines[[5L]], "^  `tol` ")
  expect_identical(e[["problems"]][["path"]], c("/n", "/tol"))
  expect_match(
    message_of(f(a, n = -1L, tol = 1)),
    "^`n` must be an integer at least 0, not -1. \\[value_problems_argument\\]\n"
  )
})

test_that("an argument of optional() that a call leaves out is NULL", {
  # One declaration, with the default stated or not.
  of <- function(ns, w) {
    env <- list(w = w)
    declare_in(ns, {
      P <- new_struct("P", fields = list(k = optional(type_vec(type_double()))))
      f <- eval(bquote(new_function("f", function(x, w = .(w)) list(w)), env))
      g <- eval(bquote(generic("g", params(x, w = .(w))), env))
      m <- eval(bquote(trait_method(params(x, w = .(w))), env))
      Fits <- new_trait("Fits", methods = list(fits = m))
      implement(g, P) <- function(x, w) list(w)
      impl(Fits, target = P, methods = list(fits = function(x, w) list(w)))
      list(P = P, f = f, g = g, fits = Fits@fits)
    })
  }
  short <- of("opt1", quote(arg(optional(type_vec(type_double())))))
  stated <- of("opt2", quote(arg(optional(type_vec(type_double())), NULL)))
  expect_identical(
    r8_function_ir("opt1::f")[["params"]],
    r8_function_ir("opt2::f")[["params"]]
  )
  expect_identical(formals(short[["f"]]), formals(stated[["f"]]))
  p <- short[["P"]]()
  expect_null(p$k)
  for (n in c("f", "g", "fits")) {
    call <- short[[n]]
    expect_identical(call(p), list(NULL))
    expect_identical(call(p, NULL), list(NULL))
    expect_identical(call(p, c(1, 2)), list(c(1, 2)))
    expect_error(call(p, "a"), class = "r8_error_value_problems_argument")
  }
  # Any other default is refused.
  expect_error(
    of("opt3", quote(arg(optional(type_vec(type_double())), 1))),
    class = "r8_error_declaration_failed"
  )
  # One value too: `NULL` is absent, and `NA` is no value of the type.
  one <- of("opt5", quote(arg(optional(type_double()))))
  p <- one[["P"]]()
  call <- one[["f"]]
  expect_identical(call(p), list(NULL))
  expect_identical(call(p, NULL), list(NULL))
  expect_identical(call(p, 1), list(1))
  expect_error(call(p, NA), class = "r8_error_value_problems_argument")
  # With a missing value, the two states are apart in the body.
  both <- of("opt6", quote(arg(optional(type_double(allow_missing = TRUE)))))
  p <- both[["P"]]()
  call <- both[["f"]]
  expect_identical(call(p), list(NULL))
  expect_identical(call(p, NA), list(NA_real_))
  # A result, and an element, which is never absent.
  first <- declare_in("opt4", {
    new_function(
      "first",
      function(x = arg(type_vec(type_vec(type_double())))) {
        if (length(x)) x[[1L]]
      },
      return_type = optional(type_vec(type_double()))
    )
  })
  expect_null(first(list()))
  expect_error(
    declare_in("opt7", {
      new_function("g", function(x = arg(type_vec(optional(type_date())))) x)
    }),
    "optional_misplaced"
  )
  expect_identical(first(list(c(1, 2))), c(1, 2))
})

test_that("NULL is no argument where the type holds no NULL", {
  t <- declare_in("ty3", {
    A <- new_struct("A")
    f <- generic(
      "f",
      params(
        x,
        n = arg(type_integer(min = 1L), 2L),
        gain = arg(type_double(allow_missing = TRUE), NA),
        mtry = arg(
          optional(type_integer(min = 1L)),
          description = "The variables tried at each split; `n` where omitted."
        ),
        w = arg(optional(type_vec(type_double())), NULL),
        k = arg(type_integer())
      ),
      rules = list(rule(mtry <= 10L))
    )
    implement(f, A) <- function(x, n, gain, mtry, w, k) {
      list(n = n, gain = gain, mtry = mtry, w = w)
    }
    list(f = f, a = A())
  })
  f <- t[["f"]]
  a <- t[["a"]]
  # Omitted or `NULL`: a constant default, the missing value of a type
  # that admits it, and `NULL` for an option of one value and of a vector.
  out <- list(n = 2L, gain = NA_real_, mtry = NULL, w = NULL)
  expect_identical(f(a, k = 1L), out)
  expect_identical(f(a, NULL, NULL, NULL, NULL, k = 1L), out)
  expect_identical(f(a, gain = NA, k = 1L)[["gain"]], NA_real_)
  # A value is checked by its type and the rules; the missing value is no
  # value of a type that is not an option.
  expect_identical(f(a, mtry = 3L, k = 1L)[["mtry"]], 3L)
  expect_error(
    f(a, mtry = 11L, k = 1L),
    class = "r8_error_value_problems_argument"
  )
  e <- expect_error(
    f(a, mtry = NA_integer_, k = 1L),
    class = "r8_error_value_problems_argument"
  )
  expect_identical(e[["problems"]][["code"]], "na_value")
  # A required parameter given `NULL` is missing.
  e <- expect_error(f(a, k = NULL), class = "r8_error_value_problems_argument")
  expect_identical(e[["problems"]][["code"]], "missing_argument")
  expect_match(conditionMessage(e), "^`k` is required.")
  expect_identical(
    formals(f),
    as.pairlist(alist(
      x = ,
      n = 2L,
      gain = NA_real_,
      mtry = NULL,
      w = NULL,
      k =
    ))
  )
})

test_that("a missing argument is the core's refusal, and an error while forcing is R's own", {
  f <- declare_in("ty4", {
    A <- new_struct("A")
    f <- generic("f", params(x, n = arg(type_integer()), lazy))
    implement(f, A) <- function(x, n, lazy) n
    list(f = f, a = A())
  })
  a <- f[["a"]]
  f <- f[["f"]]
  e <- expect_error(f(a), class = "r8_error_call_argument_missing")
  expect_identical(
    e[["headline"]],
    "`n` is not given, and `f()` takes no default for it."
  )
  expect_identical(e[["expected"]], "integer")
  e <- expect_error(f(n = 1L), class = "r8_error_call_argument_missing")
  expect_identical(e[["expected"]], "any value")
  e <- tryCatch(f(a, n = stop("while forcing")), error = identity)
  expect_s3_class(e, "simpleError")
  expect_identical(conditionMessage(e), "while forcing")
  # An untyped argument stays lazy.
  expect_identical(f(a, 2L, stop("not forced")), 2L)
  g <- function(m) f(a, n = m)
  expect_error(g(), "argument \"m\" is missing, with no default")
})

test_that("typed and dispatched arguments are forced in the order of the formals", {
  f <- declare_in("ty5", {
    A <- new_struct("A")
    f <- generic(
      "f",
      params(a = arg(type_integer()), x, b = arg(type_integer()), y),
      dispatch = "x"
    )
    implement(f, A) <- function(a, x, b, y) c(a, b)
    list(f = f, a = A())
  })
  order <- character()
  say <- function(name, value) {
    order <<- c(order, name)
    value
  }
  expect_identical(
    f[["f"]](
      y = say("y", 1),
      b = say("b", 2L),
      x = say("x", f[["a"]]),
      a = say("a", 1L)
    ),
    c(1L, 2L)
  )
  expect_identical(order, c("a", "x", "b"))
})

test_that("R8 types, type_subtype(), and type_dyn() are checked exactly", {
  t <- declare_in("ty6", {
    Range <- new_struct(
      "Range",
      fields = list(lo = type_double(), hi = type_double())
    )
    Window <- new_struct(
      "Window",
      fields = list(label = type_character()),
      extends = Range
    )
    Other <- new_struct("Other")
    Planar <- new_trait(
      "Planar",
      methods = list(area = trait_method(params(x)))
    )
    Square <- new_struct("Square", fields = list(side = type_double()))
    Tile <- new_struct("Tile", extends = Square)
    impl(Planar, target = Square, methods = list(area = function(x) x$side^2))
    A <- new_struct("A")
    f <- generic(
      "f",
      params(
        x,
        exact = arg(optional(Range), NULL),
        sub = arg(optional(type_subtype(Range)), NULL),
        shape = arg(optional(type_dyn(Planar)), NULL)
      )
    )
    implement(f, A) <- function(x, exact, sub, shape) "ok"
    list(
      f = f,
      a = A(),
      Range = Range,
      Window = Window,
      Other = Other,
      Square = Square,
      Tile = Tile
    )
  })
  f <- t[["f"]]
  a <- t[["a"]]
  range <- t[["Range"]](lo = 0, hi = 1)
  window <- t[["Window"]](lo = 0, hi = 1, label = "w")
  refused <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  expect_identical(f(a, exact = range), "ok")
  refused(f(a, exact = window), "value_problems_argument")
  refused(f(a, exact = 1), "value_problems_argument")
  # Each twice: the first value of a registered type that the parameter admits
  # passes by its type and admits it, the second by the admitted type; a type
  # that it does not admit goes to the validator both times.
  for (i in 1:2) {
    expect_identical(f(a, sub = range), "ok")
    expect_identical(f(a, sub = window), "ok")
    expect_identical(f(a, shape = t[["Square"]](side = 1)), "ok")
    expect_identical(f(a, shape = t[["Tile"]](side = 1)), "ok")
    refused(f(a, sub = t[["Other"]]()), "value_problems_argument")
    refused(f(a, shape = t[["Other"]]()), "value_problems_argument")
    refused(f(a, shape = list(side = 1)), "value_problems_argument")
  }
  expect_identical(f(a, NULL, NULL, NULL), "ok")
})

test_that("a stale struct's first value goes to the validator, which refuses it", {
  out <- declare_in("ty6s", {
    P <- new_struct("P", fields = list(a = type_double()))
    C <- new_struct("C", fields = list(b = type_double()), extends = P)
    f <- new_function("f", function(x = arg(type_subtype(P))) "ok")
    list(C = C, f = f)
  })
  x <- out$C(a = 1, b = 2)
  suppressWarnings(declare_in("ty6s", {
    new_struct("P", fields = list(a = type_double(min = 5)))
  }))
  e <- expect_error(out$f(x), class = "r8_error_value_problems_argument")
  expect_identical(e[["problems"]][["code"]], "type_stale")
})

test_that("a parameter of type_dyn() takes an object of a class with an impl", {
  t <- declare_in("ty6h", {
    Sized <- new_trait("Sized", methods = list(size = trait_method(params(x))))
    impl(Sized, target = host_class("data.frame"), methods = list(size = nrow))
    Box <- new_struct("Box", fields = list(n = type_integer()))
    impl(Sized, target = Box, methods = list(size = function(x) x$n))
    total <- new_function(
      "total",
      function(
        x = arg(type_dyn(Sized)),
        y = arg(optional(type_dyn(Sized)), NULL)
      ) {
        Sized@size(x) + if (is.null(y)) 0L else Sized@size(y)
      }
    )
    Holder <- new_struct("Holder", fields = list(x = type_dyn(Sized)))
    list(total = total, Box = Box, Holder = Holder)
  })
  total <- t[["total"]]
  for (i in 1:2) {
    expect_identical(total(iris), 150L)
    expect_identical(total(t[["Box"]](n = 2L), head(iris)), 8L)
  }
  expect_error(total(list(a = 1)), class = "r8_error_value_problems_argument")
  expect_error(total(1:3), class = "r8_error_value_problems_argument")
  # A field of type_dyn() holds R8 values alone.
  expect_error(t[["Holder"]](x = iris), class = "r8_error_value_problems")
  # R8's Tabular: tables and data frames give named columns.
  rows <- declare_in("ty6h", {
    new_function("rows", function(x = arg(type_dyn(Tabular))) nrow(x))
  })
  expect_identical(rows(iris), 150L)
  expect_identical(rows(Raven(a = 1:3)), 3L)
  expect_error(rows(list(a = 1:3)), class = "r8_error_not_tabular")
})

test_that("a vector argument passes the test of its elements as a field does", {
  # The test of a call admits a vector of logicals, integers, doubles, or
  # ASCII strings without the validator; each argument has the outcome of the
  # same value in a field of the same type.
  types <- list(
    d = type_vec(type_double()),
    d_min = type_vec(type_double(min = 0)),
    d_open = type_vec(type_double(exclusive_min = 0, exclusive_max = 1)),
    d_finite = type_vec(type_double(exclusive_min = -Inf, exclusive_max = Inf)),
    d_na = type_vec(type_double(allow_missing = TRUE)),
    d_set = type_vec(type_double(values = c(0.5, 1))),
    i = type_vec(type_integer()),
    i_range = type_vec(type_integer(min = 1L, max = 3L)),
    l = type_vec(type_logical()),
    d_len = type_vec(type_double(), min_length = 2L, max_length = 3L),
    d_unique = type_vec(type_double(), unique = TRUE),
    s = type_vec(type_character()),
    s_set = type_vec(type_character(values = c("a", "b"))),
    s_pattern = type_vec(type_character(pattern = "^[a-z]$")),
    s_unique = type_vec(type_character(), unique = TRUE)
  )
  values <- list(
    numeric(),
    c(0.5, 1),
    c(0, 1),
    c(-1, 2),
    c(1, NA),
    c(1, NaN),
    c(1, Inf),
    c(1, -Inf),
    c(a = 1),
    c(1, 1),
    c(1, 2, 3, 4),
    1:3,
    c(0L, 3L, 4L),
    c(1L, NA),
    c(TRUE, FALSE),
    c(TRUE, NA),
    seq_len(5L),
    character(),
    c("a", "b"),
    c("a", "c"),
    c("a", NA),
    c("a", "\u00e9"),
    c(k = "a"),
    c("a", "a"),
    c("ab", ""),
    factor("a"),
    as.character(1:3)
  )
  fns <- declare_in("ty_vec", {
    lapply(names(types), function(n) {
      fn <- function(x) x
      formals(fn)$x <- call("arg", types[[n]])
      list(
        f = new_function(paste0("f_", n), fn),
        S = new_struct(paste0("S_", n), fields = list(x = types[[n]]))
      )
    })
  })
  for (k in seq_along(types)) {
    f <- fns[[k]][["f"]]
    S <- fns[[k]][["S"]]
    for (v in values) {
      field <- conversion_lines(S(x = v)$x)
      arg <- conversion_lines(f(v))
      label <- paste(names(types)[[k]], deparse(v))
      # A field and an argument of one type make the same changes.
      expect_identical(arg[["lines"]], field[["lines"]], label = label)
      field <- field[["value"]]
      arg <- arg[["value"]]
      if (inherits(field, "error")) {
        expect_s3_class(arg, "r8_argument_error")
        expect_gt(length(field[["problems"]][["code"]]), 0L)
        expect_identical(
          arg[["problems"]][["code"]],
          field[["problems"]][["code"]],
          label = label
        )
      } else {
        expect_identical(arg, field, label = label)
      }
    }
  }
})

test_that("containers, matrices, tables, and host classes go to the validator", {
  t <- declare_in("ty7", {
    A <- new_struct("A")
    f <- generic(
      "f",
      params(
        x,
        v = arg(type_vec(type_double(min = 0)), c(1, 2)),
        m = arg(
          optional(type_matrix(type = type_double(), ncol = 2L)),
          NULL
        ),
        g = arg(optional(type_factor(levels = c("a", "b"))), NULL),
        d = arg(
          optional(type_table(columns = list(k = type_integer()))),
          NULL
        ),
        w = arg(
          optional(type_btree_map(type_double())),
          description = "The weights by name; `c(a = 1)` where omitted."
        ),
        fn = arg(optional(host_class("function")), NULL),
        df = arg(
          optional(host_class("data.frame")),
          description = "The data; a table of no rows where omitted."
        )
      )
    )
    implement(f, A) <- function(x, v, m, g, d, w, fn, df) {
      if (is.null(w)) {
        w <- c(a = 1)
      }
      if (is.null(df)) {
        df <- data.frame()
      }
      list(v = v, m = m, w = w, class = class(df))
    }
    list(f = f, a = A())
  })
  f <- t[["f"]]
  a <- t[["a"]]
  refused <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  expect_null(f(a)[["m"]])
  expect_identical(f(a, m = diag(2))[["m"]], diag(2))
  expect_identical(f(a)[["class"]], "data.frame")
  # The stored form: an integer vector for doubles, a list for a map, each
  # stated by the call's message.
  expect_message(
    expect_identical(f(a, v = 1:3)[["v"]], c(1, 2, 3)),
    "`v`: 3 integers stored as doubles [stored_as_double]",
    fixed = TRUE,
    class = "r8_conversion"
  )
  expect_message(
    expect_identical(f(a, w = list(a = 1, b = 2))[["w"]], c(a = 1, b = 2)),
    "`w`: a named list stored as a named vector [stored_as_map]",
    fixed = TRUE,
    class = "r8_conversion"
  )
  expect_message(
    expect_identical(f(a, w = c(b = 2, a = 1))[["w"]], c(a = 1, b = 2)),
    "`w`: names sorted by code point [names_sorted]",
    fixed = TRUE,
    class = "r8_conversion"
  )
  expect_identical(
    f(
      a,
      df = structure(data.frame(), class = c("tbl_df", "tbl", "data.frame"))
    )[["class"]],
    c("tbl_df", "tbl", "data.frame")
  )
  expect_no_error(f(a, fn = sum))
  refused(f(a, v = c(1, -1)), "value_problems_argument")
  refused(f(a, m = diag(3)), "value_problems_argument")
  # A text that names a level is stored as that level, with a message.
  converted(f(a, g = "a"))
  refused(f(a, g = "c"), "value_problems_argument")
  refused(f(a, d = data.frame(k = "a")), "value_problems_argument")
  refused(
    f(a, fn = "sum"),
    "value_problems_argument"
  )
  refused(f(a, df = diag(2)), "value_problems_argument")
})

test_that("a typed generic of several dispatched arguments checks, then dispatches", {
  t <- declare_in("ty8", {
    Range <- new_struct("Range", fields = list(lo = type_double()))
    Wide <- new_struct("Wide", extends = Range)
    Grid <- new_struct("Grid")
    snap <- generic(
      "snap",
      params(
        x = arg(type_subtype(Range)),
        n = arg(type_integer(), 1L),
        grid,
        "..."
      ),
      dispatch = c("x", "grid")
    )
    implement(snap, Range, Grid) <- function(x, n, grid, ..., k = 0L) {
      paste("grid", n, k)
    }
    implement(snap, Wide) <- function(x, n, grid, ...) paste("wide", n)
    list(snap = snap, r = Range(lo = 0), w = Wide(lo = 0), g = Grid())
  })
  snap <- t[["snap"]]
  expect_identical(snap(t[["r"]], grid = t[["g"]], n = 2L, k = 3L), "grid 2 3")
  expect_identical(snap(t[["w"]], 1L, 7), "wide 1")
  expect_error(
    snap(1, 1L, t[["g"]]),
    class = "r8_error_value_problems_argument"
  )
  expect_error(snap(t[["r"]], 1L, 7), class = "r8_error_method_missing")
  expect_error(
    snap(t[["w"]], 1L, t[["g"]]),
    class = "r8_error_dispatch_ambiguous"
  )
})

test_that("a typed replacement generic checks its value", {
  t <- declare_in("ty9", {
    A <- new_struct("A", fields = list(n = type_integer()))
    `n_of<-` <- generic(
      "n_of<-",
      params(x, value = arg(type_integer(min = 0L)))
    )
    implement(`n_of<-`, A) <- function(x, value) {
      x$n <- value
      x
    }
    list(set = `n_of<-`, A = A)
  })
  `n_of<-` <- t[["set"]]
  a <- t[["A"]](n = 1L)
  converted(n_of(a) <- 5)
  expect_identical(a$n, 5L)
  expect_error(n_of(a) <- -1L, class = "r8_error_value_problems_argument")
})

test_that("the contract belongs to the generic's call", {
  t <- declare_in("ty10", {
    A <- new_struct("A")
    B <- new_struct("B", extends = A)
    f <- generic(
      "f",
      params(x, n = arg(type_integer(min = 0L))),
      return_type = type_integer()
    )
    implement(f, A) <- function(x, n) "not an integer"
    implement(f, B) <- function(x, n) {
      n <- -5L
      inner <- r8next_impl()
      nchar(inner) + n
    }
    list(f = f, A = A, B = B)
  })
  f <- t[["f"]]
  # r8next_impl() passes a value outside the type and returns a result
  # outside the return type; the call's own result is checked.
  expect_identical(f(t[["B"]](), 1L), 9L)
  expect_identical(r8method(f, t[["A"]])(t[["A"]](), -1L), "not an integer")
  expect_error(f(t[["A"]](), 1L), class = "r8_error_value_problems_result")
})

test_that("a result is checked, converted, and keeps its visibility", {
  t <- declare_in("ty11", {
    A <- new_struct("A")
    f <- generic("f", params(x, value), return_type = type_integer(min = 0L))
    implement(f, A) <- function(x, value) value
    quiet <- generic("quiet", params(x), return_type = type_double())
    implement(quiet, A) <- function(x) invisible(1)
    both <- generic(
      "both",
      params(x, n = arg(type_integer())),
      return_type = type_double()
    )
    implement(both, A) <- function(x, n) n
    maybe <- generic(
      "maybe",
      params(x),
      return_type = type_double(allow_missing = TRUE)
    )
    implement(maybe, A) <- function(x) NULL
    list(f = f, quiet = quiet, both = both, maybe = maybe, a = A())
  })
  f <- t[["f"]]
  a <- t[["a"]]
  expect_identical(f(a, 3L), 3L)
  expect_identical(f(a, 3), 3L)
  expect_true(withVisible(f(a, 3L))[["visible"]])
  expect_identical(
    withVisible(t[["quiet"]](a)),
    list(value = 1, visible = FALSE)
  )
  expect_identical(converted(t[["both"]](a, 2)), 2)
  expect_null(t[["maybe"]](a))
  e <- tryCatch(f(a, -1L), error = identity)
  expect_identical(
    class(e)[1:4],
    c(
      "r8_error_value_problems_result",
      "r8_result_error",
      "r8_type_error",
      "r8_error"
    )
  )
  expect_identical(
    conditionMessage(e),
    paste0(
      "`f()` returned a result from its method for `ty11::A` that fails its return type. The arguments passed their checks; the code of its method for `ty11::A` must return a value of that type. [value_problems_result]\n",
      "  the result [below_min]\n",
      "    Expected: an integer at least 0\n",
      "    Received: -1"
    )
  )
  expect_error(f(a, NULL), class = "r8_error_value_problems_result")
  expect_error(f(a, stop("in the method")), "in the method")
})

test_that("a method's own return type is the one checked", {
  t <- declare_in("ty12", {
    Model <- new_struct("Model", fields = list(rss = type_double()))
    Linear <- new_struct("Linear", extends = Model)
    Tree <- new_struct("Tree", extends = Model)
    A <- new_struct("A")
    B <- new_struct("B")
    C <- new_struct("C")
    Fit <- new_trait(
      "Fit",
      methods = list(
        fit = trait_method(
          params(x, out),
          default_impl = function(x, out) out,
          return_type = type_subtype(Model)
        )
      )
    )
    impl(
      Fit,
      target = A,
      methods = list(
        fit = impl_method(function(x, out) out, return_type = Linear)
      )
    )
    impl(Fit, target = B, methods = list(fit = function(x, out) out))
    impl(Fit, target = C)
    impl(
      Fit,
      target = "data.frame",
      methods = list(
        fit = impl_method(function(x, out) out, return_type = Tree)
      )
    )
    list(fit = Fit@fit, A = A, B = B, C = C, Linear = Linear, Tree = Tree)
  })
  fit <- t[["fit"]]
  linear <- t[["Linear"]](rss = 1)
  tree <- t[["Tree"]](rss = 1)
  expect_identical(fit(t[["A"]](), linear), linear)
  expect_error(
    fit(t[["A"]](), tree),
    class = "r8_error_value_problems_result"
  )
  expect_identical(fit(t[["B"]](), tree), tree)
  expect_error(fit(t[["B"]](), 1), class = "r8_error_value_problems_result")
  expect_identical(fit(data.frame(), tree), tree)
  expect_error(
    fit(data.frame(), linear),
    class = "r8_error_value_problems_result"
  )
  expect_error(fit(t[["C"]](), 1), class = "r8_error_value_problems_result")
})

test_that("Self is the type of the first dispatched argument", {
  t <- declare_in("ty13", {
    A <- new_struct("A", fields = list(n = type_integer()))
    B <- new_struct("B", extends = A)
    same <- generic("same", params(x, out), return_type = "Self")
    implement(same, A) <- function(x, out) out
    implement(same, type_vec(type_double())) <- function(x, out) out
    implement(same, "name") <- function(x, out) out
    list(same = same, A = A, B = B)
  })
  same <- t[["same"]]
  a <- t[["A"]](n = 1L)
  b <- t[["B"]](n = 1L)
  expect_identical(same(a, a), a)
  expect_identical(same(b, b), b)
  expect_error(same(b, a), class = "r8_error_value_problems_result")
  expect_identical(same(1, 2), 2)
  expect_error(same(1, "a"), class = "r8_error_value_problems_result")
  # A symbol is a value.
  expect_identical(same(quote(not_bound), quote(other)), quote(other))
  expect_error(
    same(quote(not_bound), 1),
    class = "r8_error_value_problems_result"
  )
})

test_that("a declaration made again replaces the signature", {
  t <- declare_in("ty14", {
    A <- new_struct("A")
    f <- generic("f", params(x, n = arg(type_integer(max = 5L))))
    implement(f, A) <- function(x, n) n
    list(f = f, A = A)
  })
  f <- t[["f"]]
  a <- t[["A"]]()
  expect_identical(f(a, 5L), 5L)
  expect_error(f(a, 6L), class = "r8_error_value_problems_argument")
  again <- function() {
    declare_in("ty14", generic("f", params(x, n = arg(type_integer(max = 9L)))))
  }
  invisible(again())
  expect_identical(f(a, 6L), 6L)
  # While a call forces its arguments.
  wider <- function() {
    declare_in(
      "ty14",
      generic("f", params(x, n = arg(type_integer(max = 99L))))
    )
    50L
  }
  expect_identical(f(a, wider()), 50L)
  fewer <- function() {
    declare_in("ty14", generic("f", params(x, n)))
    "untyped"
  }
  expect_identical(f(a, fewer()), "untyped")
  # A result type declared while the method runs.
  g <- declare_in("ty14", {
    A <- t[["A"]]
    g <- generic("g", params(x, k), return_type = type_integer())
    implement(g, A) <- function(x, k) k()
    g
  })
  widen <- function() {
    declare_in(
      "ty14",
      generic("g", params(x, k), return_type = type_character())
    )
    "a string"
  }
  expect_identical(g(a, widen), "a string")
})

test_that("a typed generic of many parameters is checked", {
  n <- 60L
  nms <- paste0("p", seq_len(n))
  p <- do.call(
    params,
    c(
      list(quote(x)),
      stats::setNames(
        lapply(seq_len(n), function(i) {
          bquote(arg(type_integer(min = .(i)), .(i)))
        }),
        nms
      )
    )
  )
  f <- declare_in("ty15", {
    A <- new_struct("A")
    f <- generic("f", p)
    implement(f, A) <- as.function(c(
      stats::setNames(rep(list(quote(expr = )), n + 1L), c("x", nms)),
      as.call(c(list(as.name("sum")), lapply(nms, as.name)))
    ))
    list(f = f, a = A())
  })
  expect_identical(f[["f"]](f[["a"]]), sum(seq_len(n)))
  expect_error(
    f[["f"]](f[["a"]], p60 = 1L),
    class = "r8_error_value_problems_argument"
  )
})

test_that("a method sees the argument as given or converted", {
  t <- declare_in("ty16", {
    A <- new_struct("A")
    f <- generic("f", params(x, n = arg(type_integer(), 1L), "..."))
    implement(f, A) <- function(x, n, ...) {
      list(
        missing = missing(n),
        n = n,
        dots = list(...),
        parent = parent.frame()
      )
    }
    list(f = f, a = A())
  })
  f <- t[["f"]]
  a <- t[["a"]]
  expect_false(f(a)[["missing"]])
  expect_false(converted(f(a, 2))[["missing"]])
  expect_identical(converted(do.call(f, list(a, n = 3)))[["n"]], 3L)
  expect_identical((a |> f(n = 4L, k = 2))[["dots"]], list(k = 2))
  # The caller's variable keeps its own value.
  n <- 7
  converted(f(a, n))
  expect_identical(n, 7)
})

test_that("a field of a host class holds an object of the class only", {
  t <- declare_in("ty17", {
    S <- new_struct(
      "S",
      fields = list(
        fit = optional(host_class("lm")),
        fn = optional(host_class("function")),
        sym = optional(host_class("name")),
        call = optional(host_class("call")),
        cond = optional(host_class("if"))
      )
    )
    S
  })
  fit <- stats::lm(dist ~ speed, datasets::cars)
  expect_s3_class(t(fit = fit)$fit, "lm")
  expect_no_error(t(fit = stats::glm(dist ~ speed, data = datasets::cars)))
  expect_no_error(t(
    fn = sum,
    sym = quote(not_bound),
    call = quote(stop("evaluated")),
    cond = quote(if (a) b)
  ))
  refused <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  refused(
    t(fit = 1),
    "value_problems"
  )
  refused(t(fit = data.frame()), "value_problems")
  refused(t(fn = "sum"), "value_problems")
  refused(t(call = quote(x)), "value_problems")
})

test_that("a class of an S4 object's superclasses is its class", {
  skip_if_not_installed("Matrix")
  t <- declare_in("ty18", {
    A <- new_struct("A")
    f <- generic(
      "f",
      params(
        x,
        m = arg(host_class("Matrix", package = "Matrix", system = "s4"))
      )
    )
    implement(f, A) <- function(x, m) "ok"
    list(f = f, a = A())
  })
  m <- Matrix::Matrix(c(1, 0, 0, 1), 2, sparse = TRUE)
  expect_identical(t[["f"]](t[["a"]], m), "ok")
  expect_error(
    t[["f"]](t[["a"]], diag(2)),
    class = "r8_error_value_problems_argument"
  )
})

test_that("a parameter's name is not one of R8's", {
  expect_error(
    params(x, .r8_v = 1),
    class = "r8_error_param_name_reserved_prefix"
  )
  expect_error(
    params(x, .r8_f),
    class = "r8_error_param_name_reserved_prefix"
  )
})

test_that("a From impl's result of another type is a result error", {
  t <- declare_in("ty19", {
    A <- new_struct("A")
    B <- new_struct("B")
    impl(
      From(type_vec(type_double())),
      target = A,
      methods = list(from = function(x) B())
    )
    A
  })
  expect_error(r8convert(1, t), class = "r8_error_from_impl_result")
})

test_that("print() of a generic and of a trait shows types, defaults, and return types", {
  t <- declare_in("ty20", {
    Model <- new_struct("Model")
    Linear <- new_struct("Linear", extends = Model)
    A <- new_struct("A")
    B <- new_struct("B")
    train <- generic(
      "train",
      params(
        x,
        y,
        n = arg(type_integer(min = 0L), 1),
        loss = arg(type_character(values = c("sq", "log"))),
        w = arg(optional(type_vec(type_double(min = 0))), NULL),
        k = length(x),
        "..."
      ),
      return_type = type_subtype(Model)
    )
    implement(train, A, return_type = Linear) <- function(
      x,
      y,
      n,
      loss,
      w,
      k,
      ...
    ) {
      Linear()
    }
    implement(train, B) <- function(x, y, n, loss, w, k, ...) Model()
    plain <- generic("plain", params(x, y))
    same <- generic("same", params(x, y), return_type = "Self")
    Fit <- new_trait(
      "Fit",
      methods = list(
        fit = trait_method(
          params(x, n = arg(type_double(), 1)),
          return_type = Model
        ),
        note = trait_method(params(x))
      )
    )
    list(train = train, plain = plain, same = same, Fit = Fit)
  })
  expect_identical(
    utils::capture.output(print(t[["train"]])),
    c(
      "<r8 generic ty20::train>",
      "train(x, y, n = 1L, loss, w = NULL, k = length(x), ...)",
      "  x     its class selects the method",
      "  y     any",
      "  n     integer [0, Inf)",
      "  loss  character {\"sq\", \"log\"}",
      "  w     optional vector of double [0, Inf]",
      "  k     any",
      "  -> subtype of ty20::Model",
      "Methods (2):",
      "  ty20::B",
      "  ty20::A -> ty20::Linear"
    )
  )
  expect_identical(
    utils::capture.output(print(t[["plain"]])),
    c(
      "<r8 generic ty20::plain>",
      "plain(x, y)",
      "  x  its class selects the method",
      "  y  any",
      "Methods (0)"
    )
  )
  expect_identical(
    utils::capture.output(print(t[["same"]]))[[5L]],
    "  -> the type of x"
  )
  expect_identical(
    utils::capture.output(print(t[["Fit"]])),
    c(
      "<r8 trait ty20::Fit>",
      "  fit(x, n = 1)",
      "    x  its class selects the method",
      "    n  double",
      "    -> ty20::Model",
      "  note(x)",
      "    x  its class selects the method"
    )
  )
})
