# test-130-functions.R
# ::R8::
# 2026- EDG rtemis.org

# Typed functions: new_function(), the check of arguments and results in the
# function's own frame, rules over parameters, and the declaration.

test_that("a typed function checks and converts its arguments", {
  clip <- declare_in("fn1", {
    new_function(
      "clip",
      function(
        x = arg(type_vec(type_double())),
        lo = arg(type_double()),
        hi = arg(type_double(), 1)
      ) {
        pmin(pmax(x, lo), hi)
      }
    )
  })
  expect_true(inherits(clip, "r8_function"))
  expect_identical(names(formals(clip)), c("x", "lo", "hi"))
  expect_identical(converted(clip(c(-1, 0.5, 3), lo = 0L)), c(0, 0.5, 1))
  e <- expect_error(
    clip("a", lo = "b"),
    class = "r8_error_value_problems_argument"
  )
  expect_match(
    conditionMessage(e),
    "The call has 2 invalid values.",
    fixed = TRUE
  )
  expect_match(conditionMessage(e), "`lo` [type_mismatch]", fixed = TRUE)
  expect_error(clip(1), "lo", class = "error")
  # A whole double is the integer of an integer parameter.
  n_of <- declare_in("fn1", {
    new_function("n_of", function(n = arg(type_integer(min = 1L))) n)
  })
  expect_identical(converted(n_of(2)), 2L)
  expect_error(n_of(0L), class = "r8_error_value_problems_argument")
  # A default that the function decides is `NULL` in the body.
  first <- declare_in("fn1", {
    new_function(
      "first",
      function(
        x = arg(type_vec(type_double())),
        n = arg(
          type_integer(min = 1L),
          NULL,
          description = "The elements to keep; all of `x` where omitted."
        )
      ) {
        if (is.null(n)) {
          n <- length(x)
        }
        x[seq_len(n)]
      }
    )
  })
  expect_identical(first(c(3, 4)), c(3, 4))
  expect_identical(first(c(3, 4), NULL), c(3, 4))
  expect_identical(first(c(3, 4), 1L), 3)
  expect_error(first(c(3, 4), 0L), class = "r8_error_value_problems_argument")
})

test_that("the body runs in the function's own frame", {
  fit <- declare_in("fn2", {
    new_function(
      "fit",
      function(
        data = arg(host_class("data.frame")),
        y = arg(type_character()),
        n = arg(type_integer(), 3L),
        ...
      ) {
        list(
          label = deparse(substitute(data)),
          call = match.call(),
          sys = sys.call(),
          missing_n = missing(n),
          caller = parent.frame(),
          nargs = nargs(),
          dots = list(...)
        )
      }
    )
  })
  visits <- data.frame(a = 1)
  out <- fit(visits, "a", extra = 2)
  expect_identical(out$label, "visits")
  expect_identical(out$call, quote(fit(data = visits, y = "a", extra = 2)))
  expect_identical(out$sys, quote(fit(visits, "a", extra = 2)))
  expect_true(out$missing_n)
  expect_identical(out$caller, environment())
  expect_identical(out$nargs, 3L)
  expect_identical(out$dots, list(extra = 2))
  seen <- new.env()
  done <- declare_in("fn2", {
    new_function("done", function(x = arg(type_double())) {
      on.exit(assign("ran", TRUE, envir = seen))
      x
    })
  })
  expect_identical(done(1), 1)
  expect_true(seen$ran)
})

test_that("a return type checks each return() and the last value", {
  pick <- declare_in("fn3", {
    new_function(
      "pick",
      function(x = arg(type_double())) {
        inner <- function() return("inner")
        if (x > 10) {
          return(invisible(10L))
        }
        if (x < 0) {
          return("negative")
        }
        q <- quote(return("quoted"))
        if (identical(inner(), "inner")) x * 2
      },
      return_type = type_double()
    )
  })
  expect_identical(pick(1), 2)
  out <- converted(withVisible(pick(20)))
  expect_identical(out, list(value = 10, visible = FALSE))
  e <- expect_error(pick(-1), class = "r8_error_value_problems_result")
  expect_match(
    conditionMessage(e),
    "`pick()` returned a result that fails its return type. The arguments passed their checks; the code of `pick()` must return a value of that type. [value_problems_result]\n  the result [",
    fixed = TRUE
  )
  # A vector result names its places as elements of the result, under the
  # same headline.
  several <- declare_in("fn3v", {
    new_function(
      "several",
      function(x = arg(type_double())) c(-1, 1, -2),
      return_type = type_vec(type_double(min = 0))
    )
  })
  e <- expect_error(several(1), class = "r8_error_value_problems_result")
  expect_match(
    conditionMessage(e),
    paste0(
      "`several()` returned a result that fails its return type. The arguments passed their checks; the code of `several()` must return a value of that type. [value_problems_result]\n",
      "  the result: 2 values at elements 1, 3 [below_min]"
    ),
    fixed = TRUE
  )
  none <- declare_in("fn3", {
    new_function(
      "none",
      function(x = arg(type_double())) NULL,
      return_type = type_double()
    )
  })
  expect_error(none(1), class = "r8_error_value_problems_result")
})

test_that("the check of a result wraps the value, and the body runs as written", {
  run <- declare_in("fn_value", {
    new_function(
      "run",
      function(x = arg(type_vec(type_double()))) {
        y <- numeric(length(x))
        for (i in seq_along(x)) {
          y[[i]] <- 2 * x[[i]]
        }
        y
      },
      return_type = type_vec(type_double())
    )
  })
  expect_identical(run(c(1, 2)), c(2, 4))
  # After the check of the arguments, the body's statements, then the check of
  # its last value alone: `y`, which the body assigns, is visible by its form,
  # and passes to the routine `value` without withVisible().
  b <- body(run)[[3L]]
  expect_identical(b[[1L]], as.name("{"))
  expect_identical(b[[2L]], quote(y <- numeric(length(x))))
  expect_identical(b[[3L]][[1L]], as.name("for"))
  expect_identical(b[[4L]][[1L]], as.name(".Call"))
  expect_identical(b[[4L]][[5L]], quote(y))
  # The check of the arguments takes the frame as a closure made and bound in
  # it, without a source reference.
  expect_identical(
    body(run)[[2L]][[3L]],
    call(
      "<-",
      quote(.r8_frame),
      as.call(list(as.name("function"), NULL, NULL, NULL))
    )
  )
  branch <- declare_in("fn_value", {
    new_function(
      "branch",
      function(x = arg(type_double())) {
        if (x > 0) {
          invisible(x)
        } else if (x < -5) {
          "low"
        } else {
          x * 2
        }
      },
      return_type = type_double()
    )
  })
  expect_identical(withVisible(branch(1)), list(value = 1, visible = FALSE))
  expect_identical(withVisible(branch(-1)), list(value = -2, visible = TRUE))
  expect_error(branch(-6), class = "r8_error_value_problems_result")
})

test_that("a typed function's result has the visibility of the plain function's", {
  # A value visible or invisible by its form passes the routine `value` alone;
  # a name that may hold a promise, and a call, pass withVisible().
  bodies <- list(
    local = quote({
      y <- x + 1
      y
    }),
    constant = quote(2),
    assigned = quote(y <- x),
    invisible = quote(invisible(x)),
    invisible_none = quote(invisible()),
    param = quote(x),
    call = quote(identity(x)),
    call_invisible = quote(identity(invisible(x))),
    returned = quote({
      if (x > 100) {
        return(invisible(x))
      }
      return(x)
    }),
    branch_local = quote({
      if (x > 100) {
        z <- x
      }
      if (x > 100) z else x
    }),
    delayed = quote({
      y <- 1
      delayedAssign("y", invisible(x))
      y
    }),
    delayed_qualified = quote({
      y <- 1
      base::delayedAssign("y", invisible(x))
      y
    })
  )
  fns <- declare_in("fn_visible", {
    lapply(names(bodies), function(n) {
      fn <- as.function(c(alist(x = arg(type_double())), bodies[[n]]))
      list(
        plain = as.function(c(alist(x = ), bodies[[n]])),
        typed = new_function(
          paste0("v_", n),
          fn,
          return_type = type_double(na = TRUE)
        )
      )
    })
  })
  names(fns) <- names(bodies)
  for (n in names(bodies)) {
    plain <- fns[[n]][["plain"]]
    typed <- fns[[n]][["typed"]]
    # Interpreted, then byte-compiled.
    for (compiled in c(FALSE, TRUE)) {
      if (compiled) {
        plain <- compiler::cmpfun(plain)
        typed <- compiler::cmpfun(typed)
      }
      # The check forces the argument, so an argument of invisible() gives a
      # visible parameter, as in a function that forces it first.
      for (arg in list(quote(1), quote(200))) {
        expect_identical(
          eval(call("withVisible", as.call(list(typed, arg)))),
          eval(call("withVisible", as.call(list(plain, arg)))),
          label = paste(n, deparse(arg), if (compiled) "compiled")
        )
      }
    }
  }
  # A local that the block assigns, and a typed parameter, which the check
  # forces, pass no withVisible(); a body that binds names by other means
  # passes it.
  for (n in c("local", "param", "assigned", "constant")) {
    b <- body(fns[[n]][["typed"]])
    expect_false(any(grepl("withVisible", deparse(b), fixed = TRUE)), label = n)
  }
  for (n in c("delayed", "branch_local", "call")) {
    b <- body(fns[[n]][["typed"]])
    expect_true(any(grepl("withVisible", deparse(b), fixed = TRUE)), label = n)
  }
  # invisible(...) has a visibility known when it runs.
  dots <- declare_in("fn_visible", {
    new_function(
      "v_dots",
      function(x = arg(type_double()), ...) invisible(...),
      return_type = type_double(na = TRUE)
    )
  })
  expect_identical(withVisible(dots(1, 2)), list(value = 2, visible = FALSE))
  expect_identical(withVisible(dots(1)), list(value = NULL, visible = FALSE))
})

test_that("a typed call leaves no reference to its arguments once it returns", {
  # The frame passes to R8's routines as a closure bound in it, which R
  # discounts when it releases the frame, so the caller's vector is not copied
  # at its next change, as after a call of a plain function.
  skip_if_not(capabilities("profmem"), "R without memory profiling")
  t <- declare_in("fn_frame", {
    A <- new_struct("A")
    g <- generic("g", params(x, v = arg(type_vec(type_double()))))
    implement(g, A) <- function(x, v) length(v)
    list(
      f = new_function("f", function(v = arg(type_vec(type_double()))) {
        length(v)
      }),
      r = new_function(
        "r",
        function(v = arg(type_vec(type_double()))) {
          n <- length(v)
          n
        },
        return_type = type_integer()
      ),
      g = g,
      a = A()
    )
  })
  # Each call is made from a function of its own; `plain` calls a function bound
  # here, since a closure made and left unbound in a frame keeps that frame.
  p <- function(v) length(v)
  calls <- list(
    plain = function(v) p(v),
    f = function(v) t[["f"]](v),
    r = function(v) t[["r"]](v),
    g = function(v) t[["g"]](t[["a"]], v),
    f_compiled = function(v) compiler::cmpfun(t[["f"]])(v)
  )
  for (n in names(calls)) {
    v <- numeric(10)
    out <- capture.output({
      tracemem(v)
      calls[[n]](v)
      v[[1L]] <- 1
      untracemem(v)
    })
    expect_false(any(grepl("tracemem[", out, fixed = TRUE)), label = n)
  }
})

test_that("rules hold over the typed parameters", {
  span <- declare_in("fn4", {
    new_function(
      "span",
      function(
        lo = arg(type_double()),
        hi = arg(type_double()),
        w = arg(type_double(na = TRUE), NA)
      ) {
        hi - lo
      },
      rules = list(
        order = rule(lo <= hi, description = "lo is at most hi."),
        rule(w > 0)
      )
    )
  })
  expect_identical(span(1, 3), 2)
  expect_identical(span(1, 3, w = 1), 2)
  e <- expect_error(
    span(3, 1, w = -1),
    class = "r8_error_value_problems_argument"
  )
  text <- conditionMessage(e)
  expect_match(text, "2 problems", fixed = TRUE)
  expect_match(text, "lo is at most hi.", fixed = TRUE)
  expect_match(text, "  Received: lo = 3, hi = 1", fixed = TRUE)
  e <- expect_error(
    declare_in("fn4", {
      new_function(
        "bad",
        function(x = arg(type_double()), y) x,
        rules = list(rule(x < y))
      )
    }),
    class = "r8_error_declaration_failed"
  )
  expect_match(
    conditionMessage(e),
    "`y` is not a typed parameter",
    fixed = TRUE
  )
  expect_match(conditionMessage(e), "val(y)", fixed = TRUE)
})

test_that("typed = \"strict\" asks a type of every parameter", {
  expect_error(
    declare_in("fn5", {
      new_function(
        "s",
        function(x, n = arg(type_integer()), ...) n,
        typed = "strict"
      )
    }),
    class = "r8_error_declaration_failed"
  )
  s <- declare_in("fn5", {
    new_function("s", function(n = arg(type_integer())) n, typed = "strict")
  })
  expect_identical(converted(s(1)), 1L)
  plain <- declare_in("fn5", new_function("plain", function(x, y = 2) x + y))
  expect_identical(plain(1), 3)
  none <- declare_in("fn5", new_function("none", function() 1))
  expect_identical(none(), 1)
})

test_that("the first refused part of a declaration gives the refusal", {
  # The parts in their order, each with an argument that is refused.
  untyped <- function(x) x
  bad <- list(
    function_name_invalid = list(name = "2a"),
    typed_invalid = list(typed = "all"),
    description_invalid = list(description = 1),
    param_type_invalid = list(fn = function(x = arg(1)) x),
    return_type_invalid = list(return_type = "Self"),
    not_rules = list(rules = 1)
  )
  given <- list(name = "f", fn = untyped)
  for (i in seq_along(bad)) {
    for (j in seq(i, length(bad))) {
      args <- utils::modifyList(given, c(bad[[i]], bad[[j]]))
      expect_error(
        do.call(new_function, args),
        class = paste0("r8_error_", names(bad)[[i]])
      )
    }
  }
  # The expression of a type or of the rules that raises an error gives its
  # condition in its part's place.
  expect_error(
    new_function("2a", untyped, return_type = stop("no type")),
    class = "r8_error_function_name_invalid"
  )
  expect_error(
    new_function("2a", untyped, rules = stop("no rules")),
    class = "r8_error_function_name_invalid"
  )
  expect_error(
    new_function("f", untyped, return_type = stop("no type"), rules = 1),
    "no type"
  )
  observed <- function_call(
    name = "f",
    fn = untyped,
    rules = stop("no rules"),
    return_type = stop("no type"),
    description = "",
    typed = "mixed",
    env = globalenv()
  )
  expect_identical(conditionMessage(observed[["return_type"]]), "no type")
  expect_identical(conditionMessage(observed[["rules"]]), "no rules")
})

test_that("the core refuses a call of new_function() before it registers anything", {
  op <- options(r8.namespace = "fn8")
  on.exit(options(op))
  # The declarations are made outside any package's namespace.
  outside <- new.env(parent = globalenv())
  declared <- function(...) do.call(new_function, list(...), envir = outside)
  refuses <- function(code, ...) {
    expect_error(declared(...), class = paste0("r8_error_", code))
  }
  refuses("function_name_invalid", "2a", sum)
  refuses("not_host_function", "f", sum)
  typed <- declare_in("fn8", new_function("g", function(x) x))
  refuses("not_host_function", "f", typed)
  refuses("param_type_invalid", "f", function(x = arg(1)) x)
  refuses("return_type_invalid", "f", function(x) x, return_type = 1)
  refuses("not_rules", "f", function(x) x, rules = 1)
  refuses("declaration_failed", "f", function(n = arg(type_integer(), "a")) n)
  refuses("param_evaluation_failed", "f", function(x = arg(stop("no"))) x)
  refuses("param_name_reserved", "f", function(quote) 1)
  refuses(
    "rust_body_outside_package",
    "f",
    function(x = arg(type_double())) rust()
  )
  # No type is evaluated where a part before the parameters is refused.
  evaluated <- FALSE
  noted <- function() {
    evaluated <<- TRUE
    type_double()
  }
  refuses("function_name_invalid", "2a", function(x = arg(noted())) x)
  expect_false(evaluated)
  # An option without a stated default takes `NULL`: one declaration.
  opt <- declared("opt", function(w = arg(optional(type_vec(type_double())))) w)
  expect_identical(formals(opt), as.pairlist(list(w = NULL)))
  record <- r8_function_record("fn8::opt")
  declared("opt", function(w = arg(optional(type_vec(type_double())), NULL)) w)
  expect_identical(r8_function_record("fn8::opt"), record)
  expect_null(r8_function_ir("fn8::f"))
})

test_that("a declaration refuses what is no typed function", {
  refuses <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  refuses(new_function("2a", function(x) x), "function_name_invalid")
  refuses(new_function("f", sum), "not_host_function")
  # `...` takes no default, which no call reads.
  e <- refuses(new_function("f", function(x, ... = 1) x), "params_dots_typed")
  expect_match(
    conditionMessage(e),
    "write it alone, as in `function(x, ...)`",
    fixed = TRUE
  )
  refuses(
    new_function("f", "x"),
    "not_host_function"
  )
  refuses(
    new_function("f", function(x) x, typed = "all"),
    "typed_invalid"
  )
  refuses(
    new_function("f", function(x) x, return_type = "Self"),
    "return_type_invalid"
  )
  refuses(
    new_function("f", function(n = arg(type_integer(min = 1L), 0L)) n),
    "declaration_failed"
  )
  refuses(
    new_function("f", function(x = arg(type_vec(arg(type_double())))) x),
    "param_type_is_declaration"
  )
  declare_in("fn6", new_struct("Taken", fields = list(a = type_double())))
  refuses(
    declare_in("fn6", new_function("Taken", function(x) x)),
    "declaration_failed"
  )
  declare_in("fn6", generic("shared", params(x)))
  refuses(
    declare_in("fn6", new_function("shared", function(x) x)),
    "declaration_failed"
  )
})

test_that("a typed function prints its parameters and registers its record", {
  clip <- declare_in("fn7", {
    new_function(
      "clip",
      function(x = arg(type_vec(type_double())), lo = arg(type_double(), 0)) x,
      rules = list(order = rule(lo <= 1)),
      return_type = type_vec(type_double()),
      version = 2L
    )
  })
  expect_output(
    print(clip),
    paste(
      "<r8 function fn7::clip v2>",
      "clip(x, lo = 0)",
      "  x   vector of double",
      "  lo  double",
      "  -> vector of double",
      "  rule order: lo <= 1",
      sep = "\n"
    ),
    fixed = TRUE
  )
  ir <- r8_function_ir("fn7::clip")
  expect_identical(ir[["name"]], "clip")
  expect_identical(length(ir[["params"]]), 2L)
  expect_identical(ir[["version"]], 2L)
  # Outside a package, the function carries its record, which a process that
  # has not registered it registers at the first call.
  expect_true(is.raw(attr(clip, "r8_record")))
})

test_that("a typed function's version is an integer from 1", {
  declared <- function(version) {
    declare_in("fn7v", new_function("f", function(x) x, version = version))
  }
  expect_output(print(declared(1L)), "<r8 function fn7v::f v1>", fixed = TRUE)
  expect_error(declared(0L), "`version` must be at least 1", fixed = TRUE)
  expect_error(declared(-1L), "`version` must be at least 1", fixed = TRUE)
  expect_error(declared(1.5), class = "r8_error_value_problems_argument")
  expect_error(
    declared(NA_integer_),
    class = "r8_error_value_problems_argument"
  )
})

test_that("a function that the session lacks prints no type for a parameter", {
  token <- r8_registry_save()
  on.exit(r8_registry_restore(token))
  f <- declare_in("fn7u", new_function("f", function(x, n = 2) x))
  expect_identical(
    capture.output(print(f)),
    c("<r8 function fn7u::f v1>", "f(x, n = 2)", "  x  any", "  n  any")
  )
  r8_registry_restore(token)
  token <- r8_registry_save()
  expect_identical(
    capture.output(print(f)),
    c("<r8 function fn7u::f>", "f(x, n = 2)")
  )
})

test_that("a typed function registers its record in another process", {
  # The other process loads the installed R8.
  skip_if_not(nzchar(Sys.getenv("R8_PACKAGE_TESTS")))
  clip <- declare_in("fn7", {
    new_function("clip", function(x = arg(type_vec(type_double()))) x)
  })
  bytes <- serialize(clip, NULL)
  out <- run_r(
    character(),
    c(
      sprintf(
        "f <- unserialize(as.raw(c(%s)))",
        paste0("0x", as.character(bytes), collapse = ",")
      ),
      "cat(f(c(1, 2)), class(tryCatch(f('a'), error = identity))[1:2], '\\n')"
    )
  )
  expect_identical(
    trimws(out),
    "1 2 r8_error_value_problems_argument r8_argument_error",
    info = paste(out, collapse = "\n")
  )
})


test_that("a generic and a trait method check rules over their parameters", {
  out <- declare_in("fn8", {
    S <- new_struct("S", fields = list(a = type_double()))
    span <- generic(
      "span",
      params(x, lo = arg(type_double()), hi = arg(type_double())),
      rules = list(order = rule(lo <= hi, description = "lo is at most hi."))
    )
    implement(span, S) <- function(x, lo, hi) x$a * (hi - lo)
    Fit <- new_trait(
      "Fit",
      methods = list(
        fit = trait_method(
          params(x, n = arg(type_integer()), most = arg(type_integer())),
          rules = list(rule(n <= most))
        )
      )
    )
    impl(Fit, target = S, methods = list(fit = function(x, n, most) n))
    list(S = S, span = span, fit = Fit@fit)
  })
  s <- out$S(a = 2)
  expect_identical(out$span(s, 1, 3), 4)
  e <- expect_error(
    out$span(s, 3, 1),
    class = "r8_error_value_problems_argument"
  )
  expect_match(conditionMessage(e), "lo is at most hi.", fixed = TRUE)
  expect_identical(out$fit(s, 1L, 2L), 1L)
  expect_error(out$fit(s, 3L, 2L), class = "r8_error_value_problems_argument")
  expect_error(
    declare_in("fn8", {
      generic(
        "bad",
        params(x, lo = arg(type_double()), hi),
        rules = list(rule(lo < hi))
      )
    }),
    class = "r8_error_declaration_failed"
  )
})

test_that("a rule's diagnosis writes each value once, and no empty value", {
  f <- declare_in("fn_diag", {
    new_function(
      "f",
      function(
        a = arg(type_vec(type_double())),
        b = arg(type_vec(type_double()))
      ) {
        1
      },
      rules = list(r1 = rule(length(a) == length(b)))
    )
  })
  e <- expect_error(f(c(1, 2), 1), class = "r8_error_value_problems_argument")
  expect_match(
    conditionMessage(e),
    "  Received: length(a) = 2, length(b) = 1",
    fixed = TRUE
  )
  g <- declare_in("fn_diag", {
    new_function(
      "g",
      function(a = arg(type_factor_open()), b = arg(type_factor_open())) 1,
      rules = list(lv = rule(levels(a) == levels(b)))
    )
  })
  e <- expect_error(
    g(factor("x"), factor("y")),
    class = "r8_error_value_problems_argument"
  )
  expect_false(grepl("= ,", conditionMessage(e), fixed = TRUE))
})


test_that("a return() inside local() or evalq() returns from that call", {
  f <- declare_in("fn_local", {
    new_function(
      "f",
      function(x = arg(type_double())) {
        y <- local({
          return("a")
        })
        z <- evalq(return(2), new.env())
        x + z
      },
      return_type = type_double()
    )
  })
  expect_identical(f(1), 3)
})

test_that("an argument given as NULL is not missing in the body", {
  # A call that omits the argument leaves R's missing flag of the parameter;
  # `NULL` given takes the default, which the call binds.
  g <- declare_in("fn_missing", {
    new_function("g", function(n = arg(type_integer(), 3L)) {
      list(n = n, missing = missing(n))
    })
  })
  expect_identical(g(), list(n = 3L, missing = TRUE))
  expect_identical(g(NULL), list(n = 3L, missing = FALSE))
})

test_that("a call that omits a required argument is refused with the parameter's type and description", {
  f <- declare_in("fn_required", {
    new_function(
      "rows",
      function(
        n = arg(type_integer(min = 0L), description = "The count of rows."),
        side = arg(type_character(values = c("left", "right"))),
        k = arg(type_integer(), 1L)
      ) {
        n
      }
    )
  })
  e <- expect_error(f(side = "left"), class = "r8_error_call_argument_missing")
  expect_identical(
    e[["headline"]],
    "`n` is not given, and `rows()` takes no default for it."
  )
  expect_identical(e[["expected"]], "integer [0, Inf): The count of rows.")
  expect_identical(e[["received"]][["text"]], "none")
  expect_identical(conditionCall(e), quote(f(side = "left")))
  e <- expect_error(f(1L), class = "r8_error_call_argument_missing")
  expect_identical(e[["expected"]], "character {\"left\", \"right\"}")
  # An argument written empty is not given.
  expect_error(f(n = , side = "left"), class = "r8_error_call_argument_missing")
  # The missing argument of a caller is the caller's, which R names.
  g <- function(m) f(m, side = "left")
  expect_error(g(), "argument \"m\" is missing, with no default")
  expect_identical(f(2L, "right"), 2L)
})

test_that("a body of rust() is the whole body, in a package", {
  # Outside a package, no Rust code holds the body.
  expect_error(
    declare_in("fn_rust", {
      new_function("f", function(x = arg(type_double())) rust())
    }),
    class = "r8_error_rust_body_outside_package"
  )
  expect_error(
    declare_in("fn_rust", {
      new_function("g", function(x = arg(type_double())) {
        y <- x + 1
        R8::rust()
      })
    }),
    class = "r8_error_rust_body_partial"
  )
  # A refused declaration leaves no function.
  expect_null(r8_function_ir("fn_rust::f"))
  expect_null(r8_function_ir("fn_rust::g"))
  expect_error(rust(), class = "r8_error_rust_outside_function")
  # A function of another package of the name `rust`, and rust() in quoted code,
  # are R code of the body.
  own <- declare_in("fn_rust", {
    rust <- function(x) x * 2
    list(
      calls = new_function("calls", function(x = arg(type_double())) rust(x)),
      quoted = new_function("quoted", function(x = arg(type_double())) {
        list(x, quote(R8::rust()))
      })
    )
  })
  expect_identical(own$calls(2), 4)
  expect_identical(own$quoted(1)[[2L]], quote(R8::rust()))
  expect_identical(rust_place(function(x) x), "none")
  whole <- list(
    function(x) rust(),
    function(x) {
      R8::rust()
    },
    # The refusal of the entries of `...` may precede it.
    function(x, ...) {
      if (...length() > 0L) {
        .refuse_dots(...)
      }
      rust()
    }
  )
  expect_identical(vapply(whole, rust_place, ""), rep("whole", 3L))
  part <- function(x, ...) {
    stopifnot(is.numeric(x))
    rust()
  }
  expect_identical(rust_place(part), "part")
  expect_error(new_function("f", part), class = "r8_error_rust_body_partial")
})

test_that("a body that dispatches methods is refused where its result is checked", {
  refused <- function(name, fn, ...) {
    args <- list(name, fn, ...)
    e <- expect_error(
      declare_in("fn_generic", do.call(new_function, args)),
      class = "r8_error_function_body_dispatches"
    )
    expect_null(r8_function_ir(paste0("fn_generic::", name)))
    e[["headline"]]
  }
  double <- type_double()
  expect_identical(
    refused("welch", stats::t.test, return_type = host_class("htest")),
    paste0(
      "The body of `fn_generic::welch()` calls UseMethod(), which returns to the function's ",
      "caller, past the check of `return_type`; give a function that calls the generic, ",
      "such as function(x, ...) stats::t.test(x, ...)."
    )
  )
  # A generic of base R, one called in a return() or ahead of the last value, and
  # one that the declared function is itself.
  expect_match(
    refused("avg", mean, return_type = double),
    "such as function(x, ...) mean(x, ...).",
    fixed = TRUE
  )
  early <- function(x, y) {
    if (y) {
      UseMethod("mean")
    }
    0
  }
  expect_match(
    refused("early", early, return_type = double),
    "such as function(x, y) mean(x, y = y).",
    fixed = TRUE
  )
  based <- function(x) base::UseMethod("mean")
  expect_match(
    refused("based", based, return_type = double),
    "such as function(x) mean(x).",
    fixed = TRUE
  )
  own <- function(x) return(UseMethod("own"))
  expect_match(
    refused("own", own, return_type = double),
    "calls the generic.",
    fixed = TRUE
  )
  # An S4 generic runs in its own body alone, with a return type or without.
  s4 <- function(object) standardGeneric("show")
  expect_match(
    refused("shown", s4),
    "function(object) show(object).",
    fixed = TRUE
  )
  based_s4 <- function(object) base::standardGeneric("show")
  expect_match(
    refused("shown", based_s4),
    "function(object) show(object).",
    fixed = TRUE
  )
  # The function to write in its place, a generic whose result is not checked, and
  # a call in a function that the body defines.
  ok <- declare_in("fn_generic", {
    list(
      welch = new_function(
        "welch",
        function(x, ...) stats::t.test(x, ...),
        return_type = host_class("htest")
      ),
      plain = new_function("plain", stats::t.test),
      inner = new_function(
        "inner",
        function(x) {
          average <- function(x) UseMethod("mean")
          average(x)
        },
        return_type = double
      )
    )
  })
  expect_s3_class(ok$welch(c(1, 2, 3, 4), c(2, 3, 4, 9)), "htest")
  expect_s3_class(ok$plain(c(1, 2, 3, 4), c(2, 3, 4, 9)), "htest")
  expect_identical(ok$inner(c(1, 3)), 2)
})

test_that("a method whose body dispatches has its result checked", {
  out <- declare_in("fn_method", {
    Dose <- new_struct("Dose", fields = list(mg = type_double()))
    count <- generic("count_of", params(x), return_type = type_integer())
    implement(count, Dose) <- function(x) UseMethod("anyDuplicated")
    text <- generic("text_of", params(x), return_type = type_character())
    implement(text, Dose) <- function(x) UseMethod("anyDuplicated")
    list(x = Dose(mg = 1), count = count, text = text)
  })
  expect_identical(out$count(out$x), 0L)
  expect_error(out$text(out$x), class = "r8_error_value_problems_result")
})

test_that("r8rust_signature() writes the Rust function of a declaration", {
  level <- declare_in("fn_signature", {
    new_function(
      "level",
      function(
        x = arg(type_vec(type_double())),
        lo = arg(type_double(), 0),
        hi = arg(type_double()),
        na.rm = arg(type_logical(), FALSE),
        data = NULL,
        ...
      ) {
        x
      },
      rules = list(rule(lo <= hi)),
      return_type = type_vec(type_double()),
      description = "Holds a running sum between `lo` and `hi`."
    )
  })
  text <- r8rust_signature(level)
  expect_s3_class(text, "r8_rust_text")
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  expect_identical(
    lines[[1L]],
    "/// Holds a running sum between `lo` and `hi`."
  )
  expect_true("/// - lo <= hi" %in% lines)
  expect_true(
    "/// `data` and `...` are R values, so this body runs in R alone." %in%
      lines
  )
  expect_identical(
    lines[match("#[r8::function]", lines) + 0:9],
    c(
      "#[r8::function]",
      "fn level(",
      "    x: &[f64],",
      "    lo: f64,",
      "    hi: f64,",
      "    #[r8(name = \"na.rm\")] na_rm: bool,",
      "    data: r8::Sexp,",
      "    dots: r8::Dots,",
      ") -> Vec<f64> {",
      "    todo!()"
    )
  )
  expect_output(print(text), "fn level(", fixed = TRUE)
  expect_error(
    r8rust_signature(sum),
    class = "r8_error_not_typed_function"
  )
  ghost <- structure(
    function() NULL,
    r8_function = "nowhere::ghost",
    class = c("r8_function", "function")
  )
  expect_error(
    r8rust_signature(ghost),
    "`nowhere::ghost()` is not registered",
    fixed = TRUE,
    class = "r8_error_function_unregistered"
  )
})

test_that("a parameter names the columns of an earlier parameter of a table", {
  f <- declare_in("fn_columns", {
    new_function(
      "pick",
      function(
        x = arg(type_dyn(Table)),
        columns = arg(
          type_vec(type_character(), unique = TRUE),
          columns_of = "x"
        )
      ) {
        columns
      }
    )
  })
  expect_identical(f(Raven(a = 1, b = 2), c("a", "b")), c("a", "b"))
  # Positions in place of names: the names at those positions, where each is
  # within the table's columns.
  r <- Raven(a = 1, b = 2, c = 3)
  e <- expect_error(f(r, c(1, 3)), class = "r8_error_value_problems_argument")
  expect_match(
    conditionMessage(e),
    'positions 1 and 3 are the columns `a` and `c`: columns = c("a", "c")',
    fixed = TRUE
  )
  e <- expect_error(f(r, 1:5), class = "r8_error_value_problems_argument")
  expect_match(
    conditionMessage(e),
    "the table has 3 columns, and none at position 4",
    fixed = TRUE
  )
  # Distinct strings are tested in place, as a field of the type is.
  e <- expect_error(
    f(Raven(a = 1), c("a", "a")),
    class = "r8_error_value_problems_argument"
  )
  s <- gsub("[[:space:]]", "", r8to_json_schema(f))
  expect_true(grepl('"x-r8":{"columns_of":"x"}', s, fixed = TRUE))
  expect_true(any(grepl("columns of x", format(f), fixed = TRUE)))
  e <- expect_error(
    declare_in("fn_columns", {
      new_function(
        "bad",
        function(
          n = arg(type_double(), columns_of = "x"),
          x = arg(type_dyn(Table))
        ) {
          n
        }
      )
    }),
    class = "r8_declaration_error"
  )
  expect_match(conditionMessage(e), "[param_columns_of", fixed = TRUE)
  expect_error(
    declare_in("fn_columns", {
      new_function(
        "bad2",
        function(
          x = arg(type_dyn(Table)),
          cols = arg(type_character(), columns_of = 1)
        ) {
          x
        }
      )
    }),
    class = "r8_error_param_columns_of_invalid"
  )
})

test_that("a rule counts the rows of a table given to type_dyn(Table)", {
  f <- declare_in("fn_rows", {
    new_function(
      "f",
      function(x = arg(type_dyn(Table)), n = arg(type_integer())) nrow(x),
      return_type = type_integer(),
      rules = list(rule(nrow(x) >= n))
    )
  })
  expect_identical(f(Raven(a = 1:3), 2L), 3L)
  e <- expect_error(f(Raven(a = 1:3), 4L), "nrow(x) >= n", fixed = TRUE)
  expect_match(conditionMessage(e), "3 x 1", fixed = TRUE)
  # A vector's operator is refused at declaration: no table is a vector.
  expect_error(
    declare_in("fn_rows", {
      new_function(
        "g",
        function(x = arg(type_dyn(Table))) x,
        rules = list(rule(n_distinct(x) > 1L))
      )
    }),
    "a value that implements",
    fixed = TRUE,
    class = "r8_declaration_error"
  )
})

test_that("a rule compares the names of two matrix parameters", {
  numbers <- type_matrix(type = type_double())
  f <- declare_in("fn_names", {
    new_function(
      "f",
      function(a = arg(numbers), b = arg(numbers)) TRUE,
      rules = list(
        rows = rule(rownames(a) == rownames(b)),
        columns = rule(is_subsequence(colnames(a), colnames(b)))
      )
    )
  })
  named <- function(rows, columns) {
    matrix(
      as.double(seq_len(length(rows) * length(columns))),
      nrow = length(rows),
      dimnames = list(rows, columns)
    )
  }
  b <- named(c("r1", "r2"), c("c1", "c2", "c3"))
  expect_true(f(b, b))
  expect_true(f(b[, c("c1", "c3")], b))
  e <- expect_error(
    f(b[2:1, ], b),
    "rownames(a) == rownames(b)",
    fixed = TRUE,
    class = "r8_error_value_problems_argument"
  )
  # The message states where the names first differ.
  difference <- '"r2" at position 1, where `b` has "r1"'
  expect_match(conditionMessage(e), difference, fixed = TRUE)
  expect_identical(e$problems$diagnosis[[1L]]$difference, difference)
  expect_error(
    f(b[, c("c3", "c1")], b),
    "is_subsequence(colnames(a), colnames(b))",
    fixed = TRUE
  )
  # A matrix without names has none to compare.
  expect_true(f(unname(b), b))
  g <- declare_in("fn_names", {
    new_function(
      "g",
      function(a = arg(numbers)) TRUE,
      rules = list(named = rule(!is.null(rownames(a))))
    )
  })
  expect_true(g(b))
  expect_error(g(unname(b)), "!is.null(rownames(a))", fixed = TRUE)
})

test_that("a rule reads the column names of a table parameter", {
  f <- declare_in("fn_colnames", {
    new_function(
      "f",
      function(
        x = arg(type_dyn(Table)),
        columns = arg(type_vec(type_character()))
      ) {
        TRUE
      },
      rules = list(rule(is_subsequence(columns, colnames(x))))
    )
  })
  x <- Raven(a = 1, b = 2, c = 3)
  expect_true(f(x, c("a", "c")))
  expect_error(f(x, c("c", "a")), "is_subsequence", fixed = TRUE)
  expect_error(f(x, "d"), "is_subsequence", fixed = TRUE)
})

test_that("a rule reads a data frame given to type_dyn(Tabular) as a table", {
  f <- declare_in("fn_tabular", {
    new_function(
      "f",
      function(x = arg(type_dyn(Tabular)), id = arg(type_character(), "id")) {
        TRUE
      },
      rules = list(
        rule(nrow(x) >= 2L),
        rule(ncol(x) <= 3L),
        rule(id %in% colnames(x))
      )
    )
  })
  x <- data.frame(id = 1:3, dose = c(1, NA, 2))
  # The third table is what `tibble::as_tibble(x)` gives, without the package.
  tables <- list(
    x,
    r8to_raven(x, verbosity = 0),
    structure(x, class = c("tbl_df", "tbl", "data.frame"))
  )
  if (requireNamespace("data.table", quietly = TRUE)) {
    tables <- c(tables, list(data.table::as.data.table(x)))
  }
  for (x in tables) {
    expect_true(f(x))
    expect_true(f(x, "dose"))
    e <- expect_error(
      f(x[1, ]),
      "nrow(x) >= 2L",
      fixed = TRUE,
      class = "r8_error_value_problems_argument"
    )
    expect_match(conditionMessage(e), "dim(x) = 1 x 2", fixed = TRUE)
    expect_error(f(x, "age"), "id %in% colnames(x)", fixed = TRUE)
  }
})

test_that("a rule reads the columns of a table, declared or not", {
  columns <- list(
    SAME = rule(ids == x$id),
    LENGTH = rule(length(x$id) <= 3L),
    SUM = rule(sum(x$n) > 0),
    SUBSET = rule(subset(x$id, c("a", "b", "c", "d"))),
    UNIQUE = rule(n_distinct(x$id) == length(x$id)),
    ARMS = rule(levels(x$arm) == c("u", "v")),
    ARM = rule("u" %in% x$arm)
  )
  ids <- type_vec(type_character())
  arms <- c("u", "v")
  good <- data.frame(id = c("a", "b"), n = c(1, 2), arm = factor(arms))
  bad <- data.frame(
    id = c("a", "e", "e", "a"),
    n = c(0, 0, 0, 0),
    arm = factor(rep("v", 4L), levels = arms)
  )
  # The rules that fail for a table without `n`, and with other values.
  fails <- function(e, code) {
    e <- expect_error(e, class = "r8_value_error")
    e$problems$rule[e$problems$code == code]
  }
  declare_in("fn_columns", {
    Visits <- new_table_type(
      "Visits",
      columns = list(
        id = type_character(),
        n = type_double(),
        arm = type_factor(arms)
      )
    )
    types <- list(Declared = Visits, Open = Raven, Given = type_dyn(Table))
    for (name in names(types)) {
      type <- types[[name]]
      as_table <- if (name == "Declared") {
        function(x) do.call(Visits, as.list(x))
      } else {
        function(x) r8to_raven(x, verbosity = 0)
      }
      make <- new_struct(
        name,
        fields = list(ids = ids, x = type),
        rules = columns
      )
      call <- new_function(
        paste0("f_", name),
        function(ids = arg(ids), x = arg(type)) TRUE,
        rules = columns
      )
      for (f in list(make, call)) {
        expect_no_error(f(ids = c("a", "b"), x = as_table(good)))
        expect_identical(
          fails(f(ids = c("a", "b"), x = as_table(bad)), "rule_violation"),
          c("SAME", "LENGTH", "SUM", "SUBSET", "UNIQUE", "ARM")
        )
        if (name != "Declared") {
          expect_error(
            f(ids = c("a", "b"), x = as_table(good[c("id", "arm")])),
            "`x` has no column `n`",
            fixed = TRUE
          )
        }
      }
    }
    expect_error(
      new_struct(
        "Bad",
        fields = list(x = Visits),
        rules = list(rule(x$no == 1))
      ),
      class = "r8_error_declaration_failed"
    )
  })
  # A data frame given to `type_dyn(Tabular)` is a table of no declared column.
  mean_of <- declare_in("fn_columns", {
    new_function(
      "mean_of",
      function(x = arg(type_dyn(Tabular))) TRUE,
      rules = list(rule(is.null(x$n) || sum(x$n) > 0))
    )
  })
  expect_true(mean_of(good))
  expect_true(mean_of(good["id"]))
  expect_error(mean_of(bad), "sum(x$n) > 0", fixed = TRUE)
})

test_that("a rule compares the column types of two tables", {
  same <- declare_in("fn_types", {
    new_function(
      "same",
      function(x = arg(type_dyn(Tabular)), y = arg(type_dyn(Tabular))) TRUE,
      rules = list(rule(column_types(x) == column_types(y)))
    )
  })
  x <- data.frame(
    a = c(1L, NA, 3L),
    arm = factor(c("u", "v", NA), levels = c("u", "v")),
    at = as.POSIXct("2026-01-01", tz = "America/New_York") + 0:2
  )
  # The third table is what `tibble::as_tibble(x)` gives, without the package.
  tables <- list(
    x,
    r8to_raven(x, verbosity = 0),
    structure(x, class = c("tbl_df", "tbl", "data.frame"))
  )
  # Rows of a table keep its types: without each `NA`, and without a row.
  for (x in tables) {
    expect_true(same(x, x[!is.na(x$a), ]))
    expect_true(same(x, x[!is.na(x$arm), ]))
    expect_true(same(x, x[integer(), ]))
    expect_true(same(x, tables[[2L]]))
  }
  x <- tables[[1L]]
  fewer <- transform(x, arm = droplevels(arm[c(1L, 1L, 1L)]))
  e <- expect_error(same(x, fewer), "column_types(x)", fixed = TRUE)
  expect_match(
    conditionMessage(e),
    paste0(
      'factor {"u", "v"} or NA at column 2, `arm`, where ',
      '`y` has factor {"u"} or NA'
    ),
    fixed = TRUE
  )
  expect_error(same(x, transform(x, a = a / 2)), "column 1, `a`", fixed = TRUE)
  utc <- as.POSIXct(as.numeric(x$at), tz = "UTC")
  expect_error(same(x, transform(x, at = utc)), "`at`", fixed = TRUE)
  expect_error(
    same(x, cbind(x, b = 1)),
    "3 columns, where `y` has 4",
    fixed = TRUE
  )
  # A list has no type of a column.
  nested <- x
  nested$l <- list(1, 2, 3)
  expect_error(same(x, nested), "not a list", fixed = TRUE)
})

test_that("a declared column type is compared with its constraints", {
  Doses <- declare_in("fn_types", {
    new_table_type("Doses", columns = list(dose = type_double(min = 0)))
  })
  same <- declare_in("fn_types", {
    new_function(
      "same_table",
      function(x = arg(type_dyn(Table)), y = arg(type_dyn(Table))) TRUE,
      rules = list(rule(column_types(x) == column_types(y)))
    )
  })
  x <- Doses(dose = c(1, 2, 3))
  expect_true(same(x, x[c(1, 3), ]))
  expect_true(same(x, r8filter(x, rule(dose > 1))))
  # A raven made of a data frame has the types of its vectors.
  y <- r8to_raven(as.data.frame(x), verbosity = 0)
  expect_error(same(x, y), "column 1, `dose`", fixed = TRUE)
})

test_that("a bare name of a column in a columns_of argument raises R8's hint", {
  # Reading a promise's expression is API from R 4.6.
  skip_if(getRversion() < "4.6.0", "R before 4.6")
  f <- declare_in("fn_hint", {
    new_function(
      "pick",
      function(
        x = arg(type_dyn(Table)),
        columns = arg(type_vec(type_character()), columns_of = "x")
      ) {
        columns
      }
    )
  })
  r <- Raven(Species = c("a", "b"), Petal.Width = c(1, 2))
  e <- expect_error(
    f(r, c(Species, Petal.Width)),
    class = "r8_error_index_reads_column"
  )
  expect_match(conditionMessage(e), 'c("Species", "Petal.Width")', fixed = TRUE)
  # A variable of that name is R's value, and a name that is no column R's error.
  Species <- "Petal.Width"
  expect_identical(f(r, c(Species)), "Petal.Width")
  e <- expect_error(f(r, c(nope)))
  expect_false(inherits(e, "r8_error"))
  cols <- "Species"
  expect_identical(f(r, cols), "Species")
  # A bare name that is not ASCII is found among the names by its bytes.
  u <- do.call(Raven, stats::setNames(list(1, 2), c("a", "caf\u00e9")))
  call <- bquote(f(u, c(.(as.name("caf\u00e9")))))
  expect_error(eval(call), class = "r8_error_index_reads_column")
})

test_that("the reader of parameters reads every form of a parameter", {
  # The parameters that the core accepts of the formals of `fn`.
  function_params <- function(fn) {
    call <- function_call("f", fn, list(), NULL, "", "mixed", globalenv())
    unwrap_declared(r8_new_function(call, param_reader()))[["params"]]
  }
  p <- function_params(function(
    x = arg(type_dyn(Table), description = "A table."),
    columns = arg(
      type_vec(type_character(), unique = TRUE),
      description = "The columns.",
      columns_of = "x"
    ),
    k = arg(type_integer(min = 1L, na = TRUE), NA),
    v = arg(type_double(), 0.5),
    w = c(1L, -2L),
    ...,
    n = length(x),
    s = "a"
  ) {
    x
  })
  expect_identical(p$names, c("x", "columns", "k", "v", "w", "...", "n", "s"))
  expect_identical(p$descriptions[1:2], c("A table.", "The columns."))
  expect_identical(p$columns_of[[2L]], "x")
  expect_identical(
    p$texts,
    c("", "", "NA", "0.5", "c(1L, -2L)", "", "length(x)", "\"a\"")
  )
  expect_identical(p$constants[[5L]], list(c(1L, -2L)))
  expect_null(p$constants[[7L]])
  expect_identical(p$formals$n, quote(length(x)))
  expect_s3_class(p$types[[2L]], "r8_field_type")
  expect_null(p$types[[7L]])
  # arg() under another name, `pkg::arg()`, and a partial name are read as R
  # matches them.
  typed <- arg
  q <- function_params(function(
    a = typed(type_integer(min = 0L)),
    b = R8::arg(type_double()),
    c = arg(type_integer(min = 0L))
  ) {
    a
  })
  expect_true(all(vapply(q$types, inherits, NA, "r8_field_type")))
  expect_error(
    function_params(function(
      n = arg(type_integer(), 1L, "The count.")
    ) {
      n
    }),
    class = "r8_error_param_arg_positional"
  )
})

test_that("a function whose declaration another has replaced is refused, before its body runs", {
  ran <- 0L
  scaled <- function(max = 10, default = 1, by = 2, d = "", ...) {
    fn <- eval(bquote(function(x = arg(type_double(max = .(max)), .(default))) {
      ran <<- ran + 1L
      x * .(by)
    }))
    given <- list("scaled", fn, description = d, ...)
    declare_in("fn_again", do.call(new_function, given))
  }
  refused <- function(call) {
    before <- ran
    e <- expect_error(call, class = "r8_error_function_declared_again")
    expect_match(conditionMessage(e), "`fn_again::scaled()`", fixed = TRUE)
    expect_identical(ran, before)
  }
  first <- scaled()
  expect_identical(first(4), 8)
  # The same declaration again, another description, and another body: each
  # object runs its own body.
  again <- scaled()
  described <- scaled(d = "Scales.")
  body <- scaled(by = 3)
  expect_identical(first(4), 8)
  expect_identical(again(4), 8)
  expect_identical(described(4), 8)
  expect_identical(body(4), 12)
  # Another bound, default, rule, and return type.
  others <- list(
    function() scaled(max = 100),
    function() scaled(default = 2),
    function() scaled(rules = list(rule(x > 0))),
    function() scaled(return_type = type_double())
  )
  for (other in others) {
    now <- other()
    refused(first(4))
    expect_identical(now(4), 8)
    scaled()
    refused(now(4))
    expect_identical(first(4), 8)
  }
})

test_that("a function with a return type alone is refused before its body runs", {
  ran <- FALSE
  one <- function(type) {
    declare_in("fn_again", {
      new_function(
        "one",
        function() {
          ran <<- TRUE
          1
        },
        return_type = type
      )
    })
  }
  first <- one(type_double())
  one(type_double(max = 5))
  expect_error(first(), class = "r8_error_function_declared_again")
  expect_false(ran)
})

test_that("a type declared again leaves the functions that name it", {
  held <- declare_in("fn_again", {
    P <- new_struct("P", fields = list(a = type_double()))
    new_function("held", function(p = arg(P)) p$a)
  })
  P <- declare_in("fn_again", {
    new_struct("P", fields = list(a = type_double(), b = type_double()))
  })
  expect_identical(held(P(a = 1, b = 2)), 1)
})

test_that("a table function refuses the calls of a function declared again", {
  doubled <- function(max) {
    declare_in("fn_again", {
      new_function(
        "doubled",
        eval(bquote(
          function(v = arg(type_vec(type_double(max = .(max))))) sum(v) * 2
        )),
        return_type = type_double()
      )
    })
  }
  x <- r8to_raven(data.frame(v = c(1, 2)))
  old <- doubled(10)
  expect_identical(ran_in_r(r8map(x, calc(old(each("v")))))$v, 6)
  now <- doubled(100)
  e <- expect_error(r8map(x, calc(old(each("v")))), class = "r8_error")
  expect_match(
    conditionMessage(e),
    "`fn_again::doubled()` was declared again",
    fixed = TRUE
  )
  expect_identical(ran_in_r(r8map(x, calc(now(each("v")))))$v, 6)
})

test_that("a compiled body is refused under the digest of another declaration", {
  # R8's own functions have compiled bodies, whose call holds the digest.
  old <- select_names
  at <- which(vapply(as.list(body(old)), is.character, NA))
  expect_length(at, 1L)
  expect_identical(body(old)[[at]], attr(old, "r8_digest"))
  body(old)[[at]] <- strrep("0", 64L)
  expect_error(
    old(data.frame(a = 1), "a"),
    class = "r8_error_function_declared_again"
  )
})

test_that("a method of implement() declared again runs, since dispatch finds it", {
  out <- declare_in("fn_again", {
    S <- new_struct("S", fields = list(a = type_double()))
    size <- generic("size", params(x, k = arg(type_double(max = 10), 1)))
    implement(size, S) <- function(x, k) x$a * k
    before <- size(S(a = 2), 3)
    implement(size, S) <- function(x, k) x$a * k + 1
    c(before, size(S(a = 2), 3))
  })
  expect_identical(out, c(6, 7))
})

test_that("r8convert() refuses a wrong permission on each route", {
  S <- declare_in("fn_flags", {
    new_struct("S", fields = list(a = type_double()))
  })
  x <- r8to_raven(data.frame(a = 1))
  for (given in list(list(x, R8::Raven), list(S(a = 1), S))) {
    for (flag in c("reorder_levels", "round_to_microsecond", "convert_zones")) {
      e <- expect_error(
        do.call(r8convert, c(given, setNames(list(NA), flag))),
        class = "r8_argument_error"
      )
      expect_match(
        conditionMessage(e),
        paste0("`", flag, "` must be"),
        fixed = TRUE
      )
    }
  }
})
