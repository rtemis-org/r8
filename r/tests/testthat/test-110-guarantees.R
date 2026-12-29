# test-110-guarantees.R
# ::R8::
# 2026- EDG rtemis.org

# The guarantees of a typed function: new_function(ensures = ), what a call keeps
# of its arguments at the entry, and the check of the value at the exit.

# clamp(): `x` between `lo` and `hi`, by the body `fn`.
clamp_with <- function(namespace, fn) {
  formals(fn) <- alist(
    x = arg(type_vec(type_double())),
    lo = arg(type_double()),
    hi = arg(type_double())
  )
  declare_in(namespace, {
    new_function(
      "clamp",
      fn,
      rules = list(order = rule(lo <= hi)),
      ensures = list(
        size = rule(length(.result) == length(x)),
        within = rule(
          all(.result, .x >= lo & .x <= hi),
          description = "each value lies between lo and hi"
        )
      ),
      return_type = type_vec(type_double())
    )
  })
}

test_that("a call checks the guarantees over the function's value", {
  clamp <- clamp_with("gu1", function() pmin(pmax(x, lo), hi))
  expect_identical(clamp(c(-1, 0.5, 3), lo = 0, hi = 1), c(0, 0.5, 1))
  expect_identical(clamp(double(), lo = 0, hi = 1), double())
  # A value of the declared type that violates two guarantees.
  loose <- clamp_with("gu2", function() c(pmax(x, lo), 5))
  e <- expect_error(
    loose(c(-1, 0.5, 3), lo = 0, hi = 1),
    class = "r8_error_value_problems_result"
  )
  text <- conditionMessage(e)
  expect_match(
    text,
    "`clamp()` returned a result that breaks 2 of its guarantees.",
    fixed = TRUE
  )
  expect_match(text, "guarantee `size` [guarantee_violation]", fixed = TRUE)
  expect_match(
    text,
    "Received: length(.result) = 4, length(x) = 3",
    fixed = TRUE
  )
  expect_match(
    text,
    "guarantee `within`: 2 values at `.result[3]`, `.result[4]`",
    fixed = TRUE
  )
  expect_match(text, "each value lies between lo and hi", fixed = TRUE)
  expect_match(text, "Received: 3, 5", fixed = TRUE)
  # The type of the value comes first.
  text_of <- clamp_with("gu3", function() "a")
  e <- expect_error(
    text_of(1, lo = 0, hi = 1),
    class = "r8_error_value_problems_result"
  )
  expect_no_match(conditionMessage(e), "guarantee", fixed = TRUE)
})

test_that("each return() passes the guarantees, with the visibility of the body", {
  half <- declare_in("gu4", {
    new_function(
      "half",
      function(x = arg(type_double()), way = arg(type_character())) {
        if (way == "early") {
          return(x)
        }
        if (way == "hidden") {
          return(invisible(x / 2))
        }
        on.exit(way <- "left")
        y <- x / 2
        y
      },
      ensures = list(below = rule(.result < x)),
      return_type = type_double()
    )
  })
  expect_identical(
    withVisible(half(4, "last")),
    list(value = 2, visible = TRUE)
  )
  expect_identical(
    withVisible(half(4, "hidden")),
    list(value = 2, visible = FALSE)
  )
  expect_error(half(4, "early"), class = "r8_error_value_problems_result")
  expect_error(half(-4, "last"), class = "r8_error_value_problems_result")
  # The names that the closure adds to the frame are hidden from ls().
  names_of <- declare_in("gu4", {
    new_function(
      "names_of",
      function(x = arg(type_double())) ls(),
      ensures = list(rule(length(.result) == 1L)),
      return_type = type_vec(type_character())
    )
  })
  expect_identical(names_of(1), "x")
})

test_that("a guarantee reads the arguments as the call gave them", {
  # The body assigns the parameter, and changes its vector in place.
  clamp <- clamp_with("gu5", function() {
    hi <- 100
    x[[1L]] <- 50
    x
  })
  e <- expect_error(
    clamp(c(0, 1), lo = 0, hi = 1),
    class = "r8_error_value_problems_result"
  )
  expect_match(conditionMessage(e), "Received: 50", fixed = TRUE)
  among <- declare_in("gu5", {
    new_function(
      "among",
      function(x = arg(type_vec(type_double()))) {
        x[[1L]] <- 50
        x
      },
      ensures = list(rule(all(.result, .x %in% x))),
      return_type = type_vec(type_double())
    )
  })
  e <- expect_error(
    among(c(1, 2, 3)),
    class = "r8_error_value_problems_result"
  )
  expect_match(conditionMessage(e), "Received: 50", fixed = TRUE)
  given <- c(50, 2)
  expect_identical(among(given), given)
})

test_that("a guarantee that no value can meet is refused before the body runs", {
  seen <- new.env()
  mean_of <- declare_in("gu6", {
    new_function(
      "mean_of",
      function(x = arg(type_vec(type_double())), n = arg(type_integer())) {
        seen[["ran"]] <- TRUE
        sum(x) / n
      },
      ensures = list(rule(.result >= log(n - 1L))),
      return_type = type_double()
    )
  })
  e <- expect_error(
    mean_of(c(1, 2, 3), 0L),
    class = "r8_error_value_problems_argument"
  )
  expect_match(
    conditionMessage(e),
    "A guarantee of `mean_of()` cannot be evaluated over its arguments.",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "logarithm of a negative number",
    fixed = TRUE
  )
  expect_null(seen[["ran"]])
  expect_identical(mean_of(c(1, 2, 3), 3L), 2)
  expect_true(seen[["ran"]])
})

test_that("a guarantee over a missing value has no answer, and names it", {
  # `most` is NULL where omitted, a default that the function decides; `limit`
  # is NA, the missing value of its type.
  below <- declare_in("gu12", {
    new_function(
      "below",
      function(
        x = arg(type_double()),
        most = arg(
          type_double(),
          NULL,
          description = "The most; none where omitted."
        ),
        limit = arg(type_double(allow_missing = TRUE), NA)
      ) {
        x
      },
      ensures = list(most = rule(.result <= most), rule(.result < limit)),
      return_type = type_double()
    )
  })
  expect_identical(below(1, 2, 3), 1)
  # Every value of the function needs each, so the body does not run.
  e <- expect_error(below(1, 2), class = "r8_error_value_problems_argument")
  expect_match(conditionMessage(e), "since `limit` is missing.", fixed = TRUE)
  expect_match(conditionMessage(e), "[guarantee_error]", fixed = TRUE)
  e <- expect_error(
    below(1, limit = 3),
    class = "r8_error_value_problems_argument"
  )
  expect_match(conditionMessage(e), "since `most` is NULL.", fixed = TRUE)
  # A condition over the arguments alone without an answer refuses too.
  over <- declare_in("gu12", {
    new_function(
      "over",
      function(
        x = arg(type_double()),
        limit = arg(type_double(allow_missing = TRUE))
      ) {
        x
      },
      ensures = list(rule(.result > 0, when = limit > 0)),
      return_type = type_double()
    )
  })
  expect_identical(over(1, 1), 1)
  expect_identical(over(-1, -1), -1)
  e <- expect_error(over(1, NA), class = "r8_error_value_problems_argument")
  expect_match(conditionMessage(e), "since `limit` is missing.", fixed = TRUE)
})

test_that("an element without an answer refuses the value, unless another decides", {
  given <- function(ensures) {
    declare_in("gu13", {
      new_function(
        "given",
        function(
          x = arg(type_vec(type_double(allow_missing = TRUE))),
          lo = arg(type_double(allow_missing = TRUE), 0)
        ) {
          x
        },
        ensures = ensures,
        return_type = type_vec(type_double(allow_missing = TRUE))
      )
    })
  }
  all_of <- given(list(rule(all(.result, .x >= lo))))
  expect_identical(all_of(c(1, 2)), c(1, 2))
  e <- expect_error(
    all_of(c(1, 2), NA),
    class = "r8_error_value_problems_result"
  )
  expect_match(conditionMessage(e), "since `lo` is missing.", fixed = TRUE)
  expect_match(conditionMessage(e), "2 values at", fixed = TRUE)
  expect_identical(all_of(double(), NA), double())
  e <- expect_error(
    all_of(c(1, NA, 3)),
    class = "r8_error_value_problems_result"
  )
  expect_match(conditionMessage(e), "1 value at `.result[2]`", fixed = TRUE)
  expect_match(conditionMessage(e), "since `.x` is missing.", fixed = TRUE)
  # The author states that a missing element is admitted.
  admits <- given(list(rule(all(.result, is.na(.x) | .x >= lo))))
  expect_identical(admits(c(1, NA, 3)), c(1, NA, 3))
  none_over <- given(list(rule(!any(.result, .x > lo))))
  expect_identical(none_over(c(-1, 0)), c(-1, 0))
  expect_error(none_over(-1, NA), class = "r8_error_value_problems_result")
  some <- given(list(rule(any(.result, .x > lo))))
  expect_identical(some(c(NA, 1)), c(NA, 1))
})

test_that("a test of each position of an empty value reads no argument", {
  at <- declare_in("gu14", {
    new_function(
      "at",
      function(x = arg(type_vec(type_double())), n = arg(type_integer())) {
        seq_len(length(x) %/% max(n, 1L))
      },
      ensures = list(rule(in_bounds(.result, length(x) * sqrt(n)))),
      return_type = type_vec(type_position())
    )
  })
  expect_identical(at(double(), -1L), integer())
  expect_identical(at(c(1, 2), 1L), 1:2)
  expect_error(
    at(c(1, 2), -1L),
    "square root of a negative number",
    fixed = TRUE
  )
})

test_that("every return() of the body passes the check, however it is written", {
  # The function `f` of `x`, whose value is below 1, by the body `fn`.
  below <- function(fn, ...) {
    formals(fn) <- alist(x = arg(type_double()))
    declare_in("gu15", {
      new_function(
        "below",
        fn,
        ensures = list(rule(.result < 1)),
        return_type = type_double()
      )
    })
  }
  bodies <- list(
    function() {
      base::return(x)
      0
    },
    function() {
      repeat {
        return(x)
      }
    },
    function() {
      tryCatch(return(x), finally = NULL)
      0
    },
    function() {
      on.exit(return(x))
      0
    },
    function() Recall_free(x)
  )
  environment(bodies[[5L]]) <- list2env(
    list(Recall_free = function(x) x),
    parent = globalenv()
  )
  for (fn in bodies) {
    f <- below(fn)
    expect_identical(f(0.5), 0.5, info = deparse1(body(fn)))
    expect_error(
      f(2),
      class = "r8_error_value_problems_result",
      info = deparse1(body(fn))
    )
  }
  # Tailcall() and Exec() return their call's value from the function, and the
  # check takes that value.
  if (exists("Tailcall", baseenv())) {
    for (fn in list(
      function() eval(quote(Tailcall))(identity, x),
      function() Tailcall(identity, x),
      function() return(Tailcall(identity, x)),
      function() do.call("Tailcall", list(identity, x)),
      function() Exec(quote(identity(x))),
      function() identity(Tailcall(identity, x))
    )) {
      expect_identical(below(fn)(0.5), 0.5, info = deparse1(body(fn)))
      expect_error(
        below(fn)(2),
        class = "r8_error_value_problems_result",
        info = deparse1(body(fn))
      )
    }
  }
})

test_that("a use of return() that no check sees is refused at the declaration", {
  refused <- function(fn) {
    e <- expect_error(
      declare_in(
        "gu16",
        new_function("f", fn, return_type = type_double())
      ),
      class = "r8_error_function_return_unchecked"
    )
    conditionMessage(e)
  }
  expect_match(
    refused(function(x = arg(type_double())) do.call(return, list(x))),
    "The body of `gu16::f()`",
    fixed = TRUE
  )
  refused(function(x = arg(type_double())) do.call("return", list(x)))
  refused(function(x = arg(type_double())) {
    r <- return
    r(x)
  })
  refused(function(x = arg(type_double())) {
    r <- base::return
    r(x)
  })
  refused(function(x = arg(type_double())) (return)(x))
  expect_match(
    refused(function(x = arg(type_double()), y = return(-1)) {
      y
      x
    }),
    "`y`",
    fixed = TRUE
  )
})

test_that("a return() in an expression that another function takes stays its own", {
  `%do%` <- function(x, body) {
    f <- as.function(c(alist(i = ), substitute(body)), parent.frame())
    vapply(x, f, 1)
  }
  each <- declare_in("gu17", {
    new_function(
      "each",
      function(x = arg(type_vec(type_double()))) {
        a <- with(list(b = 1), return(b))
        y <- x %do%
          {
            return(i * a)
          }
        g <- function(return = 0) return
        list(return = g())$return + y
      },
      ensures = list(rule(length(.result) == length(x))),
      return_type = type_vec(type_double())
    )
  })
  expect_identical(each(c(1, 2, 3)), c(1, 2, 3))
})

test_that("a function whose name is declared again says so", {
  half <- function(...) {
    given <- list("half", function(x = arg(type_double())) x / 2, ...)
    declare_in("gu18", do.call(new_function, given))
  }
  below <- list(rule(.result <= x))
  double <- type_double()
  with <- half(ensures = below, return_type = double)
  without <- half(return_type = double)
  expect_identical(without(4), 2)
  e <- expect_error(with(4), class = "r8_error_function_declared_again")
  expect_match(conditionMessage(e), "`gu18::half()`", fixed = TRUE)
  again <- half(ensures = below, return_type = double)
  expect_identical(again(4), 2)
  expect_error(without(4), class = "r8_error_function_declared_again")
  untyped <- half()
  again <- half(ensures = below, return_type = double)
  expect_error(untyped(4), class = "r8_error_function_declared_again")
  # The closure that receives checked arguments, which a table function calls.
  expect_error(
    attr(without, "r8_prechecked")(4),
    class = "r8_error_function_declared_again"
  )
  expect_identical(attr(again, "r8_prechecked")(4), 2)
})

test_that("a call inside a call keeps its own arguments", {
  # Each level's guarantee reads the `n` of its own call.
  down <- declare_in("gu7", {
    new_function(
      "down",
      function(n = arg(type_integer()), stop_at = arg(type_integer())) {
        if (n > stop_at) {
          down(n - 1L, stop_at)
        }
        n
      },
      ensures = list(rule(.result == n)),
      return_type = type_integer()
    )
  })
  environment(down)[["down"]] <- down
  expect_identical(down(5L, 1L), 5L)
  # The body cannot give another call's record.
  forged <- declare_in("gu7", {
    new_function(
      "forged",
      function(n = arg(type_integer())) {
        .r8_kept <- NULL
        n
      },
      ensures = list(rule(.result == n)),
      return_type = type_integer()
    )
  })
  expect_error(forged(1L), class = "r8_error_internal")
  # Nor a pointer of other code, and nor that of another function.
  info <- unclass(getLoadedDLLs()[["base"]])[["info"]]
  expect_identical(typeof(info), "externalptr")
  taken <- new.env()
  given <- function(name, taken) {
    declare_in("gu7", {
      new_function(
        name,
        function(n = arg(type_integer()), kept = NULL) {
          taken[["kept"]] <- .r8_kept
          if (!is.null(kept)) {
            .r8_kept <- kept
          }
          n
        },
        ensures = list(rule(.result == n)),
        return_type = type_integer()
      )
    })
  }
  one <- given("one", taken)
  other <- given("other", taken)
  if (FALSE) {
    expect_error(one(1L, info), class = "r8_error_internal")
  }
  expect_identical(other(1L), 1L)
  of_other <- taken[["kept"]]
  expect_error(
    one(1L, of_other),
    class = "r8_error_internal"
  )
  # An error of an inner call that the outer catches leaves the outer its own.
  sums <- declare_in("gu7", {
    new_function(
      "sums",
      function(x = arg(type_vec(type_integer())), fails = arg(type_logical())) {
        if (length(x) > 1L) {
          tryCatch(sums(x[-1L], TRUE), error = function(e) NULL)
        }
        if (fails) {
          stop("inner")
        }
        x * 2L
      },
      ensures = list(
        rule(length(.result) == length(x)),
        rule(sum(.result) == 2L * sum(x))
      ),
      return_type = type_vec(type_integer())
    )
  })
  environment(sums)[["sums"]] <- sums
  expect_identical(sums(1:3, FALSE), c(2L, 4L, 6L))
})

test_that("the closure that receives checked arguments checks the guarantees", {
  clamp <- clamp_with("gu8", function() pmax(x, lo))
  prechecked <- attr(clamp, "r8_prechecked")
  expect_identical(prechecked(c(-1, 1), 0, 1), c(0, 1))
  expect_error(
    prechecked(c(-1, 3), 0, 1),
    class = "r8_error_value_problems_result"
  )
})

test_that("a guarantee reads the columns and the rows of a table", {
  keep <- declare_in("gu9", {
    Cells <- new_table_type(
      "Cells",
      columns = list(
        id = type_integer(),
        group = type_character()
      )
    )
    new_function(
      "keep",
      function(x = arg(Cells), at = arg(type_vec(type_integer()))) {
        Cells(id = at, group = rep("a", length(at)))
      },
      ensures = list(
        no_new_row = rule(nrow(.result) <= nrow(x)),
        ids_of_x = rule(all(.result$id, .x %in% x$id))
      ),
      return_type = Cells
    )
  })
  Cells <- environment(keep)[["Cells"]]
  x <- Cells(id = 1:3, group = c("a", "b", "c"))
  expect_identical(nrow(keep(x, c(1L, 3L))), 2L)
  e <- expect_error(
    keep(x, c(1L, 4L, 2L, 5L)),
    class = "r8_error_value_problems_result"
  )
  text <- conditionMessage(e)
  expect_match(text, "nrow(x) = 3", fixed = TRUE)
  expect_match(
    text,
    "guarantee `ids_of_x`: 2 values at rows 2, 4",
    fixed = TRUE
  )
  expect_match(text, "Received: 4, 5", fixed = TRUE)
})

test_that("the declaration checks the guarantees, and the function prints them", {
  declared <- function(...) {
    given <- list("f", function(x = arg(type_double())) x, ...)
    declare_in("gu10", do.call(new_function, given))
  }
  refused <- function(text, ...) {
    e <- expect_error(declared(...), class = "r8_error_declaration_failed")
    expect_match(conditionMessage(e), text, fixed = TRUE)
  }
  refused(
    "`f` has `ensures` and no `return_type`",
    ensures = list(rule(.result > x))
  )
  refused(
    "does not read `.result`",
    ensures = list(rule(x > 0)),
    return_type = type_double()
  )
  expect_error(
    declared(ensures = rule(.result > x), return_type = type_double()),
    class = "r8_error_not_rules"
  )
  expect_error(
    declared(ensures = list(1), return_type = type_double()),
    "ensures[[1]]",
    fixed = TRUE
  )
  expect_output(
    print(declared(
      ensures = list(same = rule(.result == x)),
      return_type = type_double()
    )),
    "  ensures same: .result == x",
    fixed = TRUE
  )
  # An empty list is a function without guarantees.
  expect_identical(
    body(declared(ensures = list(), return_type = type_double())),
    body(declared(return_type = type_double()))
  )
})

test_that("a generic and a trait's method take no guarantees", {
  refused <- function(expr) {
    expect_error(expr, class = "r8_error_call_arguments_unmatched")
  }
  refused(generic(
    "size_of",
    params(x),
    return_type = type_integer(),
    ensures = list(rule(.result >= 0L))
  ))
  refused(trait_method(
    params(x),
    return_type = type_integer(),
    ensures = list(rule(.result >= 0L))
  ))
})

test_that("a guarantee reads the stored form of each kind of argument", {
  day <- as.Date("2026-01-10")
  same <- declare_in("gu19", {
    new_function(
      "same",
      function(
        n = arg(type_integer()),
        day = arg(type_vec(type_date())),
        at = arg(type_vec(type_posixct(zone = "UTC"))),
        arm = arg(type_factor(c("a", "b"))),
        bytes = arg(type_raw()),
        m = arg(type_matrix(type = type_double())),
        ...,
        last
      ) {
        if (missing(last)) length(list(...)) else -1L
      },
      ensures = list(
        rule(.result < n),
        rule(.result < length(day)),
        rule(.result < length(at)),
        rule(.result < length(levels(arm))),
        rule(.result < length(bytes)),
        rule(.result < length(colnames(m)))
      ),
      return_type = type_integer()
    )
  })
  call <- function(...) {
    converted(same(
      n = 3,
      day = rep(day, 3L),
      at = rep(as.POSIXct(day, tz = "UTC"), 3L),
      arm = factor(c("a", "b"), c("a", "b")),
      bytes = as.raw(1:3),
      m = matrix(0, 1L, 2L, dimnames = list(NULL, c("p", "q"))),
      ...
    ))
  }
  expect_identical(call(), 0L)
  expect_identical(call(1), 1L)
  e <- expect_error(call(1, 2), class = "r8_error_value_problems_result")
  expect_match(conditionMessage(e), "breaks 2 of its guarantees", fixed = TRUE)
})

test_that("compiled code that writes an argument in place leaves the kept value", {
  skip_if_not(nzchar(Sys.getenv("R8_PACKAGE_TESTS")))
  out <- run_r(
    install_test_packages(),
    c(
      "library(R8)",
      "set_first <- r8pkgAbi:::set_first",
      "options(r8.namespace = 'gu20')",
      "Cells <- new_table_type('Cells', columns = list(id = type_character()))",
      "text <- type_vec(type_character())",
      "among <- new_function('among', function(x = arg(text)) set_first(x, 'z'),",
      "  ensures = list(rule(all(.result, .x %in% x))), return_type = text)",
      "column <- new_function('column', function(x = arg(Cells)) set_first(.subset2(x, 'id'), 'z'),",
      "  ensures = list(rule(all(.result, .x %in% x$id))), return_type = text)",
      "of <- function(e) if (inherits(e, 'error')) class(e)[1] else e",
      "x <- paste0('a', 1:2)",
      "cat('vector', of(tryCatch(among(x), error = identity)), x[1], '\\n')",
      "x <- Cells(id = paste0('a', 1:2))",
      "cat('column', of(tryCatch(column(x), error = identity)), x$id[1], '\\n')"
    )
  )
  info <- paste(out, collapse = "\n")
  # The code wrote the argument itself: `x` holds "z" after each call.
  expect_true(
    "vector r8_error_value_problems_result z " %in% out,
    info = info
  )
  expect_true(
    "column r8_error_value_problems_result z " %in% out,
    info = info
  )
})

test_that("the entry leaves an argument for the body to change in place", {
  n <- 4e6
  first <- declare_in("gu21", {
    new_function(
      "first",
      function(x = arg(type_vec(type_double()))) {
        x[[1L]] <- 1
        x[[1L]]
      },
      ensures = list(rule(.result <= length(x))),
      return_type = type_double()
    )
  })
  first(1)
  # The most cells of 8 bytes that the call holds: its argument alone.
  before <- gc(reset = TRUE)[["Vcells", "used"]]
  first(numeric(n))
  expect_lt(gc()[["Vcells", "max used"]] - before, 1.5 * n)
})

test_that("copies above half the memory limit are stated, which verbosity 0 silences", {
  ids_of <- declare_in("gu22", {
    new_function(
      "ids_of",
      function(
        x = arg(type_vec(type_integer())),
        verbosity = arg(type_integer(min = 0L, whole_doubles = TRUE), 1L)
      ) {
        x[1L]
      },
      ensures = list(
        of_x = rule(all(.result, .x %in% x)),
        size = rule(length(.result) <= length(x))
      ),
      return_type = type_vec(type_integer())
    )
  })
  x <- c(3L, 1L, 2L, 4L)
  with_opts(list(r8.memory_limit = 32), expect_silent(ids_of(x)))
  with_opts(list(r8.memory_limit = 20), {
    m <- expect_message(ids_of(x), class = "r8_cost")
    expect_s3_class(m, "r8_info_memory_share")
    expect_identical(m[["function_name"]], "gu22::ids_of")
    expect_match(
      conditionMessage(m),
      "`ids_of()` allocates about 16 B, 80% of the 20 B",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(m),
      "16 B for the copy of `x` that the guarantee `of_x` reads.",
      fixed = TRUE
    )
    expect_silent(ids_of(x, verbosity = 0L))
  })
  # A copy above the whole limit is stated and made.
  with_opts(list(r8.memory_limit = 8), {
    expect_message(ids_of(x), "200% of the 8 B", fixed = TRUE)
  })
})

test_that("a message of a guarantee withholds a sensitive field's values and those of the option", {
  capped <- declare_in("gu23", {
    Patient <- new_struct(
      "Patient",
      fields = list(
        cap = field(type_double(), sensitive = TRUE),
        doses = field(type_vec(type_double()), sensitive = TRUE),
        n = type_double()
      )
    )
    capped <- new_function(
      "capped",
      function(p = arg(Patient), add = arg(type_double())) {
        r8expose(p, "doses") + add
      },
      ensures = list(
        below = rule(all(.result, .x <= p$cap)),
        among = rule(all(.result, .x %in% p$doses)),
        room = rule(length(.result) < p$cap - 730),
        count = rule(length(.result) < p$n)
      ),
      return_type = type_vec(type_double())
    )
    list(Patient, capped)
  })
  p <- capped[[1L]](cap = 731.25, doses = c(640.5, 655.5), n = 1)
  said <- function(add) {
    conditionMessage(expect_error(
      capped[[2L]](p, add),
      class = "r8_error_value_problems_result"
    ))
  }
  text <- said(100)
  # The field withholds its own values, those computed of them included; the
  # function's value, whose type declares none, is shown.
  expect_match(text, "p$cap - 730 = <sensitive>", fixed = TRUE)
  expect_match(text, "p$n = 1", fixed = TRUE)
  expect_match(text, "Received: 740.5, 755.5", fixed = TRUE)
  for (value in c("731.25", "640.5", "655.5", "= 1.25")) {
    expect_no_match(text, value, fixed = TRUE)
  }
  with_opts(list(r8.show_values = FALSE), {
    text <- said(100)
    expect_match(text, "guarantee `count`", fixed = TRUE)
    # The number of the value's elements alone.
    expect_match(text, "Received: length(.result) = 2", fixed = TRUE)
    expect_no_match(text, "[0-9][.][0-9]")
    expect_no_match(text, "p$n = ", fixed = TRUE)
  })
})

test_that("a function with guarantees checks them in another process", {
  # The other process loads the installed R8.
  skip_if_not(nzchar(Sys.getenv("R8_PACKAGE_TESTS")))
  body <- function() pmax(x, lo)
  # serialize() writes the environment of a function, here the tests' own.
  environment(body) <- globalenv()
  clamp <- clamp_with("gu11", body)
  bytes <- serialize(clamp, NULL)
  out <- run_r(
    character(),
    c(
      sprintf(
        "f <- unserialize(as.raw(c(%s)))",
        paste0("0x", as.character(bytes), collapse = ",")
      ),
      "cat(f(c(-1, 1), 0, 1), class(tryCatch(f(3, 0, 1), error = identity))[1], '\\n')"
    )
  )
  expect_identical(
    trimws(out),
    "0 1 r8_error_value_problems_result",
    info = paste(out, collapse = "\n")
  )
})
