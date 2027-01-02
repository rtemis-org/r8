# test-180-keyword-parameters.R
# ::R8::
# 2026- EDG rtemis.org

# Keyword-only parameters: each function of R8 with optional parameters takes
# an empty `...` after its required ones, and a generic whose params() declare
# "*" takes its arguments by the same rule. An argument that matches no
# parameter is refused before the function evaluates any argument, with the
# parameter to use.

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# The exports of `pkg` whose formals take an optional parameter before `...`,
# or a required parameter after it, other than the `value` of a replacement
# function.
positional_options <- function(pkg) {
  ns <- asNamespace(pkg)
  bad <- character()
  for (n in getNamespaceExports(pkg)) {
    f <- get(n, envir = ns)
    if (!is.function(f) || is.primitive(f) || inherits(f, "r8_type")) {
      next
    }
    fm <- formals(f)
    nm <- names(fm)
    if (is.null(nm)) {
      next
    }
    optional <- vapply(
      fm,
      function(v) !(is.symbol(v) && !nzchar(as.character(v))),
      NA
    )
    optional[nm == "..."] <- FALSE
    at <- match("...", nm)
    before <- if (is.na(at)) seq_along(nm) else seq_len(at - 1L)
    after <- setdiff(seq_along(nm), c(before, at))
    after <- after[!(endsWith(n, "<-") & nm[after] == "value")]
    if (any(optional[before]) || !all(optional[after])) {
      bad <- c(bad, n)
    }
  }
  sort(bad)
}

# The exports of R8 whose `...` holds the entries of the call; in every other
# export, `...` is empty and ends the positional parameters.
ENTRIES <- c(
  ".fail",
  ".refuse_dots",
  "calcs",
  "each",
  "implement<-",
  "params",
  "r8call_to_json",
  "r8method",
  "r8next_impl",
  "r8text",
  "r8theme",
  "Raven"
)

test_that("every export of R8 takes its optional parameters after an empty `...`", {
  # `values` of r8set(), the new values by position, is omitted from a call that
  # states units and descriptions alone. A call of r8set_levels() without
  # `levels` is refused with the levels of the column, in the call to write.
  # r8nan_to_missing() without `columns` takes every column of doubles, and
  # r8omit_missing() and r8require_nonmissing() every column.
  expect_identical(
    positional_options("R8"),
    c(
      "r8nan_to_missing",
      "r8omit_missing",
      "r8require_nonmissing",
      "r8set",
      "r8set_levels"
    )
  )
  expect_identical(names(formals(r8set))[1:3], c("x", "values", "..."))
  expect_true(all(ENTRIES %in% getNamespaceExports("R8")))
})

test_that("each export of R8 refuses an extra argument, a prefix, and an unknown name before it evaluates any argument", {
  checked <- 0L
  for (n in getNamespaceExports("R8")) {
    f <- getExportedValue("R8", n)
    if (!is.function(f)) {
      next
    }
    nm <- names(formals(f))
    at <- match("...", nm)
    if (is.na(at) || n %in% ENTRIES) {
      next
    }
    keyword <- nm[-seq_len(at)]
    positional <- nm[seq_len(at - 1L)]
    # Each positional argument would stop the call if it were evaluated.
    given <- rep(list(quote(stop("evaluated"))), length(positional))
    unmatched <- function(extra) {
      cl <- as.call(c(list(as.name(n)), given, extra))
      e <- tryCatch(eval(cl), error = identity)
      expect_true(
        inherits(e, "r8_error_call_arguments_unmatched"),
        info = paste(n, conditionMessage(e))
      )
      conditionMessage(e)
    }
    m <- unmatched(list(1L))
    # The refusal suggests a keyword parameter where the function has one;
    # `format_line(x, ...)` has none.
    if (length(keyword) > 0L) {
      expect_match(m, "write ", fixed = TRUE, info = n)
    }
    m <- unmatched(list(not_a_parameter = 1L))
    expect_match(
      m,
      "`not_a_parameter` is not a parameter of",
      fixed = TRUE,
      info = n
    )
    # A prefix of a keyword parameter that R would not bind to a positional
    # one.
    for (k in keyword[nchar(keyword) > 1L]) {
      p <- substr(k, 1L, nchar(k) - 1L)
      if (!p %in% nm && !any(startsWith(positional, p))) {
        m <- unmatched(stats::setNames(list(1L), p))
        if (sum(startsWith(keyword, p)) == 1L) {
          expect_match(
            m,
            paste0("write `", k, " = 1L`"),
            fixed = TRUE,
            info = n
          )
        }
        break
      }
    }
    if ("verbosity" %in% keyword) {
      m <- unmatched(list(verb = 0L))
      expect_match(m, "write `verbosity = 0L`", fixed = TRUE, info = n)
    }
    checked <- checked + 1L
  }
  expect_gt(checked, 50L)
})

test_that("each typed export of R8 refuses a call that omits its first required argument", {
  # A generic whose parameters have no type dispatches without a check, and
  # R raises its own error for its missing argument.
  unchecked <- "r8partial_cmp"
  checked <- 0L
  for (n in setdiff(getNamespaceExports("R8"), unchecked)) {
    f <- getExportedValue("R8", n)
    if (!inherits(f, c("r8_function", "r8_generic"))) {
      next
    }
    fm <- formals(f)
    required <- names(fm)[vapply(
      fm,
      function(v) is.symbol(v) && !nzchar(as.character(v)),
      NA
    )]
    required <- setdiff(required, "...")
    if (length(required) == 0L) {
      next
    }
    e <- tryCatch(eval(call(n)), error = identity)
    expect_true(
      inherits(e, "r8_error_call_argument_missing"),
      info = paste(n, conditionMessage(e))
    )
    expect_match(
      e[["headline"]],
      paste0("`", required[[1L]], "` is not given"),
      fixed = TRUE,
      info = n
    )
    checked <- checked + 1L
  }
  expect_gt(checked, 10L)
})

test_that("an argument after the positional parameters is refused, with its name", {
  r <- Raven(ward = c("ICU", "ICU", "CCU"), sbp = c(142, 150, 128))
  v <- list(sbp = c(1, 2, 3))
  e <- refuses(r8set(r, v, "ward"), "call_arguments_unmatched")
  expect_match(
    conditionMessage(e),
    "write `by = \"ward\"`: the parameters after `values` take their arguments by name",
    fixed = TRUE
  )
  e <- refuses(r8set(r, v, n = 2L), "call_arguments_unmatched")
  expect_match(
    conditionMessage(e),
    "`n` is not a parameter of `r8set()`.",
    fixed = TRUE
  )
  expect_match(conditionMessage(e), "write `n_threads = 2L`", fixed = TRUE)
  e <- refuses(r8set(r, v, verb = 0L), "call_arguments_unmatched")
  expect_match(conditionMessage(e), "write `verbosity = 0L`", fixed = TRUE)
  e <- refuses(type_double(0, 1), "call_arguments_unmatched")
  expect_match(conditionMessage(e), "write `min = 0`", fixed = TRUE)
  expect_match(conditionMessage(e), "write `max = 1`", fixed = TRUE)
  refuses(new_struct("P", list(x = type_double())), "call_arguments_unmatched")
  refuses(r8check(r, type_table(open = TRUE)), "call_arguments_unmatched")
  expect_s3_class(type_double(min = 0, max = 1), "r8_field_type")
})

test_that("a refusal comes before the function evaluates any argument", {
  r <- Raven(ward = c("ICU", "CCU"), sbp = c(142, 128))
  refuses(
    r8set(r, stop("evaluated"), stop("evaluated")),
    "call_arguments_unmatched"
  )
})

test_that("a generic whose params() declare \"*\" takes its keyword parameters by their full names", {
  out <- declare_in("kw1", {
    Sq <- new_struct("Sq", fields = list(side = type_double()))
    area <- generic("area", params(x, "*", digits = arg(type_integer(), 2L)))
    implement(area, Sq) <- function(x, digits) round(x$side^2, digits)
    list(Sq = Sq, area = area)
  })
  area <- out[["area"]]
  s <- out[["Sq"]](side = 1.234)
  expect_identical(names(formals(area)), c("x", "...", "digits"))
  expect_identical(area(s), round(1.234^2, 2L))
  expect_identical(area(s, digits = 1L), round(1.234^2, 1L))
  e <- refuses(area(s, 1L), "call_arguments_unmatched")
  expect_match(conditionMessage(e), "write `digits = 1L`", fixed = TRUE)
  e <- refuses(area(s, dig = 1L), "call_arguments_unmatched")
  expect_match(conditionMessage(e), "write `digits = 1L`", fixed = TRUE)
  refuses(area(s, stop("evaluated")), "call_arguments_unmatched")
  # Its methods take its parameters without `...`.
  expect_error(
    declare_in("kw1", {
      Sq2 <- new_struct("Sq2", fields = list(side = type_double()))
      implement(area, Sq2) <- function(x, ..., digits) x$side
    }),
    class = "r8_error_method_formals"
  )
})

test_that("params() takes \"*\" once, after the parameters by position", {
  refuses(params(x, "*", "*", n = 1), "params_boundary_twice")
  refuses(params(x, "*", "...", n = 1), "params_boundary_both")
  refuses(params(x, n = 1, "*"), "params_boundary_last")
  refuses(params("*", x), "params_first_not_name")
  p <- params(x, k, "*", n = arg(type_integer(), 1L))
  expect_identical(p[["names"]], c("x", "k", "...", "n"))
  expect_identical(p[["positional"]], 2L)
  expect_true(p[["closed"]])
  expect_true("  *" %in% utils::capture.output(print(p)))
  q <- params(x, "...", n = arg(type_integer(), 1L))
  expect_identical(q[["positional"]], 1L)
  expect_false(q[["closed"]])
})

test_that("a trait method of an S3 generic declares \"...\" in place of \"*\"", {
  refuses(
    declare_in(
      "kw2",
      new_trait(
        "Summ",
        methods = list(
          summary = trait_method(params(
            object,
            "*",
            digits = arg(type_integer(), 2L)
          ))
        )
      )
    ),
    "s3_method_boundary"
  )
})

test_that("a typed function whose body refuses the entries of `...` takes its later parameters by name alone", {
  op <- options(r8.namespace = "keywords")
  on.exit(options(op))
  f <- new_function(
    "f",
    function(x = arg(type_double()), ..., n = arg(type_integer(), 1L)) {
      if (...length() > 0L) {
        .refuse_dots(...)
      }
      x + n
    }
  )
  e <- refuses(f(stop("evaluated"), 2L), "call_arguments_unmatched")
  expect_match(conditionMessage(e), "write `n = 2L`", fixed = TRUE)
  expect_identical(f(1, n = 2L), 3)
  ir <- r8_function_ir(attr(f, "r8_function"))
  expect_identical(
    vapply(ir[["params"]], function(p) p[["name"]], ""),
    c("x", "n")
  )
  expect_equal(ir[["positional"]], 1L)
  # A body that reads the entries of `...` takes them.
  g <- new_function(
    "g",
    function(x = arg(type_double()), ..., n = arg(type_integer(), 1L)) {
      x + ...length()
    }
  )
  expect_identical(g(1, 2, 3), 3)
  expect_identical(
    r8_function_ir(attr(g, "r8_function"))[["params"]][[3L]],
    "..."
  )
})
