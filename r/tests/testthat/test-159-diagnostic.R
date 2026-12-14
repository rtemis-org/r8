# test-159-diagnostic.R
# ::R8::
# 2026- EDG rtemis.org

# The record of an R8 error as a value of `R8::Diagnostic`, which holds the
# members of the core's JSON form of the record, and the plain fields of the
# condition that it is built from.

test_that("a condition carries the record's kind, severity, detail, and function", {
  e <- tryCatch(r8check(1), error = identity)
  expect_identical(e[["kind"]], "argument")
  expect_identical(e[["severity"]], "error")
  expect_identical(e[["function_name"]], "R8::check")
  expect_null(e[["detail"]])
  e <- tryCatch(r8to_raven(1), error = identity)
  expect_identical(e[["kind"]], "dispatch")
  S <- declare_in(
    "diag1",
    new_struct("S", fields = list(w = type_vec(type_double(min = 0))))
  )
  e <- tryCatch(S(w = c(1, -2)), error = identity)
  expect_match(e[["detail"]], "[below_min]", fixed = TRUE)
})

test_that("r8diagnostic() gives the record as a value of R8::Diagnostic", {
  e <- tryCatch(Raven(iris), error = identity)
  d <- r8diagnostic(e)
  expect_identical(value_type(d), "R8::Diagnostic")
  expect_identical(d$code, "raven_one_table")
  expect_identical(d$function_name, "R8::Raven")
  expect_identical(d$received$kind, "table")
  expect_identical(d$received$rows, 150)
  expect_identical(nrow(d$problems), 0L)
  # The call of a suggestion is R's line, which R's parser reads.
  s <- d$suggestions[[1L]]
  expect_identical(s$call, "r8to_raven(x)")
  expect_identical(str2lang(s$call), quote(r8to_raven(x)))
  expect_identical(s$gloss, "converts a data frame or a table")
})

test_that("a suggestion in words has no call", {
  e <- tryCatch(
    r8to_raven(
      data.frame(a = 1:2, row.names = c("x", "y")),
      rownames_to = "id",
      drop_rownames = TRUE
    ),
    error = identity
  )
  s <- r8diagnostic(e)$suggestions[[1L]]
  expect_identical(s$call, NA_character_)
  expect_match(s$gloss, "keeps the row names", fixed = TRUE)
  expect_match(r8to_json(r8diagnostic(e)), "\"call\":null", fixed = TRUE)
})

test_that("a value's problems are rows of host-neutral columns", {
  S <- declare_in(
    "diag2",
    new_struct("S", fields = list(w = type_vec(type_double(min = 0))))
  )
  e <- tryCatch(S(w = c(1, -2, -3)), error = identity)
  p <- r8diagnostic(e)$problems
  expect_identical(p$code, c("below_min", "below_min"))
  # The path is a JSON Pointer, and the sentence is the neutral syntax's.
  expect_identical(p$path, c("/w/1", "/w/2"))
  expect_identical(p$message[[1L]], "`/w/1` must be at least 0; found -2.")
  # The condition keeps R's sentence and its path in R.
  expect_identical(e$problems$where, c("w[2]", "w[3]"))
})

test_that("the core reads the JSON of the value back to the same message", {
  S <- declare_in(
    "diag3",
    new_struct("S", fields = list(n = type_integer()))
  )
  conditions <- list(
    tryCatch(r8to_raven(1), error = identity),
    tryCatch(Raven(iris), error = identity),
    tryCatch(S(n = "a"), error = identity),
    tryCatch(format(r8text("a"), html_style = "classes"), error = identity),
    tryCatch(
      r8rename(Raven(w = 1, g = 2), c("w", "g"), c("weight", "")),
      error = identity
    )
  )
  for (e in conditions) {
    json <- r8to_json(r8diagnostic(e))
    again <- tryCatch(.raise(json), error = identity)
    expect_identical(conditionMessage(again), conditionMessage(e))
    expect_identical(again[["code"]], e[["code"]])
  }
})

test_that("a position counts from 1 in R and from 0 in JSON, and a size is any whole number", {
  e <- tryCatch(
    r8rename(Raven(w = 1, g = 2), c("w", "g"), c("weight", "")),
    error = identity
  )
  expect_identical(e$received$at, 2L)
  d <- r8diagnostic(e)
  expect_identical(d$received$at, 2L)
  expect_match(r8to_json(d), "\"at\":1", fixed = TRUE)
  # A count past R's integers, as of a long vector, is a valid size.
  r <- type_diagnostic_received(kind = "other", length = 3e9)
  expect_identical(r$length, 3e9)
})

test_that("r8diagnostic() takes the condition of an R8 error", {
  expect_error(
    r8diagnostic(simpleError("x")),
    class = "r8_error_not_r8_condition"
  )
})

test_that("an optional semi-structured value is absent where it is null", {
  S <- declare_in(
    "diag4",
    new_struct("S", fields = list(j = type_option(type_semi_structured())))
  )
  expect_null(S()$j)
  expect_null(S(j = NULL)$j)
  expect_identical(S(j = list(a = 1))$j, list(a = 1))
  expect_match(r8to_json(S()), "\"j\":null", fixed = TRUE)
})
