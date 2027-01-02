# test-196-omit-missing.R
# ::R8::
# 2027- EDG rtemis.org

# The rows of a table without a missing value, `r8omit_missing()`, and the table whose
# columns hold none, `r8require_nonmissing()`: the message, the refusal, and the types of
# the result. The conformance corpus has the cases that every host shares.

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

visits <- function() {
  Raven(
    id = c("a", NA, "c", "d"),
    crp = c(4.2, NaN, NA, 18.5),
    age = c(41L, 63L, 58L, NA)
  )
}

test_that("r8omit_missing() keeps the rows that have a value in the columns", {
  x <- visits()
  m <- expect_message(
    y <- r8omit_missing(x, "crp"),
    class = "r8_info_rows_omitted"
  )
  expect_match(
    conditionMessage(m),
    "`r8omit_missing()` left out 1 of 4 rows: `crp` is missing in it.",
    fixed = TRUE
  )
  # A `NaN` is a number, and stays.
  expect_identical(as.vector(y$id), c("a", NA, "d"))
  expect_true(is.nan(y$crp[[2L]]))
  expect_identical(
    r8columns(y)$type,
    c("character or NA", "double", "integer or NA")
  )
  expect_identical(dim(x), c(4L, 3L))
  m <- expect_message(y <- r8omit_missing(x), class = "r8_info_rows_omitted")
  expect_match(
    conditionMessage(m),
    "left out 3 of 4 rows: `id` is missing in 1 of them, `crp` in 1, and `age` in 1.",
    fixed = TRUE
  )
  expect_identical(as.vector(y$id), "a")
  expect_identical(r8columns(y)$type, c("character", "double", "integer"))
  # A table without a missing value keeps its rows, without a message.
  expect_no_message(z <- r8omit_missing(y))
  expect_true(r8equal(z, y))
  expect_no_condition(r8omit_missing(x, verbosity = 0L))
  refuses(r8omit_missing(x, "cpr"), "unknown_column")
  # The type of the result refuses a later missing value.
  refuses(y$crp[[1L]] <- NA_real_, "value_problems")
})

test_that("r8omit_missing() reads the missing cell of each kind of column", {
  cells <- list(
    c(TRUE, NA, FALSE),
    c(1L, NA, 3L),
    c(1.5, NA, 3),
    c("a", NA, "NA"),
    factor(c("a", NA, "b")),
    as.Date(c("2026-01-01", NA, "2026-01-03")),
    as.POSIXct(c(0, NA, 60), origin = "1970-01-01", tz = "UTC")
  )
  for (v in cells) {
    x <- Raven(v = v, n = 1:3)
    y <- r8omit_missing(x, "v", verbosity = 0L)
    expect_identical(as.vector(y$n), c(1L, 3L))
    expect_identical(as.vector(y$v), as.vector(v[-2L]))
    refuses(r8require_nonmissing(x, "v"), "cells_missing")
    expect_true(r8equal(r8require_nonmissing(y, "v"), y))
  }
  # Every row may be left out.
  none <- r8omit_missing(Raven(v = c(NA_real_, NA_real_)), verbosity = 0L)
  expect_identical(dim(none), c(0L, 1L))
  expect_identical(r8columns(none)$type, "double")
})

test_that("r8require_nonmissing() refuses a missing value and states the columns' types", {
  x <- visits()
  e <- refuses(r8require_nonmissing(x, "crp"), "cells_missing")
  expect_match(
    conditionMessage(e),
    "`crp` must have a value in every row, not a missing one in row 3.",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "leave this row out with `r8omit_missing(x, columns = \"crp\")`",
    fixed = TRUE
  )
  e <- refuses(r8require_nonmissing(x), "cells_missing")
  expect_match(
    conditionMessage(e),
    "`id`, `crp`, and `age` must have a value in every row, not missing ones.",
    fixed = TRUE
  )
  refuses(r8require_nonmissing(x, "cpr"), "unknown_column")
  y <- expect_no_condition(r8require_nonmissing(x["crp"][1:2, ], "crp"))
  expect_identical(r8columns(y)$type, "double")
  refuses(y$crp[[1L]] <- NA_real_, "value_problems")
})

test_that("a declared type, the units, and the marks stay", {
  Visits <- declare_in("omit1", {
    new_table_type(
      "Visits",
      columns = list(
        crp = type_double(allow_missing = TRUE),
        score = column(type_double(allow_missing = TRUE), unique = TRUE)
      ),
      open = TRUE
    )
  })
  x <- Visits(crp = c(4.2, NA, 18.5), score = c(1, 2, 3), age = c(41, 63, NA))
  y <- r8omit_missing(x, verbosity = 0L)
  expect_s3_class(y, class(x)[[1L]])
  # The type declares `crp` and `score`; `age` takes the type without the missing value.
  expect_identical(
    r8columns(y)$type,
    c("double or NA", "double or NA", "double")
  )
  expect_identical(r8columns(y)$unique, c(FALSE, TRUE, FALSE))
  raven <- r8set(
    visits(),
    unit = c(crp = "mg/L"),
    unique = c(id = TRUE),
    sensitive = c(crp = TRUE)
  )
  before <- r8columns(raven)
  after <- r8columns(r8omit_missing(raven, verbosity = 0L))
  for (fact in c("unit", "unique", "sensitive")) {
    expect_identical(after[[fact]], before[[fact]])
  }
})

test_that("the dry run of r8omit_missing() gives the rows and the types of the call", {
  x <- visits()
  d <- expect_no_condition(r8dry_run(r8omit_missing(x, "crp")))
  y <- r8omit_missing(x, "crp", verbosity = 0L)
  expect_identical(d$rows_after, nrow(y))
  expect_identical(d$columns$type_to, r8columns(y)$type)
  refuses(r8dry_run(r8omit_missing(x, "cpr")), "unknown_column")
})
