# test-179-computed-nan.R
# ::R8::
# 2026- EDG rtemis.org

# A `NaN` that a computation over a table gives keeps its value in a column
# whose type admits it, and R's missing value stays missing: an operation of a
# missing operand is missing, and of a `NaN` operand, or without a real value
# such as `Inf - Inf`, is `NaN`; an aggregate without `na.rm` is missing where
# a cell is missing, and `NaN` where none is and one is `NaN`.

# The kind of each cell: "NA", "NaN", or "value".
kinds <- function(x) {
  ifelse(is.nan(x), "NaN", ifelse(is.na(x), "NA", "value"))
}

nan_table <- function() {
  r8to_raven(data.frame(
    g = c("a", "a", "b", "b", "c", "c"),
    x = c(NaN, 1, NA, NaN, 2, 3),
    y = c(1, Inf, NaN, 3, Inf, 4)
  ))
}

test_that("a computed column keeps NaN apart from the missing value", {
  t <- nan_table()
  x <- t$x
  y <- t$y
  r <- computed_nan(r8set(
    t,
    list(
      plus = calc(x + 1),
      nested = calc((x + 1) * 2),
      three = calc(x + 1 + 0),
      inf = calc(y - y),
      prod = calc(x * y),
      neg = calc(-x),
      root = calc(sqrt(abs(x))),
      pow = calc(x^3),
      chosen = calc(if (y > 2) x else 0)
    )
  ))
  expect_identical(kinds(r$plus), kinds(x + 1))
  expect_identical(r$plus[c(2L, 5L, 6L)], c(2, 3, 4))
  expect_identical(kinds(r$nested), kinds((x + 1) * 2))
  expect_identical(kinds(r$three), kinds(x + 1))
  expect_identical(
    kinds(r$inf),
    c("value", "NaN", "NaN", "value", "NaN", "value")
  )
  expect_identical(
    kinds(r$prod),
    c("NaN", "value", "NA", "NaN", "value", "value")
  )
  expect_identical(kinds(r$neg), kinds(x))
  expect_identical(kinds(r$root), kinds(x))
  expect_identical(kinds(r$pow), kinds(x))
  expect_identical(
    kinds(r$chosen),
    c("value", "value", "NA", "NaN", "value", "value")
  )
})

test_that("a missing operand beside a NaN gives the missing value, in either order", {
  t <- nan_table()
  r <- r8set(t, list(xy = calc(x + y), yx = calc(y + x), m = calc(max(y))))
  # Row 3: `x` is missing and `y` is NaN.
  expect_identical(kinds(r$xy)[[3L]], "NA")
  expect_identical(kinds(r$yx)[[3L]], "NA")
  # Row 1: `x` is NaN and `y` a number.
  expect_identical(kinds(r$xy)[[1L]], "NaN")
  # An aggregate over every row: `y` has a NaN and no missing cell.
  expect_identical(kinds(r$m), rep("NaN", 6L))
})

test_that("a column whose type admits no missing value refuses a computed NaN", {
  t <- nan_table()
  e <- expect_error(
    r8set(t, list(z = calc(y - y, type = type_double()))),
    class = "r8_error_expression_no_value"
  )
  # Row 3, whose `y` is NaN, has no calculation that gives NaN.
  expect_match(
    conditionMessage(e),
    "`z` must have a value in every row, and it is NaN in 2 of 6 rows, first in row 2",
    fixed = TRUE
  )
  r <- computed_nan(r8set(
    t,
    list(
      z = calc(
        y - y,
        type = type_double(allow_missing = TRUE)
      )
    )
  ))
  expect_identical(
    kinds(r$z),
    c("value", "NaN", "NaN", "value", "NaN", "value")
  )
})

test_that("an aggregate is missing where a cell is, and NaN where a cell is NaN", {
  t <- nan_table()
  s <- r8summarize(
    t,
    calcs(
      sum = sum(x),
      mean = mean(x),
      min = min(x),
      max = max(x),
      sd = sd(x),
      var = var(x),
      median = median(x),
      q = quantile(x, 0.5),
      first = first(x),
      last = last(x)
    ),
    by = "g"
  )
  # Group a: NaN and 1; group b: NA and NaN; group c: 2 and 3.
  for (k in c("sum", "mean", "min", "max", "sd", "var", "median", "q")) {
    expect_identical(kinds(s[[k]]), c("NaN", "NA", "value"), info = k)
  }
  expect_identical(kinds(s$first), c("NaN", "NA", "value"))
  expect_identical(kinds(s$last), c("value", "NaN", "value"))
  expect_identical(s$sum[[3L]], 5)
  # With na.rm, both are left out.
  r <- r8summarize(
    t,
    calcs(
      sum = sum(x, na.rm = TRUE),
      mean = mean(x, na.rm = TRUE),
      max = max(x, na.rm = TRUE),
      median = median(x, na.rm = TRUE),
      first = first(x, na.rm = TRUE)
    ),
    by = "g"
  )
  expect_identical(r$sum, c(1, 0, 5))
  expect_identical(kinds(r$mean), c("value", "NA", "value"))
  expect_identical(kinds(r$max), c("value", "NA", "value"))
  expect_identical(kinds(r$median), c("value", "NA", "value"))
  expect_identical(r$first, c(1, NA, 2))
})

test_that("an aggregate of a whole column, and of an expression, keeps NaN", {
  t <- nan_table()
  # A column that the host holds as an array: one kernel over its rows.
  s <- r8summarize(t, calcs(sum = sum(y), mean = mean(y), max = max(y)))
  expect_identical(kinds(c(s$sum, s$mean, s$max)), rep("NaN", 3L))
  # An expression: the aggregate reads its blocks.
  e <- r8summarize(t, calcs(sum = sum(y * 1), max = max(y * 1)), by = "g")
  expect_identical(kinds(e$sum), c("value", "NaN", "value"))
  expect_identical(kinds(e$max), c("value", "NaN", "value"))
  # Inf and -Inf sum to NaN, as in R.
  inf <- r8to_raven(data.frame(v = c(Inf, -Inf)))
  s <- computed_nan(r8summarize(inf, calcs(s = sum(v))))
  expect_identical(kinds(s$s), "NaN")
  # A group of integers with a missing cell is missing.
  ints <- r8to_raven(data.frame(g = c(1L, 1L, 2L), v = c(1L, NA, 2L)))
  expect_identical(
    kinds(r8summarize(ints, calcs(s = sum(v), m = mean(v)), by = "g")$m),
    c("NA", "value")
  )
})

test_that("a typed function that gives NaN gives NaN to the table", {
  op <- options(r8.namespace = "nans")
  on.exit(options(op))
  t <- nan_table()
  undefined <- new_function(
    "undefined",
    function(
      v = arg(type_vec(type_double(allow_missing = TRUE)))
    ) {
      if (anyNA(v[!is.nan(v)])) NA_real_ else NaN
    },
    return_type = type_double(allow_missing = TRUE)
  )
  s <- ran_in_r(r8summarize(t, calcs(u = undefined(x)), by = "g"))
  expect_identical(kinds(s$u), c("NaN", "NA", "NaN"))
})

test_that("a long column keeps NaN on every path of its rows", {
  # Rows enough for R's vectors as the buffers of the result, and for several
  # ranges of rows on threads.
  n <- 3e5
  x <- rep(c(1, NaN, NA, 2), length.out = n)
  t <- r8to_raven(data.frame(x = x))
  for (threads in c(1L, 2L)) {
    r <- r8set(
      t,
      list(a = calc(x + 1), b = calc(x * 2 + 1)),
      n_threads = threads
    )
    expect_identical(kinds(r$a), kinds(x + 1))
    expect_identical(kinds(r$b), kinds(x * 2 + 1))
    s <- r8summarize(t, calcs(s = sum(x)), n_threads = threads)
    expect_identical(kinds(s$s), "NA")
  }
  y <- rep(c(1, NaN, 2), length.out = n)
  s <- r8summarize(
    r8to_raven(data.frame(y = y)),
    calcs(s = sum(y), m = mean(y))
  )
  expect_identical(kinds(c(s$s, s$m)), c("NaN", "NaN"))
})

scenario(
  "F36",
  "a computation of a table that gives NaN keeps it apart from a missing value",
  situation = "An analyst computes the log-odds of each row from two rates, one of which is `Inf` in some rows, and the mean of each group; some rows have a missing rate.",
  risk = "`Inf - Inf` and the mean of a group with such a row are written as missing cells, so the count of missing cells mixes undefined results with missing data, and a check of missing data passes rows whose result is undefined.",
  result = "A cell whose operand is missing is missing, and a cell whose computation has no real value, or whose operand is `NaN`, is `NaN`, as in base R; an aggregate is missing where a cell is missing and `NaN` where none is and one is `NaN`; a column type that admits no `NaN` refuses it.",
  code = {
    t <- r8to_raven(data.frame(
      g = c("a", "a", "b", "b"),
      p = c(Inf, 1, NA, 2),
      q = c(Inf, 2, 1, 1)
    ))
    r <- computed_nan(r8set(t, list(d = calc(p - q))))
    expect_identical(kinds(r$d), c("NaN", "value", "NA", "value"))
    s <- r8summarize(r, calcs(m = mean(d)), by = "g")
    expect_identical(kinds(s$m), c("NaN", "NA"))
  }
)
