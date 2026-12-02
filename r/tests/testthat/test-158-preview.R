# test-158-preview.R
# ::R8::
# 2026- EDG rtemis.org

# What a call of a table function would change, before it runs: r8preview() and
# the type R8::Changes.
# spec: R8/io#a-preview-of-changes

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# The columns of a preview as a data frame.
changed <- function(p) {
  as.data.frame(p$columns)
}

test_that("r8preview() gives the changes of a rename, a cleaning, a selection, and a drop", {
  cols <- list(c(40, 52), c("f", "m"), c(120, 135))
  names(cols) <- c("Age (years)", "sex", "sbp")
  r <- do.call(Raven, cols)
  p <- r8preview(r8clean_names(r))
  expect_s3_class(p, "R8::Changes")
  expect_identical(p$call, "r8clean_names(r)")
  expect_identical(c(p$rows, p$rows_after), c(2L, 2L))
  ch <- changed(p)
  expect_identical(ch$to, c("age_years", "sex", "sbp"))
  expect_identical(ch$change, c("renamed", "kept", "kept"))
  expect_identical(ch$type_to, ch$type)
  expect_identical(
    changed(r8preview(r8rename(r, "sex", "gender")))$change,
    c("kept", "renamed", "kept")
  )
  expect_identical(
    changed(r8preview(r8select(r, "sbp")))$change,
    c("dropped", "dropped", "kept")
  )
  d <- changed(r8preview(r8drop(r, "sex")))
  expect_identical(d$change, c("kept", "dropped", "kept"))
  expect_identical(d$type_to[[2L]], NA_character_)
  # The table is as it was.
  expect_identical(names(r), c("Age (years)", "sex", "sbp"))
})

test_that("r8preview() of r8set() gives the columns added, replaced, and retyped", {
  r <- Raven(sex = c("f", "m"), sbp = c(120, 135))
  p <- r8preview(r8set(
    r,
    list(high = calc(sbp > 130), sbp = calc(sbp > 1), w = c(1L, 2L))
  ))
  ch <- changed(p)
  expect_identical(ch$column, c("sex", "sbp", NA, NA))
  expect_identical(ch$to, c("sex", "sbp", "high", "w"))
  expect_identical(ch$change, c("kept", "retyped", "added", "added"))
  expect_identical(ch$type_to[3:4], c("optional logical", "optional integer"))
  expect_identical(p$rows_after, 2L)
  same <- changed(r8preview(r8set(r, list(sbp = calc(sbp / 10)))))
  expect_identical(same$change, c("kept", "replaced"))
  # A declared column keeps its type.
  P <- declare_in("prev1", {
    new_table_type(
      "P",
      columns = list(w = column(type_double(min = 0))),
      open = TRUE
    )
  })
  q <- changed(r8preview(r8set(P(w = c(1, 2)), list(w = c(3, 4)))))
  expect_identical(q$change, "replaced")
  # The checks of the call run: an expression that does not fit the table.
  refuses(
    r8preview(r8set(r, list(z = calc(nope + 1)))),
    "expression_problems"
  )
})

test_that("r8preview() of a summary, a map, and a filter leaves the rows it cannot know", {
  r <- Raven(
    sex = c("f", "m", "f"),
    sbp = c(120, 135, 128),
    age = c(40, 52, 61)
  )
  s <- r8preview(r8summarize(
    r,
    list(n = calc(n()), m = calc(mean(sbp))),
    by = "sex"
  ))
  expect_null(s$rows_after)
  ch <- changed(s)
  expect_identical(ch$to, c("sex", NA, NA, "n", "m"))
  expect_identical(ch$change, c("kept", "dropped", "dropped", "added", "added"))
  expect_identical(
    ch$type_to[4:5],
    c("optional integer", "optional double [-Inf, Inf] or NaN")
  )
  expect_identical(
    r8preview(r8summarize(r, list(n = calc(n()))))$rows_after,
    1L
  )
  refuses(
    r8preview(r8summarize(r, list(sex = calc(n())), by = "sex")),
    "column_exists"
  )
  m <- changed(r8preview(r8map(
    r,
    calc(mean(col())),
    columns = c("sbp", "age"),
    by = "sex"
  )))
  expect_identical(m$change, c("kept", "replaced", "replaced"))
  f <- r8preview(r8filter(r, rule(sbp > 125)))
  expect_null(f$rows_after)
  expect_identical(changed(f)$change, c("kept", "kept", "kept"))
  refuses(r8preview(r8filter(r, rule(nope > 1))), "expression_problems")
})

test_that("r8preview() takes a call of a table function", {
  r <- Raven(a = 1)
  refuses(r8preview(mean(1)), "preview_call")
  refuses(r8preview(r), "preview_call")
  refuses(r8preview(r8rename(list(a = 1), "a", "b")), "not_r8_table")
  # An argument that is a table function's call runs; the outer call is previewed.
  p <- r8preview(r8rename(r8set(r, list(b = 2)), "b", "c"))
  expect_identical(changed(p)$change, c("kept", "renamed"))
})
