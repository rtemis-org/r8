# test-158-dry-run.R
# ::R8::
# 2026- EDG rtemis.org

# What a call of a table function would change, before it runs: r8dry_run() and
# the type R8::Changes. The dry run of r8join() is in test-181-join.R.
# spec: R8/io#a-dry-run-of-a-call

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# The columns of a dry run as a data frame.
changed <- function(p) {
  as.data.frame(p$columns)
}

test_that("r8dry_run() gives the changes of a rename, a cleaning, a selection, and a drop", {
  cols <- list(c(40, 52), c("f", "m"), c(120, 135))
  names(cols) <- c("Age (years)", "sex", "sbp")
  r <- do.call(Raven, cols)
  p <- r8dry_run(r8clean_names(r))
  expect_s3_class(p, "R8::Changes")
  expect_identical(p$call, "r8clean_names(r)")
  expect_identical(c(p$rows, p$rows_after), c(2L, 2L))
  ch <- changed(p)
  expect_identical(ch$to, c("age_years", "sex", "sbp"))
  expect_identical(ch$change, c("renamed", "kept", "kept"))
  expect_identical(ch$type_to, ch$type)
  expect_identical(
    changed(r8dry_run(r8rename(r, "sex", "gender")))$change,
    c("kept", "renamed", "kept")
  )
  expect_identical(
    changed(r8dry_run(r8select(r, "sbp")))$change,
    c("dropped", "dropped", "kept")
  )
  d <- changed(r8dry_run(r8drop(r, "sex")))
  expect_identical(d$change, c("kept", "dropped", "kept"))
  expect_identical(d$type_to[[2L]], NA_character_)
  # The table is as it was.
  expect_identical(names(r), c("Age (years)", "sex", "sbp"))
})

test_that("the dry runs of r8rename() and r8clean_names() refuse as their calls do, and name the column each comes from", {
  expect_identical(attr(r8rename, "r8_body"), "rust")
  expect_identical(attr(r8clean_names, "r8_body"), "rust")
  r <- Raven(a = 1, b = 2)
  refuses(r8dry_run(r8rename(r, "z", "y")), "unknown_column")
  refuses(r8dry_run(r8rename(r, "a", "b")), "column_exists")
  refuses(
    r8dry_run(r8clean_names(r, style = "kebab")),
    "value_problems_argument"
  )
  refuses(r8dry_run(r8clean_names(r, like = list(a = 1))), "not_r8_table")
  cols <- list(1, 2)
  names(cols) <- c("Age (years)", "% fat")
  m <- do.call(Raven, cols)
  first <- r8clean_names(m, keep_names = TRUE)
  ch <- changed(r8dry_run(r8clean_names(m, keep_names = TRUE)))
  expect_identical(ch$column, c("Age (years)", "% fat"))
  expect_identical(ch$to, c("age_years", "percent_fat"))
  # A second version of the data takes the names of the first by their
  # source names.
  v2 <- Raven(`% fat` = 3, `Age (years)` = 4)
  ch <- changed(r8dry_run(r8clean_names(v2, like = first)))
  expect_identical(ch$to, c("percent_fat", "age_years"))
  expect_identical(ch$change, c("renamed", "renamed"))
  # A table whose names are clean gives itself.
  expect_identical(r8clean_names(r), r)
  expect_identical(
    changed(r8dry_run(r8clean_names(r)))$change,
    c("kept", "kept")
  )
})

test_that("r8dry_run() of r8set() gives the columns added, replaced, and retyped", {
  r <- Raven(sex = c("f", "m"), sbp = c(120, 135))
  p <- r8dry_run(r8set(
    r,
    list(
      high = calc(sbp > 130),
      sbp = calc(sbp > 1, type = type_logical()),
      w = c(1L, 2L)
    )
  ))
  ch <- changed(p)
  expect_identical(ch$table, c("x", "x", NA, NA))
  expect_identical(ch$column, c("sex", "sbp", NA, NA))
  expect_identical(ch$to, c("sex", "sbp", "high", "w"))
  expect_identical(ch$change, c("kept", "retyped", "added", "added"))
  expect_identical(ch$type_to[3:4], c("optional logical", "optional integer"))
  expect_identical(p$rows_after, 2L)
  same <- changed(r8dry_run(r8set(r, list(sbp = calc(sbp / 10)))))
  expect_identical(same$change, c("kept", "replaced"))
  # A declared column keeps its type.
  P <- declare_in("prev1", {
    new_table_type(
      "P",
      columns = list(w = column(type_double(min = 0))),
      open = TRUE
    )
  })
  q <- changed(r8dry_run(r8set(P(w = c(1, 2)), list(w = c(3, 4)))))
  expect_identical(q$change, "replaced")
  # The checks of the call run: an expression that does not fit the table.
  refuses(
    r8dry_run(r8set(r, list(z = calc(nope + 1)))),
    "expression_problems"
  )
  # The vectors are checked as the call checks them: the length, a declared
  # column's type, and the rules that read them.
  refuses(r8dry_run(r8set(r, list(w = 1:3))), "value_problems")
  refuses(
    r8dry_run(r8set(P(w = c(1, 2)), list(w = c(-1, 2)))),
    "value_problems"
  )
  bp <- r8to_raven(
    Raven(sbp = c(120, 135), dbp = c(80, 85)),
    rules = list(rule(dbp < sbp))
  )
  refuses(r8dry_run(r8set(bp, list(dbp = c(130, 140)))), "value_problems")
  # A rule that reads a computed column is checked by the call alone, which
  # evaluates the column.
  both <- r8dry_run(r8set(bp, list(dbp = c(130, 140), sbp = calc(sbp + 100))))
  expect_identical(changed(both)$change, c("replaced", "replaced"))
  expect_identical(bp$dbp, c(80, 85))
})

test_that("r8dry_run() of a summary and a map leaves the rows it cannot know, and that of a filter counts them", {
  r <- Raven(
    sex = c("f", "m", "f"),
    sbp = c(120, 135, 128),
    age = c(40, 52, 61)
  )
  s <- r8dry_run(r8summarize(
    r,
    list(n = calc(n()), m = calc(mean(sbp))),
    by = "sex"
  ))
  expect_identical(s$rows_after, NA_integer_)
  ch <- changed(s)
  expect_identical(ch$to, c("sex", NA, NA, "n", "m"))
  expect_identical(ch$change, c("kept", "dropped", "dropped", "added", "added"))
  expect_identical(
    ch$type_to[4:5],
    c("optional integer", "optional double [-Inf, Inf] or NaN")
  )
  expect_identical(
    r8dry_run(r8summarize(r, list(n = calc(n()))))$rows_after,
    1L
  )
  refuses(
    r8dry_run(r8summarize(r, list(sex = calc(n())), by = "sex")),
    "entry_problems"
  )
  m <- changed(r8dry_run(r8map(
    r,
    calc(mean(each("sbp", "age"))),
    by = "sex"
  )))
  expect_identical(m$change, c("kept", "replaced", "replaced"))
  # The dry run of a filter evaluates its rule, as the call does, and gathers
  # no row.
  f <- r8dry_run(r8filter(r, rule(sbp > 125)))
  expect_identical(f$rows_after, 2L)
  expect_identical(f$rows_after, nrow(r8filter(r, rule(sbp > 125))))
  expect_identical(changed(f)$change, c("kept", "kept", "kept"))
  refuses(r8dry_run(r8filter(r, rule(nope > 1))), "expression_problems")
  refuses(
    r8dry_run(r8filter(r, rule(log(sbp - 130) > 0))),
    "expression_no_value"
  )
  expect_identical(
    r8dry_run(r8filter(r, rule(sbp > 200)))$rows_after,
    0L
  )
})

test_that("r8dry_run() takes a call of a table function", {
  r <- Raven(a = 1)
  e <- refuses(r8dry_run(mean(1)), "dry_run_call")
  expect_match(conditionMessage(e), "r8unpivot(), or r8pivot()", fixed = TRUE)
  refuses(r8dry_run(r), "dry_run_call")
  refuses(r8dry_run(r8rename(list(a = 1), "a", "b")), "not_r8_table")
  # An argument that is a table function's call runs; the outer call is dry run.
  p <- r8dry_run(r8rename(r8set(r, list(b = 2)), "b", "c"))
  expect_identical(changed(p)$change, c("kept", "renamed"))
})

test_that("r8dry_run() runs the call's companion in place of its function, and the function in an argument", {
  r <- Raven(a = 1, b = 2, c = 3)
  # A call of `R8::name` runs as a call of `name`.
  expect_identical(
    changed(r8dry_run(R8::r8select(r, "b")))$change,
    c("dropped", "kept", "dropped")
  )
  # The generic's own call in an argument runs; the outer call is dry run.
  p <- r8dry_run(r8select(r8select(r, c("a", "b")), "b"))
  expect_identical(p$rows, 1L)
  expect_identical(changed(p)$change, c("dropped", "kept"))
  # The generic checks the arguments as its call does.
  refuses(r8dry_run(r8drop(r, "z")), "unknown_column")
  # A map over a list changes no table.
  op <- options(r8.namespace = "dryrun")
  on.exit(options(op))
  half <- new_function(
    "half",
    function(v = arg(type_double())) v / 2,
    return_type = type_double()
  )
  refuses(r8dry_run(r8map(list(1, 2), half)), "not_r8_table")
  # A method without the companion refuses the call.
  refuses(method_companion(function(x) x, "dry_run"), "dry_run_call")
  # The functions run as they do outside a dry run.
  expect_identical(names(r8select(r, "a")), "a")
  expect_identical(r8map(list(1, 2), half), c(0.5, 1))
})
