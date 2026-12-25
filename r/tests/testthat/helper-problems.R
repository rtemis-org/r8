# helper-problems.R
# ::R8::
# 2026- EDG rtemis.org

# The problems that a call of the binding returned in `res[["errors"]]`, of
# class `r8_value_errors`, as the data frame of a condition's `problems`: one
# row for each problem, with its `code`, `path`, and `rule`; `NULL` where `res`
# holds none.
problems_of <- function(res) {
  if (is.null(res[["errors"]])) {
    return(NULL)
  }
  R8:::r8_value_errors_frame(res[["errors"]], list())
}

# The condition `e` of a refused declaration holds a problem of the code and at
# the path that `at` states, such as "default_null at /fields/0/default", in its
# field `problems`.
expect_problem_at <- function(e, at) {
  p <- e[["problems"]]
  expect_true(
    at %in% paste(p[["code"]], "at", p[["path"]]),
    info = paste(c(at, conditionMessage(e)), collapse = "\n")
  )
}
