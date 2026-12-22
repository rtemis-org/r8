# test-821-keyword-parameters.R
# ::R8::
# 2026- EDG rtemis.org

# Keyword-only parameters of the functions of table files.
# `test-180-keyword-parameters.R` checks every export of R8.
# spec: R8/class-system#keyword-only-parameters

test_that("a type given by position to r8read_table() is refused with its name", {
  e <- expect_error(
    r8read_table("labs.csv", Raven),
    class = "r8_error_call_arguments_unmatched"
  )
  expect_match(
    conditionMessage(e),
    "write type = Raven: the parameters after `file` take their arguments by name",
    fixed = TRUE
  )
})
