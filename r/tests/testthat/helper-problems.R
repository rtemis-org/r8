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
  R8:::r8_value_errors_frame(res[["errors"]], list(hide_values = TRUE))
}
