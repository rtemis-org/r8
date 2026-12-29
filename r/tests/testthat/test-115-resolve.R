# test-115-resolve.R
# ::R8::
# 2026- EDG rtemis.org

# Fields that are filled when a value is resolved: computed from other
# fields, or given by the context of a call.

dose_type <- function() {
  declare_in(
    "demo",
    new_struct(
      "DoseR",
      fields = list(
        mg = field(
          type_double(min = 0, allow_missing = TRUE),
          context = TRUE,
          unit = "mg"
        ),
        g = field(
          type_double(allow_missing = TRUE),
          compute = calc(mg / 1000),
          unit = "g"
        ),
        kg = field(
          type_double(allow_missing = TRUE),
          compute = calc(g / 1000),
          unit = "kg"
        ),
        model = field(optional(host_class("lm")), context = TRUE)
      )
    )
  )
}

test_that("a type prints how each field is filled", {
  shown <- format(dose_type())
  filled <- shown[grepl("^    ", shown)]
  expect_identical(
    filled,
    c(
      "    filled from the context",
      "    computed: mg / 1000",
      "    computed: g / 1000",
      "    filled from the context"
    )
  )
})

test_that("r8resolve() fills context fields from context and computed fields in order", {
  Dose <- dose_type()
  x <- Dose()
  # A pending field of an option of a scalar type holds its missing value.
  expect_identical(x$g, NA_real_)
  expect_null(x$model)
  y <- r8resolve(x, context = list(mg = 2500))
  expect_identical(y$mg, 2500)
  expect_identical(y$g, 2.5)
  expect_identical(y$kg, 0.0025)
  expect_identical(x$mg, NA_real_)
  fit <- stats::lm(dist ~ speed, data = datasets::cars)
  z <- r8resolve(x, context = list(mg = 1, model = fit))
  expect_identical(z$model, fit)
})

test_that("resolution reports what it cannot fill", {
  Dose <- dose_type()
  expect_error(r8resolve(Dose()), class = "r8_error_value_problems")
  expect_error(
    r8resolve(Dose(), context = list(mg = -1)),
    class = "r8_error_value_problems"
  )
  expect_error(
    r8resolve(Dose(), context = list(g = 1)),
    class = "r8_error_context_unknown"
  )
})

test_that("r8validate(complete = TRUE) names the pending fields", {
  Dose <- dose_type()
  x <- Dose()
  expect_invisible(r8validate(x))
  e <- expect_error(
    r8validate(x, complete = TRUE),
    class = "r8_error_pending_fields"
  )
  expect_match(conditionMessage(e), "`mg` \\(context\\)")
  expect_match(conditionMessage(e), "`g` \\(computed\\)")
  done <- r8resolve(
    x,
    context = list(
      mg = 1,
      model = stats::lm(dist ~ speed, data = datasets::cars)
    )
  )
  expect_invisible(r8validate(done, complete = TRUE))
})
