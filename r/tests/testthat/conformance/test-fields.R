# test-fields.R
# ::R8::
# 2026- EDG rtemis.org

# Fields of a `Probe` value: construction, reading, defaults, problems,
# replacement, equality, and r8conform(), for R-stored and Rust-stored
# values alike (helper-conformance.R).
# spec: R8/class-system#conformance-tests

test_that("a value constructs and reads each field", {
  p <- conformance_provider()
  x <- conform_value(p)
  expect_s3_class(x, c(paste0(p[["namespace"]], "::Probe"), "r8_value"))
  expect_identical(x$ratio, 0.5)
  expect_identical(x$count, 3L)
  expect_identical(x$flag, TRUE)
  expect_identical(x$label, "abc")
  expect_identical(x$seed, 1L)
  expect_identical(x$weights, c(0.5, 1.5))
  expect_identical(x$index, c(1L, 2L))
  expect_identical(x$bytes, as.raw(1:3))
  expect_identical(x$mask, c(TRUE, FALSE))
  expect_identical(x[["label"]], "abc")
  expect_identical(
    names(x),
    c(
      "ratio",
      "count",
      "flag",
      "label",
      "seed",
      "weights",
      "index",
      "bytes",
      "mask"
    )
  )
  expect_error(x$colour, "not a field", class = "r8_value_error")
})

test_that("a default fills an omitted field, and an option holds its missing value", {
  p <- conformance_provider()
  x <- conform_value(p, count = NULL, seed = NULL)
  expect_identical(x$count, 10L)
  expect_identical(x$seed, NA_integer_)
  expect_identical(conform_value(p, seed = NA)$seed, NA_integer_)
})

test_that("construction reports every problem with its path and rule", {
  p <- conformance_provider()
  e <- expect_error(
    conform_value(p, ratio = 2, count = 0L, label = "ABC"),
    class = "r8_value_error"
  )
  got <- paste(e$problems$code, e$problems$path)
  expect_true("above_max /ratio" %in% got)
  expect_true("below_min /count" %in% got)
  expect_true("pattern_mismatch /label" %in% got)
  expect_match(conditionMessage(e), "`ratio` [above_max]", fixed = TRUE)
  expect_error(
    conform_value(p, seed = 5L),
    "seed_below_count",
    class = "r8_value_error"
  )
  expect_error(
    conform_value(p, weights = 1),
    "weights_match_index",
    class = "r8_value_error"
  )
  expect_error(
    conform_value(p, ratio = NA_real_),
    "na_value",
    class = "r8_value_error"
  )
  expect_error(
    conform_value(p, ratio = c(0.1, 0.2)),
    "scalar_length",
    class = "r8_value_error"
  )
  expect_error(
    conform_value(p, count = 1.5),
    "not_integer",
    class = "r8_value_error"
  )
  expect_error(
    conform_value(p, flag = "yes"),
    "type_mismatch",
    class = "r8_value_error"
  )
  expect_error(
    conform_value(p, label = c(a = "abc")),
    "unknown_attributes",
    class = "r8_value_error"
  )
})

test_that("replacing a field returns a new, validated value", {
  p <- conformance_provider()
  x <- conform_value(p)
  y <- x
  y$count <- 4L
  expect_identical(x$count, 3L)
  expect_identical(y$count, 4L)
  expect_error(y$ratio <- 2, "above_max", class = "r8_value_error")
  expect_error(y$seed <- 10L, "seed_below_count", class = "r8_value_error")
  expect_error(y[1] <- list(3), class = "r8_value_error")
  expect_error(names(y) <- letters[1:9], class = "r8_error_attr_set_of_value")
  expect_identical(y$count, 4L)
})

test_that("equality and the hash follow the contents", {
  p <- conformance_provider()
  a <- conform_value(p)
  b <- conform_value(p)
  c <- conform_value(p, ratio = 0.25)
  expect_true(r8equal(a, b))
  expect_identical(r8hash(a), r8hash(b))
  expect_false(r8equal(a, c))
  expect_false(identical(r8hash(a), r8hash(c)))
})

test_that("r8conform() converts what it can and constructs strictly", {
  p <- conformance_provider()
  input <- probe_args(count = 3, index = c(1, 2), colour = "red")
  expect_error(
    r8conform(input, p[["Probe"]]),
    "unknown_field",
    class = "r8_value_error"
  )
  # A change of storage is the type's, made without a message; the member
  # dropped is the permission's, which the call's message states.
  said <- character()
  x <- withCallingHandlers(
    r8conform(input, p[["Probe"]], drop_members = TRUE),
    r8_conversion = function(m) {
      said <<- c(said, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_length(said, 1L)
  expect_match(
    said,
    "`colour`: a member that is not a field, dropped [members_dropped]",
    fixed = TRUE
  )
  expect_identical(x$count, 3L)
  expect_identical(x$index, c(1L, 2L))
  expect_true(r8equal(x, conform_value(p)))
  expect_error(
    r8conform(probe_args(ratio = 2), p[["Probe"]]),
    class = "r8_value_error"
  )
})
