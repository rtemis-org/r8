# test-198-value-guards.R
# ::R8::
# 2026- EDG rtemis.org

# A value's attributes, and the base functions that take a value apart.
#
# An R8 value carries two attributes, the names of its fields and its class.
# These tests check that r8validate() and every function that builds a new
# value from a value refuse a value that carries another attribute or the S4
# bit, that r8conform(remove_attributes = TRUE) removes them with a message,
# that reads take such a value as it is, and that c() and unlist() of a value
# are refused. spec: R8/class-system#values-in-r

guard_types <- function(ns) {
  declare_in(ns, {
    Rng <- new_struct(
      "Rng",
      fields = list(
        start = type_vec(type_integer()),
        width = type_vec(type_integer())
      )
    )
    Sub <- new_struct("Sub", fields = list(w = type_integer()), extends = Rng)
    list(Rng = Rng, Sub = Sub)
  })
}

# The codes of the problems of the value refused by `expr`.
problem_codes <- function(expr) {
  cnd <- tryCatch(expr, r8_error_value_problems = identity)
  expect_s3_class(cnd, "r8_error_value_problems")
  cnd$problems$code
}

test_that("unknown_attributes: each write refuses a value with another attribute", {
  t <- guard_types("g198a")
  x <- t$Rng(start = 1:3, width = 1:3)
  z <- x
  attr(z, "label") <- "L"
  expect_identical(problem_codes(z$start <- 4:6), "unknown_attributes")
  expect_identical(problem_codes(z[["start"]] <- 4:6), "unknown_attributes")
  expect_identical(
    problem_codes(z[c("start", "width")] <- list(4:6, 1:3)),
    "unknown_attributes"
  )
  expect_identical(attr(z, "label"), "L")
  expect_identical(z$start, 1:3)
  y <- x
  y$start <- 4:6
  expect_identical(names(attributes(y)), c("names", "class"))
})

test_that("unknown_attributes: a write to a raven with another attribute", {
  r <- r8to_raven(data.frame(
    id = 1:2,
    day = as.Date(c("2026-01-01", "2026-01-02"))
  ))
  attr(r, "label") <- "L"
  expect_identical(problem_codes(r$id <- 3:4), "unknown_attributes")
  expect_identical(problem_codes(r[["id"]] <- 3:4), "unknown_attributes")
  expect_identical(problem_codes(r8validate(r)), "unknown_attributes")
  expect_identical(r$id, 1:2)
})

test_that("a value with the S4 bit reaches base R's functions, not R8's methods", {
  t <- guard_types("g198s")
  x <- asS4(t$Rng(start = 1:3, width = 1:3))
  expect_identical(c(x), list(start = 1:3, width = 1:3))
  expect_identical(unlist(x), c(unlist(list(start = 1:3, width = 1:3))))
  y <- x
  y$start <- 4:6
  expect_error(r8validate(y), class = "r8_error_not_value")
})

test_that("unknown_attributes: r8validate(), r8upcast(), and r8convert() to an ancestor", {
  t <- guard_types("g198b")
  z <- t$Rng(start = 1:3, width = 1:3)
  attr(z, "label") <- "L"
  expect_identical(problem_codes(r8validate(z)), "unknown_attributes")
  expect_identical(
    problem_codes(r8validate(z, type = t$Rng)),
    "unknown_attributes"
  )
  s <- t$Sub(start = 1L, width = 1L, w = 1L)
  attr(s, "label") <- "L"
  expect_identical(problem_codes(r8upcast(s, t$Rng)), "unknown_attributes")
  expect_identical(problem_codes(r8convert(s, t$Rng)), "unknown_attributes")
  expect_identical(
    problem_codes(r8validate(asS4(t$Rng(start = 1L, width = 1L)))),
    "unknown_attributes"
  )
})

test_that("unknown_attributes: the message names the attributes and suggests their removal", {
  t <- guard_types("g198c")
  z <- t$Rng(start = 1:3, width = 1:3)
  attr(z, "label") <- "L"
  expect_error(
    r8validate(z),
    paste0(
      "remove the attribute \"label\" with x <- r8conform(x, type = Rng, ",
      "remove_attributes = TRUE), or with attr(x, \"label\") <- NULL"
    ),
    fixed = TRUE
  )
  w <- asS4(t$Rng(start = 1L, width = 1L))
  attr(w, "a") <- 1
  attr(w, "b") <- 2
  expect_error(
    r8validate(w),
    "Received: the attributes \"a\" and \"b\", and the S4 bit",
    fixed = TRUE
  )
  expect_error(
    r8validate(w),
    "attributes(x)[c(\"a\", \"b\")] <- NULL; x <- asS3(x)",
    fixed = TRUE
  )
})

test_that("attributes_removed: r8conform() refuses, and removes them under remove_attributes", {
  t <- guard_types("g198d")
  z <- t$Rng(start = 1:3, width = 1:3)
  attr(z, "label") <- "L"
  expect_identical(problem_codes(r8conform(z, t$Rng)), "unknown_attributes")
  v <- converted(r8conform(z, t$Rng, remove_attributes = TRUE))
  expect_identical(names(attributes(v)), c("names", "class"))
  expect_true(r8equal(v, t$Rng(start = 1:3, width = 1:3)))
  q <- asS4(t$Rng(start = 1L, width = 1L))
  v <- converted(r8conform(q, t$Rng, remove_attributes = TRUE))
  expect_false(isS4(v))
  l <- structure(list(start = 1:3, width = 1:3), label = "L")
  expect_identical(problem_codes(r8conform(l, t$Rng)), "unknown_attributes")
  v <- converted(r8conform(l, t$Rng, remove_attributes = TRUE))
  expect_identical(names(attributes(v)), c("names", "class"))
  expect_message(
    r8conform(z, t$Rng, remove_attributes = TRUE),
    "the attribute \"label\" removed",
    class = "r8_conversion"
  )
})

test_that("a read, the hash, and equality take a value with another attribute as it is", {
  t <- guard_types("g198e")
  x <- t$Rng(start = 1:3, width = 1:3)
  z <- x
  attr(z, "label") <- "L"
  expect_identical(z$start, 1:3)
  expect_identical(r8hash(z), r8hash(x))
  expect_true(r8equal(z, x))
})

test_that("combine_of_value and flatten_of_value: c(), append(), and unlist() of a value", {
  t <- guard_types("g198f")
  x <- t$Rng(start = 1:3, width = 1:3)
  expect_error(c(x, x), class = "r8_error_combine_of_value")
  expect_error(c(x), class = "r8_error_combine_of_value")
  expect_error(append(x, x), class = "r8_error_combine_of_value")
  expect_error(unlist(x), class = "r8_error_flatten_of_value")
  r <- r8to_raven(data.frame(
    id = 1:2,
    day = as.Date(c("2026-01-01", "2026-01-02"))
  ))
  expect_error(unlist(r), class = "r8_error_flatten_of_value")
  expect_error(c(r), class = "r8_error_combine_of_value")
  expect_error(
    c(x, x),
    "collect values in a list with `list(x, y)`",
    fixed = TRUE
  )
  expect_error(
    unlist(x),
    "read the fields as a list with `as.list(x)`",
    fixed = TRUE
  )
  expect_identical(length(list(x, x)), 2L)
  expect_identical(as.list(x), list(start = 1:3, width = 1:3))
})

test_that("a type's own c() method precedes R8's guard", {
  t <- guard_types("g198g")
  x <- t$Rng(start = 1:3, width = 1:3)
  # A method in the calling frame, which S3 dispatch finds as it finds a
  # method that a type's package registers.
  assign(paste0("c.", class(x)[[1L]]), function(...) "own")
  expect_identical(c(x, x), "own")
})

test_that("a value after the first argument of c() reaches no method", {
  t <- guard_types("g198h")
  x <- t$Rng(start = 1:3, width = 1:3)
  expect_identical(c(list(0), x), list(0, start = 1:3, width = 1:3))
  expect_identical(
    unlist(list(x)),
    c(
      start1 = 1L,
      start2 = 2L,
      start3 = 3L,
      width1 = 1L,
      width2 = 2L,
      width3 = 3L
    )
  )
})
