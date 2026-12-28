# test-189-defaults-given.R
# ::R8::
# 2026- EDG rtemis.org

# A constructor's call checks the fields that it gives. A field left to its
# default holds the object of the constructor's formal, the declared default,
# which the construction keeps unread; the faults of the defaults in the state
# of the registry are found when the type is compiled and reported in their
# place, and a rule that reads only fields left to their defaults reports the
# outcome over the defaults found then.

# A struct of two fields with defaults, a required field, and an option, with
# a rule over a default and the required field.
defaults_given_type <- function(name) {
  new_struct(
    name,
    fields = list(
      a = field(type_double(min = 0, max = 1), default = 0.1),
      b = field(type_character(pattern = "^[a-z]+$"), default = "abc"),
      n = type_integer(),
      o = field(type_integer(allow_missing = TRUE), default = NA)
    ),
    rules = list(rule(a < n, id = "a_below_n"))
  )
}

test_that("a field left to its default gives the value of the default given", {
  W <- defaults_given_type("DefaultsGivenW")
  left <- W(n = 1L)
  expect_identical(left, W(n = 1L, a = 0.1, b = "abc", o = NA_integer_))
  expect_identical(r8hash(left), r8hash(W(n = 1L, a = 0.1)))
  # The rule reads the default of `a` beside the `n` given.
  e <- expect_error(W(n = 0L), class = "r8_error_value_problems")
  expect_identical(e$problems$code, "rule_violation")
  # A field given is checked whatever the others hold.
  e <- expect_error(
    W(n = 1L, b = "ABC", a = 2),
    class = "r8_error_value_problems"
  )
  expect_identical(e$problems$path, c("/a", "/b"))
})

test_that("a constructor whose formals hold another default checks it", {
  W <- defaults_given_type("DefaultsGivenF")
  W2 <- W
  formals(W2)$a <- 2
  # The two constructors share the type, in either order of their calls.
  for (i in 1:2) {
    e <- expect_error(W2(n = 3L), class = "r8_error_value_problems")
    expect_identical(e$problems$path, "/a")
    expect_identical(W(n = 3L)$a, 0.1)
  }
  formals(W2)$a <- 0.3
  expect_identical(W2(n = 3L)$a, 0.3)
})

test_that("a missing argument is found through a promise, a value, and a compiled caller", {
  W <- defaults_given_type("DefaultsGivenM")
  passes <- function(x) W(n = x)
  e <- expect_error(passes(), class = "r8_error_value_problems")
  expect_identical(e$problems$code, "missing_field")
  expect_identical(passes(2L)$n, 2L)
  compiled <- compiler::cmpfun(function(x) W(n = x, a = 0.2))
  expect_error(compiled(), class = "r8_error_value_problems")
  expect_identical(compiled(4L)$a, 0.2)
  constant <- compiler::cmpfun(function() W(n = 5L))
  expect_identical(constant()$n, 5L)
  expect_error(W(n = ), class = "r8_error_value_problems")
})

scenario(
  "A24",
  "a default that a later declaration makes invalid is refused at the construction",
  situation = "A user declares `Inner` with `x >= 0` and `Outer`, whose field `inner` defaults to `Inner(x = 2)`, and constructs `Outer(n = 1)`; later in the session the user declares `Inner` again with `x >= 5`, and calls `Outer(n = 1)` again.",
  risk = "The construction keeps the default unchecked, so `Outer` holds an `Inner` of `x = 2`, which no value of the new `Inner` admits.",
  result = "The second construction is refused with the default's fault at `inner$x` (`below_min`), as for `Outer(n = 1, inner = list(x = 2))` given whole; a value whose `inner` is given and valid under the new declaration is constructed.",
  code = {
    Inner <- new_struct(
      "DefaultsGivenInner",
      fields = list(x = field(type_double(min = 0), default = 1))
    )
    Outer <- new_struct(
      "DefaultsGivenOuter",
      fields = list(
        n = type_double(),
        inner = field(Inner, default = Inner(x = 2))
      )
    )
    expect_identical(Outer(n = 1)$inner$x, 2)
    Inner <- new_struct(
      "DefaultsGivenInner",
      fields = list(x = field(type_double(min = 5), default = 6))
    )
    e <- expect_error(Outer(n = 1), class = "r8_error_value_problems")
    expect_identical(e$problems$code, "below_min")
    expect_identical(e$problems$path, "/inner/x")
    expect_identical(Outer(n = 1, inner = Inner(x = 7))$inner$x, 7)
  }
)
