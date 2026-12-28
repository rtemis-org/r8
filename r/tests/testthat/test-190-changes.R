# test-190-changes.R
# ::R8::
# 2026- EDG rtemis.org

# A change of a value's fields checks the fields changed, with paths from the
# value's root and the value of a `sensitive` field withheld, and runs the
# rules that read a field changed; the other fields are those of the valid
# value changed.

# A struct of a required field, fields with defaults, a nested struct, a
# `sensitive` field, an option, and a vector, with a rule over two of them; and the
# constructor of the nested struct, `Inner`.
changes_type <- function(name) {
  inner <- new_struct(
    paste0(name, "Inner"),
    fields = list(x = type_double(min = 0))
  )
  W <- new_struct(
    name,
    fields = list(
      n = type_integer(),
      a = field(type_double(min = 0, max = 1), default = 0.1),
      inner = inner,
      token = field(type_character(pattern = "^[a-z]+$"), sensitive = TRUE),
      o = field(type_integer(allow_missing = TRUE), default = NA),
      w = field(type_vec(type_double(min = 0)), default = 1)
    ),
    rules = list(rule(a < n, id = "a_below_n"))
  )
  list(W = W, Inner = inner)
}

test_that("a change gives the value of a construction of the same fields", {
  types <- changes_type("ChangesW")
  W <- types$W
  Inner <- types$Inner
  x <- W(n = 2L, inner = Inner(x = 1), token = "abc")
  y <- x
  y$a <- 0.5
  expect_identical(y, W(n = 2L, a = 0.5, inner = Inner(x = 1), token = "abc"))
  y$n <- 3L
  y$a <- NULL
  expect_identical(y$a, 0.1)
  y$o <- 4L
  y$o <- NULL
  expect_identical(y, W(n = 3L, inner = Inner(x = 1), token = "abc"))
})

test_that("a refused change has the path, the code, and the withheld value of a construction", {
  types <- changes_type("ChangesP")
  W <- types$W
  Inner <- types$Inner
  x <- W(n = 2L, inner = Inner(x = 1), token = "abc")
  e <- expect_error(x$w <- c(1, -1), class = "r8_error_value_problems")
  expect_identical(e$problems$path, "/w/1")
  expect_identical(e$problems$code, "below_min")
  e <- expect_error(x$token <- "ABC", class = "r8_error_value_problems")
  expect_identical(e$problems$path, "/token")
  expect_match(conditionMessage(e), "<sensitive>", fixed = TRUE)
  expect_no_match(conditionMessage(e), "ABC", fixed = TRUE)
  e <- expect_error(x$n <- NULL, class = "r8_error_value_problems")
  expect_identical(e$problems$code, "missing_field")
  expect_identical(e$problems$path, "/n")
  # The rule reads the changed field and the field held.
  e <- expect_error(x$n <- 0L, class = "r8_error_value_problems")
  expect_identical(e$problems$code, "rule_violation")
  e <- expect_error(x$a <- 2.9, class = "r8_error_value_problems")
  expect_identical(e$problems$code, "above_max")
})

scenario(
  "A25",
  "a refused change of a sensitive field shows its path and withholds its value",
  situation = "A user declares `Account` with a `sensitive` field `token` of a pattern, constructs a valid value `x`, and writes `x$token <- \"ABC\"`, a token that the pattern refuses.",
  risk = "The refusal shows the token, as a check of the field alone would, or names the field without its place in the value.",
  result = "The write is refused with `pattern_mismatch` at `/token`, the token shown as `<sensitive>`, as the construction `Account(token = \"ABC\")` is refused, and `x` keeps its token.",
  code = {
    Account <- new_struct(
      "ChangesAccount",
      fields = list(
        user = type_character(),
        token = field(type_character(pattern = "^[a-z]+$"), sensitive = TRUE)
      )
    )
    x <- Account(user = "ann", token = "abc")
    e <- expect_error(x$token <- "ABC", class = "r8_error_value_problems")
    expect_identical(e$problems$code, "pattern_mismatch")
    expect_identical(e$problems$path, "/token")
    expect_no_match(conditionMessage(e), "ABC", fixed = TRUE)
    built <- expect_error(
      Account(user = "ann", token = "ABC"),
      class = "r8_error_value_problems"
    )
    expect_identical(built$problems$path, e$problems$path)
    expect_identical(r8expose(x, "token"), "abc")
  }
)
