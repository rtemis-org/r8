# test-113-fields.R
# ::R8::
# 2026- EDG rtemis.org

# Several fields replaced at once, x[names] <- list(...), with one check of
# the rules between them.

field_types <- function(ns) {
  declare_in(ns, {
    Interval <- new_struct(
      "Interval",
      fields = list(
        lo = type_double(),
        hi = type_double(),
        unit = field(type_character(allow_missing = TRUE), default = NA),
        n = field(type_integer(min = 1L), default = 3L)
      ),
      rules = list(
        rule(lo <= hi, description = "lo is at most hi.", id = "ORDER"),
        rule(n < 100L, id = "SIZE")
      )
    )
    Window <- new_struct(
      "Window",
      fields = list(label = type_character()),
      extends = Interval,
      rules = list(rule(label != "", id = "LABEL"))
    )
    Same <- new_struct(
      "Same",
      fields = list(n = type_integer(), m = type_integer()),
      rules = list(rule(n == m))
    )
    Shape <- new_enum(
      "Shape",
      variants = list(
        Box = variant(
          fields = list(w = type_double(), h = type_double()),
          rules = list(rule(w >= h))
        ),
        Pair = variant(of = Same),
        Empty = variant()
      )
    )
    environment()
  })
}

test_that("x[names] <- list() replaces fields and runs their rules once, after all", {
  t <- field_types("fields1")
  x <- t$Interval(lo = 1, hi = 2)
  y <- x
  y[c("lo", "hi")] <- list(5, 9)
  expect_identical(y, t$Interval(lo = 5, hi = 9))
  # The value it was read from is unchanged.
  expect_identical(x$lo, 1)
  # The order of the names is the author's, and each is replaced.
  y[c("hi", "lo")] <- list(2, 1)
  expect_identical(y, x)
  # A rule that no order of single writes passes.
  s <- t$Same(n = 1L, m = 1L)
  expect_error(s$n <- 2L, class = "r8_error_value_problems")
  s[c("n", "m")] <- list(2L, 2L)
  expect_identical(s, t$Same(n = 2L, m = 2L))
  # A list with the fields' names, as from tuning.
  best <- list(lo = 0, n = 7L)
  y[names(best)] <- best
  expect_identical(y[names(best)], best)
  # base R's replace() is the form in an expression.
  expect_identical(
    replace(x, c("lo", "hi"), list(5, 9)),
    t$Interval(lo = 5, hi = 9)
  )
  expect_identical(`[<-`(x, "lo", list(0))$lo, 0)
  # None.
  y <- x
  y[character()] <- list()
  expect_identical(y, x)
})

test_that("new values convert, take defaults, and may be absent, as in a single write", {
  t <- field_types("fields2")
  x <- t$Interval(lo = 1, hi = 2, unit = "cm", n = 9L)
  # A whole double for an integer, and an integer for a double.
  converted(x[c("n", "hi")] <- list(4, 8L))
  expect_identical(x$n, 4L)
  expect_identical(x$hi, 8)
  # NULL is the default, or an option's missing value, as a construction
  # stores them.
  x[c("n", "unit")] <- list(NULL, NULL)
  expect_identical(x$n, 3L)
  expect_identical(x$unit, NA_character_)
  expect_identical(x, t$Interval(lo = 1, hi = 8))
  e <- expect_error(
    x[c("lo", "hi")] <- list(NULL, NULL),
    class = "r8_error_value_problems"
  )
  expect_match(conditionMessage(e), "2 invalid fields", fixed = TRUE)
  expect_match(conditionMessage(e), "`lo`")
  expect_match(conditionMessage(e), "`hi`")
})

test_that("every problem is in one error that names the assignment", {
  t <- field_types("fields3")
  x <- t$Window(lo = 1, hi = 2, label = "w")
  e <- expect_error(
    x[c("lo", "n", "label")] <- list("a", 0L, 1),
    class = "r8_error_value_problems"
  )
  expect_match(
    conditionMessage(e),
    "`fields3::Window` from `x[c(\"lo\", \"n\", \"label\")] <- value` has 3 invalid fields.",
    fixed = TRUE
  )
  expect_setequal(
    e$problems$code,
    c("type_mismatch", "below_min", "type_mismatch")
  )
  # The rules of the parent and of the child that read a replaced field.
  e <- expect_error(
    x[c("lo", "label")] <- list(5, ""),
    class = "r8_error_value_problems"
  )
  expect_setequal(e$problems$rule, c("ORDER", "LABEL"))
  # A rule that reads no replaced field does not run; a type problem comes
  # before the rules.
  e <- expect_error(
    x[c("lo", "n")] <- list(5, "a"),
    class = "r8_error_value_problems"
  )
  expect_identical(e$problems$code, "type_mismatch")
  e <- expect_error(x["lo"] <- list(5), class = "r8_error_value_problems")
  expect_match(conditionMessage(e), "from `x[\"lo\"] <- value`", fixed = TRUE)
  expect_identical(x, t$Window(lo = 1, hi = 2, label = "w"))
  # A long assignment is cut.
  e <- expect_error(
    x[c("lo", "hi", "unit", "n", "label")] <- list(1, 0, "a", 1L, "b"),
    class = "r8_error_value_problems"
  )
  expect_match(
    conditionMessage(e),
    "from `x[c(\"lo\", \"hi\", \"unit\", ...)] <- value`",
    fixed = TRUE
  )
})

test_that("a child keeps its type, and an enum value its variant", {
  t <- field_types("fields4")
  w <- t$Window(lo = 1, hi = 2, label = "w")
  w[c("lo", "hi")] <- list(5, 9)
  expect_identical(w, t$Window(lo = 5, hi = 9, label = "w"))
  b <- t$Shape@Box(w = 2, h = 1)
  b[c("w", "h")] <- list(1, 0.5)
  expect_identical(b, t$Shape@Box(w = 1, h = 0.5))
  expect_error(
    b[c("w", "h")] <- list(1, 2),
    class = "r8_error_value_problems"
  )
  p <- t$Shape@Pair(n = 1L, m = 1L)
  p[c("n", "m")] <- list(3L, 3L)
  expect_identical(p, t$Shape@Pair(n = 3L, m = 3L))
  u <- t$Shape@Empty
  u[character()] <- list()
  expect_identical(u, t$Shape@Empty)
  expect_error(u["w"] <- list(1), class = "r8_error_unknown_field")
})

test_that("an assignment states its fields by name and their values in a list", {
  t <- field_types("fields5")
  x <- t$Interval(lo = 1, hi = 2)
  refused <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  refused(x["nope"] <- list(1), "unknown_field")
  refused(x[c("lo", NA)] <- list(1, 2), "unknown_field")
  refused(x[c("lo", "lo")] <- list(1, 2), "name_repeated")
  refused(x[1] <- list(1), "not_by_name")
  refused(x[TRUE] <- list(1), "not_by_name")
  refused(x[] <- list(1), "not_by_name")
  # The message names the field at the position, as that of `[[<-` does.
  e <- expect_error(x[2] <- list(1), class = "r8_error_not_by_name")
  expect_match(
    conditionMessage(e),
    "The field to replace must be given by its name, not by a number.",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "write x[\"hi\"] <- value: field 2 is `hi`",
    fixed = TRUE
  )
  expect_error(x["lo", "hi"] <- list(1), "unused argument")
  refused(x["lo"] <- 1, "not_plain_list")
  refused(x[c("lo", "hi")] <- c(1, 2), "not_plain_list")
  refused(x["lo"] <- NULL, "not_plain_list")
  refused(x[c("lo", "hi")] <- x, "not_plain_list")
  refused(x[c("lo", "hi")] <- data.frame(a = 1, b = 2), "not_plain_list")
  refused(x[c("lo", "hi")] <- list(1), "values_count")
  refused(x["lo"] <- list(1, 2), "values_count")
  refused(x[c("lo", "hi")] <- list(hi = 1, lo = 2), "values_names")
  refused(x[c("lo", "hi")] <- list(lo = 1, 2), "values_names")
  expect_identical(x, t$Interval(lo = 1, hi = 2))
  # A symbol or a call as a new value is refused as data, not evaluated.
  expect_error(
    x[c("lo", "hi")] <- list(quote(stop("evaluated")), 2),
    class = "r8_error_value_problems"
  )
})

test_that("a field asked for by position is an error that gives the call by name", {
  P <- declare_in("pos", {
    new_struct(
      "P",
      fields = list(
        id = type_integer(),
        age = type_double(),
        s = type_character()
      )
    )
  })
  r <- P(id = 1L, age = 40, s = "a")
  says <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  says(r[[1]], "not_by_name")
  says(r[[3L]], "not_by_name")
  says(list(r)[[1]][[2]], "not_by_name")
  says(r[2], "not_by_name")
  says(r[c(1, 3)], "not_by_name")
  says(r[[4]], "not_by_name")
  says(r[c(1, 9)], "not_by_name")
  says(r[[2]] <- 1, "not_by_name")
  for (i in list(-1L, 0, 1.5, NA, TRUE, NULL, list("id"), c("id", "age"))) {
    says(r[[i]], "not_by_name")
  }
  says(r[-1], "not_by_name")
  says(r[1:2, ], "not_by_name")
  says(r[], "not_by_name")
  # What goes through a list by position goes through as.list().
  says(Map(identity, r), "not_by_name")
  expect_identical(Map(identity, as.list(r)), as.list(r))
})

test_that("the refusal of an index that is not a name describes the index", {
  P <- declare_in(
    "pos2",
    new_struct("P", fields = list(id = type_integer(), s = type_character()))
  )
  r <- P(id = 1L, s = "a")
  z <- Raven(a = 1:2, s = c("x", "y"))
  received <- function(expr) tryCatch(expr, error = function(e) e[["received"]])
  expect_identical(received(z[[TRUE]])[["kind"]], "logical")
  expect_identical(received(z[[NA]])[["kind"]], "logical")
  expect_identical(received(z[[list(1)]])[["kind"]], "list")
  expect_identical(received(r[[c("id", "s")]])[["kind"]], "text")
  expect_identical(received(r[[c("id", "s")]])[["length"]], 2L)
  expect_identical(received(r[[2.5]])[["kind"]], "number")
  e <- tryCatch(z[[TRUE]], error = identity)
  expect_no_match(conditionMessage(e), "Received: NULL", fixed = TRUE)
})
