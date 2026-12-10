# test-168-writes.R
# ::R8::
# 2026- EDG rtemis.org

# Writes to a table: `$<-`, `[[<-`, and `[<-` replace the cells of columns that
# the table has, each checked against the column's type, which the column
# keeps; `r8set()` replaces a column and its type, and adds a column;
# `r8drop()` removes one. `calc(type = )` gives a computed column its type.
# Each refusal leaves the table as it was.
# spec: R8/class-system#writes

# Asserts that the write `expr`, which assigns to the variable `x` of the
# caller, is refused with the condition of `code`, and that `x` is unchanged;
# returns the condition.
refuses_write <- function(x, expr, code) {
  env <- parent.frame()
  name <- deparse(substitute(x))
  before <- get(name, envir = env)
  e <- expect_error(
    eval(substitute(expr), env),
    class = paste0("r8_error_", code)
  )
  after <- get(name, envir = env)
  expect_identical(after, before)
  expect_identical(r8hash(after), r8hash(before))
  invisible(e)
}

# The codes of the problems of a refusal.
codes <- function(e) e[["problems"]][["code"]]

# A raven of a column of each kind, each of R's own type but the factor's and
# the date-time's, which state their levels and their zone.
kinds <- function() {
  r8to_raven(data.frame(
    l = c(TRUE, FALSE, NA),
    i = 1:3,
    d = c(1.5, 2, NaN),
    s = c("a", "b", NA),
    dt = as.Date("2026-12-01") + 0:2,
    f = factor(c("lo", "hi", "lo"), levels = c("lo", "hi")),
    t = .POSIXct(c(0, 3600, 7200), tz = "UTC")
  ))
}

test_that("a write keeps the column's type: the same kind is accepted, another refused", {
  r <- kinds()
  types <- r8columns(r)$type
  r$l <- c(FALSE, NA, TRUE)
  r$i <- c(3L, NA, 1L)
  r$d <- c(-Inf, NA, 4)
  r[["s"]] <- c("x", NA, "z")
  r[["dt"]] <- as.Date("2026-01-01") + 0:2
  r["f"] <- list(factor(c("hi", "hi", NA), levels = c("lo", "hi")))
  r["t"] <- list(.POSIXct(c(1, 2, 3), tz = "UTC"))
  expect_identical(r8columns(r)$type, types)
  expect_identical(r$d, c(-Inf, NA, 4))
  expect_identical(r$f, factor(c("hi", "hi", NA), levels = c("lo", "hi")))
  e <- refuses_write(r, r$i <- c("a", "b", "c"), "value_problems")
  expect_identical(codes(e), "type_mismatch")
  expect_match(conditionMessage(e), "r8set(x, list(i = value))", fixed = TRUE)
  expect_identical(
    codes(refuses_write(r, r$l <- 1:3, "value_problems")),
    "type_mismatch"
  )
  expect_identical(
    codes(refuses_write(r, r[["s"]] <- 1:3, "value_problems")),
    "type_mismatch"
  )
  expect_identical(
    codes(refuses_write(r, r$dt <- c(1, 2, 3), "value_problems")),
    "type_mismatch"
  )
  expect_identical(
    codes(refuses_write(r, r$d <- c("1", "2", "3"), "value_problems")),
    "type_mismatch"
  )
})

test_that("a write of R's own type shares the vector, which stays unmaterialized", {
  r <- r8to_raven(data.frame(i = 0L + 1:3e5, d = 1:3e5 + 0.5))
  x <- 1:3e5
  r$i <- x
  inspected <- utils::capture.output(.Internal(inspect(x)))
  expect_true(any(grepl("(compact)", inspected, fixed = TRUE)))
  expect_identical(r$i, 1:3e5)
})

test_that("a write of another storage of the column's numbers is stored in it, with a message", {
  r <- kinds()
  u <- r
  converted(u$i <- c(1, 2, NA))
  expect_identical(u$i, c(1L, 2L, NA))
  expect_identical(r8columns(u)$type, r8columns(r)$type)
  converted(u$d <- 4:6)
  expect_identical(u$d, c(4, 5, 6))
  e <- refuses_write(r, r$i <- c(1.5, 2, 3), "value_problems")
  expect_identical(codes(e), "not_integer")
})

test_that("a write keeps a stored type, which r8set() replaces", {
  d <- data.frame(k = 1:3, x = c(1.5, 2, 3))
  r <- r8to_raven(d, types = list(k = type_integer(min = 0L)))
  r$k <- c(5L, 0L, 2L)
  expect_identical(r8columns(r)$type[[1L]], "integer [0, Inf)")
  e <- refuses_write(r, r$k <- c(-1L, 0L, 2L), "value_problems")
  expect_identical(codes(e), "below_min")
  expect_match(conditionMessage(e), "r8set(x, list(k = value))", fixed = TRUE)
  expect_identical(
    codes(refuses_write(r, r$k <- c(NA, 0L, 2L), "value_problems")),
    "missing_value"
  )
  s <- r8set(r, list(k = c(-1L, NA, 2L)))
  expect_identical(r8columns(s)$type[[1L]], "optional integer")
  expect_false(identical(r8hash(r8set(r, list(k = r$k))), r8hash(r)))
  expect_identical(
    r8hash(r8set(r, list(k = r$k))),
    r8hash(r8to_raven(r8to_data_frame(r)))
  )
})

test_that("a write of a factor of other levels or of the other flag is refused, the first difference named", {
  r <- kinds()
  f <- r$f
  e <- refuses_write(
    r,
    r$f <- factor(f, levels = c("hi", "lo")),
    "value_problems"
  )
  expect_identical(codes(e), "levels_order")
  expect_match(conditionMessage(e), "reorder_levels = TRUE", fixed = TRUE)
  e <- refuses_write(
    r,
    r[["f"]] <- factor(c("lo", "lo", "lo")),
    "value_problems"
  )
  expect_identical(codes(e), "levels_absent")
  e <- refuses_write(
    r,
    r$f <- factor(c("lo", "hi", "lo"), levels = c("lo", "hi", "mid")),
    "value_problems"
  )
  expect_identical(codes(e), "levels_undeclared")
  # A cell whose label is no level is reported alone.
  e <- refuses_write(r, r$f <- factor(c("lo", "mid", "lo")), "value_problems")
  expect_identical(codes(e), "not_a_level")
  e <- refuses_write(r, r$f <- as.ordered(f), "value_problems")
  expect_identical(codes(e), "type_mismatch")
  expect_match(conditionMessage(e), "factor(x, ordered = FALSE)", fixed = TRUE)
  # A character vector is refused, naming the conversion.
  e <- refuses_write(r, r$f <- c("lo", "hi", "lo"), "value_problems")
  expect_identical(codes(e), "type_mismatch")
  expect_match(conditionMessage(e), "a character vector", fixed = TRUE)
  expect_match(conditionMessage(e), "factor(x, levels = )", fixed = TRUE)
  # A factor of the column's type is accepted.
  r$f <- factor(c("hi", "hi", "hi"), levels = c("lo", "hi"))
  expect_identical(levels(r$f), c("lo", "hi"))
})

test_that("r8set() of a factor of other levels changes the column's type and the hash", {
  r <- kinds()
  more <- factor(as.character(r$f), levels = c("lo", "hi", "mid"))
  s <- r8set(r, list(f = more))
  expect_identical(levels(s$f), c("lo", "hi", "mid"))
  expect_identical(
    r8columns(s)$type[[6L]],
    "optional factor {\"lo\", \"hi\", \"mid\"}"
  )
  expect_false(identical(r8hash(s), r8hash(r)))
  expect_identical(r8hash(r8set(s, list(f = r$f))), r8hash(r))
  s$f <- factor(c("mid", "mid", "lo"), levels = c("lo", "hi", "mid"))
  expect_identical(as.character(s$f), c("mid", "mid", "lo"))
})

test_that("a column of the open types takes other levels and zones, and keeps the open type", {
  d <- data.frame(
    g = factor(c("p", "q")),
    t = .POSIXct(c(0, 60), tz = "UTC")
  )
  r <- r8to_raven(
    d,
    types = list(g = type_factor_open(), t = type_posixct_open())
  )
  types <- r8columns(r)$type
  r$g <- factor(c("z", "y"))
  r$t <- .POSIXct(c(120, 180), tz = "Asia/Tokyo")
  expect_identical(levels(r$g), c("y", "z"))
  expect_identical(attr(r$t, "tzone"), "Asia/Tokyo")
  expect_identical(r8columns(r)$type, types)
  e <- refuses_write(
    r,
    r$g <- factor(c("z", "y"), ordered = TRUE),
    "value_problems"
  )
  expect_identical(codes(e), "type_mismatch")
  # A factor without levels is refused in the open column and in a fixed one.
  e <- refuses_write(r, r$g <- factor(c(NA, NA)), "value_problems")
  expect_identical(codes(e), "factor_no_levels")
  fixed <- kinds()
  e <- refuses_write(fixed, fixed$f <- factor(c(NA, NA, NA)), "value_problems")
  expect_identical(codes(e), "levels_absent")
  # r8set() of a vector gives the column the type of its vector.
  s <- r8set(r, list(g = factor(c("z", "y"))))
  expect_identical(r8columns(s)$type[[1L]], "optional factor {\"y\", \"z\"}")
})

test_that("a write of another zone, a stated zone into an unset column, or the reverse is refused", {
  r <- kinds()
  e <- refuses_write(
    r,
    r$t <- .POSIXct(c(1, 2, 3), tz = "Asia/Tokyo"),
    "value_problems"
  )
  expect_identical(codes(e), "zone_mismatch")
  expect_match(conditionMessage(e), "\"Asia/Tokyo\"", fixed = TRUE)
  expect_identical(
    codes(refuses_write(r, r$t <- .POSIXct(c(1, 2, 3)), "value_problems")),
    "zone_mismatch"
  )
  unset <- r8to_raven(data.frame(t = .POSIXct(c(1, 2))))
  expect_identical(
    codes(refuses_write(
      unset,
      unset$t <- .POSIXct(c(1, 2), tz = "UTC"),
      "value_problems"
    )),
    "zone_mismatch"
  )
  unset$t <- .POSIXct(c(5, 6), tz = "")
  expect_identical(attr(unset$t, "tzone"), "")
  # Several columns at once: one refused leaves every column as it was.
  e <- refuses_write(
    r,
    r[c("i", "t")] <- list(4:6, .POSIXct(c(1, 2, 3), tz = "Asia/Tokyo")),
    "value_problems"
  )
  expect_identical(codes(e), "zone_mismatch")
  # r8set() changes the zone and leaves the instants.
  s <- r8set(r, list(t = .POSIXct(unclass(r$t), tz = "Asia/Tokyo")))
  expect_identical(unclass(s$t)[1:3], unclass(r$t)[1:3])
  expect_identical(r8columns(s)$type[[7L]], "optional date-time in Asia/Tokyo")
  expect_false(identical(r8hash(s), r8hash(r)))
})

test_that("a write adds no column and removes none; r8set() and r8drop() do", {
  r <- kinds()
  e <- refuses_write(r, r$new <- 1:3, "column_added_by_write")
  expect_match(
    conditionMessage(e),
    "r8set(x, values = list(new = ",
    fixed = TRUE
  )
  refuses_write(r, r[["new"]] <- 1:3, "column_added_by_write")
  refuses_write(r, r[c("i", "new")] <- list(1:3, 1:3), "column_added_by_write")
  e <- refuses_write(r, r$i <- NULL, "column_removed_by_write")
  expect_match(conditionMessage(e), "r8drop(x, columns = \"i\")", fixed = TRUE)
  refuses_write(r, r[["i"]] <- NULL, "column_removed_by_write")
  refuses_write(r, r$none <- NULL, "unknown_column")
  expect_identical(names(r8set(r, list(new = 1:3)))[[8L]], "new")
  expect_false("i" %in% names(r8drop(r, "i")))
  # A table of a named type: declared columns and extra ones alike.
  Visits <- declare_in("wr1", {
    new_table_type(
      "Visits",
      columns = list(
        id = type_integer(),
        note = type_option(type_character())
      ),
      open = TRUE
    )
  })
  v <- Visits(id = 1:2, note = c("a", NA), extra = c(0.5, 1))
  refuses_write(v, v$note <- NULL, "column_removed_by_write")
  refuses_write(v, v$extra <- NULL, "column_removed_by_write")
  refuses_write(v, v$more <- 1:2, "column_added_by_write")
  e <- refuses_write(v, v$extra <- c("x", "y"), "value_problems")
  expect_match(
    conditionMessage(e),
    "r8set(x, list(extra = value))",
    fixed = TRUE
  )
  e <- refuses_write(v, v$id <- c(1.5, 2), "value_problems")
  expect_no_match(conditionMessage(e), "r8set(x, list(id", fixed = TRUE)
  v$extra <- c(2, 3)
  expect_identical(v$extra, c(2, 3))
})

test_that("a written column has no unit and no description but its declaration's", {
  r <- r8annotate(kinds(), unit = c(d = "kg"), description = c(d = "Mass"))
  r$d <- c(1, 2, 3)
  expect_identical(r8columns(r)$unit[[3L]], NA_character_)
  expect_identical(r8columns(r)$description[[3L]], NA_character_)
  expect_identical(
    r8columns(r)$type[[3L]],
    "optional double [-Inf, Inf] or NaN"
  )
})

test_that("calc(type = ) gives a computed column its type, which later writes keep", {
  r <- Raven(x = c(1.5, 2, 3), k = 1:3)
  s <- r8set(r, list(z = calc(x * 2, type = type_double(min = 0))))
  expect_identical(r8columns(s)$type[[3L]], "double [0, Inf)")
  refuses_write(s, s$z <- c(-1, 0, 1), "value_problems")
  e <- expect_error(
    r8set(r, list(z = calc(x * -2, type = type_double(min = 0)))),
    class = "r8_error_value_problems"
  )
  expect_identical(unique(codes(e)), "below_min")
  # A type of another storage of the numbers converts them without a message,
  # as r8to_raven(types = ) does.
  s <- unconverted(r8set(
    r,
    list(n = calc(k * 2, type = type_integer(min = 0L)))
  ))
  expect_identical(s$n, c(2L, 4L, 6L))
  expect_identical(r8columns(s)$type[[3L]], "integer [0, Inf)")
  expect_identical(
    codes(expect_error(
      r8set(r, list(n = calc(x, type = type_integer()))),
      class = "r8_error_value_problems"
    )),
    "not_integer"
  )
  # A summary and a map store it too.
  m <- r8summarize(r, list(m = calc(mean(x), type = type_double(min = 0))))
  expect_identical(r8columns(m)$type, "double [0, Inf)")
  # A summary that its stated type refuses is a problem of the raven that the
  # summary makes.
  e <- expect_error(
    r8summarize(r, list(m = calc(mean(x) - 9, type = type_double(min = 0)))),
    class = "r8_error_value_problems"
  )
  expect_identical(unique(codes(e)), "below_min")
  expect_match(
    conditionMessage(e),
    "`R8::Raven` has 1 invalid value",
    fixed = TRUE
  )
  mapped <- r8map(r, calc(max(each()), type = type_double(min = 0)))
  expect_identical(r8columns(mapped)$type, rep("double [0, Inf)", 2L))
  # A dry run states it.
  p <- r8dry_run(r8set(r, list(z = calc(x, type = type_double(min = 0)))))
  expect_identical(as.data.frame(p$columns)$type_to[[3L]], "double [0, Inf)")
  expect_error(
    calc(x, type = type_vec(type_double())),
    class = "r8_error_not_column_type"
  )
})

test_that("calc(type = ) of a declared column is its declaration's type", {
  T1 <- declare_in("wr2", {
    new_table_type("T1", columns = list(a = type_double(min = 0)), open = TRUE)
  })
  x <- T1(a = c(1, 2))
  e <- expect_error(
    r8set(x, list(a = calc(a * 2, type = type_double()))),
    class = "r8_error_value_problems"
  )
  expect_identical(codes(e), "calc_type_declared")
  expect_match(conditionMessage(e), "double [0, Inf)", fixed = TRUE)
  expect_identical(
    r8set(x, list(a = calc(a * 2, type = type_double(min = 0))))$a,
    c(2, 4)
  )
})

test_that("writes to tables of two types check each type's own rules", {
  T1 <- declare_in("wr3", {
    new_table_type(
      "T1",
      columns = list(a = type_double()),
      rules = list(rule(a > 0))
    )
  })
  T2 <- declare_in("wr4", {
    new_table_type(
      "T2",
      columns = list(b = type_double()),
      rules = list(rule(b < 0))
    )
  })
  x1 <- T1(a = c(1, 2))
  x2 <- T2(b = c(-1, -2))
  for (i in 1:3) {
    x1$a <- c(3, 4)
    e <- refuses_write(x2, x2$b <- c(5, 6), "value_problems")
    expect_identical(codes(e), c("rule_violation", "rule_violation"))
    x2$b <- c(-3, -4)
    refuses_write(x1, x1$a <- c(-5, 6), "value_problems")
  }
})

scenario(
  "F19",
  "a write keeps the levels of a factor column, and r8set() changes them",
  situation = "A user holds a raven whose column arm is a factor of the levels \"placebo\" and \"drug\", in which placebo is the reference of a model. A later line writes the column again from a subset, factor(arm[keep]), or from the labels as texts.",
  risk = "The column takes other levels, or texts, without a word: a model fitted later takes another reference level, or a level that the subset lacks is gone from its predictions.",
  result = "The write is refused, and the table is unchanged. The refusal names the first difference, the levels the column lacks or the levels in another order, and gives factor(x, levels = ) and r8set(), which replaces the column and its type.",
  code = {
    r <- r8to_raven(data.frame(
      arm = factor(c("placebo", "drug", "drug"), levels = c("placebo", "drug")),
      y = c(1.2, 3.4, 2.9)
    ))
    keep <- r$arm == "drug"
    e <- refuses_write(
      r,
      r$arm <- factor(r$arm[keep])[c(1, 1, 2)],
      "value_problems"
    )
    expect_identical(codes(e), "levels_absent")
    e <- refuses_write(r, r$arm <- as.character(r$arm), "value_problems")
    expect_match(conditionMessage(e), "factor(x, levels = )", fixed = TRUE)
    expect_identical(levels(r$arm), c("placebo", "drug"))
    s <- r8set(r, list(arm = stats::relevel(r$arm, "drug")))
    expect_identical(levels(s$arm), c("drug", "placebo"))
  }
)

scenario(
  "F20",
  "a write keeps a column's kind and zone, and adds no column",
  situation = "A user replaces a raven's column of counts with the result of a division, writes a column of times read in another zone, and adds a column with $<-, as with a data frame.",
  risk = "The column becomes doubles, or takes the other zone, without a word, so that a later step that expects whole counts or times in UTC reads other values; a column added by $<- carries no type.",
  result = "The division's whole doubles are stored as integers, with a message; a fraction is refused. The times are refused, naming both zones, and the table is unchanged. $<- of a new column is refused with r8set(), which adds it, and $<- of NULL with r8drop().",
  code = {
    r <- r8to_raven(data.frame(
      n = c(4L, 6L),
      t = .POSIXct(c(0, 60), tz = "UTC")
    ))
    converted(r$n <- r$n / 2)
    expect_identical(r$n, c(2L, 3L))
    e <- refuses_write(r, r$n <- r$n / 4, "value_problems")
    expect_identical(unique(codes(e)), "not_integer")
    e <- refuses_write(
      r,
      r$t <- .POSIXct(c(0, 60), tz = "America/New_York"),
      "value_problems"
    )
    expect_identical(codes(e), "zone_mismatch")
    refuses_write(r, r$m <- c(1, 2), "column_added_by_write")
    refuses_write(r, r$n <- NULL, "column_removed_by_write")
    expect_identical(names(r8set(r, list(m = c(1, 2)))), c("n", "t", "m"))
  }
)
