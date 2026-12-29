# test-168-writes.R
# ::R8::
# 2026- EDG rtemis.org

# Writes to a table: `$<-`, `[[<-`, and `[<-` replace the cells of columns that
# the table has, each checked against the column's type, which the column
# keeps; `r8set()` replaces a column, keeping its type unless `types` or
# `calc(type = )` states another, and adds a column;
# `r8drop()` removes one. `calc(type = )` gives a computed column its type.
# Each refusal leaves the table as it was.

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

# Asserts that `expr` is refused with the condition of `code`; returns the
# condition.
refuses <- function(expr, code) {
  invisible(expect_error(expr, class = paste0("r8_error_", code)))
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
  expect_match(
    conditionMessage(e),
    "r8set(x, list(i = value), types = list(i = type_character()))",
    fixed = TRUE
  )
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
  expect_true(is_compact(x))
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

test_that("a write keeps a stored type, which r8set() replaces with `types`", {
  d <- data.frame(k = 1:3, x = c(1.5, 2, 3))
  r <- r8to_raven(d, types = list(k = type_integer(min = 0L)))
  r$k <- c(5L, 0L, 2L)
  expect_identical(r8columns(r)$type[[1L]], "integer [0, Inf)")
  e <- refuses_write(r, r$k <- c(-1L, 0L, 2L), "value_problems")
  expect_identical(codes(e), "below_min")
  expect_match(
    conditionMessage(e),
    "r8set(x, list(k = value), types = list(k = type_integer()))",
    fixed = TRUE
  )
  expect_identical(
    codes(refuses_write(r, r$k <- c(NA, 0L, 2L), "value_problems")),
    "missing_value"
  )
  e <- refuses(r8set(r, list(k = c(-1L, NA, 2L))), "value_problems")
  expect_identical(codes(e), c("below_min", "missing_value"))
  s <- r8set(
    r,
    list(k = c(-1L, NA, 2L)),
    types = list(k = type_integer(allow_missing = TRUE))
  )
  expect_identical(r8columns(s)$type[[1L]], "integer or NA")
  expect_identical(r8hash(r8set(r, list(k = r$k))), r8hash(r))
  expect_identical(
    r8hash(r8set(
      r,
      list(k = r$k),
      types = list(k = type_integer(allow_missing = TRUE))
    )),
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
  # A character vector of labels is stored as the column's levels, with a
  # message; a text that names no level is refused at its row.
  s <- r
  converted(s$f <- c("lo", "hi", "lo"))
  expect_identical(s$f, factor(c("lo", "hi", "lo"), levels = c("lo", "hi")))
  e <- refuses_write(r, r$f <- c("lo", "mid", "lo"), "value_problems")
  expect_identical(codes(e), "not_a_level")
  expect_match(conditionMessage(e), "row 2", fixed = TRUE)
  # A factor of the column's type is accepted.
  r$f <- factor(c("hi", "hi", "hi"), levels = c("lo", "hi"))
  expect_identical(levels(r$f), c("lo", "hi"))
})

test_that("r8set() with `types` of a factor of other levels changes the column's type and the hash", {
  r <- kinds()
  more <- factor(as.character(r$f), levels = c("lo", "hi", "mid"))
  refuses(r8set(r, list(f = more)), "value_problems")
  s <- r8set(
    r,
    list(f = more),
    types = list(f = type_factor(c("lo", "hi", "mid"), allow_missing = TRUE))
  )
  expect_identical(levels(s$f), c("lo", "hi", "mid"))
  expect_identical(
    r8columns(s)$type[[6L]],
    "factor {\"lo\", \"hi\", \"mid\"} or NA"
  )
  expect_false(identical(r8hash(s), r8hash(r)))
  back <- r8set(
    s,
    list(f = r$f),
    types = list(f = type_factor(c("lo", "hi"), allow_missing = TRUE))
  )
  expect_identical(r8hash(back), r8hash(r))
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
  # r8set() of a vector keeps the open type.
  s <- r8set(r, list(g = factor(c("z", "y"))))
  expect_identical(r8columns(s)$type[[1L]], "factor of any levels")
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
  # r8set() with `types` changes the zone and leaves the instants.
  tokyo <- .POSIXct(unclass(r$t), tz = "Asia/Tokyo")
  refuses(r8set(r, list(t = tokyo)), "value_problems")
  s <- r8set(
    r,
    list(t = tokyo),
    types = list(t = type_posixct(zone = "Asia/Tokyo", allow_missing = TRUE))
  )
  expect_identical(unclass(s$t)[1:3], unclass(r$t)[1:3])
  expect_identical(r8columns(s)$type[[7L]], "date-time in Asia/Tokyo or NA")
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
        note = type_character(allow_missing = TRUE)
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
    "r8set(x, list(extra = value), types = list(extra = type_character()))",
    fixed = TRUE
  )
  e <- refuses_write(v, v$id <- c(1.5, 2), "value_problems")
  expect_no_match(conditionMessage(e), "r8set(x, list(id", fixed = TRUE)
  v$extra <- c(2, 3)
  expect_identical(v$extra, c(2, 3))
})

test_that("r8set() refuses a column that a closed table's type does not declare", {
  Closed <- declare_in("wr4", {
    new_table_type("Closed", columns = list(a = type_double()), open = FALSE)
  })
  x <- Closed(a = c(1, 2))
  e <- expect_error(
    r8set(x, list(z = c(3, 4))),
    class = "r8_error_value_problems"
  )
  expect_identical(codes(e), "unknown_column")
  expect_identical(r8set(x, list(a = c(3, 4)))$a, c(3, 4))
})

test_that("a write finds its column by a name of any text and any mark of encoding", {
  r <- r8to_raven(stats::setNames(
    data.frame(c(1, 2), c(3, 4), c(5, 6)),
    c("a", "NA", "dos\u00e9")
  ))
  r[["NA"]] <- c(7, 8)
  expect_identical(r[["NA"]], c(7, 8))
  r[["dos\u00e9"]] <- c(9, 10)
  expect_identical(r[["dos\u00e9"]], c(9, 10))
  # The same text marked latin1 names the same column.
  latin1 <- iconv("dos\u00e9", "UTF-8", "latin1")
  expect_identical(Encoding(latin1), "latin1")
  r[[latin1]] <- c(11, 12)
  expect_identical(r[["dos\u00e9"]], c(11, 12))
  expect_identical(names(r), c("a", "NA", "dos\u00e9"))
  # The last of many columns.
  wide <- r8to_raven(as.data.frame(matrix(0, 2L, 1000L)))
  wide$V1000 <- c(1, 2)
  expect_identical(wide$V1000, c(1, 2))
  expect_identical(wide$V999, c(0, 0))
})

test_that("a written column has no unit and no description but its declaration's", {
  r <- r8set(kinds(), unit = c(d = "kg"), description = c(d = "Mass"))
  kept <- r
  m <- expect_message(r$d <- c(1, 2, 3), class = "r8_info_facts_dropped")
  expect_s3_class(m, "r8_types")
  expect_match(
    conditionMessage(m),
    "Replacing the column `d` removed its metadata: the unit, \"kg\"; the description, \"Mass\".",
    fixed = TRUE
  )
  expect_identical(r8columns(r)$unit[[3L]], NA_character_)
  expect_identical(r8columns(r)$description[[3L]], NA_character_)
  # r8set() states them as well, and is silent at verbosity 0.
  expect_message(
    r8set(kept, list(d = c(1, 2, 3))),
    class = "r8_info_facts_dropped"
  )
  expect_no_message(silent <- r8set(kept, list(d = c(1, 2, 3)), verbosity = 0))
  expect_identical(r8columns(silent), r8columns(r))
  expect_match(
    conditionMessage(m),
    "r8set(x, unit = c(\"d\" = \"kg\")",
    fixed = TRUE
  )
  # A fact that the call removes is not listed.
  expect_no_message(
    r8set(kept, list(d = c(1, 2, 3)), unit = c(d = NA), description = c(d = NA))
  )
  # A column that keeps its facts gives no message.
  expect_no_message(
    r8set(
      kept,
      list(d = c(1, 2, 3)),
      unit = c(d = "g"),
      description = c(d = "M")
    )
  )
  expect_no_message(kept$i <- c(4L, 5L, 6L))
  expect_identical(
    r8columns(r)$type[[3L]],
    "double or NA"
  )
})

test_that("a write of cells keeps the unit, the description, and `of`", {
  r <- r8set(
    Raven(dose = c(1, 2, 3), dose_text = c("1", "2", "3")),
    unit = c(dose = "mg"),
    description = c(dose = "Dose given"),
    of = c(dose_text = "dose")
  )
  about <- r8columns(r)
  expect_no_message(r[2, "dose"] <- 5)
  expect_identical(r$dose, c(1, 5, 3))
  expect_identical(r8columns(r), about)
  expect_no_message(r[rule(dose > 2), "dose_text"] <- NA)
  expect_identical(r8columns(r), about)
  expect_identical(r8validate(r), r)
  # A conversion of the column keeps them.
  whole <- expect_no_message(r8set(r, types = list(dose = type_integer())))
  expect_identical(r8columns(whole)$unit, about$unit)
  expect_identical(r8columns(whole)$description, about$description)
  # A conversion of the texts removes `of`; that of a copy, which the message
  # suggests, leaves the texts and their link as they were.
  m <- expect_message(
    r8set(
      r,
      types = list(
        dose_text = type_factor(c("1", "2", "3"), allow_missing = TRUE)
      )
    ),
    class = "r8_info_facts_dropped"
  )
  expect_match(
    conditionMessage(m),
    "to keep the link, convert a copy of `dose_text` in a new column",
    fixed = TRUE
  )
  copied <- r8set(r, list(dose_level = r$dose_text))
  copied <- expect_no_message(
    r8set(
      copied,
      types = list(
        dose_level = type_factor(c("1", "2", "3"), allow_missing = TRUE)
      )
    )
  )
  expect_identical(copied$dose_text, r$dose_text)
  expect_identical(r8columns(copied)$of, c(NA, "dose", NA))
  # A write of the whole column drops them, and `of` of the column that names it;
  # without rows, `x[, j] <- value` is one.
  every <- r
  expect_message(every[, "dose"] <- 5, class = "r8_info_facts_dropped")
  expect_true(all(is.na(r8columns(every)$unit)))
  m <- expect_message(
    r[["dose"]] <- c(7, 8, 9),
    class = "r8_info_facts_dropped"
  )
  expect_match(
    conditionMessage(m),
    "  `dose_text`: its link to `dose`, whose original texts it holds",
    fixed = TRUE
  )
  expect_true(all(is.na(r8columns(r)$of)))
})

test_that("calc(type = ) gives a computed column its type, which later writes keep", {
  r <- Raven(x = c(1.5, 2, 3), k = 1:3)
  s <- r8set(r, list(z = calc(x * 2, type = type_double(min = 0))))
  expect_identical(r8columns(s)$type[[3L]], "double [0, Inf]")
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
  expect_identical(r8columns(m)$type, "double [0, Inf]")
  # A summary that its stated type refuses is a problem of the raven that the
  # summary makes.
  e <- expect_error(
    r8summarize(r, list(m = calc(mean(x) - 9, type = type_double(min = 0)))),
    class = "r8_error_value_problems"
  )
  expect_identical(unique(codes(e)), "below_min")
  expect_match(
    conditionMessage(e),
    "The table has 1 invalid value",
    fixed = TRUE
  )
  mapped <- r8map(r, calc(max(each()), type = type_double(min = 0)))
  expect_identical(r8columns(mapped)$type, rep("double [0, Inf]", 2L))
  # A dry run states it.
  p <- r8dry_run(r8set(r, list(z = calc(x, type = type_double(min = 0)))))
  expect_identical(as.data.frame(p$columns)$type_to[[3L]], "double [0, Inf]")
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
  expect_match(conditionMessage(e), "double [0, Inf]", fixed = TRUE)
  expect_match(conditionMessage(e), "`a` [calc_type_declared]", fixed = TRUE)
  # The dry run refuses what the call refuses, of a computed column and of a
  # vector.
  for (dry in list(
    quote(r8dry_run(r8set(x, list(a = calc(a * 2, type = type_double()))))),
    quote(r8dry_run(r8set(
      x,
      list(a = c(2, 4)),
      types = list(a = type_double())
    ))),
    quote(r8dry_run(r8set(x, types = list(a = type_double()))))
  )) {
    d <- expect_error(eval(dry), class = "r8_error_value_problems")
    expect_identical(codes(d), "calc_type_declared")
  }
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
  result = "The write of the subset's factor is refused, and the table is unchanged. The refusal names the first difference, the levels the column lacks or the levels in another order, and gives factor(x, levels = ) and r8set() with types = , which replaces the column and states its new type. The labels as texts are stored as the column's levels, with a message.",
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
    expect_match(conditionMessage(e), "factor(x, levels = c(", fixed = TRUE)
    s <- r
    converted(s$arm <- as.character(s$arm))
    expect_identical(s$arm, r$arm)
    expect_identical(levels(r$arm), c("placebo", "drug"))
    s <- r8set(
      r,
      list(arm = stats::relevel(r$arm, "drug")),
      types = list(
        arm = type_factor(c("drug", "placebo"), allow_missing = TRUE)
      )
    )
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

scenario(
  "F60",
  "r8set() keeps the type of a column it replaces unless the call states a new one",
  situation = "A user replaces an integer column age with an expression, age + 1, and with a vector of texts, as with a data frame.",
  risk = "The column becomes doubles or texts without a word, so that a later step that reads whole years, or a join on the column, reads another type.",
  result = "The expression of another kind is refused, naming the column's type and the two fixes: age + 1L keeps the integers, and calc(age + 1, type = type_double()) states the new type. The texts are refused with types = list(age = type_character()), which states it; whole doubles are stored as integers with a message, as x$age <- value stores them.",
  code = {
    r <- r8to_raven(data.frame(age = c(40L, 52L)))
    e <- expect_error(
      r8set(r, calcs(age = age + 1)),
      class = "r8_error_value_problems"
    )
    expect_identical(codes(e), "column_type_changed")
    expect_match(
      conditionMessage(e),
      "calc(expr, type = type_double())",
      fixed = TRUE
    )
    expect_error(
      r8dry_run(r8set(r, calcs(age = age + 1))),
      class = "r8_error_value_problems"
    )
    expect_identical(r8set(r, calcs(age = age + 1L))$age, c(41L, 53L))
    expect_identical(
      r8set(r, list(age = calc(age + 1, type = type_double())))$age,
      c(41, 53)
    )
    e <- expect_error(
      r8set(r, list(age = c("a", "b"))),
      class = "r8_error_value_problems"
    )
    expect_match(
      conditionMessage(e),
      "types = list(age = type_character())",
      fixed = TRUE
    )
    expect_identical(
      r8set(
        r,
        list(age = c("a", "b")),
        types = list(age = type_character())
      )$age,
      c("a", "b")
    )
    converted(s <- r8set(r, list(age = c(41, 53))))
    expect_identical(s$age, c(41L, 53L))
    expect_error(
      r8set(r, list(age = 1:2), types = list(other = type_double())),
      class = "r8_error_types_without_vector"
    )
  }
)

test_that("r8set() stores integers of the rows in a double column, and a whole constant in an integer one", {
  r <- r8to_raven(data.frame(dose = c(1.5, 2), n = c(3L, NA), g = c("a", "b")))
  # The columns after the call, with the codes of its messages.
  set <- function(...) {
    said <- character()
    y <- withCallingHandlers(
      r8set(r, calcs(...)),
      r8_conversion = function(m) {
        said <<- c(said, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    list(dose = y[["dose"]], n = y[["n"]], said = paste(said, collapse = ""))
  }
  # %% A double column ----
  y <- set(dose = n)
  expect_identical(y[["dose"]], c(3, NA))
  expect_match(y[["said"]], "[stored_as_double]", fixed = TRUE)
  expect_identical(set(dose = n())[["dose"]], c(2, 2))
  expect_identical(set(dose = if (g == "a") n else 0L)[["dose"]], c(3, 0))
  expect_identical(set(dose = 1)[["said"]], "")
  # %% An integer column ----
  y <- set(n = 1)
  expect_identical(y[["n"]], c(1L, 1L))
  expect_match(y[["said"]], "[stored_as_integer]", fixed = TRUE)
  expect_identical(set(n = -2)[["n"]], c(-2L, -2L))
  expect_identical(set(n = if (g == "a") 1 else 0)[["n"]], c(1L, 0L))
  expect_identical(set(n = 1L)[["said"]], "")
  # %% The refusals, of the call and of its dry run ----
  refused <- function(expr) {
    e <- expect_error(expr, class = "r8_error_value_problems")
    expect_identical(codes(e), "column_type_changed")
    conditionMessage(e)
  }
  expect_match(refused(r8set(r, calcs(dose = 1L))), "`calc(1)`", fixed = TRUE)
  refused(r8dry_run(r8set(r, calcs(dose = 1L))))
  refused(r8set(r, calcs(dose = if (g == "a") 1L else 0L)))
  refused(r8set(r, calcs(n = n / 2)))
  refused(r8set(r, calcs(n = 1.5)))
  # The dry run accepts what the call stores.
  expect_no_error(r8dry_run(r8set(r, calcs(dose = n, n = 1))))
  # A whole constant that no integer holds.
  expect_error(r8set(r, calcs(n = 3e9)), class = "r8_error_value_problems")
})

test_that("a declared column stores the numbers of an expression as a column of a raven does", {
  op <- options(r8.namespace = "writes_numbers")
  on.exit(options(op))
  Doses <- new_table_type(
    "Doses",
    columns = list(dose = type_double(min = 0), visits = type_integer())
  )
  x <- Doses(dose = c(1.5, 2), visits = 3:4)
  y <- converted(r8set(x, calcs(dose = visits, visits = 1)))
  expect_identical(y[["dose"]], c(3, 4))
  expect_identical(y[["visits"]], c(1L, 1L))
  expect_error(
    r8set(x, calcs(dose = visits - 10L)),
    class = "r8_error_value_problems"
  )
})

test_that("r8set(x, types = ) converts a column that no entry of values sets, as its vector given in values does", {
  r <- r8to_raven(data.frame(n = c(1L, NA, 3L), d = c(1, 2, 3)))
  y <- unconverted(r8set(
    r,
    types = list(n = type_double(allow_missing = TRUE))
  ))
  expect_identical(y$n, c(1, NA, 3))
  expect_identical(r8columns(y)$type[[1L]], "double or NA")
  expect_identical(
    y,
    r8set(r, list(n = r$n), types = list(n = type_double(allow_missing = TRUE)))
  )
  # Two columns at once, each in its place.
  z <- r8set(
    r,
    types = list(d = type_integer(), n = type_double(allow_missing = TRUE))
  )
  expect_identical(names(z), c("n", "d"))
  expect_identical(z$d, 1:3)
  expect_length(
    signaled(r8set(r, types = list(d = type_integer()), verbosity = 0)),
    0L
  )
  p <- r8dry_run(r8set(r, types = list(n = type_double(allow_missing = TRUE))))
  ch <- as.data.frame(p$columns)
  expect_identical(ch$type_to[[1L]], "double or NA")
  expect_identical(r$n, c(1L, NA, 3L))
})

test_that("r8set(x, types = ) refuses a type without missing values for a column with some, suggesting its option", {
  r <- r8to_raven(data.frame(n = c(1L, NA, 3L)))
  e <- refuses_write(
    r,
    r8set(r, types = list(n = type_double())),
    "value_problems"
  )
  expect_identical(unique(codes(e)), "missing_value")
  expect_match(
    conditionMessage(e),
    "r8set(r, types = list(n = type_double(allow_missing = TRUE)))",
    fixed = TRUE
  )
  expect_no_match(conditionMessage(e), "list(n = value)", fixed = TRUE)
  expect_error(
    r8dry_run(r8set(r, types = list(n = type_double()))),
    class = "r8_error_value_problems"
  )
})

test_that("r8set(x, types = ) refuses a column of texts converted to numbers, naming r8set_types()", {
  r <- r8to_raven(data.frame(s = c("1", "2")))
  e <- refuses_write(
    r,
    r8set(r, types = list(s = type_double())),
    "value_problems"
  )
  expect_identical(codes(e), "type_mismatch")
  expect_match(conditionMessage(e), "r8set_types()", fixed = TRUE)
  e <- expect_error(
    r8set(r, list(s = r$s), types = list(s = type_double())),
    class = "r8_error_value_problems"
  )
  expect_match(conditionMessage(e), "r8set_types()", fixed = TRUE)
  # Texts that name the levels of a factor are stored as those levels.
  f <- r8set(r, types = list(s = type_factor(levels = c("1", "2"))))
  expect_identical(f$s, factor(c("1", "2")))
})

test_that("r8set(x, types = ) refuses a name of neither a vector of values nor a column of x", {
  r <- r8to_raven(data.frame(n = 1:2))
  e <- expect_error(
    r8set(r, types = list(z = type_double())),
    class = "r8_error_types_without_vector"
  )
  expect_match(
    conditionMessage(e),
    "neither a vector of `values` nor a column of `x`",
    fixed = TRUE
  )
  # A column that a calc() entry sets takes its type from calc(type = ).
  expect_error(
    r8set(r, calcs(n = n * 2L), types = list(n = type_double())),
    class = "r8_error_types_without_vector"
  )
})

test_that("r8set() names the first name of types without a vector, in the order of the call", {
  r <- r8to_raven(data.frame(n = 1:2))
  e <- expect_error(
    r8set(r, types = list(z = type_double(), y = type_double())),
    class = "r8_error_types_without_vector"
  )
  expect_match(conditionMessage(e), "`types` names `z`", fixed = TRUE)
  e <- expect_error(
    r8set(r, types = list(y = type_double(), z = type_double())),
    class = "r8_error_types_without_vector"
  )
  expect_match(conditionMessage(e), "`types` names `y`", fixed = TRUE)
})

test_that("r8set() refuses its arguments in the order of the call", {
  r <- r8to_raven(data.frame(n = 1:2))
  # A fact argument before the computation of a calc() entry.
  expect_error(
    r8set(r, calcs(m = no_column * 2), unit = "a"),
    class = "r8_error_not_column_facts"
  )
  # A fact argument before a `types` that is no list.
  expect_error(
    r8set(r, list(m = 1:2), unit = "a", types = "b"),
    class = "r8_error_not_column_facts"
  )
  expect_error(
    r8set(r, list(m = 1:2), types = "b"),
    class = "r8_error_not_column_types"
  )
  # A name repeated across a vector and a computed column, once the
  # computation names its columns.
  expect_error(
    r8set(r, c(list(m = 1:2), calcs(m = n * 2L))),
    class = "r8_error_name_repeated"
  )
})

test_that("r8set(x, types = ) checks a declared column against its declaration", {
  T1 <- declare_in("wr9", {
    new_table_type("T1", columns = list(a = type_integer()), open = TRUE)
  })
  x <- T1(a = 1:2)
  e <- refuses_write(
    x,
    r8set(x, types = list(a = type_double())),
    "value_problems"
  )
  expect_identical(codes(e), "calc_type_declared")
  expect_identical(r8set(x, types = list(a = type_integer()))$a, 1:2)
})

test_that("x[i, j] <- value writes the cells of named columns, each keeping its type", {
  r <- kinds()
  r[2, "i"] <- 20L
  expect_identical(r$i, c(1L, 20L, 3L))
  r[c(1, 3), c("i", "d")] <- NA
  expect_identical(r$i, c(NA, 20L, NA))
  expect_identical(r$d, c(NA, 2, NA))
  r[, "s"] <- "z"
  expect_identical(r$s, c("z", "z", "z"))
  r[-1, 6L] <- factor(c("hi", "hi"), levels = c("lo", "hi"))
  expect_identical(r$f, factor(c("lo", "hi", "hi"), levels = c("lo", "hi")))
  r[c(TRUE, FALSE, TRUE), "dt"] <- as.Date("2027-01-01")
  expect_identical(r$dt, as.Date(c("2027-01-01", "2026-12-02", "2027-01-01")))
  r[1, "t"] <- .POSIXct(60, tz = "UTC")
  expect_identical(unclass(r$t)[[1L]], 60)
  expect_message(
    r[rule(i > 10L), "l"] <- FALSE,
    class = "r8_info_rule_rows_missing"
  )
  expect_identical(r$l, c(TRUE, FALSE, NA))
  expect_identical(r8columns(r)$type, r8columns(kinds())$type)
})

test_that("x[i, j] <- value stores another storage of numbers with a message, and refuses a fraction at its row", {
  r <- kinds()
  converted(r[2, "i"] <- 7)
  expect_identical(r$i, c(1L, 7L, 3L))
  converted(r[3, "d"] <- 9L)
  expect_identical(r$d, c(1.5, 2, 9))
  expect_identical(r8columns(r)$type, r8columns(kinds())$type)
  e <- refuses_write(r, r[2:3, "i"] <- c(4, 2.5), "value_problems")
  expect_identical(codes(e), "not_integer")
  expect_match(conditionMessage(e), "row 3", fixed = TRUE)
  expect_match(conditionMessage(e), "x[i, \"i\"] <- value", fixed = TRUE)
})

test_that("x[i, j] <- value stores R's NA of either sign in an integer column as NA_integer_", {
  r <- kinds()
  minus_na <- -NA_real_
  expect_true(is.na(minus_na) && !is.nan(minus_na))
  converted(r[2:3, "i"] <- c(minus_na, 5))
  expect_identical(r$i, c(1L, NA, 5L))
  converted(r[1:2, "i"] <- c(NA_real_, 6))
  expect_identical(r$i, c(NA, 6L, 5L))
})

test_that("x[i, j] <- value stores texts that name levels of a factor column, with a message, and refuses a text that names none", {
  r <- kinds()
  converted(r[c(1, 3), "f"] <- c("hi", "hi"))
  expect_identical(r$f, factor(c("hi", "hi", "hi"), levels = c("lo", "hi")))
  expect_identical(r8columns(r)$type, r8columns(kinds())$type)
  # A problem names the row of the table that the cell writes: the first row
  # that a value of one cell writes, and the row of each cell of a longer one.
  e <- refuses_write(r, r[2:3, "f"] <- "hii", "value_problems")
  expect_identical(codes(e), "not_a_level")
  expect_identical(e[["problems"]][["path"]], "/f/1")
  e <- refuses_write(r, r[c(1, 3), "f"] <- c("hi", "hii"), "value_problems")
  expect_identical(e[["problems"]][["path"]], "/f/2")
  expect_match(
    conditionMessage(e),
    "one of the levels \"lo\" or \"hi\"",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "replace \"hii\" with \"hi\"",
    fixed = TRUE
  )
  # R's `[<-.factor` runs first in `x$f[i] <- value`: the text that names no
  # level is NA, with R's warning, before R8 reads the column.
  x <- r
  expect_warning(x$f[1] <- "high", "invalid factor level")
  expect_identical(x$f, factor(c(NA, "hi", "hi"), levels = c("lo", "hi")))
})

test_that("x[i, j] <- value stores a text that names a level of an ordered factor column as that level, with a message", {
  r <- r8to_raven(data.frame(
    g = factor(c("lo", "lo"), levels = c("lo", "hi"), ordered = TRUE)
  ))
  types <- r8columns(r)$type
  converted(r[2, "g"] <- "hi")
  expect_identical(
    r$g,
    factor(c("lo", "hi"), levels = c("lo", "hi"), ordered = TRUE)
  )
  expect_identical(r8columns(r)$type, types)
})

# A raven and a table of a declared type, each with a column `g` of open levels
# that holds the levels "a" and "b", and `n`, which admits missing values.
open_factors <- function(ordered = FALSE) {
  d <- data.frame(
    g = factor(c("a", "b", "a"), levels = c("a", "b"), ordered = ordered)
  )
  d$n <- d$g
  types <- list(
    g = type_factor_open(ordered = ordered),
    n = type_factor_open(ordered = ordered, allow_missing = TRUE)
  )
  Arms <- new_table_type("Arms", columns = types)
  list(
    raven = r8to_raven(d, types = types),
    declared = r8convert(d, type = Arms, verbosity = 0)
  )
}

test_that("x[i, j] <- value writes a column of type_factor_open() in the column's own levels", {
  for (ordered in c(FALSE, TRUE)) {
    for (x in open_factors(ordered)) {
      types <- r8columns(x)$type
      as_g <- function(v) factor(v, levels = c("a", "b"), ordered = ordered)
      converted(x[1, "g"] <- "b")
      expect_identical(x$g, as_g(c("b", "b", "a")))
      converted(x[c(1, 3), "g"] <- c("a", "b"))
      expect_identical(x$g, as_g(c("a", "b", "b")))
      converted(x[2:3, c("g", "n")] <- "a")
      expect_identical(x$g, as_g(c("a", "a", "a")))
      expect_identical(x$n, as_g(c("a", "a", "a")))
      # A factor of the column's levels has its storage.
      x[3, "g"] <- as_g("b")
      expect_identical(x$g, as_g(c("a", "a", "b")))
      x[2, "n"] <- NA
      expect_identical(x$n, as_g(c("a", NA, "a")))
      converted(x[c(1, 3), "n"] <- c(NA, "b"))
      expect_identical(x$n, as_g(c(NA, NA, "b")))
      expect_identical(r8columns(x)$type, types)
    }
  }
})

test_that("x[i, j] <- value refuses a cell outside the levels that a column of type_factor_open() holds", {
  for (x in open_factors()) {
    refused <- function(value, i = 3L) {
      e <- refuses_write(x, x[i, "g"] <- value, "value_problems")
      expect_identical(e[["problems"]][["path"]][[1L]], "/g/2")
      e
    }
    e <- refused("z")
    expect_identical(codes(e), "not_a_level")
    expect_match(conditionMessage(e), "\"a\" or \"b\"", fixed = TRUE)
    # The problem names the row of the one cell that names no level.
    e <- refused(c("b", "z"), c(1L, 3L))
    expect_identical(codes(e), "not_a_level")
    levels_of <- function(value) {
      codes(refuses_write(x, x[3, "g"] <- value, "value_problems"))
    }
    expect_identical(levels_of(factor("b")), "levels_absent")
    expect_identical(
      levels_of(factor("a", levels = c("b", "a"))),
      "levels_order"
    )
    expect_identical(
      levels_of(factor("a", levels = c("a", "b", "c"))),
      "levels_undeclared"
    )
    expect_identical(
      levels_of(factor("a", c("a", "b"), ordered = TRUE)),
      "type_mismatch"
    )
    expect_identical(levels_of(1), "type_mismatch")
    expect_identical(levels_of(NA), "missing_value")
  }
})

test_that("a refused cell of a column of type_factor_open() states the number of its levels where values are withheld", {
  op <- options(r8.show_values = FALSE)
  on.exit(options(op))
  for (x in open_factors()) {
    e <- refuses_write(x, x[1, "g"] <- "z", "value_problems")
    expect_match(conditionMessage(e), "2 levels", fixed = TRUE)
    expect_no_match(conditionMessage(e), "\"[abz]\"")
  }
})

test_that("x[i, j] <- value stores a date or a date-time of integer storage, with a message, and refuses another zone of an open column", {
  r <- kinds()
  converted(r[1, "dt"] <- structure(20454L, class = "Date"))
  expect_identical(r$dt[[1L]], as.Date("2026-01-01"))
  expect_type(unclass(r$dt), "double")
  converted(r[1, "t"] <- .POSIXct(5L, tz = "UTC"))
  expect_identical(unclass(r$t)[[1L]], 5)
  open <- r8to_raven(
    data.frame(t = .POSIXct(c(0, 60), tz = "UTC")),
    types = list(t = type_posixct_open())
  )
  open[2, "t"] <- .POSIXct(120, tz = "UTC")
  expect_identical(unclass(open$t)[[2L]], 120)
  e <- refuses_write(
    open,
    open[1, "t"] <- .POSIXct(1, tz = "Asia/Tokyo"),
    "value_problems"
  )
  expect_identical(codes(e), "zone_mismatch")
  expect_match(conditionMessage(e), "\"UTC\"", fixed = TRUE)
})

test_that("x[i, j] <- value refuses another kind, levels, or zone, and leaves the table", {
  r <- kinds()
  expect_identical(
    codes(refuses_write(r, r[1, "s"] <- 1, "value_problems")),
    "type_mismatch"
  )
  expect_identical(
    codes(refuses_write(r, r[1, "f"] <- factor("hi"), "value_problems")),
    "levels_absent"
  )
  expect_identical(
    codes(refuses_write(
      r,
      r[1, "t"] <- .POSIXct(1, tz = "Asia/Tokyo"),
      "value_problems"
    )),
    "zone_mismatch"
  )
  expect_identical(
    codes(refuses_write(r, r[1, "dt"] <- "2027-01-01", "value_problems")),
    "type_mismatch"
  )
  refuses_write(r, r[1, c("i", "s")] <- 1L, "value_problems")
})

test_that("x[i, j] <- value refuses a column that the table lacks, no columns, a matrix, a value of another length, and rows beyond the table", {
  r <- kinds()
  refuses_write(r, r[1, "new"] <- 1L, "column_added_by_write")
  refuses_write(r, r[1, ] <- 1L, "cells_set_of_table")
  refuses_write(r, r[matrix(TRUE, 3L, 7L)] <- 1L, "cells_set_of_table")
  e <- refuses_write(r, r[1:2, "i"] <- 1:3, "cells_value_length")
  expect_match(conditionMessage(e), "holds 3 values", fixed = TRUE)
  refuses_write(r, r[4, "i"] <- 1L, "index_out_of_range")
  refuses_write(r, r[1, 9] <- 1L, "index_out_of_range")
  refuses_write(r, r[c(NA, TRUE, TRUE), "i"] <- 1L, "condition_missing")
})

test_that("x[i, j] <- value refuses an index that reads a column as a variable, and another error of the index is R's own, from the write's call", {
  r <- Raven(n = c(1L, 2L, 3L), w = c(60, 72, 81))
  e <- refuses_write(r, r[w > 70, "w"] <- 70, "column_name_unquoted")
  expect_match(conditionMessage(e), "rule(w > 70)", fixed = TRUE)
  w <- 1L
  r[w, "w"] <- 70
  expect_identical(r$w, c(70, 72, 81))
  e <- tryCatch(r[stop("mine"), "w"] <- 1, error = identity)
  expect_identical(conditionMessage(e), "mine")
  expect_identical(conditionCall(e)[[1L]], as.name("[<-.r8_table"))
  expect_identical(r$w, c(70, 72, 81))
})

test_that("x[i, j] <- value checks a declared column's type and the table's rules at the rows written", {
  Counts <- declare_in("wr3", {
    new_table_type(
      "Counts",
      columns = list(k = type_integer(min = 0L), n = type_double()),
      rules = list(rule(k < 100L, id = "SMALL"))
    )
  })
  v <- Counts(k = c(1L, 2L, 3L), n = c(0.5, 1, 1.5))
  v[2, "k"] <- 50L
  expect_identical(v$k, c(1L, 50L, 3L))
  expect_s3_class(v, "wr3::Counts")
  e <- refuses_write(v, v[3, "k"] <- -1L, "value_problems")
  expect_identical(codes(e), "below_min")
  expect_match(conditionMessage(e), "row 3", fixed = TRUE)
  expect_no_match(conditionMessage(e), "r8to_raven", fixed = TRUE)
  e <- refuses_write(v, v[1, "k"] <- 200L, "value_problems")
  expect_identical(codes(e), "rule_violation")
  expect_match(conditionMessage(e), "row 1", fixed = TRUE)
  refuses_write(v, v[1, "k"] <- NA, "value_problems")
})

test_that("x[i, j] <- value checks the written rows of a current value, each problem at its row of the table", {
  Tallies <- declare_in("wr5", {
    new_table_type(
      "Tallies",
      columns = list(k = type_integer(), n = type_double()),
      rules = list(rule(k < 100L, id = "SMALL"))
    )
  })
  v <- Tallies(k = 1:10, n = as.double(1:10))
  v[c(5, 8), "k"] <- c(50L, 80L)
  expect_identical(v$k, c(1:4, 50L, 6:7, 80L, 9:10))
  e <- refuses_write(v, v[c(5, 8), "k"] <- c(50L, 200L), "value_problems")
  expect_identical(codes(e), "rule_violation")
  expect_match(conditionMessage(e), "row 8", fixed = TRUE)
  # A row asked for twice is checked once.
  e <- refuses_write(v, v[c(8, 8), "k"] <- 200L, "value_problems")
  expect_identical(codes(e), "rule_violation")
  # The raven's own rules are checked at the written rows.
  r <- r8to_raven(
    data.frame(d1 = as.double(1:10), d2 = 0),
    rules = list(rule(d1 < 100))
  )
  r[3, "d1"] <- 30
  expect_identical(r$d1[[3L]], 30)
  e <- refuses_write(r, r[c(2, 6), "d1"] <- c(20, 600), "value_problems")
  expect_identical(codes(e), "rule_violation")
  expect_match(conditionMessage(e), "row 6", fixed = TRUE)
})

test_that("x[i, j] <- value reads the written cells alone for a NaN of a date or a date-time", {
  skip_without_oracle()
  cells_read <- function() .Call(R8:::wrap__r8_nan_cells_read)
  x <- data.frame(d = as.Date("2026-01-01") + 0:999)
  x$at <- structure(as.double(0:999), class = "r8_civil_datetime")
  r <- r8to_raven(x, verbosity = 0L)
  cells_read()
  r[5L, "d"] <- as.Date("2026-02-01")
  expect_identical(cells_read(), 1L)
  r[c(6L, 9L), "d"] <- as.Date(c("2026-02-01", NA))
  expect_identical(cells_read(), 2L)
  r[5L, "at"] <- x$at[[8L]]
  expect_identical(cells_read(), 1L)
  expect_message(r[7L, "d"] <- as.Date(NaN), "a NaN stored as missing")
  # A `NaN` among the written cells has the column read, to store it as `NA`.
  expect_gte(cells_read(), 1000L)
  expect_identical(is.nan(unclass(r$d)), rep(FALSE, 1000L))
  expect_identical(which(is.na(r$d)), c(7L, 9L))
})

test_that("x[i, j] <- value checks every row of a unique column, which the written value may repeat", {
  Ids <- declare_in("wr6", {
    new_table_type(
      "Ids",
      columns = list(
        id = column(type_integer(), unique = TRUE),
        n = type_double()
      )
    )
  })
  v <- Ids(id = 1:5, n = as.double(1:5))
  v[2, "id"] <- 20L
  expect_identical(v$id, c(1L, 20L, 3:5))
  e <- refuses_write(v, v[4, "id"] <- 1L, "value_problems")
  expect_identical(codes(e), "not_unique")
  # A unique column that the write leaves keeps the written rows alone.
  v[4, "n"] <- 40
  expect_identical(v$n, c(1, 2, 3, 40, 5))
})

test_that("every write refuses a table made under another declaration of its type, naming declaration_changed", {
  Doses <- declare_in("wr7", {
    new_table_type("Doses", columns = list(k = type_integer()))
  })
  v <- Doses(k = 1:3)
  declare_in("wr7", {
    new_table_type(
      "Doses",
      columns = list(k = type_integer()),
      rules = list(rule(k < 2L))
    )
  })
  # The value hashes no more, so the refusal leaves it identical, unhashed.
  before <- v
  e <- refuses(v[1, "k"] <- 0L, "value_problems")
  expect_identical(codes(e), "declaration_changed")
  e <- refuses(v$k <- 0:2, "value_problems")
  expect_identical(codes(e), "declaration_changed")
  e <- refuses(r8set(v, list(k = 0:2)), "value_problems_argument")
  expect_identical(codes(e), "declaration_changed")
  expect_identical(v, before)
})

scenario(
  "F62",
  "x[i, j] <- value writes the cells of named columns and keeps each column's type",
  situation = "A user corrects data as in a data frame: r[2, \"age\"] <- 51L for one cell, r[r$site == \"B\", c(\"sbp\", \"dbp\")] <- NA for the rows of one site, and r[1, \"arm\"] <- \"drug\" and r[2, \"arm\"] <- \"drugs\" for a factor.",
  risk = "R's assignment changes a column's kind to fit the value, so a number written to a text column becomes the text \"1\"; a label that is no level becomes NA with a warning, a text written to a date column is parsed without a word, and a value that breaks a range or a rule enters the table.",
  result = "The cells are written, and each column keeps its type: a missing value fits any column, whole doubles for an integer column are stored as integers, and a text that names a level of a factor column as that level, each with a message. A text that names no level is refused with the levels and the nearest one; a value of another kind or a date-time of another zone is refused, naming the column's type; a cell outside the column's range or a rule is refused at its row, and the table is unchanged. A column that the table lacks names r8set(), and x[i, ] <- value names the columns to write.",
  code = {
    r <- r8to_raven(data.frame(
      site = c("A", "B", "B"),
      age = c(50L, 61L, 47L),
      sbp = c(120, 135, 128),
      dbp = c(80, 85, 82),
      arm = factor(c("placebo", "drug", "drug"), levels = c("placebo", "drug"))
    ))
    r[2, "age"] <- 51L
    expect_identical(r$age, c(50L, 51L, 47L))
    r[r$site == "B", c("sbp", "dbp")] <- NA
    expect_identical(r$sbp, c(120, NA, NA))
    expect_identical(r$dbp, c(80, NA, NA))
    converted(r[3, "age"] <- 48)
    expect_identical(r$age, c(50L, 51L, 48L))
    converted(r[1, "arm"] <- "drug")
    expect_identical(
      r$arm,
      factor(c("drug", "drug", "drug"), levels = c("placebo", "drug"))
    )
    e <- refuses_write(r, r[2, "arm"] <- "drugs", "value_problems")
    expect_identical(codes(e), "not_a_level")
    expect_match(conditionMessage(e), "\"placebo\" or \"drug\"", fixed = TRUE)
    expect_match(
      conditionMessage(e),
      "replace \"drugs\" with \"drug\"",
      fixed = TRUE
    )
    refuses_write(r, r[1, "site"] <- 1, "value_problems")
    refuses_write(r, r[1, "bmi"] <- 22, "column_added_by_write")
    refuses_write(r, r[1, ] <- NA, "cells_set_of_table")
  }
)
