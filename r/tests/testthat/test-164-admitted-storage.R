# test-164-admitted-storage.R
# ::R8::
# 2026- EDG rtemis.org

# Types that declare another storage of a value: `type_integer(whole_doubles =
# TRUE)` stores a double of whole numbers as integers, `type_double(integers =
# TRUE)` stores integers as doubles, and `type_posixct(round_to_microsecond =
# TRUE)` reads a date-time below the microsecond as the nearest microsecond,
# each without a message, since the declaration states the change. Each flag
# is checked at construction, at a field's write, at a typed argument, at a
# result, in a vector, and in a table's column, with its refusals, its IR, its
# print, and the code that R8 generates.
# spec: R8/class-system#validation

admitting <- function(ns) {
  declare_in(ns, {
    list(
      P = new_struct(
        "P",
        fields = list(
          n = type_integer(min = 0L, whole_doubles = TRUE),
          o = type_vec(type_option(type_integer(whole_doubles = TRUE))),
          d = type_double(integers = TRUE),
          v = type_vec(type_integer(whole_doubles = TRUE)),
          t = type_posixct(zone = "UTC", round_to_microsecond = TRUE),
          a = type_posixct_open(round_to_microsecond = TRUE)
        )
      ),
      Q = new_struct(
        "Q",
        fields = list(
          n = type_integer(min = 0L),
          d = type_double(),
          t = type_posixct(zone = "UTC")
        )
      ),
      Tb = new_table_type(
        "Tb",
        columns = list(
          k = column(type_integer(whole_doubles = TRUE)),
          x = column(type_double(integers = TRUE)),
          t = column(type_posixct(zone = "UTC", round_to_microsecond = TRUE))
        )
      )
    )
  })
}

# A date-time 2.5 microseconds after `base`, below the microsecond, and its
# value rounded to the nearest microsecond, a tie to the even count.
below_us <- function(base = 1704164645) {
  .POSIXct(base + 2.5e-6, tz = "UTC")
}
rounded_us <- function(x) {
  .POSIXct(round(unclass(x) * 1e6) / 1e6, tz = attr(x, "tzone"))
}

p_fields <- function(...) {
  modifyList(
    list(
      n = 3,
      o = c(1, NA),
      d = 2L,
      v = c(1, 2),
      t = below_us(),
      a = .POSIXct(1 + 1.5e-6, tz = "Asia/Tokyo")
    ),
    list(...)
  )
}

test_that("a declared storage is stored without a message at construction", {
  t <- admitting("as1")
  x <- unconverted(do.call(t[["P"]], p_fields()))
  expect_identical(x$n, 3L)
  expect_identical(x$o, c(1L, NA))
  expect_identical(x$d, 2)
  expect_identical(x$v, c(1L, 2L))
  expect_identical(unclass(x$t), unclass(rounded_us(below_us())))
  expect_identical(as.numeric(x$t), 1704164645.000002)
  # A date-time of an open zone keeps its zone and is rounded.
  expect_identical(attr(x$a, "tzone"), "Asia/Tokyo")
  expect_identical(as.numeric(x$a), 1.000002)
  # `-0` is stored as `0L`.
  expect_identical(unconverted(do.call(t[["P"]], p_fields(n = -0)))$n, 0L)
  # The same values in their stored forms make the same value.
  y <- do.call(
    t[["P"]],
    p_fields(
      n = 3L,
      o = c(1L, NA),
      d = 2,
      v = 1:2,
      t = rounded_us(below_us()),
      a = .POSIXct(1.000002, tz = "Asia/Tokyo")
    )
  )
  expect_identical(r8hash(x), r8hash(y))
  expect_true(r8equal(x, y))
})

test_that("a type without the flag reports the storage and refuses the date-time", {
  t <- admitting("as2")
  Q <- t[["Q"]]
  lines <- conversion_lines(Q(n = 3, d = 2L, t = .POSIXct(1, tz = "UTC")))[[
    "lines"
  ]]
  expect_identical(
    lines,
    c(
      "  `n`: a whole double stored as an integer [stored_as_integer]",
      "  `d`: an integer stored as a double [stored_as_double]"
    )
  )
  expect_error(
    Q(n = 3L, d = 2, t = below_us()),
    "not_microsecond",
    class = "r8_error_value_problems"
  )
})

test_that("whole_doubles admits whole numbers in range and nothing else", {
  t <- admitting("as3")
  P <- t[["P"]]
  # A number that is not whole is no integer, and a whole number beyond the
  # range of an integer is out of range, as in every host.
  for (bad in list(3.5, Inf, -Inf, NaN)) {
    expect_error(
      do.call(P, p_fields(n = bad)),
      "not_integer",
      class = "r8_error_value_problems",
      info = format(bad)
    )
  }
  for (bad in list(2147483648, -2147483648)) {
    expect_error(
      do.call(P, p_fields(n = bad)),
      "out_of_range",
      class = "r8_error_value_problems",
      info = format(bad)
    )
  }
  # The number out of range is shown as given: a double that 64 bits do not
  # hold as the double, and one that they hold by its digits.
  shown <- list(
    list(n = 1e30, text = "1e+30"),
    list(n = -1e30, text = "-1e+30"),
    list(n = 2^62, text = "4611686018427387904")
  )
  for (x in shown) {
    e <- tryCatch(do.call(P, p_fields(n = x$n)), error = identity)
    expect_identical(
      strsplit(conditionMessage(e), "\n", fixed = TRUE)[[1]][-1L],
      c(
        "  `n` [out_of_range]",
        "    Expected: an integer from -2147483647 to 2147483647",
        paste0("    Received: ", x$text)
      ),
      info = x$text
    )
  }
  # A missing value is admitted where the type admits one, and refused
  # elsewhere.
  expect_error(
    do.call(P, p_fields(n = NA_real_)),
    "na_value",
    class = "r8_error_value_problems"
  )
  # The bounds hold for the stored integer.
  expect_error(
    do.call(P, p_fields(n = -1)),
    "below_min",
    class = "r8_error_value_problems"
  )
  expect_error(
    do.call(P, p_fields(v = c(1, 2.5))),
    "not_integer",
    class = "r8_error_value_problems"
  )
  # A NaN other than `NA` is no integer, and no missing item.
  expect_error(
    do.call(P, p_fields(v = c(1, NaN))),
    "not_integer",
    class = "r8_error_value_problems"
  )
})

test_that("a field's write stores the declared storage without a message", {
  t <- admitting("as4")
  x <- do.call(t[["P"]], p_fields())
  unconverted(x$n <- 7)
  expect_identical(x$n, 7L)
  unconverted(x$d <- 5L)
  expect_identical(x$d, 5)
  unconverted(x$t <- below_us(1))
  expect_identical(as.numeric(x$t), 1.000002)
  expect_error(x$n <- 7.5, class = "r8_error_value_problems")
})

test_that("a typed argument, its default, and a result store the declared storage", {
  f <- declare_in("as5", {
    new_function(
      function(
        n = arg(type_integer(min = 0L, whole_doubles = TRUE), 1),
        v = arg(type_vec(type_integer(whole_doubles = TRUE)), c(1, 2)),
        d = arg(type_vec(type_double(integers = TRUE)), 1L),
        t = arg(type_posixct(zone = "UTC", round_to_microsecond = TRUE))
      ) {
        list(n = n, v = v, d = d, t = t)
      },
      name = "f"
    )
  })
  # A default of the type's other storage is stored in the declaration.
  expect_identical(formals(f)[["n"]], 1L)
  expect_identical(formals(f)[["v"]], c(1L, 2L))
  expect_identical(formals(f)[["d"]], 1)
  r <- unconverted(f(2, c(3, 4), 5:6, t = below_us()))
  expect_identical(
    r[c("n", "v", "d")],
    list(n = 2L, v = c(3L, 4L), d = c(5, 6))
  )
  expect_identical(as.numeric(r$t), 1704164645.000002)
  expect_error(
    f(2.5, t = below_us()),
    class = "r8_error_value_problems_argument"
  )
  g <- declare_in("as5", {
    new_function(
      function(x = arg(type_double())) x,
      name = "g",
      return_type = type_integer(whole_doubles = TRUE)
    )
  })
  expect_identical(unconverted(g(4)), 4L)
  expect_error(g(4.5), class = "r8_error")
})

test_that("a table's column stores the declared storage without a message", {
  t <- admitting("as6")
  tb <- unconverted(
    t[["Tb"]](
      k = c(1, 2),
      x = 1:2,
      t = c(below_us(), below_us(2))
    )
  )
  expect_identical(tb$k, c(1L, 2L))
  expect_identical(tb$x, c(1, 2))
  expect_identical(as.numeric(tb$t), c(1704164645.000002, 2.000002))
})

test_that("a tie of microseconds goes to the even count, as R's round()", {
  t <- admitting("as7")
  P <- t[["P"]]
  # 1.5 and 2.5 microseconds after the second: both round to 2.
  for (offset in c(1.5e-6, 2.5e-6)) {
    given <- .POSIXct(1 + offset, tz = "UTC")
    x <- do.call(P, p_fields(t = given))
    expect_identical(as.numeric(x$t), 1.000002, info = format(offset))
    expect_identical(unclass(x$t), unclass(rounded_us(given)))
  }
})

test_that("the flags are members of the IR, printed, and generated", {
  t <- admitting("as8")
  ir <- R8:::type_ir(t[["P"]])
  types <- lapply(ir[["fields"]], `[[`, "type")
  expect_true(types[[1L]][["whole_doubles"]])
  expect_true(types[[3L]][["integers"]])
  expect_true(types[[5L]][["round_to_microsecond"]])
  expect_true(types[[6L]][["round_to_microsecond"]])
  # A type without a flag writes no member.
  q <- lapply(R8:::type_ir(t[["Q"]])[["fields"]], `[[`, "type")
  expect_null(q[[1L]][["whole_doubles"]])
  expect_null(q[[2L]][["integers"]])
  expect_null(q[[3L]][["round_to_microsecond"]])
  expect_identical(
    format(type_integer(min = 0L, whole_doubles = TRUE)),
    "<r8 field type> integer [0, Inf), whole doubles admitted"
  )
  expect_identical(
    format(type_double(nan = TRUE, integers = TRUE)),
    "<r8 field type> double or NaN, integers admitted"
  )
  expect_identical(
    format(type_posixct(zone = "UTC", round_to_microsecond = TRUE)),
    "<r8 field type> date-time in UTC, rounded to the microsecond"
  )
  expect_identical(
    format(type_posixct_open(round_to_microsecond = TRUE)),
    "<r8 field type> date-time in any zone, rounded to the microsecond"
  )
  # The generator writes each flag in the declaration's lines.
  declare_in("as8_written", {
    W <- new_struct(
      "W",
      fields = list(
        i = type_integer(min = 0L, whole_doubles = TRUE),
        d = type_double(integers = TRUE),
        t = type_posixct(zone = "UTC", round_to_microsecond = TRUE),
        o = type_posixct_open(round_to_microsecond = TRUE)
      )
    )
  })
  text <- paste(R8:::declaration_lines("W", "as8_written"), collapse = "\n")
  for (part in c(
    "i = R8::type_integer(min = 0L, whole_doubles = TRUE)",
    "d = R8::type_double(integers = TRUE)",
    "t = R8::type_posixct(zone = \"UTC\", round_to_microsecond = TRUE)",
    "o = R8::type_posixct_open(round_to_microsecond = TRUE)"
  )) {
    expect_match(text, part, fixed = TRUE)
  }
})

test_that("a value made under a flag reads back from JSON", {
  t <- admitting("as9")
  x <- do.call(t[["P"]], p_fields())
  y <- r8from_json(t[["P"]], r8to_json(x))
  expect_true(r8equal(x, y))
  expect_identical(r8hash(x), r8hash(y))
})

test_that("a flag is TRUE or FALSE", {
  for (bad in list(NA, "yes", c(TRUE, FALSE), 1L)) {
    expect_error(type_integer(whole_doubles = bad), class = "r8_error")
    expect_error(type_double(integers = bad), class = "r8_error")
    expect_error(type_posixct(round_to_microsecond = bad), class = "r8_error")
    expect_error(
      type_posixct_open(round_to_microsecond = bad),
      class = "r8_error"
    )
  }
})

test_that("a refusal of R8's own argument suggests no change to its type", {
  e <- tryCatch(type_integer(whole_doubles = NA), error = identity)
  expect_s3_class(e, "r8_error_value_problems_argument")
  expect_identical(e$problems$code, "na_value")
  expect_no_match(conditionMessage(e), "type_option()", fixed = TRUE)
  e <- tryCatch(type_double(min = NaN), error = identity)
  expect_identical(e$problems$code, "nan_value")
  expect_no_match(conditionMessage(e), "nan = TRUE", fixed = TRUE)
})

test_that("R8's own arguments of one number admit the other storage", {
  # spec: R8/class-system#changes-to-the-stored-form-and-their-messages
  d <- data.frame(a = c(1, 2))
  rules <- list(rule(a > 0))
  unconverted(r8check(d, rules = rules, limit = 5))
  expect_identical(unconverted(type_integer(min = 1)), type_integer(min = 1L))
  expect_identical(unconverted(type_double(min = 0L)), type_double(min = 0))
  expect_identical(
    unconverted(type_integer(values = c(1, 2))),
    type_integer(values = 1:2)
  )
  expect_error(
    r8check(d, rules = rules, limit = 2.5),
    class = "r8_error_value_problems_argument"
  )
})
