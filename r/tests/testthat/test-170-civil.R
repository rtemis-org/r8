# test-170-civil.R
# ::R8::
# 2026- EDG rtemis.org

# Civil date-times: `type_civil_datetime()`, a calendar date and a time of day
# without a zone, held in R as the class `r8_civil_datetime`, a double of whole
# microseconds from the civil reading 1970-01-01 00:00:00; the conversions
# `r8as_civil()`, `r8as_instant()`, and `r8with_zone()`, which take a zone of
# the IANA database; the methods of the class; and the field, argument, column,
# document, hash, rule, and print of a civil date-time.

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

civil <- function(...) r8as_civil(c(...))

# Four readings, one missing; the second is skipped by New York's clocks.
visits <- function() {
  civil(
    "2024-03-10 01:00",
    "2024-03-10 02:30",
    NA,
    "2024-07-01 12:00:00.5"
  )
}

test_that("type_civil_datetime() declares a field type of its own", {
  ty <- type_civil_datetime()
  expect_identical(unclass(ty), list(kind = "civil_datetime"))
  expect_output(print(ty), "civil date-time", fixed = TRUE)
  Type <- declare_in(
    "civ_t1",
    new_table_type(
      "T",
      columns = list(seen = type_civil_datetime(allow_missing = TRUE))
    )
  )
  expect_output(print(r8schema(Type)), "seen: civil date-time or NA")
})

test_that("r8as_civil() reads text, with a space or T, seconds, and a fraction", {
  x <- r8as_civil(c(
    a = "2026-01-31 10:00",
    b = "2026-07-01T08:30:00.5",
    c = NA,
    d = "1969-12-31 23:59:59.999999"
  ))
  expect_s3_class(x, "r8_civil_datetime")
  expect_identical(typeof(x), "double")
  expect_identical(names(x), c("a", "b", "c", "d"))
  expect_identical(
    unname(unclass(x)),
    c(1769853600e6, 1782894600.5e6, NA, -1)
  )
  expect_identical(
    format(x),
    c(
      a = "2026-01-31 10:00:00",
      b = "2026-07-01 08:30:00.5",
      c = NA,
      d = "1969-12-31 23:59:59.999999"
    )
  )
  expect_identical(r8as_civil(x), x)
  expect_identical(
    r8as_civil(character()),
    structure(double(), class = "r8_civil_datetime")
  )
})

test_that("r8as_civil() refuses a text that reads as no civil date-time, with its position and count", {
  for (bad in c(
    "2026-02-30 10:00",
    "2026-01-31",
    "2026-01-31 24:00",
    "2026-01-31 10:00Z",
    "2026-01-31 10:00:00+01:00",
    "2026-01-31 10:00:00.1234567"
  )) {
    refuses(r8as_civil(bad), "civil_text_invalid")
  }
  e <- refuses(
    r8as_civil(c("2026-01-01 00:00", "x", NA, "y")),
    "civil_text_invalid"
  )
  expect_match(conditionMessage(e), "`x[2]` is \"x\"", fixed = TRUE)
  expect_match(conditionMessage(e), "2 texts of `x` are refused", fixed = TRUE)
  e <- refuses(
    r8as_civil("2026-01-31 10:00", zone = "UTC"),
    "zone_not_applicable"
  )
  expect_match(conditionMessage(e), "r8as_civil(x)", fixed = TRUE)
  refuses(r8as_civil(visits(), zone = "UTC"), "zone_not_applicable")
  for (x in list(
    1,
    as.Date("2026-01-31"),
    factor("a"),
    list("2026-01-31 10:00")
  )) {
    refuses(r8as_civil(x), "not_civil_source")
  }
})

test_that("r8as_civil() reads instants as the clocks of a zone show them", {
  # 23:30 in UTC is 08:30 of the next day in Tokyo.
  x <- .POSIXct(c(a = 1719876600, b = NA), tz = "UTC")
  expect_identical(
    format(r8as_civil(x, zone = "Asia/Tokyo")),
    c(a = "2024-07-02 08:30:00", b = NA)
  )
  expect_identical(
    format(r8as_civil(x)),
    c(a = "2024-07-01 23:30:00", b = NA)
  )
  tokyo <- r8with_zone(x, "Asia/Tokyo")
  expect_identical(r8as_civil(tokyo), r8as_civil(x, zone = "Asia/Tokyo"))
  # An instant between two microseconds is refused, or rounded with a message.
  between <- .POSIXct(c(0.0000014, 0.0000025, 1), tz = "UTC")
  e <- refuses(r8as_civil(between), "value_problems_argument")
  expect_identical(e$problems$code, "not_microsecond")
  expect_match(conditionMessage(e), "`r8as_civil()`", fixed = TRUE)
  m <- expect_message(
    y <- r8as_civil(between, round_to_microsecond = TRUE),
    class = "r8_conversion"
  )
  expect_identical(unclass(y), c(1, 2, 1e6))
  expect_identical(m$changes$code, "datetime_rounded")
  expect_no_message(
    r8as_civil(between, round_to_microsecond = TRUE, verbosity = 0)
  )
  expect_no_message(r8as_civil(between[3], round_to_microsecond = TRUE))
  e <- refuses(r8as_civil(.POSIXct(0, tz = "")), "zone_required")
  expect_match(conditionMessage(e), "zone = \"UTC\"", fixed = TRUE)
  refuses(
    r8as_civil(structure(0, class = c("POSIXct", "POSIXt"))),
    "zone_required"
  )
  e <- refuses(r8as_civil(x, zone = "Asia/Tokio"), "zone_unknown")
  expect_match(
    conditionMessage(e),
    "r8as_civil(x, zone = \"Asia/Tokyo\")",
    fixed = TRUE
  )
  expect_match(conditionMessage(e), "NULL for the zone of `x`", fixed = TRUE)
  # The zone of the values, outside the IANA database, is refused with the
  # two repairs; the argument `zone` replaces it.
  tokio <- .POSIXct(0, tz = "Asia/Tokio")
  e <- refuses(r8as_civil(tokio), "zone_unknown")
  expect_match(conditionMessage(e), "IANA time zone database 20", fixed = TRUE)
  expect_match(
    conditionMessage(e),
    "r8as_instant(r8as_civil(tokio, zone = \"UTC\"), zone = \"Asia/Tokyo\")",
    fixed = TRUE
  )
  expect_identical(
    unclass(r8as_civil(tokio, zone = "UTC")),
    unclass(r8as_civil("1970-01-01 00:00:00"))
  )
  for (zone in list(NA_character_, c("UTC", "UTC"), 9)) {
    refuses(r8as_civil(x, zone = zone), "value_problems_argument")
  }
})

test_that("r8as_instant() reads civil date-times in a zone and refuses a skipped or repeated reading", {
  x <- civil(a = "2024-07-01 12:00", b = NA)
  i <- r8as_instant(x, zone = "America/New_York")
  expect_s3_class(i, "POSIXct")
  expect_identical(attr(i, "tzone"), "America/New_York")
  expect_identical(unclass(i)[[1]], 1719849600)
  expect_identical(names(i), c("a", "b"))
  expect_true(is.na(i[[2]]))
  expect_identical(r8as_civil(i), x)
  # 02:30 is skipped on 2024-03-10 and 01:30 repeated on 2024-11-03.
  e <- refuses(
    r8as_instant(
      civil("2024-03-10 01:00", "2024-03-10 02:30"),
      zone = "America/New_York"
    ),
    "reading_skipped"
  )
  expect_match(
    conditionMessage(e),
    "`x[2]` is 2024-03-10 02:30:00",
    fixed = TRUE
  )
  expect_match(conditionMessage(e), "-05:00", fixed = TRUE)
  expect_match(conditionMessage(e), "-04:00", fixed = TRUE)
  e <- refuses(
    r8as_instant(civil("2024-11-03 01:30"), zone = "America/New_York"),
    "reading_repeated"
  )
  expect_match(conditionMessage(e), "-04:00", fixed = TRUE)
  e <- refuses(
    r8as_instant(
      civil("2024-03-10 02:30", "2024-03-10 02:45"),
      zone = "America/New_York"
    ),
    "reading_skipped"
  )
  expect_match(conditionMessage(e), "2 values of `x` are refused", fixed = TRUE)
  # Every reading has one instant in UTC.
  expect_identical(
    unclass(r8as_instant(civil("2024-03-10 02:30"), zone = "UTC"))[[1]],
    1710037800
  )
  e <- refuses(r8as_instant(x, zone = NULL), "zone_required")
  expect_match(
    conditionMessage(e),
    "r8as_instant(x, zone = \"UTC\")",
    fixed = TRUE
  )
  refuses(r8as_instant(x, zone = "Mars/Olympus"), "zone_unknown")
  e <- refuses(
    r8as_instant(.POSIXct(0, tz = "UTC"), zone = "UTC"),
    "not_civil_datetime"
  )
  expect_match(
    conditionMessage(e),
    "r8as_civil(.POSIXct(0, tz = \"UTC\"), zone = ",
    fixed = TRUE
  )
  refuses(r8as_instant("2024-07-01 12:00", zone = "UTC"), "not_civil_datetime")
})

test_that("r8with_zone() gives the same instants with another zone", {
  x <- .POSIXct(c(a = 1719876600, b = NA), tz = "UTC")
  tokyo <- r8with_zone(x, "Asia/Tokyo")
  expect_identical(attr(tokyo, "tzone"), "Asia/Tokyo")
  expect_identical(
    unclass(unname(tokyo)),
    unclass(unname(x)),
    ignore_attr = TRUE
  )
  expect_identical(as.numeric(tokyo), as.numeric(x))
  expect_identical(names(tokyo), c("a", "b"))
  expect_identical(attr(r8with_zone(x, NULL), "tzone"), "")
  expect_identical(attr(x, "tzone"), "UTC")
  # Instants in a zone outside the IANA database take a zone of it.
  tokio <- .POSIXct(c(0, 1), tz = "Asia/Tokio")
  expect_identical(
    attr(r8with_zone(tokio, "Asia/Tokyo"), "tzone"),
    "Asia/Tokyo"
  )
  expect_identical(as.numeric(r8with_zone(tokio, "Asia/Tokyo")), c(0, 1))
  expect_identical(attr(r8with_zone(tokio, NULL), "tzone"), "")
  # The clock times that the instants show in UTC, read in a zone of it.
  expect_identical(
    as.numeric(r8as_instant(
      r8as_civil(tokio, zone = "UTC"),
      zone = "Asia/Tokyo"
    )),
    c(0, 1) - 9 * 3600
  )
  e <- refuses(r8with_zone(x, "Asia/Tokio"), "zone_unknown")
  expect_match(
    conditionMessage(e),
    "r8with_zone(x, zone = \"Asia/Tokyo\")",
    fixed = TRUE
  )
  e <- refuses(r8with_zone(visits(), "UTC"), "not_posixct")
  expect_match(
    conditionMessage(e),
    "r8as_instant(visits(), zone = ",
    fixed = TRUE
  )
})

test_that("the methods of the class keep it through subsetting, combination, and order", {
  x <- visits()
  expect_s3_class(x[2:3], "r8_civil_datetime")
  expect_identical(format(x[[4]]), "2024-07-01 12:00:00.5")
  expect_identical(format(c(x[1], x[4])), format(x[c(1, 4)]))
  expect_identical(c(x[1], NA)[[2]], x[[3]])
  expect_identical(format(rep(x[1], 2)), rep("2024-03-10 01:00:00", 2))
  expect_identical(length(unique(c(x, x))), 4L)
  expect_identical(format(sort(x)), format(x[c(1, 2, 4)]))
  expect_identical(order(x), c(1L, 2L, 4L, 3L))
  expect_identical(format(rev(x)), rev(format(x)))
  expect_identical(x[1] < x[2], TRUE)
  expect_identical(x == x[1], c(TRUE, FALSE, NA, FALSE))
  expect_identical(format(max(x, na.rm = TRUE)), "2024-07-01 12:00:00.5")
  expect_identical(format(range(x, na.rm = TRUE)), format(x[c(1, 4)]))
  expect_identical(
    as.Date(x),
    as.Date(c("2024-03-10", "2024-03-10", NA, "2024-07-01"))
  )
  expect_identical(as.Date(civil("1969-12-31 23:00")), as.Date("1969-12-31"))
  expect_identical(as.character(x), unname(format(x)))
  expect_false(is.numeric(x))
  expect_identical(
    as.POSIXct(x[1], tz = "UTC"),
    .POSIXct(1710032400, tz = "UTC")
  )
  refuses(as.POSIXct(x[1]), "zone_required")
  d <- data.frame(seen = x)
  expect_identical(d$seen, x)
  expect_output(print(x), "2024-07-01 12:00:00.5", fixed = TRUE)
  expect_output(print(x[0]), "<r8_civil_datetime[0]>", fixed = TRUE)
  y <- x
  y[3] <- x[1]
  expect_identical(y[[3]], x[[1]])
  y[[1]] <- NA
  expect_true(is.na(unclass(y)[[1]]))
  expect_identical(class(y), "r8_civil_datetime")
  # A replacement and c() take civil date-times or NA, and refuse instants
  # and text.
  e <- refuses(y[1] <- .POSIXct(0, tz = "UTC"), "not_civil_datetime")
  expect_match(conditionMessage(e), "r8as_civil(", fixed = TRUE)
  e <- refuses(y[1] <- "2024-01-01 00:00", "not_civil_datetime")
  expect_match(conditionMessage(e), "r8as_civil(", fixed = TRUE)
  expect_identical(y, {
    z <- x
    z[3] <- x[1]
    z[[1]] <- NA
    z
  })
  refuses(c(x, 1), "not_civil_datetime")
  for (op in list(
    function() x + 1,
    function() x - x,
    function() -x,
    function() sum(x),
    function() mean(x),
    function() round(x),
    function() abs(x)
  )) {
    refuses(op(), "operator_of_civil")
  }
})

test_that("a function over the values of civil date-times, and a new length, keep the class", {
  x <- stats::setNames(visits(), c("a", "b", "c", "d"))
  expect_identical(
    as.list(x),
    list(a = x[[1]], b = x[[2]], c = x[[3]], d = x[[4]])
  )
  expect_identical(as.list(x[0]), stats::setNames(list(), character()))
  expect_identical(sapply(x, format), format(x))
  refuses(lapply(x, function(v) v + 1), "operator_of_civil")
  y <- visits()
  length(y) <- 5L
  expect_identical(y, c(visits(), NA))
  length(y) <- 2L
  expect_identical(y, visits()[1:2])
})

test_that("a field, a vector, and an option keep civil date-times as given", {
  S <- declare_in("civ_s1", {
    new_struct(
      "S",
      fields = list(
        t = type_civil_datetime(),
        v = type_vec(type_civil_datetime(allow_missing = TRUE)),
        o = field(type_civil_datetime(allow_missing = TRUE), default = NA)
      )
    )
  })
  x <- visits()
  s <- S(t = x[1], v = x)
  expect_identical(s$t, x[1])
  expect_identical(s$v, x)
  expect_identical(s$o, structure(NA_real_, class = "r8_civil_datetime"))
  for (v in list(x[0], x[c(3, 3)])) {
    expect_identical(S(t = x[1], v = v)$v, v)
  }
  expect_output(print(s), "civil_datetime[4]", fixed = TRUE)
  expect_true(r8equal(s, S(t = x[1], v = x)))
  expect_false(r8equal(s, S(t = x[2], v = x)))
  expect_identical(r8hash(s), r8hash(S(t = x[1], v = x)))
  expect_false(identical(r8hash(s), r8hash(S(t = x[2], v = x))))
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(s, path)
  expect_identical(readRDS(path)$v, x)
  # A field of whole microseconds held as integers is stored as doubles.
  i <- structure(c(0L, NA), class = "r8_civil_datetime")
  stored <- converted(S(t = x[1], v = i))$v
  expect_identical(stored, structure(c(0, NA), class = "r8_civil_datetime"))
})

test_that("a civil field refuses an instant, a fraction of a microsecond, and a reading out of range", {
  S <- declare_in("civ_s2", {
    new_struct(
      "S",
      fields = list(
        t = type_civil_datetime(),
        p = field(type_posixct(allow_missing = TRUE), default = NA)
      )
    )
  })
  x <- visits()
  e <- refuses(S(t = .POSIXct(0, tz = "UTC")), "value_problems")
  expect_identical(e[["problems"]][["code"]], "type_mismatch")
  expect_match(conditionMessage(e), "r8as_civil(x, zone = zone)", fixed = TRUE)
  e <- refuses(S(t = x[1], p = x[1]), "value_problems")
  expect_identical(e[["problems"]][["code"]], "type_mismatch")
  expect_match(conditionMessage(e), "r8as_instant(x, zone)", fixed = TRUE)
  e <- refuses(S(t = "2024-03-10 01:00"), "value_problems")
  expect_identical(e[["problems"]][["code"]], "type_mismatch")
  for (m in c(0.5, 2^53, Inf)) {
    e <- refuses(
      S(t = structure(m, class = "r8_civil_datetime")),
      "value_problems"
    )
    expect_identical(e[["problems"]][["code"]], "invalid_civil_datetime")
  }
  # NaN is no time.
  e <- refuses(
    S(t = structure(NaN, class = "r8_civil_datetime")),
    "value_problems"
  )
  expect_identical(e[["problems"]][["code"]], "nan_value")
  e <- refuses(
    S(t = structure(0, class = "r8_civil_datetime", note = "a")),
    "value_problems"
  )
  expect_identical(e[["problems"]][["code"]], "unknown_attributes")
})

test_that("a document writes a civil date-time without an offset and reads it back", {
  S <- declare_in("civ_s3", {
    new_struct(
      "S",
      fields = list(v = type_vec(type_civil_datetime(allow_missing = TRUE)))
    )
  })
  x <- visits()
  s <- S(v = x)
  json <- r8to_json(s)
  expect_match(
    json,
    "[\"2024-03-10T01:00:00.000000\",\"2024-03-10T02:30:00.000000\",null,\"2024-07-01T12:00:00.500000\"]",
    fixed = TRUE
  )
  expect_identical(r8from_json(S, json)$v, x)
  expect_error(
    r8from_json(
      S,
      sub("01:00:00.000000\"", "01:00:00.000000Z\"", json, fixed = TRUE)
    ),
    class = "r8_error"
  )
  # The largest magnitudes of the range keep their microsecond.
  m <- 4503599627370486
  edge <- structure(c(m, -m), class = "r8_civil_datetime")
  expect_identical(r8from_json(S, r8to_json(S(v = edge)))$v, edge)
})

test_that("a dispatched position and a typed argument of civil date-times", {
  describe <- declare_in("civ_d1", {
    describe <- generic("describe", params(x))
    implement(describe, type_vec(type_civil_datetime())) <- function(x) "civil"
    implement(describe, type_vec(type_posixct_open())) <- function(x) "instant"
    describe
  })
  expect_identical(describe(visits()), "civil")
  expect_identical(describe(.POSIXct(0, tz = "UTC")), "instant")
  e <- expect_error(
    implement(describe, "r8_civil_datetime") <- function(x) "a",
    class = "r8_error_dispatched_position_field_type"
  )
  expect_match(
    conditionMessage(e),
    "type_vec(type_civil_datetime())",
    fixed = TRUE
  )
  f <- declare_in("civ_d2", {
    new_function("f", function(x = arg(type_civil_datetime())) format(x))
  })
  expect_identical(f(visits()[1]), "2024-03-10 01:00:00")
  e <- refuses(f(.POSIXct(0, tz = "UTC")), "value_problems_argument")
  expect_match(conditionMessage(e), "r8as_civil(x, zone = zone)", fixed = TRUE)
})

test_that("a raven keeps a civil column through its operations", {
  x <- visits()
  r <- r8to_raven(data.frame(seen = x, n = 1:4))
  expect_identical(r$seen, x)
  expect_identical(
    as.data.frame(r8columns(r))$type,
    c("civil date-time or NA", "integer or NA")
  )
  expect_identical(r8filter(r, rule(n > 2))$seen, x[3:4])
  expect_identical(r8sort(r, "seen")$seen, x[c(1, 2, 4, 3)])
  expect_identical(rbind(r, r)$seen, c(x, x))
  expect_identical(r8select(r, "seen")$seen, x)
  expect_identical(r8filter(r, rule(n > 9))$seen, x[0])
  expect_identical(r8to_raven(data.frame(seen = x[0]))$seen, x[0])
  # A write keeps the column's type, and refuses an instant.
  w <- r
  w$seen <- rev(x)
  expect_identical(w$seen, rev(x))
  w <- r
  e <- refuses(w$seen <- .POSIXct(1:4, tz = "UTC"), "value_problems")
  expect_match(conditionMessage(e), "r8as_civil(x, zone = zone)", fixed = TRUE)
  expect_identical(w$seen, x)
  expect_true(r8equal(r, r8to_raven(data.frame(seen = x, n = 1:4))))
  expect_identical(
    r8hash(r),
    r8hash(r8to_raven(data.frame(seen = x, n = 1:4)))
  )
  json <- r8to_json(r)
  expect_match(json, "\"kind\":\"civil_datetime\"", fixed = TRUE)
  expect_true(r8equal(r8from_json(Raven, json), r))
})

test_that("a type given for a column of another kind is refused, R's own types included", {
  x <- visits()
  for (case in list(
    list(x = x, t = type_posixct(allow_missing = TRUE)),
    list(x = .POSIXct(1:2, tz = "UTC"), t = type_civil_datetime()),
    list(x = as.Date("2024-01-01"), t = type_civil_datetime()),
    list(x = c(1.5, 2), t = type_logical(allow_missing = TRUE)),
    list(x = c("a", "b"), t = type_logical(allow_missing = TRUE)),
    list(x = 1:2, t = type_date(allow_missing = TRUE))
  )) {
    e <- refuses(
      r8to_raven(data.frame(t = case$x), types = list(t = case$t)),
      "value_problems"
    )
    expect_identical(e[["problems"]][["code"]], "column_type")
  }
  # Numbers in the other storage take the type given.
  expect_identical(
    r8to_raven(
      data.frame(t = 1:2),
      types = list(t = type_double(allow_missing = TRUE))
    )$t,
    c(1, 2)
  )
  expect_identical(
    r8to_raven(
      data.frame(t = x),
      types = list(t = type_civil_datetime(allow_missing = TRUE))
    )$t,
    x
  )
})

test_that("rules compare civil date-times with civil date-times and their text", {
  x <- visits()
  r <- r8to_raven(data.frame(
    seen = x,
    last = rev(x),
    at = .POSIXct(c(1, 2, 3, 4), tz = "UTC")
  ))
  expect_identical(
    r8filter(
      r,
      rule((seen >= "2024-03-10 02:30") %??% FALSE),
      verbosity = 0L
    )$seen,
    x[c(2, 4)]
  )
  expect_identical(
    r8filter(
      r,
      rule((seen < "2024-07-01T12:00:00.5") %??% FALSE),
      verbosity = 0L
    )$seen,
    x[1:2]
  )
  limit <- x[2]
  expect_identical(
    r8filter(r, rule((seen >= val(limit)) %??% FALSE), verbosity = 0L)$seen,
    x[c(2, 4)]
  )
  expect_identical(
    r8filter(r, rule((seen > last) %??% FALSE), verbosity = 0L)$seen,
    x[4]
  )
  expect_identical(r8filter(r, rule(is.na(seen)), verbosity = 0L)$seen, x[3])
  expect_identical(
    r8filter(
      r,
      rule(
        (seen %in% c("2024-03-10 01:00", "2024-07-01 12:00:00.5")) %??% FALSE
      ),
      verbosity = 0L
    )$seen,
    x[c(1, 4)]
  )
  e <- refuses(r8filter(r, rule(seen > at)), "expression_problems")
  expect_match(conditionMessage(e), "two civil date-times", fixed = TRUE)
  expect_match(
    conditionMessage(e),
    "is a civil date-time, and `at` is a date-time",
    fixed = TRUE
  )
  refuses(r8filter(r, rule(seen > "2024-03-10")), "expression_problems")
  refuses(
    r8filter(r, rule(seen > "2024-03-10T01:00:00Z")),
    "expression_problems"
  )
  refuses(r8filter(r, rule(seen > 5)), "expression_problems")
  # A table's own rules over a civil column.
  own <- r8to_raven(
    data.frame(seen = x[c(1, 4)]),
    rules = list(after = rule(seen >= "2024-01-01 00:00"))
  )
  expect_identical(own$seen, x[c(1, 4)])
  e <- refuses(
    r8to_raven(
      data.frame(seen = x[c(1, 4)]),
      rules = list(after = rule(seen >= "2024-05-01 00:00"))
    ),
    "value_problems"
  )
})

test_that("a calc and a summary of civil date-times give civil date-times", {
  x <- visits()
  r <- r8to_raven(data.frame(
    seen = x,
    last = rev(x),
    g = c("a", "a", "b", "b")
  ))
  z <- r8set(
    r,
    list(z = calc(seen), later = calc(if (seen > last) seen else last))
  )
  expect_identical(z$z, x)
  expect_identical(
    z$later,
    civil(
      "2024-07-01 12:00:00.5",
      NA,
      NA,
      "2024-07-01 12:00:00.5"
    )
  )
  refuses(
    r8set(r, list(z = calc(if (seen > last) seen else "2024-01-01 00:00:00Z"))),
    "expression_problems"
  )
  s <- r8summarize(
    r8filter(r, rule(!is.na(seen))),
    list(lo = calc(min(seen)), hi = calc(max(seen))),
    by = "g"
  )
  expect_identical(s$lo, x[c(1, 4)])
  expect_identical(s$hi, x[c(2, 4)])
  p <- as.data.frame(r8dry_run(r8set(r, list(z = calc(seen))))[["columns"]])
  expect_identical(p$type_to[p$change == "added"], "civil date-time or NA")
})

test_that("a typed function returns civil date-times to a map and a calc", {
  op <- options(r8.namespace = "civ_map")
  on.exit(options(op))
  x <- visits()
  r <- r8to_raven(data.frame(seen = x, g = c("a", "a", "b", "b")))
  start <- new_function(
    "start",
    function(d = arg(type_double())) r8as_civil("2024-01-01 00:00"),
    return_type = type_civil_datetime()
  )
  m <- r8map(list(a = 1, b = 2), start)
  expect_identical(m, civil(a = "2024-01-01 00:00", b = "2024-01-01 00:00"))
  expect_identical(r8map(list(), start), x[0])
  latest <- new_function(
    "latest",
    function(v = arg(type_vec(type_civil_datetime(allow_missing = TRUE)))) {
      max(v, na.rm = TRUE)
    },
    return_type = type_civil_datetime()
  )
  expect_identical(
    ran_in_r(r8map(r, calc(latest(each("seen"))), by = "g"))$seen,
    x[c(2, 4)]
  )
  expect_identical(
    ran_in_r(r8summarize(r, list(m = calc(latest(seen)))))$m,
    x[4]
  )
  wrong <- new_function(
    "wrong",
    function(v = arg(type_vec(type_civil_datetime(allow_missing = TRUE)))) 1,
    return_type = type_double()
  )
  bad <- new_function(
    "bad",
    function(v = arg(type_vec(type_civil_datetime(allow_missing = TRUE)))) {
      structure(0.5, class = "r8_civil_datetime")
    },
    return_type = type_civil_datetime()
  )
  expect_error(r8summarize(r, list(m = calc(bad(seen)))), class = "r8_error")
  expect_identical(
    ran_in_r(r8summarize(r, list(m = calc(wrong(seen)))))$m,
    1
  )
})

test_that("the print of civil date-times is the same in every session zone", {
  x <- visits()
  r <- r8to_raven(data.frame(seen = x))
  lines <- function(v) capture.output(print(v))
  expect_match(lines(r)[4], "civil_datetime", fixed = TRUE)
  expect_true(any(grepl("2024-07-01 12:00:00.5", lines(r), fixed = TRUE)))
  tz <- Sys.getenv("TZ", unset = NA)
  on.exit(
    if (is.na(tz)) Sys.unsetenv("TZ") else Sys.setenv(TZ = tz),
    add = TRUE
  )
  Sys.setenv(TZ = "America/New_York")
  in_new_york <- list(lines(r), lines(x), format(x), as.Date(x))
  Sys.setenv(TZ = "Asia/Kolkata")
  expect_identical(list(lines(r), lines(x), format(x), as.Date(x)), in_new_york)
})

scenario(
  "F30",
  "a clock reading that a zone skips or shows twice names no instant, and is refused",
  situation = "A user holds appointment times as the clock readings of a clinic in New York and converts them to instants with `r8as_instant(x, zone = \"America/New_York\")`; one appointment reads 02:30 on the day daylight saving time begins, when the clocks move from 02:00 to 03:00, and one reads 01:30 on the day it ends, when the clocks show that hour twice.",
  risk = "The conversion picks an instant an hour from the appointment, or a missing value, and the dataset of instants holds a wrong time without a sign of it.",
  result = "The conversion is refused, naming the position of the first such reading, the zone's offsets before and after, and how many readings are refused; every other reading converts, and a zone that skips no reading, such as UTC, converts all.",
  code = {
    booked <- r8as_civil(c(
      "2024-03-10 01:00",
      "2024-03-10 02:30",
      "2024-11-03 01:30"
    ))
    e <- refuses(
      r8as_instant(booked, zone = "America/New_York"),
      "reading_skipped"
    )
    expect_match(conditionMessage(e), "-05:00", fixed = TRUE)
    expect_match(
      conditionMessage(e),
      "2 values of `x` are refused",
      fixed = TRUE
    )
    expect_identical(
      attr(r8as_instant(booked[1], zone = "America/New_York"), "tzone"),
      "America/New_York"
    )
    expect_length(r8as_instant(booked, zone = "UTC"), 3L)
  }
)

scenario(
  "F31",
  "a civil date-time reads the same in every zone, and an instant is never taken for one",
  situation = "A user records visit times as the clock readings of the place each visit happened, with `r8as_civil()`, stores them in a raven, and later gives a column of instants where a civil column is declared.",
  risk = "The visit times shift with the zone of the machine that prints or reads them, or an instant is stored as a clock reading in an unstated zone.",
  result = "The raven prints the same readings in every session zone, and a write of instants into the civil column is refused with the suggestion `r8as_civil(x, zone = zone)`, the table left unchanged.",
  code = {
    seen <- r8as_civil(c("2024-03-10 01:00", "2024-07-01 12:00"))
    r <- r8to_raven(data.frame(seen = seen))
    tz <- Sys.getenv("TZ", unset = NA)
    on.exit(
      if (is.na(tz)) Sys.unsetenv("TZ") else Sys.setenv(TZ = tz),
      add = TRUE
    )
    Sys.setenv(TZ = "Pacific/Auckland")
    printed <- capture.output(print(r))
    Sys.setenv(TZ = "America/Los_Angeles")
    expect_identical(capture.output(print(r)), printed)
    e <- refuses(r$seen <- .POSIXct(c(0, 1), tz = "UTC"), "value_problems")
    expect_match(
      conditionMessage(e),
      "r8as_civil(x, zone = zone)",
      fixed = TRUE
    )
    expect_identical(r$seen, seen)
  }
)
