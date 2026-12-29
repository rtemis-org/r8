# test-161-zones.R
# ::R8::
# 2026- EDG rtemis.org

# Time zones: `type_posixct()` states a zone of the IANA database or leaves it
# unset, R's `""` or an absent `tzone`, and `type_posixct_open()` takes an
# instant in any zone and keeps its zone. Fields, arguments, dispatched
# positions, table columns, documents, saved values, and binds, and the
# microsecond that each of them keeps; the zone of a computed date-time.

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# An instant whose `tzone` is absent, as `structure()` and C code write it.
no_tzone <- function(x) {
  attr(x, "tzone") <- NULL
  x
}

test_that("type_posixct() names a zone of the IANA database as the database spells it", {
  expect_identical(
    unclass(type_posixct(zone = "Asia/Tokyo"))[["zone"]],
    "Asia/Tokyo"
  )
  expect_null(unclass(type_posixct())[["zone"]])
  e <- expect_error(
    type_posixct(zone = "asia/tokyo"),
    class = "r8_error_zone_unknown"
  )
  expect_match(
    conditionMessage(e),
    "type_posixct(zone = \"Asia/Tokyo\")",
    fixed = TRUE
  )
  expect_error(type_posixct(zone = ""), class = "r8_error_zone_unknown")
  expect_error(
    type_posixct(zone = "Mars/Olympus"),
    class = "r8_error_zone_unknown"
  )
  # An abbreviation and an offset have no nearest name of the database.
  for (zone in c("JST", "+05:30")) {
    e <- expect_error(
      type_posixct(zone = zone),
      class = "r8_error_zone_unknown"
    )
    expect_no_match(conditionMessage(e), "nearest", fixed = TRUE)
  }
  for (zone in list(NA_character_, c("UTC", "UTC"), 9)) {
    expect_error(
      type_posixct(zone = zone),
      class = "r8_error_value_problems_argument"
    )
  }
  # Two names of one set of rules are two zones.
  S <- declare_in(
    "tz1",
    new_struct("S", fields = list(t = type_posixct(zone = "Etc/UTC")))
  )
  expect_error(
    S(t = .POSIXct(0, tz = "UTC")),
    class = "r8_error_value_problems"
  )
  expect_identical(
    S(t = .POSIXct(0, tz = "Etc/UTC"))$t,
    .POSIXct(0, tz = "Etc/UTC")
  )
})

test_that("a field of a stated zone keeps it, and refuses another", {
  S <- declare_in("tz2", {
    new_struct(
      "S",
      fields = list(
        t = type_vec(type_posixct(zone = "Asia/Tokyo")),
        o = optional(type_vec(type_posixct(
          zone = "Asia/Tokyo",
          allow_missing = TRUE
        )))
      )
    )
  })
  tokyo <- as.POSIXct(
    c("2026-03-01 09:00:00", "2026-03-02 09:00:00"),
    tz = "Asia/Tokyo"
  )
  expect_identical(S(t = tokyo)$t, tokyo)
  for (x in list(
    tokyo[0],
    .POSIXct(c(NA_real_, NA_real_), tz = "Asia/Tokyo")
  )) {
    expect_identical(S(t = tokyo, o = x)$o, x)
  }
  for (zone in c("America/New_York", "UTC", "")) {
    e <- expect_error(
      S(t = .POSIXct(unclass(tokyo), tz = zone)),
      class = "r8_error_value_problems"
    )
    expect_identical(e[["problems"]][["code"]], "zone_mismatch")
    expect_match(conditionMessage(e), "\"Asia/Tokyo\"", fixed = TRUE)
  }
  e <- expect_error(S(t = no_tzone(tokyo)), class = "r8_error_value_problems")
  expect_match(conditionMessage(e), "zone is unset", fixed = TRUE)
})

test_that("a field of an unset zone keeps \"\" and an absent tzone as given", {
  S <- declare_in("tz3", {
    new_struct(
      "S",
      fields = list(t = type_vec(type_posixct(allow_missing = TRUE)))
    )
  })
  empty <- .POSIXct(c(1.5, NA), tz = "")
  absent <- no_tzone(empty)
  expect_identical(S(t = empty)$t, empty)
  expect_identical(S(t = absent)$t, absent)
  expect_identical(S(t = empty[0])$t, empty[0])
  expect_true(r8equal(S(t = empty), S(t = absent)))
  expect_identical(r8hash(S(t = empty)), r8hash(S(t = absent)))
  e <- expect_error(
    S(t = .POSIXct(1, tz = "UTC")),
    class = "r8_error_value_problems"
  )
  expect_identical(e[["problems"]][["code"]], "zone_mismatch")
})

test_that("an open field takes an instant in any zone and keeps its zone", {
  S <- declare_in("tz4", {
    new_struct("S", fields = list(t = type_vec(type_posixct_open())))
  })
  paris <- .POSIXct(c(1.5, 2), tz = "Europe/Paris")
  s <- S(t = paris)
  expect_identical(attr(s$t, "tzone"), "Europe/Paris")
  expect_identical(as.numeric(s$t), as.numeric(paris))
  absent <- no_tzone(.POSIXct(1))
  expect_identical(S(t = absent)$t, absent)
  expect_true(r8equal(s, S(t = .POSIXct(c(1.5, 2), tz = "Asia/Tokyo"))))
})

test_that("a list of open date-times for a map keeps their one zone, and refuses two", {
  S <- declare_in("tz4m", {
    new_struct("S", fields = list(m = type_btree_map(type_posixct_open())))
  })
  tokyo <- function(s) .POSIXct(s, tz = "Asia/Tokyo")
  stored <- function(m) converted(S(m = m)$m)
  expect_identical(
    stored(list(a = tokyo(0), b = tokyo(1))),
    c(a = tokyo(0), b = tokyo(1))
  )
  # An unset zone is one zone, `""` or an absent `tzone`; the vector takes
  # `""` where an item states it, and no `tzone` where none does.
  expect_identical(
    stored(list(a = no_tzone(.POSIXct(0)), b = .POSIXct(1, tz = ""))),
    c(a = .POSIXct(0, tz = ""), b = .POSIXct(1, tz = ""))
  )
  expect_identical(
    stored(list(a = no_tzone(.POSIXct(0)), b = no_tzone(.POSIXct(1)))),
    no_tzone(.POSIXct(c(a = 0, b = 1)))
  )
  x <- list(a = tokyo(0), b = .POSIXct(1, tz = "UTC"))
  e <- expect_error(S(m = x), class = "r8_error_value_problems")
  expect_identical(e[["problems"]][["code"]], "zones_differ")
  expect_identical(e[["problems"]][["where"]], "m")
  expect_match(
    conditionMessage(e),
    "date-times in the zone \"Asia/Tokyo\" and in the zone \"UTC\"",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    ".POSIXct(unlist(x), tz = attr(x[[1]], \"tzone\"))",
    fixed = TRUE
  )
  e <- expect_error(
    S(m = list(a = no_tzone(.POSIXct(0)), b = tokyo(1))),
    class = "r8_error_value_problems"
  )
  expect_identical(e[["problems"]][["code"]], "zones_differ")
  # The suggestion gives the map that construction stores as given.
  expect_identical(
    unconverted(S(m = .POSIXct(unlist(x), tz = attr(x[[1]], "tzone")))$m),
    c(a = tokyo(0), b = tokyo(1))
  )
})

test_that("a tzone that is not one string is refused", {
  S <- declare_in(
    "tz5",
    new_struct("S", fields = list(t = type_posixct_open()))
  )
  forms <- list(
    list(tzone = NA_character_, received = "is NA"),
    list(tzone = c("UTC", "UTC"), received = "holds 2 strings"),
    list(tzone = 1, received = "is not text")
  )
  for (f in forms) {
    x <- structure(0, class = c("POSIXct", "POSIXt"), tzone = f$tzone)
    e <- expect_error(S(t = x), class = "r8_error_value_problems")
    expect_identical(e[["problems"]][["code"]], "type_mismatch")
    expect_match(conditionMessage(e), f$received, fixed = TRUE)
  }
})

test_that("an instant keeps its microsecond through a field, a document, and a saved file", {
  S <- declare_in("tz6", {
    new_struct("S", fields = list(t = type_vec(type_posixct(zone = "UTC"))))
  })
  # 2^52 - 10 microseconds: the largest magnitudes, where rounding the
  # product of the seconds by a million misses by one.
  m <- 4503599627370486
  x <- .POSIXct(c(m, -m, 4424640373798288, -4302543486927139) / 1e6, tz = "UTC")
  s <- S(t = x)
  expect_identical(s$t, x)
  expect_identical(r8from_json(S, r8to_json(s))$t, x)
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(s, path)
  expect_identical(readRDS(path)$t, x)
})

test_that("a document reads an instant in the zone of its type, or in the one that it states", {
  S <- declare_in("tz7", {
    new_struct(
      "S",
      fields = list(
        tokyo = type_posixct(zone = "Asia/Tokyo"),
        unset = type_posixct(),
        open = type_posixct_open()
      )
    )
  })
  s <- S(
    tokyo = .POSIXct(0, tz = "Asia/Tokyo"),
    unset = no_tzone(.POSIXct(0)),
    open = .POSIXct(0, tz = "Europe/Paris")
  )
  back <- r8from_json(S, r8to_json(s))
  expect_identical(back$tokyo, .POSIXct(0, tz = "Asia/Tokyo"))
  expect_identical(back$unset, .POSIXct(0, tz = ""))
  expect_identical(back$open, .POSIXct(0, tz = "Europe/Paris"))
  expect_match(
    r8to_json(s),
    '"open": *[{]\\s*"zone": *"Europe/Paris",\\s*"instant": *"1970-01-01T00:00:00.000000Z"'
  )
  expect_true(r8equal(back, s))
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(s, path)
  expect_identical(readRDS(path)$unset, no_tzone(.POSIXct(0)))
})

test_that("a document keeps the one zone of several date-times of any zone", {
  S <- declare_in("tz7s", {
    new_struct(
      "S",
      fields = list(
        each = type_vec(type_posixct_open(allow_missing = TRUE)),
        sorted = type_btree_map(type_posixct_open(allow_missing = TRUE)),
        ordered = type_index_map(type_posixct_open()),
        log = type_table(
          columns = list(seen = type_posixct_open(allow_missing = TRUE))
        )
      )
    )
  })
  # The two times 03:30 of the night when the clocks of Athens go back.
  twice <- .POSIXct(c(1792888200, 1792891800, NA), tz = "Europe/Athens")
  expect_identical(format(twice[1:2], "%H:%M"), c("03:30", "03:30"))
  read <- function(x) {
    s <- S(
      each = x,
      sorted = setNames(x, letters[seq_along(x)]),
      ordered = list(b = twice[1], a = .POSIXct(0, tz = "UTC")),
      log = data.frame(seen = x)
    )
    back <- r8from_json(S, r8to_json(s))
    expect_identical(back$each, x)
    expect_identical(attr(back$sorted, "tzone"), "Europe/Athens")
    expect_identical(as.numeric(back$sorted), as.numeric(x))
    expect_identical(back$log$seen, x)
    expect_identical(attr(back$ordered$b, "tzone"), "Europe/Athens")
    expect_identical(attr(back$ordered$a, "tzone"), "UTC")
  }
  read(twice)
  read(twice[3])
  read(twice[0])
})

test_that("a call's document and a default keep the zone of a date-time of any zone", {
  oslo <- .POSIXct(c(0, NA), tz = "Europe/Oslo")
  f <- declare_in("tz7c", {
    new_function(
      "f",
      function(
        one = arg(type_posixct_open()),
        each = arg(type_vec(type_posixct_open(allow_missing = TRUE)))
      ) {
        list(one, each)
      }
    )
  })
  call <- paste0(
    '{"$function": "tz7c::f", "arguments": {',
    '"one": {"zone": "Asia/Tokyo", "instant": "1970-01-01T00:00:00.000000Z"}, ',
    '"each": {"zone": "Europe/Oslo", "instants": ["1970-01-01T00:00:00.000000Z", null]}}}'
  )
  expect_identical(
    r8call_from_json(list(f), call),
    list(.POSIXct(0, tz = "Asia/Tokyo"), oslo)
  )
  S <- declare_in("tz7d", {
    new_struct(
      "S",
      fields = list(
        one = field(type_posixct_open(), default = oslo[1]),
        each = field(
          type_vec(type_posixct_open(allow_missing = TRUE)),
          default = oslo
        )
      )
    )
  })
  back <- r8from_json(S, '{"$type": "tz7d::S", "$types": {"tz7d::S": 1}}')
  expect_identical(back$one, oslo[1])
  expect_identical(back$each, oslo)
})

test_that("a text that names no zone is refused for a date-time of any zone", {
  S <- declare_in(
    "tz7t",
    new_struct("S", fields = list(t = type_posixct_open()))
  )
  for (t in c(
    '"1970-01-01T00:00:00.000000Z"',
    '{"instant": "1970-01-01T00:00:00.000000Z"}'
  )) {
    e <- expect_error(
      r8from_json(
        S,
        paste0('{"$type": "tz7t::S", "$types": {"tz7t::S": 1}, "t": ', t, "}")
      ),
      class = "r8_error_value_problems"
    )
    expect_identical(e[["problems"]][["code"]], "zone_form")
  }
})

test_that("typed arguments of a stated zone, an unset zone, and any zone", {
  f <- declare_in("tz8", {
    new_function(
      "f",
      function(
        tokyo = arg(type_posixct(zone = "Asia/Tokyo")),
        unset = arg(type_posixct()),
        open = arg(type_posixct_open())
      ) {
        c(attr(tokyo, "tzone"), attr(unset, "tzone"), attr(open, "tzone"))
      }
    )
  })
  tokyo <- .POSIXct(0, tz = "Asia/Tokyo")
  unset <- .POSIXct(0, tz = "")
  # An open argument keeps its zone and its instant.
  expect_identical(
    f(tokyo, unset, .POSIXct(0, tz = "UTC")),
    c("Asia/Tokyo", "", "UTC")
  )
  e <- expect_error(
    f(unset, unset, unset),
    class = "r8_error_value_problems_argument"
  )
  expect_identical(e[["problems"]][["code"]], "zone_mismatch")
  expect_error(
    f(tokyo, tokyo, unset),
    class = "r8_error_value_problems_argument"
  )
})

test_that("a dispatched position on date-times is type_vec(type_posixct_open())", {
  describe <- declare_in("tz9", {
    describe <- generic("describe", params(x))
    implement(describe, type_vec(type_posixct_open())) <- function(x) {
      "an instant"
    }
    describe
  })
  for (zone in c("Asia/Tokyo", "UTC", "")) {
    expect_identical(describe(.POSIXct(0, tz = zone)), "an instant")
  }
  # A position is a class alone, and dispatch rounds no date-time.
  for (type in list(
    type_posixct(),
    type_posixct(zone = "UTC"),
    type_vec(type_posixct_open(round_to_microsecond = TRUE))
  )) {
    expect_error(
      implement(describe, type) <- function(x) "a",
      class = "r8_error_dispatched_position_constrained"
    )
  }
  e <- expect_error(
    implement(describe, "POSIXct") <- function(x) "a",
    class = "r8_error_dispatched_position_field_type"
  )
  expect_match(
    conditionMessage(e),
    "type_vec(type_posixct_open())",
    fixed = TRUE
  )
})

test_that("a table column keeps its zone, and rbind() refuses another", {
  Visits <- declare_in("tz10", {
    new_table_type(
      "Visits",
      columns = list(
        at = type_posixct(zone = "Asia/Tokyo"),
        seen = type_posixct_open()
      )
    )
  })
  at <- .POSIXct(c(1, 2), tz = "Asia/Tokyo")
  v <- Visits(at = at, seen = .POSIXct(c(1.5, 2.5), tz = "Europe/Paris"))
  expect_identical(v$at, at)
  expect_identical(attr(v$seen, "tzone"), "Europe/Paris")
  e <- expect_error(
    Visits(at = .POSIXct(1, tz = "UTC"), seen = .POSIXct(1)),
    class = "r8_error_value_problems"
  )
  expect_identical(e[["problems"]][["code"]], "zone_mismatch")
  expect_identical(nrow(rbind(v, v)), 4L)
  tokyo <- r8to_raven(data.frame(t = .POSIXct(c(1, 2), tz = "Asia/Tokyo")))
  utc <- r8to_raven(data.frame(t = .POSIXct(3, tz = "UTC")))
  utc_none <- r8to_raven(data.frame(t = .POSIXct(numeric(), tz = "UTC")))
  for (pair in list(
    list(tokyo, utc),
    list(utc, tokyo),
    list(tokyo, utc_none)
  )) {
    e <- expect_error(do.call(rbind, pair), class = "r8_error_bind_column")
    expect_match(conditionMessage(e), "zone", fixed = TRUE)
    bound <- do.call(
      rbind,
      lapply(pair, \(x) suppressMessages(suggested(e, x)))
    )
    expect_identical(attr(bound$t, "tzone"), attr(pair[[1L]]$t, "tzone"))
    expect_identical(
      as.numeric(bound$t),
      unlist(lapply(pair, \(x) as.numeric(x$t)))
    )
  }
  # An unset zone is one zone, written "" or left absent.
  empty <- r8to_raven(data.frame(t = .POSIXct(1, tz = "")))
  absent <- r8to_raven(data.frame(t = no_tzone(.POSIXct(2))))
  expect_identical(as.numeric(rbind(empty, absent)$t), c(1, 2))
})

# A raven of date-times in two zones and unset, for the zone of a computed
# date-time.
times <- function() {
  r8to_raven(data.frame(
    g = c("a", "a", "b"),
    late = c(TRUE, FALSE, TRUE),
    t1 = .POSIXct(c(10, 20, 30), tz = "UTC"),
    t2 = .POSIXct(c(15, 5, 40), tz = "UTC"),
    tokyo = .POSIXct(c(12, 22, 32), tz = "Asia/Tokyo"),
    unset = .POSIXct(c(1, 2, 3), tz = "")
  ))
}

test_that("a computed date-time takes the zone of the operands that supply its values", {
  r <- times()
  z <- r8set(
    r,
    list(
      one = calc(t1),
      two = calc(if (late) t1 else t2),
      chosen = calc(if (tokyo > t1) t1 else t2),
      literal = calc(if (t1 > "1970-01-01T00:00:12Z") t1 else t2),
      text = calc(if (late) t1 else "1970-01-01T00:00:05Z"),
      u = calc(unset)
    )
  )
  expect_identical(z$one, r$t1)
  expect_identical(z$two, .POSIXct(c(10, 5, 30), tz = "UTC"))
  # A condition and a literal supply no zone.
  expect_identical(attr(z$chosen, "tzone"), "UTC")
  expect_identical(z$literal, .POSIXct(c(15, 20, 30), tz = "UTC"))
  # A text among the values of `if` is read as a date-time and supplies no
  # zone.
  expect_identical(z$text, .POSIXct(c(10, 5, 30), tz = "UTC"))
  refuses(
    r8set(r, list(z = calc(if (late) t1 else "yesterday"))),
    "expression_problems"
  )
  expect_identical(z$u, .POSIXct(c(1, 2, 3), tz = ""))
  # A summary, of each group, of a group of missing cells, and of no rows.
  s <- r8summarize(
    r,
    list(last = calc(max(t1)), first = calc(min(tokyo))),
    by = "g"
  )
  expect_identical(s$last, .POSIXct(c(20, 30), tz = "UTC"))
  expect_identical(s$first, .POSIXct(c(12, 32), tz = "Asia/Tokyo"))
  m <- r8set(r8filter(r, rule(late)), list(m = calc(if (late) NA else t1)))
  expect_identical(m$m, .POSIXct(c(NA_real_, NA_real_), tz = "UTC"))
  none <- r8summarize(
    r8filter(r, rule(g == "c")),
    list(last = calc(max(t1))),
    by = "g"
  )
  expect_identical(none$last, .POSIXct(numeric(), tz = "UTC"))
})

test_that("a computed date-time of operands in two zones is refused unless calc() states its type", {
  r <- times()
  e <- refuses(
    r8set(r, list(z = calc(if (late) t1 else tokyo))),
    "expression_problems"
  )
  expect_match(
    conditionMessage(e),
    "`t1` in the zone \"UTC\" and `tokyo` in the zone \"Asia/Tokyo\"",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "type = type_posixct(zone = \"UTC\")",
    fixed = TRUE
  )
  refuses(r8summarize(r, list(z = calc(max(t1, tokyo)))), "expression_problems")
  refuses(
    r8set(r, list(z = calc(if (late) t1 else unset))),
    "expression_problems"
  )
  # The stated type decides the zone, and the instants stay.
  stated <- r8set(
    r,
    list(
      z = calc(
        if (late) t1 else tokyo,
        type = type_posixct(zone = "Asia/Tokyo")
      )
    )
  )
  expect_identical(stated$z, .POSIXct(c(10, 22, 30), tz = "Asia/Tokyo"))
  # Operands of one other zone are refused, as a vector of that zone is.
  tokyo <- type_posixct(zone = "Asia/Tokyo")
  for (call in list(
    quote(r8set(r, list(z = calc(t1, type = tokyo)))),
    quote(r8dry_run(r8set(r, list(z = calc(t1, type = tokyo))))),
    quote(r8summarize(r, list(z = calc(max(t1), type = tokyo))))
  )) {
    e <- refuses(eval(call), "expression_problems")
    expect_identical(e$problems$code, "zone_mismatch")
  }
  # `convert_zones` gives the result the zone of the stated type, by row, by
  # group, and over no row; an expression over two zones needs no flag.
  z <- converted(r8set(
    r,
    list(z = calc(t1, type = tokyo)),
    convert_zones = TRUE
  ))
  expect_identical(z$z, .POSIXct(as.numeric(r$t1), tz = "Asia/Tokyo"))
  z <- converted(r8set(
    r,
    list(z = calc(max(t1), type = tokyo)),
    by = "late",
    convert_zones = TRUE
  ))
  expect_identical(attr(z$z, "tzone"), "Asia/Tokyo")
  z <- converted(r8set(
    r8filter(r, rule(t1 < t1)),
    list(z = calc(t1, type = type_posixct())),
    convert_zones = TRUE
  ))
  expect_identical(z$z, .POSIXct(numeric(), tz = ""))
  planned <- r8dry_run(
    r8set(r, list(z = calc(t1, type = tokyo)), convert_zones = TRUE)
  )
  expect_s3_class(planned, "R8::Changes")
  e <- refuses(
    r8set(r, list(z = r$t1), types = list(z = tokyo)),
    "value_problems"
  )
  expect_identical(e$problems$code, "zone_mismatch")
  # r8explain() compiles the call with its stated types.
  expect_s3_class(
    r8explain(r8set(
      r,
      list(z = calc(if (late) t1 else tokyo, type = type_posixct(zone = "UTC")))
    )),
    "r8_plan"
  )
  refuses(
    r8explain(r8set(r, list(z = calc(if (late) t1 else tokyo)))),
    "expression_problems"
  )
  # Any zone: the operands' one zone, unset where they supply two.
  any <- r8set(
    r,
    list(
      two = calc(if (late) t1 else tokyo, type = type_posixct_open()),
      one = calc(tokyo, type = type_posixct_open())
    )
  )
  expect_identical(any$two, .POSIXct(c(10, 22, 30), tz = ""))
  expect_identical(any$one, r$tokyo)
  s <- r8summarize(
    r,
    list(z = calc(max(t1, tokyo), type = type_posixct(zone = "UTC")))
  )
  expect_identical(s$z, .POSIXct(32, tz = "UTC"))
})

test_that("r8dry_run() gives a computed date-time the zone that the call gives it", {
  r <- times()
  p <- r8dry_run(r8set(
    r,
    list(
      one = calc(t1),
      stated = calc(
        if (late) t1 else tokyo,
        type = type_posixct(zone = "Asia/Tokyo", allow_missing = TRUE)
      ),
      any = calc(if (late) t1 else tokyo, type = type_posixct_open()),
      u = calc(unset)
    )
  ))
  ch <- as.data.frame(p[["columns"]])
  expect_identical(
    ch$type_to[ch$change == "added"],
    c(
      "date-time in UTC or NA",
      "date-time in Asia/Tokyo or NA",
      "date-time in any zone",
      "date-time or NA, zone unset"
    )
  )
  s <- as.data.frame(
    r8dry_run(r8summarize(r, list(first = calc(min(tokyo))), by = "g"))[[
      "columns"
    ]]
  )
  expect_identical(
    s$type_to[s$change == "added"],
    "date-time in Asia/Tokyo or NA"
  )
  refuses(
    r8dry_run(r8set(r, list(z = calc(if (late) t1 else tokyo)))),
    "expression_problems"
  )
})

test_that("an open column supplies its value's zone", {
  o <- r8to_raven(
    data.frame(
      seen = .POSIXct(c(1, 2), tz = "Europe/Paris"),
      at = .POSIXct(c(3, 4), tz = "UTC")
    ),
    types = list(seen = type_posixct_open())
  )
  expect_identical(r8set(o, list(z = calc(seen)))$z, o$seen)
  e <- refuses(
    r8set(o, list(z = calc(if (seen > at) seen else at))),
    "expression_problems"
  )
  expect_match(
    conditionMessage(e),
    "`seen` in the zone \"Europe/Paris\" and `at` in the zone \"UTC\"",
    fixed = TRUE
  )
})

test_that("a typed function's return type gives the zone of its calls", {
  op <- options(r8.namespace = "zones_calc")
  on.exit(options(op))
  r <- times()
  in_tokyo <- new_function(
    "in_tokyo",
    function(v = arg(type_vec(type_posixct(zone = "UTC")))) {
      .POSIXct(max(as.numeric(v)), tz = "Asia/Tokyo")
    },
    return_type = type_posixct(zone = "Asia/Tokyo")
  )
  s <- ran_in_r(r8summarize(r, list(m = calc(in_tokyo(t1))), by = "g"))
  expect_identical(s$m, .POSIXct(c(20, 30), tz = "Asia/Tokyo"))
  refuses(
    r8set(r, list(m = calc(if (late) in_tokyo(t1) else t1))),
    "expression_problems"
  )
  # A return type of any zone fixes none.
  anywhere <- new_function(
    "anywhere",
    function(v = arg(type_vec(type_posixct(zone = "UTC")))) v[[1L]],
    return_type = type_posixct_open()
  )
  e <- refuses(
    r8summarize(r, list(m = calc(anywhere(t1)))),
    "expression_problems"
  )
  expect_match(conditionMessage(e), "admits any zone", fixed = TRUE)
  s <- ran_in_r(r8summarize(
    r,
    list(m = calc(anywhere(t1), type = type_posixct(zone = "UTC")))
  ))
  expect_identical(s$m, .POSIXct(10, tz = "UTC"))
})

test_that("the cells of an expression given to a typed function take the zone of its operands", {
  op <- options(r8.namespace = "zones_calc")
  on.exit(options(op))
  r <- times()
  zone_of <- new_function(
    "zone_of",
    function(v = arg(type_vec(type_posixct_open()))) attr(v, "tzone"),
    return_type = type_character()
  )
  latest <- new_function(
    "latest",
    function(v = arg(type_vec(type_posixct(zone = "UTC")))) {
      .POSIXct(max(as.numeric(v)), tz = "UTC")
    },
    return_type = type_posixct(zone = "UTC")
  )
  s <- ran_in_r(r8summarize(
    r,
    list(
      one = calc(zone_of(if (late) t1 else t2)),
      chosen = calc(zone_of(if (tokyo > t1) t1 else t2)),
      two = calc(zone_of(if (late) t1 else tokyo)),
      m = calc(latest(if (late) t1 else t2))
    )
  ))
  expect_identical(s$one, "UTC")
  expect_identical(s$chosen, "UTC")
  # A parameter of any zone takes the cells of two zones unset.
  expect_identical(s$two, "")
  expect_identical(s$m, .POSIXct(30, tz = "UTC"))
  refuses(
    r8summarize(r, list(m = calc(latest(if (late) t1 else tokyo)))),
    "expression_problems"
  )
})

scenario(
  "F25",
  "a computed time takes the zone of the times it chooses from, and two zones need a stated one",
  situation = "A user holds admission times recorded in Tokyo and discharge times in UTC, and computes for each patient the later of the two with `if`, choosing by a comparison of the two columns.",
  risk = "The new column takes the zone of whichever column the expression reads first, the condition's included, so its clock readings belong to another place; or R8 states a zone, such as UTC, that no column states.",
  result = "The calc is refused, naming both columns and their zones, and suggests stating the column's zone with `calc(type = )`; with it, the column holds the same instants in the stated zone. A column computed from times of one zone keeps that zone, whatever zone the condition reads.",
  code = {
    stay <- r8to_raven(data.frame(
      admitted = .POSIXct(c(100, 200), tz = "Asia/Tokyo"),
      discharged = .POSIXct(c(150, 180), tz = "UTC")
    ))
    e <- refuses(
      r8set(
        stay,
        list(last = calc(if (discharged > admitted) discharged else admitted))
      ),
      "expression_problems"
    )
    expect_match(conditionMessage(e), "Asia/Tokyo", fixed = TRUE)
    s <- r8set(
      stay,
      list(
        last = calc(
          if (discharged > admitted) discharged else admitted,
          type = type_posixct(zone = "UTC")
        ),
        out = calc(if (discharged > admitted) discharged else discharged)
      )
    )
    expect_identical(s$last, .POSIXct(c(150, 200), tz = "UTC"))
    expect_identical(attr(s$out, "tzone"), "UTC")
  }
)
