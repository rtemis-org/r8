# test-161-zones.R
# ::R8::
# 2026- EDG rtemis.org

# Time zones: `type_posixct()` states a zone of the IANA database or leaves it
# unset, R's `""` or an absent `tzone`, and `type_posixct_open()` takes an
# instant in any zone and keeps its zone. Fields, arguments, dispatched
# positions, table columns, documents, saved values, and binds, and the
# microsecond that each of them keeps.
# spec: R8/class-system#ir-document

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
        o = type_option(type_vec(type_option(type_posixct(
          zone = "Asia/Tokyo"
        ))))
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
    new_struct("S", fields = list(t = type_vec(type_option(type_posixct()))))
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

test_that("a tzone that is not one string is refused", {
  S <- declare_in(
    "tz5",
    new_struct("S", fields = list(t = type_posixct_open()))
  )
  forms <- list(
    list(tzone = NA_character_, received = "is NA"),
    list(tzone = c("UTC", "UTC"), received = "holds 2 strings"),
    list(tzone = 1, received = "is no text")
  )
  for (f in forms) {
    x <- structure(0, class = c("POSIXct", "POSIXt"), tzone = f$tzone)
    e <- expect_error(S(t = x), class = "r8_error_value_problems")
    expect_identical(e[["problems"]][["code"]], "r_type")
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

test_that("a document reads an instant in the zone of its type", {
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
  expect_identical(back$open, .POSIXct(0, tz = ""))
  expect_true(r8equal(back, s))
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(s, path)
  expect_identical(readRDS(path)$unset, no_tzone(.POSIXct(0)))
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

test_that("a dispatched position on date-times is type_posixct_open()", {
  describe <- declare_in("tz9", {
    describe <- generic("describe", params(x))
    implement(describe, type_posixct_open()) <- function(x) "an instant"
    describe
  })
  for (zone in c("Asia/Tokyo", "UTC", "")) {
    expect_identical(describe(.POSIXct(0, tz = zone)), "an instant")
  }
  for (type in list(type_posixct(), type_posixct(zone = "UTC"))) {
    expect_error(
      implement(describe, type) <- function(x) "a",
      class = "r8_error_dispatched_position_type"
    )
  }
  e <- expect_error(
    implement(describe, "POSIXct") <- function(x) "a",
    class = "r8_error_dispatched_position_kind"
  )
  expect_match(conditionMessage(e), "type_posixct_open()", fixed = TRUE)
})

test_that("a table column keeps its zone, and rbind() refuses another", {
  Visits <- declare_in("tz10", {
    new_table_type(
      "Visits",
      list(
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
  }
  # An unset zone is one zone, written "" or left absent.
  empty <- r8to_raven(data.frame(t = .POSIXct(1, tz = "")))
  absent <- r8to_raven(data.frame(t = no_tzone(.POSIXct(2))))
  expect_identical(as.numeric(rbind(empty, absent)$t), c(1, 2))
})
