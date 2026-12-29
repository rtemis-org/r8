# test-166-entry-paths.R
# ::R8::
# 2026- EDG rtemis.org

# Each code of a change to the stored form, and of its refusal, on each path
# by which a value enters R8. A field takes a value at its struct's
# construction, at an enum variant's construction, at `$<-`, `[[<-`, and `[<-`,
# as a typed function's argument and result, and in `r8conform()`; a table's
# column at the table's construction, at `$<-`, in `r8set()`, in
# `r8convert()`, and in `r8to_raven(types = )`. A change of storage prints its
# message on every path but those that name the target type, `r8conform()`,
# `r8convert()`, and `r8to_raven(types = )`, which make it without one. A
# refusal holds on every path; the permission arguments of `r8conform()`,
# `r8set()`, `r8convert()`, and `r8to_raven()` lift theirs and state the
# change in a message.

# The outcome of `expr`: the codes of the changes that its messages state, the
# codes of the problems that refuse it, and its value.
outcome <- function(expr) {
  changes <- character()
  value <- tryCatch(
    withCallingHandlers(
      expr,
      r8_conversion = function(m) {
        changes <<- c(changes, m[["changes"]][["code"]])
        invokeRestart("muffleMessage")
      }
    ),
    error = identity
  )
  if (inherits(value, "error")) {
    refused <- value[["problems"]][["code"]]
    if (is.null(refused)) {
      refused <- class(value)[[1L]]
    }
    return(list(changes = changes, refused = refused, value = NULL))
  }
  list(changes = changes, refused = character(), value = value)
}

# The functions that take the permission arguments `permit`.
PERMITTING <- c("r8conform", "r8set", "r8convert", "r8to_raven")

# The outcome of `given` on each path into a field of `type`, from a value
# that holds `ok`; `permit` goes to `r8conform()`.
field_paths <- function(ns, type, given, ok, permit = list()) {
  t <- declare_in(ns, {
    list(
      S = new_struct("S", fields = list(f = type)),
      E = new_enum("E", variants = list(V = variant(fields = list(f = type)))),
      g = new_function(function(f = arg(type)) f, name = "g"),
      h = new_function(function() given, name = "h", return_type = type)
    )
  })
  x <- t$S(f = ok)
  list(
    construction = outcome(t$S(f = given)$f),
    variant = outcome(t$E@V(f = given)$f),
    `$<-` = outcome({
      x$f <- given
      x$f
    }),
    `[[<-` = outcome({
      x[["f"]] <- given
      x[["f"]]
    }),
    `[<-` = outcome({
      x["f"] <- list(given)
      x[["f"]]
    }),
    argument = outcome(t$g(given)),
    result = outcome(t$h()),
    r8conform = outcome(
      do.call(r8conform, c(list(list(f = given), t$S), permit))$f
    )
  )
}

# The outcome of `given` on each path into a column of `type`, from a table
# that holds `ok`; `permit` goes to `r8set()`, `r8convert()`, and
# `r8to_raven()`.
column_paths <- function(ns, type, given, ok, permit = list()) {
  Tb <- declare_in(ns, new_table_type("Tb", columns = list(k = type)))
  tb <- Tb(k = ok)
  frame <- data.frame(k = seq_along(given))
  frame$k <- given
  list(
    table = outcome(Tb(k = given)$k),
    `column $<-` = outcome({
      tb$k <- given
      tb$k
    }),
    r8set = outcome(do.call(r8set, c(list(tb, list(k = given)), permit))$k),
    r8convert = outcome(do.call(r8convert, c(list(frame, Tb), permit))$k),
    r8to_raven = outcome(
      do.call(r8to_raven, c(list(frame, types = list(k = type)), permit))$k
    )
  )
}

# Expects each path of `got` to have the outcome `expected` names: a change's
# code, "silent" for a change without a message, or "refused:<code>"; a path
# that is not refused stores `value`.
expect_paths <- function(got, expected, value) {
  expect_setequal(names(got), names(expected))
  for (path in names(expected)) {
    o <- got[[path]]
    e <- expected[[path]]
    if (startsWith(e, "refused:")) {
      expect_identical(
        o$refused,
        sub("refused:", "", e, fixed = TRUE),
        info = path
      )
      expect_identical(o$changes, character(), info = path)
    } else {
      expect_identical(o$refused, character(), info = path)
      expect_identical(
        o$changes,
        if (identical(e, "silent")) character() else e,
        info = path
      )
      expect_identical(o$value, value, info = path)
    }
  }
}

# The outcome `lax` on the paths that do not name the type, and `explicit` on
# those that do.
fields_expect <- function(lax, explicit = lax) {
  c(
    construction = lax,
    variant = lax,
    `$<-` = lax,
    `[[<-` = lax,
    `[<-` = lax,
    argument = lax,
    result = lax,
    r8conform = explicit
  )
}

columns_expect <- function(lax, explicit = lax, r8set = lax) {
  c(
    table = lax,
    `column $<-` = lax,
    r8set = r8set,
    r8convert = explicit,
    r8to_raven = explicit
  )
}

test_that("stored_as_integer: a whole double given for an integer", {
  expect_paths(
    field_paths("ep1", type_integer(), 2, 1L),
    fields_expect("stored_as_integer", "silent"),
    2L
  )
  expect_paths(
    column_paths("ep1", type_integer(), 2, 1L),
    columns_expect("stored_as_integer", "silent"),
    2L
  )
})

test_that("stored_as_double: an integer given for a double", {
  expect_paths(
    field_paths("ep2", type_double(), 2L, 1),
    fields_expect("stored_as_double", "silent"),
    2
  )
  expect_paths(
    column_paths("ep2", type_double(), 2L, 1),
    columns_expect("stored_as_double", "silent"),
    2
  )
})

test_that("stored_as_double: a date of integer storage", {
  given <- structure(18262L, class = "Date")
  ok <- as.Date("2019-12-31")
  expect_paths(
    field_paths("ep3", type_date(), given, ok),
    fields_expect("stored_as_double", "silent"),
    as.Date("2020-01-01")
  )
  expect_paths(
    column_paths("ep3", type_date(), given, ok),
    columns_expect("stored_as_double", "silent"),
    as.Date("2020-01-01")
  )
})

test_that("stored_as_double: a date-time of integer storage", {
  type <- type_posixct(zone = "UTC")
  given <- .POSIXct(1L, tz = "UTC")
  ok <- .POSIXct(0, tz = "UTC")
  expect_paths(
    field_paths("ep4", type, given, ok),
    fields_expect("stored_as_double", "silent"),
    .POSIXct(1, tz = "UTC")
  )
  expect_paths(
    column_paths("ep4", type, given, ok),
    columns_expect("stored_as_double", "silent"),
    .POSIXct(1, tz = "UTC")
  )
})

test_that("class_dropped and class_reordered: a date or a date-time of other classes", {
  # data.table's `IDate`, a subclass of `Date` held as integers.
  given <- structure(18262L, class = c("IDate", "Date"))
  ok <- as.Date("2019-12-31")
  expect_paths(
    field_paths("ep18", type_date(), given, ok),
    fields_expect("class_dropped", "silent"),
    as.Date("2020-01-01")
  )
  expect_paths(
    column_paths("ep18", type_date(), given, ok),
    columns_expect("class_dropped", "silent"),
    as.Date("2020-01-01")
  )
  type <- type_posixct(zone = "UTC")
  ok <- .POSIXct(0, tz = "UTC")
  for (classes in list(
    c("POSIXt", "POSIXct"),
    c("my_ct", "POSIXct", "POSIXt")
  )) {
    code <- if (length(classes) == 2L) "class_reordered" else "class_dropped"
    given <- structure(1, class = classes, tzone = "UTC")
    ns <- paste0("ep19", length(classes))
    expect_paths(
      field_paths(ns, type, given, ok),
      fields_expect(code, "silent"),
      .POSIXct(1, tz = "UTC")
    )
    expect_paths(
      column_paths(ns, type, given, ok),
      columns_expect(code, "silent"),
      .POSIXct(1, tz = "UTC")
    )
  }
})

test_that("class_dropped: a raven of data.table's dates states the class it drops", {
  frame <- data.frame(id = 1:2)
  frame$seen <- structure(c(20456L, 20458L), class = c("IDate", "Date"))
  expect_message(
    x <- r8to_raven(frame),
    paste0(
      "  `seen`: 2 dates of class \"IDate\", \"Date\" held as integers, ",
      "stored as doubles of class \"Date\" [class_dropped]"
    ),
    fixed = TRUE,
    class = "r8_conversion"
  )
  expect_identical(x$seen, as.Date(c(20456, 20458)))
})

# A NaN of each kind of time, and a value of the kind: the type without missing
# values, the NaN, the value, and the type with missing values.
nan_times <- function() {
  list(
    list(
      type_date(),
      as.Date(NaN),
      as.Date("2020-01-01"),
      type_date(allow_missing = TRUE)
    ),
    list(
      type_posixct(zone = "UTC"),
      .POSIXct(NaN, tz = "UTC"),
      .POSIXct(0, tz = "UTC"),
      type_posixct(zone = "UTC", allow_missing = TRUE)
    ),
    list(
      type_civil_datetime(),
      structure(NaN, class = "r8_civil_datetime"),
      structure(0, class = "r8_civil_datetime"),
      type_civil_datetime(allow_missing = TRUE)
    )
  )
}

test_that("stored_as_missing: NaN in a date, a date-time, or a civil date-time", {
  cases <- nan_times()
  for (i in seq_along(cases)) {
    type <- cases[[i]][[4L]]
    nan <- cases[[i]][[2L]]
    ok <- cases[[i]][[3L]]
    na <- NA_real_
    attributes(na) <- attributes(nan)
    fields <- field_paths(paste0("ep20", i), type, nan, ok)
    columns <- column_paths(paste0("ep20", i), type, nan, ok)
    expect_paths(fields, fields_expect("stored_as_missing"), na)
    expect_paths(columns, columns_expect("stored_as_missing"), na)
    for (o in c(fields, columns)) {
      expect_false(is.nan(unclass(o$value)))
    }
    # The vector given stays as it is.
    expect_true(is.nan(unclass(nan)))
    # A type without missing values refuses it as it refuses `NA`.
    expect_paths(
      field_paths(paste0("ep75", i), cases[[i]][[1L]], nan, ok),
      fields_expect("refused:na_value")
    )
    expect_paths(
      column_paths(paste0("ep75", i), cases[[i]][[1L]], nan, ok),
      columns_expect("refused:missing_value")
    )
  }
})

test_that("a NaN date is NA in a cell, a map, a bind, and the files", {
  dates <- as.Date(c(0, NaN, NA))
  stored <- as.Date(c(0, NA, NA))
  is_stored <- function(x) {
    expect_identical(x, stored)
    expect_false(any(is.nan(unclass(x))))
  }
  expect_message(
    r <- r8to_raven(data.frame(seen = dates)),
    "`seen`: a NaN stored as missing [stored_as_missing]",
    fixed = TRUE,
    class = "r8_conversion"
  )
  is_stored(r$seen)
  expect_identical(is.nan(unclass(dates)), c(FALSE, TRUE, FALSE))
  cell <- r
  got <- outcome(cell[1L, "seen"] <- as.Date(NaN))
  expect_identical(got$changes, "stored_as_missing")
  expect_identical(cell$seen, as.Date(c(NA, NA, NA)))
  expect_false(any(is.nan(unclass(cell$seen))))
  bound <- rbind(r, r)
  expect_identical(bound$seen, c(stored, stored))
  expect_false(any(is.nan(unclass(bound$seen))))

  M <- declare_in(
    "ep76",
    new_struct(
      "M",
      fields = list(
        at = type_btree_map(type_date(allow_missing = TRUE)),
        seen = type_vec(type_date(allow_missing = TRUE))
      )
    )
  )
  got <- outcome(M(at = c(a = as.Date(0), b = as.Date(NaN)), seen = dates))
  expect_identical(unique(got$changes), "stored_as_missing")
  m <- got$value
  expect_true(is.na(m$at[["b"]]))
  expect_false(is.nan(unclass(m$at[["b"]])))
  is_stored(m$seen)
  rds <- tempfile(fileext = ".rds")
  r8d <- tempfile(fileext = ".r8d")
  on.exit(unlink(c(rds, r8d)))
  r8write_rds(r, rds, verbosity = 0L)
  is_stored(r8read_rds(rds)$seen)
  r8write(m, r8d, verbosity = 0L)
  is_stored(r8read(r8d, verbosity = 0L)$seen)
})

test_that("stored_as_missing: a NaN given for an integer that can be missing", {
  type <- type_integer(allow_missing = TRUE)
  expect_paths(
    field_paths("ep71", type, NaN, 1L),
    fields_expect("stored_as_missing"),
    NA_integer_
  )
  # A column counts the double's storage as well, which the paths that name the
  # type leave unsaid.
  both <- c("stored_as_missing", "stored_as_integer")
  got <- column_paths("ep71", type, NaN, 1L)
  for (path in names(got)) {
    lax <- !path %in% c("r8convert", "r8to_raven")
    expect_identical(got[[path]]$refused, character(), info = path)
    expect_identical(
      got[[path]]$changes,
      if (lax) both else "stored_as_missing",
      info = path
    )
    expect_identical(got[[path]]$value, NA_integer_, info = path)
  }
  # Without `allow_missing = TRUE`, a NaN is refused as `NA` is.
  expect_paths(
    field_paths("ep72", type_integer(), NaN, 1L),
    fields_expect("refused:na_value")
  )
  expect_paths(
    column_paths("ep72", type_integer(), NaN, 1L),
    columns_expect("refused:missing_value")
  )
})

test_that("stored_as_missing: the message counts the NaN and not the NA", {
  Visit <- declare_in(
    "ep73",
    new_struct(
      "Visit",
      fields = list(
        n = type_vec(type_integer(allow_missing = TRUE)),
        at = type_vec(type_position(allow_missing = TRUE))
      )
    )
  )
  n <- c(1, NaN, NA, NaN)
  expect_message(
    x <- Visit(n = n, at = c(1L, 2L)),
    "2 NaN values stored as missing",
    fixed = TRUE,
    class = "r8_conversion"
  )
  expect_identical(x$n, c(1L, NA, NA, NA))
  got <- outcome(r8conform(list(n = n, at = c(NaN, 2)), Visit))
  expect_identical(got$changes, rep("stored_as_missing", 2L))
  expect_identical(got$value$at, c(NA, 2L))
})

test_that("missing_value: a missing cell of a factor type without `allow_missing = TRUE`", {
  ok <- factor("ED", levels = c("ED", "ICU"))
  given <- factor(NA, levels = c("ED", "ICU"))
  types <- list(
    ep21d = type_factor(levels = c("ED", "ICU")),
    ep21o = type_factor_open()
  )
  for (ns in names(types)) {
    expect_paths(
      field_paths(ns, types[[ns]], given, ok),
      fields_expect("refused:missing_value")
    )
    expect_paths(
      column_paths(ns, types[[ns]], given, ok),
      columns_expect("refused:missing_value")
    )
  }
})

test_that("stored_as_factor: a text that names a level, on every path", {
  lv <- c("ICU", "ED", "Ward")
  ok <- factor("ICU", levels = lv)
  stored <- factor("ED", levels = lv)
  expect_paths(
    field_paths("ep23", type_factor(lv), "ED", ok),
    fields_expect("stored_as_factor", "silent"),
    stored
  )
  expect_paths(
    column_paths("ep23", type_factor(lv), "ED", ok),
    columns_expect("stored_as_factor", "silent"),
    stored
  )
  # A missing text of an optional column is a missing cell of the factor.
  expect_paths(
    column_paths(
      "ep23o",
      type_factor(lv, allow_missing = TRUE),
      NA_character_,
      ok
    ),
    columns_expect("stored_as_factor", "silent"),
    factor(NA_character_, levels = lv)
  )
})

test_that("not_a_level: a text that names no level, on every path", {
  lv <- c("ICU", "ED", "Ward")
  ok <- factor("ICU", levels = lv)
  expect_paths(
    field_paths("ep24", type_factor(lv), "ICUU", ok),
    fields_expect("refused:not_a_level")
  )
  expect_paths(
    column_paths("ep24", type_factor(lv), "ICUU", ok),
    columns_expect("refused:not_a_level")
  )
})

test_that("stored_as_factor: a text that names a level of an ordered factor; type_mismatch: a text for an open factor", {
  lv <- c("lo", "hi")
  type <- type_factor(lv, ordered = TRUE)
  ok <- factor("lo", levels = lv, ordered = TRUE)
  stored <- factor("hi", levels = lv, ordered = TRUE)
  expect_paths(
    field_paths("ep25d", type, "hi", ok),
    fields_expect("stored_as_factor", "silent"),
    stored
  )
  expect_paths(
    column_paths("ep25d", type, "hi", ok),
    columns_expect("stored_as_factor", "silent"),
    stored
  )
  expect_paths(
    field_paths("ep25o", type_factor_open(), "hi", factor("lo")),
    fields_expect("refused:type_mismatch")
  )
})

test_that("stored_as_map: a list given for a btree map of scalars", {
  expect_paths(
    field_paths("ep5", type_btree_map(type_double()), list(a = 1), c(a = 0)),
    fields_expect("stored_as_map", "silent"),
    c(a = 1)
  )
})

test_that("levels_order and levels_reordered: a factor's levels in another order", {
  type <- type_factor(c("lo", "hi"))
  given <- factor("hi", levels = c("hi", "lo"))
  ok <- factor("lo", levels = c("lo", "hi"))
  stored <- factor("hi", levels = c("lo", "hi"))
  expect_paths(
    field_paths("ep6", type, given, ok),
    fields_expect("refused:levels_order"),
    NULL
  )
  expect_paths(
    column_paths("ep6", type, given, ok),
    columns_expect("refused:levels_order"),
    NULL
  )
  permit <- list(reorder_levels = TRUE)
  expect_paths(
    field_paths("ep6p", type, given, ok, permit),
    fields_expect("refused:levels_order", "levels_reordered"),
    stored
  )
  expect_paths(
    column_paths("ep6p", type, given, ok, permit),
    columns_expect(
      "refused:levels_order",
      "levels_reordered",
      r8set = "levels_reordered"
    ),
    stored
  )
})

test_that("levels_undeclared and levels_absent hold under every permission", {
  type <- type_factor(c("lo", "hi"))
  ok <- factor("lo", levels = c("lo", "hi"))
  permit <- list(reorder_levels = TRUE)
  for (case in list(
    list(
      given = factor("lo", levels = c("lo", "mid", "hi")),
      code = "levels_undeclared"
    ),
    list(given = factor("lo", levels = "lo"), code = "levels_absent")
  )) {
    for (p in list(list(), permit)) {
      refused <- paste0("refused:", case$code)
      expect_paths(
        field_paths("ep7", type, case$given, ok, p),
        fields_expect(refused),
        NULL
      )
      expect_paths(
        column_paths("ep7", type, case$given, ok, p),
        columns_expect(refused),
        NULL
      )
    }
  }
})

test_that("not_microsecond and datetime_rounded: a date-time below the microsecond", {
  type <- type_posixct(zone = "UTC")
  given <- .POSIXct(0.1234567, tz = "UTC")
  ok <- .POSIXct(0, tz = "UTC")
  expect_paths(
    field_paths("ep8", type, given, ok),
    fields_expect("refused:not_microsecond"),
    NULL
  )
  expect_paths(
    column_paths("ep8", type, given, ok),
    columns_expect("refused:not_microsecond"),
    NULL
  )
  permit <- list(round_to_microsecond = TRUE)
  stored <- .POSIXct(0.123457, tz = "UTC")
  expect_paths(
    field_paths("ep8p", type, given, ok, permit),
    fields_expect("refused:not_microsecond", "datetime_rounded"),
    stored
  )
  expect_paths(
    column_paths("ep8p", type, given, ok, permit),
    columns_expect(
      "refused:not_microsecond",
      "datetime_rounded",
      r8set = "datetime_rounded"
    ),
    stored
  )
})

test_that("names_sorted: a btree map's names in another order", {
  expect_paths(
    field_paths(
      "ep9",
      type_btree_map(type_double()),
      c(b = 2, a = 1),
      c(a = 0)
    ),
    fields_expect("names_sorted", "silent"),
    c(a = 1, b = 2)
  )
})

test_that("zone_unknown: a date-time in a zone outside the IANA database", {
  tokio <- .POSIXct(c(0, 1), tz = "Asia/Tokio")
  tokyo <- .POSIXct(0, tz = "Asia/Tokyo")
  types <- list(
    open = type_posixct_open(),
    stated = type_posixct(zone = "Asia/Tokyo")
  )
  # Refused before the stated zone is compared, on every path; no permission
  # lifts it.
  for (k in names(types)) {
    ns <- paste0("ep15", k)
    expect_paths(
      field_paths(ns, type_vec(types[[k]]), tokio, tokyo),
      fields_expect("refused:zone_unknown"),
      NULL
    )
    expect_paths(
      field_paths(paste0(ns, "s"), types[[k]], tokio[1], tokyo),
      fields_expect("refused:zone_unknown"),
      NULL
    )
    expect_paths(
      column_paths(ns, types[[k]], tokio, tokyo),
      columns_expect("refused:zone_unknown"),
      NULL
    )
  }
  # A map held as one vector and a map held as a list.
  m <- type_btree_map(type_posixct_open())
  expect_paths(
    field_paths("ep15m", m, stats::setNames(tokio, c("a", "b")), c(a = tokyo)),
    fields_expect("refused:zone_unknown"),
    NULL
  )
  S <- declare_in("ep15l", new_struct("S", fields = list(m = m)))
  e <- tryCatch(S(m = list(a = tokio[1], b = tokio[2])), error = identity)
  expect_identical(e$problems$code, c("zone_unknown", "zone_unknown"))
  expect_identical(e$problems$path, c("/m/a", "/m/b"))
  # The type of a column is never inferred open: a raven refuses the zone.
  e <- tryCatch(r8to_raven(data.frame(t = tokio)), error = identity)
  expect_identical(e$problems$code, "zone_unknown")
  # The refusal names the database's version and gives the two repairs.
  e <- tryCatch(S(m = list(a = tokio[1])), error = identity)
  expect_match(conditionMessage(e), "IANA time zone database 20", fixed = TRUE)
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    paste0(
      "keep the instants and state their zone with ",
      "`r8with_zone(x, zone = \"Asia/Tokyo\")`, or keep the clock times ",
      "that they show in UTC and read them in that zone with ",
      "`r8as_instant(r8as_civil(x, zone = \"UTC\"), zone = \"Asia/Tokyo\")`"
    )
  )
  # An abbreviation has no nearest name: the repair states a zone to fill.
  e <- tryCatch(S(m = list(a = .POSIXct(0, tz = "JST"))), error = identity)
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    "keep the instants and state a zone of the database with `r8with_zone(x, zone = )`"
  )
})

test_that("zone_mismatch: a map of date-times held as one vector in another zone", {
  expect_paths(
    field_paths(
      "ep16",
      type_btree_map(type_posixct(zone = "UTC")),
      .POSIXct(c(a = 0, b = 1), tz = "Asia/Tokyo"),
      .POSIXct(c(a = 0), tz = "UTC")
    ),
    fields_expect("refused:zone_mismatch"),
    NULL
  )
})

test_that("zone_mismatch and zone_converted: date-times in another zone, a stated or an unset one", {
  permit <- list(convert_zones = TRUE)
  at <- function(zone, cells) .POSIXct(cells, tz = zone)
  for (cells in list(some = c(0, NA, 60), none = numeric())) {
    for (case in list(
      c("Asia/Tokyo", "UTC"),
      c("", "UTC"),
      c("UTC", "")
    )) {
      type <- type_posixct(
        zone = if (nzchar(case[2L])) case[2L],
        allow_missing = TRUE
      )
      ns <- paste0("ep16z", length(cells), nchar(case[1L]), nchar(case[2L]))
      given <- at(case[1L], cells)
      ok <- at(case[2L], cells)
      expect_paths(
        field_paths(ns, type_vec(type), given, ok, permit),
        fields_expect("refused:zone_mismatch", "zone_converted"),
        ok
      )
      expect_paths(
        column_paths(ns, type, given, ok, permit),
        columns_expect(
          "refused:zone_mismatch",
          "zone_converted",
          r8set = "zone_converted"
        ),
        ok
      )
    }
  }
})

test_that("unknown_attributes and attributes_removed: attributes beyond the stored form", {
  type <- type_vec(type_double())
  expect_paths(
    field_paths("ep10", type, c(a = 1), 0),
    fields_expect("refused:unknown_attributes"),
    NULL
  )
  expect_paths(
    field_paths("ep10p", type, c(a = 1), 0, list(remove_attributes = TRUE)),
    fields_expect("refused:unknown_attributes", "attributes_removed"),
    1
  )
  expect_paths(
    column_paths("ep10", type_double(), structure(1, foo = "x"), 0),
    columns_expect("refused:unknown_attributes"),
    NULL
  )
})

test_that("unknown_attributes and attributes_removed: the names of a matrix's dimnames", {
  given <- matrix(1, 1, 1, dimnames = list(r = "a", c = "b"))
  expect_paths(
    field_paths("ep12", type_matrix(type = type_double()), given, matrix(0)),
    fields_expect("refused:unknown_attributes"),
    NULL
  )
  expect_paths(
    field_paths(
      "ep12p",
      type_matrix(type = type_double()),
      given,
      matrix(0),
      list(remove_attributes = TRUE)
    ),
    fields_expect("refused:unknown_attributes", "attributes_removed"),
    matrix(1, 1, 1, dimnames = list("a", "b"))
  )
  S <- declare_in(
    "ep12m",
    new_struct("S", fields = list(m = type_matrix(type = type_double())))
  )
  e <- tryCatch(S(m = given), error = identity)
  expect_match(
    conditionMessage(e),
    "  Received: the attribute \"names\" of \"dimnames\"",
    fixed = TRUE
  )
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    "remove the names of the dimnames with `names(dimnames(x)) <- NULL`"
  )
  m <- signaled(r8conform(list(m = given), S, remove_attributes = TRUE))
  expect_identical(m[[1L]]$changes$from, "names of dimnames")
})

test_that("unknown_attributes and attributes_removed: the names of the Dimnames of a dgCMatrix", {
  skip_if_not_installed("Matrix")
  given <- Matrix::sparseMatrix(
    i = 1L,
    j = 1L,
    x = 2,
    dims = c(1L, 1L),
    dimnames = list(r = "a", c = "b")
  )
  ok <- Matrix::sparseMatrix(i = 1L, j = 1L, x = 1, dims = c(1L, 1L))
  stored <- Matrix::sparseMatrix(
    i = 1L,
    j = 1L,
    x = 2,
    dims = c(1L, 1L),
    dimnames = list("a", "b")
  )
  expect_paths(
    field_paths("ep13", type_sparse_matrix(), given, ok),
    fields_expect("refused:unknown_attributes"),
    NULL
  )
  expect_paths(
    field_paths(
      "ep13p",
      type_sparse_matrix(),
      given,
      ok,
      list(remove_attributes = TRUE)
    ),
    fields_expect("refused:unknown_attributes", "attributes_removed"),
    stored
  )
  S <- declare_in(
    "ep13m",
    new_struct("S", fields = list(m = type_sparse_matrix()))
  )
  e <- tryCatch(S(m = given), error = identity)
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    "remove the names of the dimnames with `names(dimnames(x)) <- NULL`"
  )
})

test_that("integers, unknown_attributes, and attributes_removed in a semi-structured value", {
  # An integer is stored as an integer, and a double as a double.
  expect_paths(
    field_paths(
      "ep14",
      type_semi_structured(),
      list(a = 1L, b = list(2L, 2)),
      0
    ),
    fields_expect("silent"),
    list(a = 1L, b = list(2L, 2))
  )
  named <- list(a = c(x = 1))
  expect_paths(
    field_paths("ep14n", type_semi_structured(), named, 0),
    fields_expect("refused:unknown_attributes"),
    NULL
  )
  expect_paths(
    field_paths(
      "ep14p",
      type_semi_structured(),
      named,
      0,
      list(remove_attributes = TRUE)
    ),
    fields_expect("refused:unknown_attributes", "attributes_removed"),
    list(a = 1)
  )
  S <- declare_in(
    "ep14m",
    new_struct("S", fields = list(j = type_semi_structured()))
  )
  e <- tryCatch(S(j = named), error = identity)
  expect_identical(e$problems$path, "/j/a")
  expect_identical(e$problems$where, "j[[\"a\"]]")
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    "remove the names with `unname(x)`"
  )
  # Each item of a semi-structured value is a problem of its own, at its place.
  e <- tryCatch(
    S(j = list(a = c(x = 1), b = list(1, structure(2, u = 1)))),
    error = identity
  )
  expect_identical(e$problems$path, c("/j/a", "/j/b/1"))
  expect_identical(e$problems$where, c("j[[\"a\"]]", "j[[\"b\"]][[2]]"))
  e <- tryCatch(r8conform(list(j = named), S), error = identity)
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    "remove the names with `remove_attributes = TRUE` in `r8conform()`"
  )
  # A factor or a date in a semi-structured value is another kind of object,
  # which no permission removes.
  for (item in list(factor("x"), as.Date("2020-01-01"))) {
    e <- tryCatch(
      r8conform(list(j = list(a = item)), S, remove_attributes = TRUE),
      error = identity
    )
    expect_identical(e$problems$code, "unknown_attributes")
    expect_identical(e$problems$path, "/j/a")
  }
})

test_that("not_semi_structured: an object outside the seven kinds in a type_semi_structured() value", {
  expect_paths(
    field_paths("ep22", type_semi_structured(), c(1, 2), 0),
    fields_expect("refused:not_semi_structured"),
    NULL
  )
  expect_paths(
    field_paths("ep22n", type_semi_structured(), list(a = NA), 0),
    fields_expect("refused:not_semi_structured"),
    NULL
  )
  # The forms of a semi-structured value in R as Expected, the object given as
  # Received, and the place of the item within the value.
  S <- declare_in(
    "ep22s",
    new_struct("S", fields = list(j = type_semi_structured()))
  )
  refusal <- function(j) {
    e <- tryCatch(S(j = j), error = identity)
    expect_match(
      conditionMessage(e),
      "  Expected: NULL, a list, or one text, number, or logical, without NA, NaN, or Inf",
      fixed = TRUE
    )
    c(
      e$problems$code,
      e$problems$where,
      sub(".*  Received: ([^\n]*).*", "\\1", conditionMessage(e))
    )
  }
  expect_identical(
    refusal(c(1, 2)),
    c("not_semi_structured", "j", "a vector of 2 numbers")
  )
  expect_identical(
    refusal(c("x", NA)),
    c("not_semi_structured", "j", "a vector of 2 texts")
  )
  expect_identical(refusal(NA), c("not_semi_structured", "j", "NA"))
  # An atomic vector without a class suggests its list of items, at its
  # whole path; the list reads as an array.
  e <- tryCatch(S(j = list(a = c(1, 2))), error = identity)
  expect_match(
    conditionMessage(e),
    "Suggestion: give `j[[\"a\"]]` as a list of its items, with `as.list()`",
    fixed = TRUE
  )
  expect_identical(S(j = list(a = as.list(c(1, 2))))$j, list(a = list(1, 2)))
  expect_identical(refusal(NA_character_), c("not_semi_structured", "j", "NA"))
  expect_identical(
    refusal(list(a = Inf)),
    c("not_semi_structured", "j[[\"a\"]]", "Inf")
  )
  expect_identical(
    refusal(list(a = list(1, NaN))),
    c("not_semi_structured", "j[[\"a\"]][[2]]", "NaN")
  )
  expect_identical(
    refusal(list(b = sum)),
    c("not_semi_structured", "j[[\"b\"]]", "a function")
  )
  expect_identical(
    refusal(list(a = stats::setNames(list(1), NA))),
    c("not_semi_structured", "j[[\"a\"]]", "a list whose name 1 is NA")
  )
  # A string that is no text, and a map of repeated or empty names, at their
  # places.
  e <- tryCatch(
    S(j = list(a = rawToChar(as.raw(c(0x61, 0xff))))),
    error = identity
  )
  expect_identical(e$problems$code, "not_utf8")
  expect_identical(e$problems$where, "j[[\"a\"]]")
  e <- tryCatch(S(j = list(a = list(x = 1, x = 2))), error = identity)
  expect_identical(e$problems$code, "duplicate_key")
  expect_identical(e$problems$path, "/j/a")
  e <- tryCatch(S(j = list(a = list(x = 1, 2))), error = identity)
  expect_identical(e$problems$code, "invalid_key")
  expect_identical(e$problems$path, "/j/a/")
})

test_that("map_name_reserved: a map of a semi-structured value whose only name is $integer", {
  expect_paths(
    field_paths("ep23", type_semi_structured(), list(`$integer` = 1L), 0),
    fields_expect("refused:map_name_reserved"),
    NULL
  )
  # The JSON form of an integer is `{"$integer": n}`: a map of that one name
  # would read back as an integer. A second name makes it a map.
  S <- declare_in(
    "ep23s",
    new_struct("S", fields = list(j = type_semi_structured()))
  )
  e <- tryCatch(S(j = list(a = list(`$integer` = 1))), error = identity)
  expect_identical(e$problems$code, "map_name_reserved")
  expect_identical(e$problems$where, "j[[\"a\"]]")
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    "give the member a name other than `$integer`"
  )
  x <- S(j = list(`$integer` = 1, b = 2))
  expect_identical(r8from_json(S, r8to_json(x))$j, x$j)
})

test_that("names_sorted: a semi-structured map's names in another order", {
  # The names of each map of a semi-structured value are put into code-point
  # order, at any depth, with a message on the paths that do not name the type.
  expect_paths(
    field_paths("ep14o", type_semi_structured(), list(b = 1, a = 2), 0),
    fields_expect("names_sorted", "silent"),
    list(a = 2, b = 1)
  )
  S <- declare_in(
    "ep14s",
    new_struct("S", fields = list(j = type_semi_structured()))
  )
  x <- converted(S(j = list(b = 1, a = list(z = 1L, y = 2))))
  expect_identical(x$j, list(a = list(y = 2, z = 1L), b = 1))
  # U+FF61 precedes U+1F600 by code point, the order of a `type_btree_map()`'s
  # names.
  by_code_point <- c("\uFF61", "\U0001F600")
  expect_identical(
    names(S(j = stats::setNames(list(1, 2), by_code_point))$j),
    by_code_point
  )
  expect_identical(
    converted(S(j = stats::setNames(list(2, 1), rev(by_code_point))))$j,
    stats::setNames(list(1, 2), by_code_point)
  )
  M <- declare_in(
    "ep14b",
    new_struct("M", fields = list(m = type_btree_map(type_double())))
  )
  expect_identical(
    names(M(m = stats::setNames(c(1, 2), by_code_point))$m),
    by_code_point
  )
  # A JSON document holds an object's members in any order, which a JSON
  # value read from it sorts.
  doc <- sub(
    '"j":{"a":2,"b":1}',
    '"j":{"b":1,"a":2}',
    r8to_json(S(j = list(a = 2, b = 1))),
    fixed = TRUE
  )
  expect_match(doc, '"j":{"b":1,"a":2}', fixed = TRUE)
  expect_identical(r8from_json(S, doc)$j, list(a = 2, b = 1))
})

# The forms of R's tables, built without their packages: a tibble, a grouped
# tibble, and a data.table with a key, each of the columns `a` and `b`.
plain_table <- function() data.frame(a = c(1, 2, 3), b = c("x", "y", "x"))
table_of_class <- function(class, ...) {
  structure(plain_table(), class = c(class, "data.frame"), ...)
}
tibble_form <- function() table_of_class(c("tbl_df", "tbl"))
grouped_form <- function() {
  groups <- structure(
    list(b = c("x", "y"), .rows = list(c(1L, 3L), 2L)),
    class = c("tbl_df", "tbl", "data.frame"),
    row.names = c(NA, -2L)
  )
  table_of_class(c("grouped_df", "tbl_df", "tbl"), groups = groups)
}
keyed_form <- function() {
  table_of_class("data.table", sorted = "a", index = integer())
}

test_that("stored_as_data_frame: a tibble or a data.table given for a table field", {
  type <- type_table(columns = list(a = type_double(), b = type_character()))
  ok <- data.frame(a = 0, b = "z")
  for (given in list(tibble_form(), grouped_form(), keyed_form())) {
    expect_paths(
      field_paths("ep15", type, given, ok),
      fields_expect("stored_as_data_frame", "silent"),
      plain_table()
    )
  }
  S <- declare_in("ep15m", new_struct("S", fields = list(t = type)))
  lines <- conversion_lines(S(t = grouped_form()))$lines
  expect_identical(
    lines,
    "  `t`: a grouped tibble stored as a data frame, its groups by `b` dropped [stored_as_data_frame]"
  )
  got <- conversion_lines(S(t = keyed_form()))
  expect_identical(
    got$lines,
    "  `t`: a data.table stored as a data frame, its key on `a` dropped [stored_as_data_frame]"
  )
  expect_setequal(
    names(attributes(got$value$t)),
    c("names", "class", "row.names")
  )
  m <- signaled(S(t = tibble_form()))
  expect_identical(
    unlist(m[[1L]]$changes[c("from", "to")], use.names = FALSE),
    c("tibble", "data frame")
  )
})

test_that("stored_as_data_frame: a raven that holds its vectors alone, given for a table field", {
  type <- type_table(columns = list(a = type_double(), b = type_character()))
  ok <- data.frame(a = 0, b = "z")
  expect_paths(
    field_paths("ep15r", type, r8to_raven(plain_table()), ok),
    fields_expect("stored_as_data_frame", "silent"),
    plain_table()
  )
  # A column type that the field declares, and a factor's type, which its
  # vector states, are no more than the data frame keeps.
  bounded <- type_table(
    columns = list(a = type_double(min = 0), b = type_character())
  )
  typed <- r8to_raven(plain_table(), types = list(a = type_double(min = 0)))
  expect_paths(
    field_paths("ep15b", bounded, typed, ok),
    fields_expect("stored_as_data_frame", "silent"),
    plain_table()
  )
  levels <- data.frame(f = factor(c("a", "b")))
  expect_paths(
    field_paths(
      "ep15f",
      type_table(columns = list(f = type_factor(levels = c("a", "b")))),
      r8to_raven(levels),
      data.frame(f = factor("a", levels = c("a", "b")))
    ),
    fields_expect("stored_as_data_frame", "silent"),
    levels
  )
  S <- declare_in("ep15m2", new_struct("S", fields = list(t = type)))
  expect_identical(
    conversion_lines(S(t = r8to_raven(plain_table())))$lines,
    "  `t`: a raven stored as a data frame [stored_as_data_frame]"
  )
})

test_that("table_field_metadata, table_field_type: a table value that holds more than its vectors, given for a table field", {
  type <- type_table(columns = list(a = type_double(), b = type_character()))
  ok <- data.frame(a = 0, b = "z")
  ruled <- r8to_raven(plain_table(), rules = list(rule(a > 0)))
  typed <- r8to_raven(plain_table(), types = list(a = type_double(min = 0)))
  given <- list(ruled = ruled, typed = typed)
  for (k in names(given)) {
    expect_paths(
      field_paths(paste0("ep15", k), type, given[[k]], ok),
      fields_expect("refused:table_field_metadata"),
      NULL
    )
  }
  Tb <- declare_in(
    "ep15n",
    new_table_type(
      "Tb",
      columns = list(a = type_double(), b = type_character())
    )
  )
  expect_paths(
    field_paths("ep15v", type, Tb(a = c(1, 2, 3), b = c("x", "y", "x")), ok),
    fields_expect("refused:table_field_type"),
    NULL
  )
  S <- declare_in("ep15m3", new_struct("S", fields = list(t = type)))
  e <- tryCatch(S(t = ruled), error = identity)
  expect_match(
    conditionMessage(e),
    "to keep the rule, declare the field as a table type that has the rule",
    fixed = TRUE
  )
  Labs <- declare_in(
    "ep15l",
    new_table_type(
      "Labs",
      columns = list(
        sbp = type_double(min = 0),
        dbp = column(type_double(min = 0), unit = "mmHg")
      )
    )
  )
  pressures <- type_table(
    columns = list(sbp = type_double(), dbp = type_double())
  )
  P <- declare_in("ep15p", new_struct("P", fields = list(t = pressures)))
  e <- tryCatch(
    P(t = r8to_raven(Labs(sbp = c(120, 135), dbp = c(80, 85)))),
    error = identity
  )
  expect_match(
    conditionMessage(e),
    "not a raven with the facts of a column (`dbp`) and the types of 2 columns (`sbp`, `dbp`):",
    fixed = TRUE
  )
  e <- tryCatch(S(t = Tb(a = 1, b = "x")), error = identity)
  expect_match(
    conditionMessage(e),
    "not a value of `ep15n::Tb`",
    fixed = TRUE
  )
})

test_that("unknown_attributes: an attribute or a class of no table, given for a table field", {
  type <- type_table(columns = list(a = type_double(), b = type_character()))
  ok <- data.frame(a = 0, b = "z")
  # An attribute that no table keeps, beside the form of a tibble: one
  # refusal, and no message of the form.
  given <- tibble_form()
  attr(given, "source") <- "visits.csv"
  expect_paths(
    field_paths("ep16", type, given, ok),
    fields_expect("refused:unknown_attributes"),
    NULL
  )
  expect_paths(
    field_paths("ep16p", type, given, ok, list(remove_attributes = TRUE)),
    fields_expect("refused:unknown_attributes", "attributes_removed"),
    plain_table()
  )
  # The same, beside the attributes of a table that readr read.
  read <- table_of_class(
    c("spec_tbl_df", "tbl_df", "tbl"),
    spec = list(),
    problems = list()
  )
  attr(read, "source") <- "visits.csv"
  expect_paths(
    field_paths("ep16r", type, read, ok),
    fields_expect("refused:unknown_attributes"),
    NULL
  )
  # A class of no table that a table field stores is another kind of object.
  other <- table_of_class("geo_frame")
  expect_paths(
    field_paths("ep16c", type, other, ok, list(remove_attributes = TRUE)),
    fields_expect("refused:unknown_attributes"),
    NULL
  )
  S <- declare_in("ep16m", new_struct("S", fields = list(t = type)))
  e <- tryCatch(S(t = given), error = identity)
  expect_match(
    conditionMessage(e),
    "  Expected: a value without attributes beyond those of its type",
    fixed = TRUE
  )
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    "remove the attribute with `attr(x, \"source\") <- NULL`"
  )
  e <- tryCatch(S(t = other), error = identity)
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    "keep the columns as a plain data frame with `as.data.frame(x)`"
  )
})

test_that("stored_as_data_frame: the tables of dplyr, readr, and data.table", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("readr")
  skip_if_not_installed("data.table")
  S <- declare_in(
    "ep17",
    new_struct(
      "S",
      fields = list(
        t = type_table(columns = list(a = type_double(), b = type_character()))
      )
    )
  )
  group_by <- getExportedValue("dplyr", "group_by")
  rowwise <- getExportedValue("dplyr", "rowwise")
  read_csv <- getExportedValue("readr", "read_csv")
  as_data_table <- getExportedValue("data.table", "as.data.table")
  setkey <- getExportedValue("data.table", "setkey")
  setindex <- getExportedValue("data.table", "setindex")
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("a,b", "1,x", "2,y", "3,x"), path)
  read <- read_csv(path, show_col_types = FALSE)
  dt <- as_data_table(plain_table())
  setindex(dt, b)
  setkey(dt, a)
  given <- list(
    read = read,
    grouped = group_by(read, b),
    rowwise = rowwise(read),
    dt = dt
  )
  forms <- c(
    read = "a tibble stored as a data frame",
    grouped = "a grouped tibble stored as a data frame, its groups by `b` dropped",
    rowwise = "a rowwise tibble stored as a data frame, its groups dropped",
    dt = "a data.table stored as a data frame, its key on `a` dropped"
  )
  for (k in names(given)) {
    got <- conversion_lines(S(t = given[[k]]))
    expect_identical(
      got$lines,
      paste0("  `t`: ", forms[[k]], " [stored_as_data_frame]"),
      info = k
    )
    expect_identical(got$value$t, plain_table(), info = k)
  }
  # The data.table given keeps its key and index.
  expect_identical(attr(dt, "sorted"), "a")
})

test_that("unknown_field and members_dropped: a member that is not a field", {
  S <- declare_in("ep11", new_struct("S", fields = list(f = type_double())))
  # The constructor's formals are the fields, so R refuses another argument.
  expect_error(S(f = 1, g = 2), "unused argument")
  x <- S(f = 1)
  expect_identical(
    outcome({
      x$g <- 2
      x
    })$refused,
    "r8_error_unknown_field"
  )
  expect_identical(
    outcome(r8conform(list(f = 1, g = 2), S))$refused,
    "unknown_field"
  )
  got <- outcome(r8conform(list(f = 1, g = 2), S, drop_members = TRUE))
  expect_identical(got$changes, "members_dropped")
  expect_identical(got$value, S(f = 1))
})
