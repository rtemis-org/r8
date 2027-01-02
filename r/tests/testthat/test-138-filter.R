# test-138-filter.R
# ::R8::
# 2026- EDG rtemis.org

# Rules that choose the rows of tables: what is kept, what is refused, and rules
# as values. The conformance corpus has the semantics of each operator.

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# A table of the namespace of this file.
declared <- function(name, columns, ...) {
  op <- options(r8.namespace = "filters")
  on.exit(options(op))
  new_table_type(name, columns = columns, ...)
}

# The rows of `x` that `rule` keeps, by a column of their numbers.
kept <- function(x, rule) r8filter(x, decided(rule), verbosity = 0L)$row

visits <- function() {
  r8to_raven(
    data.frame(
      row = 1:6,
      age = c(17, 18, NA, NaN, 80, 0),
      sex = c("f", "m", "f", NA, "m", "f"),
      stage = factor(c("I", "II", NA, "I", "III", "II")),
      day = as.Date("2020-01-01") + c(0, 1, NA, 3, 4, 5),
      at = as.POSIXct("2020-01-01", tz = "UTC") + c(0, 1, 2, NA, 4.25, 5),
      smoker = c(TRUE, FALSE, NA, TRUE, FALSE, TRUE),
      n = c(1L, NA, 3L, 4L, 5L, 6L)
    )
  )
}

test_that("a rule searches the strings of a text and of a factor column", {
  x <- r8to_raven(data.frame(
    row = 1:5,
    code = c("I21.4", "E11", NA, "", "xI21"),
    part = c("21", "e", "a", "", NA),
    site = factor(c("north", "south", "north", NA, "east"))
  ))
  expect_identical(kept(x, rule(contains(code, "I21"))), c(1L, 5L))
  expect_identical(kept(x, rule(starts_with(code, c("I21", "E")))), 1:2)
  expect_identical(kept(x, rule(ends_with(code, ".4"))), 1L)
  expect_identical(kept(x, rule(matches(code, "^[A-Z][0-9]"))), 1:2)
  expect_identical(kept(x, rule(contains(code, part))), c(1L, 4L))
  expect_identical(kept(x, rule(ends_with(site, "th"))), 1:3)
  expect_identical(kept(x, rule(nchar(site) == 4)), 5L)
  codes <- c("E11", "I10")
  expect_identical(kept(x, rule(contains(code, val(codes)))), 2L)
  y <- r8set(x, list(found = calc(starts_with(code, "I"))), verbosity = 0L)
  expect_identical(y$found, c(TRUE, FALSE, NA, FALSE, FALSE))
  # A function of R has another order of arguments or another syntax of patterns.
  for (call in list(
    quote(rule(grepl("I21", code))),
    quote(rule(startsWith(code, "I21")))
  )) {
    refuses(eval(call), "unknown_rule_function")
  }
  expect_error(
    rule(grepl("I21", code, fixed = TRUE)),
    "write `contains(code, \"I21\")`",
    fixed = TRUE
  )
  refuses(kept(x, rule(contains(code, ""))), "expression_problems")
  expect_identical(kept(x, rule(starts_with(to_lowercase(code), "i"))), 1L)
  z <- r8set(x, list(to = calc(to_uppercase(trim(site)))), verbosity = 0L)
  expect_identical(z$to, c("NORTH", "SOUTH", "NORTH", NA, "EAST"))
  refuses(kept(x, rule(to_lowercase(code) == "E11")), "expression_problems")
  refuses(rule(toupper(code) == "E11"), "unknown_rule_function")
  expect_error(calc(toupper(code)), "write `to_uppercase(code)`", fixed = TRUE)
  expect_error(
    calc(n_unique(code, na.rm = TRUE)),
    "write `n_distinct(code, na.rm = TRUE)`",
    fixed = TRUE
  )
  refuses(calc(substr(code, 1, 2)), "calc_host_function")
  toupper <- function(x) x
  refuses(calc(toupper(code)), "calc_host_function")
  z <- r8set(
    x,
    list(
      a = calc(replace(site, "th", "")),
      b = calc(replace_matches(site, "(o)(.)", "$2$1")),
      c = calc(extract_match(site, "(o)(.)", group = 2)),
      d = calc(extract_part(site, "o", 2)),
      e = calc(concat(site, "-", val(as.Date("2026-01-15"))))
    ),
    verbosity = 0L
  )
  expect_identical(z$a, c("nor", "sou", "nor", NA, "east"))
  expect_identical(z$b, c("nroth", "suoth", "nroth", NA, "east"))
  expect_identical(z$c, c("r", "u", "r", NA, NA))
  expect_identical(z$d, c("rth", "uth", "rth", NA, NA))
  expect_identical(z$e[[1L]], "north-2026-01-15")
  refuses(calc(extract_match(site, "(o)", 1)), "unknown_rule_argument")
  expect_error(
    calc(gsub("(o)", "\\1$", site)),
    'replace_matches(site, "(o)", "$1$$")',
    fixed = TRUE
  )
  refuses(kept(x, rule(matches(code, "("))), "expression_problems")
})

test_that("parse_double() reads the numbers of a text and of a factor column", {
  crp <- c("5.4", " 12 ", "NA", NA, "<0.3")
  x <- Raven(crp = crp, dose = factor(c("2.5", "10", "10", NA, "2.5")))
  z <- r8set(
    x,
    calcs(
      level = if (crp %in% c("NA", "<0.3")) NA else parse_double(crp),
      mg = parse_double(dose)
    ),
    verbosity = 0L
  )
  expect_identical(z$level, c(5.4, 12, NA, NA, NA))
  expect_identical(z$mg, c(2.5, 10, 10, NA, 2.5))
  # The refusal counts the rows, shows no string, and gives a call that runs.
  e <- expect_error(
    r8set(x, calcs(level = parse_double(crp))),
    class = "r8_error_expression_no_value"
  )
  m <- conditionMessage(e)
  expect_match(m, "`level` has no value in 2 rows.", fixed = TRUE)
  expect_match(m, "a string that is not a number in row 3", fixed = TRUE)
  expect_no_match(m, "12")
  given <- 'if (matches(x, "^[-+0-9.eE ]+$")) parse_double(x) else NA'
  expect_match(m, given, fixed = TRUE)
  y <- r8set(
    x,
    list(
      crp = calc(
        if (matches(crp, "^[-+0-9.eE ]+$")) parse_double(crp) else NA,
        type = type_double(allow_missing = TRUE)
      )
    ),
    verbosity = 0L
  )
  expect_identical(y$crp, z$level)
  # An empty string has a message of its own.
  e <- expect_error(r8set(Raven(v = c("1", " ")), calcs(n = parse_double(v))))
  expect_match(conditionMessage(e), "an empty string in row 2", fixed = TRUE)
  expect_error(calc(as.numeric(crp)), "write `parse_double(crp)`", fixed = TRUE)
  refuses(r8set(z, calcs(n = parse_double(level))), "expression_problems")
})

test_that("parse_date() reads the dates of a text and of a factor column", {
  day <- as.Date(c("2026-02-01", NA, "2025-12-31"))
  x <- Raven(
    iso = c("2026-02-01", NA, " 2025-12-31 "),
    uk = c("1/2/2026", NA, "31/12/2025"),
    named = factor(c("1 Feb 2026", NA, "31 dec 2025"))
  )
  z <- r8set(
    x,
    calcs(
      a = parse_date(iso),
      b = parse_date(uk, date_format = "%d/%m/%Y"),
      c = parse_date(named, date_format = "%d %b %Y")
    ),
    verbosity = 0L
  )
  for (n in c("a", "b", "c")) {
    expect_equal(as.Date(z[[n]]), day)
  }
  y <- r8filter(
    x,
    rule((parse_date(iso) >= "2026-01-01") %??% FALSE),
    verbosity = 0L
  )
  expect_identical(y$iso, "2026-02-01")
  e <- expect_error(
    r8set(x, calcs(day = parse_date(uk))),
    class = "r8_error_expression_no_value"
  )
  m <- conditionMessage(e)
  expect_match(
    m,
    "a string that does not read as a date in row 1",
    fixed = TRUE
  )
  expect_match(m, 'parse_date(x, date_format = "%d/%m/%Y")', fixed = TRUE)
  expect_no_match(m, "31/12")
  # The calls of R's function, and a format without its name.
  expect_error(
    calc(as.Date(uk, format = "%d/%m/%Y")),
    'write `parse_date(uk, date_format = "%d/%m/%Y")`',
    fixed = TRUE
  )
  expect_error(
    rule(iso >= as.Date("2026-01-01")),
    'write `"2026-01-01"`',
    fixed = TRUE
  )
  expect_error(
    calc(parse_date(uk, "%d/%m/%Y")),
    "must be given by its name",
    fixed = TRUE
  )
  refuses(
    r8set(x, calcs(day = parse_date(uk, date_format = "%d/%m/%y"))),
    "expression_problems"
  )
})

test_that("date() and hour() read the clocks of the zone of a column", {
  at <- as.POSIXct("2026-03-28 22:30:00", tz = "UTC") + 3600 * 0:4
  attr(at, "tzone") <- "Europe/Oslo"
  x <- Raven(oslo = at, unset = as.POSIXct(as.numeric(at), tz = ""))
  z <- r8set(
    x,
    calcs(
      day = date(oslo),
      hour = hour(oslo),
      tokyo = with_time_zone(unset, "Asia/Tokyo"),
      tokyo_hour = hour(with_time_zone(unset, time_zone = "Asia/Tokyo"))
    ),
    verbosity = 0L
  )
  clock <- as.POSIXlt(at)
  expect_equal(as.Date(z$day), as.Date(format(at, "%Y-%m-%d")))
  expect_identical(as.integer(z$hour), clock$hour)
  expect_identical(attr(z$tokyo, "tzone"), "Asia/Tokyo")
  expect_equal(as.numeric(z$tokyo), as.numeric(at))
  expect_identical(
    as.integer(z$tokyo_hour),
    as.POSIXlt(at, tz = "Asia/Tokyo")$hour
  )
  y <- r8filter(x, rule(hour(oslo) >= 23), verbosity = 0L)
  expect_identical(nrow(y), 1L)
  e <- expect_error(
    r8set(x, calcs(h = hour(unset))),
    class = "r8_error_expression_problems"
  )
  expect_match(
    conditionMessage(e),
    'as in `hour(with_time_zone(unset, "Europe/Oslo"))`',
    fixed = TRUE
  )
})

test_that("year(), month(), day(), and weekday() read a date and a date-time", {
  day <- as.Date("2024-02-28") + 0:7
  at <- as.POSIXct("2023-12-31 23:30:00", tz = "Europe/Oslo") + 3600 * 0:7
  z <- r8set(
    Raven(day = day, at = at),
    calcs(
      year = year(at),
      month = month(day),
      of_month = day(day),
      weekday = weekday(day)
    ),
    verbosity = 0L
  )
  expect_identical(as.integer(z$year), as.POSIXlt(at)$year + 1900L)
  expect_identical(as.integer(z$month), as.POSIXlt(day)$mon + 1L)
  expect_identical(as.integer(z$of_month), as.POSIXlt(day)$mday)
  expect_identical(as.integer(z$weekday), as.integer(format(day, "%u")))
})

test_that("weekday_name() and month_name() give ordered factors of all names", {
  day <- as.Date(c("2026-01-05", "2026-02-01", NA))
  x <- Raven(day = day)
  z <- r8set(
    x,
    calcs(weekday = weekday_name(day), month = month_name(day)),
    verbosity = 0L
  )
  weekdays <- c(
    "Monday",
    "Tuesday",
    "Wednesday",
    "Thursday",
    "Friday",
    "Saturday",
    "Sunday"
  )
  want <- factor(c("Monday", "Sunday", NA), levels = weekdays, ordered = TRUE)
  expect_identical(z$weekday, want)
  expect_identical(levels(z$month), month.name)
  expect_true(is.ordered(z$month))
  expect_identical(as.character(z$month), c("January", "February", NA))
  early <- r8filter(
    x,
    rule((weekday_name(day) < "Saturday") %??% FALSE),
    verbosity = 0L
  )
  expect_identical(early$day, day[[1L]])
  y <- r8summarize(z, calcs(n = n()), by = "weekday", verbosity = 0L)
  expect_true(is.ordered(y$weekday))
  s <- r8summarize(
    x,
    calcs(first = weekday_name(min(day, na.rm = TRUE))),
    verbosity = 0L
  )
  expect_identical(as.character(s$first), "Monday")
})

test_that("the functions of the time between two times give R's difftime()", {
  start <- as.POSIXct("2026-03-28 22:30:00", tz = "Europe/Oslo") + 3600 * 0:4
  end <- start + c(60, -90, 86400, 0, 5400)
  attr(end, "tzone") <- "UTC"
  day <- as.Date("2024-02-28") + 0:4
  z <- r8set(
    Raven(start = start, end = end, day = day),
    calcs(
      minutes = minutes_between(start, end),
      hours = hours_between(start, end),
      days = days_between(start, end),
      since = days_between("2024-03-01", day)
    ),
    verbosity = 0L
  )
  apart <- function(units) as.numeric(difftime(end, start, units = units))
  expect_equal(z$minutes, apart("mins"))
  expect_equal(z$hours, apart("hours"))
  expect_equal(z$days, apart("days"))
  expect_identical(z$since, as.numeric(day - as.Date("2024-03-01")))
  e <- expect_error(
    r8set(z, calcs(d = day - "2024-03-01")),
    class = "r8_error_expression_problems"
  )
  expect_match(
    conditionMessage(e),
    'days_between("2024-03-01", day)',
    fixed = TRUE
  )
})

test_that("years_between() counts birthdays and the share of a year", {
  x <- Raven(
    birth = as.Date(c("2008-05-05", "2004-02-29", "2004-02-29", NA)),
    visit = as.Date(c("2026-05-05", "2022-03-01", "2022-02-28", "2026-01-01"))
  )
  z <- r8set(x, calcs(age = years_between(birth, visit)), verbosity = 0L)
  expect_identical(z$age, c(18, 18, 17 + 364 / 365, NA))
  adults <- r8filter(
    x,
    rule((years_between(birth, visit) >= 18) %??% FALSE),
    verbosity = 0L
  )
  expect_identical(nrow(adults), 2L)
})

test_that("parse_logical() reads the logicals of a text and of a factor column", {
  x <- Raven(
    a = c("TRUE", NA, " false "),
    b = factor(c("yes", NA, "no")),
    c = c("yes", "no", "unknown")
  )
  z <- r8set(
    x,
    calcs(
      p = parse_logical(a),
      q = parse_logical(
        b,
        false_strings = c("no", "none"),
        true_strings = "yes"
      ),
      r = if (c == "unknown") {
        NA
      } else {
        parse_logical(c, true_strings = "yes", false_strings = "no")
      }
    ),
    verbosity = 0L
  )
  expect_identical(z$p, c(TRUE, NA, FALSE))
  expect_identical(z$q, c(TRUE, NA, FALSE))
  expect_identical(z$r, c(TRUE, FALSE, NA))
  y <- r8filter(x, rule(parse_logical(a) %??% FALSE), verbosity = 0L)
  expect_identical(y$c, "yes")
  e <- expect_error(
    r8set(x, calcs(v = parse_logical(c))),
    class = "r8_error_expression_no_value"
  )
  expect_match(
    conditionMessage(e),
    'parse_logical(x, true_strings = "yes", false_strings = "no")',
    fixed = TRUE
  )
  # One list without the other, a list without its name, and R's function.
  refuses(
    r8set(x, calcs(v = parse_logical(c, true_strings = "yes"))),
    "expression_problems"
  )
  expect_error(
    calc(parse_logical(c, "yes", "no")),
    "must be given by its name",
    fixed = TRUE
  )
  expect_error(calc(as.logical(a)), "write `parse_logical(a)`", fixed = TRUE)
})

test_that("r8filter() keeps the rows where a rule is true", {
  x <- visits()
  expect_identical(kept(x, rule(age >= 18)), c(2L, 5L))
  expect_identical(kept(x, rule(!(age >= 18))), c(1L, 6L))
  expect_identical(kept(x, rule(is.na(age))), 3:4)
  y <- r8to_raven(data.frame(row = 1:3, v = c(1, NA, NaN)))
  expect_identical(kept(y, rule(is.nan(v))), 3L)
  expect_identical(kept(y, rule(is.na(v) && !is.nan(v))), 2L)
  expect_identical(kept(y, rule(is.nan(v + 1))), 3L)
  expect_identical(kept(x, rule(age >= 18 || smoker)), c(1L, 2L, 4L, 5L, 6L))
  expect_identical(kept(x, rule(smoker)), c(1L, 4L, 6L))
  expect_identical(kept(x, rule(sex == "f" && n > 1)), c(3L, 6L))
  expect_identical(kept(x, rule(sex %in% c("f", "x"))), c(1L, 3L, 6L))
  expect_identical(kept(x, rule(stage == "II")), c(2L, 6L))
  expect_identical(kept(x, rule(stage != "II")), c(1L, 4L, 5L))
  expect_identical(kept(x, rule(nchar(sex) == 1)), c(1:3, 5:6))
  expect_identical(kept(x, rule(n_chars(sex) == 1)), c(1:3, 5:6))
  expect_identical(kept(x, rule(pmin(n, 4) == 4)), 4:6)
  # Filters keep the type, the order, and every column.
  smokers <- r8filter(x, rule(smoker %??% FALSE), verbosity = 0L)
  expect_identical(names(smokers), names(x))
  expect_s3_class(smokers, "R8::Raven")
  expect_identical(kept(x, rule(n > 100)), integer())
  empty <- x[integer(), ]
  expect_identical(nrow(r8filter(empty, rule(age > mean(age)))), 0L)
})

test_that("%in% one value is membership, as in R", {
  site <- c("north", "nor", "", "south", NA, "northern")
  x <- Raven(
    row = 1:6,
    site = site,
    area = factor(site),
    day = as.Date("2020-01-01") + 0:5,
    at = as.POSIXct("2020-01-01", tz = "UTC") + 0:5,
    n = 1:6,
    d = c(1, 1.5, 2, 1, NA, 11),
    ok = c(TRUE, FALSE, NA, TRUE, FALSE, TRUE)
  )
  expect_identical(kept(x, rule(site %in% "north")), 1L)
  expect_identical(kept(x, rule(site %in% ("north"))), 1L)
  expect_identical(kept(x, rule(area %in% "north")), 1L)
  expect_identical(x[rule((site %in% "north") %??% FALSE), ]$row, 1L)
  expect_identical(kept(x, rule(!(site %in% "north"))), c(2:4, 6L))
  expect_identical(kept(x, rule(!(area %in% "north"))), c(2:4, 6L))
  one <- "north"
  expect_identical(kept(x, rule(site %in% val(one))), 1L)
  expect_identical(kept(x, rule(site %in% "")), 3L)
  since <- as.Date("2020-01-02")
  expect_identical(kept(x, rule(day %in% "2020-01-02")), 2L)
  expect_identical(kept(x, rule(day %in% val(since))), 2L)
  at <- as.POSIXct("2020-01-01 00:00:02", tz = "UTC")
  expect_identical(kept(x, rule(at %in% val(at))), 3L)
  expect_identical(kept(x, rule(n %in% 3L)), 3L)
  expect_identical(kept(x, rule(d %in% 1)), c(1L, 4L))
  expect_identical(kept(x, rule(d %in% -1)), integer())
  expect_identical(kept(x, rule(ok %in% TRUE)), c(1L, 4L, 6L))
  expect_identical(
    r8set(x, list(hit = calc(site %in% "north")))$hit[1:3],
    site[1:3] == "north"
  )
  # One value and `c()` of it are one rule, which prints as it reads back.
  r <- rule(site %in% "north", id = "r", description = "d")
  expect_equal(r, rule(site %in% c("north"), id = "r", description = "d"))
  expect_output(print(r), "site %in% c(\"north\")", fixed = TRUE)
  refuses(rule(site %in% NA), "rule_compares_na")
})

test_that("%in% finds a value where `==` does, in a list, a vector, or a factor", {
  x <- Raven(
    row = 1:3,
    site = c("north", "nor", NA),
    city = c("north", "south", "nor"),
    n = 1:3
  )
  says <- function(rule, ...) {
    e <- expect_error(
      r8filter(x, rule),
      class = "r8_error_expression_problems"
    )
    expect_identical(e$problems$code, "rule_type")
    for (text in c(...)) {
      expect_match(conditionMessage(e), text, fixed = TRUE)
    }
  }
  search <- "`%in%` must search a list or a vector, not a string"
  says(
    rule("nor" %in% site),
    search,
    "write `site == \"nor\"` or `site %in% c(\"nor\")`"
  )
  says(rule(site %in% city), search, "write `site == city`")
  apart <- "must compare two values of one type, not a number and a string"
  says(rule(n %in% c("1", "2")), apart)
  says(rule(n %in% "1"), apart)
})

test_that("a type's rule with %in% one value refuses a part of the value", {
  op <- options(r8.namespace = "filters")
  on.exit(options(op))
  only <- rule(kind %in% "north", id = "only", description = "kind is north")
  Site <- new_struct(
    "OneSite",
    fields = list(kind = type_character()),
    rules = list(only)
  )
  expect_identical(Site(kind = "north")$kind, "north")
  for (part in c("or", "nor", "")) {
    refuses(Site(kind = part), "value_problems")
  }
  Sites <- declared(
    "OneSiteRows",
    list(kind = type_character()),
    rules = list(only)
  )
  expect_identical(nrow(Sites(kind = c("north", "north"))), 2L)
  refuses(Sites(kind = c("north", "or")), "value_problems")
})

test_that("a rule on numbers keeps what R's condition keeps", {
  set.seed(1)
  n <- 3000L
  d <- data.frame(
    row = seq_len(n),
    x = rnorm(n),
    y = sample(c(NA, NaN, Inf, -Inf, 0, 1.5), n, TRUE),
    i = sample(c(NA, -3:3), n, TRUE),
    s = sample(c(NA, "a", "bb", "\u00e9"), n, TRUE),
    f = factor(sample(c(NA, "u", "v"), n, TRUE))
  )
  r <- r8to_raven(d)
  same <- function(rule, rows) expect_identical(kept(r, rule), which(rows))
  same(rule(x > 0.5), d$x > 0.5)
  same(rule(x + y * 2 >= i), d$x + d$y * 2 >= d$i)
  same(rule(abs(x) < 1 && !is.na(i)), abs(d$x) < 1 & !is.na(d$i))
  same(rule(i > 0 || y == 0), d$i > 0 | d$y == 0)
  same(rule(!(i > 0 && y == 0)), !(d$i > 0 & d$y == 0))
  same(rule(sqrt(abs(x)) > 1), sqrt(abs(d$x)) > 1)
  same(rule(exp(x) > 2), exp(d$x) > 2)
  same(rule(log(abs(x)) > 0), log(abs(d$x)) > 0)
  same(rule(round(x) == i), round(d$x) == d$i)
  same(rule(x > mean(x)), d$x > mean(d$x))
  same(rule(x == max(x) || x == min(x)), d$x == max(d$x) | d$x == min(d$x))
  same(rule(sum(x) > x), sum(d$x) > d$x)
  same(rule(pmax(x, i) > 1), pmax(d$x, d$i) > 1)
  same(rule(s == "\u00e9"), d$s == "\u00e9")
  same(rule(s != "a"), d$s != "a")
  same(rule(f == "u"), d$f == "u")
  same(rule(if (x > 0) y > 0 else i > 0), ifelse(d$x > 0, d$y > 0, d$i > 0))
  # Strings of another encoding are the same text.
  latin <- Raven(s = iconv(c("\u00e9", "a"), "UTF-8", "latin1"))
  expect_identical(nrow(r8filter(latin, rule(s == "\u00e9"))), 1L)
})

test_that("a column is an ALTREP vector, a view, or a vector", {
  x <- Raven(i = 1:1e5, d = as.numeric(1:1e5))
  expect_identical(kept(Raven(row = 1:1e5), rule(row > 99998)), 99999:100000)
  expect_identical(nrow(r8filter(x, rule(i == d && d > 99990))), 10L)
  y <- Raven(a = x$i, b = x$d)
  expect_identical(nrow(r8filter(y, rule(a == b && b > 99990))), 10L)
})

test_that("dates and date-times are compared with text and with R's values", {
  x <- visits()
  expect_identical(kept(x, rule(day >= "2020-01-04")), 4:6)
  since <- as.Date("2020-01-04")
  expect_identical(kept(x, rule(day >= val(since))), 4:6)
  expect_identical(kept(x, rule(day %in% val(since + 0:1))), 4:5)
  expect_message(
    expect_identical(nrow(r8filter(x, rule((day == max(day)) %??% FALSE))), 0L),
    class = "r8_info_rule_aggregate_na"
  )
  expect_identical(kept(x[-3, ], rule(day == max(day))), 6L)
  at <- as.POSIXct("2020-01-01 00:00:04.25", tz = "UTC")
  expect_identical(kept(x, rule(at >= val(at))), 5:6)
  expect_identical(kept(x, rule(at > "2020-01-01T00:00:04Z")), 5:6)
  refuses(r8filter(x, rule(day >= "2020-13-01")), "expression_problems")
  refuses(
    r8filter(x, rule(at >= "2020-01-01")),
    "expression_problems"
  )
  expect_error(
    rule(day >= val(as.Date(NA))),
    class = "r8_error_val_not_constant"
  )
})

test_that("val() is R's value, taken when rule() runs", {
  x <- visits()
  older <- function(x, age) kept(x, rule(age >= val(age)))
  expect_identical(older(x, 80), 5L)
  rules <- lapply(c(18, 80), function(a) rule(age >= val(a)))
  expect_identical(lapply(rules, function(r) kept(x, r)), list(c(2L, 5L), 5L))
  cutoff <- 18
  at <- rule(age >= val(cutoff))
  cutoff <- 80
  expect_identical(kept(x, at), c(2L, 5L))
})

test_that("a rule is a value: it is saved, combined, and applied to other tables", {
  x <- visits()
  adult <- rule(age >= 18)
  woman <- rule(sex == "f")
  expect_identical(kept(x, !adult), c(1L, 6L))
  expect_identical(kept(x, !adult & woman), c(1L, 6L))
  expect_identical(kept(x, adult | woman), c(1:3, 5:6))
  expect_identical(!(adult & woman), !(adult & woman))
  expect_identical(
    unclass(adult & woman),
    unclass(rule(age >= 18 && sex == "f"))
  )
  back <- unserialize(serialize(adult, NULL))
  expect_identical(kept(x, back), kept(x, adult))
  other <- Raven(age = c(3, 30), name = c("a", "b"))
  expect_identical(r8filter(other, adult)$name, "b")
  # One rule checks the rows of a type and chooses those of another table.
  Adults <- declared("Adults", list(age = type_double()), rules = list(adult))
  expect_error(Adults(age = 3), class = "r8_error_value_problems")
  expect_identical(r8filter(other, adult)$age, 30)
  # A negated rule states another requirement, so that it has no message.
  named <- rule(age >= 18, description = "age is 18 or more.", id = "ADULT")
  expect_identical(unclass(!named), unclass(!adult))
  some <- rule(age > 1, when = sex == "f")
  with_when <- function(expr, place) {
    expect_error(
      expr,
      paste("The rule", place, "must have no `when`."),
      fixed = TRUE,
      class = "r8_error_rule_with_when"
    )
  }
  with_when(!some, "after `!`")
  with_when(some & adult, "before `&`")
  with_when(adult | some, "after `|`")
  with_when(some %??% FALSE, "before `%??%`")
  with_when(adult %??% some, "after `%??%`")
  # A type with the rule that the suggestion writes accepts the same values.
  of_type <- function(name, r) {
    fields <- list(
      sex = type_character(allow_missing = TRUE),
      age = type_double(allow_missing = TRUE)
    )
    declared(name, fields, rules = list(r))
  }
  a <- of_type("WithWhen", rule(age >= 18, when = sex == "f"))
  b <- of_type("WithinRule", rule(!(sex == "f") || age >= 18))
  accepts <- function(type, sex, age) {
    tryCatch(
      is.object(type(sex = sex, age = age)),
      r8_error_value_problems = function(e) FALSE
    )
  }
  for (sex in c("f", "m", NA)) {
    for (age in c(30, 3, NA)) {
      holds <- !identical(list(sex, age), list("f", 3))
      expect_identical(accepts(a, sex, age), holds)
      expect_identical(accepts(b, sex, age), holds)
    }
  }
  expect_error(adult & TRUE, class = "r8_error_not_rule")
  expect_error(
    adult == woman,
    class = "r8_error_operator_of_rule"
  )
})

test_that("a saved rule takes `%??%`, in every call that takes a rule", {
  x <- Raven(row = 1:3, age = c(30, NA, 12), ok = c(TRUE, NA, NA))
  adult <- rule(age >= 18, description = "age is 18 or more.", id = "ADULT")
  out <- adult %??% FALSE
  expect_identical(unclass(out), unclass(rule((age >= 18) %??% FALSE)))
  expect_identical(r8filter(x, out)$row, 1L)
  expect_identical(r8filter(x, adult %??% TRUE)$row, 1:2)
  expect_identical(x[adult %??% FALSE, ]$row, 1L)
  expect_identical(r8filter(x, !adult %??% FALSE)$row, 2:3)
  expect_identical(r8filter(x, adult %??% rule(!is.na(ok)) %??% FALSE)$row, 1L)
  keep <- function(x, r) r8filter(x, r %??% TRUE)
  expect_identical(keep(x, adult)$row, 1:2)
  f <- tempfile(fileext = ".csv")
  r8write_table(x, f, verbosity = 0L)
  y <- r8read_table(f, filter = adult %??% FALSE, verbosity = 0L)
  expect_identical(y$row, 1L)
  expect_error(
    c(1, NA) %??% 0,
    "Outside `rule()` and `calc()`, `%??%` must follow a rule, not a numeric",
    fixed = TRUE,
    class = "r8_error_coalesce_outside_rule"
  )
  for (e in expression(adult %??% NA, adult %??% 0)) {
    expect_error(
      eval(e),
      "After a rule, `%??%` must be followed by TRUE, FALSE, or a rule, not",
      fixed = TRUE,
      class = "r8_error_coalesce_outside_rule"
    )
  }
})

test_that("a number with a sign is a constant", {
  r <- Raven(y = c(-1, 0, 1), k = c(-2L, 0L, 2L))
  expect_identical(r8filter(r, rule(y == -1))$y, -1)
  expect_identical(r8filter(r, rule(y == +1))$y, 1)
  expect_identical(r8filter(r, rule(y == (-1)))$y, -1)
  expect_identical(r8filter(r, rule(k == -2L))$k, -2L)
  expect_identical(r8filter(r, rule(y %in% c(-1, 1)))$y, c(-1, 1))
  expect_identical(rule(y == -1), rule(y == val(-1)))
  expect_output(print(rule(y %in% c(-1, 1))), "y %in% c(-1, 1)", fixed = TRUE)
  declares <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  declares(rule(y == NA), "rule_compares_na")
  declares(rule(y > NaN), "rule_compares_nan")
  declares(rule(y %in% c(1, NaN)), "rule_compares_nan")
  declares(rule(y %in% c(1, NA)), "rule_array_na")
  # An error of a rule is that error, whatever the names in it.
  declares(r8filter(r, rule(y == NA)), "rule_compares_na")
  declares(r[rule(y == NA), ], "rule_compares_na")
})

test_that("Inf, -Inf, and NaN are constants of a rule and a calculation", {
  x <- r8to_raven(list(y = c(1, Inf, -Inf, NaN)), verbosity = 0L)
  expect_identical(r8filter(x, rule((y == -Inf) %??% FALSE))$y, -Inf)
  expect_identical(r8filter(x, rule((y < Inf) %??% FALSE))$y, c(1, -Inf))
  expect_identical(
    r8filter(x, rule((y %in% c(1, Inf)) %??% FALSE))$y,
    c(1, Inf)
  )
  expect_identical(rule(y < 1e400), rule(y < Inf))
  expect_output(
    print(rule(y %in% c(1, -Inf))),
    "y %in% c(1, -Inf)",
    fixed = TRUE
  )
  made <- r8set(x, calcs(a = NaN, b = if (y > 0) Inf else y), verbosity = 0L)
  expect_identical(made$a, rep(NaN, 4L))
  # R's `if` of a comparison with NaN is missing.
  expect_identical(made$b, c(Inf, Inf, -Inf, NA))
  limit <- Inf
  expect_identical(rule(y < val(limit)), rule(y < Inf))
  expect_identical(rule(y %in% val(c(1, -limit))), rule(y %in% c(1, -Inf)))
  limit <- NaN
  expect_error(
    r8filter(x, rule(y > val(limit))),
    class = "r8_error_rule_compares_nan"
  )
})

test_that("`%??%` decides a row whose condition is missing", {
  x <- r8to_raven(list(y = c(1, NA, -1, NaN), z = 1:4), verbosity = 0L)
  at <- function(rule) r8filter(x, rule, verbosity = 1L)$z
  expect_silent(expect_identical(at(rule((y > 0) %??% FALSE)), 1L))
  expect_silent(expect_identical(at(rule((y > 0) %??% TRUE)), c(1L, 2L, 4L)))
  none <- 0
  given <- rule((y %??% val(none) == 0) %??% FALSE)
  expect_identical(r8filter(x, given)$z, 2L)
})

test_that("a rule is checked against the columns before a row is read", {
  x <- visits()
  refuses(
    r8filter(x, rule(Age >= 18)),
    "expression_problems"
  )
  refuses(r8filter(x, rule(sex > 2)), "expression_problems")
  refuses(r8filter(x, rule(sex == 2)), "expression_problems")
  refuses(r8filter(x, rule(age + 1)), "expression_problems")
  refuses(r8filter(x, rule(age$x > 1)), "expression_problems")
  refuses(r8filter(x, rule(is.null(age))), "expression_problems")
  refuses(r8filter(x, rule(length(age) > 1)), "expression_problems")
  refuses(r8filter(x, rule(age > 1, when = n > 2)), "expression_problems")
  e <- expect_error(
    r8filter(x, age >= 18),
    class = "r8_error_column_name_unquoted"
  )
  expect_match(conditionMessage(e), "rule(age >= 18)", fixed = TRUE)
  expect_error(r8filter(x, TRUE), class = "r8_error_not_rule")
  expect_error(r8filter(iris, rule(a > 1)), class = "r8_error_not_r8_table")
  # A column of a declared type that this value does not have.
  Labs <- declared(
    "Labs",
    list(a = type_double(), b = column(type_double(), required = FALSE)),
    rules = list(rule(b > a))
  )
  refuses(r8filter(Labs(a = 1), rule(b > 1)), "expression_problems")
})

test_that("a row where the rule is NaN is refused, and an error in a row stops a filter", {
  x <- Raven(row = 1:4, a = c(1, 0, NA, 4))
  m <- refuses(r8filter(x, rule(a / a > 0)), "condition_missing")
  expect_identical(kept(x, rule(a / a > 0)), c(1L, 4L))
  expect_match(
    conditionMessage(m),
    "because `a` is missing or a calculation of the condition is NaN in them",
    fixed = TRUE
  )
  expect_match(conditionMessage(m), "A calculation is NaN in 1 of them")
  expect_identical(kept(x, rule(log(a - 2) > 0)), 4L)
  expect_identical(kept(x, rule(sqrt(a - 2) > 0)), 4L)
  # A quotient of a number other than 0 and 0 is infinite, and compares.
  expect_identical(kept(x, rule(1 / a > 0.5)), 1:2)
  # An error stops it, unless another part decides the row.
  refuses(r8filter(x, rule(12L %/% as_integer(a) > 4L)), "expression_no_value")
  expect_identical(kept(x, rule(a != 0 && 12L %/% as_integer(a) > 4L)), 1L)
  expect_identical(kept(x, rule(12L %/% as_integer(a) > 4L && a != 0)), 1L)
})

test_that("names of columns are whole, and `$` makes a path", {
  x <- Raven(
    row = 1:2,
    Petal.Width = c(1, 2),
    `Age (years)` = c(10, 50),
    .x = c(5, 6)
  )
  expect_identical(kept(x, rule(Petal.Width > 1)), 2L)
  expect_identical(kept(x, rule(`Age (years)` > 40)), 2L)
  expect_identical(kept(x, rule(.x > 5)), 2L)
  expect_identical(
    format(rule(Petal.Width > 1)),
    "<r8 rule> Petal.Width > 1"
  )
  expect_identical(
    format(rule(`Age (years)` > 40)),
    "<r8 rule> `Age (years)` > 40"
  )
  # A symbol with a dot is no path into a struct.
  expect_error(
    declare_in(
      "filters",
      new_struct(
        "P",
        fields = list(kernel = type_semi_structured()),
        rules = list(rule(kernel.gamma > 1))
      )
    ),
    class = "r8_error_declaration_failed"
  )
})

test_that("the rows of a declared table are checked by column", {
  Labs <- declared(
    "Labs2",
    list(
      a = type_double(),
      b = column(type_double(), required = FALSE),
      s = type_factor(c("lo", "hi"), allow_missing = TRUE)
    ),
    rules = list(rule(b > a), rule(s == "hi" || a > 0), rule(a / a > 0))
  )
  # A column that may be absent: its rule holds for a value without it.
  expect_s3_class(Labs(a = 1, s = factor("lo", c("lo", "hi"))), "r8_table")
  hi <- factor(c("hi", "lo"), c("lo", "hi"))
  expect_s3_class(Labs(a = 1:2 / 1, b = c(3, 4), s = hi), "r8_table")
  expect_error(
    Labs(a = c(1, 2), b = c(3, 2), s = hi),
    class = "r8_error_value_problems"
  )
  expect_error(Labs(a = c(1, -2), s = hi), class = "r8_error_value_problems")
  expect_error(Labs(a = c(0, 1), s = hi), class = "r8_error_value_problems")
  expect_error(
    declared("L3", list(a = type_double()), rules = list(rule(mean(a) > 1))),
    class = "r8_error_declaration_failed"
  )
  expect_error(
    declared(
      "L3",
      list(a = type_double(), b = type_double()),
      rules = list(rule(min(a, b) > 1))
    ),
    class = "r8_error_declaration_failed"
  )
  expect_error(
    declared(
      "L3",
      list(s = type_factor(c("lo", "hi"))),
      rules = list(rule(s == "mid"))
    ),
    class = "r8_error_declaration_failed"
  )
})

test_that("r8select() gives columns by name, and x[, j] by position", {
  x <- visits()
  expect_identical(names(r8select(x, c("sex", "age"))), c("sex", "age"))
  expect_identical(names(x[, 2:1]), c("age", "row"))
  refuses(r8select(x, "Age"), "unknown_column")
  refuses(r8select(x, c("age", "age")), "value_problems_argument")
  # A position is the type of no method; the refusal names the columns there.
  e <- expect_error(r8select(x, 2:1), class = "r8_error_method_missing")
  expect_identical(
    conditionMessage(e),
    paste0(
      "`columns` must be a character vector, an each(), or a list, not an integer vector. [method_missing]\n",
      "    Expected: a character vector, an each(), or a list\n",
      "    Received: an integer vector\n",
      "  Suggestion: positions 2 and 1 are the columns `age` and `row`: columns = c(\"age\", \"row\");\n",
      "              each() selects columns by name, base type, or pattern"
    )
  )
  for (bad in list(
    -1,
    99,
    NA_real_,
    TRUE,
    NULL,
    factor("age"),
    rule(age > 1)
  )) {
    expect_error(r8select(x, bad), class = "r8_error_method_missing")
  }
  expect_error(r8select(x, age), class = "r8_error_column_name_unquoted")
  # The print names the generic as R reaches it, and records host-neutrally.
  expect_identical(format(r8select)[[1L]], "<r8 generic R8::r8select>")
  e <- tryCatch(r8select(x, "Age"), error = identity)
  expect_identical(e[["function_name"]], "R8::select")
  # The check of the method's arguments names the generic, as the user calls it.
  e <- tryCatch(r8select(x, c("age", "age")), error = identity)
  expect_identical(e[["function_name"]], "R8::select")
  Labs <- declared("Labs4", list(a = type_double(), b = type_double()))
  expect_message(
    r <- r8select(Labs(a = 1, b = 2), "a"),
    class = "r8_info_type_changed"
  )
  expect_s3_class(r, "R8::Raven")
})

test_that("an aggregate that keeps a missing cell is stated with the rows kept", {
  x <- visits()
  m <- expect_message(
    out <- r8filter(x, rule((n > mean(n)) %??% FALSE)),
    class = "r8_info_rule_aggregate_na"
  )
  expect_identical(nrow(out), 0L)
  expect_s3_class(m, "r8_cost")
  expect_identical(m[["function_name"]], "R8::filter")
  expect_identical(
    conditionMessage(m),
    paste0(
      "`mean(n)` is missing, since `n` holds missing cells; the rule keeps 0 of 6 rows. [rule_aggregate_na]\n",
      "  Suggestion: leave out the missing cells with `mean(n, na.rm = TRUE)`\n"
    )
  )
  # A rule whose missing aggregate changes the rows it keeps without emptying
  # them, and `x[rule, ]`.
  m <- expect_message(
    out <- x[rule((n > mean(n) || sex == "m") %??% FALSE), ],
    class = "r8_info_rule_aggregate_na"
  )
  expect_identical(out$row, c(2L, 5L))
  expect_identical(m[["function_name"]], "base::[")
  # `x[rule, j] <- value` writes the rows that the rule keeps.
  m <- expect_message(
    x[rule((n > mean(n) || sex == "m") %??% FALSE), "smoker"] <- TRUE,
    class = "r8_info_rule_aggregate_na"
  )
  expect_identical(x$smoker, c(TRUE, TRUE, NA, TRUE, TRUE, TRUE))
  expect_identical(m[["function_name"]], "base::[<-")
  # `na.rm = TRUE`, `is.na()`, a column without a missing cell, and
  # `verbosity = 0` raise none.
  expect_no_message(r8filter(x, rule((n > mean(n, na.rm = TRUE)) %??% FALSE)))
  expect_no_message(r8filter(x, rule(is.na(mean(n)))))
  expect_no_message(r8filter(x, rule(row > mean(row))))
  expect_no_condition(r8filter(
    x,
    rule((n > mean(n)) %??% FALSE),
    verbosity = 0L
  ))
  # A command prints the first message of each function and counts its
  # further calls.
  command_end()
  out <- printed(
    for (i in 1:3) {
      r8filter(x, rule((n > mean(n)) %??% FALSE))
    }
  )
  expect_length(out, 2L)
  expect_identical(
    command_end(),
    "`r8filter()` met a rule whose aggregate is missing in 2 further calls. [rule_aggregate_na_repeated]\n"
  )
})

test_that("the rows where a condition is missing are counted, with the columns", {
  x <- visits()
  e <- refuses(r8filter(x, rule(age > 0)), "condition_missing")
  expect_identical(
    conditionMessage(e),
    paste0(
      "The condition `age > 0` is missing in 2 of 6 rows because `age` is missing or NaN in them, ",
      "first in row 3. [condition_missing]\n",
      "  `age` is missing in 1 of them\n",
      "  `age` is NaN in 1 of them\n",
      "  Suggestion: leave these rows out with `(age > 0) %??% FALSE`;\n",
      "              keep them with `(age > 0) %??% TRUE`"
    )
  )
  # The two conditions that the message suggests: each gives the rows that it states.
  out <- expect_silent(r8filter(x, rule((age > 0) %??% FALSE)))
  all <- expect_silent(r8filter(x, rule((age > 0) %??% TRUE)))
  expect_identical(nrow(all), nrow(out) + 2L)
  # A row that one column decides is false, and has its answer.
  both <- Raven(a = c(1, NA, 3, NA), b = c(NA, 0, 1, NA))
  m <- conditionMessage(
    refuses(r8filter(both, rule(a > 0 && b > 0)), "condition_missing")
  )
  expect_match(m, "2 of 4 rows because `a` or `b` is missing", fixed = TRUE)
  expect_match(m, "`a` is missing in 1 of them", fixed = TRUE)
  expect_match(m, "`b` is missing in 2 of them", fixed = TRUE)
  # No row has an answer.
  none <- Raven(a = c(NA_real_, NA_real_))
  e <- refuses(r8filter(none, rule(a > 0)), "condition_missing")
  expect_match(conditionMessage(e), "missing in all 2 rows", fixed = TRUE)
})

test_that("the message repeats the condition as the call writes it", {
  x <- Raven(d1 = c(0.1, 0.5, NA), d2 = c(1, 2, 3))
  lo <- mean(c(0.1, 0.2, 0.4))
  said <- function(expr) conditionMessage(refuses(expr, "condition_missing"))
  named <- "out with `(d1 > val(lo)) %??% FALSE`"
  expect_match(said(r8filter(x, rule(d1 > val(lo)))), named, fixed = TRUE)
  expect_match(said(x[rule(d1 > val(lo)), ]), named, fixed = TRUE)
  expect_match(said(x |> r8filter(rule((d1 > val(lo))))), named, fixed = TRUE)
  y <- x
  expect_match(said(y[rule(d1 > val(lo)), "d2"] <- 0), named, fixed = TRUE)
  expect_identical(nrow(r8filter(x, rule((d1 > val(lo)) %??% TRUE))), 2L)
  m <- said(r8filter(x, rule(d1 > val(lo) | d2 > 9)))
  expect_match(m, "`(d1 > val(lo) | d2 > 9) %??% FALSE`", fixed = TRUE)
  # A rule that the call names gives its numbers at 15 digits.
  low <- rule(d1 > val(lo))
  number <- "`(d1 > 0.233333333333333) %??% FALSE`"
  expect_match(said(r8filter(x, low)), number, fixed = TRUE)
  expect_match(said(r8filter(x, !low)), "0.233333333333333", fixed = TRUE)
  within <- function(d, r) r8filter(d, r)
  expect_match(said(within(x, rule(d1 > val(lo)))), number, fixed = TRUE)
  # A rule holds the value alone, and its code gives the value back.
  expect_identical(rule(d1 > val(lo)), rule(d1 > val(mean(c(0.1, 0.2, 0.4)))))
  expect_identical(names(attributes(low)), c("names", "class"))
})

test_that("a write by a rule that is missing in a row writes no cell", {
  x <- Raven(a = c(1, NA, 3), b = c(0, 0, 0))
  e <- refuses(x[rule(a > 0), "b"] <- 1, "condition_missing")
  expect_match(
    conditionMessage(e),
    "1 of 3 rows, row 2, because `a`",
    fixed = TRUE
  )
  expect_identical(x$b, c(0, 0, 0))
  expect_silent(x[rule((a > 0) %??% FALSE), "b"] <- 2)
  expect_identical(x$b, c(2, 0, 2))
})

test_that("the dry run of a filter refuses as the call does", {
  x <- Raven(a = c(1, NA, 3))
  e <- refuses(r8dry_run(r8filter(x, rule(a > 2))), "condition_missing")
  call <- refuses(r8filter(x, rule(a > 2)), "condition_missing")
  expect_identical(conditionMessage(e), conditionMessage(call))
  d <- expect_no_condition(r8dry_run(r8filter(x, rule((a > 2) %??% FALSE))))
  expect_identical(d$rows_after, 1L)
})
