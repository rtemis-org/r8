# test-140-check.R
# ::R8::
# 2026- EDG rtemis.org

# Checks: r8check() holds a table against a type, rules, or both and reports what
# it finds, and r8validate() requires.

visits <- function() {
  data.frame(
    id = c(1L, 2L, 2L, 4L, 5L),
    age = c(40, 152, NA, 17, 61),
    sbp = c(120, 118, 155, NA, 110),
    dbp = c(80, 130, 95, 70, 0),
    ward = c("ED", "ICU", NA, "ED", "hall"),
    stay = as.Date("2026-01-01") + c(1, 2, NA, 4, 5)
  )
}

visits_type <- function(ns, open = TRUE) {
  declare_in(ns, {
    new_table_type(
      "Visits",
      columns = list(
        id = column(type_integer(min = 1), unique = TRUE),
        age = type_double(min = 0, max = 130, allow_missing = TRUE),
        sbp = type_double(min = 0, allow_missing = TRUE),
        dbp = type_double(min = 0),
        ward = type_factor(c("ED", "ICU"))
      ),
      open = open,
      rules = list(rule(dbp < sbp, id = "PRESSURES"), rule(ward == "ED"))
    )
  })
}

rules <- list(
  pressures = rule(dbp < sbp),
  adult = rule(age >= 18, description = "Patients are adults."),
  ratio = rule(sbp * dbp / dbp > dbp),
  mean_age = rule(mean(dbp) > 10),
  typo = rule(agee > 1),
  kind = rule(ward > 1)
)

test_that("r8check() counts what each rule is in each row, and refuses nothing", {
  x <- visits()
  r <- r8check(x, rules = rules)
  expect_s3_class(r, "R8::Report")
  expect_identical(r$rows, 5L)
  expect_identical(r$type, NA_character_)
  expect_identical(r$rules$rule, names(rules))
  expect_identical(r$rules$kind, rep("rule", 6L))
  expect_identical(r$rules$requirement[1:2], c("dbp < sbp", "age >= 18"))
  expect_identical(r$rules$checked, c(5L, 5L, 5L, 1L, 0L, 0L))
  expect_identical(r$rules$failed, c(1L, 1L, 1L, 0L, 0L, 0L))
  expect_identical(r$rules$missing, c(1L, 1L, 1L, 0L, 0L, 0L))
  expect_identical(r$rules$errors, c(0L, 0L, 1L, 0L, 0L, 0L))
  p <- as.data.frame(r$problems)
  expect_identical(
    p$rule,
    c("pressures", "adult", "ratio", "ratio", "typo", "kind")
  )
  expect_identical(p$row, c(2L, 4L, 2L, 5L, NA, NA))
  expect_identical(p$columns[1:3], c("dbp, sbp", "age", "sbp, dbp"))
  expect_identical(p$found[1:2], c("dbp = 130, sbp = 118", "age = 17"))
  expect_identical(
    p$code,
    c(
      "rule_violation",
      "rule_violation",
      "rule_violation",
      "rule_error",
      "rule_field",
      "rule_type"
    )
  )
  expect_identical(p$message[1:2], c("dbp < sbp", "Patients are adults."))
  expect_identical(p$message[[4L]], "sbp * dbp / dbp > dbp: division of 0 by 0")
  expect_match(p$message[[5L]], "the nearest column is `age`")
  expect_match(
    p$message[[6L]],
    "must compare .*: `ward` is a string, and `1` is a number"
  )
  # The same of a raven, and the data are as they were.
  expect_identical(r8check(r8to_raven(x), rules = rules), r)
  expect_identical(x, visits())
  # The tables of a report are tables.
  expect_identical(
    r8filter(r$problems, rule(row == 2), verbosity = 0L)$rule,
    c("pressures", "ratio")
  )
  expect_true(r8equal(r8from_json(type_report, r8to_json(r)), r))
})

test_that("a rule is named by the list, its id, or its place", {
  x <- visits()
  named <- function(r) r8check(x, rules = r)$rules$rule
  expect_identical(named(list(rule(dbp >= 0))), "rule 1")
  expect_identical(named(list(rule(dbp >= 0, id = "LOW"))), "LOW")
  expect_identical(
    named(list(
      a = rule(dbp >= 0),
      rule(id > 0),
      rule(id > 1, id = "B"),
      C = rule(id > 2, id = "C")
    )),
    c("a", "rule 2", "B", "C")
  )
  bad <- function(rules, code) {
    expect_error(r8check(x, rules = rules), class = paste0("r8_error_", code))
    expect_error(
      r8validate(x, rules = rules),
      class = paste0("r8_error_", code)
    )
  }
  bad(
    list(low = rule(dbp >= 0, id = "LOW")),
    "rule_named_with_id"
  )
  bad(list(`age ok` = rule(age > 1)), "rule_name_invalid")
  bad(
    list(a = rule(dbp >= 0), a = rule(id > 0)),
    "rule_id_repeated"
  )
  bad(
    list(a = rule(dbp >= 0), rule(id > 0, id = "a")),
    "rule_id_repeated"
  )
})

test_that("one list of rules declares, checks, and reports under the same names", {
  set <- list(pressures = rule(dbp < sbp), adult = rule(age >= 18))
  V <- declare_in("chk4", {
    new_table_type(
      "V",
      columns = list(
        age = type_double(allow_missing = TRUE),
        sbp = type_double(allow_missing = TRUE),
        dbp = type_double()
      ),
      open = TRUE,
      rules = set
    )
  })
  x <- visits()
  of_type <- r8check(x, type = V)
  of_rules <- r8check(x, rules = set)
  expect_identical(tail(of_type$rules$rule, 2L), names(set))
  expect_identical(
    as.data.frame(r8filter(of_type$problems, rule(rule %in% val(names(set))))),
    as.data.frame(of_rules$problems)
  )
  expect_error(
    V(age = 17, sbp = 100, dbp = 80),
    class = "r8_error_value_problems"
  )
})

test_that("a condition of a rule, and a rule without an answer, are told apart", {
  x <- data.frame(a = c(1, NA, 3, 4), b = c(TRUE, TRUE, NA, FALSE))
  r <- r8check(x, rules = list(rule(a > 3, when = b)))
  expect_identical(
    as.list(r$rules)[c("checked", "failed", "missing")],
    list(checked = 4L, failed = 1L, missing = 2L)
  )
})

test_that("a rule of the row's number or rank is read in each row", {
  x <- data.frame(a = c(1, 5, 3, 2, 4))
  set <- list(
    number = rule(row_number() <= 3),
    place = rule(rank(a) <= 3),
    late = rule(a > 3, when = row_number() > 3)
  )
  r <- r8check(x, rules = set)
  expect_identical(r$rules$checked, c(5L, 5L, 5L))
  expect_identical(r$rules$failed, c(2L, 2L, 1L))
  expect_identical(r$problems$row, c(4L, 5L, 2L, 5L, 4L))
  e <- expect_error(
    r8validate(x, rules = set["number"]),
    class = "r8_error_report_invalid"
  )
  expect_match(conditionMessage(e), "number .* 2 rows fail")
  expect_identical(
    r8validate(x[1:3, , drop = FALSE], rules = set["number"]),
    x[1:3, , drop = FALSE]
  )
  none <- r8check(x[0L, , drop = FALSE], rules = set)
  expect_identical(none$rules$checked, c(0L, 0L, 0L))
  expect_identical(none$rules$failed, c(0L, 0L, 0L))
})

test_that("a rule over whole columns is read once in a table without rows", {
  x <- data.frame(a = numeric())
  r <- r8check(x, rules = list(some = rule(n() > 0), low = rule(a < 3)))
  expect_identical(r$rules$checked, c(1L, 0L))
  expect_identical(r$rules$failed, c(1L, 0L))
  expect_identical(r$problems$row, NA_integer_)
  expect_identical(r$problems$found, "n() = 0")
  e <- expect_error(
    r8validate(x, rules = list(some = rule(n() > 0))),
    class = "r8_error_report_invalid"
  )
  expect_match(conditionMessage(e), "some")
  expect_identical(r8validate(x, rules = list(none = rule(n() == 0))), x)
})

test_that("a problem shows what its rule read", {
  x <- data.frame(x = c(1, 2, 3, 10), id = c(1L, 2L, 2L, 3L))
  r <- r8check(x, rules = list(s = rule(sum(x) < 10), m = rule(x <= mean(x))))
  expect_identical(r$problems$found, c("sum(x) = 16", "x = 10, mean(x) = 4"))
  expect_identical(r$problems$columns, c("x", "x"))
  r <- r8check(x, rules = list(s = rule(x * 2 < 10, when = id > 0)))
  expect_identical(r$problems$found, "x = 10, id = 3, x * 2 = 20")
  Type <- declare_in("chk_found", {
    new_table_type(
      "T",
      columns = list(
        id = column(type_integer(), unique = TRUE),
        x = column(type_double(max = 5))
      )
    )
  })
  p <- as.data.frame(r8check(x, type = Type)$problems)
  expect_identical(p$found, c("id = 2", "x = 10"))
  expect_identical(
    p$message,
    c("2 appears more than once", "must be at most 5")
  )
})


test_that("the problems listed are limited, and the counts are not", {
  x <- data.frame(a = seq_len(5000))
  r <- r8check(x, rules = list(rule(a > 4000), rule(a > 0)), limit = 10)
  expect_identical(r$rules$failed, c(4000L, 0L))
  expect_identical(r$problems$row, 1:10)
  expect_match(format(r), "lists 10 of 4,000 problems", all = FALSE)
  expect_identical(
    nrow(r8check(x, rules = list(rule(a > 4000)), limit = 0)$problems),
    0L
  )
  for (bad in list(-1, NA, 1.5, "a", 1:2)) {
    expect_error(
      r8check(x, rules = list(rule(a > 1)), limit = bad),
      "`limit`",
      class = "r8_argument_error"
    )
  }
})

test_that("r8check() holds data against the columns and the rules of a type", {
  V <- visits_type("chk1")
  x <- visits()
  r <- r8check(x, type = V)
  expect_identical(r$type, "chk1::Visits")
  of <- as.data.frame(r$rules)
  expect_identical(
    of$rule,
    c("id", "age", "sbp", "dbp", "ward", "PRESSURES", "rule 2")
  )
  expect_identical(of$requirement[[2L]], "double [0, 130] or NA")
  # The texts of `ward` read as the factor of its levels: a missing text and
  # a text that names no level are refused at their rows, and the rule reads
  # the texts.
  expect_identical(of$checked, c(5L, 5L, 5L, 5L, 5L, 5L, 5L))
  expect_identical(of$failed, c(1L, 1L, 0L, 0L, 2L, 1L, 2L))
  p <- as.data.frame(r$problems)
  expect_identical(p$row, c(3L, 2L, 3L, 5L, 2L, 2L, 5L))
  expect_identical(
    p$code[1:4],
    c("not_unique", "above_max", "missing_value", "not_a_level")
  )
  expect_identical(p$found[[2L]], "age = 152")
  expect_identical(p$message[[2L]], "must be at most 130")
  expect_match(
    p$message[[4L]],
    "one of the levels \"ED\" or \"ICU\"",
    fixed = TRUE
  )
  # A column of numbers does not read as a factor, and the rule that reads
  # it is not evaluated.
  y <- visits()
  y$ward <- c(1, 2, 3, 4, 5)
  p <- as.data.frame(r8check(y, type = V)$problems)
  expect_match(p$message[[3L]], "must be a factor")
  expect_match(p$message[[5L]], "column `ward`, whose cells do not read")
  # A rule is read where its columns read, though other cells are refused.
  x$ward <- factor(x$ward, c("ED", "ICU"))
  r <- r8check(x, type = V)
  expect_identical(tail(as.list(r$rules)$failed, 2L), c(1L, 1L))
  expect_identical(tail(as.list(r$rules)$missing, 2L), c(1L, 2L))
  # What a type does not have, and what it requires.
  C <- visits_type("chk2", open = FALSE)
  r <- r8check(visits()[c("id", "age", "stay")], type = C)
  p <- as.data.frame(r$problems)
  expect_identical(
    p$code[p$rule %in% c("sbp", "dbp", "ward", "stay")],
    c("missing_column", "missing_column", "missing_column", "unknown_column")
  )
  # A value of the type holds.
  v <- V(
    id = 1L,
    age = 40,
    sbp = 120,
    dbp = 80,
    ward = factor("ED", c("ED", "ICU"))
  )
  expect_match(
    format(r8check(v, type = V)),
    "1 row checked: all 7 checks of chk1::Visits hold",
    all = FALSE
  )
  # A field's type.
  t <- type_table(columns = list(age = type_double(max = 100)), open = TRUE)
  r <- r8check(visits(), type = t)
  expect_identical(r$rules$failed, 2L)
  # Counts are of rows, where a cell has two problems.
  two <- type_table(
    columns = list(
      a = column(type_double(min = 0, max = 1, values = c(0, 1)))
    )
  )
  r <- r8check(data.frame(a = c(-1, 0.5, 2)), type = two)
  expect_identical(r$rules$failed, 3L)
  expect_identical(nrow(r$problems), 5L)
})

test_that("foreign data are checked as they are", {
  # A column of a class that no table takes, names that repeat, and row names.
  x <- data.frame(a = 1:2, row.names = c("p", "q"))
  x$wait <- as.difftime(c(3, 5), units = "days")
  x$parts <- list(1, "b")
  r <- r8check(x, rules = list(rule(a > 0), rule(wait > 1), rule(parts == 1)))
  expect_identical(r$rules$checked, c(2L, 0L, 0L))
  expect_match(r$problems$message[[1L]], "not an object of class `difftime`")
  expect_match(r$problems$message[[2L]], "not a list")
  twice <- setNames(data.frame(1:2, 3:4), c("a", "a"))
  expect_match(
    r8check(twice, rules = list(rule(a > 0)))$problems$message,
    "two columns are named `a`"
  )
  skip_if_not_installed("data.table")
  dt <- data.table::data.table(a = c(1, -1))
  expect_identical(r8check(dt, rules = list(rule(a > 0)))$problems$row, 2L)
  expect_identical(r8check(data.frame(), rules = list(rule(1 > 0)))$rows, 0L)
})

test_that("r8check() takes a table, a table type, and a list of rules", {
  bad <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  bad(
    r8check(1, rules = list(rule(a > 1))),
    "not_tabular"
  )
  bad(
    r8check(list(a = 1), rules = list(rule(a > 1))),
    "not_tabular"
  )
  bad(
    r8check(c(1, -1), type = type_vec(type_double(min = 0))),
    "not_table_type"
  )
  bad(
    r8check(visits(), type = "a"),
    "not_table_type"
  )
  bad(
    r8check(visits(), type = list(rule(a > 1))),
    "not_table_type"
  )
  bad(
    r8check(visits(), rules = rule(a > 1)),
    "not_rules"
  )
  bad(
    r8check(visits()),
    "type_and_rules_null"
  )
  bad(r8check(visits(), rules = list()), "type_and_rules_null")
  bad(r8check(visits(), rules = list(1)), "not_rule")
  bad(r8check(visits(), rules = "a"), "not_rules")
})

test_that("r8check() holds a table against a type and rules together", {
  V <- visits_type("chk5")
  x <- visits()
  r <- r8check(x, type = V, rules = list(young = rule(age < 100)))
  expect_identical(
    r$rules$rule,
    c("id", "age", "sbp", "dbp", "ward", "PRESSURES", "rule 2", "young")
  )
  expect_identical(tail(r$rules$failed, 1L), 1L)
  expect_identical(
    r8check(x, type = V, rules = list())$rules$rule,
    r8check(x, type = V)$rules$rule
  )
  expect_error(
    r8check(x, type = V, rules = list(PRESSURES = rule(age < 100))),
    class = "r8_error_rule_id_repeated"
  )
  e <- expect_error(
    r8validate(x, type = V, rules = list(young = rule(age < 100))),
    class = "r8_error_report_invalid"
  )
  expect_match(conditionMessage(e), "young")
  expect_match(conditionMessage(e), "PRESSURES")
  expect_error(
    r8validate(1, type = type_double(), rules = list(rule(a > 0))),
    class = "r8_error_not_table_type"
  )
  expect_error(
    r8validate(1, rules = list(rule(a > 0))),
    class = "r8_error_not_tabular"
  )
})

test_that("a report prints what holds and what does not", {
  x <- visits()
  shown <- function(r) format(r8check(x, rules = r))
  expect_identical(
    shown(rules[c("pressures", "mean_age", "typo")]),
    c(
      "5 rows checked: 1 of 3 rules holds",
      "  pressures  1 row fails (row 2), 1 row without an answer: dbp < sbp",
      "  mean_age   holds: mean(dbp) > 10",
      "  typo       is not checked: `agee` is not a column of the table; the nearest column is `age`",
      "  $problems lists 2 problems"
    )
  )
  expect_identical(
    shown(list(a = rule(dbp >= 0), b = rule(id > 0))),
    c(
      "5 rows checked: both rules hold",
      "  a  holds: dbp >= 0",
      "  b  holds: id > 0"
    )
  )
  expect_identical(
    shown(list(rule(id > 0)))[[1L]],
    "5 rows checked: the rule holds"
  )
  many <- lapply(1:30, function(k) rule(id > val(k)))
  expect_match(shown(many), "and 10 more that do not hold", all = FALSE)
})

test_that("a report states each rule by its description or its condition", {
  x <- data.frame(age = c(40, 17), ssn = c("a", "b"))
  long <- "Patients are at least\n18 years old.\n\nThe protocol states the limit."
  rules <- list(
    rule(age >= 18, description = long),
    known = rule(ssn != "z", description = "No `ssn` is z."),
    rule(age <= 120)
  )
  lines <- c(
    "  rule 1  1 row fails (row 2): Patients are at least 18 years old.",
    "  known   holds: No `ssn` is z.",
    "  rule 3  holds: age <= 120"
  )
  r <- r8check(x, rules = rules)
  expect_identical(format(r)[2:4], lines)
  expect_identical(
    r$rules$description,
    c(long, "No `ssn` is z.", NA)
  )
  expect_identical(
    format(r8check(x, rules = rules, limit = 0L))[2:4],
    c(
      "  rule 1  1 row fails: Patients are at least 18 years old.",
      lines[2:3]
    )
  )
  # A sensitive column's name is no value of it.
  Type <- declare_in("chk_described", {
    new_table_type(
      "Patients",
      columns = list(
        age = type_double(max = 30),
        ssn = column(type_character(), sensitive = TRUE)
      )
    )
  })
  typed <- r8check(x, type = Type, rules = c(rules, list(age = rule(age > 0))))
  shown <- format(typed)
  expect_identical(
    shown[c(2L, 5L, 7L)],
    c(
      "  age     1 row fails (row 1)",
      "  known   holds: No `ssn` is z.",
      "  age     holds: age > 0"
    )
  )
  expect_identical(typed$rules$kind, rep(c("column", "rule"), c(2L, 4L)))
  expect_identical(typed$problems$kind, c("column", "rule"))
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(typed, path)
  expect_identical(format(readRDS(path)), shown)
})

test_that("a rule over whole columns states no row", {
  x <- data.frame(age = c(150, 20))
  r <- list(mean_age = rule(mean(age) < 80), rows = rule(age > 0))
  expect_identical(
    format(r8check(x, rules = r)),
    c(
      "2 rows checked: 1 of 2 rules holds",
      "  mean_age  does not hold: mean(age) < 80",
      "  rows      holds: age > 0",
      "  $problems lists 1 problem"
    )
  )
  expect_identical(
    format(r8check(x[1L, , drop = FALSE], rules = r))[2L],
    "  mean_age  does not hold: mean(age) < 80"
  )
  e <- expect_error(r8validate(x, rules = r), class = "r8_error_report_invalid")
  expect_match(
    conditionMessage(e),
    "mean_age  does not hold: mean(age) < 80\n",
    fixed = TRUE
  )
})

test_that("r8validate() requires what r8check() reports", {
  x <- visits()
  expect_identical(
    withVisible(r8validate(x, rules = list(rule(id > 0))))$visible,
    FALSE
  )
  expect_identical(r8validate(x, rules = rules["mean_age"]), x)
  e <- tryCatch(
    r8validate(x, rules = rules[c("adult", "mean_age")]),
    error = identity
  )
  expect_s3_class(e, "r8_value_error")
  expect_match(
    conditionMessage(e),
    "`x` breaks its type or its rules. [report_invalid]\n5 rows checked: 1 of 2 rules holds",
    fixed = TRUE
  )
  expect_match(conditionMessage(e), "adult .* 1 row fails")
  expect_s3_class(e$report, "R8::Report")
  expect_error(
    r8validate(x, rules = rules["typo"]),
    class = "r8_error_report_invalid"
  )
  V <- visits_type("chk3")
  expect_error(r8validate(x, type = V), class = "r8_error_value_problems")
  expect_error(r8validate(x, type = 1), class = "r8_error_not_table_type")
  expect_error(
    r8validate(x, type = rule(id > 0)),
    class = "r8_error_not_table_type"
  )
})

test_that("r8validate() of a table gives the problems that the type finds", {
  Type <- declare_in("chk_require", {
    new_table_type(
      "T",
      columns = list(
        id = column(type_integer(), unique = TRUE),
        x = type_double(max = 5)
      ),
      rules = list(order = rule(id < x))
    )
  })
  good <- data.frame(id = 1:2, x = c(2, 3))
  bad <- data.frame(id = c(1L, 1L), x = c(2, 9))
  for (f in list(identity, r8to_raven)) {
    expect_identical(r8validate(f(good), type = Type), f(good))
    e <- expect_error(
      r8validate(f(bad), type = Type),
      class = "r8_error_value_problems"
    )
    expect_match(
      conditionMessage(e),
      "x`: 1 value at row 2 [above_max]\n    Expected: a number at most 5\n    Received: 9",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(e),
      "[not_unique]\n    Expected: a value that no other row holds\n    Received: 1",
      fixed = TRUE
    )
  }
  expect_identical(
    r8validate(r8convert(good, Type), type = Type),
    r8convert(good, Type)
  )
  expect_error(
    r8validate(data.frame(id = 3L, x = 2), type = Type),
    class = "r8_error_value_problems"
  )
  expect_error(r8validate(1, type = Type), class = "r8_error_value_problems")
  expect_error(
    r8validate(r8convert(good, Type), complete = "yes"),
    class = "r8_error_value_problems_argument"
  )
})


test_that("r8to_data_frame() gives the columns as a data frame", {
  r <- Raven(a = 1:3, b = c("x", "y", "z"))
  expect_identical(
    r8to_data_frame(r),
    data.frame(a = 1:3, b = c("x", "y", "z"))
  )
  expect_error(r8to_data_frame(iris), class = "r8_error_not_r8_table")
})

test_that("r8to_data_frame(copy = TRUE) gives columns of their own", {
  r <- Raven(
    i = 1:4,
    d = c(1.5, NA, 3, 4),
    s = c("a", NA, "c", "d"),
    f = factor(c("lo", "hi", "lo", NA), levels = c("lo", "hi")),
    t = as.Date("2026-01-01") + 0:3,
    l = c(TRUE, FALSE, NA, TRUE)
  )
  copy <- r8to_data_frame(r, copy = TRUE)
  expect_identical(copy, r8to_data_frame(r))
  expect_identical(levels(copy$f), c("lo", "hi"))
  # A table of no columns keeps its rows.
  none <- r8to_data_frame(r8select(r, character()), copy = TRUE)
  expect_identical(dim(none), c(4L, 0L))
  expect_error(
    r8to_data_frame(r, copy = NA),
    class = "r8_error_value_problems_argument"
  )
  # A change in place of a copy leaves the table as it is.
  skip_if_not_installed("data.table")
  set <- getExportedValue("data.table", "set")
  set(copy, 1L, "d", -1)
  set(copy, 1L, "s", "z")
  expect_identical(copy$d[[1L]], -1)
  expect_identical(r$d, c(1.5, NA, 3, 4))
  expect_identical(r$s, c("a", NA, "c", "d"))
})

test_that("the report prints a rule named as a column with its own problems", {
  Type <- declare_in("chk_named", {
    new_table_type("Ages", columns = list(age = type_double(max = 120)))
  })
  printed <- function(age, rule) {
    x <- data.frame(age = 1:2)
    x$age <- age
    r <- r8check(x, type = Type, rules = list(age = rule))
    format(r)[2:3]
  }
  expect_identical(
    printed(c(40, 152), rule(age >= 18)),
    c("  age  1 row fails (row 2)", "  age  holds: age >= 18")
  )
  expect_identical(
    printed(c(40, 152), rule(age < 100)),
    c("  age  1 row fails (row 2)", "  age  1 row fails (row 2): age < 100")
  )
  # Beside another column, and in the message of an error.
  Two <- declare_in("chk_two", {
    new_table_type(
      "T",
      columns = list(age = type_double(max = 120), b = type_double())
    )
  })
  x <- data.frame(age = c(150, 20), b = c(1, 2))
  lines <- c(
    "  age  1 row fails (row 1)",
    "  b    holds",
    "  b    2 rows fail (rows 1, 2): b > age * 10"
  )
  rules <- list(b = rule(b > age * 10))
  expect_identical(format(r8check(x, type = Two, rules = rules))[2:4], lines)
  e <- expect_error(
    r8validate(x, type = Two, rules = rules),
    class = "r8_error_report_invalid"
  )
  expect_match(conditionMessage(e), paste(lines, collapse = "\n"), fixed = TRUE)
  # The column's cells do not read, so the rule is not checked for that reason.
  lines <- printed(c(1i, 2i), rule(age >= 18))
  expect_match(lines[[1L]], "must be a numeric vector", fixed = TRUE)
  expect_match(lines[[2L]], "whose cells do not read", fixed = TRUE)
})
