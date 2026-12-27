# test-186-units.R
# ::R8::
# 2026- EDG rtemis.org

# The unit of a column that takes a column that a table's type declares: equal
# to the declared unit as a text, or absent, on every call that places a column
# under a declaration; and the place of a violated rule without an ID among the
# rules of the table, where a call checks the rules that read its columns alone.

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

unit_types <- function(ns) {
  declare_in(ns, {
    Doses <- new_table_type(
      "Doses",
      columns = list(
        id = column(type_integer()),
        dose = column(type_double(min = 0), unit = "mg", required = FALSE),
        weight = column(type_double(), unit = "kg", required = FALSE),
        site = column(type_character(), required = FALSE)
      ),
      open = TRUE
    )
    environment()
  })
}

test_that("a rename to a declared name refuses a column of another unit", {
  t <- unit_types("unit1")
  x <- r8set(t$Doses(id = 1:2, mass = c(60, 70)), unit = c(mass = "kg"))
  e <- refuses(r8rename(x, "mass", "dose"), "unit_differs")
  expect_match(
    conditionMessage(e),
    "`mass` is in \"kg\", and `unit1::Doses` declares `dose` in \"mg\"",
    fixed = TRUE
  )
  # Each suggestion gives a table in the declared unit.
  converted <- r8set(x, calcs(dose = mass * 1e6))
  expect_identical(converted[["dose"]], c(6e7, 7e7))
  corrected <- r8rename(
    r8set(x, unit = c(mass = "mg")),
    "mass",
    "dose"
  )
  expect_identical(corrected[["dose"]], c(60, 70))
  # A declared column keeps its name, whatever the unit of the other.
  y <- t$Doses(id = 1:2, weight = c(60, 70))
  refuses(r8rename(y, "weight", "dose"), "rename_declared")
})

test_that("a rename takes an equal unit, a column without one, and a name without one", {
  t <- unit_types("unit2")
  mass <- c(60, 70)
  x <- t$Doses(id = 1:2, mass = mass)
  unit_of <- function(x, name) {
    about <- r8columns(x)
    about[["unit"]][about[["name"]] == name]
  }
  expect_identical(unit_of(r8rename(x, "mass", "dose"), "dose"), "mg")
  same <- r8set(x, unit = c(mass = "mg"))
  expect_identical(r8rename(same, "mass", "dose")[["dose"]], mass)
  kg <- r8set(x, unit = c(mass = "kg"))
  expect_identical(unit_of(r8rename(kg, "mass", "total"), "total"), "kg")
  # `site` declares no unit.
  label <- r8set(
    t$Doses(id = 1L, code = "a"),
    unit = c(code = "{code}")
  )
  expect_message(
    site <- r8rename(label, "code", "site"),
    class = "r8_info_convert_replaced"
  )
  expect_identical(site[["site"]], "a")
})

test_that("cleaned names refuse a column of another unit than the declared one", {
  t <- unit_types("unit3")
  x <- r8set(t$Doses(id = 1L, Dose = 60), unit = c(Dose = "kg"))
  refuses(r8clean_names(x), "unit_differs")
  x <- r8set(x, unit = c(Dose = "mg"))
  expect_identical(names(r8clean_names(x)), c("id", "dose"))
})

test_that("a conversion to a declared type refuses a column of another unit", {
  t <- unit_types("unit4")
  v <- Raven(id = 1:2, dose = c(60, 70))
  expect_identical(r8convert(v, t$Doses)[["dose"]], c(60, 70))
  kg <- r8set(v, unit = c(dose = "kg"))
  e <- refuses(r8convert(kg, t$Doses), "unit_differs")
  expect_match(
    conditionMessage(e),
    "`dose` is in \"kg\", and `unit4::Doses` declares it in \"mg\"",
    fixed = TRUE
  )
  expect_message(
    mg <- r8set(kg, calcs(dose = dose * 1e6)),
    class = "r8_info_facts_dropped"
  )
  expect_identical(r8convert(mg, t$Doses)[["dose"]], c(6e7, 7e7))
  corrected <- r8set(kg, unit = c(dose = "mg"))
  expect_identical(r8convert(corrected, t$Doses)[["dose"]], c(60, 70))
})

test_that("a conversion between declared types goes through the raven of the table", {
  t <- unit_types("unit7")
  Weights <- declare_in("unit7", {
    new_table_type(
      "Weights",
      columns = list(
        id = column(type_integer()),
        dose = column(type_double(), unit = "kg")
      )
    )
  })
  x <- Weights(id = 1:2, dose = c(60, 70))
  e <- refuses(r8convert(x, t$Doses), "unit_differs")
  expect_match(
    conditionMessage(e),
    "r8set(r8to_raven(x), values = calcs(dose = dose * factor), unit = c(\"dose\" = \"mg\"))",
    fixed = TRUE
  )
  mg <- r8set(
    r8to_raven(x),
    values = calcs(dose = dose * 1e6),
    unit = c("dose" = "mg")
  )
  expect_identical(r8convert(mg, t$Doses)[["dose"]], c(6e7, 7e7))
  corrected <- r8set(r8to_raven(x), unit = c("dose" = "mg"))
  expect_identical(r8convert(corrected, t$Doses)[["dose"]], c(60, 70))
})

test_that("a check against a type reports a column of another unit", {
  t <- unit_types("unit8")
  v <- Raven(id = 1:2, dose = c(60, 70))
  kg <- r8set(v, unit = c(dose = "kg"))
  report <- r8check(kg, type = t$Doses)
  expect_identical(report$problems$code, "unit_differs")
  expect_identical(report$problems$rule, "dose")
  expect_identical(
    report$problems$message,
    "must be in \"mg\", or have no unit; found a column in \"kg\""
  )
  expect_output(
    print(report),
    "dose    does not hold: must be in \"mg\"",
    fixed = TRUE
  )
  expect_output(print(report), "3 of 4 checks", fixed = TRUE)
  of_row <- declare_in("unit8", {
    new_struct(
      "Row",
      fields = list(
        id = field(type_integer()),
        dose = field(type_double(), unit = "mg")
      )
    )
  })
  columns <- list(
    id = column(type_integer()),
    dose = column(type_double(), unit = "mg")
  )
  for (type in list(
    t$Doses,
    type_table(columns = columns),
    type_table(of = of_row)
  )) {
    e <- refuses(r8validate(kg, type = type), "value_problems")
    expect_match(conditionMessage(e), "`kg$dose` [unit_differs]", fixed = TRUE)
    expect_no_error(r8validate(v, type = type))
  }
  refuses(
    r8validate(kg, type = t$Doses, rules = list(rule(dose > 0))),
    "report_invalid"
  )
  # What holds converts.
  mg <- r8set(v, unit = c(dose = "mg"))
  for (x in list(v, mg, r8to_data_frame(v))) {
    expect_identical(nrow(r8check(x, type = t$Doses)$problems), 0L)
    expect_identical(r8convert(x, t$Doses)[["dose"]], c(60, 70))
  }
})

test_that("every path that takes a column in another unit refuses it", {
  ns <- "unit9"
  declared <- list(
    id = column(type_integer()),
    dose = column(type_double(), unit = "mg")
  )
  # `Early` is declared again below, with a unit for `dose`.
  early <- function(...) {
    columns <- list(id = type_integer(), ...)
    declare_in(ns, new_table_type("Early", columns = columns, open = TRUE))
  }
  open <- early()(id = 1:2)
  in_unit <- function(x, unit) {
    r8set(x, list(dose = c(60, 70)), unit = c(dose = unit), verbosity = 0L)
  }
  json <- r8to_json(in_unit(open, "kg"))
  t <- declare_in(ns, {
    list(
      Doses = new_table_type("Doses", columns = declared),
      Trial = new_struct(
        "Trial",
        fields = list(doses = type_table(columns = declared))
      ),
      given = new_function(
        "given",
        function(x = arg(type_table(columns = declared))) x
      )
    )
  })
  plain <- data.frame(id = 1:2, dose = c(60, 70))
  Early <- early(dose = column(type_double(), unit = "mg", required = FALSE))
  # Each path with its code for a column in "kg" and in "mg", "" where it takes
  # the column. A table field stores vectors alone, so it refuses every unit.
  field <- c("table_field_metadata", "table_field_metadata")
  paths <- list(
    r8convert = list(\(v) r8convert(v, t$Doses), c("unit_differs", "")),
    construction = list(\(v) t$Trial(doses = v), field),
    write = list(
      \(v) {
        x <- t$Trial(doses = plain)
        x$doses <- v
      },
      field
    ),
    argument = list(\(v) t$given(v), field),
    r8rename = list(
      \(v) {
        x <- r8set(
          Early(id = 1:2),
          list(mass = v[["dose"]]),
          unit = c(mass = r8columns(v)$unit[[2L]]),
          verbosity = 0L
        )
        r8rename(x, "mass", "dose")
      },
      c("unit_differs", "")
    )
  )
  code_of <- function(expr) {
    e <- tryCatch(as.null(expr), r8_error = identity)
    if (is.null(e)) {
      return("")
    }
    e$problems$code %||% sub("^r8_error_", "", class(e)[[1L]])
  }
  raven <- Raven(id = 1:2)
  for (path in names(paths)) {
    call <- paths[[path]][[1L]]
    codes <- c(
      code_of(call(in_unit(raven, "kg"))),
      code_of(call(in_unit(raven, "mg")))
    )
    expect_identical(codes, paths[[path]][[2L]], info = path)
  }
  # A table field takes the vectors.
  expect_identical(t$Trial(doses = plain)$doses$dose, c(60, 70))
  # A declared column takes its unit from the declaration alone, and a document
  # of another declaration is refused before its columns are read as values.
  x <- Early(id = 1:2, dose = c(1, 2))
  refuses(
    r8set(x, list(dose = c(60, 70)), unit = c(dose = "kg")),
    "facts_of_declared"
  )
  expect_true("declaration_changed" %in% code_of(r8from_json(Early, json)))
})

test_that("a computed column refuses an expression of another unit", {
  t <- unit_types("unit5")
  x <- t$Doses(id = 1:2, dose = c(1, 2), weight = c(60, 70))
  e <- refuses(r8set(x, calcs(dose = weight)), "unit_differs")
  expect_match(
    conditionMessage(e),
    "multiply the expression by the number of \"mg\" in one \"kg\"",
    fixed = TRUE
  )
  refuses(r8dry_run(r8set(x, calcs(dose = weight))), "unit_differs")
  refuses(
    r8set(x, calcs(dose = max(weight)), by = "id"),
    "unit_differs"
  )
  # A product has no unit, and a vector states none.
  expect_identical(
    r8set(x, calcs(dose = weight * 1e6))[["dose"]],
    c(6e7, 7e7)
  )
  expect_identical(r8set(x, calcs(dose = dose + 1))[["dose"]], c(2, 3))
  expect_identical(r8set(x, list(dose = c(3, 4)))[["dose"]], c(3, 4))
  # A raven declares no unit, and its column takes the expression's.
  v <- r8set(r8to_raven(x), calcs(dose = weight))
  expect_identical(
    r8columns(v)[["unit"]],
    c(NA, "kg", "kg")
  )
})

test_that("a violated rule without an ID has its number on every path", {
  t <- declare_in("unit6", {
    Labs <- new_table_type(
      "Labs",
      columns = list(
        a = column(type_double()),
        b = column(type_double()),
        c = column(type_double(), required = FALSE)
      ),
      rules = list(rule(a > 0), rule(b > 0), rule(c > 0)),
      open = TRUE
    )
    environment()
  })
  third <- function(expr) {
    e <- expect_error(expr, class = "r8_error_value_problems")
    expect_match(conditionMessage(e), "rule 3:", fixed = TRUE)
  }
  x <- t$Labs(a = 1, b = 1, z = -1)
  y <- t$Labs(a = 1, b = 1, c = 1)
  third(t$Labs(a = 1, b = 1, c = -1))
  third(r8rename(x, "z", "c"))
  third(r8set(y, list(c = -1)))
  third(r8set(y, calcs(c = -c)))
  third(y$c <- -1)
  # A raven's own rules.
  v <- r8to_raven(
    Raven(a = 1, b = 1, c = 1),
    rules = list(rule(a > 0), rule(b > 0), rule(c > 0))
  )
  third(r8set(v, list(c = -1)))
  third(v$c <- -1)
})
