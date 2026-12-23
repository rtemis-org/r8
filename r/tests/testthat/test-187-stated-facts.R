# test-187-stated-facts.R
# ::R8::
# 2026- EDG rtemis.org

# The unit, the description, and the `of` that r8set() states of columns: alone,
# with values in one call, and against the unit of an expression.
# spec: R8/raven#operations

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# What a table states of the column `name`: its unit and its description.
stated <- function(x, name) {
  about <- r8columns(x)
  at <- match(name, about$name)
  c(about$unit[[at]], about$description[[at]])
}

bodies <- function() {
  r8set(
    Raven(id = 1:2, weight = c(60, 82), height = c(1.62, 1.80)),
    unit = c(weight = "kg", height = "m"),
    description = c(weight = "Weight at admission")
  )
}

test_that("a call that states facts keeps the values of the columns", {
  r <- Raven(id = 1:2, weight = c(60, 82))
  s <- r8set(r, unit = c(weight = "kg"), description = c(weight = "Weight"))
  expect_identical(stated(s, "weight"), c("kg", "Weight"))
  expect_identical(stated(r, "weight"), c(NA_character_, NA_character_))
  expect_identical(s$weight, r$weight)
  expect_no_error(r8validate(s))
  # A column that the call does not name keeps its facts, and `NA` removes one.
  u <- r8set(s, unit = c(id = "1", weight = "g"))
  expect_identical(stated(u, "weight"), c("g", "Weight"))
  u <- r8set(u, unit = c(weight = NA), description = c(weight = NA, id = "ID"))
  expect_identical(stated(u, "weight"), c(NA_character_, NA_character_))
  expect_identical(stated(u, "id"), c("1", "ID"))
})

test_that("a call that sets nothing gives its table", {
  r <- bodies()
  none <- stats::setNames(character(), character())
  expect_identical(r8set(r), r)
  expect_identical(r8set(r, list()), r)
  expect_identical(r8set(r, NULL, unit = NULL), r)
  expect_identical(r8set(r, unit = none, description = character()), r)
})

test_that("one call sets the values of a column and states its unit", {
  r <- bodies()
  g <- types_changed(
    r8set(r, calcs(weight = weight * 1000), unit = c(weight = "g"))
  )
  expect_identical(g$weight, c(60000, 82000))
  # The description was that of the earlier values.
  expect_identical(stated(g, "weight"), c("g", NA))
  expect_identical(stated(g, "height"), c("m", NA))
  # A column that the call adds, one that it leaves as it is, and a vector.
  b <- r8set(
    r,
    list(bmi = calc(weight / height^2), pulse = c(64, 71)),
    unit = c(bmi = "kg/m2", pulse = "/min", id = "1"),
    description = c(bmi = "Body mass index")
  )
  expect_identical(stated(b, "bmi"), c("kg/m2", "Body mass index"))
  expect_identical(stated(b, "pulse"), c("/min", NA))
  expect_identical(stated(b, "id"), c("1", NA))
  expect_identical(stated(b, "weight"), c("kg", "Weight at admission"))
  # The same table as two calls give, its facts in a file and a document.
  two <- types_changed(r8set(r, calcs(weight = weight * 1000)))
  two <- r8set(two, unit = c(weight = "g"))
  expect_identical(g, two)
  expect_identical(r8hash(g), r8hash(two))
  expect_identical(r8from_json(Raven, r8to_json(b)), b)
  expect_identical(r8columns(unserialize(serialize(b, NULL))), r8columns(b))
})

test_that("a unit stated against the unit of an expression is refused", {
  r <- bodies()
  e <- refuses(
    r8set(r, calcs(total = weight + weight), unit = c(total = "g")),
    "unit_differs"
  )
  expect_match(
    conditionMessage(e),
    "The expression of `total` is in \"kg\", and `unit` states \"g\"",
    fixed = TRUE
  )
  # The suggestion gives a product, which has no unit of its own.
  kept <- r8set(
    r,
    calcs(total = (weight + weight) * 1000),
    unit = c(total = "g")
  )
  expect_identical(stated(kept, "total"), c("g", NA))
  # The unit of the expression, and a unit removed.
  same <- r8set(r, calcs(total = weight + weight), unit = c(total = "kg"))
  expect_identical(stated(same, "total"), c("kg", NA))
  bare <- r8set(r, calcs(total = weight + weight), unit = c(total = NA))
  expect_identical(stated(bare, "total"), c(NA_character_, NA_character_))
  # A column that the call does not compute takes a corrected unit.
  other <- r8set(r, calcs(total = weight + weight), unit = c(weight = "g"))
  expect_identical(stated(other, "weight")[[1L]], "g")
  expect_identical(stated(other, "total")[[1L]], "kg")
})

test_that("a statement names a column of the result that the type does not declare", {
  r <- bodies()
  refuses(r8set(r, unit = c(nope = "kg")), "unknown_column")
  refuses(
    r8set(r, calcs(bmi = weight / height^2), unit = c(bmo = "kg/m2")),
    "unknown_column"
  )
  V <- declare_in("stated1", {
    new_table_type(
      "V",
      columns = list(dose = column(type_double(), unit = "mg")),
      open = TRUE
    )
  })
  v <- V(dose = c(1, 2), note = c("a", "b"))
  refuses(r8set(v, unit = c(dose = "g")), "facts_of_declared")
  refuses(r8set(v, unit = c(dose = "mg")), "facts_of_declared")
  refuses(
    r8set(v, list(dose = c(3, 4)), description = c(dose = "Dose")),
    "facts_of_declared"
  )
  w <- r8set(v, list(dose = c(3, 4)), description = c(note = "Remark"))
  expect_identical(stated(w, "dose"), c("mg", NA))
  expect_identical(stated(w, "note"), c(NA, "Remark"))
  expect_identical(
    stated(r8set(r8to_raven(v), unit = c(dose = "g")), "dose")[[1L]],
    "g"
  )
})

test_that("a statement is refused before the expressions are computed", {
  r <- bodies()
  calls <- 0L
  f <- new_function(
    "stated_calls",
    function(x = arg(type_vec(type_double()))) {
      calls <<- calls + 1L
      x
    },
    return_type = type_vec(type_double())
  )
  refuses(
    r8set(r, calcs(y = f(weight)), unit = c(z = "kg"), verbosity = 0L),
    "unknown_column"
  )
  expect_identical(calls, 0L)
})

test_that("a bind of two facts names them and the call that gives one", {
  kg <- r8set(Raven(w = 1), unit = c(w = "kg"))
  g <- r8set(Raven(w = 1000), unit = c(w = "g"))
  e <- refuses(rbind(kg, g), "bind_column")
  expect_match(
    conditionMessage(e),
    "  Expected: the first value's unit, \"kg\"\n    Received: the unit \"g\"",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "r8set(x, values = calcs(w = w * factor), unit = c(\"w\" = \"kg\"))",
    fixed = TRUE
  )
  same <- r8set(g, values = calcs(w = w / 1000), unit = c("w" = "kg"))
  expect_identical(rbind(kg, same)$w, c(1, 1))
  # One value states a unit, and the other none.
  for (pair in list(list(kg, Raven(w = 1)), list(Raven(w = 1), kg))) {
    e <- refuses(do.call(rbind, pair), "bind_column")
    expect_match(
      conditionMessage(e),
      "r8set(x, unit = c(\"w\" = \"kg\"))",
      fixed = TRUE
    )
  }
  # No call states a source name.
  named <- r8clean_names(Raven(`W (kg)` = 1), keep_names = TRUE)
  e <- refuses(rbind(named, Raven(w_kg = 1)), "bind_column")
  expect_no_match(conditionMessage(e), "Suggestion", fixed = TRUE)
})

test_that("`of` names a column of the result", {
  r <- Raven(crp = c(1.2, NA), crp.text = c(NA, "<0.3"))
  s <- r8set(r, of = c(crp.text = "crp"))
  # New values of `crp` leave the texts of the earlier ones behind, unless the
  # call states `of` again.
  lost <- types_changed(r8set(s, list(crp = c(1, 2))))
  expect_identical(r8columns(lost)$of, c(NA_character_, NA))
  kept <- r8set(s, calcs(crp = crp * 10), of = c(crp.text = "crp"))
  expect_identical(r8columns(kept)$of, c(NA, "crp"))
  both <- r8set(
    Raven(id = 1:2),
    list(crp = c(1.2, NA), note = c(NA, "<0.3")),
    of = c(note = "crp")
  )
  expect_identical(r8columns(both)$of, c(NA, NA, "crp"))
  refuses(
    r8set(r, list(crp = c(1, 2)), of = c(crp = "crp.text")),
    "column_of"
  )
  # A column that another column is `of` takes no `of`.
  three <- r8set(s, list(note = c("a", "b")))
  refuses(r8set(three, of = c(crp = "note")), "column_of")
})

test_that("a statement is a character vector named by columns", {
  r <- bodies()
  for (bad in list(
    "kg",
    c("kg", weight = "g"),
    c(weight = 1),
    c(weight = TRUE),
    list(weight = "kg"),
    c(weight = "kg", weight = "g"),
    factor(c(weight = "kg")),
    NA
  )) {
    refuses(r8set(r, unit = bad), "not_column_facts")
    refuses(r8set(r, list(id = 3:4), description = bad), "not_column_facts")
  }
  refuses(r8set(r, unit = c(weight = "")), "unit_blank")
  refuses(
    r8set(r, list(id = 3:4), description = c(id = "")),
    "description_blank"
  )
})

test_that("a call that states facts keeps the checks and messages of its values", {
  bp <- r8to_raven(
    Raven(sbp = c(120, 135), dbp = c(80, 85)),
    rules = list(rule(dbp < sbp))
  )
  refuses(
    r8set(bp, list(dbp = c(130, 140)), unit = c(dbp = "mm[Hg]")),
    "value_problems"
  )
  s <- r8set(bp, list(dbp = c(70, 75)), unit = c(dbp = "mm[Hg]"))
  expect_length(r8rules(s), 1L)
  expect_length(r8rules(r8set(bp, unit = c(dbp = "mm[Hg]"))), 1L)
  expect_identical(stated(s, "dbp")[[1L]], "mm[Hg]")
  V <- declare_in("stated2", {
    new_table_type("V", columns = list(n = type_integer()), open = TRUE)
  })
  v <- V(n = 1:2)
  expect_message(
    r8set(v, list(n = c(3, 4), w = c(1, 2)), unit = c(w = "kg")),
    class = "r8_conversion"
  )
  # A refused statement writes no message of a conversion.
  expect_no_message(refuses(
    r8set(v, list(n = c(3, 4), w = c(1, 2)), unit = c(w = " kg")),
    "unit_blank"
  ))
})

test_that("r8dry_run() of r8set() lists the facts that the call changes", {
  r <- bodies()
  facts <- function(p) as.list(as.data.frame(p$facts))
  p <- r8dry_run(r8set(r, unit = c(height = "cm", id = "1")))
  expect_identical(
    facts(p),
    list(
      column = c("id", "height"),
      fact = c("unit", "unit"),
      from = c(NA, "m"),
      to = c("1", "cm")
    )
  )
  expect_identical(p$columns$change, rep("kept", 3L))
  # New values leave the facts of the earlier ones, and an expression gives a
  # unit.
  p <- r8dry_run(r8set(
    r,
    calcs(weight = weight * 1000, twice = height + height),
    unit = c(weight = "g")
  ))
  expect_identical(
    facts(p),
    list(
      column = c("weight", "weight", "twice"),
      fact = c("unit", "description", "unit"),
      from = c("kg", "Weight at admission", NA),
      to = c("g", NA, "m")
    )
  )
  expect_null(r8dry_run(r8set(r, unit = c(weight = "kg")))$facts)
  expect_null(r8dry_run(r8drop(r, "id"))$facts)
  # The checks of the call.
  refuses(r8dry_run(r8set(r, unit = c(nope = "kg"))), "unknown_column")
  refuses(
    r8dry_run(r8set(r, calcs(t = weight + weight), unit = c(t = "g"))),
    "unit_differs"
  )
  refuses(
    r8dry_run(r8set(r, calcs(t = weight), of = c(t = "id"))),
    "column_of"
  )
})

scenario(
  "F52",
  "a total of kilograms stated in grams is refused",
  situation = "A user adds two columns of weights in kilograms and means to have the total in grams: the call states the unit of the new column and leaves out the factor of 1000.",
  risk = "The total holds kilograms under the unit g, and every later computation and table reads it a thousand times too small, with no message.",
  result = "r8set() refuses the call, naming the unit of the expression and the unit stated, with the factor to multiply by; the product, which has no unit of its own, takes the unit stated.",
  code = {
    w <- r8set(
      Raven(fat = c(12, 20), lean = c(48, 62)),
      unit = c(fat = "kg", lean = "kg")
    )
    e <- refuses(
      r8set(w, calcs(total = fat + lean), unit = c(total = "g")),
      "unit_differs"
    )
    expect_match(
      conditionMessage(e),
      "multiply the expression by the number of \"g\" in one \"kg\"",
      fixed = TRUE
    )
    total <- r8set(w, calcs(total = (fat + lean) * 1000), unit = c(total = "g"))
    expect_identical(total$total, c(60000, 82000))
    expect_identical(r8columns(total)$unit, c("kg", "kg", "g"))
  }
)
