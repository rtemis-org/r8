# test-188-absent-columns.R
# ::R8::
# 2026- EDG rtemis.org

# A rule of a table type may read an optional column, and holds for a table
# without that column. A raven has no type of a column that it lacks, so each of
# its rules reads columns that it has: an operation that gives a raven of such a
# table leaves the rule, and a message of the class `r8_rules` names it. The
# raven keeps the other rules and the types of the columns.

Visit <- declare_in("absent1", {
  new_table_type(
    "Visit",
    columns = list(
      id = type_integer(min = 1L),
      arm = type_character(),
      weight = column(type_double(min = 0), unit = "kg"),
      lean = column(type_double(min = 0), required = FALSE, unit = "kg")
    ),
    open = TRUE,
    rules = list(
      LEAN = rule(lean <= weight),
      HEAVIEST = rule(weight < 500)
    )
  )
})

# Two visits without the optional column `lean`, with an extra column of a
# stricter type than its vector's.
visits <- function() {
  x <- Visit(id = 1:2, arm = c("a", "b"), weight = c(60, 72))
  r8set(x, list(score = calc(id / 2, type = type_double(min = 0))))
}

# Asserts that the table `r` is valid, and that its document and its file give
# it again.
expect_whole <- function(r, label) {
  expect_no_error(r8validate(r))
  expect_no_error(r8to_json(r))
  f <- tempfile(fileext = ".r8d")
  on.exit(unlink(f), add = TRUE)
  r8write(r, f, verbosity = 0L)
  expect_identical(r8read(f, verbosity = 0L), r, label = label)
}

test_that("every raven of a table without an optional column is valid, and is read again", {
  x <- visits()
  y <- Raven(id = 1:2, z = c(1, 2))
  none <- character()
  kept <- "HEAVIEST"
  # Each operation, with the rules that its result holds.
  operations <- list(
    to_raven = list(r8to_raven(x, verbosity = 0L), kept),
    convert = list(r8convert(x, Raven, verbosity = 0L), kept),
    upcast = list(r8upcast(x, Raven, verbosity = 0L), kept),
    retyped = list(
      r8to_raven(
        x,
        types = list(arm = type_character(values = c("a", "b"))),
        verbosity = 0L
      ),
      kept
    ),
    rename = list(
      r8rename(r8to_raven(x, verbosity = 0L), "id", "patient"),
      kept
    ),
    rename_read = list(
      r8rename(r8to_raven(x, verbosity = 0L), "weight", "mass"),
      kept
    ),
    clean_names = list(
      r8clean_names(r8to_raven(x, verbosity = 0L), style = "upper_snake"),
      kept
    ),
    select = list(r8select(x, c("arm", "weight"), verbosity = 0L), kept),
    drop = list(r8drop(x, "weight", verbosity = 0L), none),
    left_join = list(
      r8join(x, y, by = "id", relationship = "many_to_many", verbosity = 0L),
      kept
    ),
    inner_join_of_y = list(
      r8join(y, x, by = "id", how = "inner", verbosity = 0L),
      kept
    ),
    unpivot = list(
      r8unpivot(
        x,
        "weight",
        names_to = "measure",
        values_to = "value",
        verbosity = 0L
      ),
      none
    )
  )
  for (n in names(operations)) {
    r <- operations[[n]][[1L]]
    expect_s3_class(r, "R8::Raven")
    expect_identical(
      names(r8rules(r)) %||% character(),
      operations[[n]][[2L]],
      label = n
    )
    expect_whole(r, n)
  }
})

test_that("a message names the rule that a conversion leaves", {
  x <- visits()
  text <- paste(
    "Rule `LEAN` dropped: it reads column `lean`, which the table lacks.",
    "[rules_dropped]\n"
  )
  calls <- list(
    `R8::to_raven` = function(v) r8to_raven(x, verbosity = v),
    `R8::to_raven` = function(v) r8convert(x, Raven, verbosity = v),
    `R8::to_raven` = function(v) r8upcast(x, Raven, verbosity = v),
    `R8::to_raven` = function(v) {
      r8to_raven(x, types = list(weight = type_double()), verbosity = v)
    }
  )
  for (i in seq_along(calls)) {
    command_end()
    m <- expect_message(calls[[i]](1L), class = "r8_rules")
    expect_s3_class(m, "r8_info_rules_dropped")
    expect_identical(conditionMessage(m), text)
    expect_identical(m[["function_name"]], names(calls)[[i]])
    command_end()
    expect_no_message(calls[[i]](0L))
  }
  # A table with the column keeps the rule, and the call has no message.
  whole <- Visit(id = 1L, arm = "a", weight = 60, lean = 48)
  expect_no_message(r <- r8to_raven(whole))
  expect_named(r8rules(r), c("LEAN", "HEAVIEST"))
})

test_that("a selection that makes a raven names the rule over a column that the table lacks", {
  x <- visits()
  kept <- c("arm", "weight")
  f <- tempfile(fileext = ".r8d")
  on.exit(unlink(f), add = TRUE)
  r8write(x, f, verbosity = 0L)
  text <- paste(
    "Rule `LEAN` dropped: it reads column `lean`, which the table lacks.",
    "[rules_dropped]\n"
  )
  # The file lacks `lean` as the value does, and a read of some of its columns
  # names it as a selection does.
  calls <- list(
    `R8::select` = function(v) r8select(x, kept, verbosity = v),
    `R8::read` = function(v) r8read(f, columns = kept, verbosity = v)
  )
  for (i in seq_along(calls)) {
    command_end()
    m <- withCallingHandlers(
      expect_message(calls[[i]](1L), class = "r8_rules"),
      message = function(m) {
        if (!inherits(m, "r8_rules")) invokeRestart("muffleMessage")
      }
    )
    expect_s3_class(m, "r8_info_rules_dropped")
    expect_identical(conditionMessage(m), text)
    expect_identical(m[["function_name"]], names(calls)[[i]])
  }
})

test_that("a declared column keeps its name, and a raven renames it with its rules", {
  x <- visits()
  whole <- Visit(id = 1L, arm = "a", weight = 60, lean = 48)
  # The name of each declared column is part of the type, whether the column is
  # required or optional.
  refused <- alist(
    r8rename(whole, "lean", "lean_mass"),
    r8rename(whole, "id", "patient"),
    r8rename(x, c("score", "weight"), c("points", "mass")),
    r8clean_names(whole, style = "upper_snake"),
    r8dry_run(r8rename(whole, "lean", "lean_mass"))
  )
  for (call in refused) {
    expect_error(eval(call), class = "r8_error_rename_declared")
  }
  e <- expect_error(
    r8rename(whole, "lean", "lean_mass"),
    class = "r8_error_rename_declared"
  )
  expect_match(
    conditionMessage(e),
    "r8to_raven(whole) gives a raven, a table without a declared type, whose columns can be renamed",
    fixed = TRUE
  )
  # A raven renames the column, and its rule reads the new name.
  r <- r8rename(r8to_raven(whole), "lean", "lean_mass")
  expect_s3_class(r, "R8::Raven")
  expect_named(r8rules(r), c("LEAN", "HEAVIEST"))
  expect_error(r$lean_mass <- 61, class = "r8_error_value_problems")
  # An undeclared column renames, and the value keeps its type; a name that
  # changes nothing is no rename.
  expect_s3_class(r8rename(x, "score", "points"), "absent1::Visit")
  expect_s3_class(r8rename(x, "id", "id"), "absent1::Visit")
  # A dry run writes no message.
  expect_no_message(r8dry_run(r8rename(x, "score", "points")))
})

test_that("a column that takes the name of the absent column is not read by the rule", {
  x <- visits()
  # In a raven, `lean` holds the patients' numbers.
  r <- r8rename(r8to_raven(x, verbosity = 0L), "id", "lean")
  expect_s3_class(r, "R8::Raven")
  expect_named(r8rules(r), "HEAVIEST")
  # `score`, not declared by the type, is checked as the declared column.
  expect_error(
    r8rename(r8set(x, list(score = c(1, 100))), "score", "lean"),
    class = "r8_error_value_problems"
  )
  # A column of the other table of a join.
  y <- Raven(id = 1:2, lean = c(900, 900))
  j <- r8join(x, y, by = "id", how = "inner", verbosity = 0L)
  expect_s3_class(j, "R8::Raven")
  expect_named(r8rules(j), "HEAVIEST")
  expect_whole(j, "join")
})

test_that("a raven with other types keeps the types, the facts, and the rules not named", {
  x <- visits()
  r <- r8to_raven(
    x,
    types = list(weight = type_double(min = 0, max = 400)),
    verbosity = 0L
  )
  plain <- r8to_raven(x, verbosity = 0L)
  columns <- r8columns(r)
  before <- r8columns(plain)
  others <- columns$name != "weight"
  expect_identical(columns$type[others], before$type[others])
  expect_identical(columns$unit, before$unit)
  expect_false(columns$type[!others] == before$type[!others])
  expect_identical(r8rules(r), r8rules(plain))
  expect_error(r$score <- c(-1, 1), class = "r8_error_value_problems")
  expect_error(r$id <- c(0L, 1L), class = "r8_error_value_problems")
  expect_error(r$weight <- c(450, 60), class = "r8_error_value_problems")
  # The cells are checked against the type given.
  e <- expect_error(
    r8to_raven(x, types = list(weight = type_double(max = 70))),
    class = "r8_error_value_problems"
  )
  expect_identical(e[["problems"]][["path"]], "/weight/1")
  # A raven keeps its own.
  again <- r8to_raven(
    r,
    types = list(arm = type_character(values = c("a", "b")))
  )
  expect_identical(r8rules(again), r8rules(r))
  expect_identical(
    r8columns(again)$type[columns$name != "arm"],
    columns$type[columns$name != "arm"]
  )
  expect_error(again$arm <- c("a", "c"), class = "r8_error_value_problems")
  expect_error(
    r8to_raven(x, types = list(lean = type_double())),
    class = "r8_error_unknown_column"
  )
})

test_that("`types` of r8to_raven() names columns of its input", {
  types <- list(age = type_double(), agee = type_double(), zz = type_double())
  d <- data.frame(age = 50, sex = "F")
  for (x in list(d, r8to_raven(d))) {
    e <- expect_error(
      r8to_raven(x, types = types),
      class = "r8_error_unknown_column"
    )
    expect_match(
      conditionMessage(e),
      "`agee` is not a column of the table.",
      fixed = TRUE
    )
    # An error in `rownames_to` comes before one in `types`.
    expect_error(
      r8to_raven(x, types = types, rownames_to = "sex"),
      class = "r8_error_column_exists"
    )
    # The column of `rownames_to` is a column of the raven.
    if (!inherits(x, "R8::Raven")) {
      r <- r8to_raven(x, types = list(id = type_integer()), rownames_to = "id")
      expect_identical(r$id, 1L)
    }
  }
})

test_that("a type that a rule of the raven does not admit is refused with the rule's place", {
  x <- r8to_raven(
    data.frame(b = c("u", "v"), a = NA),
    rules = list(rule(b != "w"), rule(is.na(a) | !a))
  )
  e <- expect_error(
    r8to_raven(x, types = list(a = type_character(allow_missing = TRUE))),
    class = "r8_error_value_problems"
  )
  expect_identical(e[["problems"]][["rule_index"]], 2L)
  expect_match(conditionMessage(e), "rule 2", fixed = TRUE)
  # The rules of a raven of a table without rules read each column by its type.
  bare <- r8to_raven(data.frame(a = c(1, 2), b = c("u", "v")))
  r <- r8to_raven(
    bare,
    types = list(a = type_double(min = 0)),
    rules = list(SMALL = rule(a < 3))
  )
  expect_named(r8rules(r), "SMALL")
  expect_error(r$a <- c(-1, 1), class = "r8_error_value_problems")
  expect_error(
    r8to_raven(bare, rules = list(rule(a < 2))),
    class = "r8_error_value_problems"
  )
  expect_error(
    r8to_raven(bare, rules = list(rule(zz < 2))),
    "zz",
    class = "r8_error"
  )
})

test_that("a raven of no columns keeps its rows through a conversion", {
  empty <- r8to_raven(data.frame(a = 1:3))[, character()]
  expect_identical(nrow(empty), 3L)
  expect_identical(r8to_raven(empty), empty)
  expect_identical(r8to_raven(empty, rules = list()), empty)
})

scenario(
  "F53",
  "a table converted for editing keeps its checks, and the one that it cannot keep is named",
  situation = "A user has a table of patients of a package's type, which checks that each weight is positive and that the lean mass, where the table has it, is at most the weight. The table has no lean mass. The user converts it to a raven, to admit heavier patients than the type does, and saves it to a file.",
  risk = "A conversion to a plain data frame loses every check and every unit. A conversion that keeps the check of the absent column gives a file that cannot be read again.",
  result = "r8to_raven() keeps the types of the columns, their units, and the rules over the columns present, and a message names the rule that it drops. The user replaces one rule, a negative weight is still refused, and the file is read again as the same table.",
  code = {
    command_end()
    x <- Visit(id = 1:2, arm = c("a", "b"), weight = c(60, 72))
    expect_message(
      r <- r8to_raven(x),
      "Rule `LEAN` dropped: it reads column `lean`, which the table lacks.",
      fixed = TRUE
    )
    expect_identical(r8columns(r)$unit, c(NA, NA, "kg"))
    expect_error(r$weight <- c(60, 510), class = "r8_error_value_problems")
    r <- r8to_raven(r, rules = list(HEAVIEST = rule(weight < 700)))
    types_changed(r$weight <- c(60, 510))
    expect_error(r$weight <- c(-1, 1), class = "r8_error_value_problems")
    f <- tempfile(fileext = ".r8d")
    on.exit(unlink(f), add = TRUE)
    r8write(r, f, verbosity = 0L)
    expect_identical(r8read(f, verbosity = 0L), r)
  }
)

test_that("a selection without a required column says that the result is a raven", {
  whole <- Visit(id = 1L, arm = "a", weight = 60, lean = 48)
  text <- paste(
    "The result is a raven: it lacks column `id`, which `absent1::Visit`",
    "requires. [type_changed]\n"
  )
  kept <- c("arm", "weight", "lean")
  f <- tempfile(fileext = ".r8d")
  on.exit(unlink(f), add = TRUE)
  r8write(whole, f, verbosity = 0L)
  calls <- list(
    `R8::select` = function(v) r8select(whole, kept, verbosity = v),
    `R8::drop` = function(v) r8drop(whole, "id", verbosity = v),
    `R8::read` = function(v) {
      # The read's own line of the file is muffled.
      withCallingHandlers(
        r8read(f, columns = kept, verbosity = v),
        message = function(m) {
          if (!inherits(m, "r8_types")) invokeRestart("muffleMessage")
        }
      )
    }
  )
  for (i in seq_along(calls)) {
    command_end()
    m <- expect_message(calls[[i]](1L), class = "r8_types")
    expect_s3_class(m, "r8_info_type_changed")
    expect_identical(conditionMessage(m), text)
    expect_identical(m[["function_name"]], names(calls)[[i]])
    command_end()
    expect_no_message(r <- calls[[i]](0L))
    expect_s3_class(r, "R8::Raven")
  }
  # The index of columns states it too.
  command_end()
  expect_message(whole[, kept], class = "r8_info_type_changed")
  command_end()
  expect_message(whole[kept], class = "r8_info_type_changed")
  # A selection that keeps every required column keeps the type, silently.
  command_end()
  expect_no_message(r <- r8select(whole, c("id", "arm", "weight")))
  expect_s3_class(r, "absent1::Visit")
})

test_that("a selection of R8's own result tables keeps their types, silently", {
  # Every column of R8's results is optional, so any selection keeps the type.
  x <- visits()
  about <- r8columns(x)
  expect_no_message(r <- about[, c("name", "unit")])
  expect_s3_class(r, "R8::Columns")
  expect_no_message(r <- r8select(about, "type"))
  expect_s3_class(r, "R8::Columns")
  rules <- r8check(x, type = Visit)$rules
  expect_no_message(r <- rules[, c("rule", "failed")])
  expect_s3_class(r, "R8::ReportRules")
})
