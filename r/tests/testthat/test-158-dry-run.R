# test-158-dry-run.R
# ::R8::
# 2026- EDG rtemis.org

# What a call of a table function would change, before it runs: r8dry_run(),
# the type R8::Changes, and its print. The dry run of r8join() is in
# test-181-join.R.
# spec: R8/io#a-dry-run-of-a-call

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# The columns of a dry run as a data frame.
changed <- function(p) {
  as.data.frame(p$columns)
}

test_that("r8dry_run() gives the changes of a rename, a cleaning, a selection, and a drop", {
  cols <- list(c(40, 52), c("f", "m"), c(120, 135))
  names(cols) <- c("Age (years)", "sex", "sbp")
  r <- do.call(Raven, cols)
  p <- r8dry_run(r8clean_names(r))
  expect_s3_class(p, "R8::Changes")
  expect_identical(p$call, "r8clean_names(r)")
  expect_identical(c(p$rows, p$rows_after), c(2L, 2L))
  ch <- changed(p)
  expect_identical(ch$to, c("age_years", "sex", "sbp"))
  expect_identical(ch$change, c("renamed", "kept", "kept"))
  expect_identical(ch$type_to, ch$type)
  expect_identical(
    changed(r8dry_run(r8rename(r, "sex", "gender")))$change,
    c("kept", "renamed", "kept")
  )
  expect_identical(
    changed(r8dry_run(r8select(r, "sbp")))$change,
    c("dropped", "dropped", "kept")
  )
  d <- changed(r8dry_run(r8drop(r, "sex")))
  expect_identical(d$change, c("kept", "dropped", "kept"))
  expect_identical(d$type_to[[2L]], NA_character_)
  # The table is as it was.
  expect_identical(names(r), c("Age (years)", "sex", "sbp"))
})

test_that("the dry runs of a selection, a drop, a set, a rename, a cleaning, and a filter state each column of a table with declared columns", {
  Lab <- declare_in("dryrun158c", {
    new_table_type(
      "Lab",
      columns = list(
        id = type_integer(),
        w = column(type_double(min = 0), unit = "kg")
      ),
      open = TRUE
    )
  })
  x <- r8set(
    Lab(id = 1:2, w = c(1.5, 2.5)),
    list(`Extra A` = c(3, 4), note = c("x", "y")),
    verbosity = 0L
  )
  rows <- function(p) {
    ch <- changed(p)
    expect_true(all(vapply(ch, is.character, TRUE)))
    c(
      paste(
        ch$table,
        ch$column,
        ch$to,
        ch$change,
        ch$type,
        ch$type_to,
        sep = "|"
      ),
      paste(p$rows, p$rows_after)
    )
  }
  id <- "x|id|id|kept|integer|integer"
  w <- "x|w|w|kept|double [0, Inf)|double [0, Inf)"
  a <- "optional double [-Inf, Inf] or NaN"
  extra <- paste0("x|Extra A|Extra A|kept|", a, "|", a)
  note <- "x|note|note|kept|optional character|optional character"
  renamed <- paste0("x|Extra A|extra_a|renamed|", a, "|", a)
  expect_identical(
    rows(r8dry_run(r8select(x, c("w", "Extra A")))),
    c(
      "x|id|NA|dropped|integer|NA",
      w,
      extra,
      "x|note|NA|dropped|optional character|NA",
      "2 2"
    )
  )
  expect_identical(
    rows(r8dry_run(r8drop(x, "note"))),
    c(id, w, extra, "x|note|NA|dropped|optional character|NA", "2 2")
  )
  expect_identical(
    rows(r8dry_run(r8set(
      x,
      list(z = calc(w * 2), `Extra A` = calc(id, type = type_integer()))
    ))),
    c(
      id,
      w,
      paste0("x|Extra A|Extra A|retyped|", a, "|integer"),
      note,
      paste0("NA|NA|z|added|NA|", a),
      "2 2"
    )
  )
  expect_identical(
    rows(r8dry_run(r8rename(x, "Extra A", "extra_a"))),
    c(id, w, renamed, note, "2 2")
  )
  expect_identical(
    rows(r8dry_run(r8clean_names(x, verbosity = 0L))),
    c(id, w, renamed, note, "2 2")
  )
  expect_identical(
    rows(r8dry_run(r8filter(x, rule(w > 2)))),
    c(id, w, extra, note, "2 1")
  )
})

test_that("the dry runs of r8select() and r8drop() give each column's type in the result, as r8columns() of the result does", {
  Lab <- declare_in("dryrun158", {
    new_table_type(
      "Lab",
      columns = list(
        id = type_integer(),
        w = column(type_double(min = 0), unit = "kg"),
        g = type_character()
      ),
      open = TRUE
    )
  })
  x <- r8set(
    Lab(id = 1:2, w = c(1.5, 2.5), g = c("a", "b")),
    list(note = c("x", "y")),
    verbosity = 0L
  )
  # The type kept, a raven in the order asked, a drop in the order of `x`,
  # and an each().
  calls <- list(
    quote(r8select(x, c("note", "g", "id", "w"), verbosity = 0L)),
    quote(r8select(x, c("note", "w"), verbosity = 0L)),
    quote(r8drop(x, c("note", "id"), verbosity = 0L)),
    quote(r8select(x, each(base_type = "character"), verbosity = 0L))
  )
  for (call in calls) {
    p <- eval(bquote(r8dry_run(.(call))))
    v <- eval(call)
    d <- changed(p)
    kept <- d[d$change == "kept", ]
    expect_identical(
      kept$type_to[match(names(v), kept$to)],
      r8columns(v)$type,
      info = deparse(call)
    )
    expect_identical(p$rows_after, 2L)
  }
})

test_that("the dry runs of r8rename() and r8clean_names() refuse as their calls do, and name the column each comes from", {
  expect_identical(attr(r8rename, "r8_body"), "rust")
  expect_identical(attr(r8clean_names, "r8_body"), "rust")
  r <- Raven(a = 1, b = 2)
  refuses(r8dry_run(r8rename(r, "z", "y")), "unknown_column")
  refuses(r8dry_run(r8rename(r, "a", "b")), "column_exists")
  refuses(
    r8dry_run(r8clean_names(r, style = "kebab")),
    "value_problems_argument"
  )
  refuses(r8dry_run(r8clean_names(r, like = list(a = 1))), "not_r8_table")
  cols <- list(1, 2)
  names(cols) <- c("Age (years)", "% fat")
  m <- do.call(Raven, cols)
  first <- r8clean_names(m, keep_names = TRUE)
  ch <- changed(r8dry_run(r8clean_names(m, keep_names = TRUE)))
  expect_identical(ch$column, c("Age (years)", "% fat"))
  expect_identical(ch$to, c("age_years", "percent_fat"))
  # A second version of the data takes the names of the first by their
  # source names.
  v2 <- Raven(`% fat` = 3, `Age (years)` = 4)
  ch <- changed(r8dry_run(r8clean_names(v2, like = first)))
  expect_identical(ch$to, c("percent_fat", "age_years"))
  expect_identical(ch$change, c("renamed", "renamed"))
  # A table whose names are clean gives itself.
  expect_identical(r8clean_names(r), r)
  expect_identical(
    changed(r8dry_run(r8clean_names(r)))$change,
    c("kept", "kept")
  )
})

test_that("r8dry_run() of r8set() gives the columns added, replaced, and retyped", {
  r <- Raven(sex = c("f", "m"), sbp = c(120, 135))
  p <- r8dry_run(r8set(
    r,
    list(
      high = calc(sbp > 130),
      sbp = calc(sbp > 1, type = type_logical()),
      w = c(1L, 2L)
    )
  ))
  ch <- changed(p)
  expect_identical(ch$table, c("x", "x", NA, NA))
  expect_identical(ch$column, c("sex", "sbp", NA, NA))
  expect_identical(ch$to, c("sex", "sbp", "high", "w"))
  expect_identical(ch$change, c("kept", "retyped", "added", "added"))
  expect_identical(ch$type_to[3:4], c("optional logical", "optional integer"))
  expect_identical(p$rows_after, 2L)
  same <- changed(r8dry_run(r8set(r, list(sbp = calc(sbp / 10)))))
  expect_identical(same$change, c("kept", "replaced"))
  # A declared column keeps its type.
  P <- declare_in("prev1", {
    new_table_type(
      "P",
      columns = list(w = column(type_double(min = 0))),
      open = TRUE
    )
  })
  q <- changed(r8dry_run(r8set(P(w = c(1, 2)), list(w = c(3, 4)))))
  expect_identical(q$change, "replaced")
  # The checks of the call run: an expression that does not fit the table.
  refuses(
    r8dry_run(r8set(r, list(z = calc(nope + 1)))),
    "expression_problems"
  )
  # The vectors are checked as the call checks them: the length, a declared
  # column's type, and the rules that read them.
  refuses(r8dry_run(r8set(r, list(w = 1:3))), "value_problems")
  refuses(
    r8dry_run(r8set(P(w = c(1, 2)), list(w = c(-1, 2)))),
    "value_problems"
  )
  bp <- r8to_raven(
    Raven(sbp = c(120, 135), dbp = c(80, 85)),
    rules = list(rule(dbp < sbp))
  )
  refuses(r8dry_run(r8set(bp, list(dbp = c(130, 140)))), "value_problems")
  # A rule that reads a computed column is checked by the call alone, which
  # evaluates the column.
  both <- r8dry_run(r8set(bp, list(dbp = c(130, 140), sbp = calc(sbp + 100))))
  expect_identical(changed(both)$change, c("replaced", "replaced"))
  expect_identical(bp$dbp, c(80, 85))
})

test_that("r8dry_run() of a summary and a map leaves the rows it cannot know, and that of a filter counts them", {
  r <- Raven(
    sex = c("f", "m", "f"),
    sbp = c(120, 135, 128),
    age = c(40, 52, 61)
  )
  s <- r8dry_run(r8summarize(
    r,
    list(n = calc(n()), m = calc(mean(sbp))),
    by = "sex"
  ))
  expect_identical(s$rows_after, NA_integer_)
  ch <- changed(s)
  expect_identical(ch$to, c("sex", NA, NA, "n", "m"))
  expect_identical(ch$change, c("kept", "dropped", "dropped", "added", "added"))
  expect_identical(
    ch$type_to[4:5],
    c("optional integer", "optional double [-Inf, Inf] or NaN")
  )
  expect_identical(
    r8dry_run(r8summarize(r, list(n = calc(n()))))$rows_after,
    1L
  )
  refuses(
    r8dry_run(r8summarize(r, list(sex = calc(n())), by = "sex")),
    "entry_problems"
  )
  m <- changed(r8dry_run(r8map(
    r,
    calc(mean(each("sbp", "age"))),
    by = "sex"
  )))
  expect_identical(m$change, c("kept", "replaced", "replaced"))
  # The dry run of a filter evaluates its rule, as the call does, and gathers
  # no row.
  f <- r8dry_run(r8filter(r, rule(sbp > 125)))
  expect_identical(f$rows_after, 2L)
  expect_identical(f$rows_after, nrow(r8filter(r, rule(sbp > 125))))
  expect_identical(changed(f)$change, c("kept", "kept", "kept"))
  refuses(r8dry_run(r8filter(r, rule(nope > 1))), "expression_problems")
  refuses(
    r8dry_run(r8filter(r, rule(log(sbp - 130) > 0))),
    "expression_no_value"
  )
  expect_identical(
    r8dry_run(r8filter(r, rule(sbp > 200)))$rows_after,
    0L
  )
})

test_that("r8dry_run() takes a call of a table function", {
  r <- Raven(a = 1)
  e <- refuses(r8dry_run(mean(1)), "dry_run_call")
  expect_match(conditionMessage(e), "r8unpivot(), or r8pivot()", fixed = TRUE)
  refuses(r8dry_run(r), "dry_run_call")
  refuses(r8dry_run(r8rename(list(a = 1), "a", "b")), "not_r8_table")
  # An argument that is a table function's call runs; the outer call is dry run.
  p <- r8dry_run(r8rename(r8set(r, list(b = 2)), "b", "c"))
  expect_identical(changed(p)$change, c("kept", "renamed"))
})

test_that("r8dry_run() runs the call's companion in place of its function, and the function in an argument", {
  r <- Raven(a = 1, b = 2, c = 3)
  # A call of `R8::name` runs as a call of `name`.
  expect_identical(
    changed(r8dry_run(R8::r8select(r, "b")))$change,
    c("dropped", "kept", "dropped")
  )
  # The generic's own call in an argument runs; the outer call is dry run.
  p <- r8dry_run(r8select(r8select(r, c("a", "b")), "b"))
  expect_identical(p$rows, 1L)
  expect_identical(changed(p)$change, c("dropped", "kept"))
  # The generic checks the arguments as its call does.
  refuses(r8dry_run(r8drop(r, "z")), "unknown_column")
  # A map over a list changes no table.
  op <- options(r8.namespace = "dryrun")
  on.exit(options(op))
  half <- new_function(
    "half",
    function(v = arg(type_double())) v / 2,
    return_type = type_double()
  )
  refuses(r8dry_run(r8map(list(1, 2), half)), "not_r8_table")
  # A method without the companion refuses the call.
  refuses(method_companion(function(x) x, "dry_run"), "dry_run_call")
  # The functions run as they do outside a dry run.
  expect_identical(names(r8select(r, "a")), "a")
  expect_identical(r8map(list(1, 2), half), c(0.5, 1))
})


# The print of R8::Changes: the core composes it (rtemis_r8::table::changes::text).

# The lines of the print of `p`, `width` characters wide, in the grid without
# lines, with the signs that a session writing UTF-8 shows in ASCII.
printed <- function(p, width = 80L) {
  op <- options(width = width, r8.table_style = "grid")
  on.exit(options(op))
  gsub(
    "\u2026",
    "...",
    gsub("\u2192", "->", unclass(format(p)), fixed = TRUE),
    fixed = TRUE
  )
}

changes_table <- function() {
  Raven(
    sex = c("f", "m", "f"),
    sbp = c(120, 135, 128),
    age = c(40L, 52L, 61L)
  )
}

test_that("the print of a set states the call, the rows, the count of the columns, and the columns that change", {
  r <- changes_table()
  p <- r8dry_run(r8set(
    r,
    list(z = calc(sbp + 1), sbp = calc(sbp > 130, type = type_logical()))
  ))
  expect_identical(
    printed(p),
    c(
      "<R8::Changes> r8set(r, list(z = calc(sbp + 1), sbp = calc(sbp > 130,",
      "  type = type_logical())))",
      "rows: 3",
      "columns: 1 added, 1 retyped, 2 kept",
      "  column  change   type",
      "  sbp     retyped  double -> logical",
      "  z       added    double"
    )
  )
  # The print writes the text of format(); str() and the members keep the
  # value's structure.
  op <- options(width = 80L, r8.table_style = "grid")
  on.exit(options(op))
  expect_identical(capture.output(print(p)), unclass(format(p)))
  expect_identical(unclass(r8inspect(p))[[1L]], "<R8::Changes>")
  expect_identical(p$columns$change, c("kept", "retyped", "kept", "added"))
})

test_that("a retype that the short notation hides prints both types in full", {
  x <- r8to_raven(
    data.frame(sbp = c(120, NA, 150)),
    types = list(sbp = type_option(type_double(min = 0, max = 300)))
  )
  p <- r8dry_run(r8set(x, list(sbp = calc(sbp / 7.5))))
  expect_identical(p$columns$change, "retyped")
  lines <- printed(p, width = 120L)
  expect_match(
    lines[[length(lines)]],
    paste0("retyped  ", p$columns$type, " -> ", p$columns$type_to),
    fixed = TRUE
  )
})

test_that("the print of a set in a box draws the grid of a table", {
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]), "the box needs UTF-8")
  op <- options(width = 80L, r8.table_style = "box")
  on.exit(options(op))
  p <- r8dry_run(r8set(changes_table(), list(z = calc(sbp + 1))))
  expect_identical(
    unclass(format(p)),
    c(
      "<R8::Changes> r8set(changes_table(), list(z = calc(sbp + 1)))",
      "rows: 3",
      "columns: 1 added, 3 kept",
      "\u250c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u252c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u252c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2510",
      "\u2502 column \u2502 change \u2502 type   \u2502",
      "\u251c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u253c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u253c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2524",
      "\u2502 z      \u2502 added  \u2502 double \u2502",
      "\u2514\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2534\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2534\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2518"
    )
  )
})

test_that("the print of a set states each fact that changes", {
  rr <- r8set(Raven(sbp = c(120, 135)), unit = c(sbp = "mm[Hg]"))
  expect_identical(
    printed(r8dry_run(r8set(rr, list(sbp = calc(sbp / 10))))),
    c(
      "<R8::Changes> r8set(rr, list(sbp = calc(sbp/10)))",
      "rows: 2",
      "columns: 1 replaced",
      "  column  change    type",
      "  sbp     replaced  double",
      "unit of sbp: \"mm[Hg]\" -> none"
    )
  )
})

test_that("the print of a map states the rows it does not count and the columns of its each()", {
  r <- changes_table()
  expect_identical(
    printed(r8dry_run(r8map(r, calc(mean(each("sbp", "age"))), by = "sex"))),
    c(
      "<R8::Changes> r8map(r, calc(mean(each(\"sbp\", \"age\"))), by = \"sex\")",
      "rows: 3 -> unknown",
      "columns: 1 replaced, 1 retyped, 1 kept",
      "  column  change    type",
      "  sbp     replaced  double",
      "  age     retyped   integer -> double",
      "entry 1, each(\"sbp\", \"age\"): selects sbp, age"
    )
  )
})

test_that("the print of a selection and of a drop lists the columns dropped", {
  r <- changes_table()
  expect_identical(
    printed(r8dry_run(r8select(r, each(base_type = "double"))), width = 100L),
    c(
      "<R8::Changes> r8select(r, each(base_type = \"double\"))",
      "rows: 3",
      "columns: 2 dropped, 1 kept",
      "  column  change   type",
      "  sex     dropped  character",
      "  age     dropped  integer",
      "each(base_type = \"double\"): selects sbp; leaves out sex (base_type), age (base_type)"
    )
  )
  expect_identical(
    printed(r8dry_run(r8drop(r, c("sex", "age")))),
    c(
      "<R8::Changes> r8drop(r, c(\"sex\", \"age\"))",
      "rows: 3",
      "columns: 2 dropped, 1 kept",
      "  column  change   type",
      "  sex     dropped  character",
      "  age     dropped  integer"
    )
  )
})

test_that("the print of a rename and of a cleaning writes each name before and after", {
  expect_identical(
    printed(r8dry_run(r8rename(changes_table(), "sex", "gender"))),
    c(
      "<R8::Changes> r8rename(changes_table(), \"sex\", \"gender\")",
      "rows: 3",
      "columns: 1 renamed, 2 kept",
      "  column        change   type",
      "  sex -> gender  renamed  character"
    )
  )
  cols <- list(c(40, 52), c(21, 30))
  names(cols) <- c("Age (years)", "% fat")
  raw <- do.call(Raven, cols)
  expect_identical(
    printed(r8dry_run(r8clean_names(raw))),
    c(
      "<R8::Changes> r8clean_names(raw)",
      "rows: 2",
      "columns: 2 renamed",
      "  column                   change   type",
      "  Age (years) -> age_years  renamed  double",
      "  % fat -> percent_fat      renamed  double"
    )
  )
})

test_that("the print of a summary lists the columns dropped and added, and what each each() leaves out", {
  p <- r8dry_run(r8summarize(
    changes_table(),
    calcs(n = n(), mean(each(base_type = "double"))),
    by = "sex"
  ))
  expect_identical(
    printed(p, width = 100L),
    c(
      "<R8::Changes> r8summarize(changes_table(), calcs(n = n(), mean(each(base_type = \"double\"))),",
      "  by = \"sex\")",
      "rows: 3 -> unknown",
      "columns: 2 added, 2 dropped, 1 kept",
      "  column    change   type",
      "  sbp       dropped  double",
      "  age       dropped  integer",
      "  n         added    integer",
      "  sbp_mean  added    double",
      "entry 2, each(base_type = \"double\"): selects sbp; leaves out sex (key), age (base_type)"
    )
  )
})

test_that("the print of a filter writes no grid and no line of a part without content", {
  expect_identical(
    printed(r8dry_run(r8filter(changes_table(), rule(sbp > 125)))),
    c(
      "<R8::Changes> r8filter(changes_table(), rule(sbp > 125))",
      "rows: 3 -> 2",
      "columns: 3 kept"
    )
  )
})

test_that("the print of a join lists the columns of y, the keys, the matches, and the result's type", {
  visits <- Raven(patient_id = c(1L, 1L, 2L, 4L), sbp = c(120, 135, 118, 141))
  patients <- Raven(patient_id = 1:3, age = c(40L, 52L, 61L))
  expect_identical(
    printed(r8dry_run(r8join(visits, patients))),
    c(
      "<R8::Changes> r8join(visits, patients)",
      "rows: 4",
      "columns: 1 merged, 3 kept",
      "  table  column      change  type",
      "  y      patient_id  merged  integer",
      "  y      age         kept    integer",
      "keys: patient_id (by default)",
      "x: 1 of 4 rows unmatched, 0 matched more than once",
      "y: 1 of 3 rows unmatched, 1 matched more than once",
      "relationship: many_to_one; result type: R8::Raven"
    )
  )
  # The rules kept and left, and a key of another name.
  x <- r8to_raven(
    Raven(id = 1:3, v = c(1, 2, 3)),
    rules = list(POS = rule(v > 0))
  )
  y <- r8to_raven(
    Raven(pid = 1:3, w = c("a", "b", "c")),
    rules = list(Q = rule(w != "z"))
  )
  expect_identical(
    printed(r8dry_run(r8join(x, y, by = "id", by_y = "pid")))[-(1:6)],
    c(
      "keys: id = pid",
      "x: 0 of 3 rows unmatched, 0 matched more than once",
      "y: 0 of 3 rows unmatched, 0 matched more than once",
      "relationship: one_to_one; result type: R8::Raven",
      "rules kept: POS of x",
      "rules left: Q of y"
    )
  )
})

test_that("the print of an unpivot lists the columns stacked, its each(), and the levels of its names column", {
  bp <- Raven(id = 1:2, sbp_v1 = c(120, 135), sbp_v2 = c(118, NA))
  expect_identical(
    printed(r8dry_run(r8unpivot(
      bp,
      each(starts_with = "sbp"),
      drop_missing = TRUE
    ))),
    c(
      "<R8::Changes> r8unpivot(bp, each(starts_with = \"sbp\"), drop_missing = TRUE)",
      "rows: 2 -> 3",
      "columns: 2 added, 2 stacked, 1 kept",
      "  column          change   type",
      "  sbp_v1 -> value  stacked  double",
      "  sbp_v2 -> value  stacked  double",
      "  name            added    factor (2 levels)",
      "  value           added    double",
      "each(starts_with = \"sbp\"): selects sbp_v1, sbp_v2; leaves out id (starts_with)",
      "levels: \"sbp_v1\", \"sbp_v2\""
    )
  )
})

test_that("the print of a pivot lists its id columns, its names, and its cells", {
  labs <- Raven(id = c(1L, 1L, 2L), test = c("a", "b", "a"), value = c(1, 2, 3))
  expect_identical(
    printed(r8dry_run(r8pivot(labs, "test", values_from = "value", by = "id"))),
    c(
      "<R8::Changes> r8pivot(labs, \"test\", values_from = \"value\", by = \"id\")",
      "rows: 3 -> 2",
      "columns: 2 added, 1 names, 1 spread, 1 kept",
      "  column  change  type",
      "  test    names   character",
      "  value   spread  double",
      "  a       added   double",
      "  b       added   double",
      "id columns: id",
      "names: \"a\", \"b\"",
      "cells: 4, 1 absent"
    )
  )
})

test_that("the print of a dry run is cut to the width, and breaks the call after its commas", {
  long <- "the_sex_of_each_patient_as_recorded_at_the_first_visit"
  p <- r8dry_run(r8rename(changes_table(), "sex", long))
  lines <- printed(p, width = 40L)
  expect_identical(
    lines,
    c(
      "<R8::Changes> r8rename(changes_table(),",
      "  \"sex\", long)",
      "rows: 3",
      "columns: 1 renamed, 2 kept",
      "  column              change   type",
      "  sex -> the_sex_of_...  renamed  character"
    )
  )
  # Each line fits the width in the signs of UTF-8, which take one character
  # each.
  op <- options(width = 40L, r8.table_style = "grid")
  on.exit(options(op))
  expect_true(all(nchar(unclass(format(p)), type = "width") <= 40L))
})

test_that("the print of a dry run of many columns shows the first and the last that change", {
  w <- do.call(Raven, stats::setNames(as.list(1:20), paste0("c", 1:20)))
  lines <- printed(r8dry_run(r8select(w, "c1")))
  expect_identical(lines[3L], "columns: 19 dropped, 1 kept")
  expect_identical(
    lines[9:11],
    c(
      "  c6      dropped  integer",
      "  ... 9 columns not shown",
      "  c16     dropped  integer"
    )
  )
  expect_length(lines, 15L)
})

scenario(
  "F63",
  "the print of a dry run shows the few columns that a call changes among many that it keeps",
  situation = "A user dry runs a call of r8set() on a table of 40 columns, to check which columns the call adds and which it changes before it runs.",
  risk = "A print of every member lists each of the 40 columns with its change and its full type, so the two that change are found only by reading every row, or by filtering the member that holds the columns.",
  result = "The print of r8dry_run() states the call, the rows before and after, and the count of the columns by change, then a grid of the columns that change alone, each type in short notation and written a -> b where it changes; the member columns holds every column.",
  code = {
    wide <- do.call(
      Raven,
      stats::setNames(as.list(as.double(1:40)), paste0("m", 1:40))
    )
    p <- r8dry_run(r8set(
      wide,
      list(total = calc(m1 + m2), m3 = calc(m3 > 1, type = type_logical()))
    ))
    expect_identical(
      printed(p)[-(1:2)],
      c(
        "rows: 1",
        "columns: 1 added, 1 retyped, 39 kept",
        "  column  change   type",
        "  m3      retyped  double -> logical",
        "  total   added    double"
      )
    )
    expect_identical(nrow(p$columns), 41L)
  }
)
