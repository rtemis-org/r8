# test-139-columns.R
# ::R8::
# 2026- EDG rtemis.org

# The functions on tables that change columns and order rows: r8set(), r8drop(),
# r8rename(), and r8sort(); and those that name columns alone: r8deduplicate()
# and r8pairwise_cor().

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

patients <- function(ns, open = TRUE) {
  declare_in(ns, {
    new_table_type(
      "Patients",
      columns = list(
        weight = column(type_double(min = 0), unit = "kg", description = "W"),
        height = column(type_double(min = 0), unit = "m"),
        id = column(type_integer(), unique = TRUE, required = FALSE)
      ),
      open = open,
      rules = list(rule(height < 3))
    )
  })
}

test_that("r8set() adds and replaces columns, and leaves its table as it is", {
  r <- Raven(w = c(60, 82), h = c(1.6, 1.8))
  s <- r8set(r, list(bmi = r$w / r$h^2, w = c(1, 2)))
  expect_identical(names(s), c("w", "h", "bmi"))
  expect_identical(s$w, c(1, 2))
  expect_identical(s$bmi, r$w / r$h^2)
  expect_identical(r$w, c(60, 82))
  # A column of any name, those of the arguments among them.
  odd <- r8set(r, list(x = 1:2, values = 3:4, `a b` = 5:6))
  expect_identical(odd$x, 1:2)
  expect_identical(odd$values, 3:4)
  # Another table gives its columns by as.list(); a data frame or a table
  # itself is refused, with the call that gives them.
  expect_identical(
    names(r8set(r, as.list(data.frame(a = 1:2, b = 3:4)))),
    c("w", "h", "a", "b")
  )
  expect_identical(r8set(r, as.list(Raven(a = 1:2))), r8set(r, list(a = 1:2)))
  expect_identical(r8set(r, list()), r)
  bad <- function(expr, code) refuses(expr, code)
  bad(
    r8set(r, c(a = 1)),
    "not_values"
  )
  bad(r8set(r, list(1:2)), "values_unnamed")
  bad(
    r8set(r, data.frame(a = 1:2)),
    "not_values"
  )
  bad(
    r8set(r, Raven(a = 1:2)),
    "not_values"
  )
  bad(r8set(r, list(w = NULL)), "column_null")
  bad(r8set(iris, list(a = 1)), "not_r8_table")
  refuses(r8set(r, list(a = 1)), "value_problems")
  refuses(
    r8set(r, list(a = 1:2, a = 3:4)),
    "name_repeated"
  )
  # A declared column is checked, with its rules.
  P <- patients("col1")
  p <- P(weight = c(60, 82), height = c(1.6, 1.8))
  expect_s3_class(r8set(p, list(bmi = 1:2)), "col1::Patients")
  refuses(r8set(p, list(weight = c(-1, 2))), "value_problems")
  refuses(r8set(p, list(height = c(1, 4))), "value_problems")
  # A data.table is refused as a data frame is; r8to_raven() copies its columns,
  # which data.table changes in place.
  skip_if_not_installed("data.table")
  dt <- data.table::data.table(a = c(1, 2))
  e <- bad(r8set(r, dt), "not_values")
  expect_match(
    conditionMessage(e),
    "as.list(r8to_raven(dt)) gives the named list of copies of its columns",
    fixed = TRUE
  )
  s <- r8set(r, as.list(r8to_raven(dt)))
  data.table::set(dt, 1L, "a", -1)
  expect_identical(s$a, c(1, 2))
})

# A column that the type declares and the table lacks takes its declared place,
# before, between, or after the columns that the table holds. The result holds
# the cells given, checked as that column.
test_that("r8set() checks a declared column that it adds, at its declared place", {
  count <- function() column(type_integer(min = 0), required = FALSE)
  for (open in c(TRUE, FALSE)) {
    Visit <- declare_in(if (open) "place_open" else "place_closed", {
      new_table_type(
        "Visit",
        columns = list(
          a = count(),
          id = column(type_integer()),
          b = count(),
          d = column(type_double()),
          e = count()
        ),
        open = open
      )
    })
    x <- Visit(id = 1:3, d = c(1, 2, 3))
    if (open) {
      x <- r8set(x, list(q = 7:9))
    }
    declared <- c("a", "id", "b", "d", "e")
    # The result of the columns `values`: each at its place with its cells, the
    # others as they are, and every column valid.
    expect_set <- function(y, values) {
      held <- c(as.list(x)[setdiff(names(x), names(values))], values)
      expect_identical(
        names(y),
        c(intersect(declared, names(held)), if (open) "q")
      )
      expect_identical(as.list(y), held[names(y)])
      expect_no_error(r8validate(y))
    }
    refused <- function(expr, name) {
      e <- refuses(expr, "value_problems")
      expect_match(
        conditionMessage(e),
        paste0("\n  `", name, "`"),
        fixed = TRUE
      )
    }
    for (at in c("a", "b", "e")) {
      set <- function(v) r8set(x, stats::setNames(list(v), at))
      given <- stats::setNames(list(4:6), at)
      expect_set(set(4:6), given)
      expect_set(converted(set(c(4, 5, 6))), given)
      refused(set(c(-1L, 2L, 3L)), at)
      refused(set(c("x", "y", "z")), at)
      refused(set(c(NA, 2L, 3L)), at)
      refused(set(c(1.5, 2, 3)), at)
    }
    expect_set(r8set(x, calcs(a = id + 3L)), list(a = 4:6))
    refused(r8set(x, calcs(a = id - 3L)), "a")
    refused(r8dry_run(r8set(x, list(a = -1:1))), "a")
    # Two columns in another order than the declaration's, and a replacement
    # beside an addition.
    expect_set(r8set(x, list(e = 4:6, a = 7:9)), list(e = 4:6, a = 7:9))
    refused(r8set(x, list(e = -1:1, a = 7:9)), "e")
    refused(r8set(x, list(e = 4:6, a = -1:1)), "a")
    expect_set(
      r8set(x, list(d = c(9, 8, 7), a = 4:6)),
      list(d = c(9, 8, 7), a = 4:6)
    )
    refused(r8set(x, list(d = c("x", "y", "z"), a = 4:6)), "d")
    refused(r8set(x, list(d = c(9, 8, 7), a = -1:1)), "a")
  }
})

test_that("r8validate() reports a column stored in another form than its type declares", {
  skip_without_oracle()
  Lab <- declare_in("stored", {
    new_table_type(
      "Lab",
      columns = list(
        id = column(type_integer()),
        w = column(type_double()),
        `a b` = column(type_factor(c("f", "m")))
      )
    )
  })
  good <- list(id = 1:2, w = c(1, 2), `a b` = factor(c("f", "m")))
  held <- function(...) {
    oracle_any_value(utils::modifyList(good, list(...)), "stored::Lab")
  }
  expect_no_error(r8validate(held()))
  dat <- held(w = 1:2)
  e <- refuses(r8validate(dat), "value_problems")
  expect_identical(e[["problems"]][["code"]], "type_mismatch")
  expect_identical(
    conditionMessage(e),
    paste0(
      "`stored::Lab` has 1 invalid column. [value_problems]\n",
      "  `w` [type_mismatch]\n",
      "    `w` must be doubles, as its type declares, not integers.\n",
      "  Suggestion: r8set(dat, values = list(w = dat$w)) stores it as its type declares"
    )
  )
  # The form declared is a field of the condition as well.
  expect_identical(
    e[["problems"]][["expected"]],
    "doubles, as its type declares"
  )
  # An expression other than a name stands in the call as the user wrote it.
  visits <- list(lab = dat)
  expect_match(
    conditionMessage(refuses(r8validate(visits$lab), "value_problems")),
    "r8set(visits$lab, values = list(w = visits$lab$w)) stores it",
    fixed = TRUE
  )
  # The call suggested gives a valid table, and its message states the change.
  y <- converted(r8set(dat, values = list(w = dat$w)))
  expect_identical(y, Lab(id = 1:2, w = c(1, 2), `a b` = good[["a b"]]))
  expect_no_error(r8validate(y))
  two <- held(id = c(1, 2), `a b` = c("f", "m"))
  e <- refuses(do.call(r8validate, list(two)), "value_problems")
  expect_identical(e[["problems"]][["code"]], rep("type_mismatch", 2L))
  expect_match(
    conditionMessage(e),
    "r8set(x, values = list(id = x$id, `a b` = x$`a b`)) stores them as their types declare",
    fixed = TRUE
  )
  # Plain data held against the type is valid in every form that a call stores.
  expect_no_error(r8validate(
    data.frame(id = c(1, 2), w = 1:2, `a b` = c("f", "m"), check.names = FALSE),
    type = Lab
  ))
})

test_that("r8drop() gives a table without columns", {
  r <- Raven(a = 1:2, b = 3:4, c = 5:6)
  expect_identical(names(r8drop(r, "b")), c("a", "c"))
  expect_identical(names(r8drop(r, c("c", "a"))), "b")
  # A position is no method's type: r8drop() takes names or an each().
  refuses(r8drop(r, 2:3), "method_missing")
  expect_identical(r8drop(r, character()), r)
  refuses(r8drop(r, "z"), "unknown_column")
  # `columns` is declared distinct: a column named twice fails its type, and
  # the record names the generic that the user calls.
  e <- refuses(r8drop(r, c("a", "a")), "value_problems_argument")
  expect_identical(e[["function_name"]], "R8::drop")
  refuses(r8drop(r, -1), "method_missing")
  refuses(r8drop(r, TRUE), "method_missing")
  refuses(r8drop(r, b), "column_name_unquoted")
  none <- r8drop(r, c("a", "b", "c"))
  expect_identical(c(length(none), nrow(none)), c(0L, 2L))
  u <- r8set(r, unit = c(c = "s"))
  expect_identical(r8columns(r8drop(u, "a"))$unit, c(NA, "s"))
  # Many names are found through a map of the columns, each once.
  w <- do.call(Raven, setNames(as.list(1:12), letters[1:12]))
  expect_identical(names(r8drop(w, letters[2:11])), c("a", "l"))
  refuses(r8drop(w, letters[c(1:9, 1)]), "value_problems_argument")
  refuses(r8drop(w, c(letters[1:9], "z")), "unknown_column")
  P <- patients("col2")
  p <- P(weight = 60, height = 1.6, extra = 1)
  expect_s3_class(r8drop(p, "extra"), "col2::Patients")
  expect_message(
    expect_message(q <- r8drop(p, "height"), class = "r8_rules"),
    class = "r8_info_type_changed"
  )
  expect_s3_class(q, "R8::Raven")
  expect_identical(r8columns(q)$unit, c("kg", NA))
})

test_that("r8set_levels() states the levels of a column in their order", {
  r <- r8set(
    Raven(id = 1:4, arm = c("P", NA, "H", "P")),
    description = c(arm = "The arm.")
  )
  s <- r8set_levels(r, "arm", c("H", "P", "L"))
  expect_identical(s$arm, factor(r$arm, levels = c("H", "P", "L")))
  expect_identical(r8columns(s)$description[[2L]], "The arm.")
  expect_identical(r8sort(s, "arm")$id, c(3L, 1L, 4L, 2L))
  expect_message(
    u <- r8set_levels(s, "arm", c("P", "H")),
    class = "r8_info_levels_removed"
  )
  expect_identical(u$arm, factor(r$arm, levels = c("P", "H")))
  expect_silent(r8set_levels(s, "arm", c("P", "H"), verbosity = 0L))
  # An ordered factor stays ordered.
  o <- Raven(g = factor(c("a", "b"), ordered = TRUE))
  expect_identical(
    r8set_levels(o, "g", c("b", "a"))$g,
    factor(c("a", "b"), levels = c("b", "a"), ordered = TRUE)
  )
  refuses(r8set_levels(r, "arm"), "levels_not_stated")
  refuses(r8set_levels(r, "arm", "P"), "levels_held")
  refuses(r8set_levels(s, "arm", "P"), "levels_held")
  refuses(r8set_levels(r, "arm", character()), "levels_none")
  refuses(r8set_levels(r, "arm", c("P", "H", "P")), "levels_repeated")
  refuses(r8set_levels(r, "id", "a"), "levels_column_type")
  refuses(r8set_levels(r, "ar", "a"), "unknown_column")
  refuses(r8set_levels(r, "arm", 1), "value_problems_argument")
  # A level in Latin-1 is that of the same text in UTF-8.
  l <- Raven(g = c("\u00e9", "a"))
  latin1 <- r8set_levels(l, "g", c("a", iconv("\u00e9", "UTF-8", "latin1")))
  expect_identical(levels(latin1$g), c("a", "\u00e9"))
  # No message shows a level of a sensitive column.
  h <- r8set(s, sensitive = c(arm = TRUE))
  e <- tryCatch(r8set_levels(h, "arm", c("L", "H")), error = identity)
  expect_no_match(conditionMessage(e), "\"P\"", fixed = TRUE)
})

test_that("r8rename_levels() renames and merges levels", {
  r <- Raven(arm = factor(c("P", "H", NA, "pbo"), levels = c("P", "H", "pbo")))
  s <- r8rename_levels(r, "arm", c("pbo", "P"), c("placebo", "placebo"))
  expect_identical(
    s$arm,
    factor(c("placebo", "H", NA, "placebo"), levels = c("placebo", "H"))
  )
  x <- r8rename_levels(r, "arm", c("P", "H"), c("H", "P"))
  expect_identical(as.character(x$arm), c("H", "P", NA, "pbo"))
  refuses(r8rename_levels(r, "arm", "pbo", "P"), "levels_taken")
  refuses(r8rename_levels(r, "arm", "Q", "P"), "levels_unknown")
  refuses(r8rename_levels(r, "arm", c("P", "H"), "a"), "levels_count")
  refuses(
    r8rename_levels(r, "arm", c("P", "P"), c("a", "b")),
    "levels_repeated"
  )
  texts <- Raven(arm = c("P", "H"))
  refuses(r8rename_levels(texts, "arm", "P", "a"), "levels_column_type")
  # The levels that a type declares are part of the type; those of an open one change.
  Arms <- declare_in(
    "lev1",
    new_table_type(
      "Arms",
      columns = list(
        arm = type_factor(c("P", "H")),
        site = type_factor_open(allow_missing = TRUE)
      )
    )
  )
  arms <- factor(c("P", "H"), levels = c("P", "H"))
  a <- Arms(arm = arms, site = factor(c("n", NA)))
  refuses(r8rename_levels(a, "arm", "P", "p"), "levels_declared")
  b <- r8rename_levels(a, "site", "n", "north")
  expect_s3_class(b, "lev1::Arms")
  expect_identical(levels(b$site), "north")
})

test_that("a unique column stays unique where its levels stay apart", {
  x <- r8set(Raven(code = c("x", NA, "z")), unique = c(code = TRUE))
  marked <- function(x) r8columns(x)$unique
  expect_no_message(s <- r8set_levels(x, "code", c("z", "x")))
  expect_true(marked(s))
  refuses(s$code[[3L]] <- "x", "value_problems")
  expect_no_message(r <- r8rename_levels(s, "code", c("x", "z"), c("z", "x")))
  expect_identical(as.character(r$code), c("z", NA, "x"))
  expect_true(marked(r))
  # Two levels of one name may make one value of two.
  expect_message(
    m <- r8rename_levels(s, "code", c("x", "z"), c("a", "a")),
    class = "r8_info_facts_dropped"
  )
  expect_false(marked(m))
})

test_that("a computed text is stored as the level of a factor that it names", {
  r <- Raven(id = 1:3, arm = factor(c("P", "H", "P")))
  s <- suppressMessages(r8set(r, list(arm = calc(if (id > 1L) "P" else "H"))))
  expect_identical(s$arm, factor(c("H", "P", "P"), levels = levels(r$arm)))
  refuses(r8set(r, list(arm = calc("Q"))), "value_problems")
})

test_that("r8rename() gives columns other names, and their facts go with them", {
  r <- r8set(Raven(a = 1:2, b = 3:4, c = 5:6), unit = c(b = "m"))
  s <- r8rename(r, "b", "length")
  expect_identical(names(s), c("a", "length", "c"))
  expect_identical(r8columns(s)$unit, c(NA, "m", NA))
  expect_identical(s$length, r$b)
  # Names are exchanged at once, with their facts.
  x <- r8rename(r, c("a", "b"), c("b", "a"))
  expect_identical(x$b, 1:2)
  expect_identical(r8columns(x)$unit, c(NA, "m", NA))
  expect_identical(names(x), c("b", "a", "c"))
  # A new name in Latin-1 is written in UTF-8, as one in UTF-8 is kept.
  l <- r8rename(r, c("a", "c"), c(iconv("é", "UTF-8", "latin1"), "ü"))
  expect_identical(names(l), c("é", "b", "ü"))
  expect_identical(Encoding(names(l)), c("UTF-8", "unknown", "UTF-8"))
  refuses(r8rename(r, 3, "z"), "value_problems_argument")
  refuses(r8rename(r, "z", "y"), "unknown_column")
  refuses(r8rename(r, "a", "b"), "column_exists")
  refuses(r8rename(r, c("a", "b"), "z"), "rename_count")
  refuses(r8rename(r, "a", "$a"), "column_name_invalid")
  refuses(r8rename(r, "a", 1), "value_problems_argument")
  refuses(r8rename(r, c("a", "a"), c("x", "y")), "index_repeated")
  refuses(r8rename(r, c("a", "b"), c("x", "x")), "name_repeated")
  refuses(r8rename(r, "a", NA_character_), "value_problems_argument")
  refuses(r8rename(r, a, "z"), "column_name_unquoted")
  # A refusal places an element from 1, as R counts, in its message and in
  # `received$at`.
  at_of <- function(expr) {
    e <- tryCatch(expr, error = identity)
    c(e$received$at, grepl("at element 2", conditionMessage(e), fixed = TRUE))
  }
  expect_identical(at_of(r8rename(r, c("a", "b"), c("x", "$b"))), c(2L, 1L))
  expect_identical(at_of(r8rename(r, c("a", "a"), c("x", "y"))), c(2L, 1L))
  expect_match(
    conditionMessage(tryCatch(r8rename(r, c("a", "b"), "z"), error = identity)),
    "Received: 1 name",
    fixed = TRUE
  )
  # An extra column of a declared type under another name: the type holds.
  P <- patients("col3")
  e <- r8set(
    P(weight = 60, height = 1.6, number = 7L, site = "a"),
    unit = c(number = "n")
  )
  f <- r8rename(e, "number", "count")
  expect_s3_class(f, "col3::Patients")
  expect_identical(names(f), c("weight", "height", "count", "site"))
  expect_identical(r8columns(f)$unit, c("kg", "m", "n", NA))
  expect_identical(f$count, 7L)
  # A declared column keeps its name; the raven of the table renames it and
  # keeps its facts.
  p <- P(weight = 60, height = 1.6, number = 7L)
  refuses(r8rename(p, "weight", "mass"), "rename_declared")
  q <- r8rename(r8to_raven(p, verbosity = 0L), "weight", "mass")
  expect_s3_class(q, "R8::Raven")
  expect_identical(r8columns(q)$unit, c("kg", "m", NA))
  expect_identical(r8columns(q)$description, c("W", NA, NA))
  # A column that takes a declared name is checked as that column.
  expect_s3_class(r8rename(p, "number", "id"), "col3::Patients")
  twice <- P(weight = c(60, 61), height = c(1.6, 1.7), number = c(7L, 7L))
  refuses(r8rename(twice, "number", "id"), "value_problems")
  # A declared column of a closed table keeps its name.
  C <- patients("col4", open = FALSE)
  refuses(
    r8rename(C(weight = 60, height = 1.6, id = 1L), "id", "number"),
    "rename_declared"
  )
})

# A column that takes a declared name is stored as its declaration stores it,
# with the message of a write.
test_that("a rename to a declared name stores the column as a write stores it", {
  Lab <- declare_in("taken", {
    new_table_type(
      "Lab",
      columns = list(
        id = column(type_integer()),
        number = column(type_double(allow_missing = TRUE), required = FALSE),
        count = column(type_integer(allow_missing = TRUE), required = FALSE),
        arm = column(
          type_factor(c("a", "b"), allow_missing = TRUE),
          required = FALSE
        )
      ),
      open = TRUE
    )
  })
  as_factor <- function(x) factor(x, levels = c("a", "b"))
  cases <- list(
    list("number", 4:6, c(4, 5, 6)),
    list("count", c(4, 5, NA), c(4L, 5L, NA)),
    list("arm", c("b", NA, "a"), as_factor(c("b", NA, "a")))
  )
  for (case in cases) {
    name <- case[[1L]]
    # A clean name differs from the name before by its case.
    held <- function(n, v = case[[2L]]) {
      do.call(
        Lab,
        c(list(id = 1:3), stats::setNames(list(v), n), list(z = 7:9))
      )
    }
    z <- do.call(
      Lab,
      c(list(id = 1:3), stats::setNames(case[3L], name), list(z = 7:9))
    )
    x <- held("other")
    X <- held(toupper(name))
    for (call in list(
      function(...) r8rename(x, "other", name, ...),
      function(...) r8clean_names(X, ...)
    )) {
      messages <- 0L
      y <- withCallingHandlers(call(), r8_conversion = function(m) {
        messages <<- messages + 1L
        invokeRestart("muffleMessage")
      })
      expect_identical(messages, 1L)
      expect_identical(typeof(y[[name]]), typeof(case[[3L]]))
      expect_identical(y, z)
      expect_identical(unconverted(call(verbosity = 0L)), z)
      expect_identical(r8hash(y), r8hash(z))
      expect_identical(rbind(y, z)[[name]], rep(case[[3L]], 2L))
      file <- tempfile(fileext = ".r8d")
      r8write(y, file, verbosity = 0L)
      expect_identical(r8read(file, verbosity = 0L), z)
      unlink(file)
    }
    # `x` keeps its column, and a dry run signals no message.
    expect_identical(x$other, case[[2L]])
    unconverted(r8dry_run(r8rename(x, "other", name)))
    # R's `NA` alone is the missing value of the declared type.
    none <- unconverted(r8rename(held("other", c(NA, NA, NA)), "other", name))
    expect_identical(none[[name]], rep(case[[3L]][NA_integer_], 3L))
  }
  # Two columns renamed at once have one message.
  x <- Lab(id = 1:3, m = 4:6, n = c(1, 2, 3))
  y <- converted(r8rename(x, c("m", "n"), c("number", "count")))
  expect_identical(y, Lab(id = 1:3, number = c(4, 5, 6), count = 1:3))
  refuses(
    r8rename(Lab(id = 1:3, m = c("a", "z", "a")), "m", "arm"),
    "value_problems"
  )
  refuses(
    r8rename(Lab(id = 1:3, m = c(1.5, 2, 3)), "m", "count"),
    "value_problems"
  )
})

test_that("r8rename() of many columns refuses in the order of its checks", {
  n <- 10000L
  w <- do.call(
    Raven,
    stats::setNames(as.list(seq_len(n)), paste0("c", seq_len(n)))
  )
  from <- paste0("c", 1:9)
  to <- paste0("d", 1:9)
  # Every column keeps its place, and a renamed column its values.
  r <- r8rename(w, from, to)
  expect_identical(names(r), c(to, paste0("c", 10:n)))
  expect_identical(r$d9, 9L)
  expect_identical(r[[n]], n)
  # The number of names comes first, then each name, then the names that
  # two columns take: the first at its second place in the result.
  refuses(r8rename(w, from, c(to[-9], "$x", "y")), "rename_count")
  refuses(r8rename(w, from, c(to[1:6], "z", "z", "$x")), "column_name_invalid")
  last <- paste0("c", n)
  refuses(r8rename(w, from, c(last, to[2:7], "z", "z")), "name_repeated")
  refuses(r8rename(w, from, c(last, to[-1])), "column_exists")
  refuses(r8rename(w, c(from, "zz"), c(to, "y")), "unknown_column")
  # A column that takes a declared name moves to its declared place, without
  # the facts that it held, which the message states.
  P <- patients("col3b")
  e <- r8set(
    P(weight = 60, height = 1.6, a = "x", number = 7L),
    unit = c(number = "n")
  )
  expect_message(
    f <- r8rename(e, "number", "id"),
    "`id`: the unit \"n\" is removed",
    fixed = TRUE,
    class = "r8_info_convert_replaced"
  )
  expect_s3_class(f, "col3b::Patients")
  expect_identical(names(f), c("weight", "height", "id", "a"))
  expect_identical(f$id, 7L)
  expect_identical(r8columns(f)$unit, c("kg", "m", NA, NA))
})

test_that("r8rename() finds each name in any mark of R's strings, by few names and by many", {
  r <- Raven(a = 1:2, "\u00e9" = 3:4, c = 5:6)
  latin1 <- iconv("\u00e9", "UTF-8", "latin1")
  expect_identical(Encoding(latin1), "latin1")
  expect_identical(names(r8rename(r, latin1, "e")), c("a", "e", "c"))
  n <- 10000L
  w <- do.call(
    Raven,
    stats::setNames(as.list(seq_len(n)), c("\u00e9", paste0("c", 2:n)))
  )
  # More names than a scan reads are found through a map of their strings.
  from <- c(latin1, paste0("c", 2:17))
  r <- r8rename(w, from, paste0("d", 1:17))
  expect_identical(names(r)[1:18], c(paste0("d", 1:17), "c18"))
  expect_identical(r$d1, 1L)
  # Every name in order is found at its own position, in reverse by the map.
  v <- do.call(Raven, stats::setNames(as.list(1:20), paste0("v", 1:20)))
  expect_identical(
    names(r8rename(v, names(v), toupper(names(v)))),
    paste0("V", 1:20)
  )
  expect_identical(
    names(r8rename(v, rev(names(v)), paste0("w", 20:1))),
    paste0("w", 1:20)
  )
  # Each fault is the same by few names and by many, at its place.
  at_of <- function(expr, code) {
    e <- tryCatch(expr, error = identity)
    expect_s3_class(e, paste0("r8_error_", code))
    e$received$at
  }
  for (k in c(2L, 17L)) {
    head <- paste0("c", 2:k)
    expect_identical(
      at_of(r8rename(w, c(head, "zz"), paste0("x", 1:k)), "unknown_column"),
      k
    )
    expect_identical(
      at_of(r8rename(w, c(head, "c2"), paste0("x", 1:k)), "index_repeated"),
      k
    )
    expect_identical(
      at_of(
        r8rename(w, c(head, latin1, "\u00e9"), paste0("x", 0:k)),
        "index_repeated"
      ),
      k + 1L
    )
  }
})

test_that("r8select(), r8drop(), and x[j] find each name in any mark of R's strings, and refuse alike by address and by text", {
  n <- 10000L
  w <- do.call(
    Raven,
    stats::setNames(as.list(seq_len(n)), c("\u00e9", paste0("c", 2:n)))
  )
  latin1 <- iconv("\u00e9", "UTF-8", "latin1")
  # ASCII names are found by the addresses of their strings, and a name of
  # another script by its text, in any mark.
  expect_identical(names(r8select(w, c("c3", "c2"))), c("c3", "c2"))
  s <- r8select(w, c("c3", latin1))
  expect_identical(names(s), c("c3", "\u00e9"))
  expect_identical(s[["\u00e9"]], 1L)
  expect_identical(names(r8drop(w, c(paste0("c", 3:n), latin1))), "c2")
  expect_identical(names(w[c("c9", "c2")]), c("c9", "c2"))
  expect_identical(names(w[, c(latin1, "c2")]), c("\u00e9", "c2"))
  # A name that the table lacks is refused in the same words on each path,
  # by few names and by many.
  words <- function(expr) tryCatch(expr, error = conditionMessage)
  calls <- list(
    function(j) r8select(w, j),
    function(j) r8drop(w, j),
    function(j) w[j],
    function(j) w[, j]
  )
  for (k in c(3L, 18L)) {
    by_address <- c(paste0("c", 2:k), "zz")
    by_text <- c(paste0("c", 3:k), "\u00e9", "zz")
    for (f in calls) {
      expect_identical(words(f(by_text)), words(f(by_address)))
    }
  }
  # A column asked for twice, at its second place.
  at_of <- function(expr) {
    e <- tryCatch(expr, error = identity)
    expect_s3_class(e, "r8_error_index_repeated")
    e$received$at
  }
  expect_identical(
    at_of(w[c("c2", "c3", "c2")]),
    at_of(w[c(latin1, "c3", "\u00e9")])
  )
})

test_that("a rename that moves no column shares the list of columns, and a write gives each its own", {
  r <- Raven(a = 1:2, b = 3:4)
  s <- r8rename(r, "a", "x")
  s[["b"]] <- 7:8
  expect_identical(r$b, 3:4)
  r[["a"]] <- 9:10
  expect_identical(s$x, 1:2)
  expect_identical(s$b, 7:8)
  # A renamed column's facts go with it, and no column moves.
  u <- r8set(Raven(a = 1:2, b = 3:4), unit = c(b = "m"))
  v <- r8rename(u, "b", "length")
  v[["a"]] <- 5:6
  expect_identical(u$a, 1:2)
  expect_identical(r8columns(u)$unit, c(NA, "m"))
  expect_identical(r8columns(v)$unit, c(NA, "m"))
  types_changed(u[["b"]] <- 0:1)
  expect_identical(v$length, 3:4)
})

test_that("a rename of every column moves each fact, unit, and rule, and shares `to` where it can", {
  r <- Raven(a = 1:2, b = 3:4, c = 5:6)
  to <- c("x", "y", "z")
  s <- r8rename(r, names(r), to)
  expect_identical(names(s), to)
  expect_identical(s$y, 3:4)
  expect_identical(names(r8rename(r, c("c", "a", "b"), to)), c("y", "z", "x"))
  refuses(r8rename(r, c("c", "a", "b"), c("x", "y", "x")), "name_repeated")
  # A write into `to` copies it, and the result keeps its names.
  to[1] <- "w"
  expect_identical(names(s), c("x", "y", "z"))
  expect_identical(names(r8rename(s, "y", "v")), c("x", "v", "z"))
  expect_identical(to, c("w", "y", "z"))
  # A `to` stored by ALTREP gives the same names; one with names is refused.
  refuses(
    r8rename(r, names(r), c(p = "x", q = "y", s = "z")),
    "value_problems_argument"
  )
  expect_identical(
    names(r8rename(r, names(r), as.character(1:3))),
    c("1", "2", "3")
  )
  # Units, facts, rules, and declared columns are read as in a rename of some.
  u <- r8set(Raven(a = 1:2, b = 3:4), unit = c(b = "m"))
  expect_identical(
    r8columns(r8rename(u, c("a", "b"), c("p", "q")))$unit,
    c(NA, "m")
  )
  P <- patients("col3w")
  p <- P(weight = 60, height = 1.6, number = 7L)
  refuses(r8rename(p, names(p), c("w", "h", "n")), "rename_declared")
  raven <- r8to_raven(p, verbosity = 0L)
  q <- r8rename(raven, names(p), c("w", "h", "n"))
  expect_identical(r8columns(q)$unit, c("kg", "m", NA))
  expect_identical(r8columns(q)$description, c("W", NA, NA))
  some <- r8rename(raven, c("weight", "height"), c("w", "h"))
  expect_identical(q, r8rename(some, "number", "n"))
  # A rule of the table reads each column by its new name.
  ruled <- r8to_raven(Raven(height = c(1, 2), k = 1:2), rules = r8rules(raven))
  moved <- r8rename(ruled, c("height", "k"), c("h", "j"))
  expect_output(print(r8rules(moved)), "h < 3", fixed = TRUE)
  expect_identical(moved, r8rename(r8rename(ruled, "height", "h"), "k", "j"))
})

test_that("a table that becomes a raven keeps what its columns of doubles admit", {
  W <- declare_in("col5", {
    new_table_type(
      "W",
      columns = list(
        a = column(type_double(allow_missing = TRUE)),
        b = column(type_double())
      )
    )
  })
  w <- W(a = c(1, Inf, NaN), b = c(1, 2, 3))
  for (r in list(
    r8select(w, "a", verbosity = 0L),
    r8drop(w, "b", verbosity = 0L),
    r8rename(r8to_raven(w, verbosity = 0L), "a", "z")
  )) {
    expect_s3_class(r, "R8::Raven")
    expect_no_error(r8validate(r))
  }
  expect_identical(r8select(w, "a", verbosity = 0L)$a, c(1, Inf, NaN))
})

test_that("a table type lists the columns that a read takes", {
  columns <- list(
    id = type_integer(),
    arm = column(type_factor(c("a", "b"), ordered = TRUE), sensitive = TRUE),
    site = column(type_factor_open(allow_missing = TRUE), required = FALSE),
    at = type_posixct(zone = "UTC", allow_missing = TRUE),
    seen = type_posixct_open(),
    note = type_character()
  )
  t <- type_table(columns = columns, open = TRUE)
  of <- .table_type(t)
  expect_identical(names(of), c("columns", "types", "facts", "open"))
  k <- of$columns
  expect_s3_class(k, "data.frame", exact = TRUE)
  expect_identical(k$name, c("id", "arm", "site", "at", "seen", "note"))
  expect_identical(
    k$kind,
    c(
      "integer",
      "factor",
      "factor_open",
      "posixct",
      "posixct_open",
      "character"
    )
  )
  expect_identical(k$optional, c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE))
  expect_identical(k$required, c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE))
  none <- character()
  expect_identical(k$levels, list(none, c("a", "b"), none, none, none, none))
  expect_identical(k$ordered, k$name == "arm")
  expect_identical(k$zone, c("", "", "", "UTC", "", ""))
  expect_identical(k$sensitive, k$name == "arm")
  expect_identical(
    of$types$at,
    type_posixct(zone = "UTC", allow_missing = TRUE)
  )
  expect_identical(names(of$types), k$name)
  expect_identical(of$facts, list(arm = list(sensitive = TRUE)))
  expect_true(of$open)
  expect_null(.table_type(type_double()))
  # A declared type gives the same columns as the type_table() of its columns.
  Visits <- declare_in(
    "listed",
    new_table_type("Visits", columns = columns, open = TRUE)
  )
  expect_identical(.table_type(Visits)$columns, k)
})

test_that("a table type states its columns' facts, which .set_facts() gives a table", {
  t <- type_table(
    columns = list(
      dose = column(type_double(), unit = "mg", description = "Dose."),
      n = column(type_integer(), sensitive = TRUE)
    )
  )
  declared <- list(
    dose = list(unit = "mg", description = "Dose."),
    n = list(sensitive = TRUE)
  )
  expect_identical(.table_type(t)$facts, declared)
  r <- .set_facts(Raven(dose = 1.5, n = 1L, s = "a"), declared)
  expect_identical(r8columns(r)$unit, c("mg", NA, NA))
  expect_identical(r8columns(r)$description, c("Dose.", NA, NA))
  expect_identical(.tabular_facts(r), declared)
  expect_identical(r8columns(r)$sensitive, c(FALSE, TRUE, FALSE))
  # A column that `facts` does not name keeps its own.
  u <- .set_facts(
    r8set(Raven(dose = 1.5, n = 1L), unit = c(dose = "g", n = "count")),
    list(dose = list(unit = "mg"))
  )
  expect_identical(r8columns(u)$unit, c("mg", "count"))
  expect_identical(.tabular_facts(data.frame(a = 1)), list())
  # A table without facts gives an empty named list, and each column's facts
  # are in the order unit, description, `of`, `source_name`, and `sensitive`.
  none <- stats::setNames(list(), character())
  expect_identical(.tabular_facts(Raven(a = 1)), none)
  expect_identical(.tabular_facts(Raven()), none)
  x <- r8set(
    Raven(a = 1, b = 2),
    unit = c(b = "m"),
    description = c(b = "B.", a = "A.")
  )
  expect_identical(
    .tabular_facts(x),
    list(a = list(description = "A."), b = list(unit = "m", description = "B."))
  )
  expect_error(
    .set_facts(Raven(a = 1), list(b = list(unit = "m"))),
    class = "r8_error"
  )
})

test_that("a stated unit keeps what a column of doubles admits", {
  w <- r8set(
    Raven(v = c(1, 10)),
    list(g = calc(v * 1e308, type = type_double()))
  )
  a <- r8set(w, unit = c(g = "m", v = "s"))
  expect_no_error(r8validate(a))
  expect_identical(r8columns(a)$unit, c("s", "m"))
  # The facts of a column are in one order, whatever the order of the calls.
  b <- r8set(r8set(w, unit = c(v = "s")), unit = c(g = "m"))
  expect_identical(a, b)
  expect_identical(.tabular_facts(a), .tabular_facts(b))
  expect_no_error(rbind(a, b))
})

test_that("r8to_raven() of a table is the raven that its columns give", {
  V <- declare_in("col6", {
    new_table_type(
      "V",
      columns = list(
        l = column(type_logical()),
        i = column(type_integer(min = 0L), unit = "n"),
        d = column(
          type_double(),
          unit = "kg",
          description = "Mass"
        ),
        s = column(type_character()),
        f = column(type_factor(levels = c("lo", "hi"))),
        t = column(type_date()),
        o = column(type_double(allow_missing = TRUE))
      ),
      open = TRUE
    )
  })
  v <- V(
    l = c(TRUE, FALSE),
    i = c(1L, 2L),
    d = c(Inf, 2),
    s = c("a", "b"),
    f = factor(c("hi", "lo"), levels = c("lo", "hi")),
    t = as.Date(c("2026-01-01", "2026-02-01")),
    o = c(NA, 1),
    e = c(5, 6),
    e.text = c(NA, "x")
  )
  v <- r8set(v, unit = c(e = "m"), of = c(e.text = "e"))
  # A type that a column has changes nothing.
  for (x in list(v, r8to_raven(v))) {
    expect_identical(
      r8to_raven(x, types = list(d = type_double())),
      r8to_raven(x)
    )
  }
})

test_that("r8clean_names() gives identifiers in a style, and shares the columns", {
  cols <- list(c(40, 52), c(21, 30), c(1.7, 1.8), c(1, 2), c(3, 4))
  names(cols) <- c("Age (years)", "% fat", "Gr\u00f6\u00dfe", "if_", "if")
  r <- r8set(do.call(Raven, cols), unit = c(`Age (years)` = "a"))
  s <- r8clean_names(r)
  expect_identical(
    names(s),
    c("age_years", "percent_fat", "groesse", "if_", "if_2")
  )
  expect_identical(s$age_years, r$`Age (years)`)
  expect_identical(r8columns(s)$unit, c("a", NA, NA, NA, NA))
  expect_identical(
    names(r8clean_names(r, style = "camel")),
    c("ageYears", "percentFat", "groesse", "if_", "if_2")
  )
  # A clean table is its own cleaning.
  expect_identical(r8clean_names(s), s)
  refuses(r8clean_names(r, style = "kebab"), "value_problems_argument")
  refuses(r8clean_names(r, keep_names = NA), "value_problems_argument")
  refuses(r8clean_names(r, like = data.frame(a = 1)), "not_r8_table")
  # A declared column keeps its name; the raven of the table cleans it.
  P <- declare_in("col7", {
    new_table_type("P", columns = list(`Weight kg` = column(type_double())))
  })
  refuses(r8clean_names(P(`Weight kg` = 60)), "rename_declared")
  q <- r8clean_names(r8to_raven(P(`Weight kg` = 60), verbosity = 0L))
  expect_s3_class(q, "R8::Raven")
  expect_identical(names(q), "weight_kg")
})

test_that("r8clean_names() keeps the names before a cleaning on request", {
  r <- Raven(`Age (years)` = c(40, 52), sex = c("f", "m"))
  s <- r8clean_names(r, keep_names = TRUE)
  expect_identical(r8columns(s)$source_name, c("Age (years)", NA))
  # A second cleaning, and a rename, keep the first name.
  t <- r8clean_names(r8rename(s, "age_years", "Age"), keep_names = TRUE)
  expect_identical(names(t), c("age", "sex"))
  expect_identical(r8columns(t)$source_name, c("Age (years)", NA))
  # Selections, filters, and sorts keep it; a replaced column drops it.
  expect_identical(
    r8columns(r8select(s, "age_years"))$source_name,
    "Age (years)"
  )
  expect_identical(
    r8columns(r8sort(s, "sex"))$source_name,
    c("Age (years)", NA)
  )
  expect_identical(
    r8columns(types_changed(r8set(s, list(age_years = c(1, 2)))))$source_name,
    c(NA_character_, NA)
  )
  # The keys of a summary keep theirs.
  k <- r8summarize(s, list(n = calc(n())), by = "age_years")
  expect_identical(r8columns(k)$source_name, c("Age (years)", NA))
  # Documents and saved values hold it, outside equality and the hash.
  expect_identical(r8from_json(Raven, r8to_json(s)), s)
  path <- tempfile(fileext = ".rds")
  saveRDS(s, path)
  expect_identical(readRDS(path), s)
  plain <- r8clean_names(r)
  expect_true(r8equal(s, plain))
  expect_identical(r8hash(s), r8hash(plain))
  # Tables bind where their source names agree.
  refuses(rbind(s, plain), "bind_column")
  expect_identical(nrow(rbind(s, s)), 4L)
})

test_that("r8clean_names(like = ) gives a new version the names of the first", {
  v1 <- r8clean_names(
    Raven(`Age (y)` = 40, Sex = "f", `Weight kg` = 60),
    keep_names = TRUE
  )
  v2 <- Raven(Sex = "m", BMI = 24, `Age (y)` = 61, weight = 70)
  w <- r8clean_names(v2, like = v1)
  expect_identical(names(w), c("sex", "bmi", "age_y", "weight"))
  expect_identical(w$age_y, 61)
})

test_that("r8clean_names() states each name that loses characters, and verbosity = 0 silences it", {
  cols <- list(1, 2, 3, 4)
  names(cols) <- c("\u65e5\u672c", "Temp (\u00b0C)", "Age <65", "BMI")
  r <- do.call(Raven, cols)
  m <- expect_message(
    s <- r8clean_names(r),
    class = "r8_info_names_cleaned"
  )
  expect_s3_class(m, "r8_conversion")
  expect_identical(names(s), c("x_1", "temp_c", "age_65", "bmi"))
  expect_match(conditionMessage(m), "3 names lose characters", fixed = TRUE)
  expect_match(conditionMessage(m), "is `x_1`", fixed = TRUE)
  expect_match(conditionMessage(m), "keep_names = TRUE", fixed = TRUE)
  expect_no_message(s0 <- r8clean_names(r, verbosity = 0L))
  expect_identical(s0, s)
  # The dry run shows each name before and after, and signals no message.
  expect_no_message(p <- r8dry_run(r8clean_names(r)))
  expect_identical(p$columns$to[1L], "x_1")
  # A cleaning that loses nothing states nothing.
  plain <- list(1, 2)
  names(plain) <- c("Gr\u00f6\u00dfe", "Age (y)")
  expect_no_message(r8clean_names(do.call(Raven, plain)))
})

test_that("r8clean_names() keeps the names and runs dry at 10^4 columns, each column by its position", {
  n <- 10000L
  given <- paste0("Value c", seq_len(n), " (mg)")
  given[2L] <- "value_c2_mg"
  d <- as.data.frame(matrix(0, 2L, n))
  names(d) <- given
  x <- r8to_raven(d, verbosity = 0L)
  clean <- paste0("value_c", seq_len(n), "_mg")
  y <- r8clean_names(x, keep_names = TRUE, verbosity = 0L)
  expect_identical(names(y), clean)
  expect_identical(r8columns(y)$source_name, replace(given, 2L, NA))
  changes <- r8dry_run(r8clean_names(x, verbosity = 0L))$columns
  expect_identical(changes$column, given)
  expect_identical(changes$to, clean)
  expect_identical(changes$change, replace(rep("renamed", n), 2L, "kept"))
  renames <- r8dry_run(r8rename(x, rev(given), rev(clean)))$columns
  expect_identical(renames$column, given)
  expect_identical(renames$to, clean)
})

test_that("the dry runs of r8rename(), r8clean_names(), and r8filter() state each column's type, a run of one type included", {
  x <- Raven(A = 1L, B = 2, C = 3, D = "x", E = 4, F = TRUE)
  types <- r8columns(x)$type
  expect_identical(r8dry_run(r8rename(x, "A", "a"))$columns$type, types)
  expect_identical(
    r8dry_run(r8clean_names(x, verbosity = 0L))$columns$type,
    types
  )
  expect_identical(r8dry_run(r8filter(x, rule(B > 0)))$columns$type, types)
})

test_that("r8clean_names() writes Greek, Cyrillic, and Hangul names in ASCII, and ascii = FALSE keeps their letters", {
  cols <- list(1, 2, 3, 4, 5, 6)
  names(cols) <- c(
    "\u0397\u03bb\u03b9\u03ba\u03af\u03b1",
    "\u0395\u03c5\u03ac\u03b3\u03b3\u03b5\u03bb\u03bf\u03c2",
    "\u0412\u043e\u0437\u0440\u0430\u0441\u0442",
    "\ud608\uc555",
    "Dose (\u00b5g)",
    "TNF-\u03b1"
  )
  r <- do.call(Raven, cols)
  expect_no_message(s <- r8clean_names(r))
  expect_identical(
    names(s),
    c("ilikia", "evangelos", "vozrast", "hyeorap", "dose_ug", "tnf_alpha")
  )
  k <- r8clean_names(r, ascii = FALSE)
  expect_identical(
    names(k),
    c(
      "\u03b7\u03bb\u03b9\u03ba\u03af\u03b1",
      "\u03b5\u03c5\u03ac\u03b3\u03b3\u03b5\u03bb\u03bf\u03c2",
      "\u0432\u043e\u0437\u0440\u0430\u0441\u0442",
      "\ud608\uc555",
      "dose_\u03bcg",
      "tnf_\u03b1"
    )
  )
  # A clean table is its own cleaning without ascii too.
  expect_identical(r8clean_names(k, ascii = FALSE), k)
  refuses(r8clean_names(r, ascii = NA), "value_problems_argument")
  # A name of letters without a table suggests ascii = FALSE, which keeps them.
  h <- list(1)
  names(h) <- "\u65e5\u672c"
  m <- expect_message(
    r8clean_names(do.call(Raven, h)),
    class = "r8_info_names_cleaned"
  )
  expect_match(conditionMessage(m), "ascii = FALSE", fixed = TRUE)
  expect_identical(
    names(r8clean_names(do.call(Raven, h), ascii = FALSE)),
    "\u65e5\u672c"
  )
})

test_that("r8clean_names(like = ) takes a name by the clean name where the match is unambiguous", {
  a <- r8clean_names(Raven(`Age (Years)` = 40, sbp = 120), keep_names = TRUE)
  b <- Raven(`AGE (years)` = 61, SBP = 130)
  # Without like, and with it, the clean names agree; the call states the
  # header that differs.
  expect_identical(
    names(r8clean_names(b, verbosity = 0L)),
    c("age_years", "sbp")
  )
  m <- expect_message(
    w <- r8clean_names(b, like = a),
    class = "r8_info_names_cleaned"
  )
  expect_identical(names(w), c("age_years", "sbp"))
  expect_match(
    conditionMessage(m),
    "\"AGE (years)\" takes `age_years`, whose header in `like` is \"Age (Years)\"",
    fixed = TRUE
  )
  # Two columns of one clean name against sex and sex_2 without headers.
  l <- Raven(sex = "f", sex_2 = "m")
  m <- expect_message(
    w <- r8clean_names(Raven(SEX = "m", Sex = "f"), like = l),
    class = "r8_info_names_cleaned"
  )
  expect_identical(names(w), c("sex_3", "sex_4"))
  expect_match(
    conditionMessage(m),
    "records no headers to tell them apart",
    fixed = TRUE
  )
  expect_match(conditionMessage(m), "r8rename()", fixed = TRUE)
  # A numbered name taken by its header leaves its base to the clean name.
  l2 <- r8clean_names(
    Raven(sex = "f", SEX = "m"),
    keep_names = TRUE,
    verbosity = 0L
  )
  expect_identical(r8columns(l2)$source_name, c(NA, "SEX"))
  expect_no_message(w <- r8clean_names(Raven(SEX = "m", Sex = "f"), like = l2))
  expect_identical(names(w), c("sex_2", "sex"))
})

test_that("r8sort() orders the rows, missing cells last, after NaN", {
  x <- r8to_raven(
    data.frame(
      row = 1:6,
      d = c(2, NA, -1, NaN, 0, -0),
      i = c(3L, NA, -5L, 3L, 0L, 1L),
      s = c("b", "a", NA, "B", "é", "a"),
      f = factor(c("lo", "hi", NA, "lo", "mid", "hi"), c("lo", "mid", "hi")),
      l = c(TRUE, FALSE, NA, TRUE, FALSE, TRUE),
      t = as.Date("2020-01-01") + c(5, 1, NA, 0, 2, 2)
    )
  )
  by <- function(...) r8sort(x, ...)$row
  # NaN is after the numbers and before the missing cells in both directions.
  expect_identical(by("d"), c(3L, 5L, 6L, 1L, 4L, 2L))
  expect_identical(by("d", descending = "d"), c(1L, 5L, 6L, 3L, 4L, 2L))
  expect_identical(by("i"), c(3L, 5L, 6L, 1L, 4L, 2L))
  expect_identical(by("i", descending = "i"), c(1L, 4L, 6L, 5L, 3L, 2L))
  expect_identical(by("s"), c(4L, 2L, 6L, 1L, 5L, 3L))
  expect_identical(by("s", descending = "s"), c(5L, 1L, 2L, 6L, 4L, 3L))
  expect_identical(by("f"), c(1L, 4L, 5L, 2L, 6L, 3L))
  expect_identical(by("l"), c(2L, 5L, 1L, 4L, 6L, 3L))
  expect_identical(by("t"), c(4L, 2L, 5L, 6L, 1L, 3L))
  expect_identical(by(c("l", "i"), descending = "i"), c(5L, 2L, 1L, 4L, 6L, 3L))
  expect_identical(by(character()), 1:6)
  expect_identical(nrow(r8sort(x[integer(), ], "d")), 0L)
  # One text in two encodings has one place.
  e <- Raven(
    row = 1:3,
    s = c("é", iconv("é", "UTF-8", "latin1"), "é")
  )
  expect_identical(r8sort(e, "s")$row, 1:3)
  refuses(r8sort(x, "z"), "unknown_column")
  refuses(r8sort(x, "d", descending = "i"), "descending_not_in_by")
  e <- tryCatch(r8sort(x, "d", descending = c("d", "i")), error = identity)
  expect_identical(e$received$at, 2L)
  refuses(
    r8sort(x, TRUE),
    "value_problems_argument"
  )
  refuses(r8sort(x, 2L), "value_problems_argument")
})

test_that("r8deduplicate() keeps the first row of each combination of values", {
  x <- Raven(
    row = 1:5,
    id = c("a", NA, "a", NA, "b"),
    crp = c(0, NaN, -0, NA, NA),
    t = as.POSIXct("2026-01-02", tz = "UTC") + c(0, 1, 0, 1, 1)
  )
  kept <- function(...) r8deduplicate(x, ...)$row
  expect_identical(kept(), 1:5)
  expect_identical(kept(by = "id"), c(1L, 2L, 5L))
  # NaN is one value, apart from the missing cells.
  expect_identical(kept(by = "crp"), c(1L, 2L, 4L))
  expect_identical(kept(by = c("id", "t")), c(1L, 2L, 5L))
  expect_identical(kept(by = c("t", "crp")), c(1L, 2L, 4L))
  expect_identical(r8deduplicate(x), x)
  expect_identical(nrow(r8deduplicate(x[integer(), ], by = "id")), 0L)
  # One text in two encodings is one value.
  e <- Raven(s = c("\u00e9", iconv("\u00e9", "UTF-8", "latin1"), "e"))
  expect_identical(nrow(r8deduplicate(e)), 2L)
  # A type of its own stays.
  Visit <- new_table_type("Visit", columns = list(id = type_character()))
  v <- Visit(id = c("a", "a", "b"))
  expect_identical(r8deduplicate(v), Visit(id = c("a", "b")))
  refuses(r8deduplicate(x, by = "z"), "unknown_column")
  refuses(r8deduplicate(x, by = character()), "compared_columns")
  refuses(r8deduplicate(x, "id"), "call_arguments_unmatched")
  with_opts(
    list(r8.memory_limit = 8),
    refuses(r8deduplicate(x, by = "id"), "table_memory")
  )
})

test_that("r8pairwise_cor() gives R's correlation of each pair of columns", {
  set.seed(1)
  d <- data.frame(a = rnorm(50), b = 50:1, c = round(rnorm(50), 1), s = "a")
  d$c[c(3, 9)] <- NA
  x <- r8to_raven(d)
  names <- c("a", "b", "c")
  for (coefficient in c("pearson", "spearman")) {
    made <- r8pairwise_cor(
      x,
      names,
      coefficient = coefficient,
      skip_missing = TRUE
    )
    expect_identical(made$column_x, c("a", "a", "b"))
    expect_identical(made$column_y, c("b", "c", "c"))
    expect_identical(made$n_used, c(50L, 48L, 48L))
    expected <- mapply(
      function(i, j) {
        cor(d[[i]], d[[j]], use = "complete.obs", method = coefficient)
      },
      made$column_x,
      made$column_y,
      USE.NAMES = FALSE
    )
    expect_equal(made$correlation, expected)
  }
  every <- r8pairwise_cor(x, names)
  expect_identical(is.na(every$correlation), c(FALSE, TRUE, TRUE))
  expect_identical(every$n_used, c(50L, 50L, 50L))
  expect_identical(r8pairwise_cor(x, names, n_threads = 1L), every)
  equal <- r8to_raven(data.frame(x = c(1, 1), y = c(2, 3)))
  m <- expect_message(
    made <- r8pairwise_cor(equal, c("x", "y")),
    class = "r8_info_calculation_nan"
  )
  expect_match(conditionMessage(m), "`correlation` is NaN", fixed = TRUE)
  expect_true(is.nan(made$correlation))
  marked <- r8set(x, sensitive = c(a = TRUE))
  expect_identical(
    r8columns(r8pairwise_cor(marked, names))$sensitive,
    c(FALSE, FALSE, TRUE, TRUE)
  )
  refuses(r8pairwise_cor(x, c("a", "s")), "correlation_column_type")
  refuses(r8pairwise_cor(x, character()), "correlation_columns")
  refuses(r8pairwise_cor(x, "a"), "correlation_columns")
  refuses(r8pairwise_cor(x, c("a", "z")), "unknown_column")
  expect_error(
    r8pairwise_cor(x, names, method = "spearman"),
    'write `coefficient = "spearman"`',
    fixed = TRUE
  )
  expect_error(
    r8pairwise_cor(x, names, use = "complete.obs"),
    "write `skip_missing = TRUE`",
    fixed = TRUE
  )
  expect_error(
    r8pairwise_cor(x, names, use = "everything"),
    "leave `use` out",
    fixed = TRUE
  )
  refuses(
    r8pairwise_cor(x, names, coefficient = "kendall"),
    "value_problems_argument"
  )
})

# The order of R's `order()`, with `NaN` before `NA` in both directions: each key follows
# one of its numbers, its `NaN`, and its `NA`.
r_order <- function(keys, decreasing) {
  kinds <- lapply(keys, function(v) {
    is.na(v) + (is.na(v) & !(is.double(v) & is.nan(v)))
  })
  each <- c(rbind(kinds, lapply(keys, function(v) replace(v, is.na(v), NA))))
  down <- c(rbind(FALSE, rep_len(decreasing, length(keys))))
  do.call(
    order,
    c(each, list(decreasing = down, na.last = TRUE, method = "radix"))
  )
}

test_that("r8sort() gives R's order, NaN before NA, with ties in the order they are in", {
  set.seed(1)
  n <- 5000L
  d <- data.frame(
    row = seq_len(n),
    a = sample(c(NA, NaN, Inf, -Inf, round(rnorm(50), 2)), n, TRUE),
    b = sample(c(NA, -3:3), n, TRUE),
    s = sample(c(NA, "x", "yy", "Z", "zz"), n, TRUE)
  )
  r <- r8to_raven(d)
  same <- function(by, descending = NULL) {
    o <- r_order(lapply(by, function(k) d[[k]]), by %in% descending)
    expect_identical(r8sort(r, by, descending = descending)$row, o)
  }
  same("a")
  same("a", "a")
  same("b", "b")
  same("s")
  same(c("s", "a"))
  same(c("b", "s", "a"), c("s", "a"))
  # A compact sequence.
  expect_identical(r8sort(Raven(i = 5:1), "i")$i, 1:5)
})

test_that("long columns are in R's order, NaN before NA", {
  set.seed(2)
  n <- 2e5
  d <- data.frame(
    row = seq_len(n),
    # Keys that differ in many bits, few values, one value, and nearly in order.
    a = rnorm(n) * 10^sample(-300:300, n, TRUE),
    b = sample(c(NA, NaN, Inf, -Inf, 0, 1e-300, rnorm(20)), n, TRUE),
    c = rep(1.5, n),
    d = cumsum(runif(n)) + c(runif(n - 1), -1e9),
    id = sprintf("id-%07d", sample.int(n)),
    s = sample(c(NA, "", "a", "ab", "\u00e9", strrep("x", 30)), n, TRUE)
  )
  r <- r8to_raven(d)
  same <- function(by, descending = NULL) {
    o <- r_order(unname(as.list(d[by])), by %in% descending)
    expect_identical(r8sort(r, by, descending = descending)$row, o)
  }
  same("a")
  same("a", "a")
  same("b")
  same(c("b", "a"), "b")
  same("c")
  same("d")
  same("id")
  same("s", "s")
  same(c("s", "a"))
  skip_on_cran()
  # Two threads.
  n <- 6e5
  x <- c(runif(n - 2), NaN, NA)
  expect_identical(
    r8sort(
      r8to_raven(data.frame(x = x, row = seq_len(n))),
      "x"
    )$row,
    c(order(x[seq_len(n - 2L)]), as.integer(n) - 1L, as.integer(n))
  )
})

test_that("r8sort() reads ALTREP columns and date-times across blocks of cells", {
  n <- 10000L
  # A compact sequence and the texts that R writes of it as they are read.
  x <- r8to_raven(data.frame(id = seq_len(n), label = as.character(seq_len(n))))
  expect_identical(r8sort(x, "id", descending = "id")$id, rev(seq_len(n)))
  texts <- sort(as.character(seq_len(n)), method = "radix")
  expect_identical(r8sort(x, "label")$label, texts)
  expect_identical(r8sort(x, "label", descending = "label")$label, rev(texts))
  set.seed(3)
  at <- as.POSIXct("2020-01-01", tz = "UTC") +
    c(sample.int(1e6L, n - 1L, TRUE), NA)
  d <- r8to_raven(data.frame(row = seq_len(n), at = at))
  expect_identical(r8sort(d, "at")$row, order(at, method = "radix"))
  expect_identical(
    r8sort(d, "at", descending = "at")$row,
    order(at, decreasing = TRUE, method = "radix")
  )
})

test_that("r8sort() finds a key in the name of each mark of R's strings", {
  # The second name of a saved raven written again as a string of another mark:
  # the flags of a string are 9 and the mark's bit shifted by 12 (UTF-8 8,
  # Latin-1 4, bytes 2, native none), and its bytes above 126 are octal.
  x <- r8to_raven(data.frame(a = c(3L, 1L, 2L), bq = c(2, 9, 1)))
  text <- rawToChar(serialize(x, NULL, ascii = TRUE))
  saved <- function(mark, bytes) {
    flags <- 9L +
      c(utf8 = 8L, latin1 = 4L, bytes = 2L, native = 0L)[[mark]] * 4096L
    octal <- vapply(
      as.integer(bytes),
      function(b) {
        if (b > 126L) sprintf("\\%03o", b) else rawToChar(as.raw(b))
      },
      ""
    )
    string <- sprintf(
      "%d\n%d\n%s\n",
      flags,
      length(bytes),
      paste(octal, collapse = "")
    )
    edited <- sub("262153\n2\nbq\n", string, text, fixed = TRUE)
    expect_false(identical(edited, text))
    unserialize(charToRaw(edited))
  }
  utf8 <- function(s) charToRaw(enc2utf8(s))
  # The text of each name, read as R reads it, is the key in every mark that
  # holds the key's text, and a key above U+00FF has no Latin-1 form.
  for (key in c("caf\u00e9", "\u0151z")) {
    for (mark in c("utf8", "native", "bytes")) {
      y <- saved(mark, utf8(key))
      expect_identical(r8sort(y, key)$a, c(2L, 3L, 1L), info = paste(key, mark))
      refuses(r8sort(y, "cafe"), "unknown_column")
    }
  }
  y <- saved("latin1", charToRaw(iconv("caf\u00e9", "UTF-8", "latin1")))
  expect_identical(Encoding(names(y)[[2L]]), "latin1")
  expect_identical(r8sort(y, "caf\u00e9")$a, c(2L, 3L, 1L))
  expect_identical(
    r8sort(y, iconv("caf\u00e9", "UTF-8", "latin1"))$a,
    c(2L, 3L, 1L)
  )
  # A name whose bytes are no UTF-8 text, written in place, matches no key in
  # any mark: the text that R8 reads of such a name is refused.
  skip_if_not_installed("data.table")
  write_name <- function(x, name) {
    .Call(
      getNativeSymbolInfo("Csetcharvec", "data_table"),
      attr(x, "names", exact = TRUE),
      2L,
      name
    )
    x
  }
  for (mark in c("bytes", "unknown")) {
    name <- rawToChar(charToRaw(iconv("caf\u00e9", "UTF-8", "latin1")))
    Encoding(name) <- mark
    y <- write_name(
      r8to_raven(data.frame(a = c(3L, 1L, 2L), bq = c(2, 9, 1))),
      name
    )
    refuses(r8sort(y, "caf\u00e9"), "unknown_column")
    expect_identical(r8sort(y, "a")$a, 1:3)
  }
})

test_that("r8sort() finds its keys among all the columns of a table by name", {
  # A key of another script, last among many columns, given in UTF-8 or in
  # latin1.
  wide <- as.data.frame(matrix(0L, 3L, 400L))
  wide[[400L]] <- c(3L, 1L, 2L)
  names(wide)[400L] <- "caf\u00e9"
  w <- r8to_raven(wide)
  expect_identical(r8sort(w, "caf\u00e9")[[400L]], 1:3)
  latin1 <- iconv("caf\u00e9", "UTF-8", "latin1")
  expect_identical(Encoding(latin1), "latin1")
  expect_identical(r8sort(w, c("V1", latin1))[[400L]], 1:3)
  refuses(r8sort(w, "cafe"), "unknown_column")
  # An extra column of an open table, and a declared column that the value
  # lacks.
  P <- patients("col5")
  p <- P(
    weight = c(60, 61, 59),
    height = c(1.6, 1.7, 1.5),
    site = c("b", "c", "a")
  )
  expect_identical(r8sort(p, "site")$weight, c(59, 60, 61))
  expect_identical(r8sort(p, c("height", "site"))$site, c("a", "b", "c"))
  refuses(r8sort(p, "id"), "unknown_column")
  # A file edited so that its second column bears the name of the first holds
  # two columns of one name: the key is refused, as the key of a join is.
  x <- r8to_raven(data.frame(a = c(3L, 1L, 2L), bq = c(2, 9, 1)))
  text <- rawToChar(serialize(x, NULL, ascii = TRUE))
  edited <- sub("262153\n2\nbq\n", "262153\n1\na\n", text, fixed = TRUE)
  expect_false(identical(edited, text))
  twice <- unserialize(charToRaw(edited))
  expect_identical(names(twice), c("a", "a"))
  refuses(r8sort(twice, "a"), "index_ambiguous")
  refuses(r8join(twice, x, by = "a"), "join_key_unread")
  # The column that the name asks for is refused by each function that takes
  # it, and the columns are read by their positions.
  refuses(r8select(twice, "a"), "index_ambiguous")
  refuses(r8drop(twice, "a"), "index_ambiguous")
  refuses(r8rename(twice, "a", "b"), "index_ambiguous")
  refuses(twice[, "a"], "index_ambiguous")
  expect_identical(twice[, 2][[1L]], c(2, 9, 1))
  # The call that the error suggests gives each column a name of its own.
  expect_identical(names(r8clean_names(twice)), c("a", "a_2"))
})

test_that("the names of a table are refused with the call that renames its columns", {
  # The error that `code` raises, on `x`; the call that its message suggests.
  message_of <- function(code) {
    e <- expect_error(code, class = "r8_error_attr_set_of_value")
    conditionMessage(e)
  }
  has <- function(text, part) expect_match(text, part, fixed = TRUE)
  x <- r8to_raven(data.frame(a = 1, b = 2))
  one <- "r8rename(x, from = \"b\", to = \"c\")"
  text <- message_of(names(x) <- c("a", "c"))
  has(text, "must be renamed with `r8rename()`, not with `names(x) <-`.")
  has(text, one)
  expect_identical(names(eval(str2lang(one))), c("a", "c"))
  has(message_of(names(x)[2] <- "c"), one)
  text <- message_of(colnames(x) <- c("a", "c"))
  has(text, "not with `colnames(x) <-`.")
  has(text, one)
  has(message_of(dimnames(x) <- list(NULL, c("a", "c"))), "`dimnames(x) <-`.")
  has(message_of(rownames(x) <- "r1"), "`x` must have no row names.")
  # Two names change places in one call.
  swap <- "r8rename(x, from = c(\"a\", \"b\"), to = c(\"b\", \"a\"))"
  has(message_of(names(x) <- c("b", "a")), swap)
  expect_identical(names(eval(str2lang(swap))), c("b", "a"))
  # Names that are missing, equal, or absent give no call.
  expect_no_match(message_of(names(x) <- c("a", NA)), "Suggestion")
  expect_no_match(message_of(names(x) <- names(x)), "Suggestion")
  expect_no_match(message_of(names(x) <- NULL), "Suggestion")
  # More than five new names are read from `value`.
  x <- r8to_raven(as.data.frame(matrix(0, 1, 6)))
  value <- letters[1:6]
  every <- "r8rename(x, from = names(x), to = value)"
  has(message_of(names(x) <- value), every)
  expect_identical(names(eval(str2lang(every))), value)
})

test_that("a declared column keeps its name, which the error says at once", {
  Labs <- declare_in(
    "setnames",
    new_table_type(
      "Labs",
      columns = list(a = type_double()),
      open = TRUE
    )
  )
  x <- Labs(a = 1, z = 2)
  e <- expect_error(
    names(x) <- c("b", "z"),
    class = "r8_error_attr_set_of_value"
  )
  expect_match(
    conditionMessage(e),
    "The column `a` of `x` must keep its name, which the type `setnames::Labs` declares.",
    fixed = TRUE
  )
  e <- expect_error(
    names(x) <- c("a", "y"),
    class = "r8_error_attr_set_of_value"
  )
  expect_match(conditionMessage(e), "from = \"z\", to = \"y\"", fixed = TRUE)
})
