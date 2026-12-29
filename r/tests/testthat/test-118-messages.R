# test-118-messages.R
# ::R8::
# 2026- EDG rtemis.org

# The messages of a value that does not satisfy its type: the subject in R syntax, the requirement, the value
# found, the nearest name, hints for R objects, and the header.

test_that("a constraint names the field in R, the requirement, and the value found", {
  declare_in("msgform", {
    K <- new_enum(
      "K",
      variants = list(
        Linear = variant(),
        Rbf = variant(fields = list(gamma = type_double()))
      )
    )
    P <- new_struct(
      "P",
      fields = list(
        x = type_double(max = 0),
        s = type_character(values = c("linear", "rbf")),
        w = type_vec(type_double(min = 0)),
        m = type_btree_map(type_integer(min = 0L)),
        k = K
      )
    )
    e <- tryCatch(
      P(
        x = 4,
        s = "rbff",
        w = c(1, -2),
        m = list(a = 1L, b = -1L),
        k = K@Linear
      ),
      error = identity
    )
    m <- conditionMessage(e)
    expect_match(
      m,
      "`msgform::P` has 4 invalid values. [value_problems]\n",
      fixed = TRUE
    )
    expect_match(
      m,
      "`x` [above_max]\n    Expected: a number at most 0\n    Received: 4",
      fixed = TRUE
    )
    expect_match(
      m,
      "`s` [not_in_values]\n    Expected: one of \"linear\" or \"rbf\"\n    Received: \"rbff\"",
      fixed = TRUE
    )
    expect_match(
      m,
      "Suggestion: replace \"rbff\" with \"rbf\", the nearest allowed value of `s`",
      fixed = TRUE
    )
    expect_match(
      m,
      "`w`: 1 value at `w[2]` [below_min]\n    Expected: a number at least 0\n    Received: -2",
      fixed = TRUE
    )
    expect_match(
      m,
      "`m`: 1 value at `m[[\"b\"]]` [below_min]\n    Expected: an integer at least 0\n    Received: -1",
      fixed = TRUE
    )
    p <- e$problems
    expect_identical(p$where, c("x", "s", "w[2]", "m[[\"b\"]]"))
    expect_identical(p$path, c("/x", "/s", "/w/1", "/m/b"))
    expect_identical(p$suggestion, c(NA, "rbf", NA, NA))
    json <- r8to_json(P(
      x = 0,
      s = "rbf",
      w = 1,
      m = c(a = 1L),
      k = K@Rbf(gamma = 1)
    ))
    bad <- sub('"type":"Rbf"', '"type":"Rbff"', json, fixed = TRUE)
    e <- tryCatch(r8from_json(P, bad), error = identity)
    expect_match(
      conditionMessage(e),
      "`k` [unknown_variant]\n    Expected: a variant of `msgform::K`: \"Linear\" or \"Rbf\"\n    Received: \"Rbff\"\n  Suggestion: replace \"Rbff\" with \"Rbf\", the nearest allowed value of `k`",
      fixed = TRUE
    )
  })
})

test_that("an unknown field names the nearest field, or lists the fields", {
  declare_in("msgunknown", {
    P <- new_struct(
      "P",
      fields = list(values = type_vec(type_double()), lo = type_double())
    )
    json <- r8to_json(P(values = 1, lo = 1))
    e <- tryCatch(
      r8from_json(P, sub('"values"', '"valeus"', json, fixed = TRUE)),
      error = identity
    )
    expect_match(
      conditionMessage(e),
      "`valeus` [unknown_field]\n    Expected: a field of `msgunknown::P`: `values`, `lo`\n    Received: `valeus`",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(e),
      "Suggestion: rename `valeus` to `values`",
      fixed = TRUE
    )
    e <- tryCatch(
      r8from_json(P, sub('"lo":1', '"lo":1,"zz":2', json, fixed = TRUE)),
      error = identity
    )
    expect_match(
      conditionMessage(e),
      "`zz` [unknown_field]\n    Expected: a field of `msgunknown::P`: `values`, `lo`\n    Received: `zz`",
      fixed = TRUE
    )
  })
})

test_that("a sensitive field's value is withheld from constraint messages", {
  declare_in("msgsensitive", {
    P <- new_struct(
      "P",
      fields = list(
        token = field(type_character(pattern = "^[a-z]+$"), sensitive = TRUE),
        dose = field(type_double(max = 10), sensitive = TRUE)
      )
    )
    e <- tryCatch(P(token = "SECRET-123", dose = 99), error = identity)
    m <- conditionMessage(e)
    expect_false(grepl("SECRET", m, fixed = TRUE))
    expect_false(grepl("99", m, fixed = TRUE))
    expect_match(
      m,
      "`token` [pattern_mismatch]\n    Expected: a string that matches \"^[a-z]+$\"\n    Received: <sensitive>",
      fixed = TRUE
    )
    expect_match(
      m,
      "`dose` [above_max]\n    Expected: a number at most 10\n    Received: <sensitive>",
      fixed = TRUE
    )
  })
})

test_that("a sensitive field's or column's value is withheld on every path", {
  t <- declare_in("msgsensitive2", {
    list(
      P = new_struct(
        "P",
        fields = list(
          token = field(type_character(pattern = "^[a-z]+$"), sensitive = TRUE)
        )
      ),
      Tb = new_table_type(
        "Tb",
        columns = list(
          key = column(type_character(pattern = "^k-"), sensitive = TRUE)
        )
      ),
      Other = new_table_type(
        "Other",
        columns = list(key = column(type_character(pattern = "^x-")))
      )
    )
  })
  P <- t$P
  Tb <- t$Tb
  # The message of each refusal, which names the problem and withholds the
  # value given.
  withheld <- function(expr) {
    e <- tryCatch(expr, error = identity)
    m <- conditionMessage(e)
    expect_false(grepl("SECRET", m, fixed = TRUE))
    expect_match(m, "  Received: <sensitive>", fixed = TRUE)
  }
  p <- P(token = "abc")
  withheld({
    p$token <- "SECRET-1"
    p
  })
  withheld({
    p[["token"]] <- "SECRET-2"
    p
  })
  withheld({
    p["token"] <- list("SECRET-3")
    p
  })
  withheld(r8conform(list(token = "SECRET-4"), P))
  tb <- Tb(key = c("k-1", "k-2"))
  withheld(Tb(key = c("k-1", "SECRET-5")))
  withheld({
    tb$key <- c("k-1", "SECRET-6")
    tb
  })
  withheld(r8set(tb, list(key = c("k-1", "SECRET-7"))))
  withheld(r8convert(data.frame(key = c("k-1", "SECRET-8")), Tb))
  # A report of rules alone withholds the cells and what a rule computes of them.
  short <- list(rule(nchar(key) < 2))
  found <- r8check(tb, rules = short)$problems$found
  expect_identical(
    found,
    rep("key = <sensitive>, nchar(key) = <sensitive>", 2L)
  )
  found <- r8check(data.frame(key = "k-1"), rules = short)$problems$found
  expect_identical(found, "key = \"k-1\", nchar(key) = 3")
  # Against another type, the marks of the value's own type hold.
  found <- r8check(tb, type = t$Other)$problems
  expect_identical(found$found, rep("key = <sensitive>", 2L))
  expect_no_match(found$message, "k-", fixed = TRUE)
  # A value of another declaration withholds every column.
  declare_in(
    "msgsensitive2",
    new_table_type("Tb", columns = list(key = column(type_character())))
  )
  found <- r8check(tb, rules = short)$problems$found
  expect_identical(
    found,
    rep("key = <sensitive>, nchar(key) = <sensitive>", 2L)
  )
})

test_that("a table's sensitive column is withheld in a join, a pivot, a group, and a summary", {
  Labs <- declare_in(
    "tablesensitive",
    new_table_type(
      "Labs",
      columns = list(
        mrn = column(type_character(), sensitive = TRUE),
        test = type_character(),
        value = type_double()
      )
    )
  )
  x <- Labs(mrn = c("k-1", "k-1"), test = c("a", "a"), value = c(1, 2))
  y <- Raven(mrn = c("k-1", "k-1"), z = 1:2)
  refusals <- list(
    # The key of either table, whose cells are equal.
    join_relationship = \() {
      r8join(x, y, by = "mrn", relationship = "many_to_one")
    },
    join_relationship = \() {
      r8join(y, x, by = "mrn", relationship = "many_to_one")
    },
    pivot_cells_repeated = \() {
      r8pivot(x, "test", values_from = "value", by = "mrn")
    },
    expression_no_value = \() {
      r8summarize(x, list(r = calc(as_integer(sum(value) / 7))), by = "mrn")
    }
  )
  for (i in seq_along(refusals)) {
    e <- tryCatch(refusals[[i]](), error = identity)
    m <- conditionMessage(e)
    expect_match(m, names(refusals)[[i]], fixed = TRUE)
    expect_match(m, "<sensitive>", fixed = TRUE)
    expect_no_match(m, "k-1", fixed = TRUE)
  }
  # A summary keeps the heading, and the other columns as for a data frame.
  s <- summary(x)
  shown <- r8set(r8to_raven(x), sensitive = c(mrn = FALSE))
  plain <- summary(r8to_data_frame(shown))
  expect_identical(trimws(colnames(s)), trimws(colnames(plain)))
  expect_identical(unname(s[, 1L]), c("<sensitive>", rep(NA, nrow(s) - 1L)))
  expect_identical(s[, 3L], plain[, 3L])
  none <- r8filter(x, rule(value > 9))
  expect_match(summary(none)[1L, 1L], "<sensitive>", fixed = TRUE)
})

test_that("options(r8.show_values = FALSE) hides the cells in the refusal of a table", {
  x <- Raven(k = c("zq1", "zq1"), g = c("zq2", "zq2"), v = c(1, 2))
  # A suggestion repeats the caller's code, which holds no cell here.
  same <- Raven(k = c("zq1", "zq1"), w = c(1, 2))
  other <- Raven(k = c("zq2", "zq2"), w = c(1, 2))
  spans <- Raven(k = "zq1", from = 7341, to = 7340)
  f <- function(..., ordered = TRUE) {
    r8to_raven(data.frame(f = factor(c(...), c(...), ordered = ordered)))
  }
  two <- r8to_raven(data.frame(
    a = factor("zq1", ordered = TRUE),
    b = factor("zq2", ordered = TRUE)
  ))
  levels <- c("zq1", "zq2")
  own <- r8to_raven(data.frame(a = factor(levels)))
  refusals <- list(
    join_relationship = \() {
      r8join(x, same, by = "k", relationship = "one_to_one")
    },
    join_must_match = \() r8join(x, other, by = "k", must_match = "x"),
    join_outer_levels = \() r8join(f("zq1"), f("zq2"), by = "f", how = "full"),
    join_endpoints_inverted = \() {
      r8join_overlap(
        Raven(k = "zq1", at = 7341),
        spans,
        "[]",
        by = "k",
        point = "at",
        endpoints_y = c("from", "to")
      )
    },
    pivot_cells_repeated = \() r8pivot(x, "k", values_from = "v", by = "g"),
    pivot_name = \() {
      r8pivot(r8set(x, list(zq1 = 1:2)), "k", values_from = "v", by = "zq1")
    },
    unpivot_levels = \() r8unpivot(two, c("a", "b")),
    bind_column = \() rbind(f("zq1"), f("zq2")),
    not_a_level = \() r8set(two, list(a = "zq3")),
    not_a_level = \() {
      two[1, "a"] <- "zq3"
      two
    },
    levels_order = \() r8set(own, list(a = factor(levels, rev(levels)))),
    levels_absent = \() r8set(own, list(a = factor(levels[c(1, 1)]))),
    column_type_changed = \() {
      r8set(r8set(two, list(v = 1)), calcs(a = v * 2))
    },
    expression_no_value = \() {
      r8summarize(x, list(r = calc(as_integer(sum(v) / 7))), by = "k")
    }
  )
  text <- function(refuse) {
    conditionMessage(tryCatch(refuse(), error = identity))
  }
  content <- "zq[12]\"|734[01]"
  for (i in seq_along(refusals)) {
    code <- names(refusals)[[i]]
    shown <- text(refusals[[i]])
    expect_match(shown, code, fixed = TRUE)
    expect_match(shown, content)
    op <- options(r8.show_values = FALSE)
    hidden <- text(refusals[[i]])
    options(op)
    expect_match(hidden, code, fixed = TRUE)
    expect_no_match(hidden, content)
  }
  # The levels that a declared type or the call states are no content.
  op <- options(r8.show_values = FALSE)
  on.exit(options(op), add = TRUE)
  expect_match(text(refusals$not_a_level), "one of the column's 1 level\n")
  Of <- declare_in("levelshidden", {
    new_table_type("Of", columns = list(a = type_factor(levels)))
  })
  expect_match(
    text(\() r8set(Of(a = factor(levels)), list(a = c("zq3", "zq1")))),
    'one of the levels "zq1" or "zq2"',
    fixed = TRUE
  )
  stated <- list(a = type_factor(levels))
  expect_match(
    text(\() r8set(own, list(a = c("zq3", "zq1")), types = stated)),
    'one of the levels "zq1" or "zq2"',
    fixed = TRUE
  )
})

test_that("the messages of the types that a call changes withhold levels and cells", {
  v <- type_factor(c("zq1", "zq2"))
  tables <- declare_in("tabletypes", {
    of <- function(name, sensitive) {
      marked <- lapply(
        list(v = v, i = type_integer()),
        column,
        sensitive = sensitive
      )
      new_table_type(name, columns = c(list(k = type_character()), marked))
    }
    list(Marked = of("Marked", TRUE), Plain = of("Plain", FALSE))
  })
  keys <- Raven(k = c("zq3", "zq5"))
  text <- function(of, sensitive = FALSE) {
    marked <- lapply(
      list(v = type_factor_open(), i = type_integer()),
      column,
      sensitive = sensitive
    )
    id <- new_table_type("Id", columns = marked, open = TRUE)
    x <- of(k = c("zq3", "zq4"), v = factor(c("zq1", "zq2")), i = 1:2)
    m <- capture_messages({
      r8join(keys, x, by = "k", how = "left")
      r8pivot(x, "k", values_from = "v", by = "i")
      r8convert(x, id)
    })
    paste(m, collapse = "")
  }
  expect_match(text(tables$Plain), "zq1.*zq3.*zq1")
  marked <- text(tables$Marked, TRUE)
  expect_match(marked, "of 2 levels.*of 2 levels.*of 2 levels")
  # The names of the new columns are values of `k`, which is not sensitive.
  expect_no_match(marked, "zq[125]")
  op <- options(r8.show_values = FALSE)
  on.exit(options(op))
  expect_no_match(text(tables$Plain), "zq")
})

test_that("a factor's levels are withheld in a dry run and beside a stated type", {
  f <- function(...) factor(c(...), c("zq1", "zq2"))
  g <- type_factor(c("zq3", "zq4"))
  Arms <- function(marked) {
    declare_in(
      if (marked) "dryarmmarked" else "dryarm",
      new_table_type(
        "Arms",
        columns = list(
          k = type_integer(),
          v = type_character(),
          arm = column(type_factor(c("zq1", "zq2")), sensitive = marked)
        )
      )
    )
  }
  x <- Raven(k = 1:2, w = c(1, 2))
  # The types that each dry run states, with its printed lines.
  said <- function(marked) {
    y <- Arms(marked)(k = c(1L, 1L), v = c("a", "b"), arm = f("zq1", "zq2"))
    runs <- list(
      r8dry_run(r8join(
        x,
        y,
        by = "k",
        how = "left",
        relationship = "many_to_many"
      )),
      r8dry_run(r8pivot(y, "v", values_from = "arm", by = "k")),
      r8dry_run(r8unpivot(y, "arm")),
      r8dry_run(r8select(y, c("k", "arm")))
    )
    typed <- expect_error(
      r8set(y, list(arm = calc(k * 2, type = type_double()))),
      class = "r8_error"
    )
    computed <- expect_error(r8set(y, list(arm = calc(k * 2))))
    c(
      vapply(
        runs,
        \(d) {
          types <- as.data.frame(d$columns)[c("type", "type_to")]
          paste(c(unlist(types), format(d)), collapse = "\n")
        },
        ""
      ),
      conditionMessage(typed),
      conditionMessage(computed)
    )
  }
  withheld <- function(texts) {
    expect_no_match(texts, "zq")
    expect_match(texts, "factor of 2 levels", fixed = TRUE)
  }
  expect_match(said(FALSE), "zq1", fixed = TRUE)
  withheld(said(TRUE))
  op <- options(r8.show_values = FALSE)
  on.exit(options(op))
  withheld(said(FALSE))
  # A factor of other levels, as many as before, is retyped.
  r <- Raven(arm = f("zq1", "zq2"))
  h <- factor(c("zq3", "zq4"))
  d <- r8dry_run(r8set(r, list(arm = h), types = list(arm = g)))
  columns <- as.data.frame(d$columns)
  expect_identical(columns$change, "retyped")
  expect_identical(columns$type_to, "factor of 2 levels")
  expect_match(
    format(d),
    "retyped.*factor of 2 levels or NA .+ factor of 2 levels ",
    all = FALSE
  )
  expect_no_match(paste(format(d), collapse = ""), "zq3\", \"zq4\"}")
})

test_that("a problem and a change within a map hide its names", {
  vectors <- type_btree_map(type_vec(type_double(max = 2)))
  said <- function(name, marked, value) {
    m <- field(vectors, sensitive = marked)
    P <- declare_in(name, new_struct("P", fields = list(m = m)))
    cnd <- tryCatch(P(m = list(a = 1, zq = value)), condition = identity)
    paste(unlist(cnd[c("message", "problems", "changes")]), collapse = " ")
  }
  # A problem, then a change of storage.
  for (value in list(3, 1L)) {
    expect_match(said("mapshown", FALSE, value), "zq")
    expect_no_match(said("mapmarked", TRUE, value), "zq|\\[\\[2")
    op <- options(r8.show_values = FALSE)
    hidden <- said("mapshown", FALSE, value)
    options(op)
    expect_match(hidden, "m[[2]]", fixed = TRUE)
    expect_no_match(hidden, "zq")
  }
})

# The refusal, or the message, of the value `x` of a field and of a parameter of
# the type `type` and the rules `rules`, in the namespace `ns`.
said_of <- function(ns, type, x, rules = list()) {
  P <- declare_in(ns, new_struct("P", fields = list(x = type), rules = rules))
  f <- declare_in(
    ns,
    new_function("f", function(x = arg(type)) 1, rules = rules)
  )
  lapply(list(P, f), \(g) tryCatch(g(x), condition = identity))
}

test_that("a hidden name's position is the entry's in the list that the call gives", {
  op <- options(r8.show_values = FALSE)
  on.exit(options(op))
  # `zq` is the first entry given and the last by code point: a value that its
  # type refuses, a rule that one entry violates, and a change of storage.
  said <- c(
    said_of("posa", type_btree_map(type_double(max = 2)), list(zq = 3, a = 1)),
    said_of(
      "posb",
      type_btree_map(type_double()),
      list(zq = -1, a = 1),
      list(rule(all(x, .x > 0)))
    ),
    said_of(
      "posc",
      type_btree_map(type_vec(type_double())),
      list(zq = 1L, a = 1)
    )
  )
  for (cnd in said) {
    text <- paste(
      unlist(cnd[c("message", "problems", "changes")]),
      collapse = " "
    )
    expect_match(text, "x[[1]]", fixed = TRUE)
    expect_no_match(text, "zq|x\\[\\[2")
  }
})

test_that("a rule finds the same over a value given and over its stored form", {
  levels <- c("low", "high")
  day <- as.Date("2026-01-02")
  cases <- list(
    list(
      type_btree_map(type_double()),
      c(zq = -1, a = 1),
      c(a = 1, zq = -1),
      quote(all(x, .x > 0))
    ),
    list(
      type_factor(levels),
      "high",
      factor("high", levels),
      quote(length(x) > 1)
    ),
    list(type_double(), 2L, 2, quote(x < 2)),
    list(type_integer(), 2, 2L, quote(x < 2L)),
    list(
      type_date(),
      structure(20455L, class = "Date"),
      day,
      quote(x > val(day))
    )
  )
  for (i in seq_along(cases)) {
    case <- cases[[i]]
    rules <- list(eval(bquote(rule(.(case[[4L]]), id = "BROKEN"))))
    of <- \(ns, x) lapply(said_of(ns, case[[1L]], x, rules), \(e) e$problems)
    given <- of(paste0("given", i), case[[2L]])
    expect_identical(given[[1L]]$rule, "BROKEN")
    expect_identical(given, of(paste0("given", i), case[[3L]]))
  }
})

test_that("options(r8.show_values = FALSE) hides an object's text and a pivot's fill", {
  P <- declare_in("textshidden", {
    new_struct("P", fields = list(s = type_character()))
  })
  f <- Raven(
    id = c(1L, 1L, 2L),
    k = c("a", "b", "a"),
    v = factor(c("zq1", "zq2", "zq1"))
  )
  refusals <- list(
    "Received: a value of `textshidden::P`" = \() r8sort(P(s = "zq"), "s"),
    "Received: a string" = \() r8sort("zq", "s"),
    "a value of `factor of 2 levels`" = \() {
      r8pivot(f, "k", values_from = "v", by = "id", fill = "zq3")
    }
  )
  for (i in seq_along(refusals)) {
    expect_error(refusals[[i]](), "zq")
    op <- options(r8.show_values = FALSE)
    m <- conditionMessage(tryCatch(refusals[[i]](), error = identity))
    options(op)
    expect_match(m, names(refusals)[[i]], fixed = TRUE)
    expect_no_match(m, "zq")
  }
  # A repeated member is named by position, since its name can be content.
  twice <- "{\"$type\": \"textshidden::P\", \"zq\": 1, \"zq\": 2}"
  expect_error(r8from_json(P, twice), "members 2 and 3 of an object")
})

# The whole refusal hides the cells, those that a rule of the table's own reads
# included.
test_that("a table with a sensitive column shows no cell in the refusal of its conversion", {
  t <- declare_in("tableconvert", {
    labs <- function(name, sensitive) {
      mrn <- column(type_character(), sensitive = sensitive)
      new_table_type(name, columns = list(mrn = mrn, value = type_double()))
    }
    to <- function(name, ..., rules = list()) {
      new_table_type(name, columns = list(...), rules = rules, open = TRUE)
    }
    # A type that declares the mark takes a sensitive column.
    lacks <- function(name, sensitive) {
      mrn <- column(type_character(pattern = "^x-"), sensitive = sensitive)
      to(name, mrn = mrn, site = type_character())
    }
    list(
      Marked = labs("Marked", TRUE),
      Plain = labs("Plain", FALSE),
      Lacks = lacks("Lacks", FALSE),
      LacksMarked = lacks("LacksMarked", TRUE),
      Ruled = to("Ruled", value = type_double(), rules = list(rule(value < 1)))
    )
  })
  refusal <- function(of, to) {
    e <- tryCatch(
      r8convert(of(mrn = "k-1234", value = 7.25), to),
      error = identity
    )
    expect_s3_class(e, "r8_value_error")
    paste(c(conditionMessage(e), unlist(e$problems)), collapse = "\n")
  }
  # Each type, the cell that its refusal shows, and what stays without it.
  cases <- list(
    list(t$Lacks, "k-1234", c("`mrn`", "^x-", "missing_column"), t$LacksMarked),
    list(t$Ruled, "7.25", "value < 1", t$Ruled)
  )
  for (case in cases) {
    expect_match(refusal(t$Plain, case[[1L]]), case[[2L]], fixed = TRUE)
    m <- refusal(t$Marked, case[[4L]])
    expect_no_match(m, "k-1234|7\\.25")
    for (kept in case[[3L]]) {
      expect_match(m, kept, fixed = TRUE)
    }
  }
})

test_that("every result keeps a column's mark, of the type and as a raven", {
  Labs <- declare_in(
    "tablemark",
    new_table_type(
      "Labs",
      columns = list(
        mrn = column(type_character(), sensitive = TRUE),
        id = type_integer(),
        note = column(type_character(), required = FALSE)
      )
    )
  )
  x <- Labs(mrn = c("k-1", "k-2"), id = 1:2, note = c("a", "b"))
  y <- Raven(id = 1:2, z = 3:4)
  shown <- function(x) paste(format(x), collapse = "\n")
  keeps <- list(
    r8filter(x, rule(id == 1L)),
    r8sort(x, "id"),
    x[1L, ],
    x[, c("mrn", "id")],
    r8select(x, c("mrn", "id")),
    r8join(x, y, by = "id", how = "semi")
  )
  for (k in keeps) {
    expect_identical(class(k)[[1L]], class(x)[[1L]])
    expect_match(shown(k), "<sensitive>", fixed = TRUE)
    expect_no_match(shown(k), "k-1", fixed = TRUE)
  }
  ravens <- list(
    types_changed(x[, "mrn", drop = FALSE]),
    types_changed(r8select(x, c("mrn", "note"))),
    r8join(x, y, by = "id"),
    types_changed(r8join(y, x, by = "id")),
    r8summarize(x, list(n = calc(n())), by = "mrn"),
    r8to_raven(x)
  )
  for (k in ravens) {
    expect_identical(class(k)[[1L]], class(y)[[1L]])
    expect_match(shown(k), "<sensitive>", fixed = TRUE)
    expect_no_match(shown(k), "k-1", fixed = TRUE)
    s <- summary(k)
    expect_identical(sum(s == "<sensitive>", na.rm = TRUE), 1L)
  }
})

test_that("a raven keeps a sensitive column through its operations, and in a file", {
  t <- declare_in("ravenmark", {
    labs <- function(name, sensitive) {
      crp <- column(type_double(), sensitive = sensitive)
      new_table_type(name, columns = list(id = type_integer(), crp = crp))
    }
    list(Marked = labs("Marked", TRUE), Plain = labs("Plain", FALSE))
  })
  x <- r8to_raven(t$Marked(id = 1:2, crp = c(7007.25, 7008.25)))
  plain <- r8to_raven(t$Plain(id = 1:2, crp = c(7007.25, 7008.25)))
  shown <- function(x) paste(format(x), collapse = "\n")
  rds <- tempfile(fileext = ".rds")
  on.exit(unlink(rds))
  saveRDS(x, rds)
  results <- list(
    x,
    readRDS(rds),
    r8filter(x, rule(id == 1L)),
    r8rename(x, "crp", "marker"),
    r8set(x, list(z = calc(id * 2))),
    # A column computed from a sensitive one is sensitive.
    r8select(r8set(x, list(z = calc(crp + 1))), c("id", "z")),
    r8summarize(x, list(m = calc(max(crp))), by = "id")
  )
  for (r in results) {
    expect_match(shown(r), "<sensitive>", fixed = TRUE)
    expect_no_match(shown(r), "700[78]")
  }
  # A calculation that reads no sensitive cell gives a column that shows.
  n <- r8summarize(x, list(n = calc(n())))
  expect_no_match(shown(n), "<sensitive>", fixed = TRUE)
  # The mark changes neither equality nor the hash.
  expect_identical(r8hash(x), r8hash(plain))
  # A refusal withholds the cell.
  low <- function(x) {
    given <- list(crp = calc(crp + 0.5, type = type_double(max = 10)))
    conditionMessage(expect_error(r8set(x, given), class = "r8_value_error"))
  }
  expect_match(low(plain), "7007.75", fixed = TRUE)
  expect_no_match(low(x), "700[78]")
})

test_that("a column computed from a sensitive column is refused where the type states no mark", {
  Labs <- declare_in(
    "marklost",
    new_table_type(
      "Labs",
      columns = list(
        crp = column(type_double(), sensitive = TRUE),
        dose = type_double()
      )
    )
  )
  x <- Labs(crp = c(7007.25, 7008.25), dose = c(1, 2))
  e <- expect_error(r8set(x, list(dose = calc(crp * 2))))
  m <- conditionMessage(e)
  expect_match(m, "sensitive_undeclared", fixed = TRUE)
  expect_match(m, "`field(type_double(), sensitive = TRUE)`", fixed = TRUE)
  expect_no_match(m, "700[78]")
  # The other way that the message states: the same call for a raven, the mark
  # removed, and the conversion to the type.
  way <- 'r8convert(r8set(y, sensitive = c("dose" = FALSE)), type = Labs)'
  expect_match(m, way, fixed = TRUE)
  expect_match(
    m,
    "`y` is what this call gives for `r8to_raven(x)` in place of `x`",
    fixed = TRUE
  )
  y <- r8set(r8to_raven(x), list(dose = calc(crp * 2)))
  z <- r8convert(r8set(y, sensitive = c(dose = FALSE)), Labs)
  expect_identical(z$dose, 2 * c(7007.25, 7008.25))
  expect_true(inherits(z, "marklost::Labs"))
  # Cells that the call gives are the user's own.
  expect_identical(r8set(x, list(dose = c(3, 4)))$dose, c(3, 4))
})

test_that("a key of a join is sensitive where it is in either table", {
  Visits <- declare_in(
    "joinmark",
    new_table_type("Visits", columns = list(mrn = type_character()))
  )
  data <- list(mrn = c("k-1", "k-2"))
  y <- r8set(
    Raven(mrn = c("k-2", "k-3"), z = 1:2),
    sensitive = c(mrn = TRUE)
  )
  shown <- function(x) paste(format(x), collapse = "\n")
  for (x in list(do.call(Raven, data), do.call(Visits, data))) {
    for (how in c("left", "inner", "right", "full")) {
      j <- r8join(x, y, by = "mrn", how = how, verbosity = 0L)
      expect_s3_class(j, class(y)[[1L]])
      expect_identical(r8columns(j)$sensitive, c(TRUE, FALSE))
      expect_no_match(shown(j), "k-[123]")
    }
    # A semi and an anti join hold the cells of `x` alone, and keep its type.
    kept <- c(semi = "k-2", anti = "k-1")
    for (how in names(kept)) {
      s <- r8join(x, y, by = "mrn", how = how, verbosity = 0L)
      expect_identical(class(s), class(x))
      expect_identical(r8columns(s)$sensitive, FALSE)
      expect_match(shown(s), kept[[how]], fixed = TRUE)
    }
  }
})

test_that("a join says that a sensitive key of `y` makes its result a raven", {
  Visits <- declare_in(
    "joinraven",
    new_table_type(
      "Visits",
      columns = list(site = type_character()),
      open = TRUE
    )
  )
  x <- Visits(site = c("k-1", "k-2"))
  y <- r8set(Raven(site = c("k-1", "k-2"), z = 1:2), sensitive = c(site = TRUE))
  said <- function(expr) {
    m <- NULL
    withCallingHandlers(
      expr,
      r8_info_type_changed = function(e) {
        m <<- c(m, conditionMessage(e))
        invokeRestart("muffleMessage")
      },
      message = function(e) invokeRestart("muffleMessage")
    )
    m
  }
  why <- "The result is a raven: the key `site` is sensitive in `y`, and `joinraven::Visits` does not declare it as sensitive."
  # A left join says so beside the types that it changes.
  for (how in c("inner", "left")) {
    m <- said(j <- r8join(x, y, by = "site", how = how))
    expect_length(m, 1L)
    expect_match(m, why, fixed = TRUE)
    expect_s3_class(j, class(y)[[1L]])
  }
  for (how in c("semi", "anti")) {
    expect_null(said(r8join(x, y, by = "site", how = how)))
  }
  expect_no_message(r8join(x, y, by = "site", how = "inner", verbosity = 0L))
  # The type that the call could not keep in any case is no loss to the mark.
  many <- function(how) {
    r8join(x, y, by = "site", how = how, relationship = "many_to_many")
  }
  expect_null(said(many("inner")))
})

test_that("a conversion refuses a sensitive column that the type declares without the mark", {
  t <- declare_in("convertmark", {
    labs <- function(name, sensitive) {
      crp <- column(type_double(), sensitive = sensitive)
      new_table_type(name, columns = list(crp = crp))
    }
    list(Marked = labs("Marked", TRUE), Plain = labs("Plain", FALSE))
  })
  x <- r8set(Raven(crp = c(7007.25, 7008.25)), sensitive = c(crp = TRUE))
  e <- expect_error(
    r8convert(x, t$Plain),
    class = "r8_error_sensitive_undeclared"
  )
  m <- conditionMessage(e)
  expect_no_match(m, "700[78]")
  way <- 'r8convert(r8set(x, sensitive = c("crp" = FALSE)), type = Plain)'
  expect_match(m, way, fixed = TRUE)
  z <- r8convert(r8set(x, sensitive = c(crp = FALSE)), t$Plain)
  expect_identical(z$crp, c(7007.25, 7008.25))
  # A value of a type that marks the column loses the mark in a raven.
  v <- t$Marked(crp = 7007.25)
  e <- expect_error(
    r8convert(v, t$Plain),
    class = "r8_error_sensitive_undeclared"
  )
  way <- 'r8convert(r8set(r8to_raven(v), sensitive = c("crp" = FALSE)), type = Plain)'
  expect_match(conditionMessage(e), way, fixed = TRUE)
  # A type that marks the column takes it.
  expect_match(
    paste(format(r8convert(x, t$Marked)), collapse = "\n"),
    "<sensitive>",
    fixed = TRUE
  )
})

test_that("a pivot refuses a sensitive names column", {
  x <- r8set(
    Raven(id = c(1L, 1L), arm = c("zq1", "zq2"), v = c(1, 2)),
    sensitive = c(arm = TRUE)
  )
  pivot <- function(x) r8pivot(x, "arm", values_from = "v", by = "id")
  e <- expect_error(pivot(x), class = "r8_error_pivot_names_sensitive")
  m <- conditionMessage(e)
  expect_no_match(m, "zq")
  expect_match(m, 'r8set(x, sensitive = c("arm" = FALSE))', fixed = TRUE)
  expect_error(
    r8dry_run(r8pivot(x, "arm", values_from = "v", by = "id")),
    class = "r8_error_pivot_names_sensitive"
  )
  expect_named(
    pivot(r8set(x, sensitive = c(arm = FALSE))),
    c("id", "zq1", "zq2")
  )
})

test_that("r8set() marks a column as sensitive and removes the mark", {
  x <- Raven(id = 1:2, crp = c(7007.25, 7008.25))
  marks <- function(x) {
    k <- r8columns(x)
    k$name[k$sensitive]
  }
  refuses <- function(call, key) {
    expect_error(call, class = paste0("r8_error_", key))
  }
  marked <- r8set(x, sensitive = c(crp = TRUE))
  expect_identical(marks(marked), "crp")
  expect_no_match(paste(format(marked), collapse = "\n"), "700[78]")
  expect_true(r8equal(marked, x))
  expect_identical(r8hash(marked), r8hash(x))
  expect_identical(r8set(marked, sensitive = c(crp = FALSE)), x)
  # A call that gives the column other values keeps the mark, whether it states other
  # facts or not, and one that states the mark too decides it.
  given <- list(crp = c(1, 2))
  expect_identical(marks(r8set(marked, given)), "crp")
  expect_identical(marks(r8set(marked, given, unit = c(crp = "mg/L"))), "crp")
  expect_identical(
    marks(r8set(marked, given, sensitive = c(crp = FALSE))),
    character()
  )
  half <- r8set(marked, list(half = calc(crp / 2)), unit = c(id = "1"))
  expect_identical(marks(half), c("crp", "half"))
  expect_identical(
    marks(r8set(
      marked,
      list(half = calc(crp / 2)),
      sensitive = c(half = FALSE)
    )),
    "crp"
  )
  # A function of strings gives a sensitive column of a sensitive one.
  coded <- r8set(
    Raven(code = c("I21", "E11"), site = c("a", "b")),
    sensitive = c(code = TRUE)
  )
  made <- r8set(
    coded,
    list(
      found = calc(contains(code, "I2")),
      n = calc(n_chars(code)),
      low = calc(to_lowercase(trim(code))),
      up = calc(to_uppercase(site))
    )
  )
  expect_identical(marks(made), c("code", "found", "n", "low"))
  facts <- r8dry_run(r8set(marked, sensitive = c(crp = FALSE, id = TRUE)))$facts
  expect_identical(facts$column, c("id", "crp"))
  expect_true(all(facts$fact == "sensitive"))
  expect_identical(facts$to, c("true", NA))
  for (wrong in list(NA, TRUE, c(crp = NA), c(crp = "yes"), c(crp = 1))) {
    refuses(r8set(x, sensitive = wrong), "not_column_marks")
  }
  refuses(r8set(x, sensitive = c(cpr = TRUE)), "unknown_column")
  refuses(rbind(x, marked), "bind_column")
  expect_identical(marks(rbind(marked, marked)), "crp")
})

test_that("a long string is cut in a message", {
  declare_in("msgcut", {
    P <- new_struct("P", fields = list(s = type_character(pattern = "^a$")))
    e <- tryCatch(P(s = strrep("b", 100)), error = identity)
    expect_match(
      conditionMessage(e),
      paste0("  Received: \"", strrep("b", 40), "...\""),
      fixed = TRUE
    )
  })
})

test_that("an R object gets a hint for a lossless conversion", {
  declare_in("msghints", {
    P <- new_struct(
      "P",
      fields = list(n = type_integer(), s = type_character())
    )
    e <- tryCatch(P(n = NA_integer_, s = "a"), error = identity)
    expect_match(
      conditionMessage(e),
      paste0(
        "`n` [na_value]\n",
        "    Expected: an integer, as type_integer() requires\n",
        "    Received: NA\n",
        "  Suggestion: admit a missing value with `allow_missing = TRUE` in the type"
      ),
      fixed = TRUE
    )
    expect_identical(
      e$problems$hint,
      "admit a missing value with `allow_missing = TRUE` in the type"
    )
    # R's logical NA, the missing value of every atomic type: the same
    # refusal at a field that admits none.
    e <- tryCatch(P(n = NA, s = "a"), error = identity)
    expect_identical(e$problems$code, "na_value")
    expect_identical(
      e$problems$hint,
      "admit a missing value with `allow_missing = TRUE` in the type"
    )
    # A missing element of a vector of a type without `allow_missing = TRUE`.
    V <- new_struct("V", fields = list(v = type_vec(type_double())))
    e <- tryCatch(V(v = c(1, NA)), error = identity)
    expect_identical(e$problems$code, "missing_value")
    expect_identical(
      e$problems$hint,
      "admit a missing value with `allow_missing = TRUE` in the type"
    )
    # A missing cell of a column of a type without `allow_missing = TRUE`.
    e <- tryCatch(
      r8to_raven(
        data.frame(r = c(1, NA)),
        types = list(r = type_double())
      ),
      error = identity
    )
    expect_match(
      conditionMessage(e),
      "types = list(r = type_double(allow_missing = TRUE))) admits the missing values",
      fixed = TRUE
    )
    e <- tryCatch(P(n = 1L, s = factor("a")), error = identity)
    expect_match(
      conditionMessage(e),
      "Suggestion: give the factor's labels with `as.character()`",
      fixed = TRUE
    )
    e <- tryCatch(P(n = 1:2, s = "a"), error = identity)
    expect_match(
      conditionMessage(e),
      "`n` [scalar_length]\n    Expected: one value\n    Received: length 2",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(e),
      "Suggestion: declare `n` as type_vec(type_integer()) for several values",
      fixed = TRUE
    )
    e <- tryCatch(P(n = 1L, s = 1), error = identity)
    expect_match(
      conditionMessage(e),
      "`s` [type_mismatch]\n    Expected: a string\n    Received: a numeric vector",
      fixed = TRUE
    )
  })
})

test_that("a long type is its one-line text in Expected and whole or in words in the suggestion", {
  # A missing cell of a factor column whose stated type admits none: Expected
  # lists the first 5 levels; where the call holds no expression of the type,
  # as through do.call(), the suggestion writes the call whole up to 50
  # values, `allow_missing = TRUE` among them, and states the action in words past them.
  refusal <- function(n) {
    lv <- sprintf("L%03d", seq_len(n))
    x <- r8to_raven(data.frame(id = 1:3))
    site <- factor(c("L001", NA, "L002"), levels = lv)
    tryCatch(
      do.call(
        r8set,
        list(
          x,
          list(site = site),
          types = list(site = type_factor(levels = lv))
        )
      ),
      error = identity
    )
  }
  e <- refusal(200L)
  expect_match(
    conditionMessage(e),
    paste0(
      "    Expected: a level in every row, as type_factor(levels = ",
      "c(\"L001\", \"L002\", \"L003\", \"L004\", \"L005\", and 195 more)) requires\n",
      "    Received: NA\n",
      "  Suggestion: state the type of `site` with `allow_missing = TRUE`, which admits the missing values"
    ),
    fixed = TRUE
  )
  e <- refusal(49L)
  expect_match(
    conditionMessage(e),
    "and 44 more)) requires\n    Received: NA\n  Suggestion: r8set(x, types = list(site = type_factor(levels = c(\"L001\", ",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "\"L049\"), allow_missing = TRUE))) admits the missing values",
    fixed = TRUE
  )
})

test_that("a suggestion writes the call with the caller's expressions of its arguments", {
  lv <- sprintf("L%03d", 1:3)
  dat <- r8to_raven(data.frame(id = 1:3))
  site <- factor(c("L001", NA, "L002"), levels = lv)
  tys <- list(site = type_factor(levels = lv))
  make_types <- function() tys
  suggested <- function(e) {
    lines <- strsplit(conditionMessage(e), "\n", fixed = TRUE)[[1]]
    sub("^  Suggestion: ", "", grep("Suggestion", lines, value = TRUE))
  }
  refused <- function(expr) suggested(tryCatch(expr, error = identity))
  full <- "type_factor(levels = c(\"L001\", \"L002\", \"L003\"), allow_missing = TRUE)"
  admits <- function(x, ty = full) {
    sprintf(
      "r8set(%s, types = list(site = %s)) admits the missing values",
      x,
      ty
    )
  }
  # A constructor's call in a list() written in the call takes `allow_missing = TRUE`;
  # the type that a name or another call gives is written in full.
  expect_identical(
    refused(r8set(
      dat,
      list(site = site),
      types = list(site = type_factor(levels = lv))
    )),
    admits("dat", "type_factor(levels = lv, allow_missing = TRUE)")
  )
  expect_identical(
    refused(r8set(dat, list(site = site), types = tys)),
    admits("dat")
  )
  expect_identical(
    refused(r8set(dat, list(site = site), types = make_types())),
    admits("dat")
  )
  # So is the type that a call of an operator or a keyword gives.
  flag <- TRUE
  expect_identical(
    refused(r8set(dat, list(site = site), types = if (flag) tys else tys)),
    admits("dat")
  )
  expect_identical(
    refused(r8set(
      r8to_raven(data.frame(id = 1:3)),
      list(site = site),
      types = tys
    )),
    admits("r8to_raven(data.frame(id = 1:3))")
  )
  # A call that writes more than 50 values keeps the parameter's name, so that
  # no suggestion grows with the caller's code.
  long <- sprintf(
    "r8set(r8to_raven(data.frame(id = rep_len(c(%s), 3L))), list(site = site), types = tys)",
    paste(1:60, collapse = ", ")
  )
  expect_identical(refused(eval(str2lang(long))), admits("x"))
  # Code that R writes on more than one line, such as a `{` of two statements,
  # keeps the parameter's name, as does code of more than 500 characters: a
  # suggestion writes only code that parses, on one line.
  expect_identical(
    refused(r8set(
      {
        d <- dat
        d
      },
      list(site = site),
      types = tys
    )),
    admits("x")
  )
  wide <- sprintf(
    "r8set(r8to_raven(data.frame(id = 1:3, note = \"%s\")), list(site = site), types = tys)",
    strrep("a", 600L)
  )
  expect_identical(refused(eval(str2lang(wide))), admits("x"))
  # do.call() gives values, not expressions: the parameter's name and the type.
  expect_identical(
    refused(do.call(r8set, list(dat, list(site = site), types = tys))),
    admits("x")
  )
  # A body that an R error ended leaves no frame that the next call reads.
  expect_error(r8map(
    Raven(g = 1L, v = 1),
    new_function(
      "boom",
      function(x = arg(type_vec(type_double()))) stop("boom"),
      return_type = type_double()
    ),
    by = "g"
  ))
  expect_identical(
    refused(r8set(dat, list(site = site), types = tys)),
    admits("dat")
  )
  # A refusal inside a body that another body reaches through an R function
  # names the inner call's arguments.
  inner <- new_function(
    "inner",
    function(x = arg(type_vec(type_double()))) {
      r8set(dat, list(site = site), types = tys)
      sum(x)
    },
    return_type = type_double()
  )
  expect_identical(
    refused(r8map(Raven(g = c(1L, 2L), v = c(1, 2)), inner, by = "g")),
    admits("dat")
  )
  f <- function(d) r8set(d, list(site = site), types = tys)
  expect_identical(refused(f(dat)), admits("d"))
  expect_identical(
    refused(r8dry_run(r8set(dat, list(site = site), types = tys))),
    admits("dat")
  )
})

test_that("a closing line says when rules were not evaluated, and $<- names its assignment", {
  declare_in("msgskipped", {
    P <- new_struct(
      "P",
      fields = list(lo = type_double(max = 5), hi = type_double()),
      rules = list(rule(lo < hi))
    )
    e <- tryCatch(P(lo = 9, hi = 10), error = identity)
    expect_match(
      conditionMessage(e),
      "\n  The rules were not evaluated: 1 field is invalid",
      fixed = TRUE
    )
    p <- P(lo = 1, hi = 2)
    e <- tryCatch(p$lo <- 3, error = identity)
    expect_match(
      conditionMessage(e),
      "`msgskipped::P` from `x$lo <- value` has 1 cross-field rule violation. [value_problems]\n  rule 1 [rule_violation]\n    Expected: lo < hi\n    Received: lo = 3, hi = 2",
      fixed = TRUE
    )
    e <- tryCatch(p$lo <- 8, error = identity)
    expect_match(
      conditionMessage(e),
      "`lo` [above_max]\n    Expected: a number at most 5\n    Received: 8",
      fixed = TRUE
    )
  })
})

test_that("a rule violation in a map names the key or the item in R", {
  declare_in("msgmappaths", {
    H <- new_struct(
      "H",
      fields = list(m = type_btree_map(type_double())),
      rules = list(rule(all(m, .x > 0), id = "POS"))
    )
    e <- tryCatch(H(m = c(`2` = -1, a = 1, `a/b` = -2)), error = identity)
    expect_identical(e$problems$where, c('m[["2"]]', 'm[["a/b"]]'))
    expect_identical(e$problems$path, c("/m/2", "/m/a~1b"))
    expect_match(
      conditionMessage(e),
      'rule `POS`: 2 values at `m[["2"]]`, `m[["a/b"]]` [rule_violation]',
      fixed = TRUE
    )
    O <- new_struct(
      "O",
      fields = list(om = type_index_map(type_double())),
      rules = list(rule(all(om, .x > 0), id = "POS"))
    )
    e <- tryCatch(O(om = list(a = 1, b = -1)), error = identity)
    expect_identical(e$problems$where, "om[[2]]")
    expect_identical(e$problems$path, "/om/1/value")
    expect_match(
      conditionMessage(e),
      "rule `POS`: 1 value at `om[[2]]` [rule_violation]",
      fixed = TRUE
    )
  })
})

test_that("a rule's error of evaluation writes its values in R, and withholds a sensitive field's", {
  declare_in("msgevalerror", {
    E <- new_struct(
      "E",
      fields = list(meta = type_semi_structured()),
      rules = list(rule(meta > 0, id = "POS"))
    )
    e <- tryCatch(E(meta = TRUE), error = identity)
    expect_identical(e$problems$code, "rule_error")
    expect_match(conditionMessage(e), "cannot compare TRUE and 0", fixed = TRUE)
    S <- new_struct(
      "S",
      fields = list(meta = field(type_semi_structured(), sensitive = TRUE)),
      rules = list(rule(meta > 0, id = "POS"))
    )
    e <- tryCatch(S(meta = "SECRET"), error = identity)
    expect_match(
      conditionMessage(e),
      "cannot compare <sensitive> and <sensitive>",
      fixed = TRUE
    )
    expect_no_match(conditionMessage(e), "SECRET", fixed = TRUE)
  })
})

test_that("list() is the empty map, and NULL stays absent", {
  declare_in("msgemptymap", {
    M <- new_struct(
      "M",
      fields = list(
        h = type_btree_map(type_double()),
        o = type_index_map(type_character()),
        oh = optional(type_btree_map(type_double()))
      )
    )
    # An empty map converts no value: no message.
    expect_no_message(v <- M(h = list(), o = list()), class = "r8_conversion")
    expect_length(v$h, 0L)
    expect_identical(names(v$o), character())
    expect_null(v$oh)
    expect_true(r8equal(v, r8from_json(M, r8to_json(v))))
    expect_no_message(v$h <- list(), class = "r8_conversion")
    expect_length(v$h, 0L)
    for (x in list(numeric(), character())) {
      expect_error(M(h = x, o = list()), class = "r8_error_value_problems")
    }
    expect_error(M(h = NULL, o = list()), class = "r8_error_value_problems")
  })
})

test_that("an empty vector in another storage converts no value", {
  declare_in("msgemptyvec", {
    V <- new_struct(
      "V",
      fields = list(d = type_vec(type_double()), n = type_vec(type_integer()))
    )
    expect_no_message(
      v <- V(d = integer(), n = numeric()),
      class = "r8_conversion"
    )
    expect_identical(v$d, numeric())
    expect_identical(v$n, integer())
  })
})

test_that("the problems of one kind in a vector are one group", {
  out <- declare_in("msg_many", {
    new_struct(
      "S",
      fields = list(
        x = type_vec(type_double(min = 0)),
        y = type_vec(type_double()),
        z = type_double()
      )
    )
  })
  msg <- function(...) conditionMessage(tryCatch(out(...), error = identity))
  m <- msg(x = c(1, -1, -2, 3, -4, -5, -6), y = c(1, NaN, Inf, NaN), z = NaN)
  expect_match(
    m,
    "`x`: 5 values at `x[2]`, `x[3]`, `x[5]`, `x[6]`, `x[7]` [below_min]\n    Expected: a number at least 0\n    Received: -1, -2, -4, -5, -6",
    fixed = TRUE
  )
  expect_match(
    m,
    "`y`: 2 values at `y[2]`, `y[4]` [nan_value]\n    Expected: a number\n    Received: NaN (2)",
    fixed = TRUE
  )
  expect_match(
    m,
    "`z` [nan_value]\n    Expected: a number\n    Received: NaN",
    fixed = TRUE
  )
  expect_match(
    m,
    "Suggestion: admit NaN as a missing value with `allow_missing = TRUE` in the type",
    fixed = TRUE
  )
  e <- tryCatch(out(x = c(-1, -2), y = 1, z = 1), error = identity)
  expect_identical(e$problems$where, c("x[1]", "x[2]"))
})

test_that("a call that a program builds shows no data object that it holds", {
  x <- Raven(k = c("zq1", "zq1"), v = c(1, 2))
  y <- Raven(k = c("zq1", "zq1"), w = c(1, 2))
  marked <- declare_in("inl1", {
    Keys <- new_table_type(
      "Keys",
      columns = list(
        k = column(type_character(), sensitive = TRUE),
        w = type_double()
      )
    )
    Keys(k = c("zq1", "zq1"), w = c(1, 2))
  })
  f <- declare_in("inl2", {
    new_function(
      "f",
      function(d = arg(type_table(columns = list(k = type_integer())))) d
    )
  })
  message <- function(e) conditionMessage(expect_error(e, class = "r8_error"))
  one <- "one_to_one"
  op <- options(r8.show_values = NULL)
  on.exit(options(op), add = TRUE)
  for (hidden in c(FALSE, TRUE)) {
    options(r8.show_values = if (hidden) FALSE)
    # The other argument of a join holds the key's marked column, or the option
    # withholds the values.
    right <- if (hidden) y else marked
    built <- list(
      value = message(do.call(
        r8join,
        list(x, right, by = "k", relationship = one)
      )),
      call = message(eval(bquote(
        r8join(
          r8sort(.(x), "v"),
          r8sort(.(right), "w"),
          by = "k",
          relationship = .(one)
        )
      ))),
      extra = message(do.call(r8join, list(x, x, right, by = "k"))),
      nested = message(eval(bquote(r8join(.(x), .(x), r8sort(.(right), "w"))))),
      frame = message(do.call(
        r8sort,
        list(x, "v", data.frame(k = "zq1", w = 1))
      ))
    )
    for (n in names(built)) {
      expect_no_match(built[[n]], "structure(", fixed = TRUE, info = n)
      expect_no_match(built[[n]], "zq1", fixed = TRUE, info = n)
    }
    expect_match(
      built[["call"]],
      "r8join(r8sort(x, \"v\"), y = r8sort(y, \"w\")",
      fixed = TRUE
    )
    expect_match(built[["frame"]], "`<data.frame>`", fixed = TRUE)
  }
  # A call whose function is an object is written by the parameter's name in a
  # suggestion, and with the function's class as an unmatched argument.
  whole <- message(eval(bquote(
    r8join(.(r8sort)(.(x), "v"), y, by = "k", relationship = "one_to_one")
  )))
  expect_match(whole, "r8join(x, y = y,", fixed = TRUE)
  extra <- message(eval(bquote(r8sort(x, "v", .(r8sort)(.(y), "w")))))
  expect_match(extra, "`<r8_function>(<", fixed = TRUE)
  # Under the option, a value is no code: its class is written.
  expect_no_match(message(do.call(r8sort, list(x, "v", "zq1"))), "zq1")
  expect_no_match(message(do.call(r8sort, list(x, "v", c(zq1 = 1)))), "zq1")
  expect_no_match(message(do.call(f, list(y))), "zq1")
  expect_no_match(message(do.call(r8call_to_json, list(y))), "zq1")
  # A name and a call that the caller wrote stay.
  expect_match(message(r8sort(x, "v", c(a, b))), "`c(a, b)`", fixed = TRUE)
  options(r8.show_values = NULL)
  expect_match(message(r8sort(x, "v", 2)), "`2`", fixed = TRUE)
})

test_that("a warning is a key and facts, which the binding words", {
  expect_identical(
    r8_message(
      "warn_package_leaves_stale",
      list(pkg = "pa", stale = c("pb::B", "global::C"), owners = c("pb", "")),
      "warning"
    )[["message"]],
    "`pb::B` (package 'pb') and `global::C` (the console) are out of date, since the package 'pa' was loaded with another version of a type that they extend. Load the package 'pb' again, or reinstall it. Declare `global::C` again. [package_leaves_stale]"
  )
  expect_identical(
    r8_message(
      "warn_compiled_against",
      list(
        pkg = "pa",
        version = "1.0",
        types = "pb::B",
        owners = "pb",
        owner_versions = "2.1",
        changes = c("`x` is added", "`y` is removed"),
        change_counts = 2L
      ),
      "warning"
    )[["message"]],
    paste0(
      "Package 'pa' 1.0 was compiled against another declaration of `pb::B` of 'pb' 2.1 [compiled_against]\n",
      "- `x` is added\n- `y` is removed\n",
      "Its compiled methods that read a value of it raise an error. Install versions of 'pa' and of 'pb' that were built for each other."
    )
  )
  # A warning is a record with its code and its suggestion.
  w <- tryCatch(
    r8_warn(
      "warn_declaration_leaves_stale",
      qname = "a::P",
      stale = c("a::Q", "a::R")
    ),
    warning = identity
  )
  expect_identical(
    class(w),
    c(
      "r8_warning_declaration_leaves_stale",
      "r8_stale_warning",
      "r8_warning",
      "warning",
      "condition"
    )
  )
  expect_identical(w$code, "declaration_leaves_stale")
  expect_identical(
    conditionMessage(w),
    paste0(
      "`a::Q` and `a::R` are out of date, since `a::P` was declared again. [declaration_leaves_stale]\n",
      "  Suggestion: declare them again, parents before children"
    )
  )
  expect_identical(
    w$suggestions,
    list(list(
      text = "declare them again, parents before children",
      gloss = "declare them again, parents before children"
    ))
  )
  expect_null(w$expected)
  expect_null(w$received)
  # The severity of a key is the catalog's.
  e <- tryCatch(
    r8_warn("unknown_column", name = "a", fields = "b"),
    error = identity
  )
  expect_identical(e[["code"]], "internal")
  expect_identical(
    e[["cause"]][["headline"]],
    "the message `unknown_column` is an error, which the host raises as a warning"
  )
})


test_that("an optional text is none for NULL, NA, and an empty string", {
  # A compiled error without a code takes its key as its code.
  for (code in list(NULL, NA, NA_character_, "")) {
    expect_identical(
      r8_message(
        "compiled_error",
        list(message = "boom", code = code),
        "error"
      )[["code"]],
      "compiled_error"
    )
  }
  expect_identical(
    r8_message(
      "compiled_error",
      list(message = "boom", code = "parse_failed"),
      "error"
    )[["code"]],
    "parse_failed"
  )
})

test_that("a message that the core refuses is an internal error naming the refusal", {
  # The same key, facts, and severity that the core accepts, then each refusal:
  # a fact of another form, a key outside the catalog, another severity,
  # numbers given for strings, and a missing logical given for a flag.
  expect_identical(
    r8_message("compiled_error", list(message = "boom", code = NULL), "error")[[
      "code"
    ]],
    "compiled_error"
  )
  refused <- list(
    r8_message(
      "compiled_error",
      list(message = "boom", code = c("a", "b")),
      "error"
    ),
    r8_message("no_such_message", list(), "error"),
    r8_message(
      "compiled_error",
      list(message = "boom", code = NULL),
      "warning"
    ),
    r8_message("unknown_column", list(name = "a", fields = 1:2), "error"),
    r8_message(
      "internal_companion",
      list(qname = "demo::f", plan = NA),
      "error"
    )
  )
  keys <- c(
    "compiled_error",
    "no_such_message",
    "compiled_error",
    "unknown_column",
    "internal_companion"
  )
  causes <- c(
    "the fact `code` of the message `compiled_error` holds 2 values",
    "the catalog holds no message of the key `no_such_message`",
    "the message `compiled_error` is an error, which the host raises as a warning",
    "the fact `fields` of the message `unknown_column` holds values other than strings",
    "the fact `plan` of the message `internal_companion` is not one logical value"
  )
  for (i in seq_along(refused)) {
    r <- refused[[i]]
    expect_identical(r[["code"]], "internal")
    expect_identical(r[["severity"]], "error")
    expect_identical(
      r[["headline"]],
      paste0("R8 failed while checking the message `", keys[[i]], "`.")
    )
    expect_identical(r[["cause"]][["headline"]], causes[[i]])
  }
  # R raises the refusal as an error of its code, through `r8_warn()` too.
  e <- tryCatch(r8_warn("no_such_message"), condition = identity)
  expect_s3_class(e, "r8_internal_error")
  expect_identical(e[["code"]], "internal")
})

test_that("the failure of a companion of R8's functions names the function", {
  text <- function(key, ...) {
    r <- r8_message(key, list(...), "error")
    expect_identical(r[["code"]], "internal")
    r[["message"]]
  }
  expect_match(
    text("internal_companion_returned", qname = "r8filter", plan = FALSE),
    "R8 failed while checking the dry run of `r8filter()`.",
    fixed = TRUE
  )
  expect_match(
    text("internal_companion_language", qname = "R8::filter"),
    "R8 failed while checking the companion of `r8filter()`.",
    fixed = TRUE
  )
})

test_that("a failure of R8's C code is the core's internal record", {
  e <- expect_error(
    .Call(R8:::.r8_c_fields, 1, NULL),
    class = "r8_internal_error"
  )
  expect_identical(e$code, "internal")
  expect_match(
    conditionMessage(e),
    "R8 failed while checking the arguments of its C function `r8_c_fields()`. [internal]",
    fixed = TRUE
  )
  e <- expect_error(
    .Call(R8:::.r8_c_fields, list(1), 2L),
    class = "r8_internal_error"
  )
  expect_identical(e$code, "internal")
})

test_that("the problems of a value read from another object are an internal failure", {
  # `NULL` holds no problems; another object holds none to read, which the
  # record of a value's problems and the binding's two readers refuse.
  expect_identical(.Call(R8:::wrap__r8_value_error_codes, NULL), character())
  r <- r8_message("value_problems", list(errors = 1), "error")
  expect_identical(r[["code"]], "internal")
  expect_identical(
    r[["cause"]][["headline"]],
    "the object read holds no problems of a value"
  )
  headline <- "R8 failed while checking the problems of a value that its binding holds."
  expect_error(
    .Call(R8:::wrap__r8_value_error_codes, 1),
    headline,
    fixed = TRUE
  )
  expect_error(
    .Call(R8:::wrap__r8_value_errors_frame, "a", list()),
    headline,
    fixed = TRUE
  )
  # A fact read as a flag is one `TRUE` or `FALSE`: a missing logical is
  # refused.
  expect_error(
    .Call(R8:::wrap__r8_value_errors_frame, NULL, list(input_hints = NA)),
    "the fact `input_hints` of the message `r8_value_errors_frame` is not one logical value",
    fixed = TRUE
  )
})

test_that("an index, an expression, and an altered object name what is at fault", {
  x <- Raven(weight = c(70, 80), height = c(1.7, 0), sex = c("f", "m"))
  # An index names its argument and the element at fault.
  e <- tryCatch(x[3, ], error = identity)
  expect_s3_class(e, "r8_argument_error")
  expect_identical(
    conditionMessage(e),
    paste0(
      "`i` asks for row 3; the table has 2 rows. [index_out_of_range]\n",
      "    Expected: whole positions from 1 to 2, or from -2 to -1\n",
      "    Received: 3"
    )
  )
  # A column asked for twice fails the declared type of `columns`, distinct
  # strings.
  e <- tryCatch(r8select(x, c("sex", "weight", "sex")), error = identity)
  expect_identical(e$code, "value_problems_argument")
  expect_match(
    conditionMessage(e),
    "`columns`: 1 value at `columns[3]` [not_unique]",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "  Expected: a value that no other element holds",
    fixed = TRUE
  )
  # An expression that does not fit the columns names each problem, the
  # nearest column, and val() of a variable of the caller.
  e <- tryCatch(r8set(x, list(bmi = calc(wieght / height^2))), error = identity)
  expect_s3_class(e, c("r8_error_expression_problems", "r8_argument_error"))
  expect_identical(
    conditionMessage(e),
    paste0(
      "`bmi` cannot be computed: the table has no column `wieght`. [expression_problems]\n",
      "    Expected: a column of the table: `weight`, `height`, `sex`\n",
      "    Received: `wieght`\n",
      "  Suggestion: use `weight`, whose name is nearest;\n",
      "              val(wieght) reads a variable of the caller named `wieght`"
    )
  )
  expect_identical(e$problems$code, "rule_field")
  expect_identical(e$problems$where, "bmi")
  # A calculation that is NaN in a row is stored, and the message names the cause.
  m <- expect_message(
    y <- r8set(x, list(ratio = calc(log(height - weight)))),
    class = "r8_info_calculation_nan"
  )
  expect_s3_class(m, "r8_cost")
  expect_identical(m[["function_name"]], "R8::set")
  expect_identical(
    conditionMessage(m),
    paste0(
      "`ratio` is NaN in 2 of 2 rows, first in row 1: the logarithm of a negative number. [calculation_nan]\n",
      "  Suggestion: to give a missing value instead, write ",
      "`if (height - weight < 0L) NA else log(height - weight)`\n"
    )
  )
  # An expression that fits and has no value in a row names the cause.
  e <- tryCatch(
    r8set(x, list(bmi = calc(1L %/% as_integer(round(height))))),
    error = identity
  )
  expect_s3_class(e, c("r8_error_expression_no_value", "r8_value_error"))
  expect_identical(
    conditionMessage(e),
    paste0(
      "`bmi` has no value in 1 row. [expression_no_value]\n",
      "    Expected: a value in every row\n",
      "    Received: the division of an integer by 0 in row 2\n",
      "  Suggestion: to give a missing value in place of the division of an integer by 0, ",
      "write `if (as_integer(round(height)) == 0L) NA else 1L %/% as_integer(round(height))`"
    )
  )
  # In a summary, the group is named by its keys.
  e <- tryCatch(
    r8summarize(
      x,
      list(r = calc(1L %/% as_integer(round(sum(height))))),
      by = "sex"
    ),
    error = identity
  )
  expect_match(conditionMessage(e), "in the group `sex` = \"m\"", fixed = TRUE)
  # A field of a value is read by name; the record is an argument error.
  declare_in("msgindex", {
    P <- new_struct("P", fields = list(age = type_integer()))
    p <- P(age = 1L)
    e <- tryCatch(p[[1]], error = identity)
    expect_s3_class(e, c("r8_error_not_by_name", "r8_argument_error"))
    expect_match(
      conditionMessage(e),
      "write p[[\"age\"]]: field 1 is `age`",
      fixed = TRUE
    )
  })
  # A calc() altered by hand does not read.
  f <- calc(weight + 1)
  bad <- structure(list(expr = list(nope = 1)), class = class(f))
  e <- tryCatch(r8set(x, list(w = bad)), error = identity)
  expect_s3_class(e, c("r8_error_object_altered", "r8_value_error"))
  e <- tryCatch(r8map(x, bad, by = "sex"), error = identity)
  expect_s3_class(e, c("r8_error_object_altered", "r8_value_error"))
})


test_that("a call that no method serves names each argument that no method takes", {
  e <- tryCatch(r8map(iris, identity), error = identity)
  expect_s3_class(e, c("r8_error_method_missing", "r8_dispatch_error"))
  m <- conditionMessage(e)
  has <- function(text) expect_match(m, text, fixed = TRUE)
  has(
    "`x` must be an R8 table, a list, or a logical, integer, double, or character vector, not a data frame; `f` must be a calc() or a typed function, not a function without declared types. [method_missing]"
  )
  has("r8to_raven(iris) makes a raven, an R8 table, of a data frame")
  has("new_function() declares a typed function")
  has("calc() writes an expression over a table's columns")
})

test_that("a call that no method serves states what the argument that differs must be", {
  e <- tryCatch(r8map(as.list(1:3), mean), error = identity)
  expect_s3_class(e, c("r8_error_method_missing", "r8_dispatch_error"))
  expect_match(
    conditionMessage(e),
    "`f` must be a typed function, not a function without declared types. [method_missing]",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "new_function() declares a typed function",
    fixed = TRUE
  )
  # Data names the function host-neutrally, as `function_name` does.
  expect_identical(e$generic, "R8::map")
  expect_identical(e$function_name, "R8::map")
  # A matrix reaches no method for vectors.
  declare_in("msgmiss", {
    sq <- new_function(
      "sq",
      function(x = arg(type_double())) x^2,
      return_type = type_double()
    )
    e <- tryCatch(r8map(diag(2), sq), error = identity)
    expect_s3_class(e, "r8_error_method_missing")
    expect_match(
      conditionMessage(e),
      ", not a double matrix. [method_missing]",
      fixed = TRUE
    )
  })
})

test_that("a suggestion of a value's problems is a call with the user's arguments", {
  refuses <- function(call, key) {
    expect_error(call, class = paste0("r8_error_", key))
  }
  called <- function(call, key) {
    s <- r8diagnostic(refuses(call, key))[["suggestions"]]
    calls <- vapply(s, `[[`, "", "call")
    calls[!is.na(calls)][[1L]]
  }
  Dose <- declare_in("closings", {
    new_table_type("Dose", columns = list(w = column(type_double())))
  })
  kept <- list(tbl = Raven(k = 1:2, w = c(1, 2)), dose = Dose(w = c(1, 2)))
  arg <- "value_problems_argument"
  # The replacement of a column, of the table's own type and of a declared one.
  expect_identical(
    called(r8set(kept$tbl, list(k = c("a", "b"))), "value_problems"),
    "r8set(kept$tbl, list(k = value), types = list(k = type_character()))"
  )
  expect_identical(
    called(r8set(kept$dose, list(w = c("a", "b"))), "value_problems"),
    "r8set(r8to_raven(kept$dose), list(w = value), types = list(w = type_character()))"
  )
  # An assignment writes its object as `x`, for which R holds `*tmp*`.
  expect_identical(
    called(kept$tbl$k <- c("a", "b"), "value_problems"),
    "r8set(x, list(k = value), types = list(k = type_character()))"
  )
  expect_identical(
    called(r8summarize(kept$tbl, calcs(n()), by = calc(n())), arg),
    "r8summarize(kept$tbl, calcs(n = n()), by = \"ward\")"
  )
  # The call runs as it is written.
  d <- list(cars = mtcars[1:2, 1:2])
  s <- called(
    r8to_raven(d$cars, rownames_to = "car", drop_rownames = TRUE),
    arg
  )
  expect_identical(s, "r8to_raven(d$cars, rownames_to = \"car\")")
  expect_identical(eval(str2lang(s))[["car"]], rownames(d$cars))
  e <- refuses(r8sort(kept$tbl, 2), arg)
  s <- "by = \"w\""
  expect_match(
    conditionMessage(e),
    paste("Suggestion: position 2 is the column `w`:", s),
    fixed = TRUE
  )
  expect_identical(eval(str2lang(s)), "w")
  expect_identical(
    called(r8sort(kept$tbl, "w", n_threads = -1L), arg),
    "options(r8.n_threads = 2L)"
  )
})

test_that("a message writes the user's arguments, whatever refusals came before it", {
  visits <- Raven(patient_id = c(1L, 2L), sbp = c(120, 118))
  patients <- Raven(patient_id = c(1L, 3L), age = c(40, 50))
  said <- function(call) {
    command_end()
    m <- expect_message(eval(call), class = "r8_default")
    m[["suggestions"]][[1L]][["call"]]
  }
  joined <- quote(r8join(visits, patients))
  text <- "r8join(visits, y = patients, by = \"patient_id\")"
  expect_identical(said(joined), text)
  # The frames of refused calls end by a jump; R gives their memory to the
  # frames of later calls.
  for (i in seq_len(2000L)) {
    try(r8sort(visits, "sbpp"), silent = TRUE)
  }
  gc()
  for (i in seq_len(20L)) {
    expect_identical(said(joined), text)
  }
  # A call inside another function writes the arguments of that function's
  # code, and a call by do.call() writes no table that it holds.
  joins <- function(a, b) r8join(a, b)
  expect_identical(
    said(quote(joins(visits, patients))),
    "r8join(a, y = b, by = \"patient_id\")"
  )
  expect_identical(
    said(quote(do.call(r8join, list(visits, patients)))),
    "r8join(x, y = y, by = \"patient_id\")"
  )
  # So does a call that writes more than 50 values.
  long <- bquote(r8join(
    Raven(patient_id = .(as.call(c(quote(c), 1:200)))),
    patients
  ))
  expect_identical(
    said(long),
    "r8join(x, y = patients, by = \"patient_id\")"
  )
  # An assignment gives the function R's own variable `*tmp*`.
  e <- tryCatch(visits$weight <- 1:2, error = identity)
  expect_match(conditionMessage(e), "r8set(x, values", fixed = TRUE)
})

test_that("an argument that is no R8 table reads the same in a plain and a typed export", {
  plain <- expect_error(r8columns(iris), class = "r8_error_not_r8_table")
  expect_identical(
    conditionMessage(plain),
    paste0(
      "`x` must be an R8 table, not a data frame of 150 rows and 5 columns. [not_r8_table]\n",
      "    Expected: an R8 table\n",
      "    Received: a data frame of 150 rows and 5 columns\n",
      "  Suggestion: r8to_raven(iris) makes a raven, an R8 table, of a data frame"
    )
  )
  typed <- expect_error(r8select(iris, "a"), class = "r8_error_not_r8_table")
  expect_identical(conditionMessage(typed), conditionMessage(plain))
  expect_s3_class(typed, "r8_type_error")
  # The typed refusal keeps the problem of the argument's check.
  expect_identical(typed[["problems"]][["code"]], "not_implementor")
  expect_identical(typed[["problems"]][["path"]], "/x")
})

test_that("a message shows the styles of its parts where R8's messages show styles", {
  condition_of <- function(expr) tryCatch(expr, error = identity)
  sgr <- "\033\\[[0-9;]*m"
  strip <- function(x) gsub(sgr, "", x)
  dat <- r8to_raven(iris)
  plain <- conditionMessage(condition_of(dat[["Species2"]]))
  # A session that is not interactive shows plain text.
  expect_false(grepl("\033", plain, fixed = TRUE))
  styled <- with_opts(
    list(r8.output_type = "ansi"),
    conditionMessage(condition_of(dat[["Species2"]]))
  )
  # The styles add no character to the text.
  expect_identical(strip(styled), plain)
  # The headline and the labels Expected and Received are bold, the label
  # Suggestion is bold and orange, a name in backticks is teal, and the code
  # takes the color of the severity.
  expect_match(
    styled,
    "\033[1m is not a column of the table.\033[0m",
    fixed = TRUE
  )
  expect_match(styled, "\033[1mExpected:\033[0m", fixed = TRUE)
  expect_match(styled, "\033[1mReceived:\033[0m", fixed = TRUE)
  expect_match(styled, "\033\\[1;38;[0-9;]+mSuggestion:\033\\[0m")
  name <- regmatches(styled, regexpr(paste0(sgr, "`Species`"), styled))
  expect_length(name, 1L)
  code_style <- function(x, code) {
    m <- regmatches(x, regexpr(paste0(sgr, "\\[", code, "\\]"), x))
    sub("\\[[a-z_]+\\]$", "", m)
  }
  error <- code_style(styled, "unknown_column")
  warn <- with_opts(
    list(r8.output_type = "ansi"),
    conditionMessage(r8_condition(r8_message(
      "warn_package_leaves_stale",
      list(pkg = "pa", stale = "pb::B", owners = "pb"),
      "warning"
    )))
  )
  info <- with_opts(
    list(r8.output_type = "ansi"),
    conditionMessage(r8_condition(r8_message(
      "info_print_implemented",
      list(type_name = "demo::P"),
      "info"
    )))
  )
  warning_code <- code_style(warn, "package_leaves_stale")
  info_code <- code_style(info, "print_implemented")
  teal <- sub("`.*", "", name)
  expect_length(unique(c(error, warning_code, info_code, teal)), 4L)
  # The line of a message of progress: the timestamp and the caller are gray.
  at <- "2026-12-10 10:00:00"
  text <- "2 columns `a` and `b` read."
  line <- r8_message_line(
    at,
    text,
    "R8::read_table",
    list(theme = NULL, depth = "256")
  )
  expect_identical(
    strip(line),
    r8_message_line(at, text, "R8::read_table", NULL)
  )
  expect_match(line, "^\033\\[38;5;[0-9]+m2026-12-10 10:00:00\033\\[0m ")
  # A setting that R8 refuses leaves the message plain, and the condition
  # keeps its class.
  e <- with_opts(
    list(r8.output_type = "rtf"),
    condition_of(dat[["Species2"]])
  )
  expect_s3_class(e, "r8_error_unknown_column")
  expect_identical(conditionMessage(e), plain)
  expect_identical(
    with_opts(
      list(r8.output_type = "plain"),
      conditionMessage(condition_of(dat[["Species2"]]))
    ),
    plain
  )
})

scenario(
  "A26",
  "a vector given for a field of one value is refused with the type of a vector",
  situation = "A user declares `Visit` with a field `dose` of `type_double(min = 0)`, as for one dose, and constructs a value with three doses.",
  risk = "The refusal states that the field takes one value and leaves the user to find how a field of several values is declared.",
  result = "The construction is refused with `scalar_length` at `/dose`, and the suggestion names the declaration of several values, `type_vec(type_double(min = 0))`.",
  code = {
    Visit <- new_struct(
      "MessagesVisit",
      fields = list(dose = type_double(min = 0))
    )
    e <- expect_error(
      Visit(dose = c(1, 2, 3)),
      class = "r8_error_value_problems"
    )
    expect_identical(e$problems$code, "scalar_length")
    expect_identical(e$problems$path, "/dose")
    expect_match(
      conditionMessage(e),
      "Suggestion: declare `dose` as type_vec(type_double(min = 0)) for several values",
      fixed = TRUE
    )
  }
)

test_that("a value with more problems than a validation lists states their number in the headline", {
  declare_in("msglimit", {
    Positive <- new_struct(
      "Positive",
      fields = list(x = type_vec(type_double(min = 0)))
    )
    e <- tryCatch(Positive(x = -as.double(1:300)), error = identity)
    m <- conditionMessage(e)
    expect_match(
      m,
      "`msglimit::Positive` has 300 problems; the first 100 are listed: 100 invalid values. [value_problems]\n",
      fixed = TRUE
    )
    expect_match(m, "100 values at `x[1]`, `x[2]`", fixed = TRUE)
    expect_no_match(m, "are listed\n", fixed = TRUE)
  })
})

test_that("every violation of a rule past the limit is counted in the headline", {
  declare_in("msglimit", {
    Ruled <- new_table_type(
      "Ruled",
      columns = list(a = type_double()),
      rules = list(rule(a > 0, id = "POS"))
    )
    e <- tryCatch(Ruled(a = -as.double(1:300)), error = identity)
    expect_match(
      conditionMessage(e),
      "`msglimit::Ruled` has 300 problems; the first 100 are listed: 100 rule violations.",
      fixed = TRUE
    )
    Twice <- new_table_type(
      "Twice",
      columns = list(a = type_double()),
      rules = list(rule(a > 0, id = "POS"), rule(a > -1, id = "ABOVE"))
    )
    e <- tryCatch(Twice(a = -as.double(2:301)), error = identity)
    expect_match(
      conditionMessage(e),
      "`msglimit::Twice` has 600 problems; the first 100 are listed: 100 rule violations.",
      fixed = TRUE
    )
    Each <- new_struct(
      "Each",
      fields = list(x = type_vec(type_double())),
      rules = list(rule(all(x, .x > 0), id = "POS"))
    )
    e <- tryCatch(Each(x = -as.double(1:1500)), error = identity)
    expect_match(
      conditionMessage(e),
      "`msglimit::Each` has 1,500 problems; the first 100 are listed: 100 rule violations.",
      fixed = TRUE
    )
    every <- new_function(
      "every",
      function(x = arg(type_vec(type_double()))) x,
      rules = list(rule(all(x, .x > 0), id = "POS"))
    )
    e <- tryCatch(every(-as.double(1:300)), error = identity)
    expect_match(
      conditionMessage(e),
      "The call has 300 problems; the first 100 are listed: 100 rule violations.",
      fixed = TRUE
    )
  })
})

test_that("a table's columns of another kind are invalid columns in the headline", {
  declare_in("msgcolumns", {
    W <- new_table_type(
      "W",
      columns = list(a = type_double(), b = type_double())
    )
    e <- tryCatch(W(a = c("x", "y"), b = c("x", "y")), error = identity)
    expect_match(
      conditionMessage(e),
      "`msgcolumns::W` has 2 invalid columns. [value_problems]",
      fixed = TRUE
    )
  })
})

test_that("a message states what a value must be, and shows what was given", {
  # The lines of the refusal of `expr` that name its problem: those after the
  # headline.
  lines_of <- function(expr) {
    e <- expect_error(expr, class = "r8_error")
    strsplit(conditionMessage(e), "\n", fixed = TRUE)[[1L]][-1L]
  }
  column <- "a logical, integer, double, or character vector, a factor, a Date, a POSIXct, or a date-time without a time zone (r8as_civil())"
  expect_identical(
    lines_of(Raven(stay = as.difftime(3, units = "days"))),
    c(
      "  `stay` [column_type]",
      paste0(
        "    Column `stay` must be ",
        column,
        ", not an object of class `difftime`."
      ),
      "  Suggestion: as.numeric(stay, units = \"hours\") gives numbers, and r8set(unit = ) then records their unit"
    )
  )
  zone <- "America/New_York"
  expect_identical(
    lines_of(r8as_instant(r8as_civil("2026-03-08 02:30:00"), zone = zone)),
    c(
      "    Expected: times that the clocks of America/New_York show once",
      "    Received: 2026-03-08 02:30:00 at `x[1]`"
    )
  )
  expect_identical(
    lines_of(r8summarize(Raven(age = c(1, 2)), calcs(a = age))),
    c(
      "  Suggestion: `r8set()` computes a column with a value for every row"
    )
  )
  declare_in("msgmust", {
    Doses <- new_struct(
      "Doses",
      fields = list(doses = type_table(columns = list(d = type_double())))
    )
    # A type object given for a table is named.
    expect_identical(
      lines_of(Doses(doses = Raven)),
      c(
        "  `doses` [type_mismatch]",
        "    Expected: a data frame",
        "    Received: the R8 type `R8::Raven`"
      )
    )
    ruled <- r8to_raven(data.frame(d = 1), rules = list(rule(d > 0)))
    expect_identical(
      lines_of(Doses(doses = ruled)),
      c(
        "  `doses` [table_field_metadata]",
        "    `doses` must hold columns alone, not a raven with a rule: the field stores a data frame.",
        "  Suggestion: r8to_data_frame(x) gives the columns alone; to keep the rule, declare the field as a table type that has the rule"
      )
    )
    Resampler <- new_enum(
      "Resampler",
      variants = list(
        KFold = variant(fields = list(n = type_integer())),
        Bootstrap = variant()
      )
    )
    Search <- new_struct(
      "Search",
      fields = list(k = type_double(), by = Resampler),
      rules = list(rule(k == 1, when = is_variant(by, "Bootstrap")))
    )
    expect_identical(
      lines_of(Search(k = 0.8, by = Resampler@Bootstrap))[[3L]],
      "    Received: k = 0.8, by = Bootstrap"
    )
    Folds <- new_struct(
      "Folds",
      fields = list(train = type_vec(type_vec(type_integer()))),
      rules = list(rule(all(train, \(fold) all(fold, .x > 5))))
    )
    expect_identical(
      lines_of(Folds(train = list(c(6L, 7L), c(8L, 4L)))),
      c(
        "  rule 1: 1 value at `train[[2]][2]` [rule_violation]",
        "    Expected: all(train, \\(fold) all(fold, .x > 5))",
        "    Received: 4"
      )
    )
  })
})

test_that("a refusal names the side, the way to a value, and the document's writer", {
  said <- function(expr) {
    conditionMessage(expect_error(expr, class = "r8_error"))
  }
  has <- function(text, part) expect_match(text, part, fixed = TRUE)
  declare_in("msgways", {
    r <- Raven(id = c("a", "b"), age = c(30, 41))
    has(
      said(r8filter(r, rule(id >= 2))),
      "`id >= 2` must compare two numbers, two dates, or two date-times: `id` is a string, and `2` is a number."
    )
    # A data frame given for a table.
    twice <- new_function(
      "twice",
      function(x = arg(type_double())) 2 * x,
      return_type = type_double()
    )
    m <- said(r8map(data.frame(a = 1), twice))
    has(
      m,
      "`x` must be an R8 table, a list, or a logical, integer, double, or character vector, not a data frame. [method_missing]"
    )
    has(
      m,
      "r8to_raven(data.frame(a = 1)) makes a raven, an R8 table, of a data frame"
    )
    # A type of a package: its variants, its constructor, or its conversions.
    Resampler <- new_enum(
      "Resampler",
      variants = list(KFold = variant(fields = list(n = type_integer())))
    )
    Size <- new_struct("Size", fields = list(n = type_integer()))
    has(
      said(r8convert(5, Resampler)),
      "Suggestion: make a `msgways::Resampler` with one of its variants, such as `Resampler@KFold`"
    )
    has(
      said(r8convert(5, Size)),
      "Suggestion: make a `msgways::Size` with its constructor, `Size(...)`"
    )
    for (from in list("list", type_vec(type_character()))) {
      impl(
        From(from),
        target = Size,
        methods = list(from = function(x) Size(n = length(x)))
      )
    }
    has(
      said(r8convert(5, Size)),
      "Suggestion: a `msgways::Size` converts from a list or a character vector"
    )
    expect_message(
      r8set(r, list(age = 1:2)),
      "Converted 1 column of the table. [converted]",
      fixed = TRUE
    )
    # A document without its type and versions: one suggestion.
    m <- said(r8from_json(Size, "{}"))
    way <- "r8to_json(x) writes a document that r8from_json() reads"
    expect_length(gregexpr(way, m, fixed = TRUE)[[1L]], 1L)
    has(m, way)
    # A default of one value names no element; one of several names it.
    low <- function(type, default) {
      said(new_struct("Low", fields = list(v = field(type, default = default))))
    }
    one <- low(type_factor(c("a", "c")), "b")
    has(
      one,
      "- the default of `v` must be one of the levels \"a\" or \"c\", not \"b\" [default_invalid]"
    )
    # A vector and a list of its elements name the element alike.
    at <- "- element `[[2]]` of the default of `v` must be at least 1, not 0 [default_invalid]"
    for (default in list(c(1L, 0L), list(1L, 0L))) {
      has(low(type_vec(type_integer(min = 1)), default), at)
    }
    has(
      low(type_vec(type_double(), unique = TRUE), c(1, 2, 1)),
      "must hold each value once; 1 appears more than once, first again at `[[3]]`"
    )
    # A requirement of the elements together is of the value that holds them.
    twice <- low(type_btree_map(type_double()), list(a = 1, a = 2))
    has(
      twice,
      "- the default of `v` must have distinct names; two elements are named `a` ["
    )
    twice <- low(type_index_map(type_double()), list(a = 1, a = 2))
    has(
      twice,
      "must have distinct names; `names(v)[2]` repeats `names(v)[1]` ["
    )
    named <- low(type_btree_map(type_double()), list(a = 1, 2))
    has(named, "- the default of `v` must have a name for every element [")
    tall <- low(type_matrix(type = type_double(), nrow = 1), matrix(c(1, 2)))
    has(tall, "- the default of `v` must have 1 row, as declared, not 2 [")
    turned <- low(
      type_array(type = type_double(), dim = c(1, 2)),
      array(1, c(2, 1))
    )
    has(
      turned,
      "- the default of `v` must have the shape [1, 2], as declared, not [2, 1] ["
    )
    # A type whose values no declaration holds: the default is left out.
    fit <- structure(list(), class = "lm")
    tab <- type_table(columns = list(a = type_double()))
    no_table <- paste0(
      "- the field `v` must have no default, because its type is `type_table(...)`; ",
      "leave `default` out, and give the table when the struct is built, ",
      "or declare it as `optional(type_table(...))`, whose default is `NULL` ["
    )
    has(low(tab, data.frame(a = 1)), no_table)
    no_object <- paste0(
      "- the field `v` must have no default, because its type is `host_class(\"lm\")`; ",
      "declare it as `optional(host_class(\"lm\"))`, leave `default` out, ",
      "and give the object when the struct is built ["
    )
    has(low(host_class("lm"), fit), no_object)
    # The suggested call keeps the package and the system of the class.
    for (system in c("s3", "s4", "s7")) {
      of <- host_class("Fit", package = "pk", system = system)
      as_s <- if (system == "s3") "" else sprintf(', system = "%s"', system)
      has(
        said(new_struct("Low", fields = list(v = of))),
        sprintf(
          'must be declared as `optional(host_class("Fit", package = "pk"%s))`',
          as_s
        )
      )
    }
    # The declarations that the two messages suggest.
    kept <- new_struct(
      "Kept",
      fields = list(v = optional(host_class("lm")), t = optional(tab))
    )
    expect_null(kept()[["v"]])
    expect_null(kept()[["t"]])
    expect_identical(kept(v = fit)[["v"]], fit)
    has(
      low(optional(host_class("lm")), fit),
      "- the field `v` must have no default other than `NULL`, because its type is `optional(host_class(\"lm\"))`; leave `default` out, "
    )
    has(
      low(type_vec(tab), list(data.frame(a = 1))),
      "- the default of `v` must hold no table; leave `default` out, "
    )
    has(
      said(new_struct("Child", extends = kept, defaults = list(v = fit))),
      "; leave `v` out of `defaults`, and give the object when the struct is built ["
    )
    has(
      said(new_enum(
        "E",
        variants = list(
          X = variant(
            fields = list(v = field(tab, default = data.frame(a = 1)))
          )
        )
      )),
      ", and give the table when the variant is built, "
    )
    has(
      said(new_table_type(
        "T",
        columns = list(v = column(host_class("lm"), default = 1))
      )),
      "or a factor type, such as type_factor(levels = c(\"a\", \"b\")), not `host_class(\"lm\")` ["
    )
    has(
      low(type_semi_structured(), list(`$integer` = 1)),
      "- the default of `v` must not be a list whose only name is `$integer`, which R8 keeps for its own use when it writes JSON; give the element another name ["
    )
    # A parameter states the same of its type; another expression is written
    # in the body, by the missing value that the type admits.
    of_n <- function(call) {
      f <- eval(call("function", as.pairlist(list(n = call)), quote(n)))
      said(new_function("f", f))
    }
    for (default in list(1, quote(data.frame(a = 1)))) {
      has(
        of_n(bquote(arg(
          type_table(columns = list(a = type_double())),
          .(default)
        ))),
        paste0(
          "- the parameter `n` must have no default, because its type is `type_table(...)`; ",
          "leave the default out, and give the table when the function is called, ",
          "or declare it as `optional(type_table(...))`, whose default is `NULL` ["
        )
      )
    }
    has(
      of_n(quote(arg(host_class("lm"), 1))),
      "or declare it as `optional(host_class(\"lm\"))`, whose default is `NULL` ["
    )
    has(
      of_n(quote(arg(optional(host_class("lm")), 1))),
      "- the parameter `n` must have no default other than `NULL`, "
    )
    left_out <- new_function("left_out", function(n = arg(optional(tab))) n)
    expect_null(left_out())
    has(
      of_n(quote(arg(type_double(), sqrt(2)))),
      paste0(
        "- the default of parameter `n` must be a constant, such as 1 or c(1, 2), ",
        "not the expression `sqrt(2)`; write `arg(type, NULL, description = \"...\")`, ",
        "and `if (is.null(n)) n <- sqrt(2)` in the body ["
      )
    )
    has(
      of_n(quote(arg(type_double(allow_missing = TRUE), sqrt(2)))),
      "write `arg(type, NA, description = \"...\")`, and `if (is.na(n)) n <- sqrt(2)` in the body ["
    )
    decided <- new_function(
      "decided",
      function(
        n = arg(
          type_double(allow_missing = TRUE),
          NA,
          description = "The root."
        )
      ) {
        if (is.na(n)) {
          n <- sqrt(2)
        }
        n
      }
    )
    expect_identical(decided(), sqrt(2))
    has(
      said(params(x, n = field(type_double()))),
      "must be a value, not `field(type_double())`, which declares a field; give the type in arg(), as in `n = arg(type_double())`."
    )
    # A host's class outside `optional()`: a field, a part, and a column.
    has(
      said(new_struct("Low", fields = list(v = host_class("lm")))),
      paste0(
        "- the field `v` must be declared as `optional(host_class(\"lm\"))`, ",
        "because JSON holds no such object: r8to_json() writes `null`, ",
        "and the field is `NULL` in a value read from it ["
      )
    )
    expect_match(r8to_json(kept(v = fit)), '"v":null', fixed = TRUE)
    expect_null(r8from_json(kept, r8to_json(kept(v = fit)))[["v"]])
    inside <- " must not hold `host_class(\"lm\")` inside another type; "
    has(
      said(new_struct("Low", fields = list(v = type_vec(host_class("lm"))))),
      paste0("- the type of `v`", inside)
    )
    has(
      said(new_function(
        "f",
        function(x) x,
        return_type = type_vec(host_class("lm"))
      )),
      paste0("- the return type", inside)
    )
    columns <- paste0(
      "- column `v` must have an atomic type, such as type_double(), or a factor type, ",
      "such as type_factor(levels = c(\"a\", \"b\")), not "
    )
    for (type in list(
      list(host_class("lm"), "`host_class(\"lm\")` ["),
      list(optional(host_class("lm")), "`optional(host_class(\"lm\"))` ["),
      list(tab, "`type_table(...)` ["),
      list(type_vec(type_double()), "`type_vec(type_double())` [")
    )) {
      told <- said(new_table_type("T", columns = list(v = type[[1L]])))
      has(told, paste0(columns, type[[2L]]))
      expect_no_match(told, "host_outside_option", fixed = TRUE)
    }
    # An argument of a few strings takes one of them exactly.
    stored <- function(x) {
      said(new_struct("Low", fields = list(v = type_double()), storage = x))
    }
    has(stored("ru"), '`storage` must be one of "r" or "rust", not "ru".')
    has(stored(1), "`storage` must be a string, not a numeric vector.")
    has(stored(NA), "`storage` must be a string, not NA.")
    two <- stored(c("r", "rust"))
    has(two, "`storage` must be one value, not length 2.")
    has(two, "Received: length 2")
    has(stored(NULL), '`storage` must be one of "r" or "rust", not NULL.')
    expect_no_match(two, "type_vec", fixed = TRUE)
    has(
      said(new_enum("E", variants = list(X = variant()), storage = "x")),
      '`storage` must be one of "r" or "rust", not "x".'
    )
    has(said(host_class("lm", system = "S3")), "`system` must be one of ")
    has(
      said(format(
        r8explain(r8summarize(r, list(n = calc(sum(age))))),
        form = "x"
      )),
      '`form` must be one of "text" or "mermaid", not "x".'
    )
    # A free-form value and the value of an extension read alike.
    notes <- low(type_semi_structured(), list(k = c(1, 2)))
    has(
      notes,
      "- element `[[\"k\"]]` of the default of `v` must be NULL, a list, "
    )
    has(
      notes,
      ", not a vector of 2 numbers; give `[[\"k\"]]` as a list of its items, with `as.list()`"
    )
    extended <- said(new_struct(
      "Low",
      fields = list(
        v = field(type_double(), extensions = list("a:b" = list(k = Inf)))
      )
    ))
    has(
      extended,
      "- field `v`: element `[[\"k\"]]` of the value of extension `a:b` must be NULL, a list, "
    )
    has(extended, ", not Inf [extension_value_invalid]")
  })
})
