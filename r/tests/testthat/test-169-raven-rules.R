# test-169-raven-rules.R
# ::R8::
# 2026- EDG rtemis.org

# A raven's own rules: `r8to_raven(rules = )` sets them, in place of those
# that the table has, and every write, `r8set()`, and
# conversion checks the rows against them. A rule that fails its check against
# the columns, such as one that reads whole columns or a column the table
# lacks, is an invalid rule. Each refusal leaves the table as it was. A rename
# rewrites the rules that read a renamed column; a select, a drop, and an index
# of columns leave each rule that reads a column the result lacks, and a
# message of the class `r8_rules` names it. A table of a named type that
# becomes a raven keeps its column types, their facts, and its rules, and
# `r8rules()` gives the same list of rules for the value and the raven. The
# cases of the operation `set_rules` of the conformance corpus
# (`conformance/set_rules/`), which the crate's tests run too, set the rules of
# a table through `r8to_raven(rules = )`. A source package has no corpus, so
# that test skips outside the repository.
# spec: R8/class-system#a-tables-own-rules

# The codes of the problems of a refusal.
codes <- function(e) e[["problems"]][["code"]]

# Asserts that `expr`, which assigns to the variable `x` of the caller, is
# refused with the condition of `code`, and that `x` is unchanged; returns the
# condition.
refused <- function(x, expr, code = "value_problems") {
  env <- parent.frame()
  name <- deparse(substitute(x))
  before <- get(name, envir = env)
  e <- expect_error(
    eval(substitute(expr), env),
    class = paste0("r8_error_", code)
  )
  expect_identical(get(name, envir = env), before)
  invisible(e)
}

# The IDs of the rules of `x`, `""` for a rule without one.
rule_ids <- function(x) {
  rules <- r8rules(x)
  names(rules) %||% rep("", length(rules))
}

# A raven of blood pressures whose rule `PRESSURES` reads both columns.
pressures <- function() {
  r8to_raven(
    data.frame(
      sbp = c(120, 135, 128),
      dbp = c(80, 85, 90),
      arm = factor(c("a", "b", "a"))
    ),
    rules = list(PRESSURES = rule(dbp < sbp, description = "dbp is below sbp."))
  )
}

test_that("r8to_raven(rules = ) sets the rules and checks every row", {
  bp <- pressures()
  expect_s3_class(bp, "R8::Raven")
  expect_identical(rule_ids(bp), "PRESSURES")
  e <- expect_error(
    r8to_raven(
      data.frame(sbp = c(120, 80), dbp = c(80, 90)),
      rules = list(rule(dbp < sbp))
    ),
    class = "r8_error_value_problems"
  )
  expect_identical(codes(e), "rule_violation")
  expect_identical(e[["problems"]][["rule_index"]], 1L)
  expect_match(conditionMessage(e), "cross-column rule violation", fixed = TRUE)
  expect_match(conditionMessage(e), "rule 1: 1 value at row 2", fixed = TRUE)
  expect_length(r8rules(r8to_raven(data.frame(a = 1))), 0L)
  expect_identical(
    rule_ids(r8to_raven(data.frame(a = 1), rules = list())),
    character()
  )
})

test_that("a rule that fails its check against the columns is an invalid rule", {
  df <- data.frame(sbp = c(120, 135), dbp = c(80, 85), s = c("x", "y"))
  invalid <- function(rules, code) {
    e <- expect_error(
      r8to_raven(df, rules = rules),
      class = "r8_error_value_problems"
    )
    expect_identical(codes(e), code)
    expect_match(conditionMessage(e), "has 1 invalid rule.", fixed = TRUE)
    e
  }
  e <- invalid(list(rule(sbp > mean(sbp))), "rule_aggregate")
  expect_match(conditionMessage(e), "rule 1 [rule_aggregate]", fixed = TRUE)
  e <- invalid(list(rule(sbq > 0)), "rule_field")
  expect_match(conditionMessage(e), "the nearest column is `sbp`", fixed = TRUE)
  invalid(list(rule(s > 0)), "rule_type")
  invalid(list(rule(nchar(sbp) > 0)), "rule_type")
  e <- invalid(list(A = rule(sbp > 0), A = rule(dbp > 0)), "duplicate_rule")
  expect_match(conditionMessage(e), "rule `A` [duplicate_rule]", fixed = TRUE)
  e <- invalid(list(rule(sbp > 0), rule(sbp > 0)), "duplicate_rule")
  expect_match(conditionMessage(e), "repeats an earlier rule", fixed = TRUE)
  expect_error(
    r8to_raven(df, rules = rule(sbp > 0)),
    class = "r8_error_not_rules"
  )
})

test_that("a missing cell satisfies a rule as it does a declared rule", {
  Declared <- new_table_type(
    "Declared",
    columns = list(a = type_option(type_double())),
    rules = list(rule(a > 0))
  )
  df <- data.frame(a = c(1, NA))
  expect_identical(r8to_raven(df, rules = list(rule(a > 0)))$a, c(1, NA))
  expect_identical(r8convert(df, type = Declared)$a, c(1, NA))
  e <- expect_error(
    r8to_raven(df, rules = list(rule(!is.na(a)))),
    class = "r8_error_value_problems"
  )
  expect_identical(codes(e), "rule_violation")
})

test_that("rules given to a table that has rules replace them", {
  bp <- pressures()
  x <- r8to_raven(bp, rules = list(SYSTOLIC = rule(sbp > 0)))
  expect_identical(rule_ids(x), "SYSTOLIC")
  Ruled <- new_table_type(
    "Ruled",
    columns = list(a = type_double()),
    rules = list(rule(a > 0))
  )
  x <- r8to_raven(Ruled(a = 1), rules = list(BELOW = rule(a < 9)))
  expect_s3_class(x, "R8::Raven")
  expect_identical(rule_ids(x), "BELOW")
  x$a <- -1
  expect_identical(x$a, -1)
  # A table of a named type without rules takes them, as a raven.
  Plain <- new_table_type("Plain", columns = list(a = type_double()))
  x <- r8to_raven(Plain(a = 1), rules = list(POSITIVE = rule(a > 0)))
  expect_s3_class(x, "R8::Raven")
  expect_identical(rule_ids(x), "POSITIVE")
})

test_that("r8to_raven(rules = ) replaces the rules after it checks every row", {
  bp <- pressures()
  b2 <- r8to_raven(bp, rules = list(SYSTOLIC = rule(sbp < 200)))
  expect_identical(rule_ids(b2), "SYSTOLIC")
  b2$dbp <- c(150, 150, 150)
  refused(b2, b2$sbp <- c(250, 120, 120))
  none <- r8to_raven(bp, rules = list())
  expect_identical(rule_ids(none), character())
  none$dbp <- c(150, 150, 150)
  expect_identical(none$dbp, c(150, 150, 150))
  e <- refused(bp, bp <- r8to_raven(bp, rules = list(rule(sbp > 130))))
  expect_identical(codes(e), c("rule_violation", "rule_violation"))
  e <- refused(bp, bp <- r8to_raven(bp, rules = list(rule(sbp > mean(sbp)))))
  expect_identical(codes(e), "rule_aggregate")
  expect_identical(rule_ids(bp), "PRESSURES")
})

test_that("r8to_raven(rules = ) takes a list of rules", {
  bp <- pressures()
  expect_identical(
    rule_ids(r8to_raven(data.frame(a = 1), rules = list())),
    character()
  )
  Plain <- new_table_type("Plain", columns = list(a = type_double()))
  expect_s3_class(r8to_raven(Plain(a = 1), rules = list()), "R8::Raven")
  expect_error(
    r8to_raven(1:3, rules = list()),
    class = "r8_error_method_missing"
  )
  expect_error(
    r8to_raven(bp, rules = rule(sbp > 0)),
    class = "r8_error_not_rules"
  )
  expect_error(r8to_raven(bp, rules = list(1)), class = "r8_error_not_rule")
})

test_that("r8rules() gives a table's rules, one list for a value and its raven", {
  bp <- pressures()
  rs <- r8rules(bp)
  expect_identical(names(rs), "PRESSURES")
  expect_s3_class(rs[[1L]], "r8_rule")
  expect_identical(rs[[1L]][["description"]], "dbp is below sbp.")
  # r8to_raven(rules = ) takes the list; a rule without an ID is named "".
  more <- r8to_raven(bp, rules = c(rs, list(rule(sbp < 300))))
  expect_identical(names(r8rules(more)), c("PRESSURES", ""))
  expect_identical(
    r8rules(r8to_raven(bp, rules = r8rules(more))),
    r8rules(more)
  )
  # Without an ID among the rules, the list is unnamed; without rules, empty.
  plain <- r8to_raven(bp, rules = list(rule(sbp < 300), rule(dbp > 0)))
  expect_null(names(r8rules(plain)))
  expect_length(r8rules(plain), 2L)
  expect_identical(r8rules(r8to_raven(bp, rules = list())), list())
  expect_identical(r8rules(Raven(a = 1)), list())
  # A value of a named type gives its type's rules, as the raven made from it.
  Ruled <- new_table_type(
    "Ruled",
    columns = list(a = type_double()),
    rules = list(rule(a > 0, id = "POSITIVE"), rule(a < 9))
  )
  v <- Ruled(a = 1)
  expect_identical(names(r8rules(v)), c("POSITIVE", ""))
  expect_identical(r8rules(r8to_raven(v)), r8rules(v))
  Plain <- new_table_type("Plain", columns = list(a = type_double()))
  expect_identical(r8rules(Plain(a = 1)), list())
})

test_that("equality and the hash compare a raven's rules by their typed IR, in order", {
  bp <- pressures()
  plain <- r8to_raven(bp, rules = list())
  expect_false(r8equal(bp, plain))
  expect_false(identical(r8hash(bp), r8hash(plain)))
  # A constant's kind is part of a rule: `10` and `10L` give two rules.
  x <- data.frame(x = 1:3)
  a <- r8to_raven(x, rules = list(rule(x < 10)))
  b <- r8to_raven(x, rules = list(rule(x < 10L)))
  expect_false(r8equal(a, b))
  expect_false(identical(r8hash(a), r8hash(b)))
  expect_error(rbind(a, b), class = "r8_error_bind_rules")
  expect_identical(
    nrow(rbind(a, r8to_raven(x, rules = list(rule(x < 10))))),
    6L
  )
  # The order of the rules and each rule's description are part of the value.
  above <- rule(x > 0)
  below <- rule(x < 10)
  ab <- r8to_raven(x, rules = list(above, below))
  ba <- r8to_raven(x, rules = list(below, above))
  expect_false(r8equal(ab, ba))
  expect_false(identical(r8hash(ab), r8hash(ba)))
  said <- r8to_raven(
    x,
    rules = list(rule(x < 10, description = "x is below 10."))
  )
  expect_false(r8equal(a, said))
  expect_false(identical(r8hash(a), r8hash(said)))
})

test_that("a document holds a raven's rules in the form of the IR, and a read checks them", {
  bp <- pressures()
  json <- r8to_json(bp)
  expect_match(
    json,
    paste0(
      '"$rules":[{"id":"PRESSURES","invariant":{"<":[{"val":["dbp"]},',
      '{"val":["sbp"]}]},"description":"dbp is below sbp."}]'
    ),
    fixed = TRUE
  )
  back <- r8from_json(R8::Raven, json)
  expect_identical(rule_ids(back), "PRESSURES")
  expect_true(r8equal(back, bp))
  expect_identical(r8hash(back), r8hash(bp))
  expect_no_match(
    r8to_json(r8to_raven(bp, rules = list())),
    "$rules",
    fixed = TRUE
  )
  # A row that a rule refuses is reported at its cells.
  e <- expect_error(
    r8from_json(
      R8::Raven,
      sub("[80,85,90]", "[80,140,90]", json, fixed = TRUE)
    ),
    class = "r8_error_value_problems"
  )
  expect_identical(codes(e), "rule_violation")
  expect_identical(e$problems$path, "/dbp/1")
  # A rule that does not compile, a repeated rule, and a rule that does not
  # decode are reported at the rule.
  e <- expect_error(
    r8from_json(
      R8::Raven,
      sub('{"val":["sbp"]}', '{"val":["pulse"]}', json, fixed = TRUE)
    ),
    class = "r8_error_value_problems"
  )
  expect_identical(codes(e), "rule_field")
  expect_identical(e$problems$path, "/$rules/0")
  expect_match(conditionMessage(e), "1 invalid rule.", fixed = TRUE)
  repeated <- sub(
    '"$rules":[',
    '"$rules":[{"id":"PRESSURES","invariant":{"<":[{"val":["dbp"]},{"val":["sbp"]}]}},',
    json,
    fixed = TRUE
  )
  e <- expect_error(
    r8from_json(R8::Raven, repeated),
    class = "r8_error_value_problems"
  )
  expect_identical(codes(e), "duplicate_rule")
  expect_identical(e$problems$path, "/$rules/1")
  e <- expect_error(
    r8from_json(
      R8::Raven,
      sub('"invariant"', '"invariant_"', json, fixed = TRUE)
    ),
    class = "r8_error_value_problems"
  )
  expect_identical(codes(e), "table_form")
  expect_identical(e$problems$path, "/$rules/0")
})

test_that("a document's table field holds no rules", {
  S <- declare_in(
    "rules_field",
    new_struct(
      "S",
      fields = list(d = type_table(columns = list(sbp = type_double())))
    )
  )
  json <- r8to_json(S(d = data.frame(sbp = c(120, 135))))
  ruled <- sub(
    '"$length":2',
    '"$length":2,"$rules":[{"invariant":{">":[{"val":["sbp"]},0]}}]',
    json,
    fixed = TRUE
  )
  e <- expect_error(r8from_json(S, ruled), class = "r8_error_value_problems")
  expect_identical(codes(e), "table_form")
  expect_identical(e$problems$path, "/d/$rules")
})

test_that("each write checks the rows against the raven's rules", {
  bp <- pressures()
  e <- refused(bp, bp$dbp <- c(80, 140, 90))
  expect_identical(codes(e), "rule_violation")
  expect_match(
    conditionMessage(e),
    "rule `PRESSURES`: 1 value at row 2",
    fixed = TRUE
  )
  expect_match(conditionMessage(e), "dbp is below sbp.", fixed = TRUE)
  # r8set() checks the rules as well, so the refusal does not suggest it.
  expect_no_match(conditionMessage(e), "r8set(", fixed = TRUE)
  refused(bp, bp[["sbp"]] <- c(70, 135, 128))
  refused(bp, bp["dbp"] <- list(c(80, 85, 200)))
  bp$dbp <- c(70, 75, 80)
  expect_identical(bp$dbp, c(70, 75, 80))
  # A write of a column that no rule reads checks the rules as well.
  bp$arm <- factor(c("b", "b", "a"), levels = c("a", "b"))
  expect_identical(rule_ids(bp), "PRESSURES")
})

test_that("r8set() checks the rows, and a change of type that a rule fails is refused", {
  bp <- pressures()
  e <- refused(bp, bp <- r8set(bp, list(dbp = c(500, 1, 1))))
  expect_identical(codes(e), "rule_violation")
  expect_match(conditionMessage(e), "from `r8set()`", fixed = TRUE)
  e <- refused(
    bp,
    bp <- r8set(
      bp,
      list(dbp = c("x", "y", "z")),
      types = list(dbp = type_option(type_character()))
    )
  )
  expect_identical(codes(e), "rule_type")
  expect_match(conditionMessage(e), "has 1 invalid rule.", fixed = TRUE)
  expect_match(
    conditionMessage(e),
    "r8to_raven(x, rules = ) replaces the raven's rules before the change",
    fixed = TRUE
  )
  s <- r8set(bp, list(note = c("x", "y", "z")))
  expect_identical(rule_ids(s), "PRESSURES")
  s <- r8set(
    r8to_raven(bp, rules = list()),
    list(dbp = c("x", "y", "z")),
    types = list(dbp = type_option(type_character()))
  )
  expect_identical(s$dbp, c("x", "y", "z"))
})

test_that("a conversion keeps the rules", {
  bp <- pressures()
  expect_identical(rule_ids(r8to_raven(bp)), "PRESSURES")
  b2 <- r8to_raven(bp, types = list(sbp = type_double(min = 0)))
  expect_identical(rule_ids(b2), "PRESSURES")
  refused(b2, b2$dbp <- c(200, 1, 1))
  b3 <- r8to_raven(bp, types = list(dbp = type_integer()))
  expect_identical(b3$dbp, c(80L, 85L, 90L))
  expect_identical(rule_ids(b3), "PRESSURES")
  refused(b3, b3$dbp <- c(200L, 1L, 1L))
})

test_that("the verbs that keep the rows and the columns keep the rules", {
  bp <- pressures()
  expect_identical(rule_ids(r8filter(bp, rule(arm == "a"))), "PRESSURES")
  expect_identical(rule_ids(r8sort(bp, "sbp")), "PRESSURES")
  expect_identical(rule_ids(r8select(bp, c("dbp", "sbp"))), "PRESSURES")
  expect_identical(rule_ids(r8drop(bp, "arm")), "PRESSURES")
  expect_identical(rule_ids(bp[c(1, 3), ]), "PRESSURES")
  f <- r8filter(bp, rule(arm == "a"))
  refused(f, f$dbp <- c(500, 1))
})

test_that("a rename rewrites each rule that reads the renamed column", {
  bp <- pressures()
  r <- r8rename(bp, "dbp", "diastolic")
  expect_identical(rule_ids(r), "PRESSURES")
  e <- refused(r, r$diastolic <- c(200, 1, 1))
  expect_match(conditionMessage(e), "  Expected: diastolic < sbp", fixed = TRUE)
  expect_match(conditionMessage(e), "dbp is below sbp.", fixed = TRUE)
  # A rule that reads no renamed column is the same rule.
  expect_identical(
    r8rules(r8rename(bp, "arm", "group")),
    r8rules(bp)
  )
  # r8clean_names() renames as r8rename() does.
  x <- r8to_raven(
    data.frame(`Age (years)` = c(30, 40), check.names = FALSE),
    rules = list(OLD = rule(`Age (years)` < 130))
  )
  y <- r8clean_names(x)
  expect_identical(names(y), "age_years")
  e <- refused(y, y$age_years <- c(1, 200))
  expect_match(conditionMessage(e), "  Expected: age_years < 130", fixed = TRUE)
})

test_that("a select, a drop, and an index of columns name the rules that the result leaves", {
  bp <- r8to_raven(
    pressures(),
    rules = list(PRESSURES = rule(dbp < sbp), rule(arm != "b" | sbp > 130))
  )
  command_end()
  m <- expect_message(s <- r8select(bp, "sbp"), class = "r8_rules")
  expect_s3_class(m, "r8_info_rules_dropped")
  expect_s3_class(m, "r8_info")
  expect_identical(m[["function_name"]], "R8::select")
  expect_identical(
    conditionMessage(m),
    paste0(
      "2 rules dropped: each reads a column that the result lacks. [rules_dropped]\n",
      "  rule `PRESSURES`: `dbp`\n",
      "  rule 2: `arm`\n"
    )
  )
  expect_identical(rule_ids(s), character())
  m <- expect_message(d <- r8drop(bp, "arm"), class = "r8_rules")
  expect_identical(
    conditionMessage(m),
    "Rule 2 dropped: it reads column `arm`, which the result lacks. [rules_dropped]\n"
  )
  expect_identical(rule_ids(d), "PRESSURES")
  m <- expect_message(bp[c("sbp", "arm")], class = "r8_rules")
  expect_identical(m[["function_name"]], "base::[")
  expect_match(conditionMessage(m), "Rule `PRESSURES` dropped", fixed = TRUE)
  m <- expect_message(bp[, "dbp"], class = "r8_rules")
  expect_identical(m[["function_name"]], "base::[")
  # A handled message is not counted for the command's end.
  expect_null(command_end())
  # 0 writes no message, and a result that leaves no rule raises none.
  expect_silent(r8select(bp, "sbp", verbosity = 0L))
  expect_silent(r8drop(bp, "arm", verbosity = 0L))
  expect_silent(r8select(bp, c("sbp", "dbp", "arm")))
  expect_null(command_end())
  expect_error(
    r8select(bp, "sbp", verbosity = -1L),
    class = "r8_error_value_problems_argument"
  )
})

test_that("a select names each rule over a column that it leaves, by few rules and by many", {
  d <- as.data.frame(stats::setNames(as.list(seq_len(40)), paste0("c", 1:40)))
  rule_on <- function(k) eval(bquote(rule(.(as.name(paste0("c", k))) > 0)))
  for (k in c(2L, 12L)) {
    w <- r8to_raven(d, rules = lapply(seq_len(k), rule_on))
    command_end()
    m <- expect_message(s <- r8select(w, c("c40", "c2")), class = "r8_rules")
    kept <- setdiff(seq_len(k), 2L)
    expected <- if (k == 2L) {
      "Rule 1 dropped: it reads column `c1`, which the result lacks. [rules_dropped]\n"
    } else {
      paste0(
        "11 rules dropped: each reads a column that the result lacks. [rules_dropped]\n",
        paste0("  rule ", kept, ": `c", kept, "`\n", collapse = "")
      )
    }
    expect_identical(conditionMessage(m), expected)
    expect_length(r8rules(s), 1L)
  }
})

test_that("a command prints the first message of each function and counts its further calls", {
  bp <- pressures()
  command_end()
  out <- printed(
    for (i in 1:3) {
      r8select(bp, "sbp")
      bp["sbp"]
    }
  )
  expect_identical(
    out,
    rep(
      "Rule `PRESSURES` dropped: it reads column `dbp`, which the result lacks. [rules_dropped]",
      2L
    )
  )
  expect_identical(
    command_end(),
    paste0(
      "Rules dropped in 4 further calls. [rules_dropped_repeated]\n",
      "  `r8select()`: 2 further calls\n",
      "  `[`: 2 further calls\n"
    )
  )
  out <- printed(
    for (i in 1:2) {
      r8drop(bp, "dbp")
    }
  )
  expect_length(out, 1L)
  expect_identical(
    command_end(),
    "Rules dropped in 1 further call of `r8drop()`. [rules_dropped_repeated]\n"
  )
  expect_null(command_end())
})

test_that("a table of a named type becomes a raven with its column types, facts, and rules", {
  Labs <- declare_in("rr1", {
    new_table_type(
      "Labs",
      columns = list(
        sbp = type_double(min = 0),
        dbp = column(type_double(min = 0), unit = "mm[Hg]"),
        arm = type_factor(c("a", "b"))
      ),
      rules = list(rule(dbp < sbp, id = "PRESSURES"))
    )
  })
  v <- Labs(sbp = c(120, 135), dbp = c(80, 85), arm = factor(c("a", "b")))
  types <- r8columns(v)$type
  r <- r8to_raven(v)
  expect_s3_class(r, "R8::Raven")
  expect_identical(r8columns(r)$type, types)
  expect_identical(r8columns(r)$unit, c(NA, "mm[Hg]", NA))
  expect_identical(rule_ids(r), "PRESSURES")
  refused(r, r$sbp <- c(-1, 135))
  refused(r, r$dbp <- c(200, 85))
  # A raven takes the facts of its columns.
  expect_identical(
    r8columns(r8set(r, unit = c(dbp = "kPa")))$unit,
    c(NA, "kPa", NA)
  )
  # A select without a required column gives a raven that keeps the types and
  # the rule, and says so.
  expect_message(
    s <- r8select(v, c("sbp", "dbp")),
    class = "r8_info_type_changed"
  )
  expect_s3_class(s, "R8::Raven")
  expect_identical(r8columns(s)$type, types[1:2])
  expect_identical(rule_ids(s), "PRESSURES")
  # A declared column keeps its name; a rename of the raven's column moves the
  # rule to the new name.
  refused(v, r8rename(v, "dbp", "diastolic"), "rename_declared")
  n <- r8rename(r8to_raven(v, verbosity = 0L), "dbp", "diastolic")
  expect_s3_class(n, "R8::Raven")
  expect_identical(r8columns(n)$type, types)
  refused(n, n$diastolic <- c(200, 85))
  # The columns with the types of R and no rules; the types without rules.
  fresh <- r8to_raven(r8to_data_frame(v))
  expect_identical(rule_ids(fresh), character())
  fresh$sbp <- c(-1, 135)
  expect_identical(fresh$sbp, c(-1, 135))
  bare <- r8to_raven(r8to_raven(v), rules = list())
  expect_identical(r8columns(bare)$type, types)
  expect_identical(rule_ids(bare), character())
})

test_that("rbind() of ravens whose factor columns differ in levels suggests an open factor", {
  e <- expect_error(
    rbind(Raven(arm = factor("a")), Raven(arm = factor("b"))),
    class = "r8_error_bind_column"
  )
  expect_match(
    conditionMessage(e),
    "r8to_raven(x, types = list(arm = type_factor_open()))",
    fixed = TRUE
  )
  open <- function(x) r8to_raven(x, types = list(arm = type_factor_open()))
  b <- rbind(open(Raven(arm = factor("a"))), open(Raven(arm = factor("b"))))
  expect_identical(b$arm, factor(c("a", "b")))
})

test_that("rbind() of a named table and a raven suggests ravens of both", {
  Labs <- declare_in("rr2", {
    new_table_type(
      "Labs",
      columns = list(sbp = type_double(min = 0), dbp = type_double(min = 0)),
      rules = list(rule(dbp < sbp, id = "PRESSURES"))
    )
  })
  v <- Labs(sbp = c(120, 135), dbp = c(80, 85))
  e <- expect_error(rbind(v, r8to_raven(v)[1, ]), class = "r8_error_bind_type")
  expect_match(
    conditionMessage(e),
    "r8to_raven(x) gives a raven of each value, which keeps its column types and its rules",
    fixed = TRUE
  )
  b <- rbind(r8to_raven(v), r8to_raven(v)[1, ])
  expect_identical(nrow(b), 3L)
  expect_identical(rule_ids(b), "PRESSURES")
})

test_that("a serialized raven reads back with its rules", {
  bp <- pressures()
  back <- unserialize(serialize(bp, NULL))
  expect_identical(rule_ids(back), "PRESSURES")
  refused(back, back$dbp <- c(500, 1, 1))
})

test_that("rbind() keeps the rules that every value shares and refuses other rules", {
  bp <- pressures()
  both <- rbind(bp, bp)
  expect_identical(nrow(both), 6L)
  expect_identical(rule_ids(both), "PRESSURES")
  refused(both, both$dbp <- rep(500, 6))
  e <- expect_error(
    rbind(bp, r8to_raven(bp, rules = list())),
    class = "r8_error_bind_rules"
  )
  expect_match(
    conditionMessage(e),
    "Value 2 has other rules than the first.",
    fixed = TRUE
  )
  expect_match(conditionMessage(e), "r8to_raven(x, rules = )", fixed = TRUE)
})

test_that("R sets the rules of the corpus's tables as the crate sets them", {
  dir <- corpus_dir("set_rules")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  suite <- corpus_suites(dir)[["raven.json"]]
  versions <- corpus_declare(suite[["ir"]])
  # A rule of a case, `{"id", "invariant", "when", "description"}`, as
  # `rule(json_ir())` builds it.
  rule_of <- function(r) {
    ir <- function(x) if (!is.null(x)) call("json_ir", r8_ir_json(x))
    eval(bquote(rule(
      .(ir(r[["invariant"]])),
      when = .(ir(r[["when"]])),
      description = .(r[["description"]]),
      id = .(r[["id"]])
    )))
  }
  # A problem as `path code rule`, the rule by its ID or its place from 0.
  problem <- function(path, code, id, index) {
    paste(path, code, if (!is.null(id) && !is.na(id)) id else index)
  }
  ran <- 0L
  report <- corpus_report("set_rules", "set_rules")
  report$run(
    for (case in suite[["cases"]]) {
      report$start("set_rules/raven.json", case)
      ran <- ran + 1L
      if (report$skip_listed()) {
        next
      }
      id <- case[["id"]]
      x <- corpus_value(case[["input"]], case[["type"]], versions)
      rules <- lapply(case[["options"]][["rules"]], rule_of)
      want <- case[["expect"]]
      if (isTRUE(want[["valid"]])) {
        expect_length(r8rules(r8to_raven(x, rules = rules)), length(rules))
      } else {
        e <- expect_error(
          r8to_raven(x, rules = rules),
          class = "r8_error_value_problems",
          info = id
        )
        p <- e[["problems"]]
        expect_identical(
          sort(unname(mapply(
            problem,
            p$path,
            p$code,
            p$rule,
            p$rule_index - 1L
          ))),
          sort(vapply(
            want[["errors"]],
            function(w) problem(w$path, w$code, w$rule, w$rule_index),
            ""
          )),
          info = id
        )
      }
    }
  )
  report$close()
  expect_identical(ran, length(suite[["cases"]]))
})

scenario(
  "F21",
  "a raven's rule holds through every later write",
  situation = "A user converts a data frame of blood pressures to a raven with the rule that the diastolic pressure is below the systolic, then a later line of the script writes the diastolic column from another source, in which two values are swapped.",
  risk = "The rows break the relation that the analysis assumes without a word, and a model fitted later reads pressures that cannot occur.",
  result = "The write is refused, naming the rule, its message, the row, and the two values it read; the table is unchanged. A write whose rows satisfy the rule is accepted, and filtering, sorting, and selecting both columns keep the rule.",
  code = {
    bp <- r8to_raven(
      data.frame(sbp = c(120, 135, 128), dbp = c(80, 85, 90)),
      rules = list(
        PRESSURES = rule(dbp < sbp, description = "dbp is below sbp.")
      )
    )
    e <- refused(bp, bp$dbp <- c(80, 140, 90))
    expect_match(
      conditionMessage(e),
      "  Received: dbp = 140, sbp = 135",
      fixed = TRUE
    )
    bp$dbp <- c(78, 84, 92)
    expect_identical(bp$dbp, c(78, 84, 92))
    expect_identical(rule_ids(r8sort(bp, "dbp")), "PRESSURES")
  }
)

scenario(
  "F22",
  "r8to_raven(rules = ) replaces a raven's rules only when every row satisfies them",
  situation = "A user holds a raven of blood pressures with one rule and replaces its rules with a stricter one that some rows break; later, the user changes the diastolic column to texts with r8set().",
  risk = "The new rules take effect on rows that already break them, so the raven claims a relation it does not hold; or the change of type leaves a rule that compares numbers over a column of texts.",
  result = "r8to_raven(rules = ) is refused, naming the rows that break the new rule, and the raven keeps its rules. r8set() of the texts is refused as an invalid rule and suggests r8to_raven(x, rules = ), which replaces or removes the rules first.",
  code = {
    bp <- pressures()
    e <- refused(bp, bp <- r8to_raven(bp, rules = list(rule(sbp > 130))))
    expect_match(conditionMessage(e), "2 values at rows 1, 3", fixed = TRUE)
    expect_identical(rule_ids(bp), "PRESSURES")
    e <- refused(
      bp,
      bp <- r8set(
        bp,
        list(dbp = c("x", "y", "z")),
        types = list(dbp = type_option(type_character()))
      )
    )
    expect_identical(codes(e), "rule_type")
    s <- r8set(
      r8to_raven(bp, rules = list()),
      list(dbp = c("x", "y", "z")),
      types = list(dbp = type_option(type_character()))
    )
    expect_identical(s$dbp, c("x", "y", "z"))
  }
)

scenario(
  "F23",
  "a selection that leaves a rule says so, and a rename keeps the rule",
  situation = "A user holds a raven of blood pressures whose rule reads both pressures, selects the systolic pressure alone for a plot, and in another copy renames the diastolic column for a report.",
  risk = "The selection drops the rule without a word, so the user believes the relation still holds of the result; or the rename leaves the rule, so a later write of the renamed column breaks the relation unchecked.",
  result = "The selection gives the column, with a message that names the rule and the column that the result lacks; `verbosity = 0` writes none. The rename rewrites the rule to the new name, and a write that breaks it is refused.",
  code = {
    bp <- pressures()
    m <- expect_message(s <- r8select(bp, "sbp"), class = "r8_rules")
    expect_match(conditionMessage(m), "Rule `PRESSURES` dropped", fixed = TRUE)
    expect_identical(names(s), "sbp")
    expect_silent(r8select(bp, "sbp", verbosity = 0L))
    r <- r8rename(bp, "dbp", "diastolic")
    refused(r, r$diastolic <- c(200, 1, 1))
  }
)

scenario(
  "F24",
  "a table of a named type converted to a raven keeps its column types and its rules",
  situation = "A user converts a value of a declared table of blood pressures to a raven to add columns of an analysis, and a later line writes a negative systolic pressure, read from a file with a sign error.",
  risk = "The conversion drops the column types and the rules, so the write is accepted and the raven holds pressures that the declaration ruled out.",
  result = "The raven keeps each column's type, the facts of its columns, and the type's rules, and the write is refused. r8to_raven(r8to_data_frame(x)) gives the columns with R's types and no rules, and r8to_raven(x, rules = list()) removes the rules.",
  code = {
    Labs <- declare_in("f24", {
      new_table_type(
        "Labs",
        columns = list(
          sbp = type_double(min = 0),
          dbp = column(type_double(min = 0), unit = "mm[Hg]")
        ),
        rules = list(rule(dbp < sbp, id = "PRESSURES"))
      )
    })
    v <- Labs(sbp = c(120, 135), dbp = c(80, 85))
    r <- r8to_raven(v)
    refused(r, r$sbp <- c(-120, 135))
    expect_identical(rule_ids(r), "PRESSURES")
    expect_identical(r8columns(r)$unit, c(NA, "mm[Hg]"))
    expect_identical(rule_ids(r8to_raven(r8to_data_frame(v))), character())
    expect_identical(rule_ids(r8to_raven(r, rules = list())), character())
  }
)

scenario(
  "F28",
  "a raven's rules travel with it through a document, and a copy without them differs",
  situation = "A user writes a raven of blood pressures with its rule to a JSON document for a colleague, and compares it with an earlier copy that has no rule, by r8equal() and r8hash().",
  risk = "The document drops the rule, so the colleague's copy accepts a swapped pressure; or equality and the hash call the two copies the same, and a cache keyed by the hash returns the copy without the rule.",
  result = "The document holds the rule in `$rules`, and its read gives a raven with the rule, equal to the raven written and of the same hash. The copy without the rule is unequal and hashes differently, and a document whose rows break its rule is refused at the row.",
  code = {
    bp <- pressures()
    back <- r8from_json(R8::Raven, r8to_json(bp))
    expect_identical(rule_ids(back), "PRESSURES")
    expect_identical(r8hash(back), r8hash(bp))
    earlier <- r8to_raven(bp, rules = list())
    expect_false(r8equal(bp, earlier))
    expect_false(identical(r8hash(bp), r8hash(earlier)))
    swapped <- sub("[80,85,90]", "[80,140,90]", r8to_json(bp), fixed = TRUE)
    e <- expect_error(
      r8from_json(R8::Raven, swapped),
      class = "r8_error_value_problems"
    )
    expect_identical(codes(e), "rule_violation")
  }
)

scenario(
  "F29",
  "a raven with rules given for a table field is refused, not stripped",
  situation = "A user stores a raven of blood pressures with its rule in a struct's field declared as type_table() of the two columns.",
  risk = "The field stores a data frame of the columns without the rule, and a later write of a swapped pressure into the field is accepted.",
  result = "The construction is refused, naming the rule that a data frame does not keep, and suggests r8to_data_frame(x) or a field declared as a table type that states the rule. A raven of the columns alone is stored as a data frame, with a message.",
  code = {
    Visit <- declare_in(
      "f29",
      new_struct(
        "Visit",
        fields = list(
          bp = type_table(
            columns = list(
              sbp = type_double(),
              dbp = type_double(),
              arm = type_factor(levels = c("a", "b"))
            )
          )
        )
      )
    )
    bp <- pressures()
    e <- expect_error(Visit(bp = bp), class = "r8_error_value_problems")
    expect_identical(codes(e), "table_field_metadata")
    expect_match(conditionMessage(e), "r8to_data_frame(x)", fixed = TRUE)
    v <- converted(Visit(bp = r8to_raven(bp, rules = list())))
    expect_identical(class(v$bp), "data.frame")
  }
)
