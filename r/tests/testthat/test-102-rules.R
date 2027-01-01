# test-102-rules.R
# ::R8::
# 2026- EDG rtemis.org

# Rules: conditions that a value as a whole satisfies, such as lo <= hi.
#
# These tests check how a rule is written in R, how an error in one is
# reported, and that rules on one field, across fields, and under a
# condition hold or report a violation.

test_that("rules takes a list of rule() calls, of one rule too", {
  declare_in("rulesone", {
    S <- new_struct(
      "S",
      fields = list(lo = type_double(), hi = type_double()),
      rules = list(rule(lo < hi, description = "lo is below hi.", id = "LO_HI"))
    )
    expect_s3_class(S(lo = 1, hi = 2), "r8_value")
    expect_error(S(lo = 2, hi = 1), class = "r8_error_value_problems")
    expect_error(
      new_struct(
        "T",
        fields = list(lo = type_double()),
        rules = list(rule(lo > 0, description = "m", id = "A"), "lo > 0")
      ),
      class = "r8_error_not_rule"
    )
    refused <- function(expr) {
      expect_error(expr, class = "r8_error_not_rules")
    }
    one <- rule(lo > 0, when = hi > 1)
    fields <- list(lo = type_double(), hi = type_double())
    refused(new_struct("T", fields = fields, rules = one))
    refused(new_table_type("T", columns = fields, rules = one))
    refused(type_table(columns = fields, rules = one))
    refused(variant(fields = fields, rules = one))
    refused(new_function(
      "f",
      function(lo = arg(type_double()), hi = arg(type_double())) lo,
      rules = one
    ))
    refused(generic(
      "g",
      params(lo = arg(type_double()), hi = arg(type_double())),
      rules = one
    ))
    refused(trait_method(
      params(lo = arg(type_double()), hi = arg(type_double())),
      rules = one
    ))
    expect_error(
      new_struct("T", fields = fields, rules = "lo > 0"),
      class = "r8_error_not_rules"
    )
  })
})

test_that("a one-argument all() or any() writes the two-argument form", {
  expect_error(
    rule(all(values > 0), description = "m", id = "POS"),
    class = "r8_error_elementwise_condition_missing"
  )
  expect_error(
    rule(any(kernel$gammas >= 1), description = "m", id = "ANY"),
    class = "r8_error_elementwise_condition_missing"
  )
  expect_error(
    rule(all(a < b), description = "m", id = "PAIR"),
    class = "r8_error_elementwise_condition_missing"
  )
})

test_that("val() stores the value of an R expression, evaluated where rule() is called", {
  make <- function(cap) {
    rule(cost <= val(cap), description = "cost is at most cap.", id = "CAP")
  }
  r <- make(100)
  expect_identical(r[["invariant"]][["<="]][[2L]], 100)
  allowed <- c("linear", "rbf")
  r <- rule(kernel %in% val(allowed), description = "m", id = "K")
  expect_identical(unlist(r[["invariant"]][["in"]][[2L]]), allowed)
  expect_identical(
    rule(kernel %in% R8::val(allowed), description = "m", id = "K")[[
      "invariant"
    ]],
    r[["invariant"]]
  )
  r <- rule(
    cost <= 1,
    when = n > val(length(allowed)),
    description = "m",
    id = "W"
  )
  expect_identical(r[["when"]][[">"]][[2L]], 2L)
  na <- NA_real_
  expect_error(
    rule(cost <= val(na), description = "m", id = "NA"),
    class = "r8_error_val_not_constant"
  )
  expect_error(
    rule(cost <= val(mean), description = "m", id = "F"),
    class = "r8_error_val_not_constant"
  )
  expect_error(
    rule(cost <= val(val(1)), description = "m", id = "N"),
    class = "r8_error_val_nested"
  )
  expect_error(
    rule(cost <= val(x = 1), description = "m", id = "A"),
    class = "r8_error_val_arguments"
  )
  expect_identical(val(3), 3)
})

test_that("a name that is not a field names the nearest field and val()", {
  declare_in("rulesnear", {
    expect_error(
      new_struct(
        "S",
        fields = list(values = type_vec(type_double())),
        rules = list(rule(length(valeus) > 0, description = "m", id = "A"))
      ),
      class = "r8_error_declaration_failed"
    )
  })
  expect_error(
    rule(lenght(values) > 0, description = "m", id = "A"),
    class = "r8_error_unknown_rule_function"
  )
})

test_that("abs(), sum(), nchar(), and min() and max() of a vector evaluate", {
  declare_in("rulesfns", {
    S <- new_struct(
      "S",
      fields = list(
        x = type_double(),
        p = type_vec(type_double()),
        k = type_vec(type_integer()),
        name = type_character()
      ),
      rules = list(
        rule(abs(x) <= 1, description = "x lies in [-1, 1].", id = "ABS"),
        rule(abs(sum(p) - 1) <= 1e-9, description = "p sums to 1.", id = "SUM"),
        rule(
          min(k) >= 0 && max(k) <= 9,
          description = "k lies in [0, 9].",
          id = "RANGE"
        ),
        rule(
          nchar(name) <= 3,
          description = "name has at most 3 characters.",
          id = "NCHAR"
        )
      )
    )
    ok <- list(x = -0.5, p = c(0.1, 0.2, 0.7), k = c(0L, 9L), name = "aéb")
    expect_s3_class(do.call(S, ok), "r8_value")
    bad <- function(...) {
      args <- utils::modifyList(ok, list(...))
      tryCatch(do.call(S, args), error = function(e) e$problems$rule)
    }
    expect_identical(bad(x = 1.5), "ABS")
    expect_identical(bad(p = c(0.5, 0.6)), "SUM")
    expect_identical(bad(p = numeric()), "SUM")
    expect_identical(bad(k = c(3L, -1L)), "RANGE")
    expect_identical(bad(name = "abcd"), "NCHAR")
  })
})

test_that("sd(), quantile(), n_distinct(), na_count(), first(), and last() of a vector evaluate", {
  declare_in("rulesspread", {
    S <- new_struct(
      "S",
      fields = list(
        p = type_vec(type_double()),
        c = type_vec(type_double(allow_missing = TRUE)),
        s = type_vec(type_character())
      ),
      rules = list(
        rule(sd(p) <= 2, id = "SD"),
        rule(quantile(p, 0.9) <= 10, id = "Q90"),
        rule(n_distinct(s) == length(s), id = "DISTINCT"),
        rule(na_count(c) == 0, id = "COMPLETE"),
        rule(n_nonmissing(c) == length(omit_missing(c)), id = "COUNTED"),
        rule(first(c) <= last(c), id = "ORDER")
      )
    )
    ok <- list(p = c(1, 2, 3), c = c(1, 2), s = c("a", "b"))
    expect_s3_class(do.call(S, ok), "r8_value")
    bad <- function(...) {
      args <- utils::modifyList(ok, list(...))
      tryCatch(do.call(S, args), error = function(e) e$problems$rule)
    }
    expect_identical(bad(p = c(0, 10)), "SD")
    expect_identical(bad(p = c(1, 2, 30, 5)), c("SD", "Q90"))
    expect_identical(bad(s = c("a", "b", "a")), "DISTINCT")
    expect_identical(bad(c = c(1, NA, 3)), "COMPLETE")
    expect_identical(bad(c = c(3, 1)), "ORDER")
  })
})

test_that("strict equality of computed doubles is a declaration error", {
  declare_in("rulesfloat", {
    expect_error(
      new_struct(
        "S",
        fields = list(a = type_double(), b = type_double()),
        rules = list(rule(a + b == 1, description = "m", id = "SUM"))
      ),
      class = "r8_error_declaration_failed"
    )
    expect_s3_class(
      new_struct(
        "T",
        fields = list(
          a = type_integer(),
          b = type_integer(),
          c = type_double()
        ),
        rules = list(
          rule(a + b == 3L, description = "m", id = "INT"),
          rule(c == 0.5, description = "m", id = "LIT")
        )
      ),
      "r8_struct_type"
    )
  })
})

test_that("a declaration error in a rule shows the R expression", {
  declare_in("rulesdecl", {
    expect_error(
      new_struct(
        "S",
        fields = list(values = type_vec(type_double()), lo = type_double()),
        rules = list(
          rule(lo > 0, description = "m", id = "A"),
          rule(values > lo, description = "m", id = "B")
        )
      ),
      class = "r8_error_declaration_failed"
    )
  })
})

test_that("a violation shows the rule in R and the values it read", {
  declare_in("rulesshow", {
    S <- new_struct(
      "S",
      fields = list(
        lo = type_double(),
        hi = type_double(),
        values = type_vec(type_double()),
        secret = field(type_double(), sensitive = TRUE)
      ),
      rules = list(
        rule(lo < hi, description = "lo is below hi.", id = "LO_HI"),
        rule(
          all(values, .x > 0),
          description = "values are positive.",
          id = "POS"
        ),
        rule(secret < 10, description = "secret is below 10.", id = "SECRET")
      )
    )
    e <- tryCatch(
      S(lo = 2, hi = 1, values = c(1, -1, 3, -2, -5, -6, -7), secret = 12),
      error = identity
    )
    m <- conditionMessage(e)
    expect_match(
      m,
      "lo is below hi.\n    Expected: lo < hi\n    Received: lo = 2, hi = 1",
      fixed = TRUE
    )
    expect_match(
      m,
      "rule `POS`: 5 values at `values[2]`, `values[4]`, `values[5]`, `values[6]`, `values[7]` [rule_violation]",
      fixed = TRUE
    )
    expect_match(
      m,
      "  Expected: all(values, .x > 0)\n    Received: -1, -2, -5, -6, -7",
      fixed = TRUE
    )
    expect_match(m, "secret = <sensitive>", fixed = TRUE)
    expect_false(grepl("12", m, fixed = TRUE))
    expect_identical(
      e$problems$rule,
      c("LO_HI", rep("POS", 5L), "SECRET")
    )
    expect_identical(e$problems$diagnosis[[1L]]$fields, c("lo = 2", "hi = 1"))
    op <- options(r8.show_values = FALSE)
    on.exit(options(op), add = TRUE)
    e <- tryCatch(
      S(lo = 2, hi = 1, values = 1, secret = 1),
      error = identity
    )
    expect_match(conditionMessage(e), "  Expected: lo < hi$")
    expect_null(e$problems$diagnosis)
  })
})

test_that("the generator renders the element .x of all() as R", {
  r <- rule(
    all(train, \(fold) all(fold, .x <= n_cases)),
    description = "m",
    id = "A"
  )
  expect_identical(
    R8:::unwrap(R8:::r8_rule_source(r[["invariant"]])),
    "all(train, \\(fold) all(fold, .x <= n_cases))"
  )
  r <- rule(all(items, .x$w > 0), description = "m", id = "B")
  expect_identical(
    R8:::unwrap(R8:::r8_rule_source(r[["invariant"]])),
    "all(items, .x$w > 0)"
  )
})

test_that("a rule needs neither an ID nor a description", {
  declare_in("rulesbare", {
    U <- new_struct(
      "U",
      fields = list(lo = type_double(), hi = type_double()),
      rules = list(
        rule(lo < hi),
        rule(lo > 0, description = "lo is positive."),
        rule(hi < 10, id = "HI_MAX")
      )
    )
    e <- tryCatch(U(lo = -2, hi = -3), error = identity)
    m <- conditionMessage(e)
    expect_match(
      m,
      "rule 1 [rule_violation]\n    Expected: lo < hi\n    Received: lo = -2, hi = -3",
      fixed = TRUE
    )
    expect_match(
      m,
      "rule 2 [rule_violation]\n    lo is positive.\n    Expected: lo > 0\n    Received: lo = -2",
      fixed = TRUE
    )
    expect_identical(e$problems$rule, c(NA_character_, NA_character_))
    expect_identical(e$problems$rule_index, c(1L, 2L))
    e <- tryCatch(U(lo = 1, hi = 20), error = identity)
    expect_match(
      conditionMessage(e),
      "rule `HI_MAX` [rule_violation]\n    Expected: hi < 10\n    Received: hi = 20",
      fixed = TRUE
    )
    expect_identical(e$problems$rule, "HI_MAX")
    expect_identical(e$problems$rule_index, 3L)
    expect_error(
      new_struct(
        "V",
        fields = list(a = type_double()),
        rules = list(rule(a > 0), rule(a > 0, description = "a is positive."))
      ),
      class = "r8_error_declaration_failed"
    )
  })
  expect_error(
    rule("LO_HI", when = lo < hi, description = "lo is below hi."),
    class = "r8_error_rule_invariant_string"
  )
  expect_error(
    rule(lo < hi, description = " "),
    class = "r8_error_rule_description_invalid"
  )
  expect_error(rule(lo < hi, id = "lo hi"), class = "r8_error_rule_id_invalid")
})

test_that("the generator writes a rule's optional members by name", {
  declare_in("rulesgen", {
    G <- new_struct(
      "G",
      fields = list(lo = type_double(), hi = type_double()),
      rules = list(
        rule(
          lo < hi,
          when = lo > 0,
          description = "lo is below hi.",
          id = "LO_HI"
        ),
        rule(hi < 10)
      )
    )
  })
  text <- paste(R8:::declaration_lines("G", "rulesgen"), collapse = "\n")
  expect_match(
    text,
    'R8::rule(lo < hi, when = lo > 0, description = "lo is below hi.", id = "LO_HI"),',
    fixed = TRUE
  )
  expect_match(text, "R8::rule(hi < 10)\n  )", fixed = TRUE)
})

test_that("the name of a rule in a list is its ID", {
  ids <- function(type) {
    vapply(
      r8_type_ir(attr(type, "r8_name"))[["rules"]],
      function(r) r[["id"]] %||% "",
      ""
    )
  }
  fields <- list(lo = type_double(), hi = type_double())
  S <- declare_in("rn1", {
    new_struct(
      "S",
      fields = fields,
      rules = list(
        order = rule(lo <= hi),
        rule(lo > 0),
        rule(hi < 9, id = "TOP")
      )
    )
  })
  expect_identical(ids(S), c("order", "", "TOP"))
  expect_error(S(lo = 2, hi = 1), class = "r8_error_value_problems")
  # One rule in two types, with a name of each.
  shared <- rule(lo <= hi)
  A <- declare_in("rn2", {
    new_struct("A", fields = fields, rules = list(a = shared))
  })
  B <- declare_in("rn2", {
    new_table_type(
      "B",
      columns = fields,
      rules = list(b = shared, shared_too = rule(lo > 0))
    )
  })
  expect_identical(ids(A), "a")
  expect_identical(ids(B), c("b", "shared_too"))
  expect_null(shared[["id"]])
  # Every declaration of rules reads them so.
  expect_identical(
    type_table(columns = fields, rules = list(t = shared))$rules[[1L]]$id,
    "t"
  )
  E <- declare_in("rn3", {
    new_enum(
      "E",
      variants = list(V = variant(fields = fields, rules = list(v = shared)))
    )
  })
  expect_identical(
    r8_type_ir("rn3::E")[["variants"]][[1L]][["rules"]][[1L]][["id"]],
    "v"
  )
  bad <- function(rules, code) {
    fields <- list(lo = type_double(), hi = type_double())
    expect_error(
      declare_in("rn4", new_struct("S", fields = fields, rules = rules)),
      class = paste0("r8_error_", code)
    )
  }
  bad(
    list(order = rule(lo <= hi, id = "LO_HI")),
    "rule_named_with_id"
  )
  bad(list(`lo hi` = rule(lo <= hi)), "rule_name_invalid")
  bad(list(a = rule(lo <= hi), a = rule(lo > 0)), "declaration_failed")
  bad(list(a = rule(lo <= hi), rule(lo > 0, id = "a")), "declaration_failed")
  # A child's rule does not take the ID of its parent's.
  P <- declare_in("rn5", {
    new_struct("P", fields = fields, rules = list(order = rule(lo <= hi)))
  })
  expect_error(
    declare_in("rn5", {
      new_struct("C", extends = P, rules = list(order = rule(lo < hi)))
    }),
    class = "r8_error_declaration_failed"
  )
  # A name is no part of a value: one made before is of the type after.
  x <- declare_in("rn6", {
    Type <- new_struct("T", fields = fields, rules = list(rule(lo <= hi)))
    Type(lo = 1, hi = 2)
  })
  Type <- declare_in("rn6", {
    new_struct("T", fields = fields, rules = list(order = rule(lo <= hi)))
  })
  expect_true(r8equal(x, Type(lo = 1, hi = 2)))
})


test_that("an argument that is TRUE or FALSE takes nothing else", {
  for (x in list(NA, "yes", 1, c(TRUE, TRUE), NULL)) {
    for (f in list(
      function() type_double(integers = x),
      function() type_factor("a", ordered = x),
      function() type_vec(type_double(), unique = x),
      function() field(type_double(), sensitive = x),
      function() field(type_double(), context = x)
    )) {
      expect_error(f(), class = "r8_error_value_problems_argument")
    }
    # An argument that R checks against `type_logical()`.
    for (f in list(
      function() column(type_double(), unique = x),
      function() column(type_double(), required = x),
      function() type_table(open = x),
      function() new_table_type("T", open = x),
      function() trait_method(params(x), stochastic = x)
    )) {
      expect_error(f(), class = "r8_error_value_problems_argument")
    }
  }
})

test_that("a comparison with a missing constant is refused, in R and in JSONLogic", {
  refused <- function(e) tryCatch(e, error = conditionMessage)
  expect_match(
    refused(rule(v == -NA)),
    "must not compare with NA",
    fixed = TRUE
  )
  expect_match(
    refused(rule(v == NA + 1)),
    "must not compare with NA",
    fixed = TRUE
  )
  expect_match(
    refused(rule(v %in% c(1, NA))),
    "c() in a rule must not hold NA",
    fixed = TRUE
  )
  # A struct's rule in JSONLogic tests presence with is_null alone.
  expect_match(
    refused(new_struct(
      "Seeded",
      fields = list(seed = type_integer(allow_missing = TRUE)),
      rules = list(corpus_rule(list(
        invariant = list("!==" = list(list(val = list("seed")), NULL))
      )))
    )),
    "rule_missing_constant",
    fixed = TRUE
  )
  S <- new_struct(
    "Seeded",
    fields = list(
      seed = type_integer(allow_missing = TRUE),
      n = type_integer()
    ),
    rules = list(rule(
      n > 0L,
      when = !is.na(seed)
    ))
  )
  expect_true(inherits(S(seed = 1L, n = 1L), "r8_value"))
})

test_that("a minus of a number, a comparison of a comparison, and a reserved word print in their one spelling", {
  for (text in c("x > -(1L)", "x > -(-1L)", "(a < b) == c", "c == (a < b)")) {
    e <- r8_logic(str2lang(text))
    expect_identical(r8_rule_text(e), text)
  }
  expect_identical(r8_rule_text(r8_logic(quote(x > -1L))), "x > -1L")
  expect_false(identical(
    r8_logic(quote(x > -(1L))),
    r8_logic(quote(x > -1L))
  ))
  reserved <- r8_logic(quote(true == a$val))
  # R's text writes bare a name that R reads bare, r8's reserved words among
  # them.
  expect_identical(r8_rule_text(reserved), "true == a$val")
  expect_identical(r8_logic(str2lang(r8_rule_text(reserved))), reserved)
  each <- r8_logic(quote(each(names = c(), base_type = "double")))
  expect_identical(
    r8_rule_text(each),
    "each(names = c(), base_type = \"double\")"
  )
})

test_that("an operator of another count of operands than two prints as R's call of it, which reads back", {
  for (text in c(
    "`&&`(a, b, c)",
    "`||`(a)",
    "`+`(a, b, c)",
    "`*`(a, b, c)",
    "`+`(a, b, c) * a",
    "!`&&`(a, b, c)"
  )) {
    e <- r8_logic(str2lang(text))
    expect_identical(r8_rule_text(e), text, info = text)
    expect_identical(r8_logic(str2lang(r8_rule_text(e))), e, info = text)
  }
  # A chain of two operands at each step stays nested and infix.
  chain <- r8_logic(quote(a && b && c))
  expect_identical(r8_rule_text(chain), "a && b && c")
  expect_false(identical(chain, r8_logic(quote(`&&`(a, b, c)))))
})

test_that("`%??%` takes the value beside it, groups from the right, and prints as it reads", {
  for (text in c(
    "(crp > 8) %??% FALSE",
    "a %??% b %??% 0",
    "(a %??% b) %??% c",
    "(a / b) %??% -c",
    "(!a) %??% b",
    "-a %??% b",
    "a %??% 0 + 1 > b %??% 2",
    "(a %in% b) %??% FALSE",
    "(a %??% 0) %in% c(1, 2)",
    "a %??% (b + 1)",
    "(if (a) 1 else 2) %??% 3",
    "if (a %??% TRUE) b %??% 1 else 0",
    "any(v, (.x > 1) %??% FALSE)",
    "any(v, \\(x) (x > 1) %??% FALSE)"
  )) {
    e <- r8_logic(str2lang(text))
    expect_identical(r8_rule_text(e), text, info = text)
  }
  expect_identical(
    r8_logic(quote(a %??% b %??% c)),
    r8_logic(quote(a %??% (b %??% c)))
  )
  expect_identical(
    r8_logic(quote(R8::`%??%`(a, 0))),
    r8_logic(quote(a %??% 0))
  )
  declare <- function(e) eval(bquote(rule(.(e))))
  # R's `??` searches the help.
  refuses <- function(e, readings) {
    expect_error(
      declare(e),
      paste("`??` must be written `%??%` in R; write", readings),
      fixed = TRUE,
      class = "r8_error_rule_coalesce_spelling"
    )
  }
  refuses(quote(crp > 8??FALSE), "`(crp > 8) %??% FALSE`.")
  refuses(quote(a??b??0), "`a %??% b %??% 0`.")
  refuses(quote(a??0 + 1), "`a %??% 0 + 1` or `a %??% (0 + 1)`.")
  refuses(quote(a / b??0), "`(a / b) %??% 0` or `a / b %??% 0`.")
  refuses(quote(a??0 + b??0), "`a %??% 0 + b %??% 0`.")
  # A constant is never missing, and `<`, `<=`, `>`, and `>=` compare no logical values.
  misplaced <- function(e, text) {
    expect_error(
      declare(e),
      text,
      fixed = TRUE,
      class = "r8_error_rule_coalesce_misplaced"
    )
  }
  constant <- "`%??%` must follow a value that can be missing, not `8`; write "
  misplaced(
    quote(crp > 8 %??% FALSE),
    paste0(constant, "`(crp > 8) %??% FALSE`.")
  )
  misplaced(
    quote(age > 65 && crp > 8 %??% FALSE),
    paste0(constant, "`(age > 65 && crp > 8) %??% FALSE`.")
  )
  misplaced(
    quote(crp > 8 %??% FALSE && age > 65),
    paste0(constant, "`(crp > 8) %??% FALSE`.")
  )
  misplaced(quote(crp + 8 %??% 0), paste0(constant, "`(crp + 8) %??% 0`."))
  misplaced(
    quote(!crp > 8 %??% FALSE),
    paste0(constant, "`(!(crp > 8)) %??% FALSE`.")
  )
  misplaced(quote(8 %??% 0), paste0(constant, "`8`."))
  limit <- 8
  expect_error(
    rule(crp > val(limit) %??% FALSE),
    class = "r8_error_rule_coalesce_misplaced"
  )
  misplaced(
    quote(sbp > dbp %??% FALSE),
    "must follow the whole condition in parentheses, not `dbp` alone; write `(sbp > dbp) %??% FALSE`."
  )
  for (e in expression(a > b %??% 0, a == b %??% FALSE, a && b %??% FALSE)) {
    expect_no_error(declare(e))
  }
  for (e in expression(a?b, ?a)) {
    expect_error(declare(e), class = "r8_error_rule_operand_invalid")
  }
  for (e in expression(
    coalesce(a, b, 0),
    ifnull(a, b %??% 0),
    nvl(a, b %??% 0)
  )) {
    expect_error(declare(e), "write `a %??% b %??% 0`", fixed = TRUE)
  }
})

test_that("else if is the flat form of if, and a parenthesized if after else the nested one", {
  # The text holds the chain without braces; R's reader reads a brace of one
  # expression, as air writes the branches, as that expression.
  flat <- r8_logic(str2lang("if (a > 0) 1 else if (a < 0) -1 else 0"))
  expect_length(flat[["if"]], 5L)
  nested <- r8_logic(quote(if (a > 0) 1 else (if (a < 0) -1 else 0)))
  expect_length(nested[["if"]], 3L)
  expect_named(nested[["if"]][[3L]], "if")
  expect_identical(
    r8_rule_text(flat),
    "if (a > 0) 1 else if (a < 0) -1 else 0"
  )
  expect_identical(
    r8_rule_text(nested),
    "if (a > 0) 1 else (if (a < 0) -1 else 0)"
  )
  expect_identical(r8_logic(parse(text = r8_rule_text(flat))[[1L]]), flat)
  expect_identical(r8_logic(parse(text = r8_rule_text(nested))[[1L]]), nested)
})

test_that("a brace of one expression reads as that expression, and another brace is refused", {
  expect_identical(
    r8_logic(quote({
      a > 0
    })),
    r8_logic(quote(a > 0))
  )
  # An `if` after `else` is read before its braces are removed: braced
  # branches keep the flat chain, and a braced `if` after `else` is nested.
  braced <- r8_logic(quote(
    if (a > 0) {
      1
    } else if (a < 0) {
      -1
    } else {
      0
    }
  ))
  expect_identical(
    braced,
    r8_logic(str2lang("if (a > 0) 1 else if (a < 0) -1 else 0"))
  )
  nested <- r8_logic(quote(
    if (a > 0) {
      1
    } else {
      if (a < 0) -1 else 0
    }
  ))
  expect_identical(
    nested,
    r8_logic(quote(if (a > 0) 1 else (if (a < 0) -1 else 0)))
  )
  expect_error(
    rule({}),
    "`{` in a rule must hold one expression, not 0; write the condition",
    fixed = TRUE,
    class = "r8_error_rule_braces_not_one_expression"
  )
  expect_error(
    rule({
      a > 0
      a < 10
    }),
    "`{` in a rule must hold one expression, not 2",
    fixed = TRUE,
    class = "r8_error_rule_braces_not_one_expression"
  )
})

test_that("an if without else is one problem of its declaration, with a rule's forms", {
  declare_in("rulesifelse", {
    e <- tryCatch(
      new_struct(
        "S",
        fields = list(a = type_double()),
        rules = list(rule(if (a > 0) a < 10, description = "m", id = "IF"))
      ),
      error = identity
    )
    expect_s3_class(e, "r8_error_declaration_failed")
    msg <- conditionMessage(e)
    expect_match(msg, "rule_if_without_else", fixed = TRUE)
    expect_false(grepl("rule_arity", msg, fixed = TRUE))
    expect_match(msg, "rule(a < 10, when = a > 0)", fixed = TRUE)
  })
})

test_that("an if without else in a filter and in a calc suggests the forms of its place", {
  x <- Raven(a = c(1, 20))
  e <- expect_error(
    r8filter(x, rule(if (a > 0) a < 10)),
    class = "r8_error_expression_problems"
  )
  msg <- conditionMessage(e)
  expect_identical(e$problems$code, "rule_if_without_else")
  expect_match(
    msg,
    "write `a > 0 && a < 10` or `if (a > 0) a < 10 else FALSE`",
    fixed = TRUE
  )
  e <- expect_error(
    r8set(x, list(b = calc(if (a > 0) a * 2))),
    class = "r8_error_expression_problems"
  )
  msg <- conditionMessage(e)
  expect_identical(e$problems$code, "rule_if_without_else")
  expect_match(msg, "write `if (a > 0) a * 2 else NA`", fixed = TRUE)
})

test_that("an aggregate takes na.rm once", {
  expect_error(
    rule(sum(x, na.rm = TRUE, na.rm = FALSE) > 0),
    "`na.rm` of `sum()` must be given once.",
    fixed = TRUE,
    class = "r8_error_rule_na_rm"
  )
})

test_that("na.rm follows an aggregate that takes it, and na_rm() is written elsewhere", {
  # The tree `abs(na_rm(x))` and others that no rule builds, read from the
  # document form.
  text_of <- function(x) r8_rule_text(corpus_logic(x))
  x <- list(val = list("x"))
  expect_identical(
    text_of(list(quantile = list(list(na_rm = list(x, 0.9))))),
    "quantile(x, 0.9, na.rm = TRUE)"
  )
  written <- c(
    text_of(list(abs = list(list(na_rm = list(x))))),
    text_of(list(n = list(list(na_rm = list(x))))),
    text_of(list(sum = list(list(na_rm = list()))))
  )
  expect_identical(written, c("abs(na_rm(x))", "n(na_rm(x))", "sum(na_rm())"))
  for (w in written) {
    read <- r8_logic(parse(text = w, keep.source = FALSE)[[1L]])
    expect_s3_class(read, "r8_refused")
    expect_identical(read[["record"]][["code"]], "rule_na_rm")
  }
})

test_that("calcs() evaluates the argument of val() once", {
  n <- 0L
  f <- function() {
    n <<- n + 1L
    2
  }
  out <- calcs(x = val(f()))
  expect_identical(n, 1L)
  expect_s3_class(out[["x"]], "r8_calc")
  stored <- calc(a + 1)
  expect_error(calcs(x = val(stored)), class = "r8_error_calcs_stored")
})
