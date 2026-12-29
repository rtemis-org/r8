# test-192-rules-of.R
# ::R8::
# 2026- EDG rtemis.org

# `r8rules()` gives the rules of a declaration or of a value as a list of
# `rule()` values named by their IDs, which another declaration takes as its
# own. The rules of an enum belong to its variants.

test_that("a struct type and its values give the rules of the declaration", {
  order <- rule(lo <= hi, description = "lo is at most hi.")
  Interval <- new_struct(
    "RulesInterval",
    fields = list(lo = type_double(), hi = type_double()),
    rules = list(ORDER = order, rule(lo > 0, when = hi > 10))
  )
  rules <- r8rules(Interval)
  expect_identical(names(rules), c("ORDER", ""))
  expect_s3_class(rules[[1L]], "r8_rule")
  expect_identical(
    format(rules[["ORDER"]]),
    c("<r8 rule ORDER> lo <= hi", "  lo is at most hi.")
  )
  expect_identical(r8rules(Interval(lo = 1, hi = 2)), rules)
  # The list is the `rules` of another declaration.
  Copy <- new_struct(
    "RulesCopy",
    fields = list(lo = type_double(), hi = type_double()),
    rules = rules
  )
  expect_identical(r8rules(Copy), rules)
  expect_error(Copy(lo = 3, hi = 2), class = "r8_value_error")
})

test_that("a child gives the rules that it inherits as its own", {
  Parent <- new_struct(
    "RulesParent",
    fields = list(a = type_double()),
    rules = list(A = rule(a > 0))
  )
  Child <- new_struct(
    "RulesChild",
    extends = Parent,
    fields = list(b = type_double()),
    rules = list(B = rule(a < b))
  )
  rules <- r8rules(Child)
  expect_identical(names(rules), c("A", "B"))
  expect_identical(rules["A"], r8rules(Parent))
  expect_identical(r8rules(Child(a = 1, b = 2)), rules)
})

test_that("a declaration without rules gives an empty list", {
  Plain <- new_struct("RulesPlain", fields = list(a = type_double()))
  expect_identical(r8rules(Plain), list())
  expect_identical(r8rules(Plain(a = 1)), list())
  expect_identical(
    r8rules(type_table(columns = list(a = type_double()))),
    list()
  )
  expect_null(names(r8rules(new_struct(
    "RulesUnnamed",
    fields = list(a = type_double()),
    rules = list(rule(a > 0))
  ))))
})

test_that("the rules of an enum belong to its variants", {
  Point <- new_struct(
    "RulesPoint",
    fields = list(x = type_double(), y = type_double()),
    rules = list(ORDER = rule(x <= y))
  )
  Kernel <- new_enum(
    "RulesKernel",
    variants = list(
      Linear = variant(),
      Rbf = variant(
        fields = list(gamma = type_double()),
        rules = list(POSITIVE = rule(gamma > 0))
      ),
      At = variant(of = Point)
    )
  )
  expect_identical(names(r8rules(Kernel@Rbf)), "POSITIVE")
  expect_identical(r8rules(Kernel@Rbf(gamma = 1)), r8rules(Kernel@Rbf))
  expect_identical(r8rules(Kernel@At), r8rules(Point))
  expect_identical(r8rules(Kernel@At(x = 1, y = 2)), r8rules(Point))
  # A unit variant is its value.
  expect_identical(r8rules(Kernel@Linear), list())
  ns <- attr(Kernel, "r8_name")
  e <- expect_error(r8rules(Kernel), class = "r8_error_rules_of_enum")
  expect_s3_class(e, "r8_argument_error")
  expect_identical(
    conditionMessage(e),
    paste0(
      "The rules of the enum `",
      ns,
      "` belong to its variants. [rules_of_enum]\n",
      "    Expected: one of the variants `RulesKernel@Linear`, ",
      "`RulesKernel@Rbf`, or `RulesKernel@At`\n",
      "    Received: the R8 type `",
      ns,
      "`"
    )
  )
})

test_that("the constructor of a variant prints the variant's declaration", {
  Point <- new_struct(
    "RulesPrintPoint",
    fields = list(x = type_double()),
    rules = list(X = rule(x > 0))
  )
  Kernel <- new_enum(
    "RulesPrintKernel",
    variants = list(
      Rbf = variant(
        fields = list(gamma = field(type_double(), default = 0.5)),
        rules = list(POSITIVE = rule(gamma > 0)),
        description = "A radial kernel."
      ),
      At = variant(of = Point)
    )
  )
  ns <- attr(Kernel, "r8_name")
  expect_identical(
    format(Kernel@Rbf),
    c(
      paste0("<r8 variant ", ns, "@Rbf>"),
      "  A radial kernel.",
      "  gamma: double = 0.5",
      "  rule POSITIVE: gamma > 0"
    )
  )
  expect_identical(
    format(Kernel@At),
    c(
      paste0("<r8 variant ", ns, "@At of ", attr(Point, "r8_name"), ">"),
      "  x: double",
      "  rule X: x > 0"
    )
  )
  expect_output(print(Kernel@Rbf), "rule POSITIVE: gamma > 0", fixed = TRUE)
  expect_true(is.function(Kernel@Rbf))
  expect_identical(Kernel@Rbf()$gamma, 0.5)
  # Given where its value is expected, it is named.
  Svm <- new_struct("RulesSvm", fields = list(kernel = Kernel))
  e <- expect_error(Svm(kernel = Kernel@Rbf), class = "r8_value_error")
  expect_match(
    conditionMessage(e),
    paste0("  Received: the variant `", ns, "@Rbf` without its fields"),
    fixed = TRUE
  )
})

test_that("a table type, type_table(), and a table give their rules", {
  rules <- list(BP = rule(dbp < sbp), rule(sbp < 300))
  columns <- list(sbp = type_double(), dbp = type_double())
  Pressures <- new_table_type(
    "RulesPressures",
    columns = columns,
    rules = rules
  )
  given <- r8rules(Pressures)
  expect_identical(names(given), c("BP", ""))
  expect_identical(r8rules(type_table(columns = columns, rules = rules)), given)
  x <- Pressures(sbp = c(120, 135), dbp = c(80, 85))
  expect_identical(r8rules(x), given)
  expect_identical(r8rules(r8to_raven(x)), given)
  expect_identical(r8rules(Raven), list())
})

test_that("type_table() refuses the rules that a declared table type refuses", {
  columns <- list(a = type_double())
  refusal <- function(expr, name) {
    e <- expect_error(expr, class = "r8_error_declaration_failed")
    message <- conditionMessage(e)
    expect_match(message, name, fixed = TRUE)
    strsplit(message, "\n", fixed = TRUE)[[1L]][[2L]]
  }
  for (whole in list(
    rule(row_number() <= 3),
    rule(rank(a) <= 3),
    rule(n() > 9),
    rule(mean(a) > 9),
    rule(a > 0, when = n_distinct(a) > 1),
    rule(b > 0)
  )) {
    rules <- list(whole)
    unnamed <- refusal(
      type_table(columns = columns, rules = rules),
      "type_table()"
    )
    declared <- refusal(
      new_table_type("RulesWhole", columns = columns, rules = rules),
      "RulesWhole"
    )
    expect_identical(unnamed, declared)
  }
  expect_match(
    refusal(
      type_table(columns = columns, rules = list(rule(n() > 9))),
      "type_table()"
    ),
    "[rule_aggregate]",
    fixed = TRUE
  )
})

test_that("r8conform() holds every row against the rules of a table field", {
  Low <- new_struct(
    "RulesLow",
    fields = list(
      d = type_table(
        columns = list(a = type_double()),
        rules = list(rule(a <= 3))
      )
    )
  )
  x <- r8conform(list(d = data.frame(a = c(1, 3))), Low)
  expect_identical(x$d$a, c(1, 3))
  e <- expect_error(
    r8conform(list(d = data.frame(a = c(1, 3, 5, 2, 4))), Low),
    class = "r8_error_value_problems"
  )
  expect_match(conditionMessage(e), "rows 3, 5", fixed = TRUE)
})

test_that("a typed function and a generic give the rules of their parameters", {
  rules <- list(ORDER = rule(lo <= hi, description = "lo is at most hi."))
  clamp <- new_function(
    "rules_clamp",
    function(lo = arg(type_double()), hi = arg(type_double())) hi - lo,
    rules = rules
  )
  expect_identical(names(r8rules(clamp)), "ORDER")
  expect_identical(
    format(r8rules(clamp)[["ORDER"]]),
    c("<r8 rule ORDER> lo <= hi", "  lo is at most hi.")
  )
  rules_span <- generic(
    "rules_span",
    params(x, lo = arg(type_double()), hi = arg(type_double())),
    rules = rules
  )
  expect_identical(r8rules(rules_span), r8rules(clamp))
})

test_that("an object without rules is refused by its kind", {
  for (x in list(1, "a", type_double(), type_matrix(), rule(a > 0), mean)) {
    e <- expect_error(r8rules(x), class = "r8_error_not_rules_holder")
    expect_s3_class(e, "r8_type_error")
  }
  e <- expect_error(r8rules(iris), class = "r8_error_not_rules_holder")
  expect_match(conditionMessage(e), "r8to_raven(iris)", fixed = TRUE)
})

scenario(
  "F56",
  "the checks of a package's type are read as a list and used on other data",
  situation = "A user has a data frame of blood pressures and a package that declares a type of one patient with its checks. The user wants to see the checks, and to apply one of them to every row of the data frame.",
  risk = "The checks are code inside the type. The user copies one by hand and writes `<=` for `<`, and a wrong pressure passes.",
  result = "r8rules() gives the checks as a list, each with its name and its description, and r8to_raven() takes one of them by its name. A wrong pressure is refused under that name.",
  code = {
    Patient <- new_struct(
      "ScenarioRulesPatient",
      fields = list(
        sbp = type_double(),
        dbp = type_double(),
        age = type_double()
      ),
      rules = list(
        BP = rule(dbp < sbp, description = "dbp is below sbp."),
        ADULT = rule(age >= 18)
      )
    )
    checks <- r8rules(Patient)
    expect_identical(names(checks), c("BP", "ADULT"))
    pressures <- r8to_raven(
      data.frame(sbp = c(120, 135), dbp = c(80, 85)),
      rules = checks["BP"]
    )
    e <- expect_error(
      pressures$dbp <- c(80, 135),
      class = "r8_value_error"
    )
    expect_identical(e$problems$rule, "BP")
  }
)
