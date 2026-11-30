# test-118-messages.R
# ::R8::
# 2026- EDG rtemis.org

# The messages of a value that does not satisfy its type: the subject in R syntax, the requirement, the value
# found, the nearest name, hints for R objects, and the header.
# spec: R8/class-system#validation-messages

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
        w = vec(type_double(min = 0)),
        m = btree_map(type_integer(min = 0L)),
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
      "`msgform::P` has 4 type failures. [value_problems]\n",
      fixed = TRUE
    )
    expect_match(
      m,
      "`x` [above_max]\n    Expected:   a number at most 0\n    Received:   4",
      fixed = TRUE
    )
    expect_match(
      m,
      "`s` [not_in_values]\n    Expected:   one of \"linear\" or \"rbf\"\n    Received:   \"rbff\"",
      fixed = TRUE
    )
    expect_match(
      m,
      "Suggestion: replace \"rbff\" with \"rbf\", the nearest allowed value of `s`",
      fixed = TRUE
    )
    expect_match(
      m,
      "`w`: 1 value at `w[[2]]` [below_min]\n    Expected:   a number at least 0\n    Received:   -2",
      fixed = TRUE
    )
    expect_match(
      m,
      "`m`: 1 value at `m[[\"b\"]]` [below_min]\n    Expected:   an integer at least 0\n    Received:   -1",
      fixed = TRUE
    )
    p <- e$problems
    expect_identical(p$where, c("x", "s", "w[[2]]", "m[[\"b\"]]"))
    expect_identical(p$path, c("/x", "/s", "/w/1", "/m/b"))
    expect_identical(p$suggestion, c(NA, "rbf", NA, NA))
    json <- r8to_json(P(
      x = 0,
      s = "rbf",
      w = 1,
      m = list(a = 1L),
      k = K@Rbf(gamma = 1)
    ))
    bad <- sub('"type":"Rbf"', '"type":"Rbff"', json, fixed = TRUE)
    e <- tryCatch(r8from_json(P, bad), error = identity)
    expect_match(
      conditionMessage(e),
      "`k` [unknown_variant]\n    Expected:   a variant of `msgform::K`: \"Linear\" or \"Rbf\"\n    Received:   \"Rbff\"\n  Suggestion: replace \"Rbff\" with \"Rbf\", the nearest allowed value of `k`",
      fixed = TRUE
    )
  })
})

test_that("an unknown field names the nearest field, or lists the fields", {
  declare_in("msgunknown", {
    P <- new_struct(
      "P",
      fields = list(values = vec(type_double()), lo = type_double())
    )
    json <- r8to_json(P(values = 1, lo = 1))
    e <- tryCatch(
      r8from_json(P, sub('"values"', '"valeus"', json, fixed = TRUE)),
      error = identity
    )
    expect_match(
      conditionMessage(e),
      "`valeus` [unknown_field]\n    Expected:   a field of `msgunknown::P`: `values`, `lo`\n    Received:   `valeus`",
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
      "`zz` [unknown_field]\n    Expected:   a field of `msgunknown::P`: `values`, `lo`\n    Received:   `zz`",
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
      "`token` [pattern_mismatch]\n    Expected:   a string that matches \"^[a-z]+$\"\n    Received:   <sensitive>",
      fixed = TRUE
    )
    expect_match(
      m,
      "`dose` [above_max]\n    Expected:   a number at most 10\n    Received:   <sensitive>",
      fixed = TRUE
    )
  })
})

test_that("a long string is cut in a message", {
  declare_in("msgcut", {
    P <- new_struct("P", fields = list(s = type_character(pattern = "^a$")))
    e <- tryCatch(P(s = strrep("b", 100)), error = identity)
    expect_match(
      conditionMessage(e),
      paste0("Received:   \"", strrep("b", 40), "...\""),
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
      "`n` [na_value]\n    Expected:   an integer\n    Received:   NA\n  Suggestion: admit a missing value with `option()` in the type",
      fixed = TRUE
    )
    expect_identical(
      e$problems$hint,
      "admit a missing value with `option()` in the type"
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
      "`n` [r_length]\n    Expected:   one value\n    Received:   length 2",
      fixed = TRUE
    )
    e <- tryCatch(P(n = 1L, s = 1), error = identity)
    expect_match(
      conditionMessage(e),
      "`s` [r_type]\n    Expected:   a string\n    Received:   a numeric vector",
      fixed = TRUE
    )
  })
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
      "`msgskipped::P` from `x$lo <- value` has 1 cross-field rule violation. [value_problems]\n  rule 1 [rule_violation]\n    Expected:   lo < hi\n    Received:   lo = 3, hi = 2",
      fixed = TRUE
    )
    e <- tryCatch(p$lo <- 8, error = identity)
    expect_match(
      conditionMessage(e),
      "`lo` [above_max]\n    Expected:   a number at most 5\n    Received:   8",
      fixed = TRUE
    )
  })
})

test_that("a rule violation in a map names the key or the item in R", {
  declare_in("msgmappaths", {
    H <- new_struct(
      "H",
      fields = list(m = btree_map(type_double())),
      rules = list(rule(all(m, .x > 0), id = "POS"))
    )
    e <- tryCatch(H(m = list(a = 1, `2` = -1, `a/b` = -2)), error = identity)
    expect_identical(e$problems$where, c('m[["2"]]', 'm[["a/b"]]'))
    expect_identical(e$problems$path, c("/m/2", "/m/a~1b"))
    expect_match(
      conditionMessage(e),
      'rule `POS`: 2 values at `m[["2"]]`, `m[["a/b"]]` [rule_violation]',
      fixed = TRUE
    )
    O <- new_struct(
      "O",
      fields = list(om = index_map(type_double())),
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

test_that("list() is the empty map, and NULL stays absent", {
  declare_in("msgemptymap", {
    M <- new_struct(
      "M",
      fields = list(
        h = btree_map(type_double()),
        o = index_map(type_character()),
        oh = option(btree_map(type_double()))
      )
    )
    v <- M(h = list(), o = list())
    expect_length(v$h, 0L)
    expect_identical(names(v$o), character())
    expect_null(v$oh)
    expect_true(r8equal(v, r8from_json(M, r8to_json(v))))
    v$h <- list()
    expect_length(v$h, 0L)
    for (x in list(numeric(), character())) {
      expect_error(M(h = x, o = list()), class = "r8_error_value_problems")
    }
    expect_error(M(h = NULL, o = list()), class = "r8_error_value_problems")
  })
})

test_that("the problems of one kind in a vector are one group", {
  out <- declare_in("msg_many", {
    new_struct(
      "S",
      fields = list(
        x = vec(type_double(min = 0)),
        y = vec(type_double()),
        z = option(type_double())
      )
    )
  })
  msg <- function(...) conditionMessage(tryCatch(out(...), error = identity))
  m <- msg(x = c(1, -1, -2, 3, -4, -5, -6), y = c(1, NaN, Inf, NaN), z = NaN)
  expect_match(
    m,
    "`x`: 5 values at `x[[2]]`, `x[[3]]`, `x[[5]]`, `x[[6]]`, `x[[7]]` [below_min]\n    Expected:   a number at least 0\n    Received:   -1, -2, -4, -5, -6",
    fixed = TRUE
  )
  expect_match(
    m,
    "`y`: 2 values at `y[[2]]`, `y[[4]]` [nan_value]\n    Expected:   a number\n    Received:   NaN (2)",
    fixed = TRUE
  )
  expect_match(
    m,
    "`z` [nan_value]\n    Expected:   a number\n    Received:   NaN",
    fixed = TRUE
  )
  expect_match(
    m,
    "Suggestion: admit NaN with `nan = TRUE` in the type, where a calculation may give no number",
    fixed = TRUE
  )
  e <- tryCatch(out(x = c(-1, -2), y = 1), error = identity)
  expect_identical(e$problems$where, c("x[[1]]", "x[[2]]"))
})

test_that("a warning is a key and facts, which the binding words", {
  expect_identical(
    r8_message(
      "warn_package_leaves_stale",
      list(pkg = "pa", stale = c("pb::B", "global::C"), owners = c("pb", "")),
      "warning"
    )[["message"]],
    "Package 'pa' leaves `pb::B` (package 'pb'), `global::C` (the console) stale: each extends an earlier declaration of a type of 'pa'. Load or reinstall the package that declares each again. [package_leaves_stale]"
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
        change_types = c("pb::B", "pb::B"),
        changes = c("`x` is added", "`y` is removed")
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
      "The declaration of `a::P` leaves `a::Q` and `a::R` stale: each extends an earlier declaration. [declaration_leaves_stale]\n",
      "  Suggestion: declare `a::Q` and `a::R` again, parent before child"
    )
  )
  expect_identical(
    w$suggestions,
    list(list(text = "declare `a::Q` and `a::R` again, parent before child"))
  )
  expect_null(w$expected)
  expect_null(w$received)
  # The severity of a key is the catalog's.
  expect_error(
    r8_warn("unknown_column", name = "a", fields = "b"),
    "is a error"
  )
})
