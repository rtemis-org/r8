# test-156-records.R
# ::R8::
# 2026- EDG rtemis.org

# Messages as records: the condition's classes and fields, the text of a
# headline and its labeled lines, and the call of each suggestion, which R's
# parser reads back to the same call document.

# The canonical JSON text (RFC 8785) of `x`, a named list as an object and an
# unnamed list as an array.
canonical_json <- function(x) {
  quote_text <- function(s) {
    paste0("\"", gsub("\"", "\\\"", s, fixed = TRUE), "\"")
  }
  if (is.list(x) && !is.null(names(x))) {
    keys <- sort(names(x), method = "radix")
    members <- vapply(
      keys,
      function(k) paste0(quote_text(k), ":", canonical_json(x[[k]])),
      ""
    )
    return(paste0("{", paste(members, collapse = ","), "}"))
  }
  if (is.list(x)) {
    return(paste0(
      "[",
      paste(vapply(x, canonical_json, ""), collapse = ","),
      "]"
    ))
  }
  if (is.character(x)) {
    return(quote_text(x))
  }
  if (is.logical(x)) {
    return(tolower(as.character(x)))
  }
  format(x)
}

# The call document of an R call that a suggestion writes: a function of R8 by
# its name in the shell, its arguments by name, a name of a type object as
# `$type`, any other name as `$ref`, and `do.call(f, x)` as `$splice`.
call_document <- function(e, env = parent.frame()) {
  value <- function(x) {
    if (is.null(x)) {
      return(NULL)
    }
    if (is.symbol(x)) {
      v <- get0(as.character(x), envir = env)
      if (inherits(v, "r8_type")) {
        return(list("$type" = attr(v, "r8_name")))
      }
      return(list("$ref" = as.character(x)))
    }
    if (is.call(x)) {
      f <- as.character(x[[1L]])
      if (identical(f, "c") || identical(f, "list")) {
        return(lapply(as.list(x)[-1L], value))
      }
      return(document(x))
    }
    x
  }
  qualified <- function(f) {
    if (!f %in% getNamespaceExports("R8")) {
      return(f)
    }
    paste0("R8::", sub("^(r8|type_)", "", f))
  }
  document <- function(x) {
    f <- as.character(x[[1L]])
    if (identical(f, "do.call")) {
      return(list(
        "$function" = qualified(as.character(x[[2L]])),
        "$splice" = value(x[[3L]])
      ))
    }
    matched <- as.list(match.call(get(f, envir = env), x))[-1L]
    list(
      "$function" = qualified(f),
      arguments = lapply(matched, value)
    )
  }
  canonical_json(document(e))
}

test_that("a value where a type object is taken is a record of its kind", {
  P <- declare_in(
    "rec1",
    new_struct("Point", fields = list(x = type_double(), y = type_double()))
  )
  p <- P(x = 1, y = 2)
  e <- expect_error(r8upcast(p, p), class = "r8_error_not_struct_type")
  expect_identical(
    class(e),
    c(
      "r8_error_not_struct_type",
      "r8_type_error",
      "r8_argument_error",
      "r8_error",
      "error",
      "condition"
    )
  )
  expect_identical(
    conditionMessage(e),
    paste0(
      "`type` is a value, not a struct type. [not_struct_type]\n",
      "    Expected: an R8 struct type object\n",
      "    Received: <rec1::Point> x = 1, y = 2\n",
      "  Suggestion: r8schema(type) gives the type of a value"
    )
  )
  expect_identical(e[["code"]], "not_struct_type")
  expect_identical(e[["headline"]], "`type` is a value, not a struct type.")
  expect_identical(e[["expected"]], "an R8 struct type object")
  expect_identical(
    e[["received"]],
    list(
      kind = "value",
      class = "rec1::Point",
      text = "<rec1::Point> x = 1, y = 2"
    )
  )
  expect_identical(
    e[["suggestions"]][[1L]][["text"]],
    "r8schema(type) gives the type of a value"
  )
  expect_identical(e[["suggestions"]][[1L]][["call"]], "r8schema(type)")
  expect_null(e[["problems"]])
})

test_that("every argument of the wrong kind of object is an argument error, after the class of its kind", {
  P <- declare_in(
    "rec1b",
    new_struct("Point", fields = list(x = type_double(), y = type_double()))
  )
  r <- Raven(a = c(2, 1))
  # Each refusal, by its code, with the classes between its own and `r8_error`.
  cases <- list(
    list(
      quote(r8upcast(1, P)),
      "not_struct_value",
      c("r8_type_error", "r8_argument_error")
    ),
    list(
      quote(r8clean_names(1)),
      "not_r8_table",
      c("r8_type_error", "r8_argument_error")
    ),
    list(
      quote(r8check(1, rules = list(rule(a > 0)))),
      "not_tabular",
      c("r8_argument_error", "r8_value_error")
    ),
    list(
      quote(r8equal(1, 2)),
      "not_value",
      c("r8_type_error", "r8_argument_error")
    ),
    list(
      quote(r8variant_name(1)),
      "not_enum_value",
      c("r8_type_error", "r8_argument_error")
    ),
    list(
      quote(impl(1, target = P)),
      "not_trait",
      c("r8_declaration_error", "r8_argument_error")
    ),
    list(
      quote(r8set(r, values = 1)),
      "not_values",
      c("r8_argument_error", "r8_value_error")
    )
  )
  for (case in cases) {
    e <- expect_error(eval(case[[1L]]), class = "r8_argument_error")
    code <- paste0("r8_error_", case[[2L]])
    expect_identical(
      class(e),
      c(code, case[[3L]], "r8_error", "error", "condition"),
      info = deparse(case[[1L]])
    )
  }
})

test_that("a table given to a table constructor is a record with a conversion", {
  e <- expect_error(Raven(iris), class = "r8_error_raven_one_table")
  expect_identical(
    conditionMessage(e),
    paste0(
      "One argument is a table, not a column. [raven_one_table]\n",
      "    Expected: columns by name, such as Raven(a = 1:2)\n",
      "    Received: a `data.frame` of 150 rows and 5 columns\n",
      "  Suggestion: r8to_raven(x) converts a data frame or a table"
    )
  )
  expect_identical(
    e[["received"]],
    list(kind = "table", class = "data.frame", rows = 150L, columns = 5L)
  )
  expect_identical(
    class(e)[1:3],
    c("r8_error_raven_one_table", "r8_value_error", "r8_error")
  )
  e <- expect_error(Raven(list(a = 1)), class = "r8_error_raven_one_list")
  expect_match(
    conditionMessage(e),
    "  Suggestion: r8to_raven(x) converts a named list of columns",
    fixed = TRUE
  )
  e <- expect_error(Raven(matrix(1:4, 2)), class = "r8_error_raven_one_matrix")
  expect_match(
    conditionMessage(e),
    "    Received: a `matrix` of 2 rows and 2 columns\n",
    fixed = TRUE
  )
  e <- expect_error(Raven(1:3), class = "r8_error_raven_unnamed_column")
  expect_identical(
    conditionMessage(e),
    paste0(
      "The column has no name. [raven_unnamed_column]\n",
      "    Expected: columns by name, such as Raven(a = 1:2)\n",
      "    Received: a numeric vector of length 3"
    )
  )
  expect_identical(e[["suggestions"]], list())
})

test_that("an unknown column is a record with the nearest name", {
  r <- Raven(age = 1, sex = "f", bmi = 20)
  e <- expect_error(r$agee, class = "r8_error_unknown_column")
  expect_identical(
    conditionMessage(e),
    paste0(
      "`agee` is not a column of the table. [unknown_column]\n",
      "    Expected: one of the columns `age`, `sex`, or `bmi`\n",
      "    Received: the text \"agee\"\n",
      "  Suggestion: use the column `age`, whose name is nearest"
    )
  )
  expect_identical(
    e[["received"]],
    list(kind = "text", length = 1L, text = "agee")
  )
  expect_null(e[["suggestions"]][[1L]][["call"]])
  wide <- do.call(Raven, stats::setNames(as.list(1:10), paste0("c", 1:10)))
  e <- expect_error(wide[["zz"]], class = "r8_error_unknown_column")
  expect_match(
    conditionMessage(e),
    "    Expected: one of the columns `c1`, `c2`, `c3`, `c4`, `c5`, or 5 others\n",
    fixed = TRUE
  )
  expect_length(e[["suggestions"]], 0L)
})

test_that("each suggested call is R's line, which R's parser reads back to the core's call", {
  Vitals <- declare_in(
    "rec2",
    new_table_type("Vitals", columns = list(age = type_double()))
  )
  P <- declare_in(
    "rec2",
    new_struct("Point", fields = list(x = type_double()))
  )
  calls <- list(
    tryCatch(r8upcast(P(x = 1), P(x = 1)), error = identity),
    tryCatch(Raven(iris), error = identity),
    tryCatch(Raven(list(a = 1)), error = identity),
    tryCatch(Raven(matrix(1:4, 2)), error = identity),
    tryCatch(Vitals(data.frame(age = 1)), error = identity)
  )
  neutral <- c(
    "schema(type)",
    "to_raven(x)",
    "to_raven(x)",
    "to_raven(as.data.frame(x))",
    "convert(x, type = Vitals)"
  )
  for (i in seq_along(calls)) {
    s <- calls[[i]][["suggestions"]][[1L]]
    text <- s[["call"]]
    expect_true(startsWith(s[["text"]], paste0(text, " ")), info = text)
    # The document of the call that R's parser reads is the core's call,
    # which the shell writes in the neutral syntax.
    doc <- call_document(str2lang(text))
    expect_identical(r8_call_text(doc, "r"), text)
    expect_identical(r8_call_text(doc, "neutral"), neutral[[i]])
  }
})

test_that("a call document writes the member of the caller's value in each syntax", {
  doc <- "{\"$member\":\"site\",\"of\":{\"$variable\":\"tys\"}}"
  expect_identical(r8_call_text(doc, "r"), "tys$site")
  expect_identical(r8_call_text(doc, "neutral"), "tys[\"site\"]")
  # A name that R's parser reads only in backticks: a reserved word and a
  # name with a space.
  doc <- "{\"$member\":\"if\",\"of\":{\"$variable\":\"my var\"}}"
  expect_identical(r8_call_text(doc, "r"), "`my var`$`if`")
  expect_identical(
    eval(str2lang(r8_call_text(doc, "r")), list(`my var` = list(`if` = 1L))),
    1L
  )
})

test_that("R's syntax writes names and strings that R's parser reads back", {
  # The JSON text of the string `s`.
  json_string <- function(s) {
    parts <- vapply(
      utf8ToInt(s),
      function(c) {
        if (c == 34L) {
          "\\\""
        } else if (c == 92L) {
          "\\\\"
        } else if (c < 32L) {
          sprintf("\\u%04x", c)
        } else {
          intToUtf8(c)
        }
      },
      ""
    )
    paste0("\"", paste(parts, collapse = ""), "\"")
  }
  # A name that R does not read as a symbol, a reserved word among them, is
  # in backticks.
  for (n in c(
    "age",
    "if",
    "TRUE",
    "Sepal Length",
    ".1a",
    "a`b",
    "gr\u00f6\u00dfe"
  )) {
    text <- r8_call_text(paste0("{\"$ref\":", json_string(n), "}"), "r")
    expect_identical(str2lang(text), as.name(n), info = text)
  }
  expect_identical(r8_call_text("{\"$ref\":\"if\"}", "r"), "`if`")
  # Control characters, text other than ASCII, a combining mark, zero-width
  # and bidirectional controls, unassigned code points, and characters above
  # U+FFFF.
  for (s in c(
    "a\"b\\c'd",
    "\u0001\t\n\r\u007f",
    "gr\u00f6\u00dfe \U0001F600",
    "e\u0301\u200b\ufeff",
    "\U000E0001",
    "\u0080\u2028\u202e\u2066\u0378\U0002FFFE",
    "\u0001\u007f\u0080"
  )) {
    text <- r8_call_text(json_string(s), "r")
    expect_identical(eval(str2lang(text)), s, info = text)
  }
  # The form of R's print, for the code points that every UTF-8 session
  # escapes.
  if (l10n_info()[["UTF-8"]]) {
    for (s in c("a\u0001\u007f\a\v", "\u0080\u2028\u0378\U0002FFFE")) {
      expect_identical(r8_call_text(json_string(s), "r"), deparse(s))
    }
  }
})

test_that("a call document reads as R's call and as the shell's typed call", {
  doc <- paste0(
    "{\"$function\":\"R8::to_raven\",\"arguments\":{",
    "\"types\":{\"ratio\":{\"$function\":\"R8::double\",",
    "\"arguments\":{\"infinite\":true,\"nan\":true}}},",
    "\"x\":{\"$ref\":\"x\"}}}"
  )
  text <- r8_call_text(doc, "r")
  expect_identical(
    text,
    "r8to_raven(x, types = list(ratio = type_double(infinite = TRUE, nan = TRUE)))"
  )
  expect_identical(
    r8_call_text(doc, "neutral"),
    "to_raven(x, types = {ratio: double(infinite = true, nan = true)})"
  )
  expect_identical(call_document(str2lang(text)), doc)
})

test_that("the line Received describes what R holds", {
  # A count is an integer, as R's length() writes it.
  expect_identical(r8_received(NULL), list(kind = "null", class = "NULL"))
  expect_identical(r8_received(mean), list(kind = "function"))
  expect_identical(r8_received(list(1, 2)), list(kind = "list", length = 2L))
  expect_identical(
    r8_received(c(TRUE, NA)),
    list(kind = "logical", length = 2L)
  )
  expect_identical(
    r8_received(factor("a")),
    list(kind = "other", class = "factor")
  )
  expect_identical(r8_received(type_double()), list(kind = "field_type"))
  expect_identical(
    r8_received(Raven(a = 1:3)),
    list(kind = "value", class = "R8::Raven", rows = 3L, columns = 1L)
  )
})
