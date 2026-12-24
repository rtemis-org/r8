# test-145-calls.R
# ::R8::
# 2026- EDG rtemis.org

# Descriptions of parameters, the JSON Schema of a function's arguments, and
# documents of a call: r8check_call(), r8call_from_json(), and
# r8call_to_json().
#
# spec: R8/class-system#typed-functions

clip_of <- function(ns) {
  declare_in(ns, {
    Range <- new_struct(
      "Range",
      fields = list(lo = type_double(), hi = type_double())
    )
    new_function(
      "clip",
      function(
        x = arg(type_vec(type_double()), description = "The values."),
        lo = arg(type_double(), 0, description = "The lower bound."),
        hi = arg(type_double()),
        n = arg(
          type_integer(),
          NULL,
          description = "The count of `x`; its length where omitted."
        ),
        w = arg(optional(Range)),
        verbose = arg(type_logical(), FALSE, description = "Print progress.")
      ) {
        if (is.null(n)) {
          n <- length(x)
        }
        list(call = sys.call(), value = pmin(pmax(x, lo), hi), n = n)
      },
      rules = list(order = rule(lo <= hi), count = rule(n >= 1L)),
      description = "Clips values."
    )
  })
}

doc_of <- function(ns, args) {
  paste0('{"$function": "', ns, '::clip", "arguments": ', args, "}")
}

test_that("a parameter's description is in its declaration", {
  clip <- clip_of("call1")
  params <- r8_function_ir("call1::clip")[["params"]]
  of <- function(n) {
    Filter(function(p) is.list(p) && identical(p[["name"]], n), params)[[1L]]
  }
  expect_identical(of("x")[["description"]], "The values.")
  expect_identical(of("lo")[["description"]], "The lower bound.")
  out <- capture.output(print(clip))
  expect_true("    The lower bound." %in% out)
  # An untyped parameter with a description alone.
  g <- declare_in("call1", {
    new_function("g", function(x, v = arg(description = "A value.")) v)
  })
  v <- r8_function_ir("call1::g")[["params"]][[2L]]
  expect_null(v[["type"]])
  expect_identical(v[["description"]], "A value.")
  expect_true("  v  any" %in% capture.output(print(g)))
  expect_identical(g(1, 2), 2)
  e <- expect_error(
    r8to_json_schema(g),
    class = "r8_error_function_not_documented"
  )
  expect_match(conditionMessage(e), "`x` and `v`", fixed = TRUE)
  # Of several functions, the refusal names the one that no document can call.
  e <- expect_error(
    r8check_call(list(clip, g), "{}"),
    class = "r8_error_function_not_documented"
  )
  expect_match(conditionMessage(e), "`call1::g`", fixed = TRUE)
  # params() reads the same.
  p <- params(x, n = arg(type_integer(), description = "Draws."))
  expect_identical(unclass(p)[["descriptions"]], c("", "Draws."))
  expect_true("    Draws." %in% capture.output(print(p)))
  expect_error(
    params(x, n = arg(type_integer(), description = 1)),
    class = "r8_error_param_description_invalid"
  )
  # Outside a declaration, arg() still gives R's error for a missing argument.
  f <- function(v = arg(description = "A value.")) v
  expect_error(f(), "missing", class = "error")
})

test_that("r8to_json_schema() writes the schema of a function's arguments", {
  f <- declare_in("call2", {
    new_function(
      "f",
      function(
        x = arg(type_vec(type_double()), description = "The values."),
        lo = arg(type_double(), 0),
        n = arg(type_integer(), NULL, description = "The length of `x`."),
        z = arg(type_double(na = TRUE), NA)
      ) {
        x
      },
      description = "F."
    )
  })
  # The schema's text without its white space.
  s <- gsub("[[:space:]]", "", r8to_json_schema(f))
  has <- function(text) expect_true(grepl(text, s, fixed = TRUE), info = text)
  has('"title":"call2::f"')
  has('"description":"F."')
  has('"required":["x"]')
  has('"additionalProperties":false')
  has('"description":"Thevalues."')
  # A double's default is written with its fraction.
  has('"lo":{"type":"number","default":0.0}')
  has('"x-r8":{"decided_default":true}')
  has('"z":{"anyOf":[{"type":"number"},{"type":"null"}],"default":null}')
  dots <- declare_in("call2", {
    new_function("dots", function(x = arg(type_double()), ...) x)
  })
  expect_error(
    r8to_json_schema(dots),
    class = "r8_error_function_not_documented"
  )
})

test_that("r8check_call() reports every problem of a document", {
  clip <- clip_of("call3")
  ok <- r8check_call(
    list(clip),
    doc_of("call3", '{"x": [1, 2], "hi": 1, "n": 2, "w": null}')
  )
  expect_identical(nrow(ok), 0L)
  bad <- r8check_call(
    list(clip),
    doc_of("call3", '{"x": [1, "a"], "lo": "b", "zz": 1}')
  )
  expect_setequal(
    paste(bad[["code"]], bad[["path"]]),
    c(
      "unknown_argument /arguments/zz",
      "type_mismatch /arguments/x/1",
      "type_mismatch /arguments/lo",
      "missing_argument /arguments/hi"
    )
  )
  # The rules, with a constant default of an omitted argument; a rule over an
  # argument whose value the function decides is unchecked.
  rules <- r8check_call(
    list(clip),
    doc_of("call3", '{"x": [1], "hi": -1, "w": null}')
  )
  expect_identical(rules[["code"]], "rule_violation")
  expect_identical(rules[["rule"]], "order")
  expect_identical(attr(rules, "unchecked")[["rule"]], "count")
  # A call that holds has no rows, and its unchecked rules apart.
  held <- r8check_call(
    list(clip),
    doc_of("call3", '{"x": [1], "hi": 1, "w": null}')
  )
  expect_identical(nrow(held), 0L)
  expect_identical(attr(held, "unchecked")[["code"]], "rule_unchecked")
  # A name from the document is written with its control characters escaped
  # and cut.
  long <- r8check_call(
    list(clip),
    paste0(
      '{"$function": "call3::',
      strrep("a", 5000),
      '\\u001b", "arguments": {}}'
    )
  )
  expect_lt(nchar(long[["message"]]), 300L)
  expect_false(grepl("\033", long[["message"]], fixed = TRUE))
  # A function that the call does not admit.
  other <- r8check_call(
    list(clip),
    '{"$function": "call3::other", "arguments": {}}'
  )
  expect_identical(other[["code"]], "unknown_function")
  expect_error(
    r8check_call(list(), "{}"),
    class = "r8_error_not_typed_functions"
  )
  # The functions are a list, of one function too.
  e <- expect_error(
    r8check_call(clip, "{}"),
    class = "r8_error_not_typed_functions"
  )
  expect_identical(
    conditionMessage(e),
    paste0(
      "`functions` must be a list of typed functions, not a typed function. [not_typed_functions]\n",
      "    Expected: a list of typed functions of new_function()\n",
      "    Received: the typed function `call3::clip`\n",
      "  Suggestion: list(clip) gives a list of the typed function"
    )
  )
  expect_error(
    r8call_from_json(clip, "{}"),
    class = "r8_error_not_typed_functions"
  )
})

test_that("r8call_from_json() runs a call that holds and raises one that does not", {
  clip <- clip_of("call4")
  out <- r8call_from_json(
    list(clip),
    doc_of("call4", '{"x": [-1, 0.5, 3], "hi": 1, "w": {"lo": 0, "hi": 1}}')
  )
  expect_identical(out[["value"]], c(0, 0.5, 1))
  # Omitted arguments take their defaults, and the call shows names, not values.
  expect_identical(out[["n"]], 3L)
  expect_identical(deparse(out[["call"]]), "clip(x = x, hi = hi, w = w)")
  e <- expect_error(
    r8call_from_json(
      list(clip),
      doc_of("call4", '{"x": [1], "lo": 2}')
    ),
    class = "r8_error_value_problems_argument"
  )
  expect_match(conditionMessage(e), "`hi` is required.", fixed = TRUE)
  expect_identical(e[["problems"]][["code"]], "missing_argument")
  # A rule over an argument whose value the function decides holds where the
  # call omits it, and the body decides the value.
  out <- r8call_from_json(
    list(clip),
    doc_of("call4", '{"x": [], "hi": 1, "w": null}')
  )
  expect_identical(out[["n"]], 0L)
  # null is the value null, which a parameter whose type admits no absent value
  # refuses; the suggestion is to omit the argument.
  e <- expect_error(
    r8call_from_json(
      list(clip),
      doc_of("call4", '{"x": [1], "lo": null, "n": null, "hi": 1, "w": null}')
    ),
    class = "r8_error_value_problems_argument"
  )
  expect_identical(
    e[["problems"]][["path"]],
    c("/arguments/lo", "/arguments/n")
  )
  expect_match(
    conditionMessage(e),
    "omit `lo` to take its default",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "omit `n`, whose value the function decides",
    fixed = TRUE
  )
  # Each problem's sentence states the omission as an action, and the column
  # `suggestion` holds a nearest name alone.
  expect_identical(
    e[["problems"]][["message"]],
    c(
      "`lo` must be a value of type double; omit `lo` to take its default.",
      "`n` must be a value of type integer; omit `n`, whose value the function decides."
    )
  )
  expect_identical(
    e[["problems"]][["suggestion"]],
    c(NA_character_, NA_character_)
  )
})

test_that("r8call_to_json() writes a document that reads back", {
  clip <- clip_of("call5")
  Range <- declare_in("call5", {
    new_struct("Range", fields = list(lo = type_double(), hi = type_double()))
  })
  doc <- r8call_to_json(clip, c(-1, 3), hi = 1, w = Range(lo = 0, hi = 1))
  expect_s3_class(doc, "json")
  expect_identical(
    unclass(doc),
    paste0(
      '{"$function":"call5::clip","$types":{"call5::Range":1},',
      '"arguments":{"hi":1,"w":{"hi":1,"lo":0},"x":[-1,3]}}'
    )
  )
  expect_identical(r8call_from_json(list(clip), doc)[["value"]], c(0, 1))
  # A field without a value and without a default is left out, a missing value
  # is `null`, the names of a sorted map are in the order of the document, and
  # a text that names a level is written as that level of a factor.
  Limits <- declare_in("call5", {
    new_struct(
      "Limits",
      fields = list(
        lo = type_double(),
        hi = field(type_double(na = TRUE), default = 9),
        range = optional(Range)
      )
    )
  })
  limits <- declare_in("call5", {
    new_function(
      "limits",
      function(
        x = arg(Limits),
        of = arg(type_btree_map(type_double())),
        side = arg(type_factor(c("left", "right")))
      ) {
        x@lo
      }
    )
  })
  expect_identical(
    unclass(converted(r8call_to_json(
      limits,
      Limits(lo = 1, hi = NA_real_),
      of = c(b = 1, a = 2),
      side = "right"
    ))),
    paste0(
      '{"$function":"call5::limits","$types":{"call5::Limits":1},',
      '"arguments":{"of":{"a":2,"b":1},"side":["right"],"x":{"hi":null,"lo":1}}}'
    )
  )
  # Arguments by position, every parameter included.
  expect_match(
    r8call_to_json(clip, 1, 0, 1, 1L, NULL, TRUE),
    '"verbose":true',
    fixed = TRUE
  )
  expect_error(
    r8call_to_json(clip, 1, lo = 2, hi = 1, n = 1L, w = NULL),
    class = "r8_error_value_problems_argument"
  )
  e <- expect_error(
    r8call_to_json(clip, "a", hi = 1, w = NULL),
    class = "r8_error_value_problems_argument"
  )
  expect_identical(e[["problems"]][["path"]], "/arguments/x")
  expect_error(
    r8call_to_json(clip, 1, zz = 2),
    class = "r8_error_call_arguments_unmatched"
  )
  # A parameter named `f` is given by name.
  g <- declare_in(
    "call5",
    new_function("g", function(f = arg(type_double())) f)
  )
  expect_match(r8call_to_json(g, f = 1), '"arguments":{"f":1}', fixed = TRUE)
  # The refusal of a function that is not typed names the expression that the
  # call writes first.
  e <- expect_error(
    r8call_to_json(sum, 1, 2),
    class = "r8_error_not_typed_function"
  )
  expect_match(
    conditionMessage(e),
    "`sum` must be a typed function, not a function.",
    fixed = TRUE
  )
})

test_that("r8call_to_json() signals the message of the call that it writes", {
  # A function whose parameter `verbosity` has the default `default`.
  verbose <- function(name, default) {
    fn <- eval(bquote(function(
      v = arg(type_vec(type_double())),
      n = arg(type_integer()),
      w = arg(type_btree_map(type_double()), NULL, description = "Weights."),
      verbosity = arg(
        type_integer(min = 0L, whole_doubles = TRUE),
        .(default),
        description = "The verbosity."
      )
    ) {
      NULL
    }))
    declare_in("call8", new_function(name, fn))
  }
  # One message, whose record is that of the call for the same arguments, a
  # scalar that a test converts and values that the validator decides.
  same <- function(f, ...) {
    called <- signaled(f(...))
    written <- signaled(r8call_to_json(f, ...))
    expect_identical(written, called)
    length(written)
  }
  f <- verbose("f", 1L)
  expect_identical(same(f, 1:3, 2), 1L)
  expect_identical(same(f, n = 2, w = c(b = 2, a = 1), v = 1:3), 1L)
  expect_identical(same(f, c(1, 2), 2L), 0L)
  # The parameter `verbosity` of the function: given, a default
  # of 0, and a default that the function decides, which is 1.
  expect_identical(same(f, 1:3, 2, verbosity = 0), 0L)
  expect_identical(same(f, 1:3, 2, verbosity = 2L), 1L)
  expect_identical(same(verbose("quiet", 0L), 1:3, 2), 0L)
  expect_identical(same(verbose("decides", NULL), 1:3, 2), 1L)
  # A function without the parameter signals its changes.
  g <- declare_in("call8", {
    new_function("g", function(x = arg(type_double())) x)
  })
  expect_identical(same(g, 1L), 1L)
  # A refused call signals nothing, and leaves nothing for the next one.
  said <- signaled({
    expect_error(
      r8call_to_json(f, 1:3, 2.5),
      class = "r8_error_value_problems_argument"
    )
    r8call_to_json(g, 1)
  })
  expect_length(said, 0L)
  # A document holds stored forms: neither reader signals a message.
  doc <- '{"$function":"call8::g","arguments":{"x":1}}'
  expect_length(signaled(r8check_call(list(g), doc)), 0L)
  expect_length(signaled(r8call_from_json(list(g), doc)), 0L)
})

test_that("the roclet writes a described parameter's @param", {
  skip_if_not_installed("roxygen2")
  clip <- clip_of("call6")
  env <- new.env()
  assign("clip", clip, envir = env)
  block <- roxygen2::parse_text(
    "#' Clip\n#'\n#' @param hi Double: The upper bound.\nclip <- clip\n",
    env = env
  )[[1L]]
  out <- generic_block(block, list(block), env)
  params <- Filter(function(t) identical(t$tag, "param"), out$tags)
  texts <- stats::setNames(
    vapply(params, function(t) t$val$description, ""),
    vapply(params, function(t) t$val$name, "")
  )
  expect_identical(texts[["lo"]], "Double: The lower bound.")
  expect_identical(texts[["x"]], "Vector of double: The values.")
  expect_identical(texts[["verbose"]], "Logical: Print progress.")
  block <- roxygen2::parse_text(
    "#' Clip\n#'\n#' @param lo The bound.\nclip <- clip\n",
    env = env
  )[[1L]]
  expect_error(
    generic_block(block, list(block), env),
    class = "r8_error_param_described_twice"
  )
})

test_that("the schema writes each rule's text, as a print writes the rule", {
  f <- declare_in("call7", {
    new_function(
      "f",
      function(
        lo = arg(type_double()),
        hi = arg(type_double()),
        v = arg(type_vec(type_double()))
      ) {
        1
      },
      rules = list(
        order = rule(lo <= hi, description = "lo is at most hi."),
        rule(length(v) >= 1L && (lo + 1) * 2 <= hi),
        rule(all(v, .x > 0) || !is.null(v))
      )
    )
  })
  s <- gsub("[[:space:]]+", " ", r8to_json_schema(f))
  expect_match(s, '"text": "lo <= hi"', fixed = TRUE)
  expect_match(s, '"description": "lo is at most hi."', fixed = TRUE)
  # R's print of the function holds R's text of each rule, and the schema, a
  # document, the host-neutral text, which writes the integer 1L as 1 and the
  # double 1 as 1.0.
  shown <- utils::capture.output(print(f))
  for (r in r8_function_ir("call7::f")[["rules"]]) {
    text <- r8_rule_text(r[["invariant"]])
    expect_true(any(grepl(text, shown, fixed = TRUE)), info = text)
  }
  expect_true(any(grepl(
    "length(v) >= 1L && (lo + 1) * 2 <= hi",
    shown,
    fixed = TRUE
  )))
  expect_match(
    s,
    '"text": "length(v) >= 1 && (lo + 1.0) * 2.0 <= hi"',
    fixed = TRUE
  )
})
