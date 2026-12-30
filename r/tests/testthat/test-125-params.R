# test-125-params.R
# ::R8::
# 2026- EDG rtemis.org

# The parameters of generics and trait methods, with their types and defaults:
# params(), arg(), return types, and impl_method().

# The IR of the one method of the trait of a generic.
method_ir <- function(g) {
  R8:::r8_trait_ir(attr(g, "r8_trait"))[["methods"]][[1L]]
}

test_that("params() reads names, types, defaults, and dots", {
  p <- params(
    x,
    y,
    n = arg(type_integer(min = 0L), 1L),
    m = length(x),
    "..."
  )
  expect_s3_class(p, "r8_params")
  expect_identical(p[["names"]], c("x", "y", "n", "m", "..."))
  expect_identical(p[["formals"]][["n"]], 1L)
  expect_identical(p[["formals"]][["m"]], quote(length(x)))
  expect_identical(p[["formals"]][["x"]], quote(expr = ))
  expect_identical(p[["types"]][[3L]], type_integer(min = 0L))
  expect_null(p[["types"]][[4L]])
  expect_output(print(p), "m = length(x)", fixed = TRUE)

  # Nothing but the types is evaluated.
  expect_no_error(params(
    x,
    n = stop("evaluated"),
    k = arg(type_double(), stop("evaluated"))
  ))
})

test_that("the IR of parameters holds types, constant, decided, and host defaults", {
  g <- declare_in("par1", {
    generic(
      "fit",
      params(
        x,
        tol = arg(type_double(min = 0), 1e-3),
        n = arg(optional(type_integer()), description = "The length of `x`."),
        ids = arg(type_vec(type_integer()), c(1L, -2L)),
        weights = arg(optional(type_vec(type_double())), NULL),
        label = arg(type_character(allow_missing = TRUE)),
        seed = 1L,
        gain = arg(type_double(allow_missing = TRUE), NA),
        rate = 1,
        "..."
      )
    )
  })
  ir <- method_ir(g)[["params"]]
  expect_identical(ir[[1L]], "x")
  expect_identical(ir[[2L]][["type"]][["min"]], 0)
  expect_identical(ir[[2L]][["default"]], 0.001)
  expect_identical(
    ir[[3L]],
    list(
      name = "n",
      type = list(kind = "option", inner = list(kind = "integer")),
      default = NULL,
      description = "The length of `x`."
    )
  )
  expect_identical(ir[[4L]][["default"]], list(1L, -2L))
  # The default `null` of an option is a member of the IR, written `NULL`, and
  # so is the missing value of a type that admits it, written `NA`; a
  # required parameter has none.
  expect_true("default" %in% names(ir[[5L]]))
  expect_null(ir[[5L]][["default"]])
  expect_true("default" %in% names(ir[[8L]]))
  expect_null(ir[[8L]][["default"]])
  expect_false("default" %in% names(ir[[6L]]))
  expect_identical(
    ir[[7L]],
    list(
      name = "seed",
      host_default = list(host = "r", text = "1L")
    )
  )
  expect_identical(ir[[9L]][["host_default"]], list(host = "r", text = "1"))
  expect_identical(ir[[10L]], "...")
  # A constant default is the formal's value, the missing value of an option
  # of a scalar in its stored form; an untyped default stays an expression.
  expect_identical(
    formals(g)[["ids"]],
    c(1L, -2L)
  )
  formals(g)[["ids"]] <- quote(ids_value)
  expect_identical(
    formals(g),
    as.pairlist(alist(
      x = ,
      tol = 1e-3,
      n = NULL,
      ids = ids_value,
      weights = NULL,
      label = ,
      seed = 1L,
      gain = NA_real_,
      rate = 1,
      ... =
    ))
  )
  # A generic of two dispatched parameters marks each in its IR.
  g <- declare_in(
    "par1",
    generic("combine", params(x, y), dispatch = c("x", "y"))
  )
  expect_identical(
    method_ir(g)[["params"]],
    list(list(name = "x", dispatch = TRUE), list(name = "y", dispatch = TRUE))
  )
})

test_that("arg() is the one declaration of a typed parameter", {
  # A type is written as a field writes it, inside arg(), the one function
  # that declares a parameter; a constant default is kept in its stored form.
  expect_identical(
    names(formals(arg)),
    c("type", "default", "...", "description", "columns_of")
  )
  expect_length(grep("^arg_", getNamespaceExports("R8"), value = TRUE), 0L)
  p <- params(
    x,
    a = arg(type_vec(type_double()), c(1, 2)),
    b = arg(type_integer(allow_missing = TRUE), NA)
  )
  expect_identical(p[["types"]][[2L]], type_vec(type_double()))
  expect_identical(p[["formals"]][["a"]], c(1, 2))
  expect_identical(p[["types"]][[3L]], type_integer(allow_missing = TRUE))
  expect_identical(p[["formals"]][["b"]], NA)
})

test_that("arg() is recognized as a function, under any name", {
  typed <- arg
  p <- params(
    x,
    a = R8::arg(R8::type_double(min = 0)),
    b = typed(type_integer(max = 3L))
  )
  expect_identical(p[["types"]][[2L]], type_double(min = 0))
  expect_identical(p[["types"]][[3L]], type_integer(max = 3L))
  # Another function of the same name is refused (`test-108-words.R`).
  local({
    arg <- function(...) 7
    expect_error(
      params(x, a = arg(type_double())),
      class = "r8_error_word_ambiguous"
    )
  })
})

test_that("each call of params() reads the functions that its names give then", {
  qualified <- function() {
    params(
      x,
      a = R8::arg(R8::type_double(min = 0)),
      b = R8::arg(R8::type_double())
    )
  }
  bare <- function() params(x, a = arg(type_double()))
  expect_identical(qualified()[["types"]][[2L]], type_double(min = 0))
  expect_identical(qualified()[["types"]][[3L]], type_double())
  expect_identical(bare()[["types"]][[2L]], type_double())
  `::` <- function(pkg, name) function(...) 7
  arg <- function(...) 7
  expect_null(qualified()[["types"]][[2L]])
  expect_error(bare(), class = "r8_error_word_ambiguous")
  rm(`::`, arg)
  expect_identical(qualified()[["types"]][[2L]], type_double(min = 0))
  expect_identical(bare()[["types"]][[2L]], type_double())
})

test_that("a type in a variable is a parameter's type", {
  Positive <- type_double(exclusive_min = 0)
  Point <- declare_in(
    "par2",
    new_struct("Point", fields = list(x = type_double()))
  )
  p <- params(
    x,
    a = arg(Positive, 1),
    b = arg(Point),
    c = arg(type_vec(Positive))
  )
  expect_identical(p[["types"]][[2L]], Positive)
  expect_identical(p[["formals"]][["a"]], 1)
  expect_identical(p[["types"]][[4L]], type_vec(Positive))
  g <- declare_in("par2", generic("shift", params(x, by = arg(Point))))
  expect_identical(
    method_ir(g)[["params"]][[2L]][["type"]],
    list(kind = "named", name = "par2::Point")
  )
})

test_that("params() refuses what declares no parameter", {
  refused <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  refused(params(), "params_empty")
  refused(params("..."), "params_first_not_name")
  refused(params(x, x), "param_declared_twice")
  refused(params(x, ), "params_argument_empty")
  refused(params(x, y = ), "param_value_empty")
  refused(params(x, "y"), "param_name_quoted")
  refused(params(x, length(y)), "params_argument_unnamed")
  refused(params(x, arg(type_integer())), "params_argument_unnamed")
  refused(params(x, ... = arg(type_double())), "params_dots_typed")
  refused(params(x, `a b` = 1), "param_name_invalid")
  # A name outside ASCII, which R reads as a symbol in a UTF-8 session alone.
  refused(
    do.call(params, setNames(list(quote(x), 1), c("", "gr\u00f6\u00dfe"))),
    "param_name_invalid"
  )
  refused(params(x, n = arg()), "param_arg_empty")
  refused(params(x, n = arg(type_double(), 1, "d")), "param_arg_positional")
  refused(params(x, n = arg(type_double(), 1, , "x")), "param_arg_positional")
  refused(
    params(x, n = arg(type_double(), 1, desc = "x")),
    "param_arg_positional"
  )
  refused(
    params(x, n = arg(type_double(), 1, foo = "x")),
    "unknown_arg_parameter"
  )
  refused(
    params(
      x,
      n = arg(type_double(), 1, description = "d", columns_of = "y", "z")
    ),
    "param_arg_extra"
  )
  refused(
    params(x, n = arg(type = type_double(), type = type_integer())),
    "param_arg_unmatched"
  )
  refused(params(x, quote), "param_name_reserved")
  refused(params(x, withVisible = 1), "param_name_reserved")
  refused(params(x, a = R8::Raven), "param_default_is_type")
  refused(
    params(x, v = arg(type_vec(type_integer()), c(1L, TRUE))),
    "default_mixes_kinds"
  )
  f <- function(...) params(x, ...)
  refused(f(1), "params_dots_bare")
})

test_that("a type is evaluated once, and a condition of R stands at its type", {
  evaluated <- character()
  noted <- function(name, type = type_integer()) {
    evaluated <<- c(evaluated, name)
    type
  }
  g <- declare_in(
    "par9",
    generic("counted", params(x, a = arg(noted("a")), b = arg(noted("b"), 1L)))
  )
  expect_identical(evaluated, c("a", "b"))
  # Every type is evaluated before the first refusal is raised.
  evaluated <- character()
  expect_error(
    params(x, a = arg(noted("a"), description = 1), b = arg(noted("b"))),
    class = "r8_error_param_description_invalid"
  )
  expect_identical(evaluated, c("a", "b"))
  # No default is evaluated: the name of a parameter is not looked up.
  forced <- FALSE
  f <- function(n) params(x, n, m = n)
  p <- f({
    forced <- TRUE
    1
  })
  expect_false(forced)
  expect_identical(p[["formals"]][["m"]], quote(n))
  # Nor is the default of arg() without a type, which may be one.
  f <- function(Type) params(x, n = arg(default = Type))
  p <- f({
    forced <- TRUE
    1
  })
  expect_false(forced)
  expect_identical(p[["formals"]][["n"]], quote(Type))
  expect_false(isNamespaceLoaded("stats4"))
  p <- params(x, n = arg(default = stats4::mle))
  expect_false(isNamespaceLoaded("stats4"))
  expect_identical(p[["formals"]][["n"]], quote(stats4::mle))
  # A type that raises an error is evaluated once too.
  k <- 0L
  expect_error(
    params(
      x,
      a = arg({
        k <- k + 1L
        stop("no type")
      })
    ),
    class = "r8_error_param_evaluation_failed"
  )
  expect_identical(k, 1L)
  # A type object that R refuses to register raises its own condition, unless
  # an earlier part of the call is refused.
  broken <- structure(list(), class = "S7_class")
  raises <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  raises(params(x, n = arg(broken)), "host_class_s7_invalid")
  raises(params(x, a = arg(1), b = arg(broken)), "param_type_invalid")
  raises(params(x, a = arg(broken), b = arg(1)), "host_class_s7_invalid")
  raises(
    params(x, a = arg(broken, description = 1)),
    "param_description_invalid"
  )
  # An object of a type's class that holds no type is none.
  raises(
    params(x, n = arg(structure(list(1), class = "r8_trait"))),
    "param_type_invalid"
  )
  expect_error(
    params(x, `a b` = arg(broken)),
    class = "r8_error_param_name_invalid"
  )
  expect_error(
    params(x, n = arg(broken), n),
    class = "r8_error_param_declared_twice"
  )
})

test_that("an interrupt while a type is evaluated ends the declaration", {
  skip_on_os("windows")
  # A script that starts this file with `&` ignores SIGINT.
  later <- FALSE
  read <- function() {
    params(
      x,
      a = arg({
        tools::pskill(Sys.getpid(), tools::SIGINT)
        for (i in seq_len(200L)) {
          Sys.sleep(0.01)
        }
        type_integer()
      }),
      b = arg({
        later <<- TRUE
        type_integer()
      })
    )
  }
  out <- tryCatch(read(), interrupt = function(cnd) "interrupted")
  expect_identical(out, "interrupted")
  expect_false(later)
  # The functions that the interrupted call names are read by the next one.
  p <- params(x, n = arg(type_integer()))
  expect_identical(p[["types"]][[2L]], type_integer())
})

test_that("a declaration states every parameter that does not read", {
  e <- expect_error(
    declare_in(
      "par10",
      generic(
        "two",
        params(x, a = arg(type_integer(), "a"), b = arg(type_character(), 1L))
      )
    ),
    class = "r8_error_declaration_failed"
  )
  expect_match(
    conditionMessage(e),
    "default of `a` must be an integer vector, not a character vector",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "default of `b` must be a character vector, not an integer vector",
    fixed = TRUE
  )
})

test_that("params() refuses a type outside arg() and arg() outside a parameter", {
  refused <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  Prob <- type_double(min = 0, max = 1)
  Point <- declare_in(
    "par3",
    new_struct("Point", fields = list(x = type_double()))
  )
  Fits <- declare_in(
    "par3",
    new_trait("Fits", methods = list(fits = trait_method(params(x))))
  )
  refused(params(x, n = type_integer()), "param_default_is_type")
  refused(params(x, n = type_position()), "param_default_is_type")
  refused(params(x, n = type_civil_datetime()), "param_default_is_type")
  refused(params(x, n = type_r_double()), "param_default_is_type")
  # Every exported constructor of a field type is a type at a default.
  # NAMESPACE lists the exports: load_all() exports every function.
  namespace <- readLines(system.file("NAMESPACE", package = "R8"))
  exported <- sub(
    "^export\\((.*)\\)$",
    "\\1",
    grep("^export\\(type_", namespace, value = TRUE)
  )
  expect_setequal(
    setdiff(TYPE_CONSTRUCTORS, c("host_class", "field", "optional")),
    exported
  )
  refused(params(x, n = Prob), "param_default_is_type")
  refused(params(x, n = Point), "param_default_is_type")
  refused(params(x, n = R8::type_vec(Prob)), "param_default_is_type")
  refused(params(x, n = arg(Prob, Point)), "param_default_is_type")
  refused(
    params(x, n = arg(type_vec(arg(type_double())))),
    "param_type_is_declaration"
  )
  refused(params(x, n = c(arg(type_double()), 1)), "param_arg_nested")
  refused(
    params(x, n = arg(type_double(), arg(type_double()))),
    "param_default_calls_arg"
  )
  refused(params(x, n = arg(Fits)), "param_type_trait")
  refused(params(x, n = arg("double")), "param_type_invalid")
  refused(params(x, n = arg(type_double(lo = 0))), "param_evaluation_failed")
  refused(
    params(x, n = arg(type_double(min = 0, exclusive_min = 0))),
    "param_evaluation_failed"
  )
  # A default that is a type, and one that reads another parameter.
  p <- params(x, type = arg(default = Point))
  expect_identical(p[["formals"]][["type"]], quote(Point))
  expect_no_error(params(x, Point, n = Point))
})

test_that("a constant default is checked against its type at the declaration", {
  refused <- function(expr, code) {
    expect_error(declare_in("par4", expr), class = paste0("r8_error_", code))
  }
  refused(
    generic("f1", params(x, n = arg(type_integer(min = 0L), -1L))),
    "declaration_failed"
  )
  # `NULL` is the default of `optional()` alone, of any type.
  e <- refused(
    generic("f1", params(x, n = arg(type_integer(), NULL))),
    "declaration_failed"
  )
  expect_match(
    conditionMessage(e),
    "leave `default` out, or write the type as `optional(type_integer())` [default_null]",
    fixed = TRUE
  )
  expect_no_error(declare_in("par4", {
    generic("f0", params(x, n = arg(optional(type_integer()), NULL)))
  }))
  # The missing value of an option of a scalar is `NA`. The problem names
  # the parameter.
  e <- refused(
    generic("f1", params(x, n = arg(type_integer(allow_missing = TRUE), NULL))),
    "declaration_failed"
  )
  expect_match(
    conditionMessage(e),
    "[default_null]",
    fixed = TRUE
  )
  expect_problem_at(e, "default_null at /methods/0/params/1/default")
  expect_match(
    conditionMessage(e),
    "the default of `n` must be a value of its type, not `NULL`; leave `default` out, or write `NA` [",
    fixed = TRUE
  )
  # A parameter after the boundary `"*"`.
  e <- refused(
    generic("f1", params(x, "*", a = arg(type_integer(), "a"))),
    "declaration_failed"
  )
  expect_match(
    conditionMessage(e),
    "the default of `a` must be an integer vector, not a character vector",
    fixed = TRUE
  )
  expect_problem_at(e, "default_invalid at /methods/0/params/1/default")
  e <- refused(
    new_trait(
      "T1",
      methods = list(
        a = trait_method(params(x)),
        b = trait_method(params(
          x,
          n = arg(type_double(allow_missing = TRUE), NULL)
        ))
      )
    ),
    "declaration_failed"
  )
  expect_match(
    conditionMessage(e),
    "[default_null]",
    fixed = TRUE
  )
  expect_problem_at(e, "default_null at /methods/1/params/1/default")
  e <- refused(
    new_function(
      "f3",
      function(n = arg(type_double(allow_missing = TRUE), NULL)) n
    ),
    "declaration_failed"
  )
  expect_match(
    conditionMessage(e),
    "[default_null]",
    fixed = TRUE
  )
  expect_problem_at(e, "default_null at /params/0/default")
  # An R value of the type: the JSON form of a date is not a Date.
  refused(
    generic("f1", params(x, d = arg(type_date(), "2026-01-01"))),
    "declaration_failed"
  )
  # A typed default is a value, not an expression of R.
  e <- refused(
    generic("f1", params(x, d = arg(type_date(), as.Date("2026-01-01")))),
    "declaration_failed"
  )
  expect_match(
    conditionMessage(e),
    "the default of parameter `d` must be a constant, such as 1 or c(1, 2), not the expression `as.Date(\"2026-01-01\")`",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "write `arg(optional(type))`, and `if (is.null(d)) d <- as.Date(\"2026-01-01\")` in the body",
    fixed = TRUE
  )
  g <- declare_in("par4", {
    generic(
      "f2",
      params(
        x,
        w = arg(type_double(), -Inf),
        v = arg(type_vec(type_double(allow_missing = TRUE)), c(1, NA)),
        h = arg(
          optional(host_class("function")),
          description = "The function to apply; `identity` where omitted."
        )
      )
    )
  })
  ir <- method_ir(g)[["params"]]
  expect_identical(ir[[2L]][["default"]], "-Infinity")
  expect_identical(ir[[3L]][["default"]], list(1, NULL))
  expect_identical(ir[[4L]][["type"]][["kind"]], "option")
  expect_true("default" %in% names(ir[[4L]]))
})

test_that("a rule over constant defaults is checked at the declaration", {
  refused <- function(expr, says, at = "/rules/0") {
    e <- expect_error(
      declare_in("par5", expr),
      class = "r8_error_declaration_failed"
    )
    expect_match(conditionMessage(e), "[default_violates_rule]", fixed = TRUE)
    # The rule by its position from 1, without a second name of its place.
    expect_match(conditionMessage(e), says, fixed = TRUE)
    expect_problem_at(e, paste("default_violates_rule at", at))
    expect_no_match(conditionMessage(e), "rule 0|: the defaults")
  }
  refused(
    new_function(
      "f1",
      function(x = arg(type_vec(type_double())), n = arg(type_integer(), 0L)) {
        head(x, n)
      },
      rules = list(rule(n > 0))
    ),
    "- the defaults violate rule 1 at"
  )
  # A generic's rule over its defaults, which every method takes.
  refused(
    generic(
      "f2",
      params(x, lo = arg(type_double(), 1), hi = arg(type_double(), 0)),
      rules = list(rule(lo <= hi))
    ),
    "- the defaults violate rule 1 at lo = 1, hi = 0",
    at = "/methods/0/rules/0"
  )
  # The missing value of an atomic option is a constant default.
  refused(
    new_function(
      "f3",
      function(seed = arg(type_integer(allow_missing = TRUE), NA)) seed,
      rules = list(rule(!is.na(seed)))
    ),
    "- the defaults violate rule 1 at seed = NA"
  )
  # A rule that does not evaluate over the defaults: a division by 0.
  refused(
    new_function(
      "f5",
      function(a = arg(type_double(), 1), n = arg(type_double(), 0)) a / n,
      rules = list(rule(a / n > 0))
    ),
    "- rule 1 does not evaluate over the defaults"
  )
  # A struct with a required field: its rule over the other fields.
  refused(
    new_struct(
      "S1",
      fields = list(
        x = field(type_double()),
        lo = field(type_double(), default = 1),
        hi = field(type_double(), default = 0)
      ),
      rules = list(rule(x >= lo), rule(lo <= hi))
    ),
    "- the defaults violate rule 2 at",
    at = "/rules/1"
  )
  # A rule that reads a required parameter, or one that a call may leave
  # out, is checked at each call; a rule that holds over the defaults
  # passes the declaration.
  f <- declare_in("par5", {
    new_function(
      "f4",
      function(
        x = arg(type_integer()),
        n = arg(type_integer(), 0L),
        k = arg(optional(type_integer()), description = "The value of `x`."),
        seed = arg(type_integer(allow_missing = TRUE), NA)
      ) {
        x
      },
      rules = list(rule(x > n), rule(k > 0), rule(is.na(seed) | seed > 0))
    )
  })
  expect_identical(f(3L), 3L)
  expect_error(f(0L), class = "r8_error_value_problems_argument")
})

scenario(
  "F37",
  "a default that violates the function's own rule is refused at the declaration",
  situation = "A package author declares `n_trees = arg(type_integer(), 0L)` with `rule(n_trees > 0)`, meaning to change the default later, and installs the package.",
  risk = "The package installs and loads, and every call of a user that omits `n_trees` fails with an error about an argument the user did not give.",
  result = "The declaration is refused with an error that names the rule, the default's value, and the parameter whose default to change; a rule that reads a required parameter, or one of `optional()`, is checked at each call.",
  code = {
    e <- expect_error(
      declare_in("par5", {
        new_function(
          "fit",
          function(
            x = arg(type_vec(type_double())),
            n_trees = arg(type_integer(), 0L)
          ) {
            length(x)
          },
          rules = list(rule(n_trees > 0))
        )
      }),
      class = "r8_error_declaration_failed"
    )
    expect_match(
      conditionMessage(e),
      "the defaults violate rule 1 at n_trees = 0, so a call that omits `n_trees` fails; give `n_trees` a default that satisfies the rule",
      fixed = TRUE
    )
  }
)

test_that("arg() outside a declaration is R's own default or missing argument", {
  f <- function(
    x = arg(type_double()),
    n = arg(type_integer(min = 0L), length(x))
  ) {
    if (missing(n)) c(n, 1L) else n
  }
  expect_identical(f(c(1, 2, 3)), c(3L, 1L))
  expect_identical(f(1, n = 7L), 7L)
  expect_error(f(), "argument \"x\" is missing, with no default")
  cond <- tryCatch(f(), error = identity)
  expect_identical(conditionCall(cond), quote(f()))
  g <- function(x, w = arg(type_double(allow_missing = TRUE), NA)) w
  expect_identical(g(1), NA)
  expect_error(arg(type_double()), class = "r8_error_arg_outside_params")
})

test_that("generic() and trait_method() take params() only", {
  expect_error(
    declare_in("par5", generic("f", c("x", "..."))),
    class = "r8_error_params_invalid"
  )
  expect_error(
    declare_in("par5", generic("f", "x")),
    class = "r8_error_params_invalid"
  )
  expect_error(
    declare_in("par5", generic("f", args = "x")),
    class = "r8_error_call_arguments_unmatched"
  )
  expect_error(
    trait_method(function(x, y) NULL),
    class = "r8_error_params_invalid"
  )
})

test_that("a method's formals carry no arg()", {
  declare_in("par6", {
    A <- new_struct("A", fields = list(a = type_double()))
    f <- generic("f", params(x, n, "..."))
    expect_error(
      implement(f, A) <- function(x, n = arg(type_integer()), ...) n,
      class = "r8_error_method_param_typed"
    )
    expect_error(
      trait_method(params(x), default_impl = function(x = arg(type_double())) {
        x
      }),
      class = "r8_error_method_param_typed"
    )
  })
})

test_that("a dispatched parameter's type bounds its methods", {
  ir_of <- method_ir
  declare_in("par7", {
    Range <- new_struct(
      "Range",
      fields = list(lo = type_double(), hi = type_double())
    )
    Window <- new_struct(
      "Window",
      fields = list(label = type_character()),
      extends = Range
    )
    Other <- new_struct("Other")
    width <- generic("width", params(x = arg(type_subtype(Range))))
    implement(width, Range) <- function(x) x$hi - x$lo
    expect_identical(width(Window(lo = 0, hi = 2, label = "w")), 2)
    expect_error(
      implement(width, Other) <- function(x) 0,
      class = "r8_error_declaration_failed"
    )
    expect_error(
      generic("bad", params(x = arg(type_double()))),
      class = "r8_error_declaration_failed"
    )
    combine <- generic(
      "combine",
      params(
        x = arg(Range),
        y = arg(type_subtype(Range)),
        n = arg(type_integer(), 1L)
      ),
      dispatch = c("x", "y")
    )
    ir <- ir_of(combine)[["params"]]
    expect_true(ir[[1L]][["dispatch"]])
    expect_identical(
      ir[[2L]][["type"]],
      list(kind = "subtype", of = "par7::Range")
    )
    expect_null(ir[[3L]][["dispatch"]])
  })
})

test_that("return types are declared by the generic and narrowed by a method", {
  ir_of <- method_ir
  declare_in("par8", {
    Model <- new_struct("Model", fields = list(rss = type_double()))
    Linear <- new_struct("Linear", extends = Model)
    Other <- new_struct("Other")
    A <- new_struct("A")
    B <- new_struct("B")
    fit <- generic("fit", params(x), return_type = type_subtype(Model))
    expect_identical(
      ir_of(fit)[["return_type"]],
      list(kind = "subtype", of = "par8::Model")
    )
    implement(fit, A, return_type = Linear) <- function(x) Linear(rss = 1)
    expect_s3_class(fit(A()), "par8::Linear")
    expect_error(
      implement(fit, B, return_type = Other) <- function(x) Other(),
      class = "r8_error_declaration_failed"
    )
    expect_error(
      implement(fit, B, return_type = "Self") <- function(x) x,
      class = "r8_error_return_type_invalid"
    )
    same <- generic("same", params(x), return_type = "Self")
    expect_identical(ir_of(same)[["return_type"]], "Self")
    expect_error(
      generic("bad", params(x), return_type = "Model"),
      class = "r8_error_return_type_invalid"
    )
    expect_error(
      generic("tag<-", params(x, value), return_type = "Self"),
      class = "r8_error_declaration_failed"
    )
    expect_error(
      implement(format, A, return_type = type_character()) <- function(x, ...) {
        "a"
      },
      class = "r8_error_method_return_type"
    )
  })
})

test_that("impl_method() gives an impl's method its own return type", {
  declare_in("par9", {
    Model <- new_struct("Model", fields = list(rss = type_double()))
    Linear <- new_struct("Linear", extends = Model)
    A <- new_struct("A")
    B <- new_struct("B")
    Train <- new_trait(
      "Train",
      methods = list(
        train = trait_method(params(spec), return_type = type_subtype(Model)),
        note = trait_method(params(spec), default_impl = function(spec) "note")
      )
    )
    impl(
      Train,
      target = A,
      methods = list(
        train = impl_method(
          function(spec) Linear(rss = 2),
          return_type = Linear
        )
      )
    )
    expect_identical(Train@train(A())$rss, 2)
    expect_identical(Train@note(A()), "note")
    expect_error(
      impl(
        Train,
        target = B,
        methods = list(
          train = function(spec) Model(rss = 1),
          note = impl_method(function(spec) "b", return_type = type_character())
        )
      ),
      class = "r8_error_declaration_failed"
    )
    expect_error(impl_method(1, Linear), class = "r8_error_not_function")
    expect_error(
      impl_method(function(spec) 1, NULL),
      class = "r8_error_impl_method_without_return"
    )
  })
})

test_that("a default is evaluated in the generic's frame and where params() is called", {
  out <- declare_in("par10", {
    A <- new_struct("A", fields = list(v = type_vec(type_double())))
    my_option <- "declared here"
    setup_x <- function() "made here"
    f <- generic(
      "f",
      params(
        x,
        n = length(x$v),
        opt = my_option,
        cfg = setup_x(),
        env = parent.frame(),
        was_missing = missing(n),
        type = c("avg", "all")
      )
    )
    implement(f, A) <- function(x, n, opt, cfg, env, was_missing, type) {
      type <- match.arg(type, c("avg", "all"))
      list(
        n = n,
        opt = opt,
        cfg = cfg,
        env = env,
        was_missing = was_missing,
        type = type
      )
    }
    list(A = A, f = f)
  })
  a <- out[["A"]](v = c(1, 2, 3))
  r <- out[["f"]](a)
  expect_identical(r[["n"]], 3L)
  expect_identical(r[["opt"]], "declared here")
  expect_identical(r[["cfg"]], "made here")
  expect_identical(r[["env"]], environment())
  expect_true(r[["was_missing"]])
  expect_identical(r[["type"]], "avg")
  expect_false(out[["f"]](a, n = 9L)[["was_missing"]])
  expect_identical(out[["f"]](a, opt = "given")[["opt"]], "given")
})

test_that("a constant default is a value, whatever masks c() where it is called", {
  declare_in("par11", {
    A <- new_struct("A")
    f <- generic("f", params(x, v = c(1, 2), w = -1))
    c <- function(...) "masked"
    implement(f, A) <- function(x, v, w) list(v, w)
    expect_identical(f(A()), list(base::c(1, 2), -1))
    # A call of the masking function is an expression, evaluated at the call.
    g <- generic("g", params(x, v = c(1, 2)))
    implement(g, A) <- function(x, v) v
    expect_identical(g(A()), "masked")
  })
})

test_that("a generic is refused where a function its body calls is masked", {
  expect_error(
    declare_in("par12", {
      .Call <- function(...) stop("masked .Call()")
      generic("f", params(x))
    }),
    class = "r8_error_base_masked"
  )
  expect_error(
    declare_in("par12", {
      quote <- function(...) NULL
      new_trait("T1", methods = list(t1 = trait_method(params(x))))
    }),
    class = "r8_error_base_masked"
  )
  # A variable of the same name masks no function.
  expect_no_error(declare_in("par12", {
    quote <- 1
    generic("h", params(x))
  }))
})

test_that("a method gives no default to a parameter of its R8 generic", {
  declare_in("par13", {
    A <- new_struct("A")
    describe <- generic("describe", params(x, level, "..."))
    expect_error(
      implement(describe, A) <- function(x, level = 1L, ...) level,
      class = "r8_error_method_default"
    )
    # Its own arguments after the dots have defaults.
    implement(describe, A) <- function(x, level, ..., digits = 3L) digits
    expect_identical(describe(A(), 1L), 3L)

    Sized <- new_trait(
      "Sized",
      methods = list(
        size = trait_method(params(x, n)),
        summary = trait_method(params(object, "..."))
      )
    )
    expect_error(
      impl(
        Sized,
        target = A,
        methods = list(
          size = function(x, n = 2) n,
          summary = function(object, ...) "s"
        )
      ),
      class = "r8_error_method_default"
    )
    # The default, in the generic's params(), beside the parameter's type.
    sized <- generic(
      "sized",
      params(x, k = length(x), n, m = arg(type_integer(min = 1L)))
    )
    e <- expect_error(
      implement(sized, A) <- function(x, k, n = 2, m) n,
      class = "r8_error_method_default"
    )
    expect_identical(
      conditionMessage(e),
      paste0(
        "The method of `sized` gives `n` a default, which belongs to the ",
        "generic: `n = 2` in its params(). [method_default]"
      )
    )
    e <- expect_error(
      implement(sized, A) <- function(x, k, n, m = 1L) n,
      class = "r8_error_method_default"
    )
    expect_match(
      conditionMessage(e),
      "`default = 1L` in the type of `m` in its params()",
      fixed = TRUE
    )
    # R applies the defaults of a method of an S3 generic.
    impl(
      Sized,
      target = A,
      methods = list(
        size = function(x, n) n,
        summary = function(object, ..., digits = 4L) digits
      )
    )
    expect_identical(summary(A()), 4L)
    expect_error(
      new_trait(
        "Bad",
        methods = list(
          bad = trait_method(params(x, n), default_impl = function(x, n = 1) n)
        )
      ),
      class = "r8_error_method_default"
    )
    implement(toString, A) <- function(x, ..., width = 10L) paste(width)
    expect_identical(toString(A()), "10")
  })
})

test_that("a trait method that maps an S3 generic takes names only", {
  refused <- function(method, message) {
    expect_error(
      declare_in(
        "par14",
        new_trait("Report", methods = list(summary = method))
      ),
      class = "r8_error_s3_method_typed"
    )
  }
  refused(
    trait_method(params(object, "...", digits = 3)),
    "`digits` takes no default \\[s3_method_typed\\]"
  )
  refused(
    trait_method(params(object, "...", digits = arg(type_integer()))),
    "`digits` takes no type"
  )
  refused(
    trait_method(params(object, "..."), return_type = type_character()),
    "declares no return type"
  )
})

test_that("a dispatched parameter may be named by a prefix of an argument of implement()", {
  declare_in("par15", {
    Graph <- new_struct("Graph")
    Node <- new_struct("Node")
    connect <- generic("connect", params(g, v), dispatch = c("g", "v"))
    implement(connect, g = Graph) <- function(g, v) "any vertex"
    implement(connect, v = Node, g = Graph) <- function(g, v) "a node"
    expect_identical(connect(Graph(), 1), "any vertex")
    expect_identical(connect(Graph(), Node()), "a node")
    expect_identical(r8method(connect, g = Graph)(1, 2), "any vertex")
    pair <- generic(
      "pair",
      params(generic, val),
      dispatch = c("generic", "val")
    )
    implement(pair, generic = Graph, val = Node) <- function(generic, val) {
      "pair"
    }
    expect_identical(pair(Graph(), Node()), "pair")
    for (bad in c("return_type", "value")) {
      p <- do.call(params, list(quote(x), as.name(bad)))
      expect_error(
        generic("bad", p, dispatch = c("x", bad)),
        class = "r8_error_dispatch_name_reserved"
      )
    }
    # A parameter that is not dispatched has any name.
    expect_no_error(generic("fine", params(x, value, return_type)))
    expect_error(
      r8method(generic = connect, Graph),
      class = "r8_error_r8method_generic_invalid"
    )
    expect_error(
      r8method(connect),
      class = "r8_error_r8method_generic_invalid"
    )
  })
})

# A declaration ends the snapshots that the checks of calls and constructions
# keep; a call that runs keeps its own.
test_that("a declaration within a call leaves the call's rules and guarantees", {
  declare_in("par16", {
    Step <- new_struct("Step", fields = list(n = type_integer(min = 0L)))
    step <- new_function(
      "step",
      function(from = arg(type_integer()), to = arg(type_integer())) {
        first <- Step(n = from)
        new_struct(paste0("Step", from), fields = list(n = type_integer()))
        first$n + Step(n = to)$n
      },
      return_type = type_integer(),
      rules = list(ORDERED = rule(from <= to)),
      ensures = list(rule(.result >= from))
    )
    expect_identical(step(1L, 2L), 3L)
    expect_identical(step(2L, 3L), 5L)
    expect_error(step(4L, 3L), class = "r8_error")
    expect_error(Step(n = -1L), class = "r8_value_error")
  })
})
