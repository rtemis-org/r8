# test-200-declared-arguments.R
# ::R8::
# 2026- EDG rtemis.org

# The refusal of one wrong argument of a declaration states the requirement and
# what R received. spec: rule messages-for-the-user

test_that("the refusal of a wrong argument states what it must be and what was given", {
  parts <- declare_in("given", {
    A <- new_struct("A", fields = list(a = type_double()))
    E <- new_enum("E", variants = list(On = variant(), Off = variant()))
    One <- new_trait("One", methods = list(fit = trait_method(params(x))))
    Two <- new_trait(
      "Two",
      methods = list(join = trait_method(params(x, y), dispatch = c("x", "y")))
    )
    describe <- generic("describe", params(x))
    pair <- generic("pair", params(x, y), dispatch = c("x", "y"))
    environment()
  })
  # Each call by its code.
  calls <- alist(
    subtype_of_invalid = type_subtype(1),
    subtype_of_trait = type_subtype(One),
    dyn_of_invalid = type_dyn("One"),
    dyn_of_struct = type_dyn(A),
    dyn_of_enum = type_dyn(E),
    dyn_generic_dispatch = type_dyn(pair),
    return_type_invalid = new_function("f", function(x) x, return_type = 1),
    argument_not_calc = field(type_double(na = TRUE), compute = a / 1000),
    type_name_invalid = new_struct("2a"),
    type_name_invalid = new_struct(c("a", "b")),
    trait_name_invalid = new_trait("2a"),
    function_name_invalid = new_function("2a", function(x) x),
    generic_name_invalid = generic("a.b", params(x)),
    rule_id_invalid = rule(a > 0, id = "2a"),
    rule_description_invalid = rule(a > 0, description = ""),
    description_invalid = new_trait("T", description = 1),
    typed_invalid = new_function("f", function(x) x, typed = "all"),
    extends_invalid = new_struct("B", extends = One),
    members_not_list = new_struct("B", fields = 1),
    members_unnamed = new_struct(
      "B",
      fields = list(a = type_double(), type_double())
    ),
    dispatch_invalid = new_trait(
      "T",
      methods = list(fit = trait_method(params(x, "..."), dispatch = 1))
    ),
    dispatch_count = new_trait(
      "T",
      methods = list(
        fit = trait_method(
          params(a, b, c, d),
          dispatch = c("a", "b", "c", "d")
        )
      )
    ),
    params_invalid = generic("g", "x"),
    method_not_function = impl(
      One,
      target = A,
      methods = list(fit = 1)
    ),
    implement_type_invalid = (implement(describe, 1) <- function(
      x
    ) {
      x
    }),
    impl_target_invalid = impl(One, target = 1),
    impl_targets_invalid = impl(Two, targets = list(A, A)),
    host_class_class_invalid = host_class(1),
    host_class_class_invalid = impl(One, target = ""),
    host_class_class_invalid = impl(
      Two,
      targets = list(y = "")
    ),
    host_class_class_invalid = From(""),
    host_class_class_invalid = (implement(describe, "") <- function(x) x),
    host_class_package_invalid = host_class("lm", package = 1)
  )
  for (i in seq_along(calls)) {
    info <- deparse1(calls[[i]])
    e <- tryCatch(
      declare_in("given", eval(calls[[i]], list2env(as.list(parts)))),
      error = identity
    )
    expect_s3_class(e, paste0("r8_error_", names(calls)[[i]]))
    expect_match(e[["headline"]], "must ", fixed = TRUE, info = info)
    # What was given: the object after "not", or a clause after a semicolon.
    expect_match(e[["headline"]], ", not .|; .", info = info)
    expect_false(is.null(e[["expected"]]), info = info)
    expect_false(is.null(e[["received"]]), info = info)
  }
})

test_that("the refusal of a type of implement() and of a return type names the object", {
  text <- function(code) {
    e <- expect_error(declare_in("given2", code), class = "r8_error")
    e[["headline"]]
  }
  describe <- declare_in("given2", generic("describe", params(x)))
  type <- "must be one R8 type or a class, such as \"data.frame\""
  expect_identical(
    text(implement(describe, "") <- function(x) x),
    paste0("The type given to implement() ", type, ", not the text \"\".")
  )
  expect_identical(
    text(From("")),
    paste0("`source` ", type, ", not the text \"\".")
  )
  expect_identical(
    text(new_function("f", function(x) x, return_type = 1)),
    "`return_type` must be a field type, such as type_double(), or an R8 type, not 1."
  )
  expect_identical(
    text(new_struct("B", fields = list(a = type_double(), type_double()))),
    "`fields` must have a name for every element; element 2 has no name."
  )
})

test_that("a description and a unit of a field, a column, and a variant are one string", {
  given <- list(
    "1" = 1,
    "NA" = NA_character_,
    "a character vector of length 2" = c("a", "b")
  )
  for (what in names(given)) {
    x <- given[[what]]
    for (refused in list(
      quote(field(type_double(), description = x)),
      quote(column(type_double(), description = x)),
      quote(variant(description = x))
    )) {
      e <- expect_error(eval(refused), class = "r8_error_description_invalid")
      expect_identical(
        e[["headline"]],
        paste0("`description` must be one string, not ", what, ".")
      )
    }
    for (refused in list(
      quote(field(type_double(), unit = x)),
      quote(column(type_double(), unit = x))
    )) {
      e <- expect_error(eval(refused), class = "r8_error_string_invalid")
      expect_identical(
        e[["headline"]],
        paste0("`unit` must be one string, not ", what, ".")
      )
    }
  }
  expect_error(
    field(type_double(), description = NULL),
    class = "r8_error_description_invalid"
  )
  for (f in list(field, column)) {
    kept <- f(type_double(), description = "The dose.", unit = "mg")
    expect_identical(kept[["description"]], "The dose.")
    expect_identical(kept[["unit"]], "mg")
    expect_null(f(type_double())[["unit"]])
  }
  expect_identical(variant(description = "Off.")[["description"]], "Off.")
})

test_that("a description and a tag of a declared type are one string", {
  given <- list(
    "1" = 1,
    "NA" = NA_character_,
    "a character vector of length 2" = c("a", "b"),
    "NULL" = NULL
  )
  a <- list(a = type_double())
  off <- list(Off = variant())
  for (what in names(given)) {
    x <- given[[what]]
    for (refused in list(
      quote(new_struct("S", fields = a, description = x)),
      quote(new_enum("E", variants = off, description = x)),
      quote(new_table_type("T", columns = a, description = x))
    )) {
      e <- expect_error(
        declare_in("given4", eval(refused)),
        class = "r8_error_description_invalid"
      )
      expect_identical(
        e[["headline"]],
        paste0("`description` must be one string, not ", what, ".")
      )
    }
    e <- expect_error(
      declare_in("given4", new_enum("E", variants = off, tag = x)),
      class = "r8_error_string_invalid"
    )
    expect_identical(
      e[["headline"]],
      paste0("`tag` must be one string, not ", what, ".")
    )
  }
  declare_in(
    "given4",
    new_enum("E", variants = off, description = "A switch.", tag = "state")
  )
  ir <- r8_type_ir("given4::E")
  expect_identical(ir[["description"]], "A switch.")
  expect_identical(ir[["tag"]], "state")
})

test_that("an object of R8 given in place of another is named by what it is", {
  parts <- declare_in("given3", {
    One <- new_trait("One", methods = list(fit = trait_method(params(x))))
    describe <- generic("describe", params(x))
    list(One, describe, rule(a > 0), calc(a + 1), field(type_double()))
  })
  found <- c(
    "the trait `given3::One`",
    "the generic `describe`",
    "a rule",
    "a calc() value",
    "a field of field()"
  )
  for (i in seq_along(parts)) {
    e <- expect_error(
      type_subtype(parts[[i]]),
      class = "r8_declaration_error"
    )
    expect_identical(
      e[["headline"]],
      paste0("`struct` must be a struct type, not ", found[[i]], ".")
    )
    expect_match(
      conditionMessage(e),
      paste0("Received: ", found[[i]]),
      fixed = TRUE
    )
  }
})

test_that("params() and arg() state what an argument must be, and what was given", {
  text <- function(code) {
    e <- expect_error(
      declare_in("given5", code),
      class = "r8_declaration_error"
    )
    e[["headline"]]
  }
  type <- "The type of parameter `n` must be a field type, such as type_double(), or an R8 type, not "
  described <- "The description of parameter `n` must be one string, not "
  expect_identical(text(params(x, n = arg(1))), paste0(type, "1."))
  expect_identical(
    text(params(x, n = arg("a"))),
    paste0(type, "the text \"a\".")
  )
  expect_identical(
    text(new_function("f", function(n = arg(1)) n)),
    paste0(type, "1.")
  )
  for (declare in list(
    function(d) params(x, n = arg(type_double(), description = d)),
    function(d) {
      new_function("f", function(n = arg(type_double(), description = d)) n)
    }
  )) {
    expect_identical(text(declare(1)), paste0(described, "1."))
    expect_identical(text(declare(NULL)), paste0(described, "NULL."))
    expect_identical(
      text(declare(c("a", "b"))),
      paste0(described, "a character vector of length 2.")
    )
  }
  strings <- type_vec(type_character())
  for (given in list(1, "")) {
    expect_identical(
      text(params(x, n = arg(strings, columns_of = given))),
      paste0(
        "`columns_of` of parameter `n` must be the name of another parameter, such as \"x\", not ",
        if (is.numeric(given)) "1." else "the text \"\"."
      )
    )
  }
  # An argument without a name: the declaration that the message suggests.
  unnamed <- "Argument 2 of params() must have a name, as in "
  expect_identical(text(params(x, 1)), paste0(unnamed, "`n = 1`."))
  expect_identical(
    text(params(x, type_double())),
    paste0(unnamed, "`n = arg(type_double())`.")
  )
  expect_s3_class(declare_in("given5", params(x, n = 1)), "r8_params")
  expect_s3_class(
    declare_in("given5", params(x, n = arg(type_double()))),
    "r8_params"
  )
  expect_identical(
    text(params()),
    "params() must have at least one parameter, as in params(x)."
  )
  expect_identical(
    text(params(x, x)),
    "Each parameter must be declared once; `x` is declared twice."
  )
})

test_that("generic() and trait_method() refuse `...` as a symbol in params()", {
  dots <- "params() must hold `...` as the string \"...\", as in params(x, \"...\")."
  text <- function(code) {
    e <- expect_error(
      declare_in("given6", code),
      class = "r8_error_params_dots_bare"
    )
    e[["headline"]]
  }
  expect_identical(text(generic("g", params(x, ..., y))), dots)
  expect_identical(text(generic("g", R8::params(x, ..., y))), dots)
  expect_identical(text(trait_method(params(x, ..., y))), dots)
  expect_s3_class(
    declare_in("given6", trait_method(params(x, "...", y))),
    "r8_trait_method"
  )
})

test_that("an argument of NULL and one of several values state what the type admits", {
  f <- declare_in(
    "given7",
    new_function(
      "f",
      function(
        n = arg(type_integer(min = 0), 1L),
        p = arg(type_double(exclusive_min = 0, max = 1), 1),
        on = arg(type_logical(), TRUE)
      ) {
        n
      }
    )
  )
  text <- function(call) {
    expect_error(call, class = "r8_argument_error")[["headline"]]
  }
  expect_identical(
    text(f(p = c(0.1, 0.2))),
    "`p` must be one value, not length 2."
  )
  result <- function(type) {
    g <- declare_in(
      "given8",
      new_function("g", function() NULL, return_type = type)
    )
    conditionMessage(expect_error(g(), class = "r8_result_error"))
  }
  for (case in list(
    list(type_integer(min = 0), "Expected: an integer at least 0\n"),
    list(
      type_double(exclusive_min = 0, max = 1),
      "Expected: a number above 0 and at most 1\n"
    ),
    list(
      type_integer(min = 2, values = 1:3),
      "Expected: one of 1, 2, or 3 that is at least 2\n"
    ),
    list(
      type_character(pattern = "^P[0-9]+$"),
      "Expected: a string that matches \"^P[0-9]+$\"\n"
    ),
    list(
      type_character(pattern = "^a", values = c("a", "ab")),
      "Expected: one of \"a\" or \"ab\" that matches \"^a\"\n"
    ),
    list(
      type_posixct(zone = "UTC"),
      "Expected: a date-time in the zone \"UTC\"\n"
    ),
    list(type_posixct(), "Expected: a date-time whose zone is unset\n"),
    list(type_posixct_open(), "Expected: a date-time\n"),
    list(type_position(), "Expected: a position from 1\n"),
    list(type_logical(), "Expected: TRUE or FALSE\n"),
    list(
      type_character(values = c("a", "b")),
      "Expected: one of \"a\" or \"b\"\n"
    )
  )) {
    expect_match(result(case[[1L]]), case[[2L]], fixed = TRUE)
  }
})
