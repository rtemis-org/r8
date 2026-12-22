# test-121-traits.R
# ::R8::
# 2026- EDG rtemis.org

# Traits: named sets of methods that types implement.
#
# These tests check that a call runs the method of the type of its first
# argument, that a method with other parameters is refused, and that a trait
# may require fields of the types that implement it.

test_that("a trait method dispatches on the type of its first argument", {
  out <- declare_in("tr", {
    Area <- new_trait(
      "Area",
      methods = list(
        area = trait_method(
          params(shape, "..."),
          description = "The area."
        ),
        label = trait_method(
          params(shape),
          default_impl = function(shape) {
            "a shape"
          }
        )
      )
    )
    Square <- new_struct("Square", fields = list(side = type_double(min = 0)))
    Circle <- new_struct("Circle", fields = list(r = type_double(min = 0)))
    impl(
      Area,
      target = Square,
      methods = list(
        area = function(shape, ...) shape$side^2,
        label = function(shape) "a square"
      )
    )
    impl(
      Area,
      target = Circle,
      methods = list(area = function(shape, ...) pi * shape$r^2)
    )
    list(Area = Area, Square = Square, Circle = Circle)
  })
  area <- out[["Area"]]@area
  label <- out[["Area"]]@label
  expect_identical(area(out[["Square"]](side = 3)), 9)
  expect_equal(area(out[["Circle"]](r = 1)), pi)
  expect_identical(label(out[["Square"]](side = 1)), "a square")
  expect_identical(label(out[["Circle"]](r = 1)), "a shape")
  expect_error(area(1), class = "r8_error_method_missing")
  expect_error(out[["Area"]]@volume, class = "r8_error_unknown_trait_method")
})

test_that("a method named as an existing S3 generic becomes its method", {
  T <- declare_in("tr", {
    Show <- new_trait(
      "Show",
      methods = list(summary = trait_method(params(object, "...")))
    )
    Point <- new_struct(
      "Point",
      fields = list(x = type_double(), y = type_double())
    )
    impl(
      Show,
      target = Point,
      methods = list(
        summary = function(object, ...) sprintf("(%g, %g)", object$x, object$y)
      )
    )
    Point
  })
  expect_identical(summary(T(x = 1, y = 2)), "(1, 2)")
})

test_that("the methods of R8 and its standard traits are reserved", {
  for (m in c("print", "format", "str", "$", "as.list")) {
    expect_error(
      declare_in(
        "tr",
        new_trait(
          "Reserved",
          methods = stats::setNames(
            list(trait_method(params(x, "..."))),
            m
          )
        )
      ),
      class = "r8_error_method_name_reserved"
    )
  }
})

test_that("two traits of one namespace declare no method of one name", {
  declare_in(
    "dupgen",
    new_trait("Fit", methods = list(fit = trait_method(params(x))))
  )
  expect_error(
    declare_in(
      "dupgen",
      new_trait("Train", methods = list(fit = trait_method(params(x))))
    ),
    class = "r8_error_declaration_failed"
  )
})

test_that("a trait method of an S4 generic that dispatches no S3 method is refused", {
  e <- expect_error(
    declare_in(
      "tr",
      new_trait("Shown", methods = list(show = trait_method(params(object))))
    ),
    class = "r8_error_trait_generic_s4"
  )
  expect_match(
    conditionMessage(e),
    "`methods::show` is an S4 generic",
    fixed = TRUE
  )
  # An S4 generic made from an S3 generic dispatches its S3 methods.
  env <- new.env()
  suppressMessages({
    methods::setGeneric(
      "r8s4from3",
      function(x, ...) UseMethod("r8s4from3"),
      where = env
    )
    methods::setGeneric(
      "r8s4only",
      function(x, ...) standardGeneric("r8s4only"),
      where = env
    )
  })
  expect_true(s4_reaches_s3(get("r8s4from3", envir = env)))
  expect_false(s4_reaches_s3(get("r8s4only", envir = env)))
  expect_false(s4_reaches_s3(methods::show))
})

test_that("plain functions, mismatched signatures, and orphan impls are refused", {
  expect_error(
    declare_in(
      "tr",
      new_trait("Rows", methods = list(nrow = trait_method(params(x))))
    ),
    class = "r8_error_method_name_taken"
  )
  expect_error(
    declare_in(
      "tr",
      new_trait(
        "Summ",
        methods = list(summary = trait_method(params(self)))
      )
    ),
    class = "r8_error_s3_method_formals"
  )
  parts <- declare_in(
    "tr",
    list(
      Tr = new_trait(
        "Orphan",
        methods = list(go = trait_method(params(x)))
      ),
      Ty = new_struct("Mine", fields = list(a = type_double()))
    )
  )
  expect_error(
    declare_in(
      "elsewhere",
      impl(
        parts[["Tr"]],
        target = parts[["Ty"]],
        methods = list(go = function(x) 1)
      )
    ),
    class = "r8_error_declaration_failed"
  )
  expect_error(
    declare_in("tr", impl(parts[["Tr"]], target = parts[["Ty"]])),
    class = "r8_error_impl_method_missing"
  )
})

test_that("a trait method of a generic's name takes the generic's formals", {
  # A primitive generic states its formals through `args()`: `dim(x)`.
  expect_error(
    declare_in(
      "fitprim",
      new_trait("Dims", methods = list(dim = trait_method(params(self))))
    ),
    class = "r8_error_s3_method_formals"
  )
  # A generic without `...` passes no further argument: `t(x)`.
  expect_error(
    declare_in(
      "fitdots",
      new_trait("Flip", methods = list(t = trait_method(params(x, k))))
    ),
    "are exactly \\(x\\)",
    class = "r8_error_s3_method_formals"
  )
  expect_s3_class(
    declare_in(
      "fitok",
      new_trait(
        "Shaped",
        methods = list(
          dim = trait_method(params(x)),
          t = trait_method(params(x))
        )
      )
    ),
    "r8_trait"
  )
})

test_that("an impl of the same trait for the same type replaces it", {
  parts <- declare_in(
    "tr",
    list(
      Tr = new_trait(
        "Again",
        methods = list(again = trait_method(params(x)))
      ),
      Ty = new_struct("Twice", fields = list(a = type_double()))
    )
  )
  declare_in(
    "tr",
    impl(
      parts[["Tr"]],
      target = parts[["Ty"]],
      methods = list(again = function(x) 1)
    )
  )
  declare_in(
    "tr",
    impl(
      parts[["Tr"]],
      target = parts[["Ty"]],
      methods = list(again = function(x) 2)
    )
  )
  again <- parts[["Tr"]]@again
  expect_identical(again(parts[["Ty"]](a = 0)), 2)
})

test_that("dispatch follows impls changed after a call, and serves defaults and other classes", {
  out <- declare_in("trc", {
    Size <- new_trait(
      "Size",
      methods = list(
        size = trait_method(params(x), default_impl = function(x) {
          "default"
        })
      )
    )
    Box <- new_struct("Box", fields = list(w = type_double()))
    impl(Size, target = Box, methods = list(size = function(x) "first"))
    list(Size = Size, Box = Box)
  })
  size <- out[["Size"]]@size
  b <- out[["Box"]](w = 1)
  expect_identical(size(b), "first")
  expect_identical(size(b), "first")
  declare_in(
    "trc",
    impl(
      out[["Size"]],
      target = out[["Box"]],
      methods = list(size = function(x) "second")
    )
  )
  expect_identical(size(b), "second")
  # A trait of one dispatched argument takes one `target`, a type or a class.
  expect_error(
    impl(out[["Size"]], targets = list(x = out[["Box"]])),
    class = "r8_error_impl_targets_for_one"
  )
  expect_error(
    impl(out[["Size"]], target = 1),
    class = "r8_error_impl_target_invalid"
  )
  # The trait's default implementation serves the implementors alone, as a
  # provided method of a Rust trait does: an object of a class with an impl
  # that defines no `size` takes it, through the cache by its class, on every
  # call, and an object of a class without an impl has no method.
  declare_in("trc", impl(out[["Size"]], target = "trc_other", methods = list()))
  other <- structure(list(), class = "trc_other")
  expect_identical(size(other), "default")
  expect_identical(size(other), "default")
  expect_error(size(1), class = "r8_error_method_missing")
  expect_error(size(1), class = "r8_error_method_missing")
  # The generic's body holds constants and R8's namespace, which serializes by
  # reference.
  bound <- all.names(body(size))
  expect_true(all(c(".r8_c_find", ".r8_dispatch") %in% bound))
  find <- body(size)[[1L]]
  expect_identical(find[[2L]][[2L]], asNamespace("R8"))
  expect_lt(length(serialize(body(size), NULL)), 1000L)
})

test_that("a trait's required fields are checked against each implementor", {
  declare_in("req1", {
    Measured <- new_trait(
      "Measured",
      methods = list(span = trait_method(params(x))),
      required_fields = list(
        lo = type_double(),
        hi = field(type_double(na = TRUE), description = "The upper end.")
      )
    )
    Range <- new_struct(
      "Range",
      fields = list(lo = type_double(), hi = type_double())
    )
    impl(
      Measured,
      target = Range,
      methods = list(span = function(x) x$hi - x$lo)
    )
    Window <- new_struct(
      "Window",
      fields = list(label = type_character()),
      extends = Range
    )
    Report <- new_struct("Report", fields = list(m = type_dyn(Measured)))
    r <- Report(m = Window(lo = 1, hi = 3, label = "w"))
    expect_identical(Measured@span(r$m), 2)
    Point <- new_struct("Point", fields = list(x = type_double()))
    expect_error(
      impl(Measured, target = Point, methods = list(span = function(x) 0)),
      class = "r8_error_declaration_failed"
    )
    Ints <- new_struct(
      "Ints",
      fields = list(lo = type_integer(), hi = type_double())
    )
    expect_error(
      impl(Measured, target = Ints, methods = list(span = function(x) 0)),
      class = "r8_error_declaration_failed"
    )
    e <- expect_error(
      new_trait(
        "Bad",
        methods = list(f = trait_method(params(x))),
        required_fields = list(a = field(type_double(), default = 1))
      ),
      class = "r8_error_declaration_failed"
    )
    expect_match(
      conditionMessage(e),
      paste(
        "required field `a` has a type and a description; its default, fill",
        "policy, sensitivity, unit, and extensions belong to a struct's field",
        "[required_field_form at /required_fields/0]"
      ),
      fixed = TRUE
    )
    # A redeclared struct keeps the required fields of its impls.
    expect_error(
      new_struct("Range", fields = list(hi = type_double())),
      class = "r8_error_declaration_failed"
    )
  })
})

# The code `code` where a trait is declared by the core's builder: its calls of
# `trait_method()` and `new_trait()` observe their arguments, and the core
# checks and registers what they give.
built_in_core <- function(ns, code) {
  trait_method <- function(
    params,
    ...,
    description = "",
    default_impl = NULL,
    stochastic = FALSE,
    dispatch = NULL,
    return_type = NULL,
    rules = list()
  ) {
    call <- method_call(
      params,
      description,
      default_impl,
      stochastic,
      dispatch,
      return_type,
      rules
    )
    unwrap_declared(r8_check_method(call))
    call
  }
  new_trait <- function(
    name,
    ...,
    methods = list(),
    description = "",
    tag = NULL,
    required_fields = list()
  ) {
    unwrap_declared(r8_new_trait(trait_call(
      name,
      methods,
      description,
      tag,
      required_fields,
      parent.frame()
    )))
  }
  env <- list2env(
    list(trait_method = trait_method, new_trait = new_trait),
    envir = new.env(parent = globalenv())
  )
  op <- options(r8.namespace = ns)
  on.exit(options(op))
  eval(code, env)
}

test_that("the core's builder gives the declaration of new_trait()", {
  calls <- list(
    Empty = quote(new_trait("Empty")),
    Fit = quote(new_trait(
      "Fit",
      methods = list(
        fit = trait_method(
          params(spec, x, "*", n = arg(type_integer(), 1L, description = "N.")),
          dispatch = c("x", "spec"),
          description = "Fits.",
          default_impl = function(spec, x, n) spec,
          return_type = "Self",
          stochastic = TRUE,
          rules = list(positive = rule(n > 0L))
        ),
        score = trait_method(params(x, y), dispatch = c("x", "y"))
      )
    )),
    Shaped = quote(new_trait(
      "Shaped",
      methods = list(
        dim = trait_method(params(x)),
        summary = trait_method(params(object, "..."))
      ),
      description = "Has a shape.",
      tag = "kind",
      required_fields = list(
        size = type_double(),
        name = field(type_character(), description = "The name.")
      )
    ))
  )
  for (name in names(calls)) {
    declare_in("corebuilt", eval(calls[[name]]))
    qname <- paste0("corebuilt::", name)
    record <- r8_trait_record(qname)
    built <- built_in_core("corebuilt", calls[[name]])
    expect_identical(built[["qname"]], qname)
    expect_identical(r8_trait_record(qname), record)
  }
  expect_identical(built[["mapped"]], c(TRUE, TRUE))
  expect_identical(built[["dispatch"]], list("x", "object"))
})

test_that("the core's builder refuses a trait as new_trait() does", {
  m <- function(...) {
    as.call(list(quote(trait_method), quote(params(x, y)), ...))
  }
  t <- function(...) as.call(list(quote(new_trait), "T", ...))
  one <- function(method, name = "fit") {
    t(methods = as.call(c(quote(list), stats::setNames(list(method), name))))
  }
  calls <- list(
    quote(new_trait("2a")),
    quote(new_trait(c("a", "b"))),
    one(m(), "print"),
    one(m(), "as.list"),
    one(m(), ""),
    one(1),
    one(m(), "nrow"),
    one(quote(trait_method(params(object))), "show"),
    one(m(), "summary"),
    one(quote(trait_method(params(object, "*", y))), "summary"),
    one(quote(trait_method(params(x, "..."), dispatch = 1))),
    one(quote(trait_method(params(value)))),
    one(m(dispatch = c("x", "z"))),
    one(m(dispatch = "y"), "level<-"),
    one(quote(trait_method(
      params(a, b, c, d),
      dispatch = c("a", "b", "c", "d")
    ))),
    one(quote(trait_method(params(object, "...", y = 1))), "summary"),
    one(
      quote(trait_method(params(x, y, "..."), return_type = type_double())),
      "merge"
    ),
    one(
      quote(trait_method(params(x, y, "..."), dispatch = c("x", "y"))),
      "merge"
    ),
    one(m(default_impl = quote(function(x, y = 1 + 1) x))),
    one(m(default_impl = quote(function(x, y = arg(type_double())) x))),
    one(m(default_impl = quote(function(x) x))),
    one(m(default_impl = "x")),
    one(quote(trait_method(
      params(x, "..."),
      default_impl = function(x, ..., verbosity = 1L) x
    ))),
    one(quote(trait_method("x"))),
    one(quote(trait_method(function(x, y) x))),
    one(m(return_type = "Other")),
    one(m(return_type = quote(stop("no type")))),
    one(m(rules = quote(list(1)))),
    one(quote(trait_method(params(x, n = arg(type_integer(), 1.5))))),
    t(methods = 1),
    t(required_fields = quote(list(type_double()))),
    t(
      required_fields = quote(list(a = field(type_double(), sensitive = TRUE)))
    ),
    t(tag = "a", required_fields = quote(list(a = type_double())))
  )
  for (call in calls) {
    refused <- function(expr) {
      e <- tryCatch(expr, error = identity)
      list(class(e), sub(" *at 0x[0-9a-f]+", "", conditionMessage(e)))
    }
    by_r <- refused(declare_in("corerefused", eval(call)))
    by_core <- refused(built_in_core("corerefused", call))
    expect_true("error" %in% by_r[[1L]], info = deparse1(call))
    expect_identical(by_core, by_r, info = deparse1(call))
  }
})

test_that("a masked function refuses a trait before it is registered", {
  testthat::local_mocked_bindings(
    declaring_package = function(env) "pkgA",
    .package = "R8"
  )
  masked <- quote({
    quote <- function(...) NULL
    new_trait("T", methods = list(t1 = trait_method(params(x))))
  })
  expect_error(
    built_in_core("coremasked", masked),
    class = "r8_error_base_masked"
  )
  expect_identical(r8_namespace_owner("coremasked"), "")
  # Each part that is not one string has the refusal of a description.
  for (call in list(
    quote(new_trait("T", description = 1)),
    quote(trait_method(params(x), description = NA_character_))
  )) {
    expect_error(
      built_in_core("coremasked", call),
      class = "r8_error_description_invalid"
    )
  }
})
