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
  Type <- declare_in("tr", {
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
  expect_identical(summary(Type(x = 1, y = 2)), "(1, 2)")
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
        hi = field(
          type_double(allow_missing = TRUE),
          description = "The upper end."
        )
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
        "[required_field_form]"
      ),
      fixed = TRUE
    )
    expect_problem_at(e, "required_field_form at /required_fields/0")
    # A redeclared struct keeps the required fields of its impls.
    expect_error(
      new_struct("Range", fields = list(hi = type_double())),
      class = "r8_error_declaration_failed"
    )
  })
})

test_that("new_trait() binds a generic for each name that no package holds", {
  Fit <- declare_in(
    "bound",
    new_trait(
      "Fit",
      methods = list(
        fit = trait_method(
          params(spec, x, "*", n = arg(type_integer(), 1)),
          dispatch = c("x", "spec"),
          default_impl = function(spec, x, n) spec,
          return_type = "Self",
          rules = list(positive = rule(n > 0L))
        )
      )
    )
  )
  fit <- Fit@fit
  expect_s3_class(fit, "r8_generic")
  # The arguments dispatched on are in the order of the parameters, and a
  # default is in its stored form.
  expect_identical(attr(fit, "r8_dispatch"), c("spec", "x"))
  expect_identical(formals(fit)[["n"]], 1L)
  Summed <- declare_in(
    "bound",
    new_trait(
      "Summed",
      methods = list(
        summary = trait_method(params(object, "...")),
        total = trait_method(params(x))
      )
    )
  )
  expect_identical(Summed@summary, base::summary)
  expect_s3_class(Summed@total, "r8_generic")
  expect_identical(default_impl("bound::Fit", "fit")("a", "b", 1L), "a")
  # A trait without methods and without required fields.
  Empty <- declare_in("bound", new_trait("Empty", required_fields = NULL))
  expect_length(unclass(Empty)[["generics"]], 0L)
})

test_that("each part of a trait that does not read is refused", {
  m <- function(...) {
    as.call(list(quote(trait_method), quote(params(x, y)), ...))
  }
  t <- function(...) as.call(list(quote(new_trait), "T", ...))
  one <- function(method, name = "fit") {
    t(methods = as.call(c(quote(list), stats::setNames(list(method), name))))
  }
  calls <- list(
    trait_name_invalid = quote(new_trait("2a")),
    trait_name_invalid = quote(new_trait(c("a", "b"))),
    method_name_reserved = one(m(), "print"),
    method_name_reserved = one(m(), "as.list"),
    members_unnamed = one(m(), ""),
    method_not_trait_method = one(1),
    method_name_taken = one(m(), "nrow"),
    trait_generic_s4 = one(quote(trait_method(params(object))), "show"),
    s3_method_formals = one(m(), "summary"),
    s3_method_boundary = one(
      quote(trait_method(params(object, "*", y))),
      "summary"
    ),
    dispatch_invalid = one(quote(trait_method(params(x, "..."), dispatch = 1))),
    dispatch_name_reserved = one(quote(trait_method(params(value)))),
    unknown_dispatch_argument = one(m(dispatch = c("x", "z"))),
    replacement_generic_dispatch = one(m(dispatch = "y"), "level<-"),
    dispatch_count = one(quote(trait_method(
      params(a, b, c, d),
      dispatch = c("a", "b", "c", "d")
    ))),
    s3_method_typed = one(
      quote(trait_method(params(object, "...", y = 1))),
      "summary"
    ),
    s3_method_typed = one(
      quote(trait_method(params(x, y, "..."), return_type = type_double())),
      "merge"
    ),
    s3_method_dispatch = one(
      quote(trait_method(params(x, y, "..."), dispatch = c("x", "y"))),
      "merge"
    ),
    s3_method_dispatch = one(
      quote(trait_method(params(x, y, "..."), dispatch = "y")),
      "merge"
    ),
    method_default = one(m(default_impl = quote(function(x, y = 1 + 1) x))),
    method_param_typed = one(m(
      default_impl = quote(function(x, y = arg(type_double())) x)
    )),
    method_formals = one(m(default_impl = quote(function(x) x))),
    method_not_function = one(m(default_impl = "x")),
    method_verbosity = one(quote(trait_method(
      params(x, "..."),
      default_impl = function(x, ..., verbosity = 1L) x
    ))),
    params_invalid = one(quote(trait_method("x"))),
    params_invalid = one(quote(trait_method(function(x, y) x))),
    return_type_invalid = one(m(return_type = "Other")),
    `no type` = one(m(return_type = quote(stop("no type")))),
    not_rule = one(m(rules = quote(list(1)))),
    members_not_list = t(methods = 1),
    members_unnamed = t(required_fields = quote(list(type_double()))),
    declaration_failed = t(
      required_fields = quote(list(a = field(type_double(), sensitive = TRUE)))
    ),
    declaration_failed = t(
      tag = "a",
      required_fields = quote(list(a = type_double()))
    )
  )
  expect_refused("corerefused", calls)
  # The place of a refusal, and the first refused part.
  n <- quote(trait_method(params(x, n = arg(type_integer(), 1.5))))
  calls <- list(
    "in the method `fit`" = one(n),
    "in the method `score`" = t(
      methods = bquote(list(fit = .(m()), score = .(n)))
    ),
    "name_pattern at /methods/0/name" = one(m(), "a b"),
    "name_pattern at /methods/0/name" = one(m(), "+"),
    "name_pattern at /tag" = t(tag = "2a"),
    declaration_not_read = t(tag = 1),
    method_name_reserved = one(m(), "!="),
    description_invalid = t(description = 1),
    description_invalid = one(m(description = NA_character_)),
    members_not_list = t(required_fields = character()),
    params_invalid = one(quote(trait_method(list(names = "x")))),
    params_invalid = one(quote(trait_method(data.frame(names = "x")))),
    # A class of R8's that a list holds by hand states no form of it.
    params_empty = one(quote(trait_method(
      structure(list(names = "x"), class = "r8_params")
    ))),
    params_invalid = one(quote(
      structure(list(return_type = 1), class = "r8_trait_method")
    )),
    value_problems_argument = one(m(stochastic = "yes")),
    value_problems_argument = one(m(stochastic = NA)),
    # The first refused part of a method, of the methods, and of the trait.
    method_not_function = one(m(default_impl = 1, return_type = "Other")),
    return_type_invalid = one(m(return_type = "Other", dispatch = "z")),
    method_not_trait_method = t(
      methods = quote(list(fit = 1)),
      required_fields = 1
    ),
    members_not_list = t(required_fields = 1, tag = 1)
  )
  expect_refused("corerefused", calls)
})

test_that("the core checks a trait's name before R evaluates its methods", {
  declare_in("coretaken", generic("level<-", params(x, value)))
  calls <- list(
    trait_name_invalid = quote(new_trait("2a", methods = stop("read"))),
    trait_name_taken = quote(new_trait("with_level", tag = stop("read"))),
    generic_name_invalid = quote(generic("a.b", params = stop("read"))),
    generic_name_reserved = quote(generic("levels<-", stop("read"))),
    generic_trait_taken = quote(generic("with_level", stop("read")))
  )
  expect_refused("coretaken", calls)
  # Nor does a replacement generic take the name of a trait.
  declare_in(
    "coretaken",
    new_trait("with_size", methods = list(size_of = trait_method(params(x))))
  )
  expect_refused(
    "coretaken",
    list(generic_trait_taken = quote(generic("size<-", params(x, value))))
  )
  testthat::local_mocked_bindings(
    declaring_package = function(env) "pkgA",
    .package = "R8"
  )
  expect_identical(r8_namespace_owner("coreclaim"), "")
  declare_in("coreclaim", new_trait("T"))
  expect_identical(r8_namespace_owner("coreclaim"), "pkgA")
  testthat::local_mocked_bindings(
    declaring_package = function(env) "pkgB",
    .package = "R8"
  )
  calls <- list(
    namespace_owned = quote(new_trait("T", methods = stop("read"))),
    namespace_owned = quote(generic("g", stop("read")))
  )
  expect_refused("coreclaim", calls)
  implemented <- quote({
    describe <- summary
    implement(describe, stop("read")) <- function(x) 1
  })
  expect_refused("coreclaim", list(namespace_owned = implemented))
})

test_that("implement() of an S3 generic claims the namespace of the type for its package", {
  # Code outside a package leaves the namespace to a package.
  A <- declare_in("coreclaims3", new_struct("A"))
  expect_identical(r8_namespace_owner("coreclaims3"), "")
  method <- function(package, type = A) {
    testthat::with_mocked_bindings(
      declare_in(
        "coreclaims3",
        implement(summary, type) <- function(object, ...) package
      ),
      declaring_package = function(env) package,
      .package = "R8"
    )
  }
  refuse <- function(...) stop("an S3 method of the test")
  testthat::with_mocked_bindings(
    expect_error(method("pkgA"), "of the test", fixed = TRUE),
    register_class_s3 = refuse,
    .package = "R8"
  )
  # The package claims nothing, and R8 holds no method that R lacks.
  expect_identical(r8_namespace_owner("coreclaims3"), "")
  expect_error(
    r8method(summary, A),
    class = "r8_error_generic_method_missing"
  )
  method("pkgA")
  expect_identical(r8_namespace_owner("coreclaims3"), "pkgA")
  expect_identical(summary(A()), "pkgA")
  expect_error(method("pkgB"), class = "r8_error_namespace_owned")
  expect_identical(summary(A()), "pkgA")
})

test_that("a masked function refuses a trait before it is registered", {
  testthat::local_mocked_bindings(
    declaring_package = function(env) "pkgA",
    .package = "R8"
  )
  expect_error(
    declare_in("coremasked", {
      quote <- function(...) NULL
      new_trait("T", methods = list(t1 = trait_method(params(x))))
    }),
    class = "r8_error_base_masked"
  )
  expect_identical(r8_namespace_owner("coremasked"), "")
})

# Whether the trait `qname` is registered as `expected`, the members of its IR
# document, states. `r8_ir_json()` writes a constant of a rule without its kind.
expect_declared_as <- function(qname, expected) {
  document <- function(trait) {
    sprintf(
      '{"$ir": 1, "namespace": "%s", "traits": [%s]}',
      sub("::.*", "", qname),
      trait
    )
  }
  registered <- R8:::r8_ir_json(R8:::r8_trait_ir(qname))
  expect_true(
    R8:::r8_ir_same(document(expected), document(registered)),
    info = registered
  )
}

test_that("a declared trait holds each part of its call", {
  declare_in("whole", {
    new_trait(
      "Fit",
      methods = list(
        fit = trait_method(
          params(spec, x, "*", n = arg(type_integer(), 1L, description = "N.")),
          dispatch = "x",
          description = "Fits.",
          default_impl = function(spec, x, n) spec,
          return_type = "Self",
          stochastic = TRUE,
          rules = list(positive = rule(n > 0L))
        ),
        summary = trait_method(params(object, "..."))
      ),
      description = "Has a fit.",
      tag = "kind",
      required_fields = list(
        size = type_double(),
        name = field(type_character(), description = "The name.")
      )
    )
  })
  expect_declared_as(
    "whole::Fit",
    '{"name": "Fit", "description": "Has a fit.", "tag": "kind",
      "required_fields": [
        {"name": "size", "type": {"kind": "double"}},
        {"name": "name", "type": {"kind": "character"}, "description": "The name."}],
      "methods": [
        {"name": "fit", "description": "Fits.", "positional": 2,
         "params": [
           "spec", {"name": "x", "dispatch": true},
           {"name": "n", "type": {"kind": "integer"}, "default": 1, "description": "N."}],
         "return_type": "Self", "stochastic": true, "has_default_impl": true,
         "rules": [{"id": "positive", "invariant": {">": [{"val": ["n"]}, 0]}}]},
        {"name": "summary", "params": ["object", "..."]}]}'
  )
})

test_that("a default that R code changes after trait_method() is the one declared", {
  m <- trait_method(params(x), default_impl = function(x) 1)
  m[["default_impl"]] <- function(y) 2
  expect_refused(
    "changed",
    list(
      method_formals = bquote(new_trait("T", methods = list(f = .(m))))
    )
  )
  m[["default_impl"]] <- NULL
  declare_in("changed", new_trait("T", methods = list(f = m)))
  expect_declared_as(
    "changed::T",
    '{"name": "T", "methods": [{"name": "f", "params": ["x"]}]}'
  )
})

test_that("each standard trait is declared as its documentation states", {
  expected <- c(
    Display = '"description": "A value\'s text for users.", "methods": [
      {"name": "format", "params": ["x", "..."], "description": "The text that print() shows."},
      {"name": "format_line", "params": ["x", "..."], "description": "The one-line format.",
       "has_default_impl": true}]',
    Debug = '"description": "A value\'s structure for developers.", "methods": [
      {"name": "str", "params": ["object", "..."], "description": "The structure, for developers."}]',
    Shape = '"description": "A value\'s dimensions.", "methods": [
      {"name": "dim", "params": ["x"], "description": "The dimensions."}]',
    PartialOrd = '"description": "An order between values of a type.", "methods": [
      {"name": "partial_cmp", "params": ["x", "y"],
       "description": "The order of x relative to y, or NA when not ordered."}]',
    Print = '"description": "A value\'s console output, in place of its format().", "methods": [
      {"name": "print", "params": ["x", "..."], "description": "Writes the value to the console."}]',
    Tabular = '"description": "A value that gives named columns.", "methods": [
      {"name": "columns", "params": ["x"],
       "description": "The columns, a named list of vectors of one length."},
      {"name": "to_raven", "description": "A raven of the columns.", "positional": 1,
       "has_default_impl": true, "params": ["x",
        {"name": "rownames_to", "host_default": {"host": "r", "text": "NULL"}},
        {"name": "drop_rownames", "type": {"kind": "logical"}, "default": false},
        {"name": "types", "host_default": {"host": "r", "text": "NULL"}},
        {"name": "rules", "host_default": {"host": "r", "text": "NULL"}},
        {"name": "reorder_levels", "type": {"kind": "logical"}, "default": false},
        {"name": "round_to_microsecond", "type": {"kind": "logical"}, "default": false},
        {"name": "convert_zones", "type": {"kind": "logical"}, "default": false},
        {"name": "verbosity", "type": {"kind": "integer", "min": 0, "whole_doubles": true},
         "default": 1}]}]',
    Table = '"description": "A value of a table type.", "methods": []'
  )
  for (name in names(expected)) {
    expect_declared_as(
      paste0("R8::", name),
      sprintf('{"name": "%s", %s}', name, expected[[name]])
    )
  }
})

# The objects that the calls of the tests of impls name, in the namespace `ns`.
impl_parts <- function(ns) {
  declare_in(ns, {
    A <- new_struct("A", fields = list(a = type_double()))
    B <- new_struct("B", fields = list(b = type_double()), extends = A)
    list(
      A = A,
      B = B,
      One = new_trait(
        "One",
        methods = list(
          fit = trait_method(
            params(x, n = arg(type_integer(), default = 1L)),
            return_type = type_subtype(A)
          ),
          label = trait_method(params(x), default_impl = function(x) "one")
        )
      ),
      Two = new_trait(
        "Two",
        methods = list(
          join = trait_method(params(x, y), dispatch = c("x", "y"))
        )
      ),
      Summ = new_trait(
        "Summ",
        methods = list(
          summary = trait_method(params(object, "...")),
          caption = trait_method(params(x))
        )
      ),
      describe = generic("describe", params(x)),
      combine = generic("combine", params(x, y), dispatch = c("x", "y")),
      as_a = r8converter(A)
    )
  })
}

test_that("impl() declares the impl that its call states", {
  fit <- quote(function(x, n) x)
  calls <- list(
    `coreimpls::A: fit` = bquote(impl(
      One,
      target = A,
      methods = list(fit = .(fit))
    )),
    `coreimpls::A: label fit` = bquote(impl(
      One,
      target = A,
      methods = list(
        label = function(x) "A",
        fit = impl_method(.(fit), return_type = B)
      )
    )),
    `"lm": fit` = bquote(impl(
      One,
      target = "lm",
      methods = list(fit = .(fit))
    )),
    `"frame": fit` = bquote(impl(
      One,
      target = host_class("frame", package = "pkg"),
      methods = list(fit = .(fit))
    )),
    `"dgCMatrix": fit` = bquote(impl(
      One,
      target = host_class("dgCMatrix", package = "Matrix", system = "s4"),
      methods = list(fit = .(fit))
    )),
    `vector of double: fit` = bquote(impl(
      One,
      target = type_vec(type_double()),
      methods = list(fit = .(fit))
    )),
    `matrix: fit` = bquote(impl(
      One,
      target = type_matrix(),
      methods = list(fit = .(fit))
    )),
    `coreimpls::A, coreimpls::B: join` = quote(impl(
      Two,
      targets = list(x = A, y = B),
      methods = list(join = function(x, y) 1)
    )),
    `any, "lm": join` = quote(impl(
      Two,
      targets = list(y = "lm"),
      methods = list(join = function(x, y) 1)
    )),
    `"lm", coreimpls::A: join` = quote(impl(
      Two,
      targets = list(y = A, x = "lm"),
      methods = list(join = function(x, y) 1)
    )),
    # `summary.lm()` is the class's own method.
    `"lm": caption has summary` = quote(impl(
      Summ,
      target = "lm",
      methods = list(caption = function(x) "lm")
    )),
    `coreimpls::A: summary caption` = quote(impl(
      Summ,
      target = A,
      methods = list(
        summary = function(object, ...) "A",
        caption = function(x) "A"
      )
    )),
    `coreimpls::A, "lm": from` = quote(impl(
      From("lm"),
      target = A,
      methods = list(from = function(x) x)
    )),
    `coreimpls::B, coreimpls::A: from` = quote(impl(
      From(A),
      target = B,
      methods = list(from = function(x) x)
    )),
    `coreimpls::A, vector of character: from` = quote(impl(
      From(type_vec(type_character())),
      target = A,
      methods = list(from = function(x) x)
    )),
    `coreimpls::A, "dgCMatrix": from` = quote(impl(
      From(host_class("dgCMatrix", package = "Matrix", system = "s4")),
      target = A,
      methods = list(from = function(x) x)
    ))
  )
  entries <- expect_impls("coreimpls", impl_parts("coreimpls"), calls)
  # The key of a class holds its package and its system, and a package's load
  # reads the S4 classes of the entry.
  frame <- unclass(host_class("frame", package = "pkg"))
  sparse <- host_class("dgCMatrix", package = "Matrix", system = "s4")
  sparse <- unclass(sparse)
  A <- list(kind = "named", name = "coreimpls::A")
  key <- function(name) entries[[name]][["key"]]
  classes <- function(name) {
    lapply(entries[[name]][["s4_classes"]], `[`, c("package", "class"))
  }
  One <- "coreimpls::One"
  expect_identical(key("\"frame\": fit"), r8_impl_key(One, list(frame)))
  expect_identical(key("\"dgCMatrix\": fit"), r8_impl_key(One, list(sparse)))
  from <- "coreimpls::A, \"dgCMatrix\": from"
  expect_identical(key(from), r8_impl_key("R8::From", list(A, sparse)))
  s4 <- list(list(package = "Matrix", class = "dgCMatrix"))
  expect_identical(classes("\"dgCMatrix\": fit"), s4)
  expect_identical(classes(from), s4)
  expect_identical(classes("\"frame\": fit"), list())
})

test_that("implement() declares the impl that its call states, with the methods of earlier calls", {
  parts <- impl_parts("coreimpls2")
  parts[["fit"]] <- parts[["One"]]@fit
  parts[["label"]] <- parts[["One"]]@label
  parts[["A2"]] <- impl_parts("coreimpls3")[["A"]]
  calls <- alist(
    `coreimpls2::A: describe` = implement(describe, A) <- function(x) "A",
    `"lm": describe` = implement(describe, "lm") <- function(x) "lm",
    `vector of integer: describe` = implement(
      describe,
      type_vec(type_integer())
    ) <- function(x) "integer",
    `coreimpls2::A, coreimpls2::B: combine` = implement(combine, A, B) <-
      function(x, y) 1,
    `any, coreimpls2::B: combine` = implement(combine, y = B) <-
      function(x, y) 1,
    `"lm", any: combine` = implement(combine, "lm") <- function(x, y) 1,
    `coreimpls2::B, coreimpls2::A: combine` = implement(
      combine,
      y = A,
      x = B
    ) <- function(x, y) 1,
    `coreimpls2::B: fit` = implement(fit, B, return_type = B) <-
      function(x, n) x,
    `coreimpls2::B: fit label` = implement(label, B) <- function(x) "B",
    `coreimpls2::B: label fit` = implement(fit, B) <- function(x, n) x,
    `coreimpls2::A: format` = implement(format, A) <- function(x, ...) "A",
    `coreimpls2::A: format format_line` = implement(format_line, A) <-
      function(x, ...) "A",
    `coreimpls2::A: dim` = implement(dim, A) <- function(x) c(1L, 1L),
    `coreimpls2::A, "lm": from` = implement(as_a, "lm") <-
      function(x) A(a = 1),
    `coreimpls2::A, vector of character: from` = implement(
      as_a,
      type_vec(type_character())
    ) <- function(x) A(a = 1),
    `coreimpls2::A, coreimpls3::A: from` = implement(as_a, A2) <-
      function(x) A(a = 1)
  )
  expect_impls("coreimpls2", parts, calls)
  b <- parts[["B"]](a = 1, b = 2)
  expect_identical(parts[["label"]](b), "B")
  # A method that a later call keeps holds the return type of its own call.
  calls <- alist(
    `coreimpls2::B: label fit` = implement(fit, B, return_type = B) <-
      function(x, n) A(a = 1),
    `coreimpls2::B: fit label` = implement(label, B) <- function(x) "kept"
  )
  expect_impls("coreimpls2", parts, calls)
  expect_identical(parts[["label"]](b), "kept")
  expect_error(parts[["fit"]](b), class = "r8_error_value_problems_result")
})

test_that("a call that declares no impl is refused under its code", {
  parts <- impl_parts("coreimpls4")
  parts[["fit"]] <- parts[["One"]]@fit
  parts[["label"]] <- parts[["One"]]@label
  parts[["Other"]] <- impl_parts("coreimpls5")[["A"]]
  calls <- alist(
    impl_target_invalid = impl(One, methods = list()),
    impl_target_invalid = impl(One, target = 1),
    impl_targets_for_one = impl(One, targets = list(x = A)),
    impl_target_for_several = impl(Two, target = A),
    impl_targets_invalid = impl(Two, targets = list(A, B)),
    impl_targets_invalid = impl(Two, targets = list()),
    impl_targets_invalid = impl(Two, targets = "lm"),
    impl_targets_invalid = impl(Two),
    dispatched_position_scalar = impl(One, target = type_double()),
    impl_argument_not_dispatched = impl(Two, targets = list(z = A)),
    unknown_impl_method = impl(One, target = A, methods = list(fits = 1)),
    impl_method_missing = impl(One, target = A, methods = list()),
    impl_method_missing = impl(
      Two,
      targets = list(x = "lm", y = B),
      methods = list()
    ),
    method_formals = impl(
      One,
      target = A,
      methods = list(fit = function(z) z)
    ),
    method_not_function = impl(One, target = A, methods = list(fit = 1)),
    method_default = impl(
      One,
      target = A,
      methods = list(fit = function(x, n = 2L) x)
    ),
    host_method_exists = impl(
      Summ,
      target = "lm",
      methods = list(
        summary = function(object, ...) 1,
        caption = function(x) "lm"
      )
    ),
    host_class_s4_unknown = impl(
      Two,
      targets = list(
        x = host_class("noSuchClass", package = "methods", system = "s4")
      ),
      methods = list(join = function(x, y) 1)
    ),
    from_reserved = impl(
      From(B),
      target = A,
      methods = list(from = function(x) x)
    ),
    impl_argument_not_dispatched = implement(combine, z = A) <- function(x, y) {
      1
    },
    method_formals = implement(label, A) <- function(y) y,
    # A method alone leaves out one without a default.
    impl_method_missing = implement(label, A) <- function(x) "A",
    method_formals = implement(as_a, "lm") <- function(y) y,
    converter_source_invalid = implement(as_a, 1) <- function(x) x
  )
  env <- list2env(parts, parent = globalenv())
  within <- function(calls) {
    lapply(calls, function(call) bquote(eval(quote(.(call)), .(env))))
  }
  expect_refused("coreimpls4", within(calls))
  # The registry refuses these.
  calls <- alist(
    declaration_failed = impl(
      One,
      target = A,
      methods = list(
        fit = impl_method(function(x, n) x, return_type = type_double())
      )
    ),
    declaration_failed = implement(format, Other) <- function(x, ...) "other"
  )
  expect_refused("coreimpls4", within(calls))
})

test_that("a refusal of an impl names its part", {
  parts <- impl_parts("coreimpls6")
  refused <- function(call) {
    env <- list2env(parts, parent = globalenv())
    paste(refusal_of(declare_in("coreimpls6", eval(call, env))), collapse = " ")
  }
  expect_match(
    refused(quote(impl(One, target = NA_character_))),
    "r8_error_impl_target_invalid"
  )
  tagged <- quote(impl(
    One,
    target = A,
    methods = list(fit = function(x, n) x),
    tag_value = 1
  ))
  expect_match(refused(tagged), "the tag value is one string", fixed = TRUE)
  default <- refused(quote(implement(as_a, "lm") <- function(x = 1) x))
  expect_match(default, "r8_error_method_default")
  expect_match(default, "r8converter(A)", fixed = TRUE)
})

test_that("a call that declares no impl leaves what R8 held", {
  scope <- list2env(impl_parts("coreimpls7"), parent = globalenv())
  scope[["fit"]] <- scope[["One"]]@fit
  scope[["label"]] <- scope[["One"]]@label
  run <- function(code, env = scope) declare_in("coreimpls7", eval(code, env))
  recorded <- list()
  testthat::local_mocked_bindings(
    declaring_package = function(env) "pkgA",
    record_declaration = function(env, entry) {
      recorded <<- c(recorded, entry[["key"]])
    },
    .package = "R8"
  )
  held <- function() {
    traits <- c(fit = "coreimpls7::One", summary = "coreimpls7::Summ")
    list(
      registry = Map(r8_impl_types, traits, names(traits), TRUE),
      owner = r8_namespace_owner("coreimpls7"),
      functions = as.list(.r8_impls),
      recorded = recorded
    )
  }
  # `code` is refused with `text`, where R finds a generic in `envir` and the
  # method of a class by `method`.
  unchanged <- function(
    code,
    text,
    envir = s3_envir,
    method = existing_method
  ) {
    before <- held()
    refused <- testthat::with_mocked_bindings(
      refusal_of(run(code)),
      s3_envir = envir,
      existing_method = method,
      .package = "R8"
    )
    info <- paste(refused, collapse = "\n")
    expect_true(any(grepl(text, refused, fixed = TRUE)), info = info)
    expect_identical(held(), before, info = text)
  }
  summ <- quote(impl(
    Summ,
    target = A,
    methods = list(summary = function(object, ...) 1, caption = function(x) 1)
  ))
  of_class <- quote(impl(
    Summ,
    target = "coreimpls7frame",
    methods = list(caption = function(x) 1)
  ))
  unchanged(summ, "'summary' not found", envir = function(f) emptyenv())
  unreadable <- function(...) stop("a table of the test")
  unchanged(of_class, "a table of the test", method = unreadable)
  unchanged(of_class, "impl_method_missing")
  # At a package's load, the class lacks the method that it had.
  entry <- list(
    trait_name = "coreimpls7::Summ",
    type_name = "\"coreimpls7frame\"",
    adopted = "summary"
  )
  expect_error(bind_impl(entry), class = "r8_error_host_method_missing")
  # The methods of an earlier call stay as they are.
  run(quote(implement(fit, A) <- function(x, n) x))
  expect_identical(r8_namespace_owner("coreimpls7"), "pkgA")
  lost <- quote(implement(label, A) <- function(x, y) "refused")
  unchanged(lost, "method_formals")
  expect_identical(scope[["label"]](scope[["A"]](a = 1)), "one")
  calls <- alist(
    `coreimpls7::A: fit` = implement(fit, A) <- function(x, n) x
  )
  expect_impls("coreimpls7", as.list(scope), calls)
})

test_that("a refused impl is raised once an interrupt can end its handlers", {
  scope <- list2env(impl_parts("coreimpls9"), parent = globalenv())
  run <- function(code, env = scope) declare_in("coreimpls9", eval(code, env))
  suspended <- NULL
  expect_error(
    withCallingHandlers(
      run(quote(impl(One, target = A, methods = list()))),
      error = function(e) {
        frames <- vapply(sys.calls(), function(x) deparse1(x[[1L]]), "")
        suspended <<- "suspendInterrupts" %in% frames
        run(quote(implement(describe, B) <- function(x) "handler"))
      }
    ),
    class = "r8_error_impl_method_missing"
  )
  expect_false(suspended)
  # What the handler declared stays.
  b <- scope[["B"]](a = 1, b = 2)
  expect_identical(scope[["describe"]](b), "handler")
})

test_that("an interrupt while an impl is bound waits until the impl is whole", {
  skip_on_os("windows")
  parts <- impl_parts("coreimpls8")
  A <- parts[["A"]]
  Summ <- parts[["Summ"]]
  bind <- bind_impl
  # The first use of a function of base R loads it, and an interrupt during the
  # load makes the next use warn, "restarting interrupted promise evaluation",
  # in whichever test it is.
  Sys.sleep(0)
  testthat::local_mocked_bindings(
    bind_impl = function(entry) {
      tools::pskill(Sys.getpid(), tools::SIGINT)
      # A loop, since Sys.sleep() ends at an interrupt that R suspends.
      end <- Sys.time() + 0.05
      while (Sys.time() < end) {}
      bind(entry)
    },
    .package = "R8"
  )
  out <- tryCatch(
    {
      declare_in(
        "coreimpls8",
        impl(
          Summ,
          target = A,
          methods = list(
            summary = function(object, ...) "whole",
            caption = function(x) "whole"
          )
        )
      )
      for (i in seq_len(200L)) {
        Sys.sleep(0.01)
      }
      "not interrupted"
    },
    interrupt = function(cnd) "interrupted"
  )
  # A script that starts this file with `&` ignores SIGINT.
  skip_if(identical(out, "not interrupted"), "the session ignores SIGINT")
  expect_identical(out, "interrupted")
  a <- A(a = 1)
  expect_identical(c(summary(a), Summ@caption(a)), c("whole", "whole"))
})

test_that("a generic declared again with other defaults or names is refused before its impl runs", {
  ran <- 0L
  S <- declare_in("gen_again", {
    new_struct("S", fields = list(a = type_double()))
  })
  size <- function(max = 10, k = 1, type = NULL, more = alist()) {
    S <- S
    impl <- function(x, k) {
      ran <<- ran + 1L
      x$a * k
    }
    # The impl names the generic's parameters without their defaults.
    formals(impl) <- c(formals(impl), lapply(more, function(d) quote(expr = )))
    p <- bquote(params(x, k = arg(type_double(max = .(max)), .(k))))
    p <- as.call(c(as.list(p), more))
    declare_in("gen_again", {
      g <- generic("size", eval(p), return_type = type)
      implement(g, S) <- impl
      g
    })
  }
  s <- S(a = 2)
  first <- size()
  expect_identical(first(s), 2)
  # Another type and return type: the generic follows the registry.
  size(max = 100, type = type_double())
  expect_identical(first(s, 50), 100)
  for (other in list(
    function() size(k = 2),
    function() size(more = alist(z = 1))
  )) {
    now <- other()
    before <- ran
    e <- expect_error(first(s), class = "r8_error_function_declared_again")
    expect_match(
      conditionMessage(e),
      "`gen_again::size()` was declared again with other arguments or defaults",
      fixed = TRUE
    )
    expect_identical(ran, before)
    expect_identical(now(s, 3), 6)
  }
})

test_that("a method of a trait declared again with another default names the trait and the method", {
  scaled <- function(k) {
    p <- bquote(params(x, k = arg(type_double(), .(k))))
    declare_in("gen_again", {
      new_trait(
        "Scaled",
        methods = list(
          scale_by = trait_method(eval(p))
        )
      )
    })
  }
  first <- scaled(1)
  scaled(2)
  e <- expect_error(
    first@scale_by(1),
    class = "r8_error_function_declared_again"
  )
  expect_match(
    conditionMessage(e),
    "`gen_again::Scaled@scale_by()`",
    fixed = TRUE
  )
  expect_match(conditionMessage(e), "declare this trait again", fixed = TRUE)
})
