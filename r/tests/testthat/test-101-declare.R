# test-101-declare.R
# ::R8::
# 2026- EDG rtemis.org

# Declarations: structs, enums, traits, and impls written in R.
#
# A type is declared once, and every check of its values follows from the
# declaration. These tests check that a declaration in R gives the
# declaration that a declaration in Rust gives, that a wrong declaration is
# refused with the place of the problem, and that declaring a type again
# replaces it.

test_that("Kernel and Svm declared in R produce the IR of the fixture", {
  types <- declare_in("rtemis", {
    Kernel <- new_enum(
      "Kernel",
      variants = list(
        Linear = variant(),
        Rbf = variant(
          fields = list(
            gamma = field(
              type_double(exclusive_min = 0),
              description = "Kernel width."
            )
          )
        )
      ),
      description = "Kernel function."
    )
    Svm <- new_struct(
      "Svm",
      fields = list(
        cost = field(
          type_double(exclusive_min = 0),
          default = 1,
          description = "Cost of a margin violation."
        ),
        kernel = field(
          Kernel,
          default = Kernel@Linear,
          description = "Kernel function."
        ),
        weights = field(
          optional(type_vec(type_double(min = 0))),
          description = "Case weights."
        ),
        mtry = field(
          type_integer(min = 1L, allow_missing = TRUE),
          context = TRUE,
          description = "Variables per split."
        )
      ),
      rules = list(
        rule(
          kernel$gamma <= 10,
          description = "gamma is at most 10.",
          id = "RBF_GAMMA"
        ),
        rule(
          cost <= 100,
          when = is_variant(kernel, "Rbf"),
          description = "cost is at most 100 with the Rbf kernel.",
          id = "RBF_COST"
        )
      ),
      description = "Support vector machine settings.",
      version = 1L
    )
    list(Kernel = Kernel, Svm = Svm)
  })
  expect_identical(
    R8:::r8_canonical_json(r8to_json(types[["Kernel"]])),
    fixture_canonical("kernel.ir.json")
  )
  expect_identical(
    R8:::r8_canonical_json(r8to_json(types[["Svm"]])),
    fixture_canonical("svm.ir.json")
  )
  expect_s3_class(types[["Svm"]], c("r8_struct_type", "r8_type"))
  expect_identical(
    names(formals(types[["Svm"]])),
    c("cost", "kernel", "weights", "mtry")
  )
})

test_that("rules compile from R expressions to JSONLogic", {
  compile <- function(e) {
    out <- R8:::r8_logic(e)
    if (inherits(out, "r8_refused")) {
      R8:::r8_raise(out[["record"]])
    }
    out
  }
  expect_identical(
    compile(quote(kernel$gamma <= 10)),
    list("<=" = list(list(val = list("kernel", "gamma")), 10))
  )
  expect_identical(
    compile(quote(a == 1L)),
    list("===" = list(list(val = list("a")), 1L))
  )
  expect_identical(
    compile(quote(is.null(a) || !is.null(b))),
    list(
      or = list(
        list(is_null = list(list(val = list("a")))),
        list("!" = list(list(is_null = list(list(val = list("b"))))))
      )
    )
  )
  expect_identical(
    compile(quote(x %in% c("a", "b"))),
    list("in" = list(list(val = list("x")), list("a", "b")))
  )
  expect_identical(
    compile(quote(all(assays, nrow(.x$values) == n))),
    list(
      all = list(
        list(val = list("assays")),
        list(
          closure = list(
            ".x",
            list(
              "===" = list(
                list(nrow = list(list(element = list(".x", "values")))),
                list(val = list("n"))
              )
            )
          )
        )
      )
    )
  )
  expect_error(
    compile(quote(mad(x) > 1)),
    class = "r8_error_unknown_rule_function"
  )
  expect_error(compile(quote(x == NA)), class = "r8_error_rule_compares_na")
  # A path's names are taken literally, a period and a space included; a
  # name is a column name.
  expect_identical(
    compile(quote(Sepal.Length > `a b`$c)),
    list(
      ">" = list(list(val = list("Sepal.Length")), list(val = list("a b", "c")))
    )
  )
  expect_error(
    compile(quote(`$a` > 0)),
    class = "r8_error_rule_path"
  )
})

test_that("declaration errors name the problem and its location", {
  expect_error(
    declare_in("demo", new_struct("class", fields = list(x = type_double()))),
    class = "r8_error_declaration_failed"
  )
  e <- expect_error(
    declare_in("demo", {
      K <- new_enum(
        "K",
        variants = list(
          A = variant(),
          B = variant(fields = list(g = type_double()))
        )
      )
      new_struct(
        "S",
        fields = list(k = K),
        rules = list(rule(k == "B", description = "m", id = "R"))
      )
    }),
    class = "r8_error_declaration_failed"
  )
  expect_match(conditionMessage(e), "is_variant")
  expect_match(conditionMessage(e), "rule_type")
  expect_error(
    declare_in(
      "demo",
      new_struct(
        "S2",
        fields = list(
          dose_mg = field(type_double(), unit = "mg"),
          max_g = field(type_double(), unit = "g")
        ),
        rules = list(rule(dose_mg <= max_g, description = "m", id = "DOSE"))
      )
    ),
    class = "r8_error_declaration_failed"
  )
  expect_error(
    declare_in(
      "demo",
      new_struct(
        "S3",
        fields = list(x = field(type_integer(min = 1L), default = 0L))
      )
    ),
    class = "r8_error_declaration_failed"
  )
})

test_that("a double takes one bound per side, and an integer inclusive bounds", {
  expect_error(
    type_double(min = 0, exclusive_min = 0),
    class = "r8_error_value_problems_argument"
  )
  expect_error(
    type_double(max = 1, exclusive_max = 2),
    class = "r8_error_value_problems_argument"
  )
  e <- expect_error(
    type_integer(exclusive_min = 0L),
    class = "r8_error_call_arguments_unmatched"
  )
  expect_match(
    conditionMessage(e),
    "write `min = 1L`: the bounds `min` and `max` are inclusive",
    fixed = TRUE
  )
  e <- expect_error(
    type_integer(min = 0L, exclusive_max = 10L),
    class = "r8_error_call_arguments_unmatched"
  )
  expect_match(conditionMessage(e), "write `max = 9L`", fixed = TRUE)
  Type <- declare_in("bounds", {
    new_struct(
      "Range",
      fields = list(
        p = type_double(exclusive_min = 0, max = 1),
        n = type_integer(min = 1L, max = 9L)
      )
    )
  })
  expect_identical(Type(p = 1, n = 9L)$n, 9L)
  expect_error(Type(p = 0, n = 1L), class = "r8_error_value_problems")
  expect_error(Type(p = 0.5, n = 10L), class = "r8_error_value_problems")
})

test_that("a unit variant is an R8 value, and an unknown variant is an error", {
  K <- declare_in(
    "demo",
    new_enum("Figure", variants = list(Circle = variant(), Square = variant()))
  )
  v <- K@Circle
  expect_s3_class(v, c("demo::Figure@Circle", "demo::Figure", "r8_value"))
  expect_identical(R8:::value_variant(v), "Circle")
  expect_error(K@Hexagon, class = "r8_error_unknown_variant")
})

test_that("enum variants are built once and rebuilt after a redeclaration", {
  E <- declare_in(
    "variants",
    new_enum(
      "E",
      variants = list(
        A = variant(),
        B = variant(fields = list(x = type_double()))
      )
    )
  )
  expect_identical(E@B, E@B)
  expect_identical(E@A, E@A)
  expect_identical(E@B(x = 1)$x, 1)
  expect_error(E@C, class = "r8_error_unknown_variant")
  E <- declare_in(
    "variants",
    new_enum(
      "E",
      variants = list(
        A = variant(),
        C = variant(fields = list(y = type_integer()))
      )
    )
  )
  expect_identical(E@C(y = 2L)$y, 2L)
  expect_error(E@B, class = "r8_error_unknown_variant")
})

test_that("a type object outside a package carries its record, which registers it", {
  P <- declare_in("records", new_struct("P", fields = list(x = type_double())))
  record <- attr(P, "r8_record")
  expect_true(is.raw(record))
  expect_null(attr(P, "r8_ir"))
  expect_identical(rawToChar(record[1:3]), "R8D")
  # A damaged record is refused with its holder named and the action that
  # writes it again.
  bad <- record
  bad[length(bad)] <- xor(bad[length(bad)], as.raw(1L))
  e <- expect_error(
    R8:::register_records(list(bad), "somepkg"),
    class = "r8_error_record_damaged"
  )
  expect_s3_class(e, "r8_file_error")
  expect_identical(
    conditionMessage(e),
    paste0(
      "The declarations of package 'somepkg' do not read: the record's checksum does not match its content. [record_damaged]\n",
      "  Suggestion: reinstall 'somepkg'"
    )
  )
  e <- expect_error(
    R8:::register_records(list(bad[1:3])),
    class = "r8_error_record_format"
  )
  expect_match(
    conditionMessage(e),
    "The declarations that the type object carries do not read: the bytes are not an R8 declaration record.",
    fixed = TRUE
  )
  # Registering the record again changes nothing.
  before <- r8to_json(P)
  R8:::register_records(list(record))
  expect_identical(r8to_json(P), before)
})

test_that("a restored registry takes back the declarations made after its save", {
  token <- R8:::r8_registry_save()
  Q <- declare_in("restore", new_struct("Q", fields = list(x = type_double())))
  expect_true(R8:::r8_is_registered("restore::Q"))
  R8:::r8_registry_restore(token)
  expect_false(R8:::r8_is_registered("restore::Q"))
  # A token other than the most recent save's is an error.
  outer <- R8:::r8_registry_save()
  inner <- R8:::r8_registry_save()
  res <- R8:::r8_registry_release(outer)
  expect_s3_class(res, "r8_refused")
  expect_error(
    R8:::r8_raise(res[["record"]]),
    "reverse order of their saves",
    class = "r8_error_internal"
  )
  R8:::r8_registry_release(inner)
  R8:::r8_registry_release(outer)
  # The namespace claims made after a save are taken back too.
  token <- R8:::r8_registry_save()
  expect_identical(R8:::r8_claim_namespace("restoreclaim", "pkgA"), "")
  R8:::r8_registry_restore(token)
  expect_identical(R8:::r8_namespace_owner("restoreclaim"), "")
  expect_identical(R8:::r8_claim_namespace("restoreclaim", "pkgB"), "")
  # The type object carries its record, which registers it again.
  expect_identical(Q(x = 1)$x, 1)
})

test_that("a refused declaration leaves its namespace to another package", {
  token <- R8:::r8_registry_save()
  on.exit(R8:::r8_registry_restore(token))
  declare_from <- function(package, type) {
    testthat::local_mocked_bindings(
      declaring_package = function(env) package,
      .package = "R8"
    )
    declare_in("claimrefused", new_struct("S", fields = list(x = type)))
  }
  # A default that is no value of its type, and an object that is no type.
  expect_error(
    declare_from("pkgA", field(type_double(min = 0), default = -1)),
    class = "r8_error_declaration_failed"
  )
  expect_error(declare_from("pkgA", "double"), class = "r8_declaration_error")
  expect_identical(R8:::r8_namespace_owner("claimrefused"), "")
  declare_from("pkgB", type_double())
  expect_identical(R8:::r8_namespace_owner("claimrefused"), "pkgB")
  # So does a refused function, whose accepted declaration claims it.
  function_from <- function(package, fn) {
    testthat::local_mocked_bindings(
      declaring_package = function(env) package,
      .package = "R8"
    )
    declare_in(
      "claimfunction",
      new_function("f", fn)
    )
  }
  expect_error(
    function_from("pkgA", function(x = arg(type_double(), "a")) x),
    class = "r8_error_declaration_failed"
  )
  expect_identical(R8:::r8_namespace_owner("claimfunction"), "")
  # So does a function made where base R's `if` is masked.
  masked <- local({
    `if` <- function(...) NULL
    function(x) x
  })
  expect_error(function_from("pkgA", masked), class = "r8_error_base_masked")
  expect_identical(R8:::r8_namespace_owner("claimfunction"), "")
  function_from("pkgB", function(x = arg(type_double(), 1)) x)
  expect_identical(R8:::r8_namespace_owner("claimfunction"), "pkgB")
  # The refusal of the namespace comes before the declaration's problems.
  expect_error(
    declare_from("pkgA", "double"),
    "belongs to the package 'pkgB'; package 'pkgA' declares into it",
    class = "r8_error_namespace_owned"
  )
})

test_that("a write to a value of an unregistered type is refused", {
  token <- R8:::r8_registry_save()
  Gone <- declare_in(
    "restoreset",
    new_struct("Gone", fields = list(x = type_double()))
  )
  g <- Gone(x = 1)
  R8:::r8_registry_restore(token)
  expect_error(g$x <- 2, "restoreset::Gone", class = "r8_error_unknown_type")
  expect_error(
    g[["x"]] <- 2,
    "restoreset::Gone",
    class = "r8_error_unknown_type"
  )
  expect_identical(g$x, 1)
})

test_that("a constructor registers its own type from its record, and no type of a field", {
  held <- declare_in("restoreown", {
    describe <- generic("describe", params(x))
    list(
      describe = describe,
      Holder = new_struct("Holder", fields = list(x = type_dyn(describe)))
    )
  })
  token <- R8:::r8_registry_save()
  gone <- declare_in("restoreown", {
    describe <- held$describe
    One <- new_struct("One", fields = list(a = type_double()))
    implement(describe, One) <- function(x) "one"
    list(
      One = One,
      Rows = new_table_type("Rows", columns = list(a = type_double()))
    )
  })
  one <- gone$One(a = 1)
  expect_identical(held$Holder(x = one)$x, one)
  R8:::r8_registry_restore(token)
  # The type of the field is not registered: the refusal comes at once.
  tried <- character()
  local({
    testthat::local_mocked_bindings(
      ensure_registered = function(type) {
        tried <<- c(tried, attr(type, "r8_name"))
        FALSE
      },
      .package = "R8"
    )
    e <- expect_error(held$Holder(x = one), class = "r8_error_value_problems")
    expect_identical(e[["problems"]][["code"]], "unknown_type")
    expect_identical(e[["problems"]][["path"]], "/x")
    expect_identical(tried, character())
    # The type of the value itself is looked for in the constructor's record.
    expect_error(gone$One(a = 1), class = "r8_error_unknown_type")
    expect_error(gone$Rows(a = 1), class = "r8_error_unknown_type")
    expect_identical(tried, c("restoreown::One", "restoreown::Rows"))
  })
  expect_identical(gone$One(a = 1)$a, 1)
  expect_identical(gone$Rows(a = 1)[["a"]], 1)
  R8:::r8_registry_restore(token)
  expect_s3_class(r8convert(data.frame(a = 1), gone$Rows), "restoreown::Rows")
})

test_that("re-declaring a type replaces it", {
  declare_in("demo", new_struct("Again", fields = list(x = type_double())))
  T2 <- declare_in(
    "demo",
    new_struct("Again", fields = list(x = type_double(), y = type_logical()))
  )
  expect_match(r8to_json(T2), "\"y\"")
})

test_that("a computed field compiles its expression", {
  Type <- declare_in(
    "demo",
    new_struct(
      "Dose",
      fields = list(
        dose_mg = field(type_double(), unit = "mg"),
        dose_g = field(
          type_double(allow_missing = TRUE),
          compute = calc(dose_mg / 1000),
          unit = "g"
        )
      )
    )
  )
  expect_match(r8to_json(Type), "\"policy\":\"computed\"")
  expect_error(
    declare_in(
      "demo",
      new_struct(
        "Dose2",
        fields = list(
          dose_mg = field(type_double(), unit = "mg"),
          dose_g = field(
            type_double(allow_missing = TRUE),
            compute = calc(dose_mg + 1),
            unit = "g"
          )
        )
      )
    ),
    class = "r8_error_declaration_failed"
  )
})

test_that("every valid name can be a field, a variant, or a method", {
  Type <- declare_in(
    "demo",
    new_struct(
      "Names",
      fields = list(
        n = type_integer(),
        name = type_character(),
        description = type_character(),
        version = type_integer(),
        rules = type_semi_structured()
      )
    )
  )
  x <- Type(n = 1L, name = "a", description = "b", version = 2L, rules = list())
  expect_identical(x$n, 1L)
  expect_identical(x$description, "b")
  E <- declare_in(
    "demo",
    new_enum(
      "Kinds",
      variants = list(
        description = variant(),
        tag = variant(fields = list(of = type_double()))
      )
    )
  )
  expect_identical(R8:::value_variant(E@description), "description")
  Tr <- declare_in(
    "demo",
    new_trait("Named", methods = list(type = trait_method(params(x))))
  )
  expect_s3_class(Tr@type, "r8_generic")
})

test_that("member lists are named and their names are distinct", {
  expect_error(
    declare_in(
      "demo",
      new_struct("Dup", fields = list(a = type_double(), a = type_logical()))
    ),
    class = "r8_error_members_named_twice"
  )
  expect_error(
    declare_in("demo", new_struct("Unnamed", fields = list(type_double()))),
    class = "r8_error_members_unnamed"
  )
  expect_error(
    declare_in(
      "demo",
      new_enum("DupV", variants = list(A = variant(), A = variant()))
    ),
    class = "r8_error_members_named_twice"
  )
})

test_that("qualified rule functions compile like bare ones, and r8is_variant() tests R values", {
  expect_identical(
    R8:::r8_logic(quote(base::is.null(a))),
    list(is_null = list(list(val = list("a"))))
  )
  # The namespace of R's function of each word: base, or stats.
  for (w in c("median", "sd", "var")) {
    expect_identical(
      R8:::r8_logic(str2lang(sprintf("stats::%s(a) > 1", w))),
      R8:::r8_logic(str2lang(sprintf("%s(a) > 1", w)))
    )
  }
  x <- Raven(g = c("a", "a", "b"), d = c(1, 2, 5))
  expect_identical(
    r8summarize(x, list(m = calc(stats::median(d))), by = "g"),
    r8summarize(x, list(m = calc(median(d))), by = "g")
  )
  K <- declare_in(
    "demo",
    new_enum("Ks", variants = list(A = variant(), B = variant()))
  )
  expect_true(r8is_variant(K@A, "A"))
  expect_false(r8is_variant(K@A, "B"))
  expect_error(r8is_variant(1, "A"), class = "r8_error_not_enum_value")
  expect_false(exists(
    "is_variant",
    envir = asNamespace("R8"),
    inherits = FALSE
  ))
})

test_that("a failed declaration leaves the registry unchanged", {
  Point <- declare_in(
    "regfail",
    new_struct("Point", fields = list(x = type_double(min = 0)))
  )
  before <- r8to_json(Point)
  # A failed replacement keeps the registered declaration.
  expect_error(
    declare_in(
      "regfail",
      new_struct(
        "Point",
        fields = list(x = field(type_double(min = 0), default = -1))
      )
    ),
    class = "r8_error_declaration_failed"
  )
  expect_identical(r8to_json(Point), before)
  expect_s3_class(Point(x = 1), "regfail::Point")
  # A failed new declaration registers nothing.
  expect_error(
    declare_in(
      "regfail",
      new_struct(
        "Line",
        fields = list(n = field(type_integer(min = 1L), default = 0L))
      )
    ),
    class = "r8_error_declaration_failed"
  )
  res <- R8:::r8_type_document("regfail::Line")
  expect_s3_class(res, "r8_refused")
  expect_error(
    R8:::r8_raise(res[["record"]]),
    "`regfail::Line` is not registered.",
    fixed = TRUE,
    class = "r8_error_unknown_type"
  )
  # A failed first declaration in a namespace leaves no document for it.
  expect_error(
    declare_in(
      "regfresh",
      new_struct(
        "Bad",
        fields = list(n = field(type_integer(min = 1L), default = 0L))
      )
    ),
    class = "r8_error_declaration_failed"
  )
  expect_s3_class(R8:::r8_type_document("regfresh::Bad"), "r8_refused")
  expect_null(R8:::r8_check_namespaces("regfresh", "regfresh"))
  # An identical declaration is accepted again.
  expect_no_error(declare_in(
    "regfail",
    new_struct("Point", fields = list(x = type_double(min = 0)))
  ))
  expect_identical(r8to_json(Point), before)
})

test_that("a type and a trait of one name are refused in either order", {
  declare_in(
    "collide",
    new_trait("Size", methods = list(total = trait_method(params(x))))
  )
  expect_error(
    declare_in("collide", new_struct("Size", fields = list(a = type_double()))),
    class = "r8_error_declaration_failed"
  )
  declare_in("collide", new_struct("Figure", fields = list(a = type_double())))
  expect_error(
    declare_in(
      "collide",
      new_trait("Figure", methods = list(area = trait_method(params(x))))
    ),
    class = "r8_error_declaration_failed"
  )
})

test_that("the check of a whole namespace finds a type a replacement invalidates", {
  declare_in("replaced", {
    B <- new_struct("B", fields = list(x = type_double()))
    new_struct(
      "A",
      fields = list(b = B),
      rules = list(rule(
        b$x > 0,
        description = "b$x is positive.",
        id = "POSITIVE"
      ))
    )
  })
  expect_null(R8:::r8_check_namespaces("replaced", "replaced"))
  # B declared again without `x`: A's rule reads a field that B lacks.
  declare_in("replaced", new_struct("B", fields = list(y = type_double())))
  p <- R8:::r8_check_namespaces("replaced", "replaced")
  expect_s3_class(p, "r8_refused")
  expect_error(
    R8:::unwrap(p),
    "at replaced:/types/1/",
    fixed = TRUE,
    class = "r8_error_package_declarations_disagree"
  )
})

test_that("declaring a type takes time independent of the namespace's size", {
  skip_unless_installed_build()
  declare <- function(i) {
    declare_in(
      "scaling",
      new_struct(
        paste0("T", i),
        fields = list(a = type_double(min = 0), b = type_vec(type_integer())),
        rules = list(rule(
          a >= 0,
          description = "a is not negative.",
          id = "ORDER"
        ))
      )
    )
  }
  first <- system.time(
    for (i in 1:50) {
      declare(i)
    }
  )[["elapsed"]]
  for (i in 51:400) {
    declare(i)
  }
  last <- system.time(
    for (i in 401:450) {
      declare(i)
    }
  )[["elapsed"]]
  # Quadratic declaration made the last 50 about 8 times slower than the
  # first; linear, about the same.
  expect_lt(last, 3 * first + 0.05)
})

test_that("field-type arguments are checked at their call, with the core's messages", {
  # NA is a missing bound, refused; NULL is no bound.
  expect_error(
    type_integer(min = NA),
    class = "r8_error_value_problems_argument"
  )
  expect_error(
    type_double(max = NA_real_),
    class = "r8_error_value_problems_argument"
  )
  expect_identical(
    unclass(type_integer(min = 1)),
    unclass(type_integer(min = 1L))
  )
  expect_error(
    type_integer(min = 1.5),
    class = "r8_error_value_problems_argument"
  )
  expect_error(
    type_integer(values = c(1, NA)),
    class = "r8_error_value_problems_argument"
  )
  expect_error(
    type_double(min = Inf),
    class = "r8_error_number_invalid"
  )
  expect_error(
    type_double(min = 0, exclusive_min = 0),
    class = "r8_error_value_problems_argument"
  )
  e <- expect_error(
    type_character(pattern = "(a"),
    class = "r8_error_pattern_invalid"
  )
  expect_identical(e[["cause"]][["headline"]], "unclosed group")
  expect_error(
    type_vec(type_logical(), min_length = 3, max_length = 2),
    class = "r8_error_value_problems_argument"
  )
  expect_error(type_vec(1), class = "r8_error_not_field_type")
  # A class of R8's that a list holds by hand states no form of it.
  forged <- structure(list(kind = 1), class = "r8_field_type")
  expect_error(
    impl_tuple(list(forged), "x", "`f()`"),
    class = "r8_error_dispatched_position_invalid"
  )
  expect_error(
    new_struct("Forged", fields = list(a = optional(forged))),
    class = "r8_error"
  )
  forged <- structure(list(), class = "r8_type")
  expect_error(type_vec(forged), class = "r8_error_not_field_type")
  forged <- structure(list(fields = "a"), class = "r8_variant")
  expect_error(
    new_enum("Forged", variants = list(A = forged)),
    class = "r8_error"
  )
  expect_error(
    type_btree_map(type_logical(), keys = type_logical()),
    class = "r8_error_not_character_type"
  )
  expect_error(
    field(
      type_logical(allow_missing = TRUE),
      compute = calc(x + 1),
      context = TRUE
    ),
    class = "r8_error_value_problems_argument"
  )
  expect_identical(
    unclass(type_vec(type_double(min = 0), max_length = 3L)),
    list(
      kind = "vec",
      element = type_double(min = 0),
      max_length = 3L
    )
  )
  expect_identical(
    unclass(type_integer(min = 2)),
    list(kind = "integer", min = 2L)
  )
})

test_that("a field with a reserved name fails as a declaration, with its code and path", {
  e <- expect_error(
    declare_in(
      "demo",
      new_struct("Reserved", fields = list(`if` = type_double()))
    ),
    class = "r8_error_declaration_failed"
  )
  expect_match(
    conditionMessage(e),
    "must not be a reserved word of R or Rust [name_reserved]",
    fixed = TRUE
  )
  expect_problem_at(e, "name_reserved at /fields/0/name")
})

test_that("a field's extensions are values of type_semi_structured(), each refused at its place", {
  extended <- function(extensions) {
    declare_in(
      "demo",
      new_struct(
        "Extended",
        fields = list(x = field(type_double(), extensions = extensions))
      )
    )
  }
  expect_no_error(extended(list(
    "a:n" = 1L,
    "a:x" = 1.5,
    "a:m" = list(b = "c", d = list(TRUE, NULL))
  )))
  expect_no_error(extended(list()))
  # A value of an R class, such as a date or a factor, is no value of type_semi_structured(), as in a field of that type.
  at_value <- "extension_value_invalid at /fields/0/extensions/a:v"
  for (bad in list(
    list(given = list("a:v" = c(1, 2)), at = at_value),
    list(given = list("a:v" = NA), at = at_value),
    list(
      given = list("a:m" = list(b = Inf)),
      at = "extension_value_invalid at /fields/0/extensions/a:m/b"
    ),
    list(given = list("a:v" = as.Date("2026-12-13")), at = at_value),
    list(given = list("a:v" = factor("a")), at = at_value),
    list(given = list("a:v" = structure(1L, class = "Kind")), at = at_value),
    list(
      given = list("a:m" = list(b = factor("a"))),
      at = "extension_value_invalid at /fields/0/extensions/a:m/b"
    ),
    list(
      given = list(1),
      at = "declaration_not_read at /fields/0/extensions"
    ),
    list(
      given = TRUE,
      at = "declaration_not_read at /fields/0/extensions"
    )
  )) {
    e <- expect_error(
      extended(bad$given),
      class = "r8_error_declaration_failed"
    )
    expect_problem_at(e, bad$at)
  }
  e <- expect_error(extended(list("a:v" = as.Date("2026-12-13"))))
  expect_match(
    conditionMessage(e),
    "the value of extension `a:v` must not have the attribute \"class\", which its type does not hold",
    fixed = TRUE
  )
  # A vector's message suggests its list of items, which R8 reads as an
  # array.
  e <- expect_error(extended(list("a:v" = c(1, 2))))
  expect_match(
    conditionMessage(e),
    "not a vector of 2 numbers; give the value as a list of its items, with `as.list()`",
    fixed = TRUE
  )
  expect_no_error(extended(list("a:v" = as.list(c(1, 2)))))
  # A factor's list holds factors, which are no values of
  # type_semi_structured().
  e <- expect_error(extended(list("a:v" = factor(c("a", "b")))))
  expect_match(conditionMessage(e), "not a factor of length 2", fixed = TRUE)
  expect_no_match(conditionMessage(e), "as.list()", fixed = TRUE)
})

test_that("a rule's whole number is one of R's integers", {
  r <- rule(a < 5L, description = "m", id = "SMALL")
  expect_identical(r$invariant[["<"]][[2L]], 5L)
  # An expression in R8's JSON form: a plain number is a double, and
  # `{"$integer": n}` an integer.
  constant <- function(text) {
    e <- sprintf('{"<": [{"val": ["a"]}, %s]}', text)
    unwrap(r8_logic_parse(e))[["<"]][[2L]]
  }
  expect_identical(constant("10"), 10)
  expect_identical(constant("3000000000"), 3e9)
  expect_identical(constant('{"$integer": 10}'), 10L)
  e <- expect_error(
    constant('{"$integer": 3000000000}'),
    class = "r8_error_rule_number"
  )
  expect_match(
    conditionMessage(e),
    "write `3000000000`, a double",
    fixed = TRUE
  )
  expect_error(
    unwrap(r8_logic_parse('{"!": {"val": ["a"]}}')), # rewrite-operands: keep
    class = "r8_error_rule_operands_form"
  )
})

test_that("a type's version is a whole number from 1 that R's integers hold", {
  declare_in("versions", {
    declarations <- list(
      function(v) {
        new_struct("S", fields = list(a = type_double()), version = v)
      },
      function(v) new_enum("E", variants = list(A = variant()), version = v),
      function(v) {
        new_table_type("T", columns = list(a = type_double()), version = v)
      }
    )
    refused <- list(
      out_of_range = 2^31,
      out_of_range = -2^31,
      not_integer = 1.5,
      not_integer = Inf,
      na_value = NA,
      type_mismatch = "2",
      scalar_length = c(1, 2)
    )
    for (declare_type in declarations) {
      for (i in seq_along(refused)) {
        expect_no_warning(
          e <- expect_error(
            declare_type(refused[[i]]),
            class = "r8_error_value_problems_argument"
          )
        )
        expect_match(
          conditionMessage(e),
          paste0("`version` [", names(refused)[[i]], "]"),
          fixed = TRUE
        )
      }
      for (v in list(0, -1, -1L)) {
        e <- expect_error(
          declare_type(v),
          class = "r8_error_declaration_failed"
        )
        expect_match(
          conditionMessage(e),
          "`version` must be at least 1 [version_zero]",
          fixed = TRUE
        )
        expect_problem_at(e, "version_zero at /version")
      }
      expect_match(
        r8to_json(declare_type(.Machine$integer.max)),
        "\"version\":2147483647",
        fixed = TRUE
      )
    }
  })
})

test_that("a declaration's lists of no IR form give declaration_not_read", {
  # Lists that are no form of the IR are one problem, `declaration_not_read`,
  # whose message the core words from the reader's.
  quaternion <- list(
    kind = "struct",
    name = "Q",
    version = 1L,
    fields = list(list(name = "a", type = list(kind = "quaternion")))
  )
  p <- r8_declare_type(quaternion, "rdq", "rdq::Q")
  expect_s3_class(p, "r8_refused")
  expect_identical(p[["record"]][["code"]], "declaration_failed")
  expect_match(p[["message"]], "quaternion", fixed = TRUE)
  expect_match(p[["message"]], "[declaration_not_read]", fixed = TRUE)
})

test_that("a default of an R8 type takes a value with fields, in construction and in a JSON read", {
  out <- declare_in("dft", {
    Kernel <- new_enum(
      "Kernel",
      variants = list(
        Rbf = variant(fields = list(gamma = type_double(exclusive_min = 0))),
        Linear = variant()
      ),
      tag = "kind"
    )
    Point <- new_struct(
      "Point",
      fields = list(x = type_double(), y = type_double())
    )
    Svm <- new_struct(
      "Svm",
      fields = list(
        kernel = field(Kernel, default = Kernel@Rbf(gamma = 0.1)),
        origin = field(Point, default = Point(x = 1, y = 2)),
        cost = field(type_double(), default = 1)
      )
    )
    list(Svm = Svm, Kernel = Kernel)
  })
  s <- out[["Svm"]]()
  expect_identical(R8:::value_variant(s$kernel), "Rbf")
  expect_identical(s$kernel$gamma, 0.1)
  expect_identical(s$origin$y, 2)
  r <- r8from_json(
    out[["Svm"]],
    '{"$type": "dft::Svm", "$types": {"dft::Svm": 1, "dft::Kernel": 1, "dft::Point": 1}, "cost": 3}'
  )
  expect_identical(r$kernel$gamma, 0.1)
  expect_identical(r$origin$x, 1)
  expect_identical(r$cost, 3)
})

test_that("a default is an R value of its type, held as a literal of its type", {
  Defaults <- declare_in(
    "dftr",
    new_struct(
      "Defaults",
      fields = list(
        day = field(type_date(), default = as.Date("2026-01-02")),
        at = field(
          type_posixct(zone = "UTC"),
          default = as.POSIXct("2026-01-02", tz = "UTC")
        ),
        limit = field(type_double(), default = Inf),
        bytes = field(type_raw(), default = as.raw(1:3)),
        cells = field(
          type_vec(type_double(allow_missing = TRUE)),
          default = c(1, NA)
        ),
        weights = field(
          type_btree_map(type_double()),
          default = c(a = 1, b = 2)
        ),
        steps = field(
          type_index_map(type_double()),
          default = list(b = 1, a = 2)
        ),
        group = field(
          type_factor(levels = c("a", "b")),
          default = factor("b", levels = c("a", "b"))
        ),
        m = field(type_matrix(type = type_double()), default = diag(2))
      )
    )
  )
  x <- Defaults()
  expect_identical(x$day, as.Date("2026-01-02"))
  expect_identical(x$at, as.POSIXct("2026-01-02", tz = "UTC"))
  expect_identical(x$limit, Inf)
  expect_identical(x$bytes, as.raw(1:3))
  expect_identical(x$cells, c(1, NA))
  expect_identical(names(x$steps), c("b", "a"))
  expect_identical(x$m, diag(2))
  # A document without the members takes the same defaults.
  r <- r8from_json(
    Defaults,
    '{"$type": "dftr::Defaults", "$types": {"dftr::Defaults": 1}}'
  )
  expect_true(r8equal(r, x))
  expect_identical(r8hash(r), r8hash(x))
})

test_that("a default given in another storage is the constructor's formal in its stored form", {
  D <- declare_in("dfts", {
    new_struct(
      "D",
      fields = list(
        n = field(type_integer(), default = 2),
        g = field(type_factor(levels = c("a", "b")), default = "b")
      )
    )
  })
  expect_identical(formals(D)[["n"]], 2L)
  expect_identical(formals(D)[["g"]], factor("b", levels = c("a", "b")))
  x <- unconverted(D())
  expect_identical(x$n, 2L)
  expect_identical(x$g, factor("b", levels = c("a", "b")))
})

test_that("a default outside its type in R is a declaration error", {
  refused <- function(type, default, code = "declaration_failed") {
    expect_error(
      declare_in(
        "dftx",
        new_struct("Bad", fields = list(v = field(type, default = default)))
      ),
      class = paste0("r8_error_", code)
    )
  }
  # The JSON form of a date or a raw vector is not its R form.
  refused(type_date(), "2026-01-02", "declaration_failed")
  refused(type_raw(), "aGk=")
  refused(type_factor(levels = "a"), "b")
  refused(type_integer(), NA)
  refused(type_double(), c(a = 1))
  Point <- declare_in(
    "dftx",
    new_struct("Point", fields = list(x = type_double()))
  )
  Spot <- declare_in(
    "dftx",
    new_struct("Spot", fields = list(x = type_double()))
  )
  refused(Point, Spot(x = 1))
  refused(Point, list(x = 1), "declaration_failed")
  refused(
    optional(host_class("lm")),
    structure(list(), class = "lm"),
    "declaration_failed"
  )
  # An option of a whole object takes no default but `NULL`, and one of an
  # atomic type, which states `allow_missing = TRUE`, takes a value.
  e <- tryCatch(
    declare_in(
      "dftx",
      new_struct(
        "Fit",
        fields = list(
          w = field(optional(type_vec(type_double())), default = c(1, 2))
        )
      )
    ),
    error = identity
  )
  expect_match(
    conditionMessage(e),
    paste(
      "the default of `w` must be `NULL`, because its type is",
      "`optional(type_vec(type_double()))`; leave `default` out, or write the type",
      "as `type_vec(type_double())` to keep the default"
    ),
    fixed = TRUE
  )
  Cost <- declare_in(
    "dftx",
    new_struct(
      "Cost",
      fields = list(x = field(type_double(allow_missing = TRUE), default = 1))
    )
  )
  expect_identical(Cost()$x, 1)
  # A declaration holds no table; its message names the two ways out.
  expect_error(
    declare_in(
      "dftx",
      new_struct(
        "Rows",
        fields = list(
          rows = field(
            type_table(columns = list(k = type_integer())),
            default = data.frame(k = 1:2)
          )
        )
      )
    ),
    "optional\\(type_table\\(\\.\\.\\.\\)\\)",
    class = "r8_error_declaration_failed"
  )
})

test_that("variant() refuses parts it would drop", {
  declare_in("variantparts", {
    S <- new_struct("S", fields = list(x = type_double()))
    expect_error(
      variant(of = S, fields = list(y = type_double())),
      class = "r8_error_variant_of_with_fields"
    )
    expect_error(
      variant(of = S, rules = list(rule(x > 0))),
      class = "r8_error_variant_of_with_rules"
    )
    expect_error(
      variant(rules = list(rule(x > 0))),
      class = "r8_error_variant_rules_without_fields"
    )
    expect_s3_class(variant(of = S), "r8_variant")
  })
})

test_that("a fill policy is a struct field's, whose type admits an absent value", {
  declare_in("fill1", {
    expect_error(
      new_struct("A", fields = list(a = field(type_double(), context = TRUE))),
      class = "r8_error_declaration_failed"
    )
    e <- expect_error(
      new_struct(
        "B",
        fields = list(
          t = type_table(
            columns = list(
              c = field(type_double(allow_missing = TRUE), context = TRUE)
            )
          )
        )
      ),
      class = "r8_error_declaration_failed"
    )
    expect_match(
      conditionMessage(e),
      paste(
        "column `c` must have no `compute` and no `context`, which a field of",
        "a struct takes [resolve_position]"
      ),
      fixed = TRUE
    )
    expect_problem_at(e, "resolve_position at /columns/0/resolve")
    C <- new_struct(
      "C",
      fields = list(
        mg = type_double(),
        g = field(type_double(allow_missing = TRUE), compute = calc(mg / 1000))
      )
    )
    expect_identical(r8resolve(C(mg = 500))$g, 0.5)
  })
})

test_that("column() declares a table column's own facts", {
  declare_in("col1", {
    Runs <- new_struct(
      "Runs",
      fields = list(
        t = type_table(
          columns = list(
            id = column(type_character(), unique = TRUE),
            note = column(
              type_character(allow_missing = TRUE),
              required = FALSE
            )
          )
        )
      )
    )
    ok <- Runs(t = data.frame(id = c("a", "b")))
    expect_s3_class(ok, "r8_value")
    expect_error(
      Runs(t = data.frame(id = c("a", "a"))),
      class = "r8_error_value_problems"
    )
    expect_error(
      new_struct("Bad", fields = list(x = column(type_double()))),
      class = "r8_error_declaration_failed"
    )
    cols <- R8:::type_ir(Runs)[["fields"]][[1L]][["type"]][["columns"]]
    expect_true(cols[[1L]][["unique"]])
    expect_false(cols[[2L]][["required"]])
  })
})

test_that("like of another kind than a table is refused before the reader", {
  # new_table_type() checks `like` before the declaration is read; the
  # reader's refusal of the same object (`field_type`) is tested in Rust,
  # tests/host_reader.rs.
  declare_in("like1", {
    S <- new_struct("S", fields = list(a = type_double()))
    expect_error(
      new_table_type("L1", like = S),
      "`like` of `L1` is a table type; `like1::S` is a struct.",
      fixed = TRUE,
      class = "r8_error_copy_source_kind"
    )
    expect_error(
      new_table_type("L2", like = type_double()),
      "`like` of `L2` is a table type; the type object is a double.",
      fixed = TRUE,
      class = "r8_error_copy_source_kind"
    )
    expect_false(R8:::r8_is_registered("like1::L2"))
  })
})

test_that("a count beyond R's integers declares, prints, and travels", {
  # R holds a count from 2^31 as a whole double, which a type's form reads as
  # the count.
  types <- list(
    min_length = function(n) type_vec(type_double(), min_length = n),
    max_length = function(n) type_vec(type_double(), max_length = n),
    nrow = function(n) type_matrix(type = type_double(), nrow = n),
    ncol = function(n) type_matrix(type = type_double(), ncol = n),
    dim = function(n) type_array(type = type_double(), dim = c(n, 2)),
    sparse_nrow = function(n) {
      type_sparse_matrix(type = type_double(), nrow = n)
    },
    sparse_ncol = function(n) type_sparse_matrix(type = type_double(), ncol = n)
  )
  for (member in names(types)) {
    for (n in c(2^31 - 1, 2^31, 2^32 - 1)) {
      info <- paste(member, n)
      digits <- format(n, digits = 10L, scientific = FALSE)
      type <- types[[member]](n)
      expect_match(paste(format(type), collapse = " "), digits, info = info)
      Counted <- declare_in(
        "counts",
        new_struct("Counted", fields = list(a = type), version = 1L)
      )
      expect_match(paste(format(Counted), collapse = " "), digits, info = info)
      expect_match(r8to_json(Counted), digits, fixed = TRUE, info = info)
      # The record of the declaration reads back to the same declaration.
      path <- tempfile(fileext = ".rds")
      on.exit(unlink(path), add = TRUE)
      saveRDS(Counted, path)
      expect_identical(format(readRDS(path)), format(Counted), info = info)
    }
  }
  # Where no declared type decides a number's kind, it stays the double.
  r <- rule(a < 3e9, description = "m", id = "LARGE")
  expect_identical(r[["invariant"]][["<"]][[2L]], 3e9)
  Large <- declare_in(
    "counts",
    new_struct(
      "Large",
      fields = list(
        a = type_double(max = 3e9),
        s = field(type_semi_structured(), default = 3e9)
      ),
      rules = list(r)
    )
  )
  x <- Large(a = 1)
  expect_identical(x$s, 3e9)
  expect_match(r8to_json(x), "\"s\":3000000000", fixed = TRUE)
  expect_error(Large(a = 3e9), "LARGE")
})

test_that("logical(0) is the empty vector of every atomic type", {
  # R writes `logical(0)` for an empty vector whose type it does not know,
  # such as the result of `sapply()` over no element.
  declared <- declare_in("empty_logical", {
    Held <- new_struct(
      "Held",
      fields = list(
        v = type_vec(type_double()),
        s = type_vec(type_character()),
        m = type_matrix(type = type_double())
      )
    )
    Cells <- new_table_type(
      "Cells",
      columns = list(
        d = type_double(),
        s = type_character(),
        n = type_integer(allow_missing = TRUE)
      )
    )
    Mapped <- new_struct(
      "Mapped",
      fields = list(m = type_btree_map(type_double()))
    )
    first <- new_function(
      "first",
      function(x = arg(type_vec(type_character()))) x
    )
    environment()
  })
  held <- declared$Held(
    v = logical(0),
    s = logical(0),
    m = matrix(logical(0), 0L, 0L)
  )
  expect_identical(held$v, double())
  expect_identical(held$s, character())
  expect_identical(held$m, matrix(double(), 0L, 0L))
  cells <- declared$Cells(d = logical(0), s = logical(0), n = logical(0))
  expect_identical(cells$d, double())
  expect_identical(cells$s, character())
  expect_identical(cells$n, integer())
  expect_identical(declared$first(logical(0)), character())
  # A map's empty form is `list()`, since a vector without names is no map.
  expect_error(
    declared$Mapped(m = logical(0)),
    class = "r8_error_value_problems"
  )
})

test_that("R binds an object of each type that the core declares in the namespace R8", {
  own <- r8_own_types()
  # The types of the record of a workflow run, which no function of R gives.
  run <- c(
    "RunStatus",
    "StepStatus",
    "RecordedValue",
    "ProgramExit",
    "ProgramRecord",
    "RecordedArgument",
    "RecordedResult",
    "ProgramChange",
    "RerunReason",
    "WrittenFile",
    "StepPointer",
    "RunMachine",
    "StepRecord",
    "ConsentSource",
    "RunConsent",
    "RunProcess",
    "RunFailure",
    "WorkflowRun"
  )
  expect_setequal(names(own), c(names(OWN_TYPES), "Columns", "Style", run))
  for (name in names(own)) {
    qname <- paste0("R8::", name)
    object <- type_object(qname)
    class <- own[[name]][["class"]]
    expect_identical(class(object), c(class, "r8_type", "function"))
    expect_identical(attr(object, "r8_name"), qname)
    # R8's own types are in every registry, so no object carries a record.
    expect_null(attr(object, "r8_record"))
    if (name %in% names(OWN_TYPES)) {
      bound <- get(OWN_TYPES[[name]], envir = asNamespace("R8"))
      expect_identical(bound, object)
    }
  }
  # The constructor takes the fields, each with its default.
  expect_identical(
    formals(type_object("R8::Style")),
    as.pairlist(alist(color = NA_character_, bold = NA, italic = NA))
  )
  expect_identical(
    names(formals(type_file_report))[1:5],
    c("type", "rows", "rules", "problems", "file")
  )
  expect_true(is.name(formals(type_file_report)$rows))
})

test_that("R binds each function and generic that the core declares in the namespace R8", {
  ns <- asNamespace("R8")
  own <- r8_own_functions()
  expect_setequal(names(own), names(OWN_FUNCTIONS))
  for (name in names(own)) {
    f <- get(OWN_FUNCTIONS[[name]], envir = ns)
    expect_identical(attr(f, "r8_function"), paste0("R8::", name))
    # The help takes the usage from the package's code, whose defaults are those
    # that the core declares.
    # A default that the code writes as a call, `c("", "NA")`, is its value.
    written <- lapply(formals(attr(f, "r8_source")), function(default) {
      if (is.call(default)) eval(default, ns) else default
    })
    expect_identical(as.pairlist(written), formals(f), label = name)
  }
  generics <- Filter(function(t) t[["generic"]], r8_own_traits())
  expect_setequal(names(generics), names(OWN_GENERICS))
  for (name in names(generics)) {
    g <- get(OWN_GENERICS[[name]], envir = ns)
    expect_identical(attr(g, "r8_trait"), paste0("R8::", name))
  }
  expect_identical(
    names(formals(r8map)),
    c("x", "f", "...", "by", "args", "n_threads", "verbosity")
  )
})

test_that("a declaration of R8's namespace that the core lacks is refused to R8 too", {
  # The code of R8's own namespace, whose package owns it.
  declare_own <- function(expr) eval(substitute(expr), asNamespace("R8"))
  expect_own_refused <- function(expr) {
    e <- expect_error(expr, class = "r8_error_internal")
    expect_match(conditionMessage(e), "holds no such", fixed = TRUE)
  }
  expect_own_refused(declare_own(new_table_type("Raven", open = TRUE)))
  expect_own_refused(declare_own(new_struct("Extra", fields = list())))
  expect_s3_class(Raven(a = 1), "R8::Raven")
})

test_that("the search for a type object reads the bindings of its own package alone", {
  op <- options(r8.namespace = "bound")
  on.exit(options(op))
  Own <- new_struct("Own", fields = list(x = type_double()))
  Renamed <- new_struct("Other", fields = list(x = type_double()))
  read <- character()
  package <- new.env()
  package$Own <- Own
  delayedAssign(
    "lazy",
    {
      read <- c(read, "lazy")
      Renamed
    },
    assign.env = package
  )
  makeActiveBinding("active", function() read <<- c(read, "active"), package)

  # The type's own name is read first, and no other binding is.
  expect_identical(bound_type("bound::Own", package), Own)
  expect_identical(read, character())
  # A type bound to another name is found without running an active binding.
  expect_identical(bound_type("bound::Other", package), Renamed)
  expect_identical(read, "lazy")
  # The own name of a type may hold another object, or be an active binding.
  expect_null(bound_type("elsewhere::Own", package))
  expect_null(bound_type("bound::active", package))
  expect_identical(read, "lazy")

  # A namespace that no loaded package owns holds no type object.
  expect_error(
    type_object("unowned::Thing"),
    class = "r8_error_type_object_not_loaded"
  )
})

test_that("a declaration through a function of base R belongs to its caller", {
  op <- options(r8.namespace = "viabase")
  on.exit(options(op))
  named <- function(x) attr(x, "r8_name")
  fields <- list(x = type_double())
  made <- lapply(c("A1", "A2"), new_struct, fields = fields)
  expect_identical(
    vapply(made, named, ""),
    c("viabase::A1", "viabase::A2")
  )
  # Functions of base R that call one another.
  made <- sapply("A3", new_struct, fields = fields, simplify = FALSE)
  expect_identical(named(made[[1L]]), "viabase::A3")
  made <- Map(new_struct, "A4", fields = list(fields))
  expect_identical(named(made[[1L]]), "viabase::A4")
  made <- lapply("E1", new_enum, variants = list(P = variant(), Q = variant()))
  expect_identical(named(made[[1L]]), "viabase::E1")
  made <- lapply("V1", new_table_type, columns = fields)
  expect_identical(named(made[[1L]]), "viabase::V1")
  # do.call() with the function and with its name, in a frame and in base.
  from <- function(f, ...) do.call(f, list("A5", fields = fields), ...)
  expect_identical(named(from(new_struct)), "viabase::A5")
  expect_identical(named(from("new_struct")), "viabase::A5")
  expect_identical(named(from(new_struct, envir = baseenv())), "viabase::A5")
  A <- lapply("A6", new_struct, fields = fields)[[1L]]
  made <- lapply("size_of", generic, params = params(x))[[1L]]
  expect_identical(attr(made, "r8_trait"), "viabase::size_of")
  made2 <- Map(`implement<-`, list(made), list(A), value = list(function(x) 2))
  expect_length(made2, 1L)
  expect_identical(made(A(x = 1)), 2)
  traits <- lapply(
    "Named",
    new_trait,
    methods = list(name_of = trait_method(params(x)))
  )
  own <- list(name_of = function(x) "a")
  lapply(traits, impl, target = A, methods = own)
  expect_identical(traits[[1L]]@name_of(A(x = 1)), "a")
  f <- lapply("twice", new_function, fn = function(x = arg(type_double())) {
    2 * x
  })
  expect_identical(attr(f[[1L]], "r8_function"), "viabase::twice")
  expect_identical(f[[1L]](2), 4)
  # The frame of a caller outside base is the declaring frame as it is.
  expect_identical(declaring_env(environment()), environment())
  expect_identical(declaring_env(baseenv()), globalenv())
})
