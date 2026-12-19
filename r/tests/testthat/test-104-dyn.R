# test-104-dyn.R
# ::R8::
# 2026- EDG rtemis.org

# Fields that hold a value of any type that implements a trait, type_dyn(Trait),
# or of any struct that extends another, type_subtype(Struct).
#
# spec: R8/class-system#dyn

dyn_types <- function(ns) {
  declare_in(ns, {
    Algorithm <- new_trait(
      "Algorithm",
      methods = list(fit = trait_method(params(x))),
      tag = "algorithm"
    )
    Plain <- new_trait(
      "Plain",
      methods = list(label = trait_method(params(x)))
    )
    Glmnet <- new_struct(
      "Glmnet",
      fields = list(alpha = type_double(min = 0, max = 1))
    )
    Cart <- new_struct("Cart", fields = list(depth = type_integer()))
    Pruned <- new_struct(
      "Pruned",
      fields = list(prune = type_logical()),
      extends = Cart
    )
    Point <- new_struct("Point", fields = list(x = type_double()))
    Color <- new_enum(
      "Color",
      variants = list(Red = variant(), Blue = variant())
    )
    impl(
      Algorithm,
      target = Glmnet,
      methods = list(fit = function(x) "glmnet"),
      tag_value = "GLMNET"
    )
    impl(Algorithm, target = Cart, methods = list(fit = function(x) "cart"))
    impl(Plain, target = Cart, methods = list(label = function(x) "cart"))
    impl(Plain, target = Color, methods = list(label = function(x) "color"))
    Model <- new_struct(
      "Model",
      fields = list(
        algo = type_option(type_dyn(Algorithm)),
        plain = type_option(type_dyn(Plain)),
        base = type_option(type_subtype(Cart))
      )
    )
    environment()
  })
}

test_that("a type_dyn() field holds an implementor, and a type_subtype() field a struct or a descendant", {
  e <- dyn_types("dyn1")
  m <- e$Model(
    algo = e$Glmnet(alpha = 0.5),
    plain = e$Pruned(depth = 2L, prune = TRUE)
  )
  expect_s3_class(m$algo, "dyn1::Glmnet")
  expect_error(
    e$Model(plain = e$Point(x = 1)),
    class = "r8_error_value_problems"
  )
  expect_s3_class(
    e$Model(base = e$Pruned(depth = 1L, prune = FALSE)),
    "r8_value"
  )
  expect_error(
    e$Model(base = e$Point(x = 1)),
    class = "r8_error_value_problems"
  )
})

test_that("a type_dyn(Tabular) field holds a raven and a value of a declared table type", {
  declare_in("dyn_tab", {
    Vitals <- new_table_type("Vitals", columns = list(age = type_double()))
    Study <- new_struct("Study", fields = list(data = type_dyn(Tabular)))
    # Every table is a raven, whose impl of Tabular applies, as at dispatch.
    s <- Study(data = Vitals(age = c(40, 52)))
    expect_s3_class(s$data, "dyn_tab::Vitals")
    expect_s3_class(Study(data = Raven(a = 1)), "r8_value")
    expect_identical(r8to_json(r8from_json(Study, r8to_json(s))), r8to_json(s))
    # A field holds R8 values alone, as its Expected states.
    e <- expect_error(
      Study(data = data.frame(a = 1)),
      class = "r8_error_value_problems"
    )
    expect_match(
      conditionMessage(e),
      "a value of an R8 type that implements `R8::Tabular`",
      fixed = TRUE
    )
    expect_no_match(conditionMessage(e), "a data frame or", fixed = TRUE)
  })
})

test_that("a type_dyn() value round-trips by tag value, by $type, and as a unit-only enum", {
  e <- dyn_types("dyn2")
  m <- e$Model(
    algo = e$Glmnet(alpha = 0.5),
    plain = e$Color@Red,
    base = e$Pruned(depth = 3L, prune = TRUE)
  )
  json <- r8to_json(m)
  expect_match(json, "\"algorithm\":\"GLMNET\"", fixed = TRUE)
  expect_match(json, "\"$type\":\"dyn2::Color\",\"type\":\"Red\"", fixed = TRUE)
  expect_match(json, "\"$type\":\"dyn2::Pruned\"", fixed = TRUE)
  back <- r8from_json(e$Model, json)
  expect_true(r8equal(back, m))
  expect_identical(r8hash(back), r8hash(m))
  # A descendant without its own impl writes its type name as its tag.
  p <- e$Model(algo = e$Pruned(depth = 1L, prune = FALSE))
  expect_match(r8to_json(p), "\"algorithm\":\"Pruned\"", fixed = TRUE)
  expect_true(r8equal(r8from_json(e$Model, r8to_json(p)), p))
})

test_that("tag values are names and unique among a trait's implementors", {
  e <- dyn_types("dyn3")
  declare_in("dyn3", {
    Other <- new_struct("Other", fields = list(k = type_double()))
    expect_error(
      impl(
        e$Algorithm,
        target = Other,
        methods = list(fit = function(x) NULL),
        tag_value = "GLMNET"
      ),
      class = "r8_error_declaration_failed"
    )
    expect_error(
      impl(
        e$Algorithm,
        target = Other,
        methods = list(fit = function(x) NULL),
        tag_value = "a-b"
      ),
      class = "r8_error_declaration_failed"
    )
    expect_error(
      impl(
        e$Plain,
        target = Other,
        methods = list(label = function(x) NULL),
        tag_value = "O"
      ),
      class = "r8_error_declaration_failed"
    )
  })
})

test_that("type_dyn() takes a trait or a generic, and type_subtype() a struct", {
  e <- dyn_types("dyn4")
  expect_error(type_dyn(e$Color), class = "r8_error_dyn_of_enum")
  expect_error(type_dyn(e$Cart), class = "r8_error_dyn_of_struct")
  expect_error(type_subtype(e$Algorithm), class = "r8_error_subtype_of_trait")
  expect_identical(unclass(type_subtype(e$Cart))[["kind"]], "subtype")
  expect_error(type_dyn("dyn4::Cart"), class = "r8_error_dyn_of_invalid")
  g <- declare_in("dyn4", generic("g", params(x)))
  expect_identical(unclass(type_dyn(g))[["trait"]], "dyn4::g")
})

test_that("a document naming an unregistered type names its namespace", {
  e <- dyn_types("dyn5")
  json <- paste0(
    "{\"$type\":\"dyn5::Model\",\"$types\":{\"dyn5::Model\":1,\"nopkg::Thing\":1},",
    "\"plain\":{\"$type\":\"nopkg::Thing\",\"a\":1}}"
  )
  err <- tryCatch(r8from_json(e$Model, json), error = function(e) e)
  expect_s3_class(err, "r8_error_document_types_unregistered")
  expect_s3_class(err, "r8_value_error")
  expect_match(
    conditionMessage(err),
    "no installed package declares namespace `nopkg`",
    fixed = TRUE
  )
  expect_error(
    r8from_json(e$Model, json, load = "no.such.package.r8"),
    class = "r8_error_package_not_installed"
  )
})

test_that("r8to_json_schema() writes a type_dyn() field open or as its registered implementors", {
  e <- dyn_types("dyn6")
  open <- R8:::r8_json_parse(r8to_json_schema(e$Model))
  algo <- open[["properties"]][["algo"]][["anyOf"]][[1L]]
  expect_identical(algo[["x-r8"]][["dyn"]], "dyn6::Algorithm")
  closed <- R8:::r8_json_parse(r8to_json_schema(e$Model, closed = TRUE))
  alts <- closed[["properties"]][["algo"]][["anyOf"]][[1L]][["anyOf"]]
  tags <- vapply(
    alts,
    function(a) a[["properties"]][["algorithm"]][["const"]],
    ""
  )
  expect_setequal(tags, c("GLMNET", "Cart", "Pruned"))
})

test_that("a value that is not a subtype or an implementor is named by what it is", {
  t <- declare_in("dynmsg", {
    Range <- new_struct("Range", fields = list(lo = type_double()))
    Other <- new_struct("Other")
    Planar <- new_trait(
      "Planar",
      methods = list(area = trait_method(params(x)))
    )
    impl(Planar, target = Range, methods = list(area = function(x) x$lo))
    S <- new_struct(
      "S",
      fields = list(
        r = type_option(type_subtype(Range)),
        p = type_option(type_dyn(Planar))
      )
    )
    list(S = S, Other = Other)
  })
  S <- t[["S"]]
  refused <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  refused(
    S(r = c(2, 5)),
    "value_problems"
  )
  refused(
    S(r = t[["Other"]]()),
    "value_problems"
  )
  refused(
    S(p = data.frame()),
    "value_problems"
  )
  refused(
    S(p = t[["Other"]]()),
    "value_problems"
  )
})

test_that("a trait without methods marks a family of types read by its tag", {
  t <- declare_in("dynmark", {
    H <- new_trait("Hyperparameters", tag = "algorithm")
    G <- new_struct("GLMNET", fields = list(alpha = type_double()))
    R <- new_struct("Ranger", fields = list(trees = type_integer()))
    impl(H, target = G, tag_value = "glmnet")
    impl(H, target = R, tag_value = "ranger")
    S <- new_struct("Setup", fields = list(hp = type_dyn(H)))
    list(G = G, R = R, S = S)
  })
  s <- t[["S"]](hp = t[["R"]](trees = 10L))
  j <- r8to_json(s)
  expect_match(j, '"algorithm":"ranger"', fixed = TRUE)
  expect_true(r8equal(r8from_json(t[["S"]], j), s))
  e <- expect_error(t[["S"]](hp = 1), class = "r8_error_value_problems")
  expect_identical(e[["problems"]][["code"]], "not_implementor")
})
