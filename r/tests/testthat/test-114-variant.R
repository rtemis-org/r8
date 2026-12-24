# test-114-variant.R
# ::R8::
# 2026- EDG rtemis.org

# The name of an enum value's variant, and the test of one.
# spec: R8/class-system#values-in-r

resampler <- function(ns) {
  declare_in(ns, {
    Split <- new_struct(
      "Split",
      fields = list(train = type_vec(type_integer(min = 1L)))
    )
    new_enum(
      "Resampler",
      variants = list(
        KFold = variant(
          fields = list(n = field(type_integer(min = 2L), default = 10L))
        ),
        Bootstrap = variant(
          fields = list(n = field(type_integer(min = 1L), default = 25L))
        ),
        Custom = variant(of = Split),
        Loocv = variant()
      )
    )
  })
}

test_that("r8variant_name() names the variant of a struct, newtype, and unit variant", {
  Resampler <- resampler("variant1")
  expect_identical(r8variant_name(Resampler@KFold()), "KFold")
  expect_identical(r8variant_name(Resampler@Custom(train = 1L)), "Custom")
  expect_identical(r8variant_name(Resampler@Loocv), "Loocv")
  # The result is the caller's: changing it leaves the value's variant.
  cv <- Resampler@KFold()
  v <- r8variant_name(cv)
  v[1L] <- "Bootstrap"
  expect_identical(r8variant_name(cv), "KFold")
  expect_true(r8variant_name(cv) %in% c("KFold", "Loocv"))
  # A field write keeps the variant.
  cv$n <- 5L
  expect_identical(r8variant_name(cv), "KFold")
  # A value read from a document, and one that crossed serialize().
  expect_identical(
    r8variant_name(r8from_json(Resampler, r8to_json(Resampler@Loocv))),
    "Loocv"
  )
  expect_identical(r8variant_name(unserialize(serialize(cv, NULL))), "KFold")
})

test_that("the formals of a constructor are the fields of a struct and a newtype variant alone", {
  Resampler <- resampler("variant1f")
  read <- function(type, variant) {
    .Call(R8:::wrap__r8_variant_formals, type, variant)
  }
  expect_named(read("variant1f::Resampler", "KFold"), "n")
  expect_named(read("variant1f::Resampler", "Custom"), "train")
  refused <- list(
    c("variant1f::Resampler", "Loocv"),
    c("variant1f::Resampler", "Holdout"),
    c("variant1f::Split", "KFold"),
    c("variant1f::Missing", "KFold")
  )
  for (x in refused) {
    expect_error(
      read(x[[1L]], x[[2L]]),
      sprintf("`%s` is not registered", x[[1L]]),
      fixed = TRUE
    )
  }
})

test_that("r8variant_name() refuses a struct value and any other object", {
  Resampler <- resampler("variant2")
  Point <- declare_in(
    "variant2",
    new_struct("Point", fields = list(x = type_double()))
  )
  e <- expect_error(
    r8variant_name(Point(x = 1)),
    class = "r8_error_not_enum_value"
  )
  expect_identical(
    conditionMessage(e),
    paste0(
      "`x` must be an enum value, not a value of `variant2::Point`. [not_enum_value]\n",
      "    Expected: a value of an R8 enum\n",
      "    Received: <variant2::Point> x = 1"
    )
  )
  e <- expect_error(r8variant_name(1), class = "r8_error_not_enum_value")
  expect_identical(
    conditionMessage(e),
    paste0(
      "`x` must be an enum value, not a number. [not_enum_value]\n",
      "    Expected: a value of an R8 enum\n",
      "    Received: a number"
    )
  )
  others <- list(
    NULL,
    "KFold",
    NA,
    list(),
    mean,
    quote(a),
    quote(stop("evaluated")),
    globalenv(),
    Resampler,
    Resampler@KFold,
    variant(),
    # A value without its class, and the class without a value.
    unclass(Resampler@KFold()),
    structure(1, r8_variant = "KFold"),
    structure(list(), class = "r8_value"),
    structure(list(), class = class(Resampler@KFold()))
  )
  for (x in others) {
    expect_error(r8variant_name(x), class = "r8_error_not_enum_value")
    expect_error(
      r8is_variant(x, "KFold"),
      class = "r8_error_not_enum_value"
    )
  }
})

test_that("C's calls of R8's R functions read R8's namespace without a lookup", {
  # A `getNamespace` of the global environment answers R's lookups by name;
  # the namespace that `.onLoad` stored answers C's.
  assign("getNamespace", function(...) stop("masked"), envir = globalenv())
  on.exit(rm("getNamespace", envir = globalenv()))
  expect_error(r8variant_name(1), class = "r8_error_not_enum_value")
  expect_error(r8is_variant(1, "KFold"), class = "r8_error_not_enum_value")
})

test_that("r8is_variant() tests one variant that the enum declares", {
  Resampler <- resampler("variant3")
  cv <- Resampler@KFold()
  expect_true(r8is_variant(cv, "KFold"))
  expect_false(r8is_variant(cv, "Bootstrap"))
  expect_false(r8is_variant(cv, "Custom"))
  expect_true(r8is_variant(Resampler@Loocv, "Loocv"))
  expect_true(r8is_variant(Resampler@Custom(train = 1L), "Custom"))
  # A name the enum does not declare, with the nearest one.
  e <- expect_error(
    r8is_variant(cv, "KFol"),
    class = "r8_error_unknown_variant"
  )
  expect_identical(
    conditionMessage(e),
    paste0(
      "`KFol` is not a variant of `variant3::Resampler`. [unknown_variant]\n",
      "    Expected: one of the variants `KFold`, `Bootstrap`, `Custom`, or `Loocv`\n",
      "    Received: the text \"KFol\"\n",
      "  Suggestion: use `KFold`, whose name is nearest"
    )
  )
  e <- expect_error(r8is_variant(cv, ""), class = "r8_error_unknown_variant")
  expect_no_match(conditionMessage(e), "nearest")
  # `variant` is one string.
  for (v in list(
    c("KFold", "Bootstrap"),
    character(),
    NA_character_,
    NA,
    1,
    NULL,
    factor("KFold"),
    quote(KFold),
    list("KFold")
  )) {
    expect_error(
      r8is_variant(cv, v),
      class = "r8_error_value_problems_argument"
    )
  }
  # The type object's `@` reports an unknown variant with the same text.
  e <- expect_error(Resampler@KFol, class = "r8_error_unknown_variant")
  expect_match(
    conditionMessage(e),
    "use `KFold`, whose name is nearest",
    fixed = TRUE
  )
})

test_that("r8is_variant() follows a declaration made again, and an unregistered type", {
  Resampler <- resampler("variant4")
  cv <- Resampler@KFold()
  expect_error(
    r8is_variant(cv, "Jackknife"),
    class = "r8_error_unknown_variant"
  )
  declare_in(
    "variant4",
    new_enum(
      "Resampler",
      variants = list(KFold = variant(), Jackknife = variant())
    )
  )
  expect_false(r8is_variant(cv, "Jackknife"))
  expect_error(r8is_variant(cv, "Loocv"), class = "r8_error_unknown_variant")
  skip_without_oracle()
  # A value whose type no declaration of the session names.
  x <- oracle_any_value(list(), "nowhere::Shape", "Circle", "elsewhere")
  expect_identical(r8variant_name(x), "Circle")
  expect_true(r8is_variant(x, "Circle"))
  expect_false(r8is_variant(x, "Square"))
  expect_error(
    r8is_variant(x, 1),
    class = "r8_error_value_problems_argument"
  )
})
