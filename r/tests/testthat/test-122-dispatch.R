# test-122-dispatch.R
# ::R8::
# 2026- EDG rtemis.org

# Generics that choose a method by the types of several arguments.
#
# spec: R8/class-system#multiple-dispatch

pair_types <- function(ns) {
  declare_in(ns, {
    A <- new_struct("A", fields = list(a = type_double()))
    A1 <- new_struct("A1", fields = list(a1 = type_double()), extends = A)
    A2 <- new_struct("A2", fields = list(a2 = type_double()), extends = A1)
    B <- new_struct("B", fields = list(b = type_double()))
    B1 <- new_struct("B1", fields = list(b1 = type_double()), extends = B)
    C <- new_struct("C", fields = list(c = type_double()))
    list(A = A, A1 = A1, A2 = A2, B = B, B1 = B1, C = C)
  })
}

test_that("a generic dispatches on the arguments it names, through extends", {
  ty <- pair_types("md1")
  list2env(ty, environment())
  declare_in("md1", {
    combine <- generic("combine", params(x, y, "..."), dispatch = c("x", "y"))
    expect_identical(attr(combine, "r8_dispatch"), c("x", "y"))
    expect_output(
      print(combine),
      "  x  its class selects the method\n  y  its class selects the method",
      fixed = TRUE
    )
    implement(combine, A, B) <- function(x, y, ...) "A, B"
    implement(combine, A1, B) <- function(x, y, ...) "A1, B"
    implement(combine, A, B1) <- function(x, y, ...) "A, B1"
    implement(combine, A1, B1) <- function(x, y, ...) "A1, B1"
    implement(combine, C) <- function(x, y, ...) "C, any"
    a <- A(a = 1)
    a1 <- A1(a = 1, a1 = 2)
    a2 <- A2(a = 1, a1 = 2, a2 = 3)
    b <- B(b = 1)
    b1 <- B1(b = 1, b1 = 2)
    expect_identical(combine(a, b), "A, B")
    expect_identical(combine(a1, b), "A1, B")
    expect_identical(combine(a2, b1), "A1, B1")
    expect_identical(combine(a, b1), "A, B1")
    expect_identical(combine(C(c = 1), 42), "C, any")
    expect_identical(combine(C(c = 1), NULL), "C, any")
    # The second call of each hits the cache.
    expect_identical(combine(a2, b1), "A1, B1")
    expect_error(combine(b, a), class = "r8_error_method_missing")
    expect_identical(r8method(combine, A1, B1)(a1, b1), "A1, B1")
    expect_identical(r8method(combine, x = C)(1, 2), "C, any")
    expect_output(
      print(combine),
      "Methods (5): (x, y)\n  md1::A   md1::B, md1::B1\n  md1::A1  md1::B, md1::B1\n  md1::C   any",
      fixed = TRUE
    )
  })
})

test_that("an omitted or named position matches any value", {
  ty <- pair_types("md2")
  list2env(ty, environment())
  declare_in("md2", {
    place <- generic("place", params(x, at, z), dispatch = c("x", "z"))
    implement(place, z = C) <- function(x, at, z) "any, C"
    implement(place, A, z = C) <- function(x, at, z) "A, C"
    implement(place, A) <- function(x, at, z) "A, any"
    implement(place, A1, C) <- function(x, at, z) "A1, C"
    expect_identical(place(B(b = 1), 0, C(c = 1)), "any, C")
    expect_identical(place(A(a = 1), 0, C(c = 1)), "A, C")
    expect_identical(place(A(a = 1), 0, B(b = 1)), "A, any")
    expect_identical(place(A2(a = 1, a1 = 2, a2 = 3), 0, C(c = 1)), "A1, C")
    expect_error(
      implement(place, at = A) <- function(x, at, z) NULL,
      class = "r8_error_impl_argument_not_dispatched"
    )
    expect_error(
      implement(place, z = A, z = C) <- function(x, at, z) NULL,
      class = "r8_error_impl_argument_twice"
    )
    expect_error(
      implement(place, A, B, C) <- function(x, at, z) NULL,
      class = "r8_error_impl_types_count"
    )
  })
})

test_that("an ambiguous call names the method to declare", {
  ty <- pair_types("md3")
  list2env(ty, environment())
  declare_in("md3", {
    combine <- generic("combine", params(x, y), dispatch = c("x", "y"))
    implement(combine, A1, B) <- function(x, y) "A1, B"
    implement(combine, A, B1) <- function(x, y) "A, B1"
    amb <- r8ambiguities(combine)
    expect_identical(nrow(amb), 1L)
    expect_identical(amb[["meet"]], "(md3::A1, md3::B1)")
    a1 <- A1(a = 1, a1 = 2)
    b1 <- B1(b = 1, b1 = 2)
    expect_error(combine(a1, b1), class = "r8_error_dispatch_ambiguous")
    # The error is not cached: declaring the meet disambiguates the call.
    implement(combine, A1, B1) <- function(x, y) "A1, B1"
    expect_identical(combine(a1, b1), "A1, B1")
    expect_identical(nrow(r8ambiguities(combine)), 0L)
  })
})

test_that("r8next_impl() continues to the unique less specific method or the one named", {
  ty <- pair_types("md4")
  list2env(ty, environment())
  declare_in("md4", {
    combine <- generic("combine", params(x, y), dispatch = c("x", "y"))
    implement(combine, A, B) <- function(x, y) "A, B"
    implement(combine, A1, B) <- function(x, y) paste("A1, B >", r8next_impl())
    implement(combine, A, B1) <- function(x, y) "A, B1"
    implement(combine, A1, B1) <- function(x, y) r8next_impl()
    a1 <- A1(a = 1, a1 = 2)
    expect_identical(combine(a1, B(b = 1)), "A1, B > A, B")
    expect_error(
      combine(a1, B1(b = 1, b1 = 2)),
      class = "r8_error_dispatch_ambiguous"
    )
    implement(combine, A1, B1) <- function(x, y) r8next_impl(A, B1)
    expect_identical(combine(a1, B1(b = 1, b1 = 2)), "A, B1")
    implement(combine, A1, B1) <- function(x, y) r8next_impl(C, B1)
    expect_error(
      combine(a1, B1(b = 1, b1 = 2)),
      class = "r8_error_impl_missing"
    )
    implement(combine, A, B) <- function(x, y) r8next_impl()
    expect_error(
      combine(A(a = 1), B(b = 1)),
      class = "r8_error_next_impl_missing"
    )
  })
})

test_that("r8next_impl() refuses an argument that the running impl does not serve", {
  ty <- pair_types("md6")
  list2env(ty, environment())
  declare_in("md6", {
    combine <- generic("combine", params(x, y), dispatch = c("x", "y"))
    implement(combine, A, B) <- function(x, y) paste("A, B:", x$a, y$b)
    implement(combine, B, B) <- function(x, y) "B, B"
    implement(combine, A1, A) <- function(x, y) "A1, A"
    a1 <- A1(a = 1, a1 = 2)
    b <- B(b = 1)
    # At the first position, and at the second, where another impl serves the
    # changed arguments.
    implement(combine, A1, B) <- function(x, y) {
      x <- B(b = 2)
      r8next_impl()
    }
    expect_error(
      combine(a1, b),
      "impl for `md6::A1` on a value of `md6::B`",
      class = "r8_error_next_impl_not_descendant"
    )
    implement(combine, A1, B) <- function(x, y) {
      y <- A(a = 2)
      r8next_impl()
    }
    expect_error(
      combine(a1, b),
      "impl for `md6::B` on a value of `md6::A`",
      class = "r8_error_next_impl_not_descendant"
    )
    # A value of the type or of a descendant continues.
    implement(combine, A1, B) <- function(x, y) {
      x <- A1(a = 3, a1 = 4)
      y <- B1(b = 5, b1 = 6)
      r8next_impl()
    }
    expect_identical(combine(a1, b), "A, B: 3 5")
    # An impl of the changed arguments that the call names is refused too.
    implement(combine, A1, B) <- function(x, y) {
      x <- B(b = 2)
      r8next_impl(A, B)
    }
    expect_error(
      combine(a1, b),
      "for \\(md6::A, md6::B\\) does not apply to `x`, a value of `md6::B`",
      class = "r8_error_impl_does_not_apply"
    )
  })
})

test_that("a trait's methods dispatch on several arguments, with one impl per tuple", {
  ty <- pair_types("md5")
  list2env(ty, environment())
  declare_in("md5", {
    Pair <- new_trait(
      "Pair",
      methods = list(
        join = trait_method(params(x, y), dispatch = c("x", "y")),
        label = trait_method(
          params(p, q),
          dispatch = c("p", "q"),
          default_impl = function(p, q) "default label"
        )
      )
    )
    impl(
      Pair,
      targets = list(x = A, y = B),
      methods = list(
        join = function(x, y) "A+B",
        label = function(p, q) "A, B label"
      )
    )
    impl(
      Pair,
      targets = list(x = A1, y = B),
      methods = list(join = function(x, y) "A1+B")
    )
    # A trait of several dispatched arguments takes `targets`, by name.
    refused <- function(expr, code) {
      expect_error(expr, class = paste0("r8_error_", code))
    }
    refused(
      impl(Pair, target = A, methods = list(join = function(x, y) 1)),
      "impl_target_for_several"
    )
    refused(
      impl(Pair, targets = list(A, B), methods = list(join = function(x, y) 1)),
      "impl_targets_invalid"
    )
    join <- Pair@join
    label <- Pair@label
    a1 <- A1(a = 1, a1 = 2)
    expect_identical(join(a1, B(b = 1)), "A1+B")
    # The impl for (A1, B) provides every method; `label` takes the default.
    expect_identical(label(a1, B(b = 1)), "default label")
    expect_identical(label(A(a = 1), B(b = 1)), "A, B label")
    expect_error(
      new_trait(
        "Bad",
        methods = list(
          one = trait_method(params(x, y), dispatch = c("x", "y")),
          two = trait_method(params(x))
        )
      ),
      class = "r8_error_declaration_failed"
    )
    expect_error(
      new_trait(
        "Tagged",
        tag = "kind",
        methods = list(
          pair = trait_method(params(x, y), dispatch = c("x", "y"))
        )
      ),
      class = "r8_error_declaration_failed"
    )
    expect_error(
      new_struct("Holder", fields = list(p = type_dyn(Pair))),
      class = "r8_error_declaration_failed"
    )
  })
})

test_that("dispatch arguments are checked at declaration", {
  declare_in("md6", {
    expect_error(
      generic("f", params(x, "..."), dispatch = c("x", "...")),
      class = "r8_error_unknown_dispatch_argument"
    )
    expect_error(
      generic("f", params(x, y), dispatch = "z"),
      class = "r8_error_unknown_dispatch_argument"
    )
    expect_error(
      generic("f", params(a, b, c, d), dispatch = c("a", "b", "c", "d")),
      class = "r8_error_dispatch_count"
    )
    expect_error(
      generic("lab<-", params(x, y, value), dispatch = c("x", "y")),
      class = "r8_error_replacement_generic_dispatch"
    )
    expect_error(
      generic("lab<-", params(x, y, value), dispatch = "y"),
      class = "r8_error_replacement_generic_dispatch"
    )
    expect_error(
      new_trait(
        "S",
        methods = list(
          merge = trait_method(params(x, y, "..."), dispatch = c("x", "y"))
        )
      ),
      class = "r8_error_s3_method_dispatch"
    )
    # A dispatched argument is forced; a missing one is R's own error.
    g <- generic("g", params(x, y), dispatch = c("x", "y"))
    expect_error(g(1), "argument \"y\" is missing")
  })
})

test_that("an impl of another namespace follows the orphan rule over its positions", {
  ty <- pair_types("md7")
  list2env(ty, environment())
  combine <- declare_in(
    "md7",
    generic("combine", params(x, y), dispatch = c("x", "y"))
  )
  Mine <- declare_in(
    "md8",
    new_struct("Mine", fields = list(m = type_double()))
  )
  expect_no_error(declare_in("md8", {
    implement(combine, A, Mine) <- function(x, y) "A, Mine"
  }))
  expect_identical(combine(A(a = 1), Mine(m = 1)), "A, Mine")
  expect_error(
    declare_in("md8", {
      implement(combine, y = Mine) <- function(x, y) NULL
    }),
    class = "r8_error_declaration_failed"
  )
  # The trait's namespace may not declare a tuple that md8 declares.
  expect_error(
    declare_in("md7", {
      implement(combine, A, Mine) <- function(x, y) "again"
    }),
    class = "r8_error_declaration_failed"
  )
  expect_identical(combine(A(a = 1), Mine(m = 1)), "A, Mine")
})

test_that("values without a class attribute hit the dispatch cache", {
  declare_in("md9", {
    Show <- new_trait(
      "Show",
      methods = list(
        show_it = trait_method(params(x), default_impl = function(x) {
          "default"
        })
      )
    )
    impl(Show, target = type_vec(type_double()), methods = list())
    impl(Show, target = type_matrix(), methods = list())
    show_it <- Show@show_it
    expect_identical(show_it(1), "default")
    expect_identical(show_it(matrix(1:4, 2)), "default")
    index <- R8:::.r8_dispatch[["md9::Show|show_it"]]
    expect_true(exists("type:double", envir = index, inherits = FALSE))
    expect_true(exists("matrix:integer", envir = index, inherits = FALSE))
  })
})
