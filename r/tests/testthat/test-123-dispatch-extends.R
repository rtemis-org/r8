# test-123-dispatch-extends.R
# ::R8::
# 2026- EDG rtemis.org

# Methods of a parent called on a child, the method that comes next, and the
# ancestor that a value holds.
#
# spec: R8/class-system#inheritance

chain_types <- function(ns) {
  declare_in(ns, {
    A <- new_struct("A", fields = list(a = type_double()))
    B <- new_struct("B", fields = list(b = type_double()), extends = A)
    C <- new_struct("C", fields = list(c = type_double()), extends = B)
    list(A = A, B = B, C = C)
  })
}

test_that("a parent's impl runs on the child, and generics in it dispatch on the child", {
  ty <- chain_types("dx1")
  A <- ty[["A"]]
  B <- ty[["B"]]
  C <- ty[["C"]]
  declare_in("dx1", {
    label <- generic("label", params(x))
    describe <- generic("describe", params(x))
    implement(label, A) <- function(x) "an A"
    implement(label, C) <- function(x) "a C"
    implement(describe, A) <- function(x) {
      y <- x
      y$a <- 10
      list(label = label(x), class = class(y)[1L])
    }
    x <- C(a = 1, b = 2, c = 3)
    out <- describe(x)
    expect_identical(out[["label"]], "a C")
    expect_identical(out[["class"]], "dx1::C")
    expect_identical(label(B(a = 1, b = 2)), "an A")
    # The cached impl serves the second call.
    expect_identical(describe(x)[["label"]], "a C")
  })
})

test_that("an impl is the unit of precedence through extends", {
  ty <- chain_types("dx2")
  A <- ty[["A"]]
  B <- ty[["B"]]
  C <- ty[["C"]]
  declare_in("dx2", {
    Profile <- new_trait(
      "Profile",
      methods = list(
        name = trait_method(params(x)),
        size = trait_method(params(x), default_impl = function(x) {
          "default size"
        })
      )
    )
    impl(
      Profile,
      target = A,
      methods = list(name = function(x) "A", size = function(x) "A size")
    )
    impl(Profile, target = B, methods = list(name = function(x) "B"))
    x <- C(a = 1, b = 2, c = 3)
    expect_identical(Profile@name(x), "B")
    # B's impl omits size: the trait's default implementation, not A's.
    expect_identical(Profile@size(x), "default size")
  })
})

test_that("a method that an impl omits takes the trait's default after a call through another impl", {
  declare_in("dxo", {
    A <- new_struct("A", fields = list(x = type_double()))
    B <- new_struct("B", fields = list(y = type_double()), extends = A)
    sized <- function(default) {
      new_trait(
        "Sized",
        methods = list(
          name = trait_method(params(x)),
          size = trait_method(params(x), default_impl = default),
          summary = trait_method(
            params(object, "..."),
            default_impl = if (!is.null(default)) {
              function(object, ...) "default summary"
            }
          )
        )
      )
    }
    Sized <- sized(function(x) "default size")
    named <- list(name = function(x) "named")
    whole <- c(
      named,
      size = function(x) "own size",
      summary = function(object, ...) "own summary"
    )
    a <- A(x = 1)
    b <- B(x = 1, y = 2)

    # The calls reach A's impl, which the child's impl then precedes.
    impl(Sized, target = A, methods = whole)
    expect_identical(Sized@size(b), "own size")
    expect_identical(summary(b), "own summary")
    impl(Sized, target = B, methods = named)
    expect_identical(Sized@size(b), "default size")
    expect_identical(summary(b), "default summary")

    # A's impl declared again omits two methods that it held.
    expect_identical(Sized@size(a), "own size")
    impl(Sized, target = A, methods = named)
    expect_identical(Sized@size(a), "default size")
    expect_identical(summary(a), "default summary")
    r8clear_dispatch()
    expect_identical(Sized@size(a), "default size")

    # implement() of one method keeps the others of the impl.
    impl(Sized, target = A, methods = whole)
    name <- Sized@name
    implement(name, A) <- function(x) "renamed"
    expect_identical(name(a), "renamed")
    expect_identical(Sized@size(a), "own size")
    expect_identical(summary(a), "own summary")

    # The trait declared again without its defaults.
    expect_identical(Sized@size(b), "default size")
    Sized <- sized(NULL)
    expect_error(Sized@size(b), class = "r8_error_method_missing")
  })
})

test_that("a trait declared again gives its default, another one or none, to the impls that omit the method", {
  declare_in("dxo3", {
    summed <- function(text) {
      new_trait(
        "Summed",
        methods = list(
          name = trait_method(params(x)),
          summary = trait_method(
            params(object, "..."),
            default_impl = if (!is.null(text)) function(object, ...) text
          )
        )
      )
    }
    Summed <- summed("first default")
    A <- new_struct("A", fields = list(x = type_double()))
    B <- new_struct("B", fields = list(y = type_double()), extends = A)
    named <- list(name = function(x) "named")
    impl(Summed, target = A, methods = named)
    impl(Summed, target = "dxo3frame", methods = named)
    impl(
      Summed,
      target = B,
      methods = c(named, summary = function(object, ...) "own summary")
    )
    a <- A(x = 1)
    b <- B(x = 1, y = 2)
    frame <- structure(list(), class = "dxo3frame")
    expect_identical(summary(a), "first default")
    expect_identical(summary(frame), "first default")

    Summed <- summed("second default")
    expect_identical(summary(a), "second default")
    expect_identical(summary(frame), "second default")
    expect_identical(summary(b), "own summary")

    # Without a default, the S3 generic refuses as the trait's dispatch does.
    Summed <- summed(NULL)
    expect_error(summary(a), class = "r8_error_method_missing")
    expect_error(summary(object = a), class = "r8_error_method_missing")
    expect_error(summary(frame), class = "r8_error_method_missing")
    expect_identical(summary(b), "own summary")

    Summed <- summed("third default")
    expect_identical(summary(a), "third default")
  })
})

test_that("an impl of two positions that omits a method takes the default after a call", {
  declare_in("dxo2", {
    A <- new_struct("A", fields = list(x = type_double()))
    B <- new_struct("B", fields = list(y = type_double()), extends = A)
    Pair <- new_trait(
      "Pair",
      methods = list(
        joined = trait_method(
          params(x, y),
          dispatch = c("x", "y"),
          default_impl = function(x, y) "default"
        )
      )
    )
    impl(
      Pair,
      targets = list(x = A, y = A),
      methods = list(joined = function(x, y) "A, A")
    )
    b <- B(x = 1, y = 2)
    expect_identical(Pair@joined(b, b), "A, A")
    impl(Pair, targets = list(x = B, y = B), methods = list())
    expect_identical(Pair@joined(b, b), "default")
    expect_identical(Pair@joined(b, A(x = 1)), "A, A")
  })
})

test_that("r8next_impl() continues from the provider, level by level", {
  ty <- chain_types("dx3")
  A <- ty[["A"]]
  B <- ty[["B"]]
  C <- ty[["C"]]
  declare_in("dx3", {
    path <- generic("path", params(x, sep))
    implement(path, A) <- function(x, sep) "A"
    implement(path, B) <- function(x, sep) paste("B", r8next_impl(), sep = sep)
    implement(path, C) <- function(x, sep) paste("C", r8next_impl(), sep = sep)
    expect_identical(path(C(a = 1, b = 2, c = 3), sep = "/"), "C/B/A")
    expect_identical(path(B(a = 1, b = 2), sep = "-"), "B-A")
    implement(path, A) <- function(x, sep) r8next_impl()
    expect_error(
      path(A(a = 1), sep = "/"),
      class = "r8_error_next_impl_missing"
    )
    expect_error(r8next_impl(), class = "r8_error_next_impl_outside_impl")
    # The method of an S3 generic of another package, by its type.
    implement(summary, A) <- function(object, ...) "A"
    implement(summary, B) <- function(object, ...) "B"
    implement(summary, C) <- function(object, ...) r8next_impl(A)
    expect_identical(summary(C(a = 1, b = 2, c = 3)), "A")
  })
})

test_that("r8upcast() and r8convert() return the value of an ancestor", {
  ty <- chain_types("dx4")
  A <- ty[["A"]]
  B <- ty[["B"]]
  C <- ty[["C"]]
  declare_in("dx4", {
    x <- C(a = 1, b = 2, c = 3)
    a <- r8upcast(x, A)
    expect_identical(class(a), c("dx4::A", "r8_value"))
    expect_true(r8equal(a, A(a = 1)))
    expect_no_error(r8validate(a))
    b <- r8convert(x, B)
    expect_identical(names(unclass(b)), c("a", "b"))
    expect_identical(r8upcast(x, C), x)
    expect_identical(r8ancestors(C), c("dx4::B", "dx4::A"))
    expect_identical(r8ancestors(x), c("dx4::B", "dx4::A"))
    expect_identical(r8ancestors(A), character())
    expect_error(
      r8upcast(a, C),
      "`dx4::C` is not an ancestor of `dx4::A`",
      class = "r8_error_not_ancestor"
    )
    expect_error(
      r8upcast(b, C),
      "one of the ancestors `dx4::A`",
      class = "r8_error_not_ancestor"
    )
    expect_error(
      impl(From(C), target = A, methods = list(from = function(x) A(a = x$a))),
      class = "r8_error_from_reserved"
    )
  })
})

test_that("a stale child refuses ancestors, upcast, and forwarded dispatch", {
  declare_in("dx5", {
    A <- new_struct("A", fields = list(a = type_double()))
    B <- new_struct("B", fields = list(b = type_double()), extends = A)
    label <- generic("label", params(x))
    implement(label, A) <- function(x) "an A"
    b <- B(a = 1, b = 2)
    expect_warning(
      A <- new_struct("A", fields = list(a = type_double(), z = type_double())),
      class = "r8_warning_declaration_leaves_stale"
    )
    expect_error(r8ancestors(B), class = "r8_error_type_stale")
    expect_error(r8upcast(b, A), class = "r8_error_type_stale")
    expect_error(label(b), class = "r8_error_type_stale_dispatch")
  })
})
