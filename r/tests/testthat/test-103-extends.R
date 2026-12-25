# test-103-extends.R
# ::R8::
# 2026- EDG rtemis.org

# Structs that extend another struct.
#
# A child holds the fields and the rules of its parent, then its own. These
# tests check what it inherits, the defaults that it changes, and the values
# of each in the place of the other.
#
# spec: R8/class-system#inheritance

test_that("a child holds its parent's fields and rules, then its own", {
  declare_in("ext1", {
    A <- new_struct(
      "A",
      fields = list(a = field(type_double(), default = 1)),
      rules = list(rule(a > 0, description = "a is positive.", id = "A_POS"))
    )
    B <- new_struct(
      "B",
      fields = list(b = type_double()),
      rules = list(rule(b > 0, description = "b is positive.", id = "B_POS")),
      extends = A,
      defaults = list(a = 2)
    )
    C <- new_struct("C", fields = list(c = type_character()), extends = B)
    expect_identical(names(formals(C)), c("a", "b", "c"))
    expect_identical(formals(C)[["a"]], 2)
    x <- C(b = 3, c = "x")
    expect_identical(class(x), c("ext1::C", "ext1::B", "ext1::A", "r8_value"))
    expect_identical(R8:::value_type(x), "ext1::C")
    expect_true(inherits(x, "ext1::A"))
    expect_identical(x$a, 2)
    # The parent's rules apply to the child.
    expect_error(C(a = -1, b = 3, c = "x"), class = "r8_error_value_problems")
    expect_error(C(b = -3, c = "x"), class = "r8_error_value_problems")
    ir <- R8:::type_ir(C)
    expect_identical(ir[["extends"]], "ext1::B")
    expect_identical(
      vapply(ir[["fields"]], function(f) f[["inherited_from"]] %||% "", ""),
      c("ext1::A", "ext1::B", "")
    )
    # A JSON round trip keeps the child's type.
    y <- r8from_json(C, r8to_json(x))
    expect_true(r8equal(x, y))
    expect_identical(class(y), class(x))
  })
})

test_that("a field of a named type admits that type only", {
  declare_in("ext2", {
    A <- new_struct("A", fields = list(a = type_double()))
    B <- new_struct("B", fields = list(b = type_double()), extends = A)
    H <- new_struct("H", fields = list(x = A))
    expect_s3_class(H(x = A(a = 1)), "r8_value")
    expect_error(H(x = B(a = 1, b = 2)), class = "r8_error_value_problems")
  })
})

test_that("extends and defaults refuse what a child cannot declare", {
  declare_in("ext3", {
    A <- new_struct(
      "A",
      fields = list(
        a = field(type_double(), default = 1),
        o = field(type_double(na = TRUE), default = 1)
      )
    )
    expect_error(
      new_struct("B", extends = "A"),
      class = "r8_error_extends_invalid"
    )
    expect_error(
      new_struct("B", defaults = list(a = 2)),
      class = "r8_error_defaults_without_extends"
    )
    expect_error(
      new_struct("B", fields = list(a = type_double()), extends = A),
      class = "r8_error_declaration_failed"
    )
    expect_error(
      new_struct("B", extends = A, defaults = list(z = 1)),
      class = "r8_error_declaration_failed"
    )
    expect_error(
      new_struct("B", extends = A, defaults = list(a = NULL)),
      class = "r8_error_declaration_failed"
    )
    expect_error(
      new_struct("B", extends = A, defaults = list(a = 1, a = 2)),
      class = "r8_error_members_named_twice"
    )
    # Without its default, a field that admits NA is required as well.
    e <- expect_error(
      new_struct("B", extends = A, defaults = list(o = NULL)),
      class = "r8_error_declaration_failed"
    )
    expect_match(
      conditionMessage(e),
      "the default of the inherited field `o` must be `NA` or another value of its type, not `NULL`: a child changes a default and does not remove it [default_removed",
      fixed = TRUE
    )
    B <- new_struct("B", extends = A, defaults = list(o = NA))
    expect_identical(B()$o, NA_real_)
    expect_identical(formals(B)$o, NA_real_)
    expect_identical(A()$o, 1)
  })
})

test_that("a struct whose defaults violate its rules is refused", {
  declare_in("ext4", {
    expect_error(
      new_struct(
        "Range",
        fields = list(
          lo = field(type_double(), default = 5),
          hi = field(type_double(), default = 1)
        ),
        rules = list(rule(
          lo < hi,
          description = "lo is below hi.",
          id = "ORDER"
        ))
      ),
      class = "r8_error_declaration_failed"
    )
  })
})

test_that("a parent declared again leaves its children stale until they are declared again", {
  declare_in("ext5", {
    A <- new_struct("A", fields = list(a = type_double()))
    B <- new_struct("B", fields = list(b = type_double()), extends = A)
    impl(Display, target = B, methods = list(format = function(x, ...) "a B"))
    b <- B(a = 1, b = 2)
    expect_warning(
      A <- new_struct("A", fields = list(a = type_double(), z = type_double())),
      class = "r8_warning_declaration_leaves_stale"
    )
    expect_error(B(a = 1, b = 2), class = "r8_error_value_problems")
    # An existing value reads its fields and dispatches on its own impl.
    expect_identical(b$b, 2)
    expect_identical(format(b), "a B")
    B <- new_struct("B", fields = list(b = type_double()), extends = A)
    expect_s3_class(B(a = 1, b = 2, z = 3), "r8_value")
    expect_false("ext5::B" %in% R8:::r8_stale_types(character()))
  })
})

test_that("a struct whose parent is out of date names the ancestor that changed", {
  declare_in("ext7", {
    A <- new_struct("A", fields = list(a = type_double()))
    B <- new_struct("B", fields = list(b = type_double()), extends = A)
    C <- new_struct("C", fields = list(c = type_double()), extends = B)
    x <- C(a = 1, b = 2, c = 3)
    w <- expect_warning(
      A <- new_struct("A", fields = list(a = type_double(), z = type_double())),
      class = "r8_warning_declaration_leaves_stale"
    )
    expect_match(
      conditionMessage(w),
      "`ext7::B` and `ext7::C` are out of date, since `ext7::A` was declared again.",
      fixed = TRUE
    )
    expect_error(
      r8upcast(x, A),
      "`ext7::C` is out of date: `ext7::A`, which it extends through `ext7::B`, has changed.",
      fixed = TRUE,
      class = "r8_error_type_stale"
    )
    expect_warning(
      B <- new_struct("B", fields = list(b = type_double()), extends = A),
      "`ext7::C` is out of date, since its parent `ext7::B` was declared again.",
      fixed = TRUE,
      class = "r8_warning_declaration_leaves_stale"
    )
    expect_error(
      r8ancestors(C),
      "its parent `ext7::B` has changed since `ext7::C` was declared",
      fixed = TRUE,
      class = "r8_error_type_stale"
    )
  })
})

test_that("a stale parent is refused, and its child's namespace stays free", {
  testthat::local_mocked_bindings(
    declaring_package = function(env) "pkgA",
    .package = "R8"
  )
  declare_in("ext6", {
    A <- new_struct("A", fields = list(a = type_double()))
    B <- new_struct("B", fields = list(b = type_double()), extends = A)
    A <- new_struct("A", fields = list(a = type_double(), z = type_double()))
    expect_error(
      declare_in(
        "ext6child",
        new_struct("C", fields = list(c = type_double()), extends = B)
      ),
      "`ext6::B`",
      class = "r8_error_type_stale_declaration"
    )
    expect_identical(R8:::r8_namespace_owner("ext6child"), "")
    B <- new_struct("B", fields = list(b = type_double()), extends = A)
    C <- declare_in(
      "ext6child",
      new_struct("C", fields = list(c = type_double()), extends = B)
    )
    expect_identical(r8ancestors(C), c("ext6::B", "ext6::A"))
    expect_identical(R8:::r8_namespace_owner("ext6child"), "pkgA")
  })
})
