# test-109-declaration-errors.R
# ::R8::
# 2026- EDG rtemis.org

# The errors of declarations: the text of each problem names the member at fault, states what it must be and what
# was given, and says what to write.

test_that("a member that is no type, no value, or no variant is named with what was given", {
  declare_in("membererrors", {
    P <- new_struct("P", fields = list(x = type_double()))
    struct_of <- function(...) new_struct("S", fields = list(...))
    enum_of <- function(...) new_enum("En", variants = list(...))
    type <- " must have a field type, such as type_double(), or an R8 type, not "
    expect_problem(
      struct_of(a = "double"),
      paste0("field `a`", type, "the text \"double\" [field_type]")
    )
    expect_problem(
      struct_of(a = type_double),
      paste0(
        "field `a`",
        type,
        "a function; write `type_double()` [field_type]"
      )
    )
    expect_problem(
      struct_of(a = type_vec),
      paste0(
        "field `a`",
        type,
        "a function; write `type_vec(...)` [field_type]"
      )
    )
    expect_problem(
      struct_of(a = mean),
      paste0("field `a`", type, "a function [field_type]")
    )
    expect_problem(
      new_table_type("T", columns = list(a = type_double(), b = 1)),
      paste0("column `b`", type, "1 [field_type]")
    )
    expect_problem(
      new_trait("Tr", required_fields = list(a = 1)),
      paste0("field `a`", type, "1 [field_type]")
    )
    expect_problem(
      enum_of(A = variant(), B = variant(fields = list(x = 1))),
      paste0("variant `B`: field `x`", type, "1 [field_type]")
    )
    expect_problem(
      struct_of(a = column(type_double())),
      "field `a` must be declared with field(), not column(), which declares a column of a table"
    )
    expect_problem(
      struct_of(a = field(P, default = 1)),
      "the default of `a` must be a value of `membererrors::P`, not 1 [field_default]"
    )
    expect_problem(
      enum_of(A = type_double()),
      "variant `A` must be a call of variant(), as in `A = variant()`, not a field type"
    )
    expect_problem(
      enum_of(A = variant(of = 1)),
      "`of` of variant `A` must be a struct type, not 1"
    )
  })
})

test_that("a bound, an element, and a default state what the type must be", {
  declare_in("typeerrors", {
    P <- new_struct("P", fields = list(x = type_double(), n = type_integer()))
    struct_of <- function(...) new_struct("S", fields = list(...))
    order <- paste0(
      "field `a`: `min` must be at most `max`: `min` is 5, and `max` is 1 ",
      "[bounds_inverted]"
    )
    expect_problem(struct_of(a = type_integer(min = 5, max = 1)), order)
    expect_problem(struct_of(a = type_double(min = 5, max = 1)), order)
    expect_problem(
      struct_of(a = type_double(min = 0, max = 1, infinite = TRUE)),
      paste0(
        "field `a`: `infinite` must be left out: `min` and `max` bound the type, ",
        "so it holds no infinite value"
      )
    )
    expect_problem(
      struct_of(a = type_double(values = c(1, 2), infinite = TRUE)),
      "field `a`: `infinite` must be left out: `values` lists the values of the type, "
    )
    expect_error(
      type_double(min = 0, exclusive_min = 0),
      "`min` and `exclusive_min` must not both be given: they bound the same side.",
      fixed = TRUE
    )
    expect_error(
      type_vec(type_double(), min_length = 3, max_length = 1),
      "`min_length` must be at most `max_length`.",
      fixed = TRUE
    )
    element <- paste0(
      "field `a`: the elements of a matrix or an array must have an atomic type, ",
      "such as type_double(), not "
    )
    expect_problem(
      struct_of(a = type_matrix(type = type_vec(type_double()))),
      paste0(element, "`type_vec(type_double())` [matrix_element]")
    )
    expect_problem(
      struct_of(a = type_array(type = P)),
      paste0(element, "`P` [matrix_element]")
    )
    expect_problem(
      struct_of(a = type_sparse_matrix(type = type_character())),
      paste0(
        "field `a`: the elements of a sparse matrix must be of type_double() or ",
        "type_logical(), not `type_character()` [sparse_element]"
      )
    )
    expect_problem(
      struct_of(a = optional(optional(P))),
      paste0(
        "field `a`: optional() must not hold optional(), since `NULL` would have ",
        "two meanings; write optional() once [option_option]"
      )
    )
    # The default of an option, `NULL` as a default, and a default of a column.
    expect_problem(
      struct_of(a = field(optional(P), default = P(x = 1, n = 1L))),
      paste0(
        "the default of `a` must be `NULL`, because its type is `optional(P)`; ",
        "leave `default` out, or write the type as `P` to keep the default"
      )
    )
    null <- paste0(
      "the default of `a` must be a value of its type, not `NULL`; ",
      "leave `default` out"
    )
    expect_problem(
      struct_of(a = field(P, default = NULL)),
      paste0(null, ", or write the type as `optional(P)` [default_null]")
    )
    expect_problem(
      struct_of(a = field(type_double(na = TRUE), default = NULL)),
      paste0(null, ", or write `NA` [default_null]")
    )
    expect_problem(
      struct_of(a = field(type_double(), default = NULL)),
      paste0(null, " [default_null]")
    )
    expect_problem(
      new_struct("C", extends = P, defaults = list(n = NULL)),
      paste0(
        "the default of the inherited field `n` must be a value of its type, ",
        "not `NULL`: a child changes a default and does not remove it"
      )
    )
    expect_problem(
      new_table_type(
        "T",
        columns = list(a = field(type_double(), default = 1))
      ),
      paste0(
        "column `a` must have no default; leave `default` out, and give the column ",
        "when the table is built"
      )
    )
    expect_problem(
      new_function("f", function(x = arg(type_integer(), NULL)) x),
      paste0(
        "parameter `x` must have a `description` that says how the function sets it, ",
        "because its default is `NULL`; write `arg(type, NULL, description = \"...\")`"
      )
    )
  })
})
