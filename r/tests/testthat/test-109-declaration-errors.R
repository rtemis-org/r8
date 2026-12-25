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
