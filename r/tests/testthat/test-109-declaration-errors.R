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
    # An infinity bounds its own side alone, where an inclusive one is none.
    for (bad in list(
      quote(type_double(min = Inf)),
      quote(type_double(max = -Inf)),
      quote(type_double(exclusive_min = Inf)),
      quote(type_double(exclusive_max = -Inf))
    )) {
      expect_error(eval(bad), class = "r8_error_number_invalid")
    }
    expect_error(
      type_double(exclusive_max = NaN),
      class = "r8_error_number_invalid"
    )
    expect_identical(type_double(min = -Inf, max = Inf), type_double())
    expect_identical(
      format(type_double(exclusive_min = -Inf, exclusive_max = Inf)),
      "<r8 field type> double (-Inf, Inf)"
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
      struct_of(a = field(type_double(allow_missing = TRUE), default = NULL)),
      paste0(null, ", or write `NA` [default_null]")
    )
    expect_problem(
      struct_of(a = field(type_double(), default = NULL)),
      paste0(
        null,
        ", or write the type as `optional(type_double())` [default_null]"
      )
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
        "the default of `x` must be a value of its type, not `NULL`; ",
        "leave `default` out, or write the type as `optional(type_integer())` [default_null]"
      )
    )
  })
})

test_that("a name, a version, and a field state what each must be", {
  declare_in("nameerrors", {
    P <- new_struct(
      "P",
      fields = list(x = type_double(), n = field(type_integer(), default = 1L))
    )
    struct_of <- function(...) new_struct("S", fields = list(...))
    enum_of <- function(...) new_enum("En", variants = list(...))
    # A name states what it names.
    expect_problem(
      struct_of("a b" = type_double()),
      paste0(
        "the field name `a b` must be a letter followed by letters, digits, ",
        "or underscores"
      )
    )
    expect_problem(
      struct_of("if" = type_double()),
      "the field name `if` must not be a reserved word of R or Rust"
    )
    expect_problem(
      enum_of("a b" = variant()),
      "the variant name `a b` must be a letter followed by"
    )
    expect_problem(
      new_table_type("T", columns = list("$a" = type_double())),
      paste0(
        "the name of a column must not be empty, begin with `$`, or hold a ",
        "control character, as `$a` does"
      )
    )
    expect_problem(
      new_struct("class", fields = list(a = type_double())),
      paste0(
        "the type name `class` must not be a reserved word of Rust, Python, or ",
        "JavaScript, since the type's name is a class name there"
      )
    )
    expect_problem(
      enum_of(from = variant()),
      paste0(
        "the variant name `from` must be another name, because `En@from()` is ",
        "the enum's own function, which makes a value of the enum from another value"
      )
    )
    expect_problem(
      struct_of(a = type_double(), a = type_double()),
      "`fields` of `S` must name each element once; `a` is given twice."
    )
    # The fields of a parent.
    expect_problem(
      new_struct("C", extends = P, fields = list(x = type_double())),
      paste0(
        "`fields` must leave out `x`, which `nameerrors::P` gives; change its ",
        "default with `defaults = list(x = ...)`"
      )
    )
    expect_problem(
      new_struct("C", extends = P, defaults = list(q = 1)),
      "`defaults` must name fields of `nameerrors::P`, `x` or `n`, not `q`"
    )
    # The attributes of a field.
    expect_problem(
      struct_of(a = field(type_double(), unit = "")),
      paste0(
        "the unit of field `a` must not be empty or begin or end with a space; ",
        "leave `unit` out for a field without a unit"
      )
    )
    expect_problem(
      struct_of(a = field(type_double(), extensions = list(foo = 1))),
      paste0(
        "field `a`: the name of extension `foo` must have the form `namespace:name`, ",
        "such as `lab:foo`"
      )
    )
    # The name of a tag.
    K <- new_struct("K", fields = list(k = type_double()))
    expect_problem(
      new_enum("En", tag = "k", variants = list(A = variant(of = K))),
      paste0(
        "variant `A`: the struct `nameerrors::K` must not have a field named `k`, ",
        "because a JSON document of the enum gives the variant's name under `k`; ",
        "rename the field, or give another name in `tag =`"
      )
    )
    expect_problem(
      enum_of(A = variant(fields = list(type = type_double()))),
      paste0(
        "field `type` of variant `A` must have another name, because a JSON ",
        "document of the enum gives the variant's name under `type`; rename the ",
        "field, or give another name in `tag =`"
      )
    )
  })
})

test_that("the variants of an enum state what each takes", {
  declare_in("varianterrors", {
    P <- new_struct("P", fields = list(x = type_double()))
    enum_of <- function(...) new_enum("En", variants = list(...))
    expect_problem(
      enum_of(),
      paste0(
        "`variants` must hold at least one variant, by its name, as in ",
        "`list(Name = variant(...))`."
      )
    )
    expect_problem(
      variant(of = P, fields = list(a = type_double())),
      paste0(
        "`fields` must be left out where `of` is given: the variant has the ",
        "fields of the struct."
      )
    )
    expect_problem(
      variant(of = P, rules = list(rule(x > 0))),
      paste0(
        "`rules` must be left out where `of` is given: the variant has the ",
        "rules of the struct."
      )
    )
    expect_problem(
      variant(rules = list(rule(x > 0))),
      paste0(
        "`rules` must be left out of a variant without fields; give the fields ",
        "that the rules read."
      )
    )
    expect_problem(
      enum_of(A = variant(of = P), B = variant(of = P)),
      paste0(
        "variant `B`: two variants must not have the same `of`, `varianterrors::P`: ",
        "a value would not name its variant"
      )
    )
  })
})

test_that("a rule states what it must hold, and what to write", {
  declare_in("ruleerrors", {
    a <- 1
    na <- " does, since the result is always missing; "
    missing_as <- function(x) paste0("A rule must not compare with NA, as `", x)
    expect_problem(
      rule(a == NA),
      paste0(missing_as("a == NA`"), na, "write `is.na(a)`.")
    )
    expect_problem(
      rule(NA != a + 1),
      paste0(missing_as("NA != a + 1`"), na, "write `!is.na(a + 1)`.")
    )
    expect_problem(
      rule(a < NA),
      paste0(missing_as("a < NA`"), na, "is.na() tests a missing value.")
    )
    expect_problem(
      rule(a == NaN),
      "A rule must not compare with NaN, as `a == NaN` does; write `is.nan(a)`."
    )
    expect_problem(
      rule(a %in% c(1, b)),
      paste0(
        "c() in a rule must hold constants, as in `a %in% c(1, 2)`; write ",
        "`a %in% val(x)` for a vector `x` of R."
      )
    )
    expect_problem(
      rule(a[1] > 0),
      paste0(
        "A rule must read a whole field, not `a[1]`; test each element with ",
        "`all()` or `any()`, and read a field of a field with `$`."
      )
    )
    expect_problem(
      rule(all(a)),
      paste0(
        "`all()` in a rule must have a vector and a condition on each of its ",
        "elements, `.x`, as in `all(a, .x > 0)`, or `all(a, .x)` where `a` is logical."
      )
    )
    expect_problem(
      rule(length(a, x = 2) > 0),
      paste0(
        "`x` must be left out of `length()`, which has no such argument in a ",
        "rule."
      )
    )
    expect_problem(
      rule(mean(a, trim = 0.1) > 0),
      paste0(
        "`trim` must be left out of `mean()`, which takes `na.rm` alone in a ",
        "rule."
      )
    )
    expect_problem(
      rule(length(a, na.rm = TRUE) > 0),
      "`na.rm` must be left out of `length()`."
    )
    expect_problem(
      rule((function(x) x)(a)),
      "A rule must call a function by its name, not as in `(function(x) x)(a)`."
    )
    expect_problem(
      rule("a > 0"),
      paste0(
        "The first argument of rule() must be an expression, not a string; write ",
        "it without quotes, and name the others, as in rule("
      )
    )
    expect_problem(
      rule(a > val(mean)),
      paste0(
        "`val(mean)` must be a constant: one logical, number, string, date, or ",
        "date-time that is not NA, or a vector of them on the right side of %in%."
      )
    )
    # The rules of one declaration, and those of a parent.
    struct_of <- function(...) {
      new_struct("S", fields = list(a = type_double()), rules = list(...))
    }
    expect_problem(
      struct_of(rule(a > 0, id = "R"), rule(a < 9, id = "R")),
      paste0(
        "rule 2: each rule must have an ID of its own; `R` is the ID of an ",
        "earlier rule"
      )
    )
    expect_problem(
      struct_of(rule(a > 0), rule(a > 0)),
      "rule 2: each rule must be given once; the rule repeats an earlier one"
    )
    P <- new_struct(
      "P",
      fields = list(x = type_double()),
      rules = list(rule(x > 0, id = "POS"))
    )
    expect_problem(
      new_struct("C", extends = P, rules = list(rule(x > 1, id = "POS"))),
      paste0(
        "rule 1: the rule ID `POS` must be another one, because `ruleerrors::P`, ",
        "which this type extends, has a rule of that ID, and its rules hold here too"
      )
    )
  })
})

test_that("a struct type without a name is suggested as `of`, in a call that runs", {
  declare_in("ofsuggestion", {
    P <- new_struct("P", fields = list(x = type_double()))
    for (wrong in expression(type_table(P), type_matrix(P), variant(P))) {
      e <- expect_error(
        eval(wrong),
        class = "r8_error_call_arguments_unmatched"
      )
      expect_match(conditionMessage(e), "write `of = P`:", fixed = TRUE)
      right <- as.call(list(wrong[[1L]], of = wrong[[2L]]))
      expect_no_error(eval(right))
    }
    # Another value, and a call, take the next free parameter.
    expect_error(type_table(1), "write `columns = 1`:", fixed = TRUE)
    expect_error(type_table(stop("run")), "write `columns = ", fixed = TRUE)
  })
})
