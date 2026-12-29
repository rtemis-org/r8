# test-129-standard.R
# ::R8::
# 2026- EDG rtemis.org

# The standard traits: the text of a value (Display, Debug, and Print),
# order (PartialOrd), dimensions (Shape), and conversion (From).

money <- function() {
  declare_in(
    "demo",
    new_struct("MoneyS", fields = list(cents = type_integer()))
  )
}

test_that("Display and Debug give text, with defaults for every value", {
  Money <- money()
  m <- Money(cents = 150L)
  expect_identical(format(m)[1L], "<demo::MoneyS>")
  expect_output(print(m), "cents: 150")
  declare_in(
    "demo",
    impl(
      Display,
      target = Money,
      methods = list(format = function(x, ...) sprintf("$%.2f", x$cents / 100))
    )
  )
  expect_identical(format(m), "$1.50")
  expect_output(print(m), "\\$1.50")
  expect_output(str(m), "cents")
})

test_that("PartialOrd orders values; without it, ordering is an error", {
  Money <- money()
  a <- Money(cents = 100L)
  b <- Money(cents = 200L)
  expect_error(a < b, class = "r8_error_method_missing")
  declare_in(
    "demo",
    impl(
      PartialOrd,
      target = Money,
      methods = list(partial_cmp = function(x, y) sign(x$cents - y$cents))
    )
  )
  expect_true(a < b)
  expect_true(b >= a)
  expect_false(a > b)
  expect_identical(r8partial_cmp(a, b), -1)
})

test_that("PartialOrd's result is -1L, 0L, 1L, or NA, and NA orders nothing", {
  declare_in("po2", {
    Score <- new_struct(
      "Score",
      fields = list(v = type_double(allow_missing = TRUE))
    )
    impl(
      PartialOrd,
      target = Score,
      methods = list(partial_cmp = function(x, y) {
        if (is.nan(x$v) || is.nan(y$v)) {
          NA_integer_
        } else {
          as.integer(sign(x$v - y$v))
        }
      })
    )
    a <- Score(v = 1)
    n <- Score(v = NaN)
    expect_true(a < Score(v = 2))
    expect_false(a < n)
    expect_false(a >= n)
    expect_false(n == a)
    Bad <- new_struct("Bad", fields = list(v = type_double()))
    impl(
      PartialOrd,
      target = Bad,
      methods = list(partial_cmp = function(x, y) "a")
    )
    expect_error(Bad(v = 1) < Bad(v = 2), class = "r8_error_partial_cmp_result")
    Far <- new_struct("Far", fields = list(v = type_double()))
    impl(
      PartialOrd,
      target = Far,
      methods = list(partial_cmp = function(x, y) x$v - y$v)
    )
    expect_error(Far(v = 1) < Far(v = 5), class = "r8_error_partial_cmp_result")
  })
})

test_that("Shape reports dimensions, which nrow() and ncol() follow", {
  Grid <- declare_in(
    "demo",
    new_struct("Grid", fields = list(r = type_integer(), c = type_integer()))
  )
  declare_in(
    "demo",
    impl(Shape, target = Grid, methods = list(dim = function(x) c(x$r, x$c)))
  )
  g <- Grid(r = 3L, c = 4L)
  expect_identical(dim(g), c(3L, 4L))
  expect_identical(nrow(g), 3L)
  expect_identical(length(g), 2L)
})

test_that("From converts through r8convert(), Type@from(), and r8converter()", {
  Money <- money()
  declare_in(
    "demo",
    impl(
      From(type_vec(type_double())),
      target = Money,
      methods = list(from = function(x) {
        Money(cents = as.integer(round(x * 100)))
      })
    )
  )
  declare_in(
    "demo",
    impl(
      From(type_vec(type_integer())),
      target = Money,
      methods = list(from = function(x) Money(cents = x * 100L))
    )
  )
  declare_in(
    "demo",
    impl(
      From(type_vec(type_character())),
      target = Money,
      methods = list(from = function(x) {
        Money(cents = as.integer(sub("c$", "", x)))
      })
    )
  )
  expect_identical(r8convert(1.5, Money)$cents, 150L)
  expect_identical(r8convert(2L, Money)$cents, 200L)
  expect_identical(Money@from("75c")$cents, 75L)
  as_money <- r8converter(Money)
  expect_identical(as_money(0.1)$cents, 10L)
  m <- Money(cents = 5L)
  expect_identical(r8convert(m, Money), m)
  expect_error(r8convert(TRUE, Money), class = "r8_error_from_impl_missing")
  Count <- declare_in(
    "demo",
    new_struct("Count", fields = list(n = type_integer()))
  )
  expect_error(r8convert(5, Count), class = "r8_error_from_impl_missing")
  expect_error(Money@nothing, class = "r8_error_unknown_item")
  expect_match(r8to_json(Money), "MoneyS")
})

test_that("a method takes the value of From where it is of the impl's type", {
  declare_in("std_raven", {
    impl(
      From(host_class("std_raven_source", package = "std_raven")),
      target = Raven,
      methods = list(from = function(x) if (length(x) > 0L) x[[1L]] else x)
    )
  })
  good <- structure(list(Raven(a = 1L)), class = "std_raven_source")
  bad <- structure(list(), class = "std_raven_source")
  # The first call of the class and the cached call refuse the result alike.
  r8clear_dispatch()
  for (i in 1:2) {
    expect_error(r8to_raven(bad), class = "r8_error_from_impl_result")
  }
  expect_error(r8convert(bad, Raven), class = "r8_error_from_impl_result")
  expect_identical(r8to_raven(good), Raven(a = 1L))
})

test_that("a converter is the generic of the conversions to its target", {
  declare_in("cv1", {
    Range <- new_struct(
      "Range",
      fields = list(lo = type_double(), hi = type_double())
    )
    Target <- new_struct("Target", fields = list(width = type_double()))
    as_target <- r8converter(Target)
    expect_s3_class(as_target, "r8_converter")
    implement(as_target, Range) <- function(x) Target(width = x$hi - x$lo)
    implement(as_target, type_vec(type_character())) <- function(x) {
      Target(width = as.double(nchar(x)))
    }
    expect_identical(as_target(Range(lo = 1, hi = 4))$width, 3)
    expect_identical(r8convert("abcd", Target)$width, 4)
    expect_identical(Target@from("ab")$width, 2)
    expect_output(print(as_target), "<r8 converter cv1::Target>")
    expect_output(
      print(as_target),
      "Methods for: vector of character, cv1::Range"
    )
    expect_identical(
      body(r8method(as_target, type_vec(type_character()))),
      quote({
        Target(width = as.double(nchar(x)))
      })
    )
    expect_error(
      implement(as_target, type_vec(type_integer())) <- function(x, y) NULL,
      class = "r8_error_method_formals"
    )
    expect_error(
      implement(as_target, 1) <- function(x) NULL,
      class = "r8_error_converter_source_invalid"
    )
    implement(as_target, type_vec(type_double())) <- function(x) {
      Range(lo = 0, hi = x)
    }
    expect_error(as_target(1), class = "r8_error_from_impl_result")
  })
})

test_that("a From impl of an ancestor converts a descendant, which it receives unchanged", {
  declare_in("cv2", {
    Range <- new_struct(
      "Range",
      fields = list(lo = type_double(), hi = type_double())
    )
    Window <- new_struct(
      "Window",
      fields = list(label = type_character()),
      extends = Range
    )
    Frame <- new_struct(
      "Frame",
      fields = list(depth = type_double()),
      extends = Window
    )
    Target <- new_struct("Target", fields = list(what = type_character()))
    as_target <- r8converter(Target)
    implement(as_target, Range) <- function(x) Target(what = class(x)[1L])
    f <- Frame(lo = 1, hi = 2, label = "f", depth = 3)
    expect_identical(as_target(f)$what, "cv2::Frame")
    implement(as_target, Window) <- function(x) Target(what = "window impl")
    expect_identical(as_target(f)$what, "window impl")
    expect_identical(as_target(Range(lo = 1, hi = 2))$what, "cv2::Range")
    impl(
      From(type_vec(type_character())),
      target = Range,
      methods = list(from = function(x) Range(lo = 0, hi = 1))
    )
    expect_error(r8convert("a", Window), class = "r8_error_from_impl_missing")
    implement(as_target, Frame) <- function(x) r8next_impl()
    expect_error(as_target(f), class = "r8_error_next_impl_of_from")
    Holder <- new_struct("Holder", fields = list(r = Range))
    expect_error(Holder(r = f), class = "r8_error_value_problems")
  })
})

test_that("r8convert() takes the first conversion that applies: the type, an ancestor, an impl, R8's own", {
  declare_in("cv7", {
    Base <- new_struct("Base", fields = list(a = type_double()))
    Child <- new_struct(
      "Child",
      fields = list(b = type_double()),
      extends = Base
    )
    Tab <- new_table_type("Tab", columns = list(a = type_integer()))
    Wide <- new_table_type("Wide", columns = list(a = type_integer()))
    child <- Child(a = 1, b = 2)
    tab <- Tab(a = 1:2)
    sheet <- structure(list(v = 1:2), class = "cv7_sheet")
    impl(
      Tabular,
      target = host_class("cv7_sheet", package = "cv7"),
      methods = list(columns = function(x) list(a = x[["v"]]))
    )
    # The first call and the call from the cache give the same.
    twice <- function(x, type) {
      r8clear_dispatch()
      first <- r8convert(x, type)
      expect_identical(r8convert(x, type), first)
      first
    }
    expect_identical(twice(child, Child), child)
    expect_identical(twice(child, Base), Base(a = 1))
    expect_identical(twice(tab, Raven), r8to_raven(tab))
    expect_identical(twice(tab, Wide), Wide(a = 1:2))
    expect_identical(twice(sheet, Wide), Wide(a = 1:2))
    expect_identical(twice(data.frame(a = 1:2), Wide), Wide(a = 1:2))
    # An impl precedes R8's conversion to a table type; an ancestor takes none
    # from its child, whose upcast r8convert() gives.
    impl(
      From(Tab),
      target = Wide,
      methods = list(from = function(x) Wide(a = 9L))
    )
    impl(
      From(host_class("cv7_sheet", package = "cv7")),
      target = Wide,
      methods = list(from = function(x) Wide(a = 8L))
    )
    expect_error(
      impl(
        From(Child),
        target = Base,
        methods = list(from = function(x) Base(a = 7))
      ),
      class = "r8_error_from_reserved"
    )
    expect_identical(twice(tab, Wide), Wide(a = 9L))
    expect_identical(twice(sheet, Wide), Wide(a = 8L))
  })
})

test_that("the refusal of an impl's result names the impl's source: a type, a class, or a base kind", {
  declare_in("cv8", {
    Given <- new_struct("Given", fields = list(a = type_double()))
    Target <- new_struct("Target", fields = list(a = type_double()))
    refused <- function(source, x, text) {
      impl(From(source), target = Target, methods = list(from = function(x) 1))
      e <- expect_error(
        r8convert(x, Target),
        class = "r8_error_from_impl_result"
      )
      expect_match(
        conditionMessage(e),
        paste0("The From impl of `cv8::Target` for ", text, " returned"),
        fixed = TRUE
      )
    }
    refused(Given, Given(a = 1), "`cv8::Given`")
    refused(
      host_class("cv8_source"),
      structure(1, class = "cv8_source"),
      "\"cv8_source\""
    )
    refused(type_vec(type_double()), 1, "\"vector of double\"")
  })
})

test_that("a From impl names its source by type object and follows the orphan rule with the source", {
  Target <- declare_in(
    "cv3",
    new_struct("Target", fields = list(n = type_double()))
  )
  expect_error(
    declare_in(
      "cv3",
      impl(
        From("cv3::Rnage"),
        target = Target,
        methods = list(from = function(x) x)
      )
    ),
    class = "r8_error_host_class_qualified"
  )
  Local <- declare_in(
    "cv4",
    new_struct("Local", fields = list(n = type_double()))
  )
  expect_no_error(declare_in(
    "cv4",
    impl(
      From(Local),
      target = Target,
      methods = list(from = function(x) Target(n = x$n))
    )
  ))
  expect_identical(r8convert(Local(n = 2), Target)$n, 2)
  expect_error(
    declare_in(
      "cv5",
      impl(
        From(type_vec(type_character())),
        target = Target,
        methods = list(from = function(x) Target(n = 1))
      )
    ),
    class = "r8_error_declaration_failed"
  )
})

test_that("Enum@from converts, and from and Value are reserved variant names", {
  declare_in("cv6", {
    Kind <- new_enum("Kind", variants = list(A = variant(), B = variant()))
    as_kind <- r8converter(Kind)
    implement(as_kind, type_vec(type_character())) <- function(x) {
      if (x == "a") Kind@A else Kind@B
    }
    expect_identical(R8:::value_variant(Kind@from("a")), "A")
    expect_identical(R8:::value_variant(as_kind("b")), "B")
    for (name in c("from", "Value")) {
      expect_error(
        new_enum("K2", variants = stats::setNames(list(variant()), name)),
        class = "r8_error_declaration_failed"
      )
    }
  })
})

fit_line <- function(ns) {
  declare_in(
    ns,
    new_struct(
      "FitL",
      fields = list(model = type_character(), auc = type_double())
    )
  )
}

test_that("format_line() gives the text of any object on one line", {
  expect_identical(format_line(1:3), "integer[3] 1 2 3")
  expect_identical(
    format_line(c(a = 1, b = 2))[[1L]],
    format_line(c(a = 1, b = 2))
  )
  expect_length(format_line(list(1, "a")), 1L)
  expect_false(grepl("\n", format_line(1:100), fixed = TRUE))
  Fit <- fit_line("fl1")
  expect_identical(
    format_line(Fit(model = "GBM", auc = 0.81)),
    "<fl1::FitL> model = \"GBM\", auc = 0.81"
  )
})

test_that("format_line() gives the print of a declaration that has one line", {
  expect_identical(
    format_line(rule(lo <= hi, id = "ORDER")),
    "<r8 rule ORDER> lo <= hi"
  )
  expect_identical(
    format_line(type_double(min = 0)),
    "<r8 field type> double [0, Inf]"
  )
  # A host class is a field type too, and keeps its own print.
  one_line <- list(
    rule(lo <= hi),
    type_vec(type_integer(min = 1L), min_length = 1L),
    type_factor(levels = c("a\nb", "c"), allow_missing = TRUE),
    type_matrix(),
    host_class("tbl_df", package = "tibble"),
    calc(mean(x)),
    each(starts_with = "a")
  )
  for (x in one_line) {
    expect_identical(format_line(x), format(x))
  }
})

test_that("format_line() of a type, a function, and a trait is its header and its contents", {
  t <- declare_in("clinic", {
    Patient <- new_struct(
      "Patient",
      fields = list(
        mrn = type_character(),
        weight = field(type_double(min = 0), default = 1, unit = "kg")
      )
    )
    Adult <- new_struct("Adult", extends = Patient)
    Visits <- new_table_type("Visits", columns = list(age = type_integer()))
    Open <- new_table_type(
      "Open",
      columns = list(age = type_integer(), sex = type_character()),
      open = TRUE
    )
    Kernel <- new_enum(
      "Kernel",
      variants = list(
        Linear = variant(),
        Rbf = variant(fields = list(gamma = type_double(min = 0))),
        Held = variant(of = Patient)
      )
    )
    bmi <- new_function(
      "bmi",
      function(weight = arg(type_double()), height = arg(type_double())) {
        weight / height^2
      },
      return_type = type_double()
    )
    describe <- generic("describe", params(x))
    Area <- new_trait(
      "Area",
      methods = list(
        area = trait_method(params(x), return_type = type_double()),
        resize = trait_method(params(x, by = arg(type_double())))
      )
    )
    environment()
  })
  lines <- list(
    "<r8 struct clinic::Patient v1> mrn: character, weight: double [0, Inf]" = t$Patient,
    "<r8 table type clinic::Visits v1> age: integer" = t$Visits,
    "<r8 table type clinic::Open v1> age: integer, sex: character, and other columns" = t$Open,
    "<r8 variant clinic::Kernel@Rbf> gamma: double [0, Inf]" = t$Kernel@Rbf,
    "<r8 function clinic::bmi v1> (weight: double, height: double) -> double" = t$bmi,
    "<r8 generic clinic::describe> (x)" = t$describe,
    "<r8 trait clinic::Area> area(x) -> double, resize(x, by: double)" = t$Area,
    "<r8 generic clinic::Area@area> (x) -> double" = t$Area@area
  )
  op <- options(width = 80L)
  on.exit(options(op))
  for (line in names(lines)) {
    expect_identical(format_line(lines[[line]]), line)
  }
  # The header is that of the print.
  for (x in lines) {
    header <- format(x)[[1L]]
    expect_identical(substr(format_line(x), 1L, nchar(header)), header)
  }
  # A line past the width leaves out whole members and counts them.
  expect_identical(
    format_line(t$Kernel),
    "<r8 enum clinic::Kernel v1> Linear, Rbf(gamma: double [0, Inf]), and 1 more"
  )
  options(width = 100L)
  expect_identical(
    format_line(t$Kernel),
    paste0(
      "<r8 enum clinic::Kernel v1> Linear, Rbf(gamma: double [0, Inf]), ",
      "Held(clinic::Patient)"
    )
  )
  options(width = 40L)
  expect_identical(
    format_line(t$bmi),
    "<r8 function clinic::bmi v1> (2 parameters) -> double"
  )
  expect_identical(
    format_line(t$Patient),
    "<r8 struct clinic::Patient v1> 2 fields"
  )
})

test_that("format_line() writes the whole line of a declaration in a narrow console", {
  long <- rule(first_long_name + second_long_name <= third_long_name)
  text <- format(long)
  op <- options(width = 20L)
  on.exit(options(op))
  expect_gt(nchar(text), 20L)
  expect_identical(format_line(long), text)
})

test_that("format_line() gives one line for a declaration of several lines or that does not read", {
  several <- list(
    rule(lo <= hi, description = "lo is at most hi."),
    type_table(columns = list(x = type_double()))
  )
  broken <- list(
    structure(list(), class = "r8_rule"),
    structure(1, class = "r8_calc"),
    structure(list(kind = "none"), class = "r8_field_type")
  )
  expect_identical(
    vapply(several, format_line, ""),
    c("<r8 rule> lo <= hi", "<r8 field type> table x: double")
  )
  for (x in c(several, broken)) {
    text <- format_line(x)
    expect_length(text, 1L)
    expect_false(grepl("\n", text, fixed = TRUE))
  }
})

test_that("an impl of format_line gives the one-line text of its type's values", {
  Fit <- fit_line("fl2")
  Run <- declare_in(
    "fl2",
    new_struct("Run", fields = list(fit = Fit, fits = type_vec(Fit)))
  )
  declare_in("fl2", {
    implement(format, Fit) <- function(x, ...) paste("Fit of", x$model)
    implement(format_line, Fit) <- function(x, ...) {
      sprintf("%s (AUC %.2f)", x$model, x$auc)
    }
  })
  f <- Fit(model = "GBM", auc = 0.81)
  expect_identical(format_line(f), "GBM (AUC 0.81)")
  expect_identical(format(f), "Fit of GBM")
  r <- Run(fit = f, fits = list(f, Fit(model = "GLM", auc = 0.7)))
  expect_match(format_line(r), "GBM (AUC 0.81)", fixed = TRUE)
  text <- paste(format(r), collapse = "\n")
  expect_match(text, "GLM (AUC 0.70)", fixed = TRUE)
})

test_that("an impl of format_line returns one string without a line break", {
  Fit <- fit_line("fl3")
  declare_in("fl3", {
    implement(format, Fit) <- function(x, ...) x$model
    implement(format_line, Fit) <- function(x, ...) c(x$model, "x")
  })
  f <- Fit(model = "GBM", auc = 0.81)
  expect_error(
    format_line(f),
    "The impl of `format_line` for `fl3::FitL` gives no text on one line.",
    fixed = TRUE,
    class = "r8_error_format_line_result"
  )
  declare_in("fl3", {
    implement(format_line, Fit) <- function(x, ...) paste0(x$model, "\nx")
  })
  expect_error(format_line(f), class = "r8_error_format_line_result")
  declare_in("fl3", {
    implement(format_line, Fit) <- function(x, ...) NA_character_
  })
  expect_error(format_line(f), class = "r8_error_format_line_result")
  # `NULL` takes the core's line only from a compiled impl.
  declare_in("fl3", {
    implement(format_line, Fit) <- function(x, ...) NULL
  })
  expect_error(format_line(f), class = "r8_error_format_line_result")
})

test_that("implement() declares format_line after format, and keeps each method", {
  Fit <- fit_line("fl4")
  expect_error(
    declare_in("fl4", {
      implement(format_line, Fit) <- function(x, ...) "one line"
    }),
    class = "r8_error_impl_method_missing"
  )
  declare_in("fl4", {
    implement(format, Fit) <- function(x, ...) "lines"
    implement(format_line, Fit) <- function(x, ...) "one line"
    implement(format, Fit) <- function(x, ...) "other lines"
  })
  f <- Fit(model = "GBM", auc = 0.81)
  expect_identical(format(f), "other lines")
  expect_identical(format_line(f), "one line")
})

test_that("a value of another declaration takes the core's one-line text", {
  Fit <- fit_line("fl5")
  declare_in("fl5", {
    implement(format, Fit) <- function(x, ...) x$model
    implement(format_line, Fit) <- function(x, ...) "the impl"
  })
  f <- Fit(model = "GBM", auc = 0.81)
  declare_in(
    "fl5",
    new_struct(
      "FitL",
      fields = list(
        model = type_character(),
        auc = type_double(),
        n = type_integer(allow_missing = TRUE)
      )
    )
  )
  expect_match(format_line(f), "<fl5::FitL>", fixed = TRUE)
})
