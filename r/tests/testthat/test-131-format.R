# test-131-format.R
# ::R8::
# 2026- EDG rtemis.org

# How types, fields, rules, and the other objects of a declaration print.

lines <- function(x) {
  out <- utils::capture.output(shown <- withVisible(print(x)))
  # print() writes the lines of format(), and returns the object invisibly.
  expect_identical(out, format(x))
  expect_false(shown$visible)
  expect_identical(shown$value, x)
  out
}

format_types <- function(ns) {
  declare_in(ns, {
    Interval <- new_struct(
      "Interval",
      fields = list(lo = type_double(), hi = type_double()),
      rules = list(rule(
        lo <= hi,
        description = "lo is at most hi.",
        id = "ORDER"
      ))
    )
    Window <- new_struct(
      "Window",
      fields = list(label = type_character()),
      extends = Interval
    )
    Resampler <- new_enum(
      "Resampler",
      description = "How cases are split.",
      variants = list(
        KFold = variant(
          fields = list(
            n = field(type_integer(min = 2L), default = 10L),
            seed = field(
              type_integer(min = 0L, allow_missing = TRUE),
              default = NA
            )
          ),
          rules = list(rule(n < 100L))
        ),
        Custom = variant(of = Interval),
        Loocv = variant()
      )
    )
    Loss <- new_enum(
      "Loss",
      variants = list(Squared = variant(), Absolute = variant())
    )
    Fit <- new_trait("Fit", methods = list(fit = trait_method(params(x))))
    environment()
  })
}

test_that("a field type prints its notation", {
  t <- format_types("fmt1")
  expect_identical(
    lines(type_integer(min = 1L)),
    "<r8 field type> integer [1, Inf)"
  )
  expect_identical(
    lines(type_vec(type_double(min = 0, max = 1))),
    "<r8 field type> vector of double [0, 1]"
  )
  expect_identical(
    lines(optional(t$Interval)),
    "<r8 field type> optional fmt1::Interval"
  )
  expect_identical(
    lines(type_subtype(t$Interval)),
    "<r8 field type> subtype of fmt1::Interval"
  )
  expect_identical(
    lines(type_dyn(t$Fit)),
    "<r8 field type> implementor of fmt1::Fit"
  )
  expect_identical(lines(host_class("lm")), "<r8 host class \"lm\", S3>")
})

test_that("a field and a column print their type, default, and facts", {
  t <- format_types("fmt2")
  expect_identical(
    lines(field(
      type_integer(min = 1L),
      default = 10L,
      description = "Number of folds."
    )),
    c("<r8 field> integer [1, Inf) = 10L", "  Number of folds.")
  )
  expect_identical(
    lines(field(
      type_double(allow_missing = TRUE),
      compute = calc(a / 2),
      unit = "g",
      sensitive = TRUE
    )),
    c(
      "<r8 field> double or NA",
      "  unit: g",
      "  sensitive",
      "  computed: a / 2"
    )
  )
  expect_identical(
    lines(field(type_double(allow_missing = TRUE), context = TRUE)),
    c("<r8 field> double or NA", "  filled from the context")
  )
  expect_identical(
    lines(field(t$Resampler, default = t$Resampler@KFold())),
    "<r8 field> fmt2::Resampler = fmt2::Resampler@KFold(...)"
  )
  expect_identical(
    lines(field(t$Loss, default = t$Loss@Squared)),
    "<r8 field> fmt2::Loss = fmt2::Loss@Squared"
  )
  expect_identical(
    lines(column(type_character(), unique = TRUE, required = FALSE)),
    c("<r8 column> character", "  unique", "  may be absent")
  )
  expect_identical(
    lines(field(type_semi_structured(), default = list(1, 2))),
    "<r8 field> semi-structured = list(1, 2)"
  )
  long <- lines(field(type_character(), default = strrep("x", 90)))
  expect_match(long, "x\\.\\.\\.$")
  expect_lte(nchar(long), 100L)
})

test_that("a rule and a variant print in the notation of rules", {
  t <- format_types("fmt3")
  expect_identical(
    lines(rule(lo <= hi, description = "lo is at most hi.", id = "ORDER")),
    c("<r8 rule ORDER> lo <= hi", "  lo is at most hi.")
  )
  expect_identical(
    lines(rule(n > 0, when = is_variant(kind, "A"))),
    "<r8 rule> n > 0, when is_variant(kind, \"A\")"
  )
  expect_identical(lines(variant()), "<r8 variant> unit")
  expect_identical(
    lines(variant(of = t$Interval)),
    "<r8 variant> of fmt3::Interval"
  )
  expect_identical(
    lines(variant(
      fields = list(
        a = t$Interval,
        b = field(type_integer(), default = 3L),
        c = type_double(allow_missing = TRUE)
      ),
      rules = list(rule(b > 1L)),
      description = "A variant."
    )),
    c(
      "<r8 variant>",
      "  A variant.",
      "  a: fmt3::Interval",
      "  b: integer = 3L",
      "  c: double or NA",
      "  rule: b > 1L"
    )
  )
})

test_that("parameters and methods print their types, defaults, and results", {
  t <- format_types("fmt4")
  p <- params(
    x,
    n = arg(type_integer(min = 1L), 3L),
    k = length(x),
    z = arg(t$Interval),
    "..."
  )
  body <- c(
    "  x",
    "  n: integer [1, Inf) = 3L",
    "  k = length(x)",
    "  z: fmt4::Interval",
    "  ..."
  )
  expect_identical(lines(p), c("<r8 params>", body))
  expect_identical(
    lines(trait_method(
      p,
      description = "Draws.",
      return_type = type_double(),
      default_impl = function(x, n, k, z, ...) 1
    )),
    c(
      "<r8 trait method>",
      "  Draws.",
      body,
      "  -> double",
      "  with a default implementation"
    )
  )
  expect_identical(
    lines(trait_method(params(x, value), return_type = "Self")),
    c("<r8 trait method>", "  x", "  value", "  -> Self")
  )
  expect_identical(
    lines(impl_method(function(x, n) 1, return_type = t$Interval)),
    c("<r8 impl method> function(x, n)", "  -> fmt4::Interval")
  )
})

test_that("a type object prints its fields, defaults, and rules", {
  t <- format_types("fmt5")
  expect_identical(
    lines(t$Window),
    c(
      "<r8 struct fmt5::Window v1 extends fmt5::Interval>",
      "  lo: double",
      "  hi: double",
      "  label: character",
      "  rule ORDER: lo <= hi",
      "    lo is at most hi."
    )
  )
  expect_identical(
    lines(t$Resampler),
    c(
      "<r8 enum fmt5::Resampler v1>",
      "  How cases are split.",
      "  KFold",
      "    n: integer [2, Inf) = 10L",
      "    seed: integer [0, Inf) or NA = NA",
      "    rule: n < 100L",
      "  Custom: fmt5::Interval",
      "  Loocv"
    )
  )
  Every <- declare_in(
    "fmt5",
    new_struct(
      "Every",
      fields = list(
        a = field(type_vec(type_double()), default = c(0.1, 0.2)),
        b = field(type_date(), default = as.Date("2026-01-02")),
        c = field(t$Resampler, default = t$Resampler@Loocv),
        d = field(t$Resampler, default = t$Resampler@KFold(n = 3L)),
        e = field(t$Loss, default = t$Loss@Absolute),
        f = field(t$Interval, default = t$Interval(lo = 0, hi = 1)),
        g = field(type_btree_map(type_integer()), default = c(k = 1L)),
        h = field(type_double(), default = -Inf),
        i = field(type_logical(allow_missing = TRUE), default = TRUE)
      )
    )
  )
  expect_identical(
    sub("^.*? = ", "", lines(Every)[-1L], perl = TRUE),
    c(
      "c(0.1, 0.2)",
      "as.Date(\"2026-01-02\")",
      "fmt5::Resampler@Loocv",
      "fmt5::Resampler@KFold(...)",
      "fmt5::Loss@Absolute",
      "fmt5::Interval(...)",
      "c(k = 1L)",
      "-Inf",
      "TRUE"
    )
  )
})

test_that("a printed default is R code that reads back to the stored value", {
  utc <- as.POSIXct("2026-01-02 03:04:05.5", tz = "UTC")
  names <- list(c("a", "b c"), NULL)
  double <- type_double(allow_missing = TRUE)
  fields <- list(
    raw = list(type_raw(), as.raw(c(1, 255)), "as.raw(c(0x01, 0xff))"),
    raw_one = list(type_raw(), as.raw(1), "as.raw(0x01)"),
    raw_none = list(type_raw(), raw(), "raw(0)"),
    raws = list(type_vec(type_raw()), list(as.raw(1)), "list(as.raw(0x01))"),
    map = list(
      type_btree_map(type_integer()),
      c(high = 9L, low = 1L),
      "c(high = 9L, low = 1L)"
    ),
    map_names = list(
      type_btree_map(double),
      c(`a b` = NA, `if` = 1.5),
      "c(`a b` = NA, `if` = 1.5)"
    ),
    map_missing = list(
      type_btree_map(double),
      c(a = NA_real_),
      "c(a = NA_real_)"
    ),
    map_none = list(
      type_btree_map(type_double()),
      stats::setNames(numeric(), character()),
      "structure(numeric(0), names = character(0))"
    ),
    map_dates = list(
      type_btree_map(type_date()),
      as.Date(c(a = "2026-01-02")),
      "as.Date(c(a = \"2026-01-02\"))"
    ),
    map_times = list(
      type_btree_map(type_posixct(zone = "UTC")),
      stats::setNames(utc, "a"),
      "as.POSIXct(c(a = \"2026-01-02 03:04:05.5\"), tz = \"UTC\")"
    ),
    map_vectors = list(
      type_btree_map(type_vec(type_double())),
      list(a = c(1, 2), b = numeric()),
      "list(a = c(1, 2), b = numeric(0))"
    ),
    index = list(
      type_index_map(type_double()),
      list(b = 1, a = 2),
      "list(b = 1, a = 2)"
    ),
    index_none = list(
      type_index_map(type_double()),
      stats::setNames(list(), character()),
      "structure(list(), names = character(0))"
    ),
    matrix = list(
      type_matrix(type = type_double()),
      matrix(c(1, 2, 3, 4), nrow = 2),
      "matrix(c(1, 2, 3, 4), nrow = 2)"
    ),
    matrix_names = list(
      type_matrix(type = type_integer()),
      matrix(1:2, nrow = 2, dimnames = names),
      "matrix(c(1L, 2L), nrow = 2, dimnames = list(c(\"a\", \"b c\"), NULL))"
    ),
    matrix_none = list(
      type_matrix(type = type_double()),
      matrix(numeric(), nrow = 0, ncol = 3),
      "matrix(numeric(0), nrow = 0, ncol = 3)"
    ),
    array = list(
      type_array(type = type_logical()),
      array(TRUE, dim = c(1, 1, 1)),
      "array(TRUE, dim = c(1, 1, 1))"
    ),
    array_none = list(
      type_array(type = type_double()),
      array(numeric(), dim = c(0, 2, 2)),
      "array(numeric(0), dim = c(0, 2, 2))"
    ),
    semi = list(
      type_semi_structured(),
      list(site = "A", tags = list("x", TRUE, NULL, 1L)),
      "list(site = \"A\", tags = list(\"x\", TRUE, NULL, 1L))"
    )
  )
  objects <- lapply(fields, function(f) field(f[[1L]], default = f[[2L]]))
  Kinds <- declare_in("fmt_kinds", new_struct("Kinds", fields = objects))
  x <- Kinds()
  printed <- lines(Kinds)[-1L]
  for (n in names(fields)) {
    text <- fields[[n]][[3L]]
    expect_identical(eval(str2lang(text), baseenv()), x[[n]], info = n)
    shown <- if (nchar(text) > 60L) {
      paste0(substr(text, 1L, 57L), "...")
    } else {
      text
    }
    of_type <- grep(paste0("^  ", n, ": "), printed, value = TRUE)
    of_field <- lines(objects[[n]])
    expect_identical(sub("^.*? = ", "", of_type, perl = TRUE), shown, info = n)
    expect_identical(sub("^.*? = ", "", of_field, perl = TRUE), shown, info = n)
  }
})

test_that("a printed map of values of a named type names the type of each", {
  t <- format_types("fmt6")
  p <- t$Interval(lo = 0, hi = 1)
  expect_identical(
    lines(field(type_btree_map(t$Interval), default = list(a = p, b = p))),
    paste(
      "<r8 field> map of fmt6::Interval =",
      "list(a = fmt6::Interval(...), b = fmt6::Interval(...))"
    )
  )
})

test_that("a rule prints in the notation of rules of every host", {
  # Binary operators spaced, a double in its shortest exact form, an integer
  # literal as R reads it back, and a name that R does not read bare in
  # backticks: `Sepal.Length` bare, `Age (years)` in backticks.
  expect_identical(
    lines(rule(a / 2 > 1e5)),
    "<r8 rule> a / 2 > 100000"
  )
  expect_identical(lines(rule(n >= 100L)), "<r8 rule> n >= 100L")
  expect_identical(lines(rule(n >= 100)), "<r8 rule> n >= 100")
  expect_identical(
    lines(rule(`Sepal.Length` > 5 && `Age (years)` >= 18)),
    "<r8 rule> Sepal.Length > 5 && `Age (years)` >= 18"
  )
  expect_identical(lines(rule(`if` == 1)), "<r8 rule> `if` == 1")
  expect_identical(lines(calc(`a b` * 2)), "<r8 calc> `a b` * 2")
  # The text reads back to the same rule.
  r <- rule(`a.b` / 2 > 1e5 && k %in% c("x", "y"))
  again <- eval(parse(
    text = paste0("rule(", r8_rule_text(unclass(r)[["invariant"]]), ")")
  ))
  expect_identical(unclass(again)[["invariant"]], unclass(r)[["invariant"]])
})

test_that("a default prints in one R form in a field and in its type", {
  S <- declare_in("fmt_exact", {
    new_struct(
      "S",
      fields = list(
        d = field(type_date(), default = as.Date("2026-01-01")),
        p = field(
          type_posixct(zone = "UTC"),
          default = as.POSIXct("2026-01-01 10:00:00", tz = "UTC")
        ),
        v = field(type_vec(type_double()), default = c(1, 0.1 + 0.2))
      )
    )
  })
  out <- format(S)
  expect_true('  d: date = as.Date("2026-01-01")' %in% out)
  expect_true(
    '  p: date-time in UTC = as.POSIXct("2026-01-01 10:00:00", tz = "UTC")' %in%
      out
  )
  expect_true("  v: vector of double = c(1, 0.3)" %in% out)
  expect_identical(
    format(field(type_date(), default = as.Date("2026-01-01")))[[1L]],
    '<r8 field> date = as.Date("2026-01-01")'
  )
  expect_identical(
    format(field(type_vec(type_double()), default = c(1, 0.1 + 0.2)))[[1L]],
    "<r8 field> vector of double = c(1, 0.3)"
  )
  # A string in R's print form: a control in octal, a combining mark as it
  # is, and a bidirectional control as `\u`, beside which a control is `\u`
  # too, so that R's parser reads the literal back.
  for (case in list(
    c("a\u0001e\u0301", "\"a\\001e\u0301\""),
    c("a\u0001e\u0301\u202e", "\"a\\u0001e\u0301\\u202e\"")
  )) {
    text <- format(field(type_character(), default = case[[1L]]))[[1L]]
    expect_identical(text, paste("<r8 field> character =", case[[2L]]))
    expect_identical(eval(str2lang(case[[2L]])), case[[1L]])
  }
})

test_that("each default with an R form prints as R source that reads back", {
  S <- declare_in("fmt_back", {
    new_struct(
      "S",
      fields = list(
        e_int = field(type_vec(type_integer()), default = integer(0)),
        e_dbl = field(type_vec(type_double()), default = numeric(0)),
        e_chr = field(type_vec(type_character()), default = character(0)),
        e_lgl = field(type_vec(type_logical()), default = logical(0)),
        e_date = field(type_vec(type_date()), default = as.Date(character(0))),
        dates = field(
          type_vec(type_date(allow_missing = TRUE)),
          default = as.Date(c("2024-01-01", NA))
        ),
        times = field(
          type_vec(type_posixct(zone = "UTC")),
          default = as.POSIXct("2024-01-01 10:00:00", tz = "UTC")
        ),
        civil = field(
          type_vec(type_civil_datetime()),
          default = r8as_civil("2024-01-01 10:00:00")
        ),
        fct = field(
          type_factor(c("a", "b"), allow_missing = TRUE),
          default = factor(c("b", NA), levels = c("a", "b"))
        ),
        ord = field(
          type_factor(c("lo", "hi"), ordered = TRUE),
          default = factor("hi", levels = c("lo", "hi"), ordered = TRUE)
        ),
        open = field(
          type_factor_open(),
          default = factor(c("y", "x"), levels = c("x", "y"))
        ),
        ints = field(
          type_vec(type_integer(allow_missing = TRUE)),
          default = c(1L, NA)
        ),
        dbl_na = field(
          type_vec(type_double(allow_missing = TRUE)),
          default = NA_real_
        ),
        pos = field(type_vec(type_position()), default = c(1L, 3L)),
        lists = field(
          type_vec(type_vec(type_double())),
          default = list(c(1, 2), numeric(0))
        )
      )
    )
  })
  out <- format(S)[-1L]
  texts <- sub(".*? = ", "", out, perl = TRUE)
  names(texts) <- sub("^ *([a-z_]+):.*$", "\\1", out)
  expect_identical(
    unname(texts[c(
      "e_int",
      "e_date",
      "dates",
      "fct",
      "ints",
      "dbl_na",
      "lists"
    )]),
    c(
      "integer(0)",
      "as.Date(character(0))",
      "as.Date(c(\"2024-01-01\", NA))",
      "factor(c(\"b\", NA), levels = c(\"a\", \"b\"))",
      "c(1L, NA)",
      "NA_real_",
      "list(c(1, 2), numeric(0))"
    )
  )
  # Each text, read by `str2lang()` and `eval()`, is the stored default.
  value <- S()
  for (name in names(texts)) {
    expect_identical(eval(str2lang(texts[[name]])), value[[name]], label = name)
  }
  # The R default of a field object and of a parameter reads back the same
  # way.
  for (x in list(
    c(a = 0.1, `b c` = NA),
    NA_real_,
    c(1L, NA),
    c("a", NA),
    c(TRUE, NA),
    factor(c("b", NA), levels = c("a", "b")),
    factor("hi", levels = c("lo", "hi"), ordered = TRUE),
    as.Date(character(0)),
    as.POSIXct("2024-01-01 10:00:00", tz = "UTC")
  )) {
    text <- default_text(x)
    expect_identical(eval(str2lang(text)), x, label = text)
  }
  # A double that 15 digits do not give back is rounded to them.
  expect_identical(
    default_text(c(a = 1 / 3, `b c` = NA)),
    "c(a = 0.333333333333333, `b c` = NA)"
  )
})

test_that("a matrix and an array of any element print as their shape", {
  # The field types of a dispatched position, which no field takes.
  expect_identical(format(type_matrix()), "<r8 field type> matrix")
  expect_identical(format(type_array()), "<r8 field type> array")
  expect_output(print(type_matrix()), "<r8 field type> matrix", fixed = TRUE)
})

test_that("a type without columns says whether it takes any", {
  op <- options(r8.namespace = "fmt5")
  on.exit(options(op))
  Open <- new_table_type("Open", open = TRUE)
  Closed <- new_table_type("Closed")
  expect_identical(
    format(Open),
    c("<r8 table type fmt5::Open v1>", "  any columns")
  )
  expect_identical(
    format(Closed),
    c("<r8 table type fmt5::Closed v1>", "  no columns")
  )
  expect_identical(
    format(type_table(open = TRUE)),
    c("<r8 field type> table", "  any columns")
  )
  expect_identical(
    format(type_table()),
    c("<r8 field type> table", "  no columns")
  )
  expect_identical(
    format_line(Closed),
    "<r8 table type fmt5::Closed v1> no columns"
  )
  expect_identical(
    format(Raven),
    c(
      "<r8 table type R8::Raven v1>",
      "  R8's data frame: each column has one type, which R8 checks.",
      "  any columns"
    )
  )
})

test_that("the print of a trait holds the description of each method", {
  op <- options(r8.namespace = "fmt5")
  on.exit(options(op))
  Scored <- new_trait(
    "Scored",
    methods = list(
      score = trait_method(
        params(x),
        return_type = type_double(),
        description = "The score."
      ),
      level_of = trait_method(params(x))
    )
  )
  expect_identical(
    format(Scored),
    c(
      "<r8 trait fmt5::Scored>",
      "  score(x)",
      "    The score.",
      "    x  its class selects the method",
      "    -> double",
      "  level_of(x)",
      "    x  its class selects the method"
    )
  )
})

test_that("a value's map has the name that its type prints", {
  op <- options(r8.namespace = "fmt5")
  on.exit(options(op))
  Maps <- new_struct(
    "Maps",
    fields = list(
      steps = type_index_map(type_integer()),
      rates = type_btree_map(type_double())
    )
  )
  expect_identical(
    format(Maps),
    c(
      "<r8 struct fmt5::Maps v1>",
      "  steps: ordered map of integer",
      "  rates: map of double"
    )
  )
  x <- Maps(steps = list(b = 1L, a = 2L), rates = c(x = 1, y = 2))
  expect_identical(
    format(x),
    c(
      "<fmt5::Maps>",
      "  steps: ordered map[2] b: 1 a: 2",
      "  rates: map[2] x: 1 y: 2"
    )
  )
})

test_that("summary() of a value shows every field, a sensitive one withheld", {
  op <- options(r8.namespace = "fmt5")
  on.exit(options(op))
  Login <- new_struct(
    "Login",
    fields = list(
      user = type_character(),
      token = field(type_character(), sensitive = TRUE)
    )
  )
  x <- Login(user = "ana", token = "s3cret")
  body <- c("<fmt5::Login>", "  user: \"ana\"", "  token: <sensitive>")
  expect_identical(format(summary(x)), body)
  # The type's own text leaves the summary as it is.
  implement(format, Login) <- function(x, ...) paste("login of", x$user)
  expect_identical(format(x), "login of ana")
  expect_identical(format(summary(x)), body)
  # The summary prints as text, in a list too.
  expect_output(
    print(list(summary(x))),
    "<fmt5::Login>\n  user: \"ana\"",
    fixed = TRUE
  )
  # A table keeps R's summary.
  expect_s3_class(summary(Raven(a = c(1, 2))), "table")
})
