# test-177-missing-values.R
# ::R8::
# 2026- EDG rtemis.org

# The missing value of an atomic type with `allow_missing = TRUE`: R's typed `NA`, which
# R's logical `NA` gives for every atomic type, at one value, in a vector, and
# in a column, on every path that a value enters and leaves by.

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

missing_types <- function(ns) {
  declare_in(ns, {
    Visit <- new_struct(
      "Visit",
      fields = list(
        seen = field(type_logical(allow_missing = TRUE), default = NA),
        n = field(type_integer(allow_missing = TRUE), default = NA),
        dose = field(type_double(allow_missing = TRUE), default = NA),
        site = field(type_character(allow_missing = TRUE), default = NA),
        day = field(type_date(allow_missing = TRUE), default = NA),
        at = field(
          type_posixct(zone = "UTC", allow_missing = TRUE),
          default = NA
        ),
        local = field(type_civil_datetime(allow_missing = TRUE), default = NA)
      )
    )
    Doses <- new_struct(
      "Doses",
      fields = list(
        mg = type_vec(type_double(allow_missing = TRUE)),
        days = type_vec(type_date(allow_missing = TRUE)),
        sites = type_vec(type_character(allow_missing = TRUE))
      )
    )
    Grid <- new_struct(
      "Grid",
      fields = list(
        by_site = type_btree_map(type_double(allow_missing = TRUE)),
        cells = type_matrix(type = type_double(allow_missing = TRUE)),
        strict = optional(type_matrix(type = type_double()))
      )
    )
    Strict <- new_struct(
      "Strict",
      fields = list(dose = type_double(), mg = type_vec(type_double()))
    )
    environment()
  })
}

# The typed missing value of each field of `Visit`.
typed_missing <- list(
  seen = NA,
  n = NA_integer_,
  dose = NA_real_,
  site = NA_character_,
  day = as.Date(NA),
  at = as.POSIXct(NA, tz = "UTC"),
  local = structure(NA_real_, class = "r8_civil_datetime")
)

test_that("an omitted field of the default NA, NULL, NA, and the typed NA are one missing value", {
  t <- missing_types("miss1")
  fields <- names(typed_missing)
  omitted <- t$Visit()
  expect_identical(as.list(omitted), typed_missing)
  given_null <- do.call(
    t$Visit,
    setNames(rep(list(NULL), length(fields)), fields)
  )
  given_na <- do.call(t$Visit, setNames(rep(list(NA), length(fields)), fields))
  given_typed <- do.call(t$Visit, typed_missing)
  for (v in list(given_null, given_na, given_typed)) {
    expect_identical(as.list(v), typed_missing)
    expect_true(r8equal(v, omitted))
    expect_identical(r8hash(v), r8hash(omitted))
  }
  expect_no_message(t$Visit(dose = NA, day = NA))
})

test_that("a field that admits NA is given unless it has a default, compute, or context", {
  t <- declare_in("miss1b", {
    Dose <- new_struct(
      "Dose",
      fields = list(
        mg = type_double(allow_missing = TRUE),
        site = field(type_character(allow_missing = TRUE), default = NA),
        g = field(type_double(allow_missing = TRUE), compute = calc(mg / 1000)),
        seed = field(type_integer(allow_missing = TRUE), context = TRUE),
        weights = optional(type_vec(type_double()))
      )
    )
    Route <- new_enum(
      "Route",
      variants = list(
        Oral = variant(
          fields = list(
            mg = type_double(allow_missing = TRUE),
            day = field(type_date(allow_missing = TRUE), default = NA)
          )
        )
      )
    )
    environment()
  })
  # The omitted field and `NULL`, which is no value of its type, are refused.
  for (given in list(list(), list(mg = NULL))) {
    e <- refuses(do.call(t$Dose, given), "value_problems")
    expect_identical(e$problems$code, "missing_field")
    expect_identical(e$problems$path, "/mg")
    e <- refuses(do.call(t$Route@Oral, given), "value_problems")
    expect_identical(e$problems$code, "missing_field")
  }
  x <- t$Dose(mg = NA)
  expect_identical(
    as.list(x),
    list(
      mg = NA_real_,
      site = NA_character_,
      g = NA_real_,
      seed = NA_integer_,
      weights = NULL
    )
  )
  o <- t$Route@Oral(mg = NA)
  expect_identical(c(o$mg, as.numeric(o$day)), c(NA_real_, NA_real_))
  # The formals show which field a call gives.
  is_empty <- function(f, name) identical(formals(f)[[name]], quote(expr = ))
  expect_true(is_empty(t$Dose, "mg"))
  expect_identical(formals(t$Dose)$site, NA_character_)
  expect_identical(formals(t$Dose)$g, NA_real_)
  expect_null(formals(t$Dose)$weights)
  expect_true(is_empty(t$Route@Oral, "mg"))
  expect_identical(formals(t$Route@Oral)$day, quote(as.Date(NA)))
  # A document that R8 writes states the member; one that omits it is refused.
  json <- r8to_json(x)
  expect_true(r8equal(r8from_json(t$Dose, json), x))
  short <- sub('"mg":null,', "", json, fixed = TRUE)
  expect_false(identical(short, json))
  e <- expect_error(r8from_json(t$Dose, short), class = "r8_value_error")
  expect_identical(e$problems$code, "missing_field")
  short <- sub('"site":null,', "", json, fixed = TRUE)
  expect_true(r8equal(r8from_json(t$Dose, short), x))
  schema <- r8to_json_schema(t$Dose)
  expect_match(schema, '"required": \\[\\s*"mg"\\s*\\]', perl = TRUE)
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file))
  r8write(x, file, verbosity = 0L)
  expect_identical(r8read(file, verbosity = 0L), x)
})

test_that("NULL is refused as the default of a field whose type does not admit it", {
  for (type in list(
    type_double(),
    type_double(allow_missing = TRUE),
    type_vec(type_double()),
    type_factor(c("a", "b"), allow_missing = TRUE)
  )) {
    e <- expect_error(
      declare_in(
        "miss1d",
        new_struct("D", fields = list(x = field(type, default = NULL)))
      ),
      class = "r8_error_declaration_failed"
    )
    expect_problem_at(e, "default_null at /fields/0/default")
  }
  # The refusal names `optional(T)` at a type that admits no missing value, whose
  # own is `NA`, and not in a column.
  names_option <- function(make) {
    e <- expect_error(
      declare_in("miss1e", {
        Dose <- new_struct("Dose", fields = list(mg = type_double()))
        eval(make)
      }),
      class = "r8_error_declaration_failed"
    )
    m <- conditionMessage(e)
    if (grepl("optional(", m, fixed = TRUE)) {
      sub(".*`(optional[^`]*)`.*", "\\1", m)
    }
  }
  at <- function(type) {
    names_option(bquote(
      new_struct("D", fields = list(x = field(.(type), default = NULL)))
    ))
  }
  expect_identical(
    at(quote(type_vec(type_double(min = 0)))),
    "optional(type_vec(type_double(min = 0)))"
  )
  expect_identical(at(quote(Dose)), "optional(Dose)")
  expect_identical(at(quote(type_matrix(type = type_double()))), "optional()")
  expect_identical(at(quote(type_double())), "optional(type_double())")
  expect_null(at(quote(type_double(allow_missing = TRUE))))
  expect_null(names_option(quote(new_table_type(
    "Tab",
    columns = list(g = column(type_factor("a"), default = NULL))
  ))))
  D <- declare_in("miss1d", {
    new_struct(
      "D",
      fields = list(x = field(optional(type_raw()), default = NULL))
    )
  })
  expect_null(D()$x)
})

test_that("a child gives a default to a field that its parent requires", {
  t <- declare_in("miss1c", {
    Dose <- new_struct(
      "Dose",
      fields = list(mg = type_double(allow_missing = TRUE))
    )
    Unknown <- new_struct("Unknown", extends = Dose, defaults = list(mg = NA))
    Fixed <- new_struct("Fixed", extends = Dose, defaults = list(mg = 5))
    environment()
  })
  refuses(t$Dose(), "value_problems")
  expect_identical(t$Unknown()$mg, NA_real_)
  expect_identical(t$Fixed()$mg, 5)
})

test_that("a constructor's formals show the typed missing value", {
  t <- missing_types("miss2")
  f <- formals(t$Visit)
  expect_identical(
    vapply(f[c("seen", "n", "dose", "site", "day", "at")], deparse, ""),
    c(
      seen = "NA",
      n = "NA_integer_",
      dose = "NA_real_",
      site = "NA_character_",
      day = "as.Date(NA)",
      at = "as.POSIXct(NA, tz = \"UTC\")"
    )
  )
  expect_identical(eval(f[["day"]]), typed_missing[["day"]])
  expect_identical(eval(f[["at"]]), typed_missing[["at"]])
  expect_identical(f[["local"]], typed_missing[["local"]])
})

test_that("a vector of NA alone is a vector of the type's missing values", {
  t <- missing_types("miss3")
  d <- t$Doses(mg = c(NA, NA), days = c(NA, NA), sites = NA)
  expect_identical(d$mg, c(NA_real_, NA_real_))
  expect_identical(d$days, as.Date(c(NA, NA)))
  expect_identical(d$sites, NA_character_)
  expect_true(r8equal(
    d,
    t$Doses(
      mg = c(NA_real_, NA_real_),
      days = as.Date(c(NA, NA)),
      sites = NA_character_
    )
  ))
  expect_identical(t$Doses(mg = c(NA, 1), days = NA, sites = NA)$mg, c(NA, 1))
})

test_that("a map and a matrix of NA alone hold the type's missing values", {
  t <- missing_types("miss3b")
  g <- t$Grid(by_site = c(a = NA, b = NA), cells = matrix(NA, 2L, 2L))
  expect_identical(g$by_site, c(a = NA_real_, b = NA_real_))
  expect_identical(g$cells, matrix(NA_real_, 2L, 2L))
  expect_true(r8equal(
    g,
    t$Grid(
      by_site = c(a = NA_real_, b = NA_real_),
      cells = matrix(NA_real_, 2L, 2L)
    )
  ))
  e <- refuses(
    t$Grid(
      by_site = c(a = 1),
      cells = matrix(1, 1L, 1L),
      strict = matrix(NA, 1L, 1L)
    ),
    "value_problems"
  )
  expect_match(
    conditionMessage(e),
    "admit a missing value with `allow_missing = TRUE` in the type",
    fixed = TRUE
  )
})

test_that("a document and a .r8d file read the missing value back typed", {
  t <- missing_types("miss4")
  v <- t$Visit(dose = NA, site = "a")
  json <- r8to_json(v)
  expect_match(json, '"dose":null', fixed = TRUE)
  back <- r8from_json(t$Visit, json)
  expect_identical(as.list(back), as.list(v))
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  r8write(v, file, verbosity = 0L)
  expect_message(read <- r8read(file), "Read ", fixed = TRUE)
  expect_identical(as.list(read), as.list(v))
  expect_identical(r8hash(read), r8hash(v))
})

test_that("the missing value of an option with a default reads back as the missing value", {
  t <- declare_in("miss4d", {
    Inner <- new_struct(
      "Inner",
      fields = list(x = field(type_double(allow_missing = TRUE), default = 0.5))
    )
    Settings <- new_struct(
      "Settings",
      fields = list(
        n = field(type_integer(allow_missing = TRUE), default = 20L),
        site = field(type_character(allow_missing = TRUE), default = "a"),
        day = field(
          type_date(allow_missing = TRUE),
          default = as.Date("2026-01-01")
        ),
        inner = field(Inner, default = Inner())
      )
    )
    environment()
  })
  v <- t$Settings(n = NA, site = NA, day = NA, inner = t$Inner(x = NA))
  json <- r8to_json(v)
  expect_match(json, '"n":null', fixed = TRUE)
  expect_match(json, '"inner":{"x":null}', fixed = TRUE)
  back <- r8from_json(t$Settings, json)
  expect_identical(as.list(back), as.list(v))
  expect_true(r8equal(back, v))
  expect_identical(r8hash(back), r8hash(v))
  # An omitted member takes the default, a value apart from the missing one.
  d <- t$Settings()
  omitted <- sub('"n":null,', "", json, fixed = TRUE)
  omitted <- sub('"inner":{"x":null}', '"inner":{}', omitted, fixed = TRUE)
  read <- r8from_json(t$Settings, omitted)
  expect_identical(read$n, 20L)
  expect_identical(read$inner$x, 0.5)
  expect_identical(read$site, NA_character_)
  expect_false(r8equal(d, v))
  expect_false(r8hash(d) == r8hash(v))
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  r8write(v, file, verbosity = 0L)
  expect_message(read <- r8read(file), "Read ", fixed = TRUE)
  expect_identical(as.list(read), as.list(v))
})

test_that("a value prints the missing value of a scalar as NA", {
  t <- missing_types("miss5")
  lines <- format(t$Visit(site = "a"))
  expect_true("  dose: NA" %in% lines)
  expect_true("  site: \"a\"" %in% lines)
})

test_that("a rule tests an absent field, a missing value, and NaN apart", {
  S <- declare_in("miss6", {
    new_struct(
      "S",
      fields = list(x = type_double(allow_missing = TRUE), n = type_double()),
      rules = list(
        na = rule(is.na(x) == (n == 1))
      )
    )
  })
  expect_identical(S(x = NA, n = 1)$x, NA_real_)
  expect_identical(S(x = 2, n = 0)$x, 2)
  e <- refuses(S(x = NA, n = 0), "value_problems")
  expect_match(conditionMessage(e), "rule `na`", fixed = TRUE)
  # `is.null()` of a field whose missing value is `NA`, and `is.na()` of a
  # field of `optional()`, each name the other test.
  e <- refuses(
    declare_in("miss6", {
      new_struct(
        "N",
        fields = list(x = type_double(allow_missing = TRUE)),
        rules = list(rule(!is.null(x)))
      )
    }),
    "declaration_failed"
  )
  expect_match(
    conditionMessage(e),
    "`is.na()` tests a missing value",
    fixed = TRUE
  )
  e <- refuses(
    declare_in("miss6", {
      new_struct(
        "O",
        fields = list(w = optional(type_vec(type_double()))),
        rules = list(rule(!is.na(w)))
      )
    }),
    "declaration_failed"
  )
  expect_match(
    conditionMessage(e),
    "`is.null()` tests an absent field",
    fixed = TRUE
  )
  # In the rule of a type, `is.nan()` is true of `NaN` alone, and `is.na()` of a
  # missing value alone.
  Marked <- declare_in("miss6", {
    new_struct(
      "F",
      fields = list(x = type_double(allow_missing = TRUE), n = type_double()),
      rules = list(nan = rule(is.nan(x) == (n == 1)))
    )
  })
  expect_identical(Marked(x = NaN, n = 1)$x, NaN)
  expect_identical(Marked(x = NA, n = 0)$x, NA_real_)
  expect_identical(S(x = NaN, n = 0)$x, NaN)
  refuses(S(x = NaN, n = 1), "value_problems")
  refuses(Marked(x = NaN, n = 0), "value_problems")
})

test_that("a pending field of a scalar holds its missing value until resolved", {
  D <- declare_in("miss7", {
    new_struct(
      "D",
      fields = list(
        mg = field(type_double(allow_missing = TRUE), context = TRUE),
        g = field(type_double(allow_missing = TRUE), compute = calc(mg / 1000))
      )
    )
  })
  x <- D()
  expect_identical(x$g, NA_real_)
  y <- r8resolve(x, context = list(mg = 2500))
  expect_identical(y$g, 2.5)
})

test_that("a typed function takes NA at an option and returns the typed NA", {
  fns <- declare_in("miss8", {
    f <- new_function(
      "f",
      function(a = arg(type_double(allow_missing = TRUE))) {
        identical(a, NA_real_)
      }
    )
    g <- new_function(
      "g",
      function(a = arg(type_double())) NA,
      return_type = type_double(allow_missing = TRUE)
    )
    h <- new_function(
      "h",
      function(a = arg(type_vec(type_date(allow_missing = TRUE)))) a
    )
    environment()
  })
  expect_true(fns$f(NA))
  expect_true(fns$f(NA_real_))
  expect_identical(fns$g(1), NA_real_)
  expect_identical(fns$h(c(NA, NA)), as.Date(c(NA, NA)))
})

test_that("a column of NA alone takes the type given for it", {
  types <- list(
    n = type_integer(allow_missing = TRUE),
    dose = type_double(allow_missing = TRUE),
    site = type_character(allow_missing = TRUE),
    day = type_date(allow_missing = TRUE),
    at = type_posixct(zone = "UTC", allow_missing = TRUE)
  )
  r <- r8to_raven(
    data.frame(
      n = c(NA, NA),
      dose = c(NA, NA),
      site = c(NA, NA),
      day = c(NA, NA),
      at = c(NA, NA)
    ),
    types = types
  )
  d <- as.data.frame(r)
  expect_identical(d$n, c(NA_integer_, NA_integer_))
  expect_identical(d$dose, c(NA_real_, NA_real_))
  expect_identical(d$site, c(NA_character_, NA_character_))
  expect_identical(d$day, as.Date(c(NA, NA)))
  expect_identical(d$at, as.POSIXct(c(NA, NA), tz = "UTC"))
  typed <- r8to_raven(
    data.frame(
      n = c(NA_integer_, NA_integer_),
      dose = c(NA_real_, NA_real_),
      site = c(NA_character_, NA_character_),
      day = as.Date(c(NA, NA)),
      at = as.POSIXct(c(NA, NA), tz = "UTC")
    ),
    types = types
  )
  expect_true(r8equal(r, typed))
  expect_identical(r8hash(r), r8hash(typed))
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  r8write(r, file, verbosity = 0L)
  expect_message(back <- r8read(file), "Read ", fixed = TRUE)
  expect_identical(as.data.frame(back), d)
  Tt <- declare_in("miss9", {
    new_table_type(
      "Tt",
      columns = list(day = type_date(allow_missing = TRUE), v = type_double())
    )
  })
  x <- Tt(day = c(NA, NA), v = c(1, 2))
  expect_identical(x$day, as.Date(c(NA, NA)))
  x$day <- c(NA, NA)
  expect_identical(x$day, as.Date(c(NA, NA)))
})

test_that("a field of optional() of one value is absent as NULL, apart from its missing value", {
  P <- declare_in("miss12", {
    new_struct(
      "P",
      fields = list(
        dose = optional(type_double(min = 0)),
        seen = optional(type_date(allow_missing = TRUE))
      )
    )
  })
  p <- P()
  expect_null(p$dose)
  expect_null(p$seen)
  expect_identical(P(dose = 1)$dose, 1)
  expect_identical(P(seen = NA)$seen, as.Date(NA))
  refuses(P(dose = NA), "value_problems")
  refuses(P(dose = -1), "value_problems")
  p$dose <- 2
  p$dose <- NULL
  expect_null(p$dose)
})

test_that("an absent and a missing value of one field stay apart", {
  Plan <- declare_in("miss13", {
    new_struct(
      "Plan",
      fields = list(
        mg = optional(type_double(allow_missing = TRUE)),
        absent = type_logical(),
        missing = type_logical()
      ),
      rules = list(rule(is.null(mg) == absent), rule(is.na(mg) == missing))
    )
  })
  states <- list(
    Plan(absent = TRUE, missing = FALSE),
    Plan(mg = NA, absent = FALSE, missing = TRUE),
    Plan(mg = NaN, absent = FALSE, missing = FALSE),
    Plan(mg = 1.5, absent = FALSE, missing = FALSE)
  )
  expect_null(states[[1]]$mg)
  expect_identical(states[[2]]$mg, NA_real_)
  expect_false(r8equal(states[[1]], states[[2]]))
  expect_length(unique(vapply(states, r8hash, "")), 4L)
  expect_false(grepl('"mg"', r8to_json(states[[1]]), fixed = TRUE))
  expect_match(r8to_json(states[[2]]), '"mg":null', fixed = TRUE)
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  for (x in states) {
    unlink(file)
    r8write(x, file, verbosity = 0L)
    expect_identical(suppressMessages(r8read(file))$mg, x$mg)
    expect_identical(r8from_json(Plan, r8to_json(x))$mg, x$mg)
  }
})

test_that("optional() is refused where a value is never absent", {
  e <- refuses(
    declare_in("miss11", {
      new_struct(
        "V",
        fields = list(v = type_vec(optional(type_double(min = 0))))
      )
    }),
    "declaration_failed"
  )
  expect_match(
    conditionMessage(e),
    "because an element is never absent; write `type_double(min = 0, allow_missing = TRUE)` to admit missing elements [optional_misplaced]",
    fixed = TRUE
  )
})

test_that("NA is refused where the type admits no missing value", {
  t <- missing_types("miss10")
  e <- refuses(t$Strict(dose = NA, mg = 1), "value_problems")
  expect_identical(e$problems$code, "na_value")
  expect_identical(
    e$problems$hint,
    "admit a missing value with `allow_missing = TRUE` in the type"
  )
  e <- refuses(t$Strict(dose = 1, mg = c(NA, NA)), "value_problems")
  expect_match(
    conditionMessage(e),
    "admit a missing value with `allow_missing = TRUE` in the type",
    fixed = TRUE
  )
  e <- refuses(t$Visit(dose = TRUE), "value_problems")
  expect_identical(e$problems$code, "type_mismatch")
  e <- refuses(t$Visit(dose = c(NA, NA)), "value_problems")
  expect_identical(e$problems$code, "scalar_length")
  e <- refuses(
    r8to_raven(
      data.frame(dose = c(NA, TRUE)),
      types = list(dose = type_double(allow_missing = TRUE))
    ),
    "value_problems"
  )
  expect_identical(e$problems$code, "column_type")
  e <- refuses(
    r8to_raven(
      data.frame(dose = c(NA, NA)),
      types = list(dose = type_double())
    ),
    "value_problems"
  )
  expect_match(
    conditionMessage(e),
    "types = list(dose = type_double(allow_missing = TRUE))) admits the missing values",
    fixed = TRUE
  )
})

scenario(
  "F34",
  "an empty column of a file is a column of missing values of its declared type",
  situation = "A user reads a CSV file in which the column `dose` is empty in every row, which `read.csv()` reads as a logical vector of `NA`, and converts it with `r8to_raven(types = list(dose = type_double(allow_missing = TRUE)))`; another file of the same study has doses in that column.",
  risk = "The column is refused as logical, or kept as logical, so that the two tables of one study hold the column in two types and do not bind or compare.",
  result = "The column is stored as a double column of `NA_real_`, without a message, and the table equals one built from `NA_real_`; a column of `NA` and `TRUE` is refused, and a column of `NA` alone given a type without `allow_missing = TRUE` is refused with the suggestion to admit a missing value.",
  code = {
    path <- tempfile(fileext = ".csv")
    on.exit(unlink(path), add = TRUE)
    writeLines(c("id,dose", "1,", "2,"), path)
    given <- utils::read.csv(path)
    expect_type(given$dose, "logical")
    r <- r8to_raven(
      given,
      types = list(dose = type_double(allow_missing = TRUE))
    )
    expect_identical(r$dose, c(NA_real_, NA_real_))
    expect_true(r8equal(
      r,
      r8to_raven(
        data.frame(id = 1:2, dose = c(NA_real_, NA_real_)),
        types = list(dose = type_double(allow_missing = TRUE))
      )
    ))
    refuses(
      r8to_raven(given, types = list(dose = type_double())),
      "value_problems"
    )
  }
)

scenario(
  "F35",
  "NA is the missing value of every type that admits one",
  situation = "A user records a visit whose date and dose are not known, writing `Visit(day = NA, dose = NA)` for fields declared `type_date(allow_missing = TRUE)` and `type_double(allow_missing = TRUE)`, as R code writes a missing value of any type.",
  risk = "The value is refused because `NA` is a logical, or it is stored as a logical that a later comparison, document, or file reads as another type than the declared one.",
  result = "The value stores `as.Date(NA)` and `NA_real_`, equals and hashes as the value built from the typed `NA`, and as the value that omits the fields where their default is `NA`, writes `null` in its document, and reads back typed from the document and from a `.r8d` file; `NA` given for a field whose type has no `allow_missing = TRUE` is refused with the suggestion to admit a missing value.",
  code = {
    t <- missing_types("missF35")
    v <- t$Visit(day = NA, dose = NA)
    expect_identical(v$day, as.Date(NA))
    expect_identical(v$dose, NA_real_)
    expect_identical(r8hash(v), r8hash(t$Visit()))
    expect_match(r8to_json(v), '"day":null', fixed = TRUE)
    e <- refuses(t$Strict(dose = NA, mg = 1), "value_problems")
    expect_identical(e$problems$code, "na_value")
  }
)

test_that("null at a field of a type other than an option is a missing value in a document", {
  t <- declare_in("miss4e", {
    Settings <- new_struct(
      "Settings",
      fields = list(
        b = field(type_double(), default = 1.5),
        n = field(type_double())
      )
    )
    environment()
  })
  json <- r8to_json(t$Settings(n = 1))
  expect_match(json, '"b":1.5', fixed = TRUE)
  # A document omits a member to take its default.
  omitted <- sub('"b":1.5,', "", json, fixed = TRUE)
  expect_identical(r8from_json(t$Settings, omitted)$b, 1.5)
  # `null` is no double: `missing_value` at both fields.
  null_b <- sub('"b":1.5', '"b":null', json, fixed = TRUE)
  e <- expect_error(r8from_json(t$Settings, null_b), class = "r8_value_error")
  expect_identical(paste(e$problems$code, e$problems$path), "missing_value /b")
  expect_match(
    conditionMessage(e),
    "omit `b` to take its default",
    fixed = TRUE
  )
  null_n <- sub('"n":1', '"n":null', json, fixed = TRUE)
  e <- expect_error(r8from_json(t$Settings, null_n), class = "r8_value_error")
  expect_identical(paste(e$problems$code, e$problems$path), "missing_value /n")
  # R's `NULL` at construction is a field not given.
  expect_identical(t$Settings(b = NULL, n = 1)$b, 1.5)
})
