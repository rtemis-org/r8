# test-128-host.R
# ::R8::
# 2026- EDG rtemis.org

# Methods for classes of R, such as data.frame, matrix, and lm.
#
# spec: R8/class-system#host-classes

test_that("host_class() records S3, implicit, and S4 classes", {
  h <- host_class("difftime")
  expect_s3_class(h, "r8_host_class")
  expect_identical(unclass(h)[["package"]], "")
  expect_identical(unclass(h)[["system"]], "s3")
  expect_identical(unclass(host_class("NULL"))[["system"]], "implicit")
  expect_identical(unclass(host_class("matrix"))[["package"]], "")
  expect_error(
    host_class("matrix", system = "s3"),
    class = "r8_error_host_class_implicit_system"
  )
  expect_error(
    host_class("frame", system = "implicit"),
    class = "r8_error_host_class_not_implicit"
  )
  expect_error(
    host_class("pkg::A"),
    class = "r8_error_host_class_qualified"
  )
  s4 <- host_class("dgCMatrix", package = "Matrix", system = "s4")
  expect_identical(unclass(s4)[["system"]], "s4")
  expect_output(print(s4), "dgCMatrix\" of Matrix, S4")
  expect_error(
    host_class("ANY"),
    class = "r8_error_host_class_any"
  )
  expect_error(
    host_class("r8_value"),
    class = "r8_error_host_class_r8_value"
  )
  expect_error(
    host_class("GRanges", system = "s4"),
    class = "r8_error_host_class_s4_package_missing"
  )
  expect_error(
    host_class("matrix", package = "Matrix"),
    class = "r8_error_host_class_implicit_package"
  )
})

test_that("host_class() of a class that a field type states is refused in a field, a parameter, and a return type", {
  refused <- function(expr, write) {
    e <- expect_error(expr, class = "r8_error_declaration_failed")
    expect_match(conditionMessage(e), "host_class_field_type", fixed = TRUE)
    expect_match(conditionMessage(e), write, fixed = TRUE)
  }
  refused(
    declare_in("hcf1", {
      new_struct("S", fields = list(num = optional(host_class("numeric"))))
    }),
    "type_vec(type_double())"
  )
  refused(
    declare_in("hcf2", {
      new_struct("S", fields = list(day = optional(host_class("Date"))))
    }),
    "type_vec(type_date())"
  )
  refused(
    declare_in("hcf3", {
      new_function("f", function(x = arg(host_class("numeric"))) x)
    }),
    "type_vec(type_double())"
  )
  refused(
    declare_in("hcf4", {
      new_function(
        "g",
        function(x = arg(type_double())) diag(2),
        return_type = host_class("matrix")
      )
    }),
    "type_matrix()"
  )
  # A class of a package, and a class that no field type states, are declared.
  expect_no_error(declare_in("hcf5", {
    new_struct(
      "S",
      fields = list(
        fit = optional(host_class("lm")),
        own = optional(host_class("factor", package = "pkg"))
      )
    )
  }))
})

test_that("an R8 generic dispatches on S3 classes, base kinds, and implicit classes", {
  declare_in("hc1", {
    describe <- generic("describe", params(x))
    implement(describe, "data.frame") <- function(x) "a data frame"
    implement(describe, "tbl") <- function(x) "a tibble"
    implement(describe, type_matrix()) <- function(x) "a matrix"
    implement(describe, "NULL") <- function(x) "nothing"
    implement(describe, type_vec(type_integer())) <- function(x) "integers"
    expect_identical(describe(data.frame(a = 1)), "a data frame")
    # The class nearer the front of the class vector is more specific.
    tbl <- structure(list(a = 1), class = c("tbl_df", "tbl", "data.frame"))
    expect_identical(describe(tbl), "a tibble")
    expect_identical(describe(diag(2)), "a matrix")
    expect_identical(describe(NULL), "nothing")
    expect_identical(describe(1:3), "integers")
    expect_error(describe(1.5), class = "r8_error_method_missing")
    # A matrix of integers is a matrix, and no vector of integers; a matrix of
    # one element type is more specific than a matrix of any.
    expect_identical(describe(matrix(1L)), "a matrix")
    implement(describe, type_matrix(type = type_integer())) <- function(x) {
      "integers by row and column"
    }
    expect_identical(describe(matrix(1L)), "integers by row and column")
    expect_identical(describe(diag(2)), "a matrix")
    # A scalar type names no position: R holds one value as a vector of one,
    # and dispatch reads the kind, not the length.
    for (type in list(type_integer(), type_double(), type_date())) {
      e <- expect_error(
        implement(describe, type) <- function(x) "one",
        class = "r8_error_dispatched_position_scalar"
      )
      expect_match(conditionMessage(e), "write type_vec(type_", fixed = TRUE)
    }
    expect_identical(describe(1:3), "integers")
    # The names of kinds that a field type states are refused.
    for (name in c("double", "numeric", "matrix", "factor")) {
      expect_error(
        implement(describe, name) <- function(x) name,
        class = "r8_error_dispatched_position_field_type"
      )
    }
    expect_error(
      implement(describe, type_double(min = 0)) <- function(x) "positive",
      class = "r8_error_dispatched_position_constrained"
    )
    positions <- R8:::impl_tuple(
      list(type_vec(type_double())),
      "x",
      "describe"
    )
    expect_identical(as.vector(positions), "vector of double")
    expect_identical(
      attr(positions, "ir")[[1L]],
      list(kind = "base", shape = "vector", element = "double")
    )
    expect_identical(r8method(describe, "tbl")(tbl), "a tibble")
    positions <- R8:::impl_tuple(list("data.frame"), "x", "describe")
    expect_identical(as.vector(positions), "\"data.frame\"")
    expect_identical(
      attr(positions, "ir")[[1L]],
      list(kind = "host_class", host = "r", class = "data.frame", system = "s3")
    )
    positions <- R8:::impl_tuple(list("NULL"), "x", "describe")
    expect_identical(attr(positions, "ir")[[1L]][["system"]], "implicit")
  })
})

test_that("the list of methods writes a classed kind as the type_vec() form that declares it", {
  declare_in("hc1b", {
    kind <- generic("kind", params(x))
    implement(kind, type_vec(type_date())) <- function(x) "dates"
    implement(kind, type_vec(type_factor_open())) <- function(x) "factor"
    implement(kind, type_vec(type_posixct_open())) <- function(x) "instants"
    implement(kind, type_vec(type_civil_datetime())) <- function(x) "civil"
    implement(kind, type_vec(type_double())) <- function(x) "doubles"
    implement(kind, "data.frame") <- function(x) "a data frame"
    lines <- format(kind)
    expect_identical(lines[4L], "Methods (6):")
    expect_identical(
      paste(trimws(lines[-(1:4)]), collapse = " "),
      paste(
        "data.frame, vector of civil date-time, vector of date,",
        "vector of date-time in any zone, vector of double,",
        "vector of factor of any levels"
      )
    )
    expect_identical(kind(as.Date("2026-01-01")), "dates")
    P <- new_struct("P", fields = list(a = type_double()))
    conv <- r8converter(P)
    implement(conv, type_vec(type_date())) <- function(x) P(a = 1)
    implement(conv, "list") <- function(x) P(a = 2)
    expect_output(
      print(conv),
      "Methods for: list, vector of date",
      fixed = TRUE
    )
  })
})

test_that("the dispatch cache keys a value by its whole chain", {
  declare_in("hc2", {
    which_one <- generic("which_one", params(x))
    implement(which_one, "b") <- function(x) "b"
    implement(which_one, "c") <- function(x) "c"
    implement(which_one, type_matrix(type = type_integer())) <- function(x) {
      "integer"
    }
    implement(which_one, type_matrix(type = type_double())) <- function(x) {
      "double"
    }
    # One first class, two chains.
    expect_identical(which_one(structure(list(), class = c("a", "b"))), "b")
    expect_identical(which_one(structure(list(), class = c("a", "c"))), "c")
    # An integer and a double matrix.
    expect_identical(which_one(matrix(1L)), "integer")
    expect_identical(which_one(matrix(1)), "double")
    expect_identical(which_one(matrix(1L)), "integer")
    index <- R8:::.r8_dispatch[["hc2::which_one|which_one"]]
    expect_true(exists("class:1:a1:b", envir = index, inherits = FALSE))
    expect_true(exists("matrix:double", envir = index, inherits = FALSE))
    expect_identical(
      R8:::dispatch_key(structure(list(), class = c("a", "b"))),
      "class:1:a1:b"
    )
    expect_null(R8:::dispatch_key(quote(f(x))))
    # A class whose name holds a separator is one class, whose chain is its own.
    expect_error(
      which_one(structure(list(), class = "a\x1fb")),
      class = "r8_error_method_missing"
    )
    track <- methods::setClass("Track1", representation(a = "numeric"))
    expect_match(R8:::dispatch_key(track(a = 1)), "^class:6:Track1@[0-9]+:")
    expect_null(R8:::dispatch_key(structure(list(), class = strrep("a", 300))))
    expect_null(r8clear_dispatch())
    expect_false(.Call(R8:::.r8_c_current))
    expect_identical(which_one(matrix(1)), "double")
    expect_true(.Call(R8:::.r8_c_current))
    expect_named(
      R8:::.r8_dispatch[["hc2::which_one|which_one"]],
      "matrix:double"
    )
  })
})

test_that("a conversion is held until the declarations change, and a refusal is not", {
  declare_in("hc4", {
    Km <- new_struct("Km", fields = list(value = type_double()))
    refused <- function() {
      expect_error(r8convert("5", Km), class = "r8_error_from_impl_missing")
    }
    refused()
    held <- function() {
      R8:::.r8_dispatch[["R8::From|from"]][["hc4::Km"]][["type:character"]]
    }
    expect_null(held())
    refused()
    impl(
      From(type_vec(type_character())),
      target = Km,
      methods = list(from = function(x) Km(value = as.numeric(x)))
    )
    expect_false(.Call(R8:::.r8_c_current))
    expect_identical(r8convert("5", Km)$value, 5)
    expect_identical(held()[[1L]], "impl")
    # Another declaration empties the cache, which the next call fills.
    impl(
      From(host_class("hc4_text", package = "hc4")),
      target = Km,
      methods = list(from = function(x) Km(value = 0))
    )
    expect_false(.Call(R8:::.r8_c_current))
    expect_identical(r8convert("5", Km)$value, 5)
  })
})

test_that("the dispatch cache holds what one generation of the registry gives", {
  declare_in("hc3", {
    A <- new_struct("A", fields = list(a = type_double()))
    B <- new_struct("B", fields = list(b = type_double()), extends = A)
    name_of <- generic("name_of", params(x))
    implement(name_of, A) <- function(x) "A"
    b <- B(a = 1, b = 2)
    expect_identical(name_of(b), "A")
    # An impl found before the registry changed is not stored.
    key <- "hc3::name_of|name_of"
    before <- .Call(R8:::.r8_c_generation)
    r8clear_dispatch()
    R8:::cache_impl(key, list(b), function(x) "stale", before)
    expect_identical(name_of(b), "A")
    # A typed function leaves the cache, and a type empties it.
    twice <- new_function("twice", function(x = arg(type_double())) 2 * x)
    expect_identical(twice(1), 2)
    expect_true(.Call(R8:::.r8_c_current))
    new_struct("C", fields = list(c = type_double()))
    expect_false(.Call(R8:::.r8_c_current))
    # A restore returns to the impls before the save.
    token <- R8:::r8_registry_save()
    implement(name_of, B) <- function(x) "B"
    expect_identical(name_of(b), "B")
    R8:::r8_registry_restore(token)
    expect_identical(name_of(b), "A")
    # An impl equal to the registered one has its new function.
    implement(name_of, A) <- function(x) "A again"
    expect_identical(name_of(b), "A again")
  })
})

test_that("host classes take part in multiple dispatch", {
  declare_in("hc3", {
    Sel <- new_struct("Sel", fields = list(cols = type_vec(type_character())))
    exc <- generic("exc", params(x, idx), dispatch = c("x", "idx"))
    implement(exc, "data.frame", type_vec(type_character())) <- function(
      x,
      idx
    ) {
      x[, setdiff(names(x), idx), drop = FALSE]
    }
    implement(exc, "data.frame", type_vec(type_integer())) <- function(x, idx) {
      x[, -idx, drop = FALSE]
    }
    implement(exc, "data.frame", type_vec(type_double())) <- function(x, idx) {
      x[, -idx, drop = FALSE]
    }
    implement(exc, "data.frame", Sel) <- function(x, idx) {
      x[, setdiff(names(x), idx$cols), drop = FALSE]
    }
    implement(exc, idx = "NULL") <- function(x, idx) x
    df <- data.frame(a = 1, b = 2, c = 3)
    expect_named(exc(df, "b"), c("a", "c"))
    expect_named(exc(df, 1L), c("b", "c"))
    expect_named(exc(df, 2), c("a", "c"))
    expect_named(exc(df, Sel(cols = c("a", "b"))), "c")
    expect_named(exc(df, NULL), c("a", "b", "c"))
    expect_named(exc(as.list(df), NULL), c("a", "b", "c"))
    expect_identical(
      r8method(exc, "data.frame", Sel)(df, Sel(cols = "a")),
      df[, c("b", "c"), drop = FALSE]
    )
    # Each impl more specific in one position, at the call.
    pick <- generic("pick", params(x, y), dispatch = c("x", "y"))
    implement(pick, "tbl") <- function(x, y) "tbl, any"
    implement(pick, y = type_vec(type_character())) <- function(x, y) {
      "any, character"
    }
    tbl <- structure(list(), class = c("tbl", "data.frame"))
    expect_identical(pick(tbl, 1), "tbl, any")
    expect_error(pick(tbl, "a"), class = "r8_error_dispatch_ambiguous")
    implement(pick, "tbl", type_vec(type_character())) <- function(x, y) {
      "tbl, character"
    }
    expect_identical(pick(tbl, "a"), "tbl, character")
  })
})

test_that("R8 values and host objects match their own positions only", {
  declare_in("hc4", {
    A <- new_struct("A", fields = list(a = type_double()))
    kind <- generic("kind", params(x))
    implement(kind, A) <- function(x) "A"
    implement(kind, "list") <- function(x) "list"
    expect_identical(kind(A(a = 1)), "A")
    expect_identical(kind(list(1)), "list")
    # A class vector that names an R8 type is not a value of that type.
    forged <- structure(list(), class = "hc4::A")
    expect_error(kind(forged), class = "r8_error_method_missing")
    B <- new_struct("B", fields = list(b = type_double()))
    expect_error(kind(B(b = 1)), class = "r8_error_method_missing")
    expect_error(
      implement(kind, "hc4::A") <- function(x) "A",
      class = "r8_error_host_class_qualified"
    )
    expect_error(
      implement(kind, NULL) <- function(x) "x",
      class = "r8_error_dispatched_position_null"
    )
    expect_error(
      implement(summary, "data.frame") <- function(object, ...) NULL,
      class = "r8_error_method_other_system"
    )
  })
})

test_that("an impl on a host class follows the orphan rule", {
  declare_in("hc5", {
    Describe <- new_trait(
      "Describe",
      methods = list(describe = trait_method(params(x)))
    )
  })
  declare_in("hc6", {
    Describe <- R8:::.r8_traits[["hc5::Describe"]]
    expect_error(
      impl(
        Describe,
        target = "data.frame",
        methods = list(describe = function(x) "df")
      ),
      class = "r8_error_declaration_failed"
    )
    impl(
      Describe,
      target = host_class("frame", package = "hc6"),
      methods = list(describe = function(x) "frame")
    )
    describe <- Describe@describe
    expect_identical(describe(structure(list(), class = "frame")), "frame")
  })
})

test_that("an impl on a host class takes an existing S3 method", {
  declare_in("hc7", {
    Summ <- new_trait(
      "Summ",
      methods = list(
        summary = trait_method(params(object, "...")),
        label = trait_method(params(x))
      )
    )
    # data.frame has summary.data.frame in base, which the impl takes.
    impl(Summ, target = "data.frame", methods = list(label = function(x) "df"))
    df <- data.frame(a = 1:3)
    expect_identical(summary(df), base:::summary.data.frame(df))
    expect_identical(Summ@label(df), "df")
    expect_error(
      impl(
        Summ,
        target = "data.frame",
        methods = list(
          summary = function(object, ...) "mine",
          label = function(x) "df"
        )
      ),
      class = "r8_error_host_method_exists"
    )
    expect_identical(summary(df), base:::summary.data.frame(df))
    # A class without a method of the generic takes the impl's.
    impl(
      Summ,
      target = "hc7frame",
      methods = list(
        summary = function(object, ...) c("hc7frame", r8next_impl()),
        label = function(x) "hc7frame"
      )
    )
    x <- structure(list(a = 1:3), class = c("hc7frame", "list"))
    # r8next_impl() continues to the next S3 method, summary.default.
    expect_identical(
      summary(x),
      c("hc7frame", summary(unclass(x)))
    )
  })
})

test_that("an impl on a host class declared again takes the place of its S3 method", {
  declare_in("hc7b", {
    Reset <- new_trait(
      "Reset",
      methods = list(`units<-` = trait_method(params(x, value)))
    )
    frame <- host_class("hc7bframe", package = "hc7b")
    marked <- function(mark) {
      impl(
        Print,
        target = frame,
        methods = list(print = function(x, ...) cat(mark, "\n"))
      )
      impl(
        Display,
        target = frame,
        methods = list(
          format = function(x, ...) paste(mark, "text"),
          format_line = function(x, ...) paste(mark, "line")
        )
      )
      impl(
        Reset,
        target = frame,
        methods = list(
          `units<-` = function(x, value) {
            x[["units"]] <- paste(mark, value)
            x
          }
        )
      )
    }
    x <- structure(list(units = ""), class = "hc7bframe")
    for (mark in c("first", "second")) {
      marked(mark)
      expect_output(print(x), mark, fixed = TRUE)
      expect_match(format(x), paste(mark, "text"), fixed = TRUE)
      expect_identical(format_line(x), paste(mark, "line"))
      units(x) <- "cm"
      expect_identical(x[["units"]], paste(mark, "cm"))
    }
  })
})

test_that("an impl on a host class reaches the next R8 impl of its chain", {
  declare_in("hc8", {
    describe <- generic("describe", params(x))
    implement(describe, "data.frame") <- function(x) "df"
    implement(describe, "tbl") <- function(x) paste("tbl of", r8next_impl())
    tbl <- structure(list(a = 1), class = c("tbl", "data.frame"))
    expect_identical(describe(tbl), "tbl of df")
  })
})

test_that("a type_dyn() field admits R8 values only", {
  declare_in("hc9", {
    Describe <- new_trait(
      "Describe",
      methods = list(describe = trait_method(params(x)))
    )
    impl(
      Describe,
      target = "data.frame",
      methods = list(describe = function(x) "df")
    )
    A <- new_struct("A", fields = list(a = type_double()))
    impl(Describe, target = A, methods = list(describe = function(x) "A"))
    Report <- new_struct("Report", fields = list(body = type_dyn(Describe)))
    expect_s3_class(Report(body = A(a = 1)), "r8_value")
    expect_error(
      Report(body = data.frame(a = 1)),
      class = "r8_error_value_problems"
    )
  })
})

test_that("r8convert() reads an object's base kind, then its shape of any element", {
  declare_in("hc10", {
    Pct <- new_struct("Pct", fields = list(p = type_double()))
    impl(
      From(type_vec(type_double())),
      target = Pct,
      methods = list(from = function(x) Pct(p = x * 100))
    )
    impl(
      From(type_matrix()),
      target = Pct,
      methods = list(from = function(x) Pct(p = as.vector(x)[[1L]] * 100))
    )
    expect_identical(r8convert(0.5, Pct)$p, 50)
    expect_identical(r8convert(matrix(1), Pct)$p, 100)
    expect_error(r8convert(1L, Pct), class = "r8_dispatch_error")
  })
})

test_that("S4 classes are host classes by name and by class object", {
  skip_if_not_installed("Matrix")
  declare_in("hc11", {
    describe <- generic("describe", params(x))
    implement(
      describe,
      methods::getClass("CsparseMatrix", where = asNamespace("Matrix"))
    ) <-
      function(x) "compressed sparse"
    implement(
      describe,
      host_class("dgCMatrix", package = "Matrix", system = "s4")
    ) <-
      function(x) "dgC"
    m <- Matrix::sparseMatrix(i = 1:2, j = 1:2, x = c(1, 2))
    expect_identical(describe(m), "dgC")
    l <- Matrix::sparseMatrix(i = 1:2, j = 1:2, x = c(TRUE, TRUE))
    expect_identical(describe(l), "compressed sparse")
    expect_error(
      implement(
        describe,
        host_class("noSuchClass", package = "Matrix", system = "s4")
      ) <-
        function(x) NULL,
      class = "r8_error_host_class_s4_unknown"
    )
    expect_error(
      implement(describe, methods::getClass("data.frame")) <- function(x) NULL,
      class = "r8_error_host_class_s4_old_class"
    )
  })
})

test_that("type_dyn() of a generic holds a value with a method of it", {
  declare_in("hc12", {
    describe <- generic("describe", params(x))
    A <- new_struct("A", fields = list(a = type_double()))
    B <- new_struct("B", fields = list(b = type_double()))
    implement(describe, A) <- function(x) "A"
    implement(describe, "data.frame") <- function(x) "df"
    Report <- new_struct("Report", fields = list(body = type_dyn(describe)))
    r <- Report(body = A(a = 1))
    expect_identical(describe(r$body), "A")
    expect_error(Report(body = B(b = 1)), class = "r8_error_value_problems")
    expect_error(Report(body = data.frame()), class = "r8_error_value_problems")
    back <- r8from_json(Report, r8to_json(r))
    expect_true(r8equal(back, r))
    pair <- generic("pair", params(x, y), dispatch = c("x", "y"))
    expect_error(type_dyn(pair), class = "r8_error_dyn_generic_dispatch")
  })
})

test_that("an impl on a host class continues to an internal generic's default", {
  declare_in("hc13", {
    Len <- new_trait(
      "Len",
      methods = list(
        length = trait_method(params(x)),
        label = trait_method(params(x))
      )
    )
    impl(
      Len,
      target = "hc13frame",
      methods = list(
        length = function(x) 100L + r8next_impl(),
        label = function(x) "frame"
      )
    )
    expect_identical(length(structure(list(1, 2), class = "hc13frame")), 102L)
    # POSIXlt has length.POSIXlt in base.
    expect_error(
      impl(
        Len,
        target = "POSIXlt",
        methods = list(length = function(x) 1L, label = function(x) "lt")
      ),
      class = "r8_error_host_method_exists"
    )
    lt <- as.POSIXlt("2026-01-01", tz = "UTC")
    expect_identical(length(lt), 1L)
  })
})

test_that("a list with the class of a value is refused by dispatch", {
  declare_in("hc14", {
    kind <- generic("kind", params(x))
    implement(kind, "list") <- function(x) "list"
    bad <- structure(list(), class = c("hc14::A", "r8_value"))
    expect_error(kind(bad), class = "r8_error_object_altered_dispatch")
  })
})

test_that("a symbol or a call dispatches as a value and is not evaluated", {
  declare_in("hostlang", {
    kind <- generic("kind", params(x))
    implement(kind, "call") <- function(x) "a call"
    implement(kind, "name") <- function(x) "a name"
    expect_identical(kind(quote(stop("evaluated"))), "a call")
    expect_identical(kind(quote(not_bound)), "a name")
    expect_identical(kind(quote(not_bound)), "a name")
    pair <- generic("pair", params(x, y), dispatch = c("x", "y"))
    implement(pair, "call", "name") <- function(x, y) "a call and a name"
    expect_identical(
      pair(quote(stop("evaluated")), quote(not_bound)),
      "a call and a name"
    )
    `tag<-` <- generic("tag<-", params(x, value))
    implement(`tag<-`, "name") <- function(x, value) as.name(value)
    implement(`tag<-`, "call") <- function(x, value) as.name(value)
    s <- quote(not_bound)
    tag(s) <- "other"
    expect_identical(s, quote(other))
    e <- quote(stop("evaluated"))
    expect_error(tag(e) <- "other", class = "r8_error_replacement_type")
  })
})

test_that("an S7 class is a host class of the system s7", {
  # S7 is not among R8's dependencies: the test runs where it is installed,
  # and reaches its functions by name.
  skip_if_not_installed("S7")
  s7 <- function(name) getExportedValue("S7", name)
  Metrics <- s7("new_class")(
    "Metrics",
    properties = list(a = s7("class_double"))
  )
  Classif <- s7("new_class")("Classif", parent = Metrics)
  m <- Classif(a = 1)
  h <- unclass(host_class(Classif))
  expect_identical(h[["system"]], "s7")
  # S7 names a class by the package of the environment it is defined in, as
  # its instances' class vector does.
  expect_identical(h[["class"]], class(m)[[1L]])
  q <- unclass(host_class(
    "ClassificationMetrics",
    package = "rtemis",
    system = "s7"
  ))
  expect_identical(q[["class"]], "rtemis::ClassificationMetrics")
  expect_identical(q[["package"]], "rtemis")
  expect_error(
    host_class("rtemis::ClassificationMetrics"),
    class = "r8_error_host_class_qualified"
  )
  expect_error(
    host_class(s7("class_double")),
    class = "r8_error_host_class_s7_invalid"
  )
  f <- declare_in("host_s7", {
    new_function("f", function(x = arg(Metrics)) x, return_type = Classif)
  })
  # An instance of a subclass passes, as for S3.
  expect_identical(class(f(m)), class(m))
  expect_error(f(1), class = "r8_error_value_problems_argument")
  expect_error(f(Metrics(a = 1)), class = "r8_error_value_problems_result")
  d <- declare_in("host_s7", generic("d", params(x)))
  declare_in(
    "host_s7",
    implement(d, host_class(Metrics)) <- function(x) "metrics"
  )
  declare_in(
    "host_s7",
    implement(d, host_class(Classif)) <- function(x) "classif"
  )
  expect_identical(d(m), "classif")
  expect_identical(d(Metrics(a = 1)), "metrics")
  # An S7 class object names its host class at a position of implement().
  e <- declare_in("host_s7", generic("e", params(x)))
  declare_in(
    "host_s7",
    implement(e, Classif) <- function(x) "classif"
  )
  expect_identical(e(m), "classif")
  expect_error(
    declare_in(
      "host_s7",
      implement(e, s7("class_double")) <- function(x) "double"
    ),
    class = "r8_error_host_class_s7_invalid"
  )
})

test_that("r8method() and r8next_impl() name a class with its package, and the refusal states the classes of its name", {
  declare_in("hck1", {
    describe <- generic("describe", params(x))
    refusal <- function(code) {
      class <- paste0("r8_error_", code)
      e <- expect_error(r8method(describe, "hcframe"), class = class)
      conditionMessage(e)
    }
    # No impl on a class of the name.
    expect_no_match(refusal("generic_method_missing"), "host_class")
    p <- host_class("hcframe", package = "hckp")
    declare_in("hckp", {
      implement(describe, p) <- function(x) "p"
    })
    expect_identical(r8method(describe, p)(1), "p")
    named <- "host_class(\"hcframe\", package = \"hckp\")"
    expect_match(refusal("generic_method_missing"), named, fixed = TRUE)
    # Two packages: each function is kept, and the refusal names both.
    q <- host_class("hcframe", package = "hckq")
    declare_in("hckq", {
      implement(describe, q) <- function(x) "q"
    })
    expect_identical(r8method(describe, p)(1), "p")
    expect_identical(r8method(describe, q)(1), "q")
    both <- paste0(named, ", host_class(\"hcframe\", package = \"hckq\")")
    expect_match(refusal("generic_method_missing"), both, fixed = TRUE)
    implement(describe, "hcchild") <- function(x) r8next_impl("hcframe")
    e <- expect_error(
      describe(structure(1, class = c("hcchild", "hcframe"))),
      class = "r8_error_impl_missing"
    )
    expect_match(conditionMessage(e), both, fixed = TRUE)
  })
})

test_that("r8next_impl() continues an impl on a class whose name holds a comma", {
  declare_in("hck2", {
    pair <- generic("pair", params(x, y), dispatch = c("x", "y"))
    implement(pair, "hc,a", "hcb") <- function(x, y) paste(r8next_impl(), "+")
    implement(pair, "hc,a") <- function(x, y) "any"
    a <- structure(1, class = "hc,a")
    expect_identical(pair(a, structure(1, class = "hcb")), "any +")
  })
})

test_that("two packages' classes of one name keep their methods, and a call that fits both is refused", {
  declare_in("hck3", {
    x <- structure(1, class = "hcframe3")
    p <- host_class("hcframe3", package = "hckp")
    q <- host_class("hcframe3", package = "hckq")
    # Each package declares the impls on its own class. An exact lookup of a
    # conversion finds one, and a value that fits two is refused.
    Target <- new_struct("Target", fields = list(from = type_character()))
    as_target <- r8converter(Target)
    declare_in("hckp", {
      implement(as_target, p) <- function(x) Target(from = "p")
    })
    expect_identical(r8convert(x, Target)$from, "p")
    declare_in("hckq", {
      implement(as_target, q) <- function(x) Target(from = "q")
    })
    e <- expect_error(
      r8convert(x, Target),
      class = "r8_error_dispatch_ambiguous"
    )
    expect_match(conditionMessage(e), "hcframe3")
    expect_identical(r8method(as_target, p)(x)$from, "p")
    e <- expect_error(
      r8method(as_target, "hcframe3"),
      class = "r8_error_from_impl_missing"
    )
    expect_match(conditionMessage(e), "package = \"hckq\"", fixed = TRUE)

    # The refusal names the class whose impl defines the method.
    sized <- function(default) {
      new_trait(
        "Sized",
        methods = list(
          name = trait_method(params(x)),
          size = trait_method(params(x), default_impl = function(x) default),
          rev = trait_method(params(x), default_impl = function(x) default)
        )
      )
    }
    Sized <- sized("default")
    named <- list(name = function(x) "named")
    whole <- function(text) {
      c(named, size = function(x) text, rev = function(x) text)
    }
    declare_in(
      "hckp",
      impl(Sized, target = p, methods = whole("p"))
    )
    declare_in(
      "hckq",
      impl(Sized, target = q, methods = named)
    )
    e <- expect_error(
      r8method(Sized@size, "hcframe3"),
      class = "r8_error_generic_method_missing"
    )
    expect_match(conditionMessage(e), "hckp")
    expect_no_match(conditionMessage(e), "hckq")

    # A default takes the place of no class's own S3 method.
    expect_identical(rev(x), "p")
    Sized <- sized("other default")
    expect_identical(rev(x), "p")
    declare_in(
      "hckq",
      impl(Sized, target = q, methods = whole("q"))
    )
    expect_identical(rev(x), "q")
    # The impl that omits the method leaves the other's.
    declare_in(
      "hckp",
      impl(Sized, target = p, methods = named)
    )
    expect_identical(rev(x), "q")
    # Of two others, the one registered last stays.
    r <- host_class("hcframe3", package = "hckr")
    declare_in(
      "hckr",
      impl(Sized, target = r, methods = whole("r"))
    )
    declare_in(
      "hckq",
      impl(Sized, target = q, methods = whole("q again"))
    )
    declare_in(
      "hckp",
      impl(Sized, target = p, methods = named)
    )
    expect_identical(rev(x), "q again")
    declare_in(
      "hckq",
      impl(Sized, target = q, methods = named)
    )
    declare_in(
      "hckr",
      impl(Sized, target = r, methods = named)
    )
    expect_identical(rev(x), "other default")
  })
})

test_that("a second impl on an S3 class of one name in a namespace is refused", {
  declare_in("hck5", {
    f <- generic("f", params(x))
    implement(f, host_class("hcframe5", package = "hckp")) <- function(x) "p"
    e <- expect_error(
      implement(f, host_class("hcframe5", package = "hckq")) <- function(x) "q",
      class = "r8_error_declaration_failed"
    )
    expect_match(conditionMessage(e), "of the package `hckp`", fixed = TRUE)
    expect_error(
      implement(f, "hcframe5") <- function(x) "none",
      "conflicting_impls",
      class = "r8_error_declaration_failed"
    )
    # The refused impls leave the first.
    x <- structure(1, class = "hcframe5")
    expect_identical(f(x), "p")
    implement(f, host_class("hcframe5", package = "hckp")) <- function(x) "p2"
    expect_identical(f(x), "p2")
  })
})

test_that("an S4 class is matched by its package, and an S3 class by its name", {
  skip_if_not_installed("Matrix")
  declare_in("hck6", {
    s4 <- host_class("dgCMatrix", package = "Matrix", system = "s4")
    m <- Matrix::sparseMatrix(i = 1:2, j = 1:2, x = c(1, 2))
    s3 <- structure(list(), class = "dgCMatrix")
    only <- generic("only", params(x))
    implement(only, s4) <- function(x) "S4"
    expect_identical(only(m), "S4")
    expect_error(only(s3), class = "r8_error_method_missing")
    # The S4 class is nearer than the S3 class of its name.
    both <- generic("both", params(x))
    implement(both, "dgCMatrix") <- function(x) "S3"
    implement(both, s4) <- function(x) paste("S4,", r8next_impl())
    expect_identical(both(m), "S4, S3")
    expect_identical(both(s3), "S3")
    Held <- new_struct("Held", fields = list(m = optional(s4)))
    expect_identical(Held(m = m)$m, m)
    e <- expect_error(Held(m = s3), class = "r8_error_value_problems")
    expect_match(conditionMessage(e), "`Matrix`", fixed = TRUE)
  })
})

test_that("each impl of a chain runs once where the last continues with R's method", {
  declare_in("hck7", {
    ran <- character()
    Turns <- new_trait("Turns", methods = list(rev = trait_method(params(x))))
    turn <- function(name) {
      function(x) {
        ran <<- c(ran, name)
        r8next_impl()
      }
    }
    impl(Turns, target = "hcsub7", methods = list(rev = turn("sub")))
    impl(Turns, target = "hctrack7", methods = list(rev = turn("track")))
    x <- structure(1:2, class = c("hcsub7", "hctrack7"))
    expect_identical(as.integer(rev(x)), 2:1)
    expect_identical(ran, c("sub", "track"))
  })
})

test_that("an object whose S4 class is removed has its own class alone", {
  skip_if_not_installed("Matrix")
  methods::setClass(
    "HcGone",
    representation(n = "numeric"),
    where = globalenv()
  )
  x <- methods::new("HcGone", n = 1)
  methods::removeClass("HcGone", where = globalenv())
  declare_in("hck8", {
    f <- generic("f", params(x))
    implement(
      f,
      host_class("dgCMatrix", package = "Matrix", system = "s4")
    ) <- function(x) "dgC"
    expect_error(f(x), class = "r8_error_method_missing")
  })
})

test_that("a method's own return type is that of its class, of two packages or of a name with a comma", {
  declare_in("hck4", {
    Model <- new_struct("Model", fields = list(rss = type_double()))
    One <- new_struct("One", extends = Model)
    Two <- new_struct("Two", extends = Model)
    A <- new_struct("A")
    B <- new_struct("B")
    fit <- generic(
      "fit",
      params(x, y, out),
      dispatch = c("x", "y"),
      return_type = type_subtype(Model)
    )
    p <- host_class("hcframe4", package = "hckp")
    q <- host_class("hcframe4", package = "hckq")
    implement(fit, p, A, return_type = One) <- function(x, y, out) out
    implement(fit, q, B, return_type = Two) <- function(x, y, out) out
    implement(fit, "hc,4", A, return_type = One) <- function(x, y, out) out
    x <- structure(1, class = "hcframe4")
    comma <- structure(1, class = "hc,4")
    one <- One(rss = 1)
    two <- Two(rss = 2)
    expect_identical(fit(x, A(), one), one)
    expect_identical(fit(x, B(), two), two)
    expect_identical(fit(comma, A(), one), one)
    refused <- "r8_error_value_problems_result"
    expect_error(fit(x, A(), two), class = refused)
    expect_error(fit(x, B(), one), class = refused)
    expect_error(fit(comma, A(), two), class = refused)
  })
})

# What `expr`, a class of `host_class()` or positions of `impl_tuple()`, states:
# for a class its system, its package, and its name; for another position its
# key; or the code of the refusal.
stated <- function(expr) {
  x <- tryCatch(expr, error = identity)
  if (inherits(x, "error")) {
    return(sub("^r8_error_", "", class(x)[[1L]]))
  }
  text <- function(p, key) {
    parts <- c(p[["system"]], p[["package"]], p[["class"]])
    if (is.null(p[["system"]])) {
      key
    } else {
      paste(parts[nzchar(parts)], collapse = " ")
    }
  }
  if (inherits(x, "r8_host_class")) {
    return(text(unclass(x)))
  }
  unlist(Map(text, attr(x, "ir"), as.vector(x), USE.NAMES = FALSE))
}

# Each call of `calls` states what its name says.
expect_stated <- function(calls, env = parent.frame()) {
  for (i in seq_along(calls)) {
    info <- deparse1(calls[[i]])
    expect_identical(
      stated(eval(calls[[i]], env)),
      names(calls)[[i]],
      info = info
    )
  }
}

test_that("host_class() names a class, or is refused under its code", {
  expect_stated(alist(
    `s3 lm` = host_class("lm"),
    `s3 stats lm` = host_class("lm", package = "stats"),
    `implicit matrix` = host_class("matrix"),
    `implicit NULL` = host_class("NULL", system = "implicit"),
    `s4 Matrix dgCMatrix` = host_class(
      "dgCMatrix",
      package = "Matrix",
      system = "s4"
    ),
    `s7 Metrics` = host_class("Metrics", system = "s7"),
    `s7 rtemis rtemis::Metrics` = host_class(
      "Metrics",
      package = "rtemis",
      system = "s7"
    ),
    host_class_class_invalid = host_class(""),
    host_class_class_invalid = host_class(NA_character_),
    host_class_class_invalid = host_class(c("a", "b")),
    host_class_class_invalid = host_class(1),
    host_class_package_invalid = host_class("lm", package = NA_character_),
    host_class_package_invalid = host_class("lm", package = 1),
    host_class_qualified = host_class("pkg::A"),
    host_class_qualified = host_class("a::b::c"),
    host_class_qualified = host_class("pkg::"),
    host_class_any = host_class("ANY"),
    host_class_r8_value = host_class("r8_value"),
    host_class_s4_package_missing = host_class("GRanges", system = "s4"),
    host_class_implicit_system = host_class("matrix", system = "s3"),
    host_class_implicit_system = host_class(
      "matrix",
      package = "base",
      system = "s4"
    ),
    host_class_implicit_package = host_class("matrix", package = "base"),
    host_class_not_implicit = host_class("frame", system = "implicit")
  ))
})

test_that("each object names its dispatched position, or is refused under its code", {
  A <- declare_in("corepos1", new_struct("A"))
  objects <- alist(
    `corepos1::A` = A,
    `s3 lm` = "lm",
    `s4 Matrix dgCMatrix` = host_class(
      "dgCMatrix",
      package = "Matrix",
      system = "s4"
    ),
    `s3 pkg factor` = host_class("factor", package = "pkg"),
    `matrix` = type_matrix(),
    `array` = type_array(),
    `matrix of double` = type_matrix(type = type_double()),
    `array of integer` = type_array(type = type_integer()),
    `vector of character` = type_vec(type_character()),
    `s3 factor` = type_vec(type_factor_open()),
    `s3 Date` = type_vec(type_date()),
    dispatched_position_invalid = 1,
    dispatched_position_invalid = NA_character_,
    dispatched_position_invalid = c("a", "b"),
    dispatched_position_invalid = function(x) x,
    host_class_class_invalid = "",
    host_class_qualified = "pkg::A",
    dispatched_position_field_type = "factor",
    dispatched_position_field_type = "matrix",
    dispatched_position_field_type = host_class("Date"),
    dispatched_position_scalar = type_double(),
    dispatched_position_scalar = type_date(),
    dispatched_position_constrained = type_vec(type_double(min = 0)),
    dispatched_position_constrained = type_matrix(
      type = type_double(),
      nrow = 2L
    ),
    dispatched_position_constrained = type_double(na = TRUE),
    host_class_s4_old_class = methods::getClass("data.frame"),
    dispatched_position_null = NULL
  )
  expect_stated(lapply(objects, function(x) {
    bquote(impl_tuple(list(.(x)), "x", "`f()`"))
  }))
})

test_that("the types of an impl are matched to its arguments as R matches a call's", {
  of <- function(types) stated(impl_tuple(types, c("x", "y"), "`f()`"))
  expect_identical(of(list("lm")), c("s3 lm", "any"))
  expect_identical(of(list("lm", "glm")), c("s3 lm", "s3 glm"))
  expect_identical(of(list(y = "lm")), c("any", "s3 lm"))
  expect_identical(of(list(y = "lm", "glm")), c("s3 glm", "s3 lm"))
  expect_identical(of(list("glm", x = "lm")), c("s3 lm", "s3 glm"))
  expect_identical(of(list()), "impl_without_type")
  expect_identical(of(list(z = "lm")), "impl_argument_not_dispatched")
  expect_identical(
    of(list(z = 1, w = "lm", z = 2)),
    "impl_argument_not_dispatched"
  )
  expect_identical(of(list(x = "lm", x = "glm")), "impl_argument_twice")
  expect_identical(of(list("lm", "glm", "aov")), "impl_types_count")
  expect_identical(of(list(x = "lm", "glm", 1)), "impl_types_count")
  expect_identical(
    of(list(x = 1, "glm", "aov")),
    "dispatched_position_invalid"
  )
  expect_identical(of(list("lm", 1)), "dispatched_position_invalid")
})

test_that("a class object of S4 and of S7 names its class", {
  skip_if_not_installed("Matrix")
  skip_if_not_installed("S7")
  s7 <- function(name) getExportedValue("S7", name)
  position <- function(x) stated(impl_tuple(list(x), "x", "`f()`"))
  expect_identical(
    position(
      methods::getClass("CsparseMatrix", where = asNamespace("Matrix"))
    ),
    "s4 Matrix CsparseMatrix"
  )
  Metrics <- s7("new_class")("Metrics", package = NULL)
  Packaged <- s7("new_class")("Packaged", package = "rtemis")
  expect_identical(position(Metrics), "s7 Metrics")
  expect_identical(stated(host_class(Metrics)), "s7 Metrics")
  expect_identical(position(Packaged), "s7 rtemis rtemis::Packaged")
  expect_identical(stated(host_class(Packaged)), "s7 rtemis rtemis::Packaged")
  for (x in list(
    s7("class_double"),
    s7("new_union")(s7("class_double"), s7("class_character")),
    s7("new_S3_class")("lm")
  )) {
    expect_identical(position(x), "host_class_s7_invalid")
    expect_identical(stated(host_class(x)), "host_class_s7_invalid")
  }
})
