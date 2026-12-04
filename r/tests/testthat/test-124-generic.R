# test-124-generic.R
# ::R8::
# 2026- EDG rtemis.org

# Generics and methods in the style of R: generic(), implement() <-, and
# r8method().
#
# spec: R8/class-system#r-familiar-layer

gbm_types <- function(ns) {
  declare_in(ns, {
    GBM <- new_struct("GBM", fields = list(n_trees = type_integer(min = 1L)))
    Kernel <- new_enum(
      "Kernel",
      variants = list(
        Linear = variant(),
        Rbf = variant(fields = list(gamma = type_double()))
      )
    )
    list(GBM = GBM, Kernel = Kernel)
  })
}

test_that("generic() declares a generic and implement() its methods", {
  ty <- gbm_types("gen1")
  GBM <- ty[["GBM"]]
  Kernel <- ty[["Kernel"]]
  out <- declare_in("gen1", {
    describe <- generic("describe", params(x), description = "Describes x.")
    d0 <- describe
    implement(describe, GBM) <- function(x) paste(x$n_trees, "trees")
    implement(describe, Kernel) <- function(x) "a kernel"
    list(describe = describe, unchanged = identical(describe, d0))
  })
  describe <- out[["describe"]]
  expect_true(out[["unchanged"]])
  expect_s3_class(describe, "r8_generic")
  expect_identical(names(formals(describe)), "x")
  expect_identical(attr(describe, "r8_trait"), "gen1::describe")
  expect_identical(describe(GBM(n_trees = 5L)), "5 trees")
  expect_identical(describe(Kernel@Rbf(gamma = 0.1)), "a kernel")
  expect_identical(describe(Kernel@Linear), "a kernel")
  expect_error(describe(1), class = "r8_error_no_method")
  ir <- unclass(R8:::.r8_traits[["gen1::describe"]])[["ir"]]
  expect_true(ir[["generic"]])
  expect_identical(ir[["methods"]][[1L]][["name"]], "describe")
  expect_identical(unlist(ir[["methods"]][[1L]][["params"]]), "x")
  expect_identical(r8method(describe, GBM)(GBM(n_trees = 2L)), "2 trees")
  expect_output(print(describe), "<r8 generic gen1::describe>")
  expect_output(
    print(describe),
    "Methods (2):\n  gen1::GBM, gen1::Kernel",
    fixed = TRUE
  )
})

test_that("generic() takes its arguments as given", {
  g <- declare_in("gen2", generic("score", params(model, data)))
  expect_identical(names(formals(g)), c("model", "data"))
  g2 <- declare_in("gen2", generic("rescore", params(model, "...", data)))
  expect_identical(names(formals(g2)), c("model", "...", "data"))
})

test_that("generic() refuses names and arguments outside the rules", {
  for (bad in c("describe.gbm", "describe.x<-", "1st", "")) {
    expect_error(
      declare_in("gen3", generic(bad, params(x))),
      class = "r8_error_generic_generic_s_name"
    )
  }
  expect_error(
    declare_in("gen3", generic("default", params(x))),
    class = "r8_error_declaration_failed"
  )
  expect_error(
    declare_in("gen3", generic("g", params("..."))),
    class = "r8_error_read_params_first_parameter_is"
  )
  expect_error(
    declare_in("gen3", generic("g", params(x, x))),
    class = "r8_error_read_params_parameter"
  )
  expect_error(
    declare_in("gen3", generic("summary", params(object))),
    class = "r8_error_generic_of_package"
  )
  expect_error(
    declare_in("gen3", generic("nrow", params(x))),
    class = "r8_error_generic_function_name_generic"
  )
})

test_that("a generic shares the namespace's names with types and trait methods", {
  declare_in("gen4", {
    new_struct("describe", fields = list(a = type_double()))
    new_trait(
      "Explain",
      methods = list(explain = trait_method(params(x)))
    )
  })
  expect_error(
    declare_in("gen4", generic("describe", params(x))),
    class = "r8_error_declaration_failed"
  )
  expect_error(
    declare_in("gen4", generic("explain", params(x))),
    class = "r8_error_declaration_failed"
  )
})

test_that("implement() lowers format, str, dim, and r8partial_cmp to standard traits", {
  GBM <- gbm_types("gen5")[["GBM"]]
  declare_in("gen5", {
    implement(format, GBM) <- function(x, ...) paste0("GBM(", x$n_trees, ")")
    implement(str, GBM) <- function(object, ...) cat("GBM str\n")
    implement(dim, GBM) <- function(x) c(x$n_trees, 2L)
    implement(r8partial_cmp, GBM) <- function(x, y) sign(x$n_trees - y$n_trees)
  })
  g <- GBM(n_trees = 3L)
  expect_identical(format(g), "GBM(3)")
  expect_output(print(g), "^GBM\\(3\\)$")
  expect_output(str(g), "GBM str")
  expect_identical(nrow(g), 3L)
  expect_true(g < GBM(n_trees = 4L))
  expect_identical(r8method(format, GBM)(g), "GBM(3)")
})

test_that("implement(print) is a Print impl, stated in a message", {
  GBM <- gbm_types("gen6")[["GBM"]]
  expect_message(
    declare_in("gen6", {
      implement(print, GBM) <- function(x, ...) {
        cat("A GBM of", x$n_trees, "trees\n")
      }
    }),
    "implements R8's `Print` trait"
  )
  g <- GBM(n_trees = 7L)
  expect_output(out <- withVisible(print(g)), "^A GBM of 7 trees$")
  expect_false(out[["visible"]])
  expect_identical(out[["value"]], g)
  expect_identical(format(g)[[1L]], "<gen6::GBM>")
  expect_true(is.function(r8method(print, GBM)))
})

test_that("implement() on another S3 generic registers a method for the qualified class", {
  GBM <- gbm_types("gen7")[["GBM"]]
  declare_in("gen7", {
    implement(summary, GBM) <- function(object, ...) object$n_trees * 2L
  })
  expect_identical(summary(GBM(n_trees = 4L)), 8L)
  expect_error(
    declare_in("gen7", {
      implement(summary, GBM) <- function(x, ...) NULL
    }),
    class = "r8_error_method_formals"
  )
  expect_error(
    declare_in("gen7b", {
      implement(summary, GBM) <- function(object, ...) NULL
    }),
    class = "r8_error_declare_s3_method_method_of"
  )
})

test_that("implement() registers methods of an S3 generic that R8's namespace cannot reach", {
  GBM <- gbm_types("gen8")[["GBM"]]
  # A generic in an environment of its own, as a generic of a package R8 does
  # not import is in that package's namespace.
  home <- new.env(parent = globalenv())
  evalq(tidy_up <- function(x, ...) UseMethod("tidy_up"), home)
  tidy_up <- home$tidy_up
  on.exit(
    rm(
      list = "tidy_up.gen8::GBM",
      envir = globalenv()[[".__S3MethodsTable__."]]
    ),
    add = TRUE
  )
  declare_in("gen8", {
    implement(tidy_up, GBM) <- function(x, ...) x$n_trees + 1L
  })
  expect_identical(tidy_up(GBM(n_trees = 9L)), 10L)
  expect_identical(r8method(tidy_up, GBM)(GBM(n_trees = 1L)), 2L)
})

test_that("implement() takes the method of a trait", {
  GBM <- gbm_types("gen9")[["GBM"]]
  fit <- declare_in("gen9", {
    Fit <- new_trait(
      "Fit",
      methods = list(fit = trait_method(params(spec, x)))
    )
    fit <- Fit@fit
    implement(fit, GBM) <- function(spec, x) sum(x) + spec$n_trees
    fit
  })
  expect_identical(fit(GBM(n_trees = 1L), 1:3), 7L)
})

test_that("implement() refuses the functions R8 owns, operators, and non-generics", {
  GBM <- gbm_types("gen10")[["GBM"]]
  refuse <- function(expr, code) {
    expect_error(
      eval.parent(substitute(expr)),
      class = paste0("r8_error_", code)
    )
  }
  env <- new.env(parent = globalenv())
  env$GBM <- GBM
  try_impl <- function(g) {
    env$g <- g
    evalq(implement(g, GBM) <- function(x, ...) NULL, env)
  }
  refuse(try_impl(`$`), "classify_generic_implement_does_not")
  refuse(try_impl(`[[<-`), "classify_generic_implement_does_not")
  refuse(try_impl(`==`), "classify_generic_implement_does_not")
  refuse(try_impl(`<`), "classify_generic_implement_does_not")
  refuse(try_impl(`+`), "classify_generic_implement_does_not")
  refuse(try_impl(Ops), "classify_generic_implement_does_not")
  refuse(try_impl(nrow), "classify_generic_nrow_and_ncol")
  refuse(try_impl(r8convert), "classify_generic_conversion_is_method")
  refuse(try_impl(r8converter), "classify_generic_conversion_is_method")
  refuse(try_impl(function(x) x), "classify_generic_this_function_is")
  refuse(try_impl(methods::show), "classify_generic")
  refuse(try_impl(1), "classify_generic_implement_takes_generic")
})


test_that("a method has the generic's parameters, and adds its own only after ...", {
  ty <- gbm_types("gen9")
  GBM <- ty[["GBM"]]
  declare_in("gen9", {
    exact <- generic("exact", params(x))
    expect_error(
      implement(exact, GBM) <- function(x, ...) NULL,
      class = "r8_error_method_formals"
    )
    expect_error(
      implement(exact, GBM) <- function(x, digits) NULL,
      class = "r8_error_method_formals"
    )
    implement(exact, GBM) <- function(x) x$n_trees
    x <- GBM(n_trees = 3L)
    expect_identical(exact(x), 3L)
    # An argument the generic does not declare is an error at the call.
    expect_error(exact(x, digits = 2))
    open <- generic("open_ended", params(x, "..."))
    expect_error(
      implement(open, GBM) <- function(x, digits = 1) NULL,
      class = "r8_error_method_formals"
    )
    implement(open, GBM) <- function(x, ..., digits = 1) x$n_trees * digits
    expect_identical(open(x, digits = 2L), 6L)
    # impl() checks a method's arguments as implement() does.
    Size <- new_trait(
      "Size",
      methods = list(size = trait_method(params(x)))
    )
    expect_error(
      impl(Size, GBM, methods = list(size = function(x, ...) 1L)),
      class = "r8_error_method_formals"
    )
    expect_error(
      trait_method(params(x), default_impl = function(x, y) NULL),
      class = "r8_error_method_formals"
    )
  })
})

test_that("a generic that does more than dispatch takes methods", {
  info <- function(f) unlist(s3_generic_info(f))
  expect_identical(
    info(as.data.frame),
    c(name = "as.data.frame", package = "base")
  )
  expect_identical(info(sort), c(name = "sort", package = "base"))
  # Dispatch on another argument, and a function that is no generic.
  expect_null(s3_generic_info(utils::relist))
  expect_null(s3_generic_info(graphics::Axis))
  expect_null(s3_generic_info(lapply))
  # A body with an empty argument, x[i, ].
  expect_null(s3_generic_info(stats::filter))
  Tab <- declare_in("disp", {
    Tab <- new_struct("Tab", fields = list(a = type_vec(type_double())))
    implement(as.data.frame, Tab) <- function(
      x,
      row.names = NULL,
      optional = FALSE,
      ...
    ) {
      data.frame(a = x$a, b = x$a^2)
    }
    implement(sort, Tab) <- function(x, decreasing = FALSE, ...) {
      Tab(a = sort(x$a, decreasing = decreasing))
    }
    Tab
  })
  x <- Tab(a = c(3, 1, 2))
  expect_identical(as.data.frame(x)$b, c(9, 1, 4))
  expect_equal(stats::coef(stats::lm(b ~ a, data = x))[["a"]], 4)
  expect_identical(sort(x)$a, c(1, 2, 3))
  skip_if_not_installed("data.table")
  expect_identical(
    info(data.table::as.data.table),
    c(name = "as.data.table", package = "data.table")
  )
})


test_that("the text of a generic is styled in every output type and wraps at the width", {
  ansi <- format(r8map, output_type = "ansi")
  expect_true(any(grepl("\033[", ansi, fixed = TRUE)))
  html <- paste(format(r8map, output_type = "html"), collapse = "\n")
  expect_match(html, "<span", fixed = TRUE)
  expect_identical(
    format(r8map)[1:3],
    c(
      "<r8 generic R8::r8map>",
      "r8map(x, f, columns = NULL, by = NULL, args = NULL, n_threads = NULL,",
      "      verbosity = 1L)"
    )
  )
  declare_in("genwrap", {
    many <- generic("many", params(x))
    for (k in c(
      "a_long_class",
      "b_long_class",
      "c_long_class",
      "d_long_class"
    )) {
      implement(many, k) <- function(x) 1
    }
    op <- options(width = 40L)
    on.exit(options(op), add = TRUE)
    lines <- format(many)
    expect_true(all(nchar(lines) <= 40L))
    expect_identical(
      lines[4:6],
      c(
        "Methods (4):",
        "  a_long_class, b_long_class,",
        "  c_long_class, d_long_class"
      )
    )
  })
})
