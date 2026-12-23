# test-124-generic.R
# ::R8::
# 2026- EDG rtemis.org

# Generics and methods in the style of R: generic(), implement() <-, and
# r8method().
#
# spec: R8/class-system#generics-and-methods-in-r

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
  expect_error(describe(1), class = "r8_error_method_missing")
  ir <- R8:::r8_trait_ir("gen1::describe")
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
      class = "r8_error_generic_name_invalid"
    )
  }
  expect_error(
    declare_in("gen3", generic("default", params(x))),
    class = "r8_error_declaration_failed"
  )
  expect_error(
    declare_in("gen3", generic("g", params("..."))),
    class = "r8_error_params_first_not_name"
  )
  expect_error(
    declare_in("gen3", generic("g", params(x, x))),
    class = "r8_error_param_declared_twice"
  )
  expect_error(
    declare_in("gen3", generic("summary", params(object))),
    class = "r8_error_generic_exists"
  )
  expect_error(
    declare_in("gen3", generic("nrow", params(x))),
    class = "r8_error_generic_name_taken"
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
    class = "r8_error_s3_method_orphan"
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
  refuse(try_impl(`$`), "implement_generic_refused")
  refuse(try_impl(`[[<-`), "implement_generic_refused")
  refuse(try_impl(`==`), "implement_generic_refused")
  refuse(try_impl(`<`), "implement_generic_refused")
  refuse(try_impl(`+`), "implement_generic_refused")
  refuse(try_impl(Ops), "implement_generic_refused")
  refuse(try_impl(nrow), "implement_follows_dim")
  refuse(try_impl(r8convert), "implement_generic_convert")
  refuse(try_impl(r8converter), "implement_generic_convert")
  refuse(try_impl(function(x) x), "implement_not_generic")
  refuse(try_impl(methods::show), "implement_generic_s4")
  refuse(try_impl(1), "implement_generic_invalid")
})


test_that("implement() reads what each function belongs to", {
  GBM <- gbm_types("gen10")[["GBM"]]
  # What implement(g, GBM) declares, for a method of the generic's formals.
  target <- function(g) {
    generic <- observed_generic(g)
    own <- generic[["formals"]] %||% "x"
    declared <- unwrap(r8_implement(list(
      converter = FALSE,
      generic = generic,
      types = list(GBM),
      positions = TRUE,
      returns = FALSE,
      impl = list(
        formals = own,
        defaults = rep(NA_character_, length(own)),
        calls_arg = logical(length(own))
      ),
      namespace = list(ns = "gen10", package = "")
    )))
    declared[setdiff(names(declared), c("kind", "type_name"))]
  }
  trait <- function(trait_name, method) {
    list(trait_name = trait_name, method = method)
  }
  expect_identical(target(format), trait("R8::Display", "format"))
  expect_identical(target(format_line), trait("R8::Display", "format_line"))
  expect_identical(target(utils::str), trait("R8::Debug", "str"))
  expect_identical(target(dim), trait("R8::Shape", "dim"))
  expect_identical(target(print), trait("R8::Print", "print"))
  describe <- declare_in("gentarget", generic("describe", params(x)))
  expect_identical(
    target(describe),
    trait("gentarget::describe", "describe")
  )
  expect_identical(target(sort), list(name = "sort", package = "base"))
  expect_identical(target(length), list(name = "length", package = "base"))
  own <- function(x) UseMethod("own")
  environment(own) <- globalenv()
  expect_identical(target(own), list(name = "own", package = ""))
  # Each function that R8 knows has its number.
  known <- r8_known_functions()
  functions <- Map(
    function(package, name) get(name, envir = asNamespace(package)),
    known[["package"]],
    known[["name"]]
  )
  expect_identical(
    unname(lapply(functions, known_function)),
    as.list(seq_along(functions))
  )
  s4 <- new.env()
  suppressMessages({
    methods::setGeneric("nrow", function(x) standardGeneric("nrow"), where = s4)
    methods::setGeneric("ncol", function(x) standardGeneric("ncol"), where = s4)
  })
  gone <- describe
  attr(gone, "r8_trait") <- "gentarget::gone"
  # What a function gives, or the code of its refusal; `r8method()` reads the
  # same target.
  gives <- function(g) {
    code <- function(e) sub("^r8_error_", "", class(e)[[1L]])
    out <- tryCatch(target(g), error = code)
    read <- tryCatch(
      unwrap(r8_generic_target(observed_generic(g), "gen10::GBM"))[-1L],
      error = code
    )
    expect_identical(read, out)
    out
  }
  expect_identical(
    unname(lapply(functions, gives)),
    c(
      list(
        trait("R8::Display", "format"),
        trait("R8::Display", "format_line"),
        trait("R8::Debug", "str"),
        trait("R8::Shape", "dim"),
        trait("R8::Print", "print")
      ),
      # Those that read, change, compare, or calculate with values, whose
      # groups the core's tests state.
      rep(list("implement_generic_refused"), 33L),
      rep(list("implement_generic_convert"), 2L),
      rep(list("implement_follows_dim"), 2L)
    )
  )
  s3 <- function(name) list(name = name, package = "base")
  expect_identical(gives(describe), trait("gentarget::describe", "describe"))
  expect_identical(gives(sort), s3("sort"))
  expect_identical(gives(summary), s3("summary"))
  expect_identical(gives(as.data.frame), s3("as.data.frame"))
  expect_identical(gives(length), s3("length"))
  expect_identical(gives(own), list(name = "own", package = ""))
  # An S4 generic of a known function's name is none that R8 knows.
  expect_identical(gives(s4[["nrow"]]), "implement_generic_s4")
  expect_identical(gives(s4[["ncol"]]), "implement_generic_s4")
  expect_identical(gives(methods::show), "implement_generic_s4")
  expect_identical(gives(function(x) x), "implement_not_generic")
  expect_identical(gives(1), "implement_generic_invalid")
  expect_identical(gives(NULL), "implement_generic_invalid")
  expect_identical(gives(gone), "generic_trait_unregistered")
  # A function that its package binds to another object, as trace() binds one.
  converter <- function(type) NULL
  local_mocked_bindings(r8converter = converter)
  expect_error(target(converter), class = "r8_error_implement_generic_convert")
  expect_error(target(`@<-`), class = "r8_error_implement_generic_refused")
  # `[` has no formals that R states.
  expect_null(observed_generic(`[`)[["formals"]])
  expect_identical(
    observed_generic(sort)[["formals"]],
    c("x", "decreasing", "...")
  )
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
      impl(Size, target = GBM, methods = list(size = function(x, ...) 1L)),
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
    format(r8map)[1:2],
    c(
      "<r8 generic R8::r8map>",
      "r8map(x, f, ..., by = NULL, args = NULL, n_threads = NULL, verbosity = 1L)"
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

test_that("a generic dispatches in the order of its parameters, with its stored defaults", {
  declare_in("bound2", {
    paired <- generic("paired", params(x, y), dispatch = c("y", "x"))
    expect_identical(attr(paired, "r8_dispatch"), c("x", "y"))
    scaled <- generic(
      "scaled",
      params(x, "*", by = arg(type_integer(), 2)),
      return_type = type_double()
    )
    expect_identical(formals(scaled)[["by"]], 2L)
    implement(scaled, "corebox") <- function(x, by) x[["n"]] * by
    box <- structure(list(n = 1.5), class = "corebox")
    expect_identical(scaled(box), 3)
    expect_identical(scaled(box, by = 4L), 6)
    expect_error(scaled(box, 4L), class = "r8_error_call_arguments_unmatched")
  })
})

test_that("a type has its own method of `[`", {
  # `[` states no formals, so that a method of any formals fits it.
  declare_in("bracket", {
    Track <- new_struct("Track", fields = list(at = type_vec(type_double())))
    implement(`[`, Track) <- function(x, i) x$at[i]
    track <- Track(at = c(1, 4, 9))
    expect_identical(track[2:3], c(4, 9))
    expect_error(
      implement(`[<-`, Track) <- function(x, i, value) x,
      class = "r8_error_implement_generic_refused"
    )
    # The value dispatched on needs a formal, and a refused method is not held.
    expect_error(
      implement(`[`, Track) <- function() 1,
      class = "r8_error_method_formals"
    )
    expect_identical(track[2:3], c(4, 9))
  })
})

test_that("a table type keeps R8's own method of `[`, by both routes", {
  declare_in("bracket2", {
    Visits <- new_table_type("Visits", columns = list(id = type_integer()))
    expect_error(
      implement(`[`, Visits) <- function(x, i, ...) 1,
      class = "r8_error_table_method_reserved"
    )
    Sliced <- new_trait(
      "Sliced",
      methods = list(`[` = trait_method(params(x, i)))
    )
    expect_error(
      impl(Sliced, target = Visits, methods = list(`[` = function(x, i) 1)),
      class = "r8_error_table_method_reserved"
    )
    visits <- Visits(id = 1:3)
    expect_true(r8equal(utils::head(visits, 2L), Visits(id = 1:2)))
  })
  # A table type that another process declared is registered on its first use.
  token <- r8_registry_save()
  Sent <- declare_in(
    "bracket3",
    new_table_type("Sent", columns = list(id = type_integer()))
  )
  r8_registry_restore(token)
  expect_false(r8_is_registered("bracket3::Sent"))
  expect_error(
    declare_in("bracket3", implement(`[`, Sent) <- function(x, i, ...) 1),
    class = "r8_error_table_method_reserved"
  )
  expect_true(r8_is_registered("bracket3::Sent"))
})

test_that("each part of a generic that does not read is refused", {
  declare_in("corerefused2", generic("level<-", params(x, value)))
  expect_refused(
    "corerefused2",
    list(
      generic_name_invalid = quote(generic("a.b", params(x))),
      generic_name_invalid = quote(generic(1, params(x))),
      declaration_failed = quote(generic("default", params(x))),
      params_invalid = quote(generic("g", "x")),
      replacement_generic_params = quote(generic("g<-", params(x))),
      generic_name_reserved = quote(generic("levels<-", params(x, value))),
      generic_exists = quote(generic("summary", params(object))),
      generic_name_taken = quote(generic("nrow", params(x))),
      generic_trait_taken = quote(generic("with_level", params(x))),
      dispatch_name_reserved = quote(generic("g", params(value))),
      unknown_dispatch_argument = quote(generic(
        "g",
        params(x),
        dispatch = "y"
      )),
      return_type_invalid = quote(generic(
        "g",
        params(x),
        return_type = "Other"
      )),
      not_rules = quote(generic("g", params(x), rules = 1)),
      declaration_failed = quote(generic(
        "g",
        params(x, n = arg(type_integer(), 1.5))
      )),
      declaration_failed = quote(generic(
        "g",
        params(x, n = arg(type_integer(), 0L)),
        rules = list(
          rule(n > 0L)
        )
      )),
      base_masked = quote({
        `if` <- function(...) NULL
        generic("g", params(x))
      })
    )
  )
  # The first refused part gives the refusal.
  expect_refused(
    "corerefused2",
    list(
      return_type_invalid = quote(
        generic("summary", params(object), return_type = "Other")
      ),
      not_rules = quote(
        generic("g", params(x, n = arg(type_integer(), 1.5)), rules = 1)
      ),
      description_invalid = quote(generic("g", params(x), description = 1))
    )
  )
})

test_that("a refused generic leaves its namespace free", {
  testthat::local_mocked_bindings(
    declaring_package = function(env) "pkgA",
    .package = "R8"
  )
  expect_error(
    declare_in("corefree", {
      `if` <- function(...) NULL
      generic("g", params(x))
    }),
    class = "r8_error_base_masked"
  )
  expect_identical(r8_namespace_owner("corefree"), "")
})

test_that("the core reads what a call of implement() declares", {
  parts <- declare_in("coreimpl", {
    list(A = new_struct("A"), g = generic("describe", params(x)))
  })
  # The value of the replacement is what the core gives.
  reads <- function(call) {
    built_in_core(
      "coreimpl",
      substitute(
        {
          g <- G
          A <- TYPE
          describe <- g
          CALL
          describe
        },
        list(G = parts[["g"]], TYPE = parts[["A"]], CALL = call)
      )
    )
  }
  expect_identical(
    reads(quote(implement(describe, A) <- function(x) 1)),
    list(kind = "trait", trait_name = "coreimpl::describe", method = "describe")
  )
  s3 <- function(generic, method) {
    reads(substitute(
      {
        describe <- Generic
        implement(describe, A) <- M
      },
      list(Generic = generic, M = method)
    ))
  }
  expect_identical(
    s3(quote(summary), quote(function(object, ...) 1)),
    list(
      kind = "s3",
      name = "summary",
      package = "base",
      type_name = "coreimpl::A"
    )
  )
  # `[` states no formals, so that a method of any fits it.
  expect_identical(
    s3(quote(base::`[`), quote(function(x, i) x))[["name"]],
    "["
  )
  expect_identical(
    s3(quote(r8converter(A)), quote(function(x) x)),
    list(kind = "conversion")
  )
})

test_that("the core refuses each call of implement() under its code", {
  A <- declare_in("coreimpl2", new_struct("A"))
  calls <- list(
    dispatched_position_null = quote(
      implement(g, NULL) <- function(object, ...) 1
    ),
    implement_type_invalid = quote(
      implement(g, list()) <- function(object, ...) 1
    ),
    method_other_system = quote(
      implement(g, "data.frame") <- function(object, ...) 1
    ),
    s3_method_types = quote(implement(g, A, A) <- function(object, ...) 1),
    s3_method_types = quote(
      implement(g, object = A) <- function(object, ...) 1
    ),
    method_formals = quote(implement(g, A) <- function(x, ...) 1),
    method_not_function = quote(implement(g, A) <- 1),
    method_return_type = quote(
      implement(g, A, return_type = "Self") <- function(object, ...) 1
    )
  )
  others <- lapply(
    alist(
      implement_generic_invalid = 1,
      implement_follows_dim = nrow,
      method_formals = sum,
      implement_generic_convert = r8convert,
      implement_generic_s4 = methods::show,
      implement_generic_refused = `$`,
      implement_not_generic = function(x) x
    ),
    function(g) {
      substitute(
        {
          g <- G
          implement(g, A) <- function(x) 1
        },
        list(G = g)
      )
    }
  )
  calls <- lapply(calls, function(call) {
    substitute(
      {
        A <- TYPE
        g <- summary
        CALL
      },
      list(TYPE = A, CALL = call)
    )
  })
  others <- lapply(others, function(call) {
    substitute(
      {
        A <- TYPE
        CALL
      },
      list(TYPE = A, CALL = call)
    )
  })
  expect_refused("coreimpl2", c(calls, others))
  # A method that is no function, for a generic that states no formals, and
  # two types for an object that is no generic.
  others_refused <- lapply(
    alist(
      method_not_function = {
        g <- `[`
        implement(g, A) <- 1
      },
      method_param_typed = {
        g <- `[`
        implement(g, A) <- function(x, i = arg(type_integer())) x
      },
      implement_generic_invalid = {
        g <- 1
        implement(g, A, A) <- function(x) 1
      }
    ),
    function(call) {
      substitute(
        {
          A <- TYPE
          CALL
        },
        list(TYPE = A, CALL = call)
      )
    }
  )
  expect_refused("coreimpl2", others_refused)
  # A method for the type of another namespace.
  names(calls)[[6L]] <- "s3_method_orphan"
  expect_refused("coreimpl3", calls[6L])
})
