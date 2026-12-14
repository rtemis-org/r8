# helper-conformance.R
# ::R8::
# 2026- EDG rtemis.org

# The provider of the conformance tests: the type `Probe`, the impls of
# R8's standard traits for it, and the kinds of test the run supports, chosen
# by `getOption("r8.conformance")`. "rust" takes `pkgr::Probe`, declared
# and implemented in Rust in the test package r8pkgR; any other value
# declares the same type, with impls of the same results, in R in the
# namespace `conf`. test-conformance.R runs this directory with the R
# provider, and test-packages.R with the Rust-stored one.
# spec: R8/class-system#conformance-tests

# Evaluates `expr` with the option `r8.namespace` set to `ns`, outside any
# package namespace, with the caller's variables visible.
declare_in <- function(ns, expr) {
  op <- options(r8.namespace = ns)
  on.exit(options(op))
  env <- list2env(
    as.list(parent.frame()),
    envir = new.env(parent = globalenv())
  )
  eval(substitute(expr), envir = env)
}

# `pkgr::Probe` declared in R, in the namespace `conf`: the declaration
# that r8document_rust() writes for r8pkgR, without `storage = "rust"`; and
# `conf::Every`, a field of each type that has no Rust field type. Its
# impls give the results of r8pkgR's Rust impls.
conformance_r_types <- function() {
  declare_in("conf", {
    Probe <- new_struct(
      "Probe",
      fields = list(
        ratio = field(
          type_double(min = 0, max = 1),
          description = "A fraction."
        ),
        count = field(
          type_integer(min = 1L),
          default = 10L,
          description = "A count."
        ),
        flag = field(type_logical(), description = "A flag."),
        label = field(
          type_character(pattern = "^[a-z]+$"),
          description = "A lowercase label."
        ),
        seed = field(
          type_option(type_integer()),
          description = "An optional seed."
        ),
        weights = field(type_vec(type_double()), description = "Weights."),
        index = field(type_vec(type_integer()), description = "Case indices."),
        bytes = field(type_raw(), description = "Bytes."),
        mask = field(type_vec(type_logical()), description = "A mask.")
      ),
      description = "A field of every Rust field type, with constraints, a default, and rules.",
      version = 1L,
      rules = list(
        rule(
          seed < count,
          when = json_ir('{"!":[{"is_null":[{"val":["seed"]}]}]}'),
          description = "The seed is below the count.",
          id = "seed_below_count"
        ),
        rule(
          json_ir(
            '{"===":[{"length":[{"val":["weights"]}]},{"length":[{"val":["index"]}]}]}'
          ),
          description = "There is one weight per index.",
          id = "weights_match_index"
        )
      )
    )
    impl(
      Display,
      target = Probe,
      methods = list(format = function(x, ...) {
        sprintf("Probe %s (%d)", x$label, x$count)
      })
    )
    impl(
      PartialOrd,
      target = Probe,
      methods = list(partial_cmp = function(x, y) {
        if (!inherits(y, "conf::Probe")) {
          return(NA_integer_)
        }
        as.integer(sign(x$ratio - y$ratio))
      })
    )
    impl(
      Shape,
      target = Probe,
      methods = list(dim = function(x) c(length(x$index), 2L))
    )
    Every <- new_struct(
      "Every",
      fields = list(
        level = type_factor(levels = c("lo", "hi")),
        day = type_date(),
        at = type_posixct(zone = "UTC"),
        m = type_matrix(type = type_double()),
        tb = type_table(columns = list(id = type_character())),
        map = type_btree_map(type_double()),
        doc = type_semi_structured()
      )
    )
    list(Probe = Probe, Every = Every)
  })
}

# The type, its namespace, the kinds of test the run supports, and the code
# a worker runs before it reads a value.
conformance_provider <- function() {
  if (identical(getOption("r8.conformance"), "rust")) {
    return(list(
      Probe = getExportedValue("r8pkgR", "Probe"),
      namespace = "pkgr",
      supports = "workers",
      worker_setup = "library(r8pkgR)"
    ))
  }
  types <- conformance_r_types()
  list(
    Probe = types[["Probe"]],
    Every = types[["Every"]],
    namespace = "conf",
    supports = "every_field_type"
  )
}

# Skips a test that needs a kind the provider does not support.
skip_unless <- function(p, kind) {
  if (!kind %in% p[["supports"]]) {
    testthat::skip(paste0("the provider does not support `", kind, "`"))
  }
}

# The arguments of a valid `Probe`; an argument given as NULL is omitted.
probe_args <- function(...) {
  utils::modifyList(
    list(
      ratio = 0.5,
      count = 3L,
      flag = TRUE,
      label = "abc",
      seed = 1L,
      weights = c(0.5, 1.5),
      index = c(1L, 2L),
      bytes = as.raw(1:3),
      mask = c(TRUE, FALSE)
    ),
    list(...)
  )
}

# A `Probe` value of the provider.
conform_value <- function(p, ...) {
  do.call(p[["Probe"]], probe_args(...))
}
