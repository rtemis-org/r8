# test-152-rust-impls.R
# ::R8::
# 2026- EDG rtemis.org

# Methods written in Rust, called from R.

test_that("types and impls in Rust register, dispatch, persist, and cross workers", {
  skip_if(
    !nzchar(Sys.getenv("R8_PACKAGE_TESTS")),
    "set R8_PACKAGE_TESTS to install the test packages"
  )
  skip_without_oracle()
  skip_if_not_installed("mirai")
  skip_if_not_installed("future")
  lib <- install_test_packages()
  out <- run_r(
    lib,
    c(
      "suppressPackageStartupMessages(library(r8pkgR))",
      VECTORS,
      "x <- c(3, 4)",
      "s <- Signal(name = 'a', values = x)",
      "cat('rust_stored', rust_stored(s), identical(attr(Signal, 'r8_storage'), 'rust'), '\\n')",
      "cat('fields', s$name, s$values, '\\n')",
      "cat('magnitude', magnitude(s), '\\n')",
      "cat('ratio', ratio(s, 2), '\\n')",
      "e <- tryCatch(ratio(s, 0), error = identity)",
      "cat('error', inherits(e, 'r8_compiled_error') && inherits(e, 'r8_error'), e$code, deparse1(conditionCall(e)), '\\n')",
      "e <- tryCatch(sapply(list(s), ratio, by = 0), error = identity)",
      "cat('call', deparse1(conditionCall(e)), '\\n')",
      "cat('display', format(s), '\\n')",
      "a <- Signal(name = 'a', values = c(0, 0)); b <- Signal(name = 'b', values = c(3, 4))",
      "rn <- r_stored(b)",
      "l <- as.list(s)",
      "cat('as_list', identical(l, list(name = 'a', values = x)), vector_representation(l), identical(s['values'], list(values = x)), lengths(lapply(s, as.vector)), '\\n')",
      "e <- tryCatch(s['value'], r8_value_error = conditionMessage)",
      "cat('unknown', grepl('one of the fields `name` or `values`', e, fixed = TRUE), '\\n')",
      "e <- tryCatch(distance(a, 1), r8_argument_error = conditionMessage)",
      "cat('distance', distance(a, b), distance(a, rn), grepl('`y` [', e, fixed = TRUE) && grepl('`pkgr::Signal`', e, fixed = TRUE), '\\n')",
      "r <- R8::r8from_json(Signal, R8::r8to_json(s))",
      "cat('json', R8::r8equal(r, s), '\\n')",
      "u <- unserialize(serialize(s, NULL))",
      "cat('serialize', R8::r8equal(u, s), '\\n')",
      "mirai::daemons(1)",
      "m <- mirai::mirai({ library(r8pkgR); list(magnitude(s), Signal(name = 'w', values = s$values * 2)) }, s = s)[]",
      "cat('mirai', m[[1]], m[[2]]$name, m[[2]]$values, '\\n')",
      "invisible(mirai::daemons(0))",
      "future::plan(future::multisession, workers = 1)",
      "f <- future::value(future::future({ library(r8pkgR); Signal(name = 'f', values = s$values + 1) }, globals = list(s = s)))",
      "cat('future', f$name, f$values, '\\n')",
      "future::plan(future::sequential)"
    )
  )
  info <- paste(out, collapse = "\n")
  expect_true("rust_stored TRUE TRUE " %in% out, info = info)
  expect_true("fields a 3 4 " %in% out, info = info)
  expect_true("magnitude 5 " %in% out, info = info)
  expect_true("ratio 1.5 " %in% out, info = info)
  # The error of a compiled method reports the generic's call.
  # An error of a compiled method is classed, with its code.
  expect_true("error TRUE zero_divisor ratio(s, 0) " %in% out, info = info)
  expect_true("call FUN(X[[i]], ...) " %in% out, info = info)
  expect_true("display Signal a (2 values) " %in% out, info = info)
  # The fields of a Rust-stored value, as an ordinary list.
  expect_true("as_list TRUE plain TRUE 1 2 " %in% out, info = info)
  expect_true("unknown TRUE " %in% out, info = info)
  # A `&Signal` parameter takes a Rust-stored value or an R-stored one; the
  # trait types it, so R8 refuses another object before the method runs.
  expect_true("distance 5 5 TRUE " %in% out, info = info)
  expect_true("json TRUE " %in% out, info = info)
  expect_true("serialize TRUE " %in% out, info = info)
  expect_true("mirai 5 w 6 8 " %in% out, info = info)
  expect_true("future f 4 5 " %in% out, info = info)
  # R/r8-types.R is current with the Rust declarations, and a stale copy is
  # detected and regenerated.
  pkg <- built_package("r8pkgR")
  out <- run_r(
    lib,
    sprintf(
      "R8::r8document_rust(path = %s, check = TRUE); cat('current\\n')",
      deparse(normalizePath(pkg))
    )
  )
  expect_true("current" %in% out, info = paste(out, collapse = "\n"))
  # A constant that R's source cannot spell refuses the generation before it
  # reads the document: the refusal of the core's check for a document whose
  # rule holds a nested array (`ir::check_r_source()`), raised by R.
  out <- run_r(
    lib,
    c(
      sprintf("p <- %s", deparse(normalizePath(pkg))),
      "facts <- list(q = 'r8pkgR::Interval', at = '/rules/0/invariant/in/1', constant = '[[1, 2], 3]', cause = 'an array that holds an array')",
      "refused <- structure(list(record = R8:::r8_message('rule_constant_unspellable', facts, 'error')), class = 'r8_refused')",
      "e <- testthat::with_mocked_bindings(tryCatch(R8::r8document_rust(path = p, check = TRUE), error = identity), r8_exports_unspellable = function(ptr, ns) refused, .package = 'R8')",
      "cat('unspellable', inherits(e, 'r8_error_rule_constant_unspellable'), '\\n')"
    )
  )
  expect_true("unspellable TRUE " %in% out, info = paste(out, collapse = "\n"))
  copy <- tempfile("r8pkgR")
  dir.create(file.path(copy, "R"), recursive = TRUE)
  dir.create(file.path(copy, "src"))
  file.copy(file.path(pkg, "DESCRIPTION"), copy)
  file.copy(file.path(pkg, "src", "r8pkgR.so"), file.path(copy, "src"))
  generated <- readLines(file.path(pkg, "R", "r8-types.R"))
  writeLines(
    sub("storage = \"rust\"", "storage = \"r\"", generated),
    file.path(copy, "R", "r8-types.R")
  )
  out <- run_r(
    lib,
    c(
      sprintf("p <- %s", deparse(copy)),
      "e <- tryCatch(R8::r8document_rust(path = p, check = TRUE), error = function(e) conditionMessage(e))",
      "cat('stale', grepl('differs from the declarations', e), '\\n')",
      "R8::r8document_rust(path = p)",
      "cat('written\\n')"
    )
  )
  expect_true("stale TRUE " %in% out, info = paste(out, collapse = "\n"))
  expect_true(R8:::same_code(
    readLines(file.path(copy, "R", "r8-types.R")),
    generated
  ))
})

test_that("Rust-stored structs extend one another, and compiled impls apply to descendants", {
  skip_if(
    !nzchar(Sys.getenv("R8_PACKAGE_TESTS")),
    "set R8_PACKAGE_TESTS to install the test packages"
  )
  skip_if_not_installed("mirai")
  lib <- install_test_packages()
  rds <- tempfile(fileext = ".rds")
  out <- run_r(
    lib,
    c(
      "suppressPackageStartupMessages({ library(R8); library(r8pkgR) })",
      "say <- function(...) cat(..., '\\n')",
      "msg <- function(x) tryCatch(x, error = function(e) conditionMessage(e))",
      VECTORS,
      "stored <- function(x, t) rust_stored(x) && class(x)[1L] == paste0('pkgr::', t)",
      "s <- Strip(hi = 4, label = 's', weights = c(1, 2, 3))",
      "b <- Band(label = 'b', weights = c(1, 2))",
      "say('class', class(s))",
      "say('inherits', inherits(s, Strip), inherits(s, Interval), inherits(b, Strip), inherits(b, Interval), inherits(s, Signal))",
      "say('stored', stored(s, 'Strip'), stored(b, 'Band'))",
      "say('fields', s$lo, s$hi, is.na(s$unit), s$label, s$weights, s$number)",
      "say('defaults', b$lo, b$hi, b$unit)",
      "e <- msg(Band(lo = 2, label = '', weights = 1))",
      "say('rules', grepl('rule `ordered`', e, fixed = TRUE), grepl('rule `labeled`', e, fixed = TRUE))",
      "b2 <- b; b2$lo <- 0.25; b2$label <- 'c'",
      "say('write', b2$lo, b2$label, b2$weights, b$lo, b$label)",
      "say('rule_on_write', grepl('rule `ordered`', msg(b2$hi <- -1), fixed = TRUE))",
      "weights <- b$weights; b3 <- b; b3[c('lo', 'hi', 'label')] <- list(5, 9, 'd')",
      "say('several', stored(b3, 'Band'), b3$lo, b3$hi, b3$label, identical(b3$weights, weights), b$lo, b$hi, b$label)",
      "e <- msg(b3[c('lo', 'hi')] <- list(9, 1))",
      "say('several_rule', grepl('rule `ordered`', e, fixed = TRUE), grepl('from `x[c(\"lo\", \"hi\")] <- value`', e, fixed = TRUE), b3$lo)",
      "say('width', width(s), width(b), width(Interval(lo = 1, hi = 3)))",
      "say('again', width(s), width(b))",
      "say('total', total(b), total(s))",
      "say('not_up', grepl('[method_missing]', msg(total(Interval(lo = 1))), fixed = TRUE))",
      "x <- middle(s)",
      "say('middle', class(x)[1], x$lo, x$hi)",
      "x <- shifted(s, 1); y <- shifted(b, 1); z <- shifted(Interval(lo = 1, hi = 3), 1)",
      "say('shifted', class(x)[1], x$lo, x$hi, x$label, x$weights, x$number, class(y)[1], y$lo, y$label, class(z)[1], z$lo)",
      "say('stored', stored(x, 'Strip'), stored(y, 'Band'), stored(z, 'Interval'), grepl('[not_finite]', msg(shifted(s, Inf)), fixed = TRUE))",
      "say('made', grepl('[not_finite]', msg(shifted(Interval(lo = 1e308, hi = 1.5e308), 1.5e308)), fixed = TRUE))",
      "no <- function(y) grepl('^`y` must be .*[.] [[]value_problems_argument[]]', msg(overlap(s, y)))",
      "say('argument', overlap(s, Interval(lo = 1, hi = 9)), no(s), no(1), grepl('`y` is required. [value_problems_argument]', msg(overlap(s, NULL)), fixed = TRUE))",
      "say('format', format(s))",
      "say('other', grepl('`x`: The object is a value of `pkgr::Signal`; the compiled code reads a value of `pkgr::Interval`. [type_mismatch]', msg(r8method(width, Interval)(Signal(name = 'a', values = 1))), fixed = TRUE))",
      "u <- r8upcast(s, Interval); v <- r8upcast(s, Band)",
      "say('upcast', class(u)[1], stored(u, 'Interval'), u$hi, class(v)[1], stored(v, 'Band'), v$weights, v$label)",
      "say('convert', class(r8convert(s, Interval))[1], grepl('not an ancestor', msg(r8upcast(u, Band))))",
      "say('equal', r8equal(v, Band(lo = 0, hi = 4, unit = NA, label = 's', weights = c(1, 2, 3))))",
      "j <- r8from_json(Strip, r8to_json(s))",
      "say('json', stored(j, 'Strip'), r8equal(j, s), shares(s), shares(j))",
      "w <- unserialize(serialize(s, NULL))",
      "say('serialize', stored(w, 'Strip'), r8equal(w, s), width(w))",
      "w <- r_stored(s)",
      "say('r_stored', stored(w, 'Strip'), width(w), total(w), stored(r8upcast(w, Band), 'Band'))",
      sprintf("saveRDS(s, %s)", deparse(rds)),
      "mirai::daemons(1)",
      "m <- mirai::mirai({ library(r8pkgR); list(width(s), total(s), class(R8::r8upcast(s, Band))[1]) }, s = s)[]",
      "say('mirai', unlist(m))",
      "invisible(mirai::daemons(0))"
    )
  )
  info <- paste(out, collapse = "\n")
  expect_true(
    "class pkgr::Strip pkgr::Band pkgr::Interval r8_value " %in% out,
    info = info
  )
  expect_true("stored TRUE TRUE " %in% out, info = info)
  expect_true("inherits TRUE TRUE FALSE TRUE FALSE " %in% out, info = info)
  expect_true("fields 0 4 TRUE s 1 2 3 1 " %in% out, info = info)
  expect_true("defaults 0 1 cm " %in% out, info = info)
  expect_true("rules TRUE TRUE " %in% out, info = info)
  expect_true("write 0.25 c 1 2 0 b " %in% out, info = info)
  expect_true("rule_on_write TRUE " %in% out, info = info)
  expect_true("several TRUE 5 9 d TRUE 0 1 b " %in% out, info = info)
  expect_true("several_rule TRUE TRUE 5 " %in% out, info = info)
  # The impl for Interval applies to its descendants, at a first and a later call.
  expect_true("width 4 1 2 " %in% out, info = info)
  expect_true("again 4 1 " %in% out, info = info)
  # The R impl for Strip continues to the compiled impl for Band.
  expect_true("total 3 7 " %in% out, info = info)
  expect_true("not_up TRUE " %in% out, info = info)
  # An impl for the parent returns the parent; an impl for each type, written
  # once over the parent's interface trait, returns the type; a `&Interval`
  # parameter takes an Interval exactly.
  expect_true("middle pkgr::Interval 1 3 " %in% out, info = info)
  expect_true(
    "shifted pkgr::Strip 1 5 s 1 2 3 1 pkgr::Band 1 b pkgr::Interval 2 " %in%
      out,
    info = info
  )
  expect_true("stored TRUE TRUE TRUE TRUE " %in% out, info = info)
  # A value that Rust code makes is validated by its type: here a sum that
  # overflows to Inf, which a double field does not admit.
  expect_true("made TRUE " %in% out, info = info)
  expect_true("argument 3 TRUE TRUE TRUE " %in% out, info = info)
  expect_true("format [0, 4] " %in% out, info = info)
  expect_true("other TRUE " %in% out, info = info)
  expect_true(
    "upcast pkgr::Interval TRUE 4 pkgr::Band TRUE 1 2 3 s " %in% out,
    info = info
  )
  expect_true("convert pkgr::Interval TRUE " %in% out, info = info)
  expect_true("equal TRUE " %in% out, info = info)
  # A clone of a Buffer, borrowed from R or owned by Rust, shares its memory.
  expect_true("json TRUE TRUE TRUE TRUE " %in% out, info = info)
  expect_true("serialize TRUE TRUE 4 " %in% out, info = info)
  # A value read back as R-stored takes the same impls.
  expect_true("r_stored FALSE 4 7 TRUE " %in% out, info = info)
  expect_true("mirai 4 7 pkgr::Band " %in% out, info = info)
  # A state is lent to the compiled code that built it, and no other.
  out <- run_r(
    lib,
    c(
      "suppressPackageStartupMessages({ library(R8); library(r8pkgR) })",
      "say <- function(...) cat(..., '\\n')",
      "lend <- r8pkgAbi:::lend; wrap <- r8pkgAbi:::wrap",
      "c1 <- Signal(name = 'a', values = 1)",
      sprintf("s <- readRDS(%s)", deparse(rds)),
      "say('exact', lend(s, 'pkgr::Strip'), lend(s, 'pkgr::Band'), lend(c1, 'pkgr::Strip'), lend(1, 'pkgr::Strip'))",
      "say('upcast', lend(s, 'pkgr::Band', TRUE), lend(s, 'pkgr::Interval', TRUE), lend(s, 'pkgr::Signal', TRUE))",
      "say('r_stored', lend(r_stored(c1), 'pkgr::Signal'))",
      "m <- r8pkgAbi:::lend_message",
      "say('lend_message', m(1, 'pkgr::Strip'), '|', m(c1, 'pkgr::Strip'), '|', m(c1, 'pkgr::Interval', TRUE))",
      "variant <- function(x) .Call('r8pkgr_variant', x, PACKAGE = 'r8pkgR')",
      "say('variant', variant(Resampler@KFold(k = 3L, seed = 1L)), '|', variant(c1), '|', variant(1))",
      "double <- function(x) .Call('r8pkgr_double', x, PACKAGE = 'r8pkgR'); doubles <- function(x) .Call('r8pkgr_doubles', x, PACKAGE = 'r8pkgR')",
      "say('read', double(1), double(c(1, 2)), '|', double('a'), '|', doubles(c(1, 2)), doubles('a'))",
      "read <- function(x, form) .Call('r8pkgr_read', x, form, PACKAGE = 'r8pkgR')",
      "bad <- rawToChar(as.raw(c(0x61, 0xff))); Encoding(bad) <- 'UTF-8'",
      "say('na', read(NA, 'logical'), '|', read(NA_character_, 'string'))",
      "say('na_arg', read(NA_integer_, 'double'), '|', read(NA_real_, 'double'), '|', read(c(TRUE, NA), 'logicals'), '|', read(NA_character_, 'text'), '|', read(bad, 'text'))",
      "say('pin', r8pkgAbi:::pin(raw(4)))",
      "# A record of a function, after the types that it names, is refused whole.",
      "rec <- attr(new_function('pinned', function() NULL, return_type = Strip), 'r8_record')",
      "say('mixed', r8pkgAbi:::pin(rec))",
      "say('wrap', wrap('pkgr::Signal'), wrap('pkgr::None'))"
    )
  )
  info <- paste(out, collapse = "\n")
  expect_true(
    "exact declaration_not_pinned type_mismatch type_mismatch type_mismatch " %in%
      out,
    info = info
  )
  expect_true(
    "upcast declaration_not_pinned declaration_not_pinned type_mismatch " %in%
      out,
    info = info
  )
  expect_true("r_stored declaration_not_pinned " %in% out, info = info)
  expect_true(
    "variant KFold | value_without_variant The value of `pkgr::Signal` names no variant; `r_variant()` reads the variant of a value of an enum. | type_mismatch The object is not an R8 value. " %in%
      out,
    info = info
  )
  expect_true(
    paste(
      "read read type_mismatch The compiled code reads an R vector of type `double` and length 1; it received an object of type `double` and length 2. |",
      "type_mismatch The compiled code reads an R vector of type `double` and length 1; it received an object of type `character` and length 1. |",
      "read type_mismatch `x`: The compiled code reads an R vector of type `double`; it received an object of type `character`. "
    ) %in%
      out,
    info = info
  )
  na <- "The compiled code reads an R value of type `%s` that is not NA; it received NA."
  expect_true(
    paste(
      "na na_value",
      sprintf(na, "logical"),
      "| na_value",
      sprintf(na, "character"),
      ""
    ) %in%
      out,
    info = info
  )
  expect_true(
    paste(
      "na_arg na_value `x`:",
      sprintf(na, "integer"),
      "| na_value `x`:",
      sprintf(na, "double"),
      "| na_value `x`: The compiled code reads an R vector of type `logical` without NA; it holds NA.",
      "| na_value `x`:",
      sprintf(na, "character"),
      "| string_not_utf8 `x`: The compiled code reads an R string that R marks as UTF-8; its bytes are not UTF-8 from byte 1. "
    ) %in%
      out,
    info = info
  )
  expect_true(
    paste(
      "lend_message `R8Api.value_state` received an object that is not an R8 value; it lends the state of a `pkgr::Strip` |",
      "`R8Api.value_state` received a value of `pkgr::Signal`; it lends the state of a `pkgr::Strip` |",
      "`R8Api.upcast_state` received a value of `pkgr::Signal`; it lends the state of a `pkgr::Interval` "
    ) %in%
      out,
    info = info
  )
  expect_true("wrap codec_other_module codec_missing " %in% out, info = info)
  expect_true("pin record_format " %in% out, info = info)
  expect_true("mixed record_entry_not_type " %in% out, info = info)
  # A child whose R declaration declares the same fields without `extends`
  # has the same declaration hash, and is reported.
  pkg <- built_package("r8pkgR")
  copy <- tempfile("r8pkgR")
  dir.create(file.path(copy, "R"), recursive = TRUE)
  file.copy(file.path(pkg, "R", "r8-types.R"), file.path(copy, "R"))
  out <- run_r(
    lib,
    c(
      sprintf(
        "dyn.load(%s)",
        deparse(normalizePath(file.path(pkg, "src", "r8pkgR.so")))
      ),
      "library(R8)",
      "ptr <- .Call(R8:::.r8_native[['exports']], 'r8pkgR')",
      "op <- options(r8.namespace = 'pkgr')",
      sprintf("source('%s')", file.path(copy, "R", "r8-types.R")),
      "flat <- R8:::r8_type_ir('pkgr::Strip')",
      "st <- function() { x <- R8:::r8_exports_compare(ptr, 'pkgr'); x$status[x$type_name == 'pkgr::Strip'] }",
      "cat('before', st(), '\\n')",
      "Strip <- new_struct('Strip', fields = list(",
      "  lo = field(type_double(), default = 0, description = 'The lower end.'),",
      "  hi = field(type_double(), default = 1, description = 'The upper end.'),",
      "  unit = field(type_character(na = TRUE), description = 'The unit of the ends.'),",
      "  label = field(type_character(), description = 'The label.'),",
      "  weights = field(type_vec(type_double()), description = 'The weights.'),",
      "  number = field(type_integer(min = 1L), default = 1L, description = 'The number.')),",
      "  description = 'A numbered band without a default unit.',",
      "  rules = list(rule(lo <= hi, id = 'ordered'), rule(label != '', id = 'labeled')), storage = 'rust')",
      "cat('flat', st(), '\\n')"
    )
  )
  info <- paste(out, collapse = "\n")
  expect_true("before same " %in% out, info = info)
  expect_true("flat differs " %in% out, info = info)
})

test_that("compiled impls dispatch on several arguments, replace, and convert", {
  skip_if(
    !nzchar(Sys.getenv("R8_PACKAGE_TESTS")),
    "set R8_PACKAGE_TESTS to install the test packages"
  )
  skip_if_not_installed("mirai")
  lib <- install_test_packages()
  out <- run_r(
    lib,
    c(
      "suppressPackageStartupMessages({ library(R8); library(r8pkgR); library(r8pkgS) })",
      "say <- function(...) cat(..., '\\n')",
      "cls <- function(x) tryCatch({ x; 'none' }, error = function(e) class(e)[1])",
      "msg <- function(x) tryCatch(x, error = function(e) conditionMessage(e))",
      "i <- Interval(lo = 1, hi = 2); b <- Band(label = 'b', weights = c(1, 5))",
      "s <- Strip(hi = 4, label = 's', weights = 3)",
      "g <- Signal(name = 'g', values = c(4, 2, 8)); t <- Tile(lo = 1, hi = 3, number = 7L)",
      # The nearest impl in each position, each value lent as its type.
      "say('pairs', meets(i, i, 1), '|', meets(i, b, 1), '|', meets(b, i, 1), '|', meets(s, s, 1))",
      "say('again', meets(i, i, 1), '|', meets(i, b, 1), '|', meets(b, i, 1), '|', meets(s, s, 1))",
      # Any value, an R one among them.
      "say('any', meets(g, 1, 2), '|', meets(g, NULL, 2), '|', meets(g, g, 2))",
      "say('none', cls(meets(i, 1, 2)), cls(meets(1, i, 2)))",
      # Another package's types, read by their fields, and its own.
      "say('other', meets(t, i, 1), '|', meets(t, s, 1), '|', meets(t, t, 1), '|', meets(i, t, 1))",
      "w <- r_stored(b)",
      "say('r_stored', meets(i, w, 1), '|', meets(w, i, 1))",
      "say('method', is.function(r8method(meets, Interval, Band)), r8method(meets, Interval, Interval)(i, i, 3))",
      "say('ambiguities', nrow(r8ambiguities(meets)))",
      # A replacement method of a family keeps the type; one of a parent does
      # not serve a child.
      "label(b) <- 'new'; label(s) <- 'strip'",
      "say('replace', class(b)[1], b$label, b$weights, class(s)[1], s$label, s$number)",
      "upper(i) <- 9",
      "say('upper', i$hi, cls(upper(b) <- 9), grepl('[below_lo]', msg(upper(i) <- 0), fixed = TRUE))",
      "say('argument', cls(label(b) <- 1))",
      # A conversion, of a descendant too, and its error.
      "x <- r8convert(b, Signal)",
      "say('convert', format(r8convert(g, Interval)), format(Interval@from(g)), class(x)[1], x$name, x$values)",
      "say('child', format(r8convert(s, Signal)), cls(r8convert(i, Signal)))",
      "say('empty', grepl('[no_values]', msg(r8convert(Signal(name = 'e', values = numeric()), Interval)), fixed = TRUE))",
      # A compiled impl's line, and the core's where the impl gives `None`.
      "say('line', format_line(i), '|', startsWith(format_line(g), '<pkgr::Signal> name = \"g\"'), '|', R8:::obj_sum.r8_value(i), '|', startsWith(R8:::obj_sum.r8_value(g), 'pkgr::Signal name'))",
      "m <- mirai::mirai({ library(r8pkgS); list(r8pkgR::meets(t, i, 1), r8pkgR::meets(i, t, 1), format(R8::r8convert(g, r8pkgR::Interval))) }, t = t, i = r8pkgR::Interval(lo = 1, hi = 2), g = g)[]",
      "say('mirai', unlist(m))"
    )
  )
  info <- paste(out, collapse = "\n")
  pairs <- paste(
    "interval 2 interval 1 1 | interval 2 band b 1 |",
    "interval 1 interval 1 1 | interval 4 band s 1 "
  )
  expect_true(paste("pairs", pairs) %in% out, info = info)
  expect_true(paste("again", pairs) %in% out, info = info)
  expect_true(
    "any signal g any false 2 | signal g any false 2 | signal g any false 2 " %in%
      out,
    info = info
  )
  expect_true(
    "none r8_error_method_missing r8_error_method_missing " %in% out,
    info = info
  )
  expect_true(
    "other tile 7 interval 2 | tile 7 band 1 | tile 7 tile 7 | interval 2 interval 1 1 " %in%
      out,
    info = info
  )
  expect_true(
    "r_stored interval 2 band b 1 | interval 1 interval 1 1 " %in% out,
    info = info
  )
  # Interval's impl gives its line; Signal's `None` takes the core's.
  expect_true("line 1..9 | TRUE | 1..9 | TRUE " %in% out, info = info)
  expect_true("method TRUE interval 2 interval 1 3 " %in% out, info = info)
  expect_true("ambiguities 0 " %in% out, info = info)
  expect_true(
    "replace pkgr::Band new 1 5 pkgr::Strip strip 1 " %in% out,
    info = info
  )
  expect_true("upper 9 r8_error_replacement_type TRUE " %in% out, info = info)
  expect_true(
    "argument r8_error_value_problems_argument " %in% out,
    info = info
  )
  expect_true(
    "convert [2, 8] [2, 8] pkgr::Signal new 1 5 " %in% out,
    info = info
  )
  expect_true(
    "child Signal strip (1 values) r8_error_from_impl_missing " %in% out,
    info = info
  )
  expect_true("empty TRUE " %in% out, info = info)
  expect_true(
    "mirai tile 7 interval 2 interval 2 interval 1 1 [2, 8] " %in% out,
    info = info
  )
})

test_that("the signatures of compiled impls are those of their traits", {
  skip_if(
    !nzchar(Sys.getenv("R8_PACKAGE_TESTS")),
    "set R8_PACKAGE_TESTS to install the test packages"
  )
  lib <- install_test_packages()
  pkg <- built_package("r8pkgR")
  session <- c(
    sprintf("dyn.load(%s)", deparse(file.path(pkg, "src", "r8pkgR.so"))),
    "library(R8)",
    "ptr <- .Call(R8:::.r8_native[['exports']], 'r8pkgR')",
    "op <- options(r8.namespace = 'pkgr')",
    sprintf("source(%s)", deparse(file.path(pkg, "R", "r8-types.R")))
  )
  in_r <- sprintf(
    "source(%s)",
    vapply(
      file.path(pkg, "R", c("interval.R", "norm.R")),
      deparse,
      character(1)
    )
  )
  out <- run_r(
    lib,
    c(
      session,
      in_r,
      "cat('agree', is.null(R8:::r8_impl_signatures_refused(ptr, 'r8pkgR')), '\\n')",
      # Other declarations of the generics and the trait that R declares.
      "width <- generic('width', params(x, digits = arg(type_integer())))",
      "middle <- generic('middle', params(x), return_type = type_double())",
      "overlap <- generic('overlap', params(x, y))",
      "`upper<-` <- generic('upper<-', params(x, value = arg(type_integer())))",
      "total <- generic('total', params(x), return_type = type_double(min = 0))",
      "Norm <- new_trait('Norm', methods = list(magnitude = trait_method(params(x)), ratio = trait_method(params(x, to = arg(type_double()))), distance = trait_method(params(x, y = arg(Band)))))",
      "e <- tryCatch(R8:::check_signatures(ptr, 'r8pkgR'), error = identity)",
      "cat('class', class(e)[1], '\\n')",
      "cat(conditionMessage(e), '\\n')",
      # Another declaration of a generic that Rust declares.
      "status <- function() { x <- R8:::r8_exports_compare(ptr, 'pkgr'); x$status[x$type_name == 'pkgr::shifted'] }",
      "cat('before', status(), '\\n')",
      "shifted <- generic('shifted', params(x, by = arg(type_double(infinite = TRUE), 2)), return_type = 'Self')",
      "cat('after', status(), '\\n')",
      "shifted <- generic('shifted', params(x, by = arg(type_double(infinite = TRUE), 1)), description = 'Another text.', return_type = 'Self')",
      "cat('described', status(), '\\n')",
      # The registration compares the exports with the declarations, with
      # `shifted` declared without its default and no type stored in Rust.
      "shifted <- generic('shifted', params(x, by = arg(type_double(infinite = TRUE))), return_type = 'Self')",
      "e <- tryCatch(R8:::check_exports('r8pkgR', ptr, 'pkgr', character()), error = identity)",
      "cat('refused', class(e)[1], '\\n')",
      "cat(conditionMessage(e), '\\n')"
    )
  )
  info <- paste(out, collapse = "\n")
  expect_true("agree TRUE " %in% out, info = info)
  expect_true("class r8_error_impl_signatures_differ " %in% out, info = info)
  for (line in c(
    "- `width` of `pkgr::width` for `pkgr::Interval`: it takes the parameters (x), and the declaration (x, digits). Its parameters are declared in R as params(x).",
    "- `middle` of `pkgr::middle` for `pkgr::Interval`: it returns `pkgr::Interval`, and the declaration double. Its parameters are declared in R as params(x).",
    "- `overlap` of `pkgr::overlap` for `pkgr::Interval`: its parameter `y` is `pkgr::Interval`, and in the declaration without a type. Its parameters are declared in R as params(x, y = arg(Interval)).",
    "- `upper<-` of `pkgr::with_upper` for `pkgr::Interval`: its parameter `value` is double, and in the declaration integer. Its parameters are declared in R as params(x, value = arg(type_double())).",
    "- `ratio` of `pkgr::Norm` for `pkgr::Signal`: it takes the parameters (x, by), and the declaration (x, to). Its parameters are declared in R as params(x, by = arg(type_double())).",
    "- `distance` of `pkgr::Norm` for `pkgr::Signal`: its parameter `y` is `pkgr::Signal`, and in the declaration `pkgr::Band`. Its parameters are declared in R as params(x, y = arg(Signal))."
  )) {
    expect_true(line %in% out, info = paste(line, info, sep = "\n"))
  }
  expect_true(
    any(grepl("[impl_signatures_differ]", out, fixed = TRUE)),
    info = info
  )
  expect_true("before same " %in% out, info = info)
  expect_true("after differs " %in% out, info = info)
  expect_true("described same " %in% out, info = info)
  expect_true(
    "refused r8_error_declarations_differ_exports " %in% out,
    info = info
  )
  for (line in c(
    "- The R declaration of `pkgr::shifted` differs from its declaration in the compiled exports.",
    "- `pkgr::Signal` has a codec in the compiled exports; its R declaration takes storage = \"rust\"."
  )) {
    expect_true(line %in% out, info = paste(line, info, sep = "\n"))
  }
  # The result type of a method that returns a narrower type than its generic.
  out <- run_r(
    lib,
    c(
      "suppressPackageStartupMessages({ library(R8); library(r8pkgR) })",
      "say <- function(...) cat(..., '\\n')",
      "i <- jsonlite::fromJSON(r8to_json(Interval), simplifyVector = FALSE)$impls",
      "own <- Filter(function(x) identical(x$trait, 'pkgr::middle'), i)[[1]]$methods[[1]]",
      "say('own', own$name, own$return_type$name)",
      "x <- Interval(lo = 0, hi = 4); say('default', shifted(x)$lo, shifted(x, 2)$lo)",
      "b <- Band(lo = 0, hi = 4, label = 'b', weights = 1)",
      "say('pattern', class(tryCatch(label(b) <- 'B', error = identity))[1])",
      "say('print', format(args(refit))[1])"
    )
  )
  info <- paste(out, collapse = "\n")
  expect_true("default 1 2 " %in% out, info = info)
  expect_true("pattern r8_error_value_problems_argument " %in% out, info = info)
})

test_that("a codec's refusal reaches the user as compiled_error of the codec's code", {
  skip_if(
    !nzchar(Sys.getenv("R8_PACKAGE_TESTS")),
    "set R8_PACKAGE_TESTS to install the test packages"
  )
  lib <- install_test_packages()
  out <- run_r(
    lib,
    c(
      "suppressPackageStartupMessages({ library(R8); library(r8pkgR); library(r8pkgS) })",
      "say <- function(...) cat(..., '\\n')",
      VECTORS,
      "code <- function(x) tryCatch({ x; 'none' }, error = function(e) paste(inherits(e, 'r8_compiled_error'), e$code, grepl('3 is odd', conditionMessage(e), fixed = TRUE)))",
      "c2 <- Count(n = 2L)",
      "say('built', c2$n)",
      "say('construct', code(Count(n = 3L)))",
      "say('write', code(c2$n <- 3L), c2$n)",
      "say('several', code(c2['n'] <- list(3L)), c2$n)",
      "w <- r_stored(c2)",
      "say('r_write', code(w$n <- 3L), code(w['n'] <- list(3L)), w$n)",
      "w$n <- 4L",
      "say('r_written', w$n, r8equal(w, Count(n = 4L)), rust_stored(w))",
      "j <- sub(':2}', ':3}', gsub(' ', '', r8to_json(c2)), fixed = TRUE)",
      "say('read', code(r8from_json(Count, j)))",
      "b <- r_stored(Batch(n = 2L, label = 'b'), fields = list(n = 3L, label = 'b'))",
      "say('upcast', code(r8upcast(b, Count)))",
      "options(r8.namespace = 'refused')",
      "Bag <- new_struct('Bag', fields = list(c = Count))",
      "jb <- sub(':2}', ':3}', gsub(' ', '', r8to_json(Bag(c = c2))), fixed = TRUE)",
      "say('nested', code(r8from_json(Bag, jb)))",
      "jt <- sub('\"n\":2', '\"n\":3', gsub(' ', '', r8to_json(Tally(count = c2))), fixed = TRUE)",
      "say('reader', code(r8from_json(Tally, jt)))",
      "f <- new_function('f', function(c = arg(Count)) c$n)",
      "say('call', code(r8call_from_json(list(f), '{\"$function\": \"refused::f\", \"arguments\": {\"c\": {\"n\": 3}}}')))",
      "p <- tempfile(fileext = '.r8d')",
      "r8write(r_stored(Count(n = 2L), fields = list(n = 3L)), p)",
      "e <- tryCatch(r8read(p), error = identity)",
      "say('file', inherits(e, 'r8_compiled_error'), e$code, grepl(basename(p), conditionMessage(e), fixed = TRUE), grepl('3 is odd', conditionMessage(e), fixed = TRUE))",
      "Bin <- new_struct('Bin', fields = list(c = field(Count, default = r_stored(Count(n = 2L), fields = list(n = 3L))), k = type_integer()))",
      "say('default', code(Bin(c = NULL, k = 1L)))",
      "bin <- Bin(c = c2, k = 1L)",
      "say('default_write', code(bin$c <- NULL), bin$c$n)",
      # `arg()` takes a constant or `NULL`; a parameter whose default is a
      # struct comes from the IR of another host, which `r8_declare_function()`
      # registers here. `of()` gives the copy of `f` that holds the digest of
      # that declaration.
      "of <- function(f, digest) {",
      "  swap <- function(e) if (identical(e, attr(f, 'r8_digest'))) digest else if (is.call(e)) as.call(lapply(e, swap)) else e",
      "  g <- as.function(c(formals(f), swap(body(f))), envir = environment(f))",
      "  attributes(g) <- replace(attributes(f), 'r8_digest', digest)",
      "  g",
      "}",
      "g <- new_function('g', function(c = arg(Count, NULL, description = 'A count.')) c$n)",
      "ir <- R8:::r8_function_ir('refused::g')",
      "ir$params[[1]]$decided_default <- NULL",
      "ir$params[[1]]$default <- R8:::r8_type_ir('refused::Bin')$fields[[1]]$default",
      "g <- of(g, R8:::r8_declare_function(ir, 'refused', 'refused::g'))",
      "say('parameter', code(g()), g(c = c2))",
      # A body in Rust whose parameter's default, from the function's IR, the
      # codec refuses, in an expression of `calc()`.
      "ir <- R8:::r8_function_ir('pkgr::count_n')",
      "ir$params[[1]]$default <- R8:::r8_type_ir('refused::Bin')$fields[[1]]$default",
      "count_n <- of(count_n, R8:::r8_declare_function(ir, 'pkgr', 'pkgr::count_n'))",
      "x <- Raven(g = c('a', 'b'))",
      "e <- tryCatch(r8summarize(x, list(n = calc(count_n())), by = 'g'), error = identity)",
      "say('body_default', class(e)[1], code(stop(e$parent)), count_n(c = c2))",
      "say('service_even', pair_count(Tile(lo = 0, number = 2L))$n)",
      "e <- tryCatch(pair_count(Tile(lo = 0, number = 3L)), error = identity)",
      "say('service', inherits(e, 'r8_compiled_error'), e$code, grepl('3 is odd [pkgr_odd]', conditionMessage(e), fixed = TRUE))"
    )
  )
  info <- paste(out, collapse = "\n")
  expect_true("built 2 " %in% out, info = info)
  # Construction, a write by `$<-` and by `[<-`, a read, and an upcast raise
  # the codec's code, and a refused write leaves the value as it is.
  expect_true("construct TRUE pkgr_odd TRUE " %in% out, info = info)
  expect_true("write TRUE pkgr_odd TRUE 2 " %in% out, info = info)
  expect_true("several TRUE pkgr_odd TRUE 2 " %in% out, info = info)
  # A write on a value in R's form, as a session without the codec made it,
  # builds the new value through the codec.
  expect_true(
    "r_write TRUE pkgr_odd TRUE TRUE pkgr_odd TRUE 2 " %in% out,
    info = info
  )
  expect_true("r_written 4 TRUE TRUE " %in% out, info = info)
  expect_true("read TRUE pkgr_odd TRUE " %in% out, info = info)
  # The upcast of an R-stored `pkgr::Batch` builds its `pkgr::Count` through
  # the codec of `Count`.
  expect_true("upcast TRUE pkgr_odd TRUE " %in% out, info = info)
  # A Rust-stored value inside an R-stored value of a document, a Rust-stored
  # argument of a call document, and a value read from a `.r8d` file, whose
  # message names the file.
  expect_true("nested TRUE pkgr_odd TRUE " %in% out, info = info)
  expect_true("call TRUE pkgr_odd TRUE " %in% out, info = info)
  # A Rust-stored value that a codec reads through R8's values of the host.
  expect_true("reader TRUE pkgr_odd TRUE " %in% out, info = info)
  expect_true("file TRUE pkgr_odd TRUE TRUE " %in% out, info = info)
  # A declared default that the codec refuses: a field's, where a construction
  # or a write gives `NULL` for the field, and a parameter's, at a call that
  # omits the argument; a value given passes.
  expect_true("default TRUE pkgr_odd TRUE " %in% out, info = info)
  expect_true("default_write TRUE pkgr_odd TRUE 2 " %in% out, info = info)
  expect_true("parameter TRUE pkgr_odd TRUE 2 " %in% out, info = info)
  expect_true(
    "body_default r8_error_calc_call_failed TRUE pkgr_odd TRUE 2 " %in% out,
    info = info
  )
  # A value that another package's code returns is built by R8's service
  # `value_of_fields`, whose refusal the package returns unchanged: R8 raises
  # the service's record, `codec_state_build_failed`, which states the codec's
  # message and code.
  expect_true("service_even 2 " %in% out, info = info)
  expect_true(
    "service TRUE codec_state_build_failed TRUE " %in% out,
    info = info
  )
})

# `r8update()` makes the value of the registered declaration through the codec
# of its type, whose refusal is the call's error. A session without r8pkgR
# saves values of an earlier declaration of `Count`, stored in R.
test_that("r8update() raises a codec's refusal of the value it makes", {
  skip_if(
    !nzchar(Sys.getenv("R8_PACKAGE_TESTS")),
    "set R8_PACKAGE_TESTS to install the test packages"
  )
  lib <- install_test_packages()
  rds <- tempfile(fileext = ".rds")
  first <- run_r(
    lib,
    c(
      "suppressPackageStartupMessages(library(R8)); options(r8.namespace = 'pkgr')",
      "Count <- new_struct('Count', fields = list(n = field(type_integer(min = 0L), description = 'The count, even.')), description = 'A count of pairs.', version = 1L)",
      sprintf(
        "saveRDS(list(odd = Count(n = 3L), even = Count(n = 4L)), %s)",
        deparse(rds)
      ),
      "cat('saved', '\\n')"
    )
  )
  expect_true("saved " %in% first, info = paste(first, collapse = "\n"))
  out <- run_r(
    lib,
    c(
      "suppressPackageStartupMessages({ library(R8); library(r8pkgR) })",
      "code <- function(x) tryCatch({ x; 'none' }, error = function(e) paste(inherits(e, 'r8_compiled_error'), e$code, grepl('3 is odd', conditionMessage(e), fixed = TRUE)))",
      sprintf("x <- readRDS(%s)", deparse(rds)),
      "y <- r8update(x$even)",
      "cat('even', y$n, r8equal(y, Count(n = 4L)), '\\n')",
      "cat('odd', code(r8update(x$odd)), '\\n')",
      "cat('list', code(r8update(x)), '\\n')"
    )
  )
  info <- paste(out, collapse = "\n")
  expect_true("even 4 TRUE " %in% out, info = info)
  expect_true("odd TRUE pkgr_odd TRUE " %in% out, info = info)
  expect_true("list TRUE pkgr_odd TRUE " %in% out, info = info)
})

# Values of `pkgr::Count` that a session without r8pkgR saves, where `Count`
# is declared in R and stored in R: `n` odd, which the codec of r8pkgR
# refuses, and `n` even, each also inside a `Bag`.
save_counts <- function(lib, rds) {
  run_r(
    lib,
    c(
      "suppressPackageStartupMessages(library(R8))",
      COUNT,
      BAG,
      "odd <- Count(n = 1233L); even <- Count(n = 1234L)",
      sprintf(
        "saveRDS(list(odd = odd, even = even, bag_odd = Bag(c = odd, k = 1L), bag_even = Bag(c = even, k = 1L)), %s)",
        deparse(rds)
      ),
      "cat('saved', '\\n')"
    )
  )
}
# The declaration of `Count` in R, which r8pkgR's repeats, and a struct that
# holds one.
COUNT <- "op <- options(r8.namespace = 'pkgr'); Count <- new_struct('Count', fields = list(n = field(type_integer(), description = 'The count, even.')), description = 'A count of pairs.', version = 1L); options(op)"
BAG <- "options(r8.namespace = 'bags'); Bag <- new_struct('Bag', fields = list(c = Count, k = type_integer()))"

# `runs()` counts the runs of the codec of `Count`, `ran(x)` those that `x`
# makes, and `why(x)` gives `accepted`, `refused` for the codec's refusal, or
# the message of another error.
CODEC_RUNS <- c(
  "say <- function(...) cat(..., '\\n')",
  "runs <- function() .Call('r8pkgr_codec_runs', PACKAGE = 'r8pkgR')",
  "ran <- function(x) { n <- runs(); force(x); runs() - n }",
  "why <- function(x) tryCatch({ x; 'accepted' }, error = function(e) if (grepl('1233 is odd', conditionMessage(e), fixed = TRUE) && grepl('pkgr_odd', conditionMessage(e), fixed = TRUE)) 'refused' else conditionMessage(e))"
)

test_that("a value that no codec has checked is checked once, at its first use, in both storages", {
  skip_if(
    !nzchar(Sys.getenv("R8_PACKAGE_TESTS")),
    "set R8_PACKAGE_TESTS to install the test packages"
  )
  lib <- install_test_packages()
  rds <- tempfile(fileext = ".rds")
  first <- save_counts(lib, rds)
  expect_true("saved " %in% first, info = paste(first, collapse = "\n"))
  out <- run_r(
    lib,
    c(
      "suppressPackageStartupMessages({ library(R8); library(r8pkgR) })",
      CODEC_RUNS,
      BAG,
      sprintf("saved <- function() readRDS(%s)", deparse(rds)),
      # A value that Rust stored, whose bytes are edited as a damaged file's.
      "bytes <- function(x) writeBin(x, raw(), endian = 'little')",
      "rust <- function(n, wrap = identity) { b <- serialize(wrap(Count(n = 1234L)), NULL, xdr = FALSE); p <- bytes(1234L); at <- which(vapply(seq_len(length(b) - 3L), function(i) all(b[i + 0:3] == p), NA)); stopifnot(length(at) == 1L); b[at + 0:3] <- bytes(n); unserialize(b) }",
      "made <- list(R = function(n) saved()[[if (n == 1233L) 'odd' else 'even']], Rust = rust)",
      "bag <- function(c) Bag(c = c, k = 1L)",
      "bags <- list(R = function(n) saved()[[if (n == 1233L) 'bag_odd' else 'bag_even']], Rust = function(n) rust(n, bag))",
      "size <- generic('size', params(x)); implement(size, Count) <- function(x) x$n; implement(size, Bag) <- function(x) x$c$n",
      "held <- new_function('held', function(c = arg(Count)) c$n); held_bag <- new_function('held_bag', function(b = arg(Bag)) b$c$n)",
      "Sack <- new_struct('Sack', fields = list(b = Bag))",
      "four <- Count(n = 4L); bag_four <- bag(four)",
      "use <- list(validate = r8validate, field = bag, argument = function(x) held(x), dispatch = function(x) size(x), equal = function(x) r8equal(x, four), hash = r8hash, update = r8update, document = r8to_json, file = function(x) r8write(x, tempfile(fileext = '.r8d'), verbosity = 0L))",
      "for (s in names(made)) for (u in names(use)) {",
      "  f <- use[[u]]; odd <- made[[s]](1233L); even <- made[[s]](1234L)",
      "  say(s, u, why(f(odd)), why(f(odd)), ran(f(even)), ran(f(even)), odd$n, even$n)",
      "}",
      # The same uses of a value that holds the one to check.
      "use$field <- function(x) Sack(b = x); use$argument <- function(x) held_bag(x); use$equal <- function(x) r8equal(x, bag_four)",
      "for (s in names(bags)) for (u in names(use)) {",
      "  f <- use[[u]]; odd <- bags[[s]](1233L); even <- bags[[s]](1234L)",
      "  say(s, 'bag', u, why(f(odd)), why(f(odd)), ran(f(even)), ran(f(even)), odd$c$n, even$c$n)",
      "}",
      # Uses that build further values, whose runs are not counted.
      "for (s in names(made)) say(s, 'default', why(new_struct('D', fields = list(c = field(Count, default = made[[s]](1233L)), k = type_integer()))(k = 1L)), why(new_struct('D', fields = list(c = field(Count, default = made[[s]](1234L)), k = type_integer()))(k = 1L)))",
      "for (s in names(bags)) say(s, 'bag default', why(new_struct('E', fields = list(b = field(Bag, default = bags[[s]](1233L)), k = type_integer()))(k = 1L)), why(new_struct('E', fields = list(b = field(Bag, default = bags[[s]](1234L)), k = type_integer()))(k = 1L)))",
      "for (s in names(made)) say(s, 'compiled', why(count_n(c = made[[s]](1233L))), count_n(c = made[[s]](1234L)))",
      # The result of a typed function, and the argument of an option.
      "back <- new_function('back', function() v, return_type = Count); maybe <- new_function('maybe', function(c = arg(optional(Count))) c$n)",
      "for (s in names(made)) {",
      "  v <- made[[s]](1233L); refused <- c(why(back()), why(maybe(v))); v <- made[[s]](1234L); w <- made[[s]](1234L)",
      "  say(s, 'typed', refused, ran(back()), ran(back()), ran(maybe(w)), ran(maybe(w)))",
      "}",
      # A value built in the session is checked by its construction.
      "say('built', ran(r8validate(four)), ran(Bag(c = four, k = 1L)))",
      # Another holder of one value has it checked.
      "x <- saved()$even; l <- list(x); say('shared', ran(r8validate(x)), ran(r8validate(l[[1L]])))",
      # A refused value prints its fields and the codec's refusal.
      "p <- utils::capture.output(print(saved()$odd)); say('print', any(grepl('1233', p)), any(grepl('1233 is odd [pkgr_odd]', p, fixed = TRUE)))",
      # So it does with an impl of Display, after one check: a run of the codec
      # as the `Bag` is checked, and two as its refusal is stated.
      "text <- function(x) utils::capture.output(print(x))",
      "invisible(impl(Display, target = Bag, methods = list(format = function(x, ...) paste('bag', x$c$n))))",
      "x <- saved()$bag_odd; say('display', ran(p <- text(x)), any(grepl('`bags::Bag` has 1 ', p, fixed = TRUE)), text(saved()$bag_even))",
      # A refusal at dispatch names the generic and the method.
      "e <- tryCatch(size(saved()$odd), error = conditionMessage); say('call', endsWith(e, '\\n  in an argument of the call of `bags::size` (method `size`)'))",
      # A refused value writes no file.
      "f <- tempfile(fileext = '.r8d'); say('unwritten', why(r8write(saved()$odd, f, verbosity = 0L)), file.exists(f))",
      # An object of a class of R, which the validator does not read, is not
      # searched for values.
      "Boxed <- new_struct('Boxed', fields = list(c = Count, h = optional(host_class('box'))))",
      "x <- unserialize(serialize(Boxed(c = four, h = structure(list(saved()$odd), class = 'box')), NULL)); say('host', ran(r8validate(x)), ran(r8validate(x)))",
      # The default of a constructor that a file holds is checked where the
      # constructor holds it, in a list too.
      "Listed <- unserialize(serialize(new_struct('Listed', fields = list(l = field(type_vec(Count), default = list(four)), k = type_integer())), NULL)); invisible(Listed(k = 1L)); say('list_default', ran(r8validate(formals(Listed)$l[[1L]])))",
      # A value of another declaration inside one that a codec builds.
      "disk <- function(u) { D <- new_struct('Disk', fields = list(name = type_character(), u = u)); impl(Figure, target = D, methods = list(area = function(x) 1, scaled = function(x, by) x)); D }",
      "Disk <- disk(type_integer()); unit <- Interval(lo = 0, hi = 1); implement(size, Panel) <- function(x) 0L; implement(size, Tally) <- function(x) 0L",
      "b <- serialize(Panel(range = unit, frame = unit, figure = Disk(name = 'd', u = 1L)), NULL); say('same_held', size(unserialize(b)))",
      "Disk <- disk(type_character()); say('other_held', grepl('`figure` [declaration_changed]', tryCatch(size(unserialize(b)), error = conditionMessage), fixed = TRUE))",
      # A value inside another is refused at its path, and one admitted alone
      # is not checked again inside the other.
      "b <- saved()$bag_odd; e <- tryCatch(r8validate(b), error = identity); say('nested', b$c$n, e$problems$path, e$problems$code)",
      "b <- saved()$bag_even; say('nested_once', ran(r8validate(b$c)), ran(r8validate(b)), ran(r8hash(b)))",
      # A write repairs a value, and one that leaves it invalid is refused.
      "x <- saved()$odd; x$n <- 1236L; say('repaired', x$n, why(r8validate(x)))",
      "b <- saved()$bag_odd; say('unrepaired', why(b$k <- 2L), b$k); b$c$n <- 1236L; say('repaired_nested', b$c$n, why(r8validate(b)))",
      # A `Tally` holds any subtype of `Count`: a package loaded later has a
      # codec on which it may depend, and the value's own codecs do not run.
      # The check reads the field that holds a value, and no other.
      "t <- Tally(count = four); u <- Tally(count = four, note = 'x'); invisible(u$count); s <- r8size(u)",
      "library(r8pkgS); say('later', ran(r8validate(t)), ran(r8validate(four))); say('unread', size(u), r8size(u) == s, { u$note; r8size(u) > s })",
      # A codec registered again, which may be stricter, checks each value again.
      "unloadNamespace('r8pkgS'); unloadNamespace('r8pkgR'); suppressPackageStartupMessages(library(r8pkgR))",
      "say('again', ran(r8validate(four)), ran(r8validate(four)))"
    )
  )
  info <- paste(out, collapse = "\n")
  uses <- c(
    "validate",
    "field",
    "argument",
    "dispatch",
    "equal",
    "hash",
    "update",
    "document",
    "file"
  )
  # Two refusals, one run of the codec at the first use of an admitted value
  # and none at the second, and the fields as the file holds them, for a value
  # and for one that another value holds.
  for (s in c("R", "Rust")) {
    for (u in uses) {
      expect_true(
        paste(s, u, "refused refused 1 0 1233 1234 ") %in% out,
        info = paste(s, u, info)
      )
      expect_true(
        paste(s, "bag", u, "refused refused 1 0 1233 1234 ") %in% out,
        info = paste(s, "bag", u, info)
      )
    }
    expect_true(paste(s, "default refused accepted ") %in% out, info = info)
    expect_true(
      paste(s, "bag default refused accepted ") %in% out,
      info = info
    )
    expect_true(paste(s, "compiled refused 1234 ") %in% out, info = info)
    expect_true(
      paste(s, "typed refused refused 1 0 1 0 ") %in% out,
      info = info
    )
  }
  expect_true("built 0 0 " %in% out, info = info)
  expect_true("shared 1 0 " %in% out, info = info)
  expect_true("print TRUE TRUE " %in% out, info = info)
  expect_true("display 3 TRUE bag 1234 " %in% out, info = info)
  expect_true("call TRUE " %in% out, info = info)
  expect_true("unwritten refused FALSE " %in% out, info = info)
  expect_true("host 1 0 " %in% out, info = info)
  expect_true("list_default 0 " %in% out, info = info)
  expect_true("same_held 0 " %in% out, info = info)
  expect_true("other_held TRUE " %in% out, info = info)
  expect_true("unread 0 TRUE TRUE " %in% out, info = info)
  expect_true(
    "nested 1233 /c codec_state_build_failed " %in% out,
    info = info
  )
  expect_true("nested_once 1 0 0 " %in% out, info = info)
  expect_true("repaired 1236 accepted " %in% out, info = info)
  expect_true("unrepaired refused 1 " %in% out, info = info)
  expect_true("repaired_nested 1236 accepted " %in% out, info = info)
  expect_true("later 0 0 " %in% out, info = info)
  expect_true("again 1 0 " %in% out, info = info)
})

test_that("options(r8.show_values = FALSE) withholds the values that a rule read from every refusal of a value", {
  skip_if(
    !nzchar(Sys.getenv("R8_PACKAGE_TESTS")),
    "set R8_PACKAGE_TESTS to install the test packages"
  )
  out <- run_r(
    install_test_packages(),
    c(
      "suppressPackageStartupMessages({ library(R8); library(r8pkgR) })",
      # An `Interval` whose `lo`, 1234, is above its `hi`, as a damaged file
      # holds it.
      "bytes <- function(x) writeBin(x, raw(), endian = 'little')",
      "bad <- function() { b <- serialize(Interval(lo = 1234, hi = 5678), NULL, xdr = FALSE); p <- bytes(5678); at <- which(vapply(seq_len(length(b) - 7L), function(i) all(b[i + 0:7] == p), NA)); stopifnot(length(at) == 1L); b[at + 0:7] <- bytes(1); unserialize(b) }",
      "good <- Interval(lo = 0, hi = 1); low <- 1234; panel <- Panel(range = good, frame = good, figure = Square(side = 1))",
      "file <- tempfile(fileext = '.r8d')",
      "use <- list(dispatch = function() width(bad()), update = function() r8update(bad()), equal = function() r8equal(bad(), good), write = function() r8write(bad(), file, verbosity = 0L), made = function() moved(panel, low, 1), validate = function() r8validate(bad()))",
      # Every text of a condition and of its parents.
      "texts <- function(e) if (!is.null(e)) c(conditionMessage(e), utils::capture.output(print(e)), utils::capture.output(print(e$problems)), as.character(r8to_json(r8diagnostic(e))), deparse(unclass(e)), texts(e$parent))",
      "shows <- function(e) any(grepl('1234', texts(e), fixed = TRUE))",
      "for (u in names(use)) {",
      "  shown <- tryCatch(use[[u]](), error = identity)",
      "  op <- options(r8.show_values = FALSE); hidden <- tryCatch(use[[u]](), error = identity); options(op)",
      "  cat(u, hidden$code, grepl('Expected: lo <= hi', conditionMessage(hidden), fixed = TRUE), shows(shown), shows(hidden), shown$problems$code, names(shown$problems)[11L], hidden$problems$code, length(hidden$problems), '\\n')",
      "}"
    )
  )
  # The rule stays in the message, the value shows by default, and it is in no
  # text of the condition under the option, its JSON included. The problems are
  # a data frame, though R8's Rust raises the refusal, with the column
  # `diagnosis` where values are shown.
  for (u in c("dispatch", "update", "equal", "write", "made", "validate")) {
    expect_true(
      paste(
        u,
        "value_problems TRUE TRUE FALSE",
        "rule_violation diagnosis rule_violation 10 "
      ) %in%
        out,
      info = paste(c(u, out), collapse = "\n")
    )
  }
})

test_that("a value read or built before its codec's package loads, and one sent to a worker, are checked there", {
  skip_if(
    !nzchar(Sys.getenv("R8_PACKAGE_TESTS")),
    "set R8_PACKAGE_TESTS to install the test packages"
  )
  skip_if_not_installed("mirai")
  lib <- install_test_packages()
  rds <- tempfile(fileext = ".rds")
  first <- save_counts(lib, rds)
  expect_true("saved " %in% first, info = paste(first, collapse = "\n"))
  checks <- c(
    "say(at, why(r8validate(v$odd)), ran(r8validate(v$even)), ran(r8validate(v$even)))",
    "say(at, 'bag', why(r8validate(v$bag_odd)), ran(r8validate(v$bag_even)), ran(r8validate(v$bag_even)))"
  )
  out <- run_r(
    lib,
    c(
      "suppressPackageStartupMessages(library(R8))",
      CODEC_RUNS,
      # The declaration of `Count` in R, which the package's repeats: without a
      # codec, `r8validate()` admits both values.
      COUNT,
      BAG,
      "odd <- Count(n = 1233L); even <- Count(n = 1234L)",
      "built <- list(odd = odd, even = even, bag_odd = Bag(c = Count(n = 1233L), k = 1L), bag_even = Bag(c = Count(n = 1234L), k = 1L))",
      sprintf("read <- readRDS(%s)", deparse(rds)),
      "say('without', why(r8validate(read$odd)), why(r8validate(built$odd)), why(r8validate(read$bag_odd)))",
      "suppressPackageStartupMessages(library(r8pkgR))",
      "at <- 'built'; v <- built",
      checks,
      "at <- 'read'; v <- read",
      checks,
      "mirai::daemons(1)",
      sprintf("v <- readRDS(%s)[c('odd', 'even')]", deparse(rds)),
      "m <- mirai::mirai({ library(r8pkgR); runs <- function() .Call('r8pkgr_codec_runs', PACKAGE = 'r8pkgR'); n <- runs(); e <- tryCatch(R8::r8validate(v$odd), error = conditionMessage); n <- c(n, runs()); R8::r8validate(v$even); n <- c(n, runs()); R8::r8validate(v$even); list(grepl('1233 is odd [pkgr_odd]', e, fixed = TRUE), diff(c(n, runs())), v$even) }, v = v)[]",
      "say('worker', m[[1]], m[[2]])",
      "say('back', ran(r8validate(m[[3]])), ran(r8validate(m[[3]])))",
      "invisible(mirai::daemons(0))"
    )
  )
  info <- paste(out, collapse = "\n")
  expect_true("without accepted accepted accepted " %in% out, info = info)
  for (at in c("built", "read")) {
    expect_true(paste(at, "refused 1 0 ") %in% out, info = info)
    expect_true(paste(at, "bag refused 1 0 ") %in% out, info = info)
  }
  expect_true("worker TRUE 1 1 0 " %in% out, info = info)
  expect_true("back 1 0 " %in% out, info = info)
})
