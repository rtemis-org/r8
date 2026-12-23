# test-702-interface.R
# ::R8::
# 2026- EDG rtemis.org

# The interface between R8 and the compiled code of a package.
#
# Every package in Rust meets it through the crate rtemis-r8-api. These
# tests give R8 tables that the crate does not write, and check that each is
# refused with a message and that nothing it registered before changes.

scenario(
  "F1",
  "compiled code that is not the crate's is refused",
  situation = "A package gives R8 a table of compiled code that is malformed, or that another version of the interface wrote.",
  risk = "R crashes, or calls another function than the table names.",
  result = "Each table is refused with a message, and what R8 registered before stays as it was.",
  how = "installed",
  code = {
    lib <- install_test_packages()
    refused <- c(
      "two impl functions `magnitude`" = 1,
      "`magnitude` of `pkgr::Norm` for `pkgr::Signal` is NULL" = 2,
      "leaves out `ratio`, which has no default" = 3,
      "names no type that it is for" = 4,
      "of the kind 9" = 5,
      "the methods of a class of R are written in R" = 6,
      "holds no method `norm`" = 7,
      "the impl entry of `magnitude` states no signature" = 8,
      "The package's table of exports has" = 9,
      "The package's impl entries have" = 10,
      "has no declaration record" = 11,
      "names no module" = 12,
      "names another module than the exports table" = 13,
      "sets no `from_reader`" = 14,
      "does not match its type" = 15
    )
    out <- run_r(
      lib,
      c(
        "suppressPackageStartupMessages(library(r8pkgR))",
        "register <- function(k) R8:::r8_register_exports(r8pkgAbi:::table(k), 'r8pkgR', 'pkgr')",
        "says <- function(k) tryCatch({ register(k); 'none' }, error = function(e) conditionMessage(e))",
        sprintf("cat('%d', says(%d), '\\n')", refused, refused),
        "e <- tryCatch(R8:::r8_exports_compare(r8pkgAbi:::table(16), 'pkgr'), error = function(e) conditionMessage(e))",
        "cat('undeclared', e, '\\n')",
        "# A refused table leaves the registered entries as they were.",
        "s <- Signal(name = 'a', values = c(3, 4))",
        "cat('after', magnitude(s), '\\n')",
        "# An R error raised under R8Api.protect reaches the caller after the impl",
        "# function returns.",
        "invisible(register(17))",
        "f <- R8:::r8_impl_fn('10:pkgr::Normn12:pkgr::Signal', 'magnitude', 'r8pkgR')",
        "cat('unwind', tryCatch(.Call(R8:::.r8_c_invoke, f, list(s)), error = function(e) conditionMessage(e)), '\\n')",
        "cat('status', suppressMessages(r8pkgAbi:::protect_status()), '\\n')",
        "# While R8 holds the jump, R8Api.protect and the API's functions that",
        "# call R return R8_UNWIND without running, and the jump reaches the",
        "# caller once, as R's own error.",
        "invisible(register(18))",
        "f <- R8:::r8_impl_fn('10:pkgr::Normn12:pkgr::Signal', 'magnitude', 'r8pkgR')",
        "e <- tryCatch(.Call(R8:::.r8_c_invoke, f, list(s)), error = identity)",
        "cat('held', class(e)[1], conditionMessage(e), r8pkgAbi:::held_calls(), '\\n')",
        "# A jump of R inside a codec's call, in construction and in the read of a",
        "# field, reaches the caller once, as R's own error, and R8 works after it.",
        "works <- function() paste(suppressMessages(r8pkgAbi:::protect_status()), nrow(R8::Raven(a = 1:3)))",
        "invisible(register(19))",
        "e <- tryCatch(Signal(name = 'b', values = 1), error = identity)",
        "cat('from_fields', class(e)[1], conditionMessage(e), works(), '\\n')",
        "invisible(register(20))",
        "t <- Signal(name = 'b', values = 1)",
        "e <- tryCatch(t$name, error = identity)",
        "cat('get_field', class(e)[1], conditionMessage(e), works(), '\\n')",
        "# A jump of R that ends a long walk of an .r8d write reaches the caller",
        "# as R's own error.",
        "e <- tryCatch(R8::r8write(t, tempfile(fileext = '.r8d'), verbosity = 0L), error = identity)",
        "cat('walk', class(e)[1], conditionMessage(e), works(), '\\n')",
        "# An error that a codec's `get_field` returns is R8's condition of the",
        "# codec's message and code.",
        "invisible(register(21))",
        "t <- Signal(name = 'b', values = 1)",
        "e <- tryCatch(t$name, error = identity)",
        "cat('failed_field', inherits(e, 'r8_error'), e$code, conditionMessage(e), '\\n')",
        "# A protocol signal that a codec returns as its error is R8's internal",
        "# condition of the signal.",
        "invisible(register(22))",
        "t <- Signal(name = 'b', values = 1)",
        "e <- tryCatch(t$name, error = identity)",
        "cat('signal', inherits(e, 'r8_internal_error'), e$code, conditionMessage(e), '\\n')",
        "# A codec of an enum whose `variant` names another variant than the state",
        "# holds is refused where R8 builds a state, reads one from a document, and",
        "# wraps one: a variant that the enum does not declare, then one that it",
        "# declares.",
        "j <- R8::r8to_json(Resampler@KFold(k = 5L, seed = 1L))",
        "variant <- function(e) cat(inherits(e, 'r8_compiled_error'), e$code, conditionMessage(e), '\\n')",
        "invisible(register(23))",
        "cat('built', ''); variant(tryCatch(Resampler@KFold(k = 5L, seed = 1L), error = identity))",
        "cat('undeclared', ''); variant(tryCatch(R8::r8from_json(Resampler, j), error = identity))",
        "cat('wrapped', r8pkgAbi:::wrap_in_r8pkgR('pkgr::Resampler'), '\\n')",
        "invisible(register(24))",
        "cat('read', ''); variant(tryCatch(R8::r8from_json(Resampler, j), error = identity))",
        "# The reader's refusal that a codec returns unchanged is R8's record of",
        "# its code.",
        "invisible(register(25))",
        "e <- tryCatch(R8::r8from_json(Signal, R8::r8to_json(s)), error = identity)",
        "cat('reader', inherits(e, 'r8_error_node_kind_mismatch'), e$code, conditionMessage(e), '\\n')",
        "# A jump that a package's own .Call() catches, in R code that a map's hook",
        "# runs inside R8's call, is the package's, and the map completes.",
        "slow <- R8::new_function('slow', function(x = R8::arg(R8::type_vec(R8::type_double()))) { Sys.sleep(0.05); sum(x) }, return_type = R8::type_double())",
        "options(r8.progress = list(begin = function(total, label, kind) 1L, update = function(h, current) suppressMessages(r8pkgAbi:::protect_status()), end = function(h, status) NULL))",
        "tb <- R8::Raven(g = rep(letters[1:8], each = 2L), v = as.double(1:16))",
        "m <- tryCatch(nrow(R8::r8map(tb, slow, by = 'g', verbosity = 0L)), error = function(e) conditionMessage(e))",
        "options(r8.progress = NULL)",
        "cat('hooked', m, '\\n')",
        "invisible(R8::r8register(pkgname = 'r8pkgR'))",
        "cat('again', magnitude(s), '\\n')",
        "# A closure kept after its package unloads refuses the call.",
        "f <- R8:::.r8_impls[['10:pkgr::Normn12:pkgr::Signal']][['magnitude']]",
        "unloadNamespace('r8pkgR')",
        "e <- tryCatch(f(s), error = identity)",
        "cat('unloaded', e$code, grepl(\"package 'r8pkgR' has not registered it; load the package again\", conditionMessage(e), fixed = TRUE), '\\n')",
        "# A package's C code that writes into a field of a value in place is refused,",
        "# and the value keeps its field.",
        "Tags <- R8::new_struct('Tags', fields = list(s = R8::type_vec(R8::type_character())))",
        "tg <- Tags(s = rep('a', 40L))",
        "e <- tryCatch(r8pkgAbi:::set_first(tg$s, 'z'), error = identity)",
        "cat('in_place', e$code, tg$s[1L], '\\n')"
      )
    )
    info <- paste(out, collapse = "\n")
    for (text in names(refused)) {
      line <- grep(paste0("^", refused[[text]], " "), out, value = TRUE)
      expect_true(
        any(grepl(text, line, fixed = TRUE)),
        info = paste(text, info)
      )
    }
    expect_true(
      any(grepl("`pkgr::None` has no declaration", out, fixed = TRUE)),
      info = info
    )
    expect_true("after 5 " %in% out, info = info)
    expect_true("unwind `by` is NA " %in% out, info = info)
    expect_true("status 2 " %in% out, info = info)
    expect_true(
      "held simpleError `by` is NA 2 unwind 2 unwind 0 " %in% out,
      info = info
    )
    expect_true("from_fields simpleError `by` is NA 2 3 " %in% out, info = info)
    expect_true("get_field simpleError `by` is NA 2 3 " %in% out, info = info)
    expect_true("walk simpleError `by` is NA 2 3 " %in% out, info = info)
    expect_true("hooked 8 " %in% out, info = info)
    expect_true("again 5 " %in% out, info = info)
    expect_true(
      "failed_field TRUE out_of_reach field `name` is out of reach [out_of_reach] " %in%
        out,
      info = info
    )
    expect_true(
      "signal TRUE protocol_code_unhandled The compiled code returned `state_not_lent`, a protocol signal of R8's C interface, as its error: the state is not this module's to read. [protocol_code_unhandled] " %in%
        out,
      info = info
    )
    expect_true(
      "built TRUE codec_variant The codec of `pkgr::Resampler` built a state of the variant `Hexagon` for the variant `KFold`. [codec_variant] " %in%
        out,
      info = info
    )
    expect_true(
      "undeclared TRUE codec_variant The codec of `pkgr::Resampler` built a state of the variant `Hexagon`, which `pkgr::Resampler` does not declare. [codec_variant] " %in%
        out,
      info = info
    )
    expect_true(
      "read TRUE codec_variant The codec of `pkgr::Resampler` read a state of the variant `Loocv` from a document of the variant `KFold`. [codec_variant] " %in%
        out,
      info = info
    )
    expect_true(
      "reader TRUE node_kind_mismatch The codec reads a node as a string; the node is an object. [node_kind_mismatch] " %in%
        out,
      info = info
    )
    expect_true(
      "wrapped codec_variant The codec of `pkgr::Resampler` built a state of the variant `Hexagon`, which `pkgr::Resampler` does not declare " %in%
        out,
      info = info
    )
    expect_true("unloaded rust_body_unregistered TRUE " %in% out, info = info)
    expect_true("in_place in_place_write_of_field a " %in% out, info = info)
  }
)

scenario(
  "F65",
  "a jump of R out of R8's work leaves no scope open",
  situation = "R stops R8's work with an error that no code of R8 catches, as when a sort of a large table reaches the session's memory limit, and a package then calls R8's interface from its own compiled code.",
  risk = "R8 treats the package's later call as one of its own work, keeps the package's error, and raises it in an unrelated call of R8.",
  result = "The jump closes R8's scope as it passes; the package's call reports its own error, and later calls of R8 run.",
  how = "installed",
  code = {
    lib <- install_test_packages()
    out <- run_r(
      lib,
      c(
        "suppressPackageStartupMessages(library(R8))",
        "loadNamespace('r8pkgAbi')",
        "n <- 60000L",
        "cols <- setNames(replicate(100L, runif(n), simplify = FALSE), paste0('c', 1:100))",
        "tb <- do.call(R8::Raven, cols)",
        "invisible(gc())",
        "# The smallest limit that R accepts, which the sort's allocations pass.",
        "lim <- 1",
        "while (!tryCatch({ mem.maxVSize(lim); TRUE }, warning = function(w) FALSE)) lim <- lim + 1",
        "r <- tryCatch(R8::r8sort(tb, by = 'c1'), error = function(e) 'stopped')",
        "mem.maxVSize(Inf)",
        "cat('sort', if (identical(r, 'stopped')) r else 'ran', '\\n')",
        "cat('package', suppressMessages(r8pkgAbi:::protect_status()), '\\n')",
        "cat('raven', tryCatch(nrow(R8::Raven(a = 1:3)), error = function(e) conditionMessage(e)), '\\n')"
      )
    )
    info <- paste(out, collapse = "\n")
    skip_if_not("sort stopped " %in% out, "the sort ran within the limit")
    expect_true("package 2 " %in% out, info = info)
    expect_true("raven 3 " %in% out, info = info)
  }
)

test_that("R8Api builds a value from fields and replaces the fields of one", {
  skip_if(
    !nzchar(Sys.getenv("R8_PACKAGE_TESTS")),
    "set R8_PACKAGE_TESTS to install the test packages"
  )
  skip_without_oracle()
  lib <- install_test_packages()
  out <- run_r(
    lib,
    c(
      "suppressPackageStartupMessages({ library(R8); loadNamespace('r8pkgR') })",
      "say <- function(...) cat(..., '\\n')",
      "of <- r8pkgAbi:::of_fields; with <- r8pkgAbi:::with_fields",
      "hash <- function(q) .Call('wrap__r8_declaration_hash', q, PACKAGE = 'R8')",
      "x <- of('pkgr::Interval', list(1, 2, NULL), hash('pkgr::Interval'))",
      "say('struct', class(x)[1], x$lo, x$hi, r8pkgR::width(x), r8equal(x, r8pkgR::Interval(lo = 1, hi = 2)))",
      "k <- of('pkgr::Resampler', list(3L, 1L), hash('pkgr::Resampler'), 'KFold')",
      "say('enum', r8variant_name(k), k$k, format(k))",
      "s <- of('pkgr::Split', list(1:2, 3L), hash('pkgr::Split'))",
      "say('r_stored', class(s)[1], s$test, is.null(R8:::r8_rust_stored_parts(s)))",
      "h <- hash('pkgr::Interval')",
      "say('codes', of('pkgr::Interval', list(1, 2, NULL), raw(32)), of('pkgr::None', list(), h), of('None', list(), h), of('pkgr::Interval', list(1, 2), h), of('pkgr::Resampler', list(), hash('pkgr::Resampler'), 'None'))",
      "y <- with(x, list(hi = 9, unit = 'cm'))",
      "say('replaced', class(y)[1], y$lo, y$hi, y$unit, x$hi)",
      "say('rule', with(x, list(hi = 0)))",
      "say('type', with(x, list(hi = 'a')))",
      "say('field', with(x, list(top = 1)))",
      "say('not_value', with(1, list(hi = 1)))",
      "Vt <- R8::new_table_type('Vt', columns = list(a = R8::type_double()))",
      "say('column', with(Vt(a = 1), list(zz = NULL)))",
      "tk <- R8:::r8_registry_save()",
      "Gone <- R8::new_struct('Gone', fields = list(a = R8::type_double()))",
      "g <- Gone(a = 1)",
      "R8:::r8_registry_restore(tk)",
      "say('unregistered', with(g, list(a = 2)))",
      "say('list', with(x, list(1))[1], with(x, 1)[1])",
      # A field stored in another form: the service raises its own message, and
      # leaves none for the next call.
      "heard <- function(e) { n <- 0L; v <- withCallingHandlers(e, r8_conversion = function(m) { n <<- n + 1L; invokeRestart('muffleMessage') }); list(n = n, value = v) }",
      "h <- heard(with(x, list(hi = 9L)))",
      "say('converted', h$n, h$value$hi, heard(r8pkgR::Interval(lo = 1, hi = 2))$n)",
      "quiet <- R8::new_function('quiet', function(x, verbosity = R8::arg(R8::type_integer(min = 0L, whole_doubles = TRUE), default = 1L)) .Call(r8pkgAbi:::abi_with_fields, x, list(hi = 9L)))",
      "say('typed', heard(quiet(x))$n, heard(quiet(x, verbosity = 0L))$n)",
      "left <- tryCatch(with(x, list(hi = 9L)), r8_conversion = function(m) 'left')",
      "say('left', left[1], heard(r8pkgR::Interval(lo = 1, hi = 2))$n)",
      # A compiled body calls an R function, which catches a refusal: the
      # change of the body's argument and that of its own service each have a
      # message, and the refused call has none.
      "body <- R8::new_function('body', function(x, f, n = R8::arg(R8::type_double())) .Call(r8pkgAbi:::abi_call_then_fields, f, x, list(hi = 9L)))",
      "refused <- function() { tryCatch(r8pkgR::Interval(lo = 1L, hi = 'a'), r8_error = function(e) caught <<- TRUE); NULL }",
      "caught <- FALSE; said <- character()",
      "z <- withCallingHandlers(body(x, refused, n = 1L), r8_conversion = function(m) { said <<- c(said, sub('^Converted .* given to `([^`]*)`.*$', '\\\\1', strsplit(conditionMessage(m), '\\n')[[1]][1])); invokeRestart('muffleMessage') })",
      "say('body', z$hi, caught, said)",
      # A codec replaces the fields of another value while R8 builds the value
      # of a call: each message states its own change.
      "invisible(R8:::r8_register_exports(r8pkgAbi:::table(26), 'r8pkgR', 'pkgr'))",
      "invisible(.Call(r8pkgAbi:::abi_serve, x, list(hi = 9L)))",
      "said <- character()",
      "s <- withCallingHandlers(r8pkgR::Signal(name = 's', values = 1:3), r8_conversion = function(m) { said <<- c(said, sub('^Converted .* given to `([^`]*)`.*$', '\\\\1', strsplit(conditionMessage(m), '\\n')[[1]][1])); invokeRestart('muffleMessage') })",
      "say('codec', s$values, said)",
      # A codec's read of a field signals a message, which a handler leaves
      # while R8 checks a value that compiled code made, outside a scope.
      "invisible(R8:::r8_register_exports(r8pkgAbi:::table(27), 'r8pkgR', 'pkgr'))",
      "made <- function() r8pkgAbi:::wrap_in_r8pkgR('pkgr::Interval')",
      "say('left read', tryCatch(made(), message = function(m) 'left'))",
      "say('restarted read', withRestarts(withCallingHandlers(made(), message = function(m) invokeRestart('leave')), leave = function() 'left'))"
    )
  )
  info <- paste(out, collapse = "\n")
  expect_true("struct pkgr::Interval 1 2 1 TRUE " %in% out, info = info)
  expect_true("enum KFold 3 KFold (k = 3, seed = 1) " %in% out, info = info)
  expect_true("r_stored pkgr::Split 3 TRUE " %in% out, info = info)
  expect_true(
    "codes declaration_changed unknown_type type_name_invalid field_count_differs unknown_variant " %in%
      out,
    info = info
  )
  expect_true("replaced pkgr::Interval 1 9 cm 2 " %in% out, info = info)
  expect_true(
    "rule value_problems `pkgr::Interval` has 1 cross-field rule violation; rule `ordered` [rule_violation]; Expected: lo <= hi; Received: lo = 1, hi = 0 " %in%
      out,
    info = info
  )
  expect_true(
    "type value_problems `pkgr::Interval` has 1 invalid field; `hi` [type_mismatch]; Expected: a number; Received: a character vector " %in%
      out,
    info = info
  )
  heads <- c(
    "field unknown_field `top` is not a field of `pkgr::Interval`",
    "not_value type_mismatch The object is not an R8 value",
    "column unknown_column `zz` is not a column of the table",
    "unregistered unknown_type "
  )
  for (head in heads) {
    expect_true(any(startsWith(out, head)), info = paste(head, info))
  }
  expect_true(
    "list fields_not_named_list fields_not_named_list " %in% out,
    info = info
  )
  expect_true("converted 1 9 0 " %in% out, info = info)
  expect_true("typed 1 0 " %in% out, info = info)
  expect_true("left host_call_failed 0 " %in% out, info = info)
  # The handler's exit ends in R8's service, whose text names both causes.
  text <- "host_call_failed R raised an error inside R8's service: R raised an error, or a handler of R left the call, while a field was read"
  expect_true(any(startsWith(out, paste("left read", text))), info = info)
  expect_true(any(startsWith(out, paste("restarted read", text))), info = info)
  expect_true(
    "body 9 TRUE body() pkgr::Interval " %in% out,
    info = info
  )
  expect_true(
    "codec 1 2 3 pkgr::Interval pkgr::Signal " %in% out,
    info = info
  )
})

test_that("R8Api's protection and views refuse a null pointer and a length above R's", {
  skip_if(
    !nzchar(Sys.getenv("R8_PACKAGE_TESTS")),
    "set R8_PACKAGE_TESTS to install the test packages"
  )
  lib <- install_test_packages()
  out <- run_r(
    lib,
    c(
      "suppressPackageStartupMessages(library(R8))",
      "writeLines(paste('refusal', r8pkgAbi:::refusals()))",
      "loadNamespace('r8pkgR')",
      "writeLines(paste('count', r8pkgAbi:::call_without_arguments()))"
    )
  )
  expect_identical(
    out[startsWith(out, "count ")],
    c(
      "count argument_count_differs",
      "count The compiled method declares 1 argument and received 0."
    )
  )
  expect_identical(
    sub("^refusal ", "", out[startsWith(out, "refusal ")]),
    c(
      "pointer_null",
      "`R8Api.protect` received a null pointer for `fn` or `value`",
      "pointer_null",
      "`R8Api.view_doubles` received a null pointer for `value`",
      "pointer_null",
      "`R8Api.view_doubles` received a null pointer for `data`",
      "view_length_exceeded",
      "`R8Api.view_doubles` received the length 4,503,599,627,370,497; an R vector holds at most 4,503,599,627,370,496 elements"
    )
  )
})

test_that("a package's code that reads R8's interface where R8 is not loaded is refused", {
  skip_if(
    !nzchar(Sys.getenv("R8_PACKAGE_TESTS")),
    "set R8_PACKAGE_TESTS to install the test packages"
  )
  lib <- install_test_packages()
  out <- run_r(
    lib,
    c(
      "so <- paste0('r8pkgR', .Platform$dynlib.ext)",
      "dyn.load(file.path(system.file('libs', package = 'r8pkgR'), so))",
      "v <- .Call('r8pkgr_variant', 1, PACKAGE = 'r8pkgR')",
      "cat('unregistered', 'R8' %in% loadedNamespaces(), v, '\\n')"
    )
  )
  expect_true(
    "unregistered FALSE api_unregistered R holds no C interface of R8 (`r8_api`), since R8 is not loaded. Add R8 to the Imports of the package's DESCRIPTION, so that R loads R8 before the package. " %in%
      out,
    info = paste(out, collapse = "\n")
  )
})
