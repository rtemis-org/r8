# test-108-words.R
# ::R8::
# 2026- EDG rtemis.org

# R8's words in the arguments that take them: a bare `arg()` as a parameter's
# declaration, `calc()` in `compute`, `rust()` as a function's whole body, and the
# words of the declarations' arguments, such as `field()` in `fields`.
#
# Each word is called under another package's function of its name, under the
# caller's own function, and where R finds no function of the name, directly, in
# lapply(), and in a wrapper. A package is a list attached as `package:demo`.

# Evaluates `expr` where the functions of `fns` are attached as `name`, before
# R8, outside any namespace.
attached <- function(fns, expr, name = "package:demo") {
  attach(fns, name = name, warn.conflicts = FALSE)
  on.exit(detach(name, character.only = TRUE))
  op <- options(r8.namespace = "words")
  on.exit(options(op), add = TRUE)
  eval(substitute(expr), new.env(parent = globalenv()))
}

# Evaluates `expr` where base R alone is visible.
without_r8 <- function(expr) {
  op <- options(r8.namespace = "words")
  on.exit(options(op))
  base <- list2env(
    as.list(baseenv(), all.names = TRUE),
    parent = emptyenv()
  )
  eval(substitute(expr), new.env(parent = base))
}

# An environment that R takes for the namespace of the package `demo`.
demo_namespace <- function(...) {
  ns <- list2env(list(...), parent = globalenv())
  ns[[".__NAMESPACE__."]] <- list2env(
    list(spec = c(name = "demo", version = "1.0")),
    parent = emptyenv()
  )
  ns
}

ambiguous <- function(expr) {
  expect_error(expr, class = "r8_error_word_ambiguous")
}

test_that("a bare arg() that names no function is R8's, and gives the parameter its type", {
  p <- without_r8(R8::params(x, n = arg(R8::type_integer(), 1L)))
  expect_identical(p[["types"]][[2L]], type_integer())
  expect_identical(p[["constants"]][[2L]], list(1L))
  expect_error(
    without_r8(R8::params(x, n = c(arg(R8::type_integer()), 1L))),
    class = "r8_error_param_arg_nested"
  )
  f <- without_r8(
    R8::new_function("f", function(n = arg(R8::type_integer(), 1L)) n)
  )
  expect_identical(f(), 1L)
  expect_error(f("a"), class = "r8_error_value_problems_argument")
})

test_that("a bare arg() that finds another function than R8's is refused", {
  mask <- list(arg = function(...) 7)
  ambiguous(attached(mask, params(x, n = arg(type_integer(), 1L))))
  ambiguous(attached(
    mask,
    new_function("f", function(n = arg(type_integer())) n)
  ))
  ambiguous(attached(
    mask,
    lapply(1:2, function(i) params(x, n = arg(type_integer())))
  ))
  ambiguous(attached(mask, {
    declare <- function() params(x, n = arg(type_integer()))
    declare()
  }))
  ambiguous(attached(list(), {
    arg <- function(...) 7
    params(x, n = arg(type_integer(), 1L))
  }))
  p <- attached(mask, R8::params(x, n = R8::arg(type_integer(), 1L)))
  expect_identical(p[["types"]][[2L]], type_integer())
})

test_that("the refusal takes its place among those of the other parameters", {
  expect_error(
    attached(
      list(arg = function(...) 7),
      params(x, m = c(R8::arg(type_integer()), 1L), n = arg(type_integer()))
    ),
    class = "r8_error_param_arg_nested"
  )
})

test_that("an alias of arg(), and a value named `arg`, leave the word R8's", {
  p <- attached(list(), {
    arg <- 3
    declared <- R8::arg
    params(x, n = arg(type_integer(), 1L), m = declared(type_double()))
  })
  expect_identical(p[["types"]][[2L]], type_integer())
  expect_identical(p[["types"]][[3L]], type_double())
  p <- attached(list(), {
    arg <- R8::arg
    params(x, n = arg(type_integer(), 1L))
  })
  expect_identical(p[["types"]][[2L]], type_integer())
})

test_that("a name of R8 in an argument that does not take it is plain R", {
  p <- attached(list(arg = function(...) 7, calc = function(...) 8), {
    rule <- function(...) 9
    params(x, a = calc(3), b = rule(3), c = list(arg(3)))
  })
  expect_identical(
    p[["formals"]][-1L],
    list(a = quote(calc(3)), b = quote(rule(3)), c = quote(list(arg(3))))
  )
  # A method's formals take no arg().
  own <- new.env(parent = baseenv())
  own[["arg"]] <- function(...) 7
  expect_false(calls_arg(quote(arg(3)), own))
  expect_true(calls_arg(quote(arg(3)), environment(arg)))
  expect_true(without_r8({
    here <- environment()
    R8:::calls_arg(quote(arg(3)), here)
  }))
})

test_that("a bare calc() in `compute` is R8's under a package's mask, and where R finds none", {
  expected <- field(
    type_double(allow_missing = TRUE),
    compute = calc(mg / 1000)
  )
  mask <- list(calc = function(...) "masked")
  expect_identical(
    attached(
      mask,
      field(type_double(allow_missing = TRUE), compute = calc(mg / 1000))
    ),
    expected
  )
  expect_identical(
    without_r8(
      R8::field(
        R8::type_double(allow_missing = TRUE),
        compute = calc(mg / 1000)
      )
    ),
    expected
  )
  # `val()` of the expression reads the caller's variables.
  scaled <- attached(
    mask,
    lapply(c(10, 1000), function(k) {
      field(type_double(allow_missing = TRUE), compute = calc(mg / val(k)))
    })
  )
  expect_identical(scaled[[2L]], expected)
  expect_false(identical(scaled[[1L]], expected))
  # A variable named `calc` is no function, and R's own error refuses a call
  # that finds a missing argument of the name.
  around <- function(calc) {
    field(type_double(allow_missing = TRUE), compute = calc(mg / 1000))
  }
  expect_identical(around(3), expected)
  expect_error(around(), class = "missingArgError")
  # A wrapper's own argument holds what the caller's call gave.
  computed <- function(compute) {
    field(type_double(allow_missing = TRUE), compute = compute)
  }
  expect_identical(computed(calc(mg / 1000)), expected)
  expect_error(
    attached(mask, {
      computed <- function(compute) {
        field(type_double(allow_missing = TRUE), compute = compute)
      }
      computed(calc(mg / 1000))
    }),
    class = "r8_error_argument_not_calc"
  )
  ambiguous(attached(list(), {
    calc <- function(...) "own"
    field(type_double(allow_missing = TRUE), compute = calc(mg / 1000))
  }))
})

test_that("a whole body rust() is R8's where R finds none, and is refused under another function", {
  expect_identical(without_r8(R8:::rust_place(function(x) rust())), "whole")
  expect_identical(
    without_r8(R8:::rust_place(function(x) {
      rust()
    })),
    "whole"
  )
  mask <- list(rust = function(...) "masked")
  ambiguous(attached(mask, new_function("f", function(x) rust())))
  ambiguous(attached(
    mask,
    new_function("f", function(x) {
      rust()
    })
  ))
  ambiguous(attached(mask, lapply("f", new_function, fn = function(x) rust())))
  ambiguous(attached(list(), {
    rust <- function() "own"
    new_function("f", function(x) rust())
  }))
  # In a part of a body, another function of the name is plain R.
  expect_identical(
    attached(mask, new_function("f", function(x) paste(rust(), x))("x")),
    "masked x"
  )
  expect_error(
    attached(mask, new_function("g", function(x) R8::rust())),
    class = "r8_error_rust_body_outside_package"
  )
})

test_that("the refusal names the argument and where the function found is", {
  text <- function(expr) conditionMessage(ambiguous(expr))
  declare <- quote(params(x, n = arg(type_integer())))
  own <- function(...) 7
  mask <- list(arg = own)
  write <- "\n  Suggestion: write `R8::arg()` to call R8's function;"
  rename <- "\n              rename your function `arg()`"
  message <- function(found, ...) {
    paste0(
      "`n` must use R8's `arg()`, not ",
      found,
      ". [word_ambiguous]",
      ...
    )
  }
  expect_identical(
    text(attached(mask, params(x, n = arg(type_integer())))),
    message(
      "the function `arg()` of the package 'demo'",
      write,
      "\n              write `demo::arg()` to call the function of 'demo'"
    )
  )
  expect_identical(
    text(attached(mask, params(x, n = arg(type_integer())), "helpers")),
    message(
      "the function `arg()` of 'helpers', which you attached",
      write,
      "\n              rename the function `arg()` in 'helpers'"
    )
  )
  expect_identical(
    text(eval(declare, list(arg = own), globalenv())),
    message(
      "your own function `arg()`, defined in the function that contains this call",
      write,
      rename
    )
  )
  expect_identical(
    text(eval(declare, new.env(parent = demo_namespace(arg = own)))),
    message(
      "the function `arg()` of your package 'demo'",
      write,
      "\n              rename the function `arg()` of your package"
    )
  )
  assign("arg", own, envir = globalenv())
  on.exit(rm("arg", envir = globalenv()))
  expect_identical(
    text(eval(declare, globalenv())),
    message(
      "the function `arg()` that you defined in the global environment",
      write,
      rename
    )
  )
  # The imports of a package hold another package's function.
  imports <- structure(
    list2env(list(rust = tools::file_ext), parent = globalenv()),
    name = "imports:demo"
  )
  f <- function(x) rust()
  environment(f) <- imports
  expect_match(
    text(rust_place(f)),
    "`fn` must use R8's `rust()`, not the function `rust()` of the package 'tools'.",
    fixed = TRUE
  )
})

# The words that each argument takes, stated here apart from the table that the
# declarations read.
types <- grep("^type_", getNamespaceExports("R8"), value = TRUE)
types <- c("optional", "host_class", types)
taken <- list(
  params = "params",
  fields = c("field", types),
  required_fields = c("field", types),
  variants = "variant",
  columns = c("column", "field", types),
  rules = "rule",
  ensures = "rule",
  methods = "trait_method",
  type = types,
  keys = types,
  return_type = types,
  types = types,
  against = types,
  `R8::filter$rule` = "rule",
  `R8::summarize$aggregates` = c("calc", "calcs"),
  `R8::pivot$aggregates` = c("calc", "calcs"),
  `R8::Tabular|to_raven$types` = types,
  `R8::Tabular|to_raven$rules` = "rule"
)
# Those that also take plain values, which refuse a package's function as well.
plain <- list(
  target = types,
  source = types,
  `R8::set$values` = c("calc", "calcs"),
  `R8::unpivot$columns` = "each",
  `R8::select|select$columns` = "each",
  `R8::drop|drop$columns` = "each",
  `R8::map|map$f` = "calc"
)
words <- unique(unlist(c(taken, plain)))

# Calls that write a word in each argument of `taken`, then of `plain`.
declarations <- expression(
  R8::new_struct(
    "S",
    fields = list(
      a = field(type_double()),
      b = R8::field(optional(type_btree_map(
        type_date(),
        keys = type_character()
      )))
    ),
    rules = list(rule(a > 1))
  ),
  R8::new_enum(
    "E",
    variants = list(
      A = variant(),
      B = variant(fields = list(a = type_double()), rules = list(rule(a > 1)))
    )
  ),
  R8::new_table_type(
    "T",
    columns = list(a = column(type_double()), b = field(type_integer())),
    rules = list(rule(a > 1))
  ),
  R8::type_table(columns = list(a = type_double()), rules = list(rule(a > 1))),
  R8::generic(
    "g",
    params(x, n = R8::arg(type_double(), 1)),
    return_type = type_double(),
    rules = list(rule(n > 0))
  ),
  R8::new_trait(
    "Tr",
    methods = list(
      m = trait_method(
        params(x, n = R8::arg(type_integer())),
        return_type = type_double(),
        rules = list(rule(n > 0))
      )
    ),
    required_fields = list(a = field(type_double()), b = type_integer())
  ),
  R8::new_function(
    "f",
    function(x = R8::arg(type_matrix(type = type_double()))) 1,
    rules = list(rule(nrow(x) > 0)),
    ensures = list(rule(.result > 0)),
    return_type = type_double()
  ),
  R8::impl_method(function(x) 1, return_type = type_double()),
  {
    h <- R8::generic("h", params(x), return_type = type_double())
    H <- R8::new_struct("H", fields = list(a = type_double()))
    R8::implement(h, H, return_type = type_double()) <- function(x) 1
  }
)

table_calls <- expression(
  R8::r8filter(R8::Raven(a = 1), rule(a > 1)),
  R8::r8dry_run(R8::r8filter(R8::Raven(a = 1), rule(a > 1))),
  R8::r8explain(R8::r8summarize(R8::Raven(a = 1), calcs(m = mean(a)))),
  R8::r8summarize(R8::Raven(a = 1), list(m = calc(mean(a)))),
  R8::r8summarize(R8::Raven(a = 1), calcs(m = mean(a))),
  R8::r8pivot(
    R8::Raven(a = 1, g = "x"),
    "g",
    aggregates = calcs(n()),
    by = "a"
  ),
  R8::r8set_types(R8::Raven(a = 1), types = list(a = type_double())),
  R8::r8to_raven(
    data.frame(a = 1),
    types = list(a = type_double()),
    rules = list(rule(a > 0))
  ),
  R8::r8validate(R8::Raven(a = 1), rules = list(rule(a > 0))),
  R8::r8check(R8::Raven(a = 1), rules = list(rule(a > 0))),
  R8::r8read_table(
    csv,
    type = type_table(columns = list(a = type_double())),
    verbosity = 0L
  ),
  R8::r8read_table(csv, filter = rule(a > 0), verbosity = 0L),
  R8::r8check_file(csv, type_table(columns = list(a = type_double())))
)
plain_calls <- expression(
  R8::r8set(R8::Raven(a = 1), list(b = calc(a, type = type_double()))),
  R8::r8set(R8::Raven(a = 1), calcs(b = a * 2)),
  R8::r8select(R8::Raven(a = 1), each("a")),
  R8::r8dry_run(R8::r8drop(R8::Raven(a = 1, b = 2), each("a"))),
  R8::r8unpivot(R8::Raven(a = 1), each("a")),
  R8::r8map(R8::Raven(a = 1), calc(mean(each("a")))),
  R8::From(type_vec(type_double())),
  R8::impl(R8::new_trait("Shown"), target = host_class("words_host"))
)

masks <- function(words) {
  sapply(words, function(w) function(...) "masked", simplify = FALSE)
}

test_that("each argument takes its words, and no other word of R8", {
  scan <- function(argument, word, env) {
    r8_scan_words(argument, call(word), env, asNamespace("R8"))
  }
  package <- structure(
    list2env(masks(words), parent = baseenv()),
    name = "imports:demo"
  )
  own <- list2env(masks(words), parent = baseenv())
  for (argument in names(c(taken, plain))) {
    for (word in words) {
      takes <- word %in% c(taken, plain)[[argument]]
      own_call <- if (takes) str2lang(paste0("R8::", word, "()"))
      masked <- scan(argument, word, package)
      if (takes && argument %in% names(plain)) {
        expect_s3_class(masked, "r8_refused")
      } else {
        expect_identical(masked, own_call, info = word)
      }
      expect_identical(scan(argument, word, baseenv()), own_call, info = word)
      expect_null(scan(argument, word, asNamespace("R8")), info = word)
      refused <- inherits(scan(argument, word, own), "r8_refused")
      expect_identical(refused, takes, info = word)
    }
  }
})

test_that("a call's words are R8's under a package's mask, and where R finds none", {
  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(csv))
  writeLines(c("a", "1"), csv)
  for (e in as.list(c(declarations, table_calls))) {
    e <- do.call(substitute, list(e, list(csv = csv)))
    expect_no_error(eval(bquote(attached(masks(words), .(e)))))
    expect_no_error(eval(bquote(without_r8(.(e)))))
    bare <- setdiff(all.names(e), as.character(e[[1L]]))
    for (word in intersect(bare, words)) {
      own <- bquote({
        .(as.name(word)) <- function(...) "own"
        .(e)
      })
      ambiguous(eval(bquote(attached(list(), .(own)))))
    }
  }
})

test_that("the rules of r8validate() are R8's beside a type", {
  expect_no_error(attached(
    masks(words),
    R8::r8validate(
      R8::Raven(a = 1),
      type = R8::type_table(columns = list(a = R8::type_double())),
      rules = list(rule(a > 0))
    )
  ))
})

test_that("a word in an argument that also takes plain values is refused under a mask", {
  for (e in as.list(plain_calls)) {
    ambiguous(eval(bquote(attached(masks(words), .(e)))))
    expect_no_error(eval(bquote(without_r8(.(e)))))
  }
})

test_that("a refusal suggests R8's function or trait where a name finds another", {
  # The first suggestion of the refusal `code` of `expr`, evaluated beside
  # functions and objects of R8's names.
  first <- function(expr, code, own = masks(words)) {
    own <- c(own, list(Table = 1, Print = 1, x = R8::Raven(a = 1:2)))
    frame <- list2env(own, parent = globalenv())
    e <- expect_error(
      eval(substitute(expr), frame),
      class = paste0("r8_error_", code)
    )
    texts <- vapply(e[["suggestions"]], `[[`, "", "text")
    # No other suggestion writes a name that finds another's.
    masked <- setdiff(names(own), "x")
    bare <- paste0(
      "(?<![\\w.:])(",
      paste(masked, collapse = "|"),
      ")(?![\\w.])"
    )
    expect_false(any(grepl(bare, texts[-1L], perl = TRUE)))
    texts[[1L]]
  }
  local <- ", defined in the function that contains this call"
  finds <- function(call, word) {
    paste0(
      call,
      " to call R8's function: this call finds your own function `",
      word,
      "()`",
      local
    )
  }
  expect_identical(
    first(R8::type_dyn(Table), "dyn_of_invalid"),
    paste0(
      "R8::type_dyn(R8::Table) to use R8's trait: this call finds your own object `Table`",
      local
    )
  )
  expect_match(
    first(R8::impl(Print, target = R8::Raven), "not_trait"),
    "R8::impl(R8::Print, target = R8::Raven) to use R8's trait",
    fixed = TRUE
  )
  expect_identical(
    first(R8::r8rules(type_table()), "not_rules_holder"),
    finds("R8::r8rules(R8::type_table())", "type_table")
  )
  expect_identical(
    first(R8::r8validate(x, type = type_table()), "not_table_type"),
    finds("R8::r8validate(x, type = R8::type_table())", "type_table")
  )
  expect_identical(
    first(
      R8::r8set(x, list(b = 1), types = list(b = type_double())),
      "not_column_types"
    ),
    finds(
      "R8::r8set(x, list(b = 1), types = list(b = R8::type_double()))",
      "type_double"
    )
  )
  # A refused argument without such a name keeps its own suggestions.
  e <- expect_error(R8::type_dyn(1), class = "r8_error_dyn_of_invalid")
  expect_length(e[["suggestions"]], 0L)
})

test_that("a bare rule() as the rows of a table's index is R8's", {
  x <- R8::Raven(a = 1:3, b = c(1, 2, 3))
  written <- R8::Raven(a = 1:3, b = c(1, 0, 0))
  reads <- bquote({
    x <- .(x)
    x[rule(a > 1L), ]
  })
  writes <- bquote({
    x <- .(x)
    x[rule(a > 1L), "b"] <- 0
    x
  })
  for (e in list(reads, writes)) {
    result <- if (identical(e, reads)) x[2:3, ] else written
    expect_equal(eval(bquote(attached(masks("rule"), .(e)))), result)
    expect_equal(eval(bquote(without_r8(.(e)))), result)
    own <- bquote({
      rule <- function(...) 1L
      .(e)
    })
    ambiguous(eval(bquote(attached(list(), .(own)))))
  }
  # In a function, with its local variable.
  above <- function(x, low) x[rule(a > val(low)), ]
  clear <- function(x, low) {
    x[rule(a > val(low)), "b"] <- 0
    x
  }
  environment(above) <- environment(clear) <- globalenv()
  other <- list(rule = function(...) 2:3)
  expect_equal(eval(bquote(attached(other, .(above)(.(x), 1L)))), x[2:3, ])
  expect_equal(eval(bquote(attached(other, .(clear)(.(x), 1L)))), written)
  # A qualified call, a call within another, the columns, the value, and a plain
  # index are R's.
  plain <- function(e) eval(bquote(attached(other, .(e))))
  demo <- list(rule = function(...) 1L)
  expect_equal(plain(bquote(.(x)[.(demo)$rule(a > 1L), ])), x[1L, ])
  expect_equal(plain(bquote(.(x)[c(rule(), 1L), ])), x[c(2L, 3L, 1L), ])
  expect_equal(plain(bquote(.(x)[1:2, rule()[[1L]]])), x[1:2, "b"])
  expect_equal(plain(bquote(.(x)[1:2, ])), R8::Raven(a = 1:2, b = c(1, 2)))
  value <- quote({
    x[2:3, "b"] <- rule() * 0
    x
  })
  expect_equal(
    plain(bquote({
      x <- .(x)
      .(value)
    })),
    written
  )
})

test_that("each argument whose help names a word of R8 takes it", {
  # The pages and arguments whose help names a word that they do not take.
  exceptions <- c(
    # A type or an expression of another argument, or of the value.
    "^r8(check|infer|set_types|to_raven|validate|write_table) x$",
    "^(column extensions|field (default|extensions)|new_struct defaults)$",
    "^(arg columns_of|calc names|new_trait tag|r8map args|rule id)$",
    "^(r8from_json load|r8to_json_schema closed|type_posixct_open .*)$",
    # Expressions that the function captures.
    "^calcs \\.\\.\\.$",
    # A scan adds 17% to a call of r8rules(), 9% to one of r8validate() with a
    # type, and 2.1% to one of r8set() with a vector (bench/words.R).
    "^(r8rules x|r8set types|r8validate type)$",
    # A type constructor scans nothing of its own; the call around it does.
    "^type_((btree|index)_map keys|sparse_matrix type)$"
  )
  any_word <- paste(c(words, "arg", "rust"), collapse = "|")
  open <- unlist(lapply(help_pages(), function(page) {
    tags <- vapply(page, attr, "", "Rd_tag")
    text <- function(x) paste(unlist(x), collapse = "")
    if (any(vapply(page[tags == "\\keyword"], text, "") == "internal")) {
      return(NULL)
    }
    items <- unlist(page[tags == "\\arguments"], recursive = FALSE)
    items <- Filter(function(i) identical(attr(i, "Rd_tag"), "\\item"), items)
    help <- vapply(items, function(i) text(i[[2L]]), "")
    states <- grepl("word_ambiguous", help, fixed = TRUE)
    names <- grepl(sprintf("\\b(%s)\\(", any_word), help)
    arguments <- vapply(items, function(i) text(i[[1L]]), "")
    paste(text(page[tags == "\\name"]), arguments)[names & !states]
  }))
  excepted <- lapply(exceptions, grep, open, value = TRUE)
  expect_true(all(lengths(excepted) > 0L))
  expect_identical(setdiff(open, unlist(excepted)), character())
})

test_that("a word outside the arguments that take it, and in another call, is plain R", {
  mask <- list(field = function(...) "text")
  S <- attached(
    mask,
    new_struct(
      "S",
      fields = lapply(c(a = 1), function(i) R8::field(type_double())),
      description = field()
    )
  )
  expect_identical(S(a = 1)$a, 1)
  expect_error(
    attached(mask, new_struct("S", fields = c(a = field()))),
    class = "r8_declaration_error"
  )
})

test_that("a word in an argument given through `...` is R8's from R 4.6 on", {
  declare <- quote(attached(
    list(field = function(...) "masked"),
    lapply("S", new_struct, fields = list(a = field(type_double())))
  ))
  if (getRversion() >= "4.6.0") {
    expect_identical(eval(declare)[[1L]](a = 1)$a, 1)
  } else {
    expect_error(eval(declare), class = "r8_declaration_error")
  }
})
