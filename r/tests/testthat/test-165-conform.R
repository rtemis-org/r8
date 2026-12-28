# test-165-conform.R
# ::R8::
# 2026- EDG rtemis.org

# `r8conform(x, S)` makes the changes that keep every value without a message:
# a `POSIXlt` read as a `POSIXct`, a character vector read as a factor of the
# declared levels, a nested struct constructed from a list, the names of a
# `type_btree_map()` sorted by code point, and the changes of storage that the
# type determines. The changes that discard part of the object are refused
# unless a permission argument asks for them, and the refusal suggests it: the
# removal of the names, a data frame's row names, and the other attributes
# beyond a value's stored form (`remove_attributes`), and the drop of the
# members that are not fields (`drop_members`). Under a permission, the call's
# one message of the class `r8_conversion` states each change. A classed
# vector or a matrix given for a type of plain vectors is refused with or
# without `remove_attributes`; a text outside the declared levels is refused
# as `not_a_level`; a list whose members are not each named once is refused.
# Construction refuses the names of a map in another order, and the refusal of
# attributes at construction and at a typed call suggests R's own expression.

conform_types <- function(ns) {
  declare_in(ns, {
    Inner <- new_struct("Inner", fields = list(a = type_double()))
    list(
      Inner = Inner,
      S = new_struct(
        "S",
        fields = list(
          w = type_vec(type_double()),
          d = field(type_date(allow_missing = TRUE), default = NA),
          g = optional(type_factor(c("lo", "hi"))),
          o = optional(type_factor_open()),
          tb = optional(type_table(columns = list(id = type_character()))),
          l = optional(type_vec(Inner)),
          inner = optional(Inner),
          site = field(type_character(allow_missing = TRUE), default = NA)
        )
      )
    )
  })
}

suggestions_of <- function(e) {
  vapply(e[["suggestions"]], `[[`, "", "text")
}

test_that("attributes beyond a stored form are refused, and removed under remove_attributes", {
  t <- conform_types("cf1")
  given <- list(w = c(a = 1, b = 2))
  e <- tryCatch(r8conform(given, t$S), error = identity)
  expect_s3_class(e, "r8_error_value_problems")
  expect_identical(e$problems$code, "unknown_attributes")
  expect_identical(e$problems$path, "/w")
  expect_match(
    conditionMessage(e),
    "  Received: the attribute \"names\"\n",
    fixed = TRUE
  )
  expect_identical(
    suggestions_of(e),
    "remove the names with `remove_attributes = TRUE` in `r8conform()`"
  )
  m <- signaled(x <- r8conform(given, t$S, remove_attributes = TRUE))
  expect_length(m, 1L)
  expect_identical(
    conditionMessage(m[[1L]]),
    paste0(
      "Converted 1 value given to `cf1::S`. [converted]\n",
      "  `w`: the attribute \"names\" removed [attributes_removed]\n"
    )
  )
  changes <- m[[1L]]$changes
  expect_identical(changes$code, "attributes_removed")
  expect_identical(changes$from, "names")
  expect_identical(changes$to, "none")
  expect_identical(x$w, c(1, 2))
  # verbosity = 0 removes them and signals nothing.
  expect_length(
    signaled(
      y <- r8conform(given, t$S, remove_attributes = TRUE, verbosity = 0L)
    ),
    0L
  )
  expect_identical(y, x)
})

test_that("a date keeps its class when its names are removed", {
  t <- conform_types("cf2")
  d <- structure(as.Date("2020-01-02"), names = "a")
  expect_error(
    r8conform(list(w = 1, d = d), t$S),
    class = "r8_error_value_problems"
  )
  x <- converted(r8conform(list(w = 1, d = d), t$S, remove_attributes = TRUE))
  expect_identical(x$d, as.Date("2020-01-02"))
})

test_that("the names of a list given for a vector, and row names, are attributes", {
  t <- conform_types("cf3")
  given <- list(
    w = 1,
    l = list(p = list(a = 1)),
    tb = data.frame(id = c("a", "b"), row.names = c("r1", "r2"))
  )
  e <- tryCatch(r8conform(given, t$S), error = identity)
  expect_setequal(e$problems$path, c("/l", "/tb"))
  expect_true(
    "remove the row names with `remove_attributes = TRUE` in `r8conform()`" %in%
      suggestions_of(e)
  )
  got <- conversion_lines(r8conform(given, t$S, remove_attributes = TRUE))
  expect_identical(
    got$lines,
    "  `tb` and `l`: attributes removed [attributes_removed]"
  )
  expect_s3_class(got$value$l[[1L]], "cf3::Inner")
  expect_null(names(got$value$l))
  expect_identical(attr(got$value$tb, "row.names"), 1:2)
})

test_that("a classed vector and a matrix are refused with or without remove_attributes", {
  S <- declare_in("cf4", {
    new_struct(
      "S",
      fields = list(v = type_vec(type_integer()), w = type_vec(type_double()))
    )
  })
  for (given in list(
    list(v = factor(c("10", "20")), w = 1),
    list(v = 1:2, w = matrix(1, 1, 1)),
    list(v = 1:2, w = structure(1, class = "difftime", units = "secs"))
  )) {
    for (permit in c(FALSE, TRUE)) {
      e <- tryCatch(
        r8conform(given, S, remove_attributes = permit),
        error = identity
      )
      expect_s3_class(e, "r8_error_value_problems")
      expect_identical(e$problems$code, "unknown_attributes")
      expect_false(any(grepl("remove_attributes", suggestions_of(e))))
    }
  }
  e <- tryCatch(
    r8conform(list(v = factor(c("10", "20")), w = 1), S),
    error = identity
  )
  expect_identical(
    suggestions_of(e),
    "give the factor's labels with `as.character()`"
  )
})

test_that("a member that is not a field is refused, and dropped under drop_members", {
  t <- conform_types("cf5")
  given <- list(w = 1, sitee = "a")
  e <- tryCatch(r8conform(given, t$S), error = identity)
  expect_identical(e$problems$code, "unknown_field")
  expect_identical(
    suggestions_of(e),
    c(
      "rename `sitee` to `site`",
      "drop the members that are not fields with `drop_members = TRUE` in `r8conform()`"
    )
  )
  got <- conversion_lines(r8conform(given, t$S, drop_members = TRUE))
  expect_identical(
    got$lines,
    "  `sitee`: a member that is not a field, dropped [members_dropped]"
  )
  expect_identical(got$value$site, NA_character_)
  # A list given for a nested struct.
  nested <- list(w = 1, inner = list(a = 1, b = 2))
  expect_error(r8conform(nested, t$S), class = "r8_error_value_problems")
  got <- conversion_lines(r8conform(nested, t$S, drop_members = TRUE))
  expect_identical(
    got$lines,
    "  `b`: a member that is not a field, dropped [members_dropped]"
  )
  expect_identical(got$value$inner, t$Inner(a = 1))
})

test_that("a list whose members are not each named once is refused", {
  t <- conform_types("cf6")
  for (given in list(list(w = 1, w = 2), list(w = 1, 2), list(1))) {
    e <- tryCatch(r8conform(given, t$S), error = identity)
    expect_s3_class(e, "r8_error_not_named_fields")
    expect_match(
      conditionMessage(e),
      "a list of fields, each named once",
      fixed = TRUE
    )
  }
})

test_that("the changes that keep every value are made without a message", {
  t <- conform_types("cf7")
  when <- as.POSIXlt("2024-01-01 12:00:00", tz = "UTC")
  S2 <- declare_in("cf7", {
    new_struct(
      "T",
      fields = list(t = type_posixct(zone = "UTC"), n = type_integer())
    )
  })
  x <- unconverted(r8conform(list(t = when, n = 2), S2))
  expect_identical(x$t, as.POSIXct(when))
  expect_identical(x$n, 2L)
  y <- unconverted(r8conform(
    list(w = 1L, g = c("hi", "lo", "hi"), inner = list(a = 1)),
    t$S
  ))
  expect_identical(y$w, 1)
  expect_identical(y$g, factor(c("hi", "lo", "hi"), levels = c("lo", "hi")))
  expect_identical(y$inner, t$Inner(a = 1))
})

test_that("the names of a btree map are sorted by code point, without a message", {
  S <- declare_in("cf10", {
    Inner <- new_struct(
      "Inner",
      fields = list(m = type_btree_map(type_double()))
    )
    new_struct(
      "S",
      fields = list(
        m = type_btree_map(type_double()),
        l = type_btree_map(type_vec(type_integer())),
        inner = optional(Inner)
      )
    )
  })
  given <- list(
    m = c(b = 2, B = 3, a = 1),
    l = list(z = 1:2, y = 3L),
    inner = list(m = c(y = 1, x = 2))
  )
  x <- unconverted(r8conform(given, S))
  expect_identical(x$m, c(B = 3, a = 1, b = 2))
  expect_identical(x$l, list(y = 3L, z = 1:2))
  expect_identical(x$inner$m, c(x = 2, y = 1))
  # verbosity = 0 sorts them too.
  y <- unconverted(r8conform(given, S, verbosity = 0L))
  expect_identical(y, x)
  # Construction sorts them with a message (`names_sorted`).
  z <- converted(S(m = given$m, l = given$l))
  expect_identical(z$m, x$m)
  expect_identical(z$l, x$l)
})

test_that("a text outside the declared levels is refused, never read as NA", {
  t <- conform_types("cf8")
  e <- tryCatch(
    r8conform(list(w = 1, g = c("hi", "mid", "md")), t$S),
    error = identity
  )
  expect_identical(e$problems$code, c("not_a_level", "not_a_level"))
  expect_identical(e$problems$path, c("/g/1", "/g/2"))
  expect_match(conditionMessage(e), "\"mid\", \"md\"", fixed = TRUE)
  # A missing text is a missing cell, which a factor field does not admit.
  e <- tryCatch(r8conform(list(w = 1, g = c("hi", NA)), t$S), error = identity)
  expect_s3_class(e, "r8_error_value_problems")
  expect_identical(e$problems$path, "/g/1")
  # The open type does not state the order of its levels.
  e <- tryCatch(r8conform(list(w = 1, o = c("a", "b")), t$S), error = identity)
  expect_identical(e$problems$code, "type_mismatch")
  expect_identical(
    suggestions_of(e),
    "make a factor of its levels in their order with `factor(x, levels = )`"
  )
})

test_that("construction and a typed call suggest R's own removal of attributes", {
  t <- conform_types("cf9")
  e <- tryCatch(t$S(w = c(a = 1)), error = identity)
  expect_identical(suggestions_of(e), "remove the names with `unname(x)`")
  e <- tryCatch(t$S(w = structure(1, comment = "x", foo = 2)), error = identity)
  expect_match(
    conditionMessage(e),
    "  Received: the attributes \"comment\" and \"foo\"",
    fixed = TRUE
  )
  expect_identical(
    suggestions_of(e),
    "remove the attributes with `attributes(x)[c(\"comment\", \"foo\")] <- NULL`"
  )
  e <- tryCatch(t$S(w = structure(1, foo = 2)), error = identity)
  expect_identical(
    suggestions_of(e),
    "remove the attribute with `attr(x, \"foo\") <- NULL`"
  )
  e <- tryCatch(
    t$S(w = 1, tb = data.frame(id = "a", row.names = "r")),
    error = identity
  )
  expect_identical(
    suggestions_of(e),
    "remove the row names with `rownames(x) <- NULL`"
  )
  f <- declare_in("cf9", {
    new_function(
      function(x = arg(type_vec(type_double()))) sum(x),
      name = "f",
      return_type = type_double()
    )
  })
  e <- tryCatch(f(c(a = 1)), error = identity)
  expect_s3_class(e, "r8_value_error")
  expect_identical(e$problems$code, "unknown_attributes")
  expect_true("remove the names with `unname(x)`" %in% suggestions_of(e))
  expect_identical(f(c(1, 2)), 3)
})

test_that("attributes are refused at a write, a variant, a result, and a column", {
  t <- conform_types("cf11")
  x <- t$S(w = 1)
  for (write in list(
    function(x) {
      x$w <- c(a = 1)
      x
    },
    function(x) {
      x[["w"]] <- c(a = 1)
      x
    }
  )) {
    e <- tryCatch(write(x), error = identity)
    expect_identical(e$problems$code, "unknown_attributes")
    expect_identical(suggestions_of(e), "remove the names with `unname(x)`")
  }
  expect_match(
    conditionMessage(e),
    "`cf11::S` from `x[[\"w\"]] <- value` has 1 invalid field.",
    fixed = TRUE
  )
  expect_identical(x$w, 1)
  E <- declare_in("cf11", {
    new_enum(
      "E",
      variants = list(B = variant(fields = list(v = type_vec(type_double()))))
    )
  })
  e <- tryCatch(E@B(v = c(a = 1)), error = identity)
  expect_identical(e$problems$code, "unknown_attributes")
  expect_identical(suggestions_of(e), "remove the names with `unname(x)`")
  f <- declare_in("cf11", {
    new_function(
      function(x = arg(type_double())) c(a = x),
      name = "f",
      return_type = type_vec(type_double())
    )
  })
  e <- tryCatch(f(1), error = identity)
  expect_s3_class(e, "r8_result_error")
  expect_identical(e$problems$code, "unknown_attributes")
  Tb <- declare_in("cf11", {
    new_table_type("Tb", columns = list(k = type_double()))
  })
  e <- tryCatch(Tb(k = structure(c(1, 2), foo = "x")), error = identity)
  expect_identical(e$problems$code, "unknown_attributes")
  expect_identical(
    suggestions_of(e),
    "remove the attribute with `attr(x, \"foo\") <- NULL`"
  )
  d <- data.frame(k = c(1, 2))
  d$k <- structure(c(1, 2), foo = "x")
  e <- tryCatch(r8convert(d, Tb), error = identity)
  expect_identical(e$problems$code, "unknown_attributes")
  tb <- Tb(k = c(1, 2))
  e <- tryCatch(
    {
      tb$k <- structure(c(3, 4), foo = "x")
      tb
    },
    error = identity
  )
  expect_identical(e$problems$code, "unknown_attributes")
  e <- tryCatch(r8set(tb, list(k = c(a = 3, b = 4))), error = identity)
  expect_identical(e$problems$code, "unknown_attributes")
  expect_true("remove the names with `unname(x)`" %in% suggestions_of(e))
})

# `Node`, a struct that holds itself: in an option, in a list, and beside a
# factor, a list of factors, and a list of vectors.
node_type <- function(ns) {
  declare_in(ns, {
    Node <- new_struct("Node", fields = list(x = type_double()))
    level <- type_factor(c("lo", "hi"))
    new_struct(
      "Node",
      fields = list(
        x = type_double(min = 0),
        below = optional(Node),
        all = optional(type_vec(Node)),
        g = optional(level),
        gs = optional(type_vec(level)),
        v = optional(type_vec(type_vec(type_double())))
      )
    )
  })
}

test_that("nested structs are constructed from lists at every depth", {
  Node <- node_type("cf11")
  x <- unconverted(r8conform(
    list(
      x = 1,
      below = list(x = 2, below = list(x = 3, g = c("hi", "lo"))),
      all = list(list(x = 4), list(x = 5, all = list(list(x = 6))))
    ),
    Node
  ))
  expect_identical(
    x$below$below,
    Node(x = 3, g = factor(c("hi", "lo"), levels = c("lo", "hi")))
  )
  expect_identical(x$all[[1L]], Node(x = 4))
  expect_identical(x$all[[2L]]$all, list(Node(x = 6)))
  # A value of the struct is taken as given, beside lists.
  y <- unconverted(r8conform(
    list(x = 1, all = list(Node(x = 2), list(x = 3))),
    Node
  ))
  expect_identical(y$all, list(Node(x = 2), Node(x = 3)))
})

test_that("a fault of a nested struct is refused at the struct, by its own path", {
  Node <- node_type("cf12")
  refused <- function(given) {
    e <- tryCatch(r8conform(given, Node), error = identity)
    expect_s3_class(e, "r8_error_value_problems")
    e$problems[c("path", "code")]
  }
  one <- function(path, code) list(path = path, code = code)
  expect_identical(
    as.list(refused(list(x = 1, below = list(x = 2, below = list(x = -3))))),
    one("/x", "below_min")
  )
  # The first struct with a fault ends the call, before its parent's faults.
  expect_identical(
    as.list(refused(list(
      x = -1,
      all = list(list(x = 2), list(x = 3, g = "mid"))
    ))),
    one("/g/0", "not_a_level")
  )
  # A list without a name of its own for each member is no struct's list.
  expect_identical(
    as.list(refused(list(x = 1, below = list(1)))),
    one("/below", "type_mismatch")
  )
})

test_that("an Rle keeps the class of its values", {
  S <- declare_in(
    "cf_rle",
    new_struct(
      "S",
      fields = list(g = type_factor(c("lo", "hi")), d = type_vec(type_double()))
    )
  )
  methods::setClass(
    "Rle",
    methods::representation(values = "ANY", lengths = "integer"),
    where = environment()
  )
  # The coercion of S4Vectors, which drops the class of the values.
  methods::setAs(
    "Rle",
    "vector",
    function(from) as.vector(rep(from@values, from@lengths)),
    where = environment()
  )
  rle_of <- function(values) {
    methods::new("Rle", values = values, lengths = rep(2L, length(values)))
  }
  problem <- function(g, d) {
    e <- tryCatch(r8conform(list(g = g, d = d), S), error = identity)
    e$problems[c("path", "code")]
  }
  expect_identical(
    as.list(problem(rle_of(factor(c("hi", "lo"), c("hi", "lo"))), 1)),
    list(path = "/g", code = "levels_order")
  )
  p <- problem("lo", rle_of(as.Date("2026-01-01")))
  expect_identical(p$path, "/d")
  given <- list(g = rle_of(factor("hi", c("lo", "hi"))), d = rle_of(1))
  x <- unconverted(r8conform(given, S))
  expect_identical(x$g, factor(c("hi", "hi"), c("lo", "hi")))
})

test_that("the attributes of texts given for a factor are refused, and removed under remove_attributes", {
  S <- declare_in(
    "cf_texts",
    new_struct("S", fields = list(g = type_factor(c("lo", "hi"))))
  )
  codes <- function(expr) tryCatch(expr, error = function(e) e$problems$code)
  labeled <- structure(c("lo", "hi"), label = "Severity")
  named <- c(a = "lo", b = "hi")
  square <- matrix(c("lo", "hi"), nrow = 1L)
  for (g in list(labeled, named, square)) {
    expect_identical(codes(S(g = g)), "unknown_attributes")
    expect_identical(codes(r8conform(list(g = g), S)), "unknown_attributes")
  }
  for (g in list(labeled, named)) {
    m <- signaled(x <- r8conform(list(g = g), S, remove_attributes = TRUE))
    expect_length(m, 1L)
    expect_identical(m[[1L]]$changes$code, "attributes_removed")
    expect_identical(x$g, factor(c("lo", "hi"), levels = c("lo", "hi")))
  }
  expect_identical(
    codes(r8conform(list(g = square), S, remove_attributes = TRUE)),
    "unknown_attributes"
  )
})

test_that("the elements of a list take the step of their type", {
  Node <- node_type("cf13")
  methods::setClass(
    "Rle",
    methods::representation(values = "ANY", lengths = "integer"),
    where = environment()
  )
  rle_of <- function(values, lengths) {
    methods::new("Rle", values = values, lengths = lengths)
  }
  level <- function(x) factor(x, levels = c("lo", "hi"))
  x <- unconverted(r8conform(
    list(
      x = 1,
      g = rle_of(c("hi", "lo"), 2:1),
      gs = list("lo", rle_of("hi", 2L), level("hi")),
      v = list(rle_of(c(1, 2), 2:1), 3)
    ),
    Node
  ))
  expect_identical(x$g, level(c("hi", "hi", "lo")))
  expect_identical(x$gs, list(level("lo"), level(c("hi", "hi")), level("hi")))
  expect_identical(x$v, list(c(1, 1, 2), 3))
})

test_that("the steps of a struct's fields are read once in a call", {
  Node <- node_type("cf14")
  asked <- character()
  steps <- R8:::r8_conform_fields
  testthat::local_mocked_bindings(
    r8_conform_fields = function(name) {
      asked <<- c(asked, name)
      steps(name)
    },
    .package = "R8"
  )
  r8conform(list(x = 1, all = lapply(1:20 + 0, function(i) list(x = i))), Node)
  expect_identical(asked, "cf14::Node")
})

test_that("a type that is not registered is refused", {
  token <- R8:::r8_registry_save()
  Gone <- declare_in(
    "cf15",
    new_struct("Gone", fields = list(x = type_double()))
  )
  R8:::r8_registry_restore(token)
  expect_error(
    r8conform(list(x = 1), Gone),
    class = "r8_error_unknown_type"
  )
})

test_that("r8conform() checks its arguments as a typed function", {
  S <- declare_in("cf16", new_struct("S", fields = list(x = type_double())))
  expect_s3_class(r8conform, "r8_function")
  e <- expect_error(
    r8conform(list(x = 1, y = 2), S, drop_members = "yes"),
    class = "r8_error_value_problems_argument"
  )
  expect_identical(e$function_name, "R8::conform")
  expect_match(conditionMessage(e), "`drop_members`", fixed = TRUE)
  expect_identical(
    converted(r8conform(list(x = 1, y = 2), S, drop_members = TRUE)),
    S(x = 1)
  )
  # A field type is no struct type.
  expect_error(
    r8conform(list(x = 1), type_double()),
    class = "r8_error_not_struct_type"
  )
})
