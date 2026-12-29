# test-120-update.R
# ::R8::
# 2026- EDG rtemis.org

# Values of another declaration of their type than the registered one: what
# reads them, what refuses them, and what r8update() does with them. The
# scenarios tell the same of users' work.

other <- "r8_other_declaration_error"

test_that("a declaration whose differences have no part in a value is the same", {
  struct <- function(a) {
    declare_in("up1", new_struct("S", fields = list(a = a)))
  }
  x <- struct(type_double())(a = 1)
  for (f in list(
    field(type_double(), default = 2),
    field(type_double(), description = "Other."),
    field(type_double(), sensitive = TRUE),
    field(type_double(), extensions = list("up1:note" = 1))
  )) {
    S <- struct(f)
    expect_identical(r8validate(x), x)
    expect_identical(r8update(x), x)
    y <- x
    y$a <- 3
    marked <- inherits(f, "r8_field") && isTRUE(unclass(f)[["sensitive"]])
    expect_identical(if (marked) r8expose(y, "a") else y$a, 3)
  }
})

test_that("a value of another declaration is read, shown, and not used", {
  S <- declare_in("up2", {
    S <- new_struct("S", fields = list(a = type_double(), b = type_character()))
    implement(format, S) <- function(x, ...) paste("the text of", x$b)
    S
  })
  x <- S(a = 1, b = "b")
  expect_identical(format(x), "the text of b")
  declare_in("up2", {
    new_struct(
      "S",
      fields = list(a = field(type_double(), unit = "kg"), b = type_character())
    )
  })
  # What looks.
  expect_identical(x$a, 1)
  expect_identical(x[["b"]], "b")
  expect_identical(x["a"], list(a = 1))
  expect_identical(as.list(x), list(a = 1, b = "b"))
  expect_identical(names(x), c("a", "b"))
  expect_identical(lapply(x, identity), list(a = 1, b = "b"))
  expect_identical(attributes(x)$class, c("up2::S", "r8_value"))
  shown <- format(x)
  expect_match(shown, "a: 1", all = FALSE)
  expect_match(shown, "`a` was without a unit, and is in `kg`", all = FALSE)
  expect_output(print(x), "Made with another declaration of `up2::S`")
  expect_output(str(x), "a  double +1")
  # What uses.
  expect_error(r8validate(x), class = "r8_error_value_problems")
  expect_error(r8hash(x), class = "r8_error_value_problems")
  expect_error(r8to_json(x), class = "r8_error_value_problems")
  expect_error(r8resolve(x), class = "r8_error_declaration_changed")
  expect_error(r8equal(x, x), class = "r8_error_declaration_changed")
  expect_error(x == x, class = "r8_error_declaration_changed")
  expect_error(x$a <- 2, class = "r8_error_value_problems")
  expect_error(x["a"] <- list(2), class = "r8_error_value_problems")
  expect_error(r8update(x), class = "r8_error_update_refused")
})

test_that("a function that takes or returns a type refuses a value of another declaration", {
  out <- declare_in("up3", {
    A <- new_struct("A", fields = list(a = type_double()))
    B <- new_struct("B", fields = list(b = type_double()), extends = A)
    one <- generic("one", params(x))
    implement(one, A) <- function(x) x$a
    two <- generic("two", params(x, y), dispatch = c("x", "y"))
    implement(two, A, A) <- function(x, y) x$a + y$a
    list(A = A, B = B, one = one, two = two)
  })
  a <- out$A(a = 1)
  b <- out$B(a = 1, b = 2)
  expect_identical(c(out$one(a), out$one(b), out$two(a, b)), c(1, 1, 2))
  declare_in("up3", {
    B <- new_struct(
      "B",
      fields = list(b = field(type_double(), unit = "m")),
      extends = out$A
    )
  })
  expect_identical(out$one(a), 1)
  expect_error(out$one(b), class = "r8_error_declaration_changed_dispatch")
  expect_error(out$two(a, b), class = "r8_error_declaration_changed_dispatch")
  expect_error(r8upcast(b, out$A), class = "r8_error_declaration_changed")
  # An index that held the method of the value's type is not used.
  expect_error(out$one(b), class = "r8_error_declaration_changed_dispatch")
})

test_that("r8update() converts the values that a value holds", {
  types <- function(unit = NULL, ...) {
    fields <- list(x = field(type_double(), unit = unit), ...)
    declare_in("up4", {
      P <- new_struct("P", fields = fields)
      K <- new_enum(
        "K",
        variants = list(
          One = variant(fields = list(p = P)),
          Nothing = variant()
        )
      )
      H <- new_struct(
        "H",
        fields = list(
          p = P,
          ps = type_vec(P),
          map = type_index_map(P),
          k = K,
          maybe = optional(P),
          when = type_date(),
          m = type_matrix(type = type_double())
        )
      )
      list(P = P, K = K, H = H)
    })
  }
  t <- types()
  p <- function(x) t$P(x = x)
  h <- t$H(
    p = p(1),
    ps = list(p(2), p(3)),
    map = list(a = p(4)),
    k = t$K@One(p = p(5)),
    maybe = NULL,
    when = as.Date("2026-01-01"),
    m = matrix(c(1, 2, 3, 4), 2)
  )
  before <- as.list(h)
  t <- types(note = field(type_character(allow_missing = TRUE), default = NA))
  expect_error(r8validate(h), class = "r8_error_value_problems")
  u <- r8update(h)
  expect_identical(u$p, t$P(x = 1, note = NULL))
  expect_identical(u$ps, list(t$P(x = 2), t$P(x = 3)))
  expect_identical(u$map$a, t$P(x = 4))
  expect_identical(u$k, t$K@One(p = t$P(x = 5)))
  expect_identical(u$when, before$when)
  expect_identical(u$m, before$m)
  expect_identical(r8validate(u), u)
  # Lists, as of readRDS().
  l <- r8update(list(h, n = list(1, p = before$p), "a", NULL))
  expect_identical(l[[1L]], u)
  expect_identical(l$n$p, t$P(x = 1))
  expect_null(l[[4L]])
  t <- types(unit = "mg")
  expect_error(r8update(h), class = "r8_error_update_refused")
})

test_that("r8update() takes an R8 value or a list", {
  expect_error(r8update(1), class = "r8_error_not_value")
  expect_error(
    r8update(structure(list(), class = c("a::B", "r8_value"))),
    class = "r8_error_value_without_identity"
  )
  expect_identical(r8update(list(1, "a")), list(1, "a"))
})

test_that("a value of an enum is updated unless its variant is not declared", {
  kinds <- function(names) {
    variants <- lapply(names, function(v) variant())
    names(variants) <- names
    declare_in("up5", new_enum("K", variants = variants))
  }
  K <- kinds(c("A", "B", "C"))
  a <- K@A
  c <- K@C
  K <- kinds(c("A", "B", "D"))
  expect_error(r8validate(a), class = "r8_error_value_problems")
  expect_identical(r8update(a), K@A)
  expect_error(r8update(c), class = "r8_error_update_refused")
})

test_that("a declaration is read back whatever its length and letters", {
  wide <- function(n, unit) {
    fields <- lapply(seq_len(n), function(i) {
      field(
        type_character(values = c("alpha", "\u03b2eta", "\U0001F600")),
        unit = unit
      )
    })
    names(fields) <- paste0("field_number_", seq_len(n))
    declare_in("up6", new_struct("Wide", fields = fields))
  }
  for (n in c(1L, 300L)) {
    Wide <- wide(n, "\u00b5g/m\u00b3")
    x <- do.call(
      Wide,
      setNames(rep(list("\u03b2eta"), n), paste0("field_number_", seq_len(n)))
    )
    x <- unserialize(serialize(x, NULL))
    expect_identical(r8validate(x), x)
    Wide <- wide(n, "mg")
    expect_error(r8validate(x), class = "r8_error_value_problems")
  }
  # The declaration is written once for any number of values.
  one <- length(serialize(list(x), NULL))
  expect_lt(length(serialize(rep(list(x), 100L), NULL)) / 100, one)
})

test_that("a value whose declaration this R8 does not read is shown and not used", {
  skip_without_oracle()
  declare_in("up7", new_struct("S", fields = list(a = type_double())))
  x <- oracle_any_value(list(a = 1), "up7::S", "", "sha256:later")
  expect_identical(x$a, 1)
  expect_match(format(x), "cannot be read", all = FALSE)
  expect_error(r8update(x), class = "r8_error_update_refused")
  expect_error(r8to_json(x), class = "r8_error_value_problems")
})

test_that("the declaration again makes its values usable again", {
  struct <- function(unit) {
    declare_in(
      "up8",
      new_struct("S", fields = list(a = field(type_double(), unit = unit)))
    )
  }
  x <- struct("kg")(a = 1)
  struct("g")
  expect_error(r8validate(x), class = "r8_error_value_problems")
  struct("kg")
  expect_identical(r8validate(x), x)
})

test_that("equality meets a value of another declaration in a field that names no type", {
  out <- declare_in("up9", {
    Sized <- new_trait("Sized", methods = list(size = trait_method(params(x))))
    X <- new_struct("X", fields = list(n = type_double(min = 0)))
    impl(Sized, target = X, methods = list(size = function(x) x$n))
    D <- new_struct("D", fields = list(d = type_dyn(Sized)))
    list(X = X, D = D)
  })
  h <- out$D(d = out$X(n = 1))
  X <- declare_in("up9", {
    new_struct("X", fields = list(n = field(type_double(min = 0), unit = "mg")))
  })
  expect_error(
    r8equal(h, out$D(d = X(n = 1))),
    class = "r8_error_declaration_changed"
  )
  expect_error(
    h == out$D(d = X(n = 1)),
    class = "r8_error_declaration_changed"
  )
  expect_error(r8update(h), class = "r8_error_update_refused")
  expect_error(r8validate(h), class = "r8_error_value_problems")
})

test_that("a constructor builds a default that is a value from the registered declaration", {
  out <- declare_in("up10", {
    K <- new_enum("K", variants = list(A = variant(), B = variant()))
    P <- new_struct("P", fields = list(x = type_double()))
    H <- new_struct(
      "H",
      fields = list(
        k = field(K, default = K@A),
        ps = field(type_vec(P), default = list(P(x = 1)))
      )
    )
    list(K = K, P = P, H = H)
  })
  a <- out$K@A
  # The constructor is the one of before, as in a package that was not installed
  # again.
  H <- out$H
  declare_in("up10", {
    new_enum("K", variants = list(A = variant(), B = variant(), C = variant()))
    new_struct(
      "P",
      fields = list(
        x = type_double(),
        z = field(type_double(allow_missing = TRUE), default = NA)
      )
    )
  })
  h <- H()
  expect_identical(r8validate(h), h)
  expect_identical(h$k, out$K@A)
  expect_identical(names(h$ps[[1L]]), c("x", "z"))
  expect_error(H(k = a), class = "r8_error_value_problems")
})

test_that("r8convert() refuses a value of another declaration of its target", {
  S <- declare_in("up11", new_struct("S", fields = list(a = type_double())))
  x <- S(a = 1)
  S <- declare_in("up11", {
    new_struct("S", fields = list(a = field(type_double(), unit = "kg")))
  })
  expect_error(r8convert(x, S), class = "r8_error_declaration_changed")
})

test_that("a value of a stale type refuses a write and a comparison", {
  out <- declare_in("up12", {
    P <- new_struct("P", fields = list(a = type_double()))
    C <- new_struct("C", fields = list(b = type_double()), extends = P)
    list(P = P, C = C)
  })
  x <- out$C(a = 1, b = 2)
  y <- out$C(a = 1, b = 2)
  suppressWarnings(declare_in("up12", {
    new_struct("P", fields = list(a = type_double(min = 5)))
  }))
  expect_error(x$b <- 9, class = "r8_error_value_problems")
  expect_error(r8equal(x, y), class = "r8_error_type_stale")
})

test_that("factor levels that are added or removed are checked, and reordered ones refused", {
  struct <- function(levels) {
    declare_in("up13", new_struct("S", fields = list(f = type_factor(levels))))
  }
  S <- struct(c("a", "b"))
  x <- S(f = factor("b", levels = c("a", "b")))
  S <- struct(c("a", "b", "c"))
  expect_identical(r8update(x), S(f = factor("b", levels = c("a", "b", "c"))))
  struct("b")
  expect_identical(levels(r8update(x)$f), "b")
  struct("a")
  expect_error(r8update(x), class = "r8_error_value_problems")
  struct(c("b", "a"))
  expect_error(r8update(x), class = "r8_error_update_refused")
})

test_that("levels stated for an open factor are refused in another order than the value's", {
  struct <- function(type) {
    declare_in("up16", new_struct("S", fields = list(f = type)))
  }
  for (ordered in c(TRUE, FALSE)) {
    given <- factor("lo", levels = c("lo", "hi"), ordered = ordered)
    x <- struct(type_factor_open(ordered = ordered))(f = given)
    struct(type_factor(c("hi", "lo"), ordered = ordered))
    e <- expect_error(r8update(x), class = "r8_error_value_problems")
    expect_identical(e$problems$code, "levels_order")
    # The levels that both hold are in one order.
    struct(type_factor(c("lo", "mid", "hi"), ordered = ordered))
    expect_identical(levels(r8update(x)$f), c("lo", "mid", "hi"))
  }
})

test_that("r8update() writes no message, and at verbosity 2 lists what differs", {
  S <- declare_in(
    "up15",
    new_struct("S", fields = list(f = type_factor(c("a", "b"))))
  )
  P <- declare_in("up15", new_struct("P", fields = list(x = type_double())))
  s <- S(f = factor("b", levels = c("a", "b")))
  p <- P(x = 1)
  S <- declare_in("up15", new_struct("S", fields = list(f = type_factor("b"))))
  P <- declare_in(
    "up15",
    new_struct("P", fields = list(x = type_double(min = 0)))
  )
  # The factor is re-coded by label, without a message.
  expect_no_message(u <- r8update(s))
  expect_identical(u, S(f = factor("b", levels = "b")))
  expect_no_message(r8update(list(s, p), verbosity = 1L))
  m <- tryCatch(r8update(s, verbosity = 2L), r8_info_updated = identity)
  expect_false(inherits(m, "r8_conversion"))
  expect_identical(
    conditionMessage(m),
    paste0(
      "Updated 1 value made with another declaration of `up15::S`. [updated]\n",
      "  `up15::S`: `f` was factor {\"a\", \"b\"}, and is factor {\"b\"} [constraint_changed]\n"
    )
  )
  m <- tryCatch(
    r8update(list(s, p, s), verbosity = 2L),
    r8_info_updated = identity
  )
  expect_identical(
    conditionMessage(m),
    paste0(
      "Updated 3 values made with other declarations of their 2 types. [updated]\n",
      "  `up15::S`: `f` was factor {\"a\", \"b\"}, and is factor {\"b\"} [constraint_changed]\n",
      "  `up15::P`: `x` was double, and is double [0, Inf] [constraint_changed]\n"
    )
  )
  # A value of the registered declaration writes nothing.
  expect_no_message(r8update(u, verbosity = 2L))
  expect_no_message(r8update(s, verbosity = 0L))
})

test_that("an update that the new declaration does not admit names its type", {
  S <- declare_in("up14", new_struct("S", fields = list(a = type_double())))
  x <- S(a = -1)
  declare_in("up14", new_struct("S", fields = list(a = type_double(min = 0))))
  expect_error(r8update(x), class = "r8_error_value_problems")
})

test_that("an update to another time zone suggests the call that converts the table", {
  visits <- function(zone) {
    declare_in(
      "up17",
      new_table_type(
        "Visits",
        columns = list(at = type_posixct(zone = zone)),
        open = TRUE
      )
    )
  }
  at <- as.POSIXct(c(0, 3600), tz = "UTC")
  x <- visits("UTC")(at = at)
  x <- r8set(
    x,
    list(dose = c(1, 2), crp = c(3, 4)),
    unit = c(dose = "mg", crp = "mg/L"),
    description = c(crp = "C-reactive protein"),
    verbosity = 0L
  )
  Visits <- visits("Europe/Athens")
  e <- expect_error(r8update(x), class = "r8_error_value_problems")
  call <- "r8convert(as.data.frame(x), type = Visits, convert_zones = TRUE)"
  expect_match(conditionMessage(e), call, fixed = TRUE)
  expect_match(
    conditionMessage(e),
    "so state the units of `dose` and `crp` and the descriptions of `crp` again",
    fixed = TRUE
  )
  expect_no_match(conditionMessage(e), "r8with_zone", fixed = TRUE)
  y <- converted(eval(str2lang(call)))
  expect_identical(as.double(y[["at"]]), as.double(at))
  expect_identical(attr(y[["at"]], "tzone"), "Europe/Athens")
  expect_identical(r8validate(y), y)
})

test_that("an update refuses a column in another unit than its new declaration's", {
  doses <- function(...) {
    columns <- list(id = type_integer(), ...)
    declare_in("up18", new_table_type("Doses", columns = columns, open = TRUE))
  }
  x <- doses()(id = 1:2)
  x <- r8set(x, list(dose = c(1, 2)), unit = c(dose = "mg"), verbosity = 0L)
  files <- c(tempfile(fileext = ".r8d"), tempfile(fileext = ".rds"))
  on.exit(unlink(files))
  r8write(x, files[[1L]], verbosity = 0L)
  saveRDS(x, files[[2L]])
  Doses <- doses(dose = column(type_double(), unit = "g", required = FALSE))
  given <- list(
    x,
    list(x),
    r8read(files[[1L]], verbosity = 0L),
    readRDS(files[[2L]])
  )
  for (v in given) {
    e <- expect_error(r8update(v), class = "r8_error_value_problems")
    expect_identical(e$problems$code, "unit_differs")
  }
  # Beside a table of the declaration in this session, it is refused before its
  # columns are read.
  expect_error(
    rbind(Doses(id = 3L, dose = 1), x),
    class = "r8_error_declaration_changed"
  )
  doses(dose = column(type_double(), unit = "mg", required = FALSE))
  expect_identical(r8update(x)[["dose"]], c(1, 2))
})

test_that("a value of another declaration inside another shows without its own text", {
  out <- declare_in("up15", {
    Sized <- new_trait("Sized", methods = list(size = trait_method(params(x))))
    X <- new_struct("X", fields = list(n = type_double()))
    impl(Sized, target = X, methods = list(size = function(x) x$n))
    implement(format, X) <- function(x, ...) "its own text"
    D <- new_struct("D", fields = list(d = type_dyn(Sized)))
    list(X = X, D = D)
  })
  h <- out$D(d = out$X(n = 1))
  expect_match(format(h), "its own text", all = FALSE)
  declare_in("up15", {
    new_struct("X", fields = list(n = field(type_double(), unit = "mg")))
  })
  expect_no_match(format(h), "its own text")
})

test_that("a document of another declaration is refused unless it shows the same meaning", {
  struct <- function(...) {
    a <- field(...)
    declare_in("up16", new_struct("S", fields = list(a = a)))
  }
  S <- struct(type_double(min = 0), unit = "mg")
  x <- S(a = 1)
  short <- r8to_json(x)
  full <- r8to_json(x, declarations = TRUE)
  expect_match(short, "\"$declarations\":{\"up16::S\":\"sha256:", fixed = TRUE)
  expect_no_match(short, "$ir", fixed = TRUE)
  expect_match(full, "\"unit\":\"mg\"", fixed = TRUE)
  expect_identical(r8from_json(S, short), x)
  expect_identical(r8from_json(S, full), x)
  # What has no part in a value.
  S <- struct(
    type_double(min = 0),
    unit = "mg",
    default = 4,
    description = "A."
  )
  expect_identical(r8from_json(S, short)$a, 1)
  # A bound.
  S <- struct(type_double(), unit = "mg")
  e <- expect_error(r8from_json(S, short), class = "r8_error_value_problems")
  expect_match(
    conditionMessage(e),
    "r8from_json(S, short, declaration = \"any\") reads it",
    fixed = TRUE
  )
  expect_identical(r8from_json(S, full)$a, 1)
  expect_identical(r8from_json(S, short, declaration = "any")$a, 1)
  # A unit.
  S <- struct(type_double(), unit = "mg/kg")
  expect_error(r8from_json(S, short), class = "r8_error_value_problems")
  expect_error(r8from_json(S, full), class = "r8_error_value_problems")
  expect_identical(r8from_json(S, full, declaration = "any")$a, 1)
  # Written by hand.
  hand <- "{\"$type\":\"up16::S\",\"$types\":{\"up16::S\":1},\"a\":2}"
  expect_identical(r8from_json(S, hand)$a, 2)
  expect_error(
    r8from_json(S, hand, declaration = "none"),
    class = "r8_error_value_problems_argument"
  )
  expect_error(
    r8to_json(x, declarations = 1),
    class = "r8_error_value_problems_argument"
  )
})

test_that("a document of another type of a field names both types in R's words", {
  S <- function(type) {
    declare_in("up19", new_struct("S", fields = list(a = type)))
  }
  x <- S(type_double(allow_missing = TRUE))(a = 1)
  json <- r8to_json(x, declarations = TRUE)
  e <- expect_error(
    r8from_json(S(type_character(allow_missing = TRUE)), json),
    class = "r8_error_value_problems"
  )
  expect_match(
    conditionMessage(e),
    "`a` was double or NA, and is character or NA",
    fixed = TRUE
  )
})

test_that("a document of a type_dyn() field holds the declaration of what it holds", {
  out <- declare_in("up17", {
    Sized <- new_trait("Sized", methods = list(size = trait_method(params(x))))
    X <- new_struct("X", fields = list(n = type_double(min = 0)))
    impl(Sized, target = X, methods = list(size = function(x) x$n))
    D <- new_struct("D", fields = list(d = type_dyn(Sized)))
    list(X = X, D = D)
  })
  json <- r8to_json(out$D(d = out$X(n = 1)))
  expect_match(json, "\"up17::X\":\"sha256:", fixed = TRUE)
  declare_in("up17", {
    new_struct("X", fields = list(n = field(type_double(min = 0), unit = "mg")))
  })
  expect_error(r8from_json(out$D, json), class = "r8_error_value_problems")
})

test_that("r8set() refuses a table whose type its own expression declares again", {
  table <- function(unit) {
    declare_in("up18", {
      new_table_type(
        "T",
        columns = list(
          a = type_double(),
          w = column(type_double(), unit = unit)
        )
      )
    })
  }
  x <- table("kg")(a = 1, w = 2)
  redeclared <- new_function(
    "redeclared",
    function(v = arg(type_vec(type_double()))) {
      table("g")
      sum(v)
    },
    return_type = type_double()
  )
  expect_error(
    suppressMessages(r8set(x, list(a = calc(redeclared(a))))),
    "declaration_changed",
    class = "r8_error_value_problems"
  )
  table("kg")
  expect_identical(r8validate(x), x)
})

test_that("a table of another declaration is refused in each place of a call", {
  table <- function(a) {
    declare_in("up30", new_table_type("T", columns = list(a = a)))
  }
  x <- table(type_double())(a = 1)
  y <- table(column(type_double(), unit = "kg"))(a = 2)
  expect_error(rbind(x, y), class = "r8_error_declaration_changed")
  expect_error(rbind(y, x), class = "r8_error_declaration_changed")
  expect_error(r8columns(x), class = "r8_error_declaration_changed")
  expect_identical(nrow(rbind(y, y)), 2L)
})

test_that("r8update() checks its arguments as a typed function and gives what it gave", {
  P <- declare_in("up_typed", new_struct("P", fields = list(x = type_double())))
  p <- P(x = 1)
  expect_s3_class(r8update, "r8_function")
  expect_identical(r8update(p), p)
  expect_identical(r8update(list(p, 1)), list(p, 1))
  e <- expect_error(
    r8update(p, verbosity = "a"),
    class = "r8_error_value_problems_argument"
  )
  expect_identical(e$function_name, "R8::update")
})
