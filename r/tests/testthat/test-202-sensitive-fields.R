# test-202-sensitive-fields.R
# ::R8::
# 2026- EDG rtemis.org

# A sensitive field of a value: the reads and the documents that refuse it, the
# call that gives it, and what holds it.

SECRET <- "s3cret"

# A struct with a sensitive field, one that holds such a struct, and an enum
# with a sensitive field in one variant.
logins <- function(ns) {
  declare_in(ns, {
    Login <- new_struct(
      "Login",
      fields = list(
        user = type_character(),
        token = field(type_character(), sensitive = TRUE),
        pins = field(optional(type_vec(type_integer())), sensitive = TRUE)
      )
    )
    Visit <- new_struct(
      "Visit",
      fields = list(id = type_integer(), login = Login)
    )
    Access <- new_enum(
      "Access",
      variants = list(
        Open = variant(),
        Key = variant(
          fields = list(
            by = type_character(),
            token = field(type_character(), sensitive = TRUE)
          )
        )
      )
    )
    list(Login = Login, Visit = Visit, Access = Access)
  })
}

# `expr` is refused under `code`, and its message does not hold the content.
withholds <- function(expr, code = "field_sensitive") {
  e <- expect_error(expr, class = paste0("r8_error_", code))
  expect_no_match(conditionMessage(e), SECRET, fixed = TRUE)
  invisible(conditionMessage(e))
}

test_that("each read of a value refuses its sensitive field, and r8expose() gives it", {
  x <- logins("sens1")$Login(user = "ana", token = SECRET)
  m <- withholds(x$token)
  expect_match(
    m,
    "The field `token` of `sens1::Login` is sensitive, and must be read by `r8expose()`.",
    fixed = TRUE
  )
  expect_match(m, 'write `r8expose(x, "token")`', fixed = TRUE)
  withholds(x[["token"]])
  withholds(x["token"])
  withholds(x[c("user", "token")])
  withholds(as.list(x))
  withholds(lapply(x, identity))
  withholds(vapply(x, class, ""))
  withholds(with(x, token))
  withholds(as.character(x))
  withholds(paste(x))
  withholds(sprintf("%s", x))
  # An absent sensitive field is refused as one with content is.
  withholds(x$pins)
  # The other fields are read.
  expect_identical(x$user, "ana")
  expect_identical(x[["user"]], "ana")
  expect_identical(x["user"], list(user = "ana"))
  expect_error(x$tokn, class = "r8_error_unknown_field")
  expect_identical(r8expose(x, "token"), SECRET)
  expect_null(r8expose(x, "pins"))
})

test_that("r8expose() takes the name of a sensitive field of a struct's value", {
  types <- logins("sens2")
  x <- types$Login(user = "ana", token = SECRET)
  m <- withholds(r8expose(x, "user"), "field_not_sensitive")
  expect_match(m, "write `x$user`", fixed = TRUE)
  m <- withholds(r8expose(x, "tokn"), "unknown_field")
  expect_match(m, "use `token`", fixed = TRUE)
  for (name in list(2L, NA_character_, c("token", "pins"), NULL)) {
    expect_error(r8expose(x, name), class = "r8_error")
  }
  expect_error(r8expose(list(token = 1), "token"), "not_struct_value")
  expect_error(r8expose(Raven(token = 1), "token"), "not_struct_value")
})

test_that("a nested value and a variant's value keep the mark", {
  types <- logins("sens3")
  x <- types$Login(user = "ana", token = SECRET)
  v <- types$Visit(id = 1L, login = x)
  expect_identical(v$login$user, "ana")
  withholds(v$login$token)
  expect_identical(names(as.list(v)), c("id", "login"))
  withholds(as.list(v)$login$token)
  expect_identical(r8expose(v$login, "token"), SECRET)
  k <- types$Access@Key(by = "ana", token = SECRET)
  m <- withholds(k$token)
  expect_match(m, "`sens3::Access@Key`", fixed = TRUE)
  expect_identical(r8expose(k, "token"), SECRET)
})

test_that("a write takes a sensitive field, and the new value withholds it", {
  x <- logins("sens4")$Login(user = "ana", token = "abc")
  x$token <- SECRET
  withholds(x$token)
  expect_identical(r8expose(x, "token"), SECRET)
  x[["token"]] <- "abc"
  x[c("user", "token")] <- list("bo", SECRET)
  expect_identical(r8expose(x, "token"), SECRET)
  # A change of a part reads the field first.
  expect_error(x$pins[1L] <- 2L, class = "r8_error_field_sensitive")
})

test_that("a read follows the last declaration of the type", {
  declare <- function(field) {
    declare_in("sens5", new_struct("K", fields = list(token = field)))
  }
  x <- declare(type_character())(token = SECRET)
  expect_identical(x$token, SECRET)
  declare(field(type_character(), sensitive = TRUE))
  withholds(x$token)
  declare(type_character())
  expect_identical(x$token, SECRET)
  # A value of another declaration keeps the mark of its own.
  y <- declare(field(type_character(), sensitive = TRUE))(token = SECRET)
  declare(field(type_vec(type_double())))
  withholds(y$token)
  expect_identical(r8expose(y, "token"), SECRET)
})

test_that("a JSON document of a value refuses a sensitive field at any depth", {
  types <- logins("sens6")
  x <- types$Login(user = "ana", token = SECRET)
  v <- types$Visit(id = 1L, login = x)
  for (value in list(x, v)) {
    m <- withholds(r8to_json(value), "json_field_sensitive")
    expect_match(m, "`token` of `sens6::Login` is sensitive", fixed = TRUE)
    expect_match(m, 'write `r8to_json(x, sensitive = "write")`', fixed = TRUE)
    withholds(r8to_json(value, declarations = TRUE), "json_field_sensitive")
    doc <- r8to_json(value, sensitive = "write")
    expect_match(doc, SECRET, fixed = TRUE)
    type <- if (identical(value, x)) types$Login else types$Visit
    expect_true(r8equal(r8from_json(type, doc), value))
  }
  # A variant without the field is written.
  expect_match(r8to_json(types$Access@Open), "Open", fixed = TRUE)
  expect_error(r8to_json(x, sensitive = "yes"), class = "r8_argument_error")
  expect_error(r8to_json(x, sensitive = TRUE), class = "r8_argument_error")
  # A declaration has no content.
  expect_match(r8to_json(types$Login), "token", fixed = TRUE)
  # A sensitive column is refused under both.
  labs <- r8set(
    Raven(id = 1:2, crp = c(700.5, 800.5)),
    sensitive = c(crp = TRUE)
  )
  for (sensitive in c("refuse", "write")) {
    expect_error(
      r8to_json(labs, sensitive = sensitive),
      class = "r8_error_json_columns_sensitive"
    )
  }
})

test_that("a sensitive column of a table in a struct or an argument has no document", {
  labs <- r8set(Raven(crp = c(700.5, 800.5)), sensitive = c(crp = TRUE))
  held <- declare_in("sens8", {
    Study <- new_struct("Study", fields = list(labs = Raven))
    list(
      value = Study(labs = labs),
      count = new_function("count", function(x = arg(Raven)) nrow(x))
    )
  })
  for (sensitive in c("refuse", "write")) {
    withholds(
      r8to_json(held$value, sensitive = sensitive),
      "json_columns_sensitive"
    )
    withholds(
      r8call_to_json(held$count, labs, sensitive = sensitive),
      "json_columns_sensitive"
    )
  }
})

test_that("a document of a call refuses an argument with a sensitive field", {
  types <- logins("sens7")
  greet <- declare_in("sens7", {
    new_function(
      "greet",
      function(who = arg(types$Visit), sensitive = arg(type_logical(), FALSE)) {
        nchar(r8expose(who$login, "token"))
      }
    )
  })
  v <- types$Visit(
    id = 1L,
    login = types$Login(user = "ana", token = SECRET)
  )
  m <- withholds(r8call_to_json(greet, v), "json_field_sensitive")
  expect_match(m, "`who` must have no sensitive field", fixed = TRUE)
  expect_match(m, 'add `sensitive = "write"` to the call', fixed = TRUE)
  doc <- r8call_to_json(greet, v, sensitive = "write")
  expect_match(doc, SECRET, fixed = TRUE)
  # A typed function takes the value, and so does a call read from a document.
  expect_identical(greet(v), 6L)
  expect_identical(r8call_from_json(list(greet), doc), 6L)
  # The argument is that of r8call_to_json(); the parameter goes by position.
  expect_match(
    r8call_to_json(greet, v, TRUE, sensitive = "write"),
    '"sensitive":true',
    fixed = TRUE
  )
})

test_that("no print, summary, dry run, or message shows a sensitive field", {
  types <- logins("sens8")
  x <- types$Login(user = "ana", token = SECRET, pins = 90210L)
  v <- types$Visit(id = 1L, login = x)
  f <- declare_in("sens8", {
    new_function("f", function(n = arg(type_double())) n)
  })
  shown <- c(
    capture.output(print(x), print(v), print(list(x, v))),
    capture.output(str(x), str(v), str(list(x, v))),
    format(x),
    format(v),
    toString(format(summary(x))),
    capture.output(print(r8inspect(v)), print(r8inspect(list(x)))),
    capture.output(print(r8size(x))),
    capture.output(print(r8check_call(list(f), '{"$function":"sens8::f"}'))),
    conditionMessage(expect_error(f(x))),
    conditionMessage(expect_error(types$Visit(id = x, login = x))),
    conditionMessage(expect_error(types$Visit(id = 1L, login = v))),
    conditionMessage(expect_error(r8upcast(x, types$Visit))),
    conditionMessage(expect_error(r8convert(x, types$Visit))),
    conditionMessage(expect_error(x + x)),
    conditionMessage(expect_error(c(x, x))),
    conditionMessage(expect_error(unlist(x))),
    conditionMessage(expect_error(x[[2L]]))
  )
  expect_no_match(shown, SECRET, fixed = TRUE)
  expect_no_match(shown, "90210", fixed = TRUE)
  expect_match(shown, "<sensitive>", fixed = TRUE, all = FALSE)
})

test_that("a file, equality, and the hash hold the content", {
  types <- logins("sens9")
  x <- types$Login(user = "ana", token = SECRET)
  other <- types$Login(user = "ana", token = "abc")
  expect_false(r8equal(x, other))
  expect_false(identical(r8hash(x), r8hash(other)))
  path <- tempfile(fileext = ".r8d")
  rds <- tempfile(fileext = ".rds")
  on.exit(unlink(c(path, rds)))
  r8write(x, path, verbosity = 0L)
  r8write_rds(x, rds, verbosity = 0L)
  for (y in list(
    r8read(path, verbosity = 0L),
    suppressMessages(r8read_rds(rds)),
    unserialize(serialize(x, NULL))
  )) {
    expect_true(r8equal(x, y))
    withholds(y$token)
    expect_identical(r8expose(y, "token"), SECRET)
  }
})

test_that("a mark that a later declaration adds holds, whatever else it changes", {
  Later <- new_struct(
    "Later",
    fields = list(a = type_double(), b = type_double())
  )
  Holder <- new_struct("Holder", fields = list(x = Later))
  Cells <- new_table_type("LaterCells", columns = list(a = type_double()))
  x <- Later(a = 7319.5, b = 2)
  held <- Holder(x = x)
  cells <- Cells(a = 7319.5)
  Later <- new_struct(
    "Later",
    fields = list(
      a = field(type_double(max = 9000), sensitive = TRUE),
      b = type_double()
    )
  )
  Cells <- new_table_type(
    "LaterCells",
    columns = list(a = column(type_double(max = 9000), sensitive = TRUE))
  )
  for (v in list(x, held, cells)) {
    text <- c(format(v), capture.output(print(v)), capture.output(str(v)))
    expect_false(any(grepl("73(19|20)", text)))
    expect_true(any(grepl("<sensitive>", text, fixed = TRUE)))
  }
  expect_identical(x$b, 2)
  expect_error(x$a, class = "r8_error_field_sensitive")
  expect_error(held$x$a, class = "r8_error_field_sensitive")
  expect_identical(r8expose(x, "a"), 7319.5)
  expect_identical(r8expose(held$x, "a"), 7319.5)
  # The cells of the earlier table leave R8 in no form.
  expect_error(cells$a, class = "r8_error_column_sensitive")
  expect_error(cells[["a"]], class = "r8_error_column_sensitive")
  expect_error(as.data.frame(cells), class = "r8_error_columns_sensitive")
  expect_error(as.list(cells), class = "r8_error_columns_sensitive")
  file <- tempfile(fileext = ".csv")
  text <- conditionMessage(tryCatch(
    r8write_table(cells, file),
    error = identity
  ))
  expect_match(text, "declaration_changed", fixed = TRUE)
  expect_no_match(without_random(text), "73(19|20)")
  expect_false(file.exists(file))
  # A message on the earlier value withholds the field as well.
  text <- conditionMessage(tryCatch(Holder(x = x), error = identity))
  expect_match(text, "declaration_changed", fixed = TRUE)
  expect_no_match(text, "7319")
})

test_that("a comparison of values says that a sensitive field differs, and no more", {
  types <- logins("sens10")
  visit <- function(user, pin) {
    login <- types$Login(user = user, token = SECRET, pins = pin)
    types$Visit(id = 1L, login = login)
  }
  x <- visit("ana", 90210L)
  expect_identical(all.equal(x, x), TRUE)
  line <- "The sensitive values differ"
  for (y in list(visit("ana", 90211L), visit("eva", 90211L))) {
    m <- all.equal(x, y)
    expect_match(m, dQuote("pins"), all = FALSE)
    expect_match(m, line, fixed = TRUE, all = FALSE)
    expect_no_match(m, "relative|token")
  }
  expect_match(m, "user", all = FALSE)
  skip_if_not_installed("waldo")
  shown <- paste(waldo::compare(x, y), collapse = "\n")
  expect_match(shown, "eva", fixed = TRUE)
  expect_no_match(without_random(shown), "9021|s3cret")
  expect_equal(x, visit("ana", 90210L))
})
