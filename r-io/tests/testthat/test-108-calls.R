# test-108-calls.R
# ::R8.io::
# 2026- EDG rtemis.org

# An error of R8.io names the user's call of the function that refused, and
# the calls that a message writes read back with R's parser.

test_that("each exported function's refusal names the user's call", {
  # Each export with one refusal, the call and the function that refused.
  refusals <- list(
    limits = list(quote(limits(below = "a")), "R8io::Limits"),
    r8check_file = list(
      quote(r8check_file(1, against = R8::type_table(open = TRUE))),
      "R8io::check_file"
    ),
    r8infer = list(quote(r8infer(1)), "R8io::infer"),
    r8read_table = list(quote(r8read_table(1)), "R8io::read_table"),
    r8set_types = list(quote(r8set_types(1)), "R8io::set_types"),
    r8write_table = list(
      quote(r8write_table(1, tempfile())),
      "R8io::write_table"
    )
  )
  expect_setequal(names(refusals), getNamespaceExports("R8.io"))
  for (name in names(refusals)) {
    e <- tryCatch(eval(refusals[[name]][[1L]]), error = identity)
    expect_s3_class(e, "r8_error")
    expect_identical(e[["function_name"]], refusals[[name]][[2L]], info = name)
    expect_identical(conditionCall(e)[[1L]], as.name(name), info = name)
  }
})

test_that("the calls that a message of texts writes read back with R's parser", {
  f <- file_of(
    "if,Sepal Length,lab",
    "<0.1,<0.1,1",
    "2,gr\u00f6\u00dfe,x",
    "3,a'b,2"
  )
  T <- R8::type_table(
    columns = list(
      `if` = R8::type_double(),
      `Sepal Length` = R8::type_double(),
      lab = R8::type_double()
    ),
    open = TRUE
  )
  e <- expect_error(r8read_table(f, T), class = "r8_value_error")
  lines <- strsplit(conditionMessage(e), "\n", fixed = TRUE)[[1L]]
  recode <- sub(
    "^ *recode_in = ",
    "",
    grep("^ *recode_in = ", lines, value = TRUE)
  )
  expect_length(recode, 1L)
  # A name that R does not read as a symbol, a reserved word among them, is in
  # backticks; each text is a name of `c()` in double quotes.
  expect_identical(
    recode,
    paste0(
      "list(`if` = c(\"<0.1\" = ), `Sepal Length` = c(\"<0.1\" = , ",
      "\"gr\u00f6\u00dfe\" = , \"a'b\" = ), lab = c(\"x\" = ))"
    )
  )
  call <- str2lang(recode)
  expect_identical(call[[1L]], quote(list))
  expect_identical(names(call)[-1L], c("if", "Sepal Length", "lab"))
  expect_identical(
    names(call[["Sepal Length"]])[-1L],
    c("<0.1", "gr\u00f6\u00dfe", "a'b")
  )
  # The declared type that admits infinite values and NaN evaluates to the
  # type that reads them.
  e <- expect_error(
    r8read_table(file_of("x,y", "1,1", "Inf,2")),
    class = "r8_value_error"
  )
  m <- regmatches(
    conditionMessage(e),
    regexpr(
      "type = type_table\\(.*\\)(?=\\.)",
      conditionMessage(e),
      perl = TRUE
    )
  )
  t <- eval(str2lang(sub("^type = ", "", m)), asNamespace("R8"))
  expect_identical(
    r8read_table(file_of("x,y", "1,1", "Inf,2"), type = t, verbosity = 0L)$x,
    c(1, Inf)
  )
})
