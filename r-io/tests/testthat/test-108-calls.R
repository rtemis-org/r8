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
  e <- expect_error(r8read_table(f, type = T), class = "r8_value_error")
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
})

test_that("a record's fact `received` that does not read is refused", {
  # The crate reads `received`, R8's description of the object at fault; a
  # text that does not read, a fact the record names that is absent, and a key
  # of no record of R8.io give the record of code `internal`, its cause in the
  # core's words.
  internal <- function(key, facts, cause) {
    expect_error(
      R8::.raise(io_record(key, facts)),
      paste("Cause:", cause),
      fixed = TRUE,
      class = "r8_error_internal"
    )
  }
  internal(
    "no_columns",
    list(received = "{}"),
    "the fact `received` of the message `no_columns` is not R8's description of an object"
  )
  internal(
    "no_columns",
    list(),
    "the message `no_columns` names the fact `received`, which the host does not give"
  )
  internal(
    "column_not_vector",
    list(received = R8::.received_json(1)),
    "the message `column_not_vector` names the fact `column`, which the host does not give"
  )
  internal(
    "no_record",
    list(),
    "the catalog holds no message of the key `no_record`"
  )
})
