# test-818-calls.R
# ::R8::
# 2026- EDG rtemis.org

# An error of a function of table files names the user's call of the function
# that refused, and the calls that a message writes read back with R's parser.

test_that("the refusal of each function of table files names the user's call", {
  # Each function with one refusal, the call and the function that refused.
  refusals <- list(
    limits = list(quote(limits(below = "a")), "R8::Limits"),
    r8check_file = list(
      quote(r8check_file(1, against = type_table(open = TRUE))),
      "R8::check_file"
    ),
    r8infer = list(quote(r8infer(1)), "R8::infer"),
    r8read_table = list(quote(r8read_table(1)), "R8::read_table"),
    r8set_types = list(quote(r8set_types(1)), "R8::set_types"),
    r8write_table = list(
      quote(r8write_table(1, tempfile())),
      "R8::write_table"
    )
  )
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
  Type <- type_table(
    columns = list(
      `if` = type_double(),
      `Sepal Length` = type_double(),
      lab = type_double()
    ),
    open = TRUE
  )
  e <- expect_error(r8read_table(f, type = Type), class = "r8_value_error")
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

test_that("a record's fact that the call leaves out is refused", {
  # A fact that the record names and the call leaves out, `received` among
  # them, and a key of no record of a table file give the record of code
  # `internal`, its cause in the core's words.
  internal <- function(key, facts, cause) {
    expect_error(
      r8_raise(io_record(key, facts)),
      paste("Cause:", cause),
      fixed = TRUE,
      class = "r8_error_internal"
    )
  }
  internal(
    "no_columns",
    list(),
    "the message `no_columns` names the fact `received`, which the host does not give"
  )
  internal(
    "column_not_vector",
    list(received = 1),
    "the message `column_not_vector` names the fact `column`, which the host does not give"
  )
  internal(
    "no_record",
    list(),
    "the catalog holds no message of the key `no_record`"
  )
})
