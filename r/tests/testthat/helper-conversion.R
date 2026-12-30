# The messages of the changes that a call makes to the values given to it,
# of the class `r8_conversion`.

# The value of `expr`, a call that changes a value given to it to its stored
# form: the expectation fails unless the call raises a message of the class
# `r8_conversion`, and the messages are muffled.
converted <- function(expr) {
  said <- FALSE
  value <- withCallingHandlers(
    expr,
    r8_conversion = function(m) {
      said <<- TRUE
      invokeRestart("muffleMessage")
    }
  )
  expect(said, "The call raised no message of the class `r8_conversion`.")
  value
}

# The value of `expr`, a call with a calculation that is NaN in a row: the
# expectation fails unless the call raises the message `calculation_nan`, and
# the messages are muffled.
computed_nan <- function(expr) {
  said <- FALSE
  value <- withCallingHandlers(
    expr,
    r8_info_calculation_nan = function(m) {
      said <<- TRUE
      invokeRestart("muffleMessage")
    }
  )
  expect(said, "The call raised no message `calculation_nan`.")
  value
}

# The value of `expr`, a call whose changes the types declare: the expectation
# fails if the call raises a message of the class `r8_conversion`.
unconverted <- function(expr) {
  said <- character()
  value <- withCallingHandlers(
    expr,
    r8_conversion = function(m) {
      said <<- c(said, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect(
    length(said) == 0L,
    paste0(
      "The call raised a message of the class `r8_conversion`:\n",
      paste(said, collapse = "\n")
    )
  )
  value
}

# The conditions of the class `r8_conversion` that `expr` signals, muffled.
signaled <- function(expr) {
  conds <- list()
  withCallingHandlers(
    expr,
    r8_conversion = function(m) {
      conds[[length(conds) + 1L]] <<- m
      invokeRestart("muffleMessage")
    }
  )
  conds
}

# The value of `expr`, or the error it raises, and the lines of its messages
# of the class `r8_conversion` after the headline, which names the type or
# the function: the same changes made by a field and by an argument have the
# same lines.
conversion_lines <- function(expr) {
  lines <- character()
  value <- tryCatch(
    withCallingHandlers(
      expr,
      r8_conversion = function(m) {
        said <- strsplit(conditionMessage(m), "\n", fixed = TRUE)[[1L]]
        lines <<- c(lines, said[-1L])
        invokeRestart("muffleMessage")
      }
    ),
    error = identity
  )
  list(value = value, lines = lines)
}

# The lines that `expr` writes to R's stream of messages, which R8 prints a
# message to when no handler takes it. The value of `expr` is not printed.
printed <- function(expr) {
  utils::capture.output(
    {
      expr
      invisible(NULL)
    },
    type = "message"
  )
}

# Ends the current command for the messages of conversions, of rules, of types,
# of defaults, and of costs, as R8's task callback does when a top-level
# command completes, which a test run reaches only when it ends: the text of
# the messages of the calls that the command counted, or `NULL` without one.
# The callback is removed.
command_end <- function() {
  said <- NULL
  take <- function(m) {
    said <<- c(said, conditionMessage(m))
    invokeRestart("muffleMessage")
  }
  withCallingHandlers(
    R8:::r8_command_end(),
    r8_conversion = take,
    r8_rules = take,
    r8_types = take,
    r8_default = take,
    r8_cost = take
  )
  removeTaskCallback(R8:::R8_COMMAND_END)
  said
}

# The value of `expr`, a call that changes the type of a table or of a column,
# or drops the metadata of a column: the expectation fails if the call raises no
# message of the class `r8_types`, which is muffled.
types_changed <- function(expr) {
  said <- FALSE
  value <- withCallingHandlers(
    expr,
    r8_types = function(m) {
      said <<- TRUE
      invokeRestart("muffleMessage")
    }
  )
  expect(said, "The call raised no message of the class `r8_types`.")
  value
}

# The value of `expr`, a call of a table function whose expressions call a
# typed function whose body is R code: the expectation fails if the call
# raises no message of the class `r8_cost`, which is muffled.
ran_in_r <- function(expr) {
  said <- FALSE
  value <- withCallingHandlers(
    expr,
    r8_cost = function(m) {
      said <<- TRUE
      invokeRestart("muffleMessage")
    }
  )
  expect(said, "The call raised no message of the class `r8_cost`.")
  value
}

# The value of the call that the message of the condition `e` suggests, for the
# table `x`.
suggested <- function(e, x) {
  text <- sub(".*Suggestion: ", "", conditionMessage(e))
  code <- sub("\\) (gives|states) .*", ")", text)
  eval(str2lang(code), list(x = x), asNamespace("R8"))
}
