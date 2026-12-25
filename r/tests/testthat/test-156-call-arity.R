# test-156-call-arity.R
# ::R8::
# 2026- EDG rtemis.org

# The number of arguments of each `.Call()` of R8. R checks the number for a
# routine that extendr registers, and calls a routine that R8 gives as a pointer
# (`r8_native_symbols()`) with any number: one too few reads memory that no
# caller wrote.

# The number of parameters of each C function of the files `paths` that returns
# a SEXP.
c_parameters <- function(paths) {
  lines <- unlist(lapply(paths, readLines))
  text <- paste(sub("//.*", "", lines), collapse = " ")
  pattern <- "SEXP +(\\w+)\\(([^()]*)\\) *\\{"
  found <- regmatches(text, gregexpr(pattern, text))[[1L]]
  given <- sub(pattern, "\\2", found)
  count <- lengths(strsplit(given, ",", fixed = TRUE))
  count[trimws(given) == "void"] <- 0L
  stats::setNames(count, sub(pattern, "\\1", found))
}

# The C function of each routine of `r8_native_symbols()`, by the routine's name.
routine_functions <- function(path) {
  lines <- readLines(path)
  read <- function(pattern) {
    held <- grep(pattern, lines, value = TRUE)
    at <- as.integer(sub(".*_ELT\\(\\w+, (\\d+),.*", "\\1", held))
    sub(pattern, "\\1", held)[order(at)]
  }
  stats::setNames(
    read(".*native_symbol\\(\\(DL_FUNC\\) (\\w+)\\).*"),
    read(".*SET_STRING_ELT\\(names, \\d+, Rf_mkChar\\(\"(\\w+)\"\\)\\);.*")
  )
}

# Each call of `.Call()` in `e`, as a list.
calls_in <- function(e) {
  if (is.function(e)) {
    return(c(calls_in(body(e)), calls_in(as.list(formals(e)))))
  }
  if (!is.call(e) && !is.pairlist(e) && !is.list(e)) {
    return(list())
  }
  own <- is.call(e) && identical(e[[1L]], quote(.Call))
  parts <- lapply(seq_along(e), function(i) {
    if (identical(e[[i]], quote(expr = ))) list() else calls_in(e[[i]])
  })
  c(if (own) list(e), unlist(parts, recursive = FALSE))
}

test_that("each .Call() of R8 gives its routine the arguments that it takes", {
  source <- test_path("..", "..", "src", "view.c")
  skip_if_not(file.exists(source), "the C source is not beside the tests")
  ns <- asNamespace("R8")
  routines <- routine_functions(source)
  native <- as.list(get(".r8_native", ns), all.names = TRUE)
  expect_setequal(names(routines), names(native))
  takes <- c_parameters(
    list.files(dirname(source), "[.]c$", full.names = TRUE)
  )[routines]
  names(takes) <- names(routines)
  expect_false(anyNA(takes))

  # The functions of R8, and one of each kind whose body R8 writes.
  made <- declare_in("arity", {
    P <- new_struct("P", fields = list(x = type_double()))
    E <- new_enum(
      "E",
      variants = list(A = variant(fields = list(x = type_double())))
    )
    twice <- new_function(
      "twice",
      function(x = arg(type_double())) if (x > 0) return(2 * x) else x,
      return_type = type_double(),
      ensures = list(rule(.result >= x))
    )
    plain <- new_function(
      "plain",
      function(x = arg(type_double())) x,
      return_type = type_double()
    )
    one <- generic("one", params(x), return_type = type_double())
    two <- generic("two", params(x, y), dispatch = c("x", "y"))
    three <- generic("three", params(x, y, z), dispatch = c("x", "y", "z"))
    list(
      P = P,
      E = E,
      twice = twice,
      plain = plain,
      one = one,
      two = two,
      three = three
    )
  })
  held <- mget(ls(ns, all.names = TRUE), envir = ns, inherits = FALSE)
  # `dry_run` and `explain` of each function that has them.
  companions <- unlist(
    lapply(as.list(ns[[".r8_companions"]]), `[`, c("dry_run", "explain"))
  )
  held <- c(Filter(is.function, held), Filter(is.function, companions), made)
  expect_gt(length(held), 1000L)

  checked <- character()
  for (name in names(held)) {
    for (e in calls_in(held[[name]])) {
      routine <- tryCatch(eval(e[[2L]], ns), error = function(cond) NULL)
      at <- Position(function(r) identical(r, routine), native)
      if (is.null(routine) || is.na(at)) {
        next
      }
      routine <- names(native)[[at]]
      checked <- c(checked, routine)
      expect_identical(
        length(e) - 2L,
        takes[[routine]],
        info = paste0(name, "(): ", deparse(e)[[1L]])
      )
    }
  }
  # The method of an impl in Rust calls `invoke`, and a test `frame_pass`.
  expect_setequal(setdiff(names(native), checked), c("frame_pass", "invoke"))
})
