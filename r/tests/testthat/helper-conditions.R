# helper-conditions.R
# ::R8::
# 2026- EDG rtemis.org

# The check of the conditions that R8 signals during a run of the tests (rule
# `core-decides-host-converts`): each error, warning, and message that a
# function of R8 signals carries one of the codes that
# `setup-conditions.R` passes, those of the core's catalog, and its text
# begins with its record's headline and the code in brackets, as the core
# renders the record; a compiled error carries the code of the compiled code.
# A progress line (kind `progress`) holds its headline without the code, and
# a text that a caller outside R8 gives `.message()` is the caller's
# own line.
# The functions of base R that signal (`stop()`, `warning()`, `message()`,
# `signalCondition()`, and `.handleSimpleError()` and `.signalSimpleWarning()`,
# through which R signals an error and a warning of C code to calling handlers)
# are traced while the tests run. A signal is R8's where its nearest caller
# outside base R is a function of R8's namespaces, and not a function of the
# tests, whose body holds the call: an argument of the tests that R8 evaluates,
# a frame of `eval()` in the tests' environment, and an error of C code whose
# call is not the running frame's are the tests'. A condition that R8 catches
# around the signal, and a condition of base R's classes that R8 signals again,
# pass. A signal of R8 that fails the check is recorded, once for each function,
# class, and message, the numbers, the quoted names, the qualified names, and
# the temporary files of its first line written `N`, `"x"`, `` `x` ``, `x::x`,
# and `<tmp>/x`; the run fails at its end with each one that
# `conditions-without-code.tsv` does not list, with its test. The list only
# shrinks (`just check-host-wording` in r8), and it is empty at the release of
# 0.7.0. `setup-conditions.R` starts the check where `R8_CHECK_CONDITIONS` is
# `"true"`, as `just test` sets it. The check holds the rule
# `tests-silence-messages` as well: the run fails with each message that no
# handler of a test took, outside a capture of R's stream of messages.
# spec: R8/cleanup#the-check-of-conditions-in-the-tests

r8_signals <- new.env(parent = emptyenv())
r8_signals$busy <- FALSE
r8_signals$found <- list()
r8_signals$untaken <- character()
r8_signals$packages <- "R8"
r8_signals$base <- c(
  "base",
  "utils",
  "stats",
  "methods",
  "tools",
  "graphics",
  "grDevices"
)
r8_signals$traced <- c(
  "stop",
  "warning",
  "message",
  "signalCondition",
  ".handleSimpleError",
  ".signalSimpleWarning"
)

# Who wrote the function `f`: `"r8"`, `"test"`, `"base"`, or `"other"`, by the
# first namespace, the environment of the tests, or the global environment on
# the chain of its environment.
signal_owner <- function(f) {
  if (!is.function(f) || is.primitive(f)) {
    return("base")
  }
  signal_owner_env(environment(f))
}


# Who wrote the code that runs in the environment `e`, as `signal_owner()`
# tells, from `e` itself.
signal_owner_env <- function(e) {
  while (!is.null(e) && !identical(e, emptyenv())) {
    if (identical(e, r8_signals$tests) || identical(e, globalenv())) {
      return("test")
    }
    if (identical(e, baseenv())) {
      return("base")
    }
    if (isNamespace(e)) {
      name <- getNamespaceName(e)
      if (name %in% r8_signals$packages) {
        return("r8")
      }
      return(if (name %in% r8_signals$base) "base" else "other")
    }
    e <- parent.env(e)
  }
  "other"
}


# Whether the code `code` holds the call `call`.
signal_written <- function(code, call) {
  if (identical(code, call)) {
    return(TRUE)
  }
  if (!is.call(code)) {
    return(FALSE)
  }
  parts <- as.list(code)
  for (i in seq_along(parts)) {
    if (is.call(parts[[i]]) && signal_written(parts[[i]], call)) {
      return(TRUE)
    }
  }
  FALSE
}


# The text `text` without the ANSI styles of R8's messages.
signal_plain <- function(text) {
  gsub("\033\\[[0-9;]*m", "", text)
}

# The message `text` with its numbers, the unit of each size (B, KiB, MiB,
# GiB, or TiB after a number) as `<unit>`, its quoted and qualified names, and
# its temporary files generalized, so that a key reads the same for every
# value of a message's facts and in every run.
signal_pattern <- function(text) {
  text <- signal_plain(text)
  if (!nzchar(text)) {
    return(text)
  }
  text <- strsplit(text, "\n", fixed = TRUE)[[1L]][[1L]]
  for (dir in unique(c(tempdir(), normalizePath(tempdir())))) {
    text <- gsub(dir, "<tmp>", text, fixed = TRUE)
  }
  text <- gsub("<tmp>/[^ `'\"]*", "<tmp>/x", text)
  text <- gsub("\\bfile[0-9a-f]{6,}", "file", text)
  text <- gsub("`[^`]*`", "`x`", text)
  text <- gsub("\"[^\"]*\"", "\"x\"", text)
  text <- gsub(
    "\\b[A-Za-z][A-Za-z0-9._]*::[A-Za-z][A-Za-z0-9_]*\\b",
    "x::x",
    text
  )
  text <- gsub("\\b[0-9]+(\\.[0-9]+)?\\b", "N", text)
  # A duration's unit follows its length (`message::duration()`): `ms` under
  # 1 s and `s` from 1 s.
  text <- gsub("\\bN (ms|s)\\b", "N <time>", text)
  gsub("\\bN (B|KiB|MiB|GiB|TiB)\\b", "N <unit>", text)
}

# Whether the condition `cond` is a condition of the core's record: a class of
# R8, a code of the catalog or of compiled code, and a text that begins with
# the headline and the code.
signal_recorded <- function(cond) {
  if (!inherits(cond, c("r8_error", "r8_warning", "r8_info"))) {
    return(FALSE)
  }
  code <- cond[["code"]]
  if (!is.character(code) || length(code) != 1L) {
    return(FALSE)
  }
  coded <- cond[["kind"]] %in% c("compiled", "panic")
  if (!isTRUE(coded) && !code %in% r8_signals$codes) {
    return(FALSE)
  }
  headline <- cond[["headline"]]
  # A progress line holds its text without the code (`.message()`).
  if (identical(cond[["kind"]], "progress")) {
    return(
      is.character(headline) &&
        grepl(headline, signal_plain(conditionMessage(cond)), fixed = TRUE)
    )
  }
  is.character(headline) &&
    startsWith(
      signal_plain(conditionMessage(cond)),
      paste0(headline, " [", code, "]")
    )
}

# The test that is running: the description of the innermost `test_that()`
# among the frames, and its file.
signal_test <- function() {
  for (j in rev(seq_len(sys.nframe()))) {
    if (identical(sys.function(j), testthat::test_that)) {
      desc <- tryCatch(get("desc", envir = sys.frame(j)), error = function(e) {
        ""
      })
      file <- utils::getSrcFilename(sys.call(j))
      return(paste0(if (length(file)) paste0(file, ": "), desc))
    }
  }
  ""
}

# The tracer of the function `what` of base R, called in the frame `env` of
# that function's call.
signal_seen <- function(env, what) {
  if (r8_signals$busy) {
    return(invisible())
  }
  r8_signals$busy <- TRUE
  on.exit(r8_signals$busy <- FALSE)
  # The frame of the call of `what`: the first frame of `env`, before the
  # frames of `eval()` that run the tracer in it.
  frames <- sys.frames()
  k <- 0L
  for (i in seq_along(frames)) {
    if (identical(frames[[i]], env)) {
      k <- i
      break
    }
  }
  if (k == 0L) {
    return(invisible())
  }
  parents <- sys.parents()
  # The frame that signals: the call of `what`, or, for a condition that R
  # signals from C code (`.handleSimpleError()`, `.signalSimpleWarning()`),
  # the frame that was running, whose compiled code signals.
  c <- k
  if (what %in% c(".handleSimpleError", ".signalSimpleWarning")) {
    c <- k - 1L
    if (c < 1L) {
      return(invisible())
    }
    # The call that R names is the running frame's, where its code signals,
    # and another where the code of another frame's environment signals, such
    # as an argument that the running frame's compiled code evaluates.
    call <- sys.call(c)
    attributes(call) <- NULL
    if (!identical(get("call", envir = env), call)) {
      return(invisible())
    }
  }
  # From the code of base R to its caller. A frame's parent comes before it;
  # a frame of `eval()` in its own environment names itself, which ends the
  # walk.
  # An `eval()` of the code of the tests, such as an argument that R8
  # evaluates where it was given, runs in the tests' environment: its frame
  # is the tests'.
  first <- c
  p <- c
  owner <- signal_owner(sys.function(p))
  while (owner == "base" && parents[[p]] > 0L && parents[[p]] < p) {
    if (signal_owner_env(sys.frame(p)) == "test") {
      return(invisible())
    }
    c <- p
    p <- parents[[p]]
    owner <- signal_owner(sys.function(p))
  }
  if (owner != "r8") {
    return(invisible())
  }
  # Whether `what` was given a condition, rather than the text of one.
  given <- !what %in% c(".handleSimpleError", ".signalSimpleWarning")
  cond <- tryCatch(
    switch(
      what,
      signalCondition = get("cond", envir = env),
      .handleSimpleError = simpleError(get("msg", envir = env)),
      .signalSimpleWarning = simpleWarning(get("msg", envir = env)),
      {
        dots <- evalq(list(...), env)
        if (length(dots) == 1L && inherits(dots[[1L]], "condition")) {
          dots[[1L]]
        } else {
          given <- FALSE
          text <- paste(vapply(dots, paste, "", collapse = ""), collapse = "")
          switch(
            what,
            stop = simpleError(text),
            warning = simpleWarning(text),
            simpleMessage(text)
          )
        }
      }
    ),
    error = function(e) NULL
  )
  if (is.null(cond)) {
    return(invisible())
  }
  # A condition of another class than R8's that R8's code signals itself is
  # a condition of other code that R8 caught and signals again, such as the
  # error of an expression that `r8bench()` runs.
  if (c == first && given && !any(startsWith(class(cond), "r8_"))) {
    return(invisible())
  }
  text <- conditionMessage(cond)
  # R's own error at a limit of `setTimeLimit()`, which R raises wherever the
  # code that runs looks for an interrupt.
  if (what == ".handleSimpleError" && text == "reached elapsed time limit") {
    return(invisible())
  }
  if (signal_recorded(cond)) {
    r8_signals$recorded <- c(utils::tail(r8_signals$recorded, 19L), text)
    return(invisible())
  }
  # The text of an error or a warning of R8's record that R signals again to
  # calling handlers.
  if (
    what %in%
      c(".handleSimpleError", ".signalSimpleWarning") &&
      text %in% r8_signals$recorded
  ) {
    return(invisible())
  }
  # A call that R8's function does not hold was written elsewhere: an
  # expression of the tests that R8 evaluates, such as an argument, signals
  # from the frame of R8's function that evaluates it. The call of a frame
  # carries the srcref of its source, which the body does not, and is
  # compared without it.
  call <- sys.call(c)
  attributes(call) <- NULL
  if (p != c && !signal_written(body(sys.function(p)), call)) {
    return(invisible())
  }
  # A condition that R8's code catches, by `tryCatch()`, `try()`,
  # `suppressWarnings()`, or `suppressMessages()` around the signal, is R8's
  # to handle, as the condition that ends a dry run.
  for (i in rev(seq_len(k - 1L))) {
    f <- sys.function(i)
    caught <- if (identical(f, base::tryCatch)) {
      names(sys.call(i))
    } else if (identical(f, base::suppressWarnings)) {
      "warning"
    } else if (identical(f, base::suppressMessages)) {
      "message"
    }
    if (any(class(cond) %in% caught) && signal_caller(i, parents) == "r8") {
      return(invisible())
    }
  }
  head <- sys.call(p)[[1L]]
  if (is.call(head) && identical(head[[1L]], as.name("::"))) {
    head <- head[[3L]]
  }
  fun <- if (is.symbol(head)) as.character(head) else "<anonymous>"
  # A text that a caller outside R8 gives `.message()` is the
  # caller's own line; R8's own texts are R8's conditions.
  if (
    fun == ".message" &&
      !inherits(cond, "r8_info") &&
      signal_caller(p, parents) != "r8"
  ) {
    return(invisible())
  }
  key <- paste(fun, class(cond)[[1L]], signal_pattern(text), sep = "\t")
  if (is.null(r8_signals$found[[key]])) {
    r8_signals$found[[key]] <- signal_test()
  }
  invisible()
}

# Records the message `cond`, which no handler took, with the test that is
# running, and answers that it is taken, so that R8 prints none and signals the
# next one. A test that reads what R8 prints captures the stream of messages,
# and a line that the hook `r8.progress` has prints nowhere: its `throttle` is
# the constant 0.
signal_untaken <- function(cond, throttle) {
  if (sink.number(type = "message") != 2L || identical(body(throttle), 0L)) {
    return(FALSE)
  }
  line <- paste0(
    signal_plain(conditionMessage(cond)),
    "\n    in ",
    signal_test()
  )
  r8_signals$untaken <- c(r8_signals$untaken, line)
  TRUE
}

# Who called the frame `i` of base R: the owner of its nearest caller outside
# base R, by the frames' parents `parents`.
signal_caller <- function(i, parents) {
  owner <- "base"
  while (owner == "base" && parents[[i]] > 0L && parents[[i]] < i) {
    i <- parents[[i]]
    owner <- signal_owner(sys.function(i))
  }
  owner
}


# The keys that `conditions-without-code.tsv` lists.
signal_listed <- function() {
  path <- testthat::test_path("conditions-without-code.tsv")
  if (!file.exists(path)) {
    return(character())
  }
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  lines[nzchar(lines) & !startsWith(lines, "#")]
}

# Ends the check: removes the tracers and fails the run with each condition
# without a code that the list does not hold.
signal_end <- function() {
  for (what in r8_signals$traced) {
    suppressMessages(untrace(what, where = baseenv()))
  }
  suppressMessages(untrace("r8_signal_info", where = asNamespace("R8")))
  untaken <- r8_signals$untaken
  if (length(untaken)) {
    cat("Messages that the tests print:", untaken, sep = "\n", file = stderr())
  }
  keys <- sort(setdiff(names(r8_signals$found), signal_listed()))
  if (length(keys)) {
    # Each line on the standard error, since R cuts the message of an error
    # at `getOption("warning.length")` characters.
    for (k in keys) {
      cat(
        k,
        "\n    in ",
        r8_signals$found[[k]],
        "\n",
        sep = "",
        file = stderr()
      )
    }
    stop(
      length(keys),
      " conditions of R8 without a code of the core's catalog or with a ",
      "text other than its record's, which conditions-without-code.tsv ",
      "does not list, each above as its function, class, and message, ",
      "and its test",
      call. = FALSE
    )
  }
  if (length(untaken)) {
    stop(length(untaken), " messages of R8 that no test takes", call. = FALSE)
  }
}


# Starts the check: assigns `codes`, the codes of the package's conditions,
# then traces the functions of base R that signal, and defers its end to the
# end of the run. `tests` is the environment of the tests, the parent of each
# test file's environment, where testthat sources the setup files: a copy of
# the package's namespace, whose parent is its imports. The helpers are in
# the attached package under `load_all()`, and in `tests` under
# `test_check()`, off the search path. A tracer runs in the frame of the traced
# function of base R, where a name resolves through base R, the global
# environment, and the search path: each tracer's call holds the function
# `signal_seen()` itself, which reaches every other name of the check through
# its own environment, in both modes.
signal_start <- function(tests, codes) {
  r8_signals$tests <- tests
  r8_signals$codes <- codes
  r8_signals$recorded <- character()
  for (what in r8_signals$traced) {
    suppressMessages(trace(
      what,
      tracer = bquote(.(signal_seen)(environment(), .(what))),
      where = baseenv(),
      print = FALSE
    ))
  }
  # After the first expression of its body, which signals the message.
  suppressMessages(trace(
    "r8_signal_info",
    tracer = bquote(if (!taken) taken <- .(signal_untaken)(cond, throttle)),
    at = 3L,
    where = asNamespace("R8"),
    print = FALSE
  ))
  # withr, which testthat imports, runs the code deferred to the end of the
  # run.
  getExportedValue("withr", "defer")(signal_end(), testthat::teardown_env())
}
