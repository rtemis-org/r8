# utils.R
# ::R8::
# 2026- EDG rtemis.org

# %% r8_condition ----
#' The condition of a message's record
#'
#' A message (severity `info`) ends its text in a newline, as `message()`
#' writes one. Where R8's messages show styles (`message_style()`), the text of
#' the field `message` is styled in ANSI by the roles of the core
#' (`rtemis_r8::diagnostic::styled`); the fields `headline`, `expected`,
#' `received`, and `suggestions` stay plain.
#'
#' @param record List: The record, as the binding gives it (`r8_message()`):
#'   `class`, `severity`, `kind`, `message`, `code`, `function_name`,
#'   `headline`, `detail`, `expected`, `received`, `suggestions`, `cause`, and
#'   `problems`, the data frame of a value's problems or `NULL`.
#' @param data List: Further fields of the condition, such as `parent`.
#' @param call Optional call: The condition's call.
#' @param fun Optional Character: The qualified name of the function that the
#'   condition names.
#'
#' @return A condition of the classes `record[["class"]]`.
#'
#' @keywords internal
#' @noRd
r8_condition <- function(
  record,
  data = list(),
  call = NULL,
  fun = record[["function_name"]]
) {
  fields <- c(
    record["message"],
    list(call = call),
    record[c("code", "kind", "severity")],
    list(function_name = fun),
    record[c(
      "headline",
      "detail",
      "expected",
      "received",
      "suggestions",
      "cause",
      "problems"
    )],
    data
  )
  style <- message_style()
  if (!is.null(style)) {
    fields[["message"]] <- r8_message_styled(
      fields[["message"]],
      record[["severity"]],
      style
    )
  }
  if (identical(record[["severity"]], "info")) {
    fields[["message"]] <- paste0(fields[["message"]], "\n")
  }
  structure(class = record[["class"]], fields)
} # /R8::r8_condition


# %% message_style ----
#' The style of R8's messages
#'
#' R8's messages, its conditions and the lines of [.message()], show styles
#' where the setting `output_type` gives `"ansi"` for them: the option
#' `r8.output_type`, the environment variable `R8_OUTPUT_TYPE`, then the
#' session as for `print()` (`output_facts()`), with standard error in place
#' of standard output, and plain text in a session that is not interactive,
#' such as `Rscript` and a test. The theme is the setting `theme`.
#'
#' @return `NULL` for plain text, or a list of `theme`, a theme table or
#'   `NULL` for R8's theme, and `depth`, `"256"` or `"24bit"`.
#'
#' @keywords internal
#' @noRd
message_style <- function() {
  tryCatch(
    {
      facts <- output_facts()
      facts[["running"]] <- NULL
      facts[["running_depth"]] <- NULL
      facts[["terminal"]] <- interactive() && isatty(stderr())
      if (!interactive()) {
        facts[["host"]] <- "other"
      }
      out <- r8_determine_output(NULL, facts)
      if (identical(out[["type"]], "ansi")) {
        list(theme = determine_theme(NULL), depth = out[["depth"]])
      }
    },
    error = function(e) NULL
  )
} # /R8::message_style


# %% r8_raise ----
#' Raise the condition of a warning's or an error's record
#'
#' The condition's call is the user's call that the frames give
#' (`user_frame()`), the function that the user called, however deep the helper
#' that raises; where the record names no function, its `function_name` is
#' the qualified name of that call's function (`frame_function()`). An error
#' drops the changes that the call made before it failed (`r8_inform()`), so
#' that no later message states them.
#'
#' @param record List: The record, as the binding gives it (`r8_message()`).
#' @param data List: Further fields of the condition, such as `parent`.
#' @param frame Integer or `NULL`: The frame from which the walk to the user's
#'   call starts, such as the frame of the loop of a typed function's calls
#'   for an error that its calling handler raises; `NULL` for the frame of
#'   `r8_raise()`.
#'
#' @return `NULL`, invisibly, for a warning and for a message of the
#'   severity `info`, which is signaled and printed under the command's
#'   throttle (`r8_signal_info()`), as R8's own messages are; an error does not
#'   return.
#'
#' @keywords internal
#' @noRd
r8_raise <- function(record, data = list(), frame = NULL) {
  found <- user_frame(frame %||% sys.nframe())
  fun <- record[["function_name"]]
  if (is.null(fun) && found > 0L) {
    fun <- frame_function(sys.function(found))
  }
  cond <- r8_condition(
    record,
    data,
    call = if (found > 0L) frame_call(found),
    fun = fun
  )
  if (identical(record[["severity"]], "warning")) {
    warning(cond)
    return(invisible(NULL))
  }
  if (identical(record[["severity"]], "info")) {
    r8_signal_info(cond, function(c) {
      .Call(
        wrap__r8_notes_throttle,
        c[["kind"]],
        c[["code"]],
        c[["function_name"]] %||% ""
      )
    })
    return(invisible(NULL))
  }
  .Call(wrap__r8_conversion_drop)
  stop(cond)
} # /R8::r8_raise


# %% unwrap ----
#' The binding's value, or its refusal raised
#'
#' @param res The result of a function of the binding: its value, or in its
#'   place the refusal of class `r8_refused` that it returned.
#'
#' @return `res`, where it is no refusal; a refusal's record is raised
#'   through `r8_raise()`.
#'
#' @keywords internal
#' @noRd
unwrap <- function(res) {
  if (inherits(res, "r8_refused")) {
    r8_raise(res[["record"]])
  }
  res
} # /R8::unwrap


# %% unwrap_declared ----
#' The binding's value of a declaration, or what refused it raised
#'
#' @param res The result of a function of the binding that evaluates the
#'   caller's code: its value, its refusal (`unwrap()`), or a condition that R
#'   raised: an error, or the user's interrupt, which the handlers of
#'   `interrupt` around the call take, and which otherwise returns to the top
#'   level, as R's own does.
#'
#' @return `res`, where it is a value.
#'
#' @keywords internal
#' @noRd
unwrap_declared <- function(res) {
  if (inherits(res, "interrupt")) {
    signalCondition(res)
    invokeRestart("abort")
  }
  if (inherits(res, "condition")) {
    stop(res)
  }
  unwrap(res)
} # /R8::unwrap_declared


# %% frame_call ----
#' The call of a frame as the user wrote it
#'
#' R's internal dispatch of `cbind()` and `rbind()` calls a method with the
#' call of the internal function, `cbind(deparse.level, ...)`; the frame of
#' `base::cbind()` or `base::rbind()` that called the method holds the user's
#' call, `cbind(x, y)`. Every other frame gives its own call
#' (`written_call()`).
#'
#' @param found Integer: The frame that `user_frame()` gives, greater than 0.
#'
#' @return A call, or `NULL`.
#'
#' @keywords internal
#' @noRd
frame_call <- function(found) {
  p <- sys.parents()[[found]]
  if (p > 0L) {
    f <- sys.function(p)
    if (identical(f, base::cbind) || identical(f, base::rbind)) {
      return(sys.call(p))
    }
  }
  written_call(sys.call(found))
} # /R8::frame_call


# %% written_call ----
#' The call of a condition as the user wrote it
#'
#' A method of R8's classes, called by R's dispatch, names its call by the
#' method, such as `` `[[.r8_value`(dat, "Species") ``; the condition names the
#' generic, `dat[["Species"]]`. A call of a group generic's method, such as
#' `Ops.r8_civil_datetime`, keeps its call. A call of a replacement function
#' carries R's temporary variable `*tmp*` in place of the user's variable, and
#' the condition has no call.
#'
#' @param call A call.
#'
#' @return A call, or `NULL`.
#'
#' @keywords internal
#' @noRd
written_call <- function(call) {
  head <- call[[1L]]
  if (is.symbol(head)) {
    m <- regmatches(
      as.character(head),
      regexec("^(.+)\\.(r8_[a-z0-9_]+)$", as.character(head))
    )[[1L]]
    if (
      length(m) == 3L &&
        !m[[2L]] %in% c("Ops", "Math", "Summary", "Complex")
    ) {
      call[[1L]] <- as.symbol(m[[2L]])
    }
  }
  if ("*tmp*" %in% all.names(call)) NULL else call
} # /R8::written_call


# %% r8_inform ----
#' Raise the message of the changes that a call made
#'
#' The binding holds the changes that the Rust routines of a call made to the
#' values given to it (`conversion.rs`): the stored form of a value given in
#' another storage, and a conversion that a function of conversion asks for.
#' Once the routines have returned, the C routine that ends the call raises
#' their one message by this function (`r8_inform_pending()` in `view.c`, which
#' the R functions of R8 call as the routine `inform`), of the severity `info`
#' and the class `r8_conversion`; the C routine drops the changes at
#' `verbosity` 0 and returns without R code when the call has none.
#'
#' The message is signaled at every call, so that every handler sees it: a
#' calling handler, `tryCatch()`, `suppressMessages()`, and knitr. A message
#' that no handler muffles prints when one of its changes is new to R's
#' top-level command, and is counted otherwise; R8's task callback prints the
#' message of the counted calls when the command ends (`r8_command_end()`), as
#' R's top level prints the warnings of a command. The binding keeps the
#' condition that R builds for a set of changes, and the next calls of the same
#' changes signal it. A call whose changes the command has printed, while no
#' handler that may take the message is established, is counted without its
#' signal (`count_unheard()` in `view.c`), which no handler would see.
#'
#' The message groups the changes by kind at `verbosity` 1 and lists each
#' change at 2 and above; its condition carries the changes as a data frame,
#' `changes`.
#'
#' The call's other messages follow, each signaled in the same way: the keys
#' that a join takes by default (`join_by_default`, of the class
#' `r8_default`), the rules that the call's result leaves (`rules_dropped` and
#' `join_rules`, of the class `r8_rules`), the column types that its result
#' changes (such as `join_types` and `convert_replaced`, of the class
#' `r8_types`), the unique columns that an unpivot takes apart (`unique_not_kept`, of
#' the same class), the units and the descriptions that a write of a whole column
#' drops (`facts_dropped`, of the same class), the columns of original texts that a
#' mark `sensitive` extends to (`texts_sensitive`, of the same class), and the costs and risks that the call meets, of the class
#' `r8_cost`: the calls of typed functions whose body is R code
#' (`calls_in_host`), the memory of a call whose need is above half its limit
#' (`memory_share`), the columns whose calculation is `NaN` (`calculation_nan`), the rows
#' that a call leaves out because a value is missing (`rows_omitted`), and the rows of an
#' interval of a missing endpoint, which match no row (`join_endpoints_missing`).
#' One that no handler muffles prints at the first call of its function in
#' the command, for its kind, and for the kind `cost` its code, and is counted
#' at the others (`r8_notes_throttle()`). The further messages of one kind of a call,
#' such as those of two columns that are `NaN` (`calculation_nan`), print where its first
#' does.
#'
#' @param verbosity Integer [1, Inf): The verbosity of the call.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
r8_inform <- function(verbosity = 1L) {
  # Both are taken before the first signal, whose handler may leave the call.
  cond <- .Call(wrap__r8_conversion_take, verbosity >= 2L)
  notes <- .Call(wrap__r8_notes_take)
  if (!is.null(cond)) {
    if (!inherits(cond, "condition")) {
      cond <- r8_condition(
        cond,
        data = list(changes = attr(cond, "r8_changes"))
      )
      .Call(wrap__r8_conversion_keep, cond)
    }
    r8_signal_info(cond, function(c) .Call(wrap__r8_conversion_throttle, c))
  }
  prints <- list()
  for (record in notes) {
    r8_signal_info(r8_condition(record), function(c) {
      code <- c[["code"]]
      if (is.null(prints[[code]])) {
        answer <- .Call(
          wrap__r8_notes_throttle,
          c[["kind"]],
          code,
          c[["function_name"]] %||% ""
        )
        prints[[code]] <<- min(answer, 1L)
        return(answer)
      }
      prints[[code]]
    })
  }
  invisible(NULL)
} # /R8::r8_inform


# %% service_inform ----
#' Signal the messages of a service of R8's C interface
#'
#' The service calls it as its last step, from the compiled code that the
#' function of the frame below called: at the parameter `verbosity` of a typed
#' function or a generic, and at 1 for any other function.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
service_inform <- function() {
  at <- sys.nframe() - 1L
  verbosity <- if (
    at > 0L && inherits(sys.function(at), c("r8_function", "r8_generic"))
  ) {
    get0("verbosity", envir = sys.frame(at), inherits = FALSE)
  }
  .Call(.r8_c_inform, verbosity %||% 1L)
  invisible(NULL)
} # /R8::service_inform


# %% r8_signal_info ----
#' Signal a message of R8, and print it under the command's throttle
#'
#' Signals `cond` to every handler; a message that no handler muffles prints
#' where `throttle(cond)` answers 1 or 2, and is counted where it answers 0.
#' The command's first message registers R8's task callback, which ends the
#' command (`r8_command_end()`).
#'
#' @param cond A condition of the severity `info`.
#' @param throttle Function: The binding's answer for a message that no
#'   handler took, as `r8_conversion_throttle()` gives it.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
r8_signal_info <- function(cond, throttle) {
  taken <- withRestarts(
    {
      signalCondition(cond)
      FALSE
    },
    muffleMessage = function() TRUE
  )
  said <- if (taken) 0L else throttle(cond)
  if (said > 0L) {
    # A progress line that a map draws is cleared first.
    r8_progress_clear()
    cat(conditionMessage(cond), file = stderr())
    # The command's first message: the callback ends the command.
    if (said == 2L) {
      addTaskCallback(r8_command_end, name = R8_COMMAND_END)
    }
  }
  invisible(NULL)
} # /R8::r8_signal_info


# %% r8_hearing_check ----
#' Check that R8 finds the handlers of a message in the running R
#'
#' A call whose message no handler can take is counted without its signal
#' (`count_unheard()` in `view.c`), when R8 finds no handler above the call:
#' a frame of base R's `withCallingHandlers()` or `tryCatch()` whose handlers
#' name a class of the message, or a global handler (`heard()`). The check
#' holds when these and `globalCallingHandlers()` are the only functions of
#' base R that establish handlers (`.addCondHands`, `.addGlobHands`), and R8
#' finds the handlers of `withCallingHandlers()`, `tryCatch()`, and
#' `suppressMessages()`. Otherwise every call signals its message. The C
#' routine runs it once in a session, before the first call it would count.
#'
#' @return Logical: Whether the check holds.
#'
#' @keywords internal
#' @noRd
r8_hearing_check <- function() {
  heard <- function() .Call(.r8_c_heard, environment())
  base <- .BaseNamespaceEnv
  establishers <- character()
  for (name in ls(base, all.names = TRUE)) {
    f <- get(name, envir = base)
    if (
      is.function(f) &&
        !is.primitive(f) &&
        any(c(".addCondHands", ".addGlobHands") %in% all.names(body(f)))
    ) {
      establishers <- c(establishers, name)
    }
  }
  identical(
    sort(establishers),
    c("globalCallingHandlers", "tryCatch", "withCallingHandlers")
  ) &&
    isTRUE(withCallingHandlers(heard(), message = function(m) NULL)) &&
    isTRUE(withCallingHandlers(heard(), r8_conversion = function(m) NULL)) &&
    isTRUE(withCallingHandlers(heard(), r8_cost = function(m) NULL)) &&
    isTRUE(tryCatch(heard(), message = function(m) NULL)) &&
    isTRUE(suppressMessages(heard()))
} # /R8::r8_hearing_check


# The name of R8's task callback, which ends R's top-level command.
R8_COMMAND_END <- "R8 messages"


# %% r8_command_end ----
#' End R's top-level command for the messages of R8
#'
#' The task callback that `r8_inform()` registers when a command prints its
#' first message: R calls it when the command has completed. It raises the
#' summary of the conversions of the calls that the command counted, then the
#' summary of each other kind of message, in the order of a call's messages
#' (`r8_messages_end()`, `rtemis_r8::table::summaries()`); then a line of
#' the counted end lines of outer maps and one of nested maps
#' (`r8_maps_end()`), each a condition of the code `map_completed_repeated`
#' and the class `r8_progress` (`progress_condition()`); and empties the
#' binding's state for the next command.
#' A command that fails with an error runs no task callback, so its message
#' prints when the next command completes.
#'
#' @param ... The arguments that R gives a task callback, unused.
#'
#' @return `FALSE`, which removes the callback.
#'
#' @keywords internal
#' @noRd
r8_command_end <- function(...) {
  for (record in .Call(wrap__r8_messages_end)) {
    message(r8_condition(record))
  }
  for (record in r8_maps_end()) {
    message(progress_condition(record, "R8::map"))
  }
  FALSE
} # /R8::r8_command_end


# %% r8_fail ----
#' Raise an R8 error whose record the binding words
#'
#' The binding gives the record of the message: its code, its classes from the
#' catalog of messages (`r8_error_<code>`, the class of its kind, `r8_error`),
#' its text, its fields, and the function that refused where the facts name it.
#'
#' @param .key Character: The message, by its key (`r8_message()`). The dot
#'   keeps a fact such as `k` from matching it by a partial name.
#' @param ... The facts that the message names, by name: strings, numbers,
#'   logical values, and the R objects that the line Received describes; the
#'   fact `function` is the qualified name of the function that refused. A
#'   fact is not named `data`.
#' @param data List: Further fields of the condition, such as `parent`.
#'
#' @return Does not return.
#'
#' @keywords internal
#' @noRd
r8_fail <- function(.key, ..., data = list()) {
  r8_raise(r8_message(.key, list(...), "error"), data = data)
} # /R8::r8_fail


# %% r8_warn ----
#' Raise an R8 warning whose record the binding words
#'
#' @param .key Character: The message, by its key (`r8_message()`), which
#'   begins with `warn_`.
#' @param ... The facts that the message names, by name.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
r8_warn <- function(.key, ...) {
  r8_raise(r8_message(.key, list(...), "warning"))
} # /R8::r8_warn


# %% r8_note ----
#' Signal the messages of information of a declaration
#'
#' @param records List: The record of each, which the core words.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
r8_note <- function(records) {
  for (record in records) {
    message(r8_condition(record))
  }
  invisible(NULL)
} # /R8::r8_note


# %% .r8_exports ----
# The exported functions of R8 and their qualified names, the element `table`,
# built at the first raise that names one (`export_table()`).
.r8_exports <- new.env(parent = emptyenv())


# %% export_table ----
#' The exported functions of R8
#'
#' @return List: `functions`, the exported functions, and `names`, their
#'   qualified names, such as `R8::to_raven` (`r8_qualified_names()`).
#'
#' @keywords internal
#' @noRd
export_table <- function() {
  ns <- topenv()
  exports <- sort(getNamespaceExports(ns))
  objects <- mget(exports, envir = ns, inherits = FALSE)
  keep <- vapply(objects, is.function, NA)
  list(
    functions = unname(objects[keep]),
    names = r8_qualified_names("R8", exports[keep])
  )
} # /R8::export_table


# %% frame_function ----
#' The qualified name of the function of a user's call
#'
#' @param f Function: The function of the frame that `user_frame()` gives.
#'
#' @return Character: The qualified name of a typed function, of a generic's
#'   method (`ns::method`), of a type object, or of an export of R8
#'   found by identity; `NULL` for another function, such as an S3 method.
#'
#' @keywords internal
#' @noRd
frame_function <- function(f) {
  cls <- oldClass(f)
  if (!is.null(cls)) {
    if (any(cls == "r8_function")) {
      return(attr(f, "r8_function"))
    }
    if (any(cls == "r8_generic")) {
      # The generic's qualified name, the namespace of its trait and its method.
      return(paste0(
        sub("::[^:]*$", "", attr(f, "r8_trait")),
        "::",
        attr(f, "r8_method")
      ))
    }
    if (any(cls == "r8_type")) {
      return(attr(f, "r8_name"))
    }
  }
  table <- .r8_exports[["table"]]
  if (is.null(table)) {
    table <- .r8_exports[["table"]] <- export_table()
  }
  for (i in seq_along(table[["functions"]])) {
    if (identical(table[["functions"]][[i]], f)) {
      return(table[["names"]][[i]])
    }
  }
  NULL
} # /R8::frame_function


# %% frame_kind ----
#' What a frame's function is to the walk of `user_frame()`
#'
#' @param f Function: The frame's function.
#' @param r8 Environment: The namespace of R8.
#'
#' @return Character: `"typed"` for a typed function (class `r8_function`);
#'   `"r8"` for a generic (class `r8_generic`) and a closure of the namespace
#'   of R8, R8's generated constructors and type objects among them;
#'   `"base"` for a function of base R; `"other"` otherwise.
#'
#' @keywords internal
#' @noRd
frame_kind <- function(f, r8) {
  env <- environment(f)
  if (identical(env, r8)) {
    return("r8")
  }
  cls <- oldClass(f)
  if (!is.null(cls)) {
    if (any(cls == "r8_function")) {
      return("typed")
    }
    if (any(cls == "r8_generic")) {
      return("r8")
    }
  }
  if (is.null(env)) {
    return("base")
  }
  # A closure that a function defines is enclosed by its frame.
  if (!identical(env, .BaseNamespaceEnv)) {
    env <- topenv(env, NULL)
  }
  if (identical(env, r8)) {
    "r8"
  } else if (identical(env, .BaseNamespaceEnv)) {
    "base"
  } else {
    "other"
  }
} # /R8::frame_kind


# %% caller_frame ----
#' The frame whose code called a frame
#'
#' The parent frame (`sys.parents()`), except for two frames that compiled code
#' calls, which take the frame below them on the stack: one evaluated in a
#' namespace, whose parent R gives as itself or a later frame, and one
#' evaluated at the top level whose call has a function, not a name, at its
#' head, above a frame of R8.
#'
#' @param i Integer: The frame, greater than 0.
#' @param parents Integer: What `sys.parents()` gives.
#' @param r8 Environment: The namespace of R8.
#'
#' @return Integer: The frame, or 0 for the top level.
#'
#' @keywords internal
#' @noRd
caller_frame <- function(i, parents, r8) {
  p <- parents[[i]]
  if (p >= i) {
    return(i - 1L)
  }
  if (
    p == 0L &&
      i > 1L &&
      is.function(sys.call(i)[[1L]]) &&
      frame_kind(sys.function(i - 1L), r8) %in% c("r8", "typed")
  ) {
    return(i - 1L)
  }
  p
} # /R8::caller_frame


# %% user_frame ----
#' The frame of the user's call that an R8 condition names
#'
#' Walks from the frame `frame` outward, from each frame to its caller, and
#' gives the outermost frame of an R8 function whose caller is not one: the
#' function that the user called. A frame of a typed function, a
#' generic, or a closure of R8's runtime is R8's (`frame_kind()`). A frame of
#' base R, such as that of `lapply()`, `do.call()`, `Reduce()`, `tryCatch()`,
#' or `withCallingHandlers()`, continues the walk without being R8's; a frame
#' of any other function ends it. So `lapply(xs, r8upcast, type = p)` names
#' `FUN(X[[i]], ...)`, as R names the frame.
#'
#' The caller of a frame is the one that `caller_frame()` gives. The body of a
#' typed function is the user's code: a frame whose parent is a typed
#' function's frame ends the walk.
#'
#' @param frame Integer: The frame that raises.
#' @param parents Integer: What `sys.parents()` gives.
#'
#' @return Integer: The frame, or 0 where no frame is R8's.
#'
#' @keywords internal
#' @noRd
user_frame <- function(frame, parents = sys.parents()) {
  r8 <- environment(sys.function())
  kinds <- character(length(parents))
  found <- 0L
  i <- frame
  while (i > 0L) {
    if (!nzchar(kinds[[i]])) {
      kinds[[i]] <- frame_kind(sys.function(i), r8)
    }
    if (identical(kinds[[i]], "other")) {
      break
    }
    if (!identical(kinds[[i]], "base")) {
      found <- i
    }
    p <- caller_frame(i, parents, r8)
    if (p > 0L && p == parents[[i]]) {
      kinds[[p]] <- frame_kind(sys.function(p), r8)
      if (identical(kinds[[p]], "typed")) {
        break
      }
    }
    i <- p
  }
  found
} # /R8::user_frame


# %% frame_number ----
#' The number of a function's frame on the stack
#'
#' The frame from which `r8_raise()` finds the user's call for an error that a
#' calling handler raises. R signals an error of its own through frames that
#' differ between its versions and between the classes of error, one of them
#' evaluated at the top level, where a walk from the handler's frame would end.
#'
#' @param env Environment: The frame of a function that runs.
#'
#' @return Integer: The number, as `sys.function()` takes it; `NULL` where no
#'   function that runs has the frame.
#'
#' @keywords internal
#' @noRd
frame_number <- function(env) {
  for (i in rev(seq_len(sys.nframe()))) {
    if (identical(sys.frame(i), env)) {
      return(i)
    }
  }
  NULL
} # /R8::frame_number


# %% user_call ----
#' The user's call that an R8 condition names
#'
#' @param frame Integer: The frame that raises.
#'
#' @return The call of the frame that `user_frame()` gives, as the user wrote
#'   it (`frame_call()`), or `NULL` where no frame is R8's.
#'
#' @keywords internal
#' @noRd
user_call <- function(frame) {
  found <- user_frame(frame)
  if (found > 0L) frame_call(found)
} # /R8::user_call


# %% outer_call ----
#' The user's call of a function of R8
#'
#' The binding calls it from the frame that called the binding while it writes
#' a refusal or a message, so that a suggestion holds the call that the user
#' made, also where R's code or `r8_inform()` asks for the message:
#' `r8set_types(dat, types = )`, whose columns `r8set()` sets. A call that R8
#' evaluates by `eval()` is an expression that the user wrote, such as the call
#' in `r8dry_run(r8set(dat, types = ))`, and is the user's call.
#'
#' @param own Logical: Give the list also where the user called the function of
#'   that frame.
#'
#' @return `NULL` where no function of R8 runs in that frame, `TRUE` where the
#'   user called the function of that frame, and otherwise a list:
#'   `fn`, the user's function; `call`, the user's call with each argument
#'   named; `written`, the call as written; `env`, the environment where it is
#'   written; and `ns`, R8's namespace.
#'
#' @keywords internal
#' @noRd
outer_call <- function(own = FALSE) {
  frame <- sys.parent()
  parents <- sys.parents()
  found <- user_frame(frame, parents)
  i <- frame
  r8 <- environment(outer_call)
  while (i > found && i > 0L) {
    p <- caller_frame(i, parents, r8)
    # The frame in which eval() evaluates an expression holds a primitive, the
    # function of `.Internal()`.
    if (p > 0L && p == parents[[i]] && is.primitive(sys.function(p))) {
      found <- i
    }
    i <- p
  }
  if (found == 0L) {
    return(NULL)
  }
  if (found == frame && !own) {
    return(TRUE)
  }
  f <- sys.function(found)
  written <- sys.call(found)
  env <- sys.frame(parents[[found]])
  list(
    fn = f,
    call = match.call(f, written, envir = env),
    written = written,
    env = env,
    ns = r8
  )
} # /R8::outer_call


# %% .user_call ----
#' The user's call of a function of R8's runtime
#'
#' For packages of R8's runtime that raise conditions of their own: the call
#' of the outermost frame of a function of R8 whose caller is not one,
#' as R8's conditions name it.
#'
#' @return The call, or `NULL` where no function of R8 called the
#'   function that calls `.user_call()`.
#'
#' @examples
#' f <- function() .user_call()
#' f()
#'
#' @keywords internal
#' @export
.user_call <- function() {
  user_call(sys.parent())
} # /R8::.user_call


# %% is_name ----
#' An R8 name
#'
#' @param x Object.
#'
#' @return Logical: `x` is one string that the core's name grammar accepts:
#'   a letter, then letters, digits, and underscores, and not a reserved word
#'   of R or Rust (`rtemis_r8::name::Name::new()`).
#'
#' @keywords internal
#' @noRd
is_name <- function(x) {
  !nzchar(r8_name_problem(x))
} # /R8::is_name


# %% declaring_env ----
#' The frame of the code that states a declaration
#'
#' A function of base R that calls a constructor for its caller, as
#' `lapply(names, new_struct, fields = )` does, is no declaring code: the
#' declaration belongs to the first caller whose top-level environment is
#' another than base, and to the global environment where no caller is. A
#' function of another package that calls a constructor for its caller declares
#' in that package's namespace, since R tells it from no function that declares
#' the package's own types.
#'
#' @param env Environment: The frame that called the constructor.
#'
#' @return Environment: `env`, where its top-level environment is not base, or
#'   the frame of the first such caller.
#'
#' @keywords internal
#' @noRd
declaring_env <- function(env) {
  in_base <- function(e) {
    top <- topenv(e)
    identical(top, .BaseNamespaceEnv) || identical(top, baseenv())
  }
  if (!in_base(env)) {
    return(env)
  }
  frames <- sys.frames()
  parents <- sys.parents()
  repeat {
    at <- Position(function(f) identical(f, env), frames, right = TRUE)
    if (is.na(at) || parents[[at]] == 0L) {
      return(globalenv())
    }
    env <- frames[[parents[[at]]]]
    if (!in_base(env)) {
      return(env)
    }
  }
} # /R8::declaring_env


# %% declaring_namespace ----
#' The namespace of declarations made in an environment
#'
#' Code in a package declares types in the namespace of the `DESCRIPTION`
#' field `Config/R8/namespace`, which defaults to the package name. Code
#' outside a package uses the option `r8.namespace`, which defaults to
#' `"global"`.
#'
#' @param env Environment: Where the declaration is made.
#'
#' @return Character: The namespace.
#'
#' @keywords internal
#' @noRd
declaring_namespace <- function(env) {
  top <- topenv(env)
  if (isNamespace(top)) {
    # Read once per loaded namespace and kept in the package's table.
    table <- get0(".__r8__", envir = top, inherits = FALSE)
    if (!is.null(table[["namespace"]])) {
      return(table[["namespace"]])
    }
    ns <- given_namespace(top)
    if (!is_name(ns)) {
      r8_fail(
        "namespace_invalid",
        pkg = getNamespaceName(top),
        ns = ns
      )
    }
    keep_namespace(top, ns)
    return(ns)
  }
  ns <- given_namespace(top)
  if (!is_name(ns)) {
    r8_fail(
      "namespace_option_invalid",
      ns = ns
    )
  }
  ns
} # /R8::declaring_namespace


# %% keep_namespace ----
#' Keep the namespace of a package's declarations in the package's table
#'
#' Makes the table where the namespace has none, and then begins the package's
#' code (`begin_code()`). The table is made once for each loaded namespace, so
#' the code begins once for each load, at its first declaration of any kind and
#' before the core reads the registry for it; a later declaration finds the
#' table. A locked namespace keeps nothing.
#'
#' @param top Environment: The package's namespace.
#' @param ns Character: The namespace of its declarations, a valid name.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
keep_namespace <- function(top, ns) {
  if (environmentIsLocked(top)) {
    return(invisible(NULL))
  }
  table <- get0(".__r8__", envir = top, inherits = FALSE)
  if (is.null(table)) {
    table <- new.env(parent = emptyenv())
    table[["entries"]] <- list()
    assign(".__r8__", table, envir = top)
    begin_code(top, getNamespaceName(top))
  }
  table[["namespace"]] <- ns
  invisible(NULL)
} # /R8::keep_namespace


# %% given_namespace ----
#' The namespace that a package or the session states, unchecked
#'
#' @param top Environment: The top-level environment of the declaring code.
#'
#' @return The namespace that the `DESCRIPTION` of the package states, or the
#'   package's name; outside a package, the value of the option
#'   `r8.namespace`, of any type, or `"global"`.
#'
#' @keywords internal
#' @noRd
given_namespace <- function(top) {
  if (!isNamespace(top)) {
    return(getOption("r8.namespace", "global"))
  }
  pkg <- getNamespaceName(top)
  declared <- utils::packageDescription(pkg, fields = "Config/R8/namespace")
  if (is.character(declared) && !is.na(declared)) declared else pkg
} # /R8::given_namespace


# %% observed_namespace ----
#' What R observes of the namespace of a declaration
#'
#' A valid namespace of a package is kept first (`keep_namespace()`), so that
#' the core checks the declaration against the registry without the package's
#' earlier code.
#'
#' @param env Environment: Where the declaration is made.
#'
#' @return List, as the core's builders read it: `ns`, the namespace as stated,
#'   which the core checks; and `package`, the declaring package, or `""`.
#'
#' @keywords internal
#' @noRd
observed_namespace <- function(env) {
  top <- topenv(env)
  kept <- if (isNamespace(top)) {
    get0(".__r8__", envir = top, inherits = FALSE)[["namespace"]]
  }
  ns <- kept %||% unname(given_namespace(top))
  if (is.null(kept) && isNamespace(top) && is_name(ns)) {
    keep_namespace(top, ns)
  }
  list(
    ns = ns,
    package = declaring_package(env)
  )
} # /R8::observed_namespace


# %% declaring_package ----
#' The package whose code makes a declaration
#'
#' @param env Environment: Where the declaration is made.
#'
#' @return Character: The package name, or `""` outside a package.
#'
#' @keywords internal
#' @noRd
declaring_package <- function(env) {
  top <- topenv(env)
  if (isNamespace(top)) unname(getNamespaceName(top)) else ""
} # /R8::declaring_package


# %% claim_namespace ----
#' Claim a namespace for the declaring package, or abort
#'
#' @param namespace Character: The namespace.
#' @param package Character: The declaring package, or `""`.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
claim_namespace <- function(namespace, package) {
  owner <- r8_claim_namespace(namespace, package)
  if (nzchar(owner)) {
    namespace_abort(namespace, package, owner)
  }
  invisible(NULL)
} # /R8::claim_namespace


# %% namespace_abort ----
#' Abort for a namespace that another package owns
#'
#' @param namespace Character: The namespace.
#' @param package Character: The declaring package, or `""`.
#' @param owner Character: The package that owns the namespace.
#'
#' @return Does not return; aborts with `r8_declaration_error`.
#'
#' @keywords internal
#' @noRd
namespace_abort <- function(namespace, package, owner) {
  r8_fail(
    "namespace_owned",
    namespace = namespace,
    owner = owner,
    package = package
  )
} # /R8::namespace_abort


# %% record_declaration ----
#' Record a declaration in the declaring package's namespace
#'
#' A package's top-level declarations run when the package is installed, in
#' another R session; `r8register()` replays the record when the package
#' loads. Declarations outside a package, or after the namespace is locked,
#' are not recorded.
#'
#' @param env Environment: Where the declaration is made.
#' @param entry List: The declaration, with its `kind`.
#'
#' @return Logical: `TRUE` when the declaration is recorded, invisibly.
#'
#' @keywords internal
#' @noRd
record_declaration <- function(env, entry) {
  top <- topenv(env)
  if (!isNamespace(top) || environmentIsLocked(top)) {
    return(invisible(FALSE))
  }
  table <- top[[".__r8__"]]
  table[["entries"]] <- c(table[["entries"]], list(entry))
  invisible(TRUE)
} # /R8::record_declaration


# %% %||% ----
#' The left value, or the right one when the left is `NULL`
#'
#' Base R defines it from R 4.4.0; R8 supports R 4.3.
#'
#' @param x,y Values.
#'
#' @return `x`, or `y` when `x` is `NULL`.
#'
#' @keywords internal
#' @noRd
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
} # /R8::%||%
