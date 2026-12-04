# check.R
# ::R8::
# 2026- EDG rtemis.org

# The errors of the check of a typed generic's call, which the C routines
# `call` and `result` (`r/src/view.c`) raise through R.
# spec: R8/class-system#checks-at-a-call

# %% key_method ----
#' The method of a key
#'
#' @param key Character: `"Trait|method"`.
#'
#' @return Character: The method's name.
#'
#' @keywords internal
#' @noRd
key_method <- function(key) {
  if (!grepl("|", key, fixed = TRUE)) {
    # A function's key is its qualified name.
    return(sub("^.*::", "", key))
  }
  substr(key, regexpr("|", key, fixed = TRUE) + 1L, nchar(key))
} # /R8::key_method


# %% signature_abort ----
#' Signal that a typed generic's trait is not registered
#'
#' @param key Character: `"Trait|method"`.
#' @param ... Not used.
#'
#' @return Does not return; signals `r8_dispatch_error`.
#'
#' @keywords internal
#' @noRd
signature_abort <- function(key, ...) {
  # A function's key is its qualified name, and a method's `"Trait|method"`.
  if (!grepl("|", key, fixed = TRUE)) {
    pkg <- r8_namespace_owner(sub("::.*$", "", key))
    r8_fail(
      "function_not_registered",
      key_text = key,
      pkg = pkg,
      loaded = nzchar(pkg) && isNamespaceLoaded(pkg)
    )
  }
  r8_fail("trait_unregistered", key_text = key)
} # /R8::signature_abort


# %% argument_abort ----
#' Signal the problems of a call's arguments
#'
#' Names an argument that the call omitted by its default: "`n`, its default
#' `length(x)`".
#'
#' @param key Character: `"Trait|method"`, or a function's qualified name.
#' @param res The problems, of class `r8_problems`, with `suggestions`, the
#'   closing lines of the record.
#' @param env Environment: The frame of the generic or the function.
#'
#' @return Does not return; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
argument_abort <- function(key, res, env) {
  errors <- res[["errors"]]
  params <- sub("^/([^/]*).*$", "\\1", errors[["path"]])
  frame <- Position(
    function(f) identical(f, env),
    sys.frames(),
    right = TRUE
  )
  fmls <- if (!is.na(frame)) formals(sys.function(frame))
  for (i in seq_along(params)) {
    p <- params[[i]]
    # A rule over several parameters has no parameter of its own.
    if (
      !nzchar(p) ||
        !p %in% names(fmls) ||
        is.null(fmls) ||
        !eval(as.call(list(quote(missing), as.name(p))), env) ||
        identical(fmls[[p]], quote(expr = ))
    ) {
      next
    }
    if (!is.null(errors[["subject"]])) {
      errors[["subject"]][[i]] <- paste0(
        errors[["subject"]][[i]],
        ", its default `",
        deparse1(fmls[[p]]),
        "`"
      )
    }
    where <- paste0("`", errors[["where"]][[i]], "`")
    if (startsWith(errors[["message"]][[i]], where)) {
      errors[["message"]][[i]] <- paste0(
        where,
        if (identical(errors[["where"]][[i]], p)) ", its" else ", of its",
        " default `",
        deparse1(fmls[[p]]),
        "`,",
        substr(
          errors[["message"]][[i]],
          nchar(where) + 1L,
          nchar(errors[["message"]][[i]])
        )
      )
    }
  }
  inputs <- mget(
    unique(params[nzchar(params)]),
    envir = env,
    ifnotfound = list(NULL)
  )
  # One argument of the wrong kind of object, or absent, at its root, which
  # the record words by its class and size.
  root <- length(params) == 1L &&
    length(errors[["code"]]) == 1L &&
    errors[["code"]] %in% c("not_implementor", "missing_value") &&
    identical(errors[["path"]], paste0("/", params))
  value_abort(
    "Invalid arguments of",
    paste0(key_method(key), "()"),
    errors,
    inputs = inputs,
    key = "value_problems_argument",
    fun = key,
    closing = res[["suggestions"]],
    # An argument of R8's own functions, whose type the user does not
    # declare, takes no suggestion that changes its type.
    own_type = startsWith(key, "R8::"),
    wrong_kind = if (root) list(argument = params, value = inputs[[params]])
  )
} # /R8::argument_abort


# %% provider_text ----
#' The source of a result, for messages
#'
#' @param tuple Character: The tuple key of the impl, `""` for the trait's
#'   default implementation.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
provider_text <- function(tuple) {
  if (!nzchar(tuple)) {
    return("the trait's default implementation")
  }
  positions <- strsplit(tuple, ",", fixed = TRUE)[[1L]]
  text <- paste0("`", positions, "`", collapse = ", ")
  paste0(
    "its method for ",
    if (length(positions) > 1L) paste0("(", text, ")") else text
  )
} # /R8::provider_text


# %% result_abort ----
#' Signal the problems of a method's result
#'
#' @param key Character: `"Trait|method"`.
#' @param tuple Character: The tuple key of the impl.
#' @param res The problems, of class `r8_problems`.
#'
#' @return Does not return; signals `r8_result_error`.
#'
#' @keywords internal
#' @noRd
result_abort <- function(key, tuple, res) {
  value_abort(
    "Invalid result of",
    paste0(key_method(key), "()"),
    res[["errors"]],
    source = if (grepl("|", key, fixed = TRUE)) provider_text(tuple),
    key = "value_problems_result",
    fun = key
  )
} # /R8::result_abort


# %% self_abort ----
#' Signal that a method that returns `Self` returned another type
#'
#' @param key Character: `"Trait|method"`.
#' @param x The call's first dispatched argument.
#' @param out List: The result, and the impl's provider.
#'
#' @return Does not return; signals `r8_result_error`.
#'
#' @keywords internal
#' @noRd
self_abort <- function(key, x, out) {
  result_abort(
    key,
    out[[2L]][[3L]],
    list(errors = r8_self_problems(value_type_text(x), out[[1L]]))
  )
} # /R8::self_abort


# %% compiled_abort ----
#' Signal the error that compiled code returned
#'
#' @param code Character: The error's code, `"panic"` for a panic; `""`
#'   gives `"no_code"`.
#' @param message Character: The compiled code's message; `""` names the
#'   missing message.
#'
#' @return Does not return; signals `r8_compiled_error`, or `r8_panic` for a
#'   panic.
#'
#' @keywords internal
#' @noRd
compiled_abort <- function(code, message) {
  if (!nzchar(code)) {
    code <- "no_code"
  }
  if (!nzchar(message)) {
    message <- "the compiled code returned an error without a message"
  }
  panic <- identical(code, "panic")
  r8_fail(
    if (panic) "compiled_panic" else "compiled_error",
    message = message,
    code = code,
    panic = panic
  )
} # /R8::compiled_abort


# %% native_abort ----
#' Signal that no package registered the compiled body of a function
#'
#' @param key Character: The function's qualified name.
#' @param ... Not used.
#'
#' @return Does not return; signals `r8_dispatch_error`.
#'
#' @keywords internal
#' @noRd
native_abort <- function(key, ...) {
  pkg <- r8_namespace_owner(sub("::.*$", "", key))
  r8_fail(
    "rust_body_unregistered",
    key_text = key,
    pkg = pkg
  )
} # /R8::native_abort
