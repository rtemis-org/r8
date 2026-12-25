# check.R
# ::R8::
# 2026- EDG rtemis.org

# The errors of the check of a typed generic's call, which the C routines
# `call` and `result` (`r/src/view.c`) raise through R.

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
    unregistered_function_abort(key)
  }
  r8_fail(
    "trait_unregistered",
    trait_name = sub("\\|.*$", "", key),
    method = key_method(key),
    own = FALSE
  )
} # /R8::signature_abort


# %% unregistered_function_abort ----
#' Signal that a typed function is not registered
#'
#' The message names the package that owns the function's namespace where it
#' is loaded, whose `.onLoad()` registers its declarations.
#'
#' @param key Character: The function's qualified name.
#'
#' @return Does not return.
#'
#' @keywords internal
#' @noRd
unregistered_function_abort <- function(key) {
  pkg <- r8_namespace_owner(sub("::.*$", "", key))
  r8_fail(
    "function_unregistered",
    key_text = key,
    pkg = pkg,
    loaded = nzchar(pkg) && isNamespaceLoaded(pkg)
  )
} # /R8::unregistered_function_abort


# %% declared_again_abort ----
#' Signal that a typed function or generic is of an earlier declaration
#'
#' The registered declaration of the name has another digest than the one that
#' the closure holds (`make_function()`, `make_generic()`).
#'
#' @param key Character: A function's qualified name, or `"Trait|method"`.
#' @param ... Not used.
#'
#' @return Does not return; signals `r8_dispatch_error`.
#'
#' @keywords internal
#' @noRd
declared_again_abort <- function(key, ...) {
  name <- sub("\\|.*$", "", key)
  generic <- name != key
  method <- if (generic) key_method(key)
  # The trait of a generic of `generic()` has the generic's name.
  own <- identical(method, sub("^.*::", "", name))
  r8_fail(
    "function_declared_again",
    key_text = name,
    generic = generic,
    method = if (!own) method
  )
} # /R8::declared_again_abort


# %% argument_abort ----
#' Signal the problems of a call's arguments
#'
#' @param key Character: `"Trait|method"`, or a function's qualified name.
#' @param res The problems, of class `r8_problems`, with `suggestions`, the
#'   closing lines of the record.
#' @param env Environment: The frame of the generic or the function, whose
#'   arguments that hold a problem the binding reads, every other argument
#'   left unforced.
#'
#' @return Does not return; signals `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
argument_abort <- function(key, res, env) {
  value_abort(
    res[["errors"]],
    inputs = env,
    key = "value_problems_argument",
    fun = key,
    # An argument of R8's own functions, whose type the user does not
    # declare, takes no suggestion that changes its type.
    own_type = startsWith(key, "R8::")
  )
} # /R8::argument_abort


# %% result_abort ----
#' Signal the problems of a method's result
#'
#' @param key Character: `"Trait|method"` for a method, or the function's
#'   qualified name.
#' @param tuple Character: The key of the impl, `""` for the trait's default
#'   implementation; read for a method.
#' @param res The problems, of class `r8_problems`.
#'
#' @return Does not return; signals `r8_result_error`.
#'
#' @keywords internal
#' @noRd
result_abort <- function(key, tuple, res) {
  method <- grepl("|", key, fixed = TRUE)
  value_abort(
    res[["errors"]],
    paste0(key_method(key), "()"),
    tuple = if (method && nzchar(tuple)) {
      r8_key_positions(tuple)
    },
    trait_default = method && !nzchar(tuple),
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
  r8_fail(
    "rust_body_unregistered",
    key_text = key,
    pkg = r8_namespace_owner(sub("::.*$", "", key)),
    method = NULL,
    tuple = NULL
  )
} # /R8::native_abort
