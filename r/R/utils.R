# utils.R
# ::R8::
# 2026- EDG rtemis.org

# %% r8_raise ----
#' Raise the condition of a message's record
#'
#' The condition's call is the user's call that the frames give
#' (`user_call()`), the function that the user called, however deep the helper
#' that raises.
#'
#' @param record List: The record, as the binding gives it (`r8_message()`):
#'   `class`, `severity`, `message`, `code`, `function`, `headline`,
#'   `expected`, `received`, and `suggestions`.
#' @param data List: Further fields of the condition, such as `problems`.
#'
#' @return `NULL`, invisibly, for a warning; an error does not return.
#'
#' @keywords internal
#' @noRd
r8_raise <- function(record, data = list()) {
  fields <- c(
    record["message"],
    list(call = user_call(sys.nframe())),
    record[c(
      "code",
      "function",
      "headline",
      "expected",
      "received",
      "suggestions"
    )],
    list(problems = data[["problems"]]),
    data[setdiff(names(data), "problems")]
  )
  cond <- structure(class = record[["class"]], fields)
  if (identical(record[["severity"]], "warning")) {
    warning(cond)
    return(invisible(NULL))
  }
  stop(cond)
} # /R8::r8_raise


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
#' @param data List: Further fields of the condition, such as `problems`.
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


# %% RUNTIME_PACKAGES ----
# The packages of R8's runtime, whose closures are R8 functions to the walk of
# `user_call()`.
RUNTIME_PACKAGES <- c("R8", "R8.io")


# %% frame_kind ----
#' What a frame's function is to the walk of `user_call()`
#'
#' @param f Function: The frame's function.
#'
#' @return Character: `"typed"` for a typed function (class `r8_function`);
#'   `"r8"` for a generic (class `r8_generic`) and a closure of the namespace
#'   of a package of `RUNTIME_PACKAGES`, R8's generated constructors and type
#'   objects among them; `"base"` for a function of base R; `"other"`
#'   otherwise.
#'
#' @keywords internal
#' @noRd
frame_kind <- function(f) {
  if (inherits(f, "r8_function")) {
    return("typed")
  }
  if (inherits(f, "r8_generic")) {
    return("r8")
  }
  env <- environment(f)
  if (is.null(env)) {
    return("base")
  }
  top <- topenv(env)
  if (identical(top, .BaseNamespaceEnv)) {
    return("base")
  }
  if (isNamespace(top) && environmentName(top) %in% RUNTIME_PACKAGES) {
    return("r8")
  }
  "other"
} # /R8::frame_kind


# %% user_call ----
#' The user's call that an R8 condition names
#'
#' Walks from the frame `frame` outward, from each frame to its caller, and
#' gives the call of the outermost frame of an R8 function whose caller is not
#' one: the function that the user called. A frame of a typed function, a
#' generic, or a closure of R8's runtime is R8's (`frame_kind()`). A frame of
#' base R, such as that of `lapply()`, `do.call()`, `Reduce()`, `tryCatch()`,
#' or `withCallingHandlers()`, continues the walk without being R8's; a frame
#' of any other function ends it. So `lapply(xs, r8upcast, type = p)` names
#' `FUN(X[[i]], ...)`, as R names the frame.
#'
#' The caller of a frame is its parent frame (`sys.parents()`), the frame
#' whose code made the call. Two frames that compiled code calls take the
#' frame below them on the stack: one evaluated in a namespace, whose parent R
#' gives as itself or a later frame, and one evaluated at the top level whose
#' call has a function, not a name, at its head, above a frame of R8. The body
#' of a typed function is the user's code: a frame whose parent is a typed
#' function's frame ends the walk.
#'
#' @param frame Integer: The frame that raises.
#'
#' @return The call, or `NULL` where no frame is R8's.
#'
#' @keywords internal
#' @noRd
user_call <- function(frame) {
  parents <- sys.parents()
  found <- 0L
  i <- frame
  while (i > 0L) {
    kind <- frame_kind(sys.function(i))
    if (identical(kind, "other")) {
      break
    }
    if (!identical(kind, "base")) {
      found <- i
    }
    p <- parents[[i]]
    if (
      p >= i ||
        (p == 0L &&
          i > 1L &&
          is.function(sys.call(i)[[1L]]) &&
          frame_kind(sys.function(i - 1L)) %in% c("r8", "typed"))
    ) {
      p <- i - 1L
    } else if (p > 0L && identical(frame_kind(sys.function(p)), "typed")) {
      break
    }
    i <- p
  }
  if (found > 0L) sys.call(found)
} # /R8::user_call


# %% .user_call ----
#' The user's call of a function of R8's runtime
#'
#' For packages of R8's runtime that raise conditions of their own: the call
#' of the outermost frame of a function of R8 or R8.io whose caller is not one,
#' as R8's conditions name it.
#'
#' @return The call, or `NULL` where no function of R8 or R8.io called the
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
    pkg <- getNamespaceName(top)
    declared <- utils::packageDescription(pkg, fields = "Config/R8/namespace")
    ns <- if (is.character(declared) && !is.na(declared)) declared else pkg
    if (!is_name(ns)) {
      r8_fail(
        "declaring_namespace_package",
        pkg = pkg,
        ns = ns
      )
    }
    if (!environmentIsLocked(top)) {
      if (is.null(table)) {
        table <- new.env(parent = emptyenv())
        table[["entries"]] <- list()
        assign(".__r8__", table, envir = top)
      }
      table[["namespace"]] <- ns
    }
    return(ns)
  }
  ns <- getOption("r8.namespace", "global")
  if (!is_name(ns)) {
    r8_fail(
      "declaring_namespace_option_r8_namespace",
      ns = ns
    )
  }
  ns
} # /R8::declaring_namespace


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
    namespace_taken(namespace, package, owner)
  }
  invisible(NULL)
} # /R8::claim_namespace


# %% namespace_taken ----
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
namespace_taken <- function(namespace, package, owner) {
  r8_fail(
    "namespace_owned",
    namespace = namespace,
    owner = owner,
    package = package
  )
} # /R8::namespace_taken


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
  if (!exists(".__r8__", envir = top, inherits = FALSE)) {
    assign(".__r8__", new.env(parent = emptyenv()), envir = top)
    top[[".__r8__"]][["entries"]] <- list()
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
