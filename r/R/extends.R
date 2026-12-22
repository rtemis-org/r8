# extends.R
# ::R8::
# 2026- EDG rtemis.org

# spec: R8/class-system#inheritance

# %% r8ancestors ----
#' The ancestors of a struct
#'
#' The parents of a struct through `extends`, the nearest first. A child's
#' values belong to the class of each ancestor, and an impl of an ancestor
#' applies to them where the child has none.
#'
#' @param type An R8 struct type object, or a value of one.
#'
#' @return Character: The qualified names of the ancestors; empty for a
#'   struct without `extends`. A stale struct, which extends an earlier
#'   declaration of its parent, raises `r8_type_error`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Range <- new_struct("Range", fields = list(lo = type_double(), hi = type_double()))
#' Window <- new_struct("Window", fields = list(label = type_character()), extends = Range)
#' r8ancestors(Window)
#' options(op)
#'
#' @export
r8ancestors <- function(type) {
  name <- type_name_of(type)
  a <- ancestry(name)
  if (isTRUE(a[["stale"]])) {
    stale_abort(name, a[["parent"]])
  }
  a[["ancestors"]]
} # /R8::r8ancestors


# %% type_name_of ----
#' The qualified name of a struct type object or of a value's type
#'
#' @param type An R8 struct type object, or a value of one.
#'
#' @return Character: The qualified name.
#'
#' @keywords internal
#' @noRd
type_name_of <- function(type) {
  if (inherits(type, "r8_struct_type")) {
    ensure_registered(type)
    return(attr(type, "r8_name"))
  }
  if (is_value(type) && is.null(value_variant(type))) {
    return(value_type(type))
  }
  refuse_argument("type", type, "struct_type_or_value")
} # /R8::type_name_of


# %% r8upcast ----
#' The value of an ancestor that a child's value holds
#'
#' A child holds its ancestors' fields first, so the value of an ancestor is
#' those fields with the ancestor's type. The fields are the child's own
#' objects, not copies, and a Rust-stored ancestor's codec builds its state
#' from them. The result is valid: the child's rules include the
#' ancestor's, which read the ancestor's fields only. `r8convert(x, Parent)`
#' returns the same value, and an impl of the ancestor in compiled code
#' receives it. A value of any table type upcasts to [Raven], as [r8to_raven()]
#' gives it, since every table dispatches as a raven after its own type.
#'
#' @param x A value of a struct with `extends`, or of a table.
#' @param type An R8 struct type object: `x`'s type or one of its ancestors; or
#'   [Raven] for a table.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param verbosity Integer [0, Inf): 0 writes no message, and 1 and above name
#'   the rules of a table that its raven leaves out.
#'
#' @return A value of `type`; `x` itself when `type` is its type.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Range <- new_struct("Range", fields = list(lo = type_double(), hi = type_double()))
#' Window <- new_struct("Window", fields = list(label = type_character()), extends = Range)
#' r8upcast(Window(lo = 1, hi = 2, label = "w"), Range)
#' options(op)
#'
#' @export
r8upcast <- function(x, type, ..., verbosity = 1L) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  # Every table is a raven, as it dispatches.
  if (
    is_value(x) &&
      inherits(x, "r8_table") &&
      identical(attr(type, "r8_name", exact = TRUE), "R8::Raven")
  ) {
    return(r8to_raven(x, verbosity = verbosity))
  }
  if (!is_value(x) || !is.null(value_variant(x))) {
    refuse_argument("x", x, "struct_value")
  }
  if (!inherits(type, "r8_struct_type")) {
    refuse_argument("type", type, "struct_type")
  }
  ensure_registered(type)
  require_current(x)
  target <- attr(type, "r8_name")
  source <- value_type(x)
  if (identical(source, target)) {
    return(x)
  }
  a <- ancestry(source)
  if (isTRUE(a[["stale"]])) {
    stale_abort(source, a[["parent"]])
  }
  if (!target %in% a[["ancestors"]]) {
    r8_fail(
      "not_ancestor",
      target = target,
      source = source,
      ancestors = a[["ancestors"]],
      received = type
    )
  }
  if (identical(attr(type, "r8_storage"), "rust")) {
    check_codec(target, attr(type, "r8_package") %||% "")
  }
  .Call(.r8_native[["upcast"]], x, target)
} # /R8::r8upcast


# %% r8next_impl ----
#' Call the next impl of the running method
#'
#' Called from the body of an impl, `r8next_impl()` calls the impl that the
#' running one takes precedence over: that of the nearest ancestor, after the
#' type that provides the running impl, with an impl of the trait, or else the
#' trait's default implementation. For a method that dispatches on several
#' arguments, the next impl is the most specific applicable impl less specific
#' than the running one; when two are, each more specific in one position,
#' `r8next_impl(Type, ...)` names the one to continue to. It passes the current
#' values of the running impl's formals, so an impl may change its arguments
#' first, as with `NextMethod()`; generics in the next impl dispatch on the
#' values passed. Every impl that R8 registers continues this way, an S3 method
#' declared with `implement()` or `impl()` included.
#'
#' @param ... Optional R8 type objects: the impl to continue to, one per
#'   dispatched argument, by position or by name, as `implement()` takes
#'   them; it applies to the current arguments.
#'
#' @return The value of the next impl. Without a next impl, with two next
#'   impls, and for a dispatched argument to which the running impl does not
#'   apply, such as one assigned a value of an ancestor, raises
#'   `r8_dispatch_error`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Range <- new_struct("Range", fields = list(lo = type_double(), hi = type_double()))
#' Window <- new_struct("Window", fields = list(label = type_character()), extends = Range)
#' span_text <- generic("span_text", params(x))
#' implement(span_text, Range) <- function(x) paste(x$lo, "to", x$hi)
#' implement(span_text, Window) <- function(x) paste(x$label, r8next_impl())
#' span_text(Window(lo = 1, hi = 2, label = "w"))
#' options(op)
#'
#' @export
r8next_impl <- function(...) {
  chosen <- list(...)
  caller <- sys.function(sys.parent())
  provider <- attr(caller, "r8_provider")
  if (is.null(provider)) {
    r8_fail("next_impl_outside_impl")
  }
  frame <- parent.frame()
  formal_names <- names(formals(caller))
  trait_name <- provider[[1L]]
  method <- provider[[2L]]
  running <- provider[[3L]]
  dispatch <- method_dispatch(trait_name, method) %||% formal_names[[1L]]
  values <- lapply(dispatch, get, envir = frame)
  s3 <- is.null(.r8_traits[[trait_name]])
  fn <- if (s3) {
    next_s3_impl(trait_name, values[[1L]], running, chosen, dispatch)
  } else {
    next_provider(trait_name, method, dispatch, values, running, chosen)
  }
  # The key of an impl, and the type of a method of an S3 generic without a
  # trait, which is its own text.
  after <- if (!is.null(fn)) {
    NULL
  } else if (nzchar(running) && !s3) {
    key_text(running)
  } else {
    running
  }
  if (
    is.null(fn) &&
      length(chosen) == 0L &&
      length(dispatch) == 1L &&
      is_host_key(after) &&
      maps_s3_generic(trait_name, method)
  ) {
    # The S3 method after the class, from the frame UseMethod() called.
    up <- 1L
    while (
      sys.parent(up) > 0L &&
        !exists(".Generic", envir = sys.frame(sys.parent(up)), inherits = FALSE)
    ) {
      up <- up + 1L
    }
    dispatch_frame <- sys.frame(sys.parent(up))
    # An impl that another one continued runs in the frame of the first: the
    # classes after its own are next.
    classes <- dispatch_frame[[".Class"]]
    at <- match(host_key_class(after), classes)
    if (!is.na(at)) {
      assign(".Class", classes[-seq_len(at)], envir = dispatch_frame)
      on.exit(assign(".Class", classes, envir = dispatch_frame))
    }
    return(do.call("NextMethod", list(), envir = dispatch_frame))
  }
  if (is.null(fn)) {
    r8_fail(
      "next_impl_missing",
      trait_name = trait_name,
      method = method,
      types = vapply(values, value_type_text, character(1)),
      after = after
    )
  }
  args <- list()
  for (n in formal_names) {
    if (identical(n, "...")) {
      args <- c(args, eval(quote(list(...)), frame))
    } else if (!eval(call("missing", as.name(n)), frame)) {
      args[n] <- list(get(n, envir = frame))
    }
  }
  do.call(fn, args)
} # /R8::r8next_impl


# %% maps_s3_generic ----
#' Whether a trait method is the method of an existing S3 generic
#'
#' @param trait_name Character: The trait's qualified name.
#' @param method Character: The method name.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
maps_s3_generic <- function(trait_name, method) {
  t <- .r8_traits[[trait_name]]
  if (is.null(t)) {
    return(FALSE)
  }
  g <- unclass(t)[["generics"]][[method]]
  is.function(g) && !inherits(g, "r8_generic") && !is_s4_generic(g)
} # /R8::maps_s3_generic


# %% method_dispatch ----
#' The dispatched arguments of a trait method
#'
#' @param trait_name Character: The trait's qualified name.
#' @param method Character: The method name.
#'
#' @return Character, or `NULL` for a method of an S3 generic.
#'
#' @keywords internal
#' @noRd
method_dispatch <- function(trait_name, method) {
  t <- .r8_traits[[trait_name]]
  if (is.null(t)) {
    return(NULL)
  }
  for (m in trait_ir(t)[["methods"]]) {
    if (identical(m[["name"]], method)) {
      return(dispatch_names(m[["params"]]))
    }
  }
  NULL
} # /R8::method_dispatch


# %% next_provider ----
#' The function of the provider that a continuation runs
#'
#' The core decides what follows the running impl for the current values of the
#' dispatched arguments, or what provides the method of the impl that the
#' continuation names (`r8_next_provider()`).
#'
#' @param trait_name,method Character: The trait's qualified name and the
#'   method.
#' @param dispatch Character: The names of the dispatched arguments.
#' @param values List: Their current values.
#' @param running Character: The key of the running impl, `""` for the trait's
#'   default implementation.
#' @param chosen List: The type objects of the impl named, empty for none.
#'
#' @return Function, or `NULL` where nothing follows. An argument to which the
#'   impl does not apply, an impl that is not registered, an ambiguous call,
#'   and an impl of `From` raise `r8_dispatch_error`.
#'
#' @keywords internal
#' @noRd
next_provider <- function(
  trait_name,
  method,
  dispatch,
  values,
  running,
  chosen
) {
  named <- if (length(chosen) > 0L) {
    r8_impl_key(
      trait_name,
      attr(impl_tuple(chosen, dispatch, trait_name), "ir")
    )
  }
  for (x in values) {
    if (is_value(x)) {
      other_abort(x, trait_name = trait_name, method = method)
    }
  }
  a <- dispatch_args(values)
  provider <- unwrap(
    r8_next_provider(
      trait_name,
      method,
      a[["types"]],
      a[["chains"]],
      running,
      named
    )
  )
  provider_fn(trait_name, method, provider)
} # /R8::next_provider


# %% next_s3_impl ----
#' The next impl of a method that `implement()` declares for an S3 generic
#'
#' Such a method has no trait, and serves an R8 type and its descendants.
#'
#' @param generic Character: The S3 generic.
#' @param x The value of the dispatched argument.
#' @param running Character: The type of the running method.
#' @param chosen List: The type object of the method named, empty for none.
#' @param dispatch Character: The name of the dispatched argument.
#'
#' @return Function, or `NULL` where nothing follows.
#'
#' @keywords internal
#' @noRd
next_s3_impl <- function(generic, x, running, chosen, dispatch) {
  type <- value_type_text(x)
  chain <- chain_keys(x)
  if (length(chosen) == 0L) {
    if (!running %in% chain) {
      r8_fail("next_impl_not_descendant", after = running, type = type)
    }
    return(s3_impl_in_chain(generic, type, after = running))
  }
  positions <- impl_tuple(chosen, dispatch, generic)
  fn <- .r8_s3_impls[[method_key(generic, positions)]]
  if (is.null(fn)) {
    r8_fail(
      "impl_missing",
      trait_name = generic,
      positions = positions,
      classes = NULL
    )
  }
  if (!positions %in% c("any", chain)) {
    r8_fail(
      "impl_does_not_apply",
      trait_name = generic,
      positions = positions,
      arg = dispatch,
      type = type
    )
  }
  fn
} # /R8::next_s3_impl


# %% chain_keys ----
#' The position keys a value matches, most specific first
#'
#' @param x The value.
#'
#' @return Character: For an R8 value, its type and its ancestors; for an
#'   object with a class, its class vector as `.class2()` gives it, each class
#'   in double quotes, as host-class positions are keyed; for another object,
#'   the keys of the base positions it matches (`r8_base_keys()`).
#'
#' @keywords internal
#' @noRd
chain_keys <- function(x) {
  if (is_value(x)) {
    type <- value_type(x)
    if (is.null(value_variant(x))) c(type, r8ancestors(x)) else type
  } else if (is.list(f <- dispatch_facts(x))) {
    r8_base_keys(f[["typeof"]], f[["dims"]])
  } else {
    paste0("\"", f, "\"")
  }
} # /R8::chain_keys
