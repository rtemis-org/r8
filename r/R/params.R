# params.R
# ::R8::
# 2026- EDG rtemis.org

# The parameters of a generic or trait method. `params()` reads its call
# unevaluated, so a default stays an R expression, evaluated at each call
# that omits the argument; `arg()` and its shorthands, one per type
# constructor, declare a parameter's type and default.
# spec: R8/class-system#parameters

#' @include types.R
NULL


# %% arg_default ----
#' The value of an argument that a call omits
#'
#' The body of `arg()` and its shorthands, for a function that R calls
#' without a declaration, such as `function(x = arg(type_double())) x`: the
#' default, or R's own error for a missing argument without one.
#'
#' @param default The default, evaluated in the calling function's frame.
#' @param constructor The type constructor of the shorthand, or `arg`; its
#'   name identifies the function (`arg_constructor()`) and is never
#'   evaluated.
#'
#' @return `default`.
#'
#' @keywords internal
#' @noRd
arg_default <- function(default, constructor) {
  if (!missing(default)) {
    return(default)
  }
  # The frames of the shorthand and of the function whose parameter it
  # declares. sys.parent(n) counts contexts, which a forced promise adds to;
  # parent.frame(n) counts callers.
  frames <- sys.frames()
  at <- function(env) {
    Position(function(f) identical(f, env), frames, right = TRUE)
  }
  frame <- parent.frame(2L)
  outer <- at(frame)
  if (!is.na(outer)) {
    given <- sys.call(at(parent.frame(1L)))
    # A call from code that keeps its source carries its reference.
    attr(given, "srcref") <- NULL
    fmls <- formals(sys.function(outer))
    for (n in names(fmls)) {
      if (
        identical(fmls[[n]], given) &&
          eval(as.call(list(quote(missing), as.name(n))), frame)
      ) {
        f <- as.function(c(
          stats::setNames(list(quote(expr = )), n),
          list(as.name(n))
        ))
        cond <- tryCatch(f(), error = identity)
        cond[["call"]] <- sys.call(outer)
        stop(cond)
      }
    }
  }
  r8_fail("arg_default_arg_and_its")
} # /R8::arg_default


# %% arg_shorthand ----
#' The shorthand of `arg()` for a type constructor
#'
#' @param constructor Character: The constructor's name.
#'
#' @return Function: The constructor's formals, then `default` and
#'   `description`.
#'
#' @keywords internal
#' @noRd
arg_shorthand <- function(constructor) {
  f <- get(constructor, envir = topenv(), mode = "function")
  as.function(
    c(
      formals(f),
      alist(default = , description = "", columns_of = NULL),
      as.call(list(
        quote(arg_default),
        quote(default),
        as.name(constructor)
      ))
    ),
    envir = environment(f)
  )
} # /R8::arg_shorthand


# %% arg ----
#' Declare a parameter's type and default
#'
#' Inside [params()], `arg(type, default)` gives a parameter of a generic or
#' trait method its type and, when `default` is given, its default, an R
#' expression evaluated at each call that omits the argument. Each type
#' constructor has a shorthand, with the constructor's arguments and then a
#' named `default`: `arg_double(min = 0, default = 1)` is
#' `arg(type_double(min = 0), 1)`.
#'
#' A parameter without a default is required. `arg_option(type)` has the
#' default `NULL`: the argument may be omitted and is then absent;
#' `arg(type_option(type))` is required and may be `NULL`. `arg(default = expr)`
#' gives a parameter without a type a default that is itself a type, such as
#' `arg(default = GBM)`.
#'
#' `description` is named after `default`: `arg_integer(min = 1L, default =
#' 10L, description = "The number of folds.")`. `arg(description = "...")`
#' alone describes a parameter without a type or a default.
#'
#' Each call of the generic checks and converts its typed arguments
#' ([generic()]).
#'
#' A type means the same in a parameter as in a field: `arg(Range)` admits a
#' value of exactly `Range`, `arg(type_subtype(Range))` also the structs that
#' extend it, `arg(type_dyn(Fit))` any implementor of the trait `Fit`, and
#' `arg(host_class("data.frame"))` an object of that class.
#'
#' @param type An `r8_field_type` or an R8 type: The parameter's type; for
#'   `arg_vec()`, `arg_option()`, `arg_btree_map()`, `arg_index_map()`,
#'   `arg_matrix()`, `arg_array()`, and `arg_sparse_matrix()`, the type of
#'   the elements or of a present value.
#' @param default Optional expression: The default.
#' @param description Character: What the parameter is, one string, which the
#'   declaration keeps: [r8to_json_schema()] writes it, and the roclet [r8rd()]
#'   writes it as the parameter's `@param`.
#' @param columns_of Optional Character: The earlier parameter, of a table type or
#'   of `type_dyn(Table)`, whose columns the parameter's strings name, for a
#'   parameter of a string or a vector of strings, as `columns` of [r8select()]:
#'   `arg_vec(type_character(), columns_of = "x")`. The schema writes it under
#'   `x-r8`.
#' @param min,max,exclusive_min,exclusive_max,values Optional Numeric: The
#'   bounds and admitted values, as [type_integer()] and [type_double()] take
#'   them; `values` of `arg_character()` as [type_character()] takes it.
#' @param infinite,nan Logical: As [type_double()] takes them.
#' @param pattern Optional Character: As [type_character()] takes it.
#' @param levels Character: As [type_factor()] takes it.
#' @param ordered Logical: As [type_factor()] and [type_factor_open()] take
#'   it.
#' @param zone Optional Character: As [type_posixct()] takes it.
#' @param nrow,ncol Optional Integer: As [type_matrix()] takes them.
#' @param of Optional R8 struct type: As [type_matrix()] and [type_table()]
#'   take it.
#' @param dim Optional Integer: As [type_array()] takes it.
#' @param columns Named list: As [type_table()] takes it.
#' @param open Logical: As [type_table()] takes it.
#' @param rules List: As [type_table()] takes it.
#' @param min_length,max_length Optional Integer: As [type_vec()] takes them.
#' @param unique Logical: As [type_vec()] takes it.
#' @param keys Optional `r8_field_type`: As [type_btree_map()] takes it.
#'
#' @return In [params()], a parameter's declaration. In a function that R
#'   calls without a declaration, such as `function(x = arg_double()) x`,
#'   the default, or R's error for a missing argument.
#'
#' @seealso [params()].
#'
#' @examples
#' params(x, verbosity = arg_integer(min = 0L, default = 1L))
#' params(x, n = arg_integer(default = length(x)), weights = arg_option(type_vec(type_double())))
#'
#' @export
arg <- function(type, default, description = "", columns_of = NULL) {
  arg_default(default, arg)
} # /R8::arg


#' @rdname arg
#' @export
arg_logical <- arg_shorthand("type_logical")

#' @rdname arg
#' @export
arg_integer <- arg_shorthand("type_integer")

#' @rdname arg
#' @export
arg_double <- arg_shorthand("type_double")

#' @rdname arg
#' @export
arg_character <- arg_shorthand("type_character")

#' @rdname arg
#' @export
arg_raw <- arg_shorthand("type_raw")

#' @rdname arg
#' @export
arg_date <- arg_shorthand("type_date")

#' @rdname arg
#' @export
arg_posixct <- arg_shorthand("type_posixct")

#' @rdname arg
#' @export
arg_posixct_open <- arg_shorthand("type_posixct_open")

#' @rdname arg
#' @export
arg_factor <- arg_shorthand("type_factor")

#' @rdname arg
#' @export
arg_factor_open <- arg_shorthand("type_factor_open")

#' @rdname arg
#' @export
arg_json <- arg_shorthand("type_json")

#' @rdname arg
#' @export
arg_matrix <- arg_shorthand("type_matrix")

#' @rdname arg
#' @export
arg_array <- arg_shorthand("type_array")

#' @rdname arg
#' @export
arg_sparse_matrix <- arg_shorthand("type_sparse_matrix")

#' @rdname arg
#' @export
arg_table <- arg_shorthand("type_table")

#' @rdname arg
#' @export
arg_vec <- arg_shorthand("type_vec")

#' @rdname arg
#' @export
arg_option <- function(
  type,
  default = NULL,
  description = "",
  columns_of = NULL
) {
  arg_default(default, type_option)
}

#' @rdname arg
#' @export
arg_btree_map <- arg_shorthand("type_btree_map")

#' @rdname arg
#' @export
arg_index_map <- arg_shorthand("type_index_map")


# %% arg_constructor ----
#' The type constructor of `arg()` or a shorthand
#'
#' Recognizes the function itself, under any name.
#'
#' @param f An object.
#'
#' @return Character: The constructor's name, `"arg"` for `arg()`; `NULL` for
#'   any other object.
#'
#' @keywords internal
#' @noRd
arg_constructor <- function(f) {
  # R8's namespace, the environment of every shorthand.
  if (
    !is.function(f) ||
      !identical(environment(f), environment(arg_constructor))
  ) {
    return(NULL)
  }
  b <- body(f)
  if (is.call(b) && identical(b[[1L]], quote(`{`)) && length(b) == 2L) {
    b <- b[[2L]]
  }
  if (is.call(b) && identical(b[[1L]], quote(arg_default))) {
    as.character(b[[3L]])
  }
} # /R8::arg_constructor


# The functions that make a field type, and `field()`.
TYPE_CONSTRUCTORS <- c(
  "type_logical",
  "type_integer",
  "type_double",
  "type_character",
  "type_raw",
  "type_date",
  "type_posixct",
  "type_posixct_open",
  "type_factor",
  "type_factor_open",
  "type_json",
  "type_matrix",
  "type_array",
  "type_sparse_matrix",
  "type_table",
  "type_vec",
  "type_option",
  "type_btree_map",
  "type_index_map",
  "type_dyn",
  "type_subtype",
  "host_class",
  "field"
)


# %% called_function ----
#' The function that a call names
#'
#' @param head The call's first element.
#' @param env Environment: Where the call is written.
#'
#' @return Function, or `NULL`.
#'
#' @keywords internal
#' @noRd
called_function <- function(head, env) {
  if (is.function(head)) {
    return(head)
  }
  if (is.name(head)) {
    return(get0(as.character(head), envir = env, mode = "function"))
  }
  if (
    is.call(head) &&
      (identical(head[[1L]], quote(`::`)) ||
        identical(head[[1L]], quote(`:::`)))
  ) {
    return(tryCatch(eval(head, env), error = function(e) NULL))
  }
  NULL
} # /R8::called_function


# %% calls_arg ----
#' Whether an expression calls `arg()` or a shorthand
#'
#' @param e An expression.
#' @param env Environment: Where it is written.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
calls_arg <- function(e, env) {
  if (!is.call(e)) {
    return(FALSE)
  }
  if (!is.null(arg_constructor(called_function(e[[1L]], env)))) {
    return(TRUE)
  }
  for (i in seq_along(e)[-1L]) {
    if (is.call(e[[i]]) && calls_arg(e[[i]], env)) {
      return(TRUE)
    }
  }
  FALSE
} # /R8::calls_arg


# %% params ----
#' Declare the parameters of a generic or trait method
#'
#' `params()` reads its call unevaluated. Each argument declares one
#' parameter, in order:
#'
#' - `x`, a bare name: a parameter without a type or a default.
#' - `n = arg_integer(min = 0L, default = 1L)`, a call of [arg()] or one of
#'   its shorthands: a typed parameter.
#' - `n = length(x)`, any other expression: a parameter without a type whose
#'   default is the expression.
#' - `"..."`, a string: the dots, through which methods add arguments of
#'   their own.
#'
#' A default is evaluated at each call that omits the argument, in the
#' generic's frame, where the other parameters are visible, and then in the
#' environment that calls `params()`; nothing but the types is evaluated when
#' `params()` runs. A constant default, such as `1L`, `"a"`, or `c(1, 2)`, of
#' a typed parameter is checked against its type at the declaration and
#' belongs to the declaration that other languages read; a call from another
#' language supplies an argument whose default is any other R expression.
#'
#' @param ... The parameters. The first is a name, the value that the generic
#'   or method dispatches on.
#'
#' @return An `r8_params`, for [generic()] and [trait_method()].
#'
#' @seealso [arg()], [generic()], [trait_method()].
#'
#' @examples
#' params(x)
#' params(x, y, n = arg_integer(min = 1L, default = 10L), "...")
#' params(x, n = arg_integer(default = length(x)))
#'
#' @export
params <- function(...) {
  read_params(as.list(sys.call())[-1L], parent.frame())
} # /R8::params


# %% read_params ----
#' The parameters that the arguments of `params()` declare
#'
#' @param exprs List: The unevaluated arguments.
#' @param env Environment: Where `params()` is called.
#' @param generic Logical: The parameters are a generic's, whose first is
#'   dispatched on; a function's may be none, and begin with `...`.
#'
#' @return An `r8_params`.
#'
#' @keywords internal
#' @noRd
read_params <- function(exprs, env, generic = TRUE) {
  read_in(exprs, env, generic = generic, formals = FALSE)
} # /R8::read_params


# %% read_in ----
#' The parameters that the reader in Rust reads, or its refusal raised
#'
#' @param x List or pairlist: The arguments of `params()` unevaluated, or a
#'   function's formals.
#' @param env Environment: Where the parameters are declared.
#' @param generic Logical: The parameters are a generic's.
#' @param formals Logical: `x` is a function's formals.
#'
#' @return An `r8_params`.
#'
#' @keywords internal
#' @noRd
read_in <- function(x, env, generic, formals) {
  if (is.null(.r8_reader[["loaded"]])) {
    return(bare_params(x, env, formals))
  }
  p <- r8_read_params(x, env, param_reader(), generic, formals)
  if (inherits(p, "r8_params")) {
    return(p)
  }
  if (inherits(p, "r8_param_refusal")) {
    do.call(r8_fail, unclass(p))
  }
  stop(p)
} # /R8::read_in


# %% bare_params ----
#' The parameters of R8's own declarations made before its shared object loads
#'
#' R8's files declare the standard traits when they are sourced, at install
#' and in `load_all()`, before `.onLoad`; their parameters are bare names and
#' the dots, which this reads without the reader in Rust.
#'
#' @param x List or pairlist: The arguments of `params()`, or formals.
#' @param env Environment: Where the parameters are declared.
#' @param formals Logical: `x` is a function's formals.
#'
#' @return An `r8_params`.
#'
#' @keywords internal
#' @noRd
bare_params <- function(x, env, formals) {
  nms <- if (formals) {
    names(x)
  } else {
    vapply(
      as.list(x),
      function(e) if (identical(e, "...")) "..." else as.character(e),
      ""
    )
  }
  if (!formals && !is.null(names(x)) && any(nzchar(names(x)))) {
    stop("R8's shared object is not loaded: a parameter with a default.")
  }
  n <- length(nms)
  structure(
    list(
      names = nms,
      formals = stats::setNames(rep(list(quote(expr = )), n), nms),
      types = vector("list", n),
      constants = vector("list", n),
      texts = character(n),
      descriptions = character(n),
      columns_of = character(n),
      env = env
    ),
    class = "r8_params"
  )
} # /R8::bare_params


# %% params_ir ----
#' The IR parameters of a generic or trait method
#'
#' Parameters without types and defaults are written in R, so the standard
#' traits are built when R8 is installed, before its shared object loads.
#'
#' @param p An `r8_params`.
#' @param dispatch Character: The dispatched parameters' names.
#' @param qname Character: The generic, function, or method, which a problem
#'   of its parameters names.
#'
#' @return List: The IR `params`.
#'
#' @keywords internal
#' @noRd
params_ir <- function(p, dispatch, qname) {
  descriptions <- p[["descriptions"]] %||% character(length(p[["names"]]))
  columns_of <- p[["columns_of"]] %||% character(length(p[["names"]]))
  if (
    !any(nzchar(p[["texts"]])) &&
      !any(nzchar(descriptions)) &&
      !any(nzchar(columns_of)) &&
      all(vapply(p[["types"]], is.null, NA))
  ) {
    return(dispatch_params(p[["names"]], dispatch))
  }
  declared(
    r8_params_ir(
      p[["names"]],
      p[["types"]],
      p[["constants"]],
      p[["texts"]],
      descriptions,
      columns_of,
      dispatch
    ),
    qname
  )
} # /R8::params_ir


# %% stored_defaults ----
#' Parameters with their constant defaults in stored form
#'
#' A constant default of a typed parameter, which `params_ir()` has checked,
#' becomes the formal's default in its stored form, such as `1L` for `1` and
#' `type_integer()`, which a call then passes without a conversion.
#'
#' @param p An `r8_params`.
#'
#' @return An `r8_params`.
#'
#' @keywords internal
#' @noRd
stored_defaults <- function(p) {
  for (i in seq_along(p[["names"]])) {
    if (!is.null(p[["types"]][[i]]) && !is.null(p[["constants"]][[i]])) {
      value <- p[["constants"]][[i]][[1L]]
      if (!is.null(value)) {
        p[["formals"]][i] <- list(r8_stored_form(value, p[["types"]][[i]]))
      }
    }
  }
  p
} # /R8::stored_defaults


# %% return_type_ir ----
#' The IR of a return type
#'
#' @param x A field type, an R8 type object, or `"Self"`; `NULL` for none.
#' @param self Logical: `"Self"` is admitted.
#'
#' @return The IR, or `NULL`.
#'
#' @keywords internal
#' @noRd
return_type_ir <- function(x, self) {
  if (is.null(x) || (self && identical(x, "Self"))) {
    return(x)
  }
  if (inherits(x, "r8_type")) {
    ensure_registered(x)
    return(list(kind = "named", name = attr(x, "r8_name")))
  }
  if (inherits(x, S7_KINDS)) {
    x <- s7_host_class(x)
  }
  if (inherits(x, "r8_field_type")) {
    return(unclass(x))
  }
  r8_fail("return_type_kind", self = self)
} # /R8::return_type_ir


# %% as_params ----
#' The parameters given to `generic()` or `trait_method()`
#'
#' @param x The argument.
#' @param fn Character: The function, by its name in R, for messages.
#'
#' @return `x`, an `r8_params`.
#'
#' @keywords internal
#' @noRd
as_params <- function(x, fn) {
  if (inherits(x, "r8_params")) {
    return(x)
  }
  names <- if (is.character(x)) {
    x
  } else if (is.function(x)) {
    names(formals(x))
  }
  r8_fail(
    "params_form",
    fn = fn,
    names = names
  )
} # /R8::as_params
