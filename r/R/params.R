# params.R
# ::R8::
# 2026- EDG rtemis.org

# The parameters of a generic or trait method. `params()` reads its call
# unevaluated, so the default of an untyped parameter stays an R expression,
# evaluated at each call that omits the argument; `arg()` declares a
# parameter's type and default.
# spec: R8/class-system#parameters

#' @include types.R
NULL


# %% arg_default ----
#' The value of an argument that a call omits
#'
#' The body of `arg()`, for a function that R calls without a declaration,
#' such as `function(x = arg(type_double())) x`: the default, or R's own error
#' for a missing argument without one.
#'
#' @param default The default, evaluated in the calling function's frame.
#'
#' @return `default`.
#'
#' @keywords internal
#' @noRd
arg_default <- function(default) {
  if (!missing(default)) {
    return(default)
  }
  # The frames of `arg()` and of the function whose parameter it declares.
  # sys.parent(n) counts contexts, which a forced promise adds to;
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
  r8_fail("arg_outside_params")
} # /R8::arg_default


# %% arg ----
#' Declare a parameter's type and default
#'
#' Inside [params()], `arg(type, default)` gives a parameter of a generic or
#' trait method its type and, when `default` is given, its default. In the
#' formals of a typed function ([new_function()]), it declares the parameter
#' the same way. `type` is a field type, written with the type constructors,
#' such as `arg(type_double(min = 0), 1)`.
#'
#' @section Defaults:
#' A typed parameter without a default is required. Its default is one of
#' three kinds:
#'
#' - A value of its type, a constant such as `500L`, `"gini"`, or `c(1, 2)`,
#'   which the formals show in its stored form: `n_trees =
#'   arg(type_integer(min = 1L), 500)` gives `n_trees = 500L`.
#' - `NULL`, with a `description` that states its rule, for a default that the
#'   function decides: `mtry = arg(type_integer(min = 1L), NULL, description =
#'   "...")` shows `mtry = NULL`. The body receives `NULL` where a call omits
#'   the argument or gives `NULL`, and decides the value, as in `if
#'   (is.null(mtry)) mtry <- ...`; a value given is checked against the type,
#'   so `mtry = NA_integer_` is refused.
#' - At an option of a scalar type, its missing value `NA`, or a value of the
#'   type: `min_gain = arg(type_double(na = TRUE), NA)` shows `min_gain =
#'   NA_real_`, and the body tests it with `is.na()`. At an option of another
#'   type, such as `optional(type_vec(type_double()))`, the one default is
#'   `NULL`, the option's value null.
#'
#' `NULL` given at a call means the argument not given wherever `NULL` is no
#' value of the parameter's type: it takes a value as the default, so
#' `f(n_trees = NULL)` gives `500L` and `f(min_gain = NULL)` gives `NA_real_`;
#' the body receives it where the function decides the default; and it is a
#' missing required argument, `missing_argument`, where the parameter has no
#' default. A parameter of [optional()] takes `NULL` as a value, and as its
#' default where it states none: `arg(optional(T))` and
#' `arg(optional(T), NULL)` are one declaration.
#'
#' At an atomic type with `na = TRUE` whose default is a value, such as `gain =
#' arg(type_double(na = TRUE), 0.5)`, R's `NULL` and Python's `None`
#' differ. In R, an omitted argument and `NULL` give `0.5`, and `NA` gives the
#' missing value; in Python, an omitted argument gives `0.5`, and `None` gives
#' the missing value. Each host's null is the argument not given where the
#' parameter's type admits no null value of that host, and the value null
#' where it does.
#'
#' A typed parameter takes no default that R alone evaluates: `n =
#' arg(type_integer(), length(x))` is refused, with the form `n =
#' arg(type_integer(), NULL, description = "...")` and the line `if
#' (is.null(n)) n <- length(x)` in the body. A parameter without a type keeps a
#' default written in R, such as `n = length(x)` in [params()], evaluated at
#' each call that omits the argument. `arg(default = expr)` gives a parameter
#' without a type a default that is itself a type, such as `arg(default =
#' GBM)`.
#'
#' @details
#' `description` and `columns_of` follow the type and the default, by name:
#' `arg(type_integer(min = 1L), 10L, description = "The number of folds.")`.
#' `arg(description = "...")` alone describes a parameter without a type or a
#' default.
#'
#' Each call of the generic checks and converts its typed arguments
#' ([generic()]).
#'
#' A type means the same in a parameter as in a field: `arg(Range)` admits a
#' value of exactly `Range`, `arg(type_subtype(Range))` also the structs that
#' extend it, `arg(type_dyn(Fit))` any implementor of the trait `Fit`, and
#' `arg(host_class("data.frame"))` an object of that class.
#'
#' @param type An `r8_field_type` or an R8 type: The parameter's type.
#' @param default Optional: The default: a value of the type, `NA` at an
#'   option of a scalar type, or `NULL` (see Defaults).
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param description Character: What the parameter is, one string, which the
#'   declaration keeps: [r8to_json_schema()] writes it, and the roclet [r8rd()]
#'   writes it as the parameter's `@param`. A default that the function
#'   decides requires it, to state the rule.
#' @param columns_of Optional Character: The name of an earlier parameter, of a
#'   table type or of `type_dyn(Table)`, whose column names this parameter
#'   takes. The parameter is of a string, with `na = TRUE` or without it, a
#'   vector of strings, or an option of the vector, as in
#'   `arg(type_vec(type_character()), columns_of = "x")`, or is a parameter
#'   without a type that takes strings among other forms, as `columns` of
#'   [r8select()] and of [r8unpivot()] is: `arg(columns_of = "x")`. At a call, a
#'   column name written without quotes, where no variable has that name, is
#'   refused with the names as strings: `r8select(x, age)` suggests `c("age")`.
#'   Column positions, such as `1:2`, are refused, and for up to eight positions
#'   within the table the suggestion gives the names at those positions.
#'   [r8to_json_schema()] writes it as `x-r8.columns_of`.
#'
#' @return In [params()], a parameter's declaration. In a function that R
#'   calls without a declaration, such as `function(x = arg(type_double())) x`,
#'   the default, or R's error for a missing argument.
#'
#' @seealso [params()].
#'
#' @examples
#' params(x, verbosity = arg(type_integer(min = 0L, whole_doubles = TRUE), 1L))
#' params(
#'   x,
#'   n_trees = arg(type_integer(min = 1L), 500L),
#'   mtry = arg(
#'     type_integer(min = 1L),
#'     NULL,
#'     description = "The square root of the number of columns, rounded down."
#'   ),
#'   min_gain = arg(type_double(na = TRUE), NA),
#'   gain = arg(type_double(na = TRUE), 0.5),
#'   weights = arg(optional(type_vec(type_double())))
#' )
#'
#' @export
arg <- function(type, default, ..., description = "", columns_of = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  arg_default(default)
} # /R8::arg


# %% is_arg ----
#' Whether an object is `arg()`
#'
#' Recognizes the function itself, under any name.
#'
#' @param f An object.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
is_arg <- function(f) {
  identical(f, arg)
} # /R8::is_arg


# The functions that make a field type, and `field()`: every exported
# `type_*()` function, which `test-125-params.R` checks, `optional()`, and
# `host_class()`.
TYPE_CONSTRUCTORS <- c(
  "type_logical",
  "type_integer",
  "type_position",
  "type_double",
  "type_character",
  "type_raw",
  "type_date",
  "type_posixct",
  "type_posixct_open",
  "type_civil_datetime",
  "type_factor",
  "type_factor_open",
  "type_semi_structured",
  "type_matrix",
  "type_array",
  "type_sparse_matrix",
  "type_table",
  "type_vec",
  "optional",
  "type_btree_map",
  "type_index_map",
  "type_dyn",
  "type_subtype",
  "type_r_logical",
  "type_r_integer",
  "type_r_double",
  "type_r_character",
  "type_r_date",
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
#' Whether an expression calls `arg()`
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
  if (is_arg(called_function(e[[1L]], env))) {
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
#' - `n = arg(type_integer(min = 0L), 1L)`, a call of [arg()]: a typed
#'   parameter.
#' - `n = length(x)`, any other expression: a parameter without a type whose
#'   default is the expression.
#' - `"..."`, a string: the dots, through which methods add arguments of
#'   their own. Before another parameter, it also marks the parameters after
#'   it, which take their arguments by their full names alone.
#' - `"*"`, a string: the end of the positional parameters. The parameters
#'   after it take their arguments by their full names alone, and the generic
#'   refuses any other argument, before it evaluates one, naming the parameter
#'   to use. The generic's formals hold `...` in its place, and its methods
#'   take the generic's parameters alone. A host other than R writes the
#'   boundary in its own syntax, such as Python's `*`.
#'
#' `"*"` and `"..."` are not both given; a parameter follows `"*"`.
#'
#' The default of a parameter without a type is evaluated at each call that
#' omits the argument, in the generic's frame, where the other parameters are
#' visible, and then in the environment that calls `params()`; nothing but the
#' types is evaluated when `params()` runs, and a call from another language
#' supplies the argument. A typed parameter's default is a constant, such as
#' `1L`, `"a"`, or `c(1, 2)`, checked against its type at the declaration,
#' `NA` at an option of a scalar type, or `NULL`, and belongs to the
#' declaration that other languages read ([arg()], Defaults).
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
#' params(x, y, n = arg(type_integer(min = 1L), 10L), "...")
#' params(x, n = length(x))
#' params(x, "*", verbosity = arg(type_integer(min = 0L, whole_doubles = TRUE), 1L))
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
  closed <- any(nms == "*")
  nms[nms == "*"] <- "..."
  n <- length(nms)
  dots <- match("...", nms)
  structure(
    list(
      names = nms,
      formals = stats::setNames(rep(list(quote(expr = )), n), nms),
      types = vector("list", n),
      constants = vector("list", n),
      texts = character(n),
      descriptions = character(n),
      columns_of = character(n),
      positional = if (!is.na(dots) && dots < n) dots - 1L,
      closed = closed,
      env = env
    ),
    class = "r8_params"
  )
} # /R8::bare_params


# %% params_ir ----
#' The IR parameters of a generic or trait method
#'
#' Parameters without types and defaults are written in R, so the standard
#' traits are built when R8 is installed, before its shared object loads. The
#' IR holds `...` last, where it takes entries, and leaves it out where it
#' marks the boundary alone (`"*"`); the declaration's `positional`, the
#' member `positional` of `p`, counts the parameters before it.
#'
#' @param p An `r8_params`.
#' @param dispatch Character: The dispatched parameters' names.
#' @param qname Character: The generic, function, or method, which a problem
#'   of its parameters names.
#' @param at Character: The path of the parameters in the declaration's IR,
#'   such as `"/params"` for a function and `"/methods/0/params"` for a
#'   generic, at which a problem of a parameter is reported.
#'
#' @return List: The IR `params`.
#'
#' @keywords internal
#' @noRd
params_ir <- function(p, dispatch, qname, at) {
  p <- ir_order(p)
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
  type_result(
    r8_params_ir(
      p[["names"]],
      p[["types"]],
      p[["constants"]],
      p[["texts"]],
      descriptions,
      columns_of,
      dispatch,
      at,
      qname
    )
  )
} # /R8::params_ir


# %% ir_order ----
#' Parameters in the order of the IR
#'
#' `...` moves last where it takes entries, and is left out where it marks the
#' boundary of the positional parameters alone.
#'
#' @param p An `r8_params`, in the order of R's formals.
#'
#' @return An `r8_params`, in the order of the IR.
#'
#' @keywords internal
#' @noRd
ir_order <- function(p) {
  k <- p[["positional"]]
  if (is.null(k)) {
    return(p)
  }
  n <- length(p[["names"]])
  keep <- c(seq_len(n)[-(k + 1L)], if (!isTRUE(p[["closed"]])) k + 1L)
  for (m in c(
    "names",
    "formals",
    "types",
    "constants",
    "texts",
    "descriptions",
    "columns_of"
  )) {
    if (!is.null(p[[m]])) {
      p[[m]] <- p[[m]][keep]
    }
  }
  p
} # /R8::ir_order


# %% with_stored_defaults ----
#' Parameters with their constant defaults in stored form
#'
#' A constant default of a typed parameter, which `params_ir()` has checked,
#' becomes the formal's default in its stored form, such as `1L` for `1` and
#' `type_integer()`, which a call then passes without a conversion, and the
#' missing value of an option of a scalar type as R writes it, such as
#' `NA_real_` or `as.Date(NA)` for `NA`. A default of `NULL` stays `NULL`.
#'
#' @param p An `r8_params`.
#'
#' @return An `r8_params`.
#'
#' @keywords internal
#' @noRd
with_stored_defaults <- function(p) {
  for (i in seq_along(p[["names"]])) {
    if (!is.null(p[["types"]][[i]]) && !is.null(p[["constants"]][[i]])) {
      value <- p[["constants"]][[i]][[1L]]
      if (!is.null(value)) {
        p[["formals"]][i] <- list(r8_default_formal(value, p[["types"]][[i]]))
      }
    }
  }
  p
} # /R8::with_stored_defaults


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
  r8_fail("return_type_invalid", self = self)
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
    "params_invalid",
    fn = fn,
    names = names
  )
} # /R8::as_params
