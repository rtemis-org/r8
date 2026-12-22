# generic.R
# ::R8::
# 2026- EDG rtemis.org

# The R-familiar layer: `generic()` declares a generic, the trait of one
# method named as the generic, and `implement<-` declares its method for one
# type, an impl of that trait. spec: R8/class-system#r-familiar-layer

# The functions of the internal S3 generics of base R: the primitive and
# internal generics, the members of the group generics, and the subset
# operators.
internal_s3_generics <- function() {
  c(
    .S3PrimitiveGenerics,
    .internalGenerics,
    ls(.GenericArgsEnv, all.names = TRUE),
    "[",
    "[[",
    "$",
    "[<-",
    "[[<-",
    "$<-",
    "@",
    "@<-"
  )
} # /R8::internal_s3_generics


# %% s3_generic_info ----
#' The name and package of an S3 generic
#'
#' A closure is an S3 generic when its body calls `UseMethod()`; a primitive
#' or a closure of base R is one when it is an internal generic. The test is
#' by identity: a function bound under another name keeps the name of the
#' generic it is.
#'
#' @param f Function.
#'
#' @return A list with `name` and `package`, or `NULL`.
#'
#' @keywords internal
#' @noRd
s3_generic_info <- function(f) {
  if (!is.function(f)) {
    return(NULL)
  }
  if (is.primitive(f)) {
    name <- sub("^\\.Primitive\\(\"(.*)\"\\)$", "\\1", deparse(f)[[1L]])
    if (name %in% internal_s3_generics()) {
      return(list(name = name, package = "base"))
    }
    return(NULL)
  }
  std <- utils::isS3stdGeneric(f)
  if (isTRUE(std)) {
    env <- environment(f)
    package <- if (isNamespace(env)) getNamespaceName(env) else ""
    return(list(name = names(std), package = unname(package)))
  }
  for (name in .internalGenerics) {
    if (identical(f, get0(name, envir = baseenv(), inherits = FALSE))) {
      return(list(name = name, package = "base"))
    }
  }
  dispatching_info(f)
} # /R8::s3_generic_info


# %% dispatching_info ----
#' The S3 generic of a package's function that does more than dispatch
#'
#' A function of a package whose body holds calls of `UseMethod()`, all for one
#' generic of the package and all for the function's first argument, as
#' `as.data.frame()`, `sort()`, and `dplyr::filter()`, which return early or check
#' an argument first.
#'
#' @param f Function.
#'
#' @return List with `name` and `package`, or `NULL`.
#'
#' @keywords internal
#' @noRd
dispatching_info <- function(f) {
  ns <- environment(f)
  if (is.null(ns) || !isNamespace(ns)) {
    return(NULL)
  }
  first <- names(formals(f))[1L]
  calls <- use_method_calls(body(f))
  generics <- vapply(
    calls,
    function(call) {
      of <- call[["generic"]]
      object <- call[["object"]]
      on_first <- is.null(object) || identical(object, as.name(first))
      if (is.character(of) && length(of) == 1L && on_first) of else ""
    },
    ""
  )
  name <- unique(generics)
  if (length(name) != 1L || !nzchar(name) || !is.function(get0(name, ns))) {
    return(NULL)
  }
  list(name = name, package = unname(getNamespaceName(ns)))
} # /R8::dispatching_info


# %% use_method_calls ----
#' The calls of `UseMethod()` in an expression, outside the functions it defines
#'
#' @param e Language object.
#'
#' @return List of lists, each with the arguments `generic` and `object` of a call,
#'   unevaluated, where `object` is absent for a call without it.
#'
#' @keywords internal
#' @noRd
use_method_calls <- function(e) {
  if (!is.call(e) || identical(e[[1L]], as.name("function"))) {
    return(list())
  }
  if (identical(e[[1L]], as.name("UseMethod"))) {
    call <- as.list(match.call(function(generic, object) NULL, e))
    return(list(call[c("generic", "object")]))
  }
  out <- list()
  for (i in seq_along(e)) {
    # An empty argument, as in x[i, ], is a symbol that no variable holds.
    if (is.call(e[[i]])) {
      out <- c(out, use_method_calls(e[[i]]))
    }
  }
  out
} # /R8::use_method_calls


# %% is_s4_generic ----
#' An S4 generic
#'
#' @param f Function.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
is_s4_generic <- function(f) {
  methods::is(f, "genericFunction")
} # /R8::is_s4_generic


# %% s4_reaches_s3 ----
#' Whether an S4 generic's dispatch reaches S3 methods
#'
#' An S4 generic that `setGeneric()` made from an S3 generic has that generic as
#' its default method, which dispatches S3 methods; `methods::show` has a
#' default that dispatches none.
#'
#' @param f Function: An S4 generic.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
s4_reaches_s3 <- function(f) {
  !is.null(s3_generic_info(f@default))
} # /R8::s4_reaches_s3


# %% generic_formals ----
#' The formal argument names of a function, primitives included
#'
#' @param f Function.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
generic_formals <- function(f) {
  if (is.primitive(f)) {
    a <- args(f)
    if (is.null(a)) character() else names(formals(a))
  } else {
    names(formals(f))
  }
} # /R8::generic_formals


# %% formals_fit ----
#' Whether a method's formals fit its generic's
#'
#' A method of a generic without `...` has exactly the generic's formals, in
#' order, since the generic passes no other argument. A method of a generic
#' with `...` has the generic's formals in order, `...` included, and may add
#' named arguments after them.
#'
#' @param own Character: The method's formal argument names.
#' @param gen_args Character: The generic's formal argument names
#'   (`generic_formals()`).
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
formals_fit <- function(own, gen_args) {
  if ("..." %in% gen_args) {
    identical(own[seq_along(gen_args)], gen_args)
  } else {
    identical(own, gen_args)
  }
} # /R8::formals_fit


# %% check_method_formals ----
#' Abort unless a method's formals fit its generic's
#'
#' The formals fit as `formals_fit()` states.
#'
#' @param fn Function: The method.
#' @param gen_args Character: The generic's formal argument names.
#' @param label Character: The generic's name, for the message.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
check_method_formals <- function(fn, gen_args, label) {
  if (!is.function(fn)) {
    r8_fail(
      "method_not_function",
      label = label
    )
  }
  fmls <- formals(fn)
  own <- names(fmls) %||% character()
  for (a in own) {
    if (is.call(fmls[[a]]) && calls_arg(fmls[[a]], environment(fn))) {
      r8_fail(
        "method_param_typed",
        label = label,
        a = a
      )
    }
  }
  if (!formals_fit(own, gen_args)) {
    r8_fail(
      "method_formals",
      label = label,
      dots = "..." %in% gen_args,
      formals = gen_args
    )
  }
  invisible(NULL)
} # /R8::check_method_formals


# %% generic ----
#' Declare a generic
#'
#' A generic is a function that dispatches on the R8 type of its first
#' argument to the method that `implement()` declares for that type. A
#' package assigns it to the generic's name, documents it with roxygen2, and
#' exports it. The generic is a trait with one method named as the generic,
#' `ns::describe`, which Rust and the C interface implement as any trait.
#'
#' A call checks its typed arguments before it dispatches: it forces them, in
#' the order of the parameters, converts them as a constructor does, such as
#' a whole double for an integer, and raises `r8_argument_error` with every
#' problem of every argument. A result that does not satisfy the return type
#' raises `r8_result_error`. An argument without a type stays lazy. The checks
#' belong to the generic's call: [r8method()] and [r8next_impl()] call a
#' method without them.
#'
#' A replacement generic, `generic("labels<-", params(x, value))`, is called
#' as `labels(x) <- value`, which rebinds `x` to the method's result; the
#' original value is unchanged. Its last argument is `value`, and each
#' method returns a value of the type of `x`: for a child type, the child,
#' such as `x` after `x$label <- value`; any other result raises
#' `r8_result_error`. Its trait is `ns::with_labels`, the method's name in the
#' bindings other than R.
#'
#' @param name Character: The generic's name, an R8 name such as
#'   `"describe"`: a letter, then letters, digits, or underscores; or such a
#'   name followed by `<-` for a replacement generic, such as `"labels<-"`.
#'   It is the name the generic is assigned to.
#' @param params The generic's parameters, from [params()]. The first is the
#'   value dispatched on. A generic with `"..."` lets each method add named
#'   arguments after the generic's; a generic without it calls its methods
#'   with exactly its arguments, and a call with another argument is an
#'   error. Removing `"..."` from a generic breaks the methods that add
#'   arguments.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param description Character: What the generic does.
#' @param dispatch Optional Character: The arguments the generic dispatches
#'   on, by name, at most three and none of them `...`; the first argument
#'   by default. A method names a type for any of them, by position or by
#'   name, and a position it does not name matches any value: with
#'   `dispatch = c("x", "y")`, `implement(f, A, B)` specializes both,
#'   `implement(f, A)` the first, and `implement(f, y = B)` the second. The
#'   generic forces exactly these arguments to choose a method. The most
#'   specific method in every position applies; two methods each more
#'   specific in one position make a call on both ambiguous, an
#'   `r8_dispatch_error` that names the method to declare, and
#'   [r8ambiguities()] lists such pairs.
#' @param return_type Optional: The type of the value that every method
#'   returns, an `r8_field_type`, an R8 type, or `"Self"`, the type of the
#'   first dispatched argument. A method may declare a type that fits it
#'   ([implement<-]). A replacement generic returns a value of its argument's
#'   type and declares none.
#' @param rules List of [rule()]: The rules over the typed parameters, which
#'   every call satisfies once each argument satisfies its type, before the method
#'   is chosen. A rule that reads only parameters with constant defaults is
#'   checked against those defaults at the declaration (`default_violates_rule`).
#'
#' @return `generic()`: The generic, a function of class `r8_generic`. `print()`: `x`, invisibly.
#'
#' @seealso [params()] declares the parameters; [implement<-] declares a
#'   method; [r8method()] returns one.
#'
#' @examples
#' op <- options(r8.namespace = "models")
#' GBM <- new_struct("GBM", fields = list(n_trees = type_integer(min = 1L)))
#' describe <- generic(
#'   "describe",
#'   params(x, digits = arg(type_integer(min = 0L), 3L)),
#'   return_type = type_character()
#' )
#' implement(describe, GBM) <- function(x, digits) {
#'   paste("Gradient boosting,", format(x$n_trees, digits = digits), "trees")
#' }
#' describe(GBM(n_trees = 100L))
#'
#' `n_trees<-` <- generic("n_trees<-", params(x, value))
#' implement(`n_trees<-`, GBM) <- function(x, value) {
#'   x$n_trees <- value
#'   x
#' }
#' m <- GBM(n_trees = 100L)
#' n_trees(m) <- 200L
#' m$n_trees
#' options(op)
#'
#' @export
generic <- function(
  name,
  params,
  ...,
  description = "",
  dispatch = NULL,
  return_type = NULL,
  rules = list()
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  replacement <- is.character(name) &&
    length(name) == 1L &&
    !is.na(name) &&
    endsWith(name, "<-")
  base <- if (replacement) substr(name, 1L, nchar(name) - 2L) else name
  if (!is_name(base)) {
    r8_fail(
      "generic_name_invalid",
      base = base
    )
  }
  p <- as_params(params, "generic")
  args <- p[["names"]]
  if (
    replacement &&
      (length(args) < 2L || !identical(args[[length(args)]], "value"))
  ) {
    r8_fail(
      "replacement_generic_params",
      name = name
    )
  }
  if (name %in% names(RESERVED_METHODS)[!nzchar(RESERVED_METHODS)]) {
    r8_fail(
      "generic_name_reserved",
      name = name
    )
  }
  env <- parent.frame()
  # R8 binds its own generics in R under the prefix `r8`, as `r8drop` for
  # `R8::drop`, so their names shadow no function of another package.
  own <- identical(environmentName(topenv(env)), "R8")
  existing <- if (!own) existing_generic(name, env)
  if (!is.null(existing)) {
    if (!is.null(s3_generic_info(existing[["fn"]]))) {
      r8_fail(
        "generic_exists",
        name = name,
        package = existing[["package"]],
        formals = generic_formals(existing[["fn"]])
      )
    }
    r8_fail(
      "generic_name_taken",
      name = name,
      package = existing[["package"]]
    )
  }
  namespace <- declaring_namespace(env)
  claim_namespace(namespace, declaring_package(env))
  dispatch <- check_dispatch(dispatch, args, name, replacement = replacement)
  # The trait of a replacement generic `f<-` is named `with_f`, the
  # method's identifier in the other bindings.
  trait_name <- if (replacement) paste0("with_", base) else name
  qname <- paste0(namespace, "::", trait_name)
  check_generic_trait(qname, name)
  method <- list(
    name = name,
    description = description,
    params = params_ir(p, dispatch, qname, "/methods/0/params")
  )
  method[["positional"]] <- p[["positional"]]
  method[["return_type"]] <- return_type_ir(return_type, self = TRUE)
  method[["rules"]] <- as_rules(rules)
  g <- make_generic(
    qname,
    name,
    with_stored_defaults(p),
    dispatch,
    method[["return_type"]],
    rules = length(method[["rules"]]) > 0L
  )
  ir <- list(
    name = trait_name,
    description = description,
    methods = list(method),
    generic = TRUE
  )
  trait <- with_record(
    structure(
      list(
        name = qname,
        ir = ir,
        generics = stats::setNames(list(g), name),
        defaults = list()
      ),
      class = "r8_trait"
    ),
    namespace
  )
  record_declaration(
    env,
    list(kind = "trait", trait = trait, namespace = namespace)
  )
  g
} # /R8::generic


# %% generic_call ----
#' What R observes of a call of `generic()`
#'
#' The core refuses the name and the namespace before this evaluates another
#' argument, as `trait_call()` states.
#'
#' @param name,params,description,dispatch,return_type,rules The arguments of
#'   [generic()], as given.
#' @param env Environment: Where the generic is declared.
#'
#' @return List, as the core's builder of generics reads it: `name`;
#'   `namespace` (`observed_namespace()`); `method`, the other arguments
#'   (`method_call()`); `existing`, the function of another package that has the
#'   name (`observed_existing()`); and `masked` (`masked_base_name()`). R8 binds
#'   its own generics under the prefix `r8`, so that none of its names shadows a
#'   function.
#'
#' @keywords internal
#' @noRd
generic_call <- function(
  name,
  params,
  description,
  dispatch,
  return_type,
  rules,
  env
) {
  namespace <- observed_namespace(env)
  unwrap(r8_check_declared("generic", name, namespace))
  own <- identical(environmentName(topenv(env)), "R8")
  list(
    name = name,
    namespace = namespace,
    method = method_call(
      params,
      description,
      NULL,
      FALSE,
      dispatch,
      return_type,
      rules
    ),
    existing = if (!own) observed_existing(name, env),
    masked = if (inherits(params, "r8_params")) {
      masked_base_name(params[["env"]])
    }
  )
} # /R8::generic_call


# %% implement_call ----
#' What R observes of a call of `implement()`
#'
#' The core refuses the namespace before this evaluates an argument, as
#' `trait_call()` states.
#'
#' @param given List: The generic and the types, as given.
#' @param return_type The return type, as given.
#' @param value The method, as given.
#' @param env Environment: Where the method is declared.
#'
#' @return List, as the core reads it (`r8_implement()`): `converter`, whether
#'   the generic is one of `r8converter()`; `generic` (`observed_generic()`);
#'   for each type `names`, `""` for one by position, `kinds`, which is
#'   `"null"`, `"type"` for an R8 type, `"class"` for a field type or a class of
#'   another system, or `"other"`, and `types`, the name of an R8 type;
#'   `returns`, whether a return type is given; `impl`, the method
#'   (`observed_impl()`); and `namespace` (`observed_namespace()`).
#'
#' @keywords internal
#' @noRd
implement_call <- function(given, return_type, value, env) {
  namespace <- observed_namespace(env)
  unwrap(r8_check_declared("method", NULL, namespace))
  generic <- if (length(given) > 0L) given[[1L]]
  types <- given[-1L]
  is_type <- vapply(types, inherits, NA, "r8_type")
  kind <- function(x) {
    if (is.null(x)) {
      "null"
    } else if (inherits(x, "r8_type")) {
      "type"
    } else if (is_position(x)) {
      "class"
    } else {
      "other"
    }
  }
  type_names <- character(length(types))
  type_names[is_type] <- vapply(types[is_type], attr, "", "r8_name")
  converter <- inherits(generic, "r8_converter")
  list(
    converter = converter,
    generic = if (!converter) observed_generic(generic),
    names = names(types) %||% character(length(types)),
    kinds = vapply(types, kind, ""),
    types = type_names,
    returns = !is.null(return_type),
    impl = observed_impl(value),
    namespace = namespace
  )
} # /R8::implement_call


# %% check_generic_trait ----
#' Refuse a generic whose trait name another generic's trait holds
#'
#' The trait of the generic `f` is `ns::f` and that of `f<-` is
#' `ns::with_f`, so the generics `with_f` and `f<-` would share one trait.
#'
#' @param qname Character: The qualified name of the generic's trait.
#' @param method Character: The generic's name.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
check_generic_trait <- function(qname, method) {
  t <- registered_trait(qname)
  if (is.null(t)) {
    return(invisible(NULL))
  }
  ir <- trait_ir(t)
  if (!isTRUE(ir[["generic"]])) {
    return(invisible(NULL))
  }
  other <- ir[["methods"]][[1L]][["name"]]
  if (!identical(other, method)) {
    r8_fail(
      "generic_trait_taken",
      method = method,
      other = other,
      qname = qname
    )
  }
  invisible(NULL)
} # /R8::check_generic_trait


# %% classify_generic ----
#' What `implement()` declares for a generic
#'
#' Classifies a generic by identity with known functions: a generic of R8
#' (from `generic()` or a trait); a generic that a standard trait maps; an S3
#' generic of another package; or a function `implement()` refuses.
#'
#' @param g Function: The generic.
#' @param type_name Optional Character: The name of the method's type,
#'   qualified for a type of R8, for messages; `NULL` where the call names no
#'   single type.
#'
#' @return A list: `kind` `"trait"` with `trait` and `method`, or `kind`
#'   `"s3"` with `name`, `package` (`""` for a generic outside a package),
#'   and `fn`, the generic.
#'
#' @keywords internal
#' @noRd
classify_generic <- function(g, type_name = NULL) {
  if (!is.function(g)) {
    r8_fail(
      "implement_generic_invalid",
      type_name = type_name
    )
  }
  if (inherits(g, "r8_generic")) {
    trait <- .r8_traits[[attr(g, "r8_trait")]]
    if (is.null(trait)) {
      r8_fail(
        "generic_trait_unregistered",
        trait_name = attr(g, "r8_trait")
      )
    }
    return(list(kind = "trait", trait = trait, method = attr(g, "r8_method")))
  }
  standard <- list(
    list(fn = base::format, trait = "R8::Display", method = "format"),
    list(fn = format_line, trait = "R8::Display", method = "format_line"),
    list(fn = utils::str, trait = "R8::Debug", method = "str"),
    list(fn = base::dim, trait = "R8::Shape", method = "dim"),
    list(fn = base::print, trait = "R8::Print", method = "print")
  )
  for (s in standard) {
    if (identical(g, s[["fn"]])) {
      return(list(
        kind = "trait",
        trait = .r8_traits[[s[["trait"]]]],
        method = s[["method"]]
      ))
    }
  }
  refused <- list(
    list(
      fns = list(base::`$`, base::`[[`, base::`@`, base::as.list),
      refused = "read"
    ),
    list(
      fns = list(
        base::`$<-`,
        base::`[[<-`,
        base::`[<-`,
        base::`names<-`,
        base::`length<-`,
        base::`dim<-`,
        base::`levels<-`
      ),
      refused = "write"
    ),
    list(fns = list(base::`==`, base::`!=`), refused = "equality"),
    list(
      fns = list(base::`<`, base::`<=`, base::`>`, base::`>=`),
      refused = "order"
    ),
    list(
      fns = c(
        lapply(
          c("+", "-", "*", "/", "^", "%%", "%/%", "&", "|", "!", "%*%"),
          get,
          envir = baseenv()
        ),
        list(methods::Ops, methods::Arith, methods::Compare, methods::Logic)
      ),
      refused = "operator"
    )
  )
  for (r in refused) {
    if (any(vapply(r[["fns"]], identical, logical(1), g))) {
      r8_fail(
        "implement_generic_refused",
        refused = r[["refused"]],
        type_name = type_name
      )
    }
  }
  if (is_s4_generic(g)) {
    r8_fail(
      "implement_generic_s4",
      fact = g@generic
    )
  }
  info <- s3_generic_info(g)
  if (!is.null(info)) {
    return(list(
      kind = "s3",
      name = info[["name"]],
      package = info[["package"]],
      fn = g
    ))
  }
  if (identical(g, r8convert) || identical(g, r8converter)) {
    r8_fail(
      "implement_generic_convert",
      type_name = type_name
    )
  }
  if (identical(g, base::nrow) || identical(g, base::ncol)) {
    r8_fail(
      "implement_follows_dim",
      type_name = type_name
    )
  }
  r8_fail("implement_not_generic")
} # /R8::classify_generic


# %% observed_generic ----
#' What R observes of an object given as a generic
#'
#' @param g The object.
#'
#' @return `NULL` for an object that is no function; for a generic of R8, a list
#'   of its `trait_name` and its `method`; and for any other function a list, as
#'   the core reads it (`r8_generic_target()`): `known`, its number among the
#'   functions that R8 knows (`known_function()`); `s4`, an S4 generic's name,
#'   and `reaches_s3`, whether its default method dispatches in S3; `s3`, the
#'   name that an S3 generic dispatches on, and `package`, the package that owns
#'   it, or `""`; and `formals`, the names of its formals, `NULL` for a primitive
#'   without them. A member that does not apply is `NULL`.
#'
#' @keywords internal
#' @noRd
observed_generic <- function(g) {
  if (!is.function(g)) {
    return(NULL)
  }
  if (inherits(g, "r8_generic")) {
    return(list(
      trait_name = attr(g, "r8_trait"),
      method = attr(g, "r8_method")
    ))
  }
  s4 <- is_s4_generic(g)
  s3 <- if (!s4) s3_generic_info(g)
  list(
    known = known_function(g),
    s4 = if (s4) as.character(g@generic),
    reaches_s3 = s4 && s4_reaches_s3(g),
    s3 = s3[["name"]],
    package = s3[["package"]],
    formals = if (!is.primitive(g) || !is.null(args(g))) {
      generic_formals(g) %||% character()
    }
  )
} # /R8::observed_generic


# %% known_function ----
#' The number of a function among those that R8 knows by their identity
#'
#' @param f Function.
#'
#' @return Integer: The position of `f` in `r8_known_functions()`, or `NULL`.
#'   Each is read from its package at each call, as `trace()` gives a package's
#'   function another object.
#'
#' @keywords internal
#' @noRd
known_function <- function(f) {
  known <- r8_known_functions()
  for (i in seq_along(known[["name"]])) {
    env <- asNamespace(known[["package"]][[i]])
    if (identical(f, get(known[["name"]][[i]], envir = env))) {
      return(i)
    }
  }
  NULL
} # /R8::known_function


# %% implement<- ----
#' Declare the method of a generic for a type
#'
#' `implement(generic, Type) <- function(x) ...` declares the method that
#' `generic` calls for values of `Type`, and returns `generic` unchanged.
#' The generic is written as its name. The function has exactly the generic's
#' arguments, or, for a generic with `...`, the generic's arguments first,
#' `...` included, then any named arguments of its own. By the generic:
#'
#' - A generic from `generic()`, or a trait method such as `Fit@fit`: an
#'   impl of its trait.
#' - `format`, `str`, and `dim`: an impl of the standard trait `Display`,
#'   `Debug`, or `Shape`; `r8partial_cmp`: of `PartialOrd`, which `<`,
#'   `<=`, `>`, and `>=` use.
#' - `print`: an impl of the standard trait `Print`; `print()` calls the
#'   function and returns the value invisibly, and `format()` keeps its own
#'   text. The declaration states this in a message.
#' - Another S3 generic of base R or of an imported package, such as
#'   `summary` or `predict`: an S3 method for the qualified class of `Type`.
#' - The functions through which R8 reads, changes, and compares values
#'   (`$`, `[[`, `@`, `as.list`, `$<-`, `[[<-`, `[<-`, `names<-`,
#'   `length<-`, `dim<-`, `levels<-`, `==`, `!=`), the comparison and other
#'   operators, S4 generics, and functions that are not generics raise
#'   `r8_declaration_error`. For `r8convert` and `r8converter`, the error
#'   names the converter's form. A converter from `r8converter(Target)` is
#'   the generic of the conversions to `Target`: `implement(as_target,
#'   Source)` and `implement(as_target, type_vec(type_character()))` declare
#'   the conversion from an R8 type or a kind of R's objects, an impl of
#'   `From(source)` for `Target`, and
#'   the method takes exactly `(x)`.
#'
#' An impl is declared in the namespace of its generic or of its type.
#'
#' In a package, `r8rd()` documents the method in the generic's Rd file.
#'
#' @param ... The generic, written as its name and without an argument name,
#'   then the types of the method: one R8 type object, or for a generic that
#'   dispatches on several arguments, one per dispatched argument it
#'   specializes, matched by position or by name, as
#'   `implement(combine, A, B)` or `implement(combine, y = B)`; a converter
#'   from [r8converter()] takes an R8 type object or a class name.
#' @param return_type Optional: The type of the value this method returns, an
#'   `r8_field_type` or an R8 type, which fits the return type that the
#'   generic declares, as [impl_method()] states.
#' @param value Function: The method.
#'
#' @return The generic, unchanged.
#'
#' @seealso [generic()], [r8method()].
#'
#' @examples
#' op <- options(r8.namespace = "models")
#' Resampler <- new_struct(
#'   "Resampler",
#'   fields = list(n_resamples = type_integer(min = 1L))
#' )
#' implement(format, Resampler) <- function(x, ...) {
#'   paste("Resampler,", x$n_resamples, "resamples")
#' }
#' implement(summary, Resampler) <- function(object, ...) {
#'   object$n_resamples
#' }
#' r <- Resampler(n_resamples = 10L)
#' format(r)
#' summary(r)
#' options(op)
#'
#' @name implement
#' @export
`implement<-` <- function(..., return_type = NULL, value) {
  # The dots come first, so that R matches an argument named by a prefix of
  # another formal, such as `g`, as a position.
  types <- list(...)
  if (length(types) == 0L) {
    classify_generic(NULL)
  }
  generic <- types[[1L]]
  types <- types[-1L]
  if (!any(nzchar(names(types)))) {
    names(types) <- NULL
  }
  env <- parent.frame()
  if (!is.null(return_type) && !inherits(generic, "r8_generic")) {
    r8_fail(
      "method_return_type",
      converter = inherits(generic, "r8_converter")
    )
  }
  if (inherits(generic, "r8_converter")) {
    if (length(types) != 1L) {
      r8_fail("converter_source_count")
    }
    declare_conversion(generic, types[[1L]], value, env)
    return(generic)
  }
  single <- length(types) == 1L && is.null(names(types))
  if (single && is.null(types[[1L]])) {
    position_of(NULL)
  }
  if (single && !is_position(types[[1L]])) {
    r8_fail("implement_type_invalid")
  }
  host <- single && !inherits(types[[1L]], "r8_type")
  if (!single && !inherits(generic, "r8_generic")) {
    r8_fail("s3_method_types")
  }
  type <- if (single) types[[1L]] else types
  type_name <- if (single && !host) attr(type, "r8_name")
  target <- classify_generic(generic, type_name)
  if (host && !identical(target[["kind"]], "trait")) {
    r8_fail(
      "method_other_system",
      package = target[["package"]],
      name = target[["name"]]
    )
  }
  if (identical(target[["kind"]], "s3")) {
    declare_s3_method(target, type, value, env)
    return(generic)
  }
  t <- unclass(target[["trait"]])
  m <- target[["method"]]
  if (!is.null(return_type)) {
    value <- impl_method(value, return_type)
  }
  impl_declare(
    target[["trait"]],
    type,
    stats::setNames(list(value), m),
    NULL,
    env,
    dispatch = attr(generic, "r8_dispatch"),
    merge = TRUE
  )
  if (identical(t[["name"]], "R8::Print")) {
    r8_note(
      "info_print_implemented",
      type_name = type_name,
      `function` = "R8::implement"
    )
  }
  generic
} # /R8::implement<-


# %% declare_s3_method ----
#' Declare an S3 method of another package's generic for an R8 type
#'
#' @param target List: `name` and `package` of the generic.
#' @param type An R8 type object.
#' @param fn Function: The method.
#' @param env Environment: Where the method is declared.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
declare_s3_method <- function(target, type, fn, env) {
  type_name <- attr(type, "r8_name")
  namespace <- declaring_namespace(env)
  claim_namespace(namespace, declaring_package(env))
  if (!identical(namespace, sub("::.*", "", type_name))) {
    r8_fail(
      "s3_method_orphan",
      package = target[["package"]],
      name = target[["name"]],
      type_name = type_name,
      namespace = namespace
    )
  }
  check_method_formals(fn, generic_formals(target[["fn"]]), target[["name"]])
  entry <- list(
    kind = "s3method",
    name = target[["name"]],
    package = target[["package"]],
    type_name = type_name,
    fn = fn,
    namespace = namespace
  )
  if (!nzchar(target[["package"]])) {
    # A generic outside a package, found in its own environment; such code
    # is not recorded for r8register().
    entry[["envir"]] <- environment(target[["fn"]])
  }
  register_s3_method(entry)
  record_declaration(env, entry)
  invisible(NULL)
} # /R8::declare_s3_method


# %% register_s3_method ----
#' Register an S3 method of another package's generic
#'
#' @param entry List: `name`, `package`, `type_name`, and `fn`, and `envir`
#'   when `package` is `""`.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
register_s3_method <- function(entry) {
  trait_name <- paste0(entry[["package"]], "::", entry[["name"]])
  # The S3 method is the stamped impl, from which r8next_impl() reads its
  # provider; a replacement method's result is checked.
  fn <- entry[["fn"]]
  attr(fn, "r8_provider") <- c(
    trait_name,
    entry[["name"]],
    entry[["type_name"]]
  )
  assign(
    paste(trait_name, entry[["type_name"]], sep = "|"),
    fn,
    envir = .r8_s3_impls
  )
  if (endsWith(entry[["name"]], "<-")) {
    fn <- replacement_method(fn, paste(trait_name, entry[["name"]], sep = "|"))
  }
  fn <- checked_s3_method(fn)
  if (nzchar(entry[["package"]])) {
    register_class_s3(
      entry[["name"]],
      entry[["type_name"]],
      fn,
      envir = asNamespace(entry[["package"]])
    )
  } else {
    # UseMethod() finds the methods of a generic outside a package in the S3
    # table of the generic's top environment, where registerS3method() writes
    # for a generic of the global environment.
    top <- topenv(entry[["envir"]])
    table <- get0(".__S3MethodsTable__.", envir = top, inherits = FALSE)
    if (is.null(table)) {
      table <- new.env(hash = TRUE, parent = baseenv())
      assign(".__S3MethodsTable__.", table, envir = top)
    }
    assign(
      paste0(entry[["name"]], ".", entry[["type_name"]]),
      fn,
      envir = table
    )
  }
  invisible(NULL)
} # /R8::register_s3_method


# %% r8method ----
#' The method of a generic for a type
#'
#' Returns the function that `implement()` or `impl()` declared for a type,
#' or for a tuple of types of a generic that dispatches on several
#' arguments, for tests and inspection.
#'
#' @param ... The generic, without an argument name, then the types, as
#'   `implement()` takes them: one R8 type object, or one per dispatched
#'   argument, by position or by name.
#'
#' @return Function. A generic without a method for the types raises
#'   `r8_dispatch_error`.
#'
#' @examples
#' op <- options(r8.namespace = "models")
#' GBM <- new_struct("GBM", fields = list(n_trees = type_integer(min = 1L)))
#' describe <- generic("describe", params(x))
#' implement(describe, GBM) <- function(x) "Gradient boosting"
#' r8method(describe, GBM)
#' options(op)
#'
#' @export
r8method <- function(...) {
  types <- list(...)
  if (
    length(types) < 2L ||
      (!is.null(names(types)) && nzchar(names(types)[[1L]])) ||
      !is.function(types[[1L]])
  ) {
    r8_fail("r8method_generic_invalid")
  }
  generic <- types[[1L]]
  types <- types[-1L]
  if (!any(nzchar(names(types)))) {
    names(types) <- NULL
  }
  if (
    inherits(generic, "r8_generic") &&
      (length(attr(generic, "r8_dispatch")) > 1L ||
        length(types) != 1L ||
        !is.null(names(types)) ||
        !inherits(types[[1L]], "r8_type"))
  ) {
    positions <- impl_tuple(
      types,
      attr(generic, "r8_dispatch"),
      attr(generic, "r8_method")
    )
    key <- r8_impl_key(attr(generic, "r8_trait"), attr(positions, "ir"))
    fn <- .r8_impls[[key]][[attr(generic, "r8_method")]]
    if (is.null(fn)) {
      r8_fail(
        "generic_method_missing",
        method = attr(generic, "r8_method"),
        positions = positions,
        classes = r8_classes_named(key, attr(generic, "r8_method"))
      )
    }
    attr(fn, "r8_provider") <- NULL
    return(fn)
  }
  type <- types[[1L]]
  if (inherits(generic, "r8_converter")) {
    from <- unclass(From(type))
    target <- attr(converter_target(generic), "r8_name")
    key <- r8_impl_key(
      "R8::From",
      list(list(kind = "named", name = target), from[["source_ir"]])
    )
    fn <- .r8_impls[[key]][["from"]]
    if (is.null(fn)) {
      r8_fail(
        "from_impl_missing",
        target = target,
        sources = from[["source"]],
        classes = r8_classes_named(key, "from")
      )
    }
    attr(fn, "r8_provider") <- NULL
    return(fn)
  }
  if (!inherits(type, "r8_type")) {
    refuse_argument("type", type, "method_type")
  }
  type_name <- attr(type, "r8_name")
  target <- classify_generic(generic, type_name)
  fn <- if (identical(target[["kind"]], "s3")) {
    generic_name <- paste0(target[["package"]], "::", target[["name"]])
    .r8_s3_impls[[paste(generic_name, type_name, sep = "|")]]
  } else {
    named_impl_fn(
      unclass(target[["trait"]])[["name"]],
      target[["method"]],
      type_name
    )
  }
  if (is.null(fn)) {
    r8_fail(
      "generic_method_missing",
      method = if (identical(target[["kind"]], "s3")) {
        target[["name"]]
      } else {
        target[["method"]]
      },
      positions = type_name
    )
  }
  attr(fn, "r8_provider") <- NULL
  fn
} # /R8::r8method


# %% plain_notation ----
#' A notation as the console shows it, without the backticks of its names
#'
#' @param x Character: A notation.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
plain_notation <- function(x) {
  gsub("`", "", x, fixed = TRUE)
} # /R8::plain_notation


# %% formal_defaults ----
#' The defaults of a function's formals as R writes them
#'
#' @param f Function.
#'
#' @return Character: By the formals' names, the source of each default, or,
#'   for a constant, its text (`default_text()`); `NA` for a formal without
#'   one.
#'
#' @keywords internal
#' @noRd
formal_defaults <- function(f) {
  fmls <- formals(f)
  vapply(
    names(fmls),
    function(n) {
      if (identical(fmls[[n]], quote(expr = ))) {
        NA_character_
      } else if (is.language(fmls[[n]])) {
        deparse1(fmls[[n]])
      } else {
        default_text(fmls[[n]])
      }
    },
    ""
  )
} # /R8::formal_defaults


# %% generic_text ----
#' The text of a generic
#'
#' @param x A generic of class `r8_generic`.
#'
#' @return An `r8_text`, which the binding composes (`r8_generic_text()`):
#'   the header, the call with its defaults, a row for each parameter, the
#'   return type, and the methods, wrapped at `getOption("width")`.
#'
#' @keywords internal
#' @noRd
generic_text <- function(x) {
  new_r8_text(r8_generic_text(
    attr(x, "r8_trait"),
    attr(x, "r8_method"),
    formal_defaults(x),
    as.integer(getOption("width", 80L))
  ))
} # /R8::generic_text


# %% format.r8_generic ----
#' @rdname generic
#' @param x A generic of class `r8_generic`.
#' @param ... Passed to [format.r8_text()]: `output_type` and `theme`.
#' @export
format.r8_generic <- function(x, ...) {
  format(generic_text(x), ...)
} # /R8::format.r8_generic


# %% print.r8_generic ----
#' @rdname generic
#' @export
print.r8_generic <- function(x, ...) {
  print(generic_text(x), ...)
  invisible(x)
} # /R8::print.r8_generic
