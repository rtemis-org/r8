# traits.R
# ::R8::
# 2026- EDG rtemis.org

# The functions of the impls of R8's traits, by the text of the impl's key
# (`r8_impl_key()`): a list of its methods, each stamped with its provider:
# the trait, the method, and the key. An impl that omits every method holds an
# empty list. A declaration replaces an impl's list whole.
.r8_impls <- new.env(parent = emptyenv())

# The default implementations of the methods of traits, by `"Trait|method"`,
# each stamped with its provider, whose type is `""`.
.r8_defaults <- new.env(parent = emptyenv())

# The methods that implement() declares for an R8 type of an S3 generic of
# another package, which has no trait, by `"package::generic|type"`, each
# stamped with its provider: the generic's qualified name, its name, and the
# type.
.r8_s3_impls <- new.env(parent = emptyenv())

# The dispatch cache: by `"Trait|method"`, an environment of the selected
# impl of the method by qualified type, or by `class:` and the class of an
# object of another class; `r8_find_impl()` fills it from `.r8_impls` on a
# miss of the C routine `find`. A generic reads it in R8's namespace, so a
# generic sent to a worker selects among the worker's impls. `put_impl()` drops a
# method's index when one of its impls changes; unloading a package and
# declaring a type clear the cache.
# Its parent is R8's namespace, in which the C routine `find_n()` calls
# `dispatch_select()`; every lookup in it reads its own frame only.
.r8_dispatch <- new.env(parent = environment())

# The methods of each impl declared in this session, by the impl's key: its
# namespace, its functions, and the return types of its typed methods, so
# that `implement()` of one method declares the impl with the methods that
# earlier calls gave it (`impl_declare(merge = TRUE)`).
.r8_impl_methods <- new.env(parent = emptyenv())

# The ancestors of each type through `extends`, by qualified type, as
# `r8_type_ancestors()` returns them; cleared with the dispatch cache and
# when records register.
.r8_ancestry <- new.env(parent = emptyenv())

# The native symbol of the C routine `find` (`r/src/view.c`), bound when the
# package loads.
.r8_c_find <- NULL

# The native symbol of the C routine `replaced` (`r/src/view.c`), which a
# replacement generic calls on its impl's result, bound when the package
# loads.
.r8_c_replaced <- NULL

# The native symbols of the C routines `find2` and `find3`, which find the
# impl for two and three dispatched arguments, bound when the package loads.
.r8_c_find2 <- NULL
.r8_c_find3 <- NULL

# The native symbols of the C routines `call`, which checks the arguments of
# a typed generic's call and finds the impl, `result`, which checks its
# result, `check`, which checks the arguments of a typed function's call,
# `native`, which checks them and calls the function's compiled body, and
# `value`, which checks a typed function's result, bound when the package
# loads.
.r8_c_call <- NULL
.r8_c_result <- NULL
.r8_c_check <- NULL
.r8_c_native <- NULL
.r8_c_value <- NULL

# The native symbol of the C routine `companion`, which the companions of a
# function of R8 whose body is in Rust call (`companion()`), bound when the
# package loads.
.r8_c_companion <- NULL

# The native symbol of the C routine `heard`, which looks for a handler of the
# message of a call's changes (`r8_hearing_check()`), bound when the package
# loads.
.r8_c_heard <- NULL

# The native symbols of the C routines that a function of R8 calls around the
# Rust routines that may change the values given to it, bound when the
# package loads: `enter`, which checks the function's arguments `verbosity`,
# `explicit` (whether the function converts to a type that it names), and the
# permissions `reorder_levels`, `round_to_microsecond`, `remove_attributes`,
# and `drop_members`, given in this order, enters the mode of the changes that
# the function adds, and returns the state before; `leave`, which restores that
# state on exit; and `inform`, which raises the message of the function's
# changes once the routines have returned (`r8_inform()`).
# spec: R8/class-system#validation
.r8_c_enter <- NULL
.r8_c_leave <- NULL
.r8_c_inform <- NULL

# Trait objects by qualified name, for the impls of compiled code.
.r8_traits <- new.env(parent = emptyenv())

# Packages whose generics a trait method of the same name becomes a method
# of, beside the imports of the declaring package.
BASE_PACKAGES <- c("base", "stats", "utils", "methods", "graphics", "grDevices")


# %% trait_method ----
#' Declare a trait method
#'
#' @param params The method's parameters, from [params()]; the first is the
#'   value the method dispatches on.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param description Character: What the method does.
#' @param default_impl Optional function: The method's default
#'   implementation, a provided method of a Rust trait: every type with an
#'   impl of the trait that does not define the method uses it, and an impl
#'   may define its own. A value of a type without an impl of the trait has no
#'   method (`method_missing`).
#' @param stochastic Logical: The method draws random numbers.
#' @param dispatch Optional Character: The arguments the method dispatches
#'   on, by name, at most three and none of them `...`; the first argument
#'   by default. Every method of a trait dispatches on the same number of
#'   arguments, and an impl names a type for any of them (`impl()`).
#' @param return_type Optional: The type of the value that every impl's
#'   method returns, an `r8_field_type`, an R8 type, or `"Self"`, the type of
#'   the first dispatched argument. An impl may declare a type that fits it
#'   ([impl_method()]). A replacement method returns a value of its
#'   argument's type and declares none.
#' @param rules List of [rule()]: The rules over the typed parameters, which
#'   every call satisfies once each argument satisfies its type. A rule that
#'   reads only parameters with constant defaults is checked against those
#'   defaults at the declaration of the trait (`default_violates_rule`).
#'
#' @return An `r8_trait_method`.
#'
#' @seealso [params()], [impl()].
#'
#' @examples
#' trait_method(params(spec, x, y), description = "Trains a model.")
#' trait_method(params(x, y, "..."), dispatch = c("x", "y"))
#' trait_method(
#'   params(
#'     spec,
#'     x,
#'     verbosity = arg(type_integer(min = 0L, whole_doubles = TRUE), 1L)
#'   ),
#'   return_type = type_double()
#' )
#'
#' @export
trait_method <- function(
  params,
  ...,
  description = "",
  default_impl = NULL,
  stochastic = FALSE,
  dispatch = NULL,
  return_type = NULL,
  rules = list()
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  p <- as_params(params, "trait_method")
  if (!is.null(default_impl)) {
    check_method_formals(
      default_impl,
      p[["names"]][!isTRUE(p[["closed"]]) | p[["names"]] != "..."],
      "the default implementation"
    )
  }
  structure(
    list(
      params = p,
      description = description,
      default_impl = default_impl,
      stochastic = check_flag(stochastic, "stochastic"),
      dispatch = dispatch,
      return_type = return_type_ir(return_type, self = TRUE),
      rules = as_rules(rules)
    ),
    class = "r8_trait_method"
  )
} # /R8::trait_method


# %% observed_impl ----
#' What R observes of a function that implements a method
#'
#' @param fn The function given.
#'
#' @return List, as the core's builders read it: `formals`, their names;
#'   `defaults`, the text of each default, `NA` for none; and `calls_arg`,
#'   whether each default calls `arg()`. The list is empty for an object that is
#'   no function.
#'
#' @keywords internal
#' @noRd
observed_impl <- function(fn) {
  if (!is.function(fn)) {
    return(list())
  }
  fmls <- as.list(formals(fn))
  given <- !vapply(fmls, identical, NA, quote(expr = ))
  defaults <- rep(NA_character_, length(fmls))
  defaults[given] <- vapply(fmls[given], deparse1, "")
  calls <- logical(length(fmls))
  calls[given] <- vapply(fmls[given], calls_arg, NA, environment(fn))
  list(
    formals = names(fmls) %||% character(),
    defaults = defaults,
    calls_arg = calls
  )
} # /R8::observed_impl


# %% observed_checks ----
#' The return type and the rules of a call that declares, as read
#'
#' The evaluation of either can raise a condition, which stands in the part's
#' place: the core refuses the parts in their order, and R raises the condition
#' where that part's refusal is the first.
#'
#' @param return_type,rules The arguments of the call, as given.
#' @param self Logical: If TRUE, admit `"Self"`, a method's return type.
#'
#' @return List of `return_type`: `NULL`, `"Self"`, or a list of the type
#'   (`param_reader()`); and `rules`, as `as_rules()` gives them; or the
#'   condition raised in the place of either.
#'
#' @keywords internal
#' @noRd
observed_checks <- function(return_type, rules, self = FALSE) {
  list(
    return_type = tryCatch(
      if (is.null(return_type) || self && identical(return_type, "Self")) {
        return_type
      } else {
        param_reader()[["finish"]](return_type)
      },
      error = identity
    ),
    rules = tryCatch(as_rules(rules), error = identity)
  )
} # /R8::observed_checks


# %% method_call ----
#' What R observes of a call of `trait_method()`
#'
#' @param params,description,default_impl,stochastic,dispatch,return_type,rules
#'   The arguments of [trait_method()], as given.
#'
#' @return An `r8_trait_method`: a list, as the core's builder of traits reads
#'   it, of the arguments, with `names`, those in `params` where it is no
#'   `r8_params`; `impl`, what `observed_impl()` gives of `default_impl`; and
#'   `return_type` and `rules` (`observed_checks()`).
#'
#' @keywords internal
#' @noRd
method_call <- function(
  params,
  description,
  default_impl,
  stochastic,
  dispatch,
  return_type,
  rules
) {
  parts <- c(
    list(
      params = params,
      names = if (is.character(params)) {
        params
      } else if (is.function(params)) {
        names(formals(params))
      },
      description = description,
      default_impl = default_impl,
      impl = if (!is.null(default_impl)) observed_impl(default_impl),
      stochastic = stochastic,
      dispatch = dispatch
    ),
    observed_checks(return_type, rules, self = TRUE)
  )
  structure(parts, class = "r8_trait_method")
} # /R8::method_call


# %% observed_existing ----
#' What R observes of the function that has a method's name
#'
#' @param name Character: The method's name.
#' @param env Environment: Where the method is declared.
#'
#' @return List, as the core's builders read it, of the function that
#'   `existing_generic()` finds: its `package`, and `generic`, what
#'   `observed_generic()` gives, with `fn`, the function, which
#'   `bind_trait()` takes; or `NULL`.
#'
#' @keywords internal
#' @noRd
observed_existing <- function(name, env) {
  existing <- existing_generic(name, env)
  if (!is.null(existing)) {
    list(
      package = existing[["package"]],
      generic = observed_generic(existing[["fn"]]),
      fn = existing[["fn"]]
    )
  }
} # /R8::observed_existing


# %% trait_call ----
#' What R observes of a call of `new_trait()`
#'
#' The core refuses the name and the namespace (`r8_check_declared()`) before
#' this evaluates another argument, whose types are registered when they are
#' evaluated.
#'
#' @param name,methods,description,tag,required_fields The arguments of
#'   [new_trait()], as given, each method as `method_call()` gives it.
#' @param env Environment: Where the trait is declared.
#'
#' @return List, as the core's builder of traits reads it: the arguments;
#'   `namespace` (`observed_namespace()`); and `methods`, for each a list of
#'   `method`, or `NULL` for an object that is no call of `trait_method()`;
#'   `existing`, the function that has its name (`observed_existing()`); and
#'   `masked`, a function of base R that its generic's body calls and the
#'   environment of its parameters masks (`masked_base_name()`).
#'
#' @keywords internal
#' @noRd
trait_call <- function(name, methods, description, tag, required_fields, env) {
  namespace <- observed_namespace(env)
  unwrap(r8_check_declared("trait", name, namespace))
  observed <- function(tm, m) {
    p <- if (inherits(tm, "r8_trait_method")) tm[["params"]]
    list(
      method = if (inherits(tm, "r8_trait_method")) tm,
      existing = if (!is.na(m) && nzchar(m)) observed_existing(m, env),
      masked = if (inherits(p, "r8_params")) masked_base_name(p[["env"]])
    )
  }
  if (is.list(methods)) {
    nms <- names(methods) %||% character(length(methods))
    methods <- stats::setNames(Map(observed, unname(methods), nms), nms)
  }
  list(
    name = name,
    namespace = namespace,
    description = description,
    methods = methods,
    tag = tag,
    required_fields = required_fields
  )
} # /R8::trait_call


# %% existing_generic ----
#' The existing function of a name in the base packages or the imports
#'
#' @param name Character: The method name.
#' @param env Environment: Where the trait is declared.
#'
#' @return A list with `fn` and `package`, or `NULL`.
#'
#' @keywords internal
#' @noRd
existing_generic <- function(name, env) {
  pkgs <- BASE_PACKAGES
  top <- topenv(env)
  # R8's standard traits map a method to R8's own S3 generic, such as
  # `format_line()`, which R8's namespace holds before it exports it.
  if (
    identical(top, topenv()) &&
      exists(name, envir = top, inherits = FALSE) &&
      is_s3_generic(get(name, envir = top))
  ) {
    return(list(fn = get(name, envir = top), package = "R8"))
  }
  if (isNamespace(top)) {
    imports <- utils::packageDescription(
      getNamespaceName(top),
      fields = "Imports"
    )
    if (is.character(imports) && !is.na(imports)) {
      pkgs <- c(pkgs, trimws(sub("\\(.*", "", strsplit(imports, ",")[[1L]])))
    }
  }
  for (p in pkgs) {
    if (requireNamespace(p, quietly = TRUE) && exports_name(p, name)) {
      return(list(fn = getExportedValue(p, name), package = p))
    }
  }
  NULL
} # /R8::existing_generic


# %% exports_name ----
#' Whether a loaded package exports a name
#'
#' Looks the name up in the package's table of exports, where
#' `getNamespaceExports()` lists the whole table.
#'
#' @param package Character: The package.
#' @param name Character: The name.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
exports_name <- function(package, name) {
  table <- if (identical(package, "base")) {
    baseenv()
  } else {
    getNamespaceInfo(package, "exports")
  }
  exists(name, envir = table, inherits = FALSE)
} # /R8::exports_name


# %% is_s3_generic ----
#' A function that dispatches S3 methods
#'
#' @param f Function.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
is_s3_generic <- function(f) {
  !is.null(s3_generic_info(f)) || is_s4_generic(f)
} # /R8::is_s3_generic


# %% s3_envir ----
#' The environment in which an S3 generic's name is found
#'
#' @param f Function: An S3 generic.
#'
#' @return Environment: The namespace of the generic's package.
#'
#' @keywords internal
#' @noRd
s3_envir <- function(f) {
  info <- s3_generic_info(f)
  if (!is.null(info) && nzchar(info[["package"]])) {
    return(asNamespace(info[["package"]]))
  }
  env <- environment(f)
  if (is.null(env)) baseenv() else env
} # /R8::s3_envir


# Methods reserved for R8 and its standard traits, each with the trait of R8
# that defines it for a type, or `""` for a method that no trait defines.
RESERVED_METHODS <- c(
  print = "R8::Print",
  format = "R8::Display",
  format_line = "R8::Display",
  str = "R8::Debug",
  `==` = "",
  `$` = "",
  `[[` = "",
  `$<-` = "",
  `[[<-` = "",
  `[<-` = "",
  `names<-` = "",
  `length<-` = "",
  `dim<-` = "",
  `levels<-` = "",
  `@` = "",
  as.list = ""
)


# %% make_generic ----
#' A new generic for a trait method
#'
#' The generic finds the impl for its dispatched arguments and calls it with
#' its formals. A replacement generic, whose method name ends in `<-`, passes the
#' impl's result to the C routine `replaced`, which returns it when it is a
#' value of the first argument's type.
#'
#' A generic with typed parameters passes its frame to the C routine `call`,
#' which forces and checks them before it finds the impl; one with a return
#' type passes the impl's result to the C routine `result`, and returns it
#' invisibly when the impl did. A generic without types calls neither.
#'
#' A generic whose `...` marks the end of its positional parameters alone
#' (`"*"` in `params()`) refuses an entry of `...` in its first statement,
#' before it evaluates any argument (`.refuse_dots()`), and calls the impl
#' without `...`.
#'
#' @param trait_name Character: The trait's qualified name.
#' @param method Character: The method name.
#' @param p An `r8_params`: The parameters.
#' @param dispatch Character: The dispatched arguments, in formal order.
#' @param return_type The return type's IR, or `NULL`.
#' @param rules Logical: The method has rules over its parameters, which the
#'   routine `call` checks.
#'
#' @return The generic, with its dispatched arguments as the attribute
#'   `r8_dispatch`.
#'
#' @keywords internal
#' @noRd
make_generic <- function(
  trait_name,
  method,
  p,
  dispatch,
  return_type = NULL,
  rules = FALSE
) {
  args <- p[["names"]]
  first <- as.name(args[[1L]])
  # A `...` that marks the boundary alone ("*") takes no entry, and the
  # method receives the other parameters.
  closed <- isTRUE(p[["closed"]])
  passed <- if (closed) args[args != "..."] else args
  call_args <- lapply(passed, function(a) {
    if (a == "...") quote(...) else as.name(a)
  })
  names(call_args) <- ifelse(passed == "...", "", passed)
  key <- as.name(paste(trait_name, method, sep = "|"))
  # The generic is enclosed by the environment that calls params(), where its
  # defaults are evaluated, and reaches R8 through R8's namespace, a constant
  # of its body, which serializes by reference. Unserialized in a worker, the
  # generic of a package loads the package and dispatches through the
  # worker's impls.
  ns <- asNamespace("R8")
  at <- function(name) call("$", ns, as.name(name))
  typed <- !all(vapply(p[["types"]], is.null, logical(1))) || rules
  # A typed generic passes its frame as a closure made in it
  # (`frame_closure()`), whose environment the routine reads.
  find <- as.call(c(
    list(quote(.Call)),
    if (typed) {
      list(at(".r8_c_call"), frame_closure())
    } else {
      c(
        at(c(".r8_c_find", ".r8_c_find2", ".r8_c_find3")[[length(dispatch)]]),
        lapply(dispatch, as.name)
      )
    },
    list(call("quote", key), at(".r8_dispatch"))
  ))
  body <- as.call(c(list(find), call_args))
  if (endsWith(method, "<-")) {
    body <- as.call(list(
      quote(.Call),
      at(".r8_c_replaced"),
      first,
      body,
      call("quote", key)
    ))
  } else if (!is.null(return_type)) {
    checked <- as.call(list(
      quote(.Call),
      at(".r8_c_result"),
      quote(.r8_v),
      quote(.r8_f),
      call("quote", key),
      as.name(dispatch[[1L]]),
      at(".r8_dispatch")
    ))
    body <- call(
      "{",
      call("<-", quote(.r8_f), find),
      call(
        "<-",
        quote(.r8_v),
        call("withVisible", as.call(c(list(quote(.r8_f)), call_args)))
      ),
      call("if", checked, quote(.r8_v[[1L]]), quote(invisible(.r8_v[[1L]])))
    )
  }
  if (closed) {
    # The first statement refuses an entry of `...` before any argument is
    # evaluated (`.refuse_dots()`).
    guard <- call(
      "if",
      quote(...length() > 0L),
      as.call(list(at(".refuse_dots"), quote(...)))
    )
    rest <- if (is.call(body) && identical(body[[1L]], as.name("{"))) {
      as.list(body)[-1L]
    } else {
      list(body)
    }
    body <- as.call(c(list(as.name("{"), guard), rest))
  }
  check_base_names(p[["env"]], method)
  structure(
    as.function(c(p[["formals"]], body), envir = p[["env"]]),
    class = c("r8_generic", "function"),
    r8_trait = trait_name,
    r8_method = method,
    r8_dispatch = dispatch
  )
} # /R8::make_generic


# %% frame_closure ----
#' The frame of a call, as R8's generated code passes it to a C routine
#'
#' `.r8_frame <- function() NULL`: a closure made in the frame, whose
#' environment the routine reads, one allocation where `environment()` calls a
#' closure of base R. The closure is bound in the frame: R releases the frame's
#' bindings when the call returns where every reference to the frame comes from
#' its own bindings, so that the caller's arguments keep no reference from it,
#' and a closure that only the routine's arguments hold would keep the frame's
#' promises, and the caller's vectors that they hold, until a collection. The
#' `function` call carries no source reference, so that a call allocates none.
#'
#' @return A call.
#'
#' @keywords internal
#' @noRd
frame_closure <- function() {
  call(
    "<-",
    quote(.r8_frame),
    as.call(list(as.name("function"), NULL, NULL, NULL))
  )
} # /R8::frame_closure


# The functions of base R that a generic's body calls.
GENERIC_BODY_CALLS <- c(
  ".Call",
  "$",
  "quote",
  "withVisible",
  "invisible",
  "[[",
  "{",
  "<-",
  "if",
  "...length",
  ">"
)


# %% masked_base_name ----
#' The function of base R that an environment masks from a generic's body
#'
#' A generic's body calls these functions of base R from the environment that
#' encloses the generic, where the byte compiler inlines them.
#'
#' @param env Environment: The generic's environment.
#'
#' @return Character: The first that another function masks, or `NULL`.
#'
#' @keywords internal
#' @noRd
masked_base_name <- function(env) {
  found <- mget(
    GENERIC_BODY_CALLS,
    envir = env,
    mode = "function",
    inherits = TRUE
  )
  base <- mget(GENERIC_BODY_CALLS, envir = baseenv())
  for (i in seq_along(found)) {
    if (!identical(found[[i]], base[[i]])) {
      return(GENERIC_BODY_CALLS[[i]])
    }
  }
  NULL
} # /R8::masked_base_name


# %% check_base_names ----
#' Refuse an environment that masks the functions a generic's body calls
#'
#' @param env Environment: The generic's environment.
#' @param method Character: The generic's or trait method's name.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
check_base_names <- function(env, method) {
  masked <- masked_base_name(env)
  if (!is.null(masked)) {
    r8_fail(
      "base_masked",
      n = masked,
      method = method,
      typed = FALSE
    )
  }
  invisible(NULL)
} # /R8::check_base_names


# %% check_method_defaults ----
#' Refuse a method's default for a parameter of its R8 generic
#'
#' A generic calls its method with every parameter of its own, so a default
#' of the method for one of them is never used. A method's own arguments
#' after `...`, and a method of an S3 generic that R8 does not own, keep
#' their defaults. A method does not add a parameter `verbosity`, which
#' governs R8's messages of a call where its generic declares it
#' (`method_verbosity`). spec: R8/class-system#typed-functions
#'
#' @param fn Function: The method.
#' @param params Character: The generic's parameters.
#' @param label Character: The generic's or trait method's name.
#' @param typed Character: The parameters with a type.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
check_method_defaults <- function(fn, params, label, typed) {
  fmls <- formals(fn)
  if ("verbosity" %in% names(fmls) && !"verbosity" %in% params) {
    r8_fail("method_verbosity", label = label)
  }
  for (p in setdiff(params, "...")) {
    if (!identical(fmls[[p]], quote(expr = ))) {
      default <- deparse1(fmls[[p]])
      r8_fail(
        "method_default",
        label = label,
        param = p,
        default = default,
        typed = p %in% typed
      )
    }
  }
  invisible(NULL)
} # /R8::check_method_defaults


# %% replacement_method ----
#' The S3 method of a replacement impl, with the result check
#'
#' Calls the impl and passes its result to the C routine `replaced`, as a
#' replacement generic of R8 does.
#'
#' @param fn Function: The impl, with its `r8_provider` stamp.
#' @param key Character: `"Trait|method"`.
#'
#' @return Function: The S3 method, with `fn`'s formals.
#'
#' @keywords internal
#' @noRd
replacement_method <- function(fn, key) {
  args <- names(formals(fn))
  call_args <- lapply(args, function(a) {
    if (a == "...") quote(...) else as.name(a)
  })
  names(call_args) <- ifelse(args == "...", "", args)
  body <- bquote(.Call(
    .r8_c_replaced,
    .(as.name(args[[1L]])),
    .(as.call(c(list(quote(.r8_impl)), call_args))),
    quote(.(as.name(key)))
  ))
  env <- new.env(parent = asNamespace("R8"))
  assign(".r8_impl", fn, envir = env)
  as.function(c(formals(fn), body), envir = env)
} # /R8::replacement_method


# %% checked_s3_method ----
#' The S3 method of an impl for an R8 type, with the check of its value
#'
#' S3 dispatch reads the class vector of a value; the check, the first
#' statement of the method, reads its declaration.
#'
#' @param fn Function: The method.
#'
#' @return Function: `fn` with the check before its body, its formals,
#'   environment, and attributes kept.
#'
#' @keywords internal
#' @noRd
checked_s3_method <- function(fn) {
  first <- names(formals(fn))[[1L]]
  if (identical(first, "...")) {
    return(fn)
  }
  check <- as.call(list(
    quote(.Call),
    call("$", asNamespace("R8"), quote(.r8_c_require)),
    as.name(first)
  ))
  kept <- attributes(fn)
  kept[["srcref"]] <- NULL
  body(fn) <- call("{", check, body(fn))
  attributes(fn) <- kept
  fn
} # /R8::checked_s3_method


# %% replacement_abort ----
#' Signal that a replacement method returned a value of another type
#'
#' Called by the C routine `replaced`.
#'
#' @param key Character: `"Trait|method"`.
#' @param x The value the method received.
#' @param out The value it returned.
#'
#' @return Does not return.
#'
#' @keywords internal
#' @noRd
replacement_abort <- function(key, x, out) {
  at <- regexpr("|", key, fixed = TRUE)
  trait_name <- substr(key, 1L, at - 1L)
  method <- substr(key, at + 1L, nchar(key))
  r8 <- is_value(x)
  type <- if (r8) value_type(x) else class(x)[1L]
  t <- .r8_traits[[trait_name]]
  fn <- tryCatch(
    if (is.null(t)) {
      s3_impl_in_chain(trait_name, type)
    } else if (r8) {
      found <- resolve_method(trait_name, method, list(x))
      provider_fn(trait_name, method, found[["provider"]])
    },
    error = function(e) NULL
  )
  provider <- attr(fn, "r8_provider")[3L]
  if (!is.null(t) && nzchar(provider %||% "")) {
    provider <- key_text(provider)
  }
  # A generic is named by its method, which differs from its trait's name
  # for a replacement generic.
  what <- if (is.null(t)) {
    # The method of an S3 generic that implement() declares.
    paste0("method of `", trait_name, "`")
  } else if (isTRUE(trait_ir(t)[["generic"]])) {
    paste0("generic `", sub("::.*$", "", trait_name), "::", method, "`")
  } else {
    paste0("method `", method, "` of `", trait_name, "`")
  }
  from <- if (is.na(provider %||% NA_character_)) {
    ""
  } else if (!nzchar(provider)) {
    ", from the trait's default implementation,"
  } else {
    paste0(
      if (startsWith(what, "generic")) {
        ", from the method for `"
      } else {
        ", from the impl for `"
      },
      provider,
      "`,"
    )
  }
  r8_fail(
    "replacement_type",
    what = paste0(what, from),
    type_name = type,
    received = out
  )
} # /R8::replacement_abort


# %% dispatch_select ----
#' Resolve the impl of a trait method for a call on a miss of the cache
#'
#' Called by the C routines `find`, `find2`, and `find3` when the dispatch
#' cache has no impl for the types of the dispatched arguments;
#' `r8_find_impl()` finds the impl and stores it.
#'
#' @param key Character: `"Trait|method"`.
#' @param trait_name Character: The trait's qualified name, the part of
#'   `key` before `|`.
#' @param method Character: The method name, the part after it.
#' @param ... The values of the dispatched arguments, in order.
#'
#' @return The impl function.
#'
#' @keywords internal
#' @noRd
dispatch_select <- function(key, trait_name, method, ...) {
  r8_find_impl(trait_name, method, list(...), key)
} # /R8::dispatch_select


# %% cache_impl ----
#' Store a selected impl in the dispatch cache
#'
#' Under the dispatch key of each dispatched argument (`dispatch_key()`),
#' one environment per position: the keys the C routines `find`, `find2`,
#' and `find3` read.
#'
#' @param key Character: `"Trait|method"`.
#' @param args List: The values of the dispatched arguments.
#' @param impl Function: The impl.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
cache_impl <- function(key, args, impl) {
  if (length(args) == 1L) {
    k <- dispatch_key(args[[1L]])
    if (!is.null(k)) {
      node <- .r8_dispatch[[key]]
      if (is.null(node)) {
        node <- new.env(parent = emptyenv())
        assign(key, node, envir = .r8_dispatch)
      }
      assign(k, impl, envir = node)
    }
    return(invisible(NULL))
  }
  keys <- lapply(args, dispatch_key)
  if (any(vapply(keys, is.null, logical(1)))) {
    return(invisible(NULL))
  }
  cache_at(key, keys, impl)
} # /R8::cache_impl


# %% cache_at ----
#' Store an object in the dispatch cache under a method and its keys
#'
#' @param key Character: `"Trait|method"`.
#' @param keys Character or list of strings: The key of each position.
#' @param impl Any object: An impl, or the impl's key for a conversion
#'   (`from_key()`).
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
cache_at <- function(key, keys, impl) {
  node <- .r8_dispatch[[key]]
  if (is.null(node)) {
    node <- new.env(parent = emptyenv())
    assign(key, node, envir = .r8_dispatch)
  }
  n <- length(keys)
  for (k in keys[-n]) {
    nxt <- node[[k]]
    if (!is.environment(nxt)) {
      nxt <- new.env(parent = emptyenv())
      assign(k, nxt, envir = node)
    }
    node <- nxt
  }
  assign(keys[[n]], impl, envir = node)
  invisible(NULL)
} # /R8::cache_at


# %% put_impl ----
#' Record the functions of an impl and drop its methods' cached dispatch
#'
#' The functions replace those of an earlier declaration of the impl. The
#' cached dispatch of a method that the impl omits goes too: a call may have
#' cached the function of an ancestor, which the impl precedes. An impl of
#' `R8::From` drops `to_raven()`, whose cached function may hold the conversion
#' of an argument (`converted_first()`).
#'
#' @param trait_name Character: The trait's qualified name.
#' @param key Character: The impl's key (`r8_impl_key()`).
#' @param fns Named list: The function of each method that it defines.
#' @param methods Character: The trait's methods.
#'
#' @return The functions, stamped, invisibly.
#'
#' @keywords internal
#' @noRd
put_impl <- function(trait_name, key, fns, methods = names(fns)) {
  for (m in names(fns)) {
    # The provider, which r8next_impl() reads from the running impl.
    attr(fns[[m]], "r8_provider") <- c(trait_name, m, key)
  }
  assign(key, fns, envir = .r8_impls)
  for (m in methods) {
    drop_dispatch(trait_name, m)
  }
  if (identical(trait_name, "R8::From")) {
    drop_dispatch("R8::Tabular", "to_raven")
  }
  invisible(fns)
} # /R8::put_impl


# %% named_impl_fn ----
#' The function of a method that the impl of one R8 type defines
#'
#' @param trait_name Character: The trait's qualified name.
#' @param method Character: The method name.
#' @param type Optional Character: The qualified type name, `NULL` for an
#'   object with the class of an R8 value that is none (`value_type()`).
#'
#' @return The function, or `NULL`.
#'
#' @keywords internal
#' @noRd
named_impl_fn <- function(trait_name, method, type) {
  if (is.null(type)) {
    return(NULL)
  }
  key <- r8_impl_key(trait_name, list(list(kind = "named", name = type)))
  .r8_impls[[key]][[method]]
} # /R8::named_impl_fn


# %% key_text ----
#' The positions of an impl's key as a message writes them
#'
#' @param key Character: The impl's key.
#'
#' @return Character: As `tuple_key()` gives them.
#'
#' @keywords internal
#' @noRd
key_text <- function(key) {
  tuple_key(r8_key_positions(key))
} # /R8::key_text


# %% method_key ----
#' The name of a trait's method in R's tables
#'
#' @param trait_name Character: The trait's qualified name.
#' @param method Character: The method name.
#'
#' @return Character: `"Trait|method"`.
#'
#' @keywords internal
#' @noRd
method_key <- function(trait_name, method) {
  paste(trait_name, method, sep = "|")
} # /R8::method_key


# %% put_default ----
#' Record a trait's default implementation of a method
#'
#' Drops the method's cached dispatch. The function carries its provider, as an
#' impl's does (`put_impl()`), with no type.
#'
#' @param trait_name Character: The trait's qualified name.
#' @param method Character: The method name.
#' @param fn Optional Function: The default implementation; `NULL` for a
#'   method without one, which removes that of an earlier declaration.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
put_default <- function(trait_name, method, fn) {
  key <- method_key(trait_name, method)
  if (!is.null(fn)) {
    attr(fn, "r8_provider") <- c(trait_name, method, "")
    assign(key, fn, envir = .r8_defaults)
  } else if (exists(key, envir = .r8_defaults, inherits = FALSE)) {
    rm(list = key, envir = .r8_defaults)
  }
  drop_dispatch(trait_name, method)
  invisible(NULL)
} # /R8::put_default


# %% default_impl ----
#' A trait's default implementation of a method
#'
#' @param trait_name Character: The trait's qualified name.
#' @param method Character: The method name.
#'
#' @return The function, or `NULL`.
#'
#' @keywords internal
#' @noRd
default_impl <- function(trait_name, method) {
  .r8_defaults[[method_key(trait_name, method)]]
} # /R8::default_impl


# %% drop_dispatch ----
#' Drop a method's cached dispatch
#'
#' @param trait_name Character: The trait's qualified name.
#' @param method Character: The method name.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
drop_dispatch <- function(trait_name, method) {
  key <- method_key(trait_name, method)
  if (exists(key, envir = .r8_dispatch, inherits = FALSE)) {
    rm(list = key, envir = .r8_dispatch)
  }
  invisible(NULL)
} # /R8::drop_dispatch


# %% clear_dispatch ----
#' Clear the dispatch cache
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
clear_dispatch <- function() {
  rm(list = ls(.r8_dispatch, all.names = TRUE), envir = .r8_dispatch)
  clear_ancestry()
  invisible(NULL)
} # /R8::clear_dispatch


# %% r8clear_dispatch ----
#' Clear R8's dispatch cache
#'
#' R8 caches the method each generic selected for the chain of its
#' arguments' types, keyed by each argument's type or class vector, and
#' clears the cache when an impl is declared. An S4 class's superclasses
#' belong to its class definition, so `methods::setIs()` or
#' `methods::setClassUnion()` on an existing class changes the chain of
#' objects of that class without an impl's declaration, as `setClass()` does
#' that defines a class again with other superclasses; a session that does
#' so after a generic ran on such an object calls `r8clear_dispatch()`.
#'
#' @return `NULL`, invisibly.
#'
#' @examples
#' r8clear_dispatch()
#'
#' @export
r8clear_dispatch <- function() {
  clear_dispatch()
} # /R8::r8clear_dispatch


# %% clear_ancestry ----
#' Clear the memo of ancestors
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
clear_ancestry <- function() {
  rm(list = ls(.r8_ancestry, all.names = TRUE), envir = .r8_ancestry)
  invisible(NULL)
} # /R8::clear_ancestry


# %% ancestry ----
#' The ancestors of a type, memoized
#'
#' @param type Character: The qualified type name.
#'
#' @return List: `ancestors`, `stale`, and `parent`, as
#'   `r8_type_ancestors()` returns them.
#'
#' @keywords internal
#' @noRd
ancestry <- function(type) {
  a <- .r8_ancestry[[type]]
  if (is.null(a)) {
    # A class of another system has no ancestors through `extends`.
    a <- if (grepl("::", type, fixed = TRUE)) {
      r8_type_ancestors(type)
    } else {
      list(ancestors = character(), stale = FALSE, parent = "")
    }
    assign(type, a, envir = .r8_ancestry)
  }
  a
} # /R8::ancestry


# %% stale_abort ----
#' Signal that a stale type refuses an operation
#'
#' @param type Character: The qualified type name.
#' @param parent Character: Its parent.
#' @param key Character: The key of the error: `"type_stale"` for an argument
#'   or a value, and `"type_stale_dispatch"` or `"type_stale_declaration"` for
#'   a dispatched call or a declaration.
#'
#' @return Does not return.
#'
#' @keywords internal
#' @noRd
stale_abort <- function(type, parent, key = "type_stale") {
  if (identical(key, "type_stale")) {
    r8_fail("type_stale", type_name = type, parent = parent)
  }
  r8_fail(key, type = type, parent = parent)
} # /R8::stale_abort


# %% s3_impl_in_chain ----
#' The impl of an S3 generic without a trait for a type, through `extends`
#'
#' The nearest of `type` and its ancestors with a method that `implement()`
#' declared (`.r8_s3_impls`). With `after`, the search starts at the parent of
#' `after`, for `r8next_impl()`.
#'
#' @param generic Character: The generic's qualified name.
#' @param type Character: The qualified type name.
#' @param after Optional Character: The type whose impl is running.
#'
#' @return The impl function, or `NULL`.
#'
#' @keywords internal
#' @noRd
s3_impl_in_chain <- function(generic, type, after = NULL) {
  own <- if (is.null(after)) .r8_s3_impls[[paste(generic, type, sep = "|")]]
  if (!is.null(own)) {
    return(own)
  }
  a <- ancestry(type)
  if (isTRUE(a[["stale"]])) {
    stale_abort(type, a[["parent"]], "type_stale_dispatch")
  }
  chain <- c(type, a[["ancestors"]])
  if (!is.null(after)) {
    at <- match(after, chain)
    chain <- if (is.na(at)) character() else chain[-seq_len(at)]
  }
  for (t in chain) {
    fn <- .r8_s3_impls[[paste(generic, t, sep = "|")]]
    if (!is.null(fn)) {
      return(fn)
    }
  }
  NULL
} # /R8::s3_impl_in_chain


# %% r8_find_impl ----
#' The impl of a trait method for the values of its dispatched arguments
#'
#' Resolves through the core's rule of dispatch (`resolve_method()`), over the
#' chain of each argument: an R8 value's type and its ancestors, or another
#' object's class vector as `.class2()` gives it.
#'
#' @param trait_name Character: The trait's qualified name.
#' @param method Character: The method name.
#' @param args List: The values of the dispatched arguments.
#' @param key Character: `"Trait|method"`, the method's key in the dispatch
#'   cache.
#'
#' @return The impl function; a call that no impl serves raises
#'   `r8_dispatch_error` with the record `method_missing`, which the binding
#'   composes (`r8_method_missing_refusal()`).
#'
#' @keywords internal
#' @noRd
r8_find_impl <- function(
  trait_name,
  method,
  args,
  key = paste(trait_name, method, sep = "|")
) {
  found <- resolve_method(trait_name, method, args)
  impl <- provider_fn(trait_name, method, found[["provider"]])
  if (!is.null(impl)) {
    if (!is.null(found[["from"]])) {
      impl <- converted_first(impl, found[["from"]])
    }
    cache_impl(key, args, impl)
    return(impl)
  }
  a <- dispatch_args(args)
  r8_raise(
    r8_method_missing_refusal(
      trait_name,
      method,
      a[["types"]],
      a[["chains"]],
      unname(args)
    ),
    data = list(
      generic = trait_name,
      method = method,
      received = vapply(args, value_type_text, character(1))
    )
  )
} # /R8::r8_find_impl


# %% converted_first ----
#' An impl that converts its argument through `From`
#'
#' @param impl Function: The impl of the method for the type of the converted
#'   value.
#' @param source_key Character: The key of the impl of `R8::From`.
#'
#' @return Function: It converts the value under the call's `reorder_levels`
#'   and `round_to_microsecond`, refuses a result that is no value of the
#'   impl's type (`convert_from()`), and calls `impl` with the converted value
#'   and every other argument.
#'
#' @keywords internal
#' @noRd
converted_first <- function(impl, source_key) {
  # The caller assigns the result to its own `impl`, which an unforced argument
  # would read at the first call: a function that calls itself.
  force(impl)
  target <- r8_key_positions(source_key)[[1L]]
  function(x, ...) {
    a <- list(...)
    converted <- convert_from(
      source_key,
      target,
      x,
      a[["verbosity"]] %||% 1L,
      isTRUE(a[["reorder_levels"]]),
      isTRUE(a[["round_to_microsecond"]])
    )
    impl(converted, ...)
  }
} # /R8::converted_first


# %% value_type_text ----
#' The type of a value, for messages
#'
#' @param x The value.
#'
#' @return Character: Its R8 type, or its first class.
#'
#' @keywords internal
#' @noRd
value_type_text <- function(x) {
  if (is_value(x)) value_type(x) else class(x)[1L]
} # /R8::value_type_text


# %% new_trait ----
#' Declare a trait
#'
#' A trait declares methods that types implement with `impl()`. A method is a
#' generic that dispatches on the type of its first argument, reached as
#' `Trait@method`; a package binds and exports it under its name, such as
#' `fit <- Fit@fit`. A method named as an S3 generic of the base packages or
#' of the package's imports, such as `summary` or `format`, becomes an S3
#' method of that generic, and its signature begins with the generic's
#' arguments. A trait without methods marks a family of types: a field or a
#' parameter of `type_dyn(Trait)` takes a value of any of them, by `tag` in
#' JSON.
#'
#' @param name Character: The trait name.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param methods Named list: The methods, `trait_method()` calls; an empty
#'   list for a trait without methods.
#' @param description Character: What the trait is.
#' @param tag Optional Character: The member of a `type_dyn()` value's JSON form
#'   that holds the implementor's type, by its tag value; without it, the
#'   member `"$type"` holds the qualified type name. An enum's `tag` is
#'   another member, which holds a variant's name.
#' @param required_fields Named list: The fields every implementor has, each a
#'   field type, an R8 type object, or `field(type, description = )`. An
#'   implementor is a struct whose field of each name has a type that fits the
#'   required one: the same type; a type that admits no absent value,
#'   for the same type that admits one; a subtype
#'   of the struct for `type_subtype()`; an implementor of the trait for `type_dyn()`. A
#'   constraint narrows nothing, so a field of `type_double(min = 0)` fits
#'   `type_double(min = 0)` only. Code that receives a `type_dyn()` value of the
#'   trait reads these fields.
#'
#' @return The trait object, of class `r8_trait`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Fit <- new_trait("Fit", methods = list(fit = trait_method(params(spec, x, y))))
#' fit <- Fit@fit
#' # A family of types, read by its tag.
#' Hyperparameters <- new_trait("Hyperparameters", tag = "algorithm")
#' options(op)
#'
#' @export
new_trait <- function(
  name,
  ...,
  methods = list(),
  description = "",
  tag = NULL,
  required_fields = list()
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (!is_name(name)) {
    r8_fail(
      "trait_name_invalid",
      name = name
    )
  }
  reserved <- intersect(names(methods), names(RESERVED_METHODS))
  if (length(reserved) > 0L) {
    r8_fail(
      "method_name_reserved",
      reserved = reserved[[1L]],
      trait_name = RESERVED_METHODS[[reserved[[1L]]]]
    )
  }
  env <- parent.frame()
  namespace <- declaring_namespace(env)
  claim_namespace(namespace, declaring_package(env))
  held <- registered_trait(paste0(namespace, "::", name))
  if (!is.null(held) && isTRUE(trait_ir(held)[["generic"]])) {
    held_method <- trait_ir(held)[["methods"]][[1L]][["name"]]
    if (endsWith(held_method, "<-")) {
      r8_fail(
        "trait_name_taken",
        namespace = namespace,
        name = name,
        held_method = held_method
      )
    }
  }
  trait <- with_record(
    build_trait(
      name,
      methods,
      description,
      tag,
      namespace,
      env,
      required_fields
    ),
    namespace
  )
  record_declaration(
    env,
    list(kind = "trait", trait = trait, namespace = namespace)
  )
  trait
} # /R8::new_trait


# %% build_trait ----
#' A trait object, without registering it
#'
#' @param name Character: The trait name.
#' @param methods Named list: `trait_method()` calls.
#' @param description Character: What the trait is.
#' @param tag Optional Character: The tag member.
#' @param namespace Character: The trait's namespace.
#' @param env Environment: Where the trait is declared, for existing
#'   generics.
#' @param required_fields Named list: The required fields, as `new_trait()`
#'   takes them.
#'
#' @return The trait object.
#'
#' @keywords internal
#' @noRd
build_trait <- function(
  name,
  methods,
  description,
  tag,
  namespace,
  env,
  required_fields = list()
) {
  qname <- paste0(namespace, "::", name)
  check_members(methods, "methods", qname)
  # An empty list declares a trait without methods.
  if (
    length(methods) > 0L &&
      (is.null(names(methods)) || any(!nzchar(names(methods))))
  ) {
    r8_fail("trait_methods_unnamed")
  }
  generics <- list()
  methods_ir <- list()
  for (m in names(methods)) {
    tm <- methods[[m]]
    if (!inherits(tm, "r8_trait_method")) {
      r8_fail(
        "method_not_trait_method",
        m = m
      )
    }
    p <- tm[["params"]]
    existing <- existing_generic(m, env)
    if (!is.null(existing)) {
      if (!is_s3_generic(existing[["fn"]])) {
        r8_fail(
          "method_name_taken",
          m = m,
          package = existing[["package"]]
        )
      }
      if (is_s4_generic(existing[["fn"]]) && !s4_reaches_s3(existing[["fn"]])) {
        r8_fail(
          "trait_generic_s4",
          method = m,
          package = existing[["package"]]
        )
      }
      # A primitive without an `args()` form, such as `[`, states no formals
      # to fit.
      fn <- existing[["fn"]]
      known <- !is.primitive(fn) || !is.null(args(fn))
      gen_args <- if (known) generic_formals(fn)
      if (!is.null(gen_args) && !formals_fit(p[["names"]], gen_args)) {
        r8_fail(
          "s3_method_formals",
          method = m,
          package = existing[["package"]],
          formals = gen_args
        )
      }
      if (isTRUE(p[["closed"]])) {
        r8_fail(
          "s3_method_boundary",
          method = m,
          package = existing[["package"]]
        )
      }
    }
    dispatch <- check_dispatch(
      tm[["dispatch"]],
      p[["names"]],
      paste0(qname, "@", m),
      replacement = endsWith(m, "<-")
    )
    if (!is.null(existing)) {
      if (!identical(dispatch, p[["names"]][[1L]])) {
        r8_fail(
          "s3_method_dispatch",
          m = m,
          package = existing[["package"]]
        )
      }
      check_mapped_method(tm, m, existing[["package"]])
      generics[[m]] <- existing[["fn"]]
    } else {
      if (!is.null(tm[["default_impl"]])) {
        check_method_defaults(
          tm[["default_impl"]],
          p[["names"]],
          paste0(qname, "@", m),
          p[["names"]][!vapply(p[["types"]], is.null, NA)]
        )
      }
    }
    method_ir <- list(
      name = m,
      description = tm[["description"]],
      params = params_ir(
        p,
        dispatch,
        paste0(qname, "@", m),
        paste0("/methods/", length(methods_ir), "/params")
      )
    )
    method_ir[["positional"]] <- p[["positional"]]
    method_ir[["return_type"]] <- tm[["return_type"]]
    method_ir[["rules"]] <- tm[["rules"]]
    if (is.null(existing)) {
      generics[[m]] <- make_generic(
        qname,
        m,
        with_stored_defaults(p),
        dispatch,
        tm[["return_type"]],
        rules = length(tm[["rules"]]) > 0L
      )
    }
    if (tm[["stochastic"]]) {
      method_ir[["stochastic"]] <- TRUE
    }
    if (!is.null(tm[["default_impl"]])) {
      method_ir[["has_default_impl"]] <- TRUE
    }
    methods_ir[[length(methods_ir) + 1L]] <- method_ir
  }
  ir <- list(name = name, description = description, methods = methods_ir)
  if (length(required_fields) > 0L) {
    check_members(required_fields, "required_fields", qname)
    ir[["required_fields"]] <- type_result(
      r8_required_fields(required_fields, qname)
    )
  }
  if (!is.null(tag)) {
    ir[["tag"]] <- tag
  }
  trait <- structure(
    list(
      name = qname,
      ir = ir,
      generics = generics,
      defaults = Filter(
        Negate(is.null),
        lapply(methods, function(tm) tm[["default_impl"]])
      )
    ),
    class = "r8_trait"
  )
  trait
} # /R8::build_trait


# %% check_mapped_method ----
#' Refuse what a trait method that maps an existing generic does not use
#'
#' R calls the existing generic, with its own formals, and each method with
#' its own defaults, so such a method's parameters are names, without types
#' and defaults, and it declares no return type.
#'
#' @param tm An `r8_trait_method`.
#' @param method Character: Its name.
#' @param package Character: The existing generic's package.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
check_mapped_method <- function(tm, method, package) {
  p <- tm[["params"]]
  typed <- !vapply(p[["types"]], is.null, logical(1))
  given <- typed | nzchar(p[["texts"]])
  if (!any(given) && is.null(tm[["return_type"]])) {
    return(invisible(NULL))
  }
  i <- match(TRUE, given)
  r8_fail(
    "s3_method_typed",
    method = method,
    package = package,
    param = if (!is.na(i)) p[["names"]][[i]],
    typed = !is.na(i) && typed[[i]]
  )
} # /R8::check_mapped_method


# %% register_trait ----
#' Check a trait's declaration and register it, with its defaults
#'
#' @param trait A trait object.
#' @param namespace Character: Its namespace.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
register_trait <- function(trait, namespace) {
  t <- unclass(trait)
  if (!is.null(t[["record"]])) {
    register_records(list(t[["record"]]))
  } else {
    unwrap(r8_declare_trait(t[["ir"]], namespace, t[["name"]]))
  }
  keep_trait(trait)
} # /R8::register_trait


# %% keep_trait ----
#' Keep a registered trait, its default implementations, and the S3 methods
#' that follow its declaration
#'
#' @param trait A trait object, whose declaration the registry holds.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
keep_trait <- function(trait) {
  t <- unclass(trait)
  assign(t[["name"]], trait, envir = .r8_traits)
  for (m in names(t[["generics"]])) {
    put_default(t[["name"]], m, t[["defaults"]][[m]])
    if (!inherits(t[["generics"]][[m]], "r8_generic")) {
      # The S3 methods of the classes whose impls omit the method follow the
      # trait's declaration.
      for (type_name in r8_impl_types(t[["name"]], m, FALSE)) {
        fn <- omitted_method(t, m, type_name)
        register_class_method(t, m, type_name, fn)
      }
    }
  }
  invisible(NULL)
} # /R8::keep_trait


# %% bind_trait ----
#' Bind in R what the core declares of a trait
#'
#' A method that maps an existing generic takes that function, and every other
#' method a new generic (`make_generic()`), which dispatches as the core gives.
#' spec: R8/class-system#traits-equality-and-conformance-in-r
#'
#' @param methods Named list: For each method, what `trait_call()` observes: its
#'   `method` and `existing`.
#' @param declared List: What `r8_new_trait()` or `r8_new_generic()` gives, the
#'   methods in the same order.
#'
#' @return The trait object, which R keeps (`keep_trait()`), with its
#'   declaration record.
#'
#' @keywords internal
#' @noRd
bind_trait <- function(methods, declared) {
  qname <- declared[["qname"]]
  generics <- list()
  defaults <- list()
  for (i in seq_along(methods)) {
    m <- names(methods)[[i]]
    tm <- methods[[i]][["method"]]
    generics[[m]] <- if (declared[["mapped"]][[i]]) {
      methods[[i]][["existing"]][["fn"]]
    } else {
      make_generic(
        qname,
        m,
        with_stored_defaults(tm[["params"]]),
        declared[["dispatch"]][[i]],
        tm[["return_type"]],
        rules = length(tm[["rules"]]) > 0L
      )
    }
    defaults[[m]] <- tm[["default_impl"]]
  }
  trait <- structure(
    list(
      name = qname,
      generics = generics,
      defaults = defaults,
      record = r8_trait_record(qname)
    ),
    class = "r8_trait"
  )
  keep_trait(trait)
  trait
} # /R8::bind_trait


# %% @.r8_trait ----
#' @rdname new_trait
#' @param object A trait object.
#' @export
`@.r8_trait` <- function(object, name) {
  name <- as.character(substitute(name))
  g <- unclass(object)[["generics"]][[name]]
  if (is.null(g)) {
    r8_fail(
      "unknown_trait_method",
      name = name,
      fact = unclass(object)[["name"]]
    )
  }
  g
} # /R8::@.r8_trait


# %% impl ----
#' Implement a trait for a type
#'
#' Defines a trait's methods for a type, or for a tuple of types when its
#' methods dispatch on several arguments; a method the impl omits takes the
#' trait's default implementation. Rust's orphan rule applies: an impl outside
#' the trait's namespace names a type of its own namespace, with only types
#' before it. Implementing the same trait for the same types again replaces the
#' impl; an impl that another namespace declares is refused.
#'
#' @param trait A trait object.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param target For a trait whose methods dispatch on one argument: what the
#'   trait is implemented for, an R8 type object or a class ([host_class()]).
#' @param methods Named list: One function per method, or [impl_method()] for
#'   a method with its own return type.
#' @param tag_value Optional Character: The value of the trait's tag member
#'   for this type; defaults to the type's name.
#' @param targets For a trait whose methods dispatch on several arguments: a
#'   named list of R8 type objects or classes, by the dispatched arguments that
#'   the impl specializes, such as `list(x = A, y = B)` or `list(y = B)`. An
#'   impl takes `target` or `targets`, as the trait's dispatch decides.
#'
#' @return `NULL`, invisibly.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Describe <- new_trait("Describe", methods = list(describe = trait_method(params(x))))
#' Point <- new_struct("Point", fields = list(x = type_double(), y = type_double()))
#' impl(Describe, target = Point, methods = list(describe = function(x) sprintf("(%g, %g)", x$x, x$y)))
#' describe <- Describe@describe
#' describe(Point(x = 1, y = 2))
#' Join <- new_trait("Join", methods = list(
#'   join = trait_method(params(x, y), dispatch = c("x", "y"))
#' ))
#' impl(Join, targets = list(x = Point, y = Point), methods = list(
#'   join = function(x, y) Point(x = x$x + y$x, y = x$y + y$y)
#' ))
#' options(op)
#'
#' @export
impl <- function(
  trait,
  ...,
  target = NULL,
  methods = list(),
  tag_value = NULL,
  targets = NULL
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (!inherits(trait, "r8_trait") || inherits(trait, "r8_generic")) {
    refuse_argument("trait", trait, "trait")
  }
  t <- unclass(trait)
  # A trait without methods, as R8's `Table`, dispatches on one position.
  declared <- trait_ir(t)[["methods"]]
  dispatch <- if (inherits(trait, "r8_from_trait") || length(declared) == 0L) {
    "x"
  } else {
    dispatch_names(declared[[1L]][["params"]])
  }
  if (length(dispatch) > 1L) {
    keys <- names(targets)
    if (
      !is.null(target) ||
        !is.list(targets) ||
        is.object(targets) ||
        length(targets) == 0L ||
        is.null(keys) ||
        anyNA(keys) ||
        !all(nzchar(keys))
    ) {
      if (!is.null(target)) {
        r8_fail(
          "impl_target_for_several",
          name = t[["name"]],
          dispatch = dispatch
        )
      }
      r8_fail("impl_targets_invalid", name = t[["name"]], dispatch = dispatch)
    }
    return(impl_declare(trait, targets, methods, tag_value, parent.frame()))
  }
  if (!is.null(targets)) {
    r8_fail("impl_targets_for_one", name = t[["name"]], dispatch = dispatch)
  }
  if (!is_position(target)) {
    r8_fail("impl_target_invalid", name = t[["name"]], dispatch = dispatch)
  }
  impl_declare(trait, target, methods, tag_value, parent.frame())
} # /R8::impl


# %% impl_method ----
#' Declare a method of an impl with its own return type
#'
#' In the `methods` of [impl()], a function with the type of the value it
#' returns, which fits the return type of the trait's method:
#' `impl(Train, target = GLMNET, methods = list(train = impl_method(fn,
#' return_type = GLMNETModel)))`, where `train` is declared with
#' `return_type = type_subtype(Model)`. The same type fits; a struct, or
#' `type_subtype()` of it, fits `type_subtype()` of a struct it extends; a type with an
#' impl of the trait fits `type_dyn()` of it; and a type that
#' admits no absent value fits the same type that admits one, as `type_double()`
#' fits `type_double(na = TRUE)`. A constraint narrows nothing:
#' `type_double(min = 0)` fits
#' `type_double(min = 0)` only. `implement(generic, Type, return_type = T) <-
#' fn` declares the same for a generic.
#'
#' @param fn Function: The method.
#' @param return_type An `r8_field_type` or an R8 type: The type of the value
#'   it returns.
#'
#' @return An `r8_impl_method`.
#'
#' @seealso [impl()], [implement<-].
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Model <- new_struct("Model", fields = list(rss = type_double()))
#' LinearModel <- new_struct("LinearModel", extends = Model)
#' Linear <- new_struct("Linear")
#' Train <- new_trait("Train", methods = list(
#'   train = trait_method(params(spec, y), return_type = type_subtype(Model))
#' ))
#' impl(Train, target = Linear, methods = list(
#'   train = impl_method(
#'     function(spec, y) LinearModel(rss = sum((y - mean(y))^2)),
#'     return_type = LinearModel
#'   )
#' ))
#' Train@train(Linear(), c(1, 2, 3))
#' options(op)
#'
#' @export
impl_method <- function(fn, return_type) {
  if (!is.function(fn)) {
    refuse_argument("fn", fn, "function")
  }
  if (is.null(return_type)) {
    r8_fail("impl_method_without_return")
  }
  structure(
    list(fn = fn, return_type = return_type_ir(return_type, self = FALSE)),
    class = "r8_impl_method"
  )
} # /R8::impl_method


# %% impl_declare ----
#' Check, register, and record an impl
#'
#' @param trait A trait object.
#' @param type An R8 type object, or a list of them, by name or by position, one per
#'   dispatched argument the impl specializes.
#' @param methods Named list: One function or `impl_method()` per method.
#' @param tag_value Optional Character: The tag value.
#' @param env Environment: Where the impl is declared.
#' @param dispatch Optional Character: The dispatched arguments of the
#'   method declared, which name the positions of `type`; by default those of
#'   the trait's first method.
#' @param merge Logical: If `TRUE`, the impl keeps the methods that an earlier
#'   declaration of the same trait and positions in the same namespace gave
#'   it, so that `implement()` declares one method of an impl at a time; if
#'   `FALSE`, `methods` are the impl's methods.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
impl_declare <- function(
  trait,
  type,
  methods,
  tag_value,
  env,
  dispatch = NULL,
  merge = FALSE
) {
  if (!inherits(trait, "r8_trait")) {
    refuse_argument("trait", trait, "trait")
  }
  t <- unclass(trait)
  from <- inherits(trait, "r8_from_trait")
  # The dispatched arguments of the method declared, or else of the trait's
  # first method; a trait without methods dispatches on one position.
  declared <- trait_ir(t)[["methods"]]
  dispatch <- dispatch %||%
    if (from || length(declared) == 0L) {
      "x"
    } else {
      dispatch_names(declared[[1L]][["params"]])
    }
  types <- if (is_position(type)) {
    list(type)
  } else if (is.list(type) && !is.object(type)) {
    type
  } else {
    r8_fail(
      "impl_type_invalid",
      name = t[["name"]],
      dispatch = dispatch
    )
  }
  positions <- impl_tuple(types, dispatch, t[["name"]])
  type_name <- tuple_key(positions)
  # The source of a conversion is a type of the impl's key.
  key <- r8_impl_key(
    t[["name"]],
    c(attr(positions, "ir"), if (from) list(t[["source_ir"]]))
  )
  namespace <- declaring_namespace(env)
  claim_namespace(namespace, declaring_package(env))
  source <- if (from) t[["source"]] else ""
  source_type <- from && identical(t[["source_ir"]][["kind"]], "named")
  check_members(methods, "methods", NULL, "impl")
  typed <- vapply(methods, inherits, logical(1), "r8_impl_method")
  return_types <- lapply(methods[typed], function(m) m[["return_type"]])
  fns <- methods
  fns[typed] <- lapply(methods[typed], function(m) m[["fn"]])
  prior <- .r8_impl_methods[[key]]
  if (merge && identical(prior[["namespace"]], namespace)) {
    kept <- setdiff(names(prior[["fns"]]), names(fns))
    fns <- c(prior[["fns"]][kept], fns)
    kept_types <- intersect(kept, names(prior[["return_types"]]))
    return_types <- c(prior[["return_types"]][kept_types], return_types)
  }
  methods_ir <- trait_ir(t)[["methods"]]
  declared <- vapply(
    methods_ir,
    function(m) m[["name"]],
    character(1)
  )
  unknown <- setdiff(names(fns), declared)
  if (length(unknown) > 0L) {
    r8_fail(
      "unknown_impl_method",
      unknown = unknown,
      name = t[["name"]]
    )
  }
  adopted <- character()
  if (length(positions) == 1L && is_host_key(positions[[1L]])) {
    adopted <- host_methods(t, host_key_class(positions[[1L]]), fns)
  }
  for (m in names(fns)) {
    method_ir <- methods_ir[[match(m, declared)]]
    params_ir <- method_ir[["params"]]
    params <- method_formal_names(method_ir)
    label <- if (isTRUE(trait_ir(t)[["generic"]])) {
      m
    } else {
      paste0(t[["name"]], "@", m)
    }
    check_method_formals(fns[[m]], params, label)
    # A trait method that maps an S3 generic is called by R, which applies
    # the method's own defaults.
    mapped <- t[["generics"]][[m]]
    if (is.null(mapped) || inherits(mapped, "r8_generic")) {
      typed <- vapply(
        params_ir,
        function(p) is.list(p) && !is.null(p[["type"]]),
        NA
      )
      check_method_defaults(
        fns[[m]],
        params,
        label,
        param_names(params_ir)[typed]
      )
    }
  }
  for (m in declared) {
    has_default_impl <- isTRUE(Filter(
      function(x) x[["name"]] == m,
      methods_ir
    )[[1L]][["has_default_impl"]])
    if (is.null(fns[[m]]) && !has_default_impl && !m %in% adopted) {
      r8_fail(
        "impl_method_missing",
        name = t[["name"]],
        type_name = type_name,
        m = m
      )
    }
  }
  ir <- c(
    list(`trait` = t[["name"]]),
    tuple_ir(positions),
    list(
      methods = lapply(union(names(fns), adopted), function(m) {
        if (is.null(return_types[[m]])) {
          m
        } else {
          list(name = m, return_type = return_types[[m]])
        }
      })
    )
  )
  if (length(ir[["type_args"]]) == 0L) {
    ir[["type_args"]] <- NULL
  }
  if (!is.null(tag_value)) {
    ir[["tag_value"]] <- tag_value
  }
  if (inherits(trait, "r8_from_trait")) {
    # The source is an R8 type or a host class.
    ir[["type_args"]] <- list(t[["source_ir"]])
    if (source_type && type_name %in% ancestry(source)[["ancestors"]]) {
      r8_fail(
        "from_reserved",
        source = t[["source"]],
        type_name = type_name
      )
    }
  }
  # The entry names its trait, which registers before the impl.
  entry <- list(
    kind = "impl",
    trait_name = t[["name"]],
    key = key,
    type_name = type_name,
    fns = fns,
    record = r8_impl_record(ir, namespace),
    namespace = namespace
  )
  if (inherits(trait, "r8_from_trait")) {
    entry[["source"]] <- t[["source"]]
    if (identical(t[["source_ir"]][["system"]], "s4")) {
      entry[["s4_classes"]] <- list(t[["source_ir"]])
    }
  }
  if (length(adopted) > 0L) {
    entry[["adopted"]] <- adopted
  }
  s4 <- Filter(
    function(p) identical(p[["system"]], "s4"),
    attr(positions, "ir")
  )
  if (length(s4) > 0L) {
    entry[["s4_classes"]] <- c(entry[["s4_classes"]], s4)
  }
  register_impl(entry)
  record_declaration(env, entry)
  held <- list(namespace = namespace, fns = fns, return_types = return_types)
  assign(key, held, envir = .r8_impl_methods)
  invisible(NULL)
} # /R8::impl_declare


# %% register_impl ----
#' Register an impl: its R methods for dispatch and its declaration
#'
#' @param entry List: `trait_name`, `key`, `type_name`, `fns`, `record`, and
#'   `namespace`.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
register_impl <- function(entry) {
  check_trait_registered(
    entry[["trait_name"]],
    r8_namespace_owner(entry[["namespace"]])
  )
  for (p in entry[["s4_classes"]]) {
    check_s4_class(p[["class"]], p[["package"]])
  }
  # The registry checks the impl first, so a refused impl leaves the R
  # functions of the impls as they were.
  register_records(list(entry[["record"]]))
  if (!is.null(entry[["source"]])) {
    put_impl("R8::From", entry[["key"]], entry[["fns"]])
    return(invisible(NULL))
  }
  t <- unclass(.r8_traits[[entry[["trait_name"]]]])
  fns <- entry[["fns"]]
  type_name <- entry[["type_name"]]
  # A method of an existing generic that the host class already has.
  for (m in entry[["adopted"]]) {
    class <- host_key_class(type_name)
    fns[[m]] <- existing_method(t[["generics"]][[m]], m, class)
    if (is.null(fns[[m]])) {
      r8_fail(
        "host_method_missing",
        class_name = class,
        method = m,
        trait_name = t[["name"]]
      )
    }
  }
  install_impl(t, entry[["key"]], type_name, fns, entry[["adopted"]])
} # /R8::register_impl


# %% omitted_method ----
#' The S3 method of a class whose impl omits a method of its trait
#'
#' An S3 class is a name alone, which the classes of several packages may have:
#' the method of another impl on a class of the name, where one defines it, is
#' the S3 method; of several, the one registered last stays, as in S3.
#' Otherwise it is the trait's default implementation, since
#' `UseMethod()` would call the method of an ancestor or of an earlier
#' declaration of the impl. Without a default, which a trait declared again may
#' leave out, the S3 method refuses the call as the trait's own dispatch does
#' (`missing_method()`).
#'
#' @param t List: The trait, unclassed.
#' @param m Character: The method.
#' @param type_name Character: The position, for the S3 class.
#'
#' @return Function, stamped with its provider.
#'
#' @keywords internal
#' @noRd
omitted_method <- function(t, m, type_name) {
  fn <- NULL
  keys <- r8_impls_defining(t[["name"]], m, type_name)
  if (length(keys) > 0L) {
    registered <- utils::getS3method(
      m,
      host_key_class(type_name),
      optional = TRUE,
      envir = s3_envir(t[["generics"]][[m]])
    )
    provider <- attr(registered, "r8_provider") %||% ""
    held <- match(provider[3L], keys, length(keys))
    fn <- .r8_impls[[keys[[held]]]][[m]]
  }
  fn %||% default_impl(t[["name"]], m) %||% missing_method(t, m)
} # /R8::omitted_method


# %% install_impl ----
#' Record an impl's functions and register its S3 methods
#'
#' A method that maps an S3 generic is the S3 method for the class: the
#' impl's function, or that of a method it omits (`omitted_method()`).
#'
#' @param t List: The trait, unclassed.
#' @param key Character: The impl's key.
#' @param type_name Character: The position, for the S3 class.
#' @param fns Named list: The impl's functions.
#' @param adopted Character: The methods that the class already has, which
#'   stay as they are registered.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
install_impl <- function(t, key, type_name, fns, adopted = character()) {
  generics <- t[["generics"]]
  fns <- put_impl(t[["name"]], key, fns, names(generics))
  for (m in setdiff(names(generics), adopted)) {
    if (!inherits(generics[[m]], "r8_generic")) {
      fn <- fns[[m]] %||% omitted_method(t, m, type_name)
      register_class_method(t, m, type_name, fn)
    }
  }
  invisible(NULL)
} # /R8::install_impl


# %% missing_method ----
#' The S3 method of a class whose impl omits a method without a default
#'
#' Finds the impl as a generic of R8 does, which refuses the call
#' (`method_missing`).
#'
#' @param t List: The trait, unclassed.
#' @param m Character: The method.
#'
#' @return Function, stamped as the trait's default implementation.
#'
#' @keywords internal
#' @noRd
missing_method <- function(t, m) {
  first <- as.name(method_formal_names(trait_method_ir(t, m))[[1L]])
  fn <- as.function(
    c(
      stats::setNames(rep(list(quote(expr = )), 2L), c(first, "...")),
      bquote(r8_find_impl(.(t[["name"]]), .(m), list(.(first)))(.(first), ...))
    ),
    envir = asNamespace("R8")
  )
  attr(fn, "r8_provider") <- c(t[["name"]], m, "")
  fn
} # /R8::missing_method


# %% register_class_method ----
#' Register the S3 method of a trait method that maps an S3 generic
#'
#' @param t List: The trait, unclassed.
#' @param m Character: The method.
#' @param key Character: The key of the position (`tuple_key()`).
#' @param fn Function: The impl, or the trait's default implementation, stamped
#'   with its provider (`put_impl()`).
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
register_class_method <- function(t, m, key, fn) {
  # An S3 method is registered for the class itself; a host class's key
  # holds the name in double quotes.
  s3_class <- if (is_host_key(key)) host_key_class(key) else key
  # `existing_method()` reads the provider from the registered method, so a
  # wrapper of the impl carries it as the impl does.
  provider <- attr(fn, "r8_provider")
  s4 <- is_host_key(key) && r8_has_s4_impl(t[["name"]], key)
  fn <- if (s4) s4_class_method(t, m, key) else class_method(t, m, key, fn)
  attr(fn, "r8_provider") <- provider
  register_class_s3(m, s3_class, fn, envir = s3_envir(t[["generics"]][[m]]))
  invisible(NULL)
} # /R8::register_class_method


# %% class_method ----
#' The S3 method that calls the function of an impl
#'
#' @param t,m,key,fn As `register_class_method()` takes them.
#'
#' @return Function.
#'
#' @keywords internal
#' @noRd
class_method <- function(t, m, key, fn) {
  if (identical(t[["name"]], "R8::Print")) {
    fn <- print_method(fn)
  } else if (identical(t[["name"]], "R8::Display")) {
    fn <- if (identical(m, "format_line")) {
      line_method(fn)
    } else {
      display_method(fn)
    }
  } else if (endsWith(m, "<-")) {
    fn <- replacement_method(fn, paste(t[["name"]], m, sep = "|"))
  }
  if (!is_host_key(key) && !t[["name"]] %in% c("R8::Print", "R8::Display")) {
    fn <- checked_s3_method(fn)
  }
  fn
} # /R8::class_method


# %% s4_class_method ----
#' The S3 method of the name of an S4 class that a trait has an impl on
#'
#' S3 dispatch reads the name of a class alone. The method reads the package
#' that defines the object's class of the name, and calls the impl that the core
#' selects for that class alone (`class_impl_method()`), else R's next method,
#' as a session without the impl does.
#'
#' @param t,m,key As `register_class_method()` takes them.
#'
#' @return Function.
#'
#' @keywords internal
#' @noRd
s4_class_method <- function(t, m, key) {
  first <- as.name(method_formal_names(trait_method_ir(t, m))[[1L]])
  env <- new.env(parent = asNamespace("R8"))
  assign("find", function(x) class_impl_method(t, m, key, x), envir = env)
  as.function(
    c(
      stats::setNames(rep(list(quote(expr = )), 2L), c(first, "...")),
      bquote({
        fn <- find(.(first))
        if (is.null(fn)) NextMethod() else fn(.(first), ...)
      })
    ),
    envir = env
  )
} # /R8::s4_class_method


# %% class_impl_method ----
#' The method of the impl on the class of an object that S3 names
#'
#' @param t,m,key As `register_class_method()` takes them.
#' @param x The object.
#'
#' @return Function, or `NULL` where no impl applies.
#'
#' @keywords internal
#' @noRd
class_impl_method <- function(t, m, key, x) {
  class <- host_key_class(key)
  classes <- dispatch_facts(x)
  at <- match(class, classes)
  if (is.na(at)) {
    return(NULL)
  }
  package <- attr(classes, "package", exact = TRUE)[at] %||% ""
  chain <- structure(class, package = package)
  found <- unwrap(r8_resolve(t[["name"]], m, NA_character_, list(chain)))
  if (is.null(found)) {
    return(NULL)
  }
  fn <- provider_fn(t[["name"]], m, found[["provider"]]) %||%
    missing_method(t, m)
  class_method(t, m, key, fn)
} # /R8::class_impl_method


# %% trait_method_ir ----
#' The declaration of a method of a trait
#'
#' @param t List: The trait, unclassed.
#' @param m Character: The method.
#'
#' @return List: The method's IR.
#'
#' @keywords internal
#' @noRd
trait_method_ir <- function(t, m) {
  Filter(
    function(d) identical(d[["name"]], m),
    trait_ir(t)[["methods"]]
  )[[1L]]
} # /R8::trait_method_ir


# %% check_s4_class ----
#' Check that a package defines an S4 class
#'
#' Checks `host_class(class, package = , system = "s4")` when the package's
#' namespace is loaded: at the impl's declaration, and in `r8register()`
#' at the declaring package's load.
#'
#' @param class Character: The class name.
#' @param package Character: The package.
#'
#' @return `NULL`, invisibly; a package that defines no S4 class of the name,
#'   or defines it as an S3 class registered with S4, raises
#'   `r8_declaration_error`.
#'
#' @keywords internal
#' @noRd
check_s4_class <- function(class, package) {
  if (!isNamespaceLoaded(package)) {
    return(invisible(NULL))
  }
  def <- methods::getClassDef(structure(class, package = package))
  if (
    is.null(def) ||
      !identical(def@package, package) ||
      methods::extends(def, "oldClass")
  ) {
    r8_fail(
      "host_class_s4_unknown",
      package = package,
      x_class = class
    )
  }
  invisible(NULL)
} # /R8::check_s4_class


# %% existing_method ----
#' The method of an existing generic for exactly a class, outside R8
#'
#' @param generic Function: An S3 generic of another package.
#' @param method Character: Its name.
#' @param class Character: The class.
#'
#' @return Function, or `NULL` when the class has no such method or R8
#'   registered it.
#'
#' @keywords internal
#' @noRd
existing_method <- function(generic, method, class) {
  fn <- utils::getS3method(
    method,
    class,
    optional = TRUE,
    envir = s3_envir(generic)
  )
  if (is.null(fn) || !is.null(attr(fn, "r8_provider"))) NULL else fn
} # /R8::existing_method


# %% host_methods ----
#' The methods of an impl on a host class that the class already has
#'
#' A trait method that maps an existing S3 generic, for a class that already
#' has a method of that generic outside R8, takes that method: the impl
#' omits it, and supplying one raises `r8_declaration_error`, since
#' registering it would replace another package's method for every caller.
#' A trait method that maps an S4 generic is not implemented for host
#' classes.
#'
#' @param t List: The unclassed trait.
#' @param class Character: The host class.
#' @param fns Named list: The impl's functions.
#'
#' @return Character: The names of the methods the class already has.
#'
#' @keywords internal
#' @noRd
host_methods <- function(t, class, fns) {
  adopted <- character()
  for (m in names(t[["generics"]])) {
    generic <- t[["generics"]][[m]]
    if (inherits(generic, "r8_generic")) {
      next
    }
    if (is_s4_generic(generic)) {
      r8_fail(
        "host_method_s4",
        m = m,
        name = t[["name"]]
      )
    }
    existing <- existing_method(generic, m, class)
    if (is.null(existing)) {
      next
    }
    if (!is.null(fns[[m]])) {
      env <- environment(existing)
      r8_fail(
        "host_method_exists",
        class_name = class,
        method = m,
        package = if (!is.null(env)) environmentName(topenv(env)),
        trait_name = t[["name"]]
      )
    }
    adopted <- c(adopted, m)
  }
  adopted
} # /R8::host_methods


# %% with_record ----
#' Register a trait and keep its declaration as a record
#'
#' @param trait A trait object holding its declaration as R lists.
#' @param namespace Character: Its namespace.
#'
#' @return The trait object, holding its declaration record in place of the
#'   lists.
#'
#' @keywords internal
#' @noRd
with_record <- function(trait, namespace) {
  register_trait(trait, namespace)
  t <- unclass(trait)
  t[["record"]] <- r8_trait_record(t[["name"]])
  t[["ir"]] <- NULL
  structure(t, class = class(trait))
} # /R8::with_record


# %% registered_trait ----
#' The trait of a name that the registry holds
#'
#' R's table also holds the traits that `begin_code()` set aside.
#'
#' @param qname Character: The qualified name.
#'
#' @return The trait object, or `NULL`.
#'
#' @keywords internal
#' @noRd
registered_trait <- function(qname) {
  if (r8_trait_registered(qname)) .r8_traits[[qname]]
} # /R8::registered_trait


# %% trait_ir ----
#' The declaration of a registered trait
#'
#' @param trait A trait object, or its unclassed list.
#'
#' @return List: The declaration, in the form the declaration functions build,
#'   from the registry.
#'
#' @keywords internal
#' @noRd
trait_ir <- function(trait) {
  r8_trait_ir(unclass(trait)[["name"]])
} # /R8::trait_ir


# %% trait_text ----
#' The text of a trait
#'
#' @param x A trait object.
#'
#' @return An `r8_text`, which the binding composes (`r8_trait_text()`): the
#'   header, then each method's call with its defaults, a row for each
#'   parameter, and its return type.
#'
#' @keywords internal
#' @noRd
trait_text <- function(x) {
  t <- unclass(x)
  new_r8_text(r8_trait_text(
    t[["name"]],
    lapply(t[["generics"]], function(g) {
      if (is.function(g)) formal_defaults(g) else character()
    }),
    as.integer(getOption("width", 80L))
  ))
} # /R8::trait_text


# %% format.r8_trait ----
#' Print a trait object
#'
#' `format()` gives the lines of a trait's text, its methods with their
#' parameters and return types, and `print()` writes them, in the output type
#' of the text of values.
#'
#' @param x A trait object.
#' @param ... Passed to [format.r8_text()]: `output_type` and `theme`.
#'
#' @return `format()`: Character, the lines. `print()`: `x`, invisibly.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Perimeter <- new_trait("Perimeter", methods = list(
#'   perimeter = trait_method(params(x), return_type = type_double())
#' ))
#' print(Perimeter)
#' format(Perimeter, output_type = "plain")
#' options(op)
#'
#' @export
format.r8_trait <- function(x, ...) {
  format(trait_text(x), ...)
} # /R8::format.r8_trait


# %% print.r8_trait ----
#' @rdname format.r8_trait
#' @export
print.r8_trait <- function(x, ...) {
  print(trait_text(x), ...)
  invisible(x)
} # /R8::print.r8_trait
