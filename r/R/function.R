# function.R
# ::R8::
# 2026- EDG rtemis.org

# Typed functions: a function whose formals declare the types of its parameters,
# registered under a qualified name, which checks its arguments and its result in
# its own frame.

# %% new_function ----
#' Declare a typed function
#'
#' `new_function()` declares a function whose parameters have types. The types are
#' written in the function's own formals, with [arg()], such as
#' `n = arg(type_integer(min = 1L), 10L)`, and each call checks and converts its
#' arguments before the body runs, as a typed generic's call does ([generic()]). The
#' function is registered under its name in the declaring package's namespace, as a
#' type is.
#'
#' The body runs in the function's own frame, so `substitute()`, `match.call()`,
#' `sys.call()`, `parent.frame()`, `missing()`, and `on.exit()` mean what they mean in
#' a plain function. With `return_type`, each `return()` of the body, and its last
#' value, pass the check of the result; a `return()` in a function defined in the body
#' belongs to that function. A `return()` in an expression that another function
#' takes and evaluates in a frame of its own belongs to that frame, as in `local()`,
#' `with()`, `within()`, `evalq()`, `expression()`, `%do%`, and `%dopar%`, whose
#' expressions no check reads. In the expression of any other such function, a
#' `return()` is checked as the function's own. A use of `return` other than in a
#' call `return(value)`, such as `do.call(return, list(x))`, and one in a parameter's
#' default, leave the function past the check and are refused at the declaration
#' (`function_return_unchecked`).
#'
#' With `return_type` or `ensures`, a body that calls `UseMethod()`, as an S3
#' generic such as `t.test()` does, is refused (`function_body_dispatches`), since
#' the method returns to the function's caller, past that check; an S4 generic is refused with
#' or without them. A function that calls the generic takes its place:
#' `function(x, ...) stats::t.test(x, ...)`.
#'
#' @section Rules:
#' `rules` hold over the typed parameters, which a rule reads by name: `rule(lo <=
#' hi)`. They are checked once each argument satisfies its type. A rule that reads a
#' parameter holds where its argument is `NULL`, as a default that the function
#' decides gives it, or the missing value of an option.
#'
#' @section Guarantees:
#' `ensures` states what the function's value satisfies for its arguments, as rules
#' that read the typed parameters by name and the value as `.result`:
#' `rule(.result >= lo)`. A parameter's name reads the argument as the call gave it,
#' whatever the body does to it. A function with guarantees has a `return_type`.
#'
#' A call checks them once the value satisfies `return_type`, and refuses a value
#' that violates one (`guarantee_violation`). A guarantee that no value of the
#' function can satisfy for the arguments given is refused before the body runs.
#'
#' A guarantee without an answer refuses (`guarantee_error`, as one whose evaluation
#' fails), where a rule holds: `rule(.result <= hi)` refuses a call whose `hi` is
#' `NA`. An element of the value without an answer does too, unless another element
#' decides the `all()` or the `any()`: `rule(all(.result, .x >= 0))` refuses a value
#' with an `NA`, and `rule(all(.result, is.na(.x) | .x >= 0))` admits it. A value
#' with an element that violates the `all()` is a `guarantee_violation`, also where
#' other elements have no answer.
#'
#' Each call copies what the guarantees read of an argument, a column or a vector
#' whole, before the body runs: a guarantee over `nrow(x)` copies no column, and
#' one over `x$id` copies that column. Copies above half the memory limit of the
#' call (the setting `memory_limit`) are stated in a message, `memory_share`, of
#' class `r8_cost`.
#'
#' @section Typed and untyped parameters:
#' With `typed = "mixed"`, a parameter may have no type, and the function may take
#' `...`; a call checks the parameters that have types. With `typed = "strict"`,
#' every parameter has a type and there is no `...`, which the declaration checks.
#' `...` itself takes no type and no default (`params_dots_typed`).
#'
#' @section Declared again:
#' A name has one declaration, the last. A copy of a function whose declaration
#' another with other parameters, defaults, rules, or guarantees, or another
#' return type, has replaced is refused at its call (`function_declared_again`),
#' before its body runs; one that differs in its body and descriptions alone runs
#' its own body. A function without types and rules checks nothing at a call, so an
#' old copy of it runs as it is.
#'
#' @section A body in Rust:
#' A function of a package whose body is exactly [rust()], alone or after the
#' statement that refuses the entries of `...` (`if (...length() > 0L)
#' .refuse_dots(...)`), has its body in the
#' package's Rust code: a function marked `#[r8::function]` of the same name,
#' listed in `functions` of the package's `r8::exports!`. The declaration stays
#' the function's: its parameters, types, defaults, descriptions, rules,
#' guarantees, return type, help page, and [r8to_json_schema()]. Each call checks and converts the
#' arguments, evaluates every parameter, the default of an untyped parameter
#' written in R included, and passes the values to the Rust function in the
#' order of the parameters, `...` as a list, and `NULL` of a default that the
#' function decides as `None` of its `Option<T>`; the result is checked as an R
#' body's is. An error that the Rust
#' function returns is an `r8_compiled_error`. When the package loads, R8
#' compares the Rust function's signature with the declaration
#' ([r8rust_signature()] writes it).
#'
#' @section Outside R8:
#' The function given is plain R: `arg()` gives its default, or R's error for a
#' missing argument, and checks nothing.
#'
#' @param name Character: The function's name, an R8 name, under which it is
#'   registered.
#' @param fn Function: The function, whose formals declare the parameters. It
#'   takes [arg()] as a formal's default and [rust()] as the whole body. A bare
#'   call of either is refused where it finds a function of that name other than
#'   R8's (`word_ambiguous`): write `R8::arg()` or `R8::rust()`.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param rules List of [rule()]: The rules over the typed parameters. A rule
#'   that reads only parameters with constant defaults is checked against those
#'   defaults at the declaration (`default_violates_rule`).
#'   `r words_help("rules")`
#' @param ensures List of [rule()]: What the function's value, `.result`, satisfies
#'   for its arguments; empty for no guarantee.
#'   `r words_help("ensures")`
#' @param return_type Optional: The type of the value that the function returns: a
#'   field type, such as `type_double()`, or an R8 type.
#'   `r words_help("return_type")`
#' @param description Character: What the function does.
#' @param typed Character \{"mixed", "strict"\}: Whether every parameter has a type.
#' @param version Integer: The function's version, from 1. Raise it where equal
#'   arguments give another result, and not for a release of the package, a
#'   change of its speed, or another message.
#'
#' @return The function, of class `r8_function`, with the formals of `fn`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' clip <- new_function(
#'   "clip",
#'   function(x = arg(type_vec(type_double())), lo = arg(type_double()), hi = arg(type_double())) {
#'     pmin(pmax(x, lo), hi)
#'   },
#'   rules = list(order = rule(lo <= hi)),
#'   return_type = type_vec(type_double())
#' )
#' clip(c(-1, 0.5, 3), lo = 0, hi = 1)
#' try(clip(c(-1, 0.5, 3), lo = 1, hi = 0))
#' clip
#' options(op)
#'
#' @export
new_function <- function(
  name,
  fn,
  ...,
  rules = list(),
  ensures = list(),
  return_type = NULL,
  description = "",
  typed = "mixed",
  version = 1L
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  .Call(.r8_c_own_words, environment(), c("rules", "ensures", "return_type"))
  env <- declaring_env(parent.frame())
  declared <- unwrap_declared(r8_new_function(
    function_call(
      name,
      fn,
      rules,
      return_type,
      description,
      typed,
      env,
      version,
      ensures
    ),
    param_reader()
  ))
  qname <- declared[["qname"]]
  f <- make_function(
    qname,
    fn,
    with_stored_defaults(declared[["params"]]),
    rules = rules,
    return_type = return_type,
    rust = declared[["rust"]],
    digest = declared[["digest"]],
    ensures = ensures
  )
  record <- r8_function_record(qname)
  recorded <- record_declaration(
    env,
    list(
      kind = "function",
      record = record,
      namespace = declared[["namespace"]],
      name = qname,
      rust = declared[["rust"]]
    )
  )
  if (!recorded) {
    attr(f, "r8_record") <- record
  }
  f
} # /R8::new_function


# %% param_reader ----
#' The helpers that the reader of parameters in Rust calls
#'
#' Built at the first declaration of a session and kept: `lookup`, the functions
#' of names where the parameters are declared; `info`, what R8 holds of a
#' function (`function_info()`), kept by the name that calls it; `qualified`,
#' the function of `pkg::name`; `evaluate`, the value of an expression or the
#' message of its error; `matched`, `match.call()` or the message of its error;
#' `texts`, the text of each default; `type_object`, whether a name or
#' `pkg::name` gives a type; `finish`, a type with an S7 class as its host class
#' and an R8 type registered, or the condition raised; R8's [arg()]; and
#' base R's `c` and `-`, which a constant default calls. A helper that evaluates
#' the caller's code gives the condition of an interrupt, which ends the
#' reading: the reader calls it at the top level of R's evaluation, where an
#' interrupt that no handler takes would be an error.
#'
#' @return List, as `r8_read_params()` and `r8_new_function()` take it.
#'
#' @keywords internal
#' @noRd
param_reader <- function() {
  reader <- .r8_reader[["reader"]]
  if (!is.null(reader)) {
    return(reader)
  }
  failed <- function(cond) conditionMessage(cond)
  in_line <- function(cond, line) {
    cond[["call"]] <- line
    cond
  }
  reader <- list(
    lookup = function(names, env) {
      tryCatch(
        mget(
          names,
          envir = env,
          mode = "function",
          inherits = TRUE,
          ifnotfound = list(NULL)
        ),
        interrupt = identity
      )
    },
    info = function(f, name) {
      hit <- if (nzchar(name)) .r8_info[[name]]
      if (!is.null(hit) && identical(hit[["fn"]], f)) {
        return(hit)
      }
      info <- function_info(f)
      if (nzchar(name)) {
        .r8_info[[name]] <- info
      }
      info
    },
    qualified = function(e, env) {
      f <- tryCatch(
        eval(e, env),
        error = function(cond) NULL,
        interrupt = identity
      )
      if (is.function(f) || inherits(f, "interrupt")) f
    },
    evaluate = function(e, env) {
      tryCatch(list(eval(e, env)), error = failed, interrupt = identity)
    },
    # A constant of a workflow's body. A refusal of R8's is raised as it is,
    # with the line `line` of its step as its call.
    constant = function(e, env, line) {
      tryCatch(
        list(eval(e, env)),
        interrupt = identity,
        r8_error = function(e) in_line(e, line),
        error = failed
      )
    },
    condition = function(e, env, line) {
      tryCatch(
        list(rule_expr(e, env)),
        interrupt = identity,
        r8_error = function(e) in_line(e, line),
        error = failed
      )
    },
    matched = function(f, e, env) {
      tryCatch(as.list(match.call(f, e, envir = env))[-1L], error = failed)
    },
    texts = function(x) vapply(x, deparse1, "", collapse = "\n"),
    type_object = function(e, env) {
      x <- tryCatch(
        if (is.name(e)) {
          get0(as.character(e), envir = env)
        } else {
          eval(e, baseenv())
        },
        error = function(cond) NULL,
        interrupt = identity
      )
      if (inherits(x, "interrupt")) {
        return(x)
      }
      inherits(x, c("r8_type", "r8_field_type", "r8_trait"))
    },
    finish = function(type) {
      tryCatch(
        {
          if (inherits(type, S7_KINDS)) {
            type <- host_class(type)
          }
          if (inherits(type, "r8_type")) {
            ensure_registered(type)
          }
          list(type)
        },
        error = identity,
        interrupt = identity
      )
    },
    arg = arg,
    c = base::c,
    minus = base::`-`
  )
  .r8_reader[["reader"]] <- reader
  reader
} # /R8::param_reader


# %% function_info ----
#' What R8 holds of a function that a parameter's expression calls
#'
#' @param f Function.
#'
#' @return List: `fn`, `f`; `kind`, `"arg"` for [arg()], `"type"` for a type
#'   constructor, or `""`; and, for `arg()`, `formals`, its formals as a list.
#'
#' @keywords internal
#' @noRd
function_info <- function(f) {
  ns <- environment(arg)
  if (!is.function(f) || is.primitive(f) || !identical(environment(f), ns)) {
    return(list(fn = f, kind = ""))
  }
  if (is_arg(f)) {
    return(list(fn = f, kind = "arg", formals = as.list(formals(f))))
  }
  for (n in TYPE_CONSTRUCTORS) {
    if (identical(f, get(n, envir = ns, inherits = FALSE))) {
      return(list(fn = f, kind = "type"))
    }
  }
  list(fn = f, kind = "")
} # /R8::function_info


# The helpers that `param_reader()` builds once, and what `function_info()`
# gives of each function, by the name that calls it.
.r8_reader <- new.env(parent = emptyenv())
.r8_info <- new.env(parent = emptyenv())


# %% make_function ----
#' The closure of a typed function
#'
#' The closure has the formals of `fn`, with constant defaults in their stored
#' form, and its body: before it, the C routine `check`, which forces, checks, and
#' converts the typed arguments in the frame; with a return type, each `return()`
#' and the expression that gives the body's value pass through the C routine
#' `value` (`add_value_check()`, `result_check()`).
#'
#' With guarantees, the statement `.r8_kept <- .Call(keep, ...)` follows the
#' check, in the block of the body, and holds what the guarantees read of the
#' arguments, which a function or a formula that the body makes keeps with its
#' frame; the routine `ensured` takes the place of `value`, and checks the
#' guarantees over it. The block of the body stays the statement after the
#' check, which `companion()` replaces.
#'
#' Each routine takes `digest`, a constant of the body, and refuses the function
#' where the registered declaration of its name has another digest
#' (`function_declared_again`): the routines read the types, the rules, and the
#' guarantees from the registry, and the closure holds the defaults and the body
#' of its own declaration. An identical declaration, and one that differs in
#' descriptions or in the body alone, has the same digest, so the call runs the
#' closure's own body. A function without types and rules calls no routine and
#' is not refused. The attribute `r8_digest` holds the digest for a table
#' function, which checks the arguments of the calls itself.
#'
#' The routines take the frame as a closure made in it (`frame_closure()`), and a
#' typed function passes no dispatch cache. A body whose first statement refuses
#' the entries of `...` (`dots_guard()`) keeps it first, before the check.
#'
#' The closure's attribute `r8_prechecked` is the closure that receives checked
#' arguments, which the map of a table calls after R8 has checked the arguments
#' of a call (`call_typed_function()`): the same formals and body without the
#' routine `check`, with each value that the body gives passed through `value`,
#' or `ensured`, whatever its visibility.
#'
#' A function whose body is in Rust has the body of the C routine `native`,
#' which checks the arguments, calls the compiled body, and checks the result,
#' after the refusal of the entries of `...` where the function has one; the
#' closure's attribute `r8_body` is `"rust"`.
#'
#' @param qname Character: The qualified name.
#' @param fn Function: The function given.
#' @param p An `r8_params`: Its parameters.
#' @param rules List: Its rules, which the routine `check` checks after the
#'   arguments.
#' @param return_type Its return type, or `NULL`.
#' @param rust Logical: Whether the body is in Rust.
#' @param digest Character: The declaration's own digest, as `r8_new_function()`
#'   gives it.
#' @param ensures List: Its guarantees, which a function with a return type alone
#'   has.
#'
#' @return The closure, of class `r8_function`.
#'
#' @keywords internal
#' @noRd
make_function <- function(
  qname,
  fn,
  p,
  rules,
  return_type,
  rust,
  digest,
  ensures = list()
) {
  ns <- asNamespace("R8")
  # A function of R8 finds a routine by its name in its own namespace.
  own <- identical(environment(fn), ns)
  at <- function(name) {
    if (own) as.name(name) else call("$", ns, as.name(name))
  }
  key <- call("quote", as.name(qname))
  if (rust) {
    body <- as.call(list(
      quote(.Call),
      at(".r8_c_native"),
      frame_closure(),
      key,
      digest
    ))
    guard <- if (isTRUE(p[["closed"]])) dots_guard(fn)
    if (!is.null(guard)) {
      body <- call("{", guard, body)
    }
    out <- as.function(c(p[["formals"]], body), envir = environment(fn))
    return(structure(
      out,
      class = c("r8_function", "function"),
      r8_function = qname,
      r8_source = fn,
      r8_digest = digest,
      r8_body = "rust"
    ))
  }
  is_typed <- !vapply(p[["types"]], is.null, NA)
  ensured <- length(ensures) > 0L
  # The routine `check` registers the declaration that the function carries,
  # which `keep` and `value` read, and refuses another's before the body runs.
  typed <- any(is_typed) || length(rules) > 0L || !is.null(return_type)
  body <- body(fn)
  # The refusal of the entries of `...` stays the first statement, before the
  # check, so that it precedes the evaluation of every argument.
  guard <- if (isTRUE(p[["closed"]])) dots_guard(fn)
  if (!is.null(guard)) {
    body <- as.call(c(list(as.name("{")), as.list(body)[-c(1L, 2L)]))
  }
  # The body of the closure that receives checked arguments, whose caller
  # keeps the value and not its visibility.
  prechecked <- body
  if (!is.null(return_type)) {
    value <- if (ensured) {
      function(e) {
        as.call(list(
          quote(.Call),
          at(".r8_c_ensured"),
          key,
          digest,
          quote(.r8_kept),
          e
        ))
      }
    } else {
      function(e) as.call(list(quote(.Call), at(".r8_c_value"), key, digest, e))
    }
    checked <- result_check(fn, p[["names"]][is_typed], value)
    body <- add_value_check(
      add_return_checks(body, function(e) checked(e, final = FALSE)),
      function(e) checked(e, final = TRUE)
    )
    prechecked <- add_value_check(add_return_checks(prechecked, value), value)
  }
  if (ensured) {
    keep <- call(
      "<-",
      quote(.r8_kept),
      as.call(list(
        quote(.Call),
        at(".r8_c_keep"),
        frame_closure(),
        key,
        digest
      ))
    )
    body <- call("{", keep, body)
    prechecked <- call("{", keep, prechecked)
  }
  if (typed) {
    check <- as.call(list(
      quote(.Call),
      at(".r8_c_check"),
      frame_closure(),
      key,
      digest
    ))
    body <- call("{", check, body)
  }
  # Before the check, which evaluates the defaults of the typed parameters.
  if (!is.null(return_type) && names_tailcall(fn)) {
    body <- call("{", quote(on.exit(FALSE)), body)
    prechecked <- call("{", quote(on.exit(FALSE)), prechecked)
  }
  if (!is.null(guard)) {
    body <- call("{", guard, body)
    prechecked <- call("{", guard, prechecked)
  }
  out <- as.function(c(p[["formals"]], body), envir = environment(fn))
  structure(
    out,
    class = c("r8_function", "function"),
    r8_function = qname,
    r8_source = fn,
    r8_digest = digest,
    r8_prechecked = as.function(
      c(p[["formals"]], prechecked),
      envir = environment(fn)
    )
  )
} # /R8::make_function


# %% routine_called ----
#' The C routine that a call of `.Call()` in a generated body names
#'
#' @param e Object: An expression of a body that `make_function()` or
#'   `make_generic()` writes.
#'
#' @return Character: The routine's name in R8's namespace, such as
#'   `".r8_c_native"`, from its symbol or from `R8$name`; `""` for any other
#'   expression.
#'
#' @keywords internal
#' @noRd
routine_called <- function(e) {
  if (!is.call(e) || !identical(e[[1L]], quote(.Call))) {
    return("")
  }
  routine <- e[[2L]]
  as.character(if (is.call(routine)) routine[[3L]] else routine)
} # /R8::routine_called


# %% dots_guard ----
#' The statement of a function's body that refuses the entries of `...`
#'
#' The first statement of the body of `fn` where it is `if (...length() > 0L)
#' .refuse_dots(...)`, with `.refuse_dots()` bare or qualified by `R8::`, alone
#' or in braces, as every export of R8 with optional parameters begins.
#'
#' @param fn Function.
#'
#' @return The statement, or `NULL`.
#'
#' @keywords internal
#' @noRd
dots_guard <- function(fn) {
  b <- body(fn)
  if (!is.call(b) || !identical(b[[1L]], as.name("{")) || length(b) < 2L) {
    return(NULL)
  }
  first <- b[[2L]]
  if (
    !is.call(first) ||
      !identical(first[[1L]], as.name("if")) ||
      length(first) != 3L ||
      !identical(first[[2L]], quote(...length() > 0L))
  ) {
    return(NULL)
  }
  then <- first[[3L]]
  if (
    is.call(then) && identical(then[[1L]], as.name("{")) && length(then) == 2L
  ) {
    then <- then[[2L]]
  }
  refuses <- is.call(then) &&
    length(then) == 2L &&
    identical(then[[2L]], quote(...)) &&
    any(vapply(
      list(quote(.refuse_dots), quote(R8::.refuse_dots)),
      identical,
      NA,
      then[[1L]]
    ))
  if (refuses) first
} # /R8::dots_guard


# %% result_check ----
#' The check of the expressions that give a typed function's value
#'
#' Returns the function that wraps an expression `e` of the value of `fn`'s body
#' in the call that `value` writes, of the C routine `value` or `ensured`, which
#' returns the value checked against the return type, in its stored form, and keeps
#' the value's visibility: a value visible by its form (`value_visibility()`)
#' passes as `.Call(value, key, e)`; an invisible one as `invisible(.Call(value,
#' key, e))`, the argument of `invisible()` in place of the call; any other through
#' `withVisible()`, whose visibility decides between the two.
#'
#' Names visible by their form: the typed parameters, which the check forces
#' before the body runs, and, for the body's last value (`final`), the names that
#' a statement of the body's block assigns before its last expression
#' (`block_assigned_names()`). A body that calls a function that binds or removes names
#' in the frame by other means (`binds_names()`) has no name visible by its form.
#'
#' @param fn Function: The function given to `new_function()`.
#' @param forced Character: The typed parameters.
#' @param value Function: Of an expression, the call of the routine that checks its
#'   value.
#'
#' @return Function: Of an expression and `final`, whether it gives the body's
#'   last value, the expression checked.
#'
#' @keywords internal
#' @noRd
result_check <- function(fn, forced, value) {
  b <- body(fn)
  other <- binds_names(b)
  visible <- if (other) character() else forced
  final_visible <- if (other) {
    character()
  } else {
    union(forced, setdiff(block_assigned_names(b), names(formals(fn))))
  }
  # `invisible` is base R's where the body runs (`masked_base_name()`) unless the
  # body assigns the name.
  base_invisible <- !"invisible" %in% assigned_names(b)
  # The value that an invisible expression gives: the argument of
  # `invisible()`, NULL for none, or the assignment itself.
  inner <- function(e) {
    if (!is_invisible_call(e)) {
      return(e)
    }
    if (length(e) > 1L) e[[2L]]
  }
  function(e, final) {
    names <- if (final) final_visible else visible
    switch(
      value_visibility(e, names, base_invisible),
      visible = value(e),
      invisible = call("invisible", value(inner(e))),
      call(
        "{",
        call("<-", quote(.r8_v), call("withVisible", e)),
        call(
          "if",
          quote(.r8_v[[2L]]),
          value(quote(.r8_v[[1L]])),
          call("invisible", value(quote(.r8_v[[1L]])))
        )
      )
    )
  }
} # /R8::result_check


# %% value_visibility ----
#' The visibility of a value by the form of its expression
#'
#' A constant, and a name of `visible`, which holds a value and no promise when
#' the expression runs, give a visible value; an assignment and a call of base
#' R's `invisible()` give an invisible one. A name that may hold a promise, whose
#' expression may give an invisible value, and a call of any other function have
#' a visibility known when they run.
#'
#' @param e Language object: The expression.
#' @param visible Character: The names visible by their form.
#' @param base_invisible Logical: Whether `invisible` names base R's function
#'   where the body runs.
#'
#' @return Character: `"visible"` or `"invisible"`; `"unknown"` otherwise.
#'
#' @keywords internal
#' @noRd
value_visibility <- function(e, visible, base_invisible) {
  if (!is.language(e)) {
    return("visible")
  }
  if (is.name(e)) {
    return(if (as.character(e) %in% visible) "visible" else "unknown")
  }
  if (is.call(e) && is.name(e[[1L]])) {
    head <- as.character(e[[1L]])
    if (head %in% c("<-", "=", "<<-")) {
      return("invisible")
    }
    if (base_invisible && is_invisible_call(e)) {
      return("invisible")
    }
  }
  "unknown"
} # /R8::value_visibility


# %% is_invisible_call ----
#' Whether an expression is a call of `invisible()` of one argument or none
#'
#' The argument is not `...`, whose length is known when the call runs.
#'
#' @param e Language object.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
is_invisible_call <- function(e) {
  is.call(e) &&
    identical(e[[1L]], as.name("invisible")) &&
    is.null(names(e)) &&
    (length(e) == 1L ||
      (length(e) == 2L && !identical(e[[2L]], quote(...))))
} # /R8::is_invisible_call


# %% block_assigned_names ----
#' The names that the statements of a body's block assign before its last
#' expression
#'
#' The targets of `<-` and `=` whose left side is a name, each a statement of
#' the block, which run before the block's last expression.
#'
#' @param b Language object: The body.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
block_assigned_names <- function(b) {
  if (!is.call(b) || !identical(b[[1L]], as.name("{")) || length(b) < 3L) {
    return(character())
  }
  statements <- as.list(b)[-c(1L, length(b))]
  out <- vapply(
    statements,
    function(e) {
      if (
        is.call(e) &&
          length(e) == 3L &&
          is.name(e[[1L]]) &&
          as.character(e[[1L]]) %in% c("<-", "=") &&
          is.name(e[[2L]])
      ) {
        as.character(e[[2L]])
      } else {
        NA_character_
      }
    },
    ""
  )
  unique(out[!is.na(out)])
} # /R8::block_assigned_names


# %% binds_names ----
#' Whether a body calls a function that binds or removes names in its frame
#'
#' `assign()`, `delayedAssign()`, `makeActiveBinding()`, `rm()`, `remove()`,
#' `list2env()`, `eval()`, `evalq()`, `sys.function()`, and `environment()` can
#' bind a name of the frame to a promise or an active binding, or reach the
#' frame to do so. A qualified call, such as `base::assign()`, is read by the
#' name of its function.
#'
#' @param e Language object: The body, or a part of it.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
binds_names <- function(e) {
  if (!is.call(e)) {
    return(FALSE)
  }
  head <- e[[1L]]
  if (is.call(head) && length(head) == 3L && is.name(head[[1L]])) {
    head <- if (as.character(head[[1L]]) %in% c("::", ":::")) head[[3L]]
  }
  if (is.name(head)) {
    fn <- as.character(head)
    if (fn %in% c("quote", "~")) {
      return(FALSE)
    }
    if (
      fn %in%
        c(
          "assign",
          "delayedAssign",
          "makeActiveBinding",
          "rm",
          "remove",
          "list2env",
          "eval",
          "evalq",
          "sys.function",
          "environment",
          "sys.frame",
          "parent.frame"
        )
    ) {
      return(TRUE)
    }
  }
  any(vapply(
    as.list(e),
    function(x) !is.null(x) && !identical(x, quote(expr = )) && binds_names(x),
    NA
  ))
} # /R8::binds_names


# %% names_tailcall ----
#' Whether a function may leave its frame through `Tailcall()` or `Exec()`
#'
#' `Tailcall()` and `Exec()` replace the frame of the function by their call, past
#' the check of its value, wherever they stand in the body (R 4.7). R evaluates
#' them as plain calls in a frame that has an exit expression, so
#' `make_function()` gives such a function `on.exit(FALSE)`, and the check takes
#' their value. `do.call()` counts, since it may name either in a string.
#'
#' `on.exit()` and `on.exit(NULL)` clear the exit expression: a body that calls
#' either before `Tailcall()` returns an unchecked value.
#'
#' @param fn Function: The function given to `new_function()`.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
names_tailcall <- function(fn) {
  used <- all.names(as.call(c(list(body(fn)), unname(as.list(formals(fn))))))
  any(c("Tailcall", "Exec", "do.call") %in% used)
} # /R8::names_tailcall


# %% assigned_names ----
#' The names that a body assigns in its own frame
#'
#' The targets of `<-` and `=` whose left side is a name, and the variables of
#' `for` loops, outside functions that the body defines and the expressions that
#' `.r8_captures` takes.
#'
#' @param e Language object: The body, or a part of it.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
assigned_names <- function(e) {
  if (!is.call(e)) {
    return(character())
  }
  head <- e[[1L]]
  own <- character()
  if (is.name(head)) {
    fn <- as.character(head)
    if (fn %in% .r8_captures) {
      return(character())
    }
    if (fn %in% c("<-", "=") && length(e) == 3L && is.name(e[[2L]])) {
      own <- as.character(e[[2L]])
    }
    if (identical(fn, "for") && length(e) == 4L && is.name(e[[2L]])) {
      own <- as.character(e[[2L]])
    }
  }
  parts <- lapply(as.list(e)[-1L], function(x) {
    if (is.null(x) || identical(x, quote(expr = ))) {
      character()
    } else {
      assigned_names(x)
    }
  })
  unique(c(own, unlist(parts, use.names = FALSE)))
} # /R8::assigned_names


# The functions that take an expression without evaluating it in the frame of the
# body: a definition of a function, quoted code, a formula, and the functions that
# evaluate it in a frame of their own, whose `return()` returns from that frame.
.r8_captures <- c(
  "function",
  "quote",
  "bquote",
  "substitute",
  "~",
  "expression",
  "local",
  "evalq",
  "with",
  "within",
  "%do%",
  "%dopar%"
)


# %% add_return_checks ----
#' A body whose `return()` calls pass a check
#'
#' Each call of `return` or `base::return` in `e` takes `check()` of its value,
#' except one in a function that the body defines and one in an expression that a
#' function of `.r8_captures` takes. `return_unchecked()` finds every other use.
#'
#' @param e Language object: The body, or a part of it.
#' @param check Function: The check of a value's expression.
#'
#' @return The expression.
#'
#' @keywords internal
#' @noRd
add_return_checks <- function(e, check) {
  if (!is.call(e)) {
    return(e)
  }
  head <- e[[1L]]
  if (is.name(head) && as.character(head) %in% .r8_captures) {
    return(e)
  }
  if (is_return(head)) {
    value <- if (length(e) > 1L) add_return_checks(e[[2L]], check)
    return(call("return", check(value)))
  }
  for (i in seq_along(e)[-1L]) {
    if (!is.null(e[[i]]) && !identical(e[[i]], quote(expr = ))) {
      e[[i]] <- add_return_checks(e[[i]], check)
    }
  }
  e
} # /R8::add_return_checks


# %% is_return ----
#' Whether the head of a call is `return` or `base::return`
#'
#' @param head Language object.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
is_return <- function(head) {
  identical(head, quote(return)) || identical(head, quote(base::return))
} # /R8::is_return


# %% return_unchecked ----
#' Where a function uses `return` past the check of its value
#'
#' In the body, any use of the symbol `return` other than as the function of a
#' call, which `add_return_checks()` wraps, and the string in
#' `do.call("return", ...)`; in the default of a parameter, any use. An
#' expression that a function of `.r8_captures` takes, and the name after `$` or
#' `@`, are no use.
#'
#' @param fn Function: The function given to `new_function()`.
#'
#' @return Character: `""` for the body, or the name of the first parameter whose
#'   default uses it; `NULL` for neither.
#'
#' @keywords internal
#' @noRd
return_unchecked <- function(fn) {
  uses <- function(e, called) {
    if (!is.call(e)) {
      return(identical(e, quote(return)))
    }
    head <- e[[1L]]
    name <- if (is.name(head)) as.character(head) else ""
    if (name %in% .r8_captures) {
      return(FALSE)
    }
    if (name == "do.call" && length(e) > 1L && identical(e[[2L]], "return")) {
      return(TRUE)
    }
    parts <- seq_along(e)
    if (name %in% c("$", "@")) {
      parts <- 2L
    } else if (called && is_return(head)) {
      parts <- parts[-1L]
    }
    for (i in parts) {
      # An empty argument, as in x[i, ], is a symbol that no variable holds.
      if (!identical(e[[i]], quote(expr = )) && uses(e[[i]], called)) {
        return(TRUE)
      }
    }
    FALSE
  }
  # Most functions use it in calls alone or not at all; `all.names()` finds the
  # names in C, and leaves the string of `do.call()`.
  if (
    any(c("return", "do.call") %in% all.names(body(fn))) && uses(body(fn), TRUE)
  ) {
    return("")
  }
  given <- formals(fn)
  for (p in names(given)) {
    if (is.call(given[[p]]) && uses(given[[p]], FALSE)) {
      return(p)
    }
  }
  NULL
} # /R8::return_unchecked


# %% rust ----
#' The body of a typed function written in Rust
#'
#' `rust()` is the body of a function given to [new_function()] whose body is
#' in the declaring package's Rust code, the whole body or its statement after
#' the one that refuses the entries of `...`: a Rust function of the same name,
#' marked `#[r8::function]` and listed in `functions` of the package's
#' `r8::exports!`. The declaration in R holds the parameters, their types,
#' defaults, and descriptions, the rules, and the return type; the Rust function
#' computes the result. [r8rust_signature()] writes the Rust function's
#' signature from the declaration.
#'
#' @return Does not return: called outside a typed function, it signals
#'   `r8_declaration_error`.
#'
#' @examples
#' # In a package whose Rust code holds `fn level(x: &[f64], lo: f64, hi: f64)`:
#' # level <- new_function(
#' #   "level",
#' #   function(
#' #     x = arg(type_vec(type_double())),
#' #     lo = arg(type_double()),
#' #     hi = arg(type_double())
#' #   ) rust(),
#' #   rules = list(rule(lo <= hi)),
#' #   return_type = type_vec(type_double())
#' # )
#' try(rust())
#'
#' @export
rust <- function() {
  r8_fail("rust_outside_function")
} # /R8::rust


# %% body_dispatch ----
#' How a function's own body dispatches methods
#'
#' The first call of `standardGeneric()` in the body, or else of `UseMethod()`,
#' by its name or as `base::UseMethod()`, outside functions that the body
#' defines, quoted code, and formulas.
#' `UseMethod()` returns to the function's caller from anywhere in the body, past
#' the code that R8 writes after it, which checks the result by `return_type`.
#'
#' @param fn Function: The function given to `new_function()`.
#'
#' @return `NULL` for a body without such a call, or a list: `dispatcher`, the
#'   function called; `generic`, the generic's name, where the environment of `fn`
#'   holds a function of it; `package`, the package of `fn` where it exports the
#'   generic; and `params`, the parameters of a function that calls the generic:
#'   the first and `...`, or every one where `fn` has no `...`.
#'
#' @keywords internal
#' @noRd
body_dispatch <- function(fn) {
  # Most bodies name neither, which `all.names()` finds in C.
  named <- intersect(c("standardGeneric", "UseMethod"), all.names(body(fn)))
  find <- function(e, name) {
    if (!is.call(e)) {
      return(NULL)
    }
    head <- e[[1L]]
    if (
      is.call(head) &&
        identical(head[[1L]], quote(`::`)) &&
        identical(head[[2L]], quote(base))
    ) {
      head <- head[[3L]]
    }
    if (is.name(head)) {
      head <- as.character(head)
      if (head %in% c("function", "quote", "bquote", "substitute", "~")) {
        return(NULL)
      }
      if (identical(head, name)) {
        return(e)
      }
    }
    for (i in seq_along(e)) {
      # An empty argument, as in x[i, ], is a symbol that no variable holds.
      if (is.call(e[[i]]) && !is.null(found <- find(e[[i]], name))) {
        return(found)
      }
    }
    NULL
  }
  for (dispatcher in named) {
    call <- find(body(fn), dispatcher)
    if (!is.null(call)) {
      break
    }
  }
  if (length(named) == 0L || is.null(call)) {
    return(NULL)
  }
  generic <- if (length(call) > 1L && is.character(call[[2L]])) call[[2L]]
  env <- environment(fn)
  if (!is.null(generic) && !exists(generic, envir = env, mode = "function")) {
    generic <- NULL
  }
  package <- if (isNamespace(env)) unname(getNamespaceName(env))
  exported <- !is.null(generic) &&
    !is.null(package) &&
    package != "base" &&
    exports_name(package, generic)
  params <- names(formals(fn))
  if ("..." %in% params) {
    params <- unique(c(params[[1L]], "..."))
  }
  list(
    dispatcher = dispatcher,
    generic = generic,
    package = if (exported) package,
    params = params
  )
} # /R8::body_dispatch


# %% rust_place ----
#' Where a function's body calls `rust()`
#'
#' @param fn Function: The function given to `new_function()`.
#'
#' @return Character: `"whole"`, where the body is `rust()` or `R8::rust()`,
#'   alone or in braces, where it may follow the statement that refuses the
#'   entries of `...` (`dots_guard()`), which the typed function keeps first;
#'   `"part"`, where the body calls R8's `rust()` elsewhere, outside `quote()`,
#'   `bquote()`, a function, and a formula, which the core refuses; or `"none"`.
#'   `rust` alone names R8's function where it names no other in the
#'   environment of `fn`; as the whole body, it is refused where it names
#'   another (`word_ambiguous`), and in a part of the body it is then plain R.
#'
#' @keywords internal
#' @noRd
rust_place <- function(fn) {
  # `rust` alone is R8's when it names R8's function, or no function, where
  # `fn` is defined; a package may define a function of its own of that name.
  bare <- get0("rust", envir = environment(fn), mode = "function")
  heads <- c(
    list(
      quote(R8::rust),
      call(":::", as.name("R8"), as.name("rust"))
    ),
    if (is.null(bare) || identical(bare, rust)) list(quote(rust))
  )
  is_rust <- function(e) {
    is.call(e) && any(vapply(heads, identical, NA, e[[1L]]))
  }
  b <- body(fn)
  if (is.call(b) && identical(b[[1L]], as.name("{")) && length(b) == 2L) {
    b <- b[[2L]]
  } else if (
    is.call(b) &&
      identical(b[[1L]], as.name("{")) &&
      length(b) == 3L &&
      !is.null(dots_guard(fn))
  ) {
    b <- b[[3L]]
  }
  if (is.call(b) && identical(b[[1L]], quote(rust)) && length(b) == 1L) {
    unwrap(r8_finds_own("fn", quote(rust), rust, environment(fn)))
    return("whole")
  }
  if (is_rust(b) && length(b) == 1L) {
    return("whole")
  }
  calls_rust <- function(e) {
    if (!is.call(e)) {
      return(FALSE)
    }
    if (is_rust(e)) {
      return(TRUE)
    }
    # Code that is not evaluated as the body's own.
    if (
      is.name(e[[1L]]) &&
        as.character(e[[1L]]) %in% c("quote", "bquote", "function", "~")
    ) {
      return(FALSE)
    }
    any(vapply(as.list(e), calls_rust, NA))
  }
  if (calls_rust(body(fn))) "part" else "none"
} # /R8::rust_place


# %% function_call ----
#' What R observes of a call of `new_function()`
#'
#' @param name,fn,rules,return_type,description,typed,ensures The arguments of
#'   `new_function()`, as given.
#' @param env Environment: Where the function is declared.
#' @param version Integer: The function's version, as given, which is refused
#'   here where it is no integer.
#'
#' @return List, as the core's builder of functions reads it: the arguments;
#'   `namespace` (`observed_namespace()`); `rust`, the place of `rust()` in the
#'   body (`rust_place()`); `dispatch`, how the body dispatches methods itself
#'   (`body_dispatch()`); `refuses_dots`, whether the body refuses the entries
#'   of `...` first (`dots_guard()`); `unchecked_return`, where it uses `return`
#'   past the check of its value (`return_unchecked()`); `masked`, a function of
#'   base R that the environment of `fn` masks (`masked_base_name()`); `formals`, the
#'   parameters, and `scope`, where they are declared, of a function that is not
#'   typed; `return_type` and `rules` (`observed_checks()`); and `ensures`, as
#'   `as_rules()` gives them, or the condition raised in their place.
#'
#' @keywords internal
#' @noRd
function_call <- function(
  name,
  fn,
  rules,
  return_type,
  description,
  typed,
  env,
  version = 1L,
  ensures = list()
) {
  version <- argument_value(version, "version", "integer_bound")
  declared <- is.function(fn) &&
    !is.primitive(fn) &&
    !inherits(fn, "r8_function")
  parts <- list(
    name = name,
    fn = fn,
    namespace = observed_namespace(env),
    rust = if (declared) rust_place(fn),
    dispatch = if (declared) body_dispatch(fn),
    refuses_dots = declared && !is.null(dots_guard(fn)),
    unchecked_return = if (declared) return_unchecked(fn),
    masked = if (declared) masked_base_name(environment(fn)),
    formals = if (declared) formals(fn),
    scope = if (declared) environment(fn),
    description = description,
    typed = typed,
    version = version
  )
  c(
    parts,
    observed_checks(return_type, rules),
    list(ensures = tryCatch(as_rules(ensures, "ensures"), error = identity))
  )
} # /R8::function_call


# %% r8rust_signature ----
#' The Rust signature of a typed function
#'
#' `r8rust_signature()` writes the Rust function that the body of a typed
#' function moves into: `#[r8::function]`, the function's name, each parameter
#' with the Rust type of its declared type, the result's type, the description
#' as a doc comment, the checks that R8 makes before and after the body as a
#' comment, and the body `todo!()`. A vector of doubles, integers, logicals, or
#' bytes is a slice borrowed for the call, `&[f64]`, and a `Vec` as a result; a
#' string is `&str`, and `String` as a result; a parameter without a type, or of
#' a type without a Rust form here, is `r8::Sexp`, and `...` is `r8::Dots`. The
#' function then takes the body `rust()` ([new_function()]).
#'
#' @param f A typed function, of [new_function()].
#'
#' @return Character: The Rust text, of class `r8_rust_text`, which prints as
#'   the text. A function that the registry does not hold, and whose record
#'   does not register it, signals `function_unregistered`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' level <- new_function(
#'   "level",
#'   function(x = arg(type_vec(type_double())), lo = arg(type_double()), hi = arg(type_double())) {
#'     y <- numeric(length(x))
#'     s <- 0
#'     for (i in seq_along(x)) {
#'       s <- min(max(s + x[[i]], lo), hi)
#'       y[[i]] <- s
#'     }
#'     y
#'   },
#'   rules = list(rule(lo <= hi)),
#'   return_type = type_vec(type_double()),
#'   description = "Holds a running level between `lo` and `hi`."
#' )
#' r8rust_signature(level)
#' options(op)
#'
#' @export
r8rust_signature <- function(f) {
  if (!inherits(f, "r8_function")) {
    refuse_argument("f", f, "typed_function")
  }
  qname <- attr(f, "r8_function")
  if (is.null(r8_function_ir(qname)) && !is.null(attr(f, "r8_record"))) {
    register_records(list(attr(f, "r8_record")))
  }
  if (is.null(r8_function_ir(qname))) {
    unregistered_function_abort(qname)
  }
  structure(r8_rust_signature_text(qname), class = "r8_rust_text")
} # /R8::r8rust_signature


# %% print.r8_rust_text ----
#' @rdname r8rust_signature
#' @param x Character: Rust text.
#' @param ... Passed to `print()` of the text: `output_type` and `theme`.
#' @export
print.r8_rust_text <- function(x, ...) {
  print(as_r8_text(unclass(x)), ...)
  invisible(x)
} # /R8::print.r8_rust_text


# %% add_value_check ----
#' A body whose value passes a check
#'
#' Applies `check()` to the expression that gives the value of `e`: the last
#' expression of a block, and each branch of an `if` with an `else`. The rest of
#' the body runs in the function's frame as written: an expression given to
#' `withVisible()` is a promise, whose loops run slower than the frame's own code.
#' A `return()` stays as `add_return_checks()` wrote it.
#'
#' @param e Language object: The body, or a part of it.
#' @param check Function: The check of a value's expression.
#'
#' @return The expression.
#'
#' @keywords internal
#' @noRd
add_value_check <- function(e, check) {
  if (is.call(e) && is.name(e[[1L]])) {
    head <- as.character(e[[1L]])
    if (identical(head, "{") && length(e) > 1L) {
      n <- length(e)
      e[[n]] <- add_value_check(e[[n]], check)
      return(e)
    }
    if (identical(head, "if") && length(e) == 4L) {
      e[[3L]] <- add_value_check(e[[3L]], check)
      e[[4L]] <- add_value_check(e[[4L]], check)
      return(e)
    }
    if (identical(head, "return")) {
      return(e)
    }
  }
  check(e)
} # /R8::add_value_check


# %% register_function_record ----
#' Register the declaration that a typed function carries
#'
#' Called by the C routine `check` for a function whose declaration the session
#' has not registered, such as one that a worker process received.
#'
#' @param key Character: The qualified name.
#' @param env Environment: The function's frame.
#' @param ... Not used.
#'
#' @return `NULL`, invisibly; signals `r8_dispatch_error` for a function without a
#'   record.
#'
#' @keywords internal
#' @noRd
register_function_record <- function(key, env, ...) {
  frame <- Position(
    function(f) identical(f, env),
    sys.frames(),
    right = TRUE
  )
  f <- if (!is.na(frame)) sys.function(frame)
  register_carried(key, f, function(record) register_records(list(record)))
} # /R8::register_function_record


# %% register_carried ----
#' Register the declaration of an object that the session lacks
#'
#' @param key Character: The qualified name of the function or the workflow.
#' @param f Function: The object, or `NULL`.
#' @param register Function: Registers the record that the object carries.
#'
#' @return `NULL`, invisibly. An object without a record loads the package that
#'   declares it; signals `r8_dispatch_error` where none registers it.
#'
#' @keywords internal
#' @noRd
register_carried <- function(key, f, register) {
  record <- attr(f, "r8_record")
  if (!is.null(record)) {
    register(record)
    return(invisible(NULL))
  }
  # The package that declares the object: the namespace of its closure, or the
  # owner of its R8 namespace, whose name may differ from the package's
  # (`Config/R8/namespace`).
  pkg <- if (is.function(f)) declaring_package(environment(f)) else ""
  if (!nzchar(pkg)) {
    pkg <- r8_namespace_owner(sub("::.*$", "", key))
  }
  if (!nzchar(pkg)) {
    unregistered_function_abort(key)
  }
  load_provider(key, pkg)
} # /R8::register_carried


# %% load_provider ----
#' Load the package that provides a declaration
#'
#' @param key Character: The qualified name of the declaration.
#' @param pkg Character: The package.
#'
#' @return `NULL`, invisibly; signals `function_package_load_failed`, with R's
#'   reason, where the package does not load.
#'
#' @keywords internal
#' @noRd
load_provider <- function(key, pkg) {
  loaded <- tryCatch(
    {
      loadNamespace(pkg)
      TRUE
    },
    error = function(e) e
  )
  if (!isTRUE(loaded)) {
    r8_fail(
      "function_package_load_failed",
      key_text = key,
      pkg = pkg,
      condition = conditionMessage(loaded),
      data = list(parent = loaded)
    )
  }
  invisible(NULL)
} # /R8::load_provider


# %% function_text ----
#' The text of a typed function
#'
#' @param x A typed function.
#'
#' @return An `r8_text`, which the binding composes (`r8_function_text()`):
#'   the header, the call with its defaults, the package of a body in Rust,
#'   a row for each parameter, the return type, and the rules.
#'
#' @keywords internal
#' @noRd
function_text <- function(x) {
  rust <- if (identical(attr(x, "r8_body"), "rust")) {
    declaring_package(environment(x))
  }
  new_r8_text(r8_function_text(
    attr(x, "r8_function"),
    formal_defaults(x),
    rust,
    as.integer(getOption("width", 80L))
  ))
} # /R8::function_text


# %% format.r8_function ----
#' @rdname new_function
#' @param x A typed function.
#' @param ... Passed to [format.r8_text()]: `output_type` and `theme`.
#' @export
format.r8_function <- function(x, ...) {
  format(function_text(x), ...)
} # /R8::format.r8_function


# %% print.r8_function ----
#' @rdname new_function
#' @export
print.r8_function <- function(x, ...) {
  print(function_text(x), ...)
  invisible(x)
} # /R8::print.r8_function
