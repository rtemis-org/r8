# call.R
# ::R8::
# 2026- EDG rtemis.org

# Documents of a call of a typed function: {"$function": "ns::f", "arguments":
# {...}}, with "$types" optional. The caller names the functions that a document
# may call; the check runs in Rust over the document, and the arguments reach the
# function in their stored form.

#' @include function.R
NULL


# %% call_functions ----
#' The functions that a document of a call may name
#'
#' @param functions List: Typed functions.
#'
#' @return Named list: The functions, by qualified name, each registered.
#'
#' @keywords internal
#' @noRd
call_functions <- function(functions) {
  fs <- functions
  if (
    !is.list(fs) ||
      is.object(fs) ||
      length(fs) == 0L ||
      !all(vapply(fs, inherits, NA, what = "r8_function"))
  ) {
    refuse_argument("functions", functions, "typed_functions")
  }
  names(fs) <- vapply(fs, attr, "", which = "r8_function")
  refuse_undocumented(fs)
  fs
} # /R8::call_functions


# %% refuse_undocumented ----
#' Refuse a typed function that a document of a call cannot name
#'
#' Registers the declaration that a function carries, for one declared outside a
#' package in another process.
#'
#' @param fs Named list: The functions, by qualified name.
#'
#' @return `NULL`, invisibly, where a document can hold each parameter of every
#'   function: a parameter without a type, `...`, and one of a type
#'   `host_class()` outside an option raise `r8_type_error`.
#'
#' @keywords internal
#' @noRd
refuse_undocumented <- function(fs) {
  res <- r8_functions_undocumented(fs)
  if (is.character(res)) {
    for (q in res) {
      record <- attr(fs[[q]], "r8_record")
      if (is.null(record)) {
        unregistered_function_abort(q)
      }
      register_records(list(record))
    }
    res <- r8_functions_undocumented(fs)
  }
  invisible(unwrap(res))
} # /R8::refuse_undocumented


# %% read_call ----
#' Read a document of a call of one of the functions given
#'
#' @param fs Named list: The functions, by qualified name.
#' @param json Character: The document.
#' @param load Optional Character: Packages to load.
#'
#' @return List: As `r8_read_call()` returns it.
#'
#' @keywords internal
#' @noRd
read_call <- function(fs, json, load) {
  json <- document_text(json)
  load_packages(load)
  res <- r8_read_call(json, names(fs))
  unwrap(res[["refused"]])
  res
} # /R8::read_call


# %% r8check_call ----
#' Check a document of a call of a typed function
#'
#' Reads a document of a call, `{"$function": "ns::f", "arguments": {...}}`, and
#' checks it without running the function: its form, that `"$function"` names one
#' of `functions`, each argument against its parameter's type, the versions
#' of `"$types"` when the document holds it, and, when every argument holds, the
#' function's rules, with the defaults written as constants of the arguments it
#' omits. A rule that reads an omitted argument whose default is written in R,
#' which the function evaluates when it runs, is listed in the attribute
#' `unchecked`, as `rule_unchecked`.
#'
#' @param functions List: The typed functions of [new_function()] that the
#'   document may call, such as `list(clip)`. The document never selects other
#'   code.
#' @param json Character: The document, one string or its lines.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param load Optional Character: Packages to load before the check, as
#'   [r8from_json()] takes them.
#'
#' @return A data frame of the problems, as the condition of
#'   [r8call_from_json()] holds them (`code`, `path`, `rule`, `message`, and
#'   others), with no rows for a call that holds. Paths are JSON Pointers into
#'   the document, such as `/arguments/lo`. The attribute `unchecked` holds, in
#'   the same form, the rules that read an omitted argument whose default is
#'   written in R, which the function checks when it runs.
#'
#' @seealso [r8call_from_json()], [r8call_to_json()], and [r8to_json_schema()].
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' clip <- new_function(
#'   "clip",
#'   function(x = arg(type_vec(type_double())), lo = arg(type_double()), hi = arg(type_double())) {
#'     pmin(pmax(x, lo), hi)
#'   },
#'   rules = list(order = rule(lo <= hi))
#' )
#' r8check_call(
#'   list(clip),
#'   '{"$function": "demo::clip", "arguments": {"x": [1], "lo": 2, "hi": 1}}'
#' )
#' options(op)
#'
#' @export
r8check_call <- function(functions, json, ..., load = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  fs <- call_functions(functions)
  res <- read_call(fs, json, load)
  undocumented_abort(res[["errors"]], fs)
  facts <- list(hide_values = isFALSE(getOption("r8.show_values")))
  structure(
    r8_value_errors_frame(res[["errors"]], facts),
    unchecked = r8_value_errors_frame(res[["unchecked"]], facts)
  )
} # /R8::r8check_call


# %% r8call_from_json ----
#' Call a typed function from a document of a call
#'
#' Checks a document of a call as [r8check_call()] does, raises every problem in
#' one `r8_argument_error`, and otherwise calls the function that `"$function"`
#' names with the arguments in their stored form. An argument that the document
#' omits takes its default, and `null` is `NULL`. The call is evaluated in an
#' environment that binds the arguments by name, whose parent is the frame of the
#' caller of `r8call_from_json()`: `sys.call()` in the function's body shows the
#' arguments' names, and `parent.frame()` is that environment.
#'
#' @inheritParams r8check_call
#'
#' @return The function's result.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' clip <- new_function(
#'   "clip",
#'   function(x = arg(type_vec(type_double())), lo = arg(type_double(), 0), hi = arg(type_double())) {
#'     pmin(pmax(x, lo), hi)
#'   }
#' )
#' r8call_from_json(
#'   list(clip),
#'   '{"$function": "demo::clip", "arguments": {"x": [-1, 0.5, 3], "hi": 1}}'
#' )
#' options(op)
#'
#' @export
r8call_from_json <- function(functions, json, ..., load = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  fs <- call_functions(functions)
  res <- read_call(fs, json, load)
  if (!is.null(res[["errors"]])) {
    undocumented_abort(res[["errors"]], fs)
    # The function checks a rule that the document could not decide when it
    # runs, which `res[["unchecked"]]` holds.
    value_abort(res[["errors"]], key = "value_problems_argument")
  }
  # The call names its arguments by symbols bound in its own environment, so
  # sys.call() and match.call() in the body show the call, not the values.
  env <- list2env(res[["arguments"]], parent = parent.frame())
  assign(res[["name"]], fs[[res[["function"]]]], envir = env)
  eval(res[["call"]], env)
} # /R8::r8call_from_json


# %% r8call_to_json ----
#' Write a document of a call of a typed function
#'
#' Writes the document of a call of `f` with the arguments given, checked as
#' [r8check_call()] checks a document: `{"$function": "ns::f", "$types": {...},
#' "arguments": {...}}`, in RFC 8785 form, with `"$types"` holding the version of
#' each named type that the arguments contain. The arguments are matched to the
#' parameters as R matches a call, and only the arguments given are written.
#'
#' An argument in another storage than its parameter's, such as an integer for a
#' double, is written in its stored form, and the function signals the message
#' of the class `r8_conversion` that the call of `f` signals for the arguments
#' given, at the value of the parameter `verbosity` of `f`, as the call takes
#' it: `verbosity = 0`, given or by default, silences it. A function without
#' that parameter signals it at 1. The changes of defaults and of the result are
#' signaled by the call alone, since the document holds neither.
#'
#' @param ... The typed function of [new_function()], unnamed and first, then the
#'   arguments, as the call of the function takes them.
#' @param sensitive Character \{"refuse", "write"\}: `"refuse"` refuses an argument
#'   that holds a field declared with `sensitive = TRUE`, at any depth
#'   (`json_field_sensitive`), since the text shows its content. `"write"` writes
#'   the content. A table with a sensitive column is refused under both
#'   (`json_columns_sensitive`). The argument is that of `r8call_to_json()`: a
#'   parameter `sensitive` of the function is given by its position.
#'
#' @return Character: The document, of class `json`; an invalid argument raises
#'   `r8_argument_error`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' clip <- new_function(
#'   "clip",
#'   function(x = arg(type_vec(type_double())), lo = arg(type_double(), 0), hi = arg(type_double())) {
#'     pmin(pmax(x, lo), hi)
#'   }
#' )
#' doc <- r8call_to_json(clip, c(-1, 0.5, 3), hi = 1)
#' doc
#' r8call_from_json(list(clip), doc)
#' options(op)
#'
#' @export
r8call_to_json <- function(..., sensitive = "refuse") {
  writes <- writes_sensitive(sensitive)
  # The function is the first argument, without a name, so that a parameter
  # of any name, `f` included, is given by name.
  nms <- ...names()
  first <- if (...length() > 0L && (is.null(nms) || !nzchar(nms[[1L]]))) {
    as.list(substitute(list(...)))[[2L]]
  }
  f <- if (!is.null(first)) ..1
  if (!inherits(f, "r8_function")) {
    # The refusal names the expression that the call writes first.
    refuse_argument(
      if (is.null(first)) "..1" else deparse_one_line(first),
      f,
      "typed_function"
    )
  }
  fs <- call_functions(list(f))
  q <- names(fs)
  given <- list(...)[-1L]
  # The arguments, named by their parameters as R matches a call.
  proto <- as.function(c(formals(f), list(NULL)))
  args <- tryCatch(
    as.list(match.call(proto, as.call(c(list(quote(f)), given))))[-1L],
    error = function(cond) {
      r8_fail(
        "call_arguments_unmatched",
        typed = q,
        parameters = names(formals(f)),
        keyword = character(),
        given = character(),
        names = character(),
        texts = character(),
        received = given
      )
    }
  )
  res <- unwrap(r8_write_call(q, args, writes))
  if (!is.null(res[["errors"]])) {
    value_abort(
      res[["errors"]],
      inputs = args,
      key = "value_problems_argument"
    )
  }
  # The value of the parameter `verbosity` in the call: the argument, or the
  # default, a constant or `NULL`, which a call reads as 1.
  verbosity <- args[["verbosity"]] %||% formals(f)[["verbosity"]] %||% 1L
  .Call(.r8_c_inform, verbosity)
  structure(res[["json"]], class = "json")
} # /R8::r8call_to_json


# %% undocumented_abort ----
#' Raise the error of a function that a document cannot call
#'
#' @param errors The problems of a document, of class `r8_value_errors`, or
#'   `NULL`.
#' @param fs Named list: The functions given.
#'
#' @return `NULL`, invisibly, where no function of `fs` has a parameter that a
#'   document cannot hold.
#'
#' @keywords internal
#' @noRd
undocumented_abort <- function(errors, fs) {
  if (!any(r8_value_error_codes(errors) == "function_not_documented")) {
    return(invisible(NULL))
  }
  refuse_undocumented(fs)
} # /R8::undocumented_abort
