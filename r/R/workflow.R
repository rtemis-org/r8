# workflow.R
# ::R8::
# 2026- EDG rtemis.org

# Workflows: a function whose body R8 reads as steps, one for each line, and
# never evaluates.

# %% new_workflow ----
#' Declare a workflow
#'
#' `new_workflow()` declares a workflow: a function whose body R8 reads as steps
#' and never evaluates. Each line of the body gives a name to the value of one
#' call, `name <- f(...)`, and the last line is the workflow's result. The
#' workflow is registered under its name in the declaring package's namespace, as
#' a typed function is. This version of R8 declares workflows and does not run
#' them: a call of a workflow is refused (`workflow_not_run`).
#'
#' @section Lines:
#' A step calls a typed function ([new_function()]) or a generic ([generic()])
#' that states its `return_type`, the constructor of a type or of a variant, one
#' of R8's functions of tables, such as [r8filter()], [r8map()], or [question()].
#' Each of them is declared before the workflow. An argument is a parameter, an
#' earlier step, a field of one (`a$b`), or a constant, and takes its parameter
#' by its full name or by position. A step may stand under `if (condition)`,
#' whose `else` gives another call or an earlier step.
#'
#' A step is one call. A call inside another one, which `|>` writes as well, is
#' refused (`workflow_form`): give each call a step of its own, and read the
#' first by its name. In place of
#' `high <- r8summarize(r8filter(labs, rule(crp > 100)), calcs(n = n()), by = "site")`,
#' write:
#'
#' ```
#' high_filter <- r8filter(labs, rule(crp > 100))
#' high <- r8summarize(high_filter, calcs(n = n()), by = "site")
#' ```
#'
#' A constant is a number, a text, a logical, `NULL`, [c()] or [list()] of
#' constants, [rule()], [calc()], [each()], a field type, a constructor whose
#' arguments are constants, or `val(x)` for the value that any other object `x`
#' has at the declaration, such as `val(Sys.Date())`. Each is read once, at the
#' declaration, and checked there against the type of its parameter. A constant
#' that no workflow holds, such as a table, a function, or a value of more than
#' 64 KiB, is refused (`workflow_constant`).
#'
#' Every other form is refused with what to write in its place: a call inside
#' another (`workflow_form`), a name given twice (`workflow_step_name`), a
#' function without types (`workflow_callee`), or a name that is neither a
#' parameter nor an earlier step (`workflow_source`).
#'
#' The declaration also refuses a call without a required argument, and a column
#' that the declared type of a table lacks (`workflow_argument`).
#'
#' It compares the types that the steps give and take, and refuses:
#' - a step whose value can never fit the parameter that takes it, such as a text
#'   for a number (`workflow_type_mismatch`). A step that an `if` gives must fit on
#'   each side, unless the step that reads it stands under an `if` too, and then
#'   on one side. Where only some values of the type fit, `print()` shows
#'   "checked when it runs".
#' - a step that reads a field or a column that the value lacks, as `a$b`
#'   (`workflow_source`).
#' - a last step whose value can never fit `return_type` (`workflow_result`).
#'
#' @section Changes of what a workflow calls:
#' A workflow holds the functions, the generics, and the types that its steps
#' reach by their names. A package registers its workflows when it loads
#' ([r8register()]). A workflow declared outside a package carries its
#' declaration and those that its steps reach, so that [saveRDS()] keeps it for
#' another session, where its first use registers it. A declaration of the same
#' name in that session stays as the session has it.
#'
#' The use of a workflow compares what its steps reach with what they reached at
#' the declaration. Where one changed and the steps fit it, a message names it
#' (`workflow_rechecked`). Where the steps do not fit it, the use is refused with
#' the reason for each step (`workflow_changed`): declare the workflow again. The
#' use of a copy of a workflow, such as one of a file, is refused where the
#' session declared another workflow of its name (`workflow_declared_again`).
#'
#' @param name Character: The workflow's name, an R8 name, under which it is
#'   registered.
#' @param fn Function: The function, whose formals declare the parameters, each
#'   with its type, and whose body holds the steps. It takes [arg()] as a formal's
#'   default and [question()] in its body. A bare call of either is refused where
#'   it finds a function of that name other than R8's (`word_ambiguous`): write
#'   `R8::arg()` or `R8::question()`.
#' @param ... In `new_workflow()`, must be empty. Marks the end of the positional
#'   parameters: every parameter after it is passed by its full name; an entry
#'   here is refused, naming the parameter to use. In `print()` and `format()`,
#'   passed to [format.r8_text()]: `output_type` and `theme`.
#' @param rules List of [rule()]: The rules over the parameters.
#'   `r words_help("rules")`
#' @param return_type Optional: The type of the workflow's result, which the last
#'   step gives; the type of the last step where it is left out.
#'   `r words_help("return_type")`
#' @param description Character: What the workflow does.
#' @param verbosity Integer \[0, Inf): 0 writes no message and signals none, 1
#'   the summary of the constants that were stored in another form, such as an
#'   integer given for a double, and 2 and above a line for each.
#'
#' @return The workflow, of class `r8_workflow`, with the formals of `fn`. Its
#'   print states for each step its call, its condition, the type of each
#'   argument and of the result, and the rules and guarantees of what it calls.
#'   An argument that its type does not decide reads `checked when it runs`.
#'   `print()` returns the workflow, invisibly. `format()` returns the lines of
#'   the print, or the flowchart as one string.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' count_rows <- new_function(
#'   "count_rows",
#'   function(x = arg(type_dyn(Table))) nrow(x),
#'   return_type = type_integer()
#' )
#' count_adults <- new_workflow(
#'   "count_adults",
#'   function(visits = arg(type_dyn(Table))) {
#'     adults <- r8filter(visits, rule(age >= 18))
#'     agreed <- question(type_logical(), show = adults)
#'     n <- if (agreed) count_rows(adults) else count_rows(visits)
#'   },
#'   return_type = type_integer()
#' )
#' count_adults
#' cat(format(count_adults, "mermaid"))
#' options(op)
#'
#' @export
new_workflow <- function(
  name,
  fn,
  ...,
  rules = list(),
  return_type = NULL,
  description = "",
  verbosity = 1L
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  .Call(.r8_c_own_words, environment(), c("rules", "return_type"))
  mode <- .Call(
    .r8_c_enter,
    verbosity,
    FALSE, # explicit
    FALSE, # reorder_levels
    FALSE, # round_to_microsecond
    FALSE, # convert_zones
    FALSE, # remove_attributes
    FALSE # drop_members
  )
  on.exit(.Call(.r8_c_leave, mode), add = TRUE)
  env <- declaring_env(parent.frame())
  declared <- unwrap_declared(r8_new_workflow(
    workflow_call(name, fn, rules, return_type, description, env),
    param_reader()
  ))
  .Call(.r8_c_inform, verbosity)
  qname <- declared[["qname"]]
  p <- with_stored_defaults(declared[["params"]])
  refusal <- call("$", asNamespace("R8"), quote(refuse_workflow_run))
  w <- structure(
    as.function(
      c(p[["formals"]], as.call(list(refusal, qname))),
      envir = environment(fn)
    ),
    class = c("r8_workflow", "function"),
    r8_workflow = qname,
    r8_digest = declared[["digest"]],
    r8_source = fn
  )
  record <- r8_workflow_record(qname)
  entry <- list(
    kind = "workflow",
    record = record,
    namespace = declared[["namespace"]],
    name = qname
  )
  if (!record_declaration(env, entry)) {
    attr(w, "r8_record") <- record
  }
  w
} # /R8::new_workflow


# %% workflow_call ----
#' What R observes of a call of `new_workflow()`
#'
#' @param name,fn,rules,return_type,description Any: The arguments, as given.
#' @param env Environment: Where the workflow is declared.
#'
#' @return Named list, which `r8_new_workflow()` reads.
#'
#' @keywords internal
#' @noRd
workflow_call <- function(name, fn, rules, return_type, description, env) {
  declared <- is.function(fn) && !is.primitive(fn)
  c(
    list(
      name = name,
      fn = fn,
      namespace = observed_namespace(env),
      formals = if (declared) formals(fn),
      body = if (declared) body(fn),
      scope = if (declared) environment(fn),
      description = description
    ),
    observed_checks(return_type, rules)
  )
} # /R8::workflow_call


# %% refuse_workflow_run ----
#' Refuse a call of a workflow
#'
#' Registers a workflow that the session lacks, such as one of a saved session,
#' loads the packages whose declarations its steps reach, and checks its steps
#' against the declarations of this session where one differs from what the
#' workflow was declared with. The object carries the digest of its own
#' declaration, so that a call of a copy never stands for another workflow of
#' the name.
#'
#' @param qname Character: The workflow's qualified name.
#'
#' @return Never; raises `workflow_not_run`, after a message that names what
#'   changed, or the refusal of the use: `workflow_attributes_lost` where the
#'   object carries no digest, `workflow_declared_again` where the session holds
#'   another workflow of the name, `function_package_load_failed` where a package
#'   does not load, and `workflow_changed` where the steps do not fit what
#'   changed.
#'
#' @keywords internal
#' @noRd
refuse_workflow_run <- function(qname) {
  w <- sys.function(sys.parent())
  digest <- attr(w, "r8_digest") %||% ""
  lacking <- r8_workflow_packages(qname, digest)
  if (is.null(lacking)) {
    register_carried(qname, w, function(record) {
      unwrap(r8_declare_workflow_record(record))
    })
    lacking <- r8_workflow_packages(qname, digest)
  }
  if (is.null(lacking)) {
    unregistered_function_abort(qname)
  }
  # A package that writes `pkg::f()` in a step does not load `pkg` by it.
  for (i in seq_along(lacking[["packages"]])) {
    load_provider(lacking[["names"]][[i]], lacking[["packages"]][[i]])
  }
  # A package's workflow carries no record.
  package <- if (is.null(attr(w, "r8_record"))) {
    declaring_package(environment(w))
  } else {
    ""
  }
  used <- r8_workflow_use(qname, digest, package)
  r8_note(used[["messages"]])
  unwrap(used[["refusal"]])
} # /R8::refuse_workflow_run


# %% workflow_text ----
#' The text of a workflow
#'
#' @param x A workflow.
#' @param full Logical: If `TRUE`, every line of each step.
#'
#' @return An `r8_text`, which the binding composes (`r8_workflow_text()`): the
#'   header, the call with its defaults, a row for each parameter, the result,
#'   the rules, and the steps.
#'
#' @keywords internal
#' @noRd
workflow_text <- function(x, full) {
  new_r8_text(r8_workflow_text(
    x,
    formal_defaults(x),
    check_flag(full, "full"),
    as.integer(getOption("width", 80L))
  ))
} # /R8::workflow_text


# %% format.r8_workflow ----
#' @rdname new_workflow
#' @param x A workflow.
#' @param form Character \{"text", "mermaid"\}: The lines of the print, or the
#'   workflow's Mermaid flowchart, as one string: a node for each parameter and
#'   each step, whose tooltip is the text of the step, and an arrow from each
#'   value to the step that reads it. A question is a hexagon, a map a stack, and
#'   the step that gives the result has a thick border. A dashed arrow states a
#'   condition. Where the text passes 50,000 characters, the most that Mermaid
#'   draws by default, a tooltip holds one line, or the steps have none.
#' @param full Logical: If `TRUE`, the text of a workflow of more than 12 steps
#'   gives every line of each step in place of one line.
#' @export
format.r8_workflow <- function(
  x,
  form = c("text", "mermaid"),
  ...,
  full = FALSE
) {
  mermaid <- !missing(form) &&
    check_string(form, "form", c("text", "mermaid")) == "mermaid"
  if (mermaid) {
    return(r8_workflow_mermaid(x))
  }
  format(workflow_text(x, full), ...)
} # /R8::format.r8_workflow


# %% print.r8_workflow ----
#' @rdname new_workflow
#' @export
print.r8_workflow <- function(x, ..., full = FALSE) {
  print(workflow_text(x, full), ...)
  invisible(x)
} # /R8::print.r8_workflow


# %% question ----
#' A question of a workflow
#'
#' In the body of a workflow ([new_workflow()]), `question()` is a step whose
#' value a person gives in a run: `review <- question(Review, show = table)`. A
#' call anywhere else is refused (`question_outside_workflow`). In the console,
#' the answer itself stands in place of the call: `agreed <- TRUE`.
#'
#' @param type Type: The type of the answer, a field type or an R8 type.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param show Any: The parameter, the earlier step, or the field of one that the
#'   question shows; `NULL` for none.
#'
#' @return In a workflow, the answer.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Review <- new_struct("Review", fields = list(agreed = type_logical()))
#' confirm <- new_workflow(
#'   "confirm",
#'   function(note = arg(type_character())) {
#'     review <- question(Review, show = note)
#'   }
#' )
#' options(op)
#'
#' @export
question <- function(type, ..., show = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  unwrap(r8_question_refusal())
} # /R8::question
