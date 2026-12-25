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
#' @param name Character: The workflow's name, an R8 name, under which it is
#'   registered.
#' @param fn Function: The function, whose formals declare the parameters, each
#'   with its type, and whose body holds the steps. It takes [arg()] as a formal's
#'   default and [question()] in its body. A bare call of either is refused where
#'   it finds a function of that name other than R8's (`word_ambiguous`): write
#'   `R8::arg()` or `R8::question()`.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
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
#' @return The workflow, of class `r8_workflow`, with the formals of `fn`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' double_it <- new_function(
#'   "double_it",
#'   function(x = arg(type_double())) 2 * x,
#'   return_type = type_double()
#' )
#' four_times <- new_workflow(
#'   "four_times",
#'   function(x = arg(type_double())) {
#'     twice <- double_it(x)
#'     result <- double_it(twice)
#'   },
#'   return_type = type_double()
#' )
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
#' loads the packages whose declarations its steps reach, and checks its steps against the declarations of this session where one
#' differs from what the workflow was declared with.
#'
#' @param qname Character: The workflow's qualified name.
#'
#' @return Never; raises `workflow_not_run`, after a message that names what
#'   changed, `workflow_changed` where the steps do not fit it, or
#'   `function_package_load_failed` where such a package does not load.
#'
#' @keywords internal
#' @noRd
refuse_workflow_run <- function(qname) {
  lacking <- r8_workflow_packages(qname)
  if (is.null(lacking)) {
    register_carried(qname, sys.function(sys.parent()), function(record) {
      unwrap(r8_declare_workflow_record(record))
    })
    lacking <- r8_workflow_packages(qname)
  }
  if (is.null(lacking)) {
    unregistered_function_abort(qname)
  }
  # A package that writes `pkg::f()` in a step does not load `pkg` by it.
  for (i in seq_along(lacking[["packages"]])) {
    load_provider(lacking[["names"]][[i]], lacking[["packages"]][[i]])
  }
  used <- r8_workflow_use(qname)
  r8_note(used[["messages"]])
  unwrap(used[["refusal"]])
} # /R8::refuse_workflow_run


# %% question ----
#' A question of a workflow
#'
#' In the body of a workflow ([new_workflow()]), `question()` is a step whose
#' value a person gives in a run: `review <- question(Review, show = table)`. A
#' call anywhere else is refused (`question_outside_workflow`). In the console,
#' the answer is assigned to the step's name.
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
