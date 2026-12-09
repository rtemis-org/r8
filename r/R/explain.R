# explain.R
# ::R8::
# 2026- EDG rtemis.org

# The plan of a call of a table function before it runs: r8explain(), and the
# plan's text, flowchart, and table of stages.
# spec: R8/raven#plans

# %% signal_explained ----
#' End the call that r8explain() runs, with its plan
#'
#' A refused plan raises the error that the call raises.
#'
#' @param plan List: The plan that the binding gives, or an `r8_refused`.
#' @param x Optional: The table, for the error of a refused plan.
#' @param functions Optional list: The typed functions that the call calls, by
#'   qualified name; `NULL` takes the plan's member `functions`, which the plan
#'   of a body in Rust holds.
#'
#' @return Does not return: signals an `r8_explained` condition.
#'
#' @keywords internal
#' @noRd
signal_explained <- function(plan, x = NULL, functions = NULL) {
  if (inherits(plan, "r8_refused")) {
    table_result(plan, x)
  }
  stop(structure(
    class = c("r8_explained", "condition"),
    list(
      message = "r8explain(): the plan of the call.",
      call = NULL,
      plan = plan,
      functions = functions %||% plan[["functions"]]
    )
  ))
} # /R8::signal_explained


# %% r8explain ----
#' The plan of a call of a table function, before it runs
#'
#' `r8explain(call)` takes a call of `r8map()`, `r8summarize()`, `r8set()`,
#' `r8join()`, `r8unpivot()`, or `r8pivot()`, unevaluated, and returns its plan: the stages of the call, where each runs, in
#' Rust or in R, the typed function that each calls and the language of its body,
#' the calls, and the stages that each reads. It evaluates the call's arguments in
#' the caller's frame, runs the function's checks, compiles its expressions against
#' the table, and numbers the groups of the rows, then stops before it evaluates a
#' row or calls a typed function. Numbering the groups reads the cells of the key
#' columns; [r8dry_run()] gives what a call would change from its checks, and
#' reads no cell of these three functions. For `r8join()`, it reads and matches
#' the keys and runs every check of the call, as the join does, then stops before
#' it pairs the rows: a call that the join refuses is refused with the same error.
#' For `r8unpivot()`, it runs every check of the call and reads the stacked
#' columns only to count the rows that `drop_missing` keeps. For `r8pivot()`, it
#' runs every check of the call, which reads the id columns and the names
#' column, and writes no cell.
#'
#' @section Stages:
#' A call over the columns of a table has the stages `check`, the checks of its
#' arguments, in R; `compile`, of its expressions against the table's columns;
#' `group`, of the rows by the key columns; `aggregate`, of the aggregates of the
#' dialect, which may run on worker threads; a `call` stage for each call of a typed
#' function in each expression, in the language of the function's body, with an
#' ordinal where an expression calls one function twice; `evaluate`, of the rows of
#' an expression that reads cells outside its aggregates and calls; and `assemble`,
#' of the result, in R. A stage's `inputs` are the stages whose results it reads: a
#' call whose arguments read an aggregate reads `aggregate`, `evaluate` reads the
#' aggregates and calls of the expressions of rows, and `assemble` reads the stages
#' that no other stage reads. A map over the items of a list or a vector has
#' `check`, `call`, and `assemble`, and R makes its calls. The engine of the call,
#' `"rust"`, `"r"`, or `"rust+r"`, is that of its evaluation and its calls, as the
#' messages of `r8map()` state it. Where a table function's checks call another,
#' the first that R8 enters is the call explained.
#'
#' A join has the stages `check`, in R; `encode`, of the keys of both tables, each
#' row's key as one number; `match`, of the rows of `y` that each row of `x`
#' matches, by an index of `y`: `"direct"` where the encoded keys of `y` span a
#' short range, by each key's offset from the least, `"hash"` otherwise, by a hash
#' table, and `"empty"` where every key of `y` is missing or `NaN`; `verify`, of the checks of
#' `relationship` and `must_match`, where the call checks a match; `pair`, of the
#' rows of the result; `gather`, of its columns, in Rust; and `assemble`, of the
#' value, in R. Each stage reads the one before. The call's `meta` holds the rows
#' of `x` (`rows`), of `y` (`rows_y`), and of the result (`rows_after`), the rows of
#' `x` that match none (`unmatched`), the result's columns, the index's kind
#' (`index`), and the keys; its plan hash covers both tables' declarations, the
#' keys that the call takes, from `by` or by default, and the arguments `how`,
#' `relationship`, `must_match`, and `suffix_y`.
#'
#' An unpivot has the stages `check`, in R; `unify`, of the stacked columns'
#' kinds, units, zones, and levels, and of their types into each value column's
#' type; `keep`, with `drop_missing` alone, of the rows of the long form that hold
#' a cell of a value column; `gather`, of the result's columns in the order
#' `row_order`, which labels it, in Rust; and `assemble`, of the value, in R.
#' Each stage reads the one before. The call's `meta` holds the rows of `x`
#' (`rows`) and of the result (`rows_after`) and the result's columns; its plan
#' hash covers the table's declaration and the arguments `columns`, `names_to`,
#' `values_to`, `labels`, `drop_missing`, and `row_order`.
#'
#' A pivot has the stages `check`, in R and in Rust, with the aggregates
#' compiled; `group`, of the rows by the id columns and by the names column;
#' `place`, of each row in its cell, with the result's columns, types, and
#' rules; `aggregate`, with `aggregates` alone, of the entries over the rows of
#' each cell and over no rows; `gather`, of the result's columns, in Rust; and
#' `assemble`, of the value, in R. Each stage reads the one before. The call's
#' `meta` holds the rows of `x` (`rows`) and of the result (`rows_after`) and
#' the result's columns; its plan hash covers the table's declaration and the
#' arguments `names_from`, `values_from`, `aggregates`, `by`, and `separator`.
#'
#' @section What a plan does not state:
#' What the body of a typed function in R does inside, and whether a body in Rust
#' calls R. `r8rust_signature()` writes the signature of a body in Rust for a
#' function whose body is in R.
#'
#' @param call A call of `r8map()`, `r8summarize()`, `r8set()`, `r8join()`,
#'   `r8unpivot()`, or `r8pivot()`, unevaluated.
#' @param x An `r8_plan`.
#' @param form Character \{"text", "mermaid"\}: The plan's headline and stages, or
#'   its Mermaid flowchart.
#' @param row.names,optional Not used.
#' @param ... Not used.
#'
#' @return An `r8_plan`: a list of `engine`, the languages of the call's work,
#'   `"rust"`, `"r"`, or `"rust+r"`; `headline`, the call's summary in the words
#'   of `r8map()`'s start line; and `nodes`, the call's node, then one node for
#'   each stage, each with the members of rtemis's session records: `node_id`
#'   (`"s1"`, `"s2"`, ...), `parent_id`, `kind` (the function's qualified name,
#'   such as `"R8::map"`, then `"r8.check"`, `"r8.compile"`, ...), `label`,
#'   `status` (`"pending"`), `t_start`, `t_end`, and `meta`. The call's `meta`
#'   holds the call, R8's version, the record's
#'   format, the plan hash, the threads, the platform, and each typed function's
#'   name and body's language with its body's identity: the package and its
#'   version, or, for a function of no package, `body_hash`, the SHA-256 of its
#'   body as R deparses it. The plan hash covers the table type's declaration, the
#'   expressions, the keys, and the typed functions' declarations, and not their
#'   bodies, so that it is the same for a body in R and in Rust. An equal plan
#'   hash, equal body identities, and equal inputs give an equal result. A stage's
#'   `meta` holds its engine, the stages that it reads (`inputs`), whether it may
#'   run on worker threads, and its counts; in the plan of a run, `busy`, the
#'   seconds that it worked, and, for a stage that failed, `message` and, where
#'   it has them, `group` and `row`, the group and its first row, from 1, or,
#'   for a map over items, `row`, the item.
#'   `as.data.frame()` gives one row for each stage:
#'   `node_id`, `stage`, `label`, `engine`, `function` and `language`, of the
#'   typed function that a `call` stage calls, `calls`, `threads`, `inputs`,
#'   `status`, and, for the plan of a run that [r8bench()] collects, `t_start`,
#'   `t_end`, and `busy`, seconds, which are `NA` before a run. `format(plan)`
#'   gives the lines that `print()` writes: the headline, each stage's engine and
#'   text in the plan's order, and, for a plan that calls a typed function, what
#'   the plan does not state; `format(plan, "mermaid")` gives the
#'   plan's Mermaid flowchart, as one string, in which each stage's class is its
#'   engine, `rust` or `r`.
#'
#' @export
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' m <- Raven(
#'   combo = c(1L, 1L, 2L, 2L),
#'   auc = c(0.81, 0.79, 0.85, 0.88),
#'   brier = c(0.16, 0.18, 0.14, 0.12)
#' )
#' spread <- new_function(
#'   "spread",
#'   function(x = arg(type_vec(type_double()))) max(x) - min(x),
#'   return_type = type_double()
#' )
#' plan <- r8explain(r8map(m, spread, by = "combo"))
#' plan
#' plan$engine
#' as.data.frame(plan)
#' cat(format(plan, "mermaid"))
#' options(op)
r8explain <- function(call) {
  e <- substitute(call)
  env <- parent.frame()
  if (!is.call(e)) {
    r8_fail("explain_call", received = e)
  }
  fn <- eval(e[[1L]], env)
  known <- list(
    r8map = r8map,
    r8summarize = r8summarize,
    r8set = r8set,
    r8join = r8join,
    r8unpivot = r8unpivot,
    r8pivot = r8pivot
  )
  which <- names(known)[vapply(known, identical, NA, fn)]
  if (length(which) == 0L) {
    r8_fail("explain_call", received = e)
  }
  # The arguments evaluate before the call, so that a table function in an
  # argument runs and only the outer call is explained. The call reads them as
  # variables of a frame of its own, so that its call holds names and not the
  # values of whole tables.
  args <- as.list(e)[-1L]
  frame <- new.env(parent = env)
  held <- paste0(".r8_arg", seq_along(args))
  for (i in seq_along(args)) {
    assign(held[[i]], eval(args[[i]], env), envir = frame)
  }
  # A function with a companion runs it in place of its body, with the same
  # checks (`companion()`); a benchmark records no plan of it.
  explain <- companion_of(fn, "explain")
  if (!is.null(explain)) {
    collected <- r8_bench_collect(FALSE)
    on.exit(r8_bench_collect(collected), add = TRUE)
  }
  assign(".r8_fn", explain %||% fn, envir = frame)
  run <- as.call(c(
    list(as.name(".r8_fn")),
    stats::setNames(lapply(held, as.name), names(args))
  ))
  depth <- .r8_watch[["depth"]]
  .r8_watch[["explaining"]] <- TRUE
  .r8_watch[["depth"]] <- 0L
  on.exit(
    {
      .r8_watch[["explaining"]] <- NULL
      .r8_watch[["depth"]] <- depth
      .r8_watch[["label"]] <- NULL
    },
    add = TRUE
  )
  ended <- tryCatch(
    {
      eval(run, frame)
      NULL
    },
    r8_explained = identity
  )
  if (is.null(ended)) {
    r8_fail("explain_ended", called = which)
  }
  plan_of(ended[["plan"]][["nodes"]], e, ended[["functions"]])
} # /R8::r8explain


# %% plan_of ----
#' The plan of a call, with the facts of R in the call's node
#'
#' @param nodes List: The nodes that the binding gives.
#' @param call Call: The call explained.
#' @param functions Optional list: The typed functions that the call calls, by
#'   qualified name.
#'
#' @return An `r8_plan`.
#'
#' @keywords internal
#' @noRd
plan_of <- function(nodes, call, functions = NULL) {
  meta <- nodes[[1L]][["meta"]]
  if (!is.null(call)) {
    meta[["call"]] <- paste(deparse(call, width.cutoff = 500L), collapse = " ")
  }
  meta[["r8_version"]] <- as.character(getNamespaceVersion("R8"))
  meta[["platform"]] <- R.version[["platform"]]
  # A body's identity: the package in whose namespace its closure is defined,
  # with the package's version, or, for a function of no package, such as one
  # of the global environment, the SHA-256 of the closure's body as R deparses
  # it.
  meta[["functions"]] <- lapply(meta[["functions"]], function(f) {
    f[c("package", "version", "body_hash")] <- NULL
    closure <- functions[[f[["name"]]]]
    if (!is.function(closure)) {
      return(f)
    }
    home <- topenv(environment(closure))
    if (isNamespace(home)) {
      f[["package"]] <- unname(getNamespaceName(home))
      f[["version"]] <- as.character(getNamespaceVersion(home))
    } else {
      f[["body_hash"]] <- r8_text_hash(paste(
        deparse(body(closure), width.cutoff = 500L),
        collapse = "\n"
      ))
    }
    f
  })
  nodes[[1L]][["meta"]] <- meta
  structure(
    list(
      engine = meta[["engine"]],
      headline = r8_plan_text(nodes, "headline"),
      nodes = nodes
    ),
    class = "r8_plan"
  )
} # /R8::plan_of


# %% as.data.frame.r8_plan ----
#' @rdname r8explain
#' @export
as.data.frame.r8_plan <- function(x, row.names = NULL, optional = FALSE, ...) {
  stages <- x[["nodes"]][-1L]
  meta <- function(name, empty) {
    vapply(stages, function(s) s[["meta"]][[name]] %||% empty, empty)
  }
  out <- list(
    node_id = vapply(stages, `[[`, "", "node_id"),
    stage = sub("^r8[.]", "", vapply(stages, `[[`, "", "kind")),
    label = vapply(stages, `[[`, "", "label"),
    engine = meta("engine", NA_character_),
    `function` = meta("function", NA_character_),
    language = meta("language", NA_character_),
    calls = as.integer(vapply(
      stages,
      function(s) as.numeric(s[["meta"]][["calls"]] %||% NA_real_),
      0
    )),
    threads = meta("threads", NA),
    inputs = vapply(
      stages,
      function(s) paste(unlist(s[["meta"]][["inputs"]]), collapse = ", "),
      ""
    ),
    status = vapply(stages, `[[`, "", "status"),
    t_start = vapply(stages, function(s) s[["t_start"]] %||% NA_real_, 0),
    t_end = vapply(stages, function(s) s[["t_end"]] %||% NA_real_, 0),
    busy = vapply(
      stages,
      function(s) as.numeric(s[["meta"]][["busy"]] %||% NA_real_),
      0
    )
  )
  as.data.frame(out, stringsAsFactors = FALSE, optional = TRUE)
} # /R8::as.data.frame.r8_plan


# %% format.r8_plan ----
#' @rdname r8explain
#' @export
format.r8_plan <- function(x, form = c("text", "mermaid"), ...) {
  form <- match.arg(form)
  if (form == "mermaid") {
    return(r8_plan_text(x[["nodes"]], "mermaid"))
  }
  r8_plan_lines(x[["nodes"]], x[["headline"]])
} # /R8::format.r8_plan


# %% print.r8_plan ----
#' @rdname r8explain
#' @export
print.r8_plan <- function(x, ...) print_lines(x)
