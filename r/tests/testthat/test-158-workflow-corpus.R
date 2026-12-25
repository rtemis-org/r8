# test-158-workflow-corpus.R
# ::R8::
# 2026- EDG rtemis.org

# The cases of `step_facts` and `constant_type` of the conformance corpus, run
# in R. A case of `step_facts` is written as the body of a workflow, which
# `new_workflow()` declares as the case states it, and whose lines R then
# evaluates: the type and the columns of each result are those of one of the
# values that the case expects. A source package has no corpus, so the tests
# skip outside the repository.

# The value of `expr`, which declares in the namespace `ns`.
in_namespace <- function(ns, expr) {
  op <- options(r8.namespace = ns)
  on.exit(options(op))
  expr
}

# The field type of `type`, a type as the IR writes it.
ir_type <- function(type) {
  if (identical(type[["kind"]], "named")) {
    return(structure(
      function(...) NULL,
      class = c("r8_table_type", "r8_type", "function"),
      r8_name = type[["name"]]
    ))
  }
  structure(type, class = "r8_field_type")
}

# The R code of a path, `a$b`.
path_code <- function(path) {
  Reduce(
    function(of, field) call("$", of, as.name(field)),
    path[-1L],
    as.name(path[[1L]])
  )
}

# The R code of an expression of the rule dialect.
logic_code <- function(x) {
  if (!is.list(x)) {
    return(x)
  }
  if (identical(names(x), "val")) {
    return(path_code(x[["val"]]))
  }
  # The IR writes R's `==` as `===`.
  op <- sub("===", "==", names(x), fixed = TRUE)
  as.call(c(as.name(op), lapply(x[[1L]], logic_code)))
}

# The R code of a constant that holds a type: the name of a declared type, or the
# call of the constructor of a type without members.
type_code <- function(type) {
  if (identical(type[["kind"]], "named")) {
    return(as.name(sub("^lab::", "", type[["name"]])))
  }
  call(paste0("type_", type[["kind"]]))
}

# The R code of an argument of a step.
argument_code <- function(x) {
  if (identical(x[["kind"]], "source")) {
    return(path_code(x[["path"]]))
  }
  if (identical(x[["kind"]], "function")) {
    return(as.name(sub("^lab::", "", x[["name"]])))
  }
  constant_code(x[["constant"]])
}

# The R code of a constant.
constant_code <- function(constant) {
  switch(
    constant[["kind"]],
    value = {
      value <- constant[["value"]]
      if (is.list(value)) as.call(c(quote(c), value)) else value
    },
    type = type_code(constant[["type"]]),
    list = {
      items <- constant[["items"]]
      names <- vapply(items, function(i) i[["name"]] %||% "", "")
      items <- lapply(items, function(i) constant_code(i[["constant"]]))
      as.call(c(quote(list), stats::setNames(items, names)))
    },
    rule = call("rule", logic_code(constant[["rule"]][["invariant"]])),
    each = {
      each <- constant[["expr"]][["each"]]
      as.call(c(quote(each), stats::setNames(each[[2L]], each[[1L]])))
    }
  )
}

# The R code of the value of a step.
value_code <- function(x) {
  switch(
    x[["kind"]],
    earlier = path_code(x[["path"]]),
    `if` = as.call(c(
      quote(`if`),
      logic_code(x[["condition"]]),
      value_code(x[["then"]]),
      if (!is.null(x[["otherwise"]])) value_code(x[["otherwise"]])
    )),
    call = {
      name <- sub("^.*::", "", x[["callee"]][["name"]])
      own <- startsWith(x[["callee"]][["name"]], "R8::")
      exported <- paste0("r8", name)
      f <- if (!own) {
        as.name(name)
      } else if (exported %in% getNamespaceExports("R8")) {
        as.name(exported)
      } else {
        call(":::", quote(R8), as.name(name))
      }
      args <- lapply(x[["args"]], function(a) argument_code(a[["value"]]))
      names(args) <- vapply(x[["args"]], `[[`, "", "name")
      as.call(c(f, args))
    }
  )
}

# The functions of the suite, whose declarations are those of its IR.
lab_functions <- function(ir) {
  bodies <- list(
    mean_of = function(x) mean(x),
    halve = function(x) x / 2,
    report = function(x) {
      r8_new_value(list(best = 1, rows = x), "lab::Report", "")
    },
    trial_of = function(x) x[["rows"]]
  )
  out <- lapply(ir[["functions"]], function(f) {
    fn <- bodies[[f[["name"]]]]
    params <- f[["params"]]
    formals(fn) <- stats::setNames(
      lapply(params, function(p) call("arg", ir_type(p[["type"]]))),
      vapply(params, `[[`, "", "name")
    )
    in_namespace(
      "lab",
      new_function(f[["name"]], fn, return_type = ir_type(f[["return_type"]]))
    )
  })
  stats::setNames(out, vapply(ir[["functions"]], `[[`, "", "name"))
}

# How the result `x` of a step differs from `fact`, a value of a case, as text;
# `NULL` where it agrees.
fact_problem <- function(x, fact) {
  type <- fact[["type"]]
  is_table <- inherits(x, "r8_table")
  if (identical(type[["kind"]], "dyn")) {
    if (!is_table) {
      return("it is no table")
    }
  } else if (identical(type[["kind"]], "named")) {
    if (!identical(class(x)[[1L]], type[["name"]])) {
      return(paste0("its type is ", class(x)[[1L]]))
    }
  } else {
    same <- in_namespace(
      "lab",
      new_function(
        "same",
        as.function(list(x = call("arg", ir_type(type)), quote(x)))
      )
    )
    if (!identical(same(x), x)) {
      return("it is stored in another form than its type's")
    }
  }
  if (!is_table) {
    return(NULL)
  }
  columns <- fact[["columns"]]
  names <- vapply(columns, `[[`, "", "name")
  always <- vapply(columns, `[[`, NA, "always")
  if (!all(names[always] %in% names(x))) {
    return("it lacks a column that it always has")
  }
  # The order of the columns of any table is that of its type, unknown here.
  agrees <- if (identical(type[["kind"]], "dyn")) {
    all(names(x) %in% names)
  } else {
    identical(names(x), intersect(names, names(x)))
  }
  if (fact[["known"]] && !agrees) {
    return(paste0("its columns are ", paste(names(x), collapse = ", ")))
  }
  held <- r8columns(x)
  for (column in columns[names %in% names(x)]) {
    if (is.null(column[["type"]])) {
      next
    }
    of <- held[["type"]][[match(column[["name"]], held[["name"]])]]
    want <- r8_type_notation(ir_type(column[["type"]]))
    if (!identical(of, want)) {
      return(paste0("column ", column[["name"]], " is ", of, ", not ", want))
    }
  }
  NULL
}

test_that("the result of each verb agrees with the facts of its step", {
  dir <- corpus_dir("declare")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  suite <- corpus_suites(dir)[["step-facts.json"]]
  report <- corpus_report("step-facts", "step_facts")
  versions <- corpus_declare(suite[["ir"]])
  functions <- lab_functions(suite[["ir"]])
  # The steps that write a file name it alone.
  files <- tempfile("step-facts")
  dir.create(files)
  wd <- setwd(files)
  on.exit({
    setwd(wd)
    unlink(files, recursive = TRUE)
  })
  # A line names a type by its object.
  types <- lapply(suite[["ir"]][["types"]], function(t) {
    make_type(
      paste0("lab::", t[["name"]]),
      paste0("r8_", t[["kind"]], "_type")
    )
  })
  names(types) <- vapply(suite[["ir"]][["types"]], `[[`, "", "name")
  for (case in suite[["cases"]]) {
    key <- report[["start"]]("declare/step-facts.json", case)
    w <- case[["input"]][["workflows"]][[1L]]
    args <- lapply(case[["options"]][["args"]], function(a) {
      if (is.character(a[["type"]])) {
        corpus_value(a[["document"]], a[["type"]], versions)
      } else {
        conform_object(a[["document"]])
      }
    })
    lines <- lapply(w[["steps"]], function(s) {
      call("<-", as.name(s[["name"]]), value_code(s[["value"]]))
    })
    fn <- function() NULL
    formals(fn) <- stats::setNames(
      lapply(w[["params"]], function(p) call("arg", ir_type(p[["type"]]))),
      vapply(w[["params"]], `[[`, "", "name")
    )
    body(fn) <- as.call(c(quote(`{`), lines))
    env <- list2env(c(functions, types), parent = environment())
    environment(fn) <- env
    report[["run"]]({
      in_namespace("lab", new_workflow(w[["name"]], fn))
      held <- r8_workflow_ir("lab::w")
      expect_identical(
        table_canon(held[["steps"]]),
        table_canon(w[["steps"]]),
        info = key
      )
      list2env(args, envir = env)
      for (i in seq_along(lines)) {
        x <- suppressMessages(eval(lines[[i]][[3L]], env))
        assign(w[["steps"]][[i]][["name"]], x, envir = env)
        fact <- case[["expect"]][["steps"]][[i]]
        if (is.null(x)) {
          expect_true(fact[["absent"]], info = key)
          next
        }
        problems <- lapply(fact[["values"]], fact_problem, x = x)
        expect_true(
          any(vapply(problems, is.null, NA)),
          info = paste(key, fact[["name"]], toString(unlist(problems)))
        )
      }
    })
  }
  report[["close"]]()
})

test_that("a constant has the type that the corpus infers for its value", {
  dir <- corpus_dir("declare")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  suite <- corpus_suites(dir)[["constant-types.json"]]
  report <- corpus_report("constant-types", "constant_type")
  for (case in suite[["cases"]]) {
    key <- report[["start"]]("declare/constant-types.json", case)
    if (report[["skip_listed"]]()) {
      next
    }
    input <- case[["input"]]
    # A struct's field holds the value as its type stores it.
    holder <- list(
      kind = "struct",
      name = "Holder",
      description = "",
      version = 1L,
      fields = list(list(name = "v", type = input[["type"]], description = ""))
    )
    versions <- corpus_declare(list(namespace = "held", types = list(holder)))
    v <- corpus_value(list(v = input[["document"]]), "held::Holder", versions)
    v <- v[["v"]]
    report[["run"]]({
      in_namespace("held", {
        takes <- new_function(
          "takes",
          function(x = NULL) 1,
          return_type = type_double()
        )
        new_workflow("w", function(n = arg(type_double())) a <- takes(val(v)))
      })
      step <- r8_workflow_ir("held::w")[["steps"]][[1L]][["value"]]
      constant <- step[["args"]][[1L]][["value"]][["constant"]]
      expect_identical(
        table_canon(constant[["type"]]),
        table_canon(case[["expect"]][["type"]]),
        info = key
      )
    })
  }
  report[["close"]]()
})
