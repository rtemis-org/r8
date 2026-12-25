# test-158-workflows.R
# ::R8::
# 2026- EDG rtemis.org

# Workflows: new_workflow(), the walk of its body, and question().

# The functions, the types, and the generic that the workflows below call.
steps <- declare_in("wf", {
  list(
    read = new_function(
      "read",
      function(path = arg(type_character())) data.frame(a = 1),
      return_type = type_table()
    ),
    size = new_function(
      "size",
      function(x = arg(type_table()), by = arg(type_double(), 1)) nrow(x) * by,
      return_type = type_double()
    ),
    double_it = new_function(
      "double_it",
      function(x = arg(type_double())) 2 * x,
      return_type = type_double()
    ),
    total = new_function(
      "total",
      function(x = arg(type_vec(type_double()))) sum(x),
      return_type = type_double()
    ),
    untyped = new_function(
      "untyped",
      function(x = arg(type_double())) x
    ),
    Pair = new_struct(
      "Pair",
      fields = list(a = type_double(), b = type_double())
    ),
    Shape = new_enum(
      "Shape",
      variants = list(
        Circle = variant(fields = list(r = type_double())),
        Empty = variant()
      )
    ),
    plain = function(x, times = 2) x * times
  )
})

# The workflow "w" of the body `fn`, whose functions are those of `steps`.
workflow_of <- function(fn, ...) {
  op <- options(r8.namespace = "wf")
  on.exit(options(op))
  environment(fn) <- list2env(steps, parent = globalenv())
  new_workflow("w", fn, ...)
}

# The message of the refusal `code` of the workflow of `fn`.
refused <- function(code, fn, ...) {
  e <- expect_error(workflow_of(fn, ...), class = "r8_error_declaration_failed")
  expect_match(conditionMessage(e), paste0("[", code, "]"), fixed = TRUE)
  conditionMessage(e)
}

test_that("a workflow declares its steps and evaluates none", {
  ran <- FALSE
  probe <- declare_in("wf", {
    new_function(
      "probe",
      function(x = arg(type_double())) {
        ran <<- TRUE
        x
      },
      return_type = type_double()
    )
  })
  w <- declare_in("wf", {
    new_workflow("runs_nothing", function(x = arg(type_double(), 2)) {
      result <- probe(x)
    })
  })
  expect_false(ran)
  expect_s3_class(w, c("r8_workflow", "function"), exact = TRUE)
  expect_identical(attr(w, "r8_workflow"), "wf::runs_nothing")
  expect_identical(formals(w), as.pairlist(alist(x = 2)))
  e <- expect_error(w(1), class = "r8_error_workflow_not_run")
  expect_match(conditionMessage(e), "runs_nothing", fixed = TRUE)
  # The refusal precedes the evaluation of every argument.
  expect_error(w(stop("evaluated")), class = "r8_error_workflow_not_run")
})

test_that("a step calls a function, a verb of R8, a constructor, and a question", {
  w <- workflow_of(function(
    path = arg(type_character()),
    k = arg(type_double())
  ) {
    raw <- read(path)
    few <- r8select(raw, "a")
    n <- size(few, by = k)
    pair <- Pair(a = n, b = -1)
    twice <- double_it(pair$a)
    round <- Shape@Circle(r = twice)
    fine <- R8::question(Pair, show = raw)
    sum <- total(c(1, 2))
  })
  expect_s3_class(w, "r8_workflow")
})

test_that("`=`, `->`, parentheses, and braces read as R reads them", {
  expect_s3_class(
    workflow_of(function(x = arg(type_double())) {
      a <- double_it(x)
      double_it(a) -> b
      d <- (double_it(b))
      e <- {
        double_it(d)
      }
    }),
    "r8_workflow"
  )
  # A body of one line needs no braces.
  expect_s3_class(
    workflow_of(function(x = arg(type_double())) a <- double_it(x)),
    "r8_workflow"
  )
})

test_that("a step stands under a condition", {
  w <- workflow_of(function(x = arg(type_double())) {
    a <- if (x > 1) double_it(x) else x
    if (a > 2) {
      b <- double_it(a)
    } else {
      b <- total(c(1, 2))
    }
  })
  expect_s3_class(w, "r8_workflow")
})

test_that("each form that no step holds is refused", {
  form <- function(fn) refused("workflow_form", fn)
  expect_match(
    form(function(x = arg(type_double())) a <- double_it(double_it(x))),
    "double_it()",
    fixed = TRUE
  )
  expect_match(
    form(function(x = arg(type_double())) double_it(x)),
    "double_it(x)",
    fixed = TRUE
  )
  expect_match(
    form(function(x = arg(type_double())) a <- x + 1),
    "`+`",
    fixed = TRUE
  )
  expect_match(
    form(function(x = arg(type_double())) a <- x[1]),
    "index",
    fixed = TRUE
  )
  form(function(x = arg(type_double())) {
    for (i in 1:3) {
      a <- double_it(x)
    }
  })
  form(function(x = arg(type_double())) return(double_it(x)))
  form(function(x = arg(type_double())) a <- function(y) y)
  form(function(x = arg(type_double())) x$b <- double_it(x))
  form(function(x = arg(type_double())) a <- x %>% double_it())
  form(function(x = arg(type_double())) a <- x |> double_it() |> double_it())
  form(function(x = arg(type_double())) a <- b <- double_it(x))
  form(function(x = arg(type_double())) a <- double_it(x, ))
  form(function(x = arg(type_double())) a <<- double_it(x))
  form(function(x = arg(type_double())) {})
})

test_that("a call names what the function's environment binds", {
  callee <- function(fn) refused("workflow_callee", fn)
  expect_match(
    callee(function(x = arg(type_double())) a <- plain(x)),
    "plain <- new_function(\"plain\", function(x = arg(...), times = arg(..., default = 2))",
    fixed = TRUE
  )
  expect_match(
    callee(function(x = arg(type_double())) a <- untyped(x)),
    "return_type",
    fixed = TRUE
  )
  expect_match(
    callee(function(x = arg(type_double())) a <- doubel_it(x)),
    "double_it",
    fixed = TRUE
  )
  expect_match(
    callee(function(x = arg(type_double())) a <- sum(x)),
    "function without types",
    fixed = TRUE
  )
  callee(function(x = arg(type_double())) a <- stats::median(x))
  callee(function(x = arg(type_double())) a <- R8::no_such(x))
  inner <- workflow_of(function(x = arg(type_double())) a <- double_it(x))
  fn <- function(x = arg(type_double())) a <- inner(x)
  environment(fn) <- list2env(list(inner = inner), parent = globalenv())
  e <- expect_error(
    declare_in("wf", new_workflow("outer", fn)),
    class = "r8_error_declaration_failed"
  )
  expect_match(conditionMessage(e), "which is a workflow", fixed = TRUE)
})

test_that("a name that is no parameter and no earlier step is refused", {
  y <- 1
  source <- function(fn) refused("workflow_source", fn)
  source(function(x = arg(type_double())) a <- double_it(z))
  source(function(x = arg(type_double())) a <- double_it(T))
  source(function(x = arg(type_double())) {
    a <- double_it(b)
    b <- double_it(x)
  })
})

test_that("no lookup reads an object of a parameter's or a step's name", {
  env <- list2env(steps, parent = globalenv())
  delayedAssign("x", stop("forced"), assign.env = env)
  makeActiveBinding("a", function() stop("read"), env)
  fn <- function(x = arg(type_double())) {
    a <- double_it(x)
    b <- double_it(a)
  }
  environment(fn) <- env
  expect_s3_class(declare_in("wf", new_workflow("unread", fn)), "r8_workflow")
})

test_that("question() of another origin is refused, and R8's needs no attachment", {
  fn <- function(x = arg(type_double())) a <- question(Pair)
  environment(fn) <- list2env(steps["Pair"], parent = baseenv())
  formals(fn) <- alist(x = R8::arg(R8::type_double()))
  expect_s3_class(declare_in("wf", new_workflow("asks", fn)), "r8_workflow")
  environment(fn) <- list2env(
    list(question = function(...) "own"),
    parent = globalenv()
  )
  e <- expect_error(
    declare_in("wf", new_workflow("asks", fn)),
    class = "r8_error_word_ambiguous"
  )
  expect_match(conditionMessage(e), "R8::question()", fixed = TRUE)
})

test_that("question() outside a workflow says to assign the answer", {
  e <- expect_error(
    question(type_logical()),
    class = "r8_error_question_outside_workflow"
  )
  expect_match(conditionMessage(e), "assign the answer", fixed = TRUE)
  expect_error(
    question(stop("evaluated")),
    class = "r8_error_question_outside_workflow"
  )
})

test_that("the parts of a call are refused as those of new_function() are", {
  ok <- function(x = arg(type_double())) a <- double_it(x)
  refused("workflow_param_untyped", function(x) a <- double_it(x))
  expect_error(
    declare_in("wf", new_workflow(1, ok)),
    class = "r8_error"
  )
  expect_error(declare_in("wf", new_workflow("w", 1)), class = "r8_error")
  expect_error(
    workflow_of(ok, 1),
    class = "r8_error_call_arguments_unmatched"
  )
  # A workflow shares no name with a function.
  environment(ok) <- list2env(steps, parent = globalenv())
  expect_error(
    declare_in("wf", new_workflow("double_it", ok)),
    class = "r8_error"
  )
})
