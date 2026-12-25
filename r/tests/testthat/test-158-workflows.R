# test-158-workflows.R
# ::R8::
# 2026- EDG rtemis.org

# Workflows: new_workflow(), the walk of its body, and question().

# The functions, the types, and the generic that the workflows below call.
steps <- declare_in("wf", {
  Pair <- new_struct(
    "Pair",
    fields = list(a = type_double(), b = type_double())
  )
  Shape <- new_enum(
    "Shape",
    variants = list(
      Circle = variant(fields = list(r = type_double())),
      Empty = variant()
    )
  )
  list(
    Pair = Pair,
    Shape = Shape,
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
    keep = new_function(
      "keep",
      function(
        x = arg(type_double()),
        any = NULL,
        v = arg(optional(type_vec(type_double())), NULL),
        d = arg(optional(type_vec(type_date())), NULL),
        p = arg(optional(Pair), NULL),
        s = arg(optional(Shape), NULL)
      ) {
        x
      },
      return_type = type_double()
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
    kept <- r8to_raven(raw)
    few <- r8select(kept, "a")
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
  expect_match(
    conditionMessage(e),
    "write the answer itself in place of the call, such as `agreed <- TRUE`",
    fixed = TRUE
  )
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

# The types that the steps give and take.

test_that("a step whose value never fits is refused, with both ends named", {
  said <- refused(
    "workflow_type_mismatch",
    function(path = arg(type_character())) {
      a <- double_it(path)
    }
  )
  expect_match(
    said,
    "`x` of `double_it()` in step `a` must be double, not character, which `path` holds;",
    fixed = TRUE
  )
  said <- refused(
    "workflow_type_mismatch",
    function(path = arg(type_character())) {
      a <- read(path)
      b <- double_it(a)
    }
  )
  expect_match(said, "which step `a` gives; give another value", fixed = TRUE)
})

test_that("a data frame at a verb of R8's tables is told how to become one", {
  said <- refused("workflow_type_mismatch", function(t = arg(type_table())) {
    a <- r8filter(t, rule(age > 1))
  })
  expect_match(
    said,
    "add a step that converts it with `r8to_raven()`, or declare `t` as an R8 table",
    fixed = TRUE
  )
})

test_that("a step with two sides fits on each, or on one under a condition", {
  sides <- function(
    x = arg(type_double()),
    path = arg(type_character()),
    known = arg(type_logical())
  ) {
    a <- if (known) double_it(x) else read(path)
  }
  plain <- sides
  body(plain)[[3L]] <- quote(b <- double_it(a))
  said <- refused("workflow_type_mismatch", plain)
  expect_match(said, "which the `else` part of step `a` gives;", fixed = TRUE)
  conditional <- sides
  body(conditional)[[3L]] <- quote(b <- if (known) double_it(a) else size(a))
  expect_s3_class(workflow_of(conditional), "r8_workflow")
})

test_that("a field that a step's value lacks is refused", {
  of <- function(field) {
    fn <- function(x = arg(type_double())) {
      a <- Pair(a = x, b = x)
    }
    body(fn)[[3L]] <- call(
      "<-",
      quote(b),
      call("double_it", call("$", quote(a), as.name(field)))
    )
    fn
  }
  expect_s3_class(workflow_of(of("b")), "r8_workflow")
  said <- refused("workflow_source", of("zz"))
  expect_match(said, "with the fields `a` and `b`", fixed = TRUE)
})

test_that("a last step that never fits `return_type` is refused", {
  ok <- function(x = arg(type_double())) a <- double_it(x)
  expect_s3_class(workflow_of(ok, return_type = type_double()), "r8_workflow")
  said <- refused("workflow_result", ok, return_type = type_character())
  expect_match(
    said,
    "must give character, as `return_type` states, not double, which its last step, `a`, gives;",
    fixed = TRUE
  )
})

# R's typed functions are the oracle: a value that a parameter takes has a type
# whose step no workflow refuses there. A class of R implements a trait by an
# impl that R alone holds.
test_that("no workflow refuses a value that the function takes", {
  op <- options(r8.namespace = "wfo")
  on.exit(options(op))
  Visits <- new_table_type("Visits", columns = list(age = type_double()))
  Point <- new_struct("Point", fields = list(x = type_double()))
  shown <- generic("shown", params(x), return_type = type_character())
  implement(shown, "data.frame") <- function(x) "a data frame"
  implement(shown, Point) <- function(x) "a point"
  types <- list(
    double = type_double(),
    integer = type_integer(),
    text = type_character(),
    texts = type_vec(type_character()),
    frame = type_table(columns = list(age = type_double())),
    visits = Visits,
    point = Point,
    table = type_dyn(Table),
    tabular = type_dyn(Tabular),
    shown = type_dyn(shown),
    lm = host_class("lm"),
    semi = type_semi_structured()
  )
  frame <- data.frame(age = c(40, 52))
  values <- list(
    double = 2,
    integer = 2L,
    text = "a",
    texts = c("a", "b"),
    frame = frame,
    visits = Visits(age = c(40, 52)),
    point = Point(x = 1),
    table = Visits(age = 40),
    tabular = frame,
    shown = frame,
    lm = lm(dist ~ speed, cars),
    semi = "a"
  )
  takes <- lapply(names(types), function(n) {
    fn <- function(x) TRUE
    formals(fn)$x <- bquote(arg(.(types[[n]])))
    new_function(paste0("takes_", n), fn, return_type = type_logical())
  })
  names(takes) <- names(types)
  taken <- 0L
  for (have in names(types)) {
    for (want in names(types)) {
      passes <- tryCatch(
        suppressMessages(takes[[want]](values[[have]])),
        r8_error = function(e) FALSE
      )
      if (!passes) {
        next
      }
      taken <- taken + 1L
      fn <- function(x) NULL
      formals(fn)$x <- bquote(arg(.(types[[have]])))
      body(fn) <- quote(a <- take(x))
      environment(fn) <- list2env(
        list(take = takes[[want]]),
        parent = globalenv()
      )
      expect_s3_class(new_workflow("w", fn), "r8_workflow")
    }
  }
  expect_gt(taken, length(types))
})

# Constants, val(), and conditions.

# The workflow of a call of `keep()` whose arguments, given after `x`, are
# those of `...`, and the message of its refusal `code`.
keep_call <- function(...) {
  e <- as.call(c(quote(keep), quote(x), eval(substitute(alist(...)))))
  fn <- function(x = arg(type_double())) NULL
  body(fn) <- call("<-", quote(a), e)
  fn
}
accepts <- function(...) {
  expect_s3_class(workflow_of(keep_call(...)), "r8_workflow")
}
refuses <- function(..., code = "workflow_constant") {
  refused(code, keep_call(...))
}

test_that("a constant is a value that the code writes", {
  accepts(any = 1)
  accepts(any = -1L)
  accepts(any = "a")
  accepts(any = TRUE)
  accepts(v = NULL)
  accepts(v = c(1, 2.5))
  accepts(any = list(1, "a", list(TRUE)))
  accepts(any = type_double(min = 0))
  accepts(p = Pair(a = 1, b = -2))
  accepts(s = Shape@Circle(r = 1))
  accepts(s = Shape@Empty)
})

test_that("rule(), calc(), and each() are constants of the verbs", {
  w <- workflow_of(function(t = arg(type_dyn(Table))) {
    adults <- r8filter(t, rule(age >= 18))
    means <- r8summarize(adults, list(m = calc(mean(age))), by = "group")
    some <- r8select(t, each(starts_with = "a"))
  })
  expect_s3_class(w, "r8_workflow")
  # A refusal of the word itself is raised as it is, with the line of its step
  # as its call.
  e <- expect_error(
    workflow_of(function(t = arg(type_dyn(Table))) {
      a <- r8filter(t, rule(age == NA))
    }),
    class = "r8_error_rule_compares_na"
  )
  expect_identical(
    conditionCall(e),
    quote(a <- r8filter(t, rule(age == NA)))
  )
})

test_that("val() gives the value that an object has at the declaration", {
  limit <- 18
  day <- as.Date("2024-01-02")
  env <- list2env(
    c(steps, limit = limit, list(day = day)),
    parent = globalenv()
  )
  declare <- function(fn) {
    environment(fn) <- env
    declare_in("wf", new_workflow("w", fn))
  }
  reads <- function(t = arg(type_dyn(Table)), x = arg(type_double())) {
    a <- r8filter(t, rule(age > val(limit)))
    b <- keep(val(limit), any = val(factor("a")), d = val(day))
    d <- if (x > val(limit)) double_it(x) else x
    e <- keep(x, d = c(val(day), val(day)), v = c(val(limit), 2, NULL))
  }
  expect_s3_class(declare(reads), "r8_workflow")
})

test_that("an expression that reads a parameter or a step is no constant", {
  expect_match(
    refuses(any = val(x)),
    "not an expression that reads `x`, which has no value until the workflow runs",
    fixed = TRUE
  )
  refuses(any = val(x + 1))
  # The name of a field, of a package's object, and in quote() is no read.
  accepts(any = val(list(x = 1)$x))
  expect_no_match(refuses(any = val(quote(x))), "reads", fixed = TRUE)
  expect_match(
    refused(
      "workflow_constant",
      function(
        t = arg(type_dyn(Table)),
        limit = arg(type_double())
      ) {
        a <- r8filter(t, rule(age > val(limit)))
      }
    ),
    "reads `limit`",
    fixed = TRUE
  )
  # The names in rule() are columns, whatever the workflow calls its own.
  expect_s3_class(
    workflow_of(function(t = arg(type_dyn(Table)), age = arg(type_double())) {
      a <- r8filter(t, rule(age > 1))
    }),
    "r8_workflow"
  )
  expect_match(
    refused("workflow_constant", function(z = arg(type_double())) {
      a <- question(type_double(min = z))
    }),
    "write the value itself",
    fixed = TRUE
  )
})

test_that("a value that no workflow holds is refused", {
  expect_match(refuses(any = val(iris)), "not a table", fixed = TRUE)
  expect_match(refuses(any = val(lm)), "not a function", fixed = TRUE)
  expect_match(
    refuses(any = val(globalenv())),
    "class `environment`",
    fixed = TRUE
  )
  expect_match(refuses(any = val(quote(a + b))), "class `call`", fixed = TRUE)
  expect_match(refuses(any = val(as.raw(1))), "not a raw vector", fixed = TRUE)
  expect_match(refuses(any = val(numeric(1e4))), "64 KiB", fixed = TRUE)
  expect_match(refuses(any = val(matrix(1:4, 2))), "dim", fixed = TRUE)
  expect_match(refuses(any = NULL), "not NULL", fixed = TRUE)
  expect_match(
    refuses(any = val(no_such_object)),
    "`val(no_such_object)` failed",
    fixed = TRUE
  )
  refuses(v = "a")
  # These parameters read `NULL` and `NA` as a call does.
  refuses(v = c(1, NA))
})

test_that("values of two kinds in c() are refused before R coerces them", {
  mixed <- "integer and character together"
  expect_match(refuses(any = c(1L, "a")), mixed, fixed = TRUE)
  expect_match(refuses(any = c(val(1L), "a")), mixed, fixed = TRUE)
  expect_match(refuses(any = c(c(val(1L), "a"), "b")), mixed, fixed = TRUE)
  refuses(any = c(val(as.Date("2024-01-02")), 2), code = "workflow_form")
  accepts(v = c(val(1L), 2.5))
})

test_that("a constructor whose argument is no value is a nested call", {
  expect_match(
    refuses(p = Pair(a = x, b = 1), code = "workflow_form"),
    "Pair()",
    fixed = TRUE
  )
  # The constructor refuses its own argument.
  expect_error(
    workflow_of(keep_call(p = Pair(a = 1, b = "x"))),
    class = "r8_error_value_problems"
  )
})

test_that("a constant stored in another form gives one message", {
  fn <- function(x = arg(type_double())) {
    a <- keep(2L, v = c(1L, 2L))
  }
  expect_message(
    workflow_of(fn),
    "given to `keep()` in step `a`",
    fixed = TRUE,
    class = "r8_conversion"
  )
  expect_message(workflow_of(fn), "`v`", fixed = TRUE, class = "r8_conversion")
  expect_no_condition(workflow_of(fn, verbosity = 0))
})

test_that("the question's type is a constant", {
  w <- workflow_of(function(x = arg(type_double())) {
    fine <- question(type_logical(), show = x)
    given <- question(type_double(min = 0))
  })
  expect_s3_class(w, "r8_workflow")
})

test_that("a condition reads the workflow's names and val()", {
  condition <- function(fn) refused("workflow_constant", fn)
  expect_match(
    condition(function(z = arg(type_double())) a <- if (z > val(z)) keep(z)),
    "write `z` itself",
    fixed = TRUE
  )
  expect_match(
    condition(function(z = arg(type_double())) {
      a <- if (z > val(no_such_object)) keep(z)
    }),
    "the condition `z > val(no_such_object)` failed",
    fixed = TRUE
  )
  e <- expect_error(
    workflow_of(function(z = arg(type_double())) a <- if (plain(z)) keep(z)),
    class = "r8_error_declaration_failed"
  )
  expect_match(conditionMessage(e), "`plain()`", fixed = TRUE)
})

test_that("R8's words are refused where the user's function has their name", {
  fn <- function(t = arg(type_dyn(Table))) a <- r8filter(t, rule(age >= 18))
  declare <- function(envir) {
    environment(fn) <- envir
    declare_in("wf", new_workflow("w", fn))
  }
  own <- list2env(list(rule = function(...) 1), parent = globalenv())
  e <- expect_error(declare(own), class = "r8_error_word_ambiguous")
  expect_match(conditionMessage(e), "R8::rule()", fixed = TRUE)
  # The function of an attached package is passed over.
  other <- list2env(list(rule = function(...) 1), parent = globalenv())
  attr(other, "name") <- "package:other"
  local({
    attach(other, name = "package:other", warn.conflicts = FALSE)
    on.exit(detach("package:other", character.only = TRUE))
    expect_s3_class(declare(new.env(parent = globalenv())), "r8_workflow")
  })
})

test_that("a lookup evaluates a promise and reads no active binding", {
  env <- list2env(steps, parent = globalenv())
  delayedAssign("lazy", steps[["Pair"]], assign.env = env)
  makeActiveBinding("live", function() stop("evaluated"), env)
  declare <- function(fn) {
    environment(fn) <- env
    declare_in("wf", new_workflow("w", fn))
  }
  # A package's own objects are promises until their first use.
  expect_s3_class(
    declare(function(x = arg(type_double())) a <- question(lazy)),
    "r8_workflow"
  )
  # An active binding is stated as an object, whose function is not called.
  e <- expect_error(
    declare(function(x = arg(type_double())) a <- keep(live)),
    class = "r8_error_declaration_failed"
  )
  expect_match(conditionMessage(e), "[workflow_source]", fixed = TRUE)
  expect_no_match(conditionMessage(e), "evaluated", fixed = TRUE)
})

test_that("`...` as an argument says to write each argument", {
  expect_match(
    refused("workflow_source", function(x = arg(type_double())) a <- keep(...)),
    "write each argument by itself, such as `f(x = x)`",
    fixed = TRUE
  )
})

# Workflows of another session, and the second check.

# The value of `expr`, which declares in the namespace `other`.
in_other <- function(expr) {
  op <- options(r8.namespace = "other")
  on.exit(options(op))
  expr
}

# The workflow `other::w` of the body `fn` over what `declare()` declares.
workflow_over <- function(fn, declare) {
  in_other({
    environment(fn) <- list2env(declare(), parent = globalenv())
    new_workflow("w", fn)
  })
}

# The same, declared in a session that ends: the object as a file gives it to a
# session that holds what `held()` declares.
of_another_session <- function(fn, declare, held = function() NULL) {
  token <- r8_registry_save()
  w <- workflow_over(fn, declare)
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file))
  # R warns that the search path of the test's functions holds R8.
  suppressWarnings(saveRDS(w, file))
  r8_registry_restore(token)
  in_other(held())
  readRDS(file)
}

# The declarations of the session that ends, and `half()` with another
# parameter or another default.
half_of <- function(fn) {
  function() {
    list(half = new_function("half", fn, return_type = type_double()))
  }
}
half <- half_of(function(x = arg(type_double())) x / 2)
half_twice <- half_of(function(
  x = arg(type_double()),
  n = arg(type_double(), 2)
) {
  x / n
})
half_renamed <- half_of(function(y = arg(type_double())) y / 2)
halves <- function(x = arg(type_double())) {
  a <- half(x = x)
}

test_that("a workflow of a saved session registers at its first use", {
  token <- r8_registry_save()
  on.exit(r8_registry_restore(token))
  w <- of_another_session(halves, half)
  expect_null(r8_workflow_ir("other::w"))
  expect_error(w(1), class = "r8_error_workflow_not_run")
  expect_identical(r8_workflow_ir("other::w")[["name"]], "w")
  expect_identical(r8_function_ir("other::half")[["name"]], "half")
  # The record holds the declarations that the workflow reaches, and no more.
  expect_identical(attr(w, "r8_record"), r8_workflow_record("other::w"))
})

test_that("a first use names the declarations that differ in this session", {
  token <- r8_registry_save()
  on.exit(r8_registry_restore(token))
  w <- of_another_session(halves, half, half_twice)
  message <- expect_message(
    expect_error(w(1), class = "r8_error_workflow_not_run"),
    class = "r8_info_workflow_rechecked"
  )
  expect_match(
    conditionMessage(message),
    "The function `other::half()` changed after the workflow `other::w` was declared.",
    fixed = TRUE
  )
  # The session's own declaration stays, and the second use says nothing.
  expect_length(r8_function_ir("other::half")[["params"]], 2L)
  expect_no_message(expect_error(w(1), class = "r8_error_workflow_not_run"))
})

test_that("a use whose steps do not fit this session's declarations is refused", {
  token <- r8_registry_save()
  on.exit(r8_registry_restore(token))
  w <- of_another_session(halves, half, half_renamed)
  for (use in 1:2) {
    e <- expect_error(w(1), class = "r8_error_workflow_changed")
    expect_match(conditionMessage(e), "`other::half`", fixed = TRUE)
    expect_match(conditionMessage(e), "[workflow_argument]", fixed = TRUE)
  }
  # Declared again, the workflow has its earlier use back.
  in_other(half())
  expect_error(w(1), class = "r8_error_workflow_not_run")
})

test_that("a declaration changed in one session is checked at the next use", {
  token <- r8_registry_save()
  on.exit(r8_registry_restore(token))
  w <- workflow_over(halves, half)
  expect_no_message(expect_error(w(1), class = "r8_error_workflow_not_run"))
  in_other(half_twice())
  expect_message(
    expect_error(w(1), class = "r8_error_workflow_not_run"),
    class = "r8_info_workflow_rechecked"
  )
  in_other(half_renamed())
  expect_error(w(1), class = "r8_error_workflow_changed")
})

test_that("a copy of another workflow of the name is refused", {
  token <- r8_registry_save()
  on.exit(r8_registry_restore(token))
  # The same steps under another rule.
  ruled <- function(x = arg(type_double(min = 0))) {
    a <- half(x = x)
  }
  w <- of_another_session(halves, half, function() workflow_over(ruled, half))
  for (use in 1:2) {
    e <- expect_error(w(1), class = "r8_error_workflow_declared_again")
    expect_match(conditionMessage(e), "under another name", fixed = TRUE)
  }
  # An equal declaration is the same workflow.
  own <- workflow_over(halves, half)
  expect_identical(attr(own, "r8_digest"), attr(w, "r8_digest"))
  expect_no_message(expect_error(w(1), class = "r8_error_workflow_not_run"))
  attributes(w) <- NULL
  expect_error(w(1), class = "r8_error_workflow_attributes_lost")
})

test_that("the record of a workflow holds the types and the traits of its session", {
  token <- r8_registry_save()
  on.exit(r8_registry_restore(token))
  declare <- function() {
    Dose <- new_struct("Dose", fields = list(mg = type_double()))
    list(
      Dose = Dose,
      dose_of = new_function(
        "dose_of",
        function(x = arg(Dose)) x[["mg"]],
        return_type = type_double()
      )
    )
  }
  fn <- function(mg = arg(type_double())) {
    dose <- Dose(mg = mg)
    out <- dose_of(dose)
  }
  w <- of_another_session(fn, declare)
  expect_false(r8_is_registered("other::Dose"))
  expect_error(w(1), class = "r8_error_workflow_not_run")
  expect_true(r8_is_registered("other::Dose"))
})

test_that("a damaged record and an object without one are refused", {
  token <- r8_registry_save()
  on.exit(r8_registry_restore(token))
  w <- of_another_session(halves, half)
  damaged <- w
  attr(damaged, "r8_record") <- as.raw(1:9)
  expect_error(
    damaged(1),
    "The declarations that the workflow carries do not read",
    class = "r8_error"
  )
  attr(w, "r8_record") <- NULL
  expect_error(w(1), class = "r8_error_function_unregistered")
})

# %% print ----
# The lines that a print of `x` writes.
print_lines <- function(x, ...) capture.output(print(x, ...))

test_that("a workflow prints its steps, with a line for its value", {
  w <- workflow_of(function(
    path = arg(type_character()),
    by = arg(type_double(), 2)
  ) {
    table <- read(path)
    ok <- question(type_logical(), show = table)
    n <- if (ok) size(table, by = by) else size(table)
  })
  lines <- c(
    "<r8 workflow wf::w>",
    "w(path, by = 2)",
    "  path  character",
    "  by    double",
    "  -> double, from step n",
    "3 steps, 1 question:",
    "  table <- read(path)",
    "    path = path  character",
    "    -> table",
    "  ok <- question(type_logical(), show = table)",
    "    show = table  table",
    "    -> logical",
    "  n <- size(table, by)",
    "    if ok",
    "      x = table  table",
    "      by = by    double",
    "    otherwise size(table)",
    "      x = table  table",
    "    -> double"
  )
  expect_identical(print_lines(w), lines)
  expect_identical(format(w), lines)
  expect_identical(
    format_line(w),
    "<r8 workflow wf::w> (path: character, by: double) -> double, 3 steps, 1 question"
  )
  chart <- format(w, "mermaid")
  expect_length(chart, 1L)
  expect_match(
    chart,
    "flowchart TD\n  p1(\"path\"):::parameter\n",
    fixed = TRUE
  )
  expect_match(chart, "\n  s2 -.->|\"ok\"| s3\n", fixed = TRUE)
  expect_error(format(w, "svg"), class = "r8_error")
  out <- withVisible(expect_output(print(w)))
  expect_false(out[["visible"]])
  expect_error(print(w, full = NA), class = "r8_error")
})

test_that("a workflow above 12 steps prints a line a step, and `full` every line", {
  fn <- function(x = arg(type_double())) {}
  body(fn) <- as.call(c(
    quote(`{`),
    lapply(1:13, function(i) {
      call("<-", as.name(paste0("s", i)), quote(double_it(x)))
    })
  ))
  w <- workflow_of(fn)
  short <- print_lines(w)
  expect_identical(
    short[5:6],
    c("13 steps:", "  s1 <- double_it(x) -> double")
  )
  expect_identical(short[[length(short)]], "Every line: print(x, full = TRUE)")
  full <- print_lines(w, full = TRUE)
  expect_identical(
    full[6:8],
    c("  s1 <- double_it(x)", "    x = x  double", "    -> double")
  )
  expect_length(full, 5L + 13L * 3L)
})

test_that("a copy prints its own steps and registers nothing", {
  token <- r8_registry_save()
  on.exit(r8_registry_restore(token))
  own <- function(path = arg(type_double())) a <- half(x = path)
  made <- print_lines(of_another_session(halves, half, half))
  # The session holds no workflow of the name, and then another one.
  w <- of_another_session(halves, half)
  expect_identical(print_lines(w), made)
  expect_null(r8_workflow_record(attr(w, "r8_workflow")))
  w <- of_another_session(halves, half, function() workflow_over(own, half))
  expect_identical(print_lines(w), made)
  # Without its record, the reason and what to do stand in place of the steps.
  name <- attr(w, "r8_workflow")
  again <- "To see them, run its call of new_workflow() again."
  lacking <- w
  attr(lacking, "r8_record") <- NULL
  expect_identical(
    print_lines(lacking),
    c(
      paste0("<r8 workflow ", name, ">"),
      "w(x)",
      paste0(
        "Steps not shown: this workflow was kept without its steps, and the `",
        name,
        "` of this session is another one."
      ),
      again
    )
  )
  expect_identical(format_line(lacking), paste0("<r8 workflow ", name, ">"))
  expect_match(
    format(lacking, "mermaid"),
    "flowchart TD\n  n1[\"Steps not shown: ",
    fixed = TRUE
  )
  damaged <- w
  attr(damaged, "r8_record") <- as.raw(1:9)
  expect_identical(
    print_lines(damaged)[3:4],
    c("Steps not shown: the saved workflow is damaged.", again)
  )
})
