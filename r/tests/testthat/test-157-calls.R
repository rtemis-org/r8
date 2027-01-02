# test-157-calls.R
# ::R8::
# 2026- EDG rtemis.org

# An error names the function that refused, by its qualified name, and the
# user's own call: the outermost frame of an R8 function whose caller is not
# one, found by the walk of `user_frame()`.

# A closure of the user's: `f` enclosed by an environment of the global
# environment, outside R8's namespace, whose child the tests run in.
users <- function(f) {
  environment(f) <- new.env(parent = globalenv())
  f
}

# The condition that evaluating `expr` raises.
condition_of <- function(expr) {
  tryCatch(expr, error = identity, warning = identity)
}

test_that("each exported function's refusal names its function and the user's call", {
  P <- declare_in(
    "calls1",
    new_struct("Point", fields = list(x = type_double()))
  )
  p <- P(x = 1)
  g <- declare_in("calls1", generic("g", params(x)))
  # Each export with one refusal, by its call; the function that refused is
  # the export's qualified name.
  refusals <- list(
    .argument_value = quote(.argument_value(0, "n", type_integer(min = 1L))),
    .fail = quote(.fail("unknown_column", name = "a", fields = "b")),
    .refuse_argument = quote(.refuse_argument("type", 1, "table_type")),
    .set_facts = quote(.set_facts(1, list())),
    .tabular_columns = quote(.tabular_columns(1)),
    .tabular_facts = quote(.tabular_facts(1)),
    arg = quote(arg()),
    type_btree_map = quote(type_btree_map(1)),
    calc = quote(calc(age, type = 1)),
    calcs = quote(calcs()),
    column = quote(column(1)),
    each = quote(each(type = "double")),
    type_dyn = quote(type_dyn(1)),
    field = quote(field(1)),
    format_line = quote(format_line(1, 2)),
    From = quote(From(1)),
    generic = quote(generic(1, params(x))),
    host_class = quote(host_class(1)),
    impl = quote(impl(1, target = P)),
    impl_method = quote(impl_method(1)),
    `implement<-` = quote(implement(g, P) <- 1),
    type_index_map = quote(type_index_map(1)),
    new_enum = quote(new_enum(1)),
    new_function = quote(new_function(1, function() 1)),
    new_struct = quote(new_struct(1)),
    new_table_type = quote(new_table_type(1)),
    new_workflow = quote(new_workflow(1, function() 1)),
    question = quote(question(1)),
    new_trait = quote(new_trait(1)),
    optional = quote(optional(1)),
    params = quote(params(1)),
    r8ambiguities = quote(r8ambiguities(1)),
    r8as_civil = quote(r8as_civil(1)),
    r8as_instant = quote(r8as_instant(1, zone = "UTC")),
    r8with_zone = quote(r8with_zone(1, "UTC")),
    r8ancestors = quote(r8ancestors(1)),
    r8bench = quote(r8bench(1, gc = "a")),
    r8call_from_json = quote(r8call_from_json(1, "{}")),
    r8call_to_json = quote(r8call_to_json(1)),
    r8check = quote(r8check(iris)),
    r8check_call = quote(r8check_call(1, "{}")),
    r8clean_names = quote(r8clean_names(1)),
    r8columns = quote(r8columns(1)),
    r8diagnostic = quote(r8diagnostic(1)),
    r8conform = quote(r8conform(list(x = 1), 1)),
    r8convert = quote(r8convert(1, type = 1)),
    r8converter = quote(r8converter(1)),
    r8css = quote(r8css(theme = 1)),
    r8deduplicate = quote(r8deduplicate(1)),
    r8drop = quote(r8drop(1, "a")),
    r8equal = quote(r8equal(1, 2)),
    r8explain = quote(r8explain(1)),
    r8expose = quote(r8expose(1, "a")),
    r8filter = quote(r8filter(1, rule(a > 1))),
    r8from_json = quote(r8from_json(1, "{}")),
    r8file = quote(r8file("")),
    r8directory = quote(r8directory("")),
    type_file = quote(type_file(format = "fa")),
    type_directory = quote(type_directory(must_contain = "../a")),
    r8hash = quote(r8hash(1)),
    r8inspect = quote(r8inspect(mean)),
    r8is_variant = quote(r8is_variant(1, "a")),
    r8join = quote(r8join(1, 2)),
    r8join_asof = quote(r8join_asof(1, 2, "t")),
    r8join_overlap = quote(r8join_overlap(1, 2)),
    r8map = quote(r8map(1, function(x) x)),
    r8method = quote(r8method(1)),
    r8next_impl = quote(r8next_impl(1)),
    r8pairwise_cor = quote(r8pairwise_cor(1, "a")),
    r8nan_to_missing = quote(r8nan_to_missing("a")),
    r8omit_missing = quote(r8omit_missing("a")),
    r8require_nonmissing = quote(r8require_nonmissing("a")),
    r8partial_cmp = quote(r8partial_cmp(1, 2)),
    r8pivot = quote(r8pivot(1, "a", values_from = "b")),
    r8dry_run = quote(r8dry_run(1)),
    r8read = quote(r8read(1)),
    r8read_rds = quote(r8read_rds(1)),
    r8rename = quote(r8rename(1, "a", "b")),
    r8rename_levels = quote(r8rename_levels(1, "a", "b", "c")),
    r8resolve = quote(r8resolve(1)),
    r8rust_signature = quote(r8rust_signature(1)),
    r8schema = quote(r8schema(mean)),
    r8select = quote(r8select(1, "a")),
    r8set = quote(r8set(1, list())),
    r8set_levels = quote(r8set_levels(1, "a", "b")),
    r8setting = quote(r8setting(key = 1)),
    r8rules = quote(r8rules(1)),
    r8size = quote(r8size(1)),
    r8sort = quote(r8sort(1, "a")),
    r8span = quote(r8span(1)),
    r8summarize = quote(r8summarize(1, list())),
    r8theme = quote(r8theme(1)),
    r8to_data_frame = quote(r8to_data_frame(1)),
    r8to_json = quote(r8to_json(mean)),
    r8to_json_schema = quote(r8to_json_schema(1)),
    r8to_raven = quote(r8to_raven(1)),
    r8unpivot = quote(r8unpivot(1, "a")),
    r8upcast = quote(r8upcast(p, p)),
    r8update = quote(r8update(1)),
    r8validate = quote(r8validate(1)),
    r8variant_name = quote(r8variant_name(1)),
    r8write = quote(r8write(1, tempfile())),
    r8write_rds = quote(r8write_rds(p, tempfile(), compression = TRUE)),
    Raven = quote(Raven(iris)),
    `%??%` = quote(1 %??% 0),
    rule = quote(rule(a > 1, id = 1)),
    rust = quote(rust()),
    type_subtype = quote(type_subtype(1)),
    trait_method = quote(trait_method(1)),
    type_array = quote(type_array(type = 1)),
    type_character = quote(type_character(pattern = 1)),
    type_double = quote(type_double(min = "a")),
    type_factor = quote(type_factor(levels = 1)),
    type_factor_open = quote(type_factor_open(ordered = 1)),
    type_integer = quote(type_integer(min = "a")),
    type_posixct = quote(type_posixct(zone = "Mars/Olympus")),
    type_matrix = quote(type_matrix(type = 1)),
    type_sparse_matrix = quote(type_sparse_matrix(type = 1)),
    type_table = quote(type_table(columns = 1)),
    variant = quote(variant(fields = 1)),
    type_vec = quote(type_vec(1))
  )
  # The exports without a refusal of R8's to test: trait objects, functions of
  # no argument, functions whose refusals R or the binding raises, `val()`,
  # which takes any value, `arg(optional(), NULL)`, whose default is `NULL`,
  # `.refuse_dots()`, whose refusal names the call of its caller, and the
  # functions of table files, whose refusals `test-818-calls.R` tests.
  without <- c(
    ".column_types",
    ".refuse_dots",
    ".memory_limit",
    ".message",
    ".report_types",
    ".table_type",
    ".user_call",
    "Debug",
    "Display",
    "PartialOrd",
    "Print",
    "Shape",
    "Table",
    "Tabular",
    "limits",
    "r8check_file",
    "r8clear_dispatch",
    "r8document_rust",
    "r8infer",
    "r8rd",
    "r8read_table",
    "r8register",
    "r8runtime_version",
    "r8set_types",
    "r8text",
    "r8write_table",
    "type_civil_datetime",
    "type_date",
    "type_semi_structured",
    "type_logical",
    "type_position",
    "type_posixct_open",
    "type_r_character",
    "type_r_date",
    "type_r_double",
    "type_r_integer",
    "type_r_logical",
    "type_raw",
    "val"
  )
  expect_setequal(c(names(refusals), without), getNamespaceExports("R8"))
  for (name in names(refusals)) {
    e <- condition_of(suppressWarnings(eval(refusals[[name]])))
    expect_s3_class(e, "r8_error")
    expect_identical(
      e[["function_name"]],
      r8_qualified_names("R8", name),
      info = name
    )
    # R calls a replacement function on its temporary `*tmp*`, which the
    # user did not write: the condition has no call.
    if (endsWith(name, "<-")) {
      expect_null(conditionCall(e), info = name)
    } else {
      expect_identical(conditionCall(e)[[1L]], as.name(name), info = name)
    }
  }
})

test_that("each export of R8 has its own qualified name, which gives its R name back", {
  exports <- sort(getNamespaceExports("R8"))
  qualified <- r8_qualified_names("R8", exports)
  expect_identical(r8_r_function_names(qualified), exports)
  expect_false(anyDuplicated(qualified) > 0L)
})

test_that("the call is the user's, however deep the helper that raises", {
  P <- declare_in(
    "calls2",
    new_struct("Point", fields = list(x = type_double()))
  )
  p <- P(x = 1)
  e <- condition_of(r8upcast(p, p))
  expect_identical(conditionCall(e), quote(r8upcast(p, p)))
  expect_identical(e[["function_name"]], "R8::upcast")
  # A user's wrapper, two frames deep: the call is the one in the wrapper.
  wrap <- users(function(a) r8upcast(a, a))
  deep <- users(function(a) wrap(a))
  environment(deep)[["wrap"]] <- wrap
  expect_identical(conditionCall(condition_of(deep(p))), quote(r8upcast(a, a)))
  # An argument that the user's call gives, forced inside another function of
  # R8, names its own call.
  expect_identical(
    conditionCall(condition_of(r8to_json(r8upcast(p, p)))),
    quote(r8upcast(p, p))
  )
  # R8's helpers between the call and the raise are R8's: r8convert() refuses
  # through `refuse_argument()`.
  expect_identical(
    conditionCall(condition_of(r8convert(1, type = p))),
    quote(r8convert(1, type = p))
  )
})

test_that("frames of base R between the user and R8 keep R's call", {
  P <- declare_in(
    "calls3",
    new_struct("Point", fields = list(x = type_double()))
  )
  p <- P(x = 1)
  # do.call() by name writes the values into the call; by function, the
  # function itself heads the call, as R writes both.
  e <- condition_of(do.call("r8upcast", list(p, p)))
  expect_identical(conditionCall(e)[[1L]], quote(r8upcast))
  e <- condition_of(do.call(r8upcast, list(p, p)))
  expect_identical(conditionCall(e)[[1L]], r8upcast)
  # lapply(), vapply(), and Reduce() call R8's function under their own name.
  expect_identical(
    conditionCall(condition_of(lapply(list(p), r8upcast, type = p))),
    quote(FUN(X[[i]], ...))
  )
  expect_identical(
    conditionCall(condition_of(Reduce(r8upcast, list(p, p)))),
    quote(f(init, x[[i]]))
  )
  # A closure of the user's inside vapply() is the user's code.
  f <- users(function(v) {
    r8upcast(v, v)
    1
  })
  expect_identical(
    conditionCall(condition_of(vapply(list(p), f, 1))),
    quote(r8upcast(v, v))
  )
  # Handlers of conditions are frames of base R.
  e <- condition_of(tryCatch(r8upcast(p, p), warning = function(w) NULL))
  expect_identical(conditionCall(e), quote(r8upcast(p, p)))
  e <- condition_of(withCallingHandlers(
    r8upcast(p, p),
    warning = function(w) NULL
  ))
  expect_identical(conditionCall(e), quote(r8upcast(p, p)))
})

test_that("a method of the user's is the user's code", {
  P <- declare_in(
    "calls4",
    new_struct("Point", fields = list(x = type_double()))
  )
  p <- P(x = 1)
  # An S3 method of the user's that calls R8, which dispatch finds in the
  # caller's environment.
  format.calls4_obj <- users(function(x, ...) r8upcast(x, x))
  e <- condition_of(format(structure(list(), class = "calls4_obj")))
  expect_identical(conditionCall(e), quote(r8upcast(x, x)))
  # A method of an R8 generic that calls R8 wrongly names its own call; a
  # call that no impl serves names the generic's.
  g <- declare_in("calls4", generic("g", params(x)))
  e <- condition_of(g(p))
  expect_identical(conditionCall(e), quote(g(p)))
  expect_identical(e[["function_name"]], "calls4::g")
  declare_in("calls4", implement(g, P) <- function(x) r8upcast(x, x))
  e <- condition_of(g(p))
  expect_identical(conditionCall(e), quote(r8upcast(x, x)))
})

test_that("a generated constructor is R8's, and names itself", {
  Vitals <- declare_in(
    "calls5",
    new_table_type("Vitals", columns = list(age = type_double()))
  )
  P <- declare_in(
    "calls5",
    new_struct("Point", fields = list(x = type_double()))
  )
  e <- condition_of(Vitals(iris))
  expect_identical(conditionCall(e), quote(Vitals(iris)))
  expect_identical(e[["function_name"]], "calls5::Vitals")
  e <- condition_of(Vitals(age = "a"))
  expect_identical(conditionCall(e), quote(Vitals(age = "a")))
  expect_identical(e[["function_name"]], "calls5::Vitals")
  e <- condition_of(P(x = "a"))
  expect_identical(conditionCall(e), quote(P(x = "a")))
  expect_identical(e[["function_name"]], "calls5::Point")
  e <- condition_of(Raven(1:3))
  expect_identical(conditionCall(e), quote(Raven(1:3)))
  expect_identical(e[["function_name"]], "R8::Raven")
  # A conversion that constructs the table names the conversion's call.
  e <- condition_of(r8convert(data.frame(age = "a"), type = Vitals))
  expect_identical(
    conditionCall(e),
    quote(r8convert(data.frame(age = "a"), type = Vitals))
  )
})

test_that("a typed function is R8's at its call, and its body is the user's", {
  f <- declare_in(
    "calls6",
    new_function("f", function(x = arg(type_double())) x)
  )
  e <- condition_of(f("a"))
  expect_identical(conditionCall(e), quote(f("a")))
  expect_identical(e[["function_name"]], "calls6::f")
  # A typed function whose body calls another names the inner call.
  h <- declare_in(
    "calls6",
    new_function("h", function(x = arg(type_double())) f("a"))
  )
  environment(h)[["f"]] <- f
  e <- condition_of(h(1))
  expect_identical(conditionCall(e), quote(f("a")))
  expect_identical(e[["function_name"]], "calls6::f")
  # And one whose body calls R8 wrongly names the call in the body.
  k <- declare_in(
    "calls6",
    new_function("k", function(x = arg(type_double())) r8upcast(x, x))
  )
  e <- condition_of(k(1))
  expect_identical(conditionCall(e), quote(r8upcast(x, x)))
  expect_identical(e[["function_name"]], "R8::upcast")
})

test_that("a call of R8 inside another of R8 names the outer one", {
  P <- declare_in(
    "calls7",
    new_struct("Point", fields = list(x = type_double()))
  )
  # r8from_json() constructs the value, whose constructor refuses it.
  e <- condition_of(r8from_json(P, "{\"x\": \"a\"}"))
  expect_identical(conditionCall(e), quote(r8from_json(P, "{\"x\": \"a\"}")))
  # r8check() refuses its `type` through the helper of its arguments.
  e <- condition_of(r8check(iris, type = P))
  expect_identical(conditionCall(e), quote(r8check(iris, type = P)))
  expect_identical(e[["function_name"]], "R8::check")
})

test_that("R prints the user's call before the headline", {
  P <- declare_in(
    "calls8",
    new_struct("Point", fields = list(x = type_double()))
  )
  p <- P(x = 1)
  out <- utils::capture.output(try(r8upcast(p, p)), type = "message")
  # The call and the headline exceed the line, so R breaks after the colon
  # and indents the headline level with the labeled lines.
  expect_identical(out[[1L]], "Error in r8upcast(p, p) : ")
  expect_identical(
    out[[2L]],
    "  `type` must be a struct type, not a value of `calls8::Point`. [not_struct_type]"
  )
  expect_identical(out[[3L]], "    Expected: an R8 struct type object")
  # A warning names the user's call too.
  declare_in(
    "calls8",
    new_struct("Child", fields = list(y = type_double()), extends = P)
  )
  w <- condition_of(declare_in(
    "calls8",
    new_struct("Point", fields = list(x = type_double(), z = type_double()))
  ))
  expect_s3_class(w, "r8_warning_declaration_leaves_stale")
  expect_identical(conditionCall(w)[[1L]], quote(new_struct))
  expect_identical(w[["function_name"]], "R8::new_struct")
})

test_that("a method's condition names the call as the user wrote it", {
  dat <- r8to_raven(iris)
  # `[[` and `$` dispatch to methods of `r8_value`; the call names the
  # generic, as the user wrote it.
  e <- condition_of(dat[["Species2"]])
  expect_s3_class(e, "r8_error_unknown_column")
  expect_identical(conditionCall(e), quote(dat[["Species2"]]))
  P <- declare_in(
    "calls9",
    new_struct("Point", fields = list(x = type_double()))
  )
  p <- P(x = 1)
  expect_identical(conditionCall(condition_of(p$y)), quote(p$y))
  # R calls a replacement function on its temporary `*tmp*`, which the user
  # did not write: the condition has no call.
  e <- condition_of(p$x <- "a")
  expect_s3_class(e, "r8_error_value_problems")
  expect_null(conditionCall(e))
  out <- utils::capture.output(try(dat[["Species2"]]), type = "message")
  expect_identical(out[[1L]], "Error in dat[[\"Species2\"]] : ")
  # R's internal dispatch calls the methods of cbind() and rbind() with the
  # internal call; the condition names the user's.
  x <- Raven(a = 1:2)
  y <- Raven(b = 3:4)
  expect_identical(conditionCall(condition_of(cbind(x, x))), quote(cbind(x, x)))
  expect_identical(conditionCall(condition_of(rbind(x, y))), quote(rbind(x, y)))
  expect_identical(
    conditionCall(condition_of(cbind(1, x))),
    quote(cbind(1, x))
  )
})

test_that(".user_call() gives the user's call to a package of R8's runtime", {
  expect_null(users(function() .user_call())())
  # A function of R8's namespace that calls it is R8's.
  f <- function() .user_call()
  environment(f) <- asNamespace("R8")
  g <- users(function() f())
  environment(g)[["f"]] <- f
  expect_identical(g(), quote(f()))
})

test_that("an error by stop() in a method names a generic with a return type", {
  t <- declare_in("calls_stop", {
    Disk <- new_struct("Disk", fields = list(radius = type_double()))
    double <- type_double()
    gives <- generic("gives", params(x), return_type = double)
    boundary <- generic(
      "boundary",
      params(x, "*", by = arg(double)),
      return_type = double
    )
    own <- generic("own", params(own), return_type = type_character())
    again <- generic(
      "again",
      params(x, first = is.null(again)),
      return_type = type_logical()
    )
    implement(gives, Disk) <- function(x) stop("no")
    implement(boundary, Disk) <- function(x, by) stop("no")
    implement(own, Disk) <- function(own) deparse1(sys.call())
    implement(again, Disk) <- function(x, first) first
    environment()
  })
  d <- t$Disk(radius = 1)
  call_of <- function(expr) conditionCall(tryCatch(expr, error = identity))
  expect_identical(call_of(t$gives(d)), quote(gives(x = x)))
  expect_identical(
    call_of(t$boundary(d, by = 2)),
    quote(boundary(x = x, by = by))
  )
  # A parameter and a default keep the object that the generic's name gives
  # them.
  expect_identical(t$own(d), ".r8_f(own = own)")
  expect_false(t$again(d))
})
