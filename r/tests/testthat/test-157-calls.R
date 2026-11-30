# test-157-calls.R
# ::R8::
# 2026- EDG rtemis.org

# An error names the function that refused, by its qualified name, and the
# user's own call: the outermost frame of an R8 function whose caller is not
# one, found by the walk of `user_call()`.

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
  # Each export with one refusal, the call and the function that refused,
  # `NULL` where the message's facts do not name it.
  refusals <- list(
    .tabular_columns = list(quote(.tabular_columns(1, "f")), "R8::f"),
    arg = list(quote(arg()), NULL),
    arg_array = list(quote(arg_array()), NULL),
    arg_btree_map = list(quote(arg_btree_map()), NULL),
    arg_character = list(quote(arg_character()), NULL),
    arg_date = list(quote(arg_date()), NULL),
    arg_double = list(quote(arg_double()), NULL),
    arg_factor = list(quote(arg_factor()), NULL),
    arg_index_map = list(quote(arg_index_map()), NULL),
    arg_integer = list(quote(arg_integer()), NULL),
    arg_json = list(quote(arg_json()), NULL),
    arg_logical = list(quote(arg_logical()), NULL),
    arg_matrix = list(quote(arg_matrix()), NULL),
    arg_posixct = list(quote(arg_posixct()), NULL),
    arg_raw = list(quote(arg_raw()), NULL),
    arg_sparse_matrix = list(quote(arg_sparse_matrix()), NULL),
    arg_table = list(quote(arg_table()), NULL),
    arg_vec = list(quote(arg_vec()), NULL),
    btree_map = list(quote(btree_map(1)), NULL),
    calc = list(quote(calc(age, type = 1)), "R8::calc"),
    column = list(quote(column(1)), NULL),
    dyn = list(quote(dyn(1)), NULL),
    field = list(quote(field(1)), NULL),
    From = list(quote(From(1)), NULL),
    generic = list(quote(generic(1, params(x))), NULL),
    host_class = list(quote(host_class(1)), NULL),
    impl = list(quote(impl(1, P)), "R8::impl"),
    impl_method = list(quote(impl_method(1)), "R8::impl_method"),
    `implement<-` = list(quote(implement(g, P) <- 1), NULL),
    index_map = list(quote(index_map(1)), NULL),
    int64 = list(quote(int64(1)), NULL),
    json_ir = list(quote(json_ir(1)), NULL),
    new_enum = list(quote(new_enum(1)), NULL),
    new_function = list(quote(new_function(1, function() 1)), NULL),
    new_struct = list(quote(new_struct(1)), NULL),
    new_table_type = list(quote(new_table_type(1)), NULL),
    new_trait = list(quote(new_trait(1)), NULL),
    option = list(quote(option(1)), NULL),
    params = list(quote(params(1)), NULL),
    r8ambiguities = list(quote(r8ambiguities(1)), "R8::ambiguities"),
    r8ancestors = list(quote(r8ancestors(1)), "R8::ancestors"),
    r8annotate = list(quote(r8annotate(1)), NULL),
    r8bench = list(quote(r8bench(1, gc = "a")), NULL),
    r8call_from_json = list(
      quote(r8call_from_json(1, "{}")),
      "R8::call_from_json"
    ),
    r8call_to_json = list(quote(r8call_to_json(1)), NULL),
    r8check = list(quote(r8check(iris)), "R8::check"),
    r8check_call = list(quote(r8check_call(1, "{}")), "R8::check_call"),
    r8clean_names = list(quote(r8clean_names(1)), NULL),
    r8columns = list(quote(r8columns(1)), NULL),
    r8conform = list(quote(r8conform(list(x = 1), 1)), "R8::conform"),
    r8convert = list(quote(r8convert(1, type = 1)), "R8::convert"),
    r8converter = list(quote(r8converter(1)), "R8::converter"),
    r8css = list(quote(r8css(1)), NULL),
    r8drop = list(quote(r8drop(1, "a")), NULL),
    r8equal = list(quote(r8equal(1, 2)), NULL),
    r8explain = list(quote(r8explain(1)), NULL),
    r8filter = list(quote(r8filter(1, rule(a > 1))), NULL),
    r8from_json = list(quote(r8from_json(1, "{}")), "R8::from_json"),
    r8hash = list(quote(r8hash(1)), "R8::hash"),
    r8is_variant = list(quote(r8is_variant(1, "a")), NULL),
    r8layout = list(quote(r8layout(mean)), "R8::layout"),
    r8map = list(quote(r8map(1, function(x) x)), NULL),
    r8method = list(quote(r8method(1)), NULL),
    r8next_impl = list(quote(r8next_impl(1)), NULL),
    r8output_type = list(quote(r8output_type(1)), NULL),
    r8partial_cmp = list(quote(r8partial_cmp(1, 2)), "R8::partial_cmp"),
    r8preview = list(quote(r8preview(1)), "R8::preview"),
    r8read_rds = list(quote(r8read_rds(1)), NULL),
    r8rename = list(quote(r8rename(1, "a", "b")), NULL),
    r8resolve = list(quote(r8resolve(1)), "R8::resolve"),
    r8rust_signature = list(quote(r8rust_signature(1)), "R8::rust_signature"),
    r8schema = list(quote(r8schema(mean)), "R8::schema"),
    r8select = list(quote(r8select(1, "a")), NULL),
    r8set = list(quote(r8set(1, list())), NULL),
    r8size = list(quote(r8size(1)), "R8::size"),
    r8sort = list(quote(r8sort(1, "a")), NULL),
    r8span = list(quote(r8span(1)), NULL),
    r8summarize = list(quote(r8summarize(1, list())), NULL),
    r8theme = list(quote(r8theme(1)), NULL),
    r8to_data_frame = list(quote(r8to_data_frame(1)), NULL),
    r8to_json = list(quote(r8to_json(mean)), "R8::to_json"),
    r8to_json_schema = list(quote(r8to_json_schema(1)), "R8::to_json_schema"),
    r8to_raven = list(quote(r8to_raven(1)), "R8::to_raven"),
    r8upcast = list(quote(r8upcast(p, p)), "R8::upcast"),
    r8update = list(quote(r8update(1)), "R8::update"),
    r8validate = list(quote(r8validate(1)), "R8::validate"),
    r8variant = list(quote(r8variant(1)), NULL),
    r8write_rds = list(
      quote(r8write_rds(p, tempfile(), compression = TRUE)),
      "R8::write_rds"
    ),
    Raven = list(quote(Raven(iris)), "R8::Raven"),
    rule = list(quote(rule(a > 1, id = 1)), NULL),
    rust = list(quote(rust()), NULL),
    subtype = list(quote(subtype(1)), NULL),
    trait_method = list(quote(trait_method(1)), "R8::trait_method"),
    type_array = list(quote(type_array(1)), NULL),
    type_character = list(quote(type_character(pattern = 1)), NULL),
    type_double = list(quote(type_double(min = "a")), NULL),
    type_factor = list(quote(type_factor(levels = 1)), NULL),
    type_integer = list(quote(type_integer(min = "a")), NULL),
    type_matrix = list(quote(type_matrix(1)), NULL),
    type_sparse_matrix = list(quote(type_sparse_matrix(1)), NULL),
    type_table = list(quote(type_table(columns = 1)), NULL),
    variant = list(quote(variant(1)), NULL),
    vec = list(quote(vec(1)), NULL)
  )
  # The exports without a refusal of R8's to test: trait objects, functions of
  # no argument, functions whose refusals R or the binding raises, `val()`,
  # which takes any value, and `arg_option()`, whose default is `NULL`.
  without <- c(
    ".message",
    ".report_types",
    ".table_type",
    ".user_call",
    "Debug",
    "Display",
    "PartialOrd",
    "Print",
    "Shape",
    "Tabular",
    "arg_option",
    "r8clear_dispatch",
    "r8document_rust",
    "r8rd",
    "r8register",
    "r8runtime_version",
    "r8text",
    "type_date",
    "type_json",
    "type_logical",
    "type_posixct",
    "type_raw",
    "val"
  )
  expect_setequal(c(names(refusals), without), getNamespaceExports("R8"))
  for (name in names(refusals)) {
    e <- condition_of(suppressWarnings(eval(refusals[[name]][[1L]])))
    expect_s3_class(e, "r8_error")
    expect_true("function" %in% names(e), info = name)
    expect_identical(e[["function"]], refusals[[name]][[2L]], info = name)
    expect_identical(conditionCall(e)[[1L]], as.name(name), info = name)
  }
})

test_that("the call is the user's, however deep the helper that raises", {
  P <- declare_in(
    "calls2",
    new_struct("Point", fields = list(x = type_double()))
  )
  p <- P(x = 1)
  e <- condition_of(r8upcast(p, p))
  expect_identical(conditionCall(e), quote(r8upcast(p, p)))
  expect_identical(e[["function"]], "R8::upcast")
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
  expect_identical(e[["function"]], "calls4::g")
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
  expect_identical(e[["function"]], "calls5::Vitals")
  e <- condition_of(Vitals(age = "a"))
  expect_identical(conditionCall(e), quote(Vitals(age = "a")))
  expect_identical(e[["function"]], "calls5::Vitals")
  e <- condition_of(P(x = "a"))
  expect_identical(conditionCall(e), quote(P(x = "a")))
  expect_identical(e[["function"]], "calls5::Point")
  e <- condition_of(Raven(1:3))
  expect_identical(conditionCall(e), quote(Raven(1:3)))
  expect_identical(e[["function"]], "R8::Raven")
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
    new_function("f", function(x = arg_double()) x)
  )
  e <- condition_of(f("a"))
  expect_identical(conditionCall(e), quote(f("a")))
  expect_identical(e[["function"]], "calls6::f")
  # A typed function whose body calls another names the inner call.
  h <- declare_in(
    "calls6",
    new_function("h", function(x = arg_double()) f("a"))
  )
  environment(h)[["f"]] <- f
  e <- condition_of(h(1))
  expect_identical(conditionCall(e), quote(f("a")))
  expect_identical(e[["function"]], "calls6::f")
  # And one whose body calls R8 wrongly names the call in the body.
  k <- declare_in(
    "calls6",
    new_function("k", function(x = arg_double()) r8upcast(x, x))
  )
  e <- condition_of(k(1))
  expect_identical(conditionCall(e), quote(r8upcast(x, x)))
  expect_identical(e[["function"]], "R8::upcast")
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
  expect_identical(e[["function"]], "R8::check")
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
    "  `type` is a value, not a struct type. [struct_type_is_value]"
  )
  expect_identical(out[[3L]], "  Expected:   an R8 struct type object")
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
  expect_null(w[["function"]])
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
